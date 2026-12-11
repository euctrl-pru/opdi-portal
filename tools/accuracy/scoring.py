"""The scoring half of the accuracy calculation: pure pandas over the per-day extracts.

Ported as faithfully as possible from ``benchmarks/airport_accuracy.py`` of the
``opdi`` repository (its ``tables`` step), so that the same extracts give the
same tables. Nothing here reads OPDI or the references directly: it only
reads the small per-day tables written by :mod:`tools.accuracy.extract`.

**Two measures, never merged.** *Availability* says how often an item
exists. It is given in two ways: (a) among OPDI's own flights, the share of
the flights that could carry the item (departures for a departure item,
arrivals for an arrival item, every flight for the others) that do carry it;
this needs no reference and is given everywhere; (b) among the movements of a
reference, the share for which OPDI has the item; this also counts the flights
OPDI did not see at all. *Accuracy* says how close the item is to the
reference when both exist: for a time, the share within 30, 60 and 300 s, the
median and 90th percentile of the absolute difference and the mean signed
difference (OPDI minus reference, over the differences of at most 300 s); for
an airport, a runway, a stand or an aircraft type, the share equal.

**References.** Airport records are the airport operators' movement records
(APDF): off-block, take-off, landing and in-block times, runway, stand, and
the times the flight crossed 40 and 100 NM from the airport. They exist for
some European airports only. Network Manager flights give the departure and
destination airport, the aircraft type and the route length of each flight
in or through European airspace, and two times: take-off (off-block time
plus taxi time) and landing.

**What is never published.** The tables hold counts and shares per item and
airport: no flight, track id or call sign.
"""

from __future__ import annotations

import json
import math
import re
from pathlib import Path

import numpy as np
import pandas as pd

#: Records are looked for within this many seconds of the flight.
SEARCH_S = 6 * 3600
#: Labels (percent).
HIGH_PCT, PARTIAL_PCT = 80.0, 50.0
GOOD_PCT, FAIR_PCT = 80.0, 50.0
#: Fewer reference movements than this: the accuracy label is "no reference".
MIN_REFERENCE = 30
#: Fewer compared values than this: the accuracy label is "too few compared".
MIN_COMPARED = 30
#: Airports per table.
TOP_N = 100

#: Airports in the table of all airports: at least this many movements (in
#: OPDI's flight list or, in Europe, in the Network Manager records) over the
#: days. The same count below which a label reads "no reference".
MIN_AIRPORT_MOVEMENTS = 30

#: The continents of OurAirports and the names the pages use.
CONTINENT_NAMES = {
    "EU": "Europe",
    "AS": "Asia",
    "NA": "North America",
    "SA": "South America",
    "AF": "Africa",
    "OC": "Oceania",
    "AN": "Antarctica",
}

#: OurAirports' countries (``country``, ``name``, ``continent``), from
#: github.com/davidmegginson/ourairports-data, countries.csv.
COUNTRY_CONTINENT_CSV = Path(__file__).resolve().parent / "country_continent.csv"
#: A share is called stable across the days when it moves less than this many points.
STABLE_POINTS = 5.0
#: A time in seconds is called stable when it moves less than this many seconds,
#: or less than :data:`STABLE_SHARE` of its middle value.
STABLE_SECONDS, STABLE_SHARE = 10.0, 0.2

# --------------------------------------------------------------------------
# Items
# --------------------------------------------------------------------------

#: Event types on the departure side and on the arrival side of a flight.
DEPARTURE_TYPES = {"ATOT", "AOBT", "line-up", "take-off-roll"}
ARRIVAL_TYPES = {
    "ALDT",
    "AIBT",
    "runway-vacated",
    "xing-runway-threshold",
    "go-around",
    "holding-start",
    "holding-end",
    "pms-leg-entry",
    "pms-leg-exit",
    "pms-merge-point",
}
#: The ring radii the flight list publishes.
RING_RADII_NM = (40, 50, 60, 100, 110, 120)
#: Flight-list columns scored or counted.
FLIGHT_LIST_COLUMNS = (
    ["ADEP", "ADES", "TYPECODE", "FIRST_SEEN", "LAST_SEEN"]
    + ["AOBT", "ATOT", "ALDT", "AIBT", "RWY_DEP", "RWY_ARR", "STND_DEP", "STND_ARR"]
    + [f"C{r}_DEP" for r in RING_RADII_NM]
    + [f"C{r}_ARR" for r in RING_RADII_NM]
)
FLIGHT_LIST_DEPARTURE = {"AOBT", "ATOT", "RWY_DEP", "STND_DEP"} | {
    f"C{r}_DEP" for r in RING_RADII_NM
}
FLIGHT_LIST_ARRIVAL = {"ALDT", "AIBT", "RWY_ARR", "STND_ARR"} | {f"C{r}_ARR" for r in RING_RADII_NM}
MEASUREMENTS = ("Distance flown (NM)", "Time Passed (s)")
FL_PREFIX = "flight list: "
MEAS_PREFIX = "measurement: "


def item_side(item: str) -> str:
    """``departure``, ``arrival`` or ``any``: which flights at an airport could carry ``item``.

    Event items are the event type (with the direction for the ring
    crossings, ``xing-40nm inbound``, and the method for the take-off and
    landing times, ``ATOT (acdm)``); flight-list items start with
    ``flight list: ``, measurements with ``measurement: ``.
    """
    if item.startswith(FL_PREFIX):
        col = item[len(FL_PREFIX) :]
        if col in FLIGHT_LIST_DEPARTURE:
            return "departure"
        if col in FLIGHT_LIST_ARRIVAL:
            return "arrival"
        return "any"
    if item.startswith(MEAS_PREFIX):
        return "any"
    base = item.split(" (")[0]
    if re.match(r"^xing-[0-9]+nm ", base):
        return "departure" if base.endswith(" outbound") else "arrival"
    if base in DEPARTURE_TYPES:
        return "departure"
    if base in ARRIVAL_TYPES:
        return "arrival"
    return "any"


#: Airports counted as European: ICAO codes starting with E or L, and the
#: European codes under B, G and U (Iceland, Kosovo, the Canary Islands,
#: Ukraine, Armenia, Georgia, Azerbaijan).
EUROPEAN_PREFIXES = ("E", "L", "BI", "BK", "GC", "UK", "UD", "UG", "UB")


def is_european(icao) -> bool:
    """Whether an airport counts as European for the ranking (see :data:`EUROPEAN_PREFIXES`)."""
    if not isinstance(icao, str) or len(icao) != 4:
        return False
    return icao.upper().startswith(EUROPEAN_PREFIXES)


# --------------------------------------------------------------------------
# Labels and arithmetic (pandas)
# --------------------------------------------------------------------------


def _missing(x) -> bool:
    return x is None or (isinstance(x, float) and math.isnan(x))


def availability_label(pct):
    """``high`` (at least 80%), ``partial`` (50 to 80%), ``low`` (under 50%); None when unknown."""
    if _missing(pct):
        return None
    if pct >= HIGH_PCT:
        return "high"
    if pct >= PARTIAL_PCT:
        return "partial"
    return "low"


def accuracy_label(pct, reference_movements, compared) -> str:
    """``good`` / ``fair`` / ``limited`` from the share within 60 s (within 5 min against
    Network Manager's times, or the share equal).

    ``no reference`` when fewer than :data:`MIN_REFERENCE` reference
    movements exist; ``too few compared`` when the reference exists but fewer
    than :data:`MIN_COMPARED` values could be compared with it.
    """
    if _missing(reference_movements) or reference_movements < MIN_REFERENCE:
        return "no reference"
    if _missing(compared) or compared < MIN_COMPARED or _missing(pct):
        return "too few compared"
    if pct >= GOOD_PCT:
        return "good"
    if pct >= FAIR_PCT:
        return "fair"
    return "limited"


def _pct(n, base):
    return 100.0 * n / base if base else float("nan")


def time_stats(diffs) -> dict:
    """The accuracy measures of time differences in seconds (OPDI minus reference)."""
    d = np.asarray(diffs, dtype=float)
    d = d[~np.isnan(d)]
    a = np.abs(d)
    n = len(d)
    near = d[a <= 300]
    nan = float("nan")
    return {
        "compared": n,
        "within_30s_pct": _pct(int((a <= 30).sum()), n),
        "within_60s_pct": _pct(int((a <= 60).sum()), n),
        "within_300s_pct": _pct(int((a <= 300).sum()), n),
        "median_abs_diff_s": float(np.median(a)) if n else nan,
        "p90_abs_diff_s": float(np.percentile(a, 90)) if n else nan,
        "mean_signed_diff_within_300s_s": float(near.mean()) if len(near) else nan,
    }


def _with_refs(stats: pd.DataFrame, refs: pd.DataFrame, keys: list) -> pd.DataFrame:
    extra = [c for c in ("reference_tracked",) if c in refs.columns]
    out = refs[keys + ["reference_movements"] + extra].merge(stats, on=keys, how="outer")
    out["reference_movements"] = out["reference_movements"].fillna(0).astype(int)
    for c in ("found", "compared"):
        out[c] = out[c].fillna(0).astype(int)
    out["availability_ref_pct"] = [
        _pct(f, r) for f, r in zip(out["found"], out["reference_movements"])
    ]
    return out


def score_times(matched: pd.DataFrame, refs: pd.DataFrame, keys: list) -> pd.DataFrame:
    """Per group of ``keys``: records found, availability against the records, time accuracy.

    ``matched`` holds one row per OPDI value compared with a record:
    ``keys``, ``rec_key`` (one value per record) and ``diff_s``. ``refs``
    holds ``keys`` and ``reference_movements``. A record matched by several
    values is found once; each value is compared.
    """
    rows = []
    for k, g in matched.groupby(keys, sort=True, dropna=False):
        k = k if isinstance(k, tuple) else (k,)
        r = dict(zip(keys, k))
        r["found"] = int(g["rec_key"].nunique())
        r.update(time_stats(g["diff_s"].to_numpy()))
        rows.append(r)
    stats = pd.DataFrame(rows, columns=keys + ["found", *time_stats([]).keys()])
    return _with_refs(stats, refs, keys)


NO_NAME = {"NONE", "NAN", ""}


def _runway_key(x):
    if _missing(x):
        return None
    m = re.match(r"^0*([0-9]{1,2})([LRCG]?)$", str(x).strip().upper())
    if not m or not 1 <= int(m.group(1)) <= 36:
        return None
    return f"{int(m.group(1)):02d}{m.group(2)}"


def _stand_key(x):
    if _missing(x):
        return None
    s = re.sub(r"\s+", "", str(x)).upper()
    if s in NO_NAME:
        return None
    return s.lstrip("0") or "0"


def _plain_key(x):
    if _missing(x):
        return None
    s = str(x).strip().upper()
    return None if s in NO_NAME else s


_KEYS = {"runway": _runway_key, "stand": _stand_key, "airport": _plain_key, "type": _plain_key}


def record_runways(values: pd.DataFrame, runways: pd.DataFrame) -> pd.DataFrame:
    """The runway each record names, checked against the runways of its airport.

    ``values`` holds ``rec_apt`` (the airport) and ``rec_rwy`` (the runway
    designator the record gives); ``runways`` the runway table of OurAirports
    (``runways.csv``: ``airport_ident``, ``le_ident``, ``he_ident``,
    ``closed``). Returned: ``values`` with ``rwy_key``, the designator to
    compare with OPDI's, or None when the record names no runway of the
    airport. Three cases:

    - the record names one end of one of the airport's runways (open or
      closed): that designator, written as two digits and a side letter;
    - the record gives a number without a side letter (``31``) and exactly
      one open runway of the airport has an end with that number and a side
      letter (``31L``): that end;
    - otherwise the record value is not a runway of the airport (for example
      ``01`` in every record of an airport whose only runway is 17/35): None,
      and the record counts as naming no runway.

    An airport with no runway in the table keeps its record values as they
    are, since there is nothing to check them against.
    """
    rw = runways.copy()
    ends = pd.concat(
        [
            rw[["airport_ident", "le_ident", "closed"]].rename(columns={"le_ident": "end"}),
            rw[["airport_ident", "he_ident", "closed"]].rename(columns={"he_ident": "end"}),
        ],
        ignore_index=True,
    )
    ends["key"] = ends["end"].map(_runway_key)
    ends = ends[ends["key"].notna()]
    known = {a: set(g["key"]) for a, g in ends.groupby("airport_ident")}
    open_ends = ends[~ends["closed"].fillna(False).astype(bool)]
    by_number = {}
    for a, g in open_ends.groupby("airport_ident"):
        for k in sorted(set(g["key"])):
            if len(k) == 3:
                by_number.setdefault((a, k[:2]), []).append(k)

    def one(apt, value):
        key = _runway_key(value)
        if key is None or apt not in known:
            return key
        if key in known[apt]:
            return key
        sided = by_number.get((apt, key), []) if len(key) == 2 else []
        return sided[0] if len(sided) == 1 else None

    out = values.copy()
    keys = [one(a, v) for a, v in zip(out["rec_apt"], out["rec_rwy"])]
    out["rwy_key"] = pd.Series(keys, index=out.index, dtype=object)  # None stays None (pandas 3)
    return out


def agreement(named, recorded, kind: str) -> str:
    """``equal``, ``differs``, ``none named`` (OPDI gives none) or ``no record value``."""
    key = _KEYS[kind]
    r = key(recorded)
    if r is None:
        return "no record value"
    n = key(named)
    if n is None:
        return "none named"
    return "equal" if n == r else "differs"


def score_equal(frame: pd.DataFrame, refs: pd.DataFrame, keys: list, kind: str) -> pd.DataFrame:
    """Per group: records whose value OPDI names (found), and the share of them equal.

    ``frame`` holds one row per record matched to an OPDI flight, with
    ``named`` (OPDI's value) and ``recorded``. Records without a value are
    left out; ``refs`` counts the reference movements of each group.
    """
    f = frame.copy()
    f["verdict"] = [agreement(a, b, kind) for a, b in zip(f["named"], f["recorded"])]
    f = f[f["verdict"] != "no record value"]
    rows = []
    for k, g in f.groupby(keys, sort=True, dropna=False):
        k = k if isinstance(k, tuple) else (k,)
        r = dict(zip(keys, k))
        named = g[g["verdict"] != "none named"]
        r["found"] = len(named)
        r["compared"] = len(named)
        r["share_equal_pct"] = _pct(int((named["verdict"] == "equal").sum()), len(named))
        rows.append(r)
    stats = pd.DataFrame(rows, columns=keys + ["found", "compared", "share_equal_pct"])
    return _with_refs(stats, refs, keys)


SIDE_BASE = ("departure", "arrival", "any")


def own_availability(bases: pd.DataFrame, carriers: pd.DataFrame, items) -> pd.DataFrame:
    """Per airport and item: flights that could carry the item, flights that do, the share.

    ``bases``: ``airport``, ``side``, ``flights`` (departures, arrivals and
    all flights of the airport). ``carriers``: ``airport``, ``item``,
    ``carriers``. Every airport gets every item, with 0 where none carries it.
    """
    grid = pd.DataFrame({"item": list(items)})
    grid["side"] = grid["item"].map(item_side)
    grid = bases.merge(grid, on="side")
    out = grid.merge(carriers[["airport", "item", "carriers"]], on=["airport", "item"], how="left")
    out["flights_with_item"] = out["carriers"].fillna(0).astype(int)
    out = out.rename(columns={"flights": "flights_eligible"}).drop(columns="carriers")
    out["availability_own_pct"] = [
        _pct(c, b) for c, b in zip(out["flights_with_item"], out["flights_eligible"])
    ]
    return out


def day_spread(per_day: pd.DataFrame, keys: list, measures: list) -> pd.DataFrame:
    """Per key and measure: the value of each day, the spread (largest minus smallest), stability.

    A share (a measure ending in ``_pct``) is stable when it moves less than
    :data:`STABLE_POINTS` points; a time when it moves less than
    :data:`STABLE_SECONDS` s or less than :data:`STABLE_SHARE` of its middle value.
    """
    rows = []
    days = sorted(per_day["day"].unique())
    for k, g in per_day.groupby(keys, sort=True, dropna=False):
        k = k if isinstance(k, tuple) else (k,)
        for m in measures:
            vals = g.set_index("day")[m]
            r = dict(zip(keys, k))
            r["measure"] = m
            for d in days:
                r[d] = float(vals.get(d, float("nan")))
            v = np.array([r[d] for d in days], dtype=float)
            v = v[~np.isnan(v)]
            if len(v) < 2:
                continue
            spread = float(v.max() - v.min())
            r["spread"] = spread
            if m.endswith("_pct"):
                r["stable"] = spread < STABLE_POINTS
            else:
                r["stable"] = spread < max(STABLE_SECONDS, STABLE_SHARE * float(np.median(v)))
            rows.append(r)
    return pd.DataFrame(rows)


def top_airports(counts: pd.Series, n: int, europe_only: bool) -> pd.DataFrame:
    """The ``n`` airports with the most movements; ties by ICAO code."""
    c = counts[[is_european(a) for a in counts.index]] if europe_only else counts
    f = pd.DataFrame({"airport": c.index, "movements": c.to_numpy()})
    f = f.sort_values(["movements", "airport"], ascending=[False, True]).head(n)
    f["rank"] = np.arange(1, len(f) + 1)
    return f.reset_index(drop=True)



#: Scorecard record items -> (item here, reference it is compared with).
RECORD_ITEMS = {
    "AOBT": ("AOBT", "off-block time"),
    "AOBT (first seen on stand)": ("AOBT (first seen on stand)", "off-block time"),
    "AOBT (first seen on apron)": ("AOBT (first seen on apron)", "off-block time"),
    "AOBT (first seen on taxiway)": ("AOBT (first seen on taxiway)", "off-block time"),
    "AIBT": ("AIBT", "in-block time"),
    "ATOT": ("ATOT", "take-off time"),
    "ATOT (acdm)": ("ATOT (acdm)", "take-off time"),
    "ATOT (legacy)": ("ATOT (legacy)", "take-off time"),
    "ALDT": ("ALDT", "landing time"),
    "ALDT (acdm)": ("ALDT (acdm)", "landing time"),
    "ALDT (legacy)": ("ALDT (legacy)", "landing time"),
    "take-off-roll (vs take-off record)": ("take-off-roll", "take-off time"),
    "line-up (vs take-off record)": ("line-up", "take-off time"),
    "runway-vacated (vs landing record)": ("runway-vacated", "landing time"),
    "xing-runway-threshold (vs landing record)": ("xing-runway-threshold", "landing time"),
    "xing-40nm inbound": ("xing-40nm inbound", "40 NM crossing time"),
    "xing-100nm inbound": ("xing-100nm inbound", "100 NM crossing time"),
    "xing-40nm outbound": ("xing-40nm outbound", "40 NM crossing time"),
    "xing-100nm outbound": ("xing-100nm outbound", "100 NM crossing time"),
    "exit-parking_position (vs off-block record, nearest per record)": (
        "exit-parking_position",
        "off-block time (nearest event per record)",
    ),
    "entry-parking_position (vs in-block record, nearest per record)": (
        "entry-parking_position",
        "in-block time (nearest event per record)",
    ),
}
#: Record kind of each item compared with airport records.
RECORD_KIND = {
    "AOBT": "AOBT",
    "AOBT (first seen on stand)": "AOBT",
    "AOBT (first seen on apron)": "AOBT",
    "AOBT (first seen on taxiway)": "AOBT",
    "AIBT": "AIBT",
    "ATOT": "ATOT",
    "ATOT (acdm)": "ATOT",
    "ATOT (legacy)": "ATOT",
    "ALDT": "ALDT",
    "ALDT (acdm)": "ALDT",
    "ALDT (legacy)": "ALDT",
    "take-off-roll": "ATOT",
    "line-up": "ATOT",
    "runway-vacated": "ALDT",
    "xing-runway-threshold": "ALDT",
    "xing-40nm inbound": "C40_ARR",
    "xing-100nm inbound": "C100_ARR",
    "xing-40nm outbound": "C40_DEP",
    "xing-100nm outbound": "C100_DEP",
    "exit-parking_position": "AOBT",
    "entry-parking_position": "AIBT",
    FL_PREFIX + "AOBT": "AOBT",
    FL_PREFIX + "ATOT": "ATOT",
    FL_PREFIX + "ALDT": "ALDT",
    FL_PREFIX + "AIBT": "AIBT",
    FL_PREFIX + "C40_DEP": "C40_DEP",
    FL_PREFIX + "C100_DEP": "C100_DEP",
    FL_PREFIX + "C40_ARR": "C40_ARR",
    FL_PREFIX + "C100_ARR": "C100_ARR",
    FL_PREFIX + "RWY_DEP": "ATOT",
    FL_PREFIX + "RWY_ARR": "ALDT",
    FL_PREFIX + "STND_DEP": "AOBT",
    FL_PREFIX + "STND_ARR": "AIBT",
    "ATOT runway (info.runway)": "ATOT",
    "ALDT runway (info.runway)": "ALDT",
    "AOBT stand (info.stand)": "AOBT",
    "AIBT stand (info.stand)": "AIBT",
}
#: Flight-list columns compared with airport records: column -> (record kind,
#: column OPDI matches the record on when the column itself is empty).
FL_RECORD_COLUMNS = {
    "AOBT": ("AOBT", ("fl_aobt", "fl_atot", "fs")),
    "ATOT": ("ATOT", ("fl_atot", "fl_aobt", "fs")),
    "ALDT": ("ALDT", ("fl_aldt", "fl_aibt", "ls")),
    "AIBT": ("AIBT", ("fl_aibt", "fl_aldt", "ls")),
    "C40_DEP": ("C40_DEP", ("c40_dep", "fl_atot", "fs")),
    "C100_DEP": ("C100_DEP", ("c100_dep", "fl_atot", "fs")),
    "C40_ARR": ("C40_ARR", ("c40_arr", "fl_aldt", "ls")),
    "C100_ARR": ("C100_ARR", ("c100_arr", "fl_aldt", "ls")),
}


# --------------------------------------------------------------------------
# tables (pandas): the staged CSVs
# --------------------------------------------------------------------------

APDF = "airport records"
NM = "Network Manager"
NONE = "no reference"
#: Items compared with Network Manager at every airport.
NM_ITEMS = {
    FL_PREFIX + "ADEP": ("departure", "departure airport", "airport"),
    FL_PREFIX + "ADES": ("arrival", "destination airport", "airport"),
    FL_PREFIX + "TYPECODE": ("departure", "aircraft type", "type"),
    MEAS_PREFIX + "Distance flown (NM)": ("departure", "route length", "ratio"),
}
#: Times compared with Network Manager where an airport has no airport records.
NM_TIME_ITEMS = {"ATOT", "ALDT", FL_PREFIX + "ATOT", FL_PREFIX + "ALDT"}
#: Network Manager's take-off and landing times are estimates (its take-off
#: time is the off-block time plus a taxi time; outside Europe its landing
#: times of the flights from Europe are often minutes off). They are judged
#: by the share within this many seconds, not within 60 s as airport records.
NM_TIME_TOLERANCE_S = 300
NM_TIME_MEASURE = "share within 5 min"


def nm_time_applies(item: str, airport, record_airports: set) -> bool:
    """Whether a Network Manager time of ``item`` is the reference at ``airport``:
    at every airport without airport records, in Europe and outside it."""
    return airport not in record_airports
#: Items compared for equality with airport records: item -> (record kind, extract source,
#: OPDI column, record column, count of records with a value, comparison).
APDF_EQUAL = {
    "ATOT runway (info.runway)": ("ATOT", "events", "runway", "rec_rwy", "with_runway", "runway"),
    "ALDT runway (info.runway)": ("ALDT", "events", "runway", "rec_rwy", "with_runway", "runway"),
    "AOBT stand (info.stand)": ("AOBT", "events", "stand", "rec_stand", "with_stand", "stand"),
    "AIBT stand (info.stand)": ("AIBT", "events", "stand", "rec_stand", "with_stand", "stand"),
    FL_PREFIX + "RWY_DEP": ("ATOT", "ATOT", "named_rwy", "rec_rwy", "with_runway", "runway"),
    FL_PREFIX + "RWY_ARR": ("ALDT", "ALDT", "named_rwy", "rec_rwy", "with_runway", "runway"),
    FL_PREFIX + "STND_DEP": ("AOBT", "AOBT", "named_stand", "rec_stand", "with_stand", "stand"),
    FL_PREFIX + "STND_ARR": ("AIBT", "AIBT", "named_stand", "rec_stand", "with_stand", "stand"),
}
FL_TIME_COLUMNS = ("AOBT", "ATOT", "ALDT", "AIBT", "C40_DEP", "C100_DEP", "C40_ARR", "C100_ARR")
RECORD_TEXT = {
    "AOBT": "off-block time",
    "ATOT": "take-off time",
    "ALDT": "landing time",
    "AIBT": "in-block time",
    "C40_DEP": "40 NM crossing time",
    "C100_DEP": "100 NM crossing time",
    "C40_ARR": "40 NM crossing time",
    "C100_ARR": "100 NM crossing time",
}
EXTRACT_TABLES = (
    "apdf_events",
    "apdf_records",
    "apdf_flight_list",
    "nm",
    "nm_counts",
    "own_bases",
    "own_carriers",
    "own_pooled",
)


def item_kind(item: str) -> str:
    """``flight list``, ``measurement`` or ``event``."""
    if item.startswith(FL_PREFIX):
        return "flight list"
    if item.startswith(MEAS_PREFIX):
        return "measurement"
    return "event"


def reference_for(item: str, has_records: bool, european: bool):
    """The reference an item is scored against at one airport, or None.

    Departure and destination airport, aircraft type and distance flown:
    Network Manager everywhere. Times, runways and stands: the airport
    records where the airport has them; where it has none, take-off and
    landing times are compared with Network Manager, in Europe and outside it
    (judged within :data:`NM_TIME_TOLERANCE_S`).
    """
    if item in NM_ITEMS:
        return NM
    if item in RECORD_KIND:
        if has_records:
            return APDF
        if item in NM_TIME_ITEMS:
            return NM
    return None


def load_extracts(days, folder: Path, airports: pd.DataFrame) -> dict:
    """The extract tables of ``days`` (each with a ``day`` column), read from ``folder/<day>/``.

    ``airports`` is OurAirports' airport table (``airport``, ``name``,
    ``iso_country``), which gives the names and countries of the tables.
    """
    out = {}
    for name in EXTRACT_TABLES:
        out[name] = pd.concat(
            [pd.read_parquet(folder / d / f"{name}.parquet").assign(day=d) for d in days],
            ignore_index=True,
        )
    out["airports"] = airports
    out["meta"] = {d: json.loads((folder / d / "meta.json").read_text()) for d in days}
    return out


def pooled_label(n_days: int) -> str:
    """The ``days`` value of the rows of all days together: ``all three days``, ``all 31 days``."""
    return "all three days" if n_days == 3 else f"all {n_days} days"


def comparisons(x: dict) -> dict:
    """Long frames of every comparison: times, equal values, distance ratios, reference counts.

    Every frame has ``day``, ``item``, ``reference`` and ``airport``.
    """
    ev = x["apdf_events"].copy()
    ev["item"] = ev["item"].map(lambda i: RECORD_ITEMS[i][0])
    ev["airport"] = ev["rec_apt"]
    ev["rec_key"] = ev["day"] + "|" + ev["rec_key"]
    times = [
        ev.assign(reference=APDF)[["day", "item", "reference", "airport", "rec_key", "diff_s"]]
    ]
    fl = x["apdf_flight_list"].copy()
    fl["airport"] = fl["rec_apt"]
    fl["rec_key"] = fl["day"] + "|" + fl["rec_key"]
    t = fl[fl["column"].isin(FL_TIME_COLUMNS) & fl["diff_s"].notna()].copy()
    t["item"] = FL_PREFIX + t["column"]
    times.append(
        t.assign(reference=APDF)[["day", "item", "reference", "airport", "rec_key", "diff_s"]]
    )
    nm = x["nm"].reset_index(drop=True).copy()
    nm["rec_key"] = nm["day"] + "|nm|" + nm.index.astype(str)
    for item, col, apt in (
        ("ATOT", "ev_atot_diff_s", "nm_adep"),
        (FL_PREFIX + "ATOT", "fl_atot_diff_s", "nm_adep"),
        ("ALDT", "ev_aldt_diff_s", "nm_ades"),
        (FL_PREFIX + "ALDT", "fl_aldt_diff_s", "nm_ades"),
    ):
        g = nm[nm[col].notna()]
        times.append(
            pd.DataFrame(
                {
                    "day": g["day"],
                    "item": item,
                    "reference": NM,
                    "airport": g[apt],
                    "rec_key": g["rec_key"],
                    "diff_s": g[col],
                }
            )
        )
    times = pd.concat(times, ignore_index=True)

    equals = []
    for item, (_kind, src, named, rec, _w, how) in APDF_EQUAL.items():
        if src == "events":
            g = ev[ev["item"] == item.split(" ")[0]]
        else:
            g = fl[fl["column"] == src]
        equals.append(
            pd.DataFrame(
                {
                    "day": g["day"],
                    "item": item,
                    "reference": APDF,
                    "airport": g["airport"],
                    "named": g[named],
                    "recorded": g[rec],
                    "how": how,
                }
            )
        )
    for item, (side, _text, how) in NM_ITEMS.items():
        if how == "ratio":
            continue
        apt = "nm_adep" if side == "departure" else "nm_ades"
        named = {"airport": "adep" if side == "departure" else "ades", "type": "typecode"}[how]
        rec = {"airport": apt, "type": "nm_type"}[how]
        equals.append(
            pd.DataFrame(
                {
                    "day": nm["day"],
                    "item": item,
                    "reference": NM,
                    "airport": nm[apt],
                    "named": nm[named].where(nm["matched"]),
                    "recorded": nm[rec],
                    "how": how,
                }
            )
        )
    equals = pd.concat(equals, ignore_index=True)

    r = nm[nm["route_nm"].notna() & (nm["route_nm"] > 0)]
    ratios = pd.DataFrame(
        {
            "day": r["day"],
            "item": MEAS_PREFIX + "Distance flown (NM)",
            "reference": NM,
            "airport": r["nm_adep"],
            "ratio": r["distance_nm"] / r["route_nm"],
        }
    )

    rc = x["apdf_records"]
    refs = []
    for item, kind in RECORD_KIND.items():
        g = rc[rc["kind"] == kind]
        col = APDF_EQUAL[item][4] if item in APDF_EQUAL else "reference_movements"
        refs.append(
            pd.DataFrame(
                {
                    "day": g["day"],
                    "item": item,
                    "reference": APDF,
                    "airport": g["rec_apt"],
                    "reference_movements": g[col].fillna(0).astype(int),
                    "reference_tracked": g["reference_tracked"].fillna(0).astype(int),
                }
            )
        )
    for item, (side, _text, how) in NM_ITEMS.items():
        apt = "nm_adep" if side == "departure" else "nm_ades"
        src = r if how == "ratio" else nm
        g = src.groupby(["day", apt]).size().rename("reference_movements").reset_index()
        refs.append(g.rename(columns={apt: "airport"}).assign(item=item, reference=NM))
    for item in NM_TIME_ITEMS:
        apt = "nm_adep" if "ATOT" in item else "nm_ades"
        g = nm.groupby(["day", apt]).size().rename("reference_movements").reset_index()
        refs.append(g.rename(columns={apt: "airport"}).assign(item=item, reference=NM))
    refs = pd.concat(refs, ignore_index=True)
    return {"times": times, "equals": equals, "ratios": ratios, "refs": refs}


def score_ratios(frame: pd.DataFrame, refs: pd.DataFrame, keys: list) -> pd.DataFrame:
    """Distance flown against the route length: median ratio and share within 10%."""
    rows = []
    for k, g in frame.groupby(keys, sort=True, dropna=False):
        k = k if isinstance(k, tuple) else (k,)
        v = g["ratio"].dropna().to_numpy(dtype=float)
        r = dict(zip(keys, k))
        r["found"] = r["compared"] = len(v)
        r["median_ratio"] = float(np.median(v)) if len(v) else float("nan")
        r["within_10pct_pct"] = _pct(int((np.abs(v - 1) <= 0.1).sum()), len(v))
        rows.append(r)
    stats = pd.DataFrame(
        rows, columns=keys + ["found", "compared", "median_ratio", "within_10pct_pct"]
    )
    return _with_refs(stats, refs, keys)


def score_all(cmp: dict, keys: list, keep=None) -> pd.DataFrame:
    """Every comparison scored per group of ``keys`` (which include ``item`` and ``reference``).

    ``keep``, when given, is a function of a frame returning the rows to keep
    (applied to the comparisons and to the reference counts alike).
    """

    def sel(f):
        return f[keep(f)] if keep is not None else f

    refs = (
        sel(cmp["refs"])
        .groupby(keys, as_index=False, dropna=False)[["reference_movements", "reference_tracked"]]
        .sum(min_count=1)
    )
    parts = []
    t = sel(cmp["times"])
    time_items = set(t["item"]) | {i for i in RECORD_KIND if i not in APDF_EQUAL} | NM_TIME_ITEMS
    rt = refs[refs["item"].isin(time_items)]
    tt = score_times(t, rt, keys)
    # Airport records within 60 s; Network Manager's times are estimates: within 5 min.
    tt["accuracy_measure"] = np.where(tt["reference"] == NM, NM_TIME_MEASURE, "share within 60 s")
    parts.append(tt)
    e = sel(cmp["equals"])
    for how in ("runway", "stand", "airport", "type"):
        g = e[e["how"] == how]
        items = (
            set(g["item"])
            | {i for i, v in APDF_EQUAL.items() if v[5] == how}
            | {i for i, v in NM_ITEMS.items() if v[2] == how}
        )
        re_ = refs[refs["item"].isin(items)]
        parts.append(score_equal(g, re_, keys, how).assign(accuracy_measure="share equal"))
    rr = refs[refs["item"] == MEAS_PREFIX + "Distance flown (NM)"]
    parts.append(
        score_ratios(sel(cmp["ratios"]), rr, keys).assign(
            accuracy_measure="share within 10% of the route length"
        )
    )
    out = pd.concat(parts, ignore_index=True)
    out["accuracy_value_pct"] = out["within_60s_pct"].where(
        out["accuracy_measure"] == "share within 60 s",
        out["within_300s_pct"].where(
            out["accuracy_measure"] == NM_TIME_MEASURE,
            out["share_equal_pct"].where(
                out["accuracy_measure"] == "share equal", out["within_10pct_pct"]
            ),
        ),
    )
    out["accuracy_label"] = [
        accuracy_label(v, r, c)
        for v, r, c in zip(out["accuracy_value_pct"], out["reference_movements"], out["compared"])
    ]
    out["availability_ref_label"] = out["availability_ref_pct"].map(availability_label)
    return out


def compared_with(item: str, reference: str) -> str:
    """What the reference value is, in words."""
    if reference == NM:
        if item in NM_ITEMS:
            return NM_ITEMS[item][1]
        return "take-off time (off-block + taxi time)" if "ATOT" in item else "landing time"
    if item in RECORD_ITEMS.values() or item in {v[0] for v in RECORD_ITEMS.values()}:
        for v in RECORD_ITEMS.values():
            if v[0] == item:
                return v[1]
    if item in APDF_EQUAL:
        return "runway" if APDF_EQUAL[item][5] == "runway" else "stand"
    kind = RECORD_KIND.get(item)
    return RECORD_TEXT.get(kind, "")


#: Measure columns of the staged tables, in order.
SCORE_COLUMNS = [
    "reference_movements",
    "reference_tracked",
    "found",
    "availability_ref_pct",
    "availability_ref_label",
    "compared",
    "within_30s_pct",
    "within_60s_pct",
    "within_300s_pct",
    "median_abs_diff_s",
    "p90_abs_diff_s",
    "mean_signed_diff_within_300s_s",
    "share_equal_pct",
    "median_ratio",
    "within_10pct_pct",
    "accuracy_measure",
    "accuracy_value_pct",
    "accuracy_label",
]
OWN_COLUMNS = [
    "flights_eligible",
    "flights_with_item",
    "availability_own_pct",
    "availability_own_label",
]


def _own_pooled(x: dict, days) -> pd.DataFrame:
    p = x["own_pooled"]
    p = p[p["day"].isin(days)]
    g = p.groupby("item", as_index=False)[["values", "flights_eligible", "flights_with_item"]].sum()
    g["values_per_day"] = g["values"] / len(days)
    g["availability_own_pct"] = [
        _pct(c, b) for c, b in zip(g["flights_with_item"], g["flights_eligible"])
    ]
    g["availability_own_label"] = g["availability_own_pct"].map(availability_label)
    return g


def item_table(x: dict, cmp: dict, days, label: str, record_airports: set) -> pd.DataFrame:
    """``item_accuracy`` rows of one set of days: one row per item and reference."""
    own = _own_pooled(x, days)

    def keep(f):
        ok = f["day"].isin(days)
        nm_time = (f["reference"] == NM) & f["item"].isin(NM_TIME_ITEMS)
        applies = pd.Series([nm_time_applies(i, a, record_airports) for i, a in zip(f["item"], f["airport"])],
                            index=f.index, dtype=bool)
        return ok & (~nm_time | applies)

    sc = score_all(cmp, ["item", "reference"], keep)
    sc = sc[(sc["reference_movements"] > 0) | (sc["found"] > 0)]
    items = sorted(set(own["item"]) | set(sc["item"]))
    rows = pd.DataFrame({"item": items})
    rows = rows.merge(sc, on="item", how="left")
    rows["reference"] = rows["reference"].fillna(NONE)
    rows = rows.merge(own, on="item", how="left")
    rows.insert(0, "days", label)
    rows["kind"] = rows["item"].map(item_kind)
    rows["side"] = rows["item"].map(item_side)
    rows["compared_with"] = [
        compared_with(i, r) if r != NONE else "" for i, r in zip(rows["item"], rows["reference"])
    ]
    rows.loc[rows["reference"] == NONE, "accuracy_label"] = NONE
    rows["reference_scope"] = np.select(
        [
            rows["reference"] == APDF,
            (rows["reference"] == NM) & rows["item"].isin(NM_TIME_ITEMS),
            rows["reference"] == NM,
        ],
        [
            "movements at the airports with airport records",
            "flights at airports without airport records (outside Europe: the flights to "
            "and from Europe)",
            "flights in Network Manager's records (in or through European airspace)",
        ],
        default="",
    )
    cols = (
        ["days", "item", "kind", "side", "values", "values_per_day"]
        + OWN_COLUMNS
        + ["reference", "compared_with", "reference_scope"]
        + SCORE_COLUMNS
    )
    return rows[cols].sort_values(["kind", "item", "reference"]).reset_index(drop=True)


def airport_table(
    x: dict,
    cmp: dict,
    airports: pd.DataFrame,
    record_airports: set,
) -> pd.DataFrame:
    """Per airport of ``airports`` (``airport``, ``rank``) and item: availability and accuracy."""
    days = sorted(x["own_bases"]["day"].unique())
    bases = x["own_bases"].groupby(["airport", "side"], as_index=False)["flights"].sum()
    carriers = x["own_carriers"].groupby(["airport", "item"], as_index=False)["carriers"].sum()
    items = sorted(i for i in x["own_pooled"]["item"].unique() if " (" not in i)
    items += [i for i in APDF_EQUAL if i not in items]
    own = own_availability(bases[bases["airport"].isin(airports["airport"])], carriers, items)
    own["availability_own_label"] = own["availability_own_pct"].map(availability_label)
    eq = pd.DataFrame({"item": [i for i in APDF_EQUAL]})
    eq["side"] = eq["item"].map(item_side)
    sc = score_all(
        cmp,
        ["item", "reference", "airport"],
        lambda f: f["airport"].isin(airports["airport"]) & f["day"].isin(days),
    )
    out = airports[["rank", "airport"]].merge(pd.DataFrame({"item": items}), how="cross")
    out = out.merge(own.drop(columns="side"), on=["airport", "item"], how="left")
    # A runway or stand named in an event is a property of that event: its
    # availability among OPDI's flights is the event's own row.
    named_in_event = [i for i in APDF_EQUAL if not i.startswith(FL_PREFIX)]
    out.loc[out["item"].isin(named_in_event), OWN_COLUMNS] = np.nan
    out["has_airport_records"] = out["airport"].isin(record_airports)
    out["in_europe"] = out["airport"].map(is_european)
    out["reference"] = [
        reference_for(i, h, e) or NONE
        for i, h, e in zip(out["item"], out["has_airport_records"], out["in_europe"])
    ]
    out = out.merge(sc, on=["item", "reference", "airport"], how="left")
    out.loc[out["reference"] == NONE, "accuracy_label"] = NONE
    fill = out["reference"] != NONE
    out.loc[fill, "reference_movements"] = out.loc[fill, "reference_movements"].fillna(0)
    out.loc[fill & out["accuracy_label"].isna(), "accuracy_label"] = NONE
    out["kind"] = out["item"].map(item_kind)
    out["side"] = out["item"].map(item_side)
    out["compared_with"] = [
        compared_with(i, r) if r != NONE else "" for i, r in zip(out["item"], out["reference"])
    ]
    return out



def countries(path: Path = COUNTRY_CONTINENT_CSV) -> pd.DataFrame:
    """OurAirports' countries: ``country`` (ISO code), ``country_name``, ``continent`` (a name)."""
    c = pd.read_csv(path, keep_default_na=False)
    return pd.DataFrame(
        {
            "country": c["country"],
            "country_name": c["name"],
            "continent": c["continent"].map(CONTINENT_NAMES),
        }
    )


def airport_regions(x: dict, codes) -> pd.DataFrame:
    """The country and continent of each airport in ``codes``.

    The country is OurAirports' ``iso_country``. The continent is
    OurAirports' continent of that country, except that every airport the
    pages count as European (:func:`is_european`, the rule of the European
    list and of the references) is in Europe, whatever its country.
    """
    a = x["airports"].drop_duplicates("airport").set_index("airport")["iso_country"]
    out = pd.DataFrame({"airport": pd.Series(list(codes), dtype=object)})
    out["country"] = out["airport"].map(a)
    out = out.merge(countries(), on="country", how="left")
    out.loc[out["airport"].map(is_european), "continent"] = "Europe"
    return out


def region_table(x: dict, cmp: dict, record_airports: set, regions: pd.DataFrame, by: str):
    """Per region and item: availability and accuracy over all the region's airports.

    ``regions`` has ``airport`` and the column ``by`` (``continent`` or
    ``country``). OPDI's flights are counted at each airport they use, as in
    :func:`airport_table`, and summed over the region's airports. The
    references are chosen as in :func:`item_table`: airport records where
    an airport sends them, Network Manager take-off and landing times at the
    airports that do not, in Europe and outside it.
    """
    days = sorted(x["own_bases"]["day"].unique())
    where = regions.dropna(subset=[by]).set_index("airport")[by]

    def regional(f, cols, value):
        f = f.assign(**{by: f["airport"].map(where)}).dropna(subset=[by])
        return f.groupby([by] + cols, as_index=False)[value].sum()

    bases = regional(x["own_bases"], ["side"], "flights").rename(columns={by: "airport"})
    carriers = regional(x["own_carriers"], ["item"], "carriers").rename(columns={by: "airport"})
    items = sorted(i for i in x["own_pooled"]["item"].unique() if " (" not in i)
    items += [i for i in APDF_EQUAL if i not in items]
    own = own_availability(bases, carriers, items).rename(columns={"airport": by})
    own["availability_own_label"] = own["availability_own_pct"].map(availability_label)

    def keep(f):
        nm_time = (f["reference"] == NM) & f["item"].isin(NM_TIME_ITEMS)
        applies = pd.Series([nm_time_applies(i, a, record_airports) for i, a in zip(f["item"], f["airport"])],
                            index=f.index, dtype=bool)
        return f["day"].isin(days) & f["airport"].isin(where.index) & (~nm_time | applies)

    regional_cmp = {
        k: v.assign(**{by: v["airport"].map(where)}) if isinstance(v, pd.DataFrame) and "airport" in v else v
        for k, v in cmp.items()
    }
    sc = score_all(regional_cmp, ["item", "reference", by], keep)
    sc = sc[(sc["reference_movements"] > 0) | (sc["found"] > 0)]
    out = own.drop(columns="side").merge(sc, on=[by, "item"], how="left")
    # As in airport_table (a change from the benchmark, which left these at
    # 0 %): a runway or stand named in an event is a property of that event,
    # and its availability among OPDI's flights is the event's own row.
    named_in_event = [i for i in APDF_EQUAL if not i.startswith(FL_PREFIX)]
    out.loc[out["item"].isin(named_in_event), OWN_COLUMNS] = np.nan
    out["reference"] = out["reference"].fillna(NONE)
    out.loc[out["reference"] == NONE, "accuracy_label"] = NONE
    fill = out["reference"] != NONE
    out.loc[fill & out["accuracy_label"].isna(), "accuracy_label"] = NONE
    out["kind"] = out["item"].map(item_kind)
    out["side"] = out["item"].map(item_side)
    out["compared_with"] = [
        compared_with(i, r) if r != NONE else "" for i, r in zip(out["item"], out["reference"])
    ]
    return out.sort_values([by, "kind", "item", "reference"]).reset_index(drop=True)


def all_airports(x: dict, min_movements: int = MIN_AIRPORT_MOVEMENTS) -> pd.DataFrame:
    """Every airport with at least ``min_movements`` movements, with its ranks.

    Movements are OPDI's departures and arrivals; for a European airport the
    Network Manager count is used when it is larger (OPDI misses flights where
    reception is poor). ``rank`` is over all airports, ``rank_in_continent``
    and ``rank_in_country`` within its continent and country.
    """
    b = x["own_bases"]
    opdi = b[b["side"] != "any"].groupby("airport")["flights"].sum()
    nmc = x["nm_counts"].groupby("airport")["nm_flights"].sum()
    f = pd.DataFrame({"opdi_movements": opdi}).join(
        pd.DataFrame({"nm_movements": nmc}), how="outer"
    ).fillna(0)
    f.index.name = "airport"
    f = f.reset_index()
    eu = f["airport"].map(is_european)
    f["movements"] = np.where(eu, f[["opdi_movements", "nm_movements"]].max(axis=1), f["opdi_movements"])
    f = f[f["movements"] >= min_movements]
    f = f.merge(airport_regions(x, f["airport"]), on="airport", how="left")
    f = f.sort_values(["movements", "airport"], ascending=[False, True]).reset_index(drop=True)
    f["rank"] = np.arange(1, len(f) + 1)
    for col, by in (("rank_in_continent", "continent"), ("rank_in_country", "country")):
        f[col] = f.groupby(by, dropna=False).cumcount() + 1
    return f


def airport_names(x: dict, codes) -> pd.DataFrame:
    a = x["airports"].set_index("airport")
    return pd.DataFrame(
        {
            "airport": list(codes),
            "name": [a["name"].get(c) if c in a.index else None for c in codes],
            "country": [a["iso_country"].get(c) if c in a.index else None for c in codes],
        }
    )


EUROPE_COLUMNS = [
    "rank",
    "airport",
    "name",
    "country",
    "nm_movements",
    "has_airport_records",
    "item",
    "kind",
    "side",
    "flights_eligible",
    "flights_with_item",
    "availability_own_pct",
    "availability_own_label",
    "reference",
    "compared_with",
    "reference_movements",
    "found",
    "availability_ref_pct",
    "availability_ref_label",
    "compared",
    "within_60s_pct",
    "median_abs_diff_s",
    "p90_abs_diff_s",
    "share_equal_pct",
    "median_ratio",
    "within_10pct_pct",
    "accuracy_measure",
    "accuracy_value_pct",
    "accuracy_label",
]
WORLD_COLUMNS = [
    "rank",
    "airport",
    "name",
    "country",
    "opdi_movements",
    "in_europe",
    "has_airport_records",
    "reference_note",
    "item",
    "kind",
    "side",
    "flights_eligible",
    "flights_with_item",
    "availability_own_pct",
    "availability_own_label",
    "reference",
    "compared_with",
    "reference_movements",
    "found",
    "availability_ref_pct",
    "availability_ref_label",
    "compared",
    "within_60s_pct",
    "median_abs_diff_s",
    "share_equal_pct",
    "accuracy_measure",
    "accuracy_value_pct",
    "accuracy_label",
]

#: Columns of airport_accuracy_all.csv: every airport with enough movements.
ALL_AIRPORT_COLUMNS = [
    "rank",
    "rank_in_continent",
    "rank_in_country",
    "airport",
    "name",
    "country",
    "country_name",
    "continent",
    "movements",
    "opdi_movements",
    "nm_movements",
    "in_europe",
    "has_airport_records",
    "reference_note",
    "item",
    "kind",
    "side",
    "flights_eligible",
    "flights_with_item",
    "availability_own_pct",
    "availability_own_label",
    "reference",
    "compared_with",
    "reference_movements",
    "found",
    "availability_ref_pct",
    "availability_ref_label",
    "compared",
    "within_60s_pct",
    "median_abs_diff_s",
    "p90_abs_diff_s",
    "share_equal_pct",
    "within_10pct_pct",
    "accuracy_measure",
    "accuracy_value_pct",
    "accuracy_label",
]

#: Columns of region_accuracy.csv: the totals per continent and per country.
REGION_COLUMNS = [
    "region_type",
    "region",
    "region_name",
    "item",
    "kind",
    "side",
    "flights_eligible",
    "flights_with_item",
    "availability_own_pct",
    "availability_own_label",
    "reference",
    "compared_with",
    "reference_movements",
    "found",
    "availability_ref_pct",
    "availability_ref_label",
    "compared",
    "within_60s_pct",
    "median_abs_diff_s",
    "p90_abs_diff_s",
    "share_equal_pct",
    "within_10pct_pct",
    "accuracy_measure",
    "accuracy_value_pct",
    "accuracy_label",
]


def reference_note(in_europe: bool, has_records: bool) -> str:
    if has_records:
        return "airport records and Network Manager"
    if in_europe:
        return "no airport records; Network Manager only"
    return (
        "outside Europe: no airport records; Network Manager covers only its flights to and "
        "from Europe (departure and destination airport, aircraft type, take-off and "
        "landing time)"
    )


def build_tables(x: dict) -> dict:
    """Every staged table from the loaded extracts."""
    days = sorted(x["meta"])
    cmp = comparisons(x)
    rc = x["apdf_records"]
    record_airports = set(rc.loc[rc["reference_movements"] > 0, "rec_apt"])
    together = pooled_label(len(days))
    items = [item_table(x, cmp, days, together, record_airports)]
    items += [item_table(x, cmp, [d], d, record_airports) for d in days]
    item_acc = pd.concat(items, ignore_index=True)

    nmc = x["nm_counts"].groupby("airport")["nm_flights"].sum()
    eu = top_airports(nmc, TOP_N, europe_only=True)
    eu_tab = airport_table(x, cmp, eu, record_airports).merge(
        eu[["airport", "movements"]].rename(columns={"movements": "nm_movements"}), on="airport"
    )
    eu_tab = eu_tab.merge(airport_names(x, eu["airport"]), on="airport")
    eu_tab = eu_tab[EUROPE_COLUMNS].sort_values(["rank", "kind", "item"]).reset_index(drop=True)

    b = x["own_bases"]
    opdi = b[b["side"] != "any"].groupby("airport")["flights"].sum()
    world = top_airports(opdi, TOP_N, europe_only=False)
    w_tab = airport_table(x, cmp, world, record_airports).merge(
        world[["airport", "movements"]].rename(columns={"movements": "opdi_movements"}),
        on="airport",
    )
    w_tab = w_tab.merge(airport_names(x, world["airport"]), on="airport")
    w_tab["reference_note"] = [
        reference_note(e, h) for e, h in zip(w_tab["in_europe"], w_tab["has_airport_records"])
    ]
    w_tab = w_tab[WORLD_COLUMNS].sort_values(["rank", "kind", "item"]).reset_index(drop=True)

    per_day = item_acc[item_acc["days"] != together].rename(columns={"days": "day"})
    spread = day_spread(
        per_day,
        ["item", "reference"],
        [
            "availability_own_pct",
            "availability_ref_pct",
            "within_60s_pct",
            "median_abs_diff_s",
            "share_equal_pct",
        ],
    )
    spread = spread.dropna(subset=["spread"]) if len(spread) else spread
    if not len(spread):  # one day only: no spread, but the file keeps its columns
        spread = pd.DataFrame(columns=["item", "reference", "measure", *days, "spread", "stable"])

    codes = list(dict.fromkeys(list(eu["airport"]) + list(world["airport"])))
    ap = airport_names(x, codes)
    ap["rank_europe"] = ap["airport"].map(dict(zip(eu["airport"], eu["rank"])))
    ap["rank_world"] = ap["airport"].map(dict(zip(world["airport"], world["rank"])))
    ap["nm_movements"] = ap["airport"].map(nmc).fillna(0).astype(int)
    ap["opdi_movements"] = ap["airport"].map(opdi).fillna(0).astype(int)
    ap["airport_record_movements"] = (
        ap["airport"]
        .map(rc[rc["kind"].isin(["ATOT", "ALDT"])].groupby("rec_apt")["movements_all"].sum())
        .fillna(0)
        .astype(int)
    )
    ap["has_airport_records"] = ap["airport"].isin(record_airports)
    ap["in_europe"] = ap["airport"].map(is_european)
    own_all = pd.concat([eu_tab, w_tab])[["airport", "item", "availability_own_pct"]]
    own_all = own_all.drop_duplicates(["airport", "item"]).set_index(["airport", "item"])[
        "availability_own_pct"
    ]
    for col, item in (
        ("departures_with_off_block_pct", "AOBT"),
        ("departures_with_line_up_pct", "line-up"),
        ("departures_with_stand_pct", FL_PREFIX + "STND_DEP"),
        ("departures_with_take_off_pct", "ATOT"),
        ("arrivals_with_landing_pct", "ALDT"),
        ("arrivals_with_in_block_pct", "AIBT"),
    ):
        ap[col] = [own_all.get((a, item), float("nan")) for a in ap["airport"]]
    ap = ap.sort_values(["rank_europe", "rank_world"]).reset_index(drop=True)
    # Every airport, and the totals per continent and per country.
    every = all_airports(x)
    if len(every):
        all_tab = airport_table(x, cmp, every[["airport", "rank"]], record_airports)
        all_tab = all_tab.merge(
            every.drop(columns="rank"), on="airport", how="left"
        ).merge(airport_names(x, every["airport"])[["airport", "name"]], on="airport", how="left")
        all_tab["reference_note"] = [
            reference_note(e, h) for e, h in zip(all_tab["in_europe"], all_tab["has_airport_records"])
        ]
        all_tab = all_tab[ALL_AIRPORT_COLUMNS].sort_values(["rank", "kind", "item"])
        all_tab = all_tab.reset_index(drop=True)
    else:  # no airport with enough movements (only in very small test data)
        all_tab = pd.DataFrame(columns=ALL_AIRPORT_COLUMNS)

    regions = airport_regions(x, sorted(set(x["own_bases"]["airport"])))
    by_region = []
    for by in ("continent", "country"):
        t = region_table(x, cmp, record_airports, regions, by).rename(columns={by: "region"})
        t.insert(0, "region_type", by)
        by_region.append(t)
    region_acc = pd.concat(by_region, ignore_index=True)
    names = countries().set_index("country")["country_name"]
    region_acc["region_name"] = np.where(
        region_acc["region_type"] == "country", region_acc["region"].map(names), region_acc["region"]
    )
    region_acc = region_acc[REGION_COLUMNS]

    return {
        "item_accuracy.csv": item_acc,
        "airport_accuracy_europe.csv": eu_tab,
        "airport_accuracy_world.csv": w_tab,
        "day_spread.csv": spread,
        "airports.csv": ap,
        "airport_accuracy_all.csv": all_tab,
        "region_accuracy.csv": region_acc,
    }
