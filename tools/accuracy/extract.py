"""The extract step: one day of published OPDI files into small local tables (DuckDB).

For one day this reads the published flight list and flight events from the
store, and the reference files of the day's month, and writes into
``data/accuracy-work/<release>/<day>/`` the tables the scoring step needs.
They hold counts and differences only, no flight or call sign:

``apdf_events``
    OPDI events (take-off, landing, off-block, in-block, line-up, ...)
    compared with the airport record of the same aircraft, call sign and
    airport: one row per event and its nearest record, with the difference
    in seconds and the runway and stand on both sides.
``apdf_flight_list``
    The same for the flight-list columns (times, runways, stands): each
    flight row with its nearest record, each record with one row only.
``apdf_records``
    Per airport and kind of time: how many airport records there are, how
    many name a runway or a stand, how many belong to flights OPDI has
    (``reference_tracked``), and every movement of the day
    (``movements_all``, also those without an aircraft address).
``nm`` / ``nm_counts``
    Each Network Manager flight of the day with the OPDI flight it matches
    (departure and destination airport, aircraft type, take-off and landing
    time differences, distance flown), and the Network Manager flights per
    airport.
``own_bases`` / ``own_carriers`` / ``own_pooled``
    Availability among OPDI's own flights: flights per airport and side,
    flights carrying each item per airport, and the totals per item.
``meta.json``
    The inputs (stored file names and sizes, reference files with their
    SHA-256, OurAirports copy), counts and the time taken.

This is a port of the ``extract`` step of ``benchmarks/airport_accuracy.py``
(and of the helpers it used from ``corrections_scorecard.py`` and
``events_gt.py``), which ran with Spark on the pipeline's internal tables.
Here it reads the published files. Two things differ because of that:

- the published events already carry the flight row they belong to
  (``flight_id`` of the flight list), so the step that moved each event from
  its track to its flight row is not needed;
- the measurements are columns of the events (``distance_flown_nm``, ...)
  instead of a table of their own; each non-empty value is one measurement.

A record is matched to an OPDI flight on the aircraft address, the call sign
and the airport, the nearest within 6 hours (:data:`scoring.SEARCH_S`).
"""

from __future__ import annotations

import datetime as dt
import json
import shutil
import time
from pathlib import Path

import duckdb
import pandas as pd

from . import TOOL_VERSION, references, scoring, store
from .scoring import FL_PREFIX, MEAS_PREFIX, NO_NAME, SEARCH_S

#: Published measurement columns of the events -> the measurement names of the tables.
MEASUREMENT_COLUMNS = {
    "distance_flown_nm": "Distance flown (NM)",
    "time_passed_s": "Time Passed (s)",
    "holding_duration_s": "Holding duration (s)",
    "holding_distance_nm": "Holding distance (NM)",
    "holding_circuits": "Holding circuits",
    "pms_leg_time_s": "Point merge leg time (s)",
    "pms_leg_distance_nm": "Point merge leg distance (NM)",
    "pms_direct_to_distance_nm": "Point merge direct-to distance (NM)",
}

#: Events compared with airport records: item -> (condition on the event, record
#: kind, side, one event per record). The items and conditions of
#: ``corrections_scorecard.record_items``.
RECORD_EVENT_ITEMS = {
    "AOBT": ("type = 'AOBT'", "AOBT", "dep", False),
    "AOBT (first seen on stand)": ("type = 'AOBT' AND first_seen_on = 'stand'", "AOBT", "dep", False),
    "AOBT (first seen on apron)": ("type = 'AOBT' AND first_seen_on = 'apron'", "AOBT", "dep", False),
    "AOBT (first seen on taxiway)": ("type = 'AOBT' AND first_seen_on = 'taxiway'", "AOBT", "dep", False),
    "AIBT": ("type = 'AIBT'", "AIBT", "arr", False),
    "ATOT": ("type = 'ATOT'", "ATOT", "dep", False),
    "ATOT (acdm)": ("type = 'ATOT' AND method = 'acdm'", "ATOT", "dep", False),
    "ATOT (legacy)": ("type = 'ATOT' AND method = 'legacy'", "ATOT", "dep", False),
    "ALDT": ("type = 'ALDT'", "ALDT", "arr", False),
    "ALDT (acdm)": ("type = 'ALDT' AND method = 'acdm'", "ALDT", "arr", False),
    "ALDT (legacy)": ("type = 'ALDT' AND method = 'legacy'", "ALDT", "arr", False),
    "take-off-roll (vs take-off record)": ("type = 'take-off-roll'", "ATOT", "dep", False),
    "line-up (vs take-off record)": ("type = 'line-up'", "ATOT", "dep", False),
    "runway-vacated (vs landing record)": ("type = 'runway-vacated'", "ALDT", "arr", False),
    "xing-runway-threshold (vs landing record)": (
        "type = 'xing-runway-threshold'",
        "ALDT",
        "arr",
        False,
    ),
    "xing-40nm inbound": ("type = 'xing-40nm' AND direction = 'inbound'", "C40_ARR", "arr", False),
    "xing-100nm inbound": ("type = 'xing-100nm' AND direction = 'inbound'", "C100_ARR", "arr", False),
    "xing-40nm outbound": ("type = 'xing-40nm' AND direction = 'outbound'", "C40_DEP", "dep", False),
    "xing-100nm outbound": (
        "type = 'xing-100nm' AND direction = 'outbound'",
        "C100_DEP",
        "dep",
        False,
    ),
    "exit-parking_position (vs off-block record, nearest per record)": (
        "type = 'exit-parking_position'",
        "AOBT",
        "dep",
        True,
    ),
    "entry-parking_position (vs in-block record, nearest per record)": (
        "type = 'entry-parking_position'",
        "AIBT",
        "arr",
        True,
    ),
}

#: Kinds of airport record: kind -> (movement phase, APDF column of the time).
RECORD_KINDS = {
    "AOBT": ("DEP", "BLOCK_TIME_UTC"),
    "ATOT": ("DEP", "MVT_TIME_UTC"),
    "ALDT": ("ARR", "MVT_TIME_UTC"),
    "AIBT": ("ARR", "BLOCK_TIME_UTC"),
    "C40_DEP": ("DEP", "C40_CROSS_TIME"),
    "C100_DEP": ("DEP", "C100_CROSS_TIME"),
    "C40_ARR": ("ARR", "C40_CROSS_TIME"),
    "C100_ARR": ("ARR", "C100_CROSS_TIME"),
}

#: The reference columns read, with the types used when a file is missing.
APDF_COLUMNS = {
    "ID": "DOUBLE",
    "SRC_PHASE": "VARCHAR",
    "ADEP_ICAO": "VARCHAR",
    "ADES_ICAO": "VARCHAR",
    "MVT_TIME_UTC": "TIMESTAMPTZ",
    "BLOCK_TIME_UTC": "TIMESTAMPTZ",
    "AP_C_RWY": "VARCHAR",
    "AP_C_STND": "VARCHAR",
    "C40_CROSS_TIME": "TIMESTAMPTZ",
    "C100_CROSS_TIME": "TIMESTAMPTZ",
}
NM_COLUMNS = {
    "ID": "DOUBLE",
    "AIRCRAFT_ADDRESS": "VARCHAR",
    "AIRCRAFT_ID": "VARCHAR",
    "AOBT_3": "TIMESTAMPTZ",
    "TAXI_TIME_3": "INTEGER",
    "ARVT_3": "TIMESTAMPTZ",
    "ADEP": "VARCHAR",
    "ADES": "VARCHAR",
    "AIRCRAFT_TYPE_ICAO_ID": "VARCHAR",
    "RTE_LEN_3": "INTEGER",
}


def _secs(col: str) -> str:
    """SQL: a timestamp as seconds since 1970 (UTC), with fractions."""
    return f"(epoch_us({col}) / 1e6)"


def _named(col: str) -> str:
    """SQL: the column holds a name (not empty, not 'None' or 'nan')."""
    no = ", ".join(f"'{v}'" for v in sorted(NO_NAME))
    return f"({col} IS NOT NULL AND upper(trim(CAST({col} AS VARCHAR))) NOT IN ({no}))"


def _rec_key(a="_a", c="_c", apt="rec_apt", s="rec_s") -> str:
    """SQL: a short key naming one record (aircraft, call sign, airport, time)."""
    return f"substr(sha256(concat_ws('|', {a}, {c}, {apt}, CAST({s} AS VARCHAR))), 1, 16)"


def connect(work: Path | None = None) -> duckdb.DuckDBPyConnection:
    """A DuckDB connection in UTC (the reference times are stored with a time zone)."""
    con = duckdb.connect()
    con.execute("SET TimeZone = 'UTC'")
    if work is not None:
        con.execute(f"SET temp_directory = '{work / '.duckdb_tmp'}'")
    return con


# --------------------------------------------------------------------------
# Inputs as DuckDB tables
# --------------------------------------------------------------------------


def load_flight_list(con, path: Path, day: dt.date) -> None:
    """Table ``flx``: one row per flight with the columns used, times in seconds.

    The departure (arrival) counts as a movement at the airport unless
    ``movement_dep`` (``movement_arr``) says otherwise; an empty value with
    an airport counts as a movement.
    """
    con.execute(
        f"""
        CREATE OR REPLACE TEMP TABLE flx AS
        SELECT flight_id, lower(icao24) AS icao24, trim(flt_id) AS cs,
               adep, ades, typecode,
               {_secs('first_seen')} AS fs, {_secs('last_seen')} AS ls,
               {_secs('atot')} AS fl_atot, {_secs('aldt')} AS fl_aldt,
               {_secs('aobt')} AS fl_aobt, {_secs('aibt')} AS fl_aibt,
               rwy_dep, rwy_arr, stnd_dep, stnd_arr,
               {_secs('c40_dep')} AS c40_dep, {_secs('c100_dep')} AS c100_dep,
               {_secs('c40_arr')} AS c40_arr, {_secs('c100_arr')} AS c100_arr,
               coalesce(movement_dep, adep IS NOT NULL) AS mov_dep,
               coalesce(movement_arr, ades IS NOT NULL) AS mov_arr
        FROM read_parquet('{path}')
        WHERE dof = DATE '{day}'
        """
    )
    # Which flight-list columns each flight carries (an empty name counts as none).
    parts = []
    for c in scoring.FLIGHT_LIST_COLUMNS:
        col = c.lower()
        ok = _named(col) if c.startswith(("STND", "RWY", "ADE", "TYPE")) else f"{col} IS NOT NULL"
        parts.append(f"SELECT flight_id, '{FL_PREFIX}{c}' AS item FROM src WHERE {ok}")
    con.execute(
        f"""
        CREATE OR REPLACE TEMP TABLE fl_present AS
        WITH src AS (SELECT * FROM read_parquet('{path}') WHERE dof = DATE '{day}')
        {' UNION ALL '.join(parts)}
        """
    )


def load_events(con, path: Path, day: dt.date) -> None:
    """Table ``e``: the day's events with the fields of their ``info`` used here.

    ``apt`` is the airport the event names (``apt_icao``, else the airport of
    the OpenStreetMap element, ``osm_airport``); ``runway``, ``stand``,
    ``method``, ``direction`` and ``first_seen_on`` (where the aircraft was
    first received on the ground, for block times) come from ``info`` too.
    """
    meas = ", ".join(MEASUREMENT_COLUMNS)

    def info(key):
        return f"json_extract_string(j, '$.{key}')"

    con.execute(
        f"""
        CREATE OR REPLACE TEMP TABLE e AS
        WITH src AS (
            SELECT *, CASE WHEN info <> '' THEN info END AS j
            FROM read_parquet('{path}') WHERE dof = DATE '{day}'
        )
        SELECT event_id AS id, flight_id, type, {_secs('event_time')} AS ts,
               coalesce({info('apt_icao')}, {info('osm_airport')}) AS apt,
               {info('runway')} AS runway, {info('stand')} AS stand,
               {info('method')} AS method, {info('direction')} AS direction,
               {info('first_seen_on')} AS first_seen_on,
               {meas}
        FROM src
        """
    )


def _reference_view(con, name: str, path: Path | None, columns: dict) -> None:
    if path is not None:
        cols = ", ".join(columns)
        con.execute(f"CREATE OR REPLACE TEMP VIEW {name} AS SELECT {cols} FROM read_parquet('{path}')")
    else:  # no reference for this month: an empty table of the same shape
        cols = ", ".join(f"CAST(NULL AS {t}) AS {c}" for c, t in columns.items())
        con.execute(f"CREATE OR REPLACE TEMP VIEW {name} AS SELECT {cols} WHERE false")


def load_references(con, apdf: Path | None, flights: Path | None, day: dt.date) -> None:
    """Views ``apdf_src``, ``nm_src`` and table ``bridge``: the airport records of the day.

    ``bridge`` is each APDF movement of the day (its UTC date) with the
    aircraft address and call sign of its Network Manager flight, joined on
    the flight identifier both carry (``ID``), as ``events_gt.bridge`` did.
    """
    _reference_view(con, "apdf_src", apdf, APDF_COLUMNS)
    _reference_view(con, "nm_src", flights, NM_COLUMNS)
    con.execute(
        f"""
        CREATE OR REPLACE TEMP TABLE bridge AS
        SELECT a.*, lower(f.AIRCRAFT_ADDRESS) AS icao24, trim(f.AIRCRAFT_ID) AS callsign
        FROM apdf_src a
        LEFT JOIN (SELECT * FROM nm_src WHERE ID IS NOT NULL) f ON a.ID = f.ID
        WHERE CAST(a.MVT_TIME_UTC AS DATE) = DATE '{day}'
        """
    )


def load_records(con, runways: pd.DataFrame) -> pd.DataFrame:
    """Tables ``recs`` (every airport record of the day in long form) and ``pop``.

    One row of ``recs`` per movement and kind of time, for the movements with
    an aircraft address. The record's runway is replaced by the checked
    designator of :func:`scoring.record_runways` (None when the record names
    no runway of its airport). ``pop`` holds the records of OPDI's flights:
    those whose aircraft and call sign OPDI's flight list holds within 6 h,
    once each. Returned: the record values set aside as no runway of their
    airport, with their number of records.
    """
    parts = []
    for kind, (phase, col) in RECORD_KINDS.items():
        apt = "ADEP_ICAO" if phase == "DEP" else "ADES_ICAO"
        parts.append(
            f"""SELECT '{kind}' AS kind, icao24 AS _a, callsign AS _c, {apt} AS rec_apt,
                       {_secs(col)} AS rec_s, second({col}) <> 0 AS subminute,
                       AP_C_RWY AS rec_rwy, AP_C_STND AS rec_stand
                FROM bridge
                WHERE icao24 IS NOT NULL AND SRC_PHASE = '{phase}' AND {col} IS NOT NULL"""
        )
    con.execute(f"CREATE OR REPLACE TEMP TABLE recs_raw AS {' UNION ALL '.join(parts)}")
    values = con.execute(
        "SELECT rec_apt, rec_rwy, count(*) AS count FROM recs_raw GROUP BY ALL"
    ).df()
    checked = scoring.record_runways(values, runways)
    lookup = checked[["rec_apt", "rec_rwy", "rwy_key"]].astype(object)
    lookup = lookup.where(lookup.notna(), None)
    con.register("rwy_lookup", lookup)
    con.execute(
        """
        CREATE OR REPLACE TEMP TABLE recs AS
        SELECT r.kind, r._a, r._c, r.rec_apt, r.rec_s, r.subminute,
               l.rwy_key AS rec_rwy, r.rec_stand
        FROM recs_raw r
        LEFT JOIN rwy_lookup l ON r.rec_apt = l.rec_apt AND r.rec_rwy = l.rec_rwy
        """
    )
    con.unregister("rwy_lookup")
    con.execute(
        f"""
        CREATE OR REPLACE TEMP TABLE pop AS
        SELECT DISTINCT ON (r.kind, r._a, r._c, r.rec_apt, r.rec_s)
               r.kind, r._a, r._c, r.rec_apt, r.rec_s, r.subminute, r.rec_rwy, r.rec_stand
        FROM recs r JOIN flx f ON r._a = f.icao24 AND r._c = f.cs
        WHERE r.rec_s BETWEEN f.fs - {SEARCH_S} AND f.ls + {SEARCH_S}
        """
    )
    dropped = checked[checked["rwy_key"].isna() & checked["rec_rwy"].map(scoring._runway_key).notna()]
    return dropped[["rec_apt", "rec_rwy", "count"]].sort_values(["rec_apt", "rec_rwy"])


# --------------------------------------------------------------------------
# The extract tables
# --------------------------------------------------------------------------


def apdf_events(con) -> tuple[pd.DataFrame, dict]:
    """Events against airport records (``corrections_scorecard.match_records``).

    Each event of a record item is compared with the nearest record (within
    6 h) of its flight's aircraft and call sign, of the right kind, at the
    airport the event names (or else the flight's departure or destination
    airport). For the parking-position items, which a flight can have
    several times, only the event nearest to each record is kept.
    """
    parts = []
    for item, (cond, kind, side, per_record) in RECORD_EVENT_ITEMS.items():
        parts.append(
            f"SELECT '{item}' AS item, '{kind}' AS kind, '{side}' AS side, {per_record} AS per_record, "
            f"id, flight_id, ts, apt, runway, stand FROM e WHERE {cond}"
        )
    con.execute(f"CREATE OR REPLACE TEMP TABLE rec_ev AS {' UNION ALL '.join(parts)}")
    n_ev = dict(con.execute("SELECT item, count(*) FROM rec_ev GROUP BY item").fetchall())
    m = con.execute(
        f"""
        WITH ev AS (
            SELECT r.*, f.icao24 AS _a, f.cs AS _c,
                   coalesce(r.apt, CASE WHEN r.side = 'dep' THEN f.adep ELSE f.ades END) AS _apt
            FROM rec_ev r LEFT JOIN flx f USING (flight_id)
        ),
        j AS (
            SELECT ev.*, p.rec_apt, p.rec_s, p.subminute, p.rec_rwy, p.rec_stand,
                   ev.ts - p.rec_s AS diff_s
            FROM ev JOIN pop p ON p.kind = ev.kind AND p._a = ev._a AND p._c = ev._c
            WHERE p.rec_apt = ev._apt AND abs(ev.ts - p.rec_s) <= {SEARCH_S}
        ),
        nearest AS (
            SELECT * FROM j
            QUALIFY row_number() OVER (PARTITION BY item, id ORDER BY abs(diff_s), rec_s) = 1
        )
        SELECT item, kind, rec_apt, {_rec_key()} AS rec_key, diff_s, subminute,
               runway, rec_rwy, stand, rec_stand
        FROM nearest
        QUALIFY NOT per_record OR row_number() OVER (
            PARTITION BY item, kind, _a, _c, rec_apt, rec_s ORDER BY abs(diff_s), ts, id) = 1
        """
    ).df()
    n_rec = dict(con.execute("SELECT kind, count(*) FROM pop GROUP BY kind").fetchall())
    found = m.drop_duplicates(["item", "rec_key"]).groupby("item").size().to_dict()
    check = {
        "events": {k: int(v) for k, v in n_ev.items()},
        "records": {i: int(n_rec.get(v[1], 0)) for i, v in RECORD_EVENT_ITEMS.items()},
        "found": {k: int(v) for k, v in found.items()},
    }
    return m, check


def apdf_records(con) -> pd.DataFrame:
    """Records per kind and airport: all with an aircraft address, and those of OPDI's flights.

    ``movements_all`` counts every take-off and landing record of the day,
    with or without an aircraft address.
    """
    return con.execute(
        f"""
        WITH allr AS (
            SELECT kind, rec_apt, count(*) AS reference_movements,
                   count(*) FILTER (WHERE {_named('rec_rwy')}) AS with_runway,
                   count(*) FILTER (WHERE {_named('rec_stand')}) AS with_stand
            FROM recs GROUP BY kind, rec_apt
        ),
        tracked AS (SELECT kind, rec_apt, count(*) AS reference_tracked FROM pop GROUP BY ALL),
        mv AS (
            SELECT CASE WHEN SRC_PHASE = 'DEP' THEN 'ATOT' ELSE 'ALDT' END AS kind,
                   CASE WHEN SRC_PHASE = 'DEP' THEN ADEP_ICAO ELSE ADES_ICAO END AS rec_apt,
                   count(*) AS movements_all
            FROM bridge GROUP BY ALL
        )
        SELECT allr.*, tracked.reference_tracked, mv.movements_all
        FROM allr
        LEFT JOIN tracked USING (kind, rec_apt)
        LEFT JOIN mv ON mv.kind = allr.kind AND mv.rec_apt IS NOT DISTINCT FROM allr.rec_apt
        ORDER BY kind, rec_apt
        """
    ).df()


def apdf_flight_list(con) -> pd.DataFrame:
    """Flight-list times, runways and stands against the records of the row's own airports.

    Each flight row is compared with the nearest record of its aircraft, call
    sign and airport (matched on the column itself, or when it is empty on
    the nearest other time of the flight), and each record with one row only:
    a track that flies the same pair of airports several times has a row per
    flight, and a row whose own record is missing must not be compared with
    the record of another flight.
    """
    parts = []
    for col, (kind, anchor) in scoring.FL_RECORD_COLUMNS.items():
        side = "adep" if kind in ("AOBT", "ATOT", "C40_DEP", "C100_DEP") else "ades"
        value = {"AOBT": "fl_aobt", "ATOT": "fl_atot", "ALDT": "fl_aldt", "AIBT": "fl_aibt"}.get(
            col, col.lower()
        )
        named_rwy = {"ATOT": "rwy_dep", "ALDT": "rwy_arr"}.get(col, "CAST(NULL AS VARCHAR)")
        named_stand = {"AOBT": "stnd_dep", "AIBT": "stnd_arr"}.get(col, "CAST(NULL AS VARCHAR)")
        parts.append(
            f"""
            SELECT * FROM (
                SELECT '{col}' AS "column", '{kind}' AS kind, r.rec_apt, r._a, r._c, r.rec_s,
                       f.flight_id, abs(coalesce({', '.join('f.' + a for a in anchor)}) - r.rec_s) AS gap,
                       f.{value} - r.rec_s AS diff_s, r.subminute,
                       {named_rwy} AS named_rwy, r.rec_rwy, {named_stand} AS named_stand, r.rec_stand
                FROM flx f JOIN recs r ON r.kind = '{kind}' AND r._a = f.icao24 AND r._c = f.cs
                WHERE r.rec_apt = f.{side}
                  AND abs(coalesce({', '.join('f.' + a for a in anchor)}) - r.rec_s) <= {SEARCH_S}
                QUALIFY row_number() OVER (PARTITION BY f.flight_id ORDER BY gap, r.rec_s) = 1
            )
            QUALIFY row_number() OVER (PARTITION BY _a, _c, rec_apt, rec_s ORDER BY gap, flight_id) = 1
            """
        )
    return con.execute(
        f"""
        SELECT "column", kind, rec_apt, {_rec_key()} AS rec_key, diff_s, subminute,
               named_rwy, rec_rwy, named_stand, rec_stand
        FROM ({' UNION ALL '.join(parts)})
        """
    ).df()


def network_manager(con, day: dt.date) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Network Manager flights of the day, each with the nearest OPDI flight-list row.

    A Network Manager flight belongs to the day of its off-block time. Its
    take-off time is the off-block time plus the taxi time, its landing time
    ``ARVT_3``. It is matched on the aircraft address and call sign with the
    OPDI flight whose off-block (else take-off, else first-seen) time is
    nearest, within 6 h. Returns (one row per flight with an aircraft address
    and call sign, the flights per airport with and without them).
    """
    t0 = dt.datetime.combine(day, dt.time(), dt.timezone.utc).timestamp()
    t1 = t0 + 86400.0
    con.execute(
        f"""
        CREATE OR REPLACE TEMP TABLE nm_raw AS
        SELECT * FROM nm_src
        WHERE {_secs('AOBT_3')} BETWEEN {t0} AND {t1 - 1e-6}
        """
    )
    counts = con.execute(
        """
        SELECT airport, side, count(*) AS nm_flights FROM (
            SELECT ADEP AS airport, 'departure' AS side FROM nm_raw
            UNION ALL SELECT ADES AS airport, 'arrival' AS side FROM nm_raw
        ) GROUP BY ALL ORDER BY airport, side
        """
    ).df()
    out = con.execute(
        f"""
        WITH nm AS (
            SELECT row_number() OVER () AS _nid,
                   lower(AIRCRAFT_ADDRESS) AS _a, trim(AIRCRAFT_ID) AS _c,
                   {_secs('AOBT_3')} AS nm_aobt,
                   {_secs('AOBT_3')} + CAST(TAXI_TIME_3 AS DOUBLE) * 60.0 AS nm_atot,
                   {_secs('ARVT_3')} AS nm_aldt,
                   ADEP AS nm_adep, ADES AS nm_ades, AIRCRAFT_TYPE_ICAO_ID AS nm_type,
                   CAST(RTE_LEN_3 AS DOUBLE) AS route_nm
            FROM nm_raw
            WHERE AIRCRAFT_ADDRESS IS NOT NULL AND AIRCRAFT_ID IS NOT NULL
        ),
        j AS (
            SELECT nm._nid, nm.nm_adep, nm.nm_ades, nm.nm_atot, nm.nm_aldt,
                   f.flight_id, f.adep, f.ades, f.typecode, f.fl_atot, f.fl_aldt
            FROM nm JOIN flx f ON f.icao24 = nm._a AND f.cs = nm._c
            WHERE abs(coalesce(f.fl_aobt, f.fl_atot, f.fs) - nm.nm_aobt) <= {SEARCH_S}
            QUALIFY row_number() OVER (
                PARTITION BY nm._nid
                ORDER BY abs(coalesce(f.fl_aobt, f.fl_atot, f.fs) - nm.nm_aobt), f.flight_id) = 1
        ),
        ev AS (
            SELECT j._nid, e.type,
                   e.ts - CASE WHEN e.type = 'ATOT' THEN j.nm_atot ELSE j.nm_aldt END AS _d
            FROM j JOIN e ON e.flight_id = j.flight_id AND e.type IN ('ATOT', 'ALDT')
            WHERE CASE WHEN e.type = 'ATOT' THEN coalesce(e.apt, j.adep) = j.nm_adep
                       ELSE coalesce(e.apt, j.ades) = j.nm_ades END
        ),
        eva AS (
            SELECT _nid,
                   arg_min(_d, abs(_d)) FILTER (WHERE type = 'ATOT') AS ev_atot_diff_s,
                   arg_min(_d, abs(_d)) FILTER (WHERE type = 'ALDT') AS ev_aldt_diff_s
            FROM ev WHERE abs(_d) <= {SEARCH_S} GROUP BY _nid
        ),
        dist AS (
            SELECT flight_id, arg_max(distance_flown_nm, ts) AS distance_nm
            FROM e WHERE distance_flown_nm IS NOT NULL GROUP BY flight_id
        )
        SELECT nm.nm_adep, nm.nm_ades, nm.nm_type, nm.route_nm,
               j.flight_id IS NOT NULL AS matched,
               j.adep, j.ades, j.typecode,
               CASE WHEN j.adep = nm.nm_adep THEN j.fl_atot - nm.nm_atot END AS fl_atot_diff_s,
               CASE WHEN j.ades = nm.nm_ades THEN j.fl_aldt - nm.nm_aldt END AS fl_aldt_diff_s,
               eva.ev_atot_diff_s, eva.ev_aldt_diff_s, dist.distance_nm
        FROM nm
        LEFT JOIN j USING (_nid)
        LEFT JOIN eva USING (_nid)
        LEFT JOIN dist ON dist.flight_id = j.flight_id
        ORDER BY nm._nid
        """
    ).df()
    return out, counts


def own_availability(con) -> tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame]:
    """Which items OPDI's own flights carry, per airport and over all flights.

    The items are the event types (the ring crossings with their direction,
    ``xing-40nm inbound``; the take-off and landing times also per method,
    ``ATOT (acdm)``), the measurements (``measurement: Distance flown (NM)``)
    and the flight-list columns (``flight list: ATOT``). An event that names
    an airport counts only at that airport.

    Returns (bases: flights per airport and side; carriers: flights carrying
    each item per airport; pooled: per item the flights that could carry it,
    those that do, and the number of events or values).
    """
    meas = " UNION ALL ".join(
        f"SELECT flight_id, '{MEAS_PREFIX}{name}' AS item, CAST(NULL AS VARCHAR) AS apt "
        f"FROM e WHERE {col} IS NOT NULL"
        for col, name in MEASUREMENT_COLUMNS.items()
    )
    con.execute(
        f"""
        CREATE OR REPLACE TEMP TABLE allv AS
        SELECT flight_id,
               CASE WHEN regexp_matches(type, '^xing-[0-9]+nm$')
                    THEN type || ' ' || coalesce(direction, '?') ELSE type END AS item,
               apt
        FROM e
        UNION ALL
        SELECT flight_id, type || ' (' || method || ')' AS item, apt
        FROM e WHERE type IN ('ATOT', 'ALDT') AND method IS NOT NULL
        UNION ALL {meas}
        UNION ALL SELECT flight_id, item, CAST(NULL AS VARCHAR) AS apt FROM fl_present
        """
    )
    counts = con.execute("SELECT item, count(*) AS \"values\" FROM allv GROUP BY item").df()
    sides = pd.DataFrame({"item": counts["item"], "side": counts["item"].map(scoring.item_side)})
    con.register("item_sides", sides)
    con.execute(
        """
        CREATE OR REPLACE TEMP TABLE pres AS
        SELECT DISTINCT a.flight_id, a.item, a.apt, s.side
        FROM allv a JOIN item_sides s USING (item)
        """
    )
    # A flight's movements at airports: departure, arrival, and "any" (either end).
    con.execute(
        """
        CREATE OR REPLACE TEMP TABLE moves AS
        WITH m AS (
            SELECT flight_id, adep AS airport, 'departure' AS side FROM flx
            WHERE adep IS NOT NULL AND mov_dep
            UNION ALL
            SELECT flight_id, ades AS airport, 'arrival' AS side FROM flx
            WHERE ades IS NOT NULL AND mov_arr
        )
        SELECT * FROM m
        UNION ALL SELECT DISTINCT flight_id, airport, 'any' AS side FROM m
        """
    )
    bases = con.execute(
        "SELECT airport, side, count(*) AS flights FROM moves GROUP BY ALL ORDER BY ALL"
    ).df()
    carriers = con.execute(
        """
        SELECT m.airport, p.item, count(DISTINCT p.flight_id) AS carriers
        FROM pres p JOIN moves m ON m.flight_id = p.flight_id AND m.side = p.side
        WHERE p.apt IS NULL OR p.apt = m.airport
        GROUP BY ALL ORDER BY ALL
        """
    ).df()
    # Over all flights: a departure item among the flights with a departure, and so on.
    n_all, n_dep, n_arr = con.execute(
        """
        SELECT count(*), count(*) FILTER (WHERE adep IS NOT NULL AND mov_dep),
               count(*) FILTER (WHERE ades IS NOT NULL AND mov_arr)
        FROM flx
        """
    ).fetchone()
    elig = con.execute(
        """
        SELECT p.item, count(DISTINCT p.flight_id) AS flights_with_item
        FROM pres p JOIN flx f USING (flight_id)
        WHERE p.side = 'any'
           OR (p.side = 'departure' AND f.adep IS NOT NULL AND f.mov_dep
               AND (p.apt IS NULL OR p.apt = f.adep))
           OR (p.side = 'arrival' AND f.ades IS NOT NULL AND f.mov_arr
               AND (p.apt IS NULL OR p.apt = f.ades))
        GROUP BY p.item
        """
    ).df()
    con.unregister("item_sides")
    pooled = counts.merge(elig, on="item", how="left")
    pooled["side"] = pooled["item"].map(scoring.item_side)
    pooled["flights_eligible"] = pooled["side"].map({"any": n_all, "departure": n_dep, "arrival": n_arr})
    pooled["flights_with_item"] = pooled["flights_with_item"].fillna(0).astype(int)
    pooled = pooled.sort_values("item").reset_index(drop=True)
    return bases, carriers, pooled


# --------------------------------------------------------------------------
# One day
# --------------------------------------------------------------------------


def work_dir(release: str = store.DEFAULT_RELEASE) -> Path:
    """Where the extracts go: data/accuracy-work/<release>/ (ignored by git)."""
    return store.REPO / "data" / "accuracy-work" / release


def inputs_of(day: dt.date, release: str, ourairports: Path) -> dict:
    """The files one day's extract reads, with names and sizes (and SHA-256 for references)."""
    fl = store.local_path("flight_list", day, release)
    ev = store.local_path("flight_events", day, release)
    refs = references.reference_files(day)
    return {
        "flight_list": references.describe(fl, with_hash=False),
        "flight_events": references.describe(ev, with_hash=False),
        "apdf": references.describe(refs["apdf"]),
        "flights": references.describe(refs["flights"]),
        "ourairports": ourairports.name,
    }


def _same_inputs(a: dict, b: dict) -> bool:
    keys = ("flight_list", "flight_events", "apdf", "flights")
    return all(a.get(k) == b.get(k) for k in keys)


def extract_day(
    day: dt.date,
    release: str = store.DEFAULT_RELEASE,
    folder: Path | None = None,
    force: bool = False,
    allow_no_reference: bool = False,
    refresh_ourairports: bool = False,
    log=print,
) -> Path:
    """Write the day's extract tables to ``folder/<day>/`` and return that folder.

    A day already extracted from the same input files is skipped unless
    ``force``. The tables are written to ``<day>.partial/`` first and moved
    into place when complete, so a stopped run leaves no half-written day.
    """
    folder = folder or work_dir(release)
    out = folder / f"{day}"
    fl_path = store.local_path("flight_list", day, release)
    ev_path = store.local_path("flight_events", day, release)
    if fl_path is None or ev_path is None:
        raise FileNotFoundError(
            f"{day}: the flight list or flight events are not in the store; run `fetch` first"
        )
    oa = references.ourairports_copy(refresh=refresh_ourairports, log=log)
    inputs = inputs_of(day, release, oa)
    if (out / "meta.json").exists() and not force:
        old = json.loads((out / "meta.json").read_text())
        if _same_inputs(old.get("inputs", {}), inputs):
            log(f"  {day}: already extracted (use --force to redo)")
            return out
        log(f"  {day}: inputs changed since the last extract; extracting again")
    refs = references.reference_files(day)
    missing = [k for k, p in refs.items() if p is None]
    if missing and not allow_no_reference:
        raise FileNotFoundError(
            f"{day}: no reference file {', '.join(f'{k}_{references.month_of(day)}.parquet' for k in missing)}"
            f" in {references.reference_dir()}; extract them first (extract_references.R), or pass"
            " --allow-no-reference to compute availability only"
        )

    started = time.time()
    part = folder / f"{day}.partial"
    if part.exists():
        shutil.rmtree(part)
    part.mkdir(parents=True)
    con = connect(folder)
    log(f"  {day}: reading {fl_path.name} and {ev_path.name}")
    load_flight_list(con, fl_path, day)
    load_events(con, ev_path, day)
    load_references(con, refs["apdf"], refs["flights"], day)
    runways = references.ourairports_runways(oa)
    dropped = load_records(con, runways)
    n_flights = con.execute("SELECT count(*) FROM flx").fetchone()[0]
    n_events = con.execute("SELECT count(*) FROM e").fetchone()[0]
    versions = [r[0] for r in con.execute(
        f"SELECT DISTINCT version FROM read_parquet('{fl_path}') ORDER BY 1").fetchall()]
    log(f"  {day}: {n_events:,} events, {n_flights:,} flights")

    matched, check = apdf_events(con)
    matched.to_parquet(part / "apdf_events.parquet", index=False)
    apdf_records(con).to_parquet(part / "apdf_records.parquet", index=False)
    apdf_flight_list(con).to_parquet(part / "apdf_flight_list.parquet", index=False)
    nm, nm_counts = network_manager(con, day)
    nm.to_parquet(part / "nm.parquet", index=False)
    nm_counts.to_parquet(part / "nm_counts.parquet", index=False)
    bases, carriers, pooled = own_availability(con)
    bases.to_parquet(part / "own_bases.parquet", index=False)
    carriers.to_parquet(part / "own_carriers.parquet", index=False)
    pooled.to_parquet(part / "own_pooled.parquet", index=False)
    con.close()

    meta = {
        "day": f"{day}",
        "release": release,
        "opdi_version": versions,
        "tool_version": TOOL_VERSION,
        "inputs": inputs,
        "references_missing": missing,
        "flights": int(n_flights),
        "events": int(n_events),
        "scorecard_check": check,
        "record_runways_not_at_airport": dropped.to_dict("records"),
        "seconds": round(time.time() - started),
        "produced_utc": dt.datetime.now(dt.timezone.utc).isoformat(timespec="seconds"),
    }
    (part / "meta.json").write_text(json.dumps(meta, indent=1, default=str))
    if out.exists():
        shutil.rmtree(out)
    part.rename(out)
    log(f"  {day}: extract written to {out} in {meta['seconds']} s")
    return out
