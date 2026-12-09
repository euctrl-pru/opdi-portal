#!/usr/bin/env python3
"""Write the tables of the Data quality pages.

Every table on content/accuracy/index.qmd comes
from this script. It reads the staged tables under assets/accuracy/ (see
assets/accuracy/README.md for every file and column) and writes small
Markdown files under content/accuracy/_generated/, which the pages include
with

    {{< include _generated/<name>.md >}}

It also writes assets/pages/accuracy_numbers.csv: the numbers the pages may
write in their own prose, each with what it is. tools/check_site.py checks
that every number written on an accuracy page outside the included tables,
and every number inside a [...]{.measured} span on any page, is a row of
that file for the same page. A sentence such as "72 of the 100 airports send
airport records" is therefore checked against the staged tables.

Two measures are kept apart and never merged into one figure:

  availability  how often an item exists: among OPDI's own flights, or among
                the movements of a reference;
  accuracy      how close the item is to the reference when both exist.

The labels are those of the staged tables (assets/accuracy/README.md):
availability high / partial / low; accuracy good / fair / limited /
too few compared / no reference. They are written as words.

Usage:

  python tools/gen_accuracy_tables.py           # write the files
  python tools/gen_accuracy_tables.py --check   # exit 1 when they are out of date

Plain Python 3, no extra packages.
"""
from __future__ import annotations

import argparse
import csv
import io
import json
import sys
from collections import Counter
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
ACC = Path("assets/accuracy")
OUT_DIR = Path("content/accuracy/_generated")
NUMBERS_CSV = Path("assets/pages/accuracy_numbers.csv")
#: The labels of every item, for the Algorithms index.
ALGORITHMS_LABELS = Path("content/algorithms/_generated/labels.md")
NUMBER_COLUMNS = ("page", "measure_id", "label", "value", "n", "source_file")

POOLED = "all three days"  # replaced by the label found in the table, see pooled_label()
DAYS = ("2026-06-10", "2026-06-14", "2026-06-17")  # replaced by the days found in the table, see build()
DAY_NAMES = {"2026-06-10": "10 June", "2026-06-14": "14 June", "2026-06-17": "17 June"}
#: Up to this many days the day-to-day tables show one column per day; with
#: more, they show the lowest day, the median and the highest day.
MAX_DAY_COLUMNS = 7


def day_name(day: str) -> str:
    import datetime as _dt
    d = _dt.date.fromisoformat(day)
    return f"{d.day} {d:%B}"


def period_text(days) -> str:
    """The measured days in words, from the data: a whole calendar month by its
    name, other days one by one ("August and September 2026", "10, 14 and 17 June 2026")."""
    import calendar
    import datetime as _dt

    def join(parts):
        return parts[0] if len(parts) == 1 else ", ".join(parts[:-1]) + " and " + parts[-1]

    ds = sorted(_dt.date.fromisoformat(d) for d in days)
    months = {}
    for d in ds:
        months.setdefault((d.year, d.month), []).append(d)
    years = sorted({y for y, _ in months})
    parts = []
    for (y, m), v in months.items():
        name = _dt.date(y, m, 1).strftime("%B")
        whole = len(v) == calendar.monthrange(y, m)[1]
        text = name if whole else f"{join([str(d.day) for d in v])} {name}"
        parts.append(text if len(years) == 1 else f"{text} {y}")
    return join(parts) + (f" {years[0]}" if len(years) == 1 else "")


#: Quarto variables written from the data: {{< var accuracy.period >}} and
#: {{< var accuracy.days >}} in the pages.
VARIABLES = Path("_variables.yml")


def variables_text() -> str:
    return ("# Written by tools/gen_accuracy_tables.py from assets/accuracy/; do not edit.\n"
            "accuracy:\n"
            f"  period: \"{period_text(DAYS)}\"\n"
            f"  days: \"{len(DAYS)}\"\n")


def day_columns(values: list) -> list:
    """Per-day values (in DAYS order) as table cells: each day, or lowest/median/highest."""
    if len(DAYS) <= MAX_DAY_COLUMNS:
        return values
    import statistics
    nums = [v for v in values if v is not None]
    return [min(nums), statistics.median(nums), max(nums)] if nums else [None] * 3


def day_heads(values: bool = False) -> list[str]:
    if len(DAYS) <= MAX_DAY_COLUMNS:
        return [f"Values on {DAY_NAMES[d]}" if values else DAY_NAMES[d] for d in DAYS]
    return [f"Values, {w} day" if values else f"{w.capitalize()} day" for w in ("lowest", "median", "highest")]

#: Share of departures with an off-block time and of arrivals with an
#: in-block time (in %) under which an airport counts as having almost no
#: ground reception.
GROUND_NEARLY_ABSENT_PCT = 2.0

HEADER = "<!-- Written by tools/gen_accuracy_tables.py from assets/accuracy/; do not edit. -->\n\n"

# ---------------------------------------------------------------------------
# Items: order, names and algorithm pages
# ---------------------------------------------------------------------------

RINGS = (40, 50, 60, 100, 110, 120)

#: Every item of item_accuracy.csv, in the order of the Algorithms index:
#: (item, name shown, algorithm page).
ITEMS: tuple[tuple[str, str, str], ...] = (
    ("flight list: FIRST_SEEN", "`first_seen` (flight list)", "first-last-seen"),
    ("flight list: LAST_SEEN", "`last_seen` (flight list)", "first-last-seen"),
    ("first_seen", "`first_seen`", "first-last-seen"),
    ("last_seen", "`last_seen`", "first-last-seen"),
    ("flight list: ADEP", "`adep` (flight list)", "airports"),
    ("flight list: ADES", "`ades` (flight list)", "airports"),
    ("flight list: TYPECODE", "`typecode` (flight list)", "aircraft"),
    ("ATOT", "`ATOT`", "take-off-landing"),
    ("ATOT (acdm)", "`ATOT` with `info.method` = `acdm`", "take-off-landing"),
    ("ATOT (legacy)", "`ATOT` with `info.method` = `legacy`", "take-off-landing"),
    ("ATOT runway (info.runway)", "`ATOT` runway (`info.runway`)", "take-off-landing"),
    ("ALDT", "`ALDT`", "take-off-landing"),
    ("ALDT (acdm)", "`ALDT` with `info.method` = `acdm`", "take-off-landing"),
    ("ALDT (legacy)", "`ALDT` with `info.method` = `legacy`", "take-off-landing"),
    ("ALDT runway (info.runway)", "`ALDT` runway (`info.runway`)", "take-off-landing"),
    ("flight list: ATOT", "`atot` (flight list)", "flight-list-milestones"),
    ("flight list: ALDT", "`aldt` (flight list)", "flight-list-milestones"),
    ("flight list: RWY_DEP", "`rwy_dep` (flight list)", "flight-list-milestones"),
    ("flight list: RWY_ARR", "`rwy_arr` (flight list)", "flight-list-milestones"),
    ("line-up", "`line-up`", "line-up-take-off-roll"),
    ("take-off-roll", "`take-off-roll`", "line-up-take-off-roll"),
    ("xing-runway-threshold", "`xing-runway-threshold`", "xing-runway-threshold"),
    ("runway-vacated", "`runway-vacated`", "runway-vacated"),
    ("go-around", "`go-around`", "go-around"),
    ("runway-crossing-entry", "`runway-crossing-entry`", "runway-crossings"),
    ("runway-crossing-vacated", "`runway-crossing-vacated`", "runway-crossings"),
    ("AOBT", "`AOBT`", "block-times"),
    ("AOBT stand (info.stand)", "`AOBT` stand (`info.stand`)", "block-times"),
    ("AIBT", "`AIBT`", "block-times"),
    ("AIBT stand (info.stand)", "`AIBT` stand (`info.stand`)", "block-times"),
    ("flight list: AOBT", "`aobt` (flight list)", "flight-list-milestones"),
    ("flight list: AIBT", "`aibt` (flight list)", "flight-list-milestones"),
    ("flight list: STND_DEP", "`stnd_dep` (flight list)", "flight-list-milestones"),
    ("flight list: STND_ARR", "`stnd_arr` (flight list)", "flight-list-milestones"),
) + tuple(
    (f"{end}-{element}", f"`{end}-{element}`", "surface-events")
    for element in ("parking_position", "apron", "taxiway", "threshold", "deicing_pad", "hangar")
    for end in ("entry", "exit")
) + (
    ("top-of-climb", "`top-of-climb`", "tops"),
    ("top-of-descent", "`top-of-descent`", "tops"),
    ("level-start", "`level-start`", "level-segments"),
    ("level-end", "`level-end`", "level-segments"),
    ("level-off-climb-start", "`level-off-climb-start`", "level-offs"),
    ("level-off-climb-end", "`level-off-climb-end`", "level-offs"),
    ("level-off-descent-start", "`level-off-descent-start`", "level-offs"),
    ("level-off-descent-end", "`level-off-descent-end`", "level-offs"),
) + tuple(
    (f"xing-fl{fl}", f"`xing-fl{fl}`", "flight-level-crossings") for fl in (50, 70, 100, 245)
) + tuple(
    (f"xing-{r}nm {d}", f"`xing-{r}nm`, {d}", "distance-rings")
    for r in RINGS for d in ("inbound", "outbound")
) + tuple(
    (f"flight list: C{r}_{s}", f"`c{r}_{s.lower()}` (flight list)", "distance-rings")
    for r in RINGS for s in ("ARR", "DEP")
) + (
    ("xing-fir", "`xing-fir`", "fir-crossings"),
    ("holding-start", "`holding-start`", "holding"),
    ("holding-end", "`holding-end`", "holding"),
    ("measurement: Holding duration (s)", "`holding_duration_s`", "holding"),
    ("measurement: Holding distance (NM)", "`holding_distance_nm`", "holding"),
    ("measurement: Holding circuits", "`holding_circuits`", "holding"),
    ("pms-leg-entry", "`pms-leg-entry`", "point-merge"),
    ("pms-leg-exit", "`pms-leg-exit`", "point-merge"),
    ("pms-merge-point", "`pms-merge-point`", "point-merge"),
    ("measurement: Point merge leg time (s)", "`pms_leg_time_s`", "point-merge"),
    ("measurement: Point merge leg distance (NM)", "`pms_leg_distance_nm`", "point-merge"),
    ("measurement: Point merge direct-to distance (NM)", "`pms_direct_to_distance_nm`", "point-merge"),
    ("measurement: Distance flown (NM)", "`distance_flown_nm`", "distance-flown"),
    ("measurement: Time Passed (s)", "`time_passed_s`", "time-passed"),
)
ITEM_NAME = {item: name for item, name, _ in ITEMS}
ITEM_PAGE = {item: page for item, _, page in ITEMS}

#: What a reference would need to be, for the items that have none.
NEEDED = {
    "first-last-seen": "none needed: they are the times of the first and last report received",
    "surface-events": "records of the taxi route or of surface movement radar",
    "go-around": "records of go-arounds from the airport or air traffic control",
    "runway-crossings": "records of runway crossings from the airport or air traffic control",
    "tops": "a measured vertical profile of the flight",
    "level-segments": "a measured vertical profile of the flight",
    "level-offs": "a measured vertical profile of the flight",
    "flight-level-crossings": "a measured vertical profile of the flight",
    "distance-rings": "crossing times of this circle; the APDF data give only the 40 and 100 NM circles",
    "fir-crossings": "records of the times each flight entered each FIR",
    "holding": "records of holds from air traffic control",
    "point-merge": "records of the instructions given to each arrival",
    "time-passed": "none needed: it is the time between two report times",
}

#: The main items of the airport pages: (anchor, column title, item, name in text).
MAIN = (
    ("take-off", "Take-off", "ATOT", "Take-off time (`ATOT`)"),
    ("landing", "Landing", "ALDT", "Landing time (`ALDT`)"),
    ("off-block", "Off-block", "AOBT", "Off-block time (`AOBT`)"),
    ("in-block", "In-block", "AIBT", "In-block time (`AIBT`)"),
    ("runway-dep", "Runway dep.", "flight list: RWY_DEP", "Departure runway (`rwy_dep`)"),
    ("runway-arr", "Runway arr.", "flight list: RWY_ARR", "Arrival runway (`rwy_arr`)"),
    ("stand-dep", "Stand dep.", "flight list: STND_DEP", "Departure stand (`stnd_dep`)"),
    ("stand-arr", "Stand arr.", "flight list: STND_ARR", "Arrival stand (`stnd_arr`)"),
    ("adep", "Dep. airport", "flight list: ADEP", "Departure airport (`adep`)"),
    ("ades", "Dest. airport", "flight list: ADES", "Destination airport (`ades`)"),
)

#: Algorithm page -> anchors of its items on the airport pages.
PAGE_ANCHORS = {
    "take-off-landing": ("take-off", "landing"),
    "block-times": ("off-block", "in-block"),
    "flight-list-milestones": ("runway-dep", "runway-arr", "stand-dep", "stand-arr"),
    "airports": ("adep", "ades"),
}

# ---------------------------------------------------------------------------
# Reading and formatting
# ---------------------------------------------------------------------------



def pooled_label(rows: list[dict], default: str = "all three days") -> str:
    """The ``days`` value of the rows over the whole period ("all three days",
    "all 31 days", ...): the one value that is not a date."""
    import re as _re
    labels = sorted({r["days"] for r in rows if not _re.fullmatch(r"\d{4}-\d{2}-\d{2}", r["days"])})
    return labels[0] if len(labels) == 1 else default

def read(root: Path, name: str) -> list[dict]:
    with (root / ACC / name).open(encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def num(text: str) -> float | None:
    try:
        return float(text)
    except (TypeError, ValueError):
        return None


def pct(text: str) -> str:
    v = num(text)
    return "" if v is None else f"{v:.1f} %"


def count(text: str) -> str:
    v = num(text)
    return "" if v is None else f"{round(v):,}"


def cell(value: str, label: str) -> str:
    """A share and its label, as in '80.8 % high'."""
    if not value:
        return label or ""
    return f"{value} {label}".strip()


def table(head: list[str], rows: list[list[str]], caption: str = "") -> str:
    lines = ["| " + " | ".join(head) + " |", "|" + "|".join("---" for _ in head) + "|"]
    lines += ["| " + " | ".join(c.replace("|", "\\|") for c in row) + " |" for row in rows]
    text = "\n".join(lines) + "\n"
    if caption:
        text += f"\n: {caption} {{.striped .hover}}\n"
    return text


def accuracy_text(r: dict) -> str:
    """The accuracy share of a row, with what it measures."""
    measure = r.get("accuracy_measure", "")
    value = pct(r.get("accuracy_value_pct", ""))
    if not value:
        return ""
    if measure == "share within 60 s":
        return f"{value} within 60 s"
    if measure == "share within 5 min":  # Network Manager's times are estimates
        return f"{value} within 5 min"
    if measure == "share equal":
        return f"{value} equal"
    if measure.startswith("share within 10%"):
        return f"{value} within 10 % of the route length"
    return value


def link(item: str, prefix: str = "../algorithms/") -> str:
    return f"[{ITEM_NAME[item]}]({prefix}{ITEM_PAGE[item]}.qmd)"


# ---------------------------------------------------------------------------
# Overall page
# ---------------------------------------------------------------------------


def overall_tables(items: list[dict], spread: list[dict]) -> dict[str, str]:
    pooled = [r for r in items if r["days"] == POOLED]
    unknown = sorted({r["item"] for r in pooled} - set(ITEM_NAME))
    if unknown:
        raise KeyError(f"items without a name in ITEMS: {unknown}")
    order = {item: i for i, (item, _, _) in enumerate(ITEMS)}
    ref_order = {"airport records": 0, "Network Manager": 1, "no reference": 2}
    pooled.sort(key=lambda r: (order[r["item"]], ref_order.get(r["reference"], 3)))

    per_day = {(r["item"], r["reference"], r["days"]): r for r in items if r["days"] != POOLED}
    rows = []
    for r in pooled:
        if r["reference"] != "no reference":
            continue
        rows.append([link(r["item"])]
                    + [count(str(v)) if v is not None else "" for v in day_columns(
                        [num(per_day[(r["item"], r["reference"], d)]["values"])
                         if (r["item"], r["reference"], d) in per_day else None for d in DAYS])]
                    + [cell(pct(r["availability_own_pct"]), r["availability_own_label"]),
                       NEEDED[ITEM_PAGE[r["item"]]]])
    noref = table(["Item"] + day_heads(values=True)
                  + [f"Available among OPDI's flights ({POOLED.removeprefix('all ')})", "What a reference would need to be"],
                  rows, "Items with no reference to compare with: how many there are each day.")

    sp = {(r["item"], r["reference"], r["measure"]): r for r in spread}
    rows = []
    for r in pooled:
        if r["reference"] == "no reference":
            continue
        for measure, words in (("availability_ref_pct", "available against the reference"),
                               ("within_60s_pct", "within 60 s"), ("share_equal_pct", "equal")):
            s = sp.get((r["item"], r["reference"], measure))
            if s is None:
                continue
            rows.append([link(r["item"]), ref_label(r["reference"]), words]
                        + [pct("" if v is None else str(v)) for v in day_columns([num(s.get(d) or "") for d in DAYS])]
                        + [f"{num(s['spread']):.1f} points", "yes" if s["stable"] == "True" else "no"])
    stability = table(["Item", "Reference", "Share"] + day_heads()
                      + ["Largest minus smallest", "Stable"],
                      rows, "Day to day: the shares of the items with a reference on each day.")

    rows = [[link(s["item"]), ref_label(s["reference"]) if s["reference"] != "no reference" else "none",
             "available among OPDI's flights"] + [pct("" if v is None else str(v)) for v in day_columns([num(s.get(d) or "") for d in DAYS])]
            + [f"{num(s['spread']):.1f} points"]
            for s in spread if s["stable"] != "True"]
    unstable = table(["Item", "Reference", "Share"] + day_heads() + ["Largest minus smallest"],
                     rows, "The shares that move by 5 points or more from one day to another.")
    rows = [[link(r["item"], ""), r["availability_own_label"],
             ref_label(r["reference"]) if r["reference"] != "no reference" else "none",
             r["availability_ref_label"], r["accuracy_label"]] for r in pooled]
    labels = table(["Item", "Availability among OPDI's flights", "Reference",
                    "Availability against the reference", "Accuracy"], rows,
                   f"Labels of every item, the {POOLED.removeprefix('all ')} together. The numbers behind them are on "
                   "Data quality.")
    return {"overall_no_reference": noref, "algorithms_labels": labels,
            "overall_stability": stability, "overall_unstable": unstable}


# ---------------------------------------------------------------------------
# Airport pages
# ---------------------------------------------------------------------------


def by_airport(rows: list[dict]) -> tuple[list[dict], dict]:
    """The airports in rank order (first row of each), and rows by (airport, item)."""
    index = {(r["airport"], r["item"]): r for r in rows}
    airports, seen = [], set()
    for r in sorted(rows, key=lambda r: int(r["rank"])):
        if r["airport"] not in seen:
            seen.add(r["airport"])
            airports.append(r)
    return airports, index


def ground_airports(airports: list[dict], airports_csv: list[dict]) -> list[dict]:
    """Rows of airports.csv of the listed airports with almost no ground reception, in rank order."""
    ranks = {a["airport"]: a for a in airports}
    ground = [g for g in airports_csv if g["airport"] in ranks
              and (num(g["departures_with_off_block_pct"]) or 0) < GROUND_NEARLY_ABSENT_PCT
              and (num(g["arrivals_with_in_block_pct"]) or 0) < GROUND_NEARLY_ABSENT_PCT]
    ground.sort(key=lambda g: int(ranks[g["airport"]]["rank"]))
    return ground


def no_time_airports(airports: list[dict], index: dict) -> list[dict]:
    """Airports with no take-off time and no landing time."""
    return [a for a in airports
            if (num(index[(a["airport"], "ATOT")]["availability_own_pct"]) or 0) == 0
            and (num(index[(a["airport"], "ALDT")]["availability_own_pct"]) or 0) == 0]


def europe_tables(rows: list[dict], airports_csv: list[dict]) -> tuple[dict[str, str], dict]:
    airports, index = by_airport(rows)
    out = {}
    # Patterns: airports per label and item.
    labels = ("good", "fair", "limited", "too few compared", "no reference")
    prow = []
    stats = {}
    for anchor, title, item, name in MAIN:
        c = Counter(index[(a["airport"], item)]["accuracy_label"] for a in airports)
        stats[anchor] = c
        prow.append([name] + [str(c.get(lab, 0)) for lab in labels])
    out["europe_patterns"] = table(["Item"] + list(labels), prow,
                                   "Number of the 100 European airports with each accuracy label.")

    limited = []
    for anchor, title, item, name in MAIN:
        names = [f"`{a['airport']}` {a['name']}" for a in airports
                 if index[(a["airport"], item)]["accuracy_label"] == "limited"]
        if names:
            limited.append([name, "; ".join(names)])
    out["europe_limited"] = table(["Item", "Airports labelled limited"], limited,
                                  "European airports where an item is compared with the records at least 30 times and "
                                  "fewer than half of the values agree.")

    ranks = {a["airport"]: a for a in airports}
    ground = ground_airports(airports, airports_csv)
    out["europe_ground"] = table(
        ["Rank", "ICAO", "Airport", "Departures with off-block", "Departures with line-up",
         "Departures with take-off", "Arrivals with landing", "Arrivals with in-block"],
        [[ranks[g["airport"]]["rank"], f"`{g['airport']}`", g["name"],
          pct(g["departures_with_off_block_pct"]), pct(g["departures_with_line_up_pct"]),
          pct(g["departures_with_take_off_pct"]), pct(g["arrivals_with_landing_pct"]),
          pct(g["arrivals_with_in_block_pct"])] for g in ground],
        "European airports where fewer than 2 % of OPDI's departures have an off-block time and fewer than 2 % "
        "of its arrivals an in-block time. Empty: no arrival in OPDI's flight list.")

    none = no_time_airports(airports, index)
    out["europe_no_times"] = table(
        ["Rank", "ICAO", "Airport", "OPDI departures", "OPDI arrivals", "Arrivals in the records with an `ades`"],
        [[a["rank"], f"`{a['airport']}`", a["name"],
          count(index[(a["airport"], "ATOT")]["flights_eligible"]) or "0",
          count(index[(a["airport"], "ALDT")]["flights_eligible"]) or "0",
          cell(pct(index[(a["airport"], "flight list: ADES")]["availability_ref_pct"]),
               index[(a["airport"], "flight list: ADES")]["availability_ref_label"])]
         for a in none],
        "European airports with no take-off time and no landing time on any of the three days. Last column: "
        "share of the arrivals in the Network Manager records that OPDI gives this destination.")

    facts = {
        "airports": len(airports),
        "with_records": sum(a["has_airport_records"] == "True" for a in airports),
        "without_records": sum(a["has_airport_records"] != "True" for a in airports),
        "ground": len(ground),
        "no_times": len(none),
        "stats": stats,
    }
    return out, facts


def world_facts(rows: list[dict]) -> dict:
    """The counts of the worldwide list that the Airports page may state."""
    airports, _ = by_airport(rows)
    return {
        "airports": len(airports),
        "outside": sum(a["in_europe"] != "True" for a in airports),
        "in_europe": sum(a["in_europe"] == "True" for a in airports),
        "with_records": sum(a["has_airport_records"] == "True" for a in airports),
    }


# ---------------------------------------------------------------------------
# Lookup payloads (read by assets/js/accuracy-lookup.js)
# ---------------------------------------------------------------------------

LABELS = {"availability": ["high", "partial", "low"],
          "accuracy": ["good", "fair", "limited", "too few compared", "no reference"]}
REFERENCES = ["airport records", "Network Manager", "no reference"]

#: How a reference is named in the generated tables; the keys are those of
#: the staged tables (assets/accuracy/README.md).
REFERENCE_LABELS = {"airport records": "EUROCONTROL APDF airport data",
                    "Network Manager": "Network Manager data"}


def ref_label(ref: str) -> str:
    """The name of a reference as the pages write it."""
    return REFERENCE_LABELS.get(ref, ref)
LOOKUP_JSON = "assets/pages/accuracy_lookup_{scope}.json"
#: One file per airport with every row of its card, loaded when the airport is
#: opened; relative to the lookup payload as AIRPORT_FILES, in the repository as AIRPORT_JSON.
AIRPORT_FILES = "airports/{icao}.json"
AIRPORT_JSON = "assets/pages/" + AIRPORT_FILES
#: The table of every airport (tools/accuracy writes it compressed).
ALL_AIRPORTS = "airport_accuracy_all.csv.gz"

#: Sections of the Algorithms sidebar in _quarto.yml: page -> section title.
ITEM_GROUPS = {
    "Flight list": ("tracks", "cleaning", "airports", "aircraft", "first-last-seen",
                    "flight-list-milestones", "movements"),
    "Runway and stands": ("take-off-landing", "line-up-take-off-roll", "xing-runway-threshold",
                          "runway-vacated", "go-around", "runway-crossings", "block-times",
                          "surface-events"),
    "Vertical profile": ("tops", "level-segments", "level-offs", "flight-level-crossings"),
    "Airspace and terminal area": ("distance-rings", "fir-crossings", "holding", "point-merge"),
    "Measurements": ("distance-flown", "time-passed"),
}


#: Algorithm page -> id of its section on content/accuracy/limitations.qmd.
LIMITATION_ANCHOR = {
    "tracks": "lim-tracks", "cleaning": "lim-tracks",
    "airports": "lim-airports",
    "aircraft": "lim-aircraft",
    "first-last-seen": "lim-first-last-seen",
    "flight-list-milestones": "lim-flight-list-milestones", "movements": "lim-flight-list-milestones",
    "take-off-landing": "lim-take-off-landing",
    "line-up-take-off-roll": "lim-runway", "xing-runway-threshold": "lim-runway",
    "runway-vacated": "lim-runway", "go-around": "lim-runway", "runway-crossings": "lim-runway",
    "block-times": "lim-block-times",
    "surface-events": "lim-surface",
    "tops": "lim-vertical", "level-segments": "lim-vertical", "level-offs": "lim-vertical",
    "flight-level-crossings": "lim-vertical",
    "distance-rings": "lim-rings",
    "fir-crossings": "lim-fir",
    "holding": "lim-holding",
    "point-merge": "lim-point-merge",
    "distance-flown": "lim-measurements", "time-passed": "lim-measurements",
}


def item_group(page: str) -> str:
    """The Algorithms sidebar section of an algorithm page ("Other" when it has none)."""
    for group, pages in ITEM_GROUPS.items():
        if page in pages:
            return group
    return "Other"


def _n(text, digits: int | None = None):
    v = num(text)
    if v is None:
        return None
    return round(v) if digits is None else round(v, digits)


#: Per item, whether it is counted among the departures, the arrivals or all
#: flights ("departure", "arrival", "any"), from item_accuracy.csv; see build().
ITEM_SIDE: dict[str, str] = {}


def _item_entries(names) -> dict:
    return {item: {"name": ITEM_NAME[item], "page": f"../algorithms/{ITEM_PAGE[item]}.qmd",
                   "group": item_group(ITEM_PAGE[item]),
                   "limits": f"limitations.qmd#{LIMITATION_ANCHOR[ITEM_PAGE[item]]}",
                   "side": ITEM_SIDE.get(item, "any")} for item in names}


def _lookup_base(scope: str, items) -> dict:
    return {"scope": scope, "labels": LABELS, "references": REFERENCES,
            "main": [{"anchor": a, "title": t, "item": i, "name": n} for a, t, i, n in MAIN],
            "items": _item_entries(items)}


def _where(a: dict, europe_rules: bool) -> str:
    """The reference of an airport: what its items are compared with."""
    if a["has_airport_records"] == "True":
        return "airport records"
    if europe_rules:
        return "Network Manager"
    return "Europe, no airport records" if a["in_europe"] == "True" else "outside Europe"


def _airport_rows(rows: list[dict], codes: set) -> tuple[dict, set]:
    """Row lists by airport and item, for the airports in codes, and the items seen."""
    rows_by, seen_items = {}, set()
    for r in rows:
        if r["airport"] not in codes:
            continue
        seen_items.add(r["item"])
        rows_by.setdefault(r["airport"], {})[r["item"]] = [
            _n(r["availability_own_pct"], 1), r["availability_own_label"], _n(r["flights_eligible"]),
            REFERENCES.index(r["reference"]), _n(r["reference_movements"]),
            _n(r["availability_ref_pct"], 1), r["availability_ref_label"], _n(r["compared"]),
            accuracy_text(r), _n(r.get("median_abs_diff_s", "")), r["accuracy_label"]]
    return rows_by, seen_items


def _row(r: dict) -> list:
    """One row of an airport in the layout the lookup reads (Row in accuracy-lookup.js)."""
    return [_n(r["availability_own_pct"], 1), r["availability_own_label"], _n(r["flights_eligible"]),
            REFERENCES.index(r["reference"]), _n(r["reference_movements"]),
            _n(r["availability_ref_pct"], 1), r["availability_ref_label"], _n(r["compared"]),
            accuracy_text(r), _n(r.get("median_abs_diff_s", "")), r["accuracy_label"]]


def read_gz(root: Path, name: str) -> list[dict]:
    import gzip
    path = root / ACC / name
    if not path.exists():
        return []
    with gzip.open(path, "rt", encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def all_airports_payload(rows: list[dict], airports_csv: list[dict]) -> tuple[dict, dict]:
    """The lookup payload of every airport of airport_accuracy_all.csv.gz, and one
    file per airport with the rows of its card.

    The payload holds, per airport, what the search, the filters and the item
    view need: names, region, ranks, movements, warnings and, for each MAIN
    item, its reference and labels. The rows of the card are in the airport's
    own file.
    """
    by, first = {}, {}
    for r in rows:
        by.setdefault(r["airport"], {})[r["item"]] = r
        first.setdefault(r["airport"], r)
    top = {g["airport"]: g for g in airports_csv}
    labels = LABELS["availability"] + LABELS["accuracy"]
    airports, files, regions = [], {}, {}
    for a in sorted(first.values(), key=lambda r: int(r["rank"])):
        code, items = a["airport"], by[a["airport"]]

        def own(item):
            return num(items.get(item, {}).get("availability_own_pct", "")) or 0

        flags = []
        if own("AOBT") < GROUND_NEARLY_ABSENT_PCT and own("AIBT") < GROUND_NEARLY_ABSENT_PCT:
            flags.append("ground")
        if own("ATOT") == 0 and own("ALDT") == 0:
            flags.append("no_times")
        main = []
        for _, _, item, _ in MAIN:
            r = items.get(item)
            main.append(None if r is None else [
                REFERENCES.index(r["reference"]),
                labels.index(r["availability_own_label"]) if r["availability_own_label"] in labels else None,
                labels.index(r["accuracy_label"]) if r["accuracy_label"] in labels else None])
        g = top.get(code, {})
        continent, country = a["continent"] or "", a["country"] or ""
        country_name = a["country_name"] or country
        regions.setdefault(("continent", continent), [continent, 0])[1] += 1
        if country:
            regions.setdefault(("country", country), [country_name, 0])[1] += 1
        airports.append({
            "icao": code, "name": a["name"] or code, "country": country, "country_name": country_name,
            "continent": continent,
            "ranks": {"all": _n(a["rank"]), "continent": _n(a["rank_in_continent"]),
                      "country": _n(a["rank_in_country"]), "europe": _n(g.get("rank_europe", ""))},
            "movements": {"all": _n(a["movements"]), "nm": _n(a["nm_movements"]), "opdi": _n(a["opdi_movements"])},
            "where": ("airport records" if a["has_airport_records"] == "True"
                      else "Network Manager" if a["in_europe"] == "True" else "outside Europe"),
            "flags": flags,
            "limited": [anchor for anchor, _, item, _ in MAIN
                        if items.get(item, {}).get("accuracy_label") == "limited"],
            "main": main})
        files[code] = {"icao": code, "rows": {item: _row(r) for item, r in items.items()}}
    seen_items = {r["item"] for r in rows}
    payload = _lookup_base("airports", [i for i, _, _ in ITEMS if i in seen_items])
    payload["label_list"] = labels
    payload["airport_files"] = AIRPORT_FILES
    order = {"continent": 0, "country": 1}
    payload["regions"] = [{"key": f"{k}:{c}", "type": k, "name": v[0], "airports": v[1]}
                          for (k, c), v in sorted(regions.items(), key=lambda kv: (
                              order[kv[0][0]], kv[1][0] != "Europe", kv[1][0]))]
    payload["airports"] = airports
    return payload, files


def all_airport_numbers(rows: list[dict]) -> list[list]:
    """Numbers of the Airport overview about the table of every airport."""
    if not rows:
        return []
    page, src = "accuracy/index", str(ACC / ALL_AIRPORTS)
    first = {}
    for r in rows:
        first.setdefault(r["airport"], r)
    return [
        [page, "all_airports", "airports in the table of every airport", len(first), "", src],
        [page, "all_with_records", "airports of that table that send APDF data",
         sum(a["has_airport_records"] == "True" for a in first.values()), "", src],
        [page, "all_min_movements", "fewest movements of an airport in that table",
         min(int(float(a["movements"])) for a in first.values()), "", src],
    ]


def _limited(code: str, index: dict) -> list[str]:
    return [anchor for anchor, _, item, _ in MAIN if index[(code, item)]["accuracy_label"] == "limited"]


def airports_payload(eu_rows: list[dict], world_rows: list[dict], airports_csv: list[dict]) -> dict:
    """One lookup payload for the European and the worldwide top 100, each airport once.

    An airport of the European list takes its rows, reference and warnings from
    airport_accuracy_europe.csv; the others from airport_accuracy_world.csv.
    """
    eu_airports, eu_index = by_airport(eu_rows)
    world_airports, world_index = by_airport(world_rows)
    eu_codes = {a["airport"] for a in eu_airports}
    world_only = [a for a in world_airports if a["airport"] not in eu_codes]
    union = eu_airports + world_only
    index = dict(eu_index)
    index.update({k: v for k, v in world_index.items() if k[0] not in eu_codes})
    ground = {g["airport"] for g in ground_airports(union, airports_csv)}
    no_times = {a["airport"] for a in no_time_airports(union, index)}
    info = {g["airport"]: g for g in airports_csv}
    out_airports = []
    for a in union:
        code = a["airport"]
        g = info.get(code, {})
        in_eu = code in eu_codes
        out_airports.append({
            "icao": code, "name": a["name"], "country": a["country"],
            "ranks": {"europe": _n(g.get("rank_europe", "")), "world": _n(g.get("rank_world", ""))},
            "movements": {"nm": _n(g.get("nm_movements", "")), "opdi": _n(g.get("opdi_movements", ""))},
            "where": _where(a, in_eu),
            "flags": [f for f, s in (("ground", ground), ("no_times", no_times)) if code in s],
            "limited": _limited(code, index),
            "source": "europe" if in_eu else "world"})
    eu_by, eu_items = _airport_rows(eu_rows, eu_codes)
    world_by, world_items = _airport_rows(world_rows, {a["airport"] for a in world_only})
    payload = _lookup_base("airports", [i for i, _, _ in ITEMS if i in eu_items | world_items])
    payload["airports"] = out_airports
    payload["rows"] = {**eu_by, **world_by}
    return payload


def _overall_rows(rows: list[dict]) -> dict:
    """Per item: its rows in the layout the lookup reads, one per reference."""
    out = {}
    for item, _, _ in ITEMS:
        mine = sorted((r for r in rows if r["item"] == item), key=lambda r: REFERENCES.index(r["reference"]))
        if not mine:
            continue
        out[item] = [[
            REFERENCES.index(r["reference"]), _n(r.get("values_per_day", "")), _n(r["flights_eligible"]),
            _n(r["availability_own_pct"], 1), r["availability_own_label"], r["compared_with"],
            _n(r["reference_movements"]), _n(r["availability_ref_pct"], 1), r["availability_ref_label"],
            _n(r["compared"]), accuracy_text(r), _n(r["median_abs_diff_s"]), _n(r["p90_abs_diff_s"]),
            r["accuracy_label"]] for r in mine]
    return out


def _regions(region_rows: list[dict]) -> list[dict]:
    """The continents and countries of region_accuracy.csv, Europe first, then by name."""
    groups = {}
    for r in region_rows:
        groups.setdefault((r["region_type"], r["region"]), []).append(r)
    out = []
    for (kind, code), rows in groups.items():
        name = rows[0].get("region_name") or code
        out.append({"key": f"{kind}:{code}", "type": kind, "name": name, "rows": _overall_rows(rows)})
    order = {"continent": 0, "country": 1}
    out.sort(key=lambda g: (order.get(g["type"], 2), g["name"] != "Europe", g["name"]))
    return out


def overall_payload(items: list[dict], region_rows: list[dict] | None = None) -> dict:
    """The lookup payload of the overall page.

    ``overall`` holds the pooled rows of every item worldwide, one per
    reference; ``regions`` the same per continent and per country, from
    region_accuracy.csv when it exists (tools/accuracy), with Europe shown
    first and by default.
    """
    pooled = [r for r in items if r["days"] == POOLED]
    overall = _overall_rows(pooled)
    payload = _lookup_base("overall", overall)
    payload["overall"] = overall
    payload["regions"] = _regions(region_rows or [])
    return payload


#: The choices of "Show the busiest …" on the page; a region's card is pooled
#: again over its busiest N airports for each N smaller than its number of airports.
TOP_CHOICES = (10, 20, 50, 100, 200, 500)

#: The label rules of tools/accuracy/scoring.py (a test checks they are the same).
HIGH_PCT, PARTIAL_PCT = 80.0, 50.0
GOOD_PCT, FAIR_PCT = 80.0, 50.0
MIN_REFERENCE, MIN_COMPARED = 30, 30


def availability_label(pct: float | None) -> str:
    if pct is None:
        return ""
    return "high" if pct >= HIGH_PCT else "partial" if pct >= PARTIAL_PCT else "low"


def accuracy_label(pct: float | None, reference_movements: float, compared: float) -> str:
    if reference_movements < MIN_REFERENCE:
        return "no reference"
    if compared < MIN_COMPARED or pct is None:
        return "too few compared"
    return "good" if pct >= GOOD_PCT else "fair" if pct >= FAIR_PCT else "limited"


def pooled_airport_rows(rows: list[dict]) -> dict:
    """Per item, the rows of a selection of airports pooled into one region row
    per reference, in the layout of _overall_rows. Counts are summed; a share
    is the sum of what it counts over the sum of what it is out of. A median
    cannot be pooled from the airports' medians, so it is left out."""
    by_item = {}
    for r in rows:
        by_item.setdefault(r["item"], []).append(r)
    out = {}
    for item, _, _ in ITEMS:
        mine = by_item.get(item)
        if not mine:
            continue
        eligible = sum(num(r["flights_eligible"]) or 0 for r in mine)
        with_item = sum(num(r["flights_with_item"]) or 0 for r in mine)
        own = round(100 * with_item / eligible, 1) if eligible else None
        out_rows = []
        for ref in REFERENCES:
            sel = [r for r in mine if r["reference"] == ref]
            if not sel:
                continue
            if ref == "no reference":
                out_rows.append([REFERENCES.index(ref), None, _n(str(eligible)), own, availability_label(own),
                                 "", None, None, "", None, "", None, None, "no reference"])
                continue
            ref_mov = sum(num(r["reference_movements"]) or 0 for r in sel)
            found = sum(num(r["found"]) or 0 for r in sel)
            compared = sum(num(r["compared"]) or 0 for r in sel)
            agree = sum((num(r["accuracy_value_pct"]) or 0) * (num(r["compared"]) or 0) / 100 for r in sel)
            ref_pct = round(100 * found / ref_mov, 1) if ref_mov else None
            acc = round(100 * agree / compared, 1) if compared else None
            measure = next((r["accuracy_measure"] for r in sel if r["accuracy_measure"]), "")
            label = accuracy_label(acc, ref_mov, compared)
            text = accuracy_text({"accuracy_measure": measure, "accuracy_value_pct": "" if acc is None else str(acc)}) \
                if label not in ("no reference", "too few compared") else ""
            out_rows.append([REFERENCES.index(ref), None, _n(str(eligible)), own, availability_label(own),
                             next((r["compared_with"] for r in sel if r["compared_with"]), ""),
                             _n(str(ref_mov)), ref_pct, availability_label(ref_pct), _n(str(compared)), text,
                             None, None, label])
        out[item] = out_rows
    return out


def top_rows(all_rows: list[dict]) -> dict:
    """{region key: {N: rows}}: each region's card over its busiest N airports,
    for the N of TOP_CHOICES smaller than its number of airports. The region
    keys are those of the page ("global", "continent:<name>", "country:<code>")."""
    by_airport = {}
    for r in all_rows:
        by_airport.setdefault(r["airport"], []).append(r)
    first = {code: rs[0] for code, rs in by_airport.items()}
    members = {"global": sorted(first, key=lambda c: int(first[c]["rank"]))}
    for code, a in first.items():
        if a["continent"]:
            members.setdefault(f"continent:{a['continent']}", []).append(code)
        if a["country"]:
            members.setdefault(f"country:{a['country']}", []).append(code)
    rank_of = {"global": "rank", "continent": "rank_in_continent", "country": "rank_in_country"}
    out = {}
    for key, codes in members.items():
        col = rank_of[key.split(":")[0]]
        codes = sorted(codes, key=lambda c: int(first[c][col]))
        for n in TOP_CHOICES:
            if n >= len(codes):
                break
            out.setdefault(key, {})[str(n)] = pooled_airport_rows(
                [r for c in codes[:n] for r in by_airport[c]])
    return out


def lookup_include(scope: str) -> str:
    """The Markdown the accuracy pages include for the search widget."""
    anchors = "".join(f"[]{{#{a}}}" for a, _, _, _ in MAIN) + "\n\n" if scope != "overall" else ""
    return (HEADER + anchors
            + f'::: {{#acc-lookup-{scope} .acc-lookup data-scope="{scope}" '
              f'data-src="../../assets/pages/accuracy_lookup_{scope}.json"'
              + (' data-overall-src="../../assets/pages/accuracy_lookup_overall.json"' if scope == "airports" else "")
              + "}\n"
              "The search below needs JavaScript. Every figure is also in the files under "
              "[Downloads](#all-items).\n"
              ":::\n\n"
              '<link rel="stylesheet" href="../../assets/css/accuracy-lookup.css">\n'
              '<script src="../../assets/js/accuracy-lookup.js" defer></script>\n')


def dump_json(payload: dict) -> str:
    return json.dumps(payload, ensure_ascii=False, separators=(",", ":")) + "\n"


# ---------------------------------------------------------------------------
# Registered numbers
# ---------------------------------------------------------------------------

RULES = (
    ("day_a", "first day (10 June 2026)", 10), ("day_b", "second day (14 June 2026)", 14),
    ("day_c", "third day (17 June 2026)", 17), ("year", "year of the three days", 2026),
    ("w60", "seconds of the accuracy label", 60), ("w30", "seconds, share within 30 s", 30),
    ("w300", "seconds, share within 300 s", 300),
    ("nm_min", "minutes within which a time agrees with Network Manager's estimate", 5), ("high", "threshold of high and good, %", 80),
    ("half", "threshold of partial and fair, %", 50), ("min_n", "fewest movements for a label", 30),
    ("top", "airports per list", 100), ("ten_pct", "share of the route length, %", 10),
    ("stable_points", "points a stable share moves less than", 5),
    ("stable_s", "seconds a stable time moves less than", 10),
    ("ground_pct", "ground reception threshold, %", GROUND_NEARLY_ABSENT_PCT),
    ("match_h", "hours within which a record is matched", 6), ("bits", "bits of the aircraft address", 24),
    ("ring40", "radius, NM", 40), ("ring100", "radius, NM", 100),
)


def numbers(items: list[dict], spread: list[dict], eu: dict, world: dict) -> list[list]:
    out = []
    for page in ("accuracy/index", "accuracy/limitations"):
        out += [[page, mid, label, value, "", "rule"] for mid, label, value in RULES]
    pooled = {(r["item"], r["reference"]): r for r in items if r["days"] == POOLED}
    first = pooled[("flight list: FIRST_SEEN", "no reference")]
    per_day = [r for r in items if r["item"] == "flight list: FIRST_SEEN" and r["days"] != POOLED]
    src_items = str(ACC / "item_accuracy.csv")
    out.append(["accuracy/index", "items", "items in the overall table", len({r["item"] for r in items}), "",
                src_items])
    out.append(["accuracy/index", "flights", "flight-list rows, three days", round(num(first["flights_eligible"])),
                "", src_items])
    for r in per_day:
        out.append(["accuracy/index", f"flights_{r['days']}", f"flight-list rows on {r['days']}",
                    round(num(r["flights_eligible"])), "", src_items])
    out.append(["accuracy/index", "stable", "day-to-day measures that are stable",
                sum(s["stable"] == "True" for s in spread), len(spread), str(ACC / "day_spread.csv")])

    def add(page, mid, label, item, ref, column, transform=None):
        v = num(pooled[(item, ref)][column])
        if transform:
            v = transform(v)
        out.append([page, mid, label, round(v, 1), "", src_items])

    for page in ("accuracy/index", "accuracy/limitations"):
        add(page, "atot_ref", "recorded take-offs with an ATOT, %", "ATOT", "airport records", "availability_ref_pct")
        add(page, "atot_w60", "ATOT within 60 s, %", "ATOT", "airport records", "within_60s_pct")
        add(page, "aldt_ref", "recorded landings with an ALDT, %", "ALDT", "airport records", "availability_ref_pct")
        add(page, "aldt_w60", "ALDT within 60 s, %", "ALDT", "airport records", "within_60s_pct")
        add(page, "aobt_ref", "recorded off-blocks with an AOBT, %", "AOBT", "airport records",
            "availability_ref_pct")
        add(page, "aobt_w60", "AOBT within 60 s, %", "AOBT", "airport records", "within_60s_pct")
        add(page, "aibt_ref", "recorded in-blocks with an AIBT, %", "AIBT", "airport records",
            "availability_ref_pct")
        add(page, "aibt_w60", "AIBT within 60 s, %", "AIBT", "airport records", "within_60s_pct")
    lim = "accuracy/limitations"
    add(lim, "adep_missing", "flights without adep, %", "flight list: ADEP", "Network Manager",
        "availability_own_pct", lambda v: 100 - v)
    add(lim, "ades_missing", "flights without ades, %", "flight list: ADES", "Network Manager",
        "availability_own_pct", lambda v: 100 - v)
    add(lim, "type_missing", "NM flights without a type, %", "flight list: TYPECODE", "Network Manager",
        "availability_ref_pct", lambda v: 100 - v)
    for m in ("acdm", "legacy"):
        add(lim, f"atot_{m}_w60", f"ATOT ({m}) within 60 s, %", f"ATOT ({m})", "airport records", "within_60s_pct")
        add(lim, f"aldt_{m}_w60", f"ALDT ({m}) within 60 s, %", f"ALDT ({m})", "airport records", "within_60s_pct")
    add(lim, "aibt_median", "AIBT median difference, s", "AIBT", "airport records", "median_abs_diff_s")
    add(lim, "aibt_mean_earlier", "AIBT: how much earlier than the record on average, within 300 s, s", "AIBT",
        "airport records", "mean_signed_diff_within_300s_s", lambda v: -v)
    add(lim, "aobt_median", "AOBT median difference, s", "AOBT", "airport records", "median_abs_diff_s")
    add(lim, "aobt_mean_signed", "AOBT mean signed difference within 300 s, s", "AOBT", "airport records",
        "mean_signed_diff_within_300s_s")

    src_eu = str(ACC / "airport_accuracy_europe.csv")
    for key in ("airports", "with_records", "without_records", "ground", "no_times"):
        for page in ("accuracy/limitations", "accuracy/index"):
            out.append([page, f"eu_{key}", f"European airports: {key}", eu[key], "", src_eu])
    for anchor, c in eu["stats"].items():
        for lab, n in c.items():
            out.append(["accuracy/index", f"eu_{anchor}_{lab}", f"airports labelled {lab} for {anchor}", n, "",
                        src_eu])
    src_w = str(ACC / "airport_accuracy_world.csv")
    for key in ("airports", "outside", "in_europe", "with_records"):
        out.append(["accuracy/index", f"world_{key}", f"world airports: {key}", world[key], "", src_w])
    return out


#: Day and reading of offblock_causes.csv the pages quote: the day whose
#: position reports were read first, with the default settings.
CAUSES_DAY = "2026-06-14"


def off_block_numbers(first_seen: list[dict], causes: list[dict], divided: list[dict]) -> list[list]:
    """Numbers of the off-block tables and of tracks_divided.csv, for the Limitations page."""
    lim = "accuracy/limitations"
    out = []
    src = str(ACC / "offblock_first_seen_on.csv")
    pooled = {r["first_seen_on"]: r for r in first_seen if r["day"] == "3 days"}
    for where in ("stand", "apron", "taxiway"):
        r = pooled.get(where)
        if r:
            out.append([lim, f"aobt_{where}_w60", f"AOBT first seen on: {where}, within 60 s, %",
                        num(r["pct_within_60s"]), r["off_block_times"], src])
            out.append([lim, f"aobt_{where}_median", f"AOBT first seen on: {where}, median difference, s",
                        num(r["median_abs_diff_s"]), r["off_block_times"], src])
    r = pooled.get("all")
    if r:
        out.append([lim, "aobt_at_stand_w60", "AOBT when received at the stand before off-block, within 60 s, %",
                    num(r["pct_within_60s_when_received_at_stand"]), r["n_received_at_stand"], src])
        out.append([lim, "aobt_at_stand_median", "AOBT when received at the stand before off-block, median difference, s",
                    num(r["median_abs_diff_s_when_received_at_stand"]), r["n_received_at_stand"], src])
    src = str(ACC / "offblock_causes.csv")
    day = {(r["item"], r["scope"]): r for r in causes
           if r["day"] == CAUSES_DAY and r["read_from"] == "reports" and r["method"] == "current"
           and not r["airport"]}
    for mid, label, key in (
            ("dep_at_stand", "recorded off-blocks received before the off-block time, %", ("off-block", "all airports")),
            ("dep_at_stand_received", "the same at airports whose stands are received, %",
             ("off-block", "airports whose stands are received")),
            ("arr_at_stand_received", "recorded in-blocks received after the in-block time, at airports whose "
             "stands are received, %", ("in-block", "airports whose stands are received"))):
        r = day.get(key)
        if r:
            out.append([lim, mid, f"{label} ({CAUSES_DAY})", num(r["pct_received_at_stand"]), r["records"], src])
    if divided:
        src = str(ACC / "tracks_divided.csv")
        per_day = [int(r["tracks_divided_into_flights"]) for r in divided]
        tracks = sum(int(r["tracks"]) for r in divided)
        out.append([lim, "divided_min", "tracks divided into flights, fewest on a day", min(per_day), "", src])
        out.append([lim, "divided_max", "tracks divided into flights, most on a day", max(per_day), "", src])
        out.append([lim, "divided_pct", "tracks divided into flights, % of the tracks of the three days",
                    round(100 * sum(per_day) / tracks, 1), tracks, src])
    return out


def read_optional(root: Path, name: str) -> list[dict]:
    """A staged table, or no rows when the file is not there."""
    return read(root, name) if (root / ACC / name).exists() else []


# ---------------------------------------------------------------------------
# Command line
# ---------------------------------------------------------------------------


def build(root: Path) -> dict[Path, str]:
    items = read(root, "item_accuracy.csv")
    global POOLED
    POOLED = pooled_label(items)  # "all three days", "all 31 days", ...
    ITEM_SIDE.clear()
    ITEM_SIDE.update({r["item"]: r["side"] or "any" for r in items})
    global DAYS, DAY_NAMES
    DAYS = tuple(sorted({r["days"] for r in items if r["days"] != POOLED}))
    DAY_NAMES = {d: day_name(d) for d in DAYS}
    spread = read(root, "day_spread.csv")
    eu_rows = read(root, "airport_accuracy_europe.csv")
    world_rows = read(root, "airport_accuracy_world.csv")
    airports = read(root, "airports.csv")
    pages = overall_tables(items, spread)
    eu_pages, eu = europe_tables(eu_rows, airports)
    world = world_facts(world_rows)
    pages.update(eu_pages)
    labels = pages.pop("algorithms_labels")
    wanted = {root / OUT_DIR / f"{name}.md": HEADER + text for name, text in pages.items()}
    wanted[root / ALGORITHMS_LABELS] = HEADER + labels
    wanted[root / VARIABLES] = variables_text()
    out = io.StringIO()
    writer = csv.writer(out, lineterminator="\n")
    writer.writerow(NUMBER_COLUMNS)
    writer.writerows(numbers(items, spread, eu, world))
    all_rows = read_gz(root, ALL_AIRPORTS)
    writer.writerows(all_airport_numbers(all_rows))
    writer.writerows(off_block_numbers(read_optional(root, "offblock_first_seen_on.csv"),
                                       read_optional(root, "offblock_causes.csv"),
                                       read_optional(root, "tracks_divided.csv")))
    wanted[root / NUMBERS_CSV] = out.getvalue()
    if all_rows:
        airports_lookup, airport_files = all_airports_payload(all_rows, airports)
        for code, data in airport_files.items():
            wanted[root / AIRPORT_JSON.format(icao=code)] = dump_json(data)
    else:  # no table of every airport: the two top-100 lists
        airports_lookup = airports_payload(eu_rows, world_rows, airports)
    overall_lookup = overall_payload(items, read_optional(root, "region_accuracy.csv"))
    if all_rows:
        overall_lookup["top"] = top_rows(all_rows)
        airports_lookup["top_choices"] = list(TOP_CHOICES)
    payloads = {"airports": airports_lookup, "overall": overall_lookup}
    for scope, payload in payloads.items():
        wanted[root / LOOKUP_JSON.format(scope=scope)] = dump_json(payload)
        if scope == "airports":  # one widget on the page: the region cards and every airport
            wanted[root / OUT_DIR / f"{scope}_lookup.md"] = lookup_include(scope)
    return wanted


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument("--check", action="store_true", help="only report whether files are out of date")
    args = parser.parse_args(argv)
    wanted = build(args.root)
    stale = [p for p, t in wanted.items() if not p.is_file() or p.read_text(encoding="utf-8") != t]
    # Generated Markdown that is no longer wanted.
    unwanted = sorted(p for p in (args.root / OUT_DIR).glob("*.md")
                      if p not in wanted and p.read_text(encoding="utf-8").startswith(HEADER))
    # Lookup payloads of scopes that no longer exist (the old europe and world pages).
    unwanted += sorted(p for p in (args.root / LOOKUP_JSON.format(scope="x")).parent.glob("accuracy_lookup_*.json")
                       if p not in wanted)
    # Files of airports that are no longer in the table.
    unwanted += sorted(p for p in (args.root / AIRPORT_JSON.format(icao="x")).parent.glob("*.json")
                       if p not in wanted)
    if args.check:
        for p in stale + unwanted:
            print(f"out of date: {p.relative_to(args.root)}")
        return 1 if stale or unwanted else 0
    for path, content in wanted.items():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
    for path in unwanted:
        path.unlink()
    print(f"wrote {len(wanted)} files, removed {len(unwanted)} stale ones")
    return 0


if __name__ == "__main__":
    sys.exit(main())
