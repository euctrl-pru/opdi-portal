"""Tests of the accuracy calculation (tools/accuracy).

The first part is the arithmetic and the labels of the scoring step, ported
with the code from ``tests/benchmarks/test_airport_accuracy.py`` of the
``opdi`` repository. The second part checks the extract step (DuckDB) on
small invented tables and files: the matching of flights with records, and
one whole day from published-style files to the tables.
"""

import datetime as dt
import json
import math
import sys
from pathlib import Path

import duckdb
import numpy as np
import pandas as pd
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

import tools.accuracy.scoring as aa  # noqa: E402
from tools.accuracy import cli, extract, references  # noqa: E402

# ---------------------------------------------------------------- labels


@pytest.mark.parametrize(
    "pct, label",
    [
        (100.0, "high"),
        (80.0, "high"),
        (79.9, "partial"),
        (50.0, "partial"),
        (49.9, "low"),
        (0.0, "low"),
        (None, None),
        (float("nan"), None),
    ],
)
def test_availability_label(pct, label):
    assert aa.availability_label(pct) == label


@pytest.mark.parametrize(
    "pct, refs, compared, label",
    [
        (80.0, 30, 30, "good"),
        (79.9, 500, 400, "fair"),
        (50.0, 500, 400, "fair"),
        (49.9, 500, 400, "limited"),
        (95.0, 29, 29, "no reference"),
        (95.0, 0, 0, "no reference"),
        (95.0, 300, 12, "too few compared"),
        (None, 300, 0, "too few compared"),
    ],
)
def test_accuracy_label(pct, refs, compared, label):
    assert aa.accuracy_label(pct, refs, compared) == label


# ---------------------------------------------------------------- items


@pytest.mark.parametrize(
    "item, side",
    [
        ("ATOT", "departure"),
        ("ATOT (acdm)", "departure"),
        ("AOBT", "departure"),
        ("line-up", "departure"),
        ("take-off-roll", "departure"),
        ("xing-40nm outbound", "departure"),
        ("ALDT", "arrival"),
        ("ALDT (legacy)", "arrival"),
        ("AIBT", "arrival"),
        ("runway-vacated", "arrival"),
        ("xing-runway-threshold", "arrival"),
        ("go-around", "arrival"),
        ("holding-start", "arrival"),
        ("pms-merge-point", "arrival"),
        ("xing-100nm inbound", "arrival"),
        ("top-of-climb", "any"),
        ("entry-parking_position", "any"),
        ("xing-fl100", "any"),
        ("flight list: ATOT", "departure"),
        ("flight list: STND_ARR", "arrival"),
        ("flight list: C40_DEP", "departure"),
        ("flight list: C100_ARR", "arrival"),
        ("flight list: RWY_DEP", "departure"),
        ("flight list: ADEP", "any"),
        ("flight list: FIRST_SEEN", "any"),
        ("measurement: Distance flown (NM)", "any"),
    ],
)
def test_item_side(item, side):
    assert aa.item_side(item) == side


@pytest.mark.parametrize(
    "icao, europe",
    [
        ("EGLL", True),
        ("LFPG", True),
        ("LTFM", True),
        ("BIKF", True),
        ("GCLP", True),
        ("UKBB", True),
        ("UDYZ", True),
        ("KJFK", False),
        ("OMDB", False),
        ("GMMN", False),
        ("UUEE", False),
        (None, False),
        ("", False),
    ],
)
def test_is_european(icao, europe):
    assert aa.is_european(icao) is europe


# ---------------------------------------------------------------- times


def test_time_stats_shares_median_p90_and_signed_mean():
    d = np.array([-10.0, 20.0, 50.0, -90.0, 400.0])
    s = aa.time_stats(d)
    assert s["compared"] == 5
    assert s["within_30s_pct"] == pytest.approx(40.0)
    assert s["within_60s_pct"] == pytest.approx(60.0)
    assert s["within_300s_pct"] == pytest.approx(80.0)
    assert s["median_abs_diff_s"] == pytest.approx(50.0)
    assert s["p90_abs_diff_s"] == pytest.approx(np.percentile(np.abs(d), 90))
    # The signed mean leaves out the differences over 300 s, as the scorecard does.
    assert s["mean_signed_diff_within_300s_s"] == pytest.approx((-10 + 20 + 50 - 90) / 4)


def test_time_stats_of_nothing_is_empty_not_zero():
    s = aa.time_stats(np.array([]))
    assert s["compared"] == 0
    assert all(s[k] is None or math.isnan(s[k]) for k in s if k != "compared")


def _matched():
    # Two records at EDDF (one found twice), one at LFPG; a record key per record.
    return pd.DataFrame(
        {
            "item": ["ATOT", "ATOT", "ATOT", "ATOT"],
            "airport": ["EDDF", "EDDF", "EDDF", "LFPG"],
            "rec_key": ["a", "a", "b", "c"],
            "diff_s": [10.0, 70.0, -20.0, 200.0],
        }
    )


def test_score_times_per_airport_counts_records_found_once():
    refs = pd.DataFrame(
        {"item": ["ATOT", "ATOT"], "airport": ["EDDF", "LFPG"], "reference_movements": [4, 2]}
    )
    out = aa.score_times(_matched(), refs, ["item", "airport"]).set_index("airport")
    assert out.loc["EDDF", "found"] == 2
    assert out.loc["EDDF", "availability_ref_pct"] == pytest.approx(50.0)
    assert out.loc["EDDF", "compared"] == 3
    assert out.loc["EDDF", "within_60s_pct"] == pytest.approx(200 / 3)
    assert out.loc["LFPG", "found"] == 1
    assert out.loc["LFPG", "within_60s_pct"] == pytest.approx(0.0)


def test_score_times_keeps_airports_with_records_and_no_event():
    refs = pd.DataFrame(
        {"item": ["ATOT", "ATOT"], "airport": ["EDDF", "LIRF"], "reference_movements": [4, 7]}
    )
    out = aa.score_times(_matched(), refs, ["item", "airport"]).set_index("airport")
    assert out.loc["LIRF", "found"] == 0
    assert out.loc["LIRF", "availability_ref_pct"] == pytest.approx(0.0)
    assert out.loc["LIRF", "compared"] == 0
    # A found record at an airport the reference table does not list is not dropped.
    assert "LFPG" in out.index


def test_score_times_pooled_equals_sum_of_airports():
    refs = pd.DataFrame(
        {"item": ["ATOT", "ATOT"], "airport": ["EDDF", "LFPG"], "reference_movements": [4, 2]}
    )
    m = _matched()
    pooled = aa.score_times(
        m, refs.groupby("item", as_index=False)["reference_movements"].sum(), ["item"]
    ).iloc[0]
    assert pooled["found"] == 3
    assert pooled["reference_movements"] == 6
    assert pooled["compared"] == 4
    assert pooled["within_60s_pct"] == pytest.approx(50.0)


# ---------------------------------------------------------------- equal values


@pytest.mark.parametrize(
    "named, rec, kind, verdict",
    [
        ("09L", "9L", "runway", "equal"),
        ("27R", "09L", "runway", "differs"),
        (None, "09L", "runway", "none named"),
        ("09L", None, "runway", "no record value"),
        ("A 12", "a12", "stand", "equal"),
        ("012", "12", "stand", "equal"),
        ("B1", "B2", "stand", "differs"),
        ("None", "B2", "stand", "none named"),
        ("EGLL", "EGLL", "airport", "equal"),
        ("EGKK", "EGLL", "airport", "differs"),
        (None, "EGLL", "airport", "none named"),
    ],
)
def test_agreement(named, rec, kind, verdict):
    assert aa.agreement(named, rec, kind) == verdict


def test_score_equal_separates_availability_from_accuracy():
    f = pd.DataFrame(
        {
            "item": ["RWY"] * 5,
            "airport": ["EDDF"] * 5,
            "named": ["25C", "25C", None, "07C", "25C"],
            "recorded": ["25C", "25C", "25C", "25C", None],
        }
    )
    refs = pd.DataFrame({"item": ["RWY"], "airport": ["EDDF"], "reference_movements": [10]})
    out = aa.score_equal(f, refs, ["item", "airport"], "runway").iloc[0]
    # Five records matched, four of them name a runway; OPDI names one for three of those.
    assert out["found"] == 3
    assert out["availability_ref_pct"] == pytest.approx(30.0)
    assert out["compared"] == 3
    assert out["share_equal_pct"] == pytest.approx(200 / 3)


# ---------------------------------------------------------------- own availability


def test_own_availability_fills_items_an_airport_never_has():
    bases = pd.DataFrame(
        {
            "airport": ["EDDF", "EDDF", "EDDF", "KJFK", "KJFK", "KJFK"],
            "side": ["departure", "arrival", "any"] * 2,
            "flights": [10, 8, 17, 5, 5, 9],
        }
    )
    carriers = pd.DataFrame(
        {"airport": ["EDDF", "KJFK"], "item": ["ATOT", "top-of-climb"], "carriers": [7, 9]}
    )
    out = aa.own_availability(bases, carriers, ["ATOT", "top-of-climb"])
    out = out.set_index(["airport", "item"])
    assert out.loc[("EDDF", "ATOT"), "flights_eligible"] == 10
    assert out.loc[("EDDF", "ATOT"), "availability_own_pct"] == pytest.approx(70.0)
    assert out.loc[("KJFK", "ATOT"), "flights_with_item"] == 0
    assert out.loc[("KJFK", "top-of-climb"), "flights_eligible"] == 9
    assert out.loc[("KJFK", "top-of-climb"), "availability_own_pct"] == pytest.approx(100.0)


# ---------------------------------------------------------------- day spread


def test_day_spread_is_max_minus_min_per_measure():
    per_day = pd.DataFrame(
        {
            "day": ["2026-06-10", "2026-06-14", "2026-06-17"],
            "item": ["ATOT"] * 3,
            "reference": ["airport records"] * 3,
            "within_60s_pct": [92.0, 93.0, 95.5],
            "median_abs_diff_s": [20.0, 21.0, 19.0],
        }
    )
    out = aa.day_spread(per_day, ["item", "reference"], ["within_60s_pct", "median_abs_diff_s"])
    w = out[out["measure"] == "within_60s_pct"].iloc[0]
    assert w["spread"] == pytest.approx(3.5)
    assert w["2026-06-14"] == pytest.approx(93.0)
    assert bool(w["stable"]) is True
    m = out[out["measure"] == "median_abs_diff_s"].iloc[0]
    assert m["spread"] == pytest.approx(2.0)


def test_day_spread_flags_a_share_that_moves_more_than_five_points():
    per_day = pd.DataFrame(
        {"day": ["a", "b", "c"], "item": ["AOBT"] * 3, "availability_own_pct": [30.0, 37.0, 31.0]}
    )
    out = aa.day_spread(per_day, ["item"], ["availability_own_pct"]).iloc[0]
    assert bool(out["stable"]) is False


# ---------------------------------------------------------------- airports


def test_top_airports_ranks_by_movements_and_filters_europe():
    counts = pd.Series({"EGLL": 50, "KJFK": 90, "LFPG": 70, "EDDF": 70, "EHAM": 10})
    eu = aa.top_airports(counts, 3, europe_only=True)
    assert list(eu["airport"]) == ["EDDF", "LFPG", "EGLL"]
    assert list(eu["rank"]) == [1, 2, 3]
    world = aa.top_airports(counts, 2, europe_only=False)
    assert list(world["airport"]) == ["KJFK", "EDDF"]


# ---------------------------------------------------------------- which reference


@pytest.mark.parametrize(
    "item, records, europe, ref",
    [
        ("ATOT", True, True, "airport records"),
        ("ATOT", False, True, "Network Manager"),
        ("ATOT", False, False, "Network Manager"),  # outside Europe: take-off times of the flights to Europe
        ("ALDT", False, False, "Network Manager"),  # outside Europe too, within 5 min
        ("flight list: ATOT", False, False, "Network Manager"),
        ("flight list: ALDT", False, False, "Network Manager"),
        ("AOBT", False, True, None),
        ("flight list: ALDT", False, True, "Network Manager"),
        ("flight list: STND_DEP", True, True, "airport records"),
        ("flight list: ADEP", False, False, "Network Manager"),
        ("flight list: ADEP", True, True, "Network Manager"),
        ("top-of-climb", True, True, None),
    ],
)
def test_reference_for(item, records, europe, ref):
    assert aa.reference_for(item, records, europe) == ref


# ---------------------------------------------------------------- the tables end to end


def _extracts():
    """Two days, two airports with airport records (EDDF) or without (LOWW), one outside Europe."""
    days = ["2026-06-10", "2026-06-14"]
    x = {}
    x["apdf_events"] = pd.DataFrame(
        {
            "item": ["ATOT", "ATOT", "AOBT"],
            "kind": ["ATOT", "ATOT", "AOBT"],
            "rec_apt": ["EDDF"] * 3,
            "rec_key": ["k1", "k2", "k3"],
            "diff_s": [10.0, 90.0, 30.0],
            "subminute": [True] * 3,
            "runway": ["25C", "07C", None],
            "rec_rwy": ["25C"] * 3,
            "stand": [None, None, "A1"],
            "rec_stand": [None, None, "A1"],
            "day": days[0],
        }
    )
    x["apdf_records"] = pd.DataFrame(
        {
            "kind": ["ATOT", "AOBT", "ALDT"],
            "rec_apt": ["EDDF"] * 3,
            "reference_movements": [4, 4, 3],
            "with_runway": [4, 0, 3],
            "with_stand": [0, 4, 0],
            "reference_tracked": [3, 3, 2],
            "movements_all": [5, 5, 3],
            "day": days[0],
        }
    )
    x["apdf_flight_list"] = pd.DataFrame(
        {
            "column": ["ATOT", "ATOT"],
            "kind": ["ATOT", "ATOT"],
            "rec_apt": ["EDDF", "EDDF"],
            "rec_key": ["k1", "k2"],
            "diff_s": [5.0, None],
            "subminute": [True, True],
            "named_rwy": ["25C", "25C"],
            "rec_rwy": ["25C", "25C"],
            "named_stand": [None, None],
            "rec_stand": [None, None],
            "day": days[0],
        }
    )
    x["nm"] = pd.DataFrame(
        {
            "nm_adep": ["LOWW", "LOWW", "EDDF"],
            "nm_ades": ["EDDF", "KJFK", "LOWW"],
            "nm_type": ["A320", "B77W", "A320"],
            "route_nm": [300.0, 3600.0, 300.0],
            "matched": [True, True, False],
            "adep": ["LOWW", "LOWW", None],
            "ades": ["EDDF", None, None],
            "typecode": ["A320", "B77W", None],
            "fl_atot_diff_s": [20.0, None, None],
            "fl_aldt_diff_s": [None, None, None],
            "ev_atot_diff_s": [20.0, 400.0, None],
            "ev_aldt_diff_s": [None, None, None],
            "distance_nm": [290.0, 2000.0, None],
            "day": days[1],
        }
    )
    x["nm_counts"] = pd.DataFrame(
        {
            "airport": ["LOWW", "EDDF", "EDDF", "LOWW", "KJFK"],
            "side": ["departure", "departure", "arrival", "arrival", "arrival"],
            "nm_flights": [2, 1, 1, 1, 1],
            "day": days[1],
        }
    )
    bases = []
    for d in days:
        for a, n in (("EDDF", 10), ("LOWW", 6), ("KJFK", 20)):
            for s in aa.SIDE_BASE:
                bases.append({"airport": a, "side": s, "flights": n, "day": d})
    x["own_bases"] = pd.DataFrame(bases)
    x["own_carriers"] = pd.DataFrame(
        {
            "airport": ["EDDF", "KJFK", "EDDF"],
            "item": ["ATOT", "ATOT", "AOBT"],
            "carriers": [8, 15, 2],
            "day": [days[0], days[0], days[1]],
        }
    )
    x["own_pooled"] = pd.DataFrame(
        {
            "item": ["ATOT", "AOBT", "top-of-climb", "ATOT", "AOBT", "top-of-climb"],
            "values": [30, 4, 50, 31, 5, 52],
            "flights_with_item": [28, 4, 40, 29, 5, 41],
            "flights_eligible": [36, 36, 40, 36, 36, 41],
            "side": ["departure", "departure", "any"] * 2,
            "day": [days[0]] * 3 + [days[1]] * 3,
        }
    )
    x["airports"] = pd.DataFrame(
        {
            "airport": ["EDDF", "LOWW", "KJFK"],
            "name": ["Frankfurt", "Vienna", "JFK"],
            "iso_country": ["DE", "AT", "US"],
        }
    )
    x["meta"] = {d: {"flights": 1, "events": 1, "root": "r"} for d in days}
    return x


def test_build_tables_item_rows():
    t = aa.build_tables(_extracts())["item_accuracy.csv"]
    allx = t[t["days"] == "all 2 days"]
    atot = allx[(allx["item"] == "ATOT") & (allx["reference"] == "airport records")].iloc[0]
    assert atot["reference_movements"] == 4
    assert atot["found"] == 2
    assert atot["within_60s_pct"] == pytest.approx(50.0)
    assert atot["flights_with_item"] == 57
    # The Network Manager take-off times count only at European airports without records.
    nm = allx[(allx["item"] == "ATOT") & (allx["reference"] == "Network Manager")].iloc[0]
    assert nm["reference_movements"] == 2
    assert nm["compared"] == 2
    tc = allx[allx["item"] == "top-of-climb"].iloc[0]
    assert tc["reference"] == "no reference"
    assert tc["accuracy_label"] == "no reference"
    assert tc["values_per_day"] == pytest.approx(51.0)
    adep = allx[allx["item"] == "flight list: ADEP"].iloc[0]
    assert adep["reference_movements"] == 3
    assert adep["found"] == 2
    assert adep["share_equal_pct"] == pytest.approx(100.0)
    rwy = allx[allx["item"] == "flight list: RWY_DEP"].iloc[0]
    assert rwy["reference_movements"] == 4
    assert rwy["share_equal_pct"] == pytest.approx(100.0)


def test_build_tables_airports():
    b = aa.build_tables(_extracts())
    eu = b["airport_accuracy_europe.csv"]
    assert set(eu["airport"]) == {"EDDF", "LOWW"}
    assert eu.groupby("airport")["item"].nunique().nunique() == 1  # every airport, every item
    loww = eu[(eu["airport"] == "LOWW") & (eu["item"] == "ATOT")].iloc[0]
    assert loww["reference"] == "Network Manager"
    assert loww["accuracy_label"] == "no reference"  # 2 movements only
    eddf_aobt = eu[(eu["airport"] == "EDDF") & (eu["item"] == "AOBT")].iloc[0]
    assert eddf_aobt["reference"] == "airport records"
    assert eddf_aobt["flights_eligible"] == 20
    assert eddf_aobt["availability_own_pct"] == pytest.approx(10.0)
    named = eu[(eu["airport"] == "EDDF") & (eu["item"] == "ATOT runway (info.runway)")].iloc[0]
    assert pd.isna(named["flights_with_item"])
    rwy = eu[(eu["airport"] == "EDDF") & (eu["item"] == "flight list: RWY_DEP")].iloc[0]
    assert rwy["flights_eligible"] == 20
    w = b["airport_accuracy_world.csv"]
    assert w["airport"].iloc[0] == "KJFK"
    jfk = w[(w["airport"] == "KJFK") & (w["item"] == "AOBT")].iloc[0]
    assert jfk["reference"] == "no reference"
    assert "outside Europe" in jfk["reference_note"]
    ap = b["airports.csv"]
    assert ap.set_index("airport").loc["EDDF", "departures_with_take_off_pct"] == pytest.approx(
        40.0
    )



def test_airport_regions_europe_by_the_pages_rule_then_ourairports():
    x = _extracts()
    r = aa.airport_regions(x, ["EDDF", "LOWW", "KJFK"]).set_index("airport")
    assert r.loc["EDDF", "continent"] == "Europe"
    assert r.loc["KJFK", "continent"] == "North America"
    assert r.loc["LOWW", "country"] == "AT"
    assert r.loc["LOWW", "country_name"] == "Austria"


def test_region_table_per_continent():
    x = _extracts()
    cmp = aa.comparisons(x)
    regions = aa.airport_regions(x, ["EDDF", "LOWW", "KJFK"])
    t = aa.region_table(x, cmp, {"EDDF"}, regions, "continent")
    eu = t[t["continent"] == "Europe"]
    atot = eu[(eu["item"] == "ATOT") & (eu["reference"] == "airport records")].iloc[0]
    assert atot["reference_movements"] == 4
    assert atot["found"] == 2
    # Network Manager take-off times only at the European airport without records (LOWW).
    nm = eu[(eu["item"] == "ATOT") & (eu["reference"] == "Network Manager")].iloc[0]
    assert nm["reference_movements"] == 2
    aobt = eu[eu["item"] == "AOBT"].iloc[0]
    assert aobt["flights_eligible"] == 32  # EDDF 2 x 10 and LOWW 2 x 6 departures
    assert aobt["availability_own_pct"] == pytest.approx(6.25)
    na = t[(t["continent"] == "North America") & (t["item"] == "ATOT")]
    assert list(na["reference"]) == ["no reference"]
    assert na.iloc[0]["availability_own_pct"] == pytest.approx(37.5)


def test_region_table_per_country():
    x = _extracts()
    t = aa.region_table(
        x, aa.comparisons(x), {"EDDF"}, aa.airport_regions(x, ["EDDF", "LOWW", "KJFK"]), "country"
    )
    assert set(t["country"]) == {"DE", "AT", "US"}
    de = t[(t["country"] == "DE") & (t["item"] == "ATOT") & (t["reference"] == "airport records")]
    assert de.iloc[0]["reference_movements"] == 4


def test_all_airports_keeps_those_with_enough_movements_and_ranks_them():
    f = aa.all_airports(_extracts()).set_index("airport")
    assert set(f.index) == {"KJFK", "EDDF"}  # LOWW has 24 movements, under 30
    assert f.loc["KJFK", "rank"] == 1 and f.loc["EDDF", "rank"] == 2
    assert f.loc["EDDF", "rank_in_continent"] == 1 and f.loc["KJFK", "rank_in_continent"] == 1
    assert f.loc["EDDF", "movements"] == 40


def test_build_tables_all_airports_and_regions():
    b = aa.build_tables(_extracts())
    a = b["airport_accuracy_all.csv"]
    assert list(a.columns) == aa.ALL_AIRPORT_COLUMNS
    assert set(a["airport"]) == {"KJFK", "EDDF"}
    assert a.groupby("airport")["item"].nunique().nunique() == 1
    eddf = a[(a["airport"] == "EDDF") & (a["item"] == "AOBT")].iloc[0]
    assert eddf["continent"] == "Europe" and eddf["reference"] == "airport records"
    r = b["region_accuracy.csv"]
    assert list(r.columns) == aa.REGION_COLUMNS
    assert set(r.loc[r["region_type"] == "continent", "region"]) == {"Europe", "North America"}
    us = r[(r["region_type"] == "country") & (r["region"] == "US")].iloc[0]
    assert us["region_name"] == "United States"

# ---------------------------------------------------------------- record runways


def _runways():
    """Runway rows in the shape of ``oa_runways`` (OurAirports)."""
    return pd.DataFrame(
        {
            "airport_ident": ["ENBR", "UGTB", "UGTB", "EGLL", "EGLL"],
            "le_ident": ["17", "13L", "13R", "09L", "09R"],
            "he_ident": ["35", "31R", "31L", "27R", "27L"],
            "closed": [False, True, False, False, False],
        }
    )


def test_record_runways_keeps_a_runway_of_the_airport():
    values = pd.DataFrame({"rec_apt": ["EGLL", "ENBR"], "rec_rwy": ["27L", "035"]})
    out = aa.record_runways(values, _runways())
    assert out["rwy_key"].tolist() == ["27L", "35"]


def test_record_runways_drops_a_value_that_is_no_runway_of_the_airport():
    # Every Bergen record names runway "01"; Bergen has one runway, 17/35.
    values = pd.DataFrame({"rec_apt": ["ENBR"], "rec_rwy": ["01"]})
    assert aa.record_runways(values, _runways())["rwy_key"].tolist() == [None]


def test_record_runways_gives_the_side_of_the_only_open_runway_of_that_number():
    # Tbilisi: 13L/31R is closed, so a record "31" can only be 31L.
    values = pd.DataFrame({"rec_apt": ["UGTB", "UGTB"], "rec_rwy": ["31", "13"]})
    assert aa.record_runways(values, _runways())["rwy_key"].tolist() == ["31L", "13R"]


def test_record_runways_leaves_a_number_without_side_unknown_when_two_runways_carry_it():
    values = pd.DataFrame({"rec_apt": ["EGLL"], "rec_rwy": ["27"]})
    assert aa.record_runways(values, _runways())["rwy_key"].tolist() == [None]


def test_record_runways_keeps_the_value_of_an_airport_with_no_runway_in_the_table():
    values = pd.DataFrame({"rec_apt": ["LXXX", "LXXX"], "rec_rwy": ["01", None]})
    assert aa.record_runways(values, _runways())["rwy_key"].tolist() == ["01", None]


# ---------------------------------------------------------------------------
# The extract step (DuckDB): flights against records
# ---------------------------------------------------------------------------

_FLX_COLUMNS = [
    "flight_id", "icao24", "cs", "adep", "ades", "typecode", "fs", "ls", "fl_atot", "fl_aldt",
    "fl_aobt", "fl_aibt", "rwy_dep", "rwy_arr", "stnd_dep", "stnd_arr", "c40_dep", "c100_dep",
    "c40_arr", "c100_arr", "mov_dep", "mov_arr",
]  # fmt: skip


def _flight_row(flight, adep, ades, atot, aldt):
    return (
        flight, "4b1234", "SWR12", adep, ades, "A320", atot, aldt, atot, aldt,
        None, None, "16", "34", None, None, None, None, None, None, True, True,
    )  # fmt: skip


def _con(**tables):
    """A DuckDB connection with each frame as a table of that name."""
    con = extract.connect()
    for name, frame in tables.items():
        con.register(f"{name}_df", frame)
        con.execute(f"CREATE TABLE {name} AS SELECT * FROM {name}_df")
        con.unregister(f"{name}_df")
    return con


def _recs(rows):
    return pd.DataFrame(
        rows,
        columns=["kind", "_a", "_c", "rec_apt", "rec_s", "subminute", "rec_rwy", "rec_stand"],
    )


def test_each_record_is_compared_with_one_flight_row():
    """An aircraft flies LSZH - LSGG three times under one call sign: three
    flight rows. The airport recorded two of the take-offs. Each record is
    compared with the flight row nearest to it in time; the third row, whose
    own record is missing, is not compared with the record of another flight."""
    rows = [
        _flight_row("t-L1", "LSZH", "LSGG", 1000.0, 3000.0),
        _flight_row("t-L2", "LSGG", "LSZH", 5000.0, 7000.0),
        _flight_row("t-L3", "LSZH", "LSGG", 10000.0, 12000.0),
        _flight_row("t-L4", "LSGG", "LSZH", 15000.0, 17000.0),
        _flight_row("t-L5", "LSZH", "LSGG", 20000.0, 22000.0),
    ]
    recs = _recs(
        [
            ("ATOT", "4b1234", "SWR12", "LSZH", 1030.0, True, "16", None),
            ("ATOT", "4b1234", "SWR12", "LSZH", 10020.0, True, "16", None),
        ]
    )
    con = _con(flx=pd.DataFrame(rows, columns=_FLX_COLUMNS), recs=recs)
    out = extract.apdf_flight_list(con)
    atot = out[out["column"] == "ATOT"].sort_values("diff_s")
    assert atot["diff_s"].tolist() == [-30.0, -20.0]
    assert atot["rec_key"].nunique() == 2
    assert set(atot["named_rwy"]) == {"16"}


def test_events_take_the_nearest_record_and_parking_events_one_per_record():
    flx = pd.DataFrame([_flight_row("f1", "EDDF", "LOWW", 1000.0, 5000.0)], columns=_FLX_COLUMNS)
    pop = _recs(
        [
            ("ATOT", "4b1234", "SWR12", "EDDF", 1000.0, False, "25C", None),
            ("ATOT", "4b1234", "SWR12", "EDDF", 1500.0, False, "25C", None),
            ("ATOT", "4b1234", "SWR12", "LOWW", 1030.0, False, "29", None),  # other airport
            ("AOBT", "4b1234", "SWR12", "EDDF", 500.0, False, None, "A1"),
        ]
    )
    e = pd.DataFrame(
        {
            "id": ["e1", "e2", "e3", "e4"],
            "flight_id": ["f1"] * 4,
            "type": ["ATOT", "exit-parking_position", "exit-parking_position", "xing-40nm"],
            "ts": [1030.0, 400.0, 480.0, 900.0],
            "apt": ["EDDF", "EDDF", "EDDF", "EDDF"],
            "runway": ["25C", None, None, None],
            "stand": [None, None, None, None],
            "method": ["acdm", None, None, None],
            "direction": [None, None, None, "outbound"],
            "first_seen_on": [None, None, None, None],
        }
    )
    con = _con(flx=flx, pop=pop, e=e)
    m, check = extract.apdf_events(con)
    by = m.set_index("item")
    assert by.loc["ATOT", "diff_s"] == pytest.approx(30.0)
    assert by.loc["ATOT (acdm)", "diff_s"] == pytest.approx(30.0)
    assert "ATOT (legacy)" not in by.index
    # Two parking-position exits, one off-block record: only the nearer event is compared.
    park = m[m["item"].str.startswith("exit-parking_position")]
    assert park["diff_s"].tolist() == [-20.0]
    assert check["events"]["exit-parking_position (vs off-block record, nearest per record)"] == 2
    assert check["records"]["ATOT"] == 3


# ---------------------------------------------------------------------------
# One whole day, from published-style files to the tables
# ---------------------------------------------------------------------------

DAY = dt.date(2026, 6, 14)


def _ts(hhmmss):
    return pd.Timestamp(f"2026-06-14 {hhmmss}")


def _paris(hhmmss):
    return _ts(hhmmss).tz_localize("UTC").tz_convert("Europe/Paris")


def _write_day(root: Path) -> None:
    """A store with one day of two flights, the month's reference files and OurAirports."""
    store = root / "store" / "v2.0.0"
    (store / "flight_list").mkdir(parents=True)
    (store / "flight_events").mkdir(parents=True)
    nat = pd.NaT
    fl = pd.DataFrame(
        {
            "flight_id": ["f1", "f2"],
            "icao24": ["ABC123", "def456"],
            "flt_id": ["TST1    ", "TST2"],
            "dof": [DAY, DAY],
            "adep": ["EDDF", "LOWW"],
            "ades": ["LOWW", "KJFK"],
            "typecode": ["A320", None],
            "first_seen": [_ts("07:40:00"), _ts("09:40:00")],
            "last_seen": [_ts("09:15:00"), _ts("18:00:00")],
            "atot": [_ts("08:00:30"), _ts("10:00:00")],
            "aldt": [_ts("09:10:00"), nat],
            "aobt": [_ts("07:50:00"), nat],
            "aibt": [nat, nat],
            "rwy_dep": ["25C", "29"],
            "rwy_arr": ["16", None],
            "stnd_dep": ["A1", None],
            "stnd_arr": [None, None],
            "movement_dep": [True, None],
            "movement_arr": [True, None],
            "version": ["v6.1.0", "v6.1.0"],
            "release": ["v2.0.0", "v2.0.0"],
        }
    )
    for r in aa.RING_RADII_NM:
        for side in ("dep", "arr"):
            fl[f"c{r}_{side}"] = pd.Series([nat, nat], dtype="datetime64[us]")
    fl["c40_dep"] = [_ts("08:10:00"), _ts("10:12:00")]
    fl.to_parquet(store / "flight_list" / "flight_list_20260614.parquet", index=False)

    rows = [
        ("f1", "ATOT", "08:00:30", '{"runway":"25C","apt_icao":"EDDF","method":"acdm"}', None),
        ("f1", "ALDT", "09:10:00", '{"runway":"16","apt_icao":"LOWW","method":"legacy"}', None),
        ("f1", "AOBT", "07:50:00", '{"stand":"A1","apt_icao":"EDDF"}', None),
        ("f1", "top-of-climb", "08:20:00", "", 100.0),
        ("f1", "last_seen", "09:15:00", "", 290.0),
        ("f2", "ATOT", "10:00:00", '{"runway":"29","apt_icao":"LOWW","method":"legacy"}', None),
        ("f2", "xing-40nm", "10:12:00", '{"direction":"outbound","apt_icao":"LOWW"}', 40.0),
    ]
    ev = pd.DataFrame(
        {
            "event_id": [f"e{i}" for i in range(len(rows))],
            "flight_id": [r[0] for r in rows],
            "type": [r[1] for r in rows],
            "event_time": [_ts(r[2]) for r in rows],
            "info": [r[3] for r in rows],
            "dof": [DAY] * len(rows),
        }
    )
    for col in extract.MEASUREMENT_COLUMNS:
        ev[col] = np.nan
    ev["distance_flown_nm"] = [r[4] for r in rows]
    ev.to_parquet(store / "flight_events" / "flight_events_20260614.parquet", index=False)

    ref = root / "reference"
    ref.mkdir()
    pnat = pd.NaT
    apdf = pd.DataFrame(
        {
            "ID": [1.0, 1.0, None],
            "SRC_PHASE": ["DEP", "ARR", "DEP"],
            "ADEP_ICAO": ["EDDF", "EDDF", "EDDF"],
            "ADES_ICAO": ["LOWW", "LOWW", "LIRF"],
            "MVT_TIME_UTC": [_paris("08:00:00"), _paris("09:10:20"), _paris("11:00:00")],
            "BLOCK_TIME_UTC": [_paris("07:49:00"), pnat, pnat],
            "AP_C_RWY": ["25C", "16", "07C"],
            "AP_C_STND": ["A1", None, None],
            "C40_CROSS_TIME": [_paris("08:10:01"), pnat, pnat],
            "C100_CROSS_TIME": [pnat, pnat, pnat],
        }
    )
    apdf.to_parquet(ref / "apdf_202606.parquet", index=False)
    nm = pd.DataFrame(
        {
            "ID": [1.0, 2.0],
            "AIRCRAFT_ADDRESS": ["ABC123", "DEF456"],
            "AIRCRAFT_ID": ["TST1", "TST2"],
            "AOBT_3": [_paris("07:49:00"), _paris("09:50:00")],
            "TAXI_TIME_3": np.array([11, 10], dtype="int32"),
            "ARVT_3": [_paris("09:10:00"), _paris("18:00:00")],
            "ADEP": ["EDDF", "LOWW"],
            "ADES": ["LOWW", "KJFK"],
            "AIRCRAFT_TYPE_ICAO_ID": ["A320", "B77W"],
            "RTE_LEN_3": np.array([300, 3600], dtype="int32"),
        }
    )
    nm.to_parquet(ref / "flights_202606.parquet", index=False)

    oa = root / "store" / "ourairports" / "2026-01-01"
    oa.mkdir(parents=True)
    pd.DataFrame(
        {
            "ident": ["EDDF", "LOWW", "KJFK"],
            "name": ["Frankfurt", "Vienna", "JFK"],
            "iso_country": ["DE", "AT", "US"],
            "icao_code": ["EDDF", "LOWW", "KJFK"],
        }
    ).to_csv(oa / "airports.csv", index=False)
    pd.DataFrame(
        {
            "airport_ident": ["EDDF", "LOWW"],
            "le_ident": ["07C", "16"],
            "he_ident": ["25C", "34"],
            "closed": [0, 0],
        }
    ).to_csv(oa / "runways.csv", index=False)


@pytest.fixture
def day_files(tmp_path, monkeypatch):
    _write_day(tmp_path)
    monkeypatch.setenv("OPDI_STORE_DIR", str(tmp_path / "store"))
    monkeypatch.setenv("OPDI_REFERENCE_DIR", str(tmp_path / "reference"))
    return tmp_path


def test_extract_day_writes_every_table(day_files):
    work = day_files / "work"
    out = extract.extract_day(DAY, folder=work, log=lambda *a: None)
    assert sorted(p.stem for p in out.glob("*.parquet")) == sorted(aa.EXTRACT_TABLES)
    meta = json.loads((out / "meta.json").read_text())
    assert meta["flights"] == 2 and meta["events"] == 7
    assert meta["inputs"]["apdf"]["file"] == "apdf_202606.parquet"
    assert len(meta["inputs"]["apdf"]["sha256"]) == 64
    assert meta["inputs"]["ourairports"] == "2026-01-01"

    ev = pd.read_parquet(out / "apdf_events.parquet").set_index("item")
    assert ev.loc["ATOT", "diff_s"] == pytest.approx(30.0)  # 08:00:30 against 08:00:00
    assert ev.loc["ALDT", "diff_s"] == pytest.approx(-20.0)  # times in Paris time read as instants
    assert ev.loc["AOBT", "diff_s"] == pytest.approx(60.0)
    assert ev.loc["AOBT", "rec_stand"] == "A1"

    rec = pd.read_parquet(out / "apdf_records.parquet").set_index(["kind", "rec_apt"])
    assert rec.loc[("ATOT", "EDDF"), "reference_movements"] == 1  # the record without address is left out
    assert rec.loc[("ATOT", "EDDF"), "movements_all"] == 2  # ... but counts among all movements
    assert rec.loc[("ATOT", "EDDF"), "reference_tracked"] == 1

    fl = pd.read_parquet(out / "apdf_flight_list.parquet").set_index("column")
    assert fl.loc["ATOT", "diff_s"] == pytest.approx(30.0)
    assert fl.loc["C40_DEP", "diff_s"] == pytest.approx(-1.0)

    nm = pd.read_parquet(out / "nm.parquet")
    assert nm["matched"].tolist() == [True, True]
    f1 = nm.iloc[0]
    assert f1["ev_atot_diff_s"] == pytest.approx(30.0)  # off-block 07:49 + 11 min taxi
    assert f1["ev_aldt_diff_s"] == pytest.approx(0.0)
    assert f1["distance_nm"] == pytest.approx(290.0)  # the value of the last event
    assert pd.isna(nm.iloc[1]["typecode"]) and nm.iloc[1]["nm_type"] == "B77W"

    pooled = pd.read_parquet(out / "own_pooled.parquet").set_index("item")
    assert pooled.loc["ATOT", "values"] == 2
    assert pooled.loc["ATOT", "flights_with_item"] == 2
    assert pooled.loc["ATOT", "flights_eligible"] == 2
    assert pooled.loc["ALDT", "flights_eligible"] == 2  # f2 arrives at KJFK (movement unknown: yes)
    assert pooled.loc["xing-40nm outbound", "flights_with_item"] == 1
    assert pooled.loc["flight list: TYPECODE", "flights_with_item"] == 1
    assert pooled.loc["measurement: Distance flown (NM)", "values"] == 3
    assert pooled.loc["ATOT (acdm)", "values"] == 1
    bases = pd.read_parquet(out / "own_bases.parquet").set_index(["airport", "side"])
    assert bases.loc[("LOWW", "any"), "flights"] == 2


def test_extract_day_skips_a_day_already_done_and_needs_the_references(day_files):
    work = day_files / "work"
    said = []
    extract.extract_day(DAY, folder=work, log=said.append)
    extract.extract_day(DAY, folder=work, log=said.append)
    assert any("already extracted" in s for s in said)
    (day_files / "reference" / "apdf_202606.parquet").unlink()
    with pytest.raises(FileNotFoundError, match="apdf_202606"):
        extract.extract_day(DAY, folder=work, log=said.append)
    out = extract.extract_day(DAY, folder=work, allow_no_reference=True, log=said.append)
    meta = json.loads((out / "meta.json").read_text())
    assert meta["references_missing"] == ["apdf"]
    assert len(pd.read_parquet(out / "apdf_events.parquet")) == 0


def test_tables_and_manifest_from_one_extracted_day(day_files):
    work, out = day_files / "work", day_files / "out"
    extract.extract_day(DAY, folder=work, log=lambda *a: None)
    assert cli.main(["tables", "--days", "2026-06-14", "--work", str(work), "--out", str(out)]) == 0
    items = pd.read_csv(out / "item_accuracy.csv")
    assert set(items["days"]) == {"all 1 days", "2026-06-14"}
    atot = items[(items["days"] == "2026-06-14") & (items["item"] == "ATOT")
                 & (items["reference"] == "airport records")].iloc[0]  # fmt: skip
    assert atot["reference_movements"] == 1 and atot["found"] == 1
    assert atot["within_60s_pct"] == pytest.approx(100.0)
    assert list(pd.read_csv(out / "day_spread.csv").columns) == [
        "item", "reference", "measure", "2026-06-14", "spread", "stable",
    ]  # fmt: skip
    regions = pd.read_csv(out / "region_accuracy.csv")
    assert list(regions.columns) == aa.REGION_COLUMNS
    named = regions[regions["item"] == "ATOT runway (info.runway)"]
    assert named["flights_eligible"].isna().all()
    m = json.loads((out / "_manifest.json").read_text())
    assert m["days"] == ["2026-06-14"]
    assert m["references"]["202606"]["flights"]["file"] == "flights_202606.parquet"
    assert m["ourairports"]["copy"] == "2026-01-01"
    assert m["files"]["item_accuracy.csv"]["rows"] == len(items)
    assert m["opdi_files"]["2026-06-14"]["flight_list"]["file"] == "flight_list_20260614.parquet"


def test_days_from_and_to():
    args = cli.main.__globals__["argparse"].Namespace(
        days=["2026-08-31"], date_from="2026-08-01", date_to="2026-08-03"
    )
    assert cli.days_of(args) == [dt.date(2026, 8, d) for d in (1, 2, 3)] + [dt.date(2026, 8, 31)]


def test_nm_time_applies():
    recs = {"EGLL"}
    assert not aa.nm_time_applies("ATOT", "EGLL", recs)       # airport records first
    assert aa.nm_time_applies("ALDT", "LGIR", recs)           # Europe without records: both times
    assert aa.nm_time_applies("ATOT", "KJFK", recs)           # outside Europe: take-off
    assert aa.nm_time_applies("ALDT", "KJFK", recs)           # and landing


def test_network_manager_times_are_judged_within_5_minutes():
    """The same differences give 50 % against airport records (within 60 s) and
    100 % against Network Manager (within 5 min): its times are estimates."""
    import pandas as pd
    diffs = [10, 30, 100, 200] * 10
    times = pd.concat([
        pd.DataFrame({"item": "ATOT", "reference": ref, "airport": "XXXX", "day": "d",
                      "rec_key": range(len(diffs)), "diff_s": diffs})
        for ref in ("airport records", "Network Manager")], ignore_index=True)
    refs = pd.DataFrame({"item": "ATOT", "reference": ["airport records", "Network Manager"], "airport": "XXXX",
                         "day": "d", "reference_movements": len(diffs), "reference_tracked": len(diffs)})
    empty_eq = pd.DataFrame(columns=["item", "reference", "airport", "day", "how", "named", "recorded"])
    empty_ratio = pd.DataFrame(columns=["item", "reference", "airport", "day", "ratio"])
    out = aa.score_all({"times": times, "equals": empty_eq, "ratios": empty_ratio, "refs": refs},
                       ["item", "reference"]).set_index("reference")
    assert out.loc["airport records", "accuracy_measure"] == "share within 60 s"
    assert out.loc["airport records", "accuracy_value_pct"] == 50
    assert out.loc["Network Manager", "accuracy_measure"] == aa.NM_TIME_MEASURE == "share within 5 min"
    assert out.loc["Network Manager", "accuracy_value_pct"] == 100
    assert out.loc["Network Manager", "accuracy_label"] == "good"
