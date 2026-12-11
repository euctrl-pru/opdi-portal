"""Tests for the generators in tools/: data dictionary, figures and validation summary."""
import csv
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))

import draw_validation_figures as figures  # noqa: E402
import gen_data_dictionary  # noqa: E402
import gen_validation_summary  # noqa: E402
from check_site import MEASURE_COLUMNS  # noqa: E402

STUB = Path(__file__).resolve().parent / "stub_opdi"


def test_dictionary_tables_from_schema(tmp_path):
    assert gen_data_dictionary.main(["--opdi", str(STUB), "--root", str(tmp_path)]) == 0
    md = (tmp_path / "content/data/_generated/flight_list_columns.md").read_text()
    assert "| Column | Type | Unit | Description |" in md
    assert "Departure airport \\| ICAO code." in md
    events = (tmp_path / "content/data/_generated/flight_events_columns.md").read_text()
    assert "`event_id`" in events and "`flight_version`" in events and "`adep`" not in events
    # Event columns that share a name with a flight list column are still
    # columns of the events file, with their own description.
    assert "`flight_id`" in events
    assert "Version of the event method." in events
    assert "Version of the flight row method." not in events
    rows = list(csv.DictReader((tmp_path / "assets/data/dictionary.csv").open()))
    assert {r["table"] for r in rows} == {"flight_list", "flight_events"}
    assert gen_data_dictionary.main(["--opdi", str(STUB), "--root", str(tmp_path), "--check"]) == 0
    (tmp_path / "assets/data/dictionary.csv").write_text("stale\n")
    assert gen_data_dictionary.main(["--opdi", str(STUB), "--root", str(tmp_path), "--check"]) == 1


def row(page, measure_id, value, headline="0"):
    base = {c: "" for c in MEASURE_COLUMNS}
    base.update(page=page, measure_id=measure_id, label=measure_id, value=value, headline=headline)
    return base


def test_upsert_replaces_rows_by_page_and_measure(tmp_path):
    path = tmp_path / "validation_measures.csv"
    figures.upsert_measures([row("holding", "f1", "0.70"), row("holding", "recall", "0.71")], path)
    figures.upsert_measures([row("holding", "f1", "0.74"), row("track-identity", "f1", "0.99")], path)
    rows = list(csv.DictReader(path.open()))
    assert [(r["page"], r["measure_id"], r["value"]) for r in rows] == [
        ("holding", "f1", "0.74"), ("holding", "recall", "0.71"), ("track-identity", "f1", "0.99")]
    assert list(rows[0].keys()) == list(MEASURE_COLUMNS)


def test_summary_lists_unvalidated_items(tmp_path):
    measures = tmp_path / "validation_measures.csv"
    r = row("holding", "f1", "0.74", headline="1")
    r.update(item="holding-start;holding-end", kind="event", unit="", n="346", reference="Hand-corrected labels")
    figures.upsert_measures([r], measures)
    out = tmp_path / "summary.md"
    assert gen_validation_summary.main(["--measures", str(measures), "--out", str(out)]) == 0
    text = out.read_text()
    assert "`holding-start`" in text and "0.74" in text
    assert "holding.qmd#validation-method" in text
    line = next(l for l in text.splitlines() if "`first_seen`" in l)
    assert "Not validated" in line


def test_every_event_type_has_a_methods_page():
    import check_site
    pages = gen_validation_summary.METHOD_PAGES["event"]
    assert [name for name in check_site.EVENT_TYPES if name not in pages] == []
    for page in set(pages.values()):
        assert (check_site.ROOT / "content" / "methods" / f"{page}.qmd").is_file(), page


def test_summary_links_unvalidated_items_to_their_page(tmp_path):
    measures = tmp_path / "validation_measures.csv"
    figures.upsert_measures([row("holding", "f1", "0.74", headline="1")], measures)
    out = tmp_path / "summary.md"
    assert gen_validation_summary.main(["--measures", str(measures), "--out", str(out)]) == 0
    line = next(l for l in out.read_text().splitlines() if "`line-up`" in l)
    assert "Not validated" in line and "runway-milestones.qmd#limitations" in line


def test_item_figure_labels_come_from_the_staged_table():
    import gen_item_figures as g
    row = {"availability_own_label": "partial", "availability_ref_label": "high", "accuracy_label": "good"}
    own = g.own("p", "m", "l", "ATOT")
    ref = g.found("p", "m", "l", "ATOT")
    acc = g.w60("p", "m", "l", "ATOT")
    med = g.median("p", "m", "l", "ATOT")
    assert [g.badge(f, row) for f in (own, ref, acc, med)] == ["partial", "high", "good", ""]


def test_item_figures_link_to_the_airport_tables():
    import gen_item_figures as g
    assert "accuracy/index.qmd#take-off" in g.airport_line("take-off-landing")
    assert "accuracy/index.qmd#all-items" in g.airport_line("tops")


def test_item_figures_are_up_to_date():
    import gen_item_figures as g
    assert g.main(["--check"]) == 0


def test_accuracy_tables_are_up_to_date():
    import gen_accuracy_tables as g
    assert g.main(["--check"]) == 0


def test_every_staged_item_has_a_name_and_a_page():
    import gen_accuracy_tables as g
    items = {r["item"] for r in g.read(g.ROOT, "item_accuracy.csv")}
    assert items <= set(g.ITEM_NAME)
    for page in set(g.ITEM_PAGE.values()):
        assert (g.ROOT / "content" / "algorithms" / g.algorithm_groups.part_file(page)).is_file(), page


def lookup(scope):
    import json
    import gen_accuracy_tables as g
    return json.loads((g.ROOT / f"assets/pages/accuracy_lookup_{scope}.json").read_text(encoding="utf-8"))


def airport_rows(icao):
    """The rows of one airport's card, from its own file."""
    import json
    import gen_accuracy_tables as g
    path = g.ROOT / g.AIRPORT_JSON.format(icao=icao)
    return json.loads(path.read_text(encoding="utf-8"))["rows"]


def test_lookup_has_every_airport_and_main_item():
    import gen_accuracy_tables as g
    data = lookup("airports")
    every = {r["airport"] for r in g.read_gz(g.ROOT, g.ALL_AIRPORTS)}
    assert {a["icao"] for a in data["airports"]} == every
    files = {p.stem for p in (g.ROOT / g.AIRPORT_JSON.format(icao="x")).parent.glob("*.json")}
    assert files == every
    for code in ("LFPG", "KATL", "LTFM", "EBBR"):
        a = next(x for x in data["airports"] if x["icao"] == code)
        rows = airport_rows(code)
        for m, x in zip(data["main"], a["main"]):
            assert (x is None) == (m["item"] not in rows), (code, m["item"])


def test_lookup_rows_match_staged_csv():
    assert airport_rows("LFPG")["ATOT"] == [94.9, "high", 43832, 0, 42056, 96.7, "high", 40649,
                                           "94.8 % within 60 s", 34, "good"]
    assert airport_rows("LTFM")["ATOT"][10] == "fair"


def test_lookup_flags_follow_the_tables():
    airports = {a["icao"]: a for a in lookup("airports")["airports"]}
    assert "ground" in airports["LTFM"]["flags"]
    assert "no_times" in airports["LTBJ"]["flags"]
    assert "take-off" in airports["LMML"]["limited"]


def test_lookup_empty_cells_are_null():
    import json
    import gen_accuracy_tables as g
    for path in sorted((g.ROOT / g.AIRPORT_JSON.format(icao="x")).parent.glob("*.json"))[::25]:
        for row in json.loads(path.read_text(encoding="utf-8"))["rows"].values():
            for pos in (0, 2, 4, 5, 7, 9):
                assert row[pos] is None or isinstance(row[pos], (int, float)), (path.name, row)


def test_lookup_overall_has_every_item():
    import gen_accuracy_tables as g
    overall = lookup("overall")["overall"]
    pooled = {r["item"] for r in g.read(g.ROOT, "item_accuracy.csv") if r["days"] == g.POOLED}
    assert set(overall) == pooled
    assert len(overall["ATOT"]) == 2 and overall["ATOT"][0][0] == 0


def test_lookup_files_stay_small():
    import gen_accuracy_tables as g
    for scope in ("overall",):
        size = (g.ROOT / f"assets/pages/accuracy_lookup_{scope}.json").stat().st_size
        # 61 days give more regions and airports with enough movements than 3 did.
        # + the cards of each region's busiest 10 to 500 airports; the server sends it compressed.
        assert size < 3_500_000, (scope, size)


def test_lookup_include_keeps_anchors():
    import gen_accuracy_tables as g
    text = g.lookup_include("airports")
    for anchor, *_ in g.MAIN:
        assert f"[]{{#{anchor}}}" in text
    assert 'src="../../assets/js/accuracy-lookup.js"' in text
    assert "[]{#take-off}" not in g.lookup_include("overall")


def test_item_group_follows_the_sidebar():
    import gen_accuracy_tables as g
    assert g.item_group("take-off-landing") == "Runway and stands"
    assert g.item_group("airports") == "Flight list"
    assert g.item_group("processing-steps") == "Other"


def test_stale_generated_tables_are_reported(tmp_path):
    import shutil
    import gen_accuracy_tables as g
    for rel in ("assets/accuracy", "assets/pages", "content/accuracy/_generated", "content/algorithms/_generated"):
        shutil.copytree(g.ROOT / rel, tmp_path / rel)
    shutil.copy(g.ROOT / g.VARIABLES, tmp_path / g.VARIABLES)
    assert g.main(["--check", "--root", str(tmp_path)]) == 0
    (tmp_path / "content/accuracy/_generated/old.md").write_text(g.HEADER + "x", encoding="utf-8")
    assert g.main(["--check", "--root", str(tmp_path)]) == 1


def test_limitation_anchor_covers_every_item_page():
    import re
    import gen_accuracy_tables as g
    assert set(g.ITEM_PAGE.values()) <= set(g.LIMITATION_ANCHOR)
    ids = set(re.findall(r"\{#(lim-[a-z-]+)", (g.ROOT / "content/accuracy/limitations.qmd").read_text(encoding="utf-8")))
    assert set(g.LIMITATION_ANCHOR.values()) <= ids, set(g.LIMITATION_ANCHOR.values()) - ids


def test_airports_payload_has_every_airport():
    data = lookup("airports")
    assert data["scope"] == "airports"
    codes = [a["icao"] for a in data["airports"]]
    assert len(codes) == len(set(codes))
    # In traffic order: the ranks worldwide are 1, 2, 3, ...
    assert [a["ranks"]["all"] for a in data["airports"]] == list(range(1, len(codes) + 1))
    airports = {a["icao"]: a for a in data["airports"]}
    assert airports["LTFM"]["ranks"]["europe"] == 1
    assert airports["LTFM"]["continent"] == "Europe" and airports["LTFM"]["country"] == "TR"
    assert "ground" in airports["LTFM"]["flags"]
    assert airports["KATL"]["ranks"]["europe"] is None
    assert airports["KATL"]["where"] == "outside Europe"
    assert airports["KATL"]["movements"] == {"all": 150389, "nm": 4559, "opdi": 150389}
    assert airports["EBBR"]["where"] == "airport records"
    # LTFM's take-off times are compared with the airport records.
    assert airport_rows("LTFM")["ATOT"][3] == 0


def test_airports_payload_regions_count_their_airports():
    from collections import Counter
    data = lookup("airports")
    continents = Counter(a["continent"] for a in data["airports"])
    countries = Counter(a["country"] for a in data["airports"] if a["country"])
    for r in data["regions"]:
        kind, key = r["key"].split(":", 1)
        assert r["airports"] == (continents if kind == "continent" else countries)[key], r
    assert data["regions"][0]["name"] == "Europe"
    # Within a region the ranks run from 1: the busiest-N filter keeps N airports or all of them.
    for kind, field in (("continent", "continent"), ("country", "country")):
        counts = continents if kind == "continent" else countries
        for key, n in counts.items():
            ranks = sorted(a["ranks"][kind] for a in data["airports"] if a[field] == key)
            assert ranks == list(range(1, n + 1)), (kind, key)


def test_items_carry_limits():
    for scope in ("airports", "overall"):
        items = lookup(scope)["items"]
        assert items["ATOT"]["limits"] == "limitations.qmd#lim-take-off-landing", scope
        assert all(it["limits"].startswith("limitations.qmd#lim-") for it in items.values()), scope


AIRPORTS_JSON_BOUND = 1_491_316  # 1.2 x the 1,242,763 bytes of the first build


def test_airports_lookup_stays_small():
    import gen_accuracy_tables as g
    size = (g.ROOT / "assets/pages/accuracy_lookup_airports.json").stat().st_size
    assert size < AIRPORTS_JSON_BOUND, size


def test_airports_include_keeps_anchors():
    import gen_accuracy_tables as g
    text = g.lookup_include("airports")
    for anchor, *_ in g.MAIN:
        assert f"[]{{#{anchor}}}" in text
    assert 'src="../../assets/js/accuracy-lookup.js"' in text
    assert 'data-scope="airports"' in text
    assert "accuracy_lookup_airports.json" in text


def test_old_scopes_are_not_generated():
    import gen_accuracy_tables as g
    wanted = {p.name for p in g.build(g.ROOT)}
    names = {p.name for p in g.build(g.ROOT) if p.parent.name != "airports"}  # airports/: one file per airport
    assert not {n for n in names if n.endswith("lookup.md") or n.endswith(".json")} - {"airports_lookup.md", "overall_lookup.md", "accuracy_lookup_airports.json", "accuracy_lookup_overall.json"}
    assert "accuracy_lookup_airports.json" in wanted


def test_label_rules_are_those_of_the_tool():
    import gen_accuracy_tables as g
    from accuracy import scoring
    assert (g.HIGH_PCT, g.PARTIAL_PCT, g.GOOD_PCT, g.FAIR_PCT) == (
        scoring.HIGH_PCT, scoring.PARTIAL_PCT, scoring.GOOD_PCT, scoring.FAIR_PCT)
    assert (g.MIN_REFERENCE, g.MIN_COMPARED) == (scoring.MIN_REFERENCE, scoring.MIN_COMPARED)


def test_pooling_all_european_airports_gives_the_region_totals():
    """The busiest-N cards are pooled from the airports' counts; pooled over every
    European airport, the airport-records rows equal the tool's own totals."""
    import gen_accuracy_tables as g
    rows = g.read_gz(g.ROOT, g.ALL_AIRPORTS)
    pooled = g.pooled_airport_rows([r for r in rows if r["continent"] == "Europe"])
    region = next(x for x in lookup("overall")["regions"] if x["key"] == "continent:Europe")["rows"]
    for item in ("ATOT", "ALDT", "AOBT", "AIBT", "flight list: STND_DEP"):
        a, b = pooled[item][0], region[item][0]
        assert a[0] == b[0] == 0, item  # airport records
        assert a[6:11] == b[6:11], (item, a, b)
        assert a[13] == b[13], item


def test_top_cards_exist_only_below_the_number_of_airports():
    data = lookup("overall")
    top = data["top"]
    assert set(top["global"]) == {"10", "20", "50", "100", "200", "500"}
    assert set(top["country:PT"]) == {"10", "20"}  # 29 airports
    assert "ATOT" in top["continent:Europe"]["10"]


def test_code_refs_find_definitions():
    import gen_code_refs as g
    src = "X = 1\nLIMIT: int = 5\n\nclass Foo:\n    a = 1\n\n    def bar(self):\n        pass\n\n" \
          "    @staticmethod\n    def baz():\n        pass\n\ndef bar():\n    pass\n"
    assert g.module_of("src/opdi/pipeline/flights.py") == "opdi.pipeline.flights"
    assert [g.find_line(src, s) for s in ("X", "LIMIT", "Foo", "Foo.bar", "Foo.baz", "bar")] == [1, 2, 4, 7, 11, 14]
    assert g.find_line(src, "nope") is None and g.find_line(src, "Foo.nope") is None


def test_code_refs_cover_every_algorithm_page():
    import yaml
    import gen_code_refs as g
    import check_site
    spec = yaml.safe_load((g.ROOT / g.SOURCE).read_text(encoding="utf-8"))
    pages = {check_site.algorithm_slug(p) for p in check_site.algorithm_pages(g.ROOT)}
    assert set(spec["pages"]) == pages == set(g.algorithm_groups.ALGORITHMS)
    assert len(spec["commit"]) == 40
    for page in pages:
        text = (g.ROOT / "content/algorithms" / g.algorithm_groups.part_file(page)).read_text(encoding="utf-8")
        assert f"{{{{< include _generated/code_{page}.md >}}}}" in text, page
        assert (g.ROOT / g.OUT_DIR / f"code_{page}.md").is_file(), page
