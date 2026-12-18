import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import { createRequire } from "node:module";

const L = createRequire(import.meta.url)("../../assets/js/accuracy-lookup.js");
const read = (path) => JSON.parse(fs.readFileSync(path, "utf8"));
// The every-airport payload: the rows of the cards are in one file per airport,
// which the page loads when an airport is opened; the tests load them all.
const load = (s) => {
  const payload = read(`assets/pages/accuracy_lookup_${s}.json`);
  if (payload.airport_files) {
    payload.rows = {};
    for (const a of payload.airports) {
      payload.rows[a.icao] = read("assets/pages/" + payload.airport_files.replace("{icao}", a.icao)).rows;
    }
  }
  return payload;
};
const p = load("airports");
const overall = load("overall");
const clean = (html) => {
  for (const bad of ["NaN", "undefined", "null"]) assert.ok(!html.includes(bad), `contains ${bad}`);
};

test("fold removes case and accents", () => {
  assert.equal(L.fold("İstanbul"), "istanbul");
  assert.equal(L.fold("Málaga"), "malaga");
});

test("search finds an exact ICAO first", () => {
  const r = L.search(p, "egll")[0];
  assert.equal(r.kind, "airport");
  assert.equal(r.key, "EGLL");
});

test("search ignores accents", () => {
  const ist = L.search(p, "istanbul").map((r) => r.key);
  assert.ok(ist.includes("LTFM") && ist.includes("LTFJ"), ist.join());
  assert.ok(L.search(p, "malaga").map((r) => r.key).includes("LEMG"));
});

test("search finds items by MAIN title", () => {
  const r = L.search(p, "take-off")[0];
  assert.equal(r.kind, "item");
  assert.equal(r.key, "ATOT");
});

test("search limits and empties", () => {
  assert.equal(L.search(p, "").length, 0);
  assert.equal(L.search(p, "zzzz").length, 0);
  assert.ok(L.search(p, "a").length <= 8);
});

test("overall search covers items only", () => {
  const r = L.search(overall, "a");
  assert.ok(r.length > 0 && r.every((x) => x.kind === "item"));
});

test("formatters", () => {
  assert.equal(L.fmtPct(null), "—");
  assert.equal(L.fmtPct(95.6), "95.6 %");
  assert.equal(L.fmtCount(2154), "2,154");
  assert.equal(L.fmtCount(null), "—");
  assert.equal(L.fmtSecs(34), "34 s");
  assert.equal(L.fmtSecs(null), "—");
});

test("labelClass", () => {
  assert.equal(L.labelClass("too few compared"), "acc-none");
  assert.equal(L.labelClass("high"), "acc-good");
  assert.equal(L.labelClass("partial"), "acc-fair");
  assert.equal(L.labelClass("limited"), "acc-poor");
  assert.equal(L.labelClass(""), "acc-none");
});

test("renderAirport LFPG", () => {
  const h = L.renderAirport(p, "LFPG");
  assert.ok(h.includes("Charles de Gaulle"));
  assert.ok(h.includes("94.8 % within 60 s"));
  assert.ok(h.includes("high"));
  clean(h);
});

test("renderAirport LGIR with empty values", () => {
  clean(L.renderAirport(p, "LGIR"));
});

test("renderAirport KATL, an airport outside Europe", () => {
  const h = L.renderAirport(p, "KATL");
  assert.ok(h.includes("availability only"));
  clean(h);
});

test("renderAirport escapes payload strings", () => {
  const q = structuredClone(p);
  q.airports[0].name = "<img src=x>";
  assert.ok(!L.renderAirport(q, q.airports[0].icao).includes("<img"));
});

test("renderItem off-block", () => {
  const h = L.renderItem(p, "off-block");
  assert.ok(h.includes("limited"));
  assert.ok(h.includes("LFPG"));
  clean(h);
  assert.equal(L.renderItem(p, "AOBT"), h);
});

test("global card: the take-off tile", () => {
  const h = L.renderGlobal(overall, "global");
  assert.ok(h.includes("93.1 % within 60 s"));
  clean(h);
});

test("renderError links to the downloads", () => {
  const h = L.renderError("x.json");
  assert.ok(h.includes("airport_accuracy_europe.csv") || h.includes('href="#all-items"'));
});

// ------------------------------------------------- merged airports payload
const ap = load("airports");

test("renderAirport LTFM shows its ranks and limitation links", () => {
  const h = L.renderAirport(ap, "LTFM");
  assert.ok(h.includes("rank 7 worldwide · rank 1 in Europe · rank 1 in Turkey"), h.slice(0, 600));
  assert.ok(h.includes('href="limitations.html#lim-take-off-landing"'));
  assert.ok(h.includes('href="#ground-reception"'));
  clean(h);
});

test("renderAirport KATL: availability only, with limitation links", () => {
  const h = L.renderAirport(ap, "KATL");
  assert.ok(h.includes("availability only"));
  assert.ok(h.includes("limitations.html#lim-"));
  assert.ok(h.includes("rank 3 worldwide") && !h.includes("in Europe ·"));
  clean(h);
});

test("renderItem follows the region filter", () => {
  const na = L.renderItem(ap, "take-off", { list: "continent:North America" });
  assert.ok(!na.includes("#airport-LGIR") && na.includes("#airport-KATL"));
  const eu = L.renderItem(ap, "take-off", { list: "continent:Europe" });
  assert.ok(!eu.includes("#airport-KATL") && eu.includes("#airport-LGIR"));
  const gr = L.renderItem(ap, "take-off", { list: "country:GR" });
  assert.ok(gr.includes("#airport-LGIR") && !gr.includes("#airport-LFPG"));
  const all = L.renderItem(ap, "take-off");
  assert.ok(all.includes("#airport-KATL") && all.includes("#airport-LGIR"));
  clean(all);
});

test("the Top 100 filter keeps the busiest airports of the region", () => {
  const eu = L.renderItem(ap, "take-off", { list: "continent:Europe", top: 100 });
  assert.equal((eu.match(/href="#airport-/g) || []).length, 100);
  assert.ok(eu.includes("#airport-LGIR") && !eu.includes("#airport-LIRP"));  // ranks 51 and 101 in Europe
  const all = L.renderItem(ap, "take-off", { top: 100 });
  assert.equal((all.match(/href="#airport-/g) || []).length, 100);
  assert.ok(!all.includes("#airport-LGIR"));  // rank 184 worldwide
  assert.ok(L.inList({ ranks: { all: 3 }, continent: "Europe" }, "all", 100));
  assert.ok(!L.inList({ ranks: { all: 300, continent: 99 }, continent: "Europe" }, "all", 100));
  assert.ok(L.inList({ ranks: { all: 300, continent: 99 }, continent: "Europe" }, "continent:Europe", 100));
});

test("a label shows its first 100 airports, busiest first, and the rest behind … more", () => {
  const h = L.renderItem(ap, "take-off");
  const good = h.slice(h.indexOf("acc-label-group"), h.indexOf("</details>", h.indexOf("acc-more")));
  const before = good.slice(0, good.indexOf("acc-more"));
  assert.equal((before.match(/href="#airport-/g) || []).length, 100);
  assert.ok(/… [\d,]+ more/.test(good));
  // EHAM before EGLL before LFPG: in traffic order.
  assert.ok(before.indexOf("EHAM") < before.indexOf("EGLL") && before.indexOf("EGLL") < before.indexOf("LFPG"));
});

test("search follows the region filter", () => {
  assert.equal(L.search(ap, "katl", 8, { list: "continent:Europe" }).filter((r) => r.kind === "airport").length, 0);
  assert.equal(L.search(ap, "katl")[0].key, "KATL");
  assert.equal(L.search(ap, "lgir", 8, { list: "all", top: 100 }).filter((r) => r.kind === "airport").length, 0);
  assert.equal(L.search(ap, "lgir", 8, { list: "country:GR", top: 100 })[0].key, "LGIR");
});

test("routeHash never throws and is case-insensitive", () => {
  assert.equal(L.routeHash(ap, "#%E0%A4"), null);
  assert.deepEqual(L.routeHash(ap, "#airport-egll"), { view: "airport", key: "EGLL" });
  assert.deepEqual(L.routeHash(ap, "#take-off"), { view: "item", key: "ATOT" });
  assert.deepEqual(L.routeHash(ap, "#item-AOBT"), { view: "item", key: "AOBT" });
  assert.equal(L.routeHash(ap, "#airport-zzzz"), null);
  assert.equal(L.routeHash(ap, "#nothing"), null);
  assert.equal(L.routeHash(ap, ""), null);
  assert.equal(L.routeHash(overall, "#airport-EGLL"), null);
});

test("nextIndex wraps and starts from either end", () => {
  assert.equal(L.nextIndex(-1, -1, 5), 4);
  assert.equal(L.nextIndex(-1, 1, 5), 0);
  assert.equal(L.nextIndex(4, 1, 5), 0);
  assert.equal(L.nextIndex(0, -1, 5), 4);
  assert.equal(L.nextIndex(2, 1, 5), 3);
  assert.equal(L.nextIndex(-1, 1, 0), -1);
});

test("inputLabel follows the view", () => {
  assert.equal(L.inputLabel(ap, "item", "ATOT"), "Take-off time (ATOT)");
  assert.equal(L.inputLabel(ap, "airport", "LTFM"), "İstanbul Airport");
  assert.equal(L.inputLabel(ap, "item", "flight list: TYPECODE"), "typecode (flight list)");
});

test("a null compared count is not written", () => {
  const q = structuredClone(ap);
  for (const row of Object.values(q.rows.LFPG)) { row[7] = null; row[10] = "too few compared"; row[3] = 0; }
  const h = L.renderAirport(q, "LFPG");
  assert.ok(!h.includes("— compared"));
  clean(h);
});

test("items link to their limitations", () => {
  const h = L.renderAirport(p, "LFPG");
  assert.ok(h.includes('href="limitations.html#lim-block-times"'));
  assert.ok(L.renderGlobal(overall, "global").includes('href="limitations.html#lim-take-off-landing"'));
});

test("under All, airports without a reference are grouped by availability apart", () => {
  const h = L.renderItem(ap, "off-block", { list: "all" });  // no reference outside Europe
  const cut = h.indexOf("Not compared");
  assert.ok(cut > 0, "no Not compared section");
  const compared = h.slice(0, cut);
  const notCompared = h.slice(cut);
  assert.ok(!compared.includes("#airport-KATL") && notCompared.includes("#airport-KATL"));
  assert.ok(compared.includes("#airport-LFPG"));
  assert.ok(!compared.includes(">no reference<"));
  assert.ok(/acc-badge acc-good"[^>]*>high</.test(notCompared));
  clean(h);
  // A European airport whose Network Manager rows hold nothing to compare is not compared either.
  const fr = L.renderItem(ap, "take-off", { list: "country:FR" });
  const frCut = fr.indexOf("Not compared");
  assert.ok(fr.slice(0, frCut).includes("#airport-LFPG") && !fr.slice(0, frCut).includes(">no reference<"));
});

test("KATL card: airports compared with Network Manager, other items availability only", () => {
  const h = L.renderAirport(ap, "KATL");
  assert.ok(h.includes("take-off times and departure and destination airports compared with Network Manager"), h.slice(0, 800));
  assert.ok(!h.includes("No reference: availability only"));
  assert.ok(h.includes("to or from Europe in the Network Manager records"));
  clean(h);
});

test("adep under All and North America: KATL is in an accuracy group", () => {
  for (const list of ["all", "continent:North America"]) {
    const h = L.renderItem(ap, "adep", { list });
    const cut = h.indexOf("Not compared");
    const compared = cut > 0 ? h.slice(0, cut) : h;
    assert.ok(compared.includes("#airport-KATL"), list);
    assert.ok(cut < 0 || !h.slice(cut).includes("#airport-KATL"), list);
    clean(h);
  }
});

test("outside Europe: take-off and landing compared with Network Manager, within 5 min", () => {
  for (const item of ["take-off", "landing"]) {
    const h = L.renderItem(ap, item, { list: "all" });
    const cut = h.indexOf("Not compared");
    assert.ok(h.slice(0, cut).includes("#airport-KATL"), `KATL ${item} is compared`);
  }
  const card = L.renderAirport(ap, "KATL");
  assert.ok(card.includes("within 5 min of Network Manager"));
  assert.ok(!card.includes("within 60 s of Network Manager"));
});

test("ground warning is linked only for an airport on the European list", () => {
  const kclt = ap.airports.find((a) => a.icao === "KCLT");
  assert.ok(kclt.flags.includes("ground") && kclt.ranks.europe == null);
  const h = L.renderAirport(ap, "KCLT");
  assert.ok(h.includes("Ground events are nearly absent here"));
  assert.ok(!h.includes('href="#ground-reception"'));
  assert.ok(L.renderAirport(ap, "LTFM").includes('href="#ground-reception"'));
});

test("renderError points to the right section for each scope", () => {
  assert.ok(L.renderError("x.json", "airports").includes('href="#all-items">Every other item</a>'));
  assert.ok(L.renderError("x.json", "overall").includes('href="#all-items">Downloads</a>'));
});

test("labels carry their rule as a tooltip", () => {
  const h = L.renderGlobal(overall, "global");
  assert.ok(/acc-badge acc-good" title="Accuracy: at least 80 %[^"]*" tabindex="0">good</.test(h), h.slice(0, 600));
});

test("a tile with APDF airport data is shown against APDF, not Network Manager", () => {
  const h = L.renderGlobal(overall, "global");
  const takeOff = h.slice(h.indexOf("Take-off time"), h.indexOf("Landing time"));
  assert.ok(takeOff.includes("within 60 s of APDF"), takeOff);
  assert.ok(!takeOff.includes("Network Manager"));
  assert.ok(!h.includes("airport records"));
});

test("an item without APDF data is still shown against Network Manager", () => {
  const h = L.renderGlobal(overall, "global");
  const airports = h.slice(h.indexOf("Departure airport"));
  assert.ok(airports.includes("equal to Network Manager"), airports.slice(0, 600));
});

test("the global card uses the airport card's tiles, with APDF where it exists", () => {
  const h = L.renderGlobal(overall, "global");
  assert.ok(h.includes(">Global<") && h.includes("All airports worldwide"));
  assert.ok(h.includes('class="acc-tile"'));
  for (const g of ["Runway times", "Block times", "Runways", "Stands", "Airports"]) assert.ok(h.includes(g), g);
  assert.ok(h.includes("within 60 s of APDF"));
  assert.ok(h.includes("93.1 % within 60 s"), "take-off tile shows the APDF figure");
  assert.ok(h.includes("Every other item ("));
  assert.ok(h.includes("equal to Network Manager"), "airports compared with NM");
  clean(h);
});

test("without regions in the payload only Global is offered, and shown", () => {
  const bare = { ...overall, regions: [] };
  assert.deepEqual(L.regionList(bare).map((g) => g.key), ["global"]);
  assert.ok(L.renderGlobal(bare).includes(">Global<"));
});

test("regions: Europe first and by default, then Global, continents, countries", () => {
  const atot = overall.overall["ATOT"];
  const noRef = [[2, 100, 1000, 40.0, "low", "", null, null, "", null, "", null, null, "no reference"]];
  const withRegions = {
    ...overall,
    regions: [
      { key: "continent:Asia", type: "continent", name: "Asia", rows: { ATOT: noRef } },
      { key: "continent:Europe", type: "continent", name: "Europe", rows: { ATOT: atot } },
      { key: "country:DE", type: "country", name: "Germany", rows: { ATOT: atot } },
    ],
  };
  assert.deepEqual(L.regionList(withRegions).map((g) => g.key),
    ["continent:Europe", "global", "continent:Asia", "country:DE"]);
  const eu = L.renderGlobal(withRegions);
  assert.ok(eu.includes(">Europe<") && eu.includes("All airports of the continent"));
  assert.ok(eu.includes("Compared with EUROCONTROL APDF airport data"));
  const asia = L.renderGlobal(withRegions, "continent:Asia");
  assert.ok(asia.includes(">Asia<") && asia.includes("availability only"));
  assert.ok(asia.includes("40.0 %"));
  assert.ok(L.renderGlobal(withRegions, "country:DE").includes("All airports of the country"));
  assert.ok(L.renderGlobal(withRegions, "no such region").includes(">Europe<"), "falls back to the default");
});

// ------------------------------------------- one page: region cards and every airport
test("the region card of the merged page: Europe, Global, and a region without totals", () => {
  assert.ok(L.renderRegion(overall, "continent:Europe").includes(">Europe<"));
  assert.ok(L.renderRegion(overall, "all").includes(">Global<"));
  assert.ok(L.renderRegion(overall, "country:FO").includes("No totals for this region"));
  assert.ok(L.renderRegion(null, "all").includes("Loading"));
  clean(L.renderRegion(overall, "country:DE"));
});

test("the filters: Europe first and chosen, then Global, continents, countries; the busiest N airports", () => {
  const h = L.filterControls("x", ap, "continent:Europe");
  const values = [...h.matchAll(/<option value="([^"]+)"/g)].map((m) => m[1]);
  assert.deepEqual(values.slice(0, 2), ["continent:Europe", "all"]);
  assert.ok(values.indexOf("continent:Asia") < values.indexOf("country:DE"));
  assert.ok(/<option value="continent:Europe" selected>/.test(h));
  assert.ok(h.includes('<option value="0">all</option>') && h.includes('value="100">the busiest 100<'));
  clean(h);
});

test("the region view lists its airports, busiest first, and Show cuts the list", () => {
  const all = L.renderRegionAirports(ap, "country:PT", 0, "Portugal");
  const ten = L.renderRegionAirports(ap, "country:PT", 10, "Portugal");
  const n = (h) => (h.match(/href="#airport-/g) || []).length;
  assert.ok(n(all) > 10 && n(ten) === 10, `${n(all)} ${n(ten)}`);
  assert.ok(ten.includes("The busiest 10 airports of Portugal"));
  assert.ok(all.includes("airports of Portugal, busiest first"));
  assert.ok(all.indexOf("#airport-LPPT") < all.indexOf("#airport-LPFR"));  // Lisbon before Faro
  assert.ok(L.renderRegionAirports(ap, "all", 0, "Global").includes("… "));  // more than 100: the rest behind … more
  clean(all);
});

test("Show the busiest N changes the region's card too", () => {
  const all = L.renderRegion(overall, "country:PT", 0);
  const ten = L.renderRegion(overall, "country:PT", 10);
  assert.notEqual(all, ten);
  assert.ok(ten.includes("Portugal: the busiest 10 airports") && ten.includes("no median"));
  assert.ok(!all.includes("the busiest"));
  // Portugal has fewer than 50 airports: the busiest 50 are all of them.
  assert.equal(L.renderRegion(overall, "country:PT", 50), all);
  assert.ok(L.renderRegion(overall, "all", 100).includes("Global: the busiest 100 airports"));
  clean(ten);
});

test("every figure of a tile explains what it counts", () => {
  const h = L.renderRegion(overall, "continent:Europe", 0);
  const a = h.indexOf('<div class="acc-tile">');
  const t = h.slice(a, h.indexOf('<div class="acc-tile">', a + 5));  // the take-off tile
  const tips = [...t.matchAll(/role="tooltip">([^<]*)/g)].map((m) => m[1]);
  assert.equal(tips.length, 5, tips.join("\n"));
  assert.ok(!t.includes("found for") && !t.includes("recorded departures"));  // the share against the reference is left out
  assert.ok(t.includes("departures") && !t.includes("of 2,104,811 flights"));
  assert.ok(tips.some((x) => x.includes("compared times within 60 s of APDF")));
  assert.ok(tips.every((x) => x.length <= 120), tips.join("\n"));  // short and to the point
  const card = L.renderAirport(ap, "LFPG");
  assert.ok(card.includes("at this airport") && card.includes("an in-block time (AIBT)"));
  clean(h);
});

test("a time limited against Network Manager outside Europe points at the estimate, not at OPDI", () => {
  const h = L.renderAirport(ap, "KORD");
  assert.ok(h.includes("Disagrees with Network Manager here: Landing"), h.slice(0, 900));
  assert.ok(h.includes("does not seem to predict these times accurately"));
  assert.ok(!/Unreliable here: [^<]*Landing/.test(h));
  // Against APDF the warning stays.
  const lmml = L.renderAirport(ap, "LMML");
  assert.ok(lmml.includes("Unreliable here:"));
});

test("every accuracy figure says what it is compared with: APDF or NM", () => {
  const ebbr = L.renderAirport(ap, "EBBR");
  const takeOff = ebbr.slice(ebbr.indexOf("Take-off time"), ebbr.indexOf("Landing time"));
  assert.ok(takeOff.includes(">APDF</span>") && !takeOff.includes(">NM</span>"));
  const dep = ebbr.slice(ebbr.indexOf("Departure airport"));
  assert.ok(dep.includes(">NM</span>"));
  const kord = L.renderAirport(ap, "KORD");
  assert.ok(kord.includes(">NM</span>") && !kord.includes(">APDF</span>"));
  // No tag where nothing is compared (off-block outside Europe).
  const off = kord.slice(kord.indexOf("Off-block time"), kord.indexOf("In-block time"));
  assert.ok(!off.includes("acc-ref"));
});
