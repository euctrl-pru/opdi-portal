import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import { createRequire } from "node:module";

// The data the coverage page embeds, rebuilt from the rendered page (the page
// writes it from assets/coverage/ when it renders).
const C = createRequire(import.meta.url)("../../assets/js/coverage-lookup.js");
const html = fs.readFileSync("_site/content/accuracy/coverage.html", "utf8");
const data = JSON.parse(html.match(/<script type="application\/json" id="cov-data">([\s\S]*?)<\/script>/)[1]);
const clean = (h) => { for (const bad of ["NaN", "undefined", "null"]) assert.ok(!h.includes(bad), `contains ${bad}`); };

test("every airport of the snapshot is in the page data, the APDF ones marked", () => {
  assert.equal(data.airports.length, 352);
  assert.equal(data.airports.filter((a) => a.kind === "apdf").length, 89);
});

test("search: ICAO first, accents and case ignored", () => {
  assert.equal(C.search(data, "eggw")[0].icao, "EGGW");
  assert.ok(C.search(data, "nevsehir").some((a) => a.icao === "LTAZ"));
});

test("an APDF card: measured, four key figures, the departure/arrival difference", () => {
  const h = C.renderCard(data, C.find(data, "EGGW"));
  assert.ok(h.includes(">APDF</span>"));
  assert.equal((h.match(/class="cov-fig"/g) || []).length, 4);
  assert.ok(h.includes("of the taxi-in heard") && h.includes("Departures are heard far less than arrivals"));
  assert.ok(h.includes("index.html#airport-EGGW"));
  // Every figure explains itself; nothing more than the essentials.
  assert.equal((h.match(/role="tooltip"/g) || []).length, 5);
  assert.ok(!h.includes("Tracking") && !h.includes("Longest silence"));
  clean(h);
});

test("a Network Manager card: estimated, taxi-in not measurable", () => {
  const h = C.renderCard(data, C.find(data, "LTAZ"));
  assert.ok(h.includes(">NM</span>") && h.includes("(estimated)"));
  assert.ok(h.includes("taxi-in: not measurable"));
  assert.ok(h.includes("Nevşehir"));
  clean(h);
});

test("durations and shares read as people write them", () => {
  assert.equal(C.fmtDur(-715), "12 min");
  assert.equal(C.fmtDur(50), "50 s");
  assert.equal(C.fmtShare(1.2), "100 %");
});
