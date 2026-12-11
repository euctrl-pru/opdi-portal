import { test } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import * as R from "../../assets/js/release-live.js";

const days = [
  { day: "2026-01-05", flights: 149632, events: 4372239 },
  { day: "2026-08-01", flights: 190000, events: 6000000 },
  { day: "2026-08-02", flights: 210000, events: 7000000 },
  { day: "2026-12-05", flights: 146526, events: 5705785 },
];

test("labels as R/release_stats.R writes them", () => {
  assert.equal(R.countLabel(28656171), "28.7M");
  assert.equal(R.countLabel(1052399820), "1.05B");
  assert.equal(R.countLabel(812000000), "812M");
  assert.equal(R.periodLabel(new Date("2026-01-05T00:00:00Z")), "01/2026–now");
});

test("the public catalogue adds and replaces days, and keeps the older ones", () => {
  const m = R.merge(days, [{ day: "2026-12-05", flights: 1, events: 1 }, { day: "2026-12-06", flights: 2, events: 2 }]);
  assert.deepEqual(m.map((d) => d.day), ["2026-01-05", "2026-08-01", "2026-08-02", "2026-12-05", "2026-12-06"]);
  assert.equal(m.find((d) => d.day === "2026-12-05").flights, 1);
});

test("four shades, by quartile; every day of the year drawn once", () => {
  const { level } = R.shades(days.map((d) => d.flights));
  assert.deepEqual(days.map((d) => level(d.flights)).sort(), [1, 2, 3, 4]);
  const h = R.renderCalendar(days);
  assert.equal((h.match(/class="cal-day /g) || []).length, 365);
  assert.ok(h.includes("Sat 1 Aug 2026: 190,000 flights") && h.includes("Mon 3 Aug 2026: not published"));
  assert.ok(h.includes("Sun 2 Aug 2026: 210,000 flights"));
  assert.ok(h.includes("696,158 flights · 4 days published"));
  assert.ok(!h.includes("NaN") && !h.includes("undefined"));
});

test("reads the public catalogue file", async () => {
  const path = process.env.OPDI_CATALOGUE;  // a downloaded catalogue.parquet, when given
  if (!path || !fs.existsSync(path)) return;
  globalThis.fetch = async () => new Response(fs.readFileSync(path));
  const rows = await R.readLive("x");
  assert.ok(rows.length > 0 && /^\d{4}-\d{2}-\d{2}$/.test(rows[0].day) && typeof rows[0].flights === "number");
});

test("the status line says what the live check found", () => {
  const base = { rendered: "2026-12-09", days: [{ day: "2026-12-05", flights: 1, events: 1 }] };
  const now = new Date(2026, 11, 9, 10, 42);
  assert.equal(R.statusText(base, base.days, now), "Up to date with the public bucket: latest day Sat 5 Dec 2026 (checked at 10:42).");
  assert.equal(R.statusText(base, [{ day: "2026-12-06", flights: 2, events: 2 }], now),
    "1 newer day added from the public bucket: latest day Sun 6 Dec 2026 (checked at 10:42).");
  assert.ok(R.statusText(base, null, now).includes("Could not reach the public bucket") &&
    R.statusText(base, null, now).includes("Wed 9 Dec 2026"));
});
