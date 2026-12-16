/* The release figures and calendar of the Data overview, kept current in the browser.
 *
 * The render embeds the days of the release catalogue in <script id="release-base">
 * (R/release_calendar.R). This module draws the calendar from them at once,
 * then reads the public catalogue of the release from the bucket
 * (opdi/<release>/catalogue.parquet), adds the days that are newer or have
 * changed, and draws again, updating the figure cards ([data-release]) too.
 * The public bucket keeps the last months only: older days stay those of the
 * render. If the bucket cannot be read, the rendered figures stand.
 */
import { parquetReadObjects } from "./vendor/hyparquet/index.js";
import { decompress } from "./vendor/fzstd/index.js";

//: As MEASUREMENTS_PER_EVENT in R/release_stats.R: the distance flown and the time passed.
const MEASUREMENTS_PER_EVENT = 2;
const MONTHS = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"];
const WEEKDAYS = ["Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"];

const fmtN = (x) => Math.round(x).toLocaleString("en-GB");

// The labels of R/release_stats.R, so the cards read the same after an update.
export function countLabel(n) {
  if (n >= 1e9) return (n / 1e9).toFixed(2) + "B";
  if (n >= 1e8) return Math.round(n / 1e6) + "M";
  if (n >= 1e6) return (n / 1e6).toFixed(1) + "M";
  if (n >= 1e3) return Math.round(n / 1e3) + "k";
  return String(n);
}
export function periodLabel(first) {
  return String(first.getUTCMonth() + 1).padStart(2, "0") + "/" + first.getUTCFullYear() + "–now";
}

// R's quantile (type 7) and findInterval(..., rightmost.closed, all.inside), so
// the shades are those of the quartiles of the published days.
function quantile(sorted, p) {
  const h = (sorted.length - 1) * p, lo = Math.floor(h);
  return lo + 1 < sorted.length ? sorted[lo] + (h - lo) * (sorted[lo + 1] - sorted[lo]) : sorted[lo];
}
export function shades(values) {
  const s = [...values].sort((a, b) => a - b);
  const breaks = [...new Set([0, 0.25, 0.5, 0.75, 1].map((p) => quantile(s, p)))];
  const level = (x) => {
    let i = 0;
    while (i + 1 < breaks.length - 1 && x >= breaks[i + 1]) i++;
    return i + 1;
  };
  return { breaks, level };
}

const iso = (d) => d.toISOString().slice(0, 10);
const utc = (s) => new Date(s + "T00:00:00Z");

// Merge the rendered days with the public catalogue's: the latter wins where
// both have a day.
export function merge(base, live) {
  const by = new Map(base.map((d) => [d.day, d]));
  for (const d of live) by.set(d.day, d);
  return [...by.values()].sort((a, b) => (a.day < b.day ? -1 : 1));
}

export function renderCalendar(days) {
  if (!days.length) return "";
  const { breaks, level } = shades(days.map((d) => d.flights));
  const byDay = new Map(days.map((d) => [d.day, d.flights]));
  const years = [...new Set(days.map((d) => d.day.slice(0, 4)))].sort().reverse();
  const cell = 11, gap = 3, step = cell + gap, left = 30, top = 18;
  const label = (d) => `${WEEKDAYS[d.getUTCDay()]} ${d.getUTCDate()} ${MONTHS[d.getUTCMonth()]} ${d.getUTCFullYear()}`;
  const yearSvg = (y) => {
    const first = utc(`${y}-01-01`), last = utc(`${y}-12-31`);
    const start = new Date(first); start.setUTCDate(first.getUTCDate() - ((first.getUTCDay() + 6) % 7));
    let rects = "", nWeeks = 0;
    for (let d = new Date(first); d <= last; d.setUTCDate(d.getUTCDate() + 1)) {
      const col = Math.floor((d - start) / 864e5 / 7), row = (d.getUTCDay() + 6) % 7;
      nWeeks = Math.max(nWeeks, col + 1);
      const n = byDay.get(iso(d));
      const cls = n == null ? "cal-none" : "cal-l" + level(n);
      const tip = n == null ? `${label(d)}: not published` : `${label(d)}: ${fmtN(n)} flights`;
      rects += `<rect class="cal-day ${cls}" x="${left + col * step}" y="${top + row * step}" width="${cell}" ` +
        `height="${cell}" rx="2" data-tip="${tip}"></rect>`;
    }
    let labels = "";
    for (let m = 0; m < 12; m++) {
      const col = Math.floor((utc(`${y}-${String(m + 1).padStart(2, "0")}-01`) - start) / 864e5 / 7);
      labels += `<text class="cal-label" x="${left + col * step}" y="${top - 6}">${MONTHS[m]}</text>`;
    }
    ["Mon", "Wed", "Fri"].forEach((w, i) => {
      labels += `<text class="cal-label" x="0" y="${top + i * 2 * step + cell - 1}">${w}</text>`;
    });
    const inYear = days.filter((d) => d.day.startsWith(y));
    const total = inYear.reduce((s, d) => s + d.flights, 0);
    return `<div class="cal-year"><div class="cal-year-head"><span class="cal-year-name">${y}</span>` +
      `<span class="cal-year-sum">${fmtN(total)} flights · ${inYear.length} days published</span></div>` +
      `<svg class="cal-svg" viewBox="0 0 ${left + nWeeks * step} ${top + 7 * step}" role="img" ` +
      `aria-label="${y}: ${fmtN(total)} flights over ${inYear.length} published days">${labels}${rects}</svg></div>`;
  };
  const keys = breaks.slice(0, -1).map((b, i) =>
    `<span class="cal-key cal-l${i + 1}" data-tip="${fmtN(b)} to ${fmtN(breaks[i + 1])} flights a day"></span>`).join("");
  return years.map(yearSvg).join("") +
    `<div class="cal-legend"><span>Fewer flights</span>${keys}<span>More</span>` +
    `<span class="cal-key cal-none" data-tip="Not published"></span><span>Not published</span></div>` +
    `<div class="cal-tip" role="tooltip" hidden></div>`;
}

function updateCards(days) {
  const set = (key, text) => document.querySelectorAll(`[data-release="${key}"]`).forEach((e) => { e.textContent = text; });
  const flights = days.reduce((s, d) => s + d.flights, 0), events = days.reduce((s, d) => s + d.events, 0);
  set("period", periodLabel(utc(days[0].day)));
  set("flights", countLabel(flights));
  set("events", countLabel(events));
  set("measurements", countLabel(events * MEASUREMENTS_PER_EVENT));
}

function draw(root, days) {
  root.innerHTML = renderCalendar(days);
  updateCards(days);
}

// One tooltip for every square: placed by the pointer, filled from data-tip.
function tooltips(root) {
  root.addEventListener("mousemove", (e) => {
    const tip = root.querySelector(".cal-tip");
    const t = e.target.closest("[data-tip]");
    if (!tip) return;
    if (!t) { tip.hidden = true; return; }
    tip.textContent = t.getAttribute("data-tip");
    tip.hidden = false;
    const r = root.getBoundingClientRect();
    tip.style.left = Math.min(e.clientX - r.left + 12, r.width - tip.offsetWidth - 4) + "px";
    tip.style.top = Math.max(e.clientY - r.top - 34, 0) + "px";
  });
  root.addEventListener("mouseleave", () => { const tip = root.querySelector(".cal-tip"); if (tip) tip.hidden = true; });
}

export async function readLive(url) {
  const res = await fetch(url, { cache: "no-cache" });
  if (!res.ok) throw new Error(res.status);
  const file = await res.arrayBuffer();
  const rows = await parquetReadObjects({
    file, columns: ["day", "flights", "events"],
    compressors: { ZSTD: (input, n) => decompress(input, new Uint8Array(n)) },
  });
  return rows.map((r) => ({ day: iso(new Date(r.day)), flights: Number(r.flights), events: Number(r.events) }));
}

const dayText = (s) => { const d = utc(s); return `${WEEKDAYS[d.getUTCDay()]} ${d.getUTCDate()} ${MONTHS[d.getUTCMonth()]} ${d.getUTCFullYear()}`; };

// What the live check found, in one line under the calendar.
export function statusText(base, live, now) {
  if (live == null) {
    return `Could not reach the public bucket: the figures are those of the last update of this page (${dayText(base.rendered)}).`;
  }
  const known = new Set(base.days.map((d) => d.day));
  const added = live.filter((d) => !known.has(d.day)).length;
  const last = merge(base.days, live).at(-1).day;
  const time = `${String(now.getHours()).padStart(2, "0")}:${String(now.getMinutes()).padStart(2, "0")}`;
  return added
    ? `${added} newer ${added === 1 ? "day" : "days"} added from the public bucket: latest day ${dayText(last)} (checked at ${time}).`
    : `Up to date with the public bucket: latest day ${dayText(last)} (checked at ${time}).`;
}

async function start() {
  const root = document.getElementById("release-calendar");
  const src = document.getElementById("release-base");
  if (!root || !src) return;
  const status = document.querySelector(".cal-status");
  const base = JSON.parse(src.textContent);
  tooltips(root);
  draw(root, base.days);
  if (status) status.textContent = "Checking the public bucket for newer days…";
  let live = null;
  try {
    live = await readLive(base.live_url);
    if (live.length) draw(root, merge(base.days, live));
  } catch (e) {
    live = null;  // The rendered figures stand.
  }
  if (status) status.textContent = statusText(base, live, new Date());
}

if (typeof document !== "undefined") start();
