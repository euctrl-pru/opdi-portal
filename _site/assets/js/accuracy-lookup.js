/* Accuracy lookup: search an airport or an item and read its figures.
 *
 * Reads the payload that tools/gen_accuracy_tables.py writes to
 * assets/pages/accuracy_lookup_{airports,overall}.json and renders it into each
 * div.acc-lookup[data-scope][data-src]. Every figure comes from the
 * payload; this file holds wording and layout only.
 *
 * Row        = [own_pct, own_label, eligible, ref_idx, ref_movements, ref_pct,
 *               ref_label, compared, accuracy_text, median_s, accuracy_label]
 * OverallRow = [ref_idx, values_per_day, eligible, own_pct, own_label,
 *               compared_with, ref_movements, ref_pct, ref_label, compared,
 *               accuracy_text, median_s, p90_s, accuracy_label]
 */
(function () {
  "use strict";

  var DASH = "—";
  var R = { ownPct: 0, ownLabel: 1, eligible: 2, ref: 3, refMov: 4, refPct: 5, refLabel: 6,
            compared: 7, accText: 8, median: 9, accLabel: 10 };
  var O = { ref: 0, perDay: 1, eligible: 2, ownPct: 3, ownLabel: 4, comparedWith: 5, refMov: 6,
            refPct: 7, refLabel: 8, compared: 9, accText: 10, median: 11, p90: 12, accLabel: 13 };

  // The five rows of the airport card, by MAIN anchor.
  var CARD_ROWS = [
    ["Runway times", ["take-off", "landing"]],
    ["Block times", ["off-block", "in-block"]],
    ["Runways", ["runway-dep", "runway-arr"]],
    ["Stands", ["stand-dep", "stand-arr"]],
    ["Airports", ["adep", "ades"]]
  ];

  // ---------------------------------------------------------------- helpers

  function esc(s) {
    return String(s == null ? "" : s)
      .replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;").replace(/'/g, "&#39;");
  }

  // Escape, then show `backtick` spans as <code>.
  function code(s) {
    return esc(s).replace(/`([^`]*)`/g, "<code>$1</code>");
  }

  function plain(s) {
    return String(s == null ? "" : s).replace(/`/g, "");
  }

  function fold(s) {
    return String(s == null ? "" : s).toLowerCase().replace(/ı/g, "i")
      .normalize("NFD").replace(/\p{Diacritic}/gu, "");
  }

  function isNum(v) {
    return typeof v === "number" && isFinite(v);
  }

  function fmtPct(v) {
    return isNum(v) ? v.toFixed(1) + " %" : DASH;
  }

  function fmtCount(v) {
    if (!isNum(v)) return DASH;
    return String(Math.round(v)).replace(/\B(?=(\d{3})+(?!\d))/g, ",");
  }

  function fmtSecs(v) {
    return isNum(v) ? Math.round(v) + " s" : DASH;
  }

  function labelClass(label) {
    switch (label) {
      case "good": case "high": return "acc-good";
      case "fair": case "partial": return "acc-fair";
      case "limited": case "low": return "acc-poor";
      default: return "acc-none";
    }
  }

  // The rule of each label, shown when the pointer rests on it.
  var LABEL_RULES = {
    "high": "Availability: at least 80 %",
    "partial": "Availability: 50 % to under 80 %",
    "low": "Availability: under 50 %",
    "good": "Accuracy: at least 80 % of the compared values agree",
    "fair": "Accuracy: 50 % to under 80 % of the compared values agree",
    "limited": "Accuracy: under 50 % of the compared values agree",
    "too few compared": "The reference has at least 30 movements, but fewer than 30 OPDI values " +
      "could be compared: the item is mostly missing, read its availability",
    "no reference": "No reference, or fewer than 30 reference movements"
  };

  function badge(label, empty) {
    var word = label || empty;
    if (!word) return "";
    var rule = LABEL_RULES[word];
    return '<span class="acc-badge ' + labelClass(label) + '"' +
      (rule ? ' title="' + esc(rule) + '" tabindex="0"' : "") + ">" + esc(word) + "</span>";
  }

  function bar(pct, label) {
    var w = isNum(pct) ? Math.max(0, Math.min(100, pct)) : 0;
    return '<span class="acc-bar" aria-hidden="true"><span class="acc-bar-fill ' + labelClass(label) +
      '" style="width:' + w + '%"></span></span>';
  }

  function pageHref(page) {
    return esc(String(page || "").replace(/\.qmd(?=#|$)/, ".html"));
  }

  function plural(n, one, many) {
    return fmtCount(n) + " " + (n === 1 ? one : many);
  }

  function mainBy(payload, x) {
    var main = payload.main || [];
    for (var i = 0; i < main.length; i++) {
      if (main[i].anchor === x || main[i].item === x) return main[i];
    }
    return null;
  }

  function itemName(payload, key) {
    var m = mainBy(payload, key);
    if (m) return m.name;
    var it = (payload.items || {})[key];
    return it ? it.name : key;
  }

  function referenceName(payload, idx) {
    return (payload.references || [])[idx] || "";
  }

  // How a reference is named on the page. The payload keeps the keys of the
  // staged tables ("airport records", "Network Manager").
  var REFERENCE_LABELS = {
    "airport records": "EUROCONTROL APDF airport data",
    "Network Manager": "Network Manager data"
  };

  function referenceLabel(ref) {
    return REFERENCE_LABELS[ref] || ref;
  }

  function limitsLink(it) {
    if (!it || !it.limits) return "";
    return '<a class="acc-limits" href="' + pageHref(it.limits) + '">Limitations</a>';
  }

  // The lists an airport of the merged payload belongs to.
  var LISTS = [["all", "All airports"], ["europe", "European top 100"], ["world", "Worldwide top 100"]];

  function inList(a, list) {
    if (!list || list === "all") return true;
    return a.ranks[list] != null;
  }

  function ranksText(a) {
    var parts = [];
    if (a.ranks.europe != null) parts.push("rank " + a.ranks.europe + " in Europe");
    if (a.ranks.world != null) parts.push("rank " + a.ranks.world + " worldwide");
    return parts.join(" · ");
  }

  function movementsText(a) {
    var mv = a.movements || {};
    var outside = a.where === "outside Europe";
    var parts = [];
    if (isNum(mv.nm)) {
      parts.push(fmtCount(mv.nm) + (outside ? " to or from Europe in the Network Manager records"
                                            : " movements in the Network Manager records"));
    }
    if (isNum(mv.opdi)) {
      parts.push(fmtCount(mv.opdi) + (parts.length && !outside ? " in OPDI's flight list"
                                                               : " movements in OPDI's flight list"));
    }
    return parts.join(" · ");
  }

  function findAirport(payload, icao) {
    var want = String(icao == null ? "" : icao).toUpperCase();
    var list = payload.airports || [];
    for (var i = 0; i < list.length; i++) if (list[i].icao === want) return list[i];
    return null;
  }

  function itemHash(payload, key) {
    var m = mainBy(payload, key);
    return "#" + (m ? m.anchor : "item-" + encodeURIComponent(key));
  }

  // ----------------------------------------------------------------- search

  function rankFields(fields, q) {
    var best = 3;
    for (var i = 0; i < fields.length; i++) {
      var f = fields[i];
      if (!f) continue;
      if (f === q) return 0;
      if (f.indexOf(q) === 0 || f.indexOf(" " + q) >= 0 || f.indexOf("(" + q) >= 0) best = Math.min(best, 1);
      else if (f.indexOf(q) >= 0) best = Math.min(best, 2);
    }
    return best;
  }

  function search(payload, query, limit, opts) {
    if (limit === undefined) limit = 8;
    var list = (opts && opts.list) || "all";
    var q = fold(query).trim();
    if (!q || !payload) return [];
    var hits = [];
    var order = 0;
    if (payload.scope !== "overall") {
      (payload.airports || []).forEach(function (a) {
        if (!inList(a, list)) return;
        var icao = fold(a.icao);
        var rank = icao === q ? 0 : rankFields([icao, fold(a.name), fold(a.country)], q);
        if (rank === 0 && icao !== q) rank = 0.5;  // only an exact ICAO comes first; a whole name or country next
        if (rank < 3) {
          hits.push({ rank: rank, side: 0, order: order++, r: {
            kind: "airport", key: a.icao, label: a.name,
            sub: [a.icao, a.country, ranksText(a)].filter(Boolean).join(" · ") } });
        }
      });
    }
    var items = payload.items || {};
    var keys = [];
    (payload.main || []).forEach(function (m) { if (keys.indexOf(m.item) < 0) keys.push(m.item); });
    Object.keys(items).forEach(function (k) { if (keys.indexOf(k) < 0) keys.push(k); });
    keys.forEach(function (k) {
      var m = mainBy(payload, k);
      var it = items[k];
      if (!it && !(m && payload.scope !== "overall")) return;
      var fields = [fold(k), fold(plain(it ? it.name : ""))];
      if (m) fields.push(fold(m.title), fold(m.anchor), fold(plain(m.name)));
      var rank = rankFields(fields, q) || 0.5;
      if (rank < 3) {
        hits.push({ rank: rank, side: 1, order: order++, r: {
          kind: "item", key: k, label: m ? m.name : it.name,
          sub: it ? it.group : "" } });
      }
    });
    hits.sort(function (x, y) { return x.rank - y.rank || x.side - y.side || x.order - y.order; });
    return hits.slice(0, limit).map(function (h) { return h.r; });
  }

  // ----------------------------------------------------------- airport card

  function referenceNote(a) {
    if (a.where === "airport records") return "Compared with EUROCONTROL APDF airport data";
    if (a.where === "outside Europe") {
      return "No APDF airport data: departure and destination airports compared with Network Manager " +
        "(flights to and from Europe only); other items availability only";
    }
    return "No APDF airport data: compared with Network Manager data";
  }

  // The sections the callouts link to list the European airports only.
  function warnings(payload, a) {
    var linked = a.ranks.europe != null;
    function callout(anchor, title, text) {
      var head = linked ? '<a href="#' + anchor + '">' + esc(title) + "</a>" : esc(title);
      var stop = /\.$/.test(title) ? "" : ".";
      return '<div class="acc-warn" role="note"><strong>' + head + stop + "</strong> " + esc(text) + "</div>";
    }
    var out = [];
    var flags = a.flags || [];
    if (flags.indexOf("ground") >= 0) {
      out.push(callout("ground-reception", "Ground events are nearly absent here",
        "The receivers near the airport hear almost no aircraft on the ground. Block times, stands " +
        "and the airport surface events are then missing, not wrong."));
    }
    if (flags.indexOf("no_times") >= 0) {
      out.push(callout("no-times", "No take-off or landing time exists here",
        "OPDI has no take-off time and no landing time on any of the days, although its flight list " +
        "has flights here. Do not use this airport for runway or arrival studies."));
    }
    var limited = (a.limited || []).map(function (an) {
      var m = mainBy(payload, an);
      return m ? m.title : an;
    });
    if (limited.length) {
      out.push(callout("unreliable", "Unreliable here: " + limited.join(", "),
        "Fewer than half of OPDI's values agree with the records. Do not use the item here without " +
        "checking it."));
    }
    return out.join("");
  }

  function availabilityLine(row) {
    if (!row || (!isNum(row[R.ownPct]) && !isNum(row[R.eligible]))) {
      return '<p class="acc-muted">No flights of this kind at this airport.</p>';
    }
    return '<div class="acc-avail">' + bar(row[R.ownPct], row[R.ownLabel]) +
      '<span class="acc-figure">' + fmtPct(row[R.ownPct]) + "</span> " + badge(row[R.ownLabel]) +
      ' <span class="acc-muted">of ' + plural(row[R.eligible], "flight", "flights") + "</span></div>";
  }

  function accuracyLines(payload, row) {
    if (!row) return "";
    var label = row[R.accLabel];
    var ref = referenceName(payload, row[R.ref]);
    if (label === "no reference" || ref === "no reference") {
      return '<p class="acc-muted">Not compared (no reference).</p>';
    }
    var parts = [];
    if (row[R.accText]) parts.push('<span class="acc-figure">' + esc(row[R.accText]) + "</span>");
    if (isNum(row[R.median])) parts.push("median " + fmtSecs(row[R.median]));
    if (isNum(row[R.compared])) parts.push(plural(row[R.compared], "compared", "compared"));
    var out = '<p class="acc-acc">' + badge(label, "not rated") + " " + parts.join(" · ") + "</p>";
    out += '<p class="acc-muted acc-small">Against ' + esc(referenceLabel(ref)) + ": found for " + fmtPct(row[R.refPct]) +
      (isNum(row[R.refMov]) ? " of " + plural(row[R.refMov], "recorded movement", "recorded movements") : "") +
      ".</p>";
    return out;
  }

  function tile(payload, m, row) {
    var it = (payload.items || {})[m.item];
    var name = it ? '<a href="' + pageHref(it.page) + '">' + code(m.name) + "</a>" : code(m.name);
    return '<div class="acc-tile"><div class="acc-tile-head"><h5 class="acc-tile-title">' + name + "</h5>" +
      limitsLink(it) + "</div>" +
      '<div class="acc-tile-part"><span class="acc-part-label">Availability</span>' + availabilityLine(row) + "</div>" +
      '<div class="acc-tile-part"><span class="acc-part-label">Accuracy</span>' + accuracyLines(payload, row) + "</div>" +
      "</div>";
  }

  function compactRow(payload, key, row) {
    var it = payload.items[key] || {};
    var name = it.page ? '<a href="' + pageHref(it.page) + '">' + code(it.name) + "</a>" : code(it.name || key);
    var avail = (!isNum(row[R.ownPct]) && !isNum(row[R.eligible]))
      ? '<span class="acc-muted">no flights</span>'
      : fmtPct(row[R.ownPct]) + " " + badge(row[R.ownLabel]) +
        ' <span class="acc-muted">of ' + fmtCount(row[R.eligible]) + "</span>";
    var acc;
    if (row[R.accLabel] === "no reference" || referenceName(payload, row[R.ref]) === "no reference") {
      acc = '<span class="acc-muted">no reference</span>';
    } else {
      acc = badge(row[R.accLabel], "not rated") + (row[R.accText] ? " " + esc(row[R.accText]) : "") +
        (isNum(row[R.compared]) ? ' <span class="acc-muted">' + fmtCount(row[R.compared]) + " compared</span>" : "");
    }
    return '<li class="acc-compact-row"><span class="acc-compact-name">' + name + "</span>" +
      '<span class="acc-compact-avail">' + avail + "</span>" +
      '<span class="acc-compact-acc">' + acc + "</span>" +
      '<span class="acc-compact-limits">' + limitsLink(it) + "</span></li>";
  }

  function renderAirport(payload, icao) {
    var a = findAirport(payload, icao);
    if (!a) return '<p class="acc-muted">No airport ' + esc(icao) + " on this page.</p>";
    var rows = (payload.rows || {})[a.icao] || {};
    var meta = ["<code>" + esc(a.icao) + "</code>", esc(a.country), esc(ranksText(a)),
                esc(movementsText(a))].filter(Boolean);
    var out = '<article class="acc-card acc-airport">';
    out += '<header class="acc-card-head"><h3 class="acc-card-title">' + esc(a.name) + "</h3>" +
      '<p class="acc-meta">' + meta.join(" · ") + "</p>" +
      '<p class="acc-refnote">' + esc(referenceNote(a)) + "</p></header>";
    out += warnings(payload, a);

    CARD_ROWS.forEach(function (cr) {
      var tiles = cr[1].map(function (an) {
        var m = mainBy(payload, an);
        return m ? tile(payload, m, rows[m.item]) : "";
      }).join("");
      if (tiles) {
        out += '<section class="acc-group"><h4 class="acc-group-title">' + esc(cr[0]) + "</h4>" +
          '<div class="acc-tiles">' + tiles + "</div></section>";
      }
    });

    var mainItems = (payload.main || []).map(function (m) { return m.item; });
    var groups = [];
    var byGroup = {};
    var n = 0;
    Object.keys(payload.items || {}).forEach(function (k) {
      if (mainItems.indexOf(k) >= 0 || !rows[k]) return;
      var g = payload.items[k].group || "Other";
      if (!byGroup[g]) { byGroup[g] = []; groups.push(g); }
      byGroup[g].push(compactRow(payload, k, rows[k]));
      n++;
    });
    if (n) {
      out += '<details class="acc-others"><summary>Every other item at this airport (' + n + ")</summary>";
      groups.forEach(function (g) {
        out += '<h5 class="acc-others-group">' + esc(g) + '</h5><ul class="acc-compact">' +
          byGroup[g].join("") + "</ul>";
      });
      out += "</details>";
    }
    return out + "</article>";
  }

  // ------------------------------------------------------------ global card

  // One overall row of an item in the layout of an airport row (R), so the
  // global card can use the airport card's tiles. The APDF comparison is
  // taken where there is one, then Network Manager, then no reference.
  function globalRow(payload, key, byItem) {
    var rows = (byItem || payload.overall || {})[key] || [];
    if (!rows.length) return null;
    var pick = null;
    ["airport records", "Network Manager", "no reference"].some(function (want) {
      pick = rows.filter(function (r) { return referenceName(payload, r[O.ref]) === want; })[0] || null;
      return pick !== null;
    });
    var r = pick || rows[0];
    var out = [];
    out[R.ownPct] = r[O.ownPct]; out[R.ownLabel] = r[O.ownLabel]; out[R.eligible] = r[O.eligible];
    out[R.ref] = r[O.ref]; out[R.refMov] = r[O.refMov]; out[R.refPct] = r[O.refPct];
    out[R.refLabel] = r[O.refLabel]; out[R.compared] = r[O.compared]; out[R.accText] = r[O.accText];
    out[R.median] = r[O.median]; out[R.accLabel] = r[O.accLabel];
    return out;
  }

  // The regions of the overall page: Europe first (the default), then Global,
  // then the other continents and the countries. Without regions in the
  // payload only Global is offered.
  function regionList(payload) {
    var regions = payload.regions || [];
    var europe = regions.filter(function (g) { return g.key === "continent:Europe"; });
    var rest = regions.filter(function (g) { return g.key !== "continent:Europe"; });
    return europe.concat([{ key: "global", type: "global", name: "Global" }], rest);
  }

  function findRegion(payload, key) {
    return regionList(payload).filter(function (g) { return g.key === key; })[0] || null;
  }

  function defaultRegion(payload) {
    return findRegion(payload, "continent:Europe") ? "continent:Europe" : "global";
  }

  function renderGlobal(payload, regionKey) {
    var region = findRegion(payload, regionKey || defaultRegion(payload)) || findRegion(payload, defaultRegion(payload));
    var byItem = region.type === "global" ? payload.overall : region.rows;
    var hasRef = Object.keys(byItem || {}).some(function (k) {
      return (byItem[k] || []).some(function (r) { return referenceName(payload, r[O.ref]) !== "no reference"; });
    });
    var title = region.type === "global" ? "Global" : region.name;
    var scope = region.type === "global" ? "All airports worldwide"
      : region.type === "continent" ? "All airports of the continent" : "All airports of the country";
    var out = '<article class="acc-card acc-airport acc-global">';
    out += '<header class="acc-card-head"><h3 class="acc-card-title">' + esc(title) + "</h3>" +
      '<p class="acc-meta">' + esc(scope) + " · the days measured, taken together</p>" +
      '<p class="acc-refnote">' + (hasRef
        ? "Compared with EUROCONTROL APDF airport data where they exist, otherwise with Network Manager data"
        : "No EUROCONTROL APDF airport data or Network Manager data here: availability only") +
      "</p></header>";

    CARD_ROWS.forEach(function (cr) {
      var tiles = cr[1].map(function (an) {
        var m = mainBy(payload, an);
        return m ? tile(payload, m, globalRow(payload, m.item, byItem)) : "";
      }).join("");
      if (tiles) {
        out += '<section class="acc-group"><h4 class="acc-group-title">' + esc(cr[0]) + "</h4>" +
          '<div class="acc-tiles">' + tiles + "</div></section>";
      }
    });

    var mainItems = (payload.main || []).map(function (m) { return m.item; });
    var groups = [];
    var byGroup = {};
    var n = 0;
    Object.keys(payload.items || {}).forEach(function (k) {
      var row = globalRow(payload, k, byItem);
      if (mainItems.indexOf(k) >= 0 || !row) return;
      var g = payload.items[k].group || "Other";
      if (!byGroup[g]) { byGroup[g] = []; groups.push(g); }
      byGroup[g].push(compactRow(payload, k, row));
      n++;
    });
    if (n) {
      out += '<details class="acc-others"><summary>Every other item (' + n + ")</summary>";
      groups.forEach(function (g) {
        out += '<h5 class="acc-others-group">' + esc(g) + '</h5><ul class="acc-compact">' +
          byGroup[g].join("") + "</ul>";
      });
      out += "</details>";
    }
    return out + "</article>";
  }

  // The overall page: a region selector and the card of the chosen region.
  function buildOverall(el, payload) {
    var id = "acc-lookup-" + (++uid);
    var regions = regionList(payload);
    var groups = [["", regions.filter(function (g) { return g.type !== "country"; })],
                  ["Countries", regions.filter(function (g) { return g.type === "country"; })]];
    var options = groups.map(function (gr) {
      if (!gr[1].length) return "";
      var opts = gr[1].map(function (g) {
        return '<option value="' + esc(g.key) + '">' + esc(g.name) + "</option>";
      }).join("");
      return gr[0] ? '<optgroup label="' + esc(gr[0]) + '">' + opts + "</optgroup>" : opts;
    }).join("");
    el.innerHTML = '<div class="acc-region"><label for="' + id + '-r">Show</label> ' +
      '<select id="' + id + '-r" class="form-select acc-region-select">' + options + "</select></div>" +
      '<div class="acc-view" aria-live="polite"></div>';
    var select = el.querySelector("select");
    var view = el.querySelector(".acc-view");

    function show(key, remember) {
      if (!findRegion(payload, key)) key = defaultRegion(payload);
      select.value = key;
      view.innerHTML = renderGlobal(payload, key);
      if (remember && window.history && history.replaceState) {
        history.replaceState(null, "", "#region-" + encodeURIComponent(key));
      }
    }

    function fromHash() {
      var h = String(location.hash || "");
      var key = /^#region-/.test(h) ? decodeURIComponent(h.slice(8)) : (h === "#global" ? "global" : "");
      return key;
    }

    select.addEventListener("change", function () { show(select.value, true); });
    window.addEventListener("hashchange", function () { var k = fromHash(); if (k) show(k, false); });
    show(fromHash() || defaultRegion(payload), false);
  }

  // -------------------------------------------------------------- item view

  function renderItem(payload, itemOrAnchor, opts) {
    var list = (opts && opts.list) || "all";
    var m = mainBy(payload, itemOrAnchor);
    var key = m ? m.item : itemOrAnchor;
    var it = (payload.items || {})[key];
    if (!m && !it) return '<p class="acc-muted">No item ' + esc(itemOrAnchor) + " on this page.</p>";
    // Under "All airports" and "Worldwide top 100", the rows with no reference go to their own
    // section, by availability.
    var split = list === "all" || list === "world";
    var acc = { col: R.accLabel, labels: ((payload.labels || {}).accuracy || []).slice(), empty: "not rated",
                members: {}, total: 0 };
    var avail = { col: R.ownLabel, labels: ((payload.labels || {}).availability || []).slice(),
                  empty: "no flights", members: {}, total: 0 };
    (payload.airports || []).forEach(function (a) {
      if (!inList(a, list)) return;
      var row = ((payload.rows || {})[a.icao] || {})[key];
      if (!row) return;
      var noRef = referenceName(payload, row[R.ref]) === "no reference";
      var g = split && noRef ? avail : acc;
      var label = row[g.col] || g.empty;
      if (g.labels.indexOf(label) < 0) g.labels.push(label);
      (g.members[label] = g.members[label] || []).push(a);
      g.total++;
    });

    var out = '<article class="acc-card acc-item"><header class="acc-card-head">' +
      '<h3 class="acc-card-title">' + code(m ? m.name : it.name) + "</h3>";
    if (it && it.page) {
      out += '<p class="acc-meta"><a href="' + pageHref(it.page) + '">How this item is computed</a>' +
        (it.limits ? " · " + limitsLink(it) : "") + (it.group ? " · " + esc(it.group) : "") + "</p>";
    }
    out += '<p class="acc-refnote">' + (split
        ? "Airports with a reference by accuracy (how often OPDI's value agrees with the records); " +
          "the others, below, by availability (the share of OPDI's flights that carry the item)."
        : "Airports by accuracy: how often OPDI's value agrees with the reference records.") +
      "</p></header>";

    if (!acc.total && !avail.total) {
      return out + '<p class="acc-muted">No airport ' + (list === "all" ? "" : "of this list ") +
        "has this item.</p></article>";
    }

    function groups(g) {
      var html = '<div class="acc-stack" role="img" aria-label="' + esc(g.labels.filter(function (l) {
        return g.members[l];
      }).map(function (l) { return l + ": " + g.members[l].length; }).join(", ")) + '">';
      g.labels.forEach(function (l) {
        var c = (g.members[l] || []).length;
        if (c) html += '<span class="acc-stack-seg ' + labelClass(l) + '" style="flex-grow:' + c + '"></span>';
      });
      html += "</div>";
      g.labels.forEach(function (l) {
        var members = g.members[l] || [];
        if (!members.length) return;
        html += '<details class="acc-label-group" open><summary>' + badge(l) + " " +
          plural(members.length, "airport", "airports") + '</summary><div class="acc-chips">' +
          members.map(function (a) {
            return '<a class="acc-chip" href="#airport-' + esc(a.icao) + '" title="' + esc(a.name) + '">' +
              esc(a.icao) + "</a>";
          }).join("") + "</div></details>";
      });
      return html;
    }

    if (acc.total) out += groups(acc);
    if (split && avail.total) {
      out += '<section class="acc-noref"><h4 class="acc-group-title">Not compared (no reference): ' +
        "grouped by availability</h4>" + groups(avail) + "</section>";
    }
    return out + "</article>";
  }

  function routeHash(payload, hash) {
    var h;
    try { h = decodeURIComponent(String(hash || "").replace(/^#/, "")); }
    catch (e) { return null; }
    if (!h || !payload) return null;
    var overall = payload.scope === "overall";
    if (/^airport-/i.test(h)) {
      if (overall) return null;
      var a = findAirport(payload, h.slice(8));
      return a ? { view: "airport", key: a.icao } : null;
    }
    if (h.indexOf("item-") === 0) {
      var k = h.slice(5);
      var items = payload.items || {};
      if (items[k]) return { view: "item", key: k };
      var mk = mainBy(payload, k);
      return mk ? { view: "item", key: mk.item } : null;
    }
    var m = mainBy(payload, h);
    return m && m.anchor === h ? { view: "item", key: m.item } : null;
  }

  // The option after `active` when moving by delta (+1 or -1) among n; -1 when none.
  function nextIndex(active, delta, n) {
    if (!(n > 0)) return -1;
    if (active < 0 || active >= n) return delta < 0 ? n - 1 : 0;
    return ((active + delta) % n + n) % n;
  }

  // The text the search box shows for a view.
  function inputLabel(payload, view, key) {
    if (view === "airport") {
      var a = findAirport(payload, key);
      return a ? a.name : "";
    }
    if (view === "item") return plain(itemName(payload, key));
    return "";
  }

  // Both pages give the CSV files, or a link to them, under #all-items.
  function renderError(src, scope) {
    return '<div class="acc-error" role="alert"><p>The figures could not be loaded from <code>' + esc(src) +
      "</code>. Every figure is also in the CSV files, such as <code>airport_accuracy_europe.csv</code>, " +
      'listed under <a href="#all-items">' + (scope === "overall" ? "Downloads" : "Every other item") +
      "</a>.</p></div>";
  }

  // ------------------------------------------------------------------ mount

  var uid = 0;

  function mount(el) {
    var src = el.getAttribute("data-src");
    el.innerHTML = '<p class="acc-muted">Loading the figures…</p>';
    fetch(src)
      .then(function (r) { if (!r.ok) throw new Error(r.status); return r.json(); })
      .then(function (payload) { build(el, payload); })
      .catch(function () { el.innerHTML = renderError(src, el.getAttribute("data-scope")); });
  }

  function build(el, payload) {
    if (payload.scope === "overall") return buildOverall(el, payload);
    var id = "acc-lookup-" + (++uid);
    var overall = payload.scope === "overall";
    var merged = payload.scope === "airports";
    var listFilter = "all";
    var current = null;
    var placeholder = overall
      ? "Search an item (take-off, stand, AOBT…)"
      : "Search an airport (ICAO, name, country) or an item (take-off, stand, AOBT…)";
    el.innerHTML =
      '<div class="acc-search">' +
      '<label class="visually-hidden" for="' + id + '-q">Search</label>' +
      '<input type="search" id="' + id + '-q" class="form-control acc-input" autocomplete="off" ' +
      'role="combobox" aria-autocomplete="list" aria-expanded="false" aria-controls="' + id + '-list" ' +
      'placeholder="' + esc(placeholder) + '">' +
      '<ul class="acc-suggest" id="' + id + '-list" role="listbox" hidden></ul>' +
      '<p class="acc-nomatch acc-muted" hidden></p></div>' +
      (merged ? '<div class="acc-lists" role="group" aria-label="Airport list">' + LISTS.map(function (l) {
        return '<button type="button" class="acc-chip acc-list-chip" data-list="' + l[0] + '" aria-pressed="' +
          (l[0] === listFilter ? "true" : "false") + '">' + esc(l[1]) + "</button>";
      }).join("") + "</div>" : "") +
      '<div class="acc-quick">' + (payload.main || []).map(function (m) {
        return '<a class="acc-chip acc-quick-chip" href="#' + esc(m.anchor) + '">' + esc(m.title) + "</a>";
      }).join("") + "</div>" +
      '<div class="acc-view" aria-live="polite"></div>';

    var input = el.querySelector(".acc-input");
    var list = el.querySelector(".acc-suggest");
    var nomatch = el.querySelector(".acc-nomatch");
    var view = el.querySelector(".acc-view");
    var results = [];
    var active = -1;

    function close() {
      list.hidden = true;
      list.innerHTML = "";
      input.setAttribute("aria-expanded", "false");
      input.removeAttribute("aria-activedescendant");
      active = -1;
    }

    function move(delta) {
      var opts = list.querySelectorAll("[role=option]");
      if (!opts.length) return;
      active = nextIndex(active, delta, opts.length);
      opts.forEach(function (o, j) { o.setAttribute("aria-selected", j === active ? "true" : "false"); });
      input.setAttribute("aria-activedescendant", opts[active].id);
      opts[active].scrollIntoView({ block: "nearest" });
    }

    function render(route) {
      if (route.view === "airport") return renderAirport(payload, route.key);
      return renderItem(payload, route.key, { list: listFilter });
    }

    function show(hash) {
      var route = routeHash(payload, hash);
      if (!route) return false;
      current = route;
      view.innerHTML = render(route);
      input.value = inputLabel(payload, route.view, route.key);
      return true;
    }

    function go(hash) {
      if (show(hash) && window.history && history.replaceState) {
        history.replaceState(null, "", hash);
      }
    }

    function choose(r) {
      close();
      nomatch.hidden = true;
      go(r.kind === "airport" ? "#airport-" + r.key : itemHash(payload, r.key));
    }

    input.addEventListener("input", function () {
      results = search(payload, input.value, 8, { list: listFilter });
      if (!input.value.trim()) { close(); nomatch.hidden = true; return; }
      if (!results.length) {
        close();
        nomatch.textContent = "No airport or item matches “" + input.value.trim() + "”" +
          (listFilter === "all" ? "." : " in this list.");
        nomatch.hidden = false;
        return;
      }
      nomatch.hidden = true;
      list.innerHTML = results.map(function (r, i) {
        return '<li role="option" id="' + id + "-o" + i + '" aria-selected="false" data-i="' + i + '">' +
          '<span class="acc-opt-label">' + code(r.label) + "</span>" +
          (r.sub ? ' <span class="acc-opt-sub">' + esc(r.sub) + "</span>" : "") + "</li>";
      }).join("");
      list.hidden = false;
      input.setAttribute("aria-expanded", "true");
      active = -1;
    });

    input.addEventListener("keydown", function (e) {
      if (e.key === "ArrowDown") { e.preventDefault(); if (!list.hidden) move(1); }
      else if (e.key === "ArrowUp") { e.preventDefault(); if (!list.hidden) move(-1); }
      else if (e.key === "Enter") {
        if (results.length && !list.hidden) { e.preventDefault(); choose(results[active < 0 ? 0 : active]); }
      } else if (e.key === "Escape") { close(); }
    });

    // mousedown, so the choice lands before the input loses focus.
    list.addEventListener("mousedown", function (e) {
      var li = e.target.closest("[role=option]");
      if (!li) return;
      e.preventDefault();
      choose(results[Number(li.getAttribute("data-i"))]);
    });

    input.addEventListener("blur", function () { setTimeout(close, 150); });

    // Chips and in-card links that open another view stay on the widget.
    el.addEventListener("click", function (e) {
      var chip = e.target.closest(".acc-list-chip");
      if (chip) {
        listFilter = chip.getAttribute("data-list");
        el.querySelectorAll(".acc-list-chip").forEach(function (c) {
          c.setAttribute("aria-pressed", c === chip ? "true" : "false");
        });
        // The airport card always opens; an item view is drawn again for the new list.
        if (current && current.view === "item") view.innerHTML = render(current);
        return;
      }
      var a = e.target.closest("a[href^='#']");
      if (!a) return;
      var hash = a.getAttribute("href");
      if (show(hash)) {
        e.preventDefault();
        if (window.history && history.replaceState) history.replaceState(null, "", hash);
        view.scrollIntoView({ block: "start", behavior: "smooth" });
      }
    });

    window.addEventListener("hashchange", function () { show(location.hash); });
    show(location.hash);
  }

  var AccLookup = {
    esc: esc, fold: fold, search: search,
    fmtPct: fmtPct, fmtCount: fmtCount, fmtSecs: fmtSecs, labelClass: labelClass,
    renderAirport: renderAirport, renderItem: renderItem,
    renderGlobal: renderGlobal, regionList: regionList, renderError: renderError,
    routeHash: routeHash, nextIndex: nextIndex, inputLabel: inputLabel, mount: mount
  };

  if (typeof module !== "undefined") module.exports = AccLookup;
  else {
    window.AccLookup = AccLookup;
    var start = function () { document.querySelectorAll(".acc-lookup").forEach(AccLookup.mount); };
    if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
    else start();
  }
})();
