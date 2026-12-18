/* Airport coverage: search an airport and read its card.
 *
 * Reads the JSON the page embeds in <script id="cov-data"> (written from
 * assets/coverage/ when content/accuracy/coverage.qmd renders) and draws into
 * #cov-lookup. Every figure comes from that data; this file holds wording and
 * layout only. The card reuses the classes of accuracy-lookup.css.
 *
 * Signs, as in the source research: off_s = track start - take-off (negative:
 * the track began before take-off); land_s = track end - landing (positive:
 * it ran on after landing).
 */
(function () {
  "use strict";

  function esc(s) {
    return String(s == null ? "" : s).replace(/[&<>"']/g, function (c) {
      return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c];
    });
  }
  // Case and accents removed, for the search: "İstanbul" -> "istanbul".
  function fold(s) {
    return String(s || "").normalize("NFD").replace(/[̀-ͯ]/g, "").replace(/ı/g, "i").toLowerCase();
  }
  function isNum(v) { return typeof v === "number" && isFinite(v); }
  function fmtCount(v) { return Math.round(v).toLocaleString("en-GB"); }
  // A share of 0..1 (a signal can pass 1: more reports than the cadence expects).
  function fmtShare(v) { return isNum(v) ? Math.min(100, Math.round(100 * v)) + " %" : "–"; }
  function fmtPct(v) { return isNum(v) ? (v >= 99.95 || v === 0 ? Math.round(v) : v.toFixed(1)) + " %" : "–"; }
  function fmtDur(s) {
    if (!isNum(s)) return "–";
    var a = Math.abs(s);
    return a < 90 ? Math.round(a) + " s" : (a / 60).toFixed(a < 600 ? 1 : 0).replace(/\.0$/, "") + " min";
  }

  // A figure with an explanation on hover, focus and tap (accuracy-lookup.css).
  function hint(html, tip) {
    return '<span class="acc-hint" tabindex="0">' + html + '<span class="acc-tip" role="tooltip">' + esc(tip) +
      "</span></span>";
  }

  function kindTag(a) {
    return a.kind === "apdf"
      ? '<span class="acc-ref acc-ref-apdf" tabindex="0" title="APDF airport: the airport\'s own off-block, take-off, ' +
        'landing and in-block times bound each taxi, so coverage is measured.">APDF</span>'
      : '<span class="acc-ref acc-ref-nm" tabindex="0" title="Network Manager airport: an off-block time and a ' +
        'predicted taxi time bound the taxi-out, so coverage is estimated, and the taxi-in cannot be.">NM</span>';
  }

  function bandOf(data, name) {
    for (var i = 0; i < data.bands.length; i++) if (data.bands[i].name === name) return data.bands[i];
    return null;
  }

  // One key figure: a value with its explanation, and a short label under it.
  function fig(value, label, tip) {
    return '<div class="cov-fig"><div class="cov-fig-value">' + hint(value, tip) + "</div>" +
      '<div class="cov-fig-label">' + esc(label) + "</div></div>";
  }

  // One sentence: what the coverage means for the OPDI items here.
  function meaning(a, band) {
    if (!band) return "";
    var text = band.name === "None" || band.name === "Poor"
      ? "Block times, stands and surface events will mostly be missing here; take-off and landing times can still exist."
      : band.name === "Partial"
        ? "Block times, stands and surface events will be missing for many flights here."
        : "Block times, stands and surface events can be found for most flights here.";
    if (a.kind === "apdf" && isNum(a.dep_signal_p50) && isNum(a.arr_signal_p50) &&
        Math.abs(a.dep_signal_p50 - a.arr_signal_p50) >= 0.5) {
      text += a.dep_signal_p50 < a.arr_signal_p50 ? " Departures are heard far less than arrivals."
        : " Arrivals are heard far less than departures.";
    }
    return '<p class="cov-meaning">' + esc(text) + "</p>";
  }

  function renderCard(data, a) {
    var band = a.band ? bandOf(data, a.band) : null;
    var est = a.kind === "nm";
    var head = '<header class="acc-card-head"><h3 class="acc-card-title">' + esc(a.name) + "</h3>" +
      '<p class="acc-meta"><code>' + esc(a.icao) + "</code> " + kindTag(a) + " · " +
      fmtCount(a.n_gt_dep) + " departures, " + fmtCount(a.n_gt_arr) + " arrivals · " + esc(data.period) + "</p></header>";
    var hero = '<div class="cov-hero">' +
      (band ? '<span class="cov-band" style="background:' + esc(band.col) + '">' + esc(band.name) + "</span>"
        : '<span class="cov-band cov-band-none">not rated</span>') +
      '<span class="cov-score">' + hint((isNum(a.score) ? a.score.toFixed(2) : "–") + " / 1", est
        ? "Estimated: share of flights seen at all × share of the reports received in the predicted taxi-out " +
          "(Network Manager airports have no taxi-in)."
        : "Share of flights seen at all × the average share of reports received in the taxi-out and taxi-in. " +
          "0: nothing heard on the ground; 1: every report received.") + "</span>" +
      '<span class="cov-score-bar"><span style="width:' + (isNum(a.score) ? Math.min(100, 100 * a.score) : 0) +
      "%;background:" + esc(band ? band.col : "#a3a9ae") + '"></span></span></div>';
    var first = isNum(a.off_s_p50)
      ? fmtDur(a.off_s_p50) + (a.off_s_p50 <= 0 ? " before" : " after")
      : "–";
    var figs = '<div class="cov-figs">' +
      fig(fmtPct(a.detection_pct), "flights seen at all",
        "Share of the " + fmtCount(a.n_gt) + " flights with at least one position report.") +
      fig(fmtShare(a.dep_signal_p50), "of the taxi-out heard" + (est ? " (estimated)" : ""),
        "Median share of the position reports a taxi-out should produce (one every 5 s) that arrived" +
        (est ? ", over Network Manager's predicted taxi window." : ", from off-block to take-off.")) +
      (est ? fig("–", "taxi-in: not measurable", "Network Manager has no in-block time to end a taxi-in.")
        : fig(fmtShare(a.arr_signal_p50), "of the taxi-in heard",
          "Median share of the position reports a taxi-in should produce (one every 5 s) that arrived, " +
          "from landing to in-block.")) +
      fig(first, "first heard, vs take-off",
        "Median time from a departure's first position report to its " + (est ? "estimated " : "") +
        "take-off. Before take-off: heard on the ground.") +
      "</div>";
    var link = a.accuracy_card
      ? '<p class="cov-card-links"><a href="index.html#airport-' + encodeURIComponent(a.icao) +
        '">Availability and accuracy here →</a></p>' : "";
    return '<article class="acc-card cov-card">' + head + hero + meaning(a, band) + figs + link + "</article>";
  }

  function search(data, q, limit) {
    q = fold(q).trim();
    if (!q) return [];
    var hits = [];
    data.airports.forEach(function (a, i) {
      var icao = fold(a.icao), name = fold(a.name);
      var rank = icao === q ? 0 : icao.indexOf(q) === 0 ? 1 : name.indexOf(q) === 0 || name.indexOf(" " + q) >= 0 ? 2
        : name.indexOf(q) >= 0 ? 3 : 9;
      if (rank < 9) hits.push({ rank: rank, i: i, a: a });
    });
    hits.sort(function (x, y) { return x.rank - y.rank || x.i - y.i; });
    return hits.slice(0, limit || 8).map(function (h) { return h.a; });
  }

  function find(data, icao) {
    var want = String(icao || "").toUpperCase();
    for (var i = 0; i < data.airports.length; i++) if (data.airports[i].icao === want) return data.airports[i];
    return null;
  }

  function mount(el, data) {
    var examples = ["EGLL", "EGGW", "EGPF", "LTAZ"].map(function (c) { return find(data, c); }).filter(Boolean);
    el.innerHTML = '<div class="acc-controls"><div class="acc-row"><span class="acc-row-label">Airport</span>' +
      '<div class="acc-search"><label class="visually-hidden" for="cov-q">Find an airport</label>' +
      '<input type="search" id="cov-q" class="form-control acc-input" autocomplete="off" role="combobox" ' +
      'aria-autocomplete="list" aria-expanded="false" aria-controls="cov-list" ' +
      'placeholder="Find an airport: ICAO code or name">' +
      '<ul class="acc-suggest" id="cov-list" role="listbox" hidden></ul>' +
      '<p class="acc-nomatch acc-muted" hidden></p></div></div>' +
      (examples.length ? '<div class="acc-row"><span class="acc-row-label">Try</span><div class="acc-row-body">' +
        examples.map(function (a) {
          return '<a class="acc-chip" href="#airport-' + esc(a.icao) + '">' + esc(a.name) + "</a>";
        }).join("") + "</div></div>" : "") +
      "</div>" + '<div class="acc-view" aria-live="polite"></div>';
    var input = el.querySelector("#cov-q");
    var list = el.querySelector("#cov-list");
    var nomatch = el.querySelector(".acc-nomatch");
    var view = el.querySelector(".acc-view");
    var results = [];
    var active = -1;

    function close() {
      list.hidden = true;
      list.innerHTML = "";
      input.setAttribute("aria-expanded", "false");
      active = -1;
    }
    function show(hash, scroll) {
      var m = /^#airport-(.+)$/i.exec(String(hash || ""));
      if (!m) return false;
      var a = find(data, decodeURIComponent(m[1]));
      if (!a) return false;
      view.innerHTML = renderCard(data, a);
      input.value = a.name;
      if (scroll) el.scrollIntoView({ block: "start", behavior: "smooth" });
      return true;
    }
    function go(icao) {
      var hash = "#airport-" + encodeURIComponent(icao);
      close();
      nomatch.hidden = true;
      if (show(hash, false) && window.history && history.replaceState) history.replaceState(null, "", hash);
    }

    input.addEventListener("input", function () {
      results = search(data, input.value, 8);
      if (!input.value.trim()) { close(); nomatch.hidden = true; return; }
      if (!results.length) {
        close();
        nomatch.textContent = "No airport matches “" + input.value.trim() + "”. The research covers the " +
          "European area only, airports with at least 20 movements.";
        nomatch.hidden = false;
        return;
      }
      nomatch.hidden = true;
      list.innerHTML = results.map(function (a, i) {
        return '<li role="option" id="cov-o' + i + '" aria-selected="false" data-i="' + i + '">' +
          '<span class="acc-opt-label">' + esc(a.name) + '</span> <span class="acc-opt-sub">' + esc(a.icao) + " · " +
          (a.kind === "apdf" ? "APDF, measured" : "Network Manager, estimated") + (a.band ? " · " + esc(a.band) : "") +
          "</span></li>";
      }).join("");
      list.hidden = false;
      input.setAttribute("aria-expanded", "true");
      active = -1;
    });
    input.addEventListener("keydown", function (e) {
      var opts = list.querySelectorAll("[role=option]");
      if ((e.key === "ArrowDown" || e.key === "ArrowUp") && opts.length) {
        e.preventDefault();
        active = active < 0 ? (e.key === "ArrowDown" ? 0 : opts.length - 1)
          : (active + (e.key === "ArrowDown" ? 1 : -1) + opts.length) % opts.length;
        opts.forEach(function (o, j) { o.setAttribute("aria-selected", j === active ? "true" : "false"); });
        input.setAttribute("aria-activedescendant", opts[active].id);
      } else if (e.key === "Enter" && results.length && !list.hidden) {
        e.preventDefault();
        go(results[active < 0 ? 0 : active].icao);
      } else if (e.key === "Escape") close();
    });
    list.addEventListener("mousedown", function (e) {
      var li = e.target.closest("[role=option]");
      if (!li) return;
      e.preventDefault();
      go(results[Number(li.getAttribute("data-i"))].icao);
    });
    input.addEventListener("blur", function () { setTimeout(close, 150); });
    window.addEventListener("hashchange", function () { show(location.hash, true); });
    show(location.hash, true);
  }

  var CoverageLookup = { renderCard: renderCard, search: search, find: find, fmtDur: fmtDur, fmtShare: fmtShare };
  if (typeof module !== "undefined") module.exports = CoverageLookup;
  else {
    var start = function () {
      var el = document.getElementById("cov-lookup");
      var src = document.getElementById("cov-data");
      if (!el || !src) return;
      mount(el, JSON.parse(src.textContent));
    };
    if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
    else start();
  }
})();
