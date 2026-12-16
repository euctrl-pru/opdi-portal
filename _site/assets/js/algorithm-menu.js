// The menu of an OPDI Algorithms page (Flight list, Flight events, Flight
// measurements): the page holds several algorithms, each in a
// <div class="algo-panel" data-algo="<slug>">, and shows one at a time.
//
// The address says which one: <page>.html#<slug> opens an algorithm, and
// <page>.html#<slug>-<section> (or any other id inside it) opens it at that
// section, so every algorithm and section can be linked. Without a hash the
// first algorithm is shown. The table of contents on the right lists the
// sections of the open algorithm only. Without JavaScript every algorithm is
// shown, one after the other, and the menu links are plain anchors.
(function () {
  "use strict";
  var root = document.documentElement;
  var panels = Array.prototype.slice.call(document.querySelectorAll(".algo-panel[data-algo]"));
  if (!panels.length) return;
  var links = Array.prototype.slice.call(document.querySelectorAll(".algo-menu a[data-algo]"));
  root.classList.add("algo-js");

  function panelOf(id) {
    if (!id) return null;
    var el = document.getElementById(id);
    return el ? el.closest(".algo-panel") : null;
  }

  // The table of contents: keep the entry of the open algorithm only.
  function filterToc(slug) {
    var toc = document.getElementById("TOC");
    if (!toc) return;
    var items = toc.querySelectorAll(":scope > ul > li");
    Array.prototype.forEach.call(items, function (li) {
      var a = li.querySelector(":scope > a");
      var target = a ? decodeURIComponent(a.hash.slice(1)) : "";
      var p = panelOf(target);
      li.hidden = !!p && p.getAttribute("data-algo") !== slug;
    });
  }

  function show(panel) {
    var slug = panel.getAttribute("data-algo");
    panels.forEach(function (p) { p.classList.toggle("is-active", p === panel); });
    links.forEach(function (a) {
      if (a.getAttribute("data-algo") === slug) a.setAttribute("aria-current", "true");
      else a.removeAttribute("aria-current");
    });
    filterToc(slug);
    return slug;
  }

  // Open the algorithm the hash names, and scroll to the element when asked.
  function fromHash(scroll) {
    var id = decodeURIComponent(window.location.hash.slice(1));
    var panel = panelOf(id);
    show(panel || panels[0]);
    if (panel && scroll) {
      var el = document.getElementById(id);
      if (el) el.scrollIntoView();
    }
  }

  // A menu choice opens the algorithm under the menu, without scrolling away from it.
  links.forEach(function (a) {
    a.addEventListener("click", function (e) {
      var slug = a.getAttribute("data-algo");
      var panel = panels.filter(function (p) { return p.getAttribute("data-algo") === slug; })[0];
      if (!panel) return;
      e.preventDefault();
      if (window.location.hash.slice(1) !== slug) history.pushState(null, "", "#" + slug);
      show(panel);
    });
  });

  window.addEventListener("hashchange", function () { fromHash(true); });
  window.addEventListener("popstate", function () { fromHash(false); });
  fromHash(true);
})();
