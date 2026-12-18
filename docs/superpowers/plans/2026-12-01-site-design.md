# OPDI Portal Visual Design Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Remove the top navbar and give the portal a calm, consistent look built from the OPDI logo, without generic "AI" styling.

**Architecture:** One SCSS theme layer on top of Quarto's `cosmo` theme (`assets/css/opdi.scss`) holds every colour, font and spacing decision. Pages and R code use a few named classes from it instead of inline styles. The home page and the two pages with figure tiles share one small R helper that writes plain HTML figures, replacing the large `bslib::value_box` tiles.

**Tech Stack:** Quarto 1.7 (theme `cosmo` + custom SCSS), R (bslib/htmltools already in use), IBM Plex Sans and IBM Plex Mono from Google Fonts, headless Chrome for screenshots.

**Spec:** The user's request of 2026-12-01: *"Can you remove the header menu on top? Also investigate how to make the website nicer and more graphically beautiful. Don't do slop AI things."* On reviewing this plan: *"it should be clean and professional"*, which is the test for every choice below. The findings below come from screenshots of the current site (home, take-off-landing, sensors, home at 400 px).

## What the current site gets wrong (findings)

1. **Navbar.** A dark bar with the EUROCONTROL logo (its text cut off: "SUPPOR EUROPE AVIATIO"), a truncated title and seven ansperformance.eu menus. It is the only place with site search.
2. **No palette.** Cosmo's default link blue (#2780e3) and pink-purple inline code sit next to a hard-coded #003399. Pillar colours (#00857c teal, #c35a00 orange) are filled into big tiles. None of these colours comes from the OPDI logo (navy #00376F, sky #4B98D0).
3. **Home page.** Four "pillar cards" with a coloured left border, a tinted background and a hover shadow. Each holds two saturated `value_box` tiles with oversized outline icons, plus a row of mismatched buttons (one filled, the rest outlined). This is the generic dashboard-template look the user wants gone.
4. **Phone (400 px).** The home page overflows sideways: the text is cut on the right, and the value boxes render as empty space.
5. **Sensors map.** The basemap (`providers$CartoDB.Positron` in `content/sensors.qmd:150`) draws "API KEY REQUIRED" watermarks over the map.
6. **Cards elsewhere.** Member, publication, project and challenge cards each have their own border, radius and hover shadow (`assets/css/styles.css`).
7. **Long reference pages** (algorithms, dictionary, limitations) read well already. They need only quieter headings, a set line length and calmer inline code, not a redesign.

## Design rules (binding for every task)

The look is that of a technical reference published by a public body: clear type, one brand colour, quiet structure. Concretely:

- **Colour:** navy `#00376F` is the brand and link colour, and sky `#4B98D0` the only accent; the rest is neutral greys. Pillar colours stay only as small identifiers (a short rule or a label), never as filled tiles. Teal becomes `#0F766E` and orange `#B45309`, which keep 4.5:1 contrast on white.
- **No** gradients, glassmorphism, drop shadows, hover lift, emoji, coloured left-border cards, oversized decorative icons, "pill" overload or rounded-everything. The corner radius is 4 px at most.
- **Figures** are shown as numbers: a large tabular figure, a small label under it and a thin rule between figures (statistical-yearbook style). No icon tiles.
- **Type:** IBM Plex Sans for text and headings, IBM Plex Mono for code. The body is 17 px with line-height 1.6 and a line length of at most 72 characters. Headings use weight 600, not 700.
- **Buttons:** one primary style (navy fill, used for at most one action per block); every other action is a text link with "→".
- **Tables:** tabular numbers, header row in small caps on a single 1 px rule, no zebra fill.
- **Content stays unchanged:** this plan changes the look, not the wording or the facts, apart from the navbar links moving to the footer.

## Global Constraints

- The `python3 tools/check_site.py` check prints `OK`. Run also `uvx pytest tools/tests -q` and `node --test tools/tests/*.test.mjs`, then a full `quarto render`, which must succeed.
- No new R or Python package. Google Fonts and the existing cdnjs Font Awesome are allowed; drop Font Awesome if nothing uses it after Task 1.
- The accuracy widget (`assets/css/accuracy-lookup.css`) adopts the tokens from Task 2 and keeps its behaviour. Its node tests must still pass.
- Commits use short subjects, with **no Co-Authored-By trailer and no "Generated with" line**. Never stage `_site/`.
- **Visual check** for every task that changes the look: render, serve `_site` over HTTP, and take headless Chrome screenshots at 1300 px and 400 px of `index.html`, `content/data/index.html`, `content/algorithms/take-off-landing.html`, `content/accuracy/airports.html`, `content/sensors.html`, `content/data-challenges.html` and `content/resources.html`. Save them in `.superpowers/sdd/2026-12-01-site-design/screens/<task>/` and look at each one. At 400 px no page may scroll sideways; measure `document.documentElement.scrollWidth <= 400` through Chrome's DevTools protocol, or by a script on a temporary copy of the page.

## Review Focus

1. **Search disappears with the navbar.** A reader must still be able to search: the sidebar search box (Quarto `sidebar: search: true`) must work on desktop and phone. Owned by Task 1.
2. **The phone menu.** Without a navbar, Quarto shows a slim top strip with the sidebar toggle on phones; it must open the sidebar, and the OPDI logo must appear somewhere on phone. Owned by Task 1.
3. **The EUROCONTROL / PRC attribution and the ansperformance.eu links** must not vanish. They move to the page footer. Owned by Task 1.
4. **Contrast.** Every text colour on its background must reach WCAG AA (4.5:1), labels on tinted backgrounds included. Owned by Task 2 (contrast check of the tokens).
5. **R-generated figures when a value is missing** (`rel$value_or_tba`, the sensor cache falling back to config) must still render as "TBA", not as an empty box. Owned by Task 3.

---

### Task 1: Remove the navbar; search, phone menu and footer take its jobs

**Files:** `_quarto.yml`.

- [ ] **Step 1:** Delete the whole `website: navbar:` block and the `.navbar-logo` CSS in `include-in-header`.
- [ ] **Step 2:** In `website: sidebar:`, add `search: true` and `style: docked`. Keep `logo`, `logo-alt` and `logo-href`.
- [ ] **Step 3:** Add `website: page-footer:`:
  - `left`: "OPDI is an initiative of the [Performance Review Commission](https://ansperformance.eu/about/prc/), supported by [EUROCONTROL](https://www.eurocontrol.int/)." plus the EUROCONTROL logo (`assets/logos/eurocontrol-standard-rgb.png`) at 28 px height.
  - `right`: links to [ansperformance.eu](https://ansperformance.eu/), [Disclaimer](https://ansperformance.eu/about/disclaimer/) and [Release notes](https://ansperformance.eu/post/).
  - The other navbar menus (performance areas, stakeholder views, reference) are ansperformance.eu's own navigation and are not carried over. The footer's ansperformance.eu link leads to them.
- [ ] **Step 4:** If no page uses Font Awesome classes (`grep -rn "fa-\|fas " content index.qmd assets`), remove its `<link>`.
- [ ] **Step 5: Verify.** Run the Global Constraints checks.
  - Desktop: the search box in the sidebar finds "holding".
  - Phone: the top strip opens the sidebar, and the logo shows in it (if Quarto hides the sidebar logo below `lg`, add CSS in Task 2 to show it in the collapsed menu).
  - The footer shows the attribution on every page.
  - Take the screenshots.
- [ ] **Step 6: Commit** with the subject `site: no top navbar; search in the sidebar, attribution in the footer`.

### Task 2: Theme layer from the logo

**Files:**
- Create: `assets/css/opdi.scss`
- Modify: `_quarto.yml` (`theme: [cosmo, assets/css/opdi.scss]`; the Google Fonts `<link>` for IBM Plex Sans 400/500/600 and IBM Plex Mono 400 in `include-in-header`, with `display=swap`), `assets/css/styles.css` (remove the rules the theme now covers), `assets/css/accuracy-lookup.css` (use the theme's CSS variables)

**Interfaces:**
- Produces:
  - SCSS defaults: `$primary: #00376F`, `$link-color: $primary`, `$code-color: #1f2937` with a `#f3f5f8` background, `$font-family-sans-serif: "IBM Plex Sans", system-ui, sans-serif`, `$font-family-monospace: "IBM Plex Mono", ui-monospace, monospace`, `$border-radius: 4px`.
  - CSS custom properties on `:root`: `--opdi-navy: #00376F`, `--opdi-sky: #4B98D0`, `--opdi-teal: #0F766E`, `--opdi-amber: #B45309`, `--opdi-ink: #1f2937`, `--opdi-muted: #5b6573`, `--opdi-rule: #d9dee5`, `--opdi-tint: #f5f7fa`.
  - Classes for later tasks:
    - `.opdi-figures`: a row of figures that wraps on phones;
    - `.opdi-figure` containing `.opdi-figure-value` and `.opdi-figure-label`;
    - `.opdi-section-data`, `.opdi-section-challenges`, `.opdi-section-sensors`, `.opdi-section-resources`: each sets `--accent` to its pillar colour, used only for a 3 px top rule and the section label;
    - `.opdi-actions`: one primary button, then text links.
- [ ] **Step 1: Contrast check.** Write `tools/tests/test_design_tokens.py`. It parses the `--opdi-*` values from `assets/css/opdi.scss` and asserts a WCAG contrast of at least 4.5 against white for navy, teal, amber, ink and muted, and at least 3.0 for sky (used only for non-text marks). Run it: it fails while the file does not exist.
- [ ] **Step 2: Write the theme** under the Design rules:
  - body 17 px / 1.6, with `main` text at `max-width: 72ch`;
  - headings weight 600 in navy-ink;
  - h2 with a 1 px rule;
  - inline code calm, not pink;
  - tables with tabular numbers, a small-caps header and a single rule;
  - callouts quiet, with the brand accent;
  - the sidebar's active item in navy weight 500;
  - the footer small, in muted text.
- [ ] **Step 3:** Remove the replaced rules from `styles.css`: `.bslib-value-box` and the hover shadows on cards. Keep the card structure for now; Task 4 restyles it. Point `accuracy-lookup.css` colours at the `--opdi-*` variables.
- [ ] **Step 4: Verify** (Global Constraints + screenshots). The long reference pages must look calmer and otherwise unchanged.
- [ ] **Step 5: Commit** with the subject `theme: palette and type from the OPDI logo`.

### Task 3: Home page and figure rows

**Files:**
- Create: `R/figures.R`
- Modify: `index.qmd`, `content/sensors.qmd`, `content/data-challenges.qmd` (every `bslib::value_box`)

**Interfaces:**
- Produces: `opdi_figures(...)` in `R/figures.R`. It takes named values (label = value) and returns `htmltools::div(class = "opdi-figures", ...)`, with one `.opdi-figure` per value. A `NULL`, `NA` or `""` value renders as "TBA".
- [ ] **Step 1: Failing test.** In `tools/tests/test_figures.R`, run with `Rscript tools/tests/test_figures.R`, which exits non-zero on failure:
  - `opdi_figures(Flights = "+79M", Period = "01/2022 – 09/2026")` renders HTML containing two `opdi-figure` blocks and the labels in order;
  - `opdi_figures(Sensors = NA)` contains `TBA`.

  Add the command to `tools/README.md` "Tests" and to `PUBLISHING_CHECKLIST.md`.
- [ ] **Step 2: Implement** `opdi_figures`.
- [ ] **Step 3: Rebuild the home page layout.** Keep all text as it is. Lay it out as:
  - a short lead (the existing first paragraph) set at 20 px;
  - one `opdi_figures` row under it with the headline numbers: flights, period, sensors and challenge editions, reusing the existing R values;
  - then the four pillars as plain sections (`.opdi-section-*`), each with its h3, its one-sentence description, its own figures (the existing ones, through `opdi_figures`) and an `.opdi-actions` row. The primary button is the first existing button; the others become text links.
  - Remove the `pillar-card` wrappers and the inline `style=` attributes.
- [ ] **Step 4:** Replace the value boxes on sensors.qmd and data-challenges.qmd with `opdi_figures`. Use the same values and labels.
- [ ] **Step 5: Verify.** Run the Global Constraints checks and take the screenshots. At 400 px the home page must not overflow, and the figures must wrap two per row.
- [ ] **Step 6: Commit** with the subject `home: figures as numbers, pillars as plain sections`.

### Task 4: Cards and the sensors map

**Files:** `assets/css/styles.css`, `content/sensors.qmd:150`, and the pages that use `.member-card`, `.publication-card`, `.project-card` and `.challenge-card` (`grep -rln` for each; markup changes only if a class must change).

- [ ] **Step 1: One card style for all four kinds.**
  - Look: a 1 px `--opdi-rule` border, 4 px radius, white background, no shadow, no hover effect, 1.25 rem padding.
  - The small labels (`.pill*`) become plain small-caps text in `--opdi-muted`, separated by "·".
  - "Upcoming" challenge cards use a dashed border instead of a tint.
- [ ] **Step 2: Sensors basemap.**
  - Replace `providers$CartoDB.Positron` with a provider that needs no key and shows no watermark. Check `providers$Esri.WorldGrayCanvas` first, then `providers$OpenStreetMap.Mapnik` with a 0.6 opacity tile layer.
  - Render, then confirm in a screenshot that the map has no watermark. Keep the attribution.
- [ ] **Step 3: Verify** (Global Constraints + screenshots of resources, data-challenges, about, sensors).
- [ ] **Step 4: Commit** with the subject `cards and map: one quiet card style, a basemap without a key`.
