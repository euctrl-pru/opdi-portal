# Publishing checklist

What has to be supplied, decided and checked before the branch
`feature/new-topics` is merged into `main` and the site is published. The
render steps themselves are in `README.md`, section "Rendering and
publishing".

## 1. Values to supply

All in `R/portal_config.R`, block `access` unless stated otherwise. An empty
address is shown on the pages as "to be announced", so the site can be
published before every value is known.

- [ ] **Trino catalog and schema names.** `trino_catalog` and `trino_schema`
  hold the placeholders `minio` and `opdi`, copied from the pipeline's table
  definitions. Set the real names, then set `trino_names_final = TRUE` (the
  Access page stops calling them placeholders). In the `opdi` repository, the
  table definitions are written again with the same names by
  `python -m opdi.sql.render --catalog <catalog> --schema <schema>`.
- [ ] **Trino file browser address**: `browser_url`.
- [ ] **Public download address** of the published folder (the folder that
  holds `flight_list/` and `flight_events/`): `download_url`. The reader in
  the `opdi` package has its own placeholder default
  (`PUBLISHED_BASE_URL` in `src/opdi/published.py`); set it to the same
  address there.
- [ ] **OpenSky access page.** `opensky_access_url` points at
  `https://opensky-network.org/data/impala`, the page this site already cited
  for access to the OpenSky historical database. Confirm with the OpenSky
  Network that it is the right page for access to the Trino instance that
  holds the OPDI tables.

## 2. Facts to confirm

- [ ] **2026 PRC Data Challenge.** Compare the 2026 card on
  `content/data-challenges.qmd` and the `dc2026` entry in
  `R/portal_config.R` with the live pages at
  `https://ansperformance.eu/study/data-challenge/dc2026/` and the GitHub
  organisation `prc-data-challenge-2026`: the task, the dates (1 September to
  14 October 2026), the ten airports, 4,167,797 movements, the metric, the
  three winning teams and their scores, the presentation at the 14th OpenSky
  Symposium (Madrid, 29-30 October 2026) and the planned data paper (first
  quarter of 2027). The team, country and submission totals of 2026 are left
  out because they were not published; add them when they are, and change
  `totals_label` from "2024-2025".
- [ ] **2024 PRC Data Challenge totals.** `content/data-challenges.qmd`,
  line 124, says "around 550 submissions; 43 teams from 22 countries reached
  the final phase". The same values are in `R/portal_config.R`, lines 202-207
  (`finalists = 43`, `countries = 22`, `submissions = "~550"`), and feed the
  totals boxes at the top of the page. No official page was found that states
  them. Confirm them with the challenge organisers or correct them.
- [ ] **2025 PRC Data Challenge, 2nd and 3rd place.** The affiliations in the
  winners table of `content/data-challenges.qmd`, line 105 (jubilant-vase:
  Sapienza / ENSAI, FR) and line 106 (outspoken-tornado: Euranova, BE), were
  on the page before this work and have not been checked again. Confirm them
  on the team pages linked from that table.
- [ ] **The OPDI software is public.** The Access page tells readers to
  install the reader with
  `pip install "opdi[reader] @ git+https://github.com/euctrl-pru/opdi"`, and
  the Resources page points at the `airflow/` folder of that repository. Both
  need the industrialisation work merged into the default branch of
  `euctrl-pru/opdi` first.
- [ ] **API reference.** Resources links to `https://euctrl-pru.github.io/OPDI/`.
  Check that it is online and describes the current package.
- [ ] **Release v0.0.2 downloads.** Open a few of the links on
  `content/data/releases.qmd` (section "Release v0.0.2": first and last
  month, first and last ten-day file) to confirm the files are still served.
- [ ] **Last ten-day file of release v0.0.2.** The download loop in the
  section "Release v0.0.2" of `content/data/releases.qmd` generates the ten-day file names from
  `coverage` in `R/portal_config.R`. Check that the last file it generates,
  the one ending after 2026-09-30, exists on the server.

- [ ] **Sources of the algorithm pages.** Confirm the attributions under
  "Based on" that the repositories do not document in full: the A-CDM
  milestone numbers (no manual is cited), HexAeroPy as the origin of the
  airport layout grid, and ICAO Doc 8168 for the holding thresholds.
- [ ] **Accuracy tables.** The Data quality pages, the figures
  of the algorithm pages and the labels on the Algorithms overview come from
  `assets/accuracy/` (10, 14 and 17 June 2026). When those files are staged
  again, run `python tools/gen_accuracy_tables.py` and
  `python tools/gen_item_figures.py`, then read the prose of
  `content/accuracy/airports.qmd` ("Patterns") again: it names airports.
- [ ] **Airports named on the accuracy pages.** Read these statements of
  `content/accuracy/airports.qmd` again when the tables are staged again:
  (1) ten of the 100 busiest European airports (`LGIR`, `LIRN`, `LICC`,
  `LATI`, `LTAC`, `LTBJ`, `GCTS`, `LEBB`, `LGKR`, `LUKK`) have no take-off or
  landing time on any of the three days, because the OpenSky data hold no
  reports near the ground there; (2) at `ENBR`, `ENZV` and `ENVA` the airport
  records hold the placeholder runway `01`, so the runway has no reference;
  (3) at `LMML` the runway and the take-off time of the records disagree with
  the aircraft's own track for most of the day.

## 3. Decisions

- [ ] **When to switch the current release.** `current_release` stays
  `"v0.0.2"` until the files of release v2.0.0 have been produced for the
  first period (from 1 January 2025) and can be reached. Then set
  `current_release = "v2.0.0"`, `release_coverage$end`, `release_date` and
  `release_counts$flights`, render, and look at the pages listed in
  `README.md`, "Switching the current release".
- [ ] **Community page.** It stays hidden until every person and
  organisation shown on `content/community.qmd` has agreed to be listed.
  `tools/README.md`, "The community page", lists the edits that show it again,
  including removing `"!content/community.qmd"` from `project: render:` in
  `_quarto.yml`.
- [ ] **Old community page in `_site/`.** The page is excluded from rendering,
  but an earlier render left `_site/content/community.html` and its entry in
  `_site/search.json`. The search entry goes away at the next full render; if
  `_site/content/community.html` is still there after rendering, delete it.

## 4. Render and check

- [ ] `python tools/gen_data_dictionary.py --opdi ../opdi/src --check` reports
  no difference (run it without `--check` if the pipeline's columns changed).
- [ ] `python tools/gen_accuracy_tables.py --check` and
  `python tools/gen_item_figures.py --check` report nothing out of date.
- [ ] `python tools/check_site.py` reports `OK`.
- [ ] `python tools/check_site.py --list-types --opdi ../opdi/src` lists the
  same event types as the Data dictionary.
- [ ] `python tools/check_papers_index.py` reports `OK`.
- [ ] `python -m pytest tools/tests` passes.
- [ ] `node --test tools/tests/*.test.mjs` passes.
- [ ] `quarto render` finishes without error.
- [ ] The pages listed in `README.md`, "What to look at after rendering",
  have been looked at in a browser, at full width and on a phone.
- [ ] The old addresses open the right page: `/data.html`,
  `/content/data.html`, `/flight-list-data.html`, `/flight-event-data.html`,
  `/measurement-data.html`, `/methodology.html`, `/concepts.html`,
  `/content/accuracy/europe.html`, `/content/accuracy/world.html`,
  `/content/data/limitations.html`, `/content/data/v0.0.2.html`,
  `/content/algorithms/plausibility-checks.html`,
  `/content/methods/plausibility-checks.html`, `/content/limitations.html`,
  `/content/data-preview.html`, `/content/data/preview.html`, `/content/sensors.html` and
  `/content/sensors-*.html`.

## 5. Merge

- [ ] Commit the rendered `_site/` on `feature/new-topics`.
- [ ] Merge `feature/new-topics` into `main` as described in `README.md`,
  "Merging", and push.
- [ ] Open `https://www.opdi.aero` and follow the sidebar once from top to
  bottom.
