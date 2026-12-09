# Airport coverage: a snapshot

These files feed `content/accuracy/coverage.qmd` (the page "Airport
coverage"). They are **copied, unchanged**, from the independent EUROCONTROL
Performance Review Commission's research repository; nothing here is
computed by the portal.

| | |
|---|---|
| Source repository | <https://github.com/euctrl-pru/opensky-airport-coverage> |
| Commit copied | `70f54e6fbdaa5ff3e0181f54db7a8c5657af6e09` (2 September 2026, "Merge pull request #14 from euctrl-pru/fix/movements-counts-both-sides") |
| Copied on | 8 December 2026 |
| Folder in the source | `data/` |
| Period | 5, 6 and 7 June 2026 (the repository also holds the same days of 2024 and 2025, not copied) |

## The files

| File here | Same name in the source | What it holds |
|---|---|---|
| `ranking_tier_a_2026.csv` | yes | The 89 **APDF airports** ("Tier A, measured" in the source): airports whose own records (EUROCONTROL APDF data) give off-block, take-off, landing and in-block times. Ranked on `coverage_index`. |
| `ranking_tier_b_2026.csv` | yes | **Every ranked airport** (352): the APDF airports and the 263 **Network Manager airports** ("Tier B, estimated", `t_source = nm_inferred`), whose times come from EUROCONTROL Network Manager data (off-block plus a predicted taxi time). Ranked on `detection_pct`. |
| `airport_stats_2026.csv` | yes | Every column, for every aerodrome with ground-truth flights (807), ranked or not. |
| `_manifest.json` | no | Written when copying: the source commit, and the source's own manifest entries for these files and for the per-flight table they were made from (`flight_offsets_2026.parquet`, not copied). |

The checksums in `_manifest.json` (`sha256_16`, the first 16 hex characters
of the SHA-256) were checked against the copied files when they were copied.
The source manifest records `git_dirty: true` for the step that wrote the
three tables (commit `c76d97e`): the tables were made from that commit with
uncommitted changes.

## How the source made them

1. **Ground truth.** EUROCONTROL APDF airport data and Network Manager flights
   for the three days, extracted from the PRISME warehouse
   (`scripts/fetch_reference.R` in the source).
2. **Per-flight offsets**, on the OpenSky Network's cluster
   (`scripts/run_offsets.py`): OpenSky state vectors of the three days
   (153,407,259 for 2026), inside the bounding box OPDI ingests
   (longitude -25.87 to 49.66, latitude 26.75 to 70.26), cut into tracks with
   the `recommended` (A8) segmentation rule, each ground-truth flight (93,150)
   matched to its track. For each flight: when the track starts and ends
   against the take-off and landing time, and how many position reports fall
   in the taxi-out and taxi-in, in 30-second slices.
3. **Per airport** (`scripts/aggregate.py`): percentiles and shares per
   airport and side; airports with fewer than 20 movements are not ranked.

## The columns the page uses

- `detection_pct`: share of the ground-truth flights with at least one
  position report (seen at all).
- `dep_signal_p50`, `arr_signal_p50`: median share of the position reports a
  taxi-out (taxi-in) should produce, at one every 5 seconds, that were
  received. For a Network Manager airport, `dep_signal_p50` is computed over
  the predicted taxi window and there is no taxi-in.
- `coverage_index` (APDF airports): `detection_pct / 100 × mean(dep_signal_p50,
  arr_signal_p50)`. The page shows it in the source's bands: Excellent ≥ 0.90,
  Good ≥ 0.60, Partial ≥ 0.30, Poor ≥ 0.05, None below.
- For a Network Manager airport the page computes an **estimate** in the same
  bands from the taxi-out alone: `detection_pct / 100 × dep_signal_p50`. This
  is the portal's, not the source's.
- `n_gt`, `name`, `lat`, `lon`, `t_source`.

Every other column is defined in the source's `site/metrics.qmd` and
`src/oac/labels.py`.

## Refreshing

Copy the latest `data/ranking_tier_a_<year>.csv`, `ranking_tier_b_<year>.csv`
and `airport_stats_<year>.csv` from the source, write `_manifest.json` again
with the new commit and the source manifest's entries for them, check the
checksums, and change the file names in `content/accuracy/coverage.qmd`. The
page computes every figure it shows from these files.
