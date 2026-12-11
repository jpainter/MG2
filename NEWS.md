# MG2 0.2.1

Resubmission to CRAN, answering the review of 0.2.0.

* **`mg2_demo_setup()` / `mg2_pdrlao_setup()` no longer have a default folder.**
  With `dir = NULL` they still ask for one interactively (folder picker or
  console prompt), but no longer offer `~/mg2_demo` and no longer fall back to
  it on an empty answer. In a non-interactive session `dir` is now required.
* **`tsmodels()`: `.set.seed = TRUE` replaced by `seed = NULL`.** The function
  no longer seeds the random-number generator unless you pass a seed; when you
  do, your session's random-number state is restored afterwards. The app passes
  `seed = 1432`, so its results are unchanged.
* **`mostFrequentReportingOUs()` and `mable_data()` lose their `testing`
  argument**, which saved debugging files to the working directory.
* `outlier_summary_values()` / `outlier.summary.tibble()` no longer change
  `options(warn)`; the expected warnings from `min()`/`max()` on empty groups are
  suppressed locally instead.
* **Smaller package** (source tarball 4.99 MB -> 3.71 MB). The all-levels Sierra
  Leone demo dataset (`mg2_demo_alllevels`) is no longer bundled:
  `mg2_demo_setup()` downloads it on first use from the `demo-data` GitHub release
  (new `all_levels =` and `cache_dir =` arguments; `all_levels = FALSE` works
  offline). The vignettes' `metadata_demo.rds` is filtered to the demo's 18 data
  elements, bundled data files are recompressed, and vignette figures are smaller.

# MG2 0.2.0

* **Bug fixes found by the CRAN code check:**
  * `MG2::mg2_demo_setup()` failed with "object 'mg2_demo_formula' not found" unless
    MG2 was attached with `library(MG2)`.
  * `api_data()` outside the app failed with "could not find function handlers"
    unless `progressr` happened to be attached. `progressr` is now optional (a text
    progress bar when installed). The `shinyApp = TRUE, parallel = TRUE` path no
    longer calls a progress object that was never created.
  * `selectedData(level = )` with anything other than `"leaf"` referred to Shiny's
    `input` and an undefined table; it now accepts a level name from `levelNames` or
    a level number.
* **Quieter functions** — console output from exported functions now follows each
  function's existing switch (`api_data(print = )`, `build_combined_dataset(verbose = )`,
  `tsmodels(msg = )`, `mad_outliers()` / `seasonal_outliers(progress = )`). Problems
  that used to be printed — a failed combine step, Prophet falling back to the base
  models — are now warnings.
* **Unused code removed** — 38 functions that nothing in the package, app, vignettes
  or tests could reach (the superseded evaluation pipeline `impact_fit()` /
  `pre_impact_fit()` / `trendData()` and its helpers, the `manage_clusters()` dev
  gadget, `dqa_mase()` aliases) moved to `dev/unused_R/` in the source repository.

* **Fewer required packages** — MG2 now requires 31 packages instead of 42.
  `terra` (Climate tab), `googledrive` (Google Drive storage) and `ggiraph` (hover
  maps on the Climate tab) are optional: install them to use those features. Without
  `ggiraph` the multi-year and anomaly maps are drawn as static plots. `assertthat`,
  `data.tree`, `stringi` and `tictoc` are no longer used; `ous_tree()` is rewritten in
  base R (same output, ~15x faster).

* **Smaller exported API** (breaking) — 96 functions that only the Shiny app uses are no
  longer exported (the workspace `ws_*()` layer, Google OAuth, the Output tab's DHIS2
  writers, AI-chat prompt builders, evaluation-model internals, chart helpers, and the
  `dqa_mase()` / `dqa_mase_plot()` aliases — use `dqa_swape()` / `dqa_swape_plot()`).
  67 functions remain exported: the standalone workflow from login and download through
  DQA, reporting, outliers, burden, climate and combine. Internal functions are still
  reachable as `MG2:::name()`.
* **The app no longer writes to the global environment** — widget code is evaluated in a
  private environment instead of being sourced into `.GlobalEnv`, and the app now works
  whether or not MG2 is attached.

* **PDR Lao demo data is now downloaded, not bundled** (breaking) — the
  `mg2_pdrlao_meta` and `mg2_pdrlao_processed` datasets are no longer in the package,
  which kept it over CRAN's size limit. `mg2_pdrlao_setup()` downloads them (~3 MB)
  from the `demo-data` GitHub release on first use, checks them, and caches them under
  `tools::R_user_dir("MG2", "cache")`. `mg2_pdrlao_formula` still ships with the package.
* **Settings moved out of the home directory** — directory history and the chosen Drive
  folder are saved under `tools::R_user_dir("MG2", "config")` instead of
  `~/.mg2_config.rds`. The old file is still read, so history carries over.

* **Cloud workspace — Google Drive support** — MG2 can now read and write its data
  directory on Google Drive instead of a local folder. File I/O goes through a new
  `mg2_workspace()` S3 abstraction (`ws_read_*()` / `ws_save_*()` / `ws_list()`), so
  every widget works unchanged against either backend. Connect from the Setup tab; the
  chosen Drive folder is remembered across sessions.
* **Google sign-in without console prompts** — authentication uses a browser redirect
  flow: a link sends you to Google, Google returns you to the app, and the token is held
  in your session only and never written to disk. This replaces
  `googledrive::drive_auth()`, whose default flow assumes the R process and the browser
  are on the same machine and breaks on hosted deployments.
* **Load data from shared links** — paste Google Drive, Google Sheets, Dropbox or
  OneDrive share URLs on the Login tab to load a dataset, formula and metadata without
  a local copy. Read-only and single-session.
* **Output tab (dev preview)** — write MG2 results back to a DHIS2 instance. Spins up a
  local instance matching the source version via `d2 cluster up`, then imports org units,
  the data elements inferred from the loaded formula, and four MG2 output elements
  (`MG2trendEst`, `MG2adjEstim`, `MG2forecast`, `MG2wpeEffct`). Writing model output
  (Step 4) is still a placeholder.
* **`manage_clusters()`** — new Shiny gadget for managing local DHIS2 `d2` clusters
  (create, start/stop, restore from a SQL dump, destroy), with version matching against
  a live source instance.

* **Champion selection as functions** — `facility_reports()` (which facility-periods count
  as reported under a reporting rule; `mostFrequentReportingOUs()` now uses it),
  `reports_by_period()` and `reports_by_year()` (the reporting page's two charts),
  `aggregate_champions()` (champion totals per modelling unit and period, censored values
  dropped) and `outlier_summary_values()` (the numbers behind `outlier.summary.tibble()`).
  The mg2-dqa service for Chap calls these instead of copying the method.

## Fixes

* **Reporting charts counted reports differently from champion selection** — the
  facilities-per-month and months-per-year charts counted a period as reported when any
  selected category had a row, whatever the reporting rule, and included rows with a
  missing value. They now use `facility_reports()`, the same definition
  `mostFrequentReportingOUs()` applies, so under `all_categories` and `all_elements` the
  charts show fewer reports than before and match the champions drawn on them.

* **DQA reporting map was always blank** — `geoFeatures$level` arrives as character
  (`geojsonsf` stringifies GeoJSON properties), and using it as a numeric index silently
  produced `NA`, aborting the reactive with no error message. `level` is now normalised
  to integer when metadata is read, and the map reports *why* it cannot draw instead of
  rendering an empty panel. The year slider, which shares that reactive, was affected too.
* **Champion facilities were not red on the Reporting map** — marker colours were passed
  as R palette names (`"red4"`, `"grey20"`), which are not valid CSS, so the browser fell
  back to black. Cluster bubbles were unaffected, which is why only the individual points
  looked wrong.
* **Posterior Distribution of Change chart was half-height** — the WPE histogram was the
  one chart not given an explicit height, so it stayed at the module's fixed 400 px
  default. It now scales with the window like the Time-Series chart.
* **Champion selection with a single final period** — `mostFrequentReportingOUs()` no
  longer errors when the evaluation window collapses (a caller subtracting one month from
  `endingMonth` could push it before `startingMonth`).
* **Out-of-memory on large datasets** — the Reporting element-category builder was handed
  the entire dataset when it only needed unique `(data, data.id)` pairs.
* **Outlier scan save used the wrong writer** — results were serialised with `saveRDS()`
  under a `.qs` filename; they now go through the format-aware writer.
* **Silent blank charts on other tabs** — several reactives called tab-guarded reactives
  directly (`reportingSelectedOUs()`, `caption.text()`), aborting with no message when
  viewed from a different tab.
# MG2 0.1.9

* **DQA: Active/Inactive Facility tab** — new "Facilities" top-level tab within DQA shows
  a stacked horizontal bar chart (% active vs inactive per district) and a summary table.
  A facility is "active" if it reported at least one non-zero value anywhere in the dataset.
* **DQA: Facility Reporting Heatmap** — new sub-tab under Reporting shows a per-district
  facility × month grid; blue = reported, grey = no report. District dropdown keeps the plot
  readable regardless of facility count; height scales automatically to the number of facilities.
* **DQA: Reporting Map now works with demo data** — Sierra Leone district polygons
  (`mg2_demo_geo`, sourced from GADM) are shipped with the package and injected into the demo
  metadata at setup time, so the DQA map and Climate map render without a live DHIS2 connection.
* **DQA: Reporting map no longer blocked by missing geo** — `dqa_region_reporting()` no longer
  requires `geoFeatures()` to compute the reporting aggregation; the map renderer guards geometry
  separately, so the reporting table is available even when polygons are absent.
* **Combine: negative-value clipping** — `execute_ratio_step()` clips negative derived values
  to 0 and emits a warning with the count; prevents impossible values propagating downstream.
* **Burden Estimate UX** — "Run Estimates" button and progress log moved into the Model tab
  (no longer visible while browsing Data); "Years to include" replaced with inline checkboxes
  (all years pre-checked, easy to deselect individual years); fixed blank Results table and Map
  for single-category runs where no "Total" row is added.

# MG2 0.1.8

* **Climate tab** — new CHIRPS rainfall module: download, extract, and map monthly rainfall
  for any DHIS2 org unit hierarchy. Downloads only the bounding box region (~3–5 MB for Africa;
  auto-selects Africa vs global). Two-level cache (TIF + extracted sf) means repeat runs are instant.
  Outputs: faceted choropleth, interactive leaflet, bar chart, statistics table, CSV/Excel download.
* **Climate: multi-year and anomaly modes** — year-range selector runs multiple years sequentially;
  Anomaly tab shows diverging RdBu choropleth (mm deviation or z-score vs multi-year mean).
* **Climate: rainfall covariate export** — after every run, writes `rainfall_{year}_lvl{level}.rds`
  to the data directory for use as a covariate in Evaluation models.
* **Climate overlay in Evaluation** — sidebar toggle adds rainfall bars to forecast charts when
  rainfall files are present in the data directory; national average fallback when district join fails.
* **Burden Estimate tab (dev preview)** — new tab for burden estimation: Method A (champion
  multiple), B (attendance-based), C1/C2/CA (linear/ARIMA/cascade imputation), D (care-seeking
  adjustment), E (Thwing et al. adjusted incidence). Results by region, year, and category.
* **QS serialization** — `qs2` replaces FST as the default file format (`mg2_data_ext()` returns
  `"qs"`); `save_file()` / `read_file()` support `.qs`, `.rds`, and legacy `.fst`. QS preserves
  all R classes (including `yearmonth`) without post-read fixup; FST had persistent class-stripping bugs.
* **Evaluation: per-region model fits** — when stratified, each region gets its own model fit and
  faceted chart; adaptive x-axis breaks; default champion pre-selected.
* **Reporting: sub-tabs** — Summary split into Reports Received and Total Value Reported sub-tabs;
  element selector reordered (primary elements first).
* **Outliers: Facilities tab** — champions and non-champions listed with filter; alert banner when
  no champion is found.
* **DQA: SWAPE metric** — MASE tab replaced with SWAPE (Symmetric Weighted Absolute Percentage
  Error) for a more interpretable model fit score.
* **DQA: Consistency speedup** — pre-aggregate + filter before wide pivot; large datasets no longer
  stall the browser.
* **Metadata: DT export buttons** — Copy/Print/Download buttons added to all metadata tables;
  large tables use server-side paging for fast rendering.
* **Regions: Level 6 support** — Level 6 `selectInput` cascades from Level 5; all downstream
  widgets (DQA, Reporting, Outliers, Evaluation) filter and display level-6 selections.
* **PDR Lao demo data** — `mg2_pdrlao_*` datasets (82 elements, ~57 months) and
  `mg2_pdrlao_setup()` added; Login tab has dual demo buttons (Sierra Leone / PDR Lao).
* **Deploy: Connect Cloud** — `deploy/app.R` auto-detects OS for PPM binary URL; installs
  `qs2`, `future.apply`, `feasts`, `ggtime` from PPM; SHA-based reinstall check means no
  version bumps are needed to trigger redeployment.

# MG2 0.1.7

* **Evaluation: adaptive x-axis** — breaks chosen automatically based on series length; avoids
  label crowding for long time series.
* **Evaluation: default Champion** — Champion facility pre-selected when Evaluation tab opens,
  matching the most common workflow.
* **UX guided workflow** — blue step-hint bars on Metadata and Regions tabs point to the next
  step; empty-state banners on DQA and Reporting when no data is loaded; Welcome page expanded
  with full tab descriptions and dev-tab callouts.
* **Setup: "Browse Metadata" button** — appears once a directory is set, giving one-click
  navigation to the Metadata tab.
* **Demo modal redesign** — two-stage modal (setup → ready); OK button navigates directly to
  Metadata tab.
* **DQA: Reporting Map fixes** — blank map and persistent notification resolved.

# MG2 0.1.6

* **File format: RDS replaces FST** — default serialization switched from FST to uncompressed
  RDS to fix persistent `yearmonth` class-stripping bugs in FST; `read_file()` still reads
  legacy `.fst` files.
* **shinyapps.io deployment** — `deploy/` directory with `app.R` and manifest; demo mode via
  `MG2_DEMO_MODE=1` environment variable; shinyFiles picker replaced with demo-button UI in
  deployed instances.
* **Connect Cloud deployment** — `deploy/app.R` installs MG2 from the GitHub repo at startup;
  SHA-based check avoids reinstalling on every page load.
* **PDR Lao demo** — first version of `mg2_pdrlao_*` demo data added.
* **yearmonth encoding robustness** — `read_file()` detects legacy months-since-epoch encoding
  and converts to current days-since-epoch format; guards added throughout DQA and data widget.

# MG2 0.1.5

* Added **DQA Consistency tab**: evaluates DHIS2 validation rules against formula
  elements per facility × period; shows annual pass-rate chart, per-rule summary
  table with traffic-light colouring, and facility-period drilldown for failed rules
* Added **primary/secondary element roles** to formula management: formula xlsx
  tracks role per element; secondary elements are pre-unchecked in Reporting and
  Outliers tabs with mismatch warning banner
* Formula widget: **Check for Related Elements** button links validation rules to
  formula elements; editable role column in review table; Delete/Rename Formula and
  Rename File buttons with confirmation modals; save no longer requires a row selection
* Map fixes for bslib 0.9.0 + leaflet 2.2.x: removed `addProviderTiles()` calls
  that crashed page JavaScript; maps use `addTiles()` (OpenStreetMap) by default
* Added **About tab** with live environment panel showing R and key package versions,
  and warnings for known compatibility issues (`check_mg2_dependencies()`)
* Reporting widget: element selector split by role; `count.any` auto-enabled when
  secondary elements are present
* Fixed seasonal outlier furrr workers: explicit `globals` list prevents workers
  from attempting to load the MG2 package
* Fixed `api_data()` update-download for processed `.rds` files and character SUM
  coercion

# MG2 0.1.4

* Added **Dataset Combiner** module (Data → Combine tab): build derived datasets
  (e.g. test positivity rate) from existing processed `.rds` files using Include
  and Ratio steps; output is compatible with the full Reporting → Outliers →
  Evaluation pipeline
* Two-phase outlier detection for combined datasets: Phase 1 inherits flags from
  source data; Phase 2 scans combined values directly
* `error_factor()` safety-initialises all 8 flag columns to prevent crashes on
  combined datasets not yet processed through the Outliers tab
* `dataTotal()` detects ratio variables and uses `sum(num)/sum(den)` aggregation
* `outlier.summary.tibble()` handles `missing_numerator` / `missing_denominator` flags
* Reporting widget aggregation handles ratio columns correctly

# MG2 0.1.3

* Fixed incorrect join behavior in `api_data()` when a formula contains a mix
  of default-category and disaggregated data elements. DHIS2 omits
  `categoryOptionCombo` from the API response for elements using the default
  category combo, leaving `NA` after `bind_rows()`. In the mixed case this
  caused default-element rows to never match in the update comparison (NA ≠ NA
  in dplyr joins), so those elements were always re-downloaded unnecessarily.
  Worse, dropping `categoryOptionCombo` from the join entirely would collapse
  disaggregated elements into a many-to-many match. Fix: replace `NA` with the
  sentinel `"default"` in `current.counts`, `current.values`, and `prev.data`
  before any joins, so all element types match correctly.

# MG2 0.1.2

* Fixed crash when downloading more than one year of data: `api_data()` was
  calling `group_by(categoryOptionCombo)` unconditionally, but that column is
  absent when data has no category disaggregation. Now uses `by_cols` (already
  correctly conditional) for the subsequent `group_by` as well.

# MG2 0.1.1

* Exported 22 package functions that were missing `@export` tags and inaccessible
  to installed-package users (`dataPeriod`, `cleanedData`, `mostFrequentReportingOUs`,
  `groupByCols`, `selectedData`, `dataTotal`, `htsFormula`, `htsData`, `trendData`,
  `model_formula`, `tsPreModel`, `tsPreForecast`, `MAPE`, `key.mape`, `tsModel`,
  `tsForecast`, `getForecast`, `key.mpe`, `plotTrends`, `find_lowest_nonnull`,
  `wpe_summary`, `diffHistogram`)
* Renamed `diff.summary()` to `wpe_summary()` to avoid S3 generic conflict with
  base R `diff()`
* Fixed `key.mpe()` call sites with stale argument names
* Formula files and data files now sorted by modification time (most recent first)
* Fixed `devtools::check()` to 0 ERRORs, 0 WARNINGs

# MG2 0.1.0

* Initial package release
* Shiny app with full workflow: Setup, Metadata, Data, DQA, Reporting,
  Outliers, and Evaluation tabs
* Standalone R functions for data quality assessment, outlier detection,
  reporting bias analysis, and time-series forecasting
