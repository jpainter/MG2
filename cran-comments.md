## Resubmission

This is a resubmission (0.2.0 -> 0.2.1). In response to the review:

* **"Please omit the redundant 'set of R functions'".** Removed from the
  Description.

* **"Please always write package names ... in single quotes ... -> 'shiny'".**
  The Description now writes 'shiny' in lower case; 'DHIS2' was already quoted.

* **"Please ensure that your functions do not write by default ... in the
  user's home filespace".** `mg2_demo_setup()` and `mg2_pdrlao_setup()` no
  longer have a default location: with `dir = NULL` they ask the user for a
  folder in interactive sessions and stop with an error in non-interactive
  ones. The `testing` arguments of `mostFrequentReportingOUs()` and
  `mable_data()`, which saved debugging files to the working directory, have
  been removed, along with similar dead debugging code in the Shiny app.
  Examples, vignettes and tests write only to `tempdir()`.

* **"You are setting options(warn=-1) in your function".** Removed from
  `outlier_summary_values()` and `outlier.summary.tibble()`; the expected
  warnings are now caught with `suppressWarnings()` around the specific calls.

* **"Please do not set a seed to a specific number within a function".**
  `tsmodels()` replaces its `.set.seed = TRUE` argument with `seed = NULL`:
  no seed is set unless the user supplies one, and when one is supplied the
  caller's `.Random.seed` is restored on exit.

## Submission

MG2 0.2.0 was a new submission.

MG2 ('Magic Glasses 2') is a 'Shiny' application, with the underlying functions
also usable from scripts, for assessing and analysing routine health data from
'DHIS2' <https://dhis2.org> health information systems: data quality
assessment, outlier detection, adjustment for incomplete reporting, and
time-series evaluation.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes for the reviewer

* **Number of imported packages (31).** MG2 ships a complete 'Shiny'
  application in `inst/shiny/`; roughly half of the imports are the 'Shiny'
  stack the app needs at startup ('shiny', 'bslib', 'DT', 'shinyjs',
  'shinyWidgets', 'shinyFiles', 'shinybusy') and the rest are the data and
  time-series packages every analysis tab uses ('dplyr', 'data.table',
  'tsibble', 'fable', 'fabletools', 'ggplot2', 'sf', ...). Packages needed by
  only one optional feature ('terra', 'googledrive', 'ggiraph', 'ellmer',
  'leaflet', ...) are in Suggests and are checked with `requireNamespace()`
  before use, with an install hint or a static fallback in the app.

* **`\dontrun{}` examples.** Only `loginDHIS2()`, `dhis2_get()` and
  `api_data()` use `\dontrun{}`: they require a live 'DHIS2' server and
  credentials. All other examples run against the bundled demo data and write
  only to `tempdir()`.

* **Internet access.** `mg2_pdrlao_setup()` downloads an optional demo dataset
  (about 3 MB) from the package's GitHub release, as does
  `mg2_demo_setup(all_levels = TRUE)` (about 0.4 MB; its example uses
  `all_levels = FALSE`, which works offline). Its example is in
  `\donttest{}`, caches to `tempdir()`, and catches download failures. Tests
  that contact a third-party server use `skip_on_cran()`. Vignettes do not
  access the internet; code that queries 'DHIS2' is shown with `eval = FALSE`.

* **Files written.** Outside examples and tests, the app stores its settings
  (recently used data folders) under `tools::R_user_dir("MG2", "config")` and
  caches downloads under `tools::R_user_dir("MG2", "cache")`.

* **Console output.** Exported functions print progress only when their
  existing verbosity argument is set (`print`, `verbose`, `msg`, `progress`,
  `.cat`), and report problems with `message()` / `warning()`.

## Test environments

* local macOS (aarch64), R 4.6.2
* Ubuntu 26.04 LTS (x86_64, Docker `rocker/geospatial`), R 4.6.2, `--as-cran --run-donttest`
* win-builder: R-devel (2026-11-14 r90890 ucrt), Windows x86_64
