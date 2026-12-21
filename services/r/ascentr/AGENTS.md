# Project notes for AI assistants

## Layout
- This file covers the R package `ascentr` (`services/r/ascentr/` in the monorepo): R code in `R/`, tests in `tests/testthat/`, shipped data in `inst/`.
- The renv project library is at `services/r/renv/`, one level above the package. Install packages with `renv::install()`.
- Paths below are relative to the repo root, where the R session's working directory is.

## Testing
- Run tests with `devtools::load_all("services/r/ascentr")` then `testthat::test_dir("services/r/ascentr/tests/testthat")`.
- Coverage: `covr::package_coverage("services/r/ascentr")`. History: 18.7% baseline, 27.7% after the first tests, 35.8% after the ACSM L2/L3 tests, 51.5% after the ACSM DB-mocking tests, 64.4% after the xact/smps DB-mocking tests. To list uncovered lines, wrap in `withr::with_dir("services/r/ascentr", covr::zero_coverage(cov))`; paths are package-relative.
- The shell has no Python; use the edit tool or `sed` for scripted edits.
- Test fixtures live in `helper-*.R` files (`helper-ae33_l2.R`, `helper-xact_l2.R`, `helper-smps_l2.R`, `helper-acsm_l2.R`). Follow that pattern for new L2 tests: write fixture CSVs to `withr::local_tempdir()`, call the `*_from_files()` function.
- No real database is available in tests. RSQLite cannot run the package's queries (they rely on Postgres semantics: `CAST(... AS DATE)`, schema-qualified `schema.table`, timestamp comparisons). DuckDB is blocked by the sandbox (it writes to `~/.duckdb`). Instead:
  - Put pure logic in helpers that take plain data frames, e.g. `acsm_aggregate_df()` and `xact_aggregate_df()`, and test those. Keep DB wrappers thin.
  - To fake the sites table, mock `tbl` with `testthat::local_mocked_bindings(tbl = ..., .package = "ascentr")` (see `local_mock_sites()` in `helper-acsm_l2.R`).
  - For functions that query several tables (`acsm_l1a()`, `acsm_diagnostics()`, `acsm_metadata()`, `xact_l1a_df()`, `smps_*()`), use `local_mock_tables(list("schema.table" = df, ...))` from `helper-acsm_db.R`, which mocks `tbl` to return in-memory data frames keyed by table name. Fixtures: `fake_sites()`, `fake_acsm_tables()` / `fake_acsm_l1a_tables()` (`helper-acsm_db.R`), `fake_xact_tables()` (`helper-xact_db.R`, also defines `xact_start`/`xact_end`), and `fake_smps_tables()` (defined in `test-smps_db.R`).
  - Call `local_mock_tables()` directly in each test rather than through a wrapper (the default `env = parent.frame()` is easy to get wrong), and only inside a test or function, never at top level of a script.
- Always check coverage with `covr::package_coverage()`, not only `test_file()`. Tests run against the installed package there and can behave differently from `load_all()` (e.g. POSIXct vs Date comparisons).
- Baseline after the xact/smps DB-mocking tests: 64.4% overall (`xact.R` 98%, `smps.R` 100%, `acsm.R` 99%). Lowest remaining: `aqs.R`, `database.R`, `deploy.R`, `gdex.R`, `plot.R`, `smps_aim.R`, `smps_l1.R` (0%), `export.R`, `ae33.R`, `intercompare.R` (~40%).
- Remaining gaps are unreachable defensive branches in `xact.R` (duplicate check in `xact_l1b()` is pre-empted by `xact_l1a_df()`; two consistency `stop()`s in `xact_l2_from_files()`).
- Use base lookups rather than `dplyr::case_match()` in new code and tests; it is deprecated in the installed dplyr (1.2.0).

## Conventions and gotchas
- dplyr summaries evaluated on empty groups warn when they call `max()`. Use the `max_or_na()` helper (in `R/acsm.R`) or return early for empty inputs.
- `recompose_flags()` returns a logical `NA` when there are no flags. Cast with `as.character()` before `bind_rows()` with character columns.
- `setdiff()` on data frames drops exact duplicate rows. `acsm_l2_prepare_()` uses it, so exact duplicate input rows are silently collapsed and only conflicting duplicates reach the duplicate check.
- Matrix-times-vector in `calc_W()` must apply bin widths per column (use `sweep()`); plain `*` recycles down column-major storage and is wrong for more than one row.
- The aggregation functions `acsm_aggregated()` and `xact_aggregated()` accept `min_fraction` but never use it; completeness thresholds are hard-coded.
- In `acsm_l1a()`, the five columns that already carry units in their names are renamed with `replace(new_colnames, idx, <fixed 5-vector>)`, which is positional. It is only correct when all five (`flow_ccs`, `ie_ionspg`, `fore_pc`, `heater_v`, `filament_v`) are present and in that column order.
- `acsm_l1a_df()` converts `end_dt` to a POSIXct (UTC midnight of the next day); comparing a POSIXct column with a `Date` is unreliable outside Postgres.
- Igor ACSM CSVs have 1 numeric column (`timeW`, seconds since 1904-01-01), 2 character columns (`flag`, `comment`), then 33 numeric columns; `Org:OOA` must be contiguous.
- `xact_l1a_df()` and `smps_data()` convert `end_dt` to POSIXct like `acsm_l1a_df()` does. `xact_l1b()` still uses the deprecated `case_match()`; tests silence it with `lifecycle_verbosity = "quiet"`.
- `xact_l1b()` uses `max_or_na()` for the flag summary, and the version lookup in `xact_l1a_df()` guards `min()` against all-NA groups, to avoid empty-group warnings.
