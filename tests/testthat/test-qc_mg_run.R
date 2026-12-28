# ---------------------------------------------------------------------------
# Shared mock metadata helpers
#
# Every rule table is keyed on `column_id`, so `database_structure` must carry
# one and a `column_ids` dictionary row must exist for each. The joins in
# `.qc_resolve_rules()` go through that map, so a structure mock without
# `column_id` resolves to no rules at all.
# ---------------------------------------------------------------------------

# Minimal database_structure for a mock table
mock_db_struct <- data.frame(
  table_id = c("test_table_v1", "test_table_v1", "test_table_v1"),
  column_name = c("site_name", "survey_date", "cover"),
  column_id = c("site_name_marinegeo", "survey_date", "cover"),
  data_type = c("STRING", "DATE", "DOUBLE"),
  stringsAsFactors = FALSE
)

mock_column_ids <- data.frame(
  column_id = c("site_name_marinegeo", "survey_date", "cover"),
  label = c("Site name", "Survey date", "Cover"),
  unit = c(NA_character_, NA_character_, "percent"),
  stringsAsFactors = FALSE
)

# Controlled vocabulary for the same mock table
mock_cat_vals <- data.frame(
  column_id = c("site_name_marinegeo", "site_name_marinegeo"),
  value = c("Site A", "Site B"),
  stringsAsFactors = FALSE
)

# A data frame that should produce a clean pass against mock_db_struct
good_df <- data.frame(
  site_name = c("Site A", "Site B"),
  survey_date = as.Date(c("2024-06-01", "2024-06-02")),
  cover = c(20.5, 35.0),
  stringsAsFactors = FALSE
)

# `numeric_ranges` is omitted unless asked for, so the default mock keeps
# exercising the "metadata table absent entirely" path.
make_mock_metadata <- function(
  db_struct = mock_db_struct,
  cat_vals = mock_cat_vals,
  num_ranges = NULL,
  column_ids = mock_column_ids
) {
  out <- list(
    database_structure = db_struct,
    column_ids = column_ids,
    controlled_vocabularies = cat_vals
  )
  if (!is.null(num_ranges)) {
    out$numeric_ranges <- num_ranges
  }
  out
}

# A fuller structure mock carrying the missing-value and identity flags that
# `mock_db_struct` leaves out, for the partial-table tests below.
mock_db_struct_full <- data.frame(
  table_id = rep("test_table_v1", 3),
  column_name = c("site_name", "survey_date", "cover"),
  column_id = c("site_name_marinegeo", "survey_date", "cover"),
  data_type = c("STRING", "DATE", "DOUBLE"),
  missing_values = c("fail", "warn", "allow"),
  uuid_identity = c(TRUE, TRUE, NA),
  stringsAsFactors = FALSE
)

mock_num_ranges <- data.frame(
  rule_id = "cover",
  column_id = "cover",
  scope_type = NA_character_,
  scope_value = NA_character_,
  range_type = "inclusive",
  max_fail = 100,
  min_fail = 0,
  max_warn = 80,
  min_warn = NA_real_,
  stringsAsFactors = FALSE
)

empty_cat_vals <- function() {
  data.frame(
    column_id = character(0),
    value = character(0),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# Return value structure
# ---------------------------------------------------------------------------

test_that("qc_run returns a qc_issues table with run metadata attributes", {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )
  result <- qc_run(good_df, table_id = "test_table_v1")

  expect_qc_issues(result)
  expect_equal(attr(result, "table_id"), "test_table_v1")
  expect_equal(attr(result, "n_rows"), nrow(good_df))
  expect_true(!is.null(attr(result, "status")))
})

test_that("checks_run records which checks executed", {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )
  result <- qc_run(good_df, table_id = "test_table_v1")

  checks <- attr(result, "checks_run")
  expect_true("qc_check_columns" %in% checks)
  expect_true("qc_check_data_types" %in% checks)
  expect_true("qc_check_categorical_values" %in% checks)
})

# ---------------------------------------------------------------------------
# Status aggregation: fail > warn > pass
# ---------------------------------------------------------------------------

test_that("clean data against known schema -> status pass, zero issues", {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )
  result <- qc_run(good_df, table_id = "test_table_v1")

  expect_equal(attr(result, "status"), "pass")
  expect_equal(nrow(result), 0L)
})

test_that("missing column in data -> status fail", {
  df <- good_df[, c("survey_date", "cover")] # remove site_name
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(cat_vals = empty_cat_vals()),
    .package = "marinegeo.utils"
  )
  result <- qc_run(df, table_id = "test_table_v1")

  expect_equal(attr(result, "status"), "fail")
  expect_true(any(
    result$check == "qc_check_columns" & result$severity == "fail"
  ))
})

test_that("bad categorical value -> status fail", {
  df <- good_df
  df$site_name <- c("Site A", "NOT_VALID")

  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )
  result <- qc_run(df, table_id = "test_table_v1")

  expect_equal(attr(result, "status"), "fail")
  expect_true(any(result$check == "qc_check_categorical_values"))
})

test_that("wrong column order -> status warn", {
  df <- good_df[, c("cover", "survey_date", "site_name")]
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(cat_vals = empty_cat_vals()),
    .package = "marinegeo.utils"
  )
  result <- qc_run(df, table_id = "test_table_v1")

  expect_equal(attr(result, "status"), "warn")
})

# ---------------------------------------------------------------------------
# Unknown table_id: no metadata -> warning + empty issues
# ---------------------------------------------------------------------------

test_that("unknown table_id issues a warning and returns empty issues", {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )
  expect_warning(
    result <- qc_run(good_df, table_id = "nonexistent_table"),
    "No metadata found for table_id"
  )
  expect_qc_issues(result)
  expect_equal(nrow(result), 0L)
  expect_equal(length(attr(result, "checks_run")), 0L)
  expect_equal(attr(result, "status"), "pass")
})

# ---------------------------------------------------------------------------
# Conditional dispatch
# ---------------------------------------------------------------------------

test_that("table with no categorical metadata skips categorical check", {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(cat_vals = empty_cat_vals()),
    .package = "marinegeo.utils"
  )
  result <- qc_run(good_df, table_id = "test_table_v1")

  expect_false("qc_check_categorical_values" %in% attr(result, "checks_run"))
})

# ---------------------------------------------------------------------------
# File path input: CSV
# ---------------------------------------------------------------------------

test_that("CSV file path produces same result as passing a data frame", {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )

  csv_path <- tempfile(fileext = ".csv")
  # A bare on.exit() here would discard local_mocked_bindings()'s restore
  # handler, so the cleanup is deferred instead.
  withr::defer(unlink(csv_path))
  readr::write_csv(good_df, csv_path)

  result_df <- qc_run(good_df, table_id = "test_table_v1")
  result_csv <- qc_run(csv_path, table_id = "test_table_v1")

  expect_equal(attr(result_df, "status"), attr(result_csv, "status"))
  expect_equal(attr(result_df, "n_rows"), attr(result_csv, "n_rows"))
})

test_that("non-existent file path stops with informative error", {
  expect_error(
    qc_run("/path/that/does/not/exist.csv", table_id = "test_table_v1"),
    "File not found"
  )
})

test_that("unsupported file extension stops with informative error", {
  tmp <- tempfile(fileext = ".json")
  withr::defer(unlink(tmp))
  writeLines('{"a": 1}', tmp)

  expect_error(
    qc_run(tmp, table_id = "test_table_v1"),
    "Unsupported file extension"
  )
})

# ---------------------------------------------------------------------------
# Input validation errors
# ---------------------------------------------------------------------------

test_that("non-character or length-2 table_id stops with informative error", {
  expect_error(
    qc_run(good_df, table_id = 123),
    "`table_id` must be a single character string"
  )
  expect_error(
    qc_run(good_df, table_id = c("a", "b")),
    "`table_id` must be a single character string"
  )
})

test_that("unsupported x class stops with informative error", {
  expect_error(
    qc_run(42L, table_id = "test_table_v1"),
    "`x` must be a data frame"
  )
})

# ---------------------------------------------------------------------------
# partial = TRUE: column-subset validation
# ---------------------------------------------------------------------------

local_partial_metadata <- function(env = parent.frame()) {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(
      db_struct = mock_db_struct_full,
      num_ranges = mock_num_ranges
    ),
    .package = "marinegeo.utils",
    .env = env
  )
}

test_that("partial = TRUE on a column subset emits no qc_check_columns rows", {
  local_partial_metadata()
  df <- good_df[, "site_name", drop = FALSE]

  result <- qc_run(df, table_id = "test_table_v1", partial = TRUE)

  expect_qc_issues(result)
  expect_false("qc_check_columns" %in% result$check)
  expect_false("qc_check_columns" %in% attr(result, "checks_run"))
  expect_equal(attr(result, "status"), "pass")
})

test_that("partial = FALSE on the same subset still fails on missing columns", {
  local_partial_metadata()
  df <- good_df[, "site_name", drop = FALSE]

  result <- qc_run(df, table_id = "test_table_v1")

  expect_equal(attr(result, "status"), "fail")
  expect_true(any(
    result$check == "qc_check_columns" & result$issue == "missing_column"
  ))
})

test_that("partial = TRUE skips the three table-scoped checks", {
  local_partial_metadata()
  df <- good_df[, "site_name", drop = FALSE]

  result <- qc_run(df, table_id = "test_table_v1", partial = TRUE)

  expect_setequal(
    attr(result, "checks_skipped"),
    c(
      "qc_check_columns",
      "qc_check_row_uniqueness",
      "qc_check_aggregation"
    )
  )
})

# ---------------------------------------------------------------------------
# Grouped aggregations
#
# These need no metadata mock: the aggregation registry lives in R/ rather than
# in a rule table, so a real table_id resolves its structure from the bundled
# offline snapshot and the check is gated purely on the registry.
# ---------------------------------------------------------------------------

agg_panel_df <- data.frame(
  sample_event_id = "USA-XYZ_SITE-001_2025",
  panel_id = c("P1", "P1", "P2", "P2"),
  deployment_period = "3-month",
  point_count = c(60L, 40L, 50L, 40L),
  points_in_grid = 100L,
  stringsAsFactors = FALSE
)

test_that("qc_run dispatches the aggregation check for a registered table", {
  result <- qc_run(agg_panel_df, table_id = "fouling-cover-v1", verbose = FALSE)

  expect_true("qc_check_aggregation" %in% attr(result, "checks_run"))
  expect_equal(sum(result$check == "qc_check_aggregation"), 1L)
  expect_equal(attr(result, "status"), "fail")
})

test_that("qc_run does not list the aggregation check for other tables", {
  result <- qc_run(
    agg_panel_df,
    table_id = "fouling-biomass-v1",
    verbose = FALSE
  )

  expect_false("qc_check_aggregation" %in% attr(result, "checks_run"))
  expect_false("qc_check_aggregation" %in% attr(result, "checks_skipped"))
})

test_that("the aggregation check is skipped on a column subset", {
  result <- suppressWarnings(qc_run(
    agg_panel_df[, "point_count", drop = FALSE],
    table_id = "fouling-cover-v1",
    partial = TRUE,
    verbose = FALSE
  ))

  expect_true("qc_check_aggregation" %in% attr(result, "checks_skipped"))
  expect_false("qc_check_aggregation" %in% attr(result, "checks_run"))
})

test_that("the console report lists the aggregation check", {
  result <- qc_run(agg_panel_df, table_id = "fouling-cover-v1", verbose = FALSE)
  lines <- .qc_report_lines(result)

  expect_true(any(grepl("FAIL  qc_check_aggregation \\(1 issue\\)", lines)))
})

test_that("partial = FALSE leaves checks_skipped empty", {
  local_partial_metadata()

  result <- qc_run(good_df, table_id = "test_table_v1")

  expect_equal(attr(result, "checks_skipped"), character(0))
})

test_that("partial = TRUE records only checks with an applicable rule", {
  local_partial_metadata()
  # site_name has a type, a controlled vocabulary and an "fail" rule, but no
  # numeric range -- only `cover` does.
  result <- qc_run(
    good_df[, "site_name", drop = FALSE],
    table_id = "test_table_v1",
    partial = TRUE
  )

  checks <- attr(result, "checks_run")
  expect_true("qc_check_data_types" %in% checks)
  expect_true("qc_check_categorical_values" %in% checks)
  expect_true("qc_check_missing_values" %in% checks)
  expect_false("qc_check_numeric_ranges" %in% checks)
})

test_that("partial = TRUE runs the numeric range check when the column is supplied", {
  local_partial_metadata()
  df <- data.frame(cover = c(20.5, 150))

  result <- qc_run(df, table_id = "test_table_v1", partial = TRUE)

  expect_true("qc_check_numeric_ranges" %in% attr(result, "checks_run"))
  expect_true(any(
    result$check == "qc_check_numeric_ranges" &
      result$severity == "fail" &
      result$issue == "out_of_range"
  ))
})

test_that("columns attribute records what was validated", {
  local_partial_metadata()
  df <- good_df[, c("site_name", "cover")]

  result <- qc_run(df, table_id = "test_table_v1", partial = TRUE)

  expect_equal(attr(result, "columns"), c("site_name", "cover"))
  expect_equal(attr(result, "n_rows"), nrow(df))
})

test_that("partial = TRUE warns when no supplied column is known to the table", {
  local_partial_metadata()
  df <- data.frame(not_a_marinegeo_column = 1:3)

  expect_warning(
    result <- qc_run(df, table_id = "test_table_v1", partial = TRUE),
    "are defined for table_id"
  )
  expect_qc_issues(result)
  expect_equal(nrow(result), 0L)
  expect_equal(length(attr(result, "checks_run")), 0L)
})

test_that("non-logical partial stops with an informative error", {
  expect_error(
    qc_run(good_df, table_id = "test_table_v1", partial = "yes"),
    "`partial` must be a single `TRUE` or `FALSE`"
  )
  expect_error(
    qc_run(good_df, table_id = "test_table_v1", partial = NA),
    "`partial` must be a single `TRUE` or `FALSE`"
  )
})

# ---------------------------------------------------------------------------
# Console report
# ---------------------------------------------------------------------------

test_that(".qc_report_lines reports every check that ran as PASS on a clean run", {
  result <- new_qc_issues(
    NULL,
    table_id = "test_table_v1",
    n_rows = 142L,
    checks_run = c("qc_check_columns", "qc_check_data_types")
  )
  lines <- .qc_report_lines(result)

  expect_equal(lines[[1]], "QC: test_table_v1 (142 rows, 2 checks)")
  # The core claim: a check with zero issue rows is still reported, as a pass.
  expect_match(lines[[2]], "^  PASS  qc_check_columns$")
  expect_match(lines[[3]], "^  PASS  qc_check_data_types$")
  expect_equal(lines[[length(lines)]], "Status: PASS - no issues")
  # A passing check carries no issue count.
  expect_false(any(grepl("issue", lines[2:3])))
})

test_that(".qc_report_lines labels each check with its own worst severity", {
  rows <- dplyr::bind_rows(
    .qc_issue("qc_check_missing_values", "warn", "missing_value", row = 1:3),
    .qc_issue("qc_check_numeric_ranges", "fail", "out_of_range", row = 1:12)
  )
  result <- new_qc_issues(
    rows,
    table_id = "test_table_v1",
    n_rows = 142L,
    checks_run = c(
      "qc_check_columns",
      "qc_check_missing_values",
      "qc_check_numeric_ranges"
    )
  )
  lines <- .qc_report_lines(result)

  expect_match(lines[[2]], "^  PASS  qc_check_columns$")
  expect_match(lines[[3]], "^  WARN  qc_check_missing_values \\(3 issues\\)$")
  expect_match(lines[[4]], "^  FAIL  qc_check_numeric_ranges \\(12 issues\\)$")
  # Footer counts issues and the checks that produced them, not all checks run.
  expect_equal(
    lines[[length(lines)]],
    "Status: FAIL - 15 issues across 2 checks"
  )
})

test_that(".qc_report_lines singularizes a lone issue", {
  result <- new_qc_issues(
    .qc_issue("qc_check_columns", "fail", "missing_column", column = "cover"),
    table_id = "test_table_v1",
    n_rows = 2L,
    checks_run = "qc_check_columns"
  )
  lines <- .qc_report_lines(result)

  expect_match(lines[[2]], "\\(1 issue\\)$")
  expect_equal(
    lines[[length(lines)]],
    "Status: FAIL - 1 issue across 1 check"
  )
})

test_that(".qc_report_lines distinguishes 'nothing ran' from a clean pass", {
  result <- new_qc_issues(
    NULL,
    table_id = "nonexistent_table",
    n_rows = 2L,
    checks_run = character(0)
  )
  lines <- .qc_report_lines(result)

  expect_equal(lines[[1]], "QC: nonexistent_table (2 rows, 0 checks)")
  expect_equal(lines[[length(lines)]], "Status: NOT CHECKED - no checks ran")
  expect_false(any(grepl("PASS", lines)))
})

test_that(".qc_report_lines lists skipped checks", {
  result <- new_qc_issues(
    NULL,
    table_id = "test_table_v1",
    n_rows = 3L,
    checks_run = "qc_check_data_types",
    checks_skipped = c("qc_check_columns", "qc_check_row_uniqueness")
  )
  lines <- .qc_report_lines(result)

  expect_true(
    "  skipped: qc_check_columns, qc_check_row_uniqueness" %in% lines
  )
})

test_that(".qc_report_lines stamps the rule schema onto the footer", {
  result <- new_qc_issues(
    NULL,
    table_id = "test_table_v1",
    n_rows = 142L,
    checks_run = "qc_check_columns",
    rules_schema = "rules schema v1, ref main"
  )
  lines <- .qc_report_lines(result)

  # The version rides on the verdict, so both are read in one glance.
  expect_equal(
    lines[[length(lines)]],
    "Status: PASS - no issues (rules schema v1, ref main)"
  )
  # And the header is left alone.
  expect_equal(lines[[1]], "QC: test_table_v1 (142 rows, 1 checks)")
})

test_that(".qc_report_lines stamps the schema onto a NOT CHECKED footer too", {
  result <- new_qc_issues(
    NULL,
    table_id = "nonexistent_table",
    n_rows = 2L,
    checks_run = character(0),
    rules_schema = "rules schema: offline"
  )

  # The run that checked nothing is exactly where the rules' provenance matters.
  expect_equal(
    .qc_report_lines(result)[[2]],
    "Status: NOT CHECKED - no checks ran (rules schema: offline)"
  )
})

test_that(".qc_report_lines omits the schema when a bare check left none", {
  bare <- new_qc_issues(
    .qc_issue("qc_check_columns", "fail", "missing_column"),
    checks_run = "qc_check_columns"
  )
  lines <- .qc_report_lines(bare)

  # A bare qc_check_*() resolves no rules, so it must not claim a schema.
  expect_equal(lines[[length(lines)]], "Status: FAIL - 1 issue across 1 check")
  expect_false(any(grepl("rules schema", lines, fixed = TRUE)))
})

test_that(".qc_report_lines tolerates the NULL attributes a bare check leaves", {
  bare <- new_qc_issues(
    .qc_issue("qc_check_columns", "fail", "missing_column"),
    checks_run = "qc_check_columns"
  )
  expect_no_error(lines <- .qc_report_lines(bare))
  expect_match(lines[[1]], "^QC: <unknown table> \\(1 rows, 1 checks\\)$")
})

test_that(".qc_report_lines names every table of a multi-table result", {
  result <- new_qc_issues(
    NULL,
    table_id = c("table_a", "table_b"),
    n_rows = 10L,
    checks_run = "qc_check_columns"
  )
  expect_match(
    .qc_report_lines(result)[[1]],
    "^QC: table_a, table_b \\(10 rows"
  )
})

test_that("qc_run reports to the console by default", {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )
  # The result is needed as well, and expect_message() consumes the condition.
  expect_message(
    result <- qc_run(good_df, table_id = "test_table_v1"),
    "Status: PASS"
  )
  expect_qc_issues(result)
})

test_that("qc_run is silent with verbose = FALSE and the result is unchanged", {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )
  quiet <- expect_no_message(
    qc_run(good_df, table_id = "test_table_v1", verbose = FALSE)
  )
  loud <- suppressMessages(qc_run(good_df, table_id = "test_table_v1"))

  # The report must be purely additive.
  expect_equal(quiet, loud)
  expect_identical(attributes(quiet), attributes(loud))
})

test_that("qc_run reports the no-metadata case alongside its warning", {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )
  expect_message(
    suppressWarnings(qc_run(good_df, table_id = "nonexistent_table")),
    "Status: NOT CHECKED"
  )
})

test_that("qc_run reports table-scoped checks as skipped under partial = TRUE", {
  local_partial_metadata()
  df <- data.frame(cover = c(20.5, 35.0))

  expect_message(
    qc_run(df, table_id = "test_table_v1", partial = TRUE),
    "skipped: .*qc_check_columns"
  )
})

test_that("non-logical verbose stops with an informative error", {
  expect_error(
    qc_run(good_df, table_id = "test_table_v1", verbose = "yes"),
    "`verbose` must be a single `TRUE` or `FALSE`"
  )
  expect_error(
    qc_run(good_df, table_id = "test_table_v1", verbose = NA),
    "`verbose` must be a single `TRUE` or `FALSE`"
  )
})

# ---------------------------------------------------------------------------
# Stale-rule provenance
#
# A rule table that could not be loaded is read as "no rules", so without this
# attribute a run against unreachable metadata is indistinguishable from a
# clean pass. See R/api_mg_get_registries.R.
# ---------------------------------------------------------------------------

test_that("qc_run names the rule tables that fell back to the offline copy", {
  .mg_registry_env$source <- list()
  withr::defer(.mg_registry_env$source <- list())
  withr::local_options(
    marinegeo.utils.live_registry = TRUE,
    marinegeo.utils.metadata_local = NULL,
    marinegeo.utils.strict_registry = FALSE
  )
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .mg_fetch_json = function(src) stop("HTTP status was '404 Not Found'"),
    .package = "marinegeo.utils"
  )

  result <- suppressWarnings(qc_run(good_df, "test_table_v1"))

  stale <- attr(result, "stale_registries")
  expect_true("database_structure" %in% stale)
  expect_true("controlled_vocabularies" %in% stale)

  # And the human-facing report says so, rather than claiming a clean pass.
  expect_match(
    paste(.qc_report_lines(result), collapse = "\n"),
    "offline rules:.*database_structure"
  )
})

test_that("qc_run stamps the rule schema version onto its printed footer", {
  .mg_registry_env$source <- list()
  withr::defer(.mg_registry_env$source <- list())
  withr::local_options(marinegeo.utils.live_registry = FALSE)
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )

  expect_message(
    result <- qc_run(good_df, "test_table_v1"),
    "Status: PASS - no issues \\(rules schema: offline\\)"
  )
  expect_identical(attr(result, "rules_schema"), "rules schema: offline")
})

test_that("a deliberately offline run reports no stale rule tables", {
  .mg_registry_env$source <- list()
  withr::defer(.mg_registry_env$source <- list())
  withr::local_options(marinegeo.utils.live_registry = FALSE)
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(),
    .package = "marinegeo.utils"
  )

  result <- qc_run(good_df, "test_table_v1")

  expect_identical(attr(result, "stale_registries"), character(0))
  expect_no_match(
    paste(.qc_report_lines(result), collapse = "\n"),
    "offline rules:"
  )
})

# ---------------------------------------------------------------------------
# Per-column registry binding
#
# Lookup bindings are declared per `column_id` in `column_lookups`, not by
# column name system-wide. A table that uses a partner organization's own site
# coding carries a different `column_id` and so is absent from that table --
# which is the whole opt-out. Reef Life Survey is the real case.
# ---------------------------------------------------------------------------

rls_metadata <- function() {
  list(
    database_structure = data.frame(
      table_id = c("rls_data_v1", "sav_cover_v1"),
      column_name = c("site_code", "site_code"),
      column_id = c("site_code_partner", "site_code_marinegeo"),
      data_type = c("STRING", "STRING"),
      stringsAsFactors = FALSE
    ),
    column_ids = data.frame(
      column_id = c("site_code_partner", "site_code_marinegeo"),
      label = c("Partner site code", "MarineGEO site code"),
      unit = c(NA_character_, NA_character_),
      stringsAsFactors = FALSE
    ),
    # Only the MarineGEO id is bound; the partner-coded one is simply absent.
    column_lookups = data.frame(
      column_id = "site_code_marinegeo",
      registry_table = "site_codes",
      registry_column = "site_code",
      scope_type = NA_character_,
      scope_value = NA_character_,
      stringsAsFactors = FALSE
    ),
    site_codes = data.frame(
      partner_code = "USA-MDA",
      site_code = "BIS-001",
      stringsAsFactors = FALSE
    )
  )
}

partner_coded_df <- data.frame(
  site_code = c("RLS-1001", "RLS-1002"),
  stringsAsFactors = FALSE
)

test_that("a partner-coded site_code is exempt from the MarineGEO registry", {
  local_mocked_bindings(
    marinegeo_metadata = rls_metadata(),
    .package = "marinegeo.utils"
  )
  result <- qc_run(partner_coded_df, table_id = "rls_data_v1")

  expect_false("qc_check_lookup_values" %in% attr(result, "checks_run"))
  expect_equal(nrow(result[result$issue == "unknown_lookup", ]), 0L)
})

test_that("the same values under a MarineGEO-coded column_id still fail", {
  local_mocked_bindings(
    marinegeo_metadata = rls_metadata(),
    .package = "marinegeo.utils"
  )
  result <- qc_run(partner_coded_df, table_id = "sav_cover_v1")

  expect_true("qc_check_lookup_values" %in% attr(result, "checks_run"))
  bad <- result[result$issue == "unknown_lookup", ]
  expect_equal(nrow(bad), 2L)
  expect_equal(sort(bad$value), c("RLS-1001", "RLS-1002"))
})

# ---------------------------------------------------------------------------
# Labelset-scoped registry bindings
#
# Two tables whose `scientific_name` column is bound to the same registry but
# scoped to different parts of the same labelset: the cover table takes any
# `primary` node (seagrass or algae), the leaf table only the seagrasses. The
# split exists because re-keying alone left both admitting all 1,696 registry
# names, oysters included.
# ---------------------------------------------------------------------------

labelset_metadata <- function() {
  list(
    database_structure = data.frame(
      table_id = c("sav_cover_v1", "sav_leaf_v1"),
      column_name = c("scientific_name", "scientific_name"),
      column_id = c(
        "scientific_name_seagrass_cover",
        "scientific_name_seagrass_only"
      ),
      data_type = c("STRING", "STRING"),
      stringsAsFactors = FALSE
    ),
    column_ids = data.frame(
      column_id = c(
        "scientific_name_seagrass_cover",
        "scientific_name_seagrass_only"
      ),
      label = c("Scientific name", "Scientific name"),
      unit = c(NA_character_, NA_character_),
      stringsAsFactors = FALSE
    ),
    column_lookups = data.frame(
      column_id = c(
        "scientific_name_seagrass_cover",
        "scientific_name_seagrass_only"
      ),
      registry_table = c("observation_lookup", "observation_lookup"),
      registry_column = c("scientific_name", "scientific_name"),
      scope_type = c("in_labelset", "in_labelset"),
      scope_value = c("vegetation:type=primary", "vegetation:Seagrass"),
      stringsAsFactors = FALSE
    ),
    observation_lookup = data.frame(
      scientific_name = c("Zostera marina", "Ulva", "Crassostrea virginica"),
      scientific_id = c("ID:ZOSMAR", "ID:ULVA", "ID:CRAVIR"),
      stringsAsFactors = FALSE
    ),
    # Seagrass and Algae are the two `primary` nodes; the oyster sits in another
    # tree entirely, so no vegetation reference can reach it.
    nested_labelsets = data.frame(
      from = c("Seagrass", "Algae", "Zostera marina", "Ulva", "Oysters"),
      to = c(
        "Vegetation",
        "Vegetation",
        "Seagrass",
        "Algae",
        "Oyster Composition"
      ),
      scientific_id = c(
        "FUNCTIONAL:SAV",
        "FUNCTIONAL:ALGAE",
        "ID:ZOSMAR",
        "ID:ULVA",
        "ID:CRAVIR"
      ),
      type = c("primary", "primary", NA, NA, "primary"),
      tree_name = c(
        "vegetation",
        "vegetation",
        "vegetation",
        "vegetation",
        "oyster_composition"
      ),
      stringsAsFactors = FALSE
    )
  )
}

sav_names_df <- data.frame(
  scientific_name = c("Zostera marina", "Ulva", "Crassostrea virginica"),
  stringsAsFactors = FALSE
)

test_that("a labelset-scoped column accepts only its branch of the tree", {
  local_mocked_bindings(
    marinegeo_metadata = labelset_metadata(),
    .package = "marinegeo.utils"
  )
  result <- qc_run(sav_names_df, table_id = "sav_leaf_v1", verbose = FALSE)

  bad <- result[result$check == "qc_check_lookup_values", ]
  expect_equal(bad$issue, c("out_of_labelset", "out_of_labelset"))
  expect_equal(sort(bad$value), c("Crassostrea virginica", "Ulva"))
})

test_that("a wider scope on the same registry admits more of it", {
  local_mocked_bindings(
    marinegeo_metadata = labelset_metadata(),
    .package = "marinegeo.utils"
  )
  result <- qc_run(sav_names_df, table_id = "sav_cover_v1", verbose = FALSE)

  bad <- result[result$check == "qc_check_lookup_values", ]
  expect_equal(nrow(bad), 1L)
  expect_equal(bad$value, "Crassostrea virginica")
  expect_equal(bad$issue, "out_of_labelset")
})

test_that("an unresolvable scope widens to the registry rather than to nothing", {
  meta <- labelset_metadata()
  meta$column_lookups$scope_value <- c("vegetation:Nope", "vegetation:Nope")
  local_mocked_bindings(
    marinegeo_metadata = meta,
    .package = "marinegeo.utils"
  )

  # Two warnings, nested: the reference that did not resolve, then the
  # narrowing that was therefore dropped.
  expect_warning(
    expect_warning(
      result <- qc_run(sav_names_df, table_id = "sav_leaf_v1", verbose = FALSE),
      "not in tree 'vegetation'"
    ),
    "resolved to no taxa"
  )
  # Still checked against the whole registry -- every value is registered, so
  # nothing is flagged, and nothing is flagged SPURIOUSLY either.
  expect_equal(nrow(result[result$check == "qc_check_lookup_values", ]), 0L)
})

test_that("a scope_value with no scope_type is ignored, with a warning", {
  meta <- labelset_metadata()
  meta$column_lookups$scope_type <- c(NA_character_, NA_character_)
  local_mocked_bindings(
    marinegeo_metadata = meta,
    .package = "marinegeo.utils"
  )

  expect_warning(
    result <- qc_run(sav_names_df, table_id = "sav_leaf_v1", verbose = FALSE),
    "but no scope_type"
  )
  expect_equal(nrow(result[result$check == "qc_check_lookup_values", ]), 0L)
})

# ---------------------------------------------------------------------------
# The taxon predicate is resolved from the registry binding
#
# Rules are keyed on `column_id`, and a scoped rule's predicate must be too.
# The Reef Life Survey table carries `column_id = scientific_name` on a column
# *named* `species`; before the predicate became resolvable, every scoped rule
# reaching that table matched no rows forever and reported a clean pass.
#
# The real taxonomy tables are used so `Genus:Zostera` resolves for real --
# that resolution is the behavior under test, not a stub of it.
# ---------------------------------------------------------------------------

real_taxonomy <- marinegeo.utils:::marinegeo_metadata[c(
  "observation_lookup",
  "taxonomic_lookup",
  "nested_labelsets"
)]

# A table shaped like Reef Life Survey: the taxon column_id sits on a column
# named something else. `taxon_column_id` lets the same mock take the narrowed
# seagrass id, which is the shape the one pre-existing scoped rule lives on.
taxon_predicate_metadata <- function(
  taxon_column_name = "species",
  taxon_column_id = "scientific_name",
  extra_lookups = NULL
) {
  lookups <- data.frame(
    column_id = taxon_column_id,
    registry_table = "observation_lookup",
    registry_column = "scientific_name",
    scope_type = NA_character_,
    scope_value = NA_character_,
    stringsAsFactors = FALSE
  )
  c(
    list(
      database_structure = data.frame(
        table_id = c("rls_like_v1", "rls_like_v1"),
        column_name = c(taxon_column_name, "inverts"),
        column_id = c(taxon_column_id, "inverts"),
        data_type = c("STRING", "INT"),
        stringsAsFactors = FALSE
      ),
      column_ids = data.frame(
        column_id = c(taxon_column_id, "inverts"),
        label = c("Scientific name", "Invertebrate count"),
        unit = c(NA_character_, NA_character_),
        stringsAsFactors = FALSE
      ),
      column_lookups = rbind(lookups, extra_lookups),
      numeric_ranges = data.frame(
        rule_id = "inverts__taxon_within__genus_zostera",
        column_id = "inverts",
        scope_type = "taxon_within",
        scope_value = "Genus:Zostera",
        range_type = "inclusive",
        max_fail = 1,
        min_fail = NA_real_,
        max_warn = NA_real_,
        min_warn = NA_real_,
        stringsAsFactors = FALSE
      )
    ),
    real_taxonomy
  )
}

test_that("a scoped rule fires on a table whose taxon column is named `species`", {
  local_mocked_bindings(
    marinegeo_metadata = taxon_predicate_metadata(),
    .package = "marinegeo.utils"
  )

  df <- data.frame(
    species = c("Zostera marina", "Halodule wrightii"),
    inverts = c(5L, 5L),
    stringsAsFactors = FALSE
  )
  result <- qc_run(df, table_id = "rls_like_v1", verbose = FALSE)

  ranges <- result[result$check == "qc_check_numeric_ranges", ]
  # Identical values, opposite verdicts: the mask is row-wise, not all-TRUE.
  expect_equal(ranges$row, 1L)
  expect_equal(ranges$severity, "fail")
  expect_true("qc_check_numeric_ranges" %in% attr(result, "checks_run"))
  expect_equal(attr(result, "rules_skipped"), character(0))
})

test_that("a scoped rule still fires on the narrowed seagrass column_id", {
  # Regression guard: `seagrass-leaf-monitoring-v1` carries
  # `scientific_name_seagrass_only` on a column named `scientific_name`.
  # Resolving the predicate by `column_id == "scientific_name"` would have
  # fixed Reef Life Survey and silently stopped this one firing.
  local_mocked_bindings(
    marinegeo_metadata = taxon_predicate_metadata(
      taxon_column_name = "scientific_name",
      taxon_column_id = "scientific_name_seagrass_only"
    ),
    .package = "marinegeo.utils"
  )

  df <- data.frame(
    scientific_name = c("Zostera marina", "Halodule wrightii"),
    inverts = c(5L, 5L),
    stringsAsFactors = FALSE
  )
  result <- qc_run(df, table_id = "rls_like_v1", verbose = FALSE)

  ranges <- result[result$check == "qc_check_numeric_ranges", ]
  expect_equal(ranges$row, 1L)
  expect_equal(ranges$severity, "fail")
})

test_that("two bound taxon columns are ambiguous, so the rule does not fire", {
  # Picking one arbitrarily would validate rows against the wrong taxon.
  ambiguous <- taxon_predicate_metadata(
    extra_lookups = data.frame(
      column_id = "inverts",
      registry_table = "observation_lookup",
      registry_column = "scientific_name",
      scope_type = NA_character_,
      scope_value = NA_character_,
      stringsAsFactors = FALSE
    )
  )
  local_mocked_bindings(
    marinegeo_metadata = ambiguous,
    .package = "marinegeo.utils"
  )

  expect_warning(
    .qc_resolve_rules("rls_like_v1"),
    "cannot tell which one to test"
  )

  df <- data.frame(
    species = c("Zostera marina", "Halodule wrightii"),
    inverts = c(5L, 5L),
    stringsAsFactors = FALSE
  )
  result <- suppressWarnings(
    qc_run(df, table_id = "rls_like_v1", verbose = FALSE)
  )

  expect_equal(nrow(result[result$check == "qc_check_numeric_ranges", ]), 0L)
})

test_that("in column scope a scoped rule is skipped by its resolved name", {
  local_mocked_bindings(
    marinegeo_metadata = taxon_predicate_metadata(),
    .package = "marinegeo.utils"
  )

  # `inverts` alone: the predicate column was not supplied, so the rule is
  # dropped rather than applied as though it were unconditional.
  result <- qc_run(
    data.frame(inverts = c(5L, 5L)),
    table_id = "rls_like_v1",
    partial = TRUE,
    verbose = FALSE
  )

  expect_equal(
    attr(result, "rules_skipped"),
    "inverts__taxon_within__genus_zostera"
  )
  expect_equal(nrow(result[result$check == "qc_check_numeric_ranges", ]), 0L)
})

# ---------------------------------------------------------------------------
# row_uuid and QC waivers (annotations =)
# ---------------------------------------------------------------------------

# An L2-shaped version of the mock table. Row u2 fails twice: its site_name is
# not in the vocabulary and its cover is out of range (rule_id "cover"). Row
# u3 only fails the range.
waiver_df <- data.frame(
  table_id = "test_table_v1",
  row_uuid = c("u1", "u2", "u3"),
  sample_event_id = c("E1", "E1", "E2"),
  site_name = c("Site A", "NOT_VALID", "Site B"),
  survey_date = as.Date(c("2024-06-01", "2024-06-02", "2024-06-03")),
  cover = c(20.5, 150, 150),
  stringsAsFactors = FALSE
)

local_waiver_metadata <- function(env = parent.frame()) {
  local_mocked_bindings(
    marinegeo_metadata = make_mock_metadata(num_ranges = mock_num_ranges),
    .package = "marinegeo.utils",
    .env = env
  )
}

waiver <- function(keys, table_id = NULL, ...) {
  utl_mg_new_annotation(
    keys,
    annotation_type = "qc_waiver",
    comment = "Known; cannot be fixed.",
    author = "Test",
    table_id = table_id,
    ...
  )
}

# The issues of one check on one row, by row_uuid.
issues_at <- function(result, check, uuid) {
  result[result$check == check & result$row_uuid %in% uuid, , drop = FALSE]
}

test_that("issues carry data$row_uuid[row], and NA where row is NA", {
  local_waiver_metadata()
  result <- qc_run(waiver_df, table_id = "test_table_v1", verbose = FALSE)

  expect_qc_issues(result)
  has_row <- !is.na(result$row)
  expect_true(any(has_row))
  expect_true(any(!has_row)) # the extra columns are table-level issues
  expect_equal(
    result$row_uuid[has_row],
    waiver_df$row_uuid[result$row[has_row]]
  )
  expect_true(all(is.na(result$row_uuid[!has_row])))
  expect_true(all(is.na(result$annotation_id)))
})

test_that("row_uuid is NA throughout when the data has none", {
  local_waiver_metadata()
  df <- waiver_df[, setdiff(names(waiver_df), "row_uuid")]
  result <- qc_run(df, table_id = "test_table_v1", verbose = FALSE)

  expect_true(any(!is.na(result$row)))
  expect_true(all(is.na(result$row_uuid)))
})

test_that("annotations = errors, naming the table, when data has no row_uuid", {
  local_waiver_metadata()
  df <- waiver_df[, setdiff(names(waiver_df), "row_uuid")]
  ann <- waiver(list(sample_event_id = "E1"))

  expect_error(
    qc_run(df, table_id = "test_table_v1", annotations = ann, verbose = FALSE),
    "row_uuid.*test_table_v1"
  )
  # Without annotations the same data still runs.
  expect_no_error(qc_run(df, table_id = "test_table_v1", verbose = FALSE))
})

test_that("annotations must carry the annotations columns", {
  local_waiver_metadata()
  expect_error(
    qc_run(
      waiver_df,
      table_id = "test_table_v1",
      annotations = data.frame(selector = "a=b"),
      verbose = FALSE
    ),
    "missing column"
  )
})

test_that("a row waiver acknowledges every issue on that row and fixes status", {
  local_waiver_metadata()
  before <- qc_run(waiver_df, table_id = "test_table_v1", verbose = FALSE)
  expect_equal(attr(before, "status"), "fail")

  ann <- waiver(list(row_uuid = "u2"), table_id = "test_table_v1")
  after <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )

  on_u2 <- after$row_uuid %in% "u2"
  expect_true(sum(on_u2) >= 2L)
  expect_true(all(after$annotation_id[on_u2] == ann$annotation_id))
  expect_true(all(is.na(after$annotation_id[!on_u2])))
  # Severity is kept; u3 is still failing, so the status is too.
  expect_identical(after$severity, before$severity)
  expect_equal(attr(after, "status"), "fail")
})

test_that("waiving every row leaves only the table-level issues counting", {
  local_waiver_metadata()
  ann <- waiver(list(table_id = "test_table_v1"))
  result <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )

  row_level <- !is.na(result$row)
  expect_true(all(!is.na(result$annotation_id[row_level])))
  # The row-level failures no longer count...
  expect_equal(.qc_status(result[row_level, ]), "pass")
  # ...but the table-level ones (the unexpected L2 columns) cannot be waived,
  # so they alone decide the status.
  expect_true(any(!row_level))
  expect_true(all(is.na(result$annotation_id[!row_level])))
  expect_equal(attr(result, "status"), .qc_status(result[!row_level, ]))
})

test_that("a sample-event waiver acknowledges only that event's rows", {
  local_waiver_metadata()
  ann <- waiver(list(sample_event_id = "E2", table_id = "test_table_v1"))
  result <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )

  expect_true(all(!is.na(result$annotation_id[result$row_uuid %in% "u3"])))
  expect_true(all(is.na(result$annotation_id[result$row_uuid %in% "u2"])))
})

test_that("rule_id on a waiver leaves another rule's issue on the row open", {
  local_waiver_metadata()
  ann <- waiver(
    list(row_uuid = "u2"),
    table_id = "test_table_v1",
    rule_id = "cover"
  )
  result <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )

  range <- issues_at(result, "qc_check_numeric_ranges", "u2")
  vocab <- issues_at(result, "qc_check_categorical_values", "u2")
  expect_equal(nrow(range), 1L)
  expect_equal(nrow(vocab), 1L)
  expect_equal(range$annotation_id, ann$annotation_id)
  expect_true(is.na(vocab$annotation_id))
})

test_that("column_name on a waiver narrows it to that column", {
  local_waiver_metadata()
  ann <- waiver(
    list(row_uuid = "u2"),
    table_id = "test_table_v1",
    column_name = "site_name"
  )
  result <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )

  range <- issues_at(result, "qc_check_numeric_ranges", "u2")
  vocab <- issues_at(result, "qc_check_categorical_values", "u2")
  expect_true(is.na(range$annotation_id))
  expect_equal(vocab$annotation_id, ann$annotation_id)
})

test_that("retracted waivers and other annotation types acknowledge nothing", {
  local_waiver_metadata()
  ann <- rbind(
    waiver(
      list(row_uuid = "u2"),
      table_id = "test_table_v1",
      status = "retracted"
    ),
    utl_mg_new_annotation(
      list(row_uuid = "u3"),
      table_id = "test_table_v1",
      annotation_type = "data_note",
      comment = "Note.",
      author = "Test"
    )
  )
  result <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )

  expect_true(all(is.na(result$annotation_id)))
  expect_equal(attr(result, "status"), "fail")
})

test_that("a pending waiver acknowledges only with include_pending_waivers", {
  local_waiver_metadata()
  ann <- waiver(
    list(row_uuid = "u2"),
    table_id = "test_table_v1",
    status = "pending"
  )
  off <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )
  expect_true(all(is.na(off$annotation_id)))

  on <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    include_pending_waivers = TRUE,
    verbose = FALSE
  )
  on_u2 <- on$row_uuid %in% "u2"
  expect_true(any(on_u2))
  expect_true(all(on$annotation_id[on_u2] == ann$annotation_id))
  expect_true(all(is.na(on$annotation_id[!on_u2])))
})

test_that("include_pending_waivers must be a single logical", {
  local_waiver_metadata()
  expect_error(
    qc_run(
      waiver_df,
      table_id = "test_table_v1",
      include_pending_waivers = NA,
      verbose = FALSE
    ),
    "include_pending_waivers"
  )
})

test_that("a waiver for another table does not match", {
  local_waiver_metadata()
  ann <- waiver(list(row_uuid = "u2"), table_id = "some-other-table-v1")
  result <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )

  expect_true(all(is.na(result$annotation_id)))
})

test_that("when several waivers match, the first in annotations is recorded", {
  local_waiver_metadata()
  ann <- rbind(
    waiver(list(sample_event_id = "E1")),
    waiver(list(row_uuid = "u2"), table_id = "test_table_v1")
  )
  result <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )

  expect_true(all(
    result$annotation_id[result$row_uuid %in% "u2"] == ann$annotation_id[[1]]
  ))
})

test_that("shuffling data before qc_run() acknowledges the same issues", {
  local_waiver_metadata()
  ann <- waiver(list(row_uuid = "u2"), table_id = "test_table_v1")
  run <- function(df) {
    r <- qc_run(
      df,
      table_id = "test_table_v1",
      annotations = ann,
      verbose = FALSE
    )
    r <- r[
      !is.na(r$row_uuid),
      c("check", "row_uuid", "column", "annotation_id")
    ]
    r[order(r$check, r$row_uuid, r$column), ]
  }

  shuffled <- waiver_df[c(3, 1, 2), ]
  rownames(shuffled) <- NULL
  expect_equal(run(shuffled), run(waiver_df), ignore_attr = TRUE)
})

test_that("the console report counts acknowledged issues", {
  local_waiver_metadata()
  ann <- waiver(
    list(row_uuid = "u2"),
    table_id = "test_table_v1",
    rule_id = "cover"
  )
  result <- qc_run(
    waiver_df,
    table_id = "test_table_v1",
    annotations = ann,
    verbose = FALSE
  )
  lines <- .qc_report_lines(result)

  expect_true(any(grepl(
    "FAIL  qc_check_numeric_ranges \\(2 issues, 1 acknowledged\\)",
    lines
  )))
  expect_match(lines[[length(lines)]], ", 1 acknowledged")
})

# --- Aggregation waivers ---------------------------------------------------

agg_waiver_df <- cbind(
  table_id = "fouling-cover-v1",
  row_uuid = paste0("p", seq_len(nrow(agg_panel_df))),
  agg_panel_df,
  stringsAsFactors = FALSE
)

agg_group_selector <- paste0(
  "deployment_period=3-month;panel_id=P2;",
  "sample_event_id=USA-XYZ_SITE-001_2025;table_id=fouling-cover-v1"
)

agg_issue <- function(result) {
  result[result$check == "qc_check_aggregation", , drop = FALSE]
}

test_that("aggregation issues carry a group_selector and no row_uuid", {
  result <- qc_run(
    agg_waiver_df,
    table_id = "fouling-cover-v1",
    verbose = FALSE
  )
  agg <- agg_issue(result)

  expect_equal(nrow(agg), 1L)
  expect_equal(agg$group_selector, agg_group_selector)
  expect_true(is.na(agg$row_uuid))
  expect_true(all(is.na(result$group_selector[
    result$check != "qc_check_aggregation"
  ])))
})

test_that("a sample-event waiver acknowledges the group failure", {
  ann <- waiver(
    list(sample_event_id = "USA-XYZ_SITE-001_2025"),
    table_id = "fouling-cover-v1"
  )
  result <- qc_run(
    agg_waiver_df,
    table_id = "fouling-cover-v1",
    annotations = ann,
    verbose = FALSE
  )

  expect_equal(agg_issue(result)$annotation_id, ann$annotation_id)
})

test_that("a pending waiver acknowledges a group failure only when asked", {
  ann <- waiver(
    list(sample_event_id = "USA-XYZ_SITE-001_2025"),
    table_id = "fouling-cover-v1",
    status = "pending"
  )
  run <- function(pending) {
    qc_run(
      agg_waiver_df,
      table_id = "fouling-cover-v1",
      annotations = ann,
      include_pending_waivers = pending,
      verbose = FALSE
    )
  }

  expect_true(is.na(agg_issue(run(FALSE))$annotation_id))
  expect_equal(agg_issue(run(TRUE))$annotation_id, ann$annotation_id)
})

test_that("an aggregation waiver for another event or rule does not match", {
  other_event <- waiver(
    list(sample_event_id = "USA-XYZ_SITE-001_2024"),
    table_id = "fouling-cover-v1"
  )
  other_rule <- waiver(
    list(sample_event_id = "USA-XYZ_SITE-001_2025"),
    table_id = "fouling-cover-v1",
    rule_id = "some_rule"
  )
  other_table <- waiver(
    list(sample_event_id = "USA-XYZ_SITE-001_2025"),
    table_id = "fouling-biomass-v1"
  )
  extra_key <- waiver(list(
    sample_event_id = "USA-XYZ_SITE-001_2025",
    panel_id = "P1"
  ))

  for (ann in list(other_event, other_rule, other_table, extra_key)) {
    result <- qc_run(
      agg_waiver_df,
      table_id = "fouling-cover-v1",
      annotations = ann,
      verbose = FALSE
    )
    expect_true(is.na(agg_issue(result)$annotation_id))
    expect_equal(attr(result, "status"), "fail")
  }
})

test_that("a group waiver on the exact group key acknowledges it", {
  ann <- waiver(utl_mg_parse_selector(agg_group_selector))
  result <- qc_run(
    agg_waiver_df,
    table_id = "fouling-cover-v1",
    annotations = ann,
    verbose = FALSE
  )

  expect_equal(agg_issue(result)$annotation_id, ann$annotation_id)
})
