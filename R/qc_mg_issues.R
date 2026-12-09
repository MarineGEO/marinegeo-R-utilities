# ---------------------------------------------------------------------------
# qc_issues: the single, uniform output format for all QC checks.
#
# Every qc_check_* function and qc_run() return a `qc_issues` object: a tibble
# with one row per detected problem (zero rows means the check passed) plus a
# fixed set of columns. Run-level metadata (table_id, n_rows, checks_run, and
# the derived status) ride along as attributes. It prints as an ordinary
# tibble. This replaces the old dual `summary` + `failures` per-check lists.
# ---------------------------------------------------------------------------

# Canonical, zero-row skeleton. Single source of truth for column order/types.
.qc_issues_skeleton <- function() {
  tibble::tibble(
    check = character(0),
    severity = character(0),
    row = integer(0),
    column = character(0),
    col_index = integer(0),
    value = character(0),
    issue = character(0),
    rule_id = character(0),
    detail = character(0),
    table = character(0),
    row_uuid = character(0),
    group_selector = character(0),
    annotation_id = character(0)
  )
}

# The `missing_values` values that actually produce an issue. The third value,
# "allow", declares no rule. Since the rename these ARE severities, so a rule's
# value is used as the issue's severity verbatim.
.qc_missing_active <- c("fail", "warn")

# Derive the worst severity present: fail > warn > pass. An issue acknowledged
# by a QC waiver (non-NA `annotation_id`) stays in the table but no longer
# counts toward the status.
.qc_status <- function(issues) {
  sev <- issues$severity
  if ("annotation_id" %in% names(issues)) {
    sev <- sev[is.na(issues$annotation_id)]
  }
  if (any(sev == "fail", na.rm = TRUE)) {
    "fail"
  } else if (any(sev == "warn", na.rm = TRUE)) {
    "warn"
  } else {
    "pass"
  }
}

# Vectorized row builder used by each check. Scalar arguments are recycled
# against any vector arguments by tibble(). Always returns the canonical
# columns in canonical order with correct types.
.qc_issue <- function(
  check,
  severity,
  issue,
  row = NA_integer_,
  column = NA_character_,
  col_index = NA_integer_,
  value = NA_character_,
  rule_id = NA_character_,
  detail = NA_character_,
  table = NA_character_,
  row_uuid = NA_character_,
  group_selector = NA_character_,
  annotation_id = NA_character_
) {
  tibble::tibble(
    check = as.character(check),
    severity = as.character(severity),
    row = as.integer(row),
    column = as.character(column),
    col_index = as.integer(col_index),
    value = as.character(value),
    issue = as.character(issue),
    rule_id = as.character(rule_id),
    detail = as.character(detail),
    table = as.character(table),
    row_uuid = as.character(row_uuid),
    group_selector = as.character(group_selector),
    annotation_id = as.character(annotation_id)
  )
}

# Constructor: normalize `rows` to the canonical schema, attach run metadata,
# and stamp the qc_issues class. `rows` may be NULL, a zero-column/zero-row
# frame (e.g. from bind_rows(list())), or a tibble of `.qc_issue()` chunks.
# `checks_skipped`, `columns`, `rules_skipped`, `stale_registries` and
# `rules_schema` are only populated by the dispatcher; the individual checks
# leave them NULL.
new_qc_issues <- function(
  rows = NULL,
  table_id = NULL,
  n_rows = NULL,
  checks_run = NULL,
  checks_skipped = NULL,
  columns = NULL,
  rules_skipped = NULL,
  stale_registries = NULL,
  rules_schema = NULL
) {
  skeleton <- .qc_issues_skeleton()

  if (is.null(rows) || nrow(rows) == 0L) {
    out <- skeleton
  } else {
    # Binding against the zero-row skeleton fills any absent canonical column
    # with a correctly-typed NA; selecting by name enforces canonical order and
    # drops anything unexpected.
    out <- dplyr::bind_rows(skeleton, rows)[names(skeleton)]
  }

  attr(out, "table_id") <- table_id
  attr(out, "n_rows") <- n_rows
  attr(out, "checks_run") <- checks_run
  attr(out, "checks_skipped") <- checks_skipped
  attr(out, "columns") <- columns
  attr(out, "rules_skipped") <- rules_skipped
  attr(out, "stale_registries") <- stale_registries
  attr(out, "rules_schema") <- rules_schema
  attr(out, "status") <- .qc_status(out)
  class(out) <- c("qc_issues", class(skeleton))
  out
}

#' MarineGEO QC issues table
#'
#' @description
#' The object returned by [qc_run()] and every `qc_check_*()` function. It is a
#' [tibble][tibble::tibble] (class `qc_issues`) with one row per detected
#' problem (zero rows means the data passed the check) and the following
#' columns:
#' \describe{
#'   \item{`check`}{Character. Name of the producing check, e.g.
#'     `"qc_check_numeric_ranges"`.}
#'   \item{`severity`}{Character. `"fail"` or `"warn"`.}
#'   \item{`row`}{Integer. 1-based row number in the validated data, or `NA`
#'     for table- or column-level issues (e.g. a missing column).}
#'   \item{`column`}{Character. Offending column name, or `NA`.}
#'   \item{`col_index`}{Integer. 1-based column position, or `NA`.}
#'   \item{`value`}{Character. The offending value, or `NA`.}
#'   \item{`issue`}{Character. Machine-readable code, e.g. `"out_of_range"`.}
#'   \item{`rule_id`}{Character. Identifier of the metadata rule that produced
#'     the issue. Every range, vocabulary and lookup rule carries one, derived
#'     from its `column_id` and scope, so a finding can be traced back to the
#'     CSV row that defined it and a scoped rule can be told apart from the
#'     unconditional rule on the same column. `NA` only for issues that come
#'     from no rule table, such as a missing column.}
#'   \item{`detail`}{Character. One human-readable sentence of *why*, where a
#'     machine-readable `issue` code is not self-explanatory (e.g. which
#'     condition applied), or `NA`.}
#'   \item{`table`}{Character. Which table the issue is in. `NA` for a
#'     single-table run, where [qc_run()] records the table in the `table_id`
#'     attribute instead.}
#'   \item{`row_uuid`}{Character. The `row_uuid` of the row at `row`, filled
#'     in by [qc_run()] from the same data the checks ran on. `NA` where `row`
#'     is `NA` or the data has no `row_uuid` column, and always `NA` from a bare
#'     `qc_check_*()` call. Use this, not `row`, to tie an issue back to its
#'     L2 row: a row number goes stale as soon as the data is sorted or
#'     filtered.}
#'   \item{`group_selector`}{Character. For an aggregation issue (one per
#'     failing group, with `row = NA`), the group's key as a canonical
#'     annotation selector (see [utl_mg_format_selector()]), including
#'     `table_id`, e.g. `"panel_id=P2;sample_event_id=...;table_id=..."`. A
#'     QC waiver whose selector is a subset of it acknowledges the issue. `NA`
#'     for every other check.}
#'   \item{`annotation_id`}{Character. The `qc_waiver` annotation that
#'     acknowledges this issue, when [qc_run()] was given `annotations`, or
#'     `NA` if the issue is open. An acknowledged issue keeps its `severity`
#'     but does not count toward `status`.}
#' }
#'
#' Because it is an ordinary tibble, results are inspected and subset with
#' standard `dplyr` (e.g. `dplyr::filter()`, `dplyr::count()`) and printed like
#' any other tibble.
#'
#' Run-level metadata is attached as attributes, read with [base::attr()]:
#' \describe{
#'   \item{`table_id`}{The table identifier the data was validated against.}
#'   \item{`n_rows`}{Rows in the validated data.}
#'   \item{`checks_run`}{Checks that executed.}
#'   \item{`checks_skipped`}{Checks that were not applicable to the input.
#'     Populated by [qc_run()] with `partial = TRUE` and by
#'     [qc_check_variable()], where the three table-scoped checks
#'     (`qc_check_columns`, `qc_check_row_uniqueness`,
#'     `qc_check_aggregation`) cannot run. Lets a caller distinguish
#'     "not applicable" from "passed".}
#'   \item{`columns`}{The column names that were validated — the only record of
#'     what was checked when the result has zero rows.}
#'   \item{`rules_skipped`}{`rule_id`s of scoped range rules dropped because
#'     `scientific_name`, the column their scope is evaluated against, was not
#'     among the supplied columns. Populated by [qc_run()] with
#'     `partial = TRUE` and by [qc_check_variable()], which only ever sees one
#'     column. Such a rule is dropped rather than applied as if it were
#'     unconditional, so this attribute is the only record that a bound exists
#'     but went unchecked.}
#'   \item{`stale_registries`}{Names of the rule tables that were served from
#'     the package's offline snapshot because the live `dist/` bundles could
#'     not be read — see [utl_mg_registry_status()]. Those rules are as old as
#'     the installed package, so a rule added to `marinegeo-metadata` since it
#'     was built did not run. Since a rule table that failed to load is read as
#'     "no rules", this attribute is the only thing separating that from a
#'     genuine pass. `NULL` when every table came from live or local metadata.}
#'   \item{`rules_schema`}{One line naming the `dist/` schema major version the
#'     rule bundles were published under and where they came from, e.g.
#'     `"rules schema v1, ref main"`, or `"rules schema: offline"` when no
#'     manifest was read. Printed in the console report's footer. `NULL` for a
#'     bare `qc_check_*()` result, which resolves no rules of its own.}
#'   \item{`status`}{The worst severity among open (unacknowledged) issues:
#'     `"fail"` > `"warn"` > `"pass"`.}
#' }
#'
#' @name qc_issues
#' @keywords internal
NULL
