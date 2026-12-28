# ---------------------------------------------------------------------------
# Console reporting for QC runs.
#
# A `qc_issues` result carries one row per problem, so a clean run returns zero
# rows and tells an interactive user nothing. These helpers turn a finished
# result into a human-readable block: one line per check that ran, plus a
# summary footer. Everything is derived from the returned object — a check
# listed in `checks_run` with no rows in the `check` column passed — so there is
# a single call site per entry point and the dispatcher stays untouched.
#
# Informational only: the report never changes the result or raises a condition
# other than the message itself.
# ---------------------------------------------------------------------------

# Width of the PASS/WARN/FAIL label column, so check names line up.
.qc_report_label_width <- 4L

# Collapse a character vector for display, tolerating NULL and zero length.
.qc_report_join <- function(x) {
  paste(as.character(x), collapse = ", ")
}

# How many issues a QC waiver has acknowledged. Tolerates a frame without the
# column, such as one built by hand in a test.
.qc_report_n_acknowledged <- function(x) {
  if ("annotation_id" %in% names(x)) sum(!is.na(x$annotation_id)) else 0L
}

# ", N acknowledged" for appending to a count, or "" when there are none, so
# a run without waivers prints exactly as it always has.
.qc_report_ack_suffix <- function(x) {
  n_ack <- .qc_report_n_acknowledged(x)
  if (n_ack > 0L) sprintf(", %d acknowledged", n_ack) else ""
}

# Build the report as a character vector of lines. Pure: no side effects, so
# tests can assert on exact strings without capturing conditions. Reads only
# attributes and the `check`/`severity` columns, and tolerates the NULL
# attributes left by an object built by a bare qc_check_* function.
.qc_report_lines <- function(x) {
  table_id <- attr(x, "table_id")
  n_rows <- attr(x, "n_rows")
  checks_run <- attr(x, "checks_run")
  checks_skipped <- attr(x, "checks_skipped")
  stale_registries <- attr(x, "stale_registries")
  rules_schema <- attr(x, "rules_schema")

  # `table_id` may be a vector: new_qc_issues() accepts one result standing
  # for several tables.
  label <- if (length(table_id) > 0) {
    .qc_report_join(table_id)
  } else {
    "<unknown table>"
  }
  if (is.null(n_rows)) {
    n_rows <- nrow(x)
  }

  lines <- sprintf(
    "QC: %s (%d rows, %d checks)",
    label,
    as.integer(n_rows),
    length(checks_run)
  )

  # One line per check, in dispatch order (the attribute preserves it). A check
  # with zero rows is a pass: .qc_status() already returns "pass" for that.
  # So is a check whose issues are all acknowledged, since .qc_status()
  # ignores those; the count still shows them.
  for (nm in checks_run) {
    rows <- x[!is.na(x$check) & x$check == nm, , drop = FALSE]
    n_issues <- nrow(rows)
    status <- toupper(.qc_status(rows))
    line <- sprintf(
      "  %-*s  %s",
      .qc_report_label_width,
      status,
      nm
    )
    if (n_issues > 0) {
      line <- sprintf(
        "%s (%d issue%s%s)",
        line,
        n_issues,
        if (n_issues == 1) "" else "s",
        .qc_report_ack_suffix(rows)
      )
    }
    lines <- c(lines, line)
  }

  if (length(checks_skipped) > 0) {
    lines <- c(lines, paste0("  skipped: ", .qc_report_join(checks_skipped)))
  }
  # Rules served from the package's offline snapshot. Anything added to
  # marinegeo-metadata since the package was built is simply not in them, and
  # an unloaded rule table looks exactly like a table with no rules -- so this
  # line is the difference between "passed" and "never checked".
  if (length(stale_registries) > 0) {
    lines <- c(
      lines,
      paste0(
        "  offline rules: ",
        .qc_report_join(stale_registries),
        " (stale; see utl_mg_registry_status())"
      )
    )
  }

  # Footer. Nothing having run is not a pass — it is the case this whole report
  # exists to make visible.
  if (length(checks_run) == 0) {
    return(.qc_report_stamp(
      c(lines, "Status: NOT CHECKED - no checks ran"),
      rules_schema
    ))
  }

  n_issues <- nrow(x)
  if (n_issues == 0) {
    lines <- c(lines, "Status: PASS - no issues")
  } else {
    n_checks <- length(unique(x$check[!is.na(x$check)]))
    lines <- c(
      lines,
      sprintf(
        "Status: %s - %d issue%s across %d check%s%s",
        toupper(.qc_status(x)),
        n_issues,
        if (n_issues == 1) "" else "s",
        n_checks,
        if (n_checks == 1) "" else "s",
        .qc_report_ack_suffix(x)
      )
    )
  }
  .qc_report_stamp(lines, rules_schema)
}

# Stamp the schema version onto the footer -- the last line, whichever of the
# three it is -- so the rules behind a verdict are read in the same glance as
# the verdict. A bare qc_check_*() result has no `rules_schema` attribute and is
# left exactly as it was.
.qc_report_stamp <- function(lines, rules_schema) {
  if (
    length(lines) == 0 || length(rules_schema) != 1 || !nzchar(rules_schema)
  ) {
    return(lines)
  }
  lines[[length(lines)]] <- paste0(
    lines[[length(lines)]],
    " (",
    rules_schema,
    ")"
  )
  lines
}

# Emit the report. One message() for the whole block keeps it a single
# condition object — tidier in logs, simpler to assert on. Returns `x`
# invisibly so it can be dropped into a pipeline without altering the result.
.qc_report <- function(x, verbose = TRUE) {
  if (isTRUE(verbose)) {
    message(paste(.qc_report_lines(x), collapse = "\n"))
  }
  invisible(x)
}
