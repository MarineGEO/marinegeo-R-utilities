.ann_tid <- "oyster-annotations"

.ann_tables <- list(
  "oyster-count-monitoring-v1" = data.frame(
    table_id = "oyster-count-monitoring-v1",
    row_uuid = c("u1", "u2", "u3"),
    sample_event_id = c("E1", "E1", "E2"),
    transect = c(1, 2, 1),
    count = c(10, 12, 9),
    stringsAsFactors = FALSE
  ),
  "oyster-transect-metadata-monitoring-v1" = data.frame(
    table_id = "oyster-transect-metadata-monitoring-v1",
    row_uuid = c("t1", "t2"),
    sample_event_id = c("E1", "E2"),
    transect = c(1, 1),
    stringsAsFactors = FALSE
  )
)

.ann <- function(keys, ..., type = "data_note") {
  utl_mg_new_annotation(
    keys,
    annotation_type = type,
    comment = "test",
    author = "tester",
    ...
  )
}

# Build an annotations table with a hand-written selector, bypassing the
# constructor's validation (as a hand-edited CSV would).
.raw_ann <- function(
  selector,
  type = "data_note",
  rule_id = NA,
  column_name = NA,
  status = "active"
) {
  a <- .ann(list(sample_event_id = "E1"))
  a$selector <- selector
  a$annotation_type <- type
  a$rule_id <- rule_id
  a$column_name <- column_name
  a$status <- status
  a
}

test_that("a clean annotations table passes", {
  anns <- dplyr::bind_rows(
    .ann(list(sample_event_id = "E1")),
    .ann(
      list(row_uuid = "u3"),
      table_id = "oyster-count-monitoring-v1",
      column_name = "count"
    ),
    .ann(
      list(sample_event_id = "E2", transect = 1),
      type = "qc_waiver",
      rule_id = "r1"
    )
  )
  out <- qc_check_annotations(anns, .ann_tid, tables = .ann_tables)
  expect_qc_issues(out)
  expect_identical(nrow(out), 0L)
  expect_identical(qc_status(out), "pass")
  expect_identical(attr(out, "table_id"), .ann_tid)
  expect_null(attr(out, "checks_skipped"))
})

test_that("malformed selectors fail", {
  out <- qc_check_annotations(.raw_ann("sample_event_id"), .ann_tid)
  expect_identical(out$issue, "malformed_selector")
  expect_identical(out$severity, "fail")
  expect_identical(out$row, 1L)
  expect_identical(out$column, "selector")
})

test_that("unknown selector keys fail, using the protocol's columns", {
  out <- qc_check_annotations(.raw_ann("not_a_column=1"), .ann_tid)
  expect_identical(out$issue, "unknown_selector_key")
  expect_match(out$detail, "not_a_column")
  # A real column, but in another protocol
  out <- qc_check_annotations(.raw_ann("panel_id=P1"), .ann_tid)
  expect_identical(out$issue, "unknown_selector_key")
  # The annotations table's own columns are not legal keys
  out <- qc_check_annotations(.raw_ann("author=x"), .ann_tid)
  expect_identical(out$issue, "unknown_selector_key")
})

test_that("non-canonical selectors warn with the canonical form", {
  out <- qc_check_annotations(
    .raw_ann("transect=1;sample_event_id=E1"),
    .ann_tid
  )
  expect_identical(out$issue, "non_canonical_selector")
  expect_identical(out$severity, "warn")
  expect_match(out$detail, "sample_event_id=E1;transect=1", fixed = TRUE)

  # A selector value is only a string: "1.0" is canonical as written, but
  # never matches a numeric transect (formatted "1"), so it surfaces as an
  # orphan once the data is supplied.
  out <- qc_check_annotations(.raw_ann("transect=1.0"), .ann_tid)
  expect_identical(nrow(out), 0L)
  out <- qc_check_annotations(
    .raw_ann("transect=1.0"),
    .ann_tid,
    tables = .ann_tables
  )
  expect_identical(out$issue, "orphan_annotation")
})

test_that("row_uuid without table_id warns", {
  out <- qc_check_annotations(.raw_ann("row_uuid=u1"), .ann_tid)
  expect_identical(out$issue, "row_uuid_without_table_id")
  expect_identical(out$severity, "warn")
})

test_that("rule_id is only allowed on a qc_waiver", {
  out <- qc_check_annotations(
    .raw_ann("sample_event_id=E1", type = "data_note", rule_id = "r1"),
    .ann_tid
  )
  expect_identical(out$issue, "rule_id_not_waiver")
  expect_identical(out$column, "rule_id")
  expect_identical(out$value, "r1")

  out <- qc_check_annotations(
    .raw_ann("sample_event_id=E1", type = "qc_waiver", rule_id = "r1"),
    .ann_tid
  )
  expect_identical(nrow(out), 0L)
})

test_that("orphans warn, and only when tables are supplied", {
  orphan <- .ann(
    list(row_uuid = "gone"),
    table_id = "oyster-count-monitoring-v1"
  )

  out <- qc_check_annotations(orphan, .ann_tid)
  expect_identical(nrow(out), 0L)
  expect_setequal(
    attr(out, "checks_skipped"),
    c("unknown_column_name", "orphan_annotation")
  )

  out <- qc_check_annotations(orphan, .ann_tid, tables = .ann_tables)
  expect_identical(out$issue, "orphan_annotation")
  expect_identical(out$severity, "warn")
  expect_match(out$detail, orphan$annotation_id, fixed = TRUE)
})

test_that("an orphan is judged only against tables it applies to", {
  # Names a table that was not supplied: not judged
  other <- .ann(list(row_uuid = "x"), table_id = "oyster-height-monitoring-v1")
  out <- qc_check_annotations(other, .ann_tid, tables = .ann_tables)
  expect_identical(nrow(out), 0L)

  # No table_id key, but matches only in the transect table: not an orphan
  t_only <- .ann(list(sample_event_id = "E2", transect = 1))
  out <- qc_check_annotations(
    t_only,
    .ann_tid,
    tables = .ann_tables["oyster-transect-metadata-monitoring-v1"]
  )
  expect_identical(nrow(out), 0L)
})

test_that("retracted annotations are not reported as orphans", {
  a <- .ann(
    list(row_uuid = "gone"),
    table_id = "oyster-count-monitoring-v1",
    status = "retracted"
  )
  out <- qc_check_annotations(a, .ann_tid, tables = .ann_tables)
  expect_identical(nrow(out), 0L)
})

test_that("pending annotations are not reported as orphans", {
  a <- .ann(
    list(row_uuid = "not-published-yet"),
    table_id = "oyster-count-monitoring-v1",
    status = "pending"
  )
  out <- qc_check_annotations(a, .ann_tid, tables = .ann_tables)
  expect_identical(nrow(out), 0L)
})

test_that("pending annotations still get the syntax checks", {
  a <- .raw_ann("not a selector", status = "pending")
  out <- qc_check_annotations(a, .ann_tid)
  expect_true("malformed_selector" %in% out$issue)
})

test_that("column_name must be in a table the selector applies to", {
  a <- .ann(
    list(sample_event_id = "E1"),
    table_id = "oyster-transect-metadata-monitoring-v1",
    column_name = "count"
  )
  out <- qc_check_annotations(a, .ann_tid, tables = .ann_tables)
  expect_identical(out$issue, "unknown_column_name")
  expect_identical(out$value, "count")

  b <- .ann(list(sample_event_id = "E1"), column_name = "count")
  expect_identical(
    nrow(qc_check_annotations(b, .ann_tid, tables = .ann_tables)),
    0L
  )
})

test_that("several problems on several rows are all reported", {
  anns <- dplyr::bind_rows(
    .raw_ann("bogus"),
    .raw_ann("sample_event_id=E1", rule_id = "r1"),
    .ann(list(row_uuid = "gone"), table_id = "oyster-count-monitoring-v1")
  )
  out <- qc_check_annotations(anns, .ann_tid, tables = .ann_tables)
  expect_identical(out$row, 1:3)
  expect_identical(
    out$issue,
    c("malformed_selector", "rule_id_not_waiver", "orphan_annotation")
  )
  expect_identical(qc_status(out), "fail")
})

test_that("bad arguments error", {
  a <- .ann(list(sample_event_id = "E1"))
  expect_error(qc_check_annotations(a, "no-such-annotations"), "not defined")
  expect_error(qc_check_annotations(a[, 1:3], .ann_tid), "missing column")
  expect_error(
    qc_check_annotations(a, .ann_tid, tables = .ann_tables[[1]]),
    "named list"
  )
  expect_error(
    qc_check_annotations(a, .ann_tid, tables = list(x = 1)),
    "data frame"
  )
})

test_that("every registered annotations table shares a protocol with its L2 tables", {
  # The legal keys come from the annotations table's protocol. A protocol name
  # that disagrees with its L2 tables' (e.g. data_index's "Fouling Panel
  # Monitoring" vs database_structure's "Fouling Community Monitoring") leaves
  # no legal keys, and every selector fails.
  ds <- .mg_get_registry_table("database_structure")
  ids <- unique(ds$table_id[grepl("-annotations$", ds$table_id)])
  expect_gt(length(ids), 0L)
  for (tid in ids) {
    expect_true(
      "sample_event_id" %in% .annotation_legal_keys(tid),
      info = tid
    )
  }
})
