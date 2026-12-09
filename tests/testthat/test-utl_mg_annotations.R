# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------

.ann_count <- data.frame(
  table_id = "oyster-count-monitoring-v1",
  row_uuid = c("u1", "u2", "u3", "u4"),
  partner_code = "USA-CHC",
  sample_event_id = c("E1", "E1", "E1", "E2"),
  transect = c(1, 1, 2, 1),
  quadrat = c(1L, 2L, 1L, 1L),
  count = c(10, 12, 9, 4),
  stringsAsFactors = FALSE
)

.ann_transect <- data.frame(
  table_id = "oyster-transect-metadata-monitoring-v1",
  row_uuid = c("t1", "t2", "t3"),
  partner_code = "USA-CHC",
  sample_event_id = c("E1", "E1", "E2"),
  transect = c(1, 2, 1),
  stringsAsFactors = FALSE
)

.note <- function(keys, ..., type = "data_note") {
  utl_mg_new_annotation(
    keys,
    annotation_type = type,
    comment = "test",
    author = "tester",
    ...
  )
}

# ---------------------------------------------------------------------------
# Selector grammar
# ---------------------------------------------------------------------------

test_that("format_selector sorts keys and round-trips through parse", {
  s <- utl_mg_format_selector(list(
    transect = 1,
    sample_event_id = "E1",
    table_id = "t"
  ))
  expect_identical(s, "sample_event_id=E1;table_id=t;transect=1")
  expect_identical(
    utl_mg_parse_selector(s),
    c(sample_event_id = "E1", table_id = "t", transect = "1")
  )
})

test_that("reserved characters are escaped and survive the round trip", {
  keys <- c(
    input_filename = "a;b=c.csv",
    weird = "back\\slash",
    trailing = "ends\\",
    mixed = "\\;=\\="
  )
  s <- utl_mg_format_selector(keys)
  back <- utl_mg_parse_selector(s)
  expect_identical(back[names(keys)], keys)
  expect_identical(utl_mg_format_selector(back), s)
})

test_that("numbers have one canonical form", {
  expect_identical(utl_mg_format_selector(list(transect = 1L)), "transect=1")
  expect_identical(utl_mg_format_selector(list(transect = 1.0)), "transect=1")
  expect_identical(utl_mg_format_selector(list(x = 2.50)), "x=2.5")
  expect_identical(utl_mg_format_selector(list(x = 1e6)), "x=1000000")
  expect_identical(
    utl_mg_format_selector(list(d = as.Date("2026-05-01"))),
    "d=2026-05-01"
  )
})

test_that("key order is locale-independent (byte order)", {
  expect_identical(
    utl_mg_format_selector(list(b = "1", B = "2", a = "3")),
    "B=2;a=3;b=1"
  )
})

test_that("format_selector rejects bad input", {
  expect_error(utl_mg_format_selector(list()), "empty")
  expect_error(utl_mg_format_selector(list("x")), "named")
  expect_error(utl_mg_format_selector(c(a = "1", a = "2")), "Duplicate")
  expect_error(utl_mg_format_selector(list(a = NA)), "NA or empty")
  expect_error(utl_mg_format_selector(list(a = "")), "NA or empty")
  expect_error(utl_mg_format_selector(list(a = 1:2)), "length 1")
})

test_that("parse_selector rejects malformed strings", {
  for (s in c("a", "a=", "=1", "a=1;", "a=1;;b=2", "a=1=2", "a=1;a=2")) {
    expect_error(utl_mg_parse_selector(s), "Malformed", info = s)
  }
  expect_error(utl_mg_parse_selector(NA_character_), "single non-empty")
  expect_error(utl_mg_parse_selector(c("a=1", "b=2")), "single non-empty")
})

# ---------------------------------------------------------------------------
# Constructor
# ---------------------------------------------------------------------------

test_that("new_annotation returns one row in schema order", {
  a <- .note(list(sample_event_id = "E1"), created_date = "2026-05-01")
  expect_s3_class(a, "tbl_df")
  expect_identical(names(a), .annotation_columns)
  expect_identical(nrow(a), 1L)
  expect_identical(a$selector, "sample_event_id=E1")
  expect_identical(a$created_date, "2026-05-01")
  expect_identical(a$status, "active")
  expect_true(is.na(a$column_name))
  expect_true(is.na(a$rule_id))
  expect_match(
    a$annotation_id,
    "^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$"
  )
})

test_that("annotation ids are unique and do not touch the RNG", {
  set.seed(1)
  before <- .Random.seed
  ids <- vapply(
    1:50,
    function(i) .note(list(sample_event_id = "E1"))$annotation_id,
    ""
  )
  expect_false(anyDuplicated(ids) > 0)
  expect_identical(.Random.seed, before)
})

test_that("row_uuid selectors must carry table_id", {
  expect_error(.note(list(row_uuid = "u1")), "table_id")
  a <- .note(list(row_uuid = "u1"), table_id = "oyster-count-monitoring-v1")
  expect_identical(
    a$selector,
    "row_uuid=u1;table_id=oyster-count-monitoring-v1"
  )
  b <- .note(list(row_uuid = "u1", table_id = "oyster-count-monitoring-v1"))
  expect_identical(a$selector, b$selector)
})

test_that("table_id argument must agree with a table_id key", {
  expect_error(
    .note(list(table_id = "a", sample_event_id = "E1"), table_id = "b"),
    "disagrees"
  )
})

test_that("new_annotation validates type, status, rule_id, comment, author", {
  expect_error(.note(list(a = "1"), type = "nope"), "annotation_type")
  expect_error(.note(list(a = "1"), status = "deleted"), "status")
  expect_error(.note(list(a = "1"), rule_id = "r1"), "qc_waiver")
  expect_identical(
    .note(list(a = "1"), rule_id = "r1", type = "qc_waiver")$rule_id,
    "r1"
  )
  expect_error(
    utl_mg_new_annotation(
      list(a = "1"),
      "data_note",
      comment = " ",
      author = "x"
    ),
    "comment"
  )
  expect_error(
    utl_mg_new_annotation(
      list(a = "1"),
      "data_note",
      comment = "c",
      author = NA
    ),
    "author"
  )
})

test_that("the type vocabulary agrees with controlled_vocabularies", {
  cv <- .mg_get_registry_table("controlled_vocabularies")
  expect_setequal(
    cv$value[cv$column_id == "annotation_type"],
    .annotation_types()$annotation_type
  )
  expect_setequal(
    cv$value[cv$column_id == "annotation_status"],
    .annotation_statuses
  )
})

test_that("the column order agrees with database_structure", {
  ds <- .mg_get_registry_table("database_structure")
  ids <- unique(ds$table_id[grepl("-annotations$", ds$table_id)])
  expect_gt(length(ids), 0L)
  for (tid in ids) {
    expect_identical(
      ds$column_name[ds$table_id == tid],
      .annotation_columns,
      info = tid
    )
  }
})

# ---------------------------------------------------------------------------
# Resolution
# ---------------------------------------------------------------------------

test_that("row scope matches exactly one row", {
  a <- .note(list(row_uuid = "u3"), table_id = "oyster-count-monitoring-v1")
  r <- utl_mg_resolve_annotations(a, .ann_count)
  expect_identical(r$row, 3L)
  expect_identical(r$row_uuid, "u3")
  expect_identical(r$table_id, "oyster-count-monitoring-v1")
  expect_identical(
    names(r),
    c("annotation_id", "table_id", "row", "row_uuid", "column_name")
  )
})

test_that("sample-event scope matches every row of the event", {
  a <- .note(list(sample_event_id = "E1"))
  expect_identical(utl_mg_resolve_annotations(a, .ann_count)$row, 1:3)
})

test_that("multi-key scope matches the intersection, numbers as strings", {
  a <- .note(list(sample_event_id = "E1", transect = 1))
  r <- utl_mg_resolve_annotations(a, .ann_count)
  expect_identical(r$row_uuid, c("u1", "u2"))
  # An integer column matches the same selector value
  q <- .note(list(quadrat = 2))
  expect_identical(utl_mg_resolve_annotations(q, .ann_count)$row_uuid, "u2")
})

test_that("a selector without table_id applies across tables that have its keys", {
  a <- .note(list(sample_event_id = "E1", transect = 2))
  expect_identical(utl_mg_resolve_annotations(a, .ann_count)$row_uuid, "u3")
  expect_identical(utl_mg_resolve_annotations(a, .ann_transect)$row_uuid, "t2")

  # A key the table does not have: the annotation does not apply at all
  b <- .note(list(sample_event_id = "E1", quadrat = 1))
  expect_identical(nrow(utl_mg_resolve_annotations(b, .ann_transect)), 0L)
  expect_identical(
    utl_mg_resolve_annotations(b, .ann_count)$row_uuid,
    c("u1", "u3")
  )
})

test_that("a table_id key limits the annotation to that table", {
  a <- .note(
    list(sample_event_id = "E1"),
    table_id = "oyster-count-monitoring-v1"
  )
  expect_identical(nrow(utl_mg_resolve_annotations(a, .ann_count)), 3L)
  expect_identical(nrow(utl_mg_resolve_annotations(a, .ann_transect)), 0L)
})

test_that("row_uuid collision across tables is resolved by table_id", {
  # Two tables hashing the same identity columns give a row the same uuid
  biomass <- data.frame(table_id = "fouling-biomass-v1", row_uuid = "same")
  panel <- data.frame(table_id = "fouling-panel-metadata-v1", row_uuid = "same")
  a <- .note(list(row_uuid = "same"), table_id = "fouling-biomass-v1")
  expect_identical(nrow(utl_mg_resolve_annotations(a, biomass)), 1L)
  expect_identical(nrow(utl_mg_resolve_annotations(a, panel)), 0L)
})

test_that("several annotations resolve together, grouped by key set", {
  anns <- dplyr::bind_rows(
    .note(list(sample_event_id = "E1")),
    .note(list(sample_event_id = "E2")),
    .note(
      list(row_uuid = "u2"),
      table_id = "oyster-count-monitoring-v1",
      column_name = "count"
    ),
    .note(list(sample_event_id = "E9"))
  )
  r <- utl_mg_resolve_annotations(anns, .ann_count)
  expect_identical(nrow(r), 5L)
  expect_setequal(unique(r$annotation_id), anns$annotation_id[1:3])
  expect_identical(
    r$column_name[r$annotation_id == anns$annotation_id[3]],
    "count"
  )
})

test_that("retracted annotations are ignored unless asked for", {
  a <- .note(list(sample_event_id = "E2"), status = "retracted")
  expect_identical(nrow(utl_mg_resolve_annotations(a, .ann_count)), 0L)
  expect_identical(
    nrow(utl_mg_resolve_annotations(a, .ann_count, include_retracted = TRUE)),
    1L
  )
})

test_that("pending annotations are created and resolved like active ones", {
  a <- .note(list(sample_event_id = "E2"), status = "pending")
  expect_identical(a$status, "pending")
  expect_identical(utl_mg_resolve_annotations(a, .ann_count)$row, 4L)
})

test_that(".annotation_is_live counts pending only when asked", {
  st <- c("active", NA, "pending", "retracted")
  expect_identical(.annotation_is_live(st), c(TRUE, TRUE, FALSE, FALSE))
  expect_identical(
    .annotation_is_live(st, include_pending = TRUE),
    c(TRUE, TRUE, TRUE, FALSE)
  )
})

test_that("NA never matches", {
  d <- .ann_count
  d$sample_event_id[1] <- NA
  a <- .note(list(sample_event_id = "E1"))
  expect_identical(utl_mg_resolve_annotations(a, d)$row, 2:3)
})

test_that("an orphan appears when an identity value is corrected", {
  a <- .note(list(row_uuid = "u1"), table_id = "oyster-count-monitoring-v1")
  d <- .ann_count
  d$row_uuid[1] <- "u1-recomputed"
  expect_identical(nrow(utl_mg_resolve_annotations(a, d)), 0L)
})

test_that("malformed selectors are skipped with a warning", {
  a <- .note(list(sample_event_id = "E1"))
  bad <- a
  bad$annotation_id <- "bad"
  bad$selector <- "nonsense"
  expect_warning(
    r <- utl_mg_resolve_annotations(dplyr::bind_rows(a, bad), .ann_count),
    "bad"
  )
  expect_identical(nrow(r), 3L)
})

test_that("table_id is taken from data or the argument", {
  a <- .note(list(sample_event_id = "E2"), table_id = "x-v1")
  no_id <- .ann_count[, setdiff(names(.ann_count), "table_id")]
  expect_error(utl_mg_resolve_annotations(a, no_id), "supply `table_id")
  r <- utl_mg_resolve_annotations(a, no_id, table_id = "x-v1")
  expect_identical(r$table_id, "x-v1")
  expect_identical(nrow(r), 1L)
  expect_error(
    utl_mg_resolve_annotations(a, .ann_count, table_id = "x-v1"),
    "disagrees"
  )
})

test_that("data without row_uuid resolves with NA row_uuid", {
  a <- .note(list(sample_event_id = "E2"))
  d <- .ann_count[, setdiff(names(.ann_count), "row_uuid")]
  r <- utl_mg_resolve_annotations(a, d)
  expect_identical(r$row, 4L)
  expect_true(is.na(r$row_uuid))
})

test_that("empty inputs give an empty, typed result", {
  a <- .note(list(sample_event_id = "E1"))
  r <- utl_mg_resolve_annotations(a[0, ], .ann_count)
  expect_identical(nrow(r), 0L)
  expect_type(r$row, "integer")
  expect_identical(
    nrow(utl_mg_resolve_annotations(a, .ann_count[0, ], table_id = "t")),
    0L
  )
})

test_that("resolve rejects bad annotation input", {
  expect_error(utl_mg_resolve_annotations(list(), .ann_count), "data frame")
  expect_error(
    utl_mg_resolve_annotations(data.frame(annotation_id = "a"), .ann_count),
    "missing column"
  )
})
