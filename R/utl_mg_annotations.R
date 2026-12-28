# ---------------------------------------------------------------------------
# Annotations: a sidecar table of notes about L2 data.
#
# Each L2 repo holds
# `L2-data/<habitat>-annotations/<partner_code>_annotations.csv`, registered
# per repo (e.g. `oyster-annotations`). An annotation points at L2 rows
# through a `selector`: a canonical `col=value;col=value` string, keys sorted
# and AND-joined. A selector can name one row
# (`row_uuid` + `table_id`), a whole sample event, or any combination of
# columns. A selector without a `table_id` key applies to every table that has
# all of its keys.
#
# This file holds the selector grammar, the constructor, and resolution
# (annotation -> matched rows). Validation is `qc_check_annotations()` in
# R/qc_mg_check_annotations.R.
# ---------------------------------------------------------------------------

# Column order of the annotations schema. Must agree with the
# `*-annotations` rows of `database_structure` in marinegeo-metadata.
.annotation_columns <- c(
  "annotation_id",
  "selector",
  "column_name",
  "annotation_type",
  "rule_id",
  "comment",
  "author",
  "created_date",
  "status"
)

# `pending` is an annotation written at L1, before the data is published. It
# is reviewed at L2 and either promoted to `active` or deleted from the file.
.annotation_statuses <- c("active", "pending", "retracted")

# Which annotations are in force: `active` (or a blank status, read as
# active), plus `pending` when `include_pending` is TRUE. Retracted
# annotations never are.
.annotation_is_live <- function(status, include_pending = FALSE) {
  status <- as.character(status)
  is.na(status) | status == "active" | (include_pending & status == "pending")
}

# Annotation type behavior, authored in code like the aggregation checks.
#
# The type *values* also live in `controlled_vocabularies` (column_id
# `annotation_type`) in marinegeo-metadata, so qc_run() on an annotations table
# validates the column. That table only holds column_id/value pairs, so the
# behavior lives here. A test keeps the two lists in step.
#
# acknowledges_qc  A matching annotation marks a QC issue as acknowledged.
# public           Shipped with the data on export / publication.
# l3_action        What the L2 -> L3 step does with the annotated rows:
#                  "retain" (carry the note only), "flag" (add to an
#                  annotation_flags column), or "exclude" (drop the rows).
.annotation_types <- function() {
  tibble::tribble(
    ~annotation_type     , ~acknowledges_qc , ~public , ~l3_action , ~description                                                    ,
    "protocol_deviation" , FALSE            , TRUE    , "flag"     , "The protocol was not followed as written."                     ,
    "qc_waiver"          , TRUE             , FALSE   , "retain"   , "A failing QC result that won't or can't be fixed, and why."    ,
    "data_note"          , FALSE            , TRUE    , "retain"   , "General context about the data."                               ,
    "suspect_value"      , FALSE            , TRUE    , "flag"     , "A value is doubtful but has not been changed."                 ,
    "correction_note"    , FALSE            , FALSE   , "retain"   , "Records a correction made to the data, and its justification."
  )
}

# ---------------------------------------------------------------------------
# Selector grammar
# ---------------------------------------------------------------------------

# `\`, `;` and `=` inside keys or values are escaped with a backslash.
.selector_escape <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub(";", "\\;", x, fixed = TRUE)
  gsub("=", "\\=", x, fixed = TRUE)
}

# Data values -> the string form used in selectors. Numbers lose trailing zeros
# and never use scientific notation (so 51, 51L and 51.0 all give "51"); Dates
# are ISO 8601; everything else goes through as.character(). NA stays NA.
.selector_value <- function(x) {
  if (is.numeric(x)) {
    out <- trimws(formatC(x, format = "fg", digits = 15))
    out[is.na(x)] <- NA_character_
    out
  } else {
    as.character(x)
  }
}

#' Format and parse annotation selectors
#'
#' @description
#' A selector names the L2 rows an annotation applies to, as a canonical
#' string of `key=value` pairs joined by `;`. Every pair must match (AND).
#' `utl_mg_format_selector()` builds one from named values;
#' `utl_mg_parse_selector()` turns one back into a named character vector.
#'
#' The canonical form makes two selectors that mean the same thing compare
#' equal as strings, and keeps an annotations CSV readable in a git diff:
#'
#' * Keys are sorted (byte order, so the result does not depend on locale).
#' * A backslash, `;` or `=` inside a key or value is escaped with a backslash.
#' * Numbers are written without trailing zeros or scientific notation, so
#'   `transect = 1` and `transect = 1L` both give `transect=1`. Dates are
#'   written as ISO 8601.
#'
#' @param keys A named list or named vector of length-1 values, e.g.
#'   `list(sample_event_id = "USA-CHC_BCO-001_2026", transect = 1)`. Names
#'   must be unique and non-empty, and no value may be `NA` or `""`.
#' @param selector A single selector string.
#'
#' @return `utl_mg_format_selector()` returns a single string.
#'   `utl_mg_parse_selector()` returns a named character vector, in the order
#'   the keys appear in `selector`. It errors on a string that is not a valid
#'   selector.
#'
#' @seealso [utl_mg_new_annotation()], [utl_mg_resolve_annotations()]
#'
#' @export
#'
#' @examples
#' s <- utl_mg_format_selector(list(
#'   table_id = "oyster-count-monitoring-v1",
#'   sample_event_id = "USA-CHC_BCO-001_2026",
#'   transect = 1
#' ))
#' s
#' utl_mg_parse_selector(s)
#'
#' # Reserved characters survive the round trip
#' utl_mg_parse_selector(utl_mg_format_selector(c(input_filename = "a;b=c.csv")))
utl_mg_format_selector <- function(keys) {
  if (length(keys) == 0L) {
    stop("`keys` must not be empty.", call. = FALSE)
  }
  nms <- names(keys)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    stop("Every element of `keys` must be named.", call. = FALSE)
  }
  if (anyDuplicated(nms)) {
    stop(
      "Duplicate selector key(s): ",
      paste(unique(nms[duplicated(nms)]), collapse = ", "),
      call. = FALSE
    )
  }
  if (any(lengths(keys) != 1L)) {
    stop(
      "Each selector value must have length 1 (key: ",
      paste(nms[lengths(keys) != 1L], collapse = ", "),
      ").",
      call. = FALSE
    )
  }
  # Element by element, so a list mixing numbers and strings keeps each
  # number's canonical form instead of being coerced together by unlist().
  vals <- vapply(
    as.list(keys),
    function(v) .selector_value(if (is.factor(v)) as.character(v) else v),
    character(1)
  )
  bad <- is.na(vals) | !nzchar(vals)
  if (any(bad)) {
    stop(
      "Selector values cannot be NA or empty (key: ",
      paste(nms[bad], collapse = ", "),
      ").",
      call. = FALSE
    )
  }
  ord <- order(nms, method = "radix")
  paste0(
    .selector_escape(nms[ord]),
    "=",
    .selector_escape(vals[ord]),
    collapse = ";"
  )
}

#' @rdname utl_mg_format_selector
#' @export
utl_mg_parse_selector <- function(selector) {
  if (
    !is.character(selector) ||
      length(selector) != 1L ||
      is.na(selector) ||
      !nzchar(selector)
  ) {
    stop("`selector` must be a single non-empty string.", call. = FALSE)
  }
  # Swap each escape sequence for a control-character placeholder, split on
  # the now-unambiguous separators, then restore. Escapes are replaced left to
  # right, so `\\;` (an escaped backslash, then a separator) is read correctly.
  s <- gsub("\\\\", "\001", selector, fixed = TRUE)
  s <- gsub("\\;", "\002", s, fixed = TRUE)
  s <- gsub("\\=", "\003", s, fixed = TRUE)
  restore <- function(x) {
    x <- gsub("\003", "=", x, fixed = TRUE)
    x <- gsub("\002", ";", x, fixed = TRUE)
    gsub("\001", "\\", x, fixed = TRUE)
  }
  pairs <- strsplit(s, ";", fixed = TRUE)[[1]]
  kv <- strsplit(pairs, "=", fixed = TRUE)
  # strsplit drops a trailing empty field, so "key=" splits to length 1 and is
  # rejected along with "key" and "a=b=c". A trailing ";" would be dropped the
  # same way, so it is tested for directly.
  if (length(pairs) == 0L || any(lengths(kv) != 2L) || endsWith(s, ";")) {
    stop("Malformed selector: '", selector, "'", call. = FALSE)
  }
  keys <- restore(vapply(kv, `[`, "", 1L))
  vals <- restore(vapply(kv, `[`, "", 2L))
  if (any(!nzchar(keys)) || any(!nzchar(vals)) || anyDuplicated(keys)) {
    stop("Malformed selector: '", selector, "'", call. = FALSE)
  }
  stats::setNames(vals, keys)
}

# NULL for a string that does not parse, instead of an error.
.selector_try_parse <- function(selector) {
  if (is.na(selector)) {
    return(NULL)
  }
  tryCatch(utl_mg_parse_selector(selector), error = function(e) NULL)
}

# Does `selector` parse and re-format to exactly itself?
.selector_is_canonical <- function(selector) {
  keys <- .selector_try_parse(selector)
  !is.null(keys) && identical(utl_mg_format_selector(keys), selector)
}

# ---------------------------------------------------------------------------
# Constructor
# ---------------------------------------------------------------------------

# A version 4-format UUID. The bytes are a hash of the clock (to the
# microsecond), the process id, the host and a per-session counter, so ids are
# unique across calls and sessions. The R RNG is deliberately not used: drawing
# from it would shift a caller's seeded random stream. Uniqueness is all that
# matters here; it is not a security token.
.mg_uuid_state <- new.env(parent = emptyenv())
.mg_uuid_state$n <- 0

.mg_uuid_v4 <- function() {
  .mg_uuid_state$n <- .mg_uuid_state$n + 1
  seed <- paste(
    format(Sys.time(), "%Y%m%d%H%M%OS6"),
    Sys.getpid(),
    Sys.info()[["nodename"]],
    .mg_uuid_state$n,
    sep = "|"
  )
  h <- strsplit(digest::digest(seed, algo = "sha256", serialize = FALSE), "")[[
    1
  ]][1:32]
  h[13] <- "4"
  h[17] <- c("8", "9", "a", "b")[strtoi(h[17], 16L) %% 4L + 1L]
  paste0(
    paste(h[1:8], collapse = ""),
    "-",
    paste(h[9:12], collapse = ""),
    "-",
    paste(h[13:16], collapse = ""),
    "-",
    paste(h[17:20], collapse = ""),
    "-",
    paste(h[21:32], collapse = "")
  )
}

.blank_to_na <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x) || !nzchar(trimws(x))) {
    NA_character_
  } else {
    as.character(x)
  }
}

#' Create an annotation
#'
#' @description
#' Builds one validated annotation as a one-row tibble in the annotations
#' column order, ready to append to a partner's
#' `L2-data/<habitat>-annotations/<partner_code>_annotations.csv`.
#'
#' @param keys A named list or vector of selector keys, e.g.
#'   `list(sample_event_id = "USA-CHC_BCO-001_2026")`. See
#'   [utl_mg_format_selector()].
#' @param annotation_type One of `"protocol_deviation"`, `"qc_waiver"`,
#'   `"data_note"`, `"suspect_value"` or `"correction_note"`.
#' @param comment Free text explaining the annotation. Required.
#' @param author Who wrote the annotation. Required.
#' @param table_id The L2 table the annotation is about. Added to the selector
#'   as a `table_id` key. Required when `keys` contains `row_uuid` (unless
#'   `keys` already has a `table_id`), because `row_uuid` is not unique across
#'   tables: two tables that hash the same identity columns give the same row
#'   the same uuid. Leave it `NULL` for a selector that should apply to every
#'   table carrying its keys.
#' @param column_name Optional. The one L2 column the annotation is about.
#' @param rule_id Optional, and only allowed on a `"qc_waiver"`: limits the
#'   waiver to one QC rule (the `rule_id` of a [qc_issues] row).
#' @param created_date Date the annotation was written. Defaults to today.
#' @param status `"active"` (default), `"pending"` or `"retracted"`. A
#'   `"pending"` annotation is one written at L1, before the data is
#'   published; it is reviewed at L2 and either set to `"active"` or deleted.
#'   A pending `qc_waiver` only acknowledges QC issues when [qc_run()] is
#'   called with `include_pending_waivers = TRUE`.
#'
#' @return A one-row tibble with columns `annotation_id` (a new random UUID),
#'   `selector`, `column_name`, `annotation_type`, `rule_id`, `comment`,
#'   `author`, `created_date` (ISO 8601 string) and `status`. Optional fields
#'   left blank are `NA`.
#'
#' @seealso [utl_mg_resolve_annotations()] to find the rows an annotation
#'   matches, [qc_check_annotations()] to validate an annotations table.
#'
#' @export
#'
#' @examples
#' # A note on one row of one table
#' utl_mg_new_annotation(
#'   keys = list(row_uuid = "be9d0c1f"),
#'   table_id = "oyster-count-monitoring-v1",
#'   column_name = "count",
#'   annotation_type = "suspect_value",
#'   comment = "Count looks high for this quadrat size.",
#'   author = "A. Researcher"
#' )
#'
#' # A protocol deviation for a whole sample event, across every table
#' utl_mg_new_annotation(
#'   keys = list(sample_event_id = "USA-CHC_BCO-001_2026"),
#'   annotation_type = "protocol_deviation",
#'   comment = "Only two transects surveyed because of high water.",
#'   author = "A. Researcher"
#' )
utl_mg_new_annotation <- function(
  keys,
  annotation_type,
  comment,
  author,
  table_id = NULL,
  column_name = NA_character_,
  rule_id = NA_character_,
  created_date = Sys.Date(),
  status = "active"
) {
  keys <- as.list(keys)
  if (!is.null(table_id)) {
    if (!is.character(table_id) || length(table_id) != 1L || is.na(table_id)) {
      stop("`table_id` must be a single string.", call. = FALSE)
    }
    if ("table_id" %in% names(keys) && !identical(keys$table_id, table_id)) {
      stop(
        "`table_id` ('",
        table_id,
        "') disagrees with the selector's table_id key ('",
        keys$table_id,
        "').",
        call. = FALSE
      )
    }
    keys$table_id <- table_id
  }
  if ("row_uuid" %in% names(keys) && !"table_id" %in% names(keys)) {
    stop(
      "A selector that uses `row_uuid` must also identify the table, because ",
      "row_uuid is not unique across tables. Supply `table_id =`.",
      call. = FALSE
    )
  }

  types <- .annotation_types()$annotation_type
  if (
    !is.character(annotation_type) ||
      length(annotation_type) != 1L ||
      !annotation_type %in% types
  ) {
    stop(
      "`annotation_type` must be one of: ",
      paste(types, collapse = ", "),
      call. = FALSE
    )
  }
  if (!is.character(status) || length(status) != 1L) {
    stop("`status` must be a single string.", call. = FALSE)
  }
  if (!status %in% .annotation_statuses) {
    stop(
      "`status` must be one of: ",
      paste(.annotation_statuses, collapse = ", "),
      call. = FALSE
    )
  }
  rule_id <- .blank_to_na(rule_id)
  if (!is.na(rule_id) && annotation_type != "qc_waiver") {
    stop(
      "`rule_id` is only allowed on a `qc_waiver` annotation.",
      call. = FALSE
    )
  }
  if (is.na(.blank_to_na(comment))) {
    stop("`comment` is required.", call. = FALSE)
  }
  if (is.na(.blank_to_na(author))) {
    stop("`author` is required.", call. = FALSE)
  }
  created_date <- as.Date(created_date)
  if (length(created_date) != 1L || is.na(created_date)) {
    stop("`created_date` must be a single date.", call. = FALSE)
  }

  tibble::tibble(
    annotation_id = .mg_uuid_v4(),
    selector = utl_mg_format_selector(keys),
    column_name = .blank_to_na(column_name),
    annotation_type = annotation_type,
    rule_id = rule_id,
    comment = as.character(comment),
    author = as.character(author),
    created_date = format(created_date, "%Y-%m-%d"),
    status = status
  )
}

# ---------------------------------------------------------------------------
# Resolution
# ---------------------------------------------------------------------------

# Error unless `annotations` is a data frame carrying the columns `need`.
.check_annotations_arg <- function(annotations, need) {
  if (!is.data.frame(annotations)) {
    stop("`annotations` must be a data frame.", call. = FALSE)
  }
  missing <- setdiff(need, names(annotations))
  if (length(missing) > 0L) {
    stop(
      "`annotations` is missing column(s): ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(annotations)
}

#' Resolve annotations to the rows they match
#'
#' @description
#' Finds which rows of one L2 table each annotation applies to. An annotation
#' applies to the table only when the table has a column for every key in its
#' selector; it then matches the rows whose values equal every key's value.
#' `table_id` is matched like any other key, so a selector without one applies
#' to every table that carries its other keys.
#'
#' @param annotations A data frame of annotations with at least
#'   `annotation_id`, `selector`, `column_name` and `status` (for example, the
#'   rows of a `<habitat>-annotations` table, or [utl_mg_new_annotation()]
#'   output).
#' @param data One L2 table as a data frame.
#' @param table_id The table's id, reported in the result. Defaults to the
#'   single value of `data$table_id`. When `data` has no `table_id` column,
#'   it is added with this value before matching, so a selector's `table_id`
#'   key can still match; when it does have one, the two must agree.
#' @param include_retracted If `FALSE` (default), annotations whose `status` is
#'   `"retracted"` are ignored. Annotations with status `"pending"` are always
#'   resolved, so they can be shown alongside active ones.
#'
#' @return A tibble with one row per (annotation, matched row):
#'   `annotation_id`, `table_id`, `row` (1-based row number in `data`),
#'   `row_uuid` (`NA` if `data` has no `row_uuid` column) and `column_name`
#'   (the annotation's, `NA` when it is about the whole row). Annotations that
#'   match nothing are absent. A selector that does not parse is skipped with a
#'   warning; [qc_check_annotations()] reports it.
#'
#' @details
#' Values are compared as strings, using the same conversion as
#' [utl_mg_format_selector()]: a numeric `transect` of `1` matches the selector
#' value `"1"`. A missing (`NA`) value never matches, so a selector cannot
#' target rows where one of its keys is empty.
#'
#' Annotations are grouped by their set of keys, and each group is matched in
#' one join, so the cost grows with the number of distinct key sets rather
#' than the number of annotations.
#'
#' Because `row_uuid` is a hash of a row's identity columns, correcting one of
#' those values gives the row a new uuid, and an annotation keyed on the old
#' one silently stops matching. [qc_check_annotations()] reports such orphans.
#'
#' @seealso [utl_mg_new_annotation()], [qc_check_annotations()]
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   table_id = "oyster-count-monitoring-v1",
#'   row_uuid = c("u1", "u2", "u3"),
#'   sample_event_id = c("E1", "E1", "E2"),
#'   transect = c(1, 2, 1),
#'   count = c(10, 12, 9)
#' )
#' annotations <- rbind(
#'   utl_mg_new_annotation(
#'     list(sample_event_id = "E1", transect = 2),
#'     annotation_type = "data_note",
#'     comment = "Transect 2 was shortened.",
#'     author = "A. Researcher"
#'   ),
#'   utl_mg_new_annotation(
#'     list(row_uuid = "u3"),
#'     table_id = "oyster-count-monitoring-v1",
#'     column_name = "count",
#'     annotation_type = "suspect_value",
#'     comment = "Count may be low.",
#'     author = "A. Researcher"
#'   )
#' )
#' utl_mg_resolve_annotations(annotations, data)
utl_mg_resolve_annotations <- function(
  annotations,
  data,
  table_id = NULL,
  include_retracted = FALSE
) {
  .check_annotations_arg(
    annotations,
    c("annotation_id", "selector", "column_name", "status")
  )
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  # Resolve the table id, and make sure `data` carries it as a column.
  data_ids <- if ("table_id" %in% names(data)) {
    unique(stats::na.omit(as.character(data$table_id)))
  } else {
    character(0)
  }
  if (is.null(table_id)) {
    if (length(data_ids) != 1L) {
      stop(
        "Cannot tell which table `data` is: supply `table_id =` ",
        "(data$table_id has ",
        length(data_ids),
        " distinct value(s)).",
        call. = FALSE
      )
    }
    table_id <- data_ids
  } else {
    if (!is.character(table_id) || length(table_id) != 1L || is.na(table_id)) {
      stop("`table_id` must be a single string.", call. = FALSE)
    }
    if (length(data_ids) > 0L && !identical(data_ids, table_id)) {
      stop(
        "`table_id` ('",
        table_id,
        "') disagrees with data$table_id (",
        paste0("'", data_ids, "'", collapse = ", "),
        ").",
        call. = FALSE
      )
    }
    if (!"table_id" %in% names(data)) {
      data$table_id <- rep(table_id, nrow(data))
    }
  }

  out <- tibble::tibble(
    annotation_id = character(0),
    table_id = character(0),
    row = integer(0),
    row_uuid = character(0),
    column_name = character(0)
  )

  if (!include_retracted) {
    annotations <- annotations[
      is.na(annotations$status) | annotations$status != "retracted",
      ,
      drop = FALSE
    ]
  }
  if (nrow(annotations) == 0L || nrow(data) == 0L) {
    return(out)
  }

  parsed <- lapply(annotations$selector, .selector_try_parse)
  ok <- !vapply(parsed, is.null, logical(1))
  if (any(!ok)) {
    warning(
      "Skipped ",
      sum(!ok),
      " annotation(s) whose selector does not parse: ",
      paste(annotations$annotation_id[!ok], collapse = ", "),
      ". Run qc_check_annotations() for details.",
      call. = FALSE
    )
  }
  key_set <- vapply(
    parsed,
    function(p) {
      if (is.null(p)) {
        ""
      } else {
        paste(sort(names(p), method = "radix"), collapse = "\t")
      }
    },
    character(1)
  )

  row_uuid <- if ("row_uuid" %in% names(data)) {
    as.character(data$row_uuid)
  } else {
    rep(NA_character_, nrow(data))
  }

  pieces <- list()
  for (ks in unique(key_set[ok])) {
    keys <- strsplit(ks, "\t", fixed = TRUE)[[1]]
    if (!all(keys %in% names(data))) {
      next
    }
    idx <- which(ok & key_set == ks)
    wanted <- tibble::as_tibble(
      lapply(stats::setNames(keys, keys), function(k) {
        vapply(parsed[idx], function(p) p[[k]], character(1))
      })
    )
    wanted$.annotation <- idx

    have <- tibble::as_tibble(
      lapply(stats::setNames(keys, keys), function(k) {
        .selector_value(data[[k]])
      })
    )
    have$.row <- seq_len(nrow(data))

    m <- dplyr::inner_join(
      have,
      wanted,
      by = keys,
      na_matches = "never",
      relationship = "many-to-many"
    )
    if (nrow(m) > 0L) {
      pieces[[length(pieces) + 1L]] <- tibble::tibble(
        annotation_id = as.character(annotations$annotation_id[m$.annotation]),
        table_id = table_id,
        row = m$.row,
        row_uuid = row_uuid[m$.row],
        column_name = as.character(annotations$column_name[m$.annotation])
      )
    }
  }

  if (length(pieces) == 0L) {
    return(out)
  }
  res <- dplyr::bind_rows(pieces)
  res[order(res$row, res$annotation_id, method = "radix"), , drop = FALSE]
}
