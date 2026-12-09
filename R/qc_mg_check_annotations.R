#' Check an annotations table
#'
#' @description
#' Validates annotations against the registry and, optionally, against the L2
#' tables they point at. It checks what the column-level QC of [qc_run()]
#' cannot: that each selector is well formed and names real columns, that a
#' `rule_id` is only set on a waiver, and that each active annotation still
#' matches at least one row.
#'
#' Run [qc_run()] on the annotations table too. Because the
#' `*-annotations` tables are registered like any other table, it checks
#' the column set, the `annotation_type` and `status` vocabularies, missing
#' values, and that `annotation_id` is unique. This function does not repeat
#' those checks.
#'
#' @param annotations A data frame of annotations in the annotations
#'   schema (see [utl_mg_new_annotation()]).
#' @param table_id The annotations table's own id, e.g.
#'   `"oyster-annotations"`. Its protocol in
#'   `database_structure` defines the legal selector keys: a key must be a
#'   column of at least one other table in that protocol.
#' @param tables Optional named list of L2 data frames, named by their
#'   `table_id`. Supplying them turns on the two checks that need data:
#'   orphaned annotations and unknown `column_name`s. For orphan detection to
#'   be reliable, supply every table the annotations could point at (all of the
#'   repo's tables, all partners); an annotation is only judged against tables
#'   it applies to, so one whose `table_id` key names a table not supplied is
#'   left alone, but a sample-event note whose event is only in a table you
#'   left out would be reported as orphaned.
#'
#' @return A [qc_issues] tibble. `row` is the row of `annotations` at fault,
#'   `column` the annotations column (`"selector"`, `"rule_id"` or
#'   `"column_name"`), `value` the offending value, and `detail` names the
#'   `annotation_id`. Issue codes:
#'
#'   * `"malformed_selector"` (fail): the selector does not parse.
#'   * `"unknown_selector_key"` (fail): a key is not a column of any table in
#'     the protocol.
#'   * `"non_canonical_selector"` (warn): it parses, but keys are unsorted or
#'     values are not escaped or formatted canonically, so the same selector
#'     could be written two ways. Rewrite it with [utl_mg_format_selector()].
#'   * `"row_uuid_without_table_id"` (warn): `row_uuid` is not unique across
#'     tables, so a row-scoped selector needs a `table_id` key.
#'   * `"rule_id_not_waiver"` (fail): `rule_id` is set on a type other than
#'     `"qc_waiver"`.
#'   * `"unknown_column_name"` (fail, needs `tables`): `column_name` is not a
#'     column of any supplied table the selector applies to.
#'   * `"orphan_annotation"` (warn, needs `tables`): an active annotation that
#'     applies to at least one supplied table but matches no rows. The usual
#'     cause is a corrected identity value, which changes a row's `row_uuid`.
#'
#'   Retracted and pending annotations are checked for syntax only. A pending
#'   annotation is written at L1, before its rows are published, so it is not
#'   expected to match the L2 tables yet. When `tables` is
#'   `NULL`, the `checks_skipped` attribute names the two data checks that did
#'   not run, so an empty result is not mistaken for "no orphans".
#'
#' @seealso [utl_mg_resolve_annotations()], [utl_mg_new_annotation()]
#'
#' @export
#'
#' @examples
#' \dontrun{
#' annotations <- db_arrow_marinegeo(
#'   "oyster-annotations",
#'   return_type = "dataframe"
#' )
#' tables <- list(
#'   "oyster-count-monitoring-v1" = db_arrow_marinegeo(
#'     "oyster-count-monitoring-v1",
#'     return_type = "dataframe"
#'   )
#' )
#' qc_check_annotations(
#'   annotations,
#'   table_id = "oyster-annotations",
#'   tables = tables
#' )
#' }
qc_check_annotations <- function(annotations, table_id, tables = NULL) {
  .check_annotations_arg(
    annotations,
    c(
      "annotation_id",
      "selector",
      "column_name",
      "annotation_type",
      "rule_id",
      "status"
    )
  )
  if (!is.character(table_id) || length(table_id) != 1L || is.na(table_id)) {
    stop("`table_id` must be a single string.", call. = FALSE)
  }
  if (!is.null(tables)) {
    if (
      !is.list(tables) ||
        is.data.frame(tables) ||
        (length(tables) > 0L &&
          (is.null(names(tables)) || any(!nzchar(names(tables)))))
    ) {
      stop(
        "`tables` must be a named list of data frames, named by table_id.",
        call. = FALSE
      )
    }
    if (!all(vapply(tables, is.data.frame, logical(1)))) {
      stop("Every element of `tables` must be a data frame.", call. = FALSE)
    }
  }

  legal_keys <- .annotation_legal_keys(table_id)

  ann_id <- as.character(annotations$annotation_id)
  selector <- as.character(annotations$selector)
  type <- as.character(annotations$annotation_type)
  rule_id <- as.character(annotations$rule_id)
  column_name <- as.character(annotations$column_name)
  active <- .annotation_is_live(annotations$status)
  col_pos <- function(col) which(colnames(annotations) == col)

  chunks <- list()
  add <- function(severity, issue, i, column, value, detail) {
    if (length(i) == 0L) {
      return(invisible())
    }
    chunks[[length(chunks) + 1L]] <<- .qc_issue(
      check = "qc_check_annotations",
      severity = severity,
      issue = issue,
      row = i,
      column = column,
      col_index = col_pos(column),
      value = value,
      detail = paste0("annotation_id ", ann_id[i], ": ", detail)
    )
  }

  parsed <- lapply(selector, .selector_try_parse)
  ok <- !vapply(parsed, is.null, logical(1))

  # --- Selector syntax --------------------------------------------------------
  bad <- which(!ok)
  add(
    "fail",
    "malformed_selector",
    bad,
    "selector",
    selector[bad],
    "selector does not parse as key=value pairs joined by ';'."
  )

  for (i in which(ok)) {
    keys <- parsed[[i]]
    unknown <- setdiff(names(keys), legal_keys)
    if (length(unknown) > 0L) {
      add(
        "fail",
        "unknown_selector_key",
        i,
        "selector",
        selector[i],
        paste0(
          "not a column of any table in this protocol: ",
          paste(unknown, collapse = ", "),
          "."
        )
      )
    }
    if (!identical(utl_mg_format_selector(keys), selector[i])) {
      add(
        "warn",
        "non_canonical_selector",
        i,
        "selector",
        selector[i],
        paste0(
          "canonical form is '",
          utl_mg_format_selector(keys),
          "'."
        )
      )
    }
    if ("row_uuid" %in% names(keys) && !"table_id" %in% names(keys)) {
      add(
        "warn",
        "row_uuid_without_table_id",
        i,
        "selector",
        selector[i],
        "row_uuid is not unique across tables; add a table_id key."
      )
    }
  }

  # --- rule_id only on waivers ------------------------------------------------
  stray <- which(
    !is.na(rule_id) & nzchar(rule_id) & (is.na(type) | type != "qc_waiver")
  )
  add(
    "fail",
    "rule_id_not_waiver",
    stray,
    "rule_id",
    rule_id[stray],
    "rule_id is only allowed on a qc_waiver."
  )

  # --- Checks against the data ------------------------------------------------
  checks_skipped <- NULL
  if (is.null(tables)) {
    checks_skipped <- c("unknown_column_name", "orphan_annotation")
  } else {
    for (i in which(ok & active)) {
      keys <- parsed[[i]]
      # Tables this annotation could match: they have every key, and, if the
      # selector names a table, it is that one.
      applies <- names(tables)[vapply(
        names(tables),
        function(tid) {
          all(names(keys) %in% names(tables[[tid]])) &&
            (!"table_id" %in% names(keys) || keys[["table_id"]] == tid)
        },
        logical(1)
      )]
      if (length(applies) == 0L) {
        next
      }

      if (!is.na(column_name[i]) && nzchar(column_name[i])) {
        has_col <- vapply(
          applies,
          function(tid) column_name[i] %in% names(tables[[tid]]),
          logical(1)
        )
        if (!any(has_col)) {
          add(
            "fail",
            "unknown_column_name",
            i,
            "column_name",
            column_name[i],
            paste0(
              "not a column of any table the selector applies to (",
              paste(applies, collapse = ", "),
              ")."
            )
          )
        }
      }

      n_match <- sum(vapply(
        applies,
        function(tid) {
          nrow(utl_mg_resolve_annotations(
            annotations[i, , drop = FALSE],
            tables[[tid]],
            table_id = tid,
            include_retracted = TRUE
          ))
        },
        integer(1)
      ))
      if (n_match == 0L) {
        add(
          "warn",
          "orphan_annotation",
          i,
          "selector",
          selector[i],
          paste0(
            "matches no rows in ",
            paste(applies, collapse = ", "),
            ". If an identity value was corrected, the row's row_uuid changed."
          )
        )
      }
    }
  }

  out <- new_qc_issues(
    dplyr::bind_rows(chunks),
    table_id = table_id,
    n_rows = nrow(annotations),
    checks_run = "qc_check_annotations"
  )
  attr(out, "checks_skipped") <- checks_skipped
  out
}

# Selector keys allowed for the annotations table `table_id`: every column of
# every other table in its protocol, per `database_structure`.
.annotation_legal_keys <- function(table_id) {
  structure <- .mg_get_registry_table("database_structure")
  protocol <- unique(structure$protocol[structure$table_id == table_id])
  if (length(protocol) != 1L) {
    stop(
      "Annotations table '",
      table_id,
      "' is not defined in database_structure.",
      call. = FALSE
    )
  }
  in_protocol <- structure$protocol == protocol &
    structure$table_id != table_id
  unique(structure$column_name[in_protocol])
}
