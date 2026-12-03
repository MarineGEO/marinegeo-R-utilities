# Annotations on table tabs: write and review notes about L2 rows.
#
# L2 tabs can add, waive and retract. L1 tabs are read-only (`read_only =
# TRUE`): they show the annotations that match the processing script's output
# through the row_uuid, sample_event_id, ... columns the script adds, but
# can't change them.
#
# Annotations live in each L2 repo's annotations table (e.g.
# `seagrass-annotations`), one CSV per partner:
# `<directory>/<partner_code>_annotations.csv`, or `_shared_annotations.csv`
# when the rows an annotation matches have no single partner. The app appends
# to those files; the user reviews and commits them in the repo.
#
# An annotation points at rows through a `selector` (`col=value;col=value`).
# See ?utl_mg_new_annotation and ?utl_mg_resolve_annotations for the grammar
# and matching rules, and ?qc_run for how a `qc_waiver` acknowledges QC issues.
#
# Pieces:
#   annotation_store()        app-level shared state (one per session)
#   annotations_sidebar_UI()  match summary + "Annotate selection" button
#   annotations_UI()          QC issues list (waive) + review list (retract);
#                             read-only: the review list alone
#   annotations_server()      both of the above, plus the create modal
#
# Values the module reads from / writes to `input_list`:
#   annotation_info        (read)  ann_table_info() for the tab, or NULL
#   annotations            (r/w)   loaded annotations, or NULL when disabled
#   annotated_rows         (write) tibble(row_num, n) for DT row marking
#   qc_issues              (read)  qc_run() result, set by qc_flag_server
#   table_selections       (read)  $selected_rows from DT_table_server
#   sample_event_selection (read)  set by sample_event_server
#   last_selection_source  (read)  "data" or "se": which was selected last

## Helpers (no reactivity) ####

# Annotations tables follow the `<habitat>-annotations` naming in data_index
# (one per repo, e.g. `seagrass-annotations`).
ann_is_annotations_table <- function(table_id) {
  grepl("-annotations$", table_id)
}

# The annotations table for the protocol `table_id` belongs to, plus the L2
# data tables of that protocol (used to detect orphans). NULL when the
# protocol has no annotations table registered.
ann_table_info <- function(table_id) {
  index <- marinegeo.utils::utl_mg_get_registry("data_index")
  # which(): data_index has rows with no table_id, and NA == x would select
  # an NA protocol.
  protocol <- unique(index$protocol[which(index$table_id == table_id)])
  if (length(protocol) != 1L) {
    return(NULL)
  }

  in_protocol <- index %>% filter(protocol == !!protocol)
  ann <- in_protocol %>% filter(ann_is_annotations_table(table_id))
  if (nrow(ann) != 1L) {
    return(NULL)
  }

  data_tables <- in_protocol %>%
    filter(
      level == 2,
      location == "github",
      !ann_is_annotations_table(table_id),
      dir.exists(paste0(Sys.getenv("repository_filepath"), directory))
    ) %>%
    pull(table_id)

  list(
    table_id = ann$table_id[[1]],
    protocol = protocol,
    directory = ann$directory[[1]],
    path = paste0(Sys.getenv("repository_filepath"), ann$directory[[1]]),
    data_tables = data_tables
  )
}

# The annotations table's columns, in file order. db_arrow_marinegeo() reads the
# CSVs positionally against the registered schema, so files must be written in
# exactly this order.
ANN_COLUMNS <- c(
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

ann_empty <- function() {
  tibble(
    annotation_id = character(0),
    selector = character(0),
    column_name = character(0),
    annotation_type = character(0),
    rule_id = character(0),
    comment = character(0),
    author = character(0),
    created_date = as.Date(character(0)),
    status = character(0),
    file = character(0)
  )
}

# File name for a partner's annotations; NA gives the shared file.
ann_partner_file <- function(partner) {
  ifelse(
    is.na(partner),
    "_shared_annotations.csv",
    paste0(partner, "_annotations.csv")
  )
}

# Read the annotations table through Arrow, keeping the source file name.
# With `partners`, only those partners' files and the shared file are kept.
ann_read <- function(info, partners = NULL) {
  if (!dir.exists(info$path)) {
    return(ann_empty())
  }
  ds <- marinegeo.utils::db_arrow_marinegeo(info$table_id)
  if (is.null(ds)) {
    stop(info$table_id, " is not defined in database_structure")
  }
  out <- ds %>%
    mutate(file = arrow::add_filename()) %>%
    collect()
  out$file <- basename(out$file)
  if (length(partners) > 0) {
    out <- out[out$file %in% ann_partner_file(c(partners, NA)), , drop = FALSE]
  }
  out
}

# ann_read() that reports a failure as a notification and returns NULL.
ann_load <- function(info, partners = NULL) {
  tryCatch(
    ann_read(info, partners),
    error = function(e) {
      showNotification(
        paste0(
          "Could not read annotations (",
          info$table_id,
          "): ",
          conditionMessage(e)
        ),
        type = "error",
        duration = NULL
      )
      NULL
    }
  )
}

ann_partners <- function(df) {
  if (!"partner_code" %in% names(df)) {
    return(NULL)
  }
  sort(unique(stats::na.omit(as.character(df$partner_code))))
}

# Append annotation rows to one partner file, writing the header when the file
# is new. Blank optional fields are written as empty cells.
ann_append <- function(info, file, rows) {
  if (!dir.exists(info$path)) {
    stop(
      "The annotations folder does not exist: ",
      info$path,
      ". Create it in the repo first."
    )
  }
  path <- file.path(info$path, file)
  exists <- file.exists(path) && file.size(path) > 0
  # A hand-edited file may lack a final newline; appending would then glue the
  # new row onto the last one.
  if (exists) {
    bytes <- readBin(path, "raw", file.size(path))
    if (bytes[[length(bytes)]] != as.raw(10L)) {
      cat("\n", file = path, append = TRUE)
    }
  }
  readr::write_csv(
    rows[ANN_COLUMNS],
    path,
    append = exists,
    col_names = !exists,
    na = ""
  )
  invisible(path)
}

# Set the status of one annotation in its file. Every cell is read and written
# back as text, so the rest of the file is left as it was.
ann_set_status <- function(info, file, annotation_id, status) {
  path <- file.path(info$path, file)
  df <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = character(0),
    show_col_types = FALSE
  )
  hit <- df$annotation_id == annotation_id
  if (!any(hit)) {
    stop("Annotation ", annotation_id, " was not found in ", file)
  }
  df$status[hit] <- status
  readr::write_csv(df, path, na = "")
  invisible(path)
}

# Every L2 table of the annotations table's protocol, all partners, loaded
# once per session. Orphan detection needs all of them: a sample-event note
# with no table_id key is only an orphan if no table has that event.
ann_protocol_tables <- function(info, cache) {
  key <- info$table_id
  if (!is.null(cache[[key]])) {
    return(cache[[key]])
  }
  tables <- lapply(
    stats::setNames(info$data_tables, info$data_tables),
    function(t) {
      tryCatch(
        marinegeo.utils::db_arrow_marinegeo(t, return_type = "dataframe"),
        error = function(e) NULL
      )
    }
  )
  tables <- purrr::compact(tables)
  cache[[key]] <- tables
  tables
}

# git's user.name, else the OS user name.
ann_default_author <- function() {
  name <- tryCatch(
    suppressWarnings(system2(
      "git",
      c("config", "user.name"),
      stdout = TRUE,
      stderr = FALSE
    )),
    error = function(e) character(0)
  )
  if (length(name) == 1L && nzchar(name)) name else Sys.getenv("USER")
}

# Annotation type choices, labeled with their description. The behavior table
# is internal to marinegeo.utils; it is the one source of truth for the types.
ann_type_choices <- function() {
  types <- marinegeo.utils:::.annotation_types()
  stats::setNames(
    types$annotation_type,
    paste0(types$annotation_type, " - ", types$description)
  )
}

ANN_SCOPE_LABELS <- c(
  row = "Row (one annotation per selected row)",
  group = "Failing group (the aggregation check's group)",
  sample_event = "Sample event",
  sample_event_transect = "Sample event + transect",
  custom = "Custom columns"
)

ANN_SOURCE_LABELS <- c(
  data = "Interactive Table selection",
  se = "Sample Event Summary selection",
  qc = "QC issue"
)

# Columns that identify a row's storage or provenance; offered last (or not at
# all) as custom selector keys and annotation column names.
ANN_BOOKKEEPING <- c("table_id", "row_uuid", "input_filename")

## Store ####

# One per app session, shared by every tab. Bumping `version` makes every tab
# re-read its annotations (a write in one tab can affect another tab's rows).
annotation_store <- function() {
  list(
    version = reactiveVal(0L),
    author = reactiveVal(ann_default_author()),
    cache = new.env(parent = emptyenv())
  )
}

ann_bump <- function(store) {
  store$version(isolate(store$version()) + 1L)
}

## Module UI ####

annotations_sidebar_UI <- function(id) {
  ns <- NS(id)
  tagList(
    tags$hr(style = "margin: 6px 0;"),
    tags$strong("Annotations"),
    uiOutput(ns("sidebar_summary")),
    uiOutput(ns("sidebar_button"))
  )
}

# With `read_only`, only the review list is shown, without the retract button
# or the QC Issues list (which exists to waive issues).
annotations_UI <- function(id, read_only = FALSE) {
  ns <- NS(id)
  review <- card(
    card_header(
      class = "d-flex justify-content-between align-items-center",
      "Annotations for the loaded data",
      div(
        class = "d-flex gap-3 align-items-center",
        checkboxInput(ns("show_retracted"), "Show retracted", FALSE),
        if (!read_only) {
          actionButton(ns("retract"), "Retract selected", class = "btn-sm")
        }
      )
    ),
    p(
      class = "small text-muted",
      if (read_only) {
        paste(
          "Read-only: annotations from the published L2 data that match",
          "this file's processed rows. Add or retract them from an L2 tab. "
        )
      },
      "Rows here = rows of the loaded data the annotation matches. ",
      "Orphans (highlighted) match no row in any table of the repo, ",
      "usually because an identity value was corrected and the row ",
      "got a new row_uuid."
    ),
    DTOutput(ns("review_table")),
    full_screen = TRUE
  )
  if (read_only) {
    return(tagList(uiOutput(ns("status_banner")), review))
  }
  tagList(
    uiOutput(ns("status_banner")),
    navset_card_pill(
      nav_panel(title = "Annotations", review),
      nav_panel(
        title = "QC Issues",
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "QC issues that can be waived",
            actionButton(
              ns("waive"),
              "Waive selected issue...",
              class = "btn-sm"
            )
          ),
          p(
            class = "small text-muted",
            "Row-level issues and aggregation (group) issues. A matching ",
            "qc_waiver marks an issue acknowledged: it stays listed but no ",
            "longer counts toward the QC status."
          ),
          DTOutput(ns("qc_table")),
          full_screen = TRUE
        )
      )
    )
  )
}

## Module server ####

# With `read_only` (L1 tabs), annotations are shown and matched but never
# written: no create, waive or retract.
annotations_server <- function(id, input_list, store, read_only = FALSE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    info <- isolate(input_list$annotation_info)
    table_id <- isolate(input_list$output_table_id)

    enabled <- reactive({
      !is.null(info) &&
        "row_uuid" %in% names(input_list$out_df) &&
        !is.null(input_list$annotations)
    })

    # Why annotations are unavailable, or NULL when they are available.
    disabled_reason <- reactive({
      if (is.null(info)) {
        "No annotations table is registered for this table's protocol."
      } else if (!"row_uuid" %in% names(input_list$out_df)) {
        paste0(
          "This table has no row_uuid column, so annotations can't be matched.",
          if (read_only) {
            " The processing script needs to add row_uuid to its output."
          }
        )
      } else if (is.null(input_list$annotations)) {
        "The annotations table could not be read."
      } else {
        NULL
      }
    })

    ## Reload after a write in any tab, or when the data changes ####
    # On an L1 tab, rerunning the processing script replaces out_df: it can
    # gain a row_uuid column or cover other partners, and the annotations
    # read when the tab opened no longer fit. The key changes only then, so
    # an ordinary edit to out_df doesn't re-read the files.
    load_key <- reactive({
      df <- input_list$out_df
      list(
        version = store$version(),
        has_row_uuid = "row_uuid" %in% names(df),
        partners = ann_partners(df)
      )
    })
    last_key <- isolate(load_key())

    observeEvent(load_key(), {
      key <- load_key()
      if (is.null(info) || identical(key, last_key)) {
        return()
      }
      last_key <<- key
      if (!key$has_row_uuid) {
        return()
      }
      new <- ann_load(info, key$partners)
      if (!is.null(new) && !identical(new, input_list$annotations)) {
        input_list$annotations <- new
      }
    })

    ## Matches in the loaded data ####
    # Retracted annotations included, so the review list can count them too.
    matches <- reactive({
      req(enabled())
      suppressWarnings(marinegeo.utils::utl_mg_resolve_annotations(
        input_list$annotations,
        input_list$out_df,
        table_id = table_id,
        include_retracted = TRUE
      ))
    })

    active_ids <- reactive({
      anns <- input_list$annotations
      anns$annotation_id[is.na(anns$status) | anns$status != "retracted"]
    })

    observe({
      if (!isTRUE(enabled())) {
        input_list$annotated_rows <- NULL
        return()
      }
      input_list$annotated_rows <- matches() %>%
        filter(annotation_id %in% active_ids()) %>%
        count(row_num = row, name = "n")
    })

    ## Validation and orphans (whole repo) ####
    ann_checks <- reactive({
      req(enabled())
      tables <- withProgress(
        message = "Loading L2 tables to check for orphans",
        ann_protocol_tables(info, store$cache)
      )
      tryCatch(
        marinegeo.utils::qc_check_annotations(
          input_list$annotations,
          table_id = info$table_id,
          tables = tables
        ),
        error = function(e) {
          showNotification(
            paste("Annotation check failed:", conditionMessage(e)),
            type = "warning"
          )
          NULL
        }
      )
    })

    ## Sidebar ####
    output$sidebar_summary <- renderUI({
      reason <- disabled_reason()
      if (!is.null(reason)) {
        return(div(class = "small text-muted", reason))
      }
      m <- matches() %>% filter(annotation_id %in% active_ids())
      n_ann <- n_distinct(m$annotation_id)
      n_rows <- n_distinct(m$row)
      div(
        class = "small",
        paste0(
          n_ann,
          " active annotation",
          if (n_ann == 1) "" else "s",
          " on ",
          n_rows,
          " row",
          if (n_rows == 1) "" else "s",
          " of the loaded data."
        ),
        if (n_rows > 0) {
          div(class = "text-muted", "Annotated rows are marked in blue.")
        }
      )
    })

    output$sidebar_button <- renderUI({
      req(enabled(), !read_only)
      actionButton(ns("annotate"), "Annotate selection...", class = "btn-sm")
    })

    output$status_banner <- renderUI({
      reason <- disabled_reason()
      if (is.null(reason)) {
        return(NULL)
      }
      div(class = "alert alert-secondary", reason)
    })

    ## Review list ####
    review_df <- reactive({
      req(enabled())
      anns <- input_list$annotations
      if (nrow(anns) == 0) {
        return(NULL)
      }
      here <- table(matches()$annotation_id)

      problems <- rep("", nrow(anns))
      orphan <- rep(0L, nrow(anns))
      chk <- ann_checks()
      if (!is.null(chk) && nrow(chk) > 0) {
        by_row <- split(chk$issue, chk$row)
        idx <- as.integer(names(by_row))
        problems[idx] <- vapply(
          by_row,
          function(x) paste(unique(x), collapse = ", "),
          ""
        )
        orphan[idx] <- as.integer(vapply(
          by_row,
          function(x) "orphan_annotation" %in% x,
          logical(1)
        ))
      }

      out <- tibble(
        status = anns$status,
        annotation_type = anns$annotation_type,
        selector = anns$selector,
        column_name = anns$column_name,
        rule_id = anns$rule_id,
        comment = anns$comment,
        author = anns$author,
        created_date = anns$created_date,
        file = anns$file,
        rows_here = as.integer(dplyr::coalesce(
          as.vector(here[anns$annotation_id]),
          0L
        )),
        problems = problems,
        annotation_id = anns$annotation_id,
        .orphan = orphan,
        .retracted = as.integer(anns$status %in% "retracted")
      )
      if (!isTRUE(input$show_retracted)) {
        out <- out %>% filter(.retracted == 0L)
      }
      out %>% arrange(desc(created_date))
    })

    output$review_table <- renderDT({
      df <- review_df()
      if (is.null(df) || nrow(df) == 0) {
        return(DT::datatable(
          tibble(status = "No annotations yet for the loaded data"),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }
      hidden <- which(names(df) %in% c(".orphan", ".retracted")) - 1L
      DT::datatable(
        df,
        rownames = FALSE,
        selection = "single",
        filter = "top",
        options = list(
          pageLength = 25,
          columnDefs = list(list(visible = FALSE, targets = hidden))
        )
      ) %>%
        DT::formatStyle(
          ".orphan",
          target = "row",
          backgroundColor = DT::styleEqual(1L, "#ffe1c2")
        ) %>%
        DT::formatStyle(
          ".retracted",
          target = "row",
          color = DT::styleEqual(1L, "#8a8a8a")
        )
    })

    pending_retract <- reactiveVal(NULL)

    observeEvent(input$retract, {
      req(!read_only)
      sel <- input$review_table_rows_selected
      df <- review_df()
      if (length(sel) != 1 || is.null(df)) {
        showNotification("Select one annotation to retract.", type = "warning")
        return()
      }
      row <- df[sel, ]
      if (identical(row$status, "retracted")) {
        showNotification("That annotation is already retracted.")
        return()
      }
      showModal(modalDialog(
        title = "Retract annotation?",
        p(
          "Its status will be set to 'retracted' in ",
          tags$code(row$file),
          ". The record stays in the file, so the change is visible in git."
        ),
        tags$dl(
          tags$dt("Selector"),
          tags$dd(tags$code(row$selector)),
          tags$dt("Comment"),
          tags$dd(row$comment)
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_retract"), "Retract", class = "btn-danger")
        )
      ))
      pending_retract(row)
    })

    observeEvent(input$confirm_retract, {
      row <- pending_retract()
      req(row)
      ok <- tryCatch(
        {
          ann_set_status(info, row$file, row$annotation_id, "retracted")
          TRUE
        },
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = NULL)
          FALSE
        }
      )
      removeModal()
      pending_retract(NULL)
      if (ok) {
        showNotification(paste0("Retracted in ", row$file, "."))
        ann_bump(store)
      }
    })

    ## QC issues ####
    qc_df <- reactive({
      issues <- input_list$qc_issues
      req(issues)
      issues %>%
        mutate(.issue = row_number()) %>%
        filter(!is.na(row_uuid) | !is.na(group_selector)) %>%
        transmute(
          status = if_else(is.na(annotation_id), "open", "acknowledged"),
          check,
          severity,
          row,
          column,
          value,
          issue,
          rule_id,
          detail,
          group = group_selector,
          annotation_id,
          .issue
        )
    })

    output$qc_table <- renderDT({
      df <- qc_df()
      if (nrow(df) == 0) {
        return(DT::datatable(
          tibble(status = "No row-level or group QC issues."),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }
      DT::datatable(
        df,
        rownames = FALSE,
        selection = "single",
        filter = "top",
        options = list(
          pageLength = 25,
          columnDefs = list(list(
            visible = FALSE,
            targets = which(names(df) == ".issue") - 1L
          ))
        )
      ) %>%
        DT::formatStyle(
          "status",
          target = "row",
          color = DT::styleEqual("acknowledged", "#5f6b7a")
        )
    })

    selected_issue <- reactive({
      sel <- input$qc_table_rows_selected
      df <- qc_df()
      if (length(sel) != 1 || nrow(df) == 0) {
        return(NULL)
      }
      input_list$qc_issues[df$.issue[sel], ]
    })

    observeEvent(input$waive, {
      req(!read_only)
      if (is.null(selected_issue())) {
        showNotification("Select one QC issue to waive.", type = "warning")
        return()
      }
      open_create_modal("qc")
    })

    observeEvent(input$annotate, {
      req(!read_only)
      src <- input_list$last_selection_source
      open_create_modal(if (is.null(src)) "data" else src)
    })

    ## Create ####

    # What the chosen source has selected, as a tibble of candidate key
    # values (`sel`), plus defaults it implies for the form.
    selection <- reactive({
      req(input$source)
      df <- input_list$out_df
      switch(
        input$source,
        data = {
          rows <- input_list$table_selections$selected_rows
          if (length(rows) == 0) {
            return(NULL)
          }
          cols <- intersect(
            input_list$table_selections$selected_columns,
            names(df)
          )
          list(
            sel = df[sort(unique(rows)), , drop = FALSE],
            column = if (length(cols) == 1) cols else NA_character_,
            rule_id = NA_character_,
            group_keys = NULL
          )
        },
        se = {
          s <- input_list$sample_event_selection
          if (is.null(s) || nrow(s$rows) == 0) {
            return(NULL)
          }
          list(
            sel = s$rows,
            column = NA_character_,
            rule_id = NA_character_,
            group_keys = NULL
          )
        },
        qc = {
          iss <- selected_issue()
          if (is.null(iss)) {
            return(NULL)
          }
          if (!is.na(iss$row_uuid)) {
            list(
              sel = df[which(df$row_uuid == iss$row_uuid), , drop = FALSE],
              column = iss$column,
              rule_id = iss$rule_id,
              group_keys = NULL
            )
          } else {
            g <- marinegeo.utils::utl_mg_parse_selector(iss$group_selector)
            list(
              sel = as_tibble(as.list(g)),
              column = NA_character_,
              rule_id = iss$rule_id,
              group_keys = names(g)
            )
          }
        }
      )
    })

    scope_choices <- reactive({
      s <- selection()
      if (is.null(s)) {
        return(character(0))
      }
      cols <- names(s$sel)
      scopes <- c(
        if ("row_uuid" %in% cols && input$source != "se") "row",
        if (!is.null(s$group_keys)) "group",
        if ("sample_event_id" %in% cols) "sample_event",
        if (all(c("sample_event_id", "transect") %in% cols)) {
          "sample_event_transect"
        },
        if (input$source == "data") "custom"
      )
      stats::setNames(scopes, ANN_SCOPE_LABELS[scopes])
    })

    source_label <- function(src) {
      n <- switch(
        src,
        data = length(unique(input_list$table_selections$selected_rows)),
        se = {
          s <- input_list$sample_event_selection
          if (is.null(s)) 0L else nrow(s$rows)
        },
        qc = if (is.null(selected_issue())) 0L else 1L
      )
      paste0(ANN_SOURCE_LABELS[[src]], " (", n, " selected)")
    }

    open_create_modal <- function(source) {
      sources <- c("data", "se", "qc")
      choices <- stats::setNames(
        sources,
        vapply(sources, function(s) isolate(source_label(s)), "")
      )
      type_default <- if (source == "qc") "qc_waiver" else "data_note"
      cols <- names(isolate(input_list$out_df))
      col_choices <- c(
        "(whole row)" = "",
        setdiff(cols, c(ANN_BOOKKEEPING, "partner_code", "sample_event_id"))
      )

      showModal(modalDialog(
        title = paste("New annotation:", table_id),
        size = "l",
        easyClose = FALSE,
        radioButtons(
          ns("source"),
          "Annotate",
          choices = choices,
          selected = source,
          inline = TRUE
        ),
        uiOutput(ns("scope_ui")),
        layout_columns(
          col_widths = c(6, 6),
          selectInput(
            ns("type"),
            "Type",
            choices = ann_type_choices(),
            selected = type_default
          ),
          selectInput(
            ns("column_name"),
            "Column (optional)",
            choices = col_choices
          )
        ),
        conditionalPanel(
          "input.type == 'qc_waiver'",
          ns = ns,
          textInput(
            ns("rule_id"),
            "Rule id (optional: limit the waiver to one QC rule)",
            width = "100%"
          )
        ),
        textAreaInput(
          ns("comment"),
          "Comment",
          width = "100%",
          rows = 3,
          placeholder = "Why: what happened, or why the QC result can't be fixed."
        ),
        textInput(ns("author"), "Author", value = isolate(store$author())),
        tags$strong("Preview"),
        uiOutput(ns("preview")),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("add"), "Add annotation", class = "btn-primary")
        )
      ))
    }

    # When the source changes, carry its implied column and rule id into the
    # form. Type is only switched for a QC issue, so a choice already made for
    # another source is kept.
    observeEvent(selection(), {
      s <- selection()
      if (is.null(s)) {
        return()
      }
      col <- if (!is.na(s$column) && s$column %in% names(input_list$out_df)) {
        s$column
      } else {
        ""
      }
      updateSelectInput(session, "column_name", selected = col)
      updateTextInput(
        session,
        "rule_id",
        value = if (is.na(s$rule_id)) "" else s$rule_id
      )
      if (identical(input$source, "qc")) {
        updateSelectInput(session, "type", selected = "qc_waiver")
      }
    })

    output$scope_ui <- renderUI({
      choices <- scope_choices()
      if (length(choices) == 0) {
        return(div(
          class = "alert alert-warning",
          switch(
            input$source,
            data = "Select one or more cells in the Interactive Table first.",
            se = paste(
              "Select rows in a Sample Event Summary table that has a",
              "sample_event_id column first (Unique Quadrats or the grouped",
              "totals table)."
            ),
            qc = "Select an issue in the Annotations > QC Issues list first."
          )
        ))
      }
      current <- isolate(input$scope)
      cols <- names(selection()$sel)
      tagList(
        radioButtons(
          ns("scope"),
          "Scope",
          choices = choices,
          selected = if (!is.null(current) && current %in% choices) {
            current
          } else {
            choices[[1]]
          }
        ),
        conditionalPanel(
          "input.scope == 'custom'",
          ns = ns,
          selectizeInput(
            ns("custom_keys"),
            "Key columns (matched on the selected rows' values)",
            choices = c(setdiff(cols, ANN_BOOKKEEPING), "input_filename"),
            multiple = TRUE,
            width = "100%"
          )
        ),
        conditionalPanel(
          "input.scope != 'row' && input.scope != 'group'",
          ns = ns,
          checkboxInput(
            ns("limit_table"),
            paste0(
              "Only this table (adds table_id). Uncheck to apply to every ",
              "table that has these columns."
            ),
            value = TRUE
          )
        )
      )
    })

    # The annotations the form would write: one per distinct key combination
    # among the selected rows, with the partner file each goes to.
    drafts <- reactive({
      s <- selection()
      req(s, input$scope, input$scope %in% scope_choices())
      key_cols <- switch(
        input$scope,
        row = "row_uuid",
        group = s$group_keys,
        sample_event = "sample_event_id",
        sample_event_transect = c("sample_event_id", "transect"),
        custom = input$custom_keys
      )
      if (length(key_cols) == 0 || !all(key_cols %in% names(s$sel))) {
        return(NULL)
      }
      add_table <- input$scope %in%
        c("row", "group") ||
        isTRUE(input$limit_table)

      vals <- distinct(s$sel[key_cols])
      complete <- vapply(
        seq_len(nrow(vals)),
        function(i) {
          v <- unlist(lapply(vals[i, ], as.character))
          !anyNA(v) && all(nzchar(v))
        },
        logical(1)
      )
      n_skipped <- sum(!complete)
      vals <- vals[complete, , drop = FALSE]
      if (nrow(vals) == 0) {
        return(list(rows = NULL, n_skipped = n_skipped))
      }

      key_sets <- lapply(seq_len(nrow(vals)), function(i) {
        k <- lapply(as.list(vals[i, ]), function(v) {
          if (is.factor(v)) as.character(v) else v
        })
        if (add_table) {
          k$table_id <- table_id
        }
        k
      })
      selectors <- vapply(
        key_sets,
        marinegeo.utils::utl_mg_format_selector,
        character(1)
      )

      # Resolve against this extract for the match count and partner file.
      df <- input_list$out_df
      probe <- tibble(
        annotation_id = as.character(seq_along(selectors)),
        selector = selectors,
        column_name = NA_character_,
        status = "active"
      )
      m <- marinegeo.utils::utl_mg_resolve_annotations(
        probe,
        df,
        table_id = table_id
      )
      tab_partners <- ann_partners(df)
      files <- vapply(
        seq_along(selectors),
        function(i) {
          rows <- m$row[m$annotation_id == as.character(i)]
          p <- if ("partner_code" %in% names(df)) {
            unique(stats::na.omit(as.character(df$partner_code[rows])))
          } else {
            character(0)
          }
          if (length(p) == 0 && length(tab_partners) == 1) {
            p <- tab_partners
          }
          ann_partner_file(if (length(p) == 1) p else NA)
        },
        character(1)
      )

      list(
        rows = tibble(
          selector = selectors,
          rows_here = vapply(
            seq_along(selectors),
            function(i) sum(m$annotation_id == as.character(i)),
            integer(1)
          ),
          file = files
        ),
        key_sets = key_sets,
        n_skipped = n_skipped
      )
    })

    output$preview <- renderUI({
      d <- drafts()
      if (is.null(d)) {
        return(div(
          class = "small text-muted",
          "Choose a scope (and key columns for a custom scope)."
        ))
      }
      skipped <- if (d$n_skipped > 0) {
        div(
          class = "small text-warning",
          d$n_skipped,
          " selected key combination(s) skipped: a key value is missing."
        )
      }
      if (is.null(d$rows)) {
        return(skipped)
      }
      shown <- head(d$rows, 15)
      tagList(
        div(
          class = "small",
          nrow(d$rows),
          " annotation(s) will be appended to ",
          paste(unique(d$rows$file), collapse = ", "),
          " in ",
          tags$code(info$path),
          "."
        ),
        skipped,
        renderTable(shown, striped = TRUE, spacing = "xs"),
        if (nrow(d$rows) > nrow(shown)) {
          div(
            class = "small text-muted",
            "...and ",
            nrow(d$rows) - nrow(shown),
            " more"
          )
        }
      )
    })

    observeEvent(input$add, {
      d <- drafts()
      if (is.null(d) || is.null(d$rows) || nrow(d$rows) == 0) {
        showNotification(
          "Nothing to annotate: check the scope.",
          type = "warning"
        )
        return()
      }
      is_waiver <- identical(input$type, "qc_waiver")
      new_rows <- tryCatch(
        bind_rows(lapply(d$key_sets, function(k) {
          marinegeo.utils::utl_mg_new_annotation(
            keys = k,
            annotation_type = input$type,
            comment = input$comment,
            author = input$author,
            column_name = input$column_name,
            rule_id = if (is_waiver) input$rule_id else NA_character_
          )
        })),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (is.null(new_rows)) {
        return()
      }

      written <- character(0)
      for (f in unique(d$rows$file)) {
        ok <- tryCatch(
          {
            ann_append(info, f, new_rows[d$rows$file == f, ])
            TRUE
          },
          error = function(e) {
            showNotification(
              conditionMessage(e),
              type = "error",
              duration = NULL
            )
            FALSE
          }
        )
        if (ok) written <- c(written, f)
      }
      if (length(written) == 0) {
        return()
      }

      store$author(input$author)
      removeModal()
      showNotification(
        paste0(
          "Added ",
          sum(d$rows$file %in% written),
          " annotation(s) to ",
          paste(written, collapse = ", "),
          ". Commit the file(s) in the data repo when you're done."
        ),
        type = "message",
        duration = 8
      )
      ann_bump(store)
    })
  })
}
