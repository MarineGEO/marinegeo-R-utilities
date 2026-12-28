# Contains all module UI and server code used on the application sidebar
# General settings (loaded filename, reorder column flag)
general_sidebar_UI <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("filename")),
    uiOutput(ns("reorder_columns"))
  )
}

general_sidebar_server <- function(id, input_list) {
  moduleServer(
    id,
    function(input, output, session) {
      output$filename <- renderUI({
        if (identical(input_list$source_level, "L2")) {
          return(div(
            tags$strong(input_list$output_table_id),
            div(paste0("L2 extract (", nrow(input_list$out_df), " rows)"))
          ))
        }
        req(input_list$data_filename)
        div(input_list$data_filename)
      })

      output$reorder_columns <- renderUI({
        req(input_list$output_table_id)
        checkboxInput(
          session$ns("reorder_columns"),
          "Reorder columns",
          value = FALSE
        )
      })

      observeEvent(
        input$reorder_columns,
        {
          if (isTRUE(input$reorder_columns)) {
            req_cols <- marinegeo.utils::utl_mg_column_order(
              input_list$output_table_id
            )
            input_list$display_col_order <- c(
              intersect(req_cols, colnames(input_list$out_df)),
              setdiff(colnames(input_list$out_df), req_cols)
            )
          } else {
            input_list$display_col_order <- NULL
          }
        },
        ignoreInit = TRUE
      )
    }
  )
}

# Row-based QC tests are communicated in the application sidebar,
# and by assigning a unique color per flag type in the DT table.

# Assign tests to particular table types in utl_run_all_qc.R

# Module overview
# 1. The QC tests should only run when the input data frame is updated:
#     observeEvent run QC tests when input_list$out_df is updated
#     when num rows of input_list$out_df is 0 or is item is NULL,
#     qc test list is set to NULL.
#
#    The existing flags dataframe is cleared to ensure that no rows are mistakenly flagged
#     when the new dataframe is displayed based on the previous table's results.
#
# 2. The "select_flag" sidebar UI will update to refresh which flags can be
#     selected - this select input allows user to only code rows by color for
#     all or a single QC test. The default is to assign a color for all QC results.
#
# 3. An observer refreshes the flags dataframe that is passed to the DT module based on updates
#     at (1) and (2). Sometimes, (1) may update but not (2) in situations where the selected flag
#     did not change
#     (i.e., when "all flags" is selected and the data is changed and all flags remains selected).

qc_flag_UI <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("registry_warning")), # stale (offline) QC rules alert
    uiOutput(ns("structural_warnings")), # structural test alerts
    uiOutput(ns("table_level_warnings")), # table-scoped test alerts
    uiOutput(ns("select_flag")),
    uiOutput(ns("hide_warn_toggle")), # hide-warns checkbox
    uiOutput(ns("acknowledged_note")), # issues waived by annotations
    uiOutput(ns("details_button"))
  )
}

qc_flag_server <- function(id, input_list) {
  moduleServer(
    id,
    function(input, output, session) {
      qc_flags_list <- reactiveVal(NULL)

      QC_TEST_LABELS <- c(
        qc_check_columns = "Missing columns",
        qc_check_data_types = "Data type mismatches",
        qc_check_categorical_values = "Invalid categorical values",
        qc_check_missing_values = "Missing required values",
        qc_check_numeric_ranges = "Out-of-range numeric values",
        qc_check_lookup_values = "Unrecognized or out-of-scope lookup values",
        qc_check_row_uniqueness = "Duplicate rows",
        qc_check_aggregation = "Grouped total do not add up"
      )

      STRUCTURAL_TESTS <- c("qc_check_columns", "qc_check_data_types")

      utl_run_all_qc <- function(df, output_table, annotations = NULL) {
        # Returns a qc_issues tibble: one row per problem, with columns
        # check / severity / row / column / col_index / value / issue.
        # With annotations, issues covered by a qc_waiver carry its
        # annotation_id and are shown as acknowledged. On L1 tabs pending
        # waivers count too, so the reviewer sees the status they would give.
        if (!"row_uuid" %in% names(df)) {
          annotations <- NULL
        }
        marinegeo.utils::qc_run(
          df,
          output_table,
          annotations = annotations,
          include_pending_waivers = !identical(input_list$source_level, "L2")
        )
      }

      # The empty flag table: no row carries a flag. Used both when new data
      # arrives and when the warn filter leaves nothing to color.
      empty_flag_df <- function() {
        tibble(
          flag = NA_character_,
          row_num = NA_integer_,
          .rows = 0
        )
      }

      # Reruns when the data changes, and when the annotations do
      # (a new or retracted waiver changes which issues are acknowledged).
      observeEvent(list(input_list$out_df, input_list$annotations), {
        # Reset the flag dataframe
        input_list$flag_df <- empty_flag_df()

        if (is.null(input_list$out_df) || nrow(input_list$out_df) == 0) {
          qc_flags_list(NULL)
          input_list$qc_issues <- NULL
          input_list$agg_failures <- NULL
        } else {
          qc_flags_list(utl_run_all_qc(
            input_list$out_df,
            input_list$output_table_id,
            input_list$annotations
          ))
          input_list$qc_issues <- qc_flags_list()
          # The same grouped result the Sample Event Summary tab renders. Held
          # on input_list so the sidebar count and that table can never disagree.
          input_list$agg_failures <- marinegeo.utils::qc_aggregation_failures(
            input_list$out_df,
            input_list$output_table_id
          )
        }
      })

      # Structural problems (missing columns, type mismatches): one row each.
      structural_issues <- reactive({
        req(qc_flags_list())
        qc_flags_list() %>%
          filter(check %in% STRUCTURAL_TESTS)
      })

      # Row-level flags as the table should currently show them: the issue rows
      # that color a row, minus the warn-level ones when the sidebar toggle is
      # checked. The dropdown, the coloring observer and the "nothing left to
      # show" test all read this, so they cannot disagree about what is hidden.
      visible_flag_table <- reactive({
        req(qc_flags_list())
        flag_table <- failures_to_flag_table(qc_flags_list())
        if (isTRUE(input$hide_warns)) {
          flag_table <- flag_table %>% filter(color_id != 2L)
        }
        if (isTRUE(input$hide_acknowledged)) {
          flag_table <- flag_table %>% filter(color_id != 3L)
        }
        flag_table
      })

      # Distinct row-level checks that produced at least one visible flag.
      row_level_tests <- reactive({
        visible_flag_table() %>%
          pull(test_name) %>%
          unique()
      })

      # Table-scoped findings: real issues that belong to no single row, so
      # they match neither the structural alerts nor the row-level flag table
      # and would otherwise vanish. qc_check_aggregation is the only such check
      # today -- each of its issues spans a group of rows.
      table_level_issues <- reactive({
        req(qc_flags_list())
        qc_flags_list() %>%
          filter(!check %in% STRUCTURAL_TESTS, is.na(row))
      })

      # Counts for the aggregation alert, taken from the tidy grouped result
      # rather than from the issue rows: the group key survives in `detail` only
      # as prose, so the number of affected sample events is not recoverable
      # from qc_issues without parsing it back out.
      agg_failure_summary <- reactive({
        failures <- dplyr::bind_rows(purrr::compact(input_list$agg_failures))
        if (nrow(failures) == 0) {
          return(NULL)
        }
        list(
          n_groups = nrow(failures),
          n_events = if ("sample_event_id" %in% names(failures)) {
            dplyr::n_distinct(failures$sample_event_id)
          } else {
            NA_integer_
          }
        )
      })

      pluralize <- function(n, unit) {
        paste0(n, " ", unit, if (n == 1) "" else "s")
      }

      agg_summary_text <- function(summary) {
        scope <- if (is.na(summary$n_events)) {
          pluralize(summary$n_groups, "group")
        } else {
          paste0(
            pluralize(summary$n_events, "sample event"),
            ", ",
            pluralize(summary$n_groups, "group")
          )
        }
        paste0(scope, " - see sample event summary tab")
      }

      failures_to_flag_table <- function(issues) {
        # severity is always present on issue rows, so color directly. An
        # issue acknowledged by a QC waiver (non-NA annotation_id) gets its own
        # color, 3; per row the lowest id wins, so an open issue on the same
        # row still shows.
        issues %>%
          filter(!check %in% STRUCTURAL_TESTS, !is.na(row)) %>%
          mutate(
            color_id = dplyr::case_when(
              !is.na(annotation_id) ~ 3L,
              severity == "warn" ~ 2L,
              TRUE ~ 1L
            ),
            test_name = check,
            row_num = as.integer(row)
          ) %>%
          select(test_name, color_id, row_num) %>%
          distinct()
      }

      output$select_flag <- renderUI({
        req(qc_flags_list())

        tests <- row_level_tests()

        if (length(tests) == 0) {
          flag_choices <- setNames("no_flags", "No row-level flags present")
        } else {
          labels <- dplyr::coalesce(
            QC_TEST_LABELS[tests],
            gsub("_", " ", tests)
          )
          flag_choices <- setNames(c("all", tests), c("Show all flags", labels))
        }

        # This re-renders whenever the hide-warns toggle changes which tests
        # are offered, so carry the current choice across the rebuild and fall
        # back to the first one when it no longer has visible flags.
        current <- isolate(input$select_flag)
        selectInput(
          session$ns("select_flag"),
          "Subset data by flag",
          choices = flag_choices,
          selected = if (!is.null(current) && current %in% flag_choices) {
            current
          } else {
            NULL
          }
        )
      })

      output$hide_warn_toggle <- renderUI({
        req(qc_flags_list())

        flag_table <- failures_to_flag_table(qc_flags_list())
        if (nrow(flag_table) == 0) {
          return(NULL)
        }

        has_warns <- any(flag_table$color_id == 2L)
        if (!has_warns) {
          return(NULL)
        }
        # This UI re-renders on every data change; without carrying the
        # current value the box would silently uncheck itself after each edit.
        checkboxInput(
          session$ns("hide_warns"),
          "Hide warning-level flags",
          value = isTRUE(isolate(input$hide_warns))
        )
      })

      # Shown only when waivers acknowledged at least one row-level issue.
      output$acknowledged_note <- renderUI({
        req(qc_flags_list())
        issues <- qc_flags_list()
        n_ack <- sum(!is.na(issues$annotation_id))
        if (n_ack == 0) {
          return(NULL)
        }
        has_ack_rows <- any(!is.na(issues$annotation_id) & !is.na(issues$row))
        tagList(
          div(
            class = "small text-muted",
            style = "margin-bottom: 4px;",
            paste0(
              n_ack,
              " QC issue",
              if (n_ack == 1) "" else "s",
              " acknowledged by QC waivers (gray rows); they no longer ",
              "count toward the QC status."
            )
          ),
          if (has_ack_rows) {
            checkboxInput(
              session$ns("hide_acknowledged"),
              "Hide acknowledged flags",
              value = isTRUE(isolate(input$hide_acknowledged))
            )
          }
        )
      })

      observe({
        req(input$select_flag)

        if (input$select_flag == "no_flags") {
          input_list$selected_flag <- "no_flags"
          return()
        }

        full_flag_table <- visible_flag_table()

        if (nrow(full_flag_table) == 0) {
          # Clear the flags as well: "no_flags" still renders every row and
          # joins flag_df, so leaving the previous flags in place would keep
          # coloring the rows the toggle is meant to have hidden.
          input_list$flag_df <- empty_flag_df()
          input_list$selected_flag <- "no_flags"
          return()
        }

        if (input$select_flag == "all") {
          input_list$flag_df <- full_flag_table %>%
            group_by(row_num) %>%
            summarize(flag = min(color_id), .groups = "drop")
          input_list$selected_flag <- "all"
        } else {
          # One check can flag the same row at both severities (e.g. two
          # columns breaking a warn and a fail rule). Keep one entry per row,
          # the most severe, or the row_num join duplicates the data row.
          test_flags <- full_flag_table %>%
            filter(test_name == input$select_flag) %>%
            group_by(row_num) %>%
            summarize(flag = min(color_id), .groups = "drop")
          if (nrow(test_flags) == 0) {
            # The selected test only had warn-level flags and they are now
            # hidden; the dropdown is about to drop it.
            input_list$flag_df <- empty_flag_df()
            input_list$selected_flag <- "no_flags"
            return()
          }
          input_list$flag_df <- test_flags
          input_list$selected_flag <- input$select_flag
        }
      })

      # Rule tables that could not be read from marinegeo-metadata and were
      # served from the package's offline snapshot instead. Without this the
      # app shows a clean pass for rules it never loaded, which is how a
      # newly-added rule looks like a rule that doesn't work.
      output$registry_warning <- renderUI({
        req(qc_flags_list())

        stale <- attr(qc_flags_list(), "stale_registries")
        if (length(stale) == 0) {
          return(NULL)
        }

        ref <- getOption("marinegeo.utils.metadata_ref", "main")

        tags$div(
          class = "alert alert-danger",
          style = "font-size: 0.85em; padding: 6px 10px; margin-bottom: 4px;",
          tags$strong("QC rules are out of date"),
          tags$div(
            paste0(
              "Could not read ",
              paste(stale, collapse = ", "),
              " from marinegeo-metadata (ref '",
              ref,
              "'); using the copy built into the package. ",
              "Rules added since then did not run."
            )
          )
        )
      })

      output$structural_warnings <- renderUI({
        req(qc_flags_list())

        issues <- structural_issues()
        if (nrow(issues) == 0) {
          return(NULL)
        }

        issue_labels <- c(
          missing_column = "Missing column",
          unexpected_column = "Unexpected column",
          wrong_order = "Wrong column order",
          type_mismatch = "Type mismatch"
        )

        # One alert box per check; each bullet describes a flagged column so the
        # sidebar stays compact when a check flags many columns.
        tags$div(
          purrr::map(unique(issues$check), function(chk) {
            sub <- issues[issues$check == chk, , drop = FALSE]
            labels <- unname(issue_labels[sub$issue])
            labels[is.na(labels)] <- sub$issue[is.na(labels)]
            bullets <- paste0(labels, ": ", sub$column)
            tm <- sub$issue == "type_mismatch" & !is.na(sub$value)
            bullets[tm] <- paste0(bullets[tm], " (found ", sub$value[tm], ")")

            tags$div(
              class = "alert alert-warning",
              style = "font-size: 0.85em; padding: 6px 10px; margin-bottom: 4px;",
              tags$strong(QC_TEST_LABELS[chk]),
              tags$ul(
                style = "margin: 4px 0 0 0; padding-left: 18px;",
                purrr::map(bullets, tags$li)
              )
            )
          })
        )
      })

      # One alert box per table-scoped check.
      #
      # Aggregation findings are summarized to a single sentence: one bullet per
      # failing group names the whole group key, which on a real file filled the
      # sidebar and pushed everything else out of view. The groups themselves
      # are in the Sample Event Summary tab. Any other table-scoped check still
      # gets bullets from `detail`, which reads as a sentence where the issue
      # code and column alone would not say which group failed.
      output$table_level_warnings <- renderUI({
        req(qc_flags_list())

        issues <- table_level_issues()
        if (nrow(issues) == 0) {
          return(NULL)
        }

        # A large file can fail many groups at once and the sidebar is narrow.
        MAX_BULLETS <- 10L

        # Acknowledged issues (non-NA annotation_id) don't set the color: a
        # check whose issues are all waived drops to a neutral alert.
        alert_box <- function(chk, sub, body) {
          open <- is.na(sub$annotation_id)
          tags$div(
            class = if (any(sub$severity[open] == "fail", na.rm = TRUE)) {
              "alert alert-danger"
            } else if (any(open)) {
              "alert alert-warning"
            } else {
              "alert alert-secondary"
            },
            style = "font-size: 0.85em; padding: 6px 10px; margin-bottom: 4px;",
            tags$strong(dplyr::coalesce(
              unname(QC_TEST_LABELS[chk]),
              gsub("_", " ", chk)
            )),
            body
          )
        }

        tags$div(
          purrr::map(unique(issues$check), function(chk) {
            sub <- issues[issues$check == chk, , drop = FALSE]

            summary <- if (chk == "qc_check_aggregation") {
              agg_failure_summary()
            } else {
              NULL
            }

            n_ack <- sum(!is.na(sub$annotation_id))
            ack_text <- if (n_ack > 0) {
              paste0(" (", n_ack, " acknowledged by QC waivers)")
            }

            # Falling through to the bullets when the summary is unavailable
            # keeps the finding visible rather than dropping it.
            if (!is.null(summary)) {
              return(alert_box(
                chk,
                sub,
                tags$div(
                  style = "margin-top: 4px;",
                  paste0(agg_summary_text(summary), ack_text)
                )
              ))
            }

            bullets <- dplyr::coalesce(
              sub$detail,
              paste0(sub$issue, ": ", sub$column)
            )
            n_hidden <- max(0L, length(bullets) - MAX_BULLETS)
            if (n_hidden > 0L) {
              bullets <- c(
                bullets[seq_len(MAX_BULLETS)],
                paste0("...and ", n_hidden, " more")
              )
            }

            alert_box(
              chk,
              sub,
              tags$ul(
                style = "margin: 4px 0 0 0; padding-left: 18px;",
                purrr::map(bullets, tags$li)
              )
            )
          })
        )
      })

      ## Code to provide detail on flag violations
      output$details_button <- renderUI({
        req(input_list$selected_flag)

        # enforce conditions
        if (
          !is.null(input_list$selected_flag) &&
            input_list$selected_flag != "no_flags" &&
            input_list$selected_flag != "all"
        ) {
          actionButton(session$ns("show_details"), "Show Flag Details")
        }
      })

      # Functionality of the Button
      observeEvent(input$show_details, {
        #get the table with the QC test details
        table <- utl_get_qc_details(input_list$selected_flag, qc_flags_list())
        #Render the table in shiny format
        output$flag_table <- renderTable({
          table
        })

        #Create the pop-up.
        showModal(
          modalDialog(
            title = paste("Flag:", input_list$selected_flag),
            tableOutput(session$ns("flag_table")),
            easyClose = TRUE
          )
        )
      })

      utl_get_qc_details <- function(selected_flag, issues) {
        detail <- issues %>%
          filter(check == selected_flag) %>%
          select(column, value, issue) %>%
          distinct() %>%
          select(where(~ !all(is.na(.x))))

        if (nrow(detail) == 0) {
          return(tibble(issue = "No additional details available."))
        }
        detail
      }
    }
  )
}
