DT_table_UI <- function(id) {
  ns <- NS(id)
  tagList(
    DTOutput(ns("table"))
  )
}

DT_table_server <- function(id, input_list) {
  moduleServer(
    id,
    function(input, output, session) {
      # The table as displayed, and for each displayed row its row number in
      # input_list$out_df. Filtering by flag drops rows, so a DT row index is
      # only an out_df row number by way of `row_num`.
      plot_data <- reactive({
        req(input_list$selected_flag)

        df <- input_list$out_df
        row_num <- seq_len(nrow(df))

        df$flag <- input_list$flag_df$flag[
          match(row_num, input_list$flag_df$row_num)
        ]

        # Tabs with annotations: a visible count of the active and pending
        # annotations matching each row, placed first so the marker is in
        # view. `.ann_pending` (hidden) is 1 when every match is pending.
        annotated <- input_list$annotated_rows
        if (!is.null(annotated)) {
          i <- match(row_num, annotated$row_num)
          n <- dplyr::coalesce(as.integer(annotated$n[i]), 0L)
          n_pending <- dplyr::coalesce(as.integer(annotated$n_pending[i]), 0L)
          df <- df %>%
            mutate(
              annotations = n,
              .ann_pending = as.integer(n > 0L & n_pending == n)
            ) %>%
            relocate(annotations)
        }

        if (!input_list$selected_flag %in% c("all", "no_flags")) {
          keep <- !is.na(df$flag)
          df <- df[keep, , drop = FALSE]
          row_num <- row_num[keep]
        }

        if (!is.null(input_list$display_col_order)) {
          df <- df %>%
            select(
              any_of(c("annotations", ".ann_pending")),
              any_of(input_list$display_col_order),
              everything()
            )
        }

        list(df = df, row_num = row_num)
      })

      output$table <- renderDT({
        plot_df <- plot_data()$df

        table <- plot_df %>%
          DT::datatable(
            style = "default",
            selection = list(target = 'cell'),
            # Hide the flag column, only used for color
            options = list(
              columnDefs = list(list(
                visible = FALSE,
                targets = intersect(c("flag", ".ann_pending"), names(plot_df))
              )),
              pageLength = 50
            )
          ) %>%
          # Color rows based on flag
          DT::formatStyle(
            "flag",
            target = 'row',
            backgroundColor = DT::styleEqual(
              1:3,
              c("#f96161", "#fff3cd", "#e2e6ea")
              #  fail       warn     acknowledged
            )
          )

        if ("annotations" %in% names(plot_df)) {
          table <- table %>%
            DT::formatStyle(
              "annotations",
              backgroundColor = DT::styleInterval(
                0,
                c("transparent", "#cfe2ff")
              ),
              fontWeight = DT::styleInterval(0, c("normal", "bold")),
              color = DT::styleInterval(0, c("#adb5bd", "#084298"))
            ) %>%
            # Matched by pending annotations only: amber instead of blue.
            DT::formatStyle(
              "annotations",
              valueColumns = ".ann_pending",
              backgroundColor = DT::styleEqual(1L, "#ffe8a1"),
              color = DT::styleEqual(1L, "#8a5a00")
            )
        }

        table
      })

      # Update `input_list` with the latest selected cells: the cell matrix,
      # the column names, and the out_df row numbers of the selected rows.
      observeEvent(input$table_cells_selected, {
        cells <- input$table_cells_selected
        pd <- isolate(plot_data())

        if (nrow(cells) > 0) {
          # With row names shown, DT's column index j is the j-th column of
          # the displayed data; its row index is a row of the displayed data.
          column_names <- names(pd$df)[unique(cells[, 2])]
          column_names <- setdiff(
            column_names,
            c("flag", "annotations", ".ann_pending")
          )
          selected_rows <- pd$row_num[unique(cells[, 1])]
        } else {
          column_names <- NULL
          selected_rows <- integer(0)
        }

        input_list$table_selections <- list(
          # A matrix
          selected_cells = cells,
          # A vector of column names from `df`
          selected_columns = column_names,
          # Row numbers in input_list$out_df
          selected_rows = selected_rows
        )
        if (length(selected_rows) > 0) {
          input_list$last_selection_source <- "data"
        }
      })
    }
  )
}
