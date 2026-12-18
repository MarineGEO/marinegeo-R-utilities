#' Plot annual time-series data with grouped lines
#'
#' @description
#' Creates a `ggplot2` line-and-point chart for visualizing yearly MarineGEO
#' monitoring data. Each level of `y_grouping_var` is drawn as a separate
#' colored line. Optionally, the chart can be faceted by a categorical
#' variable and y-axis limits can be fixed.
#'
#' The function plots the values it is given and does no averaging: `df` must
#' hold one row per point. Use [viz_mg_summarize_surveys()] with `by = "year"`
#' to prepare data from sites that may be surveyed several times a year, or
#' [viz_mg_timeseries_date()] to plot each survey on its sampling date.
#'
#' To render the result as an interactive plotly widget, pass the returned
#' object to [viz_mg_ggplotly()].
#'
#' @param df A data frame containing the columns named by `x_var`, `y_var`,
#'   `y_grouping_var`, and (if supplied) `facet_var`.
#' @param y_var Character scalar. Name of the column in `df` to map to the
#'   y-axis (the response variable).
#' @param x_var Character scalar. Name of the column in `df` to map to the
#'   x-axis. Defaults to `"year"`. The column is treated as a discrete axis
#'   via [ggplot2::scale_x_discrete()].
#' @param y_label Character scalar. Label to display on the y-axis.
#' @param y_limits Numeric vector of length 2, `c(min, max)`, passed to
#'   [ggplot2::ylim()]. If `NULL` (default), axis limits are determined
#'   automatically. **Note:** data points outside the specified range are
#'   silently dropped by ggplot2.
#' @param y_grouping_var Character scalar. Name of the column in `df` whose
#'   unique values define the line groups (color and line grouping).
#' @param facet_var Character scalar or `NULL` (default). Name of the column
#'   in `df` to use for [ggplot2::facet_wrap()] panels. When `NULL`, no
#'   faceting is applied.
#' @param facet_num_cols Positive integer or `NULL` (default). Number of
#'   columns passed to [ggplot2::facet_wrap()] as `ncol`. Ignored when
#'   `facet_var` is `NULL`.
#' @param plot_theme A complete ggplot2 theme object (e.g.,
#'   `ggplot2::theme_bw()`) or `NULL` (default). When non-`NULL`, the theme
#'   is added to the plot with `+`.
#'
#' @return A `ggplot` object. The caller is responsible for printing or saving
#'   the plot (e.g., with [ggplot2::ggsave()]) or converting it to an
#'   interactive widget with [viz_mg_ggplotly()].
#'
#' @details
#' The x-axis is rendered as a discrete scale. A numeric `x_var` is converted
#' to a factor covering every year from the first to the last in `df`, so years
#' with no observations keep their place on the axis. Supply a factor to control
#' the levels yourself.
#'
#' `y_limits` is applied via [ggplot2::ylim()], which drops data points
#' outside the specified range. Use [ggplot2::coord_cartesian()] directly on
#' the returned object if you need to zoom without dropping data.
#'
#' @export
#'
#' @examples
#' df <- data.frame(
#'   year    = factor(rep(2020:2022, each = 2)),
#'   cover   = c(10, 20, 15, 25, 12, 18),
#'   species = rep(c("Halodule wrightii", "Thalassia testudinum"), 3),
#'   site    = rep(c("Site A", "Site B", "Site A"), each = 2)
#' )
#'
#' # Minimal call
#' viz_mg_timeseries_annual(
#'   df             = df,
#'   y_var          = "cover",
#'   y_label        = "Percent cover",
#'   y_grouping_var = "species"
#' )
#'
#' # Faceted by site with fixed y limits and a theme
#' viz_mg_timeseries_annual(
#'   df             = df,
#'   y_var          = "cover",
#'   y_label        = "Percent cover",
#'   y_grouping_var = "species",
#'   facet_var      = "site",
#'   facet_num_cols = 2L,
#'   y_limits       = c(0, 100),
#'   plot_theme     = ggplot2::theme_bw()
#' )
viz_mg_timeseries_annual <- function(
  df,
  y_var,
  x_var = "year",
  y_label,
  y_limits = NULL,
  y_grouping_var,
  facet_var = NULL,
  facet_num_cols = NULL,
  plot_theme = NULL
) {
  .viz_timeseries_validate(
    df = df,
    y_var = y_var,
    x_var = x_var,
    y_label = y_label,
    y_limits = y_limits,
    y_grouping_var = y_grouping_var,
    facet_var = facet_var,
    facet_num_cols = facet_num_cols,
    plot_theme = plot_theme
  )

  # A discrete scale draws no labels for a numeric column, so convert it.
  if (is.numeric(df[[x_var]])) {
    df[[x_var]] <- .viz_year_factor(df[[x_var]])
  }

  .viz_timeseries_build(
    df = df,
    x_scale = ggplot2::scale_x_discrete(drop = FALSE),
    y_var = y_var,
    x_var = x_var,
    x_label = x_var,
    y_label = y_label,
    y_limits = y_limits,
    y_grouping_var = y_grouping_var,
    facet_var = facet_var,
    facet_num_cols = facet_num_cols,
    plot_theme = plot_theme
  )
}

#' Plot time-series data by sampling date
#'
#' @description
#' Like [viz_mg_timeseries_annual()], but the x-axis is a continuous calendar
#' axis and each point sits on the date it was sampled. Use it for sites
#' surveyed several times a year, or to see whether a change between years could
#' reflect when in the year the data were collected.
#'
#' The function plots the values it is given and does no averaging: `df` must
#' hold one row per point. Use [viz_mg_summarize_surveys()] to prepare it.
#'
#' @inheritParams viz_mg_timeseries_annual
#' @param x_var Character scalar. Name of the `Date` column in `df` to map to
#'   the x-axis. Defaults to `"survey_date"`, the column returned by
#'   [viz_mg_summarize_surveys()].
#'
#' @inherit viz_mg_timeseries_annual return
#'
#' @details
#' Lines connect consecutive points in date order, including across surveys in
#' which a group has no row.
#'
#' `y_limits` is applied via [ggplot2::ylim()], which drops data points
#' outside the specified range.
#'
#' @seealso [viz_mg_summarize_surveys()], [viz_mg_ggplotly()]
#'
#' @export
#'
#' @examples
#' df <- data.frame(
#'   survey_date = as.Date(c("2025-07-10", "2025-10-12", "2026-01-15")),
#'   cover       = c(45, 36, 60),
#'   species     = "Thalassia testudinum"
#' )
#'
#' viz_mg_timeseries_date(
#'   df             = df,
#'   y_var          = "cover",
#'   y_label        = "Percent cover",
#'   y_grouping_var = "species"
#' )
viz_mg_timeseries_date <- function(
  df,
  y_var,
  x_var = "survey_date",
  y_label,
  y_limits = NULL,
  y_grouping_var,
  facet_var = NULL,
  facet_num_cols = NULL,
  plot_theme = NULL
) {
  .viz_timeseries_validate(
    df = df,
    y_var = y_var,
    x_var = x_var,
    y_label = y_label,
    y_limits = y_limits,
    y_grouping_var = y_grouping_var,
    facet_var = facet_var,
    facet_num_cols = facet_num_cols,
    plot_theme = plot_theme
  )

  if (!inherits(df[[x_var]], "Date")) {
    stop("`x_var` column '", x_var, "' must be of class Date.")
  }

  .viz_timeseries_build(
    df = df,
    x_scale = ggplot2::scale_x_date(date_labels = "%b %Y"),
    y_var = y_var,
    x_var = x_var,
    x_label = "Sampling date",
    y_label = y_label,
    y_limits = y_limits,
    y_grouping_var = y_grouping_var,
    facet_var = facet_var,
    facet_num_cols = facet_num_cols,
    plot_theme = plot_theme
  )
}

# ---------------------------------------------------------------------------
# Internal helpers shared by the viz_mg_* functions
# ---------------------------------------------------------------------------

.viz_assert_chr_scalar <- function(x, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    stop("`", name, "` must be a single non-NA character string.")
  }
}

.viz_assert_column <- function(df, col, name) {
  .viz_assert_chr_scalar(col, name)
  if (!col %in% colnames(df)) {
    stop("`", name, "` column '", col, "' not found in `df`.")
  }
}

# Numeric years to a factor that keeps a place for years without data.
.viz_year_factor <- function(x) {
  values <- sort(unique(x[is.finite(x)]))
  if (length(values) > 0 && all(values == floor(values))) {
    values <- seq(min(values), max(values))
  }
  factor(x, levels = values)
}

.viz_timeseries_validate <- function(
  df,
  y_var,
  x_var,
  y_label,
  y_limits,
  y_grouping_var,
  facet_var,
  facet_num_cols,
  plot_theme
) {
  if (!is.data.frame(df)) {
    stop("`df` must be a data frame.")
  }

  .viz_assert_column(df, y_var, "y_var")
  .viz_assert_column(df, x_var, "x_var")
  .viz_assert_column(df, y_grouping_var, "y_grouping_var")
  .viz_assert_chr_scalar(y_label, "y_label")

  if (!is.null(facet_var)) {
    .viz_assert_column(df, facet_var, "facet_var")
  }

  if (!is.null(y_limits)) {
    if (!is.numeric(y_limits) || length(y_limits) != 2L || anyNA(y_limits)) {
      stop("`y_limits` must be a numeric vector of length 2 with no NA values.")
    }
  }

  if (!is.null(facet_num_cols)) {
    if (
      !is.numeric(facet_num_cols) ||
        length(facet_num_cols) != 1L ||
        is.na(facet_num_cols) ||
        facet_num_cols != floor(facet_num_cols) ||
        facet_num_cols < 1L
    ) {
      stop("`facet_num_cols` must be a single positive whole number.")
    }
  }

  if (!is.null(plot_theme) && !inherits(plot_theme, "theme")) {
    stop(
      "`plot_theme` must be a ggplot2 theme object (e.g., `ggplot2::theme_bw()`)."
    )
  }

  invisible(NULL)
}

.viz_timeseries_build <- function(
  df,
  x_scale,
  y_var,
  x_var,
  x_label,
  y_label,
  y_limits,
  y_grouping_var,
  facet_var,
  facet_num_cols,
  plot_theme
) {
  plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = .data[[x_var]],
      y = .data[[y_var]],
      color = .data[[y_grouping_var]],
      group = .data[[y_grouping_var]]
    )
  ) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_point() +
    x_scale +
    ggplot2::ylab(y_label) +
    ggplot2::xlab(x_label)

  if (!is.null(facet_var)) {
    if (!is.null(facet_num_cols)) {
      plot <- plot +
        ggplot2::facet_wrap(
          ggplot2::vars(.data[[facet_var]]),
          ncol = facet_num_cols
        )
    } else {
      plot <- plot +
        ggplot2::facet_wrap(ggplot2::vars(.data[[facet_var]]))
    }
  }

  if (!is.null(y_limits)) {
    plot <- plot + ggplot2::ylim(y_limits[1], y_limits[2])
  }

  if (!is.null(plot_theme)) {
    plot <- plot + plot_theme
  }

  return(plot)
}
