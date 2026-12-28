#' Average survey data for a time-series plot
#'
#' @description
#' Reduces quadrat-level (or finer) rows to one mean per plotted point, for use
#' with [viz_mg_timeseries_annual()] or [viz_mg_timeseries_date()]. Sites
#' surveyed several times in a year are handled explicitly: values are always
#' averaged within a survey first, and only then across the surveys in a year.
#'
#' @param df A data frame with one row per observation (e.g., the cover of one
#'   species in one quadrat).
#' @param y_var Character scalar. Name of the numeric column to average.
#' @param y_grouping_var Character scalar. Name of the column whose values are
#'   averaged separately and drawn as separate lines (e.g., species).
#' @param by Either `"survey"` (default) for one mean per survey, or `"year"`
#'   for one mean per year.
#' @param site_var Character scalar. Name of the site column. Defaults to
#'   `"site_name"`.
#' @param event_var Character scalar. Name of the column identifying a survey.
#'   Defaults to `"sample_event_id"`.
#' @param date_var Character scalar. Name of the sampling date column (`Date` or
#'   date-time). Defaults to `"sample_collection_date"`.
#'
#' @return An ungrouped tibble holding the `site_var` and `y_grouping_var`
#'   columns, the mean in a column named after `y_var`, and:
#'   \describe{
#'     \item{`by = "survey"`}{the `event_var` column, `survey_date` (`Date`) and
#'       `year`.}
#'     \item{`by = "year"`}{`year` and `n_surveys`, the number of surveys
#'       averaged.}
#'   }
#'
#' @details
#' A survey is dated by its first sampling day, since some surveys take several
#' days. That date also decides which year the survey belongs to.
#'
#' Annual values are the mean of the survey means, so each survey counts equally
#' no matter how many quadrats it covered.
#'
#' Missing values of `y_var` are ignored, and a group with no values in a survey
#' has no row for it. Absences are **not** filled with zero: an annual mean only
#' uses the surveys in which the group was recorded. Backfill zeros beforehand
#' if absences should count.
#'
#' A warning is given when one `event_var` value spans more than 31 days. That
#' usually means several surveys share an identifier, in which case they would
#' be averaged into a single point.
#'
#' @seealso [viz_mg_timeseries_annual()], [viz_mg_timeseries_date()]
#'
#' @export
#'
#' @examples
#' df <- data.frame(
#'   site_name = "Site A",
#'   sample_event_id = rep(c("A_2025_JAN", "A_2025_JUL"), each = 2),
#'   sample_collection_date = as.Date(
#'     rep(c("2025-01-15", "2025-07-10"), each = 2)
#'   ),
#'   quadrat = c(1, 2, 1, 2),
#'   scientific_name = "Thalassia testudinum",
#'   percent_cover = c(10, 20, 50, 60)
#' )
#'
#' # One mean per survey
#' viz_mg_summarize_surveys(df, "percent_cover", "scientific_name")
#'
#' # One mean per year
#' viz_mg_summarize_surveys(df, "percent_cover", "scientific_name", by = "year")
viz_mg_summarize_surveys <- function(
  df,
  y_var,
  y_grouping_var,
  by = c("survey", "year"),
  site_var = "site_name",
  event_var = "sample_event_id",
  date_var = "sample_collection_date"
) {
  # --- Input validation -------------------------------------------------------
  if (!is.data.frame(df)) {
    stop("`df` must be a data frame.")
  }
  by <- match.arg(by)

  .viz_assert_column(df, y_var, "y_var")
  .viz_assert_column(df, y_grouping_var, "y_grouping_var")
  .viz_assert_column(df, site_var, "site_var")
  .viz_assert_column(df, event_var, "event_var")
  .viz_assert_column(df, date_var, "date_var")

  if (!is.numeric(df[[y_var]])) {
    stop("`y_var` column '", y_var, "' must be numeric.")
  }
  if (!inherits(df[[date_var]], c("Date", "POSIXt"))) {
    stop("`date_var` column '", date_var, "' must be a date.")
  }

  df <- dplyr::ungroup(df)
  survey_keys <- c(site_var, event_var)

  # --- Date each survey -------------------------------------------------------
  # Done before missing values are dropped, so that every group in a survey is
  # plotted at the same date.
  surveys <- df |>
    dplyr::mutate(.date = lubridate::as_date(.data[[date_var]])) |>
    dplyr::filter(!is.na(.data$.date)) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(survey_keys))) |>
    dplyr::summarize(
      survey_date = min(.data$.date),
      .span = as.numeric(max(.data$.date) - min(.data$.date)),
      .groups = "drop"
    )

  long_events <- unique(surveys[[event_var]][surveys$.span > 31])
  if (length(long_events) > 0) {
    warning(
      "These `",
      event_var,
      "` values span more than 31 days and may combine several surveys: ",
      paste(long_events, collapse = ", "),
      call. = FALSE
    )
  }

  surveys <- surveys |>
    dplyr::mutate(year = lubridate::year(.data$survey_date)) |>
    dplyr::select(dplyr::all_of(c(survey_keys, "survey_date", "year")))

  # --- Average within each survey ---------------------------------------------
  survey_means <- df |>
    dplyr::filter(!is.na(.data[[y_var]])) |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(survey_keys, y_grouping_var)))
    ) |>
    dplyr::summarize(
      dplyr::across(dplyr::all_of(y_var), mean),
      .groups = "drop"
    ) |>
    dplyr::left_join(surveys, by = survey_keys) |>
    dplyr::arrange(.data[[site_var]], .data$survey_date)

  if (by == "survey") {
    return(survey_means)
  }

  # --- Average the surveys in each year ---------------------------------------
  survey_means |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(site_var, "year", y_grouping_var)))
    ) |>
    dplyr::summarize(
      dplyr::across(dplyr::all_of(y_var), mean),
      n_surveys = dplyr::n(),
      .groups = "drop"
    )
}
