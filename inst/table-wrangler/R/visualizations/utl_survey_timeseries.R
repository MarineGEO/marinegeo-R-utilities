# Shared by the seagrass modules: a time-series line plot that can be switched
# between one point per year and one point per survey.
#
# Keep this file in R/visualizations/. app.R source()s that folder into the
# global environment, so the modules there cannot see a helper defined in R/.

timeseries_axis_input <- function(input_id) {
  radioButtons(
    input_id,
    label = "X axis",
    choices = c("Year" = "year", "Sampling date" = "survey"),
    selected = "year",
    inline = TRUE
  )
}

# `df` holds quadrat-level rows with sample_event_id, sample_collection_date and
# site_name. Each survey is averaged on its own before any annual mean is taken.
plot_survey_timeseries <- function(df, axis, y_var, y_grouping_var, ...) {
  # The warning means a sample_event_id covers several surveys, which makes the
  # plotted values wrong, so show it in the app and not only in the console.
  df_summary <- withCallingHandlers(
    marinegeo.utils::viz_mg_summarize_surveys(
      df,
      y_var = y_var,
      y_grouping_var = y_grouping_var,
      by = axis
    ),
    warning = function(w) {
      showNotification(
        conditionMessage(w),
        id = "long_sample_events",
        type = "warning",
        duration = NULL
      )
    }
  )

  plot_fn <- if (axis == "survey") {
    marinegeo.utils::viz_mg_timeseries_date
  } else {
    marinegeo.utils::viz_mg_timeseries_annual
  }

  plot_fn(df = df_summary, y_var = y_var, y_grouping_var = y_grouping_var, ...)
}
