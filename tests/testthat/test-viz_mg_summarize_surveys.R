# ---------------------------------------------------------------------------
# Shared fixture: one site surveyed twice in 2025 and once in 2026. Quadrat
# numbers repeat, and the surveys cover different numbers of quadrats.
# ---------------------------------------------------------------------------

.survey_df <- data.frame(
  site_name = "Site A",
  sample_event_id = c(rep("A_JAN", 2), rep("A_JUL", 4), "A_2026"),
  sample_collection_date = as.Date(c(
    "2025-01-15",
    "2025-01-16",
    rep("2025-07-10", 4),
    "2026-02-01"
  )),
  quadrat = c(1, 2, 1, 2, 3, 4, 1),
  species = "Sp A",
  cover = c(10, 20, 50, 50, 60, 60, 30),
  stringsAsFactors = FALSE
)

# ---------------------------------------------------------------------------
# Aggregation
# ---------------------------------------------------------------------------

test_that("each survey gets its own mean, dated by its first sampling day", {
  result <- viz_mg_summarize_surveys(.survey_df, "cover", "species")

  expect_equal(result$sample_event_id, c("A_JAN", "A_JUL", "A_2026"))
  expect_equal(result$cover, c(15, 55, 30))
  expect_equal(
    result$survey_date,
    as.Date(c("2025-01-15", "2025-07-10", "2026-02-01"))
  )
  expect_false(dplyr::is_grouped_df(result))
})

test_that("annual values weight surveys equally, not by quadrat count", {
  result <- viz_mg_summarize_surveys(
    .survey_df,
    "cover",
    "species",
    by = "year"
  )

  expect_equal(result$year, c(2025, 2026))
  # Pooling the six 2025 quadrats would give 41.7 instead of 35
  expect_equal(result$cover, c(35, 30))
  expect_equal(result$n_surveys, c(2L, 1L))
})

test_that("one survey per year gives the same values by survey and by year", {
  df <- .survey_df[.survey_df$sample_event_id != "A_JUL", ]

  expect_equal(
    viz_mg_summarize_surveys(df, "cover", "species", by = "year")$cover,
    viz_mg_summarize_surveys(df, "cover", "species", by = "survey")$cover
  )
})

test_that("an event ID shared by two sites is kept separate", {
  df <- .survey_df[1:2, ]
  df$site_name <- c("Site A", "Site B")

  result <- viz_mg_summarize_surveys(df, "cover", "species")

  expect_equal(result$cover, c(10, 20))
  expect_equal(
    result$survey_date,
    as.Date(c("2025-01-15", "2025-01-16"))
  )
})

# ---------------------------------------------------------------------------
# Missing values and absences
# ---------------------------------------------------------------------------

test_that("missing values are ignored but still date the survey", {
  df <- .survey_df
  df$cover[1] <- NA

  result <- viz_mg_summarize_surveys(df, "cover", "species")

  expect_equal(result$cover[1], 20)
  expect_equal(result$survey_date[1], as.Date("2025-01-15"))
})

test_that("a group absent from a survey is not filled with zero", {
  df <- .survey_df
  df$species[df$sample_event_id == "A_JAN"] <- "Sp B"

  by_survey <- viz_mg_summarize_surveys(df, "cover", "species")
  by_year <- viz_mg_summarize_surveys(df, "cover", "species", by = "year")

  expect_equal(nrow(by_survey), 3L)
  expect_equal(
    by_year$cover[by_year$species == "Sp A" & by_year$year == 2025],
    55
  )
})

# ---------------------------------------------------------------------------
# Warnings and input validation
# ---------------------------------------------------------------------------

test_that("an event spanning more than 31 days warns", {
  df <- .survey_df
  df$sample_event_id[df$sample_event_id == "A_JUL"] <- "A_JAN"

  expect_warning(
    viz_mg_summarize_surveys(df, "cover", "species"),
    "A_JAN"
  )
})

test_that("ordinary multi-day events do not warn", {
  expect_no_warning(viz_mg_summarize_surveys(.survey_df, "cover", "species"))
})

test_that("invalid input stops with informative errors", {
  expect_error(
    viz_mg_summarize_surveys(list(), "cover", "species"),
    "data frame"
  )
  expect_error(
    viz_mg_summarize_surveys(.survey_df, "nonexistent", "species"),
    "nonexistent"
  )
  expect_error(
    viz_mg_summarize_surveys(.survey_df, "species", "species"),
    "numeric"
  )

  df <- .survey_df
  df$sample_collection_date <- as.character(df$sample_collection_date)
  expect_error(viz_mg_summarize_surveys(df, "cover", "species"), "date")
})
