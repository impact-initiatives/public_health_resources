make_obs_df <- function() {
  data.frame(
    uuid = paste0("ob", 1:5),
    enum_id = "e1",
    date_survey = "2025-01-01",
    admin1 = "A",
    admin2 = "B",
    site = "S",
    water_source_observed = c("piped", "borehole", "piped", "surface", "piped"),
    latrine_condition = c("clean", "dirty", "dirty", "not_functional", "dirty"),
    stringsAsFactors = FALSE
  )
}

test_that("ObservationData generates QualDataAnalytics through the registry", {
  obs <- suppressWarnings(suppressMessages(ObservationData$new(make_obs_df(), dataset_name = "obs_test")))
  suppressWarnings(suppressMessages(obs$standardize()))
  expect_s3_class(obs, "Data")

  qa <- suppressWarnings(suppressMessages(
    obs$generate_data_analytics(stage = "standardized", framework = Framework$new())
  ))
  expect_s3_class(qa, "QualDataAnalytics")

  qdap <- qa$get(field = "..qual_dap")$get(field = "..log_df")
  lat <- qdap[qdap$variable == "latrine_condition", ]
  expect_equal(unique(lat$primary_code), "Hygiene")
})
