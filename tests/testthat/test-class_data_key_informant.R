make_ki_df <- function() {
  data.frame(
    uuid = paste0("ki", 1:6),
    enum_id = "e1",
    date_survey = "2025-01-01",
    admin1 = "A",
    admin2 = "B",
    site = "S",
    ki_role = c("teacher", "chief", "teacher", "nurse", "chief", "teacher"),
    fsl_food_types = c("cereals", "cereals pulses", "pulses", "cereals", "pulses", "cereals pulses"),
    stringsAsFactors = FALSE
  )
}

build_ki <- function() {
  ki <- suppressWarnings(suppressMessages(KeyInformantData$new(make_ki_df(), dataset_name = "ki_test")))
  suppressWarnings(suppressMessages(ki$standardize()))
  ki
}

test_that("KeyInformantData initializes and maps schema variables", {
  ki <- build_ki()
  expect_s3_class(ki, "KeyInformantData")
  expect_s3_class(ki, "Data")
  vm <- ki$get(field = "..variable_map")
  expect_equal(vm[["fsl_food_types"]], "fsl_food_types")
})

test_that("KeyInformantData generates QualDataAnalytics via the registry", {
  ki <- build_ki()
  qa <- suppressWarnings(suppressMessages(
    ki$generate_data_analytics(stage = "standardized", framework = Framework$new())
  ))
  expect_s3_class(qa, "QualDataAnalytics")
  qdap <- qa$get(field = "..qual_dap")$get(field = "..log_df")
  expect_true("fsl_food_types" %in% qdap$variable)
})

test_that("KeyInformantData analytics without a framework does not return analytics", {
  ki <- build_ki()
  qa <- suppressWarnings(suppressMessages(
    try(ki$generate_data_analytics(stage = "standardized"), silent = TRUE)
  ))
  expect_false(inherits(qa, "QualDataAnalytics"))
})
