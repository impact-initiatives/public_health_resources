make_qa <- function() {
  df <- data.frame(
    uuid = paste0("ki", 1:6),
    fsl_food_types = c("cereals", "cereals pulses", "pulses", "cereals", "pulses", "cereals pulses"),
    ki_role = c("teacher", "teacher", "teacher", "other", "other", "teacher"),
    stringsAsFactors = FALSE
  )
  suppressWarnings(suppressMessages(QualDataAnalytics$new(
    data = df,
    framework = Framework$new(),
    variable_map = list(fsl_food_types = "fsl_food_types", ki_role = "ki_role"),
    variable_label = list(fsl_food_types = "Food types", ki_role = "Role"),
    value_label = list(
      fsl_food_types = list(cereals = "Cereals", pulses = "Pulses", meat = "Meat"),
      ki_role = list(teacher = "Teacher", other = "Other")
    )
  )))
}

test_that("QualDataAnalytics requires a Framework", {
  expect_error(suppressWarnings(suppressMessages(QualDataAnalytics$new(data = data.frame(uuid = 1)))))
})

test_that("QualDataAnalytics populates qual DAP with schema default codes", {
  qa <- make_qa()
  expect_s3_class(qa$get(field = "..qual_dap"), "QualDataAnalysisPlanLog")
  expect_s3_class(qa$get(field = "..data_analysis_plan"), "QuantDataAnalysisPlanLog")
  qdap <- qa$get(field = "..qual_dap")$get(field = "..log_df")
  fsl <- qdap[qdap$variable == "fsl_food_types", ]
  expect_equal(unique(fsl$primary_code), "Quantity")
  expect_equal(unique(fsl$secondary_code), "Diversity")
})

test_that("QualDataAnalytics run_analysis gives unweighted frequencies", {
  qa <- make_qa()
  suppressWarnings(suppressMessages(qa$run_analysis()))
  res <- qa$get(field = "..analysis_results")$base
  fsl <- res[["fsl_food_types"]]
  expect_equal(fsl$n[fsl$category == "cereals"], 4)
  expect_equal(fsl$n[fsl$category == "meat"], 0)
  expect_equal(fsl$value[fsl$category == "pulses"], 4 / 6 * 100)
  role <- res[["ki_role"]]
  expect_equal(role$n[role$category == "teacher"], 4)
})

test_that("QualDataAnalytics run_outputs creates tables and plots", {
  qa <- make_qa()
  suppressWarnings(suppressMessages(qa$run_analysis()))
  suppressWarnings(suppressMessages(qa$run_outputs()))
  expect_s3_class(qa$tables[["fsl_food_types"]], "flextable")
  expect_s3_class(qa$visualizations[["fsl_food_types"]], "ggplot")
})
