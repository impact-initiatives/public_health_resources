make_validate_tool <- function(survey) {
  suppressMessages(Tool$new(survey = survey))
}

base_survey <- function() {
  data.frame(
    type = c("integer", "text", "calculate"),
    name = c("age", "name", "calc"),
    label = c("Age", "Name", "Calc"),
    stringsAsFactors = FALSE
  )
}

validation_issues <- function(tool) {
  tool$.__enclos_env__$private$..issues
}

test_that("validate passes when all ${} references exist", {
  sv <- base_survey()
  sv$relevant <- c(NA, "${age} > 5", NA)
  sv$calculation <- c(NA, NA, "${age} + 1")
  sv$hint <- c(NA, "Age is ${age}", NA)
  t <- make_validate_tool(sv)
  expect_true(suppressMessages(t$validate()))
})

test_that("validate flags undefined references in each expression column", {
  for (col in c("relevant", "constraint", "calculation", "repeat_count", "label", "hint", "label::Arabic")) {
    sv <- base_survey()
    sv[[col]] <- c(NA, NA, "${missing_var}")
    if (col == "label") sv$label[3] <- "Value ${missing_var}"
    t <- make_validate_tool(sv)
    expect_false(suppressMessages(t$validate()), info = col)
    iss <- validation_issues(t)
    expect_true(
      any(iss$check == "variable_references" & iss$column == col),
      info = col
    )
  }
})

test_that("validate flags forward references", {
  sv <- base_survey()
  sv$relevant <- c("${name} == 'a'", NA, NA)
  t <- make_validate_tool(sv)
  expect_false(suppressMessages(t$validate()))
})

test_that("validate checks the revised survey, not the master survey", {
  sv <- base_survey()
  sv$relevant <- c(NA, "${age} > 5", NA)
  t <- make_validate_tool(sv)
  priv <- t$.__enclos_env__$private
  bad <- priv$..revised_survey
  bad$relevant[2] <- "${ghost} > 5"
  priv$..revised_survey <- bad
  expect_false(suppressMessages(t$validate()))
})
