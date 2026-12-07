# Tests for the analysistools engine (analysistools_steps.md, Step 4).
#
# A small synthetic survey built in this file (4.1), the cases in section D
# of analysistools_integration_plan.md (4.2), and a guard test that fails if
# analysistools changes its argument or column names (4.3, F2).
#
# Where possible, results are compared with the survey package directly, so
# the tests check the numbers and not only the shape of the output.

skip_if_not_installed("analysistools")

# 4.1 Synthetic data ----------------------------------------------------------

# 120 households: 2 regions (also the strata), 12 clusters of 10, weights.
#   b01      0/1 with 2 NAs                       -> prop
#   x        numeric                              -> mean, median
#   rare01   a single 1                           -> rare proportion
#   cat1     a/b/c; "c" only in region g1         -> cat, option missing in g2
#   sm       select-multiple text + dummies sm.x, sm.y, sm.z ("z" only in g1)
#   num/den  ratio; 2 NA numerators; den = 0 in cluster 12 (dgrp "zero")
#   all_na   numeric, all NA
at_test_data <- function() {
  set.seed(20261207)
  n <- 120
  region <- rep(c("g1", "g2"), each = 60)
  df <- tibble::tibble(
    region  = region,
    cluster = ceiling(seq_len(n) / 10),
    w       = rep(c(1, 2, 1.5), length.out = n),
    sex     = rep(c("m", "f"), length.out = n),
    b01     = stats::rbinom(n, 1, 0.4),
    x       = round(stats::rnorm(n, 50, 10), 1),
    rare01  = 0,
    cat1    = ifelse(region == "g1",
                     sample(c("a", "b", "c"), n, replace = TRUE),
                     sample(c("a", "b"), n, replace = TRUE)),
    sm.x    = stats::rbinom(n, 1, 0.5),
    sm.y    = stats::rbinom(n, 1, 0.3),
    sm.z    = ifelse(region == "g1", stats::rbinom(n, 1, 0.2), 0),
    num     = stats::rpois(n, 1),
    den     = sample(1:6, n, replace = TRUE),
    all_na  = NA_real_
  )
  df$b01[c(5, 70)] <- NA
  df$rare01[3]     <- 1
  df$cat1[1]       <- "c"   # "c" surely present in g1
  df$sm.z[2]       <- 1     # "z" surely present in g1
  df$sm.x[df$sm.x + df$sm.y + df$sm.z == 0] <- 1   # everyone chose something
  df$sm <- at_test_sm_text(df)
  df$num[c(10, 80)] <- NA
  df$dgrp <- ifelse(df$cluster == 12, "zero", "ok")
  df$den[df$dgrp == "zero"] <- 0
  df$num[df$dgrp == "zero"] <- 0
  df
}

# Space-separated select-multiple text from the dummies
at_test_sm_text <- function(df) {
  opts <- c("x", "y", "z")
  apply(df[paste0("sm.", opts)], 1, function(r) paste(opts[r == 1], collapse = " "))
}

# Stratified, clustered, weighted design. lonely = TRUE puts cluster 12 in a
# stratum of its own (a stratum with a single PSU).
at_test_design <- function(df = at_test_data(), lonely = FALSE) {
  df$stratum <- df$region
  if (lonely) df$stratum[df$cluster == 12] <- "s3"
  srvyr::as_survey_design(df, ids = cluster, strata = stratum, weights = w)
}

# 4.2 Each calculation type ---------------------------------------------------

test_that("every calculation type returns phr's columns, overall", {
  d <- at_test_design()
  calls <- list(
    list(calculation = "prop",                var_name = "b01"),
    list(calculation = "mean",                var_name = "x"),
    list(calculation = "median",              var_name = "x"),
    list(calculation = "ratio",               var_name = "num", denom_var = "den"),
    list(calculation = "cat",                 var_name = "cat1"),
    list(calculation = "select_multiple_cat", var_name = "sm")
  )
  for (cl in calls) {
    out <- do.call(phr_at_calc, c(list(design = d), cl))
    expect_identical(names(out), .phr_at_result_cols, info = cl$calculation)
    expect_true(all(out$group_name == "Overall"), info = cl$calculation)
    expect_true(all(out$ci_method == "analysistools"), info = cl$calculation)
    expect_true(all(!is.na(out$point.estimate)), info = cl$calculation)
    expect_true(all(out$lower_ci <= out$point.estimate &
                      out$point.estimate <= out$upper_ci), info = cl$calculation)
  }
})

test_that("prop and mean match the survey package", {
  d <- at_test_design()

  prop <- phr_at_calc(d, "prop", "b01", multiplier = 100)
  ref  <- survey::svymean(~b01, d, na.rm = TRUE)
  expect_equal(prop$point.estimate, unname(stats::coef(ref)) * 100)

  mean_x <- phr_at_calc(d, "mean", "x")
  expect_equal(mean_x$point.estimate, unname(stats::coef(survey::svymean(~x, d))))
})

test_that("prop counts: n = number of 1s, denominator = respondents (D6)", {
  df  <- at_test_data()
  out <- phr_at_calc(at_test_design(df), "prop", "b01")
  expect_equal(out$n_unweighted, sum(df$b01 == 1, na.rm = TRUE))
  expect_equal(out$denom_unweighted, sum(!is.na(df$b01)))
  expect_true(out$n_eff <= out$denom_unweighted)
  expect_true(is.finite(out$deff))
})

test_that("median has a CI (D3)", {
  out <- phr_at_calc(at_test_design(), "median", "x")
  expect_false(is.na(out$lower_ci))
  expect_false(is.na(out$upper_ci))
})

test_that("cat and select-multiple give one named row per option (E3)", {
  d <- at_test_design()

  cat_out <- phr_at_calc(d, "cat", "cat1", indicator_name = "c1")
  expect_setequal(cat_out$option, c("a", "b", "c"))
  expect_setequal(cat_out$indicator_name, c("c1 - a", "c1 - b", "c1 - c"))
  expect_equal(sum(cat_out$point.estimate), 1)

  sm_out <- phr_at_calc(d, "select_multiple_cat", "sm")
  expect_setequal(sm_out$option, c("x", "y", "z"))
  ref <- survey::svymean(~sm.x, d)
  expect_equal(sm_out$point.estimate[sm_out$option == "x"], unname(stats::coef(ref)))
})

# 4.2 Grouping ----------------------------------------------------------------

test_that("one grouping variable matches survey::svyby", {
  d   <- at_test_design()
  out <- phr_at_calc(d, "prop", "b01", group_var = "region")
  ref <- survey::svyby(~b01, ~region, d, survey::svymean, na.rm = TRUE)

  expect_setequal(out$group_name, c("g1", "g2"))
  expect_equal(out$point.estimate[match(c("g1", "g2"), out$group_name)],
               unname(stats::coef(ref)[c("g1", "g2")]))
})

test_that("two grouping variables give one row per combination", {
  out <- phr_at_calc(at_test_design(), "mean", "x", group_var = c("region", "sex"))
  expect_setequal(out$group_name, c("g1 / m", "g1 / f", "g2 / m", "g2 / f"))
  expect_true(all(!is.na(out$point.estimate)))
})

# 4.2 Edge cases --------------------------------------------------------------

test_that("a rare proportion has its lower CI floored at 0 (D2)", {
  out <- phr_at_calc(at_test_design(), "prop", "rare01")
  expect_gt(out$point.estimate, 0)
  expect_equal(out$lower_ci, 0)
  expect_match(out$note, "rare proportion")
})

test_that("an option missing in one group is added at 0 (D7)", {
  df  <- at_test_data()
  out <- phr_at_calc(at_test_design(df), "cat", "cat1", group_var = "region")

  added <- out[out$group_name == "g2" & out$option == "c", ]
  expect_equal(nrow(added), 1)
  expect_equal(added$point.estimate, 0)
  expect_equal(added$n_unweighted, 0)
  expect_equal(added$denom_unweighted, sum(df$region == "g2"))
  expect_match(added$note, "no respondent chose this option")
  # every option in every group
  expect_equal(nrow(out), 2 * 3)
})

test_that("an all-NA variable gives an NA row with a note (D9)", {
  out <- phr_at_calc(at_test_design(), "mean", "all_na")
  expect_equal(nrow(out), 1)
  expect_true(is.na(out$point.estimate))
  expect_match(out$note, "no non-missing values")
})

test_that("a group where every denominator is 0 gives NA with a note (D5)", {
  out  <- phr_at_calc(at_test_design(), "ratio", "num", denom_var = "den", group_var = "dgrp")
  zero <- out[out$group_name == "zero", ]
  ok   <- out[out$group_name == "ok", ]
  expect_equal(nrow(zero), 1)
  expect_true(is.na(zero$point.estimate))
  expect_match(zero$note, "denominator above 0")
  expect_false(is.na(ok$point.estimate))
})

test_that("NA numerators: weighted ratio on complete rows, counts as sums (D4, D4b)", {
  df   <- at_test_data()
  d    <- at_test_design(df)
  out  <- phr_at_calc(d, "ratio", "num", denom_var = "den")
  used <- !is.na(df$num) & !is.na(df$den) & df$den != 0

  ref <- survey::svyratio(~num, ~den, subset(d, !is.na(num) & den != 0))
  expect_equal(out$point.estimate, unname(stats::coef(ref)))
  expect_equal(out$n_unweighted, sum(df$num[used]))
  expect_equal(out$denom_unweighted, sum(df$den[used]))
  expect_false(is.na(out$lower_ci))
  expect_identical(out$variable, "num/den")
})

test_that("a stratum with a single cluster is adjusted, and the option restored (C2)", {
  withr::local_options(survey.lonely.psu = "fail")
  d <- at_test_design(lonely = TRUE)
  expect_true(phr_at_has_lonely_psu(d))

  out <- phr_at_calc(d, "mean", "x")
  expect_false(is.na(out$point.estimate))
  expect_false(is.na(out$lower_ci))
  expect_match(out$note, "lonely PSU")
  expect_identical(getOption("survey.lonely.psu"), "fail")
})

test_that("an unknown calculation gives an NA row with a note", {
  out <- phr_at_calc(at_test_design(), "percentage", "b01")
  expect_true(is.na(out$point.estimate))
  expect_match(out$note, "unknown calculation type")
})

# 4.2 Runner: missing disaggregation column, engine record --------------------

test_that("the runner gives an NA row for a missing disaggregation column (B2)", {
  df <- at_test_data()
  da <- suppressWarnings(suppressMessages(
    DataAnalytics$new(data = df, dataset_name = "AT test")
  ))
  priv <- da$.__enclos_env__$private
  plan <- tibble::tibble(
    indicator_name = c("by_region", "by_missing"),
    calculation    = "prop",
    var_name       = "b01",
    denom_var      = NA_character_,
    disaggregation = c("region", "no_such_column"),
    multiplier     = 100,
    indicator_unit = "%"
  )

  expect_warning(
    res <- suppressMessages(
      priv$..phr_calc_survey_from_plan(at_test_design(df), plan, engine = "analysistools")
    ),
    "is not in the data"
  )

  expect_setequal(res$group_name[res$plan_row == 1], c("g1", "g2"))
  bad <- res[res$plan_row == 2, ]
  expect_equal(nrow(bad), 1)
  expect_true(is.na(bad$group_name))
  expect_true(is.na(bad$point.estimate))
  expect_match(bad$note, "no_such_column")

  # 3.4 and 3.5: analysistools names and the engine column
  expect_true(all(res$calculation == "prop_select_one"))
  expect_true(all(res$dap_calculation == "prop"))
  expect_true(all(res$engine == "analysistools"))
})

# 4.3 Guard test: analysistools' interface (F2) -------------------------------

test_that("analysistools still has the arguments phr passes", {
  common <- c("design", "group_var", "level")
  args_of <- function(f) names(formals(getExportedValue("analysistools", f)))

  expect_true(all(c(common, "analysis_var") %in% args_of("create_analysis_mean")))
  expect_true(all(c(common, "analysis_var") %in% args_of("create_analysis_median")))
  expect_true(all(c(common, "analysis_var") %in% args_of("create_analysis_prop_select_one")))
  expect_true(all(c(common, "analysis_var", "sm_separator") %in%
                    args_of("create_analysis_prop_select_multiple")))
  expect_true(all(c(common, "analysis_var_numerator", "analysis_var_denominator",
                    "numerator_NA_to_0", "filter_denominator_0") %in%
                    args_of("create_analysis_ratio")))
})

test_that("analysistools still returns the columns and formats phr reads", {
  at_out <- phr_at_call(at_test_design(), "mean", "x", group_var = c("region", "sex"))
  expect_true(at_out$ok)

  res <- at_out$results
  expect_true(all(c("stat", "stat_low", "stat_upp", "n", "n_total", "n_w", "n_w_total",
                    "group_var", "group_var_value", "analysis_var_value",
                    "analysis_key") %in% names(res)))
  # separators in .phr_at_formats
  expect_true(all(grepl(.phr_at_formats$key_sep, res$analysis_key, fixed = TRUE)))
  expect_true(all(grepl(.phr_at_formats$pair_sep, res$group_var_value, fixed = TRUE)))
})
