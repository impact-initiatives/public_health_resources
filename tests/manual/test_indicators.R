# test_indicators.R - run a small custom DAP (one indicator per calculation
# type) on the DRC household data, cross-check it with analysistools on the
# SAME survey design, and export the results to Excel.
# Run from the project root, line by line.
# Step 1 of analysistools_steps.md (baseline checks 1.1 - 1.6).

pkgload::load_all()

# 1. Load the DRC household data --------------------------------------------
hh_df <- readxl::read_xlsx("REACH_DRC2603_Dataset_MSNA_2026.xlsx", sheet = "hh clean data") |>
  dplyr::mutate(
    today = phrutils::phr_convert_date(today),
    start = phrutils::phr_convert_datetime(start),
    end   = phrutils::phr_convert_datetime(end)
  )

# 0/1 version of resp_gender for "prop" (only created if not already in the data)
# Check the labels first: table(hh_df$resp_gender, useNA = "ifany")
if (!"resp_gender_01" %in% names(hh_df)) {
  hh_df$resp_gender_01 <- dplyr::case_when(
    hh_df$resp_gender == "female" ~ 1,
    hh_df$resp_gender == "male"   ~ 0,
    TRUE                          ~ NA_real_
  )
}
table(hh_df$resp_gender, hh_df$resp_gender_01, useNA = "ifany")   # check the recode

# 2. Find columns to use (look at the output, then fill the DAP below) -------
num_cols    <- names(hh_df)[sapply(hh_df, is.numeric)]
binary_cols <- names(hh_df)[sapply(hh_df, function(x) is.numeric(x) && all(x %in% c(0, 1, NA)))]
cat_cols    <- names(hh_df)[sapply(hh_df, function(x) is.character(x) && dplyr::n_distinct(x) <= 15)]
multi_cols  <- names(hh_df)[paste0(names(hh_df), "/") %in%                      # select_multiple parents:
                 sub("/.*", "/", grep("/", names(hh_df), value = TRUE))]       # "q" has "q/option" dummies
head(num_cols, 40); head(binary_cols, 40); head(cat_cols, 40); head(multi_cols, 40)

# 3. The DAP: one row per indicator -----------------------------------------
# Replace each var_name with a real column from the lists above.
#   prop                -> 0/1 column            (binary_cols)
#   mean / median       -> numeric column        (num_cols)
#   ratio               -> numerator / denominator, both numeric
#   cat                 -> select_one column     (cat_cols)
#   select_multiple_cat -> space-separated select_multiple column (multi_cols)
# disaggregation: NA = overall only, or a column name (e.g. admin1) to split by.
dap <- tibble::tribble(
  ~indicator_name,        ~calculation,          ~var_name,           ~denom_var, ~disaggregation, ~multiplier, ~indicator_unit,
  "prop_resp_gender_01_xcheck_phr",      "prop",                "resp_gender_01", NA,       NA,              100,         "%",
  "mean_resp_age_xcheck_phr",         "mean",                "resp_age",           NA,         NA,              1,           "age",
  "median_hh_size_xcheck_phr",       "median",              "hh_size",           NA,         NA,              1,           "people",
  "ratio_xcheck_phr",        "ratio",               "num_children",     "hh_size",  NA,              1,           "",
  "cat_wash_drinking_water_source_xcheck_phr",          "cat",                 "wash_drinking_water_source", NA,         NA,              100,         "%",
  "select_mult_prot_needs_1_services_xcheck_phr",  "select_multiple_cat", "prot_needs_1_services", NA,         NA,              100,         "%",
  "prop_resp_gender_01_xcheck_phr",                "prop",                "resp_gender_01", NA,       "admin1_enq",              100,         "%",
  "mean_resp_age_xcheck_phr",                      "mean",                "resp_age",           NA,         "admin1_enq",              1,           "age",
  "median_hh_size_xcheck_phr",                     "median",              "hh_size",           NA,         "admin1_enq",              1,           "people",
  "ratio_xcheck_phr",                              "ratio",               "num_children",     "hh_size",  "admin1_enq",              1,           "",
  "cat_wash_drinking_water_source_xcheck_phr",     "cat",                 "wash_drinking_water_source", NA,         "admin1_enq",              100,         "%",
  "select_mult_prot_needs_1_services_xcheck_phr",  "select_multiple_cat", "prot_needs_1_services", NA,         "admin1_enq",              100,         "%"
)

# Stop here if a variable is not in the data
needed  <- na.omit(c(dap$var_name, dap$denom_var, dap$disaggregation))
missing <- setdiff(needed, names(hh_df))
if (length(missing)) stop("Not in the data: ", paste(missing, collapse = ", "))

# 4. Run it through the package --------------------------------------------
household <- HouseholdData$new(data = hh_df, dataset_name = "DRC Household", uuid = "uuid")
household$standardize()

# standardize() can rename columns: check the DAP still matches
setdiff(needed, names(household$get_data("standardized")))   # should be character(0)

# Survey weights: map the "weights" column to the weight role
# (must be done before generate_data_analytics(), which builds the design)
household$set(field = "..variable_map", role = "weight", value = "weights")
household$get("..variable_map")$weight                        # should print "weights"
summary(household$get_data("standardized")$weights)           # must be numeric, no NAs

an <-household$generate_data_analytics(stage = "standardized", type = "general",
                                        analysis_config = dap)
an$get("..data_analysis_plan")$get("..log_df")    # should be exactly your DAP rows
an$get("..survey_design")                         # should show ids, strata and weights
an$run_analysis()

res <- an$get("..analysis_results")
res$survey_design   # weighted (uses cluster / stratum / weight from the variable map)
res$base            # unweighted

# 5. Cross-check with analysistools -----------------------------------------
# Install once: remotes::install_github("impact-initiatives/analysistools")

# 5.1 Same design for both tools (Step 1.1) ----------------------------------
# analysistools gets phr's own design object, so both tools use exactly the
# same clusters, strata and weights.
design_at <- an$get("..survey_design")
design_at                                   # check ids / strata / weights
dv <- design_at$variables                   # the data inside the design (standardized)

# analysistools stops on a stratum with only one PSU. phr sets this option
# itself when it finds one; set it explicitly so both tools behave the same.
getOption("survey.lonely.psu")              # value left by phr (NULL = survey default)
options(survey.lonely.psu = "adjust")

# Small helper: read a column as numbers (dummies may be stored as text)
as_num <- function(x) suppressWarnings(as.numeric(as.character(x)))

# 5.2 Select-multiple check (Step 1.5) --------------------------------------
sm_var  <- "prot_needs_1_services"
sm_cols <- function(df) {
  names(df)[startsWith(names(df), paste0(sm_var, "/")) |
              startsWith(names(df), paste0(sm_var, "."))]
}
raw_sm_cols <- sm_cols(hh_df)
std_sm_cols <- sm_cols(dv)
raw_sm_cols                                 # dummies in the raw data
std_sm_cols                                 # dummies in the standardized data (inside the design)
setdiff(std_sm_cols, raw_sm_cols)           # dummies added by phr's standardize()

sm_text   <- as.character(dv[[sm_var]])
no_answer <- is.na(sm_text) | trimws(sm_text) == ""
sum(!no_answer)                             # households with an answer
sum(no_answer)                              # households without an answer
sm_tokens <- strsplit(ifelse(no_answer, "", trimws(sm_text)), "\\s+")

sm_check <- tibble::tibble(
  column    = std_sm_cols,
  separator = ifelse(startsWith(std_sm_cols, paste0(sm_var, "/")), "/", "."),
  option    = sub(paste0("^", sm_var, "[./]"), "", std_sm_cols),
  in_raw    = std_sm_cols %in% raw_sm_cols
)
sm_check$no_answer_NA <- vapply(sm_check$column, function(cl) sum(is.na(as_num(dv[[cl]])[no_answer])), numeric(1))
sm_check$no_answer_0  <- vapply(sm_check$column, function(cl) sum(as_num(dv[[cl]])[no_answer] %in% 0), numeric(1))
sm_check$no_answer_1  <- vapply(sm_check$column, function(cl) sum(as_num(dv[[cl]])[no_answer] %in% 1), numeric(1))
# rows WITH an answer where the dummy and the text column disagree (B3b preview)
sm_check$text_vs_dummy_disagree <- vapply(seq_len(nrow(sm_check)), function(i) {
  in_text  <- vapply(sm_tokens, function(t) sm_check$option[i] %in% t, logical(1))
  in_dummy <- as_num(dv[[sm_check$column[i]]]) %in% 1
  sum(!no_answer & in_text != in_dummy)
}, numeric(1))
sm_check
# Read it like this:
#   separator / in_raw -> which dummy set(s) exist (B3c, B3d)
#   no_answer_NA vs no_answer_0 -> are non-respondents NA or 0 (B3a)
#   text_vs_dummy_disagree -> should be 0

# Separator for analysistools: "." = phr's dummies, "/" = Kobo export.
# Set it from the sm_check output above.
sm_sep <- "."

# 5.3 Run analysistools on the same indicators (Step 1.2) --------------------
# LOA = list of analysis, same indicators as the DAP above.
# phr calculation      -> analysistools analysis_type
#   prop (0/1 column)  -> mean   (mean of 0/1 = proportion; analysistools gives 0-1, phr gives x100)
#   cat                -> prop_select_one
#   mean / median      -> mean / median
#   ratio              -> ratio (numerator / denominator columns)
#   select_multiple_cat-> prop_select_multiple (uses the dummy columns)
loa_overall <- tibble::tribble(
  ~analysis_type,         ~analysis_var,                ~analysis_var_numerator, ~analysis_var_denominator,
  "mean",                 "resp_gender_01",             NA,                      NA,
  "mean",                 "resp_age",                   NA,                      NA,
  "median",               "hh_size",                    NA,                      NA,
  "ratio",                NA,                           "num_children",          "hh_size",
  "prop_select_one",      "wash_drinking_water_source", NA,                      NA,
  "prop_select_multiple", "prot_needs_1_services",      NA,                      NA
) |>
  dplyr::mutate(group_var = NA_character_, level = 0.95,
                numerator_NA_to_0 = FALSE,     # D4: a missing numerator is missing data, not 0
                filter_denominator_0 = TRUE)

loa <- dplyr::bind_rows(
  loa_overall,                                          # overall
  dplyr::mutate(loa_overall, group_var = "admin1_enq")  # by admin1_enq
)

at <- analysistools::create_analysis(design = design_at, loa = loa, sm_separator = sm_sep)
at_res <- at$results_table
head(at_res)

# Select-multiple, overall: n_total should equal sum(!no_answer) above if
# analysistools leaves non-respondents out of the denominator (B3a).
at_res |>
  dplyr::filter(analysis_type == "prop_select_multiple", is.na(group_var)) |>
  dplyr::select(analysis_var_value, stat, n, n_total)
sum(!no_answer)

# 5.4 B4 check: 0/1 variable as mean vs prop_select_one (Step 1.3) ----------
# Expected: the same stat / stat_low / stat_upp for the mean row and the
# prop_select_one row with analysis_var_value "1". n differs on purpose:
# mean n = respondents, prop_select_one n = count of 1s (n_total = respondents).
b4 <- list()
for (g in c(NA_character_, "admin1_enq")) {     # NA = overall (analysistools needs NA, not NULL)
  b4_mean <- analysistools::create_analysis_mean(design_at, group_var = g, analysis_var = "resp_gender_01")
  b4_mean$check <- "mean"
  b4_mean$analysis_var_value <- as.character(b4_mean$analysis_var_value)
  b4_sel <- tryCatch(
    analysistools::create_analysis_prop_select_one(design_at, group_var = g, analysis_var = "resp_gender_01"),
    error = function(e) { message("prop_select_one failed: ", conditionMessage(e)); NULL }
  )
  if (!is.null(b4_sel)) {
    b4_sel$check <- "prop_select_one"
    # on a numeric 0/1 column the option comes back as a number, not text
    b4_sel$analysis_var_value <- as.character(b4_sel$analysis_var_value)
  }
  b4[[length(b4) + 1]] <- dplyr::bind_rows(b4_mean, b4_sel)
}
b4_check <- dplyr::bind_rows(b4) |>
  dplyr::select(check, group_var_value, analysis_var_value, stat, stat_low, stat_upp, n, n_total) |>
  dplyr::arrange(group_var_value, check)
print(b4_check, n = Inf)

# 5.5 Ratio diagnosis (Step 1.4) --------------------------------------------
# Why is phr's ratio CI NA? If phr's estimate equals phr_meanbased_fallback,
# phr used its unweighted mean-based fallback (no CI).
num_v <- as_num(dv$num_children)
den_v <- as_num(dv$hh_size)
ratio_check <- tibble::tibble(
  rows                   = nrow(dv),
  num_children_NA        = sum(is.na(num_v)),
  hh_size_NA             = sum(is.na(den_v)),
  hh_size_0              = sum(den_v %in% 0),
  complete_rows          = sum(!is.na(num_v) & !is.na(den_v)),
  phr_meanbased_fallback = mean(num_v, na.rm = TRUE) / mean(den_v, na.rm = TRUE)
)
ratio_check
res$survey_design |>
  dplyr::filter(calculation == "ratio") |>
  dplyr::select(disaggregation_value, point.estimate, lower_ci, upper_ci,
                ci_method, n_unweighted, denom_unweighted, note)

# 5.6 Comparison sheet (Step 1.6) -------------------------------------------
# One row per indicator / option / group, phr next to analysistools.
# phr values are divided by the multiplier so both are on the same scale.
# tol = phr rounding (2 decimals after the multiplier).
calc_to_at <- c(prop = "mean", mean = "mean", median = "median", ratio = "ratio",
                cat = "prop_select_one", select_multiple_cat = "prop_select_multiple")

phr_long <- res$survey_design |>
  dplyr::mutate(
    multiplier    = dap$multiplier[plan_row],
    analysis_type = unname(calc_to_at[calculation]),
    var           = variable,
    option        = ifelse(calculation %in% c("cat", "select_multiple_cat"),
                           sub("^.* - ", "", indicator_name), NA_character_),
    group         = as.character(disaggregation_value),
    phr_est       = point.estimate / multiplier,
    phr_low       = lower_ci / multiplier,
    phr_upp       = upper_ci / multiplier,
    phr_n         = n_unweighted,
    phr_denom     = denom_unweighted,
    phr_ci_method = ci_method,
    tol           = 0.005 / multiplier + 1e-9
  ) |>
  dplyr::select(plan_row, indicator_name, analysis_type, var, option, group,
                phr_est, phr_low, phr_upp, phr_n, phr_denom, phr_ci_method, tol)

at_long <- at_res |>
  dplyr::mutate(
    var      = ifelse(analysis_type == "ratio", gsub(" %/% ", "/", analysis_var), analysis_var),
    option   = ifelse(analysis_type %in% c("prop_select_one", "prop_select_multiple"),
                      as.character(analysis_var_value), NA_character_),
    group    = ifelse(is.na(group_var), "Overall", as.character(group_var_value)),
    at_est   = stat,
    at_low   = stat_low,
    at_upp   = stat_upp,
    at_n     = n,
    at_denom = n_total
  ) |>
  # analysistools adds a row for the NA answer: leave it out
  dplyr::filter(!(analysis_type %in% c("prop_select_one", "prop_select_multiple") & is.na(option))) |>
  dplyr::select(analysis_type, var, option, group, at_est, at_low, at_upp, at_n, at_denom, analysis_key)

comparison <- dplyr::full_join(phr_long, at_long, by = c("analysis_type", "var", "option", "group")) |>
  dplyr::mutate(
    only_in        = dplyr::case_when(is.na(plan_row)     ~ "analysistools",
                                      is.na(analysis_key) ~ "phr",
                                      TRUE                ~ ""),
    est_diff       = phr_est - at_est,
    est_match      = abs(est_diff) <= tol,
    low_diff       = phr_low - at_low,
    upp_diff       = phr_upp - at_upp,
    ci_width_ratio = (phr_upp - phr_low) / (at_upp - at_low)   # 1 = same width
  ) |>
  dplyr::arrange(analysis_type, var, group, option)

# Summaries to send back
comparison |> dplyr::count(analysis_type, est_match)            # est_match should be TRUE
comparison |> dplyr::filter(only_in != "") |>                   # rows found by one tool only
  dplyr::select(only_in, analysis_type, var, option, group, phr_est, at_est)
comparison |>                                                   # CI width phr / analysistools
  dplyr::group_by(analysis_type) |>
  dplyr::summarise(median_ci_width_ratio = stats::median(ci_width_ratio, na.rm = TRUE),
                   n_phr_ci_NA = sum(is.na(phr_low)),
                   n_at_ci_NA  = sum(is.na(at_low)))

# 5.7 Step 2 check: phr_at_calc(), the new entry point ----------------------
# One call per indicator, results in phr's columns.
# Look for:
#   - no option rows for the NA answer;
#   - every cat / select-multiple option once per province + Overall
#     (step2_option_count: the same n for every option of an indicator);
#   - pnta in ituri at 0 with its denominator;
#   - no negative lower_ci for proportions;
#   - all_na: NA estimate with note "no non-missing values in this group";
#   - added options (n_unweighted 0): a sensible analysis_key.
pct <- 100
d_na <- srvyr::mutate(design_at, all_na = NA_real_)   # all-NA variable (D9)

step2 <- dplyr::bind_rows(
  phr_at_calc(design_at, "prop",   "resp_gender_01", multiplier = pct),
  phr_at_calc(design_at, "prop",   "resp_gender_01", group_var = "admin1_enq", multiplier = pct),
  phr_at_calc(design_at, "mean",   "resp_age",       group_var = "admin1_enq"),
  phr_at_calc(design_at, "median", "hh_size"),
  phr_at_calc(design_at, "ratio",  "num_children", denom_var = "hh_size", group_var = "admin1_enq"),
  phr_at_calc(design_at, "cat",    "wash_drinking_water_source", group_var = "admin1_enq", multiplier = pct),
  phr_at_calc(design_at, "select_multiple_cat", "prot_needs_1_services",
              group_var = "admin1_enq", multiplier = pct, sm_separator = sm_sep),
  phr_at_calc(d_na,      "mean",   "all_na")
)

print(step2[, c("indicator_name", "group_name", "point.estimate", "lower_ci", "upper_ci",
                "n_unweighted", "denom_unweighted", "note")], n = Inf, width = Inf)

step2_option_count <- dplyr::count(step2, variable, indicator_name)
print(step2_option_count, n = Inf)

step2_added <- subset(step2, n_unweighted == 0)[, c("indicator_name", "group_name",
                                                    "denom_unweighted", "analysis_key", "note")]
print(step2_added, n = Inf, width = Inf)

# 6. Export to Excel ---------------------------------------------------------
dir.create("outputs", showWarnings = FALSE)
openxlsx::write.xlsx(
  list(
    dap                 = dap,
    phr_weighted        = res$survey_design,
    phr_unweighted      = res$base,
    loa                 = loa,
    analysistools       = at_res,
    comparison          = comparison,
    b4_check            = b4_check,
    ratio_check         = ratio_check,
    sm_check            = sm_check,
    step2_phr_at_calc   = step2
  ),
  file = "outputs/test_indicators_results.xlsx",
  overwrite = TRUE
)

# --- Alternative: call one function directly (no classes) ------------------
# design <- srvyr::as_survey_design(hh_df, ids = 1, weights = weights)
# phr_calc_survey_mean_single(design, var_name = "hh_size", indicator_name = "mean_hh_size")
# phr_calc_survey_from_plan(design, analysis_plan = dap)   # whole DAP in one go
