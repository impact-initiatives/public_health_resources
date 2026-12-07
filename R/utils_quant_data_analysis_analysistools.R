# analysistools engine for phr's quantitative analysis.
#
# Every call to analysistools goes through this file. See
# analysistools_steps.md (Step 2).
#
# How it fits together:
#
#   phr_at_calc()            <- the one entry point: everything else calls this
#     phr_at_call()          <- runs analysistools (the only place that does)
#     phr_at_to_phr()        <- converts its results to phr's columns
#     phr_at_add_counts()    <- ratio counts as sums, n_eff, deff
#
# Callers: the analysis plan runner (Step 3), table_frequency (Step 7.2) and
# the old phr_calc_*_single functions, which become thin wrappers (Step 7.1).

# Settings and analysistools formats ------------------------------------------

# Thresholds for the diagnostic notes (D12). Same values as phr_pick_ci_method.
.phr_at_thresholds <- list(
  small_n     = 30,     # denominator below this -> "small sample"
  rare_p_low  = 0.05,   # proportion below this  -> "rare proportion"
  rare_p_high = 0.95    # proportion above this  -> "rare proportion"
)

# Separators analysistools uses in group_var, group_var_value and
# analysis_key. If analysistools changes them, only this list needs updating
# (the guard test in Step 4.3 checks them, F2).
.phr_at_formats <- list(
  key_sep  = " @/@ ",   # between the parts of analysis_key
  pair_sep = " %/% ",   # between a name and its value, and between several group values
  group_display_sep = " / "   # phr's display of several group values: "a / b"
)

# Result columns returned by the analysistools engine, in this order. The
# runner adds plan_row and calculation, as it does for the phr engine.
# "option" and "analysis_key" are extra columns the phr engine doesn't have.
.phr_at_result_cols <- c(
  "variable", "indicator_name", "indicator_unit",
  "group_name", "disaggregation_value",
  "point.estimate", "lower_ci", "upper_ci", "ci_method",
  "n_unweighted", "n_weighted", "denom_unweighted", "denom_weighted",
  "n_eff", "deff", "note", "option", "analysis_key"
)

# 2.1 Calculation names -------------------------------------------------------

# Accepted spellings for each calculation in a DAP or analysis schema.
# The name of each element is the canonical phr calculation name.
.phr_at_calc_aliases <- list(
  prop                = c("prop", "proportion"),
  mean                = c("mean", "average"),
  median              = c("median"),
  ratio               = c("ratio", "rate"),
  cat                 = c("cat", "categorical", "category"),
  select_multiple_cat = c("select_multiple_cat")
)

# analysistools analysis type used for each canonical phr calculation.
# prop uses prop_select_one on the 0/1 variable (row "1"), decision B4.
.phr_at_analysis_types <- c(
  prop                = "prop_select_one",
  mean                = "mean",
  median              = "median",
  ratio               = "ratio",
  cat                 = "prop_select_one",
  select_multiple_cat = "prop_select_multiple"
)

# Calculations whose results are proportions, one row per option
.phr_at_prop_calcs <- c("prop", "cat", "select_multiple_cat")
# Of those, the ones whose options are shown in the indicator name (E3)
.phr_at_named_option_calcs <- c("cat", "select_multiple_cat")

#' Normalise calculation names
#'
#' Converts the calculation names used in a DAP or analysis schema to phr's
#' canonical names (e.g. \code{"Proportion "} becomes \code{"prop"},
#' \code{"rate"} becomes \code{"ratio"}). Case and surrounding spaces are
#' ignored.
#'
#' @param calculation Character vector of calculation names.
#' @return Character vector of the same length with canonical names, or
#'   \code{NA} for names that are not recognised.
#' @noRd
phr_at_normalise_calc <- function(calculation) {
  lookup <- stats::setNames(
    rep(names(.phr_at_calc_aliases), lengths(.phr_at_calc_aliases)),
    unlist(.phr_at_calc_aliases, use.names = FALSE)
  )
  unname(lookup[tolower(trimws(as.character(calculation)))])
}

#' Every accepted calculation name
#'
#' All spellings in \code{.phr_at_calc_aliases}, so the analysis plan
#' validator accepts exactly what the runner accepts (B5).
#'
#' @return Character vector of calculation names (lower case).
#' @noRd
phr_at_calc_names <- function() {
  unlist(.phr_at_calc_aliases, use.names = FALSE)
}

#' analysistools analysis type for a calculation
#'
#' @param calculation Character vector of calculation names (any accepted
#'   spelling, see \code{phr_at_normalise_calc()}).
#' @return Character vector of analysistools analysis types
#'   (\code{"mean"}, \code{"median"}, \code{"ratio"}, \code{"prop_select_one"},
#'   \code{"prop_select_multiple"}), or \code{NA} when not recognised.
#' @noRd
phr_at_analysis_type <- function(calculation) {
  unname(.phr_at_analysis_types[phr_at_normalise_calc(calculation)])
}

# 2.5 Entry point -------------------------------------------------------------

#' Calculate one indicator with analysistools, in phr's result format
#'
#' The one function the rest of phr calls. Runs analysistools
#' (\code{phr_at_call()}), converts its results to phr's columns
#' (\code{phr_at_to_phr()}) and adds the counts, \code{n_eff} and
#' \code{deff} (\code{phr_at_add_counts()}). Never stops: if the conversion
#' fails, it returns one row with \code{NA} estimates and the reason in
#' \code{note}; if only the counts fail, the estimates are kept and the
#' reason is added to \code{note}.
#'
#' @param design A \code{srvyr} survey design (weighted or unweighted).
#' @param calculation Calculation name, any accepted spelling: prop, mean,
#'   median, ratio, cat, select_multiple_cat (see
#'   \code{phr_at_normalise_calc()}).
#' @param var_name Column analysed; the numerator for a ratio; the parent
#'   column (without option suffix) for select-multiple.
#' @param denom_var Denominator column for a ratio; ignored otherwise.
#' @param group_var Grouping column(s): \code{NA}/\code{NULL}/\code{""} for
#'   none (\code{"Overall"}), one name, or several names.
#' @param indicator_name,indicator_unit Indicator label and unit from the DAP.
#' @param multiplier Multiplier from the DAP, e.g. 100 for percentages
#'   (\code{NA} is treated as 1). Results are not rounded (D13).
#' @param sm_separator Separator between the select-multiple parent name and
#'   the option in the dummy column names (e.g. \code{"."}).
#' @param level Confidence level.
#'
#' @return A tibble with the columns in \code{.phr_at_result_cols}: one row
#'   per group (and per option for cat and select-multiple).
#' @noRd
phr_at_calc <- function(design,
                        calculation,
                        var_name,
                        denom_var = NA_character_,
                        group_var = NA_character_,
                        indicator_name = var_name,
                        indicator_unit = "",
                        multiplier = 1,
                        sm_separator = ".",
                        level = 0.95) {
  at_out <- phr_at_call(
    design = design, calculation = calculation, var_name = var_name,
    denom_var = denom_var, group_var = group_var,
    sm_separator = sm_separator, level = level
  )

  out <- tryCatch(
    phr_at_to_phr(at_out, indicator_name = indicator_name,
                  indicator_unit = indicator_unit, multiplier = multiplier),
    error = function(e) {
      phr_at_na_row(
        phr_at_variable_label(at_out$inputs), indicator_name, indicator_unit,
        note = paste0("could not convert analysistools results: ",
                      phr_at_plain_text(conditionMessage(e)))
      )
    }
  )

  tryCatch(
    phr_at_add_counts(out, at_out),
    error = function(e) {
      msg <- paste0("counts / n_eff / deff could not be computed: ",
                    phr_at_plain_text(conditionMessage(e)))
      out$note <- ifelse(is.na(out$note), msg, paste(out$note, msg, sep = "; "))
      out
    }
  )
}

# 2.2 Calling analysistools ---------------------------------------------------

#' Run one analysistools calculation
#'
#' The only place in phr that calls analysistools. It picks the
#' \code{create_analysis_*} function for the calculation, and:
#' \itemize{
#'   \item passes \code{group_var = NA} when there is no grouping
#'     (analysistools fails on \code{NULL});
#'   \item sets \code{survey.lonely.psu = "adjust"} for this call only, and
#'     restores the previous value afterwards (C2);
#'   \item uses \code{numerator_NA_to_0 = FALSE} and
#'     \code{filter_denominator_0 = TRUE} for ratios (D4);
#'   \item hides analysistools' console messages ("Joining with ...") and
#'     collects its warnings instead of printing them (F3);
#'   \item never stops: an error is returned in \code{note} with
#'     \code{ok = FALSE}, so one bad indicator does not stop a whole plan (A3).
#' }
#'
#' Arguments as in \code{phr_at_calc()}.
#'
#' @return A list with:
#'   \describe{
#'     \item{\code{results}}{analysistools results tibble, or \code{NULL} on error.}
#'     \item{\code{analysis_type}}{analysistools analysis type used (or \code{NA}).}
#'     \item{\code{ok}}{\code{TRUE} if analysistools returned results.}
#'     \item{\code{note}}{Character vector of warnings and/or the error message
#'       (empty when there were none).}
#'     \item{\code{inputs}}{What was asked: \code{calculation} (canonical
#'       name), \code{var_name}, \code{denom_var}, \code{group_var} (as
#'       passed to analysistools), \code{sm_separator} and \code{design}.
#'       \code{phr_at_to_phr()} and \code{phr_at_add_counts()} read them
#'       from here, so they are given only once.}
#'   }
#' @noRd
phr_at_call <- function(design,
                        calculation,
                        var_name,
                        denom_var = NA_character_,
                        group_var = NA_character_,
                        sm_separator = ".",
                        level = 0.95) {
  # No grouping -> NA (analysistools fails on NULL). Several -> "a,b".
  group_var <- group_var[!is.na(group_var) & nzchar(trimws(group_var))]
  group_var <- if (length(group_var) == 0) NA_character_ else paste(trimws(group_var), collapse = ",")

  out <- list(
    results       = NULL,
    analysis_type = phr_at_analysis_type(calculation),
    ok            = FALSE,
    note          = character(0),
    inputs        = list(
      calculation = phr_at_normalise_calc(calculation),
      var_name    = var_name,
      denom_var   = denom_var,
      group_var   = group_var,
      sm_separator = sm_separator,
      design      = design
    )
  )

  if (!requireNamespace("analysistools", quietly = TRUE)) {
    out$note <- "package 'analysistools' is not installed"
    return(out)
  }
  if (is.na(out$analysis_type)) {
    out$note <- paste0("unknown calculation type: '", calculation, "'")
    return(out)
  }

  # Lonely PSU: "adjust" during this call only (C2)
  old_opt <- options(survey.lonely.psu = "adjust")
  on.exit(options(old_opt), add = TRUE)

  warnings_seen <- character(0)

  res <- withCallingHandlers(
    tryCatch(
      suppressMessages(
        switch(
          out$analysis_type,
          mean = analysistools::create_analysis_mean(
            design = design, group_var = group_var,
            analysis_var = var_name, level = level
          ),
          median = analysistools::create_analysis_median(
            design = design, group_var = group_var,
            analysis_var = var_name, level = level
          ),
          prop_select_one = analysistools::create_analysis_prop_select_one(
            design = design, group_var = group_var,
            analysis_var = var_name, level = level
          ),
          prop_select_multiple = analysistools::create_analysis_prop_select_multiple(
            design = design, group_var = group_var,
            analysis_var = var_name, level = level,
            sm_separator = sm_separator
          ),
          ratio = analysistools::create_analysis_ratio(
            design = design, group_var = group_var,
            analysis_var_numerator = var_name,
            analysis_var_denominator = denom_var,
            numerator_NA_to_0 = FALSE,     # D4: missing numerator = missing data
            filter_denominator_0 = TRUE,
            level = level
          )
        )
      ),
      error = function(e) e
    ),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  if (inherits(res, "error")) {
    out$note <- c(phr_at_plain_text(unique(warnings_seen)),
                  paste0("analysistools error: ", phr_at_plain_text(conditionMessage(res))))
    return(out)
  }

  out$results <- res
  out$ok      <- TRUE
  out$note    <- phr_at_plain_text(unique(warnings_seen))
  out
}

# 2.3 Converting results to phr's columns ------------------------------------

#' Convert analysistools results to phr's result columns
#'
#' Called by \code{phr_at_calc()}. The calculation, variables and design are
#' read from \code{at_out$inputs}.
#'
#' Mapping and naming (2.3a):
#' \itemize{
#'   \item \code{stat}, \code{stat_low}, \code{stat_upp} become
#'     \code{point.estimate}, \code{lower_ci}, \code{upper_ci}, multiplied by
#'     \code{multiplier} and not rounded (D11, D13).
#'   \item \code{n}, \code{n_total}, \code{n_w}, \code{n_w_total} become
#'     \code{n_unweighted}, \code{denom_unweighted}, \code{n_weighted},
#'     \code{denom_weighted}.
#'   \item \code{group_name} and \code{disaggregation_value} are
#'     \code{"Overall"} when there is no grouping, otherwise the group value
#'     (several grouping variables are shown as \code{"a / b"}) (E1).
#'   \item \code{prop}: only the row for value \code{1} is kept (B4).
#'   \item \code{cat} and \code{select_multiple_cat}: one row per option,
#'     named \code{"<indicator_name> - <option>"} (E3).
#'   \item \code{ratio}: \code{variable} is \code{"numerator/denominator"}.
#'   \item \code{analysis_key} is kept (E2) and \code{ci_method} is
#'     \code{"analysistools"} (D12).
#' }
#' Cleaning (2.3b):
#' \itemize{
#'   \item rows for the NA answer are dropped (D8);
#'   \item \code{NaN} becomes \code{NA}, with the reason in \code{note}
#'     (D5, D9);
#'   \item prop, cat and select-multiple: every option appears in every group
#'     (D7, see \code{phr_at_complete_options()});
#'   \item prop, cat and select-multiple: the CI is kept within [0, 1] (D2);
#'   \item \code{note}: see \code{phr_at_row_notes()} (D12).
#' }
#'
#' @param at_out The list returned by \code{phr_at_call()}.
#' @param indicator_name,indicator_unit,multiplier As in \code{phr_at_calc()}.
#'
#' @return A tibble with the columns in \code{.phr_at_result_cols}.
#' @noRd
phr_at_to_phr <- function(at_out,
                          indicator_name,
                          indicator_unit = "",
                          multiplier = 1) {
  inputs   <- at_out$inputs
  calc     <- inputs$calculation
  variable <- phr_at_variable_label(inputs)
  if (is.null(multiplier) || length(multiplier) != 1 || is.na(multiplier)) multiplier <- 1
  if (is.null(indicator_unit) || length(indicator_unit) != 1 || is.na(indicator_unit)) indicator_unit <- ""

  call_note <- if (length(at_out$note) > 0) paste(at_out$note, collapse = "; ") else NA_character_

  # No results: one empty row with the reason
  if (!isTRUE(at_out$ok) || is.null(at_out$results) || nrow(at_out$results) == 0) {
    return(phr_at_na_row(
      variable, indicator_name, indicator_unit,
      note = if (is.na(call_note)) "analysistools returned no results" else call_note
    ))
  }

  res <- at_out$results
  # On a numeric 0/1 column analysistools returns the option as a number
  res$analysis_var_value <- as.character(res$analysis_var_value)
  res$.grp <- ifelse(
    is.na(res$group_var), "Overall",
    gsub(.phr_at_formats$pair_sep, .phr_at_formats$group_display_sep,
         as.character(res$group_var_value), fixed = TRUE)
  )

  is_prop_type  <- calc %in% .phr_at_prop_calcs
  named_options <- calc %in% .phr_at_named_option_calcs

  if (is_prop_type) {
    res <- phr_at_complete_options(res, calc, inputs$var_name, inputs$design)
  }

  # NaN -> NA (D5, D9)
  stat <- as.numeric(res$stat)
  low  <- as.numeric(res$stat_low)
  upp  <- as.numeric(res$stat_upp)
  stat[is.nan(stat)] <- NA
  low[is.nan(low) | is.na(stat)] <- NA
  upp[is.nan(upp) | is.na(stat)] <- NA

  # Proportions: CI within [0, 1] (D2)
  if (is_prop_type) {
    low <- pmax(low, 0)
    upp <- pmin(upp, 1)
  }

  # Counts: NaN -> NA (analysistools gives NaN when a group has no values)
  nan_to_na <- function(x) { x <- as.numeric(x); x[is.nan(x)] <- NA; x }
  n_unw   <- nan_to_na(res$n)
  n_w     <- nan_to_na(res$n_w)
  n_total <- nan_to_na(res$n_total)
  n_w_tot <- nan_to_na(res$n_w_total)
  option  <- if (named_options) res$analysis_var_value else rep(NA_character_, nrow(res))

  # When a row has no estimate, analysistools' warnings are about that empty
  # group ("NaNs produced" ...), already explained by the "no values" note.
  # A grouped call's warnings can't be traced to one group, so they are left
  # out of every row of that call.
  if (any(is.na(stat))) call_note <- NA_character_

  note <- phr_at_row_notes(
    calc, stat, low, upp, n_total,
    lonely_psu = phr_at_has_lonely_psu(inputs$design),
    call_note  = call_note
  )

  out <- tibble::tibble(
    variable             = variable,
    indicator_name       = ifelse(named_options & !is.na(option),
                                  paste0(indicator_name, " - ", option), indicator_name),
    indicator_unit       = indicator_unit,
    group_name           = res$.grp,
    disaggregation_value = res$.grp,
    point.estimate       = stat * multiplier,
    lower_ci             = low  * multiplier,
    upper_ci             = upp  * multiplier,
    ci_method            = "analysistools",
    n_unweighted         = n_unw,
    n_weighted           = n_w,
    denom_unweighted     = n_total,
    denom_weighted       = n_w_tot,
    n_eff                = NA_real_,   # added by phr_at_add_counts()
    deff                 = NA_real_,   # added by phr_at_add_counts()
    note                 = note,
    option               = option,
    analysis_key         = as.character(res$analysis_key)
  )
  out[, .phr_at_result_cols]
}

#' Drop NA answers and add missing options (D7, D8)
#'
#' For prop, cat and select-multiple results. Drops the NA-answer rows, then
#' makes sure every group has a row for every option:
#' \itemize{
#'   \item group with respondents, option not chosen: estimate and CI 0,
#'     n 0, denominator of the group;
#'   \item group with no respondents at all: estimate \code{NA}, n 0,
#'     denominator 0.
#' }
#' For prop only the row for value \code{1} is returned (B4). Rows are
#' ordered by group (as analysistools returned them), then by option.
#'
#' @param res analysistools results, with the extra column \code{.grp}
#'   added by \code{phr_at_to_phr()}.
#' @noRd
phr_at_complete_options <- function(res, calc, var_name, design = NULL) {
  # Groups are taken before dropping NA answers, so a group where nobody
  # answered is kept
  groups <- res[!duplicated(res$.grp), c("group_var", "group_var_value", ".grp", "analysis_key")]

  # D8: drop the NA-answer rows
  res <- res[!is.na(res$analysis_var_value), , drop = FALSE]

  options <- phr_at_all_options(res, calc, var_name, design)
  if (length(options) == 0) options <- NA_character_   # nobody answered at all

  filled <- lapply(seq_len(nrow(groups)), function(i) {
    rows    <- res[res$.grp == groups$.grp[i], , drop = FALSE]
    missing <- setdiff(options, rows$analysis_var_value)
    if (length(missing) == 0) return(rows)
    answered <- nrow(rows) > 0
    value    <- if (answered) 0 else NA_real_
    added <- tibble::tibble(
      analysis_var_value = missing,
      group_var          = groups$group_var[i],
      group_var_value    = groups$group_var_value[i],
      .grp               = groups$.grp[i],
      stat               = value,
      stat_low           = value,
      stat_upp           = value,
      n                  = 0,
      n_w                = 0,
      n_total            = if (answered) as.numeric(rows$n_total[1])   else 0,
      n_w_total          = if (answered) as.numeric(rows$n_w_total[1]) else 0,
      analysis_key       = phr_at_key_for_option(groups$analysis_key[i], missing)
    )
    dplyr::bind_rows(rows, added)
  })
  res <- dplyr::bind_rows(filled)

  res <- res[order(match(res$.grp, groups$.grp), match(res$analysis_var_value, options)), , drop = FALSE]
  if (identical(calc, "prop")) res <- res[res$analysis_var_value %in% "1", , drop = FALSE]
  res
}

#' All options of a prop, cat or select-multiple variable
#'
#' prop: \code{"1"} only (B4). cat: the values in the whole dataset
#' (factor levels if the column is a factor), then any other option seen in
#' the results. select-multiple: the options in the results (analysistools
#' already returns every dummy column in every group).
#'
#' @noRd
phr_at_all_options <- function(res, calc, var_name, design = NULL) {
  if (identical(calc, "prop")) return("1")
  from_results <- unique(res$analysis_var_value[!is.na(res$analysis_var_value)])
  from_data <- character(0)
  if (identical(calc, "cat") && !is.null(design) && var_name %in% names(design$variables)) {
    x <- design$variables[[var_name]]
    from_data <- if (is.factor(x)) levels(x) else sort(unique(as.character(x[!is.na(x)])))
  }
  unique(c(from_data, from_results))
}

#' Diagnostic note for each result row (D12)
#'
#' Combines, per row: no values (NaN or a group where nobody answered),
#' option not chosen, CI not computed, rare proportion, small sample, lonely
#' PSU, and analysistools' own warnings (\code{call_note}). Thresholds are in
#' \code{.phr_at_thresholds}.
#'
#' @param calc Canonical calculation name.
#' @param stat,low,upp Estimate and CI, on the 0-1 scale, NaN already NA.
#' @param n_total Denominator per row.
#' @param lonely_psu \code{TRUE} if the design has a lonely PSU.
#' @param call_note Warnings from \code{phr_at_call()}, one string or
#'   \code{NA}.
#' @return Character vector, one note per row (\code{NA} when none).
#' @noRd
phr_at_row_notes <- function(calc, stat, low, upp, n_total,
                             lonely_psu = FALSE, call_note = NA_character_) {
  th <- .phr_at_thresholds
  is_prop_type <- calc %in% .phr_at_prop_calcs

  no_values_note <- if (identical(calc, "ratio")) {
    "no rows with a non-missing numerator and a denominator above 0 in this group"
  } else {
    "no non-missing values in this group"
  }
  not_chosen_note <- if (identical(calc, "prop")) {
    "no respondent with value 1 in this group"
  } else {
    "no respondent chose this option in this group"
  }
  has_stat <- !is.na(stat)

  parts <- cbind(
    ifelse(!has_stat, no_values_note, NA_character_),
    ifelse(is_prop_type & has_stat & stat == 0, not_chosen_note, NA_character_),
    ifelse(has_stat & (is.na(low) | is.na(upp)), "CI could not be computed", NA_character_),
    ifelse(is_prop_type & has_stat & stat > 0 & (stat < th$rare_p_low | stat > th$rare_p_high),
           paste0("rare proportion (p < ", th$rare_p_low, " or > ", th$rare_p_high, ")"),
           NA_character_),
    ifelse(!is.na(n_total) & n_total > 0 & n_total < th$small_n,
           paste0("small sample (n < ", th$small_n, ")"), NA_character_),
    if (isTRUE(lonely_psu)) "lonely PSU in the design (variance adjusted)" else NA_character_,
    call_note
  )
  apply(parts, 1, function(x) {
    x <- unique(x[!is.na(x)])
    if (length(x) == 0) NA_character_ else paste(x, collapse = "; ")
  })
}

#' analysis_key for an added option
#'
#' Copies a key from the same group and puts \code{option} in place of the
#' option in its analysis-variable part
#' (\code{"<type> @/@ <var> \%/\% <option> @/@ <group part>"}).
#' Returns \code{NA} when the key doesn't have that shape.
#'
#' @noRd
phr_at_key_for_option <- function(template, option) {
  if (length(template) != 1 || is.na(template)) return(rep(NA_character_, length(option)))
  key_sep  <- .phr_at_formats$key_sep
  pair_sep <- .phr_at_formats$pair_sep
  parts <- strsplit(template, key_sep, fixed = TRUE)[[1]]
  if (length(parts) < 3 || !grepl(pair_sep, parts[2], fixed = TRUE)) {
    return(rep(NA_character_, length(option)))
  }
  var_part <- strsplit(parts[2], pair_sep, fixed = TRUE)[[1]][1]
  vapply(option, function(o) {
    if (is.na(o)) return(NA_character_)
    parts[2] <- paste0(var_part, pair_sep, o)
    paste(parts, collapse = key_sep)
  }, character(1), USE.NAMES = FALSE)
}

#' Does the design have a stratum with a single PSU?
#'
#' Uses the number of PSUs per stratum stored in the design
#' (\code{design$fpc$sampsize}), which is what the survey package checks.
#' Lonely PSUs are a property of the whole design, also for grouped results,
#' because analysistools estimates groups as domains of the full design.
#' Returns \code{FALSE} when \code{design} is \code{NULL} or can't be read.
#'
#' @noRd
phr_at_has_lonely_psu <- function(design) {
  if (is.null(design)) return(FALSE)
  tryCatch({
    psu_per_stratum <- design$fpc$sampsize
    if (is.null(psu_per_stratum)) return(FALSE)
    any(psu_per_stratum[, 1] == 1, na.rm = TRUE)
  }, error = function(e) FALSE)
}

# 2.4 Counts, n_eff and deff --------------------------------------------------

#' Add ratio counts, n_eff and deff to phr-shaped results
#'
#' Called by \code{phr_at_calc()} after \code{phr_at_to_phr()}. Works on the
#' data inside the design (\code{at_out$inputs$design}), one group at a time.
#' \itemize{
#'   \item \strong{Ratio counts (D4b):} \code{n_unweighted} and
#'     \code{denom_unweighted} become the sums of the numerator and the
#'     denominator, \code{n_weighted} and \code{denom_weighted} their
#'     weighted sums, on the rows analysistools used (both non-missing,
#'     denominator not 0). Other calculations keep analysistools' counts
#'     (D6).
#'   \item \strong{n_eff (D10):} Kish, \eqn{(\sum w)^2 / \sum w^2}, on the
#'     rows of the group with a value for the indicator (phr used all rows
#'     of the group, including missing ones).
#'   \item \strong{deff (D10):} from \code{survey::svymean(deff = "replace")},
#'     one call per group: of the variable (prop, mean), of each option's 0/1
#'     indicator (cat, select-multiple), of the numerator (ratio, as phr does:
#'     \code{svyratio} has no deff). \code{NA} for median, as in phr, and when
#'     the variance is 0 (e.g. an option nobody chose).
#' }
#'
#' @param out Result of \code{phr_at_to_phr()}.
#' @param at_out The list returned by \code{phr_at_call()}.
#' @return \code{out} with the counts, \code{n_eff} and \code{deff} filled in.
#' @noRd
phr_at_add_counts <- function(out, at_out) {
  inputs <- at_out$inputs
  design <- inputs$design
  calc   <- inputs$calculation
  if (!isTRUE(at_out$ok) || is.null(design) || is.null(design$variables) || nrow(out) == 0) {
    return(out)
  }

  vars <- design$variables
  w <- tryCatch(as.numeric(stats::weights(design)), error = function(e) rep(1, nrow(vars)))
  if (length(w) != nrow(vars)) w <- rep(1, nrow(vars))
  w[!is.finite(w)] <- 0
  grp <- phr_at_group_labels(vars, inputs$group_var)

  # Lonely PSU: "adjust" during the deff calls only (C2)
  old_opt <- options(survey.lonely.psu = "adjust")
  on.exit(options(old_opt), add = TRUE)

  for (g in unique(out$group_name)) {
    rows <- which(out$group_name == g)
    in_g <- !is.na(grp) & grp == g
    row_data <- lapply(rows, function(i) phr_at_row_data(calc, vars, inputs, out$option[i]))

    for (k in seq_along(rows)) {
      d <- row_data[[k]]
      if (is.null(d)) next
      i <- rows[k]
      used <- in_g & d$used
      out$n_eff[i] <- phr_at_kish(w[used])
      if (identical(calc, "ratio")) {
        out$n_unweighted[i]     <- sum(d$num[used])
        out$denom_unweighted[i] <- sum(d$den[used])
        out$n_weighted[i]       <- sum(w[used] * d$num[used])
        out$denom_weighted[i]   <- sum(w[used] * d$den[used])
      }
    }

    if (!identical(calc, "median")) {
      out$deff[rows] <- phr_at_deff(design, in_g, lapply(row_data, function(d) d$x))
    }
  }
  out
}

#' Data behind one result row
#'
#' Returns, for every row of the design's data: \code{x}, the variable the
#' deff is computed on (\code{NA} where the row isn't used); \code{used},
#' whether the row counts for this indicator; and for ratios \code{num} and
#' \code{den}. \code{NULL} when the column(s) can't be found.
#'
#' @param option The result row's option (cat, select-multiple), else NA.
#' @noRd
phr_at_row_data <- function(calc, vars, inputs, option = NA_character_) {
  as_num <- function(v) suppressWarnings(as.numeric(as.character(v)))
  var <- inputs$var_name

  if (identical(calc, "ratio")) {
    if (!all(c(var, inputs$denom_var) %in% names(vars))) return(NULL)
    num  <- as_num(vars[[var]])
    den  <- as_num(vars[[inputs$denom_var]])
    used <- !is.na(num) & !is.na(den) & den != 0    # as analysistools (D4)
    x <- num
    x[!used] <- NA
    return(list(x = x, used = used, num = num, den = den))
  }

  if (identical(calc, "select_multiple_cat")) {
    if (is.na(option)) return(NULL)
    col <- paste0(var, inputs$sm_separator, option)
    if (!col %in% names(vars)) return(NULL)
    x <- as_num(vars[[col]])
    return(list(x = x, used = !is.na(x)))
  }

  if (!var %in% names(vars)) return(NULL)

  if (identical(calc, "cat")) {
    if (is.na(option)) return(NULL)
    v <- as.character(vars[[var]])
    x <- ifelse(is.na(v), NA_real_, as.numeric(v == option))
    return(list(x = x, used = !is.na(v)))
  }

  # prop, mean, median
  x <- as_num(vars[[var]])
  list(x = x, used = !is.na(x))
}

#' Group label of every row of the data, as in \code{group_name}
#'
#' \code{"Overall"} when there is no grouping; otherwise the group values,
#' several joined with \code{" / "}; \code{NA} when a group value is missing.
#'
#' @param group_var Grouping as passed to analysistools (\code{NA} or
#'   \code{"a,b"}).
#' @noRd
phr_at_group_labels <- function(vars, group_var) {
  if (length(group_var) != 1 || is.na(group_var)) return(rep("Overall", nrow(vars)))
  cols <- trimws(strsplit(group_var, ",", fixed = TRUE)[[1]])
  if (!all(cols %in% names(vars))) return(rep(NA_character_, nrow(vars)))
  vals  <- lapply(cols, function(cl) as.character(vars[[cl]]))
  label <- do.call(paste, c(vals, sep = .phr_at_formats$group_display_sep))
  label[Reduce(`|`, lapply(vals, is.na))] <- NA_character_
  label
}

#' Kish effective sample size
#'
#' @param w Weights of the rows used.
#' @return \eqn{(\sum w)^2 / \sum w^2}, or \code{NA} with no positive weights.
#' @noRd
phr_at_kish <- function(w) {
  w <- w[is.finite(w) & w > 0]
  if (length(w) == 0) return(NA_real_)
  sum(w)^2 / sum(w^2)
}

#' Design effects for the rows of one group
#'
#' One \code{survey::svymean(deff = "replace")} call on the group (a domain
#' of the full design), with one column per result row.
#'
#' @param design The survey design.
#' @param in_group Logical, one per row of the data: is the row in the group.
#' @param xs List, one element per result row: the \code{x} vector from
#'   \code{phr_at_row_data()}, or \code{NULL}.
#' @return Numeric vector, one deff per element of \code{xs} (\code{NA} when
#'   it can't be computed).
#' @noRd
phr_at_deff <- function(design, in_group, xs) {
  out <- rep(NA_real_, length(xs))
  ok  <- which(!vapply(xs, is.null, logical(1)))
  if (length(ok) == 0 || !any(in_group)) return(out)

  tryCatch({
    d  <- design
    nm <- paste0(".phr_at_x", seq_along(ok))
    for (k in seq_along(ok)) d$variables[[nm[k]]] <- xs[[ok[k]]]
    .phr_at_keep <- in_group
    d <- subset(d, .phr_at_keep)

    f   <- stats::as.formula(paste("~", paste(nm, collapse = " + ")))
    est <- suppressWarnings(survey::svymean(f, d, na.rm = TRUE, deff = "replace"))
    dv  <- survey::deff(est)
    if (is.matrix(dv)) dv <- diag(dv)
    dv <- as.numeric(dv)
    dv[!is.finite(dv)] <- NA_real_
    out[ok] <- dv
    out
  }, error = function(e) out)
}

# Small helpers ---------------------------------------------------------------

#' The \code{variable} column: the variable, or "numerator/denominator"
#'
#' @param inputs \code{at_out$inputs} from \code{phr_at_call()}.
#' @noRd
phr_at_variable_label <- function(inputs) {
  if (identical(inputs$calculation, "ratio")) {
    paste0(inputs$var_name, "/", inputs$denom_var)
  } else {
    as.character(inputs$var_name)
  }
}

#' One empty result row
#'
#' Used when analysistools returns no results (error, unknown calculation,
#' no data). Same columns as \code{phr_at_to_phr()}, estimates \code{NA},
#' and the reason in \code{note}.
#'
#' @noRd
phr_at_na_row <- function(variable,
                          indicator_name,
                          indicator_unit = "",
                          group_name = "Overall",
                          note = NA_character_) {
  tibble::tibble(
    variable             = as.character(variable),
    indicator_name       = as.character(indicator_name),
    indicator_unit       = as.character(indicator_unit),
    group_name           = as.character(group_name),
    disaggregation_value = as.character(group_name),
    point.estimate       = NA_real_,
    lower_ci             = NA_real_,
    upper_ci             = NA_real_,
    ci_method            = "analysistools",
    n_unweighted         = NA_real_,
    n_weighted           = NA_real_,
    denom_unweighted     = NA_real_,
    denom_weighted       = NA_real_,
    n_eff                = NA_real_,
    deff                 = NA_real_,
    note                 = as.character(note),
    option               = NA_character_,
    analysis_key         = NA_character_
  )
}

#' Make a condition message plain text
#'
#' analysistools and dplyr format their messages for the console: colour
#' codes, bullet symbols and several lines. This removes the colour codes and
#' puts everything on one line, so the message can be stored in a \code{note}.
#'
#' @param x Character vector of messages.
#' @return Character vector of the same length.
#' @noRd
phr_at_plain_text <- function(x) {
  x <- gsub("\033\\[[0-9;]*m", "", x)    # colour / bold codes
  x <- gsub("[\u2139\u2716\u2022]", "", x) # bullet symbols (info, cross, dot)
  x <- gsub("\\s*\n\\s*", " ", x)         # line breaks -> one line
  x <- gsub("\\s{2,}", " ", x)            # spaces left by removed symbols
  trimws(x)
}
