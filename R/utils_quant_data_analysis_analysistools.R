# analysistools engine for phr's quantitative analysis.
#
# Every call to analysistools goes through this file. The functions here turn
# a DAP row into an analysistools call and its results back into phr's
# result columns. See analysistools_steps.md (Step 2).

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
#' The results are returned as analysistools gives them. Converting them to
#' phr's columns is done by \code{phr_at_to_phr()}.
#'
#' @param design A \code{srvyr} survey design.
#' @param calculation Calculation name (any accepted spelling, see
#'   \code{phr_at_normalise_calc()}).
#' @param var_name Column analysed; the numerator for a ratio; the parent
#'   column (without option suffix) for select-multiple.
#' @param denom_var Denominator column for a ratio; ignored otherwise.
#' @param group_var Grouping column(s): \code{NA}/\code{NULL}/\code{""} for
#'   none, one name, or several names (combined as \code{"a,b"}).
#' @param sm_separator Separator between the select-multiple parent name and
#'   the option in the dummy column names (e.g. \code{"."} in
#'   \code{"q.option"}).
#' @param level Confidence level.
#'
#' @return A list with:
#'   \describe{
#'     \item{\code{results}}{analysistools results tibble, or \code{NULL} on error.}
#'     \item{\code{analysis_type}}{analysistools analysis type used (or \code{NA}).}
#'     \item{\code{ok}}{\code{TRUE} if analysistools returned results.}
#'     \item{\code{note}}{Character vector of warnings and/or the error message
#'       (empty when there were none).}
#'   }
#' @noRd
phr_at_call <- function(design,
                        calculation,
                        var_name,
                        denom_var = NA_character_,
                        group_var = NA_character_,
                        sm_separator = ".",
                        level = 0.95) {
  out <- list(
    results       = NULL,
    analysis_type = phr_at_analysis_type(calculation),
    ok            = FALSE,
    note          = character(0)
  )

  if (!requireNamespace("analysistools", quietly = TRUE)) {
    out$note <- "package 'analysistools' is not installed"
    return(out)
  }
  if (is.na(out$analysis_type)) {
    out$note <- paste0("unknown calculation type: '", calculation, "'")
    return(out)
  }

  # No grouping -> NA (analysistools fails on NULL). Several -> "a,b".
  group_var <- group_var[!is.na(group_var) & nzchar(trimws(group_var))]
  group_var <- if (length(group_var) == 0) NA_character_ else paste(trimws(group_var), collapse = ",")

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

#' Convert analysistools results to phr's result columns
#'
#' Step 2.3a: column mapping and naming.
#' \itemize{
#'   \item \code{stat}, \code{stat_low}, \code{stat_upp} become
#'     \code{point.estimate}, \code{lower_ci}, \code{upper_ci}, multiplied by
#'     \code{multiplier} and not rounded (D13).
#'   \item \code{n}, \code{n_total}, \code{n_w}, \code{n_w_total} become
#'     \code{n_unweighted}, \code{denom_unweighted}, \code{n_weighted},
#'     \code{denom_weighted}.
#'   \item \code{group_name} and \code{disaggregation_value} are
#'     \code{"Overall"} when there is no grouping, otherwise the group value
#'     (several grouping variables are shown as \code{"a / b"}).
#'   \item \code{prop}: only the row for value \code{1} is kept (B4).
#'   \item \code{cat} and \code{select_multiple_cat}: one row per option,
#'     named \code{"<indicator_name> - <option>"} (E3).
#'   \item \code{ratio}: \code{variable} is \code{"numerator/denominator"}.
#'   \item \code{analysis_key} is kept (E2) and \code{ci_method} is
#'     \code{"analysistools"}.
#' }
#' Not done yet (Step 2.3b / 2.4): NA-answer rows, NaN, options missing in a
#' group, negative lower CI, ratio counts as sums, \code{n_eff} and
#' \code{deff}.
#'
#' @param at_out The list returned by \code{phr_at_call()}.
#' @param calculation Calculation name (any accepted spelling).
#' @param var_name,denom_var Variable names as given to \code{phr_at_call()}.
#' @param indicator_name,indicator_unit Indicator label and unit from the DAP.
#' @param multiplier Multiplier from the DAP (\code{NA} is treated as 1).
#'
#' @return A tibble with the columns in \code{.phr_at_result_cols}.
#' @noRd
phr_at_to_phr <- function(at_out,
                          calculation,
                          var_name,
                          denom_var = NA_character_,
                          indicator_name,
                          indicator_unit = "",
                          multiplier = 1) {
  calc <- phr_at_normalise_calc(calculation)
  variable <- if (identical(calc, "ratio")) paste0(var_name, "/", denom_var) else var_name
  if (is.null(multiplier) || length(multiplier) != 1 || is.na(multiplier)) multiplier <- 1
  if (is.null(indicator_unit) || length(indicator_unit) != 1 || is.na(indicator_unit)) indicator_unit <- ""

  note_text <- if (length(at_out$note) > 0) paste(at_out$note, collapse = "; ") else NA_character_

  # No results: one empty row with the reason
  if (!isTRUE(at_out$ok) || is.null(at_out$results) || nrow(at_out$results) == 0) {
    return(phr_at_na_row(
      variable, indicator_name, indicator_unit,
      note = if (is.na(note_text)) "analysistools returned no results" else note_text
    ))
  }

  res <- at_out$results
  # On a numeric 0/1 column analysistools returns the option as a number
  res$analysis_var_value <- as.character(res$analysis_var_value)

  # prop: keep only the row for value 1 (B4)
  if (identical(calc, "prop")) {
    res <- res[res$analysis_var_value %in% "1", , drop = FALSE]
    if (nrow(res) == 0) {
      # No 1s at all. Step 2.3b will turn this into a 0% row (D7).
      return(phr_at_na_row(variable, indicator_name, indicator_unit,
                           note = "no respondent with value 1"))
    }
  }

  has_options <- calc %in% c("cat", "select_multiple_cat")
  option <- if (has_options) res$analysis_var_value else rep(NA_character_, nrow(res))
  group  <- ifelse(is.na(res$group_var), "Overall",
                   gsub(" %/% ", " / ", as.character(res$group_var_value), fixed = TRUE))

  out <- tibble::tibble(
    variable             = variable,
    indicator_name       = if (has_options) paste0(indicator_name, " - ", option) else indicator_name,
    indicator_unit       = indicator_unit,
    group_name           = group,
    disaggregation_value = group,
    point.estimate       = as.numeric(res$stat)     * multiplier,
    lower_ci             = as.numeric(res$stat_low) * multiplier,
    upper_ci             = as.numeric(res$stat_upp) * multiplier,
    ci_method            = "analysistools",
    n_unweighted         = as.numeric(res$n),
    n_weighted           = as.numeric(res$n_w),
    denom_unweighted     = as.numeric(res$n_total),
    denom_weighted       = as.numeric(res$n_w_total),
    n_eff                = NA_real_,
    deff                 = NA_real_,
    note                 = note_text,
    option               = option,
    analysis_key         = as.character(res$analysis_key)
  )
  out[, .phr_at_result_cols]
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
  x <- gsub("\\s*\n\\s*", " ", x)         # line breaks -> one line
  trimws(x)
}
