#' IPHRA DataAnalytics Class
#'
#' The `DataAnalytics` R6 class provides unified data quality checks and
#' quantitative analysis in a single analytics object. It maintains separate
#' schemas for quality checks and quantitative analysis, while sharing common
#' output containers.
#'
#' @description
#' This class provides:
#' * Data quality checks via `run_quality_checks()` using `quality_schema`
#' * Quantitative analysis via `run_analysis()` using `analysis_schema`
#' * All outputs (quality and analysis) via `run_outputs()` using `outputs_schema`
#' * Shared `visualizations` and `tables` containers for all outputs
#'
#' @details
#' Key design principles:
#' * `quality_schema` drives quality checks; `analysis_schema` drives analysis
#' * `outputs_schema` defines all visualizations/tables (quality and analysis combined)
#'   as a data frame, one row per output
#' * Each output row uses `dataset_type` to specify the data source
#'   ("base" for the unweighted design, "survey_design" for the weighted design)
#' * `results` stores quality check results; `analysis_results` stores analysis results
#' * All outputs store into the same `visualizations` and `tables` fields
#' * The `pre_run_quality_checks()`, `pre_run_analysis()` and `pre_run_outputs()`
#'   hooks return named sets of input field names; subclasses with multiple
#'   datasets/schemas (e.g. [MortalityDataAnalytics]) override them so the
#'   inherited `run_quality_checks()`, `run_analysis()` and `run_outputs()`
#'   iterate over each set and store results under the set's role name
#'
#' Initialization errors abort construction rather than returning a partially
#' initialized R6 object. The Data generation hook reports these as warnings.
#'
#' @section Accessible fields:
#' * `data`: Data frame containing the dataset (standardized or clean data, not raw)
#' * `parent_data_object`: Reference to the parent Data object
#' * `dataset_name`: Character name for identifying this analytics object
#' * `data_stage_name`: Name of the data stage (e.g., "standardized", "clean")
#' * `data_hash`: Hash of the data from parent Data object
#' * `variable_map`: Variable mappings from Data object
#' * `value_map`: Value mappings from Data object
#' * `variable_label`: Named list of variable labels
#' * `value_label`: Named list of value labels
#' * `quality_schema`: Quality check schema with test definitions, thresholds, and penalty scores
#' * `analysis_schema`: Analysis schema (catalog of possible indicators)
#' * `outputs_schema`: Unified outputs schema (data frame) for all visualizations and tables
#' * `plausibility_results`: Results of quality checks execution
#' * `analysis_results`: Results of quantitative analysis (named list: survey_design, base)
#' * `data_analysis_plan`: QuantDataAnalysisPlanLog object holding the analysis plan
#' * `survey_design`: srvyr survey design object
#' * `base_survey_design`: Unfiltered base srvyr survey design object (used internally for analysis)
#' * `quality_issues_log`: Tibble of quality schema diagnostic results from quality_diagnose()
#' * `analysis_plan_issues_log`: Tibble of analysis plan validation issues and diagnostic
#'   results from analysis_diagnose()
#' * `outputs_issues_log`: Tibble of outputs schema diagnostic results from outputs_diagnose()
#' * `overall_score`: Overall data quality score
#' * `metadata`: Free-form metadata list
#'
#' @field visualizations List of ggplot2 graphics/visualizations (shared)
#' @field tables List of dataframes or formatted table objects (shared)
#'
#' @seealso [FSLDataAnalytics]
#' @export
DataAnalytics <- R6::R6Class(
  classname = "DataAnalytics",
  inherit = Asset,
  public = list(

    # Shared output containers
    visualizations = NULL,
    tables = NULL,

    # Initialization

    #' @description
    #' Initialize a new DataAnalytics object
    #'
    #' @param data A data frame (standardized or clean data, not raw)
    #' @param dap Optional data analysis plan (tibble); auto-generated from
    #'   analysis_schema if not supplied
    #' @param parent_data_object The Data object that generated this analytics object
    #' @param dataset_name A name for this analytics assessment
    #' @param data_stage_name Name of the data stage (e.g., "standardized", "clean")
    #' @param data_hash Hash of the data from parent Data object
    #' @param variable_map Variable mappings from Data object
    #' @param value_map Value mappings from Data object
    #' @param variable_label Variable labels from Data object
    #' @param value_label Value labels from Data object
    #' @param quality_schema Optional quality check schema
    #' @return A new DataAnalytics object
    initialize = function(
      data = NULL,
      dap = NULL,
      parent_data_object = NULL,
      dataset_name = "DataAnalytics",
      data_stage_name = NULL,
      data_hash = NULL,
      variable_map = NULL,
      value_map = NULL,
      variable_label = NULL,
      value_label = NULL,
      quality_schema = NULL
    ) {

      origin <- paste0(dataset_name, "$initialize")

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Starting initialization for {dataset_name}.")
      )

      # Step 1: Super-initialize
      result <- phrutils::phr_try_step(
        {
          super$initialize()
        },
        step = private$..phr_txt("Check raw data"),
        hint = private$..phr_txt("Ensure raw data exists before standardization")
      )
      if (phrutils::phr_failed(result)) {
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      # Step 2: Set fields
      result <- phrutils::phr_try_step(
        {
          private$..initialize_set_fields(
            parent_data_object = parent_data_object,
            dataset_name = dataset_name,
            data_stage_name = data_stage_name,
            data_hash = data_hash,
            variable_map = variable_map,
            value_map = value_map,
            variable_label = variable_label,
            value_label = value_label,
            data = data,
            origin = origin
          )
        },
        step = private$..phr_txt("Set initial fields for DataAnalytics class"),
        hint = private$..phr_txt("Check initial arguments passed for DataAnalytics")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[set_fields]"), display = TRUE, message = result$error)
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      # Step 3: Load quality, analysis, and outputs schemas
      result <- phrutils::phr_try_step(
        {
          private$..initialize_load_schemas()
        },
        step = private$..phr_txt("Load default quality, analysis, and outputs schemas"),
        hint = private$..phr_txt("Check content, location, and filepath names for schemas.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[load_schemas]"), display = TRUE, message = result$error)
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      # Step 4: Create survey design objects (base and full)
      result <- phrutils::phr_try_step(
        {
          if (!is.null(data)) {
            self$set(field = "..base_survey_design", value = srvyr::as_survey_design(.data = data, ids = 1))
            self$set(field = "..survey_design", value = private$..create_survey_design())
          }
        },
        step = private$..phr_txt("Creating base and full survey design objects."),
        hint = private$..phr_txt("Check content, location, and filepath names for schemas.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[survey_design]"), display = TRUE, message = result$error)
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      # Step 5: Create data analysis plan from analysis schema
      result <- phrutils::phr_try_step(
        {
          private$..initialize_populate_dap(dap)
        },
        step = private$..phr_txt("Populating data analysis plan."),
        hint = private$..phr_txt("Check the dap argument and the analysis schema.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[populate_dap]"), display = TRUE, message = result$error)
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = paste0(origin, private$..phr_txt(" Initialization complete."))
      )

      invisible(self)
    },

    #' @description Get a summary of the analytics assessment
    #' @return A list with summary information
    summary = function() {
      list(
        dataset_name = private$..dataset_name,
        n_records = if (!is.null(private$..data)) nrow(private$..data) else NULL,
        n_columns = if (!is.null(private$..data)) ncol(private$..data) else NULL,
        n_checks = length(private$..quality_schema),
        n_results = length(private$..plausibility_results),
        overall_score = private$..overall_score,
        parent_object = if (!is.null(private$..parent_data_object)) {
          private$..parent_data_object$get(field = "..dataset_name")
        } else {
          NULL
        },
        created_at = private$..metadata$created_datetime
      )
    },

    #' @description Run all quality checks defined in the quality schema(s).
    #'
    #' Iterates over every input set returned by
    #' \code{pre_run_quality_checks()}. For the default single \code{main} set
    #' the behaviour is unchanged: results are stored flat in
    #' \code{plausibility_results} and tables in
    #' \code{tables[["plausibility"]]}. When multiple sets are defined, results
    #' are nested under each set's role name (e.g.
    #' \code{plausibility_results$roster},
    #' \code{tables$roster$plausibility}).
    #'
    #' @return A list of check results (invisibly). Nested per role when
    #'   multiple input sets are defined.
    run_quality_checks = function() {
      private$..phr_try(
        {

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = paste0(private$..dataset_name, "$run_quality_checks"),
            message = private$..phr_txt("Starting run_quality_checks for {private$..dataset_name}.")
          )

          # Step 1: Get sets from pre run quality checks
          result <- phrutils::phr_try_step(
            {
              sets <- private$..pre_run_quality_checks()

              if (is.null(sets) || length(sets) == 0) {
                phrutils::phr_warning(
                  message = "..pre_run_quality_checks() returned no input sets.",
                  origin = private$..dataset_name
                )
                return(invisible(list()))
              }

              sets

            },
            step = private$..phr_txt("Getting sets of parameters for quality checks."),
            hint = private$..phr_txt("Check set parameters in ..pre_run_quality_checks")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(private$..dataset_name, "$run_quality_checks[get_sets]"), display = TRUE, message = result$error)
            return(result)
          }

          sets <- result

          # Step 2: Run quality checks for each set
          result <- phrutils::phr_try_step(
            {
              private$..run_quality_checks_process_sets(
                sets = sets
              )
            },
            step = private$..phr_txt("Run quality checks for sets."),
            hint = private$..phr_txt("Check the parameters for each set.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(private$..dataset_name, "$run_quality_checks[process_sets]"), display = TRUE, message = result$error)
            return(result)
          }

          nested <- result$nested
          all_results <- result$all_results
          combined_results <- result$combined_results

          # Step 3: Storing plausibility results
          result <- phrutils::phr_try_step(
            {
              self$set(field = "..plausibility_results",
                       value = if (nested) {
                         all_results
                       } else {
                         all_results[[1]]
                       })
            },
            step =             private$..phr_txt("store quality checks results."),
            hint = private$..phr_txt("Check the parameters for each set.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(private$..dataset_name, "$run_quality_checks[store_results]"), display = TRUE, message = result$error)
            return(result)
          }

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = paste0(private$..dataset_name, "$run_quality_checks"),
            message = private$..phr_txt("Run quality checks complete. Ran {length(combined_results)} quality checks for {private$..dataset_name}.")
          )

          invisible(self$plausibility_results)
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$run_quality_checks")
      )
    },

    #' @description Run all outputs defined in the outputs schema(s).
    #'
    #' Iterates over every input set returned by \code{pre_run_outputs()}.
    #' Each set's outputs schema is a data frame and is processed row by row:
    #' the required survey design is resolved from the row's
    #' \code{dataset_type}, the specified output function is called, and the
    #' result is stored in \code{self$visualizations} or \code{self$tables}.
    #' For the default single \code{main} set results are stored flat; when
    #' multiple sets are defined, results are nested under each set's role name
    #' (e.g. \code{tables$roster}, \code{visualizations$deaths}).
    #'
    #' The \code{output_name} column controls the key used when storing results
    #' in \code{visualizations} or \code{tables}, and \code{outputs_group}
    #' optionally groups them one level deeper. Outputs whose function fails
    #' return \code{NULL}; these are reported as warnings and are not stored, so
    #' no empty \code{outputs_group} node is left behind.
    #'
    #' The \code{output_title} column and the language-specific title columns
    #' (\code{output_title_english}, \code{output_title_french},
    #' \code{output_title_arabic}) are used to auto-generate the
    #' \code{title_name} argument passed to \code{plot_*} or \code{table_*}
    #' functions. The language-specific title for the chosen \code{language}
    #' takes precedence; if absent the generic \code{output_title} value is used
    #' as a fallback.
    #'
    #' Supported \code{dataset_type} values:
    #' \describe{
    #'   \item{"base"}{uses the set's base (unweighted) survey design; this is the default}
    #'   \item{"survey_design"}{uses the set's weighted survey design}
    #' }
    #'
    #' @param language Character string specifying the language for auto-generated
    #'   titles. One of \code{"english"} (default), \code{"french"}, or
    #'   \code{"arabic"}. Falls back to the generic \code{output_title} when the
    #'   language-specific field is absent.
    #' @return Invisibly returns a list with \code{visualizations} and \code{tables}
    run_outputs = function(language = "english") {
      private$..phr_try(
        {

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = paste0(private$..dataset_name, "$run_outputs"),
            message = private$..phr_txt("Starting run_outputs for {private$..dataset_name}.")
          )

          # Step 1: Pre run outputs hook for specified sets
          result <- phrutils::phr_try_step(
            {
              private$..pre_run_outputs()
            },
            step =             private$..phr_txt("get sets of parameters for run_outputs."),
            hint = private$..phr_txt("check subclass specific sets for run_outputs defined in pre_run_outputs hook.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(private$..dataset_name, "$run_outputs[pre_run_outputs]"), display = TRUE, message = result$error)
            return(result)
          }

          sets <- result

          if (is.null(sets) || length(sets) == 0) {
            phrutils::phr_warning(
              message = private$..phr_txt("pre_run_outputs() returned no input sets."),
              origin = private$..dataset_name
            )
            return(invisible(list(
              visualizations = self$visualizations,
              tables = self$tables
            )))
          }

          # Step 2: Process output sets
          result <- phrutils::phr_try_step(
            {
              set_names <- names(sets) %||% rep("", length(sets))
              nested <- !(length(sets) == 1 && identical(set_names, "main"))

              for (i in seq_along(sets)) {
                set_role <- if (nzchar(set_names[i])) {
                  set_names[i]
                } else {
                  paste0("set_", i)
                }
                inputs <- private$..resolve_field_set(sets[[i]])

                private$..run_outputs_for_set(
                  inputs = inputs,
                  set_role = set_role,
                  nested = nested,
                  language = language
                )
              }

            },
            step =             private$..phr_txt("process output sets."),
            hint = private$..phr_txt("check subclass specific sets for run_outputs defined in pre_run_outputs hook.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(private$..dataset_name, "$run_outputs[process_sets]"), display = TRUE, message = result$error)
            return(result)
          }

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = paste0(private$..dataset_name, "$run_outputs"),
            message = private$..phr_txt("run_outputs complete: {length(self$visualizations)} visualization(s), {length(self$tables)} table(s).")
          )

          invisible(list(
            visualizations = self$visualizations,
            tables = self$tables
          ))
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$run_outputs")
      )
    },

    #' @description Generate data collection monitoring tables.
    #'
    #' Builds flextables summarising data collection progress and stores them
    #' under the role name \code{"monitoring"} in \code{tables}:
    #' \itemize{
    #'   \item \code{tables$monitoring$overall}: \code{summary},
    #'     \code{summary_by_date} and \code{summary_by_strata}, plus \code{flags}
    #'     (n and \% of rows flagged for each \code{flag_*} column; present
    #'     only when such columns exist).
    #'   \item \code{tables$monitoring$enum_id}: the same three tables,
    #'     disaggregated by enumerator (and, for the by-date and by-strata
    #'     tables, additionally by date or stratum).
    #'   \item \code{tables$monitoring$cluster}: as above, disaggregated by
    #'     \code{cluster_id}, falling back to \code{cluster_id_numeric} and then
    #'     \code{site}.
    #' }
    #' Indicators are number of interviews, enumerators, days of data
    #' collection, non-response rate (from \code{consent} and its \code{yes}
    #' value in the value map), average/minimum/maximum interview time and
    #' average household size. Any indicator or table whose variables are not
    #' mapped in the variable map (or value map) is skipped.
    #'
    #' @param stage The data stage to summarise: \code{"standardized"} (default),
    #'   \code{"clean"} or \code{"raw"}. Falls back to the data this object was
    #'   created with if that stage is not available on the parent Data object.
    #' @return Invisibly returns self.
    generate_monitoring_report = function(
      stage = c("standardized", "clean", "raw")
    ) {
      stage <- match.arg(stage)
      origin <- paste0(private$..dataset_name, "$generate_monitoring_report")

      private$..phr_try(
        {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE, name = origin,
            message = private$..phr_txt("Generating monitoring report (stage '{stage}') for {private$..dataset_name}.")
          )

          df <- NULL
          if (!is.null(private$..parent_data_object)) {
            df <- tryCatch(
              private$..parent_data_object$get_data(stage),
              error = function(e) NULL
            )
          }
          if (!is.data.frame(df) || nrow(df) == 0) df <- private$..data
          if (!is.data.frame(df) || nrow(df) == 0) {
            phrutils::phr_warning(
              message = private$..phr_txt("No data available to generate the monitoring report."),
              origin = origin
            )
            return(invisible(self))
          }
          df <- as.data.frame(df)

          vm <- private$..variable_map %||% list()
          col_for <- function(roles) {
            for (role in roles) {
              v <- as.character(unlist(vm[[role]]))
              v <- v[!is.na(v) & nzchar(v) & v %in% names(df)]
              if (length(v)) return(list(col = v[1], role = role))
            }
            NULL
          }

          # Working frame with standardised internal columns
          d <- data.frame(.row = seq_len(nrow(df)))
          has <- list()

          enum <- col_for("enum_id")
          if (!is.null(enum)) { d$.enum <- df[[enum$col]]; has$enum <- TRUE }

          dt <- col_for("date_survey")
          if (!is.null(dt)) {
            x <- df[[dt$col]]
            x <- if (inherits(x, "Date")) x else if (inherits(x, "POSIXt")) as.Date(x) else
              suppressWarnings(as.Date(as.character(x)))
            if (any(!is.na(x))) { d$.date <- x; has$date <- TRUE }
          }

          st <- col_for("stratum")
          if (!is.null(st)) { d$.stratum <- df[[st$col]]; has$stratum <- TRUE }

          cl <- col_for(c("cluster_id", "cluster_id_numeric", "site"))
          if (!is.null(cl)) { d$.cluster <- df[[cl$col]]; has$cluster <- TRUE }

          cs <- col_for("consent")
          yes_vals <- as.character(unlist(
            (private$..value_map %||% list())[["consent"]][["yes"]]
          ))
          yes_vals <- yes_vals[!is.na(yes_vals)]
          if (!is.null(cs) && length(yes_vals)) {
            cv <- trimws(as.character(df[[cs$col]]))
            cv[!nzchar(cv)] <- NA_character_
            d$.consent <- ifelse(is.na(cv), NA, cv %in% trimws(yes_vals))
            has$consent <- TRUE
          }

          it <- col_for("interview_time")
          if (!is.null(it)) {
            d$.time <- suppressWarnings(as.numeric(as.character(df[[it$col]])))
            if (any(is.finite(d$.time))) has$time <- TRUE
          }

          hs <- col_for("hh_size")
          if (!is.null(hs)) {
            d$.hhsize <- suppressWarnings(as.numeric(as.character(df[[hs$col]])))
            if (any(is.finite(d$.hhsize))) has$hhsize <- TRUE
          }

          fin <- function(x, f) {
            x <- x[is.finite(x)]
            if (length(x)) round(f(x), 1) else NA_real_
          }

          # Indicator values for a subset of rows; `drop` removes indicators
          # that are constant for the grouping in use
          metrics <- function(x, drop = character()) {
            out <- list("Interviews completed" = nrow(x))
            if (isTRUE(has$enum) && !"enum" %in% drop) {
              out[["Enumerators"]] <- length(unique(stats::na.omit(x$.enum)))
            }
            if (isTRUE(has$date) && !"date" %in% drop) {
              out[["Days of data collection"]] <- length(unique(stats::na.omit(x$.date)))
            }
            if (isTRUE(has$consent)) {
              n_resp <- sum(!is.na(x$.consent))
              out[["Non-response rate (%)"]] <- if (n_resp > 0) {
                round(100 * sum(!x$.consent, na.rm = TRUE) / n_resp, 1)
              } else NA_real_
            }
            if (isTRUE(has$time)) {
              out[["Average interview time (mins)"]] <- fin(x$.time, mean)
              out[["Minimum interview time (mins)"]] <- fin(x$.time, min)
              out[["Maximum interview time (mins)"]] <- fin(x$.time, max)
            }
            if (isTRUE(has$hhsize)) {
              out[["Average household size"]] <- fin(x$.hhsize, mean)
            }
            out
          }

          group_labels <- c(
            .enum = "Enumerator", .date = "Date", .stratum = "Stratum",
            .cluster = if (!is.null(cl) && identical(cl$role, "site")) "Site" else "Cluster"
          )

          # One row per group combination, one column per indicator
          grouped_table <- function(groups) {
            keys <- unique(d[, groups, drop = FALSE])
            keys <- keys[do.call(order, unname(as.list(keys))), , drop = FALSE]
            drop <- c(if (".enum" %in% groups) "enum", if (".date" %in% groups) "date")
            rows <- lapply(seq_len(nrow(keys)), function(i) {
              mask <- rep(TRUE, nrow(d))
              for (g in groups) {
                k <- keys[[g]][i]
                mask <- mask & if (is.na(k)) is.na(d[[g]]) else (d[[g]] %in% k)
              }
              as.data.frame(metrics(d[mask, , drop = FALSE], drop), check.names = FALSE)
            })
            out <- do.call(rbind, rows)
            lab <- as.data.frame(
              lapply(keys[groups], function(v) if (inherits(v, "Date")) format(v) else as.character(v)),
              stringsAsFactors = FALSE
            )
            names(lab) <- unname(group_labels[groups])
            cbind(lab, out)
          }

          overall_table <- function() {
            m <- metrics(d)
            data.frame(
              Indicator = names(m),
              Value = vapply(m, function(v) if (is.na(v)) "-" else format(v, big.mark = ","), character(1)),
              stringsAsFactors = FALSE
            )
          }

          to_flextable <- function(tab) {
            ft <- flextable::flextable(tab)
            ft <- tryCatch(apply_phr_flextable_theme(ft), error = function(e) ft)
            if (!inherits(ft, "flextable")) ft <- flextable::flextable(tab)
            flextable::autofit(ft)
          }

          self$tables[["monitoring"]] <- list()
          store <- function(role, key, tab) {
            self$tables[["monitoring"]][[role]][[key]] <- to_flextable(tab)
          }

          # role -> grouping columns that prefix every table in that role
          roles <- list(overall = character(0))
          if (isTRUE(has$enum)) roles$enum_id <- ".enum"
          if (isTRUE(has$cluster)) roles$cluster <- ".cluster"

          for (role in names(roles)) {
            base <- roles[[role]]
            if (length(base) == 0) {
              store(role, "summary", overall_table())
            } else {
              store(role, "summary", grouped_table(base))
            }
            if (isTRUE(has$date)) {
              store(role, "summary_by_date", grouped_table(c(base, ".date")))
            }
            if (isTRUE(has$stratum)) {
              store(role, "summary_by_strata", grouped_table(c(base, ".stratum")))
            }
          }

          flag_cols <- grep("^flag_", names(df), value = TRUE)
          is_flagged <- function(v) {
            if (is.logical(v)) return(v)
            if (is.numeric(v)) return(v == 1)
            tolower(trimws(as.character(v))) %in% c("true", "yes", "1", "t", "y")
          }
          flag_df <- if (length(flag_cols)) {
            as.data.frame(lapply(df[flag_cols], is_flagged), check.names = FALSE)
          } else NULL

          # Long table: one row per flag (and per group), with n and % flagged
          flag_table <- function(base) {
            keys <- if (length(base)) {
              k <- unique(d[, base, drop = FALSE])
              k[do.call(order, unname(as.list(k))), , drop = FALSE]
            } else NULL
            n_grp <- if (is.null(keys)) 1L else nrow(keys)
            rows <- list()
            for (i in seq_len(n_grp)) {
              mask <- rep(TRUE, nrow(d))
              lab <- NULL
              if (!is.null(keys)) {
                for (g in base) {
                  k <- keys[[g]][i]
                  mask <- mask & if (is.na(k)) is.na(d[[g]]) else (d[[g]] %in% k)
                }
                lab <- as.data.frame(
                  lapply(keys[i, base, drop = FALSE], function(v) as.character(v)),
                  stringsAsFactors = FALSE
                )
                names(lab) <- unname(group_labels[base])
              }
              for (f in flag_cols) {
                v <- flag_df[[f]][mask]
                n_valid <- sum(!is.na(v))
                n_flag <- sum(v, na.rm = TRUE)
                row <- data.frame(
                  Flag = f,
                  `Number flagged` = as.integer(n_flag),
                  `Total` = as.integer(n_valid),
                  `Percent flagged (%)` = if (n_valid > 0) round(100 * n_flag / n_valid, 1) else NA_real_,
                  check.names = FALSE, stringsAsFactors = FALSE
                )
                rows[[length(rows) + 1L]] <- if (is.null(lab)) row else cbind(lab, row)
              }
            }
            do.call(rbind, rows)
          }

          if (length(flag_cols)) {
            for (role in names(roles)) {
              store(role, "flags", flag_table(roles[[role]]))
            }
          }

          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE, name = origin,
            message = private$..phr_txt("Monitoring report complete: {length(roles)} group(s) of tables.")
          )

          invisible(self)
        },
        on_error = "warn",
        origin = origin
      )
    },

    #' @description Add all data columns to the data analysis plan(s).
    #'
    #' For every field set returned by \code{pre_add_all_to_dap()}, this
    #' method lists all column names in the data and classifies them as:
    #' (1) already present in both the variable_map and the
    #' data_analysis_plan, (2) present in the variable_map but not the
    #' data_analysis_plan, or (3) present in neither. Columns in group (2)
    #' are added to the data_analysis_plan using their existing variable_map
    #' reference; columns in group (3) are first added to the variable_map as
    #' novel entries keyed by their column name and then added to the
    #' data_analysis_plan. The calculation type is best-guess estimated as
    #' "prop", "mean", "cat", or "select_multiple_cat" based on the column
    #' values. Character columns with more than 20 unique values that are not
    #' comma- or space-separated are skipped (likely metadata or uuid fields).
    #' If a valid stratum column is defined in the variable_map, each newly
    #' added row is replicated with the stratum column in the disaggregation
    #' field.
    #'
    #' @return Invisibly returns self.
    add_all_to_dap = function() {
      origin <- paste0(private$..dataset_name, "$add_all_to_dap")

      private$..phr_try(
        {

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = paste0(private$..dataset_name, "$add_all_to_dap"),
            message = private$..phr_txt("Starting add_all_to_dap for {private$..dataset_name}")
          )

          # Step 1: Retrieve parameter sets for add_all_to_dap
          result <- phrutils::phr_try_step(
            {
              private$..pre_add_all_to_dap()
            },
            step = private$..phr_txt("process add_all_to_dap sets."),
            hint = private$..phr_txt("check subclass specific sets for add_all_to_dap defined in pre_add_all_to_dap hook.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[pre_add_all_to_dap]"), display = TRUE, message = result$error)
            return(result)
          }

          sets <- result

          if (is.null(sets) || length(sets) == 0) {
            phrutils::phr_warning(
              origin,
              private$..phr_txt("..pre_add_all_to_dap() returned no field sets. Nothing to do.")
            )
            return(invisible(self))
          }

          # Step 2: Iterate and add variables to data analysis plan
          result <- phrutils::phr_try_step(
            {
              set_names <- names(sets) %||% rep("", length(sets))

              for (i in seq_along(sets)) {
                set_name <- if (nzchar(set_names[i])) {
                  set_names[i]
                } else {
                  paste0("set_", i)
                }
                private$..add_all_to_dap_single(sets[[i]], set_name, origin)
              }
            },
            step = private$..phr_txt("process add_all_to_dap sets."),
            hint = private$..phr_txt("check subclass specific sets for add_all_to_dap defined in pre_add_all_to_dap hook.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[add_sets]"), display = TRUE, message = result$error)
            return(result)
          }

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = origin,
            message = private$..phr_txt("Completing add_all_to_dap for {private$..dataset_name}")
          )

        },
        on_error = "warn",
        origin = origin,
        hint = private$..phr_txt("Check that pre_add_all_to_dap() returns valid field-name sets.")
      )

      invisible(self)
    },

    #' @description Run the data analysis plan(s) and store results in analysis_results
    #'
    #' Iterates over every input set returned by \code{pre_run_analysis()}.
    #' Each set's indicators are executed twice: once using the set's full
    #' survey design (weighted) and once using a simple unweighted design.
    #' For the default single \code{main} set both result sets are stored flat
    #' in \code{private$..analysis_results} as a named list with elements
    #' \code{survey_design} and \code{base} (unchanged behaviour). When
    #' multiple sets are defined, results are nested under each set's role
    #' name (e.g. \code{analysis_results$roster$survey_design}).
    #'
    #' After storing the results, \code{private$..post_run_analysis()} is called to
    #' allow subclasses to perform additional analysis steps.
    #'
    #' @return Invisibly returns self.
    run_analysis = function() {
      origin <- paste0(private$..dataset_name, "$run_analysis")

      private$..phr_try({

        private$..touch(
          log = TRUE,
          touch = FALSE,
          name = origin,
          message = paste0(origin, private$..phr_txt(". Running analysis plan for {private$..dataset_name}"))
        )

        # Step 1: Retrieve parameter sets for analysis
        result <- phrutils::phr_try_step(
          {
            private$..pre_run_analysis()
          },
          step =           private$..phr_txt("retrieving parameter sets from pre_run_analysis."),
          hint = private$..phr_txt("check subclass specific sets for run_analysis defined in pre_run_analysis hook.")
        )
        if (phrutils::phr_failed(result)) {
          private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[pre_run_analysis]"), display = TRUE, message = result$error)
          return(result)
        }

      sets <- result

      if (is.null(sets) || length(sets) == 0) {
        phrutils::phr_error(origin, private$..phr_txt("pre_run_analysis() returned no input sets."))
        return(invisible(self))
      }

      # Step 2: Run analysis for each parameter set
      result <- phrutils::phr_try_step(
        {
          set_names <- names(sets) %||% rep("", length(sets))
          nested <- !(length(sets) == 1 && identical(set_names, "main"))

          all_results <- list()

          for (i in seq_along(sets)) {
            set_role <- if (nzchar(set_names[i])) {
              set_names[i]
            } else {
              paste0("set_", i)
            }
            inputs <- private$..resolve_field_set(sets[[i]])
            set_results <- private$..run_analysis_for_set(
              inputs = inputs,
              set_role = set_role,
              nested = nested,
              origin = origin
            )
            if (!is.null(set_results)) {
              all_results[[set_role]] <- set_results
            }
          }

          private$..analysis_results <- if (nested) {
            all_results
          } else {
            all_results[[1]] %||% list(survey_design = NULL, base = NULL)
          }
        },
        step = private$..phr_txt("run analysis for each parameter set."),
        hint = private$..phr_txt("check subclass specific sets for run_analysis defined in pre_run_analysis hook.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[run_sets]"), display = TRUE, message = result$error)
        return(result)
      }

      # Step 3: Run post run analysis hook
      result <- phrutils::phr_try_step(
        {
          # Call the post-analysis hook so subclasses can perform additional steps.
          private$..post_run_analysis()
        },
        step = private$..phr_txt("run post run analysis hook."),
        hint = private$..phr_txt("check subclass specific post run analysis hook.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[post_run_analysis]"), display = TRUE, message = result$error)
        return(result)
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = paste0(origin, private$..phr_txt(". Analysis completed successfully for {private$..dataset_name}"))
      )

      })

      invisible(self)
    },

    # Diagnose Methods

    #' @description
    #' Diagnose issues in the quality schema against the current dataset.
    #'
    #' For every check defined in \code{private$..quality_schema}, this method
    #' verifies that (a) the required variables exist in \code{private$..data},
    #' (b) the statistical test function can be found, and (c) each
    #' threshold expression is syntactically valid. The results mirror the
    #' flat quality schema table and add a \code{status} column ("ok" or a
    #' description of the issue).  Results are stored in
    #' \code{private$..quality_issues_log}.
    #'
    #' @return A tibble (invisibly) with one row per quality check.
    quality_diagnose = function() {
      origin <- paste0(private$..dataset_name, "$quality_diagnose")

      private$..phr_try(
        {

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = origin,
            message = private$..phr_txt("Starting quality_diagnose for {private$..dataset_name}.")
          )

          # Step 1: Setup for quality diagnose
          result <- phrutils::phr_try_step(
            {
              private$..quality_diagnose_setup(
                origin = origin
              )
            },
            step = private$..phr_txt("Setup for quality diagnose"),
            hint = private$..phr_txt("Check the quality schema for issues.")
          )
          if (!is.data.frame(result) && phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[setup]"), display = TRUE, message = result$error)
            return(result)
          }

          if (is.data.frame(result) && nrow(result) == 0) {
            return(invisible(result))
          }

          schema <- result

          # Step 2: Rowwise checks against quality schema
          result <- phrutils::phr_try_step(
            {

              data_cols <- if (!is.null(private$..data)) {
                names(private$..data)
              } else {
                character(0)
              }

              rows <- list()

              for (check_name in unique(schema$check_name)) {

                rows[[length(rows) + 1]] <- private$..quality_diagnose_verify_schema(
                  check_name = check_name,
                  data_cols = data_cols
                )

              }

              rows

            },
            step = private$..phr_txt("Rowwise checks against quality schema"),
            hint = private$..phr_txt("Check the quality schema for issues.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[verify_schema]"), display = TRUE, message = result$error)
            return(result)
          }

          rows <- result

          result <- if (length(rows) > 0) {
            dplyr::bind_rows(rows)
          } else {
            tibble::tibble(
              check_group = character(),
              check_name = character(),
              check_label = character(),
              variables = character(),
              statistical_test = character(),
              test_params = character(),
              n_thresholds = integer(),
              variables_in_data = logical(),
              missing_variables = character(),
              function_available = logical(),
              thresholds_valid = logical(),
              status = character()
            )
          }

          private$..quality_issues_log <- result

          n_issues <- sum(result$status != "ok", na.rm = TRUE)

          private$..touch(
            log = TRUE,
            touch = TRUE,
            name = origin,
            message = private$..phr_txt("quality_diagnose complete: {nrow(result)} check(s) reviewed, {n_issues} issue(s) found for {private$..dataset_name}.")
          )

          invisible(result)
        },
        on_error = "warn",
        origin = origin
      )
    },

    #' @description
    #' Diagnose issues in the data analysis plan against the current dataset.
    #'
    #' For every indicator row in \code{self$data_analysis_plan$get("..log_df")}, this
    #' method verifies that the primary variable (\code{var_name}), the
    #' denominator variable (\code{denom_var}), and the disaggregation variable
    #' exist in the dataset (or survey design), and that the \code{calculation}
    #' type is valid. The results mirror the analysis plan tibble and add
    #' diagnostic columns. Results are stored in
    #' \code{private$..analysis_plan_issues_log}.
    #'
    #' @return A tibble (invisibly) with one row per analysis plan indicator.
    analysis_diagnose = function() {

      origin <- paste0(private$..dataset_name, "$analysis_diagnose")

      private$..phr_try(
        {

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = origin,
            message = private$..phr_txt("Starting analysis_diagnose for {private$..dataset_name}.")
          )

          # Step 1: Analysis diagnose setup
          result <- phrutils::phr_try_step(
            {
              setup <- private$..analysis_diagnose_setup(
                origin = origin
              )
            },
            step = private$..phr_txt("Setup for analysis diagnose"),
            hint = private$..phr_txt("Check the analysis schema for issues.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[setup]"), display = TRUE, message = result$error)
            return(result)
          }

          setup <- result

          if (!setup$proceed) {
            return(invisible(setup$empty_result))
          }

          empty_result <- setup$empty_result
          schema_df <- setup$schema_df
          available_vars <- setup$available_vars

          # Step 2: Rowwise checks against analysis schema
          result <- phrutils::phr_try_step(
            {
              rows <- lapply(
                seq_len(nrow(schema_df)),
                function(i) {

                  private$..analysis_diagnose_verify_schema(
                    row = schema_df[i, ],
                    available_vars = available_vars
                  )
                }
              )

              rows
            },
            step = private$..phr_txt("Rowwise checks against analysis schema"),
            hint = private$..phr_txt("Check the analysis schema for issues.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[verify_schema]"), display = TRUE, message = result$error)
            return(result)
          }

          rows <- result

          # Step 3: Set analysis plan issues log
          result <- phrutils::phr_try_step(
            {
              result <- dplyr::bind_rows(rows)
              self$set(field = "..analysis_plan_issues_log", value = result)
              result
            },
            step = private$..phr_txt("Store analysis diagnose results"),
            hint = private$..phr_txt("Check the analysis schema for issues.")
          )
          if (!is.data.frame(result) && phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[store_results]"), display = TRUE, message = result$error)
            return(result)
          }

          n_issues <- sum(result$status != "ok", na.rm = TRUE)

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = origin,
            message = private$..phr_txt("analysis_diagnose complete: {nrow(result)} indicator(s) reviewed, {n_issues} issue(s) found for {private$..dataset_name}.")
          )
          invisible(result)
        },
        on_error = "warn",
        origin = origin
      )
    },

    #' @description
    #' Diagnose issues in the unified outputs schema against the current dataset.
    #'
    #' For every output defined in \code{private$..outputs_schema}, this method checks
    #' that (a) the output function exists, (b) any \code{variables} listed exist
    #' in the data or survey design, and (c) required schema fields
    #' (\code{output_title}, \code{output_func_name}, \code{output_type}) are
    #' non-empty. The results mirror the outputs schema table and add a
    #' \code{status} column. Results are stored in \code{private$..outputs_issues_log}.
    #'
    #' @return A tibble (invisibly) with one row per output definition.
    outputs_diagnose = function() {
      origin <- paste0(private$..dataset_name, "$outputs_diagnose")

      private$..phr_try(
        {

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = origin,
            message = private$..phr_txt("Starting outputs_diagnose for {private$..dataset_name}.")
          )

          # Step 1: Setup steps for outputs diagnose
          setup <- phrutils::phr_try_step(
            {
              private$..outputs_diagnose_setup()
            },
            step =             private$..phr_txt("Setup outputs diagnose"),
            hint = private$..phr_txt(
              "Check outputs schema availability."
            )
          )
          if (phrutils::phr_failed(setup)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[setup]"), display = TRUE, message = setup$error)
            return(setup)
          }

          if (!setup$proceed) {
            return(invisible(setup$empty_result))
          }

          empty_result <- setup$empty_result

          data_cols <- if (!is.null(private$..survey_design)) {
            names(private$..survey_design$variables)
          } else if (!is.null(private$..data)) {
            names(private$..data)
          } else {
            character(0)
          }

          # Step 2: Check output schema rows
          rows <- phrutils::phr_try_step(
            {
              rows <- list()

              for (i in seq_len(nrow(private$..outputs_schema))) {

                rows[[length(rows) + 1]] <-
                  private$..outputs_diagnose_verify_schema(
                    i = i,
                    data_cols = data_cols
                  )
              }

              rows
            },
            step =             private$..phr_txt("Check output schema rows"),
            hint = private$..phr_txt(
              "Check outputs schema content."
            )
          )
          if (!is.data.frame(rows) && phrutils::phr_failed(rows)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[verify_schema]"), display = TRUE, message = rows$error)
            return(rows)
          }

          # Step 3: Set output log issues
          result <- phrutils::phr_try_step(
            {
              result <- if (length(rows) > 0) {
                dplyr::bind_rows(rows)
              } else {
                empty_result
              }

              self$set(field = "..outputs_issues_log", value = result)
              result
            },
            step =             private$..phr_txt("Store outputs diagnose results"),
            hint = private$..phr_txt("Check outputs schema content.")
          )
          if (!is.data.frame(result) && phrutils::phr_failed(result)) {
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[store_results]"), display = TRUE, message = result$error)
            return(result)
          }

          n_issues <- sum(result$status != "ok", na.rm = TRUE)

          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = origin,
            message = private$..phr_txt("outputs_diagnose complete: {nrow(result)} output(s) reviewed, {n_issues} issue(s) found for {private$..dataset_name}.")
          )

          invisible(result)
        },
        on_error = "warn",
        origin = origin
      )
    }

  ),

  # Private helpers

  private = list(

    # Core fields (shared)
    ..data = NULL,
    ..parent_data_object = NULL,
    ..dataset_name = NULL,
    ..data_stage_name = NULL,
    ..data_hash = NULL,
    ..variable_map = NULL,
    ..value_map = NULL,
    ..variable_label = NULL,
    ..value_label = NULL,

    # Analysis-specific fields
    ..data_analysis_plan = NULL,
    ..survey_design = NULL,
    ..base_survey_design = NULL,
    ..analysis_results = NULL, # Quantitative analysis results
    ..analysis_schema = NULL,

    # Quality-specific fields
    ..quality_schema = NULL,
    ..plausibility_results = NULL, # Quality check results
    ..overall_score = NULL,

    # Unified outputs schema
    ..outputs_schema = NULL,

    # Diagnostic logs
    ..quality_issues_log = NULL,
    ..analysis_plan_issues_log = NULL,
    ..outputs_issues_log = NULL,

    # @field ..default_quality_schema_filename Default file name for variable schema xlsx file
    # Should be a two element character vector with the folder and filename.
    # @keywords internal
    ..default_quality_schema_filename = c(
      "resources",
      "quality_schema_data_household_template.xlsx"
    ),

    # @field ..default_outputs_schema_filename Default file name for dependency schema xlsx file
    # Should be a two element character vector with the folder and filename.
    # @keywords internal
    ..default_outputs_schema_filename = c(
      "resources",
      "outputs_schema_data_household_template.xlsx"
    ),

    # @field ..default_analysis_schema_filename Named list of presentation-ready value labels
    #  for categorical variables (populated by ..map_schema_labels()).
    # @keywords internal
    ..default_analysis_schema_filename = c(
      "resources",
      "analysis_schema_data_household_template.xlsx"
    ),

    # Accepted values for the output_type and dataset_type columns.
    ..outputs_schema_valid_output_types = c("visualization", "table"),
    ..outputs_schema_valid_dataset_types = c("base", "survey_design"),

    # Additional Accessible Fields Hook
    #
    # @description
    # Returns subclass-specific fields accessible via `get()`.
    #
    # @return Character vector of field names.
    ..additional_get_fields = function() {
      c(
        super$..additional_get_fields(),
        "..data",
        "..parent_data_object",
        "..dataset_name",
        "..data_stage_name",
        "..data_hash",
        "..variable_map",
        "..value_map",
        "..variable_label",
        "..value_label",
        "..data_analysis_plan",
        "..survey_design",
        "..base_survey_design",
        "..analysis_results",
        "..analysis_schema",
        "..quality_schema",
        "..plausibility_results",
        "..overall_score",
        "..outputs_schema",
        "..quality_issues_log",
        "..analysis_plan_issues_log",
        "..outputs_issues_log"
      )
    },

    # Additional Accessible Fields Hook
    #
    # @description
    # Returns subclass-specific fields accessible via `get()`.
    #
    # @return Character vector of field names.
    ..additional_call_fields = function() {
      c(
        super$..additional_call_fields(),
        "summary",
        "run_quality_checks",
        "run_outputs",
        "generate_monitoring_report",
        "add_all_to_dap",
        "run_analysis",
        "quality_diagnose",
        "analysis_diagnose",
        "outputs_diagnose"
      )
    },

    # Additional Settable Fields Hook
    #
    # @description
    # Returns subclass-specific fields that may be modified via `set()`.
    #
    # @return Character vector of field names.
    ..additional_set_fields = function() {
      c(
        super$..additional_set_fields(),
        "..data",
        "..parent_data_object",
        "..dataset_name",
        "..data_stage_name",
        "..data_hash",
        "..variable_map",
        "..value_map",
        "..variable_label",
        "..value_label",
        "..data_analysis_plan",
        "..survey_design",
        "..base_survey_design",
        "..analysis_results",
        "..analysis_schema",
        "..quality_schema",
        "..plausibility_results",
        "..overall_score",
        "..outputs_schema",
        "..quality_issues_log",
        "..analysis_plan_issues_log",
        "..outputs_issues_log"
      )
    },


    # Load, validate, and assign a default schema.
    #
    # Internal helper used during object initialization to load a schema
    # definition from an Excel file, validate its structure against a set of
    # required columns, and store the result in the specified active binding or
    # field. If the schema cannot be loaded or fails validation, an empty tibble
    # containing the required columns is created and stored instead.
    #
    # Validation is performed using `private$..validate_table_schema()`. Any
    # errors encountered during loading or validation are captured and reported
    # through `phrutils::phr_warning()`.
    #
    # @param filename A list or character vector of arguments passed to
    #   [system.file()] identifying the schema file to load from the package
    #   resources.
    # @param target_field A character string giving the name of the field or
    #   active binding where the validated schema should be stored via
    #   `self$set()`.
    # @param required_cols A character vector of column names required for the
    #   schema to be considered valid.
    # @param schema_name A character string identifying the schema type (e.g.
    #   `"quality"`, `"analysis"`, `"outputs"`). Used to construct warning and
    #   logging origins.
    # @param dataset_name Optional character string identifying the dataset type.
    #   When supplied, it is prefixed to warning and initialization origins.
    #
    # @return Invisibly updates the specified field on the object. No value is
    #   returned.
    #
    # @details
    # If validation fails, an empty tibble is generated with one zero-length
    # character column for each value in `required_cols`. This ensures downstream
    # code always receives a valid schema object with the expected structure.
    ..load_default_schema = function(
    filename,
    target_field,
    required_cols,
    schema_name,
    dataset_name = NULL
    ) {

      private$..phr_try(
        {

          df_schema <- tryCatch(
            readxl::read_xlsx(phr_resource_path(filename)),
            error = function(e) {

              phrutils::phr_warning(
                origin = paste0(
                  "DataAnalytics$default_",
                  schema_name,
                  "_schema"
                ),
                message = private$..phr_txt("Failed to read {paste(filename, collapse = '/')}: {e$message}")
              )

              private$..touch(
                log = TRUE,
                touch = FALSE,
                name = paste0("DataAnalytics$load_default_schema[", schema_name, "]"),
                display = TRUE,
                message = private$..phr_txt("Failed to read {paste(filename, collapse = '/')}: {e$message}")
              )

              return(NULL)
            }
          )

          # Header-only templates are valid (just empty); validation aborts on
          # zero-row data frames, so check required columns directly for them.
          schema_ok <- if (
            is.data.frame(df_schema) &&
              nrow(df_schema) == 0 &&
              all(required_cols %in% names(df_schema))
          ) {
            TRUE
          } else {
            # ..validate_table_schema aborts on failure; never let that skip
            # storing the fallback schema below.
            tryCatch(
              isTRUE(
                private$..validate_table_schema(
                  df_schema,
                  required_cols = required_cols,
                  origin = paste0(
                    "DataAnalytics$validate_",
                    schema_name,
                    "_schema"
                  )
                )
              ),
              error = function(e) FALSE
            )
          }

          if (schema_ok) {

            self$set(
              field = target_field,
              value = df_schema
            )

          } else {

            empty_schema <- tibble::as_tibble(
              stats::setNames(
                replicate(
                  length(required_cols),
                  character(0),
                  simplify = FALSE
                ),
                required_cols
              )
            )

            self$set(
              field = target_field,
              value = empty_schema
            )

            if (is.null(df_schema)) {
              msg <- paste0(
                private$..phr_txt("The loaded "),
                schema_name,
                private$..phr_txt(" schema was or coerced to NULL. "),
                private$..phr_txt("A blank valid dataframe was stored instead.")
              )
            } else {
              msg <- paste0(
                private$..phr_txt("The loaded "),
                schema_name,
                private$..phr_txt(" schema did not have the correct required columns. "),
                private$..phr_txt("A blank valid dataframe was stored instead.")
              )
            }

            private$..touch(
              log = TRUE,
              touch = FALSE,
              name = paste0("DataAnalytics$load_default_schema[", schema_name, "]"),
              message = msg
            )

            phrutils::phr_warning(
              message = msg,
              origin = paste0(
                dataset_name,
                "DataAnalytics$loading_",
                schema_name,
                "_schema"
              ),
              hint = paste0(
                private$..phr_txt("Check required columns or format of the "),
                schema_name,
                private$..phr_txt(" schema input file.")
              )
            )
          }

        },
        on_error = "warn",
        origin = paste0(
          dataset_name,
          "DataAnalytics$initialize_",
          schema_name,
          "_schema"
        )
      )
    },

    # Initialize Quality Fields
    #
    # @description
    # Initializes object fields during construction.
    #
    # @param parent_data_object Parent data object.
    # @param dataset_name Dataset name.
    # @param data_stage_name Data stage name.
    # @param data_hash Data hash.
    # @param variable_map Variable mapping list.
    # @param value_map Value mapping list.
    # @param variable_label Variable label list.
    # @param value_label Value label list.
    # @param data Optional dataframe.
    # @param origin Origin string for validation messages.
    #
    # @return NULL. Called for side effects.
    ..initialize_set_fields = function(
    parent_data_object,
    dataset_name,
    data_stage_name,
    data_hash,
    variable_map,
    value_map,
    variable_label,
    value_label,
    data = NULL,
    origin = NULL
    ) {

      self$set(field = "..parent_data_object", value = parent_data_object)
      self$set(field = "..dataset_name", value = dataset_name)
      self$set(field = "..data_stage_name", value = data_stage_name)
      self$set(field = "..data_hash", value = data_hash)

      self$set(field = "..variable_map", value = variable_map %||% list())
      self$set(field = "..value_map", value = value_map %||% list())
      self$set(field = "..variable_label", value = variable_label %||% list())
      self$set(field = "..value_label", value = value_label %||% list())

      self$visualizations <- list()
      self$tables <- list()

      # --- Quality-specific initialization
      if (!is.null(data)) {
        phrutils::phr_validate_dataframe(
          data,
          origin = origin,
          soft = FALSE
        )

        self$set(field = "..data", value = data)
      }

      self$set(field = "..plausibility_results", value = list())
      self$set(field = "..overall_score", value = NA_real_)

      self$set(field = "..quality_issues_log", value = tibble::tibble())
      self$set(field = "..analysis_plan_issues_log", value = tibble::tibble())
      self$set(field = "..outputs_issues_log", value = tibble::tibble())

      invisible(NULL)
    },

    # Initialize Default Schemas
    #
    # @description
    # Loads the default quality, analysis, and outputs schemas into
    # their corresponding private fields.
    #
    # @return Invisibly returns TRUE.
    ..initialize_load_schemas = function() {

      # Loading quality schema
      private$..load_default_schema(
        filename = private$..default_quality_schema_filename,
        target_field = "..quality_schema",
        required_cols = c(
          "check_group",
          "check_name",
          "check_label",
          "variables",
          "statistical_test",
          "threshold_expression",
          "penalty_score",
          "test_params"
        ),
        schema_name = "quality",
        dataset_name = private$..dataset_name
      )

      # Loading analysis schema
      private$..load_default_schema(
        filename = private$..default_analysis_schema_filename,
        target_field = "..analysis_schema",
        required_cols = c(
          "indicator_name",
          "calculation",
          "var_name",
          "denom_var",
          "disaggregation",
          "multiplier",
          "indicator_unit"
        ),
        schema_name = "analysis",
        dataset_name = private$..dataset_name
      )

      # Loading outputs schema
      private$..load_default_schema(
        filename = private$..default_outputs_schema_filename,
        target_field = "..outputs_schema",
        required_cols = c(
          "output_title",
          "output_name",
          "output_subtitle",
          "variables",
          "disaggregation",
          "output_func_name",
          "test_params",
          "output_type",
          "outputs_group",
          "outputs_per_group",
          "dataset_type",
          "output_title_english",
          "output_title_french",
          "output_title_arabic"
        ),
        schema_name = "outputs",
        dataset_name = private$..dataset_name
      )

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = paste0(private$..dataset_name, "$initialize[load_schemas]"),
        message = private$..phr_txt(
          "Loaded default schemas for {private$..dataset_name}: {NROW(private$..quality_schema)} quality check(s), {NROW(private$..analysis_schema)} analysis indicator(s), {NROW(private$..outputs_schema)} output(s)."
        )
      )

      invisible(TRUE)
    },

    # Initialize Data Analysis Plan
    #
    # @description
    # Initializes and populates the data analysis plan log. If a DAP
    # data frame is provided, it is used directly. Otherwise, an empty
    # log is created and optionally populated from the analysis schema.
    #
    # @param dap Optional data analysis plan data frame.
    #
    # @return Invisibly returns the data analysis plan object.
    ..initialize_populate_dap = function(dap = NULL) {

      if (!is.null(dap)) {

        private$..data_analysis_plan <- QuantDataAnalysisPlanLog$new(
          log_df   = dap,
          log_name = paste0(private$..dataset_name, "-Quant Data Analysis Plan")
        )

      } else {

        private$..data_analysis_plan <- QuantDataAnalysisPlanLog$new(
          log_df   = NULL,
          log_name = paste0(private$..dataset_name, "-Quant Data Analysis Plan")
        )

        if (!is.null(private$..survey_design) || !is.null(private$..data)) {

          result <- private$..build_dap_from_schema(
            analysis_schema = private$..analysis_schema,
            variable_map    = private$..variable_map %||% list(),
            available_vars  = names(private$..data),
            dataset_label   = "data"
          )

          private$..data_analysis_plan$set(
            field = "..log_df",
            value = result$dap_df
          )

        }
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = paste0(private$..dataset_name, "$initialize[populate_dap]"),
        message = private$..phr_txt(
          "Populated data analysis plan for {private$..dataset_name} with {nrow(private$..data_analysis_plan$get(field = '..log_df') %||% data.frame())} indicator row(s)."
        )
      )

      invisible(private$..data_analysis_plan)
    },

    # Process Quality Check Input Sets
    #
    # @description
    # Resolves quality check input sets and runs quality checks for each set,
    # aggregating both per-set and combined results.
    #
    # @param sets List of quality check input sets.
    #
    # @return A list containing `all_results`, `combined_results`, and `nested`.
    ..run_quality_checks_process_sets = function(sets) {

      set_names <- names(sets) %||% rep("", length(sets))

      nested <- !(
        length(sets) == 1 &&
          identical(set_names, "main")
      )

      all_results <- list()
      combined_results <- list()

      for (i in seq_along(sets)) {

        set_role <- if (nzchar(set_names[i])) {
          set_names[i]
        } else {
          paste0("set_", i)
        }

        inputs <- private$..resolve_field_set(
          sets[[i]]
        )

        results <- private$..run_quality_checks_for_set(
          inputs = inputs,
          set_role = set_role,
          nested = nested
        )

        all_results[[set_role]] <- results %||% list()

        combined_results <- c(
          combined_results,
          results %||% list()
        )

      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = paste0(private$..dataset_name, "$run_quality_checks[process_sets]"),
        message = private$..phr_txt(
          "Processed {length(sets)} quality check set(s); {length(combined_results)} result(s) generated."
        )
      )

      list(
        nested = nested,
        all_results = all_results,
        combined_results = combined_results
      )

    },

    # @description Pre-hook providing the input sets used by \code{run_quality_checks()}.
    #
    # The default implementation returns a single set (named \code{main})
    # pointing at the core \code{data}, \code{quality_schema},
    # \code{base_survey_design}, \code{survey_design} and \code{variable_map}
    # fields. Subclasses that hold multiple datasets or quality schemas can
    # override this method to return one entry per dataset/schema. Each entry
    # must be a named list whose elements give the names of the public fields
    # holding the respective inputs.
    #
    # When more than one set is returned (or the single set is not named
    # \code{main}), quality results are stored under the set's role name in
    # \code{plausibility_results} and penalty tables under
    # \code{tables[[role]][["plausibility"]]}.
    #
    # @return A named list of field sets.
    ..pre_run_quality_checks = function() {
      list(
        main = list(
          data = "..data",
          quality_schema = "..quality_schema",
          base_survey_design = "..base_survey_design",
          survey_design = "..survey_design",
          variable_map = "..variable_map"
        )
      )
    },

    # Setup Quality Diagnosis
    #
    # @description
    # Validates that a quality schema is available before running
    # quality diagnosis and initializes an empty issues log if not.
    #
    # @param origin Origin string used for logging.
    #
    # @return Quality schema if available; otherwise an empty tibble.
    ..quality_diagnose_setup = function(origin) {

      if (
        is.null(private$..quality_schema) ||
        !is.data.frame(private$..quality_schema) ||
        nrow(private$..quality_schema) == 0
      ) {

        phrutils::phr_warning(
          message = private$..phr_txt(
            "No quality_schema defined. Cannot diagnose."
          ),
          origin = origin
        )

        empty <- tibble::tibble(
          check_group = character(),
          check_name = character(),
          check_label = character(),
          variables = character(),
          statistical_test = character(),
          test_params = character(),
          n_thresholds = integer(),
          variables_in_data = logical(),
          missing_variables = character(),
          function_available = logical(),
          thresholds_valid = logical(),
          status = character()
        )

        private$..quality_issues_log <- empty

        return(empty)
      }

      private$..quality_schema

    },

    # Verify Quality Schema Check
    #
    # @description
    # Validates a single quality check definition and returns a
    # diagnostic summary row.
    #
    # @param check_name Name of the quality check.
    # @param data_cols Character vector of dataset column names.
    #
    # @return A one-row tibble containing diagnostic information.
    ..quality_diagnose_verify_schema = function(
    check_name,
    data_cols
    ) {



      rows <- private$..quality_schema[
        private$..quality_schema$check_name %in% check_name,
        ,
        drop = FALSE
      ]

      first_val <- function(col) {
        if (!col %in% names(rows) || nrow(rows) == 0) {
          return(NA_character_)
        }
        v <- rows[[col]][!is.na(rows[[col]])]
        if (length(v) == 0) NA_character_ else as.character(v[[1]])
      }

      # --- basic fields
      check_group <- first_val("check_group")
      check_label <- first_val("check_label")
      statistical_test <- first_val("statistical_test")
      variables <- private$..outputs_parse_list_field(first_val("variables")) %||%
        character(0)
      test_params_str <- first_val("test_params")
      thresholds <- if ("threshold_expression" %in% names(rows)) {
        lapply(
          rows$threshold_expression[
            !is.na(rows$threshold_expression) &
              nzchar(as.character(rows$threshold_expression))
          ],
          function(e) list(threshold_expression = as.character(e))
        )
      } else {
        list()
      }

      # --- 1. variables present in data
      literal_vars <- variables[!grepl("^@", variables)]

      mapped_vars <- private$..translate_canonical_to_actual_vars(
        literal_vars
      )

      missing_vars <- setdiff(
        mapped_vars,
        data_cols
      )

      vars_in_data <- length(missing_vars) == 0

      # --- 2. test function available
      func_available <- FALSE

      if (!is.na(statistical_test) && nzchar(statistical_test)) {

        func_name <- paste0(
          "quality_test_",
          statistical_test
        )

        if (requireNamespace("phr", quietly = TRUE)) {

          tryCatch(
            {
              ns <- asNamespace("phr")

              func_available <- exists(
                func_name,
                envir = ns,
                mode = "function",
                inherits = FALSE
              )
            },
            error = function(e) {}
          )

        }

        if (!func_available) {

          tryCatch(
            {
              func_available <- exists(
                func_name,
                mode = "function",
                inherits = TRUE
              )
            },
            error = function(e) {}
          )

        }
      }

      # --- 3. threshold expressions parseable
      thresholds_valid <- TRUE

      if (length(thresholds) > 0) {

        for (thr in thresholds) {

          expr_str <- thr$threshold_expression %||% thr$expression

          if (
            !is.null(expr_str) &&
            !is.na(expr_str) &&
            nzchar(expr_str)
          ) {

            parsed <- tryCatch(
              parse(text = expr_str),
              error = function(e) NULL
            )

            if (is.null(parsed)) {
              thresholds_valid <- FALSE
              break
            }

          }
        }
      }

      # --- build status string
      issues <- character(0)

      if (!vars_in_data) {

        issues <- c(
          issues,
          paste0(
            private$..phr_txt("missing variables: "),
            paste(missing_vars, collapse = ", ")
          )
        )

      }

      if (!func_available) {

        issues <- c(
          issues,
          paste0(
            private$..phr_txt("function not found: "),
            "quality_test_",
            statistical_test %||% "NA"
          )
        )

      }

      if (!thresholds_valid) {

        issues <- c(
          issues,
          private$..phr_txt(
            "invalid threshold expression(s)"
          )
        )

      }

      status <- if (length(issues) == 0) {
        "ok"
      } else {
        paste(issues, collapse = "; ")
      }

      tibble::tibble(
        check_group = check_group,
        check_name = check_name,
        check_label = check_label,
        variables = paste(
          variables,
          collapse = ", "
        ),
        statistical_test = statistical_test %||% NA_character_,
        test_params = test_params_str,
        n_thresholds = length(thresholds),
        variables_in_data = vars_in_data,
        missing_variables = if (length(missing_vars) > 0) {
          paste(missing_vars, collapse = ", ")
        } else {
          NA_character_
        },
        function_available = func_available,
        thresholds_valid = thresholds_valid,
        status = status
      )

    },

    # Setup Analysis Diagnosis
    #
    # @description
    # Initializes analysis diagnosis objects and validates that an
    # analysis schema is available.
    #
    # @param origin Character string used for logging.
    #
    # @return A list containing `empty_result`, `schema_df`, and
    # `available_vars`.
    ..analysis_diagnose_setup = function(origin) {

      empty_result <- tibble::tibble(
        indicator_name = character(),
        calculation = character(),
        var_name = character(),
        denom_var = character(),
        disaggregation = character(),
        multiplier = numeric(),
        indicator_unit = character(),
        var_name_in_data = logical(),
        denom_var_in_data = logical(),
        disaggregation_in_data = logical(),
        calculation_valid = logical(),
        status = character()
      )

      schema_df <- if (!is.null(private$..analysis_schema)) {
        private$..analysis_schema
      } else {
        NULL
      }

      if (is.null(schema_df) || nrow(schema_df) == 0) {

        phrutils::phr_warning(
          message = private$..phr_txt(
            "No analysis schema defined. Cannot diagnose."
          ),
          origin = origin
        )

        private$..analysis_plan_issues_log <- empty_result

        return(list(
          empty_result = empty_result,
          schema_df = NULL,
          available_vars = character(0),
          proceed = FALSE
        ))

      }

      available_vars <- if (!is.null(private$..survey_design)) {

        names(private$..survey_design$variables)

      } else if (!is.null(private$..data)) {

        names(private$..data)

      } else {

        character(0)

      }

      list(
        empty_result = empty_result,
        schema_df = schema_df,
        available_vars = available_vars,
        proceed = TRUE
      )

    },

    # Verify Analysis Schema Row
    #
    # @description
    # Validates a single analysis schema row against available variables
    # and allowed calculation types.
    #
    # @param row Single-row analysis schema data frame.
    # @param available_vars Character vector of available dataset variables.
    #
    # @return A one-row tibble containing diagnostic results.
    ..analysis_diagnose_verify_schema = function(
    row,
    available_vars
    ) {

      valid_calcs <- c(
        "prop",
        "mean",
        "median",
        "ratio",
        "cat",
        "categorical",
        "select_multiple_cat"
      )

      # Helper: resolve a canonical name through variable_map and check availability
      resolve_var <- function(val) {

        v <- val %||% NA_character_

        if (is.na(v) || !nzchar(v)) {
          return(v)
        }

        resolved <- private$..translate_canonical_to_actual_vars(v)

        if (length(resolved) > 0) {
          resolved[[1]]
        } else {
          v
        }

      }

      # Helper: an optional variable field is ok if blank/NA,
      # or if the column exists in data
      optional_var_ok <- function(val) {

        v <- val %||% NA_character_

        is.na(v) ||
          !nzchar(v) ||
          resolve_var(v) %in% available_vars

      }

      resolved_var_name <- resolve_var(row$var_name)

      var_name_ok <- !is.na(row$var_name) &&
        nzchar(row$var_name) &&
        resolved_var_name %in% available_vars

      denom_ok <- optional_var_ok(row$denom_var)

      disagg_ok <- optional_var_ok(row$disaggregation)

      calc_valid <- !is.na(row$calculation) &&
        row$calculation %in% valid_calcs

      issues <- character(0)

      if (!var_name_ok) {
        issues <- c(
          issues,
          paste0(
            "var_name '",
            row$var_name,
            private$..phr_txt("' not found in data")
          )
        )
      }

      if (!denom_ok) {
        issues <- c(
          issues,
          paste0(
            "denom_var '",
            row$denom_var,
            private$..phr_txt("' not found in data")
          )
        )
      }

      if (!disagg_ok) {
        issues <- c(
          issues,
          paste0(
            private$..phr_txt("disaggregation '"),
            row$disaggregation,
            private$..phr_txt("' not found in data")
          )
        )
      }

      if (!calc_valid) {
        issues <- c(
          issues,
          paste0(
            private$..phr_txt("invalid calculation '"),
            row$calculation %||% "NA",
            "'"
          )
        )
      }

      status <- if (length(issues) == 0) {
        "ok"
      } else {
        paste(issues, collapse = "; ")
      }

      tibble::tibble(
        indicator_name = row$indicator_name %||% NA_character_,
        calculation = row$calculation %||% NA_character_,
        var_name = row$var_name %||% NA_character_,
        denom_var = row$denom_var %||% NA_character_,
        disaggregation = row$disaggregation %||% NA_character_,
        multiplier = as.numeric(row$multiplier %||% NA),
        indicator_unit = row$indicator_unit %||% NA_character_,
        var_name_in_data = var_name_ok,
        denom_var_in_data = denom_ok,
        disaggregation_in_data = disagg_ok,
        calculation_valid = calc_valid,
        status = status
      )
    },

    # Setup Outputs Diagnosis
    #
    # @description
    # Initializes outputs diagnosis objects and validates that an
    # outputs schema is available.
    #
    # @param origin Character string used for logging.
    # @param schema_name Character string used in warning messages.
    #
    # @return A list containing `empty_result` and a `proceed` flag.
    ..outputs_diagnose_setup = function() {

      empty_result <- tibble::tibble(
        output_title = character(),
        output_name = character(),
        output_func_name = character(),
        output_type = character(),
        variables = character(),
        test_params = character(),
        outputs_group = character(),
        function_available = logical(),
        variables_in_data = logical(),
        missing_variables = character(),
        required_fields_ok = logical(),
        status = character()
      )

      if (
        is.null(private$..outputs_schema) ||
        nrow(private$..outputs_schema) == 0
      ) {

        phrutils::phr_warning(
          message = private$..phr_txt(
            "No outputs schema defined. Cannot diagnose."
          ),
          origin = paste0(private$..dataset_name, "$..outputs_diagnose_setup")
        )

        private$..outputs_issues_log <- empty_result

        return(list(
          empty_result = empty_result,
          proceed = FALSE
        ))

      }

      list(
        empty_result = empty_result,
        proceed = TRUE
      )

    },

    # Verify Outputs Schema Row
    #
    # @description
    # Validates a single outputs schema row and returns a diagnostic
    # summary row.
    #
    # @param i Row index in the outputs schema.
    # @param data_cols Character vector of dataset column names.
    #
    # @return A one-row tibble containing diagnostic results.
    ..outputs_diagnose_verify_schema = function(
    i,
    data_cols
    ) {

      # Read a schema cell, returning NA_character_ when absent or empty.
      cell <- function(col, i) {

        if (!col %in% names(private$..outputs_schema)) {
          return(NA_character_)
        }

        value <- private$..outputs_schema[[col]][[i]]

        if (
          is.null(value) ||
          length(value) != 1 ||
          is.na(value)
        ) {
          return(NA_character_)
        }

        value <- as.character(value)

        if (!nzchar(value)) {
          NA_character_
        } else {
          value
        }

      }

      out_name <- cell("output_title", i)
      func_name <- cell("output_func_name", i)
      output_type <- cell("output_type", i)
      output_name <- cell("output_name", i)
      outputs_group <- cell("outputs_group", i)
      test_params <- cell("test_params", i)

      variables <- private$..outputs_parse_list_field(
        cell("variables", i)
      ) %||% character(0)

      # --- 1. required fields present
      req_ok <- !is.na(func_name) &&
        !is.na(output_type)

      # --- 2. function available
      func_available <- FALSE

      if (req_ok) {

        if (requireNamespace("phr", quietly = TRUE)) {

          tryCatch(
            {
              ns <- asNamespace("phr")

              func_available <- exists(
                func_name,
                envir = ns,
                mode = "function",
                inherits = FALSE
              )
            },
            error = function(e) {}
          )

        }

        if (!func_available) {

          tryCatch(
            {
              func_available <- exists(
                func_name,
                mode = "function",
                inherits = TRUE
              )
            },
            error = function(e) {}
          )

        }

      }

      # --- 3. variables present in data
      # Skip @variable_map and @value_map refs;
      # resolve canonical names via variable_map

      literal_vars <- variables[
        !grepl("^@", variables)
      ]

      resolved_vars <- private$..translate_canonical_to_actual_vars(
        literal_vars
      )

      missing_vars <- setdiff(
        resolved_vars,
        data_cols
      )

      vars_in_data <- length(missing_vars) == 0

      # --- build status

      issues <- character(0)

      if (!req_ok) {
        issues <- c(
          issues,
          "missing required fields (output_func_name or output_type)"
        )
      }

      if (!func_available && req_ok) {
        issues <- c(
          issues,
          paste0(
            "function '",
            func_name,
            "' not found"
          )
        )
      }

      if (!vars_in_data) {
        issues <- c(
          issues,
          paste0(
            "missing variables: ",
            paste(missing_vars, collapse = ", ")
          )
        )
      }

      status <- if (length(issues) == 0) {
        "ok"
      } else {
        paste(issues, collapse = "; ")
      }

      tibble::tibble(
        output_title = out_name,
        output_name = output_name,
        output_func_name = func_name,
        output_type = output_type,
        variables = if (length(variables) > 0) {
          paste(variables, collapse = ", ")
        } else {
          NA_character_
        },
        test_params = test_params,
        outputs_group = outputs_group,
        function_available = func_available,
        variables_in_data = vars_in_data,
        missing_variables = if (length(missing_vars) > 0) {
          paste(missing_vars, collapse = ", ")
        } else {
          NA_character_
        },
        required_fields_ok = req_ok,
        status = status
      )

    },

    # Run all outputs for a single resolved input set.
    #
    # Contains the per-output logic used by \code{run_outputs()}: resolves the
    # first positional argument from \code{dataset_type}, resolves
    # \code{test_params} references, calls the output function, and stores
    # results in \code{self$visualizations} / \code{self$tables} (nested under
    # \code{set_role} when \code{nested} is TRUE).
    #
    # The outputs schema is a data frame and is iterated row by row; the
    # comma-separated \code{variables} / \code{disaggregation} cells and the
    # \code{test_params} cell are parsed per row.
    #
    # @param inputs Named list of resolved inputs: data, outputs_schema,
    #   base_survey_design, survey_design and variable_map.
    # @param set_role Character role name for this input set.
    # @param nested Logical; TRUE when results are stored under set_role.
    # @param language Character language for auto-generated titles.
    # @return Invisibly returns NULL.
    ..run_outputs_for_set = function(
    inputs,
    set_role,
    nested,
    language = "english"
    ) {
      outputs_schema <- inputs$outputs_schema

      if (is.null(outputs_schema) || nrow(outputs_schema) == 0) {
        phrutils::phr_warning(
          message = private$..phr_txt(
            "No outputs defined in outputs schema for '{set_role}'. Skipping."
          ),
          origin = private$..dataset_name
        )
        return(invisible(NULL))
      }

      base_design <- inputs$base_survey_design
      if (is.null(base_design) && !is.null(inputs$data)) {
        base_design <- private$..phr_try(
          srvyr::as_survey_design(.data = inputs$data, ids = 1),
          on_error = "warn",
          origin = paste0(private$..dataset_name, "$run_outputs"),
          hint = paste0(
            private$..phr_txt("Could not create base (unweighted) survey design for '"),
            set_role,
            "'."
          )
        )
      }
      weighted_design <- inputs$survey_design

      vm <- inputs$variable_map %||% private$..variable_map %||% list()
      value_map_set <- inputs$value_map %||% private$..value_map %||% list()
      variable_label_set <- inputs$variable_label %||%
        private$..variable_label %||% list()
      value_label_set <- inputs$value_label %||% private$..value_label %||% list()

      # Resolve the plausibility results for this set (used by @results_table).
      plaus_results <- private$..plausibility_results
      if (
        nested &&
        is.list(plaus_results) &&
        set_role %in% names(plaus_results)
      ) {
        plaus_results <- plaus_results[[set_role]]
      }

      private$..touch(
        log = TRUE, touch = FALSE, display = FALSE,
        name = paste0(private$..dataset_name, "$run_outputs[", set_role, "]"),
        message = private$..phr_txt(
          "Running {nrow(outputs_schema)} output(s) for {private$..dataset_name} ('{set_role}')..."
        ))

      # Read a single schema cell, returning NULL when the column is absent or
      # the value is missing/empty so downstream guards stay simple.
      cell <- function(col, i) {
        if (!col %in% names(outputs_schema)) {
          return(NULL)
        }
        value <- outputs_schema[[col]][[i]]
        if (is.null(value) || length(value) != 1 || is.na(value)) {
          return(NULL)
        }
        if (is.character(value) && !nzchar(value)) {
          return(NULL)
        }
        value
      }

      n_stored <- 0L
      n_failed <- 0L

      for (i in seq_len(nrow(outputs_schema))) {
        out_name <- cell("output_title", i) %||% paste0("output_", i)
        output_type <- cell("output_type", i)
        test_params <- private$..outputs_parse_test_params(cell("test_params", i))

        private$..phr_try(
          {
            func_name <- cell("output_func_name", i)
            if (is.null(func_name)) {
              phrutils::phr_warning(
                message = private$..phr_txt(
                  "Output '{out_name}' has no output_func_name specified. Skipping."
                ),
                origin = private$..dataset_name
              )
              next
            }

            output_function <- NULL
            if (requireNamespace("phr", quietly = TRUE)) {
              tryCatch(
                {
                  ns <- asNamespace("phr")
                  if (
                    exists(
                      func_name,
                      envir = ns,
                      mode = "function",
                      inherits = FALSE
                    )
                  ) {
                    output_function <- get(
                      func_name,
                      envir = ns,
                      mode = "function",
                      inherits = FALSE
                    )
                  }
                },
                error = function(e) NULL
              )
            }
            if (is.null(output_function)) {
              tryCatch(
                {
                  if (exists(func_name, mode = "function", inherits = TRUE)) {
                    output_function <- get(
                      func_name,
                      mode = "function",
                      inherits = TRUE
                    )
                  }
                },
                error = function(e) NULL
              )
            }
            if (is.null(output_function)) {
              phrutils::phr_warning(
                message = private$..phr_txt(
                  "Function '{func_name}' for output '{out_name}' not found. Skipping."
                ),
                origin = private$..dataset_name
              )
              next
            }

            # Determine first positional argument based on dataset_type column.
            # Supported values:
            #   "base"          â€“ base_design (unweighted); also the default
            #   "survey_design" â€“ weighted_design (weighted)
            dataset_type <- cell("dataset_type", i) %||% "base"

            first_arg <- switch(
              dataset_type,
              "base" = base_design,
              "survey_design" = weighted_design,
              base_design # default: "base" (unweighted survey design)
            )

            func_args <- list(first_arg)

            # Check if any test_param uses @results_table; if so, replace first arg
            if (length(test_params) > 0) {
              for (arg_name_check in names(test_params)) {
                arg_val_check <- test_params[[arg_name_check]]
                if (
                  is.character(arg_val_check) &&
                  arg_val_check == "@results_table"
                ) {
                  func_args[[1]] <- private$..results_to_table(
                    results = plaus_results
                  )
                  break
                }
              }
            }

            if (length(test_params) > 0) {
              func_args <- private$..resolve_output_params(
                func_args = func_args,
                test_params = test_params,
                out_name = out_name,
                skip_results_table = TRUE,
                variable_map = vm,
                value_map = value_map_set,
                variable_label = variable_label_set,
                value_label = value_label_set
              )
            }

            # Storage key: use output_name field; fall back to the output title
            label <- cell("output_name", i) %||% out_name

            # Auto-inject title_name unless already supplied in test_params
            if (is.null(func_args[["title_name"]])) {
              title_field <- switch(
                language,
                "french" = "output_title_french",
                "arabic" = "output_title_arabic",
                "output_title_english"
              )
              auto_title <- cell(title_field, i) %||% cell("output_title", i)
              if (!is.null(auto_title)) {
                func_args[["title_name"]] <- auto_title
              }
            }

            group <- cell("outputs_group", i)

            store_result <- function(result, key) {
              # Output functions wrap their bodies in phr_try(on_error = "warn")
              # and therefore return NULL on failure. Assigning NULL into a list
              # deletes the element, which would silently leave behind an empty
              # output_group node, so bail out before any node is created.
              if (is.null(result)) {
                phrutils::phr_warning(
                  message = private$..phr_txt(
                    "Output '{out_name}' returned NULL (the output function failed). Nothing stored for '{key}'."
                  ),
                  origin = private$..dataset_name
                )
                n_failed <<- n_failed + 1L
                private$..touch(
                  log = TRUE,
                  touch = FALSE,
                  name = paste0(private$..dataset_name, "$run_outputs[", out_name, "]"),
                  message = private$..phr_txt(
                    "Output '{out_name}' returned NULL (the output function failed). Nothing stored for '{key}'."
                  )
                )
                return(invisible(NULL))
              }

              n_stored <<- n_stored + 1L

              if (!is.null(output_type) && output_type == "table") {
                if (nested) {
                  if (is.null(self$tables[[set_role]])) {
                    self$tables[[set_role]] <- list()
                  }
                  if (!is.null(group)) {
                    if (is.null(self$tables[[set_role]][[group]])) {
                      self$tables[[set_role]][[group]] <- list()
                    }
                    self$tables[[set_role]][[group]][[key]] <- result
                  } else {
                    self$tables[[set_role]][[key]] <- result
                  }
                } else if (!is.null(group)) {
                  if (is.null(self$tables[[group]])) {
                    self$tables[[group]] <- list()
                  }
                  self$tables[[group]][[key]] <- result
                } else {
                  self$tables[[key]] <- result
                }
                private$..touch(
                  log = TRUE, touch = FALSE, display = FALSE,
                  name = paste0(private$..dataset_name, "$run_outputs"),
                  message = private$..phr_txt("Table '{key}' stored successfully.")
                )
              } else if (
                !is.null(output_type) &&
                output_type == "visualization"
              ) {
                if (nested) {
                  if (is.null(self$visualizations[[set_role]])) {
                    self$visualizations[[set_role]] <- list()
                  }
                  if (!is.null(group)) {
                    if (is.null(self$visualizations[[set_role]][[group]])) {
                      self$visualizations[[set_role]][[group]] <- list()
                    }
                    self$visualizations[[set_role]][[group]][[key]] <- result
                  } else {
                    self$visualizations[[set_role]][[key]] <- result
                  }
                } else if (!is.null(group)) {
                  if (is.null(self$visualizations[[group]])) {
                    self$visualizations[[group]] <- list()
                  }
                  self$visualizations[[group]][[key]] <- result
                } else {
                  self$visualizations[[key]] <- result
                }
                private$..touch(
                  log = TRUE, touch = FALSE, display = FALSE,
                  name = paste0(private$..dataset_name, "$run_outputs"),
                  message = private$..phr_txt("Visualization '{key}' stored successfully.")
                )
              } else {
                phrutils::phr_warning(
                  message = private$..phr_txt(
                    "Output '{out_name}' has unrecognized output_type '{output_type}'. Expected 'visualization' or 'table'. Result not stored."
                  ),
                  origin = private$..dataset_name
                )
              }
            }

            per_group_ref <- cell("outputs_per_group", i)

            if (!is.null(per_group_ref)) {
              if (grepl("^@variable_map\\$", per_group_ref)) {
                role <- sub("^@variable_map\\$", "", per_group_ref)
                col_name <- vm[[role]]
                var_label <- role
                if (is.null(col_name)) {
                  phrutils::phr_warning(
                    message = private$..phr_txt(
                      "outputs_per_group role '{role}' not found in variable_map for output '{out_name}'. Skipping."
                    ),
                    origin = private$..dataset_name
                  )
                  col_name <- NULL
                }
              } else {
                col_name <- per_group_ref
                var_label <- per_group_ref
              }

              # Determine the data frame used for finding unique group values
              # by extracting the variables tibble from the relevant design.
              design_obj <- if (dataset_type == "survey_design") {
                weighted_design
              } else {
                base_design
              }
              source_df <- if (!is.null(design_obj)) {
                tryCatch(design_obj$variables, error = function(e) NULL)
              } else {
                NULL
              }

              if (
                !is.null(col_name) &&
                !is.null(source_df) &&
                col_name %in% names(source_df)
              ) {
                unique_vals <- unique(source_df[[col_name]])
                unique_vals <- unique_vals[!is.na(unique_vals)]

                private$..touch(
                  log = TRUE, touch = FALSE, display = FALSE,
                  name = paste0(private$..dataset_name, "$run_outputs"),
                  message = private$..phr_txt(
                    "Calling {func_name} for output '{out_name}' across {length(unique_vals)} group(s) of '{var_label}'..."
                  )
                )

                for (val in unique_vals) {
                  design_to_filter <- if (dataset_type == "survey_design") {
                    weighted_design
                  } else {
                    base_design
                  }
                  filtered_first_arg <- tryCatch(
                    dplyr::filter(
                      design_to_filter,
                      !!rlang::sym(col_name) == val
                    ),
                    error = function(e) {
                      phrutils::phr_warning(
                        message = private$..phr_txt(
                          "Failed to filter survey design for '{var_label}' == '{val}': {e$message}"
                        ),
                        origin = private$..dataset_name
                      )
                      NULL
                    }
                  )

                  if (is.null(filtered_first_arg)) {
                    next
                  }

                  per_group_args <- func_args
                  per_group_args[[1]] <- filtered_first_arg
                  amended_label <- paste0(label, "-", var_label, ".", val)

                  private$..phr_try(
                    {
                      output_result <- do.call(
                        output_function,
                        per_group_args
                      )
                      store_result(output_result, amended_label)
                    },
                    on_error = "warn",
                    origin = paste0(
                      private$..dataset_name,
                      "$run_outputs$",
                      out_name,
                      "$",
                      val
                    )
                  )
                }
              } else if (!is.null(col_name)) {
                phrutils::phr_warning(
                  message = private$..phr_txt(
                    "Column '{col_name}' for outputs_per_group not found in source data ({dataset_type}) for output '{out_name}'. Skipping."
                  ),
                  origin = private$..dataset_name
                )
              }
            } else {
              private$..touch(
                log = TRUE, touch = FALSE, display = FALSE,
                name = paste0(private$..dataset_name, "$run_outputs"),
                message = private$..phr_txt("Calling {func_name} for output '{out_name}'...")
              )
              output_result <- do.call(output_function, func_args)
              store_result(output_result, label)
            }
          },
          on_error = "warn",
          origin = paste0(
            private$..dataset_name,
            "DataAnalytics$run_outputs$",
            set_role,
            "$",
            out_name
          )
        )
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = paste0(private$..dataset_name, "$run_outputs[", set_role, "]"),
        message = private$..phr_txt(
          "Ran outputs for set '{set_role}': {n_stored} stored, {n_failed} failed, {nrow(outputs_schema)} defined."
        )
      )

      invisible(NULL)
    },

    # Parse a comma-separated outputs schema cell into a character vector
    #
    # Used for the `variables` and `disaggregation` columns. Commas inside
    # parentheses or quotes are not treated as separators.
    #
    # @param x A single character value, or NA/NULL.
    # @return A character vector, or NULL when the cell is empty.
    # @export
    ..outputs_parse_list_field = function(x) {
      if (is.null(x) || length(x) != 1 || is.na(x) || !nzchar(trimws(x))) {
        return(NULL)
      }

      parts <- trimws(private$..parse_indicator_arguments(as.character(x)))
      parts <- parts[nzchar(parts)]

      if (length(parts) == 0) NULL else parts
    },

    # @description Pre-hook providing the input sets used by \code{run_outputs()}.
    #
    # The default implementation returns a single set (named \code{main})
    # pointing at the core \code{data}, \code{outputs_schema},
    # \code{base_survey_design}, \code{survey_design} and \code{variable_map}
    # fields. Subclasses that hold multiple datasets (e.g. linked roster or
    # deaths data) can override this method to return one entry per dataset.
    # Each entry must be a named list whose elements give the names of the
    # public fields holding the respective inputs. The \code{variable_map}
    # entry is used to resolve \code{@variable_map$} references in each
    # output's \code{test_params}, so sets pointing at a linked dataset must
    # name that dataset's own variable map.
    #
    # When more than one set is returned (or the single set is not named
    # \code{main}), outputs are stored under the set's role name in
    # \code{visualizations} and \code{tables} (e.g.
    # \code{visualizations$roster}, \code{tables$deaths}).
    #
    # @return A named list of field sets.
    ..pre_run_outputs = function() {
      list(
        main = list(
          data = "..data",
          outputs_schema = "..outputs_schema",
          base_survey_design = "..base_survey_design",
          survey_design = "..survey_design",
          variable_map = "..variable_map",
          value_map = "..value_map",
          variable_label = "..variable_label",
          value_label = "..value_label"
        )
      )
    },

    # @description Pre-hook providing the input sets used by \code{run_analysis()}.
    #
    # The default implementation returns a single set (named \code{main})
    # pointing at the core \code{data}, \code{survey_design} and
    # \code{data_analysis_plan} fields. Subclasses that hold multiple datasets
    # (e.g. linked roster or deaths data) can override this method to return
    # one entry per dataset. Each entry must be a named list whose elements
    # give the names of the public fields holding the respective inputs.
    #
    # When more than one set is returned (or the single set is not named
    # \code{main}), analysis results are stored under the set's role name in
    # \code{analysis_results} (e.g. \code{analysis_results$roster}).
    #
    # @return A named list of field sets.
    ..pre_run_analysis = function() {
      list(
        main = list(
          data = "..data",
          survey_design = "..survey_design",
          data_analysis_plan = "..data_analysis_plan"
        )
      )
    },

    # @description Post-analysis hook called at the end of \code{run_analysis()}.
    #
    # The default implementation is a no-op.  Subclasses can override this
    # method to perform additional analysis steps after the standard analysis
    # plan has been executed and stored in \code{private$..analysis_results}.
    #
    # @return Invisibly returns self.
    ..post_run_analysis = function() {
      invisible(self)
    },

    # @description Pre-hook providing the field sets used by \code{add_all_to_dap()}.
    #
    # The default implementation returns a single set pointing at the core
    # \code{data}, \code{variable_map} and \code{data_analysis_plan} fields.
    # Subclasses that hold multiple datasets (e.g. linked roster or deaths
    # data) can override this method to return one entry per dataset. Each
    # entry must be a named list with elements \code{data},
    # \code{variable_map} and \code{data_analysis_plan}, giving the names of
    # the public fields that hold the dataset, its variable map, and its
    # data analysis plan respectively.
    #
    # @return A named list of field sets.
    ..pre_add_all_to_dap = function() {
      list(
        main = list(
          data = "..data",
          variable_map = "..variable_map",
          data_analysis_plan = "..data_analysis_plan"
        )
      )
    },

    # Parse an outputs schema `test_params` cell into a named list
    #
    # Splits a `"key=value,key2=value2"` string into a named list, coercing
    # numeric and logical values. Commas inside parentheses (e.g. `c(a, b)`) or
    # quotes are preserved.
    #
    # @param x A single character value, or NA/NULL.
    # @return A named list of parameters, or NULL when the cell is empty.
    # @export
    ..outputs_parse_test_params = function(x) {
      if (is.null(x) || length(x) != 1 || is.na(x) || !nzchar(trimws(x))) {
        return(NULL)
      }

      pairs <- private$..parse_indicator_arguments(as.character(x))
      params <- list()

      for (pair in pairs) {
        pair <- trimws(pair)
        eq_pos <- regexpr("=", pair)[[1]]

        if (eq_pos > 1) {
          key <- trimws(substr(pair, 1, eq_pos - 1))
          value_str <- trimws(substr(pair, eq_pos + 1, nchar(pair)))
          value <- suppressWarnings(as.numeric(value_str))

          if (is.na(value)) {
            if (toupper(value_str) %in% c("TRUE", "FALSE")) {
              value <- as.logical(value_str)
            } else {
              value <- value_str
            }
          }

          params[[key]] <- value
        }
      }

      if (length(params) == 0) NULL else params
    },

    # @description Translate canonical variable names to actual column names using variable_map
    # @param canonical_vars Character vector of canonical variable names
    # @param variable_map Optional named list mapping canonical names to actual
    #   column names. Defaults to \code{private$..variable_map} when \code{NULL}.
    # @return Character vector of actual column names
    ..translate_canonical_to_actual_vars = function(
    canonical_vars,
    variable_map = NULL
    ) {
      if (is.null(canonical_vars) || length(canonical_vars) == 0) {
        return(character(0))
      }

      vm <- variable_map %||% private$..variable_map

      if (is.null(vm) || length(vm) == 0) {
        return(canonical_vars)
      }

      actual_vars <- sapply(
        canonical_vars,
        function(canonical_name) {
          actual_name <- if (canonical_name %in% names(vm)) {
            vm[[canonical_name]]
          } else {
            NULL
          }
          if (!is.null(actual_name) && nzchar(actual_name)) {
            actual_name
          } else {
            canonical_name
          }
        },
        USE.NAMES = FALSE
      )

      return(actual_vars)
    },

    # @description Evaluate threshold expressions to determine penalty
    # @param test_statistic The test statistic value
    # @param p_value The p-value (if applicable)
    # @param thresholds List of threshold definitions with expression and penalty
    # @return List with penalty, max_penalty, threshold_expression, and message
    ..evaluate_threshold_expressions = function(
    test_statistic,
    p_value,
    thresholds
    ) {
      result <- list(
        penalty = 0,
        max_penalty = 0,
        threshold_expression = "none",
        message = ""
      )

      if (is.null(thresholds) || length(thresholds) == 0) {
        return(result)
      }

      # Short-circuit when test_statistic is NA â€” threshold evaluation is meaningless
      if (
        (length(test_statistic) == 1 && is.na(test_statistic)) ||
        all(is.na(test_statistic))
      ) {
        all_penalties <- sapply(thresholds, function(x) {
          x$penalty %||% x$penalty_score %||% 0
        })
        result$max_penalty <- max(all_penalties, na.rm = TRUE)
        result$message <- "Test statistic is NA; threshold evaluation skipped (insufficient data or invalid inputs for the quality check)"
        return(result)
      }

      all_penalties <- sapply(thresholds, function(x) {
        x$penalty %||% x$penalty_score %||% 0
      })
      result$max_penalty <- max(all_penalties, na.rm = TRUE)

      for (i in seq_along(thresholds)) {
        threshold_def <- thresholds[[i]]
        expression <- threshold_def$expression %||%
          threshold_def$threshold_expression
        penalty <- threshold_def$penalty %||% threshold_def$penalty_score %||% 0

        if (is.null(expression) || is.na(expression) || !nzchar(expression)) {
          next
        }

        private$..phr_try(
          {
            eval_env <- new.env()
            eval_env$test_statistic <- test_statistic
            eval_env$p_value <- p_value
            meets_threshold <- eval(parse(text = expression), envir = eval_env)

            if (isTRUE(meets_threshold)) {
              result$penalty <- penalty
              result$threshold_expression <- expression
              result$message <- paste0(
                private$..phr_txt("Threshold met: "),
                expression,
                private$..phr_txt(" (test_statistic="),
                round(test_statistic, 3),
                if (!is.na(p_value)) {
                  paste0(", p_value=", round(p_value, 4))
                } else {
                  ""
                },
                private$..phr_txt("), penalty="),
                penalty
              )
              break
            }
          },
          on_error = "warn",
          origin = "..evaluate_threshold_expressions"
        )
      }

      if (result$threshold_expression == "none") {
        result$message <- paste0(
          private$..phr_txt("No threshold met (test_statistic="),
          round(test_statistic, 3),
          if (!is.na(p_value)) paste0(", p_value=", round(p_value, 4)) else "",
          ")"
        )
      }

      return(result)
    },

    # @description Execute a single quality check using statistical tests
    # @param check Data frame holding the rows of the flat quality schema for
    #   a single check (one row per threshold).
    # @param survey_design Optional srvyr survey design to use. Defaults to
    #   \code{private$..base_survey_design} (or \code{private$..survey_design} as fallback)
    #   when \code{NULL}.
    # @param data Optional data frame to check variables against. Defaults to
    #   \code{private$..data} when \code{NULL}.
    # @param variable_map Optional named list mapping canonical names to actual
    #   column names. Defaults to \code{private$..variable_map} when \code{NULL}.
    # @return A list containing the check result
    ..execute_check = function(
    check,
    survey_design = NULL,
    data = NULL,
    variable_map = NULL
    ) {
      private$..phr_try(
        {
          check_data <- data %||% private$..data

          first_val <- function(col) {
            if (!col %in% names(check)) {
              return(NA_character_)
            }
            v <- check[[col]][!is.na(check[[col]])]
            if (length(v) == 0) NA_character_ else as.character(v[[1]])
          }

          result <- list(
            check_name = first_val("check_name") %||% "unknown",
            check_label = first_val("check_label") %||% "",
            check_group = first_val("check_group"),
            test_statistic = NA,
            p_value = NA,
            penalty = 0,
            max_penalty = 0,
            threshold_expression = NA_character_,
            message = ""
          )

          test_name <- first_val("statistical_test")
          variables <- private$..outputs_parse_list_field(first_val("variables"))
          test_params <- private$..outputs_parse_test_params(
            first_val("test_params")
          )
          thresholds <- list()
          if ("threshold_expression" %in% names(check)) {
            for (i in seq_len(nrow(check))) {
              expr <- as.character(check$threshold_expression[[i]])
              if (is.na(expr) || !nzchar(trimws(expr))) {
                next
              }
              pen <- if ("penalty_score" %in% names(check)) {
                suppressWarnings(as.numeric(check$penalty_score[[i]]))
              } else {
                0
              }
              thresholds[[length(thresholds) + 1]] <- list(
                expression = expr,
                penalty = if (is.na(pen)) 0 else pen
              )
            }
          }

          if (is.null(variables) || length(variables) == 0) {
            result$message <- "No variables specified"
            return(result)
          }

          mapped_vars <- private$..translate_canonical_to_actual_vars(
            variables,
            variable_map = variable_map
          )
          available_vars <- intersect(mapped_vars, names(check_data))
          if (length(available_vars) != length(mapped_vars)) {
            missing_vars <- setdiff(mapped_vars, available_vars)
            result$message <- paste0(
              private$..phr_txt("Required variables not found in data: "),
              paste(missing_vars, collapse = ", ")
            )
            return(result)
          }

          test_func_name <- paste0("quality_test_", test_name)
          test_function <- NULL

          if (requireNamespace("phr", quietly = TRUE)) {
            tryCatch(
              {
                ns <- asNamespace("phr")
                if (
                  exists(
                    test_func_name,
                    envir = ns,
                    mode = "function",
                    inherits = FALSE
                  )
                ) {
                  test_function <- get(
                    test_func_name,
                    envir = ns,
                    mode = "function",
                    inherits = FALSE
                  )
                }
              },
              error = function(e) {}
            )
          }

          if (is.null(test_function)) {
            tryCatch(
              {
                if (
                  exists(test_func_name, mode = "function", inherits = TRUE)
                ) {
                  test_function <- get(
                    test_func_name,
                    mode = "function",
                    inherits = TRUE
                  )
                }
              },
              error = function(e) {}
            )
          }

          if (is.null(test_function)) {
            result$message <- paste0(
              private$..phr_txt("Unknown test: "),
              test_name,
              " (function ",
              test_func_name,
              private$..phr_txt(" not found)")
            )
            return(result)
          }

          effective_design <- survey_design %||%
            private$..base_survey_design %||%
            private$..survey_design
          test_args <- list(
            survey_design = effective_design,
            variables = available_vars
          )
          if (!is.null(test_params)) {
            test_args <- private$..resolve_output_params(
              func_args = test_args,
              test_params = test_params,
              out_name = check$check_name %||% "unknown",
              skip_results_table = TRUE
            )
          }

          test_result <- do.call(test_function, test_args)

          if (is.null(test_result)) {
            result$message <- paste0(
              private$..phr_txt("Test function '"),
              test_func_name,
                            private$..phr_txt("' returned NULL (internal error occurred)")
            )
            return(result)
          }

          if (
            is.list(test_result) &&
            any(c("statistic", "test_statistic") %in% names(test_result))
          ) {
            result$test_statistic <- test_result$statistic %||%
              test_result$test_statistic
            if ("p_value" %in% names(test_result)) {
              result$p_value <- test_result$p_value
            }
          } else {
            if (!is.null(test_result)) {
              result$test_statistic <- test_result
            }
          }

          if (!is.null(thresholds) && length(thresholds) > 0) {
            penalty_result <- private$..evaluate_threshold_expressions(
              test_statistic = result$test_statistic,
              p_value = result$p_value,
              thresholds = thresholds
            )
            result$penalty <- penalty_result$penalty
            result$max_penalty <- penalty_result$max_penalty
            result$threshold_expression <- penalty_result$threshold_expression
            result$message <- penalty_result$message
          }

          return(result)
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$..execute_check")
      )
    },

    # Analysis Methods

    # @description
    # Create a survey design object from the stored data and variable_map.
    # @return A srvyr survey design object, or NULL
    ..create_survey_design = function() {
      origin <- paste0(private$..dataset_name, "$create_survey_design")

      if (!requireNamespace("srvyr", quietly = TRUE)) {
        phrutils::phr_warning(
          origin,
          private$..phr_txt("Package 'srvyr' must be installed to create survey design objects.")
        )
        return(NULL)
      }

      if (is.null(private$..data)) {
        phrutils::phr_warning(
          origin,
          private$..phr_txt("No data available to create survey design.")
        )
        return(NULL)
      }

      data_cols <- names(private$..data)

      cluster_col <- private$..variable_map[["cluster_id_numeric"]]
      if (is.null(cluster_col) || !cluster_col %in% data_cols) {
        cluster_col <- private$..variable_map[["cluster_id"]]
      }
      if (is.null(cluster_col) || !cluster_col %in% data_cols) {
        cluster_col <- NULL
      }

      weight_col <- private$..variable_map[["weight"]]
      if (is.null(weight_col) || !weight_col %in% data_cols) {
        weight_col <- NULL
      }

      strata_col <- private$..variable_map[["stratum"]]
      if (is.null(strata_col) || !strata_col %in% data_cols) {
        strata_col <- NULL
      }

      fpc_col <- private$..variable_map[["fpc"]]
      if (is.null(fpc_col) || !fpc_col %in% data_cols) {
        fpc_col <- NULL
      }

      if (is.null(cluster_col)) {
        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = origin,
          message = private$..phr_txt("No cluster column found; using ids = 1 (simple random sample design).")
        )
      }

      ids_sym <- if (!is.null(cluster_col)) rlang::sym(cluster_col) else 1
      strata_sym <- if (!is.null(strata_col)) rlang::sym(strata_col) else NULL
      weight_sym <- if (!is.null(weight_col)) rlang::sym(weight_col) else NULL
      fpc_sym <- if (!is.null(fpc_col)) rlang::sym(fpc_col) else NULL

      design <- private$..phr_try(
        srvyr::as_survey_design(
          .data = private$..data,
          ids = !!ids_sym,
          strata = !!strata_sym,
          weights = !!weight_sym,
          fpc = !!fpc_sym,
          nest = TRUE
        ),
        on_error = "warn",
        origin = origin,
        hint = private$..phr_txt("Check that cluster_id_numeric (or cluster_id) and weight columns contain valid data.")
      )

      if (!is.null(design)) {
        private$..touch(log = TRUE, touch = FALSE, display = FALSE, name = origin, message = private$..phr_txt("Survey design created successfully."))
      }

      return(design)
    },

    # @description Convert quality results to a tabular format
    # @param results Optional flat named list of check results to convert.
    #   Defaults to \code{private$..plausibility_results} when \code{NULL}.
    # @return A tibble with quality check results
    ..results_to_table = function(results = NULL) {
      private$..phr_try(
        {
          table_results <- results %||% private$..plausibility_results

          if (length(table_results) == 0) {
            return(tibble::tibble(
              check_name = character(),
              check_label = character(),
              check_group = character(),
              test_statistic = numeric(),
              p_value = numeric(),
              penalty = numeric(),
              max_penalty = numeric(),
              threshold_expression = character(),
              message = character()
            ))
          }

          rows <- lapply(names(table_results), function(nm) {
            r <- table_results[[nm]]
            tibble::tibble(
              check_name = r$check_name %||% nm,
              check_label = r$check_label %||% NA_character_,
              check_group = r$check_group %||% NA_character_,
              test_statistic = as.numeric(r$test_statistic %||% NA),
              p_value = as.numeric(r$p_value %||% NA),
              penalty = as.numeric(r$penalty %||% 0),
              max_penalty = as.numeric(r$max_penalty %||% 0),
              threshold_expression = r$threshold_expression %||% NA_character_,
              message = r$message %||% NA_character_
            )
          })

          dplyr::bind_rows(rows)
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$..results_to_table")
      )
    },

    # @description Run quality checks on data subsets for each unique value of a grouping column
    # @param group_col Character string. The actual column name in the data to group by.
    # @param data Optional data frame to subset. Defaults to \code{private$..data}.
    # @param quality_schema Optional quality schema to execute. Defaults to
    #   \code{private$..quality_schema}.
    # @param variable_map Optional named list mapping canonical names to actual
    #   column names. Defaults to \code{private$..variable_map}.
    # @return A tibble with per-group check results, or NULL
    ..compute_results_by_group = function(
    group_col,
    data = NULL,
    quality_schema = NULL,
    variable_map = NULL
    ) {
      private$..phr_try(
        {
          full_data <- data %||% private$..data
          schema <- quality_schema %||% private$..quality_schema

          if (
            is.null(group_col) ||
            !nzchar(group_col) ||
            is.null(full_data) ||
            !group_col %in% names(full_data)
          ) {
            return(NULL)
          }

          group_values <- unique(full_data[[group_col]])
          group_values <- group_values[!is.na(group_values)]

          if (length(group_values) == 0) {
            return(NULL)
          }

          all_group_results <- list()

          for (gv in group_values) {
            subset_data <- full_data[full_data[[group_col]] == gv, ]
            subset_design <- private$..phr_try(
              srvyr::as_survey_design(.data = subset_data, ids = 1),
              on_error = "warn",
              origin = paste0(private$..dataset_name, "$compute_results_by_group"),
              hint = paste0(private$..phr_txt("Could not create survey design for group: "), gv)
            )

            group_rows <- lapply(
              unique(schema$check_name),
              function(check_name) {
                check <- schema[schema$check_name %in% check_name, , drop = FALSE]
                result <- private$..execute_check(
                  check,
                  survey_design = subset_design,
                  data = subset_data,
                  variable_map = variable_map
                )
                tibble::tibble(
                  group_value = as.character(gv),
                  check_name = result$check_name %||% check_name,
                  check_label = result$check_label %||% NA_character_,
                  check_group = result$check_group %||% NA_character_,
                  test_statistic = as.numeric(result$test_statistic %||% NA),
                  p_value = as.numeric(result$p_value %||% NA),
                  penalty = as.numeric(result$penalty %||% 0),
                  max_penalty = as.numeric(result$max_penalty %||% 0)
                )
              }
            )

            all_group_results <- c(all_group_results, group_rows)
          }

          dplyr::bind_rows(all_group_results)
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$..compute_results_by_group")
      )
    },

    # @description Generate the data analysis plan from the analysis schema
    # @return Invisibly returns self.
    ..generate_dap_from_schema = function() {
      origin <- paste0(private$..dataset_name, "$generate_dap_from_schema")

      private$..phr_try(
        {
          if (!is.null(private$..survey_design)) {
            available_vars <- names(private$..survey_design$variables)
          } else if (!is.null(private$..data)) {
            available_vars <- names(private$..data)
          } else {
            phrutils::phr_error(origin, private$..phr_txt("Neither survey_design nor data is available."))
            return(invisible(self))
          }

          translate_var <- function(canonical_name) {
            if (is.null(canonical_name) || is.na(canonical_name)) {
              return(NA_character_)
            }
            if (
              !is.null(private$..variable_map) &&
              canonical_name %in% names(private$..variable_map)
            ) {
              actual_name <- private$..variable_map[[canonical_name]]
              if (!is.null(actual_name) && actual_name != "") {
                return(actual_name)
              }
            }
            return(canonical_name)
          }

          if (
            is.null(private$..analysis_schema) || nrow(private$..analysis_schema) == 0
          ) {
            phrutils::phr_warning(
              origin,
              private$..phr_txt("analysis_schema is empty; data_analysis_plan will remain empty.")
            )
            return(invisible(self))
          }

          schema_valid <- private$..analysis_schema |>
            dplyr::mutate(
              var_name_actual = purrr::map_chr(.data$var_name, translate_var),
              denom_var_actual = purrr::map_chr(.data$denom_var, translate_var),
              var_exists = .data$var_name_actual %in% available_vars,
              denom_exists = ifelse(
                !is.na(.data$denom_var_actual),
                .data$denom_var_actual %in% available_vars,
                TRUE
              )
            ) |>
            dplyr::mutate(include = .data$var_exists & .data$denom_exists)

          issues <- schema_valid |>
            dplyr::filter(!.data$include) |>
            dplyr::transmute(
              indicator_name = .data$indicator_name,
              issue = paste0(
                private$..phr_txt("Missing variable(s): "),
                ifelse(
                  !.data$var_exists,
                  paste0(
                    .data$var_name,
                    private$..phr_txt(" (maps to: "),
                    .data$var_name_actual,
                    ")"
                  ),
                  ""
                ),
                ifelse(
                  !.data$denom_exists & !is.na(.data$denom_var),
                  paste0(
                    ", ",
                    .data$denom_var,
                    private$..phr_txt(" (maps to: "),
                    .data$denom_var_actual,
                    ")"
                  ),
                  ""
                )
              )
            )

          dap_df <- schema_valid |>
            dplyr::filter(.data$include) |>
            dplyr::transmute(
              indicator_name = .data$indicator_name,
              calculation = .data$calculation,
              var_name = .data$var_name_actual,
              denom_var = .data$denom_var_actual,
              disaggregation = .data$disaggregation,
              multiplier = .data$multiplier,
              indicator_unit = .data$indicator_unit
            )

          private$..data_analysis_plan$set(field = "..log_df", value = dap_df)

          if (nrow(issues) > 0) {
            private$..analysis_plan_issues_log <- dplyr::bind_rows(
              private$..analysis_plan_issues_log,
              issues
            )
            phrutils::phr_warning(
              origin,
              paste0(
                nrow(issues),
                private$..phr_txt(" indicators skipped due to missing variables.")
              )
            )
          } else {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = origin,
              message = private$..phr_txt("All schema indicators found and added to data_analysis_plan.")
            )
          }

          private$..touch(
            log = TRUE,
            touch = nrow(issues) > 0,
            name = origin,
            message = private$..phr_txt(
              "Generated data analysis plan from analysis schema: {nrow(dap_df)} indicator(s) added, {nrow(issues)} skipped due to missing variables."
            )
          )
        },
        on_error = "warn",
        origin = origin,
        hint = private$..phr_txt("Ensure survey_design$variables is accessible and schema structure is valid.")
      )

      invisible(self)
    },

    # @description
    # Resolve a "variable_map" role reference to its mapped dataset column name.
    #
    # Mirrors \code{Data$..resolve_variable_map_reference()}, but accepts an
    # explicit \code{variable_map} argument so that \code{DataAnalytics}
    # subclasses holding more than one variable map (e.g.
    # \code{linked_ind_roster_variable_map}, \code{linked_ind_health_variable_map})
    # can specify which map to resolve against.
    #
    # @param ref Character string to check/resolve. When \code{tags = TRUE},
    #   this is expected to be a \code{@variable_map$role} tag (e.g.
    #   "@variable_map$fever"). When \code{tags = FALSE}, \code{ref} is treated
    #   directly as the role name, with no \code{@} stripping.
    # @param tags Logical. If \code{TRUE}, \code{ref} is parsed as a
    #   \code{@variable_map$role} tag. If \code{FALSE} (default), \code{ref} is
    #   resolved directly as a role name.
    # @param variable_map Optional named list mapping canonical roles to actual
    #   column names. Defaults to \code{private$..variable_map} when \code{NULL},
    #   allowing callers to specify an alternative map (e.g. a linked dataset's
    #   variable map) when this class holds more than one.
    #
    # @return A list with:
    #   * `is_reference` - TRUE if `ref` uses the `@variable_map$` tag syntax
    #     (when `tags = TRUE`), or always TRUE (when `tags = FALSE`).
    #   * `role` - the extracted role name (NULL if not a reference).
    #   * `value` - the resolved column name, or NULL if the role is not
    #     mapped (or not a valid/non-empty mapping).
    ..resolve_variable_map_reference = function(
      ref,
      tags = FALSE,
      variable_map = NULL
    ) {
      vm <- variable_map %||% private$..variable_map

      if (!is.character(ref) || length(ref) != 1) {
        return(list(is_reference = FALSE, role = NULL, value = NULL))
      }

      if (tags) {
        if (!grepl("^@variable_map\\$", ref)) {
          return(list(is_reference = FALSE, role = NULL, value = NULL))
        }
        role <- sub("^@variable_map\\$", "", ref)
      } else {
        role <- ref
      }

      value <- vm[[role]]

      if (is.null(value) || identical(value, "")) {
        value <- NULL
      }

      list(is_reference = TRUE, role = role, value = value)
    },

    # @description
    # Resolve a "value_map" role (or "role$canonical_value") reference to its
    # mapped dataset value(s).
    #
    # Mirrors \code{Data$..resolve_value_map_reference()}, but accepts an
    # explicit \code{value_map} argument so that \code{DataAnalytics}
    # subclasses holding more than one value map (e.g.
    # \code{linked_ind_roster_value_map}, \code{linked_ind_health_value_map})
    # can specify which map to resolve against.
    #
    # @param ref Character string to check/resolve. When \code{tags = TRUE},
    #   this is expected to be a \code{@value_map$role} or
    #   \code{@value_map$role$canonical_value} tag (e.g.
    #   "@value_map$status$yes"). When \code{tags = FALSE}, \code{ref} is
    #   treated directly as "role" or "role$canonical_value", with no \code{@}
    #   stripping.
    # @param tags Logical. If \code{TRUE}, \code{ref} is parsed as a
    #   \code{@value_map$...} tag. If \code{FALSE} (default), \code{ref} is
    #   resolved directly.
    # @param value_map Optional named list mapping canonical roles to dataset
    #   value(s). Defaults to \code{private$..value_map} when \code{NULL}, allowing
    #   callers to specify an alternative map (e.g. a linked dataset's value
    #   map) when this class holds more than one.
    #
    # @return A list with:
    #   * `is_reference` - TRUE if `ref` uses the `@value_map$` tag syntax
    #     (when `tags = TRUE`), or always TRUE (when `tags = FALSE`).
    #   * `role` - the extracted role name (NULL if not a reference).
    #   * `canonical_value` - the extracted canonical value name, if provided
    #     (NULL otherwise).
    #   * `role_found` - TRUE if `role` exists in `value_map`.
    #   * `value` - the resolved value(s): a single mapping (when
    #     `canonical_value` is given), the entire role's value map (when it
    #     is not), or NULL if the role/canonical value could not be resolved.
    ..resolve_value_map_reference = function(
      ref,
      tags = FALSE,
      value_map = NULL
    ) {
      vm <- value_map %||% private$..value_map

      if (!is.character(ref) || length(ref) != 1) {
        return(list(
          is_reference = FALSE,
          role = NULL,
          canonical_value = NULL,
          role_found = FALSE,
          value = NULL
        ))
      }

      if (tags) {
        if (!grepl("^@value_map\\$", ref)) {
          return(list(
            is_reference = FALSE,
            role = NULL,
            canonical_value = NULL,
            role_found = FALSE,
            value = NULL
          ))
        }
        ref <- sub("^@value_map\\$", "", ref)
      }

      parts <- strsplit(ref, "\\$")[[1]]
      role <- parts[1]
      canonical_value <- if (length(parts) == 2) parts[2] else NULL
      role_map <- vm[[role]]

      if (is.null(role_map)) {
        return(list(
          is_reference = TRUE,
          role = role,
          canonical_value = canonical_value,
          role_found = FALSE,
          value = NULL
        ))
      }

      value <- if (!is.null(canonical_value)) {
        role_map[[canonical_value]]
      } else {
        role_map
      }

      list(
        is_reference = TRUE,
        role = role,
        canonical_value = canonical_value,
        role_found = TRUE,
        value = value
      )
    },

    # @description
    # Execute a data analysis plan against a survey design
    #
    # Loops through each row of \code{analysis_plan}, dispatches the appropriate
    # survey calculation function (\code{prop}, \code{mean}, \code{median},
    # \code{ratio}, or \code{categorical}), handles optional disaggregation, and
    # binds all results into a single tibble.
    #
    # Results columns are returned in the following order:
    # \code{plan_row}, \code{variable}, \code{indicator_name},
    # \code{indicator_unit}, \code{group_name}, \code{disaggregation_value},
    # \code{calculation}, \code{point.estimate}, \code{lower_ci},
    # \code{upper_ci}, \code{ci_method}, \code{n_unweighted},
    # \code{n_weighted}, \code{denom_unweighted}, \code{denom_weighted},
    # \code{n_eff}, \code{deff}, \code{note}.
    #
    # @param design A \code{srvyr} or \code{survey} design object.
    # @param analysis_plan A data frame with columns \code{indicator_name},
    #   \code{calculation}, \code{var_name}, \code{denom_var},
    #   \code{disaggregation}, \code{multiplier}, and \code{indicator_unit}.
    # @param high_design_complexity Logical; if \code{TRUE}, triggers stricter
    #   CI selection (e.g. logit-transformed CIs for proportions).
    # @param variable_map Optional named list mapping canonical variable roles to
    #   actual column names, used to resolve \code{var_name}, \code{denom_var}
    #   and \code{disaggregation} row values via
    #   \code{private$..resolve_variable_map_reference()}. Defaults to
    #   \code{private$..variable_map} when \code{NULL}.
    # @param value_map Optional named list mapping canonical value roles to
    #   dataset value(s), used as a fallback to resolve \code{var_name},
    #   \code{denom_var} and \code{disaggregation} row values via
    #   \code{private$..resolve_value_map_reference()} when they are not found
    #   in \code{private$..variable_map}. Defaults to \code{private$..value_map} when
    #   \code{NULL}.
    #
    # @return A tibble of analysis results, one row per indicator (or one row per
    #   disaggregation group when disaggregation is specified).
    ..phr_calc_survey_from_plan = function(
      design,
      analysis_plan,
      high_design_complexity = FALSE,
      variable_map = NULL,
      value_map = NULL
    ) {
      origin <- "phr_calc_survey_from_plan"
      private$..touch(
        log = TRUE, touch = FALSE, display = FALSE,
        name = origin,
        message = private$..phr_txt("Starting execution of data analysis plan...")
      )

      # --- Validation
      private$..phr_try(
        {
          if (is.null(design)) {
            phrutils::phr_error(origin, private$..phr_txt("Survey design object is NULL."))
          }
          if (!inherits(analysis_plan, "data.frame")) {
            phrutils::phr_error(origin, private$..phr_txt("analysis_plan must be a data.frame or tibble."))
          }

          required_cols <- c(
            "indicator_name",
            "calculation",
            "var_name",
            "denom_var",
            "disaggregation",
            "multiplier",
            "indicator_unit"
          )
          missing_cols <- setdiff(required_cols, names(analysis_plan))
          if (length(missing_cols) > 0) {
            phrutils::phr_error(
              origin,
              paste(
                private$..phr_txt("Analysis plan missing columns:"),
                paste(missing_cols, collapse = ", ")
              )
            )
          }
        },
        on_error = "abort",
        origin = origin,
        hint = private$..phr_txt("Check that your data_analysis_plan follows the expected template.")
      )

      # --- Initialize results holder
      results <- list()

      # --- Loop through analysis plan
      for (i in seq_len(nrow(analysis_plan))) {
        row <- analysis_plan[i, ]
        indicator <- row$indicator_name
        calc_type <- tolower(trimws(row$calculation))

        # Resolve canonical variable names referenced in var_name, denom_var and
        # disaggregation via variable_map (preferred) or value_map (fallback).
        # No tag-stripping is performed here (tags = FALSE); the values are
        # already expected to be bare canonical names, not "@variable_map$..."
        # style tags.
        resolve_ref <- function(ref) {
          if (is.null(ref) || is.na(ref) || !nzchar(ref)) {
            return(ref)
          }
          var_ref <- private$..resolve_variable_map_reference(
            ref,
            tags = FALSE,
            variable_map = variable_map
          )
          if (!is.null(var_ref$value)) {
            return(var_ref$value)
          }
          val_ref <- private$..resolve_value_map_reference(
            ref,
            tags = FALSE,
            value_map = value_map
          )
          if (
            isTRUE(val_ref$role_found) &&
              !is.null(val_ref$value) &&
              is.character(val_ref$value) &&
              length(val_ref$value) == 1
          ) {
            return(val_ref$value)
          }
          ref
        }

        var_name <- resolve_ref(row$var_name)
        denom_var <- if (!is.null(row$denom_var) && !is.na(row$denom_var)) {
          resolve_ref(row$denom_var)
        } else {
          row$denom_var
        }
        disagg <- if (
          !is.null(row$disaggregation) && !is.na(row$disaggregation)
        ) {
          resolve_ref(row$disaggregation)
        } else {
          NULL
        }
        mult <- ifelse(
          is.null(row$multiplier) || is.na(row$multiplier),
          1,
          row$multiplier
        )
        unit <- ifelse(
          is.null(row$indicator_unit) || is.na(row$indicator_unit),
          "",
          row$indicator_unit
        )

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = origin,
          message = paste0(
            private$..phr_txt("Running ["),
            i,
            "/",
            nrow(analysis_plan),
            "]: ",
            indicator,
            " (",
            calc_type,
            ")"
          )
        )

        # --- Internal helper for one calculation
        run_single_calc <- function(
          design_subset,
          group_value = NA_character_
        ) {
          result_i <- private$..phr_try(
            {
              if (calc_type %in% c("prop", "proportion")) {
                phr_calc_survey_prop_single(
                  design = design_subset,
                  var_name = var_name,
                  indicator_name = indicator,
                  indicator_unit = unit,
                  multiplier = mult,
                  group_name_label = group_value,
                  high_design_complexity = high_design_complexity
                )
              } else if (calc_type %in% c("mean", "average")) {
                phr_calc_survey_mean_single(
                  design = design_subset,
                  var_name = var_name,
                  indicator_name = indicator,
                  indicator_unit = unit,
                  multiplier = mult,
                  group_name_label = group_value,
                  high_design_complexity = high_design_complexity
                )
              } else if (calc_type %in% c("median")) {
                phr_calc_survey_median_single(
                  design = design_subset,
                  var_name = var_name,
                  indicator_name = indicator,
                  indicator_unit = unit,
                  multiplier = mult,
                  group_name_label = group_value,
                  high_design_complexity = high_design_complexity
                )
              } else if (calc_type %in% c("ratio", "rate")) {
                phr_calc_survey_ratio_single(
                  design = design_subset,
                  numerator_var = var_name,
                  denominator_var = denom_var,
                  indicator_name = indicator,
                  indicator_unit = unit,
                  multiplier = mult,
                  group_name_label = group_value,
                  high_design_complexity = high_design_complexity
                )
              } else if (calc_type %in% c("categorical", "category", "cat")) {
                phr_calc_survey_categorical_single(
                  design = design_subset,
                  var_name = var_name,
                  indicator_name = indicator,
                  indicator_unit = unit,
                  multiplier = mult,
                  group_name_label = group_value,
                  high_design_complexity = high_design_complexity
                )
              } else if (calc_type %in% c("select_multiple_cat")) {
                phr_calc_multiple_choice_cat(
                  design = design_subset,
                  var_name = var_name,
                  indicator_name = indicator,
                  indicator_unit = unit,
                  multiplier = mult,
                  group_name_label = group_value,
                  high_design_complexity = high_design_complexity
                )
              } else {
                phrutils::phr_warning(
                  origin,
                  paste(private$..phr_txt("Unknown calculation type for indicator:"), indicator)
                )
                tibble::tibble(
                  variable = var_name,
                  indicator_name = indicator,
                  indicator_unit = unit,
                  point.estimate = NA_real_,
                  lower_ci = NA_real_,
                  upper_ci = NA_real_,
                  ci_method = NA_character_,
                  n_unweighted = NA_real_,
                  n_weighted = NA_real_,
                  denom_unweighted = NA_real_,
                  denom_weighted = NA_real_,
                  n_eff = NA_real_,
                  deff = NA_real_,
                  group_name = group_value,
                  note = private$..phr_txt("unknown calculation type")
                )
              }
            },
            on_error = "warn",
            origin = paste0(origin, ":", indicator),
            hint = paste(
              private$..phr_txt("Check variable"),
              var_name,
              private$..phr_txt("and denominator"),
              denom_var,
              private$..phr_txt("if applicable.")
            )
          )

          # Add traceability columns and reorder to canonical column order:
          # plan_row, variable, indicator_name, indicator_unit, group_name,
          # disaggregation_value, calculation, point.estimate, lower_ci,
          # upper_ci, ci_method, n_unweighted, n_weighted, denom_unweighted,
          # denom_weighted, n_eff, deff, note
          result_i$plan_row <- i
          result_i$disaggregation_value <- group_value
          result_i$calculation <- calc_type

          col_order <- c(
            "plan_row",
            "variable",
            "indicator_name",
            "indicator_unit",
            "group_name",
            "disaggregation_value",
            "calculation",
            "point.estimate",
            "lower_ci",
            "upper_ci",
            "ci_method",
            "n_unweighted",
            "n_weighted",
            "denom_unweighted",
            "denom_weighted",
            "n_eff",
            "deff",
            "note"
          )
          present <- col_order[col_order %in% names(result_i)]
          extra <- setdiff(names(result_i), col_order)
          result_i[c(present, extra)]
        }

        # --- Handle disaggregated analysis
        if (!is.null(disagg) && disagg %in% names(design$variables)) {
          group_levels <- unique(na.omit(design$variables[[disagg]]))
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = origin,
            message = paste(
              private$..phr_txt("Disaggregating by:"),
              disagg,
              "(",
              length(group_levels),
              private$..phr_txt("groups )")
            )
          )

          group_results <- purrr::map_dfr(group_levels, function(g) {
            subset_design <- tryCatch(
              subset(design, design$variables[[disagg]] == g),
              error = function(e) {
                phrutils::phr_warning(
                  origin,
                  paste(private$..phr_txt("Subset failed for"), disagg, "=", g)
                )
                NULL
              }
            )
            if (!is.null(subset_design)) {
              run_single_calc(subset_design, group_value = as.character(g))
            } else {
              tibble::tibble()
            }
          })

          results[[i]] <- group_results
        } else {
          results[[i]] <- run_single_calc(design, group_value = "Overall")
        }
      }

      # --- Bind and return
      out <- tryCatch(
        dplyr::bind_rows(results),
        error = function(e) {
          phrutils::phr_warning(origin, paste(private$..phr_txt("Binding failed:"), e$message))
          dplyr::tibble()
        }
      )

      private$..touch(
        log = TRUE, touch = FALSE, display = FALSE,
        name = origin,
        message = paste(private$..phr_txt("Completed"), nrow(analysis_plan), private$..phr_txt("indicators successfully."))
      )
      return(out)
    },

    # Resolve a field-name set (as returned by the pre_run_* hooks) into the
    # actual objects stored on self.
    #
    # Each element of `set` is normally a length-1 character string naming a
    # public field on self. Elements listed in `keep_as_is` are passed through
    # unchanged, as are non-character elements, allowing hooks to supply
    # objects directly.
    #
    # @param set A named list of field names (or literal objects).
    # @param keep_as_is Character vector of element names passed through as-is.
    # @return A named list of resolved objects.
    ..resolve_field_set = function(set, keep_as_is = character(0)) {
      resolved <- list()

      for (nm in names(set)) {
        val <- set[[nm]]

        if (is.null(val)) {
          next
        } else if (nm %in% keep_as_is) {
          resolved[[nm]] <- val
        } else if (is.character(val) && length(val) == 1) {
          if (!is.null(private[[val]])) {
            resolved[[nm]] <- private[[val]]
          } else if (!is.null(private[[val]])) {
            resolved[[nm]] <- private[[val]]
          }
        } else {
          resolved[[nm]] <- val
        }
      }

      resolved
    },

    # Run all quality checks for a single resolved input set.
    #
    # Executes every check in the set's quality schema against the set's data
    # and (unweighted) survey design, then generates the penalty summary
    # tables. Tables are stored in self$tables[["plausibility"]] for the
    # default single main set, or in self$tables[[set_role]][["plausibility"]]
    # when nested.
    #
    # @param inputs Named list of resolved inputs: data, quality_schema,
    #   base_survey_design, survey_design and variable_map.
    # @param set_role Character role name for this input set.
    # @param nested Logical; TRUE when results are stored under set_role.
    # @return A named list of check results.
    ..run_quality_checks_for_set = function(inputs, set_role, nested) {
      quality_schema <- inputs$quality_schema

      if (is.null(quality_schema) || nrow(quality_schema) == 0) {
        phrutils::phr_warning(
          message = private$..phr_txt(
            "No quality checks defined in schema for '{set_role}'."
          ),
          origin = private$..dataset_name
        )
        return(list())
      }

      check_data <- inputs$data
      vm <- inputs$variable_map %||% private$..variable_map %||% list()

      base_design <- inputs$base_survey_design
      if (is.null(base_design) && !is.null(check_data)) {
        base_design <- private$..phr_try(
          srvyr::as_survey_design(.data = check_data, ids = 1),
          on_error = "warn",
          origin = paste0(private$..dataset_name, "$run_quality_checks"),
          hint = paste0(
            private$..phr_txt("Could not create base (unweighted) survey design for '"),
            set_role,
            "'."
          )
        )
      }
      effective_design <- base_design %||% inputs$survey_design

      results <- list()

      for (check_name in unique(quality_schema$check_name)) {
        check <- quality_schema[
          quality_schema$check_name %in% check_name,
          ,
          drop = FALSE
        ]
        result <- private$..execute_check(
          check,
          survey_design = effective_design,
          data = check_data,
          variable_map = vm
        )
        results[[check_name]] <- result
      }

      # --- Plausibility tables
      store_tbl <- function(key, tbl) {
        if (is.null(tbl)) {
          return(invisible(NULL))
        }
        if (nested) {
          if (is.null(self$tables[[set_role]])) {
            self$tables[[set_role]] <- list()
          }
          if (is.null(self$tables[[set_role]][["plausibility"]])) {
            self$tables[[set_role]][["plausibility"]] <- list()
          }
          self$tables[[set_role]][["plausibility"]][[key]] <- tbl
        } else {
          if (is.null(self$tables[["plausibility"]])) {
            self$tables[["plausibility"]] <- list()
          }
          self$tables[["plausibility"]][[key]] <- tbl
        }
        invisible(NULL)
      }

      if (!nested && is.null(self$tables[["plausibility"]])) {
        self$tables[["plausibility"]] <- list()
      }

      results_df <- private$..results_to_table(results = results)
      penalty_tbl <- table_quality_penalty_summary(
        results_df,
        title_name = private$..phr_txt("Data Quality Penalty Summary")
      )
      store_tbl("penalty_summary", penalty_tbl)

      for (vm_role in c("enum_id", "stratum")) {
        col_name <- vm[[vm_role]]
        if (
          !is.null(col_name) &&
            nzchar(col_name) &&
            !is.null(check_data) &&
            col_name %in% names(check_data)
        ) {
          per_group_df <- private$..compute_results_by_group(
            col_name,
            data = check_data,
            quality_schema = quality_schema,
            variable_map = vm
          )
          if (!is.null(per_group_df) && nrow(per_group_df) > 0) {
            tbl_key <- paste0("penalty_summary_by_", vm_role)
            group_label <- if (vm_role == "enum_id") {
              private$..phr_txt("Enumerator ID")
            } else {
              private$..phr_txt("Stratum")
            }
            tbl_title <- if (vm_role == "enum_id") {
              private$..phr_txt("Data Quality Penalty Summary by Enumerator")
            } else {
              private$..phr_txt("Data Quality Penalty Summary by Stratum")
            }
            per_group_tbl <- table_quality_penalty_summary_by_group(
              per_group_df,
              group_col = "group_value",
              group_label = group_label,
              title_name = tbl_title
            )
            store_tbl(tbl_key, per_group_tbl)

            group_values <- sort(unique(per_group_df$group_value))
            for (gv in group_values) {
              gv_label <- as.character(gv)
              gv_safe <- gsub("[^A-Za-z0-9]", "_", gv_label)
              gv_results <- per_group_df |>
                dplyr::filter(.data$group_value == gv) |>
                dplyr::select(-"group_value")
              gv_title <- if (vm_role == "enum_id") {
                paste0(
                  private$..phr_txt("Data Quality Penalty Summary - Enumerator: "),
                  gv_label
                )
              } else {
                paste0(private$..phr_txt("Data Quality Penalty Summary - Stratum: "), gv_label)
              }
              gv_tbl_key <- paste0("penalty_summary_", vm_role, "_", gv_safe)
              gv_tbl <- table_quality_penalty_summary(
                gv_results,
                title_name = gv_title
              )
              store_tbl(gv_tbl_key, gv_tbl)
            }
          }
        }
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = paste0(private$..dataset_name, "$run_quality_checks[", set_role, "]"),
        message = private$..phr_txt(
          "Executed {length(results)} quality check(s) for set '{set_role}'."
        )
      )

      results
    },

    # Run the analysis plan for a single resolved input set.
    #
    # Executes every indicator twice: once using the set's full survey design
    # (weighted) and once using a simple unweighted design built from the
    # set's data.
    #
    # @param inputs Named list of resolved inputs: data, survey_design and
    #   data_analysis_plan.
    # @param set_role Character role name for this input set.
    # @param nested Logical; TRUE when multiple sets are being processed.
    # @param origin Character origin label for messages.
    # @return A named list with elements survey_design and base, or NULL when
    #   the set could not be analysed.
    ..run_analysis_for_set = function(inputs, set_role, nested, origin) {
      if (is.null(inputs$survey_design)) {
        if (nested) {
          phrutils::phr_warning(
            origin,
            private$..phr_txt(
              "Survey design not set for '{set_role}'. Skipping."
            )
          )
        } else {
          phrutils::phr_error(origin, private$..phr_txt("Survey design not set."))
        }
        return(NULL)
      }

      dap <- inputs$data_analysis_plan
      dap_df <- if (is.data.frame(dap)) {
        dap
      } else if (!is.null(dap) && !is.null(dap$get("..log_df"))) {
        dap$get("..log_df")
      } else {
        NULL
      }

      if (is.null(dap_df) || nrow(dap_df) == 0) {
        if (nested) {
          phrutils::phr_warning(
            origin,
            private$..phr_txt(
              "No data_analysis_plan provided for '{set_role}'. Skipping."
            )
          )
        } else {
          phrutils::phr_error(origin, private$..phr_txt("No data_analysis_plan provided."))
        }
        return(NULL)
      }

      survey_design_results <- private$..phr_try(
        private$..phr_calc_survey_from_plan(
          design = inputs$survey_design,
          analysis_plan = dap_df,
          variable_map = inputs$variable_map
        ),
        on_error = "warn",
        origin = origin,
        hint = private$..phr_txt("Verify all variables exist and analysis plan is valid.")
      )

      base_results <- NULL
      if (!is.null(inputs$data)) {
        base_design <- private$..phr_try(
          srvyr::as_survey_design(.data = inputs$data, ids = 1),
          on_error = "warn",
          origin = origin,
          hint = private$..phr_txt("Could not create base (unweighted) survey design from the set's data.")
        )

        if (!is.null(base_design)) {
          base_results <- private$..phr_try(
            private$..phr_calc_survey_from_plan(
              design = base_design,
              analysis_plan = dap_df,
              variable_map = inputs$variable_map
            ),
            on_error = "warn",
            origin = origin,
            hint = private$..phr_txt("Verify all variables exist in the base (unweighted) design.")
          )
        }
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = paste0(origin, "[", set_role, "]"),
        message = private$..phr_txt(
          "Ran {nrow(dap_df)} analysis plan row(s) for set '{set_role}': {NROW(survey_design_results)} weighted and {NROW(base_results)} unweighted result row(s)."
        )
      )

      list(
        survey_design = survey_design_results,
        base = base_results
      )
    },



    # Amend one data / variable_map / data_analysis_plan field set for
    # add_all_to_dap().
    #
    # @param set Named list with elements data, variable_map and
    #   data_analysis_plan giving public field names on self.
    # @param set_name Character; label for the set (used in messages).
    # @param origin Character; origin label for messages/warnings.
    # @return Invisibly NULL.
    ..add_all_to_dap_single = function(set, set_name, origin) {
      if (
        !is.list(set) ||
          is.null(set$data) ||
          is.null(set$variable_map) ||
          is.null(set$data_analysis_plan)
      ) {
        phrutils::phr_warning(
          origin,
          paste0(
            private$..phr_txt("Field set '"),
            set_name,
            private$..phr_txt("' must contain 'data', 'variable_map' and 'data_analysis_plan' field names. Skipping.")
          )
        )
        return(invisible(NULL))
      }

      df <- self$get(field = set$data)
      if (is.null(df) || !is.data.frame(df) || ncol(df) == 0) {
        phrutils::phr_warning(
          origin,
          paste0(
            private$..phr_txt("Field set '"),
            set_name,
            private$..phr_txt("': field '"),
            set$data,
            private$..phr_txt("' is not a non-empty data frame. Skipping.")
          )
        )
        return(invisible(NULL))
      }

      vm <- self$get(field = set$variable_map) %||% list()

      if (is.null(self$get(field = set$data_analysis_plan))) {
        self$set(field = set$data_analysis_plan, value = QuantDataAnalysisPlanLog$new())
      }
      dap <- self$get(field = set$data_analysis_plan)

      status <- private$..classify_columns_for_dap(df, vm, dap)

      private$..touch(
        log = TRUE, touch = FALSE, display = FALSE,
        name = origin,
        message = paste0(
          private$..phr_txt("Field set '"),
          set_name,
          "': ",
          length(status$all_cols),
          private$..phr_txt(" column(s) in data. "),
          length(status$in_both),
          private$..phr_txt(" already in variable_map and data_analysis_plan ("),
          paste(status$in_both, collapse = ", "),
          "); ",
          length(status$in_map_not_dap),
          private$..phr_txt(" in variable_map only ("),
          paste(status$in_map_not_dap, collapse = ", "),
          "); ",
          length(status$in_neither),
          private$..phr_txt(" in neither ("),
          paste(status$in_neither, collapse = ", "),
          ")."
        )
      )

      # Resolve a valid stratum column (if defined in the variable_map) so
      # newly added rows can be replicated with stratum as disaggregation.
      stratum_col <- vm[["stratum"]]
      if (
        !is.character(stratum_col) ||
          length(stratum_col) != 1 ||
          !nzchar(stratum_col) ||
          !stratum_col %in% names(df)
      ) {
        stratum_col <- NULL
      }

      n_dap_before <- NROW(dap$get("..log_df"))

      add_with_stratum <- function(indicator_name, guess, col) {
        dap$add_indicator(
          indicator_name = indicator_name,
          calculation = guess$calculation,
          var_name = col,
          multiplier = guess$multiplier,
          indicator_unit = guess$indicator_unit
        )
        if (!is.null(stratum_col) && !identical(col, stratum_col)) {
          dap$add_indicator(
            indicator_name = indicator_name,
            calculation = guess$calculation,
            var_name = col,
            disaggregation = stratum_col,
            multiplier = guess$multiplier,
            indicator_unit = guess$indicator_unit
          )
        }
      }

      # (c) In variable_map but not in the data_analysis_plan: add to the
      #     plan using the existing variable_map reference.
      for (col in status$in_map_not_dap) {
        guess <- private$..guess_dap_calculation(df[[col]])
        if (is.null(guess)) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = origin,
            message = paste0(
              private$..phr_txt("Skipping column '"),
              col,
              private$..phr_txt("' (character with > 20 unique values; likely metadata or uuid).")
            )
          )
          next
        }
        add_with_stratum(status$map_roles[[col]], guess, col)
      }

      # (d) In neither: add as a novel variable_map entry keyed by the
      #     column name, then add to the data_analysis_plan.
      for (col in status$in_neither) {
        # Skip flag_ columns
        if (startsWith(col, "flag_")) {
          next
        }
        guess <- private$..guess_dap_calculation(df[[col]])
        if (is.null(guess)) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = origin,
            message = paste0(
              private$..phr_txt("Skipping column '"),
              col,
              private$..phr_txt("' (character with > 20 unique values; likely metadata or uuid).")
            )
          )
          next
        }
        vm[[col]] <- col
        add_with_stratum(col, guess, col)
      }

      self$set(field = set$variable_map, value = vm)

      private$..touch(
        log = TRUE,
        touch = TRUE,
        name = paste0(origin, "[", set_name, "]"),
        message = private$..phr_txt(
          "Added {NROW(dap$get('..log_df')) - n_dap_before} indicator row(s) to the data analysis plan for field set '{set_name}'."
        )
      )

      invisible(NULL)
    },

    # Classify data columns by their presence in the variable_map and the
    # data_analysis_plan.
    #
    # @param df Data frame whose columns should be classified.
    # @param variable_map Named list mapping canonical roles to column names.
    # @param dap QuantDataAnalysisPlanLog object (or NULL).
    # @return A list with elements all_cols, in_both, in_map_not_dap,
    #   in_neither, and map_roles (named list of column name -> canonical role).
    ..classify_columns_for_dap = function(df, variable_map, dap) {
      all_cols <- names(df)

      map_roles <- list()
      for (role in names(variable_map)) {
        cols <- variable_map[[role]]
        if (is.null(cols)) {
          next
        }
        for (col in as.character(cols)) {
          if (nzchar(col) && is.null(map_roles[[col]])) {
            map_roles[[col]] <- role
          }
        }
      }

      dap_vars <- character(0)
      if (!is.null(dap)) {
        dap_df <- dap$get("..log_df")
        if (
          !is.null(dap_df) &&
            nrow(dap_df) > 0 &&
            "var_name" %in% names(dap_df)
        ) {
          dap_vars <- unique(dap_df$var_name)
          dap_vars <- dap_vars[!is.na(dap_vars)]
        }
      }

      in_map <- all_cols[all_cols %in% names(map_roles)]
      in_dap <- all_cols[all_cols %in% dap_vars]
      in_both <- intersect(in_map, in_dap)
      in_map_not_dap <- setdiff(in_map, in_dap)
      in_neither <- setdiff(all_cols, union(in_map, in_dap))

      list(
        all_cols = all_cols,
        in_both = in_both,
        in_map_not_dap = in_map_not_dap,
        in_neither = in_neither,
        map_roles = map_roles
      )
    },

    # Best-guess the calculation type for a data column.
    #
    # Rules:
    # * numeric (or safely coercible to numeric) with only 0/1 values -> prop
    # * numeric (or safely coercible to numeric) beyond 0/1           -> mean
    # * character with comma- or space-separated values -> select_multiple_cat
    # * character otherwise                             -> cat
    # * character, not comma/space separated, with more than 20 unique
    #   values (likely metadata or uuid fields)         -> NULL (skip)
    #
    # @param values Vector of column values.
    # @return A list with elements calculation, multiplier, indicator_unit,
    #   or NULL when the column should be skipped.
    ..guess_dap_calculation = function(values) {
      # Skip date/time columns entirely
      if (inherits(values, c("Date", "POSIXct", "POSIXt"))) {
        return(NULL)
      }

      cat_guess <- list(
        calculation = "cat",
        multiplier = 100,
        indicator_unit = "%"
      )

      if (is.list(values)) {
        # List columns hold multiple values per row, so they are treated as
        # select-multiple categorical variables.
        return(list(
          calculation = "select_multiple_cat",
          multiplier = 100,
          indicator_unit = "%"
        ))
      }

      vals <- values[!is.na(values)]
      if (length(vals) == 0) {
        return(cat_guess)
      }

      vals_chr <- trimws(as.character(vals))
      vals_chr <- vals_chr[nzchar(vals_chr)]
      if (length(vals_chr) == 0) {
        return(cat_guess)
      }

      # Skip geopoint-style values: four space-separated numeric fields
      if (
        all(grepl(
          "^\\s*-?\\d+(\\.\\d+)?(\\s+-?\\d+(\\.\\d+)?){3}\\s*$",
          vals_chr
        ))
      ) {
        return(NULL)
      }

      vals_num <- suppressWarnings(as.numeric(vals_chr))
      if (!anyNA(vals_num)) {
        if (all(vals_num %in% c(0, 1))) {
          return(list(
            calculation = "prop",
            multiplier = 100,
            indicator_unit = "%"
          ))
        }
        return(list(
          calculation = "mean",
          multiplier = 1,
          indicator_unit = "score"
        ))
      }

      if (any(grepl("[ ,]", vals_chr))) {
        return(list(
          calculation = "select_multiple_cat",
          multiplier = 100,
          indicator_unit = "%"
        ))
      }

      if (length(unique(vals_chr)) > 20) {
        return(NULL)
      }

      cat_guess
    },

    # Resolve @ references in test_params into concrete values for do.call()
    #
    # @param func_args Named list; positional/named args accumulated so far.
    # @param test_params Named list of raw parameter values (may contain @-refs).
    # @param out_name Character; output name used in warning messages.
    # @param skip_results_table Logical; if TRUE, @results_table entries are
    #   skipped as named args (they were already handled as first positional arg).
    # @param variable_map Named list mapping canonical roles to column names.
    #   Defaults to private$..variable_map. Subclasses holding several datasets (e.g.
    #   linked roster / deaths) must pass the map belonging to the input set
    #   being processed, otherwise @variable_map$ references resolve against the
    #   wrong dataset's columns.
    # @param value_map Named list of value mappings for the input set being
    #   processed. Defaults to private$..value_map; linked datasets must pass
    #   their own map so @value_map$ references resolve correctly.
    # @param variable_label,value_label Named lists of labels for the input
    #   set being processed. Default to the private household labels.
    # @return Updated func_args list.
    ..resolve_output_params = function(
      func_args,
      test_params,
      out_name,
      skip_results_table = FALSE,
      variable_map = NULL,
      value_map = NULL,
      variable_label = NULL,
      value_label = NULL
    ) {
      variable_map <- variable_map %||% private$..variable_map %||% list()
      value_map <- value_map %||% private$..value_map %||% list()
      variable_label <- variable_label %||% private$..variable_label %||% list()
      value_label <- value_label %||% private$..value_label %||% list()

      for (arg_name in names(test_params)) {
        arg_value <- test_params[[arg_name]]

        # c(...) vector format
        if (is.character(arg_value) && grepl("^c\\(", arg_value)) {
          vec_content <- sub("^c\\(", "", sub("\\)$", "", arg_value))
          vec_elements <- private$..parse_indicator_arguments(vec_content)

          resolved_elements <- character()
          for (elem in vec_elements) {
            elem <- trimws(elem)
            if (grepl("^@variable_map\\$", elem)) {
              role <- sub("^@variable_map\\$", "", elem)
              resolved <- variable_map[[role]]
              if (!is.null(resolved)) {
                resolved_elements <- c(resolved_elements, resolved)
              } else {
                phrutils::phr_warning(
                  message = private$..phr_txt(
                    "Variable map role '{role}' not found in vector argument '{arg_name}' for output '{out_name}'."
                  ),
                  origin = private$..dataset_name
                )
              }
            } else if (grepl("^@value_map\\$", elem)) {
              parts <- strsplit(sub("^@value_map\\$", "", elem), "\\$")[[1]]
              if (length(parts) >= 1) {
                role <- parts[1]
                if (!is.null(value_map[[role]])) {
                  if (length(parts) == 2) {
                    resolved <- value_map[[role]][[parts[2]]]
                    if (!is.null(resolved)) {
                      resolved_elements <- c(resolved_elements, resolved)
                    }
                  } else {
                    resolved_elements <- c(
                      resolved_elements,
                      unlist(value_map[[role]], use.names = FALSE)
                    )
                  }
                }
              }
            } else if (grepl("^@variable_label\\$", elem)) {
              role <- sub("^@variable_label\\$", "", elem)
              resolved <- variable_label[[role]]
              if (!is.null(resolved)) {
                resolved_elements <- c(resolved_elements, resolved)
              } else {
                phrutils::phr_warning(
                  message = private$..phr_txt(
                    "Variable label role '{role}' not found in vector argument '{arg_name}' for output '{out_name}'."
                  ),
                  origin = private$..dataset_name
                )
              }
            } else if (grepl("^@value_label\\$", elem)) {
              parts <- strsplit(sub("^@value_label\\$", "", elem), "\\$")[[1]]
              if (length(parts) >= 1) {
                role <- parts[1]
                if (!is.null(value_label[[role]])) {
                  if (length(parts) == 2) {
                    resolved <- value_label[[role]][[parts[2]]]
                    if (!is.null(resolved)) {
                      resolved_elements <- c(resolved_elements, resolved)
                    } else {
                      phrutils::phr_warning(
                        message = private$..phr_txt(
                          "Value label '{elem}' not found in vector argument '{arg_name}' for output '{out_name}'."
                        ),
                        origin = private$..dataset_name
                      )
                    }
                  } else {
                    resolved_elements <- c(
                      resolved_elements,
                      unlist(value_label[[role]], use.names = FALSE)
                    )
                  }
                } else {
                  phrutils::phr_warning(
                    message = private$..phr_txt(
                      "Value label role '{role}' not found in vector argument '{arg_name}' for output '{out_name}'."
                    ),
                    origin = private$..dataset_name
                  )
                }
              }
            } else {
              resolved_elements <- c(
                resolved_elements,
                gsub("^['\"]|['\"]$", "", elem)
              )
            }
          }

          numeric_attempt <- suppressWarnings(as.numeric(resolved_elements))
          if (length(resolved_elements) > 0 && !any(is.na(numeric_attempt))) {
            func_args[[arg_name]] <- numeric_attempt
          } else if (
            length(resolved_elements) > 0 &&
              all(toupper(resolved_elements) %in% c("TRUE", "FALSE"))
          ) {
            func_args[[arg_name]] <- as.logical(resolved_elements)
          } else {
            func_args[[arg_name]] <- resolved_elements
          }
        } else if (
          is.character(arg_value) && grepl("^@variable_label\\$", arg_value)
        ) {
          role <- sub("^@variable_label\\$", "", arg_value)
          resolved <- variable_label[[role]]
          if (!is.null(resolved)) {
            func_args[[arg_name]] <- resolved
          } else {
            phrutils::phr_warning(
              message = private$..phr_txt(
                "Variable label role '{role}' not found for output '{out_name}'. Skipping argument '{arg_name}'."
              ),
              origin = private$..dataset_name
            )
          }
        } else if (is.character(arg_value) && arg_value == "@results_table") {
          if (!skip_results_table) {
            func_args[[arg_name]] <- private$..results_to_table()
          }
          # else: already handled as first positional arg in run_outputs
        } else if (
          is.character(arg_value) && grepl("^@value_label\\$", arg_value)
        ) {
          parts <- strsplit(sub("^@value_label\\$", "", arg_value), "\\$")[[1]]
          if (length(parts) >= 1) {
            role <- parts[1]
            if (!is.null(value_label[[role]])) {
              resolved <- if (length(parts) == 2) {
                value_label[[role]][[parts[2]]]
              } else {
                value_label[[role]]
              }
              if (is.null(resolved)) {
                phrutils::phr_warning(
                  message = private$..phr_txt(
                    "Value label reference '{arg_value}' not found for output '{out_name}'. Argument '{arg_name}' left unresolved."
                  ),
                  origin = private$..dataset_name
                )
              }
              func_args[[arg_name]] <- resolved %||% arg_value
            } else {
              phrutils::phr_warning(
                message = private$..phr_txt(
                  "Value label role '{role}' not found for output '{out_name}'. Argument '{arg_name}' left unresolved."
                ),
                origin = private$..dataset_name
              )
              func_args[[arg_name]] <- arg_value
            }
          }
        } else if (
          is.character(arg_value) && grepl("^@variable_map\\$", arg_value)
        ) {
          role <- sub("^@variable_map\\$", "", arg_value)
          resolved <- variable_map[[role]]
          if (!is.null(resolved)) func_args[[arg_name]] <- resolved
        } else if (
          is.character(arg_value) && grepl("^@value_map\\$", arg_value)
        ) {
          parts <- strsplit(sub("^@value_map\\$", "", arg_value), "\\$")[[1]]
          if (length(parts) >= 1) {
            role <- parts[1]
            if (!is.null(value_map[[role]])) {
              resolved <- if (length(parts) == 2) {
                value_map[[role]][[parts[2]]]
              } else {
                value_map[[role]]
              }
              if (is.null(resolved)) {
                phrutils::phr_warning(
                  message = private$..phr_txt(
                    "Value map reference '{arg_value}' not found for output '{out_name}'. Argument '{arg_name}' left unresolved."
                  ),
                  origin = private$..dataset_name
                )
              }
              func_args[[arg_name]] <- resolved %||% arg_value
            } else {
              phrutils::phr_warning(
                message = private$..phr_txt(
                  "Value map role '{role}' not found for output '{out_name}'. Argument '{arg_name}' left unresolved."
                ),
                origin = private$..dataset_name
              )
              func_args[[arg_name]] <- arg_value
            }
          }
        } else {
          if (is.character(arg_value)) {
            arg_value <- gsub("^['\"]|['\"]$", "", arg_value)
          }
          func_args[[arg_name]] <- arg_value
        }
      }

      return(func_args)
    },

    # Parse indicator arguments string respecting parentheses and quoted strings
    #
    # Internal helper to split argument strings like "arg1=val1,arg2=c(a,b,c),arg3=val3"
    # properly by respecting parentheses and quoted strings so that c(...) vectors
    # and quoted values containing commas are not split incorrectly.
    #
    # This function is intentionally called twice during indicator processing:
    # 1. First call: Parse the full argument string into individual argument pairs
    # 2. Second call: Parse the content inside c(...) vectors into individual elements
    # This two-stage parsing is necessary because arguments and vector elements have
    # different semantic meanings and resolution rules.
    #
    # @param arg_string Character string containing arguments
    # @return Character vector of argument pairs
    # @keywords internal
    ..parse_indicator_arguments = function(arg_string) {
      if (is.null(arg_string) || is.na(arg_string) || arg_string == "") {
        return(character(0))
      }

      result <- character(0)
      current_arg <- ""
      paren_depth <- 0L
      in_quote <- FALSE
      quote_char <- ""
      chars <- strsplit(arg_string, "")[[1]]

      for (char in chars) {
        if (in_quote) {
          current_arg <- paste0(current_arg, char)
          if (char == quote_char) {
            in_quote <- FALSE
            quote_char <- ""
          }
        } else if (char %in% c('"', "'")) {
          in_quote <- TRUE
          quote_char <- char
          current_arg <- paste0(current_arg, char)
        } else if (char == "(") {
          paren_depth <- paren_depth + 1L
          current_arg <- paste0(current_arg, char)
        } else if (char == ")") {
          paren_depth <- paren_depth - 1L
          current_arg <- paste0(current_arg, char)
        } else if (char == "," && paren_depth == 0L) {
          # This is a separator between arguments, not within a vector or quoted string
          if (nchar(current_arg) > 0) {
            result <- c(result, trimws(current_arg))
            current_arg <- ""
          }
        } else {
          current_arg <- paste0(current_arg, char)
        }
      }

      # Add the last argument
      if (nchar(current_arg) > 0) {
        result <- c(result, trimws(current_arg))
      }

      result
    },


    # Build a DAP tibble from an analysis schema, resolving canonical variable names.
    #
    # Translates each \code{var_name} and \code{denom_var} in \code{analysis_schema}
    # through \code{variable_map}, then keeps only indicators whose resolved columns
    # are present in \code{available_vars}.
    #
    # @param analysis_schema A tibble with analysis schema columns.
    # @param variable_map Named list mapping canonical names to actual column names.
    # @param available_vars Character vector of column names available in the target dataset.
    # @param dataset_label Character label used in the returned issues tibble (e.g. "roster").
    # @return A named list with elements \code{dap_df} (tibble) and \code{issues} (tibble).
    ..build_dap_from_schema = function(analysis_schema, variable_map, available_vars,
                                       dataset_label = "dataset") {

      if (is.null(analysis_schema)) {
        phrutils::phr_warning(
          paste0(private$..dataset_name, "$build_dap_from_schema"),
          paste0("No analysis schema loaded for ", dataset_label, "; returning empty analysis plan.")
        )
        return(list(
          dap_df = tibble::tibble(
            indicator_name = character(), calculation = character(),
            var_name = character(), denom_var = character(),
            disaggregation = character(), multiplier = numeric(),
            indicator_unit = character()
          ),
          issues = tibble::tibble(dataset = character(), indicator_name = character(), issue = character())
        ))
      }

      vm <- variable_map %||% list()

      translate_var <- function(canonical_name) {
        if (is.null(canonical_name) || is.na(canonical_name)) return(NA_character_)
        if (canonical_name %in% names(vm)) {
          actual <- vm[[canonical_name]]
          if (!is.null(actual) && nzchar(actual)) return(actual)
        }
        return(canonical_name)
      }

      schema_valid <- analysis_schema |>
        dplyr::mutate(
          var_name_actual  = purrr::map_chr(.data$var_name,  translate_var),
          denom_var_actual = purrr::map_chr(.data$denom_var, translate_var),
          var_exists       = .data$var_name_actual %in% available_vars,
          denom_exists     = ifelse(
            !is.na(.data$denom_var_actual),
            .data$denom_var_actual %in% available_vars,
            TRUE
          )
        ) |>
        dplyr::mutate(include = .data$var_exists & .data$denom_exists)

      issues <- schema_valid |>
        dplyr::filter(!.data$include) |>
        dplyr::transmute(
          dataset        = dataset_label,
          indicator_name = .data$indicator_name,
          issue = paste0(
            "Missing variable(s): ",
            ifelse(!.data$var_exists,
                   paste0(.data$var_name, " (maps to: ", .data$var_name_actual, ")"),
                   ""),
            ifelse(!.data$denom_exists & !is.na(.data$denom_var),
                   paste0(", ", .data$denom_var, " (maps to: ", .data$denom_var_actual, ")"),
                   "")
          )
        )

      dap_df <- schema_valid |>
        dplyr::filter(.data$include) |>
        dplyr::transmute(
          indicator_name = .data$indicator_name,
          calculation    = .data$calculation,
          var_name       = .data$var_name_actual,
          denom_var      = .data$denom_var_actual,
          disaggregation = .data$disaggregation,
          multiplier     = .data$multiplier,
          indicator_unit = .data$indicator_unit
        )

      list(dap_df = dap_df, issues = issues)
    },

    # @description Add an indicator to the data analysis plan
    # @param indicator_name Character; human-readable label for the indicator.
    # @param calculation Character; one of "prop", "mean", "median", "ratio", or "categorical".
    # @param var_name Character; dataset column name for the primary variable.
    # @param denom_var Character or NULL; denominator column name.
    # @param disaggregation Character or NULL; column name to use for stratified analysis.
    # @param multiplier Numeric; scale factor for the point estimate.
    # @param indicator_unit Character; unit label.
    # @param high_design_complexity Logical; reserved for future use.
    # @param note Character or NULL; optional free-text note.
    # @return Invisibly returns self.
    ..add_indicator_dap = function(
    indicator_name,
    calculation,
    var_name,
    denom_var = NULL,
    disaggregation = NULL,
    multiplier = 100,
    indicator_unit = "%",
    high_design_complexity = FALSE,
    note = NULL
    ) {
      origin <- paste0(private$..dataset_name, "DataAnalytics$add_indicator_dap")

      private$..phr_try(
        {
          private$..data_analysis_plan$add_indicator(
            indicator_name = indicator_name,
            calculation = calculation,
            var_name = var_name,
            denom_var = denom_var %||% NA_character_,
            disaggregation = disaggregation %||% NA_character_,
            multiplier = multiplier,
            indicator_unit = indicator_unit
          )
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = origin,
            message = paste(private$..phr_txt("Added indicator:"), indicator_name)
          )
        },
        on_error = "warn",
        origin = origin,
        hint = private$..phr_txt("Check variable names and calculation type.")
      )
    },

    # @description Remove an indicator from the data analysis plan
    # @param indicator_name Character; label of the indicator to remove.
    # @return Invisibly returns self.
    ..remove_indicator_dap = function(indicator_name) {
      origin <- paste0(private$..dataset_name, "DataAnalytics$remove_indicator_dap")

      private$..phr_try(
        {
          if (
            is.null(private$..data_analysis_plan) ||
            nrow(private$..data_analysis_plan$get("..log_df")) == 0
          ) {
            phrutils::phr_warning(origin, private$..phr_txt("No data_analysis_plan loaded."))
            return(invisible(self))
          }
          dap_df <- private$..data_analysis_plan$get("..log_df")
          private$..data_analysis_plan$set(
            field = "..log_df",
            value = dap_df[dap_df$indicator_name != indicator_name, ]
          )
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = origin,
            message = paste(private$..phr_txt("Removed indicator:"), indicator_name)
          )
        },
        on_error = "warn",
        origin = origin,
        hint = private$..phr_txt("Ensure indicator_name exists in data_analysis_plan.")
      )
    },

    # Create a proper survey design for an arbitrary data frame using variable_map.
    #
    # Applies the same logic as \code{create_survey_design()} (which operates on
    # \code{private$..data} and \code{private$..variable_map}) but accepts any data frame and
    # variable map. Reads \code{cluster_id_numeric} / \code{cluster_id},
    # \code{weight}, \code{stratum}, and \code{fpc} from \code{variable_map} and
    # builds an \code{srvyr} survey design accordingly. Falls back to a simple
    # random sample (\code{ids = 1}) when none of those columns are present.
    #
    # @param data A data frame for the linked dataset.
    # @param variable_map Named list mapping canonical names to actual column names.
    # @param origin Character; caller label used in log/warning messages.
    # @return An \code{srvyr} survey design object, or NULL on failure.
    ..create_survey_design_for_dataset = function(data, variable_map, origin = NULL) {

      origin <- origin %||% paste0(private$..dataset_name, "$.create_survey_design_for_dataset")

      if (is.null(data) || nrow(data) == 0) {
        phrutils::phr_warning(origin, private$..phr_txt("No data available to create survey design for linked dataset."))
        return(NULL)
      }

      vm        <- variable_map %||% list()
      data_cols <- names(data)

      cluster_col <- vm[["cluster_id_numeric"]]
      if (is.null(cluster_col) || !cluster_col %in% data_cols) {
        cluster_col <- vm[["cluster_id"]]
      }
      if (is.null(cluster_col) || !cluster_col %in% data_cols) {
        cluster_col <- NULL
      }

      weight_col <- vm[["weight"]]
      if (is.null(weight_col) || !weight_col %in% data_cols) weight_col <- NULL

      strata_col <- vm[["stratum"]]
      if (is.null(strata_col) || !strata_col %in% data_cols) strata_col <- NULL

      fpc_col    <- vm[["fpc"]]
      if (is.null(fpc_col) || !fpc_col %in% data_cols) fpc_col <- NULL

      if (is.null(cluster_col)) {
        private$..touch(log = TRUE, touch = FALSE, display = FALSE, name = origin, message = private$..phr_txt("No cluster column found for linked dataset; using ids = 1 (simple random sample design)."))
      }

      ids_sym    <- if (!is.null(cluster_col)) rlang::sym(cluster_col) else 1
      strata_sym <- if (!is.null(strata_col))  rlang::sym(strata_col)  else NULL
      weight_sym <- if (!is.null(weight_col))  rlang::sym(weight_col)  else NULL
      fpc_sym    <- if (!is.null(fpc_col))     rlang::sym(fpc_col)     else NULL

      design <- private$..phr_try(
        srvyr::as_survey_design(
          .data   = data,
          ids     = !!ids_sym,
          strata  = !!strata_sym,
          weights = !!weight_sym,
          fpc     = !!fpc_sym,
          nest    = TRUE
        ),
        on_error = "warn",
        origin   = origin,
        hint     = private$..phr_txt("Check that cluster_id_numeric (or cluster_id) and weight columns contain valid data in the linked dataset.")
      )

      if (!is.null(design)) {
        private$..touch(log = TRUE, touch = FALSE, display = FALSE, name = origin, message = "Survey design created successfully for linked dataset.")
      }

      design
    }
  )
)
