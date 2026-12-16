#' QualDataAnalytics: Qualitative Data Analytics Class
#'
#' @description
#' An \code{Asset} subclass that wraps a qualitative \code{Data} object
#' (e.g. \code{KeyInformantData}, \code{ObservationData}) together with a
#' \code{Framework}, a \code{QualDataAnalysisPlanLog} and a
#' \code{QuantDataAnalysisPlanLog}.
#'
#' On initialization the passed data (via its variable map and labels) is used
#' to populate the long-form qualitative data analysis plan (qual DAP), whose
#' \code{primary_code}, \code{secondary_code} and \code{tertiary_code} columns
#' take framework sub-pillar values. Default codes are drawn from the
#' \code{qual_dap_schema} xlsx in \code{inst/resources}.
#'
#' \code{run_analysis()} produces simple unweighted frequency results for
#' closed-ended questions listed in the data analysis plan, and
#' \code{run_outputs()} turns them into flextables and ggplot bar charts.
#' There are no quality-check methods for this class.
#'
#' @field visualizations Named list of ggplot objects (after \code{run_outputs()}).
#' @field tables Named list of flextable objects (after \code{run_outputs()}).
#'
#' @seealso [DataAnalytics], [QualDataAnalysisPlanLog], [Framework]
#' @export
QualDataAnalytics <- R6::R6Class(
  classname = "QualDataAnalytics",
  inherit = Asset,

  public = list(

    visualizations = NULL,
    tables = NULL,

    #' @description
    #' Initialize a new QualDataAnalytics object.
    #'
    #' @param data A data frame (standardized or clean data)
    #' @param framework A \code{Framework} object (required)
    #' @param dap Optional \code{QuantDataAnalysisPlanLog} or data frame of
    #'   closed-ended indicators; auto-generated from the data if NULL
    #' @param qual_dap Optional \code{QualDataAnalysisPlanLog}; auto-populated
    #'   from the data if NULL
    #' @param parent_data_object The Data object that generated this object
    #' @param dataset_name Name for this analytics object
    #' @param data_stage_name Name of the data stage
    #' @param data_hash Hash of the data from the parent Data object
    #' @param variable_map,value_map,variable_label,value_label Maps and labels from the Data object
    #' @param qual_dap_schema Optional data frame overriding the default qual DAP schema
    #' @return A new QualDataAnalytics object
    initialize = function(
      data = NULL,
      framework = NULL,
      dap = NULL,
      qual_dap = NULL,
      parent_data_object = NULL,
      dataset_name = "QualDataAnalytics",
      data_stage_name = NULL,
      data_hash = NULL,
      variable_map = NULL,
      value_map = NULL,
      variable_label = NULL,
      value_label = NULL,
      qual_dap_schema = NULL
    ) {
      super$initialize(name = dataset_name)

      private$..phr_try({

        if (is.null(framework) || !inherits(framework, "Framework")) {
          phrutils::phr_error(
            message = "A Framework object must be supplied to QualDataAnalytics.",
            origin = paste0(dataset_name, "$initialize"),
            hint = "Pass a Framework object (or subclass) as `framework`."
          )
        }
        if (!is.null(data) && !is.data.frame(data)) {
          phrutils::phr_error(
            message = "`data` must be a data frame.",
            origin = paste0(dataset_name, "$initialize")
          )
        }

        private$..framework <- framework
        private$..data <- data
        private$..parent_data_object <- parent_data_object
        private$..dataset_name <- dataset_name
        private$..data_stage_name <- data_stage_name
        private$..data_hash <- data_hash
        private$..variable_map <- variable_map %||% list()
        private$..value_map <- value_map %||% list()
        private$..variable_label <- variable_label %||% list()
        private$..value_label <- value_label %||% list()
        private$..qual_dap_schema <- qual_dap_schema %||% private$..load_qual_dap_schema()

        private$..initialize_qual_dap(qual_dap)
        private$..initialize_quant_dap(dap)

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(dataset_name, "$initialize"),
          message = private$..phr_txt("QualDataAnalytics {dataset_name} initialized.")
        )
      },
      on_error = "abort",
      origin = paste0(dataset_name, "$initialize"))

      invisible(self)
    },

    #' @description
    #' Set the framework codes of a variable in the qual DAP.
    #'
    #' @param variable Variable name in the qual DAP
    #' @param primary_code,secondary_code,tertiary_code Framework codes
    #' @return Invisibly returns self.
    set_codes = function(variable,
                         primary_code = NA_character_,
                         secondary_code = NA_character_,
                         tertiary_code = NA_character_) {
      private$..qual_dap$set_codes(
        variable = variable,
        primary_code = primary_code,
        secondary_code = secondary_code,
        tertiary_code = tertiary_code
      )
      invisible(self)
    },

    #' @description
    #' Run unweighted analysis of the closed-ended questions in the data
    #' analysis plan.
    #'
    #' @param data_stage Unused placeholder kept for pattern consistency; the
    #'   data passed at construction is analysed.
    #' @return Invisibly returns self; results are stored in
    #'   \code{get(field = "..analysis_results")}.
    run_analysis = function(data_stage = NULL) {
      private$..phr_try({
        df <- private$..data
        plan <- private$..data_analysis_plan$get(field = "..log_df")
        qdap <- private$..qual_dap$get(field = "..log_df")

        if (is.null(df) || is.null(plan) || nrow(plan) == 0) {
          phrutils::phr_warning(
            private$..dataset_name,
            "No data or no data analysis plan available; nothing to analyse."
          )
          private$..analysis_results <- list(base = list())
          return(invisible(self))
        }

        results <- list()
        for (i in seq_len(nrow(plan))) {
          row <- plan[i, ]
          res <- private$..run_analysis_for_row(row, df, qdap)
          if (!is.null(res)) results[[row$indicator_name]] <- res
        }

        private$..analysis_results <- list(base = results)
        private$..touch(
          log = TRUE, touch = TRUE, display = FALSE,
          name = paste0(private$..dataset_name, "$run_analysis"),
          message = private$..phr_txt("Analysed {length(results)} indicator(s) (unweighted).")
        )
      },
      on_error = "abort",
      origin = paste0(private$..dataset_name, "$run_analysis"))
      invisible(self)
    },

    #' @description
    #' Produce a flextable and a ggplot bar chart per analysed indicator.
    #'
    #' @param language Language used for labels (\code{"en"}, \code{"fr"} or
    #'   \code{"ar"}); currently labels held in the Data object are used as-is.
    #' @return Invisibly returns self; outputs are in \code{tables} and
    #'   \code{visualizations}.
    run_outputs = function(language = "en") {
      private$..phr_try({
        results <- private$..analysis_results$base
        if (is.null(results) || length(results) == 0) {
          phrutils::phr_warning(
            private$..dataset_name,
            "No analysis results available; run run_analysis() first."
          )
          return(invisible(self))
        }

        tbls <- list()
        plots <- list()
        for (nm in names(results)) {
          res <- results[[nm]]
          if (!is.data.frame(res) || nrow(res) == 0) next
          tbls[[nm]] <- private$..make_table(res, nm)
          plots[[nm]] <- private$..make_plot(res, nm)
        }
        self$tables <- tbls
        self$visualizations <- plots

        private$..touch(
          log = TRUE, touch = TRUE, display = FALSE,
          name = paste0(private$..dataset_name, "$run_outputs"),
          message = private$..phr_txt("Created {length(tbls)} table(s) and {length(plots)} plot(s).")
        )
      },
      on_error = "abort",
      origin = paste0(private$..dataset_name, "$run_outputs"))
      invisible(self)
    },

    #' @description
    #' Print a short summary of the object.
    #' @return Invisibly returns self.
    summary = function() {
      qdap <- private$..qual_dap$get(field = "..log_df")
      cat("<QualDataAnalytics>", private$..dataset_name, "\n")
      cat("  Variables in qual DAP:", length(unique(qdap$variable)), "\n")
      cat("  Indicators in DAP:", nrow(private$..data_analysis_plan$get(field = "..log_df")), "\n")
      invisible(self)
    }
  ),

  private = list(

    ..framework = NULL,
    ..qual_dap = NULL,
    ..data_analysis_plan = NULL,
    ..data = NULL,
    ..parent_data_object = NULL,
    ..dataset_name = NULL,
    ..data_stage_name = NULL,
    ..data_hash = NULL,
    ..variable_map = NULL,
    ..value_map = NULL,
    ..variable_label = NULL,
    ..value_label = NULL,
    ..qual_dap_schema = NULL,
    ..analysis_results = NULL,

    ..additional_get_fields = function() {
      c(
        super$..additional_get_fields(),
        "..framework", "..qual_dap", "..data_analysis_plan", "..data",
        "..parent_data_object", "..dataset_name", "..data_stage_name",
        "..data_hash", "..variable_map", "..value_map", "..variable_label",
        "..value_label", "..qual_dap_schema", "..analysis_results"
      )
    },

    ..additional_set_fields = function() {
      c(
        super$..additional_set_fields(),
        "..qual_dap", "..data_analysis_plan", "..data", "..data_stage_name",
        "..variable_map", "..value_map", "..variable_label", "..value_label",
        "..qual_dap_schema", "..analysis_results"
      )
    },

    ..additional_call_fields = function() {
      c(
        super$..additional_call_fields(),
        "summary", "run_analysis", "run_outputs", "set_codes"
      )
    },

    ..load_qual_dap_schema = function() {
      path <- system.file("resources", "qual_dap_schema_template.xlsx", package = "phr")
      if (!nzchar(path)) {
        return(tibble::tibble(
          variable = character(), primary_code = character(),
          secondary_code = character(), tertiary_code = character()
        ))
      }
      readxl::read_excel(path, col_types = "text")
    },

    # Collect pillar and sub-pillar codes from the framework.
    ..framework_codes = function() {
      sch <- private$..framework$master_objectives_schema
      if (is.null(sch) || !is.data.frame(sch)) return(character(0))
      cols <- intersect(c("pillar", "sub_pillar"), names(sch))
      unique(as.character(stats::na.omit(unlist(sch[cols]))))
    },

    ..initialize_qual_dap = function(qual_dap = NULL) {
      if (!is.null(qual_dap)) {
        if (!inherits(qual_dap, "QualDataAnalysisPlanLog")) {
          phrutils::phr_error(
            message = "`qual_dap` must be a QualDataAnalysisPlanLog object.",
            origin = paste0(private$..dataset_name, "$initialize")
          )
        }
        private$..qual_dap <- qual_dap
        return(invisible(NULL))
      }

      log <- QualDataAnalysisPlanLog$new(
        log_name = paste0(private$..dataset_name, "_qual_dap"),
        allowed_codes = private$..framework_codes()
      )
      log$populate_from_data(
        variable_map = private$..variable_map,
        variable_label = private$..variable_label,
        value_label = private$..value_label,
        value_map = private$..value_map,
        data = private$..data,
        qual_dap_schema = private$..qual_dap_schema
      )
      private$..qual_dap <- log
      invisible(NULL)
    },

    # Closed-ended = variable with canonical values in the qual DAP.
    ..initialize_quant_dap = function(dap = NULL) {
      if (inherits(dap, "QuantDataAnalysisPlanLog")) {
        private$..data_analysis_plan <- dap
        return(invisible(NULL))
      }

      plan_log <- QuantDataAnalysisPlanLog$new(
        log_name = paste0(private$..dataset_name, "_dap")
      )

      if (is.data.frame(dap)) {
        plan_df <- dap
      } else {
        plan_df <- private$..guess_closed_ended_plan()
      }
      if (!is.null(plan_df) && nrow(plan_df) > 0) {
        plan_log$set(field = "..log_df", value = tibble::as_tibble(plan_df))
      }
      private$..data_analysis_plan <- plan_log
      invisible(NULL)
    },

    ..guess_closed_ended_plan = function() {
      qdap <- private$..qual_dap$get(field = "..log_df")
      df <- private$..data
      if (is.null(df) || nrow(qdap) == 0) return(NULL)

      closed <- unique(qdap[!is.na(qdap$value), c("variable", "column_name")])
      if (nrow(closed) == 0) return(NULL)

      calc <- vapply(seq_len(nrow(closed)), function(i) {
        x <- as.character(stats::na.omit(df[[closed$column_name[i]]]))
        if (length(x) > 0 && any(grepl("[ ,]", x))) "select_multiple_cat" else "cat"
      }, character(1))

      tibble::tibble(
        indicator_name = closed$variable,
        calculation = calc,
        var_name = closed$variable,
        denom_var = NA_character_,
        disaggregation = NA_character_,
        multiplier = 100,
        indicator_unit = "%"
      )
    },

    ..run_analysis_for_row = function(row, df, qdap) {
      var <- row$var_name
      col <- private$..variable_map[[var]] %||% var
      if (!col %in% names(df)) {
        phrutils::phr_warning(
          private$..dataset_name,
          private$..phr_txt("Column '{col}' for indicator '{row$indicator_name}' not found in data; skipped.")
        )
        return(NULL)
      }

      x <- df[[col]]
      mult <- if (is.na(row$multiplier)) 100 else row$multiplier
      calc <- row$calculation
      lab_lookup <- qdap[qdap$variable == var & !is.na(qdap$value), ]
      codes <- qdap[qdap$variable == var, c("primary_code", "secondary_code", "tertiary_code")]
      codes <- if (nrow(codes) > 0) codes[1, ] else
        tibble::tibble(primary_code = NA_character_, secondary_code = NA_character_, tertiary_code = NA_character_)

      if (calc %in% c("mean", "median")) {
        x <- suppressWarnings(as.numeric(x))
        val <- if (calc == "mean") mean(x, na.rm = TRUE) else stats::median(x, na.rm = TRUE)
        out <- tibble::tibble(
          category = calc, label = calc, n = sum(!is.na(x)),
          N = sum(!is.na(x)), value = val
        )
      } else if (calc == "prop") {
        x <- suppressWarnings(as.numeric(x))
        N <- sum(!is.na(x))
        n <- sum(x == 1, na.rm = TRUE)
        out <- tibble::tibble(category = "1", label = "Yes", n = n, N = N)
        out$value <- if (N > 0) n / N * mult else NA_real_
      } else {
        x <- as.character(x)
        x <- x[!is.na(x) & nzchar(trimws(x))]
        N <- length(x)
        if (calc == "select_multiple_cat") {
          items <- unlist(strsplit(trimws(x), "[ ,]+"))
        } else {
          items <- x
        }
        counts <- table(items)
        cats <- unique(c(lab_lookup$value, names(counts)))
        n <- vapply(cats, function(k) {
          if (k %in% names(counts)) as.integer(counts[[k]]) else 0L
        }, integer(1))
        labs <- vapply(cats, function(k) {
          hit <- lab_lookup$value_label[lab_lookup$value == k]
          if (length(hit) > 0 && !is.na(hit[1])) hit[1] else k
        }, character(1))
        out <- tibble::tibble(
          category = cats, label = unname(labs), n = unname(n), N = N
        )
        out$value <- if (N > 0) out$n / N * mult else NA_real_
      }

      out$indicator_name <- row$indicator_name
      out$variable_label <- private$..variable_label[[var]] %||% var
      out$unit <- row$indicator_unit
      out <- dplyr::bind_cols(out, codes)
      dplyr::relocate(out, "indicator_name", "variable_label")
    },

    ..make_table = function(res, title) {
      show <- res[, c("label", "n", "N", "value")]
      show$value <- round(show$value, 1)
      names(show) <- c("Response", "n", "N", paste0("Value (", res$unit[1], ")"))
      ft <- flextable::flextable(as.data.frame(show))
      ft <- flextable::set_caption(ft, caption = as.character(res$variable_label[1]))
      flextable::autofit(ft)
    },

    ..make_plot = function(res, title) {
      res$label <- factor(res$label, levels = rev(unique(res$label)))
      ggplot2::ggplot(res, ggplot2::aes(x = .data$label, y = .data$value)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(
          title = as.character(res$variable_label[1]),
          x = NULL,
          y = paste0("Value (", res$unit[1], ")")
        ) +
        ggplot2::theme_minimal()
    }
  )
)
