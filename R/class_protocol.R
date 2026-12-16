#' Protocol R6 Class
#'
#' @description
#' Base protocol class for planning, managing, validating, and reporting an
#' assessment protocol. A `Protocol` stores assessment metadata, manages a
#' collection of data collection tools, links the protocol to a conceptual
#' framework, checks coherence between framework objectives and tool indicators,
#' and prepares parameters for Quarto-based report generation.
#'
#' @details
#' `Protocol` inherits from `Document` and therefore also supports document
#' generation workflows defined by the parent class. The protocol maintains a
#' `Framework` object, a named list of `Tool` objects, metadata fields used in
#' Terms of Reference and reporting templates, and helper methods for producing
#' data analysis planning outputs.
#'
#' The class is intended to be subclassed for specific protocol types, such as
#' IPHRA protocols, where additional active bindings, Quarto parameters, tool
#' types, or reporting tables may be defined.
#'
#' @section Public fields:
#' \describe{
#'   \item{framework}{A `Framework` or subclass instance associated with the protocol.}
#'   \item{tools}{Named list of registered tool objects.}
#'   \item{valid_tool_types}{Character vector of allowed tool types.}
#'   \item{issues}{List of validation or protocol issues.}
#'   \item{issues_coherence}{List of coherence issues between framework and tools.}
#'   \item{metadata}{Named list of protocol metadata used for reporting and documentation.}
#'   \item{secondary_data}{Optional secondary data sources keyed by objective code.}
#' }
#'
#' @section Key methods:
#' \describe{
#'   \item{\code{initialize()}}{Create a new protocol object.}
#'   \item{\code{add_tools()}}{Add a tool object to the protocol.}
#'   \item{\code{remove_tools()}}{Remove a tool from the protocol safely.}
#'   \item{\code{get_tool_names()}}{Return registered tool names.}
#'   \item{\code{is_tool_included()}}{Check whether a tool is registered.}
#'   \item{\code{validate_objective_schema()}}{Validate an objective schema.}
#'   \item{\code{diagnose_coherence()}}{Check alignment between framework indicators and tool indicators.}
#'   \item{\code{get_dap_table()}}{Build a data analysis plan table for a selected tool.}
#'   \item{\code{get_quarto_params()}}{Return protocol parameters for Quarto rendering.}
#' }
#'
#' @section Active bindings:
#' \describe{
#'   \item{\code{.release_date}}{Read-only binding returning the current system date.}
#'   \item{\code{.objectives_research_questions_df}}{Returns a table of pillars, sub-pillars, objectives, and research questions linked to indicators used across tools.}
#'   \item{\code{.secondary_data_sources_df}}{Returns the framework secondary data sources table.}
#'   \item{\code{.modified_framework_svg}}{Returns a temporary SVG file path for the adjusted or master framework diagram.}
#' }
#'
#' @examples
#' \dontrun{
#' protocol <- Protocol$new(
#'   assessment_title = "Example Assessment",
#'   country_name = "Example Country",
#'   month_year = "January 2027",
#'   framework = my_framework  # any Framework subclass, e.g. iphraApp::ANAFramework$new()
#' )
#'
#' protocol$add_tools(tool_type = "household", tool_name = "household")
#' protocol$get_tool_names()
#' protocol$diagnose_coherence()
#' }
#'
#' @importFrom R6 R6Class
#' @export
Protocol <- R6::R6Class(
  "Protocol",
  inherit = Document,
  public = list(
    #' @field framework A \code{\link{Framework}} object (e.g.
    #'   a subclass supplied by the calling package) that holds the master and adjusted
    #'   reference schemas and SVG diagrams for this protocol.  Assign a
    #'   Framework instance to this field to associate a conceptual framework
    #'   with the protocol.
    framework = NULL,

    #' @field tools List of Tool objects (placeholder for Tool class instances)
    tools = NULL,

    #' @field valid_tool_types Character vector of allowed tool types for
    #'   \code{add_tools()}.
    valid_tool_types = c(
      "household",
      "key_informant",
      "observation",
      "generic"
    ),

    #' @field issues List of validation issues and discrepancies
    issues = list(),

    #' @field issues_coherence List of coherence issues found between the
    #'   \code{modified_objectives_schema} indicator codes and the tool indicator
    #'   codes.  Populated by \code{diagnose_coherence()}.
    issues_coherence = list(),

    #' @field secondary_data Named list of secondary data sources keyed by
    #'   objective code.  Each element is a character string naming the source
    #'   or a URL.  Objective codes must match codes available in the
    #'   \code{master_objectives_schema} of the associated \code{\link{Framework}}.
    secondary_data = NULL,

    #' @description
    #' Creates a new Protocol object
    #' @param assessment_title Character. Title of the assessment
    #' @param country_name Character. Country where assessment takes place
    #' @param month_year Character. Month and year of data collection (e.g., "January 2024")
    #' @param framework_type Character. Kept for backward compatibility; only
    #'   \code{"none"} (default) is accepted.  Concrete frameworks such as the ANA
    #'   framework are defined in the calling application package and passed
    #'   through \code{framework}.
    #' @param framework Optional \code{\link{Framework}} object (or subclass) to
    #'   associate with the protocol.  When \code{NULL} (default) a generic
    #'   \code{Framework} is created.
    #' @return A new Protocol object
    initialize = function(
      assessment_title = NULL,
      country_name = NULL,
      month_year = NULL,
      framework_type = "none",
      framework = NULL
    ) {
      origin <- "Protocol$initialize"

      result <- private$..phr_try_step(
        {
          super$initialize()
          private$..touch(
            log = TRUE,
            touch = FALSE,
            name = origin,
            message = private$..phr_txt("Starting initialization of Protocol '{assessment_title}'.")
          )
          phrutils::phr_assert(
            identical(framework_type, "none"),
            message = "framework_type must be 'none'; supply framework-specific objects (e.g. an ANAFramework from iphraApp) through the `framework` argument.",
            origin = "Protocol$initialize"
          )
          phrutils::phr_assert(
            is.null(framework) || inherits(framework, "Framework"),
            message = private$..phr_txt(
              "framework must be NULL or a Framework object."
            ),
            origin = "Protocol$initialize"
          )
          private$..metadata <- utils::modifyList(
            private$..metadata,
            list(
              research_cycle_id = NULL,
              country = NULL,
              release_date = NULL,
              version_number = NULL,
              type_emergency = NULL,
              type_crisis = NULL,
              population = NULL,
              rationale = NULL,
              date_pilot_training = NULL,
              date_data_collection_start = NULL,
              date_data_collection_end = NULL,
              date_data_analysis = NULL,
              date_data_validation = NULL,
              date_preliminary_presentation = NULL,
              date_outputs_validation = NULL,
              date_outputs_publication = NULL,
              date_final_presentation = NULL,
              audience_type_cluster = NULL,
              expected_output_cluster = NULL,
              expected_output_donor = NULL,
              expected_output_operational_actor = NULL,
              expected_output_other = NULL,
              dissemination_strategy_cluster = NULL,
              dissemination_strategy_donor = NULL,
              dissemination_strategy_operational_actor = NULL,
              dissemination_strategy_other = NULL,
              access_cluster = NULL,
              access_donor = NULL,
              access_operational_actor = NULL,
              access_other = NULL,
              visibility_cluster = NULL,
              visibility_donor = NULL,
              visibility_operational_actor = NULL,
              visibility_other = NULL,
              created_date = NULL,
              month_year = NULL,
              country_name = NULL,
              assessment_title = NULL,
              target_strata = list(),
              protocol_version = "1.0",
              version = 1L,
              # Text metadata fields
              mandating_body = NULL,
              project_code = NULL,
              overall_timeframe = NULL,
              pilot_date = NULL,
              data_start_date = NULL,
              data_end_date = NULL,
              analysis_date = NULL,
              data_validation_date = NULL,
              prelim_presentation_date = NULL,
              output_validation_date = NULL,
              output_published_date = NULL,
              final_presentation_date = NULL,
              date_milestone_donor = NULL,
              date_milestone_intercluster = NULL,
              date_milestone_cluster = NULL,
              date_milestone_ngo_platform = NULL,
              date_milestone_other = NULL,
              geographic_coverage = NULL,
              stratification = NULL,
              num_report = NULL,
              num_profile = NULL,
              num_prelim_presentation = NULL,
              num_final_presentation = NULL,
              num_factsheet = NULL,
              num_dashboard = NULL,
              num_webmap = NULL,
              num_map = NULL,
              num_output_other = NULL,
              audience_matrix = NULL
            ),
            keep.null = TRUE
          )
          private$..metadata$created_date <- Sys.time()
          private$..metadata$modified_datetime <- Sys.time()
          private$..metadata$assessment_title <- assessment_title
          private$..metadata$country_name <- country_name
          private$..metadata$month_year <- month_year
          self$tools <- list()
          self$valid_tool_types <- as.character(
            self$valid_tool_types %||% character(0)
          )
          self$issues <- list()
          self$issues_coherence <- list()

          self$framework <- framework %||% Framework$new()
          private$..sync_state()

          phrutils::phr_message(
            private$..phr_txt("Protocol initialized."),
            origin = "Protocol$initialize"
          )
        },
        step = private$..phr_txt("Initializing Protocol"),
        hint = private$..phr_txt("Check the framework argument and the default templates.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }
      framework_type <- class(self$framework)[1]

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Protocol initialization completed with a '{framework_type}' framework.")
      )
      invisible(self)
    },

    #' @description Add a single Tool object to the protocol by specifying its type.
    #' A new tool of the requested type is instantiated (loading its bundled
    #' default XLSForm template) and stored in the \code{tools} named list under
    #' \code{tool_name} so it is accessible via \code{protocol$tools$<name>}.
    #' Call this method once per tool you wish to add.
    #' @param tool_type Character. Type of tool to create.  One of
    #'   \code{"household"}, \code{"key_informant"}, \code{"observation"}, or
    #'   \code{"generic"}.  Defaults to \code{"household"}.
    #' @param tool_name Optional character. Name/key for the tool in the
    #'   \code{tools} list.  When \code{NULL} a key is generated automatically
    #'   from \code{tool_type} and the current count (e.g. \code{"household_1"}).
    #' @return Invisibly returns self for method chaining.
    add_tools = function(tool_type = "household", tool_name = NULL) {
      origin <- "Protocol$add_tools"

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Starting add_tools for type '{tool_type}'.")
      )

      result <- private$..phr_try_step(
        {
          valid_types <- self$valid_tool_types %||% character(0)
          phrutils::phr_assert(
            tool_type %in% valid_types,
            message = private$..phr_txt(
              "tool_type must be one of: {paste(valid_types, collapse=', ')}."
            ),
            origin = "Protocol$add_tools"
          )

          # Determine the key to use in the named tools list.
          if (is.null(tool_name) || !nzchar(tool_name)) {
            existing_keys <- names(self$tools)
            n_same_type <- sum(grepl(
              paste0("^", tool_type, "(_[0-9]+)?$"),
              existing_keys
            ))
            tool_name <- if (n_same_type == 0) {
              tool_type
            } else {
              paste0(tool_type, "_", n_same_type + 1L)
            }
          }

          tool <- switch(
            tool_type,
            "household" = HouseholdTool$new(name = tool_name),
            "key_informant" = KeyInformantTool$new(name = tool_name),
            "observation" = ObservationTool$new(name = tool_name),
            Tool$new(name = tool_name)
          )

          if (is.null(self$tools)) {
            self$tools <- list()
          }

          self$tools[[tool_name]] <- tool
          private$..sync_state()
          private$..touch(
            log = TRUE,
            touch = TRUE,
            name = paste0(origin, "[register_tool]"),
            message = private$..phr_txt("Added tool '{tool_name}' of type '{tool_type}'; {length(self$tools)} tool(s) registered.")
          )
          self$diagnose_coherence()
          phrutils::phr_message(
            private$..phr_txt("Tool of type '{tool_type}' added as '{tool_name}'."),
            origin = "Protocol$add_tools"
          )
        },
        step = private$..phr_txt("Adding tool to protocol"),
        hint = private$..phr_txt("Check tool_type and tool_name.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Completed add_tools for type '{tool_type}'.")
      )
      invisible(self)
    },

    #' @description Remove a tool from the protocol safely.
    #'
    #' Removes the tool stored under `tool_name` in `self$tools`.
    #' After removal, the protocol state is synced, timestamps updated,
    #' and coherence re-diagnosed.
    #' If the tool does not exist, a warning is issued (soft failure).
    #'
    #' @param tool_name Character. Name/key of the tool to remove.
    #' @return Invisibly returns self for method chaining.
    remove_tools = function(tool_name) {
      origin <- "Protocol$remove_tools"

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Starting remove_tools.")
      )

      result <- private$..phr_try_step(
        {
          # Validate input
          phrutils::phr_assert(
            is.character(tool_name) &&
              length(tool_name) == 1 &&
              nzchar(tool_name),
            message = private$..phr_txt("tool_name must be a non-empty character string."),
            origin = origin
          )

          # Check existence
          if (is.null(self$tools) || !tool_name %in% names(self$tools)) {
            phrutils::phr_warning(
              origin = origin,
              message = private$..phr_txt("Tool '{tool_name}' is not registered; nothing to remove.")
            )
            return(invisible(self))
          }

          # Remove the tool
          self$tools[[tool_name]] <- NULL

          # Sync protocol state and timestamps
          private$..sync_state()
          private$..touch(
            log = TRUE,
            touch = TRUE,
            name = paste0(origin, "[unregister_tool]"),
            message = private$..phr_txt("Removed tool '{tool_name}'; {length(self$tools)} tool(s) remaining.")
          )

          # Re-run coherence diagnostics
          self$diagnose_coherence()

          phrutils::phr_message(
            private$..phr_txt("Tool '{tool_name}' removed from protocol."),
            origin = origin
          )
        },
        step = private$..phr_txt("Removing tool from protocol"),
        hint = private$..phr_txt("Check tool_name.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Completed remove_tools for '{tool_name}'.")
      )

      invisible(self)
    },

    #' @description Get all issues
    #' @return List of validation issues
    get_issues = function() {
      return(self$issues)
    },

    # ── Tool helpers

    #' @description Return the names of all currently registered tools.
    #' @return Character vector of tool names (keys of \code{self$tools}).
    #'   Empty character vector when no tools are registered.
    get_tool_names = function() {
      if (is.null(self$tools) || length(self$tools) == 0) {
        return(character(0))
      }
      names(self$tools)
    },

    #' @description Check whether a specific tool is registered.
    #'
    #' @param tool_name Character. Tool name to look up.
    #' @return \code{TRUE} if the tool is present in \code{self$tools},
    #'   \code{FALSE} otherwise.
    is_tool_included = function(tool_name) {
      if (is.null(self$tools) || length(self$tools) == 0) {
        return(FALSE)
      }

      isTRUE(tool_name %in% names(self$tools))
    },

    #' @description Validate an objective schema data frame.
    #'
    #' Validates that \code{schema} is a non-NULL data frame with at least one
    #' row, contains all required columns, and passes completeness and type
    #' checks.
    #'
    #' @param schema Data frame to validate as an objective schema.
    #' @param soft Logical. When \code{TRUE} issues warnings rather than errors
    #'   for recoverable problems.  Defaults to \code{FALSE}.
    #' @return Invisibly returns \code{TRUE} if valid.
    validate_objective_schema = function(schema, soft = FALSE) {
      origin <- "Protocol$validate_objective_schema"
      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Starting objective schema validation.")
      )
      valid <- TRUE

      result <- private$..phr_try_step(
        {
          if (is.null(schema) || !is.data.frame(schema)) {
            phrutils::phr_error(
              origin = origin,
              message = private$..phr_txt("Objective schema must be a data frame."),
                            hint = private$..phr_txt(
                "Use the Framework master_objectives_schema to obtain the default schema."
              )
            )
          }

          if (nrow(schema) == 0) {
            msg <- private$..phr_txt("Objective schema is empty (zero rows).")
            if (soft) {
              phrutils::phr_warning(origin = origin, message = msg)
              valid <- FALSE
            } else {
              phrutils::phr_error(origin = origin, message = msg)
            }
          }
          if (valid && nrow(schema) > 0) {
          missing_cols <- setdiff(
            .objective_schema_required_cols,
            names(schema)
          )
          if (length(missing_cols) > 0) {
            phrutils::phr_error(
              origin = origin,
              message = private$..phr_txt(
                "Objective schema is missing required column(s): {paste(missing_cols, collapse = ', ')}"
              ),
              hint = private$..phr_txt(
                "Required columns are: {paste(.objective_schema_required_cols, collapse = ', ')}"
              )
            )
          }

          if (all(is.na(schema$sector))) {
            phrutils::phr_error(
              origin = origin,
              message = private$..phr_txt(
                "All 'sector' values in the objective schema are NA."
              )
            )
          }

          if (all(is.na(schema$short_objective))) {
            msg <- private$..phr_txt(
              "All 'short_objective' values in the objective schema are NA."
            )
            if (soft) {
              phrutils::phr_warning(origin = origin, message = msg)
            } else {
              phrutils::phr_error(origin = origin, message = msg)
            }
          }

          char_cols <- c("sector", "pillar", "sub_pillar", "text_objective")
          bad_types <- char_cols[sapply(char_cols, function(col) {
            col %in%
              names(schema) &&
              !is.character(schema[[col]]) &&
              !is.factor(schema[[col]])
          })]
          if (length(bad_types) > 0) {
            msg <- private$..phr_txt(
              "The following column(s) should be character (or factor): {paste(bad_types, collapse = ', ')}"
            )
            if (soft) {
              phrutils::phr_warning(origin = origin, message = msg)
            } else {
              phrutils::phr_error(origin = origin, message = msg)
            }
          }
          }
        },
        step = private$..phr_txt("Validating objective schema"),
        hint = private$..phr_txt("Use the Framework master_objectives_schema to obtain the default schema.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Objective schema validation completed (valid: {valid}).")
      )
      invisible(valid)
    },

    #' @description Diagnose coherence between the \code{modified_objectives_schema}
    #' indicator codes and the \code{indicator_code} values across all tools in
    #' \code{self$tools} (using each tool's \code{revised_survey}).
    #'
    #' Checks performed:
    #' \enumerate{
    #'   \item Objectives in the legacy \code{objectives} list whose sectors are
    #'     not represented by any registered tool.
    #'   \item Objectives in \code{modified_objectives_schema} that have no
    #'     matching \code{indicator_code} in any tool's \code{revised_survey}.
    #'   \item \code{indicator_code} values present in tools but absent from
    #'     \code{modified_objectives_schema}.
    #' }
    #'
    #' Results are stored in \code{self$issues_coherence} as a named list.
    #' An empty list means no coherence issues were found.
    #'
    #' @return Invisibly returns \code{self} for method chaining.
    diagnose_coherence = function() {
      origin <- "Protocol$diagnose_coherence"
      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Starting coherence diagnosis.")
      )
      on.exit(
        private$..touch(
          log = TRUE,
          touch = FALSE,
          name = origin,
          message = private$..phr_txt("Coherence diagnosis finished with {length(self$issues_coherence)} issue(s).")
        ),
        add = TRUE
      )
      self$issues_coherence <- list()

      if (is.null(self$framework) || !inherits(self$framework, "Framework")) {
        self$issues_coherence$no_framework <-
          "No framework is associated with this protocol."
        return(invisible(self))
      }

      schema <- self$framework$modified_objectives_schema
      if (is.null(schema) || !is.data.frame(schema) || nrow(schema) == 0) {
        self$issues_coherence$no_schema <-
          "modified_objectives_schema is empty or not set in the framework."
        return(invisible(self))
      }

      has_obj_col <- "objective_code" %in% names(schema)
      has_ind_col <- "indicator_code" %in% names(schema)

      if (!has_obj_col || !has_ind_col) {
        self$issues_coherence$schema_columns <- paste0(
          "modified_objectives_schema must contain 'objective_code' and 'indicator_code' columns. ",
          "Found: ",
          paste(names(schema), collapse = ", ")
        )
        return(invisible(self))
      }

      schema_ind_codes <- as.character(schema$indicator_code)
      schema_ind_codes <- schema_ind_codes[
        !is.na(schema_ind_codes) & nzchar(schema_ind_codes)
      ]

      # Unique objective rows (objective_code + label for reporting)
      obj_col <- as.character(schema$objective_code)
      name_col <- if ("text_objective" %in% names(schema)) {
        as.character(schema$text_objective)
      } else {
        obj_col
      }
      obj_df <- unique(data.frame(
        objective_code = obj_col,
        objective_name = name_col,
        stringsAsFactors = FALSE
      ))
      obj_df <- obj_df[!is.na(obj_df$objective_code), , drop = FALSE]

      # Collect all indicator_codes from all tools' revised_survey
      tool_ind_codes <- character(0)
      if (!is.null(self$tools) && length(self$tools) > 0) {
        for (tool in self$tools) {
          sv <- tryCatch(
            {
              rv <- tool$get(field = "..revised_survey")
              if (!is.null(rv) && nrow(rv) > 0) {
                rv
              } else {
                tool$get(field = "..survey")
              }
            },
            error = function(e) NULL
          )
          if (
            !is.null(sv) && is.data.frame(sv) && "indicator_code" %in% names(sv)
          ) {
            codes <- as.character(sv$indicator_code)
            codes <- codes[!is.na(codes) & nzchar(codes)]
            tool_ind_codes <- c(tool_ind_codes, codes)
          }
        }
        tool_ind_codes <- unique(tool_ind_codes)
      }

      # Check 1: objectives with no indicator coverage in tools
      obj_no_coverage <- list()
      for (i in seq_len(nrow(obj_df))) {
        obj_code <- obj_df$objective_code[i]
        obj_name <- obj_df$objective_name[i]
        obj_inds <- schema_ind_codes[schema$objective_code == obj_code]
        obj_inds <- obj_inds[!is.na(obj_inds) & nzchar(obj_inds)]
        if (length(obj_inds) == 0 || !any(obj_inds %in% tool_ind_codes)) {
          obj_no_coverage[[obj_code]] <- paste0(
            "Objective '",
            obj_code,
            "' (",
            obj_name,
            ") has no indicators ",
            "in any tool's revised_survey."
          )
        }
      }
      if (length(obj_no_coverage) > 0) {
        self$issues_coherence$objectives_without_indicators <- obj_no_coverage
      }

      # Check 2: tool indicators not matched to any objective in schema
      if (length(tool_ind_codes) > 0) {
        unmatched <- tool_ind_codes[!tool_ind_codes %in% schema_ind_codes]
        if (length(unmatched) > 0) {
          self$issues_coherence$tool_indicators_without_objectives <- paste0(
            "The following indicator_code(s) in tools have no match in ",
            "modified_objectives_schema: ",
            paste(unmatched, collapse = ", ")
          )
        }
      }

      if (length(self$issues_coherence) == 0) {
        phrutils::phr_message(
          private$..phr_txt(
            "Coherence validation passed: all objectives have tool coverage and all tool indicators match the schema."
          ),
          origin = "Protocol$diagnose_coherence"
        )
      } else {
        phrutils::phr_message(
          private$..phr_txt(
            "Coherence validation found {length(self$issues_coherence)} issue(s). Check self$issues_coherence for details."
          ),
          origin = "Protocol$diagnose_coherence"
        )
      }
      invisible(self)
    },

    #' @description Build a data analysis plan (DAP) table from framework primary
    #'   objectives and tool survey data.
    #'
    #' @param tool_name Character. Name of the tool to use for survey questions
    #'   and responses. Must match a key in \code{self$tools}.
    #' @param lang Character. Language code for labels (default: "en").
    #' @return Data frame with columns: Research Question, Indicator Code,
    #'   Indicator / Variable, Disaggregation, Questionnaire Question,
    #'   Questionnaire Responses, Data Collection Level. Returns a zero-row
    #'   data frame with the same six columns (Indicator Code excluded) when the
    #'   framework is not configured, no primary objectives are set, or the
    #'   specified tool is not found. Never returns \code{NULL}.
    get_dap_table = function(tool_name, lang = "en") {
      origin <- "Protocol$get_dap_table"
      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Starting DAP table build for tool '{tool_name}'.")
      )

      dap <- private$..empty_dap_table()
      result <- private$..phr_try_step(
        {
          # Validate tool_name parameter
          phrutils::phr_assert(
            is.character(tool_name) &&
              length(tool_name) == 1 &&
              nzchar(tool_name),
            message = private$..phr_txt("tool_name must be a non-empty character  string"),
            origin = origin
          )

          # Build the DAP table
          dap <- private$..build_dap_table(tool_name, lang = lang)
        },
        step = private$..phr_txt("Building DAP table"),
        hint = private$..phr_txt("Check tool_name and the framework configuration.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("DAP table build completed with {if (is.data.frame(dap)) nrow(dap) else 0} row(s).")
      )
      if (!is.data.frame(dap)) {
        dap <- private$..empty_dap_table()
      }
      dap
    },
    #' @description Get Quarto parameters for rendering.
    #' @return A named list of parameters to pass to Quarto rendering.
    get_quarto_params = function() {
      params <- super$get_quarto_params()

      c(
        params,
        list(
          audience_matrix = private$..sanitize_quarto_df(self$.audience_table_df),
          assessment_title = private$..metadata$assessment_title %||% "",
          country_name = private$..metadata$country_name %||% "",
          month_year = private$..metadata$month_year %||% "",
          release_date = self$.release_date %||% Sys.Date(),

          research_cycle_id = private$..metadata$research_cycle_id %||% "",
          country = private$..metadata$country %||% "",
          release_date = private$..metadata$release_date %||% Sys.Date(),
          version_number = private$..metadata$version_number %||% "",
          type_emergency = private$..metadata$type_emergency %||% "",
          type_crisis = private$..metadata$type_crisis %||% "",
          mandating_agency = private$..metadata$mandating_agency %||% "",
          project_code = private$..metadata$project_code %||% "",
          geographic_coverage = private$..metadata$geographic_coverage %||% "",
          population = private$..metadata$population %||% "",
          rationale = private$..metadata$rationale %||% "",
          date_pilot_training = private$..metadata$date_pilot_training %||% "",
          date_data_collection_start = private$..metadata$date_data_collection_start %||% "",
          date_data_collection_end = private$..metadata$date_data_collection_end %||% "",
          date_data_analysis = private$..metadata$date_data_analysis %||% "",
          date_data_validation = private$..metadata$date_data_validation %||% "",
          date_preliminary_presentation = private$..metadata$date_preliminary_presentation %||% "",
          date_outputs_validation = private$..metadata$date_outputs_validation %||% "",
          date_outputs_publication = private$..metadata$date_outputs_publication %||% "",
          date_final_presentation = private$..metadata$date_final_presentation %||% "",
          audience_type_cluster = private$..metadata$audience_type_cluster %||% "",
          expected_output_cluster = private$..metadata$expected_output_cluster %||%
            "",
          expected_output_donor = private$..metadata$expected_output_donor %||% "",
          expected_output_operational_actor = private$..metadata$expected_output_operational_actor %||%
            "",
          expected_output_other = private$..metadata$expected_output_other %||% "",
          dissemination_strategy_cluster = private$..metadata$dissemination_strategy_cluster %||%
            "",
          dissemination_strategy_donor = private$..metadata$dissemination_strategy_donor %||%
            "",
          dissemination_strategy_operational_actor = private$..metadata$dissemination_strategy_operational_actor %||%
            "",
          dissemination_strategy_other = private$..metadata$dissemination_strategy_other %||%
            "",
          access_cluster = private$..metadata$access_cluster %||% "",
          access_donor = private$..metadata$access_donor %||% "",
          access_operational_actor = private$..metadata$access_operational_actor %||%
            "",
          access_other = private$..metadata$access_other %||% "",
          visibility_cluster = private$..metadata$visibility_cluster %||% "",
          visibility_donor = private$..metadata$visibility_donor %||% "",
          visibility_operational_actor = private$..metadata$visibility_operational_actor %||%
            "",
          visibility_other = private$..metadata$visibility_other %||% "",
          created_date = private$..metadata$created_date %||% NULL,
          modified_datetime = private$..metadata$modified_datetime %||% NULL,
          target_strata = private$..metadata$target_strata %||% list(),

          mandating_body = private$..metadata$mandating_body %||% NULL,
          overall_timeframe = private$..metadata$overall_timeframe %||% NULL,

          stratification = private$..metadata$stratification %||% NULL,
          num_report = private$..metadata$num_report %||% NULL,
          num_profile = private$..metadata$num_profile %||% NULL,
          num_prelim_presentation = private$..metadata$num_prelim_presentation %||%
            NULL,
          num_final_presentation = private$..metadata$num_final_presentation %||%
            NULL,
          num_factsheet = private$..metadata$num_factsheet %||% NULL,
          num_dashboard = private$..metadata$num_dashboard %||% NULL,
          num_webmap = private$..metadata$num_webmap %||% NULL,
          num_map = private$..metadata$num_map %||% NULL,
          num_output_other = private$..metadata$num_output_other %||% NULL,
          objectives_research_questions_df = private$..sanitize_quarto_df(self$.objectives_research_questions_df),
          secondary_data_sources_df = private$..sanitize_quarto_df(self$.secondary_data_sources_df),
          modified_framework_svg = self$.modified_framework_svg
        )
      )
    }
  ),
  active = list(
    #' @field .release_date Active binding returning the current system date.
    #'   This binding is read-only; attempts to assign return \code{invisible(FALSE)}.
    .release_date = function(value) {
      if (!missing(value)) {
        return(invisible(FALSE))
      }
      Sys.Date()
    },

    #' @field .objectives_research_questions_df Returns a table of pillars, sub-pillars, objectives, and research questions linked to indicators used across tools.
    .objectives_research_questions_df = function(value) {
      all_codes <- character(0)

      tool_roles <- names(self$tools)

      for (role in tool_roles) {
        codes <- tryCatch(
          self$get(
            field = "tools",
            role = role,
            member = "..selected_indicator_codes",
            update_modified = FALSE
          ),
          error = function(e) character(0)
        )

        codes <- trimws(as.character(codes))
        codes <- codes[!is.na(codes) & nzchar(codes)]

        all_codes <- c(all_codes, codes)
      }

      all_codes <- unique(all_codes)

      ob <- tryCatch(
        self$get(
          field = "framework",
          member = "master_objectives_schema",
          update_modified = FALSE
        ),
        error = function(e) NULL
      )

      ib <- tryCatch(
        self$get(
          field = "framework",
          member = "master_indicator_bank",
          update_modified = FALSE
        ),
        error = function(e) NULL
      )

      if (is.null(ob) || is.null(ib) || length(all_codes) == 0) {
        table <- data.frame(
          Pillar = NA_character_,
          `Sub-Pillar` = NA_character_,
          Objective = NA_character_,
          `Research Question` = NA_character_,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        return(table)
      }

      ib_sub <- ib[ib$indicator_code %in% all_codes, , drop = FALSE]

      objective_codes <- unique(ib_sub$objective_code)
      objective_codes <- objective_codes[
        !is.na(objective_codes) & nzchar(objective_codes)
      ]

      ob_sub <- ob[ob$objective_code %in% objective_codes, , drop = FALSE]



      table <- unique(
        data.frame(
          Pillar = ob_sub$pillar,
          `Sub-Pillar` = ob_sub$sub_pillar,
          Objective = ob_sub$text_objective,
          `Research Question` = ob_sub$objective_research_question,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      )

      print(paste0("num row 1: ", nrow(table)))

      if(nrow(table) == 0) {
        table <- data.frame(
          Pillar = NA_character_,
          `Sub-Pillar` = NA_character_,
          Objective = NA_character_,
          `Research Question` = NA_character_,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      }

      print(paste0("num row 2: ", nrow(table)))

      table
    },

    #' @field .secondary_data_sources_df Returns the framework secondary data sources table.
    .secondary_data_sources_df = function(value) {
      if (!missing(value)) {
        return(invisible(FALSE))
      }

      table <- tryCatch(
        self$get(
          field = "framework",
          member = "secondary_data_sources",
          update_modified = FALSE
        ),
        error = function(e) NULL
      )

      if(is.null(table)) {
        table <- data.frame(
          objective = NA_character_,
          source = NA_character_,
          purpose = NA_character_,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )

      }

      return(table)
    },

    #' @field .modified_framework_svg Active binding returning a temporary SVG
    #'   file path created from \code{framework$adjusted_svg}; falls back to
    #'   \code{framework$master_svg} when adjusted SVG is unavailable.
    #'   Returns \code{NULL} if no SVG text is available. This binding is read-only.
    .modified_framework_svg = function(value) {
      if (!missing(value)) {
        return(invisible(NULL))
      }

      svg_text <- tryCatch(
        self$get(
          field = "framework",
          member = "adjusted_svg",
          update_modified = FALSE
        ),
        error = function(e) NULL
      )

      if (
        is.null(svg_text) || !is.character(svg_text) || !nzchar(svg_text[[1L]])
      ) {
        svg_text <- tryCatch(
          self$get(
            field = "framework",
            member = "master_svg",
            update_modified = FALSE
          ),
          error = function(e) NULL
        )
      }

      if (
        is.null(svg_text) || !is.character(svg_text) || !nzchar(svg_text[[1L]])
      ) {
        return(NULL)
      }

      tmp_svg <- tempfile(fileext = ".svg")
      writeLines(svg_text[[1L]], con = tmp_svg)

      normalizePath(tmp_svg, winslash = "/", mustWork = TRUE)
    },

    #' @field .audience_table_df Returns the protocol's audience matrix table
    #'   (\code{metadata$audience_matrix}), falling back to a single-row
    #'   placeholder table of \code{NA} values when it has not been populated.
    .audience_table_df = function(value) {
      if (!missing(value)) {
        return(invisible(FALSE))
      }

      if (is.null(private$..metadata$audience_matrix)) {

        table <- data.frame(
          AudienceType = NA_character_,
          Audience = NA_character_,
          ExpectedOutputs = NA_character_,
          OutputCounts = NA_real_,
          Dissemination = NA_character_,
          Access = NA_character_,
          Visibility = NA_character_,
          stringsAsFactors = FALSE
        )

      } else {
        table <- private$..metadata$audience_matrix
      }

      return(table)
    }

  ),

  private = list(
    # @field ..document_registry Document types a Protocol can generate; adds
    # the terms-of-reference Word document to the Document defaults.
    # @keywords internal
    ..document_registry = function() {
      utils::modifyList(
        super$..document_registry(),
        list(
          tor = list(template = "quarto_doc_template.qmd", package = "phr", format = "docx")
        )
      )
    },

    # Fields accessible via get()/set()/call() in addition to the Asset defaults.
    ..additional_get_fields = function() {
      c("tools", "framework")
    },

    ..additional_set_fields = function() {
      c("tools", "framework")
    },

    ..additional_call_fields = function() {
      c("tools", "framework")
    },

    # @description Check whether a tool with a specific role exists.
    #   Compares the normalized role against the normalized names of
    #   \code{self$tools} (same normalization as role-based \code{get()}/
    #   \code{call()} lookups), so no failure is needed to detect absence.
    # @param role Character. Role identifier to check for tool availability.
    # @return Logical. \code{TRUE} if exactly one tool matches the role,
    #   \code{FALSE} otherwise.
    # @keywords internal
    ..has_tool_role = function(role) {
      if (!is.character(role) || length(role) != 1L || is.na(role) || !nzchar(role)) {
        return(FALSE)
      }
      nms <- names(self$tools)
      if (is.null(nms) || length(nms) == 0L) {
        return(FALSE)
      }
      normalized <- vapply(nms, private$..normalize_role_name, character(1L))
      sum(normalized == private$..normalize_role_name(role)) == 1L
    },

    # @description Collect unique indicator codes from included revised tools.
    # @param tool_names Optional character vector of tool names to query.
    # @return Character vector of unique indicator codes.
    # @keywords internal
    ..get_tool_indicator_codes = function(
      tool_names = NULL
    ) {
      selected <- self$get_tool_names()
      if (!is.null(tool_names)) {
        selected <- intersect(selected, as.character(tool_names))
      }
      if (length(selected) == 0L) {
        return(character(0))
      }

      out <- character(0)
      for (tn in selected) {
        tool_codes <- tryCatch(
          self$get(
            field = "tools",
            name = tn,
            member = "..selected_indicator_codes",
            update_modified = FALSE
          ),
          error = function(e) character(0)
        )
        out <- c(out, as.character(tool_codes %||% character(0)))
      }
      unique(out[nzchar(out)])
    },
    # Load survey/choices/settings from an xlsx path into an existing Tool object.
    ..load_tool_from_path = function(tool, path) {
      if (!file.exists(path)) {
        return(invisible(NULL))
      }
      available_sheets <- tryCatch(
        readxl::excel_sheets(path),
        error = function(e) character(0)
      )
      if ("survey" %in% available_sheets) {
        sv <- tryCatch(
          as.data.frame(readxl::read_excel(path, sheet = "survey")),
          error = function(e) NULL
        )
        if (!is.null(sv)) {
          tool$set(field = "..survey", value = sv)
          tool$set(field = "..revised_survey", value = sv)
        }
      }
      if ("choices" %in% available_sheets) {
        ch <- tryCatch(
          as.data.frame(readxl::read_excel(path, sheet = "choices")),
          error = function(e) NULL
        )
        if (!is.null(ch)) {
          tool$set(field = "..choices", value = ch)
          tool$set(field = "..revised_choices", value = ch)
        }
      }
      if ("settings" %in% available_sheets) {
        st <- tryCatch(
          as.data.frame(readxl::read_excel(path, sheet = "settings")),
          error = function(e) NULL
        )
        if (!is.null(st)) {
          tool$set(field = "..settings", value = st)
          tool$set(field = "..revised_settings", value = st)
        }
      }
      invisible(NULL)
    },

    # @description Build a data analysis plan table from framework primary
    #   objectives and specified tool survey data.
    # @param tool_name Character. Tool name for survey/choices lookup.
    # @return Data frame with DAP columns or NULL when missing dependencies.
    # @keywords internal
    ..build_dap_table = function(tool_name, lang = "en") {
      dap <- tryCatch(
        private$..build_dap_table_core(tool_name, lang = lang),
        error = function(e) {
          phrutils::phr_warning(
            private$..phr_txt("DAP table build failed for tool '{tool_name}': {conditionMessage(e)}"),
            origin = "Protocol$get_dap_table"
          )
          NULL
        }
      )
      if (
        !is.data.frame(dap) || ncol(dap) != length(private$..dap_columns())
      ) {
        return(private$..empty_dap_table())
      }
      dap
    },

    # @description Expected DAP column names.
    # @keywords internal
    ..dap_columns = function() {
      c(
        "Research Question",
        "Indicator / Variable",
        "Disaggregation",
        "Questionnaire Question",
        "Questionnaire Responses",
        "Data Collection Level"
      )
    },

    # @description Safe zero-row DAP table with the expected columns.
    # @keywords internal
    ..empty_dap_table = function() {
      cols <- private$..dap_columns()
      df <- as.data.frame(
        stats::setNames(rep(list(character(0)), length(cols)), cols),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      df
    },

    # @description Core DAP builder; may return NULL when inputs are missing.
    # @keywords internal
    ..build_dap_table_core = function(tool_name, lang = "en") {
      # 1. Check framework availability
      if (is.null(self$framework) || !inherits(self$framework, "Framework")) {
        return(NULL)
      }

      # 2. Get specified tool's revised survey
      revised_survey <- tryCatch(
        self$get(
          field = "tools",
          name = tool_name,
          member = "revised_survey",
          update_modified = TRUE
        ),
        error = function(e) NULL
      )
      if (
        is.null(revised_survey) ||
          !is.data.frame(revised_survey) ||
          nrow(revised_survey) == 0L
      ) {
        phrutils::phr_warning(
          private$..phr_txt("Tool '{tool_name}' has no revised_survey data."),
          origin = "Protocol$get_dap_table"
        )
        return(NULL)
      }

      # 3. Get specified tool's revised choices
      revised_choices <- tryCatch(
        self$get(
          field = "tools",
          name = tool_name,
          member = "revised_choices",
          update_modified = TRUE
        ),
        error = function(e) NULL
      )

      if (!"indicator_code" %in% names(revised_survey)) {
        phrutils::phr_warning(
          private$..phr_txt("Tool '{tool_name}' survey has no indicator_code column."),
          origin = "Protocol$get_dap_table"
        )
        return(NULL)
      }

      # Extract unique indicator codes from survey
      survey_indicator_codes <- unique(trimws(unlist(
        strsplit(
          as.character(revised_survey$indicator_code[
            !is.na(revised_survey$indicator_code)
          ]),
          ","
        )
      )))

      survey_indicator_codes <- survey_indicator_codes[
        nzchar(survey_indicator_codes) & !grepl("00$", survey_indicator_codes)
      ]

      if (length(survey_indicator_codes) == 0L) {
        return(NULL)
      }

      # 4. Get master indicator bank

      indicator_bank <- tryCatch(
        self$get(
          field = "framework",
          member = "master_indicator_bank",
          update_modified = FALSE
        ),
        error = function(e) NULL
      )

      if (
        is.null(indicator_bank) ||
          !is.data.frame(indicator_bank) ||
          nrow(indicator_bank) == 0L
      ) {
        return(NULL)
      }
      if (!"indicator_code" %in% names(indicator_bank)) {
        return(NULL)
      }

      # Extract indicator codes from both indicator_code and dep_indicator_code columns
      indicator_codes <- unique(as.character(indicator_bank$indicator_code))
      indicator_codes <- indicator_codes[
        !is.na(indicator_codes) & nzchar(indicator_codes)
      ]

      # Also include dep_indicator_code if the column exists
      # if ("dep_indicator_code" %in% names(indicator_bank)) {
      #   dep_indicator_codes <- unique(as.character(
      #     indicator_bank$dep_indicator_code
      #   ))
      #   dep_indicator_codes <- dep_indicator_codes[
      #     !is.na(dep_indicator_codes) & nzchar(dep_indicator_codes)
      #   ]
      #   indicator_codes <- unique(c(indicator_codes, dep_indicator_codes))
      # }

      if (length(indicator_codes) == 0L) {
        return(NULL)
      }

      # Drop threshold-specific columns if present
      drop_cols <- c(
        "threshold_name",
        "threshold_value",
        "citation_threshold"
      )

      indicator_bank <- indicator_bank[,
        setdiff(names(indicator_bank), drop_cols),
        drop = FALSE
      ]

      # Remove duplicated rows created by threshold variants
      indicator_bank <- unique(indicator_bank)

      # Filter indicator bank to indicators actually used in survey
      # Check both indicator_code and dep_indicator_code columns
      keep_rows <- indicator_bank$indicator_code %in% survey_indicator_codes
      if ("dep_indicator_code" %in% names(indicator_bank)) {
        keep_rows <- keep_rows |
          indicator_bank$dep_indicator_code %in% survey_indicator_codes
      }

      indicator_bank_filtered <- indicator_bank[keep_rows, , drop = FALSE]

      if (nrow(indicator_bank_filtered) == 0L) {
        return(NULL)
      }

      lang <- tolower(trimws(as.character(lang)))
      if (!lang %in% c("en", "fr", "es", "ar")) {
        phrutils::phr_warning(
          private$..phr_txt("Invalid lang '{lang}' specified; defaulting to 'en'."),
          origin = "Protocol$get_dap_table"
        )
        lang <- "en"
      }

      # 9. Build the DAP table
      private$..construct_dap_rows(
        survey_df = revised_survey,
        choices_df = revised_choices,
        indicator_bank = indicator_bank_filtered,
        lang = lang
      )
    },

    # @description Construct DAP table rows from survey and framework data.
    # @param survey_df Filtered survey data frame.
    # @param choices_df Choices data frame (may be NULL).
    # @param indicator_bank Data frame from the master indicator bank, filtered
    #   to indicators used in the survey.
    # @param lang Language code for label columns (e.g. \code{"en"}, \code{"fr"}).
    # @return Data frame with DAP structure, without an indicator_code column,
    #   or \code{NULL} when no rows can be constructed.
    # @keywords internal
    ..construct_dap_rows = function(
      survey_df,
      choices_df,
      indicator_bank,
      lang
    ) {
      rows <- list()

      for (i in seq_len(nrow(survey_df))) {
        row <- survey_df[i, , drop = FALSE]

        # Skip non-question XLSForm types
        qtype <- if ("type" %in% names(row)) {
          tolower(trimws(as.character(row$type)))
        } else {
          ""
        }

        skip_types <- c(
          "begin_repeat",
          "end_repeat",
          "begin_group",
          "end_group",
          "calculate",
          "start",
          "end",
          "today",
          "deviceid",
          "audit",
          "geopoint",
          "gps"
        )

        if (qtype %in% skip_types) {
          next
        }


        row_ind_codes <- as.character(row$indicator_code)
        if (is.na(row_ind_codes) || !nzchar(row_ind_codes)) {
          next
        }

        row_ind_codes <- trimws(unlist(strsplit(row_ind_codes, ",")))
        if (length(row_ind_codes) == 0L) {
          next
        }

        # Use first code that has a match in indicator_bank; fall back to first code
        matched_code <- row_ind_codes[
          row_ind_codes %in% indicator_bank$indicator_code
        ]
        ind_code <- if (length(matched_code) > 0L) {
          matched_code[1L]
        } else {
          row_ind_codes[1L]
        }

        # Lookup the matching row in indicator_bank by indicator_code
        ib_row <- indicator_bank[
          indicator_bank$indicator_code == ind_code,
          ,
          drop = FALSE
        ]

        # Also check dep_indicator_code when no direct match found
        if (
          nrow(ib_row) == 0L &&
            "dep_indicator_code" %in% names(indicator_bank)
        ) {
          ib_row <- indicator_bank[
            !is.na(indicator_bank$dep_indicator_code) &
              indicator_bank$dep_indicator_code == ind_code,
            ,
            drop = FALSE
          ]
        }

        # Extract scalar fields from the matched indicator_bank row (first row if multiple)
        get_ib_field <- function(field) {
          if (nrow(ib_row) == 0L || !field %in% names(ib_row)) {
            return("")
          }
          val <- as.character(ib_row[[field]][1L])
          if (is.na(val)) "" else val
        }

        research_q <- get_ib_field("research_question")
        disagg_q <- get_ib_field("disaggregation")
        ind_name_q <- get_ib_field("indicator_name")
        dc_level_q <- get_ib_field("data_collection_level")

        # Skip rows with no Research Question value
        if (is.na(research_q) || !nzchar(trimws(research_q))) {
          next
        }

        # Resolve question label by language
        question_label <- if (
          lang == "en" && "label::English" %in% names(row)
        ) {
          as.character(row[["label::English"]])
        } else if (lang == "fr" && "label::French" %in% names(row)) {
          as.character(row[["label::French"]])
        } else if (lang == "es" && "label::Spanish" %in% names(row)) {
          as.character(row[["label::Spanish"]])
        } else if (lang == "ar" && "label::Arabic" %in% names(row)) {
          as.character(row[["label::Arabic"]])
        } else if ("label" %in% names(row)) {
          as.character(row$label)
        } else {
          ""
        }

        # Skip rows where the resolved question label is NA or empty
        if (is.na(question_label) || !nzchar(trimws(question_label))) {
          next
        }

        responses <- private$..extract_question_responses(
          row,
          choices_df,
          lang = lang
        )

        rows[[length(rows) + 1L]] <- data.frame(
          `Research Question` = research_q,
          `Indicator / Variable` = ind_name_q,
          Disaggregation = disagg_q,
          `Questionnaire Question` = question_label,
          `Questionnaire Responses` = responses,
          `Data Collection Level` = dc_level_q,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      }

      if (length(rows) == 0L) {
        return(NULL)
      }

      do.call(rbind, rows)
    },

    # @description Extract formatted response options for a survey question.
    # @param question_row Single-row survey data frame
    # @param choices_df Choices data frame (may be NULL)
    # @param lang Language code (default: "en")
    # @return Character string with responses (newline-separated for select types)
    # @keywords internal
    ..extract_question_responses = function(
      question_row,
      choices_df,
      lang = "en"
    ) {
      qtype <- if ("type" %in% names(question_row)) {
        tolower(trimws(as.character(question_row$type)))
      } else {
        ""
      }

      # For select questions, extract from choices
      if (grepl("^select_one ", qtype) || grepl("^select_multiple ", qtype)) {

        # Administrative and cluster lists should be manually contextualized
        if (grepl(
          "^select_one\\s+(admin1|admin2|admin3|admin4|cluster)$",
          qtype
        )) {
          return("[Insert contextualized list of response options here]")
        }
        list_name <- sub("^select_(one|multiple)\\s+", "", qtype)
        list_name <- gsub("\\s+.*$", "", list_name) # Remove anything after list name

        if (!is.null(choices_df) && "list_name" %in% names(choices_df)) {
          list_choices <- choices_df[
            choices_df$list_name == list_name,
            ,
            drop = FALSE
          ]
          if (nrow(list_choices) > 0L) {
            # Try label::English first, then label
            label_col <- if (
              lang == "en" && "label::English" %in% names(list_choices)
            ) {
              "label::English"
            } else if (
              lang == "fr" && "label::French" %in% names(list_choices)
            ) {
              "label::French"
            } else if (
              lang == "es" && "label::Spanish" %in% names(list_choices)
            ) {
              "label::Spanish"
            } else if (
              lang == "ar" && "label::Arabic" %in% names(list_choices)
            ) {
              "label::Arabic"
            } else if ("label" %in% names(list_choices)) {
              "label"
            } else {
              NULL
            }

            if (!is.null(label_col)) {
              labels <- as.character(list_choices[[label_col]])
              labels <- labels[!is.na(labels) & nzchar(labels)]
              if (length(labels) > 0L) {
                return(paste(labels, collapse = "\n")) # Join with newline per user instruction
              }
            }
          }
        }
        return("See choices")
      }

      # For integer/decimal, return "Enter number"
      if (qtype %in% c("integer", "decimal")) {
        return("Enter number")
      }

      # For image type, return "Take image"
      if (qtype %in% c("image")) {
        return("Take image")
      }

      # For note type, return "Read note"
      if (qtype %in% c("note")) {
        return("Read note")
      }

      # For date types
      if (grepl("date", qtype)) {
        return("Date (DD/MM/YYYY)")
      }

      # For text types
      if (qtype %in% c("text", "note")) {
        return("Text response")
      }

      # Default blank
      return("")
    }
  )
)
