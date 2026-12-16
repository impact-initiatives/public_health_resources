#' IPHRA Base Data Class
#'
#' The `Data` R6 class is the foundational structure for all IPHRA datasets.
#' It provides a standardized interface for loading, validating, standardizing,
#' cleaning, labeling, schema-checking, linking, and serializing survey data.
#'
#' @description
#' This class defines the full data lifecycle within the IPHRA toolkit:
#' * `raw_data` -- immutable imported data
#' * `standardized_data` -- after standardization (names, types, values)
#' * `clean_data` -- after cleaning and validation
#' * `metadata` -- synchronized dataset attributes
#'
#' @details
#' Key functionalities include:
#' * Validation of data frame structure and required columns
#' * Type inference and safe coercion during standardization
#' * Schema definition and diagnostics
#' * Label management for variables and values
#' * Cleaning and deletion log scaffolding
#' * Autosave and export helpers
#' * Hash fingerprinting for data integrity
#' * Cross-object linking and validation
#'
#' State (data stages, maps, labels, schemas, logs, linked objects) is held in
#' private fields and accessed through `get()` / `set()` and the dataset
#' accessors rather than as public fields.
#'
#' @examples
#' \dontrun{
#'   df <- data.frame(id = 1:5, value = c(3,4,NA,5,6))
#'   d <- Data$new(data = df, dataset_name = "Example")
#'   d$validate()
#'   d$standardize()
#'   d$get_column_info()
#'   d$save_object("ExampleData.rds")
#' }
#'
#' @seealso [HouseholdData], [MortalityHouseholdData], [RosterData]
#' @export
Data <- R6::R6Class(
  classname = "Data",
  inherit = Asset,

  public = list(
    # Core data & state
    #
    # NOTE: The following fields are stored in private storage and
    # exposed exclusively through the inherited `Asset` API:
    #
    #   * `raw_data`, `standardized_data`, `clean_data` — data payloads
    #     (also exposed via read/write active bindings for legacy read
    #     access; prefer `get()`/`set()` in new code).
    #   * `variable_schema`, `indicator_schema`, `dependency_schema` —
    #     schemas.
    #   * `uuid`, `required_columns`, `other_columns` — structural
    #     metadata.
    #   * `cleaning_log`, `deletion_log` — nested R6 log objects (invoke
    #     their methods via `call(field = "cleaning_log", member = ...)`).
    #   * `data_quality_flags`, `data_diagnostics`, `cleaning_log_issues`
    #     — diagnostic data.
    #   * `variable_map`, `variable_label`, `value_map`, `value_label` —
    #     mappings and labels.
    #
    # Access these through:
    #   d$get(field = "..variable_map")
    #   d$set(field = "..variable_map", value = list(...))
    #   d$call(field = "get_data", stage = "raw")

    #' @description
    #' Initialize a new Data object with survey data
    #'
    #' @param data Data frame containing the survey data
    #' @param metadata Optional list of metadata attributes
    #' @param dataset_name Character name for the dataset (default: "Data")
    #' @param uuid Character name of the UUID column (required)
    #' @param variable_map Optional named list mapping variable roles to column names
    #' @param value_map Optional named list mapping canonical values to dataset values
    #'
    #' @return A new Data R6 object
    initialize = function(
      data = NULL,
      dataset_name = "Data",
      uuid = NULL
    ) {

      private$..phr_try(
        {

          # Step 1: Super-initialize
          result <- phrutils::phr_try_step(
            {
              super$initialize(name = dataset_name)
            },
            step = private$..phr_txt("Check raw data"),
            hint = private$..phr_txt("Ensure raw data exists before standardization")
          )
          if (phrutils::phr_failed(result)) {
            return(result)
          }

          private$..touch(
            log = TRUE,
            touch = FALSE,
            display = FALSE,
            name = paste0(dataset_name, "$initialize"),
            message = private$..phr_txt("Started initialization for {dataset_name} as Data object.")
          )

          # Step 2: Core checks
          result <- phrutils::phr_try_step(
            {
              private$..initialize_core_checks(
                data = data,
                uuid = if(!is.null(uuid) & is.character(uuid)) {uuid} else {"uuid"},
                dataset_name = dataset_name
              )
            },
            step = private$..phr_txt("Check raw data"),
            hint = private$..phr_txt("Ensure raw data exists before standardization")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE,
              touch = FALSE,
              display = FALSE,
              name = paste0(dataset_name, "$initialize$core_checks"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          if (is.null(data)) {
            phrutils::phr_error(
              private$..phr_txt("No data provided for initialization."),
              origin = dataset_name
            )
          }

          # Step 3: Setting fields
          result <- phrutils::phr_try_step(
            {
              private$..initialize_set_fields(
                data = data,
                dataset_name = dataset_name,
                uuid = if(!is.null(uuid) & is.character(uuid)) {uuid} else {"uuid"}
              )
            },
            step = private$..phr_txt("Set initial fields for the Data object."),
            hint = private$..phr_txt("Check the input arguments for Data object initialization.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE,
              touch = FALSE,
              display = FALSE,
              name = paste0(dataset_name, "$initialize$set_fields"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 4: Load schemas
          result <- phrutils::phr_try_step(
            {
              private$..initialize_load_schemas()
            },
            step = private$..phr_txt("Loading default variable, dependency, and indicator schemas."),
            hint = private$..phr_txt("Check xlsx schema files content, location, or the private list for the file paths.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE,
              touch = FALSE,
              display = FALSE,
              name = paste0(dataset_name, "$initialize$load_schemas"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 5: Map initial schema vars from raw data and variable schema
          result <- phrutils::phr_try_step(
            {
              # Populate variable and value maps on initalization.
              private$..map_schema_vars(stage = "raw")
            },
            step = private$..phr_txt("Map schema vars in initialize."),
            hint = private$..phr_txt("Check the dataset or variable schema for corruption or other issues.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE,
              touch = FALSE,
              display = FALSE,
              name = paste0(dataset_name, "$initialize$map_schema_vars"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          private$..touch(
            log = TRUE,
            touch = TRUE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$initialize"),
            message = private$..phr_txt("{dataset_name} initialized with {nrow(data)} records as Data object.")
          )

        },
        on_error = "abort",
        origin = paste0(dataset_name, "$initialize")
      )
    },

    #' Summarize Data Object
    #'
    #' @description
    #' Generates a summary of the dataset and its current state
    #'
    #' @return List with summary information including dataset name, record/column counts,
    #'   validation status, schemas, and labels
    summary = function() {
      private$..phr_try(
        {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$summary"),
            message = private$..phr_txt("Summarizing {private$..dataset_name}...")
          )

          if (is.null(private$..raw_data)) {
            phrutils::phr_warning(
              private$..dataset_name,
              private$..phr_txt("No data loaded for summary.")
            )
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$summary"),
              message = private$..phr_txt("Summary skipped: no data loaded for {private$..dataset_name}.")
            )
            return(NULL)
          }

          summary_list <- list(
            dataset_name = private$..dataset_name,
            n_records = nrow(private$..raw_data),
            n_columns = ncol(private$..raw_data),
            uuid = private$..uuid,
            validated = private$..validated,
            standardized = private$..standardized,
            cleaned = private$..cleaned,
            required_columns = private$..required_columns,
            variable_map = private$..variable_map,
            labels_defined = list(
              vars = names(private$..variable_label),
              value_labelled_vars = names(private$..value_label)
            ),
            variable_schema_attached = !is.null(private$..variable_schema),
            indicator_schema_attached = !is.null(private$..indicator_schema),
            dependency_schema_attached = !is.null(private$..dependency_schema)
          )

          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$summary"),
            message = private$..phr_txt("Summary of {private$..dataset_name} complete.")
          )

          summary_list
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$summary")
      )
    },

    # Data access

    #' Get Data at Specified Stage
    #'
    #' @description
    #' Retrieves the data frame at the specified processing stage
    #'
    #' @param stage Character string: "raw", "standardized", or "clean"
    #'
    #' @return Data frame at the specified stage, or NULL if stage not yet available
    get_data = function(stage = c("raw", "standardized", "clean")) {
      stage <- match.arg(stage)
      private$..phr_try(
        {
          if (stage == "raw") {
            return(private$..raw_data)
          }
          if (stage == "standardized") {
            return(private$..standardized_data)
          }
          if (stage == "clean") return(private$..clean_data)
        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$get_data")
      )
    },

    #' Get Data with Fallback Logic
    #'
    #' @description
    #' Internal helper to retrieve data from a Data object with automatic fallback to available stages
    #'
    #'
    #' @param data_obj Data class object to retrieve data from
    #' @param stage Character string specifying preferred stage: "clean", "standardized", or "raw"
    #'
    #' @return List with 'data' (data frame) and 'stage' (character) elements, or NULL if no data found
    #'
    #' @details
    #' Priority order depends on requested stage:
    #' * If "clean": clean -> standardized -> raw
    #' * If "standardized": standardized -> clean -> raw
    #' * If "raw": raw -> clean -> standardized
    get_data_with_fallback = function(
      data_obj,
      stage = c("clean", "standardized", "raw")
    ) {
      stage <- match.arg(stage)

      private$..phr_try(
        {
          # Define priority order based on requested stage
          if (stage == "clean") {
            priority_order <- c("clean", "standardized", "raw")
          } else if (stage == "standardized") {
            priority_order <- c("standardized", "clean", "raw")
          } else {
            priority_order <- c("raw", "clean", "standardized")
          }

          # Try each stage in priority order
          # Data payloads live in private storage (no public fields or active
          # bindings), so they must be read through get_data().
          for (stage_name in priority_order) {
            data <- data_obj$get_data(stage = stage_name)

            if (!is.null(data) && is.data.frame(data) && nrow(data) > 0) {
              return(list(data = data, stage = stage_name))
            }
          }

          # If no data found, return NULL
          return(NULL)
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$..get_data_with_fallback")
      )
    },



    # Validation pipeline

    #' Validate Data
    #'
    #' @description
    #' Validates the data structure, required columns, and data quality flags at a specified stage
    #'
    #' @param stage Character string specifying data stage: "raw", "standardized", or "clean".
    #'   If missing, automatically selects stage based on data state.
    #'
    #' @return Logical indicating validation success (invisibly)
    #'
    #' @details
    #' Validation process:
    #' 1. Calls pre_validate() hook for subclass-specific checks
    #' 2. Validates data frame structure and required columns
    #' 3. Checks quality flags if present
    #' 4. Calls post_validate() hook for additional validation
    #' 5. Updates metadata and sets validated flag
    validate = function(stage = c("raw", "standardized", "clean")) {
      validated <- TRUE
      had_warnings <- FALSE

      private$..phr_try(
        {
          private$..touch(
            log = TRUE,
            touch = FALSE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$validate"),
            message = private$..phr_txt("Starting validation for {private$..dataset_name}...")
          )

          # Step 1: Get data for validation
          result <- phrutils::phr_try_step(
            {
              # Auto-select stage based on data state if default stage argument is used
              if (missing(stage)) {
                if (private$..cleaned) {
                  stage <- "clean"
                } else if (private$..standardized) {
                  stage <- "standardized"
                } else {
                  stage <- "raw"
                }
              } else {
                stage <- match.arg(stage)
              }

              df <- self$get_data(stage)
            },
            step = private$..phr_txt("Check raw data"),
            hint = private$..phr_txt("Ensure raw data exists before standardization")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE,
              touch = FALSE,
              display = FALSE,
              name = paste0(private$..dataset_name, "$validate$get_data"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          df <- result

          # Step 2: Pre validate hook
          result <- phrutils::phr_try_step(
            {
              private$..pre_validate()
            },
            step = private$..phr_txt("pre validate hook"),
            hint = private$..phr_txt("Check sub class specific pre hook validation")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE,
              touch = FALSE,
              display = FALSE,
              name = paste0(private$..dataset_name, "$validate$pre_validate"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 3: Core checks

          result <- phrutils::phr_try_step(
            {
              had_warnings <- private$..validate_core_checks(
                df = df,
                had_warnings = had_warnings
              )

              had_warnings
            },
            step = private$..phr_txt("core validation checks"),
            hint = private$..phr_txt("Check the format and content of the raw data.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE,
              touch = FALSE,
              display = FALSE,
              name = paste0(private$..dataset_name, "$validate$core_checks"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          had_warnings <- result

          # Step 4: Variable Map Checks

          result <- phrutils::phr_try_step(
            {
              mapped <- unlist(private$..variable_map, use.names = FALSE)
              missing_mapped <- setdiff(mapped, names(df))

              if (length(missing_mapped) > 0) {
                phrutils::phr_warning(
                  private$..dataset_name,
                  private$..phr_txt(
                    "Mapped columns missing: {paste(missing_mapped, collapse=', ')}"
                  )
                )
                had_warnings <- TRUE
              }

              had_warnings

            },
            step = private$..phr_txt("pre validate hook"),
            hint = private$..phr_txt("Check sub class specific pre hook validation")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE,
              touch = FALSE,
              display = FALSE,
              name = paste0(private$..dataset_name, "$validate$variable_map_checks"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          had_warnings <- result

          # Step 5: Value Map Checks

          result <- phrutils::phr_try_step(
            {
              private$..validate_value_map_checks(
                df = df,
                had_warnings = had_warnings
              )
            },
            step = private$..phr_txt("Run value map validation checks"),
            hint = private$..phr_txt(
              "Check value map roles, linked columns, and mapped values."
          ))
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE,
              touch = FALSE,
              display = FALSE,
              name = paste0(private$..dataset_name, "$validate$value_map_checks"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          had_warnings <- result

          # Step 6: Post validation hook

          result <- phrutils::phr_try_step(
            {
              private$..post_validate(df)
            },
            step = private$..phr_txt("Run value map validation checks"),
            hint = private$..phr_txt(
              "Check value map roles, linked columns, and mapped values."
              )
            )
            if (phrutils::phr_failed(result)) {
              private$..touch(
                log = TRUE,
                touch = FALSE,
                display = FALSE,
                name = paste0(private$..dataset_name, "$validate$post_validate"),
                message = result$error,
                level = "error"
              )
              return(result)
            }

            pv <- result

          # Combine everything
          validated <- (!had_warnings) && pv

          private$..validated <- validated

          # ..validated is assigned directly (not via set()), so bump the version here.
          private$..touch(
            log = TRUE,
            touch = TRUE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$validate"),
            message = private$..phr_txt("{private$..dataset_name} validation complete (validated = {validated}).")
          )

        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$validate")
      )

      invisible(private$..validated)
    },

    # Standardize (adds type coercion helper)

    #' Standardize Data
    #'
    #' @description
    #' Standardizes column names, types, and values according to variable schema and mappings
    #'
    #' @param stage Character string specifying source stage: "clean", "standardized", or "raw" (default: "clean")
    #'
    #' @return Invisible self for method chaining
    #'
    #' @details
    #' Standardization process:
    #' 1. Calls pre_standardize() hook
    #' 2. Copies source data to standardized_data
    #' 3. Standardizes column names (lowercase, snake_case)
    #' 4. Coerces types based on variable schema
    #' 5. Standardizes categorical values using value_map
    #' 6. Calls post_standardize() and post_standardize_domain() hooks
    #' 7. Updates metadata and sets standardized flag
    standardize = function(
      stage = c("clean", "standardized", "raw")
    ) {
      stage <- match.arg(stage)

      private$..touch(
        log = TRUE,
        touch = FALSE,
        display = FALSE,
        name = paste0(private$..dataset_name, "$standardize"),
        message = private$..phr_txt("Standardization process for {private$..dataset_name} started...")
      )

      private$..phr_try(
        {
          # Step 1: Ensure raw_data exists and validation
          result <- phrutils::phr_try_step(
            {
              private$..standardize_check_prerequisites()
            },
            step = private$..phr_txt("Check raw data"),
            hint = private$..phr_txt("Ensure raw data exists before standardization")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$check_prerequisites"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 2: Run pre_standardize hook

          result <- phrutils::phr_try_step(
            {
              private$..pre_standardize(stage = stage)
            },
            step = private$..phr_txt("Pre-standardize hook"),
            hint = private$..phr_txt("Subclass-specific setup before standardization")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$pre_standardize"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 3: Initial map schema vars and labels
          # Update variable and value maps after pre_standardize
          # (Done now in case pre_standardize added new columns or values)

          result <- phrutils::phr_try_step(
            {
              private$..map_schema_vars(stage = "raw")
              private$..map_schema_labels()
            },
            step = private$..phr_txt("Map schema variables"),
            hint = private$..phr_txt("Auto-map schema variables to dataset columns")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$map_schema_vars"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 4: Setup for main standardize

          result <- phrutils::phr_try_step(
            {

              private$..touch(
                log = TRUE, touch = FALSE, display = FALSE,
                name = paste0(private$..dataset_name, "$standardize$start"),
                message = private$..phr_txt("Standardizing {private$..dataset_name}...")
              )
              data_copy <- private$..raw_data
              sch <- private$..variable_schema %||% data.frame()
              # reset other-columns tracker
              private$..other_columns <- list()
              var_schema <- private$..variable_schema #names(sch$types %||% list())

              other_col_patterns <- c(
                "_other_text$",
                "_other_specify$",
                "_other_value$",
                "_autre$",
                "_other$"
              )

              list(
                data_copy = data_copy,
                sch = sch,
                var_schema = var_schema,
                other_col_patterns = other_col_patterns
              )

            },
            step = private$..phr_txt("Setup of main standardize process"),
            hint = private$..phr_txt("")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$setup"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          data_copy <- result$data_copy
          sch <- result$sch
          var_schema <- result$var_schema
          other_col_patterns <- result$other_col_patterns

          # Step 5-7: For Loop - Schema type conversion and inferred other column registration

          result <- phrutils::phr_try_step(
            {
              for (nm in names(data_copy)) {

                col <- data_copy[[nm]]
                origin_tag <- paste0(private$..dataset_name, "$standardize$", nm)

                # (a) SCHEMA TYPE CONVERSION
                type_result <- private$..standardize_type_conversion(
                  nm = nm,
                  col = col,
                  schema = var_schema,
                  variable_map = private$..variable_map)

                if (type_result$handled) {
                  data_copy[[nm]] <- type_result$value
                  next
                }

                # (b) INFERENCE-BASED COERCION (non-schema columns only)
                new <- private$..standardize_inference_conversion(
                      nm = nm,
                      col = col
                    )

                data_copy[[nm]] <- new

                # (c) DETECT LIKELY "OTHER" COLUMNS and REGISTER (non-schema columns only)

                private$..standardize_register_inferred_other_column(
                  nm = nm,
                  col = new,
                  data = data_copy
                )

              }

              private$..touch(
                log = TRUE, touch = FALSE, display = FALSE,
                name = paste0(private$..dataset_name, "$standardize$type_conversion"),
                message = private$..phr_txt(
                  "Type conversion processed {length(names(data_copy))} column(s); {length(private$..other_columns)} other column(s) registered."
                )
              )

              data_copy

            },
            step = private$..phr_txt("Column type conversions"),
            hint = private$..phr_txt("Check expected types in the variable schema vs. what is in the target dataset column {nm}.")
            )
            if (phrutils::phr_failed(result)) {
              private$..touch(
                log = TRUE, touch = FALSE, display = FALSE,
                name = paste0(private$..dataset_name, "$standardize$type_conversion"),
                message = result$error,
                level = "error"
              )
              return(result)
            }

          data_copy <- result

          # Step 8: Process Select Multiple Column handling (incl. select multiple related other columns)

          result <- phrutils::phr_try_step(
            {

                # (d) PROCESS SELECT_MULTIPLE COLUMNS
                data_copy <- private$..standardize_process_select_multiple_columns(
                  data = data_copy,
                  schema = var_schema
                )

                data_copy
            },
            step = private$..phr_txt("Process select_multiple columns"),
            hint = private$..phr_txt("Check formatting issues of select multiple columns in the dataset.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$select_multiple"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          data_copy <- result

          # Step 9: Register Schema Identified Other Columns, if not already added
          # This step shouldnt return anything in result, the private helper
          # internally should register the identified other columns.
          result <- phrutils::phr_try_step(
            {
              private$..standardize_register_schema_other_columns(
                data = data_copy,
                schema = var_schema,
                stage = stage
              )

            },
            step = private$..phr_txt("Process schema identified other columns"),
            hint = private$..phr_txt("Check variables identified as other variables in the variable_schema.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$schema_other_columns"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 10: Processing Indicator Schema (before assigning standardized data)
          result <- phrutils::phr_try_step(
            {

              working_data <- data_copy

              if (nrow(private$..indicator_schema) > 0) {
                private$..touch(
                  log = TRUE, touch = FALSE, display = FALSE,
                  name = paste0(private$..dataset_name, "$standardize$indicators"),
                  message = private$..phr_txt(
                    "Processing {nrow(private$..indicator_schema)} indicator(s) from indicator schema..."
                  )
                )

                for (i in seq_len(nrow(private$..indicator_schema))) {
                  working_data <- private$..standardize_process_indicator_schema(
                    working_data = working_data,
                    indicator_row = private$..indicator_schema[i, , drop = FALSE]
                  )
                }

                private$..touch(
                  log = TRUE, touch = FALSE, display = FALSE,
                  name = paste0(private$..dataset_name, "$standardize$indicator_schema"),
                  message = private$..phr_txt(
                    "Processed {nrow(private$..indicator_schema)} indicator(s) from indicator schema; {ncol(working_data) - ncol(data_copy)} new column(s) added."
                  )
                )
              }
              working_data
            },
            step = private$..phr_txt("Process indicator schema"),
            hint = private$..phr_txt("Check content of indicator schema.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$indicator_schema"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Update data_copy with result from step
          data_copy <- result

          # Step 11: Generate cluster_id_numeric from cluster_id, if mapped
          result <- phrutils::phr_try_step(
            {
              private$..standardize_cluster_id_numeric(
                data = data_copy,
                variable_map = private$..variable_map
              )
            },
            step = private$..phr_txt("Generate cluster_id_numeric if cluster_id exists"),
            hint = private$..phr_txt("Check the content or presence of cluster_id.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$cluster_id_numeric"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Update data_copy with result from step
          data_copy <- result



          # Step 12: Set standardized data
          result <- phrutils::phr_try_step(
            {

              self$set(field = "..standardized_data", value = data_copy)

              private$..standardized <- TRUE
              private$..touch(
                log = TRUE, touch = FALSE, display = FALSE,
                name = paste0(private$..dataset_name, "$standardize$complete"),
                message = private$..phr_txt(
                  "{private$..dataset_name} standardization complete."
                )
              )

            },
            step = private$..phr_txt("Set ..standardized data"),
            hint = private$..phr_txt("Check if ..standardized data set properly.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$set_standardized_data"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 13: Run quality checks - create data quality flags

          result <- phrutils::phr_try_step(
            {

              if (
                !is.null(private$..standardized_data) &&
                !is.null(private$..variable_schema)
              ) {
                private$..touch(
                  log = TRUE, touch = FALSE, display = FALSE,
                  name = paste0(private$..dataset_name, "$standardize$quality_checks"),
                  message = private$..phr_txt(
                    "Running quality checks on {private$..dataset_name}..."
                  )
                )
                private$..standardize_run_quality_checks(stage = "standardized")
              }

            },
            step = "Run quality checks",
            hint = private$..phr_txt(
              "Check dependency schema and type validations"
            )
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$quality_checks"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 14: Subclass extension hook
          result <- phrutils::phr_try_step(
            {
              private$..post_standardize()
            },
            step = "Post-standardize hook",
            hint = private$..phr_txt("Subclass-specific processing after standardization")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$post_standardize"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 15: Final map schema vars and labels
          result <- phrutils::phr_try_step(
            {
              private$..map_schema_vars(stage = "standardized")
              private$..map_schema_labels()
            },
            step = private$..phr_txt("Update variable and value maps (final)"),
            hint = private$..phr_txt("Final map update after post-standardize")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$final_map_schema_vars"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          private$..touch(
            log = TRUE,
            touch = FALSE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$standardize"),
            message = private$..phr_txt("{private$..dataset_name} was standardized and stored in ..standardized_data .")
          )

        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$standardize")
      )
    },

    # Cleaning & Deletion Logs

    #' @description
    #' Generate cleaning and deletion log entries from data quality flags.
    #'
    #' Populates the existing CleaningLog with entries for each quality flag violation.
    #' Populates the DeletionLog for flags with action "flag_delete" and for duplicate
    #' values in variables marked as unique in the variable schema.
    #' Must be called after ..standardize_run_quality_checks() has been executed.
    #'
    #' @param stage Data stage to use ("standardized" or "clean")
    #' @param overwrite If TRUE, clears existing log before adding new entries
    #' @return Invisible private$..cleaning_log
    generate_cleaning_log = function(
      stage = "standardized",
      overwrite = FALSE
    ) {
      private$..phr_try(
        {

          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$generate_cleaning_log"),
            message = private$..phr_txt("Generating cleaning log for {private$..dataset_name} from stage '{stage}'...")
          )

          # Step 1: Getting data

          result <- phrutils::phr_try_step({

            df <- self$get_data(stage)
            if (is.null(df)) {
              phrutils::phr_error(
                private$..dataset_name,
                private$..phr_txt("No data available at stage '{stage}'.")
              )
            }
            df
          },
          step = private$..phr_txt("Load data for generating cleaning log"),
          hint = private$..phr_txt("Check if standardized data is available. Should use standardized data for cleaning log generation.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_cleaning_log$get_data"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          df <- result

          # Step 2: Pre-generate cleaning log hook

          result <- phrutils::phr_try_step({

          private$..pre_generate_cleaning_log(stage = stage)

          },
          step = private$..phr_txt("pre generate cleaning log hook"),
          hint = private$..phr_txt("Check any subclass specific handling for generating cleaning logs")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_cleaning_log$pre_hook"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 3: Setup for Generate Cleaning Log

          result <- phrutils::phr_try_step({

            # Warns on no quality flags
            if (is.null(private$..data_quality_flags)) {
              phrutils::phr_warning(
                private$..dataset_name,
                "No data quality flags available. Run ..standardize_run_quality_checks() first."
              )
              return(invisible(private$..cleaning_log))
            }

            # Clear log if requested
            if (overwrite) {
              private$..cleaning_log$clear()
            }

            # Extract flag_* columns (excluding UUID)
            # Note: All quality check flags now use "flag_" prefix
            flag_df <- private$..data_quality_flags
            flag_cols <- grep("^flag_", names(flag_df), value = TRUE)
            flag_cols <- setdiff(flag_cols, private$..uuid)

            # Get enum_id and device_id from variable_map if available
            enum_id_col <- private$..variable_map$enum_id %||% NA_character_
            device_id_col <- private$..variable_map$device_id %||% NA_character_

            results<- list(
              flag_df = flag_df,
              flag_cols = flag_cols,
              enum_id_col = enum_id_col,
              device_id_col = device_id_col
            )

            results

          },
          step = private$..phr_txt("setup for generate cleaning log"),
          hint = private$..phr_txt("check if cleaning log exists in the data object, if ..data_quality_flags exist, or if enumerator or device id are appropraitely set in the variabale map.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_cleaning_log$setup"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          flag_df <- result$flag_df
          flag_cols <- result$flag_cols
          enum_id_col <- result$enum_id_col
          device_id_col <- result$device_id_col

          entries_added <- 0
          deletions_added <- 0

          # Step 4: Generate cleaning log entries from data quality flags
          # Data quality flags are generated during the 'standardize' step

          result <- phrutils::phr_try_step({

            for (col in flag_cols) {

              res <- private$..generate_cleaning_log_process_flag(
                col = col,
                flag_df = flag_df,
                df = df,
                stage = stage,
                enum_id_col = enum_id_col,
                device_id_col = device_id_col,
                entries_added = entries_added,
                deletions_added = deletions_added
              )
              entries_added <- res$entries_added
              deletions_added <- res$deletions_added
            }

            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_cleaning_log$quality_flags"),
              message = private$..phr_txt(
                "Generated {entries_added} cleaning log entries and {deletions_added} deletion log entries from {length(flag_cols)} quality flag(s)."
              )
            )

            results <- list(
              entries_added = res$entries_added,
              deletions_added = res$deletions_added
            )

            results

          },
          step = private$..phr_txt("generating cleaning log entries from data quality flags"),
          hint = private$..phr_txt("Check definition of rules in dependency schema. ")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_cleaning_log$quality_flags"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          entries_added <- result$entries_added
          deletions_added <- result$deletions_added

          # Step 5: Process Other Columns

          result <- phrutils::phr_try_step({

            private$..generate_cleaning_log_other_columns(
              df = df,
              enum_id_col = enum_id_col,
              device_id_col = device_id_col
            )

          },
          step = private$..phr_txt("Adding other column cleaning entries"),
          hint = private$..phr_txt("Check other columns in datasets and listed in variable schema.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_cleaning_log$other_columns"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 6: Process Unique Variable Constraints

          result <- phrutils::phr_try_step({

            private$..generate_cleaning_log_unique_constraints(
              df = df,
              enum_id_col = enum_id_col,
              device_id_col = device_id_col,
              stage = stage
            )

          },
          step = private$..phr_txt("Adding cleaning log entries from unique variable constraints"),
          hint = private$..phr_txt("Check unique variable constraints from variable schema")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_cleaning_log$unique_constraints"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 7: Post Generate Cleaning Log Hook

          result <- phrutils::phr_try_step({

          private$..post_generate_cleaning_log(stage = stage)

          },
          step = private$..phr_txt("post generate cleaning log hook"),
          hint = private$..phr_txt("Check subclass specific post generate cleaning log hook for issues.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_cleaning_log$post_hook"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # ..cleaning_log/..deletion_log are updated in place (not via set()).
          private$..touch(
            log = TRUE,
            touch = TRUE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$generate_cleaning_log"),
            message = private$..phr_txt("Cleaning log for {private$..dataset_name} was successfully generated and stored in ..cleaning_log.")
          )

          invisible(private$..cleaning_log)
        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$generate_cleaning_log")
      )
    },



    # Cleaning

    #' Clean Data
    #'
    #' @description
    #' Applies cleaning operations from cleaning_log and deletion_log to standardized data
    #'
    #' @return Invisible self for method chaining
    #'
    #' @details
    #' Cleaning process:
    #' 1. Validates data if not already validated
    #' 2. Ensures data is standardized
    #' 3. Copies standardized_data to clean_data
    #' 4. Applies cleaning log edits (if present)
    #' 5. Applies deletion log removals (if present)
    #' 6. Updates metadata and sets cleaned flag
    clean = function() {
      private$..phr_try(
        {

          private$..touch(
            log = TRUE,
            touch = FALSE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$clean"),
            message = private$..phr_txt("Clean process started for {private$..dataset_name}")
          )

          # Step 1: Check Validation

          result <- phrutils::phr_try_step({

            # Run validation to ensure data is validated before cleaning
            self$validate()

            if (!private$..validated) {
              phrutils::phr_warning(
                message = private$..phr_txt(
                  "Data validation failed. Proceeding with cleaning with caution."
                ),
                origin = paste0(private$..dataset_name, "$clean")
              )
            }

          },
          step = private$..phr_txt("check validation in clean"),
          hint = private$..phr_txt("Check the integrity and mapping of the variable and value maps. Possibly mapped values that do not exist in the dataset.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$clean$check_validation"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 2: Getting data
          result <- phrutils::phr_try_step({
            private$..clean_setup()
          },
          step = private$..phr_txt("Setup cleaning dataset"),
          hint = private$..phr_txt("Check data availability and fallback logic")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$clean$setup"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 3: Pre-clean hook
          result <- phrutils::phr_try_step({
            # Run any specified sub class pre cleaning
            private$..pre_clean()
          },
          step = private$..phr_txt("Setup cleaning dataset"),
          hint = private$..phr_txt("Check data availability and fallback logic")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$clean$pre_clean"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 4: Validate cleaning log
          result <- phrutils::phr_try_step({

            if (
              !is.null(private$..cleaning_log) &&
              inherits(private$..cleaning_log, "CleaningLog")
            ) {

            # validation (internal + schema)
            private$..cleaning_log$validate()

            # post-validate: check cleaning log against dataset
            private$..cleaning_log$validate_cl_against_dataset(self, stage = "clean")
            }

          },
          step = private$..phr_txt("Validate cleaning log"),
          hint = private$..phr_txt("Check the structure, validity, and content of the cleaning log")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$clean$validate_cleaning_log"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 5: Apply cleaning log
          result <- phrutils::phr_try_step({

            if (
              !is.null(private$..cleaning_log) &&
              inherits(private$..cleaning_log, "CleaningLog")
            ) {

              # apply changes (authoritative mode option A)
              if (nrow(private$..cleaning_log$get(field = "..log_df")) > 0) {

                self$set(
                  field = "..clean_data",
                  value = private$..clean_apply_cleaning_changes(
                    df = private$..clean_data,
                    log_df = private$..cleaning_log$get(field = "..log_df"),
                    uuid_col = private$..uuid
                  )
                )

                private$..touch(
                  log = TRUE, touch = FALSE, display = FALSE,
                  name = paste0(private$..dataset_name, "$clean$apply_cleaning_log"),
                  message = private$..phr_txt(
                    "Applied {nrow(private$..cleaning_log$get(field = '..log_df'))} cleaning log entr(ies) to {private$..dataset_name}."
                  )
                )
              }
            }
          },
          step = private$..phr_txt("Apply cleaning log"),
          hint = private$..phr_txt("Check cleaning log has valid inputs.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$clean$apply_cleaning_log"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 6: Validate deletion log
          result <- phrutils::phr_try_step({

            if (
              !is.null(private$..deletion_log) &&
              inherits(private$..deletion_log, "DeletionLog")
            ) {
              private$..deletion_log$validate()
              private$..deletion_log$validate_dl_against_dataset(self, stage = "clean")
            }
          },
          step = private$..phr_txt("Validate deletion log"),
          hint = private$..phr_txt("Check deletion log has structure and if it has valid inputs.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$clean$validate_deletion_log"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 7: Apply deletion log
          result <- phrutils::phr_try_step({

            if (
              !is.null(private$..deletion_log) &&
              inherits(private$..deletion_log, "DeletionLog")
            ) {

              # apply deletions
              if (nrow(private$..deletion_log$get(field = "..log_df")) > 0) {
                delete_ids <- as.character(private$..deletion_log$get(field = "..log_df")$uuid)

                self$set(
                  field = "..clean_data",
                  value = private$..clean_data[
                    !as.character(private$..clean_data[[private$..uuid]]) %in%
                      delete_ids,
                  ]
                )

                private$..touch(
                  log = TRUE, touch = FALSE, display = FALSE,
                  name = paste0(private$..dataset_name, "$clean$apply_deletion_log"),
                  message = private$..phr_txt(
                    "Applied deletion log: {length(delete_ids)} uuid(s) requested for removal from {private$..dataset_name}."
                  )
                )
              }

            }
          },
          step = private$..phr_txt("Apply deletion log"),
                    hint = private$..phr_txt("Check deletion log has valid inputs.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$clean$apply_deletion_log"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 7: Post clean hook
          result <- phrutils::phr_try_step({
            private$..post_clean()
          },
          step = private$..phr_txt("Post clean hook"),
          hint = private$..phr_txt("Check subclass specific post hook handling.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$clean$post_clean"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          private$..cleaned <- TRUE

          private$..touch(
            log = TRUE,
            touch = FALSE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$clean"),
            message = private$..phr_txt("Data cleaning Complete. Cleaned data stored in ..clean_data")
          )
        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$clean")
      )
    },

    # Schema diagnostics

    #' Diagnose Data Against Schema
    #'
    #' @description
    #' Compares data columns against variable schema to identify type mismatches and invalid values
    #'
    #' @param stage Character string: "raw", "standardized", or "clean"
    #'
    #' @return Data frame with columns `required_variable`, `required_value`,
    #'   `required_type`, `mapped_variable`, `mapped_value`, `safely_coercible`,
    #'   `comment`, and `issues`. The same table is stored privately and can be
    #'   retrieved with `get(field = "..data_diagnostics_<stage>")`.
    #'
    #' @details
    #' For each variable in the schema:
    #' * Checks if type matches expected type
    #' * Validates values against allowed_values (if defined)
    #' * Reports all issues found
    #' Returns NULL if no schema is defined or no data available, leaving any
    #' previously stored diagnostics unchanged.
    data_diagnose = function(stage = c("raw", "standardized", "clean")) {

      stage <- match.arg(stage)

      private$..phr_try(
        {

          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$data_diagnose"),
            message = private$..phr_txt("Starting data diagnose for {private$..dataset_name} at stage '{stage}'...")
          )

          # Step 1. Get data for selected stage
          result <- phrutils::phr_try_step({
            df <- self$get_data(stage)
            if (is.null(df)) {
              phrutils::phr_warning(
                private$..dataset_name,
                private$..phr_txt(
                  "No data available at selected stage '{stage}'."
                )
              )
              private$..touch(
                log = TRUE, touch = FALSE, display = FALSE,
                name = paste0(private$..dataset_name, "$data_diagnose"),
                message = private$..phr_txt("Data diagnose skipped: no data available at stage '{stage}'.")
              )
              return(NULL)
            }
          },
          step = private$..phr_txt("Getting data for data diagnose"),
          hint = private$..phr_txt("Check availability of data at stage {stage}")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$data_diagnose$get_data"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          # Step 2. Setup
          result <- phrutils::phr_try_step({
            sch <- private$..variable_schema
            if (
              is.null(sch) ||
              (is.list(sch) && length(sch) == 0) ||
              (is.data.frame(sch) && nrow(sch) == 0)
            ) {
              phrutils::phr_warning(
                private$..dataset_name,
                private$..phr_txt("No variable schema defined.")
              )
              return(NULL)
            }



            sch_vars <- sch
            if ("rule_type" %in% names(sch_vars)) {
              sch_vars <- sch_vars[
                sch_vars$rule_type == "variable",
                ,
                drop = FALSE
              ]
            }

            if (nrow(sch_vars) == 0 || !"variable" %in% names(sch_vars)) {
              phrutils::phr_warning(
                private$..dataset_name,
                private$..phr_txt("No variable schema defined.")
              )
              return(NULL)
            }

            # Get current mappings
            vm <- private$..variable_map %||% list()
            vmap <- private$..value_map %||% list()

            # Iterate over each distinct variable referenced in the schema
            schema_vars <- unique(sch_vars$variable[
              !is.na(sch_vars$variable) & sch_vars$variable != ""
            ])
          },
          step = private$..phr_txt("Setup for data diagnose"),
          hint = private$..phr_txt("Check availability of data at stage {stage}")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$data_diagnose$setup"),
              message = result$error,
              level = "error"
            )
            return(result)
          }


          # Step 3. Build diagnostic table
          result <- phrutils::phr_try_step({

            diagnostic_rows <- list()

            for (var_role in schema_vars) {

              diagnostic_rows <- c(
                diagnostic_rows,
                private$..data_diagnose_build_table(
                  var_role = var_role,
                  sch_vars = sch_vars,
                  vm = vm,
                  vmap = vmap,
                  df = df
                )
              )
            }

            diagnostic_rows

          },
          step = private$..phr_txt("Build diagnostic rows"),
          hint = private$..phr_txt("Check variable schema, variable and value maps.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$data_diagnose$build_rows"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          diagnostic_rows <- result

          # Step 4.Convert diagnostic rows to dataframe
          result <- phrutils::phr_try_step({

            # Convert to data frame
            if (length(diagnostic_rows) == 0) {
              # Empty schema or no variables
              result <- data.frame(
                required_variable = character(0),
                required_value = character(0),
                required_type = character(0),
                mapped_variable = character(0),
                mapped_value = character(0),
                safely_coercible = logical(0),
                comment = character(0),
                issues = character(0),
                stringsAsFactors = FALSE
              )
            } else {
              result <- do.call(
                rbind,
                lapply(diagnostic_rows, function(row) {
                  data.frame(
                    required_variable = row$required_variable,
                    required_value = row$required_value,
                    required_type = row$required_type,
                    mapped_variable = row$mapped_variable,
                    mapped_value = row$mapped_value,
                    safely_coercible = row$safely_coercible,
                    comment = row$comment,
                    issues = row$issues,
                    stringsAsFactors = FALSE
                  )
                })
              )
            }
          },
          step = private$..phr_txt("Convert diagnostic rows to data frame"),
          hint = private$..phr_txt("Check variable schema, variable and value maps.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$data_diagnose$convert_rows"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          diagnostics <- result

          # Step 5. Store diagnostic table
          result <- phrutils::phr_try_step({

              # Store in data_diagnostics field
              self$set(field = paste0("..data_diagnostics_", stage), value = diagnostics)

            },
            step = private$..phr_txt("Store diagnostic table"),
            hint = private$..phr_txt("Check access to the private ..data_diagnostics field.")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$data_diagnose$store_diagnostics"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          try(private$..build_indicator_status(stage = stage), silent = TRUE)

          private$..touch(
            log = TRUE,
            touch = FALSE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$data_diagnose"),
            message = private$..phr_txt("Generated diagnostic table with {nrow(diagnostics)} row(s) for {private$..dataset_name}.")
          )

          # Return the table
          return(diagnostics)
        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$data_diagnose")
      )
    },

    #' Export Data to File
    #'
    #' @description
    #' Exports data from a specified stage to CSV, RDS, or XLSX format
    #'
    #' @param stage Character string: "clean", "standardized", or "raw"
    #' @param format Character string: "csv", "rds", or "xlsx"
    #' @param file_path Character string with output path (auto-generated if NULL)
    #'
    #' @return File path (invisibly)
    #'
    #' @details
    #' If file_path is NULL, generates filename as: \{dataset_name\}_\{stage\}.\{format\}
    export_data = function(
      stage = c("clean", "standardized", "raw"),
      format = c("csv", "rds", "xlsx"),
      file_path = NULL
    ) {
      stage <- match.arg(stage)
      format <- match.arg(format)
      private$..phr_try(
        {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$export_data"),
            message = private$..phr_txt("Starting export of {stage} data for {private$..dataset_name} as {format}...")
          )

          tryCatch({
          df <- self$get_data(stage)
          if (is.null(df)) {
            phrutils::phr_error(
              private$..dataset_name,
              private$..phr_txt(
                "No data available at stage '{stage}' to export."
              )
            )
          }
          if (is.null(file_path)) {
            file_path <- paste0(private$..dataset_name, "_", stage, ".", format)
          }
          if (format == "csv") {
            utils::write.csv(df, file_path, row.names = FALSE)
          } else if (format == "rds") {
            saveRDS(df, file_path)
          } else if (format == "xlsx") {
            if (!requireNamespace("openxlsx", quietly = TRUE)) {
              phrutils::phr_error(
                private$..dataset_name,
                private$..phr_txt(
                  "Package 'openxlsx' is required for XLSX export."
                )
              )
            }
            openxlsx::write.xlsx(df, file = file_path)
          }
          },
          error = function(e) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$export_data"),
              message = conditionMessage(e),
              level = "error"
            )
            stop(e)
          })

          private$..touch(
            log = TRUE,
            touch = FALSE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$export_data"),
            message = private$..phr_txt("Exported {stage} data to '{file_path}'")
          )

          invisible(file_path)
        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$export_data")
      )
    },

    # Linking & cross-object validation

    #' Add Linked Dataset
    #'
    #' @description
    #' Establishes a named link to another Data object for cross-validation
    #'
    #' @param name Character string with unique link name
    #' @param other_object Another Data R6 object to link to
    #' @param by_self_role Character string with role name in this object (e.g., "household_id")
    #' @param by_other_role Character string with role name in other object
    #'
    #' @return Logical TRUE (invisibly)
    #'
    #' @details
    #' Creates a foreign key relationship for use with validate_links().
    add_linked_dataset = function(
      name,
      other_object,
      by_self_role,
      by_other_role
    ) {
      private$..phr_try({
      if (missing(name) || !is.character(name) || length(name) != 1) {
        phrutils::phr_error(
          private$..dataset_name,
          private$..phr_txt("Link 'name' must be a single character string.")
        )
      }

      private$..touch(
        log = TRUE, touch = FALSE, display = FALSE,
        name = paste0(private$..dataset_name, "$add_linked_dataset"),
        message = private$..phr_txt("Adding linked dataset '{name}' to {private$..dataset_name}...")
      )

      allowed <- private$..data_registry()
      nms_allowed <- names(allowed)

      if(!(name %in% nms_allowed)) {
        phrutils::phr_error(message = private$..phr_txt("The name '{name}' is not in the allowed list of data object types to link to this Data object. Allowed types include: {nms_allowed} "))
      }

      exp_class <- allowed[[name]]

      if(!inherits(x = other_object, what = allowed[[name]])) {
        phrutils::phr_error(message = private$..phr_txt("The object does not match the expected class for the allowed data type to link to this Data object. For '{name} was expecting an object of class {exp_class}."))
      }

      private$..linked_objects[[name]] <- list(
        object = other_object,
        by_self_role = by_self_role,
        by_other_role = by_other_role
      )

      # ..linked_objects is assigned directly (not via set()), so bump the version here.
      private$..touch(
        log = TRUE,
        touch = TRUE,
        display = FALSE,
        name = paste0(private$..dataset_name, "$add_linked_dataset"),
        message = private$..phr_txt("Linked '{name}' to {private$..dataset_name} (by {by_self_role} -> {by_other_role}).")
      )

      invisible(TRUE)
      },
      on_error = "abort",
      origin = paste0(private$..dataset_name, "$add_linked_dataset")
      )
    },

    # Data Analytics Generation Hook

    #' @description
    #' Generate a DataAnalytics object for this dataset.
    #'
    #' Creates a unified `DataAnalytics` object that integrates both data quality
    #' checks and quantitative analysis. This is a generic hook that should be
    #' overridden by subclasses to return sector-specific DataAnalytics subclasses.
    #'
    #' @param stage The data stage to use ("standardized" or "clean")
    #' @param type Character type of analytics object to generate (default "general");
    #'   subclasses map this to sector-specific DataAnalytics classes
    #' @param analysis_config Optional analysis configuration (data analysis plan tibble)
    #' @return A DataAnalytics object or NULL
    generate_data_analytics = function(
      stage = c("standardized", "clean"),
      type = "general",
      analysis_config = NULL
    ) {
      stage <- match.arg(stage)

      private$..phr_try(
        {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$generate_data_analytics"),
            message = private$..phr_txt("Starting DataAnalytics generation (type '{type}', stage '{stage}') for {private$..dataset_name}...")
          )

          tryCatch({
          df <- self$get_data(stage)

          if (is.null(df)) {
            phrutils::phr_warning(
              private$..dataset_name,
              private$..phr_txt(
                "No {stage} data available for DataAnalytics generation."
              )
            )
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_data_analytics"),
              message = private$..phr_txt("DataAnalytics generation skipped: no {stage} data available.")
            )
            return(NULL)
          }

          builder <- private$..analytics_registry()[[type]]

          if (is.null(builder)) {
            phrutils::phr_error(
              message = paste(
                "Unknown analytics type:",
                type
              )
            )
          }

          analytics <- builder(
            data = df,
            stage = stage,
            analysis_config = analysis_config,
            parent = self
          )
          },
          error = function(e) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$generate_data_analytics"),
              message = conditionMessage(e),
              level = "error"
            )
            stop(e)
          })

          private$..touch(
            log = TRUE,
            touch = FALSE,
            display = FALSE,
            name = paste0(private$..dataset_name, "$generate_data_analytics"),
            message = private$..phr_txt("Generated DataAnalytics object for {private$..dataset_name}.")
          )

          return(analytics)
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$generate_data_analytics")
      )
    }
  ),

  private = list(

    ..dataset_name = NULL,
    ..validated = FALSE,
    ..standardized = FALSE,
    ..cleaned = FALSE,

    # @field ..raw_data Data frame containing the raw imported data.
    #   Never mutated after initialization. Access publicly via the
    #   `raw_data` active binding, `get(field = "raw_data")`, or
    #   `get_data(stage = "raw")`.
    # @keywords internal
    ..raw_data = NULL,

    # @field ..standardized_data Data frame after standardization of
    #   names, types, and values. Access publicly via the
    #   `standardized_data` active binding, `get(field = "standardized_data")`,
    #   or `get_data(stage = "standardized")`.
    # @keywords internal
    ..standardized_data = NULL,

    # @field ..clean_data Data frame after cleaning operations. Access
    #   publicly via the `clean_data` active binding,
    #   `get(field = "clean_data")`, or `get_data(stage = "clean")`.
    # @keywords internal
    ..clean_data = NULL,

    # -- Structural metadata (moved from public in comment 5853431834) --

    # @field ..uuid Character name of the UUID column. Access via
    #   `get(field = "..uuid")` / `set(field = "..uuid", value = …)`.
    # @keywords internal
    ..uuid = NULL,

    # @field ..required_columns Character vector of required column names.
    # @keywords internal
    ..required_columns = NULL,

    # @field ..optional_columns Character vector of required column names.
    # @keywords internal
    ..optional_columns = NULL, # non-required but commonly present columns

    # @field ..other_columns List of other (non-required) column names.
    # @keywords internal
    ..other_columns = list(),

    # -- Maps and labels (moved from public) --

    # @field ..variable_map List mapping variable roles to column names.
    # @keywords internal
    ..variable_map = list(),

    # @field ..value_map List mapping canonical values to dataset values.
    # @keywords internal
    ..value_map = list(),

    # @field ..variable_label Named list of presentation-ready variable
    #   labels (populated by ..map_schema_labels()).
    # @keywords internal
    ..variable_label = list(),

    # @field ..value_label Named list of presentation-ready value labels
    #   for categorical variables (populated by ..map_schema_labels()).
    # @keywords internal
    ..value_label = list(),

    # -- Schemas (moved from public) --

    # @field ..default_variable_schema_filename Default file name for variable schema xlsx file
    # Should be a character vector with the folder, filename and named `package`.
    # @keywords internal
    ..default_variable_schema_filename = c(
      "resources",
      "variable_schema_data_household_template.xlsx",
      package = "phr"
    ),

    # @field ..default_dependency_schema_filename Default file name for dependency schema xlsx file
    # Should be a character vector with the folder, filename and named `package`.
    # @keywords internal
    ..default_dependency_schema_filename = c(
      "resources",
      "dependency_schema_data_household_template.xlsx",
      package = "phr"
    ),

    # @field ..default_indicator_schema_filename Named list of presentation-ready value labels
    # @keywords internal
    ..default_indicator_schema_filename = c(
      "resources",
      "indicator_schema_data_household_template.xlsx",
      package = "phr"
    ),

    # @field ..variable_schema Variable schema with types and allowed values.
    # @keywords internal
    ..variable_schema = NULL,

    # @field ..indicator_schema Schema for indicator calculations.
    # @keywords internal
    ..indicator_schema = NULL,

    # @field ..dependency_schema Schema for variable dependencies.
    # @keywords internal
    ..dependency_schema = NULL,

    # -- Log objects and diagnostic data (moved from public) --

    # @field ..cleaning_log CleaningLog R6 object for tracking data
    #   corrections. Invoke its methods via
    #   `call(field = "..cleaning_log", member = "...")`.
    # @keywords internal
    ..cleaning_log = NULL,

    # @field ..deletion_log DeletionLog R6 object for tracking deletions.
    #   Invoke its methods via `call(field = "..deletion_log",
    #   member = "...")`.
    # @keywords internal
    ..deletion_log = NULL,

    # @field ..data_quality_flags Data frame storing quality flags per row.
    # @keywords internal
    ..data_quality_flags = NULL,

    # @field ..data_diagnostics Diagnostic data frame.
    # @keywords internal
    ..data_diagnostics_raw = NULL,
    ..data_diagnostics_standardized = NULL,
    ..data_diagnostics_clean = NULL,

    # @field ..indicator_status_* Indicator mapping status table per stage,
    #   rebuilt by `..build_indicator_status()` (called from `data_diagnose()`).
    # @keywords internal
    ..indicator_status_raw = NULL,
    ..indicator_status_standardized = NULL,
    ..indicator_status_clean = NULL,

    # @field ..cleaning_log_issues Data frame of cleaning-log rows that Data frame of cleaning-log rows that
    #   could not be applied (e.g. coercion failures).
    # @keywords internal
    ..cleaning_log_issues = NULL,

    # @field ..linked_objects list of Data class or subclass objects linked
    #   to this data object.
    # @keywords internal
    ..linked_objects = list(), # For dependency linking (name -> list(obj, by_self, by_other))

    # Additional Accessible Fields Hook
    #
    # @description
    # Returns Data-specific fields accessible via `get()`.
    #
    # @return Character vector of field names.
    ..additional_get_fields = function() {
      c(
        super$..additional_get_fields(),
        private$..data_field_names()
      )
    },

    # Additional Callable Fields Hook
    #
    # @description
    # Returns Data-specific methods callable via `call()`.
    #
    # @return Character vector of field names.
    ..additional_call_fields = function() {
      c(
        super$..additional_call_fields(),
        "summary",
        "get_data",
        "get_data_with_fallback",
        "validate",
        "standardize",
        "generate_cleaning_log",
        "clean",
        "data_diagnose",
        "export_data",
        "add_linked_dataset",
        "generate_data_analytics"
      )
    },

    # Additional Settable Fields Hook
    #
    # @description
    # Returns Data-specific fields that may be modified via `set()`.
    #
    # @return Character vector of field names.
    ..additional_set_fields = function() {
      c(
        super$..additional_set_fields(),
        private$..data_field_names()
      )
    },

    # Names of the private fields exposed through `get()`/`set()` on Data.
    ..data_field_names = function() {
      c(
        "..dataset_name",
        "..validated",
        "..standardized",
        "..cleaned",
        "..raw_data",
        "..standardized_data",
        "..clean_data",
        "..uuid",
        "..required_columns",
        "..optional_columns",
        "..other_columns",
        "..variable_map",
        "..value_map",
        "..variable_label",
        "..value_label",
        "..variable_schema",
        "..indicator_schema",
        "..dependency_schema",
        "..cleaning_log",
        "..deletion_log",
        "..data_quality_flags",
        "..data_diagnostics_raw",
        "..data_diagnostics_standardized",
        "..data_diagnostics_clean",
        "..indicator_status_raw",
        "..indicator_status_standardized",
        "..indicator_status_clean",
        "..cleaning_log_issues",
        "..linked_objects"
      )
    },

    # @field ..data_registry List of data object types and associated types
    # that are allowable for add_linked_object
    # @keywords internal
    ..data_registry = function() {
      list(
        general = "Data"
      )
    },

    # @field ..analytics_registry List of analytics objects and types that can be
    # created with generate_data_analytics
    # @keywords internal
    ..analytics_registry = function() {
      list(
        general = function(data,
                           stage,
                           analysis_config,
                           parent) {

            GeneralDataAnalytics$new(
              data = data,
              dap = analysis_config,
              parent_data_object = parent,
              dataset_name = paste0(private$..dataset_name, "_DataAnalytics"),
              data_stage_name = stage,
              data_hash = self$get(field = "..metadata", role = "hash_id"),
              variable_map = private$..variable_map,
              value_map = private$..value_map,
              variable_label = private$..variable_label,
              value_label = private$..value_label
            )
        }
      )
    },

    # Load, Validate, and Assign a Default Schema
    #
    # @description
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
    #   [system.file()] identifying the schema file to load, e.g.
    #   `c("resources", "file.xlsx", package = "pkg")`. The `package` element
    #   defaults to `"phr"` when absent.
    # @param target_field A character string giving the name of the field or
    #   active binding where the validated schema should be stored via
    #   `self$set()`.
    # @param required_cols A character vector of column names required for the
    #   schema to be considered valid.
    # @param schema_name A character string identifying the schema type (e.g.
    #   `"variable"`, `"dependency"`, `"indicator"`). Used to construct warning and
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

          schema_path <- phr_resource_path(filename)

          df_schema <- tryCatch(
            readxl::read_xlsx(schema_path),
            error = function(e) {

              phrutils::phr_warning(
                origin = paste0(
                  "Data$default_",
                  schema_name,
                  "_schema"
                ),
                message = private$..phr_txt("Failed to read {filename}: {e$message}")
              )

              return(NULL)
            }
          )

          if (
            isTRUE(
              private$..validate_table_schema(
                df_schema,
                required_cols = required_cols,
                origin = paste0(
                  "Data$validate_",
                  schema_name,
                  "_schema"
                )
              )
            )
          ) {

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

            phrutils::phr_warning(
              message = msg,
              origin = paste0(
                dataset_name,
                "Data$loading_",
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
          "Data$initialize_",
          schema_name,
          "_schema"
        )
      )
    },

    # Run Core Initialization Checks
    #
    # @description
    # Validates required inputs and dataset structure before object
    # initialization.
    #
    # @param data Input dataset.
    # @param uuid UUID column name.
    # @param dataset_name Dataset name used for logging and errors.
    #
    # @return Invisibly
    ..initialize_core_checks = function(
    data,
    uuid,
    dataset_name
    ) {

      if (is.null(data)) {
        phrutils::phr_error(
          private$..phr_txt(
            "No data provided for initialization."
          ),
          origin = dataset_name
        )
      }

      # --- NEW: enforce explicit uuid ---
      if (
        is.null(uuid) ||
        !is.character(uuid) ||
        length(uuid) != 1
      ) {

        phrutils::phr_error(
          dataset_name,
          private$..phr_txt(
            "You must supply a valid uuid column name when creating a Data object."
          )
        )

      }

      phrutils::phr_validate_dataframe(
        data,
        origin = dataset_name,
        soft = FALSE
      )

      if (!uuid %in% names(data)) {

        phrutils::phr_error(
          dataset_name,
          private$..phr_txt(
            "UUID column '{uuid}' not found in provided data."
          )
        )
      }
      TRUE
    },

    # Initialize Core Data Fields
    #
    # @description
    # Initializes core dataset fields, maps, and log objects during
    # Data object setup.
    #
    # @param data Raw dataset.
    # @param dataset_name Dataset name.
    # @param uuid UUID column name.
    #
    # @return Invisibly updates object fields.
    ..initialize_set_fields = function(
    data,
    dataset_name,
    uuid
    ) {

      self$set(
        field = "..raw_data",
        value = data
      )

      self$set(
        field = "..standardized_data",
        value = NULL
      )

      self$set(
        field = "..clean_data",
        value = NULL
      )

      self$set(
        field = "..dataset_name",
        value = dataset_name
      )

      self$set(
        field = "..uuid",
        value = uuid
      )

      self$set(
        field = "..required_columns",
        value = uuid
      )

      self$set(
        field = "..other_columns",
        value = list()
      )

      self$set(
        field = "..variable_map",
        value = if (!is.null(private$..variable_map)) {
          private$..variable_map
        } else {
          list(uuid = uuid)
        }
      )

      self$set(
        field = "..value_map",
        value = if (!is.null(private$..value_map)) {
          private$..value_map
        } else {
          list()
        }
      )

      self$set(
        field = "..cleaning_log",
        value = CleaningLog$new(
          log_name = paste0(
            dataset_name,
            "_CleaningLog"
          )
        )
      )

      self$set(
        field = "..deletion_log",
        value = DeletionLog$new(
          log_name = paste0(
            dataset_name,
            "_DeletionLog"
          )
        )
      )

    },

    # Load Default Schemas
    #
    # @description
    # Loads the default variable, dependency, and indicator schemas into
    # the corresponding private fields.
    #
    # @return Invisibly returns `TRUE`.
    ..initialize_load_schemas = function() {

      private$..load_default_schema(
        filename = private$..default_variable_schema_filename,
        target_field = "..variable_schema",
        required_cols = c(
          "rule_type",
          "variable",
          "value",
          "required",
          "type",
          "allowed",
          "col_names",
          "unique",
          "label",
          "comment",
          "question_type",
          "is_other",
          "other_column_link"
        ),
        schema_name = "variable",
        dataset_name = private$..dataset_name
      )

      private$..load_default_schema(
        filename = private$..default_dependency_schema_filename,
        target_field = "..dependency_schema",
        required_cols = c(
          "rule_type",
          "dep_name",
          "variables",
          "condition_if",
          "then",
          "action",
          "label",
          "comment"
        ),
        schema_name = "dependency",
        dataset_name = private$..dataset_name
      )

      private$..load_default_schema(
        filename = private$..default_indicator_schema_filename,
        target_field = "..indicator_schema",
        required_cols = c(
          "indicator_name",
          "function_name",
          "variables",
          "arguments",
          "label",
          "comment"
        ),
        schema_name = "indicator",
        dataset_name = private$..dataset_name
      )

      private$..touch(
        log = TRUE, touch = FALSE, display = FALSE,
        name = paste0(private$..dataset_name, "$..initialize_load_schemas"),
        message = private$..phr_txt(
          "Loaded default variable ({NROW(private$..variable_schema)} rows), dependency ({NROW(private$..dependency_schema)} rows) and indicator ({NROW(private$..indicator_schema)} rows) schemas."
        )
      )

      TRUE

    },

    # Run Core Validation Checks
    #
    # @description
    # Runs core dataset validation checks including dataframe structure,
    # required columns, UUID presence, missing values, and uniqueness.
    #
    # @param df Dataset.
    # @param had_warnings Logical flag indicating whether warnings have
    # already been encountered.
    #
    # @return Updated `had_warnings` logical value.
    ..validate_core_checks = function(
    df,
    had_warnings = FALSE
    ) {

      # Core checks
      phrutils::phr_validate_dataframe(
        df,
        origin = private$..dataset_name,
        soft = FALSE
      )

      # Soft validations - warnings only, capture return status
      cols_valid <- phrutils::phr_validate_columns(
        df,
        required_cols = private$..required_columns,
        origin = private$..dataset_name,
        soft = TRUE
      )

      if (!isTRUE(cols_valid)) {
        had_warnings <- TRUE
      }

      if (!private$..uuid %in% names(df)) {
        phrutils::phr_error(
          private$..dataset_name,
          private$..phr_txt(
            "UUID column '{private$..uuid}' not found in dataset."
          )
        )
      }

      no_missing_valid <- phrutils::phr_validate_no_missing(
        df,
        cols = private$..uuid,
        origin = private$..dataset_name,
        soft = TRUE
      )

      if (!isTRUE(no_missing_valid)) {
        had_warnings <- TRUE
      }

      unique_valid <- phrutils::phr_validate_unique(
        df,
        cols = private$..uuid,
        origin = private$..dataset_name,
        soft = TRUE
      )

      if (!isTRUE(unique_valid)) {
        had_warnings <- TRUE
      }

      had_warnings

    },

    # Run Value Map Validation Checks
    #
    # @description
    # Validates value map entries against the variable map and dataset values.
    #
    # @param df Dataset.
    # @param had_warnings Logical flag indicating whether warnings have
    # already been encountered.
    #
    # @return Updated `had_warnings` logical value.
    ..validate_value_map_checks = function(
    df,
    had_warnings = FALSE
    ) {

      if (length(private$..value_map) > 0) {

        for (var in names(private$..value_map)) {

          mapped_values <- private$..value_map[[var]]

          # Missing role in variable_map
          if (!var %in% names(private$..variable_map)) {

            phrutils::phr_warning(
              private$..dataset_name,
              private$..phr_txt(
                "Value map role '{var}' is not linked to any variable_map entry."
              )
            )

            had_warnings <- TRUE
            next
          }

          dataset_col <- private$..variable_map[[var]]

          if (!dataset_col %in% names(df)) {

            phrutils::phr_warning(
              private$..dataset_name,
              private$..phr_txt(
                "Value map references column '{dataset_col}' which is missing."
              )
            )

            had_warnings <- TRUE
            next
          }

          dataset_vals <- unique(df[[dataset_col]])

          # Check if this is a select_multiple variable
          # For select_multiple, values are space-separated, so we need to extract tokens
          is_select_multiple <- private$..is_select_multiple(var)

          if (is_select_multiple) {

            # Extract individual tokens from space-separated values
            dataset_vals <- private$..extract_select_multiple_tokens(
              dataset_vals
            )

          }

          # Detect format: nested (new) vs flat (old)
          # Nested format: list with named elements where names are canonical values
          # Flat format: atomic vector of dataset values
          is_nested_format <- is.list(mapped_values) &&
            !is.null(names(mapped_values)) &&
            length(names(mapped_values)) > 0 &&
            all(names(mapped_values) != "")

          if (is_nested_format) {

            # New nested format: canonical_value -> dataset_values
            # Flatten all dataset values for checking
            all_dataset_mapped_vals <- unlist(
              mapped_values,
              recursive = FALSE,
              use.names = FALSE
            )

            missing_vals <- setdiff(
              all_dataset_mapped_vals,
              dataset_vals
            )

            if (length(missing_vals) > 0) {

              phrutils::phr_warning(
                private$..dataset_name,
                private$..phr_txt(
                  "Value map for role '{var}' has values not found in dataset: {paste(missing_vals, collapse=', ')}"
                )
              )

              had_warnings <- TRUE
            }

          } else {

            # Old flat format: just a vector of values
            missing_vals <- setdiff(
              mapped_values,
              dataset_vals
            )

            if (length(missing_vals) > 0) {

              phrutils::phr_warning(
                private$..dataset_name,
                private$..phr_txt(
                  "Value map for role '{var}' has values not found in dataset: {paste(missing_vals, collapse=', ')}"
                )
              )

              had_warnings <- TRUE
            }

          }
        }
      }

      had_warnings

    },

    # Pre-validation Hook
    #
    # @description
    # Hook method called before validation begins. Override in subclasses for custom pre-validation logic.
    #
    # @return NULL (default implementation does nothing)
    ..pre_validate = function() {}, # subclass hook

    # Post-validation Hook
    #
    # @description
    # Hook method called after core validation completes. Override in subclasses for additional validation.
    #
    # @param df Data frame that was validated
    #
    # @return Logical indicating validation success (TRUE by default)
    ..post_validate = function(df) {
      # Default: no additional post-validation in base class
      return(TRUE)
    },

    # Check Standardization Preconditions
    #
    # @description
    # Ensures that the dataset is in a valid state for standardization.
    # Currently verifies that raw data exists.
    #
    # @return A `phr_try_step()` result object.
    ..standardize_check_prerequisites = function() {

      private$..phr_try({

        # Step 1: Ensure raw_data exists
        result <- phrutils::phr_try_step(
          {
            if (is.null(private$..raw_data)) {
              phrutils::phr_error(
                private$..phr_txt("Raw data is NULL; cannot standardize."),
                origin = paste0(private$..dataset_name, "$standardize"),
                hint = private$..phr_txt("Raw dataset has been removed or corrupted. Reinitialize the Data object.")
              )
            }
          },
          step = private$..phr_txt("Check raw data"),
          hint = private$..phr_txt("Ensure raw data exists before standardization")
        )
        if (phrutils::phr_failed(result)) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$..standardize_check_prerequisites$raw_data"),
            message = result$error,
            level = "error"
          )
          return(result)
        }

        # Run validation to ensure data is validated before standardization
        result <- phrutils::phr_try_step(
          {
            self$validate()

            if (!private$..validated) {
              phrutils::phr_warning(
                private$..dataset_name,
                private$..phr_txt(
                  "Data validation failed. Proceed with standardization with caution."
                )
              )
            }
          },
          step = private$..phr_txt("Validation"),
          hint = private$..phr_txt(
            "Check data structure and required columns"
          )
        )
        if (phrutils::phr_failed(result)) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$..standardize_check_prerequisites$validation"),
            message = result$error,
            level = "error"
          )
          return(result)
        }

      })

      result
    },

    # Standardize Column Type from Schema
    #
    # @description
    # Applies schema-defined type conversion to a column when a matching
    # variable and type are present in the variable schema.
    #
    # @param nm Column name.
    # @param col Column values.
    # @param schema Data frame containing `variable` and `type` columns.
    # @param variable_map .
    #
    # @return A list containing `handled` and `value`.
    ..standardize_type_conversion = function(nm, col, schema, variable_map) {

      canonical_name <- private$..get_canonical_variable(
        dataset_variable = nm,
        variable_map = variable_map
      )

      if (is.null(canonical_name)) {
        return(list(
          handled = FALSE,
          value = col
        ))
      }

      schema_row <- schema[
        schema$variable == canonical_name,
        ,
        drop = FALSE
      ]

      if (nrow(schema_row) == 0) {
        return(list(
          handled = FALSE,
          value = col
        ))
      }

      want <- schema_row$type[[1]]

      if (phrutils::is_safely_coercible(col, want)) {

        # numeric
        if (want == "numeric") {
          new <- suppressWarnings(as.numeric(col))

          # character
        } else if (want == "character") {
          new <- trimws(as.character(col))

          # logical (explicit TRUE and FALSE mapping)
        } else if (want == "logical") {
          lc <- tolower(trimws(as.character(col)))
          true_vals <- c("true", "t", "yes", "y", "1")
          false_vals <- c("false", "f", "no", "n", "0")

          new <- ifelse(
            lc %in% true_vals,
            TRUE,
            ifelse(lc %in% false_vals, FALSE, NA)
          )

          # date
        } else if (want == "date") {
          new <- phrutils::phr_convert_date(col)

          # datetime
        } else if (want == "datetime") {
          new <- phrutils::phr_convert_datetime(col)

          # fallback
        } else {
          new <- trimws(as.character(col))
        }

        return(list(
          handled = TRUE,
          value = new
        ))

      } else {

        phrutils::phr_warning(
          private$..dataset_name,
          private$..phr_txt(
            "Column '{nm}' cannot be safely coerced to schema type '{want}'. Leaving as-is."
          )
        )

        return(list(
          handled = TRUE,
          value = col
        ))
      }
    },

    # Standardize Column Using Type Inference
    #
    # @description
    # Infers a column type and applies appropriate type coercion.
    #
    # @param nm Column name.
    # @param col Column values.
    #
    # @return A standardized column vector.
    ..standardize_inference_conversion = function(nm, col) {

      inferred <- tryCatch(
        phrutils::phr_infer_column_type(col, name = nm),
        error = function(e) "character"
      )

      # numeric
      if (
        identical(inferred, "numeric") &&
        phrutils::is_safely_coercible(col, "numeric")
      ) {

        new <- suppressWarnings(as.numeric(col))

        # logical
      } else if (
        identical(inferred, "logical") &&
        phrutils::is_safely_coercible(col, "logical")
      ) {

        lc <- tolower(trimws(as.character(col)))

        true_vals <- c("true", "t", "yes", "y", "1")
        false_vals <- c("false", "f", "no", "n", "0")

        new <- ifelse(
          lc %in% true_vals,
          TRUE,
          ifelse(lc %in% false_vals, FALSE, NA)
        )

        # date
      } else if (
        identical(inferred, "date") &&
        phrutils::is_safely_coercible(col, "Date")
      ) {

        new <- phrutils::phr_convert_date(col)

        # fallback -> character
      } else {

        new <- trimws(as.character(col))

      }

      new

    },

    # Register Inferred Other Column
    #
    # @description
    # Detects and registers likely "other" text columns based on
    # common naming patterns.
    #
    # @param nm Column name.
    # @param col Standardized column values.
    # @param data Dataset.
    #
    # @return Invisibly registers entries in `..other_columns`.
    ..standardize_register_inferred_other_column = function(
    nm,
    col,
    data
    ) {

      # Check if column name matches "other" patterns
      # Common patterns: var_other_text -> var, var_other -> var

      base_patterns <- c(
        "_other_text$",
        "_other_specify$",
        "_other_value$",
        "_autre$",
        "_other$"
      )

      matches_other_pattern <- FALSE
      inferred_links <- character(0)

      for (pattern in base_patterns) {

        if (grepl(pattern, nm)) {

          matches_other_pattern <- TRUE

          base_name <- sub(pattern, "", nm)

          if (base_name %in% names(data)) {
            inferred_links <- c(inferred_links, base_name)
          }

          break
        }
      }

      # Only consider as "other" column if:
      # 1. Column name matches an "other" pattern
      # 2. Column is not numeric
      # 3. Has at least one non-blank value

      if (matches_other_pattern) {

        is_numeric_col <- is.numeric(col)

        blank_pct <- mean(is.na(col) | col == "")
        uniq_n <- length(unique(col[!is.na(col) & col != ""]))

        if (!is_numeric_col && uniq_n > 0) {

          self$set(
            field = "..other_columns",
            role = nm,
            value = list(
              other_column = nm,
              other_linked_columns = inferred_links
            )
          )

        }
      }

    },

    # Process Select Multiple Columns
    #
    # @description
    # Expands select_multiple variables and registers any associated
    # "other" response columns.
    #
    # @param data Dataset.
    # @param schema Variable schema.
    #
    # @return Modified dataset.
    ..standardize_process_select_multiple_columns = function(
    data,
    schema
    ) {

      result <- private$..phr_try(
        {
          if (
            !is.null(schema) &&
            nrow(schema) > 0 &&
            "question_type" %in% names(schema) &&
            any(schema$question_type == "select_multiple", na.rm = TRUE)
          ) {
            sm_result <- private$..st_process_select_multiple_columns(data, schema)

            if (length(sm_result$expanded_columns) > 0) {
              private$..touch(
                log = TRUE, touch = FALSE, display = FALSE,
                name = paste0(private$..dataset_name, "$..standardize_process_select_multiple_columns"),
                message = private$..phr_txt(
                  "Expanded {length(sm_result$expanded_columns)} dummy column(s) from select_multiple questions."
                )
              )
            }

            # Track "other" related columns from select_multiple
            if (length(sm_result$other_related_columns) > 0) {
              for (var_info in sm_result$other_related_columns) {
                # For select_multiple with "other", create entry with text column as main
                # and dummy + original select_multiple as linked columns

                text_col <- var_info$text_other_column

                # If there's a text column, use it as the main other_column
                if (!is.null(text_col) && text_col != "") {
                  linked_cols <- c(var_info$original_column)
                  if (!is.null(var_info$dummy_other_column)) {
                    linked_cols <- c(
                      linked_cols,
                      var_info$dummy_other_column
                    )
                  }

                  self$set(
                    field = "..other_columns",
                    role = text_col,
                    value = list(
                      other_column = text_col,
                      other_linked_columns = linked_cols
                    )
                  )
                } else {
                  # If no text column, use dummy column as main with original as linked
                  dummy_col <- var_info$dummy_other_column
                  if (!is.null(dummy_col)) {
                    self$set(
                      field = "..other_columns",
                      role = dummy_col,
                      value = list(
                        other_column = dummy_col,
                        other_linked_columns = c(var_info$original_column)
                      )
                    )
                  }
                }
              }

              private$..touch(
                log = TRUE, touch = FALSE, display = FALSE,
                name = paste0(private$..dataset_name, "$standardize$other_columns"),
                message = private$..phr_txt(
                  "Tracked {length(sm_result$other_related_columns)} select_multiple column(s) with 'other' responses."
                )
              )
            }

            # Return the modified data
            sm_result$data
          } else {
            # No select_multiple columns to process
            data
          }
        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$..standardize_process_select_multiple_columns")
        )


    },

    # Identify and expand all select_multiple columns in a dataset
    #
    # @description
    # Helper function that processes a dataset based on schema question_types,
    # identifying select_multiple columns and expanding them into dummy variables.
    #
    # @param data A data frame to process
    # @param schema A schema list with question_types field (can be NULL or without
    #   question_types, in which case the function returns the original data unchanged)
    #
    # @return A list with 'data' (modified data frame), 'expanded_columns' (character
    #   vector of new column names), and 'other_related_columns' (list tracking columns
    #   related to "other" responses in select_multiple questions)
    ..st_process_select_multiple_columns = function(data, schema) {

      private$..phr_try({

      result <- list(
        data = data,
        expanded_columns = character(0),
        other_related_columns = list()
      )

      # Check if schema has question_types
      if (
        is.null(schema) ||
        !("question_type" %in% names(schema)) ||
        is.null(schema$question_type) ||
        length(schema$question_type) == 0
      ) {
        return(result)
      }

      # Find select_multiple columns
      question_types <- schema$question_type
      select_mult_vars <- names(question_types)[
        question_types == "select_multiple"
      ]

      if (length(select_mult_vars) == 0) {
        return(result)
      }

      # Accumulate dummy data frames for all select_multiple columns and bind
      # them onto the source data only once, after the loop.
      dummy_df_list <- list()

      for (var in select_mult_vars) {
        if (var %in% names(data)) {
          dummy_df <- private$..expand_select_multiple(data[[var]], var)

          if (ncol(dummy_df) > 0) {
            dummy_df_list[[var]] <- dummy_df
            result$expanded_columns <- c(
              result$expanded_columns,
              colnames(dummy_df)
            )

            # Check if "other" is one of the values in this select_multiple
            other_dummy_col <- paste0(var, ".other")
            if (other_dummy_col %in% colnames(dummy_df)) {
              # Look for a corresponding open text "other" column
              # Common naming patterns: var_other_text, var_other_specify, var_other_value
              potential_other_text_cols <- c(
                paste0(var, "_other_text"),
                paste0(var, "_other_specify"),
                paste0(var, "_other"),
                paste0(var, "_autre"),
                paste0(var, "_text")
              )

              # Find which one exists in the (original) data; dummy columns are
              # bound after this loop, but "other" text columns are always
              # original source columns, so checking `data` (not `result$data`)
              # here preserves the original lookup semantics.
              other_text_col <- NULL
              for (potential_col in potential_other_text_cols) {
                if (potential_col %in% names(data)) {
                  other_text_col <- potential_col
                  break
                }
              }

              # Track all three columns related to "other" response
              result$other_related_columns[[var]] <- list(
                original_column = var,
                dummy_other_column = other_dummy_col,
                text_other_column = other_text_col # May be NULL if not found
              )
            }
          }
        }
      }

      if (length(dummy_df_list) > 0) {
        result$data <- do.call(cbind, c(list(result$data), dummy_df_list))
      }

      },
      on_error = "abort",
      origin = paste0(private$..dataset_name, "$..st_process_select_multiple_columns")
      )

      return(result)
    },

    # Register Schema Other Columns
    #
    # @description
    # Registers columns identified as "other" in the variable schema.
    #
    # @param data Dataset.
    # @param schema Variable schema.
    # @param stage The stage of the data being processed (raw, standardized, clean)
    #
    # @return Invisibly updates `..other_columns`.
    ..standardize_register_schema_other_columns = function(
    data,
    schema,
    stage
    ) {

      if ("is_other" %in% names(schema)) {

        # Excel-sourced schemas often store TRUE/FALSE as text, so coerce
        # defensively before logical indexing.
        is_other_flag <- toupper(trimws(as.character(schema$is_other))) %in%
          c("TRUE", "T", "YES", "Y", "1")

        schema_other_rows <- schema[is_other_flag, , drop = FALSE]

        if (nrow(schema_other_rows) > 0) {

          for (i in seq_len(nrow(schema_other_rows))) {

            col <- schema_other_rows$variable[[i]]

            var_actual_col <- private$..resolve_column(
              col,
              stage = stage
            )

            # Skip if canonical value does not have a mapped value in variable map
            if (is.null(var_actual_col)) {
              next
            }

            # Skip if already added by inference or select_multiple processing
            if (var_actual_col %in% names(private$..other_columns)) {
              next
            }

            # Get linked columns from schema if available
            linked_cols <- character(0)

            if (
              "other_column_link" %in% names(schema_other_rows) &&
              !is.na(schema_other_rows$other_column_link[[i]]) &&
              schema_other_rows$other_column_link[[i]] != ""
            ) {

              linked_cols <- schema_other_rows$other_column_link[[i]]

              # Handle list-column or scalar value
              if (!is.character(linked_cols)) {
                linked_cols <- unlist(linked_cols, use.names = FALSE)
              }

              # Ensure linked columns exist in dataset
              linked_cols <- linked_cols[
                linked_cols %in% names(data)
              ]
            }

            self$set(
              field = "..other_columns",
              role = var_actual_col,
              value = list(
                other_column = var_actual_col,
                other_linked_columns = linked_cols
                )
              )
            }

            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$standardize$schema_other_columns"),
              message = private$..phr_txt(
                "Added {nrow(schema_other_rows)} schema-identified 'other' columns."
              )
            )

          }
        }

      },

    # Process Indicator Schema Row
    #
    # @description
    # Processes a single indicator definition from the indicator schema
    # and updates the working dataset.
    #
    # @param working_data Current working dataset.
    # @param indicator_row Single-row indicator schema data frame.
    #
    # @return Updated dataset.
    ..standardize_process_indicator_schema = function(
    working_data,
    indicator_row
    ) {

      ind_name <- (indicator_row$indicator_name %||% indicator_row$indicator)[[1]]

      # Check required variables from indicator schema, if not in data then skip
      required_vars <- indicator_row$variables[[1]]

      if (
        !is.null(required_vars) &&
        !is.na(required_vars) &&
        required_vars != ""
      ) {

        required_vars <- trimws(
          unlist(strsplit(required_vars, ","))
        )

        missing_vars <- character(0)

        for (var in required_vars) {

          # Resolve against working_data: the stored standardized_data is not
          # yet populated (first run) or is stale (re-runs) at this point.
          resolved_col <- private$..variable_map[[var]] %||% var

          if (
            is.null(resolved_col) ||
            !(resolved_col %in% names(working_data))
          ) {
            missing_vars <- c(missing_vars, var)
          }
        }

        if (length(missing_vars) > 0) {

          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$standardize$indicator$", ind_name),
            message = private$..phr_txt(
              "Indicator '{ind_name}' skipped: requires variables not available in the dataset: {paste(missing_vars, collapse=', ')}."
            )
          )

          phrutils::phr_warning(
            private$..dataset_name,
            private$..phr_txt(
              "Indicator '{ind_name}' requires variables not available in the dataset: {paste(missing_vars, collapse=', ')}. Skipping."
            )
          )
          return(working_data)
        }
      }

      # Get function name

      func_name <- indicator_row$function_name[[1]]

      if (
        is.null(func_name) ||
        func_name == "" ||
        is.na(func_name)
      ) {

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..dataset_name, "$standardize$indicator$", ind_name),
          message = private$..phr_txt("Indicator '{ind_name}' skipped: no function_name specified.")
        )

        phrutils::phr_warning(
          private$..dataset_name,
          private$..phr_txt(
            "Indicator '{ind_name}' has no function_name specified. Skipping."
          )
        )

        return(working_data)

      }

      # Check if function exists

      ind_fun <- .resolve_indicator_function(func_name)

      if (is.null(ind_fun)) {

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..dataset_name, "$standardize$indicator$", ind_name),
          message = private$..phr_txt("Indicator '{ind_name}' skipped: function '{func_name}' not found."),
          level = "warning"
        )

        phrutils::phr_warning(
          private$..dataset_name,
          private$..phr_txt(
            "Function '{func_name}' for indicator '{ind_name}' not found. Skipping."
          )
        )

        return(working_data)

      }

      # Resolve indicator arguments (always includes .dataset, even when the
      # schema row specifies no additional arguments)
      func_args <- private$..st_build_indicator_arguments(
        working_data = working_data,
        indicator_row = indicator_row
      )

      # Call indicator function

      private$..touch(
        log = TRUE, touch = FALSE, display = FALSE,
        name = paste0(private$..dataset_name, "$standardize$indicator$", ind_name),
        message = private$..phr_txt("Starting indicator '{ind_name}' (function '{func_name}')...")
      )

      ind_result <- tryCatch(
        do.call(
          ind_fun,
          func_args
        ),
        error = function(e) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$standardize$indicator$", ind_name),
            message = conditionMessage(e),
            level = "error"
          )
          stop(e)
        }
      )

      if (is.data.frame(ind_result)) {

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..dataset_name, "$standardize$indicator$", ind_name),
          message = private$..phr_txt(
            "Indicator '{ind_name}' completed successfully; {ncol(ind_result) - ncol(working_data)} new column(s) added."
          )
        )

        working_data <- ind_result

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..dataset_name, "$standardize$indicator$", ind_name),
          message = private$..phr_txt("Indicator '{ind_name}' computed successfully.")
        )

        # Refresh mappings after indicator creation

        temp_standardized <- private$..standardized_data

        self$set(
          field = "..standardized_data",
          value = working_data
        )

        private$..phr_try(
          {
            private$..map_schema_vars(
              stage = "standardized"
            )

            private$..map_schema_labels()
          },
          on_error = "warn",
          origin = paste0(
            private$..dataset_name,
            "$standardize$map_vars_",
            ind_name
          )
        )

        self$set(
          field = "..standardized_data",
          value = temp_standardized
        )

      } else {

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..dataset_name, "$standardize$indicator$", ind_name),
          message = private$..phr_txt("Function '{func_name}' did not return a data frame. Result ignored.")
        )

        phrutils::phr_warning(
          private$..dataset_name,
          private$..phr_txt(
            "Function '{func_name}' did not return a data frame. Result ignored."
          )
        )

      }

      working_data

    },
    # Build Indicator Function Arguments
    #
    # @description
    # Resolves indicator arguments from the indicator schema,
    # including @variable_map, @value_map, and vector expressions.
    #
    # @param working_data Current working dataset.
    # @param indicator_row Single-row indicator schema data frame.
    #
    # @return Named list of arguments for use with `do.call()`.
    ..st_build_indicator_arguments = function(
    working_data,
    indicator_row
    ) {

      ind_name <- (indicator_row$indicator_name %||% indicator_row$indicator)[[1]]

      func_args <- list(
        .dataset = working_data
      )

      if (
        !("arguments" %in% names(indicator_row)) ||
        is.null(indicator_row$arguments[[1]]) ||
        is.na(indicator_row$arguments[[1]]) ||
        indicator_row$arguments[[1]] == ""
      ) {
        return(func_args)
      }

      arguments <- indicator_row$arguments[[1]]

      # ..parse_indicator_arguments() returns unnamed "name=value" strings;
      # split them into a named list keyed by argument name.
      parsed_args <- list()
      for (arg_string in private$..parse_indicator_arguments(arguments)) {
        eq_pos <- regexpr("=", arg_string, fixed = TRUE)
        if (eq_pos < 1) {
          phrutils::phr_warning(
            private$..dataset_name,
            private$..phr_txt(
              "Argument '{arg_string}' for indicator '{ind_name}' is not in 'name=value' form. Skipping."
            )
          )
          next
        }
        parsed_args[[trimws(substr(arg_string, 1, eq_pos - 1))]] <-
          trimws(substr(arg_string, eq_pos + 1, nchar(arg_string)))
      }

      for (arg_name in names(parsed_args)) {

        arg_value <- parsed_args[[arg_name]]


        # VECTOR ARGUMENTS


        if (
          is.character(arg_value) &&
          grepl("^c\\(", arg_value)
        ) {

          vec_content <- sub("^c\\(", "", arg_value)
          vec_content <- sub("\\)$", "", vec_content)

          vec_elements <- private$..parse_indicator_arguments(
            vec_content
          )

          resolved_elements <- character()

          for (elem in vec_elements) {

            elem <- trimws(elem)

            var_ref <- private$..st_resolve_variable_map_reference(
              elem,
              tags = TRUE
            )

            val_ref <- private$..st_resolve_value_map_reference(
              elem,
              tags = TRUE
            )

            if (var_ref$is_reference) {

              if (!is.null(var_ref$value)) {

                resolved_elements <- c(
                  resolved_elements,
                  var_ref$value
                )

              } else {

                phrutils::phr_warning(
                  private$..dataset_name,
                  private$..phr_txt(
                    "Variable map role '{var_ref$role}' not found in vector argument '{arg_name}' for indicator '{ind_name}'."
                  )
                )

              }

            } else if (val_ref$is_reference) {

              if (val_ref$role_found) {

                if (!is.null(val_ref$canonical_value)) {

                  if (!is.null(val_ref$value)) {

                    resolved_elements <- c(
                      resolved_elements,
                      val_ref$value
                    )

                  } else {

                    phrutils::phr_warning(
                      private$..dataset_name,
                      private$..phr_txt(
                        "Value map '{elem}' not found in vector argument '{arg_name}' for indicator '{ind_name}'."
                      )
                    )

                  }

                } else {

                  resolved <- unlist(
                    val_ref$value,
                    use.names = FALSE
                  )

                  resolved_elements <- c(
                    resolved_elements,
                    resolved
                  )

                }

              } else {

                phrutils::phr_warning(
                  private$..dataset_name,
                  private$..phr_txt(
                    "Value map role '{val_ref$role}' not found in vector argument '{arg_name}' for indicator '{ind_name}'."
                  )
                )

              }

            } else {

              elem <- gsub("^['\"]|['\"]$", "", elem)

              resolved_elements <- c(
                resolved_elements,
                elem
              )

            }
          }

          numeric_attempt <- suppressWarnings(
            as.numeric(resolved_elements)
          )

          if (
            length(resolved_elements) > 0 &&
            !any(is.na(numeric_attempt))
          ) {

            func_args[[arg_name]] <- numeric_attempt

          } else if (
            length(resolved_elements) > 0 &&
            all(
              toupper(resolved_elements) %in%
              c("TRUE", "FALSE")
            )
          ) {

            func_args[[arg_name]] <- as.logical(
              resolved_elements
            )

          } else {

            func_args[[arg_name]] <- resolved_elements

          }


          # VARIABLE MAP REFERENCE


        } else if (
          is.character(arg_value) &&
          grepl("^@variable_map\\$", arg_value)
        ) {

          var_ref <- private$..st_resolve_variable_map_reference(
            arg_value,
            tags = TRUE
          )

          if (!is.null(var_ref$value)) {

            func_args[[arg_name]] <- var_ref$value

          } else {

            phrutils::phr_warning(
              private$..dataset_name,
              private$..phr_txt(
                "Variable map role '{var_ref$role}' not found for indicator '{ind_name}'. Passing NULL for optional parameter '{arg_name}'."
              )
            )

            func_args[[arg_name]] <- NULL

          }


          # VALUE MAP REFERENCE


        } else if (
          is.character(arg_value) &&
          grepl("^@value_map\\$", arg_value)
        ) {

          val_ref <- private$..st_resolve_value_map_reference(
            arg_value,
            tags = TRUE
          )

          if (val_ref$role_found) {

            if (!is.null(val_ref$value)) {

              func_args[[arg_name]] <- val_ref$value

            } else {

              phrutils::phr_warning(
                private$..dataset_name,
                private$..phr_txt(
                  "Value map '{arg_value}' not found for indicator '{ind_name}'. Using original value."
                )
              )

              func_args[[arg_name]] <- arg_value

            }

          } else {

            phrutils::phr_warning(
              private$..dataset_name,
              private$..phr_txt(
                "Value map role '{val_ref$role}' not found for indicator '{ind_name}'. Using original value."
              )
            )

            func_args[[arg_name]] <- arg_value

          }


          # LITERAL VALUE


        } else {

          func_args[[arg_name]] <- arg_value

        }

      }

      func_args

    },



    # @description
    # Resolve a "@variable_map$role" schema reference (or a bare role name)
    # to its mapped dataset column name.
    #
    # Centralizes the parsing/lookup logic used when indicator schema
    # arguments (single values or elements of a `c(...)` vector) reference
    # `variable_map` using the `@variable_map$role` tag syntax.
    #
    # @param ref Character string to check/resolve. When `tags = TRUE`,
    #   this is expected to be a `@variable_map$role` tag (e.g.
    #   "@variable_map$fever"). When `tags = FALSE`, `ref` is treated
    #   directly as the role name, with no `@` stripping.
    # @param tags Logical. If `TRUE`, `ref` is parsed as a `@variable_map$role`
    #   tag. If `FALSE` (default), `ref` is resolved directly as a role name.
    #
    # @return A list with:
    #   * `is_reference` - TRUE if `ref` uses the `@variable_map$` tag syntax
    #     (when `tags = TRUE`), or always TRUE (when `tags = FALSE`).
    #   * `role` - the extracted role name (NULL if not a reference).
    #   * `value` - the resolved column name, or NULL if the role is not
    #     mapped (or not a valid/non-empty mapping).
    ..st_resolve_variable_map_reference = function(ref, tags = FALSE) {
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

      value <- private$..variable_map[[role]]

      if (is.null(value) || identical(value, "")) {
        value <- NULL
      }

      list(is_reference = TRUE, role = role, value = value)
    },

    # @description
    # Resolve a "@value_map$role" or "@value_map$role$canonical_value"
    # schema reference (or a bare "role"/"role$canonical_value" string) to
    # its mapped dataset value(s).
    #
    # Centralizes the parsing/lookup logic used when indicator schema
    # arguments (single values or elements of a `c(...)` vector) reference
    # `value_map` using the `@value_map$role` or
    # `@value_map$role$canonical_value` tag syntax.
    #
    # @param ref Character string to check/resolve. When `tags = TRUE`,
    #   this is expected to be a `@value_map$role` or
    #   `@value_map$role$canonical_value` tag (e.g.
    #   "@value_map$status$yes"). When `tags = FALSE`, `ref` is treated
    #   directly as "role" or "role$canonical_value", with no `@` stripping.
    # @param tags Logical. If `TRUE`, `ref` is parsed as a `@value_map$...`
    #   tag. If `FALSE` (default), `ref` is resolved directly.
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
    ..st_resolve_value_map_reference = function(ref, tags = FALSE) {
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
      role_map <- private$..value_map[[role]]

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

    # Generate Numeric Cluster Identifier
    #
    # @description
    # Creates a numeric cluster identifier from the mapped cluster ID
    # variable and registers it in the variable map.
    #
    # @param data Dataset.
    # @param variable_map Variable map.
    #
    # @return Dataset with `cluster_id_numeric` added when applicable.
    ..standardize_cluster_id_numeric = function(
    data,
    variable_map
    ) {

      cluster_col <- variable_map[["cluster_id"]]

      if (!is.null(cluster_col) && cluster_col %in% names(data)) {

        cluster_vals <- data[[cluster_col]]

        # Build a lookup: each unique (non-NA) cluster gets a sequential integer
        unique_clusters <- sort(
          unique(
            cluster_vals[!is.na(cluster_vals)]
          )
        )

        numeric_map <- stats::setNames(
          seq_along(unique_clusters),
          unique_clusters
        )

        data[["cluster_id_numeric"]] <- ifelse(
          is.na(cluster_vals),
          NA_integer_,
          as.integer(numeric_map[as.character(cluster_vals)])
        )

        self$set(
          field = "..variable_map",
          role = "cluster_id_numeric",
          value = "cluster_id_numeric"
        )

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..dataset_name, "$standardize$cluster_id_numeric"),
          message = private$..phr_txt(
            "Created cluster_id_numeric with {length(unique_clusters)} unique cluster(s)."
          )
        )
      }

      data

    },

    # Run Data Quality Checks
    #
    # @description
    # Executes data quality checks defined in dependency_schema and generates quality flags
    #
    # @param stage Character string: "standardized" (default) or "clean"
    #
    # @return A list containing check results and flags, or NULL if no dependency schema
    #
    # @details
    # Quality checks include:
    # * Dependency validations (e.g., if A is answered, B must be answered)
    # * Range checks and logical consistency
    # * Custom validation rules from dependency_schema
    # Results are stored in private$..data_quality_flags for later use.
    ..standardize_run_quality_checks = function(stage = "standardized") {
      private$..phr_try(
        {
          # SAFE LOAD OF DATA & SCHEMA

          df <- private$..phr_try(
            self$get_data(stage),
            on_error = "abort",
            origin = paste0(private$..dataset_name, "_DQ_load")
          )

          if (is.null(df)) {
            phrutils::phr_error(
              message = private$..phr_txt(
                "No dataset is available at the selected stage."
              ),
              origin = paste0(private$..dataset_name, "$..standardize_run_quality_checks")
            )
          }

          # Load dependency_schema (primary) and variable_schema (for types only)
          # Both are stored as flat data frames and are iterated over directly
          # in that form here (one row per dependency rule / variable value).
          dep_schema <- private$..phr_try(
            {
              sch <- private$..dependency_schema
              sch
            },
            on_error = "abort",
            origin = paste0(private$..dataset_name, "_DQ_dep_schema_load")
          )

          var_schema <- private$..phr_try(
            {
              sch <- private$..variable_schema
              sch
            },
            on_error = "abort",
            origin = paste0(private$..dataset_name, "_DQ_var_schema_load")
          )

          # Read a single schema cell as a character scalar, normalizing
          # NA/"NA"/missing columns to an empty string.
          schema_value <- function(row, cols) {
            for (col in cols) {
              if (!col %in% names(row)) {
                next
              }
              val <- row[[col]][1]
              if (is.null(val) || is.na(val)) {
                next
              }
              val <- trimws(as.character(val))
              if (val == "" || val == "NA") {
                next
              }
              return(val)
            }
            ""
          }

          # Dependency rows: keep only "dependency" rules with a usable name
          dep_rows <- NULL
          if (is.data.frame(dep_schema) && nrow(dep_schema) > 0) {
            rule_types <- if ("rule_type" %in% names(dep_schema)) {
              as.character(dep_schema$rule_type)
            } else {
              rep("dependency", nrow(dep_schema))
            }
            dep_names <- if ("dep_name" %in% names(dep_schema)) {
              as.character(dep_schema$dep_name)
            } else {
              rep(NA_character_, nrow(dep_schema))
            }
            keep <- !is.na(rule_types) &
              rule_types == "dependency" &
              !is.na(dep_names) &
              dep_names != "" &
              dep_names != "NA"
            dep_rows <- dep_schema[keep, , drop = FALSE]
          }

          # Variable rows carrying a declared type (one row per variable)
          type_rows <- NULL
          if (
            is.data.frame(var_schema) &&
            nrow(var_schema) > 0 &&
            all(c("variable", "type") %in% names(var_schema))
          ) {
            rule_types <- if ("rule_type" %in% names(var_schema)) {
              as.character(var_schema$rule_type)
            } else {
              rep("variable", nrow(var_schema))
            }
            variables <- as.character(var_schema$variable)
            types <- as.character(var_schema$type)
            keep <- !is.na(rule_types) &
              rule_types == "variable" &
              !is.na(variables) &
              variables != "" &
              !is.na(types) &
              types != ""
            type_rows <- var_schema[keep, , drop = FALSE]
            type_rows <- type_rows[
              !duplicated(as.character(type_rows$variable)),
              ,
              drop = FALSE
            ]
          }

          # Check if we have any schema to work with
          has_dep_schema <- !is.null(dep_rows) && nrow(dep_rows) > 0

          has_types <- !is.null(type_rows) && nrow(type_rows) > 0

          if (!has_dep_schema && !has_types) {
            phrutils::phr_warning(
              private$..dataset_name,
              "No dependency schema or type information available; skipping data quality checks."
            )
            self$set(field = "..data_quality_flags", value = NULL)
            return(invisible(NULL))
          }

          # FLAG COLLECTION

          flags <- list()

          add_flag <- function(name, vec) {
            private$..phr_try(
              {
                if (!is.null(vec) && length(vec) == nrow(df)) {
                  flags[[name]] <<- vec
                }
              },
              on_error = "warn",
              origin = paste0(private$..dataset_name, "_DQ_addflag_", name)
            )
          }

          # 1. Type coercion checks (row-level flags)
          # Iterate the variable schema rows to determine intended types
          # This check identifies specific rows that cannot be coerced

          private$..phr_try(
            {
              if (has_types) {
                for (type_i in seq_len(nrow(type_rows))) {
                  type_row <- type_rows[type_i, , drop = FALSE]
                  col <- schema_value(type_row, "variable")
                  if (col == "" || !col %in% names(df)) {
                    next
                  }
                  want <- schema_value(type_row, "type")
                  x <- df[[col]]

                  # Column-level coercibility
                  is_ok <- phrutils::is_safely_coercible(x, want)

                  if (is_ok) {
                    add_flag(paste0("flag_", col, "_type"), rep(0, nrow(df)))
                  } else {
                    bad_rows <- phrutils::which_bad_coercible(x, want)
                    add_flag(
                      paste0("flag_", col, "_type"),
                      ifelse(bad_rows, 1, 0)
                    )
                  }
                }
              }
            },
            on_error = "warn",
            origin = paste0(private$..dataset_name, "_DQ_typecheck")
          )

          # 2. Dependencies from dependency_schema
          # All other quality checks (allowed values, ranges, patterns, unique, mutex, etc.)
          # should now be defined as dependency rules in the dependency_schema

          private$..phr_try(
            {
              if (has_dep_schema) {
                # Process all dependency rows (action field determines treatment)
                for (dep_i in seq_len(nrow(dep_rows))) {
                  dep_row <- dep_rows[dep_i, , drop = FALSE]
                  flag_name <- schema_value(dep_row, "dep_name")

                  # Wrap each dependency processing in phr_try to continue on errors
                  private$..phr_try(
                    {
                      # CHANGE 1: Check if required variables are present in dataset
                      # Variables in dependency schema use canonical names from
                      # variable_map, stored as a comma-separated string.
                      required_vars <- character(0)
                      vars_raw <- schema_value(dep_row, "variables")
                      if (vars_raw != "") {
                        required_vars <- trimws(strsplit(vars_raw, ",")[[1]])
                        required_vars <- required_vars[required_vars != ""]
                      }

                      skip_dependency <- FALSE

                      if (
                        !is.null(required_vars) && length(required_vars) > 0
                      ) {
                        # Resolve canonical variable names to dataset column names
                        mapped_cols <- character(0)
                        missing_vars <- character(0)

                        for (var_canonical in required_vars) {
                          # Try to resolve using variable_map
                          # Suppress warnings from resolve_column since we handle missing variables gracefully
                          var_actual <- suppressWarnings(private$..resolve_column(
                            var_canonical,
                            stage = stage
                          ))

                          if (is.null(var_actual)) {
                            # Variable not found in dataset
                            missing_vars <- c(missing_vars, var_canonical)
                          } else {
                            mapped_cols <- c(mapped_cols, var_actual)
                          }
                        }

                        # Skip this dependency if any required variables are missing
                        if (length(missing_vars) > 0) {
                          private$..touch(
                            log = TRUE, touch = FALSE, display = FALSE,
                            name = paste0(private$..dataset_name, "$..standardize_run_quality_checks"),
                            message = private$..phr_txt(
                              "Skipping dependency '{flag_name}': required variable(s) not present in dataset: {paste(missing_vars, collapse=', ')}"
                            ),
                            level = "warning"
                          )
                          skip_dependency <- TRUE
                        }
                      }

                      if (!skip_dependency) {
                        # Read the action field before checking required fields, since
                        # flag_delete dependencies may omit the 'then' clause
                        rule_action <- schema_value(dep_row, "action")

                        rule_if <- schema_value(
                          dep_row,
                          c("condition_if", "if", "condition")
                        )

                        rule_then <- schema_value(
                          dep_row,
                          c("then", "require")
                        )

                        if (rule_if == "") {
                          phrutils::phr_warning(
                            private$..dataset_name,
                            private$..phr_txt(
                              "Invalid dependency rule structure for '{flag_name}': missing 'if/condition_if'."
                            )
                          )
                          skip_dependency <- TRUE
                        } else if (
                          rule_then == "" && rule_action != "flag_delete"
                        ) {
                          # 'then' is required for all actions except flag_delete,
                          # which may use condition_if alone to identify rows for deletion
                          phrutils::phr_warning(
                            private$..dataset_name,
                            private$..phr_txt(
                              "Invalid dependency rule structure for '{flag_name}': missing 'then'."
                            )
                          )
                          skip_dependency <- TRUE
                        }
                      }

                      # Only process dependency if it should not be skipped
                      if (!skip_dependency) {
                        # DEPENDENCY EXPRESSION TRANSLATION

                        # Translate canonical variable names and values in dependency expressions
                        # to dataset-specific column names and values.
                        #
                        # Example:
                        # Input:  "fever == 'yes' & !is.na(temperature)"
                        # Output: "fever_col %in% c('yes', 'y', 'oui') & !is.na(temp_col)"
                        #
                        # Translation uses:
                        # - variable_map: Maps canonical names (fever) to columns (fever_col)
                        # - value_map: Maps canonical values ('yes') to dataset values (c('yes', 'y'))
                        #
                        # This allows dependency rules to be written using portable canonical names
                        # rather than dataset-specific column names.
                        #
                        # For comprehensive documentation, see:
                        # docs/variable_value_mapping_guide.md

                        rule_if_translated <- private$..st_translate_expression(
                          rule_if,
                          stage = stage
                        )

                        cond_if <- private$..phr_try(
                          {
                            out <- ..eval_rule_expression(rule_if_translated, df)
                            if (!is.logical(out)) {
                              rep(FALSE, nrow(df))
                            } else if (length(out) == 1) {
                              # Scalar logical value (e.g., TRUE or FALSE) - replicate to all rows
                              rep(out, nrow(df))
                            } else if (length(out) != nrow(df)) {
                              # Length mismatch - default to FALSE
                              rep(FALSE, nrow(df))
                            } else {
                              out
                            }
                          },
                          on_error = "warn",
                          origin = paste0(
                            private$..dataset_name,
                            "_DQ_if_",
                            flag_name
                          ),
                          hint = tryCatch(
                            {
                              # Try to parse to get specific error
                              parse(text = rule_if_translated)
                              NULL # If parse succeeds, no special hint needed
                            },
                            error = function(e) {
                              private$..st_get_expression_parse_hint(
                                rule_if_translated,
                                conditionMessage(e)
                              )
                            }
                          )
                        )

                        # Evaluate 'then' only when present
                        cond_then <- NULL
                        if (rule_then != "") {
                          rule_then_translated <- private$..st_translate_expression(
                            rule_then,
                            stage = stage
                          )

                          cond_then <- private$..phr_try(
                            {
                              out <- ..eval_rule_expression(rule_then_translated, df)
                              if (!is.logical(out)) {
                                rep(FALSE, nrow(df))
                              } else if (length(out) == 1) {
                                # Scalar logical value (e.g., TRUE or FALSE) - replicate to all rows
                                rep(out, nrow(df))
                              } else if (length(out) != nrow(df)) {
                                # Length mismatch - default to FALSE
                                rep(FALSE, nrow(df))
                              } else {
                                out
                              }
                            },
                            on_error = "warn",
                            origin = paste0(
                              private$..dataset_name,
                              "_DQ_then_",
                              flag_name
                            ),
                            hint = tryCatch(
                              {
                                # Try to parse to get specific error
                                parse(text = rule_then_translated)
                                NULL # If parse succeeds, no special hint needed
                              },
                              error = function(e) {
                                private$..st_get_expression_parse_hint(
                                  rule_then_translated,
                                  conditionMessage(e)
                                )
                              }
                            )
                          )
                        }

                        # Calculate flag for this rule.
                        # When 'then' is present: flag rows where cond_if is TRUE but cond_then is FALSE.
                        # When 'then' is absent (flag_delete with condition_if only): flag rows where
                        # cond_if is TRUE — those rows are the ones to be deleted.
                        # Note: NA positions in flag_vec are converted to 1 (flagged) since we cannot
                        # confirm the condition is met when the evaluation result is NA.
                        flag_vec <- rep(0, nrow(df))
                        if (!is.null(cond_then)) {
                          flag_vec[cond_if & !cond_then] <- 1
                        } else {
                          flag_vec[cond_if] <- 1
                        }
                        flag_vec[is.na(flag_vec)] <- 1

                        # Add flag with consistent "flag_" prefix
                        add_flag(flag_name, flag_vec)
                      }
                    },
                    on_error = "warn",
                    origin = paste0(private$..dataset_name, "_DQ_dep_", flag_name)
                  )
                }

                # Note: soft_dependencies removed - use action field to determine treatment
              }
            },
            on_error = "warn",
            origin = paste0(private$..dataset_name, "_DQ_dependencies")
          )

          # Final assembly of flags

          if (length(flags) == 0) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$..standardize_run_quality_checks"),
              message = private$..phr_txt("Data quality check complete. 0 flag type(s) generated.")
            )
            private$..data_quality_flags <- NULL
            return(invisible(NULL))
            return(invisible(NULL))
          }

          flag_df <- as.data.frame(flags, stringsAsFactors = FALSE)

          if (private$..uuid %in% names(df)) {
            flag_df[[private$..uuid]] <- df[[private$..uuid]]
          }

          self$set(field = "..data_quality_flags", value = flag_df)

          # Append to standardized data

          private$..phr_try(
            {
              std <- private$..standardized_data
              if (!is.null(std) && private$..uuid %in% names(std)) {
                join_col <- private$..uuid
                if (join_col %in% names(flag_df)) {
                  # Remove columns from std that already exist in flag_df (excluding
                  # the join key) to prevent dplyr from creating .x/.y duplicates.
                  overlapping_cols <- setdiff(
                    intersect(names(std), names(flag_df)),
                    join_col
                  )
                  if (length(overlapping_cols) > 0) {
                    std <- std[,
                               !names(std) %in% overlapping_cols,
                               drop = FALSE
                    ]
                  }

                  std <- dplyr::left_join(std, flag_df, by = join_col)
                  self$set(field = "..standardized_data", value = std)

                  private$..touch(
                    log = TRUE, touch = FALSE, display = FALSE,
                    name = paste0(private$..dataset_name, "$..standardize_run_quality_checks"),
                    message = private$..phr_txt(
                      "Appended {ncol(flag_df)-1} data quality flag columns onto standardized dataset."
                    )
                  )
                }
              }
            },
            on_error = "warn",
            origin = paste0(private$..dataset_name, "_DQ_append")
          )

          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$..standardize_run_quality_checks"),
            message = private$..phr_txt(
              "Data quality check complete. {ncol(flag_df)-1} flag type(s) generated."
            )
          )

          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$..standardize_run_quality_checks"),
            message = private$..phr_txt(
              "Data quality check complete. {ncol(flag_df)-1} flag types generated."
            )
          )

          invisible(flag_df)
        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$..standardize_run_quality_checks")
      )
    },

    # INTERNAL HELPER -- translate expression to use mapped column names and values
    #
    # @description
    # Internal helper to translate quality check expressions from canonical names/values
    # to dataset-specific names/values using variable_map and value_map.
    #
    # Translation occurs in two steps:
    # 1. Replace canonical variable names (roles) with dataset column names from variable_map
    # 2. Replace canonical values with dataset values from value_map
    #
    #
    # @param expr Character string containing the R expression to translate
    # @param stage Data stage to use for validation ("raw", "standardized", "clean")
    #
    # @return Translated expression as a character string
    #
    # @details
    # Supported operators for value translation:
    # - Equality: `var == 'value'` or `'value' == var`
    # - Inequality: `var != 'value'` or `'value' != var`
    # - Set membership: `var %in% c('value1', 'value2', ...)`
    #
    # For single dataset values: Uses simple equality (`var == 'value'`)
    # For multiple dataset values: Uses membership (`var %in% c('val1', 'val2')`)
    # For %in% expressions: Expands each canonical value to its dataset values
    #
    # @note
    # - Other operators (<, >, <=, >=, etc.) are not currently translated for values
    # - Variable names in functions (e.g., is.na(var)) are translated
    # - Special regex characters in names/values are automatically escaped
    ..st_translate_expression = function(expr, stage = "standardized") {
      if (is.null(expr) || expr == "") {
        return(expr)
      }

      translated <- expr

      # Helper function to escape special regex characters
      escape_regex <- function(str) {
        gsub("([.|()\\^{}+$*?\\[\\]])", "\\\\\\1", str)
      }

      # Step 1: Replace canonical variable names with mapped dataset column names
      if (
        !is.null(private$..variable_map) && length(private$..variable_map) > 0
      ) {
        for (role in names(private$..variable_map)) {
          dataset_col <- private$..variable_map[[role]]
          if (!is.null(dataset_col) && dataset_col != "") {
            # Use word boundaries to avoid partial replacements
            # Pattern: match role as a whole word (not part of another identifier)
            pattern <- paste0("\\b", escape_regex(role), "\\b")
            translated <- gsub(pattern, dataset_col, translated)
          }
        }
      }

      # Step 2: Replace canonical values with dataset values using value_map
      # This is more complex because we need to handle nested value_map structure
      # Supports ==, !=, and %in% operators for value translation
      if (!is.null(private$..value_map) && length(private$..value_map) > 0) {
        for (role in names(private$..value_map)) {
          value_mapping <- private$..value_map[[role]]

          # Check if it's nested format (canonical -> dataset values)
          is_nested <- is.list(value_mapping) &&
            !is.null(names(value_mapping)) &&
            length(names(value_mapping)) > 0 &&
            all(names(value_mapping) != "")

          if (is_nested) {
            # Get the dataset column name for this role
            dataset_col <- private$..variable_map[[role]]

            if (!is.null(dataset_col)) {
              dataset_col_escaped <- escape_regex(dataset_col)

              # Handle %in% expressions: var %in% c('val1', 'val2', ...)
              # We need to expand each canonical value in the c() to its dataset values

              # Pattern: variable %in% c('value1', 'value2', ...)
              # Match: dataset_col %in% c(...)
              pattern_in <- paste0(
                "\\b",
                dataset_col_escaped,
                "\\s*%in%\\s*c\\s*\\(([^)]+)\\)"
              )

              # Find all %in% expressions for this variable
              matches <- gregexpr(pattern_in, translated, perl = TRUE)
              match_data <- regmatches(translated, matches)

              if (length(match_data) > 0 && length(match_data[[1]]) > 0) {
                for (match_text in match_data[[1]]) {
                  # Extract the values inside c(...)
                  values_part <- sub(
                    paste0(".*", dataset_col_escaped, "\\s*%in%\\s*c\\s*\\("),
                    "",
                    match_text
                  )
                  values_part <- sub("\\)$", "", values_part)

                  # Parse comma-separated values, respecting quoted strings
                  # Use a more robust approach that handles commas inside quotes
                  value_items <- character(0)
                  current_item <- ""
                  in_quotes <- FALSE
                  quote_char <- ""

                  for (i in seq_len(nchar(values_part))) {
                    char <- substr(values_part, i, i)

                    if (!in_quotes && (char == "'" || char == '"')) {
                      # Start of quoted string
                      in_quotes <- TRUE
                      quote_char <- char
                      current_item <- paste0(current_item, char)
                    } else if (in_quotes && char == quote_char) {
                      # End of quoted string
                      in_quotes <- FALSE
                      current_item <- paste0(current_item, char)
                    } else if (!in_quotes && char == ",") {
                      # Comma outside quotes - separator
                      if (nchar(trimws(current_item)) > 0) {
                        value_items <- c(value_items, trimws(current_item))
                      }
                      current_item <- ""
                    } else {
                      # Regular character
                      current_item <- paste0(current_item, char)
                    }
                  }

                  # Add the last item
                  if (nchar(trimws(current_item)) > 0) {
                    value_items <- c(value_items, trimws(current_item))
                  }

                  # Process each value item
                  expanded_vals <- character(0)
                  has_na <- FALSE # Track if NA is in the list

                  for (item in value_items) {
                    # Check if this is an unquoted NA constant
                    item_trimmed <- trimws(item)
                    # NA is unquoted if it equals "NA" and doesn't have surrounding quotes
                    is_unquoted_na <- (item_trimmed == "NA" &&
                                         !grepl("^['\"].*['\"]$", item_trimmed))

                    if (is_unquoted_na) {
                      # This is the R constant NA, not the string "NA"
                      has_na <- TRUE
                      next # Don't add to expanded_vals, handle separately
                    }

                    # Remove quotes to get the canonical value
                    item_clean <- gsub("^['\"]|['\"]$", "", item_trimmed)

                    # Look up in value_map
                    if (item_clean %in% names(value_mapping)) {
                      # This is a canonical value - expand it
                      dataset_vals <- value_mapping[[item_clean]]
                      expanded_vals <- c(expanded_vals, dataset_vals)
                    } else {
                      # Not a canonical value - keep as-is (might be a literal value)
                      expanded_vals <- c(expanded_vals, item_clean)
                    }
                  }

                  # Build the replacement expression
                  expanded_vals <- unique(expanded_vals) # Remove duplicates

                  # Build value list, handling NA specially
                  if (length(expanded_vals) > 0) {
                    replacement_vals <- paste0(
                      "'",
                      expanded_vals,
                      "'",
                      collapse = ", "
                    )
                  } else {
                    replacement_vals <- ""
                  }

                  # Add NA_character_ if NA was present
                  if (has_na) {
                    if (replacement_vals != "") {
                      replacement_vals <- paste0(
                        replacement_vals,
                        ", NA_character_"
                      )
                    } else {
                      replacement_vals <- "NA_character_"
                    }
                  }

                  replacement_expr <- paste0(
                    dataset_col,
                    " %in% c(",
                    replacement_vals,
                    ")"
                  )

                  # Replace this specific match using fixed string replacement
                  translated <- sub(
                    match_text,
                    replacement_expr,
                    translated,
                    fixed = TRUE
                  )
                }
              }

              # Handle == and != operators (existing logic)

              # Nested format: canonical_value -> c(dataset_value1, dataset_value2, ...)
              # For each canonical value, replace it with an expression that checks
              # if the variable is in the set of dataset values
              for (canonical_val in names(value_mapping)) {
                dataset_vals <- value_mapping[[canonical_val]]

                if (length(dataset_vals) > 0) {
                  # Escape special characters in canonical value
                  canonical_val_escaped <- escape_regex(canonical_val)

                  # Build the replacement expression for the canonical value
                  # Handle both single and multiple dataset values
                  if (length(dataset_vals) == 1) {
                    # Single value: can use simple equality
                    val_expr <- paste0("'", dataset_vals[1], "'")
                  } else {
                    # Multiple values: use %in% operator
                    val_list <- paste0(
                      "c(",
                      paste0("'", dataset_vals, "'", collapse = ", "),
                      ")"
                    )
                    val_expr <- val_list
                  }

                  # Pattern 1: variable == 'canonical_value'
                  pattern_eq <- paste0(
                    "\\b",
                    dataset_col_escaped,
                    "\\s*==\\s*['\"]",
                    canonical_val_escaped,
                    "['\"]"
                  )
                  if (length(dataset_vals) == 1) {
                    replacement_eq <- paste0(dataset_col, " == ", val_expr)
                  } else {
                    replacement_eq <- paste0(dataset_col, " %in% ", val_expr)
                  }
                  translated <- gsub(pattern_eq, replacement_eq, translated)

                  # Pattern 2: variable != 'canonical_value'
                  pattern_ne <- paste0(
                    "\\b",
                    dataset_col_escaped,
                    "\\s*!=\\s*['\"]",
                    canonical_val_escaped,
                    "['\"]"
                  )
                  if (length(dataset_vals) == 1) {
                    replacement_ne <- paste0(dataset_col, " != ", val_expr)
                  } else {
                    replacement_ne <- paste0(
                      "!(",
                      dataset_col,
                      " %in% ",
                      val_expr,
                      ")"
                    )
                  }
                  translated <- gsub(pattern_ne, replacement_ne, translated)

                  # Pattern 3: 'canonical_value' == variable (reversed order)
                  pattern_eq_rev <- paste0(
                    "['\"]",
                    canonical_val_escaped,
                    "['\"]\\s*==\\s*\\b",
                    dataset_col_escaped,
                    "\\b"
                  )
                  if (length(dataset_vals) == 1) {
                    replacement_eq_rev <- paste0(
                      val_expr,
                      " == ",
                      dataset_col
                    )
                  } else {
                    replacement_eq_rev <- paste0(
                      dataset_col,
                      " %in% ",
                      val_expr
                    )
                  }
                  translated <- gsub(
                    pattern_eq_rev,
                    replacement_eq_rev,
                    translated
                  )

                  # Pattern 4: 'canonical_value' != variable (reversed order)
                  pattern_ne_rev <- paste0(
                    "['\"]",
                    canonical_val_escaped,
                    "['\"]\\s*!=\\s*\\b",
                    dataset_col_escaped,
                    "\\b"
                  )
                  if (length(dataset_vals) == 1) {
                    replacement_ne_rev <- paste0(
                      val_expr,
                      " != ",
                      dataset_col
                    )
                  } else {
                    replacement_ne_rev <- paste0(
                      "!(",
                      dataset_col,
                      " %in% ",
                      val_expr,
                      ")"
                    )
                  }
                  translated <- gsub(
                    pattern_ne_rev,
                    replacement_ne_rev,
                    translated
                  )
                }
              }
            }
          }
        }
      }

      return(translated)
    },

    # INTERNAL HELPER -- provide hints for expression parse errors
    #
    # @description
    # Internal helper to provide helpful hints for common syntax errors in dependency expressions.
    #
    # @param expr Character string containing the R expression that failed to parse
    # @param error_msg Character string containing the error message from parse attempt
    #
    # @return Character string with a helpful error message including hints
    ..st_get_expression_parse_hint = function(expr, error_msg) {
      # Provide helpful hints for common syntax errors in dependency expressions

      # Check for "unexpected symbol" which often means missing quotes
      if (grepl("unexpected symbol", error_msg, ignore.case = TRUE)) {
        # Check if expression contains c(...) which is common source of errors
        if (grepl("\\bc\\s*\\(", expr)) {
          return(paste0(
            "Syntax error in expression '",
            substr(expr, 1, 100),
            ifelse(nchar(expr) > 100, "...'", "'"),
            ". Common cause: Missing quotes around values in c() vector. ",
            "Ensure all string values in c() are properly quoted, e.g., ",
            "c('value1','value2') not c('value1',value2)."
          ))
        }
      }

      # Check for unbalanced quotes
      # Note: This is a simple heuristic that doesn't handle escaped quotes (e.g., \").
      # For dependency expressions, this is acceptable as they typically use simple quoted strings.
      single_quotes <- lengths(regmatches(
        expr,
        gregexpr("'", expr, fixed = TRUE)
      ))
      double_quotes <- lengths(regmatches(
        expr,
        gregexpr('"', expr, fixed = TRUE)
      ))

      if (single_quotes %% 2 != 0 || double_quotes %% 2 != 0) {
        return(paste0(
          "Syntax error in expression '",
          substr(expr, 1, 100),
          ifelse(nchar(expr) > 100, "...'", "'"),
          ". Detected unbalanced quotes. Check that all string values are properly quoted."
        ))
      }

      # Generic hint
      return(paste0(
        "Syntax error in expression '",
        substr(expr, 1, 100),
        ifelse(nchar(expr) > 100, "...'", "'"),
        ". Check R syntax: ",
        error_msg
      ))
    },

    # Pre-standardization Hook
    #
    # @description
    # Hook method called before standardization begins. Override in subclasses for custom pre-processing.
    #
    # @param stage Character string specifying source stage: "clean", "standardized", or "raw"
    #
    # @return NULL (default implementation does nothing)
    ..pre_standardize = function(stage = c("clean", "standardized", "raw")) {}, # subclass hook - called before standardization begins

    # Post-standardization Hook
    #
    # @description
    # Hook method called after standardization completes. Override in subclasses for custom post-processing.
    #
    # @return NULL (default implementation does nothing)
    ..post_standardize = function() {}, # subclass hook

    # Resolve Canonical Variable Name
    #
    # @description
    # Resolves a dataset column name to its canonical variable name
    # using the variable map.
    #
    # @param dataset_variable Dataset column name.
    # @param variable_map Named list of canonical-to-dataset mappings.
    #
    # @return Character scalar containing the canonical variable name,
    # or `NULL` if no mapping exists.
    ..get_canonical_variable = function(
    dataset_variable,
    variable_map
    ) {

      matches <- names(variable_map)[
        unlist(variable_map, use.names = FALSE) == dataset_variable
      ]

      if (length(matches) == 0) {
        return(NULL)
      }

      matches[[1]]

    },

    # Resolve Column from Role
    #
    # @description
    # Resolves a semantic role to its column name and optionally retrieves mapped values and data diagnostics
    #
    # @param role Character string with semantic role or direct column name
    # @param stage Character string specifying data stage: "raw", "standardized", or "clean" (default: "raw")
    # @param values Logical; if TRUE, returns list with column and mapped values
    # @param full Logical; if TRUE, returns full diagnostic information including values in data
    #
    # @return Character string (column name), list (if values=TRUE or full=TRUE), or NULL if not found
    #
    # @details
    # Resolution priority: variable_map role lookup, then direct column name fallback.
    # With full=TRUE, returns: role, column, values, exists_in_data, values_in_data.
    ..resolve_column = function(
    role,
    stage = "raw",
    values = FALSE,
    full = FALSE
    ) {
      if (missing(role) || is.null(role) || role == "") {
        return(NULL)
      }

      # Determine column name from variable_map
      if (
        !is.null(private$..variable_map) &&
        role %in% names(private$..variable_map)
      ) {
        col <- private$..variable_map[[role]]
      } else {
        col <- role # fallback assume direct column name
      }

      df <- self$get_data(stage)

      # Warn if column missing
      exists_in_data <- !is.null(df) && col %in% names(df)
      if (!exists_in_data) {
        phrutils::phr_warning(
          private$..dataset_name,
          private$..phr_txt(
            "Column '{col}' not found in data (role='{role}')."
          )
        )
      }

      # ---- VALUE MAP AWARENESS
      mapped_vals <- NULL
      if (
        !is.null(private$..value_map) && role %in% names(private$..value_map)
      ) {
        mapped_vals <- private$..value_map[[role]]
      }

      # Return column name only (current behaviour)
      if (!values && !full) {
        return(if (exists_in_data) col else NULL)
      }

      # Return column + mapped values
      if (values && !full) {
        return(list(
          column = if (exists_in_data) col else NULL,
          values = mapped_vals
        ))
      }

      # Full diagnostic mode
      vals_in_data <- NULL
      if (exists_in_data) {
        vals_in_data <- unique(df[[col]])
      }

      return(list(
        role = role,
        column = if (exists_in_data) col else NULL,
        values = mapped_vals,
        exists_in_data = exists_in_data,
        values_in_data = vals_in_data
      ))
    },

    # Process Cleaning Log Flag
    #
    # @description
    # Processes a single quality flag column and creates corresponding
    # cleaning log or deletion log entries.
    #
    # @param col Flag column name.
    # @param flag_df Data frame containing quality flag columns.
    # @param df Dataset.
    # @param stage Data stage.
    # @param enum_id_col Enumerator ID column.
    # @param device_id_col Device ID column.
    # @param entries_added Current cleaning log entry count.
    # @param deletions_added Current deletion log entry count.
    #
    # @return List containing updated `entries_added` and `deletions_added`.
    ..generate_cleaning_log_process_flag = function(
    col,
    flag_df,
    df,
    stage,
    enum_id_col,
    device_id_col,
    entries_added,
    deletions_added
    ) {

      # Find rows where flag = 1 (issue present)
      bad_rows <- which(flag_df[[col]] == 1)

      if (length(bad_rows) == 0) {
        return(list(
          entries_added = entries_added,
          deletions_added = deletions_added
        ))
      }

      # Check if this is a dependency check flag
      dep_variables <- private$..gen_cl_get_flag_variables_from_schema(col)

      # Determine changed value based on action from schema
      changed_val <- "no"
      action <- NULL

      # Type coercion checks are always treated as flag_autoclean
      if (grepl("_type$", col)) {
        changed_val <- "yes"
      } else {
        action <- private$..gen_cl_get_flag_action_from_schema(col)

        if (
          !is.null(action) &&
          !is.na(action) &&
          action == "flag_autoclean"
        ) {
          changed_val <- "yes"
        }
      }

      # Handle flag_delete
      if (
        !is.null(action) &&
        !is.na(action) &&
        action == "flag_delete"
      ) {

        for (idx in bad_rows) {

          uuid_val <- df[[private$..uuid]][idx]

          enum_id_val <- NA_character_
          device_id_val <- NA_character_

          if (!is.na(enum_id_col) && enum_id_col %in% names(df)) {
            enum_id_val <- as.character(df[[enum_id_col]][idx])
          }

          if (!is.na(device_id_col) && device_id_col %in% names(df)) {
            device_id_val <- as.character(df[[device_id_col]][idx])
          }

          private$..deletion_log$add_deletion(
            uuid = uuid_val,
            enum_id = enum_id_val,
            device_id = device_id_val,
            issue = col,
            feedback = paste0(
              "Auto-flagged for deletion by quality check: ",
              col
            )
          )

          deletions_added <- deletions_added + 1

        }

        return(list(
          entries_added = entries_added,
          deletions_added = deletions_added
        ))
      }

      # Determine which variables to create log entries for
      if (!is.null(dep_variables) && length(dep_variables) > 0) {

        variables_to_log <- dep_variables

      } else {

        var_name <- sub("^flag_", "", col)
        var_name <- sub("_(type|unique)$", "", var_name)
        variables_to_log <- var_name

      }

      # Resolve and filter variables
      filtered_variables <- character(0)
      skipped_self_ref <- character(0)
      skipped_missing_cols <- character(0)

      for (var_canonical in variables_to_log) {

        var_actual_col <- private$..resolve_column(
          var_canonical,
          stage = stage
        )

        if (is.null(var_actual_col)) {
          var_actual_col <- var_canonical
        }

        if (var_actual_col == col) {
          skipped_self_ref <- c(
            skipped_self_ref,
            var_actual_col
          )
          next
        }

        if (!var_actual_col %in% names(df)) {
          skipped_missing_cols <- c(
            skipped_missing_cols,
            var_actual_col
          )
          next
        }

        filtered_variables <- c(
          filtered_variables,
          var_actual_col
        )
      }

      if (length(skipped_self_ref) > 0) {
        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..dataset_name, "$generate_cleaning_log"),
          message = private$..phr_txt(
            "Skipping self-referential cleaning log variable(s) for flag '{col}': {paste(skipped_self_ref, collapse=', ')}."
          ),
          level = "warning"
        )
      }

      if (length(skipped_missing_cols) > 0) {
        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..dataset_name, "$generate_cleaning_log"),
          message = private$..phr_txt(
            "Skipping cleaning log variable(s) for flag '{col}' not found in dataset at stage '{stage}': {paste(skipped_missing_cols, collapse=', ')}."
          ),
          level = "warning"
        )
      }

      # Add entries to cleaning log
      for (idx in bad_rows) {

        uuid_val <- df[[private$..uuid]][idx]

        enum_id_val <- NA_character_
        device_id_val <- NA_character_

        if (!is.na(enum_id_col) && enum_id_col %in% names(df)) {
          enum_id_val <- as.character(df[[enum_id_col]][idx])
        }

        if (!is.na(device_id_col) && device_id_col %in% names(df)) {
          device_id_val <- as.character(df[[device_id_col]][idx])
        }

        for (var_actual_col in filtered_variables) {

          old_val <- as.character(df[[var_actual_col]][idx])

          private$..cleaning_log$add_change(
            uuid = uuid_val,
            enum_id = enum_id_val,
            device_id = device_id_val,
            question.name = var_actual_col,
            issue = col,
            feedback = paste0(
              private$..phr_txt("Auto-flagged by quality check: "),
              col
            ),
            changed = changed_val,
            old.value = old_val,
            new.value = NA_character_
          )

          entries_added <- entries_added + 1

        }
      }

      list(
        entries_added = entries_added,
        deletions_added = deletions_added
      )

    },

    # @description
    # Helper function to look up action for a flag from schema dependencies.
    #
    # @param flag_name Name of the flag column (e.g., "flag_other_check" or "dq_dep_1")
    # @return Character string with action ("flag_autoclean", "flag_warning", etc.) or empty string
    ..gen_cl_get_flag_action_from_schema = function(flag_name) {
      private$..phr_try(
        {
          # dependency_schema is stored as a flat data frame
          dep_schema <- private$..dependency_schema
          if (
            is.data.frame(dep_schema) &&
            nrow(dep_schema) > 0 &&
            all(c("dep_name", "action") %in% names(dep_schema))
          ) {
            idx <- which(as.character(dep_schema$dep_name) == flag_name)
            if (length(idx) > 0) {
              action <- trimws(as.character(dep_schema$action[idx[1]]))
              if (is.na(action)) action <- ""
              return(action)
            }
          }

          # No match found
          return("")
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$get_flag_action_from_schema")
      )
    },

    # @description
    # Helper function to look up variables for a flag from schema dependencies.
    #
    # @param flag_name Name of the flag column (e.g., "flag_other_check" or "dq_dep_1")
    # @return Character vector of canonical variable names involved in the dependency, or NULL
    ..gen_cl_get_flag_variables_from_schema = function(flag_name) {
      private$..phr_try(
        {
          # Check separate dependency_schema first (stored as a flat data
          # frame; convert to the nested list view on demand).
          dep_schema <- private$..dependency_schema
          if (!is.null(dep_schema) &&
              is.data.frame(dep_schema) &&
              nrow(dep_schema) > 0) {

            idx <- which(as.character(dep_schema$dep_name) == flag_name)

            if (length(idx) > 0) {
              raw <- as.character(dep_schema$variables[idx[1]])
              if (is.na(raw)) return(NULL)
              variables <- trimws(strsplit(raw, ",", fixed = TRUE)[[1]])
              variables <- variables[variables != ""]
              if (length(variables) == 0) return(NULL)
              return(variables)
            }
          }

          return(NULL)
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$..gen_cl_get_flag_variables_from_schema")
      )
    },

    # Generate Cleaning Log Entries for Other Columns
    #
    # @description
    # Generates cleaning log entries for detected "other" response columns
    # and any linked columns recorded in `..other_columns`.
    #
    # @param df Dataset.
    # @param enum_id_col Enumerator ID column name.
    # @param device_id_col Device ID column name.
    #
    # @return Number of cleaning log entries generated.
    ..generate_cleaning_log_other_columns = function(
    df,
    enum_id_col,
    device_id_col
    ) {

      other_entries_added <- 0

      if (length(private$..other_columns) > 0) {

        for (entry_name in names(private$..other_columns)) {

          entry <- private$..other_columns[[entry_name]]

          # Extract other_column and linked columns
          other_col <- entry$other_column
          linked_cols <- entry$other_linked_columns

          # Skip if main other_column doesn't exist in data
          if (!other_col %in% names(df)) {
            next
          }

          # Find rows where the other_column has a value
          has_value_idx <- which(
            !is.na(df[[other_col]]) & df[[other_col]] != ""
          )

          if (length(has_value_idx) > 0) {

            for (idx in has_value_idx) {

              uuid_val <- df[[private$..uuid]][idx]
              other_val <- as.character(df[[other_col]][idx])

              # Get enum_id and device_id values for this row
              enum_id_val <- NA_character_
              device_id_val <- NA_character_

              if (!is.na(enum_id_col) && enum_id_col %in% names(df)) {
                enum_id_val <- as.character(df[[enum_id_col]][idx])
              }

              if (!is.na(device_id_col) && device_id_col %in% names(df)) {
                device_id_val <- as.character(df[[device_id_col]][idx])
              }

              # Entry 1: The main "other" column itself
              private$..cleaning_log$add_change(
                uuid = uuid_val,
                enum_id = enum_id_val,
                device_id = device_id_val,
                question.name = other_col,
                issue = "other_response",
                feedback = paste0(
                  "'Other' response provided: ",
                  other_val
                ),
                changed = "no",
                old.value = other_val,
                new.value = NA_character_
              )

              other_entries_added <- other_entries_added + 1

              # Entry 2+: Each linked column
              if (!is.null(linked_cols) && length(linked_cols) > 0) {

                for (linked_col in linked_cols) {

                  if (linked_col %in% names(df)) {

                    linked_val <- as.character(
                      df[[linked_col]][idx]
                    )

                    private$..cleaning_log$add_change(
                      uuid = uuid_val,
                      enum_id = enum_id_val,
                      device_id = device_id_val,
                      question.name = linked_col,
                      issue = "has_other_response",
                      feedback = paste0(
                        "Linked to 'other' response: ",
                        other_val
                      ),
                      changed = "no",
                      old.value = linked_val,
                      new.value = NA_character_
                    )

                    other_entries_added <- other_entries_added + 1

                  }
                }
              }
            }
          }
        }

        if (other_entries_added > 0) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$generate_cleaning_log$other_columns"),
            message = private$..phr_txt(
              "Generated {other_entries_added} cleaning log entries from 'other' columns."
            )
          )
        }
      }

      other_entries_added

    },

    # Generate Cleaning Log Entries for Unique Constraints
    #
    # @description
    # Checks variables marked as unique in the variable schema and adds
    # duplicate records to the deletion log.
    #
    # @param df Dataset.
    # @param enum_id_col Enumerator ID column name.
    # @param device_id_col Device ID column name.
    # @param stage Data stage.
    #
    # @return Number of deletion log entries added.
    ..generate_cleaning_log_unique_constraints = function(
    df,
    enum_id_col,
    device_id_col,
    stage
    ) {

      unique_deletions_added <- 0

      var_schema_for_unique <- private$..variable_schema

      if (
        !is.null(var_schema_for_unique) &&
        is.data.frame(var_schema_for_unique) &&
        "unique" %in% names(var_schema_for_unique) &&
        "variable" %in% names(var_schema_for_unique)
      ) {

        unique_vars <- unique(var_schema_for_unique$variable[
          !is.na(var_schema_for_unique$unique) &
            var_schema_for_unique$unique %in% c(TRUE, "TRUE", "true", 1)
        ])
        unique_vars <- unique_vars[!is.na(unique_vars)]

        for (var_canonical in unique_vars) {

          # Resolve canonical variable name to the actual dataset column name
          # using the variable_map (same approach as the rest of generate_cleaning_log)

          var_col <- suppressWarnings(
            private$..resolve_column(
              var_canonical,
              stage = stage
            )
          )

          # Skip if column not found in dataset

          if (is.null(var_col) || !var_col %in% names(df)) {
            next
          }

          vals <- df[[var_col]]

          # Flag rows that are duplicates (not the first occurrence) and not NA

          dup_idx <- which(
            duplicated(vals) & !is.na(vals)
          )

          if (length(dup_idx) > 0) {

            for (idx in dup_idx) {

              uuid_val <- df[[private$..uuid]][idx]

              dup_enum_id_val <- NA_character_
              dup_device_id_val <- NA_character_

              if (!is.na(enum_id_col) && enum_id_col %in% names(df)) {

                dup_enum_id_val <- as.character(
                  df[[enum_id_col]][idx]
                )

              }

              if (!is.na(device_id_col) && device_id_col %in% names(df)) {

                dup_device_id_val <- as.character(
                  df[[device_id_col]][idx]
                )

              }

              private$..deletion_log$add_deletion(
                uuid = uuid_val,
                enum_id = dup_enum_id_val,
                device_id = dup_device_id_val,
                issue = paste0(
                  "duplicate_",
                  var_col
                ),
                feedback = paste0(
                  "Duplicate value in unique variable '",
                  var_col,
                  "': ",
                  as.character(vals[idx])
                )
              )

              unique_deletions_added <- unique_deletions_added + 1

            }

          }

        }

        if (unique_deletions_added > 0) {

          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$generate_cleaning_log$unique_variables"),
            message = private$..phr_txt(
              "Generated {unique_deletions_added} deletion log entries from unique variable constraint checks."
            )
          )

        }
      }

      unique_deletions_added

    },



    # Pre-generate cleaning log Hook
    #
    # @description
    # Hook method called before generate_cleaning_log begins. Override in subclasses for custom pre-processing.
    #
    # @param stage Character string specifying source stage: "clean", "standardized", or "raw"
    #
    # @return NULL (default implementation does nothing)
    ..pre_generate_cleaning_log = function(
    stage = c("clean", "standardized", "raw")
    ) {}, # subclass hook - called before standardization begins

    # Post-generate cleaning log Hook
    #
    # @description
    # Hook method called after generate_cleaning_log completes. Override in subclasses for custom post-processing.
    #
    # @return NULL (default implementation does nothing)
    ..post_generate_cleaning_log = function(
    stage = c("clean", "standardized", "raw")
    ) {}, # subclass hook

    # Setup Cleaning Dataset
    #
    # @description
    # Initializes the clean dataset and applies fallback logic when
    # standardized data is unavailable.
    #
    # @return Invisibly updates `..clean_data`.
    ..clean_setup = function() {

      if (!private$..standardized) {
        phrutils::phr_warning(
          message = private$..phr_txt(
            "Data should be standardized before cleaning. Using fallback."
          ),
          origin = paste0(private$..dataset_name, "$clean")
        )
      }

      private$..touch(
        log = TRUE, touch = FALSE, display = FALSE,
        name = paste0(private$..dataset_name, "$clean$start"),
        message = private$..phr_txt(
          "Starting cleaning for {private$..dataset_name}..."
        )
      )

      data_result <- self$get_data_with_fallback(
        data_obj = self,
        stage = "standardized"
      )

      if (is.null(data_result)) {

        phrutils::phr_error(
          message = private$..phr_txt(
            "No valid dataset available for cleaning."
          ),
          origin = paste0(private$..dataset_name, "$clean")
        )

      }

      if (data_result$stage == "raw") {

        phrutils::phr_warning(
          message = private$..phr_txt(
            "Standardized data is unavailable; falling back to raw data."
          ),
          origin = paste0(private$..dataset_name, "$clean")
        )

      }

      self$set(
        field = "..clean_data",
        value = data_result$data
      )

    },

    # Pre-clean Hook
    #
    # @description
    # Hook method called before clean begins. Override in subclasses for custom pre-processing.
    #
    # @param stage Character string specifying source stage: "clean", "standardized", or "raw"
    #
    # @return NULL (default implementation does nothing)
    ..pre_clean = function(stage = c("clean", "standardized", "raw")) {}, # subclass hook - called before standardization begins

    # Post-clean Hook
    #
    # @description
    # Hook method called after clean completes. Override in subclasses for custom post-processing.
    #
    # @return NULL (default implementation does nothing)
    ..post_clean = function() {}, # subclass hook

    # Build Indicator Mapping Status Table
    #
    # @description
    # For each row of the indicator schema, splits the comma separated
    # `variables` entry and checks every canonical variable against the
    # variable map and value map, restricted to columns present in the data of
    # the given `stage`. The table is stored in `..indicator_status_<stage>`.
    #
    # @return Data frame with columns `indicator_name`, `variables_mapped`,
    #   `variables_not_mapped` (comma separated), `in_value_map` ("TRUE"/"FALSE",
    #   TRUE only when all variables are in the value map) and `status`
    #   ("green", "yellow" or "red"). Invisibly returned.
    ..build_indicator_status = function(stage = c("raw", "standardized", "clean")) {
      stage <- match.arg(stage)

      out <- data.frame(
        indicator_name = character(0),
        variables_mapped = character(0),
        variables_not_mapped = character(0),
        in_value_map = character(0),
        status = character(0),
        stringsAsFactors = FALSE
      )

      sch <- private$..indicator_schema
      if (
        is.data.frame(sch) &&
        nrow(sch) > 0 &&
        all(c("indicator_name", "variables") %in% names(sch))
      ) {
        vmap <- private$..variable_map %||% list()
        vm_names <- names(vmap)
        vl_names <- names(private$..value_map %||% list())

        # A variable only counts as mapped at this stage if its mapped column
        # exists in that stage's data (none when the stage is unavailable).
        stage_df <- tryCatch(self$get_data(stage), error = function(e) NULL)
        stage_cols <- if (is.data.frame(stage_df)) names(stage_df) else character(0)
        vm_names <- vm_names[vapply(vm_names, function(v) {
          col <- as.character(unlist(vmap[[v]]))
          length(col) > 0 && all(col %in% stage_cols)
        }, logical(1))]
        vl_names <- intersect(vl_names, vm_names)

        split_vars <- function(x) {
          v <- trimws(strsplit(as.character(x), ",", fixed = TRUE)[[1]])
          unique(v[!is.na(v) & v != ""])
        }

        rows <- lapply(seq_len(nrow(sch)), function(i) {
          vars <- split_vars(sch$variables[[i]])
          mapped <- vars[vars %in% vm_names]
          unmapped <- vars[!vars %in% vm_names]
          all_vals <- length(vars) > 0 && all(vars %in% vl_names)
          status <- if (length(unmapped) > 0 || length(vars) == 0) {
            "red"
          } else if (all_vals) {
            "green"
          } else {
            "yellow"
          }
          data.frame(
            indicator_name = as.character(sch$indicator_name[[i]]),
            variables_mapped = paste(mapped, collapse = ", "),
            variables_not_mapped = paste(unmapped, collapse = ", "),
            in_value_map = as.character(all_vals),
            status = status,
            stringsAsFactors = FALSE
          )
        })
        out <- do.call(rbind, rows)
      }

      private[[paste0("..indicator_status_", stage)]] <- out
      invisible(out)
    },

    # Build Diagnostic Rows for a Variable
    #
    # @description
    # Builds one or more diagnostic table rows for a schema variable,
    # including variable mappings, value mappings, type checks, and
    # validation issues.
    #
    # @param var_role Canonical variable name.
    # @param sch_vars Variable schema data frame.
    # @param vm Variable map.
    # @param vmap Value map.
    # @param df Dataset.
    #
    # @return A list of diagnostic row entries.
    ..data_diagnose_build_table = function(
    var_role,
    sch_vars,
    vm,
    vmap,
    df
    ) {

      first_non_empty <- function(x) {
        x <- x[!is.na(x) & x != ""]
        if (length(x) == 0) NA_character_ else as.character(x[[1]])
      }

      diagnostic_rows <- list()

      var_rows <- sch_vars[
        sch_vars$variable == var_role,
        ,
        drop = FALSE
      ]

      required_type <- first_non_empty(var_rows$type)

      comment <- if ("comment" %in% names(var_rows)) {
        first_non_empty(var_rows$comment)
      } else {
        NA_character_
      }

      # Get mapped variable name from variable_map
      mapped_variable <- vm[[var_role]] %||% NA_character_

      # Check if variable is mapped and exists in data
      var_exists <- !is.na(mapped_variable) &&
        mapped_variable %in% names(df)

      # Determine safely_coercible
      safely_coercible <- NA

      if (var_exists) {
        safely_coercible <- phrutils::is_safely_coercible(
          df[[mapped_variable]],
          required_type
        )
      }

      # Rows that map a canonical value for this variable
      value_rows <- if ("value" %in% names(var_rows)) {
        var_rows[
          !is.na(var_rows$value) & var_rows$value != "",
          ,
          drop = FALSE
        ]
      } else {
        var_rows[0, , drop = FALSE]
      }

      # Is this variable a select_multiple question
      is_select_multiple <- "question_type" %in% names(var_rows) &&
        any(
          var_rows$question_type %in% "select_multiple",
          na.rm = TRUE
        )

      if (nrow(value_rows) > 0) {

        for (i in seq_len(nrow(value_rows))) {

          value_row <- value_rows[i, ]

          canonical_val <- value_row$value

          # Get the mapped values from value_map
          mapped_values <- NA_character_
          mapped_vals_vector <- character(0)

          if (
            var_role %in% names(vmap) &&
            is.list(vmap[[var_role]])
          ) {

            if (canonical_val %in% names(vmap[[var_role]])) {

              dataset_vals <- vmap[[var_role]][[canonical_val]]

              if (length(dataset_vals) > 0) {

                mapped_values <- paste(
                  dataset_vals,
                  collapse = ", "
                )

                mapped_vals_vector <- dataset_vals
              }
            }
          }

          issues <- character(0)

          if (is.na(mapped_variable)) {
            issues <- c(issues, "variable not mapped")
          } else if (!var_exists) {
            issues <- c(issues, "mapped variable not in dataset")
          }

          if (is.na(mapped_values)) {

            issues <- c(issues, "value not mapped")

          } else if (
            var_exists &&
            length(mapped_vals_vector) > 0
          ) {

            data_vals <- unique(df[[mapped_variable]])

            if (is_select_multiple) {
              data_vals <- private$..extract_select_multiple_tokens(
                data_vals
              )
            }

            missing_vals <- setdiff(
              mapped_vals_vector,
              data_vals
            )

            if (length(missing_vals) > 0) {
              issues <- c(
                issues,
                paste0(
                  "mapped values not in dataset: ",
                  paste(missing_vals, collapse = ", ")
                )
              )
            }
          }

          if (var_exists && isFALSE(safely_coercible)) {
            issues <- c(
              issues,
              "not safely coercible to required type"
            )
          }

          issues_str <- if (length(issues) == 0) {
            "ok"
          } else {
            paste(issues, collapse = "; ")
          }

          diagnostic_rows[[length(diagnostic_rows) + 1]] <- list(
            required_variable = var_role,
            required_value = canonical_val,
            required_type = required_type,
            mapped_variable = mapped_variable,
            mapped_value = mapped_values,
            safely_coercible = safely_coercible,
            comment = comment,
            issues = issues_str
          )
        }

      } else {

        issues <- character(0)

        if (is.na(mapped_variable)) {
          issues <- c(issues, "variable not mapped")
        } else if (!var_exists) {
          issues <- c(issues, "mapped variable not in dataset")
        }

        if (var_exists && isFALSE(safely_coercible)) {
          issues <- c(
            issues,
            "not safely coercible to required type"
          )
        }

        issues_str <- if (length(issues) == 0) {
          "ok"
        } else {
          paste(issues, collapse = "; ")
        }

        diagnostic_rows[[length(diagnostic_rows) + 1]] <- list(
          required_variable = var_role,
          required_value = NA_character_,
          required_type = required_type,
          mapped_variable = mapped_variable,
          mapped_value = NA_character_,
          safely_coercible = safely_coercible,
          comment = comment,
          issues = issues_str
        )
      }

      diagnostic_rows

    },




    # INTERNAL HELPER -- apply cleaning log changes (option A authoritative mode)
    #
    # @description
    # Internal helper to apply cleaning changes from a log data frame to a dataset
    #
    # @param df Data frame to modify
    # @param log_df Data frame containing cleaning log entries
    # @param uuid_col Character name of UUID column in df
    #
    # @return Modified data frame with cleaning changes applied
    ..clean_apply_cleaning_changes = function(df, log_df, uuid_col) {
      issues <- list()

      for (i in seq_len(nrow(log_df))) {
        row <- log_df[i, ]

        u <- row$uuid
        col <- row$question.name
        new_val <- row$new.value

        idx <- which(as.character(df[[uuid_col]]) == as.character(u))

        if (
          length(idx) == 1 &&
            col %in% names(df) &&
            isTRUE(row$changed == "yes")
        ) {
          # Coerce new_val to the target column type before assignment
          target_class <- class(df[[col]])[1]

          typed_val <- if (is.na(new_val) || identical(new_val, "NA")) {
            # NA is always safe for any column type
            switch(
              target_class,
              "numeric" = NA_real_,
              "integer" = NA_integer_,
              "logical" = NA,
              "character" = NA_character_,
              "Date" = as.Date(NA),
              NA
            )
          } else if (target_class == "character") {
            # Character columns accept anything
            as.character(new_val)
          } else {
            # Map integer to numeric for is_safely_coercible check
            check_type <- if (target_class == "integer") {
              "numeric"
            } else {
              target_class
            }

            if (!phrutils::is_safely_coercible(new_val, check_type)) {
              phrutils::phr_warning(
                message = sprintf(
                  "Cleaning log row %d skipped: new.value '%s' cannot be safely coerced to %s for column '%s' (uuid: %s).",
                  i,
                  new_val,
                  target_class,
                  col,
                  u
                ),
                origin = ""
              )
              issues[[length(issues) + 1L]] <- data.frame(
                row_index = i,
                uuid = as.character(u),
                question.name = col,
                new.value = as.character(new_val),
                target_type = target_class,
                reason = sprintf(
                  "Value '%s' is not coercible to %s",
                  new_val,
                  target_class
                ),
                stringsAsFactors = FALSE
              )
              next
            }

            switch(
              target_class,
              "numeric" = suppressWarnings(as.numeric(new_val)),
              "integer" = suppressWarnings(as.integer(new_val)),
              # mirrors the accepted values validated by is_safely_coercible("logical")
              "logical" = {
                lc <- tolower(trimws(as.character(new_val)))
                if (lc %in% c("true", "t", "1")) {
                  TRUE
                } else if (lc %in% c("false", "f", "0")) {
                  FALSE
                } else {
                  NA
                }
              },
              "Date" = tryCatch(
                phrutils::phr_convert_date(new_val),
                error = function(e) {
                  as.Date(NA)
                }
              ),
              "POSIXct" = tryCatch(
                phrutils::phr_convert_datetime(new_val),
                error = function(e) {
                  phrutils::phr_warning(
                    sprintf(
                      "Cleaning log row %d: phr_convert_datetime('%s') failed for column '%s' (uuid: %s): %s",
                      i,
                      new_val,
                      col,
                      u,
                      conditionMessage(e)
                    ),
                    call. = FALSE
                  )
                  as.POSIXct(NA_real_, origin = "1970-01-01")
                }
              ),
              "POSIXlt" = tryCatch(
                as.POSIXlt(phrutils::phr_convert_datetime(new_val)),
                error = function(e) {
                  phrutils::phr_warning(
                    sprintf(
                      "Cleaning log row %d: phr_convert_datetime('%s') failed for column '%s' (uuid: %s): %s",
                      i,
                      new_val,
                      col,
                      u,
                      conditionMessage(e)
                    ),
                    call. = FALSE
                  )
                  as.POSIXlt(NA_real_, origin = "1970-01-01")
                }
              ),
              new_val
            )
          }

          df[[col]][idx] <- typed_val
        }
      }

      # Store any issues for user follow-up
      if (length(issues) > 0) {
        self$set(
          field = "..cleaning_log_issues",
          value = do.call(rbind, issues)
        )
      }

      df
    },
    # INTERNAL HELPER -- extract tokens from select_multiple values
    #
    # @description
    # Internal helper to extract individual tokens from space-separated values
    # in select_multiple columns.
    #
    # @param values Character vector containing space-separated values
    #
    # @return Character vector of unique tokens
    ..extract_select_multiple_tokens = function(values) {
      # Use lapply for efficient token collection
      token_list <- lapply(values, function(val) {
        if (!is.na(val) && nchar(val) > 0) {
          tokens <- trimws(strsplit(as.character(val), " ", fixed = TRUE)[[
            1
          ]])
          tokens[tokens != ""]
        } else {
          character(0)
        }
      })
      # Flatten and return unique tokens
      unique(unlist(token_list, use.names = FALSE))
    },
    # INTERNAL HELPER -- check if variable is select_multiple type
    #
    # @description
    # Internal helper to check if a variable role is marked as select_multiple
    # in the schema.
    #
    # @param var_role Variable role name
    #
    # @return Logical indicating if variable is select_multiple
    ..is_select_multiple = function(var_role) {
      sch <- private$..variable_schema
      if (is.null(sch)) {
        return(FALSE)
      }

      # Flat variable schema data frame (current format): one or more rows
      # per variable, with a `question_type` column.
      if (is.data.frame(sch)) {
        if (!"variable" %in% names(sch) || !"question_type" %in% names(sch)) {
          return(FALSE)
        }
        rows <- sch
        if ("rule_type" %in% names(rows)) {
          rows <- rows[rows$rule_type == "variable", , drop = FALSE]
        }
        qt <- rows$question_type[rows$variable == var_role]
        return(any(qt %in% "select_multiple", na.rm = TRUE))
      }

      # Legacy nested-list schema format.
      question_types <- sch$question_types %||% list()
      return(
        !is.null(question_types[[var_role]]) &&
          question_types[[var_role]] == "select_multiple"
      )
    },

    # Expand select_multiple column into 0/1 dummy variables
    #
    # @description
    # Takes a select_multiple column (with space-separated values) and expands it
    # into multiple dummy columns, one for each unique response option found.
    #
    # @param column A character vector containing space-separated values
    # @param column_name The name of the original column (used for naming dummies)
    # @param separator The separator used in the select_multiple values (default: " ")
    #
    # @return A data frame of 0/1 dummy columns, one per unique token found in `column`
    ..expand_select_multiple = function(column, column_name, separator = " ") {
      # Handle NA and empty values
      column <- ifelse(is.na(column) | column == "", NA_character_, column)

      n_row <- length(column)
      non_na_idx <- which(!is.na(column))

      if (length(non_na_idx) == 0) {
        return(data.frame())
      }

      # Split each non-NA cell once, trim tokens, and drop empties -- vectorized
      # over the "split" step (strsplit already vectorizes across cells) with a
      # single lapply pass to clean up each cell's tokens.
      split_tokens <- lapply(
        strsplit(column[non_na_idx], separator, fixed = TRUE),
        function(toks) {
          toks <- trimws(toks)
          toks[toks != ""]
        }
      )

      all_values <- unlist(split_tokens, use.names = FALSE)

      if (length(all_values) == 0) {
        return(data.frame())
      }

      unique_values <- sort(unique(all_values))

      # Build (row, col) index pairs for every token occurrence in one shot,
      # then fill the whole presence matrix with a single indexed assignment
      # instead of looping cell-by-cell.
      tokens_per_row <- lengths(split_tokens)
      row_idx <- rep(non_na_idx, tokens_per_row)
      col_idx <- match(all_values, unique_values)

      mat <- matrix(0L, nrow = n_row, ncol = length(unique_values))
      mat[cbind(row_idx, col_idx)] <- 1L

      dummy_df <- as.data.frame(mat)
      colnames(dummy_df) <- paste0(column_name, ".", unique_values)

      return(dummy_df)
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

    # Validate Linked Objects
    #
    # @description
    # Validates foreign key relationships with all linked objects
    #
    # @param stage_self Character string specifying data stage for this object (default: "clean")
    # @param stage_other Character string specifying data stage for linked objects (default: "clean")
    #
    # @return Logical TRUE (invisibly) if all links valid, or list of missing foreign keys if problems found
    #
    # @details
    # For each linked object:
    # * Resolves key columns from roles
    # * Checks for missing foreign key values
    # * Reports orphaned records
    ..validate_links = function(stage_self = "clean", stage_other = "clean") {
      private$..phr_try(
        {
          if (length(private$..linked_objects) == 0) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$validate_links"),
              message = private$..phr_txt(
                "No linked objects to validate for {private$..dataset_name}."
              )
            )
            return(invisible(TRUE))
          }

          problems <- list()

          for (nm in names(private$..linked_objects)) {
            link <- private$..linked_objects[[nm]]
            other <- link$object

            # 1. Resolve COLUMN NAMES
            key_self_col <- private$..resolve_column(
              link$by_self_role,
              stage = stage_self
            )
            key_other_col <- other$..resolve_column(
              link$by_other_role,
              stage = stage_other
            )

            # If either column is missing, skip (warning already emitted)
            if (is.null(key_self_col) || is.null(key_other_col)) {
              next
            }

            # 2. Extract DATA
            df_self <- self$get_data(stage_self)
            df_other <- other$get_data(stage_other)

            # 3. Compute missing foreign key VALUES
            missing_fk <- setdiff(
              unique(df_other[[key_other_col]]),
              unique(df_self[[key_self_col]])
            )

            if (length(missing_fk) > 0) {
              problems[[nm]] <- missing_fk
            }
          }

          # If no problems → TRUE
          if (length(problems) == 0) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$..validate_links"),
              message = private$..phr_txt(
                "Validated {length(private$..linked_objects)} link(s); no missing foreign keys."
              )
            )
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$validate_links"),
              message = private$..phr_txt(
                "All links validated successfully for {private$..dataset_name}."
              )
            )
            return(invisible(TRUE))
          }

          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$..validate_links"),
            message = private$..phr_txt(
              "Link validation found missing foreign keys in {length(problems)} of {length(private$..linked_objects)} link(s): {paste(names(problems), collapse=', ')}"
            )
          )

          # Otherwise return list of missing FKs
          phrutils::phr_warning(
            private$..dataset_name,
            private$..phr_txt(
              "Link validation found missing foreign keys in: {paste(names(problems), collapse=', ')}"
            )
          )

          return(problems)
        },
        on_error = "abort",
        origin = paste0(private$..dataset_name, "$validate_links")
      )
    },

    # @description
    # Automatically map schema variables to dataset columns and values.
    #
    # This method searches for default column names in the dataset as referenced
    # in the schema's `col_names` field. If a matching column is found, it is
    # added to the variable_map. For variables with value_map (non-numeric),
    # it checks which canonical values' allowed dataset values exist in the data
    # and builds the corresponding nested value_map structure.
    #
    # This is a "soft" search - found matches are added to maps, but no error
    # is thrown if a variable or value is not found.
    #
    # @param stage The data stage to search in ("raw", "standardized", or "clean")
    # @return Invisible self for method chaining
    ..map_schema_vars = function(stage = "raw") {
      private$..phr_try(
        {
          sch <- private$..variable_schema

          # Early exit if no schema is defined
          if (is.null(sch) || nrow(sch) == 0) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$map_schema_vars"),
              message = private$..phr_txt(
                "No variable schema defined for {private$..dataset_name}; skipping auto-mapping."
              )
            )
            return(invisible(self))
          }

          # Step 1: Getting data
          result <- phrutils::phr_try_step(
            {
              df <- self$get_data(stage)

              if (is.null(df)) {
                phrutils::phr_warning(
                  private$..dataset_name,
                  private$..phr_txt(
                    "No {stage} data available for schema variable mapping."
                  )
                )
                return(invisible(self))
              }

              list(df = df)
            },
            step = private$..phr_txt("Check raw data"),
            hint = private$..phr_txt("Ensure raw data exists before standardization")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$..map_schema_vars$get_data"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          df <- result$df
          data_cols <- names(df)

          # Step 2: Getting schema info from the flat variable schema table
          result <- phrutils::phr_try_step(
            {
              col_names_map <- private$..variable_schema_lookup(
                column = "col_names",
                split = TRUE
              )

              # canonical value -> allowed dataset values, per variable
              schema_value_map <- private$..variable_schema_lookup(
                column = "allowed",
                split = TRUE,
                per_value = TRUE
              )

              # Plain allowed values only for variables without canonical values
              allowed_vals <- private$..variable_schema_lookup(
                column = "allowed",
                split = TRUE
              )
              allowed_vals <- allowed_vals[
                setdiff(names(allowed_vals), names(schema_value_map))
              ]

              types <- private$..variable_schema_lookup(column = "type")

              question_types <- private$..variable_schema_lookup(
                column = "question_type"
              )

              list(
                col_names_map = col_names_map,
                schema_value_map = schema_value_map,
                allowed_vals = allowed_vals,
                types = types,
                question_types = question_types
              )

            },
            step = private$..phr_txt("Read variable schema"),
            hint = private$..phr_txt(
              "Check the format of the variable schema table"
            )
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$..map_schema_vars$read_schema"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          col_names_map <- result$col_names_map
          schema_value_map <- result$schema_value_map
          allowed_vals <- result$allowed_vals
          types <- result$types
          question_types <- result$question_types

          vars_mapped <- 0
          vals_mapped <- 0

          # Step 3: Iterate over variable schema
          result <- phrutils::phr_try_step(
            {
              for (var_role in names(col_names_map)) {

                res <- private$..map_sch_vrs_iteration(
                  var_role = var_role,
                  col_names_map = col_names_map,
                  data_cols = data_cols,
                  df = df,
                  schema_value_map = schema_value_map,
                  allowed_vals = allowed_vals,
                  types = types,
                  question_types = question_types,
                  vars_mapped = vars_mapped,
                  vals_mapped = vals_mapped
                )

                vars_mapped <- res$vars_mapped
                vals_mapped <- res$vals_mapped
              }

              list(
                vars_mapped = vars_mapped,
                vals_mapped = vals_mapped
              )
            },
            step = private$..phr_txt("map schema vars iterations"),
            hint = private$..phr_txt("Ensure raw data exists before standardization")
          )
          if (phrutils::phr_failed(result)) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$..map_schema_vars$iterate"),
              message = result$error,
              level = "error"
            )
            return(result)
          }

          vars_mapped <- result$vars_mapped
          vals_mapped <- result$vals_mapped

          private$..touch(
            log = TRUE, touch = (vars_mapped > 0 || vals_mapped > 0), display = FALSE,
            name = paste0(private$..dataset_name, "$..map_schema_vars"),
            message = private$..phr_txt(
              "Mapped {vars_mapped} variable(s) and {vals_mapped} value set(s) at stage '{stage}'."
            )
          )
          if (vars_mapped > 0 || vals_mapped > 0) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$map_schema_vars"),
              message = private$..phr_txt(
                "Auto-mapped {vars_mapped} variable(s) and {vals_mapped} value set(s) for {private$..dataset_name}."
              )
            )
          }

          invisible(self)
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$..map_schema_vars")
      )
    },

    # Process Schema Variable Mapping
    #
    # @description
    # Processes a single schema variable, updating the variable map and
    # value map where applicable.
    #
    # @param var_role Canonical variable name (schema `variable` column).
    # @param col_names_map Named list of candidate dataset columns per variable
    #   (parsed from the schema `col_names` column).
    # @param data_cols Dataset column names.
    # @param df Dataset.
    # @param schema_value_map Named list per variable of canonical `value` ->
    #   allowed dataset values (parsed from the schema `allowed` column).
    # @param allowed_vals Named list of allowed values for variables without
    #   canonical `value` rows.
    # @param types Named list of variable types (schema `type` column).
    # @param question_types Named list of question types (schema
    #   `question_type` column).
    # @param vars_mapped Current variable mapping count.
    # @param vals_mapped Current value mapping count.
    #
    # @return List containing updated `vars_mapped` and `vals_mapped`.
    ..map_sch_vrs_iteration = function(
    var_role,
    col_names_map,
    data_cols,
    df,
    schema_value_map,
    allowed_vals,
    types,
    question_types,
    vars_mapped,
    vals_mapped
    ) {

      possible_cols <- col_names_map[[var_role]]

      # Search for matching column name in the dataset
      matched_col <- NULL

      for (col_candidate in possible_cols) {
        if (col_candidate %in% data_cols) {
          matched_col <- col_candidate
          break
        }
      }

      should_update <- FALSE

      if (is.null(matched_col)) {

        return(list(
          vars_mapped = vars_mapped,
          vals_mapped = vals_mapped
        ))

      } else if (var_role %in% names(private$..variable_map)) {

        existing_col <- private$..variable_map[[var_role]]

        if (is.null(existing_col) || !(existing_col %in% data_cols)) {

          should_update <- TRUE

        } else if (matched_col != existing_col) {

          existing_idx <- match(
            existing_col,
            possible_cols
          )

          matched_idx <- match(
            matched_col,
            possible_cols
          )

          if (
            !is.na(matched_idx) &&
            !is.na(existing_idx) &&
            matched_idx < existing_idx
          ) {
            should_update <- TRUE
          }
        }

      } else {

        should_update <- TRUE

      }

      if (should_update) {

        self$set(
          field = "..variable_map",
          role = var_role,
          value = matched_col,
          update_modified = FALSE
        )

        vars_mapped <- vars_mapped + 1

      } else {

        # Keep the existing column mapping, but still refresh the value map
        # since values in the column may have changed (e.g. recalculated).
        matched_col <- private$..variable_map[[var_role]]

      }

      var_type <- types[[var_role]]

      is_numeric_type <- !is.null(var_type) &&
        var_type %in% c(
          "numeric",
          "integer",
          "double"
        )

      if (is_numeric_type) {
        return(list(
          vars_mapped = vars_mapped,
          vals_mapped = vals_mapped
        ))
      }

      data_values <- unique(
        df[[matched_col]]
      )

      data_values <- data_values[
        !is.na(data_values)
      ]

      is_select_multiple <- isTRUE(
        question_types[[var_role]] == "select_multiple"
      )

      escape_regex <- function(str) {
        gsub(
          "([.|()\\\\^{}+$*?\\[\\]])",
          "\\\\\\1",
          str
        )
      }

      extract_tokens <- function(values) {

        token_list <- lapply(
          values,
          function(val) {

            if (!is.na(val) && nchar(val) > 0) {

              tokens <- trimws(
                strsplit(
                  as.character(val),
                  " ",
                  fixed = TRUE
                )[[1]]
              )

              tokens[tokens != ""]

            } else {

              character(0)

            }
          }
        )

        unique(
          unlist(
            token_list,
            use.names = FALSE
          )
        )
      }

      if (var_role %in% names(schema_value_map)) {

        canonical_mappings <- schema_value_map[[var_role]]

        if (is_select_multiple) {

          all_tokens <- extract_tokens(
            data_values
          )

          matched_canonical <- list()

          for (canonical_val in names(canonical_mappings)) {

            allowed_for_canonical <-
              canonical_mappings[[canonical_val]]

            matches <- sapply(
              allowed_for_canonical,
              function(allowed_val) {

                escaped_val <- escape_regex(
                  allowed_val
                )

                any(
                  grepl(
                    paste0("\\b", escaped_val, "\\b"),
                    all_tokens
                  )
                )
              }
            )

            found_values <- allowed_for_canonical[matches]

            if (length(found_values) > 0) {
              matched_canonical[[canonical_val]] <- found_values
            }
          }

          if (length(matched_canonical) > 0) {

            self$set(
              field = "..value_map",
              role = var_role,
              value = matched_canonical,
              update_modified = FALSE
            )

            vals_mapped <- vals_mapped + 1
          }

        } else {

          data_values_set <- data_values

          matched_canonical <- list()

          for (canonical_val in names(canonical_mappings)) {

            allowed_for_canonical <-
              canonical_mappings[[canonical_val]]

            found_values <- allowed_for_canonical[
              allowed_for_canonical %in%
                data_values_set
            ]

            if (length(found_values) > 0) {
              matched_canonical[[canonical_val]] <- found_values
            }
          }

          if (length(matched_canonical) > 0) {

            self$set(
              field = "..value_map",
              role = var_role,
              value = matched_canonical,
              update_modified = FALSE
            )

            vals_mapped <- vals_mapped + 1
          }
        }

      } else if (var_role %in% names(allowed_vals)) {

        schema_allowed <- allowed_vals[[var_role]]

        if (is_select_multiple) {

          all_tokens <- extract_tokens(
            data_values
          )

          matches <- sapply(
            schema_allowed,
            function(allowed_val) {

              escaped_val <- escape_regex(
                allowed_val
              )

              any(
                grepl(
                  paste0("\\b", escaped_val, "\\b"),
                  all_tokens
                )
              )
            }
          )

          found_values <- schema_allowed[matches]

          if (length(found_values) > 0) {

            self$set(
              field = "..value_map",
              role = var_role,
              value = found_values,
              update_modified = FALSE
            )

            vals_mapped <- vals_mapped + 1
          }

        } else {

          found_values <- intersect(
            schema_allowed,
            data_values
          )

          if (length(found_values) > 0) {

            self$set(
              field = "..value_map",
              role = var_role,
              value = found_values,
              update_modified = FALSE
            )

            vals_mapped <- vals_mapped + 1
          }
        }
      }

      list(
        vars_mapped = vars_mapped,
        vals_mapped = vals_mapped
      )

    },

    # Map Schema Labels to variable_label and value_label
    #
    # @description
    # Reads the current `variable_map` and `value_map`, then populates the
    # `variable_label` and `value_label` fields from the labels stored in
    # the variable schema for the requested language. Only variables and
    # values that are currently in `variable_map` / `value_map` are labelled.
    #
    # This method is called automatically after every `map_schema_vars()` call.
    # It can also be called manually to switch languages.
    #
    # @param language Character string: one of `"english"` (default), `"french"`, or `"arabic"`.
    #
    # @return Invisible self (for method chaining)
    #
    # @details
    # Labels are sourced from the flat variable schema table columns:
    # * `variable_label_en / _fr / _ar` -- one label per variable
    #   (first non-empty row of the variable)
    # * `value_label_en / _fr / _ar` -- one label per canonical `value` row,
    #   stored as a named character vector (canonical value -> label)
    #
    # These columns are loaded from the xlsx variable schema template
    # (e.g. `inst/resources/variable_schema_data_household_template.xlsx`).
    ..map_schema_labels = function(language = "english") {
      private$..phr_try(
        {
          tryCatch({
          sch <- private$..variable_schema

          if (is.null(sch) || nrow(sch) == 0) {
            return(invisible(self))
          }

          # Resolve the two-letter language code
          lang <- switch(
            tolower(trimws(language)),
            "english" = "en",
            "french" = "fr",
            "arabic" = "ar",
            {
              phrutils::phr_warning(
                private$..dataset_name,
                private$..phr_txt(
                  "Unknown language '{language}' in map_schema_labels(); defaulting to 'english'."
                )
              )
              "en"
            }
          )

          var_label_col <- paste0("variable_label_", lang)
          val_label_col <- paste0("value_label_", lang)

          schema_var_labels <- private$..variable_schema_lookup(
            column = var_label_col
          )

          schema_val_labels <- lapply(
            private$..variable_schema_lookup(
              column = val_label_col,
              per_value = TRUE
            ),
            unlist
          )

          vars_labelled <- 0
          vals_labelled <- 0

          # Populate variable_label for each role present in variable_map
          for (var_role in names(private$..variable_map)) {
            if (!is.null(schema_var_labels[[var_role]])) {
              self$set(
                field = "..variable_label",
                role = var_role,
                value = schema_var_labels[[var_role]],
                update_modified = FALSE
              )
              vars_labelled <- vars_labelled + 1
            }
          }

          # Populate value_label for each role present in value_map
          for (var_role in names(private$..value_map)) {
            val_label_entry <- schema_val_labels[[var_role]]
            if (!is.null(val_label_entry) && length(val_label_entry) > 0) {
              self$set(
                field = "..value_label",
                role = var_role,
                value = val_label_entry,
                update_modified = FALSE
              )
              vals_labelled <- vals_labelled + 1
            }
          }

          if (vars_labelled > 0 || vals_labelled > 0) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$map_schema_labels"),
              message = private$..phr_txt(
                "Labelled {vars_labelled} variable(s) and {vals_labelled} value set(s) for {private$..dataset_name} ({language})."
              )
            )
          }

          private$..touch(
            log = TRUE, touch = (vars_labelled > 0 || vals_labelled > 0), display = FALSE,
            name = paste0(private$..dataset_name, "$..map_schema_labels"),
            message = private$..phr_txt(
              "Labelled {vars_labelled} variable(s) and {vals_labelled} value set(s) ({language})."
            )
          )

          invisible(self)
          },
          error = function(e) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(private$..dataset_name, "$..map_schema_labels"),
              message = conditionMessage(e),
              level = "error"
            )
            stop(e)
          })
        },
        on_error = "warn",
        origin = paste0(private$..dataset_name, "$map_schema_labels")
      )
    },

    # Variable Schema Lookup
    #
    # @description
    # Builds a named lookup from the flat variable schema table
    # (`private$..variable_schema`), keyed by the `variable` column. Only
    # `rule_type == "variable"` rows (when present) with a non-empty value in
    # `column` are used.
    #
    # @param column Name of the schema column to read (e.g. `"col_names"`,
    #   `"type"`, `"allowed"`, `"variable_label_en"`).
    # @param split Logical; if `TRUE`, split comma-separated cell values into
    #   a trimmed character vector.
    # @param per_value Logical; if `TRUE`, return a nested list keyed by
    #   variable then by canonical `value` (rows without a `value` are
    #   skipped). Otherwise the first non-empty entry per variable is used.
    #
    # @return A named list. Empty if the schema or column is unavailable.
    ..variable_schema_lookup = function(
    column,
    split = FALSE,
    per_value = FALSE
    ) {

      sch <- private$..variable_schema

      needed <- c("variable", column, if (per_value) "value")

      if (!is.data.frame(sch) || !all(needed %in% names(sch))) {
        return(list())
      }

      if ("rule_type" %in% names(sch)) {
        sch <- sch[
          !is.na(sch$rule_type) & sch$rule_type == "variable",
          ,
          drop = FALSE
        ]
      }

      vars <- trimws(as.character(sch$variable))
      cells <- as.character(sch[[column]])
      canon <- if (per_value) trimws(as.character(sch$value)) else NULL

      keep <- !is.na(vars) & vars != "" & !is.na(cells) & trimws(cells) != ""
      if (per_value) {
        keep <- keep & !is.na(canon) & canon != ""
      }

      parse_cell <- function(x) {
        if (!split) {
          return(x)
        }
        parts <- trimws(strsplit(x, ",", fixed = TRUE)[[1]])
        parts[parts != ""]
      }

      out <- list()

      for (i in which(keep)) {
        v <- vars[[i]]

        if (per_value) {
          if (is.null(out[[v]][[canon[[i]]]])) {
            out[[v]] <- c(
              out[[v]],
              stats::setNames(list(parse_cell(cells[[i]])), canon[[i]])
            )
          }
        } else if (is.null(out[[v]])) {
          out[[v]] <- parse_cell(cells[[i]])
        }
      }

      out
    }

    )
  )


# Evaluates a dependency rule expression against a data frame. Exported phrutils
# helpers (e.g. is_greater_than_one_selection) are made visible because phrutils
# is only imported by namespace, not attached, so bare calls would not resolve.
..eval_rule_expression <- function(expr_text, df) {
  enclos <- new.env(parent = topenv())
  ns <- asNamespace("phrutils")
  fns <- getNamespaceExports("phrutils")
  list2env(mget(fns, envir = ns, inherits = FALSE), envir = enclos)
  eval(parse(text = expr_text), envir = df, enclos = enclos)
}

# Resolve an indicator function by name, checking phrindicators first, then
# phrutils and the calling environment. Returns NULL when not found.
.resolve_indicator_function <- function(func_name) {
  for (pkg in c("phrindicators", "phrutils")) {
    if (requireNamespace(pkg, quietly = TRUE) &&
        func_name %in% getNamespaceExports(pkg)) {
      return(getExportedValue(pkg, func_name))
    }
  }
  if (exists(func_name, mode = "function")) {
    return(get(func_name, mode = "function"))
  }
  NULL
}
