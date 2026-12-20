# R6 Class: Tool (Base Class for XLSForm Management)

#
# This module provides the base Tool R6 class for managing XLSForm data used
# in Kobo, ODK, and other data collection applications.
#
# The Tool class provides the foundation for the tool class hierarchy:
# - Tool: Base class (this file)
# - HouseholdTool: Subclass for household survey tools (class_household_tool.R)
# - KeyInformantTool: Subclass for key informant interview tools (class_key_informant_tool.R)
# - ObservationTool: Subclass for observation/checklist tools (class_observation_tool.R)
#
# Key Features:
# - Load and manage survey and choices sheets from XLSForm
# - Filter questions by selected indicators
# - Validate XLSForm structure according to specification
# - Modify select question options and choices
#
# XLSForm Reference: https://xlsform.org/en/

# Null-coalescing operator (if not already available)
# This is also defined in utils_session.R but we define it here to ensure
# availability regardless of file load order

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) {
    if (is.null(x)) y else x
  }
}


# R6 Class: Tool (Base Class)

#' @title Tool R6 Class for XLSForm Management
#' @description
#' Base R6 class for managing XLSForm data collection tools used with
#' Kobo, ODK, and other mobile data collection platforms.
#'
#' An XLSForm consists of at least two sheets:
#' - survey: Contains the form structure (questions, groups, etc.)
#' - choices: Contains choice lists for select questions
#' - settings: Contains form-level settings (title, language, version)
#'
#' This class maintains both master (template) and revised (filtered/modified)
#' versions of the survey, choices, and settings sheets.  The master copies
#' (\code{survey}, \code{choices}, \code{settings}) are loaded from a default
#' XLSForm file on initialisation and are never altered by filter or
#' modification methods.  The revised copies (\code{revised_survey},
#' \code{revised_choices}, \code{revised_settings}) are initialised as copies
#' of the masters and updated by methods such as \code{filter_survey_by_indicator()}.
#'
#' This class provides methods for:
#' - Loading and storing XLSForm data (master and revised)
#' - Filtering the survey and choices by indicator codes (\code{filter_survey_by_indicator()})
#' - Safely updating specific choice lists with new values
#' - Changing the default language in revised_settings (english, french, arabic, spanish)
#' - Validating the revised survey against available revised choices
#' - Validating structure according to XLSForm specification
#'
#' @importFrom readxl read_excel
#' @export
Tool <- R6::R6Class(
  "Tool",
  inherit = Asset,
  public = list(

    # Initialization

    #' @description
    #' Initialize a new Tool object.
    #'
    #' @param name Optional name for the tool.
    #' @param survey Optional data.frame containing the survey sheet (master).
    #' @param choices Optional data.frame containing the choices sheet (master).
    #' @param settings Optional data.frame containing the settings sheet.
    #' @return A new Tool object.
    initialize = function(
      name = NULL,
      survey = NULL,
      choices = NULL,
      settings = NULL
    ) {
      origin <- "Tool$initialize"
      super$initialize()
      private$..touch(log = TRUE, touch = FALSE, name = origin, message = private$..phr_txt("Started initialization of Tool."))
      private$..name <- name %||% "Untitled Tool"
      private$..tool_type <- "generic"

      result <- private$..phr_try_step(
        {
          # Initialize data frames with required columns if not provided
          private$..survey <- if (!is.null(survey)) {
            private$..validate_survey_structure(survey)
            survey
          } else {
            data.frame(
              type = character(0),
              name = character(0),
              label = character(0),
              stringsAsFactors = FALSE
            )
          }

          private$..choices <- if (!is.null(choices)) {
            private$..validate_choices_structure(choices)
            choices
          } else {
            data.frame(
              list_name = character(0),
              name = character(0),
              label = character(0),
              stringsAsFactors = FALSE
            )
          }

          private$..settings <- if (!is.null(settings)) {
            settings
          } else {
            data.frame(
              form_title = character(0),
              form_id = character(0),
              version = character(0),
              stringsAsFactors = FALSE
            )
          }

          # Populate revised copies from the originals
          private$..revised_survey <- private$..survey
          private$..revised_choices <- private$..choices
          private$..revised_settings <- private$..settings

          private$..selected_indicator_codes <- character(0)
          private$..available_indicator_codes <- private$..unique_indicator_codes(private$..survey)

          private$..issues <- private$..empty_issues()
        },
        step = private$..phr_txt("Initializing tool sheets")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      private$..touch(
        log = TRUE,
        touch = TRUE,
        name = origin,
        message = paste0(
          private$..phr_txt("Completed initialization of Tool ("), nrow(private$..survey), private$..phr_txt(" survey row(s), "),
          nrow(private$..choices), private$..phr_txt(" choice row(s)).")
        )
      )
      invisible(self)
    },

    #' @description
    #' Filter the master survey and choices by a vector of \code{indicator_code}
    #' values and store the results in \code{revised_survey} and
    #' \code{revised_choices}.
    #'
    #' Rows in \code{survey} whose \code{indicator_code} column contains at least
    #' one of the supplied codes are retained (using a grepl pattern match to
    #' support comma-separated multi-indicator cells).  Code \code{10000} is
    #' always included in the search regardless of the supplied argument, so
    #' general/structural questions shared across all indicators are preserved.
    #' The \code{revised_choices} is then derived from \code{revised_survey} by
    #' retaining only choice list rows whose \code{indicator_code} column matches
    #' one of the indicator codes present in \code{revised_survey}.
    #'
    #' @param indicator_codes Numeric or character vector (or list) of
    #'   \code{indicator_code} values to retain.
    #' @return Invisibly returns \code{self} for method chaining.
    filter_survey_by_indicator = function(indicator_codes) {
      origin <- "Tool$filter_survey_by_indicator"
      private$..touch(log = TRUE, touch = FALSE, name = origin, message = "Starting filter_survey_by_indicator.")
      result <- private$..phr_try_step(
        {
          if (is.null(indicator_codes) || length(indicator_codes) == 0) {
            stop("indicator_codes must be a non-empty vector or list")
          }
          indicator_codes <- as.character(unlist(indicator_codes))
          # Always include 10000
          if (!"10000" %in% indicator_codes) {
            indicator_codes <- c(indicator_codes, "10000")
          }

          # Create a vector of unique indicator codes ending in 00 (special lines)
          # These are based on the first three digits of passed indicator codes
          # e.g., from "14631" -> "14600"
          # Expected format: indicator codes are at least 3 characters long (e.g., "14631")
          special_codes <- paste0(substr(indicator_codes, 1, 3), "00")

          # Combine all codes: original and special codes ending in 00
          # (10000 is already included via indicator_codes at this point)
          all_filter_codes <- unique(c(indicator_codes, special_codes))

          sv <- private$..survey

          if (nrow(sv) == 0 || !"indicator_code" %in% names(sv)) {

            self$set(field = "..revised_survey", value = sv)
            self$set(field = "..revised_choices", value = private$..choices)

          } else {
            # Build a regex pattern that matches any of the indicator codes as
            # whole values in a possibly comma-separated cell.
            pattern <- paste(all_filter_codes, collapse = "|")

            col_vals <- as.character(sv[["indicator_code"]])
            is_selected <- !is.na(col_vals) & grepl(pattern, col_vals)

            self$set(field = "..revised_survey", value = sv[is_selected, , drop = FALSE])
            self$set(field = "..revised_choices", value = private$..filter_choices_from_survey(
              all_filter_codes
            ))
          }
        },
        step = private$..phr_txt("Filtering survey by indicator")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }
      private$..touch(
        log = TRUE,
        touch = TRUE,
        name = origin,
        message = paste0(
          private$..phr_txt("Filtered survey to "), nrow(private$..revised_survey), private$..phr_txt(" of "), nrow(private$..survey),
          private$..phr_txt(" row(s) and choices to "), nrow(private$..revised_choices), private$..phr_txt(" of "), nrow(private$..choices), private$..phr_txt(" row(s).")
        )
      )
      invisible(self)
    },

    #' @description
    #' Safely update a specific choice list in the revised choices with new
    #' or revised values.  The existing entries for \code{list_name} are
    #' replaced entirely with \code{new_choices}.
    #'
    #' @param list_name Character. Name of the choice list to replace.
    #' @param new_choices Data frame with the new choice entries.  Must contain
    #'   at minimum a \code{name} column.  A \code{list_name} column will be
    #'   added/overwritten with the value of \code{list_name}.
    #' @return Invisibly returns self for method chaining.
    update_choice_list = function(list_name, new_choices) {
      origin <- private$..phr_txt("Tool$update_choice_list")
      private$..touch(log = TRUE, touch = FALSE, name = origin, message = private$..phr_txt("Starting update_choice_list for list {list_name} in tool {private$..name}."))
      result <- private$..phr_try_step(
        {
          if (
            !is.character(list_name) ||
              length(list_name) != 1 ||
              nchar(list_name) == 0
          ) {
            stop(private$..phr_txt("list_name must be a non-empty character string"))
          }
          if (!is.data.frame(new_choices)) {
            stop(private$..phr_txt("new_choices must be a data.frame"))
          }
          if (!"name" %in% names(new_choices)) {
            stop(private$..phr_txt("new_choices must have a 'name' column"))
          }

          # Ensure list_name column is set correctly
          new_choices[["list_name"]] <- list_name

          # Target: revised_choices (falls back to master choices if revised is empty)
          target <- if (
            !is.null(private$..revised_choices) && nrow(private$..revised_choices) > 0
          ) {
            private$..revised_choices
          } else {
            private$..choices
          }

          # Align columns: add any missing columns as NA
          all_cols <- union(names(target), names(new_choices))
          for (col in setdiff(all_cols, names(target))) {
            target[[col]] <- NA
          }
          for (col in setdiff(all_cols, names(new_choices))) {
            new_choices[[col]] <- NA
          }
          new_choices <- new_choices[, names(target), drop = FALSE]

          # Remove existing entries for this list and append new ones
          private$..revised_choices <- rbind(
            target[target$list_name != list_name, , drop = FALSE],
            new_choices
          )
        },
        step = private$..phr_txt("Updating choice list")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }
      private$..touch(
        log = TRUE,
        touch = TRUE,
        name = origin,
        message = paste0(private$..phr_txt("Replaced choice list '"), list_name, private$..phr_txt("' with "), nrow(new_choices), private$..phr_txt(" entr(ies)."))
      )
      invisible(self)
    },

    #' @description
    #' Update a value in the settings data frame.
    #' @param key Character. Column name in the settings data frame to update.
    #' @param value The new value for the setting.
    #' @return Invisibly returns self for method chaining.
    update_settings = function(key, value) {
      origin <- private$..phr_txt("Tool$update_settings")
      private$..touch(log = TRUE, touch = FALSE, name = origin, message = private$..phr_txt("Starting update_settings."))
      result <- private$..phr_try_step(
        {
          if (!is.character(key) || length(key) != 1 || nchar(key) == 0) {
            stop(private$..phr_txt("key must be a non-empty character string"))
          }
          if (nrow(private$..revised_settings) == 0) {
            # Create a single-row settings frame when none exists
            self$set(field = "..revised_settings", value = data.frame(
              form_title = NA_character_,
              form_id = NA_character_,
              version = NA_character_,
              stringsAsFactors = FALSE
            ))
          }
          if (!key %in% names(private$..revised_settings)) {
            private$..revised_settings[[key]] <- NA
          }
          private$..revised_settings[[key]] <- value
        },
        step = private$..phr_txt("Updating settings")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }
      private$..touch(log = TRUE, touch = TRUE, name = origin, message = paste0(private$..phr_txt("Updated setting '"), key, "'."))
      invisible(self)
    },





    # XLSForm Validation

    #' @description
    #' Validate the entire XLSForm structure.
    #' Checks for required columns, valid question types, choice list references,
    #' and coherence between revised survey and revised choices.
    #' @return Logical TRUE if valid, FALSE if there are validation errors.
    validate = function() {
      origin <- private$..phr_txt("Tool$validate")
      private$..touch(log = TRUE, touch = FALSE, name = origin, message = "Starting validate.")

      private$..issues <- private$..empty_issues()

      result <- private$..phr_try_step(
        {
          # Validate survey sheet structure and content
          private$..validate_survey_content()

          # Validate choices sheet structure and content
          private$..validate_choices_content()

          # Validate references between master survey and master choices
          private$..validate_references()

          # Validate coherence between revised survey and revised choices
          private$..validate_revised_coherence()
        },
        step = "Validating tool"
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      n_errors <- nrow(private$..issues)

      if(n_errors > 0 ) {
        self$set(field = "..validated", value = FALSE)
      } else {
        self$set(field = "..validated", value = TRUE)
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = paste0("Validation completed with ", n_errors, " error(s).")
      )
      n_errors == 0
    },

    #' @description
    #' Get all choices for a specific choice list (from master choices).
    #' @param list_name Name of the choice list.
    #' @return Data frame with choices for the specified list.
    get_choices_for_list = function(list_name) {

      private$..phr_try(
        {
          private$..revised_choices[private$..revised_choices$list_name == list_name, , drop = FALSE]
        },
        on_error = "abort",
        origin = paste0(private$..name, "$get_choices_for_list")
      )
    },

    #' @description
    #' Get all unique choice list names (from master choices).
    #' @return Character vector of choice list names.
    get_choice_list_names = function() {

      private$..phr_try(
        {
          unique(private$..revised_choices$list_name)
        },
        on_error = "abort",
        origin = paste0(private$..name, "$get_choice_list_names")
      )
    }
  ),

  active = list(

    #' @field .summary_survey_length Read-only data frame (\code{indicator_code},
    #'   \code{time_seconds}) of the summed \code{time_seconds} of the revised
    #'   survey by indicator code, with a final \code{Total} row. Rows with
    #'   comma-separated codes count towards each code, but the total counts
    #'   each survey row once. Zero-row data frame if unavailable.
    .summary_survey_length = function(value) {
      if (!missing(value)) {
        stop("`.summary_survey_length` is read-only.", call. = FALSE)
      }
      sv <- private$..revised_survey
      empty <- data.frame(
        indicator_code = character(0),
        time_seconds = numeric(0),
        stringsAsFactors = FALSE
      )
      if (is.null(sv) || !is.data.frame(sv) ||
          !all(c("indicator_code", "time_seconds") %in% names(sv))) {
        return(empty)
      }
      secs <- suppressWarnings(as.numeric(sv[["time_seconds"]]))
      secs[is.na(secs)] <- 0
      codes <- strsplit(as.character(sv[["indicator_code"]]), ",", fixed = TRUE)
      codes <- lapply(codes, function(x) {
        x <- trimws(x)
        unique(x[!is.na(x) & nzchar(x)])
      })
      n <- lengths(codes)
      if (sum(n) == 0) {
        return(empty)
      }
      long <- data.frame(
        indicator_code = unlist(codes),
        time_seconds = rep(secs, n),
        stringsAsFactors = FALSE
      )
      out <- stats::aggregate(time_seconds ~ indicator_code, data = long, FUN = sum)
      out <- out[order(out$indicator_code), , drop = FALSE]
      out <- rbind(
        out,
        data.frame(
          indicator_code = "Total",
          time_seconds = sum(secs[n > 0]),
          stringsAsFactors = FALSE
        )
      )
      rownames(out) <- NULL
      out
    }
  ),

  private = list(

    # Unique indicator codes from a survey data frame; handles comma-separated
    # cells and returns character(0) if the frame or column is missing.
    ..unique_indicator_codes = function(survey) {
      if (is.null(survey) || !is.data.frame(survey) ||
          !"indicator_code" %in% names(survey)) {
        return(character(0))
      }
      codes <- unlist(strsplit(as.character(survey[["indicator_code"]]), ",", fixed = TRUE))
      codes <- trimws(codes)
      unique(codes[!is.na(codes) & nzchar(codes)])
    },

    # @field name Name of the tool.
    ..name = NULL,

    # @field tool_type Type of tool.
    ..tool_type = NULL,

    # @field ..validated Validation status of the tool TRUE or FALSE.
    ..validated = NULL,

    # Data frame of the issues found by the last validate() run
    # (columns: check, sheet, row, column, message).
    ..issues = NULL,

    # @field survey Data frame containing the survey sheet of the XLSForm .
    ..survey = NULL,

    # @field choices Data frame containing the choices sheet of the XLSForm.
    ..choices = NULL,

    # @field settings Data frame containing the settings sheet of the XLSForm.
    ..settings = NULL,

    # @field selected_indicator_codes A vector of user selected indicator codes .
    ..selected_indicator_codes = NULL,

    # @field available_indicator_codes A vector of user available indicator codes .
    ..available_indicator_codes = NULL,

    # @field selected_pillars A vector of user selected pillars .
    ..selected_pillars = NULL,

    # @field available_pillars A vector of available pillars to the user.
    ..available_pillars = NULL,

    # @field selected_subpillars A vector of user selected sub pillars .
    ..selected_subpillars = NULL,

    # @field available_subpillars A vector of available sub pillars to the user.
    ..available_subpillars = NULL,

    # @field selected_sectors A vector of user selected sectors .
    ..selected_sectors = NULL,

    # @field available_sectors A vector of available sectors to the user .
    ..available_sectors = NULL,

    # @field revised_survey Working copy of the survey sheet, updated by filter
    #   or modification methods.  Initialised as a copy of \code{survey} on
    #   construction.
    ..revised_survey = NULL,

    # @field revised_choices Working copy of the choices sheet, updated by
    #   filter or modification methods.  Initialised as a copy of \code{choices}
    #   on construction.
    ..revised_choices = NULL,

    # @field revised_settings Working copy of the settings sheet, updated by
    #  modification methods.  Initialised as a copy of \code{settings} on
    #   construction.
    ..revised_settings = NULL,

    # @field ..presets named list of indicator codes for preset tool combinations
    ..presets = NULL,

    ..additional_get_fields = function() {
      c(
        "..validated","..survey", "..choices", "..settings",
        "..selected_indicator_codes", "..available_indicator_codes",
        "..selected_pillars", "..available_pillars",
        "..selected_subpillars", "..available_subpillars",
        "..selected_sectors", "..available_sectors",
        "..revised_survey", "..revised_choices", "..revised_settings",
        "..issues", "..presets"
      )
    },

    ..additional_call_fields = function() {
      c("filter_survey_by_indicator",
        "update_choice_list",
        "update_settings",
        "vaildate",
        "get_choices_for_list",
        "get_choice_list_names",
        "..empty_issues",
        "..has_question",
        "..get_question",
        "..add_question",
        "..remove_question",
        "..update_question",
        "..add_choice",
        "..remove_choice",
        "..update_choice")

    },

    ..additional_set_fields = function() {
      private$..additional_get_fields()
    },

    ..empty_issues = function() {
      data.frame(
        check = character(0),
        sheet = character(0),
        row = integer(0),
        column = character(0),
        message = character(0),
        stringsAsFactors = FALSE
      )
    },

    # Store issues found by a .validate_*() method, both in the legacy
    # `.validation_errors` list and in the `..issues` data frame.
    ..record_issues = function(issues, check, sheet) {
      if (length(issues) == 0L) {
        return(invisible(NULL))
      }
      pick <- function(x, default) {
        if (is.null(x) || length(x) == 0L) default else x[[1L]]
      }
      new <- do.call(rbind, lapply(issues, function(i) {
        data.frame(
          check = check,
          sheet = sheet,
          row = as.integer(pick(i$row, NA_integer_)),
          column = as.character(pick(i$column, NA_character_)),
          message = as.character(pick(i$message, NA_character_)),
          stringsAsFactors = FALSE
        )
      }))
      current <- private$..issues
      if (is.null(current)) {
        current <- private$..empty_issues()
      }
      self$set(field = "..issues", value = rbind(current, new))
      invisible(NULL)
    },

    # Load a default XLSForm from an xlsx file.
    # Reads the survey, choices, and settings sheets (if present) and stores
    # them as the master copies.  Called by subclass constructors.
    ..load_default_tool = function(path) {
      origin <- "Tool$..load_default_tool"
      if (!file.exists(path)) {
        msg <- paste(private$..phr_txt("Default tool file not found:"), path)
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = FALSE, message = msg)
        warning(msg)
        return(invisible(NULL))
      }

      sheets_loaded <- character(0)
      available_sheets <- tryCatch(
        readxl::excel_sheets(path),
        error = function(e) {
          msg <- paste(private$..phr_txt("Could not read sheets from"), path, ":", conditionMessage(e))
          private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[read_sheets]"), display = FALSE, message = msg)
          warning(msg)
          return(character(0))
        }
      )

      if ("survey" %in% available_sheets) {
        sv <- tryCatch(
          as.data.frame(readxl::read_excel(path, sheet = "survey")),
          error = function(e) {
            msg <- paste(private$..phr_txt("Could not read survey sheet:"), conditionMessage(e))
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[survey]"), display = FALSE, message = msg)
            warning(msg)
            NULL
          }
        )
        if (!is.null(sv)) {

          self$set(field = "..survey", value = sv)
          self$set(field = "..revised_survey", value = sv)
          sheets_loaded <- c(sheets_loaded, "survey")

        }
      }

      if ("choices" %in% available_sheets) {
        ch <- tryCatch(
          as.data.frame(readxl::read_excel(path, sheet = "choices")),
          error = function(e) {
            msg <- paste(private$..phr_txt("Could not read choices sheet:"), conditionMessage(e))
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[choices]"), display = FALSE, message = msg)
            warning(msg)
            NULL
          }
        )
        if (!is.null(ch)) {

          self$set(field = "..choices", value = ch)
          self$set(field = "..revised_choices", value = ch)
          sheets_loaded <- c(sheets_loaded, "choices")

        }
      }

      if ("settings" %in% available_sheets) {
        st <- tryCatch(
          as.data.frame(readxl::read_excel(path, sheet = "settings")),
          error = function(e) {
            msg <- paste(private$..phr_txt("Could not read settings sheet:"), conditionMessage(e))
            private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[settings]"), display = FALSE, message = msg)
            warning(msg)
            NULL
          }
        )
        if (!is.null(st)) {
          self$set(field = "..settings", value = st)
          self$set(field = "..revised_settings", value = st)
          sheets_loaded <- c(sheets_loaded, "settings")
        }
      }

      private$..touch(
        log = TRUE,
        touch = length(sheets_loaded) > 0L,
        name = origin,
        message = paste0(
          private$..phr_txt("Loaded "), length(sheets_loaded), private$..phr_txt(" sheet(s) from default tool"),
          if (length(sheets_loaded) > 0L) paste0(" (", paste(sheets_loaded, collapse = ", "), ")") else "",
          "."
        )
      )
      invisible(NULL)
    },

    # Validate survey data frame structure (called on construction / assignment)
    ..validate_survey_structure = function(survey) {
      result <- xlsform_check_required_sheet_cols(
        survey,
        required_cols = c("type", "name")
      )
      if (!result$valid) {
        msgs <- vapply(result$issues, function(i) i$message, character(1L))
        stop(paste(
          "Survey sheet missing required columns:",
          paste(msgs, collapse = "; ")
        ))
      }
    },

    # Validate choices data frame structure (called on construction / assignment)
    ..validate_choices_structure = function(choices) {
      result <- xlsform_check_required_sheet_cols(
        choices,
        required_cols = c("list_name", "name")
      )
      if (!result$valid) {
        msgs <- vapply(result$issues, function(i) i$message, character(1L))
        stop(paste(
          "Choices sheet missing required columns:",
          paste(msgs, collapse = "; ")
        ))
      }
    },

    # Validate survey content (types, duplicates, group balance) against master survey
    ..validate_survey_content = function() {

      private$..phr_try({

      sv <- private$..revised_survey
      if (is.null(sv) || nrow(sv) == 0) {
        return(invisible(NULL))
      }

      # Check required columns
      struct_result <- xlsform_check_required_sheet_cols(sv, sheet = "survey")
      if (!struct_result$valid) {
        private$..record_issues(struct_result$issues, check = "required_columns", sheet = "survey")
      }

      # Check group/repeat balance
      if ("type" %in% names(sv)) {
        grp_result <- xlsform_check_group_repeats(sv)
        if (!grp_result$valid) {
          private$..record_issues(grp_result$issues, check = "group_repeat_balance", sheet = "survey")
        }
      }

      # Check duplicate variable names
      if ("name" %in% names(sv)) {
        dup_result <- xlsform_check_duplicate_names(sv)
        if (!dup_result$valid) {
          private$..record_issues(dup_result$issues, check = "duplicate_names", sheet = "survey")
        }
      }

      # Check for undefined or forward ${variable} references in every
      # column that may contain them (including translated label/hint columns)
      if ("name" %in% names(sv)) {
        ref_cols <- grep(
          paste0(
            "^(relevant|constraint|calculation|repeat_count|choice_filter|",
            "label|hint|guidance_hint|constraint_message|required_message)",
            "(::.*)?$"
          ),
          names(sv),
          value = TRUE
        )
        for (col in ref_cols) {
          result <- xlsform_check_variable_order(sv, check_col = col, name_col = "name")
          if (!result$valid) {
            issues <- lapply(result$issues, function(iss) {
              iss$column <- col
              iss
            })
            private$..record_issues(issues, check = "variable_references", sheet = "survey")
          }
        }
      }

      # Check each question type using utility function.
      # Meta/system types that are always valid but not in xlsform_is_valid_type's
      # list are skipped here so we don't produce false positives.
      if ("type" %in% names(sv)) {
        meta_types <- c(
          "start",
          "end",
          "today",
          "deviceid",
          "username",
          "phonenumber",
          "simserial",
          "subscriberid",
          "audit",
          "rank"
        )
        for (i in seq_len(nrow(sv))) {
          raw_type <- sv$type[i]
          base_type <- tolower(trimws(gsub(
            "\\s+.*$",
            "",
            as.character(raw_type)
          )))
          if (is.na(base_type) || base_type %in% meta_types) {
            next
          }
          type_result <- xlsform_is_valid_type(raw_type)
          if (!type_result$valid) {
            issues <- lapply(type_result$issues, function(iss) {
              iss$row <- as.integer(i)
              iss
            })
            private$..record_issues(issues, check = "question_type", sheet = "survey")
          }
        }
      }
      },
      on_error = "abort",
      origin = paste0(private$..name, "$..validate_survey_content")
      )

      invisible(NULL)
    },

    # Validate choices content (duplicate names within each list) against master choices
    ..validate_choices_content = function() {

      private$..phr_try({

      ch <- private$..revised_choices

      if (is.null(ch) || nrow(ch) == 0) {
        return(invisible(NULL))
      }

      # Check required columns
      struct_result <- xlsform_check_required_sheet_cols(ch, sheet = "choices")
      if (!struct_result$valid) {
        private$..record_issues(struct_result$issues, check = "required_columns", sheet = "choices")
        return(invisible(NULL))
      }

      # Check for duplicate choice names within each list
      for (list_nm in unique(ch$list_name)) {
        if (is.na(list_nm)) {
          next
        }
        list_ch <- ch[ch$list_name == list_nm, , drop = FALSE]
        if ("name" %in% names(list_ch)) {
          dup_names <- list_ch$name[
            duplicated(list_ch$name) & !is.na(list_ch$name)
          ]
          if (length(dup_names) > 0) {
            msg <- private$..phr_txt(
              "Duplicate choice names in list '{list_nm}': {paste(unique(dup_names), collapse = ', ')}"
            )
            private$..record_issues(
              list(list(
                row = NA_integer_,
                column = "name",
                message = msg
              )),
              check = "duplicate_choice_names",
              sheet = "choices"
            )
          }
        }
      }

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..validate_survey_content")
      )

      invisible(NULL)
    },

    # Validate that select questions in revised survey reference valid revised choice lists
    ..validate_references = function() {

      private$..phr_try({

      sv <- private$..revised_survey
      ch <- private$..revised_choices
      if (is.null(sv) || is.null(ch)) {
        return(invisible(NULL))
      }
      if (!"type" %in% names(sv) || nrow(sv) == 0) {
        return(invisible(NULL))
      }
      if (!"list_name" %in% names(ch)) {
        return(invisible(NULL))
      }

      result <- xlsform_check_choice_references(sv, ch)
      if (!result$valid) {
        private$..record_issues(result$issues, check = "choice_references", sheet = "survey")
      }

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..validate_references")
      )

      invisible(NULL)
    },

    # Validate coherence between revised survey and revised choices
    ..validate_revised_coherence = function() {

      private$..phr_try({

      sv <- if (
        !is.null(private$..revised_survey) && nrow(private$..revised_survey) > 0
      ) {
        private$..revised_survey
      } else {
        private$..survey
      }
      ch <- if (
        !is.null(private$..revised_choices) && nrow(private$..revised_choices) > 0
      ) {
        private$..revised_choices
      } else {
        private$..choices
      }
      if (is.null(sv) || is.null(ch)) {
        return(invisible(NULL))
      }
      if (!"type" %in% names(sv) || nrow(sv) == 0) {
        return(invisible(NULL))
      }
      if (!"list_name" %in% names(ch)) {
        return(invisible(NULL))
      }

      result <- xlsform_check_choice_references(sv, ch)
      if (!result$valid) {
        # Tag these as revised-coherence issues so they're distinguishable
        issues <- lapply(result$issues, function(iss) {
          iss$message <- paste0("[revised] ", iss$message)
          iss
        })
        private$..record_issues(issues, check = "revised_choice_references", sheet = "revised_survey")
      }

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..validate_revised_coherence")
      )

      invisible(NULL)
    },

    # Private helper: filter the master choices data frame using the supplied
    # indicator_codes vector.  Uses grepl to handle comma-separated multi-indicator
    # cells in the choices indicator_code column.
    ..filter_choices_from_survey = function(indicator_codes) {

      private$..phr_try({

      ch <- private$..choices
      if (is.null(ch) || !"indicator_code" %in% names(ch)) {
        return(if (is.null(ch)) NULL else ch[0L, , drop = FALSE])
      }
      if (is.null(indicator_codes) || length(indicator_codes) == 0) {
        return(ch[0L, , drop = FALSE])
      }
      indicator_codes <- as.character(unlist(indicator_codes))
      indicator_codes <- unique(trimws(indicator_codes))
      indicator_codes <- indicator_codes[nzchar(indicator_codes)]
      if (length(indicator_codes) == 0) {
        return(ch[0L, , drop = FALSE])
      }
      pattern <- paste(indicator_codes, collapse = "|")
      ch_codes <- as.character(ch[["indicator_code"]])
      keep <- !is.na(ch_codes) & grepl(pattern, ch_codes)

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..filter_choices_from_survey")
      )

      ch[keep, , drop = FALSE]

    },

    # Private helper: check whether a question exists in revised_survey
    ..has_question = function(name) {

      private$..phr_try({

      !is.null(private$..revised_survey) &&
        "name" %in% names(private$..revised_survey) &&
        name %in% private$..revised_survey$name

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..has_question")
      )

    },

    # Private helper: return a specific question row from revised_survey (or NULL)
    ..get_question = function(name) {

      private$..phr_try({

      if (!private$..has_question(name)) {
        return(NULL)
      }
      private$..revised_survey[private$..revised_survey$name == name, , drop = FALSE]

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..get_question")
      )

    },

    # Private helper: remove a question from revised_survey by name
    ..remove_question = function(name) {

      private$..phr_try({

      if (!private$..has_question(name)) {
        phrutils::phr_warning(paste(private$..phr_txt("Question"), name, private$..phr_txt("not found in revised_survey")))
        return(invisible(self))
      }

      self$set(field = "..revised_survey", value = private$..revised_survey[
        private$..revised_survey$name != name,
        ,
        drop = FALSE
      ])

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..remove_question")
      )

      private$..touch(log = TRUE, touch = TRUE, name = origin, message = private$..phr_txt("Removing question {name} from tool {private$..name}."))
      invisible(self)
    },

    # Private helper: update column values of a question in revised_survey
    ..update_question = function(name, ...) {

      private$..phr_try({

      if (!private$..has_question(name)) {
        stop(paste(private$..phr_txt("Question"), name, private$..phr_txt("not found in revised_survey")))
      }
      updates <- list(...)
      rs <- self$get("..revised_survey")
      row_idx <- which(rs$name == name)
      for (col_name in names(updates)) {
        if (!col_name %in% names(rs)) {

          rs[[col_name]] <- NA

        }

        rs[row_idx, col_name] <- updates[[col_name]]

      }

      self$set(field = "..revised_survey", value = rs)

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..remove_question")
      )

      private$..touch(log = TRUE, touch = TRUE, name = origin, message = private$..phr_txt("Updating question {name} in tool {private$..name}."))
      invisible(self)
    },

    # Private helper: insert a new question row into revised_survey at a specific position.
    # Use `after` (question name or row index) to insert after that position, or
    # `before` (question name or row index) to insert before it.
    # If neither is supplied the row is appended at the end.
    ..add_question = function(new_row, after = NULL, before = NULL) {

      private$..phr_try({

      sv <- private$..revised_survey
      if (is.null(sv) || nrow(sv) == 0) {
        self$set(field = "..revised_survey", value = new_row)
        private$..touch(log = TRUE, touch = TRUE, name = origin, message = private$..phr_txt("Adding question tool {private$..name}."))
        return(invisible(self))
      }

      # Align columns
      all_cols <- union(names(sv), names(new_row))
      for (col in setdiff(all_cols, names(sv))) {
        sv[[col]] <- NA
      }
      for (col in setdiff(all_cols, names(new_row))) {
        new_row[[col]] <- NA
      }
      new_row <- new_row[, all_cols, drop = FALSE]
      sv <- sv[, all_cols, drop = FALSE]

      # Resolve insertion position as an integer index (insert AFTER this row)
      insert_after <- NULL
      if (!is.null(after)) {
        if (is.character(after) && "name" %in% names(sv)) {
          idx <- which(sv$name == after)
          if (length(idx) > 0) insert_after <- idx[1L]
        } else if (is.numeric(after)) {
          insert_after <- as.integer(after)
        }
      } else if (!is.null(before)) {
        if (is.character(before) && "name" %in% names(sv)) {
          idx <- which(sv$name == before)
          if (length(idx) > 0) insert_after <- idx[1L] - 1L
        } else if (is.numeric(before)) {
          insert_after <- as.integer(before) - 1L
        }
      }

      n <- nrow(sv)
      if (!is.null(insert_after) && insert_after >= 1L && insert_after < n) {
        private$..revised_survey <- rbind(
          sv[seq_len(insert_after), , drop = FALSE],
          new_row,
          sv[seq(insert_after + 1L, n), , drop = FALSE]
        )
      } else if (!is.null(insert_after) && insert_after <= 0L) {
        private$..revised_survey <- rbind(new_row, sv)
      } else {
        private$..revised_survey <- rbind(sv, new_row)
      }

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..add_question")
      )

      private$..touch(log = TRUE, touch = TRUE, name = origin, message = private$..phr_txt("Added question in tool {private$..name}."))
      invisible(self)
    },

    # Private helper: add a single choice row to revised_choices
    ..add_choice = function(list_name, name, label, ...) {

      private$..phr_try({

      ch <- if (
        !is.null(private$..revised_choices) && nrow(private$..revised_choices) > 0
      ) {
        private$..revised_choices
      } else {
        private$..choices
      }
      if (is.null(ch)) {
        ch <- data.frame(
          list_name = character(0),
          name = character(0),
          label = character(0),
          stringsAsFactors = FALSE
        )
      }
      new_row <- data.frame(
        list_name = list_name,
        name = name,
        label = label,
        stringsAsFactors = FALSE
      )
      extra_args <- list(...)
      for (col_name in names(extra_args)) {
        new_row[[col_name]] <- extra_args[[col_name]]
      }
      for (col in names(ch)) {
        if (!col %in% names(new_row)) new_row[[col]] <- NA
      }
      private$..revised_choices <- rbind(ch, new_row[, names(ch), drop = FALSE])

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..add_choice")
      )

      private$..touch(log = TRUE, touch = TRUE, name = origin, message = private$..phr_txt("Added choice to {list_name} in question {name} in tool {private$..name}."))
      invisible(self)
    },

    # Private helper: remove choice(s) from revised_choices by list name and optionally
    # by choice name. When name is NULL the entire list is removed.
    ..remove_choice = function(list_name, name = NULL) {

      private$..phr_try({

      ch <- if (
        !is.null(private$..revised_choices) && nrow(private$..revised_choices) > 0
      ) {
        private$..revised_choices
      } else {
        private$..choices
      }
      if (is.null(ch)) {
        return(invisible(self))
      }
      if (is.null(name)) {
        ch <- ch[ch$list_name != list_name, , drop = FALSE]
      } else {
        ch <- ch[!(ch$list_name == list_name & ch$name == name), , drop = FALSE]
      }
      private$..revised_choices <- ch
      },
      on_error = "abort",
      origin = paste0(private$..name, "$..remove_choice")
      )
      private$..touch(log = TRUE, touch = TRUE, name = origin, message = private$..phr_txt("Removed choice to {list_name} in question {name} in tool {private$..name}."))
      invisible(self)
    },

    # Private helper: update column values of a choice in revised_choices
    ..update_choice = function(list_name, name, ...) {

      private$..phr_try({

      ch <- if (
        !is.null(private$..revised_choices) && nrow(private$..revised_choices) > 0
      ) {
        private$..revised_choices
      } else {
        private$..choices
      }
      if (is.null(ch)) {
        phrutils::phr_error(message = paste(private$..phr_txt("Choice"), name, private$..phr_txt("in list"), list_name, private$..phr_txt("not found")))
      }
      row_idx <- which(ch$list_name == list_name & ch$name == name)
      if (length(row_idx) == 0) {
        phrutils::phr_error(message = paste(private$..phr_txt("Choice"), name, private$..phr_txt("in list"), list_name, private$..phr_txt("not found")))
      }
      updates <- list(...)
      for (col_name in names(updates)) {
        if (!col_name %in% names(ch)) {
          ch[[col_name]] <- NA
        }
        ch[row_idx, col_name] <- updates[[col_name]]
      }

      self$set(field = "..revised_choices", value = ch)

      },
      on_error = "abort",
      origin = paste0(private$..name, "$..update_choice")
      )

      private$..touch(log = TRUE, touch = TRUE, name = origin, message = private$..phr_txt("Update choice to {list_name} in question {name} in tool {private$..name}."))
      invisible(self)
    }
  )
)
