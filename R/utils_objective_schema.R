#' Objective Schema Utility Functions
#'
#' @description
#' Functions for validating and filtering the objective schema used in
#' Protocol planning.  The package itself ships no reference objectives or
#' indicator bank: concrete frameworks (for example the ANA framework in
#' \pkg{iphraApp}) own their reference files and load them into a
#' \code{\link{Framework}} object.
#'
#' @name objective_schema_utils
NULL

# Required columns that every objective schema data frame must contain.
.objective_schema_required_cols <- c(
  "sector",
  "pillar",
  "sub_pillar",
  "short_objective",
  "text_objective",
  "objective_code"
)

# All columns present in the bundled reference_objectives.xlsx file.
.objective_schema_all_cols <- c(
  "objective_code",
  "sector",
  "pillar",
  "sub_pillar",
  "short_objective",
  "text_objective",
  "objective_research_question",
  "objective_threshold_name",
  "objective_threshold_description"
)

# All columns present in the bundled reference_indicator_bank.xlsx file.
.indicator_bank_all_cols <- c(
  "objective_code",
  "data_source",
  "indicator_code",
  "dep_indicator_code",
  "tool",
  "indicator_name",
  "indicator_definition",
  "indicator_numerator",
  "indicator_denominator",
  "research_question",
  "citation",
  "threshold_name",
  "threshold_value",
  "citation_threshold"
)

#' Validate an objective schema data frame
#'
#' Checks that a data frame conforms to the expected objective schema
#' structure: required columns are present, key columns are complete (not
#' all-NA), and text columns are character typed.  Duplicate rows are
#' permitted because the schema may contain multiple rows per objective when
#' each row corresponds to a distinct indicator.
#'
#' Columns that must be of character type:
#' \code{sector}, \code{pillar}, \code{sub_pillar}, \code{text_objective}.
#' \code{short_objective} is allowed to be character or numeric/integer (it
#' is used as a code and may be imported as an integer).
#'
#' @param schema A data frame to validate as an objective schema.
#' @param soft Logical.  If \code{TRUE}, issues warnings instead of errors
#'   for recoverable problems; hard structural problems always abort.
#'   Defaults to \code{FALSE}.
#' @return Invisibly returns \code{TRUE} if the schema is valid.  Throws an
#'   error (or warning, when \code{soft = TRUE}) if validation fails.
#' @export
validate_objective_schema <- function(schema, soft = FALSE) {
  origin <- "validate_objective_schema"

  phrutils::phr_try(
    {
      # Must be a non-NULL data frame
      if (is.null(schema) || !is.data.frame(schema)) {
        phrutils::phr_error(
          origin = origin,
          message = phr_txt("Objective schema must be a data frame."),
          hint = phr_txt(
            "Use the Framework master_objectives_schema to obtain the default schema."
          )
        )
      }

      # Must have at least one row
      if (nrow(schema) == 0) {
        msg <- phr_txt("Objective schema is empty (zero rows).")
        if (soft) {
          phrutils::phr_warning(origin = origin, message = msg)
          return(invisible(FALSE))
        }
        phrutils::phr_error(origin = origin, message = msg)
      }

      # Check required columns are present
      missing_cols <- setdiff(.objective_schema_required_cols, names(schema))
      if (length(missing_cols) > 0) {
        phrutils::phr_error(
          origin = origin,
          message = phr_txt(
            glue::glue(
              "Objective schema is missing required column(s): {paste(missing_cols, collapse = ', ')}"
            )
          ),
          hint = phr_txt(
            glue::glue(
              "Required columns are: {paste(.objective_schema_required_cols, collapse = ', ')}"
            )
          )
        )
      }

      # Completeness: sector must not be all-NA
      if (all(is.na(schema$sector))) {
        phrutils::phr_error(
          origin = origin,
          message = phr_txt(
            "All 'sector' values in the objective schema are NA."
          )
        )
      }

      # Completeness: short_objective must not be all-NA
      if (all(is.na(schema$short_objective))) {
        msg <- phr_txt(
          "All 'short_objective' values in the objective schema are NA."
        )
        if (soft) {
          phrutils::phr_warning(origin = origin, message = msg)
        } else {
          phrutils::phr_error(origin = origin, message = msg)
        }
      }

      # Type checks: text columns must be character type (factor is also accepted
      # as it is coercible to character, but callers should use stringsAsFactors = FALSE)
      char_cols <- c("sector", "pillar", "sub_pillar", "text_objective")
      bad_types <- char_cols[sapply(char_cols, function(col) {
        col %in%
          names(schema) &&
          !is.character(schema[[col]]) &&
          !is.factor(schema[[col]])
      })]
      if (length(bad_types) > 0) {
        msg <- phr_txt(
          glue::glue(
            "The following column(s) should be character (or factor): {paste(bad_types, collapse = ', ')}"
          )
        )
        if (soft) {
          phrutils::phr_warning(origin = origin, message = msg)
        } else {
          phrutils::phr_error(origin = origin, message = msg)
        }
      }

      invisible(TRUE)
    },
    on_error = "abort",
    origin = origin
  )
}

#' Filter the objective schema by sector
#'
#' Returns the subset of an objective schema data frame that matches one or
#' more sectors.
#'
#' @param schema A data frame produced by \code{load_objective_schema()}.
#' @param sectors Character vector of sector names to keep.
#' @return A filtered data frame.
#' @export
filter_objective_schema_by_sector <- function(schema, sectors) {
  validate_objective_schema(schema, soft = FALSE)
  schema[schema$sector %in% sectors, ]
}

#' Return the required column names for an objective schema
#'
#' Convenience helper that lists the mandatory columns every objective schema
#' data frame must contain.
#'
#' @return Character vector of required column names.
#' @export
objective_schema_required_cols <- function() {
  .objective_schema_required_cols
}
