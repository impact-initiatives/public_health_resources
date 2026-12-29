#' Document R6 Class
#'
#' @description
#' Subclass of \code{\link{Asset}} that provides shared Quarto document
#' generation helpers for protocol/report-like classes. The documents a class
#' can produce are defined by the private \code{..document_registry}, which
#' subclasses extend or override.
#'
#' @importFrom R6 R6Class
#' @export
Document <- R6::R6Class(
  "Document",
  inherit = Asset,
  public = list(
    #' @description
    #' Create a new Document object.
    #' @return A new Document object.
    initialize = function() {
      super$initialize()

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = "Document$initialize",
        message = private$..phr_txt("Starting initialization of Document.")
      )

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = "Document$initialize",
        message = private$..phr_txt("Document initialization completed.")
      )

      invisible(self)
    },

    #' @description
    #' Generate a document using Quarto.
    #'
    #' The \code{type} selects an entry of the private
    #' \code{..document_registry}. Each entry defines the \code{.qmd}
    #' \code{template}, the \code{package} whose \code{inst/resources} folder
    #' holds it, and the output \code{format} (e.g. \code{"docx"},
    #' \code{"pptx"}, \code{"html"}). Documents are rendered with Quarto
    #' \code{execute_params}; data frame params are passed inline.
    #' PowerPoint documents have
    #' double-brace placeholders substituted before rendering.
    #'
    #' @param type Character. Name of a document type in the registry. If
    #'   \code{NULL}, the first registered type is used.
    #' @param output_file Character output path. If \code{NULL}, defaults to
    #'   \code{"document_report.<ext>"}.
    #' @param template_file Optional character path to a Quarto template that
    #'   overrides the registry template.
    #' @param params Named list of parameters to substitute in the template.
    #' @param content Character string of Markdown content, used by
    #'   PowerPoint templates.
    #' @param open Logical indicating whether to open the output.
    #' @return Invisibly returns \code{self}.
    generate_quarto_doc = function(
      type = NULL,
      output_file = NULL,
      template_file = NULL,
      params = list(),
      content = "",
      open = FALSE
    ) {
      origin <- "Document$generate_quarto_doc"
      registry <- private$..document_registry()

      if (is.null(type)) type <- names(registry)[1]
      phrutils::phr_assert(
        is.character(type) && length(type) == 1 && type %in% names(registry),
        message = private$..phr_txt(
          "type must be one of: {paste(names(registry), collapse = ', ')}."
        ),
        origin = origin
      )
      entry <- registry[[type]]
      if (is.null(output_file)) {
        output_file <- paste0("document_report.", entry$format)
      }

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Starting Quarto '{type}' generation to {output_file}.")
      )

      # Step 1: Resolve template path
      result <- private$..phr_try_step(
        {
          if (is.null(template_file)) {
            template_file <- private$..resolve_template_path(
              entry$template,
              package = entry$package %||% "phr"
            )
          }
          if (!file.exists(template_file)) {
            phrutils::phr_error(
              private$..phr_txt("Quarto template file not found: {template_file}"),
              origin = origin
            )
          }
          template_file
        },
        step = private$..phr_txt("Resolving Quarto template"),
        hint = private$..phr_txt("Check that the template file exists.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[resolve_template]"), display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }
      template_file <- result

      # Step 2: Render
      result <- private$..phr_try_step(
        {
          private$..render(
            template_file = template_file,
            output_file = output_file,
            params = params,
            output_format = entry$format,
            content = content
          )
        },
        step = private$..phr_txt("Rendering Quarto document"),
        hint = private$..phr_txt("Check that Quarto is installed and the template renders.")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[render]"), display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      phrutils::phr_message(
        private$..phr_txt("Quarto document saved to: {output_file}"),
        origin = origin
      )

      if (isTRUE(open)) utils::browseURL(output_file)

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = private$..phr_txt("Quarto '{type}' saved to {output_file}.")
      )

      invisible(self)
    },

    #' @description Get Quarto parameters for rendering.
    #' @return A named list of parameters to pass to Quarto rendering.
    get_quarto_params = function() {
      list(
        r_version = self$.r_version
      )
    }
  ),
  active = list(
    #' @field .r_version Active binding returning the current R version string.
    .r_version = function(value) {
      version$version.string
    }
  ),

  private = list(
    # @field ..document_registry Named list of document types this class can
    # generate. Each entry is a list with `template` (a .qmd file in the
    # inst/resources folder of `package`), `package` (the package holding the
    # template) and `format` (the Quarto output format, e.g. "docx", "pptx",
    # "html"). Subclasses extend or override it, e.g. with
    # modifyList(super$..document_registry(), ...).
    # @keywords internal
    ..document_registry = function() {
      list(
        word = list(template = "quarto_doc_template.qmd", package = "phr", format = "docx"),
        powerpoint = list(template = "quarto_ppt_template.qmd", package = "phr", format = "pptx")
      )
    },

    # @description Resolve a registry template filename to a path in the
    # inst/resources folder of `package`.
    # @keywords internal
    ..resolve_template_path = function(template, package = "phr") {
      path <- system.file("resources", template, package = package)
      if (!nzchar(path) || !file.exists(path)) {
        path <- file.path("inst", "resources", template)
      }
      path
    },

    # @description Render a Quarto template to `output_format`. PowerPoint
    # templates have double-brace placeholders substituted; every other format
    # is rendered with Quarto execute_params. Data frame params are passed
    # inline and arrive in the template as column-wise lists.
    # @keywords internal
    ..render = function(template_file, output_file, params, output_format, content = "") {
      if (identical(output_format, "pptx")) {
        return(private$..render_pptx(template_file, output_file, params, content))
      }

      default_params <- list(
        title = "Document Report",
        author = "Author",
        date = format(Sys.Date(), "%Y-%m-%d")
      )
      all_params <- modifyList(default_params, self$get_quarto_params())
      all_params[names(params)] <- params

      # Keep only params declared in YAML
      declared_params <- names(
        rmarkdown::yaml_front_matter(template_file)$params
      )
      all_params <- all_params[names(all_params) %in% declared_params]
      all_params <- Filter(Negate(is.null), all_params)

      # Quarto writes params to YAML, which turns Date objects into day counts;
      # send dates as ISO text so templates can read them with as.Date().
      all_params <- lapply(all_params, function(x) {
        if (inherits(x, c("Date", "POSIXt"))) format(x, "%Y-%m-%d") else x
      })

      quarto::quarto_render(
        input = template_file,
        output_file = basename(output_file),
        output_format = output_format,
        execute_params = all_params
      )
      private$..move_rendered(dirname(template_file), output_file)
    },

    # @description Render a PowerPoint template by placeholder substitution.
    # @keywords internal
    ..render_pptx = function(template_file, output_file, params, content) {
      template_text <- paste(readLines(template_file), collapse = "\n")

      default_params <- list(
        title = "Presentation Report",
        author = "Author",
        date = format(Sys.Date(), "%Y-%m-%d"),
        reference_doc = "null",
        content = ""
      )
      all_params <- modifyList(default_params, params)
      all_params$content <- content

      for (param_name in names(all_params)) {
        template_text <- gsub(
          paste0("\\{\\{", param_name, "\\}\\}"),
          as.character(all_params[[param_name]]),
          template_text,
          fixed = FALSE
        )
      }

      temp_qmd <- tempfile(fileext = ".qmd")
      writeLines(template_text, temp_qmd)

      quarto::quarto_render(
        input = temp_qmd,
        output_file = basename(output_file),
        output_format = "pptx"
      )
      private$..move_rendered(dirname(temp_qmd), output_file)
    },

    # @description Copy a rendered file to the requested output path.
    # @keywords internal
    ..move_rendered = function(render_dir, output_file) {
      rendered_file <- file.path(render_dir, basename(output_file))
      if (
        normalizePath(rendered_file, mustWork = FALSE) !=
          normalizePath(output_file, mustWork = FALSE)
      ) {
        file.copy(rendered_file, output_file, overwrite = TRUE)
      }
      TRUE
    },

    # @description Sanitize a data frame for Quarto rendering by replacing
    # missing values with type-appropriate defaults.
    # @param df A data frame to sanitize.
    # @return A sanitized data frame, or the input unchanged if it is not a data frame.
    # @keywords internal
    ..sanitize_quarto_df = function(df) {
      if (!is.data.frame(df)) {
        return(df)
      }

      df[] <- lapply(df, function(x) {
        if (is.character(x)) {
          x[is.na(x)] <- ""
        } else if (is.numeric(x) || is.integer(x)) {
          x[is.na(x)] <- 0
        } else if (is.logical(x)) {
          x[is.na(x)] <- FALSE
        }
        x
      })

      df
    }
  )
)
