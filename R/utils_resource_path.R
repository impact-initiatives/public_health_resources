# Resolve a package resource path, including for packages loaded with
# pkgload::load_all(), which system.file() called from another package cannot
# see. `args` is a list/character vector of system.file() arguments, e.g.
# c("resources", "file.xlsx", package = "pkg"); `package` defaults to "phr".
# Returns "" when the file cannot be found.
phr_resource_path <- function(args) {

  args <- as.list(args)
  if (!"package" %in% names(args)) args$package <- "phr"

  path <- do.call(system.file, args)
  if (nzchar(path)) return(path)

  is_dev <- requireNamespace("pkgload", quietly = TRUE) &&
    isTRUE(tryCatch(pkgload::is_dev_package(args$package), error = function(e) FALSE))
  if (!is_dev) return("")

  root <- tryCatch(
    getNamespaceInfo(args$package, "path"),
    error = function(e) NULL
  )
  if (is.null(root)) return("")

  parts <- unlist(args[!names(args) %in% c("package", "lib.loc", "mustWork")])
  path <- pkgload::package_file("inst", paste(parts, collapse = "/"), path = root)

  if (file.exists(path)) normalizePath(path, winslash = "/") else ""
}
