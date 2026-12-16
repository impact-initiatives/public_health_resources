test_that("phr_resource_path resolves installed and load_all() packages", {
  skip_if_not_installed("pkgload")

  expect_true(nzchar(phr_resource_path(c("DESCRIPTION", package = "stats"))))

  pkg <- withr::local_tempdir()
  dir.create(file.path(pkg, "R"))
  dir.create(file.path(pkg, "inst", "resources"), recursive = TRUE)
  writeLines(
    c("Package: phrfakepkg", "Version: 0.1", "Title: x", "Description: x.", "License: MIT"),
    file.path(pkg, "DESCRIPTION")
  )
  writeLines("", file.path(pkg, "NAMESPACE"))
  writeLines("hi", file.path(pkg, "inst", "resources", "a.txt"))

  suppressMessages(pkgload::load_all(pkg, quiet = TRUE))
  withr::defer(pkgload::unload("phrfakepkg"))

  expect_true(file.exists(
    phr_resource_path(c("resources", "a.txt", package = "phrfakepkg"))
  ))
  expect_identical(
    phr_resource_path(c("resources", "missing.txt", package = "phrfakepkg")),
    ""
  )
})
