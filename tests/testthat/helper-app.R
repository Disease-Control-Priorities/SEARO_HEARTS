suppressPackageStartupMessages({ library(shiny); library(bslib); library(data.table) })
APP_DIR <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
for (f in sort(list.files(file.path(APP_DIR, "R"), pattern = "\\.R$", full.names = TRUE))) source(f, local = FALSE)
BUNDLE <- load_app_bundle(APP_DIR)

# A copy of the bundle without the two model RDS files (cheap to copy; the Q10 case).
copy_bundle_light <- function() {
  d <- tempfile("seahearts_bundle_"); dir.create(d)
  for (sub in c("data", "model/R")) dir.create(file.path(d, sub), recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(file.path(APP_DIR, "data"), full.names = TRUE), file.path(d, "data"))
  file.copy(list.files(file.path(APP_DIR, "model", "R"), full.names = TRUE), file.path(d, "model", "R"))
  d
}

# HTML of a rendered output (renderUI gives list(html = ...)).
render_html <- function(x) if (is.null(x)) "" else paste(as.character(if (is.list(x) && !is.null(x$html)) x$html else x), collapse = "")
