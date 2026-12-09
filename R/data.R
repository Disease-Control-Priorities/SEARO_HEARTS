# Load and validate data/ and model/ against data/manifest.json (design plan
# sections 4.2 and 6.5). Any missing, partial or corrupted generated file gives
# a single error naming the file and the check. The one exception (Q10): when
# model/locked_inputs.rds and model/reference_runs.rds are BOTH absent, the
# Results and Methods pages work and Custom results is unavailable.

MODEL_RDS <- c("model/locked_inputs.rds", "model/reference_runs.rds")

load_app_bundle <- function(dir = ".") {
  err <- function(file, check) list(ok = FALSE, error = list(file = file, check = check))
  man_path <- file.path(dir, "data", "manifest.json")
  if (!file.exists(man_path)) return(err("data/manifest.json", "file is missing"))
  man <- tryCatch(jsonlite::fromJSON(man_path), error = function(e) NULL)
  if (is.null(man) || is.null(man$files)) return(err("data/manifest.json", "file cannot be read"))
  files <- data.table::as.data.table(man$files)
  present <- file.exists(file.path(dir, files$path))
  missing <- files$path[!present]
  custom_available <- TRUE
  if (length(missing)) {
    if (setequal(missing, MODEL_RDS)) custom_available <- FALSE
    else return(err(setdiff(missing, MODEL_RDS)[1] %||% missing[1], "file is missing"))
  }
  for (i in which(present)) {
    h <- digest::digest(file = file.path(dir, files$path[i]), algo = "sha256")
    if (!identical(h, files$sha256[i])) return(err(files$path[i], "checksum does not match the manifest (corrupted or partial file)"))
  }
  rd <- function(p) {
    f <- file.path(dir, p)
    x <- if (grepl("\\.rds$", p)) readRDS(f) else data.table::fread(f, na.strings = c("", "NA"), encoding = "UTF-8")
    data.table::setDT(x)
    x
  }
  b <- tryCatch(list(
    catalogue = rd("data/catalogue.csv"), results = rd("data/results.rds"), coverage = rd("data/coverage.rds"),
    policy = rd("data/policy.csv"), defs = rd("data/definitions.csv"), population = rd("data/population.csv"),
    inputs = if ("data/inputs.rds" %in% files$path) rd("data/inputs.rds") else NULL),     # model inputs (Inputs tab)
    error = function(e) NULL)
  if (is.null(b)) return(err("data/", "a data file cannot be read"))
  need <- list(catalogue = c("scenario_id", "spec_hash", "starting_point", "role", "label", "window_default_start"),
               results = c("scenario_id", "location_id", "measure", "cause", "year", "value"),
               coverage = c("scenario_id", "location_id", "condition", "cascade_stage", "series", "year", "rate"),
               policy = c("scenario_id", "measure_id", "location_id", "scenario_status"),
               defs = c("type", "id", "label", "description", "views"), population = c("location_id", "year", "person_years"),
               inputs = c("input_id", "location_id", "tab", "section", "label", "kind", "base_value", "min_value", "max_value",
                          "editable", "display", "display_scale", "display_unit", "decimals", "unit", "value_status", "source",
                          "sort_order"))
  if (is.null(b$inputs)) need$inputs <- NULL
  for (n in names(need)) {
    miss <- setdiff(need[[n]], names(b[[n]]))
    if (length(miss)) return(err(sprintf("data/%s", n), paste("missing columns:", paste(miss, collapse = ", "))))
  }
  if (!is.null(b$inputs)) data.table::setorderv(b$inputs, "sort_order")
  data.table::setkeyv(b$results, c("scenario_id", "location_id", "measure", "cause", "year"))
  b$population[, person_years := as.numeric(person_years)]      # window sums exceed the integer range
  core <- new.env(parent = globalenv())
  core_files <- files$path[grepl("^model/R/.*\\.R$", files$path)]
  ok <- tryCatch({ for (f in core_files) sys.source(file.path(dir, f), envir = core); TRUE }, error = function(e) conditionMessage(e))
  if (!isTRUE(ok)) return(err("model/R/", paste("shared core cannot be loaded:", ok)))
  c(list(ok = TRUE, dir = normalizePath(dir, winslash = "/"), manifest = man, core = core,
         custom_available = custom_available), b)
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L || (length(a) == 1L && is.na(a))) b else a

# Labels and lookups -----------------------------------------------------------
cat_row <- function(bundle, id) bundle$catalogue[scenario_id == id]

scenario_choices <- function(bundle, sp) {
  x <- bundle$catalogue[role == "scenario" & starting_point == sp & status == "ok"][order(sort_order)]
  split(stats::setNames(x$scenario_id, x$label), x$group)[unique(x$group)]
}

location_choices <- function(bundle, ids = NULL) {
  l <- bundle$defs[type == "location"][order(sort_order)]
  if (!is.null(ids)) l <- l[id %in% ids]
  stats::setNames(l$id, l$label)
}

measure_choices <- function(bundle) {
  m <- bundle$defs[type == "measure"][order(sort_order)]
  stats::setNames(m$id, m$label)
}

measure_views <- function(bundle, m) strsplit(bundle$defs[type == "measure" & id == m, views], "|", fixed = TRUE)[[1]]
