# Custom results (design plan sections 4.4 and 6.3).
# Form -> specification -> sh_validate_spec() -> hash. A catalogue hit shows the
# saved results (no run). Otherwise Run starts sh_run_custom() from the
# vendored core in a background R process (callr), with per-country progress,
# Cancel, one run per session, an instance-wide concurrency cap with a queue,
# a timeout, and a per-process LRU cache keyed by hash, geography and the hash
# of the custom input values that apply (Inputs tab; this session only).
# With custom input values the run recalculates the affected inputs and
# re-projects the comparator where they change it; a catalogue match is then
# never used, because saved results assume the base inputs.

CUSTOM <- new.env()
CUSTOM$active <- character(0)      # session tokens holding a run slot
CUSTOM$queue <- character(0)       # session tokens waiting for a slot
CUSTOM$cache <- list()             # key -> result (LRU, newest last)
CUSTOM$runs_started <- 0L          # test hook: background runs started in this process
CUSTOM_CACHE_MAX <- 20L

custom_limits <- function(bundle) {
  lim <- bundle$manifest$settings$custom_limits
  list(max_concurrent = as.integer(lim$max_concurrent %||% 2L), timeout = as.numeric(lim$timeout_secs %||% 600),
       secs_per_country = as.numeric(bundle$manifest$validation$verify_app_bundle$single_country_secs$IND %||% 6))
}

# Locked inputs and reference runs, loaded once per process, read-only.
model_inputs <- function(bundle) {
  if (is.null(CUSTOM$L)) {
    CUSTOM$L <- readRDS(file.path(bundle$dir, "model", "locked_inputs.rds"))
    CUSTOM$R <- readRDS(file.path(bundle$dir, "model", "reference_runs.rds"))
  }
  list(L = CUSTOM$L, R = CUSTOM$R)
}

cache_get <- function(key) {
  x <- CUSTOM$cache[[key]]
  if (!is.null(x)) { CUSTOM$cache[[key]] <- NULL; CUSTOM$cache[[key]] <- x }
  x
}
cache_put <- function(key, x) {
  CUSTOM$cache[[key]] <- NULL; CUSTOM$cache[[key]] <- x
  if (length(CUSTOM$cache) > CUSTOM_CACHE_MAX) CUSTOM$cache <- CUSTOM$cache[-seq_len(length(CUSTOM$cache) - CUSTOM_CACHE_MAX)]
}

# Runs in the background process: only the vendored core is used. `overrides`
# (input_id, value) are the custom input values of the calling session; the
# locked inputs on disk are only read.
run_custom_bg <- function(dir, spec_json, progress_file, overrides = NULL) {
  suppressWarnings(suppressMessages(library(data.table)))
  for (f in sort(list.files(file.path(dir, "model", "R"), pattern = "\\.R$", full.names = TRUE))) source(f)
  L <- readRDS(file.path(dir, "model", "locked_inputs.rds")); R <- readRDS(file.path(dir, "model", "reference_runs.rds"))
  spec <- sh_spec_from_json(spec_json)
  writeLines(sprintf("0 %d -", length(spec$geography)), progress_file)
  prog <- function(k, n, i) writeLines(sprintf("%d %d %s", k, n, i), progress_file)
  inp <- file.path(dir, "data", "inputs.rds")
  if (!file.exists(inp)) {
    out <- sh_run_configuration(L, R, spec, progress = prog)
    out$policy <- sh_policy_applicability(spec, L$policy_status)
    return(out)
  }
  sh_run_custom(L, R, spec, readRDS(inp), overrides, progress = prog)
}

custom_ui <- function(id, bundle) {
  ns <- NS(id)
  if (!isTRUE(bundle$custom_available))
    return(div(class = "container py-4", div(class = "alert alert-secondary", role = "status",
               reason_text(bundle$defs, "custom_unavailable"))))
  ctry <- location_choices(bundle, bundle$core$SH_COUNTRY_IDS)
  yrs <- 2026:2035
  layout_columns(col_widths = breakpoints(sm = 12, lg = c(4, 8)),
    card(class = "custom-form", card_header("Configuration"), card_body(
      radioButtons(ns("geo_mode"), "Location", choices = c("One country" = "country", "Region (10 countries)" = "region"), selected = "country"),
      conditionalPanel("input.geo_mode == 'country'", ns = ns, selectInput(ns("country"), NULL, choices = ctry, selected = "IND")),
      p(class = "small text-secondary mb-2", "Starting point: Future milestones (fixed). ",
        tooltip(span(class = "info", tabindex = "0", "ⓘ"), "Scale-up from December 2025 coverage and policies (Estimation 2). Programme progress is not customisable.")),
      h3(class = "form-section", "Clinical care"),
      div(class = "d-flex gap-3", checkboxInput(ns("htn"), "Hypertension", TRUE), checkboxInput(ns("dm"), "Diabetes", TRUE)),
      radioButtons(ns("basis"), "Target basis", inline = TRUE, choices = c("National" = "national_2030", "Regional" = "regional_2030")),
      selectInput(ns("achievement"), "Achievement of planned improvement", choices = stats::setNames(seq(0.1, 1.5, 0.1), paste0(seq(10, 150, 10), "%")), selected = 1),
      div(class = "d-flex gap-2", selectInput(ns("clin_start"), "Scale-up start", choices = yrs, selected = 2026, width = "50%"),
          selectInput(ns("clin_target"), "target", choices = 2026:2045, selected = 2030, width = "50%")),
      h3(class = "form-section", "Public health (full policy)"),
      div(class = "d-flex flex-wrap gap-3", checkboxInput(ns("mpower"), "MPOWER", TRUE), checkboxInput(ns("shake"), "SHAKE", TRUE),
          checkboxInput(ns("replace"), "REPLACE", TRUE)),
      div(class = "d-flex gap-2", selectInput(ns("ph_start"), "Scale-up start", choices = yrs, selected = 2026, width = "50%"),
          selectInput(ns("ph_target"), "target", choices = 2026:2045, selected = 2030, width = "50%")),
      if (!is.null(bundle$inputs)) tagList(h3(class = "form-section", "Model inputs"), uiOutput(ns("inputs_note"))),
      div(class = "d-flex flex-wrap gap-2 align-items-start",
          actionButton(ns("reset"), "Reset to default", class = "btn-sm btn-outline-secondary"),
          fileInput(ns("load_json"), NULL, accept = ".json", buttonLabel = "Load JSON…", placeholder = "configuration file", width = "100%"))
    )),
    div(
      div(class = "custom-status sticky-top", uiOutput(ns("status"))),
      uiOutput(ns("stale")),
      uiOutput(ns("controls")),
      conditionalPanel("output.has_result", ns = ns, results_card_ui(ns("card")),
        div(class = "d-flex gap-2 mt-2", downloadButton(ns("dl_json"), "Configuration JSON", class = "btn-sm btn-outline-primary")))
    )
  )
}

custom_server <- function(id, bundle, prefill = reactive(NULL), inputs = NULL, on_edit_inputs = NULL) {
  moduleServer(id, function(input, output, session) {
    if (!isTRUE(bundle$custom_available)) return(invisible(NULL))
    ns <- session$ns; core <- bundle$core; defs <- bundle$defs
    has_inputs <- !is.null(bundle$inputs)
    overrides <- if (!is.null(inputs)) inputs$overrides else reactive(list())
    lim <- custom_limits(bundle)
    token <- session$token
    job <- reactiveValues(status = "idle", proc = NULL, started = NULL, progress = c(0, 0), key = NULL, spec = NULL, error = NULL,
                          progress_file = NULL)
    shown <- reactiveVal(NULL)      # the results state currently displayed

    # --- form <-> specification ----------------------------------------------
    observeEvent(input$clin_start, {
      s <- as.integer(input$clin_start); t <- max(as.integer(input$clin_target %||% s), s)
      updateSelectInput(session, "clin_target", choices = s:2045, selected = t)
    })
    observeEvent(input$ph_start, {
      s <- as.integer(input$ph_start); t <- max(as.integer(input$ph_target %||% s), s)
      updateSelectInput(session, "ph_target", choices = s:2045, selected = t)
    })
    set_form <- function(sp, geo = NULL) {
      cl <- sp$clinical; ph <- sp$public_health
      updateCheckboxInput(session, "htn", value = isTRUE(cl$htn)); updateCheckboxInput(session, "dm", value = isTRUE(cl$dm))
      if (!is.null(cl)) {
        updateRadioButtons(session, "basis", selected = cl$target_basis)
        updateSelectInput(session, "achievement", selected = format(round(cl$achievement, 1)))
        updateSelectInput(session, "clin_start", selected = cl$start_year)
        updateSelectInput(session, "clin_target", choices = cl$start_year:2045, selected = cl$target_year)
      }
      for (k in c("mpower", "shake", "replace")) updateCheckboxInput(session, k, value = isTRUE(ph[[k]]))
      if (!is.null(ph)) {
        updateSelectInput(session, "ph_start", selected = ph$start_year)
        updateSelectInput(session, "ph_target", choices = ph$start_year:2045, selected = ph$target_year)
      }
      if (!is.null(geo)) {
        if (length(geo) == 1L) { updateRadioButtons(session, "geo_mode", selected = "country"); updateSelectInput(session, "country", selected = geo) }
        else updateRadioButtons(session, "geo_mode", selected = "region")
      }
    }
    observeEvent(input$reset, set_form(core$sh_spec_default("future_milestones")))
    observeEvent(prefill(), {
      pf <- prefill(); req(pf)
      sp <- core$sh_spec_from_row(cat_row(bundle, pf$scenario_id))
      set_form(sp, if (identical(pf$location, core$SH_REGION_ID)) core$SH_COUNTRY_IDS else pf$location)
    })
    observeEvent(input$load_json, {
      sp <- tryCatch(core$sh_spec_from_json(paste(readLines(input$load_json$datapath, warn = FALSE), collapse = "")), error = function(e) NULL)
      if (is.null(sp) || !identical(sp$starting_point, "future_milestones")) {
        showNotification("This file is not a Future-milestones configuration from this tool.", type = "error"); return()
      }
      set_form(sp, sp$geography)
      if (!is.null(sp$custom_inputs) && !is.null(inputs) && has_inputs) {
        inputs$set(sp$custom_inputs)
        n <- length(isolate(inputs$overrides()))
        showNotification(sprintf("Loaded %d custom input value%s (see the Inputs tab).", n, if (n == 1) "" else "s"), type = "message")
      }
    })

    spec <- reactive({
      geo <- if (identical(input$geo_mode, "region")) core$SH_COUNTRY_IDS else input$country
      list(spec_version = 1L, starting_point = "future_milestones",
           clinical = if (isTRUE(input$htn) || isTRUE(input$dm)) list(htn = isTRUE(input$htn), dm = isTRUE(input$dm),
             target_basis = input$basis, achievement = as.numeric(input$achievement),
             start_year = as.integer(input$clin_start), target_year = as.integer(input$clin_target)) else NULL,
           public_health = if (isTRUE(input$mpower) || isTRUE(input$shake) || isTRUE(input$replace)) list(
             mpower = isTRUE(input$mpower), shake = isTRUE(input$shake), replace = isTRUE(input$replace),
             start_year = as.integer(input$ph_start), target_year = as.integer(input$ph_target)) else NULL,
           geography = geo)
    })
    spec_d <- debounce(spec, 250)
    validation <- reactive(core$sh_validate_spec(spec_d(), model_inputs(bundle)$L$anchors))
    hash <- reactive(core$sh_spec_hash(spec_d()))
    geo <- reactive(core$sh_spec_normalise(spec_d())$geography)
    # custom input values that apply to this geography, their hash and validity
    rel <- reactive(if (has_inputs) core$sh_inputs_relevant(bundle$inputs, overrides(), geo())
                    else data.table::data.table(input_id = character(), value = numeric()))
    ihash <- reactive(if (nrow(rel())) core$sh_inputs_hash(bundle$inputs, rel(), geo()) else "")
    ivalid <- reactive(if (nrow(rel())) core$sh_validate_inputs(bundle$inputs, rel())
                       else list(ok = TRUE, errors = data.table::data.table(input_id = character(), message = character())))
    key <- reactive(paste(hash(), paste(geo(), collapse = "-"), ihash(), sep = "|"))
    match_row <- reactive({
      if (nrow(rel())) return(NULL)          # saved results assume the base inputs
      m <- bundle$catalogue[role == "scenario" & status == "ok" & spec_hash == hash()]
      if (nrow(m)) m[1] else NULL
    })
    # comparator re-projections a run needs (for the time estimate)
    n_comparator <- function(r, g) {
      if (is.null(r) || !nrow(r)) return(0L)
      x <- bundle$inputs[match(r$input_id, input_id)]
      if (any(x$kind == "clin_param" & x$model_key %in% c("W_DM", "LAG_L"))) return(length(g))
      length(intersect(g, x[kind == "prevalence" | (kind == "anchor_count" & anchor %in% c("pre", "ach")), location_id]))
    }

    # --- results state --------------------------------------------------------
    make_state <- function(sp, rows, coverage, policy, run_type, matched = NULL, run_at = NULL, ov = NULL, run_inputs = NULL) {
      nn <- core$sh_spec_normalise(sp)
      locs <- if (setequal(nn$geography, core$SH_COUNTRY_IDS)) c(core$SH_REGION_ID, core$SH_COUNTRY_IDS) else nn$geography
      cmp <- bundle$catalogue[role == "scenario" & starting_point == "future_milestones" & compare_default & status == "ok"]
      cmp_rows <- lapply(cmp$scenario_id, function(id) bundle$results[.(id)][location_id %in% locs])
      ch <- inputs_changed_table(bundle, ov, nn$geography)
      ih <- if (nrow(ch)) core$sh_inputs_hash(bundle$inputs, ov, nn$geography) else ""
      lab <- if (!is.null(matched)) matched$label else custom_label(sp, nrow(ch))
      list(key = paste(core$sh_spec_hash(sp), paste(nn$geography, collapse = "-"), ih, sep = "|"),
           inputs = list(n = nrow(ch), changed = ch, hash = ih, comparator_recomputed = run_inputs$comparator_recomputed %||% character(0),
                         text = inputs_changed_text(ch)),
           label = lab, comparator_label = defs[type == "comparator" & id == "FM_COMPARATOR", label],
           starting_point = "future_milestones", impl = core$sh_spec_impl_years(sp), run_type = run_type,
           matched = !is.null(matched), scenario_id = if (!is.null(matched)) matched$scenario_id else NA_character_,
           spec_hash = core$sh_spec_hash(sp), spec_json = core$sh_spec_to_json(sp), run_at = run_at,
           rows = rows[location_id %in% locs], coverage = coverage[location_id %in% locs], policy = policy,
           locations = locs, target_year = nn$spec$clinical$target_year %||% 2025L,
           compare = data.table::data.table(cid = c(paste(core$sh_spec_hash(sp), paste(nn$geography, collapse = "-"), sep = "|"), cmp$scenario_id),
                                            label = c(if (!is.null(matched)) matched$short_label else if (nrow(ch)) "This configuration (custom inputs)" else "This configuration", cmp$short_label),
                                            rows = c(list(rows[location_id %in% locs]), cmp_rows)))
    }
    custom_label <- function(sp, n_inputs = 0L) {
      cl <- sp$clinical; ph <- sp$public_health
      a <- if (!is.null(cl)) sprintf("%s, %s targets%s, %d–%d", paste(c(if (cl$htn) "HTN", if (cl$dm) "DM"), collapse = " + "),
                                     if (cl$target_basis == "regional_2030") "regional" else "national",
                                     if (abs(cl$achievement - 1) > 1e-9) sprintf(" at %d%%", round(100 * cl$achievement)) else "",
                                     cl$start_year, cl$target_year)
      b <- if (!is.null(ph)) sprintf("%s, %d–%d", paste(c(if (ph$mpower) "MPOWER", if (ph$shake) "SHAKE", if (ph$replace) "REPLACE"), collapse = " + "),
                                     ph$start_year, ph$target_year)
      paste0("Custom: ", paste(c(a, b), collapse = "; "),
             if (n_inputs > 0) sprintf(" · %d custom input value%s", n_inputs, if (n_inputs == 1) "" else "s") else "")
    }

    # Exact match or cache hit: show at once, nothing runs.
    observeEvent(list(key(), validation()$ok), {
      req(validation()$ok)
      sp <- spec_d(); m <- match_row()
      if (!is.null(m)) {
        id <- m$scenario_id
        shown(make_state(sp, bundle$results[.(id)], bundle$coverage[scenario_id == id], bundle$policy[scenario_id == id], "precomputed", matched = m))
      } else {
        hit <- cache_get(key())
        if (!is.null(hit)) shown(hit)
      }
    })

    # --- run lifecycle --------------------------------------------------------
    start_job <- function() {
      sp <- job$spec
      pf <- tempfile("seahearts_progress_", fileext = ".txt")
      job$progress_file <- pf
      CUSTOM$runs_started <- CUSTOM$runs_started + 1L
      ov <- job$overrides
      job$proc <- callr::r_bg(run_custom_bg, args = list(dir = bundle$dir, spec_json = core$sh_spec_to_json(sp), progress_file = pf,
                                                         overrides = if (!is.null(ov) && nrow(ov)) as.data.frame(ov) else NULL),
                              supervise = TRUE, package = FALSE)
      g <- core$sh_spec_normalise(sp)$geography
      job$started <- Sys.time(); job$status <- "running"; job$progress <- c(0, length(g) + n_comparator(ov, g))
    }
    release <- function() {
      CUSTOM$active <- setdiff(CUSTOM$active, token); CUSTOM$queue <- setdiff(CUSTOM$queue, token)
      if (!is.null(job$proc) && job$proc$is_alive()) job$proc$kill()
      job$proc <- NULL
      if (!is.null(job$progress_file)) unlink(job$progress_file)
    }
    observeEvent(input$run, {
      req(validation()$ok, ivalid()$ok, is.null(match_row()), !job$status %in% c("running", "queued"))
      job$spec <- spec_d(); job$key <- key(); job$error <- NULL; job$overrides <- rel()
      if (length(CUSTOM$active) < lim$max_concurrent) { CUSTOM$active <- c(CUSTOM$active, token); start_job() }
      else { CUSTOM$queue <- c(CUSTOM$queue, token); job$status <- "queued" }
    })
    observeEvent(input$cancel, { release(); job$status <- "cancelled" })
    session$onSessionEnded(function() isolate(release()))

    observe({
      st <- job$status
      if (!st %in% c("running", "queued")) return()
      invalidateLater(500)
      if (st == "queued") {
        if (length(CUSTOM$active) < lim$max_concurrent && identical(CUSTOM$queue[1], token)) {
          CUSTOM$queue <- CUSTOM$queue[-1]; CUSTOM$active <- c(CUSTOM$active, token); start_job()
        }
        return()
      }
      p <- job$proc
      pr <- if (file.exists(job$progress_file))
        tryCatch(suppressWarnings(strsplit(readLines(job$progress_file, warn = FALSE)[1], " ")[[1]]), error = function(e) NULL)
      if (length(pr) >= 2) job$progress <- as.numeric(pr[1:2])
      if (as.numeric(difftime(Sys.time(), job$started, units = "secs")) > lim$timeout) {
        release(); job$status <- "failed"; job$error <- sprintf("The run took longer than %d minutes and was stopped.", round(lim$timeout / 60)); return()
      }
      if (p$is_alive()) return()
      out <- tryCatch(p$get_result(), error = function(e) e)
      CUSTOM$active <- setdiff(CUSTOM$active, token); job$proc <- NULL; unlink(job$progress_file)
      if (inherits(out, "error")) {
        job$status <- "failed"; job$error <- conditionMessage(if (!is.null(out$parent)) out$parent else out); return()
      }
      sp <- job$spec
      pol <- out$policy %||% core$sh_policy_applicability(sp, model_inputs(bundle)$L$policy_status)
      stt <- make_state(sp, out$results, out$coverage, pol, "custom", run_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                        ov = job$overrides, run_inputs = out$inputs)
      cache_put(job$key, stt)
      shown(stt); job$status <- "done"
    })

    # --- status line ----------------------------------------------------------
    output$status <- renderUI({
      v <- validation(); m <- match_row(); st <- job$status
      warn <- if (length(v$warnings)) div(class = "alert alert-warning py-1 px-2 mb-0 mt-2 small", role = "status",
                                          tags$strong("⚠ Capped targets: "), paste(v$warnings, collapse = " "))
      iv <- ivalid()
      body <- if (!v$ok) {
        div(class = "status-line text-danger", role = "alert", "✖ ", if (any(grepl("at least one", v$errors))) "Select at least one intervention." else paste(v$errors, collapse = " "))
      } else if (!iv$ok && !st %in% c("running", "queued")) {
        n_e <- length(unique(iv$errors$input_id))
        div(class = "status-line text-danger d-flex align-items-center gap-2", role = "alert",
            sprintf("✖ %d custom input value%s must be fixed before a run.", n_e, if (n_e == 1) "" else "s"),
            actionLink(ns("edit_inputs2"), "Fix on the Inputs tab ▸", class = "ms-auto"))
      } else if (st == "running") {
        invalidateLater(1000)
        el <- as.numeric(difftime(Sys.time(), job$started, units = "secs")); k <- job$progress[1]; n <- job$progress[2]
        rem <- if (k > 0) el / k * (n - k) else n * lim$secs_per_country
        div(class = "status-line d-flex align-items-center gap-2", role = "status", `aria-live` = "polite",
            span(class = "spinner-border spinner-border-sm text-primary", `aria-hidden` = "true"),
            sprintf("◐ Running: projection %d of %d · %s · about %s left", min(k + 1, n), n, fmt_secs(el), fmt_secs(rem)),
            actionButton(ns("cancel"), "Cancel", class = "btn-sm btn-outline-danger ms-auto"))
      } else if (st == "queued") {
        div(class = "status-line", role = "status", sprintf("◔ Waiting for a free slot: position %d in the queue.", match(token, CUSTOM$queue)),
            actionButton(ns("cancel"), "Cancel", class = "btn-sm btn-outline-danger ms-2"))
      } else if (!is.null(m)) {
        div(class = "status-line text-primary", role = "status", sprintf("● Matches precomputed scenario: “%s”", m$label))
      } else if (!is.null(cache_get(key()))) {
        div(class = "status-line", role = "status", "● Custom configuration (computed in this session)")
      } else {
        n <- length(geo()) + n_comparator(rel(), geo())
        div(class = "status-line d-flex align-items-center gap-2", role = "status",
            sprintf("○ Not precomputed%s · estimated %s", if (nrow(rel())) " (custom inputs)" else "", fmt_secs(n * lim$secs_per_country)),
            actionButton(ns("run"), "▶ Run custom scenario", class = "btn-sm btn-primary ms-auto"))
      }
      err <- if (st == "failed") div(class = "alert alert-danger py-1 px-2 mt-2 mb-0 small", role = "alert", "Run failed: ", job$error, " The configuration is kept; no partial results are shown.")
             else if (st == "cancelled") div(class = "small text-secondary mt-1", "Run cancelled.")
      div(class = "card card-body py-2", body, warn, err)
    })
    outdated <- reactive({ s <- shown(); !is.null(s) && !identical(s$key, key()) })
    output$stale <- renderUI({
      if (!outdated()) return(NULL)
      div(class = "alert alert-warning py-1 px-2 small", role = "status",
          tags$strong("⚠ Outdated. "), "Results shown are for the previous configuration or input values.",
          if (is.null(match_row()) && isTRUE(validation()$ok)) " Select ▶ Run custom scenario to update them.")
    })
    # inputs summary in the configuration card
    if (has_inputs) output$inputs_note <- renderUI({
      r <- rel(); n_all <- length(overrides())
      ch <- inputs_changed_table(bundle, r, geo())
      other <- n_all - nrow(ch)
      tagList(
        p(class = "small mb-1", if (!nrow(ch)) "Base estimates from the input workbooks."
          else tagList(span(class = "badge text-bg-primary me-1", sprintf("%d custom value%s", nrow(ch), if (nrow(ch) == 1) "" else "s")),
                       "apply to this location.")),
        if (nrow(ch)) tags$ul(class = "small mb-1 ps-3", lapply(utils::head(seq_len(nrow(ch)), 4), function(i)
          tags$li(sprintf("%s – %s: %s (base %s)", ch$location[i], ch$label[i], ch$custom[i], ch$base[i])))),
        if (nrow(ch) > 4) p(class = "small text-secondary mb-1", sprintf("and %d more", nrow(ch) - 4)),
        if (other > 0) p(class = "small text-secondary mb-1", sprintf("%d value%s set for other countries %s not apply here.", other, if (other == 1) "" else "s", if (other == 1) "does" else "do")),
        actionLink(ns("edit_inputs"), "Review or edit inputs ▸", class = "small"))
    })
    if (is.function(on_edit_inputs)) {
      observeEvent(input$edit_inputs, on_edit_inputs())
      observeEvent(input$edit_inputs2, on_edit_inputs())
    }
    output$has_result <- reactive(!is.null(shown()))
    outputOptions(output, "has_result", suspendWhenHidden = FALSE)

    # --- results card ---------------------------------------------------------
    prev_locs <- NULL                # keep the chosen location only while the geography is unchanged
    output$controls <- renderUI({
      s <- shown(); req(s)
      w0 <- isolate(input$window) %||% c(2026L, 2050L)
      sel <- isolate(input$loc)
      if (is.null(sel) || !identical(prev_locs, s$locations)) sel <- s$locations[1]
      prev_locs <<- s$locations
      layout_columns(col_widths = breakpoints(sm = 12, md = c(4, 4, 4)), class = "custom-controls",
        selectInput(ns("loc"), "Location", choices = location_choices(bundle, s$locations), selected = sel),
        selectInput(ns("measure"), "Outcome", choices = measure_choices(bundle), selected = isolate(input$measure) %||% "deaths_averted"),
        sliderInput(ns("window"), "Reporting window", min = 2024, max = 2050, value = w0, step = 1, sep = "", ticks = FALSE))
    })
    st_card <- reactive({ s <- shown(); req(s); s })
    results_card_server("card", bundle, st_card,
                        location = reactive(input$loc %||% st_card()$locations[1]),
                        measure = reactive(input$measure %||% "deaths_averted"),
                        window = reactive(input$window %||% c(2026L, 2050L)), outdated = outdated)
    output$dl_json <- downloadHandler(filename = function() sprintf("seahearts_configuration_%s.json", substr(shown()$spec_hash, 1, 10)),
                                      content = function(file) writeLines(config_json(shown()), file))
  })
}

# Configuration JSON for download: the canonical specification plus, when the
# run used them, the custom input values (model scale) under "custom_inputs".
config_json <- function(s) {
  ch <- s$inputs$changed
  if (is.null(ch) || !nrow(ch)) return(s$spec_json)
  ci <- jsonlite::toJSON(stats::setNames(as.list(ch$value), ch$input_id), auto_unbox = TRUE, digits = I(15))
  sub("}$", paste0(",\"custom_inputs\":", ci, "}"), s$spec_json)
}

fmt_secs <- function(s) if (!is.finite(s)) "–" else if (s < 60) sprintf("%d s", max(1L, as.integer(round(s)))) else sprintf("%d min %02d s", as.integer(s %/% 60), as.integer(round(s %% 60)))
