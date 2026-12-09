# Shared results card (design plan section 6.2), used by Results and Custom
# results: context strip, KPI tiles, five tabs and the CSV download.
# Every number comes from the shared core (bundle$core$sh_window_summary());
# this module filters, labels, formats and draws only.
#
# state(): list(key, label, comparator_label, starting_point, impl, run_type,
#               spec_hash, spec_json, run_at, rows, coverage, policy,
#               locations, scenario_id, compare = data.table(cid, label, rows),
#               inputs = list(n, changed, hash, comparator_recomputed, text))
#               (inputs: custom input values used by a custom run; absent or
#               n = 0 means the base estimates from the input workbooks)

results_card_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("context")),
    uiOutput(ns("kpis")),
    navset_card_tab(
      id = ns("tab"), full_screen = TRUE,
      nav_panel("Over time", value = "over_time",
                uiOutput(ns("time_toggle")), uiOutput(ns("time_body"))),
      nav_panel("By cause", value = "by_cause", uiOutput(ns("cause_body"))),
      nav_panel("By country", value = "by_country",
                radioButtons(ns("country_scale"), NULL, inline = TRUE,
                             choices = c("Counts" = "counts", "Crude rate per 100,000 person-years" = "rate")),
                uiOutput(ns("country_body"))),
      nav_panel("Compare", value = "compare", uiOutput(ns("compare_add")), uiOutput(ns("compare_body"))),
      nav_panel("Assumptions", value = "assumptions", uiOutput(ns("assumptions_body"))),
      footer = div(class = "card-foot d-flex flex-wrap justify-content-between align-items-center gap-2",
                   uiOutput(ns("source_line"), inline = TRUE),
                   downloadButton(ns("dl_csv"), "Download CSV", class = "btn-sm btn-outline-primary"))
    )
  )
}

results_card_server <- function(id, bundle, state, location, measure, window, compare_pool = reactive(NULL),
                                on_customise = NULL, outdated = reactive(FALSE)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    core <- bundle$core; defs <- bundle$defs

    ws <- reactive({
      s <- state(); req(s, nrow(s$rows) > 0)
      core$sh_window_summary(s$rows, bundle$population, window())
    })
    loc <- reactive({ s <- state(); l <- location(); if (l %in% s$locations) l else s$locations[1] })
    is_q40 <- reactive(measure() == "q40q30")
    all_countries <- reactive(all(core$SH_COUNTRY_IDS %in% state()$locations))
    unavailable <- function(code) div(class = "unavailable", role = "note",
      tags$p(class = "mb-1", icon_text("ⓘ", reason_text(defs, code))), tags$small(class = "text-muted", paste("Reason code:", code)))

    # --- context strip --------------------------------------------------------
    output$context <- renderUI({
      s <- state(); w <- window()
      impl <- if (!anyNA(s$impl)) sprintf(" (scale-up %s)", fmt_years(s$impl)) else ""
      cust <- if (is.function(on_customise) && identical(s$run_type, "precomputed") && identical(s$starting_point, "future_milestones"))
        actionLink(ns("customise"), "Customise ▸", class = "ms-2") else NULL
      badge <- if (identical(s$run_type, "custom")) span(class = "badge text-bg-warning ms-2", "Custom configuration (not reviewed by WHO)")
               else if (isTRUE(s$matched)) span(class = "badge text-bg-primary ms-2", paste("Precomputed scenario:", s$label)) else NULL
      old <- if (isTRUE(outdated())) span(class = "badge text-bg-secondary ms-2", "Outdated") else NULL
      ni <- s$inputs$n %||% 0L
      inp <- if (identical(s$run_type, "custom") || ni > 0)
        p(class = "mb-0 mt-1 small context-inputs",
          tags$strong("Inputs: "), if (ni > 0) sprintf("%d custom value%s – %s", ni, if (ni == 1) "" else "s", s$inputs$text)
                                   else "base estimates from the input workbooks",
          if (length(s$inputs$comparator_recomputed))
            sprintf(" · comparator re-projected with these inputs for %s", paste(s$inputs$comparator_recomputed, collapse = ", ")))
      div(class = paste("context-strip", if (isTRUE(outdated())) "is-outdated"),
          h2(class = "h5 mb-1", s$label, badge, old),
          p(class = "mb-0 text-secondary",
            sprintf("vs %s · %s · reporting window %s%s", s$comparator_label, location_label(defs, loc()), fmt_years(w), impl), cust),
          inp)
    })
    if (is.function(on_customise)) observeEvent(input$customise, on_customise(state()$scenario_id))

    # --- KPI tiles ------------------------------------------------------------
    output$kpis <- renderUI({
      x <- ws(); l <- loc(); w <- window()
      tot <- x$totals[location_id == l & cause == "all"]
      val <- function(m) tot[measure == m, total]
      q <- x$q40q30[location_id == l]
      tile <- function(title, value, sub, tip) div(class = "kpi-tile",
        div(class = "kpi-title", title, tooltip(span(class = "info", tabindex = "0", "ⓘ"), tip)),
        div(class = "kpi-value", value), div(class = "kpi-sub", sub))
      mtip <- function(m) defs[type == "measure" & id == m, description]
      layout_column_wrap(width = "190px", fill = FALSE, class = "kpi-row",
        tile("Deaths averted", fmt_count_signed(val("deaths_averted")), fmt_years(w), mtip("deaths_averted")),
        tile("DALYs averted", fmt_count_signed(val("dalys_averted")), "YLD provisional", mtip("dalys_averted")),
        tile("New cases averted", fmt_count_signed(val("cases_averted")), fmt_years(w), mtip("cases_averted")),
        tile(sprintf("NCD 40q30 in %d", w[2]), fmt_q40_kpi(q$abs_reduction_pp),
             sprintf("%s → %s (comparator → scenario)", fmt_pct(q$comp), fmt_pct(q$scen)), mtip("q40q30")))
    })

    # --- Over time ------------------------------------------------------------
    output$time_toggle <- renderUI({
      if (is_q40()) return(NULL)
      radioButtons(ns("time_mode"), NULL, inline = TRUE, selected = isolate(input$time_mode) %||% "annual",
                   choices = c("Annual" = "annual", "Cumulative from window start" = "cumulative"))
    })
    output$time_body <- renderUI({
      x <- ws(); l <- loc(); s <- state()
      if (is_q40()) {
        cp <- x$series[location_id == l & measure == "q40q30_comp"]; sc <- x$series[location_id == l & measure == "q40q30_scen"]
        q <- x$q40q30[location_id == l]
        return(tagList(plot_q40_levels(cp, sc, window(), s$impl),
          p(class = "chart-summary", sprintf("Modelled-NCD 40q30 in %s: comparator %s, scenario %s in %d (%s).",
            location_label(defs, l), fmt_pct(q$comp), fmt_pct(q$scen), window()[2], fmt_q40_change(q$abs_reduction_pp)))))
      }
      m <- measure(); mode <- input$time_mode %||% "annual"
      se <- x$series[location_id == l & measure == m & cause == "all"]
      tot <- x$totals[location_id == l & measure == m & cause == "all", total]
      tagList(plot_over_time(se, window(), s$impl, unit_label(m), mode, unit_label(m)),
              p(class = "chart-summary", sprintf("%s each year in %s, %s; %s in total over the window. Shaded: scale-up years.",
                measure_label(defs, m), location_label(defs, l), fmt_years(window()), fmt_count_signed(tot))))
    })

    # --- By cause -------------------------------------------------------------
    output$cause_body <- renderUI({
      if (is_q40()) return(unavailable("q40q30_not_by_cause"))
      x <- ws(); l <- loc(); m <- measure()
      t <- x$totals[location_id == l & measure == m & cause != "all"]
      zero <- t[total == 0, cause]; t <- t[total != 0]
      note <- if (length(zero)) p(class = "small text-secondary", sprintf("No modelled pathway in this configuration: %s.",
                                                                       paste(cause_label(defs, zero), collapse = "; "))) else NULL
      if (!nrow(t)) return(tagList(p("No modelled pathway for this outcome in this configuration."), note))
      tagList(plot_bars(cause_label(defs, t$cause), t$total, paste(measure_label(defs, m), fmt_years(window()))),
              p(class = "chart-summary", sprintf("%s by cause in %s over %s; largest: %s.", measure_label(defs, m),
                location_label(defs, l), fmt_years(window()), cause_label(defs, t$cause[which.max(t$total)]))), note)
    })

    # --- By country -----------------------------------------------------------
    output$country_body <- renderUI({
      if (!all_countries()) return(unavailable("single_country_run"))
      x <- ws(); m <- measure(); l <- loc()
      hl <- if (l != core$SH_REGION_ID) location_label(defs, l) else NULL
      if (is_q40()) {
        q <- x$q40q30
        cq <- q[location_id != core$SH_REGION_ID]; rq <- q[location_id == core$SH_REGION_ID]
        return(tagList(plot_bars(location_label(defs, cq$location_id), cq$abs_reduction_pp,
                                 sprintf("40q30 reduction in %d (percentage points)", window()[2]), highlight = hl,
                                 ref = rq$abs_reduction_pp, ref_label = "Region",
                                 text = vapply(cq$abs_reduction_pp, fmt_q40_change, "")),
                       p(class = "chart-summary", sprintf("Reduction in modelled-NCD 40q30 in %d by country; region: %s.",
                         window()[2], fmt_q40_change(rq$abs_reduction_pp)))))
      }
      t <- x$totals[measure == m & cause == "all"]
      ct <- t[location_id != core$SH_REGION_ID]; rt <- t[location_id == core$SH_REGION_ID]
      rate <- identical(input$country_scale, "rate")
      v <- if (rate) ct$rate_per_100k else ct$total
      tagList(
        plot_bars(location_label(defs, ct$location_id), v, paste(unit_label(m, rate), fmt_years(window())), highlight = hl,
                  ref = if (rate) rt$rate_per_100k else NULL, ref_label = sprintf("Region %s", fmt_rate(rt$rate_per_100k)),
                  text = if (rate) fmt_rate(v) else NULL),
        if (rate) p(class = "small text-secondary", reason_text(defs, "crude_rate_note")),
        p(class = "chart-summary", sprintf("%s by country over %s%s.", measure_label(defs, m), fmt_years(window()),
                                           if (rate) ", crude rate per 100,000 person-years" else "")))
    })

    # --- Compare --------------------------------------------------------------
    pool <- reactive(compare_pool())
    output$compare_add <- renderUI({
      pl <- pool(); if (is.null(pl) || !nrow(pl$choices)) return(NULL)
      selectizeInput(ns("compare_extra"), "+ Add scenario", multiple = TRUE, width = "100%",
                     choices = stats::setNames(pl$choices$scenario_id, pl$choices$label),
                     options = list(placeholder = "Add precomputed scenarios from the same starting point"))
    })
    output$compare_body <- renderUI({
      s <- state(); l <- loc(); m <- measure(); pl <- pool()
      sets <- s$compare
      if (!is.null(pl) && length(input$compare_extra)) {
        extra <- pl$choices[scenario_id %in% input$compare_extra & !scenario_id %in% sets$cid]
        if (nrow(extra)) sets <- rbind(sets, data.table::data.table(cid = extra$scenario_id, label = extra$short_label,
                                                                     rows = lapply(extra$scenario_id, pl$rows)), fill = TRUE)
      }
      if (is.null(sets) || !nrow(sets)) return(p("Nothing to compare."))
      if (!l %in% s$locations) return(unavailable("single_country_run"))
      vals <- vapply(seq_len(nrow(sets)), function(i) {
        w <- core$sh_window_summary(sets$rows[[i]], bundle$population, window())
        if (is_q40()) w$q40q30[location_id == l, abs_reduction_pp] %||% NA_real_
        else w$totals[location_id == l & measure == m & cause == "all", total] %||% NA_real_
      }, numeric(1))
      lab <- if (is_q40()) sprintf("40q30 reduction in %d (percentage points)", window()[2]) else paste(unit_label(m), fmt_years(window()))
      note <- if (isTRUE(pl$combined_invalid)) p(class = "small text-warning-emphasis", reason_text(defs, "combined_invalid")) else NULL
      inote <- if ((s$inputs$n %||% 0L) > 0)
        p(class = "small text-secondary", "Precomputed scenarios use the base inputs; this configuration uses your custom input values, and its comparator may differ.")
      tagList(plot_bars(sets$label, vals, lab, highlight = sets$label[sets$cid == s$key],
                        text = if (is_q40()) vapply(vals, fmt_q40_change, "") else NULL),
              p(class = "small text-secondary", "Each bar is a separate joint projection against the same comparator. Bars are not additive."),
              inote, note)
    })

    # --- Assumptions ----------------------------------------------------------
    output$assumptions_body <- renderUI({
      s <- state(); l <- loc()
      cv <- s$coverage[location_id == l]
      ty <- s$target_year %||% 2025L
      clin <- NULL
      if (!is.null(cv) && nrow(cv)) {
        at <- cv[year == ty]
        tb <- data.table::dcast(at, condition + cascade_stage ~ series, value.var = c("people", "rate", "eligible", "status", "capped"))
        tb <- tb[order(condition != "HTN", cascade_stage)]
        status_lab <- c(reported = "Reported", mock_imputed_backcast = "Imputed (mock)", mock_imputed_ratio = "Imputed (mock)",
                        mock_methodological_allocation = "Regional allocation (mock)", aggregate = "Aggregate",
                        custom_input = "Custom input")
        rows <- lapply(seq_len(nrow(tb)), function(i) { r <- tb[i]; tags$tr(
          tags$td(r$condition), tags$td(r$cascade_stage),
          tags$td(sprintf("%s · %s", fmt_count(r$people_comparator), fmt_pct(r$rate_comparator))),
          tags$td(sprintf("%s · %s", fmt_count(r$people_scenario), fmt_pct(r$rate_scenario))),
          tags$td(fmt_count(r$eligible_scenario)), tags$td(unname(status_lab[r$status_scenario]) %||% r$status_scenario),
          tags$td(if (isTRUE(r$capped_scenario)) span(class = "badge text-bg-warning", "⚠ capped") else "–")) })
        clin <- tagList(
          h3(class = "h6 mt-2", sprintf("Clinical coverage, %s (%d)", location_label(defs, l), ty)),
          tags$div(class = "table-responsive", tags$table(class = "table table-sm align-middle",
            tags$thead(tags$tr(tags$th("Condition"), tags$th("Stage"), tags$th("Comparator (people · % of eligible)"),
                               tags$th(sprintf("Scenario, %d (people · %%)", ty)), tags$th(sprintf("Eligible population, %d", ty)),
                               tags$th("Status"), tags$th("Capped"))),
            tags$tbody(rows))),
          plot_coverage(cv[year >= window()[1] & year <= window()[2]], window(), s$impl),
          p(class = "small text-secondary", "HTN effects use control only; HTN management is shown for context. DM uses management and control through the glycaemic cascade."))
      }
      pol <- s$policy
      ph <- NULL
      if (!is.null(pol) && nrow(pol)) {
        st_lab <- c(implemented_by_scenario = "✔ Implemented by this scenario", already_achieved = "● Already achieved (December 2025)",
                    held_at_baseline = "○ Held at baseline: package not in this scenario", not_modelled_context = "– Not modelled (context indicator)")
        st_short <- c(implemented_by_scenario = "✔ Scenario", already_achieved = "● Achieved", held_at_baseline = "○ Baseline",
                      not_modelled_context = "– Context")
        cols <- if (l == core$SH_REGION_ID) c(core$SH_COUNTRY_IDS, core$SH_REGION_ID) else l
        pw <- pol[location_id %in% cols]
        meas <- unique(pw[, .(framework, measure_id, measure_label)])
        fw_order <- c("MPOWER", "SHAKE", "REPLACE")
        meas <- meas[order(match(framework, fw_order), measure_id)]
        cell <- function(mid, lid) { r <- pw[measure_id == mid & location_id == lid]
          if (!nrow(r)) return(tags$td("–"))
          full <- st_lab[[r$scenario_status]]
          txt <- if (lid == core$SH_REGION_ID) sprintf("%s · %d of %d achieved", st_short[[r$scenario_status]], r$achieved_n, r$countries_n)
                 else st_short[[r$scenario_status]]
          tags$td(class = paste("ph", r$scenario_status),
                  title = paste0(full, if (isTRUE(r$introduced_after_oct_2023)) " · introduced after October 2023" else "",
                                 if (identical(r$source_status, "custom_input")) " · policy level from a custom input" else ""),
                  span(`aria-hidden` = "true", txt), span(class = "visually-hidden", full),
                  if (isTRUE(r$introduced_after_oct_2023)) tags$sup("†")) }
        body <- lapply(seq_len(nrow(meas)), function(i) tags$tr(tags$th(scope = "row", class = "fw-normal",
          span(class = "text-secondary small me-1", meas$framework[i]), meas$measure_label[i]),
          lapply(cols, function(lid) cell(meas$measure_id[i], lid))))
        ph <- tagList(h3(class = "h6 mt-4", "Public-health policy applicability (19 measures)"),
          p(class = "small mb-1 ph-legend", lapply(names(st_lab), function(k) span(class = paste("me-3 ph", k), st_lab[[k]]))),
          tags$div(class = "table-responsive ph-matrix", tags$table(class = "table table-sm",
            tags$thead(tags$tr(tags$th("Measure"), lapply(cols, function(lid) tags$th(if (lid == core$SH_REGION_ID) "Region" else lid)))),
            tags$tbody(body))),
          p(class = "small text-secondary", "Blank policy entries in the source are read as “not achieved”. † Introduced after October 2023: part of the reference (December 2025 policies), so no scenario, including Programme progress, is credited with it."))
      }
      ch <- s$inputs$changed
      inp <- if (!is.null(ch) && nrow(ch)) {
        tagList(h3(class = "h6 mt-2", "Custom input values used in this run"),
          tags$div(class = "table-responsive", tags$table(class = "table table-sm align-middle",
            tags$thead(tags$tr(tags$th("Location"), tags$th("Input"), tags$th("Base estimate"), tags$th("Custom value"))),
            tags$tbody(lapply(seq_len(nrow(ch)), function(i) tags$tr(tags$td(ch$location[i]), tags$td(ch$label[i]),
                                                                       tags$td(ch$base[i]), tags$td(tags$strong(ch$custom[i]))))))),
          p(class = "small text-secondary", "All other inputs are the base estimates from the input workbooks.",
            if (length(s$inputs$comparator_recomputed))
              sprintf(" The comparator (December 2025 coverage and policies, held) was re-projected with these values for %s.",
                      paste(location_label(defs, s$inputs$comparator_recomputed), collapse = ", "))
            else " The comparator does not depend on these values and is unchanged."))
      }
      if (is.null(clin) && is.null(ph) && is.null(inp)) return(p("No assumptions to show."))
      tagList(inp, clin, ph)
    })

    # --- footer and download --------------------------------------------------
    output$source_line <- renderUI({
      m <- bundle$manifest
      span(class = "small text-secondary", sprintf("Source: SEAHEARTS model, release %s (%s). %s",
           m$release_id, m$status, if (identical(state()$run_type, "custom")) "Custom run." else "Precomputed."))
    })
    output$dl_csv <- downloadHandler(
      filename = function() sprintf("seahearts_%s_%s_%s.csv", gsub("[^A-Za-z0-9_-]", "", state()$key), loc(), fmt_years(window())),
      content = function(file) write_results_csv(file, bundle, state(), window())
    )
  })
}

icon_text <- function(icon, text) tagList(span(`aria-hidden` = "true", icon), " ", text)

# CSV with a provenance header (design plan section 4.4, step 9).
write_results_csv <- function(file, bundle, s, window) {
  m <- bundle$manifest; mr <- m$model_runs
  w <- window
  rows <- s$rows[year >= w[1] & year <= w[2]]
  hdr <- c(sprintf("# SEAHEARTS Health Impact Explorer, release %s (%s)", m$release_id, m$status),
           sprintf("# configuration: %s", s$label),
           sprintf("# spec_hash: %s", s$spec_hash %||% "NA"),
           sprintf("# spec_json: %s", s$spec_json %||% "NA"),
           sprintf("# comparator: %s", s$comparator_label),
           sprintf("# model_core_sha256: %s", mr$model_core_sha256[1]),
           sprintf("# locked_inputs_sha256: %s", mr$locked_inputs_sha256[1]),
           sprintf("# run_type: %s", s$run_type),
           sprintf("# custom_inputs: %s", if ((s$inputs$n %||% 0L) > 0)
             paste(sprintf("%s=%s", s$inputs$changed$input_id, trimws(formatC(s$inputs$changed$value, digits = 15, format = "g"))), collapse = "; ")
             else "none (base estimates from the input workbooks)"),
           sprintf("# comparator_recomputed: %s", if (length(s$inputs$comparator_recomputed)) paste(s$inputs$comparator_recomputed, collapse = ", ") else "none"),
           sprintf("# run_timestamp: %s", s$run_at %||% mr$run_at[1]),
           sprintf("# window: %d-%d", as.integer(w[1]), as.integer(w[2])),
           "# values: averted = comparator - scenario; full precision; lower/upper reserved (NA)")
  writeLines(hdr, file, useBytes = TRUE)
  data.table::fwrite(rows[, .(location_id, measure, cause, year, value, lower = NA_real_, upper = NA_real_)], file, append = TRUE, col.names = TRUE)
}

#===========================================================================
# Results page (precomputed catalogue): sidebar filters + the shared card
#===========================================================================
results_page_ui <- function(id, bundle) {
  ns <- NS(id)
  sp_tip <- "Future milestones = Estimation 2: scale-up from December 2025 coverage and policies. Programme progress = Estimation 1: programme improvement 2024–2025."
  layout_sidebar(
    sidebar = sidebar(id = ns("filters"), title = "Filters", width = 300, open = list(desktop = "open", mobile = "closed"),
      radioButtons(ns("sp"), label = tagList("Starting point ", tooltip(span(class = "info", tabindex = "0", "ⓘ"), sp_tip)),
                   choices = c("Future milestones" = "future_milestones", "Programme progress" = "programme_progress")),
      selectizeInput(ns("scenario"), "Scenario", choices = scenario_choices(bundle, "future_milestones"),
                     selected = default_scenario(bundle, "future_milestones")),
      selectInput(ns("location"), "Location", choices = location_choices(bundle)),
      selectInput(ns("measure"), "Outcome", choices = measure_choices(bundle)),
      sliderInput(ns("window"), "Reporting window", min = 2024, max = 2050, value = c(2026, 2050), step = 1, sep = "", ticks = FALSE),
      actionLink(ns("reset_window"), "Reset to default"),
      uiOutput(ns("r18"))
    ),
    results_card_ui(ns("card"))
  )
}

# Results-card state for one precomputed catalogue scenario (all locations).
precomputed_state <- function(bundle, id) {
  cat <- bundle$catalogue; r <- cat_row(bundle, id); sp <- r$starting_point
  cmp <- cat[role == "scenario" & starting_point == sp & compare_default & status == "ok"][order(sort_order)]
  if (!id %in% cmp$scenario_id) cmp <- rbind(cmp, r)
  list(key = id, scenario_id = id, label = r$label, comparator_label = r$comparator_label, starting_point = sp,
       impl = c(r$impl_start_year, r$impl_end_year), run_type = "precomputed", spec_hash = r$spec_hash,
       spec_json = bundle$core$sh_spec_to_json(bundle$core$sh_spec_from_row(r)), rows = bundle$results[.(id)],
       coverage = bundle$coverage[scenario_id == id], policy = bundle$policy[scenario_id == id],
       locations = c(bundle$core$SH_REGION_ID, bundle$core$SH_COUNTRY_IDS),
       target_year = if (is.na(r$clin_target_year)) 2025L else r$clin_target_year,
       compare = data.table::data.table(cid = cmp$scenario_id, label = cmp$short_label,
                                        rows = lapply(cmp$scenario_id, function(i) bundle$results[.(i)])))
}

default_scenario <- function(bundle, sp) {
  d <- bundle$catalogue[role == "scenario" & starting_point == sp & is_default]
  if (nrow(d) && d$status[1] == "ok") return(d$scenario_id[1])
  fb <- bundle$catalogue[role == "scenario" & starting_point == sp & family == "clinical" & compare_default & status == "ok"]
  fb$scenario_id[1]
}

results_page_server <- function(id, bundle, on_customise = NULL) {
  moduleServer(id, function(input, output, session) {
    cat <- bundle$catalogue
    win_default <- function(sp) { r <- cat[role == "scenario" & starting_point == sp][1]; c(r$window_default_start, r$window_default_end) }
    observeEvent(input$sp, {
      updateSelectizeInput(session, "scenario", choices = scenario_choices(bundle, input$sp), selected = default_scenario(bundle, input$sp))
      updateSliderInput(session, "window", value = win_default(input$sp))
    }, ignoreInit = TRUE)
    observeEvent(input$reset_window, updateSliderInput(session, "window", value = win_default(input$sp)))
    combined_invalid <- reactive(cat[role == "scenario" & family == "combined" & status != "ok", .N] > 0)
    output$r18 <- renderUI(if (combined_invalid()) p(class = "small text-warning-emphasis mt-2", reason_text(bundle$defs, "combined_invalid")))

    sel <- reactive({ id <- input$scenario; req(id, id %in% cat$scenario_id); cat_row(bundle, id) })
    state <- reactive(precomputed_state(bundle, sel()$scenario_id))
    pool <- reactive({
      r <- sel()
      ch <- cat[role == "scenario" & starting_point == r$starting_point & status == "ok" & !compare_default][order(sort_order)]
      list(choices = ch, rows = function(i) bundle$results[.(i)], combined_invalid = combined_invalid())
    })
    results_card_server("card", bundle, state, location = reactive(input$location), measure = reactive(input$measure),
                        window = reactive(input$window), compare_pool = pool,
                        on_customise = if (is.function(on_customise)) function(sid) on_customise(sid, input$location) else NULL)
  })
}
