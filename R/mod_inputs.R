# Inputs: the model inputs behind the estimates (data/inputs.rds, built from the
# two input workbooks by app_artifacts.R), by country and intervention, with
# editable custom values for Custom results.
#
# Custom values live in this module's reactiveVal: one store per browser
# session, never shared and never written to disk. They change nothing until a
# custom scenario is run. Values are stored on the MODEL scale (proportions,
# counts, g/day, levels); the table shows them in display units.
#
# The table is plain HTML: www/inputs.js sends each change as input$edit and
# applies the per-row state (custom / warning / error, messages, implied
# coverage) that the server returns, so typing never re-renders the table.

INPUT_TABS <- c(htn = "Hypertension care", dm = "Diabetes care", mpower = "Tobacco control (MPOWER)",
                shake = "Sodium reduction (SHAKE)", replace = "Trans-fat elimination (REPLACE)",
                model = "Model assumptions")

INPUT_STATUS <- c(reported = "Reported", confirmed = "Confirmed", provisional = "Provisional",
                  protocol_provisional = "Provisional", provisional_literature = "Provisional (literature)",
                  mock_imputed_backcast = "Imputed (mock)", mock_imputed_ratio = "Imputed (mock)",
                  mock_methodological_allocation = "Regional allocation (mock)", mock_for_pipeline_testing = "Mock",
                  mock_input_active = "Mock", custom_input = "Custom input")
input_status_label <- function(s) ifelse(is.na(s), "", ifelse(s %in% names(INPUT_STATUS), INPUT_STATUS[s],
                                                             ifelse(grepl("^mock", s), "Mock", gsub("_", " ", s))))

# Display units <-> model scale ------------------------------------------------
input_to_display <- function(v, r) if (r$display == "level" || r$display == "count") v else v * r$display_scale
input_from_display <- function(x, r) if (r$display == "level" || r$display == "count") x else x / r$display_scale
input_display_text <- function(v, r) {           # what the custom field shows for a stored value
  if (!is.finite(v)) return("")
  d <- input_to_display(v, r)
  if (r$display == "count") return(format(round(d), scientific = FALSE, trim = TRUE))
  format(signif(d, 10), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
}
# A value typed equal to the displayed base estimate means "use the base".
input_same_as_base <- function(x, r) {
  b <- input_to_display(r$base_value, r)
  if (r$display == "level") return(abs(x - b) < 1e-9)
  dec <- if (r$display == "count") 0L else as.integer(r$decimals)
  isTRUE(abs(round(x, dec) - round(b, dec)) < 10^-(dec + 6))
}
input_full_label <- function(r) ifelse(r$kind == "anchor_count",
  paste0(r$label, ", ", c(pre = "June 2024", ach = "December 2025", nat = "2030 national commitment",
                          reg = "2030 regional milestone")[r$anchor]), r$label)

# Custom values that apply to a geography, as a display table (for labels).
inputs_changed_table <- function(bundle, overrides, geography = NULL) {
  core <- bundle$core
  empty <- data.table::data.table(input_id = character(), location_id = character(), location = character(), label = character(),
                                  base = character(), custom = character(), value = numeric())
  if (is.null(bundle$inputs)) return(empty)
  geo <- geography %||% core$SH_COUNTRY_IDS
  ov <- core$sh_inputs_relevant(bundle$inputs, overrides, geo)
  if (!nrow(ov)) return(empty)
  x <- bundle$inputs[match(ov$input_id, input_id)]
  data.table::data.table(input_id = x$input_id, location_id = x$location_id,
    location = ifelse(x$location_id == core$SH_INPUTS_GLOBAL, "All countries", location_label(bundle$defs, x$location_id)),
    label = input_full_label(x), base = core$sh_inputs_format(x$base_value, x), custom = core$sh_inputs_format(ov$value, x),
    value = ov$value)
}
inputs_changed_text <- function(ch, max_n = 3L) {
  if (!nrow(ch)) return("workbook defaults")
  s <- sprintf("%s – %s %s (base %s)", ch$location, ch$label, ch$custom, ch$base)
  paste0(paste(utils::head(s, max_n), collapse = "; "), if (nrow(ch) > max_n) sprintf("; and %d more", nrow(ch) - max_n) else "")
}

#===========================================================================
inputs_ui <- function(id, bundle) {
  ns <- NS(id)
  if (is.null(bundle$inputs))
    return(div(class = "container py-4", div(class = "alert alert-secondary", role = "status",
               "Model inputs are not part of this data release.")))
  ctry <- location_choices(bundle, bundle$core$SH_COUNTRY_IDS)
  tabs <- lapply(names(INPUT_TABS), function(k) nav_panel(INPUT_TABS[[k]], value = k, uiOutput(ns(paste0("tab_", k)))))
  div(class = "inputs-page container-xxl", `data-inputs-ns` = ns(""),
    tags$head(tags$script(src = "inputs.js")),
    div(class = "inputs-head",
      h1(class = "h4 mb-1", "Model inputs"),
      p(class = "text-secondary mb-0", "Base estimates come from the SEAHEARTS clinical and public-health input workbooks.",
        "Enter a custom value to use it in a custom scenario; leave a field empty to keep the base estimate.",
        "Custom values stay in this browser session only and never change the published results."),
      if (!isTRUE(bundle$custom_available))
        div(class = "alert alert-secondary py-1 px-2 small mt-2 mb-0", role = "status",
            "Custom values cannot be used in this deployment: ", reason_text(bundle$defs, "custom_unavailable"))),
    div(class = "inputs-toolbar d-flex flex-wrap align-items-end gap-3",
      selectInput(ns("country"), "Country", choices = ctry, selected = "IND", width = "16rem"),
      div(class = "inputs-summary flex-grow-1", uiOutput(ns("summary"))),
      div(class = "d-flex flex-wrap gap-2 inputs-actions",
        actionButton(ns("reset_country"), "Reset this country", class = "btn-sm btn-outline-secondary"),
        actionButton(ns("reset_all"), "Reset to defaults", class = "btn-sm btn-outline-secondary"),
        downloadButton(ns("dl_inputs"), "Inputs (CSV)", class = "btn-sm btn-outline-primary"),
        actionButton(ns("go_custom"), "Go to Custom results ▸", class = "btn-sm btn-primary"))),
    do.call(navset_card_tab, c(list(id = ns("tab")), tabs))
  )
}

inputs_server <- function(id, bundle, on_go_custom = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns; core <- bundle$core; inputs <- bundle$inputs
    store <- reactiveVal(list())                 # input_id -> custom value (model scale); this session only
    redraw <- reactiveVal(0L)                    # bump to re-render the tables (reset, load)
    api <- list(overrides = reactive(store()),
                set = function(ov) {
                  cl <- if (is.null(inputs)) NULL else core$sh_inputs_clean(inputs, ov)
                  store(if (is.null(cl)) list() else stats::setNames(as.list(cl$value), cl$input_id)); redraw(redraw() + 1L)
                },
                reset = function() { store(list()); redraw(redraw() + 1L) })
    if (is.null(inputs)) return(api)
    editable_ok <- isTRUE(bundle$custom_available)
    validation <- reactive(core$sh_validate_inputs(inputs, store()))

    # --- edits ------------------------------------------------------------------
    observeEvent(input$edit, {
      e <- input$edit; id <- as.character(e$id %||% "")
      r <- inputs[input_id == id]
      if (nrow(r) != 1L || !isTRUE(r$editable) || !editable_ok) return()
      txt <- trimws(as.character(e$value %||% ""))
      ov <- store()
      if (!nzchar(txt)) ov[[id]] <- NULL
      else {
        x <- suppressWarnings(as.numeric(txt))
        if (!is.finite(x)) ov[[id]] <- NA_real_
        else if (input_same_as_base(x, r)) ov[[id]] <- NULL
        else ov[[id]] <- input_from_display(x, r)
      }
      store(ov)
    })
    observeEvent(input$reset_all, api$reset())
    observeEvent(input$reset_country, {
      ov <- store(); ids <- inputs[location_id == input$country, input_id]
      store(ov[setdiff(names(ov), ids)]); redraw(redraw() + 1L)
    })
    if (is.function(on_go_custom)) observeEvent(input$go_custom, on_go_custom())

    # --- per-row state (classes, messages, implied coverage) -------------------------
    row_state <- function(ids) {
      v <- validation(); ov <- store()
      rt <- v$rates
      lapply(ids, function(id) {
        e <- v$errors[input_id == id, message]; w <- v$warnings[input_id == id, message]
        imp <- rt[input_id == id]
        implied <- if (nrow(imp) && isTRUE(imp$custom) && is.finite(imp$rate))
          sprintf("= %s of people eligible", fmt_pct(imp$rate)) else ""
        list(id = id, custom = !is.null(ov[[id]]),
             cls = if (length(e)) "is-error" else if (length(w)) "is-warning" else if (!is.null(ov[[id]])) "is-custom" else "",
             msg = paste(c(e, w), collapse = " "), implied = implied)
      })
    }
    view_ids <- reactive(inputs[location_id %in% c(input$country, core$SH_INPUTS_GLOBAL), input_id])
    observe({
      st <- row_state(view_ids())
      session$sendCustomMessage("seahearts-inputs-state", list(ns = ns(""), rows = st))
    })

    # --- tables -----------------------------------------------------------------------
    input_cell <- function(r, cur, st) {
      if (!isTRUE(r$editable)) return(tags$span(class = "text-secondary small", "Fixed"))
      dis <- if (!editable_ok) NA else NULL
      f <- if (r$display == "level") {
        lv <- core$SH_INPUT_LEVELS
        opts <- c(list(tags$option(value = "", sprintf("Base (%s)", core$sh_inputs_format(r$base_value, r)))),
                  lapply(seq_along(lv), function(k) tags$option(value = lv[[k]], names(lv)[k],
                    selected = if (is.finite(cur) && abs(cur - lv[[k]]) < 1e-9) NA else NULL)))
        tags$select(class = "form-select form-select-sm sh-input", `data-input-id` = r$input_id, disabled = dis,
                    `aria-label` = paste("Custom value:", input_full_label(r)), opts)
      } else {
        sc <- if (r$display == "percent") r$display_scale else 1
        tags$input(type = "number", class = "form-control form-control-sm sh-input", `data-input-id` = r$input_id,
                   step = "any", min = input_to_display(r$min_value, r), max = input_to_display(r$max_value, r),
                   placeholder = sub("[ %].*$", "", gsub(",", "", core$sh_inputs_format(r$base_value, r))),
                   value = if (is.finite(cur)) input_display_text(cur, r) else NULL, disabled = dis,
                   `aria-label` = paste("Custom value:", input_full_label(r)))
      }
      tagList(f, div(class = "inputs-implied small", st$implied), div(class = "inputs-msg small", role = "status", st$msg))
    }
    source_cell <- function(r) {
      s <- r$source %||% ""; st <- input_status_label(r$value_status)
      tip <- paste(c(if (!is.na(r$source)) r$source, if (!is.na(r$note)) r$note), collapse = " · ")
      tagList(if (nzchar(st)) span(class = paste("badge inputs-status", if (grepl("^mock", r$value_status %||% "")) "mock" else ""), st),
              if (!is.na(r$source)) span(class = "inputs-source", title = tip, r$source))
    }
    base_cell <- function(r, rates) {
      b <- core$sh_inputs_format(r$base_value, r)
      extra <- if (r$kind == "anchor_count") {
        br <- rates[input_id == r$input_id, base_rate]
        if (length(br) && is.finite(br)) span(class = "text-secondary small d-block", sprintf("%s of people eligible", fmt_pct(br)))
      }
      tagList(span(class = "inputs-base", b), extra)
    }
    render_tab <- function(tb) {
      redraw()
      loc <- if (tb == "model") core$SH_INPUTS_GLOBAL else input$country
      req(loc)
      rows <- inputs[tab == tb & location_id == loc]
      if (!nrow(rows)) return(p(class = "text-secondary", "No inputs for this selection."))
      ov <- isolate(store()); val <- isolate(validation())
      states <- isolate(row_state(rows$input_id)); names(states) <- rows$input_id
      intro <- if (tb == "model") p(class = "small text-secondary", "These parameters apply to every country.")
               else p(class = "small text-secondary", sprintf("%s · %s", location_label(bundle$defs, loc), INPUT_TABS[[tb]]))
      body <- list()
      for (sec in unique(rows$section)) {
        body[[length(body) + 1L]] <- tags$tr(class = "inputs-section", tags$th(colspan = 5, scope = "colgroup", sec))
        for (i in which(rows$section == sec)) {
          r <- rows[i]; st <- states[[r$input_id]]; cur <- ov[[r$input_id]] %||% NA_real_
          body[[length(body) + 1L]] <- tags$tr(class = paste("inputs-row", st$cls), `data-input-id` = r$input_id,
            tags$td(class = "inputs-label", span(r$label),
                    if (!is.na(r$description)) tooltip(span(class = "info", tabindex = "0", "ⓘ"), r$description)),
            tags$td(class = "inputs-basecol", base_cell(r, val$rates)),
            tags$td(class = "inputs-customcol", input_cell(r, cur, st)),
            tags$td(class = "inputs-unit small text-secondary", if (r$display == "level") "level" else r$display_unit %||% r$unit),
            tags$td(class = "inputs-sourcecol small", source_cell(r)))
        }
      }
      tagList(intro, div(class = "table-responsive", tags$table(class = "table table-sm align-middle inputs-table",
        tags$thead(tags$tr(tags$th(scope = "col", "Input"), tags$th(scope = "col", "Base estimate"),
                           tags$th(scope = "col", "Custom value"), tags$th(scope = "col", "Unit"), tags$th(scope = "col", "Source"))),
        tags$tbody(body))))
    }
    for (k in names(INPUT_TABS)) local({ kk <- k; output[[paste0("tab_", kk)]] <- renderUI(render_tab(kk)) })

    output$summary <- renderUI({
      ov <- store(); v <- validation()
      n <- length(ov)
      if (!n) return(span(class = "text-secondary small", "No custom values: custom scenarios use the base estimates."))
      x <- inputs[match(names(ov), input_id)]
      by_loc <- table(ifelse(x$location_id == core$SH_INPUTS_GLOBAL, "all countries", location_label(bundle$defs, x$location_id)))
      tagList(span(class = "badge text-bg-primary me-1", sprintf("%d custom value%s", n, if (n == 1) "" else "s")),
              span(class = "small text-secondary", paste(sprintf("%s: %d", names(by_loc), as.integer(by_loc)), collapse = " · ")),
              if (nrow(v$errors)) span(class = "badge text-bg-danger ms-2", sprintf("%d to fix", nrow(v$errors))),
              if (nrow(v$warnings)) span(class = "badge text-bg-warning ms-1", sprintf("%d warning%s", nrow(v$warnings), if (nrow(v$warnings) == 1) "" else "s")))
    })

    output$dl_inputs <- downloadHandler(
      filename = function() sprintf("seahearts_inputs_%s.csv", bundle$manifest$release_id),
      content = function(file) {
        v <- core$sh_inputs_values(inputs, store())
        out <- v[, .(input_id, location_id, intervention = INPUT_TABS[tab], section, input = input_full_label(v), unit,
                     base_value, custom_value = ifelse(custom, value, NA_real_),
                     base_display = core$sh_inputs_format(base_value, v), custom_display = ifelse(custom, core$sh_inputs_format(value, v), ""),
                     min_value, max_value, editable, value_status, source)]
        writeLines(c(sprintf("# SEAHEARTS Health Impact Explorer, release %s: model inputs (base estimates from the input workbooks)", bundle$manifest$release_id),
                     "# custom_value: values entered in this session (model scale); empty = base estimate"), file)
        data.table::fwrite(out, file, append = TRUE, col.names = TRUE)
      })
    api
  })
}
