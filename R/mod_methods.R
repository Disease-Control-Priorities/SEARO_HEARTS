# Methods & downloads (design plan section 6.4).

methods_ui <- function(id) {
  ns <- NS(id)
  layout_columns(col_widths = c(12, 6, 6, 12, 12, 12), fill = FALSE,
    card(card_header("Model overview"), card_body(uiOutput(ns("about")))),
    card(card_header("How to read the results"), card_body(uiOutput(ns("measures")))),
    card(card_header("Starting points and comparators"), card_body(uiOutput(ns("presets")))),
    card(card_header("Model parameters"), card_body(class = "small", p(class = "text-secondary",
         "Every precomputed projection uses these values. For a custom run, the diabetes partial-control weight, the clinical",
         "effect lag and the IHD rate ratio can be changed on the Inputs tab, together with country inputs and public-health",
         "parameters; the other items are fixed."), tableOutput(ns("locked")))),
    card(card_header("Precomputed catalogue"), card_body(class = "small", div(class = "table-responsive", tableOutput(ns("catalogue"))))),
    card(card_header("Data release and downloads"), card_body(uiOutput(ns("release")),
      div(class = "d-flex flex-wrap gap-2 mt-2",
          downloadButton(ns("dl_results"), "Full catalogue results (CSV, 2024–2050)", class = "btn-sm btn-outline-primary"),
          downloadButton(ns("dl_catalogue"), "Catalogue", class = "btn-sm btn-outline-primary"),
          downloadButton(ns("dl_coverage"), "Coverage", class = "btn-sm btn-outline-primary"),
          downloadButton(ns("dl_policy"), "Policy applicability", class = "btn-sm btn-outline-primary"),
          downloadButton(ns("dl_definitions"), "Definitions", class = "btn-sm btn-outline-primary"),
          downloadButton(ns("dl_manifest"), "Manifest (JSON)", class = "btn-sm btn-outline-primary"))))
  )
}

methods_server <- function(id, bundle) {
  moduleServer(id, function(input, output, session) {
    defs <- bundle$defs
    output$about <- renderUI({
      f <- file.path(bundle$dir, "content", "about.md")
      if (file.exists(f)) HTML(markdown::markdownToHTML(f, fragment.only = TRUE)) else p("About text not found.")
    })
    output$measures <- renderUI({
      m <- defs[type == "measure"][order(sort_order)]
      view_lab <- c(over_time = "Over time", by_cause = "By cause", by_country = "By country", compare = "Compare", assumptions = "Assumptions")
      tagList(lapply(seq_len(nrow(m)), function(i) div(class = "mb-3",
        h3(class = "h6 mb-1", m$label[i]), p(class = "small mb-1", m$description[i]),
        p(class = "small text-secondary mb-0", "Views: ", paste(view_lab[strsplit(m$views[i], "|", fixed = TRUE)[[1]]], collapse = " · "),
          if (!is.na(m$reason_code[i])) sprintf(" (not available: %s)", reason_text(defs, m$reason_code[i]))))),
        p(class = "small text-secondary", reason_text(defs, "crude_rate_note")))
    })
    output$presets <- renderUI({
      sp <- defs[type == "starting_point"][order(sort_order)]; cp <- defs[type == "comparator"]
      tagList(lapply(seq_len(nrow(sp)), function(i) div(class = "mb-2", strong(sp$label[i]), p(class = "small mb-1", sp$description[i]))),
              h3(class = "h6 mt-3", "Comparators"),
              lapply(seq_len(nrow(cp)), function(i) div(class = "mb-2", strong(cp$label[i]), p(class = "small mb-1", cp$description[i]))),
              p(class = "small text-secondary", "Averted = comparator − scenario. Each configuration is one joint projection; results of different configurations are never added."))
    })
    output$locked <- renderTable({
      x <- defs[type %in% c("locked_parameter", "method_flag", "limitation")]
      data.frame(Type = gsub("_", " ", x$type), Item = x$label, Value = x$description, Source = ifelse(is.na(x$source), "", x$source))
    }, striped = TRUE, spacing = "xs")
    output$catalogue <- renderTable({
      x <- bundle$catalogue[order(sort_order)]
      data.frame(ID = x$scenario_id, Label = x$label, `Starting point` = x$starting_point, Family = x$family,
                 Window = sprintf("%d–%d", x$window_default_start, x$window_default_end), Status = x$status,
                 Hash = ifelse(is.na(x$spec_hash), "–", substr(x$spec_hash, 1, 12)), check.names = FALSE)
    }, striped = TRUE, spacing = "xs")
    output$release <- renderUI({
      m <- bundle$manifest; r <- m$model_runs
      li <- function(k, v) tags$li(strong(k), ": ", v)
      tags$ul(class = "small list-unstyled mb-0",
        li("Release", sprintf("%s (%s)", m$release_id, m$status)),
        li("Exported", sprintf("%s · export commit %s%s", m$export$exported_at, substr(m$export$commit, 1, 10), if (isTRUE(m$export$dirty)) " (uncommitted changes)" else "")),
        li("Model run", sprintf("%s · model-run commit %s%s", r$run_at[1], substr(as.character(r$model_run_commit[1]), 1, 10),
                                if (isTRUE(as.logical(r$model_run_dirty[1]))) " (uncommitted changes)" else "")),
        li("Model core sha256", code(r$model_core_sha256[1])),
        li("Locked inputs sha256", code(r$locked_inputs_sha256[1])),
        li("Mock or provisional inputs", sprintf("clinical %s · public health %s", m$mock_inputs$clinical, m$mock_inputs$public_health)),
        li("Custom results", if (bundle$custom_available) "available" else reason_text(defs, "custom_unavailable")))
    })
    dl_csv <- function(name, x) downloadHandler(filename = function() sprintf("seahearts_%s_%s.csv", name, bundle$manifest$release_id),
                                                content = function(file) data.table::fwrite(x, file))
    output$dl_results <- downloadHandler(
      filename = function() sprintf("seahearts_catalogue_results_%s.csv", bundle$manifest$release_id),
      content = function(file) {
        writeLines(c(sprintf("# SEAHEARTS Health Impact Explorer, release %s (%s); averted = comparator - scenario; full precision",
                             bundle$manifest$release_id, bundle$manifest$status)), file)
        data.table::fwrite(bundle$results, file, append = TRUE, col.names = TRUE)
      })
    output$dl_catalogue <- dl_csv("catalogue", bundle$catalogue)
    output$dl_coverage <- dl_csv("coverage", bundle$coverage)
    output$dl_policy <- dl_csv("policy", bundle$policy)
    output$dl_definitions <- dl_csv("definitions", bundle$defs)
    output$dl_manifest <- downloadHandler(filename = function() sprintf("seahearts_manifest_%s.json", bundle$manifest$release_id),
                                          content = function(file) file.copy(file.path(bundle$dir, "data", "manifest.json"), file))
  })
}
