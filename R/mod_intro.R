# Introduction: a short, plain-language overview for policymakers and country
# teams. Methods stay on the Methods & downloads page.

intro_ui <- function(id, bundle) {
  ns <- NS(id)
  ctry <- bundle$defs[type == "location" & id != bundle$core$SH_REGION_ID][order(sort_order), label]
  area <- function(title, text) tags$li(class = "intro-area", tags$strong(title), tags$span(text))
  step <- function(title, text) tags$li(tags$strong(title), " ", text)
  div(class = "intro container-lg",
    tags$section(class = "intro-hero",
      h1("About this tool"),
      p(class = "intro-lead",
        "The SEAHEARTS Health Impact Explorer estimates the health gains that ten countries of the WHO South-East Asia",
        "Region could expect from better care for hypertension and diabetes and from proven policies on tobacco, salt",
        "and trans fat.")),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)), class = "intro-overview",
      div(
        h2("The project"),
        p("SEAHEARTS is the WHO South-East Asia Region's commitment to accelerate the prevention and control of cardiovascular disease.",
          "In 2023 the Regional Committee adopted the SEAHEARTS resolution (SEA/RC76/R5), and in 2025 it endorsed",
          "milestones for 2030 on hypertension and diabetes care, tobacco control, sodium reduction and trans-fat elimination."),
        p("This tool was prepared by the University of Washington for the WHO Regional Office for South-East Asia. It shows",
          "what reaching these milestones could mean for health: deaths, new cases of disease and disability-adjusted life",
          "years (DALYs) averted, and the chance of dying between ages 30 and 70 from the conditions the model covers."),
        p("It is meant to support planning and policy dialogue: to compare options, see where the largest gains lie and",
          "understand the assumptions behind each estimate.")),
      div(class = "intro-panel",
        h2("Countries and interventions"),
        tags$ul(class = "intro-areas list-unstyled",
          area("Hypertension care", "people treated and with blood pressure controlled"),
          area("Diabetes care", "people treated and with diabetes controlled"),
          area("Tobacco control", "taxes, smoke-free laws, advertising bans and mass-media campaigns (MPOWER)"),
          area("Sodium reduction", "reformulation, front-of-pack labels, public settings and campaigns (SHAKE)"),
          area("Trans-fat elimination", "regulation of industrially produced trans fat (REPLACE)")),
        p(class = "intro-countries", tags$strong("Countries: "), paste0(paste(ctry, collapse = ", "), ".")))),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), class = "intro-sections",
      tags$section(class = "intro-section",
        h2("What you can explore"),
        tags$ul(class = "intro-list",
          tags$li(tags$strong("Existing estimates."), " Precomputed results for each country and the region, for two",
                  " starting points: the gains from the programme progress made in 2024–2025, and the gains from scaling up to the",
                  " 2030 milestones."),
          tags$li(tags$strong("The inputs behind them."), " Disease prevalence, people treated and controlled, smoking,",
                  " salt and trans-fat intake and current policies, each with its unit and source."),
          tags$li(tags$strong("Your own scenario."), " Choose interventions, targets and timing, and enter your own input",
                  " values where you have better local information.")),
        div(class = "d-flex flex-wrap gap-2 mt-3",
            actionButton(ns("go_results"), "Explore results", class = "btn-primary btn-sm"),
            actionButton(ns("go_inputs"), "Review inputs", class = "btn-outline-primary btn-sm"),
            actionButton(ns("go_custom"), "Build a custom scenario", class = "btn-outline-primary btn-sm"))),
      tags$section(class = "intro-section",
        h2("How to use this tool"),
        tags$ol(class = "intro-steps",
          step("Start with Results.", "Pick a starting point, a scenario, a country or the region, and an outcome."),
          step("Review Inputs.", "See the base estimates for each country and intervention, and enter custom values if needed."),
          step("Run a custom scenario.", "On Custom results, set up the scenario and select Run custom scenario."),
          step("Read and share.", "Download the numbers as CSV; the Methods page explains how they are produced.")),
        div(class = "intro-note", role = "note",
          p(class = "mb-1", "Custom results reflect the assumptions you enter. They are computed on demand, are not reviewed",
            "by WHO and are meant to support policy discussion, not to replace official estimates."),
          p(class = "mb-0", "All estimates are preliminary model projections and may change as input data are updated.")))))
}

intro_server <- function(id, go) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$go_results, go("results"))
    observeEvent(input$go_inputs, go("inputs"))
    observeEvent(input$go_custom, go("custom"))
  })
}
