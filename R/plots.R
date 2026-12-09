# plotly builders (design plan section 7.2): one hue per chart, direct labels,
# zero baseline, PNG-only mode bar. Inputs are already-summarised tables from
# the shared core; nothing is computed here beyond layout.

COL_SCEN <- "#2171B5"; COL_DARK <- "#08519C"; COL_COMP <- "#9E9E9E"; COL_SHADE <- "rgba(33,113,181,0.08)"

.pl_config <- function(p, file = "seahearts_chart") {
  plotly::config(p, displaylogo = FALSE, modeBarButtonsToRemove = c("zoom2d", "pan2d", "select2d", "lasso2d",
    "zoomIn2d", "zoomOut2d", "autoScale2d", "resetScale2d", "hoverClosestCartesian", "hoverCompareCartesian",
    "toggleSpikelines"), toImageButtonOptions = list(format = "png", filename = file, scale = 2))
}

.pl_font <- list(family = "Segoe UI, Roboto, Helvetica Neue, Arial, Noto Sans, sans-serif", color = "#212529", size = 13)

.impl_shape <- function(impl) {
  if (is.null(impl) || anyNA(impl)) return(list())
  list(list(type = "rect", xref = "x", yref = "paper", x0 = impl[1] - 0.5, x1 = impl[2] + 0.5, y0 = 0, y1 = 1,
            fillcolor = COL_SHADE, line = list(width = 0), layer = "below"))
}

plot_over_time <- function(series, window, impl, ytitle, mode = c("annual", "cumulative"), hover_unit = "") {
  mode <- match.arg(mode)
  y <- if (mode == "annual") series$value else series$cumulative
  txt <- sprintf("%d: %s %s", series$year, fmt_count_signed(y), hover_unit)
  p <- if (mode == "annual") {
    plotly::plot_ly(x = series$year, y = y, type = "bar", marker = list(color = ifelse(y < 0, COL_COMP, COL_SCEN)),
                    hovertext = txt, hoverinfo = "text", name = "Scenario")
  } else {
    plotly::plot_ly(x = series$year, y = y, type = "scatter", mode = "lines+markers",
                    line = list(color = COL_SCEN, width = 3), marker = list(color = COL_SCEN, size = 5),
                    hovertext = txt, hoverinfo = "text", name = "Scenario")
  }
  ann <- if (!is.null(impl) && !anyNA(impl)) list(list(x = mean(pmax(pmin(impl, window[2]), window[1])), y = 1, yref = "paper",
          text = sprintf("Scale-up %s", fmt_years(impl)), showarrow = FALSE, yanchor = "bottom", font = list(size = 11, color = "#5F6B76"))) else list()
  p <- plotly::layout(p, font = .pl_font, showlegend = FALSE, bargap = 0.15,
                      xaxis = list(title = "", range = c(window[1] - 0.6, window[2] + 0.6), dtick = 2, fixedrange = TRUE),
                      yaxis = list(title = ytitle, zeroline = TRUE, zerolinecolor = "#5F6B76", rangemode = "tozero", fixedrange = TRUE),
                      shapes = .impl_shape(impl), annotations = ann, margin = list(t = 30))
  .pl_config(p)
}

plot_q40_levels <- function(comp, scen, window, impl) {
  p <- plotly::plot_ly()
  p <- plotly::add_trace(p, x = comp$year, y = 100 * comp$value, type = "scatter", mode = "lines", name = "Comparator",
                         line = list(color = COL_COMP, width = 3, dash = "dash"),
                         hovertext = sprintf("%d comparator: %s", comp$year, fmt_pct(comp$value, 2)), hoverinfo = "text")
  p <- plotly::add_trace(p, x = scen$year, y = 100 * scen$value, type = "scatter", mode = "lines", name = "Scenario",
                         line = list(color = COL_SCEN, width = 3),
                         hovertext = sprintf("%d scenario: %s", scen$year, fmt_pct(scen$value, 2)), hoverinfo = "text")
  p <- plotly::layout(p, font = .pl_font, legend = list(orientation = "h", y = -0.15),
                      xaxis = list(title = "", range = c(window[1] - 0.5, window[2] + 0.5), dtick = 2, fixedrange = TRUE),
                      yaxis = list(title = "Modelled-NCD 40q30 (%)", fixedrange = TRUE),
                      shapes = .impl_shape(impl), margin = list(t = 20))
  .pl_config(p)
}

# Horizontal sorted bars with direct labels. `highlight`: label(s) drawn navy.
plot_bars <- function(labels, values, xtitle, highlight = NULL, ref = NULL, ref_label = NULL, text = NULL) {
  o <- order(values)
  labels <- labels[o]; values <- values[o]
  text <- if (is.null(text)) fmt_count_signed(values) else text[o]
  cols <- ifelse(labels %in% highlight, COL_DARK, ifelse(values < 0, COL_COMP, COL_SCEN))
  p <- plotly::plot_ly(y = factor(labels, levels = labels), x = values, type = "bar", orientation = "h",
                       height = max(260, 34 * length(labels) + 90), marker = list(color = cols), textposition = "none",
                       hovertext = paste0(labels, ": ", text), hoverinfo = "text")
  # value labels sit just right of the bar end, or right of zero for a negative bar (never over the axis labels)
  shapes <- list()
  ann <- lapply(seq_along(values), function(i) list(x = max(values[i], 0, na.rm = TRUE), y = labels[i], text = text[i],
                xanchor = "left", xshift = 4, showarrow = FALSE, font = list(size = 12, color = "#212529")))
  if (!is.null(ref) && is.finite(ref)) {
    shapes <- list(list(type = "line", xref = "x", yref = "paper", x0 = ref, x1 = ref, y0 = 0, y1 = 1,
                        line = list(color = "#212529", dash = "dot", width = 1.5)))
    ann <- c(ann, list(list(x = ref, y = 1, yref = "paper", text = ref_label, showarrow = FALSE, yanchor = "bottom",
                            font = list(size = 11, color = "#212529"))))
  }
  rng <- range(c(0, values, ref), na.rm = TRUE); pad <- 0.3 * max(abs(rng))
  p <- plotly::layout(p, font = .pl_font, showlegend = FALSE,
                      xaxis = list(title = xtitle, zeroline = TRUE, zerolinecolor = "#5F6B76", fixedrange = TRUE,
                                   range = c(min(0, rng[1] - if (rng[1] < 0) pad else 0), rng[2] + pad)),
                      yaxis = list(title = "", automargin = TRUE, fixedrange = TRUE),
                      shapes = shapes, annotations = ann, margin = list(l = 10, r = 30, t = 30))
  .pl_config(p)
}

# Coverage paths (% of eligible), comparator dashed grey vs scenario blue.
plot_coverage <- function(cv, window, impl) {
  p <- plotly::plot_ly()
  grp <- unique(cv[, .(condition, cascade_stage)])
  dash <- c(control = "solid", management = "dot")
  for (i in seq_len(nrow(grp))) {
    g <- grp[i]; lab <- sprintf("%s %s", g$condition, g$cascade_stage)
    s <- cv[condition == g$condition & cascade_stage == g$cascade_stage & series == "scenario"]
    c <- cv[condition == g$condition & cascade_stage == g$cascade_stage & series == "comparator"]
    col <- if (g$condition == "HTN") COL_SCEN else COL_DARK
    p <- plotly::add_trace(p, x = c$year, y = 100 * c$rate, type = "scatter", mode = "lines", name = paste(lab, "(comparator)"),
                           line = list(color = COL_COMP, dash = "dash", width = 2), legendgroup = lab,
                           hovertext = sprintf("%s comparator %d: %s", lab, c$year, fmt_pct(c$rate)), hoverinfo = "text")
    p <- plotly::add_trace(p, x = s$year, y = 100 * s$rate, type = "scatter", mode = "lines", name = paste(lab, "(scenario)"),
                           line = list(color = col, dash = dash[[g$cascade_stage]], width = 3), legendgroup = lab,
                           hovertext = sprintf("%s scenario %d: %s", lab, s$year, fmt_pct(s$rate)), hoverinfo = "text")
  }
  p <- plotly::layout(p, font = .pl_font, legend = list(orientation = "h", y = -0.2, font = list(size = 11)),
                      xaxis = list(title = "", range = c(window[1] - 0.5, window[2] + 0.5), dtick = 2, fixedrange = TRUE),
                      yaxis = list(title = "Coverage (% of eligible people)", rangemode = "tozero", fixedrange = TRUE),
                      shapes = .impl_shape(impl), margin = list(t = 20))
  .pl_config(p)
}
