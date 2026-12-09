# Number, unit and wording rules (design plan sections 7.3 and 7.6).
# Display only: downloads keep full precision. No outcome arithmetic here.

fmt_count <- function(x) {
  vapply(x, function(v) {
    if (is.na(v)) return("–")
    a <- abs(v)
    s <- if (a >= 1e6) paste(sub("\\.$", "", formatC(signif(a / 1e6, 3), format = "fg", digits = 3, flag = "#")), "million")
         else formatC(signif(a, 3), format = "d", big.mark = ",")
    if (v < 0) paste0("−", s) else s
  }, character(1))
}

fmt_rate <- function(x) ifelse(is.na(x), "–", formatC(x, format = "f", digits = 1, big.mark = ","))
fmt_pct  <- function(p, digits = 1) ifelse(is.na(p), "–", paste0(formatC(100 * p, format = "f", digits = digits), "%"))
fmt_pp   <- function(pp, digits = 2) formatC(abs(pp), format = "f", digits = digits)

# 40q30 change wording: positive reduction, negative = increased risk, zero = no change.
fmt_q40_change <- function(pp) {
  if (is.na(pp)) return("–")
  if (abs(pp) < 5e-5) return("No change")
  if (pp > 0) sprintf("%s percentage-point reduction", fmt_pp(pp))
  else sprintf("%s percentage-point increase (increased risk)", fmt_pp(pp))
}

# Short form for the KPI tile: "1.05 pp lower" / "0.20 pp higher" / "No change".
fmt_q40_kpi <- function(pp) {
  if (is.na(pp)) return("–")
  if (abs(pp) < 5e-5) return("No change")
  sprintf("%s pp %s", fmt_pp(pp), if (pp > 0) "lower" else "higher")
}

fmt_years <- function(w) sprintf("%d–%d", as.integer(w[1]), as.integer(w[2]))

# "net increase" label for negative averted values
fmt_count_signed <- function(x) ifelse(x < 0, paste(fmt_count(x), "(net increase)"), fmt_count(x))

measure_label <- function(defs, m) {
  mid <- if (grepl("^q40", m)) "q40q30" else m
  defs[type == "measure"][match(mid, id), label]
}

location_label <- function(defs, loc) defs[type == "location"][match(loc, id), label]
cause_label    <- function(defs, cs)  defs[type == "cause"][match(cs, id), label]
reason_text    <- function(defs, code) defs[type == "reason_code" & id == code, description]

unit_label <- function(measure, rate = FALSE) {
  if (measure == "q40q30") return("percentage points")
  base <- c(deaths_averted = "deaths averted", cases_averted = "new cases averted", dalys_averted = "DALYs averted")[[measure]]
  if (rate) paste(base, "per 100,000 person-years (crude)") else base
}
