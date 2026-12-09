#===========================================================================
# outcomes.R  --  every quantity the app shows (shared core, U6)
#---------------------------------------------------------------------------
# Same definitions as stage 07:
#   deaths averted      = dead_comp - dead_scen
#   new cases averted   = newcases_comp - newcases_scen
#   DALYs averted       = (YLL + YLD)_comp - (YLL + YLD)_scen
#     YLL = dead x remaining life expectancy (WPP 2024 national period life
#           table, by location, year and age; 2024 held back to 2017)
#     YLD = sick x cause-level disability weight (GBD 2023 YLD rate / prevalence
#           rate, by location, cause and sex; Both as fallback)
#   modelled-NCD 40q30 (seven causes, both sexes): 8 five-year groups 30-69,
#     m = D / N (WPP Nx), 5q = 5m / (1 + 2.5m), 40q30 = 1 - prod(1 - 5q).
#     Region: summed deaths over summed Nx.
#   crude rate          = window total / WPP person-years over the window x 1e5
#
# The app's UI code never does this arithmetic; it calls these functions.
#===========================================================================

suppressWarnings(suppressMessages({ library(data.table) }))

SH_CAUSES   <- c("ihd", "istroke", "hstroke", "hhd", "dm2", "ckd_htn", "ckd_dm2")
SH_MEASURES <- c("deaths_averted", "cases_averted", "dalys_averted", "q40q30_comp", "q40q30_scen")
SH_COUNT_MEASURES <- c("deaths_averted", "cases_averted", "dalys_averted")
SH_RESULT_YEARS <- 2024:2050

#---------------------------------------------------------------------------
# Per-projection aggregates for one country (from engine states):
#   agg  : cause x year: deaths, newcases, yll, yld
#   band : year x band (30,35,...,65): deaths over the seven causes, both sexes
#---------------------------------------------------------------------------
sh_projection_aggregates <- function(L, states, iso3) {
  O <- L$outcome
  st <- states[, .(age, sex, cause, year, sick, newcases, dead)]
  sel_iso <- iso3
  dw <- O$dw[O$dw$iso3 == sel_iso, .(cause, sex, dw)]
  le <- O$le[O$le$iso3 == sel_iso, .(year, age, le)]
  st <- dw[st, on = c("cause", "sex")]
  st <- le[st, on = c("year", "age")]
  if (st[!is.finite(dw) | !is.finite(le), .N] > 0)
    stop("sh_projection_aggregates: missing disability weight or life expectancy for ", iso3, call. = FALSE)
  agg <- st[, .(deaths = sum(dead), newcases = sum(newcases), yll = sum(dead * le), yld = sum(sick * dw)),
            keyby = .(cause, year)]
  band <- st[age >= 30L & age <= 69L & cause %in% SH_CAUSES,
             .(deaths = sum(dead)), keyby = .(year, band = (age %/% 5L) * 5L)]
  list(iso3 = iso3, agg = agg, band = band)
}

# 40q30 from band deaths and band population (both: year, band).
.sh_q40q30 <- function(D, N) {
  x <- merge(D, N, by = c("year", "band"))
  x[, m := deaths / N]
  x[, q := 5 * m / (1 + 2.5 * m)]
  out <- x[, .(n = .N, value = 1 - prod(1 - q)), keyby = year]
  if (any(out$n != 8L)) stop(".sh_q40q30: a year lacks one of the 8 five-year groups 30-69.", call. = FALSE)
  out[, n := NULL][]
}

.sh_sum_aggs <- function(aggs) {
  list(agg  = rbindlist(lapply(aggs, `[[`, "agg"))[, lapply(.SD, sum), keyby = .(cause, year)],
       band = rbindlist(lapply(aggs, `[[`, "band"))[, .(deaths = sum(deaths)), keyby = .(year, band)])
}

.sh_contrast_one <- function(s, c, N, location_id, years) {
  a <- merge(c$agg, s$agg, by = c("cause", "year"), suffixes = c("_c", "_s"))
  all <- a[, lapply(.SD, sum), keyby = year, .SDcols = setdiff(names(a), c("cause", "year"))][, cause := "all"]
  a <- rbind(a, all, use.names = TRUE)
  a <- a[year %in% years]
  long <- rbind(
    a[, .(measure = "deaths_averted", cause, year, value = deaths_c - deaths_s)],
    a[, .(measure = "cases_averted",  cause, year, value = newcases_c - newcases_s)],
    a[, .(measure = "dalys_averted",  cause, year, value = (yll_c + yld_c) - (yll_s + yld_s))])
  qc <- .sh_q40q30(c$band, N)[year %in% years]
  qs <- .sh_q40q30(s$band, N)[year %in% years]
  long <- rbind(long,
                qc[, .(measure = "q40q30_comp", cause = "all", year, value)],
                qs[, .(measure = "q40q30_scen", cause = "all", year, value)])
  long[, location_id := location_id]
  long[]
}

#---------------------------------------------------------------------------
# Annual contrast rows (results.rds schema, without scenario_id)
#   scen, comp : named lists (by iso3) of sh_projection_aggregates() output
#   region     : add SEAR rows (only when all 10 countries are present)
#---------------------------------------------------------------------------
sh_contrast_rows <- function(L, scen, comp, region = TRUE, years = SH_RESULT_YEARS) {
  ids <- names(scen)
  if (!setequal(ids, names(comp))) stop("sh_contrast_rows: scenario and comparator countries differ.", call. = FALSE)
  Nb <- L$outcome$pop_band
  out <- lapply(ids, function(i) .sh_contrast_one(scen[[i]], comp[[i]], Nb[Nb$iso3 == i, .(year, band, N)], i, years))
  if (region) {
    if (!setequal(ids, SH_COUNTRY_IDS)) stop("sh_contrast_rows: region rows need all 10 countries.", call. = FALSE)
    NR <- Nb[, .(N = sum(N)), keyby = .(year, band)]
    out[[length(out) + 1L]] <- .sh_contrast_one(.sh_sum_aggs(scen), .sh_sum_aggs(comp), NR, SH_REGION_ID, years)
  }
  res <- rbindlist(out, use.names = TRUE)
  res[, `:=`(year = as.integer(year), lower = NA_real_, upper = NA_real_)]
  setcolorder(res, c("location_id", "measure", "cause", "year", "value", "lower", "upper"))
  setorderv(res, c("location_id", "measure", "cause", "year"))
  res[]
}

#---------------------------------------------------------------------------
# sh_window_summary(): every number the Results and Custom pages show for a
# reporting window [ws, we], from annual rows of ONE scenario.
#   rows       : results rows (location_id, measure, cause, year, value)
#   population : location_id, year, person_years (WPP)
# Returns list(
#   totals : location_id x measure x cause: total over the window, person_years,
#            rate_per_100k (crude), for the three count measures
#   q40q30 : location_id: comp, scen at the window end, abs_reduction_pp,
#            rel_reduction_pct
#   series : annual rows within the window with `cumulative` (from window start)
# )
#---------------------------------------------------------------------------
sh_window_summary <- function(rows, population, window) {
  ws <- as.integer(window[1]); we <- as.integer(window[2])
  if (is.na(ws) || is.na(we) || ws > we) stop("sh_window_summary: invalid window.", call. = FALSE)
  r <- as.data.table(rows)[year >= ws & year <= we]
  pop <- as.data.table(population)[year >= ws & year <= we, .(person_years = sum(person_years)), keyby = location_id]
  cnt <- r[measure %in% SH_COUNT_MEASURES]
  totals <- cnt[, .(total = sum(value), years = .N), keyby = .(location_id, measure, cause)]
  totals <- pop[totals, on = "location_id"]
  totals[, rate_per_100k := total / person_years * 1e5]
  setcolorder(totals, c("location_id", "measure", "cause", "total", "person_years", "rate_per_100k", "years"))
  q <- r[measure %in% c("q40q30_comp", "q40q30_scen") & year == we]
  q40 <- dcast(q, location_id ~ measure, value.var = "value")
  if (nrow(q40)) {
    setnames(q40, c("q40q30_comp", "q40q30_scen"), c("comp", "scen"))
    q40[, `:=`(year = we, abs_reduction_pp = 100 * (comp - scen), rel_reduction_pct = 100 * (comp - scen) / comp)]
  }
  series <- copy(r)
  setorderv(series, c("location_id", "measure", "cause", "year"))
  series[, cumulative := if (measure[1] %in% SH_COUNT_MEASURES) cumsum(value) else NA_real_,
         by = .(location_id, measure, cause)]
  list(window = c(ws, we), totals = totals[], q40q30 = q40[], series = series[])
}
