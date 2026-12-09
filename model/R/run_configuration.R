#===========================================================================
# run_configuration.R  --  one projection per configuration (shared core, U3)
#---------------------------------------------------------------------------
# The model logic of stage 06, moved out of the script and parameterised by a
# locked-inputs list `L` (no globals): HTN blood-pressure-bin engine, DM
# glycaemic cascade, public-health rate ratios and the M13 joint conversion.
# Effects are computed from ABSOLUTE coverage paths relative to the reference
# (pre-programme) coverage embodied by the calibrated baseline (R20, X1).
#
# Requires (sourced first): engine.R, dm_cascade.R, ph_effects.R,
# scenario_spec.R, outcomes.R. Uses data.table only (dplyr removed).
#
#   sh_reference_run()       reference projection per country: PP comparator,
#                            WPP residual, prevalence structure, dynamic dm2
#                            prevalence (M17/M18)
#   sh_htn_prepare()         per-country BP-bin table (coverage-independent)
#   sh_build_inputs()        projection-grain rates for one configuration
#   sh_project()             engine + residual + invariant repair
#   sh_run_configuration()   spec -> annual contrast rows (results.rds schema)
#
# Effect-builder selection per configuration and country (preserves the
# stage-06 bundle rules):
#   HTN path not reference, DM reference : HTN BP-bin engine, no DM overlap
#   DM path not reference, HTN reference : DM cascade; IHD via diabetic event share
#   both not reference                    : HTN engine with the M11 IHD overlap;
#                                           DM cascade for dm2 / ckd_dm2
#===========================================================================

suppressWarnings(suppressMessages({ library(data.table) }))

SH_HYP_BINS <- c("140-149", "150-159", "160-169", "170-179", "180+")

sh_location_name <- function(L, iso3) {
  n <- L$locations$location[match(iso3, L$locations$iso3)]
  if (anyNA(n)) stop("Unknown country code: ", paste(iso3[is.na(n)], collapse = ", "), call. = FALSE)
  n
}

#---------------------------------------------------------------------------
# HTN blood-pressure-bin engine (ported from 06 section 3; unchanged maths)
#---------------------------------------------------------------------------
.sh_expand_ages <- function(dt) {
  dt <- copy(dt)
  dt[, age := as.numeric(substr(age, 1, 2))]
  dt <- dt[rep(seq_len(nrow(dt)), each = 5)]
  dt[, age2 := rep(1:5, nrow(dt) / 5)][, age := age + age2 - 1]
  over90 <- dt[age == 89]
  over90 <- over90[rep(seq_len(nrow(over90)), each = 6)]
  over90[, age2 := rep(1:6, nrow(over90) / 6)][, age := age + age2]
  rbindlist(list(dt, over90))[, age2 := NULL]
}

.sh_gbd_rr <- function(bp_cat, age, cause, dt_gbd_rr) {
  sbp_mid <- fcase(bp_cat == "<120", 110, bp_cat == "120-129", 125, bp_cat == "130-139", 135,
                   bp_cat == "140-149", 145, bp_cat == "150-159", 155, bp_cat == "160-169", 165,
                   bp_cat == "170-179", 175, bp_cat == "180+", 185, default = NA_real_)
  inc_10 <- (sbp_mid - 120) / 10
  tmp <- data.table(age = age, cause = cause)
  tmp <- dt_gbd_rr[tmp, on = c("age", "cause")]
  rr10 <- tmp$rr_per_10mmhg
  ifelse(inc_10 > 0, rr10 ^ inc_10, 1)
}

.sh_etihad_rr <- function(bp_cat, cause_name, diabetes_weight, etihad) {
  idx <- match(paste(cause_name, bp_cat, sep = "_"), paste(etihad$cause, etihad$bp_cat, sep = "_"))
  if (any(is.na(idx))) stop("Some bp_cat-cause combinations not found in the Ettehad table.", call. = FALSE)
  (1 - diabetes_weight) * etihad$effect_size_nodiabetes[idx] + diabetes_weight * etihad$effect_size_diabetes[idx]
}

.sh_bp_prob <- function(DT) {
  DT <- copy(DT)
  bp_breaks <- c(-Inf, 120, 130, 140, 150, 160, 170, 180, Inf)
  bp_labels <- c("<120", "120-129", "130-139", "140-149", "150-159", "160-169", "170-179", "180+")
  for (i in seq_along(bp_labels)) {
    lo <- bp_breaks[i]; hi <- bp_breaks[i + 1]
    DT[bp_cat == bp_labels[i], prob := pnorm(hi, Mean, stdev) - pnorm(lo, Mean, stdev)]
  }
  DT[, .(age, sex, Year, bp_cat, prob, location)]
}

.sh_coverage_adjustment <- function(effect_size, coverage_t, coverage_0 = 0) {
  if (all(coverage_0 == 0)) return(effect_size * coverage_t)
  (effect_size * (coverage_t - coverage_0)) / (1 - effect_size * coverage_0)
}

# Coverage-independent per-bin table for one country: baseline incidence split
# across BP bins (IR_bin), bin probabilities, diabetes marginal and the blended
# / stratum Ettehad effects. Built once per country and reused for every
# configuration.
sh_htn_prepare <- function(L, iso3) {
  P <- L$params; Country <- sh_location_name(L, iso3)
  base_country <- L$baseline[location == Country]
  years <- sort(unique(base_country$year))
  DT <- unique(L$bp[location == Country][, Year := P$INIT_YEAR][, -c("Lower95", "Upper95")])
  n_year <- length(years); rows_per <- nrow(DT)
  DT.in <- DT[rep(seq_len(rows_per), n_year)]
  DT.in[, Year := years[1] + rep(seq_len(n_year) - 1L, each = rows_per)]

  bp_prob <- .sh_expand_ages(.sh_bp_prob(DT.in))
  for (cs in P$HTN_CAUSES) bp_prob[, (paste0("RRi_", toupper(cs))) := .sh_gbd_rr(bp_cat, age, cs, L$gbd_rr)]
  alphas <- bp_prob[, .(ihd = sum(prob * RRi_IHD), istroke = sum(prob * RRi_ISTROKE),
                        hstroke = sum(prob * RRi_HSTROKE), hhd = sum(prob * RRi_HHD)),
                    by = .(age, sex, location, Year)]
  alphas <- melt(alphas, id.vars = c("age", "sex", "location", "Year"), variable.name = "cause", value.name = "alpha")
  rris <- bp_prob[, .(age, sex, Year, location, bp_cat, prob, RRi_IHD, RRi_HHD, RRi_ISTROKE, RRi_HSTROKE)]
  setnames(rris, c("RRi_IHD", "RRi_HHD", "RRi_ISTROKE", "RRi_HSTROKE"), c("ihd", "hhd", "istroke", "hstroke"))
  rris <- melt(rris, id.vars = c("age", "sex", "location", "bp_cat", "prob", "Year"), variable.name = "cause", value.name = "RRi")
  bp_full <- merge(rris, alphas, by = c("age", "sex", "location", "cause", "Year"))
  setnames(bp_full, "Year", "year")
  dt <- merge(base_country, bp_full, by = c("age", "sex", "location", "cause", "year"))
  dt[, IR_bin := (RRi * IR) / alpha]

  diab <- .sh_expand_ages(DT.in)[, .(location, Year, age, sex, bp_cat, diabetes)]
  setnames(diab, "Year", "year")
  eff_tab <- unique(dt[, .(location, year, age, sex, bp_cat, cause)])
  eff_tab <- merge(eff_tab, diab, by = c("location", "year", "age", "sex", "bp_cat"), all.x = TRUE)
  eff_tab[is.na(diabetes), diabetes := 0]
  eff_tab[, etihad_effect := .sh_etihad_rr(bp_cat, cause, diabetes, L$etihad)]
  eff_tab[, etihad_nonDM  := .sh_etihad_rr(bp_cat, cause, 0, L$etihad)]
  eff_tab[, etihad_DM     := .sh_etihad_rr(bp_cat, cause, 1, L$etihad)]
  dt <- merge(dt, eff_tab, by = c("location", "year", "age", "sex", "bp_cat", "cause"), all.x = TRUE)
  dt[, .(location, year, age, sex, bp_cat, cause, IR, IR_bin, prob, diabetes,
         etihad_effect, etihad_nonDM, etihad_DM)]
}

# HTN effect for an absolute control-coverage path (one value per year, among
# people with hypertension), relative to the reference control c0. Coverage
# below the reference is held at the reference (declines carry no HTN effect).
sh_htn_effect <- function(L, prep, ctrl_path, years, c0, first_year, dm_ihd_mult = NULL) {
  P <- L$params
  dt <- copy(prep)
  cov <- data.table(year = years, cov_path = ctrl_path)
  dt[cov, on = "year", cov_path := i.cov_path]
  dt[, `:=`(coverage_0 = 0, coverage_t = 0)]
  dt[bp_cat %in% SH_HYP_BINS, `:=`(coverage_0 = c0, coverage_t = pmin(pmax(cov_path, c0), 1))]
  dt[, cov_path := NULL]

  dt[, effect_size_t := .sh_coverage_adjustment(etihad_effect, coverage_t, coverage_0)]
  dt[, IR_bin_new := IR_bin * (1 - effect_size_t)]
  if (!is.null(dm_ihd_mult)) {                    # joint HTN-DM overlap for IHD (M11)
    dtm <- as.data.table(dm_ihd_mult)[, .(year, m_dm = m)]
    dt <- merge(dt, dtm, by = "year", all.x = TRUE)
    dt[is.na(m_dm), m_dm := 1]
    dt[, eff_nonDM_t := .sh_coverage_adjustment(etihad_nonDM, coverage_t, coverage_0)]
    dt[, eff_DM_t    := .sh_coverage_adjustment(etihad_DM,    coverage_t, coverage_0)]
    dt[cause == "ihd", IR_bin_new := IR_bin * ((1 - diabetes) * (1 - eff_nonDM_t) + diabetes * (1 - eff_DM_t) * m_dm)]
    dt[, c("m_dm", "eff_nonDM_t", "eff_DM_t") := NULL]
  }
  dt[, IR_new := sum(IR_bin_new * prob), by = .(age, sex, location, cause, year)]
  if (all(ctrl_path <= c0) && is.null(dm_ihd_mult)) dt[, IR_new := IR]
  dt[year < first_year, IR_new := IR]
  dt[, eff_ir := fifelse(IR > 0, IR_new / IR, 1)]

  rho <- data.table(cause = names(P$HTN_CF_RHO), rho = unname(P$HTN_CF_RHO))
  dt <- merge(dt, rho, by = "cause", all.x = TRUE)
  dt[, coverage_delta := pmax(coverage_t - coverage_0, 0)]
  agg <- dt[bp_cat %in% SH_HYP_BINS, .(coverage_agg = weighted.mean(coverage_delta, prob, na.rm = TRUE)),
            by = .(age, sex, location, cause, year)]
  dt <- merge(dt, agg, by = c("age", "sex", "location", "cause", "year"), all.x = TRUE)
  dt[is.na(coverage_agg), coverage_agg := 0]
  dt[, eff_cf := 1 - rho * coverage_agg]
  dt[year < first_year, eff_cf := 1]
  out <- unique(dt[, .(age, sex, location, cause, year, eff_ir, eff_cf)])
  out[age < P$MIN_AGE | age > P$MAX_AGE, `:=`(eff_ir = 1, eff_cf = 1)]
  out[!is.finite(eff_ir), eff_ir := 1][!is.finite(eff_cf), eff_cf := 1]
  out
}

#---------------------------------------------------------------------------
# DM glycaemic cascade on absolute paths (ported from 06 section 4)
#---------------------------------------------------------------------------
sh_dm_cascade <- function(L, M_path, C_path, M0, C0, years, variant = "primary") {
  P <- L$params
  M1 <- apply_coverage_lag(M_path, years, base = M0, L = P$LAG_L)
  C1 <- apply_coverage_lag(C_path, years, base = C0, L = P$LAG_L)
  C1 <- pmin(C1, M1)
  rr <- function(code, tr) lookup_dm_effect(L$dm_eff, code, tr, variant)$rr
  rr_ihd_ir <- rr("ihd", "IR"); rr_ckd_ir <- rr("ckd_dm2", "IR"); rr_dm2_cf <- rr("dm2", "CF"); rr_ckd_cf <- rr("ckd_dm2", "CF")
  mult <- function(RR) cascade_multiplier(M0, C0, M1, C1, RR = RR, w = P$W_DM)
  list(mult = data.table(year = years, m_ihd_ir = mult(rr_ihd_ir), m_ckd_ir = mult(rr_ckd_ir),
                         m_dm2_cf = mult(rr_dm2_cf), m_ckd_cf = mult(rr_ckd_cf)),
       paths = data.table(year = years, M0 = M0, C0 = C0, M1 = M1, C1 = C1))
}

sh_dm_effect <- function(L, Country, cas, dm_prev, ihd_via_share, years) {
  P <- L$params
  grid <- CJ(age = P$AGES, sex = P$SEXES, year = years)
  grid[, location := Country]
  mm <- cas$mult
  build <- function(cause_code, ir_col = NULL, cf_col = NULL, ihd_share = FALSE) {
    g <- copy(grid); g[, cause := cause_code]
    g <- merge(g, mm, by = "year", all.x = TRUE)
    if (ihd_share) {
      g <- merge(g, dm_prev[, .(age, sex, year, p_D)], by = c("age", "sex", "year"), all.x = TRUE)
      g[is.na(p_D), p_D := 0]
      g[, qD := ihd_diabetic_event_share(p_D, P$RR_IHD_DM)]
      g[, eff_ir := ihd_population_multiplier(qD, m_ihd_ir)]
      g[, eff_cf := 1]
    } else {
      g[, eff_ir := if (!is.null(ir_col)) get(ir_col) else 1]
      g[, eff_cf := if (!is.null(cf_col)) get(cf_col) else 1]
    }
    g[, .(age, sex, location, cause, year, eff_ir, eff_cf)]
  }
  parts <- list(build("ckd_dm2", ir_col = "m_ckd_ir", cf_col = "m_ckd_cf"),
                build("dm2", ir_col = NULL, cf_col = "m_dm2_cf"))
  if (ihd_via_share) parts <- c(parts, list(build("ihd", ihd_share = TRUE)))
  out <- rbindlist(parts, use.names = TRUE)
  out[age < P$MIN_AGE | age > P$MAX_AGE, `:=`(eff_ir = 1, eff_cf = 1)]
  out[!is.finite(eff_ir), eff_ir := 1][!is.finite(eff_cf), eff_cf := 1]
  out[]
}

#---------------------------------------------------------------------------
# Public-health rate ratios (ported from 06 section 5b; timing parameterised)
#   anchor = start_year - 1 (the held level); target_year reached, then held.
#---------------------------------------------------------------------------
sh_ph_effect_table <- function(L, Country, keys, start_year, target_year, years) {
  P <- L$params; X <- L$ph
  grid <- CJ(age = P$AGES, sex = P$SEXES, cause = P$MODEL_CODES, year = sort(unique(years)))
  grid[, `:=`(rr_ir = 1, rr_cf = 1)]
  if (!length(keys)) return(grid)
  links <- X$links[modelled == TRUE & intervention_cause_key %in% keys]
  if (nrow(links) != length(keys)) stop("PH configuration references links that are not modelled.", call. = FALSE)
  ex_c <- X$exposures[country == Country]
  if (!nrow(ex_c)) stop("No PH exposure rows for ", Country, call. = FALSE)
  anchor <- as.integer(start_year) - 1L; tgt <- as.integer(target_year)
  for (rk in unique(links$risk_id)) {
    lr <- links[risk_id == rk]
    for (ct in unique(lr[, paste(model_code, transition)])) {
      l <- lr[paste(model_code, transition) == ct]
      mc <- l$model_code[1]; tr <- l$transition[1]
      if (length(unique(l$response_key_applied)) != 1L || length(unique(l$timing_kind)) != 1L ||
          length(unique(l$response_age_lo)) != 1L || length(unique(l$response_age_hi)) != 1L)
        stop(sprintf("PH components for %s / %s / %s disagree on response or timing.", rk, mc, tr), call. = FALSE)
      l0 <- l[1]
      ex <- ex_c[intervention_id %in% l$intervention_id]
      if (nrow(ex) != nrow(l)) stop("Missing PH exposure rows for ", ct, " in ", Country, call. = FALSE)
      if (length(unique(ex$baseline_exposure)) != 1L) stop("PH baseline exposure differs across components of one risk.", call. = FALSE)
      base <- ex$baseline_exposure[1]
      resp <- c(Female = l0$response_value_female, Male = l0$response_value_male)
      if (rk == "R_SMOKING") {
        r_pkg <- ph_combine_relative_reductions(ex$relative_reduction)
        coh <- ph_quit_cohorts(base, r_pkg, years, anchor, tgt)
        tab <- ph_smoking_rr_table(base, coh, resp, kind = l0$timing_kind, ages = P$AGES, sexes = P$SEXES, years = years,
                                   age_lo = l0$response_age_lo, age_hi = l0$response_age_hi, jha = X$jha,
                                   t2dm_rate = X$asm$tobacco_t2dm_remaining_effect_rate)
      } else {
        d_pkg <- ph_combine_absolute_reductions(ex$absolute_reduction, base, ex$exposure_floor[1])
        tab <- ph_loglinear_rr_table(d_pkg, resp[["Female"]], P$AGES, P$SEXES, years, anchor, tgt,
                                     l0$response_age_lo, l0$response_age_hi, lag_parameter = l0$lag_parameter)
      }
      col <- if (tr == "well->sick") "rr_ir" else "rr_cf"
      key_cols <- c("age", "sex", "year")
      sub <- tab[, .(age, sex, year, rr)]
      setkeyv(sub, key_cols)
      idx <- grid[, cause == mc]
      m <- sub[grid[idx, ..key_cols], on = key_cols]
      m[is.na(rr), rr := 1]
      grid[idx, (col) := get(col) * m$rr]
    }
  }
  grid
}

# Fold PH rate ratios into a projection-grain table exactly once (M13).
sh_apply_ph_effects <- function(auth, ph_tab) {
  auth <- merge(auth, ph_tab[, .(age, sex, cause, year, ph_rr_ir = rr_ir, ph_rr_cf = rr_cf)],
                by = c("age", "sex", "cause", "year"), all.x = TRUE)
  auth[is.na(ph_rr_ir), ph_rr_ir := 1][is.na(ph_rr_cf), ph_rr_cf := 1]
  auth[, `:=`(eff_ir = ph_joint_multiplier(IR, eff_ir, ph_rr_ir),
              eff_cf = ph_joint_multiplier(CF, eff_cf, ph_rr_cf))]
  auth[, `:=`(IR_eff = IR * eff_ir, CF_eff = CF * eff_cf)]
  auth[]
}

#---------------------------------------------------------------------------
# Projection-grain inputs for one resolved configuration and one country
#---------------------------------------------------------------------------
sh_build_inputs <- function(L, iso3, cfg, dm_prev, htn_prep = NULL, variant = "primary") {
  P <- L$params; Country <- sh_location_name(L, iso3)
  base_country <- L$baseline[location == Country]
  years <- sort(unique(base_country$year))
  keys <- c("age", "sex", "location", "cause", "year")
  eff <- unique(base_country[, ..keys])
  eff[, `:=`(eff_ir = 1, eff_cf = 1)]
  apply_eff <- function(eff, add) {
    add <- add[, .(age, sex, location, cause, year, ir2 = eff_ir, cf2 = eff_cf)]
    eff <- merge(eff, add, by = keys, all.x = TRUE)
    eff[is.na(ir2), ir2 := 1][is.na(cf2), cf2 := 1]
    eff[, `:=`(eff_ir = eff_ir * ir2, eff_cf = eff_cf * cf2)]
    eff[, c("ir2", "cf2") := NULL]
    eff
  }
  sel_iso <- iso3
  pth <- cfg$paths[cfg$paths$iso3 == sel_iso]
  path_of <- function(cond, stg) {
    p <- pth[condition == cond & stage == stg]
    list(rate = p$rate[match(years, p$year)], ref = p$ref[1])
  }
  # first year any clinical path departs from the reference (06: scale start)
  moved <- pth[abs(rate - ref) > 0 & ((condition == "HTN" & cfg$htn_on) | (condition == "DM" & cfg$dm_on)), year]
  first_year <- if (length(moved)) min(moved) else max(years) + 1L

  cas <- NULL
  if (isTRUE(cfg$dm_on)) {
    Mp <- path_of("DM", "management"); Cp <- path_of("DM", "control")
    cas <- sh_dm_cascade(L, Mp$rate, Cp$rate, Mp$ref, Cp$ref, years, variant)
  }
  if (isTRUE(cfg$htn_on)) {
    if (is.null(htn_prep)) htn_prep <- sh_htn_prepare(L, iso3)
    Hc <- path_of("HTN", "control")
    mult <- if (isTRUE(cfg$dm_on)) cas$mult[, .(year, m = m_ihd_ir)] else NULL
    eff <- apply_eff(eff, sh_htn_effect(L, htn_prep, Hc$rate, years, Hc$ref, first_year, mult))
  }
  if (isTRUE(cfg$dm_on))
    eff <- apply_eff(eff, sh_dm_effect(L, Country, cas, dm_prev, ihd_via_share = !isTRUE(cfg$htn_on), years = years))

  auth <- merge(base_country, eff, by = keys, all.x = TRUE)
  auth[is.na(eff_ir), eff_ir := 1][is.na(eff_cf), eff_cf := 1]
  if (!is.null(cfg$ph) && is.null(cfg$ph$links)) stop("PH links are unresolved: pass the PH registry to sh_resolve_configuration().", call. = FALSE)
  if (!is.null(cfg$ph) && length(cfg$ph$links)) {
    ph_tab <- sh_ph_effect_table(L, Country, cfg$ph$links, cfg$ph$start_year, cfg$ph$target_year, years)
    auth <- sh_apply_ph_effects(auth, ph_tab)
  } else {
    auth[, `:=`(IR_eff = IR * eff_ir, CF_eff = CF * eff_cf)]
  }
  attr(auth, "dm_cascade") <- cas
  auth[]
}

#---------------------------------------------------------------------------
# Engine call with the WPP residual and the invariant repair (06 section 6)
#---------------------------------------------------------------------------
sh_project <- function(L, auth, residual = NULL, prev_share = NULL) {
  rates <- auth[, .(age, sex, cause, year, IR = IR_eff, CF = CF_eff,
                    BG.mx, BG.mx.all, covid.mx, PREVt0, DIS.mx.t0, Nx)]
  res <- sh_project_states(rates, open_age = L$params$OPEN_AGE, residual = residual, prev_share = prev_share)
  bad <- res[, abs(well + sick - pop) > 1e-6]
  if (any(bad)) {
    res[bad, sick := pmin(sick, pop)]
    res[bad, well := pmax(pop - sick, 0)]
    attr(res, "invariant_repairs") <- sum(bad)
  }
  res
}

# Reference projection for one country (the Programme-progress comparator):
# pure survival on the calibrated baseline, from which the dynamic dm2
# prevalence and the WPP residual are derived; the residual is then applied.
sh_reference_run <- function(L, iso3) {
  Country <- sh_location_name(L, iso3)
  auth <- copy(L$baseline[location == Country])
  auth[, `:=`(eff_ir = 1, eff_cf = 1, IR_eff = IR, CF_eff = CF)]
  raw <- sh_project(L, auth)
  dm_prev <- raw[cause == "dm2", .(age, sex, year, p_D = fifelse(pop > 0, sick / pop, 0))]
  wpp_pop <- unique(auth[, .(age, sex, year, Nx)])
  residual <- sh_demographic_residual(raw, wpp_pop, init_year = L$params$INIT_YEAR)
  prev_share <- sh_prev_structure(raw)
  res <- sh_apply_residual(raw, residual, prev_share)
  list(iso3 = iso3, states = res, dm_prev = dm_prev, residual = residual, prev_share = prev_share)
}

# One projection (states) for a resolved configuration and one country.
sh_project_configuration <- function(L, ref, cfg, htn_prep = NULL) {
  auth <- sh_build_inputs(L, ref$iso3, cfg, ref$dm_prev, htn_prep)
  sh_project(L, auth, residual = ref$residual, prev_share = ref$prev_share)
}

#---------------------------------------------------------------------------
# sh_run_configuration(): specification -> annual contrast rows
#   L  : locked inputs (locked_inputs.rds)
#   R  : reference runs (reference_runs.rds): per country the reference run
#        inputs and the aggregates of both comparators
#   progress(k, n, iso3) is called after each country (optional)
# Returns list(results, coverage, spec_hash, spec_json, geography, timing).
#---------------------------------------------------------------------------
sh_run_configuration <- function(L, R, spec, geography = NULL, progress = NULL,
                                 clinical_background = "comparator") {
  v <- sh_validate_spec(spec)
  if (!v$ok) stop("Invalid specification: ", paste(v$errors, collapse = " "), call. = FALSE)
  nn <- sh_spec_normalise(spec)
  geo <- if (is.null(geography)) nn$geography else sort(unique(geography))
  cfg <- sh_resolve_configuration(spec, L$anchors, L$ph$registry, years = L$params$YEARS,
                                  role = "scenario", clinical_background = clinical_background)
  comp_key <- if (nn$spec$starting_point == "programme_progress") "agg_pp" else "agg_fm"
  t0 <- Sys.time(); scen <- list(); comp <- list()
  for (k in seq_along(geo)) {
    i <- geo[k]; rc <- R$countries[[i]]
    ref <- list(iso3 = i, dm_prev = rc$dm_prev, residual = rc$residual, prev_share = rc$prev_share)
    st <- sh_project_configuration(L, ref, cfg)
    scen[[i]] <- sh_projection_aggregates(L, st, i)
    comp[[i]] <- rc[[comp_key]]
    if (is.function(progress)) progress(k, length(geo), i)
  }
  rows <- sh_contrast_rows(L, scen, comp, region = setequal(geo, SH_COUNTRY_IDS))
  cov <- sh_coverage_table(spec, L$anchors, L$eligible)
  cov <- cov[location_id %in% c(geo, if (setequal(geo, SH_COUNTRY_IDS)) SH_REGION_ID)]
  list(results = rows, coverage = cov, spec_hash = sh_spec_hash(spec), spec_json = sh_spec_to_json(spec),
       geography = geo, timing = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}
