#===========================================================================
# R/ph_effects.R  --  public-health (MPOWER / SHAKE / REPLACE) effect algebra
#---------------------------------------------------------------------------
# Pure, side-effect-free building blocks of the SEAHEARTS public-health module
# (approved 2026-10-24; spec dev/seahearts_public_health_module.md). Every
# function here is a transparent R translation of a calculation defined in the
# mandatory workbook data/interim/SEAHEARTS_public_health_model_inputs_simplified
# .xlsx (sheet Countdown_Methods M01-M16, Policy_Levers, Exposure_Targets,
# Risk_Response, Model_Input_View). They are sourced by scripts/04 and 06 and
# exercised directly by tests/testthat/test-ph-effects.R.
#
# NOTHING in this file reads a file, a global, or the workbook: stage 04 passes
# the validated workbook primitives in, stage 06 passes the compiled contracts.
#
# UNITS (kept distinct throughout):
#   * policy scores            0 / 0.5 / 1 (Assumptions regulatory_*_score)
#   * tax share                share of retail price (0-1)
#   * relative reduction       fraction of the baseline exposure removed (0-1)
#   * smoking prevalence       proportion (0-1)
#   * sodium exposure          g sodium / day
#   * industrial TFA exposure  percentage POINTS of energy (RR per 1 point)
#   * RR / HR                  rate ratio (hazard scale), current vs non-smoker
#   * ERD                      excess-risk decline, proportion of the excess
#                              hazard removed after cessation (Jha 2024)
#   * p0, p_C, p_J             annual transition PROBABILITIES (engine scale)
#
# SIGN / DIRECTION: a "reduction" is >= 0 and lowers exposure; a rate ratio
# RR_eff <= 1 lowers the transition; the engine multiplier eff = p_J / p0.
#===========================================================================

suppressWarnings(suppressMessages({ library(data.table) }))

# --- tiny validators ---------------------------------------------------------
.ph_num <- function(x, what, lo = -Inf, hi = Inf) {
  if (any(!is.finite(x)))
    stop(sprintf("ph: %s must be finite (got NA/Inf).", what), call. = FALSE)
  if (any(x < lo - 1e-12) || any(x > hi + 1e-12))
    stop(sprintf("ph: %s outside [%s, %s].", what, lo, hi), call. = FALSE)
  invisible(TRUE)
}

#===========================================================================
# 1. Policy scores, gaps and relative reductions (Countdown_Methods M02-M05, M15)
#===========================================================================

# M03 regulatory gap: gap = max(0, full_score - current_score). A policy already
# at its full score has NO incremental regulatory benefit (M15).
ph_regulatory_gap <- function(current_level, full_target_level) {
  .ph_num(current_level, "current_policy_level", 0, 1)
  .ph_num(full_target_level, "full_target_level", 0, 1)
  pmax(0, full_target_level - current_level)
}

# M03 relative reduction = full_component_effect * gap * real_world_multiplier.
# (Workbook Policy_Levers!Q for lever_method == "regulatory_gap_multiplicative".)
ph_regulatory_reduction <- function(full_effect, gap, real_world_multiplier = 1) {
  .ph_num(full_effect, "full_component_effect", 0, 1)
  .ph_num(gap, "full_gap", 0, 1)
  .ph_num(real_world_multiplier, "real_world_effect_multiplier", 0, 1)
  full_effect * gap * real_world_multiplier
}

# M04 tobacco tax: price_change = max(0, (1 - current_share)/(1 - full_share) - 1).
# The remaining price effect depends ONLY on the tax-share gap, never on the
# MPOWER "R" status score (M15: full tax effects follow the tax-share gap).
ph_tax_price_change <- function(current_tax_share, full_tax_share) {
  .ph_num(current_tax_share, "current_tax_share", 0, 1)
  .ph_num(full_tax_share, "full_tax_share", 0, 1)
  if (any(full_tax_share >= 1))
    stop("ph_tax_price_change: full_tax_share must be < 1 (division by zero).", call. = FALSE)
  pmax(0, (1 - current_tax_share) / (1 - full_tax_share) - 1)
}

# M04 smoking reduction = |elasticity| * price_change. Replicates the workbook
# EXACTLY: a linear (not constant-elasticity) response, uncapped here; the
# exposure target later floors prevalence at zero (ph_exposure_target). The
# real-world multiplier is NOT applied to the tax lever in the workbook (Q2 has
# no Assumptions!$B$30 term) and is therefore not applied here either.
ph_tax_reduction <- function(elasticity, price_change) {
  .ph_num(elasticity, "tobacco_price_elasticity")
  .ph_num(price_change, "price_change", 0)
  abs(elasticity) * price_change
}

# M02 / Status_Summary: TFA policy score from the REPLACE indicator pattern.
#   best practice (2g limit OR PHO ban)  -> full score
#   else any complementary measure        -> partial score
#   else                                  -> none score
ph_tfa_policy_score <- function(best_practice, complementary_any,
                                none_score = 0, partial_score = 0.5, full_score = 1) {
  .ph_num(best_practice, "tfa_best_practice", 0, 1)
  .ph_num(complementary_any, "tfa_complementary_any", 0, 1)
  fifelse(best_practice == 1, full_score, fifelse(complementary_any == 1, partial_score, none_score))
}

# M05 TFA effective baseline score = min(policy score, enforcement score).
ph_tfa_effective_score <- function(policy_score, enforcement_score) {
  .ph_num(policy_score, "current_tfa_policy_score", 0, 1)
  .ph_num(enforcement_score, "current_tfa_enforcement_score", 0, 1)
  pmin(policy_score, enforcement_score)
}

#===========================================================================
# 2. Exposure targets (M06) and the approved package-combination rules
#===========================================================================

# M06 target = max(floor, baseline * (1 - reduction)).
# A baseline already BELOW the floor would imply an exposure INCREASE under the
# literal formula; the model never increases exposure, so the absolute change is
# clamped at zero and the row is flagged (see ph_exposure_change).
ph_exposure_target <- function(baseline, reduction, floor = 0) {
  .ph_num(baseline, "baseline_exposure", 0)
  .ph_num(reduction, "policy_reduction", 0)
  .ph_num(floor, "exposure_floor", 0)
  pmax(floor, baseline * (1 - reduction))
}

# Absolute and relative change with the below-floor guard.
ph_exposure_change <- function(baseline, target) {
  abs_red <- baseline - target
  below_floor <- abs_red < -1e-12          # target above baseline: floor binds
  abs_red[below_floor] <- 0
  rel_red <- fifelse(baseline > 0, abs_red / baseline, 0)
  list(absolute_reduction = abs_red, relative_reduction = rel_red,
       baseline_below_floor = below_floor)
}

# APPROVED METHODOLOGICAL EXCEPTION (user approval 2026-10-24, assumption
# PH-COMBINE-01): components acting on the SAME risk are combined on the
# EXPOSURE scale, then ONE rate ratio is formed per risk, then rate ratios are
# multiplied ACROSS risks (M12). The workbook's literal rule multiplies
# per-component rate ratios; that literal product is still reproduced for audit
# (ph_full_effect_at_target) but is not what the projection applies.
#
# Smoking: relative reductions combine multiplicatively on prevalence
#   r_pkg = 1 - prod(1 - r_i)      (saturates below 100%, never negative prevalence)
ph_combine_relative_reductions <- function(r) {
  if (!length(r)) return(0)
  .ph_num(r, "relative_reduction", 0, 1)
  1 - prod(1 - r)
}

# Sodium / TFA: absolute reductions ADD, then the floor is applied ONCE to the
# package target:  delta_pkg = min(sum(delta_i), max(0, baseline - floor)).
ph_combine_absolute_reductions <- function(delta, baseline, floor = 0) {
  if (!length(delta)) return(0)
  .ph_num(delta, "absolute_reduction", 0)
  .ph_num(baseline, "baseline_exposure", 0)
  .ph_num(floor, "exposure_floor", 0)
  min(sum(delta), max(0, baseline - floor))
}

#===========================================================================
# 3. Timing (M14): 2025 anchor, linear scale-up 2026-2030, held to 2050
#===========================================================================

# Fraction of the full exposure change achieved by (the end of) year y:
#   f(y) = clamp((y - anchor) / (target - anchor), 0, 1)
# anchor = current_policy_anchor_year (2025) = scale_start_year - 1, so the first
# implementation year (2026) carries 1/5 of the change and 2030 the whole change.
ph_ramp_fraction <- function(years, anchor_year, target_year) {
  if (target_year <= anchor_year)
    stop("ph_ramp_fraction: target_year must exceed anchor_year.", call. = FALSE)
  pmin(pmax((years - anchor_year) / (target_year - anchor_year), 0), 1)
}

#===========================================================================
# 4. Response functions (M07-M09, M13)
#===========================================================================

# M08 log-linear response: RR_eff = RR_per_unit ^ (-delta), delta >= 0 in the
# response's own unit (g sodium/day; percentage points of energy).
ph_loglinear_rr <- function(rr_per_unit, delta) {
  .ph_num(rr_per_unit, "rr_per_unit", 0)
  .ph_num(delta, "absolute_exposure_reduction", 0)
  rr_per_unit ^ (-delta)
}

# M07 prevalence-shift response for a binary exposure with population RR:
#   RR_eff = (1 + P1 * (RR - 1)) / (1 + P0 * (RR - 1))
# where P1 is the EFFECTIVE prevalence after crediting realised quitting.
ph_prevalence_shift_rr <- function(P0, P1, RR) {
  .ph_num(P0, "baseline_prevalence", 0, 1)
  .ph_num(P1, "effective_prevalence", 0, 1)
  .ph_num(RR, "RR", 0)
  (1 + P1 * (RR - 1)) / (1 + P0 * (RR - 1))
}

# M13 probability conversion: p1 = 1 - (1 - p0)^RR (hazard-scale ratio applied
# to an annual probability).
ph_prob_from_rr <- function(p0, rr) {
  .ph_num(p0, "p0", 0, 1)
  .ph_num(rr, "rr", 0)
  1 - (1 - p0) ^ rr
}

# JOINT / PH multiplier handed to the engine (approved rule, 2026-10-24):
#   p_C = p0 * eff_clin            (clinical multiplier applied ONCE, upstream)
#   p_J = 1 - (1 - p_C)^RR_PH      (PH rate ratio applied ONCE, on the hazard scale)
#   eff = p_J / p0  if p0 > 0 else 1   (p_J is 0 whenever p0 is 0)
# With eff_clin == 1 this is exactly M13; with RR_PH == 1 it returns eff_clin.
ph_joint_multiplier <- function(p0, eff_clin, rr_ph) {
  .ph_num(p0, "p0", 0, 1)
  .ph_num(eff_clin, "eff_clin", 0)
  .ph_num(rr_ph, "RR_PH", 0)
  p_C <- pmin(p0 * eff_clin, 1)
  p_J <- 1 - (1 - p_C) ^ rr_ph
  out <- fifelse(p0 > 0, p_J / p0, 1)
  # RR_PH == 1 (no PH exposure change) returns the clinical multiplier EXACTLY,
  # not up to floating-point rounding of (1 - (1 - p))/p: a no-effect PH
  # scenario must reproduce its comparator / clinical reference bit for bit.
  # (p0 == 0 keeps the documented multiplier 1: the transition cannot occur.)
  n <- length(out); ec <- rep_len(eff_clin, n); rp <- rep_len(rr_ph, n); pz <- rep_len(p0, n) > 0
  out[rp == 1 & pz] <- ec[rp == 1 & pz]
  out
}

#===========================================================================
# 5. Tobacco timing: annual quitting cohorts (M10, M11)
#===========================================================================

# Quitting cohorts created by the ramped prevalence path. The unlagged scenario
# prevalence is P1(y) = P0 * (1 - r_total * f(y)); the cohort quitting in year k
# is the decrement q_k = P0 * r_total * (f(k) - f(k-1)). Cohorts are created ONLY
# by the 2026-2030 increments; each is credited once and ages with time.
ph_quit_cohorts <- function(P0, r_total, years, anchor_year, target_year) {
  .ph_num(P0, "baseline_prevalence", 0, 1)
  .ph_num(r_total, "total_relative_reduction", 0, 1)
  years <- sort(as.integer(years))
  f  <- ph_ramp_fraction(years, anchor_year, target_year)
  fp <- ph_ramp_fraction(years - 1L, anchor_year, target_year)
  data.table(quit_year = years, ramp_fraction = f,
             q = P0 * r_total * (f - fp),
             P1_unlagged = P0 * (1 - r_total * f))
}

# Duration band labels used by the Jha scalar table.
ph_duration_band <- function(d) {
  fifelse(d < 0, NA_character_, fifelse(d < 3, "LT3", fifelse(d < 10, "Y3_9", "GE10")))
}

# T2DM delayed exponential realisation (Risk_Response LAG_TOB_T2DM_PROXY):
#   rate r = 1 - (1 - fraction_year10)^(1 / full_effect_year)   (formula-derived)
#   realised fraction at duration d = 1 - (1 - r)^d  (0 in the quitting year)
ph_t2dm_rate_from_fraction <- function(fraction_year10, full_effect_year) {
  .ph_num(fraction_year10, "tobacco_t2dm_effect_fraction_year10", 0, 1)
  .ph_num(full_effect_year, "tobacco_cvd_full_effect_year", 1)
  1 - (1 - fraction_year10) ^ (1 / full_effect_year)
}
ph_t2dm_realisation <- function(d, r) {
  .ph_num(r, "t2dm_remaining_effect_rate", 0, 1)
  fifelse(d < 0, 0, 1 - (1 - r) ^ d)
}

# Per (sex, age, year) rate ratio for ONE smoking link, from annual quitting
# cohorts weighted by an age/sex/duration realisation weight.
#   kind = "incidence_jha" : weight = normalised Jha scalar (fraction of 10+ y effect)
#                            RR_eff = (1 + (P0 - R_t)(RR - 1)) / (1 + P0 (RR - 1))
#   kind = "mortality_jha" : weight = Jha ERD proportion (excess-risk decline);
#                            quitters keep (1 - ERD_d) of the excess hazard, so
#                            RR_eff = (1 + P0(HR-1) - R_t (HR-1)) / (1 + P0(HR-1))
#                            with R_t = sum_k q_k ERD_{d_k}  (the same algebra
#                            as the workbook's illustrative M11 formula, with the
#                            pooled HR / pooled ERD replaced by sex-, age- and
#                            duration-specific values)
#   kind = "incidence_t2dm": weight = 1 - (1 - r)^d (delayed exponential)
# The weight is looked up by ATTAINED age in year t and years since quitting
# (d = t - k, 0 in the quitting year), per the Jha 2024 design (age group of the
# person observed; see dev plan and Risk_Response age_start/age_stop).
# `response` is a named numeric vector by sex (Male/Female) or a scalar.
# Ages outside [age_lo, age_hi] and years before the first cohort get RR 1.
ph_smoking_rr_table <- function(P0, cohorts, response, kind, ages, sexes, years,
                                age_lo, age_hi, jha = NULL, t2dm_rate = NULL) {
  kind <- match.arg(kind, c("incidence_jha", "mortality_jha", "incidence_t2dm"))
  .ph_num(P0, "baseline_prevalence", 0, 1)
  years <- sort(as.integer(years))
  grid <- CJ(sex = sexes, age = as.integer(ages), year = years)
  coh  <- as.data.table(cohorts)[q > 0, .(quit_year, q)]
  grid[, R := 0]
  if (nrow(coh)) {
    x <- grid[, .(sex, age, year)][coh, on = .(year >= quit_year), allow.cartesian = TRUE,
                                   .(sex, age, year = x.year, quit_year = i.quit_year, q = i.q)]
    x[, d := year - quit_year]
    if (kind == "incidence_t2dm") {
      if (is.null(t2dm_rate)) stop("ph_smoking_rr_table: t2dm_rate required.", call. = FALSE)
      x[, w := ph_t2dm_realisation(d, t2dm_rate)]
    } else {
      if (is.null(jha)) stop("ph_smoking_rr_table: jha scalar table required.", call. = FALSE)
      jha <- as.data.table(jha)
      req <- c("sex", "age_lo", "age_hi", "duration_band", "erd", "scalar_norm")
      if (length(setdiff(req, names(jha))))
        stop("ph_smoking_rr_table: jha table missing ", paste(setdiff(req, names(jha)), collapse = ", "), call. = FALSE)
      x[, duration_band := ph_duration_band(d)]
      wcol <- if (kind == "incidence_jha") "scalar_norm" else "erd"
      x <- jha[, .(sex, age_lo, age_hi, duration_band, w = get(wcol))][
        x, on = .(sex, duration_band, age_lo <= age, age_hi >= age),
        .(sex = i.sex, age = i.age, year = i.year, q = i.q, d = i.d, w = x.w)]
      # inside the response age scope every (sex, age, duration) MUST resolve
      miss <- x[age >= age_lo & age <= age_hi & is.na(w), .N]
      if (miss > 0)
        stop(sprintf("ph_smoking_rr_table: %d (sex, age, duration) cells have no Jha scalar inside the response age scope.", miss), call. = FALSE)
      x[is.na(w), w := 0]
    }
    R <- x[, .(R = sum(q * w)), by = .(sex, age, year)]
    grid[R, R := i.R, on = .(sex, age, year)]
  }
  resp <- if (length(response) == 1L && is.null(names(response))) setNames(rep(response, length(sexes)), sexes) else response
  if (length(setdiff(sexes, names(resp))))
    stop("ph_smoking_rr_table: response value missing for sex ", paste(setdiff(sexes, names(resp)), collapse = ","), call. = FALSE)
  grid[, RR := resp[sex]]
  grid[, rr := ph_prevalence_shift_rr(P0, pmax(P0 - R, 0), RR)]
  grid[age < age_lo | age > age_hi, rr := 1]
  grid[, c("R", "RR") := NULL]
  grid[]
}

# Per (sex, age, year) rate ratio for ONE log-linear risk (sodium / TFA): the
# absolute package reduction follows the ramp with no additional lag
# (Effect_Parameters lag_model "immediate_after_full_implementation", parameter 1:
# approved reading = effect tracks the ramped exposure in the same year).
ph_loglinear_rr_table <- function(delta_pkg, rr_per_unit, ages, sexes, years,
                                  anchor_year, target_year, age_lo, age_hi, lag_parameter = 1) {
  .ph_num(delta_pkg, "absolute_package_reduction", 0)
  .ph_num(lag_parameter, "lag_parameter", 0, 1)
  years <- sort(as.integer(years))
  grid <- CJ(sex = sexes, age = as.integer(ages), year = years)
  f <- ph_ramp_fraction(years, anchor_year, target_year) * lag_parameter
  grid[, rr := ph_loglinear_rr(rr_per_unit, delta_pkg * f[match(year, years)])]
  grid[age < age_lo | age > age_hi, rr := 1]
  grid[]
}

#===========================================================================
# 6. Workbook reconciliation helpers (Model_Input_View!V, column full_effect_at_target)
#===========================================================================
# Reproduces the workbook's per-link "full effect at target" audit formula
# EXACTLY so R can be reconciled to the cached Excel value:
#   direct_smoking_prevalence_shift_rr : 1 - (1 + M(Q-1)) / (1 + L(Q-1))
#   tobacco_mortality_prevalence_shift_rr: 1 - (1 + M(Q-1) + (L-M)((1+(1-ERD)(Q-1))-1)) / (1 + L(Q-1))
#   direct_loglinear_rr_per_unit_reduction: 1 - 1 / Q^(L-M)
# (L = baseline exposure, M = target exposure, Q = response value, ERD = pooled
#  10+ year excess-risk decline). The mortality formula is the workbook's
#  ILLUSTRATIVE pooled calculation, not the projection parameters.
ph_full_effect_at_target <- function(effect_model, baseline, target, response, erd_pooled = NA_real_) {
  out <- rep(0, length(effect_model))
  i1 <- effect_model == "direct_smoking_prevalence_shift_rr"
  i2 <- effect_model == "tobacco_mortality_prevalence_shift_rr"
  i3 <- effect_model == "direct_loglinear_rr_per_unit_reduction"
  L <- baseline; M <- target; Q <- response
  out[i1] <- 1 - (1 + M[i1] * (Q[i1] - 1)) / (1 + L[i1] * (Q[i1] - 1))
  out[i2] <- 1 - (1 + M[i2] * (Q[i2] - 1) + (L[i2] - M[i2]) * ((1 + (1 - erd_pooled) * (Q[i2] - 1)) - 1)) /
    (1 + L[i2] * (Q[i2] - 1))
  out[i3] <- 1 - 1 / (Q[i3] ^ (L[i3] - M[i3]))
  out
}
