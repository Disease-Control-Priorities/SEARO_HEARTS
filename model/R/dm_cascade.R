#===========================================================================
# R/dm_cascade.R  --  diabetes management/control cascade: comparator-rebased
#                     risk mixture, distributed clinical-effect lag, diabetic
#                     share of IHD events, and strict effect-parameter lookup.
#---------------------------------------------------------------------------
# These are the pure, side-effect-free building blocks of the repaired DM
# intervention model (see dev/rebuild_seahearts_diabetes_model.md and the
# workbook Clinical_Methods sheet M04/M05/M14-M18). They are sourced by
# scripts/06_run_scenarios.R and exercised directly by tests/testthat.
#
# CASCADE STATES (fractions among ADULTS WITH DIABETES, in a stratum/year)
#   M  = management (treated) coverage           0 <= C <= M <= 1
#   C  = control (treated + at target) coverage
#   U  = M - C = managed but uncontrolled
# Absolute risk mixture for a full-control relative risk RR and a managed-but-
# uncontrolled partial weight w (M05: RR_partial = RR^w = exp(w * log RR)):
#   B(M,C) = (1 - M) + (M - C) * RR^w + C * RR
# The scenario effect is the COMPARATOR-REBASED multiplier (M14):
#   multiplier = B(M1, C1) / B(M0, C0)
# This replaces the deprecated delta-based rate = 1 - dctrl*(1-RR) - U*(1-RR^w),
# which implicitly assumed an untreated comparator and mishandled overlap.
#===========================================================================

# --- Validate a single cascade point (vectorised) --------------------------
.validate_cascade <- function(M, C, tol = 1e-9, where = "cascade") {
  if (any(!is.finite(M)) || any(!is.finite(C)))
    stop(sprintf("%s: non-finite management/control coverage.", where), call. = FALSE)
  if (any(M < -tol) || any(M > 1 + tol))
    stop(sprintf("%s: management coverage outside [0,1].", where), call. = FALSE)
  if (any(C < -tol) || any(C > 1 + tol))
    stop(sprintf("%s: control coverage outside [0,1].", where), call. = FALSE)
  if (any(C > M + tol))
    stop(sprintf("%s: control coverage exceeds management coverage (cascade must nest 0<=C<=M<=1).",
                 where), call. = FALSE)
  invisible(TRUE)
}

# --- Partial (managed-but-uncontrolled) relative risk: RR^w (M05) ----------
rr_partial <- function(RR, w) {
  if (any(!is.finite(RR)) || any(RR < 0))
    stop("rr_partial: RR must be finite and non-negative.", call. = FALSE)
  if (any(!is.finite(w)) || any(w < 0) || any(w > 1))
    stop("rr_partial: partial weight w must be in [0,1].", call. = FALSE)
  RR ^ w
}

# --- Absolute risk mixture B(M,C) among adults with diabetes ---------------
risk_mixture <- function(M, C, RR, w, validate = TRUE, where = "risk_mixture") {
  if (isTRUE(validate)) .validate_cascade(M, C, where = where)
  rp <- rr_partial(RR, w)
  (1 - M) + (M - C) * rp + C * RR
}

# --- Comparator-rebased multiplier B(M1,C1)/B(M0,C0) (M14) ------------------
# Returns the ratio of the scenario risk mixture to the comparator risk
# mixture. Equals exactly 1 when (M1,C1)==(M0,C0) or when RR==1.
cascade_multiplier <- function(M0, C0, M1, C1, RR, w, validate = TRUE) {
  .validate_cascade(M0, C0, where = "cascade_multiplier(comparator)")
  .validate_cascade(M1, C1, where = "cascade_multiplier(scenario)")
  B0 <- risk_mixture(M0, C0, RR, w, validate = FALSE)
  B1 <- risk_mixture(M1, C1, RR, w, validate = FALSE)
  if (any(!is.finite(B0)) || any(B0 <= 0))
    stop("cascade_multiplier: comparator risk mixture is non-positive.", call. = FALSE)
  B1 / B0
}

#===========================================================================
# Distributed clinical-effect lag (M15)
#---------------------------------------------------------------------------
# g(k; L) = min(max(k / L, 0), 1): a coverage increment achieved by the END of
# year t contributes NO benefit in year t (k = 0 -> g = 0) and reaches its full
# effect only after L complete years (k = L -> g = 1). The lag is convolved with
# the ANNUAL INCREMENTS of the absolute coverage path, not applied by shifting
# the final target. L = 0 disables the lag (full effect immediately).
#===========================================================================
lag_weight <- function(k, L) {
  if (!is.finite(L) || L < 0) stop("lag_weight: L must be finite and >= 0.", call. = FALSE)
  if (L == 0) return(as.numeric(k >= 0))          # no lag: instantaneous
  pmin(pmax(k / L, 0), 1)
}

# Reconstruct the lag-adjusted absolute coverage path for a SINGLE stratum.
#   base        : comparator coverage level (M0 or C0), assumed already matured
#   target_path : numeric vector indexed by `years`, the UNLAGGED scenario path
#                 (ramp comparator -> target over [start,target], then held)
#   years       : integer vector, strictly increasing, same length as target_path
#   L           : clinical_effect_lag_years
# The comparator level `base` contributes at full weight (pre-existing coverage);
# only the incremental changes above the previous year are lagged. Returns the
# lag-adjusted coverage for each year in `years`.
apply_coverage_lag <- function(target_path, years, base, L) {
  n <- length(years)
  if (length(target_path) != n)
    stop("apply_coverage_lag: target_path and years length mismatch.", call. = FALSE)
  if (is.unsorted(years, strictly = TRUE))
    stop("apply_coverage_lag: years must be strictly increasing.", call. = FALSE)
  # annual increments of the unlagged path; the pre-window level is `base`.
  prev <- c(base, target_path[-n])
  incr <- target_path - prev
  out  <- numeric(n)
  for (i in seq_len(n)) {
    # increments achieved by end of year years[j] (j <= i) contribute
    # g(years[i] - years[j]; L); the matured comparator base contributes in full.
    k <- years[i] - years[seq_len(i)]
    out[i] <- base + sum(incr[seq_len(i)] * lag_weight(k, L))
  }
  out
}

# Build the UNLAGGED linear-ramp target path from comparator `base` to `target`
# over [start_year, target_year], held flat afterwards; equals `base` before
# start_year (no pre-programme benefit). Vectorised over `years`.
ramp_target_path <- function(years, base, target, start_year, target_year) {
  span <- target_year - start_year
  frac <- if (span <= 0) as.numeric(years >= start_year)     # step at start_year
          else pmin(pmax((years - start_year) / span, 0), 1)
  base + (target - base) * frac
}

#===========================================================================
# Diabetic share of IHD events (M16)
#---------------------------------------------------------------------------
# For the shared IHD pathway, the fraction of IHD incidence attributable to
# adults with diabetes is an EVENT share, not the marginal DM prevalence:
#   q_D_IHD = p_D * RR_IHD_DM / [ (1 - p_D) + p_D * RR_IHD_DM ]
# where p_D is diabetes prevalence and RR_IHD_DM is the IHD incidence-rate ratio
# for adults with vs without diabetes. RR_IHD_DM = 1 recovers q_D = p_D.
#===========================================================================
ihd_diabetic_event_share <- function(p_D, rr_ihd_dm) {
  if (any(!is.finite(p_D)) || any(p_D < 0) || any(p_D > 1))
    stop("ihd_diabetic_event_share: p_D outside [0,1].", call. = FALSE)
  if (!is.finite(rr_ihd_dm) || rr_ihd_dm <= 0)
    stop("ihd_diabetic_event_share: RR_IHD_DM must be finite and positive.", call. = FALSE)
  num <- p_D * rr_ihd_dm
  num / ((1 - p_D) + num)
}

# Fold a DM-among-diabetes multiplier into a population-level IHD multiplier via
# the diabetic event share: IHD_mult = 1 - q_D_IHD * (1 - dm_mult_among_diabetes).
ihd_population_multiplier <- function(q_D_IHD, dm_mult_among_diabetes) {
  1 - q_D_IHD * (1 - dm_mult_among_diabetes)
}

#===========================================================================
# Strict effect-parameter lookup
#---------------------------------------------------------------------------
# Requires EXACTLY ONE applicable parameter row per (model_code, transition,
# variant). Stops with an informative error on zero or duplicate matches; never
# returns NA to be silently reset to "no effect". Parameter selection is by
# TRANSITION: incidence/progression (IR) effects stay at their primary values
# for every variant, and only the case-fatality (CF) rows switch between the
# primary specification and the `conservative_no_cf` sensitivity.
#
#   dm_eff : data.table with columns model_code, transition, scenario_variant,
#            include_primary, effect_value (and optionally lower_bound,
#            upper_bound, distribution).
#   variant: "primary" or a named sensitivity (e.g. "conservative_no_cf").
#===========================================================================
lookup_dm_effect <- function(dm_eff, model_code, transition, variant = "primary") {
  stopifnot(is.data.frame(dm_eff))
  dm_eff <- as.data.frame(dm_eff)
  if (identical(variant, "primary")) {
    sel <- dm_eff[dm_eff$model_code == model_code &
                    dm_eff$transition == transition &
                    dm_eff$include_primary == 1, , drop = FALSE]
  } else {
    # A sensitivity variant overrides ONLY the transitions for which it defines a
    # row; where it defines none, fall back to the primary row for that
    # transition (so e.g. conservative_no_cf keeps the primary IR effects).
    sv <- dm_eff[dm_eff$model_code == model_code &
                   dm_eff$transition == transition &
                   dm_eff$scenario_variant == variant, , drop = FALSE]
    sel <- if (nrow(sv) >= 1L) sv else
      dm_eff[dm_eff$model_code == model_code &
               dm_eff$transition == transition &
               dm_eff$include_primary == 1, , drop = FALSE]
  }
  if (nrow(sel) == 0L)
    stop(sprintf("lookup_dm_effect: no effect row for cause '%s' transition '%s' variant '%s'. Refusing to silently treat a missing parameter as no effect.",
                 model_code, transition, variant), call. = FALSE)
  if (nrow(sel) > 1L)
    stop(sprintf("lookup_dm_effect: %d duplicate effect rows for cause '%s' transition '%s' variant '%s'; require exactly one.",
                 nrow(sel), model_code, transition, variant), call. = FALSE)
  rr <- sel$effect_value[1]
  if (!is.finite(rr))
    stop(sprintf("lookup_dm_effect: effect_value for cause '%s' transition '%s' is non-finite.",
                 model_code, transition), call. = FALSE)
  list(rr = rr,
       lower = if ("lower_bound" %in% names(sel)) sel$lower_bound[1] else NA_real_,
       upper = if ("upper_bound" %in% names(sel)) sel$upper_bound[1] else NA_real_,
       distribution = if ("distribution" %in% names(sel)) as.character(sel$distribution[1]) else NA_character_,
       scenario_variant = as.character(sel$scenario_variant[1]),
       effect_id = if ("effect_id" %in% names(sel)) as.character(sel$effect_id[1]) else NA_character_)
}
