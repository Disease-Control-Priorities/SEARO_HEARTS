#===========================================================================
# scenario_spec.R  --  one scenario specification for every projection
#---------------------------------------------------------------------------
# Shared core (U1). Used by stage 06 (catalogue run), app_artifacts.R and the
# SEAHEARTS Health Impact Explorer (vendored byte-identically into
# SEARO_HEARTS/model/R/). Pure functions: no globals, no file access.
#
#   * trajectory     sh_trajectory_fraction()   one ramp for HTN, DM and PH (U2)
#   * specification  sh_spec_*()                schema, defaults, normalise, hash,
#                                               validate, catalogue-row mapping
#   * resolution     sh_resolve_configuration() spec -> absolute coverage paths
#                                               (multipliers, bounds, timing) + PH
#                                               link set, for scenario or comparator
#   * policy         sh_policy_applicability()  19 measures x locations
#
# Conventions
#   fraction(y) = clamp((y - (start - 1)) / (target - (start - 1)), 0, 1)
#   The year before `start_year` holds the starting level; `target_year` reaches
#   the target, which is then held to the horizon.
#   Programme progress (PP): reference (pre-programme) -> achieved 2025,
#     2024-2025 (2024 = half the increment), achievement fixed at 100%.
#   Future milestones (FM): the PP path to 2025, then achieved 2025 -> multiplied
#     target over [start_year, target_year]. A component that is switched off
#     follows its comparator's path (PP: reference; FM: achieved 2025 held).
#===========================================================================

suppressWarnings(suppressMessages({ library(data.table) }))

SH_SPEC_VERSION   <- 1L
SH_REGION_ID      <- "SEAR"
SH_COUNTRY_IDS    <- c("BGD", "BTN", "IND", "LKA", "MDV", "MMR", "NPL", "PRK", "THA", "TLS")
SH_PH_PACKAGES    <- c(mpower = "MPOWER", shake = "SHAKE", replace = "REPLACE")
SH_PP_SCALE       <- c(start_year = 2024L, target_year = 2025L)   # R19
SH_PH_DEFAULT     <- c(start_year = 2026L, target_year = 2030L)
SH_CLIN_DEFAULT   <- c(start_year = 2026L, target_year = 2030L)

#---------------------------------------------------------------------------
# Trajectory (U2): the single ramp used by HTN, DM and every PH lever
#---------------------------------------------------------------------------
sh_trajectory_fraction <- function(years, start_year, target_year) {
  start_year <- as.integer(start_year); target_year <- as.integer(target_year)
  if (length(start_year) != 1L || length(target_year) != 1L || is.na(start_year) || is.na(target_year))
    stop("sh_trajectory_fraction: start_year and target_year must be single integers.", call. = FALSE)
  if (target_year < start_year)
    stop("sh_trajectory_fraction: target_year must not precede start_year.", call. = FALSE)
  anchor <- start_year - 1L
  pmin(pmax((as.numeric(years) - anchor) / (target_year - anchor), 0), 1)
}

#---------------------------------------------------------------------------
# Schema: editable fields and their limits (no epidemiological parameter)
#---------------------------------------------------------------------------
sh_spec_schema <- function() {
  list(
    spec_version     = SH_SPEC_VERSION,
    starting_points  = c("programme_progress", "future_milestones"),
    target_basis     = list(programme_progress = "achieved_2025",
                            future_milestones  = c("national_2030", "regional_2030")),
    achievement      = list(min = 0.1, max = 1.5, step = 0.1, catalogue = c(0.5, 1.0, 1.5)),
    clin_start_year  = list(min = 2026L, max = 2035L),
    clin_target_year = list(min = 2026L, max = 2045L),
    ph_start_year    = list(min = 2026L, max = 2035L),
    ph_target_year   = list(min = 2026L, max = 2045L),
    geography        = c(list(SH_COUNTRY_IDS), as.list(SH_COUNTRY_IDS)),
    horizon          = c(2017L, 2050L),
    results_years    = c(2024L, 2050L)
  )
}

# Default specification per starting point (section 3.2).
sh_spec_default <- function(starting_point = "future_milestones") {
  starting_point <- match.arg(starting_point, c("future_milestones", "programme_progress"))
  if (starting_point == "programme_progress")
    return(list(spec_version = SH_SPEC_VERSION, starting_point = starting_point,
                clinical = list(htn = TRUE, dm = TRUE, target_basis = "achieved_2025", achievement = 1,
                                start_year = SH_PP_SCALE[["start_year"]], target_year = SH_PP_SCALE[["target_year"]]),
                public_health = NULL, geography = SH_COUNTRY_IDS))
  list(spec_version = SH_SPEC_VERSION, starting_point = starting_point,
       clinical = list(htn = TRUE, dm = TRUE, target_basis = "national_2030", achievement = 1,
                       start_year = SH_CLIN_DEFAULT[["start_year"]], target_year = SH_CLIN_DEFAULT[["target_year"]]),
       public_health = list(mpower = TRUE, shake = TRUE, replace = TRUE,
                            start_year = SH_PH_DEFAULT[["start_year"]], target_year = SH_PH_DEFAULT[["target_year"]]),
       geography = SH_COUNTRY_IDS)
}

.sh_flag <- function(x) isTRUE(as.logical(x))
.sh_int  <- function(x) if (is.null(x) || length(x) == 0L || is.na(x)) NA_integer_ else as.integer(round(as.numeric(x)))
.sh_num  <- function(x) if (is.null(x) || length(x) == 0L || is.na(x)) NA_real_ else round(as.numeric(x), 6)

#---------------------------------------------------------------------------
# Normalisation: sorted keys, canonical numbers, switched-off blocks nulled,
# geography held separately (it is not part of the contrast).
#---------------------------------------------------------------------------
sh_spec_normalise <- function(spec) {
  if (is.null(spec$starting_point)) stop("sh_spec_normalise: starting_point is required.", call. = FALSE)
  sp <- as.character(spec$starting_point)
  cl <- spec$clinical; ph <- spec$public_health
  clin <- NULL
  if (!is.null(cl) && (.sh_flag(cl$htn) || .sh_flag(cl$dm))) {
    clin <- list(achievement = .sh_num(cl$achievement), dm = .sh_flag(cl$dm), htn = .sh_flag(cl$htn),
                 start_year = .sh_int(cl$start_year), target_basis = as.character(cl$target_basis),
                 target_year = .sh_int(cl$target_year))
    if (sp == "programme_progress") {   # PP timing and achievement are fixed (R19)
      clin$achievement <- 1; clin$target_basis <- "achieved_2025"
      clin$start_year <- SH_PP_SCALE[["start_year"]]; clin$target_year <- SH_PP_SCALE[["target_year"]]
    }
  }
  pub <- NULL
  if (!is.null(ph) && (.sh_flag(ph$mpower) || .sh_flag(ph$shake) || .sh_flag(ph$replace)))
    pub <- list(mpower = .sh_flag(ph$mpower), replace = .sh_flag(ph$replace), shake = .sh_flag(ph$shake),
                start_year = .sh_int(ph$start_year), target_year = .sh_int(ph$target_year))
  geo <- spec$geography
  geo <- if (is.null(geo) || identical(geo, SH_REGION_ID)) SH_COUNTRY_IDS else sort(unique(toupper(as.character(geo))))
  list(spec = list(clinical = clin, public_health = pub, spec_version = SH_SPEC_VERSION, starting_point = sp),
       geography = geo)
}

# Deterministic JSON for a normalised specification (keys sorted; null blocks
# written as null; numbers canonical). Independent of any JSON library so the
# hash cannot drift with a package version.
sh_spec_canonical_json <- function(spec) {
  n <- sh_spec_normalise(spec)$spec
  enc <- function(x) {
    if (is.null(x)) return("null")
    if (is.list(x)) {
      k <- sort(names(x))
      return(paste0("{", paste0(sprintf("\"%s\":%s", k, vapply(k, function(i) enc(x[[i]]), character(1))), collapse = ","), "}"))
    }
    if (is.logical(x)) return(if (isTRUE(x)) "true" else "false")
    if (is.numeric(x)) {
      if (is.na(x)) return("null")
      if (x == round(x)) return(sprintf("%d", as.integer(x)))
      return(sub("0+$", "", sprintf("%.6f", x)))
    }
    sprintf("\"%s\"", gsub("\"", "\\\\\"", as.character(x)))
  }
  enc(n)
}

sh_spec_hash <- function(spec) {
  digest::digest(sh_spec_canonical_json(spec), algo = "sha256", serialize = FALSE)
}

# Full JSON (canonical spec + geography) for downloads and re-runs.
sh_spec_to_json <- function(spec) {
  n <- sh_spec_normalise(spec)
  sub("}$", sprintf(",\"geography\":[%s]}", paste0("\"", n$geography, "\"", collapse = ",")),
      sh_spec_canonical_json(spec))
}

sh_spec_from_json <- function(txt) {
  x <- jsonlite::fromJSON(txt, simplifyVector = TRUE)
  x$geography <- if (is.null(x$geography)) SH_COUNTRY_IDS else as.character(x$geography)
  x
}

#---------------------------------------------------------------------------
# Validation (errors block a run; warnings do not)
#---------------------------------------------------------------------------
sh_validate_spec <- function(spec, anchors = NULL) {
  errs <- character(0); warns <- character(0)
  s  <- sh_spec_schema()
  sp <- spec$starting_point
  if (is.null(sp) || !sp %in% s$starting_points) errs <- c(errs, "Choose a starting point.")
  nn <- tryCatch(sh_spec_normalise(spec), error = function(e) NULL)
  if (is.null(nn)) return(list(ok = FALSE, errors = c(errs, "The specification could not be read."), warnings = warns))
  cl <- nn$spec$clinical; ph <- nn$spec$public_health
  if (is.null(cl) && is.null(ph)) errs <- c(errs, "Switch on at least one component.")
  if (identical(sp, "programme_progress") && !is.null(ph))
    errs <- c(errs, "Programme progress has no public-health component.")
  if (!is.null(cl) && identical(sp, "future_milestones")) {
    if (!cl$target_basis %in% s$target_basis$future_milestones) errs <- c(errs, "Choose national or regional 2030 targets.")
    a <- cl$achievement
    if (is.na(a) || a < s$achievement$min - 1e-9 || a > s$achievement$max + 1e-9)
      errs <- c(errs, sprintf("Target achievement must be between %d%% and %d%%.", 100 * s$achievement$min, 100 * s$achievement$max))
    else if (abs(a / s$achievement$step - round(a / s$achievement$step)) > 1e-6)
      errs <- c(errs, "Target achievement must be a multiple of 10%.")
    errs <- c(errs, .sh_check_years("Clinical", cl$start_year, cl$target_year, s$clin_start_year, s$clin_target_year))
  }
  if (!is.null(ph))
    errs <- c(errs, .sh_check_years("Public-health", ph$start_year, ph$target_year, s$ph_start_year, s$ph_target_year))
  geo <- nn$geography
  if (!length(geo) || !all(geo %in% SH_COUNTRY_IDS)) errs <- c(errs, "Choose one country or the region.")
  else if (!(length(geo) == 1L || setequal(geo, SH_COUNTRY_IDS))) errs <- c(errs, "Choose one country or the region.")
  if (!length(errs) && !is.null(anchors) && !is.null(cl) && identical(sp, "future_milestones")) {
    tg <- sh_multiplied_targets(anchors, cl$target_basis, cl$achievement)
    cap <- tg[capped == TRUE & iso3 %in% geo & ((condition == "HTN" & cl$htn) | (condition == "DM" & cl$dm))]
    if (nrow(cap)) {
      cc <- cap[, .(stages = paste(sort(unique(stage)), collapse = " and ")), by = .(iso3, condition)]
      warns <- c(warns, sprintf("Target capped for %s %s (%s): management cannot exceed 100%% and control cannot exceed management.",
                                cc$iso3, cc$condition, cc$stages))
    }
  }
  list(ok = !length(errs), errors = unique(errs), warnings = unique(warns))
}

.sh_check_years <- function(lab, st, tg, lim_s, lim_t) {
  e <- character(0)
  if (is.na(st) || st < lim_s$min || st > lim_s$max)
    e <- c(e, sprintf("%s start year must be between %d and %d.", lab, lim_s$min, lim_s$max))
  if (is.na(tg) || tg < lim_t$min || tg > lim_t$max)
    e <- c(e, sprintf("%s target year must be between %d and %d.", lab, lim_t$min, lim_t$max))
  if (!is.na(st) && !is.na(tg) && tg < st) e <- c(e, sprintf("%s target year cannot be before its start year.", lab))
  e
}

#---------------------------------------------------------------------------
# Coverage anchors (locked; from stage-04 intervention_coverage)
#   pre  : pre-programme (June 2024 reference) = the calibrated baseline (R20)
#   ach  : achieved December 2025
#   nat  : national 2030 target ; reg : regional 2030 target
# One row per iso3 x condition x stage (management / control).
#---------------------------------------------------------------------------
isTRUE_vec <- function(x) !is.na(x) & as.logical(x)

sh_coverage_anchors <- function(intervention_coverage, coverage_contract = NULL) {
  ic <- as.data.table(intervention_coverage)
  g <- function(id, col) ic[coverage_scenario_id == id, .(iso3, condition, v = get(col))]
  mk <- function(stage, ccol, scol) {
    a <- g("E1_PROGRESS", ccol)[, .(iso3, condition, pre = v)]
    a <- merge(a, g("E1_PROGRESS", scol)[, .(iso3, condition, ach = v)], by = c("iso3", "condition"))
    a <- merge(a, g("E2_NATIONAL", scol)[, .(iso3, condition, nat = v)], by = c("iso3", "condition"))
    a <- merge(a, g("E2_REGIONAL", scol)[, .(iso3, condition, reg = v)], by = c("iso3", "condition"))
    a[, stage := stage][]
  }
  out <- rbind(mk("management", "comp_mgmt_rate", "scen_mgmt_rate"), mk("control", "comp_ctrl_rate", "scen_ctrl_rate"))
  chk <- merge(g("E2_NATIONAL", "comp_ctrl_rate"), g("E1_PROGRESS", "scen_ctrl_rate"), by = c("iso3", "condition"))
  if (nrow(chk) && max(abs(chk$v.x - chk$v.y)) > 1e-12)
    stop("sh_coverage_anchors: the Estimation-2 comparator is not the achieved-2025 level.", call. = FALSE)
  # anchor status (reported / mock_*), from the stage-04 coverage contract
  out[, `:=`(pre_status = "reported", ach_status = "reported", nat_status = "reported", reg_status = "reported")]
  if (!is.null(coverage_contract)) {
    cc <- as.data.table(coverage_contract)[, .(id = coverage_scenario_id, iso3, condition, stage = cascade_stage,
                                               cs = comparator_anchor_status, ss = scenario_anchor_status)]
    cc[, stage := fifelse(grepl("^m", tolower(stage)), "management", "control")]
    st <- function(sid, col) cc[cc$id == sid, .(iso3, condition, stage, s = get(col))]
    for (x in list(c("pre_status", "E1_PROGRESS", "cs"), c("ach_status", "E1_PROGRESS", "ss"),
                   c("nat_status", "E2_NATIONAL", "ss"), c("reg_status", "E2_REGIONAL", "ss"))) {
      v <- st(x[2], x[3])
      out[v, on = c("iso3", "condition", "stage"), (x[1]) := i.s]
    }
  }
  setcolorder(out, c("iso3", "condition", "stage"))
  setorderv(out, c("iso3", "condition", "stage"))
  out[]
}

#---------------------------------------------------------------------------
# Coverage table (coverage.rds grain) for one specification: comparator and
# scenario series per location x condition x stage x year (2023-2050), with
# people = rate x eligible. Region rows sum people and eligible and recompute
# the rate. `eligible`: iso3, condition, year, eligible.
#---------------------------------------------------------------------------
sh_coverage_table <- function(spec, anchors, eligible, years = 2023:2050) {
  sc <- sh_resolve_configuration(spec, anchors, years = 2017:2050, role = "scenario")
  cp <- sh_resolve_configuration(spec, anchors, years = 2017:2050, role = "comparator")
  a <- as.data.table(anchors)
  s <- sh_spec_normalise(spec)$spec
  tgt_col <- if (!is.null(s$clinical) && identical(s$clinical$target_basis, "regional_2030")) "reg_status" else "nat_status"
  st_year <- if (!is.null(s$clinical) && s$starting_point == "future_milestones") s$clinical$start_year else Inf
  one <- function(cfg, series) {
    p <- cfg$paths[year %in% years]
    p <- merge(p, a[, c("iso3", "condition", "stage", "pre_status", "ach_status", tgt_col), with = FALSE],
               by = c("iso3", "condition", "stage"))
    setnames(p, tgt_col, "tgt_status")
    first_mock <- function(...) { v <- cbind(...); apply(v, 1, function(z) { z <- z[!is.na(z) & z != "reported"]; if (length(z)) z[1] else "reported" }) }
    p[, status := fifelse(kind == "reference" | year < 2024L, pre_status,
                  fifelse(kind == "fm" & year >= st_year, first_mock(pre_status, ach_status, tgt_status),
                          first_mock(pre_status, ach_status)))]
    p[, .(location_id = iso3, condition, cascade_stage = stage, series, year, rate,
          capped = if (series == "scenario") capped else FALSE, status)]
  }
  out <- rbind(one(cp, "comparator"), one(sc, "scenario"))
  el <- as.data.table(eligible)[, .(location_id = iso3, condition, year, eligible)]
  out <- merge(out, el, by = c("location_id", "condition", "year"), all.x = TRUE)
  out[, people := rate * eligible]
  reg <- out[, .(rate = sum(people) / sum(eligible), capped = any(capped), status = "aggregate",
                 eligible = sum(eligible), people = sum(people)),
             by = .(condition, cascade_stage, series, year)]
  reg[, location_id := SH_REGION_ID]
  out <- rbind(out, reg, use.names = TRUE)
  setcolorder(out, c("location_id", "condition", "cascade_stage", "series", "year", "rate", "people", "eligible", "status", "capped"))
  setorderv(out, c("location_id", "condition", "cascade_stage", "series", "year"))
  out[]
}

# Multiplied targets with bounds (section 3.5), per iso3 x condition x stage.
sh_multiplied_targets <- function(anchors, target_basis, achievement) {
  a <- copy(as.data.table(anchors))
  p <- if (identical(target_basis, "regional_2030")) a$reg else a$nat
  a[, planned := p]
  a[, delta := pmax(planned - ach, 0)]
  a[, t_raw := ach + achievement * delta]
  w <- dcast(a, iso3 + condition ~ stage, value.var = c("t_raw", "ach"))
  w[, M := pmin(pmax(t_raw_management, 0), 1)]
  w[, cap_M := abs(M - t_raw_management) > 1e-12]
  w[, C := pmin(pmax(t_raw_control, 0), M)]
  w[, cap_C := abs(C - t_raw_control) > 1e-12]
  rbind(w[, .(iso3, condition, stage = "management", target = M, capped = cap_M)],
        w[, .(iso3, condition, stage = "control", target = C, capped = cap_C)])[order(iso3, condition, stage)]
}

#---------------------------------------------------------------------------
# Resolution: a specification (scenario) or its comparator -> one projection
# configuration: absolute coverage paths for every iso3 x condition x stage
# x year, the "on" flags that select the effect builders, and the PH block.
#   role = "scenario" | "comparator"
#   clinical_background = "comparator" (default, X1/X7) | "reference" (used only
#     for the public-health regression anchor: pre-programme clinical paths)
#---------------------------------------------------------------------------
sh_resolve_configuration <- function(spec, anchors, ph_registry = NULL, years = 2017:2050,
                                     role = c("scenario", "comparator"),
                                     clinical_background = c("comparator", "reference"),
                                     pp_scale = SH_PP_SCALE) {
  # pp_scale is overridden only by the clinical regression anchor (old 2025 step).
  role <- match.arg(role); clinical_background <- match.arg(clinical_background)
  nn <- sh_spec_normalise(spec); s <- nn$spec
  sp <- s$starting_point
  a  <- as.data.table(anchors)
  pp_frac <- sh_trajectory_fraction(years, pp_scale[["start_year"]], pp_scale[["target_year"]])
  ref_path <- function(r) rep(r$pre, length(years))
  pp_path  <- function(r) r$pre + (r$ach - r$pre) * pp_frac

  # what each condition does in this projection
  comp_kind <- if (sp == "programme_progress") "reference" else "pp"
  kind <- list(HTN = comp_kind, DM = comp_kind)
  if (role == "scenario" && !is.null(s$clinical)) {
    on_kind <- if (sp == "programme_progress") "pp_scale" else "fm"
    if (isTRUE(s$clinical$htn)) kind$HTN <- on_kind
    if (isTRUE(s$clinical$dm))  kind$DM  <- on_kind
  }
  if (clinical_background == "reference") for (cd in names(kind)) if (kind[[cd]] == "pp") kind[[cd]] <- "reference"

  tg <- if (role == "scenario" && !is.null(s$clinical) && sp == "future_milestones")
    sh_multiplied_targets(a, s$clinical$target_basis, s$clinical$achievement) else NULL
  fm_frac <- if (!is.null(tg)) sh_trajectory_fraction(years, s$clinical$start_year, s$clinical$target_year) else NULL
  pps_frac <- if (role == "scenario" && !is.null(s$clinical) && sp == "programme_progress") pp_frac else NULL

  rows <- vector("list", nrow(a))
  for (i in seq_len(nrow(a))) {
    r <- a[i]; k <- kind[[r$condition]]; capped <- FALSE
    rate <- switch(k,
      reference = ref_path(r),
      pp        = pp_path(r),
      pp_scale  = r$pre + (r$ach - r$pre) * pps_frac,
      fm        = {
        t <- tg[iso3 == r$iso3 & condition == r$condition & stage == r$stage]
        capped <- isTRUE(t$capped)
        pp_path(r) + (t$target - r$ach) * fm_frac
      })
    rows[[i]] <- data.table(iso3 = r$iso3, condition = r$condition, stage = r$stage, year = years,
                            rate = rate, ref = r$pre, kind = k, capped = capped)
  }
  paths <- rbindlist(rows)

  ph <- NULL
  if (role == "scenario" && !is.null(s$public_health)) {
    pk <- SH_PH_PACKAGES[c(s$public_health$mpower, s$public_health$shake, s$public_health$replace)]
    ph <- list(packages = unname(pk), links = if (is.null(ph_registry)) NULL else sh_ph_links(ph_registry, pk),
               start_year = s$public_health$start_year, target_year = s$public_health$target_year)
  }
  list(starting_point = sp, role = role, clinical_background = clinical_background,
       htn_on = kind$HTN != "reference", dm_on = kind$DM != "reference",
       paths = paths, ph = ph, geography = nn$geography)
}

# Union of the modelled links of the selected PH packages. The registry's
# single-package rows (all tobacco / all sodium / all TFA) define each package.
SH_PH_PACKAGE_ROWS <- c(MPOWER = "PH_E2_ALL_TOBACCO", SHAKE = "PH_E2_ALL_SODIUM", REPLACE = "PH_E2_ALL_TFA")
sh_ph_links <- function(ph_registry, packages) {
  if (!length(packages)) return(character(0))
  if (is.null(ph_registry)) stop("sh_ph_links: the PH registry is required for public-health components.", call. = FALSE)
  reg <- as.data.table(ph_registry)
  ids <- SH_PH_PACKAGE_ROWS[packages]
  if (any(!ids %in% reg$scenario_id)) stop("sh_ph_links: package rows missing from the PH registry.", call. = FALSE)
  l <- reg[match(ids, scenario_id), ph_active_links]
  sort(unique(unlist(strsplit(l[!is.na(l) & nzchar(l)], "|", fixed = TRUE))))
}

#---------------------------------------------------------------------------
# PH policy applicability (R9): all 19 measures x 10 countries (+ region)
#---------------------------------------------------------------------------
SH_MODEL_USE_PACKAGE <- c(I_PH_TOBACCO_TAX = "MPOWER", I_PH_TOB_CLEAN_AIR = "MPOWER", I_PH_TOB_AD_BAN = "MPOWER",
                          I_PH_TOB_MEDIA = "MPOWER", I_PH_SALT_REFORM = "SHAKE", I_PH_SALT_FOPL = "SHAKE",
                          I_PH_SALT_ENV = "SHAKE", I_PH_SALT_MEDIA = "SHAKE", I_PH_TFA_POLICY = "REPLACE")
sh_policy_applicability <- function(spec, policy_status) {
  s <- sh_spec_normalise(spec)$spec
  ps <- as.data.table(policy_status)
  active <- if (is.null(s$public_health)) character(0) else
    unname(SH_PH_PACKAGES[c(s$public_health$mpower, s$public_health$shake, s$public_health$replace)])
  ps[, modelled := model_use != "context_indicator_only"]
  ps[, package_id := fifelse(modelled, unname(SH_MODEL_USE_PACKAGE[model_use]), framework)]
  ps[, baseline_status := fifelse(current_highest_achievement == 1L, "achieved", "not_achieved")]
  ps[, scenario_status := fcase(!modelled, "not_modelled_context",
                                baseline_status == "achieved", "already_achieved",
                                package_id %in% active, "implemented_by_scenario",
                                default = "held_at_baseline")]
  out <- ps[, .(framework, package_id, measure_id, measure_label = measure_name,
                model_use = fifelse(modelled, "modelled", "context_only"),
                lever_id = fifelse(modelled, model_use, NA_character_), location_id = iso3,
                baseline_status, scenario_status, achieved_n = as.integer(baseline_status == "achieved"),
                countries_n = 1L,
                source_status = as.character(value_status),
                introduced_after_oct_2023 = isTRUE_vec(introduced_after_oct_2023))]
  reg <- out[, .(framework = framework[1], package_id = package_id[1], measure_label = measure_label[1],
                 model_use = model_use[1], lever_id = lever_id[1], location_id = SH_REGION_ID,
                 baseline_status = sprintf("%d of %d achieved", sum(achieved_n), .N),
                 scenario_status = {
                   st <- unique(scenario_status)
                   if (length(st) == 1L) st else if ("implemented_by_scenario" %in% st) "implemented_by_scenario" else st[1]
                 },
                 achieved_n = sum(achieved_n), countries_n = .N,
                 source_status = if (all(source_status == "reported")) "reported" else "reported_blank_interpreted_as_no",
                 introduced_after_oct_2023 = any(introduced_after_oct_2023)), by = measure_id]
  out <- rbind(out, reg, use.names = TRUE)
  setorderv(out, c("framework", "measure_id", "location_id"))
  out[]
}

#---------------------------------------------------------------------------
# Catalogue rows <-> specifications
#---------------------------------------------------------------------------
sh_spec_from_row <- function(row) {
  r <- as.list(row)
  lg <- function(x) isTRUE(as.logical(x))
  sp <- list(spec_version = SH_SPEC_VERSION, starting_point = r$starting_point,
             clinical = if (lg(r$htn) || lg(r$dm))
               list(htn = lg(r$htn), dm = lg(r$dm), target_basis = r$target_basis,
                    achievement = as.numeric(r$achievement),
                    start_year = as.integer(r$clin_start_year), target_year = as.integer(r$clin_target_year)) else NULL,
             public_health = if (lg(r$mpower) || lg(r$shake) || lg(r$replace))
               list(mpower = lg(r$mpower), shake = lg(r$shake), replace = lg(r$replace),
                    start_year = as.integer(r$ph_start_year), target_year = as.integer(r$ph_target_year)) else NULL,
             geography = SH_COUNTRY_IDS)
  sp
}

sh_spec_family <- function(spec) {
  s <- sh_spec_normalise(spec)$spec
  if (!is.null(s$clinical) && !is.null(s$public_health)) "combined"
  else if (!is.null(s$clinical)) "clinical" else if (!is.null(s$public_health)) "public_health" else "none"
}

# Implementation period marked on charts: earliest start .. latest target.
sh_spec_impl_years <- function(spec) {
  s <- sh_spec_normalise(spec)$spec
  st <- c(s$clinical$start_year, s$public_health$start_year)
  tg <- c(s$clinical$target_year, s$public_health$target_year)
  if (!length(st)) return(c(NA_integer_, NA_integer_))
  c(min(st), max(tg))
}

sh_window_default <- function(starting_point) {
  if (identical(starting_point, "programme_progress")) c(2024L, 2050L) else c(2026L, 2050L)
}
