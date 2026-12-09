#===========================================================================
# custom_inputs.R  --  custom input values for Custom results (shared core)
#---------------------------------------------------------------------------
# The Health Impact Explorer shows the workbook-derived model inputs
# (data/inputs.rds, built by scripts/app_artifacts.R from the two input
# workbooks) and lets a user enter custom values for one session. These pure
# functions turn custom values into a modified COPY of the locked inputs,
# recalculating every derived quantity the way stage 04 / 06c do, and run one
# configuration against a comparator that is re-projected wherever the custom
# values change it. Saved results are never scaled.
#
#   sh_inputs_clean()     editable, known, changed values only (input_id, value)
#   sh_inputs_values()    the inputs table with the custom values applied
#   sh_validate_inputs()  errors (block a run), warnings and implied coverage
#   sh_inputs_relevant()  the custom values that apply to a geography
#   sh_inputs_hash()      hash of those values ("" when there are none)
#   sh_apply_inputs()     locked inputs L -> L' (L itself is never modified)
#   sh_comparator_aggregates()  FM comparator projection for one country
#   sh_run_custom()       sh_run_configuration() with custom inputs
#
# What a custom value changes (kind -> recalculation):
#   prevalence, anchor_count -> coverage anchors: rate = count / (WPP scope
#       population x prevalence) at the anchor year (04 section 5); eligible
#       populations 2023-2050 = population x prevalence (06c)
#   exposure, tax_share, policy_level, lever_effect, ph_param -> lever relative
#       reductions (04 P4: M03, M04, M15) -> exposure targets and changes
#       (04 P5: M06); policy status of the levers changed by the user
#   clin_param   -> W_DM, LAG_L or RR_IHD_DM in L$params
#   ph_response  -> the response value of the matching PH links
# The Future-milestones comparator (December 2025 coverage and policies, held)
# is re-projected for every country whose pre-programme or December 2025
# anchors change, and for all countries when the DM partial weight or the
# clinical effect lag change. Public-health values never change it: the
# comparator holds December 2025 policies and carries no policy effect.
#
# Requires (sourced first): ph_effects.R, scenario_spec.R, run_configuration.R,
# outcomes.R, engine.R, dm_cascade.R. Uses data.table and digest.
#===========================================================================

suppressWarnings(suppressMessages({ library(data.table) }))

SH_INPUTS_GLOBAL  <- "ALL"
SH_INPUT_KINDS    <- c("prevalence", "anchor_count", "exposure", "tax_share", "policy_level",
                       "clin_param", "lever_effect", "ph_param", "ph_response")
SH_INPUT_ANCHORS  <- c(pre = "June 2024 (pre-programme)", ach = "December 2025 (achieved)",
                       nat = "2030 national commitment", reg = "2030 regional milestone")
SH_INPUT_LEVELS   <- c(None = 0, Partial = 0.5, Full = 1)
SH_INPUT_TOL      <- 1e-12
.SH_PH_TOL        <- 1e-9      # stage 04 PH_TOL: tax-based reductions above 1 + tol are capped at 1
.SH_CLIN_PARAMS   <- c("W_DM", "LAG_L", "RR_IHD_DM")
.SH_CMP_PARAMS    <- c("W_DM", "LAG_L")    # parameters the FM comparator projection depends on

.sh_inputs_dt <- function(inputs) {
  x <- as.data.table(inputs)
  need <- c("input_id", "location_id", "kind", "model_key", "condition", "stage", "anchor", "anchor_year",
            "scope_population", "base_value", "min_value", "max_value", "editable", "display", "display_scale",
            "decimals", "display_unit", "label")
  miss <- setdiff(need, names(x))
  if (length(miss)) stop("custom inputs: the inputs table lacks ", paste(miss, collapse = ", "), call. = FALSE)
  if (anyDuplicated(x$input_id)) stop("custom inputs: duplicate input_id in the inputs table.", call. = FALSE)
  x
}

# A value in the row's display units ("28.3%", "850,000", "2.00 g sodium/day", "Full").
sh_inputs_format <- function(value, row) {
  vapply(seq_along(value), function(i) {
    v <- value[i]; r <- row[if (nrow(row) == 1L) 1L else i]
    if (!is.finite(v)) return("–")
    d <- as.integer(r$decimals)
    switch(r$display,
      percent = sprintf("%s%%", formatC(v * r$display_scale, format = "f", digits = d, big.mark = ",")),
      count   = formatC(round(v), format = "d", big.mark = ","),
      level   = { k <- names(SH_INPUT_LEVELS)[match(round(v, 6), SH_INPUT_LEVELS)]; if (is.na(k)) as.character(v) else k },
      trimws(paste(formatC(v * r$display_scale, format = "f", digits = d, big.mark = ","),
                   if (is.na(r$display_unit)) "" else r$display_unit)))
  }, character(1))
}

#---------------------------------------------------------------------------
# Custom values: overrides are a named list / numeric vector (input_id ->
# value on the MODEL scale) or a data.frame(input_id, value). Unknown and
# non-editable ids are dropped; values equal to the base value are dropped;
# NA (an emptied field) is kept so that validation reports it.
#---------------------------------------------------------------------------
sh_inputs_clean <- function(inputs, overrides) {
  x <- .sh_inputs_dt(inputs)
  empty <- data.table(input_id = character(), value = numeric())
  if (is.null(overrides) || !length(overrides) || (is.data.frame(overrides) && !nrow(overrides))) return(empty)
  ov <- if (is.data.frame(overrides)) data.table(input_id = as.character(overrides$input_id), value = overrides$value)
        else data.table(input_id = names(overrides), value = unname(as.list(overrides)))
  ov[, value := vapply(value, function(z) if (is.null(z) || !length(z)) NA_real_ else suppressWarnings(as.numeric(z[[1]])), numeric(1))]
  ov <- ov[!is.na(input_id) & input_id %in% x[editable == TRUE, input_id]]
  ov <- ov[!duplicated(input_id, fromLast = TRUE)]
  b <- x$base_value[match(ov$input_id, x$input_id)]
  ov <- ov[is.na(value) | abs(value - b) > SH_INPUT_TOL * pmax(1, abs(b))]
  setorderv(ov, "input_id")
  ov[]
}

sh_inputs_values <- function(inputs, overrides = NULL) {
  x <- copy(.sh_inputs_dt(inputs))
  ov <- sh_inputs_clean(x, overrides)
  x[, `:=`(value = as.numeric(base_value), custom = input_id %in% ov$input_id)]
  x[ov, on = "input_id", value := i.value]
  x[]
}

# Custom values that apply to a geography: global values and those of its countries.
sh_inputs_relevant <- function(inputs, overrides, geography = SH_COUNTRY_IDS) {
  x <- .sh_inputs_dt(inputs)
  ov <- sh_inputs_clean(x, overrides)
  loc <- x$location_id[match(ov$input_id, x$input_id)]
  ov[loc %in% c(SH_INPUTS_GLOBAL, geography)]
}

sh_inputs_hash <- function(inputs, overrides, geography = SH_COUNTRY_IDS) {
  ov <- sh_inputs_relevant(inputs, overrides, geography)
  if (!nrow(ov)) return("")
  txt <- paste(sprintf("%s=%s", ov$input_id, formatC(ov$value, digits = 15, format = "g")), collapse = "\n")
  digest::digest(txt, algo = "sha256", serialize = FALSE)
}

#---------------------------------------------------------------------------
# Validation. Errors block a run; warnings explain what the model will do.
# `rates` gives the implied coverage (share of eligible people) of every
# coverage-count input, with the custom values applied.
#---------------------------------------------------------------------------
sh_validate_inputs <- function(inputs, overrides = NULL) {
  v <- sh_inputs_values(inputs, overrides)
  E <- list(); W <- list()
  add <- function(lst, id, msg) { lst[[length(lst) + 1L]] <- data.table(input_id = id, message = msg); lst }
  fmt <- function(val, id) sh_inputs_format(val, v[input_id == id])
  for (i in which(v$custom)) {
    r <- v[i]
    if (!is.finite(r$value)) { E <- add(E, r$input_id, "Enter a number."); next }
    if (r$display == "level" && !any(abs(r$value - SH_INPUT_LEVELS) < 1e-9)) {
      E <- add(E, r$input_id, "Choose none, partial or full."); next
    }
    if (r$value < r$min_value - SH_INPUT_TOL || r$value > r$max_value + SH_INPUT_TOL)
      E <- add(E, r$input_id, sprintf("Enter a value between %s and %s.", fmt(r$min_value, r$input_id), fmt(r$max_value, r$input_id)))
  }
  bad_ids <- if (length(E)) rbindlist(E)$input_id else character(0)

  # clinical cascade: implied coverage = count / (scope population x prevalence)
  a <- v[kind == "anchor_count"]
  pv <- v[kind == "prevalence", .(location_id, condition, prev = value, base_prev = base_value, prev_id = input_id, prev_custom = custom)]
  a <- merge(a, pv, by = c("location_id", "condition"), all.x = TRUE, sort = FALSE)
  a[, `:=`(eligible = scope_population * prev, rate = value / (scope_population * prev),
           base_rate = base_value / (scope_population * base_prev))]
  grp <- unique(a[custom == TRUE | prev_custom == TRUE, .(location_id, condition)])
  chk <- if (nrow(grp)) a[grp, on = c("location_id", "condition")][!input_id %in% bad_ids & !prev_id %in% bad_ids & is.finite(rate)]
  has <- function(x, cols) all(cols %in% names(x))   # a stage or anchor left out (invalid value) is not cross-checked
  if (!is.null(chk) && nrow(chk)) {
    over <- chk[rate > 1 + SH_INPUT_TOL]
    for (j in seq_len(nrow(over))) {
      r <- over[j]
      msg <- sprintf("Exceeds the eligible population (%s people with %s).", sh_inputs_format(r$eligible, v[kind == "anchor_count"][1]),
                     if (r$condition == "HTN") "hypertension" else "diabetes")
      E <- add(E, if (r$custom) r$input_id else r$prev_id, msg)
    }
    w <- dcast(chk, location_id + condition + anchor ~ stage, value.var = c("value", "input_id", "custom"))
    nest <- if (has(w, c("value_control", "value_management"))) w[value_control > value_management * (1 + SH_INPUT_TOL)] else w[0]
    for (j in seq_len(nrow(nest))) {
      r <- nest[j]
      E <- add(E, if (r$custom_control || !r$custom_management) r$input_id_control else r$input_id_management,
               sprintf("People with %s controlled (%s) cannot exceed people treated (%s).",
                       if (r$condition == "HTN") "hypertension" else "diabetes",
                       sh_inputs_format(r$value_control, v[kind == "anchor_count"][1]),
                       sh_inputs_format(r$value_management, v[kind == "anchor_count"][1])))
    }
    ww <- dcast(chk, location_id + condition + stage ~ anchor, value.var = c("value", "input_id", "custom"))
    dec <- if (has(ww, c("value_ach", "value_pre"))) ww[value_ach < value_pre * (1 - 1e-9) & (custom_ach | custom_pre)] else ww[0]
    for (j in seq_len(nrow(dec)))
      W <- add(W, dec$input_id_ach[j], "Lower than the June 2024 value: the comparator then has less coverage than the pre-programme reference.")
    for (tg in c("nat", "reg")) {
      if (!has(ww, c(paste0("value_", tg), "value_ach"))) next
      low <- ww[get(paste0("value_", tg)) < value_ach * (1 - 1e-9) & (get(paste0("custom_", tg)) | custom_ach)]
      for (j in seq_len(nrow(low)))
        W <- add(W, low[[paste0("input_id_", tg)]][j], "Below the December 2025 value: no scale-up for this stage (targets never lower coverage).")
    }
  }
  # public health
  fl <- v[kind == "ph_param" & model_key == "sodium_exposure_floor", value]
  sod <- v[kind == "exposure" & model_key == "R_SODIUM" & custom == TRUE & is.finite(value) & value < fl - 1e-12]
  for (j in seq_len(nrow(sod)))
    W <- add(W, sod$input_id[j], sprintf("Below the %s g/day floor: sodium reduction has no modelled effect here.", formatC(fl, format = "g")))
  tt <- v[kind == "ph_param" & model_key == "tobacco_tax_target_share", value]
  tx <- v[kind == "tax_share" & custom == TRUE & is.finite(value) & value >= tt - 1e-12]
  for (j in seq_len(nrow(tx)))
    W <- add(W, tx$input_id[j], sprintf("At or above the %s target: the tax lever has no further effect.", sh_inputs_format(tt, tx[j])))
  lv <- v[kind == "policy_level" & custom == TRUE & is.finite(value) & value >= 1 - 1e-12]
  for (j in seq_len(nrow(lv)))
    W <- add(W, lv$input_id[j], "Already at full achievement: this policy adds no further effect.")

  e <- if (length(E)) unique(rbindlist(E)) else data.table(input_id = character(), message = character())
  w <- if (length(W)) unique(rbindlist(W)) else data.table(input_id = character(), message = character())
  list(ok = !nrow(e), errors = e[], warnings = w[], n_custom = sum(v$custom),
       rates = a[, .(input_id, location_id, condition, stage, anchor, rate, base_rate, eligible, custom = custom | prev_custom)])
}

#---------------------------------------------------------------------------
# sh_apply_inputs(): locked inputs L -> L' with the custom values applied.
# Only the components that change are replaced, each by a NEW object (L and
# every table in it stay untouched; data.tables are copied before `:=`).
# recompute_all = TRUE rebuilds every derived quantity from the inputs table
# (used by app_artifacts.R to prove that the defaults reproduce L exactly).
# Returns list(L, changed, comparator_countries, clinical_countries, ph_countries).
#---------------------------------------------------------------------------
sh_apply_inputs <- function(L, inputs, overrides = NULL, recompute_all = FALSE) {
  v <- sh_inputs_values(inputs, overrides)
  ch <- v[custom == TRUE]
  out <- list(L = L, changed = ch, comparator_countries = character(0), clinical_countries = character(0),
              ph_countries = character(0))
  if (!nrow(ch) && !recompute_all) return(out)
  vi <- sh_validate_inputs(inputs, ch[, .(input_id, value)])
  if (!vi$ok) stop("custom inputs: invalid values: ", paste(sprintf("%s (%s)", vi$errors$input_id, vi$errors$message), collapse = "; "),
                   call. = FALSE)
  val <- function(id) { k <- match(id, v$input_id); if (anyNA(k)) stop("custom inputs: no input ", paste(id[is.na(k)], collapse = ", "), call. = FALSE); v$value[k] }
  is_custom <- function(id) isTRUE(v$custom[match(id, v$input_id)])
  L2 <- L

  #--- clinical: anchors and eligible populations ---------------------------
  ck <- if (recompute_all) unique(v[kind %in% c("prevalence", "anchor_count"), .(location_id, condition)])
        else unique(ch[kind %in% c("prevalence", "anchor_count"), .(location_id, condition)])
  if (nrow(ck)) {
    an <- copy(L$anchors); el <- copy(L$eligible)
    for (j in seq_len(nrow(ck))) {
      iso <- ck$location_id[j]; cd <- ck$condition[j]
      pr <- v[kind == "prevalence" & location_id == iso & condition == cd]
      if (nrow(pr) != 1L) stop("custom inputs: no prevalence input for ", iso, " ", cd, call. = FALSE)
      sel_e <- el$iso3 == iso & el$condition == cd
      if (!any(sel_e)) stop("custom inputs: no eligible population for ", iso, " ", cd, call. = FALSE)
      el[sel_e, `:=`(prevalence_rate = pr$value, eligible = population * pr$value)]
      cnt <- v[kind == "anchor_count" & location_id == iso & condition == cd]
      for (k in seq_len(nrow(cnt))) {
        r <- cnt[k]
        elig <- el[sel_e & el$year == r$anchor_year, eligible]
        if (length(elig) != 1L) stop(sprintf("custom inputs: no eligible population for %s %s %d.", iso, cd, r$anchor_year), call. = FALSE)
        sel_a <- an$iso3 == iso & an$condition == cd & an$stage == r$stage
        if (sum(sel_a) != 1L) stop(sprintf("custom inputs: no coverage anchor for %s %s %s.", iso, cd, r$stage), call. = FALSE)
        set(an, which(sel_a), r$anchor, r$value / elig)
        if (r$custom || pr$custom) set(an, which(sel_a), paste0(r$anchor, "_status"), "custom_input")
      }
    }
    L2$anchors <- an; L2$eligible <- el
  }
  clin_ctry <- unique(ch[kind %in% c("prevalence", "anchor_count"), location_id])
  cmp_ctry <- unique(ch[kind == "prevalence" | (kind == "anchor_count" & anchor %in% c("pre", "ach")), location_id])

  #--- clinical parameters ---------------------------------------------------
  cp <- if (recompute_all) v[kind == "clin_param"] else ch[kind == "clin_param"]
  if (nrow(cp)) {
    bad <- setdiff(cp$model_key, .SH_CLIN_PARAMS)
    if (length(bad)) stop("custom inputs: unsupported clinical parameter ", paste(bad, collapse = ", "), call. = FALSE)
    P <- L$params
    for (k in seq_len(nrow(cp))) P[[cp$model_key[k]]] <- if (cp$model_key[k] == "LAG_L") as.numeric(cp$value[k]) else cp$value[k]
    L2$params <- P
    if (any(ch$kind == "clin_param" & ch$model_key %in% .SH_CMP_PARAMS)) cmp_ctry <- SH_COUNTRY_IDS
  }

  #--- public health: lever reductions -> exposures; policy status ---------------
  ph_global <- nrow(ch[kind %in% c("lever_effect", "ph_param")]) > 0
  ph_ctry <- if (recompute_all || ph_global) intersect(SH_COUNTRY_IDS, unique(v$location_id))
             else unique(ch[kind %in% c("exposure", "tax_share", "policy_level"), location_id])
  ph2 <- L$ph
  if (length(ph_ctry)) {
    ex <- copy(L$ph$exposures); ps <- copy(L$policy_status)
    gp <- function(key) { x <- v[kind == "ph_param" & model_key == key, value]; if (length(x) != 1L) stop("custom inputs: no ", key, call. = FALSE); x }
    full_share <- gp("tobacco_tax_target_share"); full_score <- gp("regulatory_full_score"); rw <- gp("real_world_effect_multiplier")
    eff <- function(int) { x <- v[kind == "lever_effect" & model_key == int, value]; if (length(x) != 1L) stop("custom inputs: no effect for ", int, call. = FALSE); x }
    for (iso in ph_ctry) {
      rows <- which(ex$iso3 == iso)
      if (!length(rows)) stop("custom inputs: no PH exposure rows for ", iso, call. = FALSE)
      for (j in rows) {
        int <- ex$intervention_id[j]; rk <- ex$risk_id[j]
        red <- if (int == "I_PH_TOBACCO_TAX") {
          share_id <- paste0(iso, ".", int, ".tax_share")
          ph_tax_reduction(eff(int), ph_tax_price_change(val(share_id), full_share))
        } else {
          ph_regulatory_reduction(eff(int), ph_regulatory_gap(val(paste0(iso, ".", int, ".level")), full_score), rw)
        }
        if (red > 1 + .SH_PH_TOL) red <- 1
        base <- val(paste0(iso, ".", rk, ".exposure"))
        tgt <- ph_exposure_target(base, red, ex$exposure_floor[j])
        chg <- ph_exposure_change(base, tgt)
        set(ex, j, c("baseline_exposure", "policy_reduction", "target_exposure", "absolute_reduction", "relative_reduction", "baseline_below_floor"),
            list(base, red, tgt, chg$absolute_reduction, chg$relative_reduction, chg$baseline_below_floor))
        # policy matrix (display only): a lever the user changed counts as
        # achieved at the full level (or tax share), as not achieved when lowered
        # below the workbook level, and keeps its source indicators otherwise
        lever_id <- if (int == "I_PH_TOBACCO_TAX") paste0(iso, ".", int, ".tax_share") else paste0(iso, ".", int, ".level")
        if (is_custom(lever_id)) {
          lv <- val(lever_id); lv0 <- v$base_value[match(lever_id, v$input_id)]
          full <- if (int == "I_PH_TOBACCO_TAX") full_share else full_score
          sel <- which(ps$iso3 == iso & ps$model_use == int)
          if (lv >= full - 1e-12) set(ps, sel, "current_highest_achievement", rep(1L, length(sel)))
          else if (lv < lv0 - 1e-12) set(ps, sel, "current_highest_achievement", rep(0L, length(sel)))
          set(ps, sel, "value_status", rep("custom_input", length(sel)))
        }
      }
    }
    ph2$exposures <- ex
    L2$policy_status <- ps
  }
  rsp <- if (recompute_all) v[kind == "ph_response"] else ch[kind == "ph_response"]
  if (nrow(rsp)) {
    lk <- copy(L$ph$links)
    for (k in seq_len(nrow(rsp))) {
      sel <- which(lk$response_key_applied == rsp$model_key[k])
      if (!length(sel)) stop("custom inputs: no PH link uses ", rsp$model_key[k], call. = FALSE)
      set(lk, sel, c("response_value_female", "response_value_male"), list(rep(rsp$value[k], length(sel)), rep(rsp$value[k], length(sel))))
    }
    ph2$links <- lk
  }
  if (length(ph_ctry) || nrow(rsp)) L2$ph <- ph2

  out$L <- L2
  out$comparator_countries <- sort(intersect(SH_COUNTRY_IDS, cmp_ctry))
  out$clinical_countries <- sort(clin_ctry)
  out$ph_countries <- sort(intersect(SH_COUNTRY_IDS, unique(ch[kind %in% c("exposure", "tax_share", "policy_level"), location_id])))
  out
}

#---------------------------------------------------------------------------
# Future-milestones comparator aggregates for one country under (custom)
# locked inputs: the comparator role of the specification, projected against
# the country's reference run (same WPP residual and dm2 prevalence as every
# scenario). With unchanged inputs this equals reference_runs.rds agg_fm
# (the PP_CLIN projection) exactly.
#---------------------------------------------------------------------------
sh_comparator_aggregates <- function(L, R, spec, iso3) {
  rc <- R$countries[[iso3]]
  if (is.null(rc)) stop("custom inputs: no reference run for ", iso3, call. = FALSE)
  cfg <- sh_resolve_configuration(spec, L$anchors, L$ph$registry, years = L$params$YEARS, role = "comparator")
  st <- sh_project_configuration(L, list(iso3 = iso3, dm_prev = rc$dm_prev, residual = rc$residual, prev_share = rc$prev_share), cfg)
  sh_projection_aggregates(L, st, iso3)
}

#---------------------------------------------------------------------------
# sh_run_custom(): one configuration with custom inputs. Without relevant
# custom values it IS sh_run_configuration() (identical results). Otherwise
# the inputs are applied, the comparator is re-projected where it depends on
# them, and the configuration is run with the same core. progress(k, n, label)
# counts comparator and scenario projections together.
# Returns sh_run_configuration()'s list plus `policy` and `inputs`
# (changed values, comparator_recomputed, hash).
#---------------------------------------------------------------------------
sh_run_custom <- function(L, R, spec, inputs, overrides = NULL, progress = NULL) {
  nn <- sh_spec_normalise(spec); geo <- nn$geography
  rel <- sh_inputs_relevant(inputs, overrides, geo)
  if (!nrow(rel)) {
    out <- sh_run_configuration(L, R, spec, progress = progress)
    out$policy <- sh_policy_applicability(spec, L$policy_status)
    out$inputs <- list(changed = sh_inputs_values(inputs)[0], comparator_recomputed = character(0), hash = "")
    return(out)
  }
  ap <- sh_apply_inputs(L, inputs, rel)
  L2 <- ap$L
  cmp <- if (identical(nn$spec$starting_point, "future_milestones")) intersect(geo, ap$comparator_countries) else character(0)
  n <- length(geo) + length(cmp); k <- 0L
  R2 <- R
  for (i in cmp) {
    rc <- R$countries[[i]]
    rc$agg_fm <- sh_comparator_aggregates(L2, R, spec, i)
    R2$countries[[i]] <- rc
    k <- k + 1L
    if (is.function(progress)) progress(k, n, paste(i, "comparator"))
  }
  out <- sh_run_configuration(L2, R2, spec, progress = if (is.function(progress)) function(j, m, i) progress(k + j, n, i))
  out$policy <- sh_policy_applicability(spec, L2$policy_status)
  out$inputs <- list(changed = ap$changed, comparator_recomputed = cmp, hash = sh_inputs_hash(inputs, rel, geo))
  out
}
