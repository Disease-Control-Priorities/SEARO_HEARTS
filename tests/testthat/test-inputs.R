# Inputs tab and custom input values (data/inputs.rds + model/R/custom_inputs.R).

same_obj <- function(a, b) {
  if (is.data.frame(a)) return(is.data.frame(b) && identical(names(a), names(b)) && nrow(a) == nrow(b) &&
                                 all(mapply(identical, as.list(a), as.list(b))))
  if (is.list(a)) return(is.list(b) && identical(names(a), names(b)) && all(mapply(same_obj, a, b)))
  identical(a, b)
}
core <- BUNDLE$core
inputs_api <- function(ov = list()) { rv <- reactiveVal(ov); list(overrides = rv, set = function(x) rv(x), reset = function() rv(list())) }
spec_mdv <- function() { sp <- core$sh_spec_from_row(cat_row(BUNDLE, default_scenario(BUNDLE, "future_milestones"))); sp$geography <- "MDV"; sp }

test_that("the inputs table covers every country and intervention, with labels, units, sources and valid defaults", {
  x <- BUNDLE$inputs
  expect_false(is.null(x))
  expect_true("data/inputs.rds" %in% BUNDLE$manifest$files$path)
  expect_setequal(unique(x[location_id != core$SH_INPUTS_GLOBAL, location_id]), core$SH_COUNTRY_IDS)
  per <- x[location_id != core$SH_INPUTS_GLOBAL, .(n_tab = uniqueN(tab)), by = location_id]
  expect_true(all(per$n_tab == 5L))
  for (k in c("prevalence", "anchor_count", "exposure", "tax_share", "policy_level", "clin_param", "lever_effect", "ph_response"))
    expect_gt(x[kind == k & editable == TRUE, .N], 0L)
  expect_equal(x[kind == "prevalence", .N], 20L)                         # HTN and DM, ten countries
  expect_equal(x[kind == "exposure" & model_key == "R_SMOKING", .N], 10L) # smoking prevalence
  expect_true(all(nzchar(x$label)) && all(!is.na(x$display)))
  expect_true(all(!is.na(x$unit)))
  expect_gt(mean(!is.na(x$source)), 0.95)
  expect_true(core$sh_validate_inputs(x)$ok)
  expect_equal(nrow(core$sh_inputs_clean(x, stats::setNames(as.list(x$base_value), x$input_id))), 0L)
})

test_that("the base inputs rebuild the locked inputs exactly, and applying custom values never modifies them", {
  mi <- model_inputs(BUNDLE); L <- mi$L
  d0 <- digest::digest(L)
  ap <- core$sh_apply_inputs(L, BUNDLE$inputs, NULL, recompute_all = TRUE)
  for (k in c("anchors", "eligible", "params", "policy_status")) expect_true(same_obj(ap$L[[k]], L[[k]]), info = k)
  expect_true(same_obj(ap$L$ph$exposures, L$ph$exposures))
  expect_true(same_obj(ap$L$ph$links, L$ph$links))
  ov <- list(MDV.HTN.prevalence = 0.35, MDV.R_SMOKING.exposure = 0.3, ALL.clinical_effect_lag_years = 5,
             MDV.I_PH_SALT_REFORM.level = 1, ALL.sodium_rr_per_1g = 1.08)
  ap2 <- core$sh_apply_inputs(L, BUNDLE$inputs, ov)
  expect_equal(digest::digest(L), d0)                                     # shared inputs untouched
  expect_equal(ap2$L$params$LAG_L, 5)
  expect_setequal(ap2$comparator_countries, core$SH_COUNTRY_IDS)          # the lag changes every comparator
  a <- ap2$L$anchors[iso3 == "MDV" & condition == "HTN"]; a0 <- L$anchors[iso3 == "MDV" & condition == "HTN"]
  expect_true(all(a$pre < a0$pre) && all(a$pre_status == "custom_input"))  # higher prevalence -> lower coverage rates
  e <- ap2$L$ph$exposures[iso3 == "MDV" & risk_id == "R_SMOKING"]
  expect_true(all(e$baseline_exposure == 0.3))
  expect_true(all(ap2$L$ph$links[response_key_applied == "RR_SODIUM_1G", response_value_female] == 1.08))
  expect_true(all(ap2$L$policy_status[iso3 == "MDV" & model_use == "I_PH_SALT_REFORM", current_highest_achievement] == 1L))
})

test_that("a custom run without custom values equals the precomputed results", {
  mi <- model_inputs(BUNDLE); sp <- spec_mdv()
  out <- core$sh_run_custom(mi$L, mi$R, sp, BUNDLE$inputs, NULL)
  id <- default_scenario(BUNDLE, "future_milestones")
  saved <- BUNDLE$results[.(id)][location_id == "MDV"]
  m <- merge(out$results, saved, by = c("location_id", "measure", "cause", "year"))
  expect_equal(nrow(m), nrow(saved))
  expect_equal(m$value.x, m$value.y, tolerance = 1e-12)
  expect_identical(out$inputs$hash, "")
  expect_length(out$inputs$comparator_recomputed, 0L)
})

test_that("custom values recalculate the comparator where they change it, and only there", {
  mi <- model_inputs(BUNDLE); sp <- spec_mdv()
  base <- core$sh_run_custom(mi$L, mi$R, sp, BUNDLE$inputs, NULL)
  # the comparator projection with unchanged inputs is the saved one
  cmp <- core$sh_comparator_aggregates(mi$L, mi$R, sp, "MDV")
  expect_true(isTRUE(all.equal(cmp, mi$R$countries$MDV$agg_fm, tolerance = 1e-12, check.attributes = FALSE)))
  clin <- core$sh_run_custom(mi$L, mi$R, sp, BUNDLE$inputs, list(MDV.HTN.control.ach = BUNDLE$inputs[input_id == "MDV.HTN.control.ach", base_value] * 1.5))
  expect_identical(clin$inputs$comparator_recomputed, "MDV")
  expect_false(isTRUE(all.equal(clin$results$value, base$results$value)))
  ph <- core$sh_run_custom(mi$L, mi$R, sp, BUNDLE$inputs, list(MDV.R_SMOKING.exposure = BUNDLE$inputs[input_id == "MDV.R_SMOKING.exposure", base_value] * 1.5))
  expect_length(ph$inputs$comparator_recomputed, 0L)
  d <- function(o) o$results[measure == "deaths_averted" & cause == "all", sum(value)]
  expect_gt(d(ph), d(base))                                               # more smokers, larger tobacco benefit
  other <- core$sh_run_custom(mi$L, mi$R, sp, BUNDLE$inputs, list(IND.HTN.prevalence = 0.4))   # another country: no effect
  expect_identical(other$inputs$hash, "")
  expect_equal(other$results$value, base$results$value)
})

test_that("validation reports out-of-range values, cascade conflicts and warnings", {
  x <- BUNDLE$inputs
  v <- core$sh_validate_inputs(x, list(MDV.HTN.prevalence = 2))
  expect_false(v$ok); expect_true("MDV.HTN.prevalence" %in% v$errors$input_id)
  mg <- x[input_id == "MDV.HTN.management.ach", base_value]
  v <- core$sh_validate_inputs(x, list(MDV.HTN.control.ach = mg * 1.1))
  expect_false(v$ok); expect_match(v$errors$message[1], "cannot exceed people treated", fixed = TRUE)
  v <- core$sh_validate_inputs(x, list(MDV.HTN.prevalence = 0.011))      # tiny prevalence: counts exceed people eligible
  expect_false(v$ok); expect_true(any(grepl("Exceeds the eligible population", v$errors$message, fixed = TRUE)))
  v <- core$sh_validate_inputs(x, list(MDV.R_SODIUM.exposure = 1.5, MDV.I_PH_TOB_AD_BAN.level = 0.7))
  expect_false(v$ok)                                                       # 0.7 is not a policy level
  v <- core$sh_validate_inputs(x, list(MDV.R_SODIUM.exposure = 1.5))
  expect_true(v$ok); expect_match(v$warnings$message[1], "floor", fixed = TRUE)
})

test_that("custom values are kept per session, can be reset, and never touch shared data", {
  base_sig <- digest::digest(BUNDLE$inputs$base_value); L_sig <- digest::digest(model_inputs(BUNDLE)$L)
  testServer(inputs_server, args = list(bundle = BUNDLE), {
    session$setInputs(country = "MDV")
    session$setInputs(edit = list(id = "MDV.HTN.prevalence", value = "33", nonce = 1))
    expect_equal(store()$MDV.HTN.prevalence, 0.33)
    session$setInputs(edit = list(id = "MDV.R_SMOKING.exposure", value = "25", nonce = 2))
    expect_length(store(), 2L)
    session$setInputs(edit = list(id = "MDV.HTN.prevalence", value = "27.4", nonce = 3))   # the displayed base: no custom value
    expect_null(store()$MDV.HTN.prevalence)
    session$setInputs(edit = list(id = "ALL.sodium_exposure_floor", value = "1", nonce = 4))  # fixed parameter: ignored
    expect_null(store()$ALL.sodium_exposure_floor)
    session$setInputs(edit = list(id = "MDV.HTN.control.ach", value = "99999999", nonce = 5))
    expect_match(render_html(output$summary), "to fix", fixed = TRUE)
    expect_equal(row_state("MDV.HTN.control.ach")[[1]]$cls, "is-error")          # the table shows it through inputs.js
    session$setInputs(reset_country = 1)
    expect_length(store(), 0L)
    session$setInputs(edit = list(id = "ALL.clinical_effect_lag_years", value = "5", nonce = 6))
    session$setInputs(reset_all = 1)
    expect_length(store(), 0L)
    session$setInputs(edit = list(id = "MDV.HTN.prevalence", value = "35", nonce = 7))
  })
  testServer(inputs_server, args = list(bundle = BUNDLE), {           # a second session starts clean
    expect_length(store(), 0L)
    expect_match(render_html(output$summary), "No custom values", fixed = TRUE)
  })
  expect_equal(digest::digest(BUNDLE$inputs$base_value), base_sig)
  expect_equal(digest::digest(model_inputs(BUNDLE)$L), L_sig)
})

test_that("Custom results uses the session's custom values: no catalogue match, run, labels, outdated after edits", {
  reset_custom()
  row <- cat_row(BUNDLE, default_scenario(BUNDLE, "future_milestones"))
  sp <- core$sh_spec_from_row(row)
  api <- inputs_api()
  testServer(custom_server, args = list(bundle = BUNDLE, prefill = reactive(NULL), inputs = api), {
    do.call(session$setInputs, spec_inputs(sp, "country", "MDV")); session$elapse(400)
    expect_equal(match_row()$scenario_id, row$scenario_id)              # base inputs: the saved results
    api$set(list(MDV.HTN.prevalence = 0.35)); session$elapse(400)
    expect_null(match_row())
    expect_match(render_html(output$status), "Not precomputed (custom inputs)", fixed = TRUE)
    expect_match(render_html(output$status), "Run custom scenario", fixed = TRUE)
    expect_true(outdated())                                              # the precomputed result no longer applies
    expect_match(render_html(output$stale), "Outdated", fixed = TRUE)
    session$setInputs(run = 1)
    expect_equal(job$status, "running")
    t0 <- Sys.time()
    while (job$status == "running" && difftime(Sys.time(), t0, units = "secs") < 240) { Sys.sleep(0.5); session$elapse(600) }
    expect_equal(job$status, "done", info = job$error)
    s <- shown()
    expect_equal(s$run_type, "custom"); expect_equal(s$inputs$n, 1L)
    expect_identical(s$inputs$comparator_recomputed, "MDV")
    expect_match(s$label, "1 custom input value", fixed = TRUE)
    expect_false(outdated())
    mi <- model_inputs(BUNDLE); sp2 <- sp; sp2$geography <- "MDV"
    direct <- core$sh_run_custom(mi$L, mi$R, sp2, BUNDLE$inputs, list(MDV.HTN.prevalence = 0.35))
    m <- merge(s$rows, direct$results, by = c("location_id", "measure", "cause", "year"))
    expect_equal(nrow(m), nrow(direct$results)); expect_equal(m$value.x, m$value.y, tolerance = 1e-12)
    j <- jsonlite::fromJSON(config_json(s))
    expect_equal(j$custom_inputs$MDV.HTN.prevalence, 0.35)
    f <- tempfile(fileext = ".csv"); write_results_csv(f, BUNDLE, s, c(2026L, 2050L))
    expect_true(any(grepl("# custom_inputs: MDV.HTN.prevalence=0.35", readLines(f), fixed = TRUE))); unlink(f)
    api$set(list(MDV.HTN.prevalence = 0.36)); session$elapse(400)       # a further edit marks the result outdated
    expect_true(outdated())
    expect_match(render_html(output$stale), "Outdated", fixed = TRUE)
    api$set(list(MDV.HTN.prevalence = 0.35)); session$elapse(400)       # back to the computed values: cache hit
    expect_false(outdated())
    expect_match(render_html(output$status), "computed in this session", fixed = TRUE)
    api$set(list(MDV.HTN.control.ach = 1e9)); session$elapse(400)       # an invalid value blocks the run
    expect_match(render_html(output$status), "must be fixed", fixed = TRUE)
    n0 <- CUSTOM$runs_started; session$setInputs(run = 2)
    expect_equal(CUSTOM$runs_started, n0)
    api$reset(); session$elapse(400)
    expect_equal(match_row()$scenario_id, row$scenario_id)
  })
  reset_custom()
})
