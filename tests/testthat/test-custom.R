spec_inputs <- function(sp, geo_mode = "region", country = "IND") {
  cl <- sp$clinical; ph <- sp$public_health
  list(geo_mode = geo_mode, country = country,
       htn = isTRUE(cl$htn), dm = isTRUE(cl$dm), basis = cl$target_basis %||% "national_2030",
       achievement = as.character(cl$achievement %||% 1), clin_start = cl$start_year %||% 2026L, clin_target = cl$target_year %||% 2030L,
       mpower = isTRUE(ph$mpower), shake = isTRUE(ph$shake), replace = isTRUE(ph$replace),
       ph_start = ph$start_year %||% 2026L, ph_target = ph$target_year %||% 2030L)
}
reset_custom <- function() { CUSTOM$active <- character(0); CUSTOM$queue <- character(0); CUSTOM$cache <- list(); CUSTOM$runs_started <- 0L }

test_that("every Future-milestones catalogue row is reachable from the form with an exact hash match", {
  rows <- BUNDLE$catalogue[role == "scenario" & starting_point == "future_milestones" & status == "ok"]
  expect_gt(nrow(rows), 30L)
  for (i in seq_len(nrow(rows))) {
    sp <- BUNDLE$core$sh_spec_from_row(rows[i])
    expect_equal(BUNDLE$core$sh_spec_hash(sp), rows$spec_hash[i], info = rows$scenario_id[i])
    # the same specification rebuilt from form inputs hashes identically
    inp <- spec_inputs(sp)
    form <- list(spec_version = 1L, starting_point = "future_milestones",
                 clinical = if (inp$htn || inp$dm) list(htn = inp$htn, dm = inp$dm, target_basis = inp$basis,
                   achievement = as.numeric(inp$achievement), start_year = as.integer(inp$clin_start), target_year = as.integer(inp$clin_target)),
                 public_health = if (inp$mpower || inp$shake || inp$replace) list(mpower = inp$mpower, shake = inp$shake, replace = inp$replace,
                   start_year = as.integer(inp$ph_start), target_year = as.integer(inp$ph_target)),
                 geography = BUNDLE$core$SH_COUNTRY_IDS)
    expect_equal(BUNDLE$core$sh_spec_hash(form), rows$spec_hash[i], info = rows$scenario_id[i])
  }
})

test_that("an exact catalogue match shows saved results and starts no run", {
  reset_custom()
  row <- cat_row(BUNDLE, default_scenario(BUNDLE, "future_milestones"))
  sp <- BUNDLE$core$sh_spec_from_row(row)
  testServer(custom_server, args = list(bundle = BUNDLE, prefill = reactive(NULL)), {
    do.call(session$setInputs, spec_inputs(sp, "region"))
    session$elapse(400)
    expect_equal(match_row()$scenario_id, row$scenario_id)
    expect_match(render_html(output$status), "Matches precomputed scenario", fixed = TRUE)
    expect_equal(shown()$scenario_id, row$scenario_id)
    expect_equal(shown()$run_type, "precomputed")
    session$setInputs(run = 1)                         # Run is refused for a match
    expect_equal(job$status, "idle")
    session$setInputs(geo_mode = "country", country = "NPL"); session$elapse(400)
    expect_equal(shown()$locations, "NPL")
    expect_setequal(unique(shown()$rows$location_id), "NPL")
  })
  expect_equal(CUSTOM$runs_started, 0L)
})

test_that("an invalid form is reported and cannot run", {
  reset_custom()
  sp <- BUNDLE$core$sh_spec_default("future_milestones")
  testServer(custom_server, args = list(bundle = BUNDLE, prefill = reactive(NULL)), {
    inp <- spec_inputs(sp, "country", "BTN"); inp[c("htn", "dm", "mpower", "shake", "replace")] <- FALSE
    do.call(session$setInputs, inp); session$elapse(400)
    expect_false(validation()$ok)
    expect_match(render_html(output$status), "Select at least one intervention", fixed = TRUE)
    session$setInputs(run = 1)
    expect_equal(job$status, "idle")
  })
  expect_equal(CUSTOM$runs_started, 0L)
})

test_that("a non-catalogue single-country run completes in the background and equals a direct core run", {
  reset_custom()
  sp <- BUNDLE$core$sh_spec_default("future_milestones")
  sp$clinical$achievement <- 0.7; sp$clinical$start_year <- 2027L; sp$clinical$target_year <- 2033L
  sp$public_health$shake <- FALSE
  testServer(custom_server, args = list(bundle = BUNDLE, prefill = reactive(NULL)), {
    do.call(session$setInputs, spec_inputs(sp, "country", "MDV")); session$elapse(400)
    expect_null(match_row())
    expect_match(render_html(output$status), "Not precomputed", fixed = TRUE)
    session$setInputs(run = 1)
    expect_equal(job$status, "running")
    expect_equal(CUSTOM$runs_started, 1L)
    t0 <- Sys.time()
    while (job$status == "running" && difftime(Sys.time(), t0, units = "secs") < 180) { Sys.sleep(0.5); session$elapse(600) }
    expect_equal(job$status, "done", info = job$error)
    s <- shown()
    expect_equal(s$run_type, "custom"); expect_equal(s$locations, "MDV")
    mi <- model_inputs(BUNDLE)
    sp2 <- sp; sp2$geography <- "MDV"
    direct <- BUNDLE$core$sh_run_configuration(mi$L, mi$R, sp2)
    m <- merge(s$rows, direct$results, by = c("location_id", "measure", "cause", "year"))
    expect_equal(nrow(m), nrow(direct$results))
    expect_equal(m$value.x, m$value.y, tolerance = 1e-12)
    expect_false(is.null(cache_get(key())))
    expect_length(CUSTOM$active, 0L)
    expect_match(render_html(output$status), "computed in this session", fixed = TRUE)
  })
})

test_that("the concurrency cap queues a run; Cancel stops it and frees the slot", {
  reset_custom()
  sp <- BUNDLE$core$sh_spec_default("future_milestones"); sp$clinical$achievement <- 0.4
  testServer(custom_server, args = list(bundle = BUNDLE, prefill = reactive(NULL)), {
    CUSTOM$active <- c("other-1", "other-2")              # two other sessions hold both slots
    do.call(session$setInputs, spec_inputs(sp, "country", "BTN")); session$elapse(400)
    session$setInputs(run = 1)
    expect_equal(job$status, "queued")
    expect_match(render_html(output$status), "position 1 in the queue", fixed = TRUE)
    CUSTOM$active <- "other-1"; session$elapse(600)       # a slot frees: this session starts
    expect_equal(job$status, "running")
    expect_true(session$token %in% CUSTOM$active)
    session$setInputs(cancel = 1)
    expect_equal(job$status, "cancelled")
    expect_false(session$token %in% CUSTOM$active)
    expect_null(shown())
  })
  reset_custom()
})
