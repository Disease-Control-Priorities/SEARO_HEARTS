win_default <- function(id) { r <- cat_row(BUNDLE, id); c(r$window_default_start, r$window_default_end) }
defaults <- function() c(default_scenario(BUNDLE, "programme_progress"), default_scenario(BUNDLE, "future_milestones"))

test_that("KPI values equal the window sums of results.rds (core window summary)", {
  for (id in defaults()) {
    w <- win_default(id)
    s <- precomputed_state(BUNDLE, id)
    ws <- BUNDLE$core$sh_window_summary(s$rows, BUNDLE$population, w)
    direct <- BUNDLE$results[scenario_id == id & cause == "all" & measure %in% c("deaths_averted", "cases_averted", "dalys_averted") &
                               year >= w[1] & year <= w[2], .(direct = base::sum(value)), by = .(location_id, measure)]
    m <- merge(ws$totals[cause == "all"], direct, by = c("location_id", "measure"))
    expect_equal(nrow(m), 3L * 11L)
    expect_equal(m$total, m$direct, tolerance = 1e-12)
    end <- BUNDLE$results[scenario_id == id & cause == "all" & year == w[2] & measure %in% c("q40q30_comp", "q40q30_scen")]
    qq <- merge(ws$q40q30, dcast(end, location_id ~ measure, value.var = "value"), by = "location_id")
    expect_equal(nrow(qq), 11L)
    expect_equal(qq$comp, qq$q40q30_comp, tolerance = 1e-12)
    expect_equal(qq$scen, qq$q40q30_scen, tolerance = 1e-12)
    expect_equal(qq$abs_reduction_pp, 100 * (qq$q40q30_comp - qq$q40q30_scen), tolerance = 1e-9)
  }
})

test_that("default KPIs for the region are finite and positive", {
  for (id in defaults()) {
    ws <- BUNDLE$core$sh_window_summary(BUNDLE$results[.(id)], BUNDLE$population, win_default(id))
    t <- ws$totals[location_id == "SEAR" & cause == "all"]
    expect_true(all(is.finite(t$total)) && all(t$total > 0), info = id)
    expect_gt(ws$q40q30[location_id == "SEAR", abs_reduction_pp], 0)
  }
})

test_that("every valid combination renders: scenario x location x outcome x view", {
  views <- c("context", "kpis", "time_body", "cause_body", "country_body", "compare_body", "assumptions_body")
  ids <- BUNDLE$catalogue[role == "scenario" & status == "ok", scenario_id]
  meas <- BUNDLE$defs[type == "measure", id]
  n <- 0L
  for (id in ids) {
    st <- precomputed_state(BUNDLE, id)
    locs <- if (id %in% defaults()) st$locations else c("SEAR", "MDV")
    loc_rv <- reactiveVal(locs[1]); meas_rv <- reactiveVal(meas[1])
    testServer(results_card_server, args = list(bundle = BUNDLE, state = reactive(st), location = loc_rv,
                                                measure = meas_rv, window = reactive(win_default(id))), {
      for (l in locs) for (m in meas) {
        loc_rv(l); meas_rv(m); session$flushReact()
        for (v in views) {
          html <- tryCatch(render_html(output[[v]]), error = function(e) paste("ERROR", conditionMessage(e)))
          expect_false(grepl("^ERROR", html), info = paste(id, l, m, v, html))
          expect_gt(nchar(html), 0)
        }
        n <<- n + 1L
      }
    })
  }
  expect_equal(n, 2L * 11L * length(meas) + (length(ids) - 2L) * 2L * length(meas))
})

test_that("unavailable views show their reason code, and every reason code used is defined", {
  st <- precomputed_state(BUNDLE, default_scenario(BUNDLE, "future_milestones"))
  testServer(results_card_server, args = list(bundle = BUNDLE, state = reactive(st), location = reactive("SEAR"),
                                              measure = reactive("q40q30"), window = reactive(c(2026L, 2050L))), {
    expect_match(render_html(output$cause_body), "q40q30_not_by_cause", fixed = TRUE)
  })
  one <- st; one$locations <- "BGD"; one$rows <- one$rows[location_id == "BGD"]
  testServer(results_card_server, args = list(bundle = BUNDLE, state = reactive(one), location = reactive("BGD"),
                                              measure = reactive("deaths_averted"), window = reactive(c(2026L, 2050L))), {
    expect_match(render_html(output$country_body), "single_country_run", fixed = TRUE)
  })
  expect_false("by_cause" %in% measure_views(BUNDLE, "q40q30"))
  src <- paste(unlist(lapply(list.files(file.path(APP_DIR, "R"), full.names = TRUE), readLines, warn = FALSE)), collapse = "\n")
  used <- c(regmatches(src, gregexpr('unavailable\\("[a-z0-9_]+"\\)', src))[[1]],
            regmatches(src, gregexpr('reason_text\\([A-Za-z$]+, "[a-z0-9_]+"\\)', src))[[1]])
  codes <- unique(sub('.*"([a-z0-9_]+)".*', "\\1", used))
  expect_gt(length(codes), 3L)
  defined <- BUNDLE$defs[type == "reason_code", id]
  expect_true(all(codes %in% defined), info = paste(setdiff(codes, defined), collapse = ", "))
})

test_that("the results CSV carries the provenance header and full-precision rows", {
  id <- default_scenario(BUNDLE, "future_milestones"); st <- precomputed_state(BUNDLE, id)
  f <- tempfile(fileext = ".csv"); on.exit(unlink(f))
  write_results_csv(f, BUNDLE, st, c(2026L, 2050L))
  x <- readLines(f)
  expect_match(x[1], BUNDLE$manifest$release_id, fixed = TRUE)
  expect_true(any(grepl(paste0("# spec_hash: ", st$spec_hash), x, fixed = TRUE)))
  d <- fread(f, skip = "location_id")
  expect_equal(range(d$year), c(2026L, 2050L))
  expect_equal(nrow(d), BUNDLE$results[scenario_id == id & year >= 2026, .N])
})

test_that("the app code does no outcome arithmetic (all numbers come from the shared core)", {
  for (f in list.files(file.path(APP_DIR, "R"), pattern = "\\.R$", full.names = TRUE)) {
    code <- sub("#.*$", "", readLines(f, warn = FALSE))
    hits <- grep("\\b(sum|cumsum|diff|rowSums|colSums|prod|cumprod)\\(", code, value = TRUE)
    expect_length(hits, 0)
  }
})
