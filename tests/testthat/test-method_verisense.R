ref = new.env()
sys.source(reference_script("verisense_count_steps_shimmer.R"), envir = ref)

coeffs_of = function(method) {
  p = get(method, envir = .step_registry)$defaults
  c(p$k, p$period_min, p$period_max, p$sim_thres, p$cont_win_size,
    p$cont_thres, p$var_thres, p$mag_thres)
}

steps_per_second = function(steps, d, sf = 15) {
  n_sec = length(seq(1, nrow(d), by = sf))
  idx = floor(round((steps$time - d$time[1]) * sf) / sf) + 1
  tabulate(idx, nbins = n_sec)
}

test_that("both Verisense methods are registered", {
  m = step_methods()
  expect_true(all(c("verisense_original", "verisense_revised") %in% m$name))
  expect_equal(m$sf[m$name == "verisense_revised"], 15)
  expect_equal(coeffs_of("verisense_revised"), c(4, 4, 20, -1, 4, 4, 0.01, 1.25))
  expect_equal(coeffs_of("verisense_original"), c(3, 5, 15, -0.5, 4, 4, 0.001, 1.2))
})

test_that("the port selects the same steps as the original script", {
  scenarios = list(
    list(cadence = 110, amp = 0.6, noise = 0.02),
    list(cadence = 90, amp = 0.4, noise = 0.05),
    list(cadence = 130, amp = 0.9, noise = 0.1),
    list(cadence = 70, amp = 0.3, noise = 0.08)
  )
  bouts = data.frame(start = c(5, 50, 100), end = c(35, 58, 170))
  n_compared = 0
  for (method in c("verisense_revised", "verisense_original")) {
    for (s in seq_along(scenarios)) {
      for (seed in 1:3) {
        sc = scenarios[[s]]
        d = make_walking(180, bouts, cadence = sc$cadence, amp = sc$amp,
                         noise = sc$noise, sf = 15, seed = seed)
        expected = ref$verisense_count_steps(as.matrix(d[, c("x", "y", "z")]),
                                             coeffs_of(method))
        got = detect_steps(d, method, sf = 15, tz = "UTC")
        expect_equal(steps_per_second(got, d), as.numeric(expected),
                     info = paste(method, s, seed))
        n_compared = n_compared + 1
      }
    }
  }
  expect_equal(n_compared, 24)
})

test_that("Verisense counts steps of a clean walk and none at rest", {
  bouts = data.frame(start = 10, end = 70)
  d = make_walking(90, bouts, cadence = 110, amp = 0.6, noise = 0.02, sf = 15)
  s = detect_steps(d, "verisense_revised", sf = 15, tz = "UTC")
  truth = attr(d, "steps")
  b = benchmark_steps(s, truth, tolerance = 0.2)$summary
  expect_gt(b$sensitivity, 0.9)
  expect_gt(b$precision, 0.95)
  rest = make_walking(60, data.frame(start = numeric(0), end = numeric(0)),
                      sf = 15)
  expect_equal(nrow(detect_steps(rest, "verisense_revised", sf = 15)), 0)
  expect_equal(nrow(detect_steps(rest[1:3, ], "verisense_revised", sf = 15)), 0)
})

test_that("Verisense resamples other rates to 15 Hz", {
  bouts = data.frame(start = 10, end = 70)
  d = make_walking(90, bouts, cadence = 110, amp = 0.6, noise = 0.02, sf = 100)
  s = detect_steps(d, "verisense_revised", sf = 100, tz = "UTC")
  b = benchmark_steps(s, attr(d, "steps"), tolerance = 0.2)$summary
  expect_gt(b$sensitivity, 0.9)
  expect_gt(b$precision, 0.95)
})

test_that("Verisense runs through myfun_steps like in GGIR", {
  bouts = data.frame(start = c(10, 80), end = c(60, 110))
  d = make_walking(120, bouts, sf = 15)
  mf = myfun_steps("verisense_revised")
  expect_equal(mf$expected_sample_rate, 15)
  counts = mf$FUN(cbind(d$time, d$x, d$y, d$z), mf$parameters)
  expected = ref$verisense_count_steps(as.matrix(d[, c("x", "y", "z")]),
                                       coeffs_of("verisense_revised"))
  expect_equal(as.numeric(counts), as.numeric(expected))
})
