test_that("the Butterworth filter matches signal::butter and scipy", {
  # reference values from scipy.signal.butter(4, [0.25, 2.5] / 15, "band")
  f = stepmetrics:::.butter(4, c(0.25, 2.5) / 15, "pass")
  expect_equal(f$b, c(0.001782609992, 0, -0.007130439968, 0, 0.010695659952,
                      0, -0.007130439968, 0, 0.001782609992), tolerance = 1e-9)
  expect_equal(f$a, c(1, -6.679289586763, 19.63385954396, -33.20401180519,
                      35.357847519386, -24.286241833991, 10.509374107319,
                      -2.619468050387, 0.287930429421), tolerance = 1e-9)
  # scipy.signal.butter(2, 0.2) and butter(3, 0.1, "high")
  lo = stepmetrics:::.butter(2, 0.2, "low")
  expect_equal(lo$b, c(0.067455273889, 0.134910547778, 0.067455273889), tolerance = 1e-9)
  expect_equal(lo$a, c(1, -1.14298050254, 0.412801598096), tolerance = 1e-9)
  hi = stepmetrics:::.butter(3, 0.1, "high")
  expect_equal(hi$b, c(0.729440722639, -2.188322167917, 2.188322167917,
                       -0.729440722639), tolerance = 1e-9)
})

test_that("filtfilt is zero-phase", {
  sf = 30
  tt = seq(0, 20, by = 1 / sf)
  x = sin(2 * pi * 1 * tt)
  f = stepmetrics:::.butter(4, c(0.25, 2.5) / (sf / 2), "pass")
  y = stepmetrics:::.filtfilt(f$b, f$a, x)
  mid = tt > 5 & tt < 15
  expect_lt(max(abs(y[mid] - x[mid])), 0.02)
})

test_that("SDT is registered with the published thresholds", {
  m = step_methods()
  expect_true("sdt" %in% m$name)
  bouts = data.frame(start = 10, end = 70)
  d = make_walking(90, bouts, cadence = 110, amp = 0.3, noise = 0.01, sf = 30)
  wrist = detect_steps(d, "sdt", sf = 30, tz = "UTC")
  waist = detect_steps(d, "sdt", sf = 30, params = list(location = "waist"))
  high = detect_steps(d, "sdt", sf = 30, params = list(threshold = 10))
  expect_gte(nrow(waist), nrow(wrist))
  expect_equal(nrow(high), 0)
  expect_error(detect_steps(d, "sdt", sf = 30, params = list(location = "ankle")))
})

test_that("SDT counts the steps of a clean walk", {
  bouts = data.frame(start = c(10, 100), end = c(70, 130))
  for (sf in c(30, 100)) {
    d = make_walking(150, bouts, cadence = 110, amp = 0.3, noise = 0.01, sf = sf)
    s = detect_steps(d, "sdt", sf = sf, tz = "UTC")
    b = benchmark_steps(s, attr(d, "steps"), tolerance = 0.2)$summary
    expect_gt(b$sensitivity, 0.95)
    expect_gt(b$precision, 0.9)
  }
  expect_error(suppressWarnings(
    detect_steps(make_walking(10, bouts[0, ], sf = 4), "sdt", sf = 4)),
               "too low")
})

test_that("SDT runs through myfun_steps", {
  bouts = data.frame(start = 10, end = 50)
  d = make_walking(60, bouts, cadence = 110, amp = 0.3, noise = 0.01, sf = 30)
  mf = myfun_steps("sdt", params = list(location = "waist"))
  counts = mf$FUN(cbind(d$time, d$x, d$y, d$z), mf$parameters)
  s = detect_steps(d, "sdt", sf = 30, params = list(location = "waist"))
  expect_equal(sum(counts), nrow(s))
})
