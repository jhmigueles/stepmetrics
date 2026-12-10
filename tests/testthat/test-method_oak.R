oak_scenarios = list(s1 = c(110, 0.6, 0.02, 1), s2 = c(90, 0.4, 0.05, 2),
                     s5 = c(100, 0.5, 0.3, 5))
oak_bouts = data.frame(start = c(5, 50, 100), end = c(35, 58, 170))

test_that("the synchrosqueezed CWT keeps the energy of a pure tone at its frequency", {
  tt = (0:599) / 10
  s = stepmetrics:::.ssq_cwt(sin(2 * pi * 1.8 * tt), fs = 10)
  expect_equal(length(s$freqs), nrow(s$Tx))
  expect_true(all(diff(s$freqs) < 0))
  peak = s$freqs[which.max(rowSums(Mod(s$Tx[, 100:500])))]
  expect_equal(peak, 1.8, tolerance = 0.03)
})

test_that("Oak gives the same cadence as forest (Python) per second", {
  ref = utils::read.csv(reference_script("oak_forest_cadence.csv"))
  for (nm in names(oak_scenarios)) {
    s = oak_scenarios[[nm]]
    d = make_walking(180, oak_bouts, cadence = s[1], amp = s[2], noise = s[3],
                     sf = 10, seed = s[4])
    vm = sqrt(d$x^2 + d$y^2 + d$z^2) - 1
    cad = stepmetrics:::.oak_find_walking(vm, fs = 10)
    expect_equal(cad, ref[[nm]], tolerance = 1e-8, info = nm)
  }
})

test_that("Oak returns steps whose number equals the accumulated cadence", {
  s = oak_scenarios$s1
  d = make_walking(180, oak_bouts, cadence = s[1], amp = s[2], noise = s[3],
                   sf = 10, seed = s[4])
  steps = detect_steps(d, "oak", sf = 10, tz = "UTC")
  ref = utils::read.csv(reference_script("oak_forest_cadence.csv"))
  expect_equal(nrow(steps), floor(sum(ref$s1)))
  expect_true(all(diff(steps$time) > 0))
  expect_true(all(c("time", "cadence", "method") %in% names(steps)))
  b = benchmark_steps(steps, attr(d, "steps"), tolerance = 0.3)$summary
  expect_lt(abs(b$count_error) / b$n_reference, 0.05)
})

test_that("Oak resamples, splits long recordings and finds nothing at rest", {
  bouts = data.frame(start = 20, end = 80)
  d = make_walking(100, bouts, cadence = 110, amp = 0.6, noise = 0.02, sf = 30)
  steps = detect_steps(d, "oak", sf = 30)
  expect_lt(abs(nrow(steps) - length(attr(d, "steps"))), 10)
  blocks = detect_steps(d, "oak", sf = 30, params = list(block_s = 50))
  expect_lt(abs(nrow(blocks) - nrow(steps)), 10)
  rest = make_walking(60, bouts[0, ], sf = 10)
  expect_equal(nrow(detect_steps(rest, "oak", sf = 10)), 0)
})

test_that("Oak runs through myfun_steps", {
  bouts = data.frame(start = 10, end = 50)
  d = make_walking(60, bouts, cadence = 110, amp = 0.6, noise = 0.02, sf = 10)
  mf = myfun_steps("oak")
  expect_equal(mf$expected_sample_rate, 10)
  counts = mf$FUN(cbind(d$time, d$x, d$y, d$z), mf$parameters)
  expect_equal(sum(counts), nrow(detect_steps(d, "oak", sf = 10)))
})

test_that("helpers match their scipy counterparts", {
  # scipy.signal.windows.tukey(10, 0.5)
  expect_equal(stepmetrics:::.tukey(10, 0.5),
               c(0, 0.41317591, 0.96984631, 1, 1, 1, 1, 0.96984631,
                 0.41317591, 0), tolerance = 1e-7)
  # scipy.signal.find_peaks([0, 2, 1, 3, 3, 3, 1, 5, 5, 0]) -> [1, 4, 7]
  expect_equal(stepmetrics:::.find_peaks(c(0, 2, 1, 3, 3, 3, 1, 5, 5, 0)),
               c(2, 5, 8))
})
