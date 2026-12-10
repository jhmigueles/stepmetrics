# Toy step-detection methods used only in the tests: one step at every local
# maximum of the acceleration magnitude above a threshold, at least
# `refractory` seconds after the previous one.
toy_core = function(data, sf, params) {
  a = sqrt(data$x^2 + data$y^2 + data$z^2)
  n = length(a)
  if (n < 3) return(NULL)
  i = which(a > params$threshold & a >= c(-Inf, a[-n]) & a > c(a[-1], -Inf))
  if (!length(i)) return(NULL)
  keep = i[1]
  for (j in i[-1]) if (data$time[j] - data$time[keep[length(keep)]] > params$refractory) keep = c(keep, j)
  data.frame(time = data$time[keep], type = "displacement")
}

toy_gyro_core = function(data, sf, params) {
  out = toy_core(data, sf, params)
  if (is.null(out)) return(NULL)
  out$peak_gyro = max(abs(data$gx))
  out
}

register_toy_methods = function() {
  register_step_method("toy", toy_core, version = "0.0.1", sf = 50,
                       min_sf = 25,
                       defaults = list(threshold = 1.5, refractory = 0.3))
  register_step_method("toy_gyro", toy_gyro_core, version = "0.0.1",
                       requires = c("acc", "gyro"), sf = 100,
                       defaults = list(threshold = 1.5, refractory = 0.3))
}

# Synthetic recording: 1 g at rest plus a 2.5 g impact at each step time.
make_impacts = function(step_times, duration, sf = 50, t0 = 1792390000) {
  tm = t0 + (seq_len(round(duration * sf)) - 1) / sf
  z = rep(1, length(tm))
  for (s in step_times) {
    k = which.min(abs(tm - (t0 + s)))
    z[k] = 2.5
    if (k > 1) z[k - 1] = 1.6
    if (k < length(z)) z[k + 1] = 1.6
  }
  data.frame(time = tm, x = 0, y = 0, z = z, gx = 10, gy = 0, gz = 0)
}

testdata = function(name) testthat::test_path("testdata", name)

# Synthetic walking: gravity on z plus a periodic impact at `cadence`
# (steps/min) of amplitude `amp` g during the bouts, Gaussian noise of sd
# `noise` g, and rest between bouts. bouts: data.frame(start, end) in s.
make_walking = function(duration, bouts, cadence = 110, amp = 0.6,
                        noise = 0.02, sf = 15, seed = 1, t0 = 1792390000) {
  set.seed(seed)
  tt = (seq_len(round(duration * sf)) - 1) / sf
  z = rep(1, length(tt))
  step_times = numeric(0)
  for (b in seq_len(nrow(bouts))) {
    s = seq(bouts$start[b], bouts$end[b], by = 60 / cadence)
    step_times = c(step_times, s)
    for (st in s) z = z + amp * exp(-((tt - st) / 0.06)^2)
  }
  d = data.frame(time = t0 + tt,
                 x = stats::rnorm(length(tt), 0, noise),
                 y = stats::rnorm(length(tt), 0, noise),
                 z = z + stats::rnorm(length(tt), 0, noise))
  attr(d, "steps") = t0 + step_times
  d
}

reference_script = function(name) testthat::test_path("reference", name)
