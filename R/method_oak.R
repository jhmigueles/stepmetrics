# Oak walking recognition and step counting (Straczkiewicz et al. 2023).
#
# Port of forest.oak (onnela-lab/forest, BSD 3-Clause licence, Copyright
# (c) 2020, onnela-lab): preprocess_bout(), get_pp(),
# compute_interpolate_cwt(), identify_peaks_in_cwt(),
# find_continuous_dominant_peaks() and find_walking(). The synchrosqueezed
# wavelet transform it relies on (ssqueezepy) is ported in R/ssq_cwt.R.
#
# Oak estimates the cadence of every second of walking, not the time of
# each step. To fit the contract of the package, steps are placed within
# each second of walking at the estimated rate, so that their number equals
# the cadence accumulated over the recording.

# Resample to fs Hz as forest.oak.preprocess_bout(): times from the first
# sample in steps of 1/fs (end excluded), linear interpolation, last second
# completed if 70% of it is present, otherwise trimmed; returns the start
# of every second and the vector magnitude minus 1 g.
.oak_preprocess = function(time, x, y, z, fs = 10) {
  if (length(time) < 2) return(NULL)
  n = ceiling((time[length(time)] - time[1]) * fs - 1e-9)
  tt = time[1] + (0:(n - 1)) / fs
  adj = function(v) {
    v = stats::approx(time, v, xout = tt, ties = "ordered")$y
    r = length(v) %% fs
    if (r >= 0.7 * fs) c(v, rep(v[length(v)], fs - r)) else v[seq_len(length(v) %/% fs * fs)]
  }
  x = adj(x); y = adj(y); z = adj(z)
  n_sec = length(x) %/% fs
  if (n_sec == 0) return(NULL)
  vm = sqrt(x^2 + y^2 + z^2)
  if (mean(vm) > 5) vm = vm / 9.80665
  list(t = tt[seq(1, n_sec * fs, by = fs)], vm = vm - 1)
}

# scipy.signal.windows.tukey(n, alpha, sym = TRUE)
.tukey = function(n, alpha = 0.02) {
  if (n <= 1) return(rep(1, n))
  k = 0:(n - 1)
  width = floor(alpha * (n - 1) / 2)
  w = rep(1, n)
  n1 = k[k <= width]
  w[n1 + 1] = 0.5 * (1 + cos(pi * (-1 + 2 * n1 / alpha / (n - 1))))
  n3 = k[k >= (n - width - 1)]
  w[n3 + 1] = 0.5 * (1 + cos(pi * (-2 / alpha + 1 + 2 * n3 / alpha / (n - 1))))
  w
}

# scipy.signal.find_peaks() without conditions: local maxima, the middle
# of flat peaks, excluding the edges. 1-based indices.
.find_peaks = function(v) {
  n = length(v)
  out = integer(0)
  i = 2
  while (i < n) {
    if (v[i - 1] < v[i]) {
      j = i
      while (j < n && v[j + 1] == v[i]) j = j + 1
      if (j < n && v[j + 1] < v[i]) {
        out = c(out, (i + j) %/% 2)
        i = j
      }
    }
    i = i + 1
  }
  out
}

.oak_cwt = function(bout, fs) {
  bout = c(numeric(5 * fs), bout * .tukey(length(bout), 0.02), numeric(5 * fs))
  s = .ssq_cwt(bout[-length(bout)], fs = 10)
  coefs = cbind(s$Tx, s$Tx[, ncol(s$Tx)])
  coefs = Mod(coefs)^2
  freqs_interp = seq(0.5, 4.5 - 1e-9, by = 0.05)
  # linear interpolation along frequency (freqs are in decreasing order)
  fr = rev(s$freqs); coefs = coefs[nrow(coefs):1, , drop = FALSE]
  j = findInterval(freqs_interp, fr)
  wgt = (freqs_interp - fr[j]) / (fr[j + 1] - fr[j])
  interp = coefs[j, , drop = FALSE] * (1 - wgt) + coefs[j + 1, , drop = FALSE] * wgt
  keep = (5 * fs + 1):(ncol(interp) - 5 * fs)
  list(freqs = freqs_interp, coefs = interp[, keep, drop = FALSE])
}

.oak_dominant_peaks = function(freqs, coefs, fs, step_freq, alpha, beta) {
  n_sec = ncol(coefs) %/% fs
  dp = matrix(0, nrow(coefs), n_sec)
  loc_min = which.min(abs(freqs - step_freq[1]))
  loc_max = which.min(abs(freqs - step_freq[2]))
  for (i in seq_len(n_sec)) {
    win = rowSums(coefs[, ((i - 1) * fs + 1):(i * fs), drop = FALSE])
    locs = .find_peaks(win)
    if (!length(locs)) next
    pks = win[locs]
    o = order(-pks)
    locs = locs[o]; pks = pks[o]
    j = which(locs >= loc_min & locs <= loc_max)[1]
    if (is.na(j)) next
    a = pks[locs < loc_min]; a = if (length(a)) max(a) else 0
    b = pks[locs > loc_max]; b = if (length(b)) max(b) else 0
    if (b / pks[j] < beta || a / pks[j] < alpha) dp[locs[j], i] = 1
  }
  dp
}

.oak_continuous_peaks = function(valid_peaks, min_t, delta) {
  nr = nrow(valid_peaks); nc = ncol(valid_peaks)
  ext = cbind(valid_peaks, 0)
  cont = matrix(0, nr, nc + 1)
  if (nc + 1 - min_t < 1) return(cont[, seq_len(nc), drop = FALSE])
  windows = c(0:(min_t - 1), if (min_t >= 2) (min_t - 2):0)
  for (s in 0:(nc - min_t)) {
    cols = s + seq_len(min_t) # columns of the slice in ext (a view)
    stop_ = TRUE
    for (w in windows) {
      cw = cols[w + 1]
      pr = which(ext[, cw] != 0)
      stop_ = TRUE
      for (p in pr) {
        idx = max(1, p - delta):min(p + delta, nr)
        v = ext[p, cw]
        if (w == 0) {
          p1 = v + ext[idx, cw + 1]; ok = any(p1 > 1)
        } else if (w == min_t - 1) {
          p1 = v + ext[idx, cw - 1]; ok = any(p1 > 1)
        } else {
          p1 = v + ext[idx, cw - 1]; p2 = v + ext[idx, cw + 1]
          ok = any(p1 > 1) && any(p2 > 1)
        }
        if (ok) stop_ = FALSE else ext[p, cw] = 0
      }
      if (stop_) break
    }
    if (!stop_) cont[, cols] = ext[, cols]
  }
  cont[, seq_len(nc), drop = FALSE]
}

# Cadence (steps/s) of every second of vm (10 Hz, minus 1 g).
.oak_find_walking = function(vm, fs = 10, min_amp = 0.3, step_freq = c(1.4, 2.3),
                             alpha = 0.6, beta = 2.5, min_t = 3, delta = 20) {
  n_sec = length(vm) %/% fs
  m = matrix(vm[seq_len(n_sec * fs)], nrow = fs)
  pp = apply(m, 2, function(v) max(v) - min(v))
  valid = pp >= min_amp
  cad = numeric(n_sec)
  if (sum(valid) < min_t) return(cad)
  bout = as.vector(m[, valid])
  cw = .oak_cwt(bout, fs)
  dp = .oak_dominant_peaks(cw$freqs, cw$coefs, fs, step_freq, alpha, beta)
  vp = matrix(0, nrow(dp), n_sec)
  vp[, valid] = dp
  cp = .oak_continuous_peaks(vp, min_t, delta)
  for (i in seq_len(n_sec)) {
    f = which(cp[, i] > 0)
    if (length(f)) cad[i] = cw$freqs[f[1]]
  }
  cad
}

# Steps placed at the estimated rate within the seconds of walking.
.cadence_to_steps = function(sec_start, cad) {
  cum = c(0, cumsum(cad))
  n = floor(cum[length(cum)] + 1e-9)
  if (n == 0) return(numeric(0))
  k = seq_len(n)
  i = findInterval(k - 1e-9, cum, left.open = FALSE) # second of each step
  sec_start[i] + (k - cum[i]) / cad[i]
}

.oak_core = function(data, sf, params) {
  fs = 10
  block = params$block_s
  t0 = data$time[1]
  blk = if (is.finite(block)) floor((data$time - t0) / block) else rep(0, nrow(data))
  out = list()
  for (b in unique(blk)) {
    i = which(blk == b)
    pre = .oak_preprocess(data$time[i], data$x[i], data$y[i], data$z[i], fs)
    if (is.null(pre)) next
    cad = .oak_find_walking(pre$vm, fs, params$min_amp,
                            c(params$step_freq_min, params$step_freq_max),
                            params$alpha, params$beta, params$min_t,
                            params$delta)
    st = .cadence_to_steps(pre$t, cad)
    if (length(st)) {
      out[[length(out) + 1]] = data.frame(
        time = st, cadence = cad[findInterval(st, pre$t)] * 60)
    }
  }
  if (!length(out)) return(NULL)
  do.call(rbind, out)
}

.register_builtin_oak = function() {
  register_step_method(
    "oak", .oak_core, version = "1.0.0",
    sf = 10, min_sf = 10, locations = c("wrist", "waist", "thigh", "ankle", "pocket"),
    defaults = list(min_amp = 0.3, step_freq_min = 1.4, step_freq_max = 2.3,
                    alpha = 0.6, beta = 2.5, min_t = 3, delta = 20,
                    block_s = 600),
    citation = paste(
      "Straczkiewicz M, Huang EJ, Onnela JP (2023). A 'one-size-fits-most'",
      "walking recognition method for smartphones, smartwatches, and wearable",
      "accelerometers. npj Digital Medicine 6:29.",
      "doi:10.1038/s41746-022-00745-z"),
    license = "BSD 3-Clause (Copyright (c) 2020, onnela-lab); ported to R",
    description = paste(
      "Walking recognised from the dominant frequency of the synchrosqueezed",
      "wavelet transform (1.4-2.3 Hz); steps from the cadence of each second."))
}
