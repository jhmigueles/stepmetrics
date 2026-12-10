# Synchrosqueezed continuous wavelet transform with a generalized Morse
# wavelet, as computed by ssqueezepy::ssq_cwt() (v0.6) with its defaults
# (scales = "log-piecewise", nv = 32, padtype = "reflect",
# squeezing = "sum", maprange = "peak", difftype = "trig", flipud = TRUE,
# L1 normalisation). Needed by the Oak method, which was designed on top of
# that function. Ported from ssqueezepy (MIT licence, Copyright (c) 2020
# OverLordGoldDragon); ssqueezepy computes in single precision and this port
# in double precision, so values agree to about 1e-5 in relative terms.

# Generalized Morse wavelet, order 0, L1 ("bandpass") normalisation.
.gmw_fun = function(beta = 90, gamma = 3) {
  wc = (beta / gamma)^(1 / gamma)
  function(w) {
    out = numeric(length(w))
    pos = w > 0
    out[pos] = 2 * exp(-beta * log(wc) + wc^gamma + beta * log(w[pos]) - w[pos]^gamma)
    out
  }
}

# Radian frequencies of an FFT of length N, times `scale`.
.xifn = function(scale, N) {
  i = 0:(N - 1)
  scale * 2 * pi / N * ifelse(i <= N %/% 2, i, i - N)
}

.p2up = function(n) {
  up = 2^(1 + round(log2(n)))
  n2 = (up - n) %/% 2
  c(up = up, n1 = up - n - n2, n2 = n2)
}

# numpy.pad(mode = "reflect")
.pad_reflect = function(x, n1, n2) {
  while (n1 > 0 || n2 > 0) {
    N = length(x)
    a = min(n1, N - 1); b = min(n2, N - 1)
    left = if (a > 0) x[(a + 1):2] else numeric(0)
    right = if (b > 0) x[(N - 1):(N - b)] else numeric(0)
    x = c(left, x, right)
    n1 = n1 - a; n2 = n2 - b
  }
  x
}

# Grid searches of ssqueezepy.utils.cwt_utils, kept with the same grid so
# that the scales match.
.find_maximum = function(fn, step_size = 1e-3, steps = 1e4, start = 0) {
  increment = as.integer(steps * step_size)
  largest = -1
  k = 0
  repeat {
    from = start + increment * k
    x = from + (0:(steps - 1)) * (increment / steps)
    y = abs(fn(x))
    if (max(y) > largest) {
      largest = max(y); at = x[which.max(y)]
    } else if (max(y) < largest) {
      break
    }
    k = k + 1
    if (max(x) > 1000) stop("Maximum of the wavelet not found.", call. = FALSE)
  }
  c(at = at, value = largest)
}

.find_first_occurrence = function(fn, value, step_size = 1e-3, steps = 1e4,
                                  start = 0, limit = 1000) {
  increment = as.integer(steps * step_size)
  k = 0
  repeat {
    from = start + increment * k
    x = from + (0:(steps - 1)) * (increment / steps)
    x = pmin(x, limit)
    y = abs(fn(x))
    if (any(abs(y - value) <= max(abs(diff(y))))) {
      return(x[which.min(abs(y - value))])
    }
    k = k + 1
    if (max(x) >= limit) stop("Value not found in the wavelet.", call. = FALSE)
  }
}

.logscale_transition_idx = function(s) {
  d2 = abs(diff(log(s), differences = 2))
  idx = which.max(d2) + 2 # 1-based index of the first scale after the change
  d2max = max(d2)
  d2[idx - 2] = 0
  if (!(d2max > 100 * mean(abs(d2)))) return(NULL)
  if (!all(abs(d2) < 1e-14)) return(NULL)
  idx
}

# Scales of scales = "log-piecewise" (preset "maximal", downsample = 4).
.ssq_scales = function(N, fn, nv = 32, downsample = 4) {
  M = .p2up(N)[["up"]]
  pk = .find_maximum(fn)
  # min scale: half the peak, to the left of the peak
  w_cut = .find_first_occurrence(fn, 0.5 * pk[["value"]], start = 0,
                                 limit = pk[["at"]])
  min_scale = w_cut / pi
  # max scale: bin_loc = 2, bin_amp = 1
  scalec = (4 / pi) * pk[["at"]]
  xi = .xifn(scalec, M)
  psih = fn(xi)[1:(M %/% 2 + 1)]
  midx = which.max(psih)
  w_bin = xi[max(which(psih[seq_len(midx - 1)] < max(psih)))]
  max_scale = scalec * (w_bin / xi[3])
  na = ceiling(nv * log2(max_scale / min_scale))
  mn_pow = floor(nv * log2(min_scale))
  scales = 2^((mn_pow:(mn_pow + na - 1)) / nv)
  idx = .find_downsampling_scale(fn, scales)
  if (!is.null(idx)) {
    s1 = scales[seq_len(idx - 1)]
    s2 = scales[seq(idx + downsample - 1, length(scales), by = downsample)]
    scales = c(s1, s2)
  }
  scales
}

# 1-based index of the first scale whose wavelets are too dense in
# frequency, or NULL (ssqueezepy find_downsampling_scale, method "sum").
.find_downsampling_scale = function(fn, scales, span = 5, tol = 3,
                                    nonzero_th = 0.02, nonzero_tol = 4,
                                    N = 2048) {
  xi = .xifn(1, N)[1:(N / 2)]
  Psih = t(vapply(scales, function(s) fn(s * xi), numeric(N / 2)))
  n_groups = length(scales) - span - 1
  i = 0
  for (i in 0:(n_groups - 1)) {
    ps = Psih[(i + 1):(i + span), , drop = FALSE]
    rmax = apply(ps, 1, max)
    if (sum(ps > nonzero_th * rmax) / span > nonzero_tol) next
    peaks = apply(ps, 1, which.max)
    joint = which.max(apply(ps, 2, prod))
    if (sum(abs(peaks - joint)) < tol) break
  }
  if (i < n_groups - 1) i + 1 else NULL
}

.exp_fm = function(t, fmin, fmax) {
  tmin = min(t); tmax = max(t)
  a = (fmin^tmax / fmax^tmin)^(1 / (tmax - tmin))
  b = fmax^(1 / tmax) * (1 / a)^(1 / tmax)
  a * b^t
}

# Frequency (Hz) at which the wavelet at `scale` peaks on an FFT grid of
# length N (maprange = "peak").
.peak_freq = function(fn, scale, N, dt) {
  w = .xifn(1, N)
  w[which.max(fn(scale * w)^2)] / (2 * pi) / dt
}

.ssq_freqs = function(scales, N, fn, dt) {
  M = .p2up(N)[["up"]]
  fm = .peak_freq(fn, scales[length(scales)], M, dt)
  fM = .peak_freq(fn, scales[1], M, dt)
  na = length(scales)
  idx = .logscale_transition_idx(scales)
  if (is.null(idx)) return(fm * (fM / fm)^((0:(na - 1)) / (na - 1)))
  idx0 = idx - 1 # 0-based, as in ssqueezepy
  f1 = .peak_freq(fn, scales[idx], M, dt)
  t1 = (0:(na - idx0 - 2)) / (na - 1)
  t2 = ((na - idx0 - 1):(na - 1)) / (na - 1)
  t1 = c(t1, t2[1])
  sqf1 = .exp_fm(t1, fm, f1)
  c(sqf1[-length(sqf1)], .exp_fm(t2, f1, fM))
}

# Returns list(Tx = complex matrix [frequency x time], freqs = Hz, in
# decreasing order as in ssqueezepy with flipud = TRUE).
.ssq_cwt = function(x, fs, beta = 90, gamma = 3, nv = 32) {
  fn = .gmw_fun(beta, gamma)
  N = length(x)
  dt = 1 / fs
  scales = .ssq_scales(N, fn, nv = nv)
  pp = .p2up(N)
  xp = .pad_reflect(x, pp[["n1"]], pp[["n2"]])
  Np = length(xp)
  xh = stats::fft(xp)
  xi = .xifn(1, Np)
  nyq = if (Np %% 2 == 0) Np %/% 2 + 1 else NA
  keep = pp[["n1"]] + seq_len(N)
  ns = length(scales)
  Wx = dWx = matrix(0 + 0i, ns, N)
  for (i in seq_len(ns)) {
    psih = fn(scales[i] * xi)
    if (!is.na(nyq)) psih[nyq] = psih[nyq] / 2
    Wx[i, ] = (stats::fft(psih * xh, inverse = TRUE) / Np)[keep]
    dWx[i, ] = (stats::fft(psih * xh * (1i * xi / dt), inverse = TRUE) / Np)[keep]
  }
  freqs = .ssq_freqs(scales, N, fn, dt) # increasing
  # constants of the squeezing (log scales: ln(2) / nv per scale)
  nvs = 1 / diff(log2(scales)); nvs = c(nvs[1], nvs)
  const = log(2) / nvs
  # phase transform and frequency bin of every coefficient
  gam = 10 * 1.1920929e-07
  A = Re(dWx); B = Im(dWx); C = Re(Wx); D = Im(Wx)
  w = abs((B * C - A * D) / ((C^2 + D^2) * 2 * pi))
  wl = log2(w)
  vl = log2(freqs)
  omax = length(freqs) - 1
  idx = .logscale_transition_idx(freqs)
  if (is.null(idx)) {
    dvl = vl[2] - vl[1]
    k = pmin(round(pmax((wl - vl[1]) / dvl, 0)), omax)
  } else {
    vlmin0 = vl[1]; vlmin1 = vl[idx - 1]
    dvl0 = vl[2] - vl[1]; dvl1 = vl[idx] - vl[idx - 1]
    k = ifelse(wl > vlmin1,
               pmin(round((wl - vlmin1) / dvl1) + (idx - 2), omax),
               pmax(round((wl - vlmin0) / dvl0), 0))
  }
  k = omax - k # flipud
  use = Mod(Wx) > gam & !is.na(k)
  contrib = Wx * const # const per row (scale)
  col = col(Wx)[use]
  row_out = k[use] + 1
  Tx = matrix(0 + 0i, ns, N)
  key = (col - 1) * ns + row_out
  re = rowsum(Re(contrib[use]), key, reorder = TRUE)
  im = rowsum(Im(contrib[use]), key, reorder = TRUE)
  cells = as.integer(rownames(re))
  Tx[cells] = complex(real = re[, 1], imaginary = im[, 1])
  list(Tx = Tx, freqs = rev(freqs), scales = scales, Wx = Wx)
}
