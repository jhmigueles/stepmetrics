# Digital Butterworth filters in base R, equivalent to signal::butter()
# (bilinear transform with frequency prewarping, as in Octave and
# scipy.signal.butter) and signal::filtfilt() (forward and backward pass
# with zero initial conditions, padding the end with zeros).

# n: order of the prototype (a band-pass filter has order 2n);
# W: cut-off frequency or frequencies relative to the Nyquist frequency.
.butter = function(n, W, type = c("low", "high", "pass")) {
  type = match.arg(type)
  if (any(W <= 0) || any(W >= 1)) stop("Cut-off frequencies must be in (0, 1).", call. = FALSE)
  if (type == "pass" && length(W) != 2) stop("A band-pass filter needs two cut-off frequencies.", call. = FALSE)
  w = tan(pi * W / 2) # prewarping (sampling period T = 2)
  p = exp(1i * pi * (2 * seq_len(n) + n - 1) / (2 * n)) # analog prototype
  z = complex(0)
  k = 1
  if (type == "low") {
    z = z; p = p * w; k = k * w^n
  } else if (type == "high") {
    k = k * Re(prod(-z) / prod(-p))
    z = complex(real = rep(0, n)); p = w / p
  } else {
    bw = w[2] - w[1]; wo2 = w[1] * w[2]
    hb = p * bw / 2
    p = c(hb + sqrt(hb^2 - wo2), hb - sqrt(hb^2 - wo2))
    z = complex(real = rep(0, n))
    k = k * bw^n
  }
  # bilinear transform: s -> (z - 1) / (z + 1)
  zd = (1 + z) / (1 - z)
  pd = (1 + p) / (1 - p)
  kd = k * Re(prod(1 - z) / prod(1 - p))
  zd = c(zd, rep(-1, length(p) - length(z)))
  list(b = Re(kd * .poly(zd)), a = Re(.poly(pd)))
}

.poly = function(r) {
  out = 1 + 0i
  for (ri in r) out = c(out, 0) - c(0, ri * out)
  out
}

# Direct-form IIR filter with zero initial conditions (as signal::filter).
.iir = function(b, a, x) {
  b = b / a[1]; a = a / a[1]
  nb = length(b)
  u = stats::filter(c(rep(0, nb - 1), x), b, method = "convolution", sides = 1)
  u = as.numeric(u)[-seq_len(nb - 1)]
  if (length(a) > 1) {
    u = as.numeric(stats::filter(u, -a[-1], method = "recursive"))
  }
  u
}

# Zero-phase filtering (as signal::filtfilt).
.filtfilt = function(b, a, x) {
  y = .iir(b, a, c(x, numeric(2 * max(length(a), length(b)))))
  rev(.iir(b, a, rev(y)))[seq_along(x)]
}
