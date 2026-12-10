# Verisense step-detection algorithm.
#
# The core (.verisense_peaks) is a port of verisense_count_steps.R from
# https://github.com/ShimmerEngineering/Verisense-Toolbox
# (Verisense_step_algorithm), distributed with the following licence:
#
#   Copyright (c) 2020 Shimmer
#
#   Permission is hereby granted, free of charge, to any person obtaining a
#   copy of this software and associated documentation files (the
#   "Software"), to deal in the Software without restriction, including
#   without limitation the rights to use, copy, modify, merge, publish,
#   distribute, sublicense, and/or sell copies of the Software, and to permit
#   persons to whom the Software is furnished to do so, subject to the
#   following conditions:
#
#   The above copyright notice and this permission notice shall be included
#   in all copies or substantial portions of the Software.
#
#   THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS
#   OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
#   MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN
#   NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
#   DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR
#   OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE
#   USE OR OTHER DEALINGS IN THE SOFTWARE.
#
# Changes from the original: it returns the sample index of every step
# instead of steps per second, takes the coefficients as a named list, and
# returns no steps (instead of failing) when too few peaks survive a filter
# for the next one to be computed. The selection of peaks is unchanged; the
# tests check it against the original script.

.verisense_peaks = function(acc, p) {
  none = integer(0)
  if (length(acc) < 2 || stats::sd(acc) < p$sd_thres) return(none)
  k = p$k
  half_k = round(k / 2)
  segments = floor(length(acc) / k)
  if (segments < 1) return(none)
  peak_info = matrix(NA, nrow = segments, ncol = 5)
  # columns: peak location, acc magnitude, periodicity (samples),
  # similarity, continuity
  for (i in seq_len(segments)) {
    start_idx = (i - 1) * k + 1
    end_idx = start_idx + (k - 1)
    tmp_loc_a = which.max(acc[start_idx:end_idx])
    tmp_loc_b = (i - 1) * k + tmp_loc_a
    # keep it only if it is the maximum in the range -k/2:+k/2
    start_idx_ctr = max(1, tmp_loc_b - half_k)
    end_idx_ctr = min(length(acc), tmp_loc_b + half_k)
    check_loc = which.max(acc[start_idx_ctr:end_idx_ctr])
    if (check_loc == (half_k + 1)) {
      peak_info[i, 1] = tmp_loc_b
      peak_info[i, 2] = max(acc[start_idx:end_idx])
    }
  }
  peak_info = peak_info[!is.na(peak_info[, 1]), , drop = FALSE]
  # magnitude threshold
  peak_info = peak_info[peak_info[, 2] > p$mag_thres, , drop = FALSE]
  # (the original requires more than 10 cells, i.e. at least 3 peaks)
  num_peaks = nrow(peak_info)
  if (num_peaks <= 2) return(none)
  # periodicity; as in the original, the last peak (no periodicity) is kept
  # as a row of NA by the subsetting below
  peak_info[1:(num_peaks - 1), 3] = diff(peak_info[, 1])
  peak_info = peak_info[peak_info[, 3] > p$period_min, , drop = FALSE]
  peak_info = peak_info[peak_info[, 3] < p$period_max, , drop = FALSE]
  if (length(peak_info) == 0 || all(is.na(peak_info))) return(none)
  # similarity
  num_peaks = nrow(peak_info)
  if (num_peaks <= 2) return(none)
  peak_info[1:(num_peaks - 2), 4] = -abs(diff(peak_info[, 2], 2))
  peak_info = peak_info[peak_info[, 4] > p$sim_thres, , drop = FALSE]
  peak_info = peak_info[!is.na(peak_info[, 1]), , drop = FALSE]
  # continuity: the variance of the signal between consecutive peaks must
  # exceed var_thres in at least cont_win_size of the last cont_thres
  # intervals
  if (nrow(peak_info) > 5) {
    end_for = nrow(peak_info) - 1
    if (p$cont_thres <= end_for) {
      for (i in p$cont_thres:end_for) {
        v_count = 0
        for (x in 1:p$cont_thres) {
          seg = acc[peak_info[i - x + 1, 1]:peak_info[i - x + 2, 1]]
          if (stats::var(seg) > p$var_thres) v_count = v_count + 1
        }
        peak_info[i, 5] = if (v_count >= p$cont_win_size) 1 else 0
      }
    }
  }
  loc = peak_info[which(peak_info[, 5] == 1), 1]
  as.integer(loc[!is.na(loc)])
}

.verisense_core = function(data, sf, params) {
  d = .resample_acc(data, sf, params$fs)
  acc = sqrt(d$x^2 + d$y^2 + d$z^2)
  loc = .verisense_peaks(acc, params)
  if (!length(loc)) return(NULL)
  data.frame(time = d$time[loc], magnitude = acc[loc])
}

.verisense_defaults = function(k, period_min, period_max, sim_thres,
                               cont_win_size, cont_thres, var_thres,
                               mag_thres) {
  list(k = k, period_min = period_min, period_max = period_max,
       sim_thres = sim_thres, cont_win_size = cont_win_size,
       cont_thres = cont_thres, var_thres = var_thres, mag_thres = mag_thres,
       sd_thres = 0.025, fs = 15)
}

.register_builtin_verisense = function() {
  lic = "MIT (Copyright (c) 2020 Shimmer); ported to R"
  register_step_method(
    "verisense_revised", .verisense_core, version = "1.0.0",
    sf = 15, min_sf = 15, locations = "wrist",
    defaults = .verisense_defaults(k = 4, period_min = 4, period_max = 20,
                                   sim_thres = -1, cont_win_size = 4,
                                   cont_thres = 4, var_thres = 0.01,
                                   mag_thres = 1.25),
    citation = paste(
      "Maylor BD, Edwardson CL, Dempsey PC, et al. (2022). Stepping towards",
      "more intuitive physical activity metrics with wrist-worn",
      "accelerometry: validity of an open-source step-count algorithm.",
      "Sensors 22(24):9984. doi:10.3390/s22249984"),
    license = lic,
    description = paste(
      "Verisense peak detection (Gu et al. 2017) with the revised",
      "parameters recommended for GGIR (wrist)."))
  register_step_method(
    "verisense_original", .verisense_core, version = "1.0.0",
    sf = 15, min_sf = 15, locations = "wrist",
    defaults = .verisense_defaults(k = 3, period_min = 5, period_max = 15,
                                   sim_thres = -0.5, cont_win_size = 4,
                                   cont_thres = 4, var_thres = 0.001,
                                   mag_thres = 1.2),
    citation = paste(
      "Rowlands AV, Maylor BD, Dawkins NP, et al. (2022). Stepping up with",
      "GGIR: validity of step cadence derived from wrist-worn research-grade",
      "accelerometers using the verisense step count algorithm. J Sports Sci",
      "40(19):2182-2190. doi:10.1080/02640414.2022.2147134"),
    license = lic,
    description = paste(
      "Verisense peak detection (Gu et al. 2017) with the original",
      "parameters (wrist)."))
}
