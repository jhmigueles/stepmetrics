# Step Detection Threshold (SDT) method of Ducharme et al. (2021).
#
# Reimplemented from the publication and from the R implementation in
# package 'walking' (sdt_count_steps(), GPL >= 3): the vector magnitude is
# demeaned, band-pass filtered (Butterworth, 0.25-2.5 Hz, order 4, zero
# phase) and every local maximum above a threshold that depends on the wear
# location is a step.

.sdt_core = function(data, sf, params) {
  if (nrow(data) < 3) return(NULL)
  if (params$high_cut >= sf / 2) {
    stop("The sampling frequency (", sf, " Hz) is too low for a high cut-off of ",
         params$high_cut, " Hz.", call. = FALSE)
  }
  threshold = params$threshold
  if (is.null(threshold) || is.na(threshold)) {
    location = match.arg(params$location, c("wrist", "waist"))
    threshold = c(wrist = 0.0359, waist = 0.0267)[[location]]
  }
  vm = sqrt(data$x^2 + data$y^2 + data$z^2)
  f = .butter(params$order, c(params$low_cut, params$high_cut) / (sf / 2),
              type = "pass")
  filt = .filtfilt(f$b, f$a, vm - mean(vm))
  n = length(filt)
  i = 2:(n - 1)
  peak = i[filt[i] > filt[i - 1] & filt[i] > filt[i + 1] & filt[i] > threshold]
  if (!length(peak)) return(NULL)
  data.frame(time = data$time[peak], amplitude = filt[peak])
}

.register_builtin_sdt = function() {
  register_step_method(
    "sdt", .sdt_core, version = "1.0.0",
    sf = 30, min_sf = 10, locations = c("wrist", "waist"),
    defaults = list(location = "wrist", threshold = NA_real_, order = 4,
                    low_cut = 0.25, high_cut = 2.5),
    citation = paste(
      "Ducharme SW, Lim J, Busa MA, et al. (2021). A transparent method for",
      "step detection using an acceleration threshold. Journal for the",
      "Measurement of Physical Behaviour 4(4):311-320.",
      "doi:10.1123/jmpb.2021-0011"),
    license = "reimplemented from the publication",
    description = paste(
      "Peaks of the band-pass filtered vector magnitude above a",
      "location-specific threshold (wrist 0.0359 g, waist 0.0267 g)."))
}
