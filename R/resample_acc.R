# Linear resampling of raw samples to the rate a method was designed for.
# data: data.frame with time (Unix seconds), x, y, z (and possibly other
# numeric channels) sampled at sf; returns the same columns at target_sf,
# from the first sample onwards (as GGIR does before calling an external
# function). No resampling when the rates already match.
.resample_acc = function(data, sf, target_sf, channels = c("x", "y", "z")) {
  if (isTRUE(all.equal(sf, target_sf)) || nrow(data) < 2) return(data)
  t_new = seq(data$time[1], data$time[nrow(data)], by = 1 / target_sf)
  out = data.frame(time = t_new)
  for (ch in intersect(channels, names(data))) {
    out[[ch]] = stats::approx(data$time, data[[ch]], xout = t_new,
                              ties = "ordered")$y
  }
  out
}
