#' Smooth a signal using moving average
#' @export
smooth_signal <- function(y, window = 5) {
  filt <- rep(1 / window, window)
  y_smooth <- stats::filter(y, filt, sides = 2)
  if (any(is.na(y_smooth))) y_smooth <- zoo::na.approx(y_smooth, na.rm = FALSE)
  as.numeric(y_smooth)
}

#' Filter extrema by prominence
#' @export
filter_prominence <- function(x, y, min_prominence = 0.1) {
  keep <- abs(y - mean(y, na.rm = TRUE)) >= min_prominence
  data.frame(x = x[keep], y = y[keep])
}

#' Filter extrema by noise threshold
#' @export
filter_noise <- function(x, y, threshold = 0.05) {
  keep <- abs(y) >= threshold
  data.frame(x = x[keep], y = y[keep])
}
