#' Plot signal with detected extrema
#' @export
plot_extrema <- function(y, extrema, x = seq_along(y), main = "Signal with Extrema") {
  plot(x, y, type = "l", main = main)
  if (!is.null(extrema$peaks)) points(extrema$peaks$x, extrema$peaks$y, col = "red", pch = 19)
  if (!is.null(extrema$troughs)) points(extrema$troughs$x, extrema$troughs$y, col = "blue", pch = 19)
  legend("topright", legend = c("Peaks", "Troughs"), col = c("red", "blue"), pch = 19)
}
