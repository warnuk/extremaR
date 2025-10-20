#' Find extrema (peaks or troughs) in a 1D dataset
#'
#' @param y Numeric vector of values.
#' @param x Optional vector of coordinates (defaults to 1:length(y)).
#' @param type Either "peak" or "trough".
#' @param smooth_window Optional integer window size for moving-average smoothing.
#' @param threshold Optional numeric cutoff for values (min for peaks, max for troughs).
#' @param min_prominence Optional minimum prominence to retain extrema.
#' @param min_distance Optional minimum spacing (in x-units) between extrema.
#' @return A data.frame with columns `x` and `y` giving extrema positions and values.
#' @export
find_extrema <- function(y,
                         x = seq_along(y),
                         type = c("peak", "trough"),
                         smooth_window = NULL,
                         threshold = NULL,
                         min_prominence = NULL,
                         min_distance = NULL) {
  
  type <- match.arg(type)
  
  # --- 1. Optional smoothing ---
  if (!is.null(smooth_window) && smooth_window > 1) {
    filt <- rep(1 / smooth_window, smooth_window)
    y <- as.numeric(stats::filter(y, filt, sides = 2, circular = FALSE))
  }
  
  # --- 2. Find extrema via sign change in 2nd derivative ---
  if (type == "peak") {
    idx <- which(diff(sign(diff(y))) == -2) + 1
  } else {
    idx <- which(diff(sign(diff(y))) == 2) + 1
  }
  ex_x <- x[idx]
  ex_y <- y[idx]
  
  if (length(ex_x) == 0) return(data.frame(x = numeric(0), y = numeric(0)))
  
  # --- 3. Apply threshold ---
  if (!is.null(threshold)) {
    if (type == "peak") {
      keep <- ex_y >= threshold
    } else {
      keep <- ex_y <= threshold
    }
    ex_x <- ex_x[keep]
    ex_y <- ex_y[keep]
  }
  
  # --- 4. Apply prominence filtering ---
  if (!is.null(min_prominence) && min_prominence > 0 && length(ex_x) > 1) {
    keep <- logical(length(ex_x))
    for (i in seq_along(ex_x)) {
      left_min <- if (i == 1) min(y) else min(y[1:idx[i]], na.rm = TRUE)
      right_min <- if (i == length(idx)) min(y) else min(y[idx[i]:length(y)], na.rm = TRUE)
      if (type == "peak") {
        prominence <- ex_y[i] - max(left_min, right_min)
        keep[i] <- prominence >= min_prominence
      } else {
        left_max <- if (i == 1) max(y) else max(y[1:idx[i]], na.rm = TRUE)
        right_max <- if (i == length(idx)) max(y) else max(y[idx[i]:length(y)], na.rm = TRUE)
        prominence <- min(left_max, right_max) - ex_y[i]
        keep[i] <- prominence >= min_prominence
      }
    }
    ex_x <- ex_x[keep]
    ex_y <- ex_y[keep]
  }
  
  # --- 5. Apply minimum distance filtering ---
  if (!is.null(min_distance) && length(ex_x) > 1) {
    order_idx <- if (type == "peak") order(-ex_y) else order(ex_y)
    keep <- logical(length(ex_x))
    kept_x <- numeric(0)
    for (i in order_idx) {
      if (all(abs(ex_x[i] - kept_x) >= min_distance)) {
        keep[i] <- TRUE
        kept_x <- c(kept_x, ex_x[i])
      }
    }
    ex_x <- ex_x[keep]
    ex_y <- ex_y[keep]
  }
  
  data.frame(x = ex_x, y = ex_y)
}

#' Find peaks only
#' @export
find_peaks <- function(y, x = seq_along(y), ...) {
  find_extrema(y, x, type = "peak", ...)
}

#' Find troughs only
#' @export
find_troughs <- function(y, x = seq_along(y), ...) {
  find_extrema(y, x, type = "trough", ...)
}
