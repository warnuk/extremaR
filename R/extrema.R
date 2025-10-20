#' Find extrema (peaks and/or troughs) in a 1D dataset
#'
#' @param y Numeric vector of values.
#' @param x Optional vector of coordinates (defaults to 1:length(y)).
#' @param type Character: "both", "peak", or "trough". Default is "both".
#' @param smooth_window Optional integer window size for moving-average smoothing.
#' @param threshold Optional numeric cutoff for values (min for peaks, max for troughs).
#' @param min_prominence Optional minimum prominence to retain extrema.
#' @param min_distance Optional minimum spacing (in x-units) between extrema.
#' @return A list with elements `$peaks` and `$troughs` (each a data.frame with x and y).
#' @export
find_extrema <- function(y,
                         x = seq_along(y),
                         type = c("both", "peak", "trough"),
                         smooth_window = NULL,
                         threshold = NULL,
                         min_prominence = NULL,
                         min_distance = NULL) {

  type <- match.arg(type)

  result <- list(peaks = NULL, troughs = NULL)

  if (type %in% c("both", "peak")) {
    result$peaks <- find_extrema_single(y, x,
                                        type = "peak",
                                        smooth_window = smooth_window,
                                        threshold = threshold,
                                        min_prominence = min_prominence,
                                        min_distance = min_distance)
  }

  if (type %in% c("both", "trough")) {
    result$troughs <- find_extrema_single(y, x,
                                          type = "trough",
                                          smooth_window = smooth_window,
                                          threshold = threshold,
                                          min_prominence = min_prominence,
                                          min_distance = min_distance)
  }

  result
}

# Helper function: original fully-featured single-type extrema finder
find_extrema_single <- function(y, x, type = c("peak", "trough"),
                                smooth_window = NULL,
                                threshold = NULL,
                                min_prominence = NULL,
                                min_distance = NULL) {
  type <- match.arg(type)

  # 1. Smoothing
  if (!is.null(smooth_window) && smooth_window > 1) {
    filt <- rep(1 / smooth_window, smooth_window)
    y <- as.numeric(stats::filter(y, filt, sides = 2, circular = FALSE))
  }

  # 2. Find extrema via 2nd derivative sign change
  if (type == "peak") {
    idx <- which(diff(sign(diff(y))) == -2) + 1
  } else {
    idx <- which(diff(sign(diff(y))) == 2) + 1
  }

  ex_x <- x[idx]
  ex_y <- y[idx]
  if (length(ex_x) == 0) return(data.frame(x = numeric(0), y = numeric(0)))

  # 3. Threshold
  if (!is.null(threshold)) {
    if (type == "peak") keep <- ex_y >= threshold else keep <- ex_y <= threshold
    ex_x <- ex_x[keep]
    ex_y <- ex_y[keep]
  }

  # 4. Prominence
  if (!is.null(min_prominence) && min_prominence > 0 && length(ex_x) > 1) {
    keep <- logical(length(ex_x))
    for (i in seq_along(ex_x)) {
      left_val <- if (i == 1) if (type=="peak") min(y) else max(y) else if (type=="peak") min(y[1:idx[i]], na.rm=TRUE) else max(y[1:idx[i]], na.rm=TRUE)
      right_val <- if (i == length(idx)) if (type=="peak") min(y) else max(y) else if (type=="peak") min(y[idx[i]:length(y)], na.rm=TRUE) else max(y[idx[i]:length(y)], na.rm=TRUE)
      if (type=="peak") {
        prominence <- ex_y[i] - max(left_val, right_val)
      } else {
        prominence <- min(left_val, right_val) - ex_y[i]
      }
      keep[i] <- prominence >= min_prominence
    }
    ex_x <- ex_x[keep]
    ex_y <- ex_y[keep]
  }

  # 5. Minimum distance
  if (!is.null(min_distance) && length(ex_x) > 1) {
    order_idx <- if (type=="peak") order(-ex_y) else order(ex_y)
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
