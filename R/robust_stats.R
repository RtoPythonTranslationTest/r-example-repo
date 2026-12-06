#' Robust location and spread summaries
#'
#' Returns a trimmed mean, the median absolute deviation (MAD) and the
#' interquartile range for a numeric vector.
#'
#' @param x Numeric vector.
#' @param trim Fraction (0 to 0.5) of observations trimmed from each end
#'   before computing the mean.
#' @param remove_missing Drop NA values before computing.
#' @return A named list with `trimmed_mean`, `mad`, and `iqr`.
robust_stats <- function(x, trim = 0.1, remove_missing = TRUE) {
  if (!is.numeric(x)) stop("x must be numeric")
  if (!is.numeric(trim) || length(trim) != 1 || is.na(trim) ||
      trim < 0 || trim > 0.5) {
    stop("trim must be a single number between 0 and 0.5")
  }
  if (remove_missing) x <- x[!is.na(x)]
  if (length(x) == 0) stop("No observations remaining")
  if (anyNA(x)) {
    return(list(trimmed_mean = NA_real_, mad = NA_real_, iqr = NA_real_))
  }

  list(
    trimmed_mean = mean(x, trim = trim),
    mad = mad(x),
    iqr = IQR(x)
  )
}
