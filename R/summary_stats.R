summary_stats <- function(x, remove_missing = TRUE) {
  if (!is.numeric(x)) stop("x must be numeric")
  if (remove_missing) x <- x[!is.na(x)]
  if (length(x) == 0) stop("No observations remaining")

  list(
    n = length(x),
    mean = mean(x),
    variance = var(x)
  )
}
