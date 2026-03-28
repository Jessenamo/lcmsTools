#' Clean LC-MS intensity values
#'
#' Removes invalid LC-MS intensity values such as `NA` and `Inf`,
#' optionally removes nonpositive values, and keeps only values at or
#' above a minimum intensity threshold.
#'
#' @param x Numeric vector of LC-MS intensity values.
#' @param min_intensity Numeric scalar. Minimum allowed intensity.
#' @param remove_nonpositive Logical scalar. If `TRUE`, values less than
#'   or equal to zero are removed.
#'
#' @return An object of class `"LCMSData"` containing:
#' \itemize{
#'   \item `data`: cleaned intensity values
#'   \item `mean`: mean of cleaned values
#'   \item `n_kept`: number of retained values
#' }
#'
#' @examples
#' clean_lcms(c(NA, 0, 500, 1200, 2500, Inf))
#'
#' @export
clean_lcms <- function(x, min_intensity = 1000, remove_nonpositive = TRUE) {
  stopifnot(is.numeric(x))
  stopifnot(is.numeric(min_intensity), length(min_intensity) == 1, !is.na(min_intensity))
  stopifnot(is.logical(remove_nonpositive), length(remove_nonpositive) == 1, !is.na(remove_nonpositive))

  x <- x[is.finite(x)]

  if (remove_nonpositive) {
    x <- x[x > 0]
  }

  x <- x[x >= min_intensity]

  stopifnot(length(x) > 0)

  result <- list(
    data = x,
    mean = mean(x),
    n_kept = length(x)
  )

  attr(result, "min_intensity") <- min_intensity
  attr(result, "remove_nonpositive") <- remove_nonpositive
  class(result) <- "LCMSData"

  result
}
