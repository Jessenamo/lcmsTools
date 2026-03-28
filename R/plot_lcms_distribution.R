#' Plot LC-MS intensity distribution
#'
#' Creates a histogram of cleaned LC-MS intensity values.
#'
#' @param x An object of class `"LCMSData"`.
#' @param breaks Number of histogram bins.
#' @param main Plot title.
#'
#' @return A histogram plot.
#'
#' @examples
#' x <- clean_lcms(c(1000, 1200, 1500, 2000, 2200))
#' plot_lcms_distribution(x)
#'
#' @importFrom graphics hist
#' @export
plot_lcms_distribution <- function(x, breaks = 10,
                                   main = "LC-MS intensity distribution") {
  stopifnot(inherits(x, "LCMSData"))

  hist(
    x$data,
    breaks = breaks,
    main = main,
    xlab = "Intensity",
    ylab = "Frequency"
  )
}
