#' Compare two LC-MS groups by fold change
#'
#' Compares two cleaned LC-MS datasets and returns mean intensities,
#' fold change, and log2 fold change.
#'
#' @param group1 Object of class `"LCMSData"`.
#' @param group2 Object of class `"LCMSData"`.
#' @param pseudocount Non-negative numeric scalar added to both means.
#'
#' @return A list with:
#' \itemize{
#'   \item `mean1`
#'   \item `mean2`
#'   \item `fold_change`
#'   \item `log2_fold_change`
#' }
#'
#' @examples
#' g1 <- clean_lcms(c(1200, 1500, 1800))
#' g2 <- clean_lcms(c(1000, 1100, 1200))
#' compare_lcms_fold_change(g1, g2)
#'
#' @export
compare_lcms_fold_change <- function(group1, group2, pseudocount = 0) {
  stopifnot(inherits(group1, "LCMSData"))
  stopifnot(inherits(group2, "LCMSData"))
  stopifnot(is.numeric(pseudocount), length(pseudocount) == 1, !is.na(pseudocount), pseudocount >= 0)

  result <- tryCatch({
    mean1 <- group1$mean + pseudocount
    mean2 <- group2$mean + pseudocount

    stopifnot(mean2 != 0)

    fc <- mean1 / mean2

    result <- list(
      mean1 = group1$mean,
      mean2 = group2$mean,
      fold_change = fc,
      log2_fold_change = log2(fc)
    )

    attr(result, "min_intensity_group1") <- attr(group1, "min_intensity")
    attr(result, "min_intensity_group2") <- attr(group2, "min_intensity")
    attr(result, "pseudocount") <- pseudocount

    result
  }, error = function(e) {
    stop("Fold change calculation failed: ", e$message)
  })

  result
}
