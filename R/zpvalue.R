#' Format p-value for Display
#'
#' @description This function formats a p-value for display, rounding it to three decimal places. If the p-value is smaller than 0.001, it returns '<0.001'.
#'
#' @param x A numeric vector of p-values.
#'
#' @return A character string. If `x > 0.001`, it returns the p-value rounded to three decimal places. If `x <= 0.001`, it returns '<0.001'. Missing values stay `NA`.
#'
#' @examples
#' # Example usage of the function:
#' zpvalue(0.005)
#' zpvalue(0.0005)
#' zpvalue(c(0.2, 0.0001, NA))
#'
#' @export
zpvalue <- function(x) {
  res <- ifelse(x > 0.001, sprintf("%.3f", x), '<0.001')
  return(as.character(res))
}
