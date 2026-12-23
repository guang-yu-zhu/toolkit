#' Capture output and copy to clipboard
#'
#' Copies the printed output of an R object to the clipboard.
#'
#' @param obj The R object whose output is to be copied.
#' @param file Optional. A file that the output is also written to. By default
#'   (`NULL`) no file is written.
#'
#' @return The captured lines, invisibly.
#'
#' @importFrom clipr write_clip
#' @importFrom utils capture.output
#'
#' @export
#' @md
clip <- function(obj, file = NULL) {
  output <- utils::capture.output(print(obj))
  if (!is.null(file)) writeLines(output, file)
  clipr::write_clip(output, object_type = "character", allow_non_interactive = TRUE)
  invisible(output)
}
