#' Export the R Code of Rnw Files
#'
#' Saves the R code of each Rnw file in its own `.R` file, in a subfolder. Chunks with
#' `purl = FALSE` are left out.
#'
#' @param file_list A character vector containing the file paths to the Rnw files. If NULL
#'   (default), all Rnw files in the current folder are used.
#' @param output_dir Folder for the R files (default: '3R-codes'). It is created if it does
#'   not exist. R files of an earlier run are replaced; other files are not changed.
#' @param documentation 0 (default) for the code only, or 1 to write the name of each chunk
#'   above its code. See [knitr::purl()].
#'
#' @return Invisibly returns the paths of the R files.
#'
#' @examples
#' \dontrun{
#'   purl_rnws()
#'   purl_rnws("lecture1.Rnw", output_dir = "R-Scripts")
#' }
#'
#' @seealso [compile_rnws()]
#' @export
purl_rnws <- function(file_list = NULL, output_dir = '3R-codes', documentation = 0) {
  if (is.null(file_list)) {
    file_list <- list.files(pattern = "\\.Rnw$", ignore.case = TRUE)
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  r_files <- file.path(output_dir,
                       paste0(tools::file_path_sans_ext(basename(file_list)), ".R"))
  for (i in seq_along(file_list)) {
    knitr::purl(file_list[i], r_files[i], documentation = documentation, quiet = TRUE)
  }
  cat("Exported", length(r_files), "files to", output_dir, "\n")
  invisible(r_files)
}
