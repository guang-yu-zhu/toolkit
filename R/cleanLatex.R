#' Remove LaTeX Auxiliary Files
#'
#' Deletes the auxiliary files that LaTeX leaves behind, such as `.log`, `.aux`,
#' `.nav` and `.toc`.
#'
#' @details
#' A file is only deleted if the folder also holds a `.tex`, `.ltx`, `.Rnw` or
#' `.Rtex` file with the same name: `lecture1.log` is deleted when there is a
#' `lecture1.tex`, while `server.log` is left alone. The files are deleted
#' without asking.
#'
#' @param folder The directory to clean. Defaults to the current working directory.
#' @param verbose Logical; if `TRUE`, prints the names of files that are deleted. Default is `FALSE`.
#'
#' @return Invisibly, `TRUE` if files were deleted and `FALSE` otherwise.
#'
#' @examples
#' \dontrun{
#' # Clean the current working directory
#' cleanLatex()
#'
#' # Clean a specific directory
#' cleanLatex("/path/to/latex/files", verbose = TRUE)
#' }
#' @export
#' @md
cleanLatex <- function(folder = getwd(), verbose = FALSE) {
  # Beamer writes both name.vrb and name.1.vrb
  aux <- "(-tikzDictionary|(\\.[0-9]+)?\\.vrb|\\.(log|nav|snm|toc|synctex\\.gz|aux|out|bbl))$"

  files <- list.files(folder)
  sources <- grep("\\.(tex|ltx|rnw|rtex)$", files, ignore.case = TRUE, value = TRUE)
  files_to_remove <- files[grepl(aux, files) &
                             sub(aux, "", files) %in% tools::file_path_sans_ext(sources)]

  if (length(files_to_remove) == 0) {
    if (verbose) cat("No auxiliary files found in", folder, "\n")
    return(invisible(FALSE))
  }

  file.remove(file.path(folder, files_to_remove))
  if (verbose) cat("Deleted files:\n", paste0("  ", files_to_remove, "\n"), sep = "")
  invisible(TRUE)
}
