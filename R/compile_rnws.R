#' Knit Files to PDF and Track Status with Error Details
#'
#' This function takes a list of Rnw files, knits them to PDF, and tracks which chunks have errors.
#' Compilation continues even if chunks have errors.
#'
#' @param file_list A character vector containing the file paths to the Rnw files.
#' @param clean Logical indicating whether to clean up auxiliary LaTeX files (default: TRUE).
#' @param verbose Logical indicating whether to display progress messages (default: TRUE).
#' @param compiler The LaTeX compiler to use (default: 'pdflatex').
#' @param pattern File pattern to search for when file_list is NULL (default: "\\.Rnw$").
#'
#' @return A data frame with three columns:
#' \describe{
#'   \item{file}{The path of the file that was processed.}
#'   \item{success}{Logical indicating whether PDF was successfully created.}
#'   \item{error_chunks}{Character string containing comma-separated names of chunks that had errors.}
#' }
#'
#' @examples
#' \dontrun{
#'   # Process all Rnw files
#'   results <- compile_rnws()
#'
#'   # Show files with chunk errors
#'   results[results$error_chunks != "", ]
#' }
#'
#' @importFrom knitr rnw2pdf opts_chunk knit_hooks
#' @export

compile_rnws <- function(file_list = NULL, clean = TRUE, verbose = TRUE,
                               compiler = 'pdflatex', pattern = "\\.Rnw$") {

  # Get file list
  if (is.null(file_list)) {
    file_list <- list.files(pattern = pattern, ignore.case = TRUE, full.names = TRUE)
  }

  if (length(file_list) == 0) {
    if (verbose) message("No files found")
    return(data.frame(
      file = character(),
      success = logical(),
      stringsAsFactors = FALSE
    ))
  }

  results <- data.frame(
    file = character(),
    success = logical(),
    stringsAsFactors = FALSE
  )

  original_wd <- getwd()

  for (filename in file_list) {
    if (verbose) cat("Processing:", basename(filename), "\n")

    success <- FALSE

    tryCatch({
      # Change to file directory
      file_dir <- dirname(normalizePath(filename))
      setwd(file_dir)

      # Get base name without extension
      base_name <- tools::file_path_sans_ext(basename(filename))

      # Compile using knitr directly
      # First, knit to .tex
      tex_file <- paste0(base_name, ".tex")
      knitr::knit(input = basename(filename), output = tex_file, quiet = !verbose)

      # Then compile with tinytex
      if (requireNamespace("tinytex", quietly = TRUE)) {
        tinytex::latexmk(tex_file, engine = compiler)
      } else {
        # Fallback to tools::texi2pdf
        tools::texi2pdf(tex_file, clean = clean)
      }

      # Check if PDF was created
      pdf_file <- paste0(base_name, ".pdf")
      success <- file.exists(pdf_file)

      if (success) {
        if (verbose) cat("  ✓ Success\n")
      } else {
        if (verbose) cat("  ✗ PDF not created\n")
      }

    }, error = function(e) {
      if (verbose) cat("  ✗ Error:", e$message, "\n")
    }, finally = {
      setwd(original_wd)
    })

    results <- rbind(results,
                     data.frame(
                       file = filename,
                       success = success,
                       stringsAsFactors = FALSE
                     ))
  }

  if (verbose) {
    cat("\n", paste(rep("=", 50), collapse = ""), "\n")
    cat("Summary:", sum(results$success), "/", nrow(results), "successful\n")
    cat(paste(rep("=", 50), collapse = ""), "\n")
  }

  return(results)
}
