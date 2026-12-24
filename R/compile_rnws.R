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
#'   \item{error_chunks}{Character string containing comma-separated names of chunks that had errors
#'     (empty if none). Chunks restored from the knitr cache are not re-evaluated, so
#'     their errors are not reported again.}
#' }
#'
#' @details Each file is knitted in a new R session, as RStudio does with its
#' Compile PDF button. Objects and knitr settings of the current session, and
#' those of the other files, do not affect the result. If a file does not
#' compile, the PDF of an earlier run is kept.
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
      error_chunks = character(),
      stringsAsFactors = FALSE
    ))
  }

  results <- data.frame(
    file = character(),
    success = logical(),
    error_chunks = character(),
    stringsAsFactors = FALSE
  )

  original_wd <- getwd()
  on.exit(setwd(original_wd), add = TRUE)

  for (filename in file_list) {
    if (verbose) cat("Processing:", basename(filename), "\n")

    success <- FALSE
    error_chunks <- ""
    pdf_file <- old_pdf <- NULL

    tryCatch({
      # Change to file directory
      file_dir <- dirname(normalizePath(filename))
      setwd(file_dir)

      # Get base name without extension
      base_name <- tools::file_path_sans_ext(basename(filename))

      # Set aside any PDF left over from an earlier run, so that it cannot be
      # mistaken for the result of this one
      pdf_file <- file.path(file_dir, paste0(base_name, ".pdf"))
      if (file.exists(pdf_file)) {
        old_pdf <- paste0(pdf_file, ".old")
        file.rename(pdf_file, old_pdf)
      }

      # Compile using knitr directly
      # First, knit to .tex
      tex_file <- paste0(base_name, ".tex")
      knitted <- knit_new_session(basename(filename), tex_file, quiet = !verbose)
      error_chunks <- paste(knit_error_chunks(knitted$errors), collapse = ", ")
      if (!is.null(knitted$stop)) stop(knitted$stop, call. = FALSE)

      # Then compile with tinytex
      if (requireNamespace("tinytex", quietly = TRUE)) {
        tinytex::latexmk(tex_file, engine = compiler, clean = clean)
      } else {
        # Fallback to tools::texi2pdf
        tools::texi2pdf(tex_file, clean = clean)
      }

      # Check if PDF was created
      success <- file.exists(pdf_file)

      if (success) {
        if (verbose) cat("  \u2713 Success\n")
      } else {
        if (verbose) cat("  \u2717 PDF not created\n")
      }

    }, error = function(e) {
      if (verbose) cat("  \u2717 Error:", e$message, "\n")
    }, finally = {
      if (!is.null(old_pdf)) {
        if (file.exists(pdf_file)) {
          file.remove(old_pdf)
        } else {
          file.rename(old_pdf, pdf_file)
          if (verbose) cat("  The PDF of the earlier run is kept\n")
        }
      }
      setwd(original_wd)
    })

    if (verbose && nzchar(error_chunks)) {
      cat("  Chunks with errors:", error_chunks, "\n")
    }

    results <- rbind(results,
                     data.frame(
                       file = filename,
                       success = success,
                       error_chunks = error_chunks,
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

# Knit a file in a new R session. There, knitr has no hooks or options left over
# from earlier work: with hooks already set, knit() skips its LaTeX formatting and
# writes plain code into the .tex file. The global environment is empty as well, so
# knitr can cache objects that a chunk reads with load().
# Returns the errors of the chunks, from the internal log of knitr, and the message
# of an error that stopped knit() itself.
knit_new_session <- function(input, output, quiet) {
  run <- function(input, output, quiet, lib) {
    .libPaths(lib)
    stopped <- tryCatch({
      knitr::knit(input, output, quiet = quiet, envir = globalenv())
      NULL
    }, error = conditionMessage)
    errors <- tryCatch(
      utils::getFromNamespace("knit_log", "knitr")$get("error"),
      error = function(e) NULL
    )
    list(errors = as.character(errors), stop = stopped)
  }
  environment(run) <- globalenv()  # do not send this package to the new session
  show <- if (quiet) FALSE else ""
  xfun::Rscript_call(run, list(input, output, quiet, .libPaths()),
                     stdout = show, stderr = show,
                     fail = paste("The R session that knitted", input, "stopped"))
}

# Labels of the chunks with errors, taken from the messages in the log of knitr
knit_error_chunks <- function(errors) {
  unique(sub("(?s)^Chunk (.*?):\n.*$", "\\1", as.character(errors), perl = TRUE))
}
