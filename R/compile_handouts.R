#' Create and Compile Handouts from a List of TeX Files
#'
#' @description This function processes a list of LaTeX files made by [compile_rnws()] and
#' makes a PDF for printing, `handout_*.pdf`, with several slides on each page. The PDF
#' files are put in their own folder, `2handout`. Every slide is shown once, with all its
#' items. Intermediate files are removed. Failed compilations always keep the TeX file for debugging.
#'
#' @param file_list A character vector of TeX filenames to be processed and compiled.
#' @param per_page Number of slides on each A4 page: 1, 2 (default), 3, 4, 6, 8, or 9.
#' @param template_path Path to a template LaTeX file, or NULL (default) for no template.
#'   The template decides the layout, so `per_page` is then not used.
#' @param output_dir Folder for the PDF files (default: '2handout'). It is created if it
#'   does not exist.
#' @param remove Logical; remove intermediate TeX files after successful PDF compilation (default: TRUE).
#' @param keep_log Logical; keep compilation log files (default: FALSE).
#'
#' @return Invisibly returns a data frame with compilation status for each file.
#' 
#' @details Without a template, the function compiles a small file that turns on the
#' handout mode of beamer, sets the layout of the page, and reads the slides. The slides
#' need no special code. With a template, the word 'filename' in it is replaced by the
#' name of the file.
#'
#' TeX files are kept if: compilation fails, no PDF is created, or remove=FALSE.
#' 
#' @examples
#' \dontrun{
#'   tex_files <- c("lecture1.tex", "lecture2.tex")
#'   results <- compile_handouts(tex_files)
#'   compile_handouts("lecture1.tex", per_page = 6)
#' }
#'
#' @seealso [compile_rnws()], [compile_notes()]
#' @importFrom stringr str_replace
#' @importFrom tinytex latexmk
#' @importFrom readr read_file write_file
#' @export
compile_handouts <- function(file_list, 
                             per_page = 2,
                             template_path = NULL,
                             output_dir = '2handout',
                             remove = TRUE,
                             keep_log = FALSE) {
  
  # Input validation
  if (missing(file_list) || length(file_list) == 0) {
    stop("file_list must be provided and non-empty")
  }
  
  if (length(per_page) != 1 || !per_page %in% c(1, 2, 3, 4, 6, 8, 9)) {
    stop("per_page must be 1, 2, 3, 4, 6, 8, or 9")
  }
  if (!is.null(template_path) && !file.exists(template_path)) {
    stop("Template file not found: ", template_path)
  }
  
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  
  # Initialize results
  results <- data.frame(
    filename = character(),
    handout = character(),
    success = logical(),
    pdf = logical(),
    tex_kept = logical(),
    error = character(),
    stringsAsFactors = FALSE
  )
  
  template <- if (is.null(template_path)) {
    paste(handout_wrapper(per_page), collapse = "\n")
  } else {
    readr::read_file(template_path)
  }
  
  cat("Compiling", length(file_list), "files...\n")
  
  for (filename in file_list) {
    handout <- paste0("handout_", basename(filename))
    tex_kept <- FALSE
    error_msg <- NA
    
    cat("\nProcessing:", filename, "\n")
    
    if (!file.exists(filename)) {
      warning("File not found: ", filename)
      results <- rbind(results, data.frame(
        filename = filename, handout = handout, success = FALSE,
        pdf = FALSE, tex_kept = FALSE, error = "File not found"
      ))
      next
    }
    
    tryCatch({
      # Create handout
      content <- stringr::str_replace(template, 'filename', gsub('\\', '/', filename, fixed = TRUE))
      readr::write_file(content, handout)
      
      # Compile
      tinytex::latexmk(handout, clean = TRUE, emulation = TRUE)
      
      # Check PDF
      pdf_file <- sub("\\.tex$", ".pdf", handout)
      pdf_exists <- file.exists(pdf_file)
      
      if (pdf_exists) {
        # Move the PDF to its folder
        pdf_path <- file.path(output_dir, pdf_file)
        if (normalizePath(output_dir) != normalizePath(getwd())) {
          if (!file.copy(pdf_file, pdf_path, overwrite = TRUE)) {
            stop("Cannot write ", pdf_path)
          }
          file.remove(pdf_file)
        }
        cat("  \u2713", pdf_path, "\n")
        if (remove) {
          file.remove(handout)
          cat("  \u2713 TeX removed\n")
        } else {
          tex_kept <- TRUE
          cat("  \u2713 TeX kept (remove=FALSE)\n")
        }
        
        # Clean logs if not keeping
        if (!keep_log) {
          aux_pattern <- paste0("^", sub("\\.tex$", "", handout), "\\.")
          aux_files <- list.files(pattern = aux_pattern, full.names = TRUE)
          log_files <- aux_files[grepl("\\.(log|aux|out|toc)$", aux_files)]
          if (length(log_files) > 0) file.remove(log_files)
        }
      } else {
        warning("No PDF created for: ", filename)
        tex_kept <- TRUE
        error_msg <- "No PDF generated"
        cat("  \u26a0 No PDF, keeping TeX\n")
      }
      
      results <- rbind(results, data.frame(
        filename = filename, handout = handout, success = TRUE,
        pdf = pdf_exists, tex_kept = tex_kept, error = error_msg
      ))
      
    }, error = function(e) {
      error_msg <- conditionMessage(e)
      cat("  \u2717 Error:", error_msg, "\n")
      cat("  \u2713 TeX kept for debugging\n")
      
      # "<<-": this handler runs in its own function scope
      results <<- rbind(results, data.frame(
        filename = filename, handout = handout, success = FALSE,
        pdf = FALSE, tex_kept = file.exists(handout), error = error_msg
      ))
    })
  }
  
  # Summary
  cat("\n", "========================", "\nSummary:\n", sep="")
  cat("Success:", sum(results$pdf), "/", nrow(results), "\n")
  cat("TeX kept:", sum(results$tex_kept), "\n")
  
  if (any(!results$success)) {
    cat("\nFailed:\n")
    failed <- results[!results$success, ]
    for (i in seq_len(nrow(failed))) {
      cat("  -", failed$filename[i], ":", failed$error[i], "\n")
    }
  }
  
  invisible(results)
}

# TeX code that prints the slides in "filename" with several slides on each A4 page.
# The slides fill the page row by row.
handout_wrapper <- function(per_page) {
  rows <- c("1" = 1, "2" = 2, "3" = 3, "4" = 2, "6" = 3, "8" = 4, "9" = 3)[[
    as.character(per_page)]]
  cols <- per_page / rows
  page <- if (rows > cols) c(210, 297) else c(297, 210)  # portrait or landscape, in mm
  cell <- page / c(cols, rows)
  k <- seq_len(per_page)
  x <- ((k - 1) %% cols + 0.5) * cell[1]
  y <- page[2] - ((k - 1) %/% cols + 0.5) * cell[2]
  gap <- if (per_page <= 2) 0 else 3
  c("\\AddToHook{class/beamer/after}{%",
    beamer_mode("handout"),
    "\\RequirePackage{pgfpages}%",
    sprintf("\\pgfpagesphysicalpageoptions{logical pages=%d,physical width=%gmm,physical height=%gmm}%%",
            as.integer(per_page), page[1], page[2]),
    sprintf(paste0("\\pgfpageslogicalpageoptions{%d}{resized width=%.2fmm,resized height=%.2fmm,",
                   "border shrink=%gmm,center=\\pgfpoint{%.2fmm}{%.2fmm}}%%"),
            k, cell[1], cell[2], gap, x, y),
    "}",
    "\\input{filename}")
}

# TeX code that sets the mode of beamer, "beamer" or "handout". The class option
# "handout" only sets \beamer@currentmode, so it is set again after the class is read.
beamer_mode <- function(mode) {
  sprintf("\\expandafter\\gdef\\csname beamer@currentmode\\endcsname{%s}%%", mode)
}
