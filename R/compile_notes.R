#' Compile the Speaker Notes of Beamer Slides
#'
#' Makes a PDF with the speaker notes (`\note{}`) of each file and puts it in its
#' own folder. The PDF of the slides is not changed.
#'
#' @param file_list A character vector of `.tex` files made by [compile_rnws()].
#'   The names of the `.Rnw` files work as well: the `.tex` file with the same name
#'   is used. No R code is run.
#' @param mode What the PDF shows: `1` for the notes only, for example to print
#'   them, or `2` for the slide on the left and its notes on the right, for a
#'   second screen.
#' @param handout Logical; use the handout mode of beamer, which shows each slide once
#'   with all its items. If FALSE, the items appear step by step, and the notes are
#'   repeated at each step. The default is FALSE for `mode = 2` and TRUE for
#'   `mode = 1`. The option `handout` in the `.tex` file is not used.
#' @param output_dir Folder for the PDF files (default: '0speaker_notes'). It is
#'   created if it does not exist.
#' @param remove Logical; remove the intermediate TeX file after a successful
#'   compilation (default: TRUE).
#' @param keep_log Logical; keep the log file next to the PDF (default: FALSE).
#'
#' @return Invisibly returns a data frame with one row for each file: `filename`,
#'   `pdf` (path of the notes, or NA), `success` and `error`.
#'
#' @details If a `.Rnw` file is newer than its `.tex` file, the notes may be out of
#' date. The function then says so, and still uses the `.tex` file. Run
#' [compile_rnws()] first to get the latest notes.
#'
#' The function compiles a small file that defines `\notesmode` and then
#' reads the slides. The preamble of the slides must react to `\notesmode`, for
#' example with
#' \preformatted{
#' \ifdefined\notesmode
#'   \usepackage{pgfpages}
#'   \ifnum\notesmode=1 \setbeameroption{show only notes}\fi
#'   \ifnum\notesmode=2 \setbeameroption{show notes on second screen=right}\fi
#' \fi
#' }
#'
#' For `lecture.tex` the result is `notes_lecture.pdf` with `mode = 1` and
#' `dual_lecture.pdf` with `mode = 2`. If a file fails, the PDF of an earlier run
#' is kept, and so are the TeX and log files.
#'
#' @examples
#' \dontrun{
#'   compile_rnws("lecture1.Rnw")             # makes lecture1.tex
#'   compile_notes("lecture1.tex")            # notes only
#'   compile_notes("lecture1.tex", mode = 2)  # slides and notes side by side
#'   compile_notes("lecture1.tex", mode = 2, handout = TRUE)  # without the steps
#' }
#'
#' @seealso [compile_rnws()], [compile_handouts()]
#' @importFrom tinytex latexmk
#' @export
compile_notes <- function(file_list,
                          mode = 1,
                          handout = mode == 1,
                          output_dir = '0speaker_notes',
                          remove = TRUE,
                          keep_log = FALSE) {

  # Input validation
  if (missing(file_list) || length(file_list) == 0) {
    stop("file_list must be provided and non-empty")
  }
  if (length(mode) != 1 || !mode %in% 1:2) {
    stop("mode must be 1 (notes only) or 2 (slides and notes)")
  }
  if (!isTRUE(handout) && !isFALSE(handout)) {
    stop("handout must be TRUE or FALSE")
  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  output_dir <- normalizePath(output_dir)
  original_wd <- getwd()
  on.exit(setwd(original_wd), add = TRUE)

  results <- data.frame(
    filename = file_list, pdf = NA_character_,
    success = FALSE, error = NA_character_, stringsAsFactors = FALSE
  )

  cat("Compiling the notes of", length(file_list), "files...\n")

  for (i in seq_along(file_list)) {
    filename <- file_list[i]
    cat("\nProcessing:", filename, "\n")

    tryCatch({
      if (!file.exists(filename)) stop("File not found")

      # Work in the folder of the file, so that its relative paths are correct
      setwd(dirname(filename))
      base_name <- tools::file_path_sans_ext(basename(filename))
      tex_file <- paste0(base_name, ".tex")
      if (!file.exists(tex_file)) {
        stop(tex_file, " not found. Run compile_rnws() first")
      }
      rnw_file <- list.files(pattern = "\\.rnw$", ignore.case = TRUE)
      rnw_file <- rnw_file[tools::file_path_sans_ext(rnw_file) == base_name]
      if (any(file.mtime(rnw_file) > file.mtime(tex_file))) {
        cat("  !", rnw_file[1], "is newer than", tex_file,
            "\n    Run compile_rnws() to update the notes\n")
      }
      if (!has_notes(tex_file)) stop("The file has no \\note{}")

      # Compile
      name <- paste0(if (mode == 1) "notes_" else "dual_", base_name)
      out_files <- paste0(name, c(".tex", ".pdf", ".log"))
      writeLines(notes_wrapper(tex_file, mode, handout), out_files[1])
      # mode 2 needs several runs for the outline and the page numbers
      tinytex::latexmk(out_files[1], clean = TRUE, emulation = TRUE,
                       min_times = if (mode == 1) 1 else 3)
      if (!file.exists(out_files[2])) stop("No PDF generated")

      # Move the PDF, and remove what is not needed
      pdf_file <- file.path(output_dir, out_files[2])
      if (!file.copy(out_files[2], pdf_file, overwrite = TRUE)) {
        stop("Cannot write ", pdf_file)
      }
      file.remove(out_files[2])
      if (keep_log && file.exists(out_files[3])) {
        file.copy(out_files[3], output_dir, overwrite = TRUE)
      }
      unlink(out_files[3])
      if (remove) file.remove(out_files[1])

      results$pdf[i] <- pdf_file
      results$success[i] <- TRUE
      cat("  \u2713", file.path(basename(output_dir), out_files[2]), "\n")
    }, error = function(e) {
      # "<<-": this handler runs in its own function scope
      results$error[i] <<- conditionMessage(e)
      cat("  \u2717 Error:", conditionMessage(e), "\n")
    }, finally = setwd(original_wd))
  }

  cat("\nSummary:", sum(results$success), "/", nrow(results), "successful\n")
  invisible(results)
}

# TeX code that reads the slides with \notesmode defined. With "show only notes",
# beamer writes no .aux file. LaTeX then never knows which page is the last one and
# adds a "Temporary page!" for the code in this hook, so the hook is emptied.
notes_wrapper <- function(tex_file, mode, handout) {
  c(sprintf("\\def\\notesmode{%d}", as.integer(mode)),
    if (mode == 1) paste0("\\ifdefined\\RemoveFromHook\\AddToHook{enddocument}[toolkit]",
                          "{\\RemoveFromHook{shipout/lastpage}[*]}\\fi"),
    "\\AddToHook{class/beamer/after}{%",
    beamer_mode(if (handout) "handout" else "beamer"),
    "}",
    sprintf("\\input{%s}", tex_file))
}

# Does a TeX file have a \note, not counting comments and text after \end{document}?
has_notes <- function(tex_file) {
  lines <- readLines(tex_file, warn = FALSE, encoding = "UTF-8")
  end <- grep("^\\s*\\\\end\\{document\\}", lines, useBytes = TRUE)
  if (length(end)) lines <- lines[seq_len(end[1])]  # nothing after it is printed
  any(grepl("^([^%]|\\\\%)*\\\\note\\s*[<[{]", lines, perl = TRUE, useBytes = TRUE))
}
