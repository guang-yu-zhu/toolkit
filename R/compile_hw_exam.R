#' Compile the Homework and Exams of a Course
#'
#' Compiles all versions of the homework and exams of one course. Each file gives two PDF
#' files: the solution and the student version. If a file does not compile, the others
#' are still compiled, and the files with problems are listed at the end.
#'
#' @param type 'HW', 'Exam', or both (default).
#' @param version Numbers of the versions to compile, such as `1` or `c(1, 3)`. If NULL
#'   (default), all versions are compiled.
#' @param path The main folder of the course (default: the current folder).
#'
#' @return Invisibly returns a data frame with the columns `folder`, `file`, `success`, and
#'   `error_chunks` (see [compile_rnws()]).
#'
#' @details The course has folders such as `2STA542-HW/HW_v1` and `3STA542-Exam/Exam_V1`,
#' with solutions such as `Solution-STA542-hw1.Rnw` and `STA542-exam1-solution.Rnw`. The
#' student version is the solution without `\printanswers`. In exams, everything between
#' `\begin{document}` and the line `%<*tag>`, such as a page with short answers, is also
#' left out.
#'
#' The packages knitr and ggplot2 are loaded before each file is knitted.
#'
#' @examples
#' \dontrun{
#'   compile_hw_exam()                      # everything
#'   compile_hw_exam("Exam", version = 1)   # exams, version 1
#' }
#'
#' @seealso [compile_rnws()]
#' @export
compile_hw_exam <- function(type = c('HW', 'Exam'), version = NULL, path = '.') {
  type <- match.arg(type, several.ok = TRUE)
  if (is.null(version)) version <- '[0-9]+'

  # Folders such as 2STA542-HW/HW_v1 and 3STA542-Exam/Exam_V1
  pattern <- paste0("^(", paste(type, collapse = "|"), ")_v[a-z]*(",
                    paste(version, collapse = "|"), ")$")
  folders <- list.dirs(list.dirs(path, recursive = FALSE), recursive = FALSE)
  folders <- folders[grepl(pattern, basename(folders), ignore.case = TRUE)]
  if (length(folders) == 0) stop("No folders with homework or exams in ", normalizePath(path))

  # compile_rnws() knits in a new R session, which loads the packages named here
  old <- Sys.getenv("R_DEFAULT_PACKAGES", NA)
  on.exit(if (is.na(old)) Sys.unsetenv("R_DEFAULT_PACKAGES") else
    Sys.setenv(R_DEFAULT_PACKAGES = old))
  Sys.setenv(R_DEFAULT_PACKAGES =
               "datasets,utils,grDevices,graphics,stats,methods,knitr,ggplot2")

  results <- do.call(rbind, lapply(folders, function(folder) {
    cat("\n#####", folder, "\n")
    cbind(folder = folder, build_folder(folder))
  }))

  bad <- results[!results$success | results$error_chunks != "", ]
  cat("\n", nrow(results), " files, ", nrow(bad), " with problems\n", sep = "")
  if (nrow(bad) > 0) print(bad, row.names = FALSE)
  invisible(results)
}

# One folder: each solution, then its student version
build_folder <- function(folder) {
  old <- setwd(folder)
  on.exit(setwd(old))
  # Short answers collected in an earlier run may name figures that no longer exist
  clean <- function() {
    cleanLatex()
    file.remove(list.files(pattern = "\\.answers$"))
  }
  clean()
  dir.create("fig", showWarnings = FALSE)
  results <- compile_rnws(list.files(pattern = "^Solution-.*\\.Rnw$|-solution\\.Rnw$"))

  for (rnw in results$file[results$success]) {
    solution <- sub("Rnw$", "tex", rnw)
    pdf <- sub("^Solution-|-solution", "", sub("Rnw$", "pdf", rnw))
    ok <- compile_student(solution, pdf)
    results[nrow(results) + 1, ] <- list(pdf, ok, "")
    if (ok && grepl("^Solution-", solution)) file.remove(solution)
  }
  clean()
  results
}

# Compile a solution without its answers; TRUE if it works
compile_student <- function(solution, pdf) {
  tex <- readLines(solution, encoding = "UTF-8")
  tex <- tex[!grepl("^\\s*\\\\printanswers", tex)]

  # Exams have a page with short answers between \begin{document} and %<*tag>
  begin <- grep("^\\s*\\\\begin\\{document\\}", tex)[1]
  tag <- grep("^%<\\*tag>", tex)
  if (length(tag) == 1 && tag > begin) tex <- tex[-((begin + 1):tag)]

  student <- paste0("student-", solution)   # a new name, so that no other file is replaced
  writeLines(tex, student, useBytes = TRUE)
  ok <- tryCatch({
    tinytex::latexmk(student, pdf_file = pdf)
    TRUE
  }, error = function(e) {
    message("Error in ", pdf, ": ", conditionMessage(e))
    FALSE
  })
  if (ok) {
    cleanLatex()         # before the .tex file is deleted: it looks for its name
    file.remove(student)
  }
  ok
}
