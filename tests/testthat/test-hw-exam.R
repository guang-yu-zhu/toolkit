test_that("compile_hw_exam compiles the homework and exams of a course", {
  skip_if_not(nzchar(Sys.which("pdflatex")))
  skip_if(!nzchar(system.file(package = "tinytex")))
  dir <- tempfile(); dir.create(dir)
  hw <- file.path(dir, "2STA000-HW", c("HW_v1", "HW_v2"))
  exam <- file.path(dir, "3STA000-Exam", "Exam_V1")
  for (d in c(hw, exam, file.path(dir, "2STA000-HW", "Questions"))) {
    dir.create(d, recursive = TRUE)
  }
  # opts_chunk is found only if knitr is loaded in the new session
  rnw <- c("\\documentclass{article}", "<<options,include=FALSE>>=",
           "opts_chunk$set(echo = FALSE)", "@", "\\begin{document}", "Hello",
           "\\end{document}")
  for (d in hw) {
    writeLines(rnw, file.path(d, "Solution-STA000-hw1.Rnw"))
  }
  writeLines(rnw, file.path(exam, "STA000-exam1-solution.Rnw"))
  writeLines("\\input{old}", file.path(exam, "STA000-exam1-solution.answers"))
  writeLines("my own file", file.path(exam, "STA000-exam1.tex"))
  writeLines(sub("Hello", "\\\\undefinedcommand", rnw),
             file.path(exam, "STA000-exam2-solution.Rnw"))

  old <- getwd()
  capture.output(res <- compile_hw_exam("HW", version = 2, path = dir))
  expect_equal(basename(res$folder), c("HW_v2", "HW_v2"))
  expect_true(all(res$success))
  expect_equal(res$error_chunks, c("", ""))
  expect_setequal(list.files(hw[2], "STA000"), c("Solution-STA000-hw1.Rnw",
                  "Solution-STA000-hw1.pdf", "STA000-hw1.pdf"))
  expect_false(file.exists(file.path(hw[1], "STA000-hw1.pdf")))

  # one bad file does not stop the others
  capture.output(res <- suppressWarnings(compile_hw_exam("Exam", path = dir)))
  expect_equal(res$success[match(c("STA000-exam1-solution.Rnw", "STA000-exam2-solution.Rnw",
                                   "STA000-exam1.pdf"), res$file)], c(TRUE, FALSE, TRUE))
  expect_length(list.files(exam, "answers$"), 0)
  expect_equal(readLines(file.path(exam, "STA000-exam1.tex")), "my own file")
  expect_equal(getwd(), old)
  expect_error(compile_hw_exam(version = 9, path = dir), "No folders")
})

test_that("compile_student leaves out the answers", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  local_mocked_bindings(latexmk = function(file, pdf_file, ...) {
    file.copy(file, "seen.txt")
    file.create(pdf_file)
  }, .package = "tinytex")
  writeLines(c("\\documentclass{exam}", "\\printanswers", "\\begin{document}",
               "short answers", "%<*tag>", "Question", "\\end{document}", "%</tag>"),
             "a-solution.tex")
  expect_true(compile_student("a-solution.tex", "a.pdf"))
  expect_equal(readLines("seen.txt"), c("\\documentclass{exam}", "\\begin{document}",
                                        "Question", "\\end{document}", "%</tag>"))
  expect_setequal(list.files(), c("a-solution.tex", "a.pdf", "seen.txt"))
})
