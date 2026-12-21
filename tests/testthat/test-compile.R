test_that("compile_handouts reports files that fail to compile", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  writeLines("\\input{filename}", "template.tex")
  writeLines("x", "a.tex")
  local_mocked_bindings(latexmk = function(...) stop("boom"), .package = "tinytex")
  capture.output(res <- compile_handouts("a.tex", template_path = "template.tex"))
  expect_equal(nrow(res), 1)
  expect_false(res$success)
  expect_equal(res$error, "boom")
})

test_that("compile_rnws reports chunk errors and isolates documents", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  writeLines(c("\\documentclass{article}", "\\begin{document}",
               "<<bad-chunk, error=TRUE>>=", "stop('oops')", "@",
               "<<overwrite>>=", "results <- 1; success <- 'x'", "@",
               "\\end{document}"), "a.Rnw")
  writeLines("stale", "a.pdf")
  local_mocked_bindings(latexmk = function(...) NULL, .package = "tinytex")
  res <- compile_rnws("a.Rnw", verbose = FALSE)
  expect_equal(res$error_chunks, "bad-chunk")
  expect_false(res$success)
})
