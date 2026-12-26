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

test_that("compile_rnws ignores knitr hooks and objects of the current session", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  hooks <- knitr::knit_hooks$get()
  on.exit(knitr::knit_hooks$restore(hooks), add = TRUE)
  knitr::knit_hooks$set(output = function(x, options) x)  # as rnw_hook_set() does
  writeLines(c("\\documentclass{article}", "\\begin{document}",
               "<<eval=FALSE>>=", "a_b(1)", "a_b(2)", "@", "\\end{document}"), "a.Rnw")
  local_mocked_bindings(latexmk = function(...) NULL, .package = "tinytex")
  compile_rnws("a.Rnw", verbose = FALSE)
  expect_true(any(grepl("\\begin{alltt}", readLines("a.tex"), fixed = TRUE)))
})

test_that("cached chunks keep the objects read with load()", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  dat <- data.frame(x = 1:3)
  save(dat, file = "dat.RData")
  local_mocked_bindings(latexmk = function(...) NULL, .package = "tinytex")
  for (f in c("nrow", "ncol")) {  # the second run changes the second chunk only
    writeLines(c("\\documentclass{article}", "\\begin{document}",
                 "<<read, cache=TRUE>>=", "load('dat.RData')", "@",
                 "<<use, cache=TRUE>>=", paste0(f, "(dat)"), "@", "\\end{document}"), "a.Rnw")
    expect_equal(compile_rnws("a.Rnw", verbose = FALSE)$error_chunks, "")
  }
})

test_that("compile_rnws reports an error that stops knitting", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  writeLines(c("\\documentclass{article}", "\\begin{document}",
               "<<a>>=", "1", "@", "<<a>>=", "2", "@", "\\end{document}"), "a.Rnw")
  expect_output(res <- compile_rnws("a.Rnw"), "[Dd]uplicate")
  expect_false(res$success)
})

test_that("compile_handouts works without a template", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  writeLines("slides", "a.tex")
  made <- NULL
  local_mocked_bindings(latexmk = function(file, ...) {
    made <<- c(made, paste(readLines(file), collapse = "\n"))
    writeLines("x", sub("tex$", "pdf", file))
  }, .package = "tinytex")
  capture.output(res <- compile_handouts("a.tex"),
                 compile_handouts("a.tex", per_page = 6))
  expect_true(res$pdf)
  expect_equal(list.files("2handout"), "handout_a.pdf")
  expect_false(file.exists("handout_a.pdf"))
  capture.output(compile_handouts("a.tex", output_dir = "."))
  expect_true(file.exists("handout_a.pdf"))
  expect_match(made, "\\input{a.tex}", fixed = TRUE)
  expect_match(made, "endcsname{handout}", fixed = TRUE)
  expect_match(made[1], "logical pages=2,physical width=210mm", fixed = TRUE)
  expect_match(made[2], "logical pages=6,physical width=210mm", fixed = TRUE)
  expect_equal(lengths(regmatches(made, gregexpr("logicalpageoptions", made))), c(2, 6, 2))
  expect_error(compile_handouts("a.tex", per_page = 5), "per_page must be")
})
