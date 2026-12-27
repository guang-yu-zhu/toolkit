test_that("purl_rnws exports the code to a subfolder", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  writeLines(c("<<setup,purl=FALSE>>=", "hidden <- 1", "@", "<<a>>=", "x <- 1", "@"), "a.Rnw")
  writeLines(c("<<b>>=", "y <- 2", "@"), "b.Rnw")
  dir.create("3R-codes/draw", recursive = TRUE)
  writeLines("keep", "3R-codes/draw/c.R")

  expect_output(files <- purl_rnws(), "Exported 2 files")
  expect_equal(files, c("3R-codes/a.R", "3R-codes/b.R"))
  code <- readLines("3R-codes/a.R")
  expect_true("x <- 1" %in% code)
  expect_false(any(grepl("hidden", code)))
  expect_equal(readLines("3R-codes/draw/c.R"), "keep")
  expect_setequal(list.files(), c("a.Rnw", "b.Rnw", "3R-codes"))
})

test_that("purl_rnws writes sections and chunk names as R code sections", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  writeLines(c("<<0setup-1data>>=", "z <- 0", "@",
               "\\section{No Code}",
               "% \\section{Commented Out}",
               "\\section[Short]{The \\textbf{Rules}: ``Or'' and $\\sigma$}",
               "<<2rule-1or, echo=FALSE>>=", "# \\section{Not a Section}", "x <- 1", "@",
               "<<echo=FALSE>>=", "y <- 2", "@",
               "\\section{Hidden}",
               "<<3hidden-1a, purl=FALSE>>=", "hidden <- 1", "@"), "a.Rnw")

  expect_output(purl_rnws(), "Exported 1 files")
  code <- readLines("3R-codes/a.R")
  expect_equal(grep("----$", code, value = TRUE),
               c("## 0setup-1data ----",
                 "# 2 The Rules: \"Or\" and sigma ----",
                 "## 2rule-1or ----",
                 "## unnamed chunk ----"))
  expect_true(all(c("z <- 0", "x <- 1", "y <- 2") %in% code))

  expect_output(purl_rnws(sections = FALSE), "Exported 1 files")
  expect_false(any(grepl("----$", readLines("3R-codes/a.R"))))
})
