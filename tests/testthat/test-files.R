in_temp_dir <- function(code) {
  dir <- tempfile()
  dir.create(dir)
  old <- setwd(dir)
  on.exit(setwd(old))
  force(code)
}

test_that("cleanLatex only deletes files that belong to a document", {
  in_temp_dir({
    file.create("a.tex", "a.log", "a.nav", "a.1.vrb", "a.synctex.gz", "a.pdf",
                "b.Rnw", "b.aux", "server.log", "a.bak", "notes.bak")
    expect_true(cleanLatex())
    expect_setequal(list.files(),
                    c("a.tex", "a.pdf", "a.bak", "b.Rnw", "server.log", "notes.bak"))
    expect_false(cleanLatex())
  })
})

test_that("clip leaves files alone", {
  in_temp_dir({
    writeLines("old data", "output.txt")
    copied <- NULL
    local_mocked_bindings(write_clip = function(content, ...) copied <<- content,
                          .package = "clipr")
    clip(1:3)
    expect_equal(copied, "[1] 1 2 3")
    expect_equal(readLines("output.txt"), "old data")
    clip(1:3, file = "new.txt")
    expect_equal(readLines("new.txt"), "[1] 1 2 3")
  })
})

test_that("compile_rnws keeps the old PDF only if the file does not compile", {
  in_temp_dir({
    writeLines(c("\\documentclass{article}", "\\begin{document}", "x", "\\end{document}"), "a.Rnw")
    writeLines("old", "a.pdf")
    local_mocked_bindings(latexmk = function(...) stop("boom"), .package = "tinytex")
    expect_false(compile_rnws("a.Rnw", verbose = FALSE)$success)
    expect_equal(readLines("a.pdf"), "old")
    local_mocked_bindings(latexmk = function(...) writeLines("new", "a.pdf"), .package = "tinytex")
    expect_true(compile_rnws("a.Rnw", verbose = FALSE)$success)
    expect_equal(readLines("a.pdf"), "new")
    expect_false(file.exists("a.pdf.old"))
  })
})

test_that("cut_txt does not take ordinary sentences for chapters", {
  skip_if_not(l10n_info()$`UTF-8`)
  in_temp_dir({
    lines <- c("\u7b2c\u4e00\u7ae0 A", "\u4ed6\u7b2c\u4e00\u6b21\u8bfb\u8fd9\u7bc7\u6587\u7ae0",
               "\u3000\u7b2c2\u7ae0 B", "text", "\u7b2c\u4e00\u5377 X \u7b2c\u5341\u4e09\u7ae0 C")
    con <- file("a.txt", "wb")
    writeLines(iconv(lines, "UTF-8", "GBK"), con, useBytes = TRUE)
    close(con)
    cut_txt("a.txt", num_chapters = 1)
    parts <- setdiff(list.files(), "a.txt")
    expect_length(parts, 3)
    expect_equal(sort(lengths(lapply(parts, readLines))), c(1, 2, 2))
  })
})

test_that("sourceDir can include subdirectories", {
  in_temp_dir({
    dir.create("sub")
    writeLines("a_top <- 1", "a.R")
    writeLines("a_sub <- 2", "sub/b.R")
    env <- new.env()
    sourceDir(".", trace = FALSE, local = env)
    expect_setequal(ls(env), "a_top")
    sourceDir(".", trace = FALSE, recursive = TRUE, local = env)
    expect_setequal(ls(env), c("a_top", "a_sub"))
  })
})
