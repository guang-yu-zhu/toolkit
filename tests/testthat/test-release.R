# A course with a remote on this computer, and a fake gh that writes down its arguments
local_course <- function(env = parent.frame()) {
  skip_on_os("windows")
  skip_if(Sys.which("git") == "")
  base <- tempfile("course dir")
  dir.create(base)
  base <- normalizePath(base)
  old <- setwd(base)
  vars <- c(GIT_AUTHOR_NAME = "t", GIT_AUTHOR_EMAIL = "t@t", GIT_COMMITTER_NAME = "t", GIT_COMMITTER_EMAIL = "t@t",
            PATH = paste(file.path(base, "bin"), Sys.getenv("PATH"), sep = ":"), GH_LOG = file.path(base, "gh.log"), GH_FAIL = "")
  before <- Sys.getenv(names(vars), unset = NA)
  do.call(Sys.setenv, as.list(vars))
  reset <- function() {
    setwd(old)
    for (v in names(before)) if (is.na(before[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(before[v]))
    unlink(base, recursive = TRUE)
  }
  do.call(on.exit, list(as.call(list(reset)), add = TRUE), envir = env)

  dir.create("bin")
  writeLines(c("#!/bin/sh", "if [ \"$1\" = auth ]; then exit 0; fi",
               "for a in \"$@\"; do echo \"$a\" >> \"$GH_LOG\"; done",
               "if [ \"$2\" = view ]; then exit 1; fi",
               "if [ -n \"$GH_FAIL\" ]; then echo no internet; exit 1; fi",
               "echo https://github.com/x/y/releases/tag/z"), "bin/gh")
  Sys.chmod("bin/gh", "755")
  dir.create("head/img", recursive = TRUE)
  writeLines("% head", "head/head_slides.tex")
  writeLines("x", "head/img/a.pdf")
  writeLines("x", "head/.DS_Store")
  system2("git", c("init", "-q", "--bare", "remote.git"))
  dir.create("STA 999/1STA999-Slides/2handout", recursive = TRUE)
  dir.create("STA 999/4Exam")
  setwd("STA 999")
  writeLines("*.pdf", ".gitignore")
  writeLines("a", "1STA999-Slides/Ch01.Rnw")
  writeLines("b", "4Exam/Exam1.Rnw")
  file.create("1STA999-Slides/Ch01.pdf", "1STA999-Slides/other.pdf", "1STA999-Slides/2handout/handout_Ch01.pdf", "4Exam/Exam1.pdf")
  system2("git", c("init", "-q", "-b", "master"))
  system2("git", c("remote", "add", "origin", "../remote.git"))
  system2("git", c("add", "."))
  system2("git", c("commit", "-q", "-m", "start"))
  setwd("1STA999-Slides")
  invisible(base)
}
git_out <- function(...) system2("git", c(...), stdout = TRUE)

test_that("course_release makes a snapshot, a tag and a release", {
  base <- local_course()
  capture.output(res <- course_release("2027-spring", "STA 999, Spring 2027"))
  expect_equal(res$tag, "v2027-spring")
  expect_equal(basename(res$files), "Ch01.pdf")          # no exam, no handout
  expect_equal(git_out("tag"), "v2027-spring")
  expect_equal(git_out("-C", shQuote(file.path(base, "remote.git")), "tag"), "v2027-spring")
  tracked <- git_out("ls-files", "--full-name", "..")
  expect_true(all(c("VERSION.md", "head_snapshot/head_slides.tex", "head_snapshot/img/a.pdf") %in% tracked))
  expect_false(any(grepl("DS_Store|Exam1.pdf", tracked)))
  expect_length(git_out("status", "--porcelain"), 0)
  log <- readLines(file.path(base, "gh.log"))
  expect_true(all(c("create", "v2027-spring", "STA 999, Spring 2027", "--verify-tag") %in% log))
  expect_false(any(grepl("Exam", log)))
  expect_equal(basename(getwd()), "1STA999-Slides")
})

test_that("the snapshot follows head, and an old tag is not moved", {
  base <- local_course()
  capture.output(course_release("a"))
  unlink(file.path(base, "head/img"), recursive = TRUE)
  capture.output(course_release("b"))
  expect_false(any(grepl("a.pdf", git_out("ls-tree", "-r", "--name-only", "--full-tree", "vb"))))
  expect_true(any(grepl("a.pdf", git_out("ls-tree", "-r", "--name-only", "--full-tree", "va"))))
  expect_error(capture.output(course_release("a")), "already exists")
})

test_that("course_release stops before it changes anything", {
  local_course()
  writeLines("new", "Ch01.Rnw")
  expect_error(suppressWarnings(capture.output(course_release("x"))), "not committed")
  out <- suppressWarnings(capture.output(res <- course_release("x", dry_run = TRUE)))
  expect_match(res$problems, "not committed")
  expect_true(any(grepl("Nothing was changed", out)))
  expect_length(git_out("tag"), 0)
  expect_false(dir.exists("../head_snapshot"))
  expect_error(course_release("spring 2027"), "without spaces")
  expect_error(course_release("x", files = "nofile.pdf"), "File not found")
})

test_that("course_release continues after a failure", {
  base <- local_course()
  Sys.setenv(GH_FAIL = "1")
  expect_error(capture.output(course_release("x")), "no internet")
  Sys.setenv(GH_FAIL = "")
  n <- length(git_out("log", "--oneline"))
  capture.output(res <- course_release("x"))
  expect_length(git_out("log", "--oneline"), n)
  expect_equal(res$tag, "vx")
})

test_that("course_release warns about old and missing PDF files", {
  local_course()
  Sys.setFileTime("Ch01.pdf", Sys.time() - 1e5)
  expect_warning(capture.output(course_release("x", dry_run = TRUE)), "older")
  unlink("Ch01.pdf")
  expect_warning(capture.output(res <- course_release("x", dry_run = TRUE)), "no PDF")
  expect_length(res$files, 0)
})

test_that("without a release, gh is not needed", {
  base <- local_course()
  capture.output(course_release("x", release = FALSE, head_dir = NULL))
  expect_false(file.exists(file.path(base, "gh.log")))
  expect_false(dir.exists("../head_snapshot"))
  expect_equal(git_out("tag"), "vx")
})
