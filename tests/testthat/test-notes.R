test_that("compile_notes puts the notes in their own folder", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  writeLines("\\note{Say this}", "a.tex")
  writeLines("<<>>=", "a.Rnw")  # newer than a.tex, and must not be run
  Sys.setFileTime("a.tex", Sys.time() - 60)
  writeLines("", "e.Rnw")
  writeLines("\\note[item]{Say this}", "b.tex")
  writeLines(c("% \\note{not used}", "\\end{document}", "\\note{old}"), "c.tex")
  writeLines("slides", "a.pdf")
  made <- NULL
  local_mocked_bindings(latexmk = function(file, ...) {
    made <<- c(made, paste(readLines(file), collapse = ""))
    writeLines("notes", sub("tex$", "pdf", file))
  }, .package = "tinytex")
  out <- capture.output(
    res <- compile_notes(c("a.Rnw", "b.tex", "c.tex", "d.tex", "e.Rnw")))
  expect_equal(res$success, c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(sum(grepl("is newer than", out)), 1)
  expect_equal(readLines("a.tex"), "\\note{Say this}")
  expect_match(res$error[5], "compile_rnws")
  expect_match(res$error[3], "no \\note", fixed = TRUE)
  expect_equal(res$error[4], "File not found")
  expect_setequal(list.files("1speaker_notes"), c("notes_a.pdf", "notes_b.pdf"))
  expect_match(made[1], "\\def\\notesmode{1}", fixed = TRUE)
  expect_equal(readLines("a.pdf"), "slides")
  expect_false(file.exists("notes_a.tex"))

  capture.output(compile_notes("b.tex", mode = 2, output_dir = "out"))
  expect_equal(list.files("out"), "dual_b.pdf")
  expect_match(made[3], "\\def\\notesmode{2}", fixed = TRUE)
  expect_error(compile_notes("b.tex", mode = 3), "mode must be")

  # handout by default, step by step with handout = FALSE
  expect_match(made[1], "endcsname{handout}", fixed = TRUE)
  expect_match(made[3], "endcsname{handout}", fixed = TRUE)
  capture.output(compile_notes("b.tex", mode = 2, handout = FALSE, output_dir = "out"))
  expect_match(made[4], "endcsname{beamer}", fixed = TRUE)
  expect_error(compile_notes("b.tex", handout = NA), "handout must be")
})

test_that("compile_notes keeps the earlier PDF if a file does not compile", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  writeLines("\\note{x}", "a.tex")
  dir.create("1speaker_notes")
  writeLines("old", "1speaker_notes/notes_a.pdf")
  local_mocked_bindings(latexmk = function(...) stop("boom"), .package = "tinytex")
  capture.output(res <- compile_notes("a.tex"))
  expect_equal(res$error, "boom")
  expect_equal(readLines("1speaker_notes/notes_a.pdf"), "old")
  expect_true(file.exists("notes_a.tex"))
})
