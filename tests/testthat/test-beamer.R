test_that("beamer_seq_fig writes one slide for each figure", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  expect_output(beamer_seq_fig("a.tex", title = "T", figname = "fig-", seq = 2:4),
                "\\input{my_input_tex/a.tex}", fixed = TRUE)
  text <- paste(readLines("my_input_tex/a.tex"), collapse = "\n")
  count <- function(x) lengths(regmatches(text, gregexpr(x, text, fixed = TRUE)))
  expect_equal(count("\\begin{frame}"), 3)
  expect_equal(count("\\addtocounter{framenumber}{-1}"), 2)  # the slides share one number
  expect_match(text, "width=1\\textwidth]{fig-4}", fixed = TRUE)

  capture.output(beamer_seq_fig("b.tex", title = "T", figname = "f", seq = 1, fullwidth = TRUE))
  expect_match(paste(readLines("my_input_tex/b.tex"), collapse = "\n"),
               "width=1\\paperwidth]{f1}", fixed = TRUE)
})
