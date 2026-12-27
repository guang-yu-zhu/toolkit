test_that("rnw_color_theme gives transparent figures and matching colors", {
  old <- ggplot2::theme_get()
  on.exit(ggplot2::theme_set(old))
  for (dark in c(FALSE, TRUE)) {
    res <- rnw_color_theme(dark = dark)
    expect_identical(res$dark_mode, dark)
    expect_true(is.na(ggplot2::theme_get()$plot.background$fill))
    expect_length(res$get_colors(10), 10)
    expect_no_error(ggplot2::ggplot_build(
      ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
    ))
  }
  rnw_color_theme(dark = FALSE)
})

test_that("rnw_color_theme follows \\darktheme in the document", {
  dir <- tempfile()
  dir.create(dir)
  wd <- setwd(dir)
  on.exit(setwd(wd))
  doc <- c(
    "\\documentclass{article}", "%s\\def\\darktheme{1}",
    "<<echo=FALSE>>=", "mode <- toolkit::rnw_color_theme()$dark_mode", "@",
    "\\begin{document}", "MODE \\Sexpr{mode}",
    "An example in the text: \\def\\darktheme{1}", "\\end{document}"
  )
  for (dark in c(FALSE, TRUE)) {
    writeLines(sub("%s", if (dark) "" else "% ", doc, fixed = TRUE), "a.Rnw")
    knitr::knit("a.Rnw", quiet = TRUE, envir = new.env())
    expect_true(any(grepl(paste("MODE", dark), readLines("a.tex"))))
  }
})

test_that("rnw_opts_set reruns dependent chunks and accepts code that is not R", {
  dir <- tempfile()
  dir.create(dir)
  wd <- setwd(dir)
  on.exit(setwd(wd))
  for (x in 1:2) {
    writeLines(c(
      "\\documentclass{article}",
      "<<cache=FALSE,echo=FALSE>>=", "toolkit::rnw_opts_set()",
      "knitr::opts_chunk$set(cache = TRUE, par = NULL, crop = FALSE, split = FALSE)", "@",
      "\\begin{document}",
      "<<one>>=", paste("x <-", x), "@", "<<two>>=", "x * 10", "@",
      "<<yaml,eval=FALSE,tidy=FALSE>>=", "---", "title: \"A\"", "---", "@",
      "\\end{document}"
    ), "b.Rnw")
    knitr::knit("b.Rnw", quiet = TRUE, envir = new.env())
    expect_true(any(grepl(paste0("## [1] ", 10 * x), readLines("b.tex"), fixed = TRUE)))
  }
})

test_that("rnw_opts_set caches only the chunks that ask for it", {
  dir <- tempfile()
  dir.create(dir)
  wd <- setwd(dir)
  on.exit(setwd(wd))
  for (x in 1:2) {
    writeLines(c(
      "\\documentclass{article}",
      "<<setup,echo=FALSE>>=", "toolkit::rnw_opts_set()",
      "knitr::opts_chunk$set(par = NULL, crop = FALSE, split = FALSE)", "@",
      "\\begin{document}",
      "<<fast>>=", paste("x <-", x), "@",
      "<<slow,cache=TRUE,cache.extra=x>>=", "x * 10", "@",
      "\\end{document}"
    ), "c.Rnw")
    knitr::knit("c.Rnw", quiet = TRUE, envir = new.env())
    expect_true(any(grepl(paste0("## [1] ", 10 * x), readLines("c.tex"), fixed = TRUE)))
  }
  cached <- list.files("cache/c", pattern = "RData$")
  expect_length(cached, 1)
  expect_match(cached, "^slow_")
})

test_that("rnw_opts_set creates no cache folder", {
  dir <- tempfile(); dir.create(dir)
  old <- setwd(dir); on.exit(setwd(old))
  opts <- knitr::opts_chunk$get(); hooks <- knitr::opts_hooks$get()
  on.exit({knitr::opts_chunk$restore(opts); knitr::opts_hooks$restore(hooks)}, add = TRUE)
  rnw_opts_set("a")
  expect_true(dir.exists("fig/a"))
  expect_false(dir.exists("cache"))
  expect_false(knitr::opts_chunk$get("cache"))
})
