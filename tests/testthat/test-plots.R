test_that("summarize_plots handles odd names and constant columns", {
  df <- data.frame(`a b` = 1:3, const = 1, g = c("x", "y", "x"), check.names = FALSE)
  p <- summarize_plots(df)
  expect_s3_class(p, "patchwork")
  expect_no_error(ggplot2::ggplot_build(p[[1]]))
  expect_no_error(ggplot2::ggplot_build(p[[2]]))
})
