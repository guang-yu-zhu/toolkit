test_that("compare_categorical gives the exact p-value", {
  tab <- table(mtcars$carb, mtcars$cyl)
  local_mocked_bindings(zpvalue = identity)
  p <- replicate(3, compare_categorical(mtcars, "cyl", "carb")[1, "p-value"])
  expect_equal(p, rep(fisher.test(tab)$p.value, 3))
})

test_that("compare_categorical simulates if the table is too large", {
  set.seed(1)
  big <- data.frame(g = sample(1:8, 3000, TRUE), v = sample(1:12, 3000, TRUE))
  expect_message(res <- compare_categorical(big, "g", "v"), "simulated")
  expect_match(res[1, "p-value"], "^(<0.001|[01]\\.[0-9]{3})$")
})

test_that("comparisons accept names with spaces and missing groups", {
  df <- data.frame(`g r` = c("a", "a", "a", "b", "b", "b", NA), `my y` = c(1, 2, 4, 3, 5, 9, 50),
                   k = c("u", "v", "u", "v", "u", "v", "u"), check.names = FALSE)
  res <- compare_numerical(df, "g r", "my y", total = TRUE)
  expect_named(res, c("Variables", "a", "b", "Total", "p-value"))
  expect_equal(res$Total, "4.00 (2.83)")
  expect_equal(res$`p-value`, zpvalue(t.test(c(1, 2, 4), c(3, 5, 9))$p.value))
  expect_no_error(compare_categorical(df, "g r", "k"))
})

test_that("meanSD and zrange can remove missing values", {
  expect_equal(meanSD(c(1, NA, 3), na.rm = TRUE), "2.00 (1.41)")
  expect_equal(zrange(c(1, NA, 3), na.rm = TRUE), "(1.00, 3.00)")
  expect_equal(meanSD(c(1, 3)), "2.00 (1.41)")
})

test_that("print_flextable shows the caption", {
  ft <- print_flextable(mtcars[1:2, 1:2], caption = "My caption")
  expect_true("My caption" %in% unlist(ft$caption))
})

test_that("plot_coef keeps the order of the model", {
  fit <- lm(mpg ~ wt + hp + am, mtcars)
  expect_equal(levels(plot_coef(fit, order_coef = FALSE)$data$Variable), c("am", "hp", "wt"))
  fit <- lm(mpg ~ am + wt + hp, mtcars)
  expect_equal(levels(plot_coef(fit, order_coef = FALSE)$data$Variable), c("hp", "wt", "am"))
})

test_that("summarize_plots draws logical and date columns and names the others", {
  df <- data.frame(a = c(TRUE, FALSE), b = Sys.Date() + 0:1, c = 1:2, d = NA_real_)
  expect_message(p <- summarize_plots(df), "Columns not plotted: d")
  for (i in 1:3) expect_no_error(ggplot2::ggplot_build(p[[i]]))
})

test_that("the title of draw_normal shows the variance", {
  expect_equal(draw_normal(0, 2)$labels$title, "N(0, 2\u00b2) PDF")
  expect_equal(draw_normal()$labels$title, "N(0, 1) PDF")
})
