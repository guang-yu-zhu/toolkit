test_that("split_df pads short parts instead of repeating rows", {
  df <- data.frame(id = 1:6)
  parts <- split_df(df, 4, return_list = TRUE)
  expect_equal(vapply(parts, nrow, 1L), rep(2L, 4))
  ids <- unlist(lapply(parts, `[[`, "id"))
  expect_equal(ids, c(1:6, NA, NA))
})

test_that("print_kable has no NA caption and honours big.mark", {
  out <- print_kable(mtcars[1:4, 1:3], num_col = 2, format = "latex")
  expect_false(grepl("caption{NA}", out, fixed = TRUE))
  out <- print_kable(data.frame(a = 12345), big.mark = "_", format = "html")
  expect_match(out, "12_345", fixed = TRUE)
})

test_that("the Total column does not change the Fisher p-value", {
  p <- function(total) {
    set.seed(1)
    compare_categorical(mtcars, "am", "gear", total = total)[1, "p-value"]
  }
  local_mocked_bindings(zpvalue = function(x) format(x, digits = 10))
  expect_equal(p(TRUE), p(FALSE))
})

test_that("zpvalue handles vectors and missing values", {
  expect_equal(zpvalue(c(0.2, 0.0001, NA)), c("0.200", "<0.001", NA))
})
