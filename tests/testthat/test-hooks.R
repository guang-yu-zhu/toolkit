test_that("inline numbers are readable", {
  old <- knitr::knit_hooks$get()
  on.exit(knitr::knit_hooks$restore(old))
  rnw_hook_set()
  inline <- knitr::knit_hooks$get("inline")
  expect_equal(inline(32L), "32")
  expect_equal(inline(-4), "-4")
  expect_equal(inline(0.12345), "0.123")
  expect_equal(inline(c(1, 2.5, NA)), "1, 2.500, NA")
  expect_equal(inline(1.2e-5), "\\ensuremath{1.2\\times 10^{-5}}")
  expect_equal(inline("text"), "text")
  rmd_hook_set()
  inline <- knitr::knit_hooks$get("inline")
  expect_equal(inline(c(32, 0.126, 1.2e-5)), "32, 0.13, 1.2e-5")
})

test_that("the output hook works without rnw_opts_set", {
  expect_match(rnw.output.hook("## 1\n", list(results = "markup")), "## 1", fixed = TRUE)
})
