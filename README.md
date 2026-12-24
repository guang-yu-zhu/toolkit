# toolkit <img src="man/figures/logo.png" align="right" width=15% />

  [![R-CMD-check](https://github.com/guang-yu-zhu/toolkit/actions/workflows/R-CMD-check.yml/badge.svg)](https://github.com/guang-yu-zhu/toolkit/actions/workflows/R-CMD-check.yml)
  [![Release](https://github.com/guang-yu-zhu/toolkit/actions/workflows/release.yml/badge.svg)](https://github.com/guang-yu-zhu/toolkit/actions/workflows/release.yml)
  [![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT/)
  [![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)

Functions I use to write lecture slides, reports and tables with R, knitr and LaTeX.
See the [website](https://guang-yu-zhu.github.io/toolkit/) for all functions and the
[changelog](https://guang-yu-zhu.github.io/toolkit/news/) for what is new.

## Installation

```r
# install.packages("devtools")
devtools::install_github("guang-yu-zhu/toolkit")

# a specific version
devtools::install_github("guang-yu-zhu/toolkit@v1.1.7")
```

## What is in it

| Task | Functions |
|:-----|:----------|
| Set up Rnw and Rmd documents | `rnw_hook_set`, `rnw_opts_set`, `rnw_color_theme`, `rmd_hook_set`, `rmd_opts_set` |
| Compile files | `compile_rnws`, `compile_texs`, `compile_handouts`, `compile_notes`, `cleanLatex` |
| Print tables | `print_kable`, `print_flextable`, `save_flextable`, `split_df` |
| Summarize and compare data | `summarize_table`, `summarize_plots`, `compare_numerical`, `compare_categorical`, `plot_coef` |

## Examples

Set up the first chunk of an Rnw file:

```r
library(toolkit)
rnw_hook_set()
rnw_opts_set()
rnw_color_theme()
```

Compare two groups:

```r
rbind(
  compare_numerical(mtcars, "am", "mpg", varname = "Miles per gallon"),
  compare_categorical(mtcars, "am", "cyl", varname = "Cylinders")
)
```
