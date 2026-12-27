# toolkit 1.1.8 (2026-12-26)

-   Compiling files:
    -   Add function
        [purl_rnws](https://guang-yu-zhu.github.io/toolkit/reference/purl_rnws.html),
        which saves the R code of the slides in the folder `3R-codes`,
        one `.R` file for each Rnw file. Chunks with `purl = FALSE` are
        left out. The code is divided into R code sections: one for each
        section of the slides, and a subsection with the name of each
        chunk. They can be folded and browsed in the outline of RStudio.
        For the code only, set `sections = FALSE`.
    -   Add function
        [compile_hw_exam](https://guang-yu-zhu.github.io/toolkit/reference/compile_hw_exam.html),
        which compiles the homework and exams of a course: all versions,
        with a solution and a student version of each file.
-   Rmd and Rnw related functions:
    -   Add function
        [beamer_seq_fig](https://guang-yu-zhu.github.io/toolkit/reference/beamer_seq_fig.html),
        which writes the LaTeX code of slides that show a series of
        figures. It was a separate R file in the slides of STA 541.
    -   `rnw_opts_set` no longer creates an empty `cache` folder. The
        folder appears only if a chunk has `cache = TRUE`.

# toolkit 1.1.7 (2026-12-24)

-   Compiling files:
    -   Add function
        [compile_notes](https://guang-yu-zhu.github.io/toolkit/reference/compile_notes.html),
        which makes PDF files of the speaker notes, alone
        (`notes_*.pdf`) or next to the slides (`dual_*.pdf`), in the
        folder `1speaker_notes`. Each slide is shown once with all its
        items; with `handout = FALSE`, the items appear step by step.
    -   `compile_handouts` gains the argument `per_page`, the number of
        slides on each page, and no longer needs a template file. To use
        your own template, set `template_path`; it was
        `handout_tex/handout.tex` by default.
    -   `compile_handouts` puts the PDF files in the folder `2handout`.
        To use another folder, set `output_dir`.
    -   `compile_rnws` knits each file in a new R session. Before, code
        lost its highlighting and line breaks, or did not compile, if
        `rnw_hook_set` or `rnw_opts_set` had been run in the console.
        Objects read with `load()` in a cached chunk are also found
        again.
-   Rmd and Rnw related functions:
    -   `rnw_opts_set` prints code and output in `\scriptfoot`, a size
        between `\scriptsize` and `\footnotesize`, and breaks long code
        at 75 characters instead of 70. The LaTeX file must define this
        size:
        `\makeatletter\newcommand{\scriptfoot}{\@setfontsize\scriptfoot{8}{9}}\makeatother`.
    -   `rnw_opts_set` no longer caches chunks by default
        (`cache = FALSE`), so old results and errors are not reused. For
        a slow chunk, set `cache = TRUE` in that chunk, and name the
        objects or files it depends on in `cache.extra`.
-   Git:
    -   Add function
        [course_release](https://guang-yu-zhu.github.io/toolkit/reference/course_release.html),
        which saves a version of a course: it copies the shared LaTeX
        folder `head`, commits, makes a tag such as `v2027-spring`, and
        makes a GitHub release with the PDF files of the slides. It
        needs the command line tool `gh`.

# toolkit 1.1.6 (2026-12-23)

-   Compiling files:
    -   `cleanLatex` only deletes the auxiliary files of documents in
        the folder. Before, it deleted every `.log` and `.bak` file.
    -   `compile_rnws` keeps the PDF of an earlier run if a file does
        not compile.
-   Rmd and Rnw related functions:
    -   Inline numbers: whole numbers have no decimals (`32`, not
        `32.000`), and very small numbers are written as a power of ten
        instead of `0.000`. This holds for `rnw_hook_set` and
        `rmd_hook_set`.
    -   `rnw_color_theme` follows `\def\darktheme` in the document, uses
        the colors of the slides, and makes the background of the
        figures transparent. For the dark theme it also changes grid
        graphics such as `vcd::mosaic`.
    -   `rnw_opts_set` gains the arguments `width` and `width.cutoff`.
        Cached chunks run again when the objects they use change.
    -   `rnw_hook_set` works without `rnw_opts_set`.
-   Data Summary:
    -   `compare_categorical` gives the exact p-value. Before, it was
        simulated and could change from run to run.
    -   `compare_numerical` and `compare_categorical` accept column
        names with spaces, and `compare_numerical` accepts missing
        groups.
    -   `plot_coef(order_coef = FALSE)` keeps the order of the model.
    -   `summarize_plots` also draws logical and date columns, and names
        the columns it leaves out.
    -   The title of `draw_normal` shows the variance, as in N(0, 2²).
-   Table functions:
    -   `print_flextable` shows its `caption`.
-   Help and tool functions:
    -   `meanSD` and `zrange` gain the argument `na.rm`.
    -   `clip` no longer writes `output.txt`.
    -   `cut_txt` only treats lines that start with a chapter number as
        chapters.
    -   `sourceDir` gains the argument `recursive`.
-   Dependencies:
    -   Add `formatR` and `grid`.

# toolkit 1.1.5 (2026-12-21)

-   Rmd and Rnw related functions:
    -   Add function
        [rnw_color_theme](https://guang-yu-zhu.github.io/toolkit/reference/rnw_color_theme.html),
        which sets light or dark colors for ggplot2, base graphics and
        code chunks. It replaces `set_ggplot_theme`, which has been
        removed.
    -   `rnw_hook_set` no longer sets the `par` hook; call
        `rnw_color_theme` for base graphics settings.
    -   `rnw_opts_set` gains the arguments `doc_name` and `create_dirs`.
-   Compiling files:
    -   `compile_rnws` reports the chunks with errors in `error_chunks`,
        knits each file in its own environment, respects `clean`, and no
        longer counts an old PDF as a success.
    -   `compile_handouts` now lists files that failed to compile in its
        result.
-   Table functions:
    -   `split_df` no longer repeats rows when there are too few rows to
        fill every part.
    -   `print_kable` respects `big.mark` and no longer prints an “NA”
        caption for split LaTeX tables.
-   Data Summary:
    -   `compare_categorical(total = TRUE)` no longer includes the Total
        column in the Fisher test, which gave a wrong p-value.
    -   `summarize_plots` works with constant columns and with column
        names that contain spaces.
-   Help Functions:
    -   `zpvalue` accepts vectors and missing values.
-   Dependencies:
    -   Add the missing dependencies `lubridate` and `xfun`; remove
        `pacman` and `tmcn`, which were not used.

# toolkit 1.1.3 (2024-11-14)

-   Rmd and Rnw related functions:
    -   Add functions
        [rmd_hook_set](https://guang-yu-zhu.github.io/toolkit/reference/rmd_hook_set.html),
        [rmd_opts_set](https://guang-yu-zhu.github.io/toolkit/reference/rmd_opts_set.html),
        [rnw_hook_set](https://guang-yu-zhu.github.io/toolkit/reference/rnw_hook_set.html),
        [rnw_opts_set](https://guang-yu-zhu.github.io/toolkit/reference/rnw_opts_set.html),
        [set_ggplot_theme](https://guang-yu-zhu.github.io/toolkit/reference/set_ggplot_theme.html)

# toolkit 1.1.1 (2024-10-13)

-   Table functions:
    -   Remove old functions `print_table`, `print_table_stripe` and
        `zkbl`.
    -   Add functions
        [print_kable](https://guang-yu-zhu.github.io/toolkit/reference/print_kable.html),
        [print_flextable](https://guang-yu-zhu.github.io/toolkit/reference/print_flextable.html),
        [split_df](https://guang-yu-zhu.github.io/toolkit/reference/split_df.html),
        [save_flextable](https://guang-yu-zhu.github.io/toolkit/reference/save_flextable.html)

# toolkit 1.1.0 (2024-10-13)

-   Packagedown Related:
    -   Remove `commit_and_tag`
    -   For Add function
        [git_commit_push](https://guang-yu-zhu.github.io/toolkit/reference/git_commit_push.html),
        [git_tag_push](https://guang-yu-zhu.github.io/toolkit/reference/git_tag_push.html)

# toolkit 1.0.3 (2024-10-13)

-   Packagedown Related:
    -   Add function
        [commit_and_tag](https://guang-yu-zhu.github.io/toolkit/reference/commit_and_tag.html),
        [fun_links](https://guang-yu-zhu.github.io/toolkit/reference/fun_links.html)

# toolkit 1.0.2 (2024-10-13)

-   Compiling files
    -   Add functions
        [compile_rnws](https://guang-yu-zhu.github.io/toolkit/reference/compile_rnws.html),
        [compile_texs](https://guang-yu-zhu.github.io/toolkit/reference/compile_texs.html),
        [compile_handouts](https://guang-yu-zhu.github.io/toolkit/reference/compile_handouts.html)

# toolkit 1.0.1 (2024-09-20)

-   Data Summary
    -   Add functions
        [summarize_plots](https://guang-yu-zhu.github.io/toolkit/reference/summarize_plots.html),
        [summarize_table](https://guang-yu-zhu.github.io/toolkit/reference/summarize_table.html),
        [plot_coef](https://guang-yu-zhu.github.io/toolkit/reference/plot_coef.html)
    -   Revise function
        [print_table](https://guang-yu-zhu.github.io/toolkit/reference/print_table.html)
        such that it can break a long table into multiple columns.

# toolkit 1.0.0 (2024-09-19)

-   Add functions
    [compare_categorical](https://guang-yu-zhu.github.io/toolkit/reference/compare_categorical.html),
    [compare_numerical](https://guang-yu-zhu.github.io/toolkit/reference/compare_numerical.html),
    [combine_table](https://guang-yu-zhu.github.io/toolkit/reference/combine_table.html),
    [zpvalue](https://guang-yu-zhu.github.io/toolkit/reference/zpvalue.html)
