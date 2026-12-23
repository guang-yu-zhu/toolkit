#' Set Rnw plot theme for Beamer presentations
#'
#' Sets the colors of ggplot2, base R graphics and code chunks so that they
#' match the light or dark theme of the slides (`beamer_colors.tex`).
#'
#' @param dark Logical. TRUE for the dark theme, FALSE for the light theme.
#'   The default NULL looks for an active line `\\def\\darktheme{...}` in the
#'   preamble of the document being compiled, so the figures follow the slides.
#' @param base_size Base font size of ggplot2 figures. Default is 11.
#'
#' @return Invisibly returns a list with theme settings.
#'
#' @details
#' This function sets:
#' 1. the ggplot2 theme, the default colors of the geoms and the default
#'    discrete colors;
#' 2. a knitr hook (`par`) with the parameters of base R graphics. It runs in
#'    chunks with `par = TRUE`, which [rnw_opts_set()] sets for all chunks;
#' 3. the highlighting theme of the code chunks;
#' 4. the chunk option `cache.extra`, so cached figures are drawn again after
#'    a switch between light and dark;
#' 5. for the dark theme, the default color of text and lines in grid graphics
#'    such as `vcd::mosaic()`, which are black otherwise.
#'
#' Figures have a transparent background, so they take the color of the slide
#' or of the paper.
#'
#' A complete theme added to a plot, such as `+ theme_bw(base_size = 14)`,
#' replaces these colors. To change only the font size, add
#' `+ theme(text = element_text(size = 14))`.
#'
#' @examples
#' \dontrun{
#' rnw_color_theme()              # follow \def\darktheme in the document
#' rnw_color_theme(dark = TRUE)   # always dark
#' }
#'
#' @importFrom ggplot2 theme_set update_geom_defaults
#' @importFrom grDevices palette colorRampPalette
#' @importFrom graphics par
#' @importFrom grid pushViewport viewport gpar
#' @importFrom knitr knit_hooks opts_chunk opts_knit knit_theme current_input
#' @export
rnw_color_theme <- function(dark = NULL, base_size = 11) {
  if (is.null(dark)) dark <- rnw_is_dark()
  colors <- rnw_theme_colors(dark)

  # 1. Code chunks ####
  knitr::opts_knit$set(out.format = "latex")
  knitr::knit_theme$set(if (dark) "solarized-dark" else "solarized-light")

  # Draw cached figures again when the colors change
  knitr::opts_chunk$set(cache.extra = list(colors, base_size))

  # 2. ggplot2: theme, default geom colors, discrete colors ####
  beamer_theme <- theme_rnw(colors, base_size)
  ggplot2::theme_set(beamer_theme)

  set_geoms <- function(geoms, ...) {
    for (g in geoms) ggplot2::update_geom_defaults(g, list(...))
  }
  # "bar" also covers geom_col() and geom_histogram()
  set_geoms("point", colour = colors$point, fill = colors$point, size = 1.5, alpha = 0.8)
  set_geoms(c("line", "path", "step"), colour = colors$line, linewidth = 1)
  set_geoms("smooth", colour = colors$line, fill = colors$fill, linewidth = 1, alpha = 0.4)
  set_geoms("bar", fill = colors$fill, colour = colors$bg, linewidth = 0.5)
  set_geoms("area", fill = colors$fill, colour = colors$line, alpha = 0.6)
  set_geoms("boxplot", fill = colors$fill, colour = colors$text, linewidth = 0.5)
  set_geoms(c("text", "segment", "vline", "hline", "abline", "errorbar", "linerange"),
            colour = colors$text)
  set_geoms("label", colour = colors$text, fill = colors$bg)

  options(
    ggplot2.discrete.colour = colors$palette,
    ggplot2.discrete.fill = colors$palette
  )

  # 3. Base R graphics ####
  grDevices::palette(colors$palette)
  knitr::knit_hooks$set(
    par = function(before, options, envir) {
      if (before) {
        graphics::par(
          bg = "transparent",
          fg = colors$text,
          col = colors$point,
          col.axis = colors$text,
          col.lab = colors$text,
          col.main = colors$text,
          col.sub = colors$text,
          mar = c(3, 3, 1.5, 1),   # 1.5 leaves room for a one-line title
          mgp = c(1.7, 0.5, 0),
          tcl = -0.3,
          cex.lab = 1.1,
          cex.axis = 1,
          cex.main = 1.1,
          pch = 16
        )
      }
    }
  )

  # 4. Grid graphics (vcd, lattice) ####
  # They start with black on every new page. This hook changes the default.
  setHook(
    "grid.newpage",
    if (dark) {
      function(...) grid::pushViewport(grid::viewport(gp = grid::gpar(col = colors$text)))
    } else {
      list()
    },
    action = "replace"
  )

  invisible(list(
    dark_mode = dark,
    colors = colors,
    ggplot_theme = beamer_theme,
    base_size = base_size,
    get_colors = function(n = 4) {
      if (n <= length(colors$palette)) colors$palette[seq_len(n)]
      else grDevices::colorRampPalette(colors$palette)(n)
    }
  ))
}


#' ggplot2 theme with the colors of the slides
#'
#' The theme set by [rnw_color_theme()].
#'
#' @param colors List of colors from [rnw_theme_colors()].
#' @param base_size Base font size.
#'
#' @importFrom ggplot2 theme_bw theme element_rect element_text element_line element_blank rel unit
#' @keywords internal
theme_rnw <- function(colors, base_size = 11) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      # Backgrounds
      plot.background = ggplot2::element_rect(fill = NA, colour = NA),
      panel.background = ggplot2::element_rect(fill = NA, colour = NA),
      legend.background = ggplot2::element_rect(fill = NA, colour = NA),
      legend.key = ggplot2::element_rect(fill = NA, colour = NA),
      strip.background = ggplot2::element_rect(fill = colors$strip, colour = colors$axis),

      # Text
      text = ggplot2::element_text(colour = colors$text),
      axis.text = ggplot2::element_text(colour = colors$text),
      strip.text = ggplot2::element_text(colour = colors$text, face = "bold"),
      plot.title = ggplot2::element_text(size = ggplot2::rel(1.2), face = "bold"),
      plot.subtitle = ggplot2::element_text(size = ggplot2::rel(1.05)),
      legend.title = ggplot2::element_text(face = "bold"),

      # Grid and lines
      panel.grid.major = ggplot2::element_line(colour = colors$grid, linewidth = 0.4),
      panel.grid.minor = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(fill = NA, colour = colors$axis),
      axis.ticks = ggplot2::element_line(colour = colors$axis),

      legend.position = "bottom",
      legend.box.spacing = ggplot2::unit(0.2, "cm")
    )
}


#' Colors of the light and dark theme
#'
#' `bg`, `text`, `point` and `line` repeat BgColor, TextColor, PrimaryColor and
#' SecondaryColor of `beamer_colors.tex`. Change both places together. `bg` is
#' only used for the gaps between bars and behind labels; the background of the
#' figures is transparent.
#'
#' @param dark Logical.
#' @keywords internal
rnw_theme_colors <- function(dark = FALSE) {
  if (dark) {
    list(
      bg = "#0C3139",       # BgDark
      text = "#D6D8D8",     # TextDark
      axis = "#8FA3A6",
      grid = "#2C4F58",
      strip = "#1F464F",
      point = "#64C8FF",    # PrimaryDark
      line = "#FF9632",     # SecondaryDark
      fill = "#4A7C8C",
      palette = c("#64C8FF", "#FF9632", "#4FC9C0", "#E88FB4",
                  "#A8D86E", "#BFA3EE", "#FBC52E", "#D9A066")
    )
  } else {
    list(
      bg = "#F4EFE6",       # BgLight
      text = "#1E1E1E",     # TextLight
      axis = "#666666",
      grid = "#DDD6C8",
      strip = "#E9E3D7",
      point = "#334A79",    # PrimaryLight
      line = "#B04A00",     # SecondaryLight
      fill = "#A9B6D3",
      palette = c("#334A79", "#D9660A", "#008080", "#B0006D",
                  "#5E8C1F", "#7851A9", "#C99700", "#8A5A2B")
    )
  }
}


#' Is `\\def\\darktheme` active in the document being compiled?
#'
#' @keywords internal
rnw_is_dark <- function() {
  file <- knitr::current_input(dir = TRUE)
  if (is.null(file) || !file.exists(file)) return(FALSE)
  lines <- sub("(?<!\\\\)%.*", "", readLines(file, warn = FALSE, encoding = "UTF-8"), perl = TRUE)
  # Only the preamble counts: the text itself may show this command as an example
  begin <- grep("\\begin{document}", lines, fixed = TRUE)
  if (length(begin)) lines <- lines[seq_len(begin[1] - 1)]
  any(grepl("\\def\\darktheme", lines, fixed = TRUE))
}
