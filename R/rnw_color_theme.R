#' Set Rnw plot theme for Beamer presentations
#'
#' One-parameter function with comprehensive color settings for Beamer slides.
#' Sets ggplot2 theme and configures knitr hooks for base R graphics.
#'
#' @param dark Logical. TRUE for dark theme, FALSE for light theme.
#'             Default is FALSE.
#'
#' @return Invisibly returns a list with theme settings.
#'
#' @details
#' This function sets:
#' 1. ggplot2 theme with appropriate colors
#' 2. knitr hooks to automatically set base R graphics parameters for each code chunk
#' 3. Code chunk background color via knitr options
#'
#' Note: For base R graphics, parameters are set via knitr hooks and only
#' take effect when compiling .Rnw documents.
#'
#' @examples
#' \dontrun{
#' rnw_color_theme(dark = FALSE)  # Light theme
#' rnw_color_theme(dark = TRUE)   # Dark theme
#' }
#'
#' @importFrom ggplot2 theme_bw theme element_rect element_text theme_set update_geom_defaults
#' @importFrom ggplot2 element_line
#' @importFrom grDevices palette colorRampPalette
#' @importFrom knitr knit_hooks opts_chunk opts_knit
#' @export
rnw_color_theme <- function(dark = FALSE) {
  knitr::opts_knit$set(out.format = "latex")

  # Define comprehensive colors based on theme
  if (dark) {
    # Dark theme colors
    colors <- list(
      bg = "#1A3A42",           # 和谐统一 - 稍亮的墨绿，层次分明
      #bg = "#2C3E50",           # 现代简约 - 深蓝灰，突出图片内容
      #bg = "#0A1A1F",           # 低调衬底 - 接近黑色，强力聚焦内容
      text = "#F0F0F0",         # Light gray text
      axis = "#AAAAAA",         # Medium-light gray axes
      grid = "#3A3A3A",         # Dark grid lines
      # Default plot colors (high contrast on dark background)
      point = "#4FC3F7",        # Light blue points
      line = "#81C784",         # Light green lines
      fill = "#2A2A2A",         # Dark gray fill
      fill2 = "#3A3A3A",        # Slightly lighter fill
      # Color palette for multiple series
      palette = c("#4FC3F7", "#81C784", "#FFB74D", "#E57373",
                  "#9575CD", "#4DB6AC", "#FF8A65", "#7986CB")
    )
    base_size <- 11
    knitr::knit_theme$set("solarized-dark")

  } else {
    # Light theme colors
    colors <- list(
      bg = "#FCF4E0",           # solarized-light
      #FEF8EC
      text = "#222222",         # Dark gray text
      axis = "#666666",         # Medium gray axes
      grid = "#D0D0D0",         # Light grid lines
      # Default plot colors (high contrast on light background)
      point = "#2196F3",        # Blue points
      line = "#4CAF50",         # Green lines
      fill = "#E0E0E0",         # Light gray fill
      fill2 = "#FFFFFF",        # White fill
      # Color palette for multiple series
      palette = c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3",
                  "#FF7F00", "#FFFF33", "#A65628", "#F781BF")
    )
    base_size <- 11
    knitr::knit_theme$set("solarized-light")
    #knitr::opts_chunk$set(background = "#FCF4E0")
  }

  # 0. Set knitr code chunk background
  # knitr::opts_chunk$set(background = colors$code_bg)

  # 1. Set ggplot2 theme (always works)
  beamer_theme <- ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      # Backgrounds
      plot.background = ggplot2::element_rect(fill = colors$bg, color = NA),
      panel.background = ggplot2::element_rect(fill = colors$bg, color = NA),
      legend.background = ggplot2::element_rect(fill = colors$bg, color = NA),
      legend.key = ggplot2::element_rect(fill = colors$fill, color = NA),

      # Text colors
      text = ggplot2::element_text(color = colors$text),
      title = ggplot2::element_text(color = colors$text, face = "bold"),
      axis.text = ggplot2::element_text(color = colors$text),
      legend.text = ggplot2::element_text(color = colors$text),
      legend.title = ggplot2::element_text(color = colors$text, face = "bold"),

      # Grid and lines
      panel.grid.major = ggplot2::element_line(color = colors$grid, linewidth = 0.5),
      panel.grid.minor = ggplot2::element_line(color = colors$grid, linewidth = 0.25),
      axis.line = ggplot2::element_line(color = colors$axis, linewidth = 0.5),
      axis.ticks = ggplot2::element_line(color = colors$axis),

      # Beamer optimizations
      plot.title = ggplot2::element_text(size = ggplot2::rel(1.2)),
      plot.subtitle = ggplot2::element_text(size = ggplot2::rel(1.1)),
      legend.position = "bottom",
      legend.box.spacing = ggplot2::unit(0.2, "cm")
    )

  ggplot2::theme_set(beamer_theme)

  # 2. Update default ggplot2 geom colors
  ggplot2::update_geom_defaults("point", list(
    color = colors$point,
    fill = colors$point,
    size = 1.5,
    alpha = 0.8
  ))

  ggplot2::update_geom_defaults("line", list(
    color = colors$line,
    linewidth = 1.5,
    alpha = 0.8
  ))

  ggplot2::update_geom_defaults("bar", list(
    fill = colors$fill,
    color = colors$axis,
    linewidth = 0.5,
    alpha = 0.8
  ))

  ggplot2::update_geom_defaults("area", list(
    fill = colors$fill,
    color = colors$axis,
    alpha = 0.6
  ))

  ggplot2::update_geom_defaults("smooth", list(
    color = colors$line,
    fill = colors$fill,
    linewidth = 1.5,
    alpha = 0.3
  ))

  ggplot2::update_geom_defaults("boxplot", list(
    fill = colors$fill,
    color = colors$axis,
    linewidth = 0.5,
    alpha = 0.8
  ))

  ggplot2::update_geom_defaults("histogram", list(
    fill = colors$fill,
    color = colors$axis,
    linewidth = 0.5,
    alpha = 0.8
  ))

  # 3. Set knitr hook for base R graphics (only for .Rnw compilation)
  knitr::knit_hooks$set(
    par = function(before, options, envir) {
      if (before && !is.null(options$fig.show) && options$fig.show != 'none') {
        # 直接设置图形参数，不检查 format
        graphics::par(
          bg = colors$bg,
          fg = colors$text,
          col = colors$point,
          col.axis = colors$text,
          col.lab = colors$text,
          col.main = colors$text,
          col.sub = colors$text,
          mar = c(3, 3, 1, 1),
          cex.lab = 1.1,
          cex.axis = 1.1,
          cex.main = 1.1,
          mgp = c(1.5, 0.5, 0),
          tcl = -0.3,
          pch = 16,
          lwd = 1
        )
      }
    }
  )

  # 4. Store color palette globally (for manual use)
  grDevices::palette(colors$palette)

  # 5. Store theme info globally
  assign(".rnw_theme_colors", colors, envir = .GlobalEnv)
  assign(".rnw_current_theme", dark, envir = .GlobalEnv)

  # 6. Create helper functions
  get_theme_colors <- function(n = 4) {
    if (n <= length(colors$palette)) {
      return(colors$palette[1:n])
    } else {
      return(grDevices::colorRampPalette(colors$palette)(n))
    }
  }

  # Return invisibly
  invisible(list(
    dark_mode = dark,
    colors = colors,
    ggplot_theme = beamer_theme,
    base_size = base_size,
    get_colors = get_theme_colors,
    knitr_hook_active = TRUE
  ))
}


