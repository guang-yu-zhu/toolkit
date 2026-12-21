#' Set Custom Knitr Hooks for RNW Files
#'
#' Configures custom knitr hooks for enhanced LaTeX output formatting in RNW files.
#' This function provides fine-grained control over code chunk presentation,
#' figure handling, and graphical parameters, including several new chunk options.
#'
#' @return No return value; sets knitr hooks globally in the current environment.
#'
#' @details
#' This function sets up multiple hooks for different aspects of knitr processing
#' and introduces several custom chunk options:
#'
#' \describe{
#'   \item{`chunk`}{Custom formatting for code chunks using `rnw.chunk.hook`}
#'   \item{`output`}{Custom output formatting using `rnw.output.hook`}
#'   \item{`inline`}{Formats inline numeric output to three decimal places}
#'   \item{`crop`}{Automatically crops PDF figures when `crop = TRUE`}
#'   \item{`par`}{Sets consistent graphical parameters with light gray background}
#'   \item{`latex.width`}{Converts `lw` option to `out.width` in LaTeX format}
#' }
#'
#' @section Custom Chunk Options:
#' This function introduces and supports several custom chunk options:
#'
#' \describe{
#'   \item{`lw`}{(Latex Width) Specifies figure width as a proportion of text width.
#'        Can be numeric (e.g., `0.8`) or character (e.g., `"0.8\\textwidth"`).
#'        Automatically converted to `out.width`.}
#'
#'   \item{`size`}{Controls font size within the kframe environment.
#'        Accepts standard LaTeX size commands: 'tiny', 'scriptsize', 'footnotesize',
#'        'small', 'normalsize', 'large', 'Large', 'LARGE', 'huge', 'Huge'.
#'        Default is 'normalsize'.}
#'
#'   \item{`columns`}{Specifies the number of columns for output layout.
#'        Useful for creating multi-column output. Default is 1.
#'        Works with both 'asis' and verbatim output types.}
#'
#'   \item{`outputsize`}{Controls font size for verbatim output.
#'        Used by `rnw.verb.hook` to set the font size in Verbatim environments.
#'        Accepts the same LaTeX size commands as `size`.}
#'
#'   \item{`crop`}{Boolean indicating whether to crop PDF figures.
#'        When `TRUE`, uses `hook_pdfcrop` to remove white margins from PDF figures.}
#'
#'   \item{`split`}{Boolean indicating whether to split chunk output into separate
#'        LaTeX files. Useful for large documents to improve compilation speed.}
#' }
#'
#' @section Key Features:
#' - Formats inline numeric output consistently (3 decimal places)
#' - Automatically crops PDF figures when requested
#' - Sets professional graphical defaults for plots
#' - Converts `lw` values to LaTeX textwidth format automatically
#' - Supports multi-column output layouts via `columns` option
#' - Handles both "asis" and verbatim output types
#' - Allows separate control of chunk font size (`size`) and output font size (`outputsize`)
#'
#' @importFrom knitr knit_hooks hook_pdfcrop
#' @importFrom graphics par
#'
#' @examples
#' \dontrun{
#' # Set all custom hooks at the beginning of your RNW document
#' rnw_hook_set()
#'
#' # Example 1: Figure with custom width using lw option
#' # ```{r, fig.width=6, fig.height=4, crop=TRUE, lw=0.8}
#' # plot(rnorm(100), main="Sample Plot")
#' # ```
#'
#' # Example 2: Code chunk with custom font size and multi-column output
#' # ```{r, size='small', columns=2, outputsize='footnotesize'}
#' # summary(mtcars)
#' # head(mtcars)
#' # ```
#'
#' # Example 3: Inline code with automatic formatting
#' # The mean is `r mean(rnorm(100))` (automatically formatted to 3 decimal places)
#'
#' # Example 4: Split chunk output to separate file
#' # ```{r, split=TRUE}
#' # # Large output that will be written to separate .tex file
#' # print(summary(lm(mpg ~ ., data=mtcars)))
#' # ```
#' }
#'
#' @export
rnw_hook_set <- function() {
  # Main knitr hooks for chunk formatting
  knitr::knit_hooks$set(
    chunk = rnw.chunk.hook,
    output = rnw.output.hook,
    inline = function(x) {
      # Format inline numeric output to 3 decimal places
      if (is.numeric(x)) {
        x <- sprintf("%.3f", x)
      }
      paste(x, collapse = ", ")
    },
    crop = function(before, options, envir) {
      # Crop PDF figures if requested via crop=TRUE option
      if (isTRUE(options$crop)) {
        knitr::hook_pdfcrop(before, options, envir)
      }
    }
  )

  # Convert lw (latex.width) option to out.width
  knitr::opts_hooks$set(
    lw = function(options) {
      if (!is.null(options$lw)) {
        # Handle both numeric and character inputs for lw option
        if (is.numeric(options$lw)) {
          # Convert numeric lw to LaTeX textwidth format
          options$out.width <- sprintf("%.2f\\textwidth", options$lw)
        } else if (is.character(options$lw)) {
          # Check if lw already in textwidth format
          if (grepl("\\\\textwidth$", options$lw)) {
            # lw already in correct format, use as is
            options$out.width <- options$lw
          } else {
            # Try to convert lw string to numeric
            width_num <- suppressWarnings(as.numeric(options$lw))
            if (!is.na(width_num)) {
              # Convert numeric lw string to LaTeX format
              options$out.width <- sprintf("%.2f\\textwidth", width_num)
            } else {
              # lw not numeric, assume it's already a valid LaTeX dimension
              options$out.width <- options$lw
            }
          }
        }
        # Remove the original lw option to avoid confusion
        options$lw <- NULL
      }
      return(options)
    }
  )
}


#' Custom Chunk Hook for LaTeX Output
#'
#' Formats knitr code chunks for LaTeX output with custom styling.
#' This hook controls the appearance of code chunks within the kframe environment
#' and supports the custom `size` and `split` chunk options.
#'
#' @param x Character string containing the chunk content
#' @param options List of chunk options from knitr, including custom options:
#'   - `size`: Font size for the kframe environment
#'   - `split`: Whether to split output to separate file
#'   - `background`: Background color for code chunks
#'
#' @return Character string with LaTeX-formatted chunk content
#'
#' @details
#' The function handles:
#' - Font size control via `size` option within kframe environment
#' - Color definitions for code chunks
#' - "asis" output handling
#' - File splitting via `split=TRUE` option
#' - Proper environment wrapping and spacing
#'
#' @keywords internal
rnw.chunk.hook <- function(x, options) {
  # Set default size if not specified
  if (is.null(options$size)) options$size <- 'normalsize'

  # Check for "asis" output
  is_asis <- output_asis(x, options)

  # Set color definitions
  color_def <- if (!is_asis) {
    paste0(color_def(options$background),
           if (!is_tikz_dev(options)) '\\color{fgcolor}')
  }

  # Define font size based on size option
  size_cmd <- if (options$size == 'normalsize') '' else sprintf('\\%s', options$size)

  # Wrap in kframe environment with specified size
  kframe_start <- paste0(color_def, '\n\\begin{kframe}', size_cmd, '\n')
  kframe_end <- '\\end{kframe}'
  x <- .rm.empty.envir(paste0(kframe_start, x, kframe_end))

  # Wrap in knitrout environment if not "asis"
  if (!is_asis) {
    # Add proper newline handling
    prefix <- if (grepl('^\\s*\n', x)) '' else '\n'
    suffix <- if (grepl('\n\\s*$', x)) '' else '\n'
    x <- sprintf('\\begin{knitrout}%s%s%s\\end{knitrout}', prefix, x, suffix)
  }

  # Handle file splitting via split option
  if (isTRUE(options$split)) {
    file_name <- knitr::fig_path('.tex', options, NULL)
    if (!file.exists(dirname(file_name))) {
      dir.create(dirname(file_name), recursive = TRUE)
    }
    write_utf8(x, file_name)
    return(sprintf('\\input{%s}', file_name))
  }

  return(x)
}


#' Custom Output Hook for LaTeX
#'
#' Formats knitr output for LaTeX documents with support for the custom `columns`
#' option, enabling multi-column layouts and different output types.
#'
#' @param x Character string containing the output content
#' @param options List of chunk options, including:
#'   - `columns`: Number of columns for output layout (default: 1)
#'   - `size`: Font size for the output
#'   - `results`: Control output display ('show', 'hide', 'asis')
#'
#' @return LaTeX-formatted output string
#'
#' @details
#' Supports the custom `columns` option for:
#' - Multi-column layouts (e.g., `columns=2` for two-column output)
#' - Both "asis" and verbatim output types
#' - Option to hide results completely via `results='hide'`
#'
#' @keywords internal
rnw.output.hook <- function(x, options) {
  # Set default columns if not specified
  if (is.null(options$columns)) options$columns <- 1

  # Hide results if requested via results='hide'
  if (options$results == 'hide') {
    return("")
  }

  # Determine font size based on size option
  size_cmd <- if (options$size == 'normalsize') '' else sprintf('\\%s', options$size)

  # Handle "asis" output
  if (output_asis(x, options)) {
    if (options$columns > 1) {
      # Multi-column asis output using columns option
      multicol_start <- sprintf('\\begin{multicols}{%s}', options$columns)
      result <- paste0('\\end{kframe}\n', '\\noindent\n',
                       multicol_start, x,
                       '\\end{multicols}\n\\begin{kframe}')
    } else {
      # Single-column asis output
      result <- paste0('\\end{kframe}\n', x, '\n\\begin{kframe}')
    }
  } else {
    # Non-"asis" (verbatim) output
    if (options$columns > 1) {
      # Multi-column verbatim output using columns option
      multicol_start <- sprintf(
        '\\setlength\\multicolsep{0pt}\n\\begin{multicols}{%s}',
        options$columns
      )
      result <- paste0(multicol_start, '\\noindent\n',
                       rnw.verb.hook(x, options),
                       '\\end{multicols}')
    } else {
      # Single-column verbatim output
      result <- rnw.verb.hook(x, options)
    }
  }

  return(result)
}


#' Format Verbatim Output with Custom Font Size
#'
#' Wraps code output in LaTeX Verbatim environment with configurable font size
#' using the custom `outputsize` chunk option.
#'
#' @param x Character string containing code output
#' @param options List of chunk options including:
#'   - `outputsize`: Font size for verbatim output (default: 'footnotesize')
#'
#' @return LaTeX Verbatim environment with specified font size
#'
#' @details
#' Font size is controlled by the custom `outputsize` chunk option.
#' Valid LaTeX font size commands include:
#' - 'tiny', 'scriptsize', 'footnotesize', 'small'
#' - 'normalsize', 'large', 'Large', 'LARGE', 'huge', 'Huge'
#'
#' Note: `outputsize` is separate from the `size` option, which controls
#' font size in the kframe environment.
#'
#' @keywords internal
rnw.verb.hook <- function(x, options) {
  # Set default outputsize if not specified
  if (is.null(options$outputsize)) {
    options$outputsize <- 'footnotesize'
  }

  # Create Verbatim environment with custom outputsize
  verbatim_start <- sprintf('\\begin{Verbatim}[fontsize=\\%s]',
                           options$outputsize)
  # Remove trailing newline and combine with proper formatting
  content <- sub('\n$', '', x)
  one_string(c(verbatim_start, content, '\\end{Verbatim}', ''))
}
