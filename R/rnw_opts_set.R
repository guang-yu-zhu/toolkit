#' Set Global and knitr Options for RNW Files
#'
#' The `rnw_opts_set` function sets global R options and configures `knitr` options
#' for formatting and path management, tailored for compiling `.rnw` files.
#'
#' @param doc_name Character string specifying the document name for organizing
#'   figures and cache. If NULL (default), the function attempts to determine
#'   the name automatically from the input file. Provide a name when calling
#'   from console/script to avoid errors.
#' @param create_dirs Logical indicating whether to create figure and cache
#'   directories. Default is TRUE.
#' @param width Largest number of characters in a line of printed output.
#'   Default is 90: a full-width 16:9 slide holds 93 characters in
#'   `footnotesize`, and `## ` takes three of them.
#' @param width.cutoff Where `tidy = TRUE` starts to break long code. Default is
#'   70. It is not a strict limit: lines can be about 10 characters longer. For
#'   a strict limit, wrap the number in `I()`, for example `I(40)` in a chunk
#'   that sits in a half-width column.
#'
#' @details
#' This function configures:
#' - Global R options for numeric formatting, console width, and significant figures.
#' - `knitr` options including aliases for figure dimensions, chunk formatting, figure paths,
#'   caching, and figure alignment.
#' - `cache = FALSE`: every chunk runs each time. For a slow chunk, set
#'   `cache = TRUE` in that chunk. To cache all chunks, call
#'   `knitr::opts_chunk$set(cache = TRUE)` after this function.
#' - `autodep = TRUE`: when a cached chunk changes, the later cached chunks that use
#'   its objects run again. Chunks without a cache and data files are not tracked.
#'   Name what a cached chunk depends on in `cache.extra`, for example
#'   `cache.extra = dat` or `cache.extra = tools::md5sum("data.csv")`, or delete
#'   the cache folder after a change.
#' - Specific paths for figures and cache, creating directories if they don't exist.
#'
#' @note
#' When calling this function from a console or script (not during knitting),
#' you should provide a `doc_name` parameter, as `knitr::current_input()` returns
#' NULL outside of the knitting process.
#'
#' @importFrom knitr set_alias opts_knit opts_chunk opts_hooks current_input
#' @importFrom formatR tidy_source
#' @importFrom tools file_path_sans_ext
#'
#' @examples
#' \dontrun{
#'   # During knitting in an Rnw file, call without arguments:
#'   rnw_opts_set()
#'
#'   # From console/script, provide document name:
#'   rnw_opts_set(doc_name = "my_analysis")
#' }
#' @export
rnw_opts_set <- function(doc_name = NULL, create_dirs = TRUE,
                         width = 90, width.cutoff = 75) {

  # Set global options for output formatting ####
  options(
    scipen = 1,           # Disable scientific notation
    digits = 4,           # Number of significant digits
    pillar.sigfig = 4,    # Significant figures for pillar
    width = width         # Width for console output
  )

  # Set options for knitr ####
  knitr::set_alias(h = 'fig.height', w = 'fig.width')  # Alias for figure dimensions
  knitr::opts_knit$set(
    concordance = FALSE,
    latex.tilde = r"(\hlopt{\tildemid})"  # Custom tilde for Latex output
  )

  # Determine document name for paths ####
  if (is.null(doc_name)) {
    # Try to get from knitr during knitting
    infile <- knitr::current_input()

    if (!is.null(infile)) {
      # During knitting - use the actual input file name
      doc_name <- tools::file_path_sans_ext(basename(infile))
    } else {
      # Not during knitting - try to get from command line or use generic name
      args <- commandArgs(trailingOnly = FALSE)
      file_arg <- args[grepl("^--file=", args)]

      if (length(file_arg) > 0) {
        # Extract from command line argument
        doc_name <- tools::file_path_sans_ext(
          basename(sub("^--file=", "", file_arg))
        )
      } else {
        # Last resort: use working directory name or generic
        warning(
          "Cannot determine document name automatically. ",
          "Using 'unnamed_document' for paths. ",
          "Consider providing 'doc_name' parameter when calling from console."
        )
        doc_name <- "unnamed_document"
      }
    }
  }

  # Define figure and cache paths ####
  fig.path <- file.path('fig', doc_name, '')  # Add trailing slash
  cache.path <- file.path('cache', doc_name, '')  # Add trailing slash

  # Create directories if requested ####
  if (create_dirs) {
    # recursive = TRUE also creates fig/ and cache/
    dir.create(fig.path, recursive = TRUE, showWarnings = FALSE)
    dir.create(cache.path, recursive = TRUE, showWarnings = FALSE)
  }

  # Set chunk options for knitr ####
  knitr::opts_chunk$set(
    comment = "##",                  # Set comment character for code chunks
    par = TRUE,                      # Run the par hook of rnw_color_theme() (base graphics)
    message = FALSE,                 # Suppress messages
    warning = FALSE,                 # Suppress warnings
    error = 0,                       # Keep evaluating after errors
    split = TRUE,                    # Write each chunk to its own .tex file
    include = TRUE,                  # Include chunk output in final document
    cache = FALSE,                   # No caching, unless a chunk sets cache = TRUE
    autodep = TRUE,                  # Rerun cached chunks when the objects they use change
    fig.path = fig.path,             # Set figure path
    cache.path = cache.path,         # Set cache path
    fig.align = 'center',            # Center figures
    fig.pos = 'htbp',                # Figure placement
    fig.height = 4,                  # Default figure height
    fig.width = 7,                   # Default figure width
    out.width = "0.6\\linewidth",    # Output width in LaTeX (more reliable than 'lw')
    fig.show = 'hold',               # Hold figures until all are plotted
    size = 'scriptfoot',           # Font size of code
    outputsize = 'scriptfoot',     # Font size of output
    tidy = TRUE,                     # Tidy up code, with the formatR package
    tidy.opts = list(
      width.cutoff = width.cutoff,   # Break long lines of code
      arrow = TRUE,                  # Enable arrow for tidy
      blank = FALSE                  # Disable blank lines
    ),
    dev = 'pdf',                     # Set default device
    dev.args = list(pdf = list(useDingbats = FALSE)),  # PDF device args
    crop = TRUE,                     # Crop white margins of PDF figures
    columns = 1                      # Number of columns for output
  )

  # autodep parses the code even when it is not run. Skip chunks with
  # eval = FALSE: they may show something that is not R, such as a YAML header.
  knitr::opts_hooks$set(
    eval = function(options) {
      if (isFALSE(options$eval)) options$autodep <- FALSE
      options
    }
  )

  # Return invisibly for chaining or inspection
  invisible(list(
    doc_name = doc_name,
    fig.path = fig.path,
    cache.path = cache.path,
    created_dirs = create_dirs
  ))
}
