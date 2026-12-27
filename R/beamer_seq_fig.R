#' Generate Beamer Slides with Sequential Figures and Optional Text
#'
#' This function generates a LaTeX Beamer file with slides that sequentially display figures.
#' Slides are saved in the specified output file within the default directory \code{my_input_tex/}
#' unless another path is provided.
#'
#' @param file Character. The filename for the output TeX file. Defaults to \code{"my_input_tex/output.tex"} if not provided.
#' @param title Character. The title for each slide, displayed at the top (ignored if \code{background = TRUE}).
#' @param figname Character. The base name of the figure files, with sequence numbers appended.
#' @param seq Integer vector. The sequence of figure numbers to include.
#' @param fullwidth Logical. Whether to use full paper width. If \code{TRUE}, \code{width} is in units of the paper width instead of the text width, and the figure starts at the left edge.
#' @param width Numeric. The width of the included figure, in units of text width (defaults to \code{1}).
#' @param trim Numeric vector. Specifies the trim values for the figure as \code{c(left, bottom, right, top)} in cm.
#' @param word Character. Optional text to include on each slide. Default is an empty string.
#' @param background Logical. If \code{TRUE}, uses the figure as a background template, with no title or other elements on each slide.
#'
#' @details This function produces slides in LaTeX format, saving them to a file within the \code{my_input_tex/} directory.
#' Each slide contains one figure, and if specified, a piece of text.
#'
#' @examples
#' \dontrun{
#' # Example usage with default file path
#' beamer_seq_fig(title = "Example Title", figname = "example-figure-", seq = 1:3)
#' 
#' # Specify a custom file and include optional text
#' beamer_seq_fig(file = "custom.tex", title = "Custom Title", figname = "custom-figure-", 
#'                seq = 1:5, word = "This is an important point.", background = FALSE)
#' }
#'
#' @return No return value. The function writes the file and prints the \verb{\\input} line for your slides.
#'
#' @seealso [insert_images()]
#' @export
beamer_seq_fig <- function(file = NULL, title, word = '', figname, seq, fullwidth = FALSE, width = 1, trim = c(0, 0, 0, 0), background = FALSE) {
  if(fullwidth){width_str='\\paperwidth'}  else{width_str='\\textwidth'}
  # Set default file path if not provided
  if (is.null(file)) {
    file <- "my_input_tex/output.tex"
  } else {
    file <- paste0("my_input_tex/", file)
  }
  
  # Ensure the default directory exists
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  
  # Clear or open the file in the specified or default directory
  cat("", file = file)
  
  # Convert trim values to a single string for LaTeX
  trim_str <- paste0(trim,'cm', collapse = " ")
  
  # Iterate over the sequence to create each frame
  for (i in seq) {
    if (background) {
      # Define the frame contents with background template for each figure
      frame_content <- paste0(
        "{\n",
        "\\usebackgroundtemplate{\\includegraphics[trim=", trim_str, ",clip,width=", 
        width, width_str, ']{',
        figname, i, "}}\n",
        "\\begin{frame}\n",
        if (i > min(seq)) "\\addtocounter{framenumber}{-1}\n" else "",
        "\\end{frame}\n}\n\n"
      )
    } else {
      # Define the frame contents without background template
      frame_content <- paste0(
        "\\begin{frame}\n",
        "\\frametitle{", title, "}\n",
        if (i > min(seq)) "\\addtocounter{framenumber}{-1}\n" else "",
        if (word != "") paste0(word,"\n") else "",
        ifelse(fullwidth, "\\hspace*{-\\beamerleftmargin}\n", ""), 
        ifelse(fullwidth, "","\\begin{center}\n"),
        "\\includegraphics[trim=", trim_str, ",clip,width=", width, width_str, "]{", 
        figname, i, "}\n",
        ifelse(fullwidth,"","\\end{center}\n"),
        "\\end{frame}\n\n"
      )
    }
    # Append to the file
    cat(frame_content, file = file, append = TRUE)
  }
  cat("\\input{",file,"}\n",sep='')
  #message("LaTeX code written to ", file)
}
