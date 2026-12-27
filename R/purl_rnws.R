#' Export the R Code of Rnw Files
#'
#' Saves the R code of each Rnw file in its own `.R` file, in a subfolder. Chunks with
#' `purl = FALSE` are left out. The code is divided into the sections of the slides, so that
#' it can be folded and browsed in the outline of RStudio.
#'
#' @param file_list A character vector containing the file paths to the Rnw files. If NULL
#'   (default), all Rnw files in the current folder are used.
#' @param output_dir Folder for the R files (default: '3R-codes'). It is created if it does
#'   not exist. R files of an earlier run are replaced; other files are not changed.
#' @param documentation 0 (default) for the code only, or 1 to write the name of each chunk
#'   above its code. See [knitr::purl()]. It is used only if `sections = FALSE`.
#' @param sections If TRUE (default), each `\section{}` of the Rnw file becomes an R code
#'   section (`# 1 Title ----`), and each chunk a subsection with its name
#'   (`## name ----`). Sections without code are left out, but they are counted. If FALSE,
#'   no headings are added.
#'
#' @return Invisibly returns the paths of the R files.
#'
#' @examples
#' \dontrun{
#'   purl_rnws()
#'   purl_rnws("lecture1.Rnw", output_dir = "R-Scripts")
#' }
#'
#' @seealso [compile_rnws()]
#' @export
purl_rnws <- function(file_list = NULL, output_dir = '3R-codes', documentation = 0,
                      sections = TRUE) {
  if (is.null(file_list)) {
    file_list <- list.files(pattern = "\\.Rnw$", ignore.case = TRUE)
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  r_files <- file.path(output_dir,
                       paste0(tools::file_path_sans_ext(basename(file_list)), ".R"))
  for (i in seq_along(file_list)) {
    knitr::purl(file_list[i], r_files[i], quiet = TRUE,
                documentation = if (sections) 1 else documentation)
    if (sections) {
      code <- add_code_sections(xfun::read_utf8(r_files[i]), xfun::read_utf8(file_list[i]))
      xfun::write_utf8(code, r_files[i])
    }
  }
  cat("Exported", length(r_files), "files to", output_dir, "\n")
  invisible(r_files)
}

# Replace the chunk headers written by knitr::purl(documentation = 1) with R code sections.
# code: lines of the R file; rnw: lines of the Rnw file
add_code_sections <- function(code, rnw) {
  chunks <- rnw_chunk_sections(rnw)
  is_header <- grepl("^## ----.*----$", code)
  current <- ""
  out <- lapply(seq_along(code), function(i) {
    if (!is_header[i]) return(code[i])
    label <- chunk_label(sub("-+$", "", sub("^## ----", "", code[i])))
    k <- match(label, chunks$label)
    title <- if (label == "" || is.na(k)) current else chunks$section[k]
    new_section <- title != current
    current <<- title
    c(if (new_section) c(paste("#", title, "----"), ""),
      paste("##", if (label == "") "unnamed chunk" else label, "----"))
  })
  as.character(unlist(out))
}

# The name of each chunk of a Rnw file and the section that it belongs to
rnw_chunk_sections <- function(rnw) {
  chunk_start <- "^\\s*<<(.*)>>=.*$"
  section_start <- "^\\s*\\\\section\\*?\\s*(\\[[^]]*\\])?\\s*(\\{((?:[^{}]|(?2))*)\\}).*$"
  label <- section <- character()
  current <- ""
  n <- 0
  in_chunk <- FALSE
  for (line in rnw) {
    if (grepl(chunk_start, line)) {
      in_chunk <- TRUE
      label <- c(label, chunk_label(sub(chunk_start, "\\1", line)))
      section <- c(section, current)
    } else if (in_chunk) {
      if (grepl("^\\s*@\\s*(%.*)?$", line)) in_chunk <- FALSE
    } else if (grepl(section_start, line, perl = TRUE)) {
      n <- n + 1
      current <- paste(n, plain_title(sub(section_start, "\\3", line, perl = TRUE)))
    }
  }
  list(label = label, section = section)
}

# The chunk name in a chunk header such as "name, echo=FALSE"; "" if there is none
chunk_label <- function(params) {
  first <- trimws(sub(",.*$", "", params))
  if (!grepl("=", first)) return(first)
  if (!grepl("^label\\s*=", first)) return("")
  gsub("[\"']", "", trimws(sub("^label\\s*=", "", first)))
}

# A LaTeX title as plain text
plain_title <- function(x) {
  x <- gsub("``|''", "\"", x)
  x <- gsub("\\\\([&%$#_ ])", "\\1", x)
  x <- gsub("\\\\[a-zA-Z]+\\s*\\{", "", x)    # \textbf{a} -> a
  x <- gsub("\\\\([a-zA-Z]+)", "\\1", x)      # \sigma -> sigma
  x <- gsub("[{}$]", "", x)
  x <- gsub("--+", "-", x)
  trimws(gsub("\\s+", " ", x))
}
