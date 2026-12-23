# utils functions #######################
# whether to write results as-is?
output_asis <- function(x, options) {
  # Returns TRUE if output should be suppressed based on conditions
  is_blank(x) || options$results == "asis" #|| options$echo == FALSE
}
is_blank = function(x) {
  if (length(x)) all(grepl('^\\s*$', x)) else TRUE
}

# collapse by \n
one_string = function(x, ...){
  paste(x, ..., collapse = '\n')
}


# define a color variable in TeX
color_def = function(col, variable = 'shadecolor') {
  if (all(is.na(col))) return('')  # no LaTeX code when color is NA
  x = if (length(col) == 1L) sc_split(col) else col
  if ((n <- length(x)) != 3L) {
    if (n == 1L) x = drop(grDevices::col2rgb(x) / 255) else {
      x = switch(variable, shadecolor = rep(.97, 3), fgcolor = rep(0, 3))
      warning("the color '", col, "' is invalid;",
              'using default color...',
              'see https://yihui.org/knitr/options/')
    }
  }
  if (length(x) != 3L) stop('invalid color:', col)
  if (is.numeric(x)) x = round(x, 3L)
  xfun::decimal_dot(
    sprintf('\\definecolor{%s}{rgb}{%s, %s, %s}', variable, x[1], x[2], x[3])
  )
}

# split by semicolon or colon
sc_split = function(string) {
  if (is.call(string)) string = eval(string)
  if (is.numeric(string) || length(string) != 1L) return(string)
  trimws(strsplit(string, ';|,')[[1]])
}

# is tikz device without externalization?
is_tikz_dev = function(options) {
  'tikz' %in% options$dev && !options$external
}

.rm.empty.envir = function(x) {
  # Remove empty `kframe` environments, including optional `\scriptsize` or similar commands
  x = gsub('\\\\begin\\{(kframe)\\}(?:\\\\\\w+)?\\s*\\\\end\\{\\1\\}', '', x)
  
  # Remove empty `verbatim` or `alltt` environments
  gsub('\\\\end\\{(verbatim|alltt)\\}\\s*\\\\begin\\{\\1\\}[\n]?', '', x)
}
write_utf8<-function (text, con, ...) 
{
  if (is.null(text)) 
    text = character(0)
  if (identical(con, "")) {
    cat(text, sep = "\n", file = con)
  }
  else {
    opts = options(encoding = "native.enc")
    on.exit(options(opts), add = TRUE)
    writeLines(enc2utf8(text), con, ..., useBytes = TRUE)
  }
}

# Text of the numbers in \Sexpr{} and in inline code of R Markdown. Whole numbers
# get no decimals. Numbers that would be rounded to zero get two significant
# digits and a power of ten.
format_inline <- function(x, digits = 3, latex = FALSE) {
  if (!is.numeric(x)) return(as.character(x))
  vapply(unname(x), function(v) {
    if (!is.finite(v)) return(as.character(v))
    if (v == round(v) && abs(v) < 1e15) return(sprintf("%.0f", v))
    if (abs(v) >= 0.5 * 10^-digits) return(sprintf(paste0("%.", digits, "f"), v))
    parts <- strsplit(sprintf("%.1e", v), "e", fixed = TRUE)[[1]]
    if (!latex) return(paste0(parts[1], "e", as.integer(parts[2])))
    sprintf("\\ensuremath{%s\\times 10^{%d}}", parts[1], as.integer(parts[2]))
  }, character(1))
}
