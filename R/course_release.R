#' Release a Version of a Course on GitHub
#'
#' Saves the current state of a course as a version: a git tag and a GitHub
#' release with the PDF files of the slides. Run it from any folder inside the
#' git repository of the course, for example from the slides project.
#'
#' The function does these steps:
#' \enumerate{
#'   \item It stops if some changes are not committed, if the tag is already used
#'     for another commit, or if the GitHub command line tool `gh` is not ready.
#'   \item It copies the shared LaTeX folder `head` into `head_snapshot`, because
#'     `head` is not part of the repository. It writes the date, the R version
#'     and the toolkit version to `VERSION.md`.
#'   \item It commits these files, makes the tag, and pushes both.
#'   \item It makes a GitHub release and adds the PDF files.
#' }
#' If a step fails, for example because there is no internet connection, solve
#' the problem and run the same command again. It continues where it stopped.
#'
#' The release contains the PDF files that have an `.Rnw` file with the same name
#' in a folder whose name ends in `Slides`. Exams, quizzes and other PDF files are
#' never added, unless you name them in `files`.
#'
#' To compile an old version later, download it and put its `head_snapshot`
#' where `head` was, that is, next to the folder of the course.
#'
#' @param version Name of the version, for example `"2027-spring"`. The tag is
#'   `v2027-spring`.
#' @param message Title of the release. The default is the name of the
#'   repository and the version.
#' @param files More files for the release, such as the syllabus. Paths are
#'   relative to the current folder.
#' @param head_dir The shared LaTeX folder. The default is the folder `head` next
#'   to the folder of the course. Use `NULL` to skip the copy.
#' @param release Make a GitHub release? With `FALSE`, only the tag is pushed.
#' @param dry_run If `TRUE`, only show what would happen. Nothing is changed.
#' @return Invisibly, a list with the tag and the files of the release.
#' @seealso [git_commit_push()], [git_tag_push()]
#' @examples
#' \dontrun{
#'   course_release("2027-spring", dry_run = TRUE)   # look first
#'   course_release("2027-spring", "STA 308, Spring 2027",
#'                  files = "../27-Spring/Syllabus-STA308-27Spring.pdf")
#' }
#' @export
course_release <- function(version, message = NULL, files = NULL,
                           head_dir = "head", release = TRUE, dry_run = FALSE) {
  if (!is.character(version) || length(version) != 1 ||
      !grepl("^[0-9A-Za-z][0-9A-Za-z._-]*$", version)) {
    stop("`version` must be one name such as \"2027-spring\", without spaces.", call. = FALSE)
  }
  tag <- if (grepl("^v[0-9]", version)) version else paste0("v", version)

  root <- run_git(c("rev-parse", "--show-toplevel"), error = "This folder is not in a git repository.")
  extra <- character()
  if (length(files)) {
    missing <- files[!file.exists(files)]
    if (length(missing)) stop("File not found: ", paste(missing, collapse = ", "), call. = FALSE)
    extra <- normalizePath(files)
  }
  if (!is.null(head_dir)) {
    if (identical(head_dir, "head")) head_dir <- file.path(dirname(root), "head")
    if (!dir.exists(head_dir)) {
      stop("The folder ", head_dir, " does not exist. Set `head_dir`, or use NULL to skip it.", call. = FALSE)
    }
    head_dir <- normalizePath(head_dir)
  }
  old <- setwd(root)
  on.exit(setwd(old), add = TRUE)
  if (is.null(message)) message <- paste(basename(root), version)

  ## ---- check everything before anything is changed
  problems <- character()
  changes <- run_git(c("status", "--porcelain"))
  if (length(changes)) {
    problems <- c(problems, paste0("These changes are not committed. Run git_commit_push() first.\n",
                                   paste0("    ", utils::head(changes, 15), collapse = "\n"),
                                   if (length(changes) > 15) paste0("\n    ... and ", length(changes) - 15, " more")))
  }
  if (!length(run_git(c("branch", "--show-current")))) {
    problems <- c(problems, "You are not on a branch. Check out your branch first.")
  }
  has_tag <- length(run_git(c("tag", "--list", tag))) > 0
  if (has_tag && !identical(run_git(c("rev-parse", paste0(tag, "^{commit}"))), run_git(c("rev-parse", "HEAD")))) {
    problems <- c(problems, paste0("The tag ", tag, " already exists for an older commit. Choose another version."))
  }
  gh <- if (release) find_gh() else ""
  if (release) {
    if (!nzchar(gh)) {
      problems <- c(problems, "The GitHub command line tool is missing. In the Terminal, run: brew install gh")
    } else if (!run_ok(gh, c("auth", "status"))) {
      problems <- c(problems, "gh is not logged in. In the Terminal, run: gh auth login")
    }
  }

  pdf <- if (release) find_slide_pdfs(root) else list(files = character(), missing = character(), old = character())
  assets <- unique(c(pdf$files, extra))
  same <- unique(basename(assets)[duplicated(basename(assets))])
  if (length(same)) {
    problems <- c(problems, paste("Two files of the release have the same name:", paste(same, collapse = ", ")))
  }

  cat("Course:  ", root, "\nTag:     ", tag, "\nTitle:   ", message, "\n", sep = "")
  if (!is.null(head_dir)) cat("head:    ", head_dir, " -> head_snapshot\n", sep = "")
  if (release) {
    cat("Release: ", length(assets), " files\n", sep = "")
    if (length(assets)) cat(paste0("  ", basename(assets), collapse = "\n"), "\n", sep = "")
  }
  if (length(pdf$missing)) {
    warning("These slides have no PDF and are left out: ", paste(pdf$missing, collapse = ", "), call. = FALSE)
  }
  if (length(pdf$old)) {
    warning("These PDF files are older than their .Rnw files. Compile them first: ",
            paste(pdf$old, collapse = ", "), call. = FALSE)
  }
  if (dry_run) {
    if (length(problems)) cat("\nTo solve first:\n", paste0("- ", problems, collapse = "\n"), "\n", sep = "")
    cat("\nThis was a dry run. Nothing was changed.\n")
    return(invisible(list(tag = tag, files = assets, problems = problems)))
  }
  if (length(problems)) stop(paste(problems, collapse = "\n"), call. = FALSE)

  ## ---- commit and tag
  if (!has_tag) {
    added <- "VERSION.md"
    if (!is.null(head_dir)) {
      copy_head(head_dir, file.path(root, "head_snapshot"))
      added <- c(added, "head_snapshot")
    }
    writeLines(version_text(tag, message, !is.null(head_dir)), "VERSION.md")
    # -f: the .gitignore of a course often ignores PDF and other file types
    run_git(c("add", "-A", "-f", "--", added), error = "git could not add the files.")
    if (!run_ok("git", c("diff", "--cached", "--quiet"))) {
      run_git(c("commit", "-m", message), error = "git could not commit.")
    }
    run_git(c("tag", "-a", tag, "-m", message), error = "git could not make the tag.")
  }
  again <- "\nThe tag is saved on this computer. Solve the problem and run the same command again."
  run_git(c("push", "origin", "HEAD"), error = paste0("git could not push the commit.", again))
  run_git(c("push", "origin", paste0("refs/tags/", tag)), error = paste0("git could not push the tag.", again))

  ## ---- release on GitHub
  if (release) {
    if (run_ok(gh, c("release", "view", tag))) {
      cat("The release already exists. Its files are updated.\n")
      if (length(assets)) {
        run_cmd(gh, c("release", "upload", tag, assets, "--clobber"), error = paste0("gh could not upload the files.", again))
      }
    } else {
      notes <- tempfile(fileext = ".md")
      on.exit(unlink(notes), add = TRUE)
      file.copy("VERSION.md", notes)
      out <- run_cmd(gh, c("release", "create", tag, assets, "--verify-tag", "--title", message, "--notes-file", notes),
                     error = paste0("gh could not make the release.", again))
      cat(utils::tail(out, 1), "\n")
    }
  }
  cat("Done: ", tag, "\n", sep = "")
  invisible(list(tag = tag, files = assets))
}


# Run a command, give its output, and stop with a clear message if it fails.
run_cmd <- function(cmd, args, error = NULL) {
  out <- suppressWarnings(system2(cmd, shQuote(args), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) {
    stop(paste(c(if (is.null(error)) paste("Failed:", basename(cmd), args[1]) else error, out), collapse = "\n"), call. = FALSE)
  }
  as.character(out)
}

# core.quotepath: show file names with Chinese or other characters as they are
run_git <- function(args, error = NULL) run_cmd("git", c("-c", "core.quotepath=false", args), error)

run_ok <- function(cmd, args) {
  identical(as.integer(suppressWarnings(system2(cmd, shQuote(args), stdout = FALSE, stderr = FALSE))), 0L)
}

# RStudio on a Mac does not always know the folders of Homebrew.
find_gh <- function() {
  gh <- c(unname(Sys.which("gh")), "/opt/homebrew/bin/gh", "/usr/local/bin/gh")
  gh <- gh[nzchar(gh) & file.exists(gh)]
  if (length(gh)) gh[1] else ""
}

# PDF files in the "...Slides" folders that belong to an .Rnw file in git.
find_slide_pdfs <- function(root) {
  rnw <- run_git(c("ls-files", "--", "*.Rnw"))
  rnw <- rnw[grepl("Slides$", dirname(rnw))]
  rnw <- file.path(root, rnw)
  pdf <- sub("\\.Rnw$", ".pdf", rnw)
  found <- file.exists(pdf)
  old <- found & file.mtime(pdf) < file.mtime(rnw)
  list(files = pdf[found], missing = basename(rnw)[!found], old = basename(pdf)[old])
}

# Make `to` an exact copy of the shared LaTeX folder, without hidden files.
copy_head <- function(from, to) {
  files <- list.files(from, recursive = TRUE)
  files <- files[!grepl("(^|/)\\.", files)]
  if (!length(files)) stop("The folder ", from, " is empty.", call. = FALSE)
  unlink(to, recursive = TRUE)
  for (d in unique(dirname(file.path(to, files)))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  if (!all(file.copy(file.path(from, files), file.path(to, files), copy.date = TRUE))) {
    stop("Not all files of ", from, " could be copied.", call. = FALSE)
  }
}

version_text <- function(tag, message, with_head) {
  c(paste("#", message), "",
    paste("- Version:", tag),
    paste("- Date:", format(Sys.Date())),
    paste("- R:", as.character(getRversion())),
    paste("- toolkit:", as.character(utils::packageVersion("toolkit"))),
    if (with_head) c("", paste("To compile this version again, rename `head_snapshot` to `head`",
                               "and put it next to the folder of the course.")))
}
