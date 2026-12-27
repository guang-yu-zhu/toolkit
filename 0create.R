# Develop and release the toolkit package.
# Open toolkit.Rproj and run this file line by line (Cmd + Return).
stop("Run this file line by line, not with Source.")


# 1. Edit files ------------------------------------------------------------
file.edit("DESCRIPTION")   # version number and imported packages
file.edit("News.Rmd")      # changelog; NEWS.md is made from it in step 4
file.edit("_pkgdown.yml")  # list every new exported function here
file.edit("README.md")
file.edit(".gitignore")
file.edit(".Rbuildignore")
file.edit(".github/workflows/R-CMD-check.yml")
file.edit(".github/workflows/pkgdown.yaml")
file.edit(".github/workflows/release.yml")


# 2. Try functions ---------------------------------------------------------
devtools::load_all()
tab <- mtcars[1:10, 1:3]
print_kable(tab, num_col = 2, rowname_label = "car")
print_kable(tab, num_col = 2, rowname_label = "car", format = "latex")
print_flextable(tab, num_col = 2, rowname_label = "car")


# 3. Check -----------------------------------------------------------------
devtools::document()       # update NAMESPACE and man/
devtools::test()           # run tests/testthat
devtools::check()          # full check, takes a few minutes
devtools::install()


# 3b. Commit and push only -------------------------------------------------
# For small changes: no new version, no tag, no GitHub release.
system("git status --short")   # changed (M), new (??) and deleted (D) files
system("git --no-pager diff --stat HEAD")   # number of changed lines in each file
system("git --no-pager diff HEAD")          # the changes themselves, without new files

toolkit::git_commit_push("Add beamer_seq_fig, compile_hw_exam and purl_rnws, update rnw_opts_set")


# 4. Release a new version -------------------------------------------------
# First set the new version in DESCRIPTION and describe it in News.Rmd.
rmarkdown::render("News.Rmd", output_file = "NEWS.md")

version <- read.dcf("DESCRIPTION", fields = "Version")[[1]]
version
system("git status --short")   # these files will be committed

#toolkit::git_commit_push(paste("Version", version))

# Wait until R-CMD-check and pkgdown are green, then push the tag.
# The tag makes the GitHub release.
detach("package:toolkit", unload = TRUE)
library(toolkit)
browseURL("https://github.com/guang-yu-zhu/toolkit/actions")
git_tag_push(version)


# 5. Optional --------------------------------------------------------------
# Preview the website. GitHub builds the real one after every push.
pkgdown::check_pkgdown()   # is every function listed in _pkgdown.yml?
pkgdown::build_site()
pkgdown::build_favicons()  # only after man/figures/logo.png has changed

# PDF manual, saved in the folder above the package
devtools::build_manual()
