# Build --> Install and Restart
# [Edit this] path to the Workbench for your computer.
my_wb <- "~/Desktop/workbench"

library(testthat)
library(fMRItools)

# Packages needed for most of the tests. They are only suggested, so skip the 
#   tests if any is missing. (Tests which need other suggested packages, such 
#   as `pesel` or `gsignal`, are skipped on their own if those are missing.)
need_pkg <- c("fMRIscrub", "ggplot2", "cowplot", "fastICA")
have_pkgs <- vapply(need_pkg, function(q){requireNamespace(q, quietly=TRUE)}, FALSE)

if (all(have_pkgs)) {
  # `ciftiTools` is only used by tests which are run interactively.
  if (requireNamespace("ciftiTools", quietly=TRUE)) {
    library(ciftiTools)
    if (interactive()) { ciftiTools.setOption("wb_path", my_wb) }
  }

  library(fMRIscrub)
  library(ggplot2)
  library(cowplot)
  library(fastICA)

  test_check("fMRIscrub")
}
