# Loads the SampleSizeCalcR package before the rest of the app. Shiny sources the files in R/
# in alphabetical order, so this file runs first.
#
# - Started with ss_app(): SampleSizeCalcR is installed and is attached as usual.
# - Published to shinyapps.io (see dev/deploy-shinyapps.R): SampleSizeCalcR is not on CRAN, so
#   the bundle carries the package source in pkg/ and it is loaded from there.
#
# The package is named through a variable so that rsconnect's dependency scan does not
# ask the server to install 'SampleSizeCalcR' from a repository it cannot find.
local({
  pkg_name <- "SampleSizeCalcR"
  if (dir.exists("pkg") && file.exists(file.path("pkg", "DESCRIPTION"))) {
    pkgload::load_all("pkg", export_all = FALSE, helpers = FALSE, attach_testthat = FALSE, quiet = TRUE)
  } else {
    library(pkg_name, character.only = TRUE)
  }
})

