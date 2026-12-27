# Publish the SampleSizeCalcR app to shinyapps.io
#
# SampleSizeCalcR is not on CRAN, so shinyapps.io cannot install it. This script builds a
# self-contained copy of the app in deploy/SampleSizeCalcR/ that carries the package source
# (loaded by inst/app/R/00-load.R) and publishes that copy.
#
# One-time setup
#   1. Make a free account at https://www.shinyapps.io
#   2. There, open Account > Tokens > Show > Show secret > Copy to clipboard, and run the
#      copied rsconnect::setAccountInfo(...) line once in the R console. Keep the secret
#      private: do not save it in this file or in the project.
#
# Each time you want to publish (after changing the package or the app)
#   Open SampleSizeR.Rproj, restart R, then:  source("dev/deploy-shinyapps.R")

app_name  <- "SampleSizeCalcR"   # address: https://<account>.shinyapps.io/SampleSizeCalcR/
app_title <- "SampleSizeCalcR: sample size and power"

stopifnot("Run this from the package folder (open SampleSizeR.Rproj first)" =
            file.exists("DESCRIPTION") && dir.exists("inst/app"))

# 1. Packages the app needs. rsconnect records the versions installed on this computer
#    and shinyapps.io installs the same ones, so each must be installed here first.
need <- c("rsconnect", "pkgload", "shiny", "bslib", "DT", "ggplot2",      # always used
          "rmarkdown", "knitr", "jsonlite", "yaml", "writexl")          # report and downloads
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) {
  message("Installing: ", paste(miss, collapse = ", "))
  install.packages(miss)
}
if (!nrow(rsconnect::accounts()))
  stop("No shinyapps.io account is set up yet: see 'One-time setup' at the top of this file.", call. = FALSE)

# 2. Build the bundle: the app, plus the package source in pkg/
#    Start from an empty bundle, keeping only rsconnect/ (the record of where the app is
#    published), and overwrite on copy, so no file from an earlier build can be left behind.
bundle <- file.path("deploy", app_name)
old <- setdiff(list.files(bundle, all.files = TRUE, no.. = TRUE), "rsconnect")
unlink(file.path(bundle, old), recursive = TRUE)
dir.create(bundle, recursive = TRUE, showWarnings = FALSE)
file.copy(list.files("inst/app", full.names = TRUE, all.files = FALSE), bundle, recursive = TRUE, overwrite = TRUE)
pkg <- file.path(bundle, "pkg")
dir.create(file.path(pkg, "inst"), recursive = TRUE, showWarnings = FALSE)
file.copy(c("DESCRIPTION", "NAMESPACE", "LICENSE"), pkg, overwrite = TRUE)
file.copy("R", pkg, recursive = TRUE, overwrite = TRUE)
file.copy(file.path("inst", c("templates", "CITATION")), file.path(pkg, "inst"), recursive = TRUE, overwrite = TRUE)

# 3. Publish
rsconnect::deployApp(
  appDir = bundle,
  appName = app_name,
  appTitle = app_title,
  forceUpdate = TRUE,
  launch.browser = TRUE
)
