# Render the package guide, vignettes/SampleSizeCalcR.qmd, into one self-contained HTML file
# that the app's About page opens ("How to use this package"): inst/app/www/how-to-use.html.
#
# Run from the package folder after installing the package (the guide runs its examples), and
# again whenever the guide changes:
#
#   source("dev/build-guide.R")
#
# Needs Quarto (it comes with RStudio) and the quarto R package.

stopifnot("Run this from the package folder (open SampleSizeR.Rproj first)" =
            file.exists("DESCRIPTION") && file.exists("vignettes/SampleSizeCalcR.qmd"))
if (!requireNamespace("quarto", quietly = TRUE)) install.packages("quarto")

# Render a copy, so nothing is written into vignettes/
work <- tempfile("guide")
dir.create(work)
file.copy(list.files("vignettes", full.names = TRUE), work, recursive = TRUE)
quarto::quarto_render(file.path(work, "SampleSizeCalcR.qmd"), output_format = "html",
                      quarto_args = c("--metadata", "embed-resources:true", "--output", "how-to-use.html"))
out <- file.path("inst", "app", "www", "how-to-use.html")
file.copy(file.path(work, "how-to-use.html"), out, overwrite = TRUE)
message("Wrote ", out, " (", round(file.size(out) / 1e6, 1), " MB)")
