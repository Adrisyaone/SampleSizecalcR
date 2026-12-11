# Writes FORMULAS.md: every design's formulas, in LaTeX that GitHub renders, with the
# original source of each. Run from the package folder after changing R/formulas.R:
#   source("dev/build-formulas.R")

pkgload::load_all(".", quiet = TRUE)
ns <- asNamespace("SampleSizeCalcR")

formula_markdown <- function() {
  reg <- ns$.registry()
  funs <- names(reg)
  groups <- ns$.design_group(funs)
  extra <- c(ss_rct_cluster = "Randomised trials", ss_yamane = "Surveys and estimation", ss_adjust = "Adjustments")
  funs <- c(funs, names(extra))
  groups <- c(groups, unname(extra))
  order <- c(ns$.group_order, "Adjustments")
  label <- function(f) if (!is.null(reg[[f]])) reg[[f]]$label else
    switch(f, ss_rct_cluster = "Cluster randomised trial (design effect)", ss_yamane = "Yamane's formula",
           ss_adjust = "Finite population, design effect and attrition")
  out <- c("# Formulas used by SampleSizeCalcR", "",
           "Every design's sample size formula, a key to the symbols and the original source.",
           "In R, `ss_formula(x)` shows the formulas behind a result `x`, and each function's help page has a Formula section.",
           "In the app, the Calculate page's *Formula and source* tab shows the same for the current design.", "",
           "The app runs at <https://bikram-adhikari.shinyapps.io/SampleSizeCalcR/>.", "")
  toc <- character()
  body <- character()
  for (g in order[order %in% groups]) {
    body <- c(body, paste("##", g), "")
    for (f in funs[groups == g]) {
      body <- c(body, paste0("### ", label(f), " (`", f, "()`)"), "",
                ns$.format_formulas(ns$.formula_db()[ns$.fun_formula_keys(f)], "markdown"))
    }
  }
  refs <- unique(unlist(lapply(ns$.formula_db(), `[[`, "refs")))
  ref_txt <- sort(ns$.ref_text(refs, "apa"))
  c(out, body, "## References", "", paste0("- ", ref_txt), "")
}

writeLines(formula_markdown(), "FORMULAS.md")
message("Wrote FORMULAS.md")
