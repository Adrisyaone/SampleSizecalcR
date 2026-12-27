#' Point-and-click sample size app
#'
#' Opens the SampleSizeCalcR Shiny app. Its pages follow the planning workflow:
#'
#' * **Start**: a design assistant that recommends the method ([ss_which()]).
#' * **Calculate**: any of the 22 designs, solving for the sample size, the
#'   power or precision, or the smallest detectable effect; adjustments for
#'   population size, design effect and attrition; cluster randomisation;
#'   power curve, step-by-step working, formula variants and reviewer checks.
#' * **Scenarios**: vary up to three inputs, check feasibility against
#'   recruitment, time and budget limits, heatmaps and power curves, export.
#' * **Uncertainty**: ranges or published confidence intervals for the
#'   assumptions, tornado chart and the chance the planned n is enough.
#' * **Compare designs**: only the comparisons that fit the design on the
#'   Calculate page: cohort against case-control (for a cohort or case-control
#'   design), individual against cluster randomisation and the cheapest
#'   cluster size (for a binary or continuous trial solved for the sample
#'   size), and the cheapest allocation ratio (for a two-group design solved
#'   for the sample size). When none fits, the page shows only a one-line
#'   note.
#' * **Write up**: the methods paragraph (with sensitivity and uncertainty
#'   sentences), the CONSORT/SPIRIT/STROBE checklist, assumptions and
#'   references.
#' * **Report & code**: the R code, an HTML or Word report, a zip bundle,
#'   and saving or loading the assumptions as JSON.
#'
#' Results on the Scenarios and Uncertainty pages are tied to the
#' design they were run on; if the design changes they are flagged and left
#' out of the paragraph and report until they are run again.
#'
#' The app needs shiny and bslib; DT is used for tables when installed.
#' It is also available from the RStudio Addins menu. To deploy it (for
#' example to shinyapps.io or Posit Connect), copy the folder returned by
#' `system.file("app", package = "SampleSizeCalcR")`; the server must have SampleSizeCalcR
#' installed.
#'
#' @param launch.browser Open in a browser?
#' @param ... Passed to [shiny::runApp()], for example `port`.
#' @return Called for its side effect.
#' @examples
#' if (interactive()) ss_app()
#' @export
ss_app <- function(launch.browser = TRUE, ...) {
  need <- c("shiny", "bslib")
  miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) stop("ss_app() needs ", paste(miss, collapse = " and "), ": install.packages(c(",
                         paste0("\"", miss, "\"", collapse = ", "), ")).", call. = FALSE)
  dir <- system.file("app", package = utils::packageName())
  if (!nzchar(dir)) stop("App files not found; reinstall SampleSizeCalcR.", call. = FALSE)
  shiny::runApp(dir, launch.browser = launch.browser, display.mode = "normal", ...)
}

#' List the design functions
#'
#' @return A data frame of the main design functions, grouped by kind of
#'   study, with what each is for and whether it is precision- or
#'   power-based. [sample_size()] accepts these names without the `ss_`
#'   prefix, and many plain-language synonyms.
#' @examples
#' ss_designs()
#' @export
ss_designs <- function() {
  reg <- .registry()
  out <- data.frame(group = .design_group(names(reg)), fun = names(reg), purpose = vapply(reg, function(r) r$label, ""),
                    approach = vapply(reg, function(r) r$approach, ""), row.names = NULL,
                    stringsAsFactors = FALSE)
  out <- out[order(match(out$group, .group_order)), ]
  rownames(out) <- NULL
  out
}
