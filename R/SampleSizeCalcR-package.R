#' SampleSizeCalcR: sample size and power with manuscript-ready reporting
#'
#' Every design function solves for whichever of `n`, `power` or the effect
#' you leave as `NULL`, and returns an `ss` object. Downstream tools read
#' from that object: [ss_adjust()], [ss_scenarios()], [ss_write()],
#' [ss_checklist()], [ss_report()] and [plot.ss()].
#'
#' Start with [ss_which()] if you are not sure which function you need, or
#' run [ss_wizard()] / [ss_app()] for a guided route.
#'
#' @section Rounding:
#' Sample sizes are rounded up by default. Set `options(SampleSizeCalcR.round =
#' "nearest")` to reproduce tables that round to the nearest whole number
#' (for example Tables 1-2 of the WHO manual).
#'
#' @keywords internal
#' @importFrom stats qnorm pnorm qt pt qchisq qbeta pbinom phyper uniroot update
#'   optimize quantile median sd runif rnorm rbinom pbeta qgamma
#' @importFrom utils packageVersion modifyList head tail write.csv
"_PACKAGE"

utils::globalVariables(c(".data", "value", "group", "n_total", "label",
                         "lo", "hi", "x", "y", "fill", "power", "design",
                         "feasible", "draw", "n_req", "n", "precision",
                         "scenario", "input", "n_required", "power_at_planned",
                         "cost", "n_at_low", "n_at_high"))
