# Reporting checklists and assumption tables ---------------------------------

.is_trial <- function(x) x$family %in% c("rct_binary", "rct_continuous", "rct_survival", "cluster",
                                         "crossover", "repeated_measures", "stepped_wedge")
.is_diagnostic <- function(x) x$family %in% c("diagnostic", "diagnostic_test", "auc", "auc_precision")

#' Check a sample size section against CONSORT, SPIRIT, STROBE or STARD
#'
#' Lists the items each guideline asks for (CONSORT 2010 item 7a, SPIRIT
#' 2013 item 14, STROBE item 10, STARD 2015 item 18) and whether the result
#' and the details you supply cover them.
#'
#' @param x An `ss` object.
#' @param guideline `"auto"` (CONSORT for trials, STARD for diagnostic
#'   accuracy, STROBE otherwise), `"CONSORT"`, `"SPIRIT"`, `"STROBE"` or
#'   `"STARD"`.
#' @param outcome,source,margin_justification As in [ss_write()]; their
#'   absence is reported as missing.
#' @return A data frame of class `ss_checklist` with `item`, `status`
#'   (`"present"`, `"missing"` or `"not applicable"`) and `detail`.
#' @references
#' Schulz KF, Altman DG, Moher D. CONSORT 2010 statement: updated guidelines
#'   for reporting parallel group randomised trials. BMJ. 2010;340:c332.
#'
#' Bossuyt PM, Reitsma JB, Bruns DE, et al. STARD 2015: an updated list of
#'   essential items for reporting diagnostic accuracy studies. BMJ.
#'   2015;351:h5527.
#' @examples
#' x <- ss_rct_binary(p_control = 0.25, p_treatment = 0.15, dropout = 0.1)
#' ss_checklist(x)
#' ss_checklist(x, outcome = "infection", source = "2024 audit")
#' @export
ss_checklist <- function(x, guideline = c("auto", "CONSORT", "SPIRIT", "STROBE", "STARD"),
                         outcome = NULL, source = NULL, margin_justification = NULL) {
  guideline <- match.arg(guideline)
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  if (guideline == "auto") guideline <- if (.is_trial(x)) "CONSORT" else if (.is_diagnostic(x)) "STARD" else "STROBE"
  base <- if (x$family == "cluster") x$extra$base else x
  power_design <- x$approach == "power"
  has_attr <- any(vapply(x$adjustments, function(a) a$type %in% c("dropout", "nonresponse"), logical(1))) ||
    isTRUE(x$extra$attrition > 0)
  hyp <- x$inputs[["hypothesis"]] %||% "superiority"
  rows <- list()
  add <- function(item, ok, detail = "", na = FALSE) {
    rows[[length(rows) + 1]] <<- data.frame(item = item,
      status = if (na) "not applicable" else if (ok) "present" else "missing",
      detail = detail, stringsAsFactors = FALSE)
  }
  add("Primary outcome named", !is.null(outcome), if (is.null(outcome)) "Give `outcome`." else outcome)
  add("Expected values in each group or the anticipated effect",
      length(base$params) > 0, paste(utils::head(paste(names(base$params), base$params, sep = ": "), 3), collapse = "; "))
  add("Source of the assumed values", !is.null(source), if (is.null(source)) "Give `source` (pilot data, a previous study, an audit)." else paste(unlist(source), collapse = "; "))
  if (power_design) {
    add("Significance level and whether one- or two-sided", !is.null(x$alpha),
        if (!is.null(x$alpha)) paste(.fmt_pct(x$alpha), .ordinal_side(x$sides %||% 2)) else "")
    add("Power", !is.null(x$target_power) || x$solved_for == "power",
        if (!is.null(x$target_power)) .fmt_pct(x$target_power) else if (!is.null(x$power)) .fmt_pct(x$power, 1) else "")
  } else {
    add("Confidence level and precision", !is.null(x$conf), paste(.fmt_pct(x$conf %||% NA), "confidence"))
  }
  add("Statistical method or formula", !is.null(x$method_label), x$method_label %||% "")
  add("Resulting sample size", TRUE, .fmt_groups(x$n, x))
  add("Allowance for attrition or non-response", has_attr,
      if (has_attr) "Included" else "Consider ss_adjust(dropout = ) or ss_adjust(nonresponse = ).")
  if (.is_trial(x) || guideline %in% c("CONSORT", "SPIRIT")) {
    add("Margin and its justification (non-inferiority, equivalence or superiority by a margin)",
        hyp == "superiority" || !is.null(margin_justification),
        if (hyp == "superiority") "" else if (is.null(margin_justification)) "Give `margin_justification`." else margin_justification,
        na = hyp == "superiority")
  }
  if (.is_diagnostic(x)) {
    add("Prevalence of the condition (or number with and without it)", !is.null(x$inputs[["prev"]]) || x$family %in% c("auc", "auc_precision"),
        if (!is.null(x$inputs[["prev"]])) .fmt_pct(x$inputs[["prev"]]) else "Groups with and without the condition")
  }
  is_cl <- x$family %in% c("cluster", "stepped_wedge") || any(vapply(x$adjustments, function(a) a$type == "deff", logical(1)))
  add("Clustering: ICC, cluster size and design effect", is_cl, if (is_cl) "Included" else "", na = !is_cl)
  add("Software and version", TRUE, paste0("R ", x$r_version, ", SampleSizeCalcR ", x$version))
  out <- do.call(rbind, rows)
  item_ref <- switch(guideline, CONSORT = "CONSORT 2010 item 7a", SPIRIT = "SPIRIT 2013 item 14", STROBE = "STROBE item 10",
                     STARD = "STARD 2015 item 18")
  structure(out, class = c("ss_checklist", "data.frame"), guideline = item_ref)
}

.tick <- function(status) {
  if (.utf8()) {
    ifelse(status == "present", intToUtf8(0x2713), ifelse(status == "missing", intToUtf8(0x2717), "-"))
  } else ifelse(status == "present", "[x]", ifelse(status == "missing", "[ ]", " - "))
}

#' @export
print.ss_checklist <- function(x, ...) {
  cat(.rule(paste("Checklist:", attr(x, "guideline"))), "\n")
  w <- max(nchar(x$item))
  for (i in seq_len(nrow(x))) {
    cat("  ", .tick(x$status[i]), " ", formatC(x$item[i], width = -w), "  ", x$detail[i], "\n", sep = "")
  }
  miss <- sum(x$status == "missing")
  cat("\n  ", if (miss) paste(miss, "item(s) missing") else "All items present", "\n", sep = "")
  invisible(x)
}

#' Table of assumptions, their values and sources
#'
#' One row per assumption, for ethics committees and reviewers who ask
#' where each number comes from.
#'
#' @param x An `ss` object.
#' @param source One string for all, or a named list keyed by argument
#'   name (e.g. `p_control`, `sd`) or by the label shown in `print(x)`.
#' @param justification Optional named list of justifications, keyed the
#'   same way.
#' @return A data frame.
#' @examples
#' ss_assumptions(ss_rct_continuous(delta = 5, sd = 12),
#'                source = list(sd = "pilot study (n = 30)"))
#' @export
ss_assumptions <- function(x, source = NULL, justification = NULL) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  p <- x$params
  keymap <- c("Expected prevalence" = "p", "Null proportion (p0)" = "p0", "Anticipated proportion (pa)" = "pa",
              "Odds ratio" = "or", "Exposure among controls (P2*)" = "p0", "Relative risk" = "rr",
              "Risk in unexposed (P2)" = "p0", "Standard deviation" = "sd", "Difference in means" = "delta",
              "Proportion, control" = "p_control", "Proportion, intervention" = "p_treatment",
              "Hazard ratio" = "hr", "Probability of the event" = "p_event", "ICC" = "icc",
              "Margin" = "margin", "Mean cluster size" = "cluster_size", "SD of differences" = "sd_diff")
  design_choice <- c("Hypothesis", "Alpha", "Power", "Allocation", "Confidence level", "Multiplicity",
                     "Analysis", "Controls per case", "Unexposed per exposed", "Allocation ratio",
                     "Completed responses", "Population size", "Margin", "Relative precision",
                     "Absolute precision")
  look <- function(lst, label) {
    if (is.null(lst)) return("")
    if (!is.list(lst)) return(if (label %in% design_choice || label %in% c("dropout", "nonresponse", "deff", "fpc")) "" else as.character(lst))
    k <- keymap[label]
    v <- lst[[label]] %||% (if (!is.na(k)) lst[[k]] else NULL)
    if (is.null(v)) "" else as.character(v)
  }
  df <- data.frame(assumption = names(p), value = unname(p), stringsAsFactors = FALSE)
  df$source <- vapply(df$assumption, function(l) look(source, l), character(1))
  df$justification <- vapply(df$assumption, function(l) look(justification, l), character(1))
  for (a in Filter(function(a) a$type != "clusters", x$adjustments)) {
    df <- rbind(df, data.frame(assumption = sub("^After ", "", a$label), value = .fmt_num(a$value[1], 3),
                               source = look(source, a$type), justification = look(justification, a$type)))
  }
  rownames(df) <- NULL
  df
}
