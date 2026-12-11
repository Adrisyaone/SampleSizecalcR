# Helpers for the sscalc app (sourced automatically by Shiny).

reg <- sscalc:::.registry()
reg_groups <- sscalc:::.design_group(names(reg))
fun_choices <- lapply(stats::setNames(nm = intersect(sscalc:::.group_order, reg_groups)), function(g) {
  f <- names(reg)[reg_groups == g]
  stats::setNames(f, vapply(reg[f], function(r) r$label, ""))
})
`%||%` <- function(a, b) if (is.null(a)) b else a

solve_choices <- function(fun) {
  s <- reg[[fun]]
  if (fun %in% c("ss_lqas", "ss_lqas_rule")) return(c("Sample size" = "n"))
  if (s$approach == "precision") return(c("Sample size" = "n", "Precision achieved (n fixed)" = "power"))
  out <- c("Sample size" = "n", "Power (n fixed)" = "power")
  if (!is.null(s$effect)) out <- c(out, "Smallest detectable effect (n fixed)" = "effect")
  out
}

blank <- function(v) is.null(v) || length(v) == 0 || (length(v) == 1 && (is.na(v) || identical(v, "")))

# ---- Showing only the fields that apply ----------------------------------------------
# Every field below is shown only when its answer can change the result, and a hidden
# field's last value is never used (Shiny keeps the value of a field after it is removed).

pick_choice <- function(v, choices, default = choices[[1]]) {
  if (is.null(choices)) return(NULL)
  if (!blank(v) && as.character(v) %in% as.character(choices)) v else default
}

# Start page: which questions make sense, given the answers above them. Returns the
# choices to offer (NULL = do not ask), the value to use for each question, and the
# browser-side conditions for checkboxes that depend on other checkboxes.
start_fields <- function(design = NULL, outcome = NULL, aim = NULL, groups = NULL, paired = FALSE,
                         repeated = FALSE, nonpar = FALSE, clustered = FALSE, fixed = FALSE) {
  design <- if (blank(design)) "survey" else design
  out_all <- c("Yes/no (a proportion)" = "proportion", "A measurement (a mean)" = "mean",
               "An incidence rate" = "rate", "Time to an event" = "survival")
  outcome_ch <- switch(design,
    survey = out_all[c("Yes/no (a proportion)", "A measurement (a mean)", "An incidence rate")],
    cohort = out_all[c("Yes/no (a proportion)", "An incidence rate", "Time to an event")],
    trial = out_all,
    regression = c("Yes/no (logistic regression)" = "proportion", "A measurement (linear regression)" = "mean"),
    NULL)
  o <- pick_choice(outcome, outcome_ch)

  trial_aims <- c("Show a difference (superiority)" = "compare", "Show non-inferiority" = "noninferiority",
                  "Show equivalence" = "equivalence")
  aim_ch <- switch(design,
    survey = c("Estimate with a given precision" = "estimate", "Compare groups or test a value" = "compare"),
    "case-control" = c("Estimate the odds ratio with a given precision" = "estimate", "Test for an association" = "compare"),
    cohort = if (identical(o, "proportion")) c("Estimate the relative risk with a given precision" = "estimate", "Test for an association" = "compare"),
    trial = if (identical(o, "survival")) trial_aims[1:2] else if (!identical(o, "rate")) trial_aims,
    crossover = trial_aims,
    correlation = c("Estimate with a given precision" = "estimate", "Test a correlation" = "compare"),
    lqas = c("Accept a lot when the prevalence is below a threshold" = "estimate",
             "Decision rule to accept or reject each lot" = "compare"),
    NULL)
  a <- if (is.null(aim_ch)) (if (design == "diagnostic") "estimate" else "compare") else pick_choice(aim, aim_ch)

  groups_ch <- NULL
  groups_label <- "Number of groups"
  if (design == "survey") {
    groups_ch <- if (a == "estimate") (if (identical(o, "rate")) NULL else c("One" = 1, "Two" = 2))
                 else if (identical(o, "rate")) c("One" = 1, "Two" = 2)
                 else c("One" = 1, "Two" = 2, "Three or more" = 3)
  } else if (design == "trial" && identical(o, "mean") && a == "compare") {
    groups_ch <- c("Two" = 2, "Three or more" = 3)
    groups_label <- "Number of arms"
  } else if (design == "correlation" && a == "compare") {
    groups_ch <- c("One correlation against a value" = 1, "Compare two groups" = 2)
    groups_label <- "Correlations"
  }
  g_default <- if (is.null(groups_ch)) NULL else if (design == "survey" && a == "estimate") 1 else if (2 %in% groups_ch) 2 else groups_ch[[1]]
  g <- if (is.null(groups_ch)) NULL else as.numeric(pick_choice(groups, groups_ch, g_default))
  g_is <- function(k) identical(g, k)

  mean_test <- design == "survey" && identical(o, "mean") && a == "compare"
  show <- list(
    repeated = mean_test || (design == "trial" && identical(o, "mean") && a == "compare" && g_is(2)),
    paired = design == "survey" && a == "compare" && isTRUE(o %in% c("proportion", "mean")) && !g_is(3),
    nonpar = mean_test && !g_is(3),
    clustered = design == "survey" || (design == "trial" && isTRUE(o %in% c("proportion", "mean")) && !g_is(3)),
    fixed = design != "lqas")
  # A ticked 'repeated' box replaces the other analyses, so they are hidden while it is ticked
  cond <- list(
    paired = if (show$repeated) "!input.a_repeated",
    nonpar = paste(c(if (show$repeated) "!input.a_repeated", if (!g_is(2)) "input.a_paired"), collapse = " && "),
    clustered = if (design == "trial" && show$repeated) "!input.a_repeated")
  rep_v <- show$repeated && isTRUE(repeated)
  paired_v <- show$paired && !rep_v && isTRUE(paired)
  list(outcome_choices = outcome_ch, aim_choices = aim_ch, groups_choices = groups_ch, groups_label = groups_label,
       show = show, cond = cond,
       value = list(design = design, outcome = o, aim = a, groups = g, paired = paired_v, repeated = rep_v,
                    nonpar = show$nonpar && !rep_v && (g_is(2) || paired_v) && isTRUE(nonpar),
                    clustered = show$clustered && !(design == "trial" && rep_v) && isTRUE(clustered),
                    fixed = show$fixed && isTRUE(fixed)))
}

# Calculate page: inputs that matter only for some values of another input of the same design
arg_rules <- list(
  ss_rct_binary = list(margin = list(on = "hypothesis", values = c("noninferiority", "equivalence"))),
  ss_rct_continuous = list(margin = list(on = "hypothesis", values = c("noninferiority", "equivalence")),
                           rho = list(on = "analysis", values = c("ancova", "change"))),
  ss_crossover = list(margin = list(on = "hypothesis", values = c("noninferiority", "equivalence"))),
  ss_logistic = list(prop_exposed = list(on = "predictor", values = "binary")))

arg_rule <- function(fun, nm) arg_rules[[fun]][[nm]]
arg_active <- function(fun, nm, input) {
  r <- arg_rule(fun, nm)
  is.null(r) || isTRUE(as.character(input[[paste0("arg_", r$on)]]) %in% r$values)
}
arg_condition <- function(r) sprintf("['%s'].indexOf(input.arg_%s) >= 0", paste(r$values, collapse = "','"), r$on)

cluster_funs <- c("ss_rct_binary", "ss_rct_continuous")

# What the Write up page calls the 'exposure' field for each kind of design
exposure_label <- function(fun) {
  if (fun %in% c("ss_diagnostic", "ss_auc")) "Test being evaluated"
  else if (fun %in% c("ss_correlation", "ss_correlation_precision", "ss_two_correlations")) "Second variable (correlated with the outcome)"
  else if (fun == "ss_logistic") "Predictor"
  else "Exposure"
}

# Write up page: the reference list for the paragraph. It lists the works the paragraph
# cites (the source of the method used, matched on its in-text citation) and the sscalc
# package when the paragraph names it; other formula variants of the design are left out.
cited_refs <- function(x, paragraph, style = c("apa", "vancouver")) {
  style <- match.arg(style)
  short <- unclass(ss_cite(x, style = "short", numbered = FALSE))
  full <- unclass(ss_cite(x, style = style, numbered = FALSE))
  pkg <- grepl("^sscalc", short)
  used <- !pkg & vapply(short, function(s) grepl(s, paragraph, fixed = TRUE), logical(1))
  if (!any(used)) used <- !pkg                  # no in-text match: keep every method source
  method <- full[used]
  if (style == "apa") method <- sort(method)
  c(method, if (grepl("sscalc", paragraph, fixed = TRUE)) full[pkg])
}

# The reference list written in the same format as the paragraph
refs_block <- function(refs, format = "text", style = "apa") {
  if (!length(refs)) return("")
  numbered <- style == "vancouver"
  switch(format,
    text = paste0("References\n", paste0(if (numbered) paste0(seq_along(refs), ". "), refs, collapse = "\n")),
    markdown = paste0("**References**\n\n", paste0(if (numbered) paste0(seq_along(refs), ". ") else "- ", refs, collapse = "\n")),
    latex = {
      esc <- function(s) gsub("([&%$#_])", "\\\\\\1", s)
      env <- if (numbered) "enumerate" else "itemize"
      paste0("\\paragraph{References}\n\\begin{", env, "}\n", paste0("  \\item ", esc(refs), collapse = "\n"), "\n\\end{", env, "}")
    },
    html = {
      esc <- function(s) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", s, fixed = TRUE), fixed = TRUE), fixed = TRUE)
      tag <- if (numbered) "ol" else "ul"
      paste0("<p><strong>References</strong></p>\n<", tag, ">\n", paste0("  <li>", esc(refs), "</li>", collapse = "\n"), "\n</", tag, ">")
    })
}

# Write up page: which details the paragraph for x has a place for, found by writing it
# once with a marker in each detail
write_uses <- function(x) {
  probe <- function(...) {
    t <- tryCatch(unclass(ss_write(x, ...)), error = function(e) "")
    any(grepl("ZZQ", t, fixed = TRUE))
  }
  list(population = probe(population = "ZZQ"), groups = probe(groups = c("ZZQ1", "ZZQ2")),
       exposure = probe(exposure = "ZZQ"), margin = probe(margin_justification = "ZZQ"),
       cluster = probe(cluster_unit = "ZZQ"))
}

txt_or_null <- function(v) if (blank(v) || !nzchar(trimws(v))) NULL else trimws(v)

input_widget <- function(id, spec, value = NULL) {
  v <- if (!is.null(value)) value else spec$default
  lab <- spec$label
  switch(spec$type,
    prop = numericInput(id, lab, v, min = 0, max = 1, step = 0.01),
    prop0 = numericInput(id, lab, v, min = 0, max = 0.95, step = 0.05),
    int = numericInput(id, lab, v, min = 0, step = 1),
    choice = selectInput(id, lab, choices = spec$choices, selected = v),
    numnull = numericInput(id, if (grepl("blank", lab)) lab else paste(lab, "(blank = not used)"), if (is.null(v)) NA else v),
    {
      if (is.numeric(v) && is.infinite(v)) numericInput(id, paste(lab), NA) else numericInput(id, lab, v)
    })
}

read_value <- function(v, spec) {
  if (blank(v)) return(NULL)
  if (spec$type == "choice") {
    if (identical(v, "auto")) return(NULL)
    num <- suppressWarnings(as.numeric(v))
    return(if (!is.na(num)) num else v)
  }
  v
}

parse_values <- function(txt) {
  if (blank(txt)) return(NULL)
  v <- trimws(unlist(strsplit(txt, "[,;]")))
  v <- v[nzchar(v)]
  if (!length(v)) return(NULL)
  pct <- grepl("%$", v)
  num <- suppressWarnings(as.numeric(sub("%$", "", v)))
  if (all(!is.na(num))) return(ifelse(pct, num / 100, num))
  v
}

fmt_n <- function(x) ifelse(is.finite(x), formatC(round(x), format = "f", digits = 0, big.mark = ","), "-")
fmt_pct <- function(p, d = 1) if (is.null(p) || is.na(p)) "-" else paste0(formatC(100 * p, format = "f", digits = d), "%")

calc_error <- function(msg) structure(list(msg = msg), class = "calc_error")
is_err <- function(x) inherits(x, "calc_error")

# Run code, turning errors into a readable message
safely <- function(expr) {
  tryCatch(suppressWarnings(expr), error = function(e) calc_error(conditionMessage(e)))
}

ok_or_validate <- function(x, waiting = "Fill in the inputs on the left.") {
  shiny::validate(shiny::need(!is.null(x), waiting))
  if (is_err(x)) shiny::validate(shiny::need(FALSE, x$msg))
  x
}

status_badge <- function(status) {
  cls <- switch(status, present = "text-bg-success", missing = "text-bg-danger", "text-bg-secondary")
  lab <- switch(status, present = "present", missing = "missing", "n/a")
  sprintf('<span class="badge %s">%s</span>', cls, lab)
}

copy_button <- function(target, label = "Copy") {
  tags$button(type = "button", class = "btn btn-sm btn-outline-primary copy-btn",
              onclick = sprintf("sscalcCopy('%s')", target), shiny::icon("copy"), label)
}

# WHO manual examples, computed once for the About page
who_table <- function() {
  n1 <- function(x) unname(x$n[1])
  ex <- list(
    c("1", "Prevalence, absolute precision", 246, n1(ss_prevalence(p = 0.20, d = 0.05))),
    c("2", "Prevalence, unknown P (nearest)", 96, n1(ss_prevalence(p = 0.50, d = 0.10, rounding = "nearest"))),
    c("3", "Prevalence, relative precision (nearest)", 384, n1(ss_prevalence(p = 0.50, rel = 0.10, rounding = "nearest"))),
    c("4", "Prevalence, P = 25% (nearest)", 4610, n1(ss_prevalence(p = 0.25, rel = 0.05, rounding = "nearest"))),
    c("5", "Test of one proportion", 211, n1(ss_prevalence_test(p0 = 0.5, pa = 0.4, sides = 1, power = 0.9))),
    c("6", "Test of one proportion", 601, n1(ss_prevalence_test(p0 = 0.25, pa = 0.2, sides = 1, power = 0.9))),
    c("7", "Test of one proportion, two-sided", 233, n1(ss_prevalence_test(p0 = 0.7, pa = 0.6, power = 0.9))),
    c("8", "Test of one proportion, two-sided", 1022, n1(ss_prevalence_test(p0 = 0.4, pa = 0.45, power = 0.9))),
    c("9", "Difference of two proportions, precision", 769, n1(ss_two_props_precision(0.5, 0.5, d = 0.05))),
    c("10", "Difference of two proportions, precision", 707, n1(ss_two_props_precision(0.4, 0.32, d = 0.05))),
    c("11", "Test of two proportions", 153, n1(ss_two_props(0.05, 0.15, sides = 1, power = 0.9))),
    c("12", "Test of two proportions", 519, n1(ss_two_props(0.6, 0.5, power = 0.9))),
    c("13", "Two small proportions (arcsine)", 45770, n1(ss_two_props(0.0005, 0.0002, sides = 1, power = 0.8, method = "arcsine"))),
    c("14", "Odds ratio, precision", 408, n1(ss_casecontrol_precision(or = 2, p0 = 0.3, rel = 0.25))),
    c("15", "Odds ratio test (WHO variant)", 130, n1(ss_casecontrol(or = 2, p0 = 0.3, method = "who"))),
    c("16", "Relative risk, precision", 44, n1(ss_cohort_precision(rr = 2, p0 = 0.2, rel = 0.5))),
    c("17", "Relative risk test", 131, n1(ss_cohort(rr = 0.5, p0 = 0.35, power = 0.9))),
    c("18", "LQAS acceptance", 61, n1(ss_lqas(p = 0.1, d_star = 2, N = 2500))),
    c("19", "LQAS decision rule", 10, n1(ss_lqas_rule(p0 = 0.5, pa = 0.1, power = 0.9))),
    c("20", "Incidence rate, precision", 385, n1(ss_rate_precision(rel = 0.1))),
    c("21", "Test of one incidence rate", 169, n1(ss_rate_test(0.4, 0.5, sides = 1, power = 0.9))),
    c("22", "Two incidence rates, open follow-up", 23, n1(ss_two_rates(0.25, 0.1))),
    c("23", "Two incidence rates, 5-year study", 65, n1(ss_two_rates(0.25, 0.1, duration = 5))))
  df <- as.data.frame(do.call(rbind, ex), stringsAsFactors = FALSE)
  names(df) <- c("Example", "Design", "WHO manual", "sscalc")
  df$`WHO manual` <- as.numeric(df$`WHO manual`)
  df$sscalc <- as.numeric(df$sscalc)
  df$Note <- ifelse(df$Example == "10", "WHO rounded V to 0.46",
             ifelse(df$Example == "13", "WHO table used z rounded to 3 decimals", ""))
  df
}

effect_label <- function(arg) {
  switch(arg, delta = "difference in means", p_treatment = "proportion in the intervention arm",
         p2 = "proportion in group 2", or = "odds ratio", rr = "relative risk", hr = "hazard ratio",
         mua = "anticipated mean", pa = "anticipated proportion", lambdaa = "anticipated rate",
         lambda2 = "rate in group 2", arg)
}

prior_for <- function(arg, mean, sd) {
  if (arg %in% c("p_treatment", "p2", "pa")) return(dist_normal(mean, sd, lower = 0.0001, upper = 0.9999))
  if (arg %in% c("or", "rr", "hr", "lambdaa", "lambda2")) return(dist_normal(mean, sd, lower = 0.0001))
  dist_normal(mean, sd)
}

make_dist <- function(type, pars, shape = "normal") {
  p <- parse_values(pars)
  if (is.null(p) || !is.numeric(p)) stop("Enter the distribution's numbers, separated by commas.")
  switch(type,
    uniform = { if (length(p) != 2) stop("Uniform needs two numbers: min, max."); dist_uniform(p[1], p[2]) },
    triangular = { if (length(p) != 3) stop("Triangular needs three numbers: min, most likely, max."); dist_triangular(p[1], p[2], p[3]) },
    ci = { if (length(p) != 3) stop("Give the estimate, lower and upper limits."); dist_from_ci(p[1], p[2], p[3], type = shape) })
}

# Print with a wider console so tables do not wrap inside cards
wide <- function(x, width = 110) {
  old <- options(width = width)
  on.exit(options(old))
  print(x)
}

# Readable scenario table: rounded numbers, group sizes named
tidy_table <- function(df) {
  names(df) <- sub("^n_group\\.?([0-9]+)$", "n group \\1", names(df))
  names(df) <- sub("^n_total$", "total n", names(df))
  names(df) <- gsub("_", " ", names(df))
  for (nm in names(df)) {
    v <- df[[nm]]
    if (is.numeric(v) && any(abs(v - round(v)) > 1e-9, na.rm = TRUE)) df[[nm]] <- signif(v, 3)
    if (is.logical(v)) df[[nm]] <- ifelse(v, "yes", "no")
  }
  df
}
