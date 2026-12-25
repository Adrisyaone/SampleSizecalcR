# Methods-paragraph writer ----------------------------------------------------

.PM <- "<<PM>>"

.load_templates <- function() {
  path <- getOption("SampleSizeCalcR.templates")
  if (is.null(path)) path <- system.file("templates", "methods_en.txt", package = utils::packageName())
  if (!nzchar(path) || !file.exists(path)) stop("Template file not found.", call. = FALSE)
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(trimws(lines)) & !grepl("^\\s*#", lines)]
  keys <- trimws(sub("=.*$", "", lines))
  vals <- trimws(sub("^[^=]*=", "", lines))
  stats::setNames(as.list(vals), keys)
}

.fill <- function(tpl, tok) {
  m <- gregexpr("\\{[A-Za-z0-9_]+\\}", tpl)
  keys <- regmatches(tpl, m)[[1]]
  if (!length(keys)) return(tpl)
  vals <- vapply(keys, function(k) {
    nm <- substr(k, 2, nchar(k) - 1)
    v <- tok[[nm]]
    if (is.null(v) || length(v) == 0 || (length(v) == 1 && is.na(v))) paste0("[", gsub("_", " ", nm), "]") else as.character(v)[1]
  }, character(1))
  regmatches(tpl, m) <- list(vals)
  tpl
}

.default_labels <- c("Group 1", "Group 2", "Intervention", "Control", "Sample", "Events", "Pairs")

.unit_word <- function(x, n) {
  u <- x$unit
  if (u == "participants") return(if (n == 1) "participant" else "participants")
  if (u == "subjects") return(if (n == 1) "subject" else "subjects")
  if (u == "patients") return(if (n == 1) "patient" else "patients")
  if (u == "events") return(if (n == 1) "event" else "events")
  if (u == "pairs") return(if (n == 1) "pair" else "pairs")
  if (u == "cases") return(if (n == 1) "case" else "cases")
  if (u %in% c("person-time units", "person-time")) return("units of person-time")
  u
}

.n_text <- function(x, n, ctx, total = FALSE) {
  n <- unname(n)
  if (length(n) == 1) return(paste(.fmt_int(n), .unit_word(x, n)))
  g <- ctx$group_names
  per <- if (x$group_word %in% c("per arm", "per sequence")) x$group_word else "per group"
  if (x$family %in% c("auc", "auc_precision") && is.null(ctx$groups)) {
    out <- paste0(.fmt_int(n[1]), " people with the condition and ", .fmt_int(n[2]), " without")
    if (total) out <- paste0(out, " (", .fmt_int(sum(n)), " in total)")
    return(out)
  }
  if (x$family %in% c("casecontrol", "casecontrol_precision") && is.null(ctx$groups)) {
    out <- paste0(.fmt_int(n[1]), " cases and ", .fmt_int(n[2]), " controls")
  } else if (length(unique(n)) == 1) {
    out <- paste(.fmt_int(n[1]), .unit_word(x, n[1]), per)
  } else {
    if (FALSE) {
      out <- paste0(.fmt_int(n[1]), " cases and ", .fmt_int(n[2]), " controls")
    } else if (x$family %in% c("cohort", "cohort_precision") && is.null(ctx$groups)) {
      out <- paste0(.fmt_int(n[1]), " exposed and ", .fmt_int(n[2]), " unexposed participants")
    } else {
      out <- paste0(.fmt_int(n[1]), " ", .unit_word(x, n[1]), " ", g[1], " and ", .fmt_int(n[2]), " ", g[2])
    }
  }
  if (total) out <- paste0(out, " (", .fmt_int(sum(n)), " in total)")
  out
}

.src_text <- function(source, key, value_text) {
  if (is.list(source)) s <- source[[key]] else s <- source
  if (is.null(s) || !nzchar(s)) return(paste0(" [source of the ", value_text, " estimate]"))
  paste0(" (based on ", s, ")")
}

.short_ref <- function(x) {
  k <- x$refs[1]
  if (is.na(k) || is.null(k)) return("")
  r <- .ref_text(k, "short")
  if (!length(r)) "" else paste0(" (", r, ")")
}

.group_phrases <- function(x, groups) {
  g <- if (!is.null(groups)) groups else x$groups
  if (length(g) < 2) return(c("", ""))
  defaults <- is.null(groups) && all(g %in% .default_labels)
  if (defaults) {
    if (x$family %in% c("rct_binary", "rct_continuous", "rct_survival", "cluster")) return(c("[intervention]", "[control]"))
    return(c("[group 1]", "[group 2]"))
  }
  g
}

.main_src_key <- function(x) {
  switch(x$family,
    prevalence = "p", prop_test1 = "p0", two_props = "p1", two_props_precision = "p1",
    casecontrol = "p0", casecontrol_precision = "p0", cohort = "p0", cohort_precision = "p0",
    rate_test = "lambda0", two_rates = "lambda1", mean_precision = "sd", mean_test = "sd",
    two_means = "sd", two_means_precision = "sd", paired_means = "sd_diff",
    rct_binary = "p_control", rct_continuous = "sd", rct_survival = "hr", survival = "hr",
    correlation = "r", correlation_precision = "r", two_correlations = "r1", linear_regression = "f2",
    logistic = "p0", anova = "f", anova_rm = "f", chisq = "w", wilcoxon = "sd", mcnemar = "p10",
    diagnostic = , diagnostic_test = if (!is.null(x$inputs[["sens"]])) "sens" else "spec",
    auc = , auc_precision = "auc", kappa = "kappa", crossover = "sd_within", matched_casecontrol = "p0",
    repeated_measures = "sd", stepped_wedge = if (!is.null(x$inputs[["p1"]])) "p1" else "sd",
    poisson = "rate0", cox = "p_event", ordinal = "p_control", prediction = "r2_cs",
    single_arm = , simon = "p0", icc = , icc_precision = "rho", agreement = "sd_diff", "p")
}

.num_src_keys <- c("sd", "sd_diff", "hr", "lambda0", "lambda1", "r", "r1", "f2", "f", "w", "auc", "kappa", "sd_within", "icc",
                   "rate0", "r2_cs", "rho")

.effect_text <- function(x, i, g) {
  switch(x$family,
    two_props = sprintf("a difference between %s and %s", .pct(i[["p1"]]), .pct(i[["p2"]])),
    prop_test1 = sprintf("a proportion of %s against %s", .pct(i[["pa"]]), .pct(i[["p0"]])),
    casecontrol = sprintf("an odds ratio of %s", .fmt_num(i[["or"]], 1)),
    cohort = sprintf("a relative risk of %s", .fmt_num(i[["rr"]], 1)),
    two_means = , rct_continuous = sprintf("a difference in means of %s", .fmt_num(i[["delta"]], 2)),
    paired_means = sprintf("a mean difference of %s", .fmt_num(i[["delta"]], 2)),
    mean_test = sprintf("a mean of %s against %s", .fmt_num(i[["mua"]], 2), .fmt_num(i[["mu0"]], 2)),
    rate_test = sprintf("a rate of %s against %s", .fmt_num(i[["lambdaa"]], 2), .fmt_num(i[["lambda0"]], 2)),
    two_rates = sprintf("rates of %s and %s", .fmt_num(i[["lambda1"]], 2), .fmt_num(i[["lambda2"]], 2)),
    rct_binary = sprintf("a change in the proportion from %s with %s to %s with %s", .pct(i[["p_control"]]), g[2], .pct(i[["p_treatment"]]), g[1]),
    survival = , rct_survival = sprintf("a hazard ratio of %s", .fmt_num(i[["hr"]], 1)),
    cluster = .effect_text(x$extra$base, i, g),
    correlation = sprintf("a correlation of %s", .fmt_num(i[["r"]], 2)),
    two_correlations = sprintf("correlations of %s and %s", .fmt_num(i[["r1"]], 2), .fmt_num(i[["r2"]], 2)),
    linear_regression = sprintf("an effect size f-squared of %s", .fmt_num(i[["f2"]], 3)),
    logistic = , matched_casecontrol = sprintf("an odds ratio of %s", .fmt_num(i[["or"]], 2)),
    anova = , anova_rm = sprintf("an effect size f of %s", .fmt_num(i[["f"]], 3)),
    chisq = sprintf("an effect size w of %s", .fmt_num(i[["w"]], 3)),
    wilcoxon = , crossover = , repeated_measures = sprintf("a difference in means of %s", .fmt_num(i[["delta"]], 2)),
    mcnemar = sprintf("discordant proportions of %s and %s", .pct(i[["p10"]]), .pct(i[["p01"]])),
    auc = sprintf("an AUC of %s against %s", .fmt_num(i[["auc"]], 2), .fmt_num(i[["auc0"]], 2)),
    kappa = sprintf("a kappa of %s against %s", .fmt_num(i[["kappa"]], 2), .fmt_num(i[["kappa0"]], 2)),
    diagnostic_test = .diag_values(i, null = FALSE, against = TRUE),
    stepped_wedge = if (!is.null(i[["p1"]])) sprintf("a change in the proportion from %s to %s", .pct(i[["p1"]]), .pct(i[["p2"]]))
                    else sprintf("a difference in means of %s", .fmt_num(i[["delta"]], 2)),
    poisson = sprintf("a rate ratio of %s", .fmt_num(i[["rr"]], 3)),
    cox = sprintf("a hazard ratio of %s", .fmt_num(i[["hr"]], 3)),
    ordinal = sprintf("a common odds ratio of %s", .fmt_num(i[["or"]], 3)),
    icc = sprintf("an intraclass correlation of %s against %s", .fmt_num(i[["rho"]], 3), .fmt_num(i[["rho0"]], 3)),
    "the anticipated effect")
}

.diag_values <- function(i, null = FALSE, against = FALSE) {
  parts <- character()
  for (m in c("sens", "spec")) {
    v <- i[[if (null) paste0(m, "0") else m]]
    if (is.null(v)) next
    lab <- if (m == "sens") "sensitivity" else "specificity"
    txt <- paste("a", lab, "of", .pct(v))
    if (against && !is.null(i[[paste0(m, "0")]])) txt <- paste(txt, "against", .pct(i[[paste0(m, "0")]]))
    parts <- c(parts, txt)
  }
  paste(parts, collapse = " and ")
}

# Tokens for the designs added in 0.3.0.
.tokens_more <- function(x, i, tok, ctx, g) {
  num <- c("r", "r0", "r1", "r2", "f", "f2", "w", "auc", "auc0", "kappa", "kappa0", "phi", "epsilon", "sd_within", "r2_reduced", "r2_other")
  for (nm in num) if (!is.null(i[[nm]]) && is.numeric(i[[nm]])) tok[[nm]] <- .fmt_num(i[[nm]], 3)
  int <- c("df", "k", "controls", "predictors", "tested", "covariates", "measures", "steps", "baseline", "followup", "groups")
  for (nm in int) if (!is.null(i[[nm]]) && is.numeric(i[[nm]])) tok[[nm]] <- .fmt_int(i[[nm]])
  for (nm in c("sens", "spec", "prev", "p10", "p01", "sens0", "spec0", "prop_exposed")) if (!is.null(i[[nm]])) tok[[nm]] <- .pct(i[[nm]])
  fam <- x$family
  tok$index_test <- ctx$exposure %||% NULL
  tok$plural_s <- ""
  if (fam == "correlation_precision" && !is.null(i[["d"]])) tok$d <- .fmt_num(i[["d"]], 3)
  if (fam == "auc_precision" && !is.null(i[["d"]])) tok$d <- .fmt_num(i[["d"]], 3)
  if (fam == "linear_regression") {
    tok$tested_text <- if (identical(i[["tested"]], i[["predictors"]])) "whether the predictors together explain any of its variance"
                       else paste0("whether ", .fmt_int(i[["tested"]]), " of them add to the variance explained by the others")
    tok$r2_text <- if (!is.null(i[["r2"]])) paste0(" (R-squared of ", .fmt_num(i[["r2"]], 3),
                                                  if (!is.null(i[["r2_reduced"]]) && i[["r2_reduced"]] > 0) paste0(" against ", .fmt_num(i[["r2_reduced"]], 3), " without them") else "", ")") else ""
  }
  if (fam == "logistic") {
    cont <- identical(i[["predictor"]], "continuous")
    tok$logistic_text <- if (cont) paste0("an event probability of ", .pct(i[["p0"]]), " at the mean of the predictor")
                         else paste0("an event probability of ", .pct(i[["p0"]]), " among the unexposed, with ", .pct(i[["prop_exposed"]]), " exposed")
    tok$or_unit <- if (cont) "per standard deviation increase in the predictor" else "for exposed versus unexposed"
    tok$r2_other_text <- if (isTRUE(i[["r2_other"]] > 0)) paste0(", inflated for the predictor's correlation with the other covariates (R-squared ", .fmt_num(i[["r2_other"]], 2), ")") else ""
  }
  if (fam == "anova") {
    tok$ancova_text <- if (isTRUE(i[["covariates"]] > 0)) paste0(", adjusting for ", .fmt_int(i[["covariates"]]), " covariate", if (i[["covariates"]] > 1) "s" else "", " (analysis of covariance)") else ""
    tok$means_text <- if (!is.null(i[["means"]])) paste0(" (group means of ", paste(.fmt_num(i[["means"]], 3), collapse = ", "), " with a standard deviation of ", .fmt_num(i[["sd"]], 3), ")") else ""
  }
  if (fam == "anova_rm") {
    tok$rm_effect <- switch(i[["effect"]], within = "within-subject (change over time)", between = "between-group", interaction = "group-by-time interaction")
    tok$groups_text <- if (isTRUE(i[["groups"]] > 1)) paste0(" in ", .fmt_int(i[["groups"]]), " groups") else ""
    tok$eps_text <- if (isTRUE(i[["epsilon"]] < 1)) paste0(" and a nonsphericity correction of ", .fmt_num(i[["epsilon"]], 3)) else ""
  }
  if (fam == "chisq") tok$plural_s <- if (isTRUE(i[["df"]] > 1)) "s" else ""
  if (fam == "wilcoxon") {
    tok$are <- formatC(.are[[i[["parent"]]]], format = "f", digits = 3)
    tok$parent <- i[["parent"]]
  }
  if (fam %in% c("diagnostic", "diagnostic_test")) {
    tok$accuracy_text <- paste(c(if (!is.null(i[["sens"]]) && (fam == "diagnostic" || !is.null(i[["sens0"]]))) "sensitivity",
                                 if (!is.null(i[["spec"]]) && (fam == "diagnostic" || !is.null(i[["spec0"]]))) "specificity"), collapse = " and ")
    tok$accuracy_values <- .diag_values(i)
    tok$null_values <- .diag_values(i, null = TRUE)
    ex <- x$extra$expected
    if (!is.null(ex)) tok$cases_text <- paste0("of whom about ", .fmt_int(floor(ex[["cases"]])), " are expected to have ", ctx$outcome %||% "the condition",
                                              " and ", .fmt_int(ceiling(ex[["noncases"]])), " not")
  }
  if (fam == "crossover") {
    g2 <- if (!is.null(ctx$groups)) ctx$groups else c("[treatment A]", "[treatment B]")
    tok$trt_a <- g2[1]
    tok$trt_b <- g2[2]
  }
  if (fam == "matched_casecontrol") {
    tok$control_word <- if (isTRUE(i[["controls"]] == 1)) "control" else "controls"
    tok$controls_text <- paste0(" (with ", .fmt_int(x$extra$controls %||% (i[["controls"]] * x$n_unadjusted[1])), " matched controls)")
  }
  if (fam == "poisson") {
    cont <- identical(i[["predictor"]], "continuous")
    tok$rr <- .fmt_num(i[["rr"]], 3)
    tok$rr_unit <- if (cont) "per standard deviation increase in the predictor" else "for exposed versus unexposed"
    tok$poisson_text <- paste0("an event rate of ", .fmt_num(i[["rate0"]], 3), if (cont) " at the mean of the predictor" else " among the unexposed",
                               if (!cont) paste0(", ", .pct(i[["prop_exposed"]]), " exposed") else "",
                               " and a mean follow-up of ", .fmt_num(i[["exposure"]], 3),
                               if (isTRUE(i[["dispersion"]] != 1)) paste0(", with overdispersion of ", .fmt_num(i[["dispersion"]], 3)) else "")
  }
  if (fam == "cox") {
    cont <- identical(i[["predictor"]], "continuous")
    tok$hr <- .fmt_num(i[["hr"]], 3)
    tok$hr_unit <- if (cont) "per standard deviation increase in the predictor" else paste0("for exposed versus unexposed (", .pct(i[["prop_exposed"]]), " exposed)")
    tok$p_event <- .pct(i[["p_event"]])
    tok$events <- .fmt_int(x$extra$events)
    tok$r2_other_text <- if (isTRUE(i[["r2_other"]] > 0)) paste0(", allowing for the predictor's correlation with the other covariates (R-squared ", .fmt_num(i[["r2_other"]], 2), ")") else ""
  }
  if (fam == "ordinal") {
    tok$categories <- .fmt_int(length(i[["p_control"]]))
    tok$pc_text <- paste(vapply(i[["p_control"]], .pct, ""), collapse = ", ")
    tok$group_name_1 <- paste("in", g[1])
    tok$or <- .fmt_num(i[["or"]], 3)
  }
  if (fam == "prediction") {
    cr <- x$extra$criteria
    tok$parameters <- .fmt_int(i[["parameters"]])
    tok$prevalence <- .pct(i[["prevalence"]])
    tok$r2cs <- .fmt_num(i[["r2_cs"]], 3)
    tok$r2_note <- if (identical(x$extra$r2_source, "given")) "" else paste0(" (", x$extra$r2_source, ")")
    tok$events <- .fmt_int(ceiling(x$extra$events))
    tok$epp <- .fmt_num(x$extra$epp, 1)
    tok$shrinkage <- .fmt_num(i[["shrinkage"]], 2)
    tok$optimism <- .fmt_num(i[["optimism"]], 2)
    tok$margin <- .fmt_num(i[["margin"]], 2)
    tok$n_c1 <- .fmt_int(cr[["shrinkage"]]); tok$n_c2 <- .fmt_int(cr[["optimism"]]); tok$n_c3 <- .fmt_int(cr[["prevalence"]])
  }
  if (fam %in% c("single_arm", "simon")) {
    manuscript <- ctx$stage == "manuscript"
    tok$p0 <- .pct(i[["p0"]]); tok$p1 <- .pct(i[["p1"]])
    tok$would_be <- if (manuscript) "was to be" else "will be"
    tok$would_be_pl <- if (manuscript) "were to be" else "will be"
    tok$responded <- if (manuscript) "responded" else "respond"
    if (fam == "single_arm") tok$r_resp <- .fmt_int(x$extra$r)
    else {
      e <- x$extra
      tok$design <- e$design %||% i[["design"]]
      tok$n1 <- .fmt_int(e$n1); tok$r1 <- .fmt_int(e$r1); tok$n2 <- .fmt_int(e$n - e$n1)
      tok$n_max <- .fmt_int(e$n); tok$r <- .fmt_int(e$r)
      tok$en <- .fmt_num(e$en, 1); tok$pet <- .pct(e$pet)
    }
  }
  if (fam %in% c("icc", "icc_precision")) {
    tok$raters <- .fmt_int(i[["raters"]])
    tok$rho <- .fmt_num(i[["rho"]], 3)
    if (!is.null(i[["rho0"]])) tok$rho0 <- .fmt_num(i[["rho0"]], 3)
    if (fam == "icc_precision") tok$d <- .fmt_num(i[["d"]], 3)
  }
  if (fam == "agreement") {
    tok$sd_diff <- .fmt_num(i[["sd_diff"]], 3)
    tok$d <- .fmt_num(i[["d"]], 3)
  }
  if (fam == "repeated_measures") {
    tok$rm_analysis <- switch(i[["analysis"]], ancova = "analysis of covariance on the baseline mean",
                              change = "the change from the baseline mean", posttest = "the mean of the follow-up measurements")
  }
  if (fam == "stepped_wedge") {
    tok$sw_effect <- if (!is.null(i[["p1"]])) paste0("proportions with ", ctx$outcome %||% "[outcome]", " of ", .pct(i[["p1"]]), " under control and ", .pct(i[["p2"]]), " under the intervention")
                     else paste0("a difference in mean ", ctx$outcome %||% "[outcome]", " of ", .fmt_num(i[["delta"]], 2), " with a standard deviation of ", .fmt_num(i[["sd"]], 2))
    tok$clusters <- .fmt_int(x$extra$clusters)
    tok$cps <- .fmt_int(x$extra$clusters_per_step)
    tok$m <- .fmt_int(x$extra$cluster_size)
    tok$periods <- .fmt_int(x$extra$periods)
    tok$baseline_periods <- paste(.fmt_int(i[["baseline"]]), if (isTRUE(i[["baseline"]] == 1)) "baseline period" else "baseline periods")
    tok$n_total <- .fmt_int(sum(x$n_unadjusted))
  }
  tok
}

.tokens <- function(x, ctx) {
  i <- x$inputs
  manuscript <- ctx$stage == "manuscript"
  g <- .group_phrases(x, ctx$groups)
  ctx$group_names <- c(paste("with", g[1]), paste("with", g[2]))
  if (x$family %in% c("two_props", "two_props_precision", "two_means", "two_means_precision", "two_rates", "survival")) {
    ctx$group_names <- c(paste("in", g[1]), paste("in", g[2]))
  }
  if (x$family %in% c("rct_binary", "rct_continuous", "rct_survival", "cluster")) {
    ctx$group_names <- c(paste("in the", g[1], "arm"), paste("in the", g[2], "arm"))
    if (all(g == c("[intervention]", "[control]"))) ctx$group_names <- c("in the [intervention] arm", "in the [control] arm")
  }
  src_key <- .main_src_key(x)
  main_val <- i[[src_key]]
  main_txt <- if (is.null(main_val)) "assumed" else if (length(main_val) > 1) "category proportions"
              else if (src_key %in% .num_src_keys) .fmt_num(main_val, 3) else .pct(main_val)
  tok <- list(
    pm = .PM,
    were = if (manuscript) "were" else "are",
    was = if (manuscript) "was" else "is",
    is_was = if (manuscript) "was" else "is",
    had = if (manuscript) "had" else "will have",
    had_est = if (manuscript) "was" else "will be",
    outcome = ctx$outcome, exposure = ctx$exposure,
    a_outcome = if (is.null(ctx$outcome)) "an [outcome]" else paste(if (grepl("^[aeiouAEIOU]", ctx$outcome)) "an" else "a", ctx$outcome),
    population_in = if (!is.null(ctx$population)) paste0(" in ", ctx$population) else "",
    g1 = g[1], g2 = g[2],
    ref = if (ctx$citations) .short_ref(x) else "",
    alpha = if (!is.null(x$alpha)) .fmt_pct(x$alpha, NULL) else NULL,
    sides = if (!is.null(x$sides)) .ordinal_side(x$sides) else NULL,
    power = if (!is.null(x$target_power)) .fmt_pct(x$target_power) else NULL,
    power_achieved = if (!is.null(x$power)) .fmt_pct(x$power, 1) else NULL,
    conf = if (!is.null(x$conf)) .fmt_pct(x$conf) else NULL,
    test_name = if (identical(x$method, "z")) "z-test" else "t-test",
    src = .src_text(ctx$source, src_key, main_txt),
    margin_src = if (!is.null(ctx$margin_justification)) paste0(" (", ctx$margin_justification, ")") else " [justification for the margin]"
  )
  if (!is.null(i[["p"]])) tok$p <- .pct(i[["p"]])
  if (!is.null(i[["d"]])) tok$d <- if (x$family %in% c("mean_precision", "two_means_precision")) .fmt_num(i[["d"]], 3) else .fmt_num(100 * i[["d"]], 1)
  if (!is.null(i[["rel"]])) tok$rel <- .pct(i[["rel"]])
  for (nm in c("p0", "pa", "p1", "p2", "p_control", "p_treatment")) if (length(i[[nm]]) == 1) tok[[nm]] <- .pct(i[[nm]])
  for (nm in c("or", "rr", "hr")) if (!is.null(i[[nm]])) tok[[nm]] <- .fmt_num(i[[nm]], 1)
  for (nm in c("lambda0", "lambdaa", "lambda1", "lambda2", "sd", "sd2", "sd_diff", "mu0", "mua", "delta", "rho", "icc")) {
    if (!is.null(i[[nm]])) tok[[nm]] <- .fmt_num(i[[nm]], 2)
  }
  if (!is.null(i[["N"]])) tok$N <- .fmt_int(i[["N"]])
  if (!is.null(i[["d_star"]])) tok$d_star <- i[["d_star"]]
  tok$n <- .fmt_int(x$n_unadjusted[1])
  if (!is.null(x$extra$d_star)) tok$d_star <- x$extra$d_star
  if (x$family == "lqas_rule") tok$conf_from_alpha <- .pct(1 - x$alpha)
  if (!is.null(i[["duration"]])) tok$duration_text <- paste0(" over a study duration of ", .fmt_num(i[["duration"]], 3))
  else tok$duration_text <- if (x$family == "two_rates" && identical(x$method, "subjects")) " with follow-up until the event" else ""
  k <- i[["ratio"]] %||% 1
  tok$allocation <- if (isTRUE(all.equal(k, 1))) "1:1" else paste0(.fmt_num(k, 2), ":1")
  tok$hypothesis <- if (!is.null(i[["hypothesis"]])) .hyp_label(i[["hypothesis"]]) else NULL
  if (!is.null(i[["p_control"]]) && !is.null(i[["p_treatment"]])) tok$diff_text <- paste0("difference of ", .fmt_num(100 * abs(i[["p_treatment"]] - i[["p_control"]]), 1), " percentage points")
  if (!is.null(i[["margin"]])) {
    tok$margin <- .fmt_num(i[["margin"]], 2)
    tok$margin_pts <- .fmt_num(100 * i[["margin"]], 1)
  }
  tok$analysis_text <- if (identical(i[["analysis"]], "ancova")) paste0(", with analysis of covariance adjusting for the baseline value (assumed baseline-outcome correlation ", .fmt_num(i[["rho"]], 2), ")")
    else if (identical(i[["analysis"]], "change")) paste0(", analysing change from baseline (assumed correlation ", .fmt_num(i[["rho"]], 2), ")") else ""
  if (!is.null(i[["median_control"]]) && !is.null(i[["median_treatment"]])) tok$median_text <- paste0(" (median time to ", ctx$outcome %||% "[outcome]", " of ", .fmt_num(i[["median_treatment"]], 3), " with ", g[1], " vs ", .fmt_num(i[["median_control"]], 3), " with ", g[2], ")")
  else tok$median_text <- ""
  if (x$family %in% c("survival", "rct_survival")) {
    ev <- x$extra$events %||% x$n_unadjusted
    tok$events <- .fmt_int(ev)
    if (x$unit != "events" && !is.null(i[["p_event"]])) {
      pe <- i[["p_event"]]
      tok$events_to_n <- paste0(", which corresponds to ", .n_text(x, x$n_unadjusted, ctx), " given event probabilities of ",
                                .pct(pe[1]), " ", ctx$group_names[1], " and ", .pct(pe[2]), " ", ctx$group_names[2],
                                if (!is.null(i[["accrual"]])) paste0(" (exponential survival, ", .fmt_num(i[["accrual"]], 3), " time units of uniform accrual and ", .fmt_num(i[["follow_up"]], 3), " of further follow-up)") else "")
    } else tok$events_to_n <- ""
  }
  tok$n_groups <- .n_text(x, x$n_unadjusted, ctx, total = !length(x$adjustments) && length(x$n_unadjusted) > 1 && x$family != "cluster")
  if (!is.null(x$precision)) tok$precision_text <- gsub("\\+/-|\u00b1", .PM, x$precision$display)
  if (x$solved_for %in% c("power", "effect")) tok$effect_text <- .effect_text(x, i, g)
  if (x$solved_for == "effect") {
    ev <- x$effect$value
    tok$effect_text <- paste("a minimum", x$effect$label, "of",
                             if (grepl("proportion", x$effect$label)) .pct(ev) else .fmt_num(ev, if (abs(ev) < 1) 3 else 1))
  }
  tok <- .tokens_more(x, i, tok, ctx, g)
  list(tok = tok, ctx = ctx)
}

.main_key <- function(x) {
  fam <- x$family
  if (x$solved_for == "power") return("fixed_power")
  if (x$solved_for == "effect") return("fixed_effect")
  if (x$solved_for == "precision") return(if (fam == "prevalence") "prevalence_fixed" else "precision_fixed")
  if (fam == "prevalence" && !is.null(x$inputs[["rel"]])) return("prevalence_rel")
  hyp <- x$inputs[["hypothesis"]]
  if (fam %in% c("rct_binary", "rct_continuous", "rct_survival", "crossover") && !is.null(hyp) && hyp != "superiority") {
    return(paste0(fam, switch(hyp, noninferiority = "_ni", equivalence = "_eq", superiority_margin = "_sm")))
  }
  if (fam == "wilcoxon" && isTRUE(x$inputs[["paired"]])) return("wilcoxon_paired")
  fam
}

#' Write the sample size paragraph for a protocol or manuscript
#'
#' Turns a result into a methods paragraph: the assumptions and their
#' sources, the test, power and significance level, the required n, each
#' adjustment, and the software. Details you do not supply become visible
#' placeholders such as `[outcome]` rather than invented text.
#'
#' @param x An `ss` object, or an `ss_scenarios` object together with
#'   `chosen`.
#' @param outcome Name of the outcome, e.g. "30-day surgical-site infection".
#' @param groups Names of the two groups or arms, in the order of `x`.
#' @param exposure Exposure (case-control and cohort designs), predictor
#'   (regression and correlation designs) or the index test (diagnostic
#'   accuracy designs).
#' @param population Study population, e.g. "children under five in X".
#' @param source Where the assumed values come from: one string, or a named
#'   list by argument (e.g. `list(p_control = "the 2024 audit", sd = "a pilot study")`).
#' @param margin_justification Why the non-inferiority or equivalence margin
#'   was chosen.
#' @param cluster_unit What the clusters are (e.g. "clinic"), for cluster designs.
#' @param stage `"manuscript"` (past tense) or `"protocol"` (present/future).
#' @param format `"text"`, `"markdown"`, `"latex"` or `"html"`.
#' @param software Add the sentence naming R and SampleSizeCalcR versions?
#' @param citations Cite the formula's source in the text?
#' @param chosen For `ss_scenarios` input: the scenario (row number or an
#'   `ss` object from [ss_pick()]). The other scenarios become a
#'   sensitivity sentence.
#' @param scenarios An `ss_scenarios` object to summarise in a sensitivity
#'   sentence.
#' @param uncertainty An `ss_uncertainty` object to summarise in a sentence.
#' @return A character string of class `ss_text`.
#' @examples
#' x <- ss_rct_binary(p_control = 0.25, p_treatment = 0.15, dropout = 0.10)
#' ss_write(x, outcome = "30-day surgical-site infection",
#'          groups = c("chlorhexidine", "povidone-iodine"),
#'          source = "the hospital's 2024 infection audit")
#' ss_write(ss_prevalence(p = 0.2, d = 0.05, deff = 2), stage = "protocol")
#' @export
ss_write <- function(x, outcome = NULL, groups = NULL, exposure = NULL,
                     population = NULL, source = NULL, margin_justification = NULL,
                     cluster_unit = NULL, stage = c("manuscript", "protocol"),
                     format = c("text", "markdown", "latex", "html"),
                     software = TRUE, citations = TRUE, chosen = NULL,
                     scenarios = NULL, uncertainty = NULL) {
  stage <- match.arg(stage)
  format <- match.arg(format)
  if (inherits(x, c("ss_assurance", "ss_bayes_n"))) {
    return(.write_bayes(x, outcome = outcome, groups = groups, exposure = exposure, population = population,
                        source = source, stage = stage, format = format, software = software, citations = citations))
  }
  if (inherits(x, "ss_scenarios")) {
    scenarios <- x
    if (is.null(chosen)) chosen <- ss_pick(x, quiet = TRUE)
    x <- if (is_ss(chosen)) chosen else attr(scenarios, "results")[[chosen]]
  }
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  if (is.null(scenarios) && !is.null(x$extra$scenarios)) scenarios <- x$extra$scenarios
  tp <- .load_templates()
  ctx <- list(outcome = outcome, groups = groups, exposure = exposure, population = population,
              source = source, margin_justification = margin_justification, stage = stage,
              citations = citations)
  if (x$family == "cluster") {
    base <- x$extra$base
    tk <- .tokens(base, ctx)
    key <- .main_key(base)
    sentences <- .fill(tp[[key]] %||% tp$intro_power, tk$tok)
    tok <- tk$tok
    if (is.null(cluster_unit)) {
      tok$cluster_unit <- "[cluster unit]"
      tok$cluster_unit_plural <- "[clusters]"
    } else {
      tok$cluster_unit <- cluster_unit
      tok$cluster_unit_plural <- paste0(cluster_unit, if (grepl("s$", cluster_unit)) "es" else "s")
    }
    tok$icc <- .fmt_num(x$inputs[["icc"]], 2)
    tok$m <- .fmt_num(x$extra$cluster_size, 3)
    tok$cv_text <- if (isTRUE(x$inputs[["cv"]] > 0)) paste0(", coefficient of variation of cluster size ", .fmt_num(x$inputs[["cv"]], 2)) else ""
    tok$deff <- .fmt_num(x$extra$deff, 3)
    tok$n_after <- .n_text(x, x$n, tk$ctx, total = TRUE)
    tok$attrition_text <- if (isTRUE(x$extra$attrition > 0)) paste0(" after allowing for ", .fmt_pct(x$extra$attrition), " loss to follow-up") else ""
    tok$clusters <- paste(unique(x$extra$clusters), collapse = " / ")
    tok$per_arm <- "per arm"
    sentences <- c(sentences, .fill(tp$cluster, tok))
  } else {
    tk <- .tokens(x, ctx)
    tok <- tk$tok
    key <- .main_key(x)
    sentences <- .fill(tp[[key]] %||% tp$intro_power, tok)
    adj <- x$adjustments
    for (j in seq_along(adj)) {
      a <- adj[[j]]
      last <- j == length(adj)
      at <- tok
      at$n <- .n_text(x, a$to, tk$ctx, total = last && length(a$to) > 1)
      if (a$type == "fpc") at$N <- .fmt_int(a$value)
      if (a$type == "deff") {
        at$deff <- .fmt_num(a$value, 3)
        at$deff_detail <- if (!is.null(a$icc)) paste0(", from an intracluster correlation coefficient of ", .fmt_num(a$icc, 2), " and a mean cluster size of ", .fmt_num(a$cluster_size, 3)) else ""
      }
      if (a$type %in% c("nonresponse", "dropout")) at$rate <- .fmt_pct(a$value)
      sentences <- c(sentences, .fill(tp[[paste0("adjust_", a$type)]], at))
    }
  }
  i <- x$inputs
  if (!is.null(i[["alpha_nominal"]]) && !isTRUE(all.equal(i[["alpha_nominal"]], i[["alpha"]]))) {
    sentences <- c(sentences, .fill(tp$multiplicity, list(comparisons = x$args[["comparisons"]], alpha_adjust = paste0(toupper(substr(x$args[["alpha_adjust"]], 1, 1)), substring(x$args[["alpha_adjust"]], 2)))))
  }
  if (!is.null(scenarios)) {
    df <- as.data.frame(unclass(scenarios))
    varied <- attr(scenarios, "varied")
    rng <- vapply(varied, function(v) {
      vals <- df[[v]]
      lab <- .var_label(v)
      if (is.numeric(vals) && v %in% c("d", "margin") && all(vals < 1)) {
        r <- .fmt_num(100 * range(vals), 1)
        paste0(lab, " from ", .PM, r[1], " to ", .PM, r[2], " points")
      } else if (is.numeric(vals)) {
        f <- .fmt_level(range(vals), v)
        if (f[1] == f[2]) paste(lab, f[1]) else paste0(lab, " from ", f[1], " to ", f[2])
      } else paste(lab, paste(unique(vals), collapse = "/"))
    }, character(1))
    sentences <- c(sentences, .fill(tp$sensitivity, list(ranges = paste(rng, collapse = ", "),
      nmin = .fmt_int(min(df$n_total, na.rm = TRUE)), nmax = .fmt_int(max(df$n_total, na.rm = TRUE)))))
  }
  if (!is.null(uncertainty)) sentences <- c(sentences, .uncertainty_sentence(uncertainty, tp))
  if (software) sentences <- c(sentences, .fill(tp$software, list(r_version = x$r_version, version = x$version)))
  txt <- paste(sentences, collapse = " ")
  txt <- .format_text(txt, format)
  structure(txt, class = c("ss_text", "character"), format = format)
}

.and_list <- function(x) {
  if (length(x) <= 1) return(paste(x))
  if (length(x) == 2) return(paste(x, collapse = " and "))
  paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
}

.var_label <- function(v) {
  lab <- c(p = "prevalence", d = "precision", rel = "relative precision", conf = "confidence",
           power = "power", alpha = "alpha", delta = "difference", sd = "SD", sd1 = "SD in group 1", sd2 = "SD in group 2",
           mu = "mean", mu0 = "null mean", mua = "anticipated mean", pa = "anticipated proportion",
           lambda = "rate", lambda0 = "null rate", lambdaa = "anticipated rate", lambda1 = "rate in group 1", lambda2 = "rate in group 2",
           rho = "correlation", p_event = "event probability", median_control = "control median", or = "odds ratio",
           rr = "relative risk", hr = "hazard ratio", p0 = "baseline proportion", p1 = "proportion in group 1",
           p2 = "proportion in group 2", p_control = "control proportion", p_treatment = "intervention proportion",
           dropout = "dropout", nonresponse = "non-response", deff = "design effect", icc = "ICC",
           ratio = "allocation ratio", n = "n")
  if (v %in% names(lab)) lab[[v]] else v
}

.format_text <- function(txt, format) {
  pm_txt <- if (.utf8()) intToUtf8(177) else "+/-"
  switch(format,
    text = , markdown = gsub(.PM, pm_txt, txt, fixed = TRUE),
    latex = {
      t <- gsub("\\", "\\textbackslash{}", txt, fixed = TRUE)
      t <- gsub("([%&#_$])", "\\\\\\1", t)
      gsub(.PM, "$\\pm$", t, fixed = TRUE)
    },
    html = {
      t <- gsub("&", "&amp;", txt, fixed = TRUE)
      t <- gsub("<<PM>>", "&plusmn;", t, fixed = TRUE)
      t <- gsub("<", "&lt;", t, fixed = TRUE)
      t <- gsub(">", "&gt;", t, fixed = TRUE)
      paste0("<p>", t, "</p>")
    })
}

#' @export
print.ss_text <- function(x, ...) {
  if (identical(attr(x, "format"), "text") || identical(attr(x, "format"), "markdown")) {
    cat(strwrap(unclass(x), width = max(40, getOption("width") - 2)), sep = "\n")
  } else cat(unclass(x), "\n")
  invisible(x)
}

.pct <- function(p) {
  if (is.null(p) || is.na(p)) return("NA")
  v <- 100 * p
  if (abs(v - round(v)) < 1e-6) paste0(round(v), "%") else paste0(formatC(v, format = "f", digits = 1), "%")
}

.uncertainty_sentence <- function(u, tp) {
  labs <- vapply(names(u$dists), .var_label, character(1))
  tok <- list(inputs = .and_list(paste("the", labs)),
              dists = paste(paste0(labs, ": ", vapply(u$dists, function(d) d$label, "")), collapse = "; "),
              median = .fmt_int(u$quantiles[["median"]]), p80 = .fmt_int(u$quantiles[["p80"]]),
              planned = .fmt_int(u$planned_n), prob_enough = .pct(u$prob_enough))
  if (!is.na(u$expected_power)) {
    tok$avg_power <- .pct(u$expected_power)
    tok$prob_power <- .pct(u$prob_power)
    tok$power <- .pct(u$target_power)
    return(.fill(tp$uncertainty, tok))
  }
  .fill(tp$uncertainty_precision, tok)
}

.write_bayes <- function(b, outcome, groups, exposure, population, source, stage, format, software, citations) {
  tp <- .load_templates()
  res <- if (inherits(b, "ss_bayes_n")) b$result else b
  x <- res$design
  ctx <- list(outcome = outcome, groups = groups, exposure = exposure, population = population,
              source = source, stage = stage, citations = citations)
  tk <- .tokens(x, ctx)
  tok <- tk$tok
  ref <- x$extra$n_ref %||% 1
  nvec <- x$n_unadjusted / x$n_unadjusted[ref] * res$n
  tok$n_groups <- .n_text(x, ss_round(nvec), tk$ctx, total = length(nvec) > 1)
  tok$effect_name <- switch(res$effect, delta = "difference in means", p_treatment = "proportion in the intervention arm",
                            p2 = "proportion in group 2", or = "odds ratio", rr = "relative risk", hr = "hazard ratio",
                            mua = "mean", pa = "proportion", lambdaa = "rate", lambda2 = "rate in group 2", res$effect)
  tok$prior <- .prior_label(res$prior)
  tok$prior_src <- if (is.null(source)) " [source of the prior]" else paste0(" (based on ", if (is.list(source)) source[[1]] else source, ")")
  tok$assurance <- .pct(res$assurance)
  tok$power_assumed <- .pct(res$power_at_assumed)
  tok$success_text <- if (res$success == "frequentist") "a statistically significant result in the favourable direction" else "success as defined below"
  tok$ref <- if (citations) " (O'Hagan et al., 2005)" else ""
  key <- if (inherits(b, "ss_bayes_n")) "bayes_n" else "bayes_assurance"
  if (inherits(b, "ss_bayes_n")) {
    tok$n_freq <- .fmt_int(b$n_frequentist)
    tok$per_word <- if (length(x$n) > 1) x$group_word else "participants"
    tok$power_freq <- .pct(x$power %||% x$target_power)
  }
  sentences <- .fill(tp[[key]], tok)
  if (res$success == "posterior") {
    sentences <- c(sentences, .fill(tp$bayes_posterior, list(threshold = .fmt_num(res$threshold, 3),
      a_mean = .fmt_num(res$analysis_prior$mean, 3), a_sd = .fmt_num(res$analysis_prior$sd, 3), type1 = .fmt_pct(res$oc[["type1"]], 1))))
  }
  if (software) sentences <- c(sentences, .fill(tp$software, list(r_version = x$r_version, version = x$version)))
  txt <- .format_text(paste(sentences, collapse = " "), format)
  structure(txt, class = c("ss_text", "character"), format = format)
}
