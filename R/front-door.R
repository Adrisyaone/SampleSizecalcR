# One front door: sample_size() ---------------------------------------------

.arg_help_more <- c(
  n = "the sample size (first group, the control arm, or as the design defines it)",
  ratio = "the allocation ratio (size of the second group per person in the first)",
  sides = "1 or 2 for a one- or two-sided test", margin = "the non-inferiority, equivalence or superiority margin",
  delta0 = "another name for margin (Zhong 2009 writes the margin as delta0)",
  hypothesis = "\"superiority\", \"noninferiority\", \"equivalence\" or \"superiority_margin\"", method = "the formula variant",
  N = "the population size (finite population correction)", deff = "the design effect",
  dropout = "the expected loss to follow-up", nonresponse = "the expected non-response",
  rounding = "how to round: \"ceiling\", \"nearest\" or \"none\"", labels = "the group names",
  controls = "the number of controls per case", phi = "the correlation of exposure within matched sets",
  baseline = "the number of measurements (or periods) before the intervention",
  followup = "the number of measurements after randomisation", analysis = "the analysis: \"ancova\", \"change\" or \"posttest\"",
  predictors = "the number of predictors in the model", tested = "the number of predictors tested",
  r2_other = "the R-squared of the predictor on the other covariates", prop_exposed = "the proportion exposed (binary predictor)",
  predictor = "\"continuous\" or \"binary\"", groups = "the number of groups", epsilon = "the nonsphericity correction",
  effect = "the effect tested: \"within\", \"between\" or \"interaction\"", parent = "the assumed distribution for a rank test",
  paired = "TRUE for paired data", sens0 = "the minimum acceptable sensitivity", spec0 = "the minimum acceptable specificity",
  auc0 = "the AUC under the null hypothesis", r0 = "the correlation under the null hypothesis",
  clusters_per_step = "the number of clusters switching at each step", covariates = "the number of covariates (ANCOVA)",
  means = "the anticipated group means", r2_reduced = "the R-squared without the tested predictors",
  p_disc = "the proportion of discordant pairs", direction = "the direction of the effect when solving for it",
  higher_better = "TRUE if a higher outcome is better", duration = "the length of follow-up",
  p_event = "the probability of the event", sd2 = "the standard deviation in group 2")

.all_arg_help <- function() {
  h <- c(.arg_help, .arg_help_more)
  h[!duplicated(names(h))]
}

# Plain-language and other packages' names for each argument.
.arg_synonyms <- list(
  n = c("sample_size", "size", "n_per_group", "nobs"),
  d = c("precision", "margin_of_error", "moe", "half_width", "absolute_precision"),
  rel = c("relative_precision", "relative_error", "epsilon_rel"),
  conf = c("confidence", "conf_level", "conf.level", "confidence_level"),
  alpha = c("significance", "sig_level", "sig.level", "significance_level", "type1", "alpha_level"),
  power = c("target_power", "power_level"),
  sides = c("tails", "sided", "sided_test", "sided.test"),
  or = c("odds_ratio", "oddsratio"), rr = c("relative_risk", "risk_ratio", "relativerisk"), hr = c("hazard_ratio"),
  delta = c("difference", "diff", "mean_difference", "mean_diff"),
  sd = c("sigma", "standard_deviation", "stdev", "std"),
  ratio = c("allocation", "allocation_ratio"),
  dropout = c("attrition", "loss_to_follow_up", "ltfu", "loss"),
  nonresponse = c("non_response", "refusal"),
  deff = c("design_effect"), N = c("population", "population_size", "pop_size"),
  p = c("prevalence", "proportion", "expected_proportion"), prev = c("prevalence"),
  sens = c("sensitivity"), spec = c("specificity"),
  r = c("correlation", "rho"), rho = c("correlation", "within_correlation"),
  icc = c("intracluster_correlation", "intraclass_correlation"),
  cluster_size = c("m", "cluster"), controls = c("controls_per_case", "matching_ratio"),
  kappa = c("agreement"), auc = c("area_under_curve", "area"))

.design_synonyms <- list(
  ss_prevalence = c("prevalence", "survey", "proportion", "one proportion", "single proportion", "estimate proportion", "cross sectional"),
  ss_prevalence_test = c("one proportion test", "test proportion", "test one proportion", "binomial test", "one sample proportion"),
  ss_two_props = c("two proportions", "compare proportions", "difference in proportions", "risk difference", "two sample proportion", "2x2"),
  ss_two_props_precision = c("estimate difference in proportions", "two proportions precision"),
  ss_casecontrol = c("case control", "unmatched case control", "odds ratio"),
  ss_casecontrol_precision = c("estimate odds ratio", "odds ratio precision"),
  ss_matched_casecontrol = c("matched case control", "matched", "conditional logistic"),
  ss_cohort = c("cohort", "relative risk", "risk ratio"),
  ss_cohort_precision = c("estimate relative risk", "relative risk precision"),
  ss_rate_precision = c("incidence rate", "estimate rate", "rate precision"),
  ss_rate_test = c("one rate", "test rate", "poisson test"),
  ss_two_rates = c("two rates", "compare rates", "rate ratio", "incidence rate ratio"),
  ss_mean_precision = c("mean", "estimate mean", "one mean", "mean precision"),
  ss_mean_test = c("one sample t test", "one mean test", "test mean"),
  ss_two_means = c("two means", "t test", "two sample t test", "independent t test", "compare means", "student t test"),
  ss_two_means_precision = c("estimate difference in means", "two means precision"),
  ss_paired_means = c("paired", "paired t test", "paired means", "before after", "pre post", "dependent t test"),
  ss_lqas = c("lqas", "lot quality assurance"), ss_lqas_rule = c("lqas rule", "lqas decision rule"),
  ss_yamane = c("yamane", "slovin"),
  ss_survival = c("survival", "log rank", "logrank", "cox", "time to event", "hazard ratio"),
  ss_rct_binary = c("rct", "trial", "randomised trial", "randomized trial", "rct binary", "trial binary", "non inferiority", "noninferiority", "equivalence"),
  ss_rct_continuous = c("rct continuous", "trial continuous", "trial mean", "rct mean"),
  ss_rct_survival = c("rct survival", "trial survival", "trial time to event"),
  ss_crossover = c("crossover", "cross over", "2x2 crossover", "ab ba"),
  ss_repeated_measures = c("repeated measures", "baseline and follow up", "frison pocock", "ancova trial"),
  ss_stepped_wedge = c("stepped wedge", "stepped wedge trial", "sw crt"),
  ss_mcnemar = c("mcnemar", "paired proportions", "matched pairs proportions"),
  ss_wilcoxon = c("wilcoxon", "mann whitney", "mann whitney u", "wilcoxon mann whitney", "rank sum", "signed rank", "nonparametric", "non parametric"),
  ss_chisq = c("chi square", "chisq", "chi squared", "goodness of fit", "contingency table"),
  ss_diagnostic = c("diagnostic", "diagnostic accuracy", "sensitivity", "specificity", "sensitivity and specificity", "screening test", "buderer"),
  ss_auc = c("auc", "roc", "roc curve", "area under the curve"),
  ss_kappa = c("kappa", "agreement", "inter rater", "interrater", "reliability", "cohen kappa"),
  ss_correlation = c("correlation", "pearson", "pearson correlation", "test correlation"),
  ss_correlation_precision = c("estimate correlation", "correlation precision"),
  ss_two_correlations = c("two correlations", "compare correlations"),
  ss_linear_regression = c("regression", "linear regression", "multiple regression", "r squared", "r2"),
  ss_logistic = c("logistic", "logistic regression"),
  ss_anova = c("anova", "one way anova", "ancova", "f test", "several means", "three groups"),
  ss_anova_rm = c("repeated measures anova", "rm anova", "within subjects anova", "mixed anova", "within between"),
  ss_poisson = c("poisson", "poisson regression", "count outcome", "counts", "rate ratio regression", "negative binomial"),
  ss_cox = c("cox", "cox regression", "proportional hazards", "cox model", "hazard ratio regression"),
  ss_ordinal = c("ordinal", "ordinal outcome", "ordered categorical", "proportional odds", "likert"),
  ss_prediction = c("prediction model", "clinical prediction model", "prognostic model", "riley", "pmsampsize", "risk model"),
  ss_single_arm = c("single arm", "phase ii", "phase 2", "ahern", "single stage phase ii", "one stage phase ii"),
  ss_simon = c("simon", "simon two stage", "two stage", "two stage phase ii", "phase ii two stage"),
  ss_icc = c("icc", "intraclass correlation", "test reliability", "reliability study"),
  ss_icc_precision = c("icc precision", "estimate icc", "estimate reliability"),
  ss_agreement = c("bland altman", "limits of agreement", "method comparison", "agreement between methods"))

.norm_key <- function(x) gsub("[^a-z0-9]", "", tolower(x))

.design_lookup <- function() {
  funs <- unique(c(names(.registry()), names(.design_synonyms)))
  keys <- c(stats::setNames(funs, .norm_key(funs)), stats::setNames(funs, .norm_key(sub("^ss_", "", funs))))
  for (f in names(.design_synonyms)) keys <- c(keys, stats::setNames(rep(f, length(.design_synonyms[[f]])), .norm_key(.design_synonyms[[f]])))
  keys[!duplicated(names(keys))]
}

.resolve_design <- function(design) {
  if (!is.character(design) || length(design) != 1) stop("`design` must be one name, such as \"two proportions\" or \"anova\".", call. = FALSE)
  keys <- .design_lookup()
  k <- .norm_key(design)
  if (k %in% names(keys)) return(unname(keys[k]))
  sing <- function(v) gsub("s(?=[a-z0-9]|$)", "", v, perl = TRUE)
  hit <- unique(keys[sing(names(keys)) == sing(k)])
  if (length(hit) == 1) return(unname(hit))
  hit <- unique(keys[startsWith(names(keys), k)])
  if (length(hit) == 1 && nchar(k) >= 3) return(unname(hit))
  dist <- utils::adist(k, names(keys))[1, ]
  best <- unique(keys[order(dist)])[1:3]
  labels <- vapply(best, function(f) .registry()[[f]]$label %||% f, "")
  stop(sprintf("No design called \"%s\". Did you mean %s?\nRun sample_size() to list every design.", design,
               paste(sprintf("\"%s\" (%s)", sub("^ss_", "", best), labels), collapse = ", or ")), call. = FALSE)
}

# Rename plain-language or foreign argument names to the function's own.
.map_args <- function(args, fun) {
  fm <- names(formals(get(fun, envir = asNamespace("SampleSizeCalcR"))))
  nms <- names(args)
  if (is.null(nms)) return(args)
  for (i in seq_along(nms)) {
    nm <- nms[i]
    if (!nzchar(nm) || nm %in% fm) next
    key <- gsub("[.]", "_", tolower(nm))
    target <- names(.arg_synonyms)[vapply(.arg_synonyms, function(s) key %in% s, logical(1))]
    target <- intersect(target, fm)
    target <- setdiff(target, nms)
    if (length(target)) {
      nms[i] <- target[1]
      next
    }
    close <- fm[order(utils::adist(nm, fm)[1, ])][1:min(3, length(fm))]
    stop(sprintf("%s() does not use `%s`. Did you mean %s?\nIts arguments: %s.\nSee ss_arguments(\"%s\") for what each one means.",
                 fun, nm, paste0("`", close, "`", collapse = " or "),
                 paste(setdiff(fm, c("labels", "rounding", "direction")), collapse = ", "), fun), call. = FALSE)
  }
  names(args) <- nms
  args
}

# Cohen's d (or dz) for the mean designs: delta = d, sd = 1.
.map_cohen_d <- function(args, fun) {
  if (!"d" %in% names(args) && !"effect_size" %in% names(args)) return(args)
  mean_funs <- c(ss_two_means = "sd", ss_mean_test = "sd", ss_paired_means = "sd_diff", ss_rct_continuous = "sd",
                 ss_wilcoxon = "sd", ss_crossover = "sd_diff", ss_repeated_measures = "sd")
  if (!fun %in% names(mean_funs)) {
    if ("effect_size" %in% names(args)) {
      eff <- .registry()[[fun]]$effect
      if (is.null(eff) || !eff %in% c("f", "f2", "w", "r", "kappa")) stop("`effect_size` is not used by ", fun, "(); give the effect in its own terms.", call. = FALSE)
      names(args)[names(args) == "effect_size"] <- eff
    }
    return(args)
  }
  nm <- if ("effect_size" %in% names(args)) "effect_size" else "d"
  d <- args[[nm]]
  if (is.character(d)) d <- es_conventions("d", tolower(d))
  args[[nm]] <- NULL
  if (fun == "ss_mean_test") {
    args$mu0 <- 0
    args$mua <- d
  } else args$delta <- d
  args[[mean_funs[[fun]]]] <- 1
  args
}

#' Sample size, power or effect for any design, from one function
#'
#' The front door to the package: name the design in plain words, give what
#' you know, and `sample_size()` calls the right `ss_*()` function and solves
#' for whatever you left out.
#'
#' * **Design names** are forgiving: `"two proportions"`, `"t test"`,
#'   `"case-control"`, `"anova"`, `"kappa"`, `"stepped wedge"`,
#'   `"mann-whitney"`, the function's own name (`"ss_two_props"` or
#'   `"two_props"`) and many more. Run `sample_size()` with no arguments to
#'   list them, grouped by kind of study.
#' * **Argument names** can be the function's own (see [ss_arguments()]) or
#'   plain words: `precision` for `d`, `confidence` for `conf`,
#'   `odds_ratio` for `or`, `sigma` for `sd`, `attrition` for `dropout`,
#'   `design_effect` for `deff`, `sig.level` for `alpha` and so on.
#' * **What is solved** follows from what you give: leave out `n` to get the
#'   sample size; give `n` to get the power (or, for precision designs, the
#'   precision); give `n` and leave out the effect to get the smallest
#'   detectable effect. Use `solve` to choose explicitly.
#' * For mean comparisons, `d = 0.5` (or `"medium"`) gives the effect as
#'   Cohen's d, as in G&#42;Power.
#'
#' @param design Name of the design, in plain words.
#' @param ... Inputs for the design, by name (or by position in the
#'   design function's order).
#' @param solve Optional: `"n"`, `"power"`, `"effect"` or `"precision"`.
#' @return An `ss` object. With no arguments, the list of designs (invisibly,
#'   after printing it).
#' @seealso [ss_designs()], [ss_which()], [ss_arguments()]
#' @examples
#' sample_size("two proportions", p1 = 0.15, p2 = 0.25)
#' sample_size("case-control", odds_ratio = 2, p0 = 0.3)
#' sample_size("prevalence", p = 0.2, precision = 0.05)
#' sample_size("t test", d = "medium")
#' sample_size("t test", delta = 5, sd = 12, n = 50)          # power
#' sample_size("anova", f = 0.25, k = 3, n = 30, solve = "effect")
#' sample_size("stepped wedge", delta = 5, sd = 15, icc = 0.05,
#'             cluster_size = 20, steps = 4)
#' @export
sample_size <- function(design = NULL, ..., solve = NULL) {
  args <- list(...)
  if (length(args) && is.null(names(args))) names(args) <- rep("", length(args))
  # R matches a short name such as `d` to `design` (partial matching): undo that.
  cn <- names(sys.call())[-1] %||% character()
  partial <- cn[!is.na(cn) & nzchar(cn) & cn != "design" & startsWith("design", cn)]
  if (length(partial)) {
    unnamed <- which(!nzchar(names(args)))
    if (!length(unnamed)) stop("Give the design name first, e.g. sample_size(\"t test\", d = 0.5).", call. = FALSE)
    val <- design
    design <- args[[unnamed[1]]]
    args <- args[-unnamed[1]]
    args[[partial[1]]] <- val
  }
  if (is.null(design)) {
    ds <- ss_designs()
    cat(.rule("Designs for sample_size()"), "\n")
    for (g in unique(ds$group)) {
      cat("\n  ", g, "\n", sep = "")
      sub <- ds[ds$group == g, ]
      for (i in seq_len(nrow(sub))) {
        syn <- .design_synonyms[[sub$fun[i]]]
        cat("    ", formatC(paste0("\"", sub("^ss_", "", sub$fun[i]), "\""), width = -26), sub$purpose[i],
            if (length(syn)) paste0("  [also: ", paste(utils::head(syn, 2), collapse = ", "), "]") else "", "\n", sep = "")
      }
    }
    cat("\n  Example: sample_size(\"two proportions\", p1 = 0.15, p2 = 0.25)\n")
    return(invisible(ds))
  }
  fun <- .resolve_design(design)
  f <- get(fun, envir = asNamespace("SampleSizeCalcR"))
  reg <- .registry()[[fun]] %||% list(approach = "power", effect = NULL)
  fm <- formals(f)
  n_arg <- reg$n_arg %||% "n"
  if (n_arg != "n" && "n" %in% names(args)) names(args)[names(args) == "n"] <- n_arg
  args <- .map_cohen_d(args, fun)
  args <- .map_args(args, fun)
  has <- function(nm) nm %in% names(args)
  eff <- reg$effect
  if (!is.null(solve)) {
    solve <- match.arg(solve, c("n", "power", "effect", "precision"))
    if (solve == "n") {
      args[n_arg] <- list(NULL)
    } else if (!has(n_arg)) {
      stop(sprintf("To solve for %s, give the sample size `%s`.", solve, n_arg), call. = FALSE)
    }
    if (solve == "power") args["power"] <- list(NULL)
    if (solve == "effect") {
      if (is.null(eff)) stop(fun, "() cannot solve for the effect.", call. = FALSE)
      args[eff] <- list(NULL)
    }
    if (solve == "precision") for (nm in intersect(c("d", "rel"), names(fm))) args[nm] <- list(NULL)
  } else if (has(n_arg) && !is.null(args[[n_arg]])) {
    if (reg$approach == "precision") {
      if (!has("d") && !has("rel")) for (nm in intersect(c("d", "rel"), names(fm))) args[nm] <- list(NULL)
    } else if (!has("power")) {
      eff_missing <- !is.null(eff) && !has(eff) && (is.null(fm[[eff]]) || identical(fm[[eff]], quote(expr = )))
      if (fun == "ss_linear_regression" && has("r2")) eff_missing <- FALSE
      if (fun == "ss_anova" && has("means")) eff_missing <- FALSE
      if (fun == "ss_stepped_wedge" && has("p2")) eff_missing <- FALSE
      if (!eff_missing) args["power"] <- list(NULL)
    }
  }
  x <- do.call(f, args)
  if (isTRUE(.opt("verbose", interactive()))) {
    txt <- vapply(args, function(v) paste(deparse(v, width.cutoff = 200L), collapse = ""), "")
    message("sample_size() ran ", fun, "(", paste(ifelse(nzchar(names(txt)), paste(names(txt), "= "), ""), txt, sep = "", collapse = ", "), ")")
  }
  x
}

#' What each argument means
#'
#' The package uses the same argument names across designs (`alpha`,
#' `power`, `n`, `sides`, `ratio`, `conf`, `d`, ...). This lists them with a
#' plain-language meaning and the other names [sample_size()] accepts.
#'
#' @param fun Optional design function (or design name, as for
#'   [sample_size()]); lists only its arguments, in order, with defaults.
#' @return A data frame.
#' @examples
#' ss_arguments("two proportions")
#' head(ss_arguments())
#' @export
ss_arguments <- function(fun = NULL) {
  syn <- function(nm) vapply(nm, function(a) paste(.arg_synonyms[[a]] %||% character(), collapse = ", "), "")
  help <- .all_arg_help()
  if (is.null(fun)) {
    nm <- sort(names(help))
    return(data.frame(argument = nm, meaning = unname(help[nm]), also_accepted = unname(syn(nm)), stringsAsFactors = FALSE))
  }
  if (!exists(fun, envir = asNamespace("SampleSizeCalcR"), inherits = FALSE)) fun <- .resolve_design(fun)
  fm <- formals(get(fun, envir = asNamespace("SampleSizeCalcR")))
  nm <- names(fm)
  def <- vapply(fm, function(v) if (identical(v, quote(expr = ))) "(required)" else paste(deparse(v), collapse = ""), "")
  data.frame(argument = nm, default = unname(def),
             meaning = unname(ifelse(nm %in% names(help), help[nm], "")),
             also_accepted = unname(syn(nm)), stringsAsFactors = FALSE)
}
