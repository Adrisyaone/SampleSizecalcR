# Checking, teaching and auditing ----------------------------------------------

.method_sets <- list(
  two_props = c("fleiss", "fleiss_cc", "kelsey", "unpooled", "arcsine"),
  casecontrol = c("fleiss", "fleiss_cc", "kelsey", "who", "unpooled", "arcsine"),
  cohort = c("fleiss", "fleiss_cc", "kelsey", "unpooled", "arcsine"),
  rct_binary = c("fleiss", "fleiss_cc", "kelsey", "unpooled", "arcsine"),
  prevalence = c("wald", "wilson", "exact"),
  prop_test1 = c("normal", "exact"),
  mean_precision = c("z", "t"), mean_test = c("t", "z"), two_means = c("t", "z"),
  paired_means = c("t", "z"), rct_continuous = c("t", "z"),
  survival = c("schoenfeld", "freedman"), rct_survival = c("schoenfeld", "freedman"),
  lqas_rule = c("normal", "exact"), lqas = c("hypergeometric", "binomial")
)

.method_why <- c(
  fleiss = "pooled variance under H0 (Fleiss); standard, matches power.prop.test and epiR",
  fleiss_cc = "adds a continuity correction; larger n, closer to the corrected chi-square test",
  kelsey = "pooled variance under both hypotheses (Kelsey et al.); as in OpenEpi and Epi Info",
  unpooled = "unpooled variance; slightly smaller or larger n depending on the proportions",
  arcsine = "variance-stabilising arcsine transformation; preferred for proportions below 5%",
  who = "WHO manual: null variance from the controls' exposure; reproduces WHO Table 7",
  wald = "normal approximation (WHO); can undercover near 0 or 1",
  wilson = "Wilson score interval; better coverage for small proportions",
  exact = "exact method; conservative",
  normal = "normal approximation (WHO tables)",
  z = "normal approximation; ignores the uncertainty in the SD",
  t = "noncentral t; exact for normal data, matches power.t.test",
  schoenfeld = "Schoenfeld events formula (log hazard ratio)",
  freedman = "Freedman events formula; slightly more events",
  hypergeometric = "exact for a finite population",
  binomial = "assumes a large population"
)

#' Compare every formula variant for the same design
#'
#' Runs the design under each available method and explains the
#' differences, so you can see how much the choice matters.
#'
#' @param x An `ss` object.
#' @return A data frame with one row per method.
#' @examples
#' ss_compare_methods(ss_casecontrol(or = 2, p0 = 0.3))
#' ss_compare_methods(ss_two_props(0.0005, 0.0002, sides = 1, method = "arcsine"))
#' @export
ss_compare_methods <- function(x) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  fam <- x$family
  base <- if (fam == "cluster") x$extra$base else x
  meths <- .method_sets[[base$family]]
  if (is.null(meths)) stop("Only one method is available for this design.", call. = FALSE)
  if (base$family %in% c("rct_binary") && !identical(base$inputs[["hypothesis"]], "superiority")) meths <- "unpooled"
  if (base$family == "lqas" && !is.finite(base$inputs[["N"]])) meths <- "binomial"
  rows <- lapply(meths, function(m) {
    o <- tryCatch(suppressMessages(suppressWarnings(.update_any(x, list(method = m)))), error = function(e) NULL)
    if (fam == "cluster" && !is.null(o) && FALSE) o <- o
    if (is.null(o)) return(NULL)
    data.frame(method = m, current = identical(m, base$method),
               n = paste(.fmt_int(unique(o$n)), collapse = " / "), n_total = o$n_total,
               power = if (o$approach == "power") o$power %||% NA_real_ else NA_real_,
               why = unname(.method_why[m]), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  structure(out, class = c("ss_methods", "data.frame"), title = x$title, solved_for = x$solved_for)
}

#' @export
print.ss_methods <- function(x, ...) {
  cat(.rule(paste("Methods compared:", attr(x, "title"))), "\n")
  df <- as.data.frame(unclass(x))
  df$method <- ifelse(df$current, paste0(df$method, " *"), df$method)
  df$current <- NULL
  df$power <- .fmt_pct_vec(df$power)
  if (all(df$power == "NA")) df$power <- NULL
  print(df, row.names = FALSE, right = FALSE)
  cat("\n  * method used\n")
  rng <- range(x$n_total)
  if (rng[1] > 0) cat("  The choice of method changes the total by ", .fmt_pct((rng[2] - rng[1]) / rng[1], 1), ".\n", sep = "")
  invisible(x)
}

.std_effect <- function(x) {
  i <- x$inputs
  switch(x$family,
    two_means = , rct_continuous = abs(i[["delta"]]) / i[["sd"]],
    mean_test = abs(i[["mua"]] - i[["mu0"]]) / i[["sd"]],
    paired_means = abs(i[["delta"]]) / i[["sd_diff"]],
    NA_real_)
}

#' Reviewer-style checks of a sample size calculation
#'
#' Flags choices a reviewer or ethics committee is likely to question.
#'
#' @param x An `ss` object.
#' @param source,margin_justification As in [ss_write()]; flagged if absent.
#' @return A data frame of class `ss_check` with `level` and `message`
#'   (printed as a list).
#' @examples
#' ss_check(ss_casecontrol(or = 6, p0 = 0.3, sides = 1))
#' ss_check(ss_prevalence(p = 0.03, d = 0.03))
#' @export
ss_check <- function(x, source = NULL, margin_justification = NULL) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  base <- if (x$family == "cluster") x$extra$base else x
  i <- base$inputs
  out <- list()
  add <- function(level, msg) out[[length(out) + 1]] <<- data.frame(level = level, message = msg, stringsAsFactors = FALSE)
  hyp <- i[["hypothesis"]] %||% "superiority"
  if (!is.null(x$target_power) && x$target_power < 0.8) add("warning", sprintf("Power is %s; 80%% is the usual minimum and 90%% is common for confirmatory trials.", .fmt_pct(x$target_power)))
  if (x$solved_for == "power" && isTRUE(x$power < 0.8)) add("warning", sprintf("With this sample size power is only %s.", .fmt_pct(x$power, 1)))
  if (!is.null(x$alpha) && x$alpha > 0.05 + 1e-9) add("warning", sprintf("Alpha is %s, above the conventional 5%%.", .fmt_pct(x$alpha)))
  if (isTRUE(x$sides == 1) && hyp == "superiority") add("warning", "A one-sided test needs a stated reason; most journals and regulators expect two-sided superiority tests.")
  for (nm in c("or", "rr")) {
    v <- i[[nm]]
    if (!is.null(v) && (v > 4 || v < 0.25)) add("warning", sprintf("An %s of %s is a large effect; studies planned on optimistic effects are often underpowered. Check it against published estimates.", toupper(nm), .fmt_num(v, 1)))
  }
  if (!is.null(i[["hr"]]) && (i[["hr"]] < 0.5 || i[["hr"]] > 2)) add("warning", sprintf("A hazard ratio of %s is a large effect; check it against published estimates.", .fmt_num(i[["hr"]], 1)))
  es <- .std_effect(base)
  if (!is.na(es) && es >= 0.8) add("warning", sprintf("The standardised difference is %s (large by Cohen's convention); is it realistic?", .fmt_num(es, 1)))
  if (!is.na(es) && es < 0.1) add("note", "The standardised difference is very small; the study will be large.")
  if (base$family == "prevalence" && !is.null(i[["d"]]) && !is.null(i[["p"]]) && i[["d"]] >= i[["p"]] / 2) add("warning", sprintf("The precision (%s%s points) is wide relative to the prevalence (%s); consider relative precision or a smaller d.", .pm(), .fmt_num(100 * i[["d"]], 1), .fmt_pct(i[["p"]])))
  props <- unlist(i[intersect(names(i), c("p", "p0", "p1", "p2", "p_control", "p_treatment"))])
  if (length(props) && min(props) < 0.05 && base$method %in% c("fleiss", "unpooled", "wald", "normal")) {
    add("note", "A proportion is below 5%: normal approximations are less accurate; compare with method = \"arcsine\" or \"exact\" (ss_compare_methods()).")
  }
  if (base$family %in% c("rct_binary", "rct_continuous", "rct_survival", "cohort", "two_rates", "survival") &&
      !any(vapply(x$adjustments, function(a) a$type %in% c("dropout", "nonresponse"), logical(1))) && !isTRUE(x$extra$attrition > 0) && x$solved_for == "n") {
    add("warning", "No allowance for loss to follow-up; use ss_adjust(dropout = ) or the design's `dropout` argument.")
  }
  if (base$family %in% c("prevalence", "two_props_precision", "mean_precision") && x$solved_for == "n" &&
      !any(vapply(x$adjustments, function(a) a$type == "nonresponse", logical(1)))) {
    add("note", "No allowance for non-response; surveys usually add 10-20%.")
  }
  if (hyp != "superiority" && is.null(margin_justification)) add("warning", "State how the margin was chosen (clinical judgement, preserving a fraction of the effect of the active control over placebo, regulatory guidance).")
  if (is.null(source)) add("note", "Give the source of each assumed value (pilot data, previous study, audit); reviewers ask for it.")
  if (identical(base$method, "z") && any(base$n_unadjusted < 30)) add("note", "Small groups with the z approximation; method = \"t\" gives a slightly larger, more accurate n.")
  if (!is.null(x$power) && x$approach == "power" && x$solved_for == "n" && x$power > 0.99) add("note", "Power is above 99%; the study may be larger than needed.")
  if (x$family == "cluster" && isTRUE(x$inputs[["icc"]] == 0)) add("warning", "An ICC of 0 ignores clustering.")
  if (x$family == "lqas_rule" && isTRUE(x$extra$exact_alpha > x$alpha + 1e-9)) add("warning", "The rule's exact alpha exceeds the nominal level; consider method = \"exact\".")
  df <- if (length(out)) do.call(rbind, out) else data.frame(level = character(), message = character())
  structure(df, class = c("ss_check", "data.frame"), title = x$title)
}

#' @export
print.ss_check <- function(x, ...) {
  cat(.rule(paste("Checks:", attr(x, "title"))), "\n")
  if (!nrow(x)) cat("  No issues found.\n")
  for (j in seq_len(nrow(x))) {
    cat(strwrap(x$message[j], width = 72, initial = paste0("  ", if (x$level[j] == "warning") "! " else "i "), prefix = "    "), sep = "\n")
  }
  invisible(x)
}

#' Check a published sample size
#'
#' Recalculates the sample size from the assumptions a paper states and
#' says whether the reported number holds up, trying each formula variant
#' and an allowance for dropout before concluding.
#'
#' @param reported_n The reported sample size: per group (two-group
#'   designs; the first group, or the control arm in trials) or total.
#' @param fun Design function, e.g. [ss_two_props].
#' @param ... The paper's assumptions, as arguments of `fun`.
#' @param reported_is `"per_group"` or `"total"`.
#' @param tolerance Relative difference treated as agreement.
#' @return An object of class `ss_audit`.
#' @examples
#' # a paper reports 160 per group for 25% vs 15%, 80% power, two-sided 5%
#' ss_audit(160, ss_two_props, p1 = 0.25, p2 = 0.15)
#' # and 278 per group: consistent with 10% dropout
#' ss_audit(278, ss_two_props, p1 = 0.25, p2 = 0.15)
#' @export
ss_audit <- function(reported_n, fun, ..., reported_is = c("per_group", "total"), tolerance = 0.03) {
  reported_is <- match.arg(reported_is)
  fun_name <- .fun_name(fun, substitute(fun))
  f <- if (is.character(fun)) get(fun, envir = asNamespace("SampleSizeCalcR")) else fun
  x <- f(...)
  if (x$solved_for != "n") stop("Give the assumptions so that `fun` solves for n.", call. = FALSE)
  ref <- x$extra$n_ref %||% 1
  req <- if (reported_is == "total") x$n_total else unname(x$n_unadjusted[ref])
  ratio <- reported_n / req
  verdict <- NULL
  detail <- character()
  if (abs(ratio - 1) <= tolerance) {
    verdict <- "consistent"
    detail <- sprintf("The recalculated n (%s) agrees with the reported %s.", .fmt_int(req), .fmt_int(reported_n))
  }
  alt <- tryCatch(ss_compare_methods(x), error = function(e) NULL)
  match_m <- NULL
  explanations <- character()
  if (is.null(verdict)) {
    if (!is.null(alt)) {
      for (j in seq_len(nrow(alt))) {
        if (identical(alt$method[j], x$method)) next
        o <- suppressWarnings(suppressMessages(update(x, method = alt$method[j])))
        r2 <- if (reported_is == "total") o$n_total else unname(o$n_unadjusted[ref])
        if (abs(reported_n / r2 - 1) <= tolerance) {
          match_m <- c(match_m, alt$method[j])
          explanations <- c(explanations, sprintf("the %s method (%s)", alt$method[j], .fmt_int(r2)))
        }
      }
    }
    if (ratio > 1 && (1 - 1 / ratio) <= 0.3) {
      explanations <- c(explanations, sprintf("the %s formula plus an allowance of about %s for dropout or non-response",
                                              x$method, .fmt_pct(1 - 1 / ratio, 0)))
    }
    if (length(explanations)) {
      verdict <- "explainable"
      detail <- sprintf("The reported n differs from the recalculated %s but is consistent with %s.", .fmt_int(req),
                        paste(explanations, collapse = ", or with "))
    }
  }
  if (is.null(verdict) && ratio > 1) {
    verdict <- "larger than required"
    detail <- sprintf("The reported n is %s times the recalculated %s; the paper should explain the difference.", .fmt_num(ratio, 2), .fmt_int(req))
  }
  pw <- NA_real_
  if (is.null(verdict)) {
    verdict <- "smaller than required"
    n_ref <- if (reported_is == "total") reported_n / sum(x$n_unadjusted / x$n_unadjusted[ref]) else reported_n
    pw <- tryCatch(update(x, n = n_ref, power = NULL, .adjust = FALSE)$power, error = function(e) NA_real_)
    detail <- sprintf("The reported n is %s below the recalculated %s%s.", .fmt_pct(1 - ratio, 1), .fmt_int(req),
                      if (!is.na(pw)) paste0("; with the reported n the power is ", .fmt_pct(pw, 1), " rather than ", .fmt_pct(x$target_power)) else "")
  }
  structure(list(verdict = verdict, detail = detail, reported_n = reported_n, required = req,
                 ratio = ratio, method_match = match_m, power_at_reported = pw, design = x),
            class = "ss_audit")
}

#' @export
print.ss_audit <- function(x, ...) {
  cat(.rule(paste("Audit:", x$design$title)), "\n")
  cat("  Reported n:      ", .fmt_int(x$reported_n), "\n", sep = "")
  cat("  Recalculated n:  ", .fmt_int(x$required), " (", x$design$method_label, ")\n", sep = "")
  cat("  Verdict:         ", x$verdict, "\n\n", sep = "")
  cat(strwrap(x$detail, width = 72, initial = "  ", prefix = "  "), sep = "\n")
  invisible(x)
}

# Simulation -----------------------------------------------------------------------

#' Power by simulation for any design
#'
#' For designs with no closed-form formula: supply a function that
#' generates one data set of size n and a function that analyses it and
#' returns a p-value.
#'
#' @param generate `function(n)` returning a data set.
#' @param analyse `function(data)` returning a p-value.
#' @param n Sample sizes to evaluate.
#' @param nsim Simulated data sets per n.
#' @param alpha Significance level.
#' @param seed Random seed (recorded in the result).
#' @return A data frame of class `ss_sim` with `n`, `power` and its Monte
#'   Carlo standard error `mcse`.
#' @examples
#' gen <- function(n) data.frame(g = rep(0:1, each = n), y = rnorm(2 * n, rep(c(0, 0.5), each = n)))
#' ana <- function(d) wilcox.test(y ~ g, data = d)$p.value
#' ss_simulate(gen, ana, n = c(40, 60, 80), nsim = 200)
#' @export
ss_simulate <- function(generate, analyse, n, nsim = 1000, alpha = 0.05, seed = 2026) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  pw <- vapply(n, function(m) mean(vapply(seq_len(nsim), function(s) analyse(generate(m)) < alpha, logical(1))), numeric(1))
  structure(data.frame(n = n, power = pw, mcse = sqrt(pw * (1 - pw) / nsim)),
            class = c("ss_sim", "data.frame"), nsim = nsim, seed = seed, alpha = alpha)
}

#' @export
print.ss_sim <- function(x, ...) {
  cat(.rule("Simulated power"), "\n")
  df <- as.data.frame(unclass(x))
  df$power <- .fmt_pct_vec(df$power)
  df$mcse <- .fmt_pct_vec(df$mcse)
  print(df, row.names = FALSE)
  cat("\n  ", attr(x, "nsim"), " simulations per n, seed ", attr(x, "seed"), "\n", sep = "")
  invisible(x)
}

#' Check a formula-based result by simulation
#'
#' Simulates data under the design's assumptions, analyses each data set
#' with the test the formula approximates, and compares the simulated power
#' (or confidence interval coverage) with the formula.
#'
#' @param x An `ss` object (two proportions, case-control, cohort, binary
#'   and continuous trials, means, one proportion, or prevalence).
#' @param nsim Number of simulated studies.
#' @param seed Random seed.
#' @return An object of class `ss_verify`.
#' @examples
#' ss_verify_sim(ss_two_props(0.15, 0.25), nsim = 2000)
#' ss_verify_sim(ss_two_means(delta = 3, sd = 8), nsim = 2000)
#' @export
ss_verify_sim <- function(x, nsim = 5000, seed = 2026) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  i <- x$inputs
  n <- x$n_unadjusted
  fam <- x$family
  formula_value <- x$power
  what <- "power"
  if (fam %in% c("two_props", "casecontrol", "cohort", "rct_binary")) {
    if (fam == "rct_binary" && !identical(i[["hypothesis"]], "superiority")) stop("Simulation check covers superiority trials.", call. = FALSE)
    p <- switch(fam, two_props = c(i[["p1"]], i[["p2"]]), casecontrol = c(i[["p1"]], i[["p0"]]), cohort = c(i[["p1"]], i[["p0"]]), rct_binary = c(i[["p_treatment"]], i[["p_control"]]))
    x1 <- stats::rbinom(nsim, n[1], p[1])
    x2 <- stats::rbinom(nsim, n[2], p[2])
    ph1 <- x1 / n[1]
    ph2 <- x2 / n[2]
    pb <- (x1 + x2) / (n[1] + n[2])
    cc <- if (identical(x$method, "fleiss_cc")) 0.5 * (1 / n[1] + 1 / n[2]) else 0
    num <- abs(ph1 - ph2) - cc
    z <- ifelse(pb > 0 & pb < 1, num / sqrt(pb * (1 - pb) * (1 / n[1] + 1 / n[2])), 0)
    same_dir <- sign(ph1 - ph2) == sign(p[1] - p[2])
    crit <- .z_alpha(x$alpha, x$sides)
    rej <- if (x$sides == 1) (z > crit & same_dir) else (z > crit)
    test <- if (cc > 0) "chi-square test with continuity correction" else "chi-square (pooled z) test"
  } else if (fam %in% c("two_means", "rct_continuous")) {
    if (fam == "rct_continuous" && (!identical(i[["hypothesis"]], "superiority") || !identical(i[["analysis"]], "posttest"))) stop("Simulation check covers superiority trials analysed post-test.", call. = FALSE)
    sd1 <- if (fam == "rct_continuous") i[["sd2"]] else i[["sd"]]
    sd2 <- if (fam == "rct_continuous") i[["sd"]] else (i[["sd2"]] %||% i[["sd"]])
    m1 <- stats::rnorm(nsim, i[["delta"]], sd1 / sqrt(n[1]))
    m2 <- stats::rnorm(nsim, 0, sd2 / sqrt(n[2]))
    s1 <- sd1^2 * stats::rchisq(nsim, n[1] - 1) / (n[1] - 1)
    s2 <- sd2^2 * stats::rchisq(nsim, n[2] - 1) / (n[2] - 1)
    sp <- ((n[1] - 1) * s1 + (n[2] - 1) * s2) / (n[1] + n[2] - 2)
    tt <- (m1 - m2) / sqrt(sp * (1 / n[1] + 1 / n[2]))
    df <- n[1] + n[2] - 2
    rej <- if (x$sides == 1) tt * sign(i[["delta"]]) > stats::qt(1 - x$alpha, df) else abs(tt) > stats::qt(1 - x$alpha / 2, df)
    test <- "two-sample t-test"
  } else if (fam %in% c("mean_test", "paired_means")) {
    d <- if (fam == "mean_test") i[["mua"]] - i[["mu0"]] else i[["delta"]]
    s <- if (fam == "mean_test") i[["sd"]] else i[["sd_diff"]]
    m <- stats::rnorm(nsim, d, s / sqrt(n[1]))
    v <- s^2 * stats::rchisq(nsim, n[1] - 1) / (n[1] - 1)
    tt <- m / sqrt(v / n[1])
    rej <- if (x$sides == 1) tt * sign(d) > stats::qt(1 - x$alpha, n[1] - 1) else abs(tt) > stats::qt(1 - x$alpha / 2, n[1] - 1)
    test <- if (fam == "paired_means") "paired t-test" else "one-sample t-test"
  } else if (fam == "prop_test1") {
    xs <- stats::rbinom(nsim, n[1], i[["pa"]])
    z <- (xs / n[1] - i[["p0"]]) / sqrt(i[["p0"]] * (1 - i[["p0"]]) / n[1])
    crit <- .z_alpha(x$alpha, x$sides)
    rej <- if (x$sides == 1) z * sign(i[["pa"]] - i[["p0"]]) > crit else abs(z) > crit
    test <- "one-sample z test"
  } else if (fam == "prevalence") {
    xs <- stats::rbinom(nsim, n[1], i[["p"]])
    ph <- xs / n[1]
    z <- .z_conf(i[["conf"]])
    half <- z * sqrt(ph * (1 - ph) / n[1])
    rej <- abs(ph - i[["p"]]) <= half
    what <- "coverage"
    formula_value <- i[["conf"]]
    test <- paste0("Wald interval (mean half-width ", .fmt_num(100 * mean(half), 1), " points vs target ", .fmt_num(100 * i[["d"]], 1), ")")
  } else {
    stop("Simulation check is not available for this design.", call. = FALSE)
  }
  sim <- mean(rej)
  mcse <- sqrt(sim * (1 - sim) / nsim)
  structure(list(what = what, formula = formula_value, simulated = sim, mcse = mcse, nsim = nsim, seed = seed,
                 test = test, agree = abs(sim - formula_value) <= max(3 * mcse, 0.01), title = x$title),
            class = "ss_verify")
}

#' @export
print.ss_verify <- function(x, ...) {
  cat(.rule(paste("Simulation check:", x$title)), "\n")
  lab <- if (x$what == "power") "Power" else "Coverage"
  cat("  ", lab, " from the formula:  ", .fmt_pct(x$formula, 1), "\n", sep = "")
  cat("  ", lab, " by simulation:     ", .fmt_pct(x$simulated, 1), " (Monte Carlo SE ", .fmt_pct(x$mcse, 1), ")\n", sep = "")
  cat("  Test simulated:            ", x$test, "\n", sep = "")
  cat("  ", x$nsim, " simulated studies, seed ", x$seed, "\n\n", sep = "")
  msg <- if (x$agree) "Agrees within simulation error." else if (x$what == "coverage" && x$simulated < x$formula) "Coverage is below the nominal level, as is known for the Wald interval; consider method = \"wilson\" or \"exact\"." else "Does not agree: the approximation may be poor for these inputs."
  cat(strwrap(msg, width = 72, initial = "  ", prefix = "  "), sep = "\n")
  invisible(x)
}
