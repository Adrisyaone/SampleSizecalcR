# G*Power-style tests: correlation, regression, ANOVA, chi-square, ------------
# nonparametric and paired-proportion tests.

# Power of an F test with noncentrality lambda.
.pow_F <- function(lambda, df1, df2, alpha) {
  if (!is.finite(df2) || df2 <= 0 || df1 <= 0) return(0)
  stats::pf(stats::qf(1 - alpha, df1, df2), df1, df2, ncp = lambda, lower.tail = FALSE)
}

# Power of a chi-square test with noncentrality lambda.
.pow_chisq <- function(lambda, df, alpha) {
  stats::pchisq(stats::qchisq(1 - alpha, df), df, ncp = lambda, lower.tail = FALSE)
}

# G*Power-style protocol stored with a result.
.protocol <- function(family, test, ncp = NULL, crit = NULL, crit_name = NULL, df1 = NULL, df2 = NULL, ...) {
  list(family = family, test = test, ncp = ncp, crit = crit, crit_name = crit_name, df1 = df1, df2 = df2, extra = list(...))
}

# Solve a design with integer n from power(n, effect).
.gp_solve <- function(target, pow, n, power, eff, n_min, eff_interval) {
  if (target == "n") {
    nn <- .first_n(function(m) pow(m, eff) >= power, lo = n_min)
    return(list(n = nn, power = pow(nn, eff), eff = eff))
  }
  if (target == "power") return(list(n = n, power = pow(n, eff), eff = eff))
  e <- .root(function(e) pow(n, e) - power, eff_interval)
  if (is.na(e)) stop("No effect in the search range reaches the target power with this sample size.", call. = FALSE)
  list(n = n, power = power, eff = e)
}

.alpha_row <- function(alpha, sides) c("Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))

# Correlation -------------------------------------------------------------------

#' Sample size or power to test a correlation
#'
#' Tests H0: rho = `r0` (usually 0) with Fisher's z transformation.
#' Leave one of `n`, `power` or `r` as `NULL`.
#'
#' @param r Correlation to detect.
#' @param r0 Correlation under the null hypothesis.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Sample size.
#' @param direction When solving for `r`: `"above"` or `"below"` `r0`.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_correlation")`
#' @references
#' Fisher RA. On the "probable error" of a coefficient of correlation deduced
#'   from a small sample. Metron. 1921;1:3-32.
#'
#' Fisher RA. On the probable error of a coefficient of correlation deduced
#'   from a small sample. Metron. 1921;1:3-32.
#'
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#' @examples
#' ss_correlation(r = 0.3)                  # 85
#' ss_correlation(r = "medium")             # Cohen's medium correlation
#' ss_correlation(r = 0.3, n = 60, power = NULL)
#' @export
ss_correlation <- function(r = NULL, r0 = 0, alpha = 0.05, power = 0.80, n = NULL,
                           sides = 2, direction = c("above", "below"), rounding = NULL) {
  args <- .capture_args(environment())
  direction <- match.arg(direction)
  if (is.character(r) && tolower(r) %in% c("small", "medium", "large")) r <- es_conventions("r", tolower(r))
  r <- .as_num(r, "r", allow_null = TRUE)
  r0 <- .as_num(r0, "r0")
  if (!is.null(r) && (abs(r) >= 1 || r == r0)) stop("`r` must lie strictly between -1 and 1 and differ from `r0`.", call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, r = r)
  za <- .z_alpha(alpha, sides)
  pow <- function(m, rr) if (m <= 3) 0 else stats::pnorm(abs(atanh(rr) - atanh(r0)) * sqrt(m - 3) - za)
  if (target == "n") {
    C <- abs(atanh(r) - atanh(r0))
    n_raw <- ((za + .z_beta(power)) / C)^2 + 3
  } else if (target == "r") {
    shift <- (za + .z_beta(power)) / sqrt(n - 3)
    r <- tanh(atanh(r0) + if (direction == "above") shift else -shift)
  }
  params <- c("Correlation to detect" = if (target == "r") "to solve" else .fmt_num(r, 3),
              "Correlation under H0" = .fmt_num(r0, 3), .alpha_row(alpha, sides))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_correlation", args, family = "correlation", title = "Test of a correlation",
               approach = "power", solved_for = if (target == "r") "effect" else target,
               n_raw = if (target == "n") n_raw else NULL, n = if (target != "n") n else NULL,
               rounding = rounding,
               inputs = list(r = r, r0 = r0, alpha = alpha, power = power, sides = sides),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "fisher", method_label = "Fisher's z transformation",
               formula = "n = ((z_a + z_b) / |atanh(r) - atanh(r0)|)^2 + 3",
               steps = .make_steps("z_alpha" = .fmt_num(za, 4), "atanh(r) - atanh(r0)" = .fmt_num(atanh(r) - atanh(r0), 4)),
               refs = c("fisher1921", "cohen1988"),
               effect = if (target == "r") list(label = "correlation", value = r, display = .fmt_num(r, 1)) else NULL)
  nn <- x$n_unadjusted[1]
  x$power <- if (target == "r") power else pow(nn, r)
  x$extra$protocol <- .protocol("z tests", "Correlation: one sample, Fisher z (H0: rho = r0)",
                                ncp = abs(atanh(r) - atanh(r0)) * sqrt(nn - 3), crit = za, crit_name = "Critical z")
  x
}

#' Sample size to estimate a correlation with a given precision
#'
#' The confidence interval for the correlation, built on Fisher's z scale,
#' should be no wider than `2 * d`.
#'
#' @param r Anticipated correlation.
#' @param d Half the width of the confidence interval.
#' @param conf Confidence level.
#' @param n Sample size, to solve for the precision instead.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_correlation_precision")`
#' @references
#' Fisher RA. On the "probable error" of a coefficient of correlation deduced
#'   from a small sample. Metron. 1921;1:3-32.
#'
#' Fisher RA. On the probable error of a coefficient of correlation deduced
#'   from a small sample. Metron. 1921;1:3-32.
#' @examples
#' ss_correlation_precision(r = 0.5, d = 0.1)
#' ss_correlation_precision(r = 0.5, n = 100)
#' @export
ss_correlation_precision <- function(r, d = NULL, conf = 0.95, n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  r <- .as_num(r, "r")
  if (abs(r) >= 1) stop("`r` must lie strictly between -1 and 1.", call. = FALSE)
  d <- .as_prop(d, "d", allow_null = TRUE)
  conf <- .as_prop(conf, "conf")
  n <- .as_n(n)
  if (is.null(d) == is.null(n)) stop(.with_example("Give `d` to solve for n, or `n` to solve for the precision."), call. = FALSE)
  zc <- .z_conf(conf)
  ci <- function(m) tanh(atanh(r) + c(-1, 1) * zc / sqrt(m - 3))
  half <- function(m) if (m <= 3) Inf else diff(ci(m)) / 2
  common <- list(fun = "ss_correlation_precision", args = args, family = "correlation_precision",
                 title = "Estimation of a correlation", approach = "precision", conf = conf,
                 method = "fisher", method_label = "Fisher's z transformation",
                 formula = "CI = tanh(atanh(r) +/- z / sqrt(n - 3)); n is the smallest with width <= 2d",
                 refs = "fisher1921")
  if (!is.null(d)) {
    nn <- .first_n(function(m) half(m) <= d, lo = 4)
    return(do.call(.new_ss, c(common, list(solved_for = "n", n_raw = nn, rounding = rounding,
      inputs = list(r = r, d = d, conf = conf),
      params = c("Anticipated correlation" = .fmt_num(r, 3), "Precision" = paste0(.pm(), .fmt_num(d, 3)), "Confidence" = .fmt_pct(conf)),
      steps = .make_steps("Interval at this n" = paste(.fmt_num(ci(nn), 3), collapse = " to "))))))
  }
  iv <- ci(n)
  do.call(.new_ss, c(common, list(solved_for = "precision", n = n,
    inputs = list(r = r, d = half(n), conf = conf, n = n),
    params = c("Anticipated correlation" = .fmt_num(r, 3), "Confidence" = .fmt_pct(conf)),
    precision = list(value = half(n), display = paste0(.pm(), .fmt_num(half(n), 3), " (", .fmt_num(iv[1], 3), " to ", .fmt_num(iv[2], 3), ")")))))
}

#' Sample size or power to compare two independent correlations
#'
#' z test of H0: rho1 = rho2 on Fisher's z scale (G&#42;Power's "two independent
#' Pearson r's"). Leave one of `n`, `power` or `r2` as `NULL`.
#'
#' @param r1,r2 Correlations in groups 1 and 2.
#' @param n Size of group 1 (group 2 is `ratio * n`).
#' @param ratio Allocation ratio n2 / n1.
#' @param labels Group names.
#' @inheritParams ss_correlation
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_two_correlations")`
#' @references
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#'
#' Fisher RA. On the "probable error" of a coefficient of correlation deduced
#'   from a small sample. Metron. 1921;1:3-32.
#'
#' Faul F, Erdfelder E, Buchner A, Lang AG. Statistical power analyses using
#'   G&#42;Power 3.1: tests for correlation and regression analyses. Behav Res
#'   Methods. 2009;41(4):1149-60.
#' @examples
#' ss_two_correlations(r1 = 0.5, r2 = 0.3)
#' @export
ss_two_correlations <- function(r1, r2 = NULL, alpha = 0.05, power = 0.80, n = NULL,
                                ratio = 1, sides = 2, direction = c("below", "above"),
                                labels = c("Group 1", "Group 2"), rounding = NULL) {
  args <- .capture_args(environment())
  direction <- match.arg(direction)
  r1 <- .as_num(r1, "r1")
  r2 <- .as_num(r2, "r2", allow_null = TRUE)
  if (abs(r1) >= 1 || (!is.null(r2) && (abs(r2) >= 1 || r2 == r1))) {
    stop("Correlations must lie strictly between -1 and 1, and `r1` and `r2` must differ.", call. = FALSE)
  }
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, r2 = r2)
  za <- .z_alpha(alpha, sides)
  se <- function(m) sqrt(1 / (m - 3) + 1 / (k * m - 3))
  lo <- max(3, 3 / k) + 1e-6
  pow <- function(m, b) if (m <= lo) 0 else stats::pnorm(abs(atanh(r1) - atanh(b)) / se(m) - za)
  if (target == "n") {
    n1 <- .root(function(m) pow(m, r2) - power, c(lo + 1e-6, 1e8))
    n_raw <- c(n1, k * n1)
  } else if (target == "r2") {
    shift <- (za + .z_beta(power)) * se(n)
    r2 <- tanh(atanh(r1) + if (direction == "above") shift else -shift)
  }
  params <- c(stats::setNames(c(.fmt_num(r1, 3), if (target == "r2") "to solve" else .fmt_num(r2, 3)),
                              paste("Correlation,", tolower(labels))),
              "Cohen's q" = if (target == "r2") "to solve" else .fmt_num(atanh(r1) - atanh(r2), 3),
              .alpha_row(alpha, sides))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  if (k != 1) params <- c(params, "Allocation ratio" = paste0("1:", .fmt_num(k)))
  x <- .new_ss("ss_two_correlations", args, family = "two_correlations",
               title = "Comparison of two independent correlations", approach = "power",
               solved_for = if (target == "r2") "effect" else target, groups = labels,
               n_raw = if (target == "n") n_raw else NULL, n = if (target != "n") c(n, k * n) else NULL,
               rounding = rounding,
               inputs = list(r1 = r1, r2 = r2, alpha = alpha, power = power, sides = sides, ratio = k),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "fisher", method_label = "Fisher's z transformation (z test)",
               formula = "z = (atanh(r1) - atanh(r2)) / sqrt(1/(n1 - 3) + 1/(n2 - 3))",
               refs = c("cohen1988", "faul2009"),
               effect = if (target == "r2") list(label = "correlation in group 2", value = r2, display = .fmt_num(r2, 1)) else NULL)
  nn <- x$n_unadjusted
  x$power <- if (target == "r2") power else stats::pnorm(abs(atanh(r1) - atanh(r2)) / sqrt(1 / (nn[1] - 3) + 1 / (nn[2] - 3)) - za)
  x$extra$protocol <- .protocol("z tests", "Correlations: two independent Pearson r's",
                                ncp = abs(atanh(r1) - atanh(r2)) / sqrt(1 / (nn[1] - 3) + 1 / (nn[2] - 3)),
                                crit = za, crit_name = "Critical z")
  x
}

# Regression --------------------------------------------------------------------

#' Sample size or power for multiple linear regression
#'
#' F test that the R-squared of `tested` predictors is zero (all predictors)
#' or that adding them increases R-squared, as in G&#42;Power's "linear multiple
#' regression: fixed model". Give the effect as Cohen's `f2`, as `r2` (with
#' `r2_reduced` for an increase), or as `"small"`, `"medium"` or `"large"`.
#' Leave one of `n`, `power` or the effect as `NULL`.
#'
#' @param f2 Cohen's f-squared.
#' @param r2 R-squared of the full model (instead of `f2`).
#' @param r2_reduced R-squared of the model without the tested predictors.
#' @param predictors Total number of predictors in the full model.
#' @param tested Number of predictors tested.
#' @param alpha,power See [ss_two_props()].
#' @param n Total sample size.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_linear_regression")`
#' @references
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#'
#' Faul F, Erdfelder E, Buchner A, Lang AG. Statistical power analyses using
#'   G&#42;Power 3.1: tests for correlation and regression analyses. Behav Res
#'   Methods. 2009;41(4):1149-60.
#' @examples
#' ss_linear_regression(f2 = 0.15, predictors = 5)
#' ss_linear_regression(r2 = 0.10, predictors = 3)
#' ss_linear_regression(r2 = 0.25, r2_reduced = 0.20, predictors = 6, tested = 2)
#' @export
ss_linear_regression <- function(f2 = NULL, r2 = NULL, r2_reduced = 0, predictors = 1,
                                 tested = predictors, alpha = 0.05, power = 0.80, n = NULL,
                                 rounding = NULL) {
  args <- .capture_args(environment())
  if (!is.null(r2)) {
    if (!is.null(f2)) stop("Give `f2` or `r2`, not both.", call. = FALSE)
    f2 <- es_f2(r2, r2_reduced)
  }
  f2 <- .as_es(f2, "f2")
  predictors <- .as_pos(predictors, "predictors")
  tested <- .as_pos(tested, "tested")
  if (tested > predictors) stop("`tested` cannot exceed `predictors`.", call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, f2 = f2)
  pow <- function(m, e) .pow_F(e * m, tested, m - predictors - 1, alpha)
  res <- .gp_solve(if (target == "f2") "effect" else target, pow, n, power, f2,
                   n_min = predictors + 2, eff_interval = c(1e-6, 50))
  f2 <- res$eff
  N <- res$n
  df2 <- N - predictors - 1
  params <- c("Effect size f2" = if (target == "f2") "to solve" else .fmt_num(f2, 3),
              "Predictors (tested / total)" = paste(tested, "/", predictors),
              "Alpha" = .fmt_num(alpha))
  if (!is.null(r2)) params <- c("R-squared (full / reduced)" = paste(.fmt_num(r2, 3), "/", .fmt_num(r2_reduced, 3)), params)
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_linear_regression", args, family = "linear_regression",
               title = "Multiple linear regression (F test)", approach = "power",
               solved_for = if (target == "f2") "effect" else target,
               n_raw = if (target == "n") N else NULL, n = if (target != "n") N else NULL, rounding = rounding,
               inputs = list(f2 = f2, r2 = r2, r2_reduced = r2_reduced, predictors = predictors, tested = tested,
                             alpha = alpha, power = power),
               params = params, power = res$power, target_power = power, alpha = alpha, sides = 1,
               method = "f_test", method_label = "Noncentral F distribution (lambda = f2 N)",
               formula = "lambda = f2 N; F(df1 = tested, df2 = N - predictors - 1)",
               refs = c("cohen1988", "faul2009"),
               effect = if (target == "f2") list(label = "effect size f2", value = f2, display = .fmt_num(f2, 1)) else NULL)
  x$extra$protocol <- .protocol("F tests", "Linear multiple regression: fixed model, R2 deviation from zero or increase",
                                ncp = f2 * N, crit = stats::qf(1 - alpha, tested, df2), crit_name = "Critical F",
                                df1 = tested, df2 = df2)
  x
}

#' Sample size or power for logistic regression
#'
#' Hsieh, Bloch and Larsen (1998): the odds ratio for a continuous predictor
#' (per standard deviation) or a binary predictor, adjusted for other
#' covariates through the variance inflation `1 / (1 - r2_other)`.
#' Leave one of `n`, `power` or `or` as `NULL`.
#'
#' @param or Odds ratio to detect: per one-SD increase (continuous) or exposed
#'   versus unexposed (binary).
#' @param p0 Event probability at the mean of the predictor (continuous) or
#'   among the unexposed (binary).
#' @param predictor `"continuous"` or `"binary"`.
#' @param prop_exposed Proportion with the binary predictor present.
#' @param r2_other R-squared of the predictor on the other covariates (0 if
#'   none).
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Total sample size.
#' @param direction When solving for the odds ratio: `"above"` or `"below"` 1.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_logistic")`
#' @references
#' Hsieh FY, Bloch DA, Larsen MD. A simple method of sample size calculation
#'   for linear and logistic regression. Stat Med. 1998;17(14):1623-34.
#' @examples
#' ss_logistic(or = 1.5, p0 = 0.2)
#' ss_logistic(or = 2, p0 = 0.1, predictor = "binary", prop_exposed = 0.3)
#' ss_logistic(or = 1.5, p0 = 0.2, r2_other = 0.25)
#' @export
ss_logistic <- function(or = NULL, p0, predictor = c("continuous", "binary"), prop_exposed = 0.5,
                        r2_other = 0, alpha = 0.05, power = 0.80, n = NULL, sides = 2,
                        direction = c("above", "below"), rounding = NULL) {
  args <- .capture_args(environment())
  predictor <- match.arg(predictor)
  direction <- match.arg(direction)
  or <- .as_pos(or, "or", allow_null = TRUE)
  if (!is.null(or) && or == 1) stop("`or` must differ from 1.", call. = FALSE)
  p0 <- .as_prop(p0, "p0")
  B <- .as_prop(prop_exposed, "prop_exposed")
  r2_other <- .as_prop(r2_other, "r2_other", closed = TRUE)
  if (r2_other >= 1) stop("`r2_other` must be below 1.", call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, or = or)
  za <- .z_alpha(alpha, sides)
  vif <- 1 / (1 - r2_other)
  parts <- function(o) {
    if (predictor == "continuous") return(list(num = abs(log(o)) * sqrt(p0 * (1 - p0)), a = 1, b = 1))
    p2 <- o * p0 / (1 - p0) / (1 + o * p0 / (1 - p0))
    pbar <- (1 - B) * p0 + B * p2
    list(num = abs(p0 - p2) * sqrt(1 - B), a = sqrt(pbar * (1 - pbar) / B),
         b = sqrt(p0 * (1 - p0) + p2 * (1 - p2) * (1 - B) / B), p2 = p2)
  }
  pow <- function(m, o) {
    q <- parts(o)
    stats::pnorm((q$num * sqrt(m / vif) - za * q$a) / q$b)
  }
  if (target == "n") {
    q <- parts(or)
    n_raw <- vif * (za * q$a + .z_beta(power) * q$b)^2 / q$num^2
  } else if (target == "or") {
    iv <- if (direction == "above") c(1 + 1e-6, 1e3) else c(1e-3, 1 - 1e-6)
    or <- .root(function(o) pow(n, o) - power, iv)
    if (is.na(or)) stop("No odds ratio in the search range reaches the target power with this n.", call. = FALSE)
  }
  params <- c("Odds ratio" = if (target == "or") "to solve" else paste(.fmt_num(or, 3), if (predictor == "continuous") "per SD" else "exposed vs unexposed"),
              "Predictor" = predictor,
              "Event probability" = paste(.fmt_pct(p0), if (predictor == "continuous") "at the mean" else "among the unexposed"))
  if (predictor == "binary") params <- c(params, "Proportion exposed" = .fmt_pct(B))
  if (r2_other > 0) params <- c(params, "R-squared with other covariates" = .fmt_num(r2_other, 3))
  params <- c(params, .alpha_row(alpha, sides))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_logistic", args, family = "logistic", title = "Logistic regression", approach = "power",
               solved_for = if (target == "or") "effect" else target,
               n_raw = if (target == "n") n_raw else NULL, n = if (target != "n") n else NULL, rounding = rounding,
               inputs = list(or = or, p0 = p0, predictor = predictor, prop_exposed = B, r2_other = r2_other,
                             alpha = alpha, power = power, sides = sides),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "hsieh", method_label = "Hsieh, Bloch and Larsen (1998)",
               formula = if (predictor == "continuous") "n = (z_a + z_b)^2 / (p0 (1 - p0) log(OR)^2) / (1 - r2_other)"
                         else "n = (z_a sqrt(P Q / B) + z_b sqrt(P1 Q1 + P2 Q2 (1 - B) / B))^2 / ((P1 - P2)^2 (1 - B)) / (1 - r2_other)",
               refs = "hsieh1998",
               effect = if (target == "or") list(label = "odds ratio", value = or, display = .fmt_num(or, 1)) else NULL)
  x$power <- if (target == "or") power else pow(x$n_unadjusted[1], or)
  x$extra$protocol <- .protocol("z tests", "Logistic regression (Hsieh et al. 1998)", crit = za, crit_name = "Critical z")
  x
}

# Analysis of variance ------------------------------------------------------------

#' Sample size or power for one-way ANOVA or ANCOVA
#'
#' F test of equal means across `k` groups (G&#42;Power's "ANOVA: fixed effects,
#' omnibus, one-way"); with `covariates`, the ANCOVA version. Give Cohen's
#' `f`, `"small"`/`"medium"`/`"large"`, or the group `means` with a common
#' `sd`. Leave one of `n`, `power` or `f` as `NULL`.
#'
#' @param f Cohen's f.
#' @param k Number of groups.
#' @param means Anticipated group means (instead of `f`).
#' @param sd Common within-group standard deviation (with `means`).
#' @param covariates Number of covariates (ANCOVA).
#' @param df_effect Numerator degrees of freedom; defaults to `k - 1`.
#' @param alpha,power See [ss_two_props()].
#' @param n Size of each group.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_anova")`
#' @references
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#'
#' Faul F, Erdfelder E, Lang AG, Buchner A. G&#42;Power 3: a flexible
#'   statistical power analysis program for the social, behavioral, and
#'   biomedical sciences. Behav Res Methods. 2007;39(2):175-91.
#' @examples
#' ss_anova(f = 0.25, k = 3)
#' ss_anova(means = c(10, 12, 15), sd = 6)
#' ss_anova(f = "medium", k = 4, covariates = 2)
#' @export
ss_anova <- function(f = NULL, k = 3, means = NULL, sd = NULL, covariates = 0, df_effect = NULL,
                     alpha = 0.05, power = 0.80, n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  if (!is.null(means)) {
    if (!is.null(f)) stop("Give `f` or `means` with `sd`, not both.", call. = FALSE)
    if (is.null(sd)) .stop_need("sd")
    f <- es_f(means, sd)
    k <- length(means)
  }
  f <- .as_es(f, "f")
  k <- .as_pos(k, "k")
  if (k < 2) stop("`k` must be at least 2.", call. = FALSE)
  covariates <- .as_num(covariates, "covariates")
  df1 <- if (is.null(df_effect)) k - 1 else .as_pos(df_effect, "df_effect")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, f = f)
  pow <- function(m, e) .pow_F(e^2 * k * m, df1, k * m - k - covariates, alpha)
  res <- .gp_solve(if (target == "f") "effect" else target, pow, n, power, f,
                   n_min = 2, eff_interval = c(1e-6, 20))
  f <- res$eff
  N <- k * res$n
  ancova <- covariates > 0
  params <- c("Effect size f" = if (target == "f") "to solve" else .fmt_num(f, 3), "Groups" = k)
  if (!is.null(means)) params <- c("Group means" = paste(.fmt_num(means), collapse = ", "), "SD" = .fmt_num(sd), params)
  if (ancova) params <- c(params, "Covariates" = covariates)
  params <- c(params, "Alpha" = .fmt_num(alpha))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_anova", args, family = "anova",
               title = if (ancova) "Analysis of covariance (F test)" else "One-way analysis of variance (F test)",
               approach = "power", solved_for = if (target == "f") "effect" else target,
               groups = paste("Group", seq_len(k)),
               n_raw = if (target == "n") rep(res$n, k) else NULL, n = if (target != "n") rep(res$n, k) else NULL,
               rounding = rounding,
               inputs = list(f = f, k = k, means = means, sd = sd, covariates = covariates, alpha = alpha, power = power),
               params = params, power = res$power, target_power = power, alpha = alpha, sides = 1,
               method = "f_test", method_label = "Noncentral F distribution (lambda = f^2 N)",
               formula = "lambda = f^2 N; F(df1 = k - 1, df2 = N - k - covariates)",
               refs = c("cohen1988", "faul2007"),
               effect = if (target == "f") list(label = "effect size f", value = f, display = .fmt_num(f, 1)) else NULL)
  x$extra$protocol <- .protocol("F tests", if (ancova) "ANCOVA: fixed effects, main effects and interactions" else "ANOVA: fixed effects, omnibus, one-way",
                                ncp = f^2 * N, crit = stats::qf(1 - alpha, df1, N - k - covariates),
                                crit_name = "Critical F", df1 = df1, df2 = N - k - covariates)
  x
}

#' Sample size or power for repeated-measures ANOVA
#'
#' G&#42;Power's "ANOVA: repeated measures" for the within-subject effect (change
#' over `measures` occasions), the between-subject effect (`groups`) or their
#' interaction, with correlation `rho` between measurements and the
#' nonsphericity correction `epsilon`. Leave one of `n`, `power` or `f` as
#' `NULL`.
#'
#' @param f Cohen's f, or `"small"`, `"medium"`, `"large"`.
#' @param groups Number of groups (1 for a single group measured repeatedly).
#' @param measures Number of measurements per person.
#' @param rho Correlation between repeated measurements.
#' @param epsilon Nonsphericity correction, between `1 / (measures - 1)` and 1.
#' @param effect `"within"`, `"between"` or `"interaction"`.
#' @param alpha,power See [ss_two_props()].
#' @param n Size of each group.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @details The noncentrality parameter is `f^2 N m epsilon / (1 - rho)` for
#'   the within and interaction effects and `f^2 N m / (1 + (m - 1) rho)` for
#'   the between effect, with `N` the total sample size and `m` the number of
#'   measurements (Faul et al. 2007).
#' @section Formula:
#' `r .rd_formula("ss_anova_rm")`
#' @references
#' Faul F, Erdfelder E, Lang AG, Buchner A. G*Power 3: a flexible statistical
#'   power analysis program for the social, behavioral, and biomedical
#'   sciences. Behav Res Methods. 2007;39(2):175-91.
#' @examples
#' ss_anova_rm(f = 0.25, measures = 3)
#' ss_anova_rm(f = 0.25, groups = 2, measures = 4, effect = "interaction")
#' @export
ss_anova_rm <- function(f = NULL, groups = 1, measures = 3, rho = 0.5, epsilon = 1,
                        effect = c("within", "between", "interaction"),
                        alpha = 0.05, power = 0.80, n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  effect <- match.arg(effect)
  f <- .as_es(f, "f")
  k <- .as_pos(groups, "groups")
  m <- .as_pos(measures, "measures")
  if (m < 2) stop("`measures` must be at least 2.", call. = FALSE)
  if (effect != "within" && k < 2) stop(.with_example(sprintf("The %s effect needs at least two groups (`groups = 2` or more).", effect)), call. = FALSE)
  rho <- .as_num(rho, "rho")
  if (rho <= -1 / (m - 1) || rho >= 1) stop("`rho` must lie between -1/(measures - 1) and 1.", call. = FALSE)
  epsilon <- .as_pos(epsilon, "epsilon")
  if (epsilon < 1 / (m - 1) - 1e-9 || epsilon > 1) stop(sprintf("`epsilon` must lie between %s and 1.", .fmt_num(1 / (m - 1), 3)), call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, f = f)
  dfs <- function(N) switch(effect,
    within = c((m - 1) * epsilon, (N - k) * (m - 1) * epsilon),
    between = c(k - 1, N - k),
    interaction = c((k - 1) * (m - 1) * epsilon, (N - k) * (m - 1) * epsilon))
  lam <- function(N, e) if (effect == "between") e^2 * N * m / (1 + (m - 1) * rho) else e^2 * N * m * epsilon / (1 - rho)
  pow <- function(nn, e) {
    N <- k * nn
    d <- dfs(N)
    .pow_F(lam(N, e), d[1], d[2], alpha)
  }
  res <- .gp_solve(if (target == "f") "effect" else target, pow, n, power, f,
                   n_min = 2, eff_interval = c(1e-6, 20))
  f <- res$eff
  N <- k * res$n
  d <- dfs(N)
  params <- c("Effect size f" = if (target == "f") "to solve" else .fmt_num(f, 3),
              "Effect tested" = effect, "Groups" = k, "Measurements" = m,
              "Correlation between measurements" = .fmt_num(rho, 3))
  if (epsilon != 1) params <- c(params, "Nonsphericity correction" = .fmt_num(epsilon, 3))
  params <- c(params, "Alpha" = .fmt_num(alpha))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_anova_rm", args, family = "anova_rm",
               title = paste0("Repeated-measures ANOVA (", effect, " effect)"), approach = "power",
               solved_for = if (target == "f") "effect" else target,
               groups = if (k == 1) "Sample" else paste("Group", seq_len(k)),
               n_raw = if (target == "n") rep(res$n, k) else NULL, n = if (target != "n") rep(res$n, k) else NULL,
               rounding = rounding,
               inputs = list(f = f, groups = k, measures = m, rho = rho, epsilon = epsilon, effect = effect,
                             alpha = alpha, power = power),
               params = params, power = res$power, target_power = power, alpha = alpha, sides = 1,
               method = "f_test", method_label = "Noncentral F distribution (G*Power repeated measures)",
               formula = if (effect == "between") "lambda = f^2 N m / (1 + (m - 1) rho)" else "lambda = f^2 N m epsilon / (1 - rho)",
               refs = "faul2007",
               effect = if (target == "f") list(label = "effect size f", value = f, display = .fmt_num(f, 1)) else NULL)
  x$extra$protocol <- .protocol("F tests", paste0("ANOVA: repeated measures, ", effect, " factor"),
                                ncp = lam(N, f), crit = stats::qf(1 - alpha, d[1], d[2]), crit_name = "Critical F",
                                df1 = d[1], df2 = d[2])
  x
}

# Chi-square tests -------------------------------------------------------------------

#' Sample size or power for a chi-square test
#'
#' Goodness-of-fit or contingency-table test with Cohen's effect size `w`
#' (see [es_w()] to compute it from proportions). Leave one of `n`, `power` or
#' `w` as `NULL`.
#'
#' @param w Cohen's w, or `"small"`, `"medium"`, `"large"`.
#' @param df Degrees of freedom: cells - 1 for goodness of fit,
#'   (rows - 1)(columns - 1) for a contingency table.
#' @param alpha,power See [ss_two_props()].
#' @param n Total sample size.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_chisq")`
#' @references
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#' @examples
#' ss_chisq(w = 0.3, df = 1)
#' ss_chisq(w = es_w(table = matrix(c(0.3, 0.2, 0.2, 0.3), 2)), df = 1)
#' @export
ss_chisq <- function(w = NULL, df = 1, alpha = 0.05, power = 0.80, n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  w <- .as_es(w, "w")
  df <- .as_pos(df, "df")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, w = w)
  pow <- function(m, e) .pow_chisq(m * e^2, df, alpha)
  res <- .gp_solve(if (target == "w") "effect" else target, pow, n, power, w, n_min = 1, eff_interval = c(1e-6, 20))
  w <- res$eff
  params <- c("Effect size w" = if (target == "w") "to solve" else .fmt_num(w, 3), "Degrees of freedom" = df, "Alpha" = .fmt_num(alpha))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_chisq", args, family = "chisq", title = "Chi-square test", approach = "power",
               solved_for = if (target == "w") "effect" else target,
               n_raw = if (target == "n") res$n else NULL, n = if (target != "n") res$n else NULL, rounding = rounding,
               inputs = list(w = w, df = df, alpha = alpha, power = power),
               params = params, power = res$power, target_power = power, alpha = alpha, sides = 1,
               method = "chisq", method_label = "Noncentral chi-square distribution (lambda = w^2 N)",
               formula = "lambda = w^2 N; chi-square(df)", refs = c("cohen1988", "faul2007"),
               effect = if (target == "w") list(label = "effect size w", value = w, display = .fmt_num(w, 1)) else NULL)
  x$extra$protocol <- .protocol("Chi-square tests", "Goodness-of-fit tests: contingency tables",
                                ncp = w^2 * res$n, crit = stats::qchisq(1 - alpha, df), crit_name = "Critical chi-square", df1 = df)
  x
}

# Nonparametric and paired tests ----------------------------------------------------------

.are <- c(normal = 3 / pi, logistic = pi^2 / 9, laplace = 1.5, min = 0.864)

#' Sample size or power for the Wilcoxon-Mann-Whitney or signed-rank test
#'
#' The t-test sample size divided by the asymptotic relative efficiency (ARE)
#' of the rank test for the assumed shape of the data, as in G&#42;Power's
#' "A.R.E." method. `parent = "min"` uses the smallest possible ARE (0.864),
#' which is safe whatever the distribution. Leave one of `n`, `power` or
#' `delta` as `NULL`.
#'
#' @param delta Difference in means (or the mean of the differences, paired).
#' @param sd Standard deviation (of the differences, paired).
#' @param paired `FALSE` for two groups (Mann-Whitney), `TRUE` for the
#'   signed-rank test on paired data.
#' @param parent Assumed distribution: `"normal"` (ARE 3/pi), `"logistic"`
#'   (pi^2/9), `"laplace"` (1.5) or `"min"` (0.864).
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Size of group 1, or the number of pairs.
#' @param ratio n2 / n1 (two groups).
#' @param labels Group names.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_wilcoxon")`
#' @references
#' Lehmann EL. Nonparametrics: statistical methods based on ranks. San
#'   Francisco: Holden-Day; 1975.
#'
#' Faul F, Erdfelder E, Lang AG, Buchner A. G*Power 3: a flexible statistical
#'   power analysis program for the social, behavioral, and biomedical
#'   sciences. Behav Res Methods. 2007;39(2):175-91.
#' @examples
#' ss_wilcoxon(delta = 5, sd = 12)
#' ss_wilcoxon(delta = 5, sd = 12, parent = "min")
#' ss_wilcoxon(delta = 2, sd = 5, paired = TRUE)
#' @export
ss_wilcoxon <- function(delta = NULL, sd, paired = FALSE, parent = c("normal", "logistic", "laplace", "min"),
                        alpha = 0.05, power = 0.80, n = NULL, ratio = 1, sides = 2,
                        labels = c("Group 1", "Group 2"), rounding = NULL) {
  args <- .capture_args(environment())
  parent <- match.arg(parent)
  delta <- .as_num(delta, "delta", allow_null = TRUE)
  sd <- .as_pos(sd, "sd")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  k <- if (paired) 1 else .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, delta = delta)
  are <- .are[[parent]]
  type <- if (paired) "one" else "two"
  pw <- function(m, d) .mean_power(m * are, d, sd, sd, k, alpha, sides, "t", type)
  if (target == "n") {
    nt <- .mean_n(delta, sd, sd, k, alpha, sides, power, "t", type)
    n1 <- nt / are
  } else if (target == "delta") {
    delta <- .mean_effect(n * are, sd, sd, k, alpha, sides, power, "t", type)
  }
  test <- if (paired) "Wilcoxon signed-rank test (matched pairs)" else "Wilcoxon-Mann-Whitney test (two groups)"
  params <- c(if (paired) c("Mean difference" = if (target == "delta") "to solve" else .fmt_num(delta), "SD of differences" = .fmt_num(sd))
              else c("Difference in means" = if (target == "delta") "to solve" else .fmt_num(delta), "Standard deviation" = .fmt_num(sd)),
              "Assumed distribution" = paste0(parent, " (ARE ", .fmt_num(are, 3), ")"),
              .alpha_row(alpha, sides))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  nn <- if (target == "n") NULL else if (paired) n else c(n, k * n)
  x <- .new_ss("ss_wilcoxon", args, family = "wilcoxon", title = test, approach = "power",
               solved_for = if (target == "delta") "effect" else target,
               groups = if (paired) "Pairs" else labels,
               n_raw = if (target == "n") (if (paired) n1 else c(n1, k * n1)) else NULL, n = nn,
               unit = if (paired) "pairs" else "participants", rounding = rounding,
               inputs = list(delta = delta, sd = sd, paired = paired, parent = parent, alpha = alpha, power = power, sides = sides, ratio = k),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "are", method_label = "t-test sample size divided by the asymptotic relative efficiency",
               formula = "n_rank = n_t / ARE", refs = c("lehmann1975", "faul2007"),
               effect = if (target == "delta") list(label = if (paired) "mean difference" else "difference in means", value = delta, display = .fmt_num(delta, 1)) else NULL)
  x$power <- if (target == "delta") power else pw(x$n_unadjusted[1], delta)
  x$extra$protocol <- .protocol("t tests", paste0(test, ", A.R.E. method"), crit = NULL)
  x
}

#' Sample size or power for McNemar's test of paired proportions
#'
#' Paired binary outcomes (before-after, two tests on the same people, matched
#' pairs). Give the proportions of discordant pairs `p10` and `p01`, or the
#' odds ratio `or = p10 / p01` with the total discordant proportion `p_disc`.
#' Leave `n` or `power` as `NULL`.
#'
#' @param p10 Proportion of pairs positive on the first measurement only.
#' @param p01 Proportion of pairs positive on the second measurement only.
#' @param or,p_disc Odds ratio and total proportion of discordant pairs,
#'   instead of `p10` and `p01`.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Number of pairs.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_mcnemar")`
#' @references
#' Connor RJ. Sample size for testing differences in proportions for the
#'   paired-sample design. Biometrics. 1987;43(1):207-11.
#' @examples
#' ss_mcnemar(p10 = 0.25, p01 = 0.10)
#' ss_mcnemar(or = 2.5, p_disc = 0.35)
#' @export
ss_mcnemar <- function(p10 = NULL, p01 = NULL, or = NULL, p_disc = NULL, alpha = 0.05, power = 0.80,
                       n = NULL, sides = 2, rounding = NULL) {
  args <- .capture_args(environment())
  if (!is.null(or) || !is.null(p_disc)) {
    or <- .as_pos(or, "or")
    p_disc <- .as_prop(p_disc, "p_disc")
    p10 <- p_disc * or / (1 + or)
    p01 <- p_disc / (1 + or)
  }
  p10 <- .as_prop(p10, "p10")
  p01 <- .as_prop(p01, "p01")
  if (p10 == p01) stop("`p10` and `p01` must differ.", call. = FALSE)
  if (p10 + p01 > 1) stop("`p10 + p01` cannot exceed 1.", call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power)
  za <- .z_alpha(alpha, sides)
  psi <- p10 + p01
  dl <- p10 - p01
  pw <- function(m) stats::pnorm((abs(dl) * sqrt(m) - za * sqrt(psi)) / sqrt(psi - dl^2))
  n_raw <- if (target == "n") (za * sqrt(psi) + .z_beta(power) * sqrt(psi - dl^2))^2 / dl^2 else NULL
  params <- c("Discordant pairs (10 / 01)" = paste(.fmt_pct(p10), "/", .fmt_pct(p01)),
              "Odds ratio (p10 / p01)" = .fmt_num(p10 / p01, 3), .alpha_row(alpha, sides))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_mcnemar", args, family = "mcnemar", title = "McNemar test of paired proportions",
               approach = "power", solved_for = target, groups = "Pairs", unit = "pairs",
               n_raw = n_raw, n = if (target != "n") n else NULL, rounding = rounding,
               inputs = list(p10 = p10, p01 = p01, alpha = alpha, power = power, sides = sides),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "connor", method_label = "Connor (1987) normal approximation",
               formula = "n = (z_a sqrt(psi) + z_b sqrt(psi - delta^2))^2 / delta^2, psi = p10 + p01, delta = p10 - p01",
               refs = "connor1987")
  x$power <- pw(x$n_unadjusted[1])
  x$extra$protocol <- .protocol("z tests", "Proportions: McNemar test (paired), normal approximation", crit = za, crit_name = "Critical z")
  x
}
