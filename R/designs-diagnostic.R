# Diagnostic accuracy and agreement -------------------------------------------

#' Sample size for sensitivity and specificity
#'
#' Two aims:
#' * **Estimate** sensitivity and specificity with a given precision `d`
#'   (Buderer 1996): the cases needed are `z^2 Se (1 - Se) / d^2`, divided by
#'   the prevalence to give the people to recruit; likewise the non-cases for
#'   specificity, divided by 1 - prevalence. The larger total is required.
#' * **Test** that sensitivity (or specificity) exceeds a minimum acceptable
#'   value `sens0` (`spec0`), with a one-sided normal-approximation test
#'   (Flahault et al. 2005).
#'
#' Give `sens`, `spec` or both. With `n` instead of `d` (estimation) or
#' `power = NULL` (test), the function returns what that sample size achieves.
#'
#' @param sens,spec Expected sensitivity and specificity.
#' @param prev Prevalence of the condition among the people recruited.
#' @param d Precision (half-width of the confidence interval) for estimation.
#' @param conf Confidence level for estimation.
#' @param sens0,spec0 Minimum acceptable values, for a test.
#' @param alpha,power,sides For a test (one-sided by default).
#' @param n Total number of people recruited.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_diagnostic")`
#' @references
#' Buderer NM. Statistical methodology: I. Incorporating the prevalence of
#'   disease into the sample size calculation for sensitivity and specificity.
#'   Acad Emerg Med. 1996;3(9):895-900.
#'
#' Flahault A, Cadilhac M, Thomas G. Sample size calculation should be
#'   performed for design accuracy in diagnostic test studies. J Clin
#'   Epidemiol. 2005;58(8):859-62.
#' @examples
#' ss_diagnostic(sens = 0.90, spec = 0.85, prev = 0.20, d = 0.05)
#' ss_diagnostic(sens = 0.90, prev = 0.20, n = 500)
#' ss_diagnostic(sens = 0.90, sens0 = 0.80, prev = 0.30)
#' @export
ss_diagnostic <- function(sens = NULL, spec = NULL, prev, d = NULL, conf = 0.95,
                          sens0 = NULL, spec0 = NULL, alpha = 0.05, power = 0.80,
                          sides = 1, n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  sens <- .as_prop(sens, "sens", allow_null = TRUE)
  spec <- .as_prop(spec, "spec", allow_null = TRUE)
  if (is.null(sens) && is.null(spec)) .stop_need("sens")
  prev <- .as_prop(prev, "prev")
  sens0 <- .as_prop(sens0, "sens0", allow_null = TRUE)
  spec0 <- .as_prop(spec0, "spec0", allow_null = TRUE)
  test <- !is.null(sens0) || !is.null(spec0)
  n <- .as_n(n)
  conf <- .as_prop(conf, "conf")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  if (!test && is.null(d) && is.null(n)) d <- 0.05
  d <- .as_prop(d, "d", allow_null = TRUE)
  if (test && !is.null(sens) && !is.null(sens0) && sens <= sens0) stop("`sens` must exceed `sens0`.", call. = FALSE)
  if (test && !is.null(spec) && !is.null(spec0) && spec <= spec0) stop("`spec` must exceed `spec0`.", call. = FALSE)
  # what each measure needs: people with (cases) or without (non-cases) the condition
  zc <- .z_conf(conf)
  za <- .z_alpha(alpha, sides)
  frac <- c(sens = prev, spec = 1 - prev)
  val <- c(sens = sens %||% NA, spec = spec %||% NA)
  null <- c(sens = sens0 %||% NA, spec = spec0 %||% NA)
  use <- names(val)[!is.na(val) & (if (test) !is.na(null) else TRUE)]
  if (!length(use)) stop("Give `sens` with `sens0`, or `spec` with `spec0`, for a test.", call. = FALSE)
  need_n <- function(m) {
    if (test) (za * sqrt(null[m] * (1 - null[m])) + .z_beta(power) * sqrt(val[m] * (1 - val[m])))^2 / (val[m] - null[m])^2
    else zc^2 * val[m] * (1 - val[m]) / d^2
  }
  pw_at <- function(m, N) {
    k <- N * frac[m]
    stats::pnorm((abs(val[m] - null[m]) * sqrt(k) - za * sqrt(null[m] * (1 - null[m]))) / sqrt(val[m] * (1 - val[m])))
  }
  prec_at <- function(m, N) zc * sqrt(val[m] * (1 - val[m]) / (N * frac[m]))
  labels <- c(sens = "sensitivity", spec = "specificity")
  params <- c(if (!is.null(sens)) c("Sensitivity" = paste0(.fmt_pct(sens), if (!is.null(sens0)) paste0(" (minimum ", .fmt_pct(sens0), ")") else "")),
              if (!is.null(spec)) c("Specificity" = paste0(.fmt_pct(spec), if (!is.null(spec0)) paste0(" (minimum ", .fmt_pct(spec0), ")") else "")),
              "Prevalence" = .fmt_pct(prev))
  common <- list(fun = "ss_diagnostic", args = args, family = if (test) "diagnostic_test" else "diagnostic",
                 title = if (test) "Diagnostic accuracy: test of sensitivity / specificity" else "Diagnostic accuracy: sensitivity and specificity",
                 approach = if (test) "power" else "precision", rounding = rounding,
                 method = if (test) "normal" else "buderer",
                 method_label = if (test) "Normal approximation, one-sample proportion test (Flahault et al. 2005)" else "Buderer (1996)",
                 formula = if (test) "cases = (z_a sqrt(S0 (1 - S0)) + z_b sqrt(S (1 - S)))^2 / (S - S0)^2; N = cases / prevalence"
                           else "cases = z^2 Se (1 - Se) / d^2; N = cases / prevalence (non-cases / (1 - prevalence) for specificity)",
                 refs = if (test) c("flahault2005", "buderer1996") else "buderer1996",
                 inputs = list(sens = sens, spec = spec, prev = prev, d = d, conf = conf, sens0 = sens0, spec0 = spec0,
                               alpha = alpha, power = power, sides = sides))
  if (is.null(n)) {
    per <- vapply(use, function(m) need_n(m) / frac[m], numeric(1))
    N <- max(per)
    steps <- do.call(.make_steps, as.list(stats::setNames(
      paste0(.fmt_num(per, 5), " (", vapply(use, function(m) .fmt_num(need_n(m), 5), ""), if (length(use)) c(sens = " cases", spec = " non-cases")[use] else "", " needed)"),
      paste("Total for", labels[use]))))
    params <- c(params, if (test) c(.alpha_row(alpha, sides), "Power" = .fmt_pct(power)) else c("Precision" = paste0(.pm(), .fmt_pct(d, 1)), "Confidence" = .fmt_pct(conf)))
    x <- do.call(.new_ss, c(common, list(solved_for = "n", n_raw = N, params = params, steps = steps,
                                         target_power = if (test) power else NULL, alpha = if (test) alpha else NULL,
                                         sides = if (test) sides else NULL, conf = if (!test) conf else NULL)))
    Nr <- unname(x$n_unadjusted[1])
    x$extra$expected <- c(cases = Nr * prev, noncases = Nr * (1 - prev))
    if (test) x$power <- min(vapply(use, function(m) pw_at(m, Nr), numeric(1)))
    x$notes <- c(x$notes, sprintf("Of %s people, about %s are expected to have the condition and %s not to.",
                                  .fmt_int(Nr), .fmt_int(floor(Nr * prev)), .fmt_int(ceiling(Nr * (1 - prev)))))
    return(x)
  }
  if (test) {
    pws <- vapply(use, function(m) pw_at(m, n), numeric(1))
    return(do.call(.new_ss, c(common, list(solved_for = "power", n = n, params = c(params, .alpha_row(alpha, sides)),
                                           power = min(pws), alpha = alpha, sides = sides,
                                           steps = do.call(.make_steps, as.list(stats::setNames(vapply(pws, .fmt_pct, "", 1), paste("Power for", labels[use]))))))))
  }
  pr <- vapply(use, function(m) prec_at(m, n), numeric(1))
  do.call(.new_ss, c(common, list(solved_for = "precision", n = n, params = c(params, "Confidence" = .fmt_pct(conf)), conf = conf,
                                  precision = list(value = max(pr), display = paste(paste0(labels[use], " ", .pm(), vapply(pr, .fmt_pct, "", 1)), collapse = ", ")))))
}

# Hanley and McNeil (1982) standard error of the AUC.
.auc_se <- function(A, nA, nN) {
  Q1 <- A / (2 - A)
  Q2 <- 2 * A^2 / (1 + A)
  sqrt((A * (1 - A) + (nA - 1) * (Q1 - A^2) + (nN - 1) * (Q2 - A^2)) / (nA * nN))
}

#' Sample size for the area under the ROC curve
#'
#' Test that the AUC exceeds `auc0` (0.5 = no discrimination), or estimate it
#' with precision `d`, using the standard error of Hanley and McNeil (1982).
#'
#' @param auc Expected area under the curve.
#' @param auc0 AUC under the null hypothesis (test).
#' @param d Precision for estimation; giving it switches to estimation.
#' @param aim `"test"` or `"estimate"` (set automatically when `d` is given).
#' @param ratio People without the condition per person with it.
#' @param conf Confidence level (estimation).
#' @param alpha,power,sides For a test.
#' @param n Number of people with the condition.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_auc")`
#' @references
#' Hanley JA, McNeil BJ. The meaning and use of the area under a receiver
#'   operating characteristic (ROC) curve. Radiology. 1982;143(1):29-36.
#' @examples
#' ss_auc(auc = 0.75)
#' ss_auc(auc = 0.80, auc0 = 0.70, ratio = 2)
#' ss_auc(auc = 0.80, d = 0.05)
#' @export
ss_auc <- function(auc, auc0 = 0.5, d = NULL, aim = c("test", "estimate"), ratio = 1, conf = 0.95,
                   alpha = 0.05, power = 0.80, sides = 2, n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  aim <- match.arg(aim)
  if (!is.null(d)) aim <- "estimate"
  args$aim <- aim
  auc <- .as_prop(auc, "auc")
  auc0 <- .as_prop(auc0, "auc0")
  d <- .as_prop(d, "d", allow_null = TRUE)
  k <- .as_pos(ratio, "ratio")
  conf <- .as_prop(conf, "conf")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  groups <- c("With the condition", "Without the condition")
  if (aim == "test" && auc == auc0) stop("`auc` must differ from `auc0`.", call. = FALSE)
  za <- .z_alpha(alpha, sides)
  zc <- .z_conf(conf)
  pw <- function(m) stats::pnorm((abs(auc - auc0) - za * .auc_se(auc0, m, k * m)) / .auc_se(auc, m, k * m))
  common <- list(fun = "ss_auc", args = args, family = if (aim == "test") "auc" else "auc_precision",
                 title = if (aim == "test") "Area under the ROC curve: test" else "Area under the ROC curve: estimation",
                 approach = if (aim == "test") "power" else "precision", groups = groups, rounding = rounding,
                 method = "hanley_mcneil", method_label = "Hanley and McNeil (1982) standard error",
                 formula = "SE(A)^2 = (A(1 - A) + (n1 - 1)(Q1 - A^2) + (n0 - 1)(Q2 - A^2)) / (n1 n0), Q1 = A/(2 - A), Q2 = 2A^2/(1 + A)",
                 refs = "hanley1982",
                 inputs = list(auc = auc, auc0 = auc0, d = d, ratio = k, conf = conf, alpha = alpha, power = power, sides = sides))
  base <- c("Expected AUC" = .fmt_num(auc, 3))
  if (k != 1) base <- c(base, "Without / with the condition" = paste0(.fmt_num(k), ":1"))
  if (aim == "test") {
    base <- c(base, "AUC under H0" = .fmt_num(auc0, 3), .alpha_row(alpha, sides))
    target <- .solve_target(n = n, power = power)
    if (target == "n") {
      nA <- .first_n(function(m) pw(m) >= power, lo = 2)
      x <- do.call(.new_ss, c(common, list(solved_for = "n", n_raw = c(nA, k * nA), params = c(base, "Power" = .fmt_pct(power)),
                                           target_power = power, alpha = alpha, sides = sides)))
      x$power <- stats::pnorm((abs(auc - auc0) - za * .auc_se(auc0, x$n_unadjusted[1], x$n_unadjusted[2])) / .auc_se(auc, x$n_unadjusted[1], x$n_unadjusted[2]))
      return(x)
    }
    return(do.call(.new_ss, c(common, list(solved_for = "power", n = c(n, k * n), params = base, power = pw(n), alpha = alpha, sides = sides))))
  }
  base <- c(base, "Confidence" = .fmt_pct(conf))
  if (is.null(n)) {
    if (is.null(d)) stop(.with_example("Give `d` (the precision) to solve for n, or `n` to get the precision."), call. = FALSE)
    nA <- .first_n(function(m) zc * .auc_se(auc, m, k * m) <= d, lo = 2)
    return(do.call(.new_ss, c(common, list(solved_for = "n", n_raw = c(nA, k * nA), conf = conf,
                                           params = c(base, "Precision" = paste0(.pm(), .fmt_num(d, 3)))))))
  }
  h <- zc * .auc_se(auc, n, k * n)
  do.call(.new_ss, c(common, list(solved_for = "precision", n = c(n, k * n), params = base, conf = conf,
                                  precision = list(value = h, display = paste0(.pm(), .fmt_num(h, 3))))))
}

# Donner and Eliasziw (1992) cell probabilities for two raters, binary rating.
.kappa_cells <- function(k, p) c(p^2 + p * (1 - p) * k, 2 * p * (1 - p) * (1 - k), (1 - p)^2 + p * (1 - p) * k)

#' Sample size for Cohen's kappa (two raters, binary rating)
#'
#' Test H0: kappa = `kappa0` against kappa = `kappa` with the goodness-of-fit
#' approach of Donner and Eliasziw (1992). Leave one of `n`, `power` or
#' `kappa` as `NULL`.
#'
#' @param kappa Expected agreement (kappa).
#' @param kappa0 Kappa under the null hypothesis (0 = chance agreement;
#'   often 0.4 or 0.6 in reliability studies).
#' @param prev Expected proportion rated positive.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Number of subjects rated.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_kappa")`
#' @references
#' Donner A, Eliasziw M. A goodness-of-fit approach to inference procedures
#'   for the kappa statistic: confidence interval construction,
#'   significance-testing and sample size estimation. Stat Med.
#'   1992;11(11):1511-9.
#' @examples
#' ss_kappa(kappa = 0.8, kappa0 = 0.6, prev = 0.3)
#' ss_kappa(kappa = 0.6, kappa0 = 0.4, prev = 0.5, n = 100, power = NULL)
#' @export
ss_kappa <- function(kappa = NULL, kappa0 = 0, prev = 0.5, alpha = 0.05, power = 0.80, sides = 2,
                     n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  kappa <- .as_num(kappa, "kappa", allow_null = TRUE)
  kappa0 <- .as_num(kappa0, "kappa0")
  prev <- .as_prop(prev, "prev")
  kmin <- -min(prev, 1 - prev) / max(prev, 1 - prev)
  for (kk in c(kappa, kappa0)) if (kk <= kmin || kk >= 1) stop(sprintf("Kappa values must lie between %s and 1 for this prevalence.", .fmt_num(kmin, 3)), call. = FALSE)
  if (!is.null(kappa) && kappa == kappa0) stop("`kappa` must differ from `kappa0`.", call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, kappa = kappa)
  za <- .z_alpha(alpha, sides)
  delta2 <- function(k1) { P0 <- .kappa_cells(kappa0, prev); sum((.kappa_cells(k1, prev) - P0)^2 / P0) }
  pw <- function(m, k1) stats::pnorm(sqrt(m * delta2(k1)) - za)
  if (target == "n") {
    n_raw <- (za + .z_beta(power))^2 / delta2(kappa)
  } else if (target == "kappa") {
    kappa <- .root(function(k1) pw(n, k1) - power, c(kappa0 + 1e-6, 1 - 1e-6))
    if (is.na(kappa)) stop("No kappa below 1 reaches the target power with this n.", call. = FALSE)
  }
  params <- c("Expected kappa" = if (target == "kappa") "to solve" else .fmt_num(kappa, 3), "Kappa under H0" = .fmt_num(kappa0, 3),
              "Proportion rated positive" = .fmt_pct(prev), .alpha_row(alpha, sides))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_kappa", args, family = "kappa", title = "Agreement between two raters (kappa)",
               approach = "power", solved_for = if (target == "kappa") "effect" else target, unit = "subjects",
               n_raw = if (target == "n") n_raw else NULL, n = if (target != "n") n else NULL, rounding = rounding,
               inputs = list(kappa = kappa, kappa0 = kappa0, prev = prev, alpha = alpha, power = power, sides = sides),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "donner_eliasziw", method_label = "Goodness-of-fit approach (Donner and Eliasziw 1992)",
               formula = "n = (z_a + z_b)^2 / sum((P_i(kappa) - P_i(kappa0))^2 / P_i(kappa0)), three rating patterns",
               refs = "donner1992",
               effect = if (target == "kappa") list(label = "kappa", value = kappa, display = .fmt_num(kappa, 1)) else NULL)
  x$power <- if (target == "kappa") power else pw(x$n_unadjusted[1], kappa)
  x$extra$protocol <- .protocol("z tests", "Kappa, two raters: goodness-of-fit approach",
                                ncp = sqrt(x$n_unadjusted[1] * delta2(kappa)), crit = za, crit_name = "Critical z")
  x
}
