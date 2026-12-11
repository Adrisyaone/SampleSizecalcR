# Two proportions engine ---------------------------------------------------
# Group A has n_A, group B has k * n_A.

.tp_methods <- c("fleiss", "fleiss_cc", "kelsey", "unpooled", "arcsine", "who")

.tp_var <- function(pA, pB, k, method, null_p = NULL) {
  V1 <- pA * (1 - pA) + pB * (1 - pB) / k
  if (method == "kelsey") {
    # Kelsey et al. (1996): pooled variance under both hypotheses
    pbar <- (pA + k * pB) / (1 + k)
    V <- (1 + 1 / k) * pbar * (1 - pbar)
    return(list(V0 = V, V1 = V))
  }
  V0 <- switch(method,
    unpooled = V1,
    who = (1 + 1 / k) * null_p * (1 - null_p),
    {
      pbar <- (pA + k * pB) / (1 + k)
      (1 + 1 / k) * pbar * (1 - pbar)
    })
  list(V0 = V0, V1 = V1)
}

.tp_n <- function(pA, pB, k, alpha, sides, power, method, null_p = NULL) {
  za <- .z_alpha(alpha, sides)
  zb <- .z_beta(power)
  delta <- abs(pA - pB)
  if (method == "arcsine") {
    h <- asin(sqrt(pA)) - asin(sqrt(pB))
    return((za + zb)^2 * (1 + 1 / k) / (4 * h^2))
  }
  V <- .tp_var(pA, pB, k, if (method == "fleiss_cc") "fleiss" else method, null_p)
  n <- (za * sqrt(V$V0) + zb * sqrt(V$V1))^2 / delta^2
  if (method == "fleiss_cc") n <- n / 4 * (1 + sqrt(1 + 2 * (k + 1) / (n * k * delta)))^2
  n
}

.tp_power <- function(nA, pA, pB, k, alpha, sides, method, null_p = NULL) {
  za <- .z_alpha(alpha, sides)
  delta <- abs(pA - pB)
  if (method == "arcsine") {
    h <- abs(asin(sqrt(pA)) - asin(sqrt(pB)))
    return(stats::pnorm(2 * h * sqrt(nA / (1 + 1 / k)) - za))
  }
  if (method == "fleiss_cc") {
    a <- 2 * (k + 1) / (k * delta)
    if (a / (4 * nA) >= 1) return(0)
    nA <- nA * (1 - a / (4 * nA))^2
  }
  V <- .tp_var(pA, pB, k, if (method == "fleiss_cc") "fleiss" else method, null_p)
  stats::pnorm((delta * sqrt(nA) - za * sqrt(V$V0)) / sqrt(V$V1))
}

.tp_method_label <- function(method) {
  switch(method,
    fleiss = "Pooled-variance normal approximation (Fleiss 2003)",
    fleiss_cc = "Normal approximation with continuity correction (Fleiss 2003)",
    kelsey = "Pooled variance under both hypotheses (Kelsey et al. 1996)",
    unpooled = "Unpooled-variance normal approximation",
    arcsine = "Arcsine transformation (Cohen 1988), suited to small proportions",
    who = "Lwanga & Lemeshow (1991): null variance from the controls' exposure")
}

.tp_refs <- function(method) switch(method, who = "lwanga1991", arcsine = "cohen1988", kelsey = "kelsey1996",
                                     fleiss_cc = c("fleiss1980", "fleiss2003"), "fleiss2003")

.tp_formula <- function(method) {
  switch(method,
    arcsine = "nA = (z_a + z_b)^2 (1 + 1/k) / (4 (asin sqrt(pA) - asin sqrt(pB))^2)",
    fleiss_cc = c("n = (z_a sqrt((1 + 1/k) pbar qbar) + z_b sqrt(pA qA + pB qB / k))^2 / (pA - pB)^2",
                  "n_cc = n/4 (1 + sqrt(1 + 2(k + 1) / (n k |pA - pB|)))^2"),
    who = "n = (z_a sqrt((1 + 1/k) P2* Q2*) + z_b sqrt(P1* Q1* + P2* Q2* / k))^2 / (P1* - P2*)^2",
    unpooled = "n = (z_a + z_b)^2 (pA qA + pB qB / k) / (pA - pB)^2",
    kelsey = "n = (z_a + z_b)^2 (1 + 1/k) pbar qbar / (pA - pB)^2, pbar = (pA + k pB) / (1 + k)",
    "n = (z_a sqrt((1 + 1/k) pbar qbar) + z_b sqrt(pA qA + pB qB / k))^2 / (pA - pB)^2, pbar = (pA + k pB) / (1 + k)")
}

# Generic solver used by two-props, case-control, cohort and RCT designs.
# eff_to_pA converts an effect value to pA (for solving the effect).
.tp_solve <- function(target, pA, pB, k, alpha, sides, power, n, method,
                      null_p = NULL, rounding = NULL, eff_interval = NULL,
                      pA_from_eff = function(e) e) {
  if (target == "n") {
    nA <- .tp_n(pA, pB, k, alpha, sides, power, method, null_p)
    n_raw <- c(nA, k * nA)
    n_r <- ss_round(n_raw, rounding)
    pw <- .tp_power(n_r[1], pA, pB, n_r[2] / n_r[1], alpha, sides, method, null_p)
    return(list(n_raw = n_raw, power = pw, pA = pA))
  }
  if (target == "power") {
    pw <- .tp_power(n, pA, pB, k, alpha, sides, method, null_p)
    return(list(n = c(n, k * n), power = pw, pA = pA))
  }
  f <- function(e) .tp_power(n, pA_from_eff(e), pB, k, alpha, sides, method, null_p) - power
  e <- .root(f, eff_interval)
  if (is.na(e)) stop("No effect in the search range reaches the target power with this n.", call. = FALSE)
  list(n = c(n, k * n), power = power, eff = e, pA = pA_from_eff(e))
}

#' Sample size or power to compare two proportions
#'
#' Hypothesis test of H0: p1 = p2 (WHO manual, hypothesis tests for two
#' population proportions). Leave one of `n`, `power` or `p2` as `NULL`.
#'
#' @param p1,p2 Anticipated proportions in groups 1 and 2.
#' @param alpha Significance level.
#' @param power Target power.
#' @param n Size of group 1 (group 2 is `ratio * n`).
#' @param ratio Allocation ratio n2 / n1.
#' @param sides 1 or 2.
#' @param method `"fleiss"` (pooled variance, default), `"fleiss_cc"`
#'   (continuity correction), `"kelsey"` (pooled variance under both
#'   hypotheses, as in OpenEpi and Epi Info), `"unpooled"`, or `"arcsine"`
#'   (recommended for proportions below 5%, as in WHO Tables 5e-h).
#' @param direction When solving for p2: look `"above"` or `"below"` p1.
#' @param labels Names of the two groups.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_two_props")`
#' @references
#' Fleiss JL, Levin B, Paik MC. Statistical methods for rates and proportions.
#'   3rd ed. Hoboken: Wiley; 2003.
#'
#' Fleiss JL, Tytun A, Ury HK. A simple approximation for calculating sample
#'   sizes for comparing independent proportions. Biometrics.
#'   1980;36(2):343-6.
#'
#' Kelsey JL, Whittemore AS, Evans AS, Thompson WD. Methods in observational
#'   epidemiology. 2nd ed. New York: Oxford University Press; 1996.
#'
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#' @examples
#' # WHO Example 11: 153 per group
#' ss_two_props(p1 = 0.05, p2 = 0.15, sides = 1, power = 0.9)
#' # WHO Example 13 (very small proportions): arcsine method
#' ss_two_props(p1 = 0.0005, p2 = 0.0002, sides = 1, power = 0.8, method = "arcsine")
#' # power with 120 per group
#' ss_two_props(p1 = 0.15, p2 = 0.25, n = 120, power = NULL)
#' @export
ss_two_props <- function(p1, p2 = NULL, alpha = 0.05, power = 0.80, n = NULL,
                         ratio = 1, sides = 2,
                         method = c("fleiss", "fleiss_cc", "kelsey", "unpooled", "arcsine"),
                         direction = c("above", "below"),
                         labels = c("Group 1", "Group 2"), rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  direction <- match.arg(direction)
  args$method <- method
  p1 <- .as_prop(p1, "p1")
  p2 <- .as_prop(p2, "p2", allow_null = TRUE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, p2 = p2)
  if (!is.null(p2) && p1 == p2) stop("`p1` and `p2` must differ.", call. = FALSE)
  if (target != "p2" && method != "arcsine" && min(p1, p2) < 0.05) {
    message("A proportion is below 5%; consider method = \"arcsine\" (WHO Tables 5e-h).")
  }
  # engine: A = group 2? keep A = group 1 (n), B = group 2 (k n)
  interval <- if (direction == "above") c(p1 + 1e-7, 1 - 1e-7) else c(1e-7, p1 - 1e-7)
  # solving p2: engine is symmetric, so put the unknown in pA
  if (target == "p2") {
    res <- .tp_solve("effect", NA, p1, 1 / k, alpha, sides, power, n * k, method,
                     rounding = rounding, eff_interval = interval)
    res$n <- c(n, k * n)
    p2 <- res$eff
  } else {
    res <- .tp_solve(target, p1, p2, k, alpha, sides, power, n, method, rounding = rounding)
  }
  params <- c(stats::setNames(c(.fmt_pct(p1), if (target == "p2") "to solve" else .fmt_pct(p2)),
                              paste("Proportion,", tolower(labels))),
              "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  if (k != 1) params <- c(params, "Allocation ratio" = paste0("1:", .fmt_num(k)))
  .new_ss("ss_two_props", args, family = "two_props",
          title = "Comparison of two proportions", approach = "power",
          solved_for = if (target == "p2") "effect" else target,
          groups = labels, n_raw = res$n_raw, n = res$n, rounding = rounding,
          inputs = list(p1 = p1, p2 = p2, alpha = alpha, power = power, sides = sides, ratio = k),
          params = params, power = res$power, target_power = power,
          alpha = alpha, sides = sides, method = method,
          method_label = .tp_method_label(method), formula = .tp_formula(method),
          steps = .make_steps("z_alpha" = .fmt_num(.z_alpha(alpha, sides), 4),
                              "Difference" = .fmt_num(abs(p1 - p2), 4)),
          refs = .tp_refs(method),
          effect = if (target == "p2") list(label = tolower(paste("proportion,", labels[2])), value = p2,
                                            display = paste0(.fmt_pct(p2, 1), " (difference ", .fmt_num(100 * (p2 - p1), 1), " points)")) else NULL)
}

#' Sample size to estimate a difference between two proportions
#'
#' Precision-based: the confidence interval for p1 - p2 should have
#' half-width `d` (WHO manual, two-sample situations).
#'
#' @param p1,p2 Anticipated proportions (use 0.5 if unknown).
#' @param d Absolute precision for the difference.
#' @param conf Confidence level.
#' @param ratio Allocation ratio n2 / n1.
#' @param n Size of group 1, to solve for precision instead.
#' @param labels Group names.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_two_props_precision")`
#' @references
#' Fleiss JL, Levin B, Paik MC. Statistical methods for rates and proportions.
#'   3rd ed. Hoboken: Wiley; 2003.
#' @examples
#' # WHO Example 9: 769 per group
#' ss_two_props_precision(p1 = 0.5, p2 = 0.5, d = 0.05)
#' @export
ss_two_props_precision <- function(p1, p2, d = NULL, conf = 0.95, ratio = 1,
                                   n = NULL, labels = c("Group 1", "Group 2"),
                                   rounding = NULL) {
  args <- .capture_args(environment())
  p1 <- .as_prop(p1, "p1")
  p2 <- .as_prop(p2, "p2")
  conf <- .as_prop(conf, "conf")
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, d = d)
  z <- .z_conf(conf)
  V <- p1 * (1 - p1) + p2 * (1 - p2) / k
  params <- c(stats::setNames(c(.fmt_pct(p1), .fmt_pct(p2)), paste("Proportion,", tolower(labels))),
              "Confidence level" = .fmt_pct(conf))
  common <- list(fun = "ss_two_props_precision", args = args, family = "two_props_precision",
                 title = "Difference between two proportions (precision-based)",
                 approach = "precision", groups = labels, conf = conf,
                 method = "wald", method_label = "Normal approximation (Fleiss et al. 2003)",
                 formula = "n = z^2 (p1 q1 + p2 q2 / k) / d^2", refs = "fleiss2003")
  if (target == "n") {
    d <- .as_prop(d, "d")
    nA <- z^2 * V / d^2
    return(do.call(.new_ss, c(common, list(solved_for = "n", n_raw = c(nA, k * nA), rounding = rounding,
      inputs = list(p1 = p1, p2 = p2, d = d, conf = conf, ratio = k),
      params = c(params, "Absolute precision" = paste0(.pm(), .fmt_pts(d))),
      steps = .make_steps("V = p1 q1 + p2 q2 / k" = .fmt_num(V, 4), "n" = .fmt_num(nA, 6))))))
  }
  half <- z * sqrt(V / n)
  do.call(.new_ss, c(common, list(solved_for = "precision", n = c(n, k * n),
    inputs = list(p1 = p1, p2 = p2, d = half, conf = conf, ratio = k), params = params,
    precision = list(type = "absolute", value = half, display = paste0(.pm(), .fmt_pts(half))))))
}

# Case-control --------------------------------------------------------------

.or_to_p1 <- function(or, p0) or * p0 / (1 - p0 + or * p0)
.p1_to_or <- function(p1, p0) (p1 / (1 - p1)) / (p0 / (1 - p0))

#' Sample size or power for an unmatched case-control study
#'
#' Tests H0: OR = 1. Give the exposure prevalence among controls `p0` and
#' either the odds ratio `or` or the exposure prevalence among cases `p1`.
#' Leave one of `n`, `power` or the effect (`or` and `p1`) as `NULL`.
#'
#' @param or Anticipated odds ratio.
#' @param p0 Exposure prevalence among controls (P2* in the WHO manual).
#' @param p1 Exposure prevalence among cases (P1*), instead of `or`.
#' @param n Number of cases.
#' @param ratio Controls per case.
#' @param method `"fleiss"` (pooled variance; matches epiR and the book
#'   chapter), `"fleiss_cc"`, `"kelsey"` (as in OpenEpi), `"who"` (null
#'   variance from P2*, reproduces WHO Table 7), `"unpooled"` or `"arcsine"`.
#' @param direction When solving for the odds ratio: `"above"` or `"below"` 1.
#' @inheritParams ss_two_props
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_casecontrol")`
#' @references
#' Schlesselman JJ. Case-control studies: design, conduct, analysis. New York:
#'   Oxford University Press; 1982.
#'
#' Fleiss JL, Levin B, Paik MC. Statistical methods for rates and proportions.
#'   3rd ed. Hoboken: Wiley; 2003.
#'
#' Fleiss JL, Tytun A, Ury HK. A simple approximation for calculating sample
#'   sizes for comparing independent proportions. Biometrics.
#'   1980;36(2):343-6.
#'
#' Kelsey JL, Whittemore AS, Evans AS, Thompson WD. Methods in observational
#'   epidemiology. 2nd ed. New York: Oxford University Press; 1996.
#'
#' Lwanga SK, Lemeshow S. Sample size determination in health studies: a
#'   practical manual. Geneva: World Health Organization; 1991.
#'
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#' @examples
#' # WHO Example 15: 130 per group with method = "who"; 141 with Fleiss
#' ss_casecontrol(or = 2, p0 = 0.30, power = 0.80, method = "who")
#' ss_casecontrol(or = 2, p0 = 0.30, power = 0.80)
#' # two controls per case
#' ss_casecontrol(or = 2, p0 = 0.30, ratio = 2)
#' # smallest detectable OR with 200 cases and 200 controls
#' ss_casecontrol(p0 = 0.3, n = 200, power = 0.8, or = NULL)
#' @export
ss_casecontrol <- function(or = NULL, p0, p1 = NULL, alpha = 0.05,
                           power = 0.80, n = NULL, ratio = 1, sides = 2,
                           method = c("fleiss", "fleiss_cc", "kelsey", "who", "unpooled", "arcsine"),
                           direction = c("above", "below"), rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  direction <- match.arg(direction)
  args$method <- method
  p0 <- .as_prop(p0, "p0")
  if (!is.null(or) && !is.null(p1)) stop("Give `or` or `p1`, not both.", call. = FALSE)
  if (!is.null(or)) {
    or <- .as_pos(or, "or")
    p1 <- .or_to_p1(or, p0)
  } else if (!is.null(p1)) {
    p1 <- .as_prop(p1, "p1")
    or <- .p1_to_or(p1, p0)
  }
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, or = or)
  if (target != "or" && abs(or - 1) < 1e-12) stop("`or` must differ from 1.", call. = FALSE)
  interval <- if (direction == "above") c(p0 + 1e-7, 1 - 1e-7) else c(1e-7, p0 - 1e-7)
  res <- .tp_solve(if (target == "or") "effect" else target, p1, p0, k, alpha, sides, power, n,
                   method, null_p = p0, rounding = rounding, eff_interval = interval)
  if (target == "or") {
    p1 <- res$pA
    or <- .p1_to_or(p1, p0)
  }
  params <- c("Odds ratio" = if (target == "or") "to solve" else .fmt_num(or),
              "Exposure among controls (P2*)" = .fmt_pct(p0),
              "Exposure among cases (P1*)" = if (target == "or") "to solve" else .fmt_pct(p1, 1),
              "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  if (k != 1) params <- c(params, "Controls per case" = .fmt_num(k))
  .new_ss("ss_casecontrol", args, family = "casecontrol",
          title = "Unmatched case-control study (H0: OR = 1)", approach = "power",
          solved_for = if (target == "or") "effect" else target,
          groups = c("Cases", "Controls"), n_raw = res$n_raw, n = res$n, rounding = rounding,
          inputs = list(or = or, p0 = p0, p1 = p1, alpha = alpha, power = power, sides = sides, ratio = k),
          params = params, power = res$power, target_power = power,
          alpha = alpha, sides = sides, method = method,
          method_label = .tp_method_label(method), formula = c("P1* = OR P2* / (1 - P2* + OR P2*)", .tp_formula(method)),
          steps = .make_steps("P1* (exposure among cases)" = .fmt_num(p1, 4),
                              "z_alpha" = .fmt_num(.z_alpha(alpha, sides), 4)),
          refs = c(.tp_refs(method), "schlesselman1982"), extra = list(named_groups = k != 1),
          effect = if (target == "or") list(label = "odds ratio", value = or,
                                            display = paste0(.fmt_num(or, 2), " (exposure among cases ", .fmt_pct(p1, 1), ")")) else NULL)
}

#' Sample size to estimate an odds ratio with relative precision
#'
#' The estimate should fall within `rel` x 100% of the true odds ratio
#' (WHO manual, estimating an odds ratio with specified relative precision).
#'
#' @param or Anticipated odds ratio.
#' @param p0 Exposure prevalence among controls.
#' @param rel Relative precision epsilon (0.25 = within 25%).
#' @param conf Confidence level.
#' @param ratio Controls per case.
#' @param n Number of cases, to solve for precision instead.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_casecontrol_precision")`
#' @references
#' O'Neill RT. Sample sizes for estimation of the odds ratio in unmatched
#'   case-control studies. Am J Epidemiol. 1984;120(1):145-53.
#' @examples
#' # WHO Example 14: 408 per group
#' ss_casecontrol_precision(or = 2, p0 = 0.30, rel = 0.25)
#' @export
ss_casecontrol_precision <- function(or, p0, rel = NULL, conf = 0.95, ratio = 1,
                                     n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  or <- .as_pos(or, "or")
  p0 <- .as_prop(p0, "p0")
  conf <- .as_prop(conf, "conf")
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, rel = rel)
  p1 <- .or_to_p1(or, p0)
  z <- .z_conf(conf)
  V <- 1 / (p1 * (1 - p1)) + 1 / (k * p0 * (1 - p0))
  params <- c("Odds ratio" = .fmt_num(or), "Exposure among controls (P2*)" = .fmt_pct(p0),
              "Exposure among cases (P1*)" = .fmt_pct(p1, 1), "Confidence level" = .fmt_pct(conf))
  if (k != 1) params <- c(params, "Controls per case" = .fmt_num(k))
  common <- list(fun = "ss_casecontrol_precision", args = args, family = "casecontrol_precision",
                 title = "Case-control study: estimating an odds ratio (precision-based)",
                 approach = "precision", groups = c("Cases", "Controls"), conf = conf,
                 method = "woolf", method_label = "Log odds ratio, normal approximation (O'Neill 1984)",
                 formula = "n = z^2 [1/(P1* Q1*) + 1/(k P2* Q2*)] / [ln(1 - rel)]^2", refs = "oneill1984",
                 extra = list(named_groups = k != 1))
  if (target == "n") {
    rel <- .as_prop(rel, "rel")
    nA <- z^2 * V / log(1 - rel)^2
    return(do.call(.new_ss, c(common, list(solved_for = "n", n_raw = c(nA, k * nA), rounding = rounding,
      inputs = list(or = or, p0 = p0, p1 = p1, rel = rel, conf = conf, ratio = k),
      params = c(params, "Relative precision" = .fmt_pct(rel)),
      steps = .make_steps("P1*" = .fmt_num(p1, 4), "[ln(1 - rel)]^2" = .fmt_num(log(1 - rel)^2, 4), "n" = .fmt_num(nA, 6))))))
  }
  rel_ach <- 1 - exp(-z * sqrt(V / n))
  do.call(.new_ss, c(common, list(solved_for = "precision", n = c(n, k * n),
    inputs = list(or = or, p0 = p0, p1 = p1, rel = rel_ach, conf = conf, ratio = k), params = params,
    precision = list(type = "relative", value = rel_ach, display = paste0("within ", .fmt_pct(rel_ach, 1), " of the true OR")))))
}

# Cohort --------------------------------------------------------------------

#' Sample size or power for a cohort study (relative risk)
#'
#' Tests H0: RR = 1. Give the risk in the unexposed `p0` and either the
#' relative risk `rr` or the risk in the exposed `p1`. Leave one of `n`,
#' `power` or the effect as `NULL`.
#'
#' @param rr Anticipated relative risk.
#' @param p0 Risk of disease in the unexposed (P2).
#' @param p1 Risk in the exposed (P1), instead of `rr`.
#' @param n Number exposed.
#' @param ratio Unexposed per exposed.
#' @param method `"fleiss"` (pooled; reproduces WHO Table 9), `"fleiss_cc"`,
#'   `"kelsey"` (as in OpenEpi), `"unpooled"` or `"arcsine"`.
#' @param direction When solving for the relative risk: `"above"` or `"below"` 1.
#' @inheritParams ss_two_props
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_cohort")`
#' @references
#' Fleiss JL, Levin B, Paik MC. Statistical methods for rates and proportions.
#'   3rd ed. Hoboken: Wiley; 2003.
#'
#' Fleiss JL, Tytun A, Ury HK. A simple approximation for calculating sample
#'   sizes for comparing independent proportions. Biometrics.
#'   1980;36(2):343-6.
#'
#' Kelsey JL, Whittemore AS, Evans AS, Thompson WD. Methods in observational
#'   epidemiology. 2nd ed. New York: Oxford University Press; 1996.
#'
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#' @examples
#' # WHO Example 17: 131 per group (exact computation)
#' ss_cohort(rr = 0.5, p0 = 0.35, power = 0.9)
#' @export
ss_cohort <- function(rr = NULL, p0, p1 = NULL, alpha = 0.05, power = 0.80,
                      n = NULL, ratio = 1, sides = 2,
                      method = c("fleiss", "fleiss_cc", "kelsey", "unpooled", "arcsine"),
                      direction = c("above", "below"), rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  direction <- match.arg(direction)
  args$method <- method
  p0 <- .as_prop(p0, "p0")
  if (!is.null(rr) && !is.null(p1)) stop("Give `rr` or `p1`, not both.", call. = FALSE)
  if (!is.null(rr)) {
    rr <- .as_pos(rr, "rr")
    p1 <- rr * p0
    if (p1 >= 1) stop("rr x p0 must be below 1.", call. = FALSE)
  } else if (!is.null(p1)) {
    p1 <- .as_prop(p1, "p1")
    rr <- p1 / p0
  }
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, rr = rr)
  if (target != "rr" && abs(rr - 1) < 1e-12) stop("`rr` must differ from 1.", call. = FALSE)
  interval <- if (direction == "above") c(p0 + 1e-7, 1 - 1e-7) else c(1e-7, p0 - 1e-7)
  res <- .tp_solve(if (target == "rr") "effect" else target, p1, p0, k, alpha, sides, power, n,
                   method, rounding = rounding, eff_interval = interval)
  if (target == "rr") {
    p1 <- res$pA
    rr <- p1 / p0
  }
  params <- c("Relative risk" = if (target == "rr") "to solve" else .fmt_num(rr),
              "Risk in unexposed (P2)" = .fmt_pct(p0),
              "Risk in exposed (P1)" = if (target == "rr") "to solve" else .fmt_pct(p1, 1),
              "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  if (k != 1) params <- c(params, "Unexposed per exposed" = .fmt_num(k))
  .new_ss("ss_cohort", args, family = "cohort",
          title = "Cohort study (H0: RR = 1)", approach = "power",
          solved_for = if (target == "rr") "effect" else target,
          groups = c("Exposed", "Unexposed"), n_raw = res$n_raw, n = res$n, rounding = rounding,
          inputs = list(rr = rr, p0 = p0, p1 = p1, alpha = alpha, power = power, sides = sides, ratio = k),
          params = params, power = res$power, target_power = power,
          alpha = alpha, sides = sides, method = method,
          method_label = .tp_method_label(method), formula = c("P1 = RR x P2", .tp_formula(method)),
          steps = .make_steps("P1 (risk in exposed)" = .fmt_num(p1, 4)),
          refs = .tp_refs(method), extra = list(named_groups = k != 1),
          effect = if (target == "rr") list(label = "relative risk", value = rr,
                                            display = paste0(.fmt_num(rr, 2), " (risk in exposed ", .fmt_pct(p1, 1), ")")) else NULL)
}

#' Sample size to estimate a relative risk with relative precision
#'
#' @param rr Anticipated relative risk.
#' @param p0 Risk in the unexposed.
#' @param rel Relative precision epsilon.
#' @param conf Confidence level.
#' @param ratio Unexposed per exposed.
#' @param n Number exposed, to solve for precision instead.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_cohort_precision")`
#' @references
#' Lemeshow S, Hosmer DW, Klar J, Lwanga SK. Adequacy of sample size in health
#'   studies. Chichester: Wiley; 1990.
#' @examples
#' # WHO Example 16: 44 per group
#' ss_cohort_precision(rr = 2, p0 = 0.20, rel = 0.5)
#' @export
ss_cohort_precision <- function(rr, p0, rel = NULL, conf = 0.95, ratio = 1,
                                n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  rr <- .as_pos(rr, "rr")
  p0 <- .as_prop(p0, "p0")
  conf <- .as_prop(conf, "conf")
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, rel = rel)
  p1 <- rr * p0
  if (p1 >= 1) stop("rr x p0 must be below 1.", call. = FALSE)
  z <- .z_conf(conf)
  V <- (1 - p1) / p1 + (1 - p0) / (k * p0)
  params <- c("Relative risk" = .fmt_num(rr), "Risk in unexposed (P2)" = .fmt_pct(p0),
              "Risk in exposed (P1)" = .fmt_pct(p1, 1), "Confidence level" = .fmt_pct(conf))
  common <- list(fun = "ss_cohort_precision", args = args, family = "cohort_precision",
                 title = "Cohort study: estimating a relative risk (precision-based)",
                 approach = "precision", groups = c("Exposed", "Unexposed"), conf = conf,
                 method = "katz", method_label = "Log relative risk, normal approximation (Lemeshow et al. 1990)",
                 formula = "n = z^2 [(1 - P1)/P1 + (1 - P2)/(k P2)] / [ln(1 - rel)]^2", refs = "lemeshow1990",
                 extra = list(named_groups = k != 1))
  if (target == "n") {
    rel <- .as_prop(rel, "rel")
    nA <- z^2 * V / log(1 - rel)^2
    return(do.call(.new_ss, c(common, list(solved_for = "n", n_raw = c(nA, k * nA), rounding = rounding,
      inputs = list(rr = rr, p0 = p0, p1 = p1, rel = rel, conf = conf, ratio = k),
      params = c(params, "Relative precision" = .fmt_pct(rel)),
      steps = .make_steps("P1" = .fmt_num(p1, 4), "n" = .fmt_num(nA, 6))))))
  }
  rel_ach <- 1 - exp(-z * sqrt(V / n))
  do.call(.new_ss, c(common, list(solved_for = "precision", n = c(n, k * n),
    inputs = list(rr = rr, p0 = p0, p1 = p1, rel = rel_ach, conf = conf, ratio = k), params = params,
    precision = list(type = "relative", value = rel_ach, display = paste0("within ", .fmt_pct(rel_ach, 1), " of the true RR")))))
}
