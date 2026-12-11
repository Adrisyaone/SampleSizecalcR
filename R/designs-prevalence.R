# Prevalence (one proportion) ----------------------------------------------

.ci_halfwidth <- function(n, p, conf, method) {
  z <- .z_conf(conf)
  a <- 1 - conf
  switch(method,
    wald = z * sqrt(p * (1 - p) / n),
    wilson = (z / (1 + z^2 / n)) * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)),
    exact = {
      x <- n * p
      lo <- if (x <= 0) 0 else stats::qbeta(a / 2, x, n - x + 1)
      hi <- if (x >= n) 1 else stats::qbeta(1 - a / 2, x + 1, n - x)
      (hi - lo) / 2
    })
}

#' Sample size to estimate a prevalence (one proportion)
#'
#' Precision-based sample size for a cross-sectional survey estimating a
#' single proportion, with optional finite population correction, design
#' effect and non-response. Give `d` (absolute precision) or `rel`
#' (relative precision) to solve for n, or give `n` to get the precision
#' that n achieves.
#'
#' @param p Anticipated proportion (0.2 or "20%"). Use 0.5 if unknown: it
#'   gives the largest sample size.
#' @param d Absolute precision: half-width of the confidence interval, as a
#'   proportion (0.05 = +/- 5 percentage points).
#' @param rel Relative precision, as a fraction of `p` (0.1 = within 10% of
#'   the true value).
#' @param conf Confidence level.
#' @param N Population size for the finite population correction
#'   (`Inf` = none).
#' @param deff Design effect (1 = simple random sampling).
#' @param nonresponse Expected non-response proportion.
#' @param n Number of completed responses, to solve for precision instead.
#' @param method `"wald"` (normal approximation, as in the WHO manual),
#'   `"wilson"` or `"exact"` (Clopper-Pearson) confidence interval.
#' @param rounding Rounding rule; see [ss_round()].
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_prevalence")`
#' @references
#' Cochran WG. Sampling techniques. 3rd ed. New York: Wiley; 1977.
#'
#' Wilson EB. Probable inference, the law of succession, and statistical
#'   inference. J Am Stat Assoc. 1927;22(158):209-12.
#'
#' Clopper CJ, Pearson ES. The use of confidence or fiducial limits
#'   illustrated in the case of the binomial. Biometrika. 1934;26(4):404-13.
#'
#' Donner A, Birkett N, Buck C. Randomization by cluster: sample size
#'   requirements and analysis. Am J Epidemiol. 1981;114(6):906-14.
#' @examples
#' # WHO Example 1: 246 children
#' ss_prevalence(p = 0.20, d = 0.05)
#' # WHO Example 3: relative precision, 385 (the WHO table rounds to 384)
#' ss_prevalence(p = 0.50, rel = 0.10)
#' # Finite population and cluster sampling
#' ss_prevalence(p = 0.10, rel = 0.20, N = 1500)
#' ss_prevalence(p = 0.5, d = 0.1, deff = 2)
#' # Precision achieved by 300 respondents
#' ss_prevalence(p = 0.2, n = 300)
#' @export
ss_prevalence <- function(p, d = NULL, rel = NULL, conf = 0.95, N = Inf,
                          deff = 1, nonresponse = 0, n = NULL,
                          method = c("wald", "wilson", "exact"),
                          rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  args$method <- method
  p <- .as_prop(p, "p")
  conf <- .as_prop(conf, "conf")
  n <- .as_n(n)
  if (!is.null(d) && !is.null(rel)) stop("Give `d` or `rel`, not both.", call. = FALSE)
  z <- .z_conf(conf)
  method_label <- switch(method,
    wald = "Normal approximation (Cochran 1977)",
    wilson = "Wilson score interval",
    exact = "Exact (Clopper-Pearson) interval")
  refs <- c(switch(method, wilson = "wilson1927", exact = "clopper1934", NULL), "cochran1977")
  params <- c("Expected prevalence" = .fmt_pct(p), "Confidence level" = .fmt_pct(conf))

  if (is.null(n)) {
    if (is.null(d) && is.null(rel)) stop("Give `d` or `rel` to solve for n, or `n` to solve for precision.", call. = FALSE)
    if (!is.null(rel)) {
      rel <- .as_prop(rel, "rel")
      d_abs <- rel * p
      params <- c(params, "Relative precision" = paste0(.fmt_pct(rel), " of ", .fmt_pct(p), " (", .pm(), .fmt_pts(d_abs), ")"))
      formula <- "n0 = z^2 (1 - p) / (rel^2 p)"
    } else {
      d_abs <- .as_prop(d, "d")
      params <- c(params, "Absolute precision" = paste0(.pm(), .fmt_pts(d_abs)))
      formula <- "n0 = z^2 p (1 - p) / d^2"
    }
    if (d_abs >= p || d_abs >= 1 - p) {
      warning("The precision is as wide as the prevalence itself; the interval would include 0 or 1.", call. = FALSE)
    }
    n0 <- switch(method,
      wald = z^2 * p * (1 - p) / d_abs^2,
      {
        start <- z^2 * p * (1 - p) / d_abs^2
        .first_n(function(m) .ci_halfwidth(m, p, conf, method) <= d_abs, lo = max(2, start * 0.5), monotone = FALSE)
      })
    steps <- .make_steps(
      "z (confidence)" = .fmt_num(z, 4),
      "Precision d" = .fmt_num(d_abs, 4),
      "n0" = .fmt_num(n0, 6)
    )
    x <- .new_ss("ss_prevalence", args, family = "prevalence",
                 title = "Prevalence survey (precision-based)",
                 approach = "precision", solved_for = "n", groups = "Sample",
                 n_raw = n0, rounding = rounding,
                 inputs = list(p = p, d = d_abs, rel = rel, conf = conf),
                 params = params, conf = conf, method = method,
                 method_label = method_label, formula = formula, steps = steps,
                 refs = refs)
    x <- .auto_adjust(x, N = if (is.finite(N)) N else NULL,
                      deff = if (deff != 1) deff else NULL,
                      nonresponse = if (nonresponse > 0) nonresponse else NULL)
    return(x)
  }
  # solve for precision
  if (!is.null(d) || !is.null(rel)) stop("Give `n` to solve for precision, or `d`/`rel` to solve for n, not both.", call. = FALSE)
  n_eff <- n / deff
  half <- .ci_halfwidth(n_eff, p, conf, method)
  if (is.finite(N)) half <- half * sqrt(max(0, (N - n) / (N - 1)))
  params <- c(params, "Completed responses" = .fmt_int(n))
  if (deff != 1) params <- c(params, "Design effect" = .fmt_num(deff))
  if (is.finite(N)) params <- c(params, "Population size" = .fmt_int(N))
  disp <- paste0(.pm(), .fmt_pts(half), " (relative: ", .pm(), .fmt_pct(half / p, 1), ")")
  .new_ss("ss_prevalence", args, family = "prevalence",
          title = "Prevalence survey (precision-based)",
          approach = "precision", solved_for = "precision", groups = "Sample",
          n = n, inputs = list(p = p, conf = conf, d = half, rel = half / p),
          params = params, conf = conf, method = method,
          method_label = method_label, formula = "d = z sqrt(DEFF p (1 - p) / n)",
          precision = list(type = "absolute", value = half, display = disp),
          refs = refs)
}

#' Yamane's formula for a finite population
#'
#' `n = N / (1 + N d^2)`. This is the special case of [ss_prevalence()] with
#' p = 0.5, z = 2 (about 95.4% confidence) and the finite population
#' correction; [ss_prevalence()] is preferred because it states its
#' assumptions.
#'
#' @param N Population size.
#' @param d Absolute precision (margin of error).
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_yamane")`
#' @references
#' Yamane T. Statistics: an introductory analysis. 2nd ed. New York: Harper
#'   and Row; 1967.
#' @examples
#' ss_yamane(N = 12000, d = 0.05)
#' @export
ss_yamane <- function(N, d = 0.05, rounding = NULL) {
  args <- .capture_args(environment())
  .as_pos(N, "N")
  d <- .as_prop(d, "d")
  n <- N / (1 + N * d^2)
  .new_ss("ss_yamane", args, family = "yamane",
          title = "Survey of a finite population (Yamane)",
          approach = "precision", solved_for = "n", groups = "Sample",
          n_raw = n, rounding = rounding, inputs = list(N = N, d = d, p = 0.5),
          params = c("Population size" = .fmt_int(N),
                     "Absolute precision" = paste0(.pm(), .fmt_pts(d))),
          method = "yamane", method_label = "Yamane (1967)",
          formula = "n = N / (1 + N d^2)",
          steps = .make_steps("n" = .fmt_num(n, 6)),
          refs = "yamane1967",
          notes = "Equivalent to p = 0.5 and z = 2 (about 95.4% confidence) with the finite population correction.")
}

# exact binomial test power
.binom_power <- function(n, p0, pa, alpha, sides) {
  n <- round(n)
  if (sides == 1) {
    if (pa < p0) {
      cv <- stats::qbinom(alpha, n, p0)
      if (stats::pbinom(cv, n, p0) > alpha) cv <- cv - 1
      if (cv < 0) return(0)
      return(stats::pbinom(cv, n, pa))
    } else {
      cv <- stats::qbinom(1 - alpha, n, p0)
      if (1 - stats::pbinom(cv - 1, n, p0) > alpha) cv <- cv + 1
      if (cv > n) return(0)
      return(1 - stats::pbinom(cv - 1, n, pa))
    }
  }
  lo <- stats::qbinom(alpha / 2, n, p0)
  if (stats::pbinom(lo, n, p0) > alpha / 2) lo <- lo - 1
  hi <- stats::qbinom(1 - alpha / 2, n, p0)
  if (1 - stats::pbinom(hi - 1, n, p0) > alpha / 2) hi <- hi + 1
  pw <- 0
  if (lo >= 0) pw <- pw + stats::pbinom(lo, n, pa)
  if (hi <= n) pw <- pw + 1 - stats::pbinom(hi - 1, n, pa)
  pw
}

.prop1_power <- function(n, p0, pa, alpha, sides, method) {
  if (method == "exact") return(.binom_power(n, p0, pa, alpha, sides))
  za <- .z_alpha(alpha, sides)
  stats::pnorm((abs(pa - p0) * sqrt(n) - za * sqrt(p0 * (1 - p0))) / sqrt(pa * (1 - pa)))
}

#' Sample size or power for testing one proportion
#'
#' Tests H0: P = p0 against an anticipated value pa (WHO manual, hypothesis
#' tests for a population proportion). Leave one of `n`, `power` or `pa`
#' as `NULL` to solve for it.
#'
#' @param p0 Proportion under the null hypothesis.
#' @param pa Anticipated proportion.
#' @param alpha Significance level.
#' @param power Target power.
#' @param sides 1 or 2.
#' @param n Sample size.
#' @param method `"normal"` approximation (WHO) or `"exact"` binomial test.
#' @param direction When solving for `pa`: look `"above"` or `"below"` p0.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_prevalence_test")`
#' @references
#' Lachin JM. Introduction to sample size determination and power analysis for
#'   clinical trials. Control Clin Trials. 1981;2(2):93-113.
#' @examples
#' # WHO Example 5: 211
#' ss_prevalence_test(p0 = 0.5, pa = 0.4, sides = 1, power = 0.9)
#' # power with 150 participants
#' ss_prevalence_test(p0 = 0.5, pa = 0.4, sides = 1, n = 150, power = NULL)
#' @export
ss_prevalence_test <- function(p0, pa = NULL, alpha = 0.05, power = 0.80,
                               sides = 2, n = NULL,
                               method = c("normal", "exact"),
                               direction = c("above", "below"),
                               rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  direction <- match.arg(direction)
  args$method <- method
  args$direction <- direction
  p0 <- .as_prop(p0, "p0")
  pa <- .as_prop(pa, "pa", allow_null = TRUE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, pa = pa)
  if (!is.null(pa) && pa == p0) stop("`pa` must differ from `p0`.", call. = FALSE)
  za <- .z_alpha(alpha, sides)
  method_label <- if (method == "normal") "Normal approximation (Lachin 1981)" else "Exact binomial test"
  base_params <- function(pa) c("Null proportion (p0)" = .fmt_pct(p0),
                                "Anticipated proportion (pa)" = if (is.null(pa)) "to solve" else .fmt_pct(pa),
                                "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  common <- list(fun = "ss_prevalence_test", args = args, family = "prop_test1",
                 title = "Test of one proportion", approach = "power",
                 groups = "Sample", alpha = alpha, sides = sides,
                 method = method, method_label = method_label,
                 formula = "n = (z_a sqrt(p0 q0) + z_b sqrt(pa qa))^2 / (pa - p0)^2",
                 refs = "lachin1981")
  if (target == "n") {
    zb <- .z_beta(power)
    n0 <- (za * sqrt(p0 * (1 - p0)) + zb * sqrt(pa * (1 - pa)))^2 / (pa - p0)^2
    if (method == "exact") {
      n0 <- .first_n(function(m) .binom_power(m, p0, pa, alpha, sides) >= power, lo = max(2, n0 * 0.7), monotone = FALSE)
    }
    x <- do.call(.new_ss, c(common, list(solved_for = "n", n_raw = n0, rounding = rounding,
      inputs = list(p0 = p0, pa = pa, alpha = alpha, power = power, sides = sides),
      params = c(base_params(pa), "Power" = .fmt_pct(power)), target_power = power,
      steps = .make_steps("z_alpha" = .fmt_num(za, 4), "z_beta" = .fmt_num(zb, 4), "n" = .fmt_num(n0, 6)))))
    x$power <- .prop1_power(x$n_unadjusted, p0, pa, alpha, sides, method)
    return(x)
  }
  if (target == "power") {
    pw <- .prop1_power(n, p0, pa, alpha, sides, method)
    return(do.call(.new_ss, c(common, list(solved_for = "power", n = n,
      inputs = list(p0 = p0, pa = pa, alpha = alpha, n = n, sides = sides),
      params = base_params(pa), power = pw))))
  }
  # solve for pa
  f <- function(v) .prop1_power(n, p0, v, alpha, sides, "normal") - power
  interval <- if (direction == "above") c(p0 + 1e-9, 1 - 1e-9) else c(1e-9, p0 - 1e-9)
  pa_sol <- .root(f, interval)
  if (is.na(pa_sol)) stop("No anticipated proportion in that direction reaches the target power.", call. = FALSE)
  do.call(.new_ss, c(common, list(solved_for = "effect", n = n,
    inputs = list(p0 = p0, pa = pa_sol, alpha = alpha, power = power, n = n, sides = sides),
    params = c(base_params(NULL), "Power" = .fmt_pct(power)), target_power = power, power = power,
    effect = list(label = "proportion (pa)", value = pa_sol,
                  display = paste0(.fmt_pct(pa_sol, 1), " (", if (pa_sol > p0) "+" else "", .fmt_num(100 * (pa_sol - p0), 1), " points)")))))
}
