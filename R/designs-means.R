# Means -----------------------------------------------------------------------

# Power for t or z tests. nA = size of group A; for one-sample, k is ignored.
.mean_power <- function(nA, delta, sdA, sdB = sdA, k = 1, alpha, sides,
                        method = "t", type = c("two", "one")) {
  type <- match.arg(type)
  if (type == "one") {
    se <- sdA / sqrt(nA)
    df <- nA - 1
  } else {
    nB <- k * nA
    vA <- sdA^2 / nA
    vB <- sdB^2 / nB
    se <- sqrt(vA + vB)
    df <- if (isTRUE(all.equal(sdA, sdB))) nA + nB - 2 else (vA + vB)^2 / (vA^2 / (nA - 1) + vB^2 / (nB - 1))
  }
  ncp <- abs(delta) / se
  if (method == "z" || df <= 0) return(stats::pnorm(ncp - .z_alpha(alpha, sides)))
  tc <- stats::qt(1 - alpha / sides, df)
  stats::pt(tc, df, ncp = ncp, lower.tail = FALSE)
}

.mean_n <- function(delta, sdA, sdB, k, alpha, sides, power, method, type) {
  za <- .z_alpha(alpha, sides)
  zb <- .z_beta(power)
  nz <- if (type == "one") ((za + zb) * sdA / delta)^2 else (za + zb)^2 * (sdA^2 + sdB^2 / k) / delta^2
  if (method == "z") return(nz)
  f <- function(n) .mean_power(n, delta, sdA, sdB, k, alpha, sides, "t", type) - power
  .root(f, c(if (type == "one") 2 else 2 + 1e-9, max(10, nz * 10 + 100)))
}

.mean_effect <- function(n, sdA, sdB, k, alpha, sides, power, method, type) {
  f <- function(d) .mean_power(n, d, sdA, sdB, k, alpha, sides, method, type) - power
  .root(f, c(1e-9 * sdA, 100 * sdA))
}

.mean_method_label <- function(method) if (method == "t") "t-test (noncentral t distribution)" else "Normal approximation (z)"

#' Sample size to estimate a mean (precision-based)
#'
#' @param sd Anticipated standard deviation.
#' @param d Absolute precision (half-width of the confidence interval).
#' @param rel Relative precision, as a fraction of `mean`.
#' @param mean Anticipated mean (needed with `rel`).
#' @param conf Confidence level.
#' @param N Population size for the finite population correction.
#' @param n Sample size, to solve for precision instead.
#' @param method `"z"` (normal, as in the book chapter) or `"t"`.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_mean_precision")`
#' @references
#' Cochran WG. Sampling techniques. 3rd ed. New York: Wiley; 1977.
#' @examples
#' ss_mean_precision(sd = 450, d = 100)          # 78
#' ss_mean_precision(sd = 1.5, rel = 0.05, mean = 11)   # 29
#' @export
ss_mean_precision <- function(sd, d = NULL, rel = NULL, mean = NULL, conf = 0.95,
                              N = Inf, n = NULL, method = c("z", "t"),
                              rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  args$method <- method
  sd <- .as_pos(sd, "sd")
  conf <- .as_prop(conf, "conf")
  n <- .as_n(n)
  if (!is.null(d) && !is.null(rel)) stop("Give `d` or `rel`, not both.", call. = FALSE)
  z <- .z_conf(conf)
  params <- c("Standard deviation" = .fmt_num(sd), "Confidence level" = .fmt_pct(conf))
  common <- list(fun = "ss_mean_precision", args = args, family = "mean_precision",
                 title = "Estimating a mean (precision-based)", approach = "precision",
                 groups = "Sample", conf = conf, method = method,
                 method_label = if (method == "z") "Normal approximation (Cochran 1977)" else "t distribution",
                 formula = "n = z^2 sd^2 / d^2", refs = "cochran1977")
  if (is.null(n)) {
    if (is.null(d) && is.null(rel)) stop("Give `d` or `rel` to solve for n, or `n`.", call. = FALSE)
    if (!is.null(rel)) {
      if (is.null(mean)) stop("`mean` is needed with `rel`.", call. = FALSE)
      rel <- .as_prop(rel, "rel")
      d <- rel * mean
      params <- c(params, "Mean" = .fmt_num(mean), "Relative precision" = paste0(.fmt_pct(rel), " (", .pm(), .fmt_num(d), ")"))
    } else {
      d <- .as_pos(d, "d")
      params <- c(params, "Absolute precision" = paste0(.pm(), .fmt_num(d)))
    }
    n0 <- z^2 * sd^2 / d^2
    if (method == "t") n0 <- .first_n(function(m) stats::qt(1 - (1 - conf) / 2, m - 1) * sd / sqrt(m) <= d, lo = max(2, n0))
    x <- do.call(.new_ss, c(common, list(solved_for = "n", n_raw = n0, rounding = rounding,
      inputs = list(sd = sd, d = d, rel = rel, mean = mean, conf = conf), params = params,
      steps = .make_steps("z" = .fmt_num(z, 4), "n0" = .fmt_num(n0, 6)))))
    return(.auto_adjust(x, N = if (is.finite(N)) N else NULL))
  }
  half <- if (method == "z") z * sd / sqrt(n) else stats::qt(1 - (1 - conf) / 2, n - 1) * sd / sqrt(n)
  if (is.finite(N)) half <- half * sqrt(max(0, (N - n) / (N - 1)))
  do.call(.new_ss, c(common, list(solved_for = "precision", n = n,
    inputs = list(sd = sd, d = half, conf = conf, mean = mean), params = params,
    precision = list(type = "absolute", value = half, display = paste0(.pm(), .fmt_num(half))))))
}

#' Sample size or power for testing one mean
#'
#' @param mu0 Mean under the null hypothesis.
#' @param mua Anticipated mean.
#' @param sd Standard deviation.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Sample size.
#' @param method `"t"` (default, matches [stats::power.t.test()]) or `"z"`
#'   (normal approximation, as in the book chapter).
#' @param direction When solving for mua: `"above"` or `"below"` mu0.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_mean_test")`
#' @references
#' Lachin JM. Introduction to sample size determination and power analysis for
#'   clinical trials. Control Clin Trials. 1981;2(2):93-113.
#'
#' Chow SC, Shao J, Wang H. Sample size calculations in clinical research. 2nd
#'   ed. Boca Raton: Chapman & Hall/CRC; 2008.
#' @examples
#' ss_mean_test(mu0 = 6000, mua = 7000, sd = 1800, power = 0.9)          # 37
#' ss_mean_test(mu0 = 6000, mua = 7000, sd = 1800, power = 0.9, method = "z")  # 35
#' @export
ss_mean_test <- function(mu0, mua = NULL, sd, alpha = 0.05, power = 0.80,
                         sides = 2, n = NULL, method = c("t", "z"),
                         direction = c("above", "below"), rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  direction <- match.arg(direction)
  args$method <- method
  mu0 <- .as_num(mu0, "mu0")
  mua <- .as_num(mua, "mua", allow_null = TRUE)
  sd <- .as_pos(sd, "sd")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, mua = mua)
  base <- c("Null mean" = .fmt_num(mu0), "Anticipated mean" = if (is.null(mua)) "to solve" else .fmt_num(mua),
            "Standard deviation" = .fmt_num(sd), "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  common <- list(fun = "ss_mean_test", args = args, family = "mean_test",
                 title = "Test of one mean", approach = "power", groups = "Sample",
                 alpha = alpha, sides = sides, method = method,
                 method_label = .mean_method_label(method),
                 formula = "n = ((z_a + z_b) sd / (mua - mu0))^2 (z); t: iterate until power is reached",
                 refs = c("lachin1981", "chow2008"))
  if (target == "n") {
    if (mua == mu0) stop("`mua` must differ from `mu0`.", call. = FALSE)
    n0 <- .mean_n(mua - mu0, sd, sd, 1, alpha, sides, power, method, "one")
    x <- do.call(.new_ss, c(common, list(solved_for = "n", n_raw = n0, rounding = rounding,
      inputs = list(mu0 = mu0, mua = mua, sd = sd, alpha = alpha, power = power, sides = sides),
      params = c(base, "Power" = .fmt_pct(power)), target_power = power,
      steps = .make_steps("Difference" = .fmt_num(mua - mu0), "n" = .fmt_num(n0, 6)))))
    x$power <- .mean_power(x$n_unadjusted, mua - mu0, sd, sd, 1, alpha, sides, method, "one")
    return(x)
  }
  if (target == "power") {
    return(do.call(.new_ss, c(common, list(solved_for = "power", n = n,
      inputs = list(mu0 = mu0, mua = mua, sd = sd, alpha = alpha, n = n, sides = sides), params = base,
      power = .mean_power(n, mua - mu0, sd, sd, 1, alpha, sides, method, "one")))))
  }
  dlt <- .mean_effect(n, sd, sd, 1, alpha, sides, power, method, "one")
  mua <- if (direction == "above") mu0 + dlt else mu0 - dlt
  do.call(.new_ss, c(common, list(solved_for = "effect", n = n,
    inputs = list(mu0 = mu0, mua = mua, sd = sd, alpha = alpha, power = power, n = n, sides = sides),
    params = c(base, "Power" = .fmt_pct(power)), power = power, target_power = power,
    effect = list(label = "difference from mu0", value = mua - mu0, display = .fmt_num(mua - mu0, 2)))))
}

#' Sample size or power to compare two means
#'
#' Give the difference `delta` (or both means `mu1`, `mu2`) and the SD.
#' Leave one of `n`, `power` or `delta` as `NULL`.
#'
#' @param delta Anticipated difference in means (mu1 - mu2).
#' @param sd Standard deviation in group 1 (and group 2 unless `sd2` is given).
#' @param sd2 Standard deviation in group 2.
#' @param mu1,mu2 Means, instead of `delta`.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Size of group 1.
#' @param ratio n2 / n1.
#' @param method `"t"` (default) or `"z"` (book chapter).
#' @param labels Group names.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_two_means")`
#' @references
#' Lachin JM. Introduction to sample size determination and power analysis for
#'   clinical trials. Control Clin Trials. 1981;2(2):93-113.
#'
#' Chow SC, Shao J, Wang H. Sample size calculations in clinical research. 2nd
#'   ed. Boca Raton: Chapman & Hall/CRC; 2008.
#' @examples
#' ss_two_means(mu1 = 8, mu2 = 5, sd = 6)                 # 64 per group
#' ss_two_means(mu1 = 8, mu2 = 5, sd = 6, method = "z")   # 63 per group
#' ss_two_means(delta = 3, sd = 6, n = 50, power = NULL)
#' @export
ss_two_means <- function(delta = NULL, sd, sd2 = NULL, mu1 = NULL, mu2 = NULL,
                         alpha = 0.05, power = 0.80, n = NULL, ratio = 1,
                         sides = 2, method = c("t", "z"),
                         labels = c("Group 1", "Group 2"), rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  args$method <- method
  if (!is.null(mu1) || !is.null(mu2)) {
    if (is.null(mu1) || is.null(mu2)) stop("Give both `mu1` and `mu2`.", call. = FALSE)
    if (!is.null(delta)) stop("Give `delta` or `mu1`/`mu2`, not both.", call. = FALSE)
    delta <- mu1 - mu2
  }
  delta <- .as_num(delta, "delta", allow_null = TRUE)
  sd <- .as_pos(sd, "sd")
  sd2 <- if (is.null(sd2)) sd else .as_pos(sd2, "sd2")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, delta = delta)
  if (!is.null(delta) && delta == 0) stop("`delta` must not be 0.", call. = FALSE)
  base <- c("Difference in means" = if (is.null(delta)) "to solve" else .fmt_num(delta),
            "Standard deviation" = if (sd == sd2) .fmt_num(sd) else paste(.fmt_num(sd), "/", .fmt_num(sd2)),
            "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  if (k != 1) base <- c(base, "Allocation ratio" = paste0("1:", .fmt_num(k)))
  common <- list(fun = "ss_two_means", args = args, family = "two_means",
                 title = "Comparison of two means", approach = "power", groups = labels,
                 alpha = alpha, sides = sides, method = method,
                 method_label = .mean_method_label(method),
                 formula = "n1 = (z_a + z_b)^2 (sd1^2 + sd2^2 / k) / delta^2 (z); t: iterate",
                 refs = c("lachin1981", "chow2008"))
  if (target == "n") {
    n1 <- .mean_n(delta, sd, sd2, k, alpha, sides, power, method, "two")
    x <- do.call(.new_ss, c(common, list(solved_for = "n", n_raw = c(n1, k * n1), rounding = rounding,
      inputs = list(delta = delta, sd = sd, sd2 = sd2, alpha = alpha, power = power, sides = sides, ratio = k),
      params = c(base, "Power" = .fmt_pct(power)), target_power = power,
      steps = .make_steps("n1" = .fmt_num(n1, 6)))))
    x$power <- .mean_power(x$n_unadjusted[1], delta, sd, sd2, x$n_unadjusted[2] / x$n_unadjusted[1], alpha, sides, method, "two")
    return(x)
  }
  if (target == "power") {
    return(do.call(.new_ss, c(common, list(solved_for = "power", n = c(n, k * n),
      inputs = list(delta = delta, sd = sd, sd2 = sd2, alpha = alpha, n = n, sides = sides, ratio = k),
      params = base, power = .mean_power(n, delta, sd, sd2, k, alpha, sides, method, "two")))))
  }
  dlt <- .mean_effect(n, sd, sd2, k, alpha, sides, power, method, "two")
  do.call(.new_ss, c(common, list(solved_for = "effect", n = c(n, k * n),
    inputs = list(delta = dlt, sd = sd, sd2 = sd2, alpha = alpha, power = power, n = n, sides = sides, ratio = k),
    params = c(base, "Power" = .fmt_pct(power)), power = power, target_power = power,
    effect = list(label = "difference in means", value = dlt,
                  display = paste0(.fmt_num(dlt, 2), " (", .fmt_num(dlt / sd, 1), " SD)")))))
}

#' Sample size to estimate a difference between two means (precision-based)
#'
#' @param sd,sd2 Standard deviations in the two groups.
#' @param d Absolute precision for the difference.
#' @param conf Confidence level.
#' @param ratio n2 / n1.
#' @param n Size of group 1, to solve for precision.
#' @param labels Group names.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_two_means_precision")`
#' @references
#' Julious SA. Sample sizes for clinical trials with normal data. Stat Med.
#'   2004;23(12):1921-86.
#' @examples
#' ss_two_means_precision(sd = 1.4, sd2 = 1.6, d = 0.5)   # 70 per group
#' @export
ss_two_means_precision <- function(sd, sd2 = NULL, d = NULL, conf = 0.95,
                                   ratio = 1, n = NULL,
                                   labels = c("Group 1", "Group 2"),
                                   rounding = NULL) {
  args <- .capture_args(environment())
  sd <- .as_pos(sd, "sd")
  sd2 <- if (is.null(sd2)) sd else .as_pos(sd2, "sd2")
  conf <- .as_prop(conf, "conf")
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, d = d)
  z <- .z_conf(conf)
  V <- sd^2 + sd2^2 / k
  params <- c("Standard deviations" = paste(.fmt_num(sd), "/", .fmt_num(sd2)), "Confidence level" = .fmt_pct(conf))
  common <- list(fun = "ss_two_means_precision", args = args, family = "two_means_precision",
                 title = "Difference between two means (precision-based)", approach = "precision",
                 groups = labels, conf = conf, method = "z",
                 method_label = "Normal approximation (Julious 2004)",
                 formula = "n = z^2 (sd1^2 + sd2^2 / k) / d^2", refs = "julious2004")
  if (target == "n") {
    d <- .as_pos(d, "d")
    n1 <- z^2 * V / d^2
    return(do.call(.new_ss, c(common, list(solved_for = "n", n_raw = c(n1, k * n1), rounding = rounding,
      inputs = list(sd = sd, sd2 = sd2, d = d, conf = conf, ratio = k),
      params = c(params, "Absolute precision" = paste0(.pm(), .fmt_num(d))),
      steps = .make_steps("n1" = .fmt_num(n1, 6))))))
  }
  half <- z * sqrt(V / n)
  do.call(.new_ss, c(common, list(solved_for = "precision", n = c(n, k * n),
    inputs = list(sd = sd, sd2 = sd2, d = half, conf = conf, ratio = k), params = params,
    precision = list(type = "absolute", value = half, display = paste0(.pm(), .fmt_num(half))))))
}

#' Sample size or power for paired or pre-post means
#'
#' One-sample test on within-pair differences. Give `sd_diff`, or `sd`
#' and the within-pair correlation `rho` (then sd_diff = sd sqrt(2(1 - rho))).
#'
#' @param delta Anticipated mean difference.
#' @param sd_diff Standard deviation of the differences.
#' @param sd,rho Alternative to `sd_diff`.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Number of pairs.
#' @param method `"t"` or `"z"`.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_paired_means")`
#' @references
#' Chow SC, Shao J, Wang H. Sample size calculations in clinical research. 2nd
#'   ed. Boca Raton: Chapman & Hall/CRC; 2008.
#' @examples
#' ss_paired_means(delta = 2, sd = 5, rho = 0.6)
#' @export
ss_paired_means <- function(delta = NULL, sd_diff = NULL, sd = NULL, rho = NULL,
                            alpha = 0.05, power = 0.80, sides = 2, n = NULL,
                            method = c("t", "z"), rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  args$method <- method
  if (is.null(sd_diff)) {
    if (is.null(sd) || is.null(rho)) stop("Give `sd_diff`, or `sd` with `rho`.", call. = FALSE)
    sd <- .as_pos(sd, "sd")
    if (rho <= -1 || rho >= 1) stop("`rho` must be between -1 and 1.", call. = FALSE)
    sd_diff <- sd * sqrt(2 * (1 - rho))
  }
  sd_diff <- .as_pos(sd_diff, "sd_diff")
  delta <- .as_num(delta, "delta", allow_null = TRUE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, delta = delta)
  base <- c("Mean difference" = if (is.null(delta)) "to solve" else .fmt_num(delta),
            "SD of differences" = .fmt_num(sd_diff),
            "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  if (!is.null(rho)) base <- c(base, "Within-pair correlation" = .fmt_num(rho))
  common <- list(fun = "ss_paired_means", args = args, family = "paired_means",
                 title = "Paired or pre-post comparison of means", approach = "power",
                 groups = "Pairs", unit = "pairs", alpha = alpha, sides = sides, method = method,
                 method_label = .mean_method_label(method),
                 formula = "n = ((z_a + z_b) sd_diff / delta)^2 (z); t: iterate", refs = "chow2008")
  if (target == "n") {
    n0 <- .mean_n(delta, sd_diff, sd_diff, 1, alpha, sides, power, method, "one")
    x <- do.call(.new_ss, c(common, list(solved_for = "n", n_raw = n0, rounding = rounding,
      inputs = list(delta = delta, sd_diff = sd_diff, alpha = alpha, power = power, sides = sides),
      params = c(base, "Power" = .fmt_pct(power)), target_power = power,
      steps = .make_steps("n" = .fmt_num(n0, 6)))))
    x$power <- .mean_power(x$n_unadjusted, delta, sd_diff, sd_diff, 1, alpha, sides, method, "one")
    return(x)
  }
  if (target == "power") {
    return(do.call(.new_ss, c(common, list(solved_for = "power", n = n,
      inputs = list(delta = delta, sd_diff = sd_diff, alpha = alpha, n = n, sides = sides), params = base,
      power = .mean_power(n, delta, sd_diff, sd_diff, 1, alpha, sides, method, "one")))))
  }
  dlt <- .mean_effect(n, sd_diff, sd_diff, 1, alpha, sides, power, method, "one")
  do.call(.new_ss, c(common, list(solved_for = "effect", n = n,
    inputs = list(delta = dlt, sd_diff = sd_diff, alpha = alpha, power = power, n = n, sides = sides),
    params = c(base, "Power" = .fmt_pct(power)), power = power, target_power = power,
    effect = list(label = "mean difference", value = dlt, display = .fmt_num(dlt, 2)))))
}
