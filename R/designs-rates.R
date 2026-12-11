# Incidence rates -----------------------------------------------------------

#' Sample size to estimate an incidence rate with relative precision
#'
#' n = (z / rel)^2 events. Under the WHO manual's assumptions (each subject
#' followed until the event) this is also the number of subjects.
#'
#' @param rel Relative precision epsilon (0.1 = within 10%).
#' @param conf Confidence level.
#' @param n Number of events, to solve for precision instead.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @references
#' Lwanga SK, Lemeshow S. Sample size determination in health studies: a
#'   practical manual. Geneva: World Health Organization; 1991.
#' @examples
#' # WHO Example 20: 385
#' ss_rate_precision(rel = 0.10)
#' @export
ss_rate_precision <- function(rel = NULL, conf = 0.95, n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  conf <- .as_prop(conf, "conf")
  n <- .as_n(n)
  target <- .solve_target(n = n, rel = rel)
  z <- .z_conf(conf)
  common <- list(fun = "ss_rate_precision", args = args, family = "rate_precision",
                 title = "Incidence rate (precision-based)", approach = "precision",
                 groups = "Sample", unit = "events", conf = conf, method = "normal",
                 method_label = "Normal approximation (Lwanga & Lemeshow 1991)",
                 formula = "n = (z / rel)^2", refs = "lwanga1991",
                 notes = "Equals the number of subjects when each is followed until the event (WHO manual).")
  if (target == "n") {
    rel <- .as_prop(rel, "rel")
    n0 <- (z / rel)^2
    return(do.call(.new_ss, c(common, list(solved_for = "n", n_raw = n0, rounding = rounding,
      inputs = list(rel = rel, conf = conf),
      params = c("Relative precision" = .fmt_pct(rel), "Confidence level" = .fmt_pct(conf)),
      steps = .make_steps("n" = .fmt_num(n0, 6))))))
  }
  r <- z / sqrt(n)
  do.call(.new_ss, c(common, list(solved_for = "precision", n = n,
    inputs = list(rel = r, conf = conf), params = c("Confidence level" = .fmt_pct(conf)),
    precision = list(type = "relative", value = r, display = paste0("within ", .fmt_pct(r, 1), " of the true rate")))))
}

.rate1_power <- function(n, l0, la, alpha, sides, unit) {
  za <- .z_alpha(alpha, sides)
  if (unit == "subjects") {
    stats::pnorm((abs(la - l0) * sqrt(n) - za * l0) / la)
  } else {
    stats::pnorm((abs(la - l0) * sqrt(n) - za * sqrt(l0)) / sqrt(la))
  }
}

#' Sample size or power for testing one incidence rate
#'
#' Tests H0: lambda = lambda0. With `unit = "subjects"` (WHO manual) each
#' subject is followed until the event, assuming exponential survival
#' times; with `unit = "person-time"` events follow a Poisson process and
#' n is person-time.
#'
#' @param lambda0 Incidence rate under the null hypothesis.
#' @param lambdaa Anticipated incidence rate.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Number of subjects or person-time units.
#' @param unit `"subjects"` or `"person-time"`.
#' @param direction When solving for lambdaa: `"above"` or `"below"` lambda0.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @references
#' Lwanga SK, Lemeshow S. Sample size determination in health studies: a
#'   practical manual. Geneva: World Health Organization; 1991.
#' @examples
#' # WHO Example 21: 169
#' ss_rate_test(lambda0 = 0.4, lambdaa = 0.5, sides = 1, power = 0.9)
#' @export
ss_rate_test <- function(lambda0, lambdaa = NULL, alpha = 0.05, power = 0.80,
                         sides = 2, n = NULL, unit = c("subjects", "person-time"),
                         direction = c("above", "below"), rounding = NULL) {
  args <- .capture_args(environment())
  unit <- match.arg(unit)
  direction <- match.arg(direction)
  args$unit <- unit
  l0 <- .as_rate(lambda0, "lambda0")
  la <- .as_rate(lambdaa, "lambdaa", allow_null = TRUE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, lambdaa = la)
  za <- .z_alpha(alpha, sides)
  u <- if (unit == "subjects") "subjects" else "person-time units"
  base <- c("Null rate" = .fmt_num(l0), "Anticipated rate" = if (is.null(la)) "to solve" else .fmt_num(la),
            "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  common <- list(fun = "ss_rate_test", args = args, family = "rate_test",
                 title = "Test of one incidence rate", approach = "power", groups = "Sample",
                 unit = u, alpha = alpha, sides = sides, method = unit,
                 method_label = if (unit == "subjects") "Exponential survival, subjects followed to the event (Lwanga & Lemeshow 1991)" else "Poisson, person-time",
                 formula = if (unit == "subjects") "n = (z_a lambda0 + z_b lambdaa)^2 / (lambdaa - lambda0)^2" else "T = (z_a sqrt(lambda0) + z_b sqrt(lambdaa))^2 / (lambdaa - lambda0)^2",
                 refs = "lwanga1991")
  if (target == "n") {
    zb <- .z_beta(power)
    n0 <- if (unit == "subjects") (za * l0 + zb * la)^2 / (la - l0)^2 else (za * sqrt(l0) + zb * sqrt(la))^2 / (la - l0)^2
    x <- do.call(.new_ss, c(common, list(solved_for = "n", n_raw = n0, rounding = rounding,
      inputs = list(lambda0 = l0, lambdaa = la, alpha = alpha, power = power, sides = sides),
      params = c(base, "Power" = .fmt_pct(power)), target_power = power,
      steps = .make_steps("n" = .fmt_num(n0, 6)))))
    x$power <- .rate1_power(x$n_unadjusted, l0, la, alpha, sides, unit)
    return(x)
  }
  if (target == "power") {
    return(do.call(.new_ss, c(common, list(solved_for = "power", n = n,
      inputs = list(lambda0 = l0, lambdaa = la, alpha = alpha, n = n, sides = sides),
      params = base, power = .rate1_power(n, l0, la, alpha, sides, unit)))))
  }
  f <- function(v) .rate1_power(n, l0, v, alpha, sides, unit) - power
  interval <- if (direction == "above") c(l0 * (1 + 1e-9), l0 * 1e4) else c(l0 * 1e-6, l0 * (1 - 1e-9))
  la <- .root(f, interval)
  if (is.na(la)) stop("No rate in that direction reaches the target power.", call. = FALSE)
  do.call(.new_ss, c(common, list(solved_for = "effect", n = n,
    inputs = list(lambda0 = l0, lambdaa = la, alpha = alpha, power = power, n = n, sides = sides),
    params = c(base, "Power" = .fmt_pct(power)), power = power, target_power = power,
    effect = list(label = "rate", value = la, display = .fmt_num(la, 4)))))
}

.f_lambda <- function(l, duration) {
  if (is.null(duration) || !is.finite(duration)) return(l^2)
  l^3 * duration / (l * duration - 1 + exp(-l * duration))
}

.rate2_terms <- function(l1, l2, k, unit, duration) {
  lbar <- (l1 + k * l2) / (1 + k)
  if (unit == "subjects") {
    list(V0 = (1 + k) * .f_lambda(lbar, duration) / k,
         V1 = (k * .f_lambda(l1, duration) + .f_lambda(l2, duration)) / k, lbar = lbar)
  } else {
    list(V0 = (1 + 1 / k) * lbar, V1 = l1 + l2 / k, lbar = lbar)
  }
}

.rate2_power <- function(n, l1, l2, k, alpha, sides, unit, duration) {
  za <- .z_alpha(alpha, sides)
  V <- .rate2_terms(l1, l2, k, unit, duration)
  stats::pnorm((abs(l1 - l2) * sqrt(n) - za * sqrt(V$V0)) / sqrt(V$V1))
}

#' Sample size or power to compare two incidence rates
#'
#' Follow-up (cohort) studies comparing two incidence rates (WHO manual,
#' Examples 22-23). With `unit = "subjects"` and no `duration`, subjects
#' are followed until the event or for life; give `duration` (T) when the
#' study stops at a fixed time, and each rate is replaced by
#' f(lambda) = lambda^3 T / (lambda T - 1 + exp(-lambda T)). With
#' `unit = "person-time"` (Poisson) n is person-time per group, which is
#' what the book chapter's `who_two_incidence()` computes.
#'
#' @param lambda1,lambda2 Anticipated incidence rates.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Size of group 1 (subjects or person-time).
#' @param ratio n2 / n1.
#' @param duration Fixed study duration T, in the rates' time unit.
#' @param unit `"subjects"` or `"person-time"`.
#' @param direction When solving for lambda2: `"above"` or `"below"` lambda1.
#' @param labels Group names.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @references
#' Lwanga SK, Lemeshow S. Sample size determination in health studies: a
#'   practical manual. Geneva: World Health Organization; 1991.
#'
#' Lachin JM. Introduction to sample size determination and power analysis
#'   for clinical trials. Control Clin Trials. 1981;2(2):93-113.
#' @examples
#' # WHO Example 22: 23 per group; Example 23 (5-year study): 65 per group
#' ss_two_rates(lambda1 = 0.25, lambda2 = 0.10)
#' ss_two_rates(lambda1 = 0.25, lambda2 = 0.10, duration = 5)
#' # person-time version (book chapter): 205 person-years per group
#' ss_two_rates(lambda1 = 0.18, lambda2 = 0.08, unit = "person-time")
#' @export
ss_two_rates <- function(lambda1, lambda2 = NULL, alpha = 0.05, power = 0.80,
                         sides = 2, n = NULL, ratio = 1, duration = NULL,
                         unit = c("subjects", "person-time"),
                         direction = c("below", "above"),
                         labels = c("Group 1", "Group 2"), rounding = NULL) {
  args <- .capture_args(environment())
  unit <- match.arg(unit)
  direction <- match.arg(direction)
  args$unit <- unit
  l1 <- .as_rate(lambda1, "lambda1")
  l2 <- .as_rate(lambda2, "lambda2", allow_null = TRUE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  k <- .as_pos(ratio, "ratio")
  if (!is.null(duration)) .as_pos(duration, "duration")
  if (unit == "person-time" && !is.null(duration)) stop("`duration` applies to unit = \"subjects\".", call. = FALSE)
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, lambda2 = l2)
  za <- .z_alpha(alpha, sides)
  u <- if (unit == "subjects") "subjects" else "person-time units"
  base <- c(stats::setNames(c(.fmt_num(l1), if (is.null(l2)) "to solve" else .fmt_num(l2)), paste("Rate,", tolower(labels))),
            "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  if (!is.null(duration)) base <- c(base, "Study duration (T)" = .fmt_num(duration))
  if (k != 1) base <- c(base, "Allocation ratio" = paste0("1:", .fmt_num(k)))
  formula <- if (unit == "subjects") {
    c("n1 = {z_a sqrt((1 + k) f(lbar)) + z_b sqrt(k f(l1) + f(l2))}^2 / (k (l1 - l2)^2)",
      if (is.null(duration)) "f(l) = l^2 (open follow-up)" else "f(l) = l^3 T / (l T - 1 + exp(-l T))")
  } else "T1 = [z_a sqrt((1 + 1/k) lbar) + z_b sqrt(l1 + l2/k)]^2 / (l1 - l2)^2"
  common <- list(fun = "ss_two_rates", args = args, family = "two_rates",
                 title = "Comparison of two incidence rates", approach = "power",
                 groups = labels, unit = u, alpha = alpha, sides = sides, method = unit,
                 method_label = if (unit == "subjects") "Lachin (1981) as in Lwanga & Lemeshow (1991)" else "Poisson rates, person-time",
                 formula = formula, refs = c("lwanga1991", "lachin1981"))
  if (target == "n") {
    zb <- .z_beta(power)
    V <- .rate2_terms(l1, l2, k, unit, duration)
    n1 <- (za * sqrt(V$V0) + zb * sqrt(V$V1))^2 / (l1 - l2)^2
    x <- do.call(.new_ss, c(common, list(solved_for = "n", n_raw = c(n1, k * n1), rounding = rounding,
      inputs = list(lambda1 = l1, lambda2 = l2, alpha = alpha, power = power, sides = sides, ratio = k, duration = duration),
      params = c(base, "Power" = .fmt_pct(power)), target_power = power,
      steps = .make_steps("lambda-bar" = .fmt_num(V$lbar, 4),
                          "f(lambda-bar)" = if (unit == "subjects") .fmt_num(.f_lambda(V$lbar, duration), 4) else "-",
                          "f(lambda1)" = if (unit == "subjects") .fmt_num(.f_lambda(l1, duration), 4) else "-",
                          "f(lambda2)" = if (unit == "subjects") .fmt_num(.f_lambda(l2, duration), 4) else "-",
                          "n1" = .fmt_num(n1, 6)))))
    x$power <- .rate2_power(x$n_unadjusted[1], l1, l2, k, alpha, sides, unit, duration)
    return(x)
  }
  if (target == "power") {
    return(do.call(.new_ss, c(common, list(solved_for = "power", n = c(n, k * n),
      inputs = list(lambda1 = l1, lambda2 = l2, alpha = alpha, n = n, sides = sides, ratio = k, duration = duration),
      params = base, power = .rate2_power(n, l1, l2, k, alpha, sides, unit, duration)))))
  }
  f <- function(v) .rate2_power(n, l1, v, k, alpha, sides, unit, duration) - power
  interval <- if (direction == "above") c(l1 * (1 + 1e-9), l1 * 1e3) else c(l1 * 1e-6, l1 * (1 - 1e-9))
  l2 <- .root(f, interval)
  if (is.na(l2)) stop("No rate in that direction reaches the target power.", call. = FALSE)
  do.call(.new_ss, c(common, list(solved_for = "effect", n = c(n, k * n),
    inputs = list(lambda1 = l1, lambda2 = l2, alpha = alpha, power = power, n = n, sides = sides, ratio = k, duration = duration),
    params = c(base, "Power" = .fmt_pct(power)), power = power, target_power = power,
    effect = list(label = tolower(paste("rate,", labels[2])), value = l2,
                  display = paste0(.fmt_num(l2, 4), " (rate ratio ", .fmt_num(l2 / l1, 2), ")")))))
}
