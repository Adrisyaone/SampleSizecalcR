# Lot quality assurance sampling -------------------------------------------

#' LQAS: accept a prevalence as not exceeding a value
#'
#' Smallest sample such that, if at most `d_star` sampled individuals have
#' the characteristic, the population prevalence can be accepted as not
#' exceeding `p` with the stated confidence (WHO manual, Example 18).
#'
#' @param p Prevalence threshold.
#' @param d_star Maximum number of sampled individuals with the characteristic.
#' @param conf Confidence level.
#' @param N Population size (`Inf` uses the binomial distribution).
#' @param method `"hypergeometric"` (finite N) or `"binomial"`.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_lqas")`
#' @references
#' Lemeshow S, Taber S. Lot quality assurance sampling: single- and
#'   double-sampling plans. World Health Stat Q. 1991;44(3):115-32.
#' @examples
#' # WHO Example 18: 61 children
#' ss_lqas(p = 0.10, d_star = 2, N = 2500)
#' @export
ss_lqas <- function(p, d_star = 0, conf = 0.95, N = Inf,
                    method = c("hypergeometric", "binomial"), rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  p <- .as_prop(p, "p")
  conf <- .as_prop(conf, "conf")
  if (!is.finite(N)) method <- "binomial"
  args$method <- method
  if (d_star < 0 || d_star != round(d_star)) stop("`d_star` must be a whole number >= 0.", call. = FALSE)
  a <- 1 - conf
  if (method == "hypergeometric") {
    D <- round(p * N)
    f <- function(n) n <= N && stats::phyper(d_star, D, N - D, n) <= a
  } else {
    f <- function(n) stats::pbinom(d_star, n, p) <= a
  }
  n <- .first_n(f, lo = d_star + 1, monotone = FALSE)
  prob <- if (method == "hypergeometric") stats::phyper(d_star, round(p * N), N - round(p * N), n) else stats::pbinom(d_star, n, p)
  .new_ss("ss_lqas", args, family = "lqas",
          title = "LQAS: accepting a prevalence as not exceeding a value",
          approach = "precision", solved_for = "n", groups = "Sample",
          n_raw = n, rounding = rounding,
          inputs = list(p = p, d_star = d_star, conf = conf, N = N),
          params = c("Prevalence threshold" = .fmt_pct(p),
                     "Maximum with characteristic (d*)" = d_star,
                     "Confidence level" = .fmt_pct(conf),
                     "Population size" = if (is.finite(N)) .fmt_int(N) else "large"),
          conf = conf, method = method,
          method_label = if (method == "hypergeometric") "Hypergeometric probabilities (Lemeshow & Taber 1991)" else "Binomial probabilities",
          formula = "smallest n with P(X <= d* | n, p) <= 1 - conf",
          steps = .make_steps("P(X <= d*) at this n" = .fmt_num(prob, 4)),
          refs = "lemeshow1991",
          notes = sprintf("Accept the prevalence as at most %s if %d or fewer of the %d have the characteristic.",
                          .fmt_pct(p), d_star, n))
}

#' LQAS decision rule for "rejecting a lot"
#'
#' Sample size n and threshold d* such that a lot with proportion `p0` is
#' rejected with probability at least 1 - alpha and a lot with proportion
#' `pa` is accepted with probability at least `power` (WHO manual,
#' Example 19). The lot is accepted if at most d* sampled individuals have
#' the characteristic.
#'
#' @param p0 Proportion under the null hypothesis (unacceptable level).
#' @param pa Anticipated proportion in a lot that meets the standard.
#' @param alpha,power Error rates.
#' @param method `"normal"` (WHO tables) or `"exact"` binomial search.
#' @inheritParams ss_prevalence
#' @return An `ss` object; `x$extra$d_star` holds the threshold.
#' @section Formula:
#' `r .rd_formula("ss_lqas_rule")`
#' @references
#' Lemeshow S, Taber S. Lot quality assurance sampling: single- and
#'   double-sampling plans. World Health Stat Q. 1991;44(3):115-32.
#' @examples
#' # WHO Example 19: n = 10, d* = 2
#' ss_lqas_rule(p0 = 0.5, pa = 0.1, power = 0.9)
#' ss_lqas_rule(p0 = 0.5, pa = 0.1, power = 0.9, method = "exact")
#' @export
ss_lqas_rule <- function(p0, pa, alpha = 0.05, power = 0.80,
                         method = c("normal", "exact"), rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  args$method <- method
  p0 <- .as_prop(p0, "p0")
  pa <- .as_prop(pa, "pa")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power")
  if (pa >= p0) stop("LQAS rules here accept lots with fewer cases: `pa` must be below `p0`.", call. = FALSE)
  za <- .z_alpha(alpha, 1)
  zb <- .z_beta(power)
  if (method == "normal") {
    n_raw <- (za * sqrt(p0 * (1 - p0)) + zb * sqrt(pa * (1 - pa)))^2 / (p0 - pa)^2
    n <- ss_round(n_raw, rounding)
    d_star <- floor(n * p0 - za * sqrt(n * p0 * (1 - p0)))
  } else {
    n_raw <- NA
    found <- FALSE
    n <- 1
    while (!found && n < 10000) {
      d_ok <- which(stats::pbinom(0:n, n, p0) <= alpha) - 1
      if (length(d_ok)) {
        d <- max(d_ok)
        if (stats::pbinom(d, n, pa) >= power) {
          found <- TRUE
          d_star <- d
          break
        }
      }
      n <- n + 1
    }
    n_raw <- n
  }
  act_alpha <- stats::pbinom(d_star, n, p0)
  rnd_label <- rounding %||% .opt("round", "ceiling")
  act_power <- stats::pbinom(d_star, n, pa)
  x <- .new_ss("ss_lqas_rule", args, family = "lqas_rule",
               title = "LQAS decision rule", approach = "power", solved_for = "n",
               groups = "Sample", n_raw = n, rounding = "none",
               inputs = list(p0 = p0, pa = pa, alpha = alpha, power = power),
               params = c("Unacceptable proportion (p0)" = .fmt_pct(p0),
                          "Proportion in an acceptable lot (pa)" = .fmt_pct(pa),
                          "Alpha" = paste(.fmt_num(alpha), "one-sided"), "Power" = .fmt_pct(power)),
               alpha = alpha, sides = 1, power = act_power, target_power = power,
               method = method,
               method_label = if (method == "normal") "Normal approximation (Lemeshow & Taber 1991)" else "Exact binomial search",
               formula = c("n = (z_a sqrt(p0 q0) + z_b sqrt(pa qa))^2 / (p0 - pa)^2",
                           "d* = floor(n p0 - z_a sqrt(n p0 q0))"),
               steps = .make_steps("n (exact value)" = .fmt_num(n_raw, 6), "Threshold d*" = d_star,
                                   "Exact alpha of the rule" = .fmt_num(act_alpha, 4),
                                   "Exact power of the rule" = .fmt_num(act_power, 4)),
               refs = "lemeshow1991",
               extra = list(d_star = d_star, exact_alpha = act_alpha),
               notes = c(sprintf("Decision rule: accept the lot if %d or fewer of the %d have the characteristic; otherwise reject it.", d_star, n),
                         if (act_alpha > alpha + 1e-9) sprintf("The exact alpha of this rule is %s, above the nominal %s; use method = \"exact\" to keep it at or below %s.", .fmt_pct(act_alpha, 1), .fmt_pct(alpha), .fmt_pct(alpha)) else NULL))
  x$rounding <- rnd_label
  x
}
