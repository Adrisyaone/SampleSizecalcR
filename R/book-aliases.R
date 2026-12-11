# Aliases with the argument names used in the Biostatistics with R chapter ----
# They return the sample size as a number, like the chapter's own functions.

.alpha_from <- function(conf) if (conf > 0.5) 1 - conf else conf
.sides_from <- function(s) .as_sides(s)

#' Functions with the book chapter's names
#'
#' Compatibility versions of the custom functions in the sample size
#' chapter of *Biostatistics with R*, with the same argument names, so the
#' book's code runs unchanged. Each returns the sample size (per group
#' where relevant) as a number. For new work prefer the `ss_*` functions,
#' which also report methods, adjustments and text.
#'
#' @param N Population size.
#' @param abs.err,error,abs.error,d,epsilon Precision.
#' @param P,P0,P1,P2 Proportions as in the chapter.
#' @param error_type `"absolute"` or `"relative"`.
#' @param conf.int,conf.level Confidence level (or 1 - alpha for tests).
#' @param sided.test,sided 1 or 2.
#' @param power Power.
#' @param OR,RR Odds ratio, relative risk.
#' @param lambda1,lambda2,k Incidence rates and allocation ratio
#'   (person-time version, as in the chapter).
#' @param sd,sd1,sd2,mean,mu0,mua,mu1,mu2 Means and standard deviations
#'   (z approximation, as in the chapter).
#' @param delta Hazard ratio.
#' @param alpha Significance level.
#' @return A number: the sample size.
#' @name book-aliases
#' @references
#' Lwanga SK, Lemeshow S. Sample size determination in health studies: a
#'   practical manual. Geneva: World Health Organization; 1991.
#'
#' Fleiss JL, Levin B, Paik MC. Statistical methods for rates and
#'   proportions. 3rd ed. Hoboken: Wiley; 2003.
#'
#' Yamane T. Statistics: an introductory analysis. 2nd ed. New York: Harper
#'   and Row; 1967.
#'
#' Freedman LS. Tables of the number of patients required in clinical trials
#'   using the logrank test. Stat Med. 1982;1(2):121-9.
#' @examples
#' yamane(12000, 0.05)
#' sscal_oneprop_precision_based(P = 0.10, error = 0.02, error_type = "absolute")
#' CC_odds_ratio_test(P2 = 0.25, OR = 2.5, sided = 1, conf.level = 0.95, power = 0.9)
#' who_two_incidence(0.18, 0.08, k = 1, sided = 2, conf.level = 0.95, power = 0.8)
#' freedman_nev(delta = 1.5, alpha = 0.05, power = 0.85, sided = 2)
NULL

#' @rdname book-aliases
#' @export
yamane <- function(N, abs.err) unname(ss_yamane(N, abs.err)$n)

#' @rdname book-aliases
#' @export
sscal_oneprop_precision_based <- function(P, error, error_type = "absolute", conf.int = 0.95, N = NULL) {
  rel <- grepl("^rel", tolower(error_type))
  x <- if (rel) ss_prevalence(p = P, rel = error, conf = conf.int, N = N %||% Inf) else ss_prevalence(p = P, d = error, conf = conf.int, N = N %||% Inf)
  unname(x$n)
}

#' @rdname book-aliases
#' @export
sscal_oneprop_power_based <- function(P0, P, sided.test = 2, conf.int = 0.95, power = 0.8) {
  unname(ss_prevalence_test(p0 = P0, pa = P, alpha = .alpha_from(conf.int), power = power, sides = .sides_from(sided.test))$n)
}

#' @rdname book-aliases
#' @export
sscal_twoprop_precision_based <- function(P1, P2, abs.error, conf.int = 0.95, N = NULL) {
  x <- ss_two_props_precision(p1 = P1, p2 = P2, d = abs.error, conf = conf.int)
  n <- unname(x$n[1])
  if (!is.null(N) && is.finite(N)) n <- ss_round(fpc(n, N))
  n
}

#' @rdname book-aliases
#' @export
sscal_twoprop_power_based <- function(P1, P2, sided.test = 2, conf.int = 0.95, power = 0.8) {
  unname(ss_two_props(p1 = P1, p2 = P2, alpha = .alpha_from(conf.int), power = power, sides = .sides_from(sided.test))$n[1])
}

#' @rdname book-aliases
#' @export
CC_odds_ratio <- function(P2, OR, epsilon, conf.level = 0.95) {
  unname(ss_casecontrol_precision(or = OR, p0 = P2, rel = epsilon, conf = conf.level)$n[1])
}

#' @rdname book-aliases
#' @export
CC_odds_ratio_test <- function(P2, OR, sided = 2, conf.level = 0.95, power = 0.8) {
  unname(ss_casecontrol(or = OR, p0 = P2, alpha = .alpha_from(conf.level), power = power, sides = .sides_from(sided))$n[1])
}

#' @rdname book-aliases
#' @export
cohort_RR_SS <- function(P2, RR, epsilon, conf.level = 0.95) {
  unname(ss_cohort_precision(rr = RR, p0 = P2, rel = epsilon, conf = conf.level)$n[1])
}

#' @rdname book-aliases
#' @export
C_relative_risk_test <- function(P2, RR, sided = 2, conf.level = 0.95, power = 0.8) {
  unname(ss_cohort(rr = RR, p0 = P2, alpha = .alpha_from(conf.level), power = power, sides = .sides_from(sided))$n[1])
}

#' @rdname book-aliases
#' @export
who_incidence_rate <- function(epsilon, conf.level = 0.95) unname(ss_rate_precision(rel = epsilon, conf = conf.level)$n)

#' @rdname book-aliases
#' @export
who_two_incidence <- function(lambda1, lambda2, k = 1, sided = 2, conf.level = 0.95, power = 0.8) {
  unname(ss_two_rates(lambda1, lambda2, alpha = .alpha_from(conf.level), power = power, sides = .sides_from(sided),
                      ratio = k, unit = "person-time")$n[1])
}

#' @rdname book-aliases
#' @export
who_mean_absolute <- function(sd, d, conf.level = 0.95) unname(ss_mean_precision(sd = sd, d = d, conf = conf.level)$n)

#' @rdname book-aliases
#' @export
who_mean_relative <- function(mean, sd, epsilon, conf.level = 0.95) unname(ss_mean_precision(sd = sd, rel = epsilon, mean = mean, conf = conf.level)$n)

#' @rdname book-aliases
#' @export
who_mean_test <- function(mu0, mua, sd, sided = 2, conf.level = 0.95, power = 0.8) {
  unname(ss_mean_test(mu0, mua, sd = sd, alpha = .alpha_from(conf.level), power = power, sides = .sides_from(sided), method = "z")$n)
}

#' @rdname book-aliases
#' @export
who_two_mean_absolute <- function(sd1, sd2, d, conf.level = 0.95) unname(ss_two_means_precision(sd = sd1, sd2 = sd2, d = d, conf = conf.level)$n[1])

#' @rdname book-aliases
#' @export
who_two_mean_test <- function(mu1, mu2, sd1, sd2, sided = 2, conf.level = 0.95, power = 0.8) {
  unname(ss_two_means(mu1 = mu1, mu2 = mu2, sd = sd1, sd2 = sd2, alpha = .alpha_from(conf.level), power = power,
                      sides = .sides_from(sided), method = "z")$n[1])
}

#' @rdname book-aliases
#' @export
freedman_nev <- function(delta, alpha = 0.05, power = 0.8, sided = 2) {
  unname(ss_survival(hr = delta, alpha = alpha, power = power, sides = .sides_from(sided), method = "freedman")$n)
}
