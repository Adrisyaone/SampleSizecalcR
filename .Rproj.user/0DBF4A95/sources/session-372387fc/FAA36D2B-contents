# Input helpers: turn what papers report into what the formulas need ----------

#' Standard deviation from a confidence interval or standard error
#'
#' @param lower,upper Confidence limits for a mean (or a difference in means).
#' @param n Sample size (for a mean), or a vector of two group sizes (for a
#'   difference in means).
#' @param conf Confidence level of the interval.
#' @param se Standard error.
#' @return The standard deviation.
#' @references Higgins JPT et al. Cochrane Handbook, section 6.5.2.
#' @examples
#' sd_from_ci(lower = 118, upper = 126, n = 40)
#' sd_from_ci(lower = 1.2, upper = 6.8, n = c(50, 50))
#' sd_from_se(se = 1.5, n = 40)
#' @export
sd_from_ci <- function(lower, upper, n, conf = 0.95) {
  if (upper <= lower) stop("`upper` must be above `lower`.", call. = FALSE)
  df <- if (length(n) == 1) n - 1 else sum(n) - 2
  tq <- if (sum(n) >= 60) stats::qnorm(1 - (1 - conf) / 2) else stats::qt(1 - (1 - conf) / 2, df)
  se <- (upper - lower) / (2 * tq)
  if (length(n) == 1) se * sqrt(n) else se / sqrt(1 / n[1] + 1 / n[2])
}

#' @rdname sd_from_ci
#' @export
sd_from_se <- function(se, n) se * sqrt(n)

#' Standard deviation from the interquartile range or the range
#'
#' Estimators of Wan et al. (2014) for studies that report medians.
#'
#' @param q1,q3 First and third quartiles.
#' @param min,max Minimum and maximum.
#' @param n Sample size.
#' @return The estimated standard deviation.
#' @references
#' Wan X, Wang W, Liu J, Tong T. Estimating the sample mean and standard
#'   deviation from the sample size, median, range and/or interquartile range.
#'   BMC Med Res Methodol. 2014;14:135.
#' @examples
#' sd_from_iqr(q1 = 20, q3 = 35, n = 80)
#' sd_from_range(min = 10, max = 60, n = 80)
#' @export
sd_from_iqr <- function(q1, q3, n) {
  (q3 - q1) / (2 * stats::qnorm((0.75 * n - 0.125) / (n + 0.25)))
}

#' @rdname sd_from_iqr
#' @export
sd_from_range <- function(min, max, n) {
  (max - min) / (2 * stats::qnorm((n - 0.375) / (n + 0.25)))
}

#' Conservative standard deviation from a pilot study
#'
#' The upper one-sided confidence limit of a pilot SD, which protects
#' power against an SD that happened to be small in a small pilot
#' (Browne, 1995).
#'
#' @param sd Pilot standard deviation.
#' @param n Pilot sample size.
#' @param conf Confidence level for the upper limit (Browne used 0.8).
#' @return The upper confidence limit of the SD.
#' @references
#' Browne RH. On the use of a pilot sample for sample size determination.
#'   Stat Med. 1995;14(17):1933-40.
#' @examples
#' pilot_sd(sd = 10, n = 20)
#' @export
pilot_sd <- function(sd, n, conf = 0.80) {
  sd * sqrt((n - 1) / stats::qchisq(1 - conf, n - 1))
}

#' Convert between odds ratios, risks and hazard ratios
#'
#' @param or Odds ratio.
#' @param rr Relative risk.
#' @param p0 Exposure prevalence among controls (for `p_from_or`), or risk
#'   among the unexposed (for `rr_to_or`, `rr_from_props`).
#' @param p1 Exposure prevalence among cases, or risk among the exposed.
#' @param median_treatment,median_control Median times to event.
#' @return The converted quantity.
#' @examples
#' p_from_or(or = 2, p0 = 0.3)
#' or_from_props(p1 = 0.4615, p0 = 0.3)
#' rr_from_props(p1 = 0.2, p0 = 0.1)
#' rr_to_or(rr = 2, p0 = 0.1)
#' hr_from_medians(median_treatment = 18, median_control = 12)
#' @export
p_from_or <- function(or, p0) .or_to_p1(or, p0)

#' @rdname p_from_or
#' @export
or_from_props <- function(p1, p0) .p1_to_or(p1, p0)

#' @rdname p_from_or
#' @export
rr_from_props <- function(p1, p0) p1 / p0

#' @rdname p_from_or
#' @export
rr_to_or <- function(rr, p0) rr * (1 - p0) / (1 - rr * p0)

#' @rdname p_from_or
#' @export
hr_from_medians <- function(median_treatment, median_control) median_control / median_treatment

#' Convert between a standardised effect (Cohen's d) and a raw difference
#'
#' @param d Standardised difference.
#' @param delta Raw difference.
#' @param sd Standard deviation.
#' @return The converted value.
#' @references
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#' @examples
#' d_to_raw(d = 0.5, sd = 12)
#' raw_to_d(delta = 6, sd = 12)
#' @export
d_to_raw <- function(d, sd) d * sd

#' @rdname d_to_raw
#' @export
raw_to_d <- function(delta, sd) delta / sd
