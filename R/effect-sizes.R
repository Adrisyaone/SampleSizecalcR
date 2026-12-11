# Standardised effect sizes (Cohen 1988), as used by G*Power ------------------

.es_table <- data.frame(
  index = c("d", "h", "r", "q", "f", "f2", "w"),
  test = c("Difference between two means (t tests)",
           "Difference between two proportions (arcsine)",
           "Correlation",
           "Difference between two correlations",
           "Analysis of variance (F tests)",
           "Multiple regression (F tests)",
           "Chi-square tests"),
  small = c(0.2, 0.2, 0.1, 0.1, 0.1, 0.02, 0.1),
  medium = c(0.5, 0.5, 0.3, 0.3, 0.25, 0.15, 0.3),
  large = c(0.8, 0.8, 0.5, 0.5, 0.4, 0.35, 0.5),
  stringsAsFactors = FALSE
)

#' Cohen's conventional effect sizes
#'
#' The small, medium and large values that Cohen (1988) proposed and G&#42;Power
#' offers for each effect-size index. Use them only when nothing better is
#' known: a value taken from previous studies or the smallest difference that
#' matters clinically is always preferable.
#'
#' @param index One of `"d"`, `"h"`, `"r"`, `"q"`, `"f"`, `"f2"`, `"w"`, or
#'   `NULL` for the whole table.
#' @param size `"small"`, `"medium"` or `"large"` (with `index`).
#' @return A data frame (no `size`) or a single number.
#' @references
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#' @examples
#' es_conventions()
#' es_conventions("f", "medium")   # 0.25
#' @export
es_conventions <- function(index = NULL, size = NULL) {
  if (is.null(index)) return(.es_table)
  index <- match.arg(index, .es_table$index)
  row <- .es_table[.es_table$index == index, ]
  if (is.null(size)) return(row)
  size <- match.arg(size, c("small", "medium", "large"))
  row[[size]]
}

# Accept a number or "small" / "medium" / "large" for an effect-size index.
.as_es <- function(x, index, name = index, allow_null = TRUE) {
  if (is.null(x)) {
    if (allow_null) return(NULL)
    .stop_need(name)
  }
  if (is.character(x) && tolower(x) %in% c("small", "medium", "large")) {
    return(es_conventions(index, tolower(x)))
  }
  .as_pos(x, name)
}

#' Compute standardised effect sizes from study quantities
#'
#' Helpers like G&#42;Power's "Determine" panel: turn means, proportions,
#' correlations or variances explained into Cohen's effect-size indices.
#'
#' * `es_d()`: Cohen's d = (mu1 - mu2) / sd.
#' * `es_h()`: Cohen's h = 2 asin(sqrt(p1)) - 2 asin(sqrt(p2)).
#' * `es_f()`: Cohen's f for k group means with a common SD (equal group
#'   sizes): the SD of the means divided by the within-group SD.
#' * `es_f2()`: Cohen's f-squared from R-squared: (R2 - R2_reduced) / (1 - R2).
#' * `es_w()`: Cohen's w from proportions under the null and the alternative
#'   (goodness of fit), or from a table of joint proportions (independence).
#' * `es_q()`: Cohen's q = atanh(r1) - atanh(r2).
#'
#' @param mu1,mu2 Means.
#' @param sd Common standard deviation.
#' @param p1,p2 Proportions.
#' @param means Group means (for `es_f()`).
#' @param r2 R-squared of the full model.
#' @param r2_reduced R-squared without the predictors tested (0 when all are
#'   tested).
#' @param p0,p_alt Cell proportions under the null and the alternative
#'   (vectors summing to 1), for goodness of fit.
#' @param table A matrix of joint proportions under the alternative, for a
#'   test of independence (the null uses the product of its margins).
#' @param r1,r2_cor Correlations (for `es_q()`).
#' @return A number.
#' @references
#' Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed.
#'   Hillsdale: Lawrence Erlbaum; 1988.
#'
#' Faul F, Erdfelder E, Lang AG, Buchner A. G&#42;Power 3: a flexible statistical
#'   power analysis program for the social, behavioral, and biomedical
#'   sciences. Behav Res Methods. 2007;39(2):175-91.
#' @examples
#' es_d(mu1 = 120, mu2 = 115, sd = 12)
#' es_h(p1 = 0.25, p2 = 0.15)
#' es_f(means = c(10, 12, 15), sd = 6)
#' es_f2(r2 = 0.20)
#' es_w(p0 = c(0.25, 0.25, 0.25, 0.25), p_alt = c(0.35, 0.25, 0.25, 0.15))
#' es_w(table = matrix(c(0.30, 0.20, 0.20, 0.30), 2))
#' es_q(r1 = 0.5, r2_cor = 0.3)
#' @name effect-sizes
NULL

#' @rdname effect-sizes
#' @export
es_d <- function(mu1, mu2, sd) {
  (.as_num(mu1, "mu1") - .as_num(mu2, "mu2")) / .as_pos(sd, "sd")
}

#' @rdname effect-sizes
#' @export
es_h <- function(p1, p2) {
  2 * asin(sqrt(.as_prop(p1, "p1", closed = TRUE))) - 2 * asin(sqrt(.as_prop(p2, "p2", closed = TRUE)))
}

#' @rdname effect-sizes
#' @export
es_f <- function(means, sd) {
  if (!is.numeric(means) || length(means) < 2) stop("`means` must hold at least two group means.", call. = FALSE)
  sqrt(mean((means - mean(means))^2)) / .as_pos(sd, "sd")
}

#' @rdname effect-sizes
#' @export
es_f2 <- function(r2, r2_reduced = 0) {
  r2 <- .as_prop(r2, "r2")
  r2_reduced <- .as_prop(r2_reduced, "r2_reduced", closed = TRUE)
  if (r2_reduced >= r2) stop("`r2` must be larger than `r2_reduced`.", call. = FALSE)
  (r2 - r2_reduced) / (1 - r2)
}

#' @rdname effect-sizes
#' @export
es_w <- function(p0 = NULL, p_alt = NULL, table = NULL) {
  if (!is.null(table)) {
    table <- as.matrix(table)
    if (any(table < 0) || abs(sum(table) - 1) > 1e-6) stop("`table` must hold proportions that sum to 1.", call. = FALSE)
    e <- outer(rowSums(table), colSums(table))
    return(sqrt(sum((table - e)^2 / e)))
  }
  if (is.null(p0) || is.null(p_alt) || length(p0) != length(p_alt)) {
    stop("Give `p0` and `p_alt` of the same length, or a `table` of joint proportions.", call. = FALSE)
  }
  if (abs(sum(p0) - 1) > 1e-6 || abs(sum(p_alt) - 1) > 1e-6) stop("`p0` and `p_alt` must each sum to 1.", call. = FALSE)
  sqrt(sum((p_alt - p0)^2 / p0))
}

#' @rdname effect-sizes
#' @export
es_q <- function(r1, r2_cor) {
  r1 <- .as_num(r1, "r1")
  r2_cor <- .as_num(r2_cor, "r2_cor")
  if (abs(r1) >= 1 || abs(r2_cor) >= 1) stop("Correlations must lie strictly between -1 and 1.", call. = FALSE)
  atanh(r1) - atanh(r2_cor)
}
