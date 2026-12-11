# Bayesian sample size planning -----------------------------------------------------

.effect_info <- function(x) {
  i <- x$inputs
  switch(x$family,
    two_means = list(arg = "delta", null = 0, value = i[["delta"]]),
    rct_continuous = list(arg = "delta", null = 0, value = i[["delta"]]),
    paired_means = list(arg = "delta", null = 0, value = i[["delta"]]),
    mean_test = list(arg = "mua", null = i[["mu0"]], value = i[["mua"]]),
    two_props = list(arg = "p2", null = i[["p1"]], value = i[["p2"]]),
    rct_binary = list(arg = "p_treatment", null = i[["p_control"]], value = i[["p_treatment"]]),
    prop_test1 = list(arg = "pa", null = i[["p0"]], value = i[["pa"]]),
    casecontrol = list(arg = "or", null = 1, value = i[["or"]]),
    cohort = list(arg = "rr", null = 1, value = i[["rr"]]),
    survival = list(arg = "hr", null = 1, value = i[["hr"]]),
    rct_survival = list(arg = "hr", null = 1, value = i[["hr"]]),
    rate_test = list(arg = "lambdaa", null = i[["lambda0"]], value = i[["lambdaa"]]),
    two_rates = list(arg = "lambda2", null = i[["lambda1"]], value = i[["lambda2"]]),
    stop("Assurance is not available for this design.", call. = FALSE))
}

# Grid of prior draws: deterministic quantile grid for one prior,
# stratified sampling for several.
.prior_draws <- function(prior, eff_arg, nsim, seed) {
  if (inherits(prior, "ss_dist")) prior <- stats::setNames(list(prior), eff_arg)
  if (!is.list(prior) || !all(vapply(prior, inherits, logical(1), "ss_dist"))) stop("`prior` must be a distribution (dist_normal() etc.) or a named list of them.", call. = FALSE)
  if (length(prior) == 1) {
    p <- (seq_len(nsim) - 0.5) / nsim
    return(stats::setNames(data.frame(prior[[1]]$q(p)), names(prior)))
  }
  .lhs(prior, nsim, seed)
}

# probability of success at reference-group size n for one set of values
.success_prob <- function(x, n, vals, info, success, analysis_prior, threshold) {
  eff <- vals[[info$arg]]
  fav <- sign(info$value - info$null)
  if (success == "frequentist") {
    if (sign(eff - info$null) != fav || eff == info$null) return(0)
    o <- tryCatch(.light(suppressWarnings(suppressMessages(.update_any(x, c(vals, list(n = n, power = NULL)), .adjust = FALSE)))), error = function(e) NULL)
    return(if (is.null(o)) NA_real_ else o$power)
  }
  # posterior success, normal approximation on the effect scale
  se <- .effect_se(x, n, vals)
  m0 <- analysis_prior$mean
  s0 <- analysis_prior$sd
  prec <- 1 / s0^2 + 1 / se^2
  zt <- stats::qnorm(threshold)
  theta <- fav * (eff - info$null)
  m0f <- fav * (m0 - 0)
  cut <- se^2 * (zt * sqrt(prec) - m0f / s0^2)
  stats::pnorm((theta - cut) / se)
}

.effect_se <- function(x, n, vals) {
  i <- utils::modifyList(x$inputs, vals)
  k <- i[["ratio"]] %||% 1
  switch(x$family,
    two_means = sqrt(i[["sd"]]^2 / n + (i[["sd2"]] %||% i[["sd"]])^2 / (k * n)),
    rct_continuous = {
      vf <- if (identical(i[["analysis"]], "ancova")) 1 - i[["rho"]]^2 else if (identical(i[["analysis"]], "change")) 2 * (1 - i[["rho"]]) else 1
      sqrt(vf * (i[["sd"]]^2 / n + (i[["sd2"]] %||% i[["sd"]])^2 / (k * n)))
    },
    paired_means = i[["sd_diff"]] / sqrt(n),
    rct_binary = sqrt(i[["p_control"]] * (1 - i[["p_control"]]) / n + i[["p_treatment"]] * (1 - i[["p_treatment"]]) / (k * n)),
    two_props = sqrt(i[["p1"]] * (1 - i[["p1"]]) / n + i[["p2"]] * (1 - i[["p2"]]) / (k * n)),
    stop("Posterior-probability success is available for means and for binary outcomes on the risk difference.", call. = FALSE))
}

#' Bayesian assurance (expected power)
#'
#' The probability that the study succeeds, averaged over a design prior
#' for the effect (and optionally nuisance parameters such as the SD or the
#' control-group rate), instead of power at one assumed effect
#' (O'Hagan & Stevens 2001; O'Hagan, Stevens & Campbell 2005). Draws in the
#' unfavourable direction count as failures.
#'
#' @param x An `ss` object (power-based).
#' @param prior Design prior: a distribution for the effect (e.g.
#'   `dist_normal(5, 2)` for a difference in means), or a named list of
#'   distributions by argument (e.g. `list(delta = ..., sd = ...)`).
#' @param n Size of the reference group (first group, or control arm);
#'   defaults to `x`'s.
#' @param success `"frequentist"` (significant at the design's alpha) or
#'   `"posterior"` (posterior probability of benefit above `threshold`).
#' @param analysis_prior For `"posterior"`: normal analysis prior on the
#'   effect, `list(mean = , sd = )`; defaults to a vague prior.
#' @param threshold Posterior probability required for success.
#' @param nsim Number of prior draws (a quantile grid for one prior).
#' @param seed Random seed for multiple priors.
#' @return An object of class `ss_assurance`.
#' @references
#' O'Hagan A, Stevens JW. Bayesian assessment of sample size for clinical
#'   trials of cost-effectiveness. Med Decis Making. 2001;21(3):219-30.
#'
#' O'Hagan A, Stevens JW, Campbell MJ. Assurance in clinical trial design.
#'   Pharm Stat. 2005;4(3):187-201.
#' @examples
#' x <- ss_rct_continuous(delta = 5, sd = 12)
#' ss_assurance(x, prior = dist_normal(5, 2.5))
#' @export
ss_assurance <- function(x, prior, n = NULL, success = c("frequentist", "posterior"),
                         analysis_prior = NULL, threshold = 0.95, nsim = 2000, seed = 2026) {
  success <- match.arg(success)
  if (!is_ss(x) || x$approach != "power") stop("`x` must be a power-based ss object.", call. = FALSE)
  base <- if (x$family == "cluster") stop("Use the individually randomised design for assurance.", call. = FALSE) else x
  info <- .effect_info(base)
  ref <- x$extra$n_ref %||% 1
  n <- n %||% unname(x$n_unadjusted[ref])
  if (success == "posterior" && is.null(analysis_prior)) analysis_prior <- list(mean = 0, sd = 1e6)
  draws <- .prior_draws(prior, info$arg, nsim, seed)
  probs <- vapply(seq_len(nrow(draws)), function(j) .success_prob(x, n, as.list(draws[j, , drop = FALSE]), info, success, analysis_prior, threshold), numeric(1))
  effs <- draws[[info$arg]]
  fav <- sign(info$value - info$null)
  p_fav <- if (!is.null(effs)) mean(sign(effs - info$null) == fav) else NA_real_
  oc <- NULL
  if (success == "posterior") {
    t1 <- .success_prob(x, n, stats::setNames(list(info$null + 1e-12 * fav), info$arg), info, success, analysis_prior, threshold)
    pw <- .success_prob(x, n, stats::setNames(list(info$value), info$arg), info, success, analysis_prior, threshold)
    oc <- c(type1 = t1, power = pw)
  }
  x$refs <- unique(c(x$refs, "ohagan2005"))
  structure(list(assurance = mean(probs, na.rm = TRUE), n = n, n_total = n * sum(x$n_unadjusted / x$n_unadjusted[ref]),
                 power_at_assumed = if (success == "frequentist") .update_any(x, list(n = n, power = NULL), .adjust = FALSE)$power else oc[["power"]],
                 max_assurance = p_fav, prior = prior, effect = info$arg, success = success,
                 analysis_prior = analysis_prior, threshold = threshold, oc = oc, nsim = nsim, seed = seed,
                 title = x$title, design = x),
            class = "ss_assurance")
}

.prior_label <- function(prior) {
  if (inherits(prior, "ss_dist")) return(prior$label)
  paste(paste0(names(prior), ": ", vapply(prior, function(d) d$label, "")), collapse = "; ")
}

#' @export
print.ss_assurance <- function(x, ...) {
  cat(.rule(paste("Assurance:", x$title)), "\n")
  cat("  Design prior        ", .prior_label(x$prior), "\n", sep = "")
  cat("  Success means       ", if (x$success == "frequentist") paste0("significant at the design's alpha, in the favourable direction") else
        paste0("posterior P(benefit) > ", x$threshold, " (analysis prior N(", .fmt_num(x$analysis_prior$mean), ", ", .fmt_num(x$analysis_prior$sd), "^2))"), "\n", sep = "")
  cat("  n (reference group) ", .fmt_int(x$n), "  (total ", .fmt_int(x$n_total), ")\n", sep = "")
  cat("  Assurance           ", .fmt_pct(x$assurance, 1), "\n", sep = "")
  cat("  Power at the assumed effect ", .fmt_pct(x$power_at_assumed, 1), "\n", sep = "")
  if (!is.na(x$max_assurance)) cat("  Upper limit (prior P(favourable effect)) ", .fmt_pct(x$max_assurance, 1), "\n", sep = "")
  if (!is.null(x$oc)) cat("  Frequentist type I error of this rule ", .fmt_pct(x$oc[["type1"]], 2), "\n", sep = "")
  invisible(x)
}

#' Sample size for a target assurance
#'
#' Finds the smallest n at which the assurance reaches the target. The
#' assurance cannot exceed the prior probability that the effect is in the
#' favourable direction; the function says so if the target is out of reach.
#'
#' @inheritParams ss_assurance
#' @param assurance Target assurance.
#' @param n_max Largest n to search.
#' @return An object of class `ss_bayes_n` with the n, the assurance and
#'   the design evaluated at that n.
#' @references
#' O'Hagan A, Stevens JW, Campbell MJ. Assurance in clinical trial design.
#'   Pharm Stat. 2005;4(3):187-201.
#' @examples
#' x <- ss_rct_continuous(delta = 5, sd = 12)
#' ss_bayes_n(x, prior = dist_normal(5, 2), assurance = 0.7, nsim = 400)
#' @export
ss_bayes_n <- function(x, prior, assurance = 0.80, success = c("frequentist", "posterior"),
                       analysis_prior = NULL, threshold = 0.95, nsim = 1000, seed = 2026, n_max = 1e5) {
  success <- match.arg(success)
  a_at <- function(n) ss_assurance(x, prior, n = n, success = success, analysis_prior = analysis_prior,
                                   threshold = threshold, nsim = nsim, seed = seed)$assurance
  probe <- ss_assurance(x, prior, n = n_max, success = success, analysis_prior = analysis_prior,
                        threshold = threshold, nsim = nsim, seed = seed)
  if (probe$assurance < assurance) {
    stop(sprintf("An assurance of %s is out of reach: even n = %s gives %s, because the prior puts %s on an effect in the favourable direction.",
                 .fmt_pct(assurance), .fmt_int(n_max), .fmt_pct(probe$assurance, 1), .fmt_pct(probe$max_assurance, 1)), call. = FALSE)
  }
  ref <- x$extra$n_ref %||% 1
  n <- .first_n(function(m) a_at(m) >= assurance, lo = max(2, unname(x$n_unadjusted[ref]) / 2), hi = n_max)
  res <- ss_assurance(x, prior, n = n, success = success, analysis_prior = analysis_prior, threshold = threshold, nsim = nsim, seed = seed)
  structure(list(n = n, n_total = res$n_total, assurance = res$assurance, target = assurance, result = res,
                 n_frequentist = unname(x$n_unadjusted[ref]), design = x), class = "ss_bayes_n")
}

#' @export
print.ss_bayes_n <- function(x, ...) {
  cat(.rule(paste("Assurance-based sample size:", x$design$title)), "\n")
  cat("  Design prior        ", .prior_label(x$result$prior), "\n", sep = "")
  cat("  Target assurance    ", .fmt_pct(x$target), "\n", sep = "")
  cat("  Required n          ", .fmt_int(x$n), " in the reference group (total ", .fmt_int(x$n_total), ")\n", sep = "")
  cat("  Assurance achieved  ", .fmt_pct(x$assurance, 1), "\n", sep = "")
  cat("  For comparison      ", .fmt_int(x$n_frequentist), " gives ", .fmt_pct(x$design$target_power %||% x$design$power), " power at the single assumed effect\n", sep = "")
  invisible(x)
}

# Bayesian precision -------------------------------------------------------------------

.hpd_cov_fixed_len <- function(a, b, len) {
  if (len >= 1) return(1)
  f <- function(L) stats::pbeta(L + len, a, b) - stats::pbeta(L, a, b)
  # the fixed-length HPD interval contains the mode, so search near it
  mode <- if (a <= 1 && b > 1) 0 else if (b <= 1 && a > 1) 1 else if (a <= 1 && b <= 1) 0.5 else (a - 1) / (a + b - 2)
  lo <- max(0, mode - len)
  hi <- min(1 - len, mode)
  if (hi - lo < 1e-12) return(f(lo))
  max(f(lo), f(hi), stats::optimize(f, c(lo, hi), maximum = TRUE, tol = 1e-9)$objective)
}

.hpd_len_fixed_cov <- function(a, b, cov) {
  g <- function(t) stats::qbeta(t + cov, a, b) - stats::qbeta(t, a, b)
  stats::optimize(g, c(0, 1 - cov), tol = 1e-7)$objective
}

#' Bayesian sample size for estimating a proportion or a mean
#'
#' Average coverage (ACC), average length (ALC) and worst outcome (WOC)
#' criteria of Joseph, Wolfson and du Berger (1995) for highest posterior
#' density intervals. For a proportion the prior is beta(a, b); for a mean
#' the SD is taken as known and the prior is normal with the weight of
#' `prior_n` observations, so the three criteria coincide.
#'
#' @param type `"proportion"` or `"mean"`.
#' @param len Total length of the interval (e.g. 0.1 for +/- 5 points).
#' @param level Coverage of the interval.
#' @param criterion `"ACC"`, `"ALC"` or `"WOC"`.
#' @param prior For proportions: beta parameters `c(a, b)`.
#' @param sd,prior_n For means: the SD and the prior's weight in observations.
#' @return An object of class `ss_bayes_precision`.
#' @references
#' Joseph L, Wolfson DB, du Berger R. Sample size calculations for binomial
#'   proportions via highest posterior density intervals. J R Stat Soc Ser D.
#'   1995;44(2):143-54.
#' @examples
#' ss_bayes_precision("proportion", len = 0.1, criterion = "ACC", prior = c(1, 1))
#' ss_bayes_precision("mean", len = 4, sd = 10, prior_n = 10)
#' @export
ss_bayes_precision <- function(type = c("proportion", "mean"), len, level = 0.95,
                               criterion = c("ACC", "ALC", "WOC"), prior = c(1, 1),
                               sd = NULL, prior_n = 0) {
  type <- match.arg(type)
  criterion <- match.arg(criterion)
  z <- .z_conf(level)
  if (type == "mean") {
    if (is.null(sd)) stop("Give `sd` for a mean.", call. = FALSE)
    n <- max(1, ceiling(4 * z^2 * sd^2 / len^2 - prior_n - 1e-9))
    return(structure(list(type = type, criterion = "all (known SD)", n = n, len = len, level = level,
                          prior = paste0("normal, weight ", prior_n, " observations"), value = NA), class = "ss_bayes_precision"))
  }
  a <- prior[1]
  b <- prior[2]
  crit_ok <- function(n) {
    xs <- 0:n
    w <- exp(lchoose(n, xs) + lbeta(a + xs, b + n - xs) - lbeta(a, b))
    if (criterion == "ACC") {
      cv <- vapply(xs, function(xx) .hpd_cov_fixed_len(a + xx, b + n - xx, len), numeric(1))
      return(sum(w * cv) >= level)
    }
    if (criterion == "ALC") {
      ln <- vapply(xs, function(xx) .hpd_len_fixed_cov(a + xx, b + n - xx, level), numeric(1))
      return(sum(w * ln) <= len)
    }
    cv <- vapply(xs, function(xx) .hpd_cov_fixed_len(a + xx, b + n - xx, len), numeric(1))
    min(cv) >= level
  }
  ev <- (a * b) / ((a + b) * (a + b + 1))
  start <- max(2, 4 * z^2 * (if (criterion == "WOC") 0.25 else ev) / len^2 - (a + b))
  n <- .first_n(crit_ok, lo = max(2, floor(start * 0.9)))
  structure(list(type = type, criterion = criterion, n = n, len = len, level = level,
                 prior = paste0("beta(", .fmt_num(a), ", ", .fmt_num(b), ")"),
                 n_frequentist = ss_round(z^2 * 0.25 / (len / 2)^2)), class = "ss_bayes_precision")
}

#' @export
print.ss_bayes_precision <- function(x, ...) {
  cat(.rule(paste("Bayesian sample size:", x$type)), "\n")
  cat("  Criterion           ", x$criterion, "\n", sep = "")
  cat("  Interval            ", .fmt_pct(x$level), " HPD interval of total length ", .fmt_num(x$len), "\n", sep = "")
  cat("  Prior               ", x$prior, "\n", sep = "")
  cat("  Required n          ", .fmt_int(x$n), "\n", sep = "")
  if (!is.null(x$n_frequentist)) cat("  Frequentist n (p = 0.5)  ", .fmt_int(x$n_frequentist), "\n", sep = "")
  invisible(x)
}
