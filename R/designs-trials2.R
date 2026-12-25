# More trial and matched designs: crossover, matched case-control, ----------
# repeated measures and stepped-wedge cluster trials.

#' Sample size or power for a 2x2 crossover trial
#'
#' AB/BA crossover with a continuous outcome, analysed with a t test on the
#' period differences (equivalently, the treatment effect in a crossover
#' ANOVA). Give the within-subject standard deviation as `sd_within`, or the
#' SD of each person's A - B difference as `sd_diff` (= `sqrt(2) * sd_within`),
#' or the between-person `sd` with the within-person correlation `rho`
#' (`sd_within = sd * sqrt(1 - rho)`). Superiority, non-inferiority,
#' equivalence or superiority by a margin. Leave one of `n`, `power` or
#' `delta` (superiority) as `NULL`.
#'
#' @param delta True difference between treatments (A - B).
#' @param sd_within Within-subject standard deviation.
#' @param sd_diff Standard deviation of the A - B difference within a person.
#' @param sd,rho Between-person SD and within-person correlation (instead).
#' @param alpha Significance level; defaults to 0.05 (0.025 for
#'   non-inferiority and superiority by a margin).
#' @param power Target power.
#' @param n Participants per sequence.
#' @param sides 1 or 2; defaults to 2 for superiority and 1 otherwise.
#' @param hypothesis `"superiority"`, `"noninferiority"`, `"equivalence"` or
#'   `"superiority_margin"` (superiority by a margin).
#' @param margin Non-inferiority, equivalence or superiority margin
#'   (positive).
#' @param delta0 Another name for `margin`: Zhong (2009) writes the clinically
#'   acceptable margin as \eqn{\delta_0}{delta0}. Give `margin` or `delta0`,
#'   not both.
#' @param higher_better Is a higher outcome better (non-inferiority and
#'   superiority by a margin)?
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @details The variance of the estimated effect is `sd_within^2 / n` with
#'   `n` per sequence and `2n - 2` degrees of freedom, so the power equals
#'   that of `power.t.test(n = n, delta = delta, sd = sd_within / sqrt(2))`.
#' @section Formula:
#' `r .rd_formula("ss_crossover")`
#' @references
#' Senn S. Cross-over trials in clinical research. 2nd ed. Chichester: Wiley;
#'   2002.
#'
#' Julious SA. Sample sizes for clinical trials with normal data. Stat Med.
#'   2004;23(12):1921-86.
#' @examples
#' ss_crossover(delta = 5, sd_within = 10)
#' ss_crossover(delta = 5, sd = 15, rho = 0.7)
#' ss_crossover(delta = 0, sd_within = 10, hypothesis = "equivalence", margin = 8)
#' @export
ss_crossover <- function(delta = NULL, sd_within = NULL, sd_diff = NULL, sd = NULL, rho = NULL,
                         alpha = NULL, power = 0.80, n = NULL, sides = NULL,
                         hypothesis = c("superiority", "noninferiority", "equivalence", "superiority_margin"),
                         margin = NULL, higher_better = TRUE, rounding = NULL, delta0 = NULL) {
  margin <- .margin_alias(margin, delta0)
  rm(delta0)
  args <- .capture_args(environment())
  hypothesis <- .norm_hypothesis(hypothesis)
  hypothesis <- match.arg(hypothesis)
  given <- c(!is.null(sd_within), !is.null(sd_diff), !is.null(sd))
  if (sum(given) != 1) {
    stop(.with_example("Give one of `sd_within`, `sd_diff`, or `sd` with `rho`.", "ss_crossover"), call. = FALSE)
  }
  if (!is.null(sd_diff)) sw <- .as_pos(sd_diff, "sd_diff") / sqrt(2)
  else if (!is.null(sd)) {
    rho <- .as_num(rho, "rho")
    if (rho <= -1 || rho >= 1) stop("`rho` must lie between -1 and 1.", call. = FALSE)
    sw <- .as_pos(sd, "sd") * sqrt(1 - rho)
  } else sw <- .as_pos(sd_within, "sd_within")
  dd <- .rct_defaults(hypothesis, alpha, sides)
  alpha <- .as_prop(dd$alpha, "alpha")
  sides <- .as_sides(dd$sides)
  args$sides <- sides
  args$alpha <- alpha
  delta <- .as_num(delta, "delta", allow_null = TRUE)
  power <- .as_prop(power, "power", allow_null = TRUE)
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, delta = delta)
  if (hypothesis == "superiority") {
    pw <- function(m, d) .mean_power(m, d, sw / sqrt(2), sw / sqrt(2), 1, alpha, sides, "t", "two")
  } else {
    margin <- .as_pos(margin, "margin")
    if (target == "delta") stop("Solve for n or power with non-inferiority, equivalence or superiority-by-a-margin designs.", call. = FALSE)
    dist_ni <- .margin_dist(hypothesis, delta, margin, higher_better)
    if (hypothesis == "noninferiority" && dist_ni <= 0) stop("The expected difference already crosses the margin.", call. = FALSE)
    if (hypothesis == "superiority_margin" && dist_ni <= 0) .stop_below_margin()
    if (hypothesis == "equivalence" && abs(delta) >= margin) stop("The expected difference is outside the equivalence margin.", call. = FALSE)
    pw <- function(m, d) .ni_eq_power(dist_ni, d, margin, sw / sqrt(m), alpha, hypothesis, df = 2 * m - 2)
  }
  if (target == "n") {
    m <- .root(function(v) pw(v, delta) - power, c(2 + 1e-9, 1e8))
    if (is.na(m)) stop("Could not find a sample size reaching the target power.", call. = FALSE)
    n_raw <- c(m, m)
  } else if (target == "delta") {
    delta <- .root(function(v) pw(n, v) - power, c(1e-9 * sw, 100 * sw))
  }
  params <- c("Difference (A - B)" = if (target == "delta") "to solve" else .fmt_num(delta),
              "Within-subject SD" = .fmt_num(sw, 4),
              .rct_common_params(hypothesis, margin, alpha, sides, power, 1, c("A", "B"), if (target == "delta") "effect" else target))
  x <- .new_ss("ss_crossover", args, family = "crossover",
               title = paste0("2x2 crossover trial (", .hyp_label(hypothesis), ")"), approach = "power",
               solved_for = if (target == "delta") "effect" else target,
               groups = c("Sequence AB", "Sequence BA"), group_word = "per sequence",
               n_raw = if (target == "n") n_raw else NULL, n = if (target != "n") c(n, n) else NULL,
               rounding = rounding,
               inputs = list(delta = delta, sd_within = sw, alpha = alpha, power = power, sides = sides,
                             hypothesis = hypothesis, margin = margin),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "t", method_label = paste0("t test on period differences", if (hypothesis == "equivalence") ", two one-sided tests" else ""),
               formula = "Var(effect) = sd_within^2 / n per sequence; df = 2n - 2",
               refs = c("senn2002", "julious2023"),
               effect = if (target == "delta") list(label = "difference", value = delta, display = .fmt_num(delta, 1)) else NULL,
               notes = "Assumes no carry-over: plan a washout period long enough for the first treatment to wear off.")
  x$power <- if (target == "delta") power else pw(x$n_unadjusted[1], delta)
  x$extra$protocol <- .protocol("t tests", "Means: difference between two dependent means (crossover)",
                                crit = stats::qt(1 - alpha / if (hypothesis == "superiority") sides else 1, 2 * x$n_unadjusted[1] - 2),
                                crit_name = "Critical t", df1 = 2 * x$n_unadjusted[1] - 2)
  x
}

# Dupont (1988): expected values and variances for matched sets.
.dupont <- function(or, p0, r, phi) {
  odds1 <- p0 / (1 - p0) * or
  p1 <- odds1 / (1 + odds1)
  pq <- p1 * (1 - p1) * p0 * (1 - p0)
  pp <- (p1 * p0 + phi * sqrt(pq)) / p1
  pn <- (p0 * (1 - p1) - phi * sqrt(pq)) / (1 - p1)
  if (pp < 0 || pp > 1 || pn < 0 || pn > 1) stop("`phi` is too large for these exposure probabilities.", call. = FALSE)
  m <- seq_len(r)
  tm <- p1 * stats::dbinom(m - 1, r, pp) + (1 - p1) * stats::dbinom(m, r, pn)
  list(e_psi = sum(m * tm * or / (m * or + r - m + 1)), e_one = sum(m * tm / (r + 1)),
       v_psi = sum(m * tm * or * (r - m + 1) / (m * or + r - m + 1)^2),
       v_one = sum(m * tm * (r - m + 1) / (r + 1)^2), p1 = p1)
}

#' Sample size or power for a matched case-control study
#'
#' Dupont's (1988) method for 1:`controls` matching, allowing for the
#' correlation `phi` between the exposure of a case and of its matched
#' controls. Leave `n` or `power` as `NULL`.
#'
#' @param or Odds ratio to detect.
#' @param p0 Probability of exposure among controls.
#' @param controls Number of controls matched to each case.
#' @param phi Correlation of exposure between cases and their matched
#'   controls (0 = matching on unrelated factors; 0.2 is a common default).
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Number of cases (matched sets).
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_matched_casecontrol")`
#' @references
#' Dupont WD. Power calculations for matched case-control studies. Biometrics.
#'   1988;44(4):1157-68.
#' @examples
#' ss_matched_casecontrol(or = 2, p0 = 0.3)
#' ss_matched_casecontrol(or = 2, p0 = 0.3, controls = 3, phi = 0.1)
#' @export
ss_matched_casecontrol <- function(or, p0, controls = 1, phi = 0.2, alpha = 0.05, power = 0.80,
                                   n = NULL, sides = 2, rounding = NULL) {
  args <- .capture_args(environment())
  or <- .as_pos(or, "or")
  if (or == 1) stop("`or` must differ from 1.", call. = FALSE)
  p0 <- .as_prop(p0, "p0")
  r <- .as_pos(controls, "controls")
  if (r != round(r)) stop("`controls` must be a whole number.", call. = FALSE)
  phi <- .as_num(phi, "phi")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power)
  za <- .z_alpha(alpha, sides)
  d <- .dupont(or, p0, r, phi)
  pw <- function(m) stats::pnorm((sqrt(m) * abs(d$e_one - d$e_psi) - za * sqrt(d$v_one)) / sqrt(d$v_psi))
  n_raw <- if (target == "n") (.z_beta(power) * sqrt(d$v_psi) + za * sqrt(d$v_one))^2 / (d$e_one - d$e_psi)^2 else NULL
  params <- c("Odds ratio" = .fmt_num(or), "Exposure among controls" = .fmt_pct(p0),
              "Exposure among cases" = .fmt_pct(d$p1, 1), "Controls per case" = r,
              "Exposure correlation (phi)" = .fmt_num(phi), .alpha_row(alpha, sides))
  if (target == "n") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_matched_casecontrol", args, family = "matched_casecontrol",
               title = paste0("Matched case-control study (1:", r, ")"), approach = "power", solved_for = target,
               groups = "Cases", unit = "cases", n_raw = n_raw, n = if (target != "n") n else NULL,
               rounding = rounding,
               inputs = list(or = or, p0 = p0, controls = r, phi = phi, alpha = alpha, power = power, sides = sides),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "dupont", method_label = "Dupont (1988), conditional logistic regression",
               formula = "n = (z_b sqrt(v_psi) + z_a sqrt(v_1))^2 / (E_1 - E_psi)^2 over matched sets",
               refs = "dupont1988")
  x$power <- pw(x$n_unadjusted[1])
  x$extra$controls <- r * x$n_unadjusted[1]
  x$notes <- c(x$notes, sprintf("Plus %s matched controls (%s in all).", .fmt_int(r * x$n_unadjusted[1]), .fmt_int((r + 1) * x$n_unadjusted[1])))
  x
}

#' Sample size or power with repeated measurements
#'
#' Two-group comparison when each person is measured `baseline` times before
#' and `followup` times after randomisation, with correlation `rho` between
#' any two measurements (Frison and Pocock 1992). The analysis compares the
#' mean of the follow-up measurements (`"posttest"`), the change from the
#' baseline mean (`"change"`), or adjusts for the baseline mean
#' (`"ancova"`, the most efficient). Leave one of `n`, `power` or `delta` as
#' `NULL`.
#'
#' @param delta Difference in mean outcome during follow-up.
#' @param sd Standard deviation of a single measurement.
#' @param baseline Number of measurements before randomisation.
#' @param followup Number of measurements after randomisation.
#' @param rho Correlation between two measurements on the same person.
#' @param analysis `"ancova"`, `"change"` or `"posttest"`.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Size of group 1.
#' @param ratio Allocation ratio n2 / n1.
#' @param method `"t"` or `"z"`.
#' @param labels Group names.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @details With `p` baseline and `r` follow-up measurements the variance of
#'   a single measurement is multiplied by
#'   * posttest: `(1 + (r - 1) rho) / r`
#'   * change: `(1 + (r - 1) rho) / r + (1 + (p - 1) rho) / p - 2 rho`
#'   * ANCOVA: `(1 + (r - 1) rho) / r - p rho^2 / (1 + (p - 1) rho)`
#' @section Formula:
#' `r .rd_formula("ss_repeated_measures")`
#' @references
#' Lachin JM. Introduction to sample size determination and power analysis for
#'   clinical trials. Control Clin Trials. 1981;2(2):93-113.
#'
#' Chow SC, Shao J, Wang H. Sample size calculations in clinical research. 2nd
#'   ed. Boca Raton: Chapman & Hall/CRC; 2008.
#'
#' Frison L, Pocock SJ. Repeated measures in clinical trials: analysis using
#'   mean summary statistics and its implications for design. Stat Med.
#'   1992;11(13):1685-704.
#' @examples
#' ss_repeated_measures(delta = 5, sd = 12, baseline = 1, followup = 3, rho = 0.6)
#' ss_repeated_measures(delta = 5, sd = 12, followup = 3, rho = 0.6, analysis = "posttest")
#' @export
ss_repeated_measures <- function(delta = NULL, sd, baseline = 1, followup = 1, rho = 0.5,
                                 analysis = c("ancova", "change", "posttest"),
                                 alpha = 0.05, power = 0.80, n = NULL, ratio = 1, sides = 2,
                                 method = c("t", "z"), labels = c("Group 1", "Group 2"), rounding = NULL) {
  args <- .capture_args(environment())
  analysis <- match.arg(analysis)
  method <- match.arg(method)
  delta <- .as_num(delta, "delta", allow_null = TRUE)
  sd <- .as_pos(sd, "sd")
  p <- .as_num(baseline, "baseline")
  r <- .as_pos(followup, "followup")
  rho <- .as_num(rho, "rho")
  if (rho < 0 || rho >= 1) stop("`rho` must lie between 0 and 1.", call. = FALSE)
  if (p == 0 && analysis != "posttest") analysis <- "posttest"
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, delta = delta)
  post <- (1 + (r - 1) * rho) / r
  vf <- switch(analysis, posttest = post,
               change = post + (1 + (p - 1) * rho) / p - 2 * rho,
               ancova = post - p * rho^2 / (1 + (p - 1) * rho))
  se <- sd * sqrt(vf)
  if (target == "n") {
    nA <- .mean_n(delta, se, se, k, alpha, sides, power, method, "two")
  } else if (target == "delta") {
    delta <- .mean_effect(n, se, se, k, alpha, sides, power, method, "two")
  }
  params <- c("Difference in means" = if (target == "delta") "to solve" else .fmt_num(delta),
              "SD of one measurement" = .fmt_num(sd),
              "Measurements (baseline / follow-up)" = paste(p, "/", r),
              "Correlation between measurements" = .fmt_num(rho),
              "Analysis" = switch(analysis, ancova = "ANCOVA on the baseline mean", change = "change from baseline", posttest = "mean of follow-up measurements"),
              "Variance factor" = format(round(vf, 4)), .alpha_row(alpha, sides))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  if (k != 1) params <- c(params, "Allocation ratio" = paste0("1:", .fmt_num(k)))
  x <- .new_ss("ss_repeated_measures", args, family = "repeated_measures",
               title = "Two groups with repeated measurements", approach = "power",
               solved_for = if (target == "delta") "effect" else target, groups = labels,
               n_raw = if (target == "n") c(nA, k * nA) else NULL, n = if (target != "n") c(n, k * n) else NULL,
               rounding = rounding,
               inputs = list(delta = delta, sd = sd, baseline = p, followup = r, rho = rho, analysis = analysis,
                             alpha = alpha, power = power, sides = sides, ratio = k),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = method, method_label = paste0(.mean_method_label(method), "; Frison and Pocock (1992) variance factor"),
               formula = "n as for two means with sd_eff = sd sqrt(variance factor)",
               steps = .make_steps("Effective SD" = .fmt_num(se, 4)),
               refs = "frison1992",
               effect = if (target == "delta") list(label = "difference in means", value = delta, display = .fmt_num(delta, 1)) else NULL)
  x$power <- if (target == "delta") power else .mean_power(x$n_unadjusted[1], delta, se, se, k, alpha, sides, method, "two")
  x
}

# Stepped wedge (Hussey and Hughes 2007) ------------------------------------------

.sw_design <- function(steps, per_step, baseline) {
  Tn <- baseline + steps
  X <- matrix(0, steps * per_step, Tn)
  for (s in seq_len(steps)) X[((s - 1) * per_step + 1):(s * per_step), (baseline + s):Tn] <- 1
  X
}

.sw_var <- function(X, sig2, tau2) {
  I <- nrow(X)
  Tn <- ncol(X)
  U <- sum(X)
  W <- sum(colSums(X)^2)
  V <- sum(rowSums(X)^2)
  I * sig2 * (sig2 + Tn * tau2) / ((I * U - W) * sig2 + (U^2 + I * Tn * U - Tn * W - I * V) * tau2)
}

#' Sample size or power for a stepped-wedge cluster randomised trial
#'
#' Hussey and Hughes (2007) design: after `baseline` periods with no cluster
#' treated, a group of `clusters_per_step` clusters crosses over to the
#' intervention at each of `steps` steps, with `cluster_size` people measured
#' in each cluster in each period (a cross-sectional design). Give a
#' continuous outcome (`delta`, `sd`) or a binary one (`p1` control, `p2`
#' intervention).
#'
#' Leave out `clusters_per_step` (or `cluster_size`) to solve for it, give
#' both with `power = NULL` to get the power, or give both with the effect
#' left out to find the smallest detectable effect.
#'
#' @param delta,sd Difference in means and the total standard deviation.
#' @param p1,p2 Proportions with the outcome under control and intervention.
#' @param icc Intracluster correlation coefficient.
#' @param cluster_size People per cluster per period.
#' @param steps Number of steps (groups of clusters switching over).
#' @param clusters_per_step Clusters switching at each step.
#' @param baseline Periods before the first step.
#' @param alpha,power,sides See [ss_two_props()].
#' @param direction For a binary outcome, when solving for `p2`: `"below"`
#'   or `"above"` `p1`.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @details The variance of the treatment effect is
#'   `I s2 (s2 + T t2) / ((I U - W) s2 + (U^2 + I T U - T W - I V) t2)`, with
#'   `I` clusters, `T` periods, `s2` the variance of a cluster-period mean
#'   (`sd^2 (1 - icc) / cluster_size`), `t2 = sd^2 icc`, and `U`, `W`, `V`
#'   sums over the design matrix. For a binary outcome `sd^2 = pbar (1 - pbar)`.
#' @section Formula:
#' `r .rd_formula("ss_stepped_wedge")`
#' @references
#' Hussey MA, Hughes JP. Design and analysis of stepped wedge cluster
#'   randomized trials. Contemp Clin Trials. 2007;28(2):182-91.
#'
#' Hemming K, Taljaard M, McKenzie JE, et al. Reporting of stepped wedge
#'   cluster randomised trials: extension of the CONSORT 2010 statement with
#'   explanation and elaboration. BMJ. 2018;363:k1614.
#' @examples
#' ss_stepped_wedge(delta = 5, sd = 15, icc = 0.05, cluster_size = 20, steps = 4)
#' ss_stepped_wedge(p1 = 0.30, p2 = 0.20, icc = 0.02, cluster_size = 30, steps = 3)
#' ss_stepped_wedge(delta = 5, sd = 15, icc = 0.05, steps = 4, clusters_per_step = 2,
#'                  cluster_size = 20, power = NULL)
#' @export
ss_stepped_wedge <- function(delta = NULL, sd = NULL, p1 = NULL, p2 = NULL, icc,
                             cluster_size = NULL, steps = 4, clusters_per_step = NULL,
                             baseline = 1, alpha = 0.05, power = 0.80, sides = 2,
                             direction = c("below", "above"), rounding = NULL) {
  args <- .capture_args(environment())
  direction <- match.arg(direction)
  binary <- !is.null(p1)
  if (binary) {
    p1 <- .as_prop(p1, "p1")
    p2 <- .as_prop(p2, "p2", allow_null = TRUE)
  } else {
    if (is.null(sd)) .stop_need("sd")
    sd <- .as_pos(sd, "sd")
    delta <- .as_num(delta, "delta", allow_null = TRUE)
  }
  icc <- .as_prop(icc, "icc", closed = TRUE)
  steps <- .as_pos(steps, "steps")
  baseline <- .as_pos(baseline, "baseline")
  m <- .as_pos(cluster_size, "cluster_size", allow_null = TRUE)
  cps <- .as_pos(clusters_per_step, "clusters_per_step", allow_null = TRUE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  za <- .z_alpha(alpha, sides)
  eff_null <- if (binary) is.null(p2) else is.null(delta)
  if (is.null(m) && is.null(cps)) stop(.with_example("Give `cluster_size`, `clusters_per_step` or both."), call. = FALSE)
  target <- if (is.null(cps)) "cps" else if (is.null(m)) "m" else if (is.null(power)) "power" else if (eff_null) "effect"
            else stop("Everything is given: leave out `clusters_per_step`, `cluster_size`, `power` or the effect to solve for it.", call. = FALSE)
  if (target %in% c("cps", "m") && (is.null(power) || eff_null)) stop("To solve for the design, give the effect and `power`.", call. = FALSE)
  Tn <- baseline + steps
  var_tot <- function(e) if (binary) { pb <- (p1 + e) / 2; pb * (1 - pb) } else sd^2
  theta <- function(e) if (binary) p1 - e else e
  pw <- function(cp, mm, e) {
    vt <- var_tot(e)
    v <- .sw_var(.sw_design(steps, cp, baseline), vt * (1 - icc) / mm, vt * icc)
    stats::pnorm(abs(theta(e)) / sqrt(v) - za)
  }
  e <- if (binary) p2 else delta
  if (target == "cps") {
    cps <- .first_n(function(cp) pw(cp, m, e) >= power, lo = 1, hi = 1e5)
  } else if (target == "m") {
    if (pw(cps, 1e7, e) < power) stop("Even very large clusters cannot reach the target power: add clusters or steps.", call. = FALSE)
    m <- .first_n(function(mm) pw(cps, mm, e) >= power, lo = 1)
  } else if (target == "effect") {
    iv <- if (binary) (if (direction == "below") c(1e-6, p1 - 1e-6) else c(p1 + 1e-6, 1 - 1e-6)) else c(1e-9 * sd, 100 * sd)
    e <- .root(function(v) pw(cps, m, v) - power, iv)
    if (is.na(e)) stop("No effect in the search range reaches the target power.", call. = FALSE)
    if (binary) p2 <- e else delta <- e
  }
  I <- steps * cps
  N <- I * Tn * m
  pow_final <- if (target == "effect") power else pw(cps, m, e)
  params <- c(if (binary) c("Proportion, control" = .fmt_pct(p1), "Proportion, intervention" = if (target == "effect") "to solve" else .fmt_pct(p2))
              else c("Difference in means" = if (target == "effect") "to solve" else .fmt_num(delta), "Standard deviation" = .fmt_num(sd)),
              "ICC" = .fmt_num(icc), "Steps" = steps, "Baseline periods" = baseline,
              "Clusters per step" = if (target == "cps") paste(cps, "(solved)") else cps,
              "People per cluster per period" = if (target == "m") paste(m, "(solved)") else m,
              .alpha_row(alpha, sides))
  if (target != "power") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_stepped_wedge", args, family = "stepped_wedge",
               title = "Stepped-wedge cluster randomised trial", approach = "power",
               solved_for = switch(target, cps = "n", m = "n", power = "power", effect = "effect"),
               n_raw = if (target %in% c("cps", "m")) N else NULL, n = if (!target %in% c("cps", "m")) N else NULL,
               rounding = "none",
               inputs = list(delta = delta, sd = sd, p1 = p1, p2 = p2, icc = icc, cluster_size = m, steps = steps,
                             clusters_per_step = cps, baseline = baseline, alpha = alpha, power = power, sides = sides),
               params = params, power = pow_final, target_power = power, alpha = alpha, sides = sides,
               method = "hussey_hughes", method_label = "Hussey and Hughes (2007), cross-sectional design",
               formula = "Var = I s2 (s2 + T t2) / ((I U - W) s2 + (U^2 + I T U - T W - I V) t2)",
               steps = .make_steps("Clusters" = I, "Periods" = Tn,
                                   "SE of the effect" = .fmt_num(sqrt(.sw_var(.sw_design(steps, cps, baseline), var_tot(e) * (1 - icc) / m, var_tot(e) * icc)), 4)),
               refs = c("hussey2007", "hemming2018"),
               effect = if (target == "effect") list(label = if (binary) "proportion, intervention" else "difference in means",
                                                     value = e, display = if (binary) .fmt_pct(e, 1) else .fmt_num(e, 3)) else NULL,
               notes = c(sprintf("%s clusters (%s switching at each of %s steps), %s periods, %s people per cluster per period.",
                                 .fmt_int(I), .fmt_int(cps), steps, Tn, .fmt_int(m)),
                         "Assumes different people are measured in each period; with a closed cohort the result is approximate."))
  x$extra$clusters <- I
  x$extra$clusters_per_step <- cps
  x$extra$cluster_size <- m
  x$extra$periods <- Tn
  x
}
