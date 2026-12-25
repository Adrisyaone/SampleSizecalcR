# Randomised controlled trials -----------------------------------------------
# Groups are c(intervention, control); `n` is the control arm and
# `ratio` = n_intervention / n_control.

.rct_defaults <- function(hypothesis, alpha, sides) {
  if (is.null(alpha)) alpha <- if (hypothesis %in% c("noninferiority", "superiority_margin")) 0.025 else 0.05
  if (is.null(sides)) sides <- if (hypothesis == "superiority") 2 else 1
  list(alpha = alpha, sides = sides)
}

# "clinical superiority" (Zhong 2009) and similar wordings name superiority by a margin
.norm_hypothesis <- function(h) {
  if (is.character(h) && length(h) == 1 &&
      gsub("[^a-z]", "", tolower(h)) %in% c("clinicalsuperiority", "superioritymargin", "superioritybymargin", "superioritybyamargin")) {
    return("superiority_margin")
  }
  h
}

# How far the expected difference d lies beyond the null boundary of a one-sided margin test:
# non-inferiority tests d > -M and superiority by a margin d > M (signs flip when lower is better).
# Zhong (2009) and others write the margin as delta0; the trial functions take
# `delta0` as another name for `margin` (the result records it as `margin`)
.margin_alias <- function(margin, delta0) {
  if (is.null(delta0)) return(margin)
  if (!is.null(margin) && !isTRUE(all.equal(margin, delta0))) {
    stop("`margin` and `delta0` are two names for the same margin; give one of them.", call. = FALSE)
  }
  delta0
}

.margin_dist <- function(hypothesis, d, M, higher_better) {
  if (hypothesis == "superiority_margin") return(if (higher_better) d - M else -d - M)
  if (higher_better) d + M else M - d
}

.stop_below_margin <- function() {
  stop("The expected difference does not exceed the margin, so superiority by this margin cannot be shown.", call. = FALSE)
}

.adjust_alpha <- function(alpha, how, m) {
  if (m <= 1 || how == "none") return(alpha)
  switch(how, bonferroni = alpha / m, sidak = 1 - (1 - alpha)^(1 / m))
}

.hyp_label <- function(h) switch(h, superiority = "superiority", noninferiority = "non-inferiority", equivalence = "equivalence",
                                 superiority_margin = "superiority by a margin")

# power for NI, superiority by a margin (one-sided, distance dist_ni from the null boundary)
# or equivalence (TOST) on a difference with standard error se
.ni_eq_power <- function(dist_ni, d, M, se, alpha, hypothesis, df = Inf) {
  q <- function(z) if (is.finite(df)) stats::pt(z, df) else stats::pnorm(z)
  crit <- if (is.finite(df)) stats::qt(1 - alpha, df) else stats::qnorm(1 - alpha)
  if (hypothesis != "equivalence") return(q(dist_ni / se - crit))
  max(0, q((M - d) / se - crit) + q((M + d) / se - crit) - 1)
}

.rct_common_params <- function(hypothesis, margin, alpha, sides, power, k, labels, target) {
  p <- c("Hypothesis" = .hyp_label(hypothesis))
  if (hypothesis != "superiority") p <- c(p, "Margin" = .fmt_num(margin))
  p <- c(p, "Alpha" = if (hypothesis == "equivalence") paste(.fmt_num(alpha), "for each one-sided test (TOST)") else paste(.fmt_num(alpha), .ordinal_side(sides)))
  if (target != "power") p <- c(p, "Power" = .fmt_pct(power))
  if (k != 1) p <- c(p, "Allocation" = paste0(.fmt_num(k), ":1 (", tolower(labels[1]), ":", tolower(labels[2]), ")"))
  p
}

#' Sample size or power for a two-arm trial with a binary outcome
#'
#' Superiority, non-inferiority, equivalence or superiority by a margin on
#' the risk difference. Leave one of `n`, `power` or `p_treatment`
#' (superiority only) as `NULL`.
#'
#' @param p_control Anticipated proportion with the outcome in the control arm.
#' @param p_treatment Anticipated proportion in the intervention arm.
#' @param alpha Significance level. Defaults: 0.05 two-sided (superiority),
#'   0.025 one-sided (non-inferiority and superiority by a margin), 0.05 per
#'   one-sided test (equivalence).
#' @param power Target power.
#' @param n Size of the control arm (the intervention arm is `ratio * n`).
#' @param ratio Allocation ratio, intervention : control.
#' @param sides 1 or 2 (superiority).
#' @param hypothesis `"superiority"`, `"noninferiority"`, `"equivalence"` or
#'   `"superiority_margin"` (superiority by a margin, also called clinical
#'   superiority; `"clinical_superiority"` is accepted too).
#' @param margin Non-inferiority, equivalence or superiority margin, as a
#'   risk difference (positive, e.g. 0.10).
#' @param delta0 Another name for `margin`: Zhong (2009) writes the clinically
#'   acceptable margin as \eqn{\delta_0}{delta0}. Give `margin` or `delta0`,
#'   not both.
#' @param higher_better Is a higher proportion better (e.g. cure)? Used for
#'   non-inferiority and superiority by a margin.
#' @param method For superiority: `"fleiss"`, `"fleiss_cc"`, `"kelsey"`,
#'   `"unpooled"` or `"arcsine"`. Non-inferiority, equivalence and
#'   superiority by a margin use unpooled variance.
#' @param dropout Expected proportion lost to follow-up.
#' @param alpha_adjust Multiplicity correction: `"none"`, `"bonferroni"` or
#'   `"sidak"` (Holm reduces to Bonferroni for the first test at the
#'   planning stage).
#' @param comparisons Number of comparisons for `alpha_adjust`.
#' @param labels Names of the intervention and control arms.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @details Superiority by a margin tests whether the intervention is better
#'   than the control by more than `margin`: H0: difference <= M against
#'   H1: difference > M, one-sided (Chow et al. 2008). Non-inferiority tests
#'   H0: difference <= -M. Both use the expected difference
#'   `p_treatment - p_control`, so a trial expected to show a large benefit
#'   needs fewer participants. Zhong (2009) gives worked examples of all four
#'   hypotheses; his formulas use the control arm's variance for both arms
#'   and, for non-inferiority and equivalence, assume no true difference.
#'   Set `p_treatment = p_control` to reproduce that assumption.
#' @section Formula:
#' `r .rd_formula("ss_rct_binary")`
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
#'
#' Blackwelder WC. "Proving the null hypothesis" in clinical trials. Control
#'   Clin Trials. 1982;3(4):345-53.
#'
#' Chow SC, Shao J, Wang H. Sample size calculations in clinical research. 2nd
#'   ed. Boca Raton: Chapman & Hall/CRC; 2008.
#'
#' Julious SA. Sample sizes for clinical trials. 2nd ed. Boca Raton: Chapman &
#'   Hall/CRC; 2023.
#'
#' Zhong B. How to calculate sample size in randomized controlled trial? J
#'   Thorac Dis. 2009;1(1):51-4.
#' @examples
#' ss_rct_binary(p_control = 0.25, p_treatment = 0.15, dropout = 0.10)
#' ss_rct_binary(p_control = 0.80, p_treatment = 0.80, hypothesis = "noninferiority", margin = 0.10)
#' ss_rct_binary(p_control = 0.25, p_treatment = 0.15, n = 200, power = NULL)
#' # superiority by a margin of 10 points (Zhong 2009, example 1)
#' ss_rct_binary(p_control = 0.40, p_treatment = 0.58, hypothesis = "superiority_margin",
#'               margin = 0.10, alpha = 0.05)
#' @export
ss_rct_binary <- function(p_control, p_treatment = NULL, alpha = NULL, power = 0.80,
                          n = NULL, ratio = 1, sides = NULL,
                          hypothesis = c("superiority", "noninferiority", "equivalence", "superiority_margin"),
                          margin = NULL, higher_better = TRUE,
                          method = c("fleiss", "fleiss_cc", "kelsey", "unpooled", "arcsine"),
                          dropout = 0, alpha_adjust = c("none", "bonferroni", "sidak"),
                          comparisons = 1, labels = c("Intervention", "Control"),
                          rounding = NULL, delta0 = NULL) {
  margin <- .margin_alias(margin, delta0)
  rm(delta0)
  args <- .capture_args(environment())
  hypothesis <- .norm_hypothesis(hypothesis)
  hypothesis <- match.arg(hypothesis)
  method <- match.arg(method)
  alpha_adjust <- match.arg(alpha_adjust)
  dd <- .rct_defaults(hypothesis, alpha, sides)
  alpha_nom <- .as_prop(dd$alpha, "alpha")
  sides <- .as_sides(dd$sides)
  alpha <- .adjust_alpha(alpha_nom, alpha_adjust, comparisons)
  pc <- .as_prop(p_control, "p_control")
  pt <- .as_prop(p_treatment, "p_treatment", allow_null = TRUE)
  power <- .as_prop(power, "power", allow_null = TRUE)
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, p_treatment = pt)
  if (hypothesis != "superiority") {
    margin <- .as_prop(margin, "margin")
    if (target == "p_treatment") stop("Solve for n or power with non-inferiority, equivalence or superiority-by-a-margin designs.", call. = FALSE)
    if (method != "unpooled") method <- "unpooled"
  }
  if (hypothesis == "superiority" && !is.null(pt) && pt == pc) stop("`p_treatment` must differ from `p_control` for superiority.", call. = FALSE)
  params <- c("Proportion, control" = .fmt_pct(pc),
              "Proportion, intervention" = if (is.null(pt)) "to solve" else .fmt_pct(pt),
              .rct_common_params(hypothesis, margin, alpha, sides, power, k, labels, target))
  if (alpha_adjust != "none") params <- c(params, "Multiplicity" = paste0(alpha_adjust, " for ", comparisons, " comparisons (nominal alpha ", .fmt_num(alpha_nom), ")"))
  if (hypothesis == "superiority") {
    method_label <- .tp_method_label(method)
    formula <- .tp_formula(method)
    refs <- c(.tp_refs(method), "chow2008")
    if (target == "p_treatment") {
      res <- .tp_solve("effect", NA, pc, 1 / k, alpha, sides, power, n * k, method,
                       rounding = rounding, eff_interval = if (higher_better) c(pc + 1e-7, 1 - 1e-7) else c(1e-7, pc - 1e-7))
      pt <- res$eff
      nvec <- c(k * n, n)
      n_raw <- NULL
      pw <- power
    } else {
      res <- .tp_solve(target, pc, pt, k, alpha, sides, power, n, method, rounding = rounding)
      n_raw <- if (!is.null(res$n_raw)) rev(res$n_raw) else NULL
      nvec <- if (!is.null(res$n)) rev(res$n) else NULL
      pw <- res$power
    }
  } else {
    d <- pt - pc
    dist_ni <- .margin_dist(hypothesis, d, margin, higher_better)
    if (hypothesis == "noninferiority" && dist_ni <= 0) stop("The expected difference already crosses the margin; non-inferiority cannot be shown.", call. = FALSE)
    if (hypothesis == "superiority_margin" && dist_ni <= 0) .stop_below_margin()
    if (hypothesis == "equivalence" && abs(d) >= margin) stop("The expected difference is outside the equivalence margin.", call. = FALSE)
    se_fun <- function(nc) sqrt(pc * (1 - pc) / nc + pt * (1 - pt) / (k * nc))
    pfun <- function(nc) .ni_eq_power(dist_ni, d, margin, se_fun(nc), alpha, hypothesis)
    method_label <- "Unpooled-variance normal approximation for the risk difference (Blackwelder 1982)"
    formula <- switch(hypothesis,
      noninferiority = "n_c = (z_(1-a) + z_(1-b))^2 (pc qc + pt qt / k) / (d + M)^2",
      superiority_margin = "n_c = (z_(1-a) + z_(1-b))^2 (pc qc + pt qt / k) / (d - M)^2",
      "TOST: power = Phi((M - d)/se - z) + Phi((M + d)/se - z) - 1")
    refs <- c("blackwelder1982", "chow2008")
    if (target == "n") {
      nc <- if (hypothesis != "equivalence") (.z_alpha(alpha, 1) + .z_beta(power))^2 * (pc * (1 - pc) + pt * (1 - pt) / k) / dist_ni^2
            else .root(function(v) pfun(v) - power, c(2, 1e8))
      n_raw <- c(k * nc, nc)
      nr <- ss_round(n_raw, rounding)
      pw <- .ni_eq_power(dist_ni, d, margin, sqrt(pc * (1 - pc) / nr[2] + pt * (1 - pt) / nr[1]), alpha, hypothesis)
      nvec <- NULL
    } else {
      pw <- pfun(n)
      nvec <- c(k * n, n)
      n_raw <- NULL
    }
  }
  if (target == "n" && hypothesis == "superiority") {
    nr <- ss_round(n_raw, rounding)
    pw <- .tp_power(nr[2], pc, pt, nr[1] / nr[2], alpha, sides, method)
  }
  x <- .new_ss("ss_rct_binary", args, family = "rct_binary",
               title = paste0("Parallel-group RCT, binary outcome (", .hyp_label(hypothesis), ")"),
               approach = "power", solved_for = if (target == "p_treatment") "effect" else target,
               groups = labels, group_word = "per arm", n_raw = n_raw, n = nvec, rounding = rounding,
               inputs = list(p_control = pc, p_treatment = pt, alpha = alpha, alpha_nominal = alpha_nom,
                             power = power, sides = sides, ratio = k, hypothesis = hypothesis,
                             margin = margin, higher_better = higher_better, dropout = dropout),
               params = params, power = pw, target_power = power, alpha = alpha, sides = sides,
               method = method, method_label = method_label, formula = formula,
               steps = .make_steps("Difference (intervention - control)" = if (is.null(pt)) "-" else .fmt_num(pt - pc, 4),
                                   "Alpha used" = .fmt_num(alpha, 4)),
               refs = refs, extra = list(n_ref = 2, named_groups = k != 1, hypothesis = hypothesis),
               effect = if (target == "p_treatment") list(label = "proportion, intervention", value = pt,
                                                          display = paste0(.fmt_pct(pt, 1), " (difference ", .fmt_num(100 * (pt - pc), 1), " points)")) else NULL)
  .auto_adjust(x, dropout = if (dropout > 0) dropout else NULL)
}

#' Sample size or power for a two-arm trial with a continuous outcome
#'
#' Superiority, non-inferiority, equivalence or superiority by a margin on
#' the difference in means, with optional baseline adjustment (ANCOVA) or
#' change scores.
#'
#' @param delta Expected difference in means, intervention - control
#'   (\eqn{\delta}{delta} in Zhong 2009).
#' @param sd Standard deviation of the outcome (control arm; both arms
#'   unless `sd2` is given).
#' @param sd2 Standard deviation in the intervention arm.
#' @param analysis `"posttest"`, `"ancova"` (variance x (1 - rho^2); Borm et
#'   al. 2007) or `"change"` (variance x 2(1 - rho)).
#' @param rho Correlation between baseline and follow-up (for `"ancova"` and
#'   `"change"`).
#' @param margin Non-inferiority, equivalence or superiority margin on the
#'   mean difference (positive).
#' @param higher_better Is a higher mean better? Used for non-inferiority and
#'   superiority by a margin.
#' @param method `"t"` or `"z"`.
#' @inheritParams ss_rct_binary
#' @return An `ss` object.
#' @details Superiority by a margin (clinical superiority) tests H0:
#'   difference <= M against H1: difference > M, one-sided, with one-sided
#'   alpha 0.025 by default (Chow et al. 2008). Zhong (2009) gives worked
#'   examples with one-sided alpha 0.05; with `method = "z"` the results
#'   agree.
#' @section Formula:
#' `r .rd_formula("ss_rct_continuous")`
#' @references
#' Lachin JM. Introduction to sample size determination and power analysis for
#'   clinical trials. Control Clin Trials. 1981;2(2):93-113.
#'
#' Chow SC, Shao J, Wang H. Sample size calculations in clinical research. 2nd
#'   ed. Boca Raton: Chapman & Hall/CRC; 2008.
#'
#' Borm GF, Fransen J, Lemmens WA. A simple sample size formula for analysis
#'   of covariance in randomized clinical trials. J Clin Epidemiol.
#'   2007;60(12):1234-8.
#'
#' Julious SA. Sample sizes for clinical trials with normal data. Stat Med.
#'   2004;23(12):1921-86.
#'
#' Zhong B. How to calculate sample size in randomized controlled trial? J
#'   Thorac Dis. 2009;1(1):51-4.
#' @examples
#' ss_rct_continuous(delta = 5, sd = 12)
#' ss_rct_continuous(delta = 5, sd = 12, analysis = "ancova", rho = 0.5)
#' ss_rct_continuous(delta = 0, sd = 10, hypothesis = "equivalence", margin = 5)
#' # better than control by more than 3 units
#' ss_rct_continuous(delta = 4, sd = 6, hypothesis = "superiority_margin", margin = 3)
#' @export
ss_rct_continuous <- function(delta = NULL, sd, sd2 = NULL, alpha = NULL, power = 0.80,
                              n = NULL, ratio = 1, sides = NULL,
                              hypothesis = c("superiority", "noninferiority", "equivalence", "superiority_margin"),
                              margin = NULL, higher_better = TRUE,
                              analysis = c("posttest", "ancova", "change"), rho = NULL,
                              method = c("t", "z"), dropout = 0,
                              alpha_adjust = c("none", "bonferroni", "sidak"),
                              comparisons = 1, labels = c("Intervention", "Control"),
                              rounding = NULL, delta0 = NULL) {
  margin <- .margin_alias(margin, delta0)
  rm(delta0)
  args <- .capture_args(environment())
  hypothesis <- .norm_hypothesis(hypothesis)
  hypothesis <- match.arg(hypothesis)
  analysis <- match.arg(analysis)
  method <- match.arg(method)
  alpha_adjust <- match.arg(alpha_adjust)
  dd <- .rct_defaults(hypothesis, alpha, sides)
  alpha_nom <- .as_prop(dd$alpha, "alpha")
  sides <- .as_sides(dd$sides)
  alpha <- .adjust_alpha(alpha_nom, alpha_adjust, comparisons)
  sd <- .as_pos(sd, "sd")
  sd2 <- if (is.null(sd2)) sd else .as_pos(sd2, "sd2")
  delta <- .as_num(delta, "delta", allow_null = TRUE)
  power <- .as_prop(power, "power", allow_null = TRUE)
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power, delta = delta)
  vf <- 1
  if (analysis != "posttest") {
    if (is.null(rho) || rho <= -1 || rho >= 1) stop("`rho` (between -1 and 1) is needed for ", analysis, ".", call. = FALSE)
    vf <- if (analysis == "ancova") 1 - rho^2 else 2 * (1 - rho)
  }
  sdc <- sd * sqrt(vf)
  sdt <- sd2 * sqrt(vf)
  params <- c("Difference in means" = if (is.null(delta)) "to solve" else .fmt_num(delta),
              "Standard deviation" = if (sd == sd2) .fmt_num(sd) else paste(.fmt_num(sd2), "/", .fmt_num(sd)),
              .rct_common_params(hypothesis, margin, alpha, sides, power, k, labels, target))
  if (analysis != "posttest") params <- c(params, "Analysis" = paste0(if (analysis == "ancova") "ANCOVA" else "change scores", ", baseline correlation ", .fmt_num(rho)))
  if (alpha_adjust != "none") params <- c(params, "Multiplicity" = paste0(alpha_adjust, " for ", comparisons, " comparisons (nominal alpha ", .fmt_num(alpha_nom), ")"))
  refs <- c(if (analysis == "ancova") "borm2007", if (hypothesis == "superiority") "lachin1981" else "julious2004", "chow2008")
  if (hypothesis == "superiority") {
    pw_fun <- function(nc, dl) .mean_power(nc, dl, sdc, sdt, k, alpha, sides, method, "two")
    formula <- "n_c = (z_a + z_b)^2 (sd_c^2 + sd_t^2 / k) / delta^2 (z); t: iterate"
  } else {
    if (is.null(margin)) stop("`margin` is needed.", call. = FALSE)
    margin <- .as_pos(margin, "margin")
    if (target == "delta") stop("Solve for n or power with non-inferiority, equivalence or superiority-by-a-margin designs.", call. = FALSE)
    dist_ni <- .margin_dist(hypothesis, delta, margin, higher_better)
    if (hypothesis == "noninferiority" && dist_ni <= 0) stop("The expected difference already crosses the margin.", call. = FALSE)
    if (hypothesis == "superiority_margin" && dist_ni <= 0) .stop_below_margin()
    if (hypothesis == "equivalence" && abs(delta) >= margin) stop("The expected difference is outside the equivalence margin.", call. = FALSE)
    pw_fun <- function(nc, dl) {
      se <- sqrt(sdc^2 / nc + sdt^2 / (k * nc))
      df <- if (method == "t") nc * (1 + k) - 2 else Inf
      .ni_eq_power(dist_ni, delta, margin, se, alpha, hypothesis, df)
    }
    formula <- switch(hypothesis,
      noninferiority = "n_c = (z_(1-a) + z_(1-b))^2 (sd_c^2 + sd_t^2 / k) / (delta + M)^2",
      superiority_margin = "n_c = (z_(1-a) + z_(1-b))^2 (sd_c^2 + sd_t^2 / k) / (delta - M)^2",
      "TOST power = P((M - d)/se - t) + P((M + d)/se - t) - 1")
  }
  method_label <- paste0(.mean_method_label(method), if (hypothesis == "equivalence") ", two one-sided tests" else "")
  if (target == "n") {
    nc <- .root(function(v) pw_fun(v, delta) - power, c(2 + 1e-9, 1e8))
    if (is.na(nc)) stop("Could not find a sample size reaching the target power.", call. = FALSE)
    if (method == "z" && hypothesis == "superiority") nc <- (.z_alpha(alpha, sides) + .z_beta(power))^2 * (sdc^2 + sdt^2 / k) / delta^2
    n_raw <- c(k * nc, nc)
    nr <- ss_round(n_raw, rounding)
    pw <- pw_fun(nr[2], delta)
    nvec <- NULL
  } else if (target == "power") {
    n_raw <- NULL
    nvec <- c(k * n, n)
    pw <- pw_fun(n, delta)
  } else {
    dl <- .root(function(v) pw_fun(n, v) - power, c(1e-9 * sd, 100 * sd))
    if (!higher_better) dl <- -dl
    delta <- dl
    n_raw <- NULL
    nvec <- c(k * n, n)
    pw <- power
  }
  x <- .new_ss("ss_rct_continuous", args, family = "rct_continuous",
               title = paste0("Parallel-group RCT, continuous outcome (", .hyp_label(hypothesis), ")"),
               approach = "power", solved_for = if (target == "delta") "effect" else target,
               groups = labels, group_word = "per arm", n_raw = n_raw, n = nvec, rounding = rounding,
               inputs = list(delta = delta, sd = sd, sd2 = sd2, alpha = alpha, alpha_nominal = alpha_nom,
                             power = power, sides = sides, ratio = k, hypothesis = hypothesis, margin = margin,
                             analysis = analysis, rho = rho, dropout = dropout, higher_better = higher_better),
               params = params, power = pw, target_power = power, alpha = alpha, sides = sides,
               method = method, method_label = method_label, formula = formula,
               steps = .make_steps("Effective SD" = .fmt_num(sdc, 4), "Alpha used" = .fmt_num(alpha, 4)),
               refs = refs, extra = list(n_ref = 2, named_groups = k != 1, hypothesis = hypothesis),
               effect = if (target == "delta") list(label = "difference in means", value = delta,
                                                    display = paste0(.fmt_num(delta, 2), " (", .fmt_num(abs(delta) / sd, 1), " SD)")) else NULL)
  .auto_adjust(x, dropout = if (dropout > 0) dropout else NULL)
}

#' Sample size or power for a two-arm trial with a time-to-event outcome
#'
#' Events from Schoenfeld (1983) or Freedman (1982), converted to patients
#' with the probability of the event: given directly (`p_event`) or from
#' exponential survival with uniform accrual (`median_control`, `accrual`,
#' `follow_up`).
#'
#' @param hr Hazard ratio, intervention vs control.
#' @param median_control,median_treatment Median survival times (any time
#'   unit); with exponential survival hr = median_control / median_treatment.
#' @param margin Non-inferiority margin on the hazard ratio (> 1).
#' @param hypothesis `"superiority"` or `"noninferiority"`.
#' @param alpha Significance level. Defaults: 0.05 two-sided (superiority),
#'   0.025 one-sided (non-inferiority).
#' @param method `"schoenfeld"` or `"freedman"` (superiority only).
#' @param p_event Probability of the event: one value, or two
#'   (intervention, control).
#' @param accrual,follow_up Accrual period and additional follow-up after
#'   accrual ends, in the same time unit as the medians.
#' @inheritParams ss_rct_binary
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_rct_survival")`
#' @references
#' Schoenfeld DA. Sample-size formula for the proportional-hazards regression
#'   model. Biometrics. 1983;39(2):499-503.
#'
#' Freedman LS. Tables of the number of patients required in clinical trials
#'   using the logrank test. Stat Med. 1982;1(2):121-9.
#'
#' Lachin JM, Foulkes MA. Evaluation of sample size and power for analyses of
#'   survival with allowance for nonuniform patient entry, losses to
#'   follow-up, noncompliance, and stratification. Biometrics.
#'   1986;42(3):507-19.
#' @examples
#' ss_rct_survival(hr = 0.7, p_event = 0.5)
#' ss_rct_survival(median_control = 12, median_treatment = 18,
#'                 accrual = 24, follow_up = 12)
#' @export
ss_rct_survival <- function(hr = NULL, median_control = NULL, median_treatment = NULL,
                            alpha = NULL, power = 0.80, n = NULL, ratio = 1, sides = NULL,
                            hypothesis = c("superiority", "noninferiority"), margin = NULL,
                            method = c("schoenfeld", "freedman"), p_event = NULL,
                            accrual = NULL, follow_up = NULL, dropout = 0,
                            alpha_adjust = c("none", "bonferroni", "sidak"), comparisons = 1,
                            labels = c("Intervention", "Control"), rounding = NULL) {
  args <- .capture_args(environment())
  hypothesis <- match.arg(hypothesis)
  method <- match.arg(method)
  alpha_adjust <- match.arg(alpha_adjust)
  if (hypothesis == "noninferiority" && method == "freedman") method <- "schoenfeld"
  dd <- .rct_defaults(hypothesis, alpha, sides)
  alpha_nom <- .as_prop(dd$alpha, "alpha")
  sides <- .as_sides(dd$sides)
  alpha <- .adjust_alpha(alpha_nom, alpha_adjust, comparisons)
  power <- .as_prop(power, "power", allow_null = TRUE)
  k <- .as_pos(ratio, "ratio")
  n <- .as_n(n)
  if (is.null(hr) && !is.null(median_control) && !is.null(median_treatment)) hr <- median_control / median_treatment
  if (!is.null(hr) && !is.null(median_control) && is.null(median_treatment)) median_treatment <- median_control / hr
  hr <- .as_pos(hr, "hr", allow_null = TRUE)
  target <- .solve_target(n = n, power = power, hr = hr)
  M <- 1
  if (hypothesis == "noninferiority") {
    M <- .as_pos(margin, "margin")
    if (M <= 1) stop("The non-inferiority margin on the hazard ratio must be above 1.", call. = FALSE)
    if (!is.null(hr) && hr >= M) stop("The expected hazard ratio is at or above the margin.", call. = FALSE)
  }
  # event probabilities (intervention, control)
  pe <- NULL
  if (!is.null(p_event)) {
    pe <- if (length(p_event) == 1) c(p_event, p_event) else p_event
    pe <- c(.as_prop(pe[1], "p_event"), .as_prop(pe[2], "p_event"))
  } else if (!is.null(median_control) && !is.null(follow_up) && !is.null(hr)) {
    lc <- log(2) / median_control
    pe <- c(.p_event_exp(lc * hr, accrual, follow_up), .p_event_exp(lc, accrual, follow_up))
  }
  events_fun <- function(h, pw) .surv_events(h, k, alpha, sides, pw, method, M)
  power_fun <- function(D, h) .surv_power(D, h, k, alpha, sides, method, M)
  params <- c("Hazard ratio" = if (is.null(hr)) "to solve" else .fmt_num(hr))
  if (!is.null(median_control)) params <- c(params, "Median survival (control / intervention)" = paste(.fmt_num(median_control), "/", .fmt_num(median_treatment %||% NA)))
  if (!is.null(accrual) || !is.null(follow_up)) params <- c(params, "Accrual / further follow-up" = paste(.fmt_num(accrual %||% 0), "/", .fmt_num(follow_up %||% 0)))
  if (!is.null(pe)) params <- c(params, "Probability of the event" = paste0(.fmt_pct(pe[1], 1), " / ", .fmt_pct(pe[2], 1), " (intervention / control)"))
  params <- c(params, .rct_common_params(hypothesis, if (hypothesis == "noninferiority") M else NULL, alpha, sides, power, k, labels, target))
  common <- list(fun = "ss_rct_survival", args = args, family = "rct_survival",
                 title = paste0("Parallel-group RCT, time-to-event outcome (", .hyp_label(hypothesis), ")"),
                 approach = "power", group_word = "per arm", alpha = alpha, sides = sides, method = method,
                 method_label = if (method == "schoenfeld") "Schoenfeld (1983) events formula" else "Freedman (1982) events formula",
                 formula = c(if (method == "schoenfeld") "D = (z_a + z_b)^2 (1 + k)^2 / (k (ln HR - ln M)^2)" else "D = (z_a + z_b)^2 (1 + k HR)^2 / (k (1 - HR)^2)",
                             "n_c = D / (p_c + k p_t)",
                             if (is.null(p_event) && !is.null(pe)) "p = 1 - [exp(-l f) - exp(-l (a + f))] / (l a), exponential survival, uniform accrual"),
                 refs = c(if (method == "schoenfeld") "schoenfeld1983" else "freedman1982", if (!is.null(accrual)) "lachin1986"))
  inputs <- list(hr = hr, alpha = alpha, alpha_nominal = alpha_nom, power = power, sides = sides, ratio = k,
                 p_event = pe, hypothesis = hypothesis, margin = if (hypothesis == "noninferiority") M else NULL,
                 median_control = median_control, median_treatment = median_treatment,
                 accrual = accrual, follow_up = follow_up, dropout = dropout)
  if (target == "n") {
    D <- events_fun(hr, power)
    if (is.null(pe)) {
      x <- do.call(.new_ss, c(common, list(solved_for = "n", groups = "Events", unit = "events", n_raw = D,
        rounding = rounding, inputs = inputs, params = params, target_power = power,
        steps = .make_steps("Events D" = .fmt_num(D, 6)),
        notes = "Give `p_event`, or `median_control` with `follow_up`, to convert events into patients.",
        extra = list(events = ss_round(D, rounding), hypothesis = hypothesis))))
      x$power <- power_fun(x$n_unadjusted, hr)
      return(x)
    }
    nc <- D / (pe[2] + k * pe[1])
    x <- do.call(.new_ss, c(common, list(solved_for = "n", groups = labels, n_raw = c(k * nc, nc), rounding = rounding,
      inputs = inputs, params = params, target_power = power,
      steps = .make_steps("Events D" = .fmt_num(D, 6), "n (control)" = .fmt_num(nc, 6)),
      extra = list(n_ref = 2, events = ss_round(D, rounding), named_groups = k != 1, hypothesis = hypothesis))))
    x$power <- power_fun(sum(x$n_unadjusted * pe), hr)
    return(.auto_adjust(x, dropout = if (dropout > 0) dropout else NULL))
  }
  if (is.null(pe)) stop("Solving for power or the hazard ratio needs the event probability.", call. = FALSE)
  D <- n * (pe[2] + k * pe[1])
  if (target == "power") {
    return(do.call(.new_ss, c(common, list(solved_for = "power", groups = labels, n = c(k * n, n),
      inputs = inputs, params = params, power = power_fun(D, hr),
      extra = list(n_ref = 2, events = D, hypothesis = hypothesis)))))
  }
  h <- .root(function(v) power_fun(D, v) - power, c(1e-4, 1 - 1e-9))
  inputs[["hr"]] <- h
  do.call(.new_ss, c(common, list(solved_for = "effect", groups = labels, n = c(k * n, n),
    inputs = inputs, params = params, power = power, target_power = power,
    effect = list(label = "hazard ratio", value = h, display = .fmt_num(h, 2)),
    extra = list(n_ref = 2, events = D, hypothesis = hypothesis))))
}

#' Cluster randomised trial
#'
#' Inflates an individually randomised design by the design effect
#' 1 + ((cv^2 + 1) m - 1) ICC and returns the number of clusters per arm.
#' With `clusters` fixed (and no `cluster_size`), finds the cluster size
#' needed (Hemming et al., 2011); with both fixed, gives the power.
#'
#' @param x An `ss` object from [ss_rct_binary()], [ss_rct_continuous()] or
#'   [ss_two_props()] / [ss_two_means()] that solved for n.
#' @param cluster_size Mean number of participants per cluster (m).
#' @param icc Intracluster correlation coefficient.
#' @param cv Coefficient of variation of cluster size.
#' @param clusters Number of clusters available per arm.
#' @inheritParams ss_prevalence
#' @return An `ss` object; `x$extra$clusters` holds clusters per arm.
#' @section Formula:
#' `r .rd_formula("ss_rct_cluster")`
#' @references
#' Donner A, Birkett N, Buck C. Randomization by cluster: sample size
#'   requirements and analysis. Am J Epidemiol. 1981;114(6):906-14.
#'
#' Eldridge SM, Ashby D, Kerry S. Sample size for cluster randomized trials:
#'   effect of coefficient of variation of cluster size and analysis method.
#'   Int J Epidemiol. 2006;35(5):1292-300.
#'
#' Hemming K, Girling AJ, Sitch AJ, Marsh J, Lilford RJ. Sample size
#'   calculations for cluster randomised controlled trials with a fixed number
#'   of clusters. BMC Med Res Methodol. 2011;11:102.
#' @examples
#' base <- ss_rct_binary(p_control = 0.30, p_treatment = 0.20)
#' ss_rct_cluster(base, cluster_size = 25, icc = 0.02)
#' ss_rct_cluster(base, clusters = 20, icc = 0.02)
#' @export
ss_rct_cluster <- function(x, cluster_size = NULL, icc, cv = 0, clusters = NULL,
                           rounding = NULL) {
  args <- .capture_args(environment())
  if (!is_ss(x)) stop("`x` must be an ss object for an individually randomised design.", call. = FALSE)
  icc <- .as_prop(icc, "icc", closed = TRUE)
  base_n <- x$n_unadjusted
  attr_adj <- Filter(function(a) a$type %in% c("dropout", "nonresponse"), x$adjustments)
  att <- if (length(attr_adj)) 1 - prod(1 - vapply(attr_adj, function(a) a$value, numeric(1))) else 0
  refs <- c(x$refs, "donner1981", "eldridge2006")
  if (!is.null(cluster_size) && !is.null(clusters)) {
    # power with a fixed design
    deff <- deff_cluster(cluster_size, icc, cv)
    n_eff <- clusters * cluster_size * (1 - att) / deff
    ref <- x$extra$n_ref %||% 1
    k <- unname(base_n[setdiff(seq_along(base_n), ref)[1]] / base_n[ref])
    o <- update(x, n = n_eff, power = NULL, .adjust = FALSE)
    out <- .new_ss("ss_rct_cluster", args, family = "cluster",
                   title = paste0("Cluster randomised trial: ", sub("^Parallel-group RCT, ", "", x$title)),
                   approach = "power", solved_for = "power", groups = names(base_n), group_word = "per arm",
                   n = rep(clusters * cluster_size, length(base_n)),
                   inputs = c(x$inputs, list(icc = icc, cluster_size = cluster_size, cv = cv, clusters = clusters, deff = deff)),
                   params = c(x$params[!names(x$params) %in% "Power"], "ICC" = .fmt_num(icc), "Cluster size" = .fmt_num(cluster_size),
                              "Clusters per arm" = clusters, "Design effect" = .fmt_num(deff, 4)),
                   power = o$power, alpha = x$alpha, sides = x$sides, method = x$method,
                   method_label = paste0(x$method_label, "; design effect (Eldridge et al. 2006)"),
                   formula = c(x$formula, "DEFF = 1 + ((cv^2 + 1) m - 1) ICC"), refs = refs,
                   extra = list(clusters = clusters, cluster_size = cluster_size, deff = deff, base = x, n_ref = ref))
    return(out)
  }
  if (!is.null(clusters)) {
    # fixed number of clusters: find the analysable cluster size m_a
    # (Hemming et al. 2011), then inflate for attrition
    nind <- max(base_n)
    if (clusters <= nind * icc) stop(sprintf("With %d clusters per arm the trial cannot reach the target power: more than %s clusters per arm are needed (n x ICC).", clusters, .fmt_num(nind * icc, 3)), call. = FALSE)
    m_a <- nind * (1 - icc) / (clusters - nind * icc)
    cluster_size <- ceiling(m_a / (1 - att) - 1e-9)
    if (cv > 0) warning("With a fixed number of clusters, unequal cluster sizes are ignored when finding m.", call. = FALSE)
    refs <- c(refs, "hemming2011")
    deff <- deff_cluster(m_a, icc, 0)
    k_cl <- rep(clusters, length(base_n))
    n_c <- ss_round(base_n * deff, rounding)
    if (att > 0) n_c <- ss_round(n_c / (1 - att), rounding)
  } else {
    if (is.null(cluster_size)) stop("Give `cluster_size`, `clusters`, or both.", call. = FALSE)
    deff <- deff_cluster(cluster_size, icc, cv)
    n_c <- ss_round(base_n * deff, rounding)
    if (att > 0) n_c <- ss_round(n_c / (1 - att), rounding)
    k_cl <- ceiling(n_c / cluster_size - 1e-9)
  }
  n_final <- k_cl * cluster_size
  ref <- x$extra$n_ref %||% 1
  n_eff <- unname(n_final[ref]) * (1 - att) / deff_cluster(cluster_size * (1 - att), icc, cv)
  pw_final <- tryCatch(update(x, n = n_eff, power = NULL, .adjust = FALSE)$power, error = function(e) x$power)
  out <- .new_ss("ss_rct_cluster", args, family = "cluster",
                 title = paste0("Cluster randomised trial: ", sub("^Parallel-group RCT, ", "", x$title)),
                 approach = x$approach, solved_for = "n", groups = names(base_n), group_word = "per arm",
                 n_raw = n_c, rounding = "none",
                 inputs = c(x$inputs, list(icc = icc, cluster_size = cluster_size, cv = cv, clusters = k_cl, deff = deff,
                                           n_individual = base_n)),
                 params = c(x$params, "ICC" = .fmt_num(icc), "Mean cluster size" = .fmt_num(cluster_size),
                            if (cv > 0) c("CV of cluster size" = .fmt_num(cv))),
                 power = pw_final, target_power = x$target_power, alpha = x$alpha, sides = x$sides,
                 method = x$method, method_label = paste0(x$method_label, "; design effect (Eldridge et al. 2006)"),
                 formula = c(x$formula, "DEFF = 1 + ((cv^2 + 1) m - 1) ICC", if (!is.null(clusters)) "m = n (1 - ICC) / (k - n ICC) (Hemming et al. 2011)"),
                 steps = rbind(x$steps, .make_steps("Individually randomised n" = paste(.fmt_int(base_n), collapse = " / "),
                                                    "Design effect" = .fmt_num(deff, 5),
                                                    "Clusters per arm" = paste(k_cl, collapse = " / "))),
                 refs = refs,
                 extra = list(clusters = k_cl, cluster_size = cluster_size, deff = deff, base = x,
                              n_ref = ref, attrition = att, hypothesis = x$extra$hypothesis))
  lbl <- paste0("After design effect ", .fmt_num(deff, 3), if (att > 0) paste0(" and ", .fmt_pct(att), " attrition"))
  out$adjustments <- list(list(type = "deff", value = deff, label = lbl,
                               detail = sprintf("%s x %s%s", paste(.fmt_int(base_n), collapse = "/"), .fmt_num(deff, 4),
                                                if (att > 0) sprintf(" / (1 - %s)", .fmt_num(att)) else ""),
                               from = base_n, to = n_c, icc = icc, cluster_size = cluster_size, cv = cv),
                          list(type = "clusters", value = k_cl, label = "Whole clusters",
                               detail = sprintf("%s clusters of %s per arm", paste(k_cl, collapse = "/"), .fmt_num(cluster_size)),
                               from = n_c, to = n_final))
  out$n_unadjusted <- base_n
  out$n <- stats::setNames(n_final, names(base_n))
  out$n_total <- sum(n_final)
  out$notes <- c(sprintf("Clusters per arm: %s of %s participants each.", paste(k_cl, collapse = " / "), .fmt_num(cluster_size)))
  out$rounding <- x$rounding
  out
}

#' Power when several co-primary outcomes must all succeed
#'
#' Finds the smallest n at which the joint power (the product of the
#' individual powers, assuming independent outcomes, which is conservative
#' for positively correlated outcomes) reaches the target.
#'
#' @param ... `ss` objects for each co-primary outcome, all for the same
#'   two arms and solved for n.
#' @param power Target joint power.
#' @return A data frame with n and the power for each outcome, with the
#'   chosen n as attribute `n`.
#' @examples
#' a <- ss_rct_binary(p_control = 0.3, p_treatment = 0.2)
#' b <- ss_rct_continuous(delta = 4, sd = 12)
#' ss_coprimary(a, b, power = 0.8)
#' @export
ss_coprimary <- function(..., power = 0.80) {
  objs <- list(...)
  if (!all(vapply(objs, is_ss, logical(1)))) stop("Give ss objects.", call. = FALSE)
  pw_at <- function(o, nn) update(o, n = nn, power = NULL, .adjust = FALSE)$power
  joint <- function(nn) prod(vapply(objs, pw_at, numeric(1), nn = nn))
  start <- max(vapply(objs, function(o) unname(o$n_unadjusted[o$extra$n_ref %||% 1]), numeric(1)))
  n <- .first_n(function(nn) joint(nn) >= power, lo = start)
  out <- data.frame(outcome = vapply(objs, function(o) o$title, character(1)),
                    n_separately = vapply(objs, function(o) unname(o$n_unadjusted[o$extra$n_ref %||% 1]), numeric(1)),
                    power_at_n = vapply(objs, pw_at, numeric(1), nn = n))
  attr(out, "n") <- n
  attr(out, "joint_power") <- joint(n)
  class(out) <- c("ss_coprimary", "data.frame")
  out
}

#' @export
print.ss_coprimary <- function(x, ...) {
  cat(.rule("Co-primary outcomes"), "\n")
  df <- as.data.frame(unclass(x))
  df$power_at_n <- .fmt_pct_vec(df$power_at_n)
  print(df, row.names = FALSE)
  cat("\n  n (reference arm) for all outcomes:", attr(x, "n"), "\n")
  cat("  Joint power (independence):        ", .fmt_pct(attr(x, "joint_power"), 1), "\n")
  invisible(x)
}
