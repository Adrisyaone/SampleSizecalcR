# Designs added in 0.4.0: regression models, phase II trials, measurement studies

# Poisson regression ---------------------------------------------------------------

#' Sample size or power for Poisson regression (count outcomes)
#'
#' Signorini (1991): the number of participants needed to detect a rate ratio
#' for one predictor in a Poisson regression, for a binary predictor or a
#' continuous one (rate ratio per standard deviation). Overdispersion is
#' allowed through `dispersion` (1 = Poisson). Leave `n` or `power` as `NULL`.
#'
#' @param rr Rate ratio to detect: exposed versus unexposed (binary), or per
#'   one-SD increase in the predictor (continuous).
#' @param rate0 Event rate per unit of exposure time among the unexposed
#'   (binary) or at the mean of the predictor (continuous).
#' @param exposure Mean exposure (follow-up) time per participant, in the
#'   rate's time unit.
#' @param predictor `"binary"` or `"continuous"`.
#' @param prop_exposed Proportion with the binary predictor present.
#' @param dispersion Overdispersion factor (variance / mean); 1 for Poisson.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Total sample size.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_poisson")`
#' @references
#' Signorini DF. Sample size for Poisson regression. Biometrika.
#'   1991;78(2):446-50.
#' @examples
#' ss_poisson(rr = 1.5, rate0 = 0.5, exposure = 1)
#' ss_poisson(rr = 1.2, rate0 = 2, predictor = "continuous")
#' ss_poisson(rr = 1.5, rate0 = 0.5, dispersion = 1.5)
#' @export
ss_poisson <- function(rr, rate0, exposure = 1, predictor = c("binary", "continuous"), prop_exposed = 0.5,
                       dispersion = 1, alpha = 0.05, power = 0.80, n = NULL, sides = 2, rounding = NULL) {
  args <- .capture_args(environment())
  predictor <- match.arg(predictor)
  rr <- .as_pos(rr, "rr")
  if (rr == 1) stop("`rr` must differ from 1.", call. = FALSE)
  rate0 <- .as_pos(rate0, "rate0")
  t <- .as_pos(exposure, "exposure")
  phi <- .as_pos(dispersion, "dispersion")
  B <- .as_prop(prop_exposed, "prop_exposed")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power)
  za <- .z_alpha(alpha, sides)
  b <- log(rr)
  # Variance of the estimated log rate ratio (times n t rate0) under H0 (b = 0) and H1
  vfun <- function(bb) if (predictor == "binary") 1 / (1 - B) + 1 / (B * exp(bb)) else exp(-bb^2 / 2)
  V0 <- vfun(0)
  V1 <- vfun(b)
  info <- t * rate0 * b^2 / phi
  n_raw <- if (target == "n") (za * sqrt(V0) + .z_beta(power) * sqrt(V1))^2 / info else NULL
  pw <- function(m) stats::pnorm((sqrt(m * info) - za * sqrt(V0)) / sqrt(V1))
  params <- c("Rate ratio" = paste(.fmt_num(rr, 3), if (predictor == "continuous") "per SD of the predictor" else "exposed vs unexposed"),
              "Baseline rate" = paste(.fmt_num(rate0), if (predictor == "continuous") "at the mean of the predictor" else "among the unexposed"),
              "Exposure time per participant" = .fmt_num(t))
  if (predictor == "binary") params <- c(params, "Proportion exposed" = .fmt_pct(B))
  if (phi != 1) params <- c(params, "Overdispersion" = .fmt_num(phi))
  params <- c(params, .alpha_row(alpha, sides))
  if (target == "n") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_poisson", args, family = "poisson", title = "Poisson regression (count outcome)", approach = "power",
               solved_for = target, groups = "Total", n_raw = n_raw, n = if (target != "n") n else NULL, rounding = rounding,
               inputs = list(rr = rr, rate0 = rate0, exposure = t, predictor = predictor, prop_exposed = B,
                             dispersion = phi, alpha = alpha, power = power, sides = sides),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = predictor, method_label = "Signorini (1991), Wald test of the log rate ratio",
               formula = "n = phi (z_a sqrt(V(0)) + z_b sqrt(V(b)))^2 / (t rate0 b^2)",
               refs = "signorini1991")
  x$power <- pw(x$n_unadjusted[1])
  x
}

# Cox regression ---------------------------------------------------------------------

#' Sample size or power for Cox proportional hazards regression
#'
#' Hsieh and Lavori (2000): the number of events, and participants, needed to
#' detect a hazard ratio for one predictor in a Cox model, binary or
#' continuous (hazard ratio per standard deviation), adjusted for other
#' covariates through `1 / (1 - r2_other)`. With a binary predictor and no
#' other covariates this is Schoenfeld's (1983) formula.
#'
#' @param hr Hazard ratio to detect: exposed versus unexposed (binary), or per
#'   one-SD increase in the predictor (continuous).
#' @param p_event Probability that a participant has the event during the
#'   study (converts events to participants).
#' @param predictor `"binary"` or `"continuous"`.
#' @param prop_exposed Proportion with the binary predictor present.
#' @param r2_other R-squared of the predictor on the other covariates.
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Total sample size.
#' @inheritParams ss_prevalence
#' @return An `ss` object; `x$extra$events` holds the number of events.
#' @section Formula:
#' `r .rd_formula("ss_cox")`
#' @references
#' Hsieh FY, Lavori PW. Sample-size calculations for the Cox proportional
#'   hazards regression model with nonbinary covariates. Control Clin Trials.
#'   2000;21(6):552-60.
#' @examples
#' ss_cox(hr = 1.5, p_event = 0.3, predictor = "continuous")
#' ss_cox(hr = 0.7, p_event = 0.4, prop_exposed = 0.5)
#' @export
ss_cox <- function(hr, p_event, predictor = c("binary", "continuous"), prop_exposed = 0.5, r2_other = 0,
                   alpha = 0.05, power = 0.80, n = NULL, sides = 2, rounding = NULL) {
  args <- .capture_args(environment())
  predictor <- match.arg(predictor)
  hr <- .as_pos(hr, "hr")
  if (hr == 1) stop("`hr` must differ from 1.", call. = FALSE)
  pe <- .as_prop(p_event, "p_event")
  B <- .as_prop(prop_exposed, "prop_exposed")
  r2_other <- .as_prop(r2_other, "r2_other", closed = TRUE)
  if (r2_other >= 1) stop("`r2_other` must be below 1.", call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power)
  za <- .z_alpha(alpha, sides)
  s2 <- if (predictor == "binary") B * (1 - B) else 1
  scale <- s2 * log(hr)^2 * (1 - r2_other)
  events <- if (target == "n") (za + .z_beta(power))^2 / scale else n * pe
  n_raw <- if (target == "n") events / pe else NULL
  params <- c("Hazard ratio" = paste(.fmt_num(hr, 3), if (predictor == "continuous") "per SD of the predictor" else "exposed vs unexposed"),
              "Probability of the event" = .fmt_pct(pe))
  if (predictor == "binary") params <- c(params, "Proportion exposed" = .fmt_pct(B))
  if (r2_other > 0) params <- c(params, "R-squared with other covariates" = .fmt_num(r2_other, 3))
  params <- c(params, .alpha_row(alpha, sides))
  if (target == "n") params <- c(params, "Power" = .fmt_pct(power), "Events required" = .fmt_int(ceiling(events)))
  x <- .new_ss("ss_cox", args, family = "cox", title = "Cox proportional hazards regression", approach = "power",
               solved_for = target, groups = "Total", n_raw = n_raw, n = if (target != "n") n else NULL, rounding = rounding,
               inputs = list(hr = hr, p_event = pe, predictor = predictor, prop_exposed = B, r2_other = r2_other,
                             alpha = alpha, power = power, sides = sides),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = predictor, method_label = "Hsieh and Lavori (2000)",
               formula = "D = (z_a + z_b)^2 / (sigma^2 (ln HR)^2 (1 - R2)); n = D / p_event",
               refs = c("hsieh2000", "schoenfeld1983"),
               extra = list(events = ceiling(events)))
  x$power <- stats::pnorm(sqrt(x$n_unadjusted[1] * pe * scale) - za)
  x
}

# Ordinal outcome ----------------------------------------------------------------------

#' Sample size or power for an ordinal outcome (proportional odds)
#'
#' Whitehead (1993): two groups compared on an ordered categorical outcome,
#' analysed by proportional-odds logistic regression (equivalent to the
#' Mann-Whitney test). Give the control group's category proportions and the
#' common odds ratio; the intervention group's proportions follow from it.
#'
#' @param p_control Proportions in each outcome category for the control
#'   group, in order (they must sum to 1).
#' @param or Common odds ratio of being in a given category or below,
#'   intervention versus control.
#' @param ratio Allocation ratio (intervention : control).
#' @param alpha,power,sides See [ss_two_props()].
#' @param n Size of the control group.
#' @param labels Names of the two groups.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_ordinal")`
#' @references
#' Whitehead J. Sample size calculations for ordered categorical data. Stat
#'   Med. 1993;12(24):2257-71.
#' @examples
#' ss_ordinal(p_control = c(0.2, 0.3, 0.3, 0.2), or = 2)
#' @export
ss_ordinal <- function(p_control, or, ratio = 1, alpha = 0.05, power = 0.80, n = NULL, sides = 2,
                       labels = c("Control", "Intervention"), rounding = NULL) {
  args <- .capture_args(environment())
  pc <- as.numeric(p_control)
  if (length(pc) < 2 || any(!is.finite(pc)) || any(pc < 0) || abs(sum(pc) - 1) > 1e-6)
    stop("`p_control` must be two or more proportions that sum to 1.", call. = FALSE)
  or <- .as_pos(or, "or")
  if (or == 1) stop("`or` must differ from 1.", call. = FALSE)
  k <- .as_pos(ratio, "ratio")
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power)
  za <- .z_alpha(alpha, sides)
  cc <- cumsum(pc)[-length(pc)]
  ct <- or * cc / (1 - cc + or * cc)
  pt <- diff(c(0, ct, 1))
  pbar <- (pc + k * pt) / (1 + k)
  vterm <- 1 - sum(pbar^3)
  N_raw <- if (target == "n") 3 * (1 + k)^2 * (za + .z_beta(power))^2 / (k * log(or)^2 * vterm) else NULL
  nc <- if (target == "n") N_raw / (1 + k) else n
  params <- c("Odds ratio (proportional odds)" = .fmt_num(or, 3),
              "Control proportions" = paste(vapply(pc, .fmt_pct, ""), collapse = ", "),
              "Intervention proportions (implied)" = paste(vapply(pt, .fmt_pct, "", 1), collapse = ", "),
              "Categories" = length(pc), .alpha_row(alpha, sides))
  if (target == "n") params <- c(params, "Power" = .fmt_pct(power))
  if (k != 1) params <- c(params, "Allocation ratio" = paste0("1:", .fmt_num(k)))
  x <- .new_ss("ss_ordinal", args, family = "ordinal", title = "Ordinal outcome, two groups", approach = "power",
               solved_for = target, groups = labels,
               n_raw = if (target == "n") c(nc, k * nc) else NULL, n = if (target != "n") c(n, k * n) else NULL,
               rounding = rounding,
               inputs = list(p_control = pc, or = or, ratio = k, alpha = alpha, power = power, sides = sides),
               extra = list(named_groups = TRUE, p_intervention = pt),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "whitehead", method_label = "Whitehead (1993), proportional odds",
               formula = "N = 3 (1 + k)^2 (z_a + z_b)^2 / (k (ln OR)^2 (1 - sum pbar^3))",
               refs = "whitehead1993")
  N <- sum(x$n_unadjusted)
  x$power <- stats::pnorm(sqrt(N * k * log(or)^2 * vterm / (3 * (1 + k)^2)) - za)
  x
}

# Prediction model development ----------------------------------------------------------

#' Minimum sample size for developing a clinical prediction model
#'
#' Riley et al. (2019, 2020): the minimum sample size for developing a
#' logistic regression prediction model, as the largest of three criteria:
#' (1) a global shrinkage factor of at least `shrinkage` (little overfitting),
#' (2) a small difference (`optimism`) between the apparent and adjusted
#' Nagelkerke R-squared, and (3) precise estimation of the overall outcome
#' proportion (within `margin`).
#'
#' @param parameters Number of candidate predictor parameters (count each
#'   dummy variable and nonlinear term).
#' @param prevalence Anticipated outcome proportion.
#' @param r2_cs Anticipated Cox-Snell R-squared of the model. If `NULL`, give
#'   `r2_nagelkerke`, or the conservative default of 15% of the maximum
#'   Cox-Snell R-squared is used (Riley et al. 2020).
#' @param r2_nagelkerke Anticipated Nagelkerke R-squared (converted to
#'   Cox-Snell).
#' @param shrinkage Target shrinkage factor (criterion 1).
#' @param optimism Largest acceptable optimism in Nagelkerke R-squared
#'   (criterion 2).
#' @param margin Margin of error for the overall proportion (criterion 3).
#' @param conf Confidence level for criterion 3.
#' @inheritParams ss_prevalence
#' @return An `ss` object; `x$extra$criteria` gives the size from each criterion.
#' @section Formula:
#' `r .rd_formula("ss_prediction")`
#' @references
#' Riley RD, Snell KIE, Ensor J, Burke DL, Harrell FE, Moons KGM, et al.
#'   Minimum sample size for developing a multivariable prediction model:
#'   PART II - binary and time-to-event outcomes. Stat Med.
#'   2019;38(7):1276-96.
#'
#' Riley RD, Ensor J, Snell KIE, Harrell FE, Martin GP, Reitsma JB, et al.
#'   Calculating the sample size required for developing a clinical
#'   prediction model. BMJ. 2020;368:m441.
#' @examples
#' ss_prediction(parameters = 24, prevalence = 0.174, r2_cs = 0.288)
#' ss_prediction(parameters = 10, prevalence = 0.1)
#' @export
ss_prediction <- function(parameters, prevalence, r2_cs = NULL, r2_nagelkerke = NULL, shrinkage = 0.9,
                          optimism = 0.05, margin = 0.05, conf = 0.95, rounding = NULL) {
  args <- .capture_args(environment())
  p <- .as_pos(parameters, "parameters")
  phi <- .as_prop(prevalence, "prevalence")
  S <- .as_prop(shrinkage, "shrinkage")
  delta <- .as_prop(optimism, "optimism")
  marg <- .as_prop(margin, "margin")
  conf <- .as_prop(conf, "conf")
  lnull <- phi * log(phi) + (1 - phi) * log(1 - phi)
  max_r2 <- 1 - exp(2 * lnull)
  r2_source <- "given"
  if (is.null(r2_cs)) {
    if (!is.null(r2_nagelkerke)) {
      r2_cs <- .as_prop(r2_nagelkerke, "r2_nagelkerke") * max_r2
      r2_source <- "from the Nagelkerke R-squared"
    } else {
      r2_cs <- 0.15 * max_r2
      r2_source <- "15% of the maximum (conservative default)"
    }
  }
  r2_cs <- .as_prop(r2_cs, "r2_cs")
  if (r2_cs >= max_r2) stop("`r2_cs` must be below the maximum Cox-Snell R-squared for this prevalence (", .fmt_num(max_r2, 3), ").", call. = FALSE)
  if (r2_cs >= S) stop("`r2_cs` must be below `shrinkage`.", call. = FALSE)
  n_shrink <- function(s) p / ((s - 1) * log(1 - r2_cs / s))
  n1 <- n_shrink(S)
  S2 <- r2_cs / (r2_cs + delta * max_r2)
  n2 <- n_shrink(S2)
  n3 <- (.z_conf(conf) / marg)^2 * phi * (1 - phi)
  crit <- c(shrinkage = ceiling(n1), optimism = ceiling(n2), prevalence = ceiling(n3))
  n_raw <- max(n1, n2, n3)
  ev <- ceiling(max(crit)) * phi
  params <- c("Candidate predictor parameters" = .fmt_int(p), "Outcome prevalence" = .fmt_pct(phi, 1),
              "Cox-Snell R-squared" = paste0(.fmt_num(r2_cs, 3), " (", r2_source, ")"),
              "Maximum Cox-Snell R-squared" = .fmt_num(max_r2, 3),
              "Criterion 1: shrinkage >= " = paste0(.fmt_num(S), " -> n = ", .fmt_int(crit[[1]])),
              "Criterion 2: optimism in R-squared <= " = paste0(.fmt_num(delta), " -> n = ", .fmt_int(crit[[2]])),
              "Criterion 3: prevalence within +/- " = paste0(.fmt_num(marg), " -> n = ", .fmt_int(crit[[3]])))
  names(params) <- sub(" (>=|<=|\\+/-) $", "", names(params))
  x <- .new_ss("ss_prediction", args, family = "prediction", title = "Developing a clinical prediction model (binary outcome)",
               approach = "precision", solved_for = "n", groups = "Total", n_raw = n_raw, rounding = rounding,
               inputs = list(parameters = p, prevalence = phi, r2_cs = r2_cs, shrinkage = S, optimism = delta, margin = marg, conf = conf),
               params = params, conf = conf, method = "riley", method_label = "Riley et al. (2019, 2020): three criteria",
               formula = "n = max(n_shrinkage, n_optimism, n_prevalence)",
               refs = c("riley2020", "riley2019"),
               extra = list(criteria = crit, events = ev, epp = ev / p, max_r2 = max_r2, r2_source = r2_source))
  x
}

# Single-arm phase II trials --------------------------------------------------------------

#' Exact single-stage phase II design (A'Hern)
#'
#' A'Hern (2001): the smallest number of patients `n`, and the number of
#' responses `r`, such that declaring the treatment promising when at least
#' `r` respond has a one-sided type I error of at most `alpha` when the
#' response rate is `p0`, and power of at least `power` when it is `p1`.
#'
#' @param p0 Response rate of no interest (null hypothesis).
#' @param p1 Response rate worth pursuing (alternative hypothesis).
#' @param alpha One-sided significance level.
#' @param power Power.
#' @inheritParams ss_prevalence
#' @return An `ss` object; `x$extra$r` is the number of responses needed.
#' @section Formula:
#' `r .rd_formula("ss_single_arm")`
#' @references
#' A'Hern RP. Sample size tables for exact single-stage phase II designs.
#'   Stat Med. 2001;20(6):859-66.
#' @examples
#' ss_single_arm(p0 = 0.05, p1 = 0.20)
#' @export
ss_single_arm <- function(p0, p1, alpha = 0.05, power = 0.80) {
  args <- .capture_args(environment())
  p0 <- .as_prop(p0, "p0")
  p1 <- .as_prop(p1, "p1")
  if (p1 <= p0) stop("`p1` must be larger than `p0`.", call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power")
  found <- NULL
  for (m in 1:5000) {
    r <- stats::qbinom(1 - alpha, m, p0) + 1            # smallest r with P(X >= r | p0) <= alpha
    if (r > m) next
    a <- stats::pbinom(r - 1, m, p0, lower.tail = FALSE)
    pw <- stats::pbinom(r - 1, m, p1, lower.tail = FALSE)
    if (pw >= power) { found <- list(n = m, r = r, alpha = a, power = pw); break }
  }
  if (is.null(found)) stop("No design with up to 5000 patients meets these error rates.", call. = FALSE)
  params <- c("Response rate of no interest (p0)" = .fmt_pct(p0), "Response rate of interest (p1)" = .fmt_pct(p1),
              "Alpha (one-sided)" = .fmt_num(alpha), "Power" = .fmt_pct(power),
              "Declare promising if responses >=" = found$r,
              "Exact alpha / power" = paste0(.fmt_num(found$alpha, 4), " / ", .fmt_pct(found$power, 1)))
  x <- .new_ss("ss_single_arm", args, family = "single_arm", title = "Single-stage phase II trial (exact binomial)",
               approach = "power", solved_for = "n", groups = "Patients", unit = "patients", n_raw = found$n, rounding = "ceiling",
               inputs = list(p0 = p0, p1 = p1, alpha = alpha, power = power),
               params = params, target_power = power, alpha = alpha, sides = 1, power = found$power,
               method = "exact", method_label = "Exact binomial (A'Hern 2001)",
               formula = "smallest n with P(X >= r | p0) <= alpha and P(X >= r | p1) >= power",
               refs = "ahern2001", extra = list(r = found$r, alpha_exact = found$alpha))
  x
}

#' Simon's two-stage phase II design
#'
#' Simon (1989): stop after the first `n1` patients if `r1` or fewer respond;
#' otherwise treat `n` in total and declare the treatment promising if more
#' than `r` respond. The optimal design minimises the expected sample size
#' when the response rate is `p0`; the minimax design minimises the maximum
#' sample size.
#'
#' @param p0,p1,alpha,power See [ss_single_arm()].
#' @param design `"optimal"` or `"minimax"`.
#' @param nmax Largest total sample size searched.
#' @return An `ss` object; `x$extra` holds `r1`, `n1`, `r`, the expected sample
#'   size and the probability of stopping early under `p0`.
#' @section Formula:
#' `r .rd_formula("ss_simon")`
#' @references
#' Simon R. Optimal two-stage designs for phase II clinical trials. Control
#'   Clin Trials. 1989;10(1):1-10.
#' @examples
#' ss_simon(p0 = 0.1, p1 = 0.3)
#' ss_simon(p0 = 0.1, p1 = 0.3, design = "minimax")
#' @export
ss_simon <- function(p0, p1, alpha = 0.05, power = 0.80, design = c("optimal", "minimax"), nmax = 100) {
  args <- .capture_args(environment())
  design <- match.arg(design)
  p0 <- .as_prop(p0, "p0")
  p1 <- .as_prop(p1, "p1")
  if (p1 <= p0) stop("`p1` must be larger than `p0`.", call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power")
  nmax <- .as_pos(nmax, "nmax")
  # Rejection probabilities for every (r1, r) at once:
  #   R[r1 + 1, r + 1] = sum_{x1 > r1} P(X1 = x1) P(X2 > r - x1)
  rej_matrix <- function(n1, n2, p) {
    x1 <- 0:n1
    rr <- 0:(n1 + n2 - 1)
    S <- outer(x1, rr, function(a, r) stats::pbinom(r - a, n2, p, lower.tail = FALSE))
    M <- stats::dbinom(x1, n1, p) * S
    # reverse cumulative sums over x1, shifted so row r1 + 1 sums x1 >= r1 + 1
    if (n1 >= 1) for (i in n1:1) M[i, ] <- M[i, ] + M[i + 1, ]
    rbind(M[-1, , drop = FALSE], 0)
  }
  best <- NULL
  for (n in 2:nmax) {
    for (n1 in 1:(n - 1)) {
      # the expected size is at least n1, so a larger first stage cannot beat the best optimal design
      if (design == "optimal" && !is.null(best) && n1 >= best$en) break
      n2 <- n - n1
      A <- rej_matrix(n1, n2, p0)
      P <- rej_matrix(n1, n2, p1)
      pet0 <- stats::pbinom(0:n1, n1, p0)
      for (r1 in 0:(n1 - 1)) {
        rs <- r1:(n - 1)
        ok <- which(A[r1 + 1, rs + 1] <= alpha)
        if (!length(ok)) next
        r <- rs[ok[1]]
        pw <- P[r1 + 1, r + 1]
        if (pw < power) next
        pet <- pet0[r1 + 1]
        en <- n1 + (1 - pet) * n2
        if (is.null(best) || (design == "optimal" && en < best$en - 1e-9) ||
            (design == "minimax" && (n < best$n || (n == best$n && en < best$en - 1e-9))))
          best <- list(r1 = r1, n1 = n1, r = r, n = n, en = en, pet = pet, alpha = A[r1 + 1, r + 1], power = pw)
      }
    }
    if (design == "minimax" && !is.null(best)) break
  }
  if (is.null(best)) stop("No two-stage design with up to `nmax` = ", nmax, " patients meets these error rates; increase `nmax`.", call. = FALSE)
  params <- c("Response rate of no interest (p0)" = .fmt_pct(p0), "Response rate of interest (p1)" = .fmt_pct(p1),
              "Alpha (one-sided)" = .fmt_num(alpha), "Power" = .fmt_pct(power), "Design" = design,
              "Stage 1" = paste0("treat ", best$n1, "; stop if ", best$r1, " or fewer respond"),
              "Stage 2" = paste0("treat ", best$n - best$n1, " more; promising if more than ", best$r, " of ", best$n, " respond"),
              "Expected size under p0" = .fmt_num(best$en, 3),
              "Probability of stopping early under p0" = .fmt_pct(best$pet, 1),
              "Exact alpha / power" = paste0(.fmt_num(best$alpha, 4), " / ", .fmt_pct(best$power, 1)))
  x <- .new_ss("ss_simon", args, family = "simon", title = paste0("Simon's two-stage phase II design (", design, ")"),
               approach = "power", solved_for = "n", groups = "Patients", unit = "patients", n_raw = best$n, rounding = "ceiling",
               inputs = list(p0 = p0, p1 = p1, alpha = alpha, power = power, design = design),
               params = params, target_power = power, alpha = alpha, sides = 1, power = best$power,
               method = design, method_label = paste0("Simon (1989), ", design, " design"),
               formula = "exact binomial search over (r1, n1, r, n)", refs = "simon1989",
               extra = best)
  x
}

# Reliability and agreement ------------------------------------------------------------------

#' Sample size for testing an intraclass correlation (reliability)
#'
#' Walter, Eliasziw and Donner (1998): the number of subjects, each rated
#' `raters` times, to show that the intraclass correlation exceeds `rho0`
#' when it is `rho`.
#'
#' @param rho Anticipated intraclass correlation.
#' @param rho0 Intraclass correlation under the null hypothesis (the lowest
#'   acceptable value).
#' @param raters Ratings (raters or repeated measurements) per subject.
#' @param alpha,power,sides See [ss_two_props()]; reliability studies
#'   usually use a one-sided test.
#' @param n Number of subjects.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_icc")`
#' @references
#' Walter SD, Eliasziw M, Donner A. Sample size and optimal designs for
#'   reliability studies. Stat Med. 1998;17(1):101-10.
#' @examples
#' ss_icc(rho = 0.8, rho0 = 0.6, raters = 2)
#' @export
ss_icc <- function(rho, rho0, raters = 2, alpha = 0.05, power = 0.80, n = NULL, sides = 1, rounding = NULL) {
  args <- .capture_args(environment())
  rho <- .as_prop(rho, "rho")
  rho0 <- .as_prop(rho0, "rho0", closed = TRUE)
  if (rho == rho0) stop("`rho` must differ from `rho0`.", call. = FALSE)
  m <- .as_pos(raters, "raters")
  if (m < 2 || m != round(m)) stop("`raters` must be a whole number of at least 2.", call. = FALSE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  n <- .as_n(n)
  target <- .solve_target(n = n, power = power)
  za <- .z_alpha(alpha, sides)
  th <- function(r) r / (1 - r)
  C0 <- (1 + m * th(rho0)) / (1 + m * th(rho))
  n_raw <- if (target == "n") 1 + 2 * (za + .z_beta(power))^2 * m / (log(C0)^2 * (m - 1)) else NULL
  # Exact power from the F distribution of the one-way ANOVA
  pw <- function(k) {
    df1 <- k - 1; df2 <- k * (m - 1)
    crit <- stats::qf(1 - alpha / (if (sides == 2) 2 else 1), df1, df2)
    stats::pf(crit * C0, df1, df2, lower.tail = FALSE)
  }
  params <- c("Anticipated ICC" = .fmt_num(rho, 3), "ICC under the null hypothesis" = .fmt_num(rho0, 3),
              "Ratings per subject" = .fmt_int(m), .alpha_row(alpha, sides))
  if (target == "n") params <- c(params, "Power" = .fmt_pct(power))
  x <- .new_ss("ss_icc", args, family = "icc", title = "Reliability study: test of an intraclass correlation", approach = "power",
               solved_for = target, groups = "Subjects", unit = "subjects", n_raw = n_raw, n = if (target != "n") n else NULL,
               rounding = rounding,
               inputs = list(rho = rho, rho0 = rho0, raters = m, alpha = alpha, power = power, sides = sides),
               params = params, target_power = power, alpha = alpha, sides = sides,
               method = "walter", method_label = "Walter, Eliasziw and Donner (1998)",
               formula = "k = 1 + 2 (z_a + z_b)^2 m / ((ln C0)^2 (m - 1))", refs = "walter1998")
  x$power <- pw(x$n_unadjusted[1])
  x
}

#' Sample size for estimating an intraclass correlation with given precision
#'
#' Bonett (2002): the number of subjects, each rated `raters` times, so that
#' the confidence interval for the intraclass correlation has half-width `d`.
#'
#' @param rho Anticipated intraclass correlation.
#' @param d Half-width of the confidence interval.
#' @param raters Ratings per subject.
#' @param n Number of subjects (to find the precision it gives).
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_icc_precision")`
#' @references
#' Bonett DG. Sample size requirements for estimating intraclass
#'   correlations with desired precision. Stat Med. 2002;21(9):1331-5.
#' @examples
#' ss_icc_precision(rho = 0.7, d = 0.1, raters = 3)
#' @export
ss_icc_precision <- function(rho, d = NULL, raters = 2, conf = 0.95, n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  rho <- .as_prop(rho, "rho")
  m <- .as_pos(raters, "raters")
  if (m < 2) stop("`raters` must be at least 2.", call. = FALSE)
  conf <- .as_prop(conf, "conf")
  n <- .as_n(n)
  if (is.null(d) == is.null(n)) stop("Give `d` (to find n) or `n` (to find the precision).", call. = FALSE)
  z <- .z_conf(conf)
  core <- 8 * z^2 * (1 - rho)^2 * (1 + (m - 1) * rho)^2 / (m * (m - 1))
  if (!is.null(d)) {
    d <- .as_prop(d, "d")
    n_raw <- core / (2 * d)^2 + 1
  } else d <- sqrt(core / (n - 1)) / 2
  params <- c("Anticipated ICC" = .fmt_num(rho, 3), "Ratings per subject" = .fmt_int(m),
              "Confidence level" = .fmt_pct(conf), "Half-width of the interval" = .fmt_num(d, 3))
  .new_ss("ss_icc_precision", args, family = "icc_precision", title = "Reliability study: precision of an intraclass correlation",
          approach = "precision", solved_for = if (is.null(n)) "n" else "precision", groups = "Subjects", unit = "subjects",
          n_raw = if (is.null(n)) n_raw else NULL, n = n, rounding = rounding,
          inputs = list(rho = rho, d = d, raters = m, conf = conf), params = params, conf = conf,
          method = "bonett", method_label = "Bonett (2002)",
          formula = "k = 8 z^2 (1 - rho)^2 (1 + (m - 1) rho)^2 / (m (m - 1) w^2) + 1",
          precision = list(type = "absolute", value = d, display = paste0(.pm(), format(signif(d, 3)))),
          refs = "bonett2002")
}

#' Sample size for a method-comparison (Bland-Altman) agreement study
#'
#' Bland and Altman (1986): the standard error of each 95% limit of agreement
#' is about `sqrt(3 s^2 / n)`, where `s` is the standard deviation of the
#' differences between the two methods. The sample size makes the confidence
#' interval around each limit of agreement have half-width `d`.
#'
#' @param sd_diff Anticipated standard deviation of the differences between
#'   the two methods.
#' @param d Half-width of the confidence interval for each limit of
#'   agreement, in the measurement's units.
#' @param n Number of subjects (to find the precision it gives).
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_agreement")`
#' @references
#' Bland JM, Altman DG. Statistical methods for assessing agreement between
#'   two methods of clinical measurement. Lancet. 1986;1(8476):307-10.
#' @examples
#' ss_agreement(sd_diff = 5, d = 2)
#' @export
ss_agreement <- function(sd_diff, d = NULL, conf = 0.95, n = NULL, rounding = NULL) {
  args <- .capture_args(environment())
  s <- .as_pos(sd_diff, "sd_diff")
  conf <- .as_prop(conf, "conf")
  n <- .as_n(n)
  if (is.null(d) == is.null(n)) stop("Give `d` (to find n) or `n` (to find the precision).", call. = FALSE)
  z <- .z_conf(conf)
  if (!is.null(d)) {
    d <- .as_pos(d, "d")
    n_raw <- 3 * (z * s / d)^2
  } else d <- z * sqrt(3 * s^2 / n)
  params <- c("SD of the differences" = .fmt_num(s, 3), "Confidence level" = .fmt_pct(conf),
              "Half-width for each limit of agreement" = .fmt_num(d, 3))
  .new_ss("ss_agreement", args, family = "agreement", title = "Method comparison: Bland-Altman limits of agreement",
          approach = "precision", solved_for = if (is.null(n)) "n" else "precision", groups = "Subjects", unit = "subjects",
          n_raw = if (is.null(n)) n_raw else NULL, n = n, rounding = rounding,
          inputs = list(sd_diff = s, d = d, conf = conf), params = params, conf = conf,
          method = "bland_altman", method_label = "Bland and Altman (1986)",
          formula = "n = 3 z^2 s^2 / d^2",
          precision = list(type = "absolute", value = d, display = paste0(.pm(), format(signif(d, 3)))),
          refs = "bland1986")
}
