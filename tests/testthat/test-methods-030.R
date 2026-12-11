# Methods added in 0.3.0: several formulas, G*Power tests, diagnostic,
# trial and matched designs. Each is checked against an independent source.

n1 <- function(x) unname(x$n_unadjusted[1])

test_that("Kelsey, Fleiss and Fleiss-CC reproduce OpenEpi's case-control example", {
  # OpenEpi: OR 2, 40% of controls exposed, 1:1, 95%/80% -> 134 / 133 / 144 per group
  expect_equal(n1(ss_casecontrol(or = 2, p0 = 0.40, method = "kelsey")), 134)
  expect_equal(n1(ss_casecontrol(or = 2, p0 = 0.40, method = "fleiss")), 133)
  expect_equal(n1(ss_casecontrol(or = 2, p0 = 0.40, method = "fleiss_cc")), 144)
  expect_output(print(ss_casecontrol(or = 2, p0 = 0.40)), "Other formulas +Kelsey 134, Fleiss with CC 144 per group")
  old <- options(SampleSizeCalcR.show_methods = FALSE)
  on.exit(options(old))
  expect_false(any(grepl("Other formulas", capture.output(print(ss_casecontrol(or = 2, p0 = 0.40))))))
})

test_that("correlation, regression, ANOVA and chi-square agree with pwr (G*Power)", {
  skip_if_not_installed("pwr")
  for (r in c(0.2, 0.3, 0.5)) {
    ref <- pwr::pwr.r.test(r = r, power = 0.8)$n
    expect_lte(abs(n1(ss_correlation(r = r)) - ceiling(ref)), 1)
  }
  for (u in c(1, 3, 5)) {
    v <- pwr::pwr.f2.test(u = u, f2 = 0.15, power = 0.8)$v
    expect_equal(n1(ss_linear_regression(f2 = 0.15, predictors = u)), ceiling(v) + u + 1)
  }
  for (k in 3:5) expect_equal(n1(ss_anova(f = 0.25, k = k)), ceiling(pwr::pwr.anova.test(k = k, f = 0.25, power = 0.8)$n))
  for (df in 1:3) expect_equal(n1(ss_chisq(w = 0.3, df = df)), ceiling(pwr::pwr.chisq.test(w = 0.3, df = df, power = 0.8)$N))
  expect_equal(ss_anova(f = 0.25, k = 3, n = 30, power = NULL)$power, pwr::pwr.anova.test(k = 3, f = 0.25, n = 30)$power, tolerance = 1e-8)
  expect_equal(ss_linear_regression(f2 = 0.15, predictors = 3, n = 60, power = NULL)$power,
               pwr::pwr.f2.test(u = 3, v = 56, f2 = 0.15)$power, tolerance = 1e-8)
  expect_equal(ss_anova(k = 3, n = 20)$effect$value, pwr::pwr.anova.test(k = 3, n = 20, power = 0.8)$f, tolerance = 1e-4)
  expect_equal(n1(sample_size("t test", d = "medium")), ceiling(pwr::pwr.t.test(d = 0.5, power = 0.8)$n))
})

test_that("the protocol reproduces G*Power's one-way ANOVA example", {
  # G*Power 3.1: f = 0.25, 3 groups, alpha 0.05, power 0.80 -> N = 159,
  # lambda = 9.9375, critical F = 3.0540, df = 2 and 156, actual power 0.8048
  pr <- ss_protocol(ss_anova(f = 0.25, k = 3))
  expect_equal(pr$output[["Total sample size"]], "159")
  expect_equal(as.numeric(pr$output[["Noncentrality parameter"]]), 9.9375)
  expect_equal(as.numeric(pr$output[["Critical F"]]), 3.054, tolerance = 1e-4)
  expect_equal(pr$output[["Denominator df"]], "156")
  expect_output(print(pr), "A priori: compute required sample size")
})

test_that("repeated-measures ANOVA follows G*Power's noncentrality", {
  x <- ss_anova_rm(f = 0.25, measures = 3, rho = 0.5)
  N <- x$n_total
  lam <- 0.25^2 * N * 3 / (1 - 0.5)
  pw <- stats::pf(stats::qf(0.95, 2, (N - 1) * 2), 2, (N - 1) * 2, ncp = lam, lower.tail = FALSE)
  expect_equal(x$power, pw)
  expect_gte(pw, 0.8)
  b <- ss_anova_rm(f = 0.25, groups = 2, measures = 3, rho = 0.5, effect = "between")
  Nb <- b$n_total
  pb <- stats::pf(stats::qf(0.95, 1, Nb - 2), 1, Nb - 2, ncp = 0.25^2 * Nb * 3 / (1 + 2 * 0.5), lower.tail = FALSE)
  expect_equal(b$power, pb)
  expect_error(ss_anova_rm(f = 0.25, measures = 3, effect = "between"), "two groups")
})

test_that("two correlations, McNemar and Wilcoxon follow their closed forms", {
  za <- stats::qnorm(0.975)
  zb <- stats::qnorm(0.8)
  expect_equal(n1(ss_two_correlations(0.5, 0.3)),
               ceiling(((za + zb) / (atanh(0.5) - atanh(0.3)))^2 * 2 + 3))
  psi <- 0.35
  dl <- 0.15
  expect_equal(n1(ss_mcnemar(p10 = 0.25, p01 = 0.10)), ceiling((za * sqrt(psi) + zb * sqrt(psi - dl^2))^2 / dl^2))
  expect_equal(n1(ss_mcnemar(or = 2.5, p_disc = 0.35)), n1(ss_mcnemar(p10 = 0.25, p01 = 0.10)))
  nt <- stats::power.t.test(delta = 5, sd = 12, power = 0.8)$n
  expect_equal(n1(ss_wilcoxon(delta = 5, sd = 12)), ceiling(nt / (3 / pi)))
  expect_equal(n1(ss_wilcoxon(delta = 5, sd = 12, parent = "min")), ceiling(nt / 0.864))
})

test_that("logistic regression follows Hsieh et al. (1998)", {
  za <- stats::qnorm(0.975)
  zb <- stats::qnorm(0.8)
  expect_equal(n1(ss_logistic(or = 1.5, p0 = 0.2)), ceiling((za + zb)^2 / (0.2 * 0.8 * log(1.5)^2)))
  expect_equal(n1(ss_logistic(or = 1.5, p0 = 0.2, r2_other = 0.25)),
               ceiling((za + zb)^2 / (0.2 * 0.8 * log(1.5)^2) / 0.75))
  x <- ss_logistic(or = 2, p0 = 0.1, predictor = "binary", prop_exposed = 0.3)
  expect_gte(x$power, 0.8)
  expect_lt(ss_logistic(or = 2, p0 = 0.1, predictor = "binary", prop_exposed = 0.3, n = n1(x) - 5, power = NULL)$power, 0.8)
})

test_that("logistic regression power holds up in simulation", {
  skip_on_cran()
  set.seed(11)
  n <- n1(ss_logistic(or = 1.5, p0 = 0.2))
  rej <- replicate(300, {
    z <- stats::rnorm(n)
    y <- stats::rbinom(n, 1, stats::plogis(stats::qlogis(0.2) + log(1.5) * z))
    summary(stats::glm(y ~ z, family = stats::binomial))$coefficients[2, 4] < 0.05
  })
  expect_gt(mean(rej), 0.72)
})

test_that("diagnostic accuracy agrees with epiR (Buderer)", {
  expect_equal(n1(ss_diagnostic(sens = 0.90, prev = 0.20, d = 0.05)), 692)
  expect_equal(n1(ss_diagnostic(spec = 0.85, prev = 0.20, d = 0.05)), 245)
  expect_equal(n1(ss_diagnostic(sens = 0.90, spec = 0.85, prev = 0.20, d = 0.05)), 692)
  skip_if_not_installed("epiR")
  expect_equal(n1(ss_diagnostic(sens = 0.80, prev = 0.10, d = 0.07)),
               epiR::epi.ssdxsesp(test = 0.80, type = "se", Py = 0.10, epsilon = 0.07, error = "absolute"))
  expect_equal(n1(ss_diagnostic(spec = 0.95, prev = 0.30, d = 0.03)),
               epiR::epi.ssdxsesp(test = 0.95, type = "sp", Py = 0.30, epsilon = 0.03, error = "absolute"))
})

test_that("diagnostic tests, AUC and kappa are internally consistent", {
  x <- ss_diagnostic(sens = 0.90, sens0 = 0.80, prev = 0.30)
  expect_equal(x$family, "diagnostic_test")
  expect_gte(x$power, 0.8)
  p <- ss_diagnostic(sens = 0.90, prev = 0.20, n = 500)
  expect_equal(p$solved_for, "precision")
  expect_equal(p$precision$value, stats::qnorm(0.975) * sqrt(0.9 * 0.1 / 100))
  a <- ss_auc(auc = 0.75)
  expect_gte(a$power, 0.8)
  expect_lt(ss_auc(auc = 0.75, n = n1(a) - 1, power = NULL)$power, 0.8)
  # Hanley-McNeil SE at A = 0.5 with n1 = n0 = n is sqrt((n + 0.5)/12)/n ... check one value directly
  A <- 0.8
  Q1 <- A / (2 - A)
  Q2 <- 2 * A^2 / (1 + A)
  se <- sqrt((A * (1 - A) + 49 * (Q1 - A^2) + 99 * (Q2 - A^2)) / (50 * 100))
  expect_equal(.auc_se(0.8, 50, 100), se)
  k <- ss_kappa(kappa = 0.8, kappa0 = 0.6, prev = 0.3)
  expect_gte(k$power, 0.8)
  expect_equal(ss_kappa(kappa0 = 0.6, prev = 0.3, n = n1(k))$effect$value, 0.8, tolerance = 0.01)
  expect_error(ss_kappa(kappa = 0.8, kappa0 = 0.8), "differ")
})

test_that("crossover power equals power.t.test on the period differences", {
  for (sw in c(8, 10, 15)) {
    expect_equal(n1(ss_crossover(delta = 5, sd_within = sw)),
                 ceiling(stats::power.t.test(delta = 5, sd = sw / sqrt(2), power = 0.8)$n))
  }
  expect_equal(ss_crossover(delta = 5, sd_within = 10, n = 20, power = NULL)$power,
               stats::power.t.test(n = 20, delta = 5, sd = 10 / sqrt(2))$power, tolerance = 1e-8)
  expect_equal(n1(ss_crossover(delta = 5, sd_diff = 10 * sqrt(2))), n1(ss_crossover(delta = 5, sd_within = 10)))
  expect_equal(n1(ss_crossover(delta = 5, sd = 20, rho = 0.75)), n1(ss_crossover(delta = 5, sd_within = 10)))
  e <- ss_crossover(delta = 0, sd_within = 10, hypothesis = "equivalence", margin = 8)
  expect_gte(e$power, 0.8)
  expect_error(ss_crossover(delta = 5, sd_within = 10, sd_diff = 3), "one of")
})

test_that("matched case-control agrees with epiR (Dupont)", {
  ref <- c(`1_0` = 141, `1_0.2` = 174, `2_0` = 104, `2_0.2` = 124, `3_0` = 92, `3_0.2` = 107)
  for (r in 1:3) for (phi in c(0, 0.2)) {
    expect_equal(n1(ss_matched_casecontrol(or = 2, p0 = 0.3, controls = r, phi = phi)), ref[[paste0(r, "_", phi)]])
  }
  skip_if_not_installed("epiR")
  b <- epiR::epi.sscc(OR = 3, p1 = NA, p0 = 0.2, n = NA, power = 0.9, r = 2, phi.coef = 0.1, design = 1,
                      sided.test = 2, conf.level = 0.95, method = "matched", nfractional = FALSE, fleiss = FALSE)
  expect_equal(n1(ss_matched_casecontrol(or = 3, p0 = 0.2, controls = 2, phi = 0.1, power = 0.9)), b$n.case)
})

test_that("repeated measures reduce to the single-measurement analyses", {
  expect_equal(n1(ss_repeated_measures(delta = 5, sd = 12, rho = 0.6)),
               n1(ss_rct_continuous(delta = 5, sd = 12, analysis = "ancova", rho = 0.6)))
  expect_equal(n1(ss_repeated_measures(delta = 5, sd = 12, rho = 0.6, analysis = "change")),
               n1(ss_rct_continuous(delta = 5, sd = 12, analysis = "change", rho = 0.6)))
  expect_equal(n1(ss_repeated_measures(delta = 5, sd = 12, baseline = 0, followup = 1)), n1(ss_two_means(delta = 5, sd = 12)))
  more <- ss_repeated_measures(delta = 5, sd = 12, followup = 4, rho = 0.6)
  expect_lt(n1(more), n1(ss_repeated_measures(delta = 5, sd = 12, followup = 1, rho = 0.6)))
})

test_that("stepped wedge variance matches a direct GLS calculation", {
  gls_var <- function(X, s2, t2) {
    Tn <- ncol(X)
    Vi <- solve(diag(s2, Tn) + t2)
    info <- Reduce(`+`, lapply(seq_len(nrow(X)), function(i) {
      Z <- cbind(diag(Tn), X[i, ])
      t(Z) %*% Vi %*% Z
    }))
    solve(info)[Tn + 1, Tn + 1]
  }
  for (d in list(c(4, 3, 1), c(3, 2, 2), c(5, 1, 1))) {
    X <- .sw_design(d[1], d[2], d[3])
    expect_equal(.sw_var(X, 2.5, 0.4), gls_var(X, 2.5, 0.4), tolerance = 1e-10)
  }
  x <- ss_stepped_wedge(delta = 5, sd = 15, icc = 0.05, cluster_size = 20, steps = 4)
  expect_equal(x$extra$clusters, 12)
  expect_gte(x$power, 0.8)
  expect_lt(ss_stepped_wedge(delta = 5, sd = 15, icc = 0.05, cluster_size = 20, steps = 4, clusters_per_step = 2, power = NULL)$power, 0.8)
  m <- ss_stepped_wedge(delta = 5, sd = 15, icc = 0.05, steps = 4, clusters_per_step = 2)
  expect_equal(m$extra$cluster_size, 21)
  expect_output(print(x), "Answer: 1,200 participants; 12 clusters")
  expect_error(ss_stepped_wedge(delta = 5, sd = 15, icc = 0.5, steps = 1, clusters_per_step = 1, power = 0.99), "cannot reach")
})

test_that("criterion and compromise analyses solve for alpha", {
  x <- ss_two_means(delta = 5, sd = 12, n = 60, power = NULL)
  cr <- ss_criterion(x, power = 0.8)
  expect_equal(stats::power.t.test(n = 60, delta = 5, sd = 12, sig.level = cr$alpha)$power, 0.8, tolerance = 1e-6)
  cp <- ss_compromise(x, q = 2)
  expect_equal((1 - cp$power) / cp$alpha, 2, tolerance = 1e-6)
  expect_output(print(cr), "Criterion: compute required alpha")
  expect_s3_class(ss_power_analysis(ss_anova(f = 0.25, k = 3), "criterion", n = 40), "ss_analysis")
  s <- ss_power_analysis(ss_anova(f = 0.25, k = 3), "sensitivity", n = 40)
  expect_equal(s$solved_for, "effect")
  expect_equal(ss_power_analysis(ss_chisq(w = 0.3), "post_hoc", n = 80)$solved_for, "power")
  expect_error(ss_criterion(ss_prevalence(p = 0.2, d = 0.05)), "power-based")
})

test_that("effect sizes and conventions match Cohen (1988)", {
  expect_equal(es_conventions("f", "medium"), 0.25)
  expect_equal(es_conventions("w", "large"), 0.5)
  expect_equal(es_d(15, 10, 10), 0.5)
  expect_equal(es_h(0.5, 0.3), 2 * asin(sqrt(0.5)) - 2 * asin(sqrt(0.3)))
  expect_equal(es_f2(0.2), 0.25)
  expect_equal(es_f(c(10, 12, 15), 6), stats::sd(c(10, 12, 15)) * sqrt(2 / 3) / 6)
  expect_equal(n1(ss_anova(f = "medium", k = 3)), n1(ss_anova(f = 0.25, k = 3)))
  expect_equal(n1(ss_anova(means = c(10, 12, 15), sd = 6)), n1(ss_anova(f = es_f(c(10, 12, 15), 6), k = 3)))
})
