test_that("method comparison covers the WHO variant", {
  m <- ss_compare_methods(ss_casecontrol(or = 2, p0 = 0.3))
  expect_equal(m$n_total[m$method == "who"], 260)
  expect_equal(m$n_total[m$method == "fleiss"], 282)
})

test_that("checks flag what a reviewer would", {
  ck <- ss_check(ss_casecontrol(or = 6, p0 = 0.3, sides = 1))
  expect_true(any(grepl("one-sided", ck$message)))
  expect_true(any(grepl("large effect", ck$message)))
  expect_true(any(grepl("loss to follow-up", ss_check(ss_rct_binary(p_control = 0.3, p_treatment = 0.2))$message)))
})

test_that("audit explains reported numbers", {
  expect_equal(ss_audit(250, ss_two_props, p1 = 0.25, p2 = 0.15)$verdict, "consistent")
  expect_equal(ss_audit(130, ss_casecontrol, or = 2, p0 = 0.3)$verdict, "explainable")
  a <- ss_audit(160, ss_two_props, p1 = 0.25, p2 = 0.15)
  expect_equal(a$verdict, "smaller than required")
  expect_lt(a$power_at_reported, 0.7)
})

test_that("simulation agrees with the formulas", {
  v1 <- ss_verify_sim(ss_two_props(0.15, 0.25), nsim = 4000)
  expect_true(v1$agree)
  v2 <- ss_verify_sim(ss_two_means(delta = 3, sd = 8), nsim = 4000)
  expect_true(v2$agree)
  v3 <- ss_verify_sim(ss_rct_binary(p_control = 0.25, p_treatment = 0.15, method = "fleiss_cc"), nsim = 4000)
  expect_true(v3$agree)
  s <- ss_simulate(function(n) rnorm(n, 0.5), function(d) t.test(d)$p.value, n = 30, nsim = 200)
  expect_gt(s$power, 0.6)
})

test_that("uncertainty analysis", {
  x <- ss_rct_continuous(delta = 5, sd = 12, dropout = 0.1)
  u <- ss_uncertainty(x, sd = dist_uniform(10, 15), delta = dist_triangular(4, 5, 6), nsim = 100)
  expect_equal(u$nsim, 100)
  expect_true(u$quantiles["p80"] >= u$quantiles["median"])
  # the SD range (10-15) moves n more than the effect range (4-6)
  expect_equal(u$tornado$input[1], "sd")
  # reproducible with the seed
  u2 <- ss_uncertainty(x, sd = dist_uniform(10, 15), delta = dist_triangular(4, 5, 6), nsim = 100)
  expect_equal(u$draws$n_required, u2$draws$n_required)
  cl <- ss_rct_cluster(ss_rct_binary(p_control = 0.3, p_treatment = 0.2), cluster_size = 25, icc = 0.02)
  uc <- ss_uncertainty(cl, icc = dist_uniform(0.01, 0.05), nsim = 50)
  expect_true(all(!is.na(uc$draws$n_required)))
  d <- dist_from_ci(0.25, 0.18, 0.33, type = "beta")
  expect_equal(d$q(0.5), 0.25, tolerance = 0.01)
})

test_that("assurance matches the closed form for a normal prior", {
  xz <- ss_rct_continuous(delta = 5, sd = 12, method = "z")
  a <- ss_assurance(xz, prior = dist_normal(5, 2.5), nsim = 4000)
  se <- 12 * sqrt(2 / xz$n_unadjusted[2])
  cf <- pnorm((5 - qnorm(0.975) * se) / sqrt(se^2 + 2.5^2))
  expect_equal(a$assurance, unname(cf), tolerance = 0.005)
  expect_lt(a$assurance, a$power_at_assumed)
  # posterior success with a vague prior reproduces the frequentist one-sided rule
  p <- ss_assurance(xz, prior = dist_normal(5, 2.5), success = "posterior", threshold = 0.975, nsim = 2000)
  expect_equal(p$oc[["type1"]], 0.025, tolerance = 1e-3)
  b <- ss_bayes_n(xz, prior = dist_normal(5, 2), assurance = 0.7, nsim = 400)
  expect_gte(b$assurance, 0.7)
  expect_error(ss_bayes_n(xz, prior = dist_normal(5, 5), assurance = 0.9, nsim = 200), "out of reach")
})

test_that("Bayesian precision criteria", {
  acc <- ss_bayes_precision("proportion", len = 0.1, criterion = "ACC")$n
  alc <- ss_bayes_precision("proportion", len = 0.1, criterion = "ALC")$n
  woc <- ss_bayes_precision("proportion", len = 0.1, criterion = "WOC")$n
  # ALC close to the analytic approximation 4 z^2 (pi/8)^2 / l^2 - 2
  expect_lt(abs(alc - (4 * qnorm(0.975)^2 * (pi / 8)^2 / 0.01 - 2)), 3)
  # WOC close to the frequentist worst case
  expect_lt(abs(woc - 385), 6)
  expect_true(alc < acc && acc < woc)
  expect_equal(ss_bayes_precision("mean", len = 4, sd = 10, prior_n = 0)$n, ss_round(4 * qnorm(0.975)^2 * 100 / 16))
})

test_that("design optimisation", {
  cand <- ss_candidates(rr = 2, risk_unexposed = 0.05, exposure_prevalence = 0.2)
  expect_equal(attr(cand, "conversion")$or, rr_to_or(2, 0.05))
  cmp <- ss_compare_designs(cand, costs = ss_costs(per_participant = 50), budget = 60000)
  expect_equal(cmp$rank, seq_len(nrow(cmp)))
  expect_true(all(diff(cmp$cost) >= 0))
  r <- ss_optimal_ratio(ss_rct_continuous(delta = 5, sd = 12), costs = c(400, 100))
  expect_equal(r$best$ratio, 0.5, tolerance = 0.05)
  oc <- ss_optimal_cluster(icc = 0.05, cost_cluster = 2000, cost_person = 50)
  expect_equal(oc$m, sqrt(2000 * 0.95 / (50 * 0.05)))
  co <- ss_coprimary(ss_rct_binary(p_control = 0.3, p_treatment = 0.2), ss_rct_continuous(delta = 4, sd = 12))
  expect_gte(attr(co, "joint_power"), 0.8)
})
