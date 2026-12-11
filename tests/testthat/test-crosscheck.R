test_that("agrees with stats::power.prop.test and power.t.test", {
  for (pp in list(c(0.15, 0.25), c(0.5, 0.65), c(0.05, 0.12))) {
    ref <- ceiling(stats::power.prop.test(p1 = pp[1], p2 = pp[2], power = 0.8)$n)
    expect_equal(unname(ss_two_props(pp[1], pp[2], power = 0.8)$n[1]), ref)
  }
  for (d in c(2, 5, 8)) {
    ref <- ceiling(stats::power.t.test(delta = d, sd = 10, power = 0.9)$n)
    expect_equal(unname(ss_two_means(delta = d, sd = 10, power = 0.9)$n[1]), ref)
    expect_equal(unname(ss_rct_continuous(delta = d, sd = 10, power = 0.9)$n[1]), ref)
    ref1 <- ceiling(stats::power.t.test(delta = d, sd = 10, power = 0.9, type = "one.sample")$n)
    expect_equal(unname(ss_mean_test(0, d, sd = 10, power = 0.9)$n[1]), ref1)
  }
  pw <- stats::power.t.test(n = 40, delta = 5, sd = 10)$power
  expect_equal(ss_two_means(delta = 5, sd = 10, n = 40, power = NULL)$power, pw, tolerance = 1e-6)
})

test_that("agrees with epiR", {
  skip_if_not_installed("epiR")
  cc <- epiR::epi.sscc(OR = 2.5, p1 = NA, p0 = 0.25, n = NA, power = 0.90, r = 1,
                       sided.test = 1, conf.level = 0.95, method = "unmatched", fleiss = FALSE)
  expect_equal(unname(ss_casecontrol(or = 2.5, p0 = 0.25, sides = 1, power = 0.9)$n[1]), cc$n.case)
  co <- epiR::epi.sscohortc(irexp1 = 0.18, irexp0 = 0.10, n = NA, power = 0.80, r = 1,
                            sided.test = 2, conf.level = 0.95)
  expect_equal(unname(ss_cohort(rr = 1.8, p0 = 0.10, power = 0.8)$n[1]), co$n.exp1)
})

test_that("agrees with pwr for the arcsine method", {
  skip_if_not_installed("pwr")
  h <- pwr::ES.h(0.3, 0.2)
  ref <- ceiling(pwr::pwr.2p.test(h = h, power = 0.8)$n)
  expect_equal(unname(ss_two_props(0.3, 0.2, power = 0.8, method = "arcsine")$n[1]), ref)
})

test_that("randomised trial designs match textbook formulas", {
  # non-inferiority, binary: (1.96 + 0.8416)^2 * 0.32 / 0.01 = 251.2
  expect_equal(unname(ss_rct_binary(p_control = 0.8, p_treatment = 0.8, hypothesis = "noninferiority", margin = 0.1)$n[1]), 252)
  # equivalence, binary, TOST with zero difference: (1.645 + 1.2816)^2 * 0.32 / 0.01 = 274.1
  expect_equal(unname(ss_rct_binary(p_control = 0.8, p_treatment = 0.8, hypothesis = "equivalence", margin = 0.1)$n[1]), 275)
  # Schoenfeld events for HR 0.7: 4 (1.96 + 0.8416)^2 / log(0.7)^2 = 246.8
  expect_equal(unname(ss_rct_survival(hr = 0.7)$n[1]), 247)
  # ANCOVA reduces the variance by 1 - rho^2
  a <- ss_rct_continuous(delta = 5, sd = 12, analysis = "ancova", rho = 0.5, method = "z")
  z <- ss_rct_continuous(delta = 5, sd = 12, method = "z")
  expect_equal(a$n_raw[1], z$n_raw[1] * 0.75, tolerance = 1e-8)
})
