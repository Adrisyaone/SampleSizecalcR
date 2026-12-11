# Worked examples in the Biostatistics with R sample size chapter
n1 <- function(x) unname(x$n[1])

test_that("prevalence examples", {
  expect_equal(n1(ss_yamane(12000, 0.05)), 388)
  expect_equal(n1(ss_prevalence(p = 0.10, d = 0.02)), 865)
  expect_equal(n1(ss_prevalence(p = 0.10, d = 0.02, N = 1500)), 549)
  expect_equal(n1(ss_prevalence_test(0.30, 0.38, sides = 1, power = 0.85)), 247)
  expect_equal(n1(ss_prevalence_test(0.70, 0.80, sides = 2, power = 0.90)), 200)
})

test_that("two proportions, case-control and cohort examples", {
  expect_equal(n1(ss_two_props_precision(0.5, 0.5, d = 0.05)), 769)
  expect_equal(n1(ss_two_props(0.15, 0.25, sides = 1, power = 0.8)), 197)
  expect_equal(n1(ss_casecontrol_precision(or = 2.5, p0 = 0.40, rel = 0.20)), 651)
  expect_equal(n1(ss_casecontrol(or = 2.5, p0 = 0.25, sides = 1, power = 0.9)), 92)
  expect_equal(n1(ss_cohort_precision(rr = 3, p0 = 0.12, rel = 0.30)), 276)
  expect_equal(n1(ss_cohort(rr = 1.8, p0 = 0.10, power = 0.8)), 295)
})

test_that("rates, means and survival examples", {
  expect_equal(n1(ss_rate_precision(rel = 0.15, conf = 0.90)), 121)
  expect_equal(n1(ss_two_rates(0.18, 0.08, unit = "person-time")), 205)
  expect_equal(n1(ss_mean_precision(sd = 450, d = 100)), 78)
  expect_equal(n1(ss_mean_precision(sd = 1.5, rel = 0.05, mean = 11)), 29)
  expect_equal(n1(ss_mean_test(6000, 7000, sd = 1800, power = 0.9, method = "z")), 35)
  expect_equal(n1(ss_mean_test(6000, 7000, sd = 1800, power = 0.9)), 37)
  expect_equal(n1(ss_two_means_precision(1.4, 1.6, d = 0.5)), 70)
  expect_equal(n1(ss_two_means(mu1 = 8, mu2 = 5, sd = 6, method = "z")), 63)
  expect_equal(n1(ss_two_means(mu1 = 8, mu2 = 5, sd = 6)), 64)
  expect_equal(n1(ss_survival(hr = 1.5, power = 0.85, method = "freedman")), 225)
  expect_equal(n1(ss_survival(hr = 1.5, power = 0.85, method = "freedman", p_event = c(0.55, 0.75))), 173)
})
