test_that("proportions accept 0.2 and \"20%\" and reject bad values with a hint", {
  expect_equal(ss_prevalence(p = "20%", d = "5%")$n_total, ss_prevalence(p = 0.2, d = 0.05)$n_total)
  expect_error(ss_prevalence(p = 20, d = 0.05), "Did you mean 0.2")
  expect_error(ss_prevalence(p = 0, d = 0.05), "between 0 and 1")
  expect_error(ss_two_props(0.2, 0.2), "must differ")
})

test_that("exactly one quantity is solved for", {
  expect_error(ss_two_props(0.2, 0.3, n = 100), "Leave exactly one")
  expect_error(ss_two_props(0.2, NULL, power = NULL), "Leave exactly one")
})

test_that("design-specific checks", {
  expect_error(ss_cohort(rr = 5, p0 = 0.3), "below 1")
  expect_error(ss_rct_binary(p_control = 0.8, p_treatment = 0.6, hypothesis = "noninferiority", margin = 0.1), "crosses the margin")
  expect_error(ss_rct_continuous(delta = 6, sd = 10, hypothesis = "equivalence", margin = 5), "outside")
  expect_error(ss_rct_cluster(ss_rct_binary(p_control = 0.3, p_treatment = 0.2), clusters = 3, icc = 0.05), "cannot reach")
  expect_warning(ss_prevalence(p = 0.04, d = 0.05), "as wide as")
})
