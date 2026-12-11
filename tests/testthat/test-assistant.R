test_that("ss_which picks the right function and explains why", {
  expect_equal(ss_which(design = "case-control")$fun, "ss_casecontrol")
  expect_equal(ss_which(design = "case-control", aim = "estimate")$fun, "ss_casecontrol_precision")
  expect_equal(ss_which(design = "survey")$fun, "ss_prevalence")
  expect_equal(ss_which(design = "cohort", outcome = "rate")$fun, "ss_two_rates")
  expect_equal(ss_which(design = "trial", outcome = "mean", aim = "noninferiority")$fun, "ss_rct_continuous")
  expect_equal(ss_which(design = "trial", outcome = "time to event")$fun, "ss_rct_survival")
  expect_equal(ss_which(outcome = "mean", paired = TRUE)$fun, "ss_paired_means")
  expect_equal(ss_which(outcome = "proportion", groups = 2)$fun, "ss_two_props")
  expect_equal(ss_which(design = "lqas", aim = "test")$fun, "ss_lqas_rule")
  r <- ss_which(outcome = "proportion", groups = 2, fixed_n = TRUE)
  expect_match(r$call, "power = NULL")
  expect_true(length(r$reasons) >= 2)
  expect_s3_class(ss_designs(), "data.frame")
})

test_that("the wizard runs with scripted answers", {
  answers <- list("Randomised trial", "Yes/no (proportion)", "Show a difference (superiority)", "No",
                  "No, calculate it", 0.25, 0.15, "superiority", "", "", "auto", 0.8, 1, 0.1, "wound infection")
  i <- 0
  ask <- function(prompt, choices = NULL, default = NULL) { i <<- i + 1; answers[[i]] }
  out <- utils::capture.output(x <- ss_wizard(ask = ask))
  expect_equal(unname(x$n), c(278, 278))
})

test_that("input helpers", {
  expect_equal(sd_from_se(1.5, 100), 15)
  expect_equal(sd_from_ci(118, 126, n = 100), 4 * 10 / qnorm(0.975), tolerance = 1e-8)
  expect_equal(p_from_or(2, 0.3), 0.6 / 1.3, tolerance = 1e-10)
  expect_equal(or_from_props(p_from_or(2.5, 0.2), 0.2), 2.5, tolerance = 1e-10)
  expect_equal(rr_to_or(1, 0.3), 1)
  expect_equal(hr_from_medians(18, 12), 2 / 3)
  expect_gt(pilot_sd(10, 20), 10)
  expect_equal(d_to_raw(0.5, 12), 6)
})

test_that("explain prints the substituted formula", {
  out <- utils::capture.output(ss_explain(ss_prevalence(p = 0.2, d = 0.05)))
  expect_true(any(grepl("245.85", out)))
})

test_that("book aliases reproduce the chapter's numbers", {
  expect_equal(yamane(12000, 0.05), 388)
  expect_equal(sscal_oneprop_precision_based(0.1, 0.02, "absolute", 0.95, 1500), 549)
  expect_equal(sscal_oneprop_precision_based(0.1, 0.2, "relative", 0.95), 865)
  expect_equal(sscal_oneprop_power_based(0.3, 0.38, 1, 0.95, 0.85), 247)
  expect_equal(sscal_twoprop_precision_based(0.5, 0.5, 0.05), 769)
  expect_equal(sscal_twoprop_power_based(0.15, 0.25, 1, 0.95, 0.8), 197)
  expect_equal(CC_odds_ratio(0.4, 2.5, 0.2), 651)
  expect_equal(CC_odds_ratio_test(0.25, 2.5, 1, 0.95, 0.9), 92)
  expect_equal(cohort_RR_SS(0.12, 3, 0.3), 276)
  expect_equal(C_relative_risk_test(0.1, 1.8, 2, 0.95, 0.8), 295)
  expect_equal(who_incidence_rate(0.15, 0.9), 121)
  expect_equal(who_two_incidence(0.18, 0.08, 1, 2, 0.95, 0.8), 205)
  expect_equal(who_mean_absolute(450, 100), 78)
  expect_equal(who_mean_relative(11, 1.5, 0.05), 29)
  expect_equal(who_mean_test(6000, 7000, 1800, 2, 0.95, 0.9), 35)
  expect_equal(who_two_mean_absolute(1.4, 1.6, 0.5), 70)
  expect_equal(who_two_mean_test(8, 5, 6, 6, 2, 0.95, 0.8), 63)
  expect_equal(freedman_nev(1.5, 0.05, 0.85, 2), 225)
})
