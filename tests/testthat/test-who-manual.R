# All 23 worked examples of Lwanga & Lemeshow (1991)
n1 <- function(x) unname(x$n[1])

test_that("one-sample situations (Examples 1-8)", {
  expect_equal(n1(ss_prevalence(p = 0.20, d = 0.05)), 246)
  expect_equal(n1(ss_prevalence(p = 0.20, d = 0.05, conf = 0.90, rounding = "nearest")), 173)
  expect_equal(n1(ss_prevalence(p = 0.50, d = 0.10, rounding = "nearest")), 96)
  expect_equal(n1(ss_prevalence(p = 0.50, d = 0.10, deff = 2, rounding = "nearest")), 192)
  expect_equal(n1(ss_prevalence(p = 0.50, rel = 0.10, rounding = "nearest")), 384)
  expect_equal(n1(ss_prevalence(p = 0.50, rel = 0.10, conf = 0.90, rounding = "nearest")), 271)
  # Table 2a rounds to the nearest whole number
  expect_equal(n1(ss_prevalence(p = 0.25, rel = 0.05, rounding = "nearest")), 4610)
  expect_equal(n1(ss_prevalence(p = 0.30, rel = 0.05, rounding = "nearest")), 3585)
  expect_equal(n1(ss_prevalence(p = 0.35, rel = 0.05, rounding = "nearest")), 2854)
  expect_equal(n1(ss_prevalence(p = 0.40, rel = 0.05, rounding = "nearest")), 2305)
  expect_equal(n1(ss_prevalence_test(p0 = 0.50, pa = 0.40, sides = 1, power = 0.9)), 211)
  expect_equal(n1(ss_prevalence_test(p0 = 0.25, pa = 0.20, sides = 1, power = 0.9)), 601)
  expect_equal(n1(ss_prevalence_test(p0 = 0.70, pa = 0.60, sides = 2, power = 0.9)), 233)
  expect_equal(n1(ss_prevalence_test(p0 = 0.40, pa = 0.45, sides = 2, power = 0.9)), 1022)
})

test_that("two-sample situations (Examples 9-13)", {
  expect_equal(n1(ss_two_props_precision(0.5, 0.5, d = 0.05)), 769)
  # WHO uses V rounded to 0.46; the exact V = 0.4576 gives 704
  expect_equal(n1(ss_two_props_precision(0.4, 0.32, d = 0.05)), 704)
  expect_equal(ceiling(1.959964^2 * 0.46 / 0.05^2), 707)
  expect_equal(n1(ss_two_props(0.05, 0.15, sides = 1, power = 0.9)), 153)
  expect_equal(n1(ss_two_props(0.60, 0.50, sides = 2, power = 0.9)), 519)
  # WHO Table 5f used z rounded to 3 decimals; exact z gives 45,752
  x13 <- ss_two_props(0.0005, 0.0002, sides = 1, power = 0.8, method = "arcsine")
  expect_equal(n1(x13), 45752)
  expect_lt(abs(n1(x13) - 45770) / 45770, 0.001)
})

test_that("case-control studies (Examples 14-15)", {
  expect_equal(n1(ss_casecontrol_precision(or = 2, p0 = 0.30, rel = 0.25)), 408)
  expect_equal(n1(ss_casecontrol(or = 2, p0 = 0.30, power = 0.8, method = "who")), 130)
  expect_equal(n1(ss_casecontrol(or = 2, p0 = 0.30, power = 0.8, method = "fleiss")), 141)
})

test_that("cohort studies (Examples 16-17)", {
  expect_equal(n1(ss_cohort_precision(rr = 2, p0 = 0.20, rel = 0.5)), 44)
  expect_equal(n1(ss_cohort(rr = 0.5, p0 = 0.35, power = 0.9)), 131)
})

test_that("lot quality assurance sampling (Examples 18-19)", {
  expect_equal(n1(ss_lqas(p = 0.10, d_star = 2, N = 2500)), 61)
  x <- ss_lqas_rule(p0 = 0.5, pa = 0.1, power = 0.9)
  expect_equal(n1(x), 10)
  expect_equal(x$extra$d_star, 2)
  expect_gt(x$extra$exact_alpha, 0.05)
  xe <- ss_lqas_rule(p0 = 0.5, pa = 0.1, power = 0.9, method = "exact")
  expect_lte(xe$extra$exact_alpha, 0.05)
  expect_gte(xe$power, 0.9)
})

test_that("incidence-rate studies (Examples 20-23)", {
  expect_equal(n1(ss_rate_precision(rel = 0.10)), 385)
  expect_equal(n1(ss_rate_test(0.4, 0.5, sides = 1, power = 0.9)), 169)
  expect_equal(n1(ss_rate_test(0.4, 0.5, sides = 1, power = 0.9, unit = "person-time")), 379)
  expect_equal(n1(ss_two_rates(0.25, 0.10)), 23)
  expect_equal(n1(ss_two_rates(0.25, 0.10, duration = 5)), 65)
})
