test_that("n rises as precision narrows, power rises or alpha falls", {
  ns <- sapply(c(0.07, 0.05, 0.03), function(d) ss_prevalence(p = 0.3, d = d)$n_total)
  expect_true(all(diff(ns) > 0))
  ns <- sapply(c(0.7, 0.8, 0.9), function(pw) ss_two_props(0.2, 0.3, power = pw)$n_total)
  expect_true(all(diff(ns) > 0))
  ns <- sapply(c(0.1, 0.05, 0.01), function(a) ss_two_means(delta = 3, sd = 8, alpha = a)$n_total)
  expect_true(all(diff(ns) > 0))
})

test_that("solving for n then power gives at least the target", {
  designs <- list(
    ss_two_props(0.15, 0.25), ss_casecontrol(or = 2, p0 = 0.3, ratio = 2),
    ss_cohort(rr = 1.5, p0 = 0.2), ss_two_means(delta = 3, sd = 8),
    ss_rate_test(0.4, 0.5), ss_two_rates(0.25, 0.1, duration = 5),
    ss_prevalence_test(0.5, 0.4), ss_rct_binary(p_control = 0.3, p_treatment = 0.2, ratio = 2),
    ss_rct_continuous(delta = 4, sd = 10), ss_survival(hr = 0.7, p_event = 0.5))
  for (x in designs) {
    ref <- x$extra$n_ref %||% 1
    p <- update(x, n = unname(x$n_unadjusted[ref]), power = NULL, .adjust = FALSE)$power
    expect_gte(p, 0.8 - 1e-6)
  }
})

test_that("the smallest detectable effect leads back to the same n", {
  x <- ss_casecontrol(p0 = 0.3, n = 200, or = NULL)
  back <- ss_casecontrol(or = x$effect$value, p0 = 0.3)
  expect_equal(unname(back$n_raw[1]), 200, tolerance = 1e-4)
  y <- ss_two_means(sd = 10, n = 50, delta = NULL)
  back <- ss_two_means(delta = y$effect$value, sd = 10)
  expect_equal(unname(back$n_raw[1]), 50, tolerance = 1e-4)
})

test_that("scenario rows equal direct calls", {
  sc <- ss_scenarios(ss_prevalence, p = c(0.1, 0.3), d = c(0.03, 0.05), nonresponse = 0.1)
  for (i in seq_len(nrow(sc))) {
    direct <- ss_prevalence(p = sc$p[i], d = sc$d[i]) |> ss_adjust(nonresponse = 0.1)
    expect_equal(sc$n_total[i], direct$n_total)
  }
  sc2 <- ss_scenarios(ss_two_means, delta = c(3, 4, 5), sd = 8, alpha = c(0.05, 0.01),
                      power = c(0.8, 0.9), dropout = 0.15, feasible = ss_feasible(max_total = 300))
  expect_equal(sc2$n_total, c(266, 152, 100, 396, 226, 146, 356, 204, 130, 504, 286, 184))
  expect_equal(sum(sc2$feasible), 9)
})

test_that("adjustments are applied in order and recorded", {
  x <- ss_prevalence(p = 0.2, d = 0.05) |> ss_adjust(N = 5000, deff = 2, nonresponse = 0.1)
  expect_equal(vapply(x$adjustments, function(a) a$type, ""), c("fpc", "deff", "nonresponse"))
  expect_equal(unname(x$n), ceiling(ceiling(ceiling(fpc(246, 5000)) * 2) / 0.9))
  expect_equal(deff_cluster(20, 0.05), 1.95)
  expect_error(ss_adjust(ss_two_props(0.1, 0.2, n = 100, power = NULL), dropout = 0.1))
})

test_that("rounding options", {
  expect_equal(ss_round(384.16), 385)
  expect_equal(ss_round(384.16, "nearest"), 384)
  expect_equal(ss_round(246), 246)
  withr_old <- options(SampleSizeCalcR.round = "nearest")
  on.exit(options(withr_old))
  expect_equal(unname(ss_prevalence(p = 0.5, d = 0.1)$n), 96)
})
