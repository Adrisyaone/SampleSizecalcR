# Zhong B. How to calculate sample size in randomized controlled trial?
# J Thorac Dis. 2009;1(1):51-4. Two worked examples, each under four hypotheses.
# Zhong rounds z(0.80) to 0.845 and, for binary outcomes, uses the control
# arm's variance 2p(1 - p) for both arms, so his answers can differ from the
# package's by a participant or two. Example 2 states SD = 8 but computes with 6;
# its clinical-superiority answer (112) is an arithmetic slip (the formula gives
# 446-447 with SD 6).

zab <- qnorm(0.95) + qnorm(0.80)

test_that("superiority by a margin: binary outcome (Zhong example 1)", {
  # mirtazapine 58% vs sertraline 40%, margin 10 points, one-sided alpha 0.05
  x <- ss_rct_binary(p_control = 0.40, p_treatment = 0.58, hypothesis = "superiority_margin",
                     margin = 0.10, alpha = 0.05)
  by_hand <- zab^2 * (0.40 * 0.60 + 0.58 * 0.42) / (0.18 - 0.10)^2
  expect_equal(unname(x$n_raw[2]), by_hand, tolerance = 1e-9)
  expect_equal(unname(x$n), c(468, 468))         # Zhong: 466 with the control-arm variance only
  expect_gte(x$power, 0.80)
  expect_identical(x$sides, 1)
  expect_identical(.hyp_label(x$inputs$hypothesis), "superiority by a margin")
  expect_identical(.formula_keys(x), "sm_binary")
})

test_that("superiority by a margin: continuous outcome (Zhong example 2)", {
  # difference 4 mm Hg, margin 3, SD 6 (the value Zhong's arithmetic uses)
  z <- ss_rct_continuous(delta = 4, sd = 6, hypothesis = "superiority_margin", margin = 3,
                         alpha = 0.05, method = "z")
  expect_equal(unname(z$n_raw[2]), 2 * zab^2 * 36 / (4 - 3)^2, tolerance = 1e-6)
  expect_equal(unname(z$n), c(446, 446))         # Zhong's rounded z gives 447; he printed 112
  t <- ss_rct_continuous(delta = 4, sd = 6, hypothesis = "superiority_margin", margin = 3, alpha = 0.05)
  expect_gte(unname(t$n[2]), unname(z$n[2]))
  expect_identical(.formula_keys(z), "sm_means")
})

test_that("Zhong's superiority and non-inferiority examples are reproduced", {
  # statistical superiority, arcsine (Zhong 121 with rounded z) and Fleiss
  expect_equal(unname(ss_rct_binary(0.40, 0.58, method = "arcsine")$n[2]), 120)
  expect_equal(unname(ss_rct_binary(0.40, 0.58)$n[2]), 120)
  expect_equal(unname(ss_rct_continuous(delta = 4, sd = 6, method = "z")$n[2]), 36)
  # non-inferiority assuming no true difference, one-sided alpha 0.05 (Zhong 298 and 50)
  expect_equal(unname(ss_rct_binary(0.40, 0.40, hypothesis = "noninferiority", margin = 0.10, alpha = 0.05)$n[2]), 297)
  expect_equal(unname(ss_rct_continuous(delta = 0, sd = 6, hypothesis = "noninferiority", margin = 3,
                                        alpha = 0.05, method = "z")$n[2]), 50)
})

test_that("Zhong's equivalence formula is underpowered for two one-sided tests, so it is not used", {
  # Zhong: N = 2 p(1 - p) (z(1-a/2) + z(1-b))^2 / M^2 = 378 and 63; TOST needs z(1-a) + z(1-b/2)
  b <- ss_rct_binary(0.40, 0.40, hypothesis = "equivalence", margin = 0.10)
  m <- ss_rct_continuous(delta = 0, sd = 6, hypothesis = "equivalence", margin = 3, method = "z")
  expect_equal(unname(b$n[2]), 412)
  expect_equal(unname(m$n[2]), 69)
  expect_lt(ss_rct_binary(0.40, 0.40, hypothesis = "equivalence", margin = 0.10, n = 378, power = NULL)$power, 0.76)
  expect_lt(ss_rct_continuous(delta = 0, sd = 6, hypothesis = "equivalence", margin = 3, method = "z",
                              n = 63, power = NULL)$power, 0.76)
})

test_that("superiority by a margin: defaults, names, direction and errors", {
  x <- ss_rct_binary(0.40, 0.58, hypothesis = "superiority_margin", margin = 0.10)
  expect_equal(x$alpha, 0.025)
  expect_identical(x$sides, 1)
  expect_equal(ss_rct_binary(0.40, 0.58, hypothesis = "clinical_superiority", margin = 0.10)$n, x$n)
  expect_equal(ss_rct_binary(0.40, 0.58, hypothesis = "clinical superiority", margin = 0.10)$n, x$n)
  # lower is better: the same trial with the outcome reversed
  expect_equal(unname(ss_rct_binary(0.60, 0.42, hypothesis = "superiority_margin", margin = 0.10,
                                    higher_better = FALSE)$n), unname(x$n))
  expect_error(ss_rct_binary(0.40, 0.45, hypothesis = "superiority_margin", margin = 0.10), "does not exceed the margin")
  expect_error(ss_rct_continuous(delta = 2, sd = 6, hypothesis = "superiority_margin", margin = 3), "does not exceed the margin")
  expect_error(ss_rct_binary(0.40, 0.58, hypothesis = "superiority_margin"), "margin")
  expect_error(ss_rct_binary(0.40, hypothesis = "superiority_margin", margin = 0.1, n = 100), "Solve for n or power")
  # a larger margin needs more participants; solving for power returns the target
  y <- ss_rct_continuous(delta = 5, sd = 10, hypothesis = "superiority_margin", margin = 1)
  expect_lt(unname(y$n[2]), unname(ss_rct_continuous(delta = 5, sd = 10, hypothesis = "superiority_margin", margin = 2)$n[2]))
  p <- ss_rct_continuous(delta = 5, sd = 10, hypothesis = "superiority_margin", margin = 1, n = y$n[2], power = NULL)$power
  expect_gte(p, 0.80)
})

test_that("crossover: superiority by a margin is non-inferiority shifted by twice the margin", {
  # both are one-sided tests on the same scale: d - M (superiority) equals (d - 2M) + M (non-inferiority)
  sm <- ss_crossover(delta = 6, sd_within = 5, hypothesis = "superiority_margin", margin = 2)
  ni <- ss_crossover(delta = 2, sd_within = 5, hypothesis = "noninferiority", margin = 2)
  expect_equal(sm$n, setNames(ni$n, names(sm$n)))
  expect_error(ss_crossover(delta = 1, sd_within = 5, hypothesis = "superiority_margin", margin = 2), "does not exceed")
})

test_that("superiority by a margin is reported, checked and recommended", {
  x <- ss_rct_binary(0.40, 0.58, hypothesis = "superiority_margin", margin = 0.10, alpha = 0.05)
  txt <- unclass(ss_write(x))
  expect_match(txt, "superiority by a margin")
  expect_match(txt, "superiority margin of 10 percentage points")
  expect_match(txt, "one-sided significance level of 5%")
  expect_match(unclass(ss_write(ss_rct_continuous(delta = 4, sd = 6, hypothesis = "superiority_margin", margin = 3))),
               "superiority margin of 3")
  expect_true(any(grepl("margin was chosen", ss_check(x)$message)))
  expect_equal(ss_which(design = "trial", outcome = "proportion", aim = "superiority_margin")$fun, "ss_rct_binary")
  expect_equal(ss_which(design = "trial", outcome = "mean", aim = "clinical superiority")$fun, "ss_rct_continuous")
  expect_equal(ss_which(design = "trial", outcome = "mean", aim = "superiority")$fun, "ss_rct_continuous")
  expect_error(ss_which(design = "trial", outcome = "survival", aim = "superiority_margin"), "hazard ratio")
  expect_true("sm_binary" %in% names(ss_formula("ss_rct_binary")))
  expect_true("sm_means" %in% names(ss_formula("ss_rct_continuous")))
})

test_that("the app offers superiority by a margin where it applies", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  h <- new.env()
  sys.source(system.file("app", "R", "helpers.R", package = "SampleSizeCalcR"), envir = h)
  expect_true("superiority_margin" %in% h$start_fields("trial", "proportion")$aim_choices)
  expect_true("superiority_margin" %in% h$start_fields("trial", "mean")$aim_choices)
  expect_false("superiority_margin" %in% h$start_fields("trial", "survival")$aim_choices)
  expect_true("superiority_margin" %in% h$arg_rules$ss_rct_binary$margin$values)
})

test_that("Zhong's delta0 is accepted as another name for the margin", {
  m <- ss_rct_binary(0.40, 0.58, hypothesis = "superiority_margin", margin = 0.10, alpha = 0.05)
  d <- ss_rct_binary(0.40, 0.58, hypothesis = "superiority_margin", delta0 = 0.10, alpha = 0.05)
  expect_equal(d$n, m$n)
  expect_equal(d$inputs$margin, 0.10)               # recorded, reported and coded as `margin`
  expect_null(d$inputs$delta0)
  expect_match(unclass(ss_code(d)), "margin = 0.1", fixed = TRUE)
  expect_equal(ss_rct_continuous(delta = 0, sd = 6, hypothesis = "noninferiority", delta0 = 3, alpha = 0.05, method = "z")$n,
               ss_rct_continuous(delta = 0, sd = 6, hypothesis = "noninferiority", margin = 3, alpha = 0.05, method = "z")$n)
  expect_equal(ss_crossover(delta = 6, sd_within = 5, hypothesis = "superiority_margin", delta0 = 2)$n,
               ss_crossover(delta = 6, sd_within = 5, hypothesis = "superiority_margin", margin = 2)$n)
  # the same value twice is fine; two different values are not
  expect_equal(ss_rct_binary(0.40, 0.58, hypothesis = "superiority_margin", margin = 0.10, delta0 = 0.10, alpha = 0.05)$n, m$n)
  expect_error(ss_rct_binary(0.40, 0.58, hypothesis = "superiority_margin", margin = 0.10, delta0 = 0.20), "give one of them")
  # through the front door too
  expect_equal(sample_size("rct_binary", p_control = 0.40, p_treatment = 0.58, hypothesis = "superiority_margin",
                           delta0 = 0.10, alpha = 0.05)$n, m$n)
})

test_that("the app's labels show Zhong's symbols", {
  reg <- SampleSizeCalcR:::.registry()
  for (f in c("ss_rct_binary", "ss_rct_continuous", "ss_crossover"))
    expect_match(reg[[f]]$inputs$margin$label, "^Margin \u03b40 ", info = f)
  expect_match(reg$ss_rct_continuous$inputs$delta$label, "Difference in means \u03b4 ", fixed = TRUE)
})
