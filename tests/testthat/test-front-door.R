test_that("sample_size() finds designs by plain names", {
  expect_equal(sample_size("two proportions", p1 = 0.15, p2 = 0.25)$fun, "ss_two_props")
  expect_equal(sample_size("two proportion", p1 = 0.15, p2 = 0.25)$fun, "ss_two_props")
  expect_equal(sample_size("ss_two_props", p1 = 0.15, p2 = 0.25)$fun, "ss_two_props")
  expect_equal(sample_size("Two_Props", p1 = 0.15, p2 = 0.25)$fun, "ss_two_props")
  expect_equal(sample_size("Mann-Whitney", delta = 5, sd = 12)$fun, "ss_wilcoxon")
  expect_equal(sample_size("case-control", or = 2, p0 = 0.3)$fun, "ss_casecontrol")
  expect_equal(sample_size("matched case-control", or = 2, p0 = 0.3)$fun, "ss_matched_casecontrol")
  expect_equal(sample_size("kappa", kappa = 0.8, kappa0 = 0.6)$fun, "ss_kappa")
  expect_error(sample_size("anovva", f = 0.25), "Did you mean \"anova\"")
  expect_output(ds <- sample_size(), "Diagnostic accuracy and agreement")
  expect_s3_class(ds, "data.frame")
})

test_that("sample_size() accepts plain-language argument names", {
  a <- sample_size("case-control", odds_ratio = 2, p0 = 0.3)
  expect_equal(a$n, ss_casecontrol(or = 2, p0 = 0.3)$n)
  b <- sample_size("prevalence", prevalence = 0.2, precision = 0.05, confidence = 0.9)
  expect_equal(b$n, ss_prevalence(p = 0.2, d = 0.05, conf = 0.9)$n)
  c <- sample_size("t test", difference = 5, sigma = 12, sig.level = 0.01)
  expect_equal(c$n, ss_two_means(delta = 5, sd = 12, alpha = 0.01)$n)
  d <- sample_size("diagnostic", sensitivity = 0.9, prevalence = 0.2)
  expect_equal(d$n, ss_diagnostic(sens = 0.9, prev = 0.2)$n)
  expect_error(sample_size("two proportions", p1 = 0.1, p3 = 0.2), "does not use `p3`. Did you mean `p1`")
})

test_that("sample_size() works out what to solve for", {
  expect_equal(sample_size("t test", delta = 5, sd = 12)$solved_for, "n")
  expect_equal(sample_size("t test", delta = 5, sd = 12, n = 50)$solved_for, "power")
  expect_equal(sample_size("t test", sd = 12, n = 50)$solved_for, "effect")
  expect_equal(sample_size("anova", k = 3, n = 30)$solved_for, "effect")
  expect_equal(sample_size("anova", f = 0.25, k = 3, n = 30, solve = "effect")$solved_for, "effect")
  expect_equal(sample_size("prevalence", p = 0.2, n = 300)$solved_for, "precision")
  sw <- sample_size("stepped wedge", delta = 5, sd = 15, icc = 0.05, cluster_size = 20, steps = 4, n = 2)
  expect_equal(sw$solved_for, "power")
  expect_equal(sw$extra$clusters_per_step, 2)
  expect_error(sample_size("t test", delta = 5, sd = 12, solve = "power"), "give the sample size")
})

test_that("short names are not swallowed by `design`", {
  x <- sample_size("t test", d = 0.5)
  expect_equal(x$fun, "ss_two_means")
  expect_equal(x$inputs$delta, 0.5)
  expect_equal(x$inputs$sd, 1)
  expect_equal(sample_size("paired t test", d = 0.5)$inputs$sd_diff, 1)
  expect_equal(n1 <- unname(sample_size("anova", effect_size = "medium", k = 3)$n[1]), unname(ss_anova(f = 0.25, k = 3)$n[1]))
})

test_that("ss_arguments() explains the shared argument names", {
  a <- ss_arguments()
  expect_true(all(c("alpha", "power", "n", "sides", "ratio", "conf", "d") %in% a$argument))
  b <- ss_arguments("two proportions")
  expect_equal(b$argument[1:2], c("p1", "p2"))
  expect_match(b$also_accepted[b$argument == "alpha"], "sig.level")
})

test_that("every design in the registry runs from its example call", {
  reg <- .registry()
  for (f in names(reg)) {
    cl <- .example_call(f)
    x <- eval(parse(text = cl), envir = asNamespace("SampleSizeCalcR"))
    expect_s3_class(x, "ss")
  }
})

test_that("errors name the missing input and show a working call", {
  expect_error(ss_correlation(), "ss_correlation\\(\\) needs `r`.*A working example: ss_correlation\\(r = 0.3\\)")
  expect_error(ss_kappa(kappa0 = 0.4), "needs `kappa`")
  expect_error(ss_logistic(p0 = 0.2), "ss_logistic\\(\\) needs `or`")
  expect_error(ss_stepped_wedge(delta = 5, sd = 15, icc = 0.05), "cluster_size")
  expect_error(sample_size("t test", delta = 5), "needs `sd`")
})

test_that("print() opens with the answer", {
  expect_output(print(ss_two_props(0.15, 0.25)), "Answer: 500 participants \\(250 per group\\)")
  expect_output(print(ss_two_props(0.15, 0.25, n = 100, power = NULL)), "Answer: power is .* with 200 participants")
  expect_output(print(ss_mcnemar(p10 = 0.25, p01 = 0.10)), "Answer: 120 pairs")
  expect_output(print(ss_prevalence(p = 0.2, n = 300)), "Answer: a precision of")
  old <- options(SampleSizeCalcR.headline = FALSE)
  on.exit(options(old))
  expect_false(any(grepl("Answer:", capture.output(print(ss_two_props(0.15, 0.25))))))
})

test_that("ss_which() routes the new study types", {
  expect_equal(ss_which(design = "diagnostic")$fun, "ss_diagnostic")
  expect_equal(ss_which(design = "roc")$fun, "ss_auc")
  expect_equal(ss_which(design = "agreement")$fun, "ss_kappa")
  expect_equal(ss_which(design = "cross-over")$fun, "ss_crossover")
  expect_equal(ss_which(design = "stepped wedge")$fun, "ss_stepped_wedge")
  expect_equal(ss_which(design = "case-control", paired = TRUE)$fun, "ss_matched_casecontrol")
  expect_equal(ss_which(design = "regression", outcome = "binary")$fun, "ss_logistic")
  expect_equal(ss_which(outcome = "correlation")$fun, "ss_correlation")
  expect_equal(ss_which(outcome = "mean", groups = 4)$fun, "ss_anova")
  expect_match(ss_which(outcome = "mean", groups = 4)$call, "k = 4")
  expect_equal(ss_which(outcome = "proportion", groups = 3)$fun, "ss_chisq")
  expect_equal(ss_which(outcome = "proportion", paired = TRUE)$fun, "ss_mcnemar")
  expect_equal(ss_which(outcome = "mean", nonparametric = TRUE)$fun, "ss_wilcoxon")
  expect_equal(ss_which(design = "trial", outcome = "mean", repeated = TRUE)$fun, "ss_repeated_measures")
})

test_that("methods paragraphs are written for the new designs", {
  xs <- list(ss_correlation(r = 0.3), ss_linear_regression(f2 = 0.15, predictors = 3), ss_logistic(or = 1.5, p0 = 0.2),
             ss_anova(f = 0.25, k = 3), ss_anova_rm(f = 0.25), ss_chisq(w = 0.3), ss_wilcoxon(delta = 5, sd = 12),
             ss_mcnemar(p10 = 0.25, p01 = 0.1), ss_diagnostic(sens = 0.9, prev = 0.2), ss_auc(auc = 0.75),
             ss_kappa(kappa = 0.8, kappa0 = 0.6), ss_crossover(delta = 5, sd_within = 10),
             ss_matched_casecontrol(or = 2, p0 = 0.3), ss_repeated_measures(delta = 5, sd = 12, followup = 3, rho = 0.6),
             ss_stepped_wedge(delta = 5, sd = 15, icc = 0.05, cluster_size = 20, steps = 4))
  for (x in xs) {
    txt <- format(ss_write(x, outcome = "the outcome", source = "a pilot study", exposure = "the exposure"))
    expect_false(grepl("[design phrase]", txt, fixed = TRUE), info = x$fun)
    expect_true(grepl(.fmt_int(sum(x$n_unadjusted)), gsub("\n", " ", txt)) || grepl(.fmt_int(x$n_unadjusted[1]), txt), info = x$fun)
  }
  expect_match(format(ss_write(ss_diagnostic(sens = 0.9, prev = 0.2), exposure = "the rapid test")), "the rapid test")
  expect_equal(attr(ss_checklist(ss_diagnostic(sens = 0.9, prev = 0.2)), "guideline"), "STARD 2015 item 18")
})

test_that("saved results keep what they were solved for", {
  skip_if_not_installed("jsonlite")
  for (x in list(ss_two_means(delta = 5, sd = 12, n = 60, power = NULL), ss_anova(k = 3, n = 20),
                 ss_stepped_wedge(delta = 5, sd = 15, icc = 0.05, steps = 4, clusters_per_step = 2, cluster_size = 20, power = NULL))) {
    f <- tempfile(fileext = ".json")
    ss_save(x, f)
    y <- ss_load(f)
    expect_equal(y$solved_for, x$solved_for)
    expect_equal(y$power, x$power)
  }
})
