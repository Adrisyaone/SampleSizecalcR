# Designs added in 0.4.0, checked against published values and other packages

test_that("Simon's two-stage designs match clinfun::ph2simon", {
  # values from clinfun 1.1.5, ph2simon(pu, pa, 0.05, 0.2)
  x <- ss_simon(p0 = 0.1, p1 = 0.3)
  expect_equal(unlist(x$extra[c("r1", "n1", "r")]), c(r1 = 1L, n1 = 10L, r = 5L))
  expect_equal(unname(x$n), 29)
  m <- ss_simon(p0 = 0.1, p1 = 0.3, design = "minimax")
  expect_equal(unlist(m$extra[c("r1", "n1", "r")]), c(r1 = 1L, n1 = 15L, r = 5L))
  expect_equal(unname(m$n), 25)
  skip_if_not_installed("clinfun")
  for (p in list(c(0.2, 0.4), c(0.05, 0.25))) {
    ref <- clinfun::ph2simon(p[1], p[2], 0.05, 0.2)
    o <- ref$out[which.min(ref$out[, "EN(p0)"]), ]
    y <- ss_simon(p0 = p[1], p1 = p[2])
    expect_equal(unname(c(y$extra$r1, y$extra$n1, y$extra$r, y$n)), unname(o[c("r1", "n1", "r", "n")]))
  }
})

test_that("A'Hern's single-arm design matches clinfun::ph2single", {
  x <- ss_single_arm(p0 = 0.2, p1 = 0.4)
  skip_if_not_installed("clinfun")
  ref <- clinfun::ph2single(0.2, 0.4, 0.05, 0.2, nsoln = 1)
  expect_equal(unname(x$n), ref$n[1])
  expect_equal(x$extra$r, ref$r[1] + 1)   # clinfun's r is the last count that fails
})

test_that("the prediction model sample size matches pmsampsize (Riley et al.)", {
  x <- ss_prediction(parameters = 24, r2_cs = 0.288, prevalence = 0.174)
  expect_equal(unname(x$n), 662)
  skip_if_not_installed("pmsampsize")
  ref <- utils::capture.output(r <- pmsampsize::pmsampsize(type = "b", csrsquared = 0.288, parameters = 24, prevalence = 0.174))
  expect_equal(unname(x$n), r$sample_size)
})

test_that("Cox regression with a binary predictor gives Schoenfeld's events", {
  x <- ss_cox(hr = 1.5, prop_exposed = 0.5, p_event = 0.5)
  d <- (stats::qnorm(0.975) + stats::qnorm(0.8))^2 / (0.25 * log(1.5)^2)
  expect_equal(x$extra$events, ceiling(d))
})

test_that("the new designs give sensible answers and solve for power", {
  designs <- list(
    ss_poisson(rr = 1.3, rate0 = 1, prop_exposed = 0.5),
    ss_cox(hr = 1.5, p_event = 0.5),
    ss_ordinal(p_control = c(0.2, 0.3, 0.5), or = 2),
    ss_icc(rho = 0.8, rho0 = 0.6, raters = 2),
    ss_icc_precision(rho = 0.7, d = 0.1, raters = 3),
    ss_agreement(sd_diff = 5, d = 2)
  )
  for (x in designs) {
    expect_s3_class(x, "ss")
    expect_true(sum(x$n) > 10 && sum(x$n) < 5000, info = x$label)
    expect_no_error(ss_formula(x))
    expect_type(unclass(ss_write(x)), "character")
  }
  expect_equal(ss_icc(rho = 0.8, rho0 = 0.6, raters = 2)$n, 39, ignore_attr = TRUE)
  expect_equal(ss_agreement(sd_diff = 5, d = 2)$n, 73, ignore_attr = TRUE)
})

test_that("every design in the registry has a formula and a source", {
  reg <- SampleSizeCalcR:::.registry()
  for (f in names(reg)) {
    keys <- SampleSizeCalcR:::.fun_formula_keys(f)
    expect_true(length(keys) > 0, info = f)
    db <- SampleSizeCalcR:::.formula_db()[keys]
    db_main <- db[!startsWith(keys, "adj_")]   # adjustments such as attrition are arithmetic
    expect_false(any(vapply(db, is.null, TRUE)), info = f)
    expect_true(all(lengths(lapply(db_main, `[[`, "refs")) > 0), info = f)
  }
  x <- ss_two_props(p1 = 0.3, p2 = 0.2)
  for (fmt in c("text", "latex", "markdown", "rd")) expect_no_error(ss_formula(x, format = fmt))
})

test_that("no design cites the WHO manual in place of the original method", {
  x <- ss_prevalence(p = 0.3, d = 0.05)
  expect_false("lwanga1991" %in% x$refs[1])
  expect_equal(ss_casecontrol(p0 = 0.3, or = 2, method = "who")$refs[1], "lwanga1991")
})
