# Server logic of the Shiny app (inst/app), run headless with shiny::testServer().

app_inputs <- function(fun, ...) {
  reg <- SampleSizeCalcR:::.registry()
  vals <- lapply(reg[[fun]]$inputs, function(i) {
    d <- i$default
    if (is.null(d) || (is.numeric(d) && length(d) == 1 && is.infinite(d))) NA
    else if (length(d) > 1) paste(d, collapse = ", ") else d
  })
  names(vals) <- paste0("arg_", names(vals))
  extra <- list(...)
  vals[names(extra)] <- extra
  c(list(fun = fun, solve = "n", n_fixed = 100, adj_attr = 0, adj_deff = 1, adj_N = NA, cl_on = FALSE,
         cl_m = 20, cl_icc = 0.02, cl_cv = 0, cl_k = NA,
         w_outcome = "", w_population = "", w_g1 = "", w_g2 = "", w_exposure = "", w_source = "",
         w_margin = "", w_cluster = "", w_stage = "manuscript", w_format = "text",
         w_sens = TRUE, w_unc = TRUE, w_cite = TRUE), vals)
}

test_that("the app calculates every design and writes the paragraph", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  reg <- SampleSizeCalcR:::.registry()
  shiny::testServer(app, {
    for (f in names(reg)) {
      do.call(session$setInputs, app_inputs(f))
      x <- current()
      expect_true(is_ss(x), info = f)
      expect_type(unclass(w_text()), "character")
    }
    do.call(session$setInputs, app_inputs("ss_rct_binary", arg_dropout = 0.1))
    expect_equal(unname(current()$n), c(278, 278))
    session$setInputs(solve = "power", n_fixed = 250, arg_dropout = 0)
    expect_equal(current()$power, 0.80, tolerance = 0.005)
  })
})

test_that("the app solves for power and the effect with a fixed sample size", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  reg <- SampleSizeCalcR:::.registry()
  shiny::testServer(app, {
    for (f in names(reg)) {
      if (f %in% c("ss_lqas", "ss_lqas_rule", "ss_single_arm", "ss_simon", "ss_prediction")) next  # sample size only
      modes <- c("power", if (reg[[f]]$approach == "power" && !is.null(reg[[f]]$effect)) "effect")
      for (m in modes) {
        n_fix <- if (f == "ss_stepped_wedge") 2 else 60
        inp <- app_inputs(f)
        inp$solve <- m
        inp$n_fixed <- n_fix
        do.call(session$setInputs, inp)
        x <- current()
        expect_true(is_ss(x), info = paste(f, m))
        expect_equal(x$solved_for, if (m == "power" && reg[[f]]$approach == "precision") "precision" else m, info = paste(f, m))
      }
    }
  })
})

test_that("the app adds clustering and adjustments in the right order", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  shiny::testServer(app, {
    # a design with its own design-effect and non-response fields: WHO example with deff 2, 10% non-response
    do.call(session$setInputs, app_inputs("ss_prevalence", arg_deff = 2, arg_nonresponse = 0.1))
    expect_equal(current()$n_total, 547)
    # a leftover value in the hidden Adjustments field must not be applied a second time
    session$setInputs(adj_deff = 3, adj_attr = 0.2)
    expect_equal(current()$n_total, 547)
    # a design without its own fields uses the Adjustments panel
    do.call(session$setInputs, app_inputs("ss_mean_precision"))
    base_n <- current()$n_total
    session$setInputs(adj_deff = 2, adj_attr = 0.1)
    expect_equal(current()$n_total, ceiling(ceiling(base_n * 2 - 1e-7) / 0.9 - 1e-7))
    do.call(session$setInputs, app_inputs("ss_rct_continuous", arg_dropout = 0))
    session$setInputs(cl_on = TRUE, cl_m = 20, cl_icc = 0.05)
    x <- current()
    expect_equal(x$family, "cluster")
    expect_equal(x$n_total, ss_rct_cluster(ss_rct_continuous(delta = 5, sd = 12), cluster_size = 20, icc = 0.05)$n_total)
  })
})

test_that("scenarios and uncertainty feed the paragraph only while the design is unchanged", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  shiny::testServer(app, {
    do.call(session$setInputs, app_inputs("ss_rct_binary"))
    session$setInputs(sc_v1 = "p_treatment", sc_x1 = "0.12, 0.15", sc_v2 = "dropout", sc_x2 = "0, 10%",
                      sc_v3 = "", sc_x3 = "", sc_combine = "grid", sc_max = 600, sc_maxg = NA,
                      sc_rate = NA, sc_months = NA, sc_cost = NA, sc_budget = NA, sc_run = 1)
    expect_equal(nrow(as.data.frame(unclass(sc_res()))), 4)
    expect_match(unclass(w_text()), "Under alternative assumptions")
    expect_match(unclass(w_text()), "dropout from 0% to 10%", fixed = TRUE)
    session$setInputs(u_v1 = "p_control", u_t1 = "uniform", u_s1 = "normal", u_p1 = "0.2, 0.3",
                      u_v2 = "", u_p2 = "", u_v3 = "", u_p3 = "", u_nsim = 100, u_planned = NA, u_run = 1)
    expect_match(unclass(w_text()), "uncertainty in the control proportion")
    session$setInputs(arg_p_control = 0.3)
    expect_false(fresh(sc_res()))
    expect_no_match(unclass(w_text()), "Under alternative assumptions")
    expect_no_match(unclass(w_text()), "uncertainty")
  })
})

test_that("design comparison, downloads and loading work in the app", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("jsonlite")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  shiny::testServer(app, {
    do.call(session$setInputs, app_inputs("ss_rct_binary"))
    session$setInputs(cd_rr = 2, cd_r0 = 0.05, cd_e = 0.2, cd_k = "1, 2", cd_power = 0.8, cd_alpha = 0.05,
                      cd_c_cohort = 50, cd_c_case = 150, cd_c_ctrl = 60, cd_budget = NA, cd_run = 1)
    expect_s3_class(cd(), "ss_design_comparison")
    j <- output$save_json
    expect_true(file.exists(j))
    tmp <- tempfile(fileext = ".json")
    file.copy(j, tmp)
    do.call(session$setInputs, app_inputs("ss_two_means"))
    session$setInputs(load_json = list(name = "a.json", datapath = tmp, size = file.size(tmp), type = "application/json"))
    expect_match(load_msg(), "Loaded")
    expect_equal(defaults()$p_control, 0.25)
  })
})

test_that("the Start page offers only answers that change the recommendation", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  h <- new.env()
  sys.source(system.file("app", "R", "helpers.R", package = "SampleSizeCalcR"), envir = h)
  # designs with a single analysis ask no further questions
  for (d in c("matched case-control", "stepped wedge", "diagnostic", "roc", "prediction")) {
    f <- h$start_fields(d)
    expect_null(f$outcome_choices, info = d)
    expect_null(f$aim_choices, info = d)
    expect_null(f$groups_choices, info = d)
    expect_false(f$show$paired || f$show$repeated || f$show$nonpar || f$show$clustered, info = d)
  }
  expect_false("estimate" %in% h$start_fields("trial", "mean")$aim_choices)
  expect_false("equivalence" %in% h$start_fields("trial", "survival")$aim_choices)
  expect_false("survival" %in% h$start_fields("survey")$outcome_choices)
  expect_false(h$start_fields("lqas")$show$fixed)
  expect_false(h$start_fields("phase2")$show$fixed)
  expect_false(h$start_fields("prediction")$show$fixed)
  expect_null(h$start_fields("survey", "ordinal")$groups_choices)
  expect_null(h$start_fields("trial", "ordinal")$aim_choices)
  # a hidden answer is never used: a ticked box that no longer applies is ignored
  f <- h$start_fields("case-control", aim = "compare", paired = TRUE, clustered = TRUE)
  expect_false(f$value$paired)
  expect_false(f$value$clustered)
  # every combination offered gives a recommendation
  for (d in c("survey", "cohort", "trial", "correlation", "regression", "lqas", "crossover",
              "phase2", "reliability", "agreement", "prediction")) {
    f0 <- h$start_fields(d)
    for (o in c(f0$outcome_choices %||% list(NULL))) for (a in c(h$start_fields(d, o)$aim_choices %||% list(NULL))) {
      for (g in c(h$start_fields(d, o, a)$groups_choices %||% list(NULL))) {
        v <- h$start_fields(d, o, a, g, fixed = TRUE)$value
        expect_s3_class(ss_which(design = v$design, outcome = v$outcome, aim = v$aim, groups = v$groups, fixed_n = v$fixed),
                        "ss_recommendation")
      }
    }
  }
})

test_that("the Start page reaches each new design", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  h <- new.env()
  sys.source(system.file("app", "R", "helpers.R", package = "SampleSizeCalcR"), envir = h)
  rec <- function(...) { v <- h$start_fields(..., fixed = TRUE)$value
    ss_which(design = v$design, outcome = v$outcome, aim = v$aim, groups = v$groups, fixed_n = v$fixed)$fun }
  expect_equal(rec("phase2", aim = "onestage"), "ss_single_arm")
  expect_equal(rec("phase2", aim = "twostage"), "ss_simon")
  expect_equal(rec("reliability", aim = "compare"), "ss_icc")
  expect_equal(rec("reliability", aim = "estimate"), "ss_icc_precision")
  expect_equal(rec("agreement", "proportion"), "ss_kappa")
  expect_equal(rec("agreement", "mean"), "ss_agreement")
  expect_equal(rec("prediction"), "ss_prediction")
  expect_equal(rec("regression", "rate"), "ss_poisson")
  expect_equal(rec("regression", "survival"), "ss_cox")
  expect_equal(rec("trial", "ordinal"), "ss_ordinal")
})

test_that("a list of values is read from a text box", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  h <- new.env()
  sys.source(system.file("app", "R", "helpers.R", package = "SampleSizeCalcR"), envir = h)
  expect_equal(h$read_value("0.2, 0.3, 0.5", list(type = "numvec")), c(0.2, 0.3, 0.5))
})

test_that("the Formula tab shows the formula and its source", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  shiny::testServer(app, {
    do.call(session$setInputs, app_inputs("ss_rct_binary"))
    html <- as.character(output$formula_ui$html)
    expect_match(html, "\\$\\$")
    expect_match(html, "Lachin|Fleiss")
    # each source is a link to the paper or book, opening in a new tab
    expect_match(html, '<a href="https://doi.org/10.1002/0471445428" target="_blank" rel="noopener noreferrer"', fixed = TRUE)
    expect_match(html, ">Fleiss JL, Levin B, Paik MC.", fixed = TRUE)
  })
})

test_that("hidden fields on the Calculate and Write up pages are not used", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  shiny::testServer(app, {
    # a margin left over from a non-inferiority run is ignored under superiority
    do.call(session$setInputs, app_inputs("ss_rct_binary", arg_margin = 0.1))
    expect_null(args()$margin)
    session$setInputs(arg_hypothesis = "noninferiority")
    expect_equal(args()$margin, 0.1)
    # the baseline correlation only matters for ANCOVA or change scores
    do.call(session$setInputs, app_inputs("ss_rct_continuous", arg_rho = 0.5))
    expect_null(args()$rho)
    # cluster randomisation is left out for designs it does not apply to
    do.call(session$setInputs, app_inputs("ss_two_means"))
    session$setInputs(cl_on = TRUE)
    expect_false(cluster_active())
    # Write up: only the details the paragraph has a place for
    do.call(session$setInputs, app_inputs("ss_prevalence"))
    session$setInputs(w_g1 = "A", w_g2 = "B", w_exposure = "smoking")
    expect_true(w_uses()$population)
    expect_false(w_uses()$groups)
    expect_false(w_uses()$exposure)
    expect_no_match(unclass(w_text()), "smoking")
    do.call(session$setInputs, app_inputs("ss_casecontrol"))
    session$setInputs(w_exposure = "smoking")
    expect_true(w_uses()$exposure)
    expect_false(w_uses()$population)
    expect_match(unclass(w_text()), "smoking")
    do.call(session$setInputs, app_inputs("ss_rct_binary", arg_p_treatment = 0.25, arg_hypothesis = "noninferiority", arg_margin = 0.1))
    expect_true(w_uses()$margin)
    expect_true(w_uses()$groups)
    # adjustments offered for scenarios match the design and vanish when n is fixed
    do.call(session$setInputs, app_inputs("ss_mean_precision"))
    expect_true("nonresponse" %in% vary_choices())
    expect_false("dropout" %in% vary_choices())
    session$setInputs(solve = "power")
    expect_false(any(c("nonresponse", "deff") %in% vary_choices()))
  })
})

test_that("the Write up paragraph lists the full reference for the method it cites", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  shiny::testServer(app, {
    do.call(session$setInputs, app_inputs("ss_rct_binary"))
    session$setInputs(w_cite = TRUE, w_refstyle = "apa", w_format = "text")
    r <- w_refs_text()
    expect_match(unclass(w_text()), "(Fleiss et al., 2003)", fixed = TRUE)
    expect_match(r, "^References\n")
    expect_match(r, "Fleiss, J. L.", fixed = TRUE)
    expect_match(r, "SampleSizeCalcR", fixed = TRUE)
    expect_no_match(r, "Chow")                  # a formula variant the paragraph does not use
    session$setInputs(w_refstyle = "vancouver", w_format = "markdown")
    expect_match(w_refs_text(), "\n1. Fleiss JL", fixed = TRUE)
    session$setInputs(w_format = "latex")
    expect_match(w_refs_text(), "\\begin{enumerate}", fixed = TRUE)
    session$setInputs(w_cite = FALSE)
    expect_identical(w_refs_text(), "")
  })
  h <- new.env()
  sys.source(system.file("app", "R", "helpers.R", package = "SampleSizeCalcR"), envir = h)
  x <- ss_prevalence(p = 0.2, d = 0.05)
  expect_match(h$cited_refs(x, unclass(ss_write(x)))[1], "^Cochran")
})

test_that("the app calculates and writes up superiority by a margin", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  shiny::testServer(app, {
    do.call(session$setInputs, app_inputs("ss_rct_binary", arg_p_control = 0.40, arg_p_treatment = 0.58,
                                          arg_hypothesis = "superiority_margin", arg_margin = 0.10, arg_alpha = 0.05))
    expect_equal(args()$margin, 0.10)
    expect_equal(unname(current()$n), c(468, 468))
    expect_true(w_uses()$margin)
    expect_match(unclass(w_text()), "superiority by a margin")
    do.call(session$setInputs, app_inputs("ss_rct_continuous", arg_delta = 4, arg_sd = 6,
                                          arg_hypothesis = "superiority_margin", arg_margin = 3))
    expect_true(is_ss(current()))
    expect_identical(current()$inputs$hypothesis, "superiority_margin")
  })
})

test_that("the app has no Bayesian page, and Compare designs shows only the comparisons that fit", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- shiny::shinyAppDir(system.file("app", package = "SampleSizeCalcR"))
  shiny::testServer(app, {
    expect_false(exists("bayes_res", inherits = FALSE))
    fit <- function() names(which(cmp_fit()))
    # a binary trial solved for n: cluster, allocation ratio and cluster size
    do.call(session$setInputs, app_inputs("ss_rct_binary"))
    expect_setequal(fit(), c("ic", "or", "os"))
    expect_true(any(cmp_fit()))
    # solved for power: none of them, and the page says so
    session$setInputs(solve = "power")
    expect_length(fit(), 0)
    expect_false(any(cmp_fit()))
    expect_match(output$cmp_none$html, "No design comparison applies")
    # a cohort study: cohort or case-control, and the allocation ratio
    do.call(session$setInputs, app_inputs("ss_cohort"))
    expect_setequal(fit(), c("cd", "or"))
    expect_null(output$cmp_none$html %||% NULL)
    # a case-control study
    do.call(session$setInputs, app_inputs("ss_casecontrol"))
    expect_setequal(fit(), c("cd", "or"))
    # a one-group survey: nothing to compare
    do.call(session$setInputs, app_inputs("ss_prevalence"))
    expect_length(fit(), 0)
  })
})

test_that("the About page links to the package guide rendered from the QMD", {
  guide <- system.file("app", "www", "how-to-use.html", package = "SampleSizeCalcR")
  expect_true(file.exists(guide))
  expect_true(any(grepl("A complete guide to the package", readLines(guide, warn = FALSE), fixed = TRUE)))
  app_src <- readLines(system.file("app", "app.R", package = "SampleSizeCalcR"), warn = FALSE)
  expect_true(any(grepl('href = "how-to-use.html"', app_src, fixed = TRUE)))
  expect_true(any(grepl("How to use this package", app_src, fixed = TRUE)))
})
