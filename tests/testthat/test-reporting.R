test_that("ss_write fills in the numbers and the user's details", {
  x <- ss_rct_binary(p_control = 0.25, p_treatment = 0.15, dropout = 0.10)
  txt <- ss_write(x, outcome = "30-day surgical-site infection",
                  groups = c("chlorhexidine", "povidone-iodine"),
                  source = "the hospital's 2024 infection audit", software = FALSE)
  expect_match(txt, "250 participants per arm were required")
  expect_match(txt, "278 participants per arm \\(556 in total\\)")
  expect_match(txt, "based on the hospital's 2024 infection audit")
  expect_false(grepl("\\[", txt))
})

test_that("missing details become visible placeholders, never invented text", {
  txt <- ss_write(ss_two_props(0.15, 0.25), software = FALSE)
  expect_match(txt, "\\[outcome\\]")
  expect_match(txt, "\\[group 1\\]")
  expect_match(txt, "\\[source of the")
})

test_that("protocol stage uses present tense; formats escape correctly", {
  x <- ss_two_props(0.15, 0.25) |> ss_adjust(dropout = 0.1)
  expect_match(ss_write(x, stage = "protocol"), "are required")
  expect_match(ss_write(x, stage = "protocol"), "target sample size is")
  expect_match(ss_write(x, format = "latex"), "80\\\\% power")
  expect_match(ss_write(x, format = "html"), "^<p>")
})

test_that("generated paragraphs are stable", {
  local_options <- options(SampleSizeCalcR.round = "ceiling", SampleSizeCalcR.ascii = TRUE)
  on.exit(options(local_options))
  expect_snapshot(cat(ss_write(ss_prevalence(p = 0.2, d = 0.05, deff = 2, nonresponse = 0.1),
                               outcome = "tuberculosis", population = "children under five",
                               source = "the 2019 survey", software = FALSE)))
  expect_snapshot(cat(ss_write(ss_casecontrol(or = 2, p0 = 0.3, ratio = 2), outcome = "TB",
                               exposure = "smoking", software = FALSE)))
  expect_snapshot(cat(ss_write(ss_rct_continuous(delta = 5, sd = 12, analysis = "ancova", rho = 0.5),
                               outcome = "systolic blood pressure", software = FALSE)))
  expect_snapshot(cat(ss_write(ss_rct_cluster(ss_rct_binary(p_control = 0.3, p_treatment = 0.2),
                                              cluster_size = 25, icc = 0.02),
                               cluster_unit = "village", software = FALSE)))
})

test_that("checklist reports missing items", {
  x <- ss_rct_binary(p_control = 0.25, p_treatment = 0.15)
  cl <- ss_checklist(x)
  expect_equal(attr(cl, "guideline"), "CONSORT 2010 item 7a")
  expect_equal(cl$status[cl$item == "Primary outcome named"], "missing")
  expect_equal(cl$status[cl$item == "Allowance for attrition or non-response"], "missing")
  cl2 <- ss_checklist(x |> ss_adjust(dropout = 0.1), outcome = "infection", source = "audit")
  expect_false(any(cl2$status == "missing"))
  expect_equal(attr(ss_checklist(ss_prevalence(p = 0.2, d = 0.05)), "guideline"), "STROBE item 10")
})

test_that("code, save and load reproduce the result", {
  x <- ss_casecontrol(or = 2, p0 = 0.3, ratio = 2) |> ss_adjust(nonresponse = 0.1)
  env <- new.env()
  eval(parse(text = unclass(ss_code(x))), envir = env)
  expect_equal(env$x$n, x$n)
  skip_if_not_installed("jsonlite")
  f <- tempfile(fileext = ".json")
  ss_save(x, f)
  expect_equal(ss_load(f)$n, x$n)
  cl <- ss_rct_cluster(ss_rct_binary(p_control = 0.3, p_treatment = 0.2), cluster_size = 25, icc = 0.02)
  ss_save(cl, f)
  expect_equal(ss_load(f)$n, cl$n)
})

test_that("tables and exports", {
  sc <- ss_scenarios(ss_prevalence, p = c(0.1, 0.3), d = c(0.03, 0.05))
  expect_s3_class(ss_table(sc), "knitr_kable")
  f <- tempfile(fileext = ".csv")
  ss_export(sc, f)
  expect_equal(nrow(utils::read.csv(f)), 4)
  expect_true(all(c("assumption", "value", "source") %in% names(ss_assumptions(ss_two_props(0.1, 0.2)))))
})

test_that("reports render", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  x <- ss_two_props(0.15, 0.25) |> ss_adjust(dropout = 0.1)
  f <- ss_report(x, file.path(tempdir(), "r.html"), outcome = "x", open = FALSE)
  expect_true(file.exists(f))
  z <- ss_bundle(x, file.path(tempdir(), "b.zip"))
  expect_true(file.exists(z))
})

test_that("the reports show the formula as equations, in HTML and in Word", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  x <- ss_rct_binary(0.40, 0.58, hypothesis = "superiority_margin", margin = 0.10, alpha = 0.05)
  md <- SampleSizeCalcR:::.formula_markdown(x)
  expect_match(md[1], "Superiority by a margin")
  expect_true(any(grepl("^\\$\\$.*\\$\\$$", md)))
  h <- ss_report(x, file.path(tempdir(), "f.html"), open = FALSE)
  html <- paste(readLines(h, warn = FALSE), collapse = "\n")
  expect_match(html, "<math", fixed = TRUE)                       # MathML: shows with no internet
  expect_match(html, "https://doi.org/10.1016/0197-2456%2882%2990024-1", fixed = TRUE)  # linked source
  d <- ss_report(x, file.path(tempdir(), "f.docx"), open = FALSE)
  xml <- readLines(unz(d, "word/document.xml"), warn = FALSE)
  expect_true(any(grepl("<m:oMathPara>", xml, fixed = TRUE)))     # a native Word equation
  # a design with no formula entry keeps the plain-text formula
  expect_null(SampleSizeCalcR:::.formula_markdown(structure(list(), class = "ss")))
})
