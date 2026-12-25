# Links to the papers and books behind the formulas

test_that("every reference has a link", {
  db <- SampleSizeCalcR:::.refs_db()
  url <- vapply(db, function(r) r$url, "")
  expect_false(anyNA(url))
  expect_true(all(startsWith(url, "https://")))
  # a link in a Markdown or Rd source must not break it
  expect_false(any(grepl("[ ()<>{}\\\\]", url)))
  # DOIs written in an APA reference agree with its link
  apa_doi <- regmatches(vapply(db, function(r) r$apa, ""), regexpr("https://doi\\.org/\\S+[^.]", vapply(db, function(r) r$apa, "")))
  linked <- vapply(db, function(r) utils::URLdecode(r$url), "")
  expect_true(all(tolower(apa_doi) %in% tolower(linked)))
})

test_that("every source of every formula is linked", {
  refs <- unique(unlist(lapply(SampleSizeCalcR:::.formula_db(), `[[`, "refs")))
  expect_false(anyNA(SampleSizeCalcR:::.ref_url(refs)))
})

test_that("sources are written as links in each format", {
  link <- SampleSizeCalcR:::.ref_link
  expect_identical(link("lachin1981", format = "markdown"),
                   "[Lachin, 1981](https://doi.org/10.1016/0197-2456%2881%2990001-5)")
  expect_identical(link("lachin1981", format = "text"),
                   "Lachin, 1981 <https://doi.org/10.1016/0197-2456%2881%2990001-5>")
  # Rd: no % (roxygen escapes it), and a valid \href
  expect_identical(link("lachin1981", format = "rd"),
                   "\\href{https://doi.org/10.1016/0197-2456(81)90001-5}{Lachin, 1981}")
  expect_identical(link("lachin1981", format = "latex"),
                   "\\href{https://doi.org/10.1016/0197-2456\\%2881\\%2990001-5}{Lachin, 1981}")
  expect_identical(link(character(), format = "rd"), character())
  expect_length(link(c("lachin1981", "chow2008", "not-a-key")), 2)
})

test_that("ss_formula() shows linked sources", {
  x <- ss_two_rates(lambda1 = 0.25, lambda2 = 0.10)
  md <- paste(capture.output(print(ss_formula(x, format = "markdown"))), collapse = "\n")
  expect_match(md, "*Source: [Lachin, 1981](https://doi.org/", fixed = TRUE)
  txt <- paste(capture.output(print(ss_formula(x))), collapse = "\n")
  expect_match(txt, "Source: Lachin, 1981 <https://doi.org/", fixed = TRUE)
  rd <- SampleSizeCalcR:::.rd_formula("ss_two_rates")
  expect_match(rd, "Source: \\href{https://doi.org/10.1016/0197-2456(81)90001-5}{Lachin, 1981}.", fixed = TRUE)
  tex <- paste(capture.output(print(ss_formula(x, format = "latex"))), collapse = "\n")
  expect_match(tex, "% Source: Lachin, 1981 <https://doi.org/", fixed = TRUE)
})

test_that("the help pages' Formula sections parse with their links", {
  for (f in c("ss_two_rates", "ss_logistic", "ss_rct_binary", "ss_correlation")) {
    rd <- paste0("\\name{x}\\alias{x}\\title{x}\\description{x}\\section{Formula}{",
                 SampleSizeCalcR:::.rd_formula(f), "}")
    tmp <- tempfile(fileext = ".Rd")
    writeLines(rd, tmp)
    html <- paste(capture.output(tools::Rd2HTML(tools::parse_Rd(tmp), out = "")), collapse = "\n")
    expect_match(html, '<a href="https://', fixed = TRUE, info = f)
  }
})

test_that("the formula catalogue's reference list ends each reference with its link", {
  out <- SampleSizeCalcR:::.ref_list_markdown(c("chow2008", "blackwelder1982", "lwanga1991"))
  expect_length(out, 3)
  expect_match(out[grepl("^Chow", out)], "<https://doi.org/10.1201/9781584889830>$")
  expect_match(out[grepl("^Lwanga", out)], "<https://iris.who.int/handle/10665/40062>$")
  # a reference that already gives its DOI is not given it twice
  expect_identical(lengths(regmatches(out[grepl("^Blackwelder", out)], gregexpr("doi.org", out[grepl("^Blackwelder", out)]))), 1L)
})
