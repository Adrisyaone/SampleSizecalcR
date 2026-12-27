# Reproducibility report and bundle ------------------------------------------

#' Write a complete sample size justification report
#'
#' Produces an HTML, Word or PDF document with the design, the methods
#' paragraph, the assumptions and their sources, the formula and every
#' calculation step, the adjustments, scenario and uncertainty analyses (if
#' given), the reporting checklist, references, and a reproducibility
#' section with the R code, R and package versions, random seeds and a time
#' stamp. Meant for ethics submissions, grant applications and supplements.
#'
#' @param x An `ss` object.
#' @param file Output path ending in `.html`, `.docx` or `.pdf`.
#' @param title Report title.
#' @param ... Passed to [ss_write()] and [ss_assumptions()]: `outcome`,
#'   `groups`, `exposure`, `population`, `source`, `margin_justification`,
#'   `stage`, `cluster_unit`.
#' @param scenarios An `ss_scenarios` object to include.
#' @param uncertainty An `ss_uncertainty` object to include.
#' @param assurance An `ss_assurance` object to include.
#' @param author Author line.
#' @param open Open the report when done?
#' @return The path to the report, invisibly.
#' @examples
#' \donttest{
#' if (rmarkdown::pandoc_available()) {
#'   x <- ss_rct_binary(p_control = 0.25, p_treatment = 0.15, dropout = 0.1)
#'   f <- ss_report(x, file.path(tempdir(), "report.html"),
#'                  outcome = "infection", source = "2024 audit", open = FALSE)
#' }
#' }
#' @export
ss_report <- function(x, file = "sample_size_report.html", title = "Sample size justification",
                      ..., scenarios = NULL, uncertainty = NULL, assurance = NULL,
                      author = NULL, open = interactive()) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  if (!requireNamespace("rmarkdown", quietly = TRUE) || !requireNamespace("knitr", quietly = TRUE)) {
    stop("ss_report() needs the rmarkdown and knitr packages.", call. = FALSE)
  }
  if (!rmarkdown::pandoc_available()) stop("ss_report() needs pandoc (it comes with RStudio).", call. = FALSE)
  ext <- tolower(tools::file_ext(file))
  fmt <- switch(ext, html = "html_document", docx = "word_document", pdf = "pdf_document",
                stop("Use a .html, .docx or .pdf file name.", call. = FALSE))
  if (is.null(scenarios) && !is.null(x$extra$scenarios)) scenarios <- x$extra$scenarios
  wargs <- list(...)
  work <- tempfile("SampleSizeCalcR_report")
  dir.create(work)
  saveRDS(list(x = x, wargs = wargs, scenarios = scenarios, uncertainty = uncertainty, assurance = assurance),
          file.path(work, "objects.rds"))
  chunk <- function(code, opts = "") c(paste0("```{r", if (nzchar(opts)) paste0(", ", opts), "}"), code, "```", "")
  rmd <- c(
    "---",
    paste0("title: \"", gsub("\"", "'", title), "\""),
    if (!is.null(author)) paste0("author: \"", gsub("\"", "'", author), "\""),
    paste0("date: \"", format(Sys.time(), "%d %B %Y"), "\""),
    paste0("output: ", fmt),
    "---", "",
    chunk(c("knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE)",
            "library(SampleSizeCalcR)",
            "o <- readRDS('objects.rds'); x <- o$x",
            "wa <- function(f) o$wargs[intersect(names(o$wargs), names(formals(f)))]"), "include = FALSE"),
    "## Summary", "",
    chunk(c("`%||%` <- function(a, b) if (is.null(a)) b else a",
            "s <- data.frame(Item = c('Design', 'Method', 'Required sample size', if (!is.null(x$power)) 'Power', if (!is.null(x$alpha)) 'Significance level', if (!is.null(x$conf)) 'Confidence level'),",
            "  Value = c(x$title, x$method_label %||% '', SampleSizeCalcR:::.fmt_groups(x$n, x), if (!is.null(x$power)) SampleSizeCalcR:::.fmt_pct(x$power, 1), if (!is.null(x$alpha)) paste(x$alpha, SampleSizeCalcR:::.ordinal_side(x$sides %||% 2)), if (!is.null(x$conf)) SampleSizeCalcR:::.fmt_pct(x$conf)))",
            "knitr::kable(s, col.names = c('', ''))")),
    "## Sample size paragraph", "",
    chunk("cat(unclass(do.call(ss_write, c(list(x), wa(ss_write)))))", "results = 'asis'"),
    "## Assumptions", "",
    chunk("knitr::kable(do.call(ss_assumptions, c(list(x), wa(ss_assumptions))), col.names = c('Assumption', 'Value', 'Source', 'Justification'))"),
    "## Formula and calculation steps", "",
    chunk(c("fm <- SampleSizeCalcR:::.formula_markdown(x)",
            "if (length(fm)) cat(fm, sep = '\\n') else cat(paste0('    ', x$formula), sep = '\\n')"), "results = 'asis'"),
    chunk("if (!is.null(x$steps) && nrow(x$steps)) knitr::kable(x$steps, col.names = c('Step', 'Value'))"),
    "## Adjustments", "",
    chunk(c("if (length(x$adjustments)) {",
            "  knitr::kable(data.frame(Order = seq_along(x$adjustments), Adjustment = vapply(x$adjustments, function(a) a$label, ''),",
            "    Calculation = vapply(x$adjustments, function(a) a$detail, ''), Result = vapply(x$adjustments, function(a) paste(a$to, collapse = ' / '), '')))",
            "} else cat('No adjustments were applied.')"), "results = 'asis'"),
    if (x$family != "cluster" && !(x$unit == "events")) c("## Power or precision across sample sizes", "", chunk("tryCatch(print(plot(x)), error = function(e) cat('Not available for this design.'))", "fig.width = 7, fig.height = 4")),
    if (!is.null(scenarios)) c("## Scenarios and feasibility", "",
      chunk(c("sc <- o$scenarios", "df <- as.data.frame(unclass(sc))", "df$scenario <- NULL", "if ('feasible' %in% names(df)) df$feasible <- ifelse(df$feasible, 'yes', 'no')", "knitr::kable(df, digits = 3)")),
      chunk("print(plot(o$scenarios))", "fig.width = 7, fig.height = 5")),
    if (!is.null(uncertainty)) c("## Uncertainty in the assumptions", "",
      chunk("print(summary(o$uncertainty))", "comment = ''"),
      chunk("print(plot(o$uncertainty, type = 'tornado'))", "fig.width = 7, fig.height = 4"),
      chunk("print(plot(o$uncertainty, type = 'n'))", "fig.width = 7, fig.height = 4")),
    if (!is.null(assurance)) c("## Bayesian assurance", "", chunk("print(o$assurance)", "comment = ''")),
    "## Reporting checklist", "",
    chunk(c("cl <- do.call(ss_checklist, c(list(x), wa(ss_checklist)))", "cat(attr(cl, 'guideline'), '\\n\\n')", "knitr::kable(as.data.frame(unclass(cl)), col.names = c('Item', 'Status', 'Detail'))"), "results = 'asis'"),
    "## References", "",
    chunk("cat(paste0(unclass(ss_cite(x)), collapse = '\\n\\n'))", "results = 'asis'"),
    "## Reproducibility", "",
    "The following R code reproduces every number in this report.", "",
    chunk("cat('```r\\n', unclass(ss_code(x)), if (!is.null(o$scenarios)) paste0('\\n', sub('^library\\\\(SampleSizeCalcR\\\\)\\n', '', unclass(ss_code(o$scenarios)))), '\\n```\\n', sep = '')", "results = 'asis'"),
    chunk(c("seeds <- c(o$uncertainty$seed, if (is.null(o$assurance$seed)) o$assurance$result$seed else o$assurance$seed)",
            "knitr::kable(data.frame(Item = c('R version', 'SampleSizeCalcR version', 'Report created', 'Result created', 'Rounding', if (length(seeds)) 'Random seeds'),",
            "  Value = c(R.version.string, as.character(utils::packageVersion('SampleSizeCalcR')), format(Sys.time(), '%Y-%m-%d %H:%M:%S %Z'), format(x$created, '%Y-%m-%d %H:%M:%S %Z'), x$rounding, if (length(seeds)) paste(seeds, collapse = ', '))), col.names = c('', ''))"))
  )
  rmd <- rmd[!vapply(rmd, is.null, logical(1))]
  writeLines(unlist(rmd), file.path(work, "report.Rmd"))
  out_dir <- dirname(normalizePath(file, mustWork = FALSE))
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  # HTML equations as MathML: they display in any current browser, with no internet connection
  out_fmt <- if (fmt == "html_document") {
    tryCatch(rmarkdown::html_document(math_method = "mathml"), error = function(e) fmt)
  } else fmt
  res <- rmarkdown::render(file.path(work, "report.Rmd"), output_format = out_fmt,
                           output_file = basename(file), output_dir = out_dir,
                           intermediates_dir = work, knit_root_dir = work,
                           quiet = TRUE, envir = new.env())
  if (open) utils::browseURL(res)
  invisible(res)
}

#' Bundle the report, code, assumptions and scenarios into one zip file
#'
#' @param x An `ss` object.
#' @param file Path of the `.zip` file.
#' @param ... Passed to [ss_report()].
#' @param scenarios,uncertainty,assurance Passed to [ss_report()]; scenarios
#'   are also saved as CSV.
#' @return The path to the zip file (or to a folder if zipping is not
#'   possible), invisibly.
#' @examples
#' \donttest{
#' if (rmarkdown::pandoc_available()) {
#'   x <- ss_two_props(0.15, 0.25) |> ss_adjust(dropout = 0.1)
#'   ss_bundle(x, file.path(tempdir(), "bundle.zip"))
#' }
#' }
#' @export
ss_bundle <- function(x, file = "SampleSizeCalcR_bundle.zip", ..., scenarios = NULL,
                      uncertainty = NULL, assurance = NULL) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  if (is.null(scenarios) && !is.null(x$extra$scenarios)) scenarios <- x$extra$scenarios
  dir <- file.path(tempfile("SampleSizeCalcR_bundle"), "SampleSizeCalcR_bundle")
  dir.create(dir, recursive = TRUE)
  files <- character()
  rep <- tryCatch(ss_report(x, file.path(dir, "report.html"), ..., scenarios = scenarios,
                            uncertainty = uncertainty, assurance = assurance, open = FALSE),
                  error = function(e) { message("Report skipped: ", conditionMessage(e)); NULL })
  if (!is.null(rep)) files <- c(files, rep)
  code <- c("# Reproduces the sample size calculation", paste("# SampleSizeCalcR", .pkg_version(), "-", format(Sys.time(), "%Y-%m-%d")), "",
            unclass(ss_code(x)), "print(x)", "ss_write(x)")
  if (!is.null(scenarios)) code <- c(code, "", sub("^library\\(SampleSizeCalcR\\)\n", "", unclass(ss_code(scenarios))), "print(sc)")
  writeLines(code, file.path(dir, "analysis.R"))
  files <- c(files, file.path(dir, "analysis.R"))
  af <- if (requireNamespace("jsonlite", quietly = TRUE)) file.path(dir, "assumptions.json") else if (requireNamespace("yaml", quietly = TRUE)) file.path(dir, "assumptions.yml") else NULL
  if (!is.null(af)) {
    ss_save(x, af)
    files <- c(files, af)
  }
  if (!is.null(scenarios)) {
    df <- as.data.frame(unclass(scenarios))
    utils::write.csv(df, file.path(dir, "scenarios.csv"), row.names = FALSE)
    files <- c(files, file.path(dir, "scenarios.csv"))
  }
  zipfile <- normalizePath(file, mustWork = FALSE)
  ok <- tryCatch({
    if (file.exists(zipfile)) file.remove(zipfile)
    utils::zip(zipfile, files, flags = "-j9Xq")
    file.exists(zipfile)
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!isTRUE(ok)) {
    target <- sub("\\.zip$", "", zipfile)
    dir.create(target, showWarnings = FALSE, recursive = TRUE)
    file.copy(files, target, overwrite = TRUE)
    message("Could not create a zip file; the files are in ", target)
    return(invisible(target))
  }
  invisible(zipfile)
}
