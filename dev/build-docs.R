#!/usr/bin/env Rscript
# Build the SampleSizeCalcR reference manual: one self-contained HTML file and a PDF.
#
# Run from the package folder (the one holding DESCRIPTION), after installing
# the package, because the examples and the validation appendix run it:
#
#   Rscript dev/build-docs.R
#
# Output: docs-build/SampleSizeCalcR-reference.html and docs-build/SampleSizeCalcR-reference.pdf
#
# Everything comes from the package itself: the help files in man/ (run
# roxygen2::roxygenise() first so they match the code), the groups in
# _pkgdown.yml, the reference list in R/references.R, the vignette titles and
# the app's WHO example table. Edit those, then rerun this script.
#
# The PDF is printed by Google Chrome, Chromium or Microsoft Edge. If none is
# found, set the CHROME_PATH environment variable to the browser's program.

if (!file.exists("DESCRIPTION")) stop("Run this script from the package folder.", call. = FALSE)
desc <- read.dcf("DESCRIPTION")[1, ]
pkg <- unname(desc[["Package"]])
ver <- unname(desc[["Version"]])
out_dir <- "docs-build"
dir.create(out_dir, showWarnings = FALSE)
html_file <- file.path(out_dir, paste0(pkg, "-reference.html"))
pdf_file <- file.path(out_dir, paste0(pkg, "-reference.pdf"))

suppressPackageStartupMessages(library(pkg, character.only = TRUE))
if (as.character(utils::packageVersion(pkg)) != ver) {
  warning("The installed ", pkg, " is version ", utils::packageVersion(pkg), " but the source is ", ver,
          ". Reinstall so the examples match.", call. = FALSE)
}

esc <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
tag <- function(name, ..., cls = NULL, id = NULL) {
  paste0("<", name, if (!is.null(cls)) paste0(" class='", cls, "'"), if (!is.null(id)) paste0(" id='", id, "'"), ">",
         paste0(..., collapse = ""), "</", name, ">")
}
html_table <- function(df, cls = NULL) {
  head <- paste0("<tr>", paste0("<th>", names(df), "</th>", collapse = ""), "</tr>")
  body <- apply(df, 1, function(r) paste0("<tr>", paste0("<td>", r, "</td>", collapse = ""), "</tr>"))
  paste0("<table", if (!is.null(cls)) paste0(" class='", cls, "'"), "><thead>", head, "</thead><tbody>",
         paste(body, collapse = "\n"), "</tbody></table>")
}

# ---- help files -------------------------------------------------------------------------------
rd_files <- sort(list.files("man", pattern = "\\.Rd$", full.names = TRUE))
topics <- sub("\\.Rd$", "", basename(rd_files))
# Links into other packages' help (such as shiny::runApp) cannot work in a standalone file: keep their text only
read_rd <- function(f) {
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  txt <- gsub("\\\\link\\[[A-Za-z0-9.]+:[^]]*\\]\\{([^}]*)\\}", "\\1", txt)
  con <- textConnection(txt)
  on.exit(close(con))
  tools::parse_Rd(con)
}
rds <- stats::setNames(lapply(rd_files, read_rd), topics)
rd_tag <- function(rd, name) Filter(function(x) identical(attr(x, "Rd_tag"), name), rd)
rd_text <- function(x) trimws(gsub("\\s+", " ", paste(unlist(x), collapse = "")))
titles <- vapply(rds, function(rd) rd_text(rd_tag(rd, "\\title")[[1]]), "")
aliases <- lapply(rds, function(rd) vapply(rd_tag(rd, "\\alias"), rd_text, ""))
ref_text <- vapply(rds, function(rd) {
  r <- rd_tag(rd, "\\references")
  if (length(r)) rd_text(r) else ""
}, "")

ns <- readLines("NAMESPACE")
exports <- gsub("[\"`]", "", sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", ns, value = TRUE)))
s3 <- sub("^S3method\\((.*)\\)$", "\\1", grep("^S3method\\(", ns, value = TRUE))
s3_pairs <- strsplit(gsub("[ \"]", "", s3), ",")
s3 <- vapply(s3_pairs, function(p) paste0(p[1], ".", p[2]), "")
names(s3_pairs) <- s3

# Groups of topics, as on the pkgdown site
groups <- list("All functions" = topics)
if (file.exists("_pkgdown.yml") && requireNamespace("yaml", quietly = TRUE)) {
  y <- yaml::read_yaml("_pkgdown.yml")
  if (length(y$reference)) {
    groups <- stats::setNames(lapply(y$reference, function(s) intersect(unlist(s$contents), topics)),
                              vapply(y$reference, function(s) s$title, ""))
    rest <- setdiff(topics, unlist(groups))
    if (length(rest)) groups[["Other"]] <- rest
  }
}

# The package's reference list and which topics cite each entry
refs <- get(".refs_db", envir = asNamespace(pkg))()
norm <- function(x) tolower(gsub("[^A-Za-z0-9]", "", x))
cites <- lapply(ref_text, function(t) {
  names(refs)[vapply(refs, function(r) grepl(substr(norm(r$vancouver), 1, 40), norm(t), fixed = TRUE), logical(1))]
})
ref_no <- stats::setNames(seq_along(refs), names(refs))

topic_link <- function(t, label = t) paste0("<a href='#topic-", t, "'><code>", esc(label), "</code></a>")
fun_names <- function(t) {
  f <- intersect(aliases[[t]], c(exports, s3))
  if (length(f)) f else t
}
cite_cell <- function(t) {
  k <- cites[[t]]
  other <- nzchar(ref_text[[t]]) && !length(k)
  if (!length(k) && !other) return("")
  paste(c(vapply(k, function(key) paste0("<a href='#ref-", key, "'>", esc(refs[[key]]$short), "</a>"), ""),
          if (other) "see the help page"), collapse = "; ")
}

# One help page as HTML: links between topics become links inside this document
alias_topic <- unlist(lapply(topics, function(t) stats::setNames(rep(t, length(aliases[[t]])), aliases[[t]])))
# A neutral target, rewritten to an in-document anchor below (R's own "../../pkg/html/" form is resolved
# against an installed help system and fails for a standalone file)
Links <- stats::setNames(paste0("SampleSizeCalcR-topic/", alias_topic, ".html"), names(alias_topic))
topic_html <- function(t) {
  f <- tempfile(fileext = ".html")
  utils::capture.output(suppressWarnings(suppressMessages(
    tools::Rd2HTML(rds[[t]], out = f, package = c(pkg, ver), Links = Links, Links2 = character(0)))), type = "output")
  h <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  h <- sub("(?s)^.*?(<h2)", "\\1", h, perl = TRUE)
  h <- sub("(?s)<hr />\\s*<div style=\"text-align: center;\">\\[Package.*$", "", h, perl = TRUE)
  h <- sub("(?s)</div>\\s*</body>.*$", "", h, perl = TRUE)
  h <- gsub("href=\"SampleSizeCalcR-topic/([^\"#]+)\\.html\"", "href=\"#topic-\\1\"", h)
  h <- gsub("<a href=\"[^#][^\"]*\">([^<]*)</a>", "\\1", h)
  h <- gsub("<h3", "<h4", h, fixed = TRUE)
  h <- gsub("</h3>", "</h4>", h, fixed = TRUE)
  h <- sub("<h2[^>]*>", "<h3 class='topic-title'>", h)
  h <- sub("</h2>", "</h3>", h, fixed = TRUE)
  paste0("<section class='topic' id='topic-", t, "'><div class='topic-name'>",
         paste0("<code>", esc(fun_names(t)), "</code>", collapse = " "), "</div>", h, "</section>")
}

# ---- 1 Overview -----------------------------------------------------------------------------
old <- options(width = 92)
example_x <- "x <- ss_rct_binary(p_control = 0.25, p_treatment = 0.15, dropout = 0.10)"
write_call <- paste0("ss_write(x, outcome = \"30-day surgical-site infection\",\n",
                     "         groups = c(\"chlorhexidine\", \"povidone-iodine\"),\n",
                     "         source = \"the hospital's 2024 infection audit\")")
eval(parse(text = example_x), envir = globalenv())
overview <- paste0(
  tag("h1", "1. Overview", id = "overview"),
  "<p>", pkg, " calculates the sample size, the power or the smallest detectable effect for ",
  length(get(".registry", envir = asNamespace(pkg))()), " study designs: surveys and prevalence studies, ",
  "case-control and cohort studies, incidence rates, means, lot quality assurance sampling, survival, and ",
  "randomised trials (superiority, non-inferiority, equivalence, cluster randomised, co-primary outcomes). ",
  "The formulas follow the WHO manual <em>Sample size determination in health studies</em> (Lwanga and Lemeshow, 1991), ",
  "and all 23 of its worked examples are reproduced (Appendix B).</p>",
  "<p>Every design function returns the same kind of result, an <code>ss</code> object. All other functions take ",
  "that object: adjustments, scenarios, uncertainty and Bayesian planning, design comparison, the methods paragraph, ",
  "the reporting checklist, references, R code and reports. A typical session:</p>",
  "<pre class='code'>", esc(example_x), "\nx</pre>",
  "<pre class='output'>", esc(paste(utils::capture.output(print(x)), collapse = "\n")), "</pre>",
  "<pre class='code'>", esc(write_call), "</pre>",
  "<div class='output-text'>", esc(unclass(eval(parse(text = write_call), envir = globalenv()))), "</div>",
  "<p>The point-and-click app, <code>ss_app()</code>, offers the same features in a browser on your own computer. ",
  "Section 2 lists every function by purpose and alphabetically; Section 3 has each help page in full ",
  "(the same text as <code>?function</code> in R); Section 4 lists the references and which functions use each one.</p>",
  "<p class='note'>Install: <code>install.packages(\"", pkg, "_", ver, ".tar.gz\", repos = NULL, type = \"source\")</code>. ",
  "Cite: <code>citation(\"", pkg, "\")</code>.</p>")
options(old)

# ---- 2 Function index -------------------------------------------------------------------------
idx_groups <- vapply(seq_along(groups), function(i) {
  ts <- groups[[i]]
  df <- data.frame(
    Function = vapply(ts, function(t) paste(vapply(fun_names(t), function(f) topic_link(t, f), ""), collapse = "<br>"), ""),
    Use = esc(titles[ts]),
    References = vapply(ts, cite_cell, ""),
    check.names = FALSE, stringsAsFactors = FALSE)
  paste0(tag("h3", esc(names(groups)[i]), id = paste0("index-", i)), html_table(df, "index"))
}, "")
all_funs <- sort(unique(c(exports, s3)))
az <- data.frame(
  Function = vapply(all_funs, function(f) {
    t <- unname(alias_topic[f])
    if (is.na(t)) paste0("<code>", esc(f), "</code>") else topic_link(t, f)
  }, ""),
  Kind = ifelse(all_funs %in% exports, "function", "S3 method"),
  Use = vapply(all_funs, function(f) {
    t <- unname(alias_topic[f])
    if (!is.na(t)) return(esc(titles[[t]]))
    gc <- s3_pairs[[f]]
    if (is.null(gc)) "" else paste0("<code>", gc[1], "()</code> method for <code>", gc[2], "</code> objects")
  }, ""),
  check.names = FALSE, stringsAsFactors = FALSE)
index <- paste0(
  tag("h1", "2. Function index", id = "index"),
  "<p>", length(exports), " exported functions and ", length(s3), " S3 methods, documented on ", length(topics),
  " help pages. First by purpose, then alphabetically. Click a name to go to its help page.</p>",
  tag("h2", "2.1 By purpose", id = "index-purpose"), paste(idx_groups, collapse = "\n"),
  tag("h2", "2.2 All functions A to Z", id = "index-az"), html_table(az, "index az"))

# ---- 3 Function reference ---------------------------------------------------------------------
reference <- paste0(
  tag("h1", "3. Function reference", id = "reference"),
  "<p>Each help page as R shows it, grouped as in Section 2.1. Examples are runnable as written.</p>",
  paste(vapply(seq_along(groups), function(i) {
    paste0(tag("h2", paste0("3.", i, " ", esc(names(groups)[i])), id = paste0("ref-group-", i)),
           paste(vapply(groups[[i]], topic_html, ""), collapse = "\n"))
  }, ""), collapse = "\n"))

# ---- 4 References -------------------------------------------------------------------------------
used_by <- lapply(names(refs), function(k) topics[vapply(cites, function(v) k %in% v, logical(1))])
names(used_by) <- names(refs)
ref_items <- vapply(names(refs), function(k) {
  u <- used_by[[k]]
  paste0("<li id='ref-", k, "'>", esc(refs[[k]]$vancouver),
         "<div class='used'>", if (length(u)) paste0("Used by: ", paste(vapply(u, function(t) topic_link(t, fun_names(t)[1]), ""), collapse = ", "))
         else "Kept in the package's reference list; not attached to a function.", "</div></li>")
}, "")
references <- paste0(
  tag("h1", "4. References", id = "references"),
  "<p>The methodological sources behind the formulas, in Vancouver style, each with the functions that use it. ",
  "In R, <code>ss_cite(x)</code> lists the references for a result <code>x</code> in Vancouver, APA or short form, ",
  "and <code>ss_write()</code> cites them in the methods paragraph. The list lives in <code>.refs_db()</code> in ",
  "<code>R/references.R</code>.</p>",
  "<ol class='refs'>", paste(ref_items, collapse = "\n"), "</ol>",
  "<p>Also cited on one help page: Higgins JPT et al. <em>Cochrane Handbook for Systematic Reviews of Interventions</em>, ",
  "section 6.5.2 (", topic_link("sd_from_ci", "sd_from_ci"), ").</p>")

# ---- 5 Appendices -------------------------------------------------------------------------------
opts <- data.frame(
  Option = c("<code>SampleSizeCalcR.round</code>", "<code>SampleSizeCalcR.ascii</code>", "<code>SampleSizeCalcR.templates</code>"),
  Default = c("<code>\"ceiling\"</code>", "<code>FALSE</code>", "the package's <code>methods_en.txt</code>"),
  Effect = c("How sample sizes are rounded: <code>\"ceiling\"</code> (up), <code>\"nearest\"</code> or <code>\"none\"</code>.",
             "Print plain ASCII instead of the plus-minus sign and rule lines.",
             "Path to your own copy of the methods-paragraph templates, to change the wording or the language."),
  check.names = FALSE, stringsAsFactors = FALSE)

who <- tryCatch({
  env <- new.env()
  sys.source(file.path("inst", "app", "R", "helpers.R"), envir = env)
  w <- env$who_table()
  w$Match <- ifelse(w$`WHO manual` == w$SampleSizeCalcR, "same", "see note")
  w$`WHO manual` <- format(w$`WHO manual`, big.mark = ",")
  w$SampleSizeCalcR <- format(w$SampleSizeCalcR, big.mark = ",")
  html_table(w, "who")
}, error = function(e) paste0("<p>Could not compute the table: ", esc(conditionMessage(e)), "</p>"))

vig <- list.files("vignettes", pattern = "\\.(Rmd|qmd)$", full.names = TRUE)
vig_df <- data.frame(
  Guide = vapply(vig, function(f) {
    t <- grep("^title:", readLines(f, n = 10), value = TRUE)[1]
    esc(gsub("^title:\\s*\"?|\"?\\s*$", "", t))
  }, ""),
  `Open in R` = paste0("<code>vignette(\"", sub("\\.(Rmd|qmd)$", "", basename(vig)), "\", package = \"", pkg, "\")</code>"),
  check.names = FALSE, stringsAsFactors = FALSE)

appendix <- paste0(
  tag("h1", "5. Appendices", id = "appendices"),
  tag("h2", "A. Options", id = "app-options"),
  "<p>Set with <code>options()</code>, for example <code>options(SampleSizeCalcR.round = \"nearest\")</code>.</p>",
  html_table(opts),
  tag("h2", "B. Validation against the WHO manual", id = "app-who"),
  "<p>The 23 worked examples of Lwanga and Lemeshow (1991), recalculated by this version of ", pkg,
  " while this manual was built. The package's tests also check every number in the Biostatistics with R chapter ",
  "and agreement with <code>stats::power.prop.test</code>, <code>stats::power.t.test</code>, epiR and pwr.</p>",
  who,
  tag("h2", "C. Long-form guides (vignettes)", id = "app-vignettes"),
  html_table(vig_df))

# ---- assemble -------------------------------------------------------------------------------------
toc <- paste0(
  "<nav class='toc' id='contents'><h2>Contents</h2><ol>",
  "<li><a href='#overview'>Overview</a></li>",
  "<li><a href='#index'>Function index</a><ol><li><a href='#index-purpose'>By purpose</a></li><li><a href='#index-az'>All functions A to Z</a></li></ol></li>",
  "<li><a href='#reference'>Function reference</a><ol>",
  paste0("<li><a href='#ref-group-", seq_along(groups), "'>", esc(names(groups)), "</a></li>", collapse = ""),
  "</ol></li>",
  "<li><a href='#references'>References</a></li>",
  "<li><a href='#appendices'>Appendices</a><ol><li><a href='#app-options'>Options</a></li><li><a href='#app-who'>Validation against the WHO manual</a></li><li><a href='#app-vignettes'>Long-form guides</a></li></ol></li>",
  "</ol></nav>")

cover <- paste0(
  "<header class='cover'><div class='kicker'>R package reference manual</div>",
  "<h1 class='cover-title'>", pkg, "</h1>",
  "<div class='cover-sub'>Sample size and power with manuscript-ready reporting</div>",
  "<div class='cover-meta'>Version ", ver, " &middot; ", length(exports), " functions &middot; ", length(topics),
  " help pages &middot; ", length(refs), " references</div>",
  "<div class='cover-meta'>Built ", format(Sys.Date(), "%d %B %Y"), " with ", esc(R.version.string), "</div></header>")

css <- "
:root { --ink: #1d2733; --muted: #5b6b7f; --rule: #e3e8ef; --accent: #2f6db3; --code-bg: #f5f7fa; }
* { box-sizing: border-box; }
body { font-family: 'Segoe UI', system-ui, -apple-system, Roboto, 'Helvetica Neue', Arial, sans-serif; color: var(--ink);
       font-size: 15px; line-height: 1.55; max-width: 980px; margin: 0 auto; padding: 32px 28px 80px; background: #fff; }
a { color: var(--accent); text-decoration: none; } a:hover { text-decoration: underline; }
code, pre { font-family: 'JetBrains Mono', 'SFMono-Regular', Menlo, Consolas, 'Liberation Mono', monospace; font-size: 0.86em; }
pre { background: var(--code-bg); border: 1px solid var(--rule); border-radius: 6px; padding: 10px 12px; white-space: pre-wrap;
      word-break: break-word; }
pre.output { background: #fff; border-left: 3px solid var(--accent); }
.output-text { border-left: 3px solid var(--accent); background: #fbfcfe; padding: 10px 14px; margin: 8px 0 16px; }
h1 { font-size: 1.9em; color: #1f3b5c; border-bottom: 2px solid #1f3b5c; padding-bottom: 6px; margin-top: 48px; }
h2 { font-size: 1.4em; color: #1f3b5c; margin-top: 36px; }
h3 { font-size: 1.15em; margin: 28px 0 8px; }
h4 { font-size: 0.95em; text-transform: uppercase; letter-spacing: 0.04em; color: var(--muted); margin: 18px 0 6px; }
table { border-collapse: collapse; width: 100%; margin: 8px 0 18px; font-size: 0.92em; }
th { text-align: left; background: #f0f3f7; border-bottom: 1px solid #cfd8e3; padding: 6px 8px; }
td { border-bottom: 1px solid var(--rule); padding: 6px 8px; vertical-align: top; }
tr { break-inside: avoid; }
td p { margin: 0 0 4px; }
table.index td:first-child { width: 32%; } table.index td:last-child { width: 26%; color: var(--muted); }
table.az td:nth-child(2) { width: 12%; color: var(--muted); }
.cover { padding: 80px 0 40px; border-bottom: 2px solid #1f3b5c; margin-bottom: 24px; }
.kicker { text-transform: uppercase; letter-spacing: 0.12em; color: var(--muted); font-size: 0.85em; }
.cover-title { font-size: 3.2em; border: none; margin: 8px 0 4px; padding: 0; }
.cover-sub { font-size: 1.35em; color: #1f3b5c; margin-bottom: 18px; }
.cover-meta { color: var(--muted); }
.toc h2 { margin-top: 12px; } .toc ol { line-height: 1.8; } .toc ol ol { list-style: lower-alpha; }
.topic { border-top: 1px solid var(--rule); margin-top: 28px; padding-top: 8px; }
.topic-name code { font-size: 1.05em; font-weight: 600; color: #1f3b5c; background: var(--code-bg); padding: 2px 6px;
                    border-radius: 4px; margin-right: 6px; }
.topic-title { margin-top: 6px; }
.topic > table td:first-child { width: 24%; }
.refs li { margin-bottom: 10px; } .used { color: var(--muted); font-size: 0.9em; margin-top: 2px; }
.note { color: var(--muted); }
.to-top { position: fixed; right: 18px; bottom: 18px; background: #1f3b5c; color: #fff; padding: 6px 12px; border-radius: 6px;
          font-size: 0.85em; }
.to-top:hover { text-decoration: none; opacity: 0.9; }
@page :first { @bottom-center { content: none; } }
@page { size: A4; margin: 16mm 14mm 18mm 14mm;
        @bottom-center { content: counter(page); font-family: system-ui, Arial, sans-serif; font-size: 9pt; color: #5b6b7f; } }
@media print {
  body { max-width: none; padding: 0; font-size: 10pt; }
  .to-top { display: none; }
  .cover { padding-top: 220px; break-after: page; }
  h1.cover-title { break-before: auto; }
  .toc { break-after: page; }
  h1 { break-before: page; margin-top: 0; }
  h2, h3, h4, .topic-name { break-after: avoid; }
  pre { break-inside: avoid; }
  a { color: inherit; }
}
"

page <- paste0(
  "<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width, initial-scale=1'>",
  "<title>", pkg, " ", ver, " reference manual</title><style>", css, "</style></head><body>",
  cover, toc, overview, index, reference, references, appendix,
  "<a class='to-top' href='#contents'>Contents</a></body></html>")
writeLines(enc2utf8(page), html_file, useBytes = TRUE)
message("Wrote ", html_file)

# ---- PDF ----------------------------------------------------------------------------------------
find_browser <- function() {
  pf <- Sys.getenv(c("PROGRAMFILES", "PROGRAMFILES(X86)", "LOCALAPPDATA"))
  pf <- pf[nzchar(pf)]
  cand <- c(Sys.getenv("CHROME_PATH"),
            Sys.which(c("google-chrome", "google-chrome-stable", "chromium", "chromium-browser", "chrome",
                        "microsoft-edge", "msedge")),
            "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
            "/Applications/Chromium.app/Contents/MacOS/Chromium",
            "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge",
            if (length(pf)) file.path(pf, "Google/Chrome/Application/chrome.exe"),
            if (length(pf)) file.path(pf, "Microsoft/Edge/Application/msedge.exe"))
  cand <- unname(cand[nzchar(cand) & file.exists(cand)])
  if (length(cand)) cand[1] else ""
}
browser <- find_browser()
if (!nzchar(browser)) {
  message("No Chrome, Chromium or Edge found, so no PDF. Open ", html_file,
          " in a browser and print it to PDF, or set CHROME_PATH and rerun.")
} else {
  if (file.exists(pdf_file)) file.remove(pdf_file)
  url <- paste0("file://", if (.Platform$OS.type == "windows") "/", normalizePath(html_file, winslash = "/"))
  pdf_abs <- file.path(normalizePath(out_dir, winslash = "/"), basename(pdf_file))
  args <- c("--headless", "--disable-gpu", "--no-pdf-header-footer", "--print-to-pdf-no-header",
            paste0("--print-to-pdf=", pdf_abs),
            if (identical(unname(Sys.info()[["user"]]), "root")) "--no-sandbox", url)
  system2(browser, shQuote(args), stdout = FALSE, stderr = FALSE)
  if (file.exists(pdf_file)) message("Wrote ", pdf_file) else message("The browser did not write the PDF; print ", html_file, " from a browser instead.")
}
