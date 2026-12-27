# Tables and export -------------------------------------------------------------

.as_table_df <- function(x) {
  if (inherits(x, "ss_scenarios")) {
    df <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
    df$scenario <- NULL
    if ("feasible" %in% names(df)) df$feasible <- ifelse(df$feasible, "yes", "no")
    for (pc in intersect(c("power", "power_achieved"), names(df))) {
      if (!(pc == "power" && "power_achieved" %in% names(df))) df[[pc]] <- .fmt_pct_vec(df[[pc]])
    }
    if ("reason" %in% names(df) && !any(nzchar(df$reason), na.rm = TRUE)) df$reason <- NULL
    return(df)
  }
  if (is_ss(x)) return(as.data.frame(x))
  if (is.list(x) && all(vapply(x, is_ss, logical(1)))) {
    rows <- lapply(x, as.data.frame)
    cols <- unique(unlist(lapply(rows, names)))
    rows <- lapply(rows, function(r) { r[setdiff(cols, names(r))] <- NA; r[cols] })
    out <- do.call(rbind, rows)
    if (!is.null(names(x))) out <- cbind(label = names(x), out)
    return(out)
  }
  if (is.data.frame(x)) return(x)
  stop("Give an ss object, a list of them, or an ss_scenarios object.", call. = FALSE)
}

#' Format results as a table for a paper or supplement
#'
#' @param x An `ss` object, a (named) list of them, or an `ss_scenarios`
#'   object.
#' @param format `"markdown"`, `"html"`, `"latex"` or `"data.frame"`.
#' @param digits Digits for numbers.
#' @return A `knitr_kable` table (or a data frame).
#' @examples
#' sc <- ss_scenarios(ss_prevalence, p = c(0.1, 0.3), d = c(0.03, 0.05))
#' ss_table(sc)
#' ss_table(list(Fleiss = ss_two_props(0.15, 0.25),
#'               Arcsine = ss_two_props(0.15, 0.25, method = "arcsine")))
#' @export
ss_table <- function(x, format = c("markdown", "html", "latex", "data.frame"), digits = 3) {
  format <- match.arg(format)
  df <- .as_table_df(x)
  if (format == "data.frame") return(df)
  if (requireNamespace("knitr", quietly = TRUE)) {
    return(knitr::kable(df, format = if (format == "markdown") "pipe" else format, digits = digits, row.names = FALSE))
  }
  if (format != "markdown") stop("Install knitr for HTML or LaTeX tables.", call. = FALSE)
  fmt <- function(v) if (is.numeric(v)) format(round(v, digits)) else as.character(v)
  body <- vapply(seq_len(nrow(df)), function(i) paste0("| ", paste(vapply(df[i, ], fmt, ""), collapse = " | "), " |"), "")
  structure(c(paste0("| ", paste(names(df), collapse = " | "), " |"),
              paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"), body), class = "knitr_kable")
}

#' Export results to CSV, Excel or Word
#'
#' @param x An `ss` object, a list of them, or an `ss_scenarios` object.
#' @param file Path ending in `.csv`, `.xlsx` (needs writexl) or `.docx`
#'   (needs flextable).
#' @return The path, invisibly.
#' @examples
#' sc <- ss_scenarios(ss_prevalence, p = c(0.1, 0.3), d = c(0.03, 0.05))
#' f <- tempfile(fileext = ".csv")
#' ss_export(sc, f)
#' @export
ss_export <- function(x, file) {
  df <- .as_table_df(x)
  ext <- tolower(tools::file_ext(file))
  if (ext == "csv") {
    utils::write.csv(df, file, row.names = FALSE)
  } else if (ext == "xlsx") {
    if (!requireNamespace("writexl", quietly = TRUE)) stop("Install writexl to write .xlsx files.", call. = FALSE)
    writexl::write_xlsx(df, file)
  } else if (ext == "docx") {
    # flextable is named through a variable so that a deployed app's dependency scan does not
    # install it (and its 30-odd dependencies): the app never writes .docx tables
    ft_pkg <- "flextable"
    if (!requireNamespace(ft_pkg, quietly = TRUE)) stop("Install flextable to write .docx files.", call. = FALSE)
    ft <- getExportedValue(ft_pkg, "flextable")(df)
    ft <- getExportedValue(ft_pkg, "autofit")(ft)
    getExportedValue(ft_pkg, "save_as_docx")(ft, path = file)
  } else stop("Use a .csv, .xlsx or .docx file.", call. = FALSE)
  invisible(file)
}
