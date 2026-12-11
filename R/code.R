# Reproducible code, saving and loading ---------------------------------------

.deparse1 <- function(v) {
  if (is.null(v)) return("NULL")
  paste(deparse(v, width.cutoff = 500L), collapse = " ")
}

.call_string <- function(fun, args) {
  f <- get(fun, envir = asNamespace("SampleSizeCalcR"))
  fm <- formals(f)
  keep <- character()
  for (nm in names(args)) {
    if (nm %in% c("x")) next
    v <- args[[nm]]
    has_def <- !identical(fm[[nm]], quote(expr = ))
    def <- if (has_def) tryCatch(eval(fm[[nm]], envir = baseenv()), error = function(e) NULL) else NULL
    if (is.character(def) && length(def) > 1 && nm != "labels") def <- def[1]
    if (has_def && identical(v, def)) next
    if (has_def && is.numeric(v) && is.numeric(def) && length(v) == 1 && length(def) == 1 && isTRUE(all.equal(v, def))) next
    keep <- c(keep, paste0(nm, " = ", .deparse1(v)))
  }
  paste0(fun, "(", paste(keep, collapse = ", "), ")")
}

#' R code that reproduces a result
#'
#' @param x An `ss` or `ss_scenarios` object.
#' @param library Include `library(SampleSizeCalcR)`?
#' @return A character string of class `ss_code` (prints as code).
#' @examples
#' x <- ss_two_props(p1 = 0.15, p2 = 0.25) |> ss_adjust(dropout = 0.1)
#' ss_code(x)
#' @export
ss_code <- function(x, library = TRUE) {
  lines <- if (library) "library(SampleSizeCalcR)" else character()
  if (inherits(x, "ss_scenarios")) {
    dots <- c(attr(x, "fixed"), lapply(attr(x, "varied"), function(v) {
      vals <- unique(as.data.frame(unclass(x))[[v]])
      vals
    }))
    names(dots)[(length(attr(x, "fixed")) + 1):length(dots)] <- attr(x, "varied")
    parts <- vapply(names(dots), function(nm) paste0(nm, " = ", .deparse1(dots[[nm]])), character(1))
    fz <- attr(x, "feasible")
    fz_txt <- if (!is.null(fz)) {
      fa <- unclass(fz)
      fa <- fa[!vapply(fa, function(v) is.null(v) || identical(v, Inf) || identical(v, 0), logical(1))]
      paste0(",\n  feasible = ss_feasible(", paste(paste0(names(fa), " = ", vapply(fa, .deparse1, "")), collapse = ", "), ")")
    } else ""
    lines <- c(lines, paste0("sc <- ss_scenarios(", attr(x, "fun"), ",\n  ", paste(parts, collapse = ", "), fz_txt, ")"))
    return(structure(paste(lines, collapse = "\n"), class = "ss_code"))
  }
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  if (x$family == "cluster") {
    base <- ss_code(x$extra$base, library = FALSE)
    a <- x$args
    a$x <- NULL
    rest <- .call_string("ss_rct_cluster", a)
    rest <- sub("^ss_rct_cluster\\(", "ss_rct_cluster(base, ", rest)
    rest <- sub(", \\)$", ")", rest)
    lines <- c(lines, paste0("base <- ", sub("^x <- ", "", unclass(base))), paste0("x <- ", rest))
    return(structure(paste(lines, collapse = "\n"), class = "ss_code"))
  }
  main <- .call_string(x$fun, x$args)
  for (ac in x$adjust_calls) {
    main <- paste0(main, " |>\n  ss_adjust(", paste(paste0(names(ac), " = ", vapply(ac, .deparse1, "")), collapse = ", "), ")")
  }
  lines <- c(lines, paste0("x <- ", main))
  structure(paste(lines, collapse = "\n"), class = "ss_code")
}

#' @export
print.ss_code <- function(x, ...) {
  cat(unclass(x), "\n")
  invisible(x)
}

.save_list <- function(x) {
  a <- x$args
  is_null <- vapply(a, is.null, logical(1))
  # NULLs that differ from the default (e.g. power = NULL to solve for power) must survive the round trip
  fm <- tryCatch(formals(get(x$fun, envir = asNamespace("SampleSizeCalcR"))), error = function(e) list())
  keep_null <- names(a)[is_null & names(a) %in% names(fm) &
                          !vapply(names(a), function(nm) nm %in% names(fm) && is.null(fm[[nm]]), logical(1))]
  a <- a[!is_null]
  out <- list(SampleSizeCalcR_version = x$version, created = format(x$created, "%Y-%m-%d %H:%M:%S %Z"),
              fun = x$fun, args = a, adjust = x$adjust_calls)
  if (length(keep_null)) out$null_args <- keep_null
  if (x$family == "cluster") {
    out$args[["x"]] <- NULL
    out$base <- .save_list(x$extra$base)
  }
  out
}

#' Save and reload the assumptions behind a result
#'
#' `ss_save()` writes the function, its arguments and adjustments to a JSON
#' or YAML file (by extension) for the protocol record; `ss_load()` reads
#' it back and recalculates.
#'
#' @param x An `ss` object.
#' @param file Path ending in `.json`, `.yml` or `.yaml`.
#' @return `ss_save()`: the path, invisibly. `ss_load()`: an `ss` object.
#' @examples
#' f <- tempfile(fileext = ".json")
#' x <- ss_two_props(p1 = 0.15, p2 = 0.25) |> ss_adjust(dropout = 0.1)
#' if (requireNamespace("jsonlite", quietly = TRUE)) {
#'   ss_save(x, f)
#'   ss_load(f)
#' }
#' @export
ss_save <- function(x, file) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  lst <- .save_list(x)
  ext <- tolower(tools::file_ext(file))
  if (ext == "json") {
    if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Install jsonlite to save JSON.", call. = FALSE)
    writeLines(jsonlite::toJSON(lst, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA), file)
  } else if (ext %in% c("yml", "yaml")) {
    if (!requireNamespace("yaml", quietly = TRUE)) stop("Install yaml to save YAML.", call. = FALSE)
    yaml::write_yaml(lst, file)
  } else stop("Use a .json, .yml or .yaml file.", call. = FALSE)
  invisible(file)
}

#' @rdname ss_save
#' @export
ss_load <- function(file) {
  ext <- tolower(tools::file_ext(file))
  lst <- if (ext == "json") {
    if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Install jsonlite.", call. = FALSE)
    jsonlite::fromJSON(file, simplifyVector = TRUE)
  } else {
    if (!requireNamespace("yaml", quietly = TRUE)) stop("Install yaml.", call. = FALSE)
    yaml::read_yaml(file)
  }
  .rebuild(lst)
}

.rebuild <- function(lst) {
  f <- get(lst$fun, envir = asNamespace("SampleSizeCalcR"))
  a <- lst$args
  for (nm in lst$null_args) a[nm] <- list(NULL)
  if (!is.null(lst$base)) a$x <- .rebuild(lst$base)
  out <- do.call(f, a)
  adj <- lst$adjust
  if (is.data.frame(adj)) adj <- lapply(seq_len(nrow(adj)), function(i) as.list(adj[i, , drop = FALSE]))
  for (ac in adj) {
    ac <- ac[!vapply(ac, function(v) is.null(v) || (length(v) == 1 && is.na(v)), logical(1))]
    out <- do.call(ss_adjust, c(list(out), ac))
  }
  out
}
