# Internal utilities -------------------------------------------------------

.opt <- function(name, default) getOption(paste0("SampleSizeCalcR.", name), default)

#' Round a sample size
#'
#' Rounds up by default (the conservative choice). `"nearest"` reproduces
#' tables that round to the nearest integer, such as Tables 1-2 of the WHO
#' manual; `"none"` keeps the exact value.
#'
#' @param x Numeric sample size(s).
#' @param how `"ceiling"`, `"nearest"` or `"none"`. Defaults to
#'   `getOption("SampleSizeCalcR.round", "ceiling")`.
#' @return Numeric vector.
#' @examples
#' ss_round(384.16)
#' ss_round(384.16, "nearest")
#' @export
ss_round <- function(x, how = NULL) {
  if (is.null(how)) how <- .opt("round", "ceiling")
  how <- match.arg(how, c("ceiling", "nearest", "none"))
  switch(how,
         ceiling = ceiling(x - 1e-7),
         nearest = round(x),
         none = x)
}

.z_alpha <- function(alpha, sides) stats::qnorm(1 - alpha / sides)
.z_conf <- function(conf) stats::qnorm(1 - (1 - conf) / 2)
.z_beta <- function(power) stats::qnorm(power)

# Parse a proportion given as 0.2 or "20%".
.as_prop <- function(x, name, allow_null = FALSE, closed = FALSE) {
  if (missing(x)) .stop_need(name)
  if (is.null(x)) {
    if (allow_null) return(NULL)
    .stop_need(name)
  }
  if (is.character(x)) {
    s <- trimws(x)
    if (grepl("%$", s)) {
      v <- suppressWarnings(as.numeric(sub("%$", "", s)))
      if (is.na(v)) stop(sprintf("`%s` = \"%s\" is not a number.", name, x), call. = FALSE)
      x <- v / 100
    } else {
      v <- suppressWarnings(as.numeric(s))
      if (is.na(v)) stop(sprintf("`%s` = \"%s\" is not a number.", name, x), call. = FALSE)
      x <- v
    }
  }
  if (!is.numeric(x) || length(x) != 1 || is.na(x)) {
    stop(sprintf("`%s` must be a single number.", name), call. = FALSE)
  }
  bad <- if (closed) (x < 0 || x > 1) else (x <= 0 || x >= 1)
  if (bad) {
    hint <- if (x > 1 && x <= 100) sprintf(" Did you mean %s (or \"%s%%\")?", x / 100, x) else ""
    rng <- if (closed) "between 0 and 1" else "strictly between 0 and 1"
    stop(.with_example(sprintf("`%s` must be a proportion %s (got %s).%s Proportions can be written 0.2 or \"20%%\".",
                               name, rng, x, hint)), call. = FALSE)
  }
  x
}

.as_pos <- function(x, name, allow_null = FALSE, allow_inf = FALSE) {
  if (missing(x)) .stop_need(name)
  if (is.null(x)) {
    if (allow_null) return(NULL)
    .stop_need(name)
  }
  if (is.character(x) && length(x) == 1 && !is.na(suppressWarnings(as.numeric(sub("%$", "", trimws(x)))))) {
    v <- as.numeric(sub("%$", "", trimws(x)))
    x <- if (grepl("%$", trimws(x))) v / 100 else v
  }
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x <= 0 ||
      (!allow_inf && !is.finite(x))) {
    stop(.with_example(sprintf("`%s` must be a single positive number (got %s).", name,
                               paste(format(x), collapse = ", "))), call. = FALSE)
  }
  x
}

.as_num <- function(x, name, allow_null = FALSE) {
  if (missing(x)) .stop_need(name)
  if (is.null(x)) {
    if (allow_null) return(NULL)
    .stop_need(name)
  }
  if (is.character(x) && length(x) == 1 && !is.na(suppressWarnings(as.numeric(sub("%$", "", trimws(x)))))) {
    v <- as.numeric(sub("%$", "", trimws(x)))
    x <- if (grepl("%$", trimws(x))) v / 100 else v
  }
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || !is.finite(x)) {
    stop(sprintf("`%s` must be a single finite number.", name), call. = FALSE)
  }
  x
}

.as_sides <- function(sides) {
  if (is.character(sides)) {
    s <- tolower(sides)
    sides <- if (grepl("one|1", s)) 1 else if (grepl("two|2", s)) 2 else NA
  }
  if (!sides %in% c(1, 2)) stop("`sides` must be 1 or 2.", call. = FALSE)
  as.numeric(sides)
}

.as_rate <- function(x, name, allow_null = FALSE) {
  if (missing(x)) .stop_need(name)
  if (is.null(x)) {
    if (allow_null) return(NULL)
    .stop_need(name)
  }
  if (is.character(x)) x <- .as_prop(x, name)
  .as_pos(x, name)
}

.as_n <- function(n, name = "n") {
  if (is.null(n)) return(NULL)
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1) {
    stop(sprintf("`%s` must be a single number of at least 1.", name), call. = FALSE)
  }
  n
}

# Exactly one of the listed quantities must be NULL; return its name.
.solve_target <- function(...) {
  x <- list(...)
  miss <- names(x)[vapply(x, is.null, logical(1))]
  eff_missing <- setdiff(miss, c("n", "power"))
  if (length(miss) == 2 && "n" %in% miss && length(eff_missing) == 1) .stop_need(eff_missing)
  if (length(miss) != 1) {
    nm <- names(x)
    msg <- sprintf(
      "Leave exactly one of %s as NULL to say what to solve for (%s).",
      paste0("`", nm, "`", collapse = ", "),
      if (length(miss) == 0) "none is NULL" else paste(length(miss), "are NULL"))
    tips <- c(if ("n" %in% nm) "For the sample size, leave out `n`.",
              if (all(c("n", "power") %in% nm)) "For the power with a fixed sample size, give `n` and set `power = NULL`.",
              if (length(setdiff(nm, c("n", "power")))) sprintf("For the smallest detectable effect, give `n` and leave out `%s`.", setdiff(nm, c("n", "power"))[1]),
              "Or let sample_size() decide: give what you know and leave out what you want.")
    stop(.with_example(paste(c(msg, tips), collapse = "\n")), call. = FALSE)
  }
  miss
}

.fmt_pct <- function(p, digits = NULL) {
  if (is.null(p) || length(p) == 0 || is.na(p)) return("NA")
  v <- 100 * p
  if (is.null(digits)) {
    digits <- if (abs(v - round(v)) < 1e-8) 0 else if (abs(10 * v - round(10 * v)) < 1e-6) 1 else 2
  }
  paste0(formatC(v, format = "f", digits = digits), "%")
}

.fmt_int <- function(x) {
  out <- formatC(round(x), format = "f", digits = 0, big.mark = ",")
  out[is.infinite(x)] <- "infinite"
  out[is.na(x)] <- "NA"
  out
}

.fmt_num <- function(x, digits = 2) {
  if (is.null(x) || length(x) == 0) return("NA")
  vapply(x, function(v) {
    if (is.na(v)) return("NA")
    if (!is.finite(v)) return(if (v > 0) "Inf" else "-Inf")
    s <- formatC(signif(v, digits + 2), format = "fg", digits = digits + 2, big.mark = ",")
    s <- trimws(s)
    if (grepl("\\.", s)) s <- sub("\\.?0+$", "", s)
    s
  }, character(1))
}

.fmt_pts <- function(d) {
  paste0(.fmt_num(100 * d, 1), " percentage point", if (abs(100 * d - 1) < 1e-9) "" else "s")
}

.ordinal_side <- function(sides) if (sides == 1) "one-sided" else "two-sided"

# Smallest integer n with f(n) TRUE. With monotone = TRUE, f is assumed
# FALSE then TRUE (doubling + bisection from `lo`, in either direction);
# with monotone = FALSE (saw-tooth power of exact tests) a linear scan from
# below `lo` returns the first n that meets the target.
.first_n <- function(f, lo = 1, hi = 1e7, monotone = TRUE) {
  lo <- max(1, floor(lo))
  if (!monotone) {
    n <- lo
    while (n > 1 && f(n)) n <- max(1, floor(n * 0.8))
    while (!f(n)) {
      n <- n + 1
      if (n > hi) stop("No sample size up to ", hi, " meets the target.", call. = FALSE)
    }
    return(n)
  }
  if (f(lo)) {
    b <- lo
    step <- 1
    a <- lo - step
    while (a >= 1 && f(a)) {
      b <- a
      step <- step * 2
      a <- b - step
    }
    a <- max(a, 0)
    while (b - a > 1) {
      m <- floor((a + b) / 2)
      if (m >= 1 && f(m)) b <- m else a <- m
    }
    return(b)
  }
  step <- 1
  cur <- lo
  while (!f(cur + step)) {
    cur <- cur + step
    step <- step * 2
    if (cur > hi) stop("No sample size up to ", hi, " meets the target.", call. = FALSE)
  }
  a <- cur
  b <- cur + step
  while (b - a > 1) {
    m <- floor((a + b) / 2)
    if (f(m)) b <- m else a <- m
  }
  b
}

# Solve a continuous monotone equation g(x) = 0 on an interval with
# automatic extension.
.root <- function(g, interval, ...) {
  out <- tryCatch(stats::uniroot(g, interval, tol = 1e-10, ...)$root,
                  error = function(e) NA_real_)
  out
}

.capture_args <- function(env) {
  a <- as.list(env)
  a[order(match(names(a), names(a)))]
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# The version is looked up once per session: every ss object records it, and reading the
# package's DESCRIPTION each time made simulation-based functions (assurance, uncertainty)
# several times slower.
.pkg_cache <- new.env(parent = emptyenv())
.pkg_version <- function() {
  if (is.null(.pkg_cache$version))
    .pkg_cache$version <- tryCatch(as.character(utils::packageVersion("SampleSizeCalcR")), error = function(e) "dev")
  .pkg_cache$version
}

# Evaluates expr in light mode: ss objects built inside skip their step-by-step
# explanation, which is never shown for the intermediate objects of a simulation
# (one per prior draw in ss_assurance()). Results are unchanged.
.light <- function(expr) {
  old <- .pkg_cache$light
  .pkg_cache$light <- TRUE
  on.exit(.pkg_cache$light <- old)
  expr
}

.utf8 <- function() isTRUE(l10n_info()[["UTF-8"]]) && !isTRUE(getOption("SampleSizeCalcR.ascii"))
.pm <- function() if (.utf8()) "\u00b1" else "+/-"
.hr_char <- function() if (.utf8()) "\u2500" else "-"

# Errors that say what to do -------------------------------------------------

# What common inputs mean, for messages.
.arg_help <- c(
  p = "the expected proportion (prevalence)", d = "the absolute precision (half-width of the confidence interval)",
  rel = "the relative precision", p0 = "the proportion under the null hypothesis (or among controls / the unexposed)",
  pa = "the anticipated proportion", p1 = "the proportion in group 1", p2 = "the proportion in group 2",
  p_control = "the proportion with the outcome in the control arm", p_treatment = "the proportion in the intervention arm",
  or = "the odds ratio to detect", rr = "the relative risk to detect", hr = "the hazard ratio to detect",
  delta = "the difference in means to detect", sd = "the standard deviation", sd_diff = "the SD of the paired differences",
  sd_within = "the within-subject standard deviation", mu0 = "the mean under the null hypothesis",
  mua = "the anticipated mean", lambda = "the expected rate", lambda0 = "the rate under the null hypothesis",
  lambdaa = "the anticipated rate", lambda1 = "the rate in group 1", lambda2 = "the rate in group 2",
  alpha = "the significance level", power = "the power", conf = "the confidence level",
  r = "the correlation to detect", r1 = "the correlation in group 1", r2 = "the correlation in group 2",
  f = "Cohen's f (or \"small\", \"medium\", \"large\")", f2 = "Cohen's f-squared (or \"small\", \"medium\", \"large\")",
  w = "Cohen's w (or \"small\", \"medium\", \"large\")", k = "the number of groups", df = "the degrees of freedom",
  sens = "the expected sensitivity", spec = "the expected specificity", prev = "the prevalence of the condition in the study sample",
  auc = "the expected area under the ROC curve", kappa = "the expected kappa", kappa0 = "the kappa under the null hypothesis",
  icc = "the intracluster correlation", steps = "the number of steps", cluster_size = "the number of people per cluster per period",
  measures = "the number of repeated measurements", rho = "the correlation between repeated measurements",
  p10 = "the proportion of pairs with a positive first result only", p01 = "the proportion of pairs with a positive second result only",
  x = "an ss result"
)

# The design function that is running, if any (also through do.call).
.caller_fun <- function() {
  ns <- asNamespace("SampleSizeCalcR")
  cand <- names(.registry())
  for (i in rev(seq_len(sys.nframe()))) {
    cl <- sys.call(i)[[1]]
    if (is.symbol(cl) && as.character(cl) %in% cand) return(as.character(cl))
    if (is.call(cl) && identical(cl[[1]], as.symbol("::")) && as.character(cl[[3]]) %in% cand) return(as.character(cl[[3]]))
    f <- sys.function(i)
    for (nm in cand) if (identical(f, get(nm, envir = ns))) return(nm)
  }
  NULL
}

# A working call built from the registry's example values: the inputs the
# user must think about (no default, or a NULL default).
.example_call <- function(fun) {
  reg <- .registry()[[fun]]
  if (is.null(reg)) return(NULL)
  fm <- formals(get(fun, envir = asNamespace("SampleSizeCalcR")))
  need <- names(reg$inputs)[vapply(names(reg$inputs), function(nm) {
    nm %in% names(fm) && (identical(fm[[nm]], quote(expr = )) || is.null(fm[[nm]]))
  }, logical(1))]
  need <- need[vapply(need, function(nm) !is.null(reg$inputs[[nm]]$default) && !identical(reg$inputs[[nm]]$default, "auto"), logical(1))]
  vals <- vapply(need, function(nm) {
    d <- reg$inputs[[nm]]$default
    v <- if (is.character(d)) paste0("\"", d, "\"") else format(d)
    if (length(v) > 1) paste0("c(", paste(v, collapse = ", "), ")") else v
  }, character(1))
  paste0(fun, "(", paste(paste(need, "=", vals), collapse = ", "), ")")
}

.with_example <- function(msg, fun = .caller_fun()) {
  ex <- if (!is.null(fun)) .example_call(fun) else NULL
  if (is.null(ex)) msg else paste0(msg, "\nA working example: ", ex)
}

.stop_need <- function(name) {
  fun <- .caller_fun()
  what <- .all_arg_help()[name]
  msg <- sprintf("%s needs `%s`%s.", if (is.null(fun)) "This calculation" else paste0(fun, "()"), name,
                 if (is.na(what)) "" else paste0(", ", what))
  stop(.with_example(msg, fun), call. = FALSE)
}
