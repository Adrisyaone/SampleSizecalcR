# The ss result object ------------------------------------------------------

.new_ss <- function(fun, args, family, title, approach, solved_for,
                    groups = "Sample", n_raw = NULL, n = NULL,
                    unit = "participants", group_word = "per group",
                    rounding = NULL, inputs = list(), params = character(),
                    power = NULL, target_power = NULL, alpha = NULL,
                    sides = NULL, conf = NULL, method = NULL,
                    method_label = NULL, formula = NULL, steps = NULL,
                    refs = character(), notes = character(), effect = NULL,
                    precision = NULL, extra = list()) {
  if (solved_for == "n") {
    n <- ss_round(n_raw, rounding)
  } else if (is.null(n_raw)) {
    n_raw <- n
  }
  names(n) <- groups
  names(n_raw) <- groups
  args <- .clean_args(fun, args)
  x <- list(
    fun = fun, args = args, family = family, title = title,
    approach = approach, solved_for = solved_for, groups = groups,
    group_word = group_word, unit = unit,
    n_raw = n_raw, n_unadjusted = n, n = n, n_total = sum(n),
    adjustments = list(), adjust_calls = list(),
    inputs = inputs, params = params, power = power,
    target_power = target_power, alpha = alpha, sides = sides, conf = conf,
    method = method, method_label = method_label, formula = formula,
    steps = if (isTRUE(.pkg_cache$light)) NULL else steps, refs = refs, notes = notes, effect = effect,
    precision = precision, extra = extra,
    rounding = rounding %||% .opt("round", "ceiling"),
    version = .pkg_version(), r_version = paste(R.version$major, R.version$minor, sep = "."),
    created = Sys.time()
  )
  class(x) <- "ss"
  x
}

# Replace unresolved match.arg() choice vectors by their first element.
.clean_args <- function(fun, args) {
  f <- tryCatch(get(fun, envir = asNamespace("SampleSizeCalcR")), error = function(e) NULL)
  if (is.null(f)) return(args)
  fm <- formals(f)
  for (nm in intersect(names(args), names(fm))) {
    if (nm == "labels") next
    a <- args[[nm]]
    if (is.character(a) && length(a) > 1) {
      def <- tryCatch(eval(fm[[nm]]), error = function(e) NULL)
      if (identical(a, def)) args[[nm]] <- a[1]
    }
  }
  args
}

#' Is this an ss result?
#' @param x Any object.
#' @return Logical.
#' @export
is_ss <- function(x) inherits(x, "ss")

.rule <- function(text, width = 72) {
  line <- paste0(strrep(.hr_char(), 2), " ", text, " ")
  pad <- max(2, width - nchar(line))
  paste0(line, strrep(.hr_char(), pad))
}

.fmt_groups <- function(n, x, total = TRUE) {
  unit <- x$unit
  unit_txt <- if (unit %in% c("participants")) "" else paste0(" ", unit)
  if (length(n) == 1) {
    return(paste0(.fmt_int(n), unit_txt))
  }
  if (length(unique(n)) == 1 && !isTRUE(x$extra$named_groups)) {
    out <- paste0(.fmt_int(n[1]), unit_txt, " ", x$group_word)
  } else {
    out <- paste(paste(names(n), .fmt_int(n)), collapse = ", ")
    if (nzchar(unit_txt)) out <- paste0(out, unit_txt)
  }
  if (total) out <- paste0(out, " (", .fmt_int(sum(n)), " total)")
  out
}

.result_lines <- function(x) {
  lines <- character()
  if (x$solved_for == "n") {
    lines["Required"] <- .fmt_groups(x$n_unadjusted, x)
    for (a in x$adjustments) {
      lines[a$label] <- .fmt_groups(a$to, x)
    }
    if (!is.null(x$power) && x$approach == "power") {
      lines["Power achieved"] <- .fmt_pct(x$power, 1)
    }
  } else if (x$solved_for == "power") {
    lines[paste0("Power with ", .fmt_groups(x$n, x, total = FALSE))] <- .fmt_pct(x$power, 1)
  } else if (x$solved_for == "effect") {
    lines["Sample size"] <- .fmt_groups(x$n, x)
    lines[paste("Smallest detectable", x$effect$label)] <- x$effect$display
  } else if (x$solved_for == "precision") {
    lines["Sample size"] <- .fmt_groups(x$n, x)
    lines["Achievable precision"] <- x$precision$display
  }
  alt <- .alt_methods_line(x)
  if (!is.null(alt)) lines["Other formulas"] <- alt
  lines
}

# Answer-first headline: the one line most readers want.
.headline <- function(x) {
  grp <- function(n) {
    tot <- paste(.fmt_int(sum(n)), .unit_word(x, sum(n)))
    if (length(n) == 1) return(tot)
    inner <- if (length(unique(n)) == 1) paste(.fmt_int(n[1]), x$group_word)
             else paste(paste(.fmt_int(n), tolower(names(n))), collapse = ", ")
    paste0(tot, " (", inner, ")")
  }
  out <- switch(x$solved_for,
    n = {
      s <- grp(x$n)
      if (length(x$adjustments)) s <- paste(s, "after adjustment")
      s
    },
    power = paste0("power is ", .fmt_pct(x$power, 1), " with ", grp(x$n)),
    effect = paste0("the smallest detectable ", x$effect$label, " is ", x$effect$display,
                    if (!is.null(x$target_power)) paste0(" at ", .fmt_pct(x$target_power), " power") else "",
                    " with ", grp(x$n)),
    precision = paste0("a precision of ", x$precision$display, " with ", grp(x$n)),
    NULL)
  if (is.null(out)) return(NULL)
  ex <- x$extra
  if (!is.null(ex$clusters)) {
    cl <- ex$clusters
    out <- paste0(out, "; ", if (length(unique(cl)) == 1 && length(cl) > 1) paste(.fmt_int(cl[1]), "clusters", x$group_word) else paste(.fmt_int(sum(cl)), "clusters"))
  }
  if (!is.null(ex$events) && x$unit != "events") out <- paste0(out, "; ", .fmt_int(sum(ex$events)), " events")
  paste("Answer:", out)
}

.method_short <- c(fleiss = "Fleiss", fleiss_cc = "Fleiss with CC", kelsey = "Kelsey",
                   unpooled = "Unpooled", arcsine = "Arcsine", who = "WHO")

# OpenEpi-style: the other standard formulas, side by side.
.alt_methods_line <- function(x) {
  if (!isTRUE(.opt("show_methods", TRUE))) return(NULL)
  if (!x$family %in% c("two_props", "casecontrol", "cohort", "rct_binary") || x$solved_for != "n") return(NULL)
  if (x$family == "rct_binary" && !identical(x$inputs[["hypothesis"]] %||% "superiority", "superiority")) return(NULL)
  meths <- setdiff(c("fleiss", "kelsey", "fleiss_cc"), x$method)
  equal <- length(unique(x$n_unadjusted)) == 1
  vals <- vapply(meths, function(m) {
    o <- tryCatch(suppressMessages(suppressWarnings(.update_any(x, list(method = m)))), error = function(e) NULL)
    if (is.null(o)) return(NA_character_)
    nn <- o$n_unadjusted
    paste(.method_short[[m]], paste(.fmt_int(if (equal) nn[1] else nn), collapse = "/"))
  }, character(1))
  vals <- vals[!is.na(vals)]
  if (!length(vals)) return(NULL)
  suffix <- if (length(x$n) < 2) "" else if (equal) paste0(" ", x$group_word)
            else paste0(" (", paste(tolower(names(x$n)), collapse = " / "), ")")
  paste0(paste(vals, collapse = ", "), suffix)
}

.print_rows <- function(rows, indent = 2) {
  if (length(rows) == 0) return(invisible())
  w <- max(nchar(names(rows)), 20)
  for (i in seq_along(rows)) {
    cat(strrep(" ", indent), formatC(names(rows)[i], width = -w), "  ", rows[[i]], "\n", sep = "")
  }
}

#' Print, summarise and convert ss results
#'
#' `print()` opens with a one-line answer, then shows the inputs, method and
#' result. `summary()` adds the formula, each calculation step and the
#' references.
#'
#' For two-group binary outcomes (two proportions, case-control, cohort and
#' binary-outcome trials) `print()` also shows what the other standard
#' formulas give (Fleiss, Kelsey, Fleiss with continuity correction), side by
#' side as in OpenEpi. Turn these off with `options(SampleSizeCalcR.show_methods =
#' FALSE)`, and the answer line with `options(SampleSizeCalcR.headline = FALSE)`.
#'
#' @param x,object An `ss` object.
#' @param ... Ignored.
#' @return `x`, invisibly (print); a list of class `summary.ss` (summary);
#'   a one-row data frame (as.data.frame).
#' @name ss-methods
#' @examples
#' x <- ss_prevalence(p = 0.2, d = 0.05)
#' x
#' summary(x)
#' as.data.frame(x)
NULL

#' @rdname ss-methods
#' @export
print.ss <- function(x, ...) {
  cat(.rule(paste("Sample size:", x$title)), "\n")
  if (isTRUE(.opt("headline", TRUE))) {
    h <- .headline(x)
    if (!is.null(h)) cat("  ", h, "\n\n", sep = "")
  }
  rows <- x$params
  if (!is.null(x$method_label)) rows <- c(rows, Method = x$method_label)
  rows <- c(rows, .result_lines(x))
  .print_rows(rows)
  if (length(x$notes)) {
    cat("\n")
    for (nt in x$notes) cat("  Note: ", nt, "\n", sep = "")
  }
  invisible(x)
}

#' @rdname ss-methods
#' @export
summary.ss <- function(object, ...) {
  structure(list(x = object), class = "summary.ss")
}

#' @export
print.summary.ss <- function(x, ...) {
  obj <- x$x
  print(obj)
  if (!is.null(obj$formula)) {
    cat("\nFormula\n  ", paste(obj$formula, collapse = "\n  "), "\n", sep = "")
  }
  if (!is.null(obj$steps) && nrow(obj$steps)) {
    cat("\nSteps\n")
    st <- obj$steps
    rows <- stats::setNames(st$value, st$step)
    .print_rows(rows)
  }
  if (length(obj$adjustments)) {
    cat("\nAdjustments (applied in this order)\n")
    for (a in obj$adjustments) {
      cat("  ", a$label, ": ", a$detail, "\n", sep = "")
    }
  }
  refs <- .ref_text(obj$refs, style = "apa")
  if (length(refs)) {
    cat("\nReferences\n")
    for (r in refs) cat("  ", r, "\n", sep = "")
  }
  invisible(x)
}

#' @rdname ss-methods
#' @param row.names,optional Ignored.
#' @export
as.data.frame.ss <- function(x, row.names = NULL, optional = FALSE, ...) {
  n <- x$n
  out <- data.frame(
    design = x$title, method = x$method %||% NA_character_,
    solved_for = x$solved_for,
    stringsAsFactors = FALSE
  )
  for (i in seq_along(n)) out[[paste0("n_", make.names(tolower(names(n)[i])))]] <- unname(n[i])
  out$n_total <- sum(n)
  out$unit <- x$unit
  out$power <- x$power %||% NA_real_
  out$alpha <- x$alpha %||% NA_real_
  out$conf <- x$conf %||% NA_real_
  if (!is.null(x$effect)) out$effect <- x$effect$value
  if (!is.null(x$precision)) out$precision <- x$precision$value
  out
}

#' Recalculate with changed inputs
#'
#' Re-runs the design function with some inputs changed and re-applies any
#' adjustments. Set an input to `NULL` to solve for it instead, for example
#' `update(x, n = 200, power = NULL)` to get the power at n = 200.
#'
#' @param object An `ss` object.
#' @param ... Inputs to change, by name.
#' @param .adjust Re-apply the adjustments made with [ss_adjust()]?
#'   Ignored when the new call does not solve for n.
#' @return A new `ss` object.
#' @examples
#' x <- ss_two_props(p1 = 0.15, p2 = 0.25, power = 0.8)
#' update(x, power = 0.9)
#' update(x, n = 150, power = NULL)
#' @export
update.ss <- function(object, ..., .adjust = TRUE) {
  changes <- list(...)
  args <- object$args
  for (nm in names(changes)) {
    if (is.null(changes[[nm]])) args[nm] <- list(NULL) else args[[nm]] <- changes[[nm]]
  }
  fun <- get(object$fun, envir = asNamespace("SampleSizeCalcR"))
  args <- args[names(args) %in% names(formals(fun))]
  out <- do.call(fun, args)
  if (.adjust && out$solved_for == "n" && length(object$adjust_calls)) {
    for (ac in object$adjust_calls) out <- do.call(ss_adjust, c(list(out), ac))
  }
  out
}

#' Tidy summaries of ss results
#'
#' `tidy()` gives one row per group; `glance()` gives one row per result.
#' Methods for the generics in the generics/broom packages.
#'
#' @param x An `ss` object.
#' @param ... Ignored.
#' @return A data frame.
#' @name ss-tidy
NULL

#' @rdname ss-tidy
#' @export
ss_tidy <- function(x, ...) {
  data.frame(group = names(x$n), n = unname(x$n),
             n_unadjusted = unname(x$n_unadjusted),
             n_exact = unname(x$n_raw), unit = x$unit,
             stringsAsFactors = FALSE)
}

#' @rdname ss-tidy
#' @export
ss_glance <- function(x, ...) as.data.frame(x)

.make_steps <- function(...) {
  s <- list(...)
  data.frame(step = names(s), value = vapply(s, as.character, character(1)),
             stringsAsFactors = FALSE, row.names = NULL)
}
