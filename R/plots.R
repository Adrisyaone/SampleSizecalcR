# Power curves and plots ------------------------------------------------------

.effect_args <- c("pa", "p2", "or", "rr", "lambdaa", "lambda2", "mua", "delta", "hr", "p_treatment",
                  "r", "r2", "f", "f2", "w", "kappa")
.precision_args <- c("d", "rel")

# Arguments that reproduce x with n left free.
.args_for_n <- function(x) {
  a <- x$args
  if (x$solved_for == "effect") {
    for (nm in intersect(.effect_args, names(a))) {
      if (is.null(a[[nm]]) && !is.null(x$inputs[[nm]])) a[[nm]] <- x$inputs[[nm]]
    }
    if (x$fun %in% c("ss_rct_continuous", "ss_two_means") && is.null(x$args[["delta"]])) a$delta <- x$inputs[["delta"]]
  }
  a
}

#' Power (or precision) across sample sizes
#'
#' @param x An `ss` object.
#' @param n Values of n (first group) to evaluate. Defaults to a range
#'   around the design's n.
#' @return A data frame with `n` and `power` (power designs) or
#'   `precision` (precision designs).
#' @examples
#' ss_power_curve(ss_two_props(p1 = 0.15, p2 = 0.25))
#' @export
ss_power_curve <- function(x, n = NULL) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  if (x$family %in% c("lqas", "lqas_rule", "yamane")) stop("No curve for this design.", call. = FALSE)
  if (x$family == "stepped_wedge") {
    c0 <- x$extra$clusters_per_step
    if (is.null(n)) n <- seq_len(max(6, 2 * c0))
    a <- .args_for_n(x)
    if (x$solved_for == "effect") { if (!is.null(x$inputs[["p1"]])) a$p2 <- x$inputs[["p2"]] else a$delta <- x$inputs[["delta"]] }
    a$cluster_size <- x$extra$cluster_size
    a["power"] <- list(NULL)
    vals <- vapply(n, function(v) { a$clusters_per_step <- v; suppressMessages(do.call(ss_stepped_wedge, a))$power }, numeric(1))
    return(data.frame(n = n, power = vals))
  }
  n0 <- unname(x$n_unadjusted[x$extra$n_ref %||% 1])
  if (is.null(n)) n <- unique(round(seq(max(3, n0 / 4), n0 * 2.5, length.out = 60)))
  fun <- get(x$fun, envir = asNamespace("SampleSizeCalcR"))
  a <- .args_for_n(x)
  a <- a[names(a) %in% names(formals(fun))]
  if (x$approach == "power") {
    a["power"] <- list(NULL)
    if (x$family == "rct_survival" && x$unit == "events") stop("Give `p_event` to plot power against patients.", call. = FALSE)
    if (x$family == "survival" && x$unit == "events") {
      a["n"] <- list(NULL)
      vals <- vapply(n, function(v) { a$events <- v; do.call(fun, a)$power }, numeric(1))
    } else {
      vals <- vapply(n, function(v) { a$n <- v; suppressMessages(do.call(fun, a))$power }, numeric(1))
    }
    return(data.frame(n = n, power = vals))
  }
  for (nm in intersect(.precision_args, names(a))) a[nm] <- list(NULL)
  vals <- vapply(n, function(v) { a$n <- v; do.call(fun, a)$precision$value }, numeric(1))
  data.frame(n = n, precision = vals)
}

#' Plot an ss result
#'
#' Power designs: power against n, with the design marked. Precision
#' designs: precision against n.
#'
#' @param x An `ss` object.
#' @param n Optional n values; see [ss_power_curve()].
#' @param ... Ignored.
#' @return A ggplot object.
#' @examples
#' plot(ss_two_props(p1 = 0.15, p2 = 0.25))
#' plot(ss_prevalence(p = 0.2, d = 0.05))
#' @export
plot.ss <- function(x, n = NULL, ...) {
  pc <- ss_power_curve(x, n)
  ref <- x$extra$n_ref %||% 1
  n0 <- unname(x$n_unadjusted[ref])
  sw <- x$family == "stepped_wedge"
  if (sw) n0 <- x$extra$clusters_per_step
  accent <- "#2F6DB3"
  if ("power" %in% names(pc)) {
    p0 <- if (x$solved_for == "power") x$power else x$power %||% x$target_power
    ggplot2::ggplot(pc, ggplot2::aes(x = n, y = power)) +
      ggplot2::geom_line(colour = "grey35") +
      ggplot2::geom_hline(yintercept = x$target_power %||% 0.8, linetype = "dashed", colour = "grey60") +
      ggplot2::annotate("point", x = n0, y = p0, colour = accent, size = 3) +
      ggplot2::annotate("text", x = n0, y = p0, label = paste0("  n = ", .fmt_int(n0), ", power ", .fmt_pct(p0, 1)),
                        hjust = 0, vjust = 1.4, colour = accent, size = 3.6) +
      ggplot2::scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"), limits = c(0, 1)) +
      ggplot2::labs(x = if (sw) "Clusters switching at each step" else if (length(x$n) > 1) paste0("n (", tolower(names(x$n)[ref]), ")") else paste0("n (", x$unit, ")"),
                    y = "Power", title = x$title) +
      ggplot2::theme_minimal(base_size = 11)
  } else {
    prec <- if (x$solved_for == "precision") x$precision$value else (x$inputs[["d"]] %||% x$inputs[["rel"]])
    is_rel <- x$family %in% c("casecontrol_precision", "cohort_precision", "rate_precision")
    lab_fun <- if (is_rel) function(v) paste0(round(100 * v, 1), "%") else if (x$family %in% c("prevalence", "two_props_precision")) function(v) paste0(round(100 * v, 2), " pts") else ggplot2::waiver()
    ggplot2::ggplot(pc, ggplot2::aes(x = n, y = precision)) +
      ggplot2::geom_line(colour = "grey35") +
      ggplot2::annotate("point", x = n0, y = prec, colour = accent, size = 3) +
      ggplot2::annotate("text", x = n0, y = prec, label = paste0("  n = ", .fmt_int(n0)), hjust = 0, vjust = -0.8, colour = accent, size = 3.6) +
      ggplot2::scale_y_continuous(labels = lab_fun) +
      ggplot2::labs(x = "n", y = if (is_rel) "Relative precision" else "Precision (half-width)", title = x$title) +
      ggplot2::theme_minimal(base_size = 11)
  }
}
