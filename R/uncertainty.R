# Uncertainty in the assumptions --------------------------------------------------

# Update any design, including cluster designs and adjustment arguments.
.update_any <- function(x, changes, .adjust = TRUE) {
  if (!length(changes)) return(x)
  if (x$family == "cluster") {
    cl_names <- c("icc", "cluster_size", "cv", "clusters")
    cl_ch <- changes[names(changes) %in% cl_names]
    base_ch <- changes[!names(changes) %in% cl_names]
    base <- .update_any(x$extra$base, base_ch, .adjust)
    a <- x$args
    a$x <- base
    for (nm in names(cl_ch)) a[[nm]] <- cl_ch[[nm]]
    return(do.call(ss_rct_cluster, a[names(a) %in% names(formals(ss_rct_cluster))]))
  }
  f <- get(x$fun, envir = asNamespace("SampleSizeCalcR"))
  fm <- names(formals(f))
  adj_ch <- changes[names(changes) %in% .adj_names & !names(changes) %in% fm]
  fun_ch <- changes[!names(changes) %in% names(adj_ch)]
  o <- do.call(update, c(list(x), fun_ch, list(.adjust = FALSE)))
  if (.adjust && o$solved_for == "n") {
    calls <- x$adjust_calls
    for (nm in names(adj_ch)) {
      hit <- FALSE
      for (j in seq_along(calls)) if (nm %in% names(calls[[j]])) { calls[[j]][[nm]] <- adj_ch[[nm]]; hit <- TRUE }
      if (!hit) calls[[length(calls) + 1]] <- stats::setNames(list(adj_ch[[nm]]), nm)
    }
    for (ac in calls) o <- do.call(ss_adjust, c(list(o), ac))
  }
  o
}

.new_dist <- function(type, params, q, label) {
  structure(list(type = type, params = params, q = q, label = label), class = "ss_dist")
}

#' Distributions for uncertain inputs
#'
#' Describe what you believe about an uncertain input (a prevalence, SD,
#' ICC or effect) instead of giving a single value. Used by
#' [ss_uncertainty()] and, for the effect, by [ss_assurance()].
#'
#' @param min,max,mode Range and most likely value.
#' @param mean,sd Mean and standard deviation (normal); `lower`/`upper`
#'   truncate it.
#' @param shape1,shape2 Beta shape parameters.
#' @param meanlog,sdlog Log-normal parameters.
#' @param estimate,lower,upper,conf A published estimate and its confidence
#'   interval; `type` chooses a normal, log-normal (ratios, SDs) or beta
#'   (proportions) shape.
#' @param type Shape for `dist_from_ci()`.
#' @return An object of class `ss_dist`.
#' @examples
#' dist_uniform(0.15, 0.30)
#' dist_triangular(0.15, 0.2, 0.30)
#' dist_from_ci(estimate = 12, lower = 10, upper = 15, type = "lognormal")
#' dist_from_ci(estimate = 0.25, lower = 0.18, upper = 0.33, type = "beta")
#' @name distributions
NULL

#' @rdname distributions
#' @export
dist_uniform <- function(min, max) {
  if (max <= min) stop("`max` must be above `min`.", call. = FALSE)
  .new_dist("uniform", list(min = min, max = max), function(p) stats::qunif(p, min, max),
            sprintf("uniform(%s, %s)", .fmt_num(min), .fmt_num(max)))
}

#' @rdname distributions
#' @export
dist_triangular <- function(min, mode, max) {
  if (!(min <= mode && mode <= max && min < max)) stop("Need min <= mode <= max.", call. = FALSE)
  q <- function(p) {
    fc <- (mode - min) / (max - min)
    ifelse(p < fc, min + sqrt(p * (max - min) * (mode - min)), max - sqrt((1 - p) * (max - min) * (max - mode)))
  }
  .new_dist("triangular", list(min = min, mode = mode, max = max), q,
            sprintf("triangular(%s, %s, %s)", .fmt_num(min), .fmt_num(mode), .fmt_num(max)))
}

#' @rdname distributions
#' @export
dist_normal <- function(mean, sd, lower = -Inf, upper = Inf) {
  plo <- stats::pnorm(lower, mean, sd)
  phi <- stats::pnorm(upper, mean, sd)
  .new_dist("normal", list(mean = mean, sd = sd, lower = lower, upper = upper),
            function(p) stats::qnorm(plo + p * (phi - plo), mean, sd),
            sprintf("normal(%s, %s)%s", .fmt_num(mean), .fmt_num(sd), if (is.finite(lower) || is.finite(upper)) sprintf(" truncated to [%s, %s]", .fmt_num(lower), .fmt_num(upper)) else ""))
}

#' @rdname distributions
#' @export
dist_beta <- function(shape1, shape2) {
  .new_dist("beta", list(shape1 = shape1, shape2 = shape2), function(p) stats::qbeta(p, shape1, shape2),
            sprintf("beta(%s, %s)", .fmt_num(shape1), .fmt_num(shape2)))
}

#' @rdname distributions
#' @export
dist_lognormal <- function(meanlog, sdlog) {
  .new_dist("lognormal", list(meanlog = meanlog, sdlog = sdlog), function(p) stats::qlnorm(p, meanlog, sdlog),
            sprintf("log-normal(median %s, sdlog %s)", .fmt_num(exp(meanlog)), .fmt_num(sdlog)))
}

#' @rdname distributions
#' @export
dist_from_ci <- function(estimate, lower, upper, conf = 0.95, type = c("normal", "lognormal", "beta")) {
  type <- match.arg(type)
  z <- .z_conf(conf)
  d <- switch(type,
    normal = dist_normal(estimate, (upper - lower) / (2 * z)),
    lognormal = dist_lognormal(log(estimate), (log(upper) - log(lower)) / (2 * z)),
    beta = {
      s <- (upper - lower) / (2 * z)
      k <- estimate * (1 - estimate) / s^2 - 1
      if (k <= 0) stop("The interval is too wide for a beta distribution.", call. = FALSE)
      dist_beta(estimate * k, (1 - estimate) * k)
    })
  d$label <- sprintf("%s from %s (%s%% CI %s to %s)", d$label, .fmt_num(estimate), round(100 * conf), .fmt_num(lower), .fmt_num(upper))
  d
}

#' @export
print.ss_dist <- function(x, ...) {
  q <- x$q(c(0.1, 0.5, 0.9))
  cat("Distribution:", x$label, "\n")
  cat("  10th, 50th, 90th percentiles:", paste(.fmt_num(q, 3), collapse = ", "), "\n")
  invisible(x)
}

# stratified (Latin hypercube) draws, reproducible
.lhs <- function(dists, nsim, seed) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  as.data.frame(lapply(dists, function(d) d$q((sample.int(nsim) - stats::runif(nsim)) / nsim)))
}

#' How uncertainty in the assumptions affects the sample size
#'
#' Replaces fixed assumptions by distributions, recalculates the design for
#' each draw, and reports the spread of the required n, the chance that
#' the planned n is enough, and which assumption matters most (tornado).
#'
#' @param x An `ss` object (any design, including cluster designs and
#'   adjustments such as `dropout` or `deff`).
#' @param ... Distributions from [dist_uniform()] etc., named by the
#'   argument they replace (e.g. `sd = dist_from_ci(...)`, `icc = ...`).
#' @param planned_n Planned total sample size; defaults to `x`'s total.
#' @param nsim Number of draws.
#' @param seed Random seed (recorded).
#' @return An object of class `ss_uncertainty`.
#' @examples
#' x <- ss_rct_continuous(delta = 5, sd = 12, dropout = 0.1)
#' u <- ss_uncertainty(x, sd = dist_uniform(10, 15), delta = dist_triangular(4, 5, 6), nsim = 200)
#' u
#' plot(u, type = "tornado")
#' @export
ss_uncertainty <- function(x, ..., planned_n = NULL, nsim = 1000, seed = 2026) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  if (x$solved_for != "n") stop("Use a result that solved for n.", call. = FALSE)
  dists <- list(...)
  if (!length(dists) || !all(vapply(dists, inherits, logical(1), "ss_dist"))) stop("Give named distributions, e.g. sd = dist_uniform(10, 15).", call. = FALSE)
  planned_n <- planned_n %||% x$n_total
  draws <- .lhs(dists, nsim, seed)
  base <- if (x$family == "cluster") x$extra$base else x
  is_power <- x$approach == "power"
  ref <- x$extra$n_ref %||% 1
  scale <- planned_n / x$n_total
  n_req <- rep(NA_real_, nsim)
  pw <- rep(NA_real_, nsim)
  # one ss object per draw: only n and power are read, so they are built in light mode
  .pkg_cache_light_old <- .pkg_cache$light
  .pkg_cache$light <- TRUE
  on.exit(.pkg_cache$light <- .pkg_cache_light_old, add = TRUE)
  for (j in seq_len(nsim)) {
    ch <- as.list(draws[j, , drop = FALSE])
    o <- tryCatch(suppressWarnings(suppressMessages(.update_any(x, ch))), error = function(e) NULL)
    if (is.null(o)) next
    n_req[j] <- o$n_total
    if (is_power) {
      # power if the planned n is recruited: scale the analysable n of the base design
      nb <- unname(base$n_unadjusted[base$extra$n_ref %||% 1]) * scale
      if (x$family == "cluster") nb <- nb * x$extra$deff / o$extra$deff
      ob <- tryCatch(suppressWarnings(.update_any(if (x$family == "cluster") base else x, c(ch[!names(ch) %in% c("icc", "cluster_size", "cv")], list(n = nb, power = NULL)), .adjust = FALSE)), error = function(e) NULL)
      if (!is.null(ob)) pw[j] <- ob$power
    }
  }
  .pkg_cache$light <- .pkg_cache_light_old
  tornado <- do.call(rbind, lapply(names(dists), function(nm) {
    lo <- dists[[nm]]$q(0.1)
    hi <- dists[[nm]]$q(0.9)
    nl <- tryCatch(.update_any(x, stats::setNames(list(lo), nm))$n_total, error = function(e) NA_real_)
    nh <- tryCatch(.update_any(x, stats::setNames(list(hi), nm))$n_total, error = function(e) NA_real_)
    data.frame(input = nm, low = lo, high = hi, n_at_low = nl, n_at_high = nh, range = abs(nh - nl))
  }))
  tornado <- tornado[order(-tornado$range), ]
  df <- cbind(draws, n_required = n_req, power_at_planned = pw)
  ok <- !is.na(n_req)
  qs <- stats::quantile(n_req[ok], c(0.5, 0.8, 0.9), names = FALSE)
  target <- x$target_power %||% NA_real_
  structure(list(draws = df, dists = dists, tornado = tornado, base_n = x$n_total, planned_n = planned_n,
                 quantiles = stats::setNames(qs, c("median", "p80", "p90")),
                 prob_enough = mean(n_req[ok] <= planned_n),
                 prob_power = if (is_power) mean(pw[!is.na(pw)] >= target - 1e-9) else NA_real_,
                 expected_power = if (is_power) mean(pw, na.rm = TRUE) else NA_real_,
                 target_power = target, failed = sum(!ok), nsim = nsim, seed = seed, title = x$title, design = x),
            class = "ss_uncertainty")
}

#' @export
print.ss_uncertainty <- function(x, ...) {
  cat(.rule(paste("Uncertainty:", x$title)), "\n")
  for (nm in names(x$dists)) cat("  ", formatC(nm, width = -12), x$dists[[nm]]$label, "\n", sep = "")
  cat("\n  Required total n across ", x$nsim, " draws\n", sep = "")
  cat("    median ", .fmt_int(x$quantiles["median"]), ", 80th percentile ", .fmt_int(x$quantiles["p80"]),
      ", 90th percentile ", .fmt_int(x$quantiles["p90"]), "\n", sep = "")
  cat("  With the planned total of ", .fmt_int(x$planned_n), ":\n", sep = "")
  cat("    probability it is enough   ", .fmt_pct(x$prob_enough, 1), "\n", sep = "")
  if (!is.na(x$expected_power)) {
    cat("    average power              ", .fmt_pct(x$expected_power, 1), "\n", sep = "")
    cat("    probability power >= ", .fmt_pct(x$target_power), "  ", .fmt_pct(x$prob_power, 1), "\n", sep = "")
  }
  top <- x$tornado[1, ]
  cat("\n  Most influential: ", top$input, " (n from ", .fmt_int(top$n_at_low), " to ", .fmt_int(top$n_at_high),
      " between its 10th and 90th percentiles)\n", sep = "")
  cat("  To be 80% sure the sample is large enough, plan for ", .fmt_int(ceiling(x$quantiles["p80"])), ".\n", sep = "")
  if (x$failed) cat("  ", x$failed, " draws gave impossible inputs and were skipped.\n", sep = "")
  cat("  Seed ", x$seed, "\n", sep = "")
  invisible(x)
}

#' @export
summary.ss_uncertainty <- function(object, ...) {
  object
}

#' Plot an uncertainty analysis
#'
#' @param x An `ss_uncertainty` object.
#' @param type `"tornado"`, `"n"` (distribution of required n) or
#'   `"power"` (distribution of power at the planned n).
#' @param ... Ignored.
#' @return A ggplot object.
#' @export
plot.ss_uncertainty <- function(x, type = c("tornado", "n", "power"), ...) {
  type <- match.arg(type)
  accent <- "#2F6DB3"
  if (type == "tornado") {
    td <- x$tornado
    td$input <- factor(td$input, levels = rev(td$input))
    td$lo <- pmin(td$n_at_low, td$n_at_high)
    td$hi <- pmax(td$n_at_low, td$n_at_high)
    td$label <- paste0(.fmt_num(td$low, 1), " to ", .fmt_num(td$high, 1))
    return(ggplot2::ggplot(td, ggplot2::aes(y = input)) +
      ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, yend = input), linewidth = 7, colour = "grey70") +
      ggplot2::geom_vline(xintercept = x$base_n, colour = accent) +
      ggplot2::geom_text(ggplot2::aes(x = hi, label = paste0("  ", label)), hjust = 0, size = 3.3) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.35))) +
      ggplot2::labs(x = "Required total n (10th to 90th percentile of each input)", y = NULL,
                    title = "Which assumption moves the sample size most", subtitle = paste("Blue line: n with the base assumptions =", .fmt_int(x$base_n))) +
      ggplot2::theme_minimal(base_size = 11))
  }
  d <- x$draws
  if (type == "n") {
    return(ggplot2::ggplot(d[!is.na(d$n_required), ], ggplot2::aes(x = n_required)) +
      ggplot2::geom_histogram(bins = 30, fill = "grey70", colour = "white") +
      ggplot2::geom_vline(xintercept = x$planned_n, colour = accent, linewidth = 0.8) +
      ggplot2::geom_vline(xintercept = x$quantiles["p80"], linetype = "dashed", colour = "grey30") +
      ggplot2::labs(x = "Required total n", y = "Draws", title = paste0("Planned n (blue) is enough in ", .fmt_pct(x$prob_enough, 0), " of draws"),
                    subtitle = "Dashed line: 80th percentile of the required n") +
      ggplot2::theme_minimal(base_size = 11))
  }
  if (all(is.na(d$power_at_planned))) stop("No power distribution for a precision-based design.", call. = FALSE)
  ggplot2::ggplot(d[!is.na(d$power_at_planned), ], ggplot2::aes(x = power_at_planned)) +
    ggplot2::geom_histogram(bins = 30, fill = "grey70", colour = "white") +
    ggplot2::geom_vline(xintercept = x$target_power, colour = accent, linewidth = 0.8) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(round(100 * v), "%")) +
    ggplot2::labs(x = "Power with the planned n", y = "Draws",
                  title = paste0("Power reaches ", .fmt_pct(x$target_power), " in ", .fmt_pct(x$prob_power, 0), " of draws")) +
    ggplot2::theme_minimal(base_size = 11)
}
