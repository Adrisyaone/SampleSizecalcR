# Scenario analysis and feasibility -------------------------------------------

#' Feasibility limits for scenario analysis
#'
#' @param max_total Largest total sample size you can recruit.
#' @param max_per_group Largest size of any one group.
#' @param recruit_per_month Expected recruitment per month (total).
#' @param months Months available for recruitment.
#' @param cost_per_subject Cost per participant.
#' @param budget Total budget.
#' @param fixed_cost Fixed costs counted against the budget.
#' @return An object of class `ss_feasible`.
#' @examples
#' ss_feasible(max_total = 600)
#' ss_feasible(recruit_per_month = 25, months = 12)
#' @export
ss_feasible <- function(max_total = Inf, max_per_group = Inf,
                        recruit_per_month = NULL, months = NULL,
                        cost_per_subject = NULL, budget = NULL,
                        fixed_cost = 0) {
  if (!is.null(months) && is.null(recruit_per_month)) stop("`months` needs `recruit_per_month`.", call. = FALSE)
  if (!is.null(budget) && is.null(cost_per_subject)) stop("`budget` needs `cost_per_subject`.", call. = FALSE)
  structure(list(max_total = max_total, max_per_group = max_per_group,
                 recruit_per_month = recruit_per_month, months = months,
                 cost_per_subject = cost_per_subject, budget = budget,
                 fixed_cost = fixed_cost), class = "ss_feasible")
}

#' @export
print.ss_feasible <- function(x, ...) {
  cat("Feasibility limits\n")
  if (is.finite(x$max_total)) cat("  Total sample size up to", .fmt_int(x$max_total), "\n")
  if (is.finite(x$max_per_group)) cat("  Any group up to", .fmt_int(x$max_per_group), "\n")
  if (!is.null(x$recruit_per_month)) cat("  Recruitment", .fmt_num(x$recruit_per_month), "per month",
                                         if (!is.null(x$months)) paste("for", .fmt_num(x$months), "months"), "\n")
  if (!is.null(x$budget)) cat("  Budget", .fmt_num(x$budget), "at", .fmt_num(x$cost_per_subject), "per participant\n")
  invisible(x)
}

.check_feasible <- function(x, spec) {
  out <- list(feasible = NA, reason = NA_character_, months_needed = NA_real_, cost = NA_real_)
  if (is.null(spec) || !is_ss(x)) return(out)
  tot <- x$n_total
  reasons <- character()
  if (tot > spec$max_total) reasons <- c(reasons, sprintf("exceeds limit by %s", .fmt_int(tot - spec$max_total)))
  if (max(x$n) > spec$max_per_group) reasons <- c(reasons, sprintf("a group exceeds %s", .fmt_int(spec$max_per_group)))
  if (!is.null(spec$recruit_per_month)) {
    out$months_needed <- tot / spec$recruit_per_month
    if (!is.null(spec$months) && out$months_needed > spec$months + 1e-9) {
      reasons <- c(reasons, sprintf("needs %s months to recruit (%s available)", .fmt_num(out$months_needed, 1), .fmt_num(spec$months)))
    }
  }
  if (!is.null(spec$cost_per_subject)) {
    out$cost <- spec$fixed_cost + tot * spec$cost_per_subject
    if (!is.null(spec$budget) && out$cost > spec$budget) reasons <- c(reasons, sprintf("costs %s (budget %s)", .fmt_num(out$cost), .fmt_num(spec$budget)))
  }
  out$feasible <- length(reasons) == 0
  out$reason <- paste(reasons, collapse = "; ")
  out
}

.adj_names <- c("N", "deff", "icc", "cluster_size", "cv", "nonresponse", "dropout")
.vector_args <- c("labels", "p_event")

.fun_name <- function(fun, expr) {
  if (is.character(fun)) return(fun)
  nm <- paste(deparse(expr), collapse = "")
  sub("^SampleSizeCalcR:::?", "", nm)
}

#' Run a design over many scenarios and flag which are feasible
#'
#' Give any argument of the design function (or an adjustment such as
#' `dropout` or `deff`) as a vector of values; every combination is
#' calculated. Fix `n` and vary the rest to see the power, precision or
#' detectable effect that n buys (reverse mode).
#'
#' @param fun A design function such as [ss_prevalence] or its name.
#' @param ... Arguments for `fun`. Vectors (or lists, for arguments such as
#'   `p_event` that are vectors themselves) are varied.
#' @param feasible Limits from [ss_feasible()], or `NULL`.
#' @param combine `"grid"` crosses all varied values; `"paired"` keeps them
#'   together row by row (all varied vectors must have the same length).
#' @return A data frame of class `ss_scenarios`, one row per scenario. The
#'   `ss` objects are in `attr(x, "results")`.
#' @examples
#' sc <- ss_scenarios(ss_prevalence,
#'   p = c(0.1, 0.2, 0.3, 0.5), d = c(0.03, 0.05, 0.07),
#'   conf = c(0.90, 0.95), nonresponse = 0.10,
#'   feasible = ss_feasible(max_total = 600))
#' sc
#' summary(sc)
#' ss_wide(sc, rows = c("conf", "d"), cols = "p")
#' @export
ss_scenarios <- function(fun, ..., feasible = NULL, combine = c("grid", "paired")) {
  combine <- match.arg(combine)
  fun_name <- .fun_name(fun, substitute(fun))
  f <- if (is.character(fun)) get(fun, envir = asNamespace("SampleSizeCalcR")) else fun
  dots <- list(...)
  if (!length(dots)) stop("Give the design's arguments in `...`.", call. = FALSE)
  if (!is.null(feasible) && !inherits(feasible, "ss_feasible")) stop("`feasible` must come from ss_feasible().", call. = FALSE)
  fmls <- names(formals(f))
  is_varied <- vapply(names(dots), function(nm) {
    v <- dots[[nm]]
    if (is.list(v)) return(length(v) > 1)
    if (nm %in% .vector_args) return(FALSE)
    length(v) > 1
  }, logical(1))
  varied <- names(dots)[is_varied]
  levels <- lapply(dots[varied], function(v) if (is.list(v)) v else as.list(v))
  if (!length(varied)) {
    idx <- data.frame(.one = 1)
  } else if (combine == "grid") {
    idx <- expand.grid(lapply(levels, seq_along), KEEP.OUT.ATTRS = FALSE)
  } else {
    lens <- vapply(levels, length, integer(1))
    if (length(unique(lens)) != 1) stop("With combine = \"paired\" all varied arguments need the same length.", call. = FALSE)
    idx <- as.data.frame(lapply(levels, function(l) seq_along(l)))
  }
  results <- vector("list", nrow(idx))
  errors <- character(nrow(idx))
  for (i in seq_len(nrow(idx))) {
    a <- dots
    for (nm in varied) a[[nm]] <- levels[[nm]][[idx[i, nm]]]
    adj <- a[names(a) %in% .adj_names & !names(a) %in% fmls]
    a <- a[!names(a) %in% names(adj)]
    res <- tryCatch({
      o <- suppressMessages(do.call(f, a))
      if (length(adj) && o$solved_for == "n") o <- do.call(ss_adjust, c(list(o), adj))
      o
    }, error = function(e) conditionMessage(e))
    if (is.character(res)) errors[i] <- res else results[[i]] <- res
  }
  ok <- which(vapply(results, is_ss, logical(1)))
  if (!length(ok)) stop("Every scenario failed. First error: ", errors[1], call. = FALSE)
  first <- results[[ok[1]]]
  grp <- names(first$n)
  df <- data.frame(scenario = seq_len(nrow(idx)))
  for (nm in varied) {
    vals <- lapply(idx[[nm]], function(j) levels[[nm]][[j]])
    df[[nm]] <- if (all(vapply(vals, function(v) is.atomic(v) && length(v) == 1, logical(1)))) unlist(vals) else vapply(vals, function(v) paste(format(v), collapse = "/"), character(1))
  }
  for (g in seq_along(grp)) {
    df[[paste0("n_", make.names(tolower(grp[g])))]] <- vapply(results, function(o) if (is_ss(o) && length(o$n) >= g) unname(o$n[g]) else NA_real_, numeric(1))
  }
  df$n_total <- vapply(results, function(o) if (is_ss(o)) o$n_total else NA_real_, numeric(1))
  if (first$approach == "power") {
    pcol <- if ("power" %in% varied) "power_achieved" else "power"
    df[[pcol]] <- vapply(results, function(o) if (is_ss(o)) o$power %||% NA_real_ else NA_real_, numeric(1))
  }
  if (first$solved_for == "precision") df$precision <- vapply(results, function(o) if (is_ss(o)) o$precision$value else NA_real_, numeric(1))
  if (first$solved_for == "effect") df$effect <- vapply(results, function(o) if (is_ss(o)) o$effect$value else NA_real_, numeric(1))
  if (!is.null(feasible)) {
    fz <- lapply(results, .check_feasible, spec = feasible)
    df$feasible <- vapply(fz, function(z) z$feasible, logical(1))
    df$reason <- vapply(fz, function(z) z$reason, character(1))
    if (!is.null(feasible$recruit_per_month)) df$months_needed <- vapply(fz, function(z) z$months_needed, numeric(1))
    if (!is.null(feasible$cost_per_subject)) df$cost <- vapply(fz, function(z) z$cost, numeric(1))
  }
  if (any(nzchar(errors))) df$error <- errors
  structure(df, class = c("ss_scenarios", "data.frame"), results = results,
            varied = varied, fun = fun_name, feasible = feasible,
            fixed = dots[!names(dots) %in% varied], title = first$title,
            solved_for = first$solved_for, approach = first$approach)
}

#' @export
print.ss_scenarios <- function(x, ...) {
  nf <- if ("feasible" %in% names(x)) sum(x$feasible, na.rm = TRUE) else NA
  cat(.rule(paste0("Scenarios: ", attr(x, "title"))), "\n")
  cat("  ", nrow(x), " scenarios", if (!is.na(nf)) paste0(", ", nf, " feasible"), "\n\n", sep = "")
  df <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  df$scenario <- NULL
  for (pc in intersect(c("power", "power_achieved"), names(df))) {
    if (!(pc == "power" && "power_achieved" %in% names(df))) df[[pc]] <- .fmt_pct_vec(df[[pc]])
  }
  if ("reason" %in% names(df) && !any(nzchar(df$reason), na.rm = TRUE)) df$reason <- NULL
  if ("feasible" %in% names(df)) df$feasible <- ifelse(df$feasible, "yes", "no")
  if ("months_needed" %in% names(df)) df$months_needed <- round(df$months_needed, 1)
  print(df, row.names = FALSE)
  invisible(x)
}

.fmt_pct_vec <- function(v) vapply(v, function(p) if (is.na(p)) "NA" else .fmt_pct(p, 1), character(1))

#' @export
summary.ss_scenarios <- function(object, ...) {
  x <- object
  out <- list(n_scenarios = nrow(x), range = range(x$n_total, na.rm = TRUE))
  if ("feasible" %in% names(x)) {
    out$n_feasible <- sum(x$feasible, na.rm = TRUE)
    out$feasible_range <- if (out$n_feasible) range(x$n_total[x$feasible], na.rm = TRUE) else c(NA, NA)
  }
  out$pick <- tryCatch(attr(ss_pick(x, "conventional", quiet = TRUE), "row"), error = function(e) NA)
  out$title <- attr(x, "title")
  class(out) <- "summary.ss_scenarios"
  out
}

#' @export
print.summary.ss_scenarios <- function(x, ...) {
  cat(.rule(paste0("Scenarios: ", x$title)), "\n")
  cat("  Scenarios:             ", x$n_scenarios, "\n")
  cat("  Total n ranges from    ", .fmt_int(x$range[1]), "to", .fmt_int(x$range[2]), "\n")
  if (!is.null(x$n_feasible)) {
    cat("  Feasible:              ", x$n_feasible, "\n")
    if (x$n_feasible) cat("  Feasible total n       ", .fmt_int(x$feasible_range[1]), "to", .fmt_int(x$feasible_range[2]), "\n")
  }
  if (!is.na(x$pick)) cat("  Suggested (conventional): scenario", x$pick, "\n")
  invisible(x)
}

#' Reshape a scenario table into a grid
#'
#' @param x An `ss_scenarios` object.
#' @param rows,cols Names of varied arguments for the rows and columns.
#' @param value Column to show in the cells (default total n).
#' @return A data frame.
#' @examples
#' sc <- ss_scenarios(ss_prevalence, p = c(0.1, 0.3), d = c(0.03, 0.05))
#' ss_wide(sc, rows = "d", cols = "p")
#' @export
ss_wide <- function(x, rows, cols, value = "n_total") {
  if (!inherits(x, "ss_scenarios")) stop("`x` must come from ss_scenarios().", call. = FALSE)
  df <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  rk <- do.call(paste, c(df[rows], sep = "\r"))
  ck <- do.call(paste, c(lapply(cols, function(cn) paste0(cn, " = ", df[[cn]])), sep = ", "))
  ur <- unique(rk)
  uc <- unique(ck)
  out <- df[match(ur, rk), rows, drop = FALSE]
  for (c in uc) {
    out[[c]] <- vapply(ur, function(r) {
      j <- which(rk == r & ck == c)
      if (length(j)) df[[value]][j[1]] else NA
    }, numeric(1))
  }
  rownames(out) <- NULL
  out
}

#' Pick a scenario
#'
#' @param x An `ss_scenarios` object.
#' @param rule `"conventional"`: among feasible scenarios with alpha = 0.05
#'   (or 95% confidence) and at least 80% power, the most demanding one
#'   (largest n); `"most_precise_feasible"`: the feasible scenario with the
#'   largest n, highest power or narrowest precision; `"smallest"`: the
#'   feasible scenario with the smallest n.
#' @param quiet Suppress the message naming the scenario.
#' @return The chosen `ss` object, with attribute `row`.
#' @examples
#' sc <- ss_scenarios(ss_two_props, p1 = 0.15, p2 = c(0.25, 0.3),
#'                    power = c(0.8, 0.9), feasible = ss_feasible(max_total = 500))
#' ss_pick(sc)
#' @export
ss_pick <- function(x, rule = c("conventional", "most_precise_feasible", "smallest"), quiet = FALSE) {
  rule <- match.arg(rule)
  res <- attr(x, "results")
  ok <- vapply(res, is_ss, logical(1))
  feas <- if ("feasible" %in% names(x)) (x$feasible %in% TRUE) else rep(TRUE, nrow(x))
  cand <- which(ok & feas)
  if (!length(cand)) stop("No feasible scenario.", call. = FALSE)
  score <- function(i) {
    o <- res[[i]]
    switch(o$solved_for,
      n = o$n_total,
      power = o$power,
      precision = -o$precision$value,
      effect = -abs(log(abs(o$effect$value))),
      o$n_total)
  }
  if (rule == "conventional") {
    conv <- vapply(cand, function(i) {
      o <- res[[i]]
      a_ok <- is.null(o$alpha) || isTRUE(all.equal(o$alpha, 0.05)) || (isTRUE(o$sides == 1) && isTRUE(all.equal(o$alpha, 0.025)))
      c_ok <- is.null(o$conf) || isTRUE(all.equal(o$conf, 0.95))
      p_ok <- is.null(o$target_power) || o$target_power >= 0.8 - 1e-9
      if (o$solved_for == "power") p_ok <- isTRUE(o$power >= 0.8 - 1e-9)
      a_ok && c_ok && p_ok
    }, logical(1))
    if (!any(conv)) {
      if (!quiet) message("No feasible scenario meets conventional standards; using the most precise feasible one.")
      rule <- "most_precise_feasible"
    } else cand <- cand[conv]
  }
  sc <- vapply(cand, score, numeric(1))
  pick <- if (rule == "smallest") cand[which.min(vapply(cand, function(i) res[[i]]$n_total, numeric(1)))] else cand[which.max(sc)]
  if (!quiet) message("Scenario ", pick, " chosen (rule: ", rule, ").")
  out <- res[[pick]]
  attr(out, "row") <- pick
  out$extra$scenarios <- x
  out$extra$scenario_row <- pick
  out
}

#' Plot scenarios
#'
#' @param x An `ss_scenarios` object.
#' @param type `"heatmap"` (a grid of n, coloured by feasibility),
#'   `"line"` (n against one input, a line per value of another) or
#'   `"power"` (power curves for each scenario; power designs only).
#' @param rows,cols Varied arguments for heatmap rows and columns.
#' @param x_var,colour,facet Varied arguments for the line chart.
#' @param value Column to plot (default total n).
#' @param ... Ignored.
#' @return A ggplot object.
#' @examples
#' sc <- ss_scenarios(ss_prevalence, p = c(0.1, 0.2, 0.3, 0.5),
#'                    d = c(0.03, 0.05, 0.07), conf = c(0.9, 0.95),
#'                    feasible = ss_feasible(max_total = 600))
#' plot(sc)
#' plot(sc, type = "line", x_var = "d", colour = "p", facet = "conf")
#' @export
plot.ss_scenarios <- function(x, type = c("heatmap", "line", "power"), rows = NULL,
                              cols = NULL, x_var = NULL, colour = NULL, facet = NULL,
                              value = "n_total", ...) {
  type <- match.arg(type)
  varied <- attr(x, "varied")
  df <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  spec <- attr(x, "feasible")
  good <- "#4C9A6A"
  bad <- "#C8553D"
  if (type == "heatmap") {
    if (is.null(cols)) cols <- utils::tail(varied, 1)
    if (is.null(rows)) rows <- setdiff(varied, cols)
    lab <- function(vars) {
      if (!length(vars)) return(rep("", nrow(df)))
      do.call(paste, c(lapply(vars, function(v) paste0(v, " = ", .fmt_level(df[[v]], v))), sep = ", "))
    }
    pd <- data.frame(x = lab(cols), y = lab(rows), value = df[[value]],
                     fill = if ("feasible" %in% names(df)) ifelse(df$feasible, "Fits the limit", "Over the limit") else "n",
                     stringsAsFactors = FALSE)
    pd$x <- factor(pd$x, levels = unique(pd$x))
    pd$y <- factor(pd$y, levels = rev(unique(pd$y)))
    pd$label <- .fmt_int(pd$value)
    p <- ggplot2::ggplot(pd, ggplot2::aes(x = x, y = y)) +
      ggplot2::geom_tile(ggplot2::aes(fill = fill), colour = "white", linewidth = 1.2, alpha = 0.35) +
      ggplot2::geom_text(ggplot2::aes(label = label), size = 3.6) +
      ggplot2::scale_x_discrete(position = "top") +
      ggplot2::labs(x = NULL, y = NULL, fill = NULL,
                    title = attr(x, "title"),
                    subtitle = paste0("Cells show ", .value_label(value), if (!is.null(spec) && is.finite(spec$max_total)) paste0("; limit ", .fmt_int(spec$max_total)) else "")) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "bottom")
    if ("feasible" %in% names(df)) {
      p <- p + ggplot2::scale_fill_manual(values = c("Fits the limit" = good, "Over the limit" = bad))
    } else {
      p <- p + ggplot2::scale_fill_manual(values = c(n = "grey70"), guide = "none")
    }
    return(p)
  }
  if (type == "line") {
    if (is.null(x_var)) x_var <- varied[1]
    rest <- setdiff(varied, x_var)
    if (is.null(colour) && length(rest)) colour <- rest[1]
    if (is.null(facet) && length(rest) > 1) facet <- setdiff(rest, colour)
    pd <- data.frame(x = df[[x_var]], y = df[[value]], stringsAsFactors = FALSE)
    pd$group <- if (!is.null(colour)) factor(.fmt_level(df[[colour]], colour), levels = unique(.fmt_level(df[[colour]], colour))) else factor("all")
    if (!is.null(facet)) pd$facet <- do.call(paste, c(lapply(facet, function(v) paste0(v, " = ", .fmt_level(df[[v]], v))), sep = ", "))
    if ("feasible" %in% names(df)) pd$feasible <- ifelse(df$feasible, "Fits the limit", "Over the limit")
    p <- ggplot2::ggplot(pd, ggplot2::aes(x = x, y = y, group = group, colour = group)) +
      ggplot2::geom_line() +
      ggplot2::labs(x = x_var, y = .value_label(value, TRUE), colour = colour %||% NULL, title = attr(x, "title")) +
      ggplot2::theme_minimal(base_size = 11)
    if ("feasible" %in% names(df)) {
      p <- p + ggplot2::geom_point(ggplot2::aes(shape = feasible), size = 2.4) +
        ggplot2::scale_shape_manual(values = c("Fits the limit" = 16, "Over the limit" = 4), name = NULL)
    } else p <- p + ggplot2::geom_point(size = 2)
    if (!is.null(spec) && is.finite(spec$max_total) && value == "n_total") {
      p <- p + ggplot2::geom_hline(yintercept = spec$max_total, linetype = "dashed", colour = "grey40")
    }
    if (!is.null(facet)) p <- p + ggplot2::facet_wrap(~facet)
    return(p)
  }
  res <- attr(x, "results")
  if (attr(x, "approach") != "power") stop("Power curves need a power-based design.", call. = FALSE)
  curves <- lapply(seq_along(res), function(i) {
    o <- res[[i]]
    if (!is_ss(o)) return(NULL)
    pc <- ss_power_curve(o)
    pc$scenario <- paste(vapply(varied, function(v) paste0(v, " = ", .fmt_level(df[[v]][i], v)), character(1)), collapse = ", ")
    pc
  })
  pd <- do.call(rbind, curves)
  ggplot2::ggplot(pd, ggplot2::aes(x = n, y = power, colour = scenario)) +
    ggplot2::geom_line() +
    ggplot2::geom_hline(yintercept = 0.8, linetype = "dotted", colour = "grey50") +
    ggplot2::scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"), limits = c(0, 1)) +
    ggplot2::labs(x = "n (first group)", y = "Power", colour = NULL, title = attr(x, "title")) +
    ggplot2::theme_minimal(base_size = 11) + ggplot2::theme(legend.position = "bottom")
}

.fmt_level <- function(v, name) {
  if (is.numeric(v) && all(v >= 0 & v < 1, na.rm = TRUE) &&
      name %in% c("p", "p0", "p1", "p2", "pa", "conf", "power", "alpha", "d", "rel", "nonresponse", "dropout",
                  "p_control", "p_treatment", "margin")) {
    if (name == "alpha") return(format(v))
    return(vapply(v, function(z) .fmt_pct(z), character(1)))
  }
  format(v, trim = TRUE)
}

.value_label <- function(v, cap = FALSE) {
  lab <- switch(v, n_total = "total n", power = "power", power_achieved = "power", precision = "precision", effect = "detectable effect", v)
  if (cap) paste0(toupper(substr(lab, 1, 1)), substring(lab, 2)) else lab
}
