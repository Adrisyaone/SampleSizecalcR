# Design optimisation under a budget -------------------------------------------------

#' Costs for comparing designs
#'
#' @param per_participant Cost per participant: one value, or one per group
#'   (in the order of the design's groups).
#' @param per_case,per_control Case-control costs (override `per_participant`).
#' @param per_cluster Cost per cluster (cluster designs).
#' @param per_person_year Follow-up cost per person-year.
#' @param follow_up Years of follow-up per participant (with `per_person_year`).
#' @param fixed Fixed costs.
#' @return An object of class `ss_costs`.
#' @examples
#' ss_costs(per_participant = 120, fixed = 5000)
#' ss_costs(per_case = 200, per_control = 60)
#' @export
ss_costs <- function(per_participant = 0, per_case = NULL, per_control = NULL, per_cluster = 0,
                     per_person_year = 0, follow_up = 0, fixed = 0) {
  structure(list(per_participant = per_participant, per_case = per_case, per_control = per_control,
                 per_cluster = per_cluster, per_person_year = per_person_year, follow_up = follow_up,
                 fixed = fixed), class = "ss_costs")
}

#' @export
print.ss_costs <- function(x, ...) {
  cat("Costs\n")
  for (nm in names(x)) if (!is.null(x[[nm]]) && any(x[[nm]] != 0)) cat("  ", formatC(nm, width = -16), paste(.fmt_num(x[[nm]]), collapse = " / "), "\n", sep = "")
  invisible(x)
}

.cost_of <- function(x, costs, n = x$n) {
  per <- costs$per_participant
  if (x$family %in% c("casecontrol", "casecontrol_precision") && (!is.null(costs$per_case) || !is.null(costs$per_control))) {
    per <- c(costs$per_case %||% costs$per_participant[1], costs$per_control %||% costs$per_participant[1])
  }
  per <- rep_len(per, length(n))
  clusters <- if (x$family == "cluster") sum(x$extra$clusters) * sum(n) / sum(x$n) else 0
  costs$fixed + sum(per * n) + costs$per_cluster * clusters + costs$per_person_year * costs$follow_up * sum(n)
}

.perf_at_scale <- function(x, scale) {
  if (x$family == "cluster") {
    b <- x$extra$base
    ref <- b$extra$n_ref %||% 1
    o <- tryCatch(.update_any(b, list(n = unname(b$n_unadjusted[ref]) * scale, power = NULL), .adjust = FALSE), error = function(e) NULL)
    return(if (is.null(o)) NA_real_ else o$power)
  }
  ref <- x$extra$n_ref %||% 1
  nn <- unname(x$n_unadjusted[ref]) * scale
  if (x$approach == "power") {
    o <- tryCatch(.update_any(x, list(n = nn, power = NULL), .adjust = FALSE), error = function(e) NULL)
    return(if (is.null(o)) NA_real_ else o$power)
  }
  a <- list(n = nn)
  for (nm in intersect(c("d", "rel"), names(x$args))) a[nm] <- list(NULL)
  o <- tryCatch(.update_any(x, a, .adjust = FALSE), error = function(e) NULL)
  if (is.null(o)) NA_real_ else o$precision$value
}

#' Compare study designs under one budget
#'
#' For each candidate design: the cost of reaching the target, and the
#' power (or precision) the budget buys. Candidates are `ss` objects that
#' solved for n, for example from [ss_candidates()], or your own.
#'
#' @param ... Named `ss` objects, or one named list of them.
#' @param costs An [ss_costs()] object, or a named list with one per design.
#' @param budget Total budget (optional).
#' @return A data frame of class `ss_design_comparison`, ranked by cost.
#' @examples
#' cand <- ss_candidates(rr = 2, risk_unexposed = 0.05, exposure_prevalence = 0.2)
#' cmp <- ss_compare_designs(cand, costs = list(
#'   "Cohort (population sample)" = ss_costs(per_participant = 50),
#'   "Cohort (1:1 exposed:unexposed)" = ss_costs(per_participant = 80),
#'   "Case-control (1 control per case)" = ss_costs(per_case = 150, per_control = 60),
#'   "Case-control (2 controls per case)" = ss_costs(per_case = 150, per_control = 60),
#'   "Case-control (4 controls per case)" = ss_costs(per_case = 150, per_control = 60)),
#'   budget = 60000)
#' cmp
#' @export
ss_compare_designs <- function(..., costs, budget = NULL) {
  d <- list(...)
  if (length(d) == 1 && is.list(d[[1]]) && !is_ss(d[[1]])) d <- d[[1]]
  if (is.null(names(d)) || any(!nzchar(names(d)))) stop("Name each design.", call. = FALSE)
  if (!all(vapply(d, is_ss, logical(1)))) stop("Each design must be an ss object.", call. = FALSE)
  get_cost <- function(nm) if (inherits(costs, "ss_costs")) costs else costs[[nm]] %||% stop("No costs for ", nm, call. = FALSE)
  rows <- lapply(names(d), function(nm) {
    x <- d[[nm]]
    cs <- get_cost(nm)
    cost <- .cost_of(x, cs)
    row <- data.frame(design = nm, n = paste(.fmt_int(unique(x$n)), collapse = " / "), n_total = x$n_total,
                      cost = cost, stringsAsFactors = FALSE)
    if (!is.null(budget)) {
      var_cost <- cost - cs$fixed
      scale <- if (var_cost > 0) (budget - cs$fixed) / var_cost else NA_real_
      row$n_total_at_budget <- floor(x$n_total * scale)
      row[[if (x$approach == "power") "power_at_budget" else "precision_at_budget"]] <- if (!is.na(scale) && scale > 0) .perf_at_scale(x, scale) else NA_real_
    }
    row
  })
  cols <- unique(unlist(lapply(rows, names)))
  rows <- lapply(rows, function(r) { r[setdiff(cols, names(r))] <- NA; r[cols] })
  out <- do.call(rbind, rows)
  out <- out[order(out$cost), ]
  out$rank <- seq_len(nrow(out))
  rownames(out) <- NULL
  structure(out, class = c("ss_design_comparison", "data.frame"), budget = budget,
            target_power = d[[1]]$target_power)
}

#' @export
print.ss_design_comparison <- function(x, ...) {
  cat(.rule("Designs compared"), "\n")
  df <- as.data.frame(unclass(x))
  df$cost <- .fmt_num(df$cost, 4)
  if ("power_at_budget" %in% names(df)) df$power_at_budget <- .fmt_pct_vec(df$power_at_budget)
  print(df, row.names = FALSE, right = FALSE)
  b <- attr(x, "budget")
  cat("\n  Cheapest way to reach the target: ", x$design[1], " (", .fmt_num(x$cost[1], 4), ")\n", sep = "")
  if (!is.null(b) && "power_at_budget" %in% names(x)) {
    j <- which.max(x$power_at_budget)
    cat("  Most power for a budget of ", .fmt_num(b, 4), ": ", x$design[j], " (", .fmt_pct(x$power_at_budget[j], 1), ")\n", sep = "")
  }
  invisible(x)
}

#' @export
plot.ss_design_comparison <- function(x, ...) {
  df <- as.data.frame(unclass(x))
  df$design <- factor(df$design, levels = rev(df$design))
  b <- attr(x, "budget")
  p <- ggplot2::ggplot(df, ggplot2::aes(x = cost, y = design)) +
    ggplot2::geom_col(fill = "grey70", width = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = paste0("  n = ", .fmt_int(n_total))), hjust = 0, size = 3.3) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.25))) +
    ggplot2::labs(x = "Cost of reaching the target", y = NULL, title = "Cost of each design") +
    ggplot2::theme_minimal(base_size = 11)
  if (!is.null(b)) p <- p + ggplot2::geom_vline(xintercept = b, linetype = "dashed", colour = "#2F6DB3")
  p
}

#' Candidate designs for one exposure-disease question
#'
#' States the effect once (a relative risk with the risk among the
#' unexposed and the exposure prevalence) and builds the matching cohort
#' and case-control designs, converting the relative risk to the
#' corresponding odds ratio and the exposure prevalence among controls.
#'
#' @param rr Relative risk to detect.
#' @param risk_unexposed Risk of disease among the unexposed.
#' @param exposure_prevalence Proportion of the source population exposed.
#' @param controls_per_case Case-control ratios to include.
#' @param alpha,power,sides As in the design functions.
#' @return A named list of `ss` objects.
#' @examples
#' ss_candidates(rr = 2, risk_unexposed = 0.05, exposure_prevalence = 0.2)
#' @export
ss_candidates <- function(rr, risk_unexposed, exposure_prevalence, controls_per_case = c(1, 2, 4),
                          alpha = 0.05, power = 0.80, sides = 2) {
  r0 <- .as_prop(risk_unexposed, "risk_unexposed")
  e <- .as_prop(exposure_prevalence, "exposure_prevalence")
  r1 <- rr * r0
  if (r1 >= 1) stop("rr x risk_unexposed must be below 1.", call. = FALSE)
  or <- rr_to_or(rr, r0)
  p_ctrl <- e * (1 - r1) / (e * (1 - r1) + (1 - e) * (1 - r0))
  out <- list(
    "Cohort (population sample)" = ss_cohort(rr = rr, p0 = r0, ratio = (1 - e) / e, alpha = alpha, power = power, sides = sides),
    "Cohort (1:1 exposed:unexposed)" = ss_cohort(rr = rr, p0 = r0, alpha = alpha, power = power, sides = sides))
  for (k in controls_per_case) {
    out[[sprintf("Case-control (%s control%s per case)", k, if (k == 1) "" else "s")]] <-
      ss_casecontrol(or = or, p0 = p_ctrl, ratio = k, alpha = alpha, power = power, sides = sides)
  }
  attr(out, "conversion") <- list(or = or, exposure_among_controls = p_ctrl)
  out
}

#' Cheapest allocation ratio
#'
#' Searches allocation ratios for the one that reaches the target power at
#' the lowest cost when the two groups cost different amounts per person.
#' For equal variances the optimum is close to sqrt(c1 / c2) participants in
#' group 2 per participant in group 1.
#'
#' @param x A two-group `ss` object that solved for n.
#' @param costs Cost per participant in each group, in the order of the
#'   design's groups.
#' @param ratios Ratios to search (the design's `ratio` argument).
#' @return An object of class `ss_optimal_ratio`.
#' @examples
#' ss_optimal_ratio(ss_rct_continuous(delta = 5, sd = 12), costs = c(400, 100))
#' @export
ss_optimal_ratio <- function(x, costs, ratios = seq(0.25, 4, by = 0.05)) {
  if (!is_ss(x) || length(x$n) != 2 || x$solved_for != "n") stop("Give a two-group ss object that solved for n.", call. = FALSE)
  if (!"ratio" %in% names(x$args)) stop("This design has no allocation ratio.", call. = FALSE)
  rows <- lapply(ratios, function(k) {
    o <- tryCatch(suppressMessages(update(x, ratio = k)), error = function(e) NULL)
    if (is.null(o)) return(NULL)
    data.frame(ratio = k, n1 = unname(o$n[1]), n2 = unname(o$n[2]), n_total = o$n_total, cost = sum(costs * o$n))
  })
  tab <- do.call(rbind, rows)
  best <- tab[which.min(tab$cost), ]
  base_cost <- sum(costs * x$n)
  structure(list(table = tab, best = best, base = data.frame(ratio = x$args[["ratio"]], n_total = x$n_total, cost = base_cost),
                 saving = 1 - best$cost / base_cost, groups = names(x$n), title = x$title), class = "ss_optimal_ratio")
}

#' @export
print.ss_optimal_ratio <- function(x, ...) {
  cat(.rule(paste("Cheapest allocation:", x$title)), "\n")
  cat("  Current ratio ", .fmt_num(x$base$ratio), ": total n ", .fmt_int(x$base$n_total), ", cost ", .fmt_num(x$base$cost, 4), "\n", sep = "")
  cat("  Cheapest ratio ", .fmt_num(x$best$ratio), ": ", x$groups[1], " ", .fmt_int(x$best$n1), ", ", x$groups[2], " ", .fmt_int(x$best$n2),
      " (total ", .fmt_int(x$best$n_total), "), cost ", .fmt_num(x$best$cost, 4), "\n", sep = "")
  cat("  Saving: ", .fmt_pct(x$saving, 1), "\n", sep = "")
  invisible(x)
}

#' Cost-optimal cluster size
#'
#' m = sqrt(cost_cluster (1 - icc) / (cost_person icc)) (Raudenbush 1997).
#' With a base design, also gives the clusters needed and the cost for a
#' range of cluster sizes.
#'
#' @param icc Intracluster correlation.
#' @param cost_cluster Cost of adding one cluster.
#' @param cost_person Cost of adding one participant.
#' @param x Optional individually randomised `ss` object.
#' @param sizes Cluster sizes to tabulate.
#' @return An object of class `ss_optimal_cluster`.
#' @references
#' Raudenbush SW. Statistical analysis and optimal design for cluster
#'   randomized trials. Psychol Methods. 1997;2(2):173-85.
#' @examples
#' ss_optimal_cluster(icc = 0.05, cost_cluster = 2000, cost_person = 50)
#' ss_optimal_cluster(icc = 0.05, cost_cluster = 2000, cost_person = 50,
#'                    x = ss_rct_binary(p_control = 0.3, p_treatment = 0.2))
#' @export
ss_optimal_cluster <- function(icc, cost_cluster, cost_person, x = NULL, sizes = NULL) {
  .as_prop(icc, "icc")
  m <- sqrt(cost_cluster * (1 - icc) / (cost_person * icc))
  tab <- NULL
  if (!is.null(x)) {
    if (is.null(sizes)) sizes <- unique(pmax(2, round(m * c(0.25, 0.5, 0.75, 1, 1.5, 2, 3))))
    tab <- do.call(rbind, lapply(sizes, function(s) {
      o <- ss_rct_cluster(x, cluster_size = s, icc = icc)
      k <- sum(o$extra$clusters)
      data.frame(cluster_size = s, clusters_total = k, n_total = o$n_total, cost = k * cost_cluster + o$n_total * cost_person)
    }))
  }
  structure(list(m = m, icc = icc, table = tab), class = "ss_optimal_cluster")
}

#' @export
print.ss_optimal_cluster <- function(x, ...) {
  cat(.rule("Cost-optimal cluster size"), "\n")
  cat("  Optimal mean cluster size: ", .fmt_num(x$m, 3), " (round to ", round(x$m), ")\n", sep = "")
  if (!is.null(x$table)) {
    cat("\n")
    df <- x$table
    df$cost <- .fmt_num(df$cost, 4)
    print(df, row.names = FALSE)
  }
  invisible(x)
}
