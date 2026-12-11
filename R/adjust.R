# Adjustments ---------------------------------------------------------------

#' Design effect for cluster sampling or cluster randomisation
#'
#' `1 + ((cv^2 + 1) * m - 1) * icc`, which reduces to `1 + (m - 1) * icc`
#' when all clusters have the same size (Eldridge et al., 2006).
#'
#' @param cluster_size Mean cluster size m.
#' @param icc Intracluster correlation coefficient.
#' @param cv Coefficient of variation of cluster size (0 = equal sizes).
#' @return The design effect.
#' @references
#' Eldridge SM, Ashby D, Kerry S. Sample size for cluster randomized trials:
#'   effect of coefficient of variation of cluster size and analysis method.
#'   Int J Epidemiol. 2006;35(5):1292-300.
#' @examples
#' deff_cluster(cluster_size = 20, icc = 0.05)
#' deff_cluster(cluster_size = 20, icc = 0.05, cv = 0.4)
#' @export
deff_cluster <- function(cluster_size, icc, cv = 0) {
  .as_pos(cluster_size, "cluster_size")
  .as_prop(icc, "icc", closed = TRUE)
  if (cv < 0) stop("`cv` must be zero or positive.", call. = FALSE)
  1 + ((cv^2 + 1) * cluster_size - 1) * icc
}

#' Finite population correction
#'
#' `n0 * N / (n0 + N - 1)`.
#'
#' @param n0 Sample size for an infinite population.
#' @param N Population size.
#' @return Corrected sample size (not rounded).
#' @section Formula:
#' `r .rd_formula("ss_adjust")`
#' @references
#' Cochran WG. Sampling techniques. 3rd ed. New York: Wiley; 1977.
#' @examples
#' fpc(864.36, 1500)
#' @export
fpc <- function(n0, N) {
  if (!is.finite(N)) return(n0)
  n0 * N / (n0 + N - 1)
}

#' Adjust a required sample size
#'
#' Applies corrections in a fixed order and records each step for the
#' methods text: (1) finite population correction, (2) design effect,
#' (3) non-response, dropout or loss to follow-up.
#'
#' @param x An `ss` object that solved for n.
#' @param N Population size, for the finite population correction
#'   (single-group designs only).
#' @param deff Design effect, or give `icc` and `cluster_size` (and
#'   optionally `cv`) to compute it with [deff_cluster()].
#' @param icc,cluster_size,cv See [deff_cluster()].
#' @param nonresponse Expected proportion who do not respond.
#' @param dropout Expected proportion lost to follow-up or dropping out.
#' @param round_each Round up after every step (as most textbooks do)?
#'   If `FALSE`, rounds only at the end.
#' @return The `ss` object with adjusted `n`.
#' @section Formula:
#' `r .rd_formula("ss_adjust")`
#' @references
#' Cochran WG. Sampling techniques. 3rd ed. New York: Wiley; 1977.
#'
#' Donner A, Birkett N, Buck C. Randomization by cluster: sample size
#'   requirements and analysis. Am J Epidemiol. 1981;114(6):906-14.
#'
#' Eldridge SM, Ashby D, Kerry S. Sample size for cluster randomized trials:
#'   effect of coefficient of variation of cluster size and analysis method.
#'   Int J Epidemiol. 2006;35(5):1292-300.
#' @examples
#' ss_prevalence(p = 0.2, d = 0.05) |>
#'   ss_adjust(N = 5000, deff = 2, nonresponse = 0.1)
#' @export
ss_adjust <- function(x, N = NULL, deff = NULL, icc = NULL, cluster_size = NULL,
                      cv = 0, nonresponse = NULL, dropout = NULL,
                      round_each = TRUE) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  if (x$solved_for != "n") {
    stop("ss_adjust() inflates a required sample size. This result solved for ",
         x$solved_for, "; for a fixed n, give the number expected to complete.",
         call. = FALSE)
  }
  call_args <- list(N = N, deff = deff, icc = icc, cluster_size = cluster_size,
                    cv = cv, nonresponse = nonresponse, dropout = dropout,
                    round_each = round_each)
  call_args <- call_args[!vapply(call_args, is.null, logical(1))]
  if (identical(call_args$cv, 0)) call_args$cv <- NULL
  if (identical(call_args$round_each, TRUE)) call_args$round_each <- NULL

  cur <- if (round_each) x$n else x$n_raw
  if (!round_each && length(x$adjustments)) cur <- x$n
  rnd <- function(v) if (round_each) ss_round(v, x$rounding) else v
  adj <- x$adjustments

  if (!is.null(N) && is.finite(N)) {
    .as_pos(N, "N")
    if (length(cur) > 1) stop("The finite population correction applies to single-group designs.", call. = FALSE)
    from <- cur
    to <- rnd(fpc(cur, N))
    adj[[length(adj) + 1]] <- list(type = "fpc", value = N,
      label = paste0("After finite population correction (N = ", .fmt_int(N), ")"),
      detail = sprintf("n = n0 x N / (n0 + N - 1) = %s x %s / (%s + %s - 1) = %s",
                       .fmt_num(from), .fmt_int(N), .fmt_num(from), .fmt_int(N), .fmt_num(fpc(from, N))),
      from = from, to = to)
    cur <- to
  }
  if (!is.null(icc) || !is.null(cluster_size)) {
    if (!is.null(deff)) stop("Give either `deff` or `icc` with `cluster_size`, not both.", call. = FALSE)
    if (is.null(icc) || is.null(cluster_size)) stop("`icc` and `cluster_size` go together.", call. = FALSE)
    deff <- deff_cluster(cluster_size, icc, cv)
    deff_detail <- sprintf("DEFF = 1 + ((cv^2 + 1) x m - 1) x ICC = 1 + ((%s^2 + 1) x %s - 1) x %s = %s",
                           .fmt_num(cv), .fmt_num(cluster_size), .fmt_num(icc), .fmt_num(deff, 4))
    deff_extra <- list(icc = icc, cluster_size = cluster_size, cv = cv)
  } else {
    deff_detail <- NULL
    deff_extra <- list()
  }
  if (!is.null(deff) && deff != 1) {
    .as_pos(deff, "deff")
    from <- cur
    to <- rnd(cur * deff)
    adj[[length(adj) + 1]] <- c(list(type = "deff", value = deff,
      label = paste0("After design effect ", .fmt_num(deff, 3)),
      detail = paste(c(deff_detail, sprintf("n x DEFF = %s x %s", paste(.fmt_num(from), collapse = "/"), .fmt_num(deff, 4))), collapse = "; "),
      from = from, to = to), deff_extra)
    cur <- to
  }
  for (kind in c("nonresponse", "dropout")) {
    rate <- if (kind == "nonresponse") nonresponse else dropout
    if (!is.null(rate) && rate > 0) {
      .as_prop(rate, kind)
      from <- cur
      to <- rnd(cur / (1 - rate))
      word <- if (kind == "nonresponse") "non-response" else "dropout"
      adj[[length(adj) + 1]] <- list(type = kind, value = rate,
        label = paste0("After ", .fmt_pct(rate), " ", word),
        detail = sprintf("n / (1 - %s) = %s / %s", .fmt_num(rate), paste(.fmt_num(from), collapse = "/"), .fmt_num(1 - rate)),
        from = from, to = to)
      cur <- to
    }
  }
  if (!round_each) {
    cur <- ss_round(cur, x$rounding)
    if (length(adj)) adj[[length(adj)]]$to <- cur
  }
  names(cur) <- names(x$n)
  for (i in seq_along(adj)) names(adj[[i]]$to) <- names(x$n)
  x$adjustments <- adj
  x$n <- cur
  x$n_total <- sum(cur)
  if (length(call_args)) x$adjust_calls[[length(x$adjust_calls) + 1]] <- call_args
  x
}

# Used by design functions that take adjustment arguments directly.
.auto_adjust <- function(x, ...) {
  a <- list(...)
  a <- a[!vapply(a, function(v) is.null(v) || (is.numeric(v) && length(v) == 1 && (v == 0 || (identical(v, 1)) || is.infinite(v))), logical(1))]
  if (x$solved_for != "n" || !length(a)) return(x)
  out <- do.call(ss_adjust, c(list(x), a))
  # adjustments made through the design function's own arguments are
  # re-applied by update() through those arguments, not through adjust_calls
  out$adjust_calls <- x$adjust_calls
  out
}
