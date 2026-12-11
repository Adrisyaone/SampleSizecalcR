# G*Power's five types of power analysis -------------------------------------

.ga_types <- c(a_priori = "A priori: compute required sample size",
               post_hoc = "Post hoc: compute achieved power",
               sensitivity = "Sensitivity: compute required effect size",
               criterion = "Criterion: compute required alpha",
               compromise = "Compromise: compute implied alpha and power")

# Arguments that pin a design at its current sample size, power left free.
.pinned_args <- function(x) {
  if (x$approach != "power") stop("This works for hypothesis tests (power-based designs), not precision-based ones.", call. = FALSE)
  if (x$family == "cluster") stop("Use the individually randomised design inside ss_rct_cluster() for this analysis.", call. = FALSE)
  if (x$family %in% c("survival", "rct_survival") && x$unit == "events") stop("Give `p_event` so the design has a sample size in participants.", call. = FALSE)
  fun <- get(x$fun, envir = asNamespace("SampleSizeCalcR"))
  a <- .args_for_n(x)
  a <- a[names(a) %in% names(formals(fun))]
  if (x$family == "stepped_wedge") {
    a$clusters_per_step <- x$extra$clusters_per_step
    a$cluster_size <- x$extra$cluster_size
  } else {
    a$n <- unname(x$n_unadjusted[x$extra$n_ref %||% 1])
  }
  a["power"] <- list(NULL)
  list(fun = fun, args = a)
}

.power_at_alpha <- function(p, alpha) {
  a <- p$args
  a$alpha <- alpha
  suppressMessages(suppressWarnings(do.call(p$fun, a)))
}

# Cohen's standardised effect size for a result, as G*Power reports it.
.cohen_es <- function(x) {
  i <- x$inputs
  g <- function(nm) i[[nm]]
  out <- tryCatch(switch(x$family,
    two_means = , rct_continuous = , wilcoxon = if (isTRUE(g("paired"))) c("Effect size dz" = g("delta") / g("sd")) else c("Effect size d" = g("delta") / g("sd")),
    paired_means = c("Effect size dz" = g("delta") / g("sd_diff")),
    mean_test = c("Effect size d" = (g("mua") - g("mu0")) / g("sd")),
    crossover = c("Effect size dz" = g("delta") / (g("sd_within") * sqrt(2))),
    two_props = c("Effect size h" = es_h(g("p1"), g("p2"))),
    rct_binary = c("Effect size h" = es_h(g("p_control"), g("p_treatment"))),
    prevalence_test = c("Effect size h" = es_h(g("pa"), g("p0"))),
    correlation = c("Correlation r" = g("r")),
    two_correlations = c("Effect size q" = atanh(g("r1")) - atanh(g("r2"))),
    anova = , anova_rm = c("Effect size f" = g("f")),
    linear_regression = c("Effect size f2" = g("f2")),
    chisq = c("Effect size w" = g("w")),
    NULL), error = function(e) NULL)
  if (is.null(out) || !length(out) || !is.finite(out)) return(NULL)
  out
}

.ss_analysis <- function(type, x, alpha, power, extra = list()) {
  structure(c(list(type = type, result = x, alpha = alpha, power = power), extra), class = "ss_analysis")
}

#' Criterion and compromise power analyses (as in G&#42;Power)
#'
#' With the sample size and effect size fixed:
#' * `ss_criterion()` finds the significance level (alpha) that gives the
#'   target power;
#' * `ss_compromise()` finds alpha and power when only their ratio is fixed:
#'   `q = beta / alpha` (for example `q = 1` treats both errors as equally
#'   serious, `q = 4` follows the usual 0.05 / 0.20 convention).
#'
#' These complete G&#42;Power's five types of analysis: *a priori* (sample size;
#' leave `n` out), *post hoc* (power; give `n` with `power = NULL`),
#' *sensitivity* (effect size; leave the effect out), *criterion* and
#' *compromise*. [ss_power_analysis()] runs any of the five by name.
#'
#' @param x An `ss` object from a power-based design.
#' @param power Target power for `ss_criterion()`; defaults to the power the
#'   design was planned with.
#' @param q Ratio beta / alpha for `ss_compromise()`.
#' @return An object of class `ss_analysis`: the alpha, the power and the
#'   design recomputed at that alpha (`$result`).
#' @references
#' Faul F, Erdfelder E, Lang AG, Buchner A. G&#42;Power 3: a flexible statistical
#'   power analysis program for the social, behavioral, and biomedical
#'   sciences. Behav Res Methods. 2007;39(2):175-91.
#' @examples
#' x <- ss_two_means(delta = 5, sd = 12, n = 60, power = NULL)
#' ss_criterion(x, power = 0.80)
#' ss_compromise(x, q = 1)
#' @export
ss_criterion <- function(x, power = NULL) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  p <- .pinned_args(x)
  target <- .as_prop(power %||% x$target_power %||% 0.80, "power")
  g <- function(a) .power_at_alpha(p, a)$power - target
  hi <- 0.5
  if (g(hi) < 0) stop("Even alpha = 0.5 does not reach this power: the sample or the effect is too small.", call. = FALSE)
  lo <- 1e-12
  if (g(lo) > 0) stop("This power is reached at any alpha: the sample is larger than needed.", call. = FALSE)
  a <- stats::uniroot(g, c(lo, hi), tol = 1e-10)$root
  .ss_analysis("criterion", .power_at_alpha(p, a), a, target)
}

#' @rdname ss_criterion
#' @export
ss_compromise <- function(x, q = 1) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  q <- .as_pos(q, "q")
  p <- .pinned_args(x)
  g <- function(a) (1 - .power_at_alpha(p, a)$power) - q * a
  a <- stats::uniroot(g, c(1e-12, 1 / (1 + q) - 1e-9), tol = 1e-10)$root
  r <- .power_at_alpha(p, a)
  .ss_analysis("compromise", r, a, r$power, list(q = q))
}

#' Any of G&#42;Power's five types of power analysis
#'
#' One entry point for the five analyses G&#42;Power offers, applied to an
#' existing result:
#'
#' | `type`          | Given                         | Computes        |
#' |-----------------|-------------------------------|-----------------|
#' | `"a_priori"`    | alpha, power, effect          | sample size     |
#' | `"post_hoc"`    | alpha, sample size, effect    | power           |
#' | `"sensitivity"` | alpha, power, sample size     | effect size     |
#' | `"criterion"`   | power, sample size, effect    | alpha           |
#' | `"compromise"`  | beta/alpha ratio, n, effect   | alpha and power |
#'
#' @param x An `ss` object from a power-based design.
#' @param type One of the five types above.
#' @param n Sample size (first group, or as the design defines it) for
#'   `post_hoc`, `sensitivity`, `criterion` and `compromise`; defaults to the
#'   design's own.
#' @param power Target power (`a_priori`, `sensitivity`, `criterion`).
#' @param q Ratio beta / alpha (`compromise`).
#' @return An `ss` object (first three types) or an `ss_analysis` object.
#' @examples
#' x <- ss_anova(f = 0.25, k = 3)
#' ss_power_analysis(x, "post_hoc", n = 40)
#' ss_power_analysis(x, "sensitivity", n = 40)
#' ss_power_analysis(x, "criterion", n = 40)
#' ss_power_analysis(x, "compromise", n = 40, q = 2)
#' @export
ss_power_analysis <- function(x, type = c("a_priori", "post_hoc", "sensitivity", "criterion", "compromise"),
                              n = NULL, power = NULL, q = 1) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  type <- match.arg(type)
  p <- .pinned_args(x)
  if (!is.null(n)) {
    if (x$family == "stepped_wedge") p$args$clusters_per_step <- n else p$args$n <- n
  }
  base <- suppressMessages(do.call(p$fun, p$args))
  base$target_power <- x$target_power
  if (type == "post_hoc") return(base)
  if (type == "criterion") return(ss_criterion(base, power %||% x$target_power))
  if (type == "compromise") return(ss_compromise(base, q))
  a <- p$args
  a$power <- power %||% x$target_power %||% 0.80
  if (type == "a_priori") {
    if (x$family == "stepped_wedge") a["clusters_per_step"] <- list(NULL) else a["n"] <- list(NULL)
    return(suppressMessages(do.call(p$fun, a)))
  }
  eff <- .registry()[[x$fun]]$effect
  if (x$fun == "ss_stepped_wedge" && !is.null(x$inputs[["p1"]])) eff <- "p2"
  if (is.null(eff)) stop("A sensitivity analysis is not available for this design.", call. = FALSE)
  a[eff] <- list(NULL)
  if (x$fun == "ss_linear_regression") a["r2"] <- list(NULL)
  if (x$fun == "ss_anova") a[c("means", "sd")] <- list(NULL)
  if (x$fun == "ss_mcnemar") stop("A sensitivity analysis is not available for McNemar's test.", call. = FALSE)
  suppressMessages(do.call(p$fun, a))
}

#' @export
print.ss_analysis <- function(x, ...) {
  r <- x$result
  cat(.rule(paste0(.ga_types[[x$type]], ": ", r$title)), "\n")
  grp <- .fmt_groups(r$n, r)
  if (x$type == "criterion") {
    cat("  Answer: alpha = ", format(signif(x$alpha, 4)), " gives ", .fmt_pct(x$power), " power with ", grp, "\n\n", sep = "")
  } else {
    cat("  Answer: alpha = ", format(signif(x$alpha, 4)), " and power = ", .fmt_pct(x$power, 1),
        " (beta/alpha = ", .fmt_num(x$q), ") with ", grp, "\n\n", sep = "")
  }
  rows <- r$params[!names(r$params) %in% c("Alpha", "Power")]
  rows <- c(rows, "Alpha" = format(signif(x$alpha, 4)), "Beta" = format(signif(1 - x$power, 4)),
            "Power" = .fmt_pct(x$power, 1), "Sample size" = grp)
  .print_rows(rows)
  invisible(x)
}

#' A G&#42;Power-style protocol of a power analysis
#'
#' Lists the analysis type, the input parameters and the output (Cohen's
#' effect size, noncentrality parameter, critical value, degrees of freedom,
#' total sample size and actual power), laid out like G&#42;Power's protocol
#' window, so the calculation can be checked against G&#42;Power or pasted into
#' a report.
#'
#' @param x An `ss` object from a power-based design, or an `ss_analysis`
#'   object from [ss_criterion()] or [ss_compromise()].
#' @return An object of class `ss_protocol` (a list), printed as text.
#' @examples
#' ss_protocol(ss_anova(f = 0.25, k = 3))
#' ss_protocol(ss_two_means(delta = 5, sd = 12))
#' @export
ss_protocol <- function(x) {
  type <- NULL
  if (inherits(x, "ss_analysis")) {
    type <- x$type
    x <- x$result
  }
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  if (x$approach != "power") stop("A protocol is for hypothesis tests (power-based designs).", call. = FALSE)
  type <- type %||% switch(x$solved_for, n = "a_priori", power = "post_hoc", effect = "sensitivity", "a_priori")
  pr <- x$extra$protocol %||% .default_protocol(x)
  input <- x$params
  es <- .cohen_es(x)
  if (!is.null(es) && !names(es) %in% names(input)) input <- c(stats::setNames(format(signif(es, 4)), names(es)), input)
  out <- c()
  if (!is.null(pr$ncp)) out["Noncentrality parameter"] <- format(signif(pr$ncp, 6))
  if (!is.null(pr$crit)) out[pr$crit_name %||% "Critical value"] <- format(signif(pr$crit, 6))
  if (!is.null(pr$df1)) out[if (is.null(pr$df2)) "Df" else "Numerator df"] <- format(signif(pr$df1, 6))
  if (!is.null(pr$df2)) out["Denominator df"] <- format(signif(pr$df2, 6))
  if (length(x$n) > 1) for (i in seq_along(x$n)) out[paste("Sample size,", tolower(names(x$n)[i]))] <- .fmt_int(x$n_unadjusted[i])
  out["Total sample size"] <- .fmt_int(sum(x$n_unadjusted))
  if (!is.null(x$power)) out["Actual power"] <- format(round(x$power, 4), nsmall = 4)
  structure(list(type = type, family = pr$family, test = pr$test, title = x$title, input = input, output = out),
            class = "ss_protocol")
}

.default_protocol <- function(x) {
  fam <- switch(x$family,
    two_means = , rct_continuous = , paired_means = , mean_test = "t tests",
    two_props = , rct_binary = , prevalence_test = , casecontrol = , cohort = , survival = , rct_survival = ,
    rate_test = , two_rates = , lqas_rule = "z tests", "z tests")
  pr <- list(family = fam, test = x$title)
  i <- x$inputs
  if (x$family %in% c("two_means", "rct_continuous") && identical(i$hypothesis %||% "superiority", "superiority") && !is.null(i$delta)) {
    n <- x$n_unadjusted
    s1 <- i$sd
    s2 <- i$sd2 %||% i$sd
    pr$ncp <- abs(i$delta) / sqrt(s1^2 / n[1] + s2^2 / n[2])
    pr$df1 <- sum(n) - 2
    pr$crit <- stats::qt(1 - x$alpha / x$sides, pr$df1)
    pr$crit_name <- "Critical t"
  } else if (x$family == "paired_means") {
    n <- x$n_unadjusted[1]
    pr$ncp <- abs(i$delta) / i$sd_diff * sqrt(n)
    pr$df1 <- n - 1
    pr$crit <- stats::qt(1 - x$alpha / x$sides, pr$df1)
    pr$crit_name <- "Critical t"
  } else if (!is.null(x$alpha) && !is.null(x$sides)) {
    pr$crit <- stats::qnorm(1 - x$alpha / x$sides)
    pr$crit_name <- "Critical z"
  }
  pr
}

#' @export
print.ss_protocol <- function(x, ...) {
  cat(.rule(paste("Protocol:", x$title)), "\n")
  .print_rows(c("Test family" = x$family %||% "", "Statistical test" = x$test %||% "", "Analysis" = .ga_types[[x$type]]))
  cat("\n  Input\n")
  .print_rows(x$input, indent = 4)
  cat("\n  Output\n")
  .print_rows(x$output, indent = 4)
  invisible(x)
}
