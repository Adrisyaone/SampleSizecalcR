# Step-by-step explanation -----------------------------------------------------

.f4 <- function(v) formatC(v, format = "f", digits = 4)
.g <- function(v) .fmt_num(v, 3)

.plug <- function(x) {
  i <- x$inputs
  fam <- x$family
  out <- character()
  if (fam == "prevalence" && x$solved_for == "n" && identical(x$method, "wald")) {
    z <- .z_conf(i[["conf"]])
    out <- sprintf("n0 = %s^2 x %s x %s / %s^2 = %s", .f4(z), .g(i[["p"]]), .g(1 - i[["p"]]), .g(i[["d"]]), .g(z^2 * i[["p"]] * (1 - i[["p"]]) / i[["d"]]^2))
  } else if (fam %in% c("two_props", "casecontrol", "cohort", "rct_binary") && x$solved_for == "n" &&
             x$method %in% c("fleiss", "who") && (is.null(i[["hypothesis"]]) || i[["hypothesis"]] == "superiority")) {
    pA <- switch(fam, two_props = i[["p1"]], casecontrol = i[["p1"]], cohort = i[["p1"]], rct_binary = i[["p_control"]])
    pB <- switch(fam, two_props = i[["p2"]], casecontrol = i[["p0"]], cohort = i[["p0"]], rct_binary = i[["p_treatment"]])
    k <- i[["ratio"]] %||% 1
    if (fam == "rct_binary") k <- k
    za <- .z_alpha(x$alpha, x$sides)
    zb <- .z_beta(x$target_power)
    V <- .tp_var(pA, pB, k, x$method, null_p = i[["p0"]])
    nA <- (za * sqrt(V$V0) + zb * sqrt(V$V1))^2 / (pA - pB)^2
    if (x$method == "fleiss") out <- c(out, sprintf("pbar = (pA + k pB) / (1 + k) = (%s + %s x %s) / %s = %s", .g(pA), .g(k), .g(pB), .g(1 + k), .g((pA + k * pB) / (1 + k))))
    out <- c(out,
      sprintf("null variance V0 = %s;  alternative variance V1 = %s", .g(V$V0), .g(V$V1)),
      sprintf("n = (%s x sqrt(%s) + %s x sqrt(%s))^2 / (%s - %s)^2 = %s", .f4(za), .g(V$V0), .f4(zb), .g(V$V1), .g(pA), .g(pB), .g(nA)))
  } else if (fam %in% c("casecontrol_precision", "cohort_precision") && x$solved_for == "n") {
    z <- .z_conf(i[["conf"]])
    V <- if (fam == "casecontrol_precision") 1 / (i[["p1"]] * (1 - i[["p1"]])) + 1 / ((i[["ratio"]] %||% 1) * i[["p0"]] * (1 - i[["p0"]])) else (1 - i[["p1"]]) / i[["p1"]] + (1 - i[["p0"]]) / ((i[["ratio"]] %||% 1) * i[["p0"]])
    out <- sprintf("n = %s^2 x %s / [ln(1 - %s)]^2 = %s", .f4(z), .g(V), .g(i[["rel"]]), .g(z^2 * V / log(1 - i[["rel"]])^2))
  } else if (fam %in% c("two_means", "mean_test", "rct_continuous") && x$solved_for == "n" && identical(x$method, "z")) {
    za <- .z_alpha(x$alpha, x$sides)
    zb <- .z_beta(x$target_power)
    if (fam == "mean_test") {
      out <- sprintf("n = ((%s + %s) x %s / %s)^2 = %s", .f4(za), .f4(zb), .g(i[["sd"]]), .g(i[["mua"]] - i[["mu0"]]), .g(((za + zb) * i[["sd"]] / (i[["mua"]] - i[["mu0"]]))^2))
    } else {
      k <- i[["ratio"]] %||% 1
      sd2 <- i[["sd2"]] %||% i[["sd"]]
      out <- sprintf("n = (%s + %s)^2 x (%s^2 + %s^2 / %s) / %s^2 = %s", .f4(za), .f4(zb), .g(i[["sd"]]), .g(sd2), .g(k), .g(i[["delta"]]), .g((za + zb)^2 * (i[["sd"]]^2 + sd2^2 / k) / i[["delta"]]^2))
    }
  } else if (fam %in% c("two_means", "mean_test", "rct_continuous", "paired_means") && x$solved_for == "n") {
    out <- "t-test: n is the smallest value at which the noncentral t power reaches the target (as in stats::power.t.test)."
  } else if (fam == "rate_precision" && x$solved_for == "n") {
    z <- .z_conf(i[["conf"]])
    out <- sprintf("n = (%s / %s)^2 = %s", .f4(z), .g(i[["rel"]]), .g((z / i[["rel"]])^2))
  }
  out
}

#' Show the calculation step by step
#'
#' Prints the formula, the critical values, the formula with the numbers
#' substituted, the rounding and each adjustment, laid out for teaching.
#'
#' @param x An `ss` object.
#' @return `x`, invisibly.
#' @examples
#' ss_explain(ss_two_props(p1 = 0.15, p2 = 0.25))
#' ss_explain(ss_prevalence(p = 0.2, d = 0.05) |> ss_adjust(deff = 2))
#' @export
ss_explain <- function(x) {
  if (!is_ss(x)) stop("`x` must be an ss object.", call. = FALSE)
  cat(.rule(paste("How it was calculated:", x$title)), "\n")
  step <- 0
  st <- function(title) { step <<- step + 1; cat("\n", step, ". ", title, "\n", sep = "") }
  st("Inputs")
  .print_rows(x$params, indent = 3)
  st("Formula")
  cat(paste0("   ", x$formula), sep = "\n")
  if (!is.null(x$alpha) || !is.null(x$conf)) {
    st("Critical values")
    if (!is.null(x$conf)) cat("   z for ", .fmt_pct(x$conf), " confidence = ", .f4(.z_conf(x$conf)), "\n", sep = "")
    if (!is.null(x$alpha)) cat("   z for alpha = ", .fmt_num(x$alpha), " (", .ordinal_side(x$sides %||% 2), ") = ", .f4(.z_alpha(x$alpha, x$sides %||% 2)), "\n", sep = "")
    if (!is.null(x$target_power)) cat("   z for ", .fmt_pct(x$target_power), " power = ", .f4(.z_beta(x$target_power)), "\n", sep = "")
  }
  pl <- .plug(x)
  if (length(pl)) {
    st("Numbers substituted")
    cat(paste0("   ", pl), sep = "\n")
  } else if (!is.null(x$steps) && nrow(x$steps)) {
    st("Intermediate values")
    .print_rows(stats::setNames(x$steps$value, x$steps$step), indent = 3)
  }
  if (x$solved_for == "n") {
    st("Rounding")
    cat("   ", paste(unique(.fmt_num(x$n_raw, 4)), collapse = " / "), " rounded ", if (x$rounding == "ceiling") "up" else x$rounding, " = ",
        .fmt_groups(x$n_unadjusted, x), "\n", sep = "")
  } else {
    st("Result")
    .print_rows(.result_lines(x), indent = 3)
  }
  if (length(x$adjustments)) {
    st("Adjustments, in order")
    for (a in x$adjustments) cat("   ", a$label, ": ", a$detail, " = ", paste(.fmt_int(a$to), collapse = " / "), "\n", sep = "")
  }
  if (!is.null(x$power) && x$solved_for == "n" && x$approach == "power") {
    st("Check")
    cat("   Power at the rounded sample size: ", .fmt_pct(x$power, 1), "\n", sep = "")
  }
  cat("\n")
  invisible(x)
}
