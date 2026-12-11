# Survival --------------------------------------------------------------------
# In the helpers k = n_E / n_C, where E is the group whose hazard is the
# numerator of the hazard ratio (Freedman's convention; Schoenfeld's formula
# is symmetric in k).

.surv_events <- function(hr, k, alpha, sides, power, method, margin = 1) {
  za <- .z_alpha(alpha, sides)
  zb <- .z_beta(power)
  if (method == "schoenfeld") {
    (za + zb)^2 * (1 + k)^2 / (k * (log(hr) - log(margin))^2)
  } else {
    (za + zb)^2 * (1 + k * hr)^2 / (k * (1 - hr)^2)
  }
}

.surv_power <- function(D, hr, k, alpha, sides, method, margin = 1) {
  za <- .z_alpha(alpha, sides)
  zb <- if (method == "schoenfeld") sqrt(D * k) * abs(log(hr) - log(margin)) / (1 + k) - za
        else sqrt(D * k) * abs(1 - hr) / (1 + k * hr) - za
  stats::pnorm(zb)
}

# probability of an event under exponential survival, uniform accrual over
# `accrual` and further follow-up `follow_up` after accrual ends
.p_event_exp <- function(lambda, accrual, follow_up) {
  if (is.null(accrual) || accrual == 0) return(1 - exp(-lambda * follow_up))
  1 - (exp(-lambda * follow_up) - exp(-lambda * (accrual + follow_up))) / (lambda * accrual)
}

#' Sample size or power for comparing survival (time to event)
#'
#' Number of events from Schoenfeld (1983) or Freedman (1982), converted to
#' participants with the probability of the event in each group. Leave one
#' of `n`, `power` or `hr` as `NULL`.
#'
#' @param hr Hazard ratio, group 1 vs group 2.
#' @param alpha,power,sides See [ss_two_props()].
#' @param ratio n2 / n1.
#' @param p_event Probability of observing the event: one value for both
#'   groups, or two values (group 1, group 2). If `NULL`, only the number of
#'   events is returned.
#' @param n Size of group 1 (with `p_event`), to solve for power.
#' @param events Total number of events, to solve for power without `p_event`.
#' @param method `"schoenfeld"` or `"freedman"`.
#' @param labels Group names.
#' @param direction When solving for hr: `"below"` or `"above"` 1.
#' @inheritParams ss_prevalence
#' @return An `ss` object.
#' @section Formula:
#' `r .rd_formula("ss_survival")`
#' @references
#' Schoenfeld DA. Sample-size formula for the proportional-hazards regression
#'   model. Biometrics. 1983;39(2):499-503.
#'
#' Freedman LS. Tables of the number of patients required in clinical trials
#'   using the logrank test. Stat Med. 1982;1(2):121-9.
#' @examples
#' # Book chapter: Freedman, HR 1.5, 85% power -> 225 events
#' ss_survival(hr = 1.5, power = 0.85, method = "freedman")
#' # converted to patients with event probabilities 0.55 and 0.75
#' ss_survival(hr = 1.5, power = 0.85, method = "freedman", p_event = c(0.55, 0.75))
#' @export
ss_survival <- function(hr = NULL, alpha = 0.05, power = 0.80, sides = 2,
                        ratio = 1, p_event = NULL, n = NULL, events = NULL,
                        method = c("schoenfeld", "freedman"),
                        labels = c("Group 1", "Group 2"),
                        direction = c("below", "above"), rounding = NULL) {
  args <- .capture_args(environment())
  method <- match.arg(method)
  direction <- match.arg(direction)
  args$method <- method
  hr <- .as_pos(hr, "hr", allow_null = TRUE)
  alpha <- .as_prop(alpha, "alpha")
  power <- .as_prop(power, "power", allow_null = TRUE)
  sides <- .as_sides(sides)
  args$sides <- sides
  k <- .as_pos(ratio, "ratio")
  if (!is.null(p_event)) {
    if (length(p_event) == 1) p_event <- c(p_event, p_event)
    if (length(p_event) != 2) stop("`p_event` must have one or two values.", call. = FALSE)
    p_event <- c(.as_prop(p_event[1], "p_event", closed = FALSE), .as_prop(p_event[2], "p_event"))
  }
  if (!is.null(n) && !is.null(events)) stop("Give `n` or `events`, not both.", call. = FALSE)
  if (!is.null(n) && is.null(p_event)) stop("`n` needs `p_event`; or give `events`.", call. = FALSE)
  nn <- if (!is.null(n)) n else events
  target <- .solve_target(n = nn, power = power, hr = hr)
  if (!is.null(hr) && hr == 1) stop("`hr` must differ from 1.", call. = FALSE)
  base <- c("Hazard ratio" = if (is.null(hr)) "to solve" else .fmt_num(hr),
            "Alpha" = paste(.fmt_num(alpha), .ordinal_side(sides)))
  if (k != 1) base <- c(base, "Allocation ratio" = paste0("1:", .fmt_num(k)))
  if (!is.null(p_event)) base <- c(base, "Probability of the event" = paste(.fmt_pct(p_event[1], 1), "/", .fmt_pct(p_event[2], 1)))
  ev_formula <- if (method == "schoenfeld") "D = (z_a + z_b)^2 (1 + k)^2 / (k (ln HR)^2)" else "D = (z_a + z_b)^2 (1 + r HR)^2 / (r (1 - HR)^2), r = n1 / n2"
  common <- list(fun = "ss_survival", args = args, family = "survival",
                 title = "Comparison of survival (log-rank / Cox)", approach = "power",
                 alpha = alpha, sides = sides, method = method,
                 method_label = if (method == "schoenfeld") "Schoenfeld (1983) events formula" else "Freedman (1982) events formula",
                 formula = c(ev_formula, if (!is.null(p_event)) "n1 = D / (p1 + k p2), n2 = k n1"),
                 refs = if (method == "schoenfeld") "schoenfeld1983" else "freedman1982")
  if (target == "n") {
    D <- .surv_events(hr, 1 / k, alpha, sides, power, method)
    if (is.null(p_event)) {
      x <- do.call(.new_ss, c(common, list(solved_for = "n", groups = "Events", unit = "events",
        n_raw = D, rounding = rounding,
        inputs = list(hr = hr, alpha = alpha, power = power, sides = sides, ratio = k),
        params = c(base, "Power" = .fmt_pct(power)), target_power = power,
        steps = .make_steps("Events D" = .fmt_num(D, 6)),
        notes = "Give `p_event` to convert events into participants.")))
      x$power <- .surv_power(x$n_unadjusted, hr, 1 / k, alpha, sides, method)
      x$extra$events <- x$n_unadjusted
      return(x)
    }
    n1 <- D / (p_event[1] + k * p_event[2])
    x <- do.call(.new_ss, c(common, list(solved_for = "n", groups = labels, n_raw = c(n1, k * n1),
      rounding = rounding,
      inputs = list(hr = hr, alpha = alpha, power = power, sides = sides, ratio = k, p_event = p_event),
      params = c(base, "Power" = .fmt_pct(power)), target_power = power,
      steps = .make_steps("Events D" = .fmt_num(D, 6), "n1" = .fmt_num(n1, 6)))))
    x$extra$events <- ss_round(D, rounding)
    x$power <- .surv_power(sum(x$n_unadjusted * p_event), hr, 1 / k, alpha, sides, method)
    return(x)
  }
  D <- if (!is.null(n)) n * (p_event[1] + k * p_event[2]) else events
  grp <- if (!is.null(n)) labels else "Events"
  nvec <- if (!is.null(n)) c(n, k * n) else events
  unit <- if (!is.null(n)) "participants" else "events"
  if (target == "power") {
    return(do.call(.new_ss, c(common, list(solved_for = "power", groups = grp, n = nvec, unit = unit,
      inputs = list(hr = hr, alpha = alpha, n = n, events = D, sides = sides, ratio = k, p_event = p_event),
      params = c(base, "Events" = .fmt_num(D, 4)), power = .surv_power(D, hr, 1 / k, alpha, sides, method)))))
  }
  f <- function(h) .surv_power(D, h, 1 / k, alpha, sides, method) - power
  interval <- if (direction == "below") c(1e-4, 1 - 1e-9) else c(1 + 1e-9, 1e4)
  hr <- .root(f, interval)
  if (is.na(hr)) stop("No hazard ratio in that direction reaches the target power.", call. = FALSE)
  do.call(.new_ss, c(common, list(solved_for = "effect", groups = grp, n = nvec, unit = unit,
    inputs = list(hr = hr, alpha = alpha, power = power, n = n, events = D, sides = sides, ratio = k, p_event = p_event),
    params = c(base, "Power" = .fmt_pct(power), "Events" = .fmt_num(D, 4)), power = power, target_power = power,
    effect = list(label = "hazard ratio", value = hr, display = .fmt_num(hr, 2)))))
}
