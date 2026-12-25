# Design assistant and wizard ---------------------------------------------------

.inp <- function(label, type = "num", default = NULL, choices = NULL, help = NULL) {
  list(label = label, type = type, default = default, choices = choices, help = help)
}

# Inputs each design needs, used by ss_which(), ss_wizard() and ss_app().
.registry <- function() {
  alpha <- .inp("Significance level (alpha)", "prop", 0.05)
  power <- .inp("Power", "prop", 0.80)
  sides <- .inp("One- or two-sided test", "choice", 2, c(2, 1))
  conf <- .inp("Confidence level", "prop", 0.95)
  alpha_rct <- .inp("Significance level (blank = 5% two-sided, or 2.5% one-sided for non-inferiority or superiority by a margin)", "numnull", NULL)
  sides_rct <- .inp("One- or two-sided test (auto = by hypothesis)", "choice", "auto", c("auto", 2, 1))
  list(
    ss_prevalence = list(label = "Prevalence survey: estimate one proportion", approach = "precision", effect = NULL,
      inputs = list(p = .inp("Expected prevalence (0.5 if unknown)", "prop", 0.2), d = .inp("Absolute precision, e.g. 0.05 = +/- 5 points", "prop", 0.05),
                    conf = conf, deff = .inp("Design effect (1 = simple random sampling)", "num", 1),
                    nonresponse = .inp("Expected non-response", "prop0", 0), N = .inp("Population size (Inf if large)", "num", Inf))),
    ss_prevalence_test = list(label = "Test one proportion against a known value", approach = "power", effect = "pa",
      inputs = list(p0 = .inp("Proportion under the null hypothesis", "prop", 0.5), pa = .inp("Anticipated proportion", "prop", 0.4),
                    alpha = alpha, power = power, sides = sides)),
    ss_two_props = list(label = "Compare two proportions", approach = "power", effect = "p2",
      inputs = list(p1 = .inp("Proportion in group 1", "prop", 0.15), p2 = .inp("Proportion in group 2", "prop", 0.25),
                    alpha = alpha, power = power, sides = sides, ratio = .inp("Allocation ratio n2/n1", "num", 1))),
    ss_two_props_precision = list(label = "Estimate a difference between two proportions", approach = "precision", effect = NULL,
      inputs = list(p1 = .inp("Proportion in group 1", "prop", 0.5), p2 = .inp("Proportion in group 2", "prop", 0.5),
                    d = .inp("Absolute precision for the difference", "prop", 0.05), conf = conf)),
    ss_casecontrol = list(label = "Case-control study (odds ratio test)", approach = "power", effect = "or",
      inputs = list(or = .inp("Odds ratio to detect", "num", 2), p0 = .inp("Exposure among controls", "prop", 0.3),
                    alpha = alpha, power = power, sides = sides, ratio = .inp("Controls per case", "num", 1),
                    method = .inp("Method", "choice", "fleiss", c("fleiss", "fleiss_cc", "who")))),
    ss_casecontrol_precision = list(label = "Case-control study: estimate an odds ratio", approach = "precision", effect = NULL,
      inputs = list(or = .inp("Expected odds ratio", "num", 2), p0 = .inp("Exposure among controls", "prop", 0.3),
                    rel = .inp("Relative precision, e.g. 0.25 = within 25%", "prop", 0.25), conf = conf)),
    ss_cohort = list(label = "Cohort study (relative risk test)", approach = "power", effect = "rr",
      inputs = list(rr = .inp("Relative risk to detect", "num", 2), p0 = .inp("Risk in the unexposed", "prop", 0.1),
                    alpha = alpha, power = power, sides = sides, ratio = .inp("Unexposed per exposed", "num", 1))),
    ss_cohort_precision = list(label = "Cohort study: estimate a relative risk", approach = "precision", effect = NULL,
      inputs = list(rr = .inp("Expected relative risk", "num", 2), p0 = .inp("Risk in the unexposed", "prop", 0.2),
                    rel = .inp("Relative precision", "prop", 0.5), conf = conf)),
    ss_rate_precision = list(label = "Estimate an incidence rate", approach = "precision", effect = NULL,
      inputs = list(rel = .inp("Relative precision", "prop", 0.1), conf = conf)),
    ss_rate_test = list(label = "Test one incidence rate", approach = "power", effect = "lambdaa",
      inputs = list(lambda0 = .inp("Rate under the null hypothesis", "num", 0.4), lambdaa = .inp("Anticipated rate", "num", 0.5),
                    alpha = alpha, power = power, sides = sides)),
    ss_two_rates = list(label = "Compare two incidence rates", approach = "power", effect = "lambda2",
      inputs = list(lambda1 = .inp("Rate in group 1", "num", 0.25), lambda2 = .inp("Rate in group 2", "num", 0.1),
                    alpha = alpha, power = power, sides = sides,
                    duration = .inp("Study duration (blank = follow until the event)", "numnull", NULL),
                    unit = .inp("Count", "choice", "subjects", c("subjects", "person-time")))),
    ss_mean_precision = list(label = "Estimate a mean", approach = "precision", effect = NULL,
      inputs = list(sd = .inp("Standard deviation", "num", 10), d = .inp("Absolute precision", "num", 2), conf = conf)),
    ss_mean_test = list(label = "Test one mean against a known value", approach = "power", effect = "mua",
      inputs = list(mu0 = .inp("Mean under the null hypothesis", "num", 100), mua = .inp("Anticipated mean", "num", 105),
                    sd = .inp("Standard deviation", "num", 15), alpha = alpha, power = power, sides = sides)),
    ss_two_means = list(label = "Compare two means", approach = "power", effect = "delta",
      inputs = list(delta = .inp("Difference in means", "num", 5), sd = .inp("Standard deviation", "num", 12),
                    alpha = alpha, power = power, sides = sides, ratio = .inp("Allocation ratio n2/n1", "num", 1))),
    ss_two_means_precision = list(label = "Estimate a difference between two means", approach = "precision", effect = NULL,
      inputs = list(sd = .inp("Standard deviation", "num", 10), d = .inp("Absolute precision for the difference", "num", 2), conf = conf)),
    ss_paired_means = list(label = "Paired or before-after comparison of means", approach = "power", effect = "delta",
      inputs = list(delta = .inp("Mean within-person difference", "num", 2), sd_diff = .inp("SD of the differences", "num", 5),
                    alpha = alpha, power = power, sides = sides)),
    ss_lqas = list(label = "LQAS: accept a prevalence as not exceeding a value", approach = "precision", effect = NULL,
      inputs = list(p = .inp("Prevalence threshold", "prop", 0.1), d_star = .inp("Maximum number with the characteristic", "int", 0),
                    conf = conf, N = .inp("Population size (Inf if large)", "num", Inf))),
    ss_lqas_rule = list(label = "LQAS decision rule for rejecting a lot", approach = "power", effect = NULL,
      inputs = list(p0 = .inp("Unacceptable proportion", "prop", 0.5), pa = .inp("Proportion in an acceptable lot", "prop", 0.1),
                    alpha = alpha, power = power)),
    ss_survival = list(label = "Compare survival (time to event) between two groups", approach = "power", effect = "hr",
      inputs = list(hr = .inp("Hazard ratio", "num", 0.7), p_event = .inp("Probability of the event", "prop", 0.5),
                    alpha = alpha, power = power, sides = sides,
                    method = .inp("Method", "choice", "schoenfeld", c("schoenfeld", "freedman")))),
    ss_rct_binary = list(label = "Randomised trial, binary outcome", approach = "power", effect = "p_treatment",
      inputs = list(p_control = .inp("Proportion with the outcome, control arm", "prop", 0.25),
                    p_treatment = .inp("Proportion with the outcome, intervention arm", "prop", 0.15),
                    hypothesis = .inp("Hypothesis", "choice", "superiority", c("superiority", "noninferiority", "equivalence", "superiority_margin")),
                    margin = .inp("Margin \u03b40 (non-inferiority/equivalence/superiority), e.g. 0.1", "numnull", NULL),
                    alpha = alpha_rct, sides = sides_rct, power = power, ratio = .inp("Allocation ratio intervention:control", "num", 1),
                    dropout = .inp("Expected loss to follow-up", "prop0", 0))),
    ss_rct_continuous = list(label = "Randomised trial, continuous outcome", approach = "power", effect = "delta",
      inputs = list(delta = .inp("Difference in means \u03b4 (intervention - control)", "num", 5), sd = .inp("Standard deviation", "num", 12),
                    hypothesis = .inp("Hypothesis", "choice", "superiority", c("superiority", "noninferiority", "equivalence", "superiority_margin")),
                    margin = .inp("Margin \u03b40 (non-inferiority/equivalence/superiority)", "numnull", NULL),
                    analysis = .inp("Analysis", "choice", "posttest", c("posttest", "ancova", "change")),
                    rho = .inp("Baseline-outcome correlation (ANCOVA/change)", "numnull", NULL),
                    alpha = alpha_rct, sides = sides_rct, power = power, ratio = .inp("Allocation ratio intervention:control", "num", 1),
                    dropout = .inp("Expected loss to follow-up", "prop0", 0))),
    ss_rct_survival = list(label = "Randomised trial, time-to-event outcome", approach = "power", effect = "hr",
      inputs = list(hr = .inp("Hazard ratio (intervention vs control)", "num", 0.7), p_event = .inp("Probability of the event", "prop", 0.5),
                    alpha = alpha_rct, sides = sides_rct, power = power, ratio = .inp("Allocation ratio intervention:control", "num", 1),
                    dropout = .inp("Expected loss to follow-up", "prop0", 0))),
    ss_crossover = list(label = "Crossover trial (2x2, continuous outcome)", approach = "power", effect = "delta",
      inputs = list(delta = .inp("Difference between treatments \u03b4 (A - B)", "num", 5), sd_within = .inp("Within-subject standard deviation", "num", 10),
                    hypothesis = .inp("Hypothesis", "choice", "superiority", c("superiority", "noninferiority", "equivalence", "superiority_margin")),
                    margin = .inp("Margin \u03b40 (non-inferiority/equivalence/superiority)", "numnull", NULL),
                    alpha = alpha_rct, sides = sides_rct, power = power),
      n_label = "Participants per sequence"),
    ss_repeated_measures = list(label = "Two groups with repeated measurements (baseline and follow-up)", approach = "power", effect = "delta",
      inputs = list(delta = .inp("Difference in means during follow-up", "num", 5), sd = .inp("SD of one measurement", "num", 12),
                    baseline = .inp("Measurements before randomisation", "int", 1), followup = .inp("Measurements after randomisation", "int", 3),
                    rho = .inp("Correlation between measurements", "prop", 0.6),
                    analysis = .inp("Analysis", "choice", "ancova", c("ancova", "change", "posttest")),
                    alpha = alpha, power = power, sides = sides, ratio = .inp("Allocation ratio n2/n1", "num", 1))),
    ss_stepped_wedge = list(label = "Stepped-wedge cluster randomised trial", approach = "power", effect = "delta",
      inputs = list(delta = .inp("Difference in means", "num", 5), sd = .inp("Standard deviation", "num", 15),
                    icc = .inp("Intracluster correlation (ICC)", "prop", 0.05),
                    cluster_size = .inp("People per cluster per period", "int", 20), steps = .inp("Number of steps", "int", 4),
                    baseline = .inp("Baseline periods", "int", 1), alpha = alpha, power = power, sides = sides),
      n_arg = "clusters_per_step", n_label = "Clusters switching at each step"),
    ss_matched_casecontrol = list(label = "Matched case-control study (1:M matching)", approach = "power", effect = NULL,
      inputs = list(or = .inp("Odds ratio to detect", "num", 2), p0 = .inp("Exposure among controls", "prop", 0.3),
                    controls = .inp("Controls per case", "int", 1), phi = .inp("Exposure correlation within matched sets", "num", 0.2),
                    alpha = alpha, power = power, sides = sides),
      n_label = "Number of cases (matched sets)"),
    ss_mcnemar = list(label = "Paired proportions (McNemar test)", approach = "power", effect = NULL,
      inputs = list(p10 = .inp("Pairs positive on the first measurement only", "prop", 0.25),
                    p01 = .inp("Pairs positive on the second measurement only", "prop", 0.10),
                    alpha = alpha, power = power, sides = sides),
      n_label = "Number of pairs"),
    ss_wilcoxon = list(label = "Compare two groups without assuming normality (Wilcoxon-Mann-Whitney)", approach = "power", effect = "delta",
      inputs = list(delta = .inp("Difference in means (location shift)", "num", 5), sd = .inp("Standard deviation", "num", 12),
                    parent = .inp("Assumed distribution", "choice", "normal", c("normal", "logistic", "laplace", "min")),
                    alpha = alpha, power = power, sides = sides, ratio = .inp("Allocation ratio n2/n1", "num", 1))),
    ss_chisq = list(label = "Chi-square test (goodness of fit or contingency table)", approach = "power", effect = "w",
      inputs = list(w = .inp("Effect size w (0.1 small, 0.3 medium, 0.5 large)", "num", 0.3),
                    df = .inp("Degrees of freedom", "int", 1), alpha = alpha, power = power),
      n_label = "Total sample size"),
    ss_diagnostic = list(label = "Diagnostic accuracy: sensitivity and specificity", approach = "precision", effect = NULL,
      inputs = list(sens = .inp("Expected sensitivity", "prop", 0.90), spec = .inp("Expected specificity", "prop", 0.85),
                    prev = .inp("Prevalence of the condition", "prop", 0.20), d = .inp("Precision, e.g. 0.05 = +/- 5 points", "prop", 0.05),
                    conf = conf),
      n_label = "Total people recruited"),
    ss_auc = list(label = "Diagnostic accuracy: area under the ROC curve", approach = "power", effect = NULL,
      inputs = list(auc = .inp("Expected AUC", "prop", 0.75), auc0 = .inp("AUC under the null hypothesis", "prop", 0.5),
                    ratio = .inp("People without the condition per person with it", "num", 1),
                    alpha = alpha, power = power, sides = sides),
      n_label = "People with the condition"),
    ss_kappa = list(label = "Agreement between two raters (kappa)", approach = "power", effect = "kappa",
      inputs = list(kappa = .inp("Expected kappa", "num", 0.8), kappa0 = .inp("Kappa under the null hypothesis", "num", 0.6),
                    prev = .inp("Proportion rated positive", "prop", 0.3), alpha = alpha, power = power, sides = sides),
      n_label = "Subjects rated"),
    ss_correlation = list(label = "Test a correlation", approach = "power", effect = "r",
      inputs = list(r = .inp("Correlation to detect", "num", 0.3), r0 = .inp("Correlation under the null hypothesis", "num", 0),
                    alpha = alpha, power = power, sides = sides)),
    ss_correlation_precision = list(label = "Estimate a correlation", approach = "precision", effect = NULL,
      inputs = list(r = .inp("Anticipated correlation", "num", 0.5), d = .inp("Precision (half-width of the interval)", "prop", 0.1), conf = conf)),
    ss_two_correlations = list(label = "Compare two independent correlations", approach = "power", effect = "r2",
      inputs = list(r1 = .inp("Correlation in group 1", "num", 0.5), r2 = .inp("Correlation in group 2", "num", 0.3),
                    alpha = alpha, power = power, sides = sides, ratio = .inp("Allocation ratio n2/n1", "num", 1))),
    ss_linear_regression = list(label = "Multiple linear regression (R-squared, F test)", approach = "power", effect = "f2",
      inputs = list(f2 = .inp("Effect size f2 (0.02 small, 0.15 medium, 0.35 large)", "num", 0.15),
                    predictors = .inp("Predictors in the model", "int", 3), tested = .inp("Predictors tested", "int", 3),
                    alpha = alpha, power = power),
      n_label = "Total sample size"),
    ss_logistic = list(label = "Logistic regression (one predictor)", approach = "power", effect = "or",
      inputs = list(or = .inp("Odds ratio (per SD, or exposed vs unexposed)", "num", 1.5),
                    p0 = .inp("Event probability (at the mean, or in the unexposed)", "prop", 0.2),
                    predictor = .inp("Predictor", "choice", "continuous", c("continuous", "binary")),
                    prop_exposed = .inp("Proportion exposed (binary predictor)", "prop", 0.5),
                    r2_other = .inp("R-squared of the predictor on other covariates", "prop0", 0),
                    alpha = alpha, power = power, sides = sides),
      n_label = "Total sample size"),
    ss_anova = list(label = "Compare three or more means (one-way ANOVA / ANCOVA)", approach = "power", effect = "f",
      inputs = list(f = .inp("Effect size f (0.10 small, 0.25 medium, 0.40 large)", "num", 0.25), k = .inp("Number of groups", "int", 3),
                    covariates = .inp("Covariates (ANCOVA; 0 = none)", "int", 0), alpha = alpha, power = power),
      n_label = "Size of each group"),
    ss_anova_rm = list(label = "Repeated-measures ANOVA (within, between, interaction)", approach = "power", effect = "f",
      inputs = list(f = .inp("Effect size f", "num", 0.25), groups = .inp("Number of groups", "int", 1),
                    measures = .inp("Measurements per person", "int", 3), rho = .inp("Correlation between measurements", "prop", 0.5),
                    epsilon = .inp("Nonsphericity correction (1 = sphericity)", "num", 1),
                    effect = .inp("Effect tested", "choice", "within", c("within", "between", "interaction")),
                    alpha = alpha, power = power),
      n_label = "Size of each group"),
    ss_poisson = list(label = "Poisson regression (count outcome, rate ratio)", approach = "power", effect = NULL,
      inputs = list(rr = .inp("Rate ratio (exposed vs unexposed, or per SD)", "num", 1.5),
                    rate0 = .inp("Event rate per unit time (unexposed, or at the mean)", "num", 0.5),
                    exposure = .inp("Mean follow-up time per participant", "num", 1),
                    predictor = .inp("Predictor", "choice", "binary", c("binary", "continuous")),
                    prop_exposed = .inp("Proportion exposed (binary predictor)", "prop", 0.5),
                    dispersion = .inp("Overdispersion (1 = Poisson)", "num", 1),
                    alpha = alpha, power = power, sides = sides),
      n_label = "Total sample size"),
    ss_cox = list(label = "Cox regression (time to event, hazard ratio)", approach = "power", effect = NULL,
      inputs = list(hr = .inp("Hazard ratio (exposed vs unexposed, or per SD)", "num", 1.5),
                    p_event = .inp("Probability of the event during the study", "prop", 0.3),
                    predictor = .inp("Predictor", "choice", "binary", c("binary", "continuous")),
                    prop_exposed = .inp("Proportion exposed (binary predictor)", "prop", 0.5),
                    r2_other = .inp("R-squared of the predictor on other covariates", "prop0", 0),
                    alpha = alpha, power = power, sides = sides),
      n_label = "Total sample size"),
    ss_ordinal = list(label = "Ordinal outcome, two groups (proportional odds)", approach = "power", effect = NULL,
      inputs = list(p_control = .inp("Control proportions per category, comma-separated (sum to 1)", "numvec", c(0.2, 0.3, 0.3, 0.2)),
                    or = .inp("Common odds ratio", "num", 2), alpha = alpha, power = power, sides = sides,
                    ratio = .inp("Allocation ratio (intervention : control)", "num", 1))),
    ss_prediction = list(label = "Develop a clinical prediction model (binary outcome)", approach = "precision", effect = NULL,
      inputs = list(parameters = .inp("Candidate predictor parameters", "int", 10),
                    prevalence = .inp("Outcome prevalence", "prop", 0.2),
                    r2_cs = .inp("Anticipated Cox-Snell R-squared (blank = conservative default)", "numnull", NULL),
                    shrinkage = .inp("Target shrinkage factor", "prop", 0.9),
                    optimism = .inp("Acceptable optimism in R-squared", "prop", 0.05),
                    margin = .inp("Margin of error for the outcome proportion", "prop", 0.05)),
      n_label = "Total sample size"),
    ss_single_arm = list(label = "Single-arm phase II trial, one stage (A'Hern)", approach = "power", effect = NULL,
      inputs = list(p0 = .inp("Response rate of no interest", "prop", 0.1), p1 = .inp("Response rate of interest", "prop", 0.3),
                    alpha = .inp("Significance level (one-sided)", "prop", 0.05), power = power),
      n_label = "Patients"),
    ss_simon = list(label = "Single-arm phase II trial, two stages (Simon)", approach = "power", effect = NULL,
      inputs = list(p0 = .inp("Response rate of no interest", "prop", 0.1), p1 = .inp("Response rate of interest", "prop", 0.3),
                    alpha = .inp("Significance level (one-sided)", "prop", 0.05), power = power,
                    design = .inp("Design", "choice", "optimal", c("optimal", "minimax"))),
      n_label = "Patients"),
    ss_icc = list(label = "Reliability: test an intraclass correlation", approach = "power", effect = NULL,
      inputs = list(rho = .inp("Anticipated ICC", "prop", 0.8), rho0 = .inp("Lowest acceptable ICC (null hypothesis)", "prop", 0.6),
                    raters = .inp("Ratings per subject", "int", 2), alpha = alpha, power = power,
                    sides = .inp("One- or two-sided test", "choice", 1, c(1, 2))),
      n_label = "Subjects"),
    ss_icc_precision = list(label = "Reliability: estimate an intraclass correlation", approach = "precision", effect = NULL,
      inputs = list(rho = .inp("Anticipated ICC", "prop", 0.7), d = .inp("Precision (half-width of the interval)", "prop", 0.1),
                    raters = .inp("Ratings per subject", "int", 2), conf = conf),
      n_label = "Subjects"),
    ss_agreement = list(label = "Method comparison: Bland-Altman limits of agreement", approach = "precision", effect = NULL,
      inputs = list(sd_diff = .inp("SD of the differences between methods", "num", 5),
                    d = .inp("Half-width of the interval for each limit of agreement", "num", 2), conf = conf),
      n_label = "Subjects")
  )
}

# Menu groups for the app and ss_designs().
.design_group <- function(fun) {
  g <- c(ss_prevalence = "Surveys and estimation", ss_two_props_precision = "Surveys and estimation",
         ss_mean_precision = "Surveys and estimation", ss_two_means_precision = "Surveys and estimation",
         ss_rate_precision = "Surveys and estimation", ss_correlation_precision = "Surveys and estimation",
         ss_lqas = "Surveys and estimation", ss_lqas_rule = "Surveys and estimation",
         ss_prevalence_test = "Tests and group comparisons", ss_two_props = "Tests and group comparisons",
         ss_mean_test = "Tests and group comparisons", ss_two_means = "Tests and group comparisons",
         ss_paired_means = "Tests and group comparisons", ss_rate_test = "Tests and group comparisons",
         ss_two_rates = "Tests and group comparisons", ss_survival = "Tests and group comparisons",
         ss_mcnemar = "Tests and group comparisons", ss_wilcoxon = "Tests and group comparisons",
         ss_chisq = "Tests and group comparisons",
         ss_casecontrol = "Case-control and cohort studies", ss_casecontrol_precision = "Case-control and cohort studies",
         ss_matched_casecontrol = "Case-control and cohort studies", ss_cohort = "Case-control and cohort studies",
         ss_cohort_precision = "Case-control and cohort studies",
         ss_rct_binary = "Randomised trials", ss_rct_continuous = "Randomised trials", ss_rct_survival = "Randomised trials",
         ss_crossover = "Randomised trials", ss_repeated_measures = "Randomised trials", ss_stepped_wedge = "Randomised trials",
         ss_diagnostic = "Diagnostic accuracy and agreement", ss_auc = "Diagnostic accuracy and agreement",
         ss_kappa = "Diagnostic accuracy and agreement",
         ss_correlation = "Correlation, regression and ANOVA", ss_two_correlations = "Correlation, regression and ANOVA",
         ss_linear_regression = "Correlation, regression and ANOVA", ss_logistic = "Correlation, regression and ANOVA",
         ss_anova = "Correlation, regression and ANOVA", ss_anova_rm = "Correlation, regression and ANOVA",
         ss_poisson = "Correlation, regression and ANOVA", ss_cox = "Correlation, regression and ANOVA",
         ss_prediction = "Correlation, regression and ANOVA", ss_ordinal = "Tests and group comparisons",
         ss_single_arm = "Randomised trials", ss_simon = "Randomised trials",
         ss_icc = "Diagnostic accuracy and agreement", ss_icc_precision = "Diagnostic accuracy and agreement",
         ss_agreement = "Diagnostic accuracy and agreement")
  unname(ifelse(fun %in% names(g), g[fun], "Other designs"))
}

.group_order <- c("Surveys and estimation", "Tests and group comparisons", "Case-control and cohort studies",
                  "Randomised trials", "Diagnostic accuracy and agreement", "Correlation, regression and ANOVA", "Other designs")

.norm_word <- function(x, map) {
  if (is.null(x)) return(NULL)
  x <- tolower(gsub("[^a-z0-9]", "", tolower(x)))
  for (k in names(map)) if (any(startsWith(x, map[[k]])) || x %in% map[[k]]) return(k)
  x
}

#' Which sample size function do I need?
#'
#' A transparent decision tree: describe the study in plain words and get
#' the function, the approach (precision or power), the formula variant,
#' the inputs you still need, a template call, and a one-line reason for
#' each choice.
#'
#' @param design `"cross-sectional"` (or `"survey"`), `"case-control"`,
#'   `"matched case-control"`, `"cohort"`, `"trial"`, `"crossover"`,
#'   `"stepped wedge"`, `"diagnostic"` (sensitivity and specificity),
#'   `"roc"`, `"agreement"` (kappa), `"regression"`, `"correlation"` or
#'   `"lqas"`.
#' @param outcome `"proportion"` (binary), `"mean"` (continuous), `"rate"`
#'   (incidence), `"time-to-event"` or `"correlation"`.
#' @param aim `"estimate"` (precision), `"compare"` or `"test"` (power),
#'   `"noninferiority"`, `"equivalence"` or `"superiority_margin"` (better by
#'   more than a margin, also called clinical superiority).
#' @param groups Number of groups: 1, 2, or 3 or more.
#' @param paired Paired or before-after measurements?
#' @param clustered Are people sampled or randomised in clusters?
#' @param fixed_n Is the sample size already fixed (e.g. existing records)?
#' @param repeated Is each person measured several times?
#' @param nonparametric Will a rank test be used because the data are not
#'   normal?
#' @return An object of class `ss_recommendation`.
#' @examples
#' ss_which(design = "case-control")
#' ss_which(design = "trial", outcome = "mean", aim = "noninferiority")
#' ss_which(design = "survey", outcome = "proportion", clustered = TRUE)
#' ss_which(outcome = "proportion", groups = 2, fixed_n = TRUE)
#' ss_which(design = "diagnostic")
#' ss_which(outcome = "mean", groups = 4)
#' ss_which(design = "trial", outcome = "mean", repeated = TRUE)
#' @export
ss_which <- function(design = NULL, outcome = NULL, aim = NULL, groups = NULL,
                     paired = FALSE, clustered = FALSE, fixed_n = FALSE,
                     repeated = FALSE, nonparametric = FALSE) {
  design <- .norm_word(design, list(crossover = c("crossover"), crosssectional = c("cross", "survey", "prevalence"),
                                    matchedcasecontrol = c("matched", "individuallymatched"), casecontrol = c("casecontrol", "case"),
                                    cohort = c("cohort", "followup", "longitudinal"), steppedwedge = c("stepped", "wedge", "sw"),
                                    trial = c("trial", "rct", "random", "experiment"),
                                    diagnostic = c("diagnos", "accura", "screen", "sensitiv", "specific"), roc = c("roc", "auc", "areaunder"),
                                    reliability = c("reliab", "icc", "intraclass", "testretest", "repeatab"),
                                    agreement = c("agree", "kappa", "rater", "interrater", "interobserver", "bland", "methodcompar"),
                                    prediction = c("predict", "prognos", "riskmodel", "clinicalpred", "riley"),
                                    phase2 = c("phase2", "phaseii", "singlearm", "onearm", "simon", "ahern"),
                                    regression = c("regress", "model", "multivar"), correlation = c("correl"),
                                    lqas = c("lqas", "lot")))
  outcome <- .norm_word(outcome, list(proportion = c("prop", "binary", "binom", "dichot", "yesno", "prevalence", "risk", "oddsratio", "relativerisk"),
                                      mean = c("mean", "contin", "numeric", "score", "measure"), rate = c("rate", "incid", "count", "poisson"),
                                      survival = c("time", "surv", "hazard", "event"), correlation = c("correl"),
                                      ordinal = c("ordin", "ordered", "likert", "categ")))
  if (identical(outcome, "correlation") && is.null(design)) design <- "correlation"
  if (!is.null(groups)) groups <- .as_pos(groups, "groups")
  aim <- .norm_word(aim, list(superiority_margin = c("superioritymargin", "superioritybyamargin", "superioritybymargin", "clinicalsuperior", "clinicallysuperior", "supmargin"),
                              estimate = c("estim", "precis", "describe", "ci"), compare = c("compar", "test", "differ", "superior", "detect"),
                              noninferiority = c("noninf", "ni"), equivalence = c("equiv"),
                              twostage = c("twostage", "2stage", "simon"), onestage = c("onestage", "1stage", "single", "ahern")))
  reasons <- character()
  why <- function(...) reasons <<- c(reasons, paste0(...))
  if (identical(design, "casecontrol") && is.null(outcome)) outcome <- "proportion"
  one_group <- c("diagnostic", "roc", "agreement", "regression", "correlation", "reliability", "prediction", "phase2")
  if (is.null(groups)) groups <- if (identical(design, "crosssectional") && !identical(aim, "compare")) 1 else if (is.null(design) && identical(aim, "estimate")) 1
                                 else if (!is.null(design) && design %in% one_group) 1 else 2
  if (is.null(aim) && !is.null(design) && design %in% c("diagnostic", "roc", "agreement", "regression", "correlation", "crossover", "steppedwedge",
                                                         "matchedcasecontrol", "reliability", "prediction", "phase2")) {
    aim <- if (design %in% c("diagnostic", "prediction")) "estimate" else if (identical(design, "phase2")) "onestage" else "compare"
  }
  if (is.null(aim)) {
    aim <- if (identical(design, "crosssectional") && groups == 1) "estimate" else "compare"
    why("No aim given: assumed '", aim, "' (", if (aim == "estimate") "a survey usually estimates a quantity with a given precision" else "comparing groups calls for a power-based calculation", ").")
  }
  fun <- NULL
  extra <- character()
  special <- c("diagnostic", "roc", "agreement", "crossover", "steppedwedge", "matchedcasecontrol", "regression", "correlation")
  if (identical(design, "diagnostic")) {
    fun <- "ss_diagnostic"
    why("Diagnostic accuracy: sensitivity is estimated among people with the condition and specificity among those without, so the prevalence sets how many to recruit.")
    if (aim != "estimate") why("To test against a minimum acceptable value, add `sens0` (and/or `spec0`).")
  } else if (identical(design, "roc")) {
    fun <- "ss_auc"
    why("Area under the ROC curve: discrimination of a continuous test or score (Hanley and McNeil standard error).")
  } else if (identical(design, "agreement") && !identical(outcome, "mean")) {
    fun <- "ss_kappa"
    why("Agreement between two raters on a yes/no rating: Cohen's kappa against a minimum acceptable value.")
  } else if (identical(design, "crossover")) {
    fun <- "ss_crossover"
    why("Crossover trial: each person receives both treatments, so the within-person SD drives the sample size.")
    if (aim %in% c("noninferiority", "equivalence", "superiority_margin")) why("Hypothesis = '", aim, "': give a margin.")
  } else if (identical(design, "steppedwedge")) {
    fun <- "ss_stepped_wedge"
    why("Stepped-wedge trial: clusters switch to the intervention in steps; the design is solved for clusters per step (Hussey and Hughes).")
  } else if (identical(design, "matchedcasecontrol") || (identical(design, "casecontrol") && paired)) {
    fun <- "ss_matched_casecontrol"
    why("Matched case-control study: analysed with conditional logistic regression; the correlation of exposure within matched sets matters (Dupont).")
  } else if (identical(design, "prediction")) {
    fun <- "ss_prediction"
    why("Developing a prediction model: the minimum sample size meets the three criteria of Riley et al. (overfitting, optimism and precision of the overall risk).")
  } else if (identical(design, "phase2")) {
    fun <- if (identical(aim, "twostage")) "ss_simon" else "ss_single_arm"
    why(if (fun == "ss_simon") "Single-arm phase II trial with an interim look: Simon's two-stage design, which can stop early for futility."
        else "Single-arm phase II trial in one stage: exact binomial design (A'Hern).")
  } else if (identical(design, "reliability")) {
    fun <- if (aim == "estimate") "ss_icc_precision" else "ss_icc"
    why("Reliability of a measurement: intraclass correlation, ", if (fun == "ss_icc") "tested against a lowest acceptable value (Walter et al.)." else "estimated with a given precision (Bonett).")
  } else if (identical(design, "agreement") && identical(outcome, "mean")) {
    fun <- "ss_agreement"
    why("Agreement between two methods of measurement: Bland-Altman limits of agreement.")
  } else if (identical(design, "regression")) {
    fun <- switch(outcome %||% "mean", proportion = "ss_logistic", rate = "ss_poisson", survival = "ss_cox", "ss_linear_regression")
    why(switch(fun, ss_logistic = "Binary outcome with a predictor: logistic regression (Hsieh et al.).",
               ss_poisson = "Count outcome with a predictor: Poisson regression (Signorini).",
               ss_cox = "Time-to-event outcome with a predictor: Cox regression (Hsieh and Lavori).",
               "Continuous outcome with several predictors: F test on R-squared (as in G*Power)."))
  } else if (identical(design, "correlation")) {
    fun <- if (aim == "estimate") "ss_correlation_precision" else if (groups >= 2) "ss_two_correlations" else "ss_correlation"
    why("Correlation between two measurements: Fisher's z transformation.")
  } else if (identical(design, "lqas")) {
    fun <- if (aim == "estimate") "ss_lqas" else "ss_lqas_rule"
    why("Lot quality assurance sampling: ", if (fun == "ss_lqas") "accept a prevalence as not exceeding a threshold." else "a decision rule to accept or reject each lot.")
  } else if (identical(design, "trial")) {
    if (is.null(outcome)) stop("For a trial, say whether the outcome is a proportion, a mean or time to event.", call. = FALSE)
    fun <- switch(outcome, proportion = "ss_rct_binary", mean = "ss_rct_continuous", survival = "ss_rct_survival",
                  rate = "ss_two_rates", correlation = "ss_two_correlations", ordinal = "ss_ordinal")
    why("Randomised trial with a ", if (outcome == "survival") "time-to-event" else if (outcome == "mean") "continuous" else outcome, " outcome.")
    if (fun == "ss_rct_continuous" && repeated) {
      fun <- "ss_repeated_measures"
      why("Repeated measurements: averaging several follow-up measurements and adjusting for baseline (ANCOVA) reduces the sample size (Frison and Pocock).")
    }
    if (fun == "ss_rct_continuous" && !is.null(groups) && groups >= 3) {
      fun <- "ss_anova"
      why("Three or more arms: one-way ANOVA (F test) on the means.")
    }
    if (aim %in% c("noninferiority", "equivalence", "superiority_margin")) {
      why("Hypothesis = '", aim, "': you need a margin and its justification; alpha defaults to ", if (aim == "equivalence") "0.05 per one-sided test (TOST)" else "0.025 one-sided", ".")
      if (fun == "ss_rct_survival" && aim == "equivalence") stop("Equivalence on a hazard ratio is not covered; use non-inferiority or a binary endpoint at a fixed time.", call. = FALSE)
      if (fun == "ss_rct_survival" && aim == "superiority_margin") stop("Superiority by a margin on a hazard ratio is not covered; use a binary or continuous endpoint.", call. = FALSE)
      if (aim == "superiority_margin" && !fun %in% c("ss_rct_binary", "ss_rct_continuous")) stop("Superiority by a margin is covered for binary and continuous outcomes in a parallel-group or crossover trial.", call. = FALSE)
    }
    if (clustered) {
      extra <- c(extra, "Then pass the result to ss_rct_cluster(x, cluster_size = , icc = ) for cluster randomisation.")
      why("Clusters are randomised: the individual sample size is inflated by the design effect 1 + (m - 1) ICC.")
    }
  } else if (identical(design, "casecontrol")) {
    fun <- if (aim == "estimate") "ss_casecontrol_precision" else "ss_casecontrol"
    why("Case-control study: sampling on outcome, so the effect is an odds ratio and the key input is exposure among controls.")
  } else if (identical(design, "cohort") && identical(outcome, "rate")) {
    fun <- "ss_two_rates"
    why("Cohort comparing incidence rates; give `duration` if follow-up stops at a fixed time.")
  } else if (identical(design, "cohort") && identical(outcome, "survival")) {
    fun <- "ss_survival"
    why("Cohort comparing time to event: events from the log-rank test, converted with the event probability.")
  } else if (identical(design, "cohort")) {
    fun <- if (aim == "estimate") "ss_cohort_precision" else "ss_cohort"
    why("Cohort study with a binary outcome: the effect is a relative risk and the key input is the risk among the unexposed.")
  } else {
    if (is.null(outcome)) outcome <- "proportion"
    if (outcome == "survival") {
      fun <- "ss_survival"
    } else if (outcome == "ordinal") {
      fun <- "ss_ordinal"
    } else if (outcome == "rate") {
      fun <- if (groups == 1) (if (aim == "estimate") "ss_rate_precision" else "ss_rate_test") else "ss_two_rates"
    } else if (outcome == "mean") {
      fun <- if (repeated) "ss_anova_rm" else if (groups >= 3) "ss_anova" else if (paired && nonparametric) "ss_wilcoxon"
             else if (paired) "ss_paired_means" else if (groups == 1) (if (aim == "estimate") "ss_mean_precision" else "ss_mean_test")
             else if (aim == "estimate") "ss_two_means_precision" else if (nonparametric) "ss_wilcoxon" else "ss_two_means"
    } else {
      fun <- if (paired) "ss_mcnemar" else if (groups >= 3) "ss_chisq" else if (groups == 1) (if (aim == "estimate") "ss_prevalence" else "ss_prevalence_test")
             else (if (aim == "estimate") "ss_two_props_precision" else "ss_two_props")
    }
    why(if (groups == 1) "One group" else if (groups == 2) "Two groups" else paste(groups, "groups"), ", ", if (outcome == "mean") "continuous" else outcome, " outcome, aim: ", aim, ".")
    if (fun == "ss_anova") why("Three or more groups: one-way ANOVA (F test, as in G*Power); give Cohen's f or the group means and SD.")
    if (fun == "ss_chisq") why("Three or more groups with a yes/no outcome: chi-square test on the contingency table; compute w with es_w().")
    if (fun == "ss_anova_rm") why("Repeated measurements on each person: repeated-measures ANOVA (within, between or interaction effect).")
    if (fun == "ss_wilcoxon") why("Rank test (Wilcoxon-Mann-Whitney or signed-rank): the t-test size divided by the asymptotic relative efficiency.")
    if (fun == "ss_mcnemar") why("Paired yes/no outcomes: McNemar's test on the discordant pairs.")
    if (paired && fun == "ss_paired_means") why("Paired measurements: the analysis uses within-pair differences.")
    if (clustered && fun == "ss_prevalence") why("Cluster sampling: set `deff` (or use ss_adjust(icc = , cluster_size = )).")
    else if (clustered) extra <- c(extra, "Inflate for clustering with ss_adjust(x, icc = , cluster_size = ).")
  }
  reg <- .registry()[[fun]]
  approach <- reg$approach %||% if (aim == "estimate") "precision" else "power"
  why("Approach: ", approach, "-based (", if (approach == "precision") "the confidence interval should have a given width" else "the test should detect the effect with a given power", ").")
  method_note <- switch(fun,
    ss_two_props = "Formula: pooled-variance (Fleiss); method = \"kelsey\" matches OpenEpi and Epi Info, \"arcsine\" suits proportions below 5%.",
    ss_casecontrol = "Formula: Fleiss (matches epiR); method = \"kelsey\" matches OpenEpi, \"who\" reproduces the WHO manual's Table 7.",
    ss_prevalence = "Formula: normal approximation (Cochran 1977); method = \"wilson\" or \"exact\" for small proportions.",
    ss_two_means = , ss_rct_continuous = , ss_mean_test = "Formula: t-test (matches power.t.test); method = \"z\" gives the normal approximation.",
    ss_survival = , ss_rct_survival = "Formula: Schoenfeld events; method = \"freedman\" as an alternative.",
    NULL)
  if (!is.null(method_note)) why(method_note)
  inputs <- reg$inputs
  if (aim %in% c("noninferiority", "equivalence", "superiority_margin") && "hypothesis" %in% names(inputs)) inputs[["hypothesis"]]$default <- aim
  if (fun == "ss_anova" && groups >= 3) inputs$k$default <- groups
  if (fun == "ss_chisq" && groups >= 3) inputs$df$default <- groups - 1
  if (fun == "ss_anova_rm" && groups >= 2) {
    inputs$groups$default <- groups
    inputs$effect$default <- "interaction"
    why("With several groups the usual question is whether the change over time differs between groups: the interaction effect.")
  }
  if (fun == "ss_wilcoxon" && paired) inputs <- c(inputs, list(paired = .inp("Paired data (signed-rank test)", "choice", TRUE, c(TRUE, FALSE))))
  inputs_call <- inputs[!vapply(inputs, function(i) identical(i$default, "auto"), logical(1))]
  call_args <- vapply(names(inputs_call), function(nm) {
    d <- inputs_call[[nm]]$default
    paste0(nm, " = ", if (is.null(d)) "NULL" else if (is.character(d)) paste0("\"", d, "\"")
                      else if (length(d) > 1) paste0("c(", paste(format(d), collapse = ", "), ")") else format(d))
  }, character(1))
  if (fixed_n && approach == "power") {
    call_args <- c(call_args[names(call_args) != "power"], "n = <your n>", "power = NULL")
    why("Sample size fixed: solve for power with power = NULL, or for the smallest detectable effect by leaving `", reg$effect %||% "the effect", "` as NULL.")
  } else if (fixed_n) {
    prec <- intersect(c("d", "rel"), names(call_args))
    call_args <- c(call_args[!names(call_args) %in% prec], "n = <your n>")
    why("Sample size fixed: give n to get the precision it achieves.")
  }
  structure(list(fun = fun, label = reg$label, approach = approach, reasons = reasons,
                 inputs = inputs, call = paste0(fun, "(", paste(call_args, collapse = ", "), ")"),
                 next_steps = extra), class = "ss_recommendation")
}

#' @export
print.ss_recommendation <- function(x, ...) {
  cat(.rule(paste("Use", x$fun)), "\n")
  cat("  ", x$label, "\n\n", sep = "")
  cat("  Why\n")
  for (r in x$reasons) cat(strwrap(r, width = 72, initial = "    - ", prefix = "      "), sep = "\n")
  cat("\n  Inputs you need\n")
  for (nm in names(x$inputs)) cat("    ", formatC(nm, width = -12), x$inputs[[nm]]$label, "\n", sep = "")
  cat("\n  Template (edit the values)\n    ", x$call, "\n", sep = "")
  if (length(x$next_steps)) for (s in x$next_steps) cat("    ", s, "\n", sep = "")
  invisible(x)
}

.ask_default <- function(prompt, choices = NULL, default = NULL) {
  if (!is.null(choices)) {
    i <- utils::menu(choices, title = prompt)
    if (i == 0) stop("Wizard cancelled.", call. = FALSE)
    return(choices[i])
  }
  ans <- readline(paste0(prompt, if (!is.null(default)) paste0(" [", format(default), "]"), ": "))
  if (!nzchar(ans)) default else ans
}

#' Guided sample size calculation in the console
#'
#' Asks about the study, recommends a design with [ss_which()], asks for
#' each input (press Enter to accept the default), then prints the result,
#' the methods paragraph and the R code it ran.
#'
#' @param ask Function used to ask questions; the default uses
#'   [utils::menu()] and [readline()]. Supply your own for testing.
#' @return The `ss` object, invisibly.
#' @examples
#' if (interactive()) ss_wizard()
#' @export
ss_wizard <- function(ask = NULL) {
  if (is.null(ask)) {
    if (!interactive()) stop("ss_wizard() needs an interactive session; see ss_which() instead.", call. = FALSE)
    ask <- .ask_default
  }
  design <- ask("What kind of study is it?", c("Survey / cross-sectional", "Case-control", "Cohort", "Randomised trial", "Lot quality assurance (LQAS)"))
  design_key <- c("Survey / cross-sectional" = "survey", "Case-control" = "case-control", "Cohort" = "cohort",
                  "Randomised trial" = "trial", "Lot quality assurance (LQAS)" = "lqas")[[design]]
  outcome <- if (design_key %in% c("case-control", "lqas")) "proportion" else
    c("Yes/no (proportion)" = "proportion", "Measurement (mean)" = "mean", "Incidence rate" = "rate", "Time to event" = "survival")[[ask("What is the main outcome?", c("Yes/no (proportion)", "Measurement (mean)", "Incidence rate", "Time to event"))]]
  trial_aims <- c("Show a difference (superiority)" = "compare", "Show it is not worse (non-inferiority)" = "noninferiority",
                  "Show they are equivalent" = "equivalence", "Show it is better by more than a margin (superiority by a margin)" = "superiority_margin")
  aim <- if (design_key == "trial") trial_aims[[ask("What should the trial show?", names(trial_aims))]]
    else c("Estimate it with a given precision" = "estimate", "Test or compare" = "compare")[[ask("What is the aim?", c("Estimate it with a given precision", "Test or compare"))]]
  groups <- if (design_key %in% c("survey") && aim == "compare") as.numeric(ask("How many groups?", c("1", "2"))) else NULL
  clustered <- design_key %in% c("survey", "trial") && ask("Are people sampled or randomised in clusters?", c("No", "Yes")) == "Yes"
  fixed <- ask("Is the sample size already fixed?", c("No, calculate it", "Yes, show what it can achieve")) != "No, calculate it"
  rec <- ss_which(design = design_key, outcome = outcome, aim = aim, groups = groups, clustered = clustered, fixed_n = fixed)
  print(rec)
  args <- list()
  for (nm in names(rec$inputs)) {
    inp <- rec$inputs[[nm]]
    if (fixed && nm == "power" && rec$approach == "power") next
    if (fixed && nm %in% c("d", "rel")) next
    if (identical(inp$type, "choice")) {
      v <- ask(inp$label, as.character(inp$choices))
      if (identical(v, "auto")) next
      args[[nm]] <- if (suppressWarnings(!is.na(as.numeric(v)))) as.numeric(v) else v
    } else {
      v <- ask(inp$label, NULL, inp$default)
      if (is.null(v) || identical(v, "") || identical(toupper(v), "NULL")) next
      args[[nm]] <- if (is.character(v)) { if (grepl("%$", v)) v else suppressWarnings(as.numeric(v)) } else v
    }
  }
  if ("hypothesis" %in% names(args) && args$hypothesis == "superiority") args$margin <- NULL
  if (fixed) {
    args$n <- as.numeric(ask("Sample size (first group, or control arm)", NULL, 100))
    if (rec$approach == "power") args["power"] <- list(NULL)
  }
  f <- get(rec$fun, envir = asNamespace("SampleSizeCalcR"))
  x <- do.call(f, args[names(args) %in% names(formals(f))])
  if (clustered && rec$fun %in% c("ss_rct_binary", "ss_rct_continuous") && x$solved_for == "n") {
    m <- as.numeric(ask("Mean cluster size", NULL, 20))
    icc <- as.numeric(ask("Intracluster correlation (ICC)", NULL, 0.02))
    x <- ss_rct_cluster(x, cluster_size = m, icc = icc)
  }
  cat("\n")
  print(x)
  outcome_name <- ask("Name of the outcome for the methods paragraph (Enter to skip)", NULL, "")
  cat("\nMethods paragraph\n\n")
  print(ss_write(x, outcome = if (nzchar(outcome_name %||% "")) outcome_name else NULL))
  cat("\nR code\n\n")
  print(ss_code(x))
  invisible(x)
}
