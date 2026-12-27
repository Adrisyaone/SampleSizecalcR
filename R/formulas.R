# Formulas ---------------------------------------------------------------------
#
# One entry per formula variant: a title, the display equations in LaTeX, a key
# to the symbols (LaTeX between $...$ is inline maths) and the reference keys of
# the original source. The app's Formula panel, the help pages (via
# .rd_formula()), ss_formula() and FORMULAS.md / the formulas vignette are all
# built from this one table, so they cannot disagree.

# Symbols used by most formulas
.fx_z <- c(r"($z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test)",
           r"($z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$)")
.fx_zc <- r"($z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%))"
.fx_k <- r"($k$: allocation ratio, the second group has $k$ times as many participants as the first)"

.fx <- function(title, tex, where = character(), refs = character()) {
  list(title = title, tex = tex, where = where, refs = refs)
}

.formula_db <- function() {
  tp_where <- c(r"($p_A, p_B$: proportions in the two groups; $q = 1 - p$)", .fx_k, .fx_z,
                r"($n_A$: size of the first group; $n_B = k\,n_A$)")
  list(
  # Surveys and estimation ------------------------------------------------------
  prevalence_wald = .fx("Single proportion: normal approximation",
    r"(n_0 = \frac{z^2\, p\,(1-p)}{d^2})",
    c(r"($p$: expected proportion (prevalence))", r"($d$: absolute precision (half-width of the confidence interval); for relative precision $\varepsilon$, $d = \varepsilon p$)", .fx_zc),
    "cochran1977"),
  prevalence_wilson = .fx("Single proportion: Wilson score interval",
    r"(\text{smallest } n \text{ with } \frac{z}{1 + z^2/n}\sqrt{\frac{p(1-p)}{n} + \frac{z^2}{4n^2}} \le d)",
    c(r"($p$: expected proportion)", r"($d$: required half-width of the interval)", .fx_zc),
    "wilson1927"),
  prevalence_exact = .fx("Single proportion: exact (Clopper-Pearson) interval",
    c(r"(p_L = B\!\left(\tfrac{\alpha}{2};\; x,\; n - x + 1\right), \qquad p_U = B\!\left(1 - \tfrac{\alpha}{2};\; x + 1,\; n - x\right))",
      r"(\text{smallest } n \text{ with } \tfrac{1}{2}(p_U - p_L) \le d \text{ at } x = np)"),
    c(r"($B(\cdot;\,a,b)$: quantile of the beta distribution)", r"($p$: expected proportion; $d$: required half-width)"),
    "clopper1934"),
  yamane = .fx("Yamane's simplified formula",
    r"(n = \frac{N}{1 + N e^2})",
    c(r"($N$: population size)", r"($e$: margin of error (assumes $p = 0.5$ and 95% confidence))"),
    "yamane1967"),
  two_props_precision = .fx("Difference between two proportions: precision",
    r"(n_A = \frac{z^2\left(p_A q_A + p_B q_B / k\right)}{d^2})",
    c(r"($p_A, p_B$: expected proportions; $q = 1 - p$)", r"($d$: half-width of the interval for $p_A - p_B$)", .fx_k, .fx_zc),
    "fleiss2003"),
  mean_precision = .fx("Single mean: precision",
    c(r"(n = \frac{z^2 \sigma^2}{d^2})", r"(\text{t version: smallest } n \text{ with } t_{1-\alpha/2,\,n-1}\, \sigma / \sqrt{n} \le d)"),
    c(r"($\sigma$: standard deviation)", r"($d$: half-width of the interval)", .fx_zc),
    "cochran1977"),
  two_means_precision = .fx("Difference between two means: precision",
    r"(n_A = \frac{z^2\left(\sigma_A^2 + \sigma_B^2 / k\right)}{d^2})",
    c(r"($\sigma_A, \sigma_B$: standard deviations)", r"($d$: half-width of the interval for the difference)", .fx_k, .fx_zc),
    "julious2004"),
  rate_precision = .fx("Incidence rate: relative precision",
    r"(E = \left(\frac{z}{\varepsilon}\right)^2)",
    c(r"($E$: number of events needed (also the number of subjects when each is followed to the event))", r"($\varepsilon$: relative precision of the rate)", .fx_zc),
    "lemeshow1990"),
  correlation_precision = .fx("Correlation: precision",
    c(r"(\text{CI} = \tanh\!\left(\operatorname{atanh}(r) \pm \frac{z}{\sqrt{n - 3}}\right))",
      r"(\text{smallest } n \text{ with interval width} \le 2d)"),
    c(r"($r$: expected correlation)", r"($d$: required half-width)", .fx_zc),
    "fisher1921"),
  lqas = .fx("Lot quality assurance sampling: acceptance number",
    r"(\text{smallest } n \text{ with } \Pr\left(X \le d^{*} \mid n, p, N\right) \le 1 - \text{conf})",
    c(r"($X$: number of lot members with the characteristic in the sample (hypergeometric with lot size $N$, or binomial))",
      r"($d^{*}$: decision value; $p$: threshold proportion)"),
    "lemeshow1991"),
  lqas_rule = .fx("Lot quality assurance sampling: decision rule",
    c(r"(n = \frac{\left(z_{\alpha}\sqrt{p_0 q_0} + z_{\beta}\sqrt{p_a q_a}\right)^2}{(p_0 - p_a)^2})",
      r"(d^{*} = \left\lfloor n p_0 - z_{\alpha}\sqrt{n p_0 q_0} \right\rfloor)"),
    c(r"($p_0$: upper threshold; $p_a$: lower threshold; $q = 1 - p$)", .fx_z),
    "lemeshow1991"),
  # One-sample tests -------------------------------------------------------------
  prop_test1 = .fx("Test of one proportion: normal approximation",
    r"(n = \frac{\left(z_{\alpha}\sqrt{p_0 q_0} + z_{\beta}\sqrt{p_a q_a}\right)^2}{(p_a - p_0)^2})",
    c(r"($p_0$: proportion under the null hypothesis; $p_a$: anticipated proportion; $q = 1 - p$)", .fx_z),
    "lachin1981"),
  prop_test1_exact = .fx("Test of one proportion: exact binomial",
    r"(\text{smallest } n \text{ with } \Pr\left(X \ge c \mid n, p_a\right) \ge 1 - \beta, \quad c: \Pr(X \ge c \mid n, p_0) \le \alpha)",
    c(r"($X \sim \text{Binomial}(n, p)$; $p_0$: null proportion; $p_a$: anticipated proportion)"),
    "lachin1981"),
  mean_test = .fx("Test of one mean",
    c(r"(n = \left(\frac{(z_{\alpha} + z_{\beta})\,\sigma}{\mu_a - \mu_0}\right)^2)",
      r"(\text{t version: smallest } n \text{ whose noncentral } t_{n-1} \text{ power reaches } 1 - \beta)"),
    c(r"($\mu_0$: mean under the null hypothesis; $\mu_a$: anticipated mean; $\sigma$: standard deviation)", .fx_z),
    c("lachin1981", "chow2008")),
  rate_test_subjects = .fx("Test of one incidence rate: subjects followed to the event",
    r"(n = \frac{\left(z_{\alpha}\lambda_0 + z_{\beta}\lambda_a\right)^2}{(\lambda_a - \lambda_0)^2})",
    c(r"($\lambda_0$: rate under the null hypothesis; $\lambda_a$: anticipated rate (exponential survival))", .fx_z),
    "lemeshow1990"),
  rate_test_pt = .fx("Test of one incidence rate: person-time",
    r"(T = \frac{\left(z_{\alpha}\sqrt{\lambda_0} + z_{\beta}\sqrt{\lambda_a}\right)^2}{(\lambda_a - \lambda_0)^2})",
    c(r"($T$: person-time of follow-up; $\lambda_0, \lambda_a$: null and anticipated rates (Poisson))", .fx_z),
    "lemeshow1990"),
  # Two proportions (and the designs built on them) -------------------------------
  tp_fleiss = .fx("Two proportions: pooled-variance normal approximation",
    c(r"(n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2})",
      r"(\bar p = \frac{p_A + k\,p_B}{1 + k}, \qquad \bar q = 1 - \bar p)"),
    tp_where, "fleiss2003"),
  tp_fleiss_cc = .fx("Two proportions: with continuity correction",
    c(r"(n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2})",
      r"(n_A' = \frac{n_A}{4}\left(1 + \sqrt{1 + \frac{2(k + 1)}{n_A\, k\, |p_A - p_B|}}\right)^2)"),
    tp_where, c("fleiss1980", "fleiss2003")),
  tp_kelsey = .fx("Two proportions: pooled variance under both hypotheses",
    c(r"(n_A = \frac{(z_{\alpha} + z_{\beta})^2 \left(1 + \tfrac{1}{k}\right)\bar p \bar q}{(p_A - p_B)^2})", r"(\bar p = \frac{p_A + k\,p_B}{1 + k})"),
    tp_where, "kelsey1996"),
  tp_unpooled = .fx("Two proportions: unpooled variance",
    r"(n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(p_A q_A + p_B q_B / k\right)}{(p_A - p_B)^2})",
    tp_where, "fleiss2003"),
  tp_arcsine = .fx("Two proportions: arcsine transformation",
    c(r"(n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(1 + \tfrac{1}{k}\right)}{h^2}, \qquad h = 2\arcsin\sqrt{p_A} - 2\arcsin\sqrt{p_B})"),
    c(r"($h$: Cohen's effect size for two proportions)", tp_where), "cohen1988"),
  tp_who = .fx("Two proportions: null variance from the reference group (WHO manual variant)",
    r"(n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right) p_B q_B} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2})",
    tp_where, "lwanga1991"),
  casecontrol_p1 = .fx("Case-control study: exposure among cases from the odds ratio",
    r"(p_1 = \frac{OR \cdot p_0}{1 + p_0\,(OR - 1)})",
    c(r"($p_0$: proportion of controls exposed; $p_1$: proportion of cases exposed; $OR$: odds ratio to detect)",
      "The numbers of cases and controls then follow from the two-proportion formula below."),
    "schlesselman1982"),
  cohort_p1 = .fx("Cohort study: risk among the exposed from the relative risk",
    r"(p_1 = RR \cdot p_0)",
    c(r"($p_0$: risk among the unexposed; $RR$: relative risk to detect)", "The group sizes then follow from the two-proportion formula below."),
    "fleiss2003"),
  casecontrol_precision = .fx("Odds ratio with relative precision",
    r"(n = \frac{z^2\left[\dfrac{1}{p_1 q_1} + \dfrac{1}{k\,p_0 q_0}\right]}{\left[\ln(1 - \varepsilon)\right]^2})",
    c(r"($p_0$: exposure among controls; $p_1$: exposure among cases, from the odds ratio; $q = 1 - p$)",
      r"($\varepsilon$: relative precision of the odds ratio)", .fx_k, .fx_zc),
    "oneill1984"),
  cohort_precision = .fx("Relative risk with relative precision",
    r"(n = \frac{z^2\left[\dfrac{1 - p_1}{p_1} + \dfrac{1 - p_0}{k\,p_0}\right]}{\left[\ln(1 - \varepsilon)\right]^2})",
    c(r"($p_0, p_1$: risks among the unexposed and exposed)", r"($\varepsilon$: relative precision of the relative risk)", .fx_k, .fx_zc),
    "lemeshow1990"),
  ni_binary = .fx("Non-inferiority, two proportions",
    r"(n_C = \frac{(z_{1-\alpha} + z_{1-\beta})^2\left(p_C q_C + p_T q_T / k\right)}{(p_T - p_C + M)^2})",
    c(r"($p_C, p_T$: proportions with control and intervention (higher is better))", r"($M$: non-inferiority margin)", .fx_k),
    c("blackwelder1982", "chow2008")),
  eq_binary = .fx("Equivalence, two proportions (two one-sided tests)",
    c(r"(1 - \beta = \Phi\!\left(\frac{M - d}{\mathrm{SE}} - z_{1-\alpha}\right) + \Phi\!\left(\frac{M + d}{\mathrm{SE}} - z_{1-\alpha}\right) - 1)",
      r"(d = p_T - p_C, \qquad \mathrm{SE} = \sqrt{\frac{p_C q_C}{n_C} + \frac{p_T q_T}{k\,n_C}})"),
    c(r"($M$: equivalence margin; $\Phi$: standard normal distribution function)", .fx_k),
    c("blackwelder1982", "chow2008")),
  sm_binary = .fx("Superiority by a margin, two proportions",
    r"(n_C = \frac{(z_{1-\alpha} + z_{1-\beta})^2\left(p_C q_C + p_T q_T / k\right)}{(p_T - p_C - M)^2})",
    c(r"($p_C, p_T$: proportions with control and intervention (higher is better))", r"($M$: superiority margin; the test is $H_0: p_T - p_C \le M$, one-sided)", .fx_k),
    c("blackwelder1982", "chow2008")),
  # Rates -------------------------------------------------------------------------
  two_rates = .fx("Two incidence rates: subjects",
    c(r"(n_1 = \frac{\left[z_{\alpha}\sqrt{(1 + k)\,f(\bar\lambda)} + z_{\beta}\sqrt{k\,f(\lambda_1) + f(\lambda_2)}\right]^2}{k\,(\lambda_1 - \lambda_2)^2})",
      r"(f(\lambda) = \lambda^2 \text{ (open follow-up)}, \qquad f(\lambda) = \frac{\lambda^3 T}{\lambda T - 1 + e^{-\lambda T}} \text{ (fixed duration } T\text{)})",
      r"(\bar\lambda = \frac{\lambda_1 + k\,\lambda_2}{1 + k})"),
    c(r"($\lambda_1, \lambda_2$: incidence rates in the two groups (exponential survival))", .fx_k, .fx_z),
    "lachin1981"),
  two_rates_pt = .fx("Two incidence rates: person-time",
    c(r"(T_1 = \frac{\left[z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar\lambda} + z_{\beta}\sqrt{\lambda_1 + \lambda_2 / k}\right]^2}{(\lambda_1 - \lambda_2)^2})"),
    c(r"($T_1$: person-time in the first group; $\lambda_1, \lambda_2$: Poisson rates; $\bar\lambda = (\lambda_1 + k\lambda_2)/(1 + k)$)", .fx_k, .fx_z),
    "lachin1981"),
  # Means -------------------------------------------------------------------------
  two_means = .fx("Two means",
    c(r"(n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(\sigma_A^2 + \sigma_B^2 / k\right)}{\Delta^2})",
      r"(\text{t version: smallest } n_A \text{ whose noncentral } t \text{ power reaches } 1 - \beta)"),
    c(r"($\Delta$: difference in means to detect; $\sigma_A, \sigma_B$: standard deviations)", .fx_k, .fx_z),
    c("lachin1981", "chow2008")),
  paired_means = .fx("Paired means",
    c(r"(n = \left(\frac{(z_{\alpha} + z_{\beta})\,\sigma_d}{\Delta}\right)^2)", r"(\text{t version: iterate with } t_{n-1})"),
    c(r"($\Delta$: mean difference to detect; $\sigma_d$: standard deviation of the paired differences)", .fx_z),
    "chow2008"),
  ancova = .fx("Adjustment for a baseline measurement",
    r"(\sigma^2_{\text{ANCOVA}} = \sigma^2\,(1 - \rho^2), \qquad \sigma^2_{\text{change}} = 2\,\sigma^2\,(1 - \rho))",
    c(r"($\rho$: correlation between baseline and follow-up; the adjusted variance replaces $\sigma^2$ in the formula above)"),
    "borm2007"),
  ni_means = .fx("Non-inferiority, two means",
    r"(n_C = \frac{(z_{1-\alpha} + z_{1-\beta})^2\left(\sigma_C^2 + \sigma_T^2 / k\right)}{(\Delta + M)^2})",
    c(r"($\Delta$: expected difference (intervention minus control, higher is better); $M$: margin)", .fx_k,
      "With the t distribution, n is the smallest value whose noncentral t power reaches the target."),
    c("julious2004", "chow2008")),
  eq_means = .fx("Equivalence, two means (two one-sided tests)",
    c(r"(1 - \beta = \Phi\!\left(\frac{M - \Delta}{\mathrm{SE}} - z_{1-\alpha}\right) + \Phi\!\left(\frac{M + \Delta}{\mathrm{SE}} - z_{1-\alpha}\right) - 1)",
      r"(\mathrm{SE} = \sqrt{\frac{\sigma_C^2}{n_C} + \frac{\sigma_T^2}{k\,n_C}})"),
    c(r"($M$: equivalence margin; with the t distribution $\Phi$ and $z$ are replaced by $t$ with $n_C(1+k) - 2$ df)"),
    c("julious2004", "chow2008")),
  sm_means = .fx("Superiority by a margin, two means",
    r"(n_C = \frac{(z_{1-\alpha} + z_{1-\beta})^2\left(\sigma_C^2 + \sigma_T^2 / k\right)}{(\Delta - M)^2})",
    c(r"($\Delta$: expected difference (intervention minus control, higher is better); $M$: superiority margin; the test is $H_0: \Delta \le M$, one-sided)", .fx_k,
      "With the t distribution, n is the smallest value whose noncentral t power reaches the target."),
    c("julious2004", "chow2008")),
  # Survival ----------------------------------------------------------------------
  surv_schoenfeld = .fx("Time to event: log-rank test (Schoenfeld)",
    c(r"(D = \frac{(z_{\alpha} + z_{\beta})^2\,(1 + k)^2}{k\,\left(\ln HR - \ln M\right)^2})", r"(n_C = \frac{D}{p_C + k\,p_T})"),
    c(r"($D$: number of events; $HR$: hazard ratio to detect; $M$: non-inferiority margin on the hazard-ratio scale ($\ln M = 0$ for superiority))",
      r"($p_C, p_T$: probabilities of an event during the study in each group)", .fx_k, .fx_z),
    "schoenfeld1983"),
  surv_freedman = .fx("Time to event: log-rank test (Freedman)",
    c(r"(D = \frac{(z_{\alpha} + z_{\beta})^2\,(1 + k\,HR)^2}{k\,(1 - HR)^2})", r"(n_C = \frac{D}{p_C + k\,p_T})"),
    c(r"($D$: number of events; $HR$: hazard ratio; $p_C, p_T$: event probabilities)", .fx_k, .fx_z),
    "freedman1982"),
  # Other trial designs -------------------------------------------------------------
  crossover = .fx("Two-period crossover (AB/BA)",
    c(r"(\operatorname{Var}(\hat\tau) = \frac{\sigma_w^2}{n}, \qquad \text{df} = 2n - 2)",
      r"(\text{smallest } n \text{ whose } t \text{ power for } \Delta / \sqrt{\operatorname{Var}(\hat\tau)} \text{ reaches } 1 - \beta)"),
    c(r"($n$: participants per sequence; $\sigma_w$: within-subject standard deviation; $\Delta$: treatment difference)"),
    c("senn2002", "julious2004")),
  repeated_measures = .fx("Repeated measurements: mean summary statistic",
    c(r"(\text{posttest: } \frac{1 + (r - 1)\rho}{r})",
      r"(\text{change: } \frac{1 + (r - 1)\rho}{r} + \frac{1 + (p - 1)\rho}{p} - 2\rho)",
      r"(\text{ANCOVA: } \frac{1 + (r - 1)\rho}{r} - \frac{p\,\rho^2}{1 + (p - 1)\rho})"),
    c(r"($p$: baseline measurements; $r$: follow-up measurements; $\rho$: correlation between measurements)",
      r"(The variance factor multiplies $\sigma^2$ in the two-means formula.)"),
    "frison1992"),
  cluster = .fx("Cluster randomisation: design effect",
    c(r"(\text{DEFF} = 1 + \left[(cv^2 + 1)\,m - 1\right]\rho, \qquad n_{\text{cluster}} = n \times \text{DEFF})"),
    c(r"($m$: mean cluster size; $\rho$: intracluster correlation (ICC); $cv$: coefficient of variation of cluster size)"),
    c("donner1981", "eldridge2006")),
  cluster_fixed = .fx("Cluster randomisation with a fixed number of clusters",
    r"(m = \frac{n\,(1 - \rho)}{K - n\,\rho})",
    c(r"($K$: clusters available per arm; $n$: individually randomised size per arm; $m$: required cluster size (needs $K > n\rho$))"),
    "hemming2011"),
  stepped_wedge = .fx("Stepped-wedge cluster randomised trial",
    c(r"(\operatorname{Var}(\hat\theta) = \frac{I\,\sigma^2\left(\sigma^2 + T\tau^2\right)}{(IU - W)\,\sigma^2 + \left(U^2 + ITU - TW - IV\right)\tau^2})",
      r"(1 - \beta = \Phi\!\left(\frac{|\theta|}{\sqrt{\operatorname{Var}(\hat\theta)}} - z_{\alpha}\right))"),
    c(r"($I$: clusters; $T$: periods; $\sigma^2 = \sigma_e^2 / m$ (individual variance over cluster-period size); $\tau^2$: between-cluster variance)",
      r"($U = \sum_{ij} X_{ij}$, $W = \sum_j (\sum_i X_{ij})^2$, $V = \sum_i (\sum_j X_{ij})^2$, with $X_{ij} = 1$ when cluster $i$ is treated in period $j$)"),
    "hussey2007"),
  # Case-control and paired designs ---------------------------------------------------
  matched_casecontrol = .fx("Matched case-control study (1:M)",
    r"(n = \frac{\left(z_{\beta}\sqrt{v_{\psi}} + z_{\alpha}\sqrt{v_{1}}\right)^2}{(E_{1} - E_{\psi})^2})",
    c(r"($n$: number of matched sets; $E_{\psi}, v_{\psi}$: expected value and variance of the number of exposed cases in discordant sets when the odds ratio is $\psi$ ($\psi = 1$ under the null))",
      r"(Computed from the control exposure $p_0$, the odds ratio, $M$ controls per case and the exposure correlation $\phi$ within sets.)"),
    "dupont1988"),
  mcnemar = .fx("Paired proportions (McNemar test)",
    r"(n = \frac{\left(z_{\alpha}\sqrt{\psi} + z_{\beta}\sqrt{\psi - \delta^2}\right)^2}{\delta^2}, \qquad \psi = p_{10} + p_{01}, \quad \delta = p_{10} - p_{01})",
    c(r"($p_{10}, p_{01}$: probabilities of the two kinds of discordant pair)", .fx_z),
    "connor1987"),
  # Non-parametric, chi-square, correlation and regression ---------------------------
  wilcoxon = .fx("Wilcoxon-Mann-Whitney test (asymptotic relative efficiency)",
    r"(n_{\text{rank}} = \frac{n_t}{\text{ARE}})",
    c(r"($n_t$: size for the t test; ARE: asymptotic relative efficiency for the assumed parent distribution ($3/\pi$ for normal data))"),
    c("lehmann1975", "faul2007")),
  chisq = .fx("Chi-square test (effect size w)",
    c(r"(\lambda = w^2 N)", r"(1 - \beta = \Pr\left(\chi^2_{\text{df}}(\lambda) > \chi^2_{1-\alpha,\,\text{df}}\right))"),
    c(r"($w$: Cohen's effect size; $N$: total sample size; $\chi^2_{\text{df}}(\lambda)$: noncentral chi-square)"),
    "cohen1988"),
  correlation = .fx("Correlation (Fisher z)",
    r"(n = \left(\frac{z_{\alpha} + z_{\beta}}{\operatorname{atanh}(r) - \operatorname{atanh}(r_0)}\right)^2 + 3)",
    c(r"($r$: correlation to detect; $r_0$: correlation under the null hypothesis)", .fx_z),
    "fisher1921"),
  two_correlations = .fx("Two independent correlations",
    r"(z = \frac{\operatorname{atanh}(r_1) - \operatorname{atanh}(r_2)}{\sqrt{\dfrac{1}{n_1 - 3} + \dfrac{1}{n_2 - 3}}})",
    c(r"($r_1, r_2$: correlations in the two groups; power from the normal distribution of $z$)"),
    c("cohen1988", "fisher1921")),
  linear_regression = .fx("Multiple linear regression (F test on R-squared)",
    c(r"(\lambda = f^2 N, \qquad f^2 = \frac{R^2_{\text{full}} - R^2_{\text{reduced}}}{1 - R^2_{\text{full}}})",
      r"(1 - \beta = \Pr\left(F_{u,\,N - p - 1}(\lambda) > F_{1-\alpha;\,u,\,N - p - 1}\right))"),
    c(r"($u$: predictors tested; $p$: predictors in the model; $F(\lambda)$: noncentral F)"),
    "cohen1988"),
  logistic_cont = .fx("Logistic regression: continuous predictor",
    r"(n = \frac{(z_{\alpha} + z_{\beta})^2}{p\,(1 - p)\,\beta^{*2}} \cdot \frac{1}{1 - R^2})",
    c(r"($p$: event probability at the mean of the predictor; $\beta^{*} = \ln OR$ per standard deviation of the predictor)",
      r"($R^2$: squared multiple correlation of the predictor with the other covariates)", .fx_z),
    "hsieh1998"),
  logistic_bin = .fx("Logistic regression: binary predictor",
    c(r"(n = \frac{\left(z_{\alpha}\sqrt{\bar p \bar q / B} + z_{\beta}\sqrt{p_1 q_1 + p_2 q_2 (1 - B)/B}\right)^2}{(p_1 - p_2)^2\,(1 - B)} \cdot \frac{1}{1 - R^2})",
      r"(\bar p = (1 - B)\,p_1 + B\,p_2)"),
    c(r"($p_1, p_2$: event probabilities in the unexposed and exposed; $B$: proportion exposed)", .fx_z),
    "hsieh1998"),
  anova = .fx("One-way ANOVA / ANCOVA (F test)",
    c(r"(\lambda = f^2 N)", r"(1 - \beta = \Pr\left(F_{g - 1,\,N - g - c}(\lambda) > F_{1-\alpha;\,g - 1,\,N - g - c}\right))"),
    c(r"($f$: Cohen's effect size; $g$: groups; $c$: covariates; $N$: total size)"),
    "cohen1988"),
  anova_rm = .fx("Repeated-measures ANOVA",
    c(r"(\lambda_{\text{within}} = \frac{f^2 N m\,\epsilon}{1 - \rho}, \qquad \lambda_{\text{between}} = \frac{f^2 N m}{1 + (m - 1)\rho})"),
    c(r"($m$: measurements per person; $\rho$: correlation between them; $\epsilon$: nonsphericity correction; power from the noncentral F)"),
    "faul2007"),
  # Diagnostic accuracy and agreement ------------------------------------------------
  diagnostic = .fx("Sensitivity and specificity: precision",
    c(r"(n_{\text{cases}} = \frac{z^2\, Se\,(1 - Se)}{d^2}, \qquad N = \frac{n_{\text{cases}}}{\text{prev}})",
      r"(n_{\text{non-cases}} = \frac{z^2\, Sp\,(1 - Sp)}{d^2}, \qquad N = \frac{n_{\text{non-cases}}}{1 - \text{prev}})"),
    c(r"($Se, Sp$: expected sensitivity and specificity; $d$: half-width; prev: prevalence among those recruited)", .fx_zc),
    "buderer1996"),
  auc = .fx("Area under the ROC curve",
    c(r"(\operatorname{SE}(A)^2 = \frac{A(1 - A) + (n_1 - 1)(Q_1 - A^2) + (n_0 - 1)(Q_2 - A^2)}{n_1 n_0})",
      r"(Q_1 = \frac{A}{2 - A}, \qquad Q_2 = \frac{2A^2}{1 + A})"),
    c(r"($A$: expected area under the curve; $n_1, n_0$: numbers with and without the condition)"),
    "hanley1982"),
  kappa = .fx("Cohen's kappa (two raters, binary rating)",
    r"(n = \frac{(z_{\alpha} + z_{\beta})^2}{\sum_{i=1}^{3} \dfrac{\left[P_i(\kappa_1) - P_i(\kappa_0)\right]^2}{P_i(\kappa_0)}})",
    c(r"($P_i(\kappa)$: probabilities of the three rating patterns (both positive, discordant, both negative) given $\kappa$ and the trait prevalence)",
      r"($\kappa_0, \kappa_1$: kappa under the null and alternative hypotheses)"),
    "donner1992"),
  # Designs added in 0.4.0 --------------------------------------------------------------
  poisson_bin = .fx("Poisson regression: binary predictor",
    c(r"(n = \frac{\phi\left[z_{\alpha}\sqrt{V(0)} + z_{\beta}\sqrt{V(\beta_1)}\right]^2}{t\,e^{\beta_0}\,\beta_1^2})",
      r"(V(\beta_1) = \frac{1}{1 - \pi} + \frac{1}{\pi\,e^{\beta_1}})"),
    c(r"($\beta_1 = \ln RR$; $e^{\beta_0}$: event rate among the unexposed; $t$: mean exposure time; $\pi$: proportion exposed)",
      r"($\phi$: overdispersion (1 for Poisson); $V(0)$: $V$ at $\beta_1 = 0$)", .fx_z),
    "signorini1991"),
  poisson_cont = .fx("Poisson regression: continuous (standardised) predictor",
    c(r"(n = \frac{\phi\left[z_{\alpha}\sqrt{V(0)} + z_{\beta}\sqrt{V(\beta_1)}\right]^2}{t\,e^{\beta_0}\,\beta_1^2})",
      r"(V(\beta_1) = e^{-\beta_1^2/2})"),
    c(r"($\beta_1 = \ln RR$ per standard deviation of a normally distributed predictor; $e^{\beta_0}$: rate at the mean of the predictor; $t$: mean exposure time)",
      r"($\phi$: overdispersion (1 for Poisson))", .fx_z),
    "signorini1991"),
  cox = .fx("Cox proportional hazards regression",
    c(r"(D = \frac{(z_{\alpha} + z_{\beta})^2}{\sigma^2\,(\ln HR)^2\,(1 - R^2)}, \qquad n = \frac{D}{p_{\text{event}}})"),
    c(r"($D$: events; $HR$: hazard ratio (per SD for a continuous predictor, $\sigma^2 = 1$); for a binary predictor $\sigma^2 = \pi(1 - \pi)$)",
      r"($R^2$: squared multiple correlation of the predictor with other covariates; $p_{\text{event}}$: probability of the event)", .fx_z),
    "hsieh2000"),
  ordinal = .fx("Ordinal outcome (proportional odds, Mann-Whitney)",
    c(r"(N = \frac{3\,(1 + k)^2\,(z_{\alpha} + z_{\beta})^2}{k\,(\ln OR)^2\left(1 - \sum_{i} \bar p_i^{\,3}\right)})",
      r"(\bar p_i = \frac{p_{Ci} + k\,p_{Ti}}{1 + k})"),
    c(r"($N$: total size; $OR$: common odds ratio; $p_{Ci}, p_{Ti}$: proportions in category $i$ in each group)", .fx_k, .fx_z),
    "whitehead1993"),
  pred_shrinkage = .fx("Prediction model, criterion 1: small overfitting",
    r"(n = \frac{p}{(S - 1)\,\ln\!\left(1 - \dfrac{R^2_{CS}}{S}\right)})",
    c(r"($p$: candidate predictor parameters; $S$: target shrinkage factor (0.9); $R^2_{CS}$: anticipated Cox-Snell R-squared)"),
    c("riley2019", "riley2020")),
  pred_optimism = .fx("Prediction model, criterion 2: small optimism in R-squared",
    c(r"(S_2 = \frac{R^2_{CS}}{R^2_{CS} + \delta\,\max(R^2_{CS})}, \qquad n = \frac{p}{(S_2 - 1)\,\ln\!\left(1 - \dfrac{R^2_{CS}}{S_2}\right)})",
      r"(\max(R^2_{CS}) = 1 - \exp\!\left\{2\left[\phi\ln\phi + (1 - \phi)\ln(1 - \phi)\right]\right\})"),
    c(r"($\delta$: acceptable optimism in Nagelkerke's R-squared (0.05); $\phi$: outcome prevalence)"),
    c("riley2019", "riley2020")),
  pred_intercept = .fx("Prediction model, criterion 3: precise overall risk",
    r"(n = \left(\frac{z}{\delta}\right)^2 \phi\,(1 - \phi))",
    c(r"($\phi$: outcome prevalence; $\delta$: margin of error (0.05). The sample size is the largest of the three criteria.)", .fx_zc),
    c("riley2019", "riley2020")),
  single_arm = .fx("Single-stage phase II trial (exact binomial)",
    r"(\text{smallest } n \text{ with an } r \text{ such that } \Pr(X \ge r \mid n, p_0) \le \alpha \text{ and } \Pr(X \ge r \mid n, p_1) \ge 1 - \beta)",
    c(r"($X$: number of responses; $p_0$: response rate of no interest; $p_1$: response rate of interest; $\alpha$ is one-sided)"),
    "ahern2001"),
  simon = .fx("Simon's two-stage phase II design",
    c(r"(\Pr(\text{reject } H_0 \mid p) = \sum_{x_1 = r_1 + 1}^{n_1} b(x_1; n_1, p)\,\Pr\left(X_2 > r - x_1 \mid n - n_1, p\right))",
      r"(\text{subject to } \Pr(\cdot \mid p_0) \le \alpha, \quad \Pr(\cdot \mid p_1) \ge 1 - \beta)",
      r"(EN(p_0) = n_1 + \left[1 - \text{PET}(p_0)\right](n - n_1), \qquad \text{PET}(p_0) = \Pr(X_1 \le r_1 \mid n_1, p_0))"),
    c(r"(Stop after $n_1$ patients if $r_1$ or fewer respond; otherwise treat $n$ and declare activity if more than $r$ respond. The optimal design minimises $EN(p_0)$; the minimax design minimises $n$.)"),
    "simon1989"),
  icc_test = .fx("Intraclass correlation: hypothesis test",
    c(r"(k = 1 + \frac{2\,(z_{\alpha} + z_{\beta})^2\, m}{(\ln C_0)^2\,(m - 1)})",
      r"(C_0 = \frac{1 + m\,\theta_0}{1 + m\,\theta_1}, \qquad \theta = \frac{\rho}{1 - \rho})"),
    c(r"($k$: subjects; $m$: ratings per subject; $\rho_0$: ICC under the null; $\rho_1$: anticipated ICC)", .fx_z),
    "walter1998"),
  icc_precision = .fx("Intraclass correlation: precision",
    r"(k = \frac{8\,z^2\,(1 - \rho)^2\left[1 + (m - 1)\rho\right]^2}{m\,(m - 1)\,w^2} + 1)",
    c(r"($w$: full width of the confidence interval ($2d$); $m$: ratings per subject; $\rho$: anticipated ICC)", .fx_zc),
    "bonett2002"),
  bland_altman = .fx("Method comparison: limits of agreement",
    c(r"(\operatorname{SE}(\bar d \pm 1.96\,s) \approx \sqrt{\frac{3\,s^2}{n}}, \qquad n = \frac{3\,z^2 s^2}{d^2})"),
    c(r"($s$: standard deviation of the differences between methods; $d$: half-width of the confidence interval for each limit of agreement)", .fx_zc),
    "bland1986"),
  # Adjustments ------------------------------------------------------------------------
  adj_fpc = .fx("Finite population correction",
    r"(n = \frac{n_0\,N}{n_0 + N - 1})", r"($N$: population size; $n_0$: size for an infinite population)", "cochran1977"),
  adj_deff = .fx("Design effect", r"(n = n_0 \times \text{DEFF})",
    r"(DEFF: variance inflation from cluster sampling, e.g. $1 + (m - 1)\rho$)", "donner1981"),
  adj_attrition = .fx("Non-response or dropout", r"(n = \frac{n_0}{1 - r})",
    r"($r$: expected proportion lost)", character())
  )
}

# Which formulas a result used, in order
.formula_keys <- function(x) {
  fam <- x$family
  m <- x$method %||% ""
  i <- x$inputs
  hyp <- i[["hypothesis"]] %||% "superiority"
  base <- if (fam == "cluster") x$extra$base else x
  keys <- switch(fam,
    prevalence = paste0("prevalence_", if (m %in% c("wilson", "exact")) m else "wald"),
    prop_test1 = if (identical(m, "exact")) "prop_test1_exact" else "prop_test1",
    two_props = paste0("tp_", m),
    casecontrol = c("casecontrol_p1", paste0("tp_", m)),
    cohort = c("cohort_p1", paste0("tp_", m)),
    rct_binary = switch(hyp, noninferiority = "ni_binary", equivalence = "eq_binary", superiority_margin = "sm_binary", paste0("tp_", m)),
    rct_continuous = c(switch(hyp, noninferiority = "ni_means", equivalence = "eq_means", superiority_margin = "sm_means", "two_means"),
                       if (!identical(i[["analysis"]], "posttest") && !is.null(i[["analysis"]])) "ancova"),
    rct_survival = , survival = if (identical(m, "freedman")) "surv_freedman" else "surv_schoenfeld",
    rate_test = if (identical(m, "subjects")) "rate_test_subjects" else "rate_test_pt",
    two_rates = if (identical(m, "subjects")) "two_rates" else "two_rates_pt",
    crossover = "crossover",
    repeated_measures = c("two_means", "repeated_measures"),
    cluster = c(.formula_keys(base), if (!is.null(x$args[["clusters"]])) "cluster_fixed" else "cluster"),
    logistic = if (identical(i[["predictor"]], "binary")) "logistic_bin" else "logistic_cont",
    poisson = if (identical(i[["predictor"]], "continuous")) "poisson_cont" else "poisson_bin",
    prediction = c("pred_shrinkage", "pred_optimism", "pred_intercept"),
    icc = "icc_test", agreement = "bland_altman",
    auc_precision = "auc", diagnostic_test = "diagnostic",
    fam)
  if (fam != "cluster") {
    adj <- vapply(x$adjustments %||% list(), function(a) a$type %||% "", character(1))
    keys <- c(keys, if ("fpc" %in% adj) "adj_fpc", if ("deff" %in% adj) "adj_deff",
              if (any(adj %in% c("dropout", "nonresponse"))) "adj_attrition")
  }
  keys[keys %in% names(.formula_db())]
}

#' The formula behind a result, with its source
#'
#' Shows the equations a design used, a key to the symbols and the original
#' reference for each, in plain LaTeX, Markdown (with `$$` maths, as GitHub
#' and Quarto render it) or Rd.
#'
#' @param x An `ss` object, or the name of a design function such as
#'   `"ss_two_props"` (then every formula variant of that function is shown).
#' @param format `"text"` (printed), `"latex"`, `"markdown"` or `"rd"`.
#' @return An object of class `ss_formula`: a list of formulas, each with
#'   `title`, `tex`, `where` and `refs`. Printing shows it in `format`.
#' @examples
#' ss_formula(ss_two_props(0.3, 0.2))
#' ss_formula(ss_prevalence(p = 0.2, d = 0.05), format = "markdown")
#' ss_formula("ss_rct_survival")
#' @export
ss_formula <- function(x, format = c("text", "latex", "markdown", "rd")) {
  format <- match.arg(format)
  keys <- if (is_ss(x)) .formula_keys(x) else .fun_formula_keys(x)
  if (!length(keys)) stop("No formula is recorded for this design.", call. = FALSE)
  db <- .formula_db()
  structure(db[keys], class = "ss_formula", format = format)
}

#' @export
print.ss_formula <- function(x, ...) {
  cat(.format_formulas(x, attr(x, "format") %||% "text"), sep = "\n")
  invisible(x)
}

# The formulas of a result as Markdown with display equations, for ss_report(): pandoc turns the
# equations into MathML in HTML and native equations in Word. NULL when no formula is recorded.
.formula_markdown <- function(x) {
  f <- tryCatch(ss_formula(x, format = "markdown"), error = function(e) NULL)
  if (is.null(f)) return(NULL)
  .format_formulas(f, "markdown")
}

# Every formula variant a design function can use (for help pages and the catalogue)
.fun_formula_keys <- function(fun) {
  map <- list(
    ss_prevalence = c("prevalence_wald", "prevalence_wilson", "prevalence_exact", "adj_fpc", "adj_deff", "adj_attrition"),
    ss_yamane = "yamane",
    ss_prevalence_test = c("prop_test1", "prop_test1_exact"),
    ss_two_props = c("tp_fleiss", "tp_fleiss_cc", "tp_kelsey", "tp_unpooled", "tp_arcsine"),
    ss_two_props_precision = "two_props_precision",
    ss_casecontrol = c("casecontrol_p1", "tp_fleiss", "tp_fleiss_cc", "tp_kelsey", "tp_who", "tp_unpooled", "tp_arcsine"),
    ss_casecontrol_precision = "casecontrol_precision",
    ss_matched_casecontrol = "matched_casecontrol",
    ss_cohort = c("cohort_p1", "tp_fleiss", "tp_fleiss_cc", "tp_kelsey", "tp_unpooled", "tp_arcsine"),
    ss_cohort_precision = "cohort_precision",
    ss_rate_precision = "rate_precision",
    ss_rate_test = c("rate_test_subjects", "rate_test_pt"),
    ss_two_rates = c("two_rates", "two_rates_pt"),
    ss_mean_precision = "mean_precision", ss_mean_test = "mean_test", ss_two_means = "two_means",
    ss_two_means_precision = "two_means_precision", ss_paired_means = "paired_means",
    ss_lqas = "lqas", ss_lqas_rule = "lqas_rule",
    ss_survival = c("surv_schoenfeld", "surv_freedman"),
    ss_rct_binary = c("tp_fleiss", "tp_fleiss_cc", "tp_kelsey", "tp_unpooled", "tp_arcsine", "ni_binary", "eq_binary", "sm_binary"),
    ss_rct_continuous = c("two_means", "ancova", "ni_means", "eq_means", "sm_means"),
    ss_rct_survival = c("surv_schoenfeld", "surv_freedman"),
    ss_rct_cluster = c("cluster", "cluster_fixed"),
    ss_crossover = "crossover", ss_repeated_measures = c("two_means", "repeated_measures"),
    ss_stepped_wedge = "stepped_wedge", ss_mcnemar = "mcnemar", ss_wilcoxon = "wilcoxon", ss_chisq = "chisq",
    ss_diagnostic = "diagnostic", ss_auc = "auc", ss_kappa = "kappa",
    ss_correlation = "correlation", ss_correlation_precision = "correlation_precision",
    ss_two_correlations = "two_correlations", ss_linear_regression = "linear_regression",
    ss_logistic = c("logistic_cont", "logistic_bin"), ss_anova = "anova", ss_anova_rm = "anova_rm",
    ss_poisson = c("poisson_bin", "poisson_cont"), ss_cox = "cox", ss_ordinal = "ordinal",
    ss_prediction = c("pred_shrinkage", "pred_optimism", "pred_intercept"),
    ss_single_arm = "single_arm", ss_simon = "simon",
    ss_icc = "icc_test", ss_icc_precision = "icc_precision", ss_agreement = "bland_altman",
    ss_adjust = c("adj_fpc", "adj_deff", "adj_attrition"))
  keys <- map[[fun]]
  if (is.null(keys)) stop("No formulas are recorded for `", fun, "`.", call. = FALSE)
  keys[keys %in% names(.formula_db())]
}

# Inline LaTeX ($...$) inside a 'where' line, turned into Rd \eqn{} for help pages
.where_rd <- function(s) {
  parts <- strsplit(s, "$", fixed = TRUE)[[1]]
  out <- character()
  for (j in seq_along(parts)) {
    if (j %% 2 == 0) out <- c(out, paste0("\\eqn{", parts[j], "}{", .tex_ascii(parts[j]), "}"))
    else out <- c(out, gsub("%", "\\%", parts[j], fixed = TRUE))
  }
  paste(out, collapse = "")
}

# A plain-text reading of a LaTeX expression, for Rd's text version and the console
.tex_ascii <- function(s) {
  r <- s
  rep <- c("\\left" = "", "\\right" = "", "\\!" = "", "\\," = " ", "\\;" = " ", "\\qquad" = "   ", "\\quad" = "  ",
           "\\cdot" = "*", "\\times" = "x", "\\le" = "<=", "\\ge" = ">=", "\\pm" = "+/-", "\\approx" = "~",
           "\\tfrac" = "\\frac", "\\dfrac" = "\\frac", "\\infty" = "Inf", "\\%" = "%", "\\mid" = "|",
           "\\lfloor" = "floor(", "\\rfloor" = ")", "\\bar" = "", "\\hat" = "", "\\operatorname" = "",
           "\\mathrm" = "", "\\text" = "", "\\varepsilon" = "eps", "\\epsilon" = "eps", "\\arcsin" = "asin")
  for (k in names(rep)) r <- gsub(k, rep[[k]], r, fixed = TRUE)
  # keep words apart: a space before \sqrt, \frac, \ln ... that follow a symbol,
  # and after a Greek letter that is followed by a letter or another command
  r <- gsub("(?<=[A-Za-z0-9)}\\]])\\\\([A-Za-z]+)", " \\\\\\1", r, perl = TRUE)
  greek <- "alpha|beta|sigma|rho|lambda|Delta|delta|kappa|psi|phi|tau|theta|Phi|chi|mu|pi|ln|tanh|sum|Pr"
  r <- gsub(paste0("\\\\(", greek, ")(?=[A-Za-z\\\\])"), "\\1 ", r, perl = TRUE)
  r <- gsub(paste0("\\\\(", greek, ")"), "\\1", r)
  # collapse the innermost brace groups first, until none are left; the arguments
  # of \frac and \sqrt are left for their own rules
  repeat {
    nr <- gsub("\\\\frac\\{([^{}]*)\\}\\{([^{}]*)\\}", "(\\1)/(\\2)", r)
    nr <- gsub("\\\\sqrt\\{([^{}]*)\\}", "sqrt(\\1)", nr)
    nr <- gsub("([_^])\\{([^{}]*)\\}", "\\1(\\2)", nr)
    nr <- gsub("(?<!\\\\frac)(?<!\\\\sqrt)(?<!\\})\\{([^{}]*)\\}", "\\1", nr, perl = TRUE)
    if (identical(nr, r)) break
    r <- nr
  }
  r <- gsub("([_^])\\(([A-Za-z0-9.]+)\\)", "\\1\\2", r)     # x_(a) -> x_a for single tokens
  r <- gsub("\\\\", "", r)
  gsub(" +", " ", trimws(r))
}

.format_formulas <- function(x, format = "text") {
  out <- character()
  for (f in x) {
    # each source is a link to the paper or book (its DOI, or a stable record of it)
    refs <- .ref_link(f$refs, "short", if (format == "latex") "text" else format)
    src <- if (length(refs)) paste0("Source: ", paste(refs, collapse = "; ")) else NULL
    out <- c(out, switch(format,
      text = c(paste0("== ", f$title), paste0("   ", f$tex), if (length(f$where)) paste0("   where ", gsub("\\$", "", f$where)), if (!is.null(src)) paste0("   ", src), ""),
      latex = c(paste0("% ", f$title), "\\begin{align*}", paste(f$tex, collapse = " \\\\\n"), "\\end{align*}",
                if (length(f$where)) paste0("% ", f$where), if (!is.null(src)) paste0("% ", src), ""),
      markdown = c(paste0("**", f$title, "**"), "", paste0("$$", f$tex, "$$"), "",
                   if (length(f$where)) c(paste0("- ", f$where), ""), if (!is.null(src)) c(paste0("*", src, "*"), ""), ""),
      rd = c(paste0("\\strong{", f$title, "}"), "",
             paste0("\\deqn{", f$tex, "}{", vapply(f$tex, .tex_ascii, ""), "}"),
             if (length(f$where)) c("\\itemize{", paste0("\\item ", vapply(f$where, .where_rd, "")), "}"),
             if (!is.null(src)) paste0(src, "."), "")))
  }
  out
}

# Rd text for a function's 'Formula' section (used by roxygen through inline R code)
.rd_formula <- function(fun) {
  paste(.format_formulas(.formula_db()[.fun_formula_keys(fun)], "rd"), collapse = "\n")
}
