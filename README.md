# sscalc

Sample size and power for observational studies, randomised trials,
diagnostic accuracy and agreement studies, and the tests G\*Power covers,
with scenario and feasibility analysis, uncertainty and Bayesian assurance,
design comparison under a budget, and a ready-to-paste sample size
paragraph, checklist and reproducibility report.

Formulas follow Lwanga & Lemeshow (1991), *Sample Size Determination in
Health Studies* (WHO), and the sample size chapter of *Biostatistics with R*.
The tests reproduce all 23 WHO worked examples and every example in the
chapter.

## Installation

```r
# from a source file
install.packages("sscalc_0.3.0.tar.gz", repos = NULL, type = "source")
```

Required: R >= 4.1 and ggplot2. Optional: shiny and bslib (app; DT for tables), rmarkdown and knitr
(reports), writexl and flextable (Excel and Word export), jsonlite or yaml
(saving assumptions), epiR and pwr (cross-checks in the tests).

## In one minute

```r
library(sscalc)

sample_size()                                         # every design, in plain words
sample_size("two proportions", p1 = 0.15, p2 = 0.25)  # Answer: 500 participants (250 per group)
sample_size("t test", d = "medium", n = 40)           # power, G*Power style
sample_size("case-control", odds_ratio = 2, p0 = 0.3) # plain argument names work too

ss_which(design = "trial", outcome = "proportion")   # which function?

x <- ss_rct_binary(p_control = 0.25, p_treatment = 0.15, dropout = 0.10)
x                                                     # 250 per arm, 278 after dropout

ss_rct_binary(p_control = 0.25, p_treatment = 0.15, n = 200, power = NULL)  # power

ss_write(x, outcome = "30-day surgical-site infection",
         groups = c("chlorhexidine", "povidone-iodine"),
         source = "the hospital's 2024 infection audit")

ss_checklist(x)                                       # CONSORT 7a items
ss_report(x, "sample_size.docx")                      # full justification
ss_app()                                              # point and click
```

## Documentation

`vignette("sscalc")` is the complete guide: every function with a runnable
example, from choosing a design to the methods paragraph, with references.
`vignette("sscalc-reference")` is the reference manual: every help page on
one page. Nine shorter guides cover single topics (`vignette(package = "sscalc")`).

## The app

`ss_app()` opens a point-and-click version of the whole workflow (needs
shiny and bslib). Pages: **Start** (design assistant), **Calculate**,
**Scenarios** (with recruitment, time and budget limits), **Uncertainty**,
**Bayesian** (assurance and Bayesian precision), **Compare designs**,
**Write up** (paragraph, checklist, references), **Report & code** (R code,
HTML/Word report, zip bundle, save/load JSON) and **About** (the WHO
manual's 23 examples checked live).

To deploy it on shinyapps.io or Posit Connect, deploy the folder
`system.file("app", package = "sscalc")` on a server that has sscalc
installed (for example from GitHub with `remotes::install_github()`).

## What is in it

| Area | Functions |
|---|---|
| Surveys | `ss_prevalence()`, `ss_prevalence_test()`, `ss_yamane()`, `ss_mean_precision()`, `ss_mean_test()` |
| Two groups | `ss_two_props()`, `ss_two_props_precision()`, `ss_two_means()`, `ss_two_means_precision()`, `ss_paired_means()` |
| Case-control, cohort | `ss_casecontrol()`, `ss_casecontrol_precision()`, `ss_cohort()`, `ss_cohort_precision()` |
| Rates, survival, LQAS | `ss_rate_precision()`, `ss_rate_test()`, `ss_two_rates()`, `ss_survival()`, `ss_lqas()`, `ss_lqas_rule()` |
| Trials | `ss_rct_binary()`, `ss_rct_continuous()`, `ss_rct_survival()`, `ss_rct_cluster()`, `ss_coprimary()`, `ss_crossover()`, `ss_repeated_measures()`, `ss_stepped_wedge()` |
| Matched designs | `ss_matched_casecontrol()`, `ss_mcnemar()` |
| Diagnostic, agreement | `ss_diagnostic()`, `ss_auc()`, `ss_kappa()` |
| G\*Power tests | `ss_correlation()`, `ss_correlation_precision()`, `ss_two_correlations()`, `ss_linear_regression()`, `ss_logistic()`, `ss_anova()`, `ss_anova_rm()`, `ss_chisq()`, `ss_wilcoxon()` |
| Effect sizes, analysis types | `es_d()`, `es_h()`, `es_f()`, `es_f2()`, `es_w()`, `es_q()`, `es_conventions()`, `ss_power_analysis()`, `ss_criterion()`, `ss_compromise()`, `ss_protocol()` |
| Adjust, explore | `ss_adjust()`, `ss_scenarios()`, `ss_feasible()`, `ss_pick()`, `ss_wide()`, `plot()` |
| Uncertainty, Bayesian | `ss_uncertainty()`, `dist_*()`, `ss_assurance()`, `ss_bayes_n()`, `ss_bayes_precision()` |
| Optimise | `ss_compare_designs()`, `ss_candidates()`, `ss_costs()`, `ss_optimal_ratio()`, `ss_optimal_cluster()` |
| Write, report | `ss_write()`, `ss_checklist()`, `ss_assumptions()`, `ss_cite()`, `ss_report()`, `ss_bundle()` |
| Reproduce | `ss_code()`, `ss_save()`, `ss_load()`, `ss_table()`, `ss_export()` |
| Teach, check | `ss_explain()`, `ss_compare_methods()`, `ss_check()`, `ss_audit()`, `ss_verify_sim()`, `ss_simulate()` |
| Ease of use | `sample_size()`, `ss_arguments()`, `ss_which()`, `ss_wizard()`, `ss_app()`, `ss_designs()`, input helpers such as `sd_from_ci()` |
| Book chapter names | `yamane()`, `sscal_oneprop_precision_based()`, `CC_odds_ratio()`, `who_two_incidence()`, `freedman_nev()` and others |

Start with `vignette("getting-started", package = "sscalc")`.
