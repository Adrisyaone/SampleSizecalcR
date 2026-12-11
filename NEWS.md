# sscalc 0.3.0

## Easier to use

* `sample_size()` is one front door to every design. Name the design in
  plain words (`"two proportions"`, `"t test"`, `"case-control"`, `"anova"`,
  `"stepped wedge"`, `"mann-whitney"`, ...; close misspellings get a
  suggestion) and give what you know. It solves for n, power, the smallest
  detectable effect or the precision, depending on what you left out, or as
  `solve` says. `sample_size()` with no arguments lists every design.
* Plain-language and other packages' argument names are accepted:
  `precision`, `confidence`, `odds_ratio`, `sigma`, `sig.level`,
  `attrition`, `design_effect`, `prevalence`, `sensitivity` and more.
  `ss_arguments()` lists each argument with its meaning and the names it
  also accepts. Mean comparisons take Cohen's `d` (or `"medium"`).
* Printed results open with the answer, for example
  `Answer: 500 participants (250 per group)`, or the power, smallest
  detectable effect or precision. Turn off with
  `options(sscalc.headline = FALSE)`.
* Error messages say which input is missing, what it means, and give a
  working call to copy, e.g. "ss_two_props() needs `p1`, the proportion in
  group 1. A working example: ss_two_props(p1 = 0.15, p2 = 0.25)".
  Percentages are understood (`"20%"`), and `p1 = 25` suggests `0.25`.
* `ss_which()` recognises diagnostic, ROC, agreement, crossover, stepped-
  wedge, matched, regression and correlation studies, three or more groups,
  repeated measurements and rank tests (new `repeated` and `nonparametric`
  arguments). `ss_designs()` groups the designs by kind of study, and so
  does the app's design menu.

## More methods

* Several formulas side by side: two-proportion, case-control, cohort and
  binary-outcome trial designs gain `method = "kelsey"` (Kelsey et al.,
  as in OpenEpi and Epi Info), and `print()` shows what Fleiss, Kelsey and
  Fleiss with continuity correction give, as OpenEpi does (OpenEpi's
  example, OR 2 with 40% exposed: 133 / 134 / 144 per group).
  `options(sscalc.show_methods = FALSE)` hides the line.
* Diagnostic accuracy and agreement: `ss_diagnostic()` (sensitivity and
  specificity, by precision (Buderer) or against a minimum value),
  `ss_auc()` (area under the ROC curve, Hanley and McNeil) and `ss_kappa()`
  (Cohen's kappa, Donner and Eliasziw). `ss_checklist()` uses STARD 2015 for
  these.
* Correlation and regression: `ss_correlation()`,
  `ss_correlation_precision()`, `ss_two_correlations()`,
  `ss_linear_regression()` (R-squared, or its increase), `ss_logistic()`
  (Hsieh et al., continuous or binary predictor) and `ss_anova()` (one-way
  ANOVA and ANCOVA).
* Trials and matched designs: `ss_crossover()` (2x2, superiority,
  non-inferiority, equivalence), `ss_repeated_measures()` (baseline and
  follow-up measurements, Frison and Pocock), `ss_stepped_wedge()` (Hussey
  and Hughes; solves for clusters per step or cluster size) and
  `ss_matched_casecontrol()` (Dupont, 1:M matching).

## G\*Power

* Cohen's effect sizes with G\*Power's small/medium/large values:
  `es_d()`, `es_h()`, `es_f()`, `es_f2()`, `es_w()`, `es_q()`,
  `es_conventions()`. Effect arguments accept `"small"`, `"medium"` or
  `"large"`.
* G\*Power's tests: `ss_anova_rm()` (within, between and interaction
  effects, with nonsphericity correction), `ss_chisq()`, `ss_wilcoxon()`
  (A.R.E. method, two groups or paired), `ss_mcnemar()`, plus the
  correlation, regression and ANOVA functions above.
* All five types of power analysis: a priori, post hoc and sensitivity as
  before, plus `ss_criterion()` (the alpha that gives a target power) and
  `ss_compromise()` (alpha and power for a given beta/alpha ratio);
  `ss_power_analysis(x, type)` runs any of the five.
* `ss_protocol()` prints a G\*Power-style protocol: effect size,
  noncentrality parameter, critical value, degrees of freedom, total
  sample size and actual power.

## Checks

* New results are cross-checked in the tests against pwr (which reproduces
  G\*Power's t, F and chi-square results), G\*Power's one-way ANOVA example
  (N = 159, lambda = 9.9375), epiR (Buderer, Dupont), `power.t.test()`
  (crossover), a direct GLS calculation (stepped wedge) and simulation
  (logistic regression).
* Methods-paragraph templates for every new design.

# sscalc 0.2.0

* New Shiny app (`ss_app()`), rebuilt with bslib. Nine pages follow the
  planning workflow: Start (design assistant), Calculate, Scenarios,
  Uncertainty, Bayesian, Compare designs, Write up, Report & code, About.
  - Every design solves for n, power/precision or the smallest detectable
    effect; the options offered depend on the design.
  - Adjustments (population size, design effect, attrition) and cluster
    randomisation, with value boxes, power curve, step-by-step working,
    formula variants and reviewer checks.
  - Scenario grid with recruitment, time and budget limits; CSV and Excel
    export. Uncertainty analysis from ranges or published confidence
    intervals. Assurance, assurance-based n and Bayesian precision.
  - Cohort vs case-control, individual vs cluster, cheapest allocation
    ratio and cluster size.
  - Methods paragraph in text, Markdown, LaTeX or HTML with copy button;
    checklist, assumptions and references; HTML/Word report, zip bundle;
    save and load the assumptions as JSON.
  - Results from Scenarios, Uncertainty and Bayesian pages are tied to the
    design they were run on and dropped from the paragraph and report when
    the design changes.
  - Works on phones (inputs first).
* Trial designs in the assistant and app now expose alpha and one- or
  two-sided testing (blank or "auto" keeps the default for the hypothesis).
* Sensitivity sentence reads "dropout from 0% to 10%" (percentages now
  include 0); uncertainty sentence names inputs in words.
* Fixed partial matching of input names (for example `p` matching
  `p_event`) that broke the paragraph for survival designs solved for power.
* `ss_app()` passes `...` to `shiny::runApp()`.
* Help pages: roxygen Markdown is now switched on (`Roxygen: list(markdown = TRUE)`),
  so code, links between help pages and lists display properly in `?function`
  instead of raw backticks and brackets.
* 37 help pages now list the methodological references behind their formulas,
  taken from the package's own reference list (the same text `ss_cite()` prints).
* New Quarto vignette, `vignette("sscalc")`: a complete guide with runnable
  examples for every function and a formatted reference list
  (`vignettes/sscalc.qmd`, `vignettes/references.bib`). Building it needs the
  Quarto command line tool and the quarto R package (>= 1.4); where Quarto is
  missing, `R CMD check` skips rebuilding it instead of failing.
* New Quarto vignette, `vignette("sscalc-reference")`: the reference manual in
  the layout of CRAN's HTML reference manuals (DESCRIPTION table, contents,
  then every help page), generated from the help files when it is built.
* New `dev/build-docs.R` (not installed) builds a reference manual, one HTML file
  and a PDF, from the help files, `_pkgdown.yml`, the reference list and the
  vignettes, with the WHO validation table recalculated live.

# sscalc 0.1.0

First release.

* Observational designs: prevalence (precision and test), Yamane, two
  proportions, case-control, cohort, incidence rates (subjects or
  person-time, fixed or open follow-up), means, paired means, LQAS, survival.
* Randomised trials: binary, continuous and time-to-event outcomes;
  superiority, non-inferiority and equivalence; ANCOVA; cluster trials
  (design effect with unequal cluster sizes, fixed number of clusters);
  multiplicity and co-primary outcomes.
* Every design solves for n, power or the smallest detectable effect.
* Scenario analysis with feasibility limits, heatmaps, line charts and
  power curves.
* Methods-paragraph writer with editable templates; CONSORT, SPIRIT and
  STROBE checklists; references; assumptions table; reproducibility report
  and bundle.
* Uncertainty analysis with tornado charts; Bayesian assurance,
  assurance-based sample size, posterior-probability success, and the ACC,
  ALC and WOC criteria for proportions.
* Design comparison under a budget, cheapest allocation ratio and cluster size.
* Design assistant, console wizard, Shiny app and RStudio add-in.
* Tests reproduce all 23 WHO worked examples and the book chapter's examples.
