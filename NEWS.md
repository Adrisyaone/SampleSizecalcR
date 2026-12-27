# SampleSizeCalcR (development version)

## Breaking changes

* Bayesian planning is removed from the package: `ss_assurance()`,
  `ss_bayes_n()` and `ss_bayes_precision()` are gone, with the `assurance`
  argument of `ss_report()` and `ss_bundle()` and the assurance sentences of
  `ss_write()`. Use `ss_uncertainty()` to allow for uncertain assumptions.

## App

* The Bayesian and Compare designs pages are removed from the app. The
  design comparison functions are still in the package: `ss_candidates()`,
  `ss_compare_designs()`, `ss_optimal_ratio()` and `ss_optimal_cluster()`.
* The title at the top left reads "SampleSizeCalc".
* Lighter and faster: results update once typing pauses instead of at every
  keystroke; the power curve and the formula variants are cached by design;
  MathJax loads only when the *Formula and source* tab is first opened; and
  publishing to shinyapps.io no longer installs flextable and its 30-odd
  dependencies, which the app never used.
* The About page has a "How to use this package" link. It opens the complete
  guide (`vignettes/SampleSizeCalcR.qmd`), rendered into one HTML file that
  ships with the app. `dev/build-guide.R` renders it again after the guide
  changes.

## Reports

* `ss_report()` shows the formula as equations, as the app's *Formula and
  source* tab does: MathML in HTML (it displays with no internet connection)
  and native equations in Word. The symbol key and the linked source follow
  each formula.

## Documentation

* Bayesian planning is removed from the complete guide, the paper, the
  README and DESCRIPTION.
* Comparing designs under one budget is removed from the complete guide, the
  README and DESCRIPTION; the functions stay in the package and keep their
  help pages and `vignette("comparing-designs")`. The vignette "Uncertain assumptions and Bayesian
  planning" is now `vignette("uncertainty")`, "Uncertain assumptions".
* The old renders from when the package was called sscalc
  (`sscalc-reference.html`, `sscalc-vignette.html` and
  `docs-build/sscalc-reference.*`) are deleted; `dev/build-docs.R` makes the
  current reference manual.

# SampleSizeCalcR 1.0.0

## Superiority by a margin

* `ss_rct_binary()`, `ss_rct_continuous()` and `ss_crossover()` gain
  `hypothesis = "superiority_margin"`: superiority by a margin, also called
  clinical superiority (`"clinical_superiority"` is accepted too). It is a
  one-sided test that the intervention is better than the control by more
  than `margin`, with one-sided alpha 0.025 by default (Chow et al. 2008).
  The methods paragraph, `ss_formula()`, `ss_check()`, `ss_checklist()`,
  `ss_which()`, `ss_wizard()` and the app's Start and Calculate pages all
  handle it.
* New tests reproduce the worked examples of Zhong (2009, J Thorac Dis
  1:51-4) where the package and the paper agree, and record where they
  differ. Zhong's equivalence formula gives about 75% power with two
  one-sided tests, so the package keeps the standard calculation.
* Zhong's notation: `ss_rct_binary()`, `ss_rct_continuous()` and
  `ss_crossover()` accept `delta0` as another name for `margin` (Zhong writes
  the clinically acceptable margin as delta0). The result records it as
  `margin`. In the app the margin field reads "Margin δ0" and the difference
  in means "Difference in means δ", Zhong's δ.

## Linked sources

* The source of every formula is now a link to the paper or book, wherever
  it appears: the app's *Formula and source* tab (each reference opens in a
  new tab), the Formula section of each help page, `ss_formula()` (Markdown
  links, or the link in angle brackets in the console) and FORMULAS.md, whose
  reference list also ends each reference with its link.
* Each link is the work's DOI, checked against Crossref's record of the work
  (title, first author and year). Works without a DOI link to a stable
  record: WHO IRIS (Lwanga and Lemeshow 1991), the UN Digital Library
  (Lemeshow et al. 1990), PubMed (Lemeshow and Taber 1991), the University
  of Adelaide's archive of Fisher's papers (Fisher 1921) and Open Library's
  record of the edition cited (Cochran 1977, Lehmann 1975, Schlesselman
  1982, Yamane 1967).

# SampleSizeCalcR 0.4.0

## Formulas and their sources

* Every design now cites the original paper or book that derived its formula
  (for example Fleiss, Tytun and Ury 1980 for the continuity correction,
  O'Neill 1984 for the precision of an odds ratio, Blackwelder 1982 for
  non-inferiority, Cochran 1977 for survey estimation), instead of citing the
  WHO manual, which collects the formulas. The WHO manual is still cited for
  its own variant (`method = "who"` in `ss_casecontrol()`).
* New `ss_formula()` shows the formulas behind any result in LaTeX, with a
  key to the symbols and the source; `format = "markdown"` and `"rd"` too.
* Each design's help page has a *Formula* section, the app's Calculate page
  a *Formula and source* tab, and `FORMULAS.md` and
  `vignette("formulas")` list every formula in one place.

## New designs

* `ss_poisson()`: Poisson regression for count outcomes (Signorini 1991),
  with overdispersion.
* `ss_cox()`: Cox proportional hazards regression with a binary or continuous
  predictor (Hsieh and Lavori 2000).
* `ss_ordinal()`: two groups with an ordered categorical outcome (Whitehead
  1993).
* `ss_prediction()`: the minimum sample size for developing a clinical
  prediction model with a binary outcome (Riley et al. 2019, 2020); matches
  `pmsampsize`.
* `ss_single_arm()` (A'Hern 2001) and `ss_simon()` (Simon 1989, optimal and
  minimax): single-arm phase II trials; match `clinfun`.
* `ss_icc()` (Walter, Eliasziw and Donner 1998) and `ss_icc_precision()`
  (Bonett 2002): reliability studies.
* `ss_agreement()`: method-comparison studies with Bland-Altman limits of
  agreement (Bland and Altman 1986).
* All of them are in `sample_size()`, `ss_which()`, the app (Start and
  Calculate pages) and `ss_write()`.

## Faster

* Bayesian assurance, `ss_bayes_n()` and `ss_uncertainty()` run 2-3 times
  faster, with identical results.

# SampleSizeCalcR 0.3.0

## Renamed

* The package is now called **SampleSizeCalcR** (previously `sscalc`). Load it with
  `library(SampleSizeCalcR)`; options are now named `SampleSizeCalcR.*`
  (for example `options(SampleSizeCalcR.round = "ceiling")`). Remove the old
  installation with `remove.packages("sscalc")`.
* The app can be published to shinyapps.io with `dev/deploy-shinyapps.R`.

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
  `options(SampleSizeCalcR.headline = FALSE)`.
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
  `options(SampleSizeCalcR.show_methods = FALSE)` hides the line.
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

# SampleSizeCalcR 0.2.0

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
* New Quarto vignette, `vignette("SampleSizeCalcR")`: a complete guide with runnable
  examples for every function and a formatted reference list
  (`vignettes/SampleSizeCalcR.qmd`, `vignettes/references.bib`). Building it needs the
  Quarto command line tool and the quarto R package (>= 1.4); where Quarto is
  missing, `R CMD check` skips rebuilding it instead of failing.
* New Quarto vignette, `vignette("SampleSizeCalcR-reference")`: the reference manual in
  the layout of CRAN's HTML reference manuals (DESCRIPTION table, contents,
  then every help page), generated from the help files when it is built.
* New `dev/build-docs.R` (not installed) builds a reference manual, one HTML file
  and a PDF, from the help files, `_pkgdown.yml`, the reference list and the
  vignettes, with the WHO validation table recalculated live.

# SampleSizeCalcR 0.1.0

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
