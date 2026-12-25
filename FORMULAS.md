# Formulas used by SampleSizeCalcR

Every design's sample size formula, a key to the symbols and the original source.
In R, `ss_formula(x)` shows the formulas behind a result `x`, and each function's help page has a Formula section.
In the app, the Calculate page's *Formula and source* tab shows the same for the current design.

The app runs at <https://bikram-adhikari.shinyapps.io/SampleSizeCalcR/>.

## Surveys and estimation

### Prevalence survey: estimate one proportion (`ss_prevalence()`)

**Single proportion: normal approximation**

$$n_0 = \frac{z^2\, p\,(1-p)}{d^2}$$

- $p$: expected proportion (prevalence)
- $d$: absolute precision (half-width of the confidence interval); for relative precision $\varepsilon$, $d = \varepsilon p$
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Cochran, 1977](https://openlibrary.org/books/OL4534980M)*


**Single proportion: Wilson score interval**

$$\text{smallest } n \text{ with } \frac{z}{1 + z^2/n}\sqrt{\frac{p(1-p)}{n} + \frac{z^2}{4n^2}} \le d$$

- $p$: expected proportion
- $d$: required half-width of the interval
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Wilson, 1927](https://doi.org/10.1080/01621459.1927.10502953)*


**Single proportion: exact (Clopper-Pearson) interval**

$$p_L = B\!\left(\tfrac{\alpha}{2};\; x,\; n - x + 1\right), \qquad p_U = B\!\left(1 - \tfrac{\alpha}{2};\; x + 1,\; n - x\right)$$
$$\text{smallest } n \text{ with } \tfrac{1}{2}(p_U - p_L) \le d \text{ at } x = np$$

- $B(\cdot;\,a,b)$: quantile of the beta distribution
- $p$: expected proportion; $d$: required half-width

*Source: [Clopper & Pearson, 1934](https://doi.org/10.1093/biomet/26.4.404)*


**Finite population correction**

$$n = \frac{n_0\,N}{n_0 + N - 1}$$

- $N$: population size; $n_0$: size for an infinite population

*Source: [Cochran, 1977](https://openlibrary.org/books/OL4534980M)*


**Design effect**

$$n = n_0 \times \text{DEFF}$$

- DEFF: variance inflation from cluster sampling, e.g. $1 + (m - 1)\rho$

*Source: [Donner et al., 1981](https://doi.org/10.1093/oxfordjournals.aje.a113261)*


**Non-response or dropout**

$$n = \frac{n_0}{1 - r}$$

- $r$: expected proportion lost


### Estimate a difference between two proportions (`ss_two_props_precision()`)

**Difference between two proportions: precision**

$$n_A = \frac{z^2\left(p_A q_A + p_B q_B / k\right)}{d^2}$$

- $p_A, p_B$: expected proportions; $q = 1 - p$
- $d$: half-width of the interval for $p_A - p_B$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


### Estimate an incidence rate (`ss_rate_precision()`)

**Incidence rate: relative precision**

$$E = \left(\frac{z}{\varepsilon}\right)^2$$

- $E$: number of events needed (also the number of subjects when each is followed to the event)
- $\varepsilon$: relative precision of the rate
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Lemeshow et al., 1990](https://digitallibrary.un.org/record/49698)*


### Estimate a mean (`ss_mean_precision()`)

**Single mean: precision**

$$n = \frac{z^2 \sigma^2}{d^2}$$
$$\text{t version: smallest } n \text{ with } t_{1-\alpha/2,\,n-1}\, \sigma / \sqrt{n} \le d$$

- $\sigma$: standard deviation
- $d$: half-width of the interval
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Cochran, 1977](https://openlibrary.org/books/OL4534980M)*


### Estimate a difference between two means (`ss_two_means_precision()`)

**Difference between two means: precision**

$$n_A = \frac{z^2\left(\sigma_A^2 + \sigma_B^2 / k\right)}{d^2}$$

- $\sigma_A, \sigma_B$: standard deviations
- $d$: half-width of the interval for the difference
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Julious, 2004](https://doi.org/10.1002/sim.1783)*


### LQAS: accept a prevalence as not exceeding a value (`ss_lqas()`)

**Lot quality assurance sampling: acceptance number**

$$\text{smallest } n \text{ with } \Pr\left(X \le d^{*} \mid n, p, N\right) \le 1 - \text{conf}$$

- $X$: number of lot members with the characteristic in the sample (hypergeometric with lot size $N$, or binomial)
- $d^{*}$: decision value; $p$: threshold proportion

*Source: [Lemeshow & Taber, 1991](https://pubmed.ncbi.nlm.nih.gov/1949879/)*


### LQAS decision rule for rejecting a lot (`ss_lqas_rule()`)

**Lot quality assurance sampling: decision rule**

$$n = \frac{\left(z_{\alpha}\sqrt{p_0 q_0} + z_{\beta}\sqrt{p_a q_a}\right)^2}{(p_0 - p_a)^2}$$
$$d^{*} = \left\lfloor n p_0 - z_{\alpha}\sqrt{n p_0 q_0} \right\rfloor$$

- $p_0$: upper threshold; $p_a$: lower threshold; $q = 1 - p$
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lemeshow & Taber, 1991](https://pubmed.ncbi.nlm.nih.gov/1949879/)*


### Estimate a correlation (`ss_correlation_precision()`)

**Correlation: precision**

$$\text{CI} = \tanh\!\left(\operatorname{atanh}(r) \pm \frac{z}{\sqrt{n - 3}}\right)$$
$$\text{smallest } n \text{ with interval width} \le 2d$$

- $r$: expected correlation
- $d$: required half-width
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Fisher, 1921](https://hdl.handle.net/2440/15169)*


### Yamane's formula (`ss_yamane()`)

**Yamane's simplified formula**

$$n = \frac{N}{1 + N e^2}$$

- $N$: population size
- $e$: margin of error (assumes $p = 0.5$ and 95% confidence)

*Source: [Yamane, 1967](https://openlibrary.org/books/OL5538588M)*


## Tests and group comparisons

### Test one proportion against a known value (`ss_prevalence_test()`)

**Test of one proportion: normal approximation**

$$n = \frac{\left(z_{\alpha}\sqrt{p_0 q_0} + z_{\beta}\sqrt{p_a q_a}\right)^2}{(p_a - p_0)^2}$$

- $p_0$: proportion under the null hypothesis; $p_a$: anticipated proportion; $q = 1 - p$
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lachin, 1981](https://doi.org/10.1016/0197-2456%2881%2990001-5)*


**Test of one proportion: exact binomial**

$$\text{smallest } n \text{ with } \Pr\left(X \ge c \mid n, p_a\right) \ge 1 - \beta, \quad c: \Pr(X \ge c \mid n, p_0) \le \alpha$$

- $X \sim \text{Binomial}(n, p)$; $p_0$: null proportion; $p_a$: anticipated proportion

*Source: [Lachin, 1981](https://doi.org/10.1016/0197-2456%2881%2990001-5)*


### Compare two proportions (`ss_two_props()`)

**Two proportions: pooled-variance normal approximation**

$$n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2}$$
$$\bar p = \frac{p_A + k\,p_B}{1 + k}, \qquad \bar q = 1 - \bar p$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: with continuity correction**

$$n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2}$$
$$n_A' = \frac{n_A}{4}\left(1 + \sqrt{1 + \frac{2(k + 1)}{n_A\, k\, |p_A - p_B|}}\right)^2$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 1980](https://doi.org/10.2307/2529990); [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: pooled variance under both hypotheses**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2 \left(1 + \tfrac{1}{k}\right)\bar p \bar q}{(p_A - p_B)^2}$$
$$\bar p = \frac{p_A + k\,p_B}{1 + k}$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Kelsey et al., 1996](https://doi.org/10.1093/oso/9780195083774.001.0001)*


**Two proportions: unpooled variance**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(p_A q_A + p_B q_B / k\right)}{(p_A - p_B)^2}$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: arcsine transformation**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(1 + \tfrac{1}{k}\right)}{h^2}, \qquad h = 2\arcsin\sqrt{p_A} - 2\arcsin\sqrt{p_B}$$

- $h$: Cohen's effect size for two proportions
- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Cohen, 1988](https://doi.org/10.4324/9780203771587)*


### Test one incidence rate (`ss_rate_test()`)

**Test of one incidence rate: subjects followed to the event**

$$n = \frac{\left(z_{\alpha}\lambda_0 + z_{\beta}\lambda_a\right)^2}{(\lambda_a - \lambda_0)^2}$$

- $\lambda_0$: rate under the null hypothesis; $\lambda_a$: anticipated rate (exponential survival)
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lemeshow et al., 1990](https://digitallibrary.un.org/record/49698)*


**Test of one incidence rate: person-time**

$$T = \frac{\left(z_{\alpha}\sqrt{\lambda_0} + z_{\beta}\sqrt{\lambda_a}\right)^2}{(\lambda_a - \lambda_0)^2}$$

- $T$: person-time of follow-up; $\lambda_0, \lambda_a$: null and anticipated rates (Poisson)
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lemeshow et al., 1990](https://digitallibrary.un.org/record/49698)*


### Compare two incidence rates (`ss_two_rates()`)

**Two incidence rates: subjects**

$$n_1 = \frac{\left[z_{\alpha}\sqrt{(1 + k)\,f(\bar\lambda)} + z_{\beta}\sqrt{k\,f(\lambda_1) + f(\lambda_2)}\right]^2}{k\,(\lambda_1 - \lambda_2)^2}$$
$$f(\lambda) = \lambda^2 \text{ (open follow-up)}, \qquad f(\lambda) = \frac{\lambda^3 T}{\lambda T - 1 + e^{-\lambda T}} \text{ (fixed duration } T\text{)}$$
$$\bar\lambda = \frac{\lambda_1 + k\,\lambda_2}{1 + k}$$

- $\lambda_1, \lambda_2$: incidence rates in the two groups (exponential survival)
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lachin, 1981](https://doi.org/10.1016/0197-2456%2881%2990001-5)*


**Two incidence rates: person-time**

$$T_1 = \frac{\left[z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar\lambda} + z_{\beta}\sqrt{\lambda_1 + \lambda_2 / k}\right]^2}{(\lambda_1 - \lambda_2)^2}$$

- $T_1$: person-time in the first group; $\lambda_1, \lambda_2$: Poisson rates; $\bar\lambda = (\lambda_1 + k\lambda_2)/(1 + k)$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lachin, 1981](https://doi.org/10.1016/0197-2456%2881%2990001-5)*


### Test one mean against a known value (`ss_mean_test()`)

**Test of one mean**

$$n = \left(\frac{(z_{\alpha} + z_{\beta})\,\sigma}{\mu_a - \mu_0}\right)^2$$
$$\text{t version: smallest } n \text{ whose noncentral } t_{n-1} \text{ power reaches } 1 - \beta$$

- $\mu_0$: mean under the null hypothesis; $\mu_a$: anticipated mean; $\sigma$: standard deviation
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lachin, 1981](https://doi.org/10.1016/0197-2456%2881%2990001-5); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


### Compare two means (`ss_two_means()`)

**Two means**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(\sigma_A^2 + \sigma_B^2 / k\right)}{\Delta^2}$$
$$\text{t version: smallest } n_A \text{ whose noncentral } t \text{ power reaches } 1 - \beta$$

- $\Delta$: difference in means to detect; $\sigma_A, \sigma_B$: standard deviations
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lachin, 1981](https://doi.org/10.1016/0197-2456%2881%2990001-5); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


### Paired or before-after comparison of means (`ss_paired_means()`)

**Paired means**

$$n = \left(\frac{(z_{\alpha} + z_{\beta})\,\sigma_d}{\Delta}\right)^2$$
$$\text{t version: iterate with } t_{n-1}$$

- $\Delta$: mean difference to detect; $\sigma_d$: standard deviation of the paired differences
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


### Compare survival (time to event) between two groups (`ss_survival()`)

**Time to event: log-rank test (Schoenfeld)**

$$D = \frac{(z_{\alpha} + z_{\beta})^2\,(1 + k)^2}{k\,\left(\ln HR - \ln M\right)^2}$$
$$n_C = \frac{D}{p_C + k\,p_T}$$

- $D$: number of events; $HR$: hazard ratio to detect; $M$: non-inferiority margin on the hazard-ratio scale ($\ln M = 0$ for superiority)
- $p_C, p_T$: probabilities of an event during the study in each group
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Schoenfeld, 1983](https://doi.org/10.2307/2531021)*


**Time to event: log-rank test (Freedman)**

$$D = \frac{(z_{\alpha} + z_{\beta})^2\,(1 + k\,HR)^2}{k\,(1 - HR)^2}$$
$$n_C = \frac{D}{p_C + k\,p_T}$$

- $D$: number of events; $HR$: hazard ratio; $p_C, p_T$: event probabilities
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Freedman, 1982](https://doi.org/10.1002/sim.4780010204)*


### Paired proportions (McNemar test) (`ss_mcnemar()`)

**Paired proportions (McNemar test)**

$$n = \frac{\left(z_{\alpha}\sqrt{\psi} + z_{\beta}\sqrt{\psi - \delta^2}\right)^2}{\delta^2}, \qquad \psi = p_{10} + p_{01}, \quad \delta = p_{10} - p_{01}$$

- $p_{10}, p_{01}$: probabilities of the two kinds of discordant pair
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Connor, 1987](https://doi.org/10.2307/2531961)*


### Compare two groups without assuming normality (Wilcoxon-Mann-Whitney) (`ss_wilcoxon()`)

**Wilcoxon-Mann-Whitney test (asymptotic relative efficiency)**

$$n_{\text{rank}} = \frac{n_t}{\text{ARE}}$$

- $n_t$: size for the t test; ARE: asymptotic relative efficiency for the assumed parent distribution ($3/\pi$ for normal data)

*Source: [Lehmann, 1975](https://openlibrary.org/books/OL4927562M); [Faul et al., 2007](https://doi.org/10.3758/bf03193146)*


### Chi-square test (goodness of fit or contingency table) (`ss_chisq()`)

**Chi-square test (effect size w)**

$$\lambda = w^2 N$$
$$1 - \beta = \Pr\left(\chi^2_{\text{df}}(\lambda) > \chi^2_{1-\alpha,\,\text{df}}\right)$$

- $w$: Cohen's effect size; $N$: total sample size; $\chi^2_{\text{df}}(\lambda)$: noncentral chi-square

*Source: [Cohen, 1988](https://doi.org/10.4324/9780203771587)*


### Ordinal outcome, two groups (proportional odds) (`ss_ordinal()`)

**Ordinal outcome (proportional odds, Mann-Whitney)**

$$N = \frac{3\,(1 + k)^2\,(z_{\alpha} + z_{\beta})^2}{k\,(\ln OR)^2\left(1 - \sum_{i} \bar p_i^{\,3}\right)}$$
$$\bar p_i = \frac{p_{Ci} + k\,p_{Ti}}{1 + k}$$

- $N$: total size; $OR$: common odds ratio; $p_{Ci}, p_{Ti}$: proportions in category $i$ in each group
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Whitehead, 1993](https://doi.org/10.1002/sim.4780122404)*


## Case-control and cohort studies

### Case-control study (odds ratio test) (`ss_casecontrol()`)

**Case-control study: exposure among cases from the odds ratio**

$$p_1 = \frac{OR \cdot p_0}{1 + p_0\,(OR - 1)}$$

- $p_0$: proportion of controls exposed; $p_1$: proportion of cases exposed; $OR$: odds ratio to detect
- The numbers of cases and controls then follow from the two-proportion formula below.

*Source: [Schlesselman, 1982](https://openlibrary.org/works/OL6437619W)*


**Two proportions: pooled-variance normal approximation**

$$n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2}$$
$$\bar p = \frac{p_A + k\,p_B}{1 + k}, \qquad \bar q = 1 - \bar p$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: with continuity correction**

$$n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2}$$
$$n_A' = \frac{n_A}{4}\left(1 + \sqrt{1 + \frac{2(k + 1)}{n_A\, k\, |p_A - p_B|}}\right)^2$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 1980](https://doi.org/10.2307/2529990); [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: pooled variance under both hypotheses**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2 \left(1 + \tfrac{1}{k}\right)\bar p \bar q}{(p_A - p_B)^2}$$
$$\bar p = \frac{p_A + k\,p_B}{1 + k}$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Kelsey et al., 1996](https://doi.org/10.1093/oso/9780195083774.001.0001)*


**Two proportions: null variance from the reference group (WHO manual variant)**

$$n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right) p_B q_B} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2}$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Lwanga & Lemeshow, 1991](https://iris.who.int/handle/10665/40062)*


**Two proportions: unpooled variance**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(p_A q_A + p_B q_B / k\right)}{(p_A - p_B)^2}$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: arcsine transformation**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(1 + \tfrac{1}{k}\right)}{h^2}, \qquad h = 2\arcsin\sqrt{p_A} - 2\arcsin\sqrt{p_B}$$

- $h$: Cohen's effect size for two proportions
- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Cohen, 1988](https://doi.org/10.4324/9780203771587)*


### Case-control study: estimate an odds ratio (`ss_casecontrol_precision()`)

**Odds ratio with relative precision**

$$n = \frac{z^2\left[\dfrac{1}{p_1 q_1} + \dfrac{1}{k\,p_0 q_0}\right]}{\left[\ln(1 - \varepsilon)\right]^2}$$

- $p_0$: exposure among controls; $p_1$: exposure among cases, from the odds ratio; $q = 1 - p$
- $\varepsilon$: relative precision of the odds ratio
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [O'Neill, 1984](https://doi.org/10.1093/oxfordjournals.aje.a113863)*


### Cohort study (relative risk test) (`ss_cohort()`)

**Cohort study: risk among the exposed from the relative risk**

$$p_1 = RR \cdot p_0$$

- $p_0$: risk among the unexposed; $RR$: relative risk to detect
- The group sizes then follow from the two-proportion formula below.

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: pooled-variance normal approximation**

$$n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2}$$
$$\bar p = \frac{p_A + k\,p_B}{1 + k}, \qquad \bar q = 1 - \bar p$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: with continuity correction**

$$n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2}$$
$$n_A' = \frac{n_A}{4}\left(1 + \sqrt{1 + \frac{2(k + 1)}{n_A\, k\, |p_A - p_B|}}\right)^2$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 1980](https://doi.org/10.2307/2529990); [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: pooled variance under both hypotheses**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2 \left(1 + \tfrac{1}{k}\right)\bar p \bar q}{(p_A - p_B)^2}$$
$$\bar p = \frac{p_A + k\,p_B}{1 + k}$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Kelsey et al., 1996](https://doi.org/10.1093/oso/9780195083774.001.0001)*


**Two proportions: unpooled variance**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(p_A q_A + p_B q_B / k\right)}{(p_A - p_B)^2}$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: arcsine transformation**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(1 + \tfrac{1}{k}\right)}{h^2}, \qquad h = 2\arcsin\sqrt{p_A} - 2\arcsin\sqrt{p_B}$$

- $h$: Cohen's effect size for two proportions
- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Cohen, 1988](https://doi.org/10.4324/9780203771587)*


### Cohort study: estimate a relative risk (`ss_cohort_precision()`)

**Relative risk with relative precision**

$$n = \frac{z^2\left[\dfrac{1 - p_1}{p_1} + \dfrac{1 - p_0}{k\,p_0}\right]}{\left[\ln(1 - \varepsilon)\right]^2}$$

- $p_0, p_1$: risks among the unexposed and exposed
- $\varepsilon$: relative precision of the relative risk
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Lemeshow et al., 1990](https://digitallibrary.un.org/record/49698)*


### Matched case-control study (1:M matching) (`ss_matched_casecontrol()`)

**Matched case-control study (1:M)**

$$n = \frac{\left(z_{\beta}\sqrt{v_{\psi}} + z_{\alpha}\sqrt{v_{1}}\right)^2}{(E_{1} - E_{\psi})^2}$$

- $n$: number of matched sets; $E_{\psi}, v_{\psi}$: expected value and variance of the number of exposed cases in discordant sets when the odds ratio is $\psi$ ($\psi = 1$ under the null)
- Computed from the control exposure $p_0$, the odds ratio, $M$ controls per case and the exposure correlation $\phi$ within sets.

*Source: [Dupont, 1988](https://doi.org/10.2307/2531743)*


## Randomised trials

### Randomised trial, binary outcome (`ss_rct_binary()`)

**Two proportions: pooled-variance normal approximation**

$$n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2}$$
$$\bar p = \frac{p_A + k\,p_B}{1 + k}, \qquad \bar q = 1 - \bar p$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: with continuity correction**

$$n_A = \frac{\left(z_{\alpha}\sqrt{\left(1 + \tfrac{1}{k}\right)\bar p \bar q} + z_{\beta}\sqrt{p_A q_A + p_B q_B / k}\right)^2}{(p_A - p_B)^2}$$
$$n_A' = \frac{n_A}{4}\left(1 + \sqrt{1 + \frac{2(k + 1)}{n_A\, k\, |p_A - p_B|}}\right)^2$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 1980](https://doi.org/10.2307/2529990); [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: pooled variance under both hypotheses**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2 \left(1 + \tfrac{1}{k}\right)\bar p \bar q}{(p_A - p_B)^2}$$
$$\bar p = \frac{p_A + k\,p_B}{1 + k}$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Kelsey et al., 1996](https://doi.org/10.1093/oso/9780195083774.001.0001)*


**Two proportions: unpooled variance**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(p_A q_A + p_B q_B / k\right)}{(p_A - p_B)^2}$$

- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Fleiss et al., 2003](https://doi.org/10.1002/0471445428)*


**Two proportions: arcsine transformation**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(1 + \tfrac{1}{k}\right)}{h^2}, \qquad h = 2\arcsin\sqrt{p_A} - 2\arcsin\sqrt{p_B}$$

- $h$: Cohen's effect size for two proportions
- $p_A, p_B$: proportions in the two groups; $q = 1 - p$
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$
- $n_A$: size of the first group; $n_B = k\,n_A$

*Source: [Cohen, 1988](https://doi.org/10.4324/9780203771587)*


**Non-inferiority, two proportions**

$$n_C = \frac{(z_{1-\alpha} + z_{1-\beta})^2\left(p_C q_C + p_T q_T / k\right)}{(p_T - p_C + M)^2}$$

- $p_C, p_T$: proportions with control and intervention (higher is better)
- $M$: non-inferiority margin
- $k$: allocation ratio, the second group has $k$ times as many participants as the first

*Source: [Blackwelder, 1982](https://doi.org/10.1016/0197-2456%2882%2990024-1); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


**Equivalence, two proportions (two one-sided tests)**

$$1 - \beta = \Phi\!\left(\frac{M - d}{\mathrm{SE}} - z_{1-\alpha}\right) + \Phi\!\left(\frac{M + d}{\mathrm{SE}} - z_{1-\alpha}\right) - 1$$
$$d = p_T - p_C, \qquad \mathrm{SE} = \sqrt{\frac{p_C q_C}{n_C} + \frac{p_T q_T}{k\,n_C}}$$

- $M$: equivalence margin; $\Phi$: standard normal distribution function
- $k$: allocation ratio, the second group has $k$ times as many participants as the first

*Source: [Blackwelder, 1982](https://doi.org/10.1016/0197-2456%2882%2990024-1); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


**Superiority by a margin, two proportions**

$$n_C = \frac{(z_{1-\alpha} + z_{1-\beta})^2\left(p_C q_C + p_T q_T / k\right)}{(p_T - p_C - M)^2}$$

- $p_C, p_T$: proportions with control and intervention (higher is better)
- $M$: superiority margin; the test is $H_0: p_T - p_C \le M$, one-sided
- $k$: allocation ratio, the second group has $k$ times as many participants as the first

*Source: [Blackwelder, 1982](https://doi.org/10.1016/0197-2456%2882%2990024-1); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


### Randomised trial, continuous outcome (`ss_rct_continuous()`)

**Two means**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(\sigma_A^2 + \sigma_B^2 / k\right)}{\Delta^2}$$
$$\text{t version: smallest } n_A \text{ whose noncentral } t \text{ power reaches } 1 - \beta$$

- $\Delta$: difference in means to detect; $\sigma_A, \sigma_B$: standard deviations
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lachin, 1981](https://doi.org/10.1016/0197-2456%2881%2990001-5); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


**Adjustment for a baseline measurement**

$$\sigma^2_{\text{ANCOVA}} = \sigma^2\,(1 - \rho^2), \qquad \sigma^2_{\text{change}} = 2\,\sigma^2\,(1 - \rho)$$

- $\rho$: correlation between baseline and follow-up; the adjusted variance replaces $\sigma^2$ in the formula above

*Source: [Borm et al., 2007](https://doi.org/10.1016/j.jclinepi.2007.02.006)*


**Non-inferiority, two means**

$$n_C = \frac{(z_{1-\alpha} + z_{1-\beta})^2\left(\sigma_C^2 + \sigma_T^2 / k\right)}{(\Delta + M)^2}$$

- $\Delta$: expected difference (intervention minus control, higher is better); $M$: margin
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- With the t distribution, n is the smallest value whose noncentral t power reaches the target.

*Source: [Julious, 2004](https://doi.org/10.1002/sim.1783); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


**Equivalence, two means (two one-sided tests)**

$$1 - \beta = \Phi\!\left(\frac{M - \Delta}{\mathrm{SE}} - z_{1-\alpha}\right) + \Phi\!\left(\frac{M + \Delta}{\mathrm{SE}} - z_{1-\alpha}\right) - 1$$
$$\mathrm{SE} = \sqrt{\frac{\sigma_C^2}{n_C} + \frac{\sigma_T^2}{k\,n_C}}$$

- $M$: equivalence margin; with the t distribution $\Phi$ and $z$ are replaced by $t$ with $n_C(1+k) - 2$ df

*Source: [Julious, 2004](https://doi.org/10.1002/sim.1783); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


**Superiority by a margin, two means**

$$n_C = \frac{(z_{1-\alpha} + z_{1-\beta})^2\left(\sigma_C^2 + \sigma_T^2 / k\right)}{(\Delta - M)^2}$$

- $\Delta$: expected difference (intervention minus control, higher is better); $M$: superiority margin; the test is $H_0: \Delta \le M$, one-sided
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- With the t distribution, n is the smallest value whose noncentral t power reaches the target.

*Source: [Julious, 2004](https://doi.org/10.1002/sim.1783); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


### Randomised trial, time-to-event outcome (`ss_rct_survival()`)

**Time to event: log-rank test (Schoenfeld)**

$$D = \frac{(z_{\alpha} + z_{\beta})^2\,(1 + k)^2}{k\,\left(\ln HR - \ln M\right)^2}$$
$$n_C = \frac{D}{p_C + k\,p_T}$$

- $D$: number of events; $HR$: hazard ratio to detect; $M$: non-inferiority margin on the hazard-ratio scale ($\ln M = 0$ for superiority)
- $p_C, p_T$: probabilities of an event during the study in each group
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Schoenfeld, 1983](https://doi.org/10.2307/2531021)*


**Time to event: log-rank test (Freedman)**

$$D = \frac{(z_{\alpha} + z_{\beta})^2\,(1 + k\,HR)^2}{k\,(1 - HR)^2}$$
$$n_C = \frac{D}{p_C + k\,p_T}$$

- $D$: number of events; $HR$: hazard ratio; $p_C, p_T$: event probabilities
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Freedman, 1982](https://doi.org/10.1002/sim.4780010204)*


### Crossover trial (2x2, continuous outcome) (`ss_crossover()`)

**Two-period crossover (AB/BA)**

$$\operatorname{Var}(\hat\tau) = \frac{\sigma_w^2}{n}, \qquad \text{df} = 2n - 2$$
$$\text{smallest } n \text{ whose } t \text{ power for } \Delta / \sqrt{\operatorname{Var}(\hat\tau)} \text{ reaches } 1 - \beta$$

- $n$: participants per sequence; $\sigma_w$: within-subject standard deviation; $\Delta$: treatment difference

*Source: [Senn, 2002](https://doi.org/10.1002/0470854596); [Julious, 2004](https://doi.org/10.1002/sim.1783)*


### Two groups with repeated measurements (baseline and follow-up) (`ss_repeated_measures()`)

**Two means**

$$n_A = \frac{(z_{\alpha} + z_{\beta})^2\left(\sigma_A^2 + \sigma_B^2 / k\right)}{\Delta^2}$$
$$\text{t version: smallest } n_A \text{ whose noncentral } t \text{ power reaches } 1 - \beta$$

- $\Delta$: difference in means to detect; $\sigma_A, \sigma_B$: standard deviations
- $k$: allocation ratio, the second group has $k$ times as many participants as the first
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Lachin, 1981](https://doi.org/10.1016/0197-2456%2881%2990001-5); [Chow et al., 2008](https://doi.org/10.1201/9781584889830)*


**Repeated measurements: mean summary statistic**

$$\text{posttest: } \frac{1 + (r - 1)\rho}{r}$$
$$\text{change: } \frac{1 + (r - 1)\rho}{r} + \frac{1 + (p - 1)\rho}{p} - 2\rho$$
$$\text{ANCOVA: } \frac{1 + (r - 1)\rho}{r} - \frac{p\,\rho^2}{1 + (p - 1)\rho}$$

- $p$: baseline measurements; $r$: follow-up measurements; $\rho$: correlation between measurements
- The variance factor multiplies $\sigma^2$ in the two-means formula.

*Source: [Frison & Pocock, 1992](https://doi.org/10.1002/sim.4780111304)*


### Stepped-wedge cluster randomised trial (`ss_stepped_wedge()`)

**Stepped-wedge cluster randomised trial**

$$\operatorname{Var}(\hat\theta) = \frac{I\,\sigma^2\left(\sigma^2 + T\tau^2\right)}{(IU - W)\,\sigma^2 + \left(U^2 + ITU - TW - IV\right)\tau^2}$$
$$1 - \beta = \Phi\!\left(\frac{|\theta|}{\sqrt{\operatorname{Var}(\hat\theta)}} - z_{\alpha}\right)$$

- $I$: clusters; $T$: periods; $\sigma^2 = \sigma_e^2 / m$ (individual variance over cluster-period size); $\tau^2$: between-cluster variance
- $U = \sum_{ij} X_{ij}$, $W = \sum_j (\sum_i X_{ij})^2$, $V = \sum_i (\sum_j X_{ij})^2$, with $X_{ij} = 1$ when cluster $i$ is treated in period $j$

*Source: [Hussey & Hughes, 2007](https://doi.org/10.1016/j.cct.2006.05.007)*


### Single-arm phase II trial, one stage (A'Hern) (`ss_single_arm()`)

**Single-stage phase II trial (exact binomial)**

$$\text{smallest } n \text{ with an } r \text{ such that } \Pr(X \ge r \mid n, p_0) \le \alpha \text{ and } \Pr(X \ge r \mid n, p_1) \ge 1 - \beta$$

- $X$: number of responses; $p_0$: response rate of no interest; $p_1$: response rate of interest; $\alpha$ is one-sided

*Source: [A'Hern, 2001](https://doi.org/10.1002/sim.721)*


### Single-arm phase II trial, two stages (Simon) (`ss_simon()`)

**Simon's two-stage phase II design**

$$\Pr(\text{reject } H_0 \mid p) = \sum_{x_1 = r_1 + 1}^{n_1} b(x_1; n_1, p)\,\Pr\left(X_2 > r - x_1 \mid n - n_1, p\right)$$
$$\text{subject to } \Pr(\cdot \mid p_0) \le \alpha, \quad \Pr(\cdot \mid p_1) \ge 1 - \beta$$
$$EN(p_0) = n_1 + \left[1 - \text{PET}(p_0)\right](n - n_1), \qquad \text{PET}(p_0) = \Pr(X_1 \le r_1 \mid n_1, p_0)$$

- Stop after $n_1$ patients if $r_1$ or fewer respond; otherwise treat $n$ and declare activity if more than $r$ respond. The optimal design minimises $EN(p_0)$; the minimax design minimises $n$.

*Source: [Simon, 1989](https://doi.org/10.1016/0197-2456%2889%2990015-9)*


### Cluster randomised trial (design effect) (`ss_rct_cluster()`)

**Cluster randomisation: design effect**

$$\text{DEFF} = 1 + \left[(cv^2 + 1)\,m - 1\right]\rho, \qquad n_{\text{cluster}} = n \times \text{DEFF}$$

- $m$: mean cluster size; $\rho$: intracluster correlation (ICC); $cv$: coefficient of variation of cluster size

*Source: [Donner et al., 1981](https://doi.org/10.1093/oxfordjournals.aje.a113261); [Eldridge et al., 2006](https://doi.org/10.1093/ije/dyl129)*


**Cluster randomisation with a fixed number of clusters**

$$m = \frac{n\,(1 - \rho)}{K - n\,\rho}$$

- $K$: clusters available per arm; $n$: individually randomised size per arm; $m$: required cluster size (needs $K > n\rho$)

*Source: [Hemming et al., 2011](https://doi.org/10.1186/1471-2288-11-102)*


## Diagnostic accuracy and agreement

### Diagnostic accuracy: sensitivity and specificity (`ss_diagnostic()`)

**Sensitivity and specificity: precision**

$$n_{\text{cases}} = \frac{z^2\, Se\,(1 - Se)}{d^2}, \qquad N = \frac{n_{\text{cases}}}{\text{prev}}$$
$$n_{\text{non-cases}} = \frac{z^2\, Sp\,(1 - Sp)}{d^2}, \qquad N = \frac{n_{\text{non-cases}}}{1 - \text{prev}}$$

- $Se, Sp$: expected sensitivity and specificity; $d$: half-width; prev: prevalence among those recruited
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Buderer, 1996](https://doi.org/10.1111/j.1553-2712.1996.tb03538.x)*


### Diagnostic accuracy: area under the ROC curve (`ss_auc()`)

**Area under the ROC curve**

$$\operatorname{SE}(A)^2 = \frac{A(1 - A) + (n_1 - 1)(Q_1 - A^2) + (n_0 - 1)(Q_2 - A^2)}{n_1 n_0}$$
$$Q_1 = \frac{A}{2 - A}, \qquad Q_2 = \frac{2A^2}{1 + A}$$

- $A$: expected area under the curve; $n_1, n_0$: numbers with and without the condition

*Source: [Hanley & McNeil, 1982](https://doi.org/10.1148/radiology.143.1.7063747)*


### Agreement between two raters (kappa) (`ss_kappa()`)

**Cohen's kappa (two raters, binary rating)**

$$n = \frac{(z_{\alpha} + z_{\beta})^2}{\sum_{i=1}^{3} \dfrac{\left[P_i(\kappa_1) - P_i(\kappa_0)\right]^2}{P_i(\kappa_0)}}$$

- $P_i(\kappa)$: probabilities of the three rating patterns (both positive, discordant, both negative) given $\kappa$ and the trait prevalence
- $\kappa_0, \kappa_1$: kappa under the null and alternative hypotheses

*Source: [Donner & Eliasziw, 1992](https://doi.org/10.1002/sim.4780111109)*


### Reliability: test an intraclass correlation (`ss_icc()`)

**Intraclass correlation: hypothesis test**

$$k = 1 + \frac{2\,(z_{\alpha} + z_{\beta})^2\, m}{(\ln C_0)^2\,(m - 1)}$$
$$C_0 = \frac{1 + m\,\theta_0}{1 + m\,\theta_1}, \qquad \theta = \frac{\rho}{1 - \rho}$$

- $k$: subjects; $m$: ratings per subject; $\rho_0$: ICC under the null; $\rho_1$: anticipated ICC
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Walter et al., 1998](https://doi.org/10.1002/%28sici%291097-0258%2819980115%2917:1%3C101::aid-sim727%3E3.0.co%3B2-e)*


### Reliability: estimate an intraclass correlation (`ss_icc_precision()`)

**Intraclass correlation: precision**

$$k = \frac{8\,z^2\,(1 - \rho)^2\left[1 + (m - 1)\rho\right]^2}{m\,(m - 1)\,w^2} + 1$$

- $w$: full width of the confidence interval ($2d$); $m$: ratings per subject; $\rho$: anticipated ICC
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Bonett, 2002](https://doi.org/10.1002/sim.1108)*


### Method comparison: Bland-Altman limits of agreement (`ss_agreement()`)

**Method comparison: limits of agreement**

$$\operatorname{SE}(\bar d \pm 1.96\,s) \approx \sqrt{\frac{3\,s^2}{n}}, \qquad n = \frac{3\,z^2 s^2}{d^2}$$

- $s$: standard deviation of the differences between methods; $d$: half-width of the confidence interval for each limit of agreement
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Bland & Altman, 1986](https://doi.org/10.1016/s0140-6736%2886%2990837-8)*


## Correlation, regression and ANOVA

### Test a correlation (`ss_correlation()`)

**Correlation (Fisher z)**

$$n = \left(\frac{z_{\alpha} + z_{\beta}}{\operatorname{atanh}(r) - \operatorname{atanh}(r_0)}\right)^2 + 3$$

- $r$: correlation to detect; $r_0$: correlation under the null hypothesis
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Fisher, 1921](https://hdl.handle.net/2440/15169)*


### Compare two independent correlations (`ss_two_correlations()`)

**Two independent correlations**

$$z = \frac{\operatorname{atanh}(r_1) - \operatorname{atanh}(r_2)}{\sqrt{\dfrac{1}{n_1 - 3} + \dfrac{1}{n_2 - 3}}}$$

- $r_1, r_2$: correlations in the two groups; power from the normal distribution of $z$

*Source: [Cohen, 1988](https://doi.org/10.4324/9780203771587); [Fisher, 1921](https://hdl.handle.net/2440/15169)*


### Multiple linear regression (R-squared, F test) (`ss_linear_regression()`)

**Multiple linear regression (F test on R-squared)**

$$\lambda = f^2 N, \qquad f^2 = \frac{R^2_{\text{full}} - R^2_{\text{reduced}}}{1 - R^2_{\text{full}}}$$
$$1 - \beta = \Pr\left(F_{u,\,N - p - 1}(\lambda) > F_{1-\alpha;\,u,\,N - p - 1}\right)$$

- $u$: predictors tested; $p$: predictors in the model; $F(\lambda)$: noncentral F

*Source: [Cohen, 1988](https://doi.org/10.4324/9780203771587)*


### Logistic regression (one predictor) (`ss_logistic()`)

**Logistic regression: continuous predictor**

$$n = \frac{(z_{\alpha} + z_{\beta})^2}{p\,(1 - p)\,\beta^{*2}} \cdot \frac{1}{1 - R^2}$$

- $p$: event probability at the mean of the predictor; $\beta^{*} = \ln OR$ per standard deviation of the predictor
- $R^2$: squared multiple correlation of the predictor with the other covariates
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Hsieh et al., 1998](https://doi.org/10.1002/%28sici%291097-0258%2819980730%2917:14%3C1623::aid-sim871%3E3.0.co%3B2-s)*


**Logistic regression: binary predictor**

$$n = \frac{\left(z_{\alpha}\sqrt{\bar p \bar q / B} + z_{\beta}\sqrt{p_1 q_1 + p_2 q_2 (1 - B)/B}\right)^2}{(p_1 - p_2)^2\,(1 - B)} \cdot \frac{1}{1 - R^2}$$
$$\bar p = (1 - B)\,p_1 + B\,p_2$$

- $p_1, p_2$: event probabilities in the unexposed and exposed; $B$: proportion exposed
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Hsieh et al., 1998](https://doi.org/10.1002/%28sici%291097-0258%2819980730%2917:14%3C1623::aid-sim871%3E3.0.co%3B2-s)*


### Compare three or more means (one-way ANOVA / ANCOVA) (`ss_anova()`)

**One-way ANOVA / ANCOVA (F test)**

$$\lambda = f^2 N$$
$$1 - \beta = \Pr\left(F_{g - 1,\,N - g - c}(\lambda) > F_{1-\alpha;\,g - 1,\,N - g - c}\right)$$

- $f$: Cohen's effect size; $g$: groups; $c$: covariates; $N$: total size

*Source: [Cohen, 1988](https://doi.org/10.4324/9780203771587)*


### Repeated-measures ANOVA (within, between, interaction) (`ss_anova_rm()`)

**Repeated-measures ANOVA**

$$\lambda_{\text{within}} = \frac{f^2 N m\,\epsilon}{1 - \rho}, \qquad \lambda_{\text{between}} = \frac{f^2 N m}{1 + (m - 1)\rho}$$

- $m$: measurements per person; $\rho$: correlation between them; $\epsilon$: nonsphericity correction; power from the noncentral F

*Source: [Faul et al., 2007](https://doi.org/10.3758/bf03193146)*


### Poisson regression (count outcome, rate ratio) (`ss_poisson()`)

**Poisson regression: binary predictor**

$$n = \frac{\phi\left[z_{\alpha}\sqrt{V(0)} + z_{\beta}\sqrt{V(\beta_1)}\right]^2}{t\,e^{\beta_0}\,\beta_1^2}$$
$$V(\beta_1) = \frac{1}{1 - \pi} + \frac{1}{\pi\,e^{\beta_1}}$$

- $\beta_1 = \ln RR$; $e^{\beta_0}$: event rate among the unexposed; $t$: mean exposure time; $\pi$: proportion exposed
- $\phi$: overdispersion (1 for Poisson); $V(0)$: $V$ at $\beta_1 = 0$
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Signorini, 1991](https://doi.org/10.1093/biomet/78.2.446)*


**Poisson regression: continuous (standardised) predictor**

$$n = \frac{\phi\left[z_{\alpha}\sqrt{V(0)} + z_{\beta}\sqrt{V(\beta_1)}\right]^2}{t\,e^{\beta_0}\,\beta_1^2}$$
$$V(\beta_1) = e^{-\beta_1^2/2}$$

- $\beta_1 = \ln RR$ per standard deviation of a normally distributed predictor; $e^{\beta_0}$: rate at the mean of the predictor; $t$: mean exposure time
- $\phi$: overdispersion (1 for Poisson)
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Signorini, 1991](https://doi.org/10.1093/biomet/78.2.446)*


### Cox regression (time to event, hazard ratio) (`ss_cox()`)

**Cox proportional hazards regression**

$$D = \frac{(z_{\alpha} + z_{\beta})^2}{\sigma^2\,(\ln HR)^2\,(1 - R^2)}, \qquad n = \frac{D}{p_{\text{event}}}$$

- $D$: events; $HR$: hazard ratio (per SD for a continuous predictor, $\sigma^2 = 1$); for a binary predictor $\sigma^2 = \pi(1 - \pi)$
- $R^2$: squared multiple correlation of the predictor with other covariates; $p_{\text{event}}$: probability of the event
- $z_{\alpha}$: standard normal quantile for the significance level, $z_{1-\alpha/2}$ for a two-sided and $z_{1-\alpha}$ for a one-sided test
- $z_{\beta}$: standard normal quantile for the power, $z_{1-\beta}$

*Source: [Hsieh & Lavori, 2000](https://doi.org/10.1016/s0197-2456%2800%2900104-5)*


### Develop a clinical prediction model (binary outcome) (`ss_prediction()`)

**Prediction model, criterion 1: small overfitting**

$$n = \frac{p}{(S - 1)\,\ln\!\left(1 - \dfrac{R^2_{CS}}{S}\right)}$$

- $p$: candidate predictor parameters; $S$: target shrinkage factor (0.9); $R^2_{CS}$: anticipated Cox-Snell R-squared

*Source: [Riley et al., 2019](https://doi.org/10.1002/sim.7992); [Riley et al., 2020](https://doi.org/10.1136/bmj.m441)*


**Prediction model, criterion 2: small optimism in R-squared**

$$S_2 = \frac{R^2_{CS}}{R^2_{CS} + \delta\,\max(R^2_{CS})}, \qquad n = \frac{p}{(S_2 - 1)\,\ln\!\left(1 - \dfrac{R^2_{CS}}{S_2}\right)}$$
$$\max(R^2_{CS}) = 1 - \exp\!\left\{2\left[\phi\ln\phi + (1 - \phi)\ln(1 - \phi)\right]\right\}$$

- $\delta$: acceptable optimism in Nagelkerke's R-squared (0.05); $\phi$: outcome prevalence

*Source: [Riley et al., 2019](https://doi.org/10.1002/sim.7992); [Riley et al., 2020](https://doi.org/10.1136/bmj.m441)*


**Prediction model, criterion 3: precise overall risk**

$$n = \left(\frac{z}{\delta}\right)^2 \phi\,(1 - \phi)$$

- $\phi$: outcome prevalence; $\delta$: margin of error (0.05). The sample size is the largest of the three criteria.
- $z$: standard normal quantile for the confidence level, $z_{1-\alpha/2}$ (1.96 for 95%)

*Source: [Riley et al., 2019](https://doi.org/10.1002/sim.7992); [Riley et al., 2020](https://doi.org/10.1136/bmj.m441)*


## Adjustments

### Finite population, design effect and attrition (`ss_adjust()`)

**Finite population correction**

$$n = \frac{n_0\,N}{n_0 + N - 1}$$

- $N$: population size; $n_0$: size for an infinite population

*Source: [Cochran, 1977](https://openlibrary.org/books/OL4534980M)*


**Design effect**

$$n = n_0 \times \text{DEFF}$$

- DEFF: variance inflation from cluster sampling, e.g. $1 + (m - 1)\rho$

*Source: [Donner et al., 1981](https://doi.org/10.1093/oxfordjournals.aje.a113261)*


**Non-response or dropout**

$$n = \frac{n_0}{1 - r}$$

- $r$: expected proportion lost


## References

- A'Hern, R. P. (2001). Sample size tables for exact single-stage phase II designs. Statistics in Medicine, 20(6), 859-866. https://doi.org/10.1002/sim.721
- Blackwelder, W. C. (1982). "Proving the null hypothesis" in clinical trials. Controlled Clinical Trials, 3(4), 345-353. https://doi.org/10.1016/0197-2456(82)90024-1
- Bland, J. M., & Altman, D. G. (1986). Statistical methods for assessing agreement between two methods of clinical measurement. Lancet, 1(8476), 307-310. <https://doi.org/10.1016/s0140-6736%2886%2990837-8>
- Bonett, D. G. (2002). Sample size requirements for estimating intraclass correlations with desired precision. Statistics in Medicine, 21(9), 1331-1335. https://doi.org/10.1002/sim.1108
- Borm, G. F., Fransen, J., & Lemmens, W. A. (2007). A simple sample size formula for analysis of covariance in randomized clinical trials. Journal of Clinical Epidemiology, 60(12), 1234-1238. <https://doi.org/10.1016/j.jclinepi.2007.02.006>
- Buderer, N. M. (1996). Statistical methodology: I. Incorporating the prevalence of disease into the sample size calculation for sensitivity and specificity. Academic Emergency Medicine, 3(9), 895-900. <https://doi.org/10.1111/j.1553-2712.1996.tb03538.x>
- Chow, S.-C., Shao, J., & Wang, H. (2008). Sample size calculations in clinical research (2nd ed.). Chapman & Hall/CRC. <https://doi.org/10.1201/9781584889830>
- Clopper, C. J., & Pearson, E. S. (1934). The use of confidence or fiducial limits illustrated in the case of the binomial. Biometrika, 26(4), 404-413. <https://doi.org/10.1093/biomet/26.4.404>
- Cochran, W. G. (1977). Sampling techniques (3rd ed.). Wiley. <https://openlibrary.org/books/OL4534980M>
- Cohen, J. (1988). Statistical power analysis for the behavioral sciences (2nd ed.). Lawrence Erlbaum. <https://doi.org/10.4324/9780203771587>
- Connor, R. J. (1987). Sample size for testing differences in proportions for the paired-sample design. Biometrics, 43(1), 207-211. <https://doi.org/10.2307/2531961>
- Donner, A., & Eliasziw, M. (1992). A goodness-of-fit approach to inference procedures for the kappa statistic: Confidence interval construction, significance-testing and sample size estimation. Statistics in Medicine, 11(11), 1511-1519. <https://doi.org/10.1002/sim.4780111109>
- Donner, A., Birkett, N., & Buck, C. (1981). Randomization by cluster: Sample size requirements and analysis. American Journal of Epidemiology, 114(6), 906-914. https://doi.org/10.1093/oxfordjournals.aje.a113261
- Dupont, W. D. (1988). Power calculations for matched case-control studies. Biometrics, 44(4), 1157-1168. <https://doi.org/10.2307/2531743>
- Eldridge, S. M., Ashby, D., & Kerry, S. (2006). Sample size for cluster randomized trials: Effect of coefficient of variation of cluster size and analysis method. International Journal of Epidemiology, 35(5), 1292-1300. <https://doi.org/10.1093/ije/dyl129>
- Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A flexible statistical power analysis program for the social, behavioral, and biomedical sciences. Behavior Research Methods, 39(2), 175-191. <https://doi.org/10.3758/bf03193146>
- Fisher, R. A. (1921). On the "probable error" of a coefficient of correlation deduced from a small sample. Metron, 1, 3-32. <https://hdl.handle.net/2440/15169>
- Fleiss, J. L., Levin, B., & Paik, M. C. (2003). Statistical methods for rates and proportions (3rd ed.). Wiley. <https://doi.org/10.1002/0471445428>
- Fleiss, J. L., Tytun, A., & Ury, H. K. (1980). A simple approximation for calculating sample sizes for comparing independent proportions. Biometrics, 36(2), 343-346. <https://doi.org/10.2307/2529990>
- Freedman, L. S. (1982). Tables of the number of patients required in clinical trials using the logrank test. Statistics in Medicine, 1(2), 121-129. <https://doi.org/10.1002/sim.4780010204>
- Frison, L., & Pocock, S. J. (1992). Repeated measures in clinical trials: Analysis using mean summary statistics and its implications for design. Statistics in Medicine, 11(13), 1685-1704. <https://doi.org/10.1002/sim.4780111304>
- Hanley, J. A., & McNeil, B. J. (1982). The meaning and use of the area under a receiver operating characteristic (ROC) curve. Radiology, 143(1), 29-36. <https://doi.org/10.1148/radiology.143.1.7063747>
- Hemming, K., Girling, A. J., Sitch, A. J., Marsh, J., & Lilford, R. J. (2011). Sample size calculations for cluster randomised controlled trials with a fixed number of clusters. BMC Medical Research Methodology, 11, 102. <https://doi.org/10.1186/1471-2288-11-102>
- Hsieh, F. Y., & Lavori, P. W. (2000). Sample-size calculations for the Cox proportional hazards regression model with nonbinary covariates. Controlled Clinical Trials, 21(6), 552-560. https://doi.org/10.1016/s0197-2456(00)00104-5
- Hsieh, F. Y., Bloch, D. A., & Larsen, M. D. (1998). A simple method of sample size calculation for linear and logistic regression. Statistics in Medicine, 17(14), 1623-1634. <https://doi.org/10.1002/%28sici%291097-0258%2819980730%2917:14%3C1623::aid-sim871%3E3.0.co%3B2-s>
- Hussey, M. A., & Hughes, J. P. (2007). Design and analysis of stepped wedge cluster randomized trials. Contemporary Clinical Trials, 28(2), 182-191. <https://doi.org/10.1016/j.cct.2006.05.007>
- Julious, S. A. (2004). Sample sizes for clinical trials with normal data. Statistics in Medicine, 23(12), 1921-1986. https://doi.org/10.1002/sim.1783
- Kelsey, J. L., Whittemore, A. S., Evans, A. S., & Thompson, W. D. (1996). Methods in observational epidemiology (2nd ed.). Oxford University Press. <https://doi.org/10.1093/oso/9780195083774.001.0001>
- Lachin, J. M. (1981). Introduction to sample size determination and power analysis for clinical trials. Controlled Clinical Trials, 2(2), 93-113. <https://doi.org/10.1016/0197-2456%2881%2990001-5>
- Lehmann, E. L. (1975). Nonparametrics: Statistical methods based on ranks. Holden-Day. <https://openlibrary.org/books/OL4927562M>
- Lemeshow, S., & Taber, S. (1991). Lot quality assurance sampling: Single- and double-sampling plans. World Health Statistics Quarterly, 44(3), 115-132. <https://pubmed.ncbi.nlm.nih.gov/1949879/>
- Lemeshow, S., Hosmer, D. W., Klar, J., & Lwanga, S. K. (1990). Adequacy of sample size in health studies. Wiley. <https://digitallibrary.un.org/record/49698>
- Lwanga, S. K., & Lemeshow, S. (1991). Sample size determination in health studies: A practical manual. World Health Organization. <https://iris.who.int/handle/10665/40062>
- O'Neill, R. T. (1984). Sample sizes for estimation of the odds ratio in unmatched case-control studies. American Journal of Epidemiology, 120(1), 145-153. https://doi.org/10.1093/oxfordjournals.aje.a113863
- Riley, R. D., Ensor, J., Snell, K. I. E., Harrell, F. E., Martin, G. P., Reitsma, J. B., Moons, K. G. M., Collins, G., & van Smeden, M. (2020). Calculating the sample size required for developing a clinical prediction model. BMJ, 368, m441. https://doi.org/10.1136/bmj.m441
- Riley, R. D., Snell, K. I. E., Ensor, J., Burke, D. L., Harrell, F. E., Moons, K. G. M., & Collins, G. S. (2019). Minimum sample size for developing a multivariable prediction model: Part II - binary and time-to-event outcomes. Statistics in Medicine, 38(7), 1276-1296. https://doi.org/10.1002/sim.7992
- Schlesselman, J. J. (1982). Case-control studies: Design, conduct, analysis. Oxford University Press. <https://openlibrary.org/works/OL6437619W>
- Schoenfeld, D. A. (1983). Sample-size formula for the proportional-hazards regression model. Biometrics, 39(2), 499-503. <https://doi.org/10.2307/2531021>
- Senn, S. (2002). Cross-over trials in clinical research (2nd ed.). Wiley. <https://doi.org/10.1002/0470854596>
- Signorini, D. F. (1991). Sample size for Poisson regression. Biometrika, 78(2), 446-450. <https://doi.org/10.1093/biomet/78.2.446>
- Simon, R. (1989). Optimal two-stage designs for phase II clinical trials. Controlled Clinical Trials, 10(1), 1-10. https://doi.org/10.1016/0197-2456(89)90015-9
- Walter, S. D., Eliasziw, M., & Donner, A. (1998). Sample size and optimal designs for reliability studies. Statistics in Medicine, 17(1), 101-110. <https://doi.org/10.1002/%28sici%291097-0258%2819980115%2917:1%3C101::aid-sim727%3E3.0.co%3B2-e>
- Whitehead, J. (1993). Sample size calculations for ordered categorical data. Statistics in Medicine, 12(24), 2257-2271. https://doi.org/10.1002/sim.4780122404
- Wilson, E. B. (1927). Probable inference, the law of succession, and statistical inference. Journal of the American Statistical Association, 22(158), 209-212. <https://doi.org/10.1080/01621459.1927.10502953>
- Yamane, T. (1967). Statistics: An introductory analysis (2nd ed.). Harper and Row. <https://openlibrary.org/books/OL5538588M>

