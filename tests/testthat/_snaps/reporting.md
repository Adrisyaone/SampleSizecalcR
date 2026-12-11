# generated paragraphs are stable

    Code
      cat(ss_write(ss_prevalence(p = 0.2, d = 0.05, deff = 2, nonresponse = 0.1),
      outcome = "tuberculosis", population = "children under five", source = "the 2019 survey",
      software = FALSE))
    Output
      The sample size was calculated to estimate the prevalence of tuberculosis in children under five with an absolute precision of +/-5 percentage points at a 95% confidence level, assuming an expected prevalence of 20% (based on the 2019 survey). Using the formula for a single proportion (Lwanga & Lemeshow, 1991), 246 participants were required. To allow for the cluster sampling design (design effect 2), this was increased to 492 participants. Allowing for 10% non-response, the target sample size was 547 participants.

---

    Code
      cat(ss_write(ss_casecontrol(or = 2, p0 = 0.3, ratio = 2), outcome = "TB",
      exposure = "smoking", software = FALSE))
    Output
      The sample size was calculated for an unmatched case-control study of smoking and TB. Assuming that 30% of controls are exposed [source of the 30% estimate], which implies 46.2% among cases, 105 cases and 209 controls (314 in total) were required to detect an odds ratio of 2 with 80% power using a two-sided test at the 5% significance level (Fleiss et al., 2003).

---

    Code
      cat(ss_write(ss_rct_continuous(delta = 5, sd = 12, analysis = "ancova", rho = 0.5),
      outcome = "systolic blood pressure", software = FALSE))
    Output
      The sample size was calculated for a two-arm, parallel-group superiority trial with 1:1 allocation. To detect a difference in mean systolic blood pressure of 5 between [intervention] and [control], assuming a standard deviation of 12 [source of the 12 estimate], with analysis of covariance adjusting for the baseline value (assumed baseline-outcome correlation 0.5), 69 participants per arm (138 in total) were required for 80% power using a two-sided t-test at the 5% significance level (Chow et al., 2008).

---

    Code
      cat(ss_write(ss_rct_cluster(ss_rct_binary(p_control = 0.3, p_treatment = 0.2),
      cluster_size = 25, icc = 0.02), cluster_unit = "village", software = FALSE))
    Output
      The sample size was calculated for a two-arm, parallel-group superiority trial with 1:1 allocation. Assuming an [outcome] rate of 30% with [control] [source of the 30% estimate] and 20% with [intervention], 294 participants per arm (588 in total) were required to detect this difference of 10 percentage points with 80% power, using a two-sided test at the 5% significance level (Fleiss et al., 2003). To allow for clustering by village (intracluster correlation coefficient 0.02, mean cluster size 25; design effect 1.48), this was increased to 450 participants per arm (900 in total), which is 18 villages of 25 per arm.

