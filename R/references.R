# References ------------------------------------------------------------------

.refs_db <- function() {
  r <- list(
    lwanga1991 = list(short = "Lwanga & Lemeshow, 1991",
      apa = "Lwanga, S. K., & Lemeshow, S. (1991). Sample size determination in health studies: A practical manual. World Health Organization.",
      vancouver = "Lwanga SK, Lemeshow S. Sample size determination in health studies: a practical manual. Geneva: World Health Organization; 1991."),
    lemeshow1990 = list(short = "Lemeshow et al., 1990",
      apa = "Lemeshow, S., Hosmer, D. W., Klar, J., & Lwanga, S. K. (1990). Adequacy of sample size in health studies. Wiley.",
      vancouver = "Lemeshow S, Hosmer DW, Klar J, Lwanga SK. Adequacy of sample size in health studies. Chichester: Wiley; 1990."),
    fleiss2003 = list(short = "Fleiss et al., 2003",
      apa = "Fleiss, J. L., Levin, B., & Paik, M. C. (2003). Statistical methods for rates and proportions (3rd ed.). Wiley.",
      vancouver = "Fleiss JL, Levin B, Paik MC. Statistical methods for rates and proportions. 3rd ed. Hoboken: Wiley; 2003."),
    chow2008 = list(short = "Chow et al., 2008",
      apa = "Chow, S.-C., Shao, J., & Wang, H. (2008). Sample size calculations in clinical research (2nd ed.). Chapman & Hall/CRC.",
      vancouver = "Chow SC, Shao J, Wang H. Sample size calculations in clinical research. 2nd ed. Boca Raton: Chapman & Hall/CRC; 2008."),
    julious2023 = list(short = "Julious, 2023",
      apa = "Julious, S. A. (2023). Sample sizes for clinical trials (2nd ed.). Chapman & Hall/CRC.",
      vancouver = "Julious SA. Sample sizes for clinical trials. 2nd ed. Boca Raton: Chapman & Hall/CRC; 2023."),
    cohen1988 = list(short = "Cohen, 1988",
      apa = "Cohen, J. (1988). Statistical power analysis for the behavioral sciences (2nd ed.). Lawrence Erlbaum.",
      vancouver = "Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed. Hillsdale: Lawrence Erlbaum; 1988."),
    wilson1927 = list(short = "Wilson, 1927",
      apa = "Wilson, E. B. (1927). Probable inference, the law of succession, and statistical inference. Journal of the American Statistical Association, 22(158), 209-212.",
      vancouver = "Wilson EB. Probable inference, the law of succession, and statistical inference. J Am Stat Assoc. 1927;22(158):209-12."),
    clopper1934 = list(short = "Clopper & Pearson, 1934",
      apa = "Clopper, C. J., & Pearson, E. S. (1934). The use of confidence or fiducial limits illustrated in the case of the binomial. Biometrika, 26(4), 404-413.",
      vancouver = "Clopper CJ, Pearson ES. The use of confidence or fiducial limits illustrated in the case of the binomial. Biometrika. 1934;26(4):404-13."),
    yamane1967 = list(short = "Yamane, 1967",
      apa = "Yamane, T. (1967). Statistics: An introductory analysis (2nd ed.). Harper and Row.",
      vancouver = "Yamane T. Statistics: an introductory analysis. 2nd ed. New York: Harper and Row; 1967."),
    lachin1981 = list(short = "Lachin, 1981",
      apa = "Lachin, J. M. (1981). Introduction to sample size determination and power analysis for clinical trials. Controlled Clinical Trials, 2(2), 93-113.",
      vancouver = "Lachin JM. Introduction to sample size determination and power analysis for clinical trials. Control Clin Trials. 1981;2(2):93-113."),
    schoenfeld1983 = list(short = "Schoenfeld, 1983",
      apa = "Schoenfeld, D. A. (1983). Sample-size formula for the proportional-hazards regression model. Biometrics, 39(2), 499-503.",
      vancouver = "Schoenfeld DA. Sample-size formula for the proportional-hazards regression model. Biometrics. 1983;39(2):499-503."),
    freedman1982 = list(short = "Freedman, 1982",
      apa = "Freedman, L. S. (1982). Tables of the number of patients required in clinical trials using the logrank test. Statistics in Medicine, 1(2), 121-129.",
      vancouver = "Freedman LS. Tables of the number of patients required in clinical trials using the logrank test. Stat Med. 1982;1(2):121-9."),
    eldridge2006 = list(short = "Eldridge et al., 2006",
      apa = "Eldridge, S. M., Ashby, D., & Kerry, S. (2006). Sample size for cluster randomized trials: Effect of coefficient of variation of cluster size and analysis method. International Journal of Epidemiology, 35(5), 1292-1300.",
      vancouver = "Eldridge SM, Ashby D, Kerry S. Sample size for cluster randomized trials: effect of coefficient of variation of cluster size and analysis method. Int J Epidemiol. 2006;35(5):1292-300."),
    hemming2011 = list(short = "Hemming et al., 2011",
      apa = "Hemming, K., Girling, A. J., Sitch, A. J., Marsh, J., & Lilford, R. J. (2011). Sample size calculations for cluster randomised controlled trials with a fixed number of clusters. BMC Medical Research Methodology, 11, 102.",
      vancouver = "Hemming K, Girling AJ, Sitch AJ, Marsh J, Lilford RJ. Sample size calculations for cluster randomised controlled trials with a fixed number of clusters. BMC Med Res Methodol. 2011;11:102."),
    borm2007 = list(short = "Borm et al., 2007",
      apa = "Borm, G. F., Fransen, J., & Lemmens, W. A. (2007). A simple sample size formula for analysis of covariance in randomized clinical trials. Journal of Clinical Epidemiology, 60(12), 1234-1238.",
      vancouver = "Borm GF, Fransen J, Lemmens WA. A simple sample size formula for analysis of covariance in randomized clinical trials. J Clin Epidemiol. 2007;60(12):1234-8."),
    lachin1986 = list(short = "Lachin & Foulkes, 1986",
      apa = "Lachin, J. M., & Foulkes, M. A. (1986). Evaluation of sample size and power for analyses of survival with allowance for nonuniform patient entry, losses to follow-up, noncompliance, and stratification. Biometrics, 42(3), 507-519.",
      vancouver = "Lachin JM, Foulkes MA. Evaluation of sample size and power for analyses of survival with allowance for nonuniform patient entry, losses to follow-up, noncompliance, and stratification. Biometrics. 1986;42(3):507-19."),
    ohagan2001 = list(short = "O'Hagan & Stevens, 2001",
      apa = "O'Hagan, A., & Stevens, J. W. (2001). Bayesian assessment of sample size for clinical trials of cost-effectiveness. Medical Decision Making, 21(3), 219-230.",
      vancouver = "O'Hagan A, Stevens JW. Bayesian assessment of sample size for clinical trials of cost-effectiveness. Med Decis Making. 2001;21(3):219-30."),
    ohagan2005 = list(short = "O'Hagan et al., 2005",
      apa = "O'Hagan, A., Stevens, J. W., & Campbell, M. J. (2005). Assurance in clinical trial design. Pharmaceutical Statistics, 4(3), 187-201.",
      vancouver = "O'Hagan A, Stevens JW, Campbell MJ. Assurance in clinical trial design. Pharm Stat. 2005;4(3):187-201."),
    joseph1995 = list(short = "Joseph et al., 1995",
      apa = "Joseph, L., Wolfson, D. B., & du Berger, R. (1995). Sample size calculations for binomial proportions via highest posterior density intervals. Journal of the Royal Statistical Society: Series D, 44(2), 143-154.",
      vancouver = "Joseph L, Wolfson DB, du Berger R. Sample size calculations for binomial proportions via highest posterior density intervals. J R Stat Soc Ser D. 1995;44(2):143-54."),
    browne1995 = list(short = "Browne, 1995",
      apa = "Browne, R. H. (1995). On the use of a pilot sample for sample size determination. Statistics in Medicine, 14(17), 1933-1940.",
      vancouver = "Browne RH. On the use of a pilot sample for sample size determination. Stat Med. 1995;14(17):1933-40."),
    wan2014 = list(short = "Wan et al., 2014",
      apa = "Wan, X., Wang, W., Liu, J., & Tong, T. (2014). Estimating the sample mean and standard deviation from the sample size, median, range and/or interquartile range. BMC Medical Research Methodology, 14, 135.",
      vancouver = "Wan X, Wang W, Liu J, Tong T. Estimating the sample mean and standard deviation from the sample size, median, range and/or interquartile range. BMC Med Res Methodol. 2014;14:135."),
    schulz2010 = list(short = "Schulz et al., 2010",
      apa = "Schulz, K. F., Altman, D. G., & Moher, D. (2010). CONSORT 2010 statement: Updated guidelines for reporting parallel group randomised trials. BMJ, 340, c332.",
      vancouver = "Schulz KF, Altman DG, Moher D. CONSORT 2010 statement: updated guidelines for reporting parallel group randomised trials. BMJ. 2010;340:c332."),
    raudenbush1997 = list(short = "Raudenbush, 1997",
      apa = "Raudenbush, S. W. (1997). Statistical analysis and optimal design for cluster randomized trials. Psychological Methods, 2(2), 173-185.",
      vancouver = "Raudenbush SW. Statistical analysis and optimal design for cluster randomized trials. Psychol Methods. 1997;2(2):173-85."),
    nam1992 = list(short = "Nam, 1992",
      apa = "Nam, J. M. (1992). Sample size determination for case-control studies and the comparison of stratified and unstratified analyses. Biometrics, 48(2), 389-395.",
      vancouver = "Nam JM. Sample size determination for case-control studies and the comparison of stratified and unstratified analyses. Biometrics. 1992;48(2):389-95."),
    kelsey1996 = list(short = "Kelsey et al., 1996",
      apa = "Kelsey, J. L., Whittemore, A. S., Evans, A. S., & Thompson, W. D. (1996). Methods in observational epidemiology (2nd ed.). Oxford University Press.",
      vancouver = "Kelsey JL, Whittemore AS, Evans AS, Thompson WD. Methods in observational epidemiology. 2nd ed. New York: Oxford University Press; 1996."),
    buderer1996 = list(short = "Buderer, 1996",
      apa = "Buderer, N. M. (1996). Statistical methodology: I. Incorporating the prevalence of disease into the sample size calculation for sensitivity and specificity. Academic Emergency Medicine, 3(9), 895-900.",
      vancouver = "Buderer NM. Statistical methodology: I. Incorporating the prevalence of disease into the sample size calculation for sensitivity and specificity. Acad Emerg Med. 1996;3(9):895-900."),
    flahault2005 = list(short = "Flahault et al., 2005",
      apa = "Flahault, A., Cadilhac, M., & Thomas, G. (2005). Sample size calculation should be performed for design accuracy in diagnostic test studies. Journal of Clinical Epidemiology, 58(8), 859-862.",
      vancouver = "Flahault A, Cadilhac M, Thomas G. Sample size calculation should be performed for design accuracy in diagnostic test studies. J Clin Epidemiol. 2005;58(8):859-62."),
    hanley1982 = list(short = "Hanley & McNeil, 1982",
      apa = "Hanley, J. A., & McNeil, B. J. (1982). The meaning and use of the area under a receiver operating characteristic (ROC) curve. Radiology, 143(1), 29-36.",
      vancouver = "Hanley JA, McNeil BJ. The meaning and use of the area under a receiver operating characteristic (ROC) curve. Radiology. 1982;143(1):29-36."),
    donner1992 = list(short = "Donner & Eliasziw, 1992",
      apa = "Donner, A., & Eliasziw, M. (1992). A goodness-of-fit approach to inference procedures for the kappa statistic: Confidence interval construction, significance-testing and sample size estimation. Statistics in Medicine, 11(11), 1511-1519.",
      vancouver = "Donner A, Eliasziw M. A goodness-of-fit approach to inference procedures for the kappa statistic: confidence interval construction, significance-testing and sample size estimation. Stat Med. 1992;11(11):1511-9."),
    bossuyt2015 = list(short = "Bossuyt et al., 2015",
      apa = "Bossuyt, P. M., Reitsma, J. B., Bruns, D. E., Gatsonis, C. A., Glasziou, P. P., Irwig, L., Lijmer, J. G., Moher, D., Rennie, D., de Vet, H. C. W., Kressel, H. Y., Rifai, N., Golub, R. M., Altman, D. G., Hooft, L., Korevaar, D. A., & Cohen, J. F. (2015). STARD 2015: An updated list of essential items for reporting diagnostic accuracy studies. BMJ, 351, h5527.",
      vancouver = "Bossuyt PM, Reitsma JB, Bruns DE, Gatsonis CA, Glasziou PP, Irwig L, et al. STARD 2015: an updated list of essential items for reporting diagnostic accuracy studies. BMJ. 2015;351:h5527."),
    fisher1921 = list(short = "Fisher, 1921",
      apa = "Fisher, R. A. (1921). On the \"probable error\" of a coefficient of correlation deduced from a small sample. Metron, 1, 3-32.",
      vancouver = "Fisher RA. On the \"probable error\" of a coefficient of correlation deduced from a small sample. Metron. 1921;1:3-32."),
    faul2007 = list(short = "Faul et al., 2007",
      apa = "Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A flexible statistical power analysis program for the social, behavioral, and biomedical sciences. Behavior Research Methods, 39(2), 175-191.",
      vancouver = "Faul F, Erdfelder E, Lang AG, Buchner A. G*Power 3: a flexible statistical power analysis program for the social, behavioral, and biomedical sciences. Behav Res Methods. 2007;39(2):175-91."),
    faul2009 = list(short = "Faul et al., 2009",
      apa = "Faul, F., Erdfelder, E., Buchner, A., & Lang, A.-G. (2009). Statistical power analyses using G*Power 3.1: Tests for correlation and regression analyses. Behavior Research Methods, 41(4), 1149-1160.",
      vancouver = "Faul F, Erdfelder E, Buchner A, Lang AG. Statistical power analyses using G*Power 3.1: tests for correlation and regression analyses. Behav Res Methods. 2009;41(4):1149-60."),
    hsieh1998 = list(short = "Hsieh et al., 1998",
      apa = "Hsieh, F. Y., Bloch, D. A., & Larsen, M. D. (1998). A simple method of sample size calculation for linear and logistic regression. Statistics in Medicine, 17(14), 1623-1634.",
      vancouver = "Hsieh FY, Bloch DA, Larsen MD. A simple method of sample size calculation for linear and logistic regression. Stat Med. 1998;17(14):1623-34."),
    connor1987 = list(short = "Connor, 1987",
      apa = "Connor, R. J. (1987). Sample size for testing differences in proportions for the paired-sample design. Biometrics, 43(1), 207-211.",
      vancouver = "Connor RJ. Sample size for testing differences in proportions for the paired-sample design. Biometrics. 1987;43(1):207-11."),
    lehmann1975 = list(short = "Lehmann, 1975",
      apa = "Lehmann, E. L. (1975). Nonparametrics: Statistical methods based on ranks. Holden-Day.",
      vancouver = "Lehmann EL. Nonparametrics: statistical methods based on ranks. San Francisco: Holden-Day; 1975."),
    dupont1988 = list(short = "Dupont, 1988",
      apa = "Dupont, W. D. (1988). Power calculations for matched case-control studies. Biometrics, 44(4), 1157-1168.",
      vancouver = "Dupont WD. Power calculations for matched case-control studies. Biometrics. 1988;44(4):1157-68."),
    frison1992 = list(short = "Frison & Pocock, 1992",
      apa = "Frison, L., & Pocock, S. J. (1992). Repeated measures in clinical trials: Analysis using mean summary statistics and its implications for design. Statistics in Medicine, 11(13), 1685-1704.",
      vancouver = "Frison L, Pocock SJ. Repeated measures in clinical trials: analysis using mean summary statistics and its implications for design. Stat Med. 1992;11(13):1685-704."),
    hussey2007 = list(short = "Hussey & Hughes, 2007",
      apa = "Hussey, M. A., & Hughes, J. P. (2007). Design and analysis of stepped wedge cluster randomized trials. Contemporary Clinical Trials, 28(2), 182-191.",
      vancouver = "Hussey MA, Hughes JP. Design and analysis of stepped wedge cluster randomized trials. Contemp Clin Trials. 2007;28(2):182-91."),
    senn2002 = list(short = "Senn, 2002",
      apa = "Senn, S. (2002). Cross-over trials in clinical research (2nd ed.). Wiley.",
      vancouver = "Senn S. Cross-over trials in clinical research. 2nd ed. Chichester: Wiley; 2002."),
    cochran1977 = list(short = "Cochran, 1977",
      apa = "Cochran, W. G. (1977). Sampling techniques (3rd ed.). Wiley.",
      vancouver = "Cochran WG. Sampling techniques. 3rd ed. New York: Wiley; 1977."),
    fleiss1980 = list(short = "Fleiss et al., 1980",
      apa = "Fleiss, J. L., Tytun, A., & Ury, H. K. (1980). A simple approximation for calculating sample sizes for comparing independent proportions. Biometrics, 36(2), 343-346.",
      vancouver = "Fleiss JL, Tytun A, Ury HK. A simple approximation for calculating sample sizes for comparing independent proportions. Biometrics. 1980;36(2):343-6."),
    schlesselman1982 = list(short = "Schlesselman, 1982",
      apa = "Schlesselman, J. J. (1982). Case-control studies: Design, conduct, analysis. Oxford University Press.",
      vancouver = "Schlesselman JJ. Case-control studies: design, conduct, analysis. New York: Oxford University Press; 1982."),
    oneill1984 = list(short = "O'Neill, 1984",
      apa = "O'Neill, R. T. (1984). Sample sizes for estimation of the odds ratio in unmatched case-control studies. American Journal of Epidemiology, 120(1), 145-153. https://doi.org/10.1093/oxfordjournals.aje.a113863",
      vancouver = "O'Neill RT. Sample sizes for estimation of the odds ratio in unmatched case-control studies. Am J Epidemiol. 1984;120(1):145-53."),
    lemeshow1991 = list(short = "Lemeshow & Taber, 1991",
      apa = "Lemeshow, S., & Taber, S. (1991). Lot quality assurance sampling: Single- and double-sampling plans. World Health Statistics Quarterly, 44(3), 115-132.",
      vancouver = "Lemeshow S, Taber S. Lot quality assurance sampling: single- and double-sampling plans. World Health Stat Q. 1991;44(3):115-32."),
    blackwelder1982 = list(short = "Blackwelder, 1982",
      apa = "Blackwelder, W. C. (1982). \"Proving the null hypothesis\" in clinical trials. Controlled Clinical Trials, 3(4), 345-353. https://doi.org/10.1016/0197-2456(82)90024-1",
      vancouver = "Blackwelder WC. \"Proving the null hypothesis\" in clinical trials. Control Clin Trials. 1982;3(4):345-53."),
    julious2004 = list(short = "Julious, 2004",
      apa = "Julious, S. A. (2004). Sample sizes for clinical trials with normal data. Statistics in Medicine, 23(12), 1921-1986. https://doi.org/10.1002/sim.1783",
      vancouver = "Julious SA. Sample sizes for clinical trials with normal data. Stat Med. 2004;23(12):1921-86."),
    donner1981 = list(short = "Donner et al., 1981",
      apa = "Donner, A., Birkett, N., & Buck, C. (1981). Randomization by cluster: Sample size requirements and analysis. American Journal of Epidemiology, 114(6), 906-914. https://doi.org/10.1093/oxfordjournals.aje.a113261",
      vancouver = "Donner A, Birkett N, Buck C. Randomization by cluster: sample size requirements and analysis. Am J Epidemiol. 1981;114(6):906-14."),
    signorini1991 = list(short = "Signorini, 1991",
      apa = "Signorini, D. F. (1991). Sample size for Poisson regression. Biometrika, 78(2), 446-450.",
      vancouver = "Signorini DF. Sample size for Poisson regression. Biometrika. 1991;78(2):446-50."),
    hsieh2000 = list(short = "Hsieh & Lavori, 2000",
      apa = "Hsieh, F. Y., & Lavori, P. W. (2000). Sample-size calculations for the Cox proportional hazards regression model with nonbinary covariates. Controlled Clinical Trials, 21(6), 552-560. https://doi.org/10.1016/s0197-2456(00)00104-5",
      vancouver = "Hsieh FY, Lavori PW. Sample-size calculations for the Cox proportional hazards regression model with nonbinary covariates. Control Clin Trials. 2000;21(6):552-60."),
    whitehead1993 = list(short = "Whitehead, 1993",
      apa = "Whitehead, J. (1993). Sample size calculations for ordered categorical data. Statistics in Medicine, 12(24), 2257-2271. https://doi.org/10.1002/sim.4780122404",
      vancouver = "Whitehead J. Sample size calculations for ordered categorical data. Stat Med. 1993;12(24):2257-71."),
    riley2019 = list(short = "Riley et al., 2019",
      apa = "Riley, R. D., Snell, K. I. E., Ensor, J., Burke, D. L., Harrell, F. E., Moons, K. G. M., & Collins, G. S. (2019). Minimum sample size for developing a multivariable prediction model: Part II - binary and time-to-event outcomes. Statistics in Medicine, 38(7), 1276-1296. https://doi.org/10.1002/sim.7992",
      vancouver = "Riley RD, Snell KIE, Ensor J, Burke DL, Harrell FE, Moons KGM, et al. Minimum sample size for developing a multivariable prediction model: PART II - binary and time-to-event outcomes. Stat Med. 2019;38(7):1276-96."),
    riley2020 = list(short = "Riley et al., 2020",
      apa = "Riley, R. D., Ensor, J., Snell, K. I. E., Harrell, F. E., Martin, G. P., Reitsma, J. B., Moons, K. G. M., Collins, G., & van Smeden, M. (2020). Calculating the sample size required for developing a clinical prediction model. BMJ, 368, m441. https://doi.org/10.1136/bmj.m441",
      vancouver = "Riley RD, Ensor J, Snell KIE, Harrell FE, Martin GP, Reitsma JB, et al. Calculating the sample size required for developing a clinical prediction model. BMJ. 2020;368:m441."),
    ahern2001 = list(short = "A'Hern, 2001",
      apa = "A'Hern, R. P. (2001). Sample size tables for exact single-stage phase II designs. Statistics in Medicine, 20(6), 859-866. https://doi.org/10.1002/sim.721",
      vancouver = "A'Hern RP. Sample size tables for exact single-stage phase II designs. Stat Med. 2001;20(6):859-66."),
    simon1989 = list(short = "Simon, 1989",
      apa = "Simon, R. (1989). Optimal two-stage designs for phase II clinical trials. Controlled Clinical Trials, 10(1), 1-10. https://doi.org/10.1016/0197-2456(89)90015-9",
      vancouver = "Simon R. Optimal two-stage designs for phase II clinical trials. Control Clin Trials. 1989;10(1):1-10."),
    walter1998 = list(short = "Walter et al., 1998",
      apa = "Walter, S. D., Eliasziw, M., & Donner, A. (1998). Sample size and optimal designs for reliability studies. Statistics in Medicine, 17(1), 101-110.",
      vancouver = "Walter SD, Eliasziw M, Donner A. Sample size and optimal designs for reliability studies. Stat Med. 1998;17(1):101-10."),
    bonett2002 = list(short = "Bonett, 2002",
      apa = "Bonett, D. G. (2002). Sample size requirements for estimating intraclass correlations with desired precision. Statistics in Medicine, 21(9), 1331-1335. https://doi.org/10.1002/sim.1108",
      vancouver = "Bonett DG. Sample size requirements for estimating intraclass correlations with desired precision. Stat Med. 2002;21(9):1331-5."),
    bland1986 = list(short = "Bland & Altman, 1986",
      apa = "Bland, J. M., & Altman, D. G. (1986). Statistical methods for assessing agreement between two methods of clinical measurement. Lancet, 1(8476), 307-310.",
      vancouver = "Bland JM, Altman DG. Statistical methods for assessing agreement between two methods of clinical measurement. Lancet. 1986;1(8476):307-10."),
    hemming2018 = list(short = "Hemming et al., 2018",
      apa = "Hemming, K., Taljaard, M., McKenzie, J. E., Hooper, R., Copas, A., Thompson, J. A., Dixon-Woods, M., Aldcroft, A., Doussau, A., Grayling, M., Kristunas, C., Goldstein, C. E., Campbell, M. K., Girling, A., Eldridge, S., Campbell, M. J., Lilford, R. J., Weijer, C., Forbes, A. B., & Grimshaw, J. M. (2018). Reporting of stepped wedge cluster randomised trials: Extension of the CONSORT 2010 statement with explanation and elaboration. BMJ, 363, k1614.",
      vancouver = "Hemming K, Taljaard M, McKenzie JE, Hooper R, Copas A, Thompson JA, et al. Reporting of stepped wedge cluster randomised trials: extension of the CONSORT 2010 statement with explanation and elaboration. BMJ. 2018;363:k1614.")
  )
  urls <- .refs_urls()
  for (k in names(r)) r[[k]]$url <- if (k %in% names(urls)) unname(urls[[k]]) else NA_character_
  r
}

# Where each reference can be read: its DOI at doi.org, or, for a book, report or
# paper without a DOI, a stable record of it (WHO IRIS, PubMed, a library handle,
# Open Library's record of that edition). Each DOI was checked against Crossref's
# record of the work (title, first author, year); characters that would break a
# link in Markdown or Rd are percent-encoded.
.refs_urls <- function() {
  c(
    lwanga1991 = "https://iris.who.int/handle/10665/40062",
    lemeshow1990 = "https://digitallibrary.un.org/record/49698",
    fleiss2003 = "https://doi.org/10.1002/0471445428",
    chow2008 = "https://doi.org/10.1201/9781584889830",
    julious2023 = "https://doi.org/10.1201/9780429503658",
    cohen1988 = "https://doi.org/10.4324/9780203771587",
    wilson1927 = "https://doi.org/10.1080/01621459.1927.10502953",
    clopper1934 = "https://doi.org/10.1093/biomet/26.4.404",
    yamane1967 = "https://openlibrary.org/books/OL5538588M",
    lachin1981 = "https://doi.org/10.1016/0197-2456%2881%2990001-5",
    schoenfeld1983 = "https://doi.org/10.2307/2531021",
    freedman1982 = "https://doi.org/10.1002/sim.4780010204",
    eldridge2006 = "https://doi.org/10.1093/ije/dyl129",
    hemming2011 = "https://doi.org/10.1186/1471-2288-11-102",
    borm2007 = "https://doi.org/10.1016/j.jclinepi.2007.02.006",
    lachin1986 = "https://doi.org/10.2307/2531201",
    ohagan2001 = "https://doi.org/10.1177/02729890122062514",
    ohagan2005 = "https://doi.org/10.1002/pst.175",
    joseph1995 = "https://doi.org/10.2307/2348439",
    browne1995 = "https://doi.org/10.1002/sim.4780141709",
    wan2014 = "https://doi.org/10.1186/1471-2288-14-135",
    schulz2010 = "https://doi.org/10.1136/bmj.c332",
    raudenbush1997 = "https://doi.org/10.1037/1082-989x.2.2.173",
    nam1992 = "https://doi.org/10.2307/2532298",
    kelsey1996 = "https://doi.org/10.1093/oso/9780195083774.001.0001",
    buderer1996 = "https://doi.org/10.1111/j.1553-2712.1996.tb03538.x",
    flahault2005 = "https://doi.org/10.1016/j.jclinepi.2004.12.009",
    hanley1982 = "https://doi.org/10.1148/radiology.143.1.7063747",
    donner1992 = "https://doi.org/10.1002/sim.4780111109",
    bossuyt2015 = "https://doi.org/10.1136/bmj.h5527",
    fisher1921 = "https://hdl.handle.net/2440/15169",
    faul2007 = "https://doi.org/10.3758/bf03193146",
    faul2009 = "https://doi.org/10.3758/brm.41.4.1149",
    hsieh1998 = "https://doi.org/10.1002/%28sici%291097-0258%2819980730%2917:14%3C1623::aid-sim871%3E3.0.co%3B2-s",
    connor1987 = "https://doi.org/10.2307/2531961",
    lehmann1975 = "https://openlibrary.org/books/OL4927562M",
    dupont1988 = "https://doi.org/10.2307/2531743",
    frison1992 = "https://doi.org/10.1002/sim.4780111304",
    hussey2007 = "https://doi.org/10.1016/j.cct.2006.05.007",
    senn2002 = "https://doi.org/10.1002/0470854596",
    cochran1977 = "https://openlibrary.org/books/OL4534980M",
    fleiss1980 = "https://doi.org/10.2307/2529990",
    schlesselman1982 = "https://openlibrary.org/works/OL6437619W",
    oneill1984 = "https://doi.org/10.1093/oxfordjournals.aje.a113863",
    lemeshow1991 = "https://pubmed.ncbi.nlm.nih.gov/1949879/",
    blackwelder1982 = "https://doi.org/10.1016/0197-2456%2882%2990024-1",
    julious2004 = "https://doi.org/10.1002/sim.1783",
    donner1981 = "https://doi.org/10.1093/oxfordjournals.aje.a113261",
    signorini1991 = "https://doi.org/10.1093/biomet/78.2.446",
    hsieh2000 = "https://doi.org/10.1016/s0197-2456%2800%2900104-5",
    whitehead1993 = "https://doi.org/10.1002/sim.4780122404",
    riley2019 = "https://doi.org/10.1002/sim.7992",
    riley2020 = "https://doi.org/10.1136/bmj.m441",
    ahern2001 = "https://doi.org/10.1002/sim.721",
    simon1989 = "https://doi.org/10.1016/0197-2456%2889%2990015-9",
    walter1998 = "https://doi.org/10.1002/%28sici%291097-0258%2819980115%2917:1%3C101::aid-sim727%3E3.0.co%3B2-e",
    bonett2002 = "https://doi.org/10.1002/sim.1108",
    bland1986 = "https://doi.org/10.1016/s0140-6736%2886%2990837-8",
    hemming2018 = "https://doi.org/10.1136/bmj.k1614"
  )
}

.ref_keys <- function(keys, db = .refs_db()) {
  keys <- unique(keys[!is.na(keys)])
  keys[keys %in% names(db)]
}

.ref_text <- function(keys, style = c("apa", "vancouver", "short")) {
  style <- match.arg(style)
  db <- .refs_db()
  keys <- .ref_keys(keys, db)
  vapply(keys, function(k) db[[k]][[style]], character(1), USE.NAMES = FALSE)
}

# The link of each reference (NA where there is none)
.ref_url <- function(keys) {
  db <- .refs_db()
  keys <- .ref_keys(keys, db)
  vapply(keys, function(k) db[[k]]$url %||% NA_character_, character(1), USE.NAMES = FALSE)
}

# References with their links, for the Source line of a formula: Markdown
# [text](url), Rd \href{url}{text}, LaTeX \href{url}{text}, or plain text with the
# link in angle brackets (which most consoles and editors make clickable).
.ref_link <- function(keys, style = c("short", "apa", "vancouver"), format = c("text", "markdown", "rd", "latex")) {
  style <- match.arg(style)
  format <- match.arg(format)
  txt <- .ref_text(keys, style)
  if (!length(txt)) return(character())
  url <- .ref_url(keys)
  has <- !is.na(url)
  esc_pct <- function(s) gsub("%", "\\%", s, fixed = TRUE)
  out <- switch(format,
    text = paste0(txt, " <", url, ">"),
    markdown = paste0("[", gsub("([][])", "\\\\\\1", txt), "](", url, ")"),
    # Rd: the DOI unencoded, so the link holds no % (roxygen's Markdown escapes %
    # itself, and a second escape would break the help page); none of these
    # links holds a brace or a backslash
    rd = paste0("\\href{", vapply(url, function(u) if (is.na(u)) u else utils::URLdecode(u), "", USE.NAMES = FALSE), "}{", txt, "}"),
    latex = paste0("\\href{", esc_pct(url), "}{", gsub("([&%#_$])", "\\\\\\1", txt), "}"))
  out[!has] <- txt[!has]
  out
}

# Full APA references in alphabetical order, each ending in its link, for the
# reference list of FORMULAS.md and the formulas vignette
.ref_list_markdown <- function(keys) {
  txt <- .ref_text(keys, "apa")
  url <- .ref_url(keys)
  add <- !is.na(url) & !grepl("https://doi.org/", txt, fixed = TRUE)
  txt[add] <- paste0(txt[add], " <", url[add], ">")
  sort(txt)
}

#' References for the formulas a result used
#'
#' @param x An `ss` object, a list of them, or a character vector of
#'   reference keys.
#' @param style `"vancouver"`, `"apa"` or `"short"` (author, year).
#' @param numbered Number the Vancouver list?
#' @return A character vector of formatted references (printed as a list).
#' @examples
#' ss_cite(ss_casecontrol(or = 2, p0 = 0.3))
#' ss_cite(ss_casecontrol(or = 2, p0 = 0.3), style = "apa")
#' @export
ss_cite <- function(x, style = c("vancouver", "apa", "short"), numbered = TRUE) {
  style <- match.arg(style)
  keys <- if (is_ss(x)) x$refs else if (is.list(x)) unlist(lapply(x, function(o) o$refs)) else x
  keys <- c(keys, "SampleSizeCalcR")
  out <- .ref_text(keys, style)
  pkg <- switch(style,
    short = paste0("SampleSizeCalcR ", .pkg_version()),
    apa = sprintf("Adhikari, B. (2026). SampleSizeCalcR: Sample size and power with manuscript-ready reporting (Version %s) [R package]. https://github.com/Adrisyaone", .pkg_version()),
    vancouver = sprintf("Adhikari B. SampleSizeCalcR: sample size and power with manuscript-ready reporting [R package]. Version %s. 2026. Available from: https://github.com/Adrisyaone", .pkg_version()))
  out <- c(out, pkg)
  if (style == "vancouver" && numbered) out <- paste0(seq_along(out), ". ", out)
  structure(out, class = c("ss_refs", "character"))
}

#' @export
print.ss_refs <- function(x, ...) {
  cat(paste0(unclass(x), collapse = "\n"), "\n")
  invisible(x)
}
