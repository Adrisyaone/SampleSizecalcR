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
    hemming2018 = list(short = "Hemming et al., 2018",
      apa = "Hemming, K., Taljaard, M., McKenzie, J. E., Hooper, R., Copas, A., Thompson, J. A., Dixon-Woods, M., Aldcroft, A., Doussau, A., Grayling, M., Kristunas, C., Goldstein, C. E., Campbell, M. K., Girling, A., Eldridge, S., Campbell, M. J., Lilford, R. J., Weijer, C., Forbes, A. B., & Grimshaw, J. M. (2018). Reporting of stepped wedge cluster randomised trials: Extension of the CONSORT 2010 statement with explanation and elaboration. BMJ, 363, k1614.",
      vancouver = "Hemming K, Taljaard M, McKenzie JE, Hooper R, Copas A, Thompson JA, et al. Reporting of stepped wedge cluster randomised trials: extension of the CONSORT 2010 statement with explanation and elaboration. BMJ. 2018;363:k1614.")
  )
  r
}

.ref_text <- function(keys, style = c("apa", "vancouver", "short")) {
  style <- match.arg(style)
  keys <- unique(keys[!is.na(keys)])
  db <- .refs_db()
  keys <- keys[keys %in% names(db)]
  vapply(keys, function(k) db[[k]][[style]], character(1), USE.NAMES = FALSE)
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
  keys <- c(keys, "sscalc")
  out <- .ref_text(keys, style)
  pkg <- switch(style,
    short = paste0("sscalc ", .pkg_version()),
    apa = sprintf("sscalc: Sample size and power with manuscript-ready reporting (Version %s) [R package].", .pkg_version()),
    vancouver = sprintf("sscalc: sample size and power with manuscript-ready reporting [R package]. Version %s.", .pkg_version()))
  out <- c(out, pkg)
  if (style == "vancouver" && numbered) out <- paste0(seq_along(out), ". ", out)
  structure(out, class = c("ss_refs", "character"))
}

#' @export
print.ss_refs <- function(x, ...) {
  cat(paste0(unclass(x), collapse = "\n"), "\n")
  invisible(x)
}
