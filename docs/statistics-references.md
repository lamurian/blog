# References for the statistics course

For whoever writes a chapter of `content/lectures/statistics/`. The outline and the data
are in [lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from CrossRef, and
OpenAlex marks none as retracted. We did **not** read the papers, unless a note says so.
Read the part that a chapter cites, or cite the paper only for what its abstract says or
for the idea it is known for. "Open" is what OpenAlex says. CrossRef gives a year of first
appearance, which can be one before the year of the volume.

## Textbooks

We saw the contents of the first six, not all pages, so cite them as further reading only.

- Cetinkaya-Rundel, M., & Hardin, J. *Introduction to Modern Statistics*.
  <https://openintro-ims.netlify.app/> Simulation before formula.
  Chapters `variation` to `multiplicity`.
- Harrell, F. E., & Slaughter, J. C. *Biostatistics for Biomedical Research*.
  <https://hbiostat.org/bbr/> Chapters `linear-model` to `selection`.
- Hyndman, R. J., & Athanasopoulos, G. *Forecasting: Principles and Practice* (3rd ed.).
  <https://otexts.com/fpp3/> Chapter `time`.
- Johnson, A. A., Ott, M. Q., & Dogucu, M. *Bayes Rules! An Introduction to Applied Bayesian
  Modeling*. <https://www.bayesrulesbook.com/> Chapter `bayes`.
- van Buuren, S. *Flexible Imputation of Missing Data* (2nd ed.).
  <https://stefvanbuuren.name/fimd/> Chapter `missing`.
- Hernán, M. A., & Robins, J. M. *Causal Inference: What If*.
  <https://miguelhernan.org/whatifbook> The source of `nhefs.csv`. Its weighted answer, about
  3.4 kg, is ours too. Chapter `causal`.
- Gelman, A., Hill, J., & Vehtari, A. (2020). *Regression and Other Stories*. Cambridge
  University Press. <https://avehtari.github.io/ROS-Examples/> Chapters `power`, `linear-model`.
- Harrell, F. E. (2015). *Regression Modeling Strategies* (2nd ed.). Springer.
  <https://doi.org/10.1007/978-3-319-19425-7> Chapters `curves`, `selection`.

The guidance of the STRATOS initiative, for whoever analyses observational data:
<https://www.stratos-initiative.org/en/publications>.

## Where experts disagree

- **P-values.** Keep them with care (Wasserstein and Lazar, Greenland et al.), or do without.
- **Adjusting for many tests.** Always, or only where one decision rests on several tests
  (Bender and Lange).
- **Choosing variables from the data.** Avoid it (Harrell), or do it and show how unstable it
  is (Heinze et al.).
- **Estimating equations or mixed models.** They answer different questions (Hubbard et al.).
- **Competing risks.** Hazards for each cause, or for the cumulative incidence: report both
  (Latouche et al.).
- **Priors.** A help that is written down, or a door for opinion: show what another prior does.

## 1. `variation`

- Wild, C. J., & Pfannkuch, M. (1999). Statistical Thinking in Empirical Enquiry.
  *International Statistical Review*, 67(3), 223-248.
  <https://doi.org/10.1111/j.1751-5823.1999.tb00442.x>
- Kass, R. E., et al. (2016). Ten Simple Rules for Effective Statistical Practice. *PLOS
  Computational Biology*, 12(6), e1004961. <https://doi.org/10.1371/journal.pcbi.1004961>
  Open.

## 2. `probability`

- Diaconis, P., & Mosteller, F. (1989). Methods for Studying Coincidences. *Journal of the
  American Statistical Association*, 84(408), 853-861.
  <https://doi.org/10.1080/01621459.1989.10478847>
- Tversky, A., & Kahneman, D. (1974). Judgment under Uncertainty: Heuristics and Biases.
  *Science*, 185(4157), 1124-1131. <https://doi.org/10.1126/science.185.4157.1124>

## 3. `distributions`

- Limpert, E., Stahel, W. A., & Abbt, M. (2001). Log-normal Distributions across the
  Sciences: Keys and Clues. *BioScience*, 51(5), 341.
  <https://doi.org/10.1641/0006-3568(2001)051[0341:LNDATS]2.0.CO;2>
- Wilk, M. B., & Gnanadesikan, R. (1968). Probability plotting methods for the analysis of
  data. *Biometrika*, 55(1), 1-17. <https://doi.org/10.1093/biomet/55.1.1>
- Limpert, E., & Stahel, W. A. (2011). Problems with Using the Normal Distribution – and
  Ways to Improve Quality and Efficiency of Data Analysis. *PLoS ONE*, 6(7), e21403.
  <https://doi.org/10.1371/journal.pone.0021403> Open.

## 4. `estimation`

- Ratcliff, R. (1993). Methods for dealing with reaction time outliers. *Psychological
  Bulletin*, 114(3), 510-532. <https://doi.org/10.1037/0033-2909.114.3.510>
- Whelan, R. (2008). Effective Analysis of Reaction Time Data. *The Psychological Record*,
  58(3), 475-482. <https://doi.org/10.1007/BF03395630>
- Huber, P. J. (1964). Robust Estimation of a Location Parameter. *The Annals of
  Mathematical Statistics*, 35(1), 73-101. <https://doi.org/10.1214/aoms/1177703732> Open.

## 5. `likelihood`

- Fisher, R. A. (1922). On the mathematical foundations of theoretical statistics.
  *Philosophical Transactions of the Royal Society of London. Series A, Containing Papers
  of a Mathematical or Physical Character*, 222(594-604), 309-368.
  <https://doi.org/10.1098/rsta.1922.0009> Open.
- Etz, A. (2018). Introduction to the Concept of Likelihood and Its Applications.
  *Advances in Methods and Practices in Psychological Science*, 1(1), 60-69.
  <https://doi.org/10.1177/2515245917744314> Open.
- Wilson, E. B. (1927). Probable Inference, the Law of Succession, and Statistical
  Inference. *Journal of the American Statistical Association*, 22(158), 209-212.
  <https://doi.org/10.1080/01621459.1927.10502953>
- Agresti, A., & Coull, B. A. (1998). Approximate is Better than “Exact” for Interval
  Estimation of Binomial Proportions. *The American Statistician*, 52(2), 119-126.
  <https://doi.org/10.1080/00031305.1998.10480550>

## 6. `bootstrap`

- Efron, B. (1979). Bootstrap Methods: Another Look at the Jackknife. *The Annals of
  Statistics*, 7(1), 1-26. <https://doi.org/10.1214/aos/1176344552> Open.
- DiCiccio, T. J., & Efron, B. (1996). Bootstrap confidence intervals. *Statistical
  Science*, 11(3), 189-228. <https://doi.org/10.1214/ss/1032280214> Open.
- Hesterberg, T. C. (2015). What Teachers Should Know About the Bootstrap: Resampling in
  the Undergraduate Statistics Curriculum. *The American Statistician*, 69(4), 371-386.
  <https://doi.org/10.1080/00031305.2015.1089789> Open.
- Bland, J. M., & Altman, D. G. (2015). Statistics Notes: Bootstrap resampling methods.
  *BMJ*, 350, h2622. <https://doi.org/10.1136/bmj.h2622> Open.

## 7. `power`

- Gelman, A., & Carlin, J. (2014). Beyond Power Calculations. *Perspectives on
  Psychological Science*, 9(6), 641-651. <https://doi.org/10.1177/1745691614551642>
- Cook, J. A., et al. (2018). DELTA2 guidance on choosing the target difference and
  undertaking and reporting the sample size calculation for a randomised controlled trial.
  *BMJ*, k3750. <https://doi.org/10.1136/bmj.k3750> Open.
- Arnold, B. F., et al. (2011). Simulation methods to estimate design power: an overview
  for applied research. *BMC Medical Research Methodology*, 11(1), 94.
  <https://doi.org/10.1186/1471-2288-11-94> Open.
- Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation studies to
  evaluate statistical methods. *Statistics in Medicine*, 38(11), 2074-2102.
  <https://doi.org/10.1002/sim.8086> Open.

## 8. `design`

- ISIS-2 Collaborative Group (1988). Randomised trial of intravenous streptokinase, oral
  aspirin, both, or neither among 17,187 cases of suspected acute myocardial infarction:
  ISIS-2. *The Lancet*, 332(8607), 349-360.
  <https://doi.org/10.1016/S0140-6736(88)92833-4> *Abstract read*: the four groups, the
  odds reductions.
- Kahan, B. C., et al. (2023). Reporting of Factorial Randomized Trials. *JAMA*, 330(21),
  2106. <https://doi.org/10.1001/jama.2023.19793> Open.
- Dwan, K., et al. (2019). CONSORT 2010 statement: extension to randomised crossover
  trials. *BMJ*, l4378. <https://doi.org/10.1136/bmj.l4378> Open.
- Schulz, K. F., & Grimes, D. A. (2002). Allocation concealment in randomised trials:
  defending against deciphering. *The Lancet*, 359(9306), 614-618.
  <https://doi.org/10.1016/S0140-6736(02)07750-4>

## 9. `multiplicity`

- Benjamini, Y., & Hochberg, Y. (1995). Controlling the False Discovery Rate: A Practical
  and Powerful Approach to Multiple Testing. *Journal of the Royal Statistical Society
  Series B: Statistical Methodology*, 57(1), 289-300.
  <https://doi.org/10.1111/j.2517-6161.1995.tb02031.x>
- Pocock, S. J. (1977). Group sequential methods in the design and analysis of clinical
  trials. *Biometrika*, 64(2), 191-199. <https://doi.org/10.1093/biomet/64.2.191>
- O'Brien, P. C., & Fleming, T. R. (1979). A Multiple Testing Procedure for Clinical
  Trials. *Biometrics*, 35(3), 549. <https://doi.org/10.2307/2530245>
- Demets, D. L., & Lan, K. K. G. (1994). Interim analysis: The alpha spending function
  approach. *Statistics in Medicine*, 13(13-14), 1341-1352.
  <https://doi.org/10.1002/sim.4780131308>
- Rothwell, P. M. (2005). Subgroup analysis in randomised controlled trials: importance,
  indications, and interpretation. *The Lancet*, 365(9454), 176-186.
  <https://doi.org/10.1016/S0140-6736(05)17709-5> *Abstract read.* Subgroups planned, few,
  and doubted when not.
- Bender, R., & Lange, S. (2001). Adjusting for multiple testing—when and how? *Journal of
  Clinical Epidemiology*, 54(4), 343-349. <https://doi.org/10.1016/S0895-4356(00)00314-0>

## 10. `linear-model`

- Nelder, J. A., & Wedderburn, R. W. M. (1972). Generalized Linear Models. *Journal of the
  Royal Statistical Society. Series A (General)*, 135(3), 370.
  <https://doi.org/10.2307/2344614>
- Schad, D. J., et al. (2020). How to capitalize on a priori contrasts in linear (mixed)
  models: A tutorial. *Journal of Memory and Language*, 110, 104038.
  <https://doi.org/10.1016/j.jml.2019.104038> Open.
- Gelman, A. (2007). Scaling regression inputs by dividing by two standard deviations.
  *Statistics in Medicine*, 27(15), 2865-2873. <https://doi.org/10.1002/sim.3107>

## 11. `diagnostics`

- Cook, R. D. (1977). Detection of Influential Observation in Linear Regression.
  *Technometrics*, 19(1), 15-18. <https://doi.org/10.1080/00401706.1977.10489493>
- White, H. (1980). A Heteroskedasticity-Consistent Covariance Matrix Estimator and a
  Direct Test for Heteroskedasticity. *Econometrica*, 48(4), 817.
  <https://doi.org/10.2307/1912934>
- Long, J. S., & Ervin, L. H. (2000). Using Heteroscedasticity Consistent Standard Errors
  in the Linear Regression Model. *The American Statistician*, 54(3), 217-224.
  <https://doi.org/10.1080/00031305.2000.10474549>
- Huber, P. J. (1964). Robust Estimation of a Location Parameter. *The Annals of
  Mathematical Statistics*, 35(1), 73-101. <https://doi.org/10.1214/aoms/1177703732> Open.

## 12. `curves`

- Perperoglou, A., et al. (2019). A review of spline function procedures in R. *BMC
  Medical Research Methodology*, 19(1), 46. <https://doi.org/10.1186/s12874-019-0666-3>
  Open.
- Royston, P., Altman, D. G., & Sauerbrei, W. (2005). Dichotomizing continuous predictors
  in multiple regression: a bad idea. *Statistics in Medicine*, 25(1), 127-141.
  <https://doi.org/10.1002/sim.2331>
- Altman, D. G., & Royston, P. (2006). The cost of dichotomising continuous variables.
  *BMJ*, 332(7549), 1080.1. <https://doi.org/10.1136/bmj.332.7549.1080> Open.
- Wood, S. N. (2010). Fast Stable Restricted Maximum Likelihood and Marginal Likelihood
  Estimation of Semiparametric Generalized Linear Models. *Journal of the Royal
  Statistical Society Series B: Statistical Methodology*, 73(1), 3-36.
  <https://doi.org/10.1111/j.1467-9868.2010.00749.x> Open.
- Sauerbrei, W., et al. (2020). State of the art in selection of variables and functional
  forms in multivariable analysis—outstanding issues. *Diagnostic and Prognostic
  Research*, 4(1), 3. <https://doi.org/10.1186/s41512-020-00074-3> Open.

## 13. `counts`

- Lloyd-Smith, J. O., et al. (2005). Superspreading and the effect of individual variation
  on disease emergence. *Nature*, 438(7066), 355-359.
  <https://doi.org/10.1038/nature04153> Open.
- Zeileis, A., Kleiber, C., & Jackman, S. (2008). Regression Models for Count Data in R.
  *Journal of Statistical Software*, 27(8). <https://doi.org/10.18637/jss.v027.i08> Open.
- Ver Hoef, J. M., & Boveng, P. L. (2007). Quasi-Poisson vs. negative binomial regression:
  how should we model overdispersed count data? *Ecology*, 88(11), 2766-2772.
  <https://doi.org/10.1890/07-0043.1> Open.
- Nelder, J. A., & Wedderburn, R. W. M. (1972). Generalized Linear Models. *Journal of the
  Royal Statistical Society. Series A (General)*, 135(3), 370.
  <https://doi.org/10.2307/2344614>

## 14. `selection`

- Heinze, G., Wallisch, C., & Dunkler, D. (2018). Variable selection – A review and
  recommendations for the practicing statistician. *Biometrical Journal*, 60(3), 431-449.
  <https://doi.org/10.1002/bimj.201700067> Open.
- Shmueli, G. (2010). To Explain or to Predict? *Statistical Science*, 25(3), 289-310.
  <https://doi.org/10.1214/10-STS330> Open.
- Steyerberg, E. W., et al. (2001). Internal validation of predictive models. *Journal of
  Clinical Epidemiology*, 54(8), 774-781. <https://doi.org/10.1016/S0895-4356(01)00341-9>
- Detrano, R., et al. (1989). International application of a new probability algorithm for
  the diagnosis of coronary artery disease. *The American Journal of Cardiology*, 64(5),
  304-310. <https://doi.org/10.1016/0002-9149(89)90524-9> Open.
- Collins, G. S., et al. (2024). Evaluation of clinical prediction models (part 1): from
  development to external validation. *BMJ*, 384, e074819.
  <https://doi.org/10.1136/bmj-2023-074819> Open.
- Collins, G. S., et al. (2024). TRIPOD+AI statement: updated guidance for reporting
  clinical prediction models that use regression or machine learning methods. *BMJ*, 385,
  e078378. <https://doi.org/10.1136/bmj-2023-078378> Open.
- Riley, R. D., et al. (2020). Calculating the sample size required for developing a
  clinical prediction model. *BMJ*, m441. <https://doi.org/10.1136/bmj.m441> Open.
- Van Calster, B., et al. (2016). A calibration hierarchy for risk models was defined:
  from utopia to empirical data. *Journal of Clinical Epidemiology*, 74, 167-176.
  <https://doi.org/10.1016/j.jclinepi.2015.12.005> Open.

## 15. `missing`

- Rubin, D. B. (1976). Inference and missing data. *Biometrika*, 63(3), 581-592.
  <https://doi.org/10.1093/biomet/63.3.581>
- Sterne, J. A. C., et al. (2009). Multiple imputation for missing data in epidemiological
  and clinical research: potential and pitfalls. *BMJ*, 338, b2393.
  <https://doi.org/10.1136/bmj.b2393> Open.
- White, I. R., Royston, P., & Wood, A. M. (2010). Multiple imputation using chained
  equations: Issues and guidance for practice. *Statistics in Medicine*, 30(4), 377-399.
  <https://doi.org/10.1002/sim.4067>
- Lee, K. J., et al. (2021). Framework for the treatment and reporting of missing data in
  observational studies: The Treatment And Reporting of Missing data in Observational
  Studies framework. *Journal of Clinical Epidemiology*, 134, 79-88.
  <https://doi.org/10.1016/j.jclinepi.2021.01.008> Open.
- Carpenter, J. R., & Smuk, M. (2021). Missing data: A statistical framework for practice.
  *Biometrical Journal*, 63(5), 915-947. <https://doi.org/10.1002/bimj.202000196> Open.
- Jakobsen, J. C., et al. (2017). When and how should multiple imputation be used for
  handling missing data in randomised clinical trials – a practical guide with flowcharts.
  *BMC Medical Research Methodology*, 17(1), 162.
  <https://doi.org/10.1186/s12874-017-0442-1> Open.

## 16. `error`

- Keogh, R. H., et al. (2020). STRATOS guidance document on measurement error and
  misclassification of variables in observational epidemiology: Part 1—Basic theory and
  simple methods of adjustment. *Statistics in Medicine*, 39(16), 2197-2231.
  <https://doi.org/10.1002/sim.8532> Open.
- Shaw, P. A., et al. (2020). STRATOS guidance document on measurement error and
  misclassification of variables in observational epidemiology: Part 2—More complex
  methods of adjustment and advanced topics. *Statistics in Medicine*, 39(16), 2232-2263.
  <https://doi.org/10.1002/sim.8531> Open.
- Hutcheon, J. A., Chiolero, A., & Hanley, J. A. (2010). Random measurement error and
  regression dilution bias. *BMJ*, 340, c2289. <https://doi.org/10.1136/bmj.c2289>
- MacMahon, S., et al. (1990). Blood pressure, stroke, and coronary heart disease: Part 1,
  prolonged differences in blood pressure: prospective observational studies corrected for
  the regression dilution bias. *The Lancet*, 335(8692), 765-774.
  <https://doi.org/10.1016/0140-6736(90)90878-9> Blood pressure measured once weakens its
  link with stroke and heart disease.
- Cook, J. R., & Stefanski, L. A. (1994). Simulation-Extrapolation Estimation in
  Parametric Measurement Error Models. *Journal of the American Statistical Association*,
  89(428), 1314-1328. <https://doi.org/10.1080/01621459.1994.10476871>

## 17. `dependence`

- Liang, K. Y., & Zeger, S. L. (1986). Longitudinal data analysis using generalized linear
  models. *Biometrika*, 73(1), 13-22. <https://doi.org/10.1093/biomet/73.1.13>
- Cameron, A. C., & Miller, D. L. (2015). A Practitioner’s Guide to Cluster-Robust
  Inference. *Journal of Human Resources*, 50(2), 317-372.
  <https://doi.org/10.3368/jhr.50.2.317> Open.
- Hubbard, A. E., et al. (2010). To GEE or Not to GEE. *Epidemiology*, 21(4), 467-474.
  <https://doi.org/10.1097/EDE.0b013e3181caeb90>
- Williams, R. L. (2000). A Note on Robust Variance Estimation for Cluster‐Correlated
  Data. *Biometrics*, 56(2), 645-646. <https://doi.org/10.1111/j.0006-341X.2000.00645.x>

## 18. `time`

- Hyndman, R. J., & Koehler, A. B. (2006). Another look at measures of forecast accuracy.
  *International Journal of Forecasting*, 22(4), 679-688.
  <https://doi.org/10.1016/j.ijforecast.2006.03.001> Open.
- Tashman, L. J. (2000). Out-of-sample tests of forecasting accuracy: an analysis and
  review. *International Journal of Forecasting*, 16(4), 437-450.
  <https://doi.org/10.1016/S0169-2070(00)00065-0>
- Makridakis, S., Spiliotis, E., & Assimakopoulos, V. (2020). The M4 Competition: 100,000
  time series and 61 forecasting methods. *International Journal of Forecasting*, 36(1),
  54-74. <https://doi.org/10.1016/j.ijforecast.2019.04.014> Open.
- Schaffer, A. L., Dobbins, T. A., & Pearson, S. A. (2021). Interrupted time series
  analysis using autoregressive integrated moving average (ARIMA) models: a guide for
  evaluating large-scale health interventions. *BMC Medical Research Methodology*, 21(1),
  58. <https://doi.org/10.1186/s12874-021-01235-8> Open.

## 19. `survival`

- Kaplan, E. L., & Meier, P. (1958). Nonparametric Estimation from Incomplete
  Observations. *Journal of the American Statistical Association*, 53(282), 457-481.
  <https://doi.org/10.1080/01621459.1958.10501452>
- Cox, D. R. (1972). Regression Models and Life-Tables. *Journal of the Royal Statistical
  Society Series B: Statistical Methodology*, 34(2), 187-202.
  <https://doi.org/10.1111/j.2517-6161.1972.tb00899.x>
- Clark, T. G., et al. (2003). Survival Analysis Part I: Basic concepts and first
  analyses. *British Journal of Cancer*, 89(2), 232-238.
  <https://doi.org/10.1038/sj.bjc.6601118> Open.
- Austin, P. C., Lee, D. S., & Fine, J. P. (2016). Introduction to the Analysis of
  Survival Data in the Presence of Competing Risks. *Circulation*, 133(6), 601-609.
  <https://doi.org/10.1161/CIRCULATIONAHA.115.017719> Open.
- Fine, J. P., & Gray, R. J. (1999). A Proportional Hazards Model for the Subdistribution
  of a Competing Risk. *Journal of the American Statistical Association*, 94(446),
  496-509. <https://doi.org/10.1080/01621459.1999.10474144>
- Latouche, A., et al. (2013). A competing risks analysis should report results on all
  cause-specific hazards and cumulative incidence functions. *Journal of Clinical
  Epidemiology*, 66(6), 648-653. <https://doi.org/10.1016/j.jclinepi.2012.09.017> Open.

## 20. `causal`

- Rubin, D. B. (1974). Estimating causal effects of treatments in randomized and
  nonrandomized studies. *Journal of Educational Psychology*, 66(5), 688-701.
  <https://doi.org/10.1037/h0037350>
- Rosenbaum, P. R., & Rubin, D. B. (1983). The central role of the propensity score in
  observational studies for causal effects. *Biometrika*, 70(1), 41-55.
  <https://doi.org/10.1093/biomet/70.1.41> Open.
- Hernán, M. A., & Robins, J. M. (2016). Using Big Data to Emulate a Target Trial When a
  Randomized Trial Is Not Available. *American Journal of Epidemiology*, 183(8), 758-764.
  <https://doi.org/10.1093/aje/kwv254> Open.
- Austin, P. C. (2011). An Introduction to Propensity Score Methods for Reducing the
  Effects of Confounding in Observational Studies. *Multivariate Behavioral Research*,
  46(3), 399-424. <https://doi.org/10.1080/00273171.2011.568786> Open.
- Austin, P. C., & Stuart, E. A. (2015). Moving towards best practice when using inverse
  probability of treatment weighting (IPTW) using the propensity score to estimate causal
  treatment effects in observational studies. *Statistics in Medicine*, 34(28), 3661-3679.
  <https://doi.org/10.1002/sim.6607> Open.
- Cole, S. R., & Hernán, M. A. (2008). Constructing Inverse Probability Weights for
  Marginal Structural Models. *American Journal of Epidemiology*, 168(6), 656-664.
  <https://doi.org/10.1093/aje/kwn164> Open.
- VanderWeele, T. J., & Ding, P. (2017). Sensitivity Analysis in Observational Research:
  Introducing the E-Value. *Annals of Internal Medicine*, 167(4), 268-274.
  <https://doi.org/10.7326/M16-2607> Open.
- Goetghebeur, E., et al. (2020). Formulating causal questions and principled statistical
  answers. *Statistics in Medicine*, 39(30), 4922-4948. <https://doi.org/10.1002/sim.8741>
  Open.

## 21. `bayes`

- van de Schoot, R., et al. (2021). Bayesian statistics and modelling. *Nature Reviews
  Methods Primers*, 1(1), 1. <https://doi.org/10.1038/s43586-020-00001-2> Open.
- Kruschke, J. K. (2021). Bayesian Analysis Reporting Guidelines. *Nature Human
  Behaviour*, 5(10), 1282-1291. <https://doi.org/10.1038/s41562-021-01177-7> Open.
- Etz, A., & Vandekerckhove, J. (2017). Introduction to Bayesian Inference for Psychology.
  *Psychonomic Bulletin & Review*, 25(1), 5-34.
  <https://doi.org/10.3758/s13423-017-1262-3> Open.
- Metropolis, N., et al. (1953). Equation of State Calculations by Fast Computing
  Machines. *The Journal of Chemical Physics*, 21(6), 1087-1092.
  <https://doi.org/10.1063/1.1699114>
- Hastings, W. K. (1970). Monte Carlo sampling methods using Markov chains and their
  applications. *Biometrika*, 57(1), 97-109. <https://doi.org/10.1093/biomet/57.1.97>
- Vehtari, A., et al. (2021). Rank-Normalization, Folding, and Localization: An Improved
  Rˆ for Assessing Convergence of MCMC (with Discussion). *Bayesian Analysis*, 16(2),
  667-718. <https://doi.org/10.1214/20-BA1221> Open.
- Gabry, J., et al. (2019). Visualization in Bayesian Workflow. *Journal of the Royal
  Statistical Society Series A: Statistics in Society*, 182(2), 389-402.
  <https://doi.org/10.1111/rssa.12378> Open.

## 22. `practice`

- Wasserstein, R. L., & Lazar, N. A. (2016). The ASA Statement on p-Values: Context,
  Process, and Purpose. *The American Statistician*, 70(2), 129-133.
  <https://doi.org/10.1080/00031305.2016.1154108> Open. *Guidance.*
- Greenland, S., et al. (2016). Statistical tests, P values, confidence intervals, and
  power: a guide to misinterpretations. *European Journal of Epidemiology*, 31(4),
  337-350. <https://doi.org/10.1007/s10654-016-0149-3> Open.
- Silberzahn, R., et al. (2018). Many Analysts, One Data Set: Making Transparent How
  Variations in Analytic Choices Affect Results. *Advances in Methods and Practices in
  Psychological Science*, 1(3), 337-356. <https://doi.org/10.1177/2515245917747646> Open.
- Botvinik-Nezer, R., et al. (2020). Variability in the analysis of a single neuroimaging
  dataset by many teams. *Nature*, 582(7810), 84-88.
  <https://doi.org/10.1038/s41586-020-2314-9> Open.
- Baillie, M., et al. (2022). Ten simple rules for initial data analysis. *PLOS
  Computational Biology*, 18(2), e1009819. <https://doi.org/10.1371/journal.pcbi.1009819>
  Open.
- Gamble, C., et al. (2017). Guidelines for the Content of Statistical Analysis Plans in
  Clinical Trials. *JAMA*, 318(23), 2337. <https://doi.org/10.1001/jama.2017.18556> Open.
- Lang, T. A., & Altman, D. G. (2015). Basic statistical reporting for articles published
  in Biomedical Journals: The “Statistical Analyses and Methods in the Published
  Literature” or the SAMPL Guidelines. *International Journal of Nursing Studies*, 52(1),
  5-9. <https://doi.org/10.1016/j.ijnurstu.2014.09.006>
- von Elm, E., et al. (2007). The Strengthening the Reporting of Observational Studies in
  Epidemiology (STROBE) Statement: Guidelines for Reporting Observational Studies. *PLoS
  Medicine*, 4(10), e296. <https://doi.org/10.1371/journal.pmed.0040296> Open.
- Sauerbrei, W., et al. (2014). STRengthening Analytical Thinking for Observational
  Studies: the STRATOS initiative. *Statistics in Medicine*, 33(30), 5413-5432.
  <https://doi.org/10.1002/sim.6265> Open.
