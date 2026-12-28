# References for the course on survival analysis

For whoever writes a chapter of `content/lectures/survival-analysis/`. The outline and the data
are in [lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from CrossRef. We did
**not** read the papers. Read the part that a chapter cites, or cite the paper only for what
its abstract says or for the idea it is known for. CrossRef gives a year of first appearance,
which can be one before the year of the volume.

## Textbooks

We saw the contents pages of those that are free online, not all pages, so cite them as
further reading only.

- Collett, D. (2015). *Modelling Survival Data in Medical Research* (3rd ed.). Chapman
  and Hall/CRC. <https://doi.org/10.1201/b18041> The whole course.
- Therneau, T. *A Package for Survival Analysis in R* and its other vignettes:
  time-dependent covariates, multi-state models, concordance, adjusted curves,
  validation. <https://cran.r-project.org/package=survival>
- Rizopoulos, D. (2012). *Joint Models for Longitudinal and Time-to-Event Data*.
  <https://doi.org/10.1201/b12208> Chapter `time-dependent`.

## Where experts disagree

- **One hazard ratio.** An average over time with a built-in selection (Hernan), or
  still the most useful single number. Add a difference in time.
- **When hazards are not proportional.** Weighted tests find more and answer a vaguer
  question.
- **Testing assumptions.** A test of proportional hazards finds trifles in large studies
  and misses much in small ones.

## 1. `time-zero`

- Clark, T. G., Bradburn, M. J., Love, S. B., & Altman, D. G. (2003). Survival Analysis
  Part I: Basic concepts and first analyses. *British Journal of Cancer*, 89(2),
  232-238. <https://doi.org/10.1038/sj.bjc.6601118>
- Clark, T. G., Bradburn, M. J., Love, S. B., & Altman, D. G. (2003). Survival Analysis
  Part IV: Further concepts and methods in survival analysis. *British Journal of
  Cancer*, 89(5), 781-786. <https://doi.org/10.1038/sj.bjc.6601117>

## 2. `curves`

- Pocock, S. J., Clayton, T. C., & Altman, D. G. (2002). Survival plots of time-to-event
  outcomes in clinical trials: good practice and pitfalls. *The Lancet*, 359(9318),
  1686-1689. <https://doi.org/10.1016/s0140-6736(02)08594-x>
- Schemper, M., & Smith, T. L. (1996). A note on quantifying follow-up in studies of
  failure time. *Controlled Clinical Trials*, 17(4), 343-346.
  <https://doi.org/10.1016/0197-2456(96)00075-x>
- Moertel, C. G., et al. (1995). Fluorouracil plus Levamisole as Effective Adjuvant
  Therapy after Resection of Stage III Colon Carcinoma: A Final Report. *Annals of
  Internal Medicine*, 122(5), 321-326.
  <https://doi.org/10.7326/0003-4819-122-5-199503010-00001>

## 3. `logrank`

- Pepe, M. S., & Fleming, T. R. (1989). Weighted Kaplan-Meier Statistics: A Class of
  Distance Tests for Censored Survival Data. *Biometrics*, 45(2), 497.
  <https://doi.org/10.2307/2531492>
- Bradburn, M. J., Clark, T. G., Love, S. B., & Altman, D. G. (2003). Survival Analysis
  Part II: Multivariate data analysis – an introduction to concepts and methods.
  *British Journal of Cancer*, 89(3), 431-436. <https://doi.org/10.1038/sj.bjc.6601119>

## 4. `hazard`

- Clark, T. G., Bradburn, M. J., Love, S. B., & Altman, D. G. (2003). Survival Analysis
  Part I: Basic concepts and first analyses. *British Journal of Cancer*, 89(2),
  232-238. <https://doi.org/10.1038/sj.bjc.6601118>
- Hernán, M. A. (2010). The Hazards of Hazard Ratios. *Epidemiology*, 21(1), 13-15.
  <https://doi.org/10.1097/EDE.0b013e3181c1ea43>

## 5. `cox`

- Cox, D. R. (1972). Regression Models and Life-Tables. *Journal of the Royal
  Statistical Society Series B: Statistical Methodology*, 34(2), 187-202.
  <https://doi.org/10.1111/j.2517-6161.1972.tb00899.x>
- Bradburn, M. J., Clark, T. G., Love, S. B., & Altman, D. G. (2003). Survival Analysis
  Part II: Multivariate data analysis – an introduction to concepts and methods.
  *British Journal of Cancer*, 89(3), 431-436. <https://doi.org/10.1038/sj.bjc.6601119>

## 6. `checks`

- Therneau, T. M., Grambsch, P. M., & Fleming, T. R. (1990). Martingale-based residuals
  for survival models. *Biometrika*, 77(1), 147-160.
  <https://doi.org/10.1093/biomet/77.1.147>
- Grambsch, P. M., & Therneau, T. M. (1994). Proportional hazards tests and diagnostics
  based on weighted residuals. *Biometrika*, 81(3), 515-526.
  <https://doi.org/10.1093/biomet/81.3.515>
- Bradburn, M. J., Clark, T. G., Love, S. B., & Altman, D. G. (2003). Survival Analysis
  Part III: Multivariate data analysis – choosing a model and assessing its adequacy and
  fit. *British Journal of Cancer*, 89(4), 605-611.
  <https://doi.org/10.1038/sj.bjc.6601120>

## 7. `non-proportional`

- Royston, P., & Parmar, M. K. (2013). Restricted mean survival time: an alternative to
  the hazard ratio for the design and analysis of randomized trials with a time-to-event
  outcome. *BMC Medical Research Methodology*, 13(1).
  <https://doi.org/10.1186/1471-2288-13-152>
- Hernán, M. A. (2010). The Hazards of Hazard Ratios. *Epidemiology*, 21(1), 13-15.
  <https://doi.org/10.1097/EDE.0b013e3181c1ea43>
- Grambsch, P. M., & Therneau, T. M. (1994). Proportional hazards tests and diagnostics
  based on weighted residuals. *Biometrika*, 81(3), 515-526.
  <https://doi.org/10.1093/biomet/81.3.515>

## 8. `aft`

- Wei, L. J. (1992). The accelerated failure time model: A useful alternative to the cox
  regression model in survival analysis. *Statistics in Medicine*, 11(14-15), 1871-1879.
  <https://doi.org/10.1002/sim.4780111409>
- Royston, P., & Parmar, M. K. B. (2002). Flexible parametric proportional‐hazards and
  proportional‐odds models for censored survival data, with application to prognostic
  modelling and estimation of treatment effects. *Statistics in Medicine*, 21(15),
  2175-2197. <https://doi.org/10.1002/sim.1203>
- Farewell, V. T. (1982). The Use of Mixture Models for the Analysis of Survival Data
  with Long-Term Survivors. *Biometrics*, 38(4), 1041. <https://doi.org/10.2307/2529885>

## 9. `time-dependent`

- Crowley, J., & Hu, M. (1977). Covariance Analysis of Heart Transplant Survival Data.
  *Journal of the American Statistical Association*, 72(357), 27-36.
  <https://doi.org/10.1080/01621459.1977.10479903>
- Suissa, S. (2008). Immortal Time Bias in Pharmacoepidemiology. *American Journal of
  Epidemiology*, 167(4), 492-499. <https://doi.org/10.1093/aje/kwm324>
- Anderson, J. R., Cain, K. C., & Gelber, R. D. (1983). Analysis of survival by tumor
  response. *Journal of Clinical Oncology*, 1(11), 710-719.
  <https://doi.org/10.1200/jco.1983.1.11.710>
- Fisher, L. D., & Lin, D. Y. (1999). TIME-DEPENDENT COVARIATES IN THE COX
  PROPORTIONAL-HAZARDS REGRESSION MODEL. *Annual Review of Public Health*, 20(1),
  145-157. <https://doi.org/10.1146/annurev.publhealth.20.1.145>
- Rizopoulos, D. (2012). Joint Models for Longitudinal and Time-to-Event Data. Chapman
  and Hall/CRC. <https://doi.org/10.1201/b12208>

## 10. `truncation`

- Korn, E. L., Graubard, B. I., & Midthune, D. (1997). Time-to-Event Analysis of
  Longitudinal Follow-up of a Survey: Choice of the Time-scale. *American Journal of
  Epidemiology*, 145(1), 72-80. <https://doi.org/10.1093/oxfordjournals.aje.a009034>
- Lindsey, J. C., & Ryan, L. M. (1998). Methods for interval-censored data. *Statistics
  in Medicine*, 17(2), 219-238.
  <https://doi.org/10.1002/(sici)1097-0258(19980130)17:2<219::aid-sim735>3.0.co;2-o>

## 11. `multi-state`

- Putter, H., Fiocco, M., & Geskus, R. B. (2006). Tutorial in biostatistics: competing
  risks and multi‐state models. *Statistics in Medicine*, 26(11), 2389-2430.
  <https://doi.org/10.1002/sim.2712>
- Kyle, R. A., et al. (2018). Long-Term Follow-up of Monoclonal Gammopathy of
  Undetermined Significance. *New England Journal of Medicine*, 378(3), 241-249.
  <https://doi.org/10.1056/nejmoa1709974>

## 12. `recurrent`

- Amorim, L. D., & Cai, J. (2014). Modelling recurrent events: a tutorial for analysis
  in epidemiology. *International Journal of Epidemiology*, 44(1), 324-333.
  <https://doi.org/10.1093/ije/dyu222>
- Andersen, P. K., & Gill, R. D. (1982). Cox's Regression Model for Counting Processes:
  A Large Sample Study. *The Annals of Statistics*, 10(4), 1100-1120.
  <https://doi.org/10.1214/aos/1176345976>
- Austin, P. C. (2017). A Tutorial on Multilevel Survival Analysis: Methods, Models and
  Applications. *International Statistical Review*, 85(2), 185-203.
  <https://doi.org/10.1111/insr.12214>

## 13. `prediction`

- McLernon, D. J., et al. (2023). Assessing Performance and Clinical Usefulness in
  Prediction Models With Survival Outcomes: Practical Guidance for Cox Proportional
  Hazards Models. *Annals of Internal Medicine*, 176(1), 105-114.
  <https://doi.org/10.7326/M22-0844>
- Royston, P., & Altman, D. G. (2013). External validation of a Cox prognostic model:
  principles and methods. *BMC Medical Research Methodology*, 13(1).
  <https://doi.org/10.1186/1471-2288-13-33>
- Uno, H., et al. (2011). On the C‐statistics for evaluating overall adequacy of risk
  prediction procedures with censored survival data. *Statistics in Medicine*, 30(10),
  1105-1117. <https://doi.org/10.1002/sim.4154>
- Graf, E., Schmoor, C., Sauerbrei, W., & Schumacher, M. (1999). Assessment and
  comparison of prognostic classification schemes for survival data. *Statistics in
  Medicine*, 18(17-18), 2529-2545.
  <https://doi.org/10.1002/(sici)1097-0258(19990915/30)18:17/18<2529::aid-sim274>3.0.co;2-5>

## 14. `planning`

- Schoenfeld, D. A. (1983). Sample-Size Formula for the Proportional-Hazards Regression
  Model. *Biometrics*, 39(2), 499. <https://doi.org/10.2307/2531021>
- Pocock, S. J., Clayton, T. C., & Altman, D. G. (2002). Survival plots of time-to-event
  outcomes in clinical trials: good practice and pitfalls. *The Lancet*, 359(9318),
  1686-1689. <https://doi.org/10.1016/s0140-6736(02)08594-x>
