# References for the course on Bayesian statistics

For whoever writes a chapter of `content/lectures/bayesian-statistics/`. The outline and the data
are in [lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from CrossRef. We did
**not** read the papers. Read the part that a chapter cites, or cite the paper only for what
its abstract says or for the idea it is known for. CrossRef gives a year of first appearance,
which can be one before the year of the volume.

## Textbooks

We saw the contents pages of those that are free online, not all pages, so cite them as
further reading only.

- Johnson, A. A., Ott, M. Q., & Dogucu, M. *Bayes Rules!*
  <https://www.bayesrulesbook.com/> The whole course.
- Gelman, A., Carlin, J. B., Stern, H. S., Dunson, D. B., Vehtari, A., & Rubin, D. B.
  *Bayesian Data Analysis* (3rd ed.). <https://sites.stat.columbia.edu/gelman/book/> The
  whole course.
- *Stan User's Guide*. <https://mc-stan.org/docs/stan-users-guide/> Chapters
  `computation`, `hierarchies`, `checking`, `unknowns`.
- Betancourt, M. (2017). A Conceptual Introduction to Hamiltonian Monte Carlo.
  <https://arxiv.org/abs/1701.02434> Chapter `computation`.
- Talts, S., et al. (2018). Validating Bayesian Inference Algorithms with
  Simulation-Based Calibration. <https://arxiv.org/abs/1804.06788> Chapter `checking`.
- Gelman, A., et al. (2020). Bayesian Workflow. <https://arxiv.org/abs/2011.01808>
  Chapters `checking`, `decisions`.

## Where experts disagree

- **Priors.** A help that is written down, or a door for opinion: show what another
  prior does.
- **Bayes factors.** The natural way to weigh hypotheses, or too dependent on the prior
  to use (Kass and Raftery, Schad et al.).
- **Looking early.** The posterior does not change its meaning; the false alarms of the
  design still rise. Regulators ask for the second.
- **Posterior predictive checks.** They use the data twice and are mild.

## 1. `updating`

- Etz, A., & Vandekerckhove, J. (2017). Introduction to Bayesian Inference for
  Psychology. *Psychonomic Bulletin & Review*, 25(1), 5-34.
  <https://doi.org/10.3758/s13423-017-1262-3>
- Goligher, E. C., Heath, A., & Harhay, M. O. (2024). Bayesian statistics for clinical
  research. *The Lancet*, 404(10457), 1067-1076.
  <https://doi.org/10.1016/s0140-6736(24)01295-9>

## 2. `families`

- van de Schoot, R., et al. (2021). Bayesian statistics and modelling. *Nature Reviews
  Methods Primers*, 1(1). <https://doi.org/10.1038/s43586-020-00001-2>

## 3. `priors`

- O’Hagan, A. (2019). Expert Knowledge Elicitation: Subjective but Scientific. *The
  American Statistician*, 73(sup1), 69-81.
  <https://doi.org/10.1080/00031305.2018.1518265>
- Gelman, A., Jakulin, A., Pittau, M. G., & Su, Y. (2008). A weakly informative default
  prior distribution for logistic and other regression models. *The Annals of Applied
  Statistics*, 2(4), 1360-1383. <https://doi.org/10.1214/08-aoas191>
- Gabry, J., et al. (2019). Visualization in Bayesian Workflow. *Journal of the Royal
  Statistical Society Series A: Statistics in Society*, 182(2), 389-402.
  <https://doi.org/10.1111/rssa.12378>
- Soll, J. B., & Klayman, J. (2004). Overconfidence in Interval Estimates. *Journal of
  Experimental Psychology: Learning, Memory, and Cognition*, 30(2), 299-314.
  <https://doi.org/10.1037/0278-7393.30.2.299>
- Parmar, M. K. B., et al. (2001). Monitoring of large randomised clinical trials: a new
  approach with Bayesian methods. *The Lancet*, 358(9279), 375-381.
  <https://doi.org/10.1016/S0140-6736(01)05558-1>

## 4. `computation`

- Vehtari, A., et al. (2021). Rank-Normalization, Folding, and Localization: An Improved
  Rˆ for Assessing Convergence of MCMC (with Discussion). *Bayesian Analysis*, 16(2),
  667-718. <https://doi.org/10.1214/20-BA1221>
- Carpenter, B., et al. (2017). Stan : A Probabilistic Programming Language. *Journal of
  Statistical Software*, 76(1). <https://doi.org/10.18637/jss.v076.i01>
- Bürkner, P. (2017). brms : An R Package for Bayesian Multilevel Models Using Stan.
  *Journal of Statistical Software*, 80(1). <https://doi.org/10.18637/jss.v080.i01>

## 5. `regression`

- Kruschke, J. K. (2013). Bayesian estimation supersedes the t test. *Journal of
  Experimental Psychology: General*, 142(2), 573-603. <https://doi.org/10.1037/a0029146>
- Bürkner, P. (2017). brms : An R Package for Bayesian Multilevel Models Using Stan.
  *Journal of Statistical Software*, 80(1). <https://doi.org/10.18637/jss.v080.i01>
- Franklin, S. S., et al. (1997). Hemodynamic Patterns of Age-Related Changes in Blood
  Pressure: The Framingham Heart Study. *Circulation*, 96(1), 308-315.
  <https://doi.org/10.1161/01.cir.96.1.308>
- Ji, H., et al. (2020). Sex Differences in Blood Pressure Trajectories Over the Life
  Course. *JAMA Cardiology*, 5(3), 255. <https://doi.org/10.1001/jamacardio.2019.5306>

## 6. `outcomes`

- Gelman, A., Jakulin, A., Pittau, M. G., & Su, Y. (2008). A weakly informative default
  prior distribution for logistic and other regression models. *The Annals of Applied
  Statistics*, 2(4), 1360-1383. <https://doi.org/10.1214/08-aoas191>
- Bürkner, P., & Vuorre, M. (2019). Ordinal Regression Models in Psychology: A Tutorial.
  *Advances in Methods and Practices in Psychological Science*, 2(1), 77-101.
  <https://doi.org/10.1177/2515245918823199>
- Albert, A., & Anderson, J. A. (1984). On the existence of maximum likelihood estimates
  in logistic regression models. *Biometrika*, 71(1), 1-10.
  <https://doi.org/10.1093/biomet/71.1.1>
- Ghosh, J., Li, Y., & Mitra, R. (2018). On the Use of Cauchy Prior Distributions for
  Bayesian Logistic Regression. *Bayesian Analysis*, 13(2), 359-383.
  <https://doi.org/10.1214/17-BA1051>
- Firth, D. (1993). Bias reduction of maximum likelihood estimates. *Biometrika*, 80(1),
  27-38. <https://doi.org/10.1093/biomet/80.1.27>

## 7. `hierarchies`

- Gelman, A. (2006). Prior distributions for variance parameters in hierarchical models
  (comment on article by Browne and Draper). *Bayesian Analysis*, 1(3), 515-534.
  <https://doi.org/10.1214/06-BA117A>
- Efron, B., & Morris, C. (1975). Data Analysis Using Stein's Estimator and its
  Generalizations. *Journal of the American Statistical Association*, 70(350), 311-319.
  <https://doi.org/10.1080/01621459.1975.10479864>
- Betancourt, M., & Girolami, M. (2015). Hamiltonian Monte Carlo for hierarchical models.
  In *Current Trends in Bayesian Methodology with Applications*. CRC Press.
  <https://doi.org/10.1201/b18502-5>

## 8. `checking`

- Gabry, J., et al. (2019). Visualization in Bayesian Workflow. *Journal of the Royal
  Statistical Society Series A: Statistics in Society*, 182(2), 389-402.
  <https://doi.org/10.1111/rssa.12378>
- Meng, X.-L. (1994). Posterior predictive p-values. *The Annals of Statistics*, 22(3),
  1142-1160. <https://doi.org/10.1214/aos/1176325622>
- Gelman, A., et al. (2020). Bayesian workflow. <https://arxiv.org/abs/2011.01808>
- Talts, S., et al. (2018). Validating Bayesian inference algorithms with
  simulation-based calibration. <https://arxiv.org/abs/1804.06788>
- Modrák, M., et al. (2025). Simulation-based calibration checking for Bayesian
  computation: The choice of test quantities shapes sensitivity. *Bayesian Analysis*,
  20(2), 461-488. <https://doi.org/10.1214/23-BA1404>
- Cook, S. R., Gelman, A., & Rubin, D. B. (2006). Validation of software for Bayesian
  models using posterior quantiles. *Journal of Computational and Graphical Statistics*,
  15(3), 675-692. <https://doi.org/10.1198/106186006X136976>

## 9. `comparison`

- Vehtari, A., Gelman, A., & Gabry, J. (2016). Practical Bayesian model evaluation using
  leave-one-out cross-validation and WAIC. *Statistics and Computing*, 27(5), 1413-1432.
  <https://doi.org/10.1007/s11222-016-9696-4>
- Yao, Y., Vehtari, A., Simpson, D., & Gelman, A. (2018). Using Stacking to Average
  Bayesian Predictive Distributions (with Discussion). *Bayesian Analysis*, 13(3),
  917-1007. <https://doi.org/10.1214/17-BA1091>
- Kass, R. E., & Raftery, A. E. (1995). Bayes Factors. *Journal of the American
  Statistical Association*, 90(430), 773-795.
  <https://doi.org/10.1080/01621459.1995.10476572>
- Schad, D. J., et al. (2023). Workflow techniques for the robust use of bayes factors.
  *Psychological Methods*, 28(6), 1404-1426. <https://doi.org/10.1037/met0000472>
- Sivula, T., Magnusson, M., Matamoros, A. A., & Vehtari, A. (2025). Uncertainty in
  Bayesian leave-one-out cross-validation based model comparison. *Bayesian Analysis*.
  <https://doi.org/10.1214/25-BA1569>
- Lindley, D. V. (1957). A statistical paradox. *Biometrika*, 44(1-2), 187-192.
  <https://doi.org/10.1093/biomet/44.1-2.187>. Cited for the name of the paradox only.

## 10. `trials`

- Spiegelhalter, D. J., Freedman, L. S., & Parmar, M. K. B. (1994). Bayesian Approaches
  to Randomized Trials. *Journal of the Royal Statistical Society. Series A (Statistics
  in Society)*, 157(3), 357. <https://doi.org/10.2307/2983527>
- Berry, D. A. (2006). Bayesian clinical trials. *Nature Reviews Drug Discovery*, 5(1),
  27-36. <https://doi.org/10.1038/nrd1927>
- Kruschke, J. K. (2018). Rejecting or Accepting Parameter Values in Bayesian
  Estimation. *Advances in Methods and Practices in Psychological Science*, 1(2),
  270-280. <https://doi.org/10.1177/2515245918771304>
- ISIS-2 Collaborative Group (1988). Randomised trial of intravenous streptokinase, oral
  aspirin, both, or neither among 17,187 cases of suspected acute myocardial infarction:
  ISIS-2. *The Lancet*, 332(8607), 349-360. <https://doi.org/10.1016/S0140-6736(88)92833-4>
- Ryan, E. G., Brock, K., Gates, S., & Slade, D. (2020). Do we need to adjust for interim
  analyses in a Bayesian adaptive trial design? *BMC Medical Research Methodology*, 20,
  150. <https://doi.org/10.1186/s12874-020-01042-7>
- Bassler, D., et al. (2010). Stopping randomized trials early for benefit and estimation
  of treatment effects. *JAMA*, 303(12), 1180-1187. <https://doi.org/10.1001/jama.2010.310>

## 11. `evidence`

- Higgins, J. P., & Spiegelhalter, D. J. (2002). Being sceptical about meta-analyses: a
  Bayesian perspective on magnesium trials in myocardial infarction. *International
  Journal of Epidemiology*, 31(1), 96-104. <https://doi.org/10.1093/ije/31.1.96>
- Li, J., Zhang, Q., Zhang, M., & Egger, M. (2007). Intravenous magnesium for acute
  myocardial infarction. *Cochrane Database of Systematic Reviews*, 2009(1).
  <https://doi.org/10.1002/14651858.CD002755.pub2>
- Anonymous (1995). ISIS-4: A randomised factorial trial assessing early oral captopril,
  oral mononitrate, and intravenous magnesium sulphate in 58 050 patients with suspected
  acute myocardial infarction. *The Lancet*, 345(8951), 669-685.
  <https://doi.org/10.1016/S0140-6736(95)90865-X>
- Röver, C. (2020). Bayesian Random-Effects Meta-Analysis Using the bayesmeta R Package.
  *Journal of Statistical Software*, 93(6). <https://doi.org/10.18637/jss.v093.i06>
- Schmidli, H., et al. (2014). Robust meta‐analytic‐predictive priors in clinical trials
  with historical control information. *Biometrics*, 70(4), 1023-1032.
  <https://doi.org/10.1111/biom.12242>
- Turner, R. M., et al. (2014). Predictive distributions for between‐study heterogeneity
  and simple methods for their application in Bayesian meta‐analysis. *Statistics in
  Medicine*, 34(6), 984-998. <https://doi.org/10.1002/sim.6381>
- Turner, R. M., Davey, J., Clarke, M. J., Thompson, S. G., & Higgins, J. P. T. (2012).
  Predicting the extent of heterogeneity in meta-analysis, using empirical data from the
  Cochrane Database of Systematic Reviews. *International Journal of Epidemiology*, 41(3),
  818-827. <https://doi.org/10.1093/ije/dys041>
- Teo, K. K., et al. (1991). Effects of intravenous magnesium in suspected acute myocardial
  infarction: overview of randomised trials. *BMJ*, 303(6816), 1499-1503.
  <https://doi.org/10.1136/bmj.303.6816.1499>
- Yusuf, S., Teo, K., & Woods, K. (1993). Intravenous magnesium in acute myocardial
  infarction. An effective, safe, simple, and inexpensive intervention. *Circulation*,
  87(6), 2043-2046. <https://doi.org/10.1161/01.cir.87.6.2043>
- MAGIC Trial Investigators (2002). Early administration of intravenous magnesium to
  high-risk patients with acute myocardial infarction in the Magnesium in Coronaries
  (MAGIC) Trial: a randomised controlled trial. *The Lancet*, 360(9341), 1189-1196.
  <https://doi.org/10.1016/S0140-6736(02)11278-5>

## 12. `unknowns`

- Bürkner, P. (2017). brms : An R Package for Bayesian Multilevel Models Using Stan.
  *Journal of Statistical Software*, 80(1). <https://doi.org/10.18637/jss.v080.i01>
- Tanner, M. A., & Wong, W. H. (1987). The calculation of posterior distributions by data
  augmentation. *Journal of the American Statistical Association*, 82(398), 528-540.
  <https://doi.org/10.1080/01621459.1987.10478458>
- Richardson, S., & Gilks, W. R. (1993). A Bayesian approach to measurement error problems
  in epidemiology using conditional independence models. *American Journal of
  Epidemiology*, 138(6), 430-442. <https://doi.org/10.1093/oxfordjournals.aje.a116875>
- Heitjan, D. F., & Rubin, D. B. (1991). Ignorability and coarse data. *The Annals of
  Statistics*, 19(4), 2244-2253. <https://doi.org/10.1214/aos/1176348396>
- Rubin, D. B. (1976). Inference and missing data. *Biometrika*, 63(3), 581-592.
  <https://doi.org/10.1093/biomet/63.3.581>

## 13. `maps`

- Besag, J., York, J., & Mollié, A. (1991). Bayesian image restoration, with two
  applications in spatial statistics. *Annals of the Institute of Statistical
  Mathematics*, 43(1), 1-20. <https://doi.org/10.1007/BF00116466>
- Riebler, A., Sørbye, S. H., Simpson, D., & Rue, H. (2016). An intuitive Bayesian
  spatial model for disease mapping that accounts for scaling. *Statistical Methods in
  Medical Research*, 25(4), 1145-1165. <https://doi.org/10.1177/0962280216660421>
- Freni-Sterrantino, A., Ventrucci, M., & Rue, H. (2018). A note on intrinsic conditional
  autoregressive models for disconnected graphs. *Spatial and Spatio-temporal
  Epidemiology*, 26, 25-34. <https://doi.org/10.1016/j.sste.2018.04.002>
- Morris, M., et al. (2019). Bayesian hierarchical spatial models: Implementing the Besag
  York Mollié model in Stan. *Spatial and Spatio-temporal Epidemiology*, 31, 100301.
  <https://doi.org/10.1016/j.sste.2019.100301>
- Richardson, S., Thomson, A., Best, N., & Elliott, P. (2004). Interpreting posterior
  relative risk estimates in disease-mapping studies. *Environmental Health
  Perspectives*, 112(9), 1016-1025. <https://doi.org/10.1289/ehp.6740>

## 14. `decisions`

- Kruschke, J. K. (2021). Bayesian Analysis Reporting Guidelines. *Nature Human
  Behaviour*, 5(10), 1282-1291. <https://doi.org/10.1038/s41562-021-01177-7>
- Claxton, K. (1999). The irrelevance of inference: a decision-making approach to the
  stochastic evaluation of health care technologies. *Journal of Health Economics*,
  18(3), 341-364. <https://doi.org/10.1016/s0167-6296(98)00039-3>
- Gabry, J., et al. (2019). Visualization in Bayesian Workflow. *Journal of the Royal
  Statistical Society Series A: Statistics in Society*, 182(2), 389-402.
  <https://doi.org/10.1111/rssa.12378>
- Pauker, S. G., & Kassirer, J. P. (1980). The threshold approach to clinical decision
  making. *New England Journal of Medicine*, 302(20), 1109-1117.
  <https://doi.org/10.1056/NEJM198005153022003>
- Ades, A. E., Lu, G., & Claxton, K. (2004). Expected value of sample information
  calculations in medical decision modeling. *Medical Decision Making*, 24(2), 207-227.
  <https://doi.org/10.1177/0272989X04263162>
- Freedman, B. (1987). Equipoise and the ethics of clinical research. *New England Journal
  of Medicine*, 317(3), 141-145. <https://doi.org/10.1056/NEJM198707163170304>
