# References for the course on time series

For whoever writes a chapter of `content/lectures/time-series/`. The outline and the data
are in [lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from CrossRef. We did
**not** read the papers. Read the part that a chapter cites, or cite the paper only for what
its abstract says or for the idea it is known for. CrossRef gives a year of first appearance,
which can be one before the year of the volume.

## Textbooks

We saw the contents pages of those that are free online, not all pages, so cite them as
further reading only.

- Hyndman, R. J., & Athanasopoulos, G. *Forecasting: Principles and Practice* (3rd ed.).
  <https://otexts.com/fpp3/> Chapters `decomposition` to `regression`, `many`,
  `practice`.
- Golyandina, N., & Zhigljavsky, A. (2020). *Singular Spectrum Analysis for Time Series*
  (2nd ed.). Springer. <https://doi.org/10.1007/978-3-662-62436-4> Chapter
  `decomposition`.
- The manual pages of `arima`, `StructTS`, `HoltWinters` and `stl` in R, each with its
  sources.

## Where experts disagree

- **SSA or a model.** SSA assumes little and leaves window and grouping to you; a model
  assumes more and gives intervals (Golyandina 2020 discusses its place).
- **Baselines for excess deaths.** With or without a trend, how many years: the answers
  differ by a fifth or more. Show several.
- **Unit-root tests.** They have little power in short series; look at the picture and
  at forecasts too.

## 1. `order`

- Bhaskaran, K., et al. (2013). Time series regression studies in environmental
  epidemiology. *International Journal of Epidemiology*, 42(4), 1187-1195.
  <https://doi.org/10.1093/ije/dyt092>
- Petropoulos, F., et al. (2022). Forecasting: theory and practice. *International
  Journal of Forecasting*, 38(3), 705-871.
  <https://doi.org/10.1016/j.ijforecast.2021.11.001>

## 2. `decomposition`

- Golyandina, N., & Zhigljavsky, A. (2020). Singular Spectrum Analysis for Time Series.
  Springer Berlin Heidelberg. <https://doi.org/10.1007/978-3-662-62436-4>
- Golyandina, N., Nekrutkin, V., & Zhigljavsky, A. (2001). Analysis of Time Series
  Structure. Chapman and Hall/CRC. <https://doi.org/10.1201/9781420035841>
- Golyandina, N., & Korobeynikov, A. (2014). Basic Singular Spectrum Analysis and
  forecasting with R. *Computational Statistics & Data Analysis*, 71, 934-954.
  <https://doi.org/10.1016/j.csda.2013.04.009>
- Golyandina, N. (2020). Particularities and commonalities of singular spectrum analysis
  as a method of time series analysis and signal processing. *WIREs Computational
  Statistics*, 12(4). <https://doi.org/10.1002/wics.1487>

## 3. `stationarity`

- Yule, G. U. (1926). Why do we Sometimes get Nonsense-Correlations between
  Time-Series?--A Study in Sampling and the Nature of Time-Series. *Journal of the Royal
  Statistical Society*, 89(1), 1. <https://doi.org/10.2307/2341482>
- Granger, C. W. J., & Newbold, P. (1974). Spurious regressions in econometrics.
  *Journal of Econometrics*, 2(2), 111-120.
  <https://doi.org/10.1016/0304-4076(74)90034-7>
- Dickey, D. A., & Fuller, W. A. (1979). Distribution of the Estimators for
  Autoregressive Time Series With a Unit Root. *Journal of the American Statistical
  Association*, 74(366), 427. <https://doi.org/10.2307/2286348>
- Kwiatkowski, D., Phillips, P. C. B., Schmidt, P., & Shin, Y. (1992). Testing the null
  hypothesis of stationarity against the alternative of a unit root. *Journal of
  Econometrics*, 54(1-3), 159-178. <https://doi.org/10.1016/0304-4076(92)90104-y>

## 4. `arima`

- Bhaskaran, K., et al. (2013). Time series regression studies in environmental
  epidemiology. *International Journal of Epidemiology*, 42(4), 1187-1195.
  <https://doi.org/10.1093/ije/dyt092>
- Schaffer, A. L., Dobbins, T. A., & Pearson, S. (2021). Interrupted time series
  analysis using autoregressive integrated moving average (ARIMA) models: a guide for
  evaluating large-scale health interventions. *BMC Medical Research Methodology*,
  21(1). <https://doi.org/10.1186/s12874-021-01235-8>

## 5. `smoothing`

- Hyndman, R. J., Koehler, A. B., Snyder, R. D., & Grose, S. (2002). A state space
  framework for automatic forecasting using exponential smoothing methods.
  *International Journal of Forecasting*, 18(3), 439-454.
  <https://doi.org/10.1016/S0169-2070(01)00110-8>

## 6. `scoring`

- Gneiting, T., & Raftery, A. E. (2007). Strictly Proper Scoring Rules, Prediction, and
  Estimation. *Journal of the American Statistical Association*, 102(477), 359-378.
  <https://doi.org/10.1198/016214506000001437>
- Bosse, N. I., Abbott, S., Cori, A., van Leeuwen, E., Bracher, J., & Funk, S. (2023).
  Scoring epidemiological forecasts on transformed scales. *PLOS Computational Biology*,
  19(8), e1011393. <https://doi.org/10.1371/journal.pcbi.1011393>
- Bracher, J., Ray, E. L., Gneiting, T., & Reich, N. G. (2021). Evaluating epidemic
  forecasts in an interval format. *PLOS Computational Biology*, 17(2), e1008618.
  <https://doi.org/10.1371/journal.pcbi.1008618>
- Wang, X., Hyndman, R. J., Li, F., & Kang, Y. (2023). Forecast combinations: An over
  50-year review. *International Journal of Forecasting*, 39(4), 1518-1547.
  <https://doi.org/10.1016/j.ijforecast.2022.11.005>

## 7. `regression`

- Lowe, R., et al. (2018). Nonlinear and delayed impacts of climate on dengue risk in
  Barbados: A modelling study. *PLOS Medicine*, 15(7), e1002613.
  <https://doi.org/10.1371/journal.pmed.1002613>
- Bhaskaran, K., et al. (2013). Time series regression studies in environmental
  epidemiology. *International Journal of Epidemiology*, 42(4), 1187-1195.
  <https://doi.org/10.1093/ije/dyt092>

## 8. `counts`

- Fokianos, K., Rahbek, A., & Tjøstheim, D. (2009). Poisson Autoregression. *Journal of
  the American Statistical Association*, 104(488), 1430-1439.
  <https://doi.org/10.1198/jasa.2009.tm08270>
- Paul, M., Held, L., & Toschke, A. M. (2008). Multivariate modelling of infectious
  disease surveillance data. *Statistics in Medicine*, 27(29), 6250-6267.
  <https://doi.org/10.1002/sim.3440>
- O'Hara, R. B., & Kotze, D. J. (2010). Do not log-transform count data. *Methods in
  Ecology and Evolution*, 1(2), 118-122. <https://doi.org/10.1111/j.2041-210X.2010.00021.x>
- Held, L., Höhle, M., & Hofmann, M. (2005). A statistical framework for the analysis of
  multivariate infectious disease surveillance counts. *Statistical Modelling*, 5(3),
  187-199. <https://doi.org/10.1191/1471082x05st098oa>
- Meyer, S., Held, L., & Höhle, M. (2017). Spatio-temporal analysis of epidemic phenomena
  using the R package surveillance. *Journal of Statistical Software*, 77(11).
  <https://doi.org/10.18637/jss.v077.i11>
- Czado, C., Gneiting, T., & Held, L. (2009). Predictive model assessment for count data.
  *Biometrics*, 65(4), 1254-1261. <https://doi.org/10.1111/j.1541-0420.2009.01191.x>

## 9. `exposure`

- Gasparrini, A., Armstrong, B., & Kenward, M. G. (2010). Distributed lag non‐linear
  models. *Statistics in Medicine*, 29(21), 2224-2234.
  <https://doi.org/10.1002/sim.3940>
- Gasparrini, A., et al. (2015). Mortality risk attributable to high and low ambient
  temperature: a multicountry observational study. *The Lancet*, 386(9991), 369-375.
  <https://doi.org/10.1016/S0140-6736(14)62114-0>
- Armstrong, B. G., Gasparrini, A., & Tobias, A. (2014). Conditional Poisson models: a
  flexible alternative to conditional logistic case cross-over analysis. *BMC Medical
  Research Methodology*, 14(1). <https://doi.org/10.1186/1471-2288-14-122>

## 10. `intervention`

- Harvey, A. C., & Durbin, J. (1986). The Effects of Seat Belt Legislation on British
  Road Casualties: A Case Study in Structural Time Series Modelling. *Journal of the
  Royal Statistical Society. Series A (General)*, 149(3), 187.
  <https://doi.org/10.2307/2981553>
- Lopez Bernal, J., Cummins, S., & Gasparrini, A. (2016). Interrupted time series
  regression for the evaluation of public health interventions: a tutorial.
  *International Journal of Epidemiology*, , dyw098.
  <https://doi.org/10.1093/ije/dyw098>
- Lopez Bernal, J., Cummins, S., & Gasparrini, A. (2018). The use of controls in
  interrupted time series studies of public health interventions. *International Journal
  of Epidemiology*, 47(6), 2082-2093. <https://doi.org/10.1093/ije/dyy135>
- Schaffer, A. L., Dobbins, T. A., & Pearson, S. (2021). Interrupted time series
  analysis using autoregressive integrated moving average (ARIMA) models: a guide for
  evaluating large-scale health interventions. *BMC Medical Research Methodology*,
  21(1). <https://doi.org/10.1186/s12874-021-01235-8>
- Brodersen, K. H., et al. (2015). Inferring causal impact using Bayesian structural
  time-series models. *The Annals of Applied Statistics*, 9(1), 247-274.
  <https://doi.org/10.1214/14-AOAS788>

## 11. `excess`

- Karlinsky, A., & Kobak, D. (2021). Tracking excess mortality across countries during
  the COVID-19 pandemic with the World Mortality Dataset. *eLife*, 10.
  <https://doi.org/10.7554/eLife.69336>
- Nepomuceno, M. R., Klimkin, I., Jdanov, D. A., Alustiza-Galarza, A., & Shkolnikov,
  V. M. (2022). Sensitivity Analysis of Excess Mortality due to the COVID-19 Pandemic.
  *Population and Development Review*, 48(2), 279-302.
  <https://doi.org/10.1111/padr.12475>
- Msemburi, W., et al. (2023). The WHO estimates of excess mortality associated with the
  COVID-19 pandemic. *Nature*, 613(7942), 130-137.
  <https://doi.org/10.1038/s41586-022-05522-2>
- Rossen, L. M., et al. (2020). Excess Deaths Associated with COVID-19, by Age and Race
  and Ethnicity, United States, January 26-October 3, 2020. *Morbidity and Mortality
  Weekly Report*, 69(42), 1522-1527. <https://doi.org/10.15585/mmwr.mm6942e2>
- Stokes, A. C., et al. (2021). COVID-19 and excess mortality in the United States: A
  county-level analysis. *PLOS Medicine*, 18(5), e1003571.
  <https://doi.org/10.1371/journal.pmed.1003571>

## 12. `state-space`

- Kalman, R. E. (1960). A New Approach to Linear Filtering and Prediction Problems.
  *Journal of Basic Engineering*, 82(1), 35-45. <https://doi.org/10.1115/1.3662552>
- Harvey, A. C., & Durbin, J. (1986). The Effects of Seat Belt Legislation on British
  Road Casualties: A Case Study in Structural Time Series Modelling. *Journal of the
  Royal Statistical Society. Series A (General)*, 149(3), 187.
  <https://doi.org/10.2307/2981553>
- Golyandina, N., & Korobeynikov, A. (2014). Basic Singular Spectrum Analysis and
  forecasting with R. *Computational Statistics & Data Analysis*, 71, 934-954.
  <https://doi.org/10.1016/j.csda.2013.04.009>
- Durbin, J., & Koopman, S. J. (2012). *Time Series Analysis by State Space Methods*
  (2nd ed.). Oxford University Press.
  <https://doi.org/10.1093/acprof:oso/9780199641178.001.0001>
- Harvey, A. C. (1990). *Forecasting, Structural Time Series Models and the Kalman
  Filter*. Cambridge University Press. <https://doi.org/10.1017/CBO9781107049994>
- Kondrashov, D., & Ghil, M. (2006). Spatio-temporal filling of missing points in
  geophysical data sets. *Nonlinear Processes in Geophysics*, 13(2), 151-159.
  <https://doi.org/10.5194/npg-13-151-2006>
- Golyandina, N., & Osipov, E. (2007). The "Caterpillar"-SSA method for analysis of time
  series with missing values. *Journal of Statistical Planning and Inference*, 137(8),
  2642-2653. <https://doi.org/10.1016/j.jspi.2006.05.014>

## 13. `many`

- Granger, C. W. J. (1969). Investigating Causal Relations by Econometric Models and
  Cross-spectral Methods. *Econometrica*, 37(3), 424. <https://doi.org/10.2307/1912791>
- Wickramasuriya, S. L., Athanasopoulos, G., & Hyndman, R. J. (2018). Optimal Forecast
  Reconciliation for Hierarchical and Grouped Time Series Through Trace Minimization.
  *Journal of the American Statistical Association*, 114(526), 804-819.
  <https://doi.org/10.1080/01621459.2018.1448825>
- Cummings, D. A. T., et al. (2004). Travelling waves in the occurrence of dengue
  haemorrhagic fever in Thailand. *Nature*, 427, 344-347.
  <https://doi.org/10.1038/nature02225>
- van Panhuis, W. G., et al. (2015). Region-wide synchrony and traveling waves of dengue
  across eight countries in Southeast Asia. *Proceedings of the National Academy of
  Sciences*, 112(42), 13069-13074. <https://doi.org/10.1073/pnas.1501375112>

## 14. `practice`

- Pollett, S., et al. (2021). Recommended reporting items for epidemic forecasting and
  prediction research: The EPIFORGE 2020 guidelines. *PLOS Medicine*, 18(10), e1003793.
  <https://doi.org/10.1371/journal.pmed.1003793>
- Petropoulos, F., et al. (2022). Forecasting: theory and practice. *International
  Journal of Forecasting*, 38(3), 705-871.
  <https://doi.org/10.1016/j.ijforecast.2021.11.001>
- Johansson, M. A., et al. (2019). An open challenge to advance probabilistic forecasting
  for dengue epidemics. *Proceedings of the National Academy of Sciences*, 116(48),
  24268-24274. <https://doi.org/10.1073/pnas.1909865116>
- Utarini, A., et al. (2021). Efficacy of *Wolbachia*-infected mosquito deployments for the
  control of dengue. *New England Journal of Medicine*, 384(23), 2177-2186.
  <https://doi.org/10.1056/NEJMoa2030243>
- Howerton, E., et al. (2023). Evaluation of the US COVID-19 Scenario Modeling Hub for
  informing pandemic response under uncertainty. *Nature Communications*, 14, 7260.
  <https://doi.org/10.1038/s41467-023-42680-x>
- Moran, K. R., et al. (2016). Epidemic forecasting is messier than weather forecasting:
  the role of human behavior and internet data streams in epidemic forecast. *Journal of
  Infectious Diseases*, 214(suppl 4), S404-S408. <https://doi.org/10.1093/infdis/jiw375>
