# References for the course on causal inference

For whoever writes a chapter of `content/lectures/causal-inference/`. The outline and the data
are in [lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from CrossRef. We did
**not** read the papers. Read the part that a chapter cites, or cite the paper only for what
its abstract says or for the idea it is known for. CrossRef gives a year of first appearance,
which can be one before the year of the volume.

## Textbooks

We saw the contents pages of those that are free online, not all pages, so cite them as
further reading only.

- Hernán, M. A., & Robins, J. M. *Causal Inference: What If*.
  <https://miguelhernan.org/whatifbook> The whole course.
- Cunningham, S. *Causal Inference: The Mixtape*. <https://mixtape.scunning.com/>
  Chapters `matching`, `threshold` to `synthetic`.
- Huntington-Klein, N. *The Effect*. <https://theeffectbook.net/> Chapters `diagrams`,
  `threshold` to `differences`.
- Barrett, M., D'Agostino McGowan, L., & Gerke, T. *Causal Inference in R*.
  <https://www.r-causal.org/> Chapters `question` to `robust`, `sensitivity`.

## Where experts disagree

- **Controls.** Adjust for causes of the treatment or of the outcome (VanderWeele), or
  draw the diagram first. Usually both.
- **Instruments.** The effect in compliers is what one gets, not always what one wants.
- **Machine learning.** It helps with the shape of a model, not with what was never
  measured.
- **Discontinuity with age in whole years.** Few distinct values near the line: be
  modest about the error.

## 1. `question`

- Hernán, M. A., Hsu, J., & Healy, B. (2019). A Second Chance to Get Causal Inference
  Right: A Classification of Data Science Tasks. *CHANCE*, 32(1), 42-49.
  <https://doi.org/10.1080/09332480.2019.1579578>
- Goetghebeur, E., et al. (2020). Formulating causal questions and principled
  statistical answers. *Statistics in Medicine*, 39(30), 4922-4948.
  <https://doi.org/10.1002/sim.8741>
- Rubin, D. B. (1974). Estimating causal effects of treatments in randomized and
  nonrandomized studies. *Journal of Educational Psychology*, 66(5), 688-701.
  <https://doi.org/10.1037/h0037350>

## 2. `diagrams`

- Greenland, S., Pearl, J., & Robins, J. M. (1999). Causal Diagrams for Epidemiologic
  Research. *Epidemiology*, 10(1), 37-48.
  <https://doi.org/10.1097/00001648-199901000-00008>
- Westreich, D., & Greenland, S. (2013). The Table 2 Fallacy: Presenting and
  Interpreting Confounder and Modifier Coefficients. *American Journal of Epidemiology*,
  177(4), 292-298. <https://doi.org/10.1093/aje/kws412>
- VanderWeele, T. J. (2019). Principles of confounder selection. *European Journal of
  Epidemiology*, 34(3), 211-219. <https://doi.org/10.1007/s10654-019-00494-6>

## 3. `selection`

- Hernán, M. A., Hernández-Díaz, S., & Robins, J. M. (2004). A Structural Approach to
  Selection Bias. *Epidemiology*, 15(5), 615-625.
  <https://doi.org/10.1097/01.ede.0000135174.63482.43>
- Preston, S. H., & Stokes, A. (2014). Obesity Paradox. *Epidemiology*, 25(3), 454-461.
  <https://doi.org/10.1097/ede.0000000000000075>

## 4. `matching`

- Stuart, E. A. (2010). Matching Methods for Causal Inference: A Review and a Look
  Forward. *Statistical Science*, 25(1), 1-21. <https://doi.org/10.1214/09-sts313>
- Dehejia, R. H., & Wahba, S. (1999). Causal Effects in Nonexperimental Studies:
  Reevaluating the Evaluation of Training Programs. *Journal of the American Statistical
  Association*, 94(448), 1053-1062. <https://doi.org/10.1080/01621459.1999.10473858>
- Austin, P. C. (2011). An Introduction to Propensity Score Methods for Reducing the
  Effects of Confounding in Observational Studies. *Multivariate Behavioral Research*,
  46(3), 399-424. <https://doi.org/10.1080/00273171.2011.568786>

## 5. `overlap`

- Li, F., & Thomas, L. E. (2018). Addressing Extreme Propensity Scores via the Overlap
  Weights. *American Journal of Epidemiology*, . <https://doi.org/10.1093/aje/kwy201>
- Westreich, D., & Cole, S. R. (2010). Invited Commentary: Positivity in Practice.
  *American Journal of Epidemiology*, 171(6), 674-677.
  <https://doi.org/10.1093/aje/kwp436>
- Hainmueller, J. (2012). Entropy Balancing for Causal Effects: A Multivariate
  Reweighting Method to Produce Balanced Samples in Observational Studies. *Political
  Analysis*, 20(1), 25-46. <https://doi.org/10.1093/pan/mpr025>

## 6. `robust`

- Luque‐Fernandez, M. A., Schomaker, M., Rachet, B., & Schnitzer, M. E. (2018). Targeted
  maximum likelihood estimation for a binary treatment: A tutorial. *Statistics in
  Medicine*, 37(16), 2530-2546. <https://doi.org/10.1002/sim.7628>
- Chernozhukov, V., et al. (2018). Double/debiased machine learning for treatment and
  structural parameters. *The Econometrics Journal*, 21(1), C1-C68.
  <https://doi.org/10.1111/ectj.12097>

## 7. `instruments`

- Sommer, A., & Zeger, S. L. (1991). On estimating efficacy from clinical trials.
  *Statistics in Medicine*, 10(1), 45-52. <https://doi.org/10.1002/sim.4780100110>
- Angrist, J. D., Imbens, G. W., & Rubin, D. B. (1996). Identification of Causal Effects
  Using Instrumental Variables. *Journal of the American Statistical Association*,
  91(434), 444-455. <https://doi.org/10.1080/01621459.1996.10476902>
- Hernán, M. A., & Robins, J. M. (2006). Instruments for Causal Inference.
  *Epidemiology*, 17(4), 360-372. <https://doi.org/10.1097/01.ede.0000222409.00878.37>
- Davey Smith, G., & Hemani, G. (2014). Mendelian randomization: genetic anchors for
  causal inference in epidemiological studies. *Human Molecular Genetics*, 23(R1),
  R89-R98. <https://doi.org/10.1093/hmg/ddu328>
- Skrivankova, V. W., et al. (2021). Strengthening the Reporting of Observational
  Studies in Epidemiology Using Mendelian Randomization. *JAMA*, 326(16), 1614.
  <https://doi.org/10.1001/jama.2021.18236>

## 8. `threshold`

- Card, D., Dobkin, C., & Maestas, N. (2009). Does Medicare Save Lives? *. *Quarterly
  Journal of Economics*, 124(2), 597-636. <https://doi.org/10.1162/qjec.2009.124.2.597>
- Bor, J., et al. (2014). Regression Discontinuity Designs in Epidemiology.
  *Epidemiology*, 25(5), 729-737. <https://doi.org/10.1097/EDE.0000000000000138>
- Imbens, G. W., & Lemieux, T. (2008). Regression discontinuity designs: A guide to
  practice. *Journal of Econometrics*, 142(2), 615-635.
  <https://doi.org/10.1016/j.jeconom.2007.05.001>

## 9. `differences`

- Kessler, J., & Roth, A. (2014). Don't Take 'No' For An Answer: An Experiment With
  Actual Organ Donor Registrations. National Bureau of Economic Research.
  <https://doi.org/10.3386/w20378>
- Wing, C., Simon, K., & Bello-Gomez, R. A. (2018). Designing Difference in Difference
  Studies: Best Practices for Public Health Policy Research. *Annual Review of Public
  Health*, 39(1), 453-469. <https://doi.org/10.1146/annurev-publhealth-040617-013507>
- Goodman-Bacon, A. (2021). Difference-in-differences with variation in treatment
  timing. *Journal of Econometrics*, 225(2), 254-277.
  <https://doi.org/10.1016/j.jeconom.2021.03.014>
- Callaway, B., & Sant’Anna, P. H. C. (2021). Difference-in-Differences with multiple
  time periods. *Journal of Econometrics*, 225(2), 200-230.
  <https://doi.org/10.1016/j.jeconom.2020.12.001>

## 10. `synthetic`

- Abadie, A., Diamond, A., & Hainmueller, J. (2010). Synthetic Control Methods for
  Comparative Case Studies: Estimating the Effect of California’s Tobacco Control
  Program. *Journal of the American Statistical Association*, 105(490), 493-505.
  <https://doi.org/10.1198/jasa.2009.ap08746>
- Brodersen, K. H., et al. (2015). Inferring causal impact using Bayesian structural
  time-series models. *The Annals of Applied Statistics*, 9(1), 247-274.
  <https://doi.org/10.1214/14-AOAS788>

## 11. `target-trial`

- Hernán, M. A., & Robins, J. M. (2016). Using Big Data to Emulate a Target Trial When a
  Randomized Trial Is Not Available: Table 1. *American Journal of Epidemiology*,
  183(8), 758-764. <https://doi.org/10.1093/aje/kwv254>
- Cashin, A. G., et al. (2025). Transparent Reporting of Observational Studies Emulating
  a Target Trial—The TARGET Statement. *JAMA*, 334(12), 1084.
  <https://doi.org/10.1001/jama.2025.13350>
- Dickerman, B. A., et al. (2019). Avoidable flaws in observational analyses: an
  application to statins and cancer. *Nature Medicine*, 25(10), 1601-1606.
  <https://doi.org/10.1038/s41591-019-0597-x>
- Suissa, S. (2008). Immortal Time Bias in Pharmacoepidemiology. *American Journal of
  Epidemiology*, 167(4), 492-499. <https://doi.org/10.1093/aje/kwm324>

## 12. `time-varying`

- Robins, J. M., Hernán, M. Á., & Brumback, B. (2000). Marginal Structural Models and
  Causal Inference in Epidemiology. *Epidemiology*, 11(5), 550-560.
  <https://doi.org/10.1097/00001648-200009000-00011>
- Daniel, R. M., et al. (2012). Methods for dealing with time‐dependent confounding.
  *Statistics in Medicine*, 32(9), 1584-1618. <https://doi.org/10.1002/sim.5686>
- Taubman, S. L., Robins, J. M., Mittleman, M. A., & Hernán, M. A. (2009). Intervening
  on risk factors for coronary heart disease: an application of the parametric
  g-formula. *International Journal of Epidemiology*, 38(6), 1599-1611.
  <https://doi.org/10.1093/ije/dyp192>
- Cole, S. R., & Hernan, M. A. (2008). Constructing Inverse Probability Weights for
  Marginal Structural Models. *American Journal of Epidemiology*, 168(6), 656-664.
  <https://doi.org/10.1093/aje/kwn164>

## 13. `heterogeneity`

- Kent, D. M., Steyerberg, E., & van Klaveren, D. (2018). Personalized evidence based
  medicine: predictive approaches to heterogeneous treatment effects. *BMJ*, , k4245.
  <https://doi.org/10.1136/bmj.k4245>
- Künzel, S. R., Sekhon, J. S., Bickel, P. J., & Yu, B. (2019). Metalearners for
  estimating heterogeneous treatment effects using machine learning. *Proceedings of the
  National Academy of Sciences*, 116(10), 4156-4165.
  <https://doi.org/10.1073/pnas.1804597116>
- Kent, D. M., et al. (2020). The Predictive Approaches to Treatment effect Heterogeneity
  (PATH) Statement. *Annals of Internal Medicine*, 172(1), 35-45.
  <https://doi.org/10.7326/M18-3667>
- Athey, S., & Imbens, G. (2016). Recursive partitioning for heterogeneous causal
  effects. *Proceedings of the National Academy of Sciences*, 113(27), 7353-7360.
  <https://doi.org/10.1073/pnas.1510489113>
- Wallach, J. D., et al. (2017). Evaluation of Evidence of Statistical Support and
  Corroboration of Subgroup Claims in Randomized Clinical Trials. *JAMA Internal
  Medicine*, 177(4), 554-560. <https://doi.org/10.1001/jamainternmed.2016.9125>
- Rothwell, P. M. (2005). Subgroup analysis in randomised controlled trials: importance,
  indications, and interpretation. *The Lancet*, 365(9454), 176-186.
  <https://doi.org/10.1016/S0140-6736(05)17709-5>

## 14. `sensitivity`

- Lipsitch, M., Tchetgen Tchetgen, E., & Cohen, T. (2010). Negative Controls.
  *Epidemiology*, 21(3), 383-388. <https://doi.org/10.1097/EDE.0b013e3181d61eeb>
- Lash, T. L., et al. (2014). Good practices for quantitative bias analysis.
  *International Journal of Epidemiology*, 43(6), 1969-1985.
  <https://doi.org/10.1093/ije/dyu149>
- Lawlor, D. A., Tilling, K., & Davey Smith, G. (2016). Triangulation in aetiological
  epidemiology. *International Journal of Epidemiology*, 45(6), 1866-1886.
  <https://doi.org/10.1093/ije/dyw314>
- VanderWeele, T. J., & Ding, P. (2017). Sensitivity Analysis in Observational Research:
  Introducing the E-Value. *Annals of Internal Medicine*, 167(4), 268-274.
  <https://doi.org/10.7326/M16-2607>
- VanderWeele, T. J., & Arah, O. A. (2011). Bias formulas for sensitivity analysis of
  unmeasured confounding for general outcomes, treatments, and confounders.
  *Epidemiology*, 22(1), 42-52. <https://doi.org/10.1097/EDE.0b013e3181f74493>
- Cinelli, C., & Hazlett, C. (2020). Making sense of sensitivity: extending omitted
  variable bias. *Journal of the Royal Statistical Society Series B*, 82(1), 39-67.
  <https://doi.org/10.1111/rssb.12348>
- Patrick, D. L., et al. (1994). The validity of self-reported smoking: a review and
  meta-analysis. *American Journal of Public Health*, 84(7), 1086-1093.
  <https://doi.org/10.2105/AJPH.84.7.1086>
- Aubin, H. J., et al. (2012). Weight gain in smokers after quitting cigarettes:
  meta-analysis. *BMJ*, 345, e4439. <https://doi.org/10.1136/bmj.e4439>
- Freathy, R. M., et al. (2011). Genetic variation at CHRNA5-CHRNA3-CHRNB4 interacts with
  smoking status to influence body mass index. *International Journal of Epidemiology*,
  40(6), 1617-1628. <https://doi.org/10.1093/ije/dyr077>
