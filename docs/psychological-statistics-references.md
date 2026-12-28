# References for the psychology course

For whoever writes a chapter of `content/lectures/psychological-statistics/`. The outline and the
data are in [lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from CrossRef, and
OpenAlex marks none as retracted. The notes rest on **titles, abstracts and general
knowledge**, unless they say *Read*. Read the part that a chapter cites, or cite the paper
only for what its abstract says, or for the idea it is known for. *Guidance* and *Tutorial*
mean advice by experts, not evidence that the advice works. "Open" is what OpenAlex says.

## Textbooks

We saw the contents, not the pages, so cite them as further reading only.

- Navarro, D. *Learning Statistics with R*. CC BY-SA. <https://learningstatisticswithr.com/>
  Chapters `constructs` to `regression`.
- Petersen, I. T. *Principles of Psychological Assessment: With Applied Examples in R*.
  CC BY. <https://isaactpetersen.github.io/Principles-Psychological-Assessment/>
  Chapters `constructs`, `reliability` to `irt`.
- Kline, R. B. (2023). *Principles and Practice of Structural Equation Modeling* (5th
  ed.). Guilford Press. Chapters `cfa`, `invariance`, `path` and `sem`.

## Where experts disagree

- **Averaging Likert answers.** Usually harmless for long sums, not always for one item
  (Liddell and Kruschke, Rhemtulla et al.).
- **Alpha.** Some drop it (McNeish); others say what matters is which omega (Flora).
- **Cut-offs for fit.** Hu and Bentler gave numbers; Marsh et al. warn against using them
  as laws.
- **Random effects.** Maximal (Barr et al.) or as many as the data support (Matuschek et
  al.).
- **Mediation.** An arithmetic of paths (Preacher and Hayes) or a causal claim that needs
  assumptions (Imai et al.).

## The whole course

- Blanca et al. (2018). Current Practices in Data Analysis Procedures in Psychology:
  What Has Changed? *Frontiers in Psychology*, 9, 2558.
  <https://doi.org/10.3389/fpsyg.2018.02558> *Review of 288 papers, mostly of 2017.*
  What psychologists run: ANOVA and regression lead; SEM, factor analysis and multilevel
  models grow. Open.
- Appelbaum et al. (2018). Journal article reporting standards for quantitative research
  in psychology: The APA Publications and Communications Board task force report.
  *American Psychologist*, 73(1), 3–25. <https://doi.org/10.1037/amp0000191> *Guidance.*
  The reporting standards of the American Psychological Association (JARS). Open.
- Su et al. (2024). Temporal dynamics in psychological assessments: a novel dataset with
  scales and response times. *Scientific Data*, 11(1), 1046.
  <https://doi.org/10.1038/s41597-024-03888-8> The paper of `mind.csv`. Open: read it
  before describing the students or the scoring.
- Fleet et al. (1996). Panic disorder in emergency department chest pain patients:
  Prevalence, comorbidity, suicidal ideation, and physician recognition. *The American
  Journal of Medicine*, 101(4), 371–380. <https://doi.org/10.1016/s0002-9343(96)00224-0>
  Panic disorder among patients with chest pain in an emergency department. Read the
  abstract before citing a number; those are not our patients.
- Lichtman et al. (2014). Depression as a Risk Factor for Poor Prognosis Among Patients
  With Acute Coronary Syndrome: Systematic Review and Recommendations. *Circulation*,
  129(12), 1350–1369. <https://doi.org/10.1161/CIR.0000000000000019> *Systematic review
  and statement.* Depression and prognosis after an acute coronary syndrome. Open.

## 1. `constructs`

- Kroenke et al. (2001). The PHQ-9. *Journal of General Internal Medicine*, 16(9),
  606–613. <https://doi.org/10.1046/j.1525-1497.2001.016009606.x> The PHQ-9 and its
  bands (5, 10, 15, 20). Open.
- Spitzer et al. (2006). A Brief Measure for Assessing Generalized Anxiety Disorder.
  *Archives of Internal Medicine*, 166(10), 1092.
  <https://doi.org/10.1001/archinte.166.10.1092> The GAD-7.
- Bastien (2001). Validation of the Insomnia Severity Index as an outcome measure for
  insomnia research. *Sleep Medicine*, 2(4), 297–307.
  <https://doi.org/10.1016/S1389-9457(00)00065-4> The Insomnia Severity Index.
- Cohen et al. (1983). A Global Measure of Perceived Stress. *Journal of Health and
  Social Behavior*, 24(4), 385. <https://doi.org/10.2307/2136404> The Perceived Stress
  Scale, 14 items, seven of them worded positively.
- Meade and Craig (2012). Identifying careless responses in survey data. *Psychological
  Methods*, 17(3), 437–455. <https://doi.org/10.1037/a0028085> Ways to find careless
  answers, compared.
- Curran (2016). Methods for the detection of carelessly invalid responses in survey
  data. *Journal of Experimental Social Psychology*, 66, 4–19.
  <https://doi.org/10.1016/j.jesp.2015.07.006> *Guidance.* The same, with response time
  and same-button answers. Open copy.
- Flake and Fried (2020). Measurement Schmeasurement: Questionable Measurement Practices
  and How to Avoid Them. *Advances in Methods and Practices in Psychological Science*,
  3(4), 456–465. <https://doi.org/10.1177/2515245920952393> *Guidance.* Questionable
  measurement practices. Open copy.

## 2. `effect`

- Lakens (2013). Calculating and reporting effect sizes to facilitate cumulative
  science: a practical primer for t-tests and ANOVAs. *Frontiers in Psychology*, 4.
  <https://doi.org/10.3389/fpsyg.2013.00863> *Guidance.* Which effect size for which
  design. Open.
- Lakens et al. (2018). Equivalence Testing for Psychological Research: A Tutorial.
  *Advances in Methods and Practices in Psychological Science*, 1(2), 259–269.
  <https://doi.org/10.1177/2515245918770963> *Tutorial.* Equivalence tests and the
  smallest effect of interest. Open.
- Funder and Ozer (2019). Evaluating Effect Size in Psychological Research: Sense and
  Nonsense. *Advances in Methods and Practices in Psychological Science*, 2(2), 156–168.
  <https://doi.org/10.1177/2515245919847202> What a small effect may still mean. Open.
- Löwe et al. (2004). Monitoring Depression Treatment Outcomes With the Patient Health
  Questionnaire-9. *Medical Care*, 42(12), 1194–1201.
  <https://doi.org/10.1097/00005650-200412000-00006> Change on the PHQ-9 during
  treatment: a five-point change as clinically significant. Check the abstract.
- Bauer-Staeb et al. (2021). Effective dose 50 method as the minimal clinically
  important difference: Evidence from depression trials. *Journal of Clinical
  Epidemiology*, 137, 200–208. <https://doi.org/10.1016/j.jclinepi.2021.04.002> Smallest
  important difference from depression trials. Open: read before citing a number.

## 3. `anova`

- Lakens (2013), <https://doi.org/10.3389/fpsyg.2013.00863> See `effect`: partial and
  generalised eta squared.
- Lüdtke and Robitzsch (2025). ANCOVA versus Change Score for the Analysis of Two-Wave
  Data. *The Journal of Experimental Education*, 93(2), 363–395.
  <https://doi.org/10.1080/00220973.2023.2246187> ANCOVA against change scores for two
  waves. Open.
- Pierce et al. (2004). Cautionary Note on Reporting Eta-Squared Values from Multifactor
  ANOVA Designs. *Educational and Psychological Measurement*, 64(6), 916–924.
  <https://doi.org/10.1177/0013164404264848> Eta squared and partial eta squared are
  often mixed up.
- Bland and Altman (2011). Comparisons against baseline within randomised groups are
  often used and can be highly misleading. *Trials*, 12, 264.
  <https://doi.org/10.1186/1745-6215-12-264> *Read: part.* Open.
- Nieuwenhuis et al. (2011). Erroneous analyses of interactions in neuroscience: a
  problem of significance. *Nature Neuroscience*, 14(9), 1105–1107.
  <https://doi.org/10.1038/nn.2886> *Read: abstract.*
- Vickers and Altman (2001). Analysing controlled trials with baseline and follow up
  measurements. *BMJ*, 323(7321), 1123–1124.
  <https://doi.org/10.1136/bmj.323.7321.1123> *Read: all.* *Guidance.*
- Olejnik and Algina (2003). Generalized eta and omega squared statistics: Measures of
  effect size for some common research designs. *Psychological Methods*, 8(4), 434–447.
  <https://doi.org/10.1037/1082-989X.8.4.434> *Read: abstract.*

## 4. `regression`

- Wysocki et al. (2022). Statistical Control Requires Causal Justification. *Advances in
  Methods and Practices in Psychological Science*, 5(2), 25152459221095823.
  <https://doi.org/10.1177/25152459221095823> A control needs a causal reason. Open.
- Rohrer (2018). Thinking Clearly About Correlations and Causation: Graphical Causal
  Models for Observational Data. *Advances in Methods and Practices in Psychological
  Science*, 1(1), 27–42. <https://doi.org/10.1177/2515245917745629> *Tutorial.* Causal
  graphs for observational data. Open.
- MacCallum et al. (2002). On the practice of dichotomization of quantitative variables.
  *Psychological Methods*, 7(1), 19–40. <https://doi.org/10.1037/1082-989X.7.1.19> What
  cutting a score in two throws away. Open copy.
- Rohrer and Arslan (2021). Precise answers to vague questions: issues with interactions.
  *Advances in Methods and Practices in Psychological Science*, 4(2).
  <https://doi.org/10.1177/25152459211007368> *Read: abstract.* An interaction can depend
  on the scale of the outcome.
- Domingue et al. (2024). Ubiquitous bias and false discovery due to model
  misspecification in analysis of statistical interactions. *Psychological Methods*,
  29(6), 1164–1179. <https://doi.org/10.1037/met0000532> *Read: abstract.* The wrong model
  for the outcome can invent an interaction.
- Morin et al. (2011). The Insomnia Severity Index: psychometric indicators to detect
  insomnia cases and evaluate treatment response. *Sleep*, 34(5), 601–608.
  <https://doi.org/10.1093/sleep/34.5.601> *Read: abstract.* A cut-off of 10 in the
  community.

## 5. `ordinal`

- Bürkner and Vuorre (2019). Ordinal Regression Models in Psychology: A Tutorial.
  *Advances in Methods and Practices in Psychological Science*, 2(1), 77–101.
  <https://doi.org/10.1177/2515245918823199> *Tutorial.* Ordinal models in psychology.
  Bayesian code; the ideas carry over. Open copy.
- Liddell and Kruschke (2018). Analyzing ordinal data with metric models: What could
  possibly go wrong? *Journal of Experimental Social Psychology*, 79, 328–348.
  <https://doi.org/10.1016/j.jesp.2018.08.009> What goes wrong when ordered answers are
  averaged. Open copy.
- Gambarota and Altoè (2024). Ordinal regression models made easy: A tutorial on
  parameter interpretation, data simulation and power analysis. *International Journal
  of Psychology*, 59(6), 1263–1292. <https://doi.org/10.1002/ijop.13243> *Tutorial.*
  Reading the parameters. Open.

## 6. `reliability`

- Sijtsma (2009). On the Use, the Misuse, and the Very Limited Usefulness of Cronbach’s
  Alpha. *Psychometrika*, 74(1), 107–120. <https://doi.org/10.1007/s11336-008-9101-0>
  What alpha is not. Open.
- McNeish (2018). Thanks coefficient alpha, we’ll take it from here. *Psychological
  Methods*, 23(3), 412–433. <https://doi.org/10.1037/met0000144> For omega, against
  alpha.
- Flora (2020). Your Coefficient Alpha Is Probably Wrong, but Which Coefficient Omega Is
  Right? A Tutorial on Using R to Obtain Better Reliability Estimates. *Advances in
  Methods and Practices in Psychological Science*, 3(4), 484–501.
  <https://doi.org/10.1177/2515245920951747> *Tutorial in R.* Which omega. Open.
- Koo and Li (2016). A Guideline of Selecting and Reporting Intraclass Correlation
  Coefficients for Reliability Research. *Journal of Chiropractic Medicine*, 15(2),
  155–163. <https://doi.org/10.1016/j.jcm.2016.02.012> *Guidance.* Choosing and
  reporting an ICC. Open.
- Jacobson and Truax (1991). Clinical significance: A statistical approach to defining
  meaningful change in psychotherapy research. *Journal of Consulting and Clinical
  Psychology*, 59(1), 12–19. <https://doi.org/10.1037/0022-006X.59.1.12> Reliable and
  clinically significant change.
- Fleiss (1971). Measuring nominal scale agreement among many raters. *Psychological
  Bulletin*, 76(5), 378–382. <https://doi.org/10.1037/h0031619> Kappa for many raters;
  the source of `diagnoses.csv`.
- Shrout and Fleiss (1979). Intraclass correlations: Uses in assessing rater reliability.
  *Psychological Bulletin*, 86(2), 420–428. <https://doi.org/10.1037/0033-2909.86.2.420>

## 7. `efa`

- Fabrigar et al. (1999). Evaluating the use of exploratory factor analysis in
  psychological research. *Psychological Methods*, 4(3), 272–299.
  <https://doi.org/10.1037/1082-989X.4.3.272> *Guidance.* The choices in an EFA, and how
  badly they are often made.
- Costello and Osborne (2005). Best practices in exploratory factor analysis: four
  recommendations for getting the most from your analysis. *Practical Assessment,
  Research, and Evaluation*, 10, 7. <https://doi.org/10.7275/jyj1-4868> *Guidance.* Four
  recommendations. Open.
- Horn (1965). A Rationale and Test for the Number of Factors in Factor Analysis.
  *Psychometrika*, 30(2), 179–185. <https://doi.org/10.1007/BF02289447> Parallel
  analysis.
- Stochl et al. (2022). On Dimensionality, Measurement Invariance, and Suitability of
  Sum Scores for the PHQ-9 and the GAD-7. *Assessment*, 29(3), 355–366.
  <https://doi.org/10.1177/1073191120976863> The structure of the PHQ-9 and GAD-7, and
  whether sums are fair. Open copy.

## 8. `cfa`

- Rosseel (2012). lavaan : An R Package for Structural Equation Modeling. *Journal of
  Statistical Software*, 48(2). <https://doi.org/10.18637/jss.v048.i02> `lavaan`. Open.
- Hu and Bentler (1999). Cutoff criteria for fit indexes in covariance structure
  analysis: Conventional criteria versus new alternatives. *Structural Equation
  Modeling: A Multidisciplinary Journal*, 6(1), 1–55.
  <https://doi.org/10.1080/10705519909540118> The famous cut-offs.
- Marsh et al. (2004). In Search of Golden Rules: Comment on Hypothesis-Testing
  Approaches to Setting Cutoff Values for Fit Indexes and Dangers in Overgeneralizing Hu
  and Bentler's (1999) Findings. *Structural Equation Modeling: A Multidisciplinary
  Journal*, 11(3), 320–341. <https://doi.org/10.1207/s15328007sem1103_2> Why they are
  not golden rules.
- Rhemtulla et al. (2012). When can categorical variables be treated as continuous? A
  comparison of robust continuous and categorical SEM estimation methods under
  suboptimal conditions. *Psychological Methods*, 17(3), 354–373.
  <https://doi.org/10.1037/a0029315> When ordered answers may be treated as numbers.
- Li (2016). Confirmatory factor analysis with ordinal data: Comparing robust maximum
  likelihood and diagonally weighted least squares. *Behavior Research Methods*, 48(3),
  936–949. <https://doi.org/10.3758/s13428-015-0619-7> MLR against WLSMV for ordered
  answers. Open.
- MacCallum et al. (1992). Model modifications in covariance structure analysis: The
  problem of capitalization on chance. *Psychological Bulletin*, 111(3), 490–504.
  <https://doi.org/10.1037/0033-2909.111.3.490> *Read: abstract.*
- Bonifay and Cai (2017). On the complexity of item response theory models. *Multivariate
  Behavioral Research*, 52(4), 465–484. <https://doi.org/10.1080/00273171.2017.1309262>
  *Read: abstract.* Bifactor models fit almost anything.
- Xia and Yang (2019). RMSEA, CFI, and TLI in structural equation modeling with ordered
  categorical data. *Behavior Research Methods*, 51(1), 409–428.
  <https://doi.org/10.3758/s13428-018-1055-2> *Read: abstract.* Cut-offs do not carry over
  to ordered answers.

## 9. `invariance`

- Putnick and Bornstein (2016). Measurement invariance conventions and reporting: The
  state of the art and future directions for psychological research. *Developmental
  Review*, 41, 71–90. <https://doi.org/10.1016/j.dr.2016.06.004> *Review.* Conventions
  and reporting. Open copy.
- Cheung and Rensvold (2002). Evaluating Goodness-of-Fit Indexes for Testing Measurement
  Invariance. *Structural Equation Modeling: A Multidisciplinary Journal*, 9(2),
  233–255. <https://doi.org/10.1207/S15328007SEM0902_5> The change in CFI of 0.01.
- Chen (2007). Sensitivity of Goodness of Fit Indexes to Lack of Measurement Invariance.
  *Structural Equation Modeling: A Multidisciplinary Journal*, 14(3), 464–504.
  <https://doi.org/10.1080/10705510701301834> Other cut-offs, by sample size.
- Patel et al. (2019). Measurement invariance of the patient health questionnaire‐9
  (PHQ‐9) depression screener in U.S. adults across sex, race/ethnicity, and education
  level: NHANES 2005–2016. *Depression and Anxiety*, 36(9), 813–823.
  <https://doi.org/10.1002/da.22940> The PHQ-9 across groups in the same survey. Open
  copy.

## 10. `irt`

- Reise and Waller (2009). Item Response Theory and Clinical Measurement. *Annual Review
  of Clinical Psychology*, 5(1), 27–48.
  <https://doi.org/10.1146/annurev.clinpsy.032408.153553> *Review.* IRT in clinical
  measurement.
- Edelen and Reeve (2007). Applying item response theory (IRT) modeling to questionnaire
  development, evaluation, and refinement. *Quality of Life Research*, 16(S1), 5–18.
  <https://doi.org/10.1007/s11136-007-9198-0> *Tutorial.* IRT for questionnaires.
- Chalmers (2012). mirt : A Multidimensional Item Response Theory Package for the R
  Environment. *Journal of Statistical Software*, 48(6).
  <https://doi.org/10.18637/jss.v048.i06> `mirt`. Open.
- Hoen et al. (2010). Differential Associations Between Specific Depressive Symptoms and
  Cardiovascular Prognosis in Patients With Stable Coronary Heart Disease. *Journal of
  the American College of Cardiology*, 56(11), 838–844.
  <https://doi.org/10.1016/j.jacc.2010.03.080> Single depressive symptoms and prognosis
  in stable coronary disease. Open: read before citing.
- McGuire et al. (2014). Depressed or Not Depressed: Untangling Symptoms of Depression
  in Patients Hospitalized With Coronary Heart Disease. *American Journal of Critical
  Care*, 23(2), 106–116. <https://doi.org/10.4037/ajcc2014146> Telling symptoms of
  depression from those of heart disease in hospital. Open copy.

## 11. `mixed`

- Bates et al. (2015). Fitting Linear Mixed-Effects Models Using lme4. *Journal of
  Statistical Software*, 67(1). <https://doi.org/10.18637/jss.v067.i01> `lme4`. Open.
- Kuznetsova et al. (2017). lmerTest Package: Tests in Linear Mixed Effects Models.
  *Journal of Statistical Software*, 82(13). <https://doi.org/10.18637/jss.v082.i13>
  `lmerTest`. Open.
- Brown (2021). An Introduction to Linear Mixed-Effects Modeling in R. *Advances in
  Methods and Practices in Psychological Science*, 4(1), 2515245920960351.
  <https://doi.org/10.1177/2515245920960351> *Tutorial in R.* Linear mixed models. Open.
- Schiefele et al. (2017). Reliability of Therapist Effects in Practice-Based
  Psychotherapy Research: A Guide for the Planning of Future Studies. *Administration
  and Policy in Mental Health and Mental Health Services Research*, 44(5), 598–613.
  <https://doi.org/10.1007/s10488-016-0736-3> How large therapist effects are, and how
  many therapists a study needs.
- Schafer and Graham (2002). Missing data: Our view of the state of the art.
  *Psychological Methods*, 7(2), 147–177. <https://doi.org/10.1037/1082-989X.7.2.147>
  *Review.* Missing data.
- PROUDFOOT et al. (2003). Computerized, interactive, multimedia cognitive-behavioural
  program for anxiety and depression in general practice. *Psychological Medicine*,
  33(2), 217–227. <https://doi.org/10.1017/S0033291702007225> The trial behind
  `beatblues.csv`.

## 12. `glmer`

- Jaeger (2008). Categorical data analysis: Away from ANOVAs (transformation or not) and
  towards logit mixed models. *Journal of Memory and Language*, 59(4), 434–446.
  <https://doi.org/10.1016/j.jml.2007.11.007> Logistic mixed models instead of ANOVA on
  percentages. Open copy.
- Baayen et al. (2008). Mixed-effects modeling with crossed random effects for subjects
  and items. *Journal of Memory and Language*, 59(4), 390–412.
  <https://doi.org/10.1016/j.jml.2007.12.005> Crossed effects of subjects and items.
  Open copy.
- Barr et al. (2013). Random effects structure for confirmatory hypothesis testing: Keep
  it maximal. *Journal of Memory and Language*, 68(3), 255–278.
  <https://doi.org/10.1016/j.jml.2012.11.001> Keep it maximal. Open copy.
- Matuschek et al. (2017). Balancing Type I error and power in linear mixed models.
  *Journal of Memory and Language*, 94, 305–315.
  <https://doi.org/10.1016/j.jml.2017.01.001> The price of maximal models. Open.
- Judd et al. (2012). Treating stimuli as a random factor in social psychology: A new
  and comprehensive solution to a pervasive but largely ignored problem. *Journal of
  Personality and Social Psychology*, 103(1), 54–69. <https://doi.org/10.1037/a0028347>
  The same problem in social psychology.
- Bono et al. (2021). Report Quality of Generalized Linear Mixed Models in Psychology: A
  Systematic Review. *Frontiers in Psychology*, 12, 666182.
  <https://doi.org/10.3389/fpsyg.2021.666182> *Review.* What reports of such models
  leave out. Open.
- Freeman et al. (2010). Item effects in recognition memory for words. *Journal of
  Memory and Language*, 62(1), 1–18. <https://doi.org/10.1016/j.jml.2009.09.004> The
  experiment behind `words.csv`.
- Merlo et al. (2006). A brief conceptual tutorial of multilevel analysis in social
  epidemiology. *Journal of Epidemiology and Community Health*, 60(4), 290–297.
  <https://doi.org/10.1136/jech.2004.029454> *Read: the median odds ratio.*

## 13. `path`

- Baron and Kenny (1986). The moderator–mediator variable distinction in social
  psychological research: Conceptual, strategic, and statistical considerations.
  *Journal of Personality and Social Psychology*, 51(6), 1173–1182.
  <https://doi.org/10.1037/0022-3514.51.6.1173> The paper that made mediation popular.
  Its steps are no longer advised.
- Preacher and Hayes (2008). Asymptotic and resampling strategies for assessing and
  comparing indirect effects in multiple mediator models. *Behavior Research Methods*,
  40(3), 879–891. <https://doi.org/10.3758/BRM.40.3.879> The bootstrap for indirect
  effects. Open.
- Imai et al. (2010). A general approach to causal mediation analysis. *Psychological
  Methods*, 15(4), 309–334. <https://doi.org/10.1037/a0020761> Mediation as a causal
  question, and sensitivity to a hidden cause.
- Maxwell and Cole (2007). Bias in cross-sectional analyses of longitudinal mediation.
  *Psychological Methods*, 12(1), 23–44. <https://doi.org/10.1037/1082-989X.12.1.23> Why
  cross-sections mislead about mediation.
- Farris et al. (2019). Anxiety and fear of exercise in cardiopulmonary rehabilitation.
  *Journal of Cardiopulmonary Rehabilitation and Prevention*, 39(2), E9–E13.
  <https://doi.org/10.1097/hcr.0000000000000401> *Read: most of it.* Avoidance did not go
  with depression among the 69 heart patients.

## 14. `sem`

- Anderson and Gerbing (1988). Structural equation modeling in practice: A review and
  recommended two-step approach. *Psychological Bulletin*, 103(3), 411–423.
  <https://doi.org/10.1037/0033-2909.103.3.411> Measurement model first, structure
  second.
- Cole and Preacher (2014). Manifest variable path analysis: Potentially serious and
  misleading consequences due to uncorrected measurement error. *Psychological Methods*,
  19(2), 300–315. <https://doi.org/10.1037/a0033805> What measurement error does to a
  path analysis of sums.
- Duncan and Duncan (2004). An introduction to latent growth curve modeling. *Behavior
  Therapy*, 35(2), 333–363. <https://doi.org/10.1016/s0005-7894(04)80042-x> *Tutorial.*
  Latent growth curves.
- MacCallum et al. (1993). The problem of equivalent models in applications of covariance
  structure analysis. *Psychological Bulletin*, 114(1), 185–199.
  <https://doi.org/10.1037/0033-2909.114.1.185> *Read: abstract.*

## 15. `meta`

- Viechtbauer (2010). Conducting Meta-Analyses in R with the metafor Package. *Journal
  of Statistical Software*, 36(3). <https://doi.org/10.18637/jss.v036.i03> `metafor`.
  Open.
- Langan et al. (2019). A comparison of heterogeneity variance estimators in simulated
  random‐effects meta‐analyses. *Research Synthesis Methods*, 10(1), 83–98.
  <https://doi.org/10.1002/jrsm.1316> Estimators of tau squared compared. Open.
- Sterne et al. (2011). Recommendations for examining and interpreting funnel plot
  asymmetry in meta-analyses of randomised controlled trials. *BMJ*, 343(jul22 1),
  d4002–d4002. <https://doi.org/10.1136/bmj.d4002> *Guidance.* Reading a funnel plot.
  Open.
- van Straten et al. (2018). Cognitive and behavioral therapies in the treatment of
  insomnia: A meta-analysis. *Sleep Medicine Reviews*, 38, 3–16.
  <https://doi.org/10.1016/j.smrv.2017.02.001> An earlier meta-analysis of the same
  question. Open copy.
- McShane et al. (2016). Adjusting for Publication Bias in Meta-Analysis. *Perspectives
  on Psychological Science*, 11(5), 730–749. <https://doi.org/10.1177/1745691616662243>
  Corrections for publication bias, and their limits. Open.
- Borenstein et al. (2017). Basics of meta-analysis: I² is not an absolute measure of
  heterogeneity. *Research Synthesis Methods*, 8(1), 5–18.
  <https://doi.org/10.1002/jrsm.1230> *Read: abstract.*
- IntHout et al. (2016). Plea for routinely presenting prediction intervals in
  meta-analysis. *BMJ Open*, 6(7), e010247.
  <https://doi.org/10.1136/bmjopen-2015-010247> *Read: abstract.*
- Pustejovsky and Rodgers (2019). Testing for funnel plot asymmetry of standardized mean
  differences. *Research Synthesis Methods*, 10(1), 57–71.
  <https://doi.org/10.1002/jrsm.1332> *Read: abstract.* The usual tests raise false alarms.
- Page et al. (2021). The PRISMA 2020 statement. *BMJ*, 372, n71.
  <https://doi.org/10.1136/bmj.n71> *Guidance.* *Read: parts.*
- Redeker et al. (2022). Cognitive behavioral therapy for insomnia has sustained effects on
  insomnia, fatigue, and function among people with chronic heart failure and insomnia.
  *Sleep*, 45(1), zsab252. <https://doi.org/10.1093/sleep/zsab252> *Read: abstract.*

## 16. `replication`

- Open Science Collaboration (2015). Estimating the reproducibility of psychological
  science. *Science*, 349(6251), aac4716. <https://doi.org/10.1126/science.aac4716> 100
  studies repeated. Open copy.
- Simmons et al. (2011). False-Positive Psychology. *Psychological Science*, 22(11),
  1359–1366. <https://doi.org/10.1177/0956797611417632> How freedom in the analysis
  makes false findings.
- Steegen et al. (2016). Increasing Transparency Through a Multiverse Analysis.
  *Perspectives on Psychological Science*, 11(5), 702–712.
  <https://doi.org/10.1177/1745691616658637> The multiverse analysis.
- Silberzahn et al. (2018). Many Analysts, One Data Set: Making Transparent How
  Variations in Analytic Choices Affect Results. *Advances in Methods and Practices in
  Psychological Science*, 1(3), 337–356. <https://doi.org/10.1177/2515245917747646> 29
  teams, one data set, different answers. Open.
- Del Giudice and Gangestad (2021). A Traveler’s Guide to the Multiverse: Promises,
  Pitfalls, and a Framework for the Evaluation of Analytic Decisions. *Advances in
  Methods and Practices in Psychological Science*, 4(1), 2515245920954925.
  <https://doi.org/10.1177/2515245920954925> Limits of the multiverse. Open.
- Brysbaert and Stevens (2018). Power Analysis and Effect Size in Mixed Effects Models:
  A Tutorial. *Journal of Cognition*, 1(1), 9. <https://doi.org/10.5334/joc.10>
  *Tutorial.* Power in mixed models. Open.
- DeBruine and Barr (2021). Understanding Mixed-Effects Models Through Data Simulation.
  *Advances in Methods and Practices in Psychological Science*, 4(1), 2515245920965119.
  <https://doi.org/10.1177/2515245920965119> *Tutorial in R.* Mixed models by simulating
  them. Open.
- Borsboom and Cramer (2013). Network Analysis: An Integrative Approach to the Structure
  of Psychopathology. *Annual Review of Clinical Psychology*, 9(1), 91–121.
  <https://doi.org/10.1146/annurev-clinpsy-050212-185608> *Review.* Network models of
  psychopathology.
- Gelman and Carlin (2014). Beyond power calculations: Assessing Type S (sign) and Type M
  (magnitude) errors. *Perspectives on Psychological Science*, 9(6), 641–651.
  <https://doi.org/10.1177/1745691614551642> *Read: abstract.*
- Nosek et al. (2018). The preregistration revolution. *PNAS*, 115(11), 2600–2606.
  <https://doi.org/10.1073/pnas.1708274114> *Read: abstract.*
- Scheel et al. (2021). An excess of positive results. *Advances in Methods and Practices in
  Psychological Science*, 4(2). <https://doi.org/10.1177/25152459211007467> *Read: abstract.*
- Kruschke and Liddell (2018). The Bayesian New Statistics. *Psychonomic Bulletin & Review*,
  25(1), 178–206. <https://doi.org/10.3758/s13423-016-1221-4> *Read: abstract.*
- Epskamp et al. (2018). Estimating psychological networks and their accuracy. *Behavior
  Research Methods*, 50(1), 195–212. <https://doi.org/10.3758/s13428-017-0862-1> *Read:
  abstract.*
- Nylund-Gibson and Choi (2018). Ten frequently asked questions about latent class analysis.
  *Translational Issues in Psychological Science*, 4(4), 440–461.
  <https://doi.org/10.1037/tps0000176> *Read: abstract.*
- Hamaker and Wichers (2017). No time like the present. *Current Directions in Psychological
  Science*, 26(1), 10–15. <https://doi.org/10.1177/0963721416666518> *Read: abstract.*
