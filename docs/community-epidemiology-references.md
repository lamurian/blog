# References for the community epidemiology course

For whoever writes a chapter of `content/lectures/community-epidemiology/`. The outline and the data
are in [lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from CrossRef. The
notes rest on **titles, abstracts and general knowledge**, unless they say *Read*. Read
the part that a chapter cites, or cite the paper only for what its abstract says or for
the idea it is known for. *Guidance* means advice by experts, not evidence that the
advice works. "Open" means that Europe PMC has the full text.

## Textbooks and manuals

- Vaughan, J. P., & Morrow, R. H. (Eds.) (1989). *Manual of Epidemiology for District
  Health Management*. World Health Organization.
  <https://archives.sochara.org/s/communityhealth/item/3271>
  The closest to this course. We read its contents: populations, information, reporting,
  epidemics, surveys, forms and coding, presenting, planning. Further reading only.
- Centers for Disease Control and Prevention. *The CDC Field Epidemiology Manual*.
  <https://www.cdc.gov/field-epi-manual/php/chapters/field-investigation.html>
  *Read* (steps of an investigation): prepare; confirm the diagnosis; determine that there
  is an outbreak; identify and count cases; order them by time, place and person; consider
  control measures now; develop and test hypotheses; plan systematic studies; carry out and
  evaluate control; communicate. For `outbreak`.
- Council of State and Territorial Epidemiologists (2023). *Applied Epidemiology
  Competencies*. <https://aecs.cste.org/wp-content/uploads/2025/08/2023-Applied-Epidemiology-Competencies-_revisions_v1-1.pdf> *Guidance.* What an epidemiologist
  in public service should be able to do. For `report`.
- German, R. R., et al. (2001). Updated guidelines for evaluating public health
  surveillance systems. *MMWR Recommendations and Reports*, 50(RR-13), 1-35.
  <https://www.cdc.gov/mmwr/preview/mmwrhtml/rr5013a1.htm> *Guidance, read in part.*
  Simplicity, flexibility, data quality, acceptability, sensitivity, predictive value
  positive, representativeness, timeliness, stability. For `surveillance`.
- Ahmad, O. B., et al. (2001). *Age standardization of rates: a new WHO standard*. GPE
  Discussion Paper 31. World Health Organization. The weights in `deaths.csv`. No DOI.
  For `standardisation`.

**Not to be cited.** The Indonesian regulation on outbreaks (Permenkes 1501/2010) could
not be opened. Do not state its criteria.

## Where experts disagree

- **Odds ratios.** Avoid them for common outcomes, or keep them and explain them.
- **Hazard ratios.** A useful summary, or a number whose meaning drifts with time (Hernan).
- **When to raise the alarm.** Every threshold trades missed outbreaks for false alarms.
- **Attributable fractions.** They need a causal effect and do not add up to 100%.
- **Individuals or populations.** Treat those at high risk, or shift everybody (Rose).
- **Representative samples.** Needed to describe a population, not always to find a cause.

## 1. `population`

- Berkson (1946). Limitations of the Application of Fourfold Table Analysis to Hospital
  Data. *Biometrics Bulletin*, 2(3), 47.
  <https://doi.org/10.2307/3002000>
  Why hospital patients mislead: two conditions can look linked only because both bring
  people in. Cite for the idea.
- Green, Fryer, Yawn et al. (2001). The Ecology of Medical Care Revisited. *New England
  Journal of Medicine*, 344(26), 2021-2025.
  <https://doi.org/10.1056/NEJM200106283442611>
  Of 1,000 people in a month, very few reach a hospital. United States; check the
  numbers before citing any.
- Rose (1985). Sick Individuals and Sick Populations. *International Journal of
  Epidemiology*, 14(1), 32-38.
  <https://doi.org/10.1093/ije/14.1.32>
  Why one person falls ill is another question than why a population has much of a
  disease. Open: read it.
- Ravaghi, Guisset, Elfeky et al. (2023). A scoping review of community health needs and
  assets assessment: concepts, rationale, tools and uses. *BMC Health Services
  Research*, 23(1), 44.
  <https://doi.org/10.1186/s12913-022-08983-3>
  Review: what a needs assessment is and which tools exist. Abstract read.

## 2. `frequency`

- Vandenbroucke, Pearce (2012). Incidence rates in dynamic populations. *International
  Journal of Epidemiology*, 41(5), 1472-1479.
  <https://doi.org/10.1093/ije/dys142>
  What a rate is when people come and go. Open.

## 3. `standardisation`

- Bray, Guilloux, Sankila et al. (2002). Practical implications of imposing a new world
  standard population. *Cancer Causes & Control*, 13(2), 175-182.
  <https://doi.org/10.1023/a:1014344519276>
  What a new world standard population does to rates. Abstract only.

## 4. `description`

- Clarke, Lim, Gupte et al. (2024). A global dataset of publicly available dengue case
  count data. *Scientific Data*, 11(1), 296.
  <https://doi.org/10.1038/s41597-024-03120-7>
  The paper of dengue.csv. Open.
- Harapan, Michie, Mudatsir et al. (2019). Epidemiology of dengue hemorrhagic fever in
  Indonesia: analysis of five decades data from the National Disease Surveillance. *BMC
  Research Notes*, 12(1), 350.
  <https://doi.org/10.1186/s13104-019-4379-9>
  Dengue in Indonesia over five decades. Open: read before citing a number.
- Spiegelhalter (2004). Funnel plots for comparing institutional performance.
  *Statistics in Medicine*, 24(8), 1185-1202.
  <https://doi.org/10.1002/sim.1970>
  Funnel plots: small places swing further. Print year 2005.

## 5. `association`

- Greenland (1987). Interpretation and choice of effect measures in epidemiologic
  analyses. *American Journal of Epidemiology*, 125(5), 761-768.
  <https://doi.org/10.1093/oxfordjournals.aje.a114593>
  Which effect measure to choose. Cite for the idea.
- Davies, Crombie, Tavakoli (1998). When can odds ratios mislead? *BMJ*, 316(7136),
  989-991.
  <https://doi.org/10.1136/bmj.316.7136.989>
  When an odds ratio may be read as a risk ratio and when not. Open. Its critics (Bland,
  Altman; Deeks) answered: be careful.
- Knol, Le Cessie, Algra et al. (2012). Overestimation of risk ratios by odds ratios in
  trials and cohort studies: alternatives to logistic regression. *Canadian Medical
  Association Journal*, 184(8), 895-899.
  <https://doi.org/10.1503/cmaj.101715>
  How far odds ratios overstate risk ratios, and other models. Open.
- Altman (1998). Confidence intervals for the number needed to treat. *BMJ*, 317(7168),
  1309-1312.
  <https://doi.org/10.1136/bmj.317.7168.1309>
  Intervals for the number needed to treat. Open.
- Barros, Hirakata (2003). Alternatives for logistic regression in cross-sectional
  studies: an empirical comparison of models that directly estimate the prevalence
  ratio. *BMC Medical Research Methodology*, 3(1), 21.
  <https://doi.org/10.1186/1471-2288-3-21>
  Prevalence ratios instead of odds ratios in surveys. Open.

## 6. `survey`

- Centers for Disease Control and Prevention. *NHANES survey methods and analytic
  guidelines*. <https://wwwn.cdc.gov/nchs/nhanes/analyticguidelines.aspx> *Guidance* on
  weights, strata and sampling units.
- Milligan (2004). Comparison of two cluster sampling methods for health surveys in
  developing countries. *International Journal of Epidemiology*, 33(3), 469-476.
  <https://doi.org/10.1093/ije/dyh096>
  Two ways of choosing households, compared in the field. Abstract only.
- Danovaro-Holliday, Dansereau, Rhoda et al. (2018). Collecting and using reliable
  vaccination coverage survey estimates: Summary and recommendations from the “Meeting
  to share lessons learnt from the roll-out of the updated WHO Vaccination Coverage
  Cluster Survey Reference Manual and to set an operational research agenda around
  vaccination coverage surveys”, Geneva, 18–21 April 2017. *Vaccine*, 36(34), 5150-5159.
  <https://doi.org/10.1016/j.vaccine.2018.07.019>
  Lessons with the WHO manual for coverage surveys. Open.
- Wagai, Rhoda, Prier et al. (2021). Implementing WHO guidance on conducting and
  analysing vaccination coverage cluster surveys: Two examples from Nigeria. *PLOS ONE*,
  16(2), e0247415.
  <https://doi.org/10.1371/journal.pone.0247415>
  That manual at work in Nigeria. Open; has a correction.

## 7. `fieldwork`

- Van den Broeck, Argeseanu Cunningham, Eeckels et al. (2005). Data Cleaning: Detecting,
  Diagnosing, and Editing Data Abnormalities. *PLoS Medicine*, 2(10), e267.
  <https://doi.org/10.1371/journal.pmed.0020267>
  *Guidance.* Screening, diagnosing, editing, and writing down what was changed. Open:
  read it.
- Day, Fayers, Harvey (1998). Double Data Entry: What Value, What Price? *Controlled
  Clinical Trials*, 19(1), 15-24.
  <https://doi.org/10.1016/S0197-2456(97)00096-2>
  What typing in twice does and does not catch. Abstract only.

## 8. `measurement`

- Rogan, Gladen (1978). Estimating prevalence from the results of a screening test.
  *American Journal of Epidemiology*, 107(1), 71-76.
  <https://doi.org/10.1093/oxfordjournals.aje.a112510>
  From the share that tests positive to the true prevalence. Abstract only.
- Groves (2006). Nonresponse Rates and Nonresponse Bias in Household Surveys. *Public
  Opinion Quarterly*, 70(5), 646-675.
  <https://doi.org/10.1093/poq/nfl033>
  A low response rate is not the same as a biased answer. Cite for the idea.

## 9. `screening`

- Andermann, Blancquaert, Beauchamp et al. (2008). Revisting wilson and Jungner in the genomic age: a review of
  screening criteria over the past 40 years. *Bulletin of the World Health
  Organization*, 86(4), 317-319.
  <https://doi.org/10.2471/blt.07.050112>
  The classic criteria of Wilson and Jungner, and newer ones. Open: read it.
- Altman, Bland (1994). Statistics Notes: Diagnostic tests 2: predictive values. *BMJ*,
  309(6947), 102.1.
  <https://doi.org/10.1136/bmj.309.6947.102>
  Predictive values, on one page. Open.
- Geldsetzer, Manne-Goehler, Marcus et al. (2019). The state of hypertension care in 44
  low-income and middle-income countries: a cross-sectional study of nationally
  representative individual-level data from 1·1 million adults. *The Lancet*,
  394(10199), 652-662.
  <https://doi.org/10.1016/s0140-6736(19)30955-9>
  Where people with hypertension are lost on the way to control, 44 countries. Abstract
  read.
- Muharram, Widyahening, Danaei (2025). Hypertension care performance in Indonesia:
  evidence from three waves of nationally representative cross-sectional surveys. *BMJ
  Open*, 15(12), e109588.
  <https://doi.org/10.1136/bmjopen-2025-109588>
  *Read in part.* Indonesia: prevalence 27.9% (2013), 31.6% (2023); of those, 26.9%
  diagnosed, 22.4% treated, 4.2% controlled in 2023. Age 18 and over; 140/90 or higher,
  ever diagnosed, or on drugs. Open.

- US Preventive Services Task Force (2021). Screening for hypertension in adults:
  reaffirmation recommendation statement. *JAMA*, 325(16), 1650.
  <https://doi.org/10.1001/jama.2021.4987>
  *Guidance* for the United States. Abstract read.
- Guirguis-Blake, Evans, Webber et al. (2021). Screening for hypertension in adults:
  updated evidence report. *JAMA*, 325(16), 1657.
  <https://doi.org/10.1001/jama.2020.21669>
  How good a first reading is, and the one large trial. Abstract read.
- Welch, Black (2010). Overdiagnosis in cancer. *Journal of the National Cancer
  Institute*, 102(9), 605-613.
  <https://doi.org/10.1093/jnci/djq099>
  What overdiagnosis is. Abstract read.

## 10. `surveillance`

- Muscatello, Manurung, Reo et al. (2020). Evaluation of the Indonesian Early Warning
  Alert and Response System (EWARS) in West Papua, Indonesia. *WHO South-East Asia
  Journal of Public Health*, 9(2), 111.
  <https://doi.org/10.4103/2224-3151.294304>
  The Indonesian warning system judged in one province. Abstract read.
- Jajosky, Groseclose (2004). Evaluation of reporting timeliness of public health
  surveillance systems for infectious diseases. *BMC Public Health*, 4(1), 29.
  <https://doi.org/10.1186/1471-2458-4-29>
  How to measure how fast reports arrive. Open.
- Brady, Smith, Scott et al. (2015). Dengue disease outbreak definitions are implicitly
  variable. *Epidemics*, 11, 92-102.
  <https://doi.org/10.1016/j.epidem.2015.03.002>
  For the same dengue data, different definitions of an outbreak ring different alarms.
  Open.
- Salmon, Schumacher, Höhle (2016). Monitoring Count Time Series in R : Aberration
  Detection in Public Health Surveillance. *Journal of Statistical Software*, 70(10).
  <https://doi.org/10.18637/jss.v070.i10>
  Methods for finding an unusual count, in R. Open.

## 11. `outbreak`

The CDC manual, above. The supper is a teaching case of the CDC (*Oswego: an outbreak of
  gastrointestinal illness following a church supper*); its line list comes from the R
  package epitools.
- Argudín, Mendoza, Rodicio (2010). Food poisoning and *Staphylococcus aureus*
  enterotoxins. *Toxins*, 2(7), 1751-1773.
  <https://doi.org/10.3390/toxins2071751>
  How fast the illness starts and passes. Abstract and introduction read.

## 12. `transmission`

- Groendyke, Welch, Hunter (2012). A Network‐based Analysis of the 1861 Hagelloch
  Measles Data. *Biometrics*, 68(3), 755-765.
  <https://doi.org/10.1111/j.1541-0420.2012.01748.x>
  The Hagelloch data analysed as a network. Open.
- Fine (2003). The Interval between Successive Cases of an Infectious Disease. *American
  Journal of Epidemiology*, 158(11), 1039-1047.
  <https://doi.org/10.1093/aje/kwg251>
  What the interval between two cases is and is not. Abstract only.
- Wallinga (2004). Different Epidemic Curves for Severe Acute Respiratory Syndrome
  Reveal Similar Impacts of Control Measures. *American Journal of Epidemiology*,
  160(6), 509-516.
  <https://doi.org/10.1093/aje/kwh255>
  How many each case infects, day by day. Open.
- Lloyd-Smith, Schreiber, Kopp et al. (2005). Superspreading and the effect of
  individual variation on disease emergence. *Nature*, 438(7066), 355-359.
  <https://doi.org/10.1038/nature04153>
  A few cases cause most infections. Open.
- Guerra, Bolotin, Lim et al. (2017). The basic reproduction number (R0) of measles: a
  systematic review. *The Lancet Infectious Diseases*, 17(12), e420-e428.
  <https://doi.org/10.1016/S1473-3099(17)30307-9>
  How far estimates of the basic number for measles differ. Abstract only.
- Fine, Eames, Heymann (2011). "Herd Immunity": A Rough Guide. *Clinical Infectious
  Diseases*, 52(7), 911-916.
  <https://doi.org/10.1093/cid/cir007>
  Herd immunity: the simple threshold and why it is rough. Abstract only.

## 13. `cohort`

- Hernán (2010). The Hazards of Hazard Ratios. *Epidemiology*, 21(1), 13-15.
  <https://doi.org/10.1097/EDE.0b013e3181c1ea43>
  Two warnings about hazard ratios. Open: read it.

## 14. `case-control`

- Vandenbroucke, Pearce (2012). Case-control studies: basic concepts. *International
  Journal of Epidemiology*, 41(5), 1480-1489.
  <https://doi.org/10.1093/ije/dys147>
  What the odds ratio estimates depends on how controls are chosen. Read before writing.
- Wacholder, McLaughlin, Silverman et al. (1992). Selection of Controls in Case-Control
  Studies. *American Journal of Epidemiology*, 135(9), 1019-1028.
  <https://doi.org/10.1093/oxfordjournals.aje.a116396>
  Principles for choosing controls. Abstract only.
- Doll, Hill (1950). Smoking and Carcinoma of the Lung. *BMJ*, 2(4682), 739-748.
  <https://doi.org/10.1136/bmj.2.4682.739>
  Smoking and lung cancer in London hospitals. Open.
- Jackson, Nelson (2013). The test-negative design for estimating influenza vaccine
  effectiveness. *Vaccine*, 31(17), 2165-2168.
  <https://doi.org/10.1016/j.vaccine.2013.02.053>
  Vaccine effectiveness from people who were all tested. Abstract only.

## 15. `confounding`

- Greenland, Pearl, Robins (1999). Causal Diagrams for Epidemiologic Research.
  *Epidemiology*, 10(1), 37-48.
  <https://doi.org/10.1097/00001648-199901000-00008>
  Causal diagrams. Abstract only.
- Mantel, Haenszel (1959). Statistical Aspects of the Analysis of Data From
  Retrospective Studies of Disease. *JNCI: Journal of the National Cancer Institute*,
  22(4), 719-748.
  <https://doi.org/10.1093/jnci/22.4.719>
  The ratio over strata. Cite for the method.
- Westreich, Greenland (2013). The Table 2 Fallacy: Presenting and Interpreting
  Confounder and Modifier Coefficients. *American Journal of Epidemiology*, 177(4),
  292-298.
  <https://doi.org/10.1093/aje/kws412>
  Why the other rows of a model are not effects too. Open.
- Zou (2004). A Modified Poisson Regression Approach to Prospective Studies with Binary
  Data. *American Journal of Epidemiology*, 159(7), 702-706.
  <https://doi.org/10.1093/aje/kwh090>
  Risk ratios from a Poisson model with robust errors. Abstract only.
- Hill (1965). The Environment and Disease: Association or Causation? *Proceedings of
  the Royal Society of Medicine*, 58(5), 295-300.
  <https://doi.org/10.1177/003591576505800503>
  Nine viewpoints on when to call an association a cause, and not a checklist.
- Greenland, Robins (1985). Estimation of a common effect parameter from sparse
  follow-up data. *Biometrics*, 41(1), 55-68.
  <https://doi.org/10.2307/2530643>
  The variance of the Mantel-Haenszel risk ratio. Abstract read.
- Prospective Studies Collaboration (2002). Age-specific relevance of usual blood
  pressure to vascular mortality. *The Lancet*, 360(9349), 1903-1913.
  <https://doi.org/10.1016/S0140-6736(02)11911-8>
  A million adults: also used in `burden`. Abstract read.
- Blood Pressure Lowering Treatment Trialists' Collaboration (2021).
  Pharmacological blood pressure lowering. *The Lancet*, 397(10285), 1625-1636.
  <https://doi.org/10.1016/S0140-6736(21)00590-0>
  The trials. Abstract read.
- VanderWeele, Ding (2017). Sensitivity analysis in observational research:
  introducing the E-value. *Annals of Internal Medicine*, 167(4), 268-274.
  <https://doi.org/10.7326/M16-2607>
  Abstract read.

## 16. `burden`

- Rockhill, Newman, Weinberg (1998). Use and misuse of population attributable
  fractions. *American Journal of Public Health*, 88(1), 15-19.
  <https://doi.org/10.2105/ajph.88.1.15>
  Common mistakes with attributable fractions. Open: read it.
- Mansournia, Altman (2018). Population attributable fraction. *BMJ*, k757.
  <https://doi.org/10.1136/bmj.k757>
  The same on two pages. Cite for the idea.
- Devleesschauwer, Havelaar, Maertens de Noordhout et al. (2014). Calculating
  disability-adjusted life years to quantify burden of disease. *International Journal
  of Public Health*, 59(3), 565-569.
  <https://doi.org/10.1007/s00038-014-0552-z>
  How to compute a DALY.
- Mboi, Syailendrawati, Ostroff et al. (2022). The state of health in Indonesia's
  provinces, 1990–2019: a systematic analysis for the Global Burden of Disease Study
  2019. *The Lancet Global Health*, 10(11), e1632-e1645.
  <https://doi.org/10.1016/S2214-109X(22)00371-0>
  Burden of disease in the provinces of Indonesia. Open; has an erratum: read before
  citing a number.
- Rose (1985). Sick Individuals and Sick Populations. *International Journal of
  Epidemiology*, 14(1), 32-38.
  <https://doi.org/10.1093/ije/14.1.32>
  The prevention paradox. See `population`.

## 17. `inequality`

- Robinson (2009). Ecological Correlations and the Behavior of Individuals*.
  *International Journal of Epidemiology*, 38(2), 337-341.
  <https://doi.org/10.1093/ije/dyn357>
  A reprint of the paper of 1950: what holds for places need not hold for people.
- Moreno-Betancur, Latouche, Menvielle et al. (2015). Relative Index of Inequality and
  Slope Index of Inequality. *Epidemiology*, 26(4), 518-527.
  <https://doi.org/10.1097/ede.0000000000000311>
  Slope and relative index of inequality. Abstract only.
- Victora, Vaughan, Barros et al. (2000). Explaining trends in inequities: evidence from
  Brazilian child health studies. *The Lancet*, 356(9235), 1093-1098.
  <https://doi.org/10.1016/S0140-6736(00)02741-0>
  New programmes reach the rich first. Abstract only.
- Tudor Hart (1971). The inverse care law. *The Lancet*, 297(7696), 405-412.
  <https://doi.org/10.1016/S0140-6736(71)92410-X>
  Good care is scarcest where it is needed most. Cite for the idea.

## 18. `trial`

- Ogedegbe, Plange-Rhule, Gyamfi et al. (2018). Health insurance coverage with or
  without a nurse-led task shifting strategy for hypertension control: A pragmatic
  cluster randomized trial in Ghana. *PLOS Medicine*, 15(5), e1002561.
  <https://doi.org/10.1371/journal.pmed.1002561>
  The paper of ghana.csv: read it. Adjusted, nurse-led care took 3.6 mm Hg more off
  (their model; ours is simpler and gives less). Open.
- Killip (2004). What Is an Intracluster Correlation Coefficient? Crucial Concepts for
  Primary Care Researchers. *The Annals of Family Medicine*, 2(3), 204-208.
  <https://doi.org/10.1370/afm.141>
  The ICC in plain words. Open.
- Campbell, Piaggio, Elbourne et al. (2012). Consort 2010 statement: extension to
  cluster randomised trials. *BMJ*, 345(sep04 1), e5661-e5661.
  <https://doi.org/10.1136/bmj.e5661>
  *Guidance*: reporting a cluster trial.
- Hemming, Haines, Chilton et al. (2015). The stepped wedge cluster randomised trial:
  rationale, design, analysis, and reporting. *BMJ*, 350(feb06 1), h391-h391.
  <https://doi.org/10.1136/bmj.h391>
  The stepped wedge.
- Weijer, Grimshaw, Eccles et al. (2012). The Ottawa Statement on the ethical
  design and conduct of cluster randomized trials. *PLoS Medicine*, 9(11), e1001346.
  <https://doi.org/10.1371/journal.pmed.1001346>
  *Guidance.* The recommendations read.

## 19. `evaluation`

- Lopez Bernal, Cummins, Gasparrini (2016). Interrupted time series regression for the
  evaluation of public health interventions: a tutorial. *International Journal of
  Epidemiology*, dyw098.
  <https://doi.org/10.1093/ije/dyw098>
  *Tutorial.* Open.
- Bernal, Cummins, Gasparrini (2020). Corrigendum to: Interrupted time series regression
  for the evaluation of public health interventions: a tutorial. *International Journal
  of Epidemiology*, 50(3), 1045-1045.
  <https://doi.org/10.1093/ije/dyaa118>
  Its correction: read both.
- Lopez Bernal, Cummins, Gasparrini (2018). The use of controls in interrupted time
  series studies of public health interventions. *International Journal of
  Epidemiology*, 47(6), 2082-2093.
  <https://doi.org/10.1093/ije/dyy135>
  What a comparison series adds. Abstract only.
- Barone-Adesi, Vizzini, Merletti et al. (2006). Short-term effects of Italian smoking
  regulation on rates of hospital admission for acute myocardial infarction. *European
  Heart Journal*, 27(20), 2468-2472.
  <https://doi.org/10.1093/eurheartj/ehl201>
  The real story behind ours: heart attacks after the Italian rule of 2005. Abstract
  only.
- Frazer, Callinan, McHugh et al. (2016). Legislative smoking bans for reducing harms
  from secondhand smoke exposure, smoking prevalence and tobacco consumption. *Cochrane
  Database of Systematic Reviews*, 2016(2).
  <https://doi.org/10.1002/14651858.CD005992.pub3>
  Systematic review of smoking bans. Abstract read.

## 20. `generalizability`

- Cole, Stuart (2010). Generalizing Evidence From Randomized Clinical Trials to Target
  Populations: The ACTG 320 Trial. *American Journal of Epidemiology*, 172(1), 107-115.
  <https://doi.org/10.1093/aje/kwq084>
  Weighting a trial towards another population. Open.
- Westreich, Edwards, Lesko et al. (2017). Transportability of Trial Results Using
  Inverse Odds of Sampling Weights. *American Journal of Epidemiology*, 186(8),
  1010-1014.
  <https://doi.org/10.1093/aje/kwx164>
  The same for a population that was not in the trial. Open.
- Degtiar, Rose (2023). A Review of Generalizability and Transportability. *Annual
  Review of Statistics and Its Application*, 10(1), 501-524.
  <https://doi.org/10.1146/annurev-statistics-042522-103837>
  Review of the methods. Abstract only.
- Leviton (2017). Generalizing about Public Health Interventions: A Mixed-Methods
  Approach to External Validity. *Annual Review of Public Health*, 38(1), 371-391.
  <https://doi.org/10.1146/annurev-publhealth-031816-044509>
  What to look at besides statistics. Abstract only.
- Glasgow, Vogt, Boles (1999). Evaluating the public health impact of health promotion
  interventions: the RE-AIM framework. *American Journal of Public Health*, 89(9),
  1322-1327.
  <https://doi.org/10.2105/AJPH.89.9.1322>
  RE-AIM: reach, effectiveness, adoption, implementation, maintenance. Open.
- Muharram, Widyahening, Danaei (2025). Hypertension care performance in Indonesia:
  evidence from three waves of nationally representative cross-sectional surveys. *BMJ
  Open*, 15(12), e109588.
  <https://doi.org/10.1136/bmjopen-2025-109588>
  The Indonesian side of the comparison. See `screening`.

## 21. `report`

- von Elm, Altman, Egger et al. (2007). The Strengthening the Reporting of Observational
  Studies in Epidemiology (STROBE) Statement: Guidelines for Reporting Observational
  Studies. *PLoS Medicine*, 4(10), e296.
  <https://doi.org/10.1371/journal.pmed.0040296>
  *Guidance*: STROBE, for observational studies. Open.
- Vandenbroucke, von Elm, Altman et al. (2007). Strengthening the Reporting of
  Observational Studies in Epidemiology (STROBE): Explanation and Elaboration. *PLoS
  Medicine*, 4(10), e297.
  <https://doi.org/10.1371/journal.pmed.0040297>
  STROBE explained item by item. Open.
- Benchimol, Smeeth, Guttmann et al. (2015). The REporting of studies Conducted using
  Observational Routinely-collected health Data (RECORD) Statement. *PLOS Medicine*,
  12(10), e1001885.
  <https://doi.org/10.1371/journal.pmed.1001885>
  *Guidance*: RECORD, for routine data. Open.
- Stevens, Alkema, Black et al. (2016). Guidelines for Accurate and Transparent Health
  Estimates Reporting: the GATHER statement. *PLOS Medicine*, 13(6), e1002056.
  <https://doi.org/10.1371/journal.pmed.1002056>
  *Guidance*: GATHER, for estimates. Open.
- Fairchild, Haghdoost, Bayer et al. (2017). Ethics of public health surveillance: new
  guidelines. *The Lancet Public Health*, 2(8), e348-e349.
  <https://doi.org/10.1016/s2468-2667(17)30136-6>
  WHO guidelines on the ethics of surveillance, in short.
- Israel, Schulz, Parker et al. (1998). REVIEW OF COMMUNITY-BASED RESEARCH: Assessing
  Partnership Approaches to Improve Public Health. *Annual Review of Public Health*,
  19(1), 173-202.
  <https://doi.org/10.1146/annurev.publhealth.19.1.173>
  Principles of research done with a community. Abstract only.
- O’Mara-Eves, Brunton, Oliver et al. (2015). The effectiveness of community engagement
  in public health interventions for disadvantaged groups: a meta-analysis. *BMC Public
  Health*, 15(1), 129.
  <https://doi.org/10.1186/s12889-015-1352-y>
  Does engaging a community help? Mostly yes, with much variation. Open.
- Atwal, Schmider, Buchberger et al. (2023). Prioritisation processes for programme
  implementation and evaluation in public health: A scoping review. *Frontiers in Public
  Health*, 11, 1106163.
  <https://doi.org/10.3389/fpubh.2023.1106163>
  How programmes choose priorities. Open.
- Wahab, Choiriyyah, Wilopo (2017). Determining the Cause of Death: Mortality
  Surveillance Using Verbal Autopsy in Indonesia. *The American Journal of Tropical
  Medicine and Hygiene*, 97(5), 1461-1468.
  <https://doi.org/10.4269/ajtmh.16-0815>
  Causes of death from interviews with families, Indonesia. Open.
