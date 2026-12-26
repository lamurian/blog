# References for the health economics course

For whoever writes a chapter of `content/lectures/health-econ/`. The outline is in
[lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from OpenAlex or
CrossRef, and OpenAlex marks none as retracted. The notes rest on **titles, abstracts and
general knowledge**, unless they say *Read*. Read the part that a chapter cites, or cite
the paper only for what its abstract says. *Guidance* means advice by experts, not
evidence that the advice works.

## Textbooks

We saw the contents, not the pages, so cite them as further reading only.

- Drummond, M. F., Sculpher, M. J., Claxton, K., Stoddart, G. L., & Torrance, G. W.
  (2015). *Methods for the Economic Evaluation of Health Care Programmes* (4th ed.).
  Oxford University Press. Chapters `costs` to `appraisal`.
- Bhattacharya, J., Hyde, T., & Tu, P. (2014). *Health Economics*. Palgrave Macmillan.
  Chapters `scarcity` to `equity`.

## Where experts disagree

- **The threshold.** One to three times GDP a head is often used; the World Health
  Organization's own authors warn against it (Bertram et al.). Estimates of what is given
  up are lower (Woods et al., Ochalek et al.) and rough. Show the answer at each.
- **Whose costs.** The payer's, or everybody's. The Second Panel asks for both.
- **Discounting health.** At the rate of money, or less (Attema et al.).
- **The QALY.** Useful and contested (Nord et al.).

## The whole course

- Suryawati, S., Nadjib, M., Hidayat, B., et al. (2022). *Pedoman Umum Penilaian Teknologi
  Kesehatan di Indonesia*. Komite Penilaian Teknologi Kesehatan, Jakarta.
  <https://repository.badankebijakan.kemkes.go.id/id/eprint/5670/1/PEDOMAN%20UMUM%20PENILAIAN%20TEKNOLOGI%20KESEHATAN%20DI%20INDONESIA.pdf>
  *Read* in part (summary, 5.1 to 5.13). *Guidance*, in Indonesian, no DOI. Society's
  view, EQ-5D-5L with Indonesian values, 3% for costs and health; up to 1 GDP a head very
  cost-effective, 1 to 3 cost-effective. Budget impact beside every evaluation: payer's
  view, five years, not discounted.

The chapters cite more papers than this list, each with its DOI in a footnote.

## 1. `scarcity`

- Kenneth Joseph Arrow (2001). Uncertainty and The Welfare Economics of Medical Care.
  *Journal of Health Politics, Policy and Law*, 26(5), 851.
  <https://doi.org/10.1215/03616878-26-5-851>
  A reprint of the paper of 1963 (*American Economic Review*, 53, 941 to 973). Why care is
  not an ordinary market: illness is unpredictable, and the seller knows more than the
  buyer.
- Rina Agustina et al. (2018). Universal health coverage in Indonesia: concept, progress,
  and challenges. *The Lancet*, 393(10166), 75.
  <https://doi.org/10.1016/s0140-6736(18)31647-7>
  Review of the national insurance (JKN). Check the abstract.

## 2. `demand`

- Michael Baruch Grossman (1972). On the Concept of Health Capital and the Demand for
  Health. *Journal of Political Economy*, 80(2), 223. <https://doi.org/10.1086/259880>
  The founding model of health as a stock that people invest in. No open copy found: cite
  it for the idea only.
- Aviva Aron-Dine et al. (2013). The RAND Health Insurance Experiment, Three Decades
  Later. *The Journal of Economic Perspectives*, 27(1), 197.
  <https://doi.org/10.1257/jep.27.1.197>
  *Read* (tables). The RAND experiment looked at again. Yearly spending (2011 US$): free
  care 2,170; with a 25% share 648 less, 50% 535 less, 95% 845 less (Table 2). Any care:
  93% on free care, 17 points fewer on 95%. Refusing or leaving: 12% on free care, 37% on
  95%, so the groups may no longer be alike. It warns against carrying the famous
  elasticity of -0.2 elsewhere. Open: PMC3943162.
- Amy N. Finkelstein et al. (2012). The Oregon Health Insurance Experiment: Evidence from
  the First Year. *The Quarterly Journal of Economics*, 127(3), 1057.
  <https://doi.org/10.1093/qje/qjs020>
  A lottery for Medicaid in Oregon: more care, less financial strain, better reported
  health in the first year. Open copy: read before citing numbers. Open: PMC3535298.

## 3. `insurance`

- Aviva Aron-Dine et al. (2013): see `demand`.
- Amy N. Finkelstein et al. (2012): see `demand`.
- Kenneth Joseph Arrow (2001): see `scarcity`.
- George A. Akerlof (1970). The Market for "Lemons": Quality Uncertainty and the Market
  Mechanism. *The Quarterly Journal of Economics*, 84(3), 488.
  <https://doi.org/10.2307/1879431>
  Used cars, and why a market can shrink when one side knows more. Cite for the idea.
- Michael Rothschild and Joseph Eugène Stiglitz (1976). Equilibrium in Competitive
  Insurance Markets: An Essay on the Economics of Imperfect Information. *The Quarterly
  Journal of Economics*, 90(4), 629. <https://doi.org/10.2307/1885326>
  What insurers can offer when they cannot see who is at risk. Cite for the idea.

## 4. `equity`

- Adam Robert Wagstaff et al. (1991). On the measurement of inequalities in health.
  *Social Science & Medicine*, 33(5), 545. <https://doi.org/10.1016/0277-9536(91)90212-u>
  With Paci and van Doorslaer. Compares measures of inequality and favours the
  concentration index.
- Adam Robert Wagstaff and Eddy K.A. van Doorslaer (2003). Catastrophe and impoverishment
  in paying for health care: with applications to Vietnam 1993–1998. *Health Economics*,
  12(11), 921. <https://doi.org/10.1002/hec.776>
  Definitions of catastrophic and impoverishing payments. Cite for the definitions.
- Ke Xu et al. (2003). Household catastrophic health expenditure: a multicountry analysis.
  *The Lancet*, 362(9378), 111. <https://doi.org/10.1016/s0140-6736(03)13861-5>
  59 countries; the threshold of 40% of the capacity to pay. Check the abstract.
- Purity Njagi et al. (2020). Decomposition of changes in socioeconomic inequalities in
  catastrophic health expenditure in Kenya. *PLoS ONE*, 15(12), e0244428.
  <https://doi.org/10.1371/journal.pone.0244428>
  The paper behind kenya.csv. Catastrophic: above 40% of spending other than on food. The
  file holds households that sought care, not all households. The article prints 6.5% for
  2013; the flag in their data gives 6.1% with their household weights. Our file has no
  flag: taking off all food gives 7.1%. Read how they define the capacity to pay. Open:
  PMC7771691.
- Rina Agustina et al. (2018): see `scarcity`.
- Agnes Bhakti Pratiwi et al. (2021). Is Indonesia achieving universal health coverage?
  Secondary analysis of national data on insurance coverage, health spending and service
  availability. *BMJ Open*, 11(10), e050565. <https://doi.org/10.1136/bmjopen-2021-050565>
  Coverage, spending and services in Indonesia. Open: PMC8491299.

## 5. `costs`

- Allison Larg and John Robert Moss (2011). Cost-of-Illness Studies: A Guide to Critical
  Evaluation. *PharmacoEconomics*, 29(8), 653.
  <https://doi.org/10.2165/11588380-000000000-00000>
  Guide to judging cost-of-illness studies. Check the abstract.
- Arthur E. Attema et al. (2018). Discounting in Economic Evaluations.
  *PharmacoEconomics*, 36(7), 745. <https://doi.org/10.1007/s40273-018-0672-z>
  Why and how to discount, and whether health and money get the same rate. Open: PMC5999124.
- Pramitha Esha Nirmala Dewi et al. (2024): see `appraisal`.
- Gillian D Sanders et al. (2016). Recommendations for Conduct, Methodological Practices,
  and Reporting of Cost-effectiveness Analyses: Second Panel on Cost-Effectiveness in
  Health and Medicine. *JAMA*, 316(10), 1093. <https://doi.org/10.1001/jama.2016.12195>
  *Guidance*: two reference cases, health care and society; an impact inventory.

## 6. `expenditure`

- Partha Deb and Edward C. Norton (2018). Modeling Health Care Expenditures and Use.
  *Annual Review of Public Health*, 39(1), 489.
  <https://doi.org/10.1146/annurev-publhealth-040617-013517>
  *Guidance* with worked examples on MEPS: two-part models, generalised linear models,
  counts.
- Willard G. Manning and John Mullahy (2001). Estimating Log Models: To Transform or Not
  to Transform?. *Journal of Health Economics*, 20(4), 461.
  <https://doi.org/10.1016/s0167-6296(01)00086-8>
  When ordinary regression on logs misleads after turning back, and the alternatives.
  Working paper open.
- Simon G. Thompson and J A Barber (2000): see `trial`.

## 7. `outcomes`

- Milton C. Weinstein et al. (2009). QALYs: The Basics. *Value in Health*, 12, S5.
  <https://doi.org/10.1111/j.1524-4733.2009.00515.x>
  Short introduction to the QALY.
- Erik Nord et al. (2009). QALYs: Some Challenges. *Value in Health*, 12, S10.
  <https://doi.org/10.1111/j.1524-4733.2009.00516.x>
  Objections to it: severity, age, whose values.
- Fredrick Dermawan Purba et al. (2017). The Indonesian EQ-5D-5L Value Set.
  *PharmacoEconomics*, 35(11), 1153. <https://doi.org/10.1007/s40273-017-0538-9>
  *Read* (methods and Table 3). 1,054 Indonesians, time trade-off and discrete choice.
  Worst state -0.865; mobility weighs most. Open: PMC5656740.

## 8. `comparison`

- Mike Paulden (2020). Calculating and Interpreting ICERs and Net Benefit.
  *PharmacoEconomics*, 38(8), 785. <https://doi.org/10.1007/s40273-020-00914-6>
  How to compute ratios with many options, dominance, net benefit. There is a correction,
  10.1007/s40273-020-00950-2.
- Aaron A. Stinnett and John Mullahy (1998). Net Health Benefits: A New Framework for the
  Analysis of Uncertainty in Cost-Effectiveness Analysis. *Medical Decision Making*,
  18(2_suppl), S68. <https://doi.org/10.1177/0272989x98018002s09>
  Net benefit instead of a ratio. NBER technical paper 227 is open.
- Melanie Y. Bertram et al. (2016). Cost–effectiveness thresholds: pros and cons.
  *Bulletin of the World Health Organization*, 94(12), 925.
  <https://doi.org/10.2471/blt.15.164418>
  Authors from the World Health Organization: why 1 to 3 times GDP should not be used as a
  rule for decisions. Open: PMC5153921.
- Beth S. Woods et al. (2016). Country-Level Cost-Effectiveness Thresholds: Initial
  Estimates and the Need for Further Research. *Value in Health*, 19(8), 929.
  <https://doi.org/10.1016/j.jval.2016.02.017>
  *Read* (Table 1). Thresholds from what health systems give up. Indonesia: 14% to 51% of
  GDP a head (2013 US$ 472 to 1,786 at a GDP of 3,475). Rough: carried over from a British
  estimate. Open: PMC5193154.
- Jessica Ochalek et al. (2018). Estimating health opportunity costs in low-income and
  middle-income countries: a novel approach and evidence from cross-country data. *BMJ
  Global Health*, 3(6), e000964. <https://doi.org/10.1136/bmjgh-2018-000964>
  Another estimate of what is given up, per DALY averted. Open: PMC6231096.
- Gillian D Sanders et al. (2016): see `costs`.

## 9. `trial`

- Scott David Ramsey et al. (2015). Cost-Effectiveness Analysis Alongside Clinical Trials
  II—An ISPOR Good Research Practices Task Force Report. *Value in Health*, 18(2), 161.
  <https://doi.org/10.1016/j.jval.2015.02.001>
  *Guidance* (ISPOR) for evaluations alongside trials.
- Ângela Jornada Ben et al. (2023). Conducting Trial-Based Economic Evaluations Using R: A
  Tutorial. *PharmacoEconomics*, 41(11), 1403.
  <https://doi.org/10.1007/s40273-023-01301-7>
  Tutorial with R code: missing data, skew, correlation, baseline imbalance. Open:
  PMC10570221.
- Simon G. Thompson and J A Barber (2000). How should cost data in pragmatic randomised
  trials be analysed?. *BMJ*, 320(7243), 1197. <https://doi.org/10.1136/bmj.320.7243.1197>
  The budget needs the arithmetic mean: do not test logs or medians of cost. Open:
  PMC1127588.
- Andrea Manca et al. (2004). Estimating mean QALYs in trial‐based cost‐effectiveness
  analysis: the importance of controlling for baseline utility. *Health Economics*, 14(5),
  487. <https://doi.org/10.1002/hec.944>
  Adjust QALYs for the utility at the start. Check the abstract. Print year 2005.
- Rita Faria et al. (2014). A Guide to Handling Missing Data in Cost-Effectiveness
  Analysis Conducted Within Randomised Controlled Trials. *PharmacoEconomics*, 32(12),
  1157. <https://doi.org/10.1007/s40273-014-0193-3>
  Missing costs and effects, step by step. Open: PMC4244574.

## 10. `model`

- Uwe Siebert et al. (2012). State-Transition Modeling: A Report of the ISPOR-SMDM
  Modeling Good Research Practices Task Force-3. *Value in Health*, 15(6), 812.
  <https://doi.org/10.1016/j.jval.2012.06.014>
  *Guidance* (ISPOR-SMDM) on Markov and other state-transition models.
- Fernando Alarid‐Escudero et al. (2022). An Introductory Tutorial on Cohort
  State-Transition Models in R Using a Cost-Effectiveness Analysis Example. *Medical
  Decision Making*, 43(1), 3. <https://doi.org/10.1177/0272989x221103163>
  Tutorial: a cohort model in base R. Open: PMC9742144.
- Risha A. Gidwani and Louise B. Russell (2020). Estimating Transition Probabilities from
  Published Evidence: A Tutorial for Decision Modelers. *PharmacoEconomics*, 38(11), 1153.
  <https://doi.org/10.1007/s40273-020-00937-z>
  From published risks and rates to transition probabilities. Open: PMC7426391.

## 11. `survival`

- Nicholas R. Latimer (2013). Survival Analysis for Economic Evaluations Alongside
  Clinical Trials—Extrapolation with Patient-Level Data: Inconsistencies, Limitations, and
  a Practical Guide. *Medical Decision Making*, 33(6), 743.
  <https://doi.org/10.1177/0272989x12472398>
  A process for choosing a survival curve, and how often it is not followed.
- Doug Coyle et al. (2023). Extrapolating Clinical Evidence Within Economic Evaluations.
  *Canadian Journal of Health Technologies*, 3(5), .
  <https://doi.org/10.51731/cjht.2023.649>
  *Guidance* from Canada on extrapolating.

## 12. `uncertainty`

- Andrew H. Briggs et al. (2012). Model Parameter Estimation and Uncertainty: A Report of
  the ISPOR-SMDM Modeling Good Research Practices Task Force-6. *Value in Health*, 15(6),
  835. <https://doi.org/10.1016/j.jval.2012.04.014>
  *Guidance* (ISPOR-SMDM): which distribution for which input, and how to report.
- Elisabeth A. L. Fenwick et al. (2001). Representing uncertainty: the role of
  cost‐effectiveness acceptability curves. *Health Economics*, 10(8), 779.
  <https://doi.org/10.1002/hec.635>
  What an acceptability curve does and does not say. Check the abstract.
- Elisabeth A. L. Fenwick et al. (2006). Using and interpreting cost-effectiveness
  acceptability curves: an example using data from a trial of management strategies for
  atrial fibrillation. *BMC Health Services Research*, 6(1), 52.
  <https://doi.org/10.1186/1472-6963-6-52>
  The same with a worked trial, open. Open: PMC1538588.
- Elisabeth A. L. Fenwick et al. (2020). Value of Information Analysis for Research
  Decisions—An Introduction: Report 1 of the ISPOR Value of Information Analysis Emerging
  Good Practices Task Force. *Value in Health*, 23(2), 139.
  <https://doi.org/10.1016/j.jval.2020.01.001>
  *Guidance* (ISPOR): what more research is worth.

## 13. `budget`

- Rina Agustina et al. (2018): see `scarcity`.
- Sean D. Sullivan et al. (2013). Budget Impact Analysis—Principles of Good Practice:
  Report of the ISPOR 2012 Budget Impact Analysis Good Practice II Task Force. *Value in
  Health*, 17(1), 5. <https://doi.org/10.1016/j.jval.2013.08.2291>
  *Guidance* (ISPOR) on budget impact. The issue is of January 2014.
- Alyssa M. Bilinski et al. (2017). When cost-effective interventions are unaffordable:
  Integrating cost-effectiveness and budget impact in priority setting for global health
  programs. *PLoS Medicine*, 14(10), e1002397.
  <https://doi.org/10.1371/journal.pmed.1002397>
  Good value and still unaffordable; how to report both. Open: PMC5624570.
- Kinanti Khansa Chavarina et al. (2023). Navigating HTA implementation: a review of
  Indonesia’s revised HTA guideline. *The Lancet Regional Health - Southeast Asia*, 17,
  100280. <https://doi.org/10.1016/j.lansea.2023.100280>
  *Read.* A short comment on the Indonesian guideline of 2022. Open: PMC10506045.
- Kinanti Khansa Chavarina et al. (2023). Health economic evaluations for Indonesia: a
  systematic review assessing evidence quality and adherence to the Indonesian Health
  Technology Assessment (HTA) Guideline. *The Lancet Regional Health - Southeast Asia*,
  13, 100184. <https://doi.org/10.1016/j.lansea.2023.100184>
  *Read* in part. 84 Indonesian evaluations. The guideline of 2017 asks for a discount
  rate of 3%. Open: PMC10306002.

## 14. `appraisal`

- Kinanti Khansa Chavarina et al. (2023): see `budget`.
- Don Husereau et al. (2022). Consolidated Health Economic Evaluation Reporting Standards
  2022 (CHEERS 2022) Statement: Updated Reporting Guidance for Health Economic
  Evaluations. *Value in Health*, 25(1), 3. <https://doi.org/10.1016/j.jval.2021.11.1351>
  *Guidance.* The 28 items. Also in *BMJ* (10.1136/bmj-2021-067975).
- Don Husereau et al. (2022). Consolidated Health Economic Evaluation Reporting Standards
  (CHEERS) 2022 Explanation and Elaboration: A Report of the ISPOR CHEERS II Good
  Practices Task Force. *Value in Health*, 25(1), 10.
  <https://doi.org/10.1016/j.jval.2021.10.008>
  Explains each item with examples.
- Z Philips et al. (2004). Review of guidelines for good practice in decision-analytic
  modelling in health technology assessment. *Health Technology Assessment*, 8(36), iii.
  <https://doi.org/10.3310/hta8360>
  Checklist for models.
- Pramitha Esha Nirmala Dewi et al. (2024). Cost–utility analysis of using high-intensity
  statin among post-hospitalized acute coronary syndrome patients. *The Egyptian Heart
  Journal*, 76(1), 47. <https://doi.org/10.1186/s43044-024-00478-2>
  *Read.* High against lower dose statins after a heart attack, Indonesia. Reports Rp
  31,843,493 per QALY (about US$ 2,144). **We could not rebuild that from its printed
  table**, which has no way to die from the resolved state. Be fair: say what we could not
  rebuild, not that it is wrong. Open: PMC11016526.
- Gillian D Sanders et al. (2016): see `costs`.
