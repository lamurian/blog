# References for the course on digital health systems and infrastructure

For whoever writes a chapter of `content/lectures/digital-health/`. The outline and the data
are in [lectures.md](lectures.md).

**How far these were checked, in December 2026.** The journal records come from CrossRef, and the
open copies (PMC) from Europe PMC. The papers were not read when this list was made. Read
the part that a chapter cites, or cite the paper only for what its abstract says. What
the writers read is noted under each chapter.

## Textbooks

- Winter, Ammenwerth, Haux et al. (2023). *Health Information Systems: Technological and
  Management Perspectives* (3rd ed.). Springer, open access.
  <https://doi.org/10.1007/978-3-031-12310-8>
- Shortliffe, Cimino (Eds.) (2021). *Biomedical Informatics* (5th ed.). Springer.
  <https://doi.org/10.1007/978-3-030-58721-5> Contents seen only.
- Dixon (Ed.) (2023). *Health Information Exchange* (2nd ed.). Academic Press. Contents seen
  only. A chapter on architectures: <https://doi.org/10.1016/b978-0-323-90802-3.00001-0>

## Where experts disagree

- **One national system or many joined.** England, Australia and the United States chose differently,
  and no design won everywhere.
- **Opting out.** Whether it biases research enough to matter is argued more often than
  measured; for the European Health Data Space we found no measurement.
- **Cloud or own machines.** The answer depends on law, money and who is there at night.
- **Do attacks cost lives?** The study of WannaCry found no more deaths and calls that a crude
  measure; later work from the United States is still argued about.

## 1. `landscape`

- Labrique, Agarwal, Tamrat et al. (2020). WHO Digital Health Guidelines: a milestone for
  global health. *npj Digital Medicine*, 3(1), 120.
  <https://doi.org/10.1038/s41746-020-00330-2> Open: PMC7501250.
- Oh, Jadad, Rizo et al. (2005). What Is eHealth (3): A Systematic Review of Published
  Definitions. *Journal of Medical Internet Research*, 7(1).
  <https://doi.org/10.2196/jmir.7.1.e1> Open: PMC1550636.
- van Gemert-Pijnen, Nijland, van Limburg et al. (2011). A Holistic Framework to Improve
  the Uptake and Impact of eHealth Technologies. *Journal of Medical Internet Research*,
  13(4), e111. <https://doi.org/10.2196/jmir.1672> Open: PMC3278097.
- WHO (2023). *Classification of digital interventions, services and applications in health*, 2nd ed.
  <https://www.who.int/publications/i/item/9789240081949>, as a code system <https://smart.who.int/base/CodeSystem-CDHIv2.html>
- WHO (2021). *Global strategy on digital health 2020-2025*. <https://www.who.int/publications/i/item/9789240020924>
- WHO (2019). *WHO guideline: recommendations on digital interventions for health system strengthening*.
  <https://www.who.int/publications/i/item/9789241550505>

## 2. `system`

- Winter, Ammenwerth, Haux et al. (2023). Health Information Systems. *Health
  Informatics*. <https://doi.org/10.1007/978-3-031-12310-8>
- Haux (2006). Health information systems – past, present, future. *International Journal
  of Medical Informatics*, 75(3-4), 268-281.
  <https://doi.org/10.1016/j.ijmedinf.2005.08.002>
- Star, Ruhleder (1996). Steps Toward an Ecology of Infrastructure: Design and Access for
  Large Information Spaces. *Information Systems Research*, 7(1), 111-134.
  <https://doi.org/10.1287/isre.7.1.111>
- Mutale, Chintu, Amoroso et al. (2013). Improving health information systems for decision
  making across five sub-Saharan African countries: Implementation strategies from the
  African Health Initiative. *BMC Health Services Research*, 13(S2), S9.
  <https://doi.org/10.1186/1472-6963-13-s2-s9> Open: PMC3668230.
- Winter 2023 is open access: chapters on basic concepts, on what systems are made of, and on architecture.

## 3. `ground`

- Adair-Rohani, Zukor, Bonjour et al. (2013). Limited electricity access in health
  facilities of sub-Saharan Africa: a systematic review of data on electricity access,
  sources, and reliability. *Global Health: Science and Practice*, 1(2), 249-261.
  <https://doi.org/10.9745/ghsp-d-13-00037> Open: PMC4168575.
- Labrique, Wadhwani, Williams et al. (2018). Best practices in scaling digital health in
  low and middle income countries. *Globalization and Health*, 14(1), 103.
  <https://doi.org/10.1186/s12992-018-0424-z> Open: PMC6215624.
- World Bank indicators: <https://data.worldbank.org/indicator/IT.NET.USER.ZS>, EG.ELC.ACCS.ZS
- WHO implementation guide (see `practice`), on the enabling environment.

## 4. `architecture`

- Mandl, Kohane (2009). No Small Change for the Health Information Economy. *New England
  Journal of Medicine*, 360(13), 1278-1281. <https://doi.org/10.1056/nejmp0900411>
- Kapitan, Heddema, Dekker et al. (2025). Data Interoperability in Context: The Importance
  of Open-Source Implementations When Choosing Open Standards. *Journal of Medical
  Internet Research*, 27, e66616. <https://doi.org/10.2196/66616> Open: PMC12041819.
- Winter, Ammenwerth, Haux et al. (2023). Health Information Systems. *Health
  Informatics*. <https://doi.org/10.1007/978-3-031-12310-8>
- WHO, ITU (2020). *Digital Health Platform Handbook: Building a Digital Information Infrastructure
  (Infostructure) for Health*. <https://www.itu.int/dms_pub/itu-d/opb/str/D-STR-E_HEALTH.10-2020-PDF-E.pdf>
- OpenHIE architecture: <https://guides.ohie.org/arch-spec/>; X-Road: <https://x-road.global/>

## 5. `registries`

- Maina, Ouma, Macharia et al. (2019). A spatial database of health facilities managed by
  the public health sector in sub Saharan Africa. *Scientific Data*, 6(1), 134.
  <https://doi.org/10.1038/s41597-019-0142-2> Open: PMC6658526.
- South, Dicko, Herringer et al. (2021). A reproducible picture of open access health
  facility data in Africa and R tools to support improvement. *Wellcome Open Research*, 5,
  157. <https://doi.org/10.12688/wellcomeopenres.16075.2> Open: PMC7780339.
- MEASURE Evaluation, WHO and others, *Master Facility List Resource Package* (2018):
  <https://www.measureevaluation.org/resources/publications/ms-18-134.html> (check the record)

## 6. `hosting`

- Kuo (2011). Opportunities and Challenges of Cloud Computing to Improve Health Care
  Services. *Journal of Medical Internet Research*, 13(3), e67.
  <https://doi.org/10.2196/jmir.1867> Open: PMC3222190.
- Tennison, Roschnik, Ashby et al. (2021). Health care's response to climate change: a
  carbon footprint assessment of the NHS in England. *The Lancet Planetary Health*, 5(2),
  e84-e92. <https://doi.org/10.1016/s2542-5196(20)30271-0> Open: PMC7887664.
- NIST (2011). *The NIST Definition of Cloud Computing*, SP 800-145. <https://doi.org/10.6028/NIST.SP.800-145>

## 7. `reliability`

- Larsen, Fong, Wernz et al. (2017). Implications of electronic health record downtime: an
  analysis of patient safety event reports. *Journal of the American Medical Informatics
  Association*, 25(2), 187-191. <https://doi.org/10.1093/jamia/ocx057> Open: PMC7647128.
- Sittig, Gonzalez, Singh (2014). Contingency planning for electronic health record-based
  care continuity: A survey of recommended practices. *International Journal of Medical
  Informatics*, 83(11), 797-804. <https://doi.org/10.1016/j.ijmedinf.2014.07.007>
- Walsh, Borycki, Kushniruk (2020). Effects of Electronic Medical Record Downtime on
  Patient Safety, Downtime Mitigation, and Downtime Plans. *International Journal of
  Extreme Automation and Connectivity in Healthcare*, 2(1), 161-186.
  <https://doi.org/10.4018/ijeach.2020010110>
- Beyer and others (eds.) (2016). *Site Reliability Engineering*, chapter "Embracing Risk".
  <https://sre.google/sre-book/embracing-risk/>

## 8. `security`

- Ghafur, Kristensen, Honeyford et al. (2019). A retrospective impact analysis of the
  WannaCry cyberattack on the NHS. *npj Digital Medicine*, 2(1), 98.
  <https://doi.org/10.1038/s41746-019-0161-6> Open: PMC6775064.
- Argaw, Troncoso-Pastoriza, Lacey et al. (2020). Cybersecurity of Hospitals: discussing
  the challenges and working towards mitigating the risks. *BMC Medical Informatics and
  Decision Making*, 20(1), 146. <https://doi.org/10.1186/s12911-020-01161-7> Open:
  PMC7333281.
- Kruse, Frederick, Jacobson et al. (2017). Cybersecurity in healthcare: A systematic
  review of modern threats and trends. *Technology and Health Care*, 25(1), 1-10.
  <https://doi.org/10.3233/thc-161263>
- Neprash, McGlave, Cross et al. (2022). Trends in Ransomware Attacks on US Hospitals,
  Clinics, and Other Health Care Delivery Organizations, 2016-2021. *JAMA Health Forum*,
  3(12), e224873. <https://doi.org/10.1001/jamahealthforum.2022.4873> Open: PMC9856685.
- National Audit Office (2017, revised 2018). *Investigation: WannaCry cyber attack and the NHS*.
  <https://www.nao.org.uk/wp-content/uploads/2017/10/Investigation-WannaCry-cyber-attack-and-the-NHS.pdf>
- PwC for the HSE (2021). *Conti cyber attack on the HSE: Independent Post Incident Review*.
  <https://about.hse.ie/publications/conti-cyber-attack-on-the-hse-independent-post-incident-review/>
- NIST (2024). *The NIST Cybersecurity Framework (CSF) 2.0*, 26 February 2024, two days after this
  chapter's date: use version 1.1 (2018) or say nothing of a version.

## 9. `safety`

- Magrabi, Ong, Runciman et al. (2012). Using FDA reports to inform a classification for
  health information technology safety problems. *Journal of the American Medical
  Informatics Association*, 19(1), 45-53. <https://doi.org/10.1136/amiajnl-2011-000369>
  Open: PMC3240763.
- Kim, Coiera, Magrabi (2017). Problems with health information technology and their
  effects on care delivery and patient outcomes: a systematic review. *Journal of the
  American Medical Informatics Association*, 24(2), 246-250.
  <https://doi.org/10.1093/jamia/ocw154> Open: PMC7651955.
- Magrabi, Baker, Sinha et al. (2015). Clinical safety of England's national programme for
  IT: A retrospective analysis of all reported safety events 2005 to 2011. *International
  Journal of Medical Informatics*, 84(3), 198-206.
  <https://doi.org/10.1016/j.ijmedinf.2014.12.003>
- NHS England, *Digital clinical safety assurance* (standards DCB0129 and DCB0160, 2018 versions):
  <https://www.england.nhs.uk/long-read/digital-clinical-safety-assurance/>
- Regulation (EU) 2017/745 on medical devices: <https://eur-lex.europa.eu/eli/reg/2017/745/oj/eng> (Article 2, Annex VIII rule 11)

## 10. `telehealth`

- Flodgren, Rachas, Farmer et al. (2015). Interactive telemedicine: effects on
  professional practice and health care outcomes. *Cochrane Database of Systematic
  Reviews*, 2016(12). <https://doi.org/10.1002/14651858.cd002098.pub2> Open: PMC6473731.
- Greenhalgh, Vijayaraghavan, Wherton et al. (2016). Virtual online consultations:
  advantages and limitations (VOCAL) study. *BMJ Open*, 6(1), e009388.
  <https://doi.org/10.1136/bmjopen-2015-009388> Open: PMC4735312.
- Salisbury, Murphy, Duncan (2020). The Impact of Digital-First Consultations on Workload
  in General Practice: Modeling Study. *Journal of Medical Internet Research*, 22(6),
  e18203. <https://doi.org/10.2196/18203> Open: PMC7327596.
- Payne, Clarke, Swann et al. (2023). Patient safety in remote primary care encounters:
  multimethod qualitative study combining Safety I and Safety II analysis. *BMJ Quality &
  Safety*, 33(9), 573-586. <https://doi.org/10.1136/bmjqs-2023-016674> Open: PMC11347200.
- Greenhalgh, Shaw, Wherton et al. (2018). Real-World Implementation of Video Outpatient
  Consultations at Macro, Meso, and Micro Levels: Mixed-Method Study. *Journal of Medical
  Internet Research*, 20(4), e150. <https://doi.org/10.2196/jmir.9897> Open: PMC5930173.

## 11. `portal`

- Delbanco, Walker, Bell et al. (2012). Inviting Patients to Read Their Doctors' Notes: A
  Quasi-experimental Study and a Look Ahead. *Annals of Internal Medicine*, 157(7),
  461-470. <https://doi.org/10.7326/0003-4819-157-7-201210020-00002> Open: PMC3908866.
- Bell, Delbanco, Elmore et al. (2020). Frequency and Types of Patient-Reported Errors in
  Electronic Health Record Ambulatory Care Notes. *JAMA Network Open*, 3(6), e205867.
  <https://doi.org/10.1001/jamanetworkopen.2020.5867> Open: PMC7284300.
- Neves, Freise, Laranjo et al. (2020). Impact of providing patients access to electronic
  health records on quality and safety of care: a systematic review and meta-analysis.
  *BMJ Quality & Safety*, 29(12), 1019-1032. <https://doi.org/10.1136/bmjqs-2019-010581>
  Open: PMC7785164.
- Eurostat: <https://ec.europa.eu/eurostat/databrowser/view/isoc_ci_ac_i/>

## 12. `divide`

- Veinot, Mitchell, Ancker (2018). Good intentions are not enough: how informatics
  interventions can worsen inequality. *Journal of the American Medical Informatics
  Association*, 25(8), 1080-1088. <https://doi.org/10.1093/jamia/ocy052> Open: PMC7646885.
- Neter, Brainin (2012). eHealth Literacy: Extending the Digital Divide to the Realm of
  Health Information. *Journal of Medical Internet Research*, 14(1), e19.
  <https://doi.org/10.2196/jmir.1619> Open: PMC3374546.
- Crawford, Serhal (2020). Digital Health Equity and COVID-19: The Innovation Curve Cannot
  Reinforce the Social Gradient of Health. *Journal of Medical Internet Research*, 22(6),
  e19361. <https://doi.org/10.2196/19361> Open: PMC7268667.
- Tudor Hart (1971). THE INVERSE CARE LAW. *The Lancet*, 297(7696), 405-412.
  <https://doi.org/10.1016/s0140-6736(71)92410-x>
- WCAG 2.2 (W3C, 5 October 2023): <https://www.w3.org/TR/WCAG22/>

## 13. `evidence`

- Eysenbach (2005). The Law of Attrition. *Journal of Medical Internet Research*, 7(1),
  e11. <https://doi.org/10.2196/jmir.7.1.e11> Open: PMC1550631.
- Baumel, Muench, Edan et al. (2019). Objective User Engagement With Mental Health Apps:
  Systematic Search and Panel-Based Usage Analysis. *Journal of Medical Internet
  Research*, 21(9), e14567. <https://doi.org/10.2196/14567> Open: PMC6785720.
- PROUDFOOT, GOLDBERG, MANN et al. (2003). Computerized, interactive, multimedia
  cognitive-behavioural program for anxiety and depression in general practice.
  *Psychological Medicine*, 33(2), 217-227. <https://doi.org/10.1017/s0033291702007225>
- Stern, Brönneke, Debatin et al. (2022). Advancing digital health applications:
  priorities for innovation in real-world evidence generation. *The Lancet Digital
  Health*, 4(3), e200-e206. <https://doi.org/10.1016/s2589-7500(21)00292-2>
- NICE (2018, updated 2022). *Evidence standards framework for digital health technologies*, ECD7:
  <https://www.nice.org.uk/corporate/ecd7>
- WHO (2016). *Monitoring and evaluating digital health interventions*: <https://www.who.int/publications/i/item/9789241511766>
- The German agency BfArM on DiGA did not answer from here: use Stern 2022.

## 14. `governance`

- Coiera (2009). Building a National Health IT System from the Middle Out. *Journal of the
  American Medical Informatics Association*, 16(3), 271-273.
  <https://doi.org/10.1197/jamia.m3183> Open: PMC2732241.
- Sheikh, Cornford, Barber et al. (2011). Implementation and adoption of nationwide
  electronic health records in secondary care in England: final qualitative results from
  prospective national evaluation in "early adopter" hospitals. *BMJ*, 343(oct17 1),
  d6054-d6054. <https://doi.org/10.1136/bmj.d6054> Open: PMC3195310.
- Greenhalgh, Stramer, Bratan et al. (2010). Adoption and non-adoption of a shared
  electronic summary record in England: a mixed-method case study. *BMJ*, 340(jun16 4),
  c3111-c3111. <https://doi.org/10.1136/bmj.c3111>
- GREENHALGH, RUSSELL, ASHCROFT et al. (2011). Why National eHealth Programs Need Dead
  Philosophers: Wittgensteinian Reflections on Policymakers’ Reluctance to Learn from
  History. *Milbank Quarterly*, 89(4), 533-563.
  <https://doi.org/10.1111/j.1468-0009.2011.00642.x> Open: PMC3250633.
- Morrison, Robertson, Cresswell et al. (2011). Understanding Contrasting Approaches to
  Nationwide Implementations of Electronic Health Record Systems: England, the USA and
  Australia. *Journal of Healthcare Engineering*, 2(1), 25-41.
  <https://doi.org/10.1260/2040-2295.2.1.25>
- WHO, ITU (2012). *National eHealth Strategy Toolkit*. <https://www.who.int/publications/i/item/national-ehealth-strategy-toolkit>,
  <https://www.itu.int/pub/D-STR-E_HEALTH.05-2012>

## 15. `ownership`

- Fleming, Culler, McCorkle et al. (2011). The Financial And Nonfinancial Costs Of
  Implementing Electronic Health Records In Primary Care Practices. *Health Affairs*,
  30(3), 481-489. <https://doi.org/10.1377/hlthaff.2010.0768>
- Koppel, Kreda (2009). Health Care Information Technology Vendors' “Hold Harmless”
  Clause. *JAMA*, 301(12), 1276. <https://doi.org/10.1001/jama.2009.398>
- Kapitan, Heddema, Dekker et al. (2025). Data Interoperability in Context: The Importance
  of Open-Source Implementations When Choosing Open Standards. *Journal of Medical
  Internet Research*, 27, e66616. <https://doi.org/10.2196/66616> Open: PMC12041819.
- Digital Public Goods Alliance, the standard: <https://www.digitalpublicgoods.net/standard>
- WHO implementation guide (see `practice`), chapter on budget and total cost of ownership.

## 16. `scale`

- Huang, Blaschke, Lucas (2017). Beyond pilotitis: taking digital health interventions to
  the national level in China and Uganda. *Globalization and Health*, 13(1), 49.
  <https://doi.org/10.1186/s12992-017-0275-z> Open: PMC5535287.
- Labrique, Wadhwani, Williams et al. (2018). Best practices in scaling digital health in
  low and middle income countries. *Globalization and Health*, 14(1), 103.
  <https://doi.org/10.1186/s12992-018-0424-z> Open: PMC6215624.
- Greenhalgh, Papoutsi (2019). Spreading and scaling up innovation and improvement. *BMJ*,
  l2068. <https://doi.org/10.1136/bmj.l2068> Open: PMC6519511.
- WHO, *The MAPS toolkit: mHealth assessment and planning for scale* (2015):
  <https://www.who.int/publications/i/item/9789241509510>

## 17. `countries`

- Jormanainen (2018). Large-scale implementation and adoption of the Finnish national
  Kanta services in 2010–2017: a prospective, longitudinal, indicator-based study.
  *Finnish Journal of eHealth and eWelfare*, 10(4). <https://doi.org/10.23996/fjhw.74511>
- Jormanainen, Reponen (2020). CAF and CAMM analyses on the first 10 years of national
  Kanta services in Finland. *Finnish Journal of eHealth and eWelfare*, 12(4).
  <https://doi.org/10.23996/fjhw.98548>
- Greenhalgh, Stramer, Bratan et al. (2010). Adoption and non-adoption of a shared
  electronic summary record in England: a mixed-method case study. *BMJ*, 340(jun16 4),
  c3111-c3111. <https://doi.org/10.1136/bmj.c3111>
- Sheikh, Cornford, Barber et al. (2011). Implementation and adoption of nationwide
  electronic health records in secondary care in England: final qualitative results from
  prospective national evaluation in "early adopter" hospitals. *BMJ*, 343(oct17 1),
  d6054-d6054. <https://doi.org/10.1136/bmj.d6054> Open: PMC3195310.
- Mishra, Yadav, Joe (2024). The Ayushman Bharat Digital Mission of India: An Assessment.
  *Health Systems & Reform*, 10(2), 2392290.
  <https://doi.org/10.1080/23288604.2024.2392290>
- Morrison, Robertson, Cresswell et al. (2011). Understanding Contrasting Approaches to
  Nationwide Implementations of Electronic Health Record Systems: England, the USA and
  Australia. *Journal of Healthcare Engineering*, 2(1), 25-41.
  <https://doi.org/10.1260/2040-2295.2.1.25>
- Estonia: a review of 2022, open: <https://pmc.ncbi.nlm.nih.gov/articles/PMC9301098/>; <https://x-road.global/>
- England: Wachter (2016). *Making IT work*. <https://assets.publishing.service.gov.uk/government/uploads/system/uploads/attachment_data/file/550866/Wachter_Review_Accessible.pdf>
- Australia: Australian National Audit Office (2019). *Implementation of the My Health Record System*,
  Auditor-General Report 13 of 2019-20. <https://www.anao.gov.au/work/performance-audit/implementation-the-my-health-record-system>
- Indonesia: circular HK.02.02/D/7093/2023, as in `interoperability/practice`.

## 18. `borders`

- Jõgi, Timonen, Saastamoinen et al. (2023). Implementation of European Cross-border
  Electronic Prescription and Electronic Dispensing Service: Cross-sectional Survey.
  *Journal of Medical Internet Research*, 25, e42453. <https://doi.org/10.2196/42453>
  Open: PMC10132001.
- Bruthans, Jiráková (2023). The Current State and Usage of European Electronic
  Cross-border Health Services (eHDSI). *Journal of Medical Systems*, 47(1), 21.
  <https://doi.org/10.1007/s10916-023-01920-9> Open: PMC9918835.
- Marelli, Stevens, Sharon et al. (2023). The European health data space: Too big to
  succeed?. *Health Policy*, 135, 104861.
  <https://doi.org/10.1016/j.healthpol.2023.104861> Open: PMC10448378.
- **Regulation (EU) 2025/327** of 11 February 2025 on the European Health Data Space, OJ L, 5 March 2025:
  <https://eur-lex.europa.eu/eli/reg/2025/327/oj/eng>. Articles 3 to 15, 23, 25 to 49, 105.

## 19. `reuse`

- Brück, Sanmark, Ponkilainen et al. (2024). European health regulations reduce
  registry-based research. *Health Research Policy and Systems*, 22(1), 135.
  <https://doi.org/10.1186/s12961-024-01228-1> Open: PMC11443657.
- Carter, Laurie, Dixon-Woods (2015). The social licence for research: why care.data ran
  into trouble. *Journal of Medical Ethics*, 41(5), 404-409.
  <https://doi.org/10.1136/medethics-2014-102374> Open: PMC4431337.
- de Man, Wieland-Jorna, Torensma et al. (2023). Opt-In and Opt-Out Consent Procedures for
  the Reuse of Routinely Recorded Health Data in Scientific Research and Their
  Consequences for Consent Rate and Consent Bias: Systematic Review. *Journal of Medical
  Internet Research*, 25, e42131. <https://doi.org/10.2196/42131> Open: PMC10015347.
- Aitken, de St. Jorre, Pagliari et al. (2016). Public responses to the sharing and
  linkage of health data for research purposes: a systematic review and thematic synthesis
  of qualitative studies. *BMC Medical Ethics*, 17(1), 73.
  <https://doi.org/10.1186/s12910-016-0153-x> Open: PMC5103425.
- Kalkman, van Delden, Banerjee et al. (2019). Patients’ and public views and attitudes
  towards the sharing of health data for research: a narrative review of the empirical
  evidence. *Journal of Medical Ethics*, 48(1), 3-13.
  <https://doi.org/10.1136/medethics-2019-105651> Open: PMC8717474.
- Green, Ritchie (2023). The present and future of the Five Safes framework. *Journal of
  Privacy and Confidentiality*, 13(2). <https://doi.org/10.29012/jpc.831>
- Marelli, Stevens, Sharon et al. (2023). The European health data space: Too big to
  succeed?. *Health Policy*, 135, 104861.
  <https://doi.org/10.1016/j.healthpol.2023.104861> Open: PMC10448378.
- **Regulation (EU) 2025/327**: Articles 50 to 81, 105. <https://eur-lex.europa.eu/eli/reg/2025/327/oj/eng>
- Findata: <https://findata.fi/en/>

## 20. `needs`

- Gulliksen, Göransson, Boivie et al. (2003). Key principles for user-centred systems
  design. *Behaviour & Information Technology*, 22(6), 397-409.
  <https://doi.org/10.1080/01449290310001624329>
- Unertl, Novak, Johnson et al. (2010). Traversing the many paths of workflow research:
  developing a conceptual framework of workflow terminology through a systematic
  literature review. *Journal of the American Medical Informatics Association*, 17(3),
  265-273. <https://doi.org/10.1136/jamia.2010.004333> Open: PMC2995718.
- LeRouge, Ma, Sneha et al. (2013). User profiles and personas in the design and
  development of consumer health technologies. *International Journal of Medical
  Informatics*, 82(11), e251-e268. <https://doi.org/10.1016/j.ijmedinf.2011.03.006>
- Mehl, Tunçalp, Ratanaprayul et al. (2021). WHO SMART guidelines: optimising
  country-level use of guideline recommendations in the digital age. *The Lancet Digital
  Health*, 3(4), e213-e216. <https://doi.org/10.1016/s2589-7500(21)00038-8>
- Principles for Digital Development: <https://digitalprinciples.org/> (refused our program; cite only if read)
- WHO SMART guidelines: <https://www.who.int/teams/digital-health-and-innovation/smart-guidelines>

## 21. `team`

- Hersh (2010). The Health Information Technology Workforce. *Applied Clinical
  Informatics*, 01(02), 197-212. <https://doi.org/10.4338/aci-2009-11-r-0011> Open:
  PMC3632279.
- Labrique, Wadhwani, Williams et al. (2018). Best practices in scaling digital health in
  low and middle income countries. *Globalization and Health*, 14(1), 103.
  <https://doi.org/10.1186/s12992-018-0424-z> Open: PMC6215624.
- NHS England or other open reports only if opened. Search for one open review on digital skills of health workers.

## 22. `learning`

- Friedman, Wong, Blumenthal (2010). Achieving a Nationwide Learning Health System.
  *Science Translational Medicine*, 2(57). <https://doi.org/10.1126/scitranslmed.3001456>
- Ivers, Jamtvedt, Flottorp et al. (2012). Audit and feedback: effects on professional
  practice and healthcare outcomes. *Cochrane Database of Systematic Reviews*, 2012(7).
  <https://doi.org/10.1002/14651858.cd000259.pub3> Open: PMC11338587.
- Foley, Vale (2022). A framework for understanding, designing, developing and evaluating
  learning health systems. *Learning Health Systems*, 7(1), e10315.
  <https://doi.org/10.1002/lrh2.10315> Open: PMC9835047.
- Hoxha, Hung, Irwin et al. (2020). Understanding the challenges associated with the use
  of data from routine health information systems in low- and middle-income countries: A
  systematic review. *Health Information Management Journal*, 51(3), 135-148.
  <https://doi.org/10.1177/1833358320928729>
- Dowding, Randell, Gardner et al. (2015). Dashboards for improving patient care: Review
  of the literature. *International Journal of Medical Informatics*, 84(2), 87-100.
  <https://doi.org/10.1016/j.ijmedinf.2014.10.001>

## 23. `models`

- Wong, Otles, Donnelly et al. (2021). External Validation of a Widely Implemented
  Proprietary Sepsis Prediction Model in Hospitalized Patients. *JAMA Internal Medicine*,
  181(8), 1065. <https://doi.org/10.1001/jamainternmed.2021.2626> Open: PMC8218233.
- Finlayson, Subbaswamy, Singh et al. (2021). The Clinician and Dataset Shift in
  Artificial Intelligence. *New England Journal of Medicine*, 385(3), 283-286.
  <https://doi.org/10.1056/nejmc2104626> Open: PMC8665481.
- Vasey, Nagendran, Campbell et al. (2022). Reporting guideline for the early stage
  clinical evaluation of decision support systems driven by artificial intelligence:
  DECIDE-AI. *BMJ*, 377, e070904. <https://doi.org/10.1136/bmj-2022-070904> Open:
  PMC9116198.
- Thirunavukarasu, Ting, Elangovan et al. (2023). Large language models in medicine.
  *Nature Medicine*, 29(8), 1930-1940. <https://doi.org/10.1038/s41591-023-02448-8>
- WHO (2024). *Ethics and governance of artificial intelligence for health: guidance on large multi-modal
  models*. <https://www.who.int/publications/i/item/9789240084759>
- Regulation (EU) 2024/1689 (the AI Act): <https://eur-lex.europa.eu/eli/reg/2024/1689/oj/eng> (Articles 6, 14, 26, 113)

## 24. `practice`

- Kaplan, Harris-Salamone (2009). Health IT Success and Failure: Recommendations from
  Literature and an AMIA Workshop. *Journal of the American Medical Informatics
  Association*, 16(3), 291-299. <https://doi.org/10.1197/jamia.m2997> Open: PMC2732244.
- Woods, Eden, Duncan et al. (2022). Which one? A suggested approach for evaluating
  digital health maturity models. *Frontiers in Digital Health*, 4, 1045685.
  <https://doi.org/10.3389/fdgth.2022.1045685> Open: PMC9731136.
- Kolukısa Tarhan, Garousi, Turetken et al. (2020). Maturity assessment and maturity
  models in health care: A multivocal literature review. *DIGITAL HEALTH*, 6,
  2055207620914772. <https://doi.org/10.1177/2055207620914772> Open: PMC7216018.
- WHO and others (2020). *Digital implementation investment guide (DIIG)*. <https://www.who.int/publications/i/item/9789240010567>
- Regulation (EU) 2025/327, Article 105, and implementing regulations (EU) 2026/2083, 2026/2098
  and 2026/2099: <https://eur-lex.europa.eu/eli/reg_impl/2026/2083/oj/eng> and so on. Read them.
- WHO (2025). *Global strategy on digital health 2020-2027*. <https://www.who.int/publications/i/item/9789240116870>
