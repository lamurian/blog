# References for the course on health informatics and interoperability

For whoever writes a chapter of `content/lectures/interoperability/`. The outline and the
data are in [lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from CrossRef, and the
open copies (PMC) from Europe PMC. We did **not** read the papers. Read the part that a
chapter cites, or cite the paper only for what its abstract says or for the idea it is known
for. The addresses of the specifications answered, except where a chapter below says so.

## Textbooks

We saw the lists of chapters, not the text, which is not open. They set the scope of the
course. Cite them as further reading only.

- **SC**: Shortliffe, E. H., & Cimino, J. J. (Eds.). (2021). *Biomedical Informatics:
  Computer Applications in Health Care and Biomedicine* (5th ed.). Springer.
  <https://doi.org/10.1007/978-3-030-58721-5>
- **BG**: Benson, T., & Grieve, G. (2021). *Principles of Health Interoperability: FHIR, HL7
  and SNOMED CT* (4th ed.). Springer. <https://doi.org/10.1007/978-3-030-56883-2>
- *The Book of OHDSI*. <https://ohdsi.github.io/TheBookOfOhdsi/> Free online.

## Licences of the codes

- **SNOMED CT.** Copyright SNOMED International. We quote 32 concepts, codes and terms
  unchanged. Use in a system needs a licence, free in member countries.
  <https://www.snomed.org/>
- **LOINC.** "This material contains content from LOINC (<https://loinc.org>). LOINC is
  copyright Regenstrief Institute, Inc. and the Logical Observation Identifiers Names and
  Codes (LOINC) Committee and is available at no cost under the license at
  <https://loinc.org/license>. LOINC is a registered United States trademark of Regenstrief
  Institute, Inc." Any page that shows LOINC codes gives this in a footnote, once.
- **ICD-10.** Copyright World Health Organization. We quote 14 categories.
- **UCUM.** Copyright Regenstrief Institute, Inc. We quote 11 units.
- **FHIR** is published under CC0. FHIR and HL7 are trademarks of Health Level Seven
  International.

## Where experts disagree

- **How many levels.** Three or four, and the names differ. We use the four of HIMSS and say
  that others count differently.
- **One store or many.** No design is best everywhere; the evidence is mostly from the United
  States.
- **Family history, ruled out, suspected.** In the code or in the structure: both are done.
  Agree and write it down.
- **Alerts.** Fewer or better: studies differ in what they count as overridden.

## 1. `information`

- Chapters: SC 1, 2.
- Friedman (2009). A "Fundamental Theorem" of Biomedical Informatics. *Journal of the
  American Medical Informatics Association*, 16(2), 169-170.
  <https://doi.org/10.1197/jamia.M3092> Open: PMC2649317. The person with the tool against
  the person alone.
- Kulikowski, Shortliffe, Currie et al. (2012). AMIA Board white paper: definition of
  biomedical informatics and specification of core competencies for graduate education in
  the discipline. *Journal of the American Medical Informatics Association*, 19(6), 931-938.
  <https://doi.org/10.1136/amiajnl-2012-001053> Open: PMC3534470. What the field is.
- Bichel-Findlay, Koch, Mantas et al. (2023). Recommendations of the International Medical
  Informatics Association (IMIA) on Education in Biomedical and Health Informatics: Second
  Revision. *International Journal of Medical Informatics*, 170, 104908.
  <https://doi.org/10.1016/j.ijmedinf.2022.104908> What is taught worldwide; abstract only.
- Read by the writer: Friedman 2009 and Kulikowski 2012 in full; the page on
  interoperability of the National Library of Medicine,
  <https://www.nlm.nih.gov/oet/ed/healthdatastandards/01-300.html>, for the definition of
  HIMSS; the file `heart-disease.names` of the dataset.
- Zins (2007). Conceptual approaches for defining data, information, and knowledge. *Journal
  of the American Society for Information Science and Technology*, 58(4), 479-493.
  <https://doi.org/10.1002/asi.20508> Abstract only: 130 definitions, 45 scholars.
- Frické (2009). The knowledge pyramid: a critique of the DIKW hierarchy. *Journal of
  Information Science*, 35(2), 131-142. <https://doi.org/10.1177/0165551508094050> Abstract
  only.

## 2. `records`

- Chapters: SC 14, 16.
- Bichel-Findlay, Koch, Mantas et al. (2023). Recommendations of the International Medical
  Informatics Association (IMIA) on Education in Biomedical and Health Informatics: Second
  Revision. *International Journal of Medical Informatics*, 170, 104908.
  <https://doi.org/10.1016/j.ijmedinf.2022.104908> Abstract only.
- Walonoski, Kramer, Nichols et al. (2017). Synthea: An approach, method, and software
  mechanism for generating synthetic patients and the synthetic electronic health care
  record. *Journal of the American Medical Informatics Association*, 25(3), 230-238.
  <https://doi.org/10.1093/jamia/ocx079> Open: PMC7651916. How invented records are made.
- ISO/TR 14639 and similar papers are not open: do not cite them.
- Tang, Ash, Bates et al. (2006). Personal Health Records: Definitions, Benefits, and
  Strategies for Overcoming Barriers to Adoption. *Journal of the American Medical
  Informatics Association*, 13(2), 121-126. <https://doi.org/10.1197/jamia.M2025> Open:
  PMC1447551. Read in full; uses EHR and EMR as one.
- Safran, Bloomrosen, Hammond et al. (2007). Toward a National Framework for the Secondary
  Use of Health Data. *Journal of the American Medical Informatics Association*, 14(1), 1-9.
  <https://doi.org/10.1197/jamia.M2273> Primary and secondary use; payment counted as
  secondary.
- Gliklich, Leavy, Dreyer (Eds.). (2020). *Registries for Evaluating Patient Outcomes: A
  User's Guide* (4th ed.). Agency for Healthcare Research and Quality.
  <https://doi.org/10.23970/AHRQEPCREGISTRIES4> Chapters 1 and 6.
- Garrett, Seidman (2011). EMR vs EHR: what is the difference? Office of the National
  Coordinator for Health Information Technology.
  <https://healthit.gov/blog/electronic-health-and-medical-records/emr-vs-ehr-difference/>
- Saleem, Russ, Justice et al. (2009). Exploring the persistence of paper with the
  electronic health record. *International Journal of Medical Informatics*, 78(9), 618-628.
  <https://doi.org/10.1016/j.ijmedinf.2009.04.001> Abstract only.
- The review of IMIA and the paper on Synthea were not used.

## 3. `levels`

- Chapters: BG 1, 2, 22; SC 7.
- Lehne, Sass, Essenwanger et al. (2019). Why digital medicine depends on interoperability.
  *npj Digital Medicine*, 2(1), 79. <https://doi.org/10.1038/s41746-019-0158-1> Open:
  PMC6702215. Why it matters, and the kinds of interoperability.
- Detrano, Janosi, Steinbrunn et al. (1989). International application of a new probability
  algorithm for the diagnosis of coronary artery disease. *The American Journal of
  Cardiology*, 64(5), 304-310. <https://doi.org/10.1016/0002-9149(89)90524-9> The hospitals
  behind the data.
- The four levels are those of HIMSS; its page is closed to programs. The National Library
  of Medicine tells them at <https://www.nlm.nih.gov/oet/ed/healthdatastandards/01-300.html>
- de Mello, Rigo, da Costa et al. (2022): see `context`. One passage used: HIMSS once listed
  three levels.
- What the makers of standards say of themselves: <https://www.dicomstandard.org/about>,
  <https://www.snomed.org/what-is-snomed-ct>,
  <https://www.regenstrief.org/real-world-solutions/loinc/>,
  <https://www.who.int/standards/classifications/classification-of-diseases>,
  <https://www.ihe.net/about_ihe/>, and for HL7
  <https://www.nlm.nih.gov/oet/ed/healthdatastandards/03-200.html>. Lehne 2019 was read in
  full, of Detrano 1989 the abstract.

## 4. `exchange`

- Chapters: BG 14; SC 15.
- Vest, Gamm (2010). Health information exchange: persistent challenges and new strategies.
  *Journal of the American Medical Informatics Association*, 17(3), 288-294.
  <https://doi.org/10.1136/jamia.2010.003673> Open: PMC2995716. Why exchanges struggle.
- Menachemi, Rahurkar, Harle et al. (2018). The benefits of health information exchange: an
  updated systematic review. *Journal of the American Medical Informatics Association*,
  25(9), 1259-1265. <https://doi.org/10.1093/jamia/ocy035> Open: PMC7646861. What reviews
  found; note the limits.
- Walker, Pan, Johnston et al. (2005). The Value Of Health Care Information Exchange And
  Interoperability. *Health Affairs*, 24(Suppl1), W5-10-W5-18.
  <https://doi.org/10.1377/hlthaff.w5.10> A projection, not a finding.
- OpenHIE architecture: <https://guides.ohie.org/arch-spec/>
- IHE document sharing: <https://profiles.ihe.net/ITI/TF/Volume1/ch-10.html>
- Read by the writer: Vest and Gamm 2010 and Menachemi 2018 in full; pages of the OpenHIE
  specification 5.2 (2024) and chapter 10 of IHE's volume 1, revision 20.2. Walker 2005 was
  not used.

## 5. `structure`

- Chapters: SC 2; BG 20, 21.
- Schadow, McDonald, Suico et al. (1999). Units of Measure in Clinical Information Systems.
  *Journal of the American Medical Informatics Association*, 6(2), 151-162.
  <https://doi.org/10.1136/jamia.1999.0060151> Open: PMC61354. Units as part of a value.
- JSON: RFC 8259, <https://www.rfc-editor.org/rfc/rfc8259>
- Dates on the internet: RFC 3339, <https://www.rfc-editor.org/rfc/rfc3339>
- Wickham (2014). Tidy Data. *Journal of Statistical Software*, 59(10).
  <https://doi.org/10.18637/jss.v059.i10> Open; relevant sections read. One fact in one
  place.
- XML 1.0, fifth edition (2008), <https://www.w3.org/TR/xml/>, and JSON Schema, draft
  2020-12, <https://json-schema.org/draft/2020-12/json-schema-core>. Parts read. ISO 8601
  itself is not free and was not read. Of Schadow 1999 only the abstract: the open copy
  refuses programs.

## 6. `messages`

- Chapters: BG 12, 13.
- Bidgood, Horii, Prior et al. (1997). Understanding and Using DICOM, the Data Interchange
  Standard for Biomedical Imaging. *Journal of the American Medical Informatics
  Association*, 4(3), 199-212. <https://doi.org/10.1136/jamia.1997.0040199> Open: PMC61235.
  DICOM, by its makers.
- HL7 v2.5.1, chapter 2 and 7: <https://www.hl7.eu/HL7v2x/v251/std251/ch02.html>,
  <https://www.hl7.eu/HL7v2x/v251/std251/ch07.html>
- Dolin, Alschuler, Boyer et al. (2006). HL7 Clinical Document Architecture, Release 2.
  *Journal of the American Medical Informatics Association*, 13(1), 30-39.
  <https://doi.org/10.1197/jamia.M1888> Read in full; message against document.
- Luu, Campbell, Cholan et al. (2024). Analysis of laboratory data transmission between two
  healthcare institutions using a widely used point-to-point health information exchange
  platform: a case report. *JAMIA Open*, 7(2), ooae032.
  <https://doi.org/10.1093/jamiaopen/ooae032> Read in full. Later than the date of the
  lecture, which says so.

## 7. `resources`

- Chapters: BG 5, 7, 8.
- Ayaz, Pasha, Alzahrani et al. (2021). The Fast Health Interoperability Resources (FHIR)
  Standard: Systematic Literature Review of Implementations, Applications, Challenges and
  Opportunities. *JMIR Medical Informatics*, 9(7), e21929. <https://doi.org/10.2196/21929>
  Open: PMC8367140. Review of FHIR.
- Vorisek, Lehne, Klopfenstein et al. (2022). Fast Healthcare Interoperability Resources
  (FHIR) for Interoperability in Health Research: Systematic Review. *JMIR Medical
  Informatics*, 10(7), e35724. <https://doi.org/10.2196/35724> Open: PMC9346559. FHIR in
  research.
- Walonoski, Kramer, Nichols et al. (2017). Synthea: An approach, method, and software
  mechanism for generating synthetic patients and the synthetic electronic health care
  record. *Journal of the American Medical Informatics Association*, 25(3), 230-238.
  <https://doi.org/10.1093/jamia/ocx079> Open: PMC7651916. Synthea.
- FHIR R4: <https://hl7.org/fhir/R4/>, its history (R5 in March 2023):
  <https://hl7.org/fhir/history.html>
- Read by the writer: the FHIR R4 pages on Observation, Patient, Encounter, Condition,
  Bundle, references and vital signs; the R5 page on Encounter; Ayaz 2021 in full; the
  abstract and discussion of Walonoski (online 2017, printed 2018).

## 8. `requests`

- Chapters: BG 6, 10.
- Mandel, Kreda, Mandl et al. (2016). SMART on FHIR: a standards-based, interoperable apps
  platform for electronic health records. *Journal of the American Medical Informatics
  Association*, 23(5), 899-908. <https://doi.org/10.1093/jamia/ocv189> Open: PMC4997036.
  Apps that plug in.
- FHIR R4, RESTful API: <https://hl7.org/fhir/R4/http.html>, search:
  <https://hl7.org/fhir/R4/search.html>
- Bulk data: <https://hl7.org/fhir/uv/bulkdata/>
- Bulk Data Access 2.0.0 (2021), the version current at the date of the chapter:
  <https://hl7.org/fhir/uv/bulkdata/STU2/export.html>
- Fielding, Nottingham, Reschke (2022). *HTTP Semantics*, RFC 9110, section 9.2.2.
  <https://doi.org/10.17487/RFC9110> What may be repeated without harm. Also read: the FHIR
  R4 pages on the RESTful API, search, vital signs and `$lastn`; Mandel 2016.

## 9. `profiles`

- Chapters: BG 9.
- Kay Stephen, Cangioli Giorgio, Nusbaum Michael (2020). The International Patient Summary
  Standard and the Extensibility Requirement. *Studies in Health Technology and
  Informatics*. <https://doi.org/10.3233/shti200615> The patient summary.
- Heryawan, Mori, Yamamoto et al. (2025). Fast Healthcare Interoperability Resources
  (FHIR)–Based Interoperability Design in Indonesia: Content Analysis of Developer Hub’s
  Social Networking Service. *JMIR Formative Research*, 9, e51270-e51270.
  <https://doi.org/10.2196/51270> Open: PMC12036547. What troubled developers in Indonesia.
- Profiling: <https://hl7.org/fhir/R4/profiling.html>, binding strength:
  <https://hl7.org/fhir/R4/terminologies.html>
- International Patient Summary: <https://hl7.org/fhir/uv/ips/STU1.1/design.html>
- SATUSEHAT: <https://satusehat.kemkes.go.id/platform/docs/id/fhir/resources/patient/>
- Read by the writer: the FHIR R4 pages on conformance rules, profiling, terminologies, data
  absent reasons and vital signs; the International Patient Summary 1.1.0 and 2.0.1;
  Heryawan 2025 in full; the abstract of Kay 2020; SATUSEHAT's page on patients as it was in
  December 2026.

## 10. `classification`

- Chapters: BG 15.
- O'Malley, Cook, Price et al. (2005). Measuring Diagnoses: ICD Code Accuracy. *Health
  Services Research*, 40(5p2), 1620-1639. <https://doi.org/10.1111/j.1475-6773.2005.00444.x>
  Open: PMC1361216. Where coding goes wrong.
- Harrison, Weber, Jakob et al. (2021). ICD-11: an international classification of diseases
  for the twenty-first century. *BMC Medical Informatics and Decision Making*, 21(S6), 206.
  <https://doi.org/10.1186/s12911-021-01534-6> Open: PMC8577172. ICD-11.
- Chute (2000). Clinical Classification and Terminology: Some History and Current
  Observations. *Journal of the American Medical Informatics Association*, 7(3), 298-303.
  <https://doi.org/10.1136/jamia.2000.0070298> Open: PMC61433. A short history.
- ICD-10, version of 2019: <https://icd.who.int/browse10/2019/en>
- The cause groups of the US file:
  <https://data.cdc.gov/NCHS/Weekly-Counts-of-Deaths-by-State-and-Select-Causes/3yf8-kanr>
- Anderson, Rosenberg (2003). Disease classification: measuring the effect of the Tenth
  Revision of the International Classification of Diseases on cause-of-death data in the
  United States. *Statistics in Medicine*, 22(9), 1551-1570.
  <https://doi.org/10.1002/sim.1511> Abstract only: jumps when ICD-9 became ICD-10.
- ICD-10, volume 2 (2019), sections 2.3, 2.4, 4.1 and 4.5:
  <https://icd.who.int/browse10/Content/statichtml/ICD10Volume2_en_2019.pdf> The drawers
  called other, the underlying cause, the main condition. O'Malley 2005, Chute 2000 and
  Harrison 2021 were read in full.

## 11. `terminology`

- Chapters: BG 3, 16.
- Cimino (1998). Desiderata for Controlled Medical Vocabularies in the Twenty-First Century.
  *Methods of Information in Medicine*, 37(04/05), 394-403.
  <https://doi.org/10.1055/s-0038-1634558> Open: PMC3415631. The rules; open.
- Rector (1999). Clinical Terminology: Why Is it so Hard?. *Methods of Information in
  Medicine*, 38(04/05), 239-252. <https://doi.org/10.1055/s-0038-1634418> Abstract only.
- Vuokko, Vakkuri, Palojoki (2023). Systematized Nomenclature of Medicine–Clinical
  Terminology (SNOMED CT) Clinical Use Cases in the Context of Electronic Health Record
  Systems: Systematic Literature Review. *JMIR Medical Informatics*, 11, e43750.
  <https://doi.org/10.2196/43750> Open: PMC9941898. What it is used for.
- Bodenreider, Cornet, Vreeman (2018). Recent Developments in Clinical Terminologies —
  SNOMED CT, LOINC, and RxNorm. *Yearbook of Medical Informatics*, 27(01), 129-139.
  <https://doi.org/10.1055/s-0038-1667077> Open: PMC6115234. Three terminologies.
- SNOMED CT starter guide: <https://docs.snomed.org/>
- Read by the writer: Cimino 1998 and Vuokko 2023 in full; the abstract of Rector 1999; of
  SNOMED International the starter guide, the glossary and the quick reference of the
  Expression Constraint Language 2.3, <https://docs.snomed.org/>. For coronary artery
  disease in ICD-10 (I25.1, an ischaemic heart disease there):
  <https://icd.who.int/browse10/2019/en>

## 12. `laboratory`

- Chapters: BG 17.
- McDonald, Huff, Suico et al. (2003). LOINC, a Universal Standard for Identifying
  Laboratory Observations: A 5-Year Update. *Clinical Chemistry*, 49(4), 624-633.
  <https://doi.org/10.1373/49.4.624> LOINC; abstract only unless you find it open.
- Schadow, McDonald, Suico et al. (1999). Units of Measure in Clinical Information Systems.
  *Journal of the American Medical Informatics Association*, 6(2), 151-162.
  <https://doi.org/10.1136/jamia.1999.0060151> Open: PMC61354. UCUM.
- Bodenreider, Cornet, Vreeman (2018). Recent Developments in Clinical Terminologies —
  SNOMED CT, LOINC, and RxNorm. *Yearbook of Medical Informatics*, 27(01), 129-139.
  <https://doi.org/10.1055/s-0038-1667077> Open: PMC6115234.
- UCUM: <https://ucum.org/ucum>
- Miller, Myers, Lou Gantzer et al. (2011). Roadmap for harmonization of clinical laboratory
  measurement procedures. *Clinical Chemistry*.
  <https://doi.org/10.1373/clinchem.2011.164012> Abstract: methods that are not harmonised
  give different numbers.
- Stram, Seheult, Sinard et al. (2020). A survey of LOINC code selection practices.
  *Archives of Pathology & Laboratory Medicine*. <https://doi.org/10.5858/arpa.2019-0276-OA>
  Abstract: 54 of 275 codes were wrong.
- NGSP, the equation between the two units of HbA1c: <https://ngsp.org/ifcc.asp> Also read:
  Schadow 1999 and Bodenreider 2018 in full, McDonald 2003 as abstract.

## 13. `mapping`

- Chapters: BG 18.
- Andrews, Richesson, Krischer (2007). Variation of SNOMED CT Coding of Clinical Research
  Concepts among Coding Experts. *Journal of the American Medical Informatics Association*,
  14(4), 497-506. <https://doi.org/10.1197/jamia.M2372> Open: PMC2244907. Coders disagree.
- Bodenreider, Cornet, Vreeman (2018). Recent Developments in Clinical Terminologies —
  SNOMED CT, LOINC, and RxNorm. *Yearbook of Medical Informatics*, 27(01), 129-139.
  <https://doi.org/10.1055/s-0038-1667077> Open: PMC6115234.
- ConceptMap in FHIR R4: <https://hl7.org/fhir/R4/conceptmap.html>; R5 renamed the
  relations.
- National Library of Medicine. *SNOMED CT to ICD-10-CM Map*:
  <https://www.nlm.nih.gov/research/umls/mapping_projects/snomedct_to_icd10cm.html> Two
  people map apart, a third settles. Also read: Andrews 2007, and the FHIR pages on
  ConceptMap and ValueSet (R4) and on map relationships (R5).

## 14. `context`

- Chapters: BG 20.
- Garde, Hovenga, Buck et al. (2007). Expressing clinical data sets with openEHR archetypes:
  A solid basis for ubiquitous computing. *International Journal of Medical Informatics*,
  76, S334-S341. <https://doi.org/10.1016/j.ijmedinf.2007.02.004> Abstract only.
- de Mello, Rigo, da Costa et al. (2022). Semantic interoperability in health records
  standards: a systematic literature review. *Health and Technology*, 12(2), 255-272.
  <https://doi.org/10.1007/s12553-022-00639-w> Open: PMC8791650. Review.
- Palojoki, Lehtonen, Vuokko (2024). Semantic Interoperability of Electronic Health Records:
  Systematic Review of Alternative Approaches for Enhancing Patient Information
  Availability. *JMIR Medical Informatics*, 12, e53535-e53535.
  <https://doi.org/10.2196/53535> Open: PMC11066539. Review.
- Shivade, Raghavan, Fosler-Lussier et al. (2014). A review of approaches to identifying
  patient phenotype cohorts using electronic health records. *Journal of the American
  Medical Informatics Association*, 21(2), 221-230.
  <https://doi.org/10.1136/amiajnl-2013-001935> Open: PMC3932460. Finding patients by code
  and text.
- openEHR architecture:
  <https://specifications.openehr.org/releases/BASE/latest/architecture_overview.html>
- FamilyMemberHistory: <https://hl7.org/fhir/R4/familymemberhistory.html>
- openEHR *Architecture Overview*, BASE 1.2.0:
  <https://specifications.openehr.org/releases/BASE/latest/architecture_overview.html>, and
  the blood pressure archetype v2, revision 2.0.17 (CC BY-SA 4.0):
  <https://ckm.openehr.org/>
- FHIR R4 on Condition, <https://hl7.org/fhir/R4/condition.html>, and on the health of
  relatives, <https://hl7.org/fhir/R4/familymemberhistory.html>. Read: Shivade 2014 and
  parts of Palojoki 2024; of Garde 2007 the abstract. De Mello 2022 is not used here.

## 15. `identity`

- Chapters: SC 15.
- Fellegi, Sunter (1969). A Theory for Record Linkage. *Journal of the American Statistical
  Association*, 64(328), 1183-1210. <https://doi.org/10.1080/01621459.1969.10501049> The
  idea; not open.
- Jaro (1995). Probabilistic linkage of large public health data files. *Statistics in
  Medicine*, 14(5-7), 491-498. <https://doi.org/10.1002/sim.4780140510> Abstract only.
- Gilbert, Lafferty, Hagger-Johnson et al. (2017). GUILD: GUidance for Information about
  Linking Data sets. *Journal of Public Health*, 40(1), 191-198.
  <https://doi.org/10.1093/pubmed/fdx037> Open: PMC5896589. What to report.
- Harron, Dibben, Boyd et al. (2017). Challenges in administrative data linkage for
  research. *Big Data & Society*, 4(2), 205395171774567.
  <https://doi.org/10.1177/2053951717745678> Open: PMC6187070. Who is missed.
- FHIR R4, Patient and the operation `$match`:
  <https://hl7.org/fhir/R4/patient-operation-match.html> Read: Harron 2017 and Gilbert 2017
  in full; of Fellegi and Sunter 1969 and of Jaro 1995 only the abstracts.

## 16. `quality`

- Chapters: SC 27.
- Weiskopf, Weng (2013). Methods and dimensions of electronic health record data quality
  assessment: enabling reuse for clinical research. *Journal of the American Medical
  Informatics Association*, 20(1), 144-151. <https://doi.org/10.1136/amiajnl-2011-000681>
  Open: PMC3555312. Five dimensions.
- Kahn, Callahan, Barnard et al. (2016). A Harmonized Data Quality Assessment Terminology
  and Framework for the Secondary Use of Electronic Health Record Data. *eGEMs (Generating
  Evidence & Methods to improve patient outcomes)*, 4(1), 18.
  <https://doi.org/10.13063/2327-9214.1244> Open: PMC5051581. The three words we use.
- Weiskopf, Bakken, Hripcsak et al. (2017). A Data Quality Assessment Guideline for
  Electronic Health Record Data Reuse. *eGEMs (Generating Evidence & Methods to improve
  patient outcomes)*, 5(1), 14. <https://doi.org/10.5334/egems.218> Open: PMC5983018.
  Fitness for a use.
- Provenance: <https://hl7.org/fhir/R4/provenance.html>
- Weiskopf, Bakken, Hripcsak, Weng (2017). A data quality assessment guideline for
  electronic health record data reuse. *eGEMs*, 5(1), 14.
  <https://doi.org/10.5334/egems.218> Complete for a task, no pass mark, and reviewers who
  disagreed.
- Tanaka, Monahan, Seals (2001). Age-predicted maximal heart rate revisited. *JACC*, 37(1),
  153-156. <https://doi.org/10.1016/S0735-1097(00)01054-8> Abstract: 208 less 0.7 times the
  age. Read in full: Kahn 2016, and the parts used of Weiskopf 2013.

## 17. `common-model`

- Chapters: SC 27.
- Hripcsak George, Duke Jon D., Shah Nigam H. et al. (2015). Observational Health Data
  Sciences and Informatics (OHDSI): Opportunities for Observational Researchers. *Studies in
  Health Technology and Informatics*. <https://doi.org/10.3233/978-1-61499-564-7-574> Open:
  PMC4815923. OHDSI.
- Overhage, Ryan, Reich et al. (2012). Validation of a common data model for active safety
  surveillance research. *Journal of the American Medical Informatics Association*, 19(1),
  54-60. <https://doi.org/10.1136/amiajnl-2011-000376> Open: PMC3240764. Does the model
  change the answer?.
- Detrano, Janosi, Steinbrunn et al. (1989). International application of a new probability
  algorithm for the diagnosis of coronary artery disease. *The American Journal of
  Cardiology*, 64(5), 304-310. <https://doi.org/10.1016/0002-9149(89)90524-9> The hospitals.
- The Book of OHDSI: <https://ohdsi.github.io/TheBookOfOhdsi/>
- OMOP CDM 5.4: <https://ohdsi.github.io/CommonDataModel/cdm54.html>
- Madigan, Ryan, Schuemie et al. (2013). Evaluating the impact of database heterogeneity on
  observational study results. *American Journal of Epidemiology*.
  <https://doi.org/10.1093/aje/kwt010> Abstract: one model, ten databases, answers that
  differ. Read: Hripcsak 2015 in full, passages of Overhage 2012, the pages of OMOP 5.4.

## 18. `aggregate`

- Chapters: SC 18.
- Sahay, Sahay, Mukherjee (2020). Sustainability Qualifiers of Health Management Information
  Systems Implementation: Case Study of DHIS2 in India. *IFIP Advances in Information and
  Communication Technology*, 194-206. <https://doi.org/10.1007/978-3-030-64697-4_15>
  Abstract only.
- Sahay, Rashidian, Doctor (2019). Challenges and opportunities of using DHIS2 to strengthen
  health information systems in the Eastern Mediterranean Region: A regional approach. *THE
  ELECTRONIC JOURNAL OF INFORMATION SYSTEMS IN DEVELOPING COUNTRIES*, 86(1), e12108.
  <https://doi.org/10.1002/isd2.12108> Abstract only.
- DHIS2: <https://docs.dhis2.org/>
- Kern, Malhotra, Barrón et al. (2013). Accuracy of electronically reported "meaningful use"
  clinical quality measures. *Annals of Internal Medicine*, 158(2), 77-83.
  <https://doi.org/10.7326/0003-4819-158-2-201301150-00001> Abstract: 27% by computer, 48%
  by people reading.
- Locker, Mason (2005). Analysis of the distribution of time that patients spend in
  emergency departments. *BMJ*, 330(7501), 1188-1189.
  <https://doi.org/10.1136/bmj.38440.588449.AE> Read in full: times that crowd before a
  target.
- Sahay, Rashidian, Doctor (2019). Challenges and opportunities of using DHIS2 in the
  Eastern Mediterranean Region. *EJISDC*, 86(1), e12108.
  <https://doi.org/10.1002/isd2.12108> Abstract; also the abstract of Sahay 2020.
- DHIS2 2.40, on data dimensions:
  <https://docs.dhis2.org/en/use/user-guides/dhis-core-version-240/understanding-the-data-model/about-data-dimensions.html>

## 19. `metadata`

- Wilkinson, Dumontier, Aalbersberg et al. (2016). The FAIR Guiding Principles for
  scientific data management and stewardship. *Scientific Data*, 3(1), 160018.
  <https://doi.org/10.1038/sdata.2016.18> Open: PMC4792175. The principles; read Box 2.
- GO FAIR, the principles one by one: <https://www.go-fair.org/fair-principles/>
- Wilson, Bryan, Cranston et al. (2017). Good enough practices in scientific computing.
  *PLOS Computational Biology*, 13(6), e1005510.
  <https://doi.org/10.1371/journal.pcbi.1005510> The habits for Monday.
- Vines, Albert, Andrew et al. (2014). The availability of research data declines rapidly
  with article age. *Current Biology*, 24(1), 94-97.
  <https://doi.org/10.1016/j.cub.2013.11.014> Abstract: 516 articles, odds down 17% a year.
- Krans, Ammar, Nymark et al. (2022). FAIR assessment tools: evaluating use and performance.
  *NanoImpact*, 27, 100402. <https://doi.org/10.1016/j.impact.2022.100402> Abstract: ten
  tools, varying results.
- Gebru, Morgenstern, Vecchione et al. (2021). Datasheets for datasets. *Communications of
  the ACM*, 64(12), 86-92. <https://doi.org/10.1145/3458723>; RFC 6151 on MD5:
  <https://www.rfc-editor.org/rfc/rfc6151>; <https://schema.org> 22.0

## 20. `privacy`

- Chapters: SC 12.
- Sweeney (2002). k-ANONYMITY: A MODEL FOR PROTECTING PRIVACY. *International Journal of
  Uncertainty, Fuzziness and Knowledge-Based Systems*, 10(05), 557-570.
  <https://doi.org/10.1142/S0218488502001648> K-anonymity; a free copy is below.
- Narayanan, Shmatikov (2008). Robust De-anonymization of Large Sparse Datasets. *2008 IEEE
  Symposium on Security and Privacy (sp 2008)*, 111-125.
  <https://doi.org/10.1109/SP.2008.33> Film ratings; a preprint is below.
- Rocher, Hendrickx, de Montjoye (2019). Estimating the success of re-identifications in
  incomplete datasets using generative models. *Nature Communications*, 10(1), 3069.
  <https://doi.org/10.1038/s41467-019-10933-3> Open: PMC6650473. How sure a match is.
- Sweeney 2002 can be read at <https://dataprivacylab.org/dataprivacy/projects/kanonymity/>,
  and Narayanan and Shmatikov as a preprint, <https://arxiv.org/abs/cs/0610105>. Both, and
  Rocher 2019, were read in full. Rocher's abstract says Americans where its text says
  Massachusetts.
- Machanavajjhala, Kifer, Gehrke, Venkitasubramaniam (2007). l-diversity: privacy beyond
  k-anonymity. *ACM TKDD*. <https://doi.org/10.1145/1217299.1217302>; Dwork, McSherry,
  Nissim, Smith (2017). Calibrating noise to sensitivity in private data analysis. *Journal
  of Privacy and Confidentiality*. <https://doi.org/10.29012/jpc.v7i3.405> Abstracts.

## 21. `access`

- Chapters: BG 11, 19.
- Mandel, Kreda, Mandl et al. (2016). SMART on FHIR: a standards-based, interoperable apps
  platform for electronic health records. *Journal of the American Medical Informatics
  Association*, 23(5), 899-908. <https://doi.org/10.1093/jamia/ocv189> Open: PMC4997036.
  SMART.
- SMART App Launch: <https://hl7.org/fhir/smart-app-launch/>
- OAuth 2.0: RFC 6749, <https://www.rfc-editor.org/rfc/rfc6749>
- AuditEvent: <https://hl7.org/fhir/R4/auditevent.html>, Consent:
  <https://hl7.org/fhir/R4/consent.html>
- NIST (2004). *Standards for Security Categorization of Federal Information and Information
  Systems*, FIPS 199. <https://doi.org/10.6028/NIST.FIPS.199> Confidentiality, integrity,
  availability.
- Røstad, Edsberg (2006). A study of access control requirements for healthcare systems
  based on audit trails from access logs. *ACSAC'06*, 175-186.
  <https://doi.org/10.1109/ACSAC.2006.8> Abstract: exceptions too frequent, reasons that say
  little.
- OAuth 2.0, RFC 6749: <https://doi.org/10.17487/RFC6749>; SMART App Launch 2.2.0 (30 April
  2024): <https://hl7.org/fhir/smart-app-launch/STU2.2/>; FHIR R4 on Consent and AuditEvent.

## 22. `decision-support`

- Chapters: SC 24.
- Kawamoto, Houlihan, Balas et al. (2005). Improving clinical practice using clinical
  decision support systems: a systematic review of trials to identify features critical to
  success. *BMJ*, 330(7494), 765. <https://doi.org/10.1136/bmj.38398.500764.8F> Open:
  PMC555881. What made systems work.
- van der Sijs, Aarts, Vulto et al. (2006). Overriding of Drug Safety Alerts in Computerized
  Physician Order Entry. *Journal of the American Medical Informatics Association*, 13(2),
  138-147. <https://doi.org/10.1197/jamia.M1809> Open: PMC1447540. Overridden alerts.
- Ancker et al. (2017). Effects of workload, work complexity, and repeated alerts on alert
  fatigue in a clinical decision support system. *BMC Medical Informatics and Decision
  Making*, 17(1), 36. <https://doi.org/10.1186/s12911-017-0430-8> Open: PMC5387195. Repeated
  alerts.
- Bates, Kuperman, Wang et al. (2003). Ten Commandments for Effective Clinical Decision
  Support: Making the Practice of Evidence-based Medicine a Reality. *Journal of the
  American Medical Informatics Association*, 10(6), 523-530.
  <https://doi.org/10.1197/jamia.M1370> Open: PMC264429. Ten commandments.
- Osheroff, Teich, Middleton et al. (2007). A Roadmap for National Action on Clinical
  Decision Support. *Journal of the American Medical Informatics Association*, 14(2),
  141-145. <https://doi.org/10.1197/jamia.M2334> Open: PMC2213467. The road map.
- CDS Hooks: <https://cds-hooks.hl7.org/>
- CQL: <https://cql.hl7.org/>
- Blecker, Pandya, Stork et al. (2019). Interruptive versus noninterruptive clinical
  decision support: usability study. *JMIR Human Factors*, 6(2), e12469.
  <https://doi.org/10.2196/12469> The five rights (after a guidebook by Osheroff; the road
  map of 2007 does not have them) and a small study of 12 prescribers.
- CQL 1.5, reference: <https://cql.hl7.org/2020May/09-b-cqlreference.html> (ballot text);
  CDS Hooks 2.0: <https://cds-hooks.hl7.org/2.0/> Read in full: van der Sijs 2006, Ancker
  2017, Kawamoto 2005, Bates 2003.

## 23. `adoption`

- Chapters: SC 5, 13.
- Sittig, Singh (2010). A new sociotechnical model for studying health information
  technology in complex adaptive healthcare systems. *Quality and Safety in Health Care*,
  19(Suppl 3), i68-i74. <https://doi.org/10.1136/qshc.2010.042085> Open: PMC3120130. Eight
  dimensions.
- Harrison, Koppel, Bar-Lev (2007). Unintended Consequences of Information Technologies in
  Health Care--An Interactive Sociotechnical Analysis. *Journal of the American Medical
  Informatics Association*, 14(5), 542-549. <https://doi.org/10.1197/jamia.M2384> Open:
  PMC1975796. Unintended consequences.
- Koppel et al. (2005). Role of Computerized Physician Order Entry Systems in Facilitating
  Medication Errors. *JAMA*, 293(10), 1197. <https://doi.org/10.1001/jama.293.10.1197>
  Abstract only.
- Greenhalgh, Wherton, Papoutsi et al. (2017). Beyond Adoption: A New Framework for
  Theorizing and Evaluating Nonadoption, Abandonment, and Challenges to the Scale-Up,
  Spread, and Sustainability of Health and Care Technologies. *Journal of Medical Internet
  Research*, 19(11), e367. <https://doi.org/10.2196/jmir.8775> Open: PMC5688245. NASSS.
- Koppel, Wetterneck, Telles, Karsh (2008). Workarounds to barcode medication administration
  systems. *JAMIA*. <https://doi.org/10.1197/jamia.M2616> 15 workarounds, 31 kinds of cause,
  nothing malicious.
- Poissant, Pereira, Tamblyn, Kawasumi (2005). The impact of electronic health records on
  time efficiency of physicians and nurses. *JAMIA*. <https://doi.org/10.1197/jamia.M1700>
  Abstract: less time for nurses, more for doctors. Read in full: Sittig 2010, Harrison
  2007, Greenhalgh 2017; of Koppel 2005 the abstract.

## 24. `practice`

- Chapters: BG 4; SC 29.
- Friedman, Wong, Blumenthal (2010). Achieving a Nationwide Learning Health System. *Science
  Translational Medicine*, 2(57). <https://doi.org/10.1126/scitranslmed.3001456> Abstract
  only.
- Heryawan, Mori, Yamamoto et al. (2025). Fast Healthcare Interoperability Resources
  (FHIR)–Based Interoperability Design in Indonesia: Content Analysis of Developer Hub’s
  Social Networking Service. *JMIR Formative Research*, 9, e51270-e51270.
  <https://doi.org/10.2196/51270> Open: PMC12036547. Developers in Indonesia.
- Lehne, Sass, Essenwanger et al. (2019). Why digital medicine depends on interoperability.
  *npj Digital Medicine*, 2(1), 79. <https://doi.org/10.1038/s41746-019-0158-1> Open:
  PMC6702215.
- The circular HK.02.02/D/7093/2023, read in full:
  <https://keslan.kemkes.go.id/unduhan/fileunduhan_1683252264_905012.pdf>
- Read by the writer: the circular HK.02.02/D/7093/2023 in full, Heryawan 2025 in full, the
  abstract of Friedman 2010, the FHIR R4 page on vital signs. The two textbooks are given as
  further reading only.
