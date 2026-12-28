---
title: Six Roads to One Record
description: >-
  Six countries with shared health records are asked the same six questions, and
  a gap is written down as a gap. A time line and three short tables show where
  records lie, who may say no, what patients see and what went wrong.
date: 2024-04-27T00:00:00.000Z
weight: 170
tags:
  - digital-health
  - implementation
  - r
params:
  kind: lecture
---


The engineer unrolls a map of the world on the table and pushes in six pins:
Estonia, Finland, England, Australia, India and Indonesia.

Our province, which is invented, has just learnt that what worked in five places
may stall on the way to [120](/lectures/digital-health/scale/). These six
countries are real.

"Good," says the director. "Which one do we copy?"

## Copying the winner

Find the best and copy it. Best at what?

One number lets us compare two of the six. In 2022 Eurostat, the statistics office
of the European Union, asked people aged 16 to 74 whether they had looked at
their health record online in the past three months. In Finland
79% had, in Estonia
64%.[^1]

The other four are not in these figures for 2022. For 2020 there is
9% for the whole United Kingdom, which covers more than
England. And looking says nothing about whether a record is right.

So we try something slower, and put the same six questions to each country.

1.  Who began?
2.  Where do the records lie?
3.  How is a person known?
4.  May one say no?
5.  What do patients see?
6.  What went wrong?

An answer goes in only if we read it in a source that we opened, with its date.
Where we found nothing, we write "we did not find it". The chapter is dated April
2024, and <a href="#fig-timeline" class="quarto-xref">Figure 1</a> shows the main dates up to then.

<figure id="fig-timeline">
<img src="figures/fig-timeline-1.svg" alt="A time line from 2002 to 2024 with one row for each country. Finland and England start in 2002, Estonia in 2008, Australia in 2012, India in 2020 and Indonesia in 2023. Later events are Estonia's audit in 2014, the end of England's programme in 2011, Australia's opt-out in 2019, and changes in Finland and England in 2023 and 2024." loading="lazy">
<figcaption>Figure 1: When things happened in the six countries, from the sources of this chapter. A dot is a start, a triangle a later change or finding.</figcaption>
</figure>
{{% lectures/code %}}

``` r
online <- read.csv("../files/online.csv")
looked <- subset(online, group == "everybody" &
                   code %in% c("FI", "EE", "UK"),
                 c(country, year, record))
looked
```

               country year record
    137        Estonia 2020  38.52
    145        Estonia 2022  63.88
    201        Finland 2020  61.21
    209        Finland 2022  78.68
    543 United Kingdom 2020   9.11

``` r
dates <- read.csv(text = "
country,year,what,kind,side
Estonia,2008.9,launch,start,0.5
Estonia,2014.1,audit,turn,0.5
Finland,2002.3,decided,start,0.5
Finland,2010.4,first use,start,0.5
Finland,2024.0,new refusals,turn,0.8
England,2002.5,began,start,0.5
England,2011.5,ended,turn,0.5
England,2023.8,online access,turn,0.8
Australia,2012.5,opt-in,start,0.5
Australia,2019.1,opt-out,turn,0.5
India,2020.6,pilot,start,0.9
India,2021.7,national,start,0.1
Indonesia,2023.35,circular,start,0.7")
```

``` r
library(ggplot2)
dates$country <- factor(dates$country, rev(unique(dates$country)))
ggplot(dates, aes(year, country)) +
  geom_point(aes(colour = kind, shape = kind), size = 3.5) +
  geom_text(aes(label = what, hjust = side), nudge_y = 0.38) +
  scale_colour_manual(values = c(start = "#0f7981",
                                 turn = "#8a4b00"), guide = "none") +
  scale_shape_manual(values = c(start = 16, turn = 17),
                     guide = "none") +
  scale_x_continuous(breaks = c(2004, 2009, 2014, 2019, 2024),
                     limits = c(2000.5, 2025)) +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## Estonia: one record, and a road to it

Estonia keeps one central health record for the whole country, fed by its care
providers. It was launched in December 2008. Data travel over X-Road, known in
Estonia as X-tee, a layer for exchange between organisations.[^2] It is a
[road rather than a store](/lectures/digital-health/architecture/).[^3] A
person is known by a personal identification code, and signs in with an
electronic identity card or its mobile forms.

A patient may forbid care providers to see their data in the central record, and
must be obeyed at once.[^4] In the patient portal, people see visits,
prescriptions and which providers have looked, and can name somebody to act for
them.

Who began, and what went wrong? In February 2014 the National Audit Office wrote
that the Ministry of Social Affairs, in charge of e-health, had mostly looked on,
and that much of the data was not being sent.[^5]

{{% lectures/walkthrough id="1" %}}
Of 100 specialist providers, how many sent more than a quarter?
<!--slot-->

1.  Of 100 providers of specialist care, from hospitals to dentists,
    92 sent no data to the record in 2012.

    100 - 92 = 8 sent something

2.  Half of those sent only a quarter of what was required.

    8 / 2 = 4

3.  The rest are all who can have done better.

    8 - 4 = 4

{{% lectures/result %}}

At most 4 in 100 sent more than a quarter of the data, although
the law had required all of it since 2008.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# National Audit Office of Estonia, 5 February 2014
providers <- 100
sent_nothing <- 92       # no data at all in 2012
sent_something <- providers - sent_nothing
a_quarter <- sent_something / 2  # half of those sent a quarter
more <- sent_something - a_quarter
c(sent_something, a_quarter, more)
```

    [1] 8 4 4

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This counts providers, so a large hospital weighs as much as one dentist. The
same audit found 15 million euros spent where 2.8 million had been planned, and
only the electronic prescription launched in full.

The code has its own trap. Until December 2020, knowing somebody's identification
code was enough to reach their prescriptions through an online pharmacy. The data
protection authority stopped it, and relatives were back in September 2021, now
named by the patient. A code says who is meant, and does not show who is typing.

## Finland: decided in 2002, working from 2010

In 2002 Finland's government resolved to have a national electronic patient
record. Laws followed in 2007. The services, called Kanta, are steered by the
Ministry of Social Affairs and Health, and kept by Kela, the social insurance
institution. Electronic prescriptions began in May 2010 and the national
archive of patient records in November 2013.[^6] Public providers must file
their records there. A person is known by a personal identity code, in use since
the early 1960s.[^7]

May one say no? To sharing, yes. In April 2024 Kanta's guidance said that data
pass between providers with the patient's consent, with exceptions, and that the
patient may refuse. Since January 2024 refusals can cover all patient data, once
a provider's system has been changed to obey them.[^8]

Patients see prescriptions and records in the portal, My Kanta, and can record
consent there. In 2018, 49% of adults signed in.[^9]

What went wrong? The National Audit Office reported in 2011 that the development
programme of 2000 to 2009 lacked leadership, was driven by technology, ran late
and had unrealistic timetables. The law of 2007 had wanted everything working by
April 2011. The two main services took until late 2015 to be adopted.[^10]

## England: the programme ended, parts lived on

England's National Programme for Information Technology in the National Health
Service (NHS) began in 2002, a £12.4 billion plan for a centrally mandated
electronic record. It was discontinued in 2011. A review led by Robert Wachter in
2016 called it too centralised, poor at engaging hospitals, and in too great a
hurry.[^11] In the first hospitals, the new systems arrived late and did
less than planned.[^12] More on
[top-down programmes](/lectures/digital-health/governance/).

Parts lived on, among them a patient number, the NHS number, and electronic
prescribing. Family doctors had their own computer records. From these comes a **summary care
record**, a short extract stored nationally.[^13] Everybody registered
with a family doctor has one unless they have chosen not to, and may opt
out.[^14]

Patients see more than before. From October 2023 the family doctors' contract
made online access to new entries the default for patients aged 16 and over. In
November, one practice in four still did not offer it.[^15]

{{% lectures/deeper %}}
The summary record, counted
<!--slot-->

An independent evaluation found 1.5 million summary records by early 2010. In the
out-of-hours and walk-in centres that it studied, a record was opened in 4% of all
encounters, and in 21% of those where one existed. Whether it was opened depended
most on who the clinician was. Some opened none of the available records, others
up to 84%. The study found no direct evidence of better safety, though its
findings were consistent with a rare prevention of a medicine
error.[^16]

A patient's own window on the summary, called HealthSpace, did worse. By October
2010, 2,913 people had opened the advanced account that showed it, 0.13% of those
invited. The business case had expected 5 to 10% of the population.

{{% /lectures/deeper %}}

## Australia: ask first, then assume

Australia's Department of Health set up its system in 2012 as **opt-in**: no
record unless you asked. Now called My Health Record, it is an online summary that
providers and patients add to, run since 2016 by the Australian Digital Health
Agency. Then it became **opt-out**: a record unless you said no, between July 2018
and January 2019.[^17]

{{% lectures/keynumber %}}
9.9%
<!--slot-->

of Australians chose to have no record when making one became the default.

{{% /lectures/keynumber %}}

The other 90.1% had one. Having a record and using it are different
matters.

A person is known by an Individual Healthcare Identifier, and reads the record
through myGov, the government's online front door. There one can see who has
opened it, hide a document, lock it with an access code, or have it deleted. In an
emergency, providers can override the lock.

What went wrong? The National Audit Office called the implementation largely
effective in November 2019. It also found that cyber security risks shared with
software firms and providers were not properly managed, and that the emergency
override was mostly used where there was no lock to override.

{{% lectures/deeper %}}
The emergency button
<!--slot-->

Providers pressed the emergency button 80 times in July 2018 and 205 times in
March 2019, which was about 0.1% of all access that month. The auditors found that only 8.2% of the
uses opened a record with extra access controls, the case the button was made
for. They read this as a need for more training. The Agency asked providers to
explain each use, did not always get a reply, and then could not tell whether
privacy had been breached.

Few people had set a lock at all. By June 2019 an access code protected 27,215
records, 0.1% of the total.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# Australian National Audit Office, Report 13 of 2019-20
opted_out <- 9.9   # per cent, reported 22 February 2019
100 - opted_out    # per cent with a record
```

    [1] 90.1

{{% /lectures/code %}}

## India: leave the records where they are

India's National Health Policy of 2017 set the direction and a blueprint followed
in 2019. The Ayushman Bharat Digital Mission, run by the National Health
Authority, was piloted from August 2020 and launched nationally in September
2021.[^18] The design is **federated**: records stay where they were made,
without a central store, and are fetched when needed.[^19]

A person may create an Ayushman Bharat Health Account number of 14 random digits,
if they wish. Sharing goes through a **consent manager**, a service that asks the
patient and records the answer. An app shows the records linked to a person. This
description's first author had headed the Authority.

What went wrong? A paper of 2022 notes numerous reports that numbers were made
automatically for people registering for Covid vaccination with their national
identity number, Aadhaar, without being asked outright.[^20] The government
told Parliament in February 2022 that such numbers were made only after consent
was taken at the vaccination site. We cannot settle which happened where.

## Indonesia: one circular, and blanks

In Indonesia, a circular of the Ministry of Health of 4 May 2023 asks every health
facility to have, by 31 December 2023, electronic records that can exchange with
the national platform, SATUSEHAT, using FHIR (Fast Healthcare Interoperability
Resources, a [standard](/lectures/interoperability/resources/) for passing health
data over the web). It names the [code lists](/lectures/interoperability/terminology/):
SNOMED CT, a large clinical vocabulary; LOINC, codes for tests and measurements;
the national dictionary of medicines and devices (KFA); and ICD-10 and ICD-9-CM,
from the International Classification of Diseases. Missing the date would count
in a facility's accreditation.[^21]

For Indonesia we use this circular and nothing else. It does not say what the
platform stores, whether a patient may refuse, or what a patient sees. We found no
peer-reviewed evaluation of the exchange that it asks for. The answers may well
exist.

## Six countries, side by side

{{% lectures/table %}}
<div class="table-scroll">

| Country   | Who began               | Where records lie               |
|:----------|:------------------------|:--------------------------------|
| Estonia   | Social Affairs Ministry | One central record              |
| Finland   | The government          | National archive                |
| England   | The government          | Doctors, plus a summary         |
| Australia | Health department       | National summary                |
| India     | National policy         | Where they were made            |
| Indonesia | Health ministry         | Facilities; platform: not found |

</div>
<!--slot-->
Who began, and where the records lie.
{{% /lectures/table %}}
{{% lectures/table %}}
<div class="table-scroll">

| Country   | Known by              | May one say no?     |
|:----------|:----------------------|:--------------------|
| Estonia   | Personal code         | To providers seeing |
| Finland   | Identity code         | To sharing          |
| England   | NHS number            | To the summary      |
| Australia | Healthcare identifier | To having a record  |
| India     | Account number        | To having a number  |
| Indonesia | Not found             | Not found           |

</div>
<!--slot-->
The number, and what a patient may refuse. "Not found" means we did not.
{{% /lectures/table %}}
{{% lectures/table %}}
<div class="table-scroll">

| Country   | Patients see                  | What went wrong          |
|:----------|:------------------------------|:-------------------------|
| Estonia   | Visits, medicines, who looked | Data not sent (2014)     |
| Finland   | Prescriptions, records        | Late, weakly led (2011)  |
| England   | Family doctor's new entries   | Programme ended (2011)   |
| Australia | Record, who opened it         | Shared cyber risk (2019) |
| India     | Linked records                | Unasked numbers? (2022)  |
| Indonesia | Not found                     | Not found                |

</div>
<!--slot-->
What patients see, and the stumble, with the year of the report.
{{% /lectures/table %}}

Five times the answer to "May one say no?" is yes, and each yes refuses something
else: a number, a record, a summary, the passing on, or the looking. An opt-out
from England's summary leaves the family doctor's own record where it was.

{{% lectures/takeaway %}}

"May one say no?" needs a second question: no to what?

{{% /lectures/takeaway %}}

No table here ranks anybody. The answers come from different years, and a central
record, a summary and a federated design are different things.

{{% lectures/deeper %}}
What kind of source stands behind each answer
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Country   | Mainly from                                      | Dated        |
|:-----------------------|:-----------------------|:-----------------------|
| Estonia   | A review, a law, a state audit                   | 2014 to 2022 |
| Finland   | A doctoral thesis, operator's guidance           | 2018 to 2024 |
| England   | A review, research papers, NHS pages             | 2010 to 2024 |
| Australia | A state audit                                    | 2019         |
| India     | A paper from the programme, a critic, Parliament | 2022 to 2023 |
| Indonesia | A circular                                       | 2023         |

</div>
<!--slot-->
An audit, a law and a programme's own account do not weigh the same.
{{% /lectures/table %}}

The thesis on Finland was written by a researcher of the national health
institute, which had a part in the programme. The rules in England, Australia
or Finland may have changed since. Check it before repeating any of this at a
meeting.

{{% /lectures/deeper %}}

## What the six share

- **A decision from above.** Each story here starts with a government: a law, a
  policy, a programme or a circular.
- **Years.** Finland took eight from resolution to first service. A study of its
  first ten years found that policy, law and state money typically came first,
  and that putting it all into practice was rather long work.[^22]
- **A number.** In five of the six we found a personal one, though India's is
  voluntary. How to manage without is in [Is This the Same Person?](/lectures/interoperability/identity/).
- **Three things.** A record can exist, be filled and be read. Estonia's audit
  was about filling, Eurostat's share about reading.

The engineer's list for the province: decide where records lie before buying, say
what happens to a person without a number, and count what arrives from the first
month.

The doctor's: what will the patient see, what can the patient close, who may open
it in an emergency, and who is told?

{{% lectures/takeaway %}}

A law can order a record. Whether anything arrives in it has to be counted.

{{% /lectures/takeaway %}}

On Monday, put the six questions to our own province, write "we do not know"
wherever nobody can show an answer, and hand the sheet to the director.

## The pin at the border

At best, each pin on the map stands for records that can be read inside one
country. Two have gone further: on 21 January 2019 Estonia and Finland became the
first members of the European Union to exchange electronic prescription data
across a border.[^23]

"And a patient on holiday in a third country," says the doctor, "with his tablets
at home?" That patient is next, in
[A Prescription Abroad](/lectures/digital-health/borders/).

[^1]: Eurostat. Individuals, internet activities (table isoc_ci_ac_i):
    accessing personal health records online.
    <https://ec.europa.eu/eurostat/databrowser/view/isoc_ci_ac_i>

[^2]: Tuula A, Sepp K, Volmer D (2022). E-solutions in Estonian community
    pharmacies: a literature review. *Digital Health*, 8.
    <https://doi.org/10.1177/20552076221113731>

[^3]: X-Road, the project's own site, as it stood on 27 February 2024.
    <https://web.archive.org/web/20240227155014/https://x-road.global/>

[^4]: Estonia, Health Services Organisation Act, section 59³, subsections 3
    and 4, in English. <https://www.riigiteataja.ee/en/akt/514072022003>

[^5]: National Audit Office of Estonia (5 February 2014). Initially
    planned e-health objectives remain unachieved.
    <https://www.riigikontroll.ee/en/news/initially-planned-e-health-objectives-remain-unachieved>

[^6]: Jormanainen V (2018). Large-scale implementation and adoption of the
    Finnish national Kanta services in 2010-2017: a prospective, longitudinal,
    indicator-based study. *Finnish Journal of eHealth and eWelfare*, 10(4). <https://doi.org/10.23996/fjhw.74511>

[^7]: Jormanainen V (2023). *Large-scale implementation of the national Kanta
    Services in Finland 2010-2018 with special focus on electronic prescription*.
    Doctoral dissertation, University of Helsinki.
    <http://hdl.handle.net/10138/353785>

[^8]: Kanta Services. Consent and denials of consent to data sharing in health
    care, updated 27 February 2024.
    <https://web.archive.org/web/20240424201609/https://www.kanta.fi/en/professionals/sharing-of-patient-data>

[^9]: Jormanainen V (2023). *Large-scale implementation of the national Kanta
    Services in Finland 2010-2018 with special focus on electronic prescription*.
    Doctoral dissertation, University of Helsinki.
    <http://hdl.handle.net/10138/353785>

[^10]: Jormanainen V (2023). *Large-scale implementation of the national Kanta
    Services in Finland 2010-2018 with special focus on electronic prescription*.
    Doctoral dissertation, University of Helsinki.
    <http://hdl.handle.net/10138/353785>

[^11]: Wachter RM, National Advisory Group on Health Information Technology
    in England (2016). *Making IT work*.
    <https://assets.publishing.service.gov.uk/government/uploads/system/uploads/attachment_data/file/550866/Wachter_Review_Accessible.pdf>

[^12]: Sheikh A, Cornford T, Barber N, et al. (2011). Implementation and
    adoption of nationwide electronic health records in secondary care in
    England. *BMJ*, 343, d6054. <https://doi.org/10.1136/bmj.d6054>

[^13]: Greenhalgh T, Hinder S, Stramer K, et al. (2010). Adoption,
    non-adoption, and abandonment of a personal electronic health record: case
    study of HealthSpace. *BMJ*, 341, c5814. <https://doi.org/10.1136/bmj.c5814>

[^14]: NHS Digital. Summary Care Records: information for patients, last edited
    23 September 2022.
    <https://web.archive.org/web/20231203233502/https://digital.nhs.uk/services/summary-care-records-scr/summary-care-records-scr-information-for-patients>

[^15]: Blease CR, Kharko A, Dong Z, et al. (2024). Experiences and opinions of
    general practitioners with patient online record access: an online survey in
    England. *BMJ Open*, 14, e078158.
    <https://doi.org/10.1136/bmjopen-2023-078158>

[^16]: Greenhalgh T, Stramer K, Bratan T, et al. (2010). Adoption and
    non-adoption of a shared electronic summary record in England: a mixed-method
    case study. *BMJ*, 340, c3111. <https://doi.org/10.1136/bmj.c3111>

[^17]: Australian National Audit Office (2019). *Implementation of the My Health
    Record System*. Auditor-General Report No. 13 of 2019-20.
    <https://www.anao.gov.au/work/performance-audit/implementation-the-my-health-record-system>

[^18]: Press Information Bureau, Government of India (4 February 2022). More than
    15 crore National Digital Health IDs created under Ayushman Bharat Digital
    Mission. <https://pib.gov.in/PressReleasePage.aspx?PRID=1795425>

[^19]: Sharma RS, Rohatgi A, Jain S, Singh D (2023). The Ayushman Bharat
    Digital Mission (ABDM): making of India's digital health story. *CSI
    Transactions on ICT*, 11, 3-9. <https://doi.org/10.1007/s40012-023-00375-0>

[^20]: Ganesan D (2022). Human rights implications of the digital revolution
    in health care in India. *Health and Human Rights*, 24(1), 5-19.
    <https://pmc.ncbi.nlm.nih.gov/articles/PMC9212836/>

[^21]: Ministry of Health of Indonesia, Directorate General of Health
    Services (4 May 2023). Circular HK.02.02/D/7093/2023, in Indonesian.
    <https://keslan.kemkes.go.id/unduhan/fileunduhan_1683252264_905012.pdf>

[^22]: Jormanainen V, Reponen J (2020). CAF and CAMM analyses on the
    first 10 years of national Kanta services in Finland. *Finnish Journal of
    eHealth and eWelfare*, 12(4). <https://doi.org/10.23996/fjhw.98548>

[^23]: Jormanainen V (2023). *Large-scale implementation of the national Kanta
    Services in Finland 2010-2018 with special focus on electronic prescription*.
    Doctoral dissertation, University of Helsinki.
    <http://hdl.handle.net/10138/353785>
