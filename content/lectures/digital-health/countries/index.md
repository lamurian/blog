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


The engineer unrolls a map of the world on the table and pushes in six pins,
for Estonia, Finland, England, Australia, India and Indonesia. The director
looks at the pins for a while. "Before you tell me what they built," the
director says, "tell me what arrived."

Not long ago the director would have asked which country to copy. Then we
[counted all the visits](/lectures/digital-health/scale/) and found that the
[platform](/lectures/digital-health/landscape/), the computers and services that
all the province's programs share, saw only 60 of every 100 in December 2023.
That province is invented. The six countries are real, and you, at the heart clinic, read about them.

## Six questions instead of a winner

One number lets us compare two of the six. In 2022 Eurostat, the statistics office
of the European Union, asked people aged 16 to 74 whether they had looked at
their health record online in the past three months. In Finland
79% had, in Estonia
64%.[^1]

Eurostat has no 2022 figure for the other four. For 2020 it has
9% for the whole United Kingdom, which covers more than
England. And looking says nothing about whether a record is right.

So we put the same six questions to each country.

1.  Who began?
2.  Where do the records lie?
3.  How is a person known?
4.  May one say no?
5.  What do patients see?
6.  What went wrong?

An answer goes in only if we read it in a source that we opened and dated,
otherwise we write that we did not find it. <a href="#fig-timeline" class="quarto-xref">Figure 1</a> shows the main dates up
to April 2024, when this is written.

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

## Estonia has one record and a road to it

Estonia keeps one central health record for the whole country, fed by its care
providers. It was launched in December 2008. Data travel over X-Road, known in
Estonia as X-tee, a layer for exchange between organisations.[^2] It is a
[road rather than a store](/lectures/digital-health/architecture/).[^3] A
person is known by a personal identification code, and signs in with an
electronic identity card or its mobile forms.

Patients may forbid care providers to see their data in the central record, and
the ban takes effect at once.[^4] In the patient portal, people see visits,
prescriptions and which providers have looked, and can name somebody to act for
them.

The Ministry of Social Affairs was in charge of e-health. In February 2014 the
National Audit Office wrote that the ministry had mostly looked on and that much
of the data was not being sent.[^5]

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

This counts providers, so a hospital weighs as much as a dentist. The audit
also found 15 million euros spent where 2.8 million had been planned, and
only the electronic prescription launched in full.

{{% lectures/deeper %}}
A code that opened too much
<!--slot-->

The identification code had a trap of its own. Until December 2020, knowing
somebody's code was enough to reach their prescriptions through an online
pharmacy. The data protection authority stopped this. Relatives could collect
again from September 2021, but only if the patient had named them. A code tells
the system which person is meant. It cannot show who is typing.

{{% /lectures/deeper %}}

## Finland decided in 2002 and started in 2010

In 2002 Finland's government resolved to have a national electronic patient
record. Laws followed in 2007. The services, called Kanta, are steered by the
Ministry of Social Affairs and Health, and kept by Kela, the social insurance
institution. Electronic prescriptions began in May 2010 and the national
archive of patient records in November 2013.[^6] Public providers must file
their records there. A person is known by a personal identity code, in use since
the early 1960s.[^7]

A patient in Finland may refuse to have data shared. In April 2024 Kanta's
guidance said that data pass between providers with the patient's consent, with
exceptions, and that the patient may refuse. Since January 2024 refusals can cover all patient data, once
a provider's system has been changed to obey them.[^8]

Patients see prescriptions and records in the portal, My Kanta, and can record
consent there. In 2018, 49% of adults signed in.[^9]

In 2011 the National Audit Office reported that the development programme of
2000 to 2009 lacked leadership, was driven by technology, ran late
and had unrealistic timetables. The law of 2007 had wanted everything working by
April 2011. The two main services took until late 2015 to be adopted.[^10]

## England's programme ended and parts of it lived on

England's National Programme for Information Technology in the National Health
Service (NHS) began in 2002, a £12.4 billion plan for a centrally mandated
electronic record. It was discontinued in 2011. A review led by Robert Wachter in
2016 called it too centralised, poor at engaging hospitals, and in too great a
hurry.[^11] In the first hospitals, the new systems arrived late and did
less than planned.[^12] More on
[top-down programmes](/lectures/digital-health/governance/).

The NHS number, which identifies a patient, lived on, and so did electronic
prescribing. Family doctors had their own computer records, and from these comes
a **summary care record**, a short extract stored nationally.[^13] Everybody registered
with a family doctor has one unless they have chosen not to, and may opt
out.[^14]

From October 2023 the family doctors' contract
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

## Australia asked first and then assumed

Australia's Department of Health set up its system in 2012 as **opt-in**: no
record unless you asked. Now called My Health Record, it is an online summary that
providers and patients add to, run since 2016 by the Australian Digital Health
Agency. Between July 2018 and January 2019 it became **opt-out**, so that everybody got
a record unless they said no.[^17]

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

In November 2019 the National Audit Office called the implementation largely
effective. It also found that cyber security risks shared with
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

## India leaves the records where they are

India's National Health Policy of 2017 set the direction and a blueprint followed
in 2019. The Ayushman Bharat Digital Mission, run by the National Health
Authority, was piloted from August 2020 and launched nationally in September
2021.[^18] The design is **federated**: records stay where they were made,
without a central store, and are fetched when needed.[^19]

A person may create an Ayushman Bharat Health Account number of 14 random digits,
if they wish. Sharing goes through a **consent manager**, a service that asks the
patient and records the answer. An app shows a person's linked records. The first author of the account that we follow here had
headed the Authority.

A paper of 2022 notes numerous reports that numbers were made
automatically for people registering for Covid vaccination with their national
identity number, Aadhaar, without being asked outright.[^20] The government
told Parliament in February 2022 that such numbers were made only after consent
was taken at the vaccination site. We cannot settle which happened where.

## Indonesia has one circular and many blanks

In Indonesia, a circular of the Ministry of Health of 4 May 2023 asks every health
facility to have, by 31 December 2023, electronic records that can exchange with
the national platform, SATUSEHAT, using FHIR (Fast Healthcare Interoperability
Resources, a [standard](/lectures/interoperability/resources/) for passing health
data over the web). It names the [code lists](/lectures/interoperability/terminology/) to be used. Missing the date would count
in a facility's accreditation.[^21]

For Indonesia we use this circular and nothing else. It does not say what the
platform stores, whether a patient may refuse, or what a patient sees. We found no
peer-reviewed evaluation of the exchange that it asks for. Answers may well exist.

## The six answers side by side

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

In five countries a patient may say no, each time to a different thing. A
patient who opts out of England's summary still has the family doctor's own
record. So whoever asks whether people may refuse also has to ask what they can
refuse.

The tables rank nobody, since the years and the designs differ.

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

The Indonesian circular names SNOMED CT (a large clinical vocabulary), LOINC
(codes for tests and measurements), the national dictionary of medicines and
devices (KFA), and ICD-10 and ICD-9-CM from the International Classification of
Diseases.

The thesis on Finland was written by a researcher of the national health
institute, which had a part in the programme. The rules in England, Australia
or Finland may have changed since. Check it before repeating any of this at a
meeting.

{{% /lectures/deeper %}}

## What the six have in common

Each story starts with a government, and each took years. Finland needed eight from the resolution
to its first service, and a study of its first ten years found that policy, law
and state money typically came first, and that putting it all into practice was
rather long work.[^22] In five of the six we found a number for each
person, though India's is voluntary. How to manage without one is in
[Is This the Same Person?](/lectures/interoperability/identity/).

A record can exist, be filled and be read. Estonia's audit was about filling and
Eurostat's share about reading. Records also mostly stop at a border. On 21
January 2019 Estonia and Finland became the first members of the European Union
to exchange electronic prescription data across one.[^23]

For the province the engineer wants to decide where records lie before buying
anything, to say what happens to a person without a number and to count what
arrives from the first month. The doctor wants to know what a patient can see and
close, and who is told when a record is opened in an emergency.

## The same questions at home

The director asks for the same about our province. You write "we do not know"
where nobody can show an answer.

{{% lectures/table %}}
<div class="table-scroll">

| Question | Our province, April 2024 |
|:-----------------------------------|:-----------------------------------|
| Who began? | Five places joined first, in 2022. Who decided it, we do not know |
| Where do records lie? | The platform, programs' own lists, and paper |
| How is a person known? | By each program's own list. Shared number: we do not know |
| May one say no? | We do not know |
| What do patients see? | We do not know |
| What went wrong? | 60 of every 100 visits reached the platform, December 2023 |

</div>
<!--slot-->
The six questions, put to the invented province.
{{% /lectures/table %}}

The director reads down the right-hand column twice and keeps the sheet.

{{% lectures/takeaway %}}

A law can order a record, but what arrives in it has to be counted. In Estonia at
most 4 in 100 specialist providers had sent more than a quarter
of the data for 2012, although the law had required all of it since 2008.

{{% /lectures/takeaway %}}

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
