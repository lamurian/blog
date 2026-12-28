---
title: A Prescription Abroad
description: >-
  A traveller on holiday has left the tablets at home, and we follow one
  prescription across a border. Then we read what the European Health Data Space
  will let patients see, restrict and check, and from which dates.
date: 2025-06-07T00:00:00.000Z
weight: 180
tags:
  - digital-health
  - law
  - interoperability
  - r
params:
  kind: lecture
---


A traveller on holiday, on a coast in country B, unpacks swimming trunks, two
novels and no tablets. The traveller takes one each morning for high blood
pressure, and the box is on the kitchen table at home, in country A. At the
pharmacy the explanation is that "my doctor puts it in the computer". The
pharmacist believes it, but the pharmacy's computer and that doctor's computer
have never met.

The doctor at our heart clinic puts this case to you, who
[look after the numbers](/lectures/digital-health/landscape/), and asks what the
pharmacist can do. The traveller, the pharmacy and the tablets are invented. The
problem is real. [Six countries](/lectures/digital-health/countries/) have each
taken their own road to a record, and the traveller has walked past the edge of
one.

The European Union's answer is Regulation (EU) 2025/327, which we read as
published in March 2025.[^1] It is now June 2025, so much of what follows is
a plan with dates. This is teaching, not legal advice.

{{% lectures/code %}}

``` r
written <- as.Date("2025-06-07")      # the date of this chapter
force <- as.Date("2025-03-25")        # in force
general <- as.Date("2027-03-26")      # Article 105
first_wave <- as.Date("2029-03-26")   # Article 105
second_wave <- as.Date("2031-03-26")  # Article 105
wait <- as.numeric(first_wave - written) / 365.25
round(wait, 1)
```

    [1] 3.8

{{% /lectures/code %}}

## A photograph of the box

The traveller's own doctor, telephoned at lunch, suggests a photograph of the
box. The traveller has one, behind a picture of a cat. It shows a brand name
that country B does not sell, and it proves only that there once was a box.

With a paper prescription the traveller might have managed. A European directive
of 2011 already requires member countries to let their pharmacies dispense a
prescription from another one, on conditions.[^2] An **electronic
prescription** lives in a computer system, however, and without a link a
pharmacist abroad has no way in.[^3]

"Then let the computers talk," says the engineer. Wiring every pharmacy to every
other country's system would keep the engineer from ever taking a holiday again.
So each country gets one gateway, its **national contact point**, and the
gateways talk to each other. The whole arrangement is called **MyHealth@EU**.

That is still a lot of [cable](/lectures/interoperability/exchange/). With
27 countries there are 27 × 26 / 2 =
351 pairs, and in the early service each new contact point
had to be set up and tested with the others one by one.[^4]

{{% lectures/code %}}

``` r
members <- 27                      # countries of the Union
exchanging <- c("Croatia", "Estonia", "Finland", "Portugal")
transactions <- c("late 2019" = 237, "mid 2022" = 35309)
dispensing <- length(exchanging)
dispensing
```

    [1] 4

{{% /lectures/code %}}

## Two countries went first

MyHealth@EU was voluntary at first. In January 2019 pharmacies in Estonia
could for the first time dispense Finnish electronic prescriptions. Estonian
ones became usable in Finland in June 2020.[^5]

{{% lectures/keynumber %}}
4 of 27
<!--slot-->

member countries were actively exchanging electronic prescriptions by the middle
of 2022.

{{% /lectures/keynumber %}}

In April and May 2021 researchers asked pharmacists in both countries how it
was going. Most said it had improved patients' access to medicines:
74 of 84 in Estonia and 126 of 154 in
Finland. Then they listed what went wrong,
as <a href="#fig-survey" class="quarto-xref">Figure 1</a> shows.

<figure id="fig-survey">
<img src="figures/fig-survey-1.svg" alt="Three kinds of trouble, each with a point for Estonia and a point for Finland. Medicine not available: 76% in Estonia, 35% in Finland. Unclear or wrong prescription: 61% and 43%. Computer system trouble: 57% and 40%." loading="lazy">
<figcaption>Figure 1: Share of answering pharmacists who had met each trouble when dispensing a prescription from the other country. A survey of 2021, 84 in Estonia and 154 in Finland.</figcaption>
</figure>

Most who had met a shortage or a muddle had met it rarely. A computer fault did
more harm. Of the pharmacists who reported one, 42 of 48
in Estonia and 51 of 62 in Finland had at least once
been unable to hand over the medicine.

{{% lectures/deeper %}}
How far to trust these numbers
<!--slot-->

The survey was for community pharmacies that had dispensed such a prescription
in 2020. Only fully completed answers were analysed, and those who answer
surveys may not be typical. A share of pharmacists who have ever met a fault is
also a different thing from a share of prescriptions that failed.[^6]
By October 2022, the same authors say, the service was available in six
countries, a count made on another date and in other words than our four.

Messages of all kinds through the service grew from
237 in the last quarter of 2019 to
35,309 in the second quarter of 2022, most of them
from Estonia and Finland, two neighbours whose people travel back and forth.
Some may have been only tests.[^7]

The counts of messages come from the service's own indicators. The authors warn
that test messages were not always marked as such, and that they had no second
source to check against. Besides prescriptions, the service carried the
**patient summary**, a short list of what a stranger needs to know. Eight
countries could exchange it, though by their account it was mostly still being
tested.[^8]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
trouble <- c("The medicine, or that\nform of it, not to be had",
             "Something unclear or\nwrong on the prescription",
             "The computer system\ngot in the way")
survey <- data.frame(
  trouble = factor(rep(trouble, 2), rev(trouble)),
  country = rep(c("Estonia", "Finland"), each = 3),
  yes = c(64, 51, 48, 54, 66, 62),
  of = rep(c(84, 154), each = 3))
survey$share <- 100 * survey$yes / survey$of
round(survey$share)
```

    [1] 76 61 57 35 43 40

``` r
asked <- c(84, 154)    # answers analysed: Estonia, Finland
better <- c(74, 126)   # said access to medicines had improved
blocked <- c(42, 51)   # of those with a computer fault: could not
```

``` r
library(ggplot2)
ggplot(survey, aes(share, trouble, colour = country,
                   shape = country)) +
  geom_point(size = 4) +
  geom_text(aes(label = paste0(round(share), "%")), vjust = -1,
            show.legend = FALSE) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(limits = c(0, 100), breaks = 0:4 * 25) +
  labs(x = "Pharmacists who had met it (%)", y = NULL,
       colour = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## One prescription, from A to B

Suppose both countries are connected. <a href="#fig-route" class="quarto-xref">Figure 2</a> shows the route that the early
service used, and the law builds on it.

<figure id="fig-route">
<img src="figures/fig-route-1.svg" alt="Four boxes from top to bottom: the prescription system of country A, the contact point of country A, the contact point of country B, and a pharmacy in country B. A dashed border runs between the two contact points, which are linked through MyHealth@EU. One arrow carries the prescription down and another carries what was handed over back up." loading="lazy">
<figcaption>Figure 2: The prescription goes down to the pharmacy, and news of what was handed over goes back. A sketch with an invented traveller.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
What happens at the counter in country B?
<!--slot-->

1.  The traveller shows an identity document. The traveller's own country
    decides which details are needed to be sure that
    [it is the same person](/lectures/interoperability/identity/).[^9]

2.  The traveller agrees to the request. The pharmacy asks its contact point,
    which asks the one in country A.[^10]

3.  Country A sends the prescription. What is coded is mapped to shared codes
    and shown in country B's language.[^11]
    The dosing instruction may not be. In 2021 it arrived untranslated, in the
    patient's language.[^12]

4.  The pharmacist checks. The medicine must be authorised in country B. A
    prescription may be refused on justified doubt about whether it is genuine,
    or what it means. Medicines needing a special kind of prescription fall
    outside the rule. Swapping brands follows country B's rules.[^13]

5.  The traveller pays the full price and keeps the receipt. How much comes back
    depends on the insurer at home.[^14]

6.  The pharmacy reports what it handed over, and the news goes back to country
    A, so that the prescription there shows it has been used. The law will make
    this report a duty (Article 23(6)).

{{% lectures/result %}}

A prescription went one way and a note of what was dispensed came back. The
system that holds the record did not move.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Under the law, what a pharmacist may see will depend on rules for each kind of
professional, and abroad those of the country of treatment apply (Article 11(3)
and (4)).

{{% lectures/code %}}

``` r
stops <- data.frame(
  y = c(4, 3, 1.6, 0.6),
  text = c("Country A: where the\nprescription is kept",
           "Country A: national\ncontact point",
           "Country B: national\ncontact point",
           "Country B: the pharmacy"))
ggplot(stops) +
  geom_rect(aes(xmin = 1.6, xmax = 8.4, ymin = y - 0.33,
                ymax = y + 0.33),
            fill = NA, colour = "#161c26") +
  geom_text(aes(5, y, label = text), lineheight = 0.95) +
  annotate("segment", x = 0.7, xend = 0.7, y = 4.2, yend = 0.45,
           colour = "#0f7981", linewidth = 1.2,
           arrow = arrow(length = unit(0.12, "inches"))) +
  annotate("segment", x = 9.3, xend = 9.3, y = 0.45, yend = 4.2,
           colour = "#8a4b00", linewidth = 1.2, linetype = "dashed",
           arrow = arrow(length = unit(0.12, "inches"))) +
  annotate("text", x = 0.1, y = 2.3, angle = 90,
           label = "the prescription", colour = "#0f7981") +
  annotate("text", x = 9.9, y = 2.3, angle = 270,
           label = "what was handed over", colour = "#8a4b00") +
  annotate("segment", x = 1.3, xend = 8.7, y = 2.3, yend = 2.3,
           linetype = "dotted") +
  annotate("label", x = 5, y = 2.3, label = "border, MyHealth@EU",
           linewidth = 0) +
  scale_x_continuous(limits = c(-0.3, 10.3)) +
  scale_y_continuous(limits = c(0.2, 4.4)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        axis.line = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## The law arrives in waves

The early service depended on each country choosing to join. The regulation
sets up the **European Health Data Space** and takes the choice away. It calls
the use of records to care for the person they describe **primary use** (Article
2(2)(d)). [Research and other uses](/lectures/digital-health/reuse/) have rules
of their own.

It starts with six kinds of record, its **priority categories** (Article 14(1)):
patient summaries, electronic prescriptions, records of dispensing, medical
images, test results and hospital discharge reports. A country may add more.

<figure id="fig-time">
<img src="figures/fig-time-1.svg" alt="A time line running downwards. March 2025, the law is in force. June 2025, the date of this chapter. March 2027, general application and the common format due. March 2029, patient summaries, prescriptions and dispensations. March 2031, images, test results and discharge reports." loading="lazy">
<figcaption>Figure 3: The dates of Regulation (EU) 2025/327. Everything after June 2025 is what the law says is due.</figcaption>
</figure>

Article 105, the last one, sets the dates in <a href="#fig-time" class="quarto-xref">Figure 3</a>. The regulation
has been in force since 25 March 2025, and applies in general from
26 March 2027.[^15] The rights of patients and the duty to exchange wait
longer: summaries, prescriptions and dispensing from 26 March 2029, the
other three from 26 March 2031. For our traveller, help is due
in about 4 years.

Records can only be exchanged if they have the same shape. The Commission is to
specify a **European
electronic health record exchange format** by March 2027, with datasets, coding
systems and profiles (Article 15(1)). A profile says which boxes must be filled
and how, as in [Optional Means
Missing](/lectures/interoperability/profiles/). Record systems will have to pass tests
too, with one European part for exchange and one for logging (Articles 25 and
26).

{{% lectures/deeper %}}
Record systems that must pass
<!--slot-->

Record systems that handle the priority categories will have to contain two
parts. One gives and receives data in the European format, and the other logs
who had access (Articles 25 and 26).

The maker tests both in a digital testing environment, keeps technical
documentation, declares that the requirements are met and adds the CE marking
(Articles 30, 39, 40 and 41).[^16] It is the maker's own declaration, checked
afterwards by market surveillance authorities (Article 43). The parts may not be
built to block authorised sharing, or export when a buyer changes system (Annex
II, 2.5 and 2.6).

By then, care providers who work electronically are due to enter these records
into a record system (Article 13(1)). Countries are to connect all providers to
their contact points, and pharmacies are to dispense prescriptions from other
members, on the directive's conditions (Article 23(5) and (6)).

The duty for record systems follows the same two waves. Systems that a hospital makes for itself,
or takes as a service, fall under this chapter of the law from
26 March 2031 (Article 105).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
dates <- as.numeric(c(force, written, general, first_wave,
                      second_wave))   # days, to draw with
line <- data.frame(
  date = dates,
  at = dates + c(-80, 190, 0, 0, 0),   # make room for the words
  text = c("March 2025\nThe law is in force",
           "June 2025\nThis chapter is written",
           "March 2027\nGeneral application;\ncommon format due",
           "March 2029\nSummaries, prescriptions,\ndispensing",
           "March 2031\nImages, test results,\ndischarge reports"),
  what = c("law", "us", "law", "law", "law"))
ggplot(line) +
  annotate("segment", x = 0, xend = 0, y = dates[1],
           yend = dates[5], linewidth = 1) +
  geom_segment(aes(x = 0, xend = 0.6, y = date, yend = at)) +
  geom_point(aes(0, date, colour = what, shape = what), size = 3.5) +
  geom_text(aes(0.7, at, label = text, colour = what), hjust = 0,
            lineheight = 0.95) +
  scale_colour_manual(values = c(law = "#161c26", us = "#8a4b00")) +
  scale_shape_manual(values = c(law = 16, us = 17)) +
  scale_x_continuous(limits = c(-0.6, 3.6)) +
  scale_y_reverse(limits = c(dates[5] + 200, dates[1] - 200)) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none", axis.text = element_blank(),
        axis.ticks = element_blank(), axis.line = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## What the patient may do

The law adds rights to those Europeans already have under their data protection
law, the GDPR (General Data Protection Regulation). Each will apply to the
six kinds of record, from the dates above.

{{% lectures/table %}}
<div class="table-scroll">

| You may | Article | The limit |
|:-----------------------|:-----------------------|:-----------------------|
| See and download your records, free | 3 | A country may delay some news until it can be explained |
| Add information, and ask for corrections | 5, 6 | You cannot rewrite what a professional wrote |
| Send them to another care provider | 7 | All or part, as you choose |
| Restrict what professionals see | 8 | It may affect your care |
| Know who looked | 9 | Exceptional cases may be held back |
| Opt out of access | 10 | Only if your country's law offers it |

</div>
<!--slot-->
Six rights and their limits.
{{% /lectures/table %}}

Seeing should be immediate, as we wanted for
[our own portal](/lectures/digital-health/portal/), "while respecting the need
for technological practicability", a phrase that will keep lawyers in work. For
each look through the professionals' access service, the patient can learn who,
when and which data, for at least three years (Article 9). A patient may name
somebody else to act for them, and the services must be easy to use for people
with [little practice online](/lectures/digital-health/divide/) (Article 4).

{{% lectures/deeper %}}
The log behind the right, and who enforces it
<!--slot-->

To show who looked, a system has to write it down. The logging part is to record,
for each access, at least the care provider or other party, the person, the
categories of data, the time and date, and where the data came from (Annex II,
3.2). How a clinic reads such a log is the story of [Who
Looked?](/lectures/interoperability/access/)

A complaint will go to a new **digital health authority**, which passes complaints
about these rights to the data protection authority (Articles 19 and 21). The
latter may fine, up to the limit in Article 83(5) of the GDPR (Article 22). No
provider or other party may charge a patient for access or sharing
(Article 18).

{{% /lectures/deeper %}}

## The line that does not show

Another invented patient, at home in country A, takes a medicine and would
rather not explain it to every professional. From 26 March 2029, patients
are due to be able to restrict such a thing.

"Suppose I am treating that patient," says the doctor. "The screen will tell
me that something is hidden, and I will ask."

The engineer reads out Article 8: "The fact that a natural person has restricted
access under the first paragraph shall not be visible to healthcare providers."
No grey bar, no padlock, no "one item withheld". The list will look like a list.

The doctor objects, because a doctor who knows that something is hidden can be
careful, and one who does not know may prescribe against it. The law's own
explanation admits that the risk can be to life, asks that patients be warned before they choose,
and says they should then bear responsibility for what the provider could not
take into account.[^17] It also gives examples of what a patient may wish
to keep close: mental or sexual health, an abortion, a telling medicine. A label saying "something hidden here" would start the very
questions the patient wished to avoid.

There is a way in. Where needed to protect the patient's vital interests, a
professional may be granted access to the restricted data. The access is logged,
and the patient can see it (Article 11(5)).

"Which button do I press," asks the doctor, "if I cannot tell there is anything
behind it?" The engineer has thought about this. A button that appears only on
records with a secret gives the secret away, so in the engineer's design the
emergency button looks the same on every record and usually opens nothing new.
The law leaves such safeguards to each country (Article 8), so the engineer's
button is a proposal.

A country's law may go further and let people opt out of access through these
services altogether, reversibly (Article 10). It may then keep an emergency
door for vital interests, or have none at all.[^18]

The engineer remarks that patients have left things out since medicine began.
"They did not come with a screen that looks finished," says the doctor.

## What stays at home

The regulation builds no European store of patients' records for care. Article 23
links national contact points through a central platform, and each country stays
responsible for the data and services on its own side.[^19] Who treats
whom, with what and at whose cost remains national business.[^20] The law also cannot
make sure that a pharmacy has the right box on its shelf.

{{% lectures/deeper %}}
Too big to succeed?
<!--slot-->

A group of scholars asked whether the
Commission's proposal of 2022, the draft before the law, was too big to succeed.
For care,
they feared more work for professionals, unclear responsibility for data
arriving from elsewhere or added by patients, a costly and intricate system, and
wider gaps between people who can use it and people who cannot.[^21] Their
advice was to start small. The law starts with six kinds of record in 27
countries at once, and people will differ on whether that is small.

{{% /lectures/deeper %}}

## Questions for our own province

Our invented province lies in no country, and this law binds nothing in it. We
can still ask its questions before buying anything.

- Which few records must travel first, and between whom?
- Can a patient see who looked, and does our system
  [record enough to say](/lectures/interoperability/access/)?
- What exactly does "hide this" hide, what happens in an emergency, and who
  hears of it afterwards?
- Can each system send and receive an agreed format, and hand the data over if
  we [change supplier](/lectures/digital-health/ownership/)?
- Who is told, back home, that the medicine was handed over?

## Back at the counter

So can a pharmacy in another country read your prescription? By the middle of
2022 the answer was yes between a few countries, and the law makes it due in all
member countries from 26 March 2029.

{{% lectures/takeaway %}}

By mid-2022, 4 of 27 countries were exchanging electronic
prescriptions, and the law makes the exchange due from 26 March 2029. A
patient will be able to restrict data without the screen showing it, so read a
list as what you were shown, and still ask.

{{% /lectures/takeaway %}}

Today the traveller gets a few days of tablets the old way, from a local doctor,
along with a lecture about packing. The doctor at our clinic says that a list
from abroad will be read as what was shown, and that the patient will still be
asked what else there is.

[^1]: Regulation (EU) 2025/327 of the European Parliament and of the Council
    of 11 February 2025 on the European Health Data Space. *Official Journal*,
    5 March 2025. <https://eur-lex.europa.eu/eli/reg/2025/327/oj/eng>

[^2]: Directive 2011/24/EU on the application of patients' rights in
    cross-border healthcare, Article 11.
    <https://eur-lex.europa.eu/eli/dir/2011/24/oj>

[^3]: Bruthans J, Jiráková K (2023). The current state and usage of
    European electronic cross-border health services (eHDSI). *Journal of
    Medical Systems*, 47, 21. <https://doi.org/10.1007/s10916-023-01920-9>

[^4]: Bruthans and Jiráková: each new contact point's communication with
    every other one is set up and tested one by one.

[^5]: Jõgi R, Timonen J, Saastamoinen L, Laius O, Volmer D (2023).
    Implementation of European cross-border electronic prescription and
    electronic dispensing service: cross-sectional survey. *Journal of Medical
    Internet Research*, 25, e42453. <https://doi.org/10.2196/42453>

[^6]: The same survey's account of its methods. It was open from
    12 April to 3 May 2021.

[^7]: Bruthans and Jiráková, counts to the second quarter of 2022,
    including the four countries exchanging prescriptions.

[^8]: The limits that Bruthans and Jiráková list, and their
    findings on patient summaries, with data to the second quarter of 2022.

[^9]: Bruthans and Jiráková: the type of identification needed "is
    always defined by" the patient's own country.

[^10]: The route as Jõgi and colleagues describe it: the pharmacy
    registers the identity document and fetches the data with the patient's
    consent, through the national contact points.

[^11]: Bruthans and Jiráková describe the mapping of codes through a
    shared English version into the reader's language, with the original also
    available.

[^12]: Jõgi and colleagues, discussion: dosage instructions were in the
    patient's native language and not translated by the system.

[^13]: Directive 2011/24/EU, Article 11(1) and (6).

[^14]: Jõgi and colleagues: the patient pays in full and may claim from
    the insurer at home.

[^15]: A regulation enters into force on the twentieth day after publication
    (Article 105). EUR-Lex records the date as 25 March 2025.
    <https://eur-lex.europa.eu/legal-content/EN/ALL/?uri=CELEX:32025R0327>

[^16]: Recital 36 calls this a mandatory conformity self-assessment scheme.

[^17]: Recital 17 of the regulation. A recital explains the law's reasons
    and sits before its articles.

[^18]: Article 10(2) and recital 18.

[^19]: Article 23(1) and (2), and recital 34.

[^20]: Recital 28, on Article 168 of the Treaty on the Functioning of the
    European Union.

[^21]: Marelli L, Stevens M, Sharon T, et al. (2023). The European health
    data space: too big to succeed? *Health Policy*, 135, 104861.
    <https://doi.org/10.1016/j.healthpol.2023.104861>
