---
title: Small Pieces That Point at Each Other
description: >-
  Another doctor wants one blood pressure, not the whole folder, and a number
  cut out on its own means nothing. We cut a patient's record into pieces that
  say what they are and whose they are, the FHIR way, and then read a stranger's
  pieces with the same code.
date: 2023-04-08T00:00:00.000Z
weight: 70
tags:
  - fhir
  - interoperability
  - r
params:
  kind: lecture
---


The doctor at the heart clinic where you are new is taking a call from the
doctor on duty in another town, where one of our patients has
[fallen ill](/lectures/interoperability/information/). "They only need the blood
pressures," says the doctor, a hand over the receiver. "Send those."

The patient is the first row of our folder of 303 patients from the Cleveland
Clinic, examined in the 1980s. He is coded as a man of 63 with a cholesterol of 233 mg/dL. That
row is real, and we made up the call.

The records officer, who handles the clinic's files, has so far sent things one
way, as a [message](/lectures/interoperability/messages/) packed by the sender. "Do I have to send the whole folder?"

A whole folder would tell a stranger things that nobody asked for. So we have to
send a part without losing what the part needs from the rest.

## A number cut out of the folder

The first attempt takes a minute. Find his row in the clinic's sheet of
patients, copy the number under blood pressure, and send it.

What arrives is **145**.

Inside the folder that number was never alone.[^1] The cover said whose it
was, the column heading said what had been measured, and people here know that
the unit is millimetres of mercury (mm Hg). Cut the number out and all of that
stays behind.

A laboratory meets this problem every day, and its answer is a label on every
tube of blood. So we cut the folder into pieces that can travel alone. Each says
what it is and carries what it needs to make sense. It need not repeat
everything about the person. Instead it points at another piece, much as a form
says to see the front page for the patient.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
him <- heart[1, ]
him$trestbps
```

    [1] 145

{{% /lectures/code %}}

## One piece, opened up

Here is his blood pressure as such a piece. It is written in JSON (JavaScript
Object Notation), which is
[named fields inside curly brackets](/lectures/interoperability/structure/).

    {"resourceType": "Observation",
     "status": "unknown",
     "code": {"coding": [{
        "system": "http://loinc.org",
        "code": "8480-6"}],
      "text": "Resting pressure"},
     "subject": {
      "reference": "Patient/heart-1"},
     "valueQuantity": {"value": 145,
      "unit": "mm[Hg]"}}

A few small fields are left out to save room. The piece is an **Observation**,
something measured or noticed.
`status` says how finished the result is. It may not be left out, and our sheet
does not say, so we write `unknown` instead of promising that it is final. `code`
says what was measured, `subject` whose it is, by address, and `valueQuantity`
the number with its unit.

Missing is when. Our sheet holds no date, and a made-up day would look exactly
like a true one.

A piece like this is called a **resource**. The standard that defines the kinds
of resource and their fields is **FHIR**, Fast Healthcare Interoperability
Resources, said like "fire". It comes from HL7, Health Level Seven
International, which writes standards for health data. We follow Release 4
(version 4.0.1, of 2019), the one that most systems use.[^2] When somebody
says that their system "does FHIR", ask which release.

{{% lectures/deeper %}}
What a piece may leave out
<!--slot-->

FHIR states for every field how often it may appear. An Observation must have a
status and a code, and little else: its subject, its date and even its value are
allowed to be missing. A Patient resource has no compulsory field at all. A
Condition, a diagnosis or other problem, must name its subject. An Encounter, a
visit or stay, must have a status and a class, which says for instance whether
the patient was admitted.

This looseness is deliberate, since one standard has to fit many kinds of place.
It also means that a piece can pass every rule of FHIR and tell you next to
nothing. [Optional Means Missing](/lectures/interoperability/profiles/) is about
that.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
terms <- read.csv("../files/terms.csv", colClasses = "character")

# A code is three things: which list, which entry, and the words.
coded <- function(code, text = NULL) {
  term <- terms[terms$code == code, ]
  lists <- c(snomed = "http://snomed.info/sct",
             loinc = "http://loinc.org")
  out <- list(coding = list(list(system = lists[[term$system]],
    code = code, display = term$display)))
  out$text <- text
  out
}
measured <- function(value, unit) {
  list(value = value, unit = unit,
       system = "http://unitsofmeasure.org", code = unit)
}
result <- function(id, code, value) {
  list(resourceType = "Observation", id = id, status = "unknown",
       code = code, subject = list(reference = "Patient/heart-1"),
       valueQuantity = value)
}

pressure <- result("pressure",
  coded("8480-6", "Resting pressure"),
  measured(him$trestbps, "mm[Hg]"))
```

{{% /lectures/code %}}

## Arrows between the pieces

A clinic gets a long way with four kinds of resource. The **Patient** is the
person, the **Encounter** is one visit or stay, the **Condition** is a diagnosis
or other problem, and the Observation we have met.

<figure id="fig-arrows">
<img src="figures/fig-arrows-1.svg" alt="Four boxes: Patient and Encounter above, Observation and Condition below. Solid arrows, meaning whose it is, run from Encounter, Observation and Condition to Patient. Dashed arrows, meaning at which visit, run from Observation and Condition to Encounter." loading="lazy">
<figcaption>Figure 1: An arrow starts at the piece that holds an address and ends at the piece that it names. Nothing points back from the Patient.</figcaption>
</figure>

Each arrow in <a href="#fig-arrows" class="quarto-xref">Figure 1</a> is a **reference**, which is one piece holding the
address of another. A result names its patient, and the patient holds no list of results. To
gather everything about him, you have to see which pieces point at him. Here are
the pieces we can make from his row.

{{% lectures/table %}}
<div class="table-scroll">

| Piece       | What it says                    | Code        |
|:------------|:--------------------------------|:------------|
| Patient     | male                            | FHIR's word |
| Observation | blood pressure 145 mm Hg        | 8480-6      |
| Observation | cholesterol 233 mg/dL           | 2093-3      |
| Observation | highest heart rate 150 a minute | 8867-4      |
| Observation | ST depression 2.3 mm            | none        |
| Condition   | typical angina                  | 429559004   |

</div>
<!--slot-->
His row as separate pieces. The codes come from two published lists, met below. ST depression is a change in the heart tracing, and mg/dL means milligrams in a tenth of a litre.
{{% /lectures/table %}}

There is no Encounter. A visit must say what kind it was, our sheet does not,
and we will not guess.

The Patient says "male" and nothing else. FHIR has a place for a
birth date and none for an age, and his 63 years cannot give a birth
date. They are lost on the way, and the other doctor should hear of it. A working
clinic would also send a name and a hospital number.

{{% lectures/walkthrough id="1" %}}
Whose blood pressure is it?
<!--slot-->

1.  Take the piece that says 145. It holds no name, only an address.

    Patient/heart-1

2.  Find the piece at that address. It is a Patient, filed as heart-1.

3.  Read it.

    gender: male

{{% lectures/result %}}

The 145 mm Hg belongs to the male patient filed as
heart-1.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
address <- sapply(pieces, function(p) {
  paste0(p$resourceType, "/", p$id)
})
pile <- setNames(pieces, address)
pressure$subject$reference
```

    [1] "Patient/heart-1"

``` r
found <- pile[[pressure$subject$reference]]
found$gender
```

    [1] "male"

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/code %}}

``` r
library(ggplot2)
box <- data.frame(
  x = c(2, 8, 2, 8), y = c(8, 8, 2, 2),
  words = c("Patient\nthe person", "Encounter\none visit",
            "Observation\none result", "Condition\none problem"))
whose <- "whose it is"
visit <- "at which visit"
arrow_of <- data.frame(
  x = c(6.2, 2, 6.6, 3.4, 8), y = c(8, 3.1, 3.1, 3.1, 3.1),
  xend = c(3.8, 2, 3.4, 6.6, 8), yend = c(8, 6.9, 6.9, 6.9, 6.9),
  says = c(whose, whose, whose, visit, visit))
ggplot(box) +
  geom_segment(data = arrow_of,
    aes(x, y, xend = xend, yend = yend,
        colour = says, linetype = says), linewidth = 0.9,
    arrow = arrow(length = unit(9, "pt"), type = "closed")) +
  geom_rect(aes(xmin = x - 1.75, xmax = x + 1.75,
                ymin = y - 1, ymax = y + 1),
            fill = NA, colour = "#484d54") +
  geom_text(aes(x, y, label = words), lineheight = 1) +
  scale_colour_manual(breaks = c(whose, visit),
    values = setNames(c("#0f7981", "#8a4b00"), c(whose, visit))) +
  scale_linetype_manual(breaks = c(whose, visit),
    values = setNames(c("solid", "dashed"), c(whose, visit))) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.8, 9.2)) +
  labs(x = NULL, y = NULL, colour = NULL, linetype = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
patient <- list(resourceType = "Patient", id = "heart-1",
  gender = c("female", "male")[him$sex + 1])
cholesterol <- result("cholesterol", coded("2093-3"),
  measured(him$chol, "mg/dL"))
pulse <- result("pulse",
  coded("8867-4", "Highest heart rate in an exercise test"),
  measured(him$thalach, "/min"))
st <- result("st", list(text = "ST depression with exercise"),
  list(value = him$oldpeak, unit = "mm"))
pain_code <- c("1" = "371807002", "2" = "29857009",
               "3" = "429559004")
pain <- list(resourceType = "Condition", id = "pain",
  code = coded(pain_code[[as.character(him$cp)]]),
  subject = list(reference = "Patient/heart-1"))
disease <- if (him$disease) list(resourceType = "Condition",
  id = "disease", code = coded("53741008",
    "A heart vessel narrowed by more than half"),
  subject = list(reference = "Patient/heart-1"))

pieces <- Filter(Negate(is.null), list(patient, pressure,
  cholesterol, pulse, st, pain, disease))
```

{{% lectures/then %}}
Whose blood pressure is it?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Three things to say one thing

"Blood pressure" at the top of our column means something in our clinic and
nowhere else. The piece says it with three things. It names the published list
that was used (the **system**), gives the entry in that list (the **code**) and
adds words for a human reader.

For results and measurements the list is LOINC, Logical Observation Identifiers
Names and Codes, which
[Two Hundred of What?](/lectures/interoperability/laboratory/) takes apart. For
complaints and diseases it is SNOMED CT (Systematized Nomenclature of Medicine,
Clinical Terms), a large clinical dictionary, met in
[A Heart by Any Other Name](/lectures/interoperability/terminology/).[^3]

Codes do not always fit. His 150 heartbeats a minute were the highest
reached in an exercise test, and our code means any heart rate. So the piece also
carries our own words. A program that reads only codes will miss them, and may
file 150 among resting pulses. His ST depression has no code on our
list, and we do not borrow the nearest one. It travels with words alone, so the
receiver can show it but cannot safely compare it.

His typical angina, the pain of a heart that gets too little blood, went in as a
Condition. A colleague could fairly call it an Observation, and FHIR itself calls
that border a challenge. Choose one and tell your partner.

The study's diagnosis for him was no heart disease, so there is no piece for it.
A reader cannot tell that silence from a test that was never done. A sender who
means "we looked and found none" has to say so.

## An envelope, and a stranger inside

Loose pieces are easy to lose. FHIR puts them in one envelope, called a
**Bundle**, which is a list of resources, each with its address. For the doctor's request
it holds two, the blood pressure and the Patient that it points at. Leave the
second out and the arrow leads nowhere. The rest of the folder stays at home.

{{% lectures/deeper %}}
How an address works inside an envelope
<!--slot-->

Every entry of our envelope has a full address, such as
`http://clinic.example/Patient/heart-1` (an address reserved for examples, so it
leads to no real computer). A piece inside may write the short form,
`Patient/heart-1`, and a reader completes it from the address of its own entry.

The stranger's envelope further down writes `urn:uuid:` and a long made-up
number. That is a label with no place behind it, and it is matched exactly, among
the entries of the envelope.

The address is where a piece is filed, and it may well change when the piece is
copied to another system. A number that follows the person, such as a hospital
number, is a different thing and goes in a field of its own.
[Is This the Same Person?](/lectures/interoperability/identity/) starts there.

{{% /lectures/deeper %}}

The doctor wants to know whether this works between people who have never
spoken. To try it on the desk, the records officer packs all of his pieces and
lays them beside an envelope from elsewhere. That second patient does not exist.
His record is **synthetic**, invented by a program called Synthea that makes
realistic records for testing.[^4] We kept a small part of it.

{{% lectures/table %}}
<div class="table-scroll">

| Piece        | Ours | Stranger's |
|:-------------|-----:|-----------:|
| Patient      |    1 |          1 |
| Encounter    |    0 |          5 |
| Condition    |    1 |          2 |
| Observation  |    4 |          5 |
| Prescription |    0 |          1 |

</div>
<!--slot-->
Both envelopes by kind of piece. The stranger is synthetic, nobody real.
{{% /lectures/table %}}

Now we read both envelopes with the same few lines of code. For every
Observation they ask what it is called and what number it holds.

Ours gives up all 4 of its numbers. From the stranger we get
the cholesterol, and the blood pressures come out empty.

{{% lectures/keynumber %}}
3 of 5
<!--slot-->

of the stranger's results showed our reader no number at all, although every one
of them holds at least one.

{{% /lectures/keynumber %}}

Nothing is broken. The stranger's record puts blood pressure one floor down, as
one piece for one measurement, with the upper and the lower number as two parts
inside it. Here is the latest, cut down to codes and numbers. 85354-9 names the
pair, 8462-4 the lower number and 8480-6 the upper.

    {"code": {"coding": [{
        "code": "85354-9"}]},
     "component": [{"code": {
        "coding": [{
          "code": "8462-4"}]},
       "valueQuantity": {
        "value": 78}},
      {"code": {"coding": [{
          "code": "8480-6"}]},
       "valueQuantity": {
        "value": 125}}]}

So we teach our reader to look on the piece and in its parts. Nothing else has
to change, because the parts are named from the same list. The upper number is
8480-6 on both sides.

{{% lectures/table %}}
<div class="table-scroll">

| Year | Result         |        Value |
|:-----|:---------------|-------------:|
| 2023 | Cholesterol    |    136 mg/dL |
| 2024 | Blood pressure | 135/91 mm Hg |
| 2025 | Blood pressure | 139/87 mm Hg |
| 2026 | Blood pressure | 125/78 mm Hg |
| 2026 | Cholesterol    |    192 mg/dL |

</div>
<!--slot-->
The stranger's results (synthetic), with the upper blood pressure written first.
{{% /lectures/table %}}

We agreed nothing with the makers of that record, and nobody telephoned them,
yet their upper blood pressure and ours can be recognised as the same kind of
thing. Their arrows work for our reader too.

{{% lectures/walkthrough id="2" %}}
How old was the stranger at the latest blood pressure?
<!--slot-->

1.  Follow the piece's arrow to its visit, and read the day.

    14 November 2026

2.  Follow its other arrow to the Patient, and read the birth date.

    7 October 1978

3.  Count the birthdays between the two.

    48

{{% lectures/result %}}

The invented man was 48 when those numbers were taken. Three pieces, two
arrows, and no question to whoever sent them.

{{% lectures/takeaway %}}

Our first reader found no number in 3 of the
stranger's 5 results. Once it looked inside the parts, it read
their blood pressure under the same code as ours, with nothing agreed beforehand.

{{% /lectures/takeaway %}}
{{% /lectures/result %}}
{{% lectures/code %}}

``` r
filed <- setNames(lapply(theirs$entry, `[[`, "resource"),
                  sapply(theirs$entry, `[[`, "fullUrl"))
seen <- filed[[latest$encounter$reference]]
person <- filed[[latest$subject$reference]]
day <- as.Date(substr(seen$period$start, 1, 10))
born <- as.Date(person$birthDate)
age <- length(seq(born, day, by = "year")) - 1
c(age = age)
```

    age 
     48 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/code %}}

``` r
envelope <- function(pieces) {
  list(resourceType = "Bundle", type = "collection",
    entry = lapply(pieces, function(p) list(
      fullUrl = paste0("http://clinic.example/",
                       p$resourceType, "/", p$id),
      resource = p)))
}
wanted <- envelope(list(patient, pressure))
length(wanted$entry)
```

    [1] 2

``` r
ours <- envelope(pieces)
```

``` r
theirs <- jsonlite::read_json("../files/bundle.json")
kinds <- c("Patient", "Encounter", "Condition", "Observation",
           "MedicationRequest")
of_kind <- function(envelope, kind) {
  inside <- lapply(envelope$entry, `[[`, "resource")
  Filter(function(p) p$resourceType == kind, inside)
}
count <- function(envelope) {
  sapply(kinds, function(k) length(of_kind(envelope, k)))
}
rbind(ours = count(ours), theirs = count(theirs))
```

           Patient Encounter Condition Observation MedicationRequest
    ours         1         0         1           4                 0
    theirs       1         5         2           5                 1

``` r
or_else <- function(x, y) if (is.null(x)) y else x
top <- function(envelope) {
  results <- of_kind(envelope, "Observation")
  data.frame(
    what = sapply(results, function(p) {
      or_else(p$code$text, p$code$coding[[1]]$display)
    }),
    value = sapply(results, function(p) {
      or_else(p$valueQuantity$value, NA)
    }))
}
top(ours)
```

                                              what value
    1                             Resting pressure 145.0
    2 Cholesterol [Mass/volume] in Serum or Plasma 233.0
    3       Highest heart rate in an exercise test 150.0
    4                  ST depression with exercise   2.3

``` r
top(theirs)
```

                                                 what  value
    1    Cholesterol [Mass/volume] in Serum or Plasma 136.42
    2 Blood pressure panel with all children optional     NA
    3 Blood pressure panel with all children optional     NA
    4 Blood pressure panel with all children optional     NA
    5    Cholesterol [Mass/volume] in Serum or Plasma 191.74

``` r
results <- of_kind(theirs, "Observation")
named <- function(p, code) p$code$coding[[1]]$code == code
pressures <- Filter(function(p) named(p, "85354-9"), results)
latest <- pressures[[length(pressures)]]
```

``` r
numbers <- function(piece) {
  places <- c(list(piece), piece$component) # itself and its parts
  places <- Filter(function(p) !is.null(p$valueQuantity), places)
  do.call(rbind, lapply(places, function(p) data.frame(
    code = or_else(p$code$coding[[1]]$code, "none"),
    value = p$valueQuantity$value,
    unit = p$valueQuantity$unit)))
}
do.call(rbind, lapply(results, numbers))
```

        code  value   unit
    1 2093-3 136.42  mg/dL
    2 8462-4  91.00 mm[Hg]
    3 8480-6 135.00 mm[Hg]
    4 8462-4  87.00 mm[Hg]
    5 8480-6 139.00 mm[Hg]
    6 8462-4  78.00 mm[Hg]
    7 8480-6 125.00 mm[Hg]
    8 2093-3 191.74  mg/dL

{{% lectures/then %}}
How old was the stranger at the latest blood pressure?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The same thing, said another way

Our own blood pressure passes the general rules, but FHIR adds tighter ones for
vital signs, such as pulse, temperature and blood pressure. A system that handles
blood pressure is to send the pair as one piece, with the time of measuring, and
with a reason wherever a number is missing.[^5] By those rules the
stranger's piece has the right shape and ours does not. One number in one piece
was easier to read first. A real system should use the pair from the start.

{{% lectures/deeper %}}
His blood pressure as a pair
<!--slot-->

The sheet has no lower number. The pair says so, instead of leaving the reader to
wonder, and our second reader still finds the upper one.

It still falls short. The vital sign rules also ask for a label saying that this
is a vital sign, which is easy to add, and for the time, which we do not have.
There are agreed ways to say that something is missing, and they belong to
[Optional Means Missing](/lectures/interoperability/profiles/).

{{% lectures/code %}}

``` r
pair <- result("pressure-pair", coded("85354-9"), NULL)
pair$valueQuantity <- NULL # no number on the piece itself
pair$component <- list(
  list(code = coded("8480-6"),
       valueQuantity = measured(him$trestbps, "mm[Hg]")),
  list(code = coded("8462-4"),
       dataAbsentReason = list(text = "not in our sheet")))
numbers(pair)
```

        code value   unit
    1 8480-6   145 mm[Hg]

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Releases differ too. Release 5, of March 2023, files the start and end of a visit
under `actualPeriod`, where Release 4 says `period`.[^6] A reader written for one
may find nothing in the other and raise no alarm.

Nor does the format supply meaning. FHIR was built from the ordinary tools of the
web, so that people who write web software could take it up quickly. It settles
where things go. What a code covers, or what an empty place means, people still
have to agree. A review of 80 studies, published from 2012 to 2019, found FHIR
promising and listed troubles too, among them complexity, adoption and moving old
data into it.[^7] It counted what had been written and did not check whether records arrived and
were understood.
And our envelopes were unusually tidy. A busy ward has
typing errors, local habits and gaps.

## Two pieces go out

Before anything leaves, the records officer looks through the envelope with five
questions, which are worth putting to any supplier who shows the pieces for a
test patient.

- Does each piece say what it is, whose it is, and when?
- Does every code name its list, and every number its unit?
- Does each arrow lead to a piece that is sent, or can be fetched?
- What is written when something is not known?
- Which release of FHIR is it?

Then the records officer packs two pieces, his blood pressure written as a pair
and the Patient that it points at. The pair says that the lower number is not in
our sheet. Nothing says when the pressure was taken, because the sheet never
held a date. The doctor on duty there will receive 145 mm Hg with
no way to tell whether it was measured yesterday or in the 1980s.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: HL7 International (2019). *FHIR Release 4*, version 4.0.1.
    <https://hl7.org/fhir/R4/>. We follow its pages on the
    [Observation](https://hl7.org/fhir/R4/observation.html), whose first section
    calls the border between findings and disorders a challenge, on the
    [Bundle](https://hl7.org/fhir/R4/bundle.html), and its
    [summary](https://hl7.org/fhir/R4/summary.html) on the tools of the web.

[^3]: This material contains content from LOINC (<https://loinc.org>). LOINC
    is copyright Regenstrief Institute, Inc. and the Logical Observation
    Identifiers Names and Codes (LOINC) Committee and is available at no cost
    under the license at <https://loinc.org/license>. LOINC is a registered
    United States trademark of Regenstrief Institute, Inc. SNOMED CT concepts and
    terms are copyright SNOMED International; use in a system needs a licence.

[^4]: Walonoski J, Kramer M, Nichols J, et al. (2017). Synthea: An
    approach, method, and software mechanism for generating synthetic patients
    and the synthetic electronic health care record. *Journal of the American
    Medical Informatics Association*, 25(3), 230-238.
    <https://doi.org/10.1093/jamia/ocx079>. The record here is from the Synthea
    sample data, Apache License 2.0.

[^5]: HL7 International (2019). *FHIR Release 4: Observation, vital signs
    profile*. <https://hl7.org/fhir/R4/observation-vitalsigns.html>

[^6]: HL7 International (2023). *FHIR Release 5: Resource Encounter*, with its
    list of changes since Release 4.
    <https://hl7.org/fhir/R5/encounter.html>

[^7]: Ayaz M, Pasha MF, Alzahrani MY, Budiarto R, Stiawan D (2021). The Fast
    Health Interoperability Resources (FHIR) Standard: Systematic Literature
    Review of Implementations, Applications, Challenges and Opportunities. *JMIR
    Medical Informatics*, 9(7), e21929. <https://doi.org/10.2196/21929>
