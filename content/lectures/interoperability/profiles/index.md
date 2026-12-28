---
title: Optional Means Missing
description: >-
  A record can obey every rule of the standard and still tell a doctor nothing.
  We check 303 heart patients against the standard, then against a narrower
  promise of our own, and watch what happens when every gap is filled with
  "unknown".
date: 2023-05-06T00:00:00.000Z
weight: 90
tags:
  - fhir
  - data-validation
  - r
  - interoperability
params:
  kind: lecture
---


The doctor on duty in the other town asks our computer about the patient who
travelled. The answer is back at once and says only that this is a patient.

The folder at our heart clinic holds 303 patients examined at the
Cleveland Clinic in the 1980s, their names removed. He is the first of them, and he [fell ill over
there](/lectures/interoperability/information/). His row is real,
and we supplied the illness and the call.

The records officer, who answers for the clinic's files, runs the answer through a checker, a program that holds a record against
the rules of a standard. It finds no errors.

Our doctor writes "flawless" across the top of the checker's sheet. "Our first
one," says the doctor. "Now, can they treat him with it?"

## A perfectly good nothing

The standard the checker holds it against is **FHIR** (Fast Healthcare
Interoperability Resources), in its release R4 of 2019. It cuts a record into
[small labelled pieces](/lectures/interoperability/resources/) called
**resources**, such as one for the person and one for each measurement or
illness.

A piece may hold very little. Here is a whole measurement, written in JSON, a
plain text form of names and values.

    {
      "resourceType": "Observation",
      "status": "final",
      "code": {
        "text": "Cholesterol"
      }
    }

An "observation" is FHIR's word for a measurement or a finding. This one is
final, and it is a cholesterol. There is no number, no unit, no day and no
patient. We have its name, and the news that nobody intends to change it.

The base rules allow it. A measurement must carry a **status** (a first draft,
final, corrected and so on) and a **code** (what was measured), and the rest may
be left out. The piece for a person is more relaxed
still, with no compulsory box at all. FHIR asks for more, such as a time, only
for a few vital signs like heart rate.

This may look careless, but the authors did it on purpose. One standard has to
serve an ambulance, a maternity ward and a study of a million people, and
whatever it makes compulsory is compulsory for all of them. Think of a form that a ministry
prints for every school in the country. The day the box "swimming certificate"
becomes compulsory, the school in the mountains, which has no pool, can enrol
nobody.

The specification says much the same, that records travel to places where even
basic facts may be missing.[^1] So the base standard cannot say whether a
record is enough for its reader.

{{% lectures/code %}}

``` r
library(jsonlite)
smallest <- list(resourceType = "Observation", status = "final",
                 code = list(text = "Cholesterol"))
```

{{% /lectures/code %}}

## Our checker passes everybody

We can try this on the whole folder.[^2] Each of the 303 rows
becomes a few resources. There is a piece for the person with the sex, one each
for cholesterol, blood pressure and highest heart rate, and one for the diagnosis of a narrowed
heart artery if the patient has it. This copy of the data writes the
diagnosis backwards, so we turn it round first. Each measurement carries its
code from **LOINC**, a public list of codes for tests and
measurements.[^3]

Our checker is small and holds only a few of the base rules. Under them nothing
may be an empty shell, a measurement needs a status and a code, and a diagnosis
must say whose it is. We give it all 1,350 pieces, and
303 patients of 303 pass.

We could stop there. Instead we try an unkind test, take the same records and
throw away everything that is not compulsory. Out go every sex, every
number, every unit and every line saying whose measurement it was.

Again 303 pass. The checker has not lied. We asked whether
anything forbidden was written, and a full folder and an empty one give the
same answer. We had asked the wrong question.

{{% lectures/deeper %}}
What our few rules leave out
<!--slot-->

A real validator checks far more than ours: every box name and data type,
codes against their lists, the written rules of each resource, and the profiles
you hand it. HL7, the body that publishes FHIR, offers one as a free program,
and it is the one to use in earnest.

It would also grumble at our pieces, and at the hollow ones, because none
carries a short readable text for a human. FHIR lists this as good practice and
not as an error. Our checker is silent about it, and also never looks up whether
"Patient/1" leads anywhere.

FHIR R4 also publishes a stricter list of its own for vital signs, and says
that systems handling them shall follow it. Each needs a patient, a time, a
category and a value or a reason, and a blood pressure needs both its upper and
its lower number. A real validator would hold our pressure and heart rate to
that list, and they would fail.

Base validity is a floor about form. Nothing in it asks whether a cholesterol
of 2,330 is possible; that needs a rule about plausibility, the subject of
[Good Enough for What?](/lectures/interoperability/quality/)

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# In this copy the diagnosis is written backwards: turn it round.
heart$disease <- heart$target == 0

measurement <- function(i, code, words, value, unit) {
  coding <- list(system = "http://loinc.org", code = code)
  list(resourceType = "Observation", status = "final",
       code = list(coding = list(coding), text = words),
       subject = list(reference = paste0("Patient/", i)),
       valueQuantity = list(value = value, unit = unit,
         system = "http://unitsofmeasure.org", code = unit))
}
diagnosis <- function(i) {
  coding <- list(system = "http://snomed.info/sct",
                 code = "53741008") # coronary arteriosclerosis
  list(resourceType = "Condition",
       code = list(coding = list(coding)),
       subject = list(reference = paste0("Patient/", i)))
}
folder <- function(i) {
  p <- heart[i, ]
  person <- list(resourceType = "Patient", id = as.character(i),
                 gender = c("female", "male")[p$sex + 1])
  c(list(person,
         measurement(i, "2093-3", "Cholesterol", p$chol, "mg/dL"),
         measurement(i, "8480-6", "Blood pressure",
                     p$trestbps, "mm[Hg]"),
         measurement(i, "8867-4", "Highest heart rate",
                     p$thalach, "/min")),
    if (p$disease) list(diagnosis(i)))
}
folders <- lapply(seq_len(nrow(heart)), folder)
pieces <- length(unlist(folders, recursive = FALSE))
pieces
```

    [1] 1350

``` r
nothing_empty <- function(x) {
  if (is.list(x)) {
    length(x) > 0 && all(vapply(x, nothing_empty, TRUE))
  } else {
    length(x) > 0 && !identical(x, "")
  }
}
statuses <- c("registered", "preliminary", "final", "amended",
              "corrected", "cancelled", "entered-in-error", "unknown")
genders <- c("male", "female", "other", "unknown")

keeps_base <- function(r) {
  nothing_empty(r) && switch(r$resourceType,
    Patient = is.null(r$gender) || r$gender %in% genders,
    Observation = isTRUE(r$status %in% statuses) &&
      !is.null(r$code) &&
      (is.null(r$valueQuantity) || is.null(r$dataAbsentReason)),
    Condition = !is.null(r$subject))
}
passes_base <- function(f) all(vapply(f, keeps_base, TRUE))
n_base <- sum(vapply(folders, passes_base, TRUE))
n_base
```

    [1] 303

``` r
required <- list(Patient = "resourceType",
  Observation = c("resourceType", "status", "code"),
  Condition = c("resourceType", "subject"))
hollow <- lapply(folders, function(f)
  lapply(f, function(r) r[required[[r$resourceType]]]))
n_hollow <- sum(vapply(hollow, passes_base, TRUE))
n_hollow
```

    [1] 303

{{% /lectures/code %}}

## A narrower promise

Our clinic and the hospital in the other town need a second, stricter list on
top of the first, holding what the two promise each other. Such a list is called
a **profile**. It is one school taking the ministry's form and writing beside
some boxes "you must fill this in here". A profile may not allow what the form
forbids, so its rules can only narrow.

We invent one for a patient who turns up in another town. It asks for the sex
and the birth date, and for each measurement a value, a unit written the agreed
way, a day, and one of our three codes. That makes six promises.

<figure id="fig-promises">
<img src="figures/fig-promises-1.svg" alt="Horizontal bars for six promises. Sex, a value, a unit and an agreed code are kept by 303 patients. Birth date and a day for each measurement are kept by none." loading="lazy">
<figcaption>Figure 1: Four promises are kept by all 303 patients, two by none. ‘Each’ means each of the three measurements.</figcaption>
</figure>

As <a href="#fig-promises" class="quarto-xref">Figure 1</a> shows, not one patient keeps all six. None of this is a typing error. The sheet never
had a birth date, only an age, and never the day of anything. A missing column
fails every patient at once, and no care at the keyboard would have saved one
of them.

In a profile, each line names a box and says how often it may appear.

{{% lectures/walkthrough id="1" %}}
What does the line "Patient.birthDate 1..1" promise?
<!--slot-->

1.  The words name the box, which is the birth date of a person.

    Patient.birthDate

2.  The first number is the fewest times it may appear, the second the most.

    fewest 1, most 1

3.  Compare with the base standard, which says 0..1. That allows at most one and
    lets the box be left out.

    0..1 narrowed to 1..1

4.  Hold it against the folder. Count the patients with a birth date.

    0 of 303

{{% lectures/result %}}

The line demands exactly one birth date, and
none of our
patients can supply it.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
line <- list(box = "Patient.birthDate", fewest = 1, most = 1)
line$written <- paste0(line$fewest, "..", line$most)
with_birth_date <- sum(kept[, "Birth date"])
with_birth_date
```

    [1] 0

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This pair of numbers is the **cardinality** of a box. "0..\*" means any number
of times, and "0..0" means do not send it.

A profile also says which list of codes a box takes, and how binding that list
is, which is called its
[binding strength](https://hl7.org/fhir/R4/terminologies.html).

{{% lectures/table %}}
<div class="table-scroll">

| Strength   | What the sender may do                                  |
|:-----------|:--------------------------------------------------------|
| required   | Use a code from the list                                |
| extensible | Use the list if a code fits, else another code or words |
| preferred  | The list is advised, anything is allowed                |
| example    | The list only shows the kind of thing meant             |

</div>
<!--slot-->
The four strengths, from strict to hardly a rule at all.
{{% /lectures/table %}}

In the base standard the list for what was measured has the loosest strength,
example. That is why "Cholesterol" with no code at all was lawful. Our profile
makes its list required.

A profile can also mark a box **must support**, perhaps the most misread words
in the trade. They sound like "must be filled in". They mean that software must
be able to do something sensible with the box, and the profile has to say what,
for instance store it, show it or pass it on. So a birth date can be optional
and still must support. Nobody is forced to have one, and a screen that is told
to show it may not leave it out.

Where the form has no box for something, each piece has a spare slot, and a
profile may say what goes in it. Such an addition is an **extension**, and it
carries a public web address that says what it means. Profiles, code lists and
examples for one purpose are bound into one book, an **implementation guide**.

{{% lectures/deeper %}}
What a profile may not do
<!--slot-->

A profile cannot loosen a base rule: a box that must appear once stays that
way. It cannot invent a new box, only declare an extension. And it cannot
change what a record means from outside, because a receiver must be able to
read a record safely without knowing the profile. If something was not done, or
did not happen, the record itself has to say so. A receiver should also not
reject a record merely because it carries an extension.

A profile can split a repeated box into named places, which FHIR calls
**slicing**. A blood pressure has a repeated box for its parts, and a profile
can demand one upper and one lower number in it.

A machine reads a profile as a FHIR resource of its own, a
"StructureDefinition", which may list only the changes and leave software to
work out the rest. The details are in the
[profiling page of R4](https://hl7.org/fhir/R4/profiling.html).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
observations <- function(f) {
  Filter(function(r) r$resourceType == "Observation", f)
}
every <- function(f, test) all(vapply(observations(f), test, TRUE))
agreed <- c("2093-3", "8480-6", "8867-4")
promises <- list(
  "Sex" = function(f) !is.null(f[[1]]$gender),
  "Birth date" = function(f)
    !is.null(f[[1]]$birthDate) || !is.null(f[[1]]$`_birthDate`),
  "A value for each" = function(f)
    every(f, function(o) !is.null(o$valueQuantity$value)),
  "A unit for each" = function(f)
    every(f, function(o) !is.null(o$valueQuantity$code)),
  "A day for each" = function(f)
    every(f, function(o) !is.null(o$effectiveDateTime) ||
            !is.null(o$`_effectiveDateTime`)),
  "An agreed code" = function(f)
    every(f, function(o) o$code$coding[[1]]$code %in% agreed))
check <- function(these) {
  sapply(promises, function(p) vapply(these, p, TRUE))
}
kept <- check(folders)
colSums(kept)
```

                 Sex       Birth date A value for each  A unit for each 
                 303                0              303              303 
      A day for each   An agreed code 
                   0              303 

``` r
n_ours <- sum(rowSums(kept) == length(promises))
n_ours
```

    [1] 0

``` r
library(ggplot2)
counts <- data.frame(
  promise = factor(names(promises), rev(names(promises))),
  patients = colSums(kept))
ggplot(counts, aes(patients, promise)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = patients), hjust = -0.2) +
  scale_x_continuous(limits = c(0, 360), breaks = 0:3 * 100) +
  labs(x = "Patients who keep the promise", y = NULL)
```

{{% lectures/then %}}
What does the line "Patient.birthDate 1..1" promise?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Filling the box with unknown

Our doctor has a fix. "The checker wants a birth date. Give it one."

The records officer will not invent a birthday. But FHIR lets a box say why it
is empty, which it calls a **data absent reason**. Here is the piece for our
patient after the repair, with the long web address of the extension cut to its
last part.

    {
     "resourceType": "Patient",
     "gender": "male",
     "_birthDate": {
      "extension": [
       {
        "url": "data-absent-reason",
        "valueCode": "unknown"
       }
      ]
     }
    }

The birth date box is now filled, with the word "unknown". We do the same for
the day of every measurement, 1,212 entries in all, and check again.

{{% lectures/keynumber %}}
303
<!--slot-->

patients pass our profile after the repair. Before it,
none did. Not one fact was added.

{{% /lectures/keynumber %}}
<figure id="fig-turn">
<img src="figures/fig-turn-1.svg" alt="Two columns of boxes for one patient. Before the repair four boxes hold a fact and four are empty, and the record fails. After it the four empty boxes say unknown, and the record passes." loading="lazy">
<figcaption>Figure 2: The patient who travelled, before and after. The verdict changes; what we know about him does not.</figcaption>
</figure>

<a href="#fig-turn" class="quarto-xref">Figure 2</a> shows what the repair did for him. Of the 8 things our
profile asks about him, the sheet answered 4 before the repair and
answers 4 after it. Every box now has something written in it, which
is all that the profile could ask for.

The word does add a little, because a reader now knows that the gap was not lost
on the way. It gives nobody a birthday. A record is **valid** when it keeps the
rules. Whether it is **useful** depends on what the person reading it has to
decide.

People disagree about the cure. Some make an important box compulsory and insist
on a reason when it is empty, so that silence is never ambiguous. Others leave
it optional, mark it must support and let it be missing, on the ground that
compulsory boxes breed filler.

{{% lectures/takeaway %}}

All 303 patients pass our profile once 1,212 boxes say
unknown, and not one fact was added to get them through. A pass shows that the
form was kept, and only the reader can tell whether it holds enough.

{{% /lectures/takeaway %}}

FHIR can also be more exact than our one word about why a box is empty.

{{% lectures/deeper %}}
Which kind of nothing?
<!--slot-->

FHIR R4 lists these reasons in a code list of its own. Some that a clinic is
likely to need:

<div class="table-scroll">

| Code           | In plain words                |
|:---------------|:------------------------------|
| not-asked      | Nobody put the question       |
| asked-unknown  | Asked, and they did not know  |
| asked-declined | Asked, and they would not say |
| masked         | Held back, for privacy say    |
| not-performed  | The test was not done         |
| unsupported    | The source could not hold it  |

</div>

The list has 15 codes. For a sheet with no column for a
birthday, "unsupported" may be the most honest; "unknown" says less. A
measurement result has a box of its own for the reason, and a result may carry
a value or a reason, never both. Other boxes use the extension shown above.

{{% lectures/code %}}

``` r
reasons <- c("unknown", "asked-unknown", "temp-unknown",
  "not-asked", "asked-declined", "masked", "not-applicable",
  "unsupported", "as-text", "error", "not-a-number",
  "negative-infinity", "positive-infinity", "not-performed",
  "not-permitted")
length(reasons)
```

    [1] 15

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
why <- list(url = paste0("http://hl7.org/fhir/StructureDefinition/",
                         "data-absent-reason"),
            valueCode = "unknown")
unknown <- list(extension = list(why))
repair <- function(f) lapply(f, function(r) {
  if (r$resourceType == "Patient") r$`_birthDate` <- unknown
  if (r$resourceType == "Observation") {
    r$`_effectiveDateTime` <- unknown
  }
  r
})
repaired <- lapply(folders, repair)
kept_after <- check(repaired)
n_after <- sum(rowSums(kept_after) == length(promises))
n_after
```

    [1] 303

``` r
gaps <- sum(vapply(unlist(repaired, recursive = FALSE), function(r)
  !is.null(r$`_birthDate`) || !is.null(r$`_effectiveDateTime`), TRUE))
gaps
```

    [1] 1212

``` r
shown <- repaired[[1]][[1]][c("resourceType", "gender", "_birthDate")]
# On the page the long address is cut to its last part.
shown$`_birthDate`$extension[[1]]$url <- "data-absent-reason"
```

``` r
p <- heart[1, ]
asked <- c("Sex", "Birth date", "Cholesterol", "its day",
           "Pressure", "its day", "Heart rate", "its day")
before <- c("male", "empty", paste(p$chol, "mg/dL"), "empty",
            paste(p$trestbps, "mm Hg"), "empty",
            paste(p$thalach, "/min"), "empty")
after <- sub("empty", "unknown", before)
answered <- sum(before != "empty")
tiles <- data.frame(
  column = rep(1:2, each = length(asked) + 1),
  row = rep(seq_len(length(asked) + 1), 2),
  text = c(before, "fails", after, "passes"))
tiles$kind <- ifelse(tiles$text %in% c("empty", "unknown"),
                     tiles$text, "fact")
tiles$kind[tiles$row > length(asked)] <- "verdict"
ggplot(tiles, aes(column, row)) +
  geom_tile(aes(fill = kind, linetype = kind), width = 0.94,
            height = 0.84, colour = "#484d54") +
  geom_text(aes(label = text,
    fontface = ifelse(kind == "verdict", "bold", "plain"))) +
  scale_fill_manual(values = c(fact = "#cfe7e9", empty = "white",
    unknown = "#f3dfc1", verdict = "white"), guide = "none") +
  scale_linetype_manual(values = c(fact = "solid", empty = "dashed",
    unknown = "solid", verdict = "blank"), guide = "none") +
  scale_x_continuous(breaks = 1:2, position = "top",
    labels = c("As the sheet is", "After the repair")) +
  scale_y_reverse(breaks = seq_along(asked), labels = asked) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank())
```

{{% lectures/then %}}
Which kind of nothing?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What a stranger needs at night

Others have already argued about what a profile should demand. The **International Patient Summary** is a short summary meant for
unplanned care, above all abroad, where the doctor has never met you. HL7, the
body that publishes FHIR, has written an implementation guide for it.[^4] A
paper on the standard behind it calls its set of data "minimal and
non-exhaustive",[^5] meaning a floor on which others may build.

In version 1.1 of the guide (2022), and still in 2.0.1 (2026), a summary must
give the patient's name and birth date, together with problems, allergies and
medicines. Test results, vaccinations, operations and devices are recommended.
Vital signs, such as blood pressure, are optional. The doctor on duty in the
other town is the kind of reader it has in mind.

{{% lectures/table %}}
<div class="table-scroll">

| Part                          | The guide   | Our folder           |
|:------------------------------|:------------|:---------------------|
| Name, birth date              | required    | none                 |
| Allergies, medicines          | required    | not recorded         |
| Problems                      | required    | narrowed artery, 138 |
| Test results                  | recommended | cholesterol, 303     |
| Vaccines, operations, devices | recommended | none written down    |
| Vital signs                   | optional    | pressure, heart rate |

</div>
<!--slot-->
Little of an emergency summary could come from our sheet. Numbers are patients.
{{% /lectures/table %}}

A required part may not simply be left out. If there is nothing to put in it,
the summary must say so, and say which nothing. "This patient has no allergy"
means that somebody asked, and our sheet records no such question. Writing
"none" where nobody asked is the most dangerous shortcut in this chapter, since
a doctor may act on it. The narrowed arteries, too, were found in the 1980s,
and a summary is about what matters now.

{{% lectures/code %}}

``` r
in_folder <- c(problem = sum(heart$disease),
               cholesterol = sum(!is.na(heart$chol)))
in_folder
```

        problem cholesterol 
            138         303 

{{% /lectures/code %}}

## One country's boxes

Countries write profiles as well. In Indonesia, a circular of the Ministry of
Health of 4 May 2023 asks health facilities to keep electronic records that can
exchange with the national platform, SATUSEHAT, using FHIR. The platform's
public page on patients, as we read it in December 2026, adds extensions, among
them codes for the village and neighbourhood where a patient lives. It also
says that what is compulsory is settled by the guide for each kind of
use.[^6]

{{% lectures/deeper %}}
What developers asked about
<!--slot-->

A study published later, in 2025, read six weeks of a public chat group of the
platform's developers, from December 2022. Of 107 messages about
trouble, 61 concerned the server, 37
turning their own data into standard codes, and 9 choosing
the right profile.[^7] It counts what one group asked about, not what
was wrong in any record.

{{% /lectures/deeper %}}

## Two numbers on one line

"So what do we do before the next one goes?" the doctor asks.

We start from a guide that exists, the national one first, and narrow it. Beside
each compulsory box we write who will read it and why. We test with the official
validator on real records from the other side, and we report passes together with
boxes that say "unknown". Our own trial is small, on a research sheet, with our
own profile and a handful of rules.

The doctor takes back the sheet with "flawless" written across it, crosses the
word out and writes underneath, "303 pass.
1,212 boxes say unknown."

[^1]: HL7 International (2019). *FHIR Release 4 (version 4.0.1):
    Conformance Rules*. <https://hl7.org/fhir/R4/conformance-rules.html>

[^2]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which has its
    own column codes.

[^3]: This material contains content from LOINC (<https://loinc.org>).
    LOINC is copyright Regenstrief Institute, Inc. and the Logical Observation
    Identifiers Names and Codes (LOINC) Committee and is available at no cost
    under the license at <https://loinc.org/license>. LOINC is a registered
    United States trademark of Regenstrief Institute, Inc.

[^4]: HL7 International (2022). *International Patient Summary
    Implementation Guide*, version 1.1.0.
    <https://hl7.org/fhir/uv/ips/STU1.1/ipsStructure.html>

[^5]: Kay S, Cangioli G, Nusbaum M (2020). The International Patient Summary
    Standard and the Extensibility Requirement. *Studies in Health Technology
    and Informatics*, 273, 54-62. <https://doi.org/10.3233/SHTI200615>

[^6]: Ministry of Health of Indonesia. *SATUSEHAT Platform
    documentation: Patient*, read in December 2026.
    <https://satusehat.kemkes.go.id/platform/docs/id/fhir/resources/patient/>

[^7]: Heryawan L, Mori Y, Yamamoto G, et al. (2025). Fast Healthcare
    Interoperability Resources (FHIR)-Based Interoperability Design in
    Indonesia: Content Analysis of Developer Hub's Social Networking Service.
    *JMIR Formative Research*, 9, e51270. <https://doi.org/10.2196/51270>
