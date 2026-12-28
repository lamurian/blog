---
title: Lost in Translation
description: >-
  Our chest pain is turned into a standard code and back again, and some of it
  does not return. A map between two code lists needs a note on how well each
  line fits, a count of what fell off, and somebody who answers for it.
date: 2023-07-01T00:00:00.000Z
weight: 130
tags:
  - interoperability
  - code-mapping
  - r
params:
  kind: lecture
---


"They want the rest," says the doctor, holding a message from the other town.
"In SNOMED CT, and this morning if we can."

Our folder holds 303 patients, seen at the Cleveland Clinic in the 1980s and
published without their names.[^1] One of them
fell ill in the other town, as [the first
chapter](/lectures/interoperability/information/) tells, and the doctor on duty
there is still looking after him. His line is real.

**SNOMED CT**, the Systematized Nomenclature of Medicine Clinical Terms, is [a
very large list of medical ideas in which each has its own
number](/lectures/interoperability/terminology/). The records officer, who minds
our files, sends nothing yet. "There and back on my own desk
first," they say. "If it comes home the same, you may post it."

## There, and not quite back

Our folder writes chest pain as a number from 0 to 3, which our code book turns
into words. They are no chest pain, atypical angina, pain that is not angina and
typical angina. *Angina* is the pain of a heart that gets too little blood,
typical when it has all the usual marks and atypical when it has only some.

The second line of the folder is a man of 37 whose pain is not
angina. Our short list from SNOMED CT has no entry that says exactly this. The
nearest honest one is plain "chest pain".

    line 2, a man of 37
    we wrote   cp 2
    it means   pain, not angina
    sent as    SNOMED CT 29857009
               "Chest pain"
    back as    typical angina?
           or  atypical angina?
           or  pain, not angina?

On the way home there are three places to put him. SNOMED CT files angina as a
kind of chest pain. So typical angina, atypical angina and pain that is not
angina all fit, and the code no longer says which he had.

A cook would recognise the trouble. Indonesian has one word for rice in the field
(*padi*), another for the raw grain (*beras*) and a third for rice on the plate
(*nasi*). Send *nasi* into English as "rice" and back, and the translator must
guess among three.

The records officer's first idea is to read the translation table backwards. We
sent only one kind of pain as "chest pain", so "chest pain" must mean that one.
All 303 lines come home unchanged, and the doctor reaches for the stamp.

"Wait," says the records officer. Suppose a hurried colleague elsewhere writes
only "chest pain" about typical angina. Read backwards, our table announces that
it is not angina.

We need a table that says which code stands for which, and how well it does so.
Such a table is a **map**, or mapping. First we had better be sure what our own
numbers mean.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")    # our copy
theirs <- read.csv("../../data/cleveland.csv") # the original
terms <- read.csv("../files/terms.csv", colClasses = "character")
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0

# our code book for chest pain
pain <- c("0" = "no chest pain", "1" = "atypical angina",
          "2" = "pain, not angina", "3" = "typical angina")
# the standard code each kind is sent as
sent <- c("0" = "84387000", "1" = "371807002",
          "2" = "29857009", "3" = "429559004")
word <- setNames(terms$display, terms$code)
```

``` r
him <- 2
ours <- as.character(heart$cp[him])
kinds <- pain[c("3", "1", "2")] # all three are chest pain
journey <- c(
  sprintf("line %d, a man of %d", him, heart$age[him]),
  paste("we wrote   cp", ours),
  paste("it means  ", pain[[ours]]),
  paste("sent as    SNOMED CT", sent[[ours]]),
  sprintf("           \"%s\"", word[[sent[[ours]]]]),
  paste0(c("back as    ", "       or  ", "       or  "),
         kinds, "?"))
```

``` r
home <- setNames(names(sent), sent) # the table, turned round
back_again <- home[sent[as.character(heart$cp)]]
sum(back_again == heart$cp)
```

    [1] 303

``` r
# a record from elsewhere that says only "chest pain"
pain[[home[["29857009"]]]]
```

    [1] "pain, not angina"

{{% /lectures/code %}}

## Reading the map off two files

[Connected Is Not Understood](/lectures/interoperability/levels/) paired our
folder, line by line, with the original, which uses other numbers. With pairs in
hand nobody has to guess a map, because we can read it off.

{{% lectures/walkthrough id="1" %}}
Which of their numbers is which of ours?
<!--slot-->

1.  We wrote 0, no chest pain, on 143 lines. All say 4 in theirs.

    our 0 = their 4

2.  We wrote 1, atypical angina, on 50 lines. All say 2.

    our 1 = their 2

3.  We wrote 2, pain that is not angina, on 87 lines. All say 3.

    our 2 = their 3

4.  We wrote 3, typical angina, on 23 lines. All say 1.

    our 3 = their 1

{{% lectures/result %}}

The map is 0 to 4, 1 to 2, 2 to 3 and 3 to 1, with no exception in
303 lines.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
key <- c("age", "sex", "trestbps", "chol", "thalach", "oldpeak")
both <- merge(heart, theirs, by = key,
              suffixes = c("_ours", "_theirs"))
nrow(both)
```

    [1] 303

``` r
crossing <- table(ours = both$cp_ours, theirs = both$cp_theirs)
crossing
```

        theirs
    ours   1   2   3   4
       0   0   0   0 143
       1   0  50   0   0
       2   0   0  87   0
       3  23   0   0   0

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We were lucky to hold two files about the same people. Usually there are only two
code books, which somebody must read, asking when one is vague.

The diagnosis behaves differently. The original writes 0 for no heart disease
and 1 to 4 for disease. Our copy says yes or no, once [its reversed
label](/lectures/biostatistics/independence/) is turned the right way round.

Their 0 becomes our no, on 165 lines. Their 1, 2, 3 and 4 all
become our yes, on 138 lines. On the way back only a no is certain. A yes
returns as "1, 2, 3 or 4, take your pick". A map has a direction, and the way
back needs checking on its own.

{{% lectures/deeper %}}
The other coded facts, mapped the same way
<!--slot-->

Every coded column of our copy can be read off the same pairs. A blank in the
original shows as NA.

Each row of each table has a single filled cell. In words: the resting tracing
goes 0 to 2, 1 to 0 and 2 to 1. The exercise tracing goes 0 to 3, 1 to 2 and 2
to 1. The other heart test goes 1 to 6, 2 to 3, 3 to 7, and our 0 to their blank.
The number of vessels keeps 0 to 3, and our 4 goes to their blank.

{{% lectures/code %}}

``` r
for (v in c("restecg", "slope", "thal", "ca")) {
  print(table(ours = both[[paste0(v, "_ours")]],
              theirs = both[[paste0(v, "_theirs")]],
              useNA = "ifany", dnn = c(paste("our", v), "theirs")))
}
```

               theirs
    our restecg   0   1   2
              0   0   0 147
              1 152   0   0
              2   0   4   0
             theirs
    our slope   1   2   3
            0   0   0  21
            1   0 140   0
            2 142   0   0
            theirs
    our thal   3   6   7 <NA>
           0   0   0   0    2
           1   0  18   0    0
           2 166   0   0    0
           3   0   0 117    0
          theirs
    our ca   0   1   2   3 <NA>
         0 175   0   0   0    0
         1   0  65   0   0    0
         2   0   0  38   0    0
         3   0   0   0  20    0
         4   0   0   0   0    5

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# their number against our yes or no
table(theirs = both$num, ours = ifelse(both$disease, "yes", "no"))
```

          ours
    theirs  no yes
         0 165   0
         1   0  54
         2   0  36
         3   0  35
         4   0  13

{{% lectures/then %}}
The other coded facts, mapped the same way
{{% /lectures/then %}}
{{% /lectures/code %}}

## A column for how well

Beside each line of the map goes one word. **Equal**
means that both say the same. **Wider** means that the code we send to covers
more than we meant, and **narrower** that it covers less. **Related** means that
they overlap and neither holds the other. **None** means there is nothing to send
to.

Measurements need a second list, **LOINC** (Logical Observation Identifiers Names
and Codes), which [names tests](/lectures/interoperability/laboratory/). Here are
six lines of the clinic's map. The last, ST depression, is a dip in the heart's
electrical tracing during exercise.

{{% lectures/table id="tbl-map" %}}

<div class="table-scroll">

| We have            | Goes out as    | How well |
|:-------------------|:---------------|:---------|
| Cholesterol        | cholesterol    | equal    |
| Typical angina     | typical angina | equal    |
| Pain, not angina   | chest pain     | wider    |
| Highest heart rate | heart rate     | wider    |
| No chest pain      | asymptomatic   | related  |
| ST depression      | (no code)      | none     |

</div>

<!--slot-->
Table 1: Six lines of the map. The word on the right describes the code we send to.
{{% /lectures/table %}}

Take the heart rate in <a href="#tbl-map" class="quarto-xref">Table 1</a>. Ours is the highest reached in an exercise test,
and the standard code says only "heart rate". "Our code is narrower" and "the
standard is wider" are one fact in opposite words. So the top of the column has
to say which code the word describes, and here it is the one we send to.

"Asymptomatic" means without any symptom, and we only said that the chest did
not hurt. For pain that is not angina there is a tempting code, "non-cardiac chest
pain". It is wrong, since pain can come from the heart and still not be angina. A
wider code says less than we know. A wrongly narrow one says something we never
found.

**FHIR**, Fast Healthcare Interoperability Resources, a standard for [sharing
records in small pieces](/lectures/interoperability/resources/), calls such a
table a **ConceptMap**. In its release R4 (2019) "wider" describes the code
mapped to, as here. R5 (2023) spells it out as "source is narrower than target".
A map also runs one way, so the reverse cannot be taken for granted.[^2]

{{% lectures/deeper %}}
The whole map, and the words FHIR uses
<!--slot-->

Sex goes out as the two words that FHIR uses for it, though the study did not say
what it asked. Age is a number of years, from which no birth date can be made, so
the birth date is sent as unknown.[^3]

<div class="table-scroll">

| We have                | Code                | How well |
|:-----------------------|:--------------------|:---------|
| Cholesterol            | LOINC 2093-3        | equal    |
| Blood pressure at rest | LOINC 8480-6        | equal    |
| Highest heart rate     | LOINC 8867-4        | wider    |
| ST depression          | no code             | none     |
| Typical angina         | SNOMED CT 429559004 | equal    |
| Atypical angina        | SNOMED CT 371807002 | equal    |
| Pain, not angina       | SNOMED CT 29857009  | wider    |
| No chest pain          | SNOMED CT 84387000  | related  |
| Heart disease          | SNOMED CT 53741008  | related  |
| Female, male           | FHIR female, male   | equal    |
| Age                    | no code             | none     |

</div>

Cholesterol travels with the unit mg/dL, blood pressure with mm&#91;Hg&#93; and heart
rate with /min. The words "at rest" do not travel with the blood pressure code.
For ST depression the clinic keeps its own code and its words.

The five words used here line up with those of FHIR roughly, not exactly.

<div class="table-scroll">

| Here     | R4                  | R5                             |
|:---------|:--------------------|:-------------------------------|
| equal    | equivalent          | equivalent                     |
| wider    | wider               | source is narrower than target |
| narrower | narrower            | source is broader than target  |
| related  | related to, inexact | related to                     |
| none     | unmatched           | marked as having no map        |

</div>

R4 asks for a written comment whenever a line is narrower or inexact. It also lets
a map say what to do with a code that has no line at all, for example to give all
of them one fixed code. That is convenient, and a fine way to turn "we do not
know" into a diagnosis.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
line <- function(ours, system, code, fit) {
  data.frame(ours, system, code, fit)
}
map <- rbind(
  line("Cholesterol", "LOINC", "2093-3", "equal"),
  line("Blood pressure at rest", "LOINC", "8480-6", "equal"),
  line("Highest heart rate", "LOINC", "8867-4", "wider"),
  line("ST depression", "", "", "none"),
  line("Typical angina", "SNOMED CT", "429559004", "equal"),
  line("Atypical angina", "SNOMED CT", "371807002", "equal"),
  line("Pain, not angina", "SNOMED CT", "29857009", "wider"),
  line("No chest pain", "SNOMED CT", "84387000", "related"),
  line("Heart disease", "SNOMED CT", "53741008", "related"),
  line("Female, male", "FHIR", "female, male", "equal"),
  line("Age", "", "", "none"))
map$says <- unname(word[map$code])
map[, c("ours", "code", "fit")]
```

                         ours         code     fit
    1             Cholesterol       2093-3   equal
    2  Blood pressure at rest       8480-6   equal
    3      Highest heart rate       8867-4   wider
    4           ST depression                 none
    5          Typical angina    429559004   equal
    6         Atypical angina    371807002   equal
    7        Pain, not angina     29857009   wider
    8           No chest pain     84387000 related
    9           Heart disease     53741008 related
    10           Female, male female, male   equal
    11                    Age                 none

{{% /lectures/code %}}

## How much comes home

Now the whole folder makes the trip, still on the records officer's desk. We judge strictly. A
value comes back as it left only when its line in the map says equal.

<figure id="fig-home">
<img src="figures/fig-home-1.svg" alt="Seven horizontal bars out of 303. Sex, cholesterol and blood pressure come back in all. Chest pain in 73. Highest heart rate, ST depression and heart disease in none." loading="lazy">
<figcaption>Figure 1: How many of 303 lines come back as they left, fact by fact.</figcaption>
</figure>

In <a href="#fig-home" class="quarto-xref">Figure 1</a> blood pressure is full only because we let the words "at rest"
slip. Chest pain returns for typical and atypical angina alone.

The other three bars are empty. ST depression has no code here. The diagnosis
goes out as "coronary arteriosclerosis", hardening of the heart's arteries, which
is only related to what the study meant, a vessel narrowed by more than half. The
map has no line at all for "no disease".

{{% lectures/keynumber %}}
87 of 303
<!--slot-->

lines left as pain that is not angina and arrived as "chest pain", which fits
three kinds.

{{% /lectures/keynumber %}}

People can disagree here. A kinder judge would say that "asymptomatic", asked
about chest pain, can only mean our 0, and count
216 lines home. That holds while the
reader knows what the question was. The strict judge asks who will know in five
years.

We can give up translating backwards and keep what we had. A FHIR record can
carry several codes for one value, and the words as written, so the standard code
can go beside our own and spare anybody from translating backwards.

    chest pain, line 2
    standard  SNOMED CT 29857009
              "Chest pain"
    fit       wider
    ours      cp 2
              pain, not angina
    book      our copy's code book

{{% lectures/takeaway %}}

No line of the 303 came home with all seven facts intact, so our own code and
words travel beside the standard code.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
fit_of <- setNames(map$fit, map$ours)
kind <- c("No chest pain", "Atypical angina",
          "Pain, not angina", "Typical angina")
trip <- data.frame(
  "Sex" = rep(fit_of[["Female, male"]], nrow(heart)),
  "Cholesterol" = fit_of[["Cholesterol"]],
  "Blood pressure" = fit_of[["Blood pressure at rest"]],
  "Chest pain" = unname(fit_of[kind[heart$cp + 1]]),
  "Highest heart rate" = fit_of[["Highest heart rate"]],
  "ST depression" = fit_of[["ST depression"]],
  # the map has no line for "no disease"
  "Heart disease" = ifelse(heart$disease,
                           fit_of[["Heart disease"]], "none"),
  check.names = FALSE)
whole <- colSums(trip == "equal")
whole
```

                   Sex        Cholesterol     Blood pressure         Chest pain 
                   303                303                303                 73 
    Highest heart rate      ST depression      Heart disease 
                     0                  0                  0 

``` r
sum(rowSums(trip != "equal") == 0) # patients wholly home
```

    [1] 0

``` r
library(ggplot2)
bars <- data.frame(
  fact = factor(names(whole), levels = rev(names(whole))),
  home = unname(whole))
ggplot(bars, aes(y = fact)) +
  geom_col(aes(x = nrow(heart)), width = 0.6, fill = "grey88") +
  geom_col(aes(x = home), width = 0.6, fill = "#0f7981") +
  geom_text(aes(x = nrow(heart), label = home), hjust = -0.25) +
  scale_x_continuous(limits = c(0, 1.17 * nrow(heart)),
                     breaks = c(0, 100, 200, 300)) +
  labs(x = "Lines back as they left", y = NULL) +
  theme(panel.grid.major.y = element_blank())
```

``` r
beside <- c(
  "chest pain, line 2",
  paste("standard  SNOMED CT", sent[["2"]]),
  paste("          \"Chest pain\""),
  "fit       wider",
  "ours      cp 2",
  paste("         ", pain[["2"]]),
  "book      our copy's code book")
```

{{% /lectures/code %}}

## Lines that fall off

Our copy also holds values that the code book does not allow. The number of main
heart vessels seen on X-ray should be 0 to 3, and 5 lines
say 4. Another heart test should be 1 to 3, and 2 lines
say 0. In the original all these places are blank.

Somebody writes a map from the code book, with lines for the allowed values and
no others, and joins it to the patients' table. A join, unless told otherwise,
keeps only the rows that find a partner.

{{% lectures/walkthrough id="2" %}}
How many lines fall off the map?
<!--slot-->

1.  Put the folder through the map of the other heart test.

    303 lines in, 301 out

2.  Put what is left through the map of the vessels.

    301 lines in, 296 out

3.  Give each map one more line, which says "not recorded".

    303 lines in, 303 out

{{% lectures/result %}}

A map with no line for a blank lost 7 lines, and
no program said a word.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
thal_map <- data.frame(thal = 1:3, result = c(
  "fixed defect", "normal", "reversible defect"))
ca_map <- data.frame(ca = 0:3, vessels = 0:3)

after_thal <- merge(heart, thal_map)
after_both <- merge(after_thal, ca_map)
c(nrow(heart), nrow(after_thal), nrow(after_both))
```

    [1] 303 301 296

``` r
# the same, with a line for what was not recorded
thal_all <- rbind(thal_map, data.frame(
  thal = 0, result = "not recorded"))
ca_all <- rbind(ca_map, data.frame(ca = 4, vessels = NA))
kept <- merge(merge(heart, thal_all), ca_all)
nrow(kept)
```

    [1] 303

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Copying a strange number straight across is no better. It reports four vessels on
5 lines, a number the book does not have, and lifts the
average from 0.67 to
0.73.

A map also belongs to one code list. The study's three other hospitals use the
original numbers.

Put their 617 patients through the map written for our copy, and chest pain goes
wrong for every one. 352 have a 4, which our book does not list, so they
at least cause a fuss. The other 265 glide through with another kind of
pain.

{{% lectures/code %}}

``` r
hosp <- read.csv("../../data/hospitals.csv")
nrow(hosp)
```

    [1] 617

``` r
table(hosp$cp, useNA = "ifany")
```

      1   2   3   4 
     23 124 118 352 

``` r
unlisted <- sum(!(hosp$cp %in% 0:3))  # our book has no 4
quiet <- sum(hosp$cp %in% 1:3)        # ours has these, wrongly
c(unlisted, quiet)
```

    [1] 352 265

{{% /lectures/code %}}

## Two coders, two answers

One might expect trained coders to agree. In a study of 2007, three coding companies were given
319 items from research forms and asked for SNOMED CT codes. All
three chose the same main concept for 33 items in 100, two of the
three for 44, and for 23 no two agreed.[^4]
It is one study, of forms and not patients' notes, on a much older SNOMED CT.
Still, choosing a code takes judgement.

So two people should map on their own and a third settle the differences. The US
National Library of Medicine builds its map from SNOMED CT to the American form
of [the International Classification of
Diseases](/lectures/interoperability/classification/) in that way.[^5] The reason
for each hard line should be written down.

Maps grow old, because code lists bring out new versions and retire codes. So a
map carries the versions of both lists, a date, and the name of somebody who
answers for it. Ours uses SNOMED CT of July 2026 and LOINC 2.83.

## A list for one question

"Enough translating," says the doctor. "How many of them had angina?" That
depends on which codes count. A list of codes chosen for one purpose is a **value
set**.[^6]

{{% lectures/table id="tbl-sets" %}}

<div class="table-scroll">

| Question        | Codes that count            | Lines |
|:----------------|:----------------------------|------:|
| Typical angina? | typical angina only         |    23 |
| Any angina?     | angina and its kinds        |    73 |
| Any chest pain? | chest pain and all under it |   160 |

</div>

<!--slot-->
Table 2: The same records and three lists of codes give three counts.
{{% /lectures/table %}}

All three counts in <a href="#tbl-sets" class="quarto-xref">Table 2</a> are right, and none means much without its list.

{{% lectures/code %}}

``` r
# what was sent for each line, then three lists of codes
code <- sent[as.character(heart$cp)]
typical <- "429559004"
angina <- terms$code[terms$code == "194828000" |
                     grepl("194828000", terms$parent)]
chest <- c("29857009", "274668005", angina)
counts <- sapply(list(typical, angina, chest),
                 function(set) sum(code %in% set))
counts
```

    [1]  23  73 160

{{% /lectures/code %}}

## The sheet the doctor signs

Before the first real sending, the records officer writes the rules for it on one
sheet.

- Read both code books, and test them on records you know.
- Say how well each line fits, and which way the word points.
- Keep the original code and words beside the new code.
- Count lines in and out, and list values that had no line.
- Have a second person map the hard lines, and record why.
- Put versions, a date and an owner on the map.
- Send a sample there and back first.

At the foot go the two versions, the date and the owner, which is the records
officer's own job. One folder cannot say how often real maps lose things, so the
sheet promises nothing about that. The doctor reads it to the end, notes that no
line falls off any more, and says, "The codes fit." Then the doctor signs.

[^1]: Janosi A, Steinbrunn W, Pfisterer M, Detrano R (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The original code
    book is its file `heart-disease.names`. Our own copy is the widely shared
    `heart.csv`, which has other codes.

[^2]: HL7 International. FHIR R4 (4.0.1, 2019), "ConceptMap",
    <https://hl7.org/fhir/R4/conceptmap.html>, and FHIR R5 (5.0.0, 2023), "Concept
    Map Relationship",
    <https://hl7.org/fhir/R5/valueset-concept-map-relationship.html>.

[^3]: SNOMED CT is copyright SNOMED International, and its use in a system
    needs a licence, free in member countries. This material contains content
    from LOINC (<https://loinc.org>). LOINC is copyright Regenstrief Institute,
    Inc. and the Logical Observation Identifiers Names and Codes (LOINC)
    Committee and is available at no cost under the license at
    <https://loinc.org/license>. LOINC is a registered United States trademark of
    Regenstrief Institute, Inc.

[^4]: Andrews JE, Richesson RL, Krischer J (2007). Variation of SNOMED CT
    coding of clinical research concepts among coding experts. *Journal of the
    American Medical Informatics Association*, 14(4), 497-506.
    <https://doi.org/10.1197/jamia.M2372>

[^5]: National Library of Medicine. *SNOMED CT to ICD-10-CM Map*.
    <https://www.nlm.nih.gov/research/umls/mapping_projects/snomedct_to_icd10cm.html>

[^6]: HL7 International. FHIR R4 (4.0.1, 2019), "ValueSet".
    <https://hl7.org/fhir/R4/valueset.html>
