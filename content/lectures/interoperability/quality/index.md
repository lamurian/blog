---
title: Good Enough for What?
description: >-
  A statistician says the data are bad, and the records officer asks what for.
  We put three questions to 920 patients in four hospitals, and find records
  that can answer one research question and cannot answer another.
date: 2023-08-12T00:00:00.000Z
weight: 160
tags:
  - data-quality
  - provenance
  - interoperability
  - r
math: true
params:
  kind: lecture
---


The doctor has a plan: lay the records of four hospitals side by side and see
what they say about heart disease. The statistician has had a first look.

"The data are bad," says the statistician.

The records officer does not look up. "For what?"

Take one value. The patient whose record travelled, the first of our folder,
reached 150 heartbeats a minute in an exercise test, where a person
works harder and harder while the heart is watched.

A doctor in the room would have needed little more, having seen the effort and
asked what he had taken that morning. Somebody who reads "150" years
later, to study many patients at once, has neither. The full study had places for
the kind of exercise test and for medicines that slow the heart. The widely used
short version, with 14 items for each patient, has dropped them.[^1]

The number is the same, and the job is new. So can data collected
for care answer a question for research?

{{% lectures/code %}}

``` r
places <- c(cleveland = "Cleveland", budapest = "Budapest",
            switzerland = "Switzerland",
            longbeach = "Long Beach")
heart <- read.csv("../../data/heart.csv")
original <- read.csv("../../data/cleveland.csv")
others <- read.csv("../../data/hospitals.csv")
all4 <- rbind(data.frame(hospital = "cleveland", original),
              others)
all4$hospital <- factor(all4$hospital, levels = names(places))
table(all4$hospital)
```

      cleveland    budapest switzerland   longbeach 
            303         294         123         200 

``` r
n_at <- table(all4$hospital)
# the first patient of our folder, and his row in the original
him <- heart[1, ]
his <- subset(original, age == him$age & chol == him$chol &
                trestbps == him$trestbps)
```

{{% /lectures/code %}}

## One mark out of a hundred

The doctor likes a number, and asks for a mark out of 100 for each hospital's
data. We have 920 patients, examined in the 1980s:
303 from Cleveland (our folder, in its original codes),
294 from Budapest, 200 from Long Beach in
California and 123 from two university hospitals in
Switzerland, counted here as one. Each has the same 14 places to fill.

The obvious mark is the number of places in every hundred that have something in
them.

Switzerland gets 84, although every one of its
places for cholesterol, a fat carried in the blood, holds a zero. No living
person has a cholesterol of 0.

Budapest gets 81, and most of its empty places
belong to just three items: a count of blood vessels, a scan and a detail of the
heart tracing. A study that needs none of the three would not miss them.

The mark has failed. It counts a zero as an answer, and it cannot say which item
is at fault, or whether you need that item at all.

{{% lectures/code %}}

``` r
items <- names(original)
filled <- !is.na(all4[, items])
score <- tapply(rowMeans(filled), all4$hospital, mean)
round(100 * score, 1)
```

      cleveland    budapest switzerland   longbeach 
           99.9        81.0        84.1        75.1 

``` r
empty <- colSums(!filled[all4$hospital == "budapest", ])
sort(empty, decreasing = TRUE)[1:3]
```

       ca  thal slope 
      291   266   190 

``` r
sum(empty)
```

    [1] 782

{{% /lectures/code %}}

## Three questions for every value

Instead of one mark, put three plain questions to each item.

**Is it written the agreed way?** His chest pain stands as 3 in our copy
of the folder and as 1 in the original file. Both mean the typical pain
of a heart short of blood, each by its own list of codes. A 0 would pass in our
copy and be refused in the original. This is **conformance**: the value keeps to
the agreed kind, format and list.

**Is it there?** The Swiss zeros stand where no number is, and
so do 49 zeros
in Long Beach. We count them as empty. This is **completeness**.

**Can it be true?** One patient in Long Beach has a blood pressure at rest of 0.
The place is filled, with a number, as agreed. It still cannot be. This is
**plausibility**: the value is believable, by itself and beside the others.

The three words come from a paper of 2016 that set out to settle what people mean
when they complain about data.[^2] None of them promises that a value is true:
it can pass all three and belong to
[somebody else](/lectures/interoperability/structure/).

{{% lectures/deeper %}}
Other ways to cut quality
<!--slot-->

An earlier review of research that reused health records found five dimensions:
completeness, correctness, concordance (do two records of the same thing
agree?), plausibility and currency (is it recent enough?). Its authors argue
that only correctness, completeness and currency are basic, and that the other
two stand in for them when truth cannot be checked directly.[^3]

The 2016 framework also separates two ways of checking. *Verification* tests the
data against expectations from inside: the code book, local knowledge, what is
impossible. *Validation* compares them with an outside source that people trust.
Everything on this page is verification. We have no outside source that could
tell us whether any patient's value is right.

{{% /lectures/deeper %}}

## Write the questions down as rules

A **rule** is a sentence that a computer can test on every patient, with a yes or
a no. Writing one forces a decision, such as what counts as possible, that each
reader otherwise takes silently.

We write eight. Among them: every code is on its list, blood pressure is from 50
to 300 (in millimetres of mercury, the usual unit), and no patient's row is an
exact copy of another. One concerns ST depression, a dip in one stretch of the
heart tracing during exercise, measured in millimetres: it must not be below 0.

A rule about what is possible judges only what was written, and leaves blanks to
the rules about what is known. Each rule gets a traffic light at each hospital:
all pass, few fail (at most 5 in 100), or many fail.

<figure id="fig-lights">
<img src="figures/fig-lights-1.svg" alt="A grid of eight rules by four hospitals. Codes on the list pass everywhere. Cholesterol is known for all in Cleveland, 92% in Budapest, 0% in Switzerland and 72% in Long Beach. Vessels are known for 98% in Cleveland and 1%, 4% and 1% elsewhere. ST dip not below 0 fails for many in Switzerland. The other rules pass or fail for few, except heart rate known in Long Beach, 73%." loading="lazy">
<figcaption>Figure 1: Eight rules at four hospitals. Each tile gives the share of patients that passes, and says it in words.</figcaption>
</figure>

In <a href="#fig-lights" class="quarto-xref">Figure 1</a> the codes pass everywhere, while blanks and zeros gather in certain
items at certain hospitals. Read along a row to see where a question that needs
that item can be asked. This grades no hospital.

"Fail" means that the rule did not hold, which is less than "wrong". ST
depression is below 0 for
11 patients
in Switzerland. The documentation describes the item as depression during
exercise compared with rest. A value below 0 would be a stretch of the tracing
that rose instead, and nothing there forbids it. Our rule was surer than we had
any right to be. The light means: ask.

{{% lectures/code %}}

``` r
listed <- list(sex = 0:1, cp = 1:4, fbs = 0:1, restecg = 0:2,
               exang = 0:1, slope = 1:3, ca = 0:3,
               thal = c(3, 6, 7), num = 0:4)
on_list <- function(d) {
  ok <- mapply(function(x, allowed) is.na(x) | x %in% allowed,
               d[names(listed)], listed)
  rowSums(!ok) == 0
}
usual <- function(age) 208 - 0.7 * age # usual highest rate
rules <- list(
  codes = on_list,
  cholesterol = function(d) !is.na(d$chol) & d$chol > 0,
  heart_rate = function(d) !is.na(d$thalach),
  vessels = function(d) !is.na(d$ca),
  pressure = function(d) d$trestbps >= 50 & d$trestbps <= 300,
  st_dip = function(d) d$oldpeak >= 0,
  age_fit = function(d) d$thalach <= usual(d$age) + 20,
  no_copy = function(d)
    !(duplicated(d) | duplicated(d, fromLast = TRUE)))
# TRUE: holds. FALSE: fails. NA: nothing written to judge.
passed <- sapply(rules, function(rule) rule(all4))
share <- apply(passed, 2, function(x)
  tapply(x, all4$hospital, mean, na.rm = TRUE))
t(round(100 * share, 1))
```

                cleveland budapest switzerland longbeach
    codes           100.0    100.0       100.0     100.0
    cholesterol     100.0     92.2         0.0      72.0
    heart_rate      100.0     99.7        99.2      73.5
    vessels          98.7      1.0         4.1       1.0
    pressure        100.0    100.0       100.0      99.3
    st_dip          100.0    100.0        90.6      99.3
    age_fit          99.7    100.0       100.0     100.0
    no_copy         100.0     99.3       100.0      99.0

``` r
library(ggplot2)
light <- function(x) {
  ifelse(x == 1, "all pass",
         ifelse(x >= 0.95, "few fail", "many fail"))
}
shown <- c(codes = "Codes on\nthe list",
  cholesterol = "Cholesterol\nknown",
  heart_rate = "Heart rate\nknown", vessels = "Vessels\nknown",
  pressure = "Pressure\npossible",
  st_dip = "ST dip not\nbelow 0",
  age_fit = "Heart rate\nfits age", no_copy = "No copied\nrow")
tiles <- expand.grid(hospital = names(places),
                     rule = names(rules),
                     stringsAsFactors = FALSE)
tiles$share <- share[cbind(tiles$hospital, tiles$rule)]
tiles$light <- light(tiles$share)
ggplot(tiles, aes(factor(hospital, names(places)),
                  factor(rule, rev(names(rules))))) +
  geom_tile(aes(fill = light), colour = "white",
            linewidth = 1.5) +
  geom_text(aes(label = paste0(pct(share), "\n", light),
                colour = light), lineheight = 0.9) +
  scale_fill_manual(values = c("all pass" = "#dadbdb",
    "few fail" = "#f4e3cc", "many fail" = "#8a4b00"),
    guide = "none") +
  scale_colour_manual(values = c("all pass" = "#161c26",
    "few fail" = "#161c26", "many fail" = "white"),
    guide = "none") +
  scale_x_discrete(position = "top", labels = places,
                   expand = c(0, 0)) +
  scale_y_discrete(labels = shown, expand = c(0, 0)) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank(),
        plot.margin = margin(6, 6, 6, 0))
```

{{% /lectures/code %}}

## Possible alone, odd together

One rule looks at two values at once, because each can be fine by itself.

{{% lectures/walkthrough id="1" %}}
Can a heart rate of 195 be right at 54?
<!--slot-->

1.  Each value alone is unremarkable. Ages here run from
    28 to 77, and the fastest heart made
    202 beats.

2.  A rule of thumb for healthy adults gives the usual highest rate at an age:
    208, less 0.7 for each year.[^4]

    208 - 0.7 × 54 = 170

3.  People differ, so our rule allows 20 beats more.

    170 + 20 = 190

{{% lectures/result %}}

195 is above 190: ask. It may well be
right. A rule of thumb about other people cannot say that it is not.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{limit} = 208 - 0.7 \times \text{age} + 20$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
flagged <- which(!passed[, "age_fit"])
odd <- all4[flagged[1], c("hospital", "age", "thalach")]
odd
```

         hospital age thalach
    189 cleveland  54     195

``` r
c(usual = usual(odd$age), limit = usual(odd$age) + 20)
```

    usual limit 
    170.2 190.2 

``` r
range(all4$age)
```

    [1] 28 77

``` r
range(all4$thalach, na.rm = TRUE)
```

    [1]  60 202

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The limit is our choice, and it decides how much work follows. Another rule of
thumb, 220 minus the age with no margin, would flag
87 patients, and ours flags
only 1. Write the limits down before looking. We picked our margin
with the data open in front of us, which is the wrong way round.

{{% lectures/deeper %}}
The decisions hidden in eight rules
<!--slot-->

We treat a cholesterol of 0 as empty and a blood pressure of 0 as impossible.
The first is a habit of writing: a whole hospital has it. The second occurs once,
and might be a slip worth asking about. A different choice moves a patient from
one rule to another, so write it down with the rule. The 2016 paper counts
unwanted copies of a row under plausibility.

The rule of thumb comes from healthy adults, and these patients had been sent for
heart tests. It is a reason to look, and no more. Here is how
the margin changes the number of patients flagged.

{{% lectures/table %}}
<div class="table-scroll">

| Margin in beats | Patients flagged |
|----------------:|-----------------:|
|              10 |               14 |
|              20 |                1 |
|              30 |                0 |

</div>
<!--slot-->
A wider margin, a shorter list.
{{% /lectures/table %}}
{{% lectures/code %}}

``` r
margin <- c(10, 20, 30)
flags_at <- sapply(margin, function(m)
  sum(all4$thalach > usual(all4$age) + m, na.rm = TRUE))
data.frame(margin, flagged = flags_at)
```

      margin flagged
    1     10      14
    2     20       1
    3     30       0

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## A blank that nobody forgot

The vessel count is the number of main heart vessels, 0 to 3, that showed up on
a moving X-ray picture. It is blank for
291 of
294 patients in Budapest, about as often in Long Beach and in
Switzerland, and for 4 of
303 in Cleveland.

It is hard to believe that three hospitals mislaid nearly all of one item. The
likely story is that nobody looked: one hospital did this examination as a matter
of course, and the others did not. The documentation does not say. If that is
right, the blank tells us about the care, and asking the typist would be useless.
And a formula that needs this count cannot
[travel to those hospitals](/lectures/statistics/selection/).

Everybody has a heart rate, yet only 865 of the
920 records hold a highest one. In Long Beach, 53
patients lack it together with resting blood pressure and two other exercise
results. Blanks that travel in company suggest one cause, which the file does not
name.

{{% lectures/deeper %}}
A blank that is a habit
<!--slot-->

Besides the depth of the dip, the form records its slope: whether that stretch
of the tracing runs up, flat or down.

Among patients with no dip at all, the slope is blank for
188 of
189 in Budapest and for
0 of
99 in Cleveland. It looks as if
Budapest wrote a slope only when there was a dip. We infer that from the pattern,
and no document says it. The same empty place can mean "not looked at" in one
building and "nothing to describe" in another.

{{% lectures/code %}}

``` r
zero <- all4$oldpeak == 0 & !is.na(all4$oldpeak)
two <- all4$hospital %in% c("cleveland", "budapest")
table(droplevels(all4$hospital[zero & two]),
      slope_blank = is.na(all4$slope[zero & two]))
```

               slope_blank
                FALSE TRUE
      cleveland    99    0
      budapest      1  188

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
lb <- all4[all4$hospital == "longbeach", ]
test <- c("trestbps", "thalach", "exang", "oldpeak")
all_blank <- rowSums(is.na(lb[, test])) == length(test)
sum(all_blank)
```

    [1] 53

``` r
sum(!is.na(all4$thalach))
```

    [1] 865

{{% lectures/then %}}
A blank that is a habit
{{% /lectures/then %}}
{{% /lectures/code %}}

## One question yes, another no

Now put two research questions to the same records. How many patients had heart
disease, meaning a main heart vessel narrowed by more than half on an X-ray taken
with dye? And does cholesterol go with disease?

{{% lectures/walkthrough id="2" %}}
How many patients can help with each question?
<!--slot-->

1.  The first question needs one item, the diagnosis. Nobody lacks it.

    303 + 294 + 123 + 200 = 920

2.  The second needs the diagnosis and a cholesterol that was measured. Blanks and
    zeros drop out.

    303 + 271 + 0 + 144 = 718

3.  Each sum runs Cleveland, Budapest, Switzerland, Long Beach. The third place
    falls from 123 to 0.

{{% lectures/result %}}

920 patients for the first question, 718 for the second, and
nobody from Switzerland.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
has_disease <- !is.na(all4$num)
has_chol <- !is.na(all4$chol) & all4$chol > 0
a <- table(all4$hospital[has_disease])
b <- table(all4$hospital[has_disease & has_chol])
rbind(disease = a, disease_and_cholesterol = b)
```

                            cleveland budapest switzerland longbeach
    disease                       303      294         123       200
    disease_and_cholesterol       303      271           0       144

``` r
sum(a)
```

    [1] 920

``` r
sum(b)
```

    [1] 718

``` r
sum(all4$num > 0)
```

    [1] 509

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
<figure id="fig-two">
<img src="figures/fig-two-1.svg" alt="Two sets of four horizontal bars. To count disease: Cleveland 303, Budapest 294, Switzerland 123, Long Beach 200. To compare with cholesterol: Cleveland 303, Budapest 271, Switzerland 0, Long Beach 144." loading="lazy">
<figcaption>Figure 2: Patients that each question can use. Asking about cholesterol loses all of Switzerland.</figcaption>
</figure>
{{% lectures/keynumber %}}
718
<!--slot-->

of the 920 patients can help to ask whether cholesterol goes with
disease. All 920 can help to count disease.

{{% /lectures/keynumber %}}

This is **fitness for use**: data are good enough, or not, for a stated job. A
guide of 2017 for researchers calls data complete when there are enough of them
for the task at hand, and sets no pass mark.[^5] Sensible people
disagree: some experts who reviewed it disliked tying quality to the task, and
another wanted it tied more firmly.

Even the easy question has limits. 509 of the 920
patients had disease, but all had been sent for that X-ray, called an
angiogram.[^6] This says nothing about people in the street, and records
from the 1980s say little about patients today.

{{% lectures/takeaway %}}

Before you ask whether data are good, say which question they have to answer.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
asked <- c("Question 1: count disease",
           "Question 2: add cholesterol")
usable <- data.frame(
  place = factor(rep(places, 2), levels = rev(places)),
  question = rep(asked, each = 4),
  n = c(as.vector(a), as.vector(b)))
ggplot(usable, aes(n, place)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = n), hjust = -0.2) +
  scale_x_continuous(limits = c(0, 350),
                     breaks = c(0, 100, 200, 300)) +
  facet_wrap(~question, ncol = 1) +
  labs(x = "Patients", y = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## Rules that run every night

For care, the same rules can catch a value while somebody still remembers it. On
Monday you can ask for this:

- rules with limits agreed beforehand, run every night;
- a short list for a named person, such as the records officer;
- each doubt sent back soon to whoever typed the value, as a question;
- the value kept and marked, never deleted or silently corrected.

Short matters. We leave known blanks to a monthly count, and list only the codes
and the rules about what is possible.

That turns 886 lines, which nobody would read, into
18, which one person can. Here are four.

{{% lectures/table %}}
<div class="table-scroll">

| Where       | Written             | Question              |
|:------------|:--------------------|:----------------------|
| Long Beach  | Blood pressure 0    | Was it measured?      |
| Switzerland | ST depression -2.6  | Did the line rise?    |
| Cleveland   | 195 beats at age 54 | Could you confirm it? |
| Budapest    | Two rows alike      | One person or two?    |

</div>
<!--slot-->
Four lines of a morning list, put as questions.
{{% /lectures/table %}}

Nobody can answer these now. In your clinic somebody can, if asked this week, and
in a friendly way: a typist who is scolded for blanks learns to fill them, with
anything. Two rows alike may well be
[two different people](/lectures/interoperability/identity/), and a value that
has been deleted can no longer be asked about.
[Checks on the form itself](/lectures/community-epidemiology/fieldwork/) catch some of this
even earlier.

{{% lectures/code %}}

``` r
failed <- !passed & !is.na(passed)
doubt <- c("codes", "pressure", "st_dip", "age_fit",
           "no_copy")
sum(failed)            # every failed rule
```

    [1] 886

``` r
sum(failed[, doubt])   # what a person can act on
```

    [1] 18

``` r
all4$to_ask <- rowSums(failed[, doubt]) > 0 # mark, keep all
table(all4$hospital, to_ask = all4$to_ask)
```

                 to_ask
                  FALSE TRUE
      cleveland     302    1
      budapest      292    2
      switzerland   112   11
      longbeach     196    4

{{% /lectures/code %}}

## What the rules cannot see

All codes passed, including every Budapest diagnosis. Yet the documentation of
the data counts five degrees of disease there, from none (0) to the worst (4).

The file we use holds 188 zeros, 106 ones and
nothing higher. The ones are as many as the four degrees together, so it looks
as if somebody folded them into one. A 1 is on the list, so the rule was
content. The article of 1989 also speaks of 425 patients in
Budapest, where the file holds 294. Neither need be a
mistake. Somebody made these choices, and we found no note of who, or why.

Such a note is called **provenance**: where a value came from, what was done to
it, when and by whom. Here is one for a mark we might make tonight (date and
author invented).

{{% lectures/table %}}
<div class="table-scroll">

| Question           | Note                         |
|:-------------------|:-----------------------------|
| What changed?      | A Swiss cholesterol          |
| From what to what? | 0 to empty, "zero in source" |
| When?              | 12 August 2023, at night     |
| Who?               | The records officer's rule   |

</div>
<!--slot-->
A provenance note answers four questions.
{{% /lectures/table %}}

FHIR (Fast Healthcare Interoperability Resources), the standard that
[cuts records into small pieces](/lectures/interoperability/resources/), has a
piece for this, called Provenance.[^7] With it, a poor decision can be
undone.

{{% lectures/deeper %}}
The same note as a FHIR resource
<!--slot-->

In FHIR R4 (version 4.0.1, 2019) a Provenance says what it is about (`target`),
when it was written down (`recorded`) and who took part (`agent`). It can also
say what was done and from which source. In that version the resource is marked
for trial use, so it may still change.

    {
     "resourceType": "Provenance",
     "target": [
      {
       "reference": "Observation/7"
      }
     ],
     "recorded":
      "2023-08-12T02:00:00Z",
     "activity": {
      "text": "0 made empty"
     },
     "agent": [
      {
       "who": {
        "display": "officer"
       }
      }
     ],
     "entity": [
      {
       "role": "source",
       "what": {
        "display": "hospitals.csv"
       }
      }
     ]
    }

The address `Observation/7` is invented, and stands for the one cholesterol value
that the note is about.

{{% lectures/code %}}

``` r
note <- list(
  resourceType = "Provenance",
  target = list(list(reference = "Observation/7")),
  recorded = "2023-08-12T02:00:00Z",
  activity = list(text = "0 made empty"),
  agent = list(list(
    who = list(display = "officer"))),
  entity = list(list(role = "source",
    what = list(display = "hospitals.csv"))))
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# counts as printed in the documentation of the data
documented <- c(188, 37, 26, 28, 15)
in_file <- table(factor(
  others$num[others$hospital == "budapest"], levels = 0:4))
rbind(documented, in_file)
```

                 0   1  2  3  4
    documented 188  37 26 28 15
    in_file    188 106  0  0  0

``` r
paper <- 425 # Budapest patients in the 1989 article
```

{{% lectures/then %}}
The same note as a FHIR resource
{{% /lectures/then %}}
{{% /lectures/code %}}

## Good enough for one question

"So are the data bad?" the doctor asks.

"Which question?" says the statistician, who has been listening after all.

Data collected for care can answer a research question if the items it needs are
written the agreed way, are there, and can be true, and if the patients are the
ones the question is about. Ours can count disease in 920 records of
people who had an angiogram. They cannot say anything about cholesterol in Switzerland.
No rule here can say that a single value is true.

The doctor has stopped listening at "count disease". "Good enough for one
question, then, and four hospitals have it. Get their patients, and we will
count."

"They may not send us their patients," says the records officer. Can hospitals
answer one question together without sharing a single one? That is
[Four Hospitals, One Question](/lectures/interoperability/common-model/).

[^1]: Janosi A, Steinbrunn W, Pfisterer M, Detrano R (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. CC BY 4.0. What we say about its items,
    codes and counts comes from the description that travels with it, the file
    `heart-disease.names`.

[^2]: Kahn MG, Callahan TJ, Barnard J, et al. (2016). A harmonized data
    quality assessment terminology and framework for the secondary use of
    electronic health record data. *eGEMs*, 4(1), 18.
    <https://doi.org/10.13063/2327-9214.1244>

[^3]: Weiskopf NG, Weng C (2013). Methods and dimensions of electronic
    health record data quality assessment: enabling reuse for clinical research.
    *Journal of the American Medical Informatics Association*, 20(1), 144-151.
    <https://doi.org/10.1136/amiajnl-2011-000681>

[^4]: Tanaka H, Monahan KD, Seals DR (2001). Age-predicted maximal heart
    rate revisited. *Journal of the American College of Cardiology*, 37(1),
    153-156. <https://doi.org/10.1016/S0735-1097(00)01054-8>. We read the
    abstract.

[^5]: Weiskopf NG, Bakken S, Hripcsak G, Weng C (2017). A data quality
    assessment guideline for electronic health record data reuse. *eGEMs*, 5(1),
    14. <https://doi.org/10.5334/egems.218>

[^6]: Detrano R, Janosi A, Steinbrunn W, et al. (1989). International
    application of a new probability algorithm for the diagnosis of coronary
    artery disease. *The American Journal of Cardiology*, 64(5), 304-310.
    <https://doi.org/10.1016/0002-9149(89)90524-9>. We read the abstract.

[^7]: HL7 International (2019). *FHIR Release 4, version 4.0.1: Resource
    Provenance*. <https://hl7.org/fhir/R4/provenance.html>
