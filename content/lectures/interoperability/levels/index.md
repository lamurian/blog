---
title: Connected Is Not Understood
description: >-
  Our file reaches another hospital and opens at once, and every patient's chest
  pain comes out wrong there. Four questions separate a transfer that worked
  from a record that is understood.
date: 2023-02-11T00:00:00.000Z
weight: 30
tags:
  - interoperability
  - semantic-interoperability
  - r
params:
  kind: lecture
---


Our folder opens at the first click in the other town, and soon afterwards the
doctor on duty there is on the telephone.

At our heart clinic, where you are the newcomer, one of the patients in the folder
[has fallen ill over there](/lectures/interoperability/information/). Our doctor
has sent all 303 lines of the folder. Only the patient's own line was needed,
but the doctor wanted it there at once and the folder is one file. These lines carry no names. A clinic with living patients
should send only what is needed about the one person.

"I am looking at the patient you sent," says the doctor on duty.
"His chest pain is not angina. His tracing at rest is normal. He has heart disease. And one of your
numbers is not in my book."

Our doctor has the same line open. "He had typical angina," the doctor says. "His
tracing suggests a thickened heart wall. And he had no disease."

*Angina* is the pain of a heart that gets too little blood, typical when it has
all the usual marks and atypical when it has only some. The tracing is a
recording of the heart's electricity. Nobody really
telephoned, but the line they are arguing over is a real one.

## Sending it again does not help

The first suspect is the wire. The records
officer, who has charge of the clinic's files, compares what left with what
arrived and finds the same lines with the same characters. They send it again, and
the other town reads the same wrong things.

So the wire did its job. Much of our folder is written in **codes**, small
numbers that stand for words. A **code book** says which number stands for what,
and [our sheet does not carry one](/lectures/interoperability/information/). The
doctor on duty has a code book too, and it may not match ours.

## The same patients, written twice

In our story that hospital codes its records as the original study did. Our folder
is a widely shared copy of the study's data. The original is public too, with its
code book,[^1] so we can lay the two side by side.

First we need to know which line is which person, and neither file has names. So
we pair lines that agree on six things, which are age, sex, blood pressure,
cholesterol, highest heart rate in an exercise test and one measure from the
tracing in that test.

Every one of our 303 lines finds a partner.[^2] One man's line
appears twice in our copy, so they stand for 302 people.
Here is the patient on the telephone as each file writes him, fourteen facts with
commas between, seven to a row.

    ours    63,1,3,145,233,1,0
    theirs  63,1,1,145,233,1,2

    ours    150,0,2.3,0,0,1,1
    theirs  150,0,2.3,3,0,6,0

The first two facts match, as do the fourth and fifth, his blood pressure and
cholesterol. The third, the kind of chest pain, differs, and so do several
further along, down to the last, which is the diagnosis.

To find out whether he is an exception, we count how often the two files write the
same thing, leaving out the six facts used for pairing, which agree by design.

<figure id="fig-agree">
<img src="figures/fig-agree-1.svg" alt="Six horizontal bars. High blood sugar and chest pain on exercise are written the same in 303 of 303 lines. Kind of chest pain, resting tracing, exercise tracing and diagnosis are written the same in 0 of 303." loading="lazy">
<figcaption>Figure 1: Two facts that took no part in the pairing agree for every line. Four coded facts agree for none.</figcaption>
</figure>

The two full bars in <a href="#fig-agree" class="quarto-xref">Figure 1</a> say that we paired the right people, and the four
empty ones say that something systematic happened.

{{% lectures/deeper %}}
How the pairing was made, and the line that appears twice
<!--slot-->

The pairing is safe only if no two patients of the original share all six facts.
None do. So each of our lines can find one partner at most, and all
303 found one.

The repeated line belongs to a man of 38, who is
in the original once. One line of the original has no partner in our copy: a
woman of 60 with heart disease. We do not know how the one
replaced the other. Counting lines would never show it, since both files have
303.

A fifth coded fact, the result of another heart test, also has other numbers in
the two files, which agree in 0 lines. It is tangled up with
[blank values](/lectures/interoperability/mapping/), and we leave it aside here.

{{% lectures/code %}}

``` r
anyDuplicated(theirs[key]) # 0: no two share all six
```

    [1] 0

``` r
heart[duplicated(heart) | duplicated(heart, fromLast = TRUE), key]
```

        age sex trestbps chol thalach oldpeak
    164  38   1      138  175     173       0
    165  38   1      138  175     173       0

``` r
found <- do.call(paste, theirs[key]) %in%
  do.call(paste, heart[key])
theirs[!found, c(key, "num")]
```

        age sex trestbps chol thalach oldpeak num
    185  60   0      158  305     161       0   1

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")    # our copy
theirs <- read.csv("../../data/cleveland.csv") # the original
nrow(heart)
```

    [1] 303

``` r
nrow(theirs)
```

    [1] 303

``` r
key <- c("age", "sex", "trestbps", "chol", "thalach", "oldpeak")
both <- merge(heart, theirs, by = key,
              suffixes = c("_ours", "_theirs"))
nrow(both)
```

    [1] 303

``` r
nrow(unique(heart))
```

    [1] 302

``` r
him <- 1 # his row in our copy
same <- do.call(paste, theirs[key]) == do.call(paste, heart[him, key])
facts_of <- function(who, row, which) {
  sprintf("%-7s %s", who, paste(row[which], collapse = ","))
}
lines <- c(facts_of("ours", heart[him, ], 1:7),
           facts_of("theirs", theirs[same, ], 1:7), "",
           facts_of("ours", heart[him, ], 8:14),
           facts_of("theirs", theirs[same, ], 8:14))
```

``` r
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
both$disease <- both$target == 0
agree <- c(
  "High blood sugar" = sum(both$fbs_ours == both$fbs_theirs),
  "Pain on exercise" = sum(both$exang_ours == both$exang_theirs),
  "Kind of chest pain" = sum(both$cp_ours == both$cp_theirs),
  "Resting tracing" = sum(both$restecg_ours == both$restecg_theirs),
  "Exercise tracing" = sum(both$slope_ours == both$slope_theirs),
  "Diagnosis" = sum(both$target == (both$num > 0))
)
agree
```

      High blood sugar   Pain on exercise Kind of chest pain    Resting tracing 
                   303                303                  0                  0 
      Exercise tracing          Diagnosis 
                     0                  0 

``` r
library(ggplot2)
bars <- data.frame(
  fact = factor(names(agree), levels = rev(names(agree))),
  same = unname(agree)
)
ggplot(bars, aes(same, fact)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = same), hjust = -0.2) +
  scale_x_continuous(limits = c(0, 1.18 * nrow(both)),
                     breaks = c(0, 100, 200, 300)) +
  labs(x = "Lines written the same", y = NULL)
```

{{% lectures/then %}}
How the pairing was made, and the line that appears twice
{{% /lectures/then %}}
{{% /lectures/code %}}

## Another code book

"Every chest pain is wrong," says the doctor. To see how, follow each patient
from the number in our folder to the number in theirs.

<figure id="fig-cross">
<img src="figures/fig-cross-1.svg" alt="Four lines join the codes of our file, on the left, to those of the original, on the right. No chest pain goes from 0 to 4, 143 patients. Atypical angina from 1 to 2, 50. Pain that is not angina from 2 to 3, 87. Typical angina from 3 to 1, 23. No line is flat." loading="lazy">
<figcaption>Figure 2: The same patients, the same kind of pain, two numbers. A flat line would mean that both files write the same number.</figcaption>
</figure>

In <a href="#fig-cross" class="quarto-xref">Figure 2</a> our 0 is their 4, our 1 their 2, our 2 their 3 and our 3 their 1,
without one exception. A typing mistake hits a line here and there, so this is a
second code book, followed faithfully.

The other doctor reads our numbers with that book. So his typical angina becomes
pain that is not angina, our atypical angina becomes typical, and our largest
group, the patients with no chest pain, carries a 0 that their book does not have
at all.

{{% lectures/table id="tbl-him" %}}

<div class="table-scroll">

|                  | Written | We mean        | They read    |
|:-----------------|--------:|:---------------|:-------------|
| Blood pressure   |     145 | 145            | 145          |
| Chest pain       |       3 | typical angina | not angina   |
| Resting tracing  |       0 | thick wall     | normal       |
| Exercise tracing |       0 | downwards      | no such code |
| Heart disease    |       1 | no             | yes          |

</div>

<!--slot-->
Table 1: One line of our file, read with two code books.
{{% /lectures/table %}}

In <a href="#tbl-him" class="quarto-xref">Table 1</a> the blood pressure arrives whole, since both books count it in the
same unit, an agreement that happened to hold. "Thick wall" means signs that the
heart's main pumping chamber has grown thicker. "Downwards" is how one stretch of
the tracing ran as he exercised.

The last row is the worst. In our copy a 1 means *no* disease, and in the
original anything above 0 means disease. Our copy writes the diagnosis backwards
in all 303 lines, as the
[statistics course found](/lectures/biostatistics/independence/). Read as written,
the sick and the well change places.

{{% lectures/code %}}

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

``` r
pairs <- subset(as.data.frame(crossing), Freq > 0)
pairs$from <- as.numeric(as.character(pairs$ours))
pairs$to <- as.numeric(as.character(pairs$theirs))
kind <- c("no pain", "atypical", "not angina", "typical")
pairs$kind <- kind[pairs$from + 1]
# each count stands near the left end, before any lines cross
pairs$y <- pairs$from + 0.15 * (pairs$to - pairs$from)
ggplot(pairs) +
  geom_segment(aes(x = 0, xend = 1, y = from, yend = to),
               colour = "#0f7981", linewidth = 1) +
  geom_point(aes(0, from), size = 3) +
  geom_point(aes(1, to), size = 3) +
  geom_text(aes(-0.06, from, label = paste0(kind, "  ", from)),
            hjust = 1) +
  geom_text(aes(1.06, to, label = paste0(to, "  ", kind)),
            hjust = 0) +
  geom_label(aes(0.15, y, label = Freq), linewidth = 0,
             fill = "#fafaf8") +
  annotate("text", x = c(0, 1), y = -0.8, fontface = "bold",
           label = c("our file", "theirs")) +
  scale_x_continuous(limits = c(-0.75, 1.75)) +
  scale_y_reverse(limits = c(4.3, -1)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
our_book <- list(
  cp = c("0" = "no chest pain", "1" = "atypical angina",
         "2" = "not angina", "3" = "typical angina"),
  restecg = c("0" = "thick wall", "1" = "normal",
              "2" = "abnormal wave"),
  slope = c("0" = "downwards", "1" = "flat", "2" = "upwards"),
  target = c("0" = "yes", "1" = "no")) # reversed in our copy
their_book <- list(
  cp = c("1" = "typical angina", "2" = "atypical angina",
         "3" = "not angina", "4" = "no chest pain"),
  restecg = c("0" = "normal", "1" = "abnormal wave",
              "2" = "thick wall"),
  slope = c("1" = "upwards", "2" = "flat", "3" = "downwards"),
  target = c("0" = "no", "1" = "yes"))
read_with <- function(book, row) {
  sapply(names(book), function(v) {
    word <- unname(book[[v]][as.character(row[[v]])])
    if (is.na(word)) "no such code" else word
  })
}
read_with(our_book, heart[him, ])
```

                  cp          restecg            slope           target 
    "typical angina"     "thick wall"      "downwards"             "no" 

``` r
read_with(their_book, heart[him, ])
```

                cp        restecg          slope         target 
      "not angina"       "normal" "no such code"          "yes" 

{{% /lectures/code %}}

## No program complained

In both files the codes are tidy small whole numbers, and our software read both
without one warning.

{{% lectures/keynumber %}}
0 of 303
<!--slot-->

lines in which the two files write the same number for the kind of chest pain.
Both files open without an error.

{{% /lectures/keynumber %}}

Perhaps the other hospital only needs a program that checks every number against
the list in its code book, and we can work out how far that gets.

{{% lectures/walkthrough id="1" %}}
How many patients would a check of the allowed numbers stop?
<!--slot-->

1.  Their book allows 1 to 4 for chest pain. Our 0 is not on the list.

    143 stopped, 160 pass

2.  For the resting tracing both books use 0, 1 and 2.

    0 stopped, 303 pass

3.  For the exercise tracing they use 1 to 3, so our 0 is stopped again.

    21 stopped, 282 pass

4.  Count the patients whom no check stops at all.

    150 of 303

{{% lectures/result %}}

150 patients pass every check, and all three of their
codes mean something else over there.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
coded <- c("cp", "restecg", "slope")
unknown <- sapply(coded, function(v) {
  !(heart[[v]] %in% names(their_book[[v]]))
})
colSums(unknown)
```

         cp restecg   slope 
        143       0      21 

``` r
sum(rowSums(unknown) == 0)
```

    [1] 150

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Such a check is worth having. Here it would have stopped the 0 on his exercise
tracing and passed his chest pain and resting tracing, both wrong. It catches the
impossible, and a possible number with the wrong meaning gets through.

## Four questions for any file that travels

What we are after is [interoperability](/lectures/interoperability/information/),
which means that two systems can exchange information *and use what they
exchanged*.[^3] A letter from abroad has to reach you, open, make sense and be
something you may act on, and we can ask the same of our file.

{{% lectures/table %}}
<div class="table-scroll">

| The question            | Its name       | Our file         |
|:------------------------|:---------------|:-----------------|
| Did it arrive?          | Foundational   | Yes              |
| Can I open it?          | Structural     | Yes              |
| Do I understand it?     | Semantic       | No               |
| May and will we use it? | Organisational | Nobody had asked |

</div>
<!--slot-->
A transfer can pass the first two questions and fail the last two.
{{% /lectures/table %}}

**Foundational** is about moving the thing at all. Counting at both ends helps,
though our copy and the original have the same number of lines, with one woman
missing and one man twice, however that happened.

**Structural** is about the layout, which fact stands where. The original file is
published without a first line of column names. Software that expects one takes
the first patient for the names and reports 302
patients without any warning. Agree on the layout and write it down.

**Semantic**, "to do with meaning", is where our file failed. A shared code book
would have caught it.

**Organisational** is about people and rules. Our file does not say who changed
the codes, or whom to ask when something looks odd. These research records may be
used by anyone who gives credit. A living patient's record needs more:
permission to send it, somebody who answers for it, and a doctor at the other end
willing to rely on it. That takes an agreement between the two places, made
before the first file.

{{% lectures/takeaway %}}

Our folder arrived and opened, yet in 0 of 303 lines did the two files write the
same number for the kind of chest pain. A file can pass the first two questions
and fail the third.

{{% /lectures/takeaway %}}

These four names are those of HIMSS, the Healthcare Information and Management
Systems Society, as the US National Library of Medicine tells them.[^4]
Others differ. The article just quoted says "technical" and "syntactic" for the
first two, and a review reports that the same society once listed only
three.[^5] People still disagree about where one level ends and the next
begins.

{{% lectures/code %}}

``` r
# the original is published without a line of column names
bare <- readLines("../../data/cleveland.csv")[-1]
nrow(read.csv(text = bare)) # read as if it had one
```

    [1] 302

{{% /lectures/code %}}

## Why nobody has simply fixed it

First, there are many right ways to do it. Numbering chest pain from 0 or from 1
is equally sensible.

Second, nobody in particular owns the meaning. When the file is copied, the code
book stays behind on another page or in somebody's head.

Third, the bill and the benefit go to different places. Writing things down
properly is work for the sender, and the receiver gains. Hospitals and suppliers
also have interests of their own, which do not always favour sharing.

Whoever made our copy is not to blame. We do not know who it was or why they
chose other numbers, and the choice may have been perfectly reasonable. What got
lost was the note about it.

## Agreements, and who writes them

Plugs fit sockets because somebody agreed on a shape and wrote it down. A
**standard** is such an agreement, numbered by version and looked after by
someone who can change it. Health has many, one for each kind of problem.

{{% lectures/table %}}
<div class="table-scroll">

| The problem | Who looks after it |
|:-----------------------------------|:-----------------------------------|
| [The shape of what is sent](/lectures/interoperability/messages/) | HL7 (version 2, FHIR) |
| [Scans and other images](/lectures/interoperability/messages/) | DICOM |
| [Naming a disease or finding](/lectures/interoperability/terminology/) | SNOMED International (SNOMED CT) |
| [Naming a test](/lectures/interoperability/laboratory/) | Regenstrief Institute (LOINC) |
| [Sorting diseases to count them](/lectures/interoperability/classification/) | World Health Organization (ICD) |
| [Using standards together](/lectures/interoperability/exchange/) | IHE |

</div>
<!--slot-->
Each problem links to the chapter that teaches it.
{{% /lectures/table %}}

In full, those short names are Health Level Seven, Fast Healthcare
Interoperability Resources, Digital Imaging and Communications in Medicine,
Systematized Nomenclature of Medicine Clinical Terms, Logical Observation
Identifiers Names and Codes, International Classification of Diseases, and
Integrating the Healthcare Enterprise.[^6] You do not need to remember the
long names, but both ends need to use the same standard, in a version they both
know.

{{% lectures/deeper %}}
Versions and years
<!--slot-->

A standard is only useful if both ends say which version they mean. These are the
ones this course leans on, as checked in December 2026.

- FHIR, the newer HL7 standard for sharing records in pieces: release R4
  (version 4.0.1, 2019) is what most use, and R5 came out in March 2023.
- SNOMED CT: its international edition is released every month. Our course
  quotes the edition of July 2026.
- LOINC: version 2.83 on our list.
- ICD: the tenth revision (ICD-10) is still widely met, and the eleventh has been
  officially in effect since 2022.
- DICOM: first published in 1993, and also known as the standard ISO 12052, from
  the International Organization for Standardization.

{{% /lectures/deeper %}}

## Before the next file goes out

None of this needs a standard. **Send the code book with the file**, and say which
version it is. **Send words beside the codes**, so that a wrong reading has
something to bump into. Here he is again, written that way.

    chest pain   3 = typical angina
    rest trace   0 = thick wall
    effort trace 0 = downwards
    disease      1 = no
    code book    our copy, sent along

And **let the receiver read back a patient you both know**, which means that they
say what they see and you say what you meant. One patient tries only the codes
that they happen to have.

{{% lectures/walkthrough id="2" %}}
How many patients must be read back to try every code?
<!--slot-->

1.  Count the codes to be tried: four for chest pain, three for each tracing and
    two for the diagnosis.

    4 + 3 + 3 + 2 = 12

2.  One patient shows one code of each, and chest pain alone needs four
    patients.

3.  An abnormal wave on the resting tracing is rare, so a patient picked blind
    would seldom try that code.

    4 patients of 303

4.  Pick patients for their codes, the rare ones first.

    4 patients

{{% lectures/result %}}

4 well-chosen patients try all 12 codes.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
tested <- c("cp", "restecg", "slope", "target")
has <- sapply(tested, function(v) paste(v, heart[[v]]))
often <- table(has)
left <- names(often)
chosen <- c()
while (length(left) > 0) {
  # an untried code counts for more the rarer it is
  worth <- apply(has, 1, function(x) {
    sum(1 / often[intersect(x, left)])
  })
  best <- which.max(worth)
  chosen <- c(chosen, best)
  left <- setdiff(left, has[best, ])
}
length(often)
```

    [1] 12

``` r
length(chosen)
```

    [1] 4

``` r
min(table(heart$restecg))
```

    [1] 4

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Add the name of somebody who answers when a code looks strange. One pair of files
cannot say how often such things go wrong between real hospitals, but it shows
that "they received it" answers only the first of four questions.

So our doctor sends the code book and the words after the numbers, and asks the
doctor on duty to read the patient back to us.

{{% lectures/code %}}

``` r
facts <- c("chest pain", "rest trace",
           "effort trace", "disease")
codes <- unlist(heart[him, c("cp", "restecg", "slope", "target")])
spelled <- sprintf("%-12s %s = %s", facts, codes,
                   read_with(our_book, heart[him, ]))
spelled <- c(spelled, "code book    our copy, sent along")
```

{{% lectures/then %}}
How many patients must be read back to try every code?
{{% /lectures/then %}}
{{% /lectures/code %}}

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The original code
    book is its file `heart-disease.names`. Our own copy is the widely shared
    `heart.csv`, which has other codes.

[^2]: Detrano R, Janosi A, Steinbrunn W et al. (1989). International
    application of a new probability algorithm for the diagnosis of coronary
    artery disease. *The American Journal of Cardiology*, 64(5), 304-310.
    <https://doi.org/10.1016/0002-9149(89)90524-9>. According to its abstract,
    the 303 patients of Cleveland were having their heart vessels examined with
    X-rays and dye.

[^3]: Lehne M, Sass J, Essenwanger A et al. (2019). Why digital medicine
    depends on interoperability. *npj Digital Medicine*, 2, 79.
    <https://doi.org/10.1038/s41746-019-0158-1>

[^4]: National Library of Medicine. *Health Data Standards and
    Terminologies: A Tutorial*, "Interoperability".
    <https://www.nlm.nih.gov/oet/ed/healthdatastandards/01-300.html>

[^5]: de Mello BH, Rigo SJ, da Costa CA et al. (2022). Semantic
    interoperability in health records standards: a systematic literature review.
    *Health and Technology*, 12(2), 255-272.
    <https://doi.org/10.1007/s12553-022-00639-w>

[^6]: Each organisation's own account, read in December 2026:
    <https://www.dicomstandard.org/about>,
    <https://www.snomed.org/what-is-snomed-ct>,
    <https://www.regenstrief.org/real-world-solutions/loinc/>,
    <https://www.who.int/standards/classifications/classification-of-diseases>,
    <https://www.ihe.net/about_ihe/>, and for HL7 the Library's tutorial,
    <https://www.nlm.nih.gov/oet/ed/healthdatastandards/03-200.html>.
