---
title: What the Folder Does Not Say
description: >-
  A doctor in another town telephones about one of our patients, and we read out
  233. This chapter asks what has to travel with a number before a stranger can
  use it, and what health informatics and interoperability are.
date: 2023-01-14T00:00:00.000Z
weight: 10
tags:
  - health-informatics
  - interoperability
  - r
params:
  kind: lecture
---


You are new at a heart clinic, and the telephone rings. It is the doctor on duty
in another town, where one of our patients has fallen ill far from home and says
that our clinic has a file on him. "What can you tell us?" asks the voice.

The doctor at our clinic wants the record over there now. The doctor opens the
folder, runs a finger along the first row and reads out the first thing that
sounds medical.

"Two hundred and thirty-three."

There is a pause on the line.

"Two hundred and thirty-three *what*?"

The call is our story. The row is real. It belongs to one of 303 patients
examined at the Cleveland Clinic in the 1980s, whose records were published for
research without their names.[^1] The folder on our desk is the clinic's copy
of those records, a table with a row for each patient. The other town will be
treating this patient, and what they do may rest on what we send. Here is
everything the folder holds about him, one row broken in two to fit your screen.

    63,1,3,145,233,1,0,
    150,0,2.3,0,0,1,1

Commas separate the entries. The first is his age, 63, and the
fifth is what the doctor read.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
first_line <- readLines("../../data/heart.csv", n = 2)[2]
first_line
```

    [1] "63,1,3,145,233,1,0,150,0,2.3,0,0,1,1"

{{% /lectures/code %}}

## Two hundred and thirty-three what?

The doctor says it again, more slowly, which does not help. To somebody who
cannot see the folder, 233 could be several things.

{{% lectures/table %}}
<div class="table-scroll">

| 233 could be    | Then it means                 |
|:----------------|:------------------------------|
| His cholesterol | A measurement of his blood    |
| His weight      | 233 pounds, about 106 kg      |
| A room          | Where to find him or his file |
| A bill          | What somebody owes            |

</div>
<!--slot-->
One number, four readings. Our file means the first; the other three are invented.
{{% /lectures/table %}}

"His cholesterol," says the doctor. Cholesterol is a fatty substance carried in
the blood, and this is real progress. The voice still cannot tell in which unit
it was counted, or whether we are reading the right row.

4 of our patients have a cholesterol of exactly 233, and all
4 are men, so the number and the sex together still do not
pick out one of them.

{{% lectures/code %}}

``` r
kilograms <- heart$chol[1] * 0.45359237 # if 233 were pounds
kilograms
```

    [1] 105.687

``` r
same <- subset(heart, chol == 233, select = c(age, sex, chol))
same
```

        age sex chol
    1    63   1  233
    22   44   1  233
    98   52   1  233
    189  50   1  233

{{% /lectures/code %}}

## The number needs a label

A suitcase with no label, going round at an airport, can only be opened and
guessed at. A number needs a label too. It should say *what* was measured, in
which *unit*, on *whom*, *when*, *how* and *by whom*. Here is the label for our
233, written line by line.

{{% lectures/walkthrough id="1" %}}
From 233 to a decision
<!--slot-->

1.  Start with what travels if we do nothing.

    233

2.  Say what was measured, and in which unit: milligrams in each tenth of a litre
    (mg/dL) of serum, the liquid part of blood.

    serum cholesterol 233 mg/dL

3.  Say whose it is. The file has no name and no patient number.

    the man of 63 in row 1

4.  Say when, how and by whom. What we do not know, we write down as unknown.

    Cleveland Clinic, 1980s; day unknown; fasting unknown

5.  Bring in a rule that is nowhere in his row. By a common rule of thumb,
    240 mg/dL or more counts as high.

    240 − 233 = 7

{{% lectures/result %}}

By that rule his cholesterol is not high, by 7 mg/dL. The rule
says nothing more, and in particular nothing about what to do for him.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
value <- heart$chol[1]
limit <- 240 # a common rule of thumb for "high", in mg/dL
value >= limit
```

    [1] FALSE

``` r
limit - value
```

    [1] 7

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

"Fasting" means that nothing was eaten for some hours before blood was taken,
which for several measurements changes the answer. Our table notes that his
fasting blood sugar was raised, but not that the cholesterol came from the same
tube.

The stages have names. The bare 233 is a **datum**, one recorded value, and
the plural is **data**. With enough around it to be understood, it is
**information**. The rule about 240 is **knowledge**, something general
learnt from many people, which lets us act on the information about one.

<figure id="fig-stairs">
<img src="figures/fig-stairs-1.svg" alt="A staircase of three boxes. The lowest, datum, holds only 233. The middle one, information, holds serum cholesterol 233 mg/dL, a man of 63, Cleveland, 1980s, day unknown. The highest, knowledge, holds the rule that 240 or more counts as high." loading="lazy">
<figcaption>Figure 1: The same 233 on three steps. Each step up adds something that was not in the number.</figcaption>
</figure>

The staircase in <a href="#fig-stairs" class="quarto-xref">Figure 1</a> is tidier than life. People argue about where one
step ends and the next begins, and one study collected 130 definitions of the
three words from 45 scholars.[^2] What we can check is what travels with a
number, so that its reader need not ring back and ask. Some would take the
staircase down altogether.

{{% lectures/deeper %}}
Against the staircase
<!--slot-->

The picture is often drawn as a pyramid with a fourth layer on top, wisdom, and
called DIKW after the first letters. Frické argues that it is unsound, and traces
it to old ideas in the philosophy of science, among them that general knowledge is
squeezed out of piles of observations.[^3]

One objection is easy to see in our case. Even the bare datum was not collected
blind. Somebody had to know what cholesterol is before deciding to measure it, so
knowledge stands below the number as well as above it.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
stairs <- data.frame(
  left = c(0, 1.5, 3),
  bottom = c(0, 1.7, 4.5),
  top = c(1.4, 4.2, 6.4),
  step = c("Datum", "Information", "Knowledge"),
  holds = c("233",
            paste("serum cholesterol 233 mg/dL",
                  "a man of 63, Cleveland,",
                  "1980s, day unknown", sep = "\n"),
            "240 mg/dL or more\ncounts as high")
)
ggplot(stairs, aes(xmin = left, xmax = left + 7,
                   ymin = bottom, ymax = top)) +
  geom_rect(fill = "#0f7981", alpha = 0.12, colour = "#0f7981") +
  geom_text(aes(left + 0.25, top - 0.4, label = step),
            hjust = 0, fontface = "bold", inherit.aes = FALSE) +
  geom_text(aes(left + 0.25, top - 0.75, label = holds),
            hjust = 0, vjust = 1, lineheight = 1,
            inherit.aes = FALSE) +
  scale_x_continuous(limits = c(0, 10)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## What our sheet never says

The voice moves on. "Any chest pain?" The doctor looks along the row. "Three."

"Three what?" says somebody behind you. It is the **records officer**, who looks
after the clinic's files and has come up from the basement, where the files are
kept along with, it turns out, the meaning of the numbers in them. The doctor
wants the record there now. The records officer wants it to mean the same when it
arrives. Each of them is right often enough to annoy the other.

The 3 is a **code**, a short mark that stands for a longer meaning,
and the list of meanings is the
[**code book**](/lectures/community-epidemiology/fieldwork/). Ours says that 3 is
**typical angina**, the textbook form of chest pain from a heart that gets too
little blood. But our folder is a copy, and the original file uses other marks.

For this very patient the original writes 1 where ours writes
3, and in its code book 3 means pain that is *not* angina. Somebody
reading our row with that list would hear nearly the opposite of what we meant,
and would have no reason to doubt it.

We sorted the columns of our file by hand, according to what a stranger needs in
order to read them.

{{% lectures/table %}}
<div class="table-scroll">

| In the columns            | How many | A reader needs   |
|:--------------------------|---------:|:-----------------|
| Amounts, like cholesterol |        5 | a unit           |
| Codes, like chest pain    |        8 | a code book      |
| A count of blood vessels  |        1 | what was counted |

</div>
<!--slot-->
None of what a reader needs is written in the file.
{{% /lectures/table %}}

Every entry is a bare number. The only words are a short nickname at the head of
each column, and there is no day, no patient's name and nobody who measured. Much
of this exists somewhere, in a description kept beside the data or in a head in
the basement, and none of it travels with the file.

{{% lectures/keynumber %}}
0
<!--slot-->

of the 14 columns of our file say in which unit or on which day
their value was recorded.

{{% /lectures/keynumber %}}

The people who first collected these records wrote down a good deal more than our
folder kept, including the day on which each exercise recording was read.

{{% lectures/deeper %}}
What the first collection wrote down
<!--slot-->

The description that comes with the original data lists 76 fields, of which the
widely used version keeps 14.[^4] Among those left out are the day, month and
year on which the exercise recording was read, the resting heart rate, and
smoking. There was a field for the patient's name, filled with a dummy word before
publication.

The same description gives cholesterol in mg/dL and blood pressure "on admission
to the hospital". It does not say whether anyone had fasted before the cholesterol
was measured. Its author was also unsure of some of the words, and wrote "(sp?)"
after them. Even a code book can need a code book.

{{% /lectures/deeper %}}

None of this needs new equipment. Before you pass a number on, say what it is, its
unit, whose it is, when and how. In a table, put the unit at the head of the
column and keep the code book with the file. When a bare number reaches you, ask.

{{% lectures/code %}}

``` r
original <- read.csv("../../data/cleveland.csv")
c(ours = heart$cp[1], original = original$cp[1])
```

        ours original 
           3        1 

``` r
needs <- c(age = "unit", sex = "code book", cp = "code book",
           trestbps = "unit", chol = "unit", fbs = "code book",
           restecg = "code book", thalach = "unit",
           exang = "code book", oldpeak = "unit",
           slope = "code book", ca = "meaning", thal = "code book",
           target = "code book")
stopifnot(identical(names(needs), names(heart)))
table(needs)
```

    needs
    code book   meaning      unit 
            8         1         5 

``` r
# Does any column name mention a unit or a date?
said <- sum(grepl("mg|mm|dl|year|date|day", names(heart)))
said
```

    [1] 0

``` r
all(sapply(heart, is.numeric)) # is every entry a bare number?
```

    [1] TRUE

{{% /lectures/code %}}

## His heart rate was measured on the move

"And his heart rate?" Our file says 150 beats a minute.

For a man sitting in a chair that would be a very fast heart, and the voice would
be right to sound alarmed. He was not sitting. This is the *highest* rate he
reached in an exercise test, where a patient walks or pedals harder and harder
while the heart is recorded.

Half of our patients reached 153 or more. The number is
correct, the unit is known and the patient is the right one, yet it would mislead
the voice, which wanted to know how his heart behaves at rest. Each value was
written down to answer some question, and records are often
[used later for another](/lectures/interoperability/records/). Our folder does not
say which question that was.

{{% lectures/code %}}

``` r
heart$thalach[1]    # his highest rate in the exercise test
```

    [1] 150

``` r
median(heart$thalach) # half of the patients reached this or more
```

    [1] 153

{{% /lectures/code %}}

## What health informatics is

By now the doctor suspects that all this is somebody's job, and it is.
**Health informatics** is, in short, the study of how information about health is
made, moved and used, and how to do that better. It borrows from computing and
statistics without being either, and it has little to do with repairing the
printer.

The American Medical Informatics Association defines the wider field,
*biomedical* informatics, by the effective use of data, information and knowledge
to solve problems and make decisions, so as to improve health.[^5] In
its map, health informatics covers **clinical informatics**, for the care of
people, and **public health informatics**, for whole populations. **Medical
informatics** there means the part of clinical informatics about disease, mostly
the work of physicians.

Has any of it helped? Charles Friedman offered a test, which he boldly called a
fundamental theorem. It says that a person working with a source of information
should do better than the same person without it.[^6] The source may be a
computer, a code book or a records officer.

<figure id="fig-friedman">
<img src="figures/fig-friedman-1.svg" alt="Two comparisons. In the upper one, a doctor together with a good source of information is greater than the doctor alone. In the lower one, a doctor who trusts a rule that lost its unit is less than the doctor alone." loading="lazy">
<figcaption>Figure 2: Friedman’s test asks whether the pair beats the person alone. The lower line, an invented case, shows that it need not.</figcaption>
</figure>

The lower line of <a href="#fig-friedman" class="quarto-xref">Figure 2</a> is easy to build from our own file. Imagine a
program that marks high cholesterol, to save a busy doctor reading every value.

{{% lectures/walkthrough id="2" %}}
What does a rule do when the unit goes missing?
<!--slot-->

1.  The rule marks 240 or more. On our values, in mg/dL, it marks:

    155 of 303 patients

2.  Now pretend that another hospital sends the same patients in its own unit,
    millimoles per litre (mmol/L), where 1 stands for 38.67 mg/dL. His value
    becomes:

    233 / 38.67 = 6.0

3.  The rule still waits for 240. The highest value is now
    14.6, so it marks:

    0 patients

4.  The opposite slip: a limit of 6.2, meant for mmol/L, meets our mg/dL values,
    the lowest of which is 126. It marks:

    303 patients

{{% lectures/result %}}

Nobody or everybody, depending on which side lost its unit, and no error message
in either case.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
marked <- sum(heart$chol >= 240)   # our values, in mg/dL
in_mmol <- heart$chol / 38.67      # the same values in mmol/L
missed <- sum(in_mmol >= 240)      # the limit still says 240
everyone <- sum(heart$chol >= 6.2) # the limit meant for mmol/L
c(marked, missed, everyone)
```

    [1] 155   0 303

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A rule that marks everybody is soon noticed. A rule that marks nobody can go
unnoticed for a long time, because silence looks like good news, and a doctor who
trusts it may do worse than one who reads the values unaided.

{{% lectures/deeper %}}
Three things that follow from the test
<!--slot-->

Friedman draws three consequences. Informatics is more about people than about
technology. A source must tell the person something they do not already know, so
being correct is not enough. And what the pair will do cannot be predicted from
the person and the source taken separately: a good source that is awkward to use,
or a user who does not know the subject well enough, can each sink it.

He leaves "better" loose on purpose. It can be tested by a trial that compares
people with and without the source, and also by asking those who use it.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
pair <- data.frame(
  y = c(2.3, 0),
  title = c("What we hope for", "What can happen"),
  with = c("doctor\n+\ngood source", "doctor\n+\nbroken rule"),
  sign = c(">", "<"),
  colour = c("#0f7981", "#8a4b00")
)
ggplot(pair, aes(y = y)) +
  geom_tile(aes(x = 2.1, fill = colour), width = 4, height = 1.5,
            alpha = 0.15) +
  geom_tile(aes(x = 8.1, fill = colour), width = 3.6,
            height = 1.5, alpha = 0.15) +
  geom_text(aes(x = 2.1, label = with), lineheight = 0.95) +
  geom_text(aes(x = 8.1, label = "doctor\nalone")) +
  geom_text(aes(x = 5.2, label = sign, colour = colour),
            size = 14) +
  geom_text(aes(x = 0.1, y = y + 1, label = title),
            hjust = 0, fontface = "bold") +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_x_continuous(limits = c(0, 10)) +
  scale_y_continuous(limits = c(-0.9, 3.55)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
What does a rule do when the unit goes missing?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Sending is only the start

Suppose the clinic and the other town each had a computer, joined by a cable.
His row would arrive in a blink, and every question the voice has asked would
arrive with it.

What we want is **interoperability**. The Healthcare Information and Management
Systems Society (HIMSS), as quoted by the United States National Library of
Medicine, calls it "the ability of different information systems, devices and
applications (systems) to access, exchange, integrate and cooperatively use data
in a coordinated manner, within and across organizational, regional and national
boundaries, to provide timely and seamless portability of information and
optimize the health of individuals and populations globally".[^7]

In that long sentence the word to underline is *use*. The other side must be able
to do with the record what we would have done. HIMSS tells
[four levels](/lectures/interoperability/levels/) of this apart.

{{% lectures/takeaway %}}

A stranger can use a number only when what was measured, its unit, the person,
the time and the method travel with it, or are marked unknown. A rule given our
303 patients in another unit, without being told, marks 0 of
them instead of 155, and raises no error.

{{% /lectures/takeaway %}}

The doctor on duty is still waiting, so we read out what we can stand behind.
It is serum cholesterol 233 mg/dL, from a man then aged 63,
examined in Cleveland in the 1980s, day and fasting unknown.

"Thank you," says the voice. "Send us the rest." Our doctor had hoped to give far
more than one line. We can vouch for each part of this one.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, whose codes
    differ from the original.

[^2]: Zins, C. (2007). Conceptual approaches for defining data, information,
    and knowledge. *Journal of the American Society for Information Science and
    Technology*, 58(4), 479-493. <https://doi.org/10.1002/asi.20508>

[^3]: Frické, M. (2009). The knowledge pyramid: a critique of the DIKW
    hierarchy. *Journal of Information Science*, 35(2), 131-142.
    <https://doi.org/10.1177/0165551508094050>

[^4]: The file `heart-disease.names`, July 1988, distributed with the
    dataset above at <https://archive.ics.uci.edu/dataset/45/heart+disease>.

[^5]: Kulikowski, C. A., Shortliffe, E. H., Currie, L. M., et al.
    (2012). AMIA Board white paper: definition of biomedical informatics and
    specification of core competencies for graduate education in the discipline.
    *Journal of the American Medical Informatics Association*, 19(6), 931-938.
    <https://doi.org/10.1136/amiajnl-2012-001053>

[^6]: Friedman, C. P. (2009). A "fundamental theorem" of biomedical
    informatics. *Journal of the American Medical Informatics Association*,
    16(2), 169-170. <https://doi.org/10.1197/jamia.M3092>

[^7]: National Library of Medicine. Health data standards and terminologies:
    a tutorial, page "Interoperability", read in December 2026.
    <https://www.nlm.nih.gov/oet/ed/healthdatastandards/01-300.html>
