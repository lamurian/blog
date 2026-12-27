---
title: Could a Machine Do That?
description: >-
  The doctor compares each new patient with the ones before and wonders whether
  a machine could do the same. We write a rule by hand, let the folder write a
  better one, and find out what that folder is made of.
date: 2022-03-05T00:00:00.000Z
weight: 10
tags:
  - machine-learning
  - data
  - r
math: true
params:
  kind: lecture
---


"When I see a new patient," the doctor says, "I think of all the earlier ones.
Then I know whether to worry. Could a machine do that?"

You work at a heart clinic. On your desk is a folder with the records of 303
patients who came in with a suspected heart problem. The
[first course](/lectures/biostatistics/) described and compared them. You can
start here without it, but the folder will be the same.

It is tempting to answer with something about the future. Let us try to build the
thing instead, this morning, and see where it falls short.

## Ask the doctor for a rule

The quickest way to teach a machine is to tell it what to do. So we ask the
doctor what makes them worry, and get a checklist with three boxes. Is the
patient a man? Aged 55 or older? Do they get chest pain when they exercise? Two
ticks or more, and the doctor worries.

That is already a program: a rule so exact that a computer can follow it. We
give each patient in the folder a point for every tick.

One patient appears twice in the file, so we count 302. The file
also stores the diagnosis back to front, a fault that the biostatistics course
[tracked down](/lectures/biostatistics/independence/).

{{% lectures/walkthrough id="1" %}}
What does the doctor's rule say about three patients?
<!--slot-->

1.  A man of 63, no pain on exercise. The rule worries. He has no
    heart disease.

    1 + 1 + 0 = 2 points

2.  A man of 67 with pain on exercise. The rule worries. He has
    heart disease.

    1 + 1 + 1 = 3 points

3.  A woman of 62, no pain on exercise. The rule does not worry.
    She has heart disease.

    0 + 1 + 0 = 1 point

{{% lectures/result %}}

One hit, one false alarm and one miss. We picked these three to show the ways it
can go.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
three <- c(1, 166, 167)
data.frame(heart[three, c("age", "sex", "exang")],
           points = points[three], ill = ill[three])
```

        age sex exang points   ill
    1    63   1     0      2 FALSE
    167  67   1     1      3  TRUE
    168  62   0     0      1  TRUE

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Over the whole folder it does better than that. It agrees with the diagnosis for
229 of the 302 patients, or
76%. Is that good? Compare it with the laziest
rule there is, which calls everybody healthy.

The lazy rule never looks at anybody, yet it is right for
54%, because that many patients have no heart disease. So
the doctor's rule knows something.

{{% lectures/takeaway %}}

A score means little until you know what the laziest guess would score.

{{% /lectures/takeaway %}}

The doctor's rule is still wrong for 73 patients: it misses
31 who have disease and worries about 42
who do not. This is a teaching toy, and nobody should be judged ill or well by
it.

A computer that follows it also makes, in no time, decisions that would otherwise
take a person with experience. Many people would already call this
**artificial intelligence**, and
for decades that is mostly what the name meant: rules written down by experts.
But why 55? The doctor shrugs. "It felt right."

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
ill <- heart$target == 0

points <- (heart$sex == 1) + (heart$age >= 55) +
  (heart$exang == 1)
worry <- points >= 2
mean(worry == ill)
```

    [1] 0.7582781

{{% lectures/then %}}
What does the doctor's rule say about three patients?
{{% /lectures/then %}}

``` r
mean(!ill)
```

    [1] 0.5430464

{{% /lectures/code %}}

## Ask the folder for the rule

Instead of asking a person where to draw the line, we can ask the patients whose
diagnosis we know.

Think of tuning an old radio. You do not work out where the station is. You turn
the dial from one end to the other and stop where it comes in clearest. Our rule
keeps its shape and gets two dials: the age limit, and the number of points that
makes us worry. We try every setting of both, and keep the one that is right for
the most patients.

With ages from 30 to 75, and one, two or three
points, that makes 138 rules. <a href="#fig-search" class="quarto-xref">Figure 1</a> shows them all. The higher
a mark, the more patients that rule gets right.

<figure id="fig-search">
<img src="figures/fig-search-1.svg" alt="Three rows of marks over age limits from 30 to 75, one row for each number of points needed. The row for two points rises highest, to about 76 percent near an age limit of 57. The doctor's cross at 55 is on the same row, almost as high as the ringed best rule." loading="lazy">
<figcaption>Figure 1: All 138 rules. Asking for two points does best, and the best rule (ring) sits just beside the doctor’s (cross).</figcaption>
</figure>

The winner asks for 2 points and puts the age limit at
57. It is right for 76.2% of the patients,
where the doctor's rule was right for 75.8%. With two
points, every limit from 55 to 58 comes within one
patient in a hundred of the best.

{{% lectures/keynumber %}}
1
<!--slot-->

more patient judged correctly, out of 302. That is all that
138 tries gained over the doctor's lifetime of experience.

{{% /lectures/keynumber %}}

Do not be disappointed. Something important happened. Nobody told the machine
"57". We gave it a form for the rule, a pile of examples and a way to
tell good from bad, and the number came out of the examples.

{{% lectures/takeaway %}}

In machine learning, people choose the shape of the rule, and examples settle its
numbers.

{{% /lectures/takeaway %}}

The doctor's experience is still in there too, because we took the three signs
from the doctor and never asked whether others would do better.

One warning, to be kept for [later](/lectures/artificial-intelligence/workflow/).
We chose the best rule and praised it on the very same patients, like setting an
exam and handing out the answers first. On new patients it is likely to score
lower.

{{% lectures/code %}}

``` r
right <- function(age, needed) {
  points <- (heart$sex == 1) + (heart$age >= age) +
    (heart$exang == 1)
  mean((points >= needed) == ill)
}
tries <- expand.grid(age = 30:75, needed = 1:3)
tries$right <- mapply(right, tries$age, tries$needed)
best <- tries[which.max(tries$right), ]
best
```

       age needed     right
    74  57      2 0.7615894

``` r
library(ggplot2)
ggplot(tries, aes(age, 100 * right, colour = factor(needed),
                  shape = factor(needed))) +
  geom_point(size = 1.8) +
  annotate("point", x = 55, y = 100 * right(55, 2), shape = 4,
           size = 4, stroke = 1.3) +
  annotate("point", x = best$age, y = 100 * best$right,
           shape = 1, size = 6, stroke = 1.1) +
  annotate("text", x = 54, y = 79, label = "doctor: 55",
           hjust = 1) +
  annotate("text", x = best$age + 1, y = 79, hjust = 0,
           label = paste("best:", best$age)) +
  scale_colour_manual(
    values = c("#484d54", "#0f7981", "#8a4b00")) +
  labs(x = "Age limit (years)", y = "Judged correctly (%)",
       colour = "Points needed", shape = "Points needed")
```

{{% /lectures/code %}}

## Names for what just happened

The vocabulary is easier now that we have done it once.

<div class="table-scroll">

| Word      | Here                                                        |
|:----------|:------------------------------------------------------------|
| feature   | what we know about each patient: sex, age, pain on exercise |
| label     | what we want to know: ill or not                            |
| parameter | a number the data settle: the age limit, the points needed  |
| algorithm | the recipe for finding it: try them all, keep the best      |
| model     | the finished rule, ready for the next patient               |
| training  | running the algorithm on patients whose label is known      |

</div>

The algorithm is the recipe and the model is the dish. Our algorithm needed the
whole folder. Our model is one sentence, and it fits on a card.

Three larger words sit inside one another like nesting dolls. **Artificial
intelligence** includes rules written by hand. Inside it is **machine learning**,
where examples settle the numbers. Inside that is **deep learning**, which uses
**neural networks** with many layers: stacks of small calculations, each passing
its result on. When somebody sells you "AI", ask which of the three it is. A rule
on a card may be all you need.

Our patients came with the answer attached, so this was **supervised learning**.

{{% lectures/deeper %}}
Other ways a machine can learn
<!--slot-->

Machines learn in different settings, by what the examples tell them.

- **Supervised learning** has labels, as ours does.
- **Unsupervised learning** has none. The machine looks for groups or patterns,
  and a person must decide whether they mean anything.
- **Semi-supervised learning** sits in between: only some examples carry a label.
- **Reinforcement learning** has rewards. The machine acts, sees how it went and
  adjusts. It suits games better than clinics, where a bad move happens to
  somebody.

What is being predicted also has a name. If the label is a category, such as ill
or not, the task is **classification**. If it is a number, such as a heart rate,
it is **regression**.

{{% /lectures/deeper %}}

## The doctor is not the first to ask

The question is old, and medicine took it up early. In 1972 a team in Leeds let
a computer diagnose 304 patients with sudden pain in the belly, as they came in,
and compared it with the most senior doctor to see each one.[^1] At the end of that decade
MYCIN, a program built from rules written by experts, chose antibiotics for ten
cases of meningitis, an infection around the brain. Eight specialists rated its
choices without knowing whose they were, next to those of five specialists from
a university faculty.[^2]

{{% lectures/table %}}
<div class="table-scroll">

| Test                                   | The computer |        Doctors |
|:---------------------------------------|-------------:|---------------:|
| Belly pain, 1972: right diagnosis      |        91.8% |          79.6% |
| Meningitis, 1979: acceptable treatment |          65% | 42.5% to 62.5% |

</div>
<!--slot-->
In two tests from the 1970s the computer scored higher than the doctors.
{{% /lectures/table %}}

Machines matched doctors on paper half a century ago. Yet neither program became
an everyday tool in hospitals around the world. A good score was not enough then,
and it is not enough now. The last chapter of this course is about the rest. What
changed since is mostly the amount of data and computing power.

{{% lectures/deeper %}}
Seventy years in a few dates
<!--slot-->

In 1950 Alan Turing opened a paper with the question "Can machines think?", and
quickly replaced it by one that could be tested. The name *artificial
intelligence* arrived a few years later, in the proposal for a summer workshop
held at Dartmouth College in 1956. In 1958 Frank Rosenblatt described the
perceptron, a machine that learnt from examples and is the ancestor of today's
neural networks.

In 2012 a neural network won a large contest in recognising photographs by a wide
margin, and money and attention followed. In 2017 came the transformer, the
design behind today's language models.

Between the first promises and 2012 lay long stretches in which results fell
short and funding dried up. People in the field call them winters.

{{% /lectures/deeper %}}

## What a patient leaves behind

Our folder is a **table**: one row for each patient, one column for each fact. A
table is to a patient what the final score is to a football match: true, useful,
and most of the afternoon is missing.

<div class="table-scroll">

| Kind | In a heart clinic | What a machine receives |
|:-----------------------|:-----------------------|:-----------------------|
| Table | age, cholesterol, diagnosis | a few numbers and codes |
| Signal | an ECG, the tracing of the heart's electricity | a long row of numbers, in order of time |
| Image | an ultrasound or X-ray of the heart | a grid of numbers, one per point |
| Text | the referral letter | a row of words |
| Sequence | a reading of some genes | a long row of letters |

</div>

Sizes differ wildly. An ordinary ECG listens to the heart from twelve angles,
called leads, and draws a wavy line for each.

Suppose it lasts 10 seconds and is measured 500 times a second. That makes
60,000 numbers. Of the ECG taken at rest, our folder keeps one code:
0, 1 or 2. Somebody looked at the curves and wrote it down. Every table is made
this way. A person or a device decided what was worth keeping, and the machine
will never know what was left out.

{{% lectures/code %}}

``` r
ecg <- 12 * 10 * 500
c(ecg = ecg, our_row = ncol(heart))
```

        ecg our_row 
      60000      14 

{{% /lectures/code %}}

## How a number gets into the folder

Follow a single cell, the highest heart rate of one patient, through a row of
doors. Somebody was worried, so the patient was sent to the clinic. They were fit
enough to exercise. A device counted, and somebody read the number and typed it
in. At each door a patient or a digit can go missing.

So before using data, ask how they came about. Records from daily care, called
**electronic health records**, are plentiful, and were written to treat patients
and send bills, not to teach machines. A **registry** collects the same facts
about everyone with a certain condition. A **trial** measures carefully, in
people who were selected and agreed. A **wearable**, such as a watch that counts
your pulse, measures all day, in people who bought one.

None of them is a sample of everybody. A machine that learns from our folder
learns about people who were sent to a heart clinic in Cleveland in the
1980s.[^3]

## The folder has holes

Suppose a form has a box for weight, the patient was never weighed, and whoever
fills it in writes 999. A person reads "not known". A computer reads a very heavy
patient.

Our folder has a column of this kind. It counts the large blood vessels of the
heart, from 0 to 3, that showed up in an X-ray examination.

{{% lectures/table %}}
<div class="table-scroll">

| Vessels written down | Patients |
|:---------------------|---------:|
| 0                    |      175 |
| 1                    |       65 |
| 2                    |       38 |
| 3                    |       20 |
| 4                    |        4 |

</div>
<!--slot-->
The count should stop at 3, yet some patients have a 4.
{{% /lectures/table %}}

The original file of these patients shows that a 4 marks a value that was never
recorded. A machine would not complain. It would add it up like any other number.

{{% lectures/walkthrough id="2" %}}
What do the false 4s do to the average?
<!--slot-->

1.  As the file stands, add up the vessels of all patients and share them out.

    217 / 302 = 0.72

2.  Take the 4 patients marked 4 out of both the sum and the
    count.

    217 − 16 =
    201

    302 − 4 = 298

3.  Share out again.

    201 / 298 =
    0.67

{{% lectures/result %}}

The average falls from 0.72 to
0.67 vessels, all because of
4 entries that were never measurements.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
clean <- heart
clean$ca[clean$ca == 4] <- NA     # 4 means: not recorded
clean$thal[clean$thal == 0] <- NA # so does 0 here
colSums(is.na(clean))[c("ca", "thal")]
```

      ca thal 
       4    2 

``` r
mean(clean$ca, na.rm = TRUE)
```

    [1] 0.6744966

``` r
range(clean$chol)
```

    [1] 126 564

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The average is the smaller worry. A machine would take those patients for the
sickest of all, and learn from them.

So we **clean** the data before anything else, in this order: remove copies,
turn codes for "missing" into real gaps, then check that every column holds only what it can.
Another column, from a further heart test, uses a 0 in the same way, for
2 patients.

A gap still needs thought, because *why* a value is missing matters. A dropped
tube of blood says nothing about the patient. A test skipped because the patient was too
ill says a great deal, though the table looks the same.

{{% lectures/deeper %}}
What should we do with a gap?
<!--slot-->

There are three ways out. You can leave the patient out, which wastes the rest of
their row. You can fill in a likely value, called [**imputation**](/lectures/statistics/missing/), which pretends
to know. Or you can keep "missing" as an answer of its own.

Which one is right depends on why the value is missing.

- After a dropped tube, leaving a few patients out does little harm.
- If older patients are measured less often, age explains the gaps and can help
  to fill them.
- If patients were too ill for the test, the gap itself is a sign of illness.

The numbers in the table look the same in all three cases. Only somebody who was
there can tell you.

The last check is the range of each column. Cholesterol runs from
126 to 564 mg/dL, high at the top but possible,
so it stays.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
table(heart$ca)
```

      0   1   2   3   4 
    175  65  38  20   4 

``` r
mean(heart$ca)
```

    [1] 0.718543

{{% lectures/then %}}
What do the false 4s do to the average?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Could a machine do that?

"Partly," we tell the doctor. A machine can take the form of a rule and settle its
numbers from old patients, faster and more patiently than we can. We told it which
signs to look at. We told it what counts as right. We repaired a label it would
have believed, and we knew that a 4 was not a 4.

There are 13 facts and a diagnosis for each of
302 patients, and the machine is ready to read them all at once. But
we caught the last mistake by looking at one small table, and there are many
columns we have not looked at. Before the machine looks, we should. That is
[Draw It Honestly](/lectures/artificial-intelligence/visualization/).

[^1]: de Dombal, F. T., Leaper, D. J., Staniland, J. R., McCann, A. P., &
    Horrocks, J. C. (1972). Computer-aided diagnosis of acute abdominal pain.
    *British Medical Journal*, 2, 9--13. <https://doi.org/10.1136/bmj.2.5804.9>

[^2]: Yu, V. L., Fagan, L. M., Wraith, S. M., et al. (1979). Antimicrobial
    selection by a computer: A blinded evaluation by infectious diseases experts.
    *JAMA*, 242(12), 1279--1282.

[^3]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which you can
    [download](/lectures/data/heart.csv).
