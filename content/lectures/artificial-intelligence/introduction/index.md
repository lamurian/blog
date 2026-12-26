---
title: Could a Machine Do That?
description: >-
  The doctor compares each new patient with the ones before and wonders whether
  a machine could do the same. We write a rule by hand, let the folder write a
  better one, and find out what that folder is made of.
date: 2026-12-26T00:00:00.000Z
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
doctor what makes them worry, and get three things: the patient is a man, is 55
or older, and gets chest pain on exercise. Two of the three, and the doctor
worries.

That is already a program. We open the folder and give each patient a point for
each sign.

(One patient appears twice in the file, so `unique()` keeps one copy and leaves
302. The column `target` holds the diagnosis back to front, a fault
the statistics course [tracked down](/lectures/biostatistics/independence/).)

The rule agrees with the diagnosis for 76% of the
patients. Is that good? Compare it with the laziest rule there is, which calls
everybody healthy.

That one is right for 54%. So the doctor's rule knows
something. A computer that follows it makes decisions that would otherwise take a
person with experience, and it does so in no time. Many people would already call
this **artificial intelligence**, and for decades it was what the name mostly
meant: rules written down by experts.

But why 55? The doctor shrugs. "It felt right."

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the statistics course
ill <- heart$target == 0

points <- (heart$sex == 1) + (heart$age >= 55) +
  (heart$exang == 1)
worry <- points >= 2
mean(worry == ill)
```

    [1] 0.7582781

``` r
mean(!ill)
```

    [1] 0.5430464

{{% /lectures/code %}}

## Ask the folder for the rule

The folder holds 302 patients whose diagnosis we know. Instead of
asking a person where to draw the line, we can ask them. We keep the form of the
rule and leave two numbers open: the age, and how many points it takes. Then we
try every combination and keep the best.

<figure id="fig-search">
<img src="figures/fig-search-1.svg" alt="Three rows of points over the age limit from 30 to 75, one for each number of points needed. Two points needed is highest, rising to about 0.76 near an age limit of 57. The doctor's cross at 55 lies on the same line, almost as high as the ringed best point." loading="lazy">
<figcaption>Figure 1: Share of patients judged correctly by each of the 138 rules. The cross is the doctor’s rule, the ringed point the best one.</figcaption>
</figure>

The machine settles on two points and an age of 57
(<a href="#fig-search" class="quarto-xref">Figure 1</a>). It gets 76.2% right, where the doctor got
75.8%. After 138 attempts it has improved
on a lifetime of experience by
one patient.

Do not be disappointed. Something important happened. Nobody told the machine
"57". We gave it a form, a pile of examples and a way to tell good from
bad, and the number came out of the examples. That is **machine learning**. The
doctor's experience is still in there too, because we took the three signs from the
doctor and never asked whether others would do better.

One warning, to be kept for [later](/lectures/artificial-intelligence/workflow/).
We chose the best rule and praised it on the very same patients. That is like
setting an exam and handing out the answers first.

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
ggplot(tries, aes(age, right, colour = factor(needed),
                  shape = factor(needed))) +
  geom_point(size = 1.8) +
  annotate("point", x = 55, y = right(55, 2), shape = 4, size = 5,
           stroke = 1.3) +
  annotate("point", x = best$age, y = best$right, shape = 1,
           size = 6, stroke = 1.1) +
  scale_colour_manual(
    values = c("#484d54", "#0f7981", "#8a4b00")) +
  labs(x = "Age limit", y = "Share judged correctly",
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

The algorithm and the model are easily confused. The algorithm needed the
folder and a few moments. The model is one sentence, and it fits on a card.

**Deep learning** is machine learning with one particular family of models, the
neural networks with many layers. So deep learning is a part of machine learning,
which is a part of artificial intelligence. When somebody sells you "AI", ask which
of the three it is. A rule on a card may be all you need.

Machines can also learn in different settings, by what the examples tell them:

- **Supervised learning** has labels. Our patients came with a diagnosis.
- **Unsupervised learning** has none. The machine looks for groups or patterns, and
  a person must decide whether they mean anything. If only some examples carry a label, it
  is called **semi-supervised**.
- **Reinforcement learning** has rewards. The machine acts, sees how it went, and
  adjusts. It suits games better than clinics, where a bad move happens to somebody.

If the label is a category, such as ill or not, the task is **classification**. If
it is a number, such as a heart rate, it is **regression**.

## The doctor is not the first to ask

In 1950 Alan Turing opened a paper with the question "Can machines think?", and
quickly replaced it by one that could be tested. The name *artificial
intelligence* arrived a few years later, in the proposal for a summer workshop held
at Dartmouth College in 1956. In 1958 Frank Rosenblatt described the
perceptron, a machine that learnt from examples and is the ancestor of today's
neural networks.

Medicine joined early. In 1972 a team in Leeds let a computer diagnose
304 patients with sudden pain in the abdomen, as they came in. It was right in
91.8% of cases, and the most senior doctor to see each case in
79.6%.[^1] At the end of the 1970s MYCIN, a program built from rules written by experts,
chose antibiotics for ten cases of meningitis. Eight specialists, who did not know
whose choice they were judging, found it acceptable 65% of the time. The five
faculty specialists in the comparison scored between 42.5% and 62.5%.[^2]

Read those numbers again, and the year. Machines matched doctors on paper half a century ago.
Yet neither became an everyday tool in hospitals around the world. A good score was
not enough then, and it is not enough now. The last chapter of this course is about
the rest.

What changed since is mostly the amount of data and computing. In 2012 a neural
network won a large contest in recognising photographs by a wide margin, and money
and attention followed. In 2017 came the transformer, the design behind today's
language models. Between the first promises and 2012 lay long stretches in which
results fell short and funding dried up. People in the field call them winters.

## What a patient leaves behind

Our folder is a **table**: one row per patient, one column per fact. That is the
tidiest form health data can take, and the rarest. The same patients left much more
behind.

<div class="table-scroll">

| Kind | In a heart clinic | What a machine receives |
|:---|:---|:---|
| Table | age, cholesterol, diagnosis | a few numbers and codes |
| Signal | an ECG | a long row of numbers, in order of time |
| Image | an echo, an X-ray | a grid of numbers, one per point |
| Text | the referral letter | a row of words |
| Sequence | a gene panel | a long row of letters |

</div>

Sizes differ wildly. An ordinary ECG has twelve leads. Suppose it lasts ten
seconds and is measured 500 times a second:

That is 60,000 numbers, and our folder keeps of all this one
column about the rest ECG, `restecg`, with three possible codes. Somebody looked at
the curve and wrote down a 0, a 1 or a 2. Every table is made this way. A person
or a device decided what was worth keeping, and the machine will never know what was
left out.

{{% lectures/code %}}

``` r
ecg <- 12 * 10 * 500
c(ecg = ecg, our_row = ncol(heart))
```

        ecg our_row 
      60000      14 

{{% /lectures/code %}}

## How a number gets into the folder

Take one cell, the highest heart rate. A patient was sent to the clinic,
because someone was worried. They were fit enough to exercise. A device counted, someone
read it and typed it in. At each step a patient or a digit can go missing.

So before using data, ask how they came about. Records from daily care, called
**electronic health records**, are plentiful, and were written to treat patients and
send bills, not to teach machines. A **registry** collects the same facts about
everyone with a certain condition. A **trial** measures carefully, in people who
were selected and agreed. A **wearable** measures all day, in people who bought one.
None of them is a sample of everybody. A machine that learns from our folder learns
about people who were sent to a heart clinic in Cleveland in the 1980s.[^3]

## The folder has holes

Now look at `ca`, the number of large heart vessels, from 0 to 3, that showed up in
an X-ray examination.

Five different answers is one too many: the count should stop at 3. The original
file shows that a 4 marks a value that was never recorded. A machine would not
complain. It would take those patients for the sickest of all, and
learn from them.

So we **clean** before anything else, and in this order: remove copies, turn codes
for "missing" into real gaps, then check that every column can only hold what it
should.

The mean of `ca` moved from 0.72 to
0.67. Then comes the harder question of what
to do with a gap. You can leave the patient out, which wastes the rest of their
row. You can fill in a likely value, called **imputation**, which pretends to know.
Or you can keep "missing" as an answer of its own.

Which one is right depends on *why* it is missing. If a tube was dropped, the gap
says nothing about the patient, and leaving a few out does little harm. If older
patients are measured less often, age explains the gaps and can help to fill them.
And if the test was skipped because the patient was too ill, the gap itself is a
sign of illness. The numbers in the table look the same in all three cases. Only
somebody who was there can tell you.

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

## Could a machine do that?

"Partly," we tell the doctor. A machine can take the form of a rule and settle its
numbers from old patients, faster and more patiently than we can. We told it which
signs to look at. We told it what counts as right. We repaired a label it would have
believed, and we knew that a 4 was not a 4.

Seven or thirteen columns, 302 rows: the machine is ready to read them
all at once. But we caught the last mistake by looking at one small table, and
there are many columns we have not looked at. Before the machine looks, we should.
That is [Draw It Honestly](/lectures/artificial-intelligence/visualization/).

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
