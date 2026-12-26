---
title: Asking a Fair Question
description: >-
  The doctor says high cholesterol is why these patients get chest pain when
  they exercise. Before we agree, we need to know what we compared, who else is
  in the room, how the patients got into the folder, and what result would prove
  the claim wrong.
date: 2020-09-24T00:00:00.000Z
weight: 30
tags:
  - hypothesis
  - study-design
  - r
math: true
aliases:
  - /lectures/biostat-ukrida/03-hypothesis/
  - /lectures/biostat-ukrida/03-hypothesis/slide/
  - /note/biostat-ukrida/03-hypothesis/
  - /note/biostat-ukrida/03-hypothesis/slide/
params:
  kind: lecture
---


The doctor is back, holding a coffee and a theory.

"It is the cholesterol," the doctor says. "High cholesterol is why these people
get chest pain when they exercise. Look in the folder and show me."

Our folder does record that pain. The column is `exang`, chest pain (angina)
brought on by exercise, with 1 for yes and 0 for no. It has cholesterol too. This
looks like a five-minute job.

## Compare and announce

The obvious move is to split the patients by the pain and compare their
cholesterol.

There it is. Patients with the pain average
251 mg/dL, patients without it
244. Among those at or above 240,
37% have the pain, against
28% of the rest. The doctor was
right, and it is not even lunch.

<figure id="fig-naive">
<img src="figures/fig-naive-1.svg" alt="Two box plots of cholesterol side by side. The box of the patients with exercise angina sits slightly to the right of the box of those without, and the two overlap almost completely." loading="lazy">
<figcaption>Figure 1: Cholesterol of patients with and without chest pain in exercise.</figcaption>
</figure>

Then look at <a href="#fig-naive" class="quarto-xref">Figure 1</a>. The two groups sit almost on top of each other, and one
box is a little further to the right. What does that little step prove? That
cholesterol causes the pain? That the step would still be there with other
patients? We have a difference and no idea what it is worth.

The claim was not fair yet, and neither was our test of it. Let us take both
apart.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
aggregate(chol ~ exang, data = heart,
          FUN = function(x) c(n = length(x), mean = mean(x)))
```

      exang   chol.n chol.mean
    1     0 204.0000  243.8480
    2     1  99.0000  251.2424

``` r
high <- heart$chol >= 240
tapply(heart$exang, high, mean)
```

        FALSE      TRUE 
    0.2770270 0.3741935 

``` r
library(ggplot2)
heart$pain <- factor(heart$exang, labels = c("no pain", "pain"))
ggplot(heart, aes(chol, pain, colour = pain)) +
  geom_boxplot() +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  labs(x = "Cholesterol (mg/dL)", y = NULL)
```

{{% /lectures/code %}}

## What did we actually compare?

Each patient is a **case**: one unit we observe, one row of the folder. What we
record about each case, and what can differ from one to the next, is a
**variable**. Cholesterol is a number and chest pain is a yes or no, and that
choice decides which tools we may use later.

The doctor's sentence also gives each variable a role. Cholesterol is the
presumed cause, the **independent variable**. The pain is the presumed effect,
the **dependent variable**, because it is supposed to depend on the other.

Stress the word *presumed*. The folder does not say which column came first or
which one acts on the other. A patient who has had chest pain for a year may have
been put on a diet, which would move their cholesterol. We have no column for
that. The roles come from the doctor's idea, not from the data.

## Strangers, or the same patient twice

We compared one set of people with a different set of people. That is a
**between-subject** comparison, and everything that makes people differ comes
along with it: age, sex, habits, family.

The other kind is **within-subject**: measure the same patient twice, say before
and after half a year of exercise, and look at the change. Each patient is then
their own yardstick, since their sex and their family stay put. The price is a
second visit, and time itself can change things. Our folder has one visit per
patient, so every comparison in this chapter is between strangers.

## A third party in the room

Strangers differ in many ways. Suppose one of those ways is linked to cholesterol
*and* to the pain. Then it can manufacture a difference between our groups, or
cancel one that exists. Such a variable is a **confounder**. (A variable that the
cause changes, and that then changes the effect, is something else: a step on the
way, not an outsider.)

The folder has a candidate: sex, coded 0 for female and 1 for male.

Women here have the higher cholesterol, about
261 against
239. But they have the pain less often,
23% against
37% of men. Sex touches both
ends of the doctor's sentence.

<figure id="fig-confounding">
<img src="figures/fig-confounding-1.svg" alt="Diagram with three boxes. Sex at the top has arrows down to Cholesterol and to Chest pain in exercise. A dashed arrow with a question mark runs from Cholesterol to Chest pain in exercise." loading="lazy">
<figcaption>Figure 2: A confounder is related to both the presumed cause and the presumed effect. The dashed arrow is the doctor’s claim, still unproven.</figcaption>
</figure>

The remedy is plain: compare like with like. Look at women alone, then at men
alone. Within each group, sex cannot explain anything, because everybody shares
it. This is called **stratifying**. We write a small function for the gap, the
mean cholesterol with pain minus the mean without.

Look at that. The gap is 7 for everyone together, yet
15 among women and
9 among men. It is larger in *both* halves
than in the whole.

The reason is the mix. Men make up
78% of the patients with pain,
but only 64% of those without.
Men tend to have lower cholesterol, so an extra helping of men drags down the
average of the pain group. Sex was hiding part of the difference.

A third variable can also lend a link that is not earned. Cholesterol rises with
age in this folder, and the pain is more common from 50 on. Let us split by age,
then average the gaps, each weighted by the size of its group.

Comparing within age groups shrinks the gap from 7.4 to
5.5, so part of the original step was age in
disguise. Comparing within each sex raises it to
11. The "difference in cholesterol" depends on what
we hold still. None of these gaps is precise, as we will see below. And there are
possible confounders we never recorded: smoking, weight, medicines.

{{% lectures/code %}}

``` r
aggregate(cbind(chol, exang) ~ sex, data = heart, FUN = mean)
```

      sex     chol     exang
    1   0 261.3021 0.2291667
    2   1 239.2899 0.3719807

``` r
boxes <- data.frame(x = c(0.5, 0, 1), y = c(1, 0, 0),
  name = c("Sex", "Cholesterol", "Chest pain\nin exercise"))
tip <- arrow(length = unit(3, "mm"), type = "closed")
ggplot(boxes, aes(x, y)) +
  annotate("segment", x = c(0.4, 0.6), y = 0.9,
           xend = c(0.07, 0.93), yend = 0.17, arrow = tip) +
  annotate("segment", x = 0.24, y = 0, xend = 0.76, yend = 0,
           linetype = "dashed", arrow = tip) +
  annotate("text", x = 0.5, y = 0.1, label = "?", size = 8) +
  geom_label(aes(label = name), size = 5) +
  coord_cartesian(xlim = c(-0.2, 1.2), ylim = c(-0.15, 1.1)) +
  theme_void()
```

``` r
gap <- function(d) {
  mean(d$chol[d$exang == 1]) - mean(d$chol[d$exang == 0])
}
c(everyone = gap(heart),
  women = gap(subset(heart, sex == 0)),
  men = gap(subset(heart, sex == 1)))
```

     everyone     women       men 
     7.394385 14.527027  9.361139 

``` r
heart$age_group <- cut(heart$age, c(0, 49, 59, 100),
                       c("under 50", "50s", "60 and over"))
within_gap <- function(group) {
  parts <- split(heart, group)
  sum(sapply(parts, gap) * sapply(parts, nrow)) / nrow(heart)
}
c(nothing = gap(heart),
  sex = within_gap(heart$sex),
  age = within_gap(heart$age_group))
```

      nothing       sex       age 
     7.394385 10.997856  5.522699 

{{% /lectures/code %}}

## Who is not in the folder

Every patient here was already sent for a heart examination. Nobody who was never
sent is in the folder. When the way people get in is related to what we
study, we have **selection bias**, and it can do stranger things than confounding.

Nobody has measured the town around the clinic, so let us invent one. The numbers
here are simulated. In this town, high cholesterol and exercise pain have nothing
to do with each other. People are sent to us mostly for pain, sometimes for high
cholesterol, and now and then for neither.

In the town, about one person in five has the pain, whatever their cholesterol
(`FALSE` and `TRUE` are the columns). Inside the clinic, pain looks far *less*
common with high cholesterol. Nothing protects anybody. A person with normal
cholesterol needed another reason to come, and pain was usually it.

So a link seen among referred patients may be weaker, stronger, reversed or
missing altogether in people at large. **Random sampling**, where chance picks who is studied, is the
cure. A clinic cannot do it, but it can say whom its results describe.

{{% lectures/code %}}

``` r
set.seed(3)
town <- data.frame(high_chol = runif(1e5) < 0.3,
                   pain = runif(1e5) < 0.2)
chance <- with(town,
  ifelse(pain, 0.6, ifelse(high_chol, 0.3, 0.1)))
clinic <- town[runif(1e5) < chance, ]
rbind(town = tapply(town$pain, town$high_chol, mean),
      clinic = tapply(clinic$pain, clinic$high_chol, mean))
```

               FALSE      TRUE
    town   0.2002490 0.1978949
    clinic 0.6035388 0.3243293

{{% /lectures/code %}}

## The clinic can bend the numbers too

Selection is about who gets in. Other biases creep in once they are here.

Picture the doctor asking, "You do get a tight chest on the stairs, don't you?"
The patient, being polite and already worried about their cholesterol, agrees.
That is **information bias**: what we record is not what happened. Memory does it
too, because people in pain search their past harder for explanations.

Now the doctor reads a high cholesterol before the exercise test, keeps that
patient on the treadmill longer and asks twice about pain. More pain is found
where it was looked for. That is **detection bias**.

Suppose we try a diet on the patients with high cholesterol, and the staff fuss
over the dieters, ring them and encourage them. If they do better, was it the
diet or the fuss? Unequal care beyond the treatment under study is
**performance bias**.

Then some patients stop coming. If those who leave are the ones whose pain got
worse, the ones who stay will make any diet look good. This is **attrition
bias**. No fixed percentage of dropouts is safe; what matters is *why* they left.

Finally, the doctor tries cholesterol against the pain, then blood sugar, then
blood pressure, and presents only the comparison that "worked". This is
**reporting bias**. We can commit it alone, just by trying several cut-offs for
"high" and keeping the best.

Two habits help. **Blinding** keeps the patient, the person measuring, or both
from knowing who is in which group. Writing down the question and the analysis
*before* looking closes the door on picking the winner.

## Noise averages out, a crooked ruler does not

Errors come in two kinds. A **random error** pushes a result up one time and down
the next: which patients happened to walk in, the hand on the blood sample, a bad
morning. A **systematic error** pushes the same way every time, like a scale that
starts at two kilos. Confounding and bias are of this second kind.

The difference matters when you plan to collect more patients. Let us treat the
folder as the truth, draw studies of various sizes from it, and then break the
machine. Say the blood of patients with pain goes to a second analyser, which
reads 10 mg/dL too high.

The spread, the typical size of the random error, roughly halves each time we
take four times as many patients. The broken machine stays about 10 off in every
column. A huge study with a systematic error gives a very precise wrong answer.
Calibrate the machine; more patients will not do it for you.

{{% lectures/code %}}

``` r
one_study <- function(n, fault = 0) {
  d <- heart[sample(nrow(heart), n, replace = TRUE), ]
  d$chol <- d$chol + fault * d$exang
  gap(d)
}
set.seed(4)
errors <- sapply(c(100, 400, 1600), function(n) {
  sound <- replicate(2000, one_study(n))
  broken <- replicate(2000, one_study(n, fault = 10))
  c(n = n, sound = mean(sound), broken = mean(broken),
    spread = sd(sound))
})
round(errors, 1)
```

            [,1]  [,2]   [,3]
    n      100.0 400.0 1600.0
    sound    7.6   7.4    7.4
    broken  17.0  17.4   17.5
    spread  10.9   5.5    2.7

{{% /lectures/code %}}

## Five ways to answer the doctor

How could we get an answer that deserves belief? Each **study design** below is a
stronger reply than the one before, on the question of cause.

<div class="table-scroll">

| Design | What we would do | What it cannot settle |
|:-----------------------|:-----------------------|:-----------------------|
| Cross-sectional | Measure cholesterol and pain once, together | Which came first; confounding |
| Case-control | Take people with and without the pain, look up their old cholesterol | Confounding; whether old records and controls are fair |
| Cohort | Measure cholesterol in people without pain, follow them for years | Confounding |
| Randomised trial | Let chance decide who gets a cholesterol-lowering treatment | Whether it holds outside the kind of people enrolled |
| Systematic review | Collect and judge all studies of the question | Anything the studies themselves got wrong |

</div>

Our folder is **cross-sectional**, a snapshot. It is quick and cheap, and it can
say how common things are and which go together. It cannot say which came first.

A **case-control** study starts from the outcome and looks back. It suits rare
outcomes and can examine many possible causes at once. Choosing fair controls is
the hard part. A **cohort** study starts from the possible cause and looks
forward, so the order is known and the risk of getting the pain can be counted.
It is slow, and people drop out. It can also be rebuilt from old records, which
is faster but leaves us with whatever somebody once wrote down.

A **randomised controlled trial** adds the one thing the others lack. We cannot
give people high cholesterol, but we can let chance decide who gets it lowered.
**Random assignment** balances confounders between the groups on average, the
unrecorded ones included. It answers a slightly different question, whether
lowering cholesterol helps, and it is costly.

A **systematic review** searches for every study by a rule fixed in advance and
appraises each one. If they are similar enough, a **meta-analysis** pools their
numbers. It inherits their flaws, and it can miss studies that nobody published.
Single case reports and case series sit below all of these: they raise ideas,
and have no comparison to test them.

The order is a rule of thumb. A careless trial can be worth less than a careful
cohort. When you read a paper, find these first: the cases, the variables, the
design and the claim it set out to test.

## A claim that is able to fail

"Cholesterol has something to do with it" survives any result, which makes it
useless. A **theory** is a broad explanation: narrowed arteries starve a working
heart, and cholesterol helps to narrow them. A **hypothesis** is a specific
statement drawn from it that data could contradict.

We state two, about the population our patients come from. The **null
hypothesis** \(H_0\) says there is no difference. The **alternative** \(H_1\) says
there is one. With \(\mu_1\) the mean cholesterol of patients with the pain and
\(\mu_0\) without:

$$H_0: \mu_1 = \mu_0 \qquad H_1: \mu_1 \neq \mu_0$$

This \(H_1\) is **two-sided**: a difference either way counts. The doctor's claim
points one way, so we could write <span class="lc-nowrap">\(H_1: \mu_1 > \mu_0\),</span> a **one-sided**
hypothesis. That choice must be made before seeing the data. We have seen it, so
two-sided it is.

How do we test <span class="lc-nowrap">\(H_0\)?</span> Imagine it is true, and pain has nothing to do with
cholesterol. Then the "pain" and "no pain" tags are arbitrary, and we may shuffle
them among the patients. Each shuffle shows a gap that luck alone produced.

This is a **p-value**: the probability of a gap at least this large, in either
direction, *if \(H_0\) is true*. About
24 shuffles in 100 give a gap
as large as ours or larger, one way or the other. It is not the probability that \(H_0\) is true. The shuffle assumes that
patients are independent of each other, one row each, and that under \(H_0\) the
two groups have the same distribution of cholesterol, so any patient could carry
either tag. A single patient entered twice is too little to matter here.

A gap that luck produces this easily is no reason to drop <span class="lc-nowrap">\(H_0\).</span> We **fail to
reject** it. That is not the same as accepting it. Here is the gap with its 95%
confidence interval, the range of true differences that fit our data reasonably
well. The 95% describes the method: over many studies, about 95 in 100 intervals
built this way contain the true difference. The usual method, Welch's, comes in a
later chapter and needs independent patients and groups large enough for their
means to behave.

It runs from about -5 to
20 mg/dL. No difference fits, and so does a difference
of 15. Had we **rejected** <span class="lc-nowrap">\(H_0\),</span> we could have said that data like ours would
be surprising without a difference. We still could not have said that cholesterol
causes anything: confounders, selection and the snapshot would all still be there.
Where to draw the line between rejecting and not, and how often either decision
is wrong, the next chapter takes up.

{{% lectures/code %}}

``` r
set.seed(2020)
shuffled <- replicate(10000, {
  mixed <- heart
  mixed$exang <- sample(heart$exang)
  gap(mixed)
})
mean(abs(shuffled) >= abs(gap(heart)))
```

    [1] 0.2433

``` r
welch <- t.test(heart$chol[heart$exang == 1],
                heart$chol[heart$exang == 0])
c(welch$conf.int)
```

    [1] -4.826846 19.615616

{{% /lectures/code %}}

## What we can tell the doctor

> In these 303 referred patients, those with exercise pain had a mean
> cholesterol 7 mg/dL higher (95% interval
> -5 to 20). That is weak
> evidence of any difference, and it cannot show that cholesterol causes the pain.

The doctor frowns. "So I am wrong?"

No. We have not shown that. We have a snapshot of selected people, a gap that
moves with age and sex, and too much uncertainty to tell. What we do have now is
a claim that can fail and a list of designs that could put it to the test.

The doctor taps the table. "Then design me a study. How many patients?"

We have a fair question and a design. How sure must we be, and how many patients
do we need? That is [How Sure, How Many?](/lectures/biostatistics/power/)
