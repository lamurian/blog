---
title: What If We Did?
description: >-
  The director asks why the clinic pays for a medicine that seems to do nothing.
  Before answering, we have to say what is being asked: what would happen, to
  whom, compared with what, and by when.
date: 2022-04-30T00:00:00.000Z
weight: 10
tags:
  - causal-inference
  - study-design
  - r
math: true
aliases:
  - /lectures/causal/question/
  - /lectures/causal/question/slide/
params:
  kind: lecture
---


"Those on the medicine have just as many heart attacks," says the director, who
holds the budget. "So why do we pay for it?"

The clinic's records follow 2,500 patients with high blood pressure,
and they are **simulated**: a computer made up every patient, so nothing here
says anything about a real medicine. All began without treatment and were seen
every three months for up to three years. At any visit the doctor could start a
certain medicine, which nobody then stopped. The file notes whether a heart
attack or a stroke came before the next visit.

{{% lectures/walkthrough id="1" %}}
How often did a heart attack or stroke follow a visit?
<!--slot-->

1.  With the medicine there were 11,278 visits, and
    108 were followed by a heart attack or stroke.

    108 / 11,278 × 1,000 =
    9.6

2.  Without it: 152 of 14,812 visits.

    152 / 14,812 × 1,000 =
    10.3

{{% lectures/result %}}

In every 1,000 visits, 9.6 with the medicine and
10.3 without it were followed by one. The director's "just as
many" is about right.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{rate} = \frac{\text{events}}{\text{visits}} \times 1000$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
clinic <- read.csv("../../data/clinic.csv") # simulated
events <- tapply(clinic$event, clinic$medicine, sum)
visits <- table(clinic$medicine)
rate <- 1000 * events / as.vector(visits)
events
```

      0   1 
    152 108 

``` r
visits
```

        0     1 
    14812 11278 

``` r
round(rate, 1)
```

       0    1 
    10.3  9.6 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

"I have watched that medicine work," says the doctor. "You may both be right,"
says the statistician. "You are answering different questions."

## Three questions that sound alike

When a barometer's needle drops, rain is likely. Pushing the needle back up
keeps nobody dry. A thing can tell you what is coming without being a handle on
it.

Questions about patients come in three kinds.[^1] We can **describe**: what
followed the visits with the medicine? The sum above does that, correctly.

We can **predict**: after which visits is one likely? Age helps a lot.

After a visit by somebody aged 65 or more it happened
16 times in 1,000, under 55 only
6 times. That tells us whom to watch. It offers
nothing to do, since nobody can be made younger.

Or we can ask **what would happen if** we did something: how many heart attacks
and strokes with the medicine, and how many without? This **causal question** is
the director's, because paying for a medicine is doing something.

The three use one file and often the same arithmetic, so one is easily passed
off as another. What exactly would answer the third?

{{% lectures/code %}}

``` r
age_group <- cut(clinic$age, c(0, 54, 64, Inf),
  labels = c("under 55", "55 to 64", "65 and over"))
by_age <- 1000 * tapply(clinic$event, age_group, mean)
round(by_age, 1)
```

       under 55    55 to 64 65 and over 
            5.8         8.3        15.7 

{{% /lectures/code %}}

## Run the three years twice

Picture a film of our patients, and shoot it twice. In one version everybody starts the medicine at the first visit. In the
other, nobody ever does. The people, their ages and their habits are the same in
both. Apart from the play of chance, whatever ends differently is the
medicine's doing.

<figure id="fig-worlds">
<img src="figures/fig-worlds-1.svg" alt="Two panels of dots, each dot a person. Top, the question: two full blocks of the same 30 people, all taking the medicine on the left, none on the right. Bottom, the records: on the left only those who took it, mostly from the upper rows, on the right only the others. Each block has empty places where the other block has a person." loading="lazy">
<figcaption>Figure 1: A drawing of ideas, not data. The causal question shows everybody under both choices. Records show each person under one, so each group is a crowd with holes in it.</figcaption>
</figure>

A version that did not happen is **counterfactual**, "counter to the facts".
What would happen to one person with the medicine, and without, are their two
**potential outcomes**; [If They Had Not Quit](/lectures/statistics/causal/)
shows them with a question mark for each life not lived.[^2] A **causal
effect** is the difference between the two. For a crowd it sets a world against
a world: the same people, the same years, one thing changed.

Real life is filmed once. Our patients are invented, so the program that made
them can shoot both, here for half a million people like ours to keep luck out
of the count.

Of every 1,000 who take the medicine from the first visit, 89 have a
heart attack or stroke within three years. Of every 1,000 who never take it,
173 do.

{{% lectures/keynumber %}}
84
<!--slot-->

fewer heart attacks or strokes in 1,000 people over three years, if all took
the medicine from the first visit. True of the simulated clinic only.

{{% /lectures/keynumber %}}

Here, then, the doctor is right. Still, this average does not say which
84 people were spared.

{{% lectures/deeper %}}
In symbols, and what two worlds still cannot tell
<!--slot-->

Write \(Y^1\) for what happens to a person within three years on the medicine
from the first visit (1 for a heart attack or stroke, 0 for none), and \(Y^0\)
for what happens without it ever. \(A\) is what they got and \(Y\) what we saw.

- The effect on one person is <span class="lc-nowrap">\(Y^1 - Y^0\).</span> One of the two is never seen.
- The average causal effect is <span class="lc-nowrap">\(E[Y^1] - E[Y^0]\),</span> where \(E\) means the
  average over everybody.
- **Consistency** links the two to the records: \(Y = Y^a\) when <span class="lc-nowrap">\(A = a\).</span>

The two totals fix only the balance between people spared and people harmed:

$$P(\text{spared}) - P(\text{harmed}) = E[Y^0] - E[Y^1]$$

Here "spared" means \(Y^0 = 1\) and <span class="lc-nowrap">\(Y^1 = 0\),</span> "harmed" the reverse, and \(P\)
is a share of the crowd. With 89 and 173 in 1,000, one end is
84 spared and nobody harmed. The other end is 173 spared and
89 harmed, if nobody had an event in both worlds. Everything between fits
the same totals.

A simulation has to choose. Starting both runs from the same seed gave each
invented person the same luck in both, so we can count them.

Here 84 in 1,000 are spared and 0 are harmed. That is
our way of tying the luck: at every visit the medicine lowers the chance, so
with the same throw of the dice it cannot hurt. Another way would keep both
totals and change these two numbers. Who is spared needs assumptions that no
table of totals can check.

{{% lectures/code %}}

``` r
had <- function(run) tapply(run$event, run$patient, sum)
two <- table(with = had(all_take), without = had(none_take))
round(1000 * two / n_sim, 1)
```

        without
    with     0     1
       0 827.2  83.8
       1   0.0  89.0

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Why, then, do the director's records show next to nothing?

{{% lectures/code %}}

``` r
library(ggplot2)
crowd <- expand.grid(x = 1:5, y = 1:6) # 30 drawn people
set.seed(4) # who took it: more in the upper rows, no lot
took <- seq_len(30) %in% sample(30, 13, prob = crowd$y^2)
panel <- c("The question: one crowd, twice",
           "The records: one crowd, split")
# one block of the drawing: who is shown, and as what
block <- function(k, side, shown, medicine) {
  data.frame(panel = panel[k], x = crowd$x + 6.5 * side,
    y = crowd$y, is = ifelse(shown, medicine, "hole"))
}
dots <- rbind(
  block(1, 0, TRUE, "with"), block(1, 1, TRUE, "without"),
  block(2, 0, took, "with"), block(2, 1, !took, "without"))
dots$panel <- factor(dots$panel, panel)
heads <- data.frame(panel = factor(rep(panel, each = 2), panel),
  x = c(3, 9.5), y = 7.2,
  says = c("All take it", "None takes it",
           "Those who did", "Those who did not"))
ggplot(dots, aes(x, y)) +
  geom_point(aes(shape = is, colour = is), size = 3) +
  geom_text(data = heads, aes(label = says)) +
  scale_shape_manual(values = c(with = 17, without = 16,
                                hole = 1)) +
  scale_colour_manual(values = c(with = "#8a4b00",
    without = "#0f7981", hole = "#b4b7ba")) +
  facet_wrap(~panel, ncol = 1) +
  coord_cartesian(ylim = c(0.6, 7.5)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(), legend.position = "none",
        panel.grid.major = element_blank())
```

``` r
source("../../data/clinic.R") # the program behind the file
n_sim <- 5e5
# the same seed twice: the same people in both worlds
set.seed(2022)
all_take <- follow(n_sim, function(visit) 1, leaving = FALSE)
set.seed(2022)
none_take <- follow(n_sim, function(visit) 0, leaving = FALSE)
risk <- 1000 * c(all = sum(all_take$event),
                 none = sum(none_take$event)) / n_sim
round(risk, 1)
```

      all  none 
     89.0 172.8 

{{% lectures/then %}}
In symbols, and what two worlds still cannot tell
{{% /lectures/then %}}
{{% /lectures/code %}}

## The records compare two different crowds

Look at the bottom of <a href="#fig-worlds" class="quarto-xref">Figure 1</a>. Visits with the medicine and visits without
it are different visits, of different people or of one person at different
times. No lot decided which was which. Somebody did, visit by visit.

To set the records beside the two worlds, we count the worlds in the director's
way, per 1,000 visits.

<figure id="fig-riddle">
<img src="figures/fig-riddle-1.svg" alt="Heart attacks or strokes per 1,000 visits, in two rows. Records: 9.6 with the medicine and 10.3 without, with wide overlapping intervals. Two worlds: 7.8 if all take it and 15.7 if none does, far apart." loading="lazy">
<figcaption>Figure 2: Simulated patients. In the records, visits with and without the medicine fare alike. In the two worlds, taking it halves the rate. Lines on the records are 95% confidence intervals.</figcaption>
</figure>

The records put the rate with the medicine at 0.93 times the rate
without (95% confidence interval 0.73 to
1.19). The two worlds give 0.49, far
outside that range, so bad luck is a poor excuse.

The director's sum is correct. It says what followed the visits that happened to
be with the medicine, and without. It does not say what would happen if we gave
it, or did not. Real records would not warn you, since nobody can draw the lower
half of that figure for them. Why the halves differ here, and how to get from
one to the other, we leave open until
[The Doctor Reacts](/lectures/causal-inference/time-varying/). Meanwhile, records like
these are no reason for anybody to stop a medicine.

{{% lectures/takeaway %}}

A difference between two groups is a fact about the records. A causal effect is
a difference between two worlds that hold the same people.

{{% /lectures/takeaway %}}

A group can stand in for a whole world when a lot decides who joins it. Such
groups are **exchangeable**: had they swapped treatments, we would expect the
same results the other way round. That is what a
[randomised trial](/lectures/statistics/design/) buys.

{{% lectures/deeper %}}
Why a lot works, and the interval for the records
<!--slot-->

If a lot decides <span class="lc-nowrap">\(A\),</span> then \(A\) has nothing to do with \(Y^1\) or <span class="lc-nowrap">\(Y^0\).</span>
By consistency the treated show us <span class="lc-nowrap">\(Y^1\),</span> and by the lot they are like
everybody:

$$E[Y \mid A = 1] = E[Y^1 \mid A = 1]$$

$$E[Y^1 \mid A = 1] = E[Y^1]$$

\(E[Y \mid A = 1]\) is the average among those who got it. The same holds for
<span class="lc-nowrap">\(A = 0\).</span> Without a lot the second line fails. The gap between the two groups,
<span class="lc-nowrap">\(E[Y \mid A = 1] - E[Y \mid A = 0]\),</span> is then a sum of two parts:

$$\text{gap} = T + S$$

$$T = E[Y^1 - Y^0 \mid A = 1]$$

$$\begin{aligned}
S = {} & E[Y^0 \mid A = 1] \\
       & {} - E[Y^0 \mid A = 0]
\end{aligned}$$

\(T\) is the effect in those treated. \(S\) is how far the groups would have
differed had neither been treated.

**The interval.** A patient has at most one event, and counts at a visit only if
still free of one. So each visit can be treated as a fresh trial of its own
chance. Events are rare, and so the logarithm of the ratio of rates has standard error
<span class="lc-nowrap">\(\sqrt{1/a_1 + 1/a_0}\),</span> where \(a_1\) and \(a_0\) are the two counts of
events. Redrawing whole patients checks it.

It gives 0.72 to 1.20, close to the formula.
Some patients stopped coming. Both sums leave their later visits out, which is
safe only if those who left were at the same risk as those who stayed.

{{% lectures/code %}}

``` r
per <- rowsum(with(clinic, cbind(
  e1 = event * medicine, v1 = medicine,
  e0 = event * (1 - medicine), v0 = 1 - medicine)),
  clinic$patient)
set.seed(1)
again <- replicate(2000, {
  s <- colSums(per[sample(nrow(per), replace = TRUE), ])
  (s[["e1"]] / s[["v1"]]) / (s[["e0"]] / s[["v0"]])
})
round(quantile(again, c(0.025, 0.975)), 2)
```

     2.5% 97.5% 
     0.72  1.20 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
per_visit <- function(run) 1000 * mean(run$event)
world <- c(per_visit(all_take), per_visit(none_take))
panel <- c("The records", "The two worlds")
panel <- factor(panel, panel)
who <- c("With the\nmedicine", "Without it")
who <- factor(who, rev(who))
both <- data.frame(panel = rep(panel, each = 2),
  who = factor(rep(rev(levels(who)), 2), levels(who)),
  y = c(rate[["1"]], rate[["0"]], world),
  k = c(events[["1"]], events[["0"]], NA, NA))
both$low <- both$y * exp(-1.96 / sqrt(both$k))
both$high <- both$y * exp(1.96 / sqrt(both$k))
ggplot(both, aes(y, who, colour = who, shape = who)) +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.25,
                orientation = "y", na.rm = TRUE) +
  geom_point(size = 3.5) +
  geom_text(aes(label = sprintf("%.1f", y)), vjust = -0.8) +
  facet_wrap(~panel, ncol = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_x_continuous(limits = c(0, 18)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 0.9))) +
  labs(x = "Events per 1,000 visits", y = NULL) +
  theme(legend.position = "none")
```

{{% lectures/then %}}
Why a lot works, and the interval for the records
{{% /lectures/then %}}
{{% /lectures/code %}}

## Fewer by how much?

A real trial, this time. In the 1980s, 17,187 patients in hospital with a
suspected heart attack drew lots, for aspirin, for a drug that dissolves clots,
for both or for neither.[^3] We look at aspirin, 160 mg a day for a month,
against dummy tablets. The question is all there: these people, that tablet
or a dummy, death from disease of heart or blood vessels, within five weeks.

"A fifth off" in a shop window does not say what you save until you know the
price. Risk is the same.

{{% lectures/walkthrough id="2" %}}
How many fewer deaths with aspirin?
<!--slot-->

1.  On dummy tablets 1,016 of 8,600 died, on aspirin
    804 of 8,587.

    dummy: 11.81 in 100

    aspirin: 9.36 in 100

2.  Subtract.

    11.81 − 9.36 =
    2.45 fewer in 100

3.  Or divide.

    9.36 / 11.81 = 0.79

4.  How many must take it for one death fewer in five weeks?

    100 / 2.45 = 41

{{% lectures/result %}}

With aspirin, 2.45 fewer in 100 died within five weeks
(95% confidence interval 1.5 to
3.4). The risk was 0.79 times that on
dummy tablets (0.73 to 0.87).

{{% /lectures/result %}}
{{% lectures/formula %}}

$$RD = p_0 - p_1$$

$$RR = \frac{p_1}{p_0}$$

$$NNT = \frac{1}{RD}$$

\(p_1\) is the share who died on aspirin, \(p_0\) on dummy tablets.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
isis <- read.csv("../../data/isis2.csv") # a real trial
arm <- aggregate(cbind(deaths, patients) ~ aspirin, isis, sum)
p <- arm$deaths / arm$patients # dummy first, then aspirin
arm
```

      aspirin deaths patients
    1       0   1016     8600
    2       1    804     8587

``` r
difference <- p[1] - p[2]
ratio_isis <- p[2] / p[1]
c(100 * p, fewer_per_100 = 100 * difference,
  ratio = ratio_isis, treat_for_one = 1 / difference)
```

                                fewer_per_100         ratio treat_for_one 
       11.8139535     9.3629906     2.4509629     0.7925366    40.8002908 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That is a **risk difference**, a **risk ratio** and a **number needed to
treat**. The ratio is silent about how many, and the difference is what a budget
buys, so a question should say which it wants. The trial says nothing about who
should take aspirin on an ordinary day.

{{% lectures/deeper %}}
Intervals for a difference, a ratio and a number to treat
<!--slot-->

With \(d\) deaths among \(n\) patients in each group and <span class="lc-nowrap">\(p = d/n\):</span>

$$SE(RD) = \sqrt{v_1 + v_0}$$

$$v = \frac{p \, (1 - p)}{n}$$

$$SE(\ln RR) = \sqrt{u_1 + u_0}$$

$$u = \frac{1}{d} - \frac{1}{n}$$

The small numbers say which group: 1 for aspirin, 0 for dummy tablets.
The 95% limits are <span class="lc-nowrap">\(RD \pm 1.96\, SE\),</span> and
<span class="lc-nowrap">\(\exp(\ln RR \pm 1.96\, SE)\).</span> For the number needed to treat, turn the limits
of the difference upside down: 30 to 65.
That works only while the interval for the difference stays clear of zero.

A model with a log link must agree on the ratio.

The **odds ratio** is 0.77: the odds are cut by
23%, the figure that the trial reports. It
lies a little further from 1 than the risk ratio. The intervals treat the two
groups as independent samples. We added up over the other drug, which is safe
here because aspirin's gain was much the same with and without it.

{{% lectures/code %}}

``` r
fit <- glm(cbind(deaths, patients - deaths) ~ aspirin,
           binomial("log"), arm)
round(exp(c(coef(fit)[[2]], confint.default(fit)[2, ])), 3)
```

            2.5 % 97.5 % 
     0.793  0.726  0.865 

``` r
odds <- p / (1 - p)
c(odds_ratio = odds[2] / odds[1])
```

    odds_ratio 
     0.7711052 

``` r
# aspirin without and with the other drug
round(with(isis, tapply(100 * deaths / patients,
  list(clot_drug = streptokinase, aspirin = aspirin), sum)), 1)
```

             aspirin
    clot_drug    0    1
            0 13.2 10.7
            1 10.4  8.0

{{% /lectures/code %}}
{{% /lectures/deeper %}}

That gain holds for people like those. What about others?

## Whose average?

An average depends on who is in the room. Split the invented patients into
those who smoke or have diabetes, and the rest.

{{% lectures/walkthrough id="3" %}}
How many fewer in 1,000, for two kinds of patient?
<!--slot-->

1.  Neither smoker nor diabetic: 124 without the medicine,
    61 with it.

    63 fewer in 1,000, ratio
    0.49

2.  Smoker, diabetic or both: without it 245, and with it
    only 130.

    115 fewer, ratio
    0.53

3.  Everybody: 40 in 100 are of the second kind. Mix the two in those shares.

    0.60 × 63 +
    0.40 × 115 = 84

{{% lectures/result %}}

The ratios are close, yet in the second kind of patient the medicine spares
almost twice as many.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$RD = s_1 RD_1 + s_2 RD_2$$

\(s\) is each kind's share of the crowd, and \(RD\) its risk difference.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# the risk per 1,000 for each kind of person, in one world
by_kind <- function(run) {
  had <- tapply(run$event, run$patient, sum)
  first <- run[run$visit == 0, ]
  kind <- ifelse(first$smoker | first$diabetes,
                 "either", "neither")
  c(1000 * tapply(had, kind, mean),
    share = mean(kind == "either"))
}
kinds <- rbind(none = by_kind(none_take),
               all = by_kind(all_take))
round(kinds, 2)
```

         either neither share
    none 245.49  124.05   0.4
    all  130.37   61.25   0.4

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

There is no "the effect" until we say in whom. Three choices come up again and
again:

- **Everybody.** What if a rule reached all of them?
- **Those who did it.** What if they had not?
- **Those who could go either way.** These are the people a nudge might tip.

To see all three, take real records of US smokers, some of whom had stopped by a
second examination years later. How much weight did stopping add? We weight them
as [If They Had Not Quit](/lectures/statistics/causal/) does.

{{% lectures/table %}}
<div class="table-scroll">

| In whom             | Extra kg | 95% interval |
|:--------------------|---------:|-------------:|
| Everybody           |      3.4 |   2.5 to 4.4 |
| Those who stopped   |      3.3 |   2.4 to 4.3 |
| Could go either way |      3.5 |   2.6 to 4.4 |

</div>
<!--slot-->
US smokers: weight gained because of stopping, for three crowds, if the nine things measured account for who stopped.
{{% /lectures/table %}}

Here the three answers are nearly the same. They need not be,
when an effect differs much between people and those who choose it are unusual.
And stopping smoking is worth far more than some kilos.

For people who would always do a thing, or never, records cannot show the other
road. That everybody we ask about had some chance of either is called
**positivity**.

{{% lectures/deeper %}}
Naming the crowd: three estimands
<!--slot-->

An **estimand** is the exact quantity asked for, fixed before any method. With
\(L\) for what was measured about a person and \(e(L)\) for their chance of
stopping:

$$ATE = E[Y^1 - Y^0]$$

$$ATT = E[Y^1 - Y^0 \mid A = 1]$$

$$ATO = \frac{E[h \, (Y^1 - Y^0)]}{E[h]}$$

with <span class="lc-nowrap">\(h = e(L) (1 - e(L))\),</span> largest for a chance of one half. Each has its own
weights:

<div class="table-scroll">

| Crowd                   | If stopped       | If not             |
|:------------------------|:-----------------|:-------------------|
| Everybody (ATE)         | \(\dfrac{1}{e}\) | \(\dfrac{1}{1-e}\) |
| Those who stopped (ATT) | \(1\)            | \(\dfrac{e}{1-e}\) |
| Either way (ATO)        | \(1-e\)          | \(e\)              |

</div>

To see whom a set of weights speaks about, weigh the people by them.

The mean age is 43.7 years among everybody,
46.2 among those who stopped and 45.2 in the
overlap crowd. No estimated chance passes 0.78, so nearly anybody
here could go either way to some degree. [Nobody to Compare
With](/lectures/causal-inference/overlap/) meets data where that fails.

All three rest on **exchangeability** given <span class="lc-nowrap">\(L\),</span> **positivity** and
**consistency**. The first is an assumption that these records cannot test.

**For a protocol**, the director's estimand in one sentence: "The difference in
the three-year risk of heart attack or stroke, among untreated adults with high
blood pressure, had all started the medicine at the first visit and kept it,
against had none ever started it."

{{% lectures/code %}}

``` r
e <- fitted(glm(model_quit, binomial, smokers))
crowds <- list(everybody = 1, quitters = e, either = e * (1 - e))
round(sapply(crowds, function(h) {
  h <- rep(h, length.out = nrow(smokers))
  c(age = weighted.mean(smokers$age, h),
    cigarettes = weighted.mean(smokers$cigarettes, h))
}), 1)
```

               everybody quitters either
    age             43.7     46.2   45.2
    cigarettes      20.5     18.6   19.5

``` r
range(e)
```

    [1] 0.05100076 0.77688870

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Averaged over whom is settled. Over how long?

{{% lectures/code %}}

``` r
nhefs <- read.csv("../../data/nhefs.csv")
smokers <- nhefs[!is.na(nhefs$gain), ]
model_quit <- quit ~ sex + race + age + I(age^2) +
  factor(education) + cigarettes + I(cigarettes^2) +
  years + I(years^2) + exercise + active +
  weight_71 + I(weight_71^2)
# the weighted gap in gain, for three crowds
whose <- function(d) {
  e <- fitted(glm(model_quit, binomial, d))
  q <- d$quit
  gap <- function(w) {
    weighted.mean(d$gain[q == 1], w[q == 1]) -
      weighted.mean(d$gain[q == 0], w[q == 0])
  }
  c(everybody = gap(ifelse(q == 1, 1 / e, 1 / (1 - e))),
    quitters = gap(ifelse(q == 1, 1, e / (1 - e))),
    either = gap(ifelse(q == 1, 1 - e, e)))
}
estimate <- whose(smokers)
set.seed(1)
redrawn <- replicate(2000, whose(
  smokers[sample(nrow(smokers), replace = TRUE), ]))
limits <- apply(redrawn, 1, quantile, c(0.025, 0.975))
round(rbind(estimate, limits), 2)
```

             everybody quitters either
    estimate      3.44     3.34   3.46
    2.5%          2.50     2.39   2.56
    97.5%         4.41     4.33   4.40

{{% lectures/then %}}
Naming the crowd: three estimands
{{% /lectures/then %}}
{{% /lectures/code %}}

## By when?

Count deaths over a hundred years and no medicine saves anybody, since in both
worlds everybody is dead. A causal question needs a closing date.

<figure id="fig-time">
<img src="figures/fig-time-1.svg" alt="Two rising lines from month 0 to month 36. When nobody takes the medicine the count reaches 173 per 1,000, when all take it 89. The lines start together and draw apart." loading="lazy">
<figcaption>Figure 3: Simulated patients, two worlds: people with a heart attack or stroke so far, in every 1,000. The gap widens month by month.</figcaption>
</figure>

In <a href="#fig-time" class="quarto-xref">Figure 3</a>, after three months the medicine has spared 3 people in
1,000. After a year it is 28, and after three years 84.
Even the ratio moves, from 0.79 to
0.55 to 0.52, because in this invented
world the medicine needs until the next visit to do most of its work. So say which
date you mean. Our file stops at three years.

{{% lectures/code %}}

``` r
so_far <- function(run) {
  c(0, 1000 * cumsum(tapply(run$event, run$visit, sum)) / n_sim)
}
months <- seq(0, 36, 3)
curve <- data.frame(month = rep(months, 2),
  y = c(so_far(none_take), so_far(all_take)),
  who = rep(c("Nobody takes it", "All take it"), each = 13))
ends <- curve[curve$month == 36, ]
ggplot(curve, aes(month, y, colour = who)) +
  geom_line(aes(linetype = who), linewidth = 0.9) +
  geom_point(aes(shape = who), size = 2.5) +
  geom_text(data = ends, aes(label = who), hjust = 1,
            nudge_y = c(14, 18)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(17, 16)) +
  scale_x_continuous(breaks = seq(0, 36, 6)) +
  scale_y_continuous(limits = c(0, 200)) +
  labs(x = "Months from the first visit",
       y = "Events per 1,000 people") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## "Lose weight" is not something you can do to people

"Our patients should weigh less," says the health officer. "How many heart
attacks would that save?"

"Weigh less how?" asks the statistician. Eating less, surgery, illness and
taking up smoking all move the scales, and each makes a second film with its own
ending.[^4] A causal question needs an **action**, something a person could
carry out or a trial could order.

{{% lectures/table %}}
<div class="table-scroll">

| Not yet an action    | An action                              |
|:---------------------|:---------------------------------------|
| lose weight          | see a dietitian monthly for a year     |
| lower blood pressure | start this tablet and keep taking it   |
| smoke less           | halve the daily cigarettes from Monday |

</div>
<!--slot-->
A result on the left, something to do on the right.
{{% /lectures/table %}}

The records must match the action too: what we saw in those who did it has to be
what would happen if we had them do it. This is **consistency**, and it means
little when "it" was ten different things. No rule says how exact is exact
enough; that takes people who know the subject.[^5] In our clinic, "start
at the first visit" is one action and "start when the doctor sees fit" another.

## When your treatment is my business

Whether a child catches measles depends on the child's own vaccination and
[on how many others had theirs](/lectures/community-epidemiology/transmission/). This is
**interference**, and then a question has to say what everybody else
gets.[^6] At our clinic we assume none: one patient's tablets do
nothing to another's arteries.

## The question, written down

Before choosing any method, it pays to say exactly which action, in which
people.[^7]

{{% lectures/table %}}
<div class="table-scroll">

| The part | The director's question                            |
|:---------|:---------------------------------------------------|
| Who      | people with high blood pressure, untreated         |
| Action   | start the medicine at the first visit, and keep it |
| Against  | never start it                                     |
| Outcome  | a heart attack or stroke                           |
| By when  | three years                                        |
| Measure  | how many fewer in 1,000                            |

</div>
<!--slot-->
Six lines that turn "does it work?" into something that has an answer.
{{% /lectures/table %}}

In the invented clinic the answer is 84 fewer in 1,000. Subtracting in
the records does not give it.

The director reads the table twice. "Fine. Now get me that number from the
files, without your second take."

For that we must compare people who are alike in what matters. Taking everything
in the file into account is tempting, and
[it can do harm](/lectures/community-epidemiology/confounding/). We know what we ask. What
must we hold still to answer it? We begin by
[drawing what leads to what](/lectures/causal-inference/diagrams/).[^8]

[^1]: Hernán, M. A., Hsu, J., & Healy, B. (2019). A second chance to get
    causal inference right: a classification of data science tasks. *CHANCE*,
    32(1), 42-49. <https://doi.org/10.1080/09332480.2019.1579578>

[^2]: Rubin, D. B. (1974). Estimating causal effects of treatments in
    randomized and nonrandomized studies. *Journal of Educational Psychology*,
    66(5), 688-701. <https://doi.org/10.1037/h0037350>

[^3]: ISIS-2 Collaborative Group (1988). Randomised trial of intravenous
    streptokinase, oral aspirin, both, or neither among 17,187 cases of
    suspected acute myocardial infarction: ISIS-2. *The Lancet*, 332(8607),
    349-360. <https://doi.org/10.1016/S0140-6736(88)92833-4>

[^4]: Hernán, M. A., & Taubman, S. L. (2008). Does obesity shorten life?
    The importance of well-defined interventions to answer causal questions.
    *International Journal of Obesity*, 32(S3), S8-S14.
    <https://doi.org/10.1038/ijo.2008.82>

[^5]: Hernán, M. A., & Robins, J. M. *Causal Inference: What If*, chapters
    1 and 3, free at <https://miguelhernan.org/whatifbook>.

[^6]: Hudgens, M. G., & Halloran, M. E. (2008). Toward causal
    inference with interference. *Journal of the American Statistical
    Association*, 103(482), 832-842.
    <https://doi.org/10.1198/016214508000000292>

[^7]: Goetghebeur, E., le Cessie, S., De Stavola, B., Moodie, E. E., &
    Waernbaum, I. (2020). Formulating causal questions and principled
    statistical answers. *Statistics in Medicine*, 39(30), 4922-4948.
    <https://doi.org/10.1002/sim.8741>

[^8]: Further reading, with R: Barrett, M., D'Agostino McGowan, L., &
    Gerke, T. *Causal Inference in R*. <https://www.r-causal.org/>
