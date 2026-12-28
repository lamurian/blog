---
title: The Same Question, Another Person
description: >-
  Adults told of a heart condition score higher on a depression questionnaire.
  Before comparing the scores, we check that the nine questions work as the same
  ruler in both groups, and find one that does not quite: being tired.
date: 2023-08-26T00:00:00.000Z
weight: 90
tags:
  - psychology
  - measurement
  - factor-analysis
  - r
math: true
aliases:
  - /lectures/stats-in-psych/invariance/
  - /lectures/stats-in-psych/invariance/slide/
params:
  kind: lecture
---


At the heart clinic where you look after the numbers, the doctor has put two
averages side by side. Adults who have been told of a heart condition score
higher on a depression questionnaire than adults who have not. "So they are more
depressed," says the doctor.

"Or it is another ruler," says [the
psychologist](/lectures/psychological-statistics/constructs/), who wants to know
how badly we measure before believing that. "Think of two kitchen scales. One
shows
200 grams when nothing is on it. The other is marked in pounds, although you
believe that it shows kilograms. Put a bag of flour on each and the numbers
differ, whether or not the flour does."

A questionnaire can be a scale of this kind. "I feel tired" may mean a poor week
to one person and a body that cannot climb stairs to another. The questionnaire
in the doctor's averages is the **PHQ-9**, which asks nine times how often
something has bothered you in the last two weeks. Each answer runs from 0 (not at
all) to 3 (nearly every day), and the nine add up to a depression score from 0
to 27. Before anybody compares that score across the two groups, we need to know
that the questions work in the same way for both.

The answers come from US adults interviewed for a national health
survey,[^1] and none of them is a patient of ours. We took everybody of 20
or older who had ever been told of coronary heart disease or a heart attack and
had answered all nine questions, and as many others **matched** to them on sex
and age. The groups were built to be alike, and their figures do not describe
the whole country.

## The doctor compares two totals

The quick way is to add up each person's nine answers and compare the two
groups' averages.

The 2,527 adults with a heart
condition average 4.38 points, and as many without one
average 2.71. The difference is
1.67 points, and plausible values run from
1.41 to 1.92 (a 95%
confidence interval). A
[t-test](/lectures/biostatistics/par-meandiff/) adds that if the two true
averages were equal, a difference this large would almost never turn up. The
doctor stops here.

The test takes for granted that a point means the same in both groups, and it has
no way to tell whether that is so. The survey also picked people in clusters and
with unequal chances, which we ignore, so the true uncertainty is probably
larger than shown.

{{% lectures/code %}}

``` r
nhanes <- read.csv("../../data/nhanes.csv")
nhanes$group <- factor(nhanes$heart,
  labels = c("no heart condition", "heart condition"))
questions <- paste0("phq", 1:9)
nhanes$total <- rowSums(nhanes[questions])
table(nhanes$group)
```

    no heart condition    heart condition 
                  2527               2527 

``` r
naive <- t.test(total ~ group, data = nhanes)
naive
```

        Welch Two Sample t-test

    data:  total by group
    t = -12.708, df = 4704.9, p-value < 2.2e-16
    alternative hypothesis: true difference in means between group no heart condition and group heart condition is not equal to 0
    95 percent confidence interval:
     -1.923936 -1.409662
    sample estimates:
    mean in group no heart condition    mean in group heart condition 
                            2.714681                         4.381480 

{{% /lectures/code %}}

## Three ways for a ruler to differ

A **factor model**, as in
[Now Commit to It](/lectures/psychological-statistics/cfa/), supposes hidden
quantities that push the answers up or down. For one questionnaire we use a
single one, here called depression, for all nine answers. We see the answers and
never the quantity.

For one question you can draw that push as a line: the higher the hidden level,
the higher the answer that we expect. Two groups share a ruler when they share
the line. <a href="#fig-lines" class="quarto-xref">Figure 1</a> shows two ways to fail.

<figure id="fig-lines">
<img src="figures/fig-lines-1.svg" alt="Three small panels, each with a solid line for group A and a dashed line for group B, rising from left to right. In the first, same ruler, the two lines lie on each other. In the second, other marks, the dashed line is steeper. In the third, other zero, the lines are parallel and the dashed one lies higher." loading="lazy">
<figcaption>Figure 1: A drawing with no data behind it. The answer expected to one question, at each hidden level, in two groups. Only when the lines lie on each other is the ruler the same.</figcaption>
</figure>

A whole questionnaire can differ in three ways, and we check them in turn.
**Invariance** means staying the same.

1.  **Which questions belong together.** In both groups, the nine answers should
    follow one hidden quantity, which is **configural** invariance.
2.  **The marks on the ruler.** The lines should be equally steep. The steepness
    is a question's **loading**, and this is **metric** invariance.
3.  **The zero of the ruler.** At the same hidden level, both groups should give
    on average the same answer. The height of that line is the question's
    **intercept**, and this is **scalar** invariance.

<div class="table-scroll">

| The same in both groups | What you may then compare |
|----|----|
| which questions belong together | no numbers yet |
| and the marks | how the hidden quantity goes with other things |
| and the zeros | average levels too |

</div>

The doctor wants to compare averages, so all three have to hold.

{{% lectures/code %}}

``` r
library(ggplot2)
cases <- c("same ruler", "other marks", "other zero")
drawing <- expand.grid(hidden = c(-2, 2),
  group = c("Group A", "Group B"), case = factor(cases, cases))
b <- drawing$group == "Group B"
slope <- 0.4 + 0.25 * (b & drawing$case == cases[2])
start <- 1.4 + 0.6 * (b & drawing$case == cases[3])
drawing$answer <- start + slope * drawing$hidden
ggplot(drawing, aes(hidden, answer, colour = group,
                    linetype = group)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~case) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = c(-2, 0, 2)) +
  scale_y_continuous(limits = c(0, 3)) +
  labs(x = "Hidden level", y = "Expected answer",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## Force the rulers to be equal

We fit the model to both groups at once, three times. First each group gets its
own marks and zeros. Then we force the marks to be equal, and after that the
zeros too. If an equality is false, the model should describe the answers worse.

The **comparative fit index** (CFI) sums up how well it describes them. It is 0
for a model no better than supposing that the nine questions have nothing to do
with each other, and 1 at best.

{{% lectures/walkthrough id="1" %}}
How much worse does the model get when the rulers are forced equal?
<!--slot-->

1.  Start with each group free to have its own ruler, which gives this CFI.

    0.9425

2.  Force the marks to be equal, and the CFI falls by this much.

    0.9425 − 0.9423 =
    0.0002

3.  Force the zeros to be equal as well, and it falls again.

    0.9423 − 0.9384 =
    0.0039

4.  Compare each fall with the usual limit.

    0.01

{{% lectures/result %}}

Both falls stay well inside the usual limit. By that habit, the ruler passes.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
what <- c("cfi.robust", "rmsea.robust", "srmr",
          "chisq.scaled", "df.scaled")
fits <- list(configural = configural, metric = metric,
             scalar = scalar)
shown <- t(sapply(fits, fitMeasures, what))
round(shown, 3)
```

               cfi.robust rmsea.robust  srmr chisq.scaled df.scaled
    configural      0.943        0.076 0.037      390.264        54
    metric          0.942        0.071 0.041      386.907        62
    scalar          0.938        0.069 0.043      440.894        70

``` r
round(diff(shown[, 1:3]), 4) # change from the step before
```

           cfi.robust rmsea.robust   srmr
    metric    -0.0002       -0.005 0.0035
    scalar    -0.0039       -0.002 0.0017

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The starting point matters too. A CFI of 0.943 says
that one hidden quantity describes these answers reasonably, and no better.

{{% lectures/code %}}

``` r
library(lavaan)
model <- paste("depression =~",
               paste(questions, collapse = " + "))
model
```

    [1] "depression =~ phq1 + phq2 + phq3 + phq4 + phq5 + phq6 + phq7 + phq8 + phq9"

``` r
fit <- function(..., spec = model)
  cfa(spec, data = nhanes, group = "group",
      estimator = "MLR", std.lv = TRUE, ...)
configural <- fit()
metric <- fit(group.equal = "loadings")
scalar <- fit(group.equal = c("loadings", "intercepts"))
```

{{% lectures/then %}}
How much worse does the model get when the rulers are forced equal?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two tests, two answers

There is also a formal test, and it seems to disagree. If the marks were exactly
equal, differences at least this large would turn up in about
35 such surveys in 100
(p = 0.35), so it finds nothing against them, which
falls short of proving them equal. Against equal zeros it objects loudly. If they
were exactly equal, a misfit this large would almost never turn up (p below
0.001).

The two checks answer different questions. A jeweller's scale will show that two
bags of sugar never weigh quite the same, while a cook only needs to know whether
the cake will notice. The formal test asks whether the equalities are **exactly**
true, and with 5,054 people it can see very
small departures. The change in CFI asks how much **worse the description**
gets, and in computer simulations it depended little on the number of
people.[^2]

The limit of 0.01 is a habit that some would tighten to 0.002, and by that
stricter rule the third step fails.[^3]

{{% lectures/deeper %}}
How the models were fitted and judged
<!--slot-->

`lavaan` fits one model to several groups at once, and `group.equal` says what
must be the same in each. `MLR` is maximum likelihood with standard errors and
tests that allow for answers that are far from bell-shaped. It assumes that
people answer independently. `std.lv = TRUE` sets the unit of the hidden
quantity: in the group without a heart condition it has mean 0 and standard
deviation (SD) 1. With equal loadings you may compare relations across groups,
such as slopes and covariances of the hidden quantity. Once loadings and intercepts are held equal, the other group
gets a mean and a spread of its own, in that unit.

First, the model with nothing held equal. A **standardised loading** says how
closely a question follows the hidden quantity, where 1 would be perfectly.

{{% lectures/table %}}
<div class="table-scroll">

| Question           | No heart condition | Heart condition |
|:-------------------|-------------------:|----------------:|
| little interest    |               0.64 |            0.69 |
| feeling down       |               0.74 |            0.79 |
| sleep              |               0.51 |            0.59 |
| tired              |               0.65 |            0.63 |
| appetite           |               0.53 |            0.61 |
| feeling a failure  |               0.65 |            0.71 |
| concentration      |               0.63 |            0.63 |
| slow or restless   |               0.53 |            0.59 |
| death or self-harm |               0.49 |            0.48 |

</div>
<!--slot-->
US adults: standardised loadings in each group alone.
{{% /lectures/table %}}

Every question follows the hidden quantity in both groups, and the two columns
look much alike.

{{% lectures/table %}}
<div class="table-scroll">

| Model           |   CFI | RMSEA |  SRMR |
|:----------------|------:|------:|------:|
| All free        | 0.943 | 0.076 | 0.037 |
| Marks equal     | 0.942 | 0.071 | 0.041 |
| Marks and zeros | 0.938 | 0.069 | 0.043 |

</div>
<!--slot-->
The three fits. RMSEA and SRMR measure misfit: lower is better.
{{% /lectures/table %}}

RMSEA even improves a little as we add equalities. It counts misfit for each
degree of freedom, so constraints that add little misfit can lower it.

The formal test is a **chi-squared difference test**. Each step is compared with
the one before, and the statistic is scaled as `MLR` requires: metric against
configural, 8.9 on
8 degrees of freedom (one for each equality added); scalar
against metric,
58.7 on 8. `lavaan` warns
that its column `Chisq` holds the uncorrected statistics, so do not subtract them
by hand.

The habit of accepting a fall in CFI of up to 0.01 rests on simulation work.
Cheung and Rensvold proposed changes in CFI and two related measures for this
purpose, and Chen studied such limits further.[^4] A review reports that Chen
suggested as a companion a rise in RMSEA of no more than 0.015. The same review
finds no agreement on the best limits.

{{% lectures/code %}}

``` r
items <- c("little interest", "feeling down", "sleep", "tired",
  "appetite", "feeling a failure", "concentration",
  "slow or restless", "death or self-harm")
std <- standardizedSolution(configural)
loadings <- matrix(std$est.std[std$op == "=~"], nrow = 9,
  dimnames = list(items, levels(nhanes$group)))
round(loadings, 2)
```

                       no heart condition heart condition
    little interest                  0.64            0.69
    feeling down                     0.74            0.79
    sleep                            0.51            0.59
    tired                            0.65            0.63
    appetite                         0.53            0.61
    feeling a failure                0.65            0.71
    concentration                    0.63            0.63
    slow or restless                 0.53            0.59
    death or self-harm               0.49            0.48

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
lrt <- lavTestLRT(configural, metric, scalar)
lrt
```

    Scaled Chi-Squared Difference Test (method = "satorra.bentler.2001")

    lavaan NOTE:
        The "Chisq" column contains standard test statistics, not the
        robust test that should be reported per model. A robust difference
        test is a function of two standard (not robust) statistics.
     
               Df   AIC   BIC   Chisq Chisq diff Df diff Pr(>Chisq)    
    configural 54 86603 86955  922.60                                  
    metric     62 86614 86915  950.06      8.936       8     0.3477    
    scalar     70 86661 86909 1012.55     58.688       8  8.426e-10 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

{{% lectures/then %}}
How the models were fitted and judged
{{% /lectures/then %}}
{{% /lectures/code %}}

## One question stands out

A small fall can still hide one bad question. A second check therefore takes each
"must be equal" rule in turn and asks how much better the model would fit without
it. The larger its number, the more that rule hurts.

One rule stands far above the rest: the equal zero for "feeling tired or having
little energy". Its number is 41.8, and the next
largest is 8.4.

For each question, the picture marks how far apart the average
answers of the two groups are, and how far apart they would be if both used one
ruler and differed only in their hidden level.

<figure id="fig-items">
<img src="figures/fig-items-1.svg" alt="Nine rows, one for each question. In most rows the circle for the survey and the cross for one shared ruler lie close together. In the row tired the circle lies far to the right of the cross, and in the row sleep somewhat to the right." loading="lazy">
<figcaption>Figure 2: US adults: how much higher the group with a heart condition averages on each question (circles), and what one shared ruler would predict (crosses). Tiredness is furthest apart.</figcaption>
</figure>

In <a href="#fig-items" class="quarto-xref">Figure 2</a> most crosses lie near their circles. For tiredness the gap in the
survey is clearly larger than one shared ruler can produce. Sleep is out too, by
less, and some questions about mood fall short of their crosses. The last row is
item 9 of the PHQ-9, which asks about thoughts of being better off dead or of
self-harm. Had a patient of a clinic ticked anything there but "not at all",
somebody would go to that patient the same day.

{{% lectures/deeper %}}
The search for the odd question, and its cautions
<!--slot-->

The check is called a **score test**, and `lavTestScore()` runs it. It asks how
much the chi-squared of the scalar model would drop if one equality were freed.
The small p-values of the other equalities need care. We ran 18
tests on many people, and `lavaan` computes this one without the `MLR`
correction, as a warning says when you run it. To free an equality, name it in
`group.partial`.

You will also meet **modification indices** (`modindices()`). They ignore
equality constraints, so for this question the score test is the tool. And since
the data chose which rule to free, what follows is a finding to repeat in new
data.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
off <- function(m) {
  pars <- parTable(m)
  test <- lavTestScore(m)$uni
  row <- match(test$lhs, pars$plabel)
  intercept <- pars$op[row] == "~1"
  data.frame(
    item = ifelse(intercept, pars$lhs[row], pars$rhs[row]),
    held = ifelse(intercept, "intercept", "loading"),
    X2 = round(test$X2, 1),
    p = round(test$p.value, 3))[order(-test$X2), ]
}
head(off(scalar), 5)
```

       item      held   X2     p
    13 phq4 intercept 41.8 0.000
    12 phq3 intercept  8.4 0.004
    4  phq4   loading  8.4 0.004
    5  phq5   loading  6.5 0.011
    11 phq2 intercept  6.5 0.011

``` r
apart <- function(x) unname(diff(tapply(x, nhanes$group, mean)))
expected <- fitted(scalar)
seen <- c("in the survey", "one shared ruler")
dots <- data.frame(
  item = factor(items, rev(items)),
  gap = c(sapply(nhanes[questions], apart),
          expected[[2]]$mean - expected[[1]]$mean),
  source = rep(factor(seen, seen), each = 9))
ggplot(dots, aes(gap, item, shape = source, colour = source)) +
  geom_point(size = 3.5, stroke = 1.3) +
  scale_shape_manual(values = c(16, 4)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(limits = c(0, 0.4)) +
  labs(x = "Gap in average answer (points)", y = NULL,
       shape = NULL, colour = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## Give tiredness its own zero

We drop that one rule and keep the rest. The tiredness question may now lie at a
different height in each group, while the other eight keep a common ruler and
anchor the comparison. A model with some of the rules, but not all, is called
**partial** invariance.

The fit recovers. CFI is 0.941, within
0.001 of the model with
only the marks equal. The formal test still objects (p =
0.007), so some of the other rules are probably not
exactly true either. One rule of thumb asks that more than half of the questions
keep a common ruler.[^5] Here eight of nine do.

{{% lectures/walkthrough id="2" %}}
How much of the gap in totals is tiredness itself?
<!--slot-->

1.  Take the gap that the doctor saw, in points of the total.

    4.38 − 2.71 =
    1.67

2.  Compare the two zeros of the tiredness question. At the same hidden level,
    people with a heart condition answer it higher, on its scale of 0 to 3.

    0.78 − 0.63 =
    0.15

3.  Ask the model how much of the gap comes through the hidden quantity, which
    all nine questions share.

    1.45 points

4.  Set the extra of tiredness against the whole gap.

    0.15 / 1.67 =
    9%

{{% lectures/result %}}

About 9% of the gap is extra tiredness that the
hidden level does not account for. Most of the rest comes through that level.

{{% /lectures/result %}}
{{% lectures/formula %}}

The two parts, 1.45 and
0.15, do not quite add up to
1.67, because a model with rules does not reproduce every
average exactly. What comes through the hidden quantity is the sum of the nine loadings times the
average hidden level of the heart group:

$$\text{through} = \kappa \sum_{j=1}^{9} \lambda_j$$

Here \(\lambda_j\) is the loading of question <span class="lc-nowrap">\(j\),</span> and \(\kappa\) the average
hidden level:
3.609 ×
0.403 = 1.45.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
points <- function(m) {
  e <- lavInspect(m, "est")
  c(through_hidden = sum(e[[1]]$lambda) * e[[2]]$alpha[1],
    extra_of_tired = sum(e[[2]]$nu - e[[1]]$nu))
}
parts <- rbind(scalar = points(scalar),
               partial = points(partial))
round(cbind(parts, model_total = rowSums(parts),
            observed = diff(naive$estimate)), 2)
```

            through_hidden extra_of_tired model_total observed
    scalar            1.57           0.00        1.57     1.67
    partial           1.45           0.15        1.61     1.67

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/code %}}

``` r
partial <- fit(group.equal = c("loadings", "intercepts"),
               group.partial = "phq4 ~ 1")
fits$partial <- partial
round(t(sapply(fits, fitMeasures, what[1:3])), 4)
```

               cfi.robust rmsea.robust   srmr
    configural     0.9425       0.0763 0.0374
    metric         0.9423       0.0714 0.0409
    scalar         0.9384       0.0694 0.0426
    partial        0.9413       0.0682 0.0414

``` r
lavTestLRT(metric, partial)
```

    Scaled Chi-Squared Difference Test (method = "satorra.bentler.2001")

    lavaan NOTE:
        The "Chisq" column contains standard test statistics, not the
        robust test that should be reported per model. A robust difference
        test is a function of two standard (not robust) statistics.
     
            Df   AIC   BIC  Chisq Chisq diff Df diff Pr(>Chisq)   
    metric  62 86614 86915 950.06                                 
    partial 69 86621 86876 970.70     19.453       7   0.006881 **
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
subset(parameterEstimates(partial),
       lhs == "phq4" & op == "~1", c(group, est, se))
```

       group   est    se
    23     1 0.630 0.018
    52     2 0.782 0.022

``` r
hidden <- function(m) {
  p <- parameterEstimates(m)
  p[p$lhs == "depression" & p$group == 2 & p$op != "=~",
    c("op", "est", "ci.lower", "ci.upper")]
}
hidden(scalar)
```

       op   est ci.lower ci.upper
    48 ~~ 1.823    1.519    2.127
    58 ~1 0.435    0.345    0.524

``` r
hidden(partial)
```

       op   est ci.lower ci.upper
    48 ~~ 1.824    1.519    2.130
    58 ~1 0.403    0.314    0.491

{{% lectures/then %}}
How much of the gap in totals is tiredness itself?
{{% /lectures/then %}}
{{% /lectures/code %}}

## How far apart are they?

We can now compare the groups on the hidden quantity itself. Its yardstick is the
**standard deviation** (SD), roughly how far a person typically lies from the
average, and we take the SD of the group without a heart condition.

{{% lectures/keynumber %}}
0.40
<!--slot-->

standard deviations higher is where the heart group stands on the hidden
quantity, once tiredness has its own zero. Plausible values run from
0.31 to 0.49 (a 95%
confidence interval).

{{% /lectures/keynumber %}}

With every zero forced equal it was 0.43, so tiredness
moved the answer only a little. The doctor's t-test was not far wrong. Counted
in the SD of the group without a heart condition, the gap in totals is
0.42, and the spread of both groups together, which
is wider, would give a smaller figure.

{{% lectures/takeaway %}}

The PHQ-9 was nearly the same ruler for adults with and without a heart
condition. With tiredness given its own zero, those told of one stand
0.40 standard deviations higher (95% interval
0.31 to 0.49).

{{% /lectures/takeaway %}}

## A likely story about tiredness

A weak heart makes people tired, and so can some of the medicines given for it.
Such a person may tick "nearly every day" with no change in mood. The story fits
the result, but the data cannot show it. They have no record of drugs or of how
well the heart pumps, and the survey asked each person once. An odd zero tells us
that the question behaves differently and leaves the reason open.

The finding also depends on the model. Tiredness looks much less odd if we
suppose two hidden quantities, a bodily one and one for the rest. The same
happens if we treat the answers as ordered steps instead of numbers. We would
therefore hold the size of its extra loosely.

{{% lectures/deeper %}}
Two other ways to model the answers
<!--slot-->

### Two factors

The split into a bodily and another factor is the one that Patel and colleagues
preferred, working with the same survey.[^6] It fits better than one factor:
with equal loadings, CFI is
0.965 against
0.942. The scalar step then costs
CFI 0.0002. In the score test the number for the
zero of the tiredness question shrinks from 41.8 to
6.9, and the loading of that question now comes first.

{{% lectures/table %}}
<div class="table-scroll">

| Factor        | Gap (SD) | 95% interval |
|:--------------|---------:|-------------:|
| Bodily        |     0.53 | 0.43 to 0.62 |
| The other six |     0.37 | 0.28 to 0.46 |

</div>
<!--slot-->
How much higher the heart group stands, two factors.
{{% /lectures/table %}}

Part of what looked like one odd question may be a bodily side that is raised
more than mood.

### Ordered answers

Answers from 0 to 3 are [ordered steps](/lectures/psychological-statistics/ordinal/), and
we have treated them as numbers. With `ordered =`, `lavaan` supposes a smooth
quantity behind each answer, cut at three **thresholds**. These take the place
of intercepts. The thresholds are held equal first, then the loadings as well.
With `parameterization = "theta"`, the noise of each item is fixed at 1 in the
first group and, once thresholds are equal, free in the second. With both held
equal, the hidden quantity again carries the whole difference in level between
the groups, which is the counterpart of the scalar step.

Neither step is rejected at 0.05 (p = 0.12 and
0.06), though the second comes close. CFI does not get
worse from the first model to the last. This CFI is computed another way, so do
not compare it with the values above, and we do not carry the 0.01 habit over
without thought.

Then we give tiredness its own thresholds and loading in the heart group. Its
noise must then be fixed in both groups, or the model cannot be estimated.
Freeing tiredness helps here too, but faintly (p = 0.04), and
we chose that item after the first analysis. The heart group's mean goes from
0.47 to 0.43 SD when it is set
free. That is nearly the same move as before, from 0.43 to
0.40.

The spread is another matter. In the model with numbers, the variance in the
heart group is 1.82 against 1 in the other: its members
differ more among themselves, at least on this linear ruler. With ordered
answers it is 1.00. The wider spread of the linear model may
well come from the floor, where many people answer 0 and the group with fewer
zeros looks more varied.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
two <- "somatic =~ phq3 + phq4 + phq5
  mood =~ phq1 + phq2 + phq6 + phq7 + phq8 + phq9"
two_metric <- fit(spec = two, group.equal = "loadings")
two_scalar <- fit(spec = two,
                  group.equal = c("loadings", "intercepts"))
two_cfi <- sapply(list(metric = two_metric,
                       scalar = two_scalar),
                  function(f) fitMeasures(f, "cfi.robust")[[1]])
round(two_cfi, 4)
```

    metric scalar 
    0.9651 0.9649 

``` r
head(off(two_scalar), 3)
```

       item      held   X2     p
    2  phq4   loading 12.8 0.000
    3  phq5   loading  7.7 0.006
    11 phq4 intercept  6.9 0.008

``` r
subset(parameterEstimates(two_scalar),
       group == 2 & op == "~1" & lhs %in% c("somatic", "mood"),
       c(lhs, est, ci.lower, ci.upper))
```

           lhs   est ci.lower ci.upper
    63 somatic 0.528    0.435    0.621
    64    mood 0.372    0.281    0.462

``` r
ordinal <- function(..., spec = model)
  cfa(spec, data = nhanes, group = "group", std.lv = TRUE,
      ordered = questions, parameterization = "theta", ...)
o_free <- ordinal()
o_thr <- ordinal(group.equal = "thresholds")
o_both <- ordinal(group.equal = c("thresholds", "loadings"))
lavTestLRT(o_free, o_thr, o_both)
```

    Scaled Chi-Squared Difference Test (method = "satorra.2000")

    lavaan NOTE:
        The "Chisq" column contains standard test statistics, not the
        robust test that should be reported per model. A robust difference
        test is a function of two standard (not robust) statistics.
     
           Df AIC BIC  Chisq Chisq diff Df diff Pr(>Chisq)  
    o_free 54         282.93                                
    o_thr  71         292.56     24.067      17    0.11762  
    o_both 79         320.39     15.105       8    0.05714 .
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
steps <- list(free = o_free, thresholds = o_thr, both = o_both)
round(sapply(steps,
  function(f) fitMeasures(f, "cfi.scaled")[[1]]), 3)
```

          free thresholds       both 
         0.983      0.982      0.987 

``` r
own <- paste(model, "\n phq4 ~~ c(1, 1) * phq4")
o_part <- ordinal(spec = own,
  group.equal = c("thresholds", "loadings"),
  group.partial = c("depression =~ phq4",
                    paste0("phq4 | t", 1:3)))
lavTestLRT(o_part, o_both)
```

    Scaled Chi-Squared Difference Test (method = "satorra.2000")

    lavaan NOTE:
        The "Chisq" column contains standard test statistics, not the
        robust test that should be reported per model. A robust difference
        test is a function of two standard (not robust) statistics.
     
           Df AIC BIC  Chisq Chisq diff Df diff Pr(>Chisq)  
    o_part 76         313.56                                
    o_both 79         320.39     8.2223       3    0.04163 *
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
hidden(o_both)
```

        op   est ci.lower ci.upper
    111 ~~ 0.998    0.851    1.145
    130 ~1 0.466    0.390    0.542

``` r
hidden(o_part)
```

        op   est ci.lower ci.upper
    111 ~~ 1.035    0.863    1.207
    130 ~1 0.426    0.336    0.516

{{% /lectures/code %}}

## Mostly the same ruler

The psychologist gets an answer. One hidden quantity serves both groups
reasonably, the marks are alike, and with one zero freed the averages can be
compared. The odd question is tiredness, which adds
0.15 of a point to the heart group's total beyond
what the other questions lead us to expect, out of a gap of
1.67.

Somebody will hear "the ruler is the same, so the groups do not differ". Our
ruler held well enough, and the groups differ by
0.40 SD. A large difference in scores is also no proof of
a bent ruler. And passing the check does not show that the questionnaire
measures depression, or why anyone scores higher.

The psychologist would run the same check wherever scores are compared, for
instance between men and women or between languages. It matters too in the
**same people** before and after therapy. Therapy teaches new words for feelings,
so the ruler may move while the patient does.

{{% lectures/deeper %}}
The sentence for a paper, and a check by others
<!--slot-->

Between languages, a translated phrase may be stronger or weaker than the
original. When you report a check like ours, the sentence can run:

> In a multi-group confirmatory factor analysis (`MLR`) of the PHQ-9 in
> 5,054 US adults matched on sex and age, one
> factor showed configural fit of CFI 0.943 and RMSEA
> 0.076. Constraining loadings and then intercepts
> changed CFI by -0.0002 and
> -0.0039. The intercept of the tiredness item was higher
> in adults told of a heart condition; with it freed (partial scalar invariance),
> their latent mean was 0.40 SD higher (95% CI
> 0.31 to 0.49).

Report which constraints you freed and how you chose them. We chose after
looking, so the partial model is a finding to repeat in new data.

Patel and colleagues checked the PHQ-9 in 31,366 adults of the same survey, up to
2016, across sex, race and ethnicity, and level of education. With ordered
answers and their two factors, they concluded that invariance held, down to equal
noise in the items (**strict** invariance, which latent means do not
need[^7]). They did not compare people with and without heart disease.

{{% /lectures/deeper %}}

"So I was nearly right," says the doctor. On these numbers, yes. Adults told of a
heart condition stand 0.40 standard deviations higher on
what the nine questions measure, and the questions are a screening form, which
has diagnosed nobody in either group.

[^1]: National Center for Health Statistics. *National Health and
    Nutrition Examination Survey*, 2005 to 2018 and 2021 to 2023.
    <https://wwwn.cdc.gov/nchs/nhanes/>. US government public use files, without
    a DOI, to be used for statistics only. We use
    [an extract of 5,054 adults](/lectures/data/nhanes.csv).

[^2]: Cheung, G. W., & Rensvold, R. B. (2002). Evaluating goodness-of-fit
    indexes for testing measurement invariance. *Structural Equation Modeling*,
    9(2), 233-255. <https://doi.org/10.1207/S15328007SEM0902_5>

[^3]: Putnick, D. L., & Bornstein, M. H. (2016). Measurement invariance
    conventions and reporting: the state of the art and future directions for
    psychological research. *Developmental Review*, 41, 71-90.
    <https://doi.org/10.1016/j.dr.2016.06.004>

[^4]: Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of
    measurement invariance. *Structural Equation Modeling*, 14(3), 464-504.
    <https://doi.org/10.1080/10705510701301834>

[^5]: The rule is by Steenkamp and Baumgartner (1998), as reported in the
    review by Putnick and Bornstein.

[^6]: Patel, J. S., Oh, Y., Rand, K. L., Wu, W., Cyders, M. A., Kroenke, K.,
    & Stewart, J. C. (2019). Measurement invariance of the Patient Health
    Questionnaire-9 (PHQ-9) depression screener in U.S. adults across sex,
    race/ethnicity, and education level: NHANES 2005-2016. *Depression and
    Anxiety*, 36(9), 813-823. <https://doi.org/10.1002/da.22940>

[^7]: Again the review by Putnick and Bornstein.
