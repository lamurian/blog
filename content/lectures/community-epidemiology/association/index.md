---
title: Twice the Risk of What?
description: >-
  Four counts in a table give a risk ratio, an odds ratio, a difference and a
  number of patients. They answer different questions, and one of them is often
  misread.
date: 2025-02-01T00:00:00.000Z
weight: 50
tags:
  - epidemiology
  - odds-ratio
  - r
math: true
aliases:
  - /lectures/comm-epid/association/
  - /lectures/comm-epid/association/slide/
params:
  kind: lecture
---


You are on loan from the heart clinic to the district health office. The health
officer, who answers for everybody in the district, is preparing a talk for the
villages. The doctor drops by with a sentence for it.

"High blood pressure doubles the risk," says the doctor.

"Of what?" asks the health officer. "And from what?"

Of death, says the doctor, after a moment, within nine years. Twice as much as
without high pressure.

Now there is something to count. Our district, an invented one in Indonesia, has
no record of who had high pressure and who died later, so we borrow. A health
survey in the United States examined adults from 2005 to 2010, and public death
records say who had died by the end of 2019.

We take the 9,218 people aged 40 to 79 whose blood pressure and
treatment are known. These US adults can show us how to count, not what the risk
is in our villages.

**High blood pressure** means here an upper pressure of 140 mm Hg or more, a
lower one of 90 or more, or treatment for it. Elsewhere in this course, having
been told about it also counts, but we lack that answer here.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
```

{{% /lectures/code %}}

## Four counts in a box

The doctor looks at the deaths first. "846
of the people who died had high pressure. Only
375 did not."

That is 69 in every 100 deaths. But
45 in every 100 survivors had high
pressure too. The comparison has to run the other way: of those *with* high pressure, how many
died, and of those *without*, how many?

For that, sort everybody twice, by blood pressure and by death. The four counts
make a **two by two table**.

{{% lectures/table id="tbl-two" %}}

<div class="table-scroll">

| Blood pressure |  Died | Alive |   All |
|:---------------|------:|------:|------:|
| High           |   846 | 3,638 | 4,484 |
| Not high       |   375 | 4,359 | 4,734 |
| Everybody      | 1,221 | 7,997 | 9,218 |

</div>

<!--slot-->
Table 1: Four counts and their totals: US adults of 40 to 79, nine years after their examination.
{{% /lectures/table %}}
{{% lectures/walkthrough id="1" %}}
How much more often did people with high pressure die?
<!--slot-->

1.  Of those with high pressure, what share died?

    846 / 4,484 = 0.1887

2.  And of those without?

    375 / 4,734 = 0.0792

3.  Divide the first share by the second.

    0.1887 / 0.0792 = 2.38

4.  Or take the second away from the first.

    0.1887 − 0.0792 = 0.1095

5.  Turn that difference upside down.

    1 / 0.1095 = 9.1

{{% lectures/result %}}

With high pressure, 19 in 100 died within nine years. Without,
8 in 100. That is 2.4 times the risk.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
r1 <- h_dead / (h_dead + h_alive) # risk with high pressure
r0 <- o_dead / (o_dead + o_alive) # risk without
rr <- r1 / r0
rd <- r1 - r0
c(risk_high = r1, risk_other = r0, ratio = rr,
  difference = rd, number_needed = 1 / rd)
```

        risk_high    risk_other         ratio    difference number_needed 
        0.1886708     0.0792142     2.3817806     0.1094566     9.1360383 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The share who die in a given time is the **risk**, as in
[Count, Then Divide](/lectures/community-epidemiology/frequency/). One risk divided by the
other is the **risk ratio**, also called the relative risk: 2.38. One
risk minus the other is the **risk difference**: 10.9 more deaths
in every 100 people with high pressure. The doctor's "doubles" was a risk ratio.

{{% lectures/code %}}

``` r
h_dead <- sum(cohort$high & cohort$dead)
h_alive <- sum(cohort$high & !cohort$dead)
o_dead <- sum(!cohort$high & cohort$dead)
o_alive <- sum(!cohort$high & !cohort$dead)
matrix(c(h_dead, o_dead, h_alive, o_alive), 2,
       dimnames = list(pressure = c("high", "not high"),
                       after_9_years = c("died", "alive")))
```

              after_9_years
    pressure   died alive
      high      846  3638
      not high  375  4359

{{% lectures/then %}}
How much more often did people with high pressure die?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Of what, and from what

The health officer is not satisfied. "A village does not think in ratios. How
many people?"

Picture a hundred people from each group, one dot each.

<figure id="fig-hundred">
<img src="figures/fig-hundred-1.svg" alt="Two square grids of 100 dots. In the grid for people without high blood pressure, 8 dots are filled, less than one row. In the grid for people with high blood pressure, 19 dots are filled, almost two rows." loading="lazy">
<figcaption>Figure 1: Out of 100 US adults aged 40 to 79, about 8 without high pressure died within nine years, and about 19 with it.</figcaption>
</figure>

<a href="#fig-hundred" class="quarto-xref">Figure 1</a> shows what the ratio hides: most people in both groups were alive.
A ratio does not say where you start. Had the risks been
1 in 1,000 and 2.4 in 1,000, the ratio would be the same, and the
difference only 1.4 extra deaths in 1,000.

The ratio is a **relative** measure, the difference an **absolute** one. A ratio
helps to judge how strong a link is, a difference how many people it concerns.
Give both.

{{% lectures/keynumber %}}
11
<!--slot-->

more deaths in nine years for every 100 people with high pressure than for every
100 without, before we take age into account.

{{% /lectures/keynumber %}}

The last step of our first sum said this backwards: over nine years, one extra
death for about every 9 people with high pressure. This is the **number needed to
harm**. For a treatment tried in a trial, the same sum gives the **number needed
to treat**, the number treated for one to benefit.

Be careful with ours. It does **not** say that treating 9 people
saves one life. We tested no treatment, many in the high group were already
treated, and much of the difference turns out to be age.

{{% lectures/code %}}

``` r
hundred <- function(deaths, group) {
  data.frame(x = rep(1:10, 10), y = rep(1:10, each = 10), group,
             state = ifelse(1:100 <= deaths, "Died", "Alive"))
}
words <- paste0(c("Not high", "High pressure"), "\n",
                round(100 * c(r0, r1)), " of 100 died")
dots <- rbind(hundred(round(100 * r0), words[1]),
              hundred(round(100 * r1), words[2]))
dots$group <- factor(dots$group, levels = words)
```

``` r
library(ggplot2)
ggplot(dots, aes(x, y, shape = state, colour = state)) +
  geom_point(size = 3, stroke = 0.8) +
  facet_wrap(~group) +
  coord_equal() +
  scale_shape_manual(values = c(Alive = 1, Died = 16)) +
  scale_colour_manual(values = c(Alive = "#484d54",
                                 Died = "#8a4b00")) +
  labs(x = NULL, y = NULL, shape = NULL, colour = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank(),
        strip.text = element_text(hjust = 0.5))
```

{{% /lectures/code %}}

## How far chance could move it

Another sample of this size would not give the same counts. So each number gets a
**95% confidence interval**, a range of plausible values. The method that draws
it catches the true value in about 95 of 100 studies, if only chance is at work.

{{% lectures/walkthrough id="2" %}}
How sure are we of the ratio and the difference?
<!--slot-->

1.  A ratio is worked with logarithms (the "ln" key of a calculator). Find its
    **standard error**, the usual size of its chance error.

    1/846 − 1/4484 + 1/375 − 1/4734
    = 0.00341

    Its square root is 0.0584.

2.  Go 1.96 standard errors to each side of ln 2.382.

    0.8678 ± 0.1145: from
    0.7533 to 0.9824

3.  Undo the logarithm with the "exp" key.

    Risk ratio: 2.12 to 2.67

4.  The difference needs no logarithm. Its standard error is the square root of

    0.1887 × 0.8113 / 4484 +
    0.0792 × 0.9208 / 4734,
    which is 0.00704

5.  Again 1.96 of them on each side of 0.10946.

    0.09566 to 0.12325

6.  For the number needed, turn both ends upside down and swap them.

    1 / 0.12325 = 8.1, and
    1 / 0.09566 = 10.5

{{% lectures/result %}}

Plausible risk ratios run from 2.12 to 2.67, and plausible differences from
9.6 to 12.3 deaths per 100 people.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$SE_{\ln RR} = \sqrt{\frac{1}{a} - \frac{1}{a+b} + \frac{1}{c} - \frac{1}{c+d}}$$

$$SE_{RD} = \sqrt{\frac{p_1(1-p_1)}{n_1} + \frac{p_0(1-p_0)}{n_0}}$$

\(a\) and \(b\) are the dead and alive with high pressure, \(c\) and \(d\) without.
\(p_1\) and \(p_0\) are the two risks, \(n_1\) and \(n_0\) the two group totals.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
se_rr <- sqrt(1 / h_dead - 1 / (h_dead + h_alive) +
              1 / o_dead - 1 / (o_dead + o_alive))
ci_rr <- exp(log(rr) + c(-1.96, 1.96) * se_rr)
se_rd <- sqrt(r1 * (1 - r1) / (h_dead + h_alive) +
              r0 * (1 - r0) / (o_dead + o_alive))
ci_rd <- rd + c(-1.96, 1.96) * se_rd
ci_rr
```

    [1] 2.124038 2.670799

``` r
ci_rd
```

    [1] 0.09566049 0.12325278

``` r
rev(1 / ci_rd) # number needed to harm
```

    [1]  8.113407 10.453637

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

"No difference" would be a ratio of 1 and a difference of 0, and neither interval
comes near. A test agrees. If blood pressure had nothing to do with dying, we
would expect about
594 deaths in the high
group, not 846, and a gap that large would turn up by chance in fewer
than 1 study in 1,000 (chi-squared test, p \< 0.001). The test takes each person
as independent of the others.

{{% lectures/deeper %}}
Chi-squared, Fisher, and what they take for granted
<!--slot-->

The **chi-squared test** compares the four counts with those expected if both
rows had the same risk. **Fisher's exact test** counts every possible table with
the same totals, and is the one to use when expected counts are small. Both are
built step by step in
[The Label That Lied](/lectures/biostatistics/independence/).

The smallest expected count is
594, far above the usual
floor of 5, so the two tests agree. Fisher's function also prints an odds ratio,
estimated in a slightly different way from the one worked out by hand.

Both tests, and the intervals above, treat people as drawn one by one. This survey
drew areas first and then people within them, and neighbours resemble each other.
Allowing for that widens the interval of the risk ratio a little:

It becomes 2.10 to 2.70. We analyse the people as they are, without the
survey's weights, so our numbers describe them and not the whole United States.
[Thirty Villages](/lectures/community-epidemiology/survey/) explains clusters.

{{% lectures/code %}}

``` r
two <- table(high = cohort$high, dead = cohort$dead)
chisq.test(two, correct = FALSE)
```

        Pearson's Chi-squared test

    data:  two
    X-squared = 240.09, df = 1, p-value < 2.2e-16

``` r
chisq.test(two)$expected
```

           dead
    high       FALSE     TRUE
      FALSE 4106.943 627.0573
      TRUE  3890.057 593.9427

``` r
fisher.test(two)
```

        Fisher's Exact Test for Count Data

    data:  two
    p-value < 2.2e-16
    alternative hypothesis: true odds ratio is not equal to 1
    95 percent confidence interval:
     2.371508 3.084673
    sample estimates:
    odds ratio 
      2.702826 

``` r
# each person's pull on the log risk ratio
pull <- with(cohort, ifelse(high,
  (dead - r1) / (r1 * sum(high)),
  -(dead - r0) / (r0 * sum(!high))))
area <- paste(cohort$year, cohort$stratum)
sums <- aggregate(pull ~ area + psu,
  data.frame(pull, area, psu = cohort$psu), sum)
# spread between sampled areas within each stratum
v <- tapply(sums$pull, sums$area,
  function(x) length(x) * var(x))
ci_area <- exp(log(rr) + c(-1.96, 1.96) * sqrt(sum(v)))
ci_area
```

    [1] 2.098287 2.703577

{{% /lectures/code %}}
{{% /lectures/deeper %}}

One number is still missing, a favourite of medical journals.

## The number that gets misread

At the racetrack they count differently: not winners among all horses, but
winners against losers. Do that with our table, the dead against the living, and
you have the **odds**. A risk of 1 in 5 is odds of 1 to 4.

{{% lectures/walkthrough id="3" %}}
What is the odds ratio, and how sure are we?
<!--slot-->

1.  With high pressure, divide the dead by the living.

    846 / 3,638 = 0.2325

2.  Do the same without.

    375 / 4,359 = 0.0860

3.  Divide one odds by the other.

    0.2325 / 0.0860 = 2.70

4.  For the interval, add up one over each of the four counts and take the square
    root.

    1/846 + 1/3638 + 1/375 + 1/4359
    = 0.00435, with square root 0.0660

5.  Go 1.96 of these to each side of ln 2.703, then undo the logarithm.

    0.994 ± 0.129, which gives
    2.38 to 3.08

{{% lectures/result %}}

The odds ratio is 2.70, with plausible values from 2.38 to 3.08.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$OR = \frac{a/b}{c/d} = \frac{a \times d}{b \times c}$$

$$SE_{\ln OR} = \sqrt{\frac{1}{a} + \frac{1}{b} + \frac{1}{c} + \frac{1}{d}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
odds1 <- h_dead / h_alive
odds0 <- o_dead / o_alive
or <- odds1 / odds0
se_or <- sqrt(1 / h_dead + 1 / h_alive +
              1 / o_dead + 1 / o_alive)
ci_or <- exp(log(or) + c(-1.96, 1.96) * se_or)
c(odds_high = odds1, odds_other = odds0, odds_ratio = or)
```

     odds_high odds_other odds_ratio 
    0.23254535 0.08602891 2.70310720 

``` r
ci_or
```

    [1] 2.375212 3.076268

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The **odds ratio** is 2.70, the risk ratio 2.38. Same four
counts, two answers. The mistake is to read the first as "people with high
pressure have 2.7 times the risk". Try it: 2.70 times
the 7.92 in 100 without high pressure would be
21.4 in 100. The table says 18.9.

{{% lectures/takeaway %}}

An odds ratio of 2.7 does not mean 2.7 times the risk.

{{% /lectures/takeaway %}}
{{% lectures/table id="tbl-four" %}}

<div class="table-scroll">

| Measure               | Estimate | 95% interval |
|:----------------------|---------:|-------------:|
| Risk ratio            |     2.38 | 2.12 to 2.67 |
| Odds ratio            |     2.70 | 2.38 to 3.08 |
| Difference, per 100   |     10.9 |  9.6 to 12.3 |
| Number needed to harm |      9.1 |  8.1 to 10.5 |

</div>

<!--slot-->
Table 2: One table, four numbers: death within nine years, high blood pressure against not, age not yet considered.
{{% /lectures/table %}}

## Common outcomes pull them apart

Why did the two ratios in <a href="#tbl-four" class="quarto-xref">Table 2</a> differ? Odds divide by the survivors. While
death is rare, survivors are almost everybody, and odds and risk are nearly equal.
As death gets common, survivors run short and the odds shoot up.

To see it, hold the risk ratio at 2, "twice the risk", and change only how common
death is. (Arithmetic only, no patients.)

<figure id="fig-drift">
<img src="figures/fig-drift-1.svg" alt="A line chart. The horizontal axis is the risk in the group without the exposure, from 0 to 40 percent. The risk ratio is a flat dashed line at 2. The odds ratio is a solid curve that starts at 2, is 2.25 at a risk of 10 percent, 2.67 at 20, 3.5 at 30, and 6 at 40 percent." loading="lazy">
<figcaption>Figure 2: Arithmetic, not data: the risk is always exactly doubled, yet the odds ratio climbs as the outcome gets common.</figcaption>
</figure>

In <a href="#fig-drift" class="quarto-xref">Figure 2</a> the two lines start together. At a risk of 10 in 100 the odds ratio
is 2.25; at 40 in 100, where twice the risk is 80 in 100, it
is 6. An odds ratio is never closer to 1 than the risk
ratio.[^1] Read as a risk ratio, it overstates the link, whether harmful or
protective.

Why keep it? Some studies can give nothing else, and
[logistic regression](/lectures/biostatistics/glm/), a much used model, hands out
odds ratios in cohort studies and trials too, where readers easily take them for
risk ratios.[^2]

{{% lectures/deeper %}}
What the odds ratio can do that the risk ratio cannot
<!--slot-->

**It does not mind which outcome you count.** Count survivors instead of deaths
and the odds ratio simply turns upside down: 1 / 2.70 =
0.37. The risk ratio of surviving is
0.88, which is not 1 / 2.38 =
0.42. So say which outcome a risk ratio counts.

**It survives a lopsided choice of people.** Keep every one of the
1,221 who died and only one survivor in ten. The dead and the
living no longer stand in their true proportions, so no risk from this sample
means anything. Yet on average both odds are multiplied by ten, and the tens
cancel in the odds ratio. That is the basis of
[Start with the Sick](/lectures/community-epidemiology/case-control/).

**When risk ratios are wanted from a model**, there are others that give them
directly, for survey prevalences too.[^3]
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/) uses one.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
usual <- seq(0.005, 0.4, by = 0.005) # risk without
twice <- 2 * usual                   # risk with
drift <- data.frame(usual,
  or = (twice / (1 - twice)) / (usual / (1 - usual)))
marks <- drift[c(2, 20, 40, 60, 80), ] # at 1, 10, 20, 30, 40%
```

``` r
ggplot(drift, aes(100 * usual, or)) +
  geom_line(linewidth = 1, colour = "#8a4b00") +
  geom_hline(yintercept = 2, linetype = "dashed",
             linewidth = 0.8, colour = "#0f7981") +
  geom_point(data = marks, size = 2.5, colour = "#8a4b00") +
  geom_text(data = marks, aes(label = round(or, 2)),
            hjust = c(0.2, 0.9, 0.9, 0.9, 0.9), vjust = -0.6) +
  annotate("text", x = 29, y = 4.6, label = "odds ratio",
           hjust = 1, colour = "#8a4b00") +
  annotate("text", x = 40, y = 1.6, hjust = 1, colour = "#0f7981",
           label = "risk ratio: always 2") +
  scale_y_continuous(limits = c(1, 6.5), breaks = 1:6) +
  labs(x = "Risk without the exposure (%)", y = "Ratio")
```

{{% /lectures/code %}}

## Not every study gives every number

Which of these you can have depends on the kind of study. Ours followed people
forward in time: a **cohort study**.

{{% lectures/table %}}
<div class="table-scroll">

| Study           | What it does         | Ratio it can give          |
|:----------------|:---------------------|:---------------------------|
| Cross-sectional | looks once           | prevalence ratio           |
| Cohort          | follows people       | risk, rate or hazard ratio |
| Case-control    | starts with the sick | odds ratio                 |
| Trial           | gives a treatment    | as a cohort                |

</div>
<!--slot-->
Which ratio comes from which study. An odds ratio can be computed from any two
by two table.
{{% /lectures/table %}}

Our survey also gives a **cross-sectional** view, the day of the examination
itself. A single look gives a **prevalence**, the share who have something at that
moment. Then 25.2 in 100
people with high pressure had been told they have diabetes, against
8.1 in 100
without.

Dividing one by the other gives the **prevalence ratio**: this was
3.1 times as common with high pressure (95% confidence interval
2.8 to 3.5), crudely again. The odds ratio from the same counts is
3.8. And one look cannot say which of the two came first.

A **case-control study** picks people with a disease and people without it, and
asks what each had before. The researcher decides how many of each, so the share
who are sick in the study means nothing: no risk, no risk ratio, no difference.
An odds ratio can still be computed. In a **randomised trial**, chance decides who gets the treatment, so
a difference can much more safely be read as what the treatment did.

A **rate ratio** compares deaths per person per year of follow-up, and a **hazard
ratio** how fast deaths come among those still alive. Both need to know *when*,
not only *whether*, someone died, so neither comes from a two by two table.
[Eleven Years Later](/lectures/community-epidemiology/cohort/) computes both.

Which number to report depends on the question as well as the design.[^4]

{{% lectures/code %}}

``` r
known <- cohort[!is.na(cohort$diabetes), ]
p <- tapply(known$diabetes, known$high, mean)
x <- tapply(known$diabetes, known$high, sum)
n <- table(known$high)
pr <- p[["TRUE"]] / p[["FALSE"]]
ci_pr <- exp(log(pr) + c(-1.96, 1.96) * sqrt(sum(1 / x - 1 / n)))
odds_pr <- (p / (1 - p))[["TRUE"]] / (p / (1 - p))[["FALSE"]]
c(prevalence_ratio = pr, low = ci_pr[1], high = ci_pr[2],
  odds_ratio = odds_pr)
```

    prevalence_ratio              low             high       odds_ratio 
            3.110986         2.791636         3.466869         3.823893 

{{% /lectures/code %}}

## Not yet a cause

The health officer has been looking at something else. "Who are these people with
high pressure?"

Older people. Half of those with high pressure are 63 or
older; half of the others are 51 or younger. Older people
die more, whatever their pressure. Our 2.38 is a **crude** ratio: age
is still mixed into it.

Compare people of about the same age and the picture changes. In their forties,
2 in 100 died without high pressure and
7 with it. In their seventies,
30 and
33. In each of the four ten-year age groups
the extra deaths are only 3 to 5 in
100, less than half of our 11. Nor is there one ratio: it runs from
1.1 in the oldest group
to 3.1 in the youngest.
Each of these smaller comparisons is also less certain.

This mixing is **confounding**, and
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/) takes it apart. Age
is not the only suspect, since nobody gave these people their blood pressure by
lot.

{{% lectures/deeper %}}
For the formal version: formulas, assumptions, reporting
<!--slot-->
<div class="table-scroll">

|             | Outcome | No outcome |      Total      |
|:------------|:-------:|:----------:|:---------------:|
| Exposed     |  \(a\)  |   \(b\)    | \(n_1 = a + b\) |
| Not exposed |  \(c\)  |   \(d\)    | \(n_0 = c + d\) |

</div>

With \(p_1 = a / n_1\) and <span class="lc-nowrap">\(p_0 = c / n_0\):</span>

$$RR = \frac{p_1}{p_0}$$

$$RD = p_1 - p_0$$

$$NNH = \frac{1}{RD}$$

$$OR = RR \times \frac{1 - p_0}{1 - p_1}$$

The interval of a ratio is <span class="lc-nowrap">\(\exp(\ln \text{ratio} \pm 1.96\, SE)\),</span> with the
standard errors of the worked sums above. The prevalence ratio uses that of the
risk ratio. These are large-sample intervals.

**Assumptions.** Each person is counted once and independently. Exposure and
outcome are recorded correctly, here from one examination; pressure can change in
nine years. Everybody is watched for the whole period. In our data
25 people still alive were watched for a little less than nine years, and
we count them as alive. The death records are public ones, in which a few details
are altered to protect people. An interval covers chance, not confounding or a
poor measurement.

**A number needed with an awkward interval.** Among people in their seventies the
difference is 3.3 in 100, with an interval that runs
from below zero to above it:

The reciprocals are −62 and 12, and the
interval is *not* everything between them. It runs from a number needed to harm of
12, out to infinity (no difference), and back to a number needed
to benefit of 62.[^5]

**For a report**, give the counts, both risks, a ratio and the difference: "Among
4,484 adults with high blood pressure,
846 (18.9%) died within nine years, against
375 of 4,734 (7.9%) without
(crude risk ratio 2.38, 95% confidence interval 2.12 to 2.67; risk
difference 10.9 percentage points,
9.6 to 12.3)."

{{% lectures/code %}}

``` r
old <- cohort[age == "70s", ]
p70 <- tapply(old$dead, old$high, mean)
se70 <- sqrt(sum(p70 * (1 - p70) / table(old$high)))
ci70 <- diff(p70)[[1]] + c(-1.96, 1.96) * se70
ci70
```

    [1] -0.01603697  0.08195384

``` r
1 / ci70
```

    [1] -62.35591  12.20199

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So, does high blood pressure double the risk? These US adults with it died within
nine years 2.4 times as often, 19 in 100 against
8. That compares two groups. It is not yet what high pressure does
to a person, and not a number for our district.

Still, we can now compare two groups. For our own district we have no such
table. Somebody has to knock on doors, and not on all of them:
[Thirty Villages](/lectures/community-epidemiology/survey/).

{{% lectures/code %}}

``` r
age <- cut(cohort$age, c(39, 49, 59, 69, 79),
           labels = c("40s", "50s", "60s", "70s"))
by_age <- tapply(cohort$dead, list(age, cohort$high), mean)
colnames(by_age) <- c("not_high", "high")
round(cbind(100 * by_age,
            ratio = by_age[, 2] / by_age[, 1]), 1)
```

        not_high high ratio
    40s      2.3  7.1   3.1
    50s      5.8 10.9   1.9
    60s     12.2 17.3   1.4
    70s     30.1 33.4   1.1

``` r
tapply(cohort$age, cohort$high, median)
```

    FALSE  TRUE 
       51    63 

{{% lectures/then %}}
For the formal version: formulas, assumptions, reporting
{{% /lectures/then %}}
{{% /lectures/code %}}

[^1]: Davies, H. T. O., Crombie, I. K., & Tavakoli, M. (1998). When can
    odds ratios mislead? *BMJ*, 316(7136), 989-991.
    <https://doi.org/10.1136/bmj.316.7136.989>

[^2]: Knol, M. J., Le Cessie, S., Algra, A., et al. (2012). Overestimation of
    risk ratios by odds ratios in trials and cohort studies: alternatives to
    logistic regression. *Canadian Medical Association Journal*, 184(8),
    895-899. <https://doi.org/10.1503/cmaj.101715>

[^3]: Barros, A. J. D., & Hirakata, V. N. (2003). Alternatives for logistic
    regression in cross-sectional studies. *BMC Medical Research Methodology*,
    3, 21. <https://doi.org/10.1186/1471-2288-3-21>

[^4]: Greenland, S. (1987). Interpretation and choice of effect measures
    in epidemiologic analyses. *American Journal of Epidemiology*, 125(5),
    761-768. <https://doi.org/10.1093/oxfordjournals.aje.a114593>

[^5]: Altman, D. G. (1998). Confidence intervals for the number needed to
    treat. *BMJ*, 317(7168), 1309-1312.
    <https://doi.org/10.1136/bmj.317.7168.1309>
