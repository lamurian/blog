---
title: The Smokers Looked Fine
description: >-
  Smoking seems to do less harm than it does, and high blood pressure more. The
  same hidden hand is behind both. How to find it and take it out.
date: 2025-04-12T00:00:00.000Z
weight: 150
tags:
  - epidemiology
  - confounding
  - r
math: true
aliases:
  - /lectures/comm-epid/confounding/
  - /lectures/comm-epid/confounding/slide/
params:
  kind: lecture
---


The doctor has spent years telling patients to stop smoking, and has just added
up some deaths that seem to say it hardly matters. The health officer needs a
line about smoking for a talk in the villages of our
[district](/lectures/community-epidemiology/population/), the invented one in
Indonesia to which the doctor's clinic has lent you.

Our district has no record of who smoked and who died. So the deaths come from
9,218 US adults of 40 to 79 in
[Eleven Years Later](/lectures/community-epidemiology/cohort/), followed to the
end of 2019. What happened to them is not the risk in any village of ours.

Of these, 4 gave no answer about smoking, so the figures on smoking
rest on 9,214 people. Of those who smoked at the time of the
examination, 18 in 100 died within nine years,
against 12 in 100 of everybody else. The smokers'
risk is 1.47 times the others', only about half as high again.

"Is smoking not so bad?" says the doctor, and the officer pencils *not so bad*
into the draft of the talk, with a question mark. The sum says how often each group died
and nothing about why they differ. Smoking may be **the cause, or only a
bystander** beside something else.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
# smoking is not recorded for a few people
known <- cohort[cohort$smoking != "", ]
known$smokes <- known$smoking == "current"
crude <- tapply(known$dead, known$smokes, mean)
crude
```

        FALSE      TRUE 
    0.1204520 0.1772217 

``` r
crude[["TRUE"]] / crude[["FALSE"]]
```

    [1] 1.471305

{{% /lectures/code %}}

## The two groups were not the same age

In a primary school, the children with bigger shoes read better. Bigger shoes
teach nobody to read. Older children have longer feet and have also had more
practice.

Half of our smokers are
52 or younger, while half of the others are
59 or older.

<figure id="fig-ages">
<img src="figures/fig-ages-1.svg" alt="Dot chart of the share who died within nine years, by age group, for current smokers and everybody else. In the forties 7 against 2 in 100, in the fifties 15 against 6, in the sixties 28 against 13, in the seventies 50 against 31. All ages together only 18 against 12. The share who smoke falls from 28% in the forties to 10% in the seventies." loading="lazy">
<figcaption>Figure 1: US adults, 9,214 people. In every age group current smokers died more often than others within nine years. With all ages together the gap looks small.</figcaption>
</figure>

<a href="#fig-ages" class="quarto-xref">Figure 1</a> shows that smoking is commoner among the young, and death among the
old, so the smokers were measured against an older group.

This mixing is called **confounding**. A third thing, which the habit we study
does not cause, goes with the habit and with the outcome, and the simple ratio
credits its work to the habit. The third thing is a **confounder**. The simple
ratio, with nothing else taken into account, is the **crude** one.

{{% lectures/code %}}

``` r
ages <- c("40 to 49", "50 to 59", "60 to 69", "70 to 79")
band <- function(age) {
  cut(age, c(39, 49, 59, 69, 79), labels = ages)
}
known$band <- band(known$age)
smoke_share <- tapply(known$smokes, known$band, mean)
round(100 * smoke_share)
```

    40 to 49 50 to 59 60 to 69 70 to 79 
          28       25       18       10 

``` r
by_age <- tapply(known$dead, list(known$band, known$smokes), mean)
colnames(by_age) <- c("others", "smokers")
round(100 * by_age, 1)
```

             others smokers
    40 to 49    2.2     6.8
    50 to 59    5.7    14.7
    60 to 69   12.7    28.0
    70 to 79   30.6    50.0

``` r
library(ggplot2)
rows <- c(ages, "All ages")
both <- rbind(known, transform(known, band = "All ages"))
share <- tapply(both$smokes, factor(both$band, rows), mean)
names_y <- paste0(rows, "\n", round(100 * share), "% smoke")
dots <- aggregate(dead ~ band + smokes, both, mean)
dots$row <- factor(dots$band, rev(rows), rev(names_y))
dots$who <- ifelse(dots$smokes, "Current smokers",
                   "Everybody else")
ggplot(dots, aes(100 * dead, row, colour = who)) +
  geom_line(aes(group = row), colour = "#dadbdb",
            linewidth = 2) +
  geom_hline(yintercept = 1.5, linetype = "dotted") +
  geom_point(aes(shape = who), size = 3.5) +
  geom_text(aes(label = round(100 * dead)), vjust = -0.8,
            show.legend = FALSE) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_x_continuous(limits = c(0, 55)) +
  labs(x = "Dead within nine years (%)", y = NULL,
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Compare like with like

The cure is to compare smokers with others of about the same age. We cut the
people into age groups, called **strata** (one is a stratum), and compare inside
each. To make one number of the four answers, a group that can tell us more
counts for more. Mantel and Haenszel proposed such a sum in 1959, and it serves
risk ratios too.[^1]

{{% lectures/walkthrough id="1" %}}
How much more often did smokers die, among people of the same age?
<!--slot-->

1.  In the forties, 51 of 751 smokers died, and 43 of
    1,934 others. Multiply each count of deaths by the size of the
    *other* group, and divide by all 2,685.

    For smokers, 51 × 1,934 / 2,685 = 36.7

    For others, 43 × 751 / 2,685 = 12.0

2.  In the fifties, 88 of 598, and 100 of 1,753.

    65.6 and 25.4

3.  In the sixties, 123 of 439, and 255 of 2,012.

    101.0 and 45.7

4.  In the seventies, 85 of 170, and 476 of 1,557.

    76.6 and 46.9

5.  Add the smokers' numbers, add the others', and divide.

    279.9 / 130.0 =
    2.15

{{% lectures/result %}}

Among people of about the same age, current smokers died within nine years
2.15 times as often as others (95% confidence interval
1.93 to 2.41).

{{% /lectures/result %}}
{{% lectures/formula %}}

$$RR_{MH} = \frac{\sum_i a_i\, n_{0i} / n_i}{\sum_i b_i\, n_{1i} / n_i}$$

In age group <span class="lc-nowrap">\(i\),</span> \(a_i\) of the \(n_{1i}\) smokers died, and \(b_i\) of the
\(n_{0i}\) others. \(n_i\) is both together.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
mh <- function(exposed, dead, group) {
  a <- tapply(exposed & dead, group, sum)  # exposed, died
  b <- tapply(!exposed & dead, group, sum) # others, died
  n1 <- tapply(exposed, group, sum)
  n0 <- tapply(!exposed, group, sum)
  n <- n1 + n0
  top <- sum(a * n0 / n)
  bottom <- sum(b * n1 / n)
  ratio <- top / bottom
  # error of ln(ratio): Greenland and Robins (1985)
  se <- sqrt(sum(n1 / n * n0 / n * (a + b) - a * b / n) /
               (top * bottom))
  c(ratio = ratio, low = ratio * exp(-1.96 * se),
    high = ratio * exp(1.96 * se))
}
mh_smoke <- mh(known$smokes, known$dead, known$band)
mh_smoke
```

       ratio      low     high 
    2.153620 1.925120 2.409242 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is the **Mantel-Haenszel risk ratio**, still one share of deaths divided by
another. Its confidence interval holds the values that are plausible if only
chance is at work.

{{% lectures/keynumber %}}
2.15
<!--slot-->

times as often as others of about the same age did current smokers die within
nine years. Crude, it seemed 1.47.

{{% /lectures/keynumber %}}

The four groups do not agree, however. The ratio is
3.1 in the forties and only
1.6 in the seventies, so one number is a kind
of average.

{{% lectures/deeper %}}
For the formal version: assumptions, error, reporting
<!--slot-->

**The interval.** With \(RR\) as above, the variance of its logarithm
(Greenland and Robins)[^2] is

$$v = \frac{\sum_i \left( n_{1i} n_{0i} m_i / n_i^2 - a_i b_i / n_i \right)}{R\, S}$$

Here \(m_i = a_i + b_i\) is the number of deaths in group <span class="lc-nowrap">\(i\),</span> and \(R\) and
\(S\) are the top and bottom of the ratio. The limits are
<span class="lc-nowrap"><span class="lc-nowrap">\(\exp(\ln RR \pm 1.96 \sqrt{v})\).</span></span>

**What it assumes.** People are counted one by one and independently, everybody
is followed for the whole period, exposure and outcome are recorded correctly,
and *inside* a group the two sides are alike in everything else that matters. It
also reads best when the groups share one ratio. Ours do not, so the figure is a
weighted average that depends on the mix of ages.

**How fine to slice.** A wide age group still holds younger smokers and older
others, so some confounding stays inside it. This leftover is called **residual
confounding**.

Two groups, under 60 and from 60, give 1.93. Four give
2.15, and every single year of age on its own
2.17. Here four did most of the work.

The 4 people with no answer about smoking are left out.
25 people still alive were followed for a little less than nine years,
and count as alive. High blood pressure here lacks "ever told", which this file
does not record. The survey
drew areas and then people in them, and we use no survey weights, so the
numbers describe these people and not the United States.

**For a report**: "Among 9,214 adults aged 40 to 79,
17.7% of current smokers and
12.0% of others died within nine years (crude risk
ratio 1.47; Mantel-Haenszel risk ratio over four age groups
2.15, 95% confidence interval 1.93 to 2.41)."

{{% lectures/code %}}

``` r
two <- mh(known$smokes, known$dead, known$age >= 60)
single <- mh(known$smokes, known$dead, known$age)
rbind(two_groups = two, four_groups = mh_smoke,
      single_years = single)
```

                    ratio      low     high
    two_groups   1.929101 1.724917 2.157455
    four_groups  2.153620 1.925120 2.409242
    single_years 2.174295 1.944464 2.431292

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## The same hand pushes the other way

Age goes with blood pressure too, the other way round. Only
25 in 100 of those in their forties have high blood
pressure (140/90 mm Hg or more, or treated), against
73 in 100 in their seventies. So the high group is
older, and age's deaths were counted against its pressure. Within age groups the
ratio falls from 2.38 to 1.43 (95% confidence
interval 1.29 to 1.60).

{{% lectures/table %}}
<div class="table-scroll">

|                      |    Smoking | High pressure |
|:---------------------|-----------:|--------------:|
| Older people have it | less often |    more often |
| Older people die     | more often |    more often |
| Crude risk ratio     |       1.47 |          2.38 |
| Within age groups    |       2.15 |          1.43 |

</div>
<!--slot-->
US adults, death within nine years. Age pushes the two ratios in opposite directions.
{{% /lectures/table %}}

A confounder that comes with the **exposure** (what we compare by) and with more
deaths pushes the crude ratio up. One that brings more deaths and *less*
exposure pushes it down.

{{% lectures/takeaway %}}

Within age groups, smoking's risk ratio rose from 1.47 to
2.15, and that of high blood pressure fell from
2.38 to 1.43.

{{% /lectures/takeaway %}}

Age is not the only bystander. Our district was made up by computer, so there we
know what causes what, and smoking was given no effect at all on blood
pressure.

Yet smokers there have high pressure a little more often than others, by a ratio
of 1.04. Most smokers are men, since
68 in 100 men smoke, and
3 in 100 women. So smokers against others is largely
men against women.

{{% lectures/deeper %}}
A ratio of prevalences from a model, with an error to trust
<!--slot-->

A **prevalence** is the share who have something now, so ours is a
**prevalence ratio**. A logistic model would give an odds ratio, which lies
further from 1 when the thing is common. A **Poisson model**, made for counts,
gives ratios of shares directly. For a yes-or-no outcome its own standard errors
are wrong, usually too wide. A [**robust** or **sandwich** error](/lectures/statistics/diagnostics/) repairs
them.[^3]

$$V = B^{-1} M B^{-1}$$

\(B = X^{\top} \mathrm{diag}(\hat\mu) X\) comes from the model, and
\(M = X^{\top} \mathrm{diag}((y - \hat\mu)^2) X\) from how far each person was
from it. \(X\) holds one row for each person, \(y\) is 1 or 0, and \(\hat\mu\)
is the model's share for that person.

Crude, the ratio is 1.04 (1.00 to 1.09). With
age only it is 1.05, a little further from the truth of 1.
With sex only it is 0.99, and with both
0.99 (0.94 to 1.04). Allowing for part of the
confounding need not bring you part of the way. In real data nobody tells you
the truth to compare with.

The district is all its adults, so read these intervals as the play of chance in
how such a district comes about. They treat people as independent, though
neighbours are alike; an error that adds up each village first would be the
next step.[^4]

{{% lectures/code %}}

``` r
prev_ratio <- function(formula, data) {
  m <- glm(formula, family = poisson, data = data)
  X <- model.matrix(m)
  B <- crossprod(X * fitted(m), X)
  M <- crossprod(X * residuals(m, "response"))
  V <- solve(B) %*% M %*% solve(B)
  i <- which(colnames(X) == "smoker")
  est <- coef(m)[[i]] + c(0, -1.96, 1.96) * sqrt(V[i, i])
  setNames(exp(est), c("ratio", "low", "high"))
}
pr <- rbind(
  crude = prev_ratio(high ~ smoker, district),
  age = prev_ratio(high ~ smoker + age, district),
  sex = prev_ratio(high ~ smoker + sex, district),
  both = prev_ratio(high ~ smoker + age + sex, district))
round(pr, 3)
```

          ratio   low  high
    crude 1.043 1.001 1.086
    age   1.052 1.013 1.092
    sex   0.986 0.934 1.042
    both  0.986 0.937 1.037

{{% /lectures/code %}}
{{% /lectures/deeper %}}

With sex and age taken into account, the ratio is 0.99
(0.94 to 1.04): no link to speak of, as
built.

{{% lectures/code %}}

``` r
cohort$band <- band(cohort$age)
high_share <- tapply(cohort$high, cohort$band, mean)
round(100 * high_share)
```

    40 to 49 50 to 59 60 to 69 70 to 79 
          25       43       63       73 

``` r
risk <- tapply(cohort$dead, cohort$high, mean)
rr_high <- risk[["TRUE"]] / risk[["FALSE"]]
mh_high <- mh(cohort$high, cohort$dead, cohort$band)
c(crude = rr_high, mh_high)
```

       crude    ratio      low     high 
    2.381781 1.434172 1.285124 1.600506 

``` r
district <- read.csv("../../data/district.csv") # simulated
district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
share_smoke <- tapply(district$high, district$smoker, mean)
pr_crude <- share_smoke[["1"]] / share_smoke[["0"]]
pr_crude
```

    [1] 1.042575

``` r
men <- tapply(district$smoker, district$sex, mean)
round(100 * men)
```

    female   male 
         3     68 

{{% lectures/then %}}
A ratio of prevalences from a model, with an error to trust
{{% /lectures/then %}}
{{% /lectures/code %}}

## Draw it before you adjust it

Taking everything in the file into account sounds safest, but removing some
third things does harm. Before any sum, draw what leads to what, with an arrow from
each cause to its effect. This is a **causal diagram**.[^5]

<figure id="fig-diagram">
<img src="figures/fig-diagram-1.svg" alt="Three small diagrams. Confounder: arrows from age to smoking and to death, and from smoking to death. Mediator: an arrow from body weight to blood pressure and from there to death, and another straight from body weight to death. Collider: arrows from a bad knee and from poor hearing both point to a clinic visit, with no arrow between knee and hearing." loading="lazy">
<figcaption>Figure 2: Three ways a third thing can stand. A drawing of ideas, with no data.</figcaption>
</figure>

At the top of <a href="#fig-diagram" class="quarto-xref">Figure 2</a>, age leads both to smoking habits and to death, and
smoking cannot change anybody's age. So age is a confounder.

In the middle, extra body weight raises blood pressure, and high pressure can
kill. Pressure is partly *how* weight does its harm, a step on the way called a
**mediator**. If we ask what weight does among people with the same pressure, we
throw away part of the answer. If we ask about pressure, weight is a confounder.

At the bottom is the trap from
[The People Who Never Came](/lectures/community-epidemiology/population/).
Looking only at clinic visitors makes bad knees and poor hearing seem linked when
they are not. The visit is a common effect, a **collider**. Choosing people by it, or
adjusting for it, makes a bias that was not there.

No file says which is which. That comes from what we know about bodies and lives,
and sensible people may draw it differently.

{{% lectures/code %}}

``` r
kinds <- c("Confounder: a common cause",
           "Mediator: a step on the way",
           "Collider: a common effect")
kinds <- factor(kinds, levels = kinds)
node <- function(k, x, y, label) {
  data.frame(kind = kinds[k], x, y, label)
}
nodes <- rbind(
  node(1, c(2, 0.6, 3.4), c(2, 1, 1),
       c("Age", "Smoking", "Death")),
  node(2, c(0.6, 2, 3.4), c(2, 1, 2),
       c("Body weight", "Blood pressure", "Death")),
  node(3, c(0.6, 3.4, 2), c(2, 2, 1),
       c("Bad knee", "Poor hearing", "Clinic visit")))
# an arrow from one node to another, stopping short of both
arrow_to <- function(k, from, to, gap = 0.24) {
  at <- nodes[nodes$kind == kinds[k], ]
  p <- at[from, c("x", "y")]
  q <- at[to, c("x", "y")]
  data.frame(kind = kinds[k],
    x = p$x + gap * (q$x - p$x), y = p$y + gap * (q$y - p$y),
    xend = q$x - gap * (q$x - p$x),
    yend = q$y - gap * (q$y - p$y))
}
arrows <- rbind(
  arrow_to(1, 1, 2), arrow_to(1, 1, 3), arrow_to(1, 2, 3, 0.2),
  arrow_to(2, 1, 2), arrow_to(2, 2, 3), arrow_to(2, 1, 3, 0.22),
  arrow_to(3, 1, 3), arrow_to(3, 2, 3))
ggplot(nodes, aes(x, y)) +
  geom_segment(data = arrows,
    aes(xend = xend, yend = yend), linewidth = 0.7,
    arrow = grid::arrow(length = grid::unit(7, "pt"),
                        type = "closed")) +
  geom_label(aes(label = label), fill = "white") +
  facet_wrap(~kind, ncol = 1) +
  coord_cartesian(xlim = c(0, 4), ylim = c(0.8, 2.2)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Let a model hold things equal

Strata soon run out, because cutting by age, sex, weight and diabetes at once
leaves many boxes with a person or two. A **regression model** gets further by assuming that
each thing multiplies the rate of dying by its own factor.

Ours is the Cox model of [Eleven Years Later](/lectures/community-epidemiology/cohort/). It
gives a **hazard ratio**, which is how many times as fast deaths come in one
group among those still alive, over the whole follow-up. That is not a risk ratio. Here
smokers are compared with people who **never** smoked.

Each question gets its own list. For blood pressure we take age and sex, then
also smoking, body weight, diabetes and family income. For smoking we take age and
sex, then only income, since smoking may act through weight and diabetes.

<figure id="fig-turn">
<img src="figures/fig-turn-1.svg" alt="Hazard ratios of death with 95% intervals, in two panels. High blood pressure: 2.45 crude, 1.40 with age and sex, 1.28 with more. Current against never smoking: 2.00 crude, 2.69 with age and sex, 2.31 with income added." loading="lazy">
<figcaption>Figure 3: Among US adults, taking age and sex into account moves the two hazard ratios opposite ways. The last row of each uses the 8,357 and 8,460 people with every answer.</figcaption>
</figure>

In <a href="#fig-turn" class="quarto-xref">Figure 3</a>, the hazard ratio for high blood pressure starts at 2.45, falls to
1.40 with age and sex, and to 1.28 with
more (95% confidence interval 1.14 to 1.44). Smoking starts at
2.00, *rises* to 2.69, and settles at
2.31 once income is in (2.02 to 2.64). Poorer
people smoke more and die sooner, so age and sex still left smoking some of
poverty's share.

The model also prints numbers for age, sex and income. Do not read them as
answers about those, because it was built for one question.[^6]

{{% lectures/deeper %}}
What went into the models, and what they take for granted
<!--slot-->

**The people.** Those with a missing answer drop out of a model that asks for
it. On the same people, age and sex alone give 1.38 for
blood pressure and 2.65 for smoking, so the last step
comes mostly from what was added, not from who was lost.

**Income** belongs in: 35 in 100 smoke among those with a
family income at or below the poverty line, and 13 in 100
above four times that line. **Diabetes** is a harder call. We count it as a
confounder, since it shares causes with high blood pressure.

**Heart disease at the start** is left out of the list on purpose, because high
pressure can cause it. Leaving out the people who had it, instead, gives
1.29 for blood pressure.

**Proportional hazards** means that a ratio holds steady over the follow-up. A
standard check finds this doubtful for age and for smoking. Giving every year of
age its own course of risk, instead of one factor for each year older, changes
little: 1.42 for blood pressure and
2.67 for smoking, each with
sex.

A hazard ratio is an average over the follow-up, and is harder to read than it
looks.[^7]

**For a report**, name every variable in the model and why it is there, give the
number of people and deaths, show the crude figure beside the adjusted one, and
call it "adjusted", not ["the effect"](/lectures/statistics/causal/).

{{% lectures/code %}}

``` r
complete <- function(vars) {
  cohort[complete.cases(cohort[, vars]), ]
}
everything <- complete(c("smoking", "bmi", "diabetes", "income"))
with_income <- complete(c("smoking", "income"))
same <- rbind(
  high = ratio_of(fit(c("high", "age", "sex"), everything),
                  "highTRUE"),
  smoke = ratio_of(fit(c("smoking", "age", "sex"), with_income),
                   "smokingcurrent"),
  no_heart = ratio_of(fit(c("high", "age", "sex", "smoking",
    "bmi", "diabetes", "income"), cohort[cohort$heart == 0, ]),
    "highTRUE"))
round(same, 2)
```

                  2.5 % 97.5 %
    high     1.38  1.23   1.54
    smoke    2.65  2.33   3.03
    no_heart 1.29  1.14   1.46

``` r
# share who smoke now, by family income over the poverty line
line <- cut(known$income, c(-Inf, 1, 4, Inf))
round(100 * tapply(known$smokes, line, mean))
```

    (-Inf,1]    (1,4] (4, Inf] 
          35       21       13 

``` r
cox.zph(m_high[[2]])
```

            chisq df      p
    high    0.175  1 0.6756
    age     9.612  1 0.0019
    sex     3.543  1 0.0598
    GLOBAL 15.268  3 0.0016

``` r
cox.zph(m_smoke[[2]])
```

            chisq df      p
    smoking  7.12  2 0.0285
    age      9.19  1 0.0024
    sex      3.26  1 0.0711
    GLOBAL  17.13  4 0.0018

``` r
by_year <- list(
  high = fit(c("high", "sex", "strata(age)")),
  smoke = fit(c("smoking", "sex", "strata(age)")))
round(ratio_of(by_year$high, "highTRUE"), 2)
```

            2.5 % 97.5 % 
      1.42   1.27   1.58 

``` r
round(ratio_of(by_year$smoke, "smokingcurrent"), 2)
```

            2.5 % 97.5 % 
      2.67   2.36   3.03 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(survival)
cohort$smoking <- factor(cohort$smoking,
                         c("never", "former", "current"))
fit <- function(right, data = cohort) {
  f <- reformulate(right, "Surv(months, died)")
  coxph(f, data = data)
}
m_high <- list(
  fit("high"),
  fit(c("high", "age", "sex")),
  fit(c("high", "age", "sex", "smoking", "bmi", "diabetes",
        "income")))
m_smoke <- list(
  fit("smoking"),
  fit(c("smoking", "age", "sex")),
  fit(c("smoking", "age", "sex", "income")))
# hazard ratio and 95% limits for one term
ratio_of <- function(m, term) {
  exp(c(coef(m)[[term]], confint(m)[term, ]))
}
hr_high <- t(sapply(m_high, ratio_of, "highTRUE"))
hr_smoke <- t(sapply(m_smoke, ratio_of, "smokingcurrent"))
round(hr_high, 2)
```

              2.5 % 97.5 %
    [1,] 2.45  2.22   2.72
    [2,] 1.40  1.26   1.56
    [3,] 1.28  1.14   1.44

``` r
round(hr_smoke, 2)
```

              2.5 % 97.5 %
    [1,] 2.00  1.77   2.26
    [2,] 2.69  2.37   3.05
    [3,] 2.31  2.02   2.64

``` r
steps <- c("Crude", "Age and sex", "And more")
panels <- c("High blood pressure",
            "Current smoking, against never")
est <- data.frame(rbind(hr_high, hr_smoke))
names(est) <- c("hr", "low", "high")
est$step <- factor(rep(steps, 2), rev(steps))
est$panel <- factor(rep(panels, each = 3), panels)
ggplot(est, aes(hr, step)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.25,
                colour = "#0f7981", orientation = "y") +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.2f", hr)), vjust = -0.8) +
  facet_wrap(~panel, ncol = 1) +
  scale_x_continuous(limits = c(0.9, 3.2)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 0.9))) +
  labs(x = "Hazard ratio (1: no difference)", y = NULL)
```

{{% lectures/then %}}
What went into the models, and what they take for granted
{{% /lectures/then %}}
{{% /lectures/code %}}

## One number is not always enough

One more coin matters a lot in a pocket that holds one, and hardly at all in a
pocket that holds thirty. A ratio depends on what is there already, and in old
age a lot of death is there already. So we would expect smaller ratios in the
old.

<figure id="fig-modify">
<img src="figures/fig-modify-1.svg" alt="Risk ratios with 95% intervals by age group. High blood pressure: 3.1 in the forties, 1.9 in the fifties, 1.4 in the sixties, 1.1 in the seventies, where the interval reaches 1. Current smoking against everybody else: 3.1, 2.6, 2.2 and 1.6." loading="lazy">
<figcaption>Figure 4: US adults, death within nine years. Both risk ratios are smaller in older age groups, above all for blood pressure.</figcaption>
</figure>

<a href="#fig-modify" class="quarto-xref">Figure 4</a> shows that they are. To test this, we set the forties against the
seventies.

The ratio in the forties is 2.8 times the ratio in the seventies,
with plausible values from 1.8 to 4.2. No
difference would be 1. Subtract instead, and the extra deaths in 100 are
4.8 in the forties and
3.3 in the seventies. That gap of
1.5 could be anything from −3.8 to
+6.8, so on this scale we cannot tell.

When the link between exposure and outcome differs between kinds of people, we
call it **effect modification**. It is a finding, to be reported group by group,
and it depends on the measure. The smokers' ratio
falls with age, while their extra deaths grow from
5 in 100 to
19 in 100.

A pooling of 61 studies, of a million adults without earlier vascular disease,
found that deaths from it rose with blood pressure proportionally less at older
ages, yet by more deaths.[^8]

None of this says that an older patient's blood pressure may be left alone. A
smaller ratio on a high risk can still mean many people, and our figures tested
no treatment.

{{% lectures/code %}}

``` r
# risk ratio and difference, exposed against not, with errors
compare <- function(x, dead) {
  n <- as.vector(table(x))
  d <- as.vector(tapply(dead, x, sum))
  p <- d / n
  c(ratio = p[2] / p[1], se_ln = sqrt(sum(1 / d - 1 / n)),
    diff = p[2] - p[1], se_diff = sqrt(sum(p * (1 - p) / n)))
}
high_age <- t(sapply(split(cohort, cohort$band),
  function(g) compare(g$high, g$dead)))
smoke_age <- t(sapply(split(known, known$band),
  function(g) compare(g$smokes, g$dead)))
round(high_age, 3)
```

             ratio se_ln  diff se_diff
    40 to 49 3.070 0.201 0.048   0.011
    50 to 59 1.894 0.142 0.052   0.012
    60 to 69 1.422 0.105 0.051   0.015
    70 to 79 1.110 0.081 0.033   0.025

``` r
round(smoke_age, 3)
```

             ratio se_ln  diff se_diff
    40 to 49 3.054 0.203 0.046   0.010
    50 to 59 2.580 0.138 0.090   0.016
    60 to 69 2.211 0.096 0.153   0.023
    70 to 79 1.636 0.086 0.194   0.040

``` r
both_age <- data.frame(rbind(high_age, smoke_age))
both_age$age <- factor(rep(ages, 2), ages)
both_age$what <- rep(c("High blood pressure",
                       "Current smoking"), each = 4)
side <- position_dodge(width = 0.5)
ggplot(both_age, aes(age, ratio, colour = what, shape = what)) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_errorbar(aes(ymin = ratio * exp(-1.96 * se_ln),
                    ymax = ratio * exp(1.96 * se_ln)),
                width = 0.2, position = side) +
  geom_point(size = 3, position = side) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(17, 16)) +
  scale_y_log10(breaks = 1:5) +
  labs(x = "Age", y = "Risk ratio (log scale)",
       colour = NULL, shape = NULL)
```

``` r
young <- high_age["40 to 49", ]
old <- high_age["70 to 79", ]
of <- young[["ratio"]] / old[["ratio"]]
se <- sqrt(young[["se_ln"]]^2 + old[["se_ln"]]^2)
ratios <- c(of, of * exp(c(-1.96, 1.96) * se))
ratios
```

    [1] 2.766421 1.808006 4.232886

``` r
gap <- young[["diff"]] - old[["diff"]]
se_gap <- sqrt(young[["se_diff"]]^2 + old[["se_diff"]]^2)
gaps <- 100 * c(gap, gap + c(-1.96, 1.96) * se_gap)
gaps
```

    [1]  1.505527 -3.812836  6.823889

{{% /lectures/code %}}

## Cause or bystander

Both adjusted ratios stay above 1, with intervals clear of 1. That alone does not
make a cause. In 1965 Austin Bradford Hill set out nine things to look at, which
he meant as viewpoints to weigh.[^9]

**Order in time.** Habit and pressure were recorded before the deaths. Illness
can come before both, as when the sick give up smoking or their pressure falls.

**Dose.** For smoking, more exposure roughly does more harm. With age and sex,
former smokers stand at 1.38, between
never (1) and current (2.69). Blood pressure
makes no clean staircase.

Against an upper pressure under 120, the hazard ratios for the 120s, the 130s,
140 to 159, and 160 or more are 0.85, 0.89, 1.03
and 1.31. The 120s come out lower than those under 120, and only the
top group stands clearly higher (1.10 to 1.56). Illness and treatment both
lower readings, which may be why. The pooled studies found those deaths climbing
steadily from about 115 upwards.

**Experiment.** Trials that lowered blood pressure with drugs saw
fewer strokes and heart attacks.[^10] Nobody may be made to smoke for a
trial, so that case rests on watching people, as ours does.

Adjusting works only with what was measured, and only as well as it was
measured. This file says nothing about exercise, food, alcohol, or how many
cigarettes over how many years. Blood pressure was read at one visit. Some
confounding is surely left, and we cannot say which way it pushes.

So do not call 1.28 and 2.31 the
effect of pressure or of smoking. They compare people alike in the few things we had.

{{% lectures/deeper %}}
How strong would a hidden cause have to be?
<!--slot-->

One way to say what is left is to ask how strong an unmeasured confounder would
need to be to explain a ratio away completely. VanderWeele and Ding call the
answer the **E-value**.[^11] For a risk ratio above 1,

$$E = RR + \sqrt{RR (RR - 1)}$$

For smoking, a hidden thing would have to be tied to both smoking and death by a
risk ratio of at least 3.7 each (or more for one
if less for the other), over and above age, to remove the
2.15. For blood pressure
2.2 would do. To bring the lower limit of the
interval down to 1, 3.3 and
1.9 would be enough.

The number does not say whether such a thing exists, and it covers confounding
only, not poor measurement or who got into the study.

More ways to size a hidden cause are in
[What Would Change Our Mind?](/lectures/causal-inference/sensitivity/).

{{% lectures/code %}}

``` r
evalue <- function(rr) rr + sqrt(rr * (rr - 1))
rbind(smoking = evalue(mh_smoke[1:2]),
      pressure = evalue(mh_high[1:2]))
```

                ratio      low
    smoking  3.729837 3.259649
    pressure 2.223270 1.890450

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cohort$level <- cut(cohort$sbp, c(0, 120, 130, 140, 160, Inf),
  c("under 120", "120s", "130s", "140 to 159", "160 up"),
  right = FALSE) # 120 itself belongs to the 120s
stairs <- coxph(Surv(months, died) ~ level + age + sex, cohort)
round(exp(coef(stairs))[1:4], 2)
```

          level120s       level130s level140 to 159     level160 up 
               0.85            0.89            1.03            1.31 

{{% lectures/then %}}
How strong would a hidden cause have to be?
{{% /lectures/then %}}
{{% /lectures/code %}}

## A line for the talk

The officer crosses out "not so bad". Among people of about the same age,
current smokers died 2.15 times as often as others. High blood
pressure keeps a smaller ratio of 1.43, having borrowed much of
its first figure from age. We are ready to treat both as causes, on this and much
more. How large either harm is in our own villages, these numbers cannot say.

[^1]: Mantel, N., & Haenszel, W. (1959). Statistical aspects of the analysis of
    data from retrospective studies of disease. *Journal of the National Cancer
    Institute*, 22(4), 719-748. <https://doi.org/10.1093/jnci/22.4.719>

[^2]: Greenland, S., & Robins, J. M. (1985). Estimation of a common effect
    parameter from sparse follow-up data. *Biometrics*, 41(1), 55-68.
    <https://doi.org/10.2307/2530643>

[^3]: Zou, G. (2004). A modified Poisson regression approach to prospective
    studies with binary data. *American Journal of Epidemiology*, 159(7),
    702-706. <https://doi.org/10.1093/aje/kwh090>

[^4]: Barros, A. J. D., & Hirakata, V. N. (2003). Alternatives for logistic
    regression in cross-sectional studies. *BMC Medical Research Methodology*,
    3, 21. <https://doi.org/10.1186/1471-2288-3-21>

[^5]: Greenland, S., Pearl, J., & Robins, J. M. (1999). Causal diagrams for
    epidemiologic research. *Epidemiology*, 10(1), 37-48.
    <https://doi.org/10.1097/00001648-199901000-00008>

[^6]: Westreich, D., & Greenland, S. (2013). The table 2 fallacy: presenting
    and interpreting confounder and modifier coefficients. *American Journal of
    Epidemiology*, 177(4), 292-298. <https://doi.org/10.1093/aje/kws412>

[^7]: Hernán, M. A. (2010). The hazards of hazard ratios. *Epidemiology*,
    21(1), 13-15. <https://doi.org/10.1097/EDE.0b013e3181c1ea43>

[^8]: Prospective Studies Collaboration (2002). Age-specific relevance of usual
    blood pressure to vascular mortality. *The Lancet*, 360(9349), 1903-1913.
    <https://doi.org/10.1016/S0140-6736(02)11911-8>

[^9]: Hill, A. B. (1965). The environment and disease: association or
    causation? *Proceedings of the Royal Society of Medicine*, 58(5), 295-300.
    <https://doi.org/10.1177/003591576505800503>

[^10]: Blood Pressure Lowering Treatment Trialists' Collaboration (2021).
    Pharmacological blood pressure lowering for primary and secondary prevention
    of cardiovascular disease across different levels of blood pressure. *The
    Lancet*, 397(10285), 1625-1636.
    <https://doi.org/10.1016/S0140-6736(21)00590-0>

[^11]: VanderWeele, T. J., & Ding, P. (2017). Sensitivity analysis in
    observational research: introducing the E-value. *Annals of Internal
    Medicine*, 167(4), 268-274. <https://doi.org/10.7326/M16-2607>
