---
title: Eleven Years Later
description: >-
  Thousands of adults had their blood pressure taken once, and were followed for
  years. Rates, survival curves and the hazard ratio, for people who were not
  all watched equally long.
date: 2025-03-29T00:00:00.000Z
weight: 130
tags:
  - epidemiology
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/comm-epid/cohort/
  - /lectures/comm-epid/cohort/slide/
params:
  kind: lecture
---


Measles passes from child to child in days. High blood pressure works over
years, too slowly to watch. "9,670 adults were examined, once," says
the health officer. "Who is still alive?"

They were 40 to 79 years old and were examined in the United States from 2005 to
2010. Public death records say who had died by the end of 2019, with a few
details altered to protect people. We borrow them to learn how to follow a group
over time. We count them as they are, so they do not stand for all US adults, let
alone for our district.

We keep the 9,218 whose blood pressure and treatment are known.
**High blood pressure** means an upper pressure of 140 mm Hg or more, a lower one
of 90 or more, or treatment for it. Having been told about it, which also counts
elsewhere in this course, is not recorded here.

A group followed forward from a starting point is a **cohort**. A researcher who
records blood pressure and then waits runs a **prospective** study. One who
rebuilds the story from old records, after everything has happened, runs a
**retrospective** one. Ours has a bit of both: pressure was measured before
anybody had died, and we arrive years later to read what became of them.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
cohort$years <- cohort$months / 12 # time watched
```

{{% /lectures/code %}}

## Nine years was our choice

In [Twice the Risk of What?](/lectures/community-epidemiology/association/) we counted who had
died within nine years: 19 in every 100
people with high pressure and 8 in every
100 without. That is a **risk ratio** of
2.38.

What does that sum throw away? Look at six of the people, picked by hand to show
the possible endings.

<figure id="fig-lines">
<img src="figures/fig-lines-1.svg" alt="Six horizontal lines starting at year zero, one for each person, A to F. A ends in a death at 3.3 years, C at 10.4 and E at 12.5. B, D and F end alive, at 9.2, 11.2 and 14.6 years. A dashed line at 9 years cuts across all six." loading="lazy">
<figcaption>Figure 1: Six people from the cohort, chosen to show the cases. Each line is the time we could watch one of them. The nine-year sum stops at the dashed line.</figcaption>
</figure>

The nine-year sum in <a href="#fig-lines" class="quarto-xref">Figure 1</a> loses two things. It ignores everything to the
right of the line, where 491 of the 1,712 deaths
in the whole cohort happened. And to the left of it, a death in the first month
counts the same as a death in the ninth year.

Why not simply wait and count at fifteen years? Because few people could be
watched that long. The records stop at the end of 2019 for everybody, so the
earlier somebody was examined, the longer we could watch. Those still alive had
been watched for anything from a little under 9 to
15 years. The
average, counting those who died, was about 11 years.

A person who was alive when we stopped watching is called **censored**. We know
they lived at least that long, and nothing after it. That is half an answer, and
we want to use the half we have.

{{% lectures/code %}}

``` r
# six people picked by hand to show the different endings
ids <- c(81, 6064, 872, 2580, 247, 26)
few <- cohort[match(ids, cohort$person), ]
few$who <- LETTERS[1:6]
few[, c("who", "year", "months", "died")]
```

         who year months died
    81     A 2005     40    1
    6064   B 2009    110    0
    872    C 2005    125    1
    2580   D 2007    135    0
    247    E 2005    150    1
    26     F 2005    175    0

``` r
later <- sum(cohort$died == 1 & cohort$months > 108)
seen <- range(cohort$years[cohort$died == 0]) # the living
```

``` r
library(ggplot2)
ends <- c("Died", "Alive when last seen")
few$end <- factor(ends[2 - few$died], levels = ends)
few$name <- factor(paste("Person", few$who),
                   levels = paste("Person", rev(few$who)))
ggplot(few, aes(years, name)) +
  geom_vline(xintercept = 9, linetype = "dashed") +
  geom_segment(aes(x = 0, xend = years, yend = name),
               colour = "grey60", linewidth = 1.2) +
  geom_point(aes(shape = end, colour = end), size = 4,
             stroke = 1.6) +
  scale_shape_manual(values = c(4, 1)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_x_continuous(limits = c(0, 15), breaks = seq(0, 15, 3)) +
  labs(x = "Years since the examination", y = NULL,
       shape = NULL, colour = NULL)
```

{{% /lectures/code %}}

## Count the years, not only the people

A shop open for two months and a shop open all year cannot be compared by their
total sales, only by sales per month. For people, add up the time each one was
watched. One person watched for ten years gives ten
**person-years**, and so do ten people watched for one year. It is the idea of
[Count, Then Divide](/lectures/community-epidemiology/frequency/).

The six lines of <a href="#fig-lines" class="quarto-xref">Figure 1</a> laid end to end make 61
person-years, with 3 deaths. Deaths divided by person-years is a
**rate**: how often death came, for each year of life watched. Now do it for
everybody.

{{% lectures/walkthrough id="1" %}}
How often did death come, for each year of life watched?
<!--slot-->

1.  With high pressure, divide the deaths by the years watched.

    1,162 / 46,322 =
    0.0251

2.  Do the same without.

    550 / 52,840 =
    0.0104

3.  Multiply by 1,000, to read them as deaths per 1,000 person-years.

    25.1 and 10.4

4.  Divide one rate by the other.

    25.1 / 10.4 =
    2.41

{{% lectures/result %}}

With high pressure there were 25.1 deaths for every 1,000
person-years, without it 10.4. The **rate ratio** is
2.41, with plausible values from 2.18 to
2.67 (a 95% confidence interval).

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{rate} = \frac{\text{deaths}}{\text{person-years}}$$

$$SE_{\ln \text{rate ratio}} = \sqrt{\frac{1}{d_1} + \frac{1}{d_0}}$$

\(d_1\) and \(d_0\) are the deaths in the two groups. The interval is
<span class="lc-nowrap">\(\exp(\ln \text{ratio} \pm 1.96\, SE)\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
deaths <- tapply(cohort$died, cohort$high, sum)
watched <- tapply(cohort$years, cohort$high, sum)
rate <- 1000 * deaths / watched
rate_ratio <- rate[["TRUE"]] / rate[["FALSE"]]
se <- sqrt(sum(1 / deaths))
ci_rate <- exp(log(rate_ratio) + c(-1.96, 1.96) * se)
round(rbind(deaths, watched, rate), 1)
```

              FALSE    TRUE
    deaths    550.0  1162.0
    watched 52839.6 46321.8
    rate       10.4    25.1

``` r
c(ratio = rate_ratio, low = ci_rate[1], high = ci_rate[2])
```

       ratio      low     high 
    2.410000 2.177513 2.667309 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Every year anybody gave us is now used. But one rate for fifteen years treats a
year just after the examination like a year much later, when everybody is older.
We would like to see *when* people died.

## Who is still alive

Think of a row of hurdles. The share of runners who finish is the share that
clears the first, times the share of *those* that clears the second, and so on. A
**survival curve** treats every death as a hurdle, faced only by the people
still being watched. Its recipe is named after Kaplan and Meier, and
[After the Trial Ends](/lectures/health-economics/survival/) takes it more slowly. Try
it on our six.

{{% lectures/walkthrough id="2" %}}
What share of the six is still alive after 14 years?
<!--slot-->

1.  At year 3.3 six are watched and one dies.

    share through: 5/6

2.  At year 9.2 person B is alive, and the records hold no
    more. The share does not move, but B is no longer counted.

3.  At year 10.4 four are watched and one dies.

    share through: 3/4

4.  D leaves alive at year 11.2, so at year
    12.5 only two are watched, and one dies.

    share through: 1/2

5.  Multiply the shares.

    5/6 × 3/4 × 1/2 =
    0.31

{{% lectures/result %}}

We estimate that 31 in 100 are still alive. Counting B and D
as alive to the end would give 50. Leaving them out
would give 25.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$S(t) = \prod_{t_i \le t} \left(1 - \frac{d_i}{n_i}\right)$$

\(S(t)\) is the share still alive at time <span class="lc-nowrap">\(t\).</span> At each time \(t_i\) with a
death, \(d_i\) die out of the \(n_i\) still watched. \(\prod\) means "multiply
them all".

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
few$watched <- 6:1 # still watched just before each ending
few$through <- 1 - few$died / few$watched
few$curve <- cumprod(few$through)
print(few[, c("who", "years", "died", "watched", "curve")],
      digits = 2, row.names = FALSE)
```

     who years died watched curve
       A   3.3    1       6  0.83
       B   9.2    0       5  0.83
       C  10.4    1       4  0.62
       D  11.2    0       3  0.62
       E  12.5    1       2  0.31
       F  14.6    0       1  0.31

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Six people make a rough curve. A computer does the same for everybody.

<figure id="fig-km">
<img src="figures/fig-km-1.svg" alt="Two survival curves over 14 years, starting at 100 percent. The curve for people without high blood pressure stays higher and ends near 86 percent. The curve for people with high blood pressure ends near 68 percent. The gap widens steadily." loading="lazy">
<figcaption>Figure 2: The share still alive falls faster with high blood pressure. Shaded bands are 95% confidence intervals. The numbers underneath count the people still watched. These people, not adjusted for age.</figcaption>
</figure>

In <a href="#fig-km" class="quarto-xref">Figure 2</a> the curves part early and keep parting. If blood pressure had nothing
to do with when people died, a gap this large would turn up by chance in fewer
than 1 study in 1,000 (the **log-rank test**, p \< 0.001). The test takes it that
the people we stop seeing are no sicker or healthier than those we still see.

The curves also show something the nine-year sum hid: the risk ratio depends on
when you stop counting.

{{% lectures/table %}}
<div class="table-scroll">

| Years | High pressure | Not high | Ratio |
|------:|--------------:|---------:|------:|
|     1 |           1.7 |      0.6 |   2.7 |
|     5 |           8.8 |      3.6 |   2.5 |
|     9 |          18.9 |      7.9 |   2.4 |
|    13 |          29.3 |     13.4 |   2.2 |

</div>
<!--slot-->
Dead per 100 by each year, read from the curves, with and without high blood pressure.
{{% /lectures/table %}}

Wait long enough and everybody dies, in both groups, and the ratio of the risks
ends at exactly 1. We want a comparison that asks a different question.

{{% lectures/deeper %}}
When a curve can mislead
<!--slot-->

The curve rests on one condition: somebody who drops out of view would have gone
on to live like those who stay. Here a person who was alive is censored because
the records end, and when that happens was set by the year of the examination,
not by their health. The
25 people who were alive but watched
for a little less than nine years count as alive in the nine-year sum.

It would fail if people examined in different years differed in their chance of
dying, since they pass out of view at different times. And if patients stopped coming to a clinic because they felt
worse, no formula would repair the curve.

The rate from person-years asks for more: a rate that stays the same over the
whole time. Ours did not, because people grow older. The survival curve needs no
such thing.

Neither curve reaches one half. So there is no **median survival**, the time by
which half have died, to report. There is the time by which one in ten had died:

That is 5.6 years with high pressure and 10.5
years without.

{{% lectures/code %}}

``` r
tenth <- quantile(km, 0.1)$quantile
tenth
```

                      10
    high=FALSE 10.500000
    high=TRUE   5.583333

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(survival)
km <- survfit(Surv(years, died) ~ high, data = cohort)
summary(km, times = c(1, 5, 9, 13))
```

    Call: survfit(formula = Surv(years, died) ~ high, data = cohort)

                    high=FALSE 
     time n.risk n.event survival std.err lower 95% CI upper 95% CI
        1   4709      29    0.994 0.00113        0.992        0.996
        5   4569     140    0.964 0.00270        0.959        0.970
        9   4346     206    0.921 0.00393        0.913        0.929
       13   1166     158    0.866 0.00592        0.854        0.877

                    high=TRUE 
     time n.risk n.event survival std.err lower 95% CI upper 95% CI
        1   4417      75    0.983 0.00192        0.980        0.987
        5   4097     318    0.912 0.00422        0.904        0.921
        9   3637     453    0.811 0.00584        0.800        0.823
       13    840     284    0.707 0.00811        0.691        0.723

``` r
grid <- summary(km, times = seq(0, 14, 1 / 12))
alive <- data.frame(years = grid$time, share = 100 * grid$surv,
  low = 100 * grid$lower, up = 100 * grid$upper,
  group = ifelse(grid$strata == "high=TRUE", "High", "Not high"))
ticks <- c(0, 5, 9, 13)
risk <- summary(km, times = ticks)
under <- data.frame(years = risk$time,
  y = ifelse(risk$strata == "high=TRUE", -24, -12),
  n = num(risk$n.risk),
  group = ifelse(risk$strata == "high=TRUE", "High", "Not high"))
ggplot(alive, aes(years, share, colour = group)) +
  geom_ribbon(aes(ymin = low, ymax = up, fill = group),
              alpha = 0.2, colour = NA) +
  geom_line(aes(linetype = group), linewidth = 0.9) +
  geom_text(data = under, aes(years, y, label = n),
            show.legend = FALSE) +
  annotate("text", x = 7, y = 103, label = "not high pressure",
           colour = "#0f7981") +
  annotate("text", x = 7, y = 65, label = "high pressure",
           colour = "#8a4b00") +
  annotate("text", x = 0, y = 6, hjust = 0,
           label = "Still watched:") +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_continuous(breaks = ticks, limits = c(-0.5, 14)) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     limits = c(-28, 108)) +
  labs(x = "Years since the examination", y = "Still alive (%)") +
  theme(legend.position = "none")
```

``` r
at <- summary(km, times = c(1, 5, 9, 13))
dead_by <- matrix(1 - at$surv, ncol = 2,
  dimnames = list(c(1, 5, 9, 13), c("not_high", "high")))
ratio_by <- dead_by[, "high"] / dead_by[, "not_high"]
round(cbind(100 * dead_by, ratio = ratio_by), 2)
```

       not_high  high ratio
    1      0.61  1.67  2.73
    5      3.57  8.76  2.46
    9      7.92 18.87  2.38
    13    13.44 29.30  2.18

``` r
logrank <- survdiff(Surv(years, died) ~ high, data = cohort)
logrank
```

    Call:
    survdiff(formula = Surv(years, died) ~ high, data = cohort)

                  N Observed Expected (O-E)^2/E (O-E)^2/V
    high=FALSE 4734      550      919       148       321
    high=TRUE  4484     1162      793       172       321

     Chisq= 321  on 1 degrees of freedom, p= <2e-16 

{{% lectures/then %}}
When a curve can mislead
{{% /lectures/then %}}
{{% /lectures/code %}}

## Among those still alive

A risk is like the distance a car has covered since it set out. There is also the
speedometer, which says how fast it is going *now*. For death, the speedometer
reads: among the people still alive at this moment, how fast are deaths arriving?
That speed is the **hazard**. Dividing one group's hazard by the other's gives the
[**hazard ratio**](/lectures/statistics/survival/).

We cannot read a single instant by hand, but we can read a single year.

{{% lectures/walkthrough id="3" %}}
Among those still alive, how much faster did death come?
<!--slot-->

1.  When the second year began, 4,409 people with high
    pressure were still alive, and 4,705 without.

2.  During that year 70 and 36
    of them died, or in every 100:

    1.59 and
    0.77

3.  Divide the one share by the other.

    1.59 /
    0.77 =
    2.1

4.  Start afresh with those alive when the fifth year began.

    2.01 /
    0.74 =
    2.7

{{% lectures/result %}}

Among those still alive, death came
2.1 times as fast
with high pressure in the second year, and
2.7 times as fast in the
fifth.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
in_year <- function(k) {
  start <- cohort[cohort$months > 12 * (k - 1), ]
  died <- start$died == 1 & start$months <= 12 * k
  group <- factor(start$high, labels = c("not_high", "high"))
  rbind(alive = table(group),
    died = tapply(died, group, sum),
    share = 100 * tapply(died, group, mean))
}
second <- in_year(2)
fifth <- in_year(5)
round(second, 2)
```

          not_high    high
    alive  4705.00 4409.00
    died     36.00   70.00
    share     0.77    1.59

``` r
round(fifth, 2)
```

          not_high    high
    alive  4599.00 4175.00
    died     34.00   84.00
    share     0.74    2.01

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A single year has few deaths, so its ratio jumps about. The **Cox model** makes
this comparison at every moment when somebody dies, each time only among those
still watched, and finds the one ratio that fits all those moments best.

{{% lectures/keynumber %}}
2.45
<!--slot-->

is the hazard ratio: at any point in those fifteen years, among those still
alive, people with high pressure were dying at about this many times the speed of
the others.

{{% /lectures/keynumber %}}

Plausible values run from 2.22 to 2.72 (a 95%
confidence interval). The words that matter are "among those still alive" and
"speed". Here is where the number usually gets stretched.

{{% lectures/table %}}
<div class="table-scroll">

| It does not mean | What we found |
|:-----------------------------------|:-----------------------------------|
| 2.45 times as many of them died | After 13 years, 29 in 100 against 13: 2.2 times as many |
| They live 2.45 times shorter | Out of the first 13 years, they were alive for 11.3 years on average, the others for 12.3 |
| This person will die sooner than that one | It compares groups, and most people in both were still alive |
| Lowering pressure would cut the speed of dying by this much | Nobody's pressure was changed. We only watched |

</div>
<!--slot-->
How not to read a hazard ratio.
{{% /lectures/table %}}
{{% lectures/takeaway %}}

A hazard ratio of 2.45 compares how fast death came among those still alive. It
is not 2.45 times the chance of dying, and not a life 2.45 times shorter.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
crude <- coxph(Surv(years, died) ~ high, data = cohort)
hr <- exp(coef(crude))[[1]]
ci_hr <- exp(confint(crude))[1, ]
summary(crude)$conf.int
```

             exp(coef) exp(-coef) lower .95 upper .95
    highTRUE  2.454023  0.4074941  2.217146  2.716208

``` r
lived <- summary(km, rmean = 13)$table[, "rmean"]
lived # average years alive out of the first 13
```

    high=FALSE  high=TRUE 
      12.27001   11.29301 

{{% /lectures/code %}}

## The same age, the same sex

"Who are these people with high pressure?" asks the health officer again.
Mostly older ones, and older people die sooner whatever their pressure. The model
can compare people of the same age and sex, which is called **adjusting** for
them.

{{% lectures/table %}}
<div class="table-scroll">

| Compared         | Hazard ratio | 95% interval |
|:-----------------|-------------:|-------------:|
| Nothing else     |         2.45 | 2.22 to 2.72 |
| Same age and sex |         1.40 | 1.26 to 1.56 |

</div>
<!--slot-->
High blood pressure against not: most of the gap between the two groups goes with age and sex.
{{% /lectures/table %}}

The ratio shrinks from 2.45 to 1.40. In people rather than
speeds: give both groups the same ages and sexes, those of the whole cohort, and
the model puts the deaths within 13 years at 23.3 in 100
with high pressure and 17.7 without, where the curves
said 29.3 and
13.4. That leaves
5.6 extra deaths in 100, with
plausible values from 3.8 to 7.1 (95%
confidence interval). Why a number can fall like this is the subject of
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/).

Even 1.40 is not proof that pressure did it. Smoking, weight, diabetes
and much else still differ between the groups. The high group includes people on
treatment, and pressure was measured on one day only. The adjusted ratio
compares more fairly than the first one, and it is still what we saw, not what we
did.

{{% lectures/code %}}

``` r
adj <- coxph(Surv(years, died) ~ high + age + sex, data = cohort)
ahr <- exp(coef(adj))[["highTRUE"]]
ci_ahr <- exp(confint(adj))["highTRUE", ]
round(summary(adj)$conf.int, 3)
```

             exp(coef) exp(-coef) lower .95 upper .95
    highTRUE     1.404      0.712     1.263     1.560
    age          1.083      0.923     1.077     1.089
    sexmale      1.535      0.652     1.394     1.690

``` r
# dead by 13 years, both groups with everybody's age and sex
dead13 <- function(data) {
  fit <- coxph(Surv(years, died) ~ high + age + sex, data = data)
  base <- basehaz(fit, centered = FALSE)
  h <- max(base$hazard[base$time <= 13])
  risk <- function(v) {
    data$high <- v
    lp <- predict(fit, data, type = "lp", reference = "zero")
    mean(1 - exp(-h * exp(lp)))
  }
  c(high = risk(TRUE), not_high = risk(FALSE))
}
same <- dead13(cohort)
set.seed(1) # redraw the people 200 times for an interval
draws <- replicate(200, {
  again <- cohort[sample(nrow(cohort), replace = TRUE), ]
  -diff(dead13(again))[[1]]
})
gap <- quantile(draws, c(0.025, 0.975))
100 * c(same, difference = same[[1]] - same[[2]], gap)
```

          high   not_high difference       2.5%      97.5% 
     23.300108  17.740548   5.559561   3.754877   7.123873 

{{% /lectures/code %}}

## Does one ratio fit all the years?

A single hazard ratio takes it for granted that the ratio stays about the same
from the first year to the last. The speeds themselves may rise and fall; only
their ratio should hold. This is the assumption of **proportional hazards**, and
it can fail badly: a treatment might harm in the first year and help later. So
cut the follow-up into pieces and fit each on its own.

<figure id="fig-periods">
<img src="figures/fig-periods-1.svg" alt="Hazard ratios for four stretches of follow-up: years 0 to 3, 3 to 6, 6 to 9, and 9 onwards. With nothing else considered they are all between 2.2 and 2.7. Comparing the same age and sex they lie between 1.2 and 1.5. All intervals lie above 1, and neighbouring intervals overlap." loading="lazy">
<figcaption>Figure 3: For high blood pressure the hazard ratio stays much the same in each stretch of follow-up. Lines are 95% confidence intervals.</figcaption>
</figure>

In <a href="#fig-periods" class="quarto-xref">Figure 3</a> the ratio for high pressure wanders a little and shows no steady
drift, and a formal test finds no sign of one. For age in the adjusted model the
test does find a drift. Allowing for that leaves our answer for blood pressure
almost where it was, at 1.42.

{{% lectures/deeper %}}
Testing proportional hazards, and what one ratio still hides
<!--slot-->

The usual test asks whether the leftovers of the model, taken death by
death, trend with time. A small p-value says they do.

For high blood pressure it gives p =
0.68 in the adjusted model. That is a failure to
find a drift, not proof that there is none. For age it gives p =
0.002: if age's ratio held steady, a trend this
strong would turn up in about 2 studies in
1,000. Comparing only people of the same year of age and the same sex
(**stratifying**) lets age act in any way at all.

Steady over follow-up time does not mean the same for everybody. By age at the
examination, with nothing else considered:

The ratio is 3.2 for those who started in their
forties and 1.1 for those in their seventies, where the
interval (0.94 to 1.29) includes
no difference at all. A model with age and sex, in which the ratio for pressure
may change with age, finds the same trend.

There the ratio falls by about
2.5% for each year of
age at the start, and if it did not change at all, a trend this strong would turn
up in fewer than 1 study in 1,000. So 1.40 is an average over ages
that do not agree.

Even a steady ratio has a catch, pointed out by Hernán.[^1] An average
hazard ratio can depend on how long the study ran, though ours hardly moved, from
2.34 in the first three years to 2.45 over all of
them. And a ratio for a late stretch
compares survivors only: the frailest have left both groups, perhaps more of them
from one than from the other. His advice is to show survival curves as well,
adjusted ones when the groups differ.

{{% lectures/code %}}

``` r
age <- cut(cohort$age, c(39, 49, 59, 69, 79),
           labels = c("40s", "50s", "60s", "70s"))
age_hr <- t(sapply(split(cohort, age), function(part) {
  fit <- coxph(Surv(years, died) ~ high, data = part)
  c(ratio = exp(coef(fit))[[1]], exp(confint(fit))[1, ])
}))
round(age_hr, 2)
```

        ratio 2.5 % 97.5 %
    40s  3.16  2.24   4.46
    50s  1.78  1.40   2.27
    60s  1.39  1.15   1.66
    70s  1.10  0.94   1.29

``` r
varying <- coxph(Surv(years, died) ~ high * age + sex,
                 data = cohort)
round(summary(varying)$coefficients, 4)
```

                    coef exp(coef) se(coef)       z Pr(>|z|)
    highTRUE      1.9587    7.0900   0.3486  5.6182        0
    age           0.0939    1.0985   0.0041 23.1319        0
    sexmale       0.4193    1.5209   0.0493  8.5066        0
    highTRUE:age -0.0249    0.9754   0.0053 -4.7166        0

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So who dies sooner? In this cohort, the people with high pressure. Among those
still alive, they were dying 2.45 times as fast as the others, and
1.40 times as fast as others of their own age and sex. The first
number describes two groups as they were. The second comes closer to what blood
pressure may have to do with it. Neither is a number for our district.

We also learned how to compare lives of different length: count the time, draw
who is left, and compare speeds among those still there.

{{% lectures/deeper %}}
For the formal version: the Cox model and how to report it
<!--slot-->

The model writes the hazard of a person at time \(t\) as

$$h(t) = h_0(t) \, e^{\beta_1 x_1 + \beta_2 x_2 + \dots}$$

Here \(h_0(t)\) is the hazard of a reference person, left free to take any shape,
\(x_1, x_2, \dots\) describe the person (high pressure or not, age, sex), and
\(e^{\beta_1}\) is the hazard ratio for the first of them. It is estimated from
the order of the deaths, comparing at each death the one who died with all who
were still watched.

**Assumptions.** Censoring unrelated to the risk of death, people independent of
each other, hazard ratios constant over follow-up, and in the adjusted model each
year of age multiplying the hazard by the same amount. The model also gives
blood pressure one ratio for every age and both sexes, and across ages that does
not hold. Blood pressure and
treatment are as on the day of the examination, and may have changed since.

**The data.** These people are analysed as they are, without the survey's
weights, so the results do not speak for all US adults. The death records are the
public ones, in which a few details are altered to protect people. We count
deaths from every cause. The survey drew areas first and people within them.
Allowing the neighbours to resemble each other gives these intervals:

**For a report**: "Of 9,218 adults aged 40 to 79,
1,712 died during follow-up (median time watched
11.1 years). Mortality was
25.1 per 1,000 person-years with high blood pressure and
10.4 without (crude hazard ratio 2.45, 95%
confidence interval 2.22 to 2.72; adjusted for age and sex 1.40,
1.26 to 1.56)." Add how censoring arose, that the assumption was checked, and
what was found.

When the clock should start is a question of its own:
[When Does the Clock Start?](/lectures/survival-analysis/time-zero/).

{{% lectures/code %}}

``` r
area <- with(cohort, interaction(year, stratum, psu, drop = TRUE))
rows <- function(model) {
  fit <- coxph(model, data = cohort, cluster = area)
  c(ratio = exp(coef(fit))[[1]], exp(confint(fit))[1, ])
}
wide <- rbind(
  crude = rows(Surv(years, died) ~ high),
  adjusted = rows(Surv(years, died) ~ high + age + sex))
round(wide, 2)
```

             ratio 2.5 % 97.5 %
    crude     2.45  2.20   2.74
    adjusted  1.40  1.24   1.59

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The health officer has read to the end. "Eleven years. I have to decide things
this year. Is there a quicker way?"

We did not wait ourselves: the records did it for us. But there is a quicker way,
and it runs backwards:
[Start with the Sick](/lectures/community-epidemiology/case-control/).

{{% lectures/code %}}

``` r
pieces <- survSplit(Surv(years, died) ~ high + age + sex,
  data = cohort, cut = c(3, 6, 9), episode = "piece")
one <- function(k, model, name) {
  fit <- coxph(model, data = pieces[pieces$piece == k, ])
  data.frame(piece = k, model = name,
    hr = exp(coef(fit))[[1]], low = exp(confint(fit))[1, 1],
    up = exp(confint(fit))[1, 2])
}
by_piece <- rbind(
  do.call(rbind, lapply(1:4, one, name = "Nothing else",
    model = Surv(tstart, years, died) ~ high)),
  do.call(rbind, lapply(1:4, one, name = "Same age and sex",
    model = Surv(tstart, years, died) ~ high + age + sex)))
print(by_piece, digits = 3, row.names = FALSE)
```

     piece            model   hr  low   up
         1     Nothing else 2.34 1.86 2.95
         2     Nothing else 2.53 2.03 3.15
         3     Nothing else 2.67 2.21 3.23
         4     Nothing else 2.28 1.89 2.74
         1 Same age and sex 1.41 1.11 1.80
         2 Same age and sex 1.51 1.20 1.90
         3 Same age and sex 1.51 1.24 1.84
         4 Same age and sex 1.23 1.01 1.49

``` r
spans <- c("Years 0 to 3", "3 to 6", "6 to 9", "9 to 15")
by_piece$span <- factor(spans[by_piece$piece],
                        levels = rev(spans))
by_piece$model <- factor(by_piece$model,
  levels = c("Nothing else", "Same age and sex"))
ggplot(by_piece, aes(hr, span, colour = model, shape = model)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_linerange(aes(xmin = low, xmax = up), linewidth = 0.9,
    position = position_dodge(width = 0.55)) +
  geom_point(size = 3,
             position = position_dodge(width = 0.55)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_x_log10(breaks = c(1, 1.5, 2, 3), limits = c(0.95, 3.4)) +
  labs(x = "Hazard ratio", y = NULL, colour = NULL, shape = NULL)
```

``` r
cox.zph(crude)
```

           chisq df   p
    high    0.27  1 0.6
    GLOBAL  0.27  1 0.6

``` r
check <- cox.zph(adj)
check
```

            chisq df      p
    high    0.175  1 0.6756
    age     9.612  1 0.0019
    sex     3.543  1 0.0598
    GLOBAL 15.268  3 0.0016

``` r
# compare only within the same year of age and the same sex
banded <- coxph(Surv(years, died) ~ high + strata(age, sex),
  data = cohort)
exp(coef(banded))
```

    highTRUE 
    1.423281 

{{% lectures/then %}}
Testing proportional hazards, and what one ratio still hides
{{% /lectures/then %}}
{{% lectures/then %}}
For the formal version: the Cox model and how to report it
{{% /lectures/then %}}
{{% /lectures/code %}}

[^1]: Hernán, M. A. (2010). The hazards of hazard ratios. *Epidemiology*,
    21(1), 13-15. <https://doi.org/10.1097/EDE.0b013e3181c1ea43>
