---
title: Before and After the Rule
description: >-
  A city makes its public places smoke-free, and heart attacks go down. They
  might have gone down without it. How to judge a rule that nobody randomised.
date: 2025-05-10T00:00:00.000Z
weight: 190
tags:
  - epidemiology
  - interrupted-time-series
  - r
math: true
aliases:
  - /lectures/comm-epid/evaluation/
  - /lectures/comm-epid/evaluation/slide/
params:
  kind: lecture
---


The health officer has the newspaper open. "The capital made its public places
smoke-free, and heart attacks fell," the officer reads, and looks up. "We
should do the same."

In 2020 the hospitals there counted 3,718 admissions for a
heart attack. In 2021, the first year of the rule, they counted
3,450. Before anybody copies the rule, you want to know
whether it worked, or whether the fall would have happened anyway.

The officer's own district is our
[invented one](/lectures/community-epidemiology/population/) in Indonesia. No coin decides which city gets a law, so the kind of
[trial](/lectures/community-epidemiology/trial/) that can test a nurse's work is
no use here.

A computer program made the capital and its neighbour, two large cities of the
province, and **every number about them is simulated**. We wrote the program, so for once there is a true answer to check against.

{{% lectures/code %}}

``` r
smoke <- read.csv("../../data/smokefree.csv") # simulated
smoke$rate <- smoke$attacks / smoke$people * 100000
smoke$day <- as.Date(paste0(smoke$date, "-01"))
smoke$year <- substr(smoke$date, 1, 4)
smoke$after <- as.integer(smoke$date >= "2021-01")
smoke$covid <- as.integer(smoke$date >= "2020-04" &
                            smoke$date <= "2020-12")
capital <- subset(smoke, city == "capital")
neighbour <- subset(smoke, city == "neighbour")

yearly <- aggregate(cbind(attacks, people) ~ year, capital, sum)
yearly$rate <- yearly$attacks / yearly$people * 100000
yearly
```

      year attacks   people     rate
    1 2018    3376 25807116 13.08166
    2 2019    3700 26084460 14.18469
    3 2020    3718 26361804 14.10374
    4 2021    3450 26639148 12.95086
    5 2022    3754 26916492 13.94684
    6 2023    3629 27193836 13.34494

{{% /lectures/code %}}

## What Piedmont saw

In 2005 Italy banned smoking in public places. Researchers in Piedmont, a region
of about 4 million people, compared admissions for heart attack in February to
June 2005 with the same months of 2004. Among people under 60 there were 922
before and 832 with the ban. Allowing for age and sex, the rate was 11% lower,
with plausible values from 2% to 19% lower (a 95% confidence interval). Among
people of 60 and over they found no effect.[^1]

That is one region, five months and one age group. A later review of 77 studies of
smoking bans, none of them a randomised trial, found consistent evidence that
national bans improve the health of hearts, most clearly through fewer admissions
for heart attack and its close relatives.[^2] Whether one rule in one city
did anything still has to be worked out each time.

## Before and after says almost nothing

The obvious way is to compare the capital with itself, setting the three years before the
rule, which began in January 2021, against the three years after (<a href="#fig-before" class="quarto-xref">Figure 1</a>).

<figure id="fig-before">
<img src="figures/fig-before-1.svg" alt="Monthly admissions per 100,000 people in the capital from 2018 to 2023, between about 11 and 17, with a wave that peaks around the start of each year. A dotted line marks the rule in January 2021. The average before it is 13.8 and the average after it 13.4." loading="lazy">
<figcaption>Figure 1: Simulated data. Heart attack admissions in the capital each month. The two level lines, the average before the rule and the average with it, are nearly the same height.</figcaption>
</figure>

To put a number on the two lines we need a *rate*, which is admissions divided by the
people who could have had one, as in
[Count, Then Divide](/lectures/community-epidemiology/frequency/).

{{% lectures/walkthrough id="1" %}}
Did admissions fall after the rule?
<!--slot-->

1.  For the months before the rule, add up the admissions of the 36 months. Divide by the
    people, counting each resident once for every month.

    10,794 / 78,253,380 × 100,000 = 13.79

2.  Do the same for the 36 months with the rule.

    10,833 / 80,749,476 × 100,000 = 13.42

3.  Divide after by before.

    13.42 / 13.79 = 0.973

{{% lectures/result %}}

Each month 13.4 in place of 13.8
admissions for every 100,000 people: 3% fewer. Plausible values run
from 7% fewer to 2% more.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
level[, c("after", "attacks", "people", "rate")]
```

      after attacks   people     rate
    1     0   10794 78253380 13.79365
    2     1   10833 80749476 13.41557

``` r
level$rate[2] / level$rate[1]
```

    [1] 0.9725898

``` r
simple <- glm(attacks ~ after + offset(log(people)),
              family = quasipoisson, data = capital)
100 * (exp(confint.default(simple)["after", ]) - 1)
```

        2.5 %    97.5 % 
    -7.256500  1.994314 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Before telling the officer that the rule failed, see how far one year moves
against the next. From 2018 to 2019, with no rule at all, the rate rose
8%. In the first year of the rule it fell 8%.
In the second, rule and all, it rose 8%. Pick your two years and you can tell any story.

Three years against three is steadier, but hides something else. Think of a
patient whose weight has crept up for years. A diet starts, and from then on the
average weight is what it was before. The diet may still have done a great deal,
if the weight would otherwise have gone on rising. **So the fair comparison is
with how things were about to be.** And the capital's rate was creeping
up before the rule, from 13.1 in 2018 to
14.1 in 2020.

{{% lectures/code %}}

``` r
library(ggplot2)
level <- aggregate(cbind(attacks, people) ~ after, capital, sum)
level$rate <- level$attacks / level$people * 100000
level$from <- as.Date(c("2018-01-01", "2021-01-01"))
level$to <- as.Date(c("2020-12-01", "2023-12-01"))
ggplot(capital, aes(day, rate)) +
  geom_line(colour = "grey65") +
  geom_point(size = 1.6) +
  geom_segment(data = level, linewidth = 1.3,
               aes(x = from, xend = to, yend = rate)) +
  geom_vline(xintercept = as.Date("2021-01-01"),
             linetype = "dotted", linewidth = 0.8) +
  annotate("text", x = as.Date("2021-02-01"), y = Inf,
           label = "rule", hjust = 0, vjust = 1.4) +
  labs(x = NULL, y = "Per 100,000 a month")
```

{{% lectures/then %}}
Did admissions fall after the rule?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Carry the old line forward

What would have happened without the rule is called the **counterfactual**.
Nobody can ever see it, and the plainest guess is that the capital would have carried on as before.

So we fit a line to the slow rise, carry it on past January 2021, and ask how far
the real months drop below it. This is an **interrupted time series**: one
measure, taken again and again, and broken at a known moment. The shape we expect,
stated in advance, is a step down at once and then the same rise, since
the sudden harm of smoke to the heart is thought to fade quickly.[^3]

With the rise allowed for, the rule is followed by 10% fewer
admissions than expected, with plausible values from 1% to
18% fewer.

Next, the calendar. Admissions here run high around January and low around July.
With whole years on both sides the seasons hardly shift the answer, which stays
at 10%. But the model no longer treats every January as a
surprise, and the interval tightens to between 3% and
17% fewer.

{{% lectures/code %}}

``` r
# per cent fewer, with the ends of its 95% interval
fewer <- function(model, term) {
  row <- summary(model)$coefficients[term, ]
  100 * (1 - exp(row[1] + c(0, 1.96, -1.96) * row[2]))
}
trend <- glm(attacks ~ month + after + offset(log(people)),
             family = quasipoisson, data = capital)
round(fewer(trend, "after"), 1)
```

    [1] 10.0  1.2 18.0

``` r
seasons <- update(trend, . ~ . + cos(2 * pi * month / 12) +
                                 sin(2 * pi * month / 12))
round(fewer(seasons, "after"), 1)
```

    [1] 10.4  2.8 17.3

{{% /lectures/code %}}

## Something else happened in 2020

It was a pandemic. In our two cities, from April to December 2020, people
stayed away from hospitals, and fewer heart attacks were admitted. Those nine months sit at
the very end of "before". They drag the end of the old line down, so the line we
carry forward is too low and the rule looks weaker than it was.

Once the model is told which months those were, the answer is
15% fewer, from 6% to
23%. <a href="#fig-counter" class="quarto-xref">Figure 2</a> shows what it has built.

<figure id="fig-counter">
<img src="figures/fig-counter-1.svg" alt="Monthly admissions per 100,000 people in the capital as dots, with a wavy fitted line. It dips during the shaded pandemic months of 2020. From January 2021 the solid line, with the rule, runs clearly below a dashed line that shows the guess without the rule." loading="lazy">
<figcaption>Figure 2: Simulated data. The capital, with a model that knows the trend, the seasons and the pandemic months (shaded). The dashed line is its guess of what would have come without the rule.</figcaption>
</figure>

Nobody could have missed the pandemic, so we looked for it. A model
sees only what it is told, so settle such events from the calendar and the
news, before you see which choice gives the nicest answer.

{{% lectures/deeper %}}
One city, written as a model
<!--slot-->

An interrupted time series is usually written as a *segmented regression*. For
counts, with \(\mu_t\) the expected admissions in month \(t\) and \(N_t\) the
people,

$$\log \mu_t = \log N_t + \beta_0 + \beta_1 t$$

$$\qquad {} + \beta_2 X_t + \beta_3 (t - t_0) X_t$$

Here \(X_t\) is 0 before the rule and 1 with it, and \(t_0\) is the month the
rule started. \(\beta_1\) is the slope before, \(\beta_2\) the change of level
and \(\beta_3\) the change of slope. To this we added a pair of sine and cosine
terms for the seasons and a mark for the pandemic months. The multiplication by
\(t - t_0\) matters: the tutorial first printed it wrongly and later corrected
it.[^4] With it, \(\beta_2\) is the step at the start of the
rule.

**It assumes** that without the rule the old pattern would have gone on; that
nothing else changed at the same time; that admissions were recorded in the same
way throughout; and that one month's surprise says nothing about the next.
Counts of this kind usually scatter more than the Poisson model allows, so we use
*quasi-Poisson*, which widens the intervals to match. The Poisson model itself is
explained in [Predicting Yes or No](/lectures/biostatistics/glm/).

**Choose the shape first.** Our script made a step and no change of slope. Ask
the data for both anyway, and they oblige:

The step grows to 19% and the slope seems to bend by
0.5% a month. If there were no bend at
all, one this large would still turn up in about
5 studies in 100
(p = 0.048). It is chance, and we know only because we wrote
the truth.

What to do when each month remembers the last is in
[The Seat Belt Law](/lectures/time-series/intervention/).

{{% lectures/code %}}

``` r
slopes <- update(pandemic, . ~ . + I((month - 37) * after))
round(fewer(slopes, "after"), 1)
```

    [1] 19.0  9.6 27.4

``` r
step <- "I((month - 37) * after)"
100 * (exp(coef(slopes)[step]) - 1)
```

    I((month - 37) * after) 
                 -0.4826858 

``` r
summary(slopes)$coefficients[step, "Pr(>|t|)"]
```

    [1] 0.0477093

{{% /lectures/code %}}
{{% /lectures/deeper %}}

One worry remains, and no model of the capital alone removes it. A new test at
the hospitals, or anything else that began around January 2021, would be counted
as the rule.

{{% lectures/code %}}

``` r
pandemic <- update(seasons, . ~ . + covid)
round(fewer(pandemic, "after"), 1)
```

    [1] 14.8  5.7 22.9

``` r
100 * (1 - exp(coef(pandemic)["covid"]))
```

       covid 
    5.980509 

``` r
capital$with <- fitted(pandemic) / capital$people * 100000
no_rule <- transform(capital, after = 0)
capital$without <- predict(pandemic, no_rule, type = "response") /
  capital$people * 100000
ggplot(capital, aes(day)) +
  annotate("rect", xmin = as.Date("2020-04-01"),
           xmax = as.Date("2020-12-31"), ymin = -Inf, ymax = Inf,
           fill = "grey80", alpha = 0.5) +
  geom_point(aes(y = rate), colour = "grey55", size = 1.4) +
  geom_line(aes(y = without, linetype = "without the rule"),
            data = subset(capital, after == 1),
            colour = "#8a4b00", linewidth = 0.9) +
  geom_line(aes(y = with, linetype = "model"),
            colour = "#0f7981", linewidth = 0.9) +
  scale_linetype_manual(
    NULL, breaks = c("model", "without the rule"),
    values = c("solid", "42")) +
  labs(x = NULL, y = "Per 100,000 a month")
```

{{% lectures/then %}}
One city, written as a model
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ask the city next door

The neighbour made no rule. But it has the same seasons, lived through the same
pandemic and, in our script, had the same slow rise. Whatever struck both cities
shows there. So we measure the capital's change against the neighbour's. This is
a **controlled interrupted time series**.[^5]

{{% lectures/walkthrough id="2" %}}
What did the rule do, with the neighbour as a yardstick?
<!--slot-->

1.  The capital, after against before.

    13.42 / 13.79, a factor of 0.973

2.  The neighbour, over the same months.

    14.14 / 12.45, a factor of 1.136

3.  Divide the capital's factor by the neighbour's.

    0.973 / 1.136 = 0.856

{{% lectures/result %}}

Compared with what the neighbour did, the capital had
14% fewer admissions.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{effect} = \frac{a_1 / a_0}{b_1 / b_0}$$

\(a\) is the capital's rate and \(b\) the neighbour's, with 0 before the rule and
1 with it. An effect of 1 means none; below 1 means fewer admissions.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
both <- aggregate(cbind(attacks, people) ~ after + city,
                  data = smoke, FUN = sum)
both$rate <- both$attacks / both$people * 100000
both
```

      after      city attacks   people     rate
    1     0   capital   10794 78253380 13.79365
    2     1   capital   10833 80749476 13.41557
    3     0 neighbour    8013 64357920 12.45068
    4     1 neighbour    9393 66410784 14.14379

``` r
change <- both$rate[c(2, 4)] / both$rate[c(1, 3)]
change            # capital, neighbour
```

    [1] 0.9725898 1.1359849

``` r
change[1] / change[2]
```

    [1] 0.8561644

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The neighbour, with no rule, went *up*. A capital that barely moved was therefore
doing well. For the plausible range, a model compares the two cities month by
month.

{{% lectures/keynumber %}}
14%
<!--slot-->

fewer admissions for heart attack than expected, with the neighbour as
yardstick. Plausible values run from 10% to
19% fewer.

{{% /lectures/keynumber %}}

Our script, we can now reveal, took **12%** off the capital at
once, and our interval holds it. The interval takes for granted that a surprising
month says nothing about the next one. We checked, and here that holds closely
enough.

{{% lectures/deeper %}}
Do neighbouring months travel together?
<!--slot-->

Months that follow each other are often alike: a bad one tends to be followed by
another. This is [**autocorrelation**](/lectures/statistics/time/). A model that ignores it usually claims more
certainty than it has.

Take the capital's rate divided by the neighbour's, on the log scale, and remove
its average before and after. Then correlate each month with the one 1, 2, ...
months earlier. With 72 months and no autocorrelation, about 95 in 100 such
values fall within <span class="lc-nowrap">\(\pm 2/\sqrt{72}\).</span>

The largest of the twelve is 0.15, inside
0.24. As a second guard we can compute an interval that
allows for some autocorrelation, after Newey and West, here over three months, in
base R:

It runs from 9% to 19% fewer, much as before. Where
the months do hang together, report an interval of this kind or a model for the
errors.

{{% lectures/code %}}

``` r
gap <- log(capital$rate / neighbour$rate)
line <- glm(gap ~ capital$after)
left <- residuals(line, "response")
round(acf(left, plot = FALSE, lag.max = 12)$acf[-1], 2)
```

     [1]  0.13 -0.03  0.10  0.06 -0.09 -0.06  0.00  0.03 -0.11  0.02 -0.15 -0.10

``` r
round(2 / sqrt(72), 2)
```

    [1] 0.24

``` r
X <- model.matrix(line)
u <- X * left                  # each month's pull on the fit
middle <- crossprod(u)
for (l in 1:3) {
  near <- crossprod(u[-(1:l), ], u[1:(72 - l), ])
  middle <- middle + (1 - l / 4) * (near + t(near))
}
bread <- solve(crossprod(X))
se <- sqrt(diag(bread %*% middle %*% bread))[2]
100 * (1 - exp(coef(line)[2] + c(0, 1.96, -1.96) * se))
```

    [1] 14.269958  8.839179 19.377206

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The officer asks for a number of admissions.

{{% lectures/walkthrough id="3" %}}
How many admissions did the rule keep away?
<!--slot-->

1.  With the rule, the capital had 10,833 admissions in three years. Going
    by the neighbour, that is what was left after 14% came off.

2.  So without the rule we would have expected this many.

    10,833 / 0.856, about 12,650

3.  Take away what did happen.

    12,650 − 10,833, about 1,800

{{% lectures/result %}}

About 1,800 admissions fewer over three years, plausibly from
1,100 to 2,500.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

These are counts of admissions, which differ from lives saved and from numbers
of people. One person can be admitted twice, and some heart attacks never reach
a hospital.

{{% lectures/code %}}

``` r
compare <- glm(attacks ~ city + factor(month) + rule +
                 offset(log(people)),
               family = quasipoisson, data = smoke)
round(fewer(compare, "rule"), 1)
```

    [1] 14.4  9.6 18.9

{{% lectures/then %}}
Do neighbouring months travel together?
{{% /lectures/then %}}

``` r
had <- sum(capital$attacks[capital$after == 1])
expected <- had / (1 - fewer(compare, "rule") / 100)
round(expected - had)
```

    [1] 1820 1148 2529

{{% /lectures/code %}}

## Was the yardstick any good?

The comparison rests on one belief, that without the rule the capital would have kept
its old distance from the neighbour. We can look at how the two behaved
before.

<figure id="fig-ratio">
<img src="figures/fig-ratio-1.svg" alt="Dots for 72 months, scattered between about 0.75 and 1.3. Before 2021 their average is 1.11 and they drift upwards, shown by a dashed line. With the rule the average drops to 0.95." loading="lazy">
<figcaption>Figure 3: Simulated data. The capital’s rate divided by the neighbour’s, month by month. Level lines are the averages before and with the rule; the dashed line shows that the capital was already gaining on its neighbour.</figcaption>
</figure>

They did not quite keep step. Already before the rule, the capital was gaining on
its neighbour, by about 7% a year.

If the two cities truly moved together, a drift this steep, up or down, would
turn up in about 4 studies in 1,000
(p = 0.004). Here we know it was a rare piece of luck, because the
script gave both cities the same rise. With real data you would not know, and you
would have to say so.

Take the drift at face value, let each city keep its own slope, and the answer
becomes 23% fewer (14% to
30%). That interval misses the truth. <a href="#fig-answers" class="quarto-xref">Figure 4</a> lines up
every answer we have had.

<figure id="fig-answers">
<img src="figures/fig-answers-1.svg" alt="Six estimates of the fall in admissions. Before against after gives 3%, adding the trend 10%, adding the seasons 10%, adding the pandemic 15%, using the neighbour 14%, and giving each city its own trend 23%. The dashed line at 12% lies inside the intervals of all but the first and the last." loading="lazy">
<figcaption>Figure 4: Simulated data. Six answers from the same file, each with its 95% interval. The dashed line is the 12% written into the script.</figcaption>
</figure>

The first answer hardly sees the rule. The later ones agree that there were fewer
admissions, and disagree about how many. A comparison city helps only if you have
good reason to trust it, and choose it before you see the result. A neighbour
whose cafés fill up with the capital's smokers would not do.

{{% lectures/deeper %}}
The comparison, its assumptions and a sentence for a paper
<!--slot-->

The model behind the key number gives every month its own level, shared by both
cities, so that trend, seasons and pandemic need no formula. With \(C_c\) marking
the capital and \(R_{ct}\) marking the capital under the rule,

$$\log \mu_{ct} = \log N_{ct} + \alpha_t$$

$$\qquad {} + \gamma C_c + \delta R_{ct}$$

and \(e^{\delta}\) is the ratio of ratios of the walkthrough. It assumes that,
without the rule, the two rates would have kept the same ratio. That is the
*parallel trends* assumption, on the multiplying scale. It also assumes that
nothing else struck one city alone at that moment, that the rule did not reach the
neighbour, that both recorded admissions the same way throughout, and that months
are independent once the model has had its say.

Another way models each city on its own and divides. Run alone on the neighbour,
where there is no rule, our one-city model finds a change too:

It reports 8% *more* admissions from January 2021, with an
interval from 19% more to 2% fewer. Nothing
was done there, so this is noise, and it shows how far one series can wander.
Dividing the capital's factor by this one gives 21%
fewer. All of these can be defended. State in advance which one is the main
analysis, and show the others.

**For a paper:** "In a controlled interrupted time series of monthly admissions
for heart attack per resident (January 2018 to December 2023, rule from January
2021; quasi-Poisson model with a term for each month, the city and the rule;
change of level set in advance), the rule was followed by
14% fewer admissions (95% CI 10% to
19%). The capital had gained on the comparison city before the
rule; allowing each city its own trend gave 23% (95% CI
14% to 30%)."

{{% lectures/code %}}

``` r
fake <- update(pandemic, data = neighbour)
round(fewer(fake, "after"), 1)
```

    [1]  -7.7 -18.8   2.5

``` r
apart <- (1 - fewer(pandemic, "after")[1] / 100) /
  (1 - fewer(fake, "after")[1] / 100)
100 * (1 - apart)
```

    [1] 20.82189

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ratios <- data.frame(day = capital$day, after = capital$after,
                     value = capital$rate / neighbour$rate)
level$value <- level$rate / both$rate[3:4]
ggplot(ratios, aes(day, value)) +
  geom_point(size = 1.6) +
  geom_segment(data = level, linewidth = 1.3,
               aes(x = from, xend = to, yend = value)) +
  geom_smooth(data = subset(ratios, after == 0), method = "lm",
              formula = y ~ x, se = FALSE, colour = "#8a4b00",
              linetype = "42", linewidth = 0.9) +
  geom_vline(xintercept = as.Date("2021-01-01"),
             linetype = "dotted", linewidth = 0.8) +
  labs(x = NULL, y = "Capital / neighbour")
```

``` r
before <- data.frame(gap = log(capital$rate / neighbour$rate),
                     month = capital$month)[capital$after == 0, ]
early <- lm(gap ~ month, data = before)
summary(early)$coefficients
```

                   Estimate  Std. Error    t value    Pr(>|t|)
    (Intercept) 0.002524467 0.036660473 0.06886074 0.945503865
    month       0.005346925 0.001727871 3.09451583 0.003928869

``` r
own <- update(compare, . ~ . + city:month)
round(fewer(own, "rule"), 1)
```

    [1] 22.5 13.7 30.4

``` r
steps <- c("Before, after", "+ trend", "+ seasons",
           "+ pandemic", "Neighbour", "Own trends")
answers <- rbind(
  fewer(simple, "after"), fewer(trend, "after"),
  fewer(seasons, "after"), fewer(pandemic, "after"),
  fewer(compare, "rule"), fewer(own, "rule"))
answers <- data.frame(step = factor(steps, rev(steps)),
                      est = answers[, 1], low = answers[, 2],
                      high = answers[, 3])
ggplot(answers, aes(est, step)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_vline(xintercept = 12, linetype = "42") +
  geom_segment(aes(x = low, xend = high, yend = step),
               linewidth = 0.9, colour = "#0f7981") +
  geom_point(size = 3) +
  labs(x = "Fewer admissions (%)", y = NULL)
```

{{% lectures/then %}}
The comparison, its assumptions and a sentence for a paper
{{% /lectures/then %}}
{{% /lectures/code %}}

## When a rule follows a bad year

A town has a terrible year for heart attacks, the council acts, and next year
there are fewer. Try it where we know that nothing happens. We made 1,000
simulated towns, each with the same true average of 60 heart attacks a year, and
took the 100 whose first year was worst.

Those 100 averaged 74 in the first year and 60 in the
second. That is 19% fewer, and nobody lifted a finger.
Their first year was unlucky, and the
next was ordinary. This is
[**regression to the mean**](/lectures/statistics/error/). A long series before the rule helps, because there a
freak year looks like one.

{{% lectures/code %}}

``` r
set.seed(19)
first <- rpois(1000, 60)
second <- rpois(1000, 60)
worst <- order(first, decreasing = TRUE)[1:100]
c(first = mean(first[worst]), second = mean(second[worst]))
```

     first second 
     73.88  59.59 

{{% /lectures/code %}}

## The number cannot say why

Suppose the officer is convinced, and asks how the rule did it. A **logic
model** writes down, link by link, how a rule is meant to work, so that each link
can be checked. The early links are its **process**, the last its **outcome**.

{{% lectures/table %}}
<div class="table-scroll">

| Link | How to check it | Have it? |
|:--------------------------------------|:------------------------|:-------|
| The rule is announced and enforced | Signs, inspections, fines | no |
| Public places are free of smoke | Visits, air measurements | no |
| Others breathe less smoke; some smokers cut down | Tests and surveys of residents | no |
| Fewer heart attacks | Hospital admissions | yes |

</div>
<!--slot-->
A logic model of the smoke-free rule. Our simulated file holds only the last link.
{{% /lectures/table %}}

Had we seen no fall, we could not tell a rule that does not work from a rule that
nobody kept. Seeing one, we still cannot say whether it was others breathing
cleaner air or smokers giving up. The Piedmont authors estimated that less smoking
could account for a fall of only 0.7%, out of the 11% they saw, so that most of it
might come from less of other people's smoke. Decide what to measure at each link
*before* the rule starts, because nobody can measure last year's air
afterwards.

## What the newspaper left out

The newspaper said only that heart attacks fell. In these simulated cities the
rule was followed by about 14% fewer admissions for heart attack
than the neighbour leads us to expect, plausibly 10% to
19%, and by more if the capital's earlier climb was real. It was
not a trial. Something else that struck only the capital, at that same moment,
would look exactly like the rule.

{{% lectures/takeaway %}}

Compared with its neighbour, the capital had about 14% fewer
admissions for heart attack with the rule, about 1,800 in three
years.

{{% /lectures/takeaway %}}

The officer can say this at the meeting with its condition attached. The figure
rests on a guess about what the capital's admissions would have done without the
rule, and nobody will ever see that.

[^1]: Barone-Adesi F, Vizzini L, Merletti F, Richiardi L (2006).
    Short-term effects of Italian smoking regulation on rates of hospital
    admission for acute myocardial infarction. *European Heart Journal*, 27(20),
    2468-2472. <https://doi.org/10.1093/eurheartj/ehl201>.

[^2]: Frazer K, Callinan JE, McHugh J and others (2016). Legislative
    smoking bans for reducing harms from secondhand smoke exposure, smoking
    prevalence and tobacco consumption. *Cochrane Database of Systematic
    Reviews*, 2, CD005992. <https://doi.org/10.1002/14651858.CD005992.pub3>.

[^3]: Lopez Bernal J, Cummins S, Gasparrini A (2017). Interrupted time
    series regression for the evaluation of public health interventions: a
    tutorial. *International Journal of Epidemiology*, 46(1), 348-355.
    <https://doi.org/10.1093/ije/dyw098>. Read it with its correction.

[^4]: Bernal JL, Cummins S, Gasparrini A (2020). Corrigendum to:
    Interrupted time series regression for the evaluation of public health
    interventions: a tutorial. *International Journal of Epidemiology*, 50(3),
    1045. <https://doi.org/10.1093/ije/dyaa118>.

[^5]: Lopez Bernal J, Cummins S, Gasparrini A (2018). The use of controls
    in interrupted time series studies of public health interventions.
    *International Journal of Epidemiology*, 47(6), 2082-2093.
    <https://doi.org/10.1093/ije/dyy135>.
