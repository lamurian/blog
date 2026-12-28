---
title: The Monday Report
description: >-
  Eight health centres send a number every Monday. Some are late and some are
  silent. How to tell a bad week from an outbreak, and a quiet week from a
  missing report.
date: 2025-03-08T00:00:00.000Z
weight: 100
tags:
  - epidemiology
  - surveillance
  - r
math: true
aliases:
  - /lectures/comm-epid/surveillance/
  - /lectures/comm-epid/surveillance/slide/
params:
  kind: lecture
---


The health officer lays eight numbers on your desk, one for each health centre.
They are the patients with watery diarrhoea who came in during the week of
13 March 2023, from centre 1 to centre 8,
**2, 18, blank, 3, 15, 0, 16, 14**. "Suppose it is that Monday again," says the
officer. "Is any of these an alarm? What would you have told me?"

You are on loan to the health office from the heart clinic, to look after the
numbers of [our district](/lectures/community-epidemiology/population/) in
Indonesia. Its reports, and the patients behind them, were made up by computer.
Each of its 8 health centres is a *puskesmas*, the public health centre that
serves a subdistrict.

"Centre 2," says the doctor, over from the clinic.
"18 is the biggest."

"Biggest compared with what?" says the officer.

{{% lectures/code %}}

``` r
reports <- read.csv("../../data/reports.csv") # simulated
counts <- matrix(reports$cases, nrow = 156)   # weeks by centres
monday <- as.Date("2022-01-03") + 7 * (0:155)
scene <- 63                             # week of 13 March 2023
counts[scene, ]
```

    [1]  2 18 NA  3 15  0 16 14

{{% /lectures/code %}}

## Eight numbers, and who is behind them

**Surveillance** is counting the same thing, in the same way, week after week,
to see a change in time to act. Every centre must use the same
[definition of a case](/lectures/community-epidemiology/frequency/), or the numbers cannot be
compared.

Our centres report the patients who walk in. This is **passive surveillance**,
in which the office waits for what arrives. It is cheap, and it misses
[the people who never came](/lectures/community-epidemiology/population/). In **active
surveillance** somebody goes and asks, say by phoning round or reading through
the registers. **Sentinel surveillance** picks a few sites to report with more
care. In **community-based surveillance** the village health volunteers, the
**kader**, and their neighbours report what they see.

<figure id="fig-centres">
<img src="figures/fig-centres-1.svg" alt="Eight narrow bar charts, one for each health centre, of simulated weekly patients with watery diarrhoea over three years. Most bars are between zero and ten, with single tall weeks here and there and a few short runs of tall weeks. Orange ticks mark missing reports, a few at seven centres and very many at centre 7." loading="lazy">
<figcaption>Figure 1: Simulated weekly patients at eight health centres, 2022 to 2024. Orange ticks mark missing reports.</figcaption>
</figure>

In <a href="#fig-centres" class="quarto-xref">Figure 1</a> a usual week brings about
4 patients to a centre. Numbers so small jump
about with nothing going on, swell a little in the rains, and have holes.

{{% lectures/code %}}

``` r
library(ggplot2)
reports$week_of <- as.Date(reports$monday)
reports$name <- paste("Health centre", reports$centre)
blank <- reports[reports$sent == 0, ]
ggplot(reports, aes(week_of, cases)) +
  geom_col(width = 7, colour = NA, na.rm = TRUE) +
  geom_point(data = blank, aes(y = -3), shape = "|",
             size = 2.5, colour = "#8a4b00") +
  facet_wrap(~name, ncol = 1) +
  scale_y_continuous(breaks = c(0, 20)) +
  labs(x = NULL, y = "Patients in the week")
```

{{% /lectures/code %}}

## The weeks with no report

A hole in the chart tells us nothing about that week, so we judge the reporting
before we read a single count. The share of expected reports that
arrived is its **completeness**, and the share that arrived on time measures its
**timeliness**.

{{% lectures/walkthrough id="1" %}}
How much of centre 7 do we actually see?
<!--slot-->

1.  Count the reports expected, one a week for three years.

    156 expected

2.  Divide those that arrived by those expected.

    114 / 156 =
    73 in 100

3.  Divide those that arrived on time by the same number.

    51 / 156 =
    33 in 100

{{% lectures/result %}}

About 73 in 100 of centre 7's reports arrived,
and only 33 in 100 on time.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
expected <- 156                          # weeks, one report each
arrived <- colSums(!is.na(counts))
in_time <- with(reports, tapply(on_time %in% 1, centre, sum))
round(100 * cbind(arrived, in_time) / expected)
```

      arrived in_time
    1      96      80
    2      98      82
    3      94      80
    4      93      83
    5      97      85
    6      95      83
    7      73      33
    8      96      87

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The other seven sent between 93 and
98 in 100. A centre that is often silent
may need help.

The quick repair is to type 0 into every hole. Centre 7's average then drops
from 4.0 patients a week to
3.0, and its next
ordinary week looks high. In a made-up district we can peek. In its silent
weeks centre 7 saw 4.0 patients on
average, as many as usual, because the simulation made silence a matter of
chance. Real silence may come just when a centre is swamped, so a missing report
cannot be read as a quiet week.

{{% lectures/code %}}

``` r
mean(counts[, 7], na.rm = TRUE)                  # blanks left out
```

    [1] 4.04386

``` r
mean(ifelse(is.na(counts[, 7]), 0, counts[, 7])) # blanks as zero
```

    [1] 2.955128

``` r
patients <- read.csv("../../data/cases.csv")     # simulated
since <- as.integer(as.Date(patients$visit) - monday[1])
patients$week <- since %/% 7 + 1
really <- table(factor(patients$week, 1:156), patients$centre)
mean(really[is.na(counts[, 7]), 7])               # silent weeks
```

    [1] 3.952381

{{% /lectures/code %}}

## Compared with what?

A number is high only against what is **usual** there at that time. The rains
raise the usual level, so our yardstick is each centre's own recent past, the
eight weeks that end two weeks before the week we judge. The last two are left
out, or an outbreak that had just begun would hide inside its own yardstick.
Blank weeks are left out too, since counting them as zero would pull the average
down. These weeks are the **baseline**.

Counts scatter around their average even when nothing is going on. The
[standard deviation](/lectures/biostatistics/intro/), a typical distance from
the average, says by how much, and we call it the spread. The **two-spreads
rule** rings when a week is more than two spreads above the average.

{{% lectures/walkthrough id="2" %}}
Is 22 patients at centre 5 an alarm?
<!--slot-->

1.  Write down the baseline for the week of 27 February 2023.

    1, 9, 4, blank, 2, 3, 4, 7

2.  Average the 7 weeks that have a report. The spread of the
    same weeks is 2.8.

    average = 4.3

3.  Add two spreads to the average to get the limit.

    4.3 + 2 × 2.8 =
    9.9

4.  Compare the week with the limit.

    22 is above 9.9

{{% lectures/result %}}

Yes. The two-spreads rule rings for centre 5.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
past <- counts[51:58, 5]  # 8 weeks, ending two weeks before
past
```

    [1]  1  9  4 NA  2  3  4  7

``` r
usually <- mean(past, na.rm = TRUE)
spread <- sd(past, na.rm = TRUE)
c(average = usually, spread = spread,
  limit = usually + 2 * spread)
```

     average   spread    limit 
    4.285714 2.811541 9.908796 

``` r
counts[61, 5]             # the week of 27 February 2023
```

    [1] 22

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The week before, centre 5 had reported 13 and the rule stayed
quiet, because the limit was then exactly
13, stretched by one old week of
12.

The second rule, the **chance limit**, asks how high luck alone would take the
count. If patients arrive one by one, independently, at a steady average rate,
their weekly counts follow the
[Poisson distribution](/lectures/biostatistics/glm/). The limit is a count that
such luck passes in at most 1 week in 100.

The third rule does not judge each week alone. It keeps a score.

{{% lectures/walkthrough id="3" %}}
Can two weeks ring together when neither rings alone?
<!--slot-->

Each week, count the spreads above the average, take away 1 so that small
excesses fade, and add the rest to the score. It never falls below 0, and it
rings above 2.

1.  After the week of 11 December 2023, centre 7's score stands here.

    score = 1.45

2.  The next week has 6 patients, 0.87 spreads
    above its average of 5.0.

    1.45 + 0.87 − 1 =
    1.32

3.  The week after has 8, 1.85 spreads above its
    average of 4.2.

    1.32 + 1.85 − 1 =
    2.17

{{% lectures/result %}}

Yes. The score passes 2, although neither week passed the two-spreads limit
(7.3, then
8.3).

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

This **running total**, or cumulative sum, is made for a rise that is small but
lasts. Here nothing had been planted, so the alarm was false.

{{% lectures/deeper %}}
The three rules written out, and how to report an alarm
<!--slot-->

For week <span class="lc-nowrap">\(t\),</span> take the weeks \(t-10\) to \(t-3\) that have a report. Let
\(n\) be their number, \(\bar{y}\) their average and \(s\) their standard
deviation:

$$s^2 = \frac{1}{n-1} \sum (y_i - \bar{y})^2$$

The **two-spreads rule** rings when the count \(y_t\) is large:

$$y_t > \bar{y} + 2 s$$

It borrows from the bell curve: it takes the counts to scatter evenly on both
sides, and \(\bar{y}\) and \(s\) to be well known. The **chance limit** takes
\(y_t\) to be Poisson with mean <span class="lc-nowrap">\(\bar{y}\),</span> and rings when <span class="lc-nowrap">\(y_t > q\),</span> where
\(q\) is the smallest number with

$$P(Y \le q) \ge 0.99$$

It assumes that the variance equals the mean, and that \(\bar{y}\) is exact. The
**running total** starts at \(C_0 = 0\) and adds up:

$$z_t = \frac{y_t - \bar{y}}{s}$$

$$C_t = \max(0,\; C_{t-1} + z_t - k)$$

It rings when \(C_t > h\) and starts again from 0. Here \(k = 1\) and
<span class="lc-nowrap">\(h = 2\).</span> A week without a report leaves \(C\) where it was.

All three take it that the case definition and the habit of reporting stay as
they were, and that the baseline is free of outbreaks. None is an official rule
of any country.

A report should name the rule, the baseline and the missing weeks: "In the week
of 27 February 2023, centre 5 reported 22 patients with watery
diarrhoea, above the limit of 9.9 (average of
7 reported weeks plus two standard deviations; one week
missing). Not yet verified."

{{% /lectures/deeper %}}

On the officer's Monday the two-spreads rule rings at centres
5 and 7. The chance limit
rings at centres 2, 5, 7. The
running total rings at centre 7 only, since it had
already rung for centre 5 and started again.

{{% lectures/takeaway %}}

The simulation, which planted the outbreaks, tells us what no rule could. In the
week of 13 March 2023 an outbreak was running at centre 5, which
reported 15 patients, and nowhere else. The
18 at centre 2, the biggest number of the morning, was luck.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
usual <- function(y) {   # y: weeks in rows, centres in columns
  average <- spread <- matrix(NA, nrow(y), ncol(y))
  for (t in 11:nrow(y)) {
    past <- y[(t - 10):(t - 3), , drop = FALSE]
    n <- colSums(!is.na(past))
    average[t, ] <- colSums(past, na.rm = TRUE) / n
    gap <- past - rep(average[t, ], each = 8)
    spread[t, ] <- sqrt(colSums(gap^2, na.rm = TRUE) / (n - 1))
  }
  list(average = average, spread = spread)
}
u <- usual(counts)
```

{{% lectures/then %}}
Is 22 patients at centre 5 an alarm?
{{% /lectures/then %}}

``` r
running <- function(y, u, h) {
  alarm <- matrix(NA, nrow(y), ncol(y))
  total <- numeric(ncol(y))
  for (t in 11:nrow(y)) {
    z <- (y[t, ] - u$average[t, ]) / u$spread[t, ]
    total <- ifelse(is.na(z), total, pmax(0, total + z - 1))
    alarm[t, ] <- ifelse(is.na(z), NA, total > h)
    total[alarm[t, ] %in% TRUE] <- 0    # ring, then start again
  }
  alarm
}
z <- (counts[, 7] - u$average[, 7]) / u$spread[, 7]
path <- numeric(156)
total <- 0
for (t in 11:104) {
  if (!is.na(z[t])) total <- max(0, total + z[t] - 1)
  path[t] <- total
  if (total > 2) total <- 0
}
round(cbind(count = counts[102:104, 7], z = z[102:104],
            total = path[102:104]), 2)
```

         count    z total
    [1,]     8 2.45  1.45
    [2,]     6 0.87  1.32
    [3,]     8 1.85  2.17

``` r
alarms <- list(
  "Two spreads" = counts > u$average + 2 * u$spread,
  "Chance limit" = counts > qpois(0.99, u$average),
  "Running total" = running(counts, u, h = 2))
lapply(alarms, function(a) which(a[scene, ]))
```

    $`Two spreads`
    [1] 5 7

    $`Chance limit`
    [1] 2 5 7

    $`Running total`
    [1] 7

{{% /lectures/code %}}

## Every rule raises false alarms

The simulation planted two outbreaks in the three years: at centre 5 for five
weeks from 20 February 2023, and at centre 2 for four weeks from
22 April 2024. So each rule can be marked. The simulation also made every
report arrive during them, which flatters all three.

{{% lectures/table %}}
<div class="table-scroll">

| Rule          | Outbreaks noticed | Weeks late | False alarms |
|:--------------|------------------:|-----------:|-------------:|
| Two spreads   |            2 of 2 |    1 and 1 |          106 |
| Chance limit  |            2 of 2 |    0 and 1 |           76 |
| Running total |            2 of 2 |    1 and 3 |           65 |

</div>
<!--slot-->
All rules notice both planted outbreaks, and all ring often for nothing. Weeks late: from an outbreak's first week to the first alarm, for each outbreak. Simulated data.
{{% /lectures/table %}}
<figure id="fig-alarms">
<img src="figures/fig-alarms-1.svg" alt="Two panels of simulated weekly counts, for centre 5 in 2023 and centre 2 in 2024, each with a shaded band over the planted outbreak. Under the bars, three rows of dots show the weeks in which the two-spreads rule, the chance limit and the running total rang. All three have dots inside the shaded bands, and each also has some outside them." loading="lazy">
<figcaption>Figure 2: Simulated weekly patients. Each rule rings in the planted outbreaks (shaded) and also outside them.</figcaption>
</figure>

As <a href="#fig-alarms" class="quarto-xref">Figure 2</a> shows, the trouble is the **false alarms**: weeks in which a rule
rang and nothing had been planted.

{{% lectures/keynumber %}}
5 of 111
<!--slot-->

alarms of the two-spreads rule were in a week with a planted outbreak. All the
others were false.

{{% /lectures/keynumber %}}

For one district that is about 38 false
alarms a year. The share of alarms that are real is their
[predictive value](/lectures/community-epidemiology/screening/), and it is low because what
we look for is rare while we look often: eight centres times 52 weeks.

Three spreads in place of two cuts the false alarms from
106 to 55, and notices the second outbreak
2 weeks later. Every limit trades missed
outbreaks for false alarms, and no calculation says where to put it. On the same
dengue reports from Brazil, different definitions of an outbreak disagreed about
how many there were and when they began.[^1]

{{% lectures/code %}}

``` r
truth <- matrix(FALSE, 156, 8)
truth[60:64, 5] <- TRUE      # planted: see district.R
truth[121:124, 2] <- TRUE
score <- function(a) c(
  noticed = any(a[60:64, 5], na.rm = TRUE) +
    any(a[121:124, 2], na.rm = TRUE),
  late_1 = which(a[60:64, 5])[1] - 1,
  late_2 = which(a[121:124, 2])[1] - 1,
  false = sum(a & !truth, na.rm = TRUE),
  real = sum(a & truth, na.rm = TRUE))
marks <- t(sapply(alarms, score))
marks
```

                  noticed late_1 late_2 false real
    Two spreads         2      1      1   106    5
    Chance limit        2      0      1    76    6
    Running total       2      1      3    65    3

``` r
strict <- score(counts > u$average + 3 * u$spread)
strict
```

    noticed  late_1  late_2   false    real 
          2       1       3      55       3 

``` r
spots <- list(
  list(centre = 5, weeks = 48:74, name = "Health centre 5, 2023"),
  list(centre = 2, weeks = 109:135,
       name = "Health centre 2, 2024"))
bars <- do.call(rbind, lapply(spots, function(s) data.frame(
  name = s$name, week_of = monday[s$weeks],
  cases = counts[s$weeks, s$centre])))
rang <- do.call(rbind, lapply(spots, function(s)
  do.call(rbind, lapply(1:3, function(r) {
    w <- s$weeks[which(alarms[[r]][s$weeks, s$centre])]
    data.frame(name = s$name, week_of = monday[w],
               y = c(-5, -11, -17)[r])
  }))))
planted <- data.frame(name = c(spots[[1]]$name, spots[[2]]$name),
                      from = monday[c(60, 121)] - 3.5,
                      to = monday[c(64, 124)] + 3.5)
ggplot(bars) +
  geom_rect(data = planted, aes(xmin = from, xmax = to),
            ymin = -Inf, ymax = Inf, fill = "#8a4b00",
            alpha = 0.15) +
  geom_col(aes(week_of, cases), width = 5, colour = NA,
           na.rm = TRUE) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_point(data = rang, aes(week_of, y), size = 2,
             colour = "#161c26") +
  facet_wrap(~factor(name, unique(name)), ncol = 1,
             scales = "free_x") +
  scale_y_continuous(
    breaks = c(-17, -11, -5, 0, 10, 20),
    labels = c("Running", "Chance", "2 spreads",
               "0", "10", "20")) +
  scale_x_date(date_labels = "%b", date_breaks = "1 month") +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## What an alarm cannot see

Two outbreaks are too few to say which rule is best. But an invented district
can be run again, thousands of times. We add a few extra patients a week for
four weeks and see whether each rule rings. To be fair, we first tune all three
to ring falsely about once a year at each centre.

<figure id="fig-see">
<img src="figures/fig-see-1.svg" alt="Three rising lines, one for each rule, of the chance of ringing against extra patients a week from 0 to 16. All start below 10 in 100. At 4 extra patients they are between 30 and 45 in 100. At 16 all are above 90. The two-spreads line lies below the other two." loading="lazy">
<figcaption>Figure 3: Small outbreaks mostly pass unseen. Chance that a rule rings within four weeks, in simulated districts, with all rules tuned to the same rate of false alarms.</figcaption>
</figure>

To ring so seldom, the two-spreads rule needs 4.1 spreads, not
two. Even with no extra patients a rule rings now and then, which is where the
lines start. Now take an outbreak that adds 4 patients a week, which roughly doubles a
usual week. In <a href="#fig-see" class="quarto-xref">Figure 3</a> its chance of being noticed within four weeks is
30 in 100 by two spreads,
39 by the chance limit and
40 by the running total. At 12 extra a week even the
weakest reaches 82. At equal cost, two spreads
sees least here.

So a quiet rule does not mean a quiet district. The outbreak at centre 2 began
with a week of 5 patients, like any other week. A nurse who
sees three neighbours in one morning, or a kader who hears of a sick household,
may know sooner than any limit.

{{% lectures/deeper %}}
Two spreads is not one week in forty
<!--slot-->

On a bell curve, a value lies more than two standard deviations above the mean
about 1 time in 44. In the simulated runs without any outbreak the two-spreads
rule rang in 9.2 of 100 reported weeks, the
chance limit, meant for at most 1, in 5.3, and
the running total in 5.4.

The reasons are assumptions that fail. Eight weeks give a shaky average and a
shakier spread. Counts of a few patients are lopsided: they cannot go below 0
but can go far above the average. They also vary more than Poisson counts, which
is called [**overdispersion**](/lectures/statistics/counts/): the recipe uses a **negative binomial**
distribution, which allows for it. And the season moves on while the baseline
lags behind.

For Poisson counts with a steady average, the variance divided by the mean is
about 1. Outside the planted weeks it runs from 1.6 to
3.6 at our centres, season included.

Past outbreaks spoil a baseline too: after one, the limit sits too high for
weeks. Methods used by public health institutes, such as the Farrington method,
model the season and any trend, allow for overdispersion, and give past
outbreaks less weight.[^2] They work best with several years of past data.

{{% lectures/code %}}

``` r
spread_ratio <- sapply(1:8, function(j) {
  x <- counts[!truth[, j], j]
  var(x, na.rm = TRUE) / mean(x, na.rm = TRUE)
})
round(spread_ratio, 1)
```

    [1] 2.8 3.6 1.6 2.1 2.0 2.7 2.4 2.7

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/deeper %}}
How the district was run again
<!--slot-->

The district's script, `district.R`, draws each centre's weekly count from a
negative binomial distribution whose mean follows the number of people and the
season. We drew 20,000 quiet series of 40 weeks to tune the rules, then 10,000
for each size of outbreak, added in weeks 31 to 34. A silent week stays silent,
outbreak or not.

The result speaks for this recipe only. A real outbreak may climb and fall
rather than stay level, and real counts bring holidays, new staff and changes of
definition. The ranking of the rules could change. That small outbreaks in small
counts are hard to see would not.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
villages <- read.csv("../../data/villages.csv") # simulated
people <- tapply(villages$people, villages$centre, sum)
replay <- function(n, extra) {   # n series of 40 weeks
  centre <- sample(8, n, replace = TRUE)
  start <- sample(52, n, replace = TRUE)
  week <- outer(0:39, start, "+")
  rains <- 1 + 0.45 * cos(2 * pi * (week - 4) / 52.18)
  mu <- 1.15 / 1000 * rains * rep(people[centre], each = 40)
  y <- matrix(rnbinom(40 * n, size = 6, mu = mu), nrow = 40)
  y[31:34, ] <- y[31:34, ] + rpois(4 * n, extra)
  send <- ifelse(centre == 7, 0.68, 0.96)
  y[runif(40 * n) > rep(send, each = 40)] <- NA
  y
}
```

``` r
set.seed(1)
quiet <- replay(20000, 0)
uq <- usual(quiet)
goal <- 1 / 52                       # one false alarm a year
spreads <- (quiet - uq$average) / uq$spread
usual_2 <- c(
  spreads = mean(spreads[11:40, ] > 2, na.rm = TRUE),
  chance = mean(quiet[11:40, ] > qpois(0.99, uq$average[11:40, ]),
                na.rm = TRUE),
  total = mean(running(quiet, uq, 2)[11:40, ], na.rm = TRUE))
usual_2                              # false alarms a week, as set
```

       spreads     chance      total 
    0.09226562 0.05342855 0.05406541 

``` r
k <- quantile(spreads[11:40, ], 1 - goal, na.rm = TRUE)
p <- quantile(ppois(quiet - 1, uq$average)[11:40, ], 1 - goal,
              na.rm = TRUE)
h <- uniroot(function(h) {
  mean(running(quiet, uq, h)[11:40, ], na.rm = TRUE) - goal
}, c(2, 8), tol = 0.01)$root
tuned <- unname(c(k, p, h))
tuned
```

    [1] 4.1247896 0.9992089 4.2689602

``` r
sizes <- c(0, 2, 4, 6, 8, 12, 16)    # extra patients a week
found <- sapply(sizes, function(extra) {
  y <- replay(10000, extra)
  u_y <- usual(y)
  a <- list((y - u_y$average) / u_y$spread > tuned[1],
            ppois(y - 1, u_y$average) > tuned[2],
            running(y, u_y, tuned[3]))
  sapply(a, function(x) {
    mean(colSums(x[31:34, ], na.rm = TRUE) > 0)
  })
})
dimnames(found) <- list(names(alarms), sizes)
round(100 * found)
```

                  0  2  4  6  8 12 16
    Two spreads   6 17 30 47 61 82 93
    Chance limit  7 19 39 64 81 97 99
    Running total 7 21 40 62 77 93 98

``` r
rules <- factor(rep(names(alarms), times = length(sizes)),
                names(alarms))
see <- data.frame(rule = rules, extra = rep(sizes, each = 3),
                  chance = 100 * as.vector(found))
ggplot(see, aes(extra, chance, colour = rule, linetype = rule,
                shape = rule)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  scale_colour_manual(
    values = c("#161c26", "#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = sizes) +
  scale_y_continuous(limits = c(0, 100)) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE),
         linetype = guide_legend(nrow = 2, byrow = TRUE),
         shape = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(x = "Extra patients a week, for four weeks",
       y = "Rings at least once (in 100)",
       colour = NULL, linetype = NULL, shape = NULL)
```

{{% lectures/then %}}
Two spreads is not one week in forty
{{% /lectures/then %}}
{{% /lectures/code %}}

## Late numbers look like falling numbers

Besides the weekly number, the district builds a **patient list**, one line per
patient. Lines arrive days after the visit: half within
4
days at seven centres,
13
at centre 7.

Go back to Monday 13 March 2023, the start of the week behind our eight
numbers. Centre 5's list shows 13,
21 and 13 patients for the last three weeks, and the outbreak
seems to be fading. When all lines were in, those weeks held 13,
22 and 28. It was still climbing.

<figure id="fig-late">
<img src="figures/fig-late-1.svg" alt="Bar chart of eight weeks at centre 5. Pale bars show the final counts and dark bars what was on the list that Monday. The two agree for the older weeks. In the last week the dark bar is less than half as high as the pale one, and a diamond showing the estimate stands between them." loading="lazy">
<figcaption>Figure 4: The newest weeks are never complete. Centre 5’s simulated patient list as it stood on 13 March 2023, and as it ended.</figcaption>
</figure>

**Nowcasting** estimates what has not reached you yet, from how late lines
usually are. In <a href="#fig-late" class="quarto-xref">Figure 4</a> it turns the last week's 13 into
about 22, which is short of 28 but no longer a
collapse.

{{% lectures/deeper %}}
Guessing what is still on the way
<!--slot-->

At this centre, among earlier patients, 59 in 100 were on
the list by the Monday after their week. The estimate for the newest week is the
count so far divided by that share:

$$\frac{13}{0.59} = 22$$

It assumes that lines arrive as fast now as before. In an outbreak a busy centre
may well be slower. The smaller the count and the share, the wilder the
estimate, and a careful report gives a range around it. To judge speed, name the
two dates you measure between, here the visit and the day the line reached the
list.[^3]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
listed <- as.Date(patients$reported)
here <- patients$centre == 5
now <- monday[scene]                  # Monday 13 March 2023
weeks <- 55:62
seen <- sapply(weeks, function(w) {
  sum(here & patients$week == w & listed <= now)
})
final <- as.vector(really[weeks, 5])
# how fast lines came in before: weeks 41 to 58
old <- here & patients$week %in% 41:58
age <- as.integer(listed - monday[patients$week])[old]
share <- sapply(7 * (scene - weeks), function(d) mean(age <= d))
guess <- seen / share
round(cbind(weeks, seen, share, guess, final), 2)
```

         weeks seen share guess final
    [1,]    55    2  1.00  2.00     2
    [2,]    56    3  1.00  3.00     3
    [3,]    57    4  1.00  4.00     4
    [4,]    58    7  1.00  7.00     7
    [5,]    59    0  1.00  0.00     0
    [6,]    60   13  1.00 13.00    13
    [7,]    61   21  0.90 23.37    22
    [8,]    62   13  0.59 21.85    28

``` r
late <- data.frame(week_of = monday[weeks], seen, final, guess)
ggplot(late, aes(week_of)) +
  geom_col(aes(y = final, fill = "In the end"), width = 6,
           colour = NA) +
  geom_col(aes(y = seen, fill = "On the list"), width = 3.5,
           colour = NA) +
  geom_point(data = late[8, ], aes(y = guess, shape = "Estimate"),
             colour = "#8a4b00", size = 4) +
  scale_fill_manual(values = c("In the end" = "#b9d6d8",
                               "On the list" = "#0f7981")) +
  scale_shape_manual(values = c(Estimate = 18)) +
  guides(fill = guide_legend(order = 1),
         shape = guide_legend(order = 2)) +
  scale_x_date(date_labels = "%d %b", date_breaks = "2 weeks") +
  labs(x = "Week beginning", y = "Patients", fill = NULL,
       shape = NULL)
```

{{% /lectures/code %}}

## Judging the system

An American guide lists the qualities by which to judge a surveillance
system.[^4] Here are five checks of our weekly reports.

{{% lectures/table %}}
<div class="table-scroll">

| Question               | Our reports                             |
|:-----------------------|:----------------------------------------|
| Do reports arrive?     | 93 in 100; centre 7: 73                 |
| On time?               | 77 in 100; centre 7: 33                 |
| Are outbreaks noticed? | Both planted ones; small ones often not |
| Is an alarm real?      | Rarely: 5 in 100 (two spreads)          |
| Who is seen?           | Only those who come to a centre         |

</div>
<!--slot-->
Five checks of the simulated reporting system.
{{% /lectures/table %}}

The guide also asks whether those who do the work accept it. A busy nurse who
cannot face the form will not send it, and no rule for alarms can repair that.

Indonesia has a national early warning system, called EWARS. In an evaluation
in West Papua province, most of the eleven people interviewed found it useful,
but reporting was held back by few staff and little money, little training and
weak phone and internet links.[^5] That is one province only.

{{% lectures/code %}}

``` r
checks <- data.frame(
  question = c("Do reports arrive?", "On time?",
               "Are outbreaks noticed?", "Is an alarm real?",
               "Who is seen?"),
  answer = c(
    sprintf("%.0f in 100; centre 7: %.0f",
            100 * mean(!is.na(counts)),
            100 * arrived[7] / expected),
    sprintf("%.0f in 100; centre 7: %.0f",
            100 * sum(in_time) / length(counts),
            100 * in_time[7] / expected),
    "Both planted ones; small ones often not",
    sprintf("Rarely: %.0f in 100 (two spreads)",
            100 * marks[1, "real"] /
              sum(marks[1, c("real", "false")])),
    "Only those who come to a centre"))
```

{{% /lectures/code %}}

## What you would have said that Monday

The patient list also shows where people live. In the first two weeks of centre
5's outbreak, 25 of its 35 patients came from three of its
12 villages, which before had sent about
23 in 100. We picked
the three after looking, so this is only a lead, and such a list is shared with
those who need it and nobody else.

The officer asks again what you would have told them. Centres
5 and 7 passed both the two-spreads limit
and the chance limit, and centre
2 passed the chance limit alone. Before anybody
said "outbreak", you would have asked whether the number was typed right, whether
the case definition was the same and what the centre had seen. The officer
pushes the telephone across the desk, and you ring centre 5.

{{% lectures/code %}}

``` r
two <- patients$centre == 5 & patients$week %in% 60:61
top <- sort(table(patients$village[two]), decreasing = TRUE)[1:3]
before <- patients$centre == 5 & patients$week < 60
c(from_three = sum(top), of = sum(two),
  usual_share = mean(patients$village[before] %in% names(top)))
```

     from_three          of usual_share 
     25.0000000  35.0000000   0.2347418 

{{% /lectures/code %}}

[^1]: Brady, O. J., Smith, D. L., Scott, T. W., & Hay, S. I. (2015). Dengue
    disease outbreak definitions are implicitly variable. *Epidemics*, 11,
    92-102. <https://doi.org/10.1016/j.epidem.2015.03.002>

[^2]: Salmon, M., Schumacher, D., & Höhle, M. (2016). Monitoring count time
    series in R: aberration detection in public health surveillance. *Journal of
    Statistical Software*, 70(10). <https://doi.org/10.18637/jss.v070.i10>

[^3]: Jajosky, R. A., & Groseclose, S. L. (2004). Evaluation of reporting
    timeliness of public health surveillance systems for infectious diseases.
    *BMC Public Health*, 4, 29. <https://doi.org/10.1186/1471-2458-4-29>

[^4]: German, R. R., et al. (2001). Updated guidelines for evaluating public
    health surveillance systems. *MMWR Recommendations and Reports*, 50(RR-13),
    1-35. <https://www.cdc.gov/mmwr/preview/mmwrhtml/rr5013a1.htm>

[^5]: Muscatello, D. J., Manurung, M. K., Reo, S. E., & Pardosi, J. F.
    (2020). Evaluation of the Indonesian Early Warning Alert and Response System
    (EWARS) in West Papua, Indonesia. *WHO South-East Asia Journal of Public
    Health*, 9(2), 111. <https://doi.org/10.4103/2224-3151.294304>
