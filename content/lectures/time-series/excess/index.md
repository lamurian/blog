---
title: Deaths Nobody Expected
description: >-
  How many more people died than expected, when nobody can see the expected?
  Weekly deaths in the United States from 2020 on, five ways to say what was
  expected, and how far each answer can be trusted.
date: 2021-06-12T00:00:00.000Z
weight: 110
tags:
  - time-series
  - mortality
  - excess-deaths
  - simulation
  - r
math: true
params:
  kind: lecture
---


"The certificates say one number," says the doctor. "The graves say another."
[The district health officer](/lectures/time-series/order/) wants one line from
you on how many died.

The doctor is talking about the United States from 2020, when a new disease,
COVID-19, reached it. When somebody dies, a certificate records why. Its
**underlying cause** is the disease or injury that started the chain of events
leading to the death. By the graves the doctor means all the deaths that were
counted, whatever the cause.

We have counts of deaths from all causes for the whole country, week by week,
and of those with COVID-19 as the underlying cause.[^1] They are final up to
2019 and **provisional** after, as the files stood on 27 September 2023. The last weeks
are far from complete. The week ending 16 September 2023 shows
37,874 deaths, five weeks earlier 55,306. So
we stop at the end of June 2023.

For 2020 the certificates name COVID-19
358,331 times. But some who died of it may
never have been tested, and others may have died because care was harder to
reach. Every count here stands for thousands of
people, and we count with care.

What we have to find is **how many more people died than expected, when nobody
can see what was expected**.

{{% lectures/code %}}

``` r
weeks <- read.csv("../../data/weekly-deaths.csv")
weeks$ending <- as.Date(weeks$ending)
# the last weeks of the file, and then the cut
late <- tail(weeks[, c("ending", "all")], 6)
late
```

            ending   all
    502 2023-08-12 55306
    503 2023-08-19 54466
    504 2023-08-26 52892
    505 2023-09-02 50814
    506 2023-09-09 47232
    507 2023-09-16 37874

``` r
weeks <- subset(weeks, !(year == 2023 & week > 26))
# people in the United States at mid-year, World Bank
people <- c("2014" = 319257560, "2015" = 321815121,
  "2016" = 324353340, "2017" = 326608609, "2018" = 328529577,
  "2019" = 330226227, "2020" = 331578104, "2021" = 332100166,
  "2022" = 333996304, "2023" = 336755052)
weeks$people <- unname(people[as.character(weeks$year)])
# per cent of them aged 65 and over, World Bank
older <- c("2015" = 14.31, "2020" = 16.07)
yearly <- aggregate(cbind(all, covid) ~ year, weeks, sum)
yearly$weeks <- as.vector(table(weeks$year))
yearly
```

       year     all  covid weeks
    1  2014 2675414      0    53
    2  2015 2701797      0    52
    3  2016 2728601      0    52
    4  2017 2804481      0    52
    5  2018 2832001      0    52
    6  2019 2845957      0    52
    7  2020 3440814 358331    53
    8  2021 3457550 412879    52
    9  2022 3278316 185471    52
    10 2023 1559797  27479    26

{{% /lectures/code %}}

## Two totals and a trap

The first idea is to take a usual year, say the average of 2015 to 2019, away
from all the deaths of 2020.

{{% lectures/walkthrough id="1" %}}
How far was 2020 above a usual year?
<!--slot-->

1.  The weekly reports of 2020 add up to about this many deaths.

    3,441,000

2.  The five years before averaged about this many a year.

    2,783,000

3.  Take one from the other.

    3,441,000 − 2,783,000 = 658,000

4.  Now count the weeks. The year 2020 has
    53 weekly reports, and each year from
    2015 to 2019 has 52. So a usual year owes one week more. We give it the usual
    count of week 52.

    658,000 − 57,000 = 601,000

{{% lectures/result %}}

The quick answer was too high by 57,000 deaths, a whole week's worth.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
usual_year <- mean(yearly$all[yearly$year %in% 2015:2019])
seen_2020 <- yearly$all[yearly$year == 2020]
week52 <- mean(weeks$all[weeks$year %in% 2015:2019 &
                         weeks$week == 52])
round(c(seen = seen_2020, usual = usual_year,
        gap = seen_2020 - usual_year, one_week = week52,
        right = seen_2020 - usual_year - week52))
```

        seen    usual      gap one_week    right 
     3440814  2782567   658247    57172   601074 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A year of weekly reports has 52 weeks and now and then 53, one of the
[calendar traps](/lectures/time-series/order/) of a series. So we compare week
with week. For each week we write down the number we would have expected, and
call that the **baseline**. Deaths seen minus baseline are the **excess
deaths**.

The baseline describes a 2020 without the pandemic, which did not happen. As
for the [seat belts](/lectures/time-series/intervention/), we take that
[counterfactual](/lectures/causal-inference/question/) from the series' own
past.

<figure id="fig-weeks">
<img src="figures/fig-weeks-1.svg" alt="Weekly deaths in the United States. Until early 2020 they swing with the seasons between about 48,000 and 68,000. In April 2020 they jump to 79,000, then rise to about 87,000 in the winter of 2020 to 2021, with further peaks in late 2021 and early 2022. From 2020 two baselines are drawn: a flat one that repeats the same year, and one that climbs a little each year. By 2023 the counts lie close to the climbing one." loading="lazy">
<figcaption>Figure 1: Weekly deaths, 2015 to June 2023, with two baselines drawn from 2015 to 2019. The excess is the space between the counts and a baseline.</figcaption>
</figure>

In April 2020 the counts in <a href="#fig-weeks" class="quarto-xref">Figure 1</a> leave the usual waves behind. How far
depends on the baseline we believe.

{{% lectures/code %}}

``` r
# the expected number for each week of one year, five ways
expected <- function(year, history = 2015:2019, cause = "all") {
  past <- weeks[weeks$year %in% history & weeks$week <= 52, ]
  now <- weeks[weeks$year == year, ]
  w <- pmin(now$week, 52) # week 53 borrows week 52
  ahead <- year - mean(history)
  # how much the average week grew from year to year
  slope <- function(y) {
    unname(coef(lm(tapply(y, past$year, mean) ~ history))[2])
  }
  usual <- function(y) as.vector(tapply(y, past$week, mean))[w]
  count <- past[[cause]]
  rate <- count / past$people # deaths per person
  cbind(last = count[past$year == max(history)][w],
    average = usual(count),
    per_head = usual(rate) * now$people,
    trend = usual(count) + ahead * slope(count),
    head_trend = (usual(rate) + ahead * slope(rate)) *
      now$people)
}
later <- weeks[weeks$year >= 2020, ]
base <- do.call(rbind, lapply(2020:2023, expected))
kinds <- c("Deaths seen", "Baseline: average",
           "Baseline: trend")
drawn <- weeks[weeks$year >= 2015, ]
lines3 <- rbind(
  data.frame(ending = drawn$ending, n = drawn$all,
             what = kinds[1]),
  data.frame(ending = later$ending, n = base[, "average"],
             what = kinds[2]),
  data.frame(ending = later$ending, n = base[, "trend"],
             what = kinds[3]))
lines3$what <- factor(lines3$what, levels = kinds)
ggplot(lines3, aes(ending, n / 1000, colour = what,
                   linetype = what)) +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(NULL,
    values = c("#161c26", "#8a4b00", "#0f7981")) +
  scale_linetype_manual(NULL,
    values = c("solid", "22", "solid")) +
  guides(colour = guide_legend(ncol = 2)) +
  labs(x = NULL, y = "Deaths a week (thousands)")
```

{{% /lectures/code %}}

## Five baselines for one week

A week in April 2020 has at least five sensible expectations.

- The same as that week in 2019.
- The average of that week over 2015 to 2019.
- The average risk of dying, applied to the people of 2020, since the country
  had grown.
- The average, carried on along the **trend**, since deaths had been rising from year
  to year.
- Both together, the trend of the risk applied to the people of 2020.

The third and fifth work with a **rate**, deaths divided by the number of
people.[^2] All five take their deaths from the past only.

{{% lectures/walkthrough id="2" %}}
How many more than expected died in one week of April 2020?
<!--slot-->

1.  The week ending 11 April 2020 saw 79,113 deaths. The same week of
    2019 had 55,496.

    79,113 − 55,496 = 23,617

2.  Average that week over the five years: 52,881,
    53,495, 54,863, 55,228 and
    55,496.

    79,113 − 54,393 = 24,720

3.  Or average the five rates, 16.668 per 100,000 people, and
    apply that to the 331.6 million of 2020.

    79,113 − 55,267 = 23,846

4.  For the trend, take the average week of each year. A line through the five
    rises by 753 deaths a year, and 2020 is 3 years past the middle
    one, 2017.

    54,393 + 3 × 753.3 = 56,653

    79,113 − 56,653 = 22,460

5.  The same with rates gives a baseline of
    56,516.

    79,113 − 56,516 = 22,597

{{% lectures/result %}}

That week brought between 22,000 and
25,000 more deaths than expected. The certificates named
COVID-19 15,528 times.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$b = \frac{-2 m_1 - m_2 + m_4 + 2 m_5}{10}$$

\(m_1\) to \(m_5\) are the average weekly deaths of the five years, and \(b\)
is the slope of the straight line through them.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
i <- which(weeks$year == 2020 & weeks$week == 15)
seen15 <- weeks$all[i]
w15 <- weeks[weeks$year %in% 2015:2019 & weeks$week == 15, ]
rate15 <- w15$all / w15$people * 100000
means <- tapply(weeks$all, weeks$year, mean)[
  as.character(2015:2019)]
rise <- sum((-2:2) * means) / 10 # slope of a line, by hand
round(means)
```

     2015  2016  2017  2018  2019 
    51958 52473 53932 54462 54730 

``` r
round(rise)
```

    [1] 753

``` r
five15 <- expected(2020)[weeks$week[weeks$year == 2020] == 15, ]
round(rbind(expected = five15, extra = seen15 - five15,
            certificates = weeks$covid[i]))
```

                  last average per_head trend head_trend
    expected     55496   54393    55267 56653      56516
    extra        23617   24720    23846 22460      22597
    certificates 15528   15528    15528 15528      15528

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

In one enormous week the five answers are close. Over 53 weeks, small
differences add up.

{{% lectures/table %}}
<div class="table-scroll">

| Baseline                     | Excess in 2020 | Above certificates |
|:-----------------------------|---------------:|-------------------:|
| Same week of 2019            |        536,000 |            178,000 |
| Five-year average            |        601,000 |            243,000 |
| Average rate, people of 2020 |        555,000 |            197,000 |
| Trend                        |        481,000 |            123,000 |
| Trend of the rate            |        489,000 |            131,000 |

</div>
<!--slot-->
Five baselines, one year. Certificates name COVID-19 358,331 times.
{{% /lectures/table %}}

The answers run from 481,000 to 601,000. A study of 26
countries also found that the choices behind a baseline can change the answer a
lot.[^3] To choose we need reasons and, better, a test.

The two smallest come from the baselines with a trend, and a trend has reasons
behind it. The country gains people, and it grows older: those aged 65 and over
were 14.3% of the people in 2015 and
16.1% in 2020. A rate
for each person allows for the first and leaves out the second.

{{% lectures/deeper %}}
The five baselines written out, and a check
<!--slot-->

Let \(y_{t,w}\) be the deaths in week \(w\) of year <span class="lc-nowrap">\(t\),</span> \(N_t\) the people,
and \(m_w\) the average of \(y_{t,w}\) over 2015 to 2019. The baselines for
week \(w\) of year \(T\) are

$$\text{same week:} \quad y_{2019,w}$$

$$\text{average:} \quad m_w$$

$$\text{trend:} \quad m_w + b \, (T - 2017)$$

The two with rates do the same with \(y_{t,w}/N_t\) and multiply by <span class="lc-nowrap">\(N_T\).</span>
One slope \(b\) serves all weeks. That is a linear model with one level for each
week of the year and a straight line across years:

Practitioners often draw the season as a smooth curve, with a few sine and
cosine waves, and let the trend run week by week. That is another reasonable
choice. So is the number of years before.

The smooth season gives 484,000 for the trend, against
481,000 with one level for each week. With three, four or five
years of history the trend gives 513,000,
483,000 and 481,000.

An early official estimate, for 26 January to 3 October 2020, was
299,028. It used a smooth season and allowed for extra scatter in the
counts.[^4] Our five baselines for nearly the same weeks run from
283,000 to 365,000.

{{% lectures/code %}}

``` r
past <- subset(weeks, year %in% 2015:2019)
fit <- lm(all ~ year + factor(week), data = past)
new <- data.frame(year = 2020, week = 15)
c(model = predict(fit, new)[[1]], by_hand = five15[["trend"]])
```

       model  by_hand 
    56652.52 56652.52 

``` r
angle <- 2 * pi / (365.25 / 7)
weeks$t <- seq_len(nrow(weeks))
waves <- all ~ t + sin(angle * t) + cos(angle * t) +
  sin(2 * angle * t) + cos(2 * angle * t) +
  sin(3 * angle * t) + cos(3 * angle * t)
smooth_fit <- lm(waves, data = subset(weeks, year %in% 2015:2019))
now <- subset(weeks, year == 2020)
smooth_excess <- sum(now$all - predict(smooth_fit, now))
by_years <- sapply(3:5, function(n) excess(2020, (2020 - n):2019))
colnames(by_years) <- paste(3:5, "years")
round(by_years)
```

               3 years 4 years 5 years
    last        536391  536391  536391
    average     554805  579742  601074
    per_head    527375  543654  555492
    trend       512531  483020  481298
    head_trend  516718  488663  489264

``` r
round(smooth_excess)
```

    [1] 484395

``` r
# 26 January to 3 October 2020 is weeks 5 to 40
spring <- colSums((now$all - expected(2020))[5:40, ])
round(spring)
```

          last    average   per_head      trend head_trend 
        314680     364574     334163     283217     289178 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
excess <- function(year, history = 2015:2019, cause = "all") {
  seen <- weeks[[cause]][weeks$year == year]
  colSums(seen - expected(year, history, cause))
}
e2020 <- excess(2020)
covid2020 <- yearly$covid[yearly$year == 2020]
round(rbind(excess = e2020, gap = e2020 - covid2020))
```

             last average per_head  trend head_trend
    excess 536391  601074   555492 481298     489264
    gap    178060  242743   197161 122967     130933

{{% lectures/then %}}
The five baselines written out, and a check
{{% /lectures/then %}}
{{% /lectures/code %}}

## Try them when nothing happened

Those reasons for a trend are untested. We cannot check a baseline for 2020,
but we can use false dates again. Stand at
the end of 2016, 2017 or 2018, make each baseline from the years since 2014, and
forecast the next year. No pandemic came in those years, so a
good baseline should find an excess near zero.

<figure id="fig-quiet">
<img src="figures/fig-quiet-1.svg" alt="Dot plot with the five baselines as rows and excess deaths across. The average of earlier years finds 109,000 to 122,000 extra deaths in every year. The average rate finds 58,000 to 83,000. The two baselines with a trend lie on both sides of zero, between −51,000 and 11,000. The same week last year lies between 14,000 and 76,000." loading="lazy">
<figcaption>Figure 2: Excess deaths found in three years without a pandemic. The right answer is near the vertical line at zero.</figcaption>
</figure>

In <a href="#fig-quiet" class="quarto-xref">Figure 2</a> the plain average finds more than
100,000 extra deaths every time,
even in 2019, when nothing unusual is known to have happened. The average rate
does better and still sits well above zero, since it allows for a growing
country and leaves out its ageing.

The baselines with a trend land on both sides of zero. "Same week last year"
is not bad here, but it hangs on whatever that one year was. None is exact, and the
trend was off by 51,000 in 2019. That is a first
idea of how wrong a baseline can be, from only three tries.

{{% lectures/code %}}

``` r
quiet <- t(sapply(2017:2019, function(y) excess(y, 2014:(y - 1))))
rownames(quiet) <- 2017:2019
round(quiet)
```

          last average per_head  trend head_trend
    2017 75880  122363    82546   9719      11163
    2018 27520  119292    73299 -28802     -24876
    2019 13956  109390    58273 -51042     -45143

``` r
short <- c("Same week\nlast year", "Average of\nyears",
  "Average\nrate", "Trend", "Trend of\nthe rate")
dots <- data.frame(
  way = factor(rep(short, each = 3), levels = rev(short)),
  year = factor(rep(2017:2019, 5)),
  excess = as.vector(quiet) / 1000)
ggplot(dots, aes(excess, way, colour = year, shape = year)) +
  geom_vline(xintercept = 0, linewidth = 0.5) +
  geom_point(size = 3) +
  scale_colour_manual(NULL,
    values = c("#80868d", "#8a4b00", "#0f7981")) +
  scale_shape_manual(NULL, values = c(15, 17, 16)) +
  labs(x = "Excess found (thousands)", y = NULL)
```

{{% /lectures/code %}}

## A wrong line stays wrong all year

A week's count wobbles by chance. So does the baseline, drawn from wobbling
counts. The two behave differently.

Think of a kitchen scale. Its last digit flickers, and over many weighings the
flicker largely cancels. Set the scale ten grams low, and every weighing is ten
grams low, the same way. A baseline drawn too low stays too low week after
week.

To size both, we **simulate** 4,000 pasts and futures without a
pandemic, with weeks that hang together as the real ones did. One step is new
since the seat belts. From each simulated past we draw the trend baseline again
and see how far it misses its simulated future.

<figure id="fig-futures">
<img src="figures/fig-futures-1.svg" alt="Two panels of simulated data, each with 40 thin wavy lines that start near zero and spread out over 53 weeks. In the upper panel, with the true baseline known, 95 in 100 end within about 61,000 of zero. In the lower panel, with the baseline estimated from five years, the lines spread further, to about 89,000 either way." loading="lazy">
<figcaption>Figure 3: Simulated. The running total of the miss in 40 years with no pandemic. Dashed lines hold 95 in 100 of all 4,000.</figcaption>
</figure>

The lower panel of <a href="#fig-futures" class="quarto-xref">Figure 3</a> is wider because the line had to be estimated
from a few years.

{{% lectures/table %}}
<div class="table-scroll">

| Typical miss from        | One week | Year 2020 |
|:-------------------------|---------:|----------:|
| Wobble of the weeks      |    1,280 |    31,100 |
| Doubt about the baseline |      810 |    34,000 |
| Both together            |    1,500 |    44,900 |

</div>
<!--slot-->
Typical size of each miss in deaths, one standard deviation, for the trend baseline.
{{% /lectures/table %}}

Over one week the wobble is the larger. From one week to the whole year it grows
24 times, and the doubt about the
baseline 42 times. A year
of weeks does not average that doubt away.

{{% lectures/keynumber %}}
481,000
<!--slot-->

more people died in 2020 than the trend of 2015 to 2019 expected. With this
baseline, plausible values run from 393,000 to
569,000 (a 95% interval).

{{% /lectures/keynumber %}}

That interval takes a straight line to be the right kind of line. It does not
cover the choice among the five, which lie
120,000 apart.

{{% lectures/deeper %}}
How the range was computed, and whether to trust it
<!--slot-->

A week's deaths are modelled as the level of that week of the year, plus a
straight line across years, plus a wobble \(e_t\) that keeps a share of the week
before:

$$e_t = \phi \, e_{t-1} + a_t$$

This is the first-order autoregression of
[Two Kinds of Memory](/lectures/time-series/arima/). The predicted total of 2020
is a weighted sum of the 260 past weeks, so the miss is a
weighted sum of wobbles:

$$D = \sum_{t \in F} e_t - \sum_{t \in P} c_t \, e_t$$

\(F\) is the future weeks, \(P\) the past ones and \(c_t\) the weight of a past
week. Its variance is <span class="lc-nowrap">\(\sigma^2 v^\top R v\),</span> where \(v\) holds 1 for each
future week and \(-c_t\) for each past one, and <span class="lc-nowrap">\(R_{tu} = \phi^{|t-u|}\).</span> The
simulation gives a standard deviation of 45,000 and the
formula 45,000.

The leftovers of a fitted line lean on each other less than the true wobbles do,
because the line has soaked some up. So we pick \(\phi\) =
0.85 as the value that would leave the leftovers as alike as we saw
them, 0.84.

Does a 95% interval hold the truth 95 times in 100? In each made-up world we
estimate \(\phi\) and the size of the wobble afresh, as an analyst would, and
compare with a recipe that treats the weeks as separate.

With leaning weeks allowed for, the interval held the truth in
93 of 100 worlds. It falls short of 95 because \(\phi\)
and the wobble are themselves estimated. Treating weeks as separate, it held it
in 43. On our data that recipe would claim
±26,000 instead of ±88,000.

All of this takes the model as true: a straight trend, one season and the same
wobble every year. A hard influenza winter or a bend in the trend is not in it.

{{% lectures/code %}}

``` r
grid <- seq(0.5, 0.98, 0.01)
pieces <- sapply(grid, function(p) {
  V <- s$M %*% lean(s$past, phi = p) %*% s$M
  n <- nrow(V)
  c(kept = sum(V[cbind(2:n, 1:(n - 1))]) / sum(diag(V)),
    size = sum(diag(V)), k = parts(s, p, 1)[["both"]])
})
res <- s$M %*% past_sim
ss <- colSums(res^2)
rr <- colSums(res[-1, ] * res[-nrow(res), ]) / ss
p_hat <- approx(pieces["kept", ], grid, rr, rule = 2)$y
at_p <- function(row) approx(grid, pieces[row, ], p_hat)$y
half_sim <- 1.96 * sqrt(ss / at_p("size")) * at_p("k")
# separate weeks: ordinary regression, 53 fitted numbers
v <- c(-colSums(s$W), rep(1, 53))
free <- length(s$past) - 53
half_sep <- 1.96 * sqrt(ss / free) * sqrt(sum(v^2))
cover <- 100 * c(
  leaning = mean(abs(miss_drawn[53, ]) < half_sim),
  separate = mean(abs(miss_drawn[53, ]) < half_sep))
sep_2020 <- 1.96 * sqrt(sum(left^2) / free) * sqrt(sum(v^2))
round(cover)
```

     leaning separate 
          93       43 

``` r
round(sep_2020)
```

    [1] 25851

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# the trend baseline of each new week is a weighted sum of the
# past weeks: one row of weights for each new week
setup <- function(history, years) {
  past <- which(weeks$year %in% history & weeks$week <= 52)
  now <- which(weeks$year %in% years)
  j <- weeks$year[past]
  wk <- weeks$week[past]
  mid <- mean(history)
  W <- t(sapply(now, function(i) {
    (wk == min(weeks$week[i], 52)) / length(history) +
      (weeks$year[i] - mid) * (j - mid) /
      sum((history - mid)^2) / 52
  }))
  X <- model.matrix(~ factor(wk) + j)
  M <- diag(length(past)) - X %*% solve(crossprod(X), t(X))
  list(past = past, now = now, W = W, M = M)
}
s <- setup(2015:2019, 2020)
left <- as.vector(s$M %*% weeks$all[s$past]) # week minus line
# the wobble: each week keeps a share phi of the one before
lean <- function(a, b = a, phi) phi^abs(outer(a, b, "-"))
kept <- function(phi) {
  V <- s$M %*% lean(s$past, phi = phi) %*% s$M
  n <- nrow(V)
  sum(V[cbind(2:n, 1:(n - 1))]) / sum(diag(V))
}
lag_one <- sum(left[-1] * left[-length(left)]) / sum(left^2)
phi <- uniroot(function(p) kept(p) - lag_one, c(0.5, 0.98))$root
V <- s$M %*% lean(s$past, phi = phi) %*% s$M
sigma <- sqrt(sum(left^2) / sum(diag(V)))
round(c(seen = lag_one, phi = phi, sigma = sigma), 3)
```

        seen      phi    sigma 
       0.842    0.855 1276.726 

``` r
# the weights give the same trend baseline as before
c(weights = sum(s$W %*% weeks$all[s$past]),
  before = sum(expected(2020)[, "trend"]))
```

    weights  before 
    2959516 2959516 

``` r
# standard deviation of the miss: the weeks' wobble, the
# baseline's doubt, and both together
parts <- function(s, phi, sigma) {
  v <- c(-colSums(s$W), rep(1, length(s$now)))
  at <- c(s$past, s$now)
  pick <- function(u, a) {
    sqrt(drop(u %*% lean(a, phi = phi) %*% u))
  }
  sigma * c(weeks = pick(rep(1, length(s$now)), s$now),
            baseline = pick(colSums(s$W), s$past),
            both = pick(v, at))
}
year_sd <- parts(s, phi, sigma)
one_week <- s
one_week$now <- s$now[15]
one_week$W <- s$W[15, , drop = FALSE]
week_sd <- parts(one_week, phi, sigma)
round(rbind(one_week = week_sd, whole_year = year_sd))
```

               weeks baseline  both
    one_week    1277      809  1503
    whole_year 31142    34024 44909

``` r
half <- 1.96 * year_sd[["both"]]
round(e2020[["trend"]] + c(low = -half, high = half))
```

       low   high 
    393277 569319 

``` r
# 4,000 simulated pasts and futures in which nothing happens
set.seed(2020)
B <- 4000
wobble <- function(n) {
  fresh <- matrix(rnorm(n * B, sd = sigma * sqrt(1 - phi^2)), n)
  fresh[1, ] <- fresh[1, ] / sqrt(1 - phi^2)
  apply(fresh, 2, stats::filter, phi, "recursive")
}
all_weeks <- wobble(max(s$now))
past_sim <- all_weeks[s$past, ]
future <- all_weeks[s$now, ]
miss_known <- apply(future, 2, cumsum) # true line known
miss_drawn <- apply(future - s$W %*% past_sim, 2, cumsum)
round(c(known = sd(miss_known[53, ]),
        estimated = sd(miss_drawn[53, ])))
```

        known estimated 
        31016     45170 

``` r
panels <- c("Simulated: true baseline known",
            "Simulated: baseline from 5 years")
spread <- function(m, k) {
  data.frame(week = rep(1:53, 40),
    total = as.vector(m[, 1:40]) / 1000,
    run = rep(1:40, each = 53), panel = panels[k])
}
edge <- function(m, k) {
  data.frame(week = 1:53, panel = panels[k],
    half = 1.96 * apply(m, 1, sd) / 1000)
}
paths <- rbind(spread(miss_known, 1), spread(miss_drawn, 2))
edges <- rbind(edge(miss_known, 1), edge(miss_drawn, 2))
paths$panel <- factor(paths$panel, levels = panels)
edges$panel <- factor(edges$panel, levels = panels)
ggplot(paths, aes(week)) +
  geom_line(aes(y = total, group = run), colour = "#80868d",
            linewidth = 0.3, alpha = 0.7) +
  geom_line(data = edges, aes(y = half), linetype = "dashed",
            colour = "#8a4b00", linewidth = 0.8) +
  geom_line(data = edges, aes(y = -half), linetype = "dashed",
            colour = "#8a4b00", linewidth = 0.8) +
  facet_wrap(~panel, ncol = 1) +
  labs(x = "Weeks added up",
       y = "Miss, running total (thousands)")
```

{{% lectures/then %}}
How the range was computed, and whether to trust it
{{% /lectures/then %}}
{{% /lectures/code %}}

## The graves and the certificates

Now set the doctor's two numbers side by side, week by week through 2020.

<figure id="fig-gap">
<img src="figures/fig-gap-1.svg" alt="Running totals over the 53 weeks of 2020. Excess deaths against the trend start slightly below zero, rise from week 12 and end near 481,000, inside a widening band. Excess against the five-year average runs higher and ends near 601,000. Deaths with COVID-19 on the certificate start at week 12 and end near 358,000, below the band." loading="lazy">
<figcaption>Figure 4: Running totals through 2020. The band is the 95% range of the trend baseline.</figcaption>
</figure>

The year in <a href="#fig-gap" class="quarto-xref">Figure 4</a> starts below the trend. The first nine weeks, before
COVID-19 took many lives here, ran 12,000 under it. From
March the excess climbs faster than the certificates. By the end of the year the
gap is 123,000 with the trend baseline (95% interval 35,000 to
211,000), and 243,000 with the plain
average.

The other causes of death give a hint of what is in the gap.

{{% lectures/table %}}
<div class="table-scroll">

| Underlying cause        | Above trend in 2020 |
|:------------------------|--------------------:|
| COVID-19                |             358,300 |
| Heart disease           |              29,000 |
| Stroke                  |               7,100 |
| Cancer                  |                 100 |
| Influenza and pneumonia |                 700 |
| All other causes        |              86,100 |

</div>
<!--slot-->
The excess of 2020, split by underlying cause.
{{% /lectures/table %}}

Cancer serves as a check. We would expect a pandemic to move it little within a
year, and the method finds next to nothing. Heart disease and stroke stand above their trends. That could be
COVID-19 that was not recognised, or care that people avoided or could not get.
These counts cannot tell which.

So the gap is not a count of missed COVID-19 deaths. The excess is a balance.
COVID-19 deaths that were not written down as such add to it, and so do other
deaths that the pandemic brought about. Deaths with COVID-19 on the certificate
that would have come that year anyway take away from it, and so do deaths from
other causes that did not happen. We see only the sum.

Elsewhere the two can lie much further apart. For the world in 2020 and 2021,
the World Health Organization estimated 14.83 million excess deaths
against 5.42 million reported as due to COVID-19.[^5]

{{% lectures/code %}}

``` r
now <- subset(weeks, year == 2020)
e_t <- now$all - expected(2020)[, "trend"]
running <- data.frame(week = now$week,
  excess = cumsum(e_t), covid = cumsum(now$covid),
  flat = cumsum(now$all - expected(2020)[, "average"]))
# 95% range of the running total, from the simulated misses
running$half <- 1.96 * apply(miss_drawn, 1, sd)
gap <- e2020[["trend"]] - covid2020
round(c(gap = gap, low = gap - half, high = gap + half))
```

       gap    low   high 
    122967  34946 210988 

``` r
round(c(first_nine_weeks = sum(e_t[1:9])))
```

    first_nine_weeks 
              -12159 

``` r
kinds <- c("Excess, trend", "Excess, average",
           "COVID-19 certificates")
long <- data.frame(week = rep(running$week, 3),
  n = c(running$excess, running$flat, running$covid) / 1000,
  what = factor(rep(kinds, each = 53), levels = kinds))
ggplot(long, aes(week, n)) +
  geom_ribbon(data = running, aes(x = week,
      ymin = (excess - half) / 1000,
      ymax = (excess + half) / 1000),
    inherit.aes = FALSE, fill = "#0f7981", alpha = 0.2) +
  geom_line(aes(colour = what, linetype = what),
            linewidth = 0.9) +
  scale_colour_manual(NULL,
    values = c("#0f7981", "#8a4b00", "#161c26")) +
  scale_linetype_manual(NULL,
    values = c("solid", "22", "longdash")) +
  guides(colour = guide_legend(ncol = 2)) +
  labs(x = "Week of 2020", y = "Deaths so far (thousands)")
```

``` r
causes <- c("covid", "heart", "stroke", "cancer", "influenza")
by_cause <- sapply(causes, function(x) {
  excess(2020, cause = x)[["trend"]]
})
by_cause["others"] <- e2020[["trend"]] - sum(by_cause)
round(by_cause)
```

        covid     heart    stroke    cancer influenza    others 
       358331     28954      7094        90       697     86133 

``` r
# cancer in the quiet years
round(sapply(2017:2019, function(y) {
  excess(y, 2014:(y - 1), "cancer")[["trend"]]
}))
```

    [1]  -407 -2245 -2402

{{% /lectures/code %}}

## The years after

We now carry the baselines of 2015 to 2019 further.

<figure id="fig-years">
<img src="figures/fig-years-1.svg" alt="For 2020, 2021, 2022 and the first half of 2023, three marks each. Excess over the trend: 481,000, 518,000, 300,000 and 16,000, with ranges. Excess over the five-year average is higher every year: 601,000, 675,000, 496,000 and 133,000. COVID-19 certificates: 358,000, 413,000, 185,000 and 27,000." loading="lazy">
<figcaption>Figure 5: Excess by year. The bars are 95% ranges of the trend baseline. Only the first half of 2023 is counted.</figcaption>
</figure>

The two baselines drift apart, since one keeps rising and the other does not
(<a href="#fig-years" class="quarto-xref">Figure 5</a>). In the first half of 2023 the average still finds
133,000 extra deaths. The trend finds
16,000, with a range from
−57,000 to
89,000, and the certificates name
27,000. Whether much excess was left by then depends on the
baseline.

There is a further catch. By 2022 many people had died who would otherwise
still have been at risk, and some of them would have died in these later years.
[The Heat and the Day After](/lectures/time-series/exposure/) met this as
**harvesting**, deaths brought forward.

A baseline drawn before 2020 does not know this. If we want to picture a world
without the pandemic, that is as it should be, because later shortfalls then
cancel some of the earlier excess in the total. If we want to know what the
people still alive were likely to do, the baseline is too high and the later
excess too small. Saying by how much needs deaths and people by age, which our
file does not have.

Over the three and a half years, the trend baseline gives
1.3 million excess deaths (95% interval
0.98 to
1.65 million), the plain average
1.9 million, and the certificates
0.98 million.

{{% lectures/deeper %}}
Provisional counts, week 53, and what to report
<!--slot-->

Certificates take time to arrive. The last weeks of a recent file are too low,
and will grow. Here are the last six
weeks of ours: 55,306, 54,466, 52,892, 50,814, 47,232, 37,874. We dropped everything
after June 2023. Where the newest weeks are the point, the alternative is to
estimate what is still to come, the **nowcasting** of
[The Monday Report](/lectures/community-epidemiology/surveillance/). Our counts are by week
of death, so late paperwork does not move a death to another week.

Week 53 of 2020 ran from 27 December to 2 January and had
87,033 deaths. Comparing a 53-week total with a 52-week one adds a
week of deaths to the excess. Give week 53 a baseline, here that of week 52.
Say which weeks you call a year, since a calendar year and 53 weekly reports
differ.

In a report, give the baseline in words, the years it was made from, the weeks
added up, the date of the data, an interval, and at least one other baseline.
Where ages are known, compute the baseline by age group, which handles growth
and ageing together. With small places, use a
[count model](/lectures/time-series/counts/).

Two studies help in reading a gap. Across 103 countries, some had reported
their COVID-19 deaths closely and others far too few.[^6] Across US
counties in 2020, deaths from all causes rose by more than the deaths with
COVID-19 on the certificate.[^7]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
years <- 2020:2023
after <- sapply(years, excess)
colnames(after) <- years
sds <- sapply(years, function(y) {
  parts(setup(2015:2019, y), phi, sigma)[["both"]]
})
covid_y <- yearly$covid[match(years, yearly$year)]
round(rbind(after, certificates = covid_y, range = 1.96 * sds))
```

                   2020   2021   2022   2023
    last         536391 611593 432359 108083
    average      601074 674983 495749 133458
    per_head     555492 625862 430461  87919
    trend        481298 518295 299889  15942
    head_trend   489264 539089 321375  21927
    certificates 358331 412879 185471  27479
    range         88021 103018 118643  72801

``` r
total <- rowSums(after)
total_half <- 1.96 * parts(setup(2015:2019, years),
                           phi, sigma)[["both"]]
round(c(total, certificates = sum(covid_y), range = total_half))
```

            last      average     per_head        trend   head_trend certificates 
         1688426      1905264      1699734      1315424      1371655       984160 
           range 
          330755 

``` r
kinds <- c("Excess, trend", "Excess, average",
           "COVID-19 certificates")
labels <- c("2020", "2021", "2022", "2023,\nJan to June")
marks <- data.frame(
  year = factor(rep(labels, 3), levels = labels),
  n = c(after["trend", ], after["average", ], covid_y) / 1000,
  what = factor(rep(kinds, each = 4), levels = kinds))
bars <- data.frame(year = factor(labels, levels = labels),
  low = (after["trend", ] - 1.96 * sds) / 1000,
  high = (after["trend", ] + 1.96 * sds) / 1000)
ggplot(marks, aes(year, n)) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_linerange(data = bars, aes(x = year, ymin = low,
      ymax = high), inherit.aes = FALSE, colour = "#0f7981",
    linewidth = 1.2, alpha = 0.5) +
  geom_point(aes(colour = what, shape = what), size = 3.2) +
  scale_colour_manual(NULL,
    values = c("#0f7981", "#8a4b00", "#161c26")) +
  scale_shape_manual(NULL, values = c(16, 17, 4)) +
  guides(colour = guide_legend(ncol = 2)) +
  labs(x = NULL, y = "Deaths (thousands)")
```

{{% /lectures/code %}}

## One line for the officer

The certificates and the excess answer different questions. A certificate says
why one person died. The excess says how many more people died than expected,
and it cannot point to any one of them.

{{% lectures/takeaway %}}

In 2020 about 481,000 more people died in the United States than
the trend of earlier years led us to expect. Other reasonable baselines give up
to 601,000, and certificates name COVID-19 358,000 times.

{{% /lectures/takeaway %}}

The doctor reads it twice. "Leave the words about the trend in when it goes
upstairs," the doctor says. "Somebody will want to take them out." The officer
keeps them in, so that the number travels with the baseline it was counted
against.

[^1]: National Center for Health Statistics. Weekly counts of deaths by state
    and select causes, 2014-2019 (final), and Weekly provisional counts of
    deaths by state and select causes, 2020-2023. Public domain,
    <https://data.cdc.gov/d/3yf8-kanr> and <https://data.cdc.gov/d/muzy-jte6>.

[^2]: World Bank, World Development Indicators: total population, and the
    share aged 65 and above, of the United States, as fetched in December 2026
    (CC BY 4.0), <https://data.worldbank.org/country/united-states>.

[^3]: Nepomuceno, M. R., Klimkin, I., Jdanov, D. A., Alustiza-Galarza,
    A., & Shkolnikov, V. M. (2022). Sensitivity analysis of excess mortality due
    to the COVID-19 pandemic. *Population and Development Review*, 48(2),
    279-302. <https://doi.org/10.1111/padr.12475>

[^4]: Rossen, L. M., Branum, A. M., Ahmad, F. B., Sutton, P., & Anderson,
    R. N. (2020). Excess deaths associated with COVID-19, by age and race and
    ethnicity, United States, January 26-October 3, 2020. *Morbidity and
    Mortality Weekly Report*, 69(42), 1522-1527.
    <https://doi.org/10.15585/mmwr.mm6942e2>

[^5]: Msemburi, W., Karlinsky, A., Knutson, V., Aleshin-Guendel, S.,
    Chatterji, S., & Wakefield, J. (2023). The WHO estimates of excess mortality
    associated with the COVID-19 pandemic. *Nature*, 613(7942), 130-137.
    <https://doi.org/10.1038/s41586-022-05522-2>

[^6]: Karlinsky, A., & Kobak, D. (2021). Tracking excess mortality
    across countries during the COVID-19 pandemic with the World Mortality
    Dataset. *eLife*, 10, e69336. <https://doi.org/10.7554/eLife.69336>

[^7]: Stokes, A. C., Lundberg, D. J., Elo, I. T., Hempstead, K., Bor, J.,
    & Preston, S. H. (2021). COVID-19 and excess mortality in the United States:
    a county-level analysis. *PLOS Medicine*, 18(5), e1003571.
    <https://doi.org/10.1371/journal.pmed.1003571>
