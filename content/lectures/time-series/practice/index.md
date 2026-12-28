---
title: The Forecast on One Page
description: >-
  The hospital wants next year's dengue number by four o'clock. We decide what
  goes on one page, how often such ranges have held, when to refuse, and when to
  write a new page.
date: 2021-07-03T00:00:00.000Z
weight: 140
tags:
  - time-series
  - forecasting
  - uncertainty
  - dengue
  - r
math: true
params:
  kind: lecture
---


"Four o'clock, one page," says the district health officer. It is 31 December
2024. The hospital's form, which arrived when you
[started looking after the officer's numbers](/lectures/time-series/order/), asks
how many beds to keep free next year, and it has room for one number.

The doctor will not give one alone. "How often has a range like yours held, and
on which months?" the doctor asks. "Find that out, and I will write it beside the
number."

Everything rests on the officer's sheet, ten years of monthly dengue reports for
the whole of Indonesia, 2015 to 2024.[^1] February 2016 and September 2020
were blank. The estimates of
[The Level Nobody Sees](/lectures/time-series/state-space/), about
27,300 and 2,800 cases, are typed in
another colour. We use them in the history behind the page and score no forecast
against them. Before four you have to settle **what goes on the page, how sure it
may sound, and when to refuse to write one**.

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
monthly <- as.vector(tapply(dengue$cases,
  list(dengue$month, dengue$year), sum))
y <- log(monthly)
# February 2016 and September 2020 are blank; these are the
# estimates of "The Level Nobody Sees", not reports
history <- monthly
history[is.na(monthly)] <- c(27300, 2800)
annual <- setNames(colSums(matrix(history, 12)), 2015:2024)
round(annual)
```

      2015   2016   2017   2018   2019   2020   2021   2022   2023   2024 
    129689 199355  68364  65591 138126 108360  73518 143266 114720 256948 

{{% /lectures/code %}}

## What the number is for

A forecast serves a decision. This one is about what to order and whom to roster
for 2025, in a plan that can still change. So the **target**, the thing forecast,
is the number of dengue cases reported in Indonesia in 2025, for the year and
each quarter. The **horizon**, how far ahead we look, runs up to twelve months.

This is the whole country's count, and a reported case is not an occupied bed.
To get from one to the other the hospital needs two numbers of its own, the share
of the country's cases that it admits and how long each patient stays.

Use only what was known on the day. Our file is the final one. At the end of
December the latest months would still have been
[filling up](/lectures/community-epidemiology/surveillance/) with late reports.

Suppose that December's count had been only 70% complete, a delay that we have
made up. Our forecast for the whole of 2025 would then be
30% lower. One late month moves a whole year, so
the page must say which month it rests on.

{{% lectures/code %}}

``` r
# the model of "Two Kinds of Memory", on logarithms; blanks can
# lead the search astray, so it starts in three places
model <- function(x) {
  starts <- list(c(0, 0, 0), c(0.5, 0, -0.5), c(1, -0.3, -0.5))
  fits <- lapply(starts, function(s) {
    tryCatch(suppressWarnings(
      arima(x, order = c(2, 0, 0), init = s,
            seasonal = list(order = c(0, 1, 1), period = 12),
            optim.control = list(maxit = 1000))),
      error = function(e) NULL)
  })
  fits <- Filter(Negate(is.null), fits)
  fits[[which.max(sapply(fits, function(f) f$loglik))]]
}
# the weight of a surprise 0, 1, ..., 11 months later
weights_of <- function(fit) {
  a <- coef(fit)[c("ar1", "ar2")]
  ar <- c(a, rep(0, 9), 1, -a) # with the year-before step
  c(1, ARMAtoMA(ar = ar, lag.max = 11))
}
# possible futures, one in each column, h months in each
futures <- function(fit, h = 12, draws = 20000) {
  set.seed(2025)
  p <- predict(fit, n.ahead = h)
  w <- weights_of(fit)
  A <- outer(1:h, 1:h, function(i, j) {
    ifelse(i >= j, w[pmax(i - j, 0) + 1], 0)
  })
  shocks <- matrix(rnorm(h * draws, sd = sqrt(fit$sigma2)), h)
  exp(as.vector(p$pred) + A %*% shocks)
}
```

``` r
probs <- c(0.05, 0.1, 0.15, 0.25, 0.5, 0.75, 0.85, 0.9, 0.95)
now <- model(y)
next_year <- futures(now) # January to December 2025
total <- colSums(next_year)
year_q <- quantile(total, probs)
p <- predict(now, n.ahead = 12) # each month by itself
round(year_q)
```

        5%    10%    15%    25%    50%    75%    85%    90%    95% 
    104939 118559 128282 144985 182581 232463 263457 289088 329749 

``` r
# an invented delay: December 2024 only 70% complete
short <- monthly
short[120] <- 0.7 * short[120]
late <- median(colSums(futures(model(log(short)))))
c(full = median(total), late = late)
```

        full     late 
    182581.4 128220.5 

{{% /lectures/code %}}

## The bar to clear is a typical year

"Without any model," says the officer, "I would say a year like the others."

{{% lectures/walkthrough id="1" %}}
How many cases does a typical year bring?
<!--slot-->

1.  Add up the months of each year, with the estimate where a month is blank.
    Then put the ten totals in order, here in thousands.

    66, 68, 74, 108, 115,

    130, 138, 143, 199, 257

2.  Take the two in the middle and go halfway between them.

    (114,720 + 129,689) / 2 =
    122,204

{{% lectures/result %}}

A typical year brings about 122,000 reported cases. The ten
years ran from 66,000 to 257,000.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
sorted <- sort(annual)
round(sorted)
```

      2018   2017   2021   2020   2023   2015   2019   2022   2016   2024 
     65591  68364  73518 108360 114720 129689 138126 143266 199355 256948 

``` r
typical_year <- median(annual)
typical_year
```

    [1] 122204.5

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is our **baseline**, the forecast that anything cleverer must beat.

## One model, named before the answer

If we tried twenty models on past years and kept the winner, part of its win
would be luck. So we name one first, the model of
[Two Kinds of Memory](/lectures/time-series/arima/), which compares each month
with the same month a year before and lets the latest months echo.

The ends of twelve monthly ranges cannot be added up. So we let the model tell
20,000 versions of 2025, month after month, and add up each one. The middle
version holds 183,000 cases, and seven in ten hold between
128,000 and 263,000.

So we have three answers. A typical year says
122,000, the model 183,000, and "the
same as last year" 257,000.

{{% lectures/deeper %}}
How the year was drawn
<!--slot-->

On the logarithm, the month \(h\) steps ahead is the model's forecast \(m_h\)
plus the surprises that are still to come:

$$\log y_{n+h} = m_h + \sum_{j=0}^{h-1} \psi_j \, e_{n+h-j}$$

Each surprise \(e\) is drawn from a bell curve with the spread that the model
found, and \(\psi_j\) says how much of it is left \(j\) months later. A year's
total is <span class="lc-nowrap">\(\sum_h \exp(\log y_{n+h})\),</span> one number for each draw. The quantiles
of those numbers are the range. They rest on the bell curve and on taking the
model's coefficients as known, so they are, if anything, narrow.

A check: the same weights give the spread of each single month, which `predict`
reports by another route.

The two agree to within 0.001. The weights start at
1.00, 1.37 and
1.41: a surprise grows before it fades. That is why one
short December pulls down the whole year.

The "same month a year before" also means that the model has no long-run level
to return to. Far ahead it repeats the latest year, changed a little. A typical
year does the opposite, and remembers every year equally.

{{% lectures/code %}}

``` r
mine <- sqrt(now$sigma2 * cumsum(weights_of(now)^2))
round(rbind(predict = as.vector(p$se), weights = mine), 3)[,
  c(1, 3, 6, 12)]
```

             [,1]  [,2]  [,3]  [,4]
    predict 0.185 0.408 0.548 0.599
    weights 0.185 0.407 0.548 0.598

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Ask the past years

Stand on 31 December 2018 with four years in hand, and forecast 2019. Move on a
year, and again, up to 2024. Six times we can set what we would have said beside
what came (<a href="#fig-record" class="quarto-xref">Figure 1</a>).

<figure id="fig-record">
<img src="figures/fig-record-1.svg" alt="Six rows, 2019 to 2024, each with two horizontal ranges, one for the model and one for the typical year, and a cross for the reported total. The model range misses the cross in 2019, narrowly, and in 2024, widely, where the cross stands at 257 thousand, far right of both ranges." loading="lazy">
<figcaption>Figure 1: Seven-in-ten ranges and middles, forecast at the end of the year before. The cross marks what came.</figcaption>
</figure>
{{% lectures/keynumber %}}
4 of 6
<!--slot-->

of the model's seven-in-ten ranges held the year that came.

{{% /lectures/keynumber %}}

It missed 2019 narrowly and 2024 widely. For 2024 it said about
144,000, and 257,000 came. Six tries are
very few. A range that in truth holds only half the time would still manage 4 of
6 about one time in 3.

So we also give each forecast its
[weighted interval score](/lectures/time-series/scoring/), which adds a charge
for width to the miss in cases. Lower is better. Over the six years the model averages
21,100 and the typical year
31,200. Most of that lead comes from 2024, when both
failed and the typical year failed worse. Without 2024 the averages are
12,600 and 14,000.

{{% lectures/code %}}

``` r
# a blank as it could be filled on the day, from known months
filled <- function(o) {
  x <- monthly[1:o]
  for (i in which(is.na(x))) {
    x[i] <- if (i < o) mean(x[c(i - 1, i + 1)]) else x[i - 1]
  }
  x
}
origins <- 48:119 # the last month known
fits <- lapply(origins, function(o) model(y[1:o]))
fit_at <- function(o) fits[[o - 47]]
# the typical year: quantiles of the earlier years, counting
# only the calendar months that the target year recorded
typical_of <- function(o, months) {
  x <- filled(o)
  past <- sapply(seq(0, o - 12, 12),
                 function(s) sum(x[s + months]))
  quantile(past, probs)
}
quarter <- rep(1:4, each = 3)
record <- lapply(seq(48, 108, 12), function(o) {
  months <- which(!is.na(monthly[o + 1:12]))
  sims <- futures(fit_at(o))
  part <- lapply(1:4, function(k) months[quarter[months] == k])
  list(year = 2015 + o / 12,
    came = sum(monthly[o + months]),
    model = quantile(colSums(sims[months, ]), probs),
    typical = typical_of(o, months),
    quarters = sapply(part, function(i) {
      q <- quantile(colSums(sims[i, , drop = FALSE]),
                    c(0.15, 0.5, 0.85))
      c(low = q[[1]], mid = q[[2]], high = q[[3]],
        came = sum(monthly[o + i]))
    }))
})
years <- sapply(record, `[[`, "year")
came <- sapply(record, `[[`, "came")
of_model <- t(sapply(record, `[[`, "model"))
of_typical <- t(sapply(record, `[[`, "typical"))
data.frame(year = years, came,
  low = round(of_model[, "15%"]), mid = round(of_model[, "50%"]),
  high = round(of_model[, "85%"]))
```

      year   came    low    mid   high
    1 2019 138126  56602  85971 134309
    2 2020 105560  76784 102575 137966
    3 2021  73518  56104  76672 106090
    4 2022 143266 135071 183571 252577
    5 2023 114720  86932 118149 162256
    6 2024 256948 103763 143803 201801

``` r
# was the truth inside the range from one quantile to another?
within <- function(q, truth, low = "15%", high = "85%") {
  truth >= q[, low] & truth <= q[, high]
}
# weighted interval score, as in "Seventy Per Cent Sure"
wis <- function(q, truth) {
  loss <- sapply(seq_along(probs), function(j) {
    pmax(probs[j] * (truth - q[, j]),
         (1 - probs[j]) * (q[, j] - truth))
  })
  2 * rowMeans(loss)
}
hit <- within(of_model, came)
hit90 <- within(of_model, came, "5%", "95%")
s_model <- wis(of_model, came)
s_typical <- wis(of_typical, came)
last_year <- annual[as.character(years - 1)]
round(rbind(model = s_model, typical = s_typical))
```

             [,1]  [,2]  [,3]  [,4]  [,5]   [,6]
    model   20808  7377  6135 19567  9087  63668
    typical 16044 12755 15825 15372 10037 117248

``` r
miss <- c(model = mean(abs(of_model[, "50%"] - came)),
  typical = mean(abs(of_typical[, "50%"] - came)),
  last = mean(abs(last_year - came)))
round(miss)
```

      model typical    last 
      35862   47553   63411 

``` r
who <- c("Model", "Typical year")
six <- data.frame(
  year = factor(rep(years, 2), levels = rev(years)),
  who = factor(rep(who, each = 6), levels = who),
  rbind(of_model, of_typical) / 1000, check.names = FALSE)
crosses <- data.frame(year = factor(years, levels = rev(years)),
                      came = came / 1000)
apart <- position_dodge(width = -0.6)
ggplot(six, aes(y = year)) +
  geom_linerange(aes(xmin = `15%`, xmax = `85%`, colour = who),
                 linewidth = 1.4, position = apart) +
  geom_point(aes(x = `50%`, colour = who, shape = who),
             size = 2.6, position = apart) +
  geom_point(data = crosses, aes(x = came), shape = 4,
             size = 3.6, stroke = 1.3, colour = "#161c26") +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(NULL, values = c(16, 17)) +
  labs(x = "Reported cases in the year (thousands)", y = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## January is easier than December

Seen from the end of 2024, the model's seven-in-ten range for January runs from
22,800 to
33,500. For December it runs from
5,200 to
18,200. That is the range you pencilled
on the form, which the doctor left as wide as it was.

How much the model is worth depends on how far ahead it looks. We forecast every
month of 2020 to 2024 from one to twelve months before, and beside each forecast
we put a **typical month**, the middle of the same calendar month in the years
before (<a href="#fig-horizon" class="quarto-xref">Figure 2</a>).

<figure id="fig-horizon">
<img src="figures/fig-horizon-1.svg" alt="Two lines over 1 to 12 months ahead. The typical month is flat at about 3,700. The model starts far below, near 1,100 at one month, climbs steeply to about 2,300 at three months, then slowly to 3,300 at twelve, just under the flat line." loading="lazy">
<figcaption>Figure 2: Average score of monthly forecasts, 2020 to 2024, by how far ahead. Lower is better.</figcaption>
</figure>

One month ahead the model's score is 71% below the typical
month's. Three months ahead it is 38% below, and a year ahead
10%. That last lead is barely more than luck could give (a rough
95% interval for the gain in score: 40 to
695 cases). And its seven-in-ten ranges a year ahead
held 58% of the months, short of the promise, though
luck could explain that (plausibly 37% to
75%).

{{% lectures/takeaway %}}

A year ahead the model beats a typical month by 10%, against
71% a month ahead.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The record in full, and choices we did not make
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Months ahead | Score | Held | Width |
|-------------:|------:|-----:|------:|
|            1 | 1,052 |  68% |   1.5 |
|            3 | 2,275 |  58% |   2.3 |
|            6 | 2,985 |  61% |   3.0 |
|           12 | 3,305 |  58% |   3.2 |

</div>
<!--slot-->
The model by horizon. Held: share of 70% ranges. Width: upper end over lower.
{{% /lectures/table %}}

The typical month scores 3,687 at every horizon. Its
ranges are 2.5 times wide in a typical month and held
46%, partly because five to nine past values give a
poor picture of what can happen. A year ahead the model's share of ranges that held
could plausibly be anything from 37% to
75%.

**Blanks.** In the tests of past years, a blank in the history is filled from
the months known at the time, not with the later estimates.

**Every twelve months, not only calendar years.** We can also start the year
after any month.

Over these 61 overlapping years the model again has the lower
score, 25,009 against
28,345, and its ranges held
59%. But its middle was *further* from the truth in a
typical window: off by 29% against
23%. In the 49 windows that end before
2024, the two average scores are 16,700
for the model and 15,800 for the
typical year.

**Quarters.** Over the six calendar years, the seven-in-ten ranges of single
quarters held 12 times of 24.

**The same as last year.** As a single number it was off by
63,000 cases on average over the six years, against
36,000 for the model's middle and
48,000 for the typical year.

**A blend.** In [Seventy Per Cent Sure](/lectures/time-series/scoring/) an
average of forecasters did well. Here the average of each quantile of the model
and the typical year scores
24,832 over the six calendar
years, against 21,107 for the model alone. Choosing members or
weights after seeing this would be choosing on the test.

**Small leftovers.** The file has 27 province-months with a zero where a
province usually reports 50 cases or more, almost surely lost reports, as
[Thirty-Three Provinces](/lectures/time-series/many/) found. They make some
national counts slightly low, mostly in 2015 and 2016. We kept the reports as
they are.

**Elsewhere.** In an open contest, sixteen teams forecast
dengue seasons in two cities. Skill was low early in a season, and generally
lowest for seasons with many cases, when a forecast would matter most.[^2]

{{% lectures/code %}}

``` r
windows <- lapply(48:108, function(o) {
  months <- which(!is.na(monthly[o + 1:12]))
  sims <- futures(fit_at(o))
  x <- filled(o)
  past <- sapply(seq(o - 12, 0, -12),
                 function(s) sum(x[s + months]))
  list(came = sum(monthly[o + months]),
    model = quantile(colSums(sims[months, ]), probs),
    typical = quantile(past, probs))
})
w_came <- sapply(windows, `[[`, "came")
w_model <- t(sapply(windows, `[[`, "model"))
w_typical <- t(sapply(windows, `[[`, "typical"))
marks <- function(q) {
  c(score = mean(wis(q, w_came)),
    held = mean(within(q, w_came)),
    miss = median(abs(q[, "50%"] / w_came - 1)))
}
both <- rbind(model = marks(w_model), typical = marks(w_typical))
round(both, 2)
```

               score held miss
    model   25008.77 0.59 0.29
    typical 28344.91 0.64 0.23

``` r
early <- 48:108 <= 96 # the twelve months end in 2023 or before
# zeros where a province usually reports 50 cases or more
usually <- ave(dengue$cases, dengue$province,
  FUN = function(x) median(x, na.rm = TRUE))
lost <- which(dengue$cases == 0 & usually >= 50)
q_held <- sapply(record, function(r) {
  r$quarters["came", ] >= r$quarters["low", ] &
    r$quarters["came", ] <= r$quarters["high", ]
})
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
targets <- which(!is.na(monthly) & seq_along(monthly) > 60)
truth <- monthly[targets]
# the model's nine quantiles for each target, h months ahead
model_month <- function(h) {
  t(sapply(targets, function(at) {
    f <- predict(fit_at(at - h), n.ahead = h)
    setNames(exp(f$pred[h] + qnorm(probs) * f$se[h]),
             names(year_q))
  }))
}
# the same calendar month in all earlier years
typical_month <- function(h) {
  t(sapply(targets, function(at) {
    quantile(filled(at - h)[seq(at - 12, 1, -12)], probs)
  }))
}
by_h <- lapply(1:12, function(h) {
  list(model = model_month(h), typical = typical_month(h))
})
table_of <- function(f) {
  sapply(by_h, function(q) {
    c(model = f(q$model), typical = f(q$typical))
  })
}
score_h <- table_of(function(q) mean(wis(q, truth)))
held_h <- table_of(function(q) mean(within(q, truth)))
width_h <- table_of(function(q) median(q[, "85%"] / q[, "15%"]))
lower <- 1 - score_h["model", ] / score_h["typical", ]
round(rbind(score_h, lower)[, c(1, 3, 6, 12)], 2)
```

               [,1]    [,2]    [,3]    [,4]
    model   1051.72 2274.56 2985.32 3305.28
    typical 3687.39 3687.39 3687.39 3686.77
    lower      0.71    0.38    0.19    0.10

``` r
# months hang together: draw blocks of 12 months, many times
set.seed(1)
blocks <- replicate(5000, {
  first <- sample(length(truth) - 11, 5, replace = TRUE)
  (rep(first, each = 12) + 0:11)[seq_along(truth)]
})
range95 <- function(v) {
  means <- apply(blocks, 2, function(i) mean(v[i]))
  quantile(means, c(0.025, 0.975))
}
gain12 <- wis(by_h[[12]]$typical, truth) -
  wis(by_h[[12]]$model, truth)
c(gain = mean(gain12), range95(gain12))
```

         gain      2.5%     97.5% 
    381.48743  39.60757 694.52344 

``` r
year_held <- range95(within(by_h[[12]]$model, truth))
year_held
```

         2.5%     97.5% 
    0.3728814 0.7457627 

``` r
kinds <- c("Model", "Typical month")
far <- data.frame(ahead = rep(1:12, 2),
  score = c(score_h["model", ], score_h["typical", ]),
  who = factor(rep(kinds, each = 12), levels = kinds))
ggplot(far, aes(ahead, score, colour = who, linetype = who)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(NULL, values = c("solid", "42")) +
  scale_x_continuous(breaks = c(1, 3, 6, 9, 12)) +
  scale_y_continuous(limits = c(0, 4000)) +
  labs(x = "Months ahead", y = "Score (cases)") +
  theme(legend.position = "top")
```

{{% lectures/then %}}
The record in full, and choices we did not make
{{% /lectures/then %}}
{{% /lectures/code %}}

## The page

**Dengue in Indonesia, 2025.** Written on 31 December 2024 from monthly reports
up to December.

**About 180,000 reported cases in the year. The model gives seven
chances in ten that it ends between 130,000 and
260,000.**

{{% lectures/table id="tbl-page" %}}

<div class="table-scroll">

| 2025       | Middle | Seven in ten |
|:-----------|-------:|-------------:|
| Jan to Mar |     74 |     56 to 99 |
| Apr to Jun |     50 |     30 to 82 |
| Jul to Sep |     28 |     16 to 50 |
| Oct to Dec |     27 |     15 to 49 |
| Whole year |    179 |   128 to 263 |

</div>

<!--slot-->
Table 1: Reported cases expected in 2025, in thousands. The quarters add up to the year.
{{% /lectures/table %}}

The quarters add up because we made them. Their own middles add to
6,000 less than the year's 183,000, and we shared the
gap by the size of past misses, as
[Thirty-Three Provinces](/lectures/time-series/many/) does. So the year reads
179,000 here.

<figure id="fig-page">
<img src="figures/fig-page-1.svg" alt="Twelve months, January to December. Dots for 2024 are high, about 11 to 32 thousand. The forecast for 2025 falls from about 28 thousand in January to 8 in September and rises slightly after, inside a band that widens quickly. The dashed typical month lies below the forecast for most of the year." loading="lazy">
<figcaption>Figure 3: Month by month. The line and band are the middle and seven-in-ten range for 2025, the dashed line a typical month, the dots 2024.</figcaption>
</figure>

**Beside other years.** A typical year brings 122,000 and 2024
brought 257,000.

**How sure.** Ranges made this way held in 4 of the last 6 years, and
those for single quarters 12 times in 24. One year
came in at 1.8 times the middle.

**What to do.** Plan for the middle, and know how you would cope at the top of
the range.

**It leans on** December's reports being complete, and on dengue being counted
and fought as before.

**It does not say** how many beds, which province, or why. For beds, the
hospital needs its share of the country's cases and the length of a stay.

**New page** at the end of March 2025. This page has not been scored yet,
because our file ends where it begins.

The doctor takes the form, crosses out "beds", writes "reported cases, about
180,000" and adds beside it "seven in ten 130,000 to
260,000, held 4 years in 6".

{{% lectures/code %}}

``` r
# quarter middles need not add to the year's middle
parts <- function(sims) {
  c(sapply(1:4, function(k) colSums(sims[quarter == k, ])) |>
      apply(2, median), median(colSums(sims)))
}
mid <- parts(next_year)
gap <- mid[5] - sum(mid[1:4])
# typical squared miss of each, from the six past years
past_miss <- sapply(seq_along(record), function(i) {
  r <- record[[i]]
  c(r$quarters["came", ] - r$quarters["mid", ],
    came[i] - of_model[i, "50%"])
})
v <- unname(rowMeans(past_miss^2))
agreed <- mid + gap * v / sum(v) * c(1, 1, 1, 1, -1)
round(rbind(alone = mid, agreed))
```

            [,1]  [,2]  [,3]  [,4]   [,5]
    alone  72764 49048 28010 26833 182581
    agreed 73991 49685 28188 26994 178858

``` r
stopifnot(abs(agreed[5] - sum(agreed[1:4])) < 1e-6)
```

``` r
usual <- apply(matrix(history, 12), 1, median)
show <- data.frame(month = 1:12,
  mid = exp(as.vector(p$pred)) / 1000,
  low = exp(as.vector(p$pred + qnorm(0.15) * p$se)) / 1000,
  high = exp(as.vector(p$pred + qnorm(0.85) * p$se)) / 1000,
  usual = usual / 1000, last = monthly[109:120] / 1000)
ggplot(show, aes(month)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.25) +
  geom_line(aes(y = mid), colour = "#0f7981", linewidth = 1) +
  geom_line(aes(y = usual), colour = "#8a4b00", linewidth = 0.9,
            linetype = "42") +
  geom_point(aes(y = last), size = 2, colour = "#161c26") +
  annotate("text", x = c(5.2, 12, 11.2), y = c(34, 2.2, 19),
           label = c("2024", "typical", "2025"),
           hjust = c(0, 1, 1),
           colour = c("#161c26", "#8a4b00", "#0f7981")) +
  scale_x_continuous(breaks = 1:12,
    labels = c("J", "F", "M", "A", "M", "J",
               "J", "A", "S", "O", "N", "D")) +
  scale_y_continuous(limits = c(0, 36)) +
  labs(x = NULL, y = "Cases (thousands)")
```

{{% /lectures/code %}}

## When to say no

A forecast says what we expect if things carry on much as before. A **scenario**
says what would follow *if* something that we name came about. Suppose that
mosquitoes carrying a bacterium called *Wolbachia* were released all over a city.
The past can no longer stand in for that future. In a trial in Yogyakarta, with
areas chosen by lot, such releases cut fevers proven to be dengue by 77% in
people aged 3 to 45 (95% confidence interval 65% to 85%).[^3]

A scenario states its assumption first, and is judged only if the assumption came
true. Assumptions can stop holding. In a United States effort on COVID-19, the
scenarios stayed close to reality for 22 weeks on average before new variants
broke them.[^4]

Refuse, too, far past any horizon you have tested, say five years, or when the
series is broken, such as a province whose last months are missing. If a high
number and a low one would lead to the same actions, no page is needed. When you
refuse you can still show what past years looked like, provided you call it that.

## A forecast that is heard

Suppose the health office reads "a high year" and clears standing water in every
district, and cases come in low. The count alone cannot tell whether the page was
wrong or whether it worked. A warning can also send more people to be tested, and
raise the reports. That people react is one reason epidemics are harder to
forecast than the weather.[^5]

So write things down while they are fresh: the date, the last month of data, the
model and the baseline, the numbers, what was assumed, and what was done in
answer. Later add what came, whether it fell inside, and both scores. Keep the
misses with the hits.

{{% lectures/deeper %}}
The EPIFORGE items, in our words
<!--slot-->

EPIFORGE is a guideline for reporting research that forecasts or predicts
epidemics, agreed by a panel of modellers and users.[^6] It says what a
report must tell, not how to forecast. It has 19 items. Here they are, shortened
and reworded.

1.  Call it a forecast or a prediction in the title or summary.
2.  State the purpose and the targets.
3.  Describe the methods in full.
4.  Say whether it was made ahead of time, in real time or looking back.
5.  Say where the data came from, with references.
6.  Share the data, or say why not.
7.  Describe how the data were processed.
8.  Name the type of model and its assumptions.
9.  Share the code, or say why not.
10. Say how the model was tested, and why that way.
11. Say how accuracy was marked, and why.
12. Compare with a benchmark, where possible, and justify it.
13. State the horizon and why it is that long.
14. Show and explain the uncertainty.
15. Summarise the result and its doubt without jargon.
16. If results are published as data, urge a dated version number.
17. State the weaknesses, of the data and of the method.
18. For a real epidemic, say what it may mean for action.
19. For a real epidemic, say how far it may carry over to other people.

Our page looks back and is written as if in real time, and item 4 makes us say
so. For items 6 and 9, the data are public and the code is on this page.

{{% /lectures/deeper %}}

## New month, new page

A page is never edited. It is replaced on dates chosen beforehand, and the old
one is kept. We try it on 2024, the year we missed.

{{% lectures/walkthrough id="2" %}}
What would the page of April 2024 have said?
<!--slot-->

1.  Add the reports already in, January to March.

    88,648

2.  Forecast the nine months left, with the same model, from the end of March.

    132,662 in the middle

3.  Put the two together.

    88,648 + 132,662 =
    221,310

{{% lectures/result %}}

The April page says about 221,000, and seven in ten between
184,000 and 278,000. The year ended
at 257,000, inside.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
done <- sum(monthly[109:111]) # January to March 2024
rest <- colSums(futures(fit_at(111), h = 9))
april <- done + quantile(rest, c(0.15, 0.5, 0.85))
c(done = done, rest = median(rest))
```

        done     rest 
     88648.0 132661.8 

``` r
round(april)
```

       15%    50%    85% 
    183974 221310 277554 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-update" class="quarto-xref">Figure 4</a> does this after every month of 2024.

<figure id="fig-update">
<img src="figures/fig-update-1.svg" alt="Twelve dots with bars, from no months of 2024 in hand to eleven. The first is near 144 thousand and far below the dashed line at 257 thousand. They climb quickly, reach the line after about five months, and their bars shrink to almost nothing." loading="lazy">
<figcaption>Figure 4: The forecast of the 2024 total, renewed after each month’s reports, with its seven-in-ten range. The dashed line is what came.</figcaption>
</figure>

By April the range held the truth, and by midyear the middle was within a few in
a hundred. Partly this is bookkeeping, since more of the year has been counted.
In real time, late reports would keep the early pages low.

New figures can go out every month. The model should change rarely, and on a
date set beforehand.

{{% lectures/code %}}

``` r
update <- t(sapply(0:11, function(k) {
  o <- 108 + k # the last month known
  sims <- futures(fit_at(o), h = 12 - k)
  sum(monthly[108 + seq_len(k)]) +
    quantile(colSums(sims), c(0.15, 0.5, 0.85))
}))
row.names(update) <- 0:11 # months of 2024 already in
round(update)
```

          15%    50%    85%
    0  103763 143803 201801
    1  121762 157697 209368
    2  158590 198518 256526
    3  183974 221310 277554
    4  202676 235861 284955
    5  224201 255122 299993
    6  228641 250687 283835
    7  238916 257197 283950
    8  240862 253424 271511
    9  244196 252526 264145
    10 249338 254526 261235
    11 252529 254583 257022

``` r
stopifnot(all.equal(update[4, ], april))
```

``` r
steps <- data.frame(months = 0:11, update / 1000,
                    check.names = FALSE)
ggplot(steps, aes(months, `50%`)) +
  geom_hline(yintercept = came[6] / 1000, linetype = "22") +
  geom_pointrange(aes(ymin = `15%`, ymax = `85%`),
                  colour = "#0f7981", linewidth = 0.9,
                  size = 0.5) +
  scale_x_continuous(breaks = c(0, 3, 6, 9, 11)) +
  labs(x = "Months of 2024 already reported",
       y = "Year's total (thousands)")
```

{{% /lectures/code %}}

## Which chapter for which trouble

Before any model, use [Shuffle the Months](/lectures/time-series/order/) to see
what order holds, [Three Things in One Line](/lectures/time-series/decomposition/) to
part season from trend, and
[The Drunkard's Walk](/lectures/time-series/stationarity/) when two lines rise
together.

For a series that remembers,
[Two Kinds of Memory](/lectures/time-series/arima/) or
[Forgetting Slowly](/lectures/time-series/smoothing/), and
[Seventy Per Cent Sure](/lectures/time-series/scoring/) to judge the ranges.

When warmth or rain moves first,
[Rain Before Fever](/lectures/time-series/regression/). For a handful of cases,
[Small Numbers Every Week](/lectures/time-series/counts/). For harm that comes
days late,
[The Heat and the Day After](/lectures/time-series/exposure/).

When somebody changed a rule,
[The Seat Belt Law](/lectures/time-series/intervention/). When a disaster struck,
[Deaths Nobody Expected](/lectures/time-series/excess/).

For missing months and drifting levels,
[The Level Nobody Sees](/lectures/time-series/state-space/). For many places
that must add up,
[Thirty-Three Provinces](/lectures/time-series/many/).

## The sheet goes back

At five to four the page goes to the hospital. The officer still has the sheet in
hand. "And if you had shuffled it first?" the officer asks.

Of everything in <a href="#fig-page" class="quarto-xref">Figure 3</a> only the dashed line would survive, provided each
January count stayed a January. A typical month asks only which calendar month a
count belongs to. The forecast needed the order. Reading it lowers the score by
71% a month ahead and by 10% a year ahead, so what
you [found in the order](/lectures/time-series/order/) also goes out of date.

The officer puts the sheet back in its place, in date order, with February 2016
and September 2020 in their other colour, and writes across the top, "Next page,
end of March 2025".

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0).

[^2]: Johansson, M. A., Apfeldorf, K. M., Dobson, S., et al. (2019). An
    open challenge to advance probabilistic forecasting for dengue epidemics.
    *Proceedings of the National Academy of Sciences*, 116(48), 24268-24274.
    <https://doi.org/10.1073/pnas.1909865116>. The cities were Iquitos, Peru,
    and San Juan, Puerto Rico.

[^3]: Utarini, A., Indriani, C., Ahmad, R. A., et al. (2021). Efficacy of
    *Wolbachia*-infected mosquito deployments for the control of dengue. *New
    England Journal of Medicine*, 384(23), 2177-2186.
    <https://doi.org/10.1056/NEJMoa2030243>

[^4]: Howerton, E., Contamin, L., Mullany, L. C., et al. (2023).
    Evaluation of the US COVID-19 Scenario Modeling Hub for informing pandemic
    response under uncertainty. *Nature Communications*, 14, 7260.
    <https://doi.org/10.1038/s41467-023-42680-x>

[^5]: Moran, K. R., Fairchild, G., Generous, N., et al. (2016). Epidemic
    forecasting is messier than weather forecasting: the role of human behavior
    and internet data streams in epidemic forecast. *Journal of Infectious
    Diseases*, 214(suppl 4), S404-S408. <https://doi.org/10.1093/infdis/jiw375>

[^6]: Pollett, S., Johansson, M. A., Reich, N. G., et al. (2021).
    Recommended reporting items for epidemic forecasting and prediction
    research: the EPIFORGE 2020 guidelines. *PLOS Medicine*, 18(10), e1003793.
    <https://doi.org/10.1371/journal.pmed.1003793>
