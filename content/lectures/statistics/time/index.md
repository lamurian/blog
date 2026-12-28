---
title: Same as Last Year?
description: >-
  A hospital asks how many beds to keep free for dengue, next month and next
  year. A short introduction to forecasting: what a series of months remembers,
  a fair race against two simple guesses, and ranges that turn out too narrow.
date: 2021-02-27T00:00:00.000Z
weight: 180
tags:
  - forecasting
  - dengue
  - uncertainty
  - r
math: true
params:
  kind: lecture
---


A form has arrived from the hospital. How many beds should be kept free for
dengue next month? And next year, for the budget? The doctor has pencilled in
"same as last month" for the first and "same as last year" for the second.

You carry the form upstairs, where the months of one country have just been
found to [hang together](/lectures/statistics/dependence/). "Those are two
forecasts," says the statistician. "How do you know how good they are?"

This chapter is a short introduction to forecasting, and it leaves much out.

Dengue is a viral illness that mosquitoes pass from person to person. Our file
holds the cases reported in Indonesia each month from 2015 to 2024, the same
file as in [Who, Where, When](/lectures/community-epidemiology/description/). We add its
provinces up, to one number a month.[^1] Such a sum can fall while some
provinces rise, [as an average can](/lectures/data-visualization/change/).

A **reported** case is somebody who fell ill, sought care, was recognised and
was written down. That is not every infection, and it is not a bed: the file
knows nothing about this hospital.

February 2016 and September 2020 are blank in every province, and a blank is not
a zero. (Some zeros in single provinces may be reports never sent.) The file
ends in December 2024, so for us "next month" is January 2025
and "next year" runs to December 2025.

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
monthly <- as.vector(tapply(dengue$cases,
  list(dengue$month, dengue$year), sum))
day <- seq(as.Date("2015-01-01"), by = "month",
  length.out = length(monthly))
length(monthly)
```

    [1] 120

``` r
day[is.na(monthly)]
```

    [1] "2016-02-01" "2020-09-01"

{{% /lectures/code %}}

## Two easy answers and a ruler

Try the doctor's two answers on January 2025. December 2024 had
14,212 reported cases. January 2024 had 26,945,
nearly twice as many. A ward planned on the wrong one is overflowing or half
empty.

Something more scientific, perhaps: draw a straight line through all ten years
and follow it one step further.

<figure id="fig-line">
<img src="figures/fig-line-1.svg" alt="Monthly reported cases from 2015 to 2024, between about 2,000 and 32,000, rising and falling in large waves. An almost flat straight line runs through the middle and follows none of them." loading="lazy">
<figcaption>Figure 1: Reported dengue, with a straight line through all ten years. Grey bands: the blank months.</figcaption>
</figure>

For January 2025 the ruler says 12,830. It does not know that it is
January, or whether last month was high or low. In <a href="#fig-line" class="quarto-xref">Figure 1</a> it strolls through
the middle of waves that it cannot follow. We will let it compete anyway.

{{% lectures/code %}}

``` r
library(ggplot2)
month <- seq_along(monthly)
ruler <- lm(monthly ~ month)
past <- data.frame(day, cases = monthly / 1000)
past$line <- predict(ruler, data.frame(month)) / 1000
gaps <- day[is.na(monthly)]
ggplot(past, aes(day, cases)) +
  annotate("rect", xmin = gaps - 20, xmax = gaps + 20,
           ymin = 0, ymax = Inf, fill = "#b9bcbf") +
  geom_line(colour = "#0f7981", linewidth = 0.8) +
  geom_line(aes(y = line), colour = "#8a4b00",
            linewidth = 0.9, linetype = "dashed") +
  expand_limits(y = 0) +
  labs(x = NULL, y = "Cases (thousands)")
```

{{% /lectures/code %}}

## A line made of three things

Dengue numbers move by factors: an outbreak doubles them, a quiet year halves
them. So we compare months by their ratio. On a **log scale**, the step from
5,000 to 10,000 is as tall as the step from 10,000 to 20,000.

On that scale the series comes apart into a slow rise and fall, a pattern that
returns every year (the **season**), and what is left.

<figure id="fig-parts">
<img src="figures/fig-parts-1.svg" alt="Four panels over 2015 to 2024. Reported cases, in jagged waves. A smooth slow level that falls to about 4,000 in 2017, climbs, falls again in 2021 and rises to about 19,000 in 2024. A season that repeats exactly each year, high early in the year and low around September. A leftover that jumps around 1 with no plain pattern." loading="lazy">
<figcaption>Figure 2: The series taken apart. The last three panels, multiplied, give back the first. Log scales.</figcaption>
</figure>

The slow level in <a href="#fig-parts" class="quarto-xref">Figure 2</a> wanders up and down. The season is steadier: a
typical January has 1.76 times as many reported cases as the
slow level alone would give, and September 0.63 times. For
this picture we filled each blank month with a value between its neighbours, an
invention that no forecast is ever marked against.

{{% lectures/code %}}

``` r
y <- log(monthly)
gap <- which(is.na(y))
filled <- y
filled[gap] <- (y[gap - 1] + y[gap + 1]) / 2
parts <- stl(ts(filled, frequency = 12),
             s.window = "periodic")$time.series
season <- exp(parts[1:12, "seasonal"])
names(season) <- month.abb
round(season, 2)
```

     Jan  Feb  Mar  Apr  May  Jun  Jul  Aug  Sep  Oct  Nov  Dec 
    1.76 1.54 1.44 1.27 1.23 1.00 0.84 0.72 0.63 0.67 0.78 0.82 

``` r
layers <- c("Reported cases (thousands)",
  "Slow rise and fall (thousands)",
  "Season (times the slow level)", "What is left (times)")
apart <- data.frame(
  day = day,
  value = c(exp(filled) / 1000, exp(parts[, "trend"]) / 1000,
            exp(parts[, "seasonal"]), exp(parts[, "remainder"])),
  layer = factor(rep(layers, each = 120), levels = layers))
ticks <- function(range) {
  if (max(range) > 3) c(2, 5, 10, 20) else c(0.7, 1, 1.4, 2)
}
ggplot(apart, aes(day, value)) +
  geom_line(colour = "#0f7981", linewidth = 0.8) +
  facet_wrap(~layer, ncol = 1, scales = "free_y") +
  scale_y_log10(breaks = ticks) +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## This month remembers last month

A hot day is usually followed by another. Do months of dengue behave like that?
Set every month beside the one before it and compute their
[correlation](/lectures/biostatistics/cor/): 1 if the two move in perfect step
along a straight line, 0 if there is no such link. Then do the same for months
two apart, three apart, and so on.

<figure id="fig-memory">
<img src="figures/fig-memory-1.svg" alt="Bars for gaps of 1 to 24 months. The first is high, at 0.87, and the bars fall to near zero by 6 months. A small rise at 12 months, to 0.21, then bars below zero around 18 months." loading="lazy">
<figcaption>Figure 3: The likeness between months fades within half a year and returns faintly at one year.</figcaption>
</figure>

This is **autocorrelation**: the correlation of a series with its own earlier
self. One month apart it is 0.87, four months apart
0.29, twelve months apart 0.21. Last month is a
strong clue, the same month last year a weak one.

{{% lectures/deeper %}}
Memory on paper, and what it does to a standard error
<!--slot-->

The simplest series with a memory is the **autoregression of order one**,
AR(1). Each value keeps a share \(\phi\) of the last one's distance from a fixed
level <span class="lc-nowrap">\(\mu\),</span> and adds a fresh surprise \(e_t\) with variance <span class="lc-nowrap">\(\sigma^2\):</span>

$$y_t - \mu = \phi \, (y_{t-1} - \mu) + e_t$$

A series is **stationary** when its level, spread and memory do not change with
time. Then \(y_t\) and \(y_{t-1}\) have the same variance <span class="lc-nowrap">\(\gamma_0\),</span> and the
new surprise is independent of the past, so

$$\gamma_0 = \phi^2 \gamma_0 + \sigma^2, \qquad
\gamma_0 = \frac{\sigma^2}{1 - \phi^2}$$

which needs <span class="lc-nowrap">\(|\phi| < 1\).</span> Multiply the first equation by the distance of
\(y_{t-k}\) from \(\mu\) and average: the covariance \(k\) steps apart is
<span class="lc-nowrap">\(\gamma_k = \phi \, \gamma_{k-1}\).</span> So the autocorrelation is
<span class="lc-nowrap">\(\rho_k = \phi^k\).</span>

The variance of a mean of \(n\) such values includes every pair's covariance:

$$\operatorname{Var}(\bar{y}) = \frac{\gamma_0}{n} \left(1 + 2 \sum_{k=1}^{n-1}
\left(1 - \frac{k}{n}\right) \phi^k \right)$$

For long series the bracket tends to <span class="lc-nowrap">\((1+\phi)/(1-\phi)\).</span> The series is then
worth about \(n \, (1-\phi)/(1+\phi)\) independent values. We check by
simulating 5,000 series of 120 with \(\phi\) = 0.87.

The means scatter by 0.68, as the sum says
(0.68). The usual formula, which takes the values as
independent, says 0.19, several times too small. The 120 months would be worth about
8. Months that repeat each other carry little news, the trouble that
[Seven Thousand Answers](/lectures/statistics/dependence/) met with people. The
number is an illustration and no more: dengue
has a season, and its memory fades faster than \(\phi^k\) would.

Memory also manufactures correlations. Take pairs of series that have nothing to
do with each other and correlate them. A **random walk** adds a fresh surprise
to wherever it was (<span class="lc-nowrap">\(\phi = 1\),</span> not stationary).

The test promises a false alarm in 5 of 100 pairs. With unrelated independent
values it keeps the promise. With unrelated random walks it rings in
78 of 100, and with AR(1) series in
46. Two curves that rise together over the
years are no evidence that one drives the other.

A last check on our own numbers. The function `acf` needs a series without
blanks. Leaving the blanks in and using only complete pairs gives nearly the
same: 0.87, 0.31 and
0.20 for one, four and twelve months.

{{% lectures/code %}}

``` r
set.seed(18)
phi <- 0.87
n <- 120
means <- replicate(5000, mean(arima.sim(list(ar = phi), n)))
single <- sqrt(1 / (1 - phi^2)) # spread of a single value
k <- 1:(n - 1)
spread <- c(simulated = sd(means),
  exact = single * sqrt((1 + 2 * sum((1 - k / n) * phi^k)) / n),
  long_run = single * sqrt((1 + phi) / (1 - phi) / n),
  naive = single / sqrt(n))
round(spread, 3)
```

    simulated     exact  long_run     naive 
        0.684     0.681     0.702     0.185 

``` r
n * (1 - phi) / (1 + phi)
```

    [1] 8.342246

``` r
set.seed(19)
walk <- function() cumsum(rnorm(120))
memoryful <- function() arima.sim(list(ar = 0.87), 120)
# the size of r that a textbook test calls "p < 0.05"
limit <- qt(0.975, 118) / sqrt(118 + qt(0.975, 118)^2)
walks <- replicate(5000, cor(walk(), walk()))
ar <- replicate(5000, cor(memoryful(), memoryful()))
noise <- replicate(5000, cor(rnorm(120), rnorm(120)))
round(c(limit = limit,
  walks = mean(abs(walks) > limit),
  ar1 = mean(abs(ar) > limit),
  noise = mean(abs(noise) > limit),
  half = mean(abs(walks) > 0.5)), 3)
```

    limit walks   ar1 noise  half 
    0.179 0.779 0.455 0.047 0.394 

``` r
pairwise <- sapply(c(one = 1, four = 4, twelve = 12), function(k) {
  cor(y[-(1:k)], head(y, -k), use = "complete.obs")
})
round(pairwise, 2)
```

       one   four twelve 
      0.87   0.31   0.20 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So a forecast should lean hard on last month, and somehow also know the season.

{{% lectures/code %}}

``` r
memory <- acf(filled, lag.max = 24, plot = FALSE)$acf[-1]
round(memory[c(1, 4, 6, 12, 18)], 2)
```

    [1]  0.87  0.29  0.04  0.21 -0.25

``` r
likeness <- data.frame(apart = 1:24, r = memory)
ggplot(likeness, aes(apart, r)) +
  geom_col(width = 0.7, fill = "#0f7981") +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_text(data = likeness[c(1, 12), ],
            aes(label = sprintf("%.2f", r)), vjust = -0.5) +
  scale_x_continuous(breaks = c(1, 6, 12, 18, 24)) +
  scale_y_continuous(limits = c(-0.3, 1)) +
  labs(x = "Months apart", y = "Correlation")
```

{{% lectures/then %}}
Memory on paper, and what it does to a standard error
{{% /lectures/then %}}
{{% /lectures/code %}}

## A model with a memory

There is an old family of models for exactly this, with a long name:
autoregressive integrated moving average, or **ARIMA**. Its members predict a
series from its own past values and past surprises. Ours compares each month
with the same month a year before, leans on the month just gone, and discounts
whatever was a surprise a year ago.

Fitted to our ten years, it discards last year's surprises almost entirely.
What remains fits in a sentence. The forecast for next month is what is usual
for that month of the year, moved up or down by how far this month is from its own usual,
keeping 95 hundredths of that distance (on the log scale).
Each further month keeps the same share of what was left, so a year on about
half remains.

For January 2025 it says 29,050, more than either of the doctor's
guesses. December 2024 had brought about
1.9 times the cases of a usual December, and
January is usually the bigger month.

{{% lectures/deeper %}}
The model written out, checked, and put to another use
<!--slot-->

The label ARIMA\((p, d, q)(P, D, Q)_{12}\) counts, in the first bracket, how
many past values (<span class="lc-nowrap">\(p\)),</span> differences (<span class="lc-nowrap">\(d\))</span> and past surprises (<span class="lc-nowrap">\(q\))</span> are used
from one month to the next, and in the second the same from one year to the
next. A **difference** replaces a value by its change, to remove a wandering
level or a season. Ours is <span class="lc-nowrap">\((1,0,0)(0,1,1)_{12}\).</span> With \(y_t\) the log of the
cases,

$$y_t - y_{t-12} = \phi \, (y_{t-1} - y_{t-13}) + e_t + \Theta \, e_{t-12}$$

so the forecast one step past month \(n\) is

$$\hat{y}_{n+1} = y_{n-11} + \phi \, (y_n - y_{n-12}) + \Theta \, e_{n-11}$$

For January 2025 the formula gives 28,979 and `arima` says
29,050. They differ a little because `arima` also keeps track of
how unsure it is about past surprises, which at this edge never quite ends.

Here <span class="lc-nowrap">\(\Theta = -1.00\),</span> at the edge of what is allowed. Then the
yearly difference and the yearly surprise cancel, and the model is close to a
fixed value for each calendar month plus an AR(1) around it. That is the
sentence on the main path.

With the default number of steps, one of the refits of the next section (data to
October 2020) stops early and warns. We allow more steps.

A good model leaves surprises with no memory in them. The **Ljung-Box test**
adds up, with weights, the squared autocorrelations of the residuals over 24
months. We leave
out the first 13, which belong to the start of the series.

Ours fails. A surprise in one month tends to be followed by one of the same
sign: the correlation is
0.39. If the surprises had
no memory, a total this large would turn up in about
9
series in 1,000. So the model leaves information unused, and its ranges, which
assume fresh surprises, deserve suspicion. Here are other shapes, each put through the race of the next
section. The typical miss is a factor, as defined there.

<div class="table-scroll">

| Shape                | Month ahead | Year ahead | Ljung-Box p |
|:---------------------|------------:|-----------:|------------:|
| Ours: (1,0,0)(0,1,1) |        1.20 |       1.83 |       0.009 |
| (1,0,1)(0,1,1)       |        1.17 |       1.78 |        0.80 |
| (0,1,1)(0,1,1)       |        1.18 |       2.03 |        0.70 |
| (1,1,0)(0,1,1)       |        1.17 |       2.08 |        0.67 |
| Month values + AR(1) |        1.20 |       1.79 |       0.015 |

</div>

One added term for last month's surprise, <span class="lc-nowrap">\((1,0,1)\),</span> passes the check and
does a little better in the race. We keep the model we set out with. We found
the better one by looking at the results, so it has not yet had a fair test.
The same caution applies to ours, in a smaller way: its shape was chosen by
people who had seen all ten years.

The same models can judge a change of policy. Add a column that is 0 before a
rule and 1 after it (`xreg` in `arima`), and its coefficient estimates the step,
with the season and the memory taken into account. Schaffer and colleagues give
a worked guide.[^2] [Before and After the
Rule](/lectures/community-epidemiology/evaluation/) shows what such a step can and cannot
prove.

{{% lectures/code %}}

``` r
e <- residuals(fit) # the model's past surprises
phi <- coef(fit)[["ar1"]]
theta <- coef(fit)[["sma1"]]
by_hand <- y[109] + phi * (y[120] - y[108]) + theta * e[109]
round(c(by_hand = exp(by_hand), arima = exp(ahead$pred[1])))
```

    by_hand   arima 
      28979   29050 

``` r
short <- arima(y[1:70], order = c(1, 0, 0),
  seasonal = list(order = c(0, 1, 1), period = 12))
long <- model(y[1:70])
c(short = short$code, long = long$code) # 0 means it finished
```

    short  long 
        1     0 

``` r
round(rbind(short = coef(short), long = coef(long)), 3)
```

            ar1 sma1
    short 0.989   -1
    long  0.956   -1

``` r
u <- e[-(1:13)]
round(acf(u, na.action = na.pass, plot = FALSE)$acf[2:4], 2)
```

    [1]  0.39  0.11 -0.03

``` r
Box.test(u, lag = 24, type = "Ljung-Box", fitdf = 2)
```

        Box-Ljung test

    data:  u
    X-squared = 40.526, df = 22, p-value = 0.009379

``` r
month_columns <- function(i) {
  m <- factor((i - 1) %% 12 + 1, levels = 1:12)
  model.matrix(~m)[, -1]
}
try_shape <- function(order, season, dummies = FALSE) {
  fit_to <- function(n) {
    arima(y[1:n], order = order,
      seasonal = list(order = season, period = 12),
      xreg = if (dummies) month_columns(1:n),
      optim.control = list(maxit = 1000))
  }
  miss <- sapply(60:119, function(now) {
    new <- if (dummies) month_columns(now + 1:12)
    p <- predict(fit_to(now), n.ahead = 12, newxreg = new)$pred
    abs(y[now + c(1, 12)] - p[c(1, 12)])
  })
  r <- residuals(fit_to(120))[-(1:13)]
  p <- Box.test(r, lag = 24, type = "Ljung-Box",
    fitdf = order[1] + order[3] + season[1] + season[3])$p.value
  c(month = exp(mean(miss[1, ], na.rm = TRUE)),
    year = exp(mean(miss[2, ], na.rm = TRUE)), p = p)
}
shapes <- rbind(
  try_shape(c(1, 0, 0), c(0, 1, 1)),
  try_shape(c(1, 0, 1), c(0, 1, 1)),
  try_shape(c(0, 1, 1), c(0, 1, 1)),
  try_shape(c(1, 1, 0), c(0, 1, 1)),
  try_shape(c(1, 0, 0), c(0, 0, 0), dummies = TRUE))
round(shapes, 3)
```

         month  year     p
    [1,] 1.197 1.832 0.009
    [2,] 1.175 1.783 0.796
    [3,] 1.176 2.034 0.695
    [4,] 1.173 2.080 0.671
    [5,] 1.195 1.788 0.015

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
model <- function(x) {
  arima(x, order = c(1, 0, 0),
        seasonal = list(order = c(0, 1, 1), period = 12),
        optim.control = list(maxit = 1000))
}
fit <- model(y)
round(coef(fit), 3)
```

       ar1   sma1 
     0.949 -1.000 

``` r
ahead <- predict(fit, n.ahead = 12)
round(exp(ahead$pred[c(1, 12)]))
```

    [1] 29050 11037

{{% lectures/then %}}
The model written out, checked, and put to another use
{{% /lectures/then %}}
{{% /lectures/code %}}

## A fair race, with the future hidden

A model marked on the months it was built from has seen the answers, as
[the honest test of a formula](/lectures/statistics/selection/) warns. So we
hide the future. Stand at the end of some month, give each contestant only what
was known then, and let it forecast the next twelve months. Then open the
envelope.

One starting point could be lucky, so we move on a month and do it again, with
the model fitted afresh: a **rolling origin**.[^3] We start at the end of
2019, with five years to learn from, and go on to November 2024.

The contestants are the model, "same as last month", "same month a year
earlier" and the ruler.

How big is a miss? Divide the larger of forecast and truth by the smaller: 1 is
perfect, and 1.2 means that one is a fifth above the other. Here is one starting
point, picked because its misses are close to the usual ones.

{{% lectures/walkthrough id="1" %}}
Standing at the end of February 2022, who came closest to March?
<!--slot-->

1.  Write down the guesses for March. February 2022 had
    11,849 cases, March 2021 had 5,712, and the
    model, knowing nothing later than February, said 11,268.

2.  Open the envelope. March 2022 had 10,082 cases.

3.  Divide the larger by the smaller, for each.

    Last month: 11,849 / 10,082 =
    1.18

    A year earlier: 10,082 / 5,712 =
    1.77

    Model: 11,268 / 10,082 = 1.12

{{% lectures/result %}}

This time the model came closest, then last month. The month a year earlier was
far behind.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Now repeat that from every starting point and average the factors, separately
for each distance ahead.

<figure id="fig-race">
<img src="figures/fig-race-1.svg" alt="Four lines over 1 to 12 months ahead. The model starts lowest, at a factor of 1.20, just under same as last month at 1.23, the ruler at 1.59 and same month a year earlier at 1.82. The first two climb steeply; at 12 months all four lie between 1.8 and 1.9." loading="lazy">
<figcaption>Figure 4: Typical miss by how far ahead. Lower is better.</figcaption>
</figure>

A month ahead, the model is typically off by a factor of 1.20, "last
month" by 1.23, the ruler by 1.59 and "a
year earlier" by 1.82.

{{% lectures/keynumber %}}
1.2
<!--slot-->

is the factor by which the model typically misses when it looks one month ahead.

{{% /lectures/keynumber %}}

The model wins, modestly. Against "a year earlier" the win is clear: it was
closer in 51 of the 59 months. Against "last month" it
was closer in only 30, a coin toss, and its small edge on average
could easily be luck.

A year ahead, hardly anybody wins. The model is typically off by
1.83, the ruler by 1.88, and the two
simple guesses by 1.94. Those two are now one guess: twelve
months before the target, the last month known *is* the same month a year
earlier. A miss by a factor near 2 means that where the forecast says 10,000,
the truth may well be 5,000 or 20,000.

{{% lectures/deeper %}}
Other ways to score, other contestants, other starts
<!--slot-->

We averaged the absolute misses on the log scale, the **mean absolute error**,
and turned the average back into a factor (which makes it a geometric mean of
the factors). Percentage errors are a common choice, and they misbehave when the
truth is near zero. Hyndman and Koehler propose the **mean absolute scaled
error**, MASE: the miss divided by the average one-month change in data used for
fitting, here the first five years.[^4] Below 1 is better than that yardstick.

$$\text{MASE} = \frac{\text{mean of } |y_t - \hat{y}_t|}
{\text{mean of } |y_t - y_{t-1}| \text{ in the first five years}}$$

**Exponential smoothing** is another classic. It keeps a level and a season and
nudges both towards each new month, recent months counting most. `HoltWinters`
does it, here without a trend; it needs the blanks filled, using only months
already seen.

<div class="table-scroll">

| Contestant     | Month ahead | Year ahead | MASE, month |
|:---------------|------------:|-----------:|------------:|
| Model          |        1.20 |       1.83 |        0.84 |
| Last month     |        1.23 |       1.94 |        0.98 |
| A year earlier |        1.82 |       1.94 |        2.81 |
| Ruler          |        1.59 |       1.88 |        2.16 |
| Smoothing      |        1.24 |       1.94 |        1.00 |

</div>

Exponential smoothing comes close to "same as last month" a month ahead and does
no better than the simple guesses a year ahead.

The choice to start after five years was ours. Here are other choices.

<div class="table-scroll">

| Years before start | Month ahead |  Year ahead |
|-------------------:|------------:|------------:|
|                  3 | 1.19 / 1.24 | 1.84 / 1.84 |
|                  4 | 1.20 / 1.25 | 1.73 / 1.81 |
|                  5 | 1.20 / 1.23 | 1.83 / 1.94 |
|                  6 | 1.20 / 1.20 | 1.77 / 1.88 |

</div>

In each cell the model stands first and "same as last month" second. The first
row leans on short histories: the fit to the data up to September 2018 never
converges and warns. (There the ruler also forecasts fewer than no cases.) A month
ahead the model leads by a little, or by nothing. A year ahead it is
level with the simple guess in the first row and ahead of it in the others.

Is the small edge over "last month" real? Misses of neighbouring months hang
together, so we [redraw](/lectures/statistics/bootstrap/) whole blocks of 12
months, not single ones.

The model's average edge, in log units, is 0.03, with a rough 95%
interval from -0.04 to 0.05. A small disadvantage is as
compatible with the data as a gain. With only about five blocks' worth of months
it is no more than a guide.

{{% lectures/code %}}

``` r
smooth_from <- function(now) {
  x <- y[1:now]
  for (i in which(is.na(x))) {
    x[i] <- if (i < now) (x[i - 1] + x[i + 1]) / 2 else x[i - 1]
  }
  s <- HoltWinters(ts(x, frequency = 12), beta = FALSE)
  as.vector(predict(s, n.ahead = 12))
}
smoothed <- sapply(60:119, smooth_from) # months ahead by start
race$smooth <- smoothed[cbind(race$ahead, race$now - 59)]
yard <- mean(abs(diff(y[1:60])), na.rm = TRUE)
score <- sapply(c(methods, "smooth"), function(m) {
  miss <- tapply(abs(race[[m]] - race$truth), race$ahead, mean)
  c(month = exp(miss[[1]]), year = exp(miss[[12]]),
    mase_month = miss[[1]] / yard,
    mase_year = miss[[12]] / yard)
})
round(t(score), 2)
```

           month year mase_month mase_year
    model   1.20 1.83       0.84      2.83
    last    1.23 1.94       0.98      3.10
    year    1.82 1.94       2.81      3.10
    ruler   1.59 1.88       2.16      2.95
    smooth  1.24 1.94       1.00      3.10

``` r
longer <- rbind(do.call(rbind, lapply(36:59, forecast_from)),
                race[names(race) != "smooth"])
longer <- longer[!is.na(longer$truth), ]
by_start <- t(sapply(c(36, 48, 60, 72), function(first) {
  s <- longer[longer$now >= first & longer$ahead %in% c(1, 12), ]
  miss <- aggregate(abs(s[c("model", "last")] - s$truth),
    list(ahead = s$ahead), mean)
  c(years = first / 12, model = exp(miss$model),
    last = exp(miss$last))
}))
colnames(by_start) <- c("years", "model_1", "model_12",
                        "last_1", "last_12")
round(by_start, 2)
```

         years model_1 model_12 last_1 last_12
    [1,]     3    1.19     1.84   1.24    1.84
    [2,]     4    1.20     1.73   1.25    1.81
    [3,]     5    1.20     1.83   1.23    1.94
    [4,]     6    1.20     1.77   1.20    1.88

``` r
one <- race[race$ahead == 1, ]
edge <- abs(one$last - one$truth) - abs(one$model - one$truth)
set.seed(1)
again <- replicate(5000, {
  first <- sample(length(edge) - 11, 5, replace = TRUE)
  mean(edge[rep(first, each = 12) + 0:11][seq_along(edge)])
})
ends <- quantile(again, c(0.025, 0.975))
round(c(edge = mean(edge), ends), 3)
```

      edge   2.5%  97.5% 
     0.030 -0.037  0.054 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# a simple guess that meets a blank copies the month before it
carried <- y
for (i in gap) carried[i] <- carried[i - 1]
forecast_from <- function(now) {
  p <- predict(model(y[1:now]), n.ahead = min(12, 120 - now))
  target <- now + seq_along(p$pred)
  m <- 1:now
  line <- lm(monthly[m] ~ m)
  data.frame(now, ahead = seq_along(p$pred), target,
    truth = y[target], last = carried[now],
    year = carried[target - 12], model = as.vector(p$pred),
    se = as.vector(p$se),
    ruler = log(predict(line, data.frame(m = target))))
}
race <- do.call(rbind, lapply(60:119, forecast_from))
race <- race[!is.na(race$truth), ] # blanks are never scored
methods <- c("model", "last", "year", "ruler")
typical <- aggregate(abs(race[methods] - race$truth),
  list(ahead = race$ahead), mean)
typical[methods] <- exp(typical[methods])
round(typical[c(1, 3, 6, 12), ], 2)
```

       ahead model last year ruler
    1      1  1.20 1.23 1.82  1.59
    3      3  1.49 1.56 1.84  1.64
    6      6  1.67 1.81 1.89  1.70
    12    12  1.83 1.94 1.94  1.88

``` r
who <- c("Model", "Last month", "A year earlier", "Ruler")
curves <- data.frame(ahead = typical$ahead,
  miss = unlist(typical[methods]),
  who = factor(rep(who, each = 12), levels = who))
ggplot(curves, aes(ahead, miss, colour = who, linetype = who)) +
  geom_line(linewidth = 1) +
  geom_point(data = curves[curves$ahead %in% c(1, 12), ],
             size = 2) +
  scale_colour_manual(NULL,
    values = c("#0f7981", "#8a4b00", "#161c26", "#80868d")) +
  scale_linetype_manual(NULL,
    values = c("solid", "longdash", "dotted", "dotdash")) +
  scale_x_continuous(breaks = c(1, 3, 6, 9, 12)) +
  scale_y_continuous(limits = c(1, 2.05)) +
  labs(x = "Months ahead", y = "Typical miss (times)") +
  guides(colour = guide_legend(nrow = 2),
         linetype = guide_legend(nrow = 2))
```

{{% lectures/then %}}
Other ways to score, other contestants, other starts
{{% /lectures/then %}}
{{% /lectures/code %}}

## One year would have crowned the wrong one

Many forecasts are tested once: build on the early years, forecast the last
one. Suppose we had built on 2015 to 2022 and forecast all of 2023.

The model is off by a factor of 1.36, "a year
earlier" by 1.32, and repeating December 2022 for
twelve months by 1.15. The model comes last. A report
could stop here and recommend the doctor's pencil.

<figure id="fig-years">
<img src="figures/fig-years-1.svg" alt="Typical miss of three methods in each test year from 2020 to 2024. The lowest is same month a year earlier in 2020, the model in 2021, repeating December in 2022 and 2023, and the model narrowly in 2024. The misses run from 1.2 to 2.3 times." loading="lazy">
<figcaption>Figure 5: Five single tests, each forecasting one year. The lowest point wins.</figcaption>
</figure>

In <a href="#fig-years" class="quarto-xref">Figure 5</a> each method wins at least once. The pandemic years may have changed
who sought care and what was reported, one more way for years to differ.

{{% lectures/takeaway %}}

Test a forecast on months it has not seen, from many starting points.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
splits <- sapply(seq(60, 108, 12), function(now) {
  s <- race[race$now == now, ]
  exp(colMeans(abs(s[c("model", "last", "year")] - s$truth)))
})
colnames(splits) <- 2020:2024
round(splits, 2)
```

          2020 2021 2022 2023 2024
    model 1.46 1.53 1.45 1.36 1.62
    last  2.06 1.87 1.25 1.15 1.67
    year  1.38 2.30 2.24 1.32 2.09

``` r
who <- c("Model", "Last December", "A year earlier")
dots <- data.frame(year = rep(colnames(splits), each = 3),
  miss = as.vector(splits),
  who = factor(rep(who, 5), levels = who))
ggplot(dots, aes(year, miss, colour = who, shape = who)) +
  geom_point(size = 3.5,
             position = position_dodge(width = 0.55)) +
  scale_colour_manual(NULL,
    values = c("#0f7981", "#8a4b00", "#161c26")) +
  scale_shape_manual(NULL, values = c(16, 17, 0)) +
  scale_y_continuous(limits = c(1, 2.45)) +
  labs(x = "Year forecast", y = "Typical miss (times)") +
  guides(colour = guide_legend(nrow = 2),
         shape = guide_legend(nrow = 2))
```

{{% /lectures/code %}}

## A forecast is a range

"About 29,000" is half an answer. The model also says how far
it expects to be wrong, and so gives a range (<a href="#fig-fan" class="quarto-xref">Figure 6</a>).

<figure id="fig-fan">
<img src="figures/fig-fan-1.svg" alt="Reported cases from 2022 to 2024, then a forecast line for 2025 that starts near 29,000 in January, falls to about 9,000 by September and ends near 11,000 in December. Two shaded bands around it grow wider month by month, in proportion." loading="lazy">
<figcaption>Figure 6: The forecast for 2025, with the model’s 80% range (dark) and 95% range (light).</figcaption>
</figure>

The further ahead, the wider the range. But a range is a promise about a
recipe, as with the intervals of
[Two Honest Teams](/lectures/statistics/variation/): used again and again, it
should hold the truth 80 times in 100. The race can check that.

A month ahead, the 80% range held the truth 45 times out of 59,
or 76 in 100. Close enough. A year ahead it managed
27 out of 49: 55 in 100, where
80 had been promised. (These forecasts overlap, so they are far fewer separate
tries than they look.)

The model's range counts the surprises it expects. It does not count that its
own numbers are estimates, that it may be the wrong model, or that the future
may stop behaving like the past.[^5] One remedy is to build the range from the
misses that really happened.

{{% lectures/walkthrough id="2" %}}
What range goes with January 2025?
<!--slot-->

1.  Start from the model's forecast, 29,050.

2.  Its own 80% range goes down and up by a factor of 1.30.

    29,050 / 1.30 = 22,346

    29,050 × 1.30 = 37,765

3.  In the race, 80 in 100 of the misses a month ahead were within a factor of
    1.37. Use that instead.

    29,050 / 1.37 = 21,204

    29,050 × 1.37 = 39,799

{{% lectures/result %}}

The model says 22,000 to 38,000.
Its record says 21,000 to
40,000, a little wider.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

For December 2025 the gap between the two is large. The model says
5,600 to 21,900. To have held
80 in 100 of the year-ahead misses, the factor had to be 2.9:
about 4,000 to
32,000.

{{% lectures/code %}}

``` r
z <- qnorm(c(0.9, 0.975))
coming <- data.frame(
  day = seq(as.Date("2025-01-01"), by = "month",
            length.out = 12),
  mid = exp(as.vector(ahead$pred)) / 1000)
width <- as.vector(ahead$se)
coming$low80 <- coming$mid * exp(-z[1] * width)
coming$high80 <- coming$mid * exp(z[1] * width)
coming$low95 <- coming$mid * exp(-z[2] * width)
coming$high95 <- coming$mid * exp(z[2] * width)
ggplot(coming, aes(day)) +
  geom_ribbon(aes(ymin = low95, ymax = high95),
              fill = "#0f7981", alpha = 0.2) +
  geom_ribbon(aes(ymin = low80, ymax = high80),
              fill = "#0f7981", alpha = 0.3) +
  geom_line(data = past[past$day >= as.Date("2022-01-01"), ],
            aes(y = cases), linewidth = 0.8) +
  geom_line(aes(y = mid), colour = "#0f7981", linewidth = 1,
            linetype = "dashed") +
  expand_limits(y = 0) +
  labs(x = NULL, y = "Cases (thousands)")
```

``` r
race$in80 <- abs(race$truth - race$model) <= qnorm(0.9) * race$se
race$in95 <- abs(race$truth - race$model) <=
  qnorm(0.975) * race$se
held <- aggregate(cbind(in80, in95) ~ ahead, data = race, sum)
held$of <- as.vector(table(race$ahead))
held[c(1, 12), ]
```

       ahead in80 in95 of
    1      1   45   56 59
    12    12   27   38 49

{{% /lectures/code %}}

## What to tell the hospital

> **January 2025:** about 29,000 reported cases in the
> country. Plan for 21,000 to
> 40,000.
>
> **December 2025:** our central guess is 11,000, but anything
> from 4,000 to 32,000
> would be no great surprise. Ask us again each month.

Both ranges are meant to hold the truth about 8 times in 10, going by past
misses, and have not themselves been tested on new months. And the beds are
still missing: for those, the hospital needs its own dengue admissions, month by
month, and the same race run on them.

As for the doctor's pencil, simple guesses are hard to beat. In the M4
competition, on 100,000 series of many kinds, five of the six entries that
relied on machine learning alone were no more accurate than repeating the last
value with an allowance for the season.[^6] So make every clever forecast race
"same as last month" first.

A forecast also says nothing about *why* dengue rises. A month far above the
range is a question to take to the field, as in
[The Monday Report](/lectures/community-epidemiology/surveillance/).

{{% lectures/takeaway %}}

Give the range with the number, and check how often such ranges have held.

{{% /lectures/takeaway %}}

## What this short tour leaves out

We forecast one series from its own past. The course
[Time Series](/lectures/time-series/) goes on from here: with
[rain](/lectures/time-series/regression/), with
[all the provinces](/lectures/time-series/many/), with a level that
[drifts unseen](/lectures/time-series/state-space/) and with
[a law](/lectures/time-series/intervention/), as in
[Before and After the Rule](/lectures/community-epidemiology/evaluation/). Free online:
Hyndman and Athanasopoulos,
[*Forecasting: Principles and Practice*](https://otexts.com/fpp3/).

So, can last year tell us about next month? By itself, poorly. It tells us which
way the season usually turns, and last month tells us where we stand. A model
that uses both does a little better than "same as last month".

"You forecast months," says the doctor. "Can you do it for a life?" Most of the
people we would learn from are still alive, which is the whole difficulty:
[Most Are Still Alive](/lectures/statistics/survival/).

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0).

[^2]: Schaffer, A. L., Dobbins, T. A., & Pearson, S. A. (2021).
    Interrupted time series analysis using autoregressive integrated moving
    average (ARIMA) models: a guide for evaluating large-scale health
    interventions. *BMC Medical Research Methodology*, 21, 58.
    <https://doi.org/10.1186/s12874-021-01235-8>

[^3]: Tashman, L. J. (2000). Out-of-sample tests of forecasting accuracy:
    an analysis and review. *International Journal of Forecasting*, 16(4),
    437-450. <https://doi.org/10.1016/S0169-2070(00)00065-0>

[^4]: Hyndman, R. J., & Koehler, A. B. (2006). Another look at measures of
    forecast accuracy. *International Journal of Forecasting*, 22(4), 679-688.
    <https://doi.org/10.1016/j.ijforecast.2006.03.001>

[^5]: Hyndman, R. J., & Athanasopoulos, G. (2021). *Forecasting: Principles
    and Practice* (3rd ed.). OTexts. Section 9.8 gives the reasons why ARIMA
    ranges tend to be too narrow. <https://otexts.com/fpp3/>

[^6]: Makridakis, S., Spiliotis, E., & Assimakopoulos, V. (2018). The M4
    Competition: results, findings, conclusion and way forward. *International
    Journal of Forecasting*, 34(4), 802-808.
    <https://doi.org/10.1016/j.ijforecast.2018.06.001>
