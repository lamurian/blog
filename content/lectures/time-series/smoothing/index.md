---
title: Forgetting Slowly
description: >-
  A nurse forecasts by feel: mostly last week, a little of the week before.
  Exponential smoothing turns that into a recipe, lets past weeks of deaths in
  the United States choose the weights, and tests them on a hidden year.
date: 2021-05-01T00:00:00.000Z
weight: 50
tags:
  - time-series
  - forecasting
  - exponential-smoothing
  - r
math: true
params:
  kind: lecture
---


The models of [Two Kinds of Memory](/lectures/time-series/arima/) weigh the
past by a formula. The nurse who plans the beds does it by feel. "Mostly last
week, and a little of the week before."

The doctor is not satisfied. "And the week before that? Nothing at all?"

**How much should last week count, how much the week before, and how much the
same week last year?**

The ward's own numbers are too few to settle this. We practise on weekly
deaths in the United States, 2014 to 2019, real and final
counts.[^1] Each week stands for tens of thousands of people.

We start with deaths from cancer, about 11,400 a
week. Winter lifts them only a little and they drift very slowly, a fair first
try for the nurse's rule. Then we hide 2019. Whatever we choose, we choose on
2014 to 2018, and the hidden weeks are kept for the test.

{{% lectures/code %}}

``` r
weekly <- read.csv("../../data/weekly-deaths.csv")
weekly <- subset(weekly, year <= 2019)
weekly$ending <- as.Date(weekly$ending)
known <- subset(weekly, year <= 2018)  # to learn from
hidden <- subset(weekly, year == 2019) # kept for the test
c(known = nrow(known), hidden = nrow(hidden))
```

     known hidden 
       261     52 

``` r
round(tapply(weekly$cancer, weekly$year, mean))
```

     2014  2015  2016  2017  2018  2019 
    11350 11422 11439 11489 11494 11502 

{{% /lectures/code %}}

## Two stubborn ways to guess

Picture two colleagues. The first remembers only the newest week and says "same
again". The second forgets nothing and weighs everything equally: the guess is
the average of all the weeks so far.

<figure id="fig-stubborn">
<img src="figures/fig-stubborn-1.svg" alt="Dots of weekly cancer deaths over 2017 and 2018, mostly between 11,000 and 12,000, higher in each winter. A jagged line repeats each week one step later. A dashed line, the average of all weeks so far, is almost flat near 11,400." loading="lazy">
<figcaption>Figure 1: Deaths from cancer by week, 2017 and 2018 (dots), and the two stubborn guesses. One jumps with every chance wobble, the other hardly moves.</figcaption>
</figure>

To keep score, take each week's miss, the count minus the guess. Square the
misses, so that large ones count for more, average them and take the square
root. Call that the **typical miss**. Over 2014 to 2018 it is
208 deaths for "same again" and
227 for the long average.

One colleague chases noise, the other is slow to notice any change. The nurse
stands somewhere between.

{{% lectures/code %}}

``` r
y <- known$cancer
# guesses for each week, made from the weeks before it
last_week <- c(NA, head(y, -1))
all_so_far <- c(NA, head(cumsum(y) / seq_along(y), -1))
# the typical miss: square, average, take the root
typical <- function(miss) sqrt(mean(miss^2, na.rm = TRUE))
round(c(last_week = typical(y - last_week),
        all_so_far = typical(y - all_so_far)))
```

     last_week all_so_far 
           208        227 

``` r
since17 <- known$year >= 2017
guesses <- data.frame(ending = rep(known$ending[since17], 2),
  deaths = c(last_week[since17], all_so_far[since17]),
  guess = rep(c("Last week", "All weeks so far"),
              each = sum(since17)))
ggplot(guesses, aes(ending, deaths / 1000)) +
  geom_point(data = known[since17, ], aes(y = cancer / 1000),
             colour = "#80868d", size = 1.4) +
  geom_line(aes(colour = guess, linetype = guess),
            linewidth = 0.8) +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(NULL, values = c("longdash", "solid")) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b\n%Y") +
  labs(x = NULL, y = "Deaths a week (thousands)")
```

{{% /lectures/code %}}

## Keep one number and nudge it

Think of a jug of squash. Each week you pour some out and top the jug up from a
new bottle. The newest bottle tastes strongest, and every older one is still in
there, ever more diluted.

A forecast can work the same way. Keep one running number. When a new week
arrives, move the number part of the way towards it. We try four tenths of the
way, a share picked only to make the sums easy.

{{% lectures/walkthrough id="1" %}}
What does the rule say for the sixth week?
<!--slot-->

1.  Start with the first five weeks of 2014. Before the first there is nothing,
    so the forecast for week 2 is week 1 itself.

    11,244, 11,504, 11,496, 11,629, 11,584

2.  Week 2 came in above its forecast. Move four tenths of the way towards it.

    11,244 + 0.4 × 260 = 11,348

3.  Do the same when week 3 arrives.

    11,348 + 0.4 × 148 =
    11,407.2

4.  And for weeks 4 and 5.

    11,407.2 + 0.4 × 221.8 =
    11,495.9

    11,495.9 + 0.4 × 88.1 =
    11,531

{{% lectures/result %}}

The forecast for week 6 is 11,531 deaths. The week then brought
11,355.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(y_t\) the count in week <span class="lc-nowrap">\(t\),</span> \(\ell_t\) the running number after it
and \(\alpha\) (alpha) the share moved:

$$\ell_t = \ell_{t-1} + \alpha \, (y_t - \ell_{t-1})$$

The forecast for week \(t + 1\) is <span class="lc-nowrap">\(\ell_t\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
five <- known$cancer[1:5]
nurse <- five[1] # the forecast for week 2
for (t in 2:5) {
  nurse[t] <- nurse[t - 1] + 0.4 * (five[t] - nurse[t - 1])
}
five
```

    [1] 11244 11504 11496 11629 11584

``` r
nurse # the forecasts for weeks 2 to 6
```

    [1] 11244.00 11348.00 11407.20 11495.92 11531.15

``` r
# the same, ready made
ready <- HoltWinters(ts(five), alpha = 0.4,
                     beta = FALSE, gamma = FALSE)
as.vector(predict(ready, 1))
```

    [1] 11531.15

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is **simple exponential smoothing**. The share moved towards each new week
is the **smoothing weight**. The running number is the **level**: where the
series stands, with the jitter smoothed off. It seems to hold no history, yet
it holds all of it.

{{% lectures/walkthrough id="2" %}}
What is each past week worth in that forecast?
<!--slot-->

1.  Week 5 arrived last and was given four tenths.

    0.4

2.  Week 4 was given four tenths too. Then week 5 arrived, and only six tenths
    of what was there stayed.

    0.4 × 0.6 = 0.24

3.  Weeks 3 and 2 have been thinned more often.

    0.24 × 0.6 = 0.144

    0.144 × 0.6 = 0.0864

4.  Week 1 was the starting number, so it keeps all that is left.

    0.6 × 0.6 × 0.6 × 0.6 = 0.1296

{{% lectures/result %}}

The five shares add up to 1. Each step back, a week is worth six tenths of the
week after it.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
share <- c(0.4 * 0.6^(0:3), 0.6^4) # weeks 5, 4, 3, 2 and 1
round(share, 4)
```

    [1] 0.4000 0.2400 0.1440 0.0864 0.1296

``` r
sum(share)
```

    [1] 1

``` r
sum(share * rev(five))
```

    [1] 11531.15

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So the doctor has an answer: the week before that counts too, only less. The
shares shrink by the same factor at each step, which is the "exponential" in
the name. The weight decides how fast they shrink (<a href="#fig-weights" class="quarto-xref">Figure 2</a>).

<figure id="fig-weights">
<img src="figures/fig-weights-1.svg" alt="Three bar charts of the share of the forecast given to the weeks 1 to 12 steps back. With weight 0.1 the bars start low and shrink very gently. With weight 0.4 the first bar is four tenths and the bars are tiny after about eight weeks. With weight 0.8 nearly everything is in the first bar." loading="lazy">
<figcaption>Figure 2: The share of a forecast that comes from each earlier week, for three smoothing weights. A large weight forgets fast, a small one slowly.</figcaption>
</figure>

With a weight of 0.1, the newest five weeks supply only 41% of
the forecast. With 0.8 they supply nearly all of it. A weight of 1 is the first
colleague, who remembers one week.

{{% lectures/deeper %}}
The recipe written out, and where it starts
<!--slot-->

Unrolled, the running number after \(n\) weeks is

$$\begin{aligned}
\ell_n = {} & \alpha \sum_{j=0}^{n-2} (1-\alpha)^j \, y_{n-j} \\
 & {} + (1-\alpha)^{n-1} \, y_1
\end{aligned}$$

The shares add to one. The share of the newest \(k\) weeks is
<span class="lc-nowrap">\(1 - (1-\alpha)^k\).</span> Shares halve every
\(\log 0.5 / \log(1-\alpha)\) steps.

A recipe that leans on its past needs a past to start from, the **starting
value** <span class="lc-nowrap">\(\ell_1\).</span> `HoltWinters` takes the first count, as we did. One may
instead estimate it along with the weight, or use the average of the first few
weeks. With a long series and a weight that is not tiny, the choice fades
away: after 52 weeks at a weight of 0.4, the start holds a share of
<span class="lc-nowrap">\(0.6^{51}\).</span> With short series and small weights it matters.

The weight is chosen by trying values and keeping the one whose **one-step**
forecasts, each made for the week just ahead, have the smallest sum of squared
misses. `HoltWinters` searches between 0 and 1.

{{% /lectures/deeper %}}

The rule is built. Four tenths, though, came from nowhere.

{{% lectures/code %}}

``` r
kinds <- paste("Weight", c(0.1, 0.4, 0.8))
fades <- data.frame(back = rep(1:12, 3),
  share = c(sapply(c(0.1, 0.4, 0.8),
                   function(a) a * (1 - a)^(0:11))),
  weight = factor(rep(kinds, each = 12), levels = kinds))
ggplot(fades, aes(back, share)) +
  geom_col(width = 0.7, colour = NA) +
  facet_wrap(~weight, ncol = 1) +
  scale_x_continuous(breaks = c(1, 3, 6, 9, 12)) +
  scale_y_continuous(breaks = c(0, 0.4, 0.8)) +
  labs(x = "Weeks back", y = "Share of the forecast")
```

{{% /lectures/code %}}

## Let the past choose the weight

Instead of feeling for the weight, try every one. Walk through 2014 to 2018,
forecast each week from the weeks before it, and keep the weight with the
smallest typical miss.

<figure id="fig-choose">
<img src="figures/fig-choose-1.svg" alt="A curve of typical miss against smoothing weight from 0 to 1. It falls steeply from 226 deaths, has a broad flat bottom between about 0.3 and 0.5 near 174, and rises to 208 at a weight of 1." loading="lazy">
<figcaption>Figure 3: Deaths from cancer, 2014 to 2018: the typical miss for each smoothing weight. The lowest point is at 0.38.</figcaption>
</figure>
{{% lectures/keynumber %}}
38%
<!--slot-->

of the forecast for next week's cancer deaths should come from the newest week.

{{% /lectures/keynumber %}}

The week before then gets 24%, and the one before that
15%. "Mostly last week" was too much. The bottom of
the curve in <a href="#fig-choose" class="quarto-xref">Figure 3</a> is flat, though: plausible weights run from
0.29 to 0.47 (a 95% confidence interval).

Why neither all nor almost nothing? Think of each week's count as a level that
wanders slowly, plus a jolt that is gone by the next week. If the level hardly
moves and the jolts are large, average many weeks. If the level wanders far and
the jolts are small, trust the newest one. For a series built in just this way,
fading weights give the best forecast.[^2] The rule also belongs to
the [ARIMA](/lectures/time-series/arima/) models, which predict a series from
its own past values and surprises.

Now fix the weight, and forecast each week of 2019 one week ahead.

The smoothed forecast typically misses by 140 deaths,
"same again" by 157 and the long average by
192. The nurse's idea wins. Its margin over "same
again" is modest and, judged on one year, could be anything from
−8 to 35 deaths, so it
might even be nothing.

A forecast should also say how far out it may be. Standing at the end of 2018,
the rule says 11,610 cancer deaths for the first week of 2019, with a
95% range of 11,270 to 11,950. For the
last week of 2019 it says 11,610 again, having learnt nothing new, but
the range widens to 10,620 to 12,600.
The ranges assume that the future behaves like the past. Judging whether they
keep their promise is the business of the next chapter.

{{% lectures/deeper %}}
The same forecast as an ARIMA model, and the range
<!--slot-->

An ARIMA\((0,1,1)\) model says that the **change** from one week to the next is
a fresh surprise \(e_t\) plus a multiple \(\theta\) of the surprise before:

$$y_t - y_{t-1} = e_t + \theta \, e_{t-1}$$

Its one-step forecast is <span class="lc-nowrap">\(\hat{y}_{t+1} = y_t + \theta \, e_t\).</span> The surprise
is the miss, <span class="lc-nowrap">\(e_t = y_t - \hat{y}_t\).</span> Put that in:

$$\hat{y}_{t+1} = (1 + \theta) \, y_t - \theta \, \hat{y}_t$$

This is smoothing with <span class="lc-nowrap">\(\alpha = 1 + \theta\).</span> (`arima` writes the sign of
\(\theta\) as above. Some books write a minus, and then
<span class="lc-nowrap">\(\alpha = 1 - \theta\).)</span>

Fitting by likelihood gives <span class="lc-nowrap">\(\theta = -0.62\),</span> a weight of
0.378 against 0.383 from the squared misses. With the
same weight the two forecasts are
11,611.4 and
11,611.4. The interval for the
weight above is the one for <span class="lc-nowrap">\(1 + \theta\).</span>

The same model gives the range. An error now shifts the level by \(\alpha\)
times its size, and the shift stays, so \(h\) weeks ahead the variance is

$$\sigma^2 \left[ 1 + (h - 1) \, \alpha^2 \right]$$

where \(\sigma\) is the typical one-step miss. It takes the misses to have no
memory, a steady spread and, for the 95% figure, roughly a bell shape.

The misses show little memory (autocorrelation
−0.04 one week apart). If they had none, a
total as large as the Ljung-Box one would turn up in about
23
series in 100, so we see no reason to reject that. The middle 95 in 100 run
from −1.96 to
1.98 typical misses,
close to the −1.96 and 1.96 of a bell curve. Neither this range nor the one
from `predict` allows for \(\alpha\) being only estimated.
[The Level Nobody Sees](/lectures/time-series/state-space/) follows the level
idea further.

{{% lectures/code %}}

``` r
c(theta = theta, weight = 1 + theta, smoothing = best)
```

         theta     weight  smoothing 
    -0.6215282  0.3784718  0.3834279 

``` r
rbind(
  arima = predict(walk, 1)$pred[1],
  smoothing = tail(smooth(known$cancer, 1 + theta), 1))
```

                  [,1]
    arima     11611.37
    smoothing 11611.37

``` r
miss <- known$cancer - head(smooth(known$cancer, best), -1)
miss <- miss[-1]
round(acf(miss, lag.max = 4, plot = FALSE)$acf[-1], 2)
```

    [1] -0.04  0.01  0.05  0.07

``` r
Box.test(miss, lag = 20, type = "Ljung-Box", fitdf = 1)
```

        Box-Ljung test

    data:  miss
    X-squared = 23.075, df = 19, p-value = 0.234

``` r
round(quantile(miss, c(0.025, 0.975)) /
        miss_at(best, known$cancer), 2)
```

     2.5% 97.5% 
    -1.96  1.98 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# forecasts for weeks 1 to n + 1; week 1 has none
smooth <- function(y, a) {
  f <- y[1]
  for (t in seq_along(y)[-1]) {
    f[t] <- f[t - 1] + a * (y[t] - f[t - 1])
  }
  c(NA, f)
}
miss_at <- function(a, y) typical(y - head(smooth(y, a), -1))
weights <- seq(0.02, 1, by = 0.02)
curve <- sapply(weights, miss_at, y = known$cancer)
fit <- HoltWinters(ts(known$cancer),
                   beta = FALSE, gamma = FALSE)
best <- fit$alpha
c(weight = best, miss = miss_at(best, known$cancer))
```

         weight        miss 
      0.3834279 173.9219348 

``` r
walk <- arima(known$cancer, order = c(0, 1, 1), method = "ML")
theta <- coef(walk)[["ma1"]]
range_best <- 1 + theta +
  c(-1.96, 1.96) * sqrt(walk$var.coef[1])
round(c(from_arima = 1 + theta, low = range_best[1],
        high = range_best[2]), 2)
```

    from_arima        low       high 
          0.38       0.29       0.47 

``` r
ggplot(data.frame(weight = weights, miss = curve),
       aes(weight, miss)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = data.frame(weight = best,
               miss = miss_at(best, known$cancer)), size = 3) +
  annotate("text", x = best, y = 182, vjust = 0,
           label = paste("best:", two(best))) +
  expand_limits(y = c(165, 230)) +
  labs(x = "Smoothing weight", y = "Typical miss (deaths)")
```

``` r
all_weeks <- weekly$cancer
in_2019 <- function(f) tail(f, nrow(hidden))
faded <- in_2019(head(smooth(all_weeks, best), -1))
again <- in_2019(c(NA, head(all_weeks, -1)))
long <- in_2019(c(NA, head(cumsum(all_weeks) /
                           seq_along(all_weeks), -1)))
test_c <- c(
  faded = typical(hidden$cancer - faded),
  last_week = typical(hidden$cancer - again),
  all_so_far = typical(hidden$cancer - long))
round(test_c)
```

         faded  last_week all_so_far 
           140        157        192 

``` r
# blocks of 4 weeks, drawn again and again
set.seed(5)
edge <- replicate(5000, {
  i <- rep(sample(49, 13, replace = TRUE), each = 4) + 0:3
  typical(hidden$cancer[i] - again[i]) -
    typical(hidden$cancer[i] - faded[i])
})
round(quantile(edge, c(0.025, 0.975)))
```

     2.5% 97.5% 
       -8    35 

``` r
level <- tail(smooth(known$cancer, best), 1)
spread <- miss_at(best, known$cancer)
h <- c(1, 52) # weeks ahead
half <- qnorm(0.975) * spread * sqrt(1 + (h - 1) * best^2)
round(data.frame(weeks_ahead = h, forecast = level,
                 low = level - half, high = level + half))
```

      weeks_ahead forecast   low  high
    1           1    11610 11269 11951
    2          52    11610 10617 12604

{{% lectures/then %}}
The same forecast as an ARIMA model, and the range
{{% /lectures/then %}}
{{% /lectures/code %}}

## All deaths ask for more than everything

Now give the rule the deaths from all causes, which [rise every winter and fall
every summer](/lectures/time-series/decomposition/), and let the past choose
again.

The answer is a weight of 1.10: more than everything. In words, take
the newest week and add a tenth of the miss just made on top. If the weight may
not go beyond 1, it stops at 1.00, which is "same again".

<figure id="fig-lag">
<img src="figures/fig-lag-1.svg" alt="Weekly deaths from September 2017 to April 2018 as dots, rising from about 51,000 to a peak near 67,500 in January and falling again. The smoothed forecast is a line that stays below the dots all the way up and above them on the way down." loading="lazy">
<figcaption>Figure 4: All deaths in the winter of 2017 to 2018, with forecasts one week ahead at the cancer weight, 0.38. While counts climb, the rule trails below them.</figcaption>
</figure>

<a href="#fig-lag" class="quarto-xref">Figure 4</a> shows why. An average of the past looks backwards. When counts climb
week after week, it stays behind them: here it fell short in
every one of the 15 weeks
from October to mid January. To catch up, the best single weight drops all memory
and then leans forward. The rule remembers only one thing, a level, and this
series has more going on.

{{% lectures/code %}}

``` r
over <- optimize(miss_at, c(0, 1.6), y = known$all)$minimum
capped <- HoltWinters(ts(known$all),
                      beta = FALSE, gamma = FALSE)$alpha
round(c(best = over, kept_to_one = capped), 2)
```

           best kept_to_one 
            1.1         1.0 

``` r
winter <- known$ending >= as.Date("2017-09-01") &
  known$ending <= as.Date("2018-04-30")
slow <- head(smooth(known$all, best), -1)
ggplot(known[winter, ], aes(ending)) +
  geom_point(aes(y = all / 1000), colour = "#80868d", size = 2) +
  geom_line(aes(y = slow[winter] / 1000), colour = "#8a4b00",
            linewidth = 1) +
  annotate("text", x = as.Date("2017-09-01"), y = 66, hjust = 0,
           label = "line: forecast\ndots: what happened",
           lineheight = 0.9) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b\n%Y") +
  labs(x = NULL, y = "Deaths a week (thousands)")
```

{{% /lectures/code %}}

## Remember a slope and a season too

So give the rule more running numbers, each nudged towards each new week with a
weight of its own.

The first addition is a **slope**: how much the level changes from week to
week. The forecast is the level plus the slope times the number of weeks ahead.
This is **Holt's method**.[^3] A slope taken at face value goes on for ever,
so a **damped** version lets it fade as we look further.[^4]

The second is a **season**: for each week of the year, how far that week
usually stands above or below the level. Level, slope and season make the
**Holt--Winters** method.[^5]

The past chose a weight of 0.76 for the level,
0.00 for the slope and 1.00 for the season. So
the slope keeps its starting value, and last year's shape counts fully, earlier
years not at all.

{{% lectures/walkthrough id="3" %}}
What does Holt--Winters say for the first week of 2019?
<!--slot-->

1.  Start from the level at the end of 2018.

    50,591 deaths

2.  Add one week of slope.

    50,591 + 34 = 50,625

3.  Add what the first week of a year has on top of the level.

    50,625 + 9,913 =
    60,538

{{% lectures/result %}}

The forecast is 60,538 deaths. The week brought
58,305.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
now <- hw$coefficients[["a"]]
rise <- hw$coefficients[["b"]]
first_week <- hw$coefficients[["s1"]]
round(c(now, rise, first_week, sum = now + rise + first_week))
```

                        sum 
    50591    34  9913 60538 

``` r
hidden$all[1]
```

    [1] 58305

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

These recipes are one family, named by how the **errors** enter and by the kind
of **trend** and **season**.[^6]

{{% lectures/deeper %}}
The equations, and the family
<!--slot-->

With a season of \(m\) steps, level <span class="lc-nowrap">\(\ell\),</span> slope <span class="lc-nowrap">\(b\),</span> season <span class="lc-nowrap">\(s\),</span> weights
\(\alpha, \beta, \gamma\) and damping \(\phi\) (equal to 1 for no damping), the
additive method is

$$\hat{y}_t = \ell_{t-1} + \phi \, b_{t-1} + s_{t-m}$$

$$\begin{aligned}
\ell_t = {} & \alpha (y_t - s_{t-m}) \\
 & {} + (1-\alpha)(\ell_{t-1} + \phi b_{t-1})
\end{aligned}$$

$$b_t = \beta (\ell_t - \ell_{t-1}) + (1-\beta) \, \phi \, b_{t-1}$$

$$s_t = \gamma (y_t - \ell_t) + (1-\gamma) \, s_{t-m}$$

This is how `HoltWinters` updates the season. Some books use
\(y_t - \ell_{t-1} - b_{t-1}\) instead. Leave out \(s\) for Holt's method, and
\(b\) as well for simple smoothing. Base R has no damped trend, so we write it
out, with \(\phi\) kept between 0.8 and 0.98, as Hyndman and Athanasopoulos
suggest.[^7]

The damping lands on its lower limit, 0.80: these data want the slope
to fade quickly. The starting guesses given in
`optim.start` only spare the search a warning.

**Error, trend, season** (ETS) adds a statistical model under each recipe.
In the textbook's version, trends can be none, additive or damped, seasons
none, additive or multiplying, and errors additive or multiplying: 18
models. The model gives a
likelihood, so that members can be compared by AIC, and it gives
ranges. Use a multiplying season when the swing grows with the level.
The `HoltWinters` option is `seasonal = "multiplicative"`.

{{% lectures/code %}}

``` r
with_slope <- function(y, a, b, damp) {
  level <- y[2]
  slope <- y[2] - y[1]
  one <- rep(NA, length(y))
  for (t in 3:length(y)) {
    one[t] <- level + damp * slope
    old <- level
    level <- a * y[t] + (1 - a) * one[t]
    slope <- b * (level - old) + (1 - b) * damp * slope
  }
  list(one = one, level = level, slope = slope)
}
sq <- function(p) {
  f <- with_slope(known$all, p[1], p[2], p[3])$one
  sum((known$all - f)^2, na.rm = TRUE)
}
d <- optim(c(0.9, 0.2, 0.9), sq, method = "L-BFGS-B",
  lower = c(0, 0, 0.8), upper = c(1, 1, 0.98))$par
round(c(level = d[1], slope = d[2], damping = d[3]), 2)
```

      level   slope damping 
       0.94    0.27    0.80 

``` r
holt <- HoltWinters(ts(known$all), gamma = FALSE,
  optim.start = c(alpha = 0.9, beta = 0.25))
round(c(level = holt$alpha[[1]], slope = holt$beta[[1]]), 2)
```

    level slope 
     0.99  0.24 

``` r
# check: with no damping, our function gives Holt's numbers
check <- with_slope(known$all, holt$alpha, holt$beta, 1)
c(ours = check$level, theirs = holt$coefficients[["a"]])
```

    ours.alpha     theirs 
      56035.02   56035.02 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Three memories should beat one.

{{% lectures/code %}}

``` r
yearly <- ts(known$all, frequency = 52) # a season of 52 weeks
hw <- HoltWinters(yearly)
round(c(level = hw$alpha[[1]], slope = hw$beta[[1]],
        season = hw$gamma[[1]]), 2)
```

     level  slope season 
      0.76   0.00   1.00 

``` r
round(hw$coefficients[c("a", "b", "s1")])
```

        a     b    s1 
    50591    34  9913 

{{% lectures/then %}}
What does Holt--Winters say for the first week of 2019?
{{% /lectures/then %}}
{{% lectures/then %}}
The equations, and the family
{{% /lectures/then %}}
{{% /lectures/code %}}

## Open the hidden year

Two tests use 2019, which none of the choices has seen. In the first, each
recipe forecasts one week ahead all year, its weights frozen. In the second, it
stands at the end of 2018 and forecasts the whole year at once.

{{% lectures/table id="tbl-test" %}}

<div class="table-scroll">

| Recipe                 | One week ahead | Whole year |
|:-----------------------|---------------:|-----------:|
| Same again (last week) |            687 |      2,890 |
| Same week last year    |          2,412 |      2,412 |
| Level only, weight 1.1 |            692 |      2,868 |
| Level and slope        |            678 |      7,353 |
| Level and fading slope |            669 |      2,933 |
| Holt-Winters           |            814 |      3,618 |

</div>

<!--slot-->
Table 1: Typical miss in deaths a week over 2019, all causes. Smaller is better.
{{% /lectures/table %}}

<a href="#tbl-test" class="quarto-xref">Table 1</a> is humbling. One week ahead, "same again" is very hard to
beat: the two recipes with a slope come in under it by only
17 deaths at most, and Holt--Winters
does worse. A whole year ahead, the winner is "same week last
year", which needs no weights at all.

<figure id="fig-year">
<img src="figures/fig-year-1.svg" alt="Weekly deaths over 2019 as dots, near 58,000 in winter and 52,000 in summer. A line repeating 2018 follows them closely except in the first weeks, where it is far above. The Holt–Winters line has a similar shape but lies several thousand below the dots for most of the year. A dotted line, level and slope, climbs steadily from about 56,000 to 65,000." loading="lazy">
<figcaption>Figure 5: Forecasts of all of 2019 made at the end of 2018. A slope carried for a year runs away, and Holt–Winters runs low.</figcaption>
</figure>

Holt's method carried the rise of late December on for 52 weeks, straight
through the summer (<a href="#fig-year" class="quarto-xref">Figure 5</a>).

Holt--Winters is subtler. Its forecast has the shape of 2018, set on the level
of the latest weeks. In December 2017, as the heaviest winter of these six
years set in, deaths had shot up from 54,762 to
61,093 in four weeks. In December 2018 they rose only from
55,064 to 56,030. The method expected last
year's rise, did not get it, and concluded that the level had sunk, to
50,591. So the forecast for 2019 ran too low, on
average by 3,300 deaths a week.

Is it a poor recipe, then? Stand four weeks earlier, at the start of December
2018, and forecast the next 52 weeks again.

Now Holt--Winters typically misses by 1,565 deaths, and "same week
last year" by 2,512. Over 14 starting weeks, one
every four weeks from the end of 2017, Holt--Winters came closer in 11.
The forecast years overlap, so these are far from 14 separate
trials, but the verdict plainly depends on where we stood.

{{% lectures/takeaway %}}

A forecast tested from one starting week has been tested once.

{{% /lectures/takeaway %}}

[Same as Last Year?](/lectures/statistics/time/) makes this a habit: move the
starting point along and average, a **rolling origin**.

{{% lectures/deeper %}}
Starting values, long seasons, and other traps
<!--slot-->

Holt--Winters must start somewhere. `HoltWinters` takes its first level, slope
and season from the first two years. Here is the same method, fitted without
2014, the year with 53 weekly reports. That changes the starting values, and
also the weeks that choose the weights.

The miss over 2019 drops from 3,618 to
627. We found this after looking
at the hidden weeks, so it is no reason to prefer the second fit. It is a
warning. With five years, each week of the year has only a handful of examples,
and 52 seasonal values have to be started from very little.

A year holds 52.18 weeks on average, so a season of 52 slips. Hyndman and
Athanasopoulos note (section 13.1) that most methods do not handle so long a
season efficiently, and suggest removing the season first, for example with
STL, and forecasting what is left. Removing it needs its own care: a
season learnt partly from the winter of 2017 to 2018 carries that winter along.

Other points for an analyst. Fill no blank with a zero: `HoltWinters` does not
accept gaps, and whatever fills them must use only the past. Report which
starting values were used. And choose weights on one stretch, score on
another.

{{% lectures/code %}}

``` r
since15 <- ts(known$all[known$year >= 2015], frequency = 52)
later <- HoltWinters(since15)
typical(hidden$all - predict(later, 52))
```

    [1] 626.5517

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
m <- nrow(known)
level_one <- head(smooth(weekly$all, over), -1)
slope_one <- with_slope(weekly$all, holt$alpha, holt$beta, 1)$one
damp_one <- with_slope(weekly$all, d[1], d[2], d[3])$one
season_one <- HoltWinters(ts(weekly$all, frequency = 52),
  alpha = hw$alpha, beta = hw$beta, gamma = hw$gamma)$fitted
week_ahead <- list(
  in_2019(c(NA, head(weekly$all, -1))),
  weekly$all[m - 52 + 1:52],
  in_2019(level_one), in_2019(slope_one), in_2019(damp_one),
  in_2019(season_one[, "xhat"]))
damped <- with_slope(known$all, d[1], d[2], d[3])
year_ahead <- list(
  rep(known$all[m], 52),
  tail(known$all, 52),
  rep(tail(smooth(known$all, over), 1), 52),
  as.vector(predict(holt, 52)),
  damped$level + cumsum(d[3]^(1:52)) * damped$slope,
  as.vector(predict(hw, 52)))
score <- function(f) typical(hidden$all - f)
results <- data.frame(
  recipe = c("Same again (last week)", "Same week last year",
             paste("Level only, weight", round(over, 1)),
             "Level and slope",
             "Level and fading slope", "Holt-Winters"),
  week = sapply(week_ahead, score),
  year = sapply(year_ahead, score))
print(results, digits = 4)
```

                      recipe   week year
    1 Same again (last week)  686.8 2890
    2    Same week last year 2412.4 2412
    3 Level only, weight 1.1  692.2 2868
    4        Level and slope  678.1 7353
    5 Level and fading slope  669.4 2933
    6           Holt-Winters  813.7 3618

``` r
names3 <- c("Same week 2018", "Holt\u2013Winters",
            "Level and slope")
forecasts <- data.frame(ending = rep(hidden$ending, 3),
  deaths = unlist(year_ahead[c(2, 6, 4)]),
  recipe = factor(rep(names3, each = 52), levels = names3))
ggplot(forecasts, aes(ending, deaths / 1000)) +
  geom_point(data = hidden, aes(y = all / 1000),
             colour = "#80868d", size = 1.6) +
  geom_line(aes(colour = recipe, linetype = recipe),
            linewidth = 0.9) +
  scale_colour_manual(NULL,
    values = c("#0f7981", "#8a4b00", "#161c26")) +
  scale_linetype_manual(NULL,
    values = c("longdash", "solid", "11")) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b") +
  labs(x = "2019", y = "Deaths a week (thousands)") +
  guides(colour = guide_legend(nrow = 2),
         linetype = guide_legend(nrow = 2))
```

``` r
from <- function(o) { # stand after week o, look 52 ahead
  z <- ts(weekly$all[1:o], frequency = 52)
  f <- predict(HoltWinters(z), 52)
  t <- weekly$all[o + 1:52]
  c(holt_winters = typical(t - f),
    last_year = typical(t - weekly$all[o + 1:52 - 52]))
}
starts <- seq(m - 52, m, by = 4)
trials <- sapply(starts, from)
colnames(trials) <- format(weekly$ending[starts])
round(t(trials))
```

               holt_winters last_year
    2017-12-30         1804      1970
    2018-01-27         4459      2310
    2018-02-24         2057      2332
    2018-03-24         1985      2356
    2018-04-21         2394      2370
    2018-05-19         1667      2393
    2018-06-16         2067      2443
    2018-07-14         2041      2452
    2018-08-11         2097      2461
    2018-09-08         1759      2470
    2018-10-06         1728      2481
    2018-11-03         2053      2487
    2018-12-01         1565      2512
    2018-12-29         3618      2412

``` r
wins <- sum(trials[1, ] < trials[2, ])
```

{{% lectures/then %}}
Starting values, long seasons, and other traps
{{% /lectures/then %}}
{{% /lectures/code %}}

## Which recipe for the ward

The nurse was right that recent weeks should count more, and that older ones
should fade rather than vanish. How fast depends on the series.

- A level that drifts slowly, like cancer deaths: simple smoothing, about
  38% on the newest week and 24% on the one
  before.
- A strong season, a week ahead: the newest week carries nearly all.
- A strong season, a year ahead: the same week last year matters most.
- A steady climb: add a slope, and damp it if you look far.

In every case a simple guess is the bar to clear. These weights belong to national counts of deaths. A ward is smaller and
noisier, so let the ward's own past choose its weight. None of this says why deaths
rose or fell.

Every recipe here gave a number, and one gave a range. How sure is it, and who
checks? That is the next chapter,
[Seventy Per Cent Sure](/lectures/time-series/scoring/).

[^1]: National Center for Health Statistics. Weekly counts of deaths by
    state and select causes, 2014-2019, final counts by the week in which the
    deaths occurred. Public domain, <https://data.cdc.gov/d/3yf8-kanr>.

[^2]: Muth, J. F. (1960). Optimal properties of exponentially weighted
    forecasts. *Journal of the American Statistical Association*, 55(290),
    299-306. <https://doi.org/10.1080/01621459.1960.10482064>

[^3]: Holt, C. C. (2004). Forecasting seasonals and trends by exponentially
    weighted moving averages. *International Journal of Forecasting*, 20(1),
    5-10. <https://doi.org/10.1016/j.ijforecast.2003.09.015>. A reprint of work
    from 1957.

[^4]: Gardner, E. S., & McKenzie, E. (1985). Forecasting trends in time
    series. *Management Science*, 31(10), 1237-1246.
    <https://doi.org/10.1287/mnsc.31.10.1237>

[^5]: Winters, P. R. (1960). Forecasting sales by exponentially weighted
    moving averages. *Management Science*, 6(3), 324-342.
    <https://doi.org/10.1287/mnsc.6.3.324>

[^6]: Hyndman, R. J., Koehler, A. B., Snyder, R. D., & Grose, S. (2002). A
    state space framework for automatic forecasting using exponential smoothing
    methods. *International Journal of Forecasting*, 18(3), 439-454.
    <https://doi.org/10.1016/S0169-2070(01)00110-8>

[^7]: Further reading: Hyndman, R. J., & Athanasopoulos, G. (2021).
    *Forecasting: Principles and Practice* (3rd ed.). OTexts. Chapter 8 treats
    exponential smoothing, section 13.1 weekly data:
    <https://otexts.com/fpp3/>.
