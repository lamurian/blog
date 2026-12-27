---
title: The Drunkard's Walk
description: >-
  Two lines rise together, and both were made by tossing a coin. Why wandering
  series so often seem to be linked, how taking their steps cures it, and what
  the tests for a trend or a walk can and cannot tell.
date: 2021-04-17T00:00:00.000Z
weight: 30
tags:
  - time-series
  - random-walk
  - stationarity
  - simulation
  - r
math: true
params:
  kind: lecture
---


Taking [a line apart](/lectures/time-series/decomposition/) can leave a rest that
still wanders. Is it going anywhere, or only walking? As you wonder, the doctor
hands you a sheet with two lines, climbing and stumbling together. "Where one
goes, the other goes," says the doctor. "Which of them drives the other?"

The statistician confesses. The lines are **simulated**, a trap set that
morning. Each comes from its own coin, tossed a hundred times by a
computer: heads is one step up, tails one step down. The two coins never met.

<figure id="fig-two">
<img src="figures/fig-two-1.svg" alt="Two jagged lines over 100 coin tosses. Both start near zero and drift upwards together, one ending at 14 and the other at 18, rising and dipping at similar times." loading="lazy">
<figcaption>Figure 1: Two simulated lines, each made by its own coin. Their correlation is 0.93.</figcaption>
</figure>

The [correlation](/lectures/biostatistics/cor/) of the two lines in <a href="#fig-two" class="quarto-xref">Figure 1</a> is
0.93, where 1 would mean perfect step along a straight
line. The trap had help: pair after pair was tossed until one looked this good,
number 38. Still, **when do two series that move
together have nothing to do with each other?** And how do we tell a trend from
mere wandering?

{{% lectures/code %}}

``` r
set.seed(4)
toss <- function(n) sample(c(-1, 1), n, replace = TRUE)
tries <- 0
repeat {
  a <- toss(100) # two coins, tossed apart
  b <- toss(100)
  tries <- tries + 1
  if (cor(cumsum(a), cumsum(b)) > 0.9) break
}
first <- cumsum(a)
second <- cumsum(b)
c(pair = tries, r = round(cor(first, second), 2))
```

     pair     r 
    38.00  0.93 

``` r
two_lines <- data.frame(toss = rep(1:100, 2),
  height = c(first, second),
  coin = rep(c("First coin", "Second coin"), each = 100))
ggplot(two_lines, aes(toss, height, colour = coin,
                      linetype = coin)) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(NULL, values = c("solid", "longdash")) +
  labs(x = "Toss", y = "Steps above the start")
```

{{% /lectures/code %}}

## A walker who forgets where he was going

Picture someone who has had far too much to drink, setting out from a lamp post.
Each step goes left or right, whatever the last one did. We wish him a safe way
home. Where is he likely to be?

His steps are like the tosses: fresh surprises, each with the same odds and no
memory of the one before. Such a series is called **white noise**. His position
is something else. It is where he stood a moment ago, plus one more surprise. A
series built by adding up surprises is a **random walk**.

{{% lectures/walkthrough id="1" %}}
How far does a walker get in four steps?
<!--slot-->

1.  Four tosses can fall in 16 ways, all equally likely. Count where
    the walker ends.

    −4 once, −2 four times, 0 six times, +2 four times, +4 once

2.  Left and right would cancel, so square each distance, and average over the
    16 ways.

    (16 + 4 × 4 + 6 × 0 + 4 × 4 + 16) / 16 = 4

3.  Take the square root, to get back to steps.

    √4 = 2

{{% lectures/result %}}

The typical distance after four steps is 2 steps. The
average squared distance, 4, equals the number of steps taken.

{{% /lectures/result %}}
{{% lectures/formula %}}

After \(t\) steps of length 1 the position is <span class="lc-nowrap">\(y_t\),</span> and

$$\text{average of } y_t^2 = t$$

so the typical distance from the start is <span class="lc-nowrap">\(\sqrt{t}\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
ways <- expand.grid(rep(list(c(-1, 1)), 4)) # every way to fall
end <- rowSums(ways)
table(end)
```

    end
    -4 -2  0  2  4 
     1  4  6  4  1 

``` r
mean(end^2)
```

    [1] 4

``` r
sqrt(mean(end^2))
```

    [1] 2

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

After a hundred steps the typical distance is ten. Let 200 walkers set out.

<figure id="fig-walkers">
<img src="figures/fig-walkers-1.svg" alt="Two panels over 100 tosses. In the upper one, dots at plus one and minus one are scattered evenly from left to right. In the lower one, 200 faint paths start at zero and fan out into a widening funnel, between dashed curves that reach plus and minus 20 at toss 100." loading="lazy">
<figcaption>Figure 2: Above, the steps of one walker: the same picture from start to finish. Below, 200 simulated walkers: the crowd keeps spreading. At toss 100, 98 in 100 are between the dashed lines.</figcaption>
</figure>

The upper panel of <a href="#fig-walkers" class="quarto-xref">Figure 2</a> looks alike wherever you cut it: the same
level, the same spread, the same lack of memory. A series whose rules do not
change with time is called **stationary**. The crowd below is not: the later
you look, the further it may be.

A coin weighted towards heads makes the walker climb on average. That is a
**walk with drift**.

{{% lectures/deeper %}}
Noise, walks and drift written out
<!--slot-->

Write \(e_t\) for the surprise at time <span class="lc-nowrap">\(t\):</span> mean 0, variance <span class="lc-nowrap">\(\sigma^2\),</span> and
no correlation with other surprises. That is white noise. A random walk adds
them up:

$$y_t = y_{t-1} + e_t$$

so, starting at 0, \(y_t = e_1 + \dots + e_t\) and
<span class="lc-nowrap">\(\operatorname{Var}(y_t) = t \sigma^2\).</span> A walk with drift \(c\) is

$$y_t = c + y_{t-1} + e_t$$

with mean \(ct\) and the same variance. A series is (weakly) **stationary** when
its mean and variance do not depend on <span class="lc-nowrap">\(t\),</span> and the covariance of \(y_t\) and
\(y_{t-k}\) depends only on <span class="lc-nowrap">\(k\).</span> Between noise and walk lies
<span class="lc-nowrap">\(y_t = \phi \, y_{t-1} + e_t\).</span> With \(|\phi| < 1\) each surprise fades and the
series can be stationary, with variance <span class="lc-nowrap">\(\sigma^2 / (1 - \phi^2)\).</span> With
\(\phi = 1\) nothing fades. This case is called a **unit root**.

In the simulation the standard deviation of the positions is
5.6 after 25 steps and 10.6 after
100, close to the square roots, 5 and 10.

{{% lectures/code %}}

``` r
c(at_25 = sd(many[25, ]), at_100 = sd(many[100, ]))
```

        at_25    at_100 
     5.557592 10.648802 

``` r
mean(abs(many[100, ]) <= 2 * sqrt(100))
```

    [1] 0.98

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(2)
many <- replicate(200, cumsum(toss(100)))
kinds <- c("The steps of one walker", "Where 200 walkers are")
paths <- data.frame(toss = rep(1:100, 200), height = c(many),
  walker = rep(1:200, each = 100), what = kinds[2])
steps <- data.frame(toss = 1:100, height = diff(c(0, many[, 1])),
  walker = 1, what = kinds[1])
edge <- data.frame(toss = rep(1:100, 2), walker = 0,
  height = c(2 * sqrt(1:100), -2 * sqrt(1:100)),
  side = rep(1:2, each = 100), what = kinds[2])
ggplot(paths, aes(toss, height, group = walker)) +
  geom_line(colour = "#0f7981", alpha = 0.12, linewidth = 0.4) +
  geom_line(data = edge, aes(group = side), linetype = "dashed",
            linewidth = 0.7) +
  geom_point(data = steps, colour = "#8a4b00", size = 1.2) +
  facet_wrap(~factor(what, levels = kinds), ncol = 1,
             scales = "free_y") +
  labs(x = "Toss", y = "Steps")
```

{{% lectures/then %}}
Noise, walks and drift written out
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two walks find each other

Is our pair a freak? We let the computer make a thousand more, and correlate
each.

A textbook test offers a line. If two things have nothing to do with each
other, and each value is a fresh draw, then with a hundred values a correlation
beyond about 0.2, up or down, should turn up only 5 times in 100. Correlations
beyond the line are called "significant".

<figure id="fig-nonsense">
<img src="figures/fig-nonsense-1.svg" alt="Two histograms of correlations from minus 1 to 1. For pairs of coin tosses the bars form a narrow hill at zero, almost all between the dashed lines at plus and minus 0.20. For pairs of walks they spread flat and wide across nearly the whole range." loading="lazy">
<figcaption>Figure 3: 1,000 simulated pairs of unrelated series. A textbook test calls whatever lies beyond the dashed lines significant.</figcaption>
</figure>

For pairs of tosses the test keeps its word: 4
in 100 cross the line. For pairs of walks it breaks down (<a href="#fig-nonsense" class="quarto-xref">Figure 3</a>).

{{% lectures/keynumber %}}
76
<!--slot-->

of 100 pairs of unrelated random walks, each a hundred steps long, look
"significantly" correlated. The test promised 5.

{{% /lectures/keynumber %}}

A walk that strays upwards tends to stay up for a long while, and two lines with
long stretches high or low can hardly help looking related, one way or the
other. Points that cling to their neighbours carry less news than fresh ones,
as with [patients from one family](/lectures/statistics/dependence/).

More data makes it worse. With walks of 25 steps about 54
pairs in 100 are called significant, and with 1,600 steps about
94. The statistician
Udny Yule asked about such "nonsense-correlations" between time series in
1926.[^1] Simulations by Granger and Newbold later made the warning well known,
and Phillips showed why longer series only deepen the trap.[^2]

{{% lectures/takeaway %}}

That two wandering lines move together is, by itself, no evidence that they are
linked.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
one_pair <- function(n, walk = TRUE) {
  a <- toss(n)
  b <- toss(n)
  if (walk) cor(cumsum(a), cumsum(b)) else cor(a, b)
}
# the size of r that the textbook test calls "p < 0.05"
limit <- function(n) {
  t95 <- qt(0.975, n - 2)
  t95 / sqrt(n - 2 + t95^2)
}
set.seed(1986)
walks <- replicate(1000, one_pair(100))
tosses <- replicate(1000, one_pair(100, walk = FALSE))
c(limit = limit(100), walks = mean(abs(walks) > limit(100)),
  tosses = mean(abs(tosses) > limit(100)))
```

        limit     walks    tosses 
    0.1965512 0.7580000 0.0420000 

``` r
kinds <- c("Pairs of tosses", "Pairs of walks")
both_kinds <- data.frame(r = c(tosses, walks),
  kind = factor(rep(kinds, each = 1000), levels = kinds))
ggplot(both_kinds, aes(r)) +
  geom_histogram(binwidth = 0.08, boundary = 0, colour = NA) +
  geom_vline(xintercept = c(-1, 1) * limit(100),
             linetype = "dashed", linewidth = 0.7) +
  facet_wrap(~kind, ncol = 1, scales = "free_y") +
  scale_x_continuous(limits = c(-1.04, 1.04)) +
  labs(x = "Correlation of the pair", y = "Pairs")
```

``` r
lengths <- c(25, 100, 400, 1600)
set.seed(5)
fooled <- sapply(lengths, function(n) {
  mean(abs(replicate(1000, one_pair(n))) > limit(n))
})
round(setNames(fooled, lengths), 2)
```

      25  100  400 1600 
    0.54 0.76 0.87 0.94 

{{% /lectures/code %}}

## Look at the steps

A position drags its whole past along. A step does not. So take each line and
keep only the change from one toss to the next. This is called
**differencing**.

The doctor's two lines correlate at 0.93. Their steps
correlate at 0.01, which is as good as
nothing. The steps are the coin tosses again, and pairs of tosses behave.

Now a real series, carbon dioxide in the air, in parts
per million (ppm), measured each month at Mauna Loa in Hawaii from 1959 to
1997.[^3] It climbs, and every year it also swings up and down.

To remove a season, compare each month with the same month a year earlier. This
is **seasonal differencing**.

{{% lectures/walkthrough id="2" %}}
Carbon dioxide fell in September 1996. Was it falling?
<!--slot-->

1.  Compare September with August 1996, in ppm.

    359.51 − 361.54 = −2.03

2.  Compare September 1996 with September 1995 instead.

    359.51 − 358.11 = +1.40

3.  Do the same for August.

    361.54 − 359.50 = +2.04

4.  Difference once more: did the yearly rise itself change from August to
    September?

    1.40 − 2.04 =
    −0.64

{{% lectures/result %}}

No. The fall of 2.03 ppm was the autumn dip. Over the
year carbon dioxide had risen 1.40 ppm.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
when <- function(y, m) {
  window(co2, c(y, m), c(y, m))[[1]]
}
sep96 <- when(1996, 9)
aug96 <- when(1996, 8)
sep95 <- when(1995, 9)
aug95 <- when(1995, 8)
c(month_step = sep96 - aug96, sep_rise = sep96 - sep95,
  aug_rise = aug96 - aug95)
```

    month_step   sep_rise   aug_rise 
         -2.03       1.40       2.04 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

All the months, treated the same way, give <a href="#fig-co2" class="quarto-xref">Figure 4</a>.

<figure id="fig-co2">
<img src="figures/fig-co2-1.svg" alt="Three time plots from 1959 to 1997. At the top, carbon dioxide climbs from about 315 to 365 ppm with a regular yearly wiggle. In the middle, the rise over twelve months wanders between about 0 and 3 ppm, higher in later decades. At the bottom, the month to month change of that rise is a band of noise around zero from start to end." loading="lazy">
<figcaption>Figure 4: Carbon dioxide at Mauna Loa, differenced twice. The rise and the season are gone from the bottom panel.</figcaption>
</figure>

Where swings grow with the level, as with counts of sick people, take the
**logarithm** first: equal ratios, such as each doubling, become equal steps.

{{% lectures/deeper %}}
Why walks fool the test, and what differencing costs
<!--slot-->

Why does the textbook test for a correlation fail on walks? It is the test for
the slope of a straight line, and it takes the leftovers around that line to be
unrelated from one value to the next. For two walks they are nearly a walk
themselves.

For our two lines the leftovers have an autocorrelation of
0.82 one step apart. With 20,000 pairs
instead of 1,000 the share that passes as significant is
76 in 100.

A first difference and a seasonal difference of period \(m\) are

$$\nabla y_t = y_t - y_{t-1}$$

$$\nabla_m y_t = y_t - y_{t-m}$$

A walk has <span class="lc-nowrap">\(\nabla y_t = e_t\),</span> white noise. For monthly data <span class="lc-nowrap">\(m = 12\),</span> and
for a strong season take \(\nabla_{12}\) first, then \(\nabla\) if the result
still wanders. For a series that grows by ratios, difference its logarithm:
\(\log y_t - \log y_{t-1} = \log(y_t / y_{t-1})\), close to the percentage
change when changes are small. A logarithm needs values above zero.
[Same as Last Year?](/lectures/statistics/time/) works this way with dengue.

Differencing is not free. It throws away the level, and with it any link between
levels. Apply it where it is not needed and it manufactures a memory: the
differences of white noise have an autocorrelation of −0.5 one step apart.

So use as few differences as will do, as Hyndman and Athanasopoulos
advise.[^4] Look at the plot and at the
[autocorrelation](/lectures/time-series/order/): in a series that wanders it
starts near 1 and dies slowly.

For carbon dioxide one month apart it is 0.99 for the level,
0.80 for the yearly rise and −0.30 after
both differences. At twelve months the last has −0.42.

A straight trend with stationary noise around it can be handled another way:
fit the line and keep what is left over. Which way is right depends on the kind
of rise.

{{% lectures/code %}}

``` r
left_over <- residuals(lm(first ~ second))
acf(left_over, lag.max = 1, plot = FALSE)$acf[2]
```

    [1] 0.8205103

``` r
set.seed(1)
share <- mean(abs(replicate(20000, one_pair(100))) > limit(100))
share
```

    [1] 0.76215

``` r
grow <- c(100, 200, 400, 800)
diff(grow)
```

    [1] 100 200 400

``` r
round(diff(log(grow)), 3)
```

    [1] 0.693 0.693 0.693

``` r
set.seed(8)
noise <- rnorm(10000)
r1 <- function(x) acf(x, lag.max = 1, plot = FALSE)$acf[2]
round(c(noise = r1(noise), differenced = r1(diff(noise))), 2)
```

          noise differenced 
          -0.02       -0.51 

``` r
ac <- function(x) acf(x, lag.max = 12, plot = FALSE)$acf[-1]
round(rbind(level = ac(co2), rise = ac(yearly_rise),
            change = ac(change))[, c(1, 6, 12)], 2)
```

            [,1]  [,2]  [,3]
    level   0.99  0.93  0.93
    rise    0.80  0.50  0.08
    change -0.30 -0.04 -0.42

{{% /lectures/code %}}
{{% /lectures/deeper %}}

But what kind of rise is it?

{{% lectures/code %}}

``` r
round(c(walks = cor(first, second),
        steps = cor(diff(first), diff(second))), 2)
```

    walks steps 
     0.93  0.01 

{{% lectures/then %}}
Carbon dioxide fell in September 1996. Was it falling?
{{% /lectures/then %}}

``` r
yearly_rise <- diff(co2, lag = 12) # same month, a year apart
change <- diff(yearly_rise)        # then month to month
panels <- c("Carbon dioxide (ppm)", "Rise over 12 months",
            "Change in that rise")
series <- list(co2, yearly_rise, change)
air <- data.frame(
  year = unlist(lapply(series, function(x) as.vector(time(x)))),
  value = unlist(lapply(series, as.vector)),
  panel = factor(rep(panels, lengths(series)), levels = panels))
ggplot(air, aes(year, value)) +
  geom_line(colour = "#0f7981", linewidth = 0.5) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  labs(x = NULL, y = NULL)
```

{{% lectures/then %}}
Why walks fool the test, and what differencing costs
{{% /lectures/then %}}
{{% /lectures/code %}}

## A push that fades and a push that stays

Two series can climb at the same pace in quite different ways. One has a fixed
path, a **trend**, and strays from it only for a while, as a train sways on its
rails. The other is a walk with drift, and has no rails.

We make both from the *same* simulated surprises, month by month, and add one
large push after five years.

<figure id="fig-push">
<img src="figures/fig-push-1.svg" alt="Two panels over 120 months, each with a dashed straight line rising from 0 to 60 and a solid series that follows it closely or loosely. Both jump at month 61. In the upper panel the series is back on the dashed line within about ten months. In the lower panel it stays well above the line until the end." loading="lazy">
<figcaption>Figure 5: Simulated. The same surprises and the same big push (dotted line). The trend returns to its old path (dashed); the walk carries the push for good.</figcaption>
</figure>

By month 100 in <a href="#fig-push" class="quarto-xref">Figure 5</a>, the first series is 0.7 above
its old path and the second 14.3 above. For planning, a bad
month on a trend passes. On a walk it is the new starting point.

Can a test tell them apart?

{{% lectures/code %}}

``` r
set.seed(38)
surprise <- rnorm(120, sd = 1.5)
surprise[61] <- 15 # one big push
path <- 0.5 * (1:120)
# the first forgets: it keeps 0.6 of last month's distance
forgets <- as.vector(stats::filter(surprise, 0.6, "recursive"))
keeps <- cumsum(surprise) # the second keeps everything
round(c(trend = forgets[100], walk = keeps[100]), 1)
```

    trend  walk 
      0.7  14.3 

``` r
kinds <- c("Noise around a trend", "Walk with drift")
pushed <- data.frame(month = rep(1:120, 2),
  value = c(path + forgets, path + keeps),
  path = rep(path, 2),
  kind = factor(rep(kinds, each = 120), levels = kinds))
ggplot(pushed, aes(month, value)) +
  geom_vline(xintercept = 61, linetype = "dotted") +
  geom_line(aes(y = path), linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 0.8) +
  facet_wrap(~kind, ncol = 1) +
  labs(x = "Month", y = NULL)
```

{{% /lectures/code %}}

## Does the line pull back?

A stationary series that stands high tends to step down next, and one that
stands low tends to step up. Something pulls it back. A walker high above his
start is as likely to step up as down.

So set each step against where the series stood just before it, and draw the
best straight line through the dots. A downhill slope means a pull.

<figure id="fig-pull">
<img src="figures/fig-pull-1.svg" alt="Two scatter plots of the next step against where the series stood. For the series that returns, the dots and the fitted line slope clearly downwards from left to right. For the walk, the dots spread over a wider range of positions and the fitted line is nearly flat." loading="lazy">
<figcaption>Figure 6: Simulated. Each dot is one step. The series that returns slopes clearly downhill; the walk hardly does.</figcaption>
</figure>

To judge a slope, divide it by its own uncertainty: the more negative this
score, the clearer the pull. In <a href="#fig-pull" class="quarto-xref">Figure 6</a> the returning series scores
−7.3 and the walk −2.5.

How low is low enough? The usual bell curve misleads here, because even a pure
walk tends to slope a little downhill. So we let luck show what it can do:
simulate 40,000 walks with no pull, score each, and see where the lowest 5 in
100 begin.

They begin at −2.91. The usual bell-curve line, −1.64,
would have found a pull in 46 of every 100
walks that have none, our walk above among them. This is the idea of the
**Dickey-Fuller test**.[^5] It starts from "this is a walk" and asks whether
the pull is too strong for that.

{{% lectures/code %}}

``` r
set.seed(11)
e <- rnorm(100)
returns <- as.vector(stats::filter(e, 0.5, "recursive"))
wanders <- cumsum(e)
# slope of step on position, divided by its uncertainty
df_score <- function(y, trend = FALSE, more = 0) {
  d <- diff(y)
  z <- embed(d, more + 1) # the step, and `more` steps before it
  n <- nrow(z)
  before <- y[more + seq_len(n)] # where the series stood
  x <- cbind(1, before, z[, -1], if (trend) seq_len(n))
  f <- .lm.fit(x, z[, 1])
  s2 <- sum(f$residuals^2) / (n - ncol(x))
  v <- chol2inv(f$qr[seq_len(ncol(x)), ])[2, 2]
  f$coefficients[2] / sqrt(s2 * v)
}
round(c(returns = df_score(returns),
        wanders = df_score(wanders)), 2)
```

    returns wanders 
      -7.27   -2.54 

``` r
kinds <- c("A series that returns", "A walk, same surprises")
dots <- data.frame(
  before = c(head(returns, -1), head(wanders, -1)),
  step = c(diff(returns), diff(wanders)),
  kind = factor(rep(kinds, each = 99), levels = kinds))
ggplot(dots, aes(before, step)) +
  geom_point(alpha = 0.6, size = 1.6) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#8a4b00") +
  facet_wrap(~kind, ncol = 1) +
  labs(x = "Where the series stood", y = "Next step")
```

``` r
set.seed(1979)
luck <- replicate(40000, df_score(cumsum(rnorm(100))))
cut_df <- quantile(luck, 0.05)[[1]]
round(c(cut = cut_df,
        fooled_by_bell = mean(luck < qnorm(0.05))), 2)
```

               cut fooled_by_bell 
             -2.91           0.46 

{{% /lectures/code %}}

## How far does it stray?

Or start from the other side: suppose the series stays put, and look for
evidence that it does not. Add up each value's distance from the average as
you go. If the series keeps crossing its average, pluses and minuses cancel. A
wanderer spends long stretches on one side, and the total piles up.

{{% lectures/walkthrough id="3" %}}
Same eight numbers, two orders: which one strays?
<!--slot-->

1.  One order is 4, 6, 5, 7, 3, 5, 4, 6. The other is the same numbers
    sorted. The average is 5 in both.

2.  Keep a running total of the distances from 5.

    As given: −1, 0, 0, 2, 0, 0, −1, 0

    Sorted: −2, −3, −4, −4, −4, −3, −2, 0

3.  Square the totals and add them up.

    As given: 6

    Sorted: 74

4.  Divide each by 64, the count squared, and by
    1.5, the variance of the eight.

    6 / 96 = 0.06

    74 / 96 = 0.77

{{% lectures/result %}}

The sorted order scores 0.77 against
0.06. Only the order differs.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\eta = \frac{\sum_{t=1}^{n} S_t^2}{n^2 \, s^2}$$

\(S_t\) is the running total of the distances up to time <span class="lc-nowrap">\(t\),</span> and \(s^2\) the
variance.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
near <- c(4, 6, 5, 7, 3, 5, 4, 6)
away <- sort(near)
kpss_score <- function(y, trend = FALSE, lags = 0) {
  n <- length(y)
  e <- y - mean(y) # distances from the level, or from a line
  if (trend) e <- .lm.fit(cbind(1, seq_len(n)), y)$residuals
  v <- sum(e^2) / n # their variance
  for (s in seq_len(lags)) { # allow for short memory
    w <- 1 - s / (lags + 1)
    v <- v + 2 * w * sum(e[-(1:s)] * head(e, -s)) / n
  }
  sum(cumsum(e)^2) / n^2 / v
}
round(c(near = kpss_score(near), away = kpss_score(away)), 2)
```

    near away 
    0.06 0.77 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is the idea of the **KPSS test**, named after Kwiatkowski, Phillips, Schmidt
and Shin.[^6] Simulating long series of plain noise shows that luck exceeds
about 0.46 only 5 times in 100. Eight numbers only show
the sum.

Now both tests on the air at Mauna Loa. One average for each year removes the
season. Are these 39 values noise around a straight line, or a walk with
drift?

{{% lectures/table id="tbl-co2" %}}

<div class="table-scroll">

| Test      | Score | Needed      | Verdict                     |
|:----------|------:|:------------|:----------------------------|
| Pull back | -2.22 | below -3.56 | A walk is not ruled out     |
| Straying  |  0.26 | above 0.14  | A straight line is rejected |

</div>

<!--slot-->
Table 1: Yearly carbon dioxide, 1959 to 1997, tested around a straight line.
{{% /lectures/table %}}

The second test rejects noise around a straight line, and the first cannot rule
out a walk (<a href="#tbl-co2" class="quarto-xref">Table 1</a>). The picture says why. The average yearly rise grew from
0.9 ppm over the first ten years to
1.5 over the last ten. The path bends, and
neither test was asked about a bend.

And "a walk is not ruled out" is weak. Take a simulated series that does pull
back, but slowly, keeping 95 hundredths of its distance from home at each step.

With 100 values the test notices in only
12 of 100 such series. The other 88
times it says, in effect, "might be a walk".

{{% lectures/takeaway %}}

A test that fails to reject has not shown that a series walks, or that it stays
put. It may only be too short to tell.

{{% /lectures/takeaway %}}

Both tests take for granted that one level or straight line, and one kind of
short memory, hold throughout.

{{% lectures/deeper %}}
The two tests written out, checked, and where they bite
<!--slot-->

The **Dickey-Fuller** regression is

$$\nabla y_t = \alpha + \beta \, t + \gamma \, y_{t-1} + e_t$$

with \(\beta = 0\) when testing around a level. The null hypothesis is
<span class="lc-nowrap">\(\gamma = 0\),</span> a unit root, and the score is \(\hat{\gamma}\) divided by its
standard error. It assumes white noise <span class="lc-nowrap">\(e_t\).</span> The **augmented** test adds
\(\nabla y_{t-1}, \dots, \nabla y_{t-k}\) to soak up short memory.

For **KPSS** the null hypothesis is stationarity, around a level or a line. The
\(s^2\) in its formula becomes a long-run variance, which allows for memory up
to \(\ell\) lags, with falling weights. A common rule takes
\(\ell\) as the whole part of <span class="lc-nowrap">\(4 (n/100)^{1/4}\),</span> which is 3 for 39 years.

Are our simulated lines right? We compare them with published ones: MacKinnon's
response surfaces for Dickey-Fuller,[^7] and Table 1 of the KPSS paper.
The first are worked out for 100 values, the second for very long series.

{{% lectures/table %}}
<div class="table-scroll">

| 5% line         |   Ours | Published |    Gap |
|:----------------|-------:|----------:|-------:|
| Pull, level     | -2.907 |    -2.891 | -0.016 |
| Pull, line      | -3.452 |    -3.456 |  0.004 |
| Straying, level |  0.458 |     0.463 | -0.005 |
| Straying, line  |  0.148 |     0.146 |  0.002 |

</div>
<!--slot-->
Simulated and published lines for 100 values.
{{% /lectures/table %}}

The gaps are no larger than 0.016, the size one
expects from a finite number of simulations.

A method should also find a known truth. Here are 1,000 simulated series of 120
months of each kind in <a href="#fig-push" class="quarto-xref">Figure 5</a>, without the push, tested around a line with 4
lags for KPSS.

{{% lectures/table %}}
<div class="table-scroll">

| Truth           | Pull found | Line rejected |
|:----------------|-----------:|--------------:|
| Trend           |        100 |            16 |
| Walk with drift |          5 |            88 |

</div>
<!--slot-->
Series out of 100 in which each test rejects.
{{% /lectures/table %}}

Here they mostly get it right, though KPSS rejects a true trend more often than
the promised 5 in 100. Its allowance for memory is only approximate. Length is
what gives power. With the slow series above and 400 values:

The pull is then found in 88 of 100.

Settings can flip a verdict. For the yearly rise of carbon dioxide, tested
around a level:

The line for the pull test is near −2.94 here. With 0 to 3 added steps the score
is −4.2, −3.7, −2.4, −2.0: it rejects a walk with one added
step or none, and not with two or three. KPSS rejects a steady level at every
setting tried. Where both reject, neither picture fits: the rise is neither a
walk nor steady.

The table on the yearly values around a line holds up better. With 1 to 3 added
steps the pull score is
−2.5, −2.7, −3.0,
never past the line, and with 0 to 4 lags the straying score stays at
0.22 or more.

Base R has a related test, Phillips and Perron's, which corrects the
Dickey-Fuller score for short memory instead of adding steps.

It gives −2.39 for the yearly values, not far from
our −2.22, with the same verdict.

For a paper: say which test, with a level or a line, how many lags, the score
and the line it was held against. "An augmented Dickey-Fuller test did not
reject a unit root" is a statement about this test and this length of series.
Report the plot too.

{{% lectures/code %}}

``` r
set.seed(1980)
ours <- c(
  cut_df,
  quantile(replicate(40000,
    df_score(cumsum(rnorm(100)), trend = TRUE)), 0.05)[[1]],
  cut_kpss,
  quantile(replicate(40000,
    kpss_score(rnorm(100), trend = TRUE)), 0.95)[[1]])
# MacKinnon (2010), 5%, with 99 usable steps
surface <- function(b) sum(b / 99^(0:3))
printed <- c(
  surface(c(-2.86154, -2.8903, -4.234, -40.040)),
  surface(c(-3.41049, -4.3904, -9.036, -45.374)),
  0.463, 0.146)
round(cbind(ours, printed, difference = ours - printed), 3)
```

           ours printed difference
    [1,] -2.907  -2.891     -0.016
    [2,] -3.452  -3.456      0.004
    [3,]  0.458   0.463     -0.005
    [4,]  0.148   0.146      0.002

``` r
kind <- function(walk) {
  e <- rnorm(120, sd = 1.5)
  dev <- if (walk) cumsum(e) else
    as.vector(stats::filter(e, 0.6, "recursive"))
  y <- 0.5 * (1:120) + dev
  c(pull = df_score(y, trend = TRUE) < -3.45,
    stray = kpss_score(y, trend = TRUE, lags = 4) > 0.146)
}
set.seed(120)
right <- rbind(trend = rowMeans(replicate(1000, kind(FALSE))),
               walk = rowMeans(replicate(1000, kind(TRUE))))
right
```

           pull stray
    trend 1.000 0.159
    walk  0.052 0.877

``` r
set.seed(96)
longer_found <- mean(replicate(2000, {
  df_score(as.vector(arima.sim(list(ar = 0.95), 400))) < -2.87
}))
longer_found
```

    [1] 0.879

``` r
rises <- diff(yearly)
by_lag <- sapply(0:3, function(k) df_score(rises, more = k))
round(by_lag, 2)
```

    [1] -4.18 -3.67 -2.40 -2.01

``` r
# MacKinnon's 5% line around a level, for this length
n_used <- length(rises) - 1
rise_line <- sum(c(-2.86154, -2.8903, -4.234, -40.040) /
  n_used^(0:3))
round(sapply(0:4, function(l) kpss_score(rises, lags = l)), 2)
```

    [1] 1.12 0.84 0.76 0.68 0.60

``` r
PP.test(yearly)
```

        Phillips-Perron Unit Root Test

    data:  yearly
    Dickey-Fuller = -2.3861, Truncation lag parameter = 3, p-value = 0.4222

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1992)
cut_kpss <- quantile(replicate(40000,
  kpss_score(rnorm(100))), 0.95)[[1]]
cut_kpss
```

    [1] 0.4577941

``` r
yearly <- as.vector(aggregate(co2, FUN = mean))
pull_co2 <- df_score(yearly, trend = TRUE)
stray_co2 <- kpss_score(yearly, trend = TRUE, lags = 3)
# what luck does with 39 values and the same settings
set.seed(39)
cut_pull <- quantile(replicate(20000,
  df_score(cumsum(rnorm(39)), trend = TRUE)), 0.05)[[1]]
cut_stray <- quantile(replicate(20000,
  kpss_score(rnorm(39), trend = TRUE, lags = 3)), 0.95)[[1]]
round(c(pull_co2, cut_pull, stray_co2, cut_stray), 3)
```

    [1] -2.225 -3.556  0.259  0.140

``` r
set.seed(95)
found <- mean(replicate(4000, {
  slow <- as.vector(arima.sim(list(ar = 0.95), 100))
  df_score(slow) < cut_df
}))
found
```

    [1] 0.124

{{% lectures/then %}}
The two tests written out, checked, and where they bite
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two walkers on one leash

One case is left. Picture a tired walker with a dog on a leash. Both wander,
yet the gap between them stays small. Such series are called **cointegrated**:
each wanders, and some combination of them does not.[^8] Here moving together
means something, and the sign of it is not a high correlation but a gap that
keeps pulling back.

{{% lectures/deeper %}}
Finding the leash
<!--slot-->

Make two simulated series from one shared walk, each with its own noise.

The levels correlate at 0.97, as nonsense pairs can, and the
steps at only 0.31. What gives the leash away is
the gap: it scores −9.6. Because the gap was fitted to look
as small as possible, the line must be stricter than before,
−3.36 here. MacKinnon's tables give
−3.40 for this case. This two-step
recipe is Engle and Granger's. Differencing both series and stopping there would
have thrown the leash away.

{{% lectures/code %}}

``` r
set.seed(1987)
shared <- cumsum(rnorm(100))
owner <- shared + rnorm(100)
dog <- shared + rnorm(100)
gap <- residuals(lm(dog ~ owner))
round(c(levels = cor(owner, dog),
        steps = cor(diff(owner), diff(dog)),
        gap_score = df_score(gap)), 2)
```

       levels     steps gap_score 
         0.97      0.31     -9.61 

``` r
# the line when the gap itself has been fitted
set.seed(1988)
eg <- replicate(10000, {
  u <- cumsum(rnorm(100))
  w <- cumsum(rnorm(100))
  df_score(residuals(lm(u ~ w)))
})
round(quantile(eg, 0.05), 2)
```

       5% 
    -3.36 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So the doctor has an answer. Two series that each wander, or climb, on their own
can move together and have nothing to do with each other. Before believing
a link, look at the steps, or at what is left once each trend is taken out, and
ask whether the gap between the two stays put. Even then a link is not a cause.
To tell a trend from a walk, ask whether a push fades, and remember that short
series rarely say.

One thing remains. The carbon dioxide, differenced twice, is not quite white
noise. Its [autocorrelation](/lectures/time-series/order/), the likeness of a
series to itself some steps earlier, is −0.30 one month apart and
−0.42 twelve months apart. A move in one direction tends to be
followed by a partial move back, a month later and a year later. The wandering
is gone, and the series still remembers. How long, and in what way? That is for
[Two Kinds of Memory](/lectures/time-series/arima/).

{{% lectures/code %}}

``` r
left <- acf(change, lag.max = 12, plot = FALSE)$acf[-1]
round(c(one_month = left[1], twelve_months = left[12]), 2)
```

        one_month twelve_months 
            -0.30         -0.42 

{{% /lectures/code %}}

[^1]: Yule, G. U. (1926). Why do we sometimes get nonsense-correlations
    between time-series? A study in sampling and the nature of time-series.
    *Journal of the Royal Statistical Society*, 89(1), 1.
    <https://doi.org/10.2307/2341482>

[^2]: Phillips, P. C. B. (1986). Understanding spurious regressions in
    econometrics. *Journal of Econometrics*, 33(3), 311-340.
    <https://doi.org/10.1016/0304-4076(86)90001-1>. It recounts the
    simulations of Granger, C. W. J., & Newbold, P. (1974),
    <https://doi.org/10.1016/0304-4076(74)90034-7>.

[^3]: The carbon dioxide data that come with R: monthly concentrations from
    C. D. Keeling and T. P. Whorf, Scripps Institution of Oceanography, on a
    preliminary 1997 scale. Three months of 1964 were missing and are filled in
    by interpolation. <https://scrippsco2.ucsd.edu/data/atmospheric_co2/>

[^4]: Hyndman, R. J., & Athanasopoulos, G. (2021). *Forecasting: Principles
    and Practice* (3rd ed.). OTexts. Section 9.1 treats stationarity and
    differencing: <https://otexts.com/fpp3/>.

[^5]: Dickey, D. A., & Fuller, W. A. (1979). Distribution of the estimators for
    autoregressive time series with a unit root. *Journal of the American
    Statistical Association*, 74(366), 427. <https://doi.org/10.2307/2286348>

[^6]: Kwiatkowski, D., Phillips, P. C. B., Schmidt, P., & Shin, Y. (1992).
    Testing the null hypothesis of stationarity against the alternative of a
    unit root. *Journal of Econometrics*, 54(1-3), 159-178.
    <https://doi.org/10.1016/0304-4076(92)90104-Y>. We read it as Cowles
    Foundation Discussion Paper 979 (1991).

[^7]: MacKinnon, J. G. (1996). Numerical distribution functions for unit
    root and cointegration tests. *Journal of Applied Econometrics*, 11(6),
    601-618.
    <https://doi.org/10.1002/(SICI)1099-1255(199611)11:6%3C601::AID-JAE417%3E3.0.CO;2-T>.
    We use the updated tables: Queen's Economics Department Working Paper 1227
    (2010), <http://hdl.handle.net/10419/67744>.

[^8]: Engle, R. F., & Granger, C. W. J. (1987). Co-integration and error
    correction: representation, estimation, and testing. *Econometrica*, 55(2),
    251. <https://doi.org/10.2307/1913236>
