---
title: The Level Nobody Sees
description: >-
  February 2016 is blank in the dengue file. A model with a hidden level and a
  season, followed month by month by the Kalman filter, says how the level
  drifts and what to put in the blank, with how much doubt.
date: 2021-06-19T00:00:00.000Z
weight: 120
tags:
  - time-series
  - state-space
  - kalman-filter
  - dengue
  - simulation
  - r
math: true
params:
  kind: lecture
---


[Deaths Nobody Expected](/lectures/time-series/excess/) ended on a worry. Every
baseline there assumed a level that we never see: how many would die in a week,
season and chance aside. We drew it as an average or a straight line, and had to
hope.

The same trouble sits on the district health officer's desk. The officer scrolls
down the dengue sheet and stops. "February 2016. Blank, in every province."
"Dengue did not take February off," says the doctor. "Put something in."

What number? **What is the true level behind a noisy count, how does it drift,
and what do we put in a month that nobody recorded?**

These are real reports of dengue in Indonesia, month by month from 2015 to 2024,
all provinces added together.[^1] February 2016 and September 2020 are blank.
[Three Things in One Line](/lectures/time-series/decomposition/) put a value
between the neighbours into each, and called it an invention.

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
monthly <- as.vector(tapply(dengue$cases,
  list(dengue$month, dengue$year), sum))
month <- seq(as.Date("2015-01-01"), by = "month",
  length.out = length(monthly))
year <- rep(2015:2024, each = 12)
logs <- log(monthly)
month[is.na(monthly)]
```

    [1] "2016-02-01" "2020-09-01"

{{% /lectures/code %}}

## A light on a collar

[The Drunkard's Walk](/lectures/time-series/stationarity/) had a tired walker
with a dog on a leash. Meet them again on a dark night, when all you can see is
the light on the dog's collar. The light jumps left and right. Somewhere behind
it the walker goes a slow, wandering way. Where is the walker now?

The light is the count. The walker is the **level**: where the series really
stands. Two things move the light. The walker takes a step, and the step stays:
next month starts from there. The dog darts aside, and next month that is
forgotten. The walker's steps are called **drift**, the dog's darts **noise**.

A model with a hidden part that moves by its own rule, and that we see only
through noise, is a **state-space model**. The simplest, a level that takes
random steps with counts scattered around it, is the **local level model**. It
needs two sizes: how far the level steps in a month, and how far a count
scatters.

## Meet in the middle, and remember your doubt

You have a belief about the level, and you are unsure of it. Then a new count
arrives, which is noisy too. Which do you believe?

Both, in shares. The surer you are of the old belief, the less the new count
moves it. So we carry the belief and its **doubt**, the square of a typical
miss (the variance). Such squares simply add.

We try July to November 2020, counts in thousands, with the blank September in
the middle. We pick round sizes: a month of drift adds a doubt of 2 to the
level, and one count carries a doubt of 4.

{{% lectures/walkthrough id="1" %}}
What do we believe, month by month?
<!--slot-->

1.  Start in July with a level of 6 and a doubt of 2.

2.  Before August's count, the level has had a month to drift.

    2 + 2 = 4

3.  August says 4, with a doubt of 4. Equal doubts, so equal
    trust: move half the way, and the doubt halves.

    share: 4 / (4 + 4) = 0.5

    level: 6 + 0.5 × (4 − 6) = 5

    doubt: 4 × 0.5 = 2

4.  September is blank. The level stays and the doubt grows.

    level 5, doubt 2 + 2 = 4

5.  October says 2. The doubt is larger now, so the count gets more.

    share: 6 / (6 + 4) = 0.6

    level: 5 + 0.6 × (2 − 5) = 3.2

    doubt: 6 × 0.4 = 2.4

6.  November says 3.

    share: 4.4 / (4.4 + 4) = 0.52

    level: 3.2 + 0.52 × (3 − 3.2) =
    3.1

{{% lectures/result %}}

A blank month is no trouble. We skip the meeting in the middle, let the doubt
grow, and give the next count a larger share.

{{% /lectures/result %}}
{{% lectures/formula %}}

\(Q\) is the doubt a month of drift adds and \(H\) the doubt about a count:

$$R_t = P_{t-1} + Q$$

$$K_t = \frac{R_t}{R_t + H}$$

$$a_t = a_{t-1} + K_t \, (y_t - a_{t-1})$$

$$P_t = (1 - K_t) \, R_t$$

\(a_t\) is the level we believe after month <span class="lc-nowrap">\(t\),</span> \(P_t\) its doubt and \(y_t\)
the count.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
four <- month >= "2020-07-01" & month <= "2020-11-01"
y <- round(monthly[four] / 1000) # July to November, thousands
y
```

    [1]  6  4 NA  2  3

``` r
step <- 2  # doubt that one month of drift adds to the level
noise <- 4 # doubt about any one count
level <- c(y[1], 0, 0, 0, 0)    # July: where we start
doubt <- c(2, 0, 0, 0, 0)
before <- share <- numeric(5)
for (t in 2:5) {
  before[t] <- doubt[t - 1] + step
  blank <- is.na(y[t])
  share[t] <- if (blank) 0 else before[t] / (before[t] + noise)
  move <- if (blank) 0 else share[t] * (y[t] - level[t - 1])
  level[t] <- level[t - 1] + move
  doubt[t] <- (1 - share[t]) * before[t]
}
round(rbind(before, share, level, doubt), 2)
```

           [,1] [,2] [,3] [,4] [,5]
    before    0  4.0    4  6.0 4.40
    share     0  0.5    0  0.6 0.52
    level     6  5.0    5  3.2 3.10
    doubt     2  2.0    4  2.4 2.10

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This recipe is the **Kalman filter**, after R. E. Kalman, who published its
general form in 1960.[^2] The share given to a new count is the **Kalman
gain**.

This is the nurse's rule from
[Forgetting Slowly](/lectures/time-series/smoothing/): exponential smoothing
gives the same forecasts as a settled local level model. The filter also works
out the share, and raises it after a gap. On the weekly cancer deaths of that
chapter it gives the newest week 38%. Trying weight after weight
there gave 38%.

{{% lectures/deeper %}}
Smoothing, ARIMA, and a forecast that watches other series
<!--slot-->

With steady sizes the doubt stops changing. Write <span class="lc-nowrap">\(q = Q / H\).</span> The gain
settles at

$$K = \frac{\sqrt{q^2 + 4q} - q}{2}$$

For <span class="lc-nowrap">\(q = 2 / 4\),</span> as above, this is one half. The one-step
forecasts are then those of simple exponential smoothing with weight <span class="lc-nowrap">\(K\),</span> and
of an [ARIMA](/lectures/time-series/arima/) model of order (0, 1, 1) with
moving-average number <span class="lc-nowrap">\(\theta = K - 1\).</span> So \(\theta\) lies between −1 and 0.
At −1 the level never moves. At 0 the level is a random walk and there is no
noise.

{{% lectures/table %}}
<div class="table-scroll">

| Method                | Share | Next week |
|:----------------------|------:|----------:|
| Local level model     | 37.8% |    11,611 |
| Exponential smoothing | 38.3% |    11,610 |
| ARIMA(0,1,1)          | 37.8% |    11,611 |

</div>
<!--slot-->
Weekly cancer deaths: three routes, one forecast.
{{% /lectures/table %}}

The small differences come from how each is fitted: two by likelihood, smoothing
by squared misses, each with its own start.

**Watched series.** Let the count be a level of its own plus a share \(\beta\)
of another series \(x_t\) that moves with it:

$$y_t = \mu_t + \beta \, x_t + e_t$$

$$\mu_t = \mu_{t-1} + \eta_t$$

Fit this up to the day of some event, then run it forward with only the watched
series: the forecast, with its widening range, is the **counterfactual**, what
would have been expected without the event.
[The California That Never Was](/lectures/causal/synthetic/) does so with sales
of cigarettes. It holds only if the event left the watched series alone and
their tie would have lasted.

**A changing effect.** Make the share a hidden state as well, with a step of its
own, <span class="lc-nowrap">\(\beta_t = \beta_{t-1} + \zeta_t\).</span> The filter then follows an effect that
grows or fades. A step size of zero brings back the fixed share.

{{% lectures/code %}}

``` r
walk <- arima(cancer, order = c(0, 1, 1), method = "ML")
same <- data.frame(
  share = c(gain, nurse$alpha, 1 + coef(walk)[["ma1"]]),
  forecast = c(predict(two_sizes, 1)$pred,
               predict(nurse, 1)[1], predict(walk, 1)$pred))
row.names(same) <- c("filter", "smoothing", "ARIMA")
round(same, 3)
```

              share forecast
    filter    0.378 11611.40
    smoothing 0.383 11610.38
    ARIMA     0.378 11611.37

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
weekly <- read.csv("../../data/weekly-deaths.csv")
cancer <- subset(weekly, year <= 2018)$cancer
two_sizes <- StructTS(ts(cancer), type = "level")
q <- two_sizes$coef[["level"]] / two_sizes$coef[["epsilon"]]
gain <- (sqrt(q^2 + 4 * q) - q) / 2 # where the share settles
nurse <- HoltWinters(ts(cancer), beta = FALSE, gamma = FALSE)
round(c(filter = gain, smoothing = nurse$alpha), 3)
```

       filter smoothing 
        0.378     0.383 

{{% lectures/then %}}
Smoothing, ARIMA, and a forecast that watches other series
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we knew then, and what we know now

The filter runs forwards: its belief about September uses nothing later. Today
we also have October, which came in low. The
**smoother** runs back from the last month to the first, and lets each month
learn from those after it.

{{% lectures/walkthrough id="2" %}}
What do we now think September was?
<!--slot-->

1.  Nothing comes after November, so there the smoother agrees with the filter:
    3.10.

2.  In October the filter believed 3.20, and expected the same for
    November. November came out at 3.10. October takes a share of that
    news: its own doubt over the doubt of the expectation.

    share: 2.4 / 4.4 = 0.55

    3.20 + 0.55 × (3.10 − 3.20)
    = 3.14

3.  September, then August, take their share in the same way.

    September: 3.76

    August: 4.38

{{% lectures/result %}}

At the time, September looked like 5 thousand, with a doubt of
4. Looking back it looks like 3.8 thousand, with a doubt
of 2.1.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$s_t = a_t + \frac{P_t}{P_t + Q} \, (s_{t+1} - a_t)$$

\(s_t\) is the smoothed level of month <span class="lc-nowrap">\(t\).</span> The last month has <span class="lc-nowrap">\(s_t = a_t\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
now <- level     # November: nothing later to learn from
unsure <- doubt
back <- doubt / (doubt + step) # share of the later news
for (t in 4:1) {
  now[t] <- level[t] + back[t] * (now[t + 1] - level[t])
  unsure[t] <- doubt[t] +
    back[t]^2 * (unsure[t + 1] - doubt[t] - step)
}
round(rbind(back, now, unsure), 2)
```

           [,1] [,2] [,3] [,4] [,5]
    back   0.50 0.50 0.67 0.55 0.51
    now    5.19 4.38 3.76 3.14 3.10
    unsure 1.38 1.52 2.10 1.71 2.10

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The filter says what could be known that day, so judge a forecast by it. The
smoother uses all there is, so fill a hole in the past with it.

{{% lectures/deeper %}}
Filter, smoother and likelihood written out, and in base R
<!--slot-->

A state-space model has a hidden **state** <span class="lc-nowrap">\(\alpha_t\),</span> a list of numbers, and
two equations:

$$y_t = Z \alpha_t + e_t$$

$$\alpha_{t+1} = T \alpha_t + \eta_t$$

The noise \(e_t\) has variance <span class="lc-nowrap">\(H\),</span> the steps \(\eta_t\) the covariance matrix
<span class="lc-nowrap">\(Q\),</span> and both are taken as independent and bell-shaped. In the local level
model the state is one number and <span class="lc-nowrap">\(Z = T = 1\).</span> Let \(a\) be the expected
state before the count and \(P\) its doubt. The count's miss and the variance
of that miss are

$$v_t = y_t - Z a$$

$$F_t = Z P Z^{\mathsf T} + H$$

The state then moves to <span class="lc-nowrap">\(a + K_t v_t\),</span> with the gain
<span class="lc-nowrap">\(K_t = P Z^{\mathsf T} / F_t\).</span> A blank month gives no miss and no update.

The same misses score the sizes. The **log likelihood**, how little the data
surprise a model, is

$$-\frac{1}{2} \sum_t \left[ \log (2 \pi F_t) + \frac{v_t^2}{F_t} \right]$$

summed over the recorded months. The sizes that make it largest are the
**maximum likelihood** estimates.

Base R has all of it. `KalmanRun` filters, `KalmanSmooth` smooths and
`KalmanLike` returns the two parts of the likelihood. The model is a list, and
`nit = -1` says that `a` and `P` describe the state one month before the first
count. Here they repeat our sums for August to November.

The smoother of the walkthrough is the fixed-interval smoother, written for one
level. Harvey's book and that of Durbin and Koopman treat the general case.[^3]

{{% lectures/code %}}

``` r
toy <- list(T = matrix(1), Z = 1, V = matrix(step), h = noise,
            a = y[1], P = matrix(2), Pn = matrix(0))
by_r <- KalmanRun(y[-1], toy, nit = -1)$states[, 1]
smoothed <- KalmanSmooth(y[-1], toy, nit = -1)
round(rbind(filter = by_r, smoother = drop(smoothed$smooth),
            doubt = drop(smoothed$var)), 3)
```

              [,1]  [,2]  [,3]  [,4]
    filter   5.000 5.000 3.200 3.095
    smoother 4.381 3.762 3.143 3.095
    doubt    1.524 2.095 1.714 2.095

``` r
stopifnot(all.equal(by_r, level[-1]),
          all.equal(drop(smoothed$smooth), now[-1]))
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Does it find a level that we hid?

A method that reports what nobody sees should first be tried where we can see.
So we **simulate** a clinic. We set the level and let it take steps of typical
size 4. Counts scatter around it with typical size 12. We delete eight months,
and tell the filter the two sizes and the counts, never the level.

<figure id="fig-sim">
<img src="figures/fig-sim-1.svg" alt="Two panels over 100 simulated months. In both, noisy dots scatter around a slowly wandering dashed level, and a solid estimate follows it inside a band. In the upper panel, the filter, the band swells through the eight months without counts while the estimate runs flat, then shrinks at once. In the lower panel, the smoother, the line is smoother, lies closer to the dashed level, and crosses the gap in a slope with a lower, rounder band." loading="lazy">
<figcaption>Figure 1: Simulated. Dots: counts. Dashed: the level we set. Solid line and band: the estimate and its 95% range. No counts in the shaded months.</figcaption>
</figure>

In <a href="#fig-sim" class="quarto-xref">Figure 1</a> the counts typically miss the true level by
12, the filter by 6
and the smoother by 4. In the gap
the filter carries its last level forward, and its range widens. The smoother
knows where the level came out.

Over 500 such series, the smoother's 95% range held the true level
95% of the time, with the right model and sizes, which real data
never promise.

{{% lectures/code %}}

``` r
set.seed(4)
n <- 100
truth <- 200 + cumsum(c(0, rnorm(n - 1, sd = 4))) # the level
count <- truth + rnorm(n, sd = 12)                # what we see
gone <- 61:68
seen <- replace(count, gone, NA)
# a level that takes steps, seen through noise
known <- list(T = matrix(1), Z = 1, V = matrix(4^2), h = 12^2,
              a = 200, P = matrix(1e6), Pn = matrix(0))
filtered <- KalmanRun(seen, known, nit = -1)$states[, 1]
smoothed <- KalmanSmooth(seen, known, nit = -1)
filtered_doubt <- numeric(n) # KalmanRun does not report it
d <- 1e6
for (t in 1:n) {
  d <- d + 4^2
  if (!is.na(seen[t])) d <- d * 12^2 / (d + 12^2)
  filtered_doubt[t] <- d
}
# the typical miss, on the months that have a count
typical <- function(miss) sqrt(mean(miss[-gone]^2))
round(c(counts = typical(seen - truth),
        filter = typical(filtered - truth),
        smoother = typical(drop(smoothed$smooth) - truth)), 1)
```

      counts   filter smoother 
        12.0      6.1      4.2 

``` r
panels <- c("Filter: what we knew then",
            "Smoother: what we know now")
estimate <- data.frame(
  month = rep(1:n, 2),
  value = c(filtered, smoothed$smooth),
  half = 1.96 * sqrt(c(filtered_doubt, smoothed$var)),
  truth = rep(truth, 2), count = rep(seen, 2),
  panel = factor(rep(panels, each = n), levels = panels))
ggplot(estimate, aes(month)) +
  annotate("rect", xmin = 60.5, xmax = 68.5, ymin = -Inf,
           ymax = Inf, fill = "#8a4b00", alpha = 0.12) +
  geom_ribbon(aes(ymin = value - half, ymax = value + half),
              fill = "#0f7981", alpha = 0.25) +
  geom_point(aes(y = count), colour = "#80868d", size = 0.9,
             na.rm = TRUE) +
  geom_line(aes(y = value), colour = "#0f7981", linewidth = 1) +
  geom_line(aes(y = truth), colour = "#8a4b00", linewidth = 0.8,
            linetype = "22") +
  facet_wrap(~panel, ncol = 1) +
  labs(x = "Month (simulated)", y = "Count")
```

``` r
one_run <- function(seed) {
  set.seed(seed)
  truth <- 200 + cumsum(c(0, rnorm(n - 1, sd = 4)))
  count <- truth + rnorm(n, sd = 12)
  s <- KalmanSmooth(count, known, nit = -1)
  mean(abs(drop(s$smooth) - truth) <= 1.96 * sqrt(drop(s$var)))
}
held <- mean(sapply(1:500, one_run))
held
```

    [1] 0.9502

{{% /lectures/code %}}

## Dengue keeps a calendar

Dengue rises and falls with the year, so a level alone will not do. We add a
**season**: a factor for each calendar month, by which the level is multiplied,
and which may itself change slowly. A model built from named parts like these is
called a **structural model**.

Now there are three sizes: the level's step, the change in the season and the
noise. The computer picks the three under which the ten years would be least
surprising.

The level's step comes out large: a typical month moves it by about
21%. The other two come out at zero.

A season that does not change gives every year the same calendar: January stands
at 1.74 times the level, September at 0.63.
[Three Things in One Line](/lectures/time-series/decomposition/) drew a season
that shrank. This model finds no need for that, and ten years cannot settle it.

No noise does not mean that the reports are exact. The luck of counting would
move 10,000 cases by only about 1 in 100, and a month
of late reports looks to the model like a step and a step back. So the level
behind these national counts is very nearly the count with the calendar taken
out.

<figure id="fig-level">
<img src="figures/fig-level-1.svg" alt="Monthly dengue cases from 2015 to 2024 as dots, and two nearly coinciding lines for the level, which swings between about 2,600 and 26,100 with the highest peaks in 2016 and 2024. In 2016 the dashed line lies clearly apart from the solid one; later they are close. Each January the dots stand well above the lines, each September below." loading="lazy">
<figcaption>Figure 2: Dengue. Dots: reported cases. Solid: the level with the season taken out, as we see it now. Dashed: as the filter saw it then. Log scale.</figcaption>
</figure>

In <a href="#fig-level" class="quarto-xref">Figure 2</a> the two lines part in 2016, when the model had seen each calendar
month only once: a typical gap of 24%. From 2017 on it
is 3%.

The effect of rain or of a law can be one more hidden number for the filter to
follow, a **changing effect**. Harvey and Durbin studied
[the seat belt law](/lectures/time-series/intervention/) with a structural
model.[^4]

{{% lectures/deeper %}}
R's ready function: several peaks, and a start that is not empty
<!--slot-->

`StructTS` fits such models in one line. Its type `"BSM"` has a level, a slope,
a season and noise. Started in two places, it gives two answers.

{{% lectures/table %}}
<div class="table-scroll">

| Size (variance) | Default | Other start |
|:----------------|--------:|------------:|
| Level           |  0.0177 |      0.0645 |
| Slope           |  0.0262 |      0.0000 |
| Season          |  0.0002 |      0.0000 |
| Noise           |  0.0000 |      0.0000 |
| Log likelihood  |   −13.0 |       −14.2 |

</div>
<!--slot-->
The same function and data, two starting places.
{{% /lectures/table %}}

Both searches report success, a code of 0. That says that the search stopped, not that it reached the highest point.
The likelihood can have several peaks. Start in several places, and keep the
highest.

A size of zero is a common place to stop, and it means that this part never
changes, or, for the noise, is not there. In a short series it can happen even
when the truth is not zero. We fit 500 simulated series of only 30 months whose
level does move.

In 18% of them the best step size is zero: a level said to
stand still, although we moved it.

There is a second catch, in this series and this version of R (4.3.3). The
filter must start with a table of doubts about the hidden numbers, twelve or
thirteen of them, and of how those doubts hang together. `StructTS` puts one
large number in every cell of that table, which ties all the unknowns together.

After the first month it is nearly sure that the other months have no season,
and can learn one only a little at a time. The level and its slope then have to
draw the yearly wave. Our `structural` function gives each number its own doubt.
Then all starting places we tried agree. And if we keep the slope and change
only the start of `StructTS`'s own model, the slope's size is zero too.

As it comes, `StructTS` would put 26,300 in February 2016
and 2,800 in September 2020, close to our fills below.
Good fills do not make its season believable.

{{% lectures/code %}}

``` r
series <- ts(logs, frequency = 12, start = c(2015, 1))
ready <- StructTS(series, type = "BSM")
other <- StructTS(series, type = "BSM",
                  init = c(0.1, 0.001, 0.001, 0.001))
signif(rbind(default = ready$coef, other = other$coef), 2)
```

            level   slope    seas epsilon
    default 0.018 2.6e-02 0.00021       0
    other   0.064 1.2e-05 0.00000       0

``` r
round(c(default = ready$loglik, other = other$loglik), 2)
```

    default   other 
     -12.98  -14.24 

``` r
c(ready$code, other$code) # both say: finished
```

    [1] 0 0

``` r
at_zero <- sapply(1:500, function(seed) {
  set.seed(seed)
  truth <- 200 + cumsum(c(0, rnorm(29, sd = 4)))
  y30 <- ts(truth + rnorm(30, sd = 12))
  StructTS(y30, type = "level")$coef[["level"]] < 1e-6
})
mean(at_zero)
```

    [1] 0.176

``` r
table(ready$model0$P)   # one number in all 13 x 13 cells
```

    3705.61138693365 
                 169 

``` r
first <- KalmanRun(logs[1], ready$model0, nit = -1,
                   update = TRUE)
round(diag(attr(first, "mod")$P), 4) # doubt after one month
```

     [1] 0.0265 0.0264 0.0265 0.0002 0.0002 0.0002 0.0002 0.0002 0.0002 0.0002
    [11] 0.0002 0.0002 0.0002

``` r
starts <- list(c(0.1, 0.001, 0.001), c(0.001, 0.1, 0.001),
               c(0.001, 0.001, 0.1), c(0.1, 0.1, 0.1))
found <- sapply(starts, function(s) fit_structural(logs, s)$par)
signif(t(found), 4)
```

            [,1] [,2] [,3]
    [1,] 0.03776    0    0
    [2,] 0.03776    0    0
    [3,] 0.03776    0    0
    [4,] 0.03776    0    0

``` r
fair <- ready$model0 # with the slope, but separate doubts
fair$P <- diag(diag(fair$P))
with_slope <- optim(rep(0.01, 4), function(v) {
  fair$V[cbind(1:3, 1:3)] <- v[1:3]
  fair$h <- v[4]
  k <- KalmanLike(logs, fair, nit = -1)
  value <- (k$s2 + 2 * k$Lik - log(k$s2)) / 2
  if (is.finite(value)) value else 1000
}, method = "L-BFGS-B", lower = 0,
control = list(parscale = rep(0.01, 4)))
round(setNames(with_slope$par,
               c("level", "slope", "season", "noise")), 4)
```

     level  slope season  noise 
    0.0381 0.0000 0.0000 0.0000 

``` r
states <- tsSmooth(ready)
ready_fill <- exp(states[is.na(logs), "level"] +
                  states[is.na(logs), "sea"])
round(ready_fill)
```

    [1] 26290  2760

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# 12 hidden numbers: the level, this month's season and the ten
# before it (the twelve seasons add up to zero)
structural <- function(v) {
  Tm <- matrix(0, 12, 12)
  Tm[1, 1] <- 1              # the level stays, but for a step
  Tm[2, 2:12] <- -1          # the new month's season
  Tm[cbind(3:12, 2:11)] <- 1 # the others move along
  list(T = Tm, Z = c(1, 1, rep(0, 10)), h = v[3],
       V = diag(c(v[1], v[2], rep(0, 10))), a = numeric(12),
       P = diag(1e4, 12), Pn = matrix(0, 12, 12))
}
fit_structural <- function(x, start = c(0.01, 0.01, 0.01)) {
  surprise <- function(v) { # minus the log likelihood, a month
    k <- KalmanLike(x, structural(v), nit = -1)
    value <- (k$s2 + 2 * k$Lik - log(k$s2)) / 2
    if (is.finite(value)) value else 1000
  }
  optim(start, surprise, method = "L-BFGS-B", lower = 0,
        control = list(parscale = rep(0.01, 3)))
}
fit <- fit_structural(logs) # logs: seasons add, not multiply
sizes <- setNames(fit$par, c("step", "season", "noise"))
signif(sizes, 3)
```

      step season  noise 
    0.0378 0.0000 0.0000 

``` r
fit$convergence # 0: the search says that it has finished
```

    [1] 0

``` r
model <- structural(fit$par)
smooth <- KalmanSmooth(logs, model, nit = -1)
run <- KalmanRun(logs, model, nit = -1)
level_now <- exp(smooth$smooth[, 1])
level_then <- exp(run$states[, 1])
season <- exp(smooth$smooth[1:12, 2]) # January to December
round(setNames(season, month.abb), 2)
```

     Jan  Feb  Mar  Apr  May  Jun  Jul  Aug  Sep  Oct  Nov  Dec 
    1.74 1.53 1.44 1.27 1.23 1.00 0.85 0.72 0.63 0.67 0.79 0.83 

``` r
apart <- abs(level_then / level_now - 1)
round(100 * c(in_2016 = median(apart[13:24]),
              later = median(apart[25:120]),
              largest_later = max(apart[25:120])))
```

          in_2016         later largest_later 
               24             3            32 

``` r
whens <- c("Level, now", "Level, then")
levels_seen <- data.frame(
  month = c(month, month[13:120]),
  level = c(level_now, level_then[13:120]) / 1000,
  when = factor(rep(whens, c(120, 108)), levels = whens))
ggplot(levels_seen, aes(month, level)) +
  geom_point(data = data.frame(month, level = monthly / 1000),
             colour = "#80868d", size = 1.2, na.rm = TRUE) +
  geom_line(aes(colour = when, linetype = when), linewidth = 0.8) +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(NULL, values = c("solid", "22")) +
  scale_y_log10(breaks = c(2.5, 5, 10, 20, 40)) +
  labs(x = NULL, y = "Cases (thousands)") +
  theme(legend.position = "top")
```

{{% lectures/then %}}
R's ready function: several peaks, and a start that is not empty
{{% /lectures/then %}}
{{% /lectures/code %}}

## What goes in February 2016

A blank month has no count of its own, so the months on both sides speak for it.

{{% lectures/walkthrough id="3" %}}
How many cases belong in February 2016?
<!--slot-->

1.  January 2016 had 29,672 cases. Take out January's factor to get
    its level.

    29,672 / 1.742 = 17,030

2.  March had 27,005.

    27,005 / 1.442 = 18,730

3.  The level stepped from one to the other by way of February, and neither side
    is more telling. Take the point halfway, as a ratio.

    √(17,030 × 18,730) = 17,860

4.  Put February's factor back.

    17,860 × 1.531 = 27,340

{{% lectures/result %}}

About 27,300 cases. The smoother, run over the whole series, gives
the same.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat{y}_2 = \gamma_2 \sqrt{\frac{y_1}{\gamma_1} \cdot
\frac{y_3}{\gamma_3}}$$

\(y_1\) and \(y_3\) are the counts beside the blank and \(\gamma\) the monthly
factors. This short form holds when the noise is zero.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
gap <- 14 # February 2016
sides <- monthly[gap + c(-1, 1)] # January and March
factors <- round(season[1:3], 3) # January, February, March
beside <- sides / factors[c(1, 3)]
between <- sqrt(prod(beside))
filled <- between * factors[2]
factors
```

    [1] 1.742 1.531 1.442

``` r
round(c(beside, between = between, filled = filled))
```

                    between  filled 
      17033   18727   17860   27344 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The number needs its range, for the level took two unseen steps, into February
and out of it.

{{% lectures/keynumber %}}
27,300
<!--slot-->

cases is our estimate for February 2016, with a 95% range of
20,600 to 36,300. Nobody reported it.

{{% /lectures/keynumber %}}

For September 2020 the model says 2,800, from
2,100 to 3,700.

<figure id="fig-blanks">
<img src="figures/fig-blanks-1.svg" alt="Two panels of monthly cases around the blanks. Around February 2016 the circle sits near 27,300 with a bar from 20,600 to 36,300; the triangle beside it has about the same height and a much longer bar, up to 46,400. Around September 2020 the circle sits near 2,800, between the recorded August and October, and the triangle is higher with a longer bar." loading="lazy">
<figcaption>Figure 3: The two blank months. Circle: the estimate now, with all later months. Triangle: the guess at the time. Bars: 95% ranges.</figcaption>
</figure>

<a href="#fig-blanks" class="quarto-xref">Figure 3</a> also shows what the filter could have said at the time. For February
2016 it was almost the same number, but its range ran from
16,100 to 46,400.
The later months narrow it. For September 2020 the guess at the time was
3,400.

Keep a filled number apart from the reports, and say so when it goes into a
total. The year 2016 comes to about
199,000
cases, of which about 27,000 are our estimate and
nobody's report.

{{% lectures/code %}}

``` r
gaps <- which(is.na(logs))
signal <- drop(smooth$smooth %*% model$Z) # level plus season
gap_doubt <- sapply(gaps, function(t) {
  drop(model$Z %*% smooth$var[t, , ] %*% model$Z)
})
half <- qnorm(0.975) * sqrt(gap_doubt + sizes[["noise"]])
fills <- data.frame(month = month[gaps], cases = exp(signal[gaps]),
  low = exp(signal[gaps] - half), high = exp(signal[gaps] + half))
# what could be said before the next month came in
then_fills <- t(sapply(gaps, function(g) {
  past <- KalmanRun(logs[1:(g - 1)], model, nit = -1,
                    update = TRUE)
  ahead <- KalmanForecast(1, attr(past, "mod"))
  half <- qnorm(0.975) * sqrt(ahead$var)
  exp(ahead$pred + c(cases = 0, low = -half, high = half))
}))
colnames(then_fills) <- c("cases", "low", "high")
data.frame(month = fills$month, round(fills[, -1]))
```

           month cases   low  high
    1 2016-02-01 27334 20579 36307
    2 2020-09-01  2755  2074  3660

``` r
round(then_fills)
```

         cases   low  high
    [1,] 27362 16150 46361
    [2,]  3380  2234  5114

``` r
stopifnot(abs(fills$cases[1] / filled - 1) < 0.001)
```

``` r
panels <- c("Around February 2016", "Around September 2020")
near <- c(10:18, 65:73)
around <- data.frame(month = month[near],
  cases = monthly[near] / 1000,
  panel = factor(rep(panels, each = 9), levels = panels))
whens <- c("Now", "At the time")
guesses <- data.frame(
  month = c(fills$month + 5, fills$month - 5),
  rbind(fills[, -1], then_fills) / 1000,
  when = factor(rep(whens, each = 2), levels = whens),
  panel = factor(rep(panels, 2), levels = panels))
ggplot(around, aes(month, cases)) +
  geom_line(colour = "#80868d", na.rm = TRUE) +
  geom_point(colour = "#5f6368", size = 2, na.rm = TRUE) +
  geom_pointrange(data = guesses, linewidth = 0.8, size = 0.6,
    aes(ymin = low, ymax = high, colour = when, shape = when)) +
  facet_wrap(~panel, ncol = 1, scales = "free") +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(NULL, values = c(16, 17)) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b") +
  labs(x = NULL, y = "Cases (thousands)") +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## Hide what we know

Nobody will ever tell us what February 2016 held. So we hide months that were
recorded, from 2016 to 2023, one at a time, fill each from the rest, and
compare. Four ways compete:

- our level and season model, its three sizes fitted again each time;
- halfway between the month before and the month after;
- the average of the same month in the year before and the year after;
- SSA, the method of
  [Three Things in One Line](/lectures/time-series/decomposition/): guess the
  hole, rebuild the series from its main shapes, take the rebuilt value, and
  repeat until it settles.[^5] We chose its window and number of shapes on
  2015 and 2024, which are not in the test.

{{% lectures/table %}}
<div class="table-scroll">

| Way of filling             | Middle miss | Average miss, cases |
|:---------------------------|------------:|--------------------:|
| Level and season model     |        6.2% |                 920 |
| Halfway between neighbours |        8.9% |               1,380 |
| SSA                        |        8.5% |               1,470 |
| Same month, years beside   |       49.7% |               5,370 |

</div>
<!--slot-->
Filling 94 hidden months. Half of the fills came closer than the middle miss.
{{% /lectures/table %}}

The model did best, and the same month in the years beside did badly: dengue's
level differs too much between years. The model is also a halfway rule, with the
calendar taken out first. That brought it closer than plain halfway by
460 cases a month on average, with plausible values from
130 to 670 (a 95% interval).

Did the ranges hold the truth? The 95% ranges held 90 of the
94 hidden counts.

All the misses
fell in a December or a January: the jump into January differs a lot from year
to year. The narrower
ranges were too wide: ranges meant to hold half the counts held
68%. The model expects misses shaped like a bell, and
dengue gives many small ones and a few large.

SSA gave no range, and it depends heavily on what we ask of it.

{{% lectures/takeaway %}}

Fill a blank with an estimate and its doubt, mark it as an estimate, and test
the way of filling on months whose answer you know.

{{% /lectures/takeaway %}}

These results are for single months. Longer holes are harder.

{{% lectures/deeper %}}
SSA's choices, and holes of three and six months
<!--slot-->

The loop used here follows Kondrashov and Ghil. Golyandina and Osipov fill gaps
another way, from the shapes of the complete windows.[^6] SSA has no
likelihood to choose the window and the number of shapes, so we hid months of
2015 and 2024 and took the choice that filled them best: a window of
12 months and 5 shapes. Here are other choices on the
test months, among them the recipe for trend and season from
[Three Things in One Line](/lectures/time-series/decomposition/).

{{% lectures/table %}}
<div class="table-scroll">

| Window, shapes          | Middle miss | Average miss |
|:------------------------|------------:|-------------:|
| 12 months, 5 (chosen)   |        8.5% |        1,470 |
| Trend and season recipe |       26.6% |        2,820 |
| 24 months, 16           |        7.9% |        1,030 |
| 24 months, 20           |        9.1% |        1,000 |

</div>
<!--slot-->
SSA under four choices, one hidden month at a time.
{{% /lectures/table %}}

The recipe keeps too few shapes to follow single months. Some settings come near
the model in average miss, but we know that only with the answers in view.

Now hide three or six months in a row, from every possible starting month.

{{% lectures/table %}}
<div class="table-scroll">

| Way of filling | 3 months | 6 months |
|:---------------|---------:|---------:|
| Model          |      12% |      20% |
| Straight line  |      12% |      19% |
| SSA            |      14% |      27% |

</div>
<!--slot-->
Middle miss for holes of several months.
{{% /lectures/table %}}

In the middle miss the model and a straight line between the ends (on
logarithms) are about level. The model's large misses are smaller: the root
mean square of its log misses is 0.20 against
0.26 for the line at three months, and 0.32 against
0.40 at six months. The model's 95% ranges now held less often
than promised, 90% and 87% of the hidden months.

A sentence for a report: "Missing months were estimated with a structural model
(random-walk level and monthly season, on logarithms; Kalman smoother); they are
marked as estimates and given with 95% ranges."

{{% lectures/code %}}

``` r
two_pass <- function(z) {
  slow <- ssa(z, 12, 1)
  slow + ssa(z - slow, 60, 2)
}
fill_with <- function(rebuild) {
  sapply(test, function(t) {
    x <- logs
    x[t] <- NA
    iterate(x, rebuild)[t]
  })
}
others <- cbind(
  recipe = score(fill_with(two_pass)),
  w24s16 = score(fill_with(function(z) ssa(z, 24, 16))),
  w24s20 = score(fill_with(function(z) ssa(z, 24, 20))))
round(others, 3)
```

             recipe   w24s16   w24s20
    middle    0.266    0.079    0.091
    cases  2817.890 1032.200 1002.674

``` r
holes <- function(len) {
  starts <- which(year %in% 2016:2023)
  starts <- starts[sapply(starts, function(a) {
    g <- a + 0:(len - 1)
    all(!is.na(logs[g])) && all(year[g] <= 2023)
  })]
  each <- lapply(starts, function(a) {
    g <- a + 0:(len - 1)
    x <- logs
    x[g] <- NA
    f <- fit_structural(x)
    m <- structural(f$par)
    s <- KalmanSmooth(x, m, nit = -1)
    est <- drop(s$smooth[g, ] %*% m$Z)
    V <- sapply(g, function(t) {
      drop(m$Z %*% s$var[t, , ] %*% m$Z) + f$par[3]
    })
    filled <- iterate(x,
      function(z) ssa(z, pick$window, pick$shapes))[g]
    line <- approx(which(!is.na(x)), x[!is.na(x)], g)$y
    cbind(model = est - logs[g], line = line - logs[g],
          ssa = filled - logs[g],
          inside = abs(est - logs[g]) <= 1.96 * sqrt(V))
  })
  all <- do.call(rbind, each)
  c(apply(abs(exp(all[, 1:3]) - 1), 2, median),
    sqrt(colMeans(all[, 1:3]^2)), mean(all[, "inside"]))
}
long <- sapply(c(3, 6), holes)
round(long, 3)
```

           [,1]  [,2]
    model 0.117 0.202
    line  0.119 0.194
    ssa   0.144 0.274
    model 0.200 0.315
    line  0.263 0.402
    ssa   0.267 0.536
          0.903 0.869

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# rebuild a series from the r main shapes in windows of length L
ssa <- function(x, L, r) {
  X <- t(embed(x, L))[L:1, ]
  s <- svd(X, nu = r, nv = r)
  M <- s$u %*% (s$d[1:r] * t(s$v))
  week <- row(M) + col(M) - 1 # here: the month in each cell
  as.vector(rowsum(c(M), c(week))) / tabulate(week)
}
# fill the gaps, rebuild, fill again, until nothing moves
iterate <- function(x, rebuild, close = 1e-4) {
  gap <- is.na(x)
  t <- seq_along(x)
  x[gap] <- approx(t[!gap], x[!gap], t[gap], rule = 2)$y
  for (turn in 1:500) {
    new <- rebuild(x)[gap]
    moved <- max(abs(new - x[gap]))
    x[gap] <- new
    if (moved < close) break
  }
  x
}
```

``` r
practice <- which(!is.na(logs) & year %in% c(2015, 2024))
ssa_miss <- function(t, L, r) { # hide month t and fill it
  x <- logs
  x[t] <- NA
  iterate(x, function(z) ssa(z, L, r))[t] - logs[t]
}
tried <- expand.grid(window = c(12, 24, 36, 48),
                     shapes = c(3, 5, 7, 9, 11, 13, 16, 20))
tried <- subset(tried, shapes < window)
tried$miss <- mapply(function(L, r) {
  sqrt(mean(sapply(practice, ssa_miss, L = L, r = r)^2))
}, tried$window, tried$shapes)
pick <- tried[which.min(tried$miss), ]
pick
```

      window shapes      miss
    5     12      5 0.1549854

``` r
test <- which(!is.na(logs) & year %in% 2016:2023)
fill_one <- function(t) {
  x <- logs
  x[t] <- NA # hidden
  f <- fit_structural(x)
  m <- structural(f$par)
  s <- KalmanSmooth(x, m, nit = -1)
  V <- drop(m$Z %*% s$var[t, , ] %*% m$Z) + f$par[3]
  c(model = sum(m$Z * s$smooth[t, ]), sd = sqrt(max(V, 0)),
    halfway = approx(which(!is.na(x)), x[!is.na(x)], t)$y,
    ssa = logs[t] + ssa_miss(t, pick$window, pick$shapes),
    beside = log(mean(monthly[t + c(-12, 12)], na.rm = TRUE)))
}
tries <- as.data.frame(t(sapply(test, fill_one)))
ways <- c("model", "halfway", "ssa", "beside")
score <- function(fill) { # fills on the log scale
  off <- abs(exp(fill) - monthly[test])
  c(middle = median(off / monthly[test]), cases = mean(off))
}
scores <- sapply(tries[ways], score)
round(scores, 3)
```

             model  halfway      ssa   beside
    middle   0.062    0.089    0.085    0.497
    cases  919.389 1381.106 1473.394 5373.920

``` r
true <- logs[test]
within <- function(level) {
  abs(tries$model - true) <= qnorm(0.5 + level / 2) * tries$sd
}
c(months = length(test), inside95 = sum(within(0.95)))
```

      months inside95 
          94       90 

``` r
round(c(half = mean(within(0.5)), most = mean(within(0.8))), 2)
```

    half most 
    0.68 0.93 

``` r
month[test][!within(0.95)]
```

    [1] "2016-01-01" "2018-12-01" "2019-01-01" "2021-12-01"

``` r
# is the model really closer than halfway? blocks of 6 months
gain_cases <- abs(exp(tries$halfway) - monthly[test]) -
  abs(exp(tries$model) - monthly[test])
set.seed(9)
redraw <- replicate(5000, {
  start <- sample(length(test) - 5, 16, replace = TRUE)
  i <- rep(start, each = 6) + 0:5
  mean(gain_cases[i][seq_along(test)])
})
edge <- quantile(redraw, c(0.025, 0.975))
round(c(gain = mean(gain_cases), edge))
```

     gain  2.5% 97.5% 
      462   128   675 

{{% lectures/then %}}
SSA's choices, and holes of three and six months
{{% /lectures/then %}}
{{% /lectures/code %}}

## One line, and thirty-three

The officer types the two estimates into the sheet, in another colour, each with
its range. "February," you tell the doctor, "probably brought about
27,000 cases."

We followed one hidden level under one line, the whole country's. That line is a
sum over thirty-three provinces, each with a level and a season of its own. Do
they move together, and do thirty-three series know more than one? That is
[Thirty-Three Provinces](/lectures/time-series/many/).

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0).

[^2]: Kalman, R. E. (1960). A new approach to linear filtering and
    prediction problems. *Journal of Basic Engineering*, 82(1), 35-45.
    <https://doi.org/10.1115/1.3662552>

[^3]: Harvey, A. C. (1990). *Forecasting, Structural Time Series Models and
    the Kalman Filter*. Cambridge University Press.
    <https://doi.org/10.1017/CBO9781107049994>. Durbin, J., & Koopman, S. J.
    (2012). *Time Series Analysis by State Space Methods* (2nd ed.). Oxford
    University Press.
    <https://doi.org/10.1093/acprof:oso/9780199641178.001.0001>

[^4]: Harvey, A. C., & Durbin, J. (1986). The effects of seat belt
    legislation on British road casualties: a case study in structural time
    series modelling. *Journal of the Royal Statistical Society. Series A*,
    149(3), 187. <https://doi.org/10.2307/2981553>

[^5]: Golyandina, N. (2020). Particularities and commonalities of singular
    spectrum analysis as a method of time series analysis and signal
    processing. *WIREs Computational Statistics*, 12(4), e1487.
    <https://doi.org/10.1002/wics.1487>. Its section on gap filling describes
    this loop and the choice of its settings by hiding values. Free version:
    <https://arxiv.org/abs/1907.02579>.

[^6]: Kondrashov, D., & Ghil, M. (2006). Spatio-temporal filling of
    missing points in geophysical data sets. *Nonlinear Processes in
    Geophysics*, 13(2), 151-159. <https://doi.org/10.5194/npg-13-151-2006>.
    Golyandina, N., & Osipov, E. (2007). The "Caterpillar"-SSA method for
    analysis of time series with missing values. *Journal of Statistical
    Planning and Inference*, 137(8), 2642-2653.
    <https://doi.org/10.1016/j.jspi.2006.05.014>
