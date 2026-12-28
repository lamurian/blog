---
title: The Heat and the Day After
description: >-
  A hot day may take lives today, tomorrow, or only bring a death forward by a
  week. We add up an effect that is spread over days, with fourteen years of
  daily deaths in Chicago.
date: 2021-05-29T00:00:00.000Z
weight: 90
tags:
  - time-series
  - regression
  - heat
  - mortality
  - simulation
  - r
math: true
params:
  kind: lecture
---


On 15 July 1995, during a heat wave, 411 people died
in Chicago. A usual day there saw about 115 deaths.

The nurse at health centre 5 has come across that summer in some reading and
brings it to you at the [district health officer's
office](/lectures/time-series/order/). "What does one hot day do to people?" the
nurse asks.

One day adds too few people at a health centre to notice. So we turn to
Chicago, where our file holds, for each of the 5,114 days
from 1987 to 2000, the number of people who died and the day's average
temperature.[^1] Who they were is not in the file.

<figure id="fig-july">
<img src="figures/fig-july-1.svg" alt="Two panels over June to August 1995. Upper panel, daily average temperature, with a sharp peak of 33.3 degrees on 13 July. Lower panel, deaths a day, flat near 110 except for a tall spike reaching 411 on 15 July." loading="lazy">
<figcaption>Figure 1: Chicago, summer 1995. The worst day for deaths came after the hottest days.</figcaption>
</figure>

The hottest day of that July was the 13th, with an average temperature of
33.3 °C, and the deaths peaked two days later
(<a href="#fig-july" class="quarto-xref">Figure 1</a>). The medical examiner recorded 514 deaths that month as related to
heat.[^2] We want to know **how much of its effect falls on the day itself, how much on the days
after, and how to add the two up**.

{{% lectures/code %}}

``` r
chicago <- read.csv("../../data/chicago.csv")
day <- as.Date(chicago$date)
deaths <- chicago$deaths
temp <- chicago$temperature # the day's average, degrees C
usually <- mean(deaths)
c(days = length(deaths), deaths_a_day = usually,
  blank = sum(is.na(temp)))
```

            days deaths_a_day        blank 
       5114.0000     115.4189       0.0000 

``` r
at <- function(x) which(day == as.Date(x))
```

``` r
summer <- day >= as.Date("1995-06-01") &
  day <= as.Date("1995-08-31")
panels <- c("Temperature (\u00b0C)", "Deaths a day")
july <- data.frame(day = rep(day[summer], 2),
  value = c(temp[summer], deaths[summer]),
  panel = factor(rep(panels, each = sum(summer)),
                 levels = panels))
peaks <- data.frame(
  day = as.Date(c("1995-07-13", "1995-07-15")),
  value = c(temp[at("1995-07-13")], deaths[at("1995-07-15")]),
  label = c("13 July", "15 July"),
  panel = factor(panels, levels = panels))
ggplot(july, aes(day, value)) +
  geom_line(colour = "#0f7981", linewidth = 0.7) +
  geom_point(data = peaks, size = 2.5, colour = "#8a4b00") +
  geom_text(data = peaks, aes(label = label), hjust = -0.15) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_x_date(breaks = as.Date(c("1995-06-01", "1995-07-01",
    "1995-08-01")), labels = c("1 June", "1 July", "1 Aug")) +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## Hot days look safe

First we set each day's deaths against the same day's temperature, over all
fourteen years. The [correlation](/lectures/biostatistics/cor/) is
−0.37, which says that warmer days had *fewer* deaths.

The season is behind this, as it was with
[rain and dengue](/lectures/time-series/regression/). January averaged
128 deaths a day and July
109.

The cure is to compare each day with the days around it. We draw a very smooth
curve through the fourteen years, a [spline](/lectures/statistics/curves/) that
follows winters and summers but is too stiff to follow a single week, and we
allow for the day of the week. Together they say how many deaths to expect on a
day like this one. As with the small weekly counts, each influence
*multiplies* that number.[^3]

Now temperature gets a bending curve of its own, still matched only with the
same day's deaths. A day of 30 °C goes with 1.15 times the
deaths of a day of 20 °C. A bitter day of −10 °C goes with
0.96 times, slightly fewer. So
far cold looks harmless, though we have only looked at the day itself.

{{% lectures/deeper %}}
The count model and the slow curve
<!--slot-->

The count \(Y_t\) on day \(t\) has mean \(\mu_t\) with

$$\log \mu_t = a + s(t) + w_{d(t)} + f(x_t)$$

\(s(t)\) is a natural spline of the date with 8 degrees of freedom for each
year, \(w_{d(t)}\) the day of the week and \(f\) a quadratic spline of the
day's temperature <span class="lc-nowrap">\(x_t\),</span> bending at its 10th, 75th and 90th percentiles. The
counts scatter a little more than a
[Poisson](/lectures/biostatistics/glm/) count would, so we use quasi-Poisson:
the same curve, with every standard error multiplied by the square root of the
extra scatter, the [overdispersion](/lectures/statistics/counts/).

The squared leftovers, scaled, average 1.30,
where Poisson promises 1. The stiffness of the slow curve is our choice. Too
stiff and the season leaks into the temperature curve; too loose and it
swallows the hot spells we are after. Around seven or eight degrees of freedom
a year is usual for daily deaths.

{{% lectures/code %}}

``` r
round(c(scatter = summary(today)$dispersion,
  knots = quantile(temp, c(0.1, 0.75, 0.9))), 2)
```

      scatter knots.10% knots.75% knots.90% 
          1.3      -3.9      19.4      23.9 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# every day, its deaths against its own temperature
raw <- cor(deaths, temp)
raw
```

    [1] -0.3684807

``` r
month <- as.numeric(format(day, "%m"))
round(rbind(deaths = tapply(deaths, month, mean),
            temperature = tapply(temp, month, mean)))
```

                  1   2   3   4   5   6   7   8   9  10  11  12
    deaths      128 123 120 114 111 109 109 107 109 114 116 125
    temperature  -4  -2   4   9  15  21  23  22  18  11   4  -2

``` r
library(splines)
weekday <- factor(format(day, "%u")) # 1 Monday to 7 Sunday
# a smooth curve through the years: 8 bends' worth for each year
slow <- ns(seq_along(deaths), df = 8 * 14)
# a bending curve for temperature, the same shape all chapter
curve_at <- function(share) {
  knots <- quantile(temp, share)
  function(x) bs(x, knots = knots, degree = 2,
                 Boundary.knots = range(temp))
}
shape <- curve_at(c(0.1, 0.75, 0.9))
today <- glm(deaths ~ slow + weekday + shape(temp),
             family = quasipoisson)
# factor on deaths at temperatures x against ref, same day only
same_day <- function(x, ref) {
  b <- coef(today)[grep("shape", names(coef(today)))]
  d <- shape(x) - shape(rep(ref, length(x)))
  exp(drop(d %*% b))
}
round(same_day(c(-10, 0, 30), ref = 20), 3)
```

    [1] 0.961 0.950 1.152

{{% lectures/then %}}
The count model and the slow curve
{{% /lectures/then %}}
{{% /lectures/code %}}

## A hot day does not end at midnight

A river on Tuesday carries some of Tuesday's rain and some of what fell on
Monday and Sunday. Deaths may carry the weather of several days in
the same way. So we give today's
temperature a factor, yesterday's another, and so on back. The gap in time is
the [lag](/lectures/time-series/order/), and an effect shared out over many lags
is a **distributed lag**. To put the days together, we multiply the factors.

Suppose for now that we know the factors. Each compares a day with a mild one
of 25.3 °C, the temperature after which Chicago saw the fewest deaths.

{{% lectures/walkthrough id="1" %}}
What did three hot days put on 15 July?
<!--slot-->

1.  Had the weather been mild all along, we would expect this many deaths on
    that July Saturday.

    109

2.  The day itself averaged 30.0 °C. Its same-day factor is

    1.04

3.  The day before averaged 33.1 °C. Its factor a day later is

    1.39

4.  Two days before it was 33.3 °C. Its factor two days later is

    1.40

5.  Multiply.

    109 × 1.04 × 1.39 × 1.40 =
    221

{{% lectures/result %}}

Three days of heat raise the expectation from 109 to about
221. The city saw 411.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\mu_t = \mu^{0}_t \times F_0 \times F_1 \times F_2$$

\(\mu^{0}_t\) is the number expected after mild weather and \(F_k\) the factor
of the temperature \(k\) days before.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
i <- at("1995-07-15")
temps <- temp[i - 0:2] # that day, the day before, two before
f <- sapply(0:2, function(k) {
  ratio(m, temps[k + 1], mild, k)$ratio
})
all_f <- sapply(0:21, function(k) {
  ratio(m, temp[i - k], mild, k)$ratio
})
fitted_day <- fitted(m$fit)[[as.character(i)]]
base_day <- fitted_day / prod(all_f) # had every day been mild
round(c(temps = temps, factors = f), 2)
```

      temps1   temps2   temps3 factors1 factors2 factors3 
       30.00    33.10    33.30     1.04     1.39     1.40 

``` r
round(c(mild_days = base_day, three = base_day * prod(f),
        all = fitted_day, seen = deaths[i]))
```

    mild_days     three       all      seen 
          109       221       244       411 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

With three weeks of lags, the model expects 244, still far short
of 411. The file has no humidity, no night temperatures and nothing
about who was alone. And our model lets each hot day add its own share, while a
week of heat may do more than the sum of its days.

Now follow one hot day forwards instead. In the model, a day of 30 °C is
followed by
4% more deaths that day,
13% the next, 13% two days
later and 7% three days later. Take each share of the
109 deaths of a mild July day, and add.

{{% lectures/keynumber %}}
41
<!--slot-->

extra deaths went with one day of 30 °C in Chicago, over that day and the next
three, on top of about 437 (95% confidence interval
37 to 45).

{{% /lectures/keynumber %}}

An evening count sees only the first of these four days.

{{% lectures/takeaway %}}

In Chicago a day of 30 °C went with about 41 extra deaths over four
days, and only about 5 of them came on the day
itself.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
lagged <- function(x, k) c(rep(NA, k), head(x, length(x) - k))
# a curve over the days since, 0 to L, bending most early on
day_curve <- function(L) {
  bends <- exp((1 + log(L)) * (1:3) / 4 - 1)
  ns(0:L, knots = bends, intercept = TRUE,
     Boundary.knots = c(0, L))
}
# cross the two curves: one column for each pair of pieces
crossed <- function(x, L, curve = shape) {
  B <- curve(x)
  C <- day_curve(L)
  do.call(cbind, lapply(seq_len(ncol(B)), function(j) {
    sapply(0:L, function(k) lagged(B[, j], k)) %*% C
  }))
}
fit_lags <- function(y, L = 21, curve = shape, per_year = 8,
                     more = NULL) {
  W <- crossed(temp, L, curve)
  smooth <- ns(seq_along(y), df = per_year * 14)
  X <- cbind(smooth, more)
  fit <- glm(y ~ X + weekday + W, family = quasipoisson)
  i <- grep("^W", names(coef(fit)))
  list(fit = fit, b = coef(fit)[i], V = vcov(fit)[i, i],
       C = day_curve(L), curve = curve, L = L)
}
# factor on deaths, temperature x against ref, for the days
# since in `lags`, all multiplied together; 95% interval
ratio <- function(m, x, ref, lags = 0:m$L) {
  d <- m$curve(x) - m$curve(rep(ref, length(x)))
  A <- d %x% t(colSums(m$C[lags + 1, , drop = FALSE]))
  est <- drop(A %*% m$b)
  se <- sqrt(rowSums((A %*% m$V) * A))
  data.frame(temp = x, ratio = exp(est),
             low = exp(est - 1.96 * se),
             high = exp(est + 1.96 * se))
}
m <- fit_lags(deaths) # up to 21 days after
grid <- seq(-20, 32, 0.1)
# the temperature with the fewest deaths after it
mild <- grid[which.min(ratio(m, grid, 20)$ratio)]
mild
```

    [1] 25.3

{{% lectures/then %}}
What did three hot days put on 15 July?
{{% /lectures/then %}}

``` r
# one day of 30 degrees, followed for that day and three more
four <- sapply(0:3, function(k) ratio(m, 30, mild, k)$ratio)
extra <- base_day * sum(four - 1)
# its standard error, by the delta method
A <- (shape(30) - shape(mild)) %x% m$C[1:4, ]
g <- base_day * drop(t(A) %*% exp(A %*% m$b))
extra_se <- sqrt(drop(t(g) %*% m$V %*% g))
round(c(four, extra = extra, low = extra - 1.96 * extra_se,
        high = extra + 1.96 * extra_se), 3)
```

                                 extra    low   high 
     1.043  1.135  1.127  1.072 41.159 37.123 45.196 

{{% /lectures/code %}}

## Two curves, crossed

The factors have to come from the data. Each depends on how warm the day was and
on how long ago it was. Temperature needs a bending curve, because both ends of the
thermometer may do harm. Time needs one too, because an effect rises and fades.
We **cross** the two curves and get a surface over temperature and days. The
building block is a **cross-basis**, and the model a **distributed lag
non-linear model**.[^4]

The heights are estimated from all fourteen years at once. We did not tune the
settings on our data; we took them from a study of 384 places.[^5]

<figure id="fig-surface">
<img src="figures/fig-surface-1.svg" alt="A map with temperature from minus 20 to 32 degrees across and 0 to 21 days since going up. A dark brown block of many more deaths stands at the right, above 29 degrees, in the lowest four rows. On the cold and cool side the bottom row shows fewer deaths, and above it a wide band of a few percent more reaches from 1 day to about 13." loading="lazy">
<figcaption>Figure 2: Deaths against those after a day of 25.3 degrees, by the temperature of a day (across) and the days since (up).</figcaption>
</figure>

Read <a href="#fig-surface" class="quarto-xref">Figure 2</a> up a column. For a very hot day, on the right, the dark
colour sits in the bottom rows: that day and the next few. For a cold day, on
the left, the bottom row shows nothing extra. The warm colour starts a day or so
later and lasts for two weeks. <a href="#fig-lags" class="quarto-xref">Figure 3</a> cuts two columns out of the map.

<figure id="fig-lags">
<img src="figures/fig-lags-1.svg" alt="Two panels, deaths factor against days since. A day of 30 degrees: about 1.04 on the day, 1.13 one day later, back to 1 by day 6 and slightly below 1 after day 17. A day of minus 10 degrees: below 1 on the day, rising to 1.08 two days later, then slowly falling to 1 by day 19." loading="lazy">
<figcaption>Figure 3: Heat acts at once and is soon over. Cold starts late and lasts. Bands are 95% confidence intervals.</figcaption>
</figure>

Now multiply all the factors of one temperature, from the day itself to three
weeks later. <a href="#fig-u" class="quarto-xref">Figure 4</a> draws that product for every temperature.

<figure id="fig-u">
<img src="figures/fig-u-1.svg" alt="Factor on deaths against temperature from minus 20 to 32 degrees. The solid line, counting 22 days, is U shaped: about 1.29 at minus 10, lowest at 25.3 degrees, then rising steeply to 1.45 at 30. The dashed line, same day only, stays close to 1 on the cold side and rises only in the heat." loading="lazy">
<figcaption>Figure 4: With later days counted, a U. With the day alone, no cold side.</figcaption>
</figure>

The cold side is back. A day of −10 °C comes to
1.29 (95% confidence interval 1.20 to
1.39), and a day of 30 °C to 1.45
(1.28 to 1.64). Very roughly, one such cold
day goes with extra deaths worth 27% of one ordinary
day's, spread over three weeks, and one such hot day with
39%.

Cool days are far more common than hot ones. Across those 384 places, far
more deaths were put down to cold than to heat, and most of those to days that
were only cool.

{{% lectures/deeper %}}
Building the cross-basis by hand
<!--slot-->

Write the temperature curve as \(K\) pieces \(b_j(x)\) and the curve over lags
as \(M\) pieces <span class="lc-nowrap">\(c_m(\ell)\).</span> Here both have 5. Each pair gets one column:

$$W_{t,jm} = \sum_{\ell=0}^{L} b_j(x_{t-\ell}) \, c_m(\ell)$$

The model is \(\log \mu_t = a + s(t) + w_{d(t)} + \sum_{j,m} \theta_{jm} W_{t,jm}\),
an ordinary `glm` with 25 extra columns. The effect of temperature \(x\) at lag
<span class="lc-nowrap">\(\ell\),</span> against a reference <span class="lc-nowrap">\(x_0\),</span> is

$$d_j = b_j(x) - b_j(x_0)$$

$$\log F(x, \ell) = \sum_{j,m} \theta_{jm} \, d_j \, c_m(\ell)$$

The cumulative effect sums this over \(\ell\) from 0 to \(L\) before taking
the exponential. Its variance follows from the covariance matrix of the
<span class="lc-nowrap">\(\theta_{jm}\),</span> since it is a sum of them with known weights. Lags run to
<span class="lc-nowrap">\(L = 21\),</span> the curve over lags is a natural cubic spline with an intercept and
three knots evenly spaced on a log scale, and the first 21 days drop out.

The walkthrough's arithmetic is the model's own. For 15 July, multiplying the
factors of all 22 days gives 2.24, and working from the model's
25 columns gives 2.24.

The package `dlnm` does all of this and more; we use only `splines` and `glm`
so that nothing is hidden. In the study of 384 places, fewest deaths came at
about the 80th to 90th percentile of temperature in temperate places. Our
25.3 °C is higher, the 94th. The lowest
point of such a curve moves with the settings, so do not make much of it.

{{% lectures/code %}}

``` r
W <- crossed(temp, 21)
flat <- matrix(shape(mild), nrow = 1) %x%
  matrix(colSums(m$C), nrow = 1)
by_model <- exp(sum((W[i, ] - flat) * m$b))
c(by_model = by_model, by_lags = prod(all_f))
```

    by_model  by_lags 
    2.235281 2.235281 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
map <- do.call(rbind, lapply(0:21, function(k) {
  cbind(ratio(m, seq(-20, 32, 0.5), mild, k), after = k)
}))
classes <- c("Fewer, over 3%", "Fewer, 1 to 3%", "Within 1%",
             "More, 1 to 3%", "More, 3 to 8%", "More, 8 to 20%",
             "More, over 20%")
map$class <- cut(100 * (map$ratio - 1), labels = classes,
                 breaks = c(-Inf, -3, -1, 1, 3, 8, 20, Inf))
fills <- c("#0f7981", "#8cc0c4", "#e9e9e4", "#f2d9b5",
           "#dca05c", "#a96218", "#5a2f00")
ggplot(map, aes(temp, after, fill = class)) +
  geom_raster() +
  scale_fill_manual(NULL, values = setNames(fills, classes),
                    drop = FALSE) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0), breaks = c(0, 7, 14, 21)) +
  guides(fill = guide_legend(ncol = 2)) +
  labs(x = "Temperature of a day (\u00b0C)",
       y = "Days since that day")
```

``` r
kinds <- c("A day of 30 \u00b0C", "A day of \u221210 \u00b0C")
slices <- do.call(rbind, lapply(1:2, function(j) {
  do.call(rbind, lapply(0:21, function(k) {
    cbind(ratio(m, c(30, -10)[j], mild, k), after = k,
          kind = kinds[j])
  }))
}))
slices$kind <- factor(slices$kind, levels = kinds)
ggplot(slices, aes(after, ratio)) +
  geom_hline(yintercept = 1, linewidth = 0.4) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.25) +
  geom_line(colour = "#0f7981", linewidth = 0.8) +
  facet_wrap(~kind, ncol = 1) +
  scale_x_continuous(breaks = c(0, 3, 7, 14, 21)) +
  labs(x = "Days since that day", y = "Factor on deaths")
```

``` r
cold_all <- ratio(m, -10, mild)
hot_all <- ratio(m, 30, mild)
round(rbind(cold_all, hot_all), 2)
```

      temp ratio  low high
    1  -10  1.29 1.20 1.39
    2   30  1.45 1.28 1.64

``` r
# the shares of extra deaths, added over the 22 days
shares <- sapply(c(-10, 30), function(x) {
  sum(sapply(0:21, function(k) ratio(m, x, mild, k)$ratio - 1))
})
round(shares, 2)
```

    [1] 0.27 0.39

``` r
x <- seq(-20, 32, 0.25)
ways <- c("Day itself and 21 after", "Day itself only")
u <- rbind(
  cbind(ratio(m, x, mild), way = ways[1]),
  data.frame(temp = x, ratio = same_day(x, mild), low = NA,
             high = NA, way = ways[2]))
u$way <- factor(u$way, levels = ways)
ggplot(u, aes(temp, ratio, colour = way, linetype = way)) +
  geom_hline(yintercept = 1, linewidth = 0.4) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.2, colour = NA) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(NULL, values = c("solid", "dashed")) +
  coord_cartesian(ylim = c(0.8, 2.2)) +
  labs(x = "Temperature (\u00b0C)", y = "Factor on deaths")
```

{{% lectures/then %}}
Building the cross-basis by hand
{{% /lectures/then %}}
{{% /lectures/code %}}

## We hide a delay and try to find it

A surface this flexible can draw shapes that are not there, so we test it where
the answer is known. We keep Chicago's real temperatures and **simulate** the
deaths. In this simulated city each degree above 22 °C raises deaths for four
days and lowers them a little for the nine days after, as if some had been
brought forward. The model is told none of this.

<figure id="fig-sim">
<img src="figures/fig-sim-1.svg" alt="Simulated data, two panels. Lag by lag, the found curve follows the planted one: about 1.12 one day after, a little below 1 from about day 5 to day 12, then close to 1. Added up, both rise to about 1.4 by day 3 and then fall back: planted 1.25, found 1.28 after three weeks." loading="lazy">
<figcaption>Figure 5: Simulated deaths, day of 30 against 22 degrees: planted truth (dashed), found (solid, 95% band).</figcaption>
</figure>

The model finds the delay and the dip (<a href="#fig-sim" class="quarto-xref">Figure 5</a>). Over the first four days the
planted factor is 1.44 and it finds 1.41. A model that looks only
at the same day says 1.24, where the truth for that day is
1.10. That is a test of the method and says nothing about
Chicago.

{{% lectures/code %}}

``` r
# made-up deaths on Chicago's real temperatures
hot <- pmax(temp - 22, 0)
truth <- c(0.012, 0.016, 0.012, 0.006, rep(-0.002, 9)) # lags 0-12
past <- sapply(0:12, function(k) lagged(hot, k))
past[is.na(past)] <- 0
winter <- 0.1 * cos(2 * pi * seq_along(temp) / 365.25)
set.seed(1995)
made_up <- rpois(length(temp),
                 110 * exp(winter + drop(past %*% truth)))
sim <- fit_lags(made_up)
# day 30 against day 22, lag by lag and added up
planted <- c(truth, rep(0, 9)) * (30 - 22)
found <- function(lags) ratio(sim, 30, 22, lags)
round(rbind(planted = exp(planted[1:8]),
  found = sapply(0:7, function(k) found(k)$ratio)), 3)
```

             [,1]  [,2]  [,3]  [,4]  [,5]  [,6]  [,7]  [,8]
    planted 1.101 1.137 1.101 1.049 0.984 0.984 0.984 0.984
    found   1.097 1.123 1.094 1.045 1.011 0.993 0.986 0.984

``` r
first4 <- c(planted = exp(sum(planted[1:4])),
            found = found(0:3)$ratio)
whole <- c(planted = exp(sum(planted)), found = found(0:21)$ratio)
# a model that looks only at the same day
naive <- glm(made_up ~ slow + weekday + shape(temp),
             family = quasipoisson)
b_naive <- coef(naive)[grep("shape", names(coef(naive)))]
naive30 <- exp(sum((shape(30) - shape(22)) * b_naive))
round(rbind(first4, whole), 2)
```

           planted found
    first4    1.44  1.41
    whole     1.25  1.28

``` r
round(c(same_day_only = naive30), 2)
```

    same_day_only 
             1.24 

``` r
views <- c("Each day after (simulated)", "Added up (simulated)")
check <- do.call(rbind, lapply(0:21, function(k) {
  rbind(
    data.frame(found(k), view = views[1], after = k,
               planted = exp(planted[k + 1])),
    data.frame(found(0:k), view = views[2], after = k,
               planted = exp(sum(planted[1:(k + 1)]))))
}))
check$view <- factor(check$view, levels = views)
ggplot(check, aes(after, ratio)) +
  geom_hline(yintercept = 1, linewidth = 0.4) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.25) +
  geom_line(colour = "#0f7981", linewidth = 0.8) +
  geom_line(aes(y = planted), colour = "#8a4b00",
            linetype = "dashed", linewidth = 0.8) +
  facet_wrap(~view, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = c(0, 3, 7, 14, 21)) +
  labs(x = "Days since the hot day", y = "Factor on deaths")
```

{{% /lectures/code %}}

## Some deaths may only be brought forward

Some who die in a heat wave may have been so ill that they would have died
within days anyway. This is called **harvesting**, or more gently **mortality
displacement**. Then the weeks after have fewer deaths than usual, like the
month after a bill paid early, and the added-up factor falls back, as in the
lower panel of <a href="#fig-sim" class="quarto-xref">Figure 5</a>.

<figure id="fig-bend">
<img src="figures/fig-bend-1.svg" alt="Added-up factor on deaths by days counted, three models. All rise steeply to about 1.5 within a week. With 21 days allowed the curve then falls to 1.45. With 14 days it ends at 1.66 and with 30 days at 1.62, with no comparable fall." loading="lazy">
<figcaption>Figure 6: A day of 30 degrees. The fall depends on how far ahead the model may look.</figcaption>
</figure>

With the real deaths, the model that looks 21 days ahead peaks at 1.58
and comes down to 1.45. That looks like harvesting. But let it look
14 or 30 days ahead and the fall all but vanishes (<a href="#fig-bend" class="quarto-xref">Figure 6</a>). So we go back to
counting, around the one heat wave everybody remembers.

{{% lectures/walkthrough id="2" %}}
Did the weeks after the heat wave give any deaths back?
<!--slot-->

1.  For each week, take as expected the deaths of the same dates, and a week
    either side, in 1993, 1994, 1996 and 1997.

2.  The week of 14 to 20 July: deaths seen, minus deaths expected.

    1,576 − 738 = 838

3.  Do the same for each of the three weeks after.

    747 − 739 = 8

    720 − 731 = −11

    734 − 738 = −4

4.  Add those three.

    −7

{{% lectures/result %}}

After 838 extra deaths in one week, the next three weeks fell
short of usual by only 7.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# expected: the same dates, a week either side, in other years
same_dates <- function(x, years) {
  mean(sapply(years, function(y) {
    centre <- as.Date(paste0(y, format(x, "-%m-%d")))
    mean(deaths[abs(day - centre) <= 7])
  }))
}
starts <- as.Date("1995-07-14") + c(0, 7, 14, 21)
in_week <- function(s) day >= s & day < s + 7
seen <- sapply(1:4, function(w) sum(deaths[in_week(starts[w])]))
expect <- function(years) {
  round(sapply(1:4, function(w) {
    sum(sapply(starts[w] + 0:6, same_dates, years = years))
  }))
}
near <- expect(c(1993, 1994, 1996, 1997))
over <- seen - near
rbind(seen = seen, expected = near, extra = over)
```

             [,1] [,2] [,3] [,4]
    seen     1576  747  720  734
    expected  738  739  731  738
    extra     838    8  -11   -4

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

What counts as usual changes that answer. With other sets of years, the three
weeks give back up to about one death in 8 of the first
week's extra. A study with a smoother method, over 50 days, put 26% of 692
extra deaths that summer down to deaths brought forward.[^6] It also found
that Black residents were at higher risk, and that fewer of their deaths had
merely been brought forward.

So some deaths were probably early by a few days, and most were not made up for
within three weeks. Those who died early lost those days too.

{{% lectures/deeper %}}
How much do our choices matter?
<!--slot-->

We change one choice at a time. The reference stays at 25.3 °C.

{{% lectures/table %}}
<div class="table-scroll">

| Choice                    | Heat, 4 days | Heat, all | Cold, all |
|:--------------------------|-------------:|----------:|----------:|
| As above                  |         1.43 |      1.45 |      1.29 |
| Delays up to 14 days      |         1.43 |      1.66 |      1.27 |
| Delays up to 30 days      |         1.42 |      1.62 |      1.32 |
| Slow curve 4 a year       |         1.42 |      1.34 |      1.32 |
| Slow curve 10 a year      |         1.43 |      1.47 |      1.25 |
| Other temperature knots   |         1.37 |      1.30 |      1.25 |
| Ozone and particles added |         1.42 |      1.43 |      1.29 |
| Without summer 1995       |         1.20 |      1.31 |      1.24 |

</div>
<!--slot-->
Factors on deaths: heat is 30 degrees, cold is -10.
{{% /lectures/table %}}

The first four days of heat hardly move with the settings. The total over all
days does, and it is the part to distrust. Leaving out the summer of 1995
moves everything about heat: one extreme week carries much of what we know
about days this hot. Adding ozone and particles in the air changes little, though
the particle readings are blank on 251 days.

With the later days in the model, the extra scatter is
1.12, where Poisson promises 1. The leftovers of
one day and the next correlate at
0.03, so memory left
in the counts is slight. In a report, give the lag length, both curves, the
slow curve, the reference temperature, the cumulative effect with its interval,
and what happens when these change.

{{% lectures/code %}}

``` r
summer95 <- day >= as.Date("1995-06-01") &
  day <= as.Date("1995-08-31")
hidden <- deaths
hidden[summer95] <- NA
models <- list(
  "As above" = m,
  "Delays up to 14 days" = m14,
  "Delays up to 30 days" = m30,
  "Slow curve 4 a year" = fit_lags(deaths, per_year = 4),
  "Slow curve 10 a year" = fit_lags(deaths, per_year = 10),
  "Other temperature knots" =
    fit_lags(deaths, curve = curve_at(c(0.1, 0.5, 0.9))),
  "Ozone and particles added" = fit_lags(deaths,
    more = cbind(chicago$ozone, chicago$pm10)),
  "Without summer 1995" = fit_lags(hidden))
checks <- t(sapply(models, function(mm) {
  c(four = ratio(mm, 30, mild, 0:3)$ratio,
    hot = ratio(mm, 30, mild)$ratio,
    cold = ratio(mm, -10, mild)$ratio)
}))
round(checks, 2)
```

                              four  hot cold
    As above                  1.43 1.45 1.29
    Delays up to 14 days      1.43 1.66 1.27
    Delays up to 30 days      1.42 1.62 1.32
    Slow curve 4 a year       1.42 1.34 1.32
    Slow curve 10 a year      1.43 1.47 1.25
    Other temperature knots   1.37 1.30 1.25
    Ozone and particles added 1.42 1.43 1.29
    Without summer 1995       1.20 1.31 1.24

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
m14 <- fit_lags(deaths, L = 14)
m30 <- fit_lags(deaths, L = 30)
added <- function(mm) {
  do.call(rbind, lapply(0:mm$L, function(k) {
    cbind(ratio(mm, 30, mild, 0:k), after = k, L = mm$L)
  }))
}
bend <- rbind(added(m14), added(m), added(m30))
ends <- sapply(list(m14, m, m30), function(mm) {
  ratio(mm, 30, mild)$ratio
})
peak <- max(bend$ratio[bend$L == 21])
round(c(peak_21 = peak, end_14 = ends[1], end_21 = ends[2],
        end_30 = ends[3]), 2)
```

    peak_21  end_14  end_21  end_30 
       1.58    1.66    1.45    1.62 

``` r
bend$allowed <- factor(paste(bend$L, "days"),
                       levels = paste(c(14, 21, 30), "days"))
ggplot(bend, aes(after, ratio, colour = allowed,
                 linetype = allowed)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual("Looks ahead",
    values = c("#8a4b00", "#0f7981", "#161c26")) +
  scale_linetype_manual("Looks ahead",
    values = c("dashed", "solid", "dotted")) +
  scale_x_continuous(breaks = c(0, 7, 14, 21, 30)) +
  labs(x = "Days counted after the hot day",
       y = "Factor on deaths")
```

{{% lectures/then %}}
Did the weeks after the heat wave give any deaths back?
{{% /lectures/then %}}

``` r
others <- list(near = near,
  wider = expect(c(1991:1994, 1996:1999)),
  earlier = expect(1987:1994))
back <- sapply(others, function(e) {
  c(first = seen[1] - e[1], after = sum(seen[2:4] - e[2:4]))
})
round(back)
```

          near wider earlier
    first  838   841     820
    after   -7   -19    -104

``` r
most_back <- max(-back[2, ] / back[1, ])
```

{{% lectures/then %}}
How much do our choices matter?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The same question, with matched days

There is a second way to remove the season, with no smooth curve. Take one
person who died on Saturday 15 July 1995 and compare that day with the other
Saturdays of July. The summer, the weekday, the person and the home stay the
same, and we ask whether the day of death was the hotter one.

Each person is their own control. This is a **case-crossover** study, a
relative of the [case-control study](/lectures/community-epidemiology/case-control/). Taking
the same weekdays of the same month is called **time-stratified**.[^7]

{{% lectures/walkthrough id="3" %}}
Did 15 July hold more than its share of July's Saturdays?
<!--slot-->

1.  The five Saturdays were 1, 8, 15, 22 and 29 July. The average temperature of
    each with the two days before it, in °C, was

    21.8, 21.7, 32.1, 23.6, 27.3

2.  Add up the deaths on the five days.

    109 + 112 + 411 + 94 + 115 = 841

3.  If the weather of the days made no difference, each Saturday would hold
    about a fifth.

    841 / 5 = 168

4.  See what 15 July held.

    411 / 841 = 49%

{{% lectures/result %}}

The hottest of the five days held 49% of the deaths, where a
fifth, 20%, would be its even share.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$p_t = \frac{\exp(\eta_t)}{\sum_{s} \exp(\eta_s)}$$

\(p_t\) is the chance that a death in this group of days falls on day <span class="lc-nowrap">\(t\),</span>
and \(\eta_t\) what the weather adds to the logarithm on that day. The sum runs
over the matched days.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Doing this for all 1,176 sets of matched days, with the same
crossed curves, gives 1.33 for −10 °C
(1.24 to 1.41) and 1.40 for
30 °C (1.23 to 1.60). The smooth curve gave
1.29 and 1.45. The two agree well. They
share the data and the curves, so this checks only how the season was removed.

{{% lectures/deeper %}}
One likelihood, two names
<!--slot-->

In a case-crossover analysis each death is a small group: the day it happened
and its matched days, compared by conditional logistic regression. Deaths on
the same day with the same matched days give the same term, so the whole
analysis equals a Poisson model for the daily counts with one level for each set
of matched days. We check this on the summer of 1995, with a single
number for each degree above 25 °C.

48,786 rows of persons and 92 rows of days give
the same coefficient for each degree, 0.0671. The count form is faster
and lets us allow for extra scatter. Matched days should be chosen before
looking at who died when, and the month with its weekdays does that. Days
picked only before each death would let any trend in temperature pass for an
effect.

{{% lectures/code %}}

``` r
library(survival)
s <- which(summer95)
set <- droplevels(matched[s])
above <- pmax(temp[s] - 25, 0)
n_s <- deaths[s]
counts <- glm(n_s ~ set + above, family = poisson)
# one row for each death and each of its matched days
long <- do.call(rbind, lapply(levels(set), function(k) {
  days <- which(set == k)
  died <- rep(days, n_s[days])
  data.frame(
    person = paste(k, rep(seq_along(died), each = length(days))),
    case = as.numeric(rep(days, length(died)) ==
                        rep(died, each = length(days))),
    above = above[rep(days, length(died))])
}))
persons <- clogit(case ~ above + strata(person), data = long,
                  method = "breslow")
c(rows = nrow(long), counts = coef(counts)[["above"]],
  persons = coef(persons)[["above"]])
```

            rows       counts      persons 
    4.878600e+04 6.709614e-02 6.709614e-02 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
sat <- which(format(day, "%Y-%m") == "1995-07" & weekday == 6)
warm3 <- sapply(sat, function(k) mean(temp[k - 0:2]))
data.frame(day = day[sat], deaths = deaths[sat],
           three_days = round(warm3, 1))
```

             day deaths three_days
    1 1995-07-01    109       21.8
    2 1995-07-08    112       21.7
    3 1995-07-15    411       32.1
    4 1995-07-22     94       23.6
    5 1995-07-29    115       27.3

``` r
share <- deaths[i] / sum(deaths[sat])
```

``` r
# one set of matched days: same year, month and weekday
matched <- interaction(format(day, "%Y-%m"), weekday,
                       drop = TRUE)
W <- crossed(temp, 21) # the same crossed curves
pairs_fit <- glm(deaths ~ matched + W, family = quasipoisson)
j <- grep("^W", names(coef(pairs_fit)))
cc <- list(b = coef(pairs_fit)[j], V = vcov(pairs_fit)[j, j],
           C = m$C, curve = shape, L = 21)
cc_cold <- ratio(cc, -10, mild)
cc_hot <- ratio(cc, 30, mild)
round(rbind(cc_cold, cc_hot), 2)
```

      temp ratio  low high
    1  -10  1.33 1.24 1.41
    2   30  1.40 1.23 1.60

``` r
nlevels(matched)
```

    [1] 1176

{{% lectures/then %}}
One likelihood, two names
{{% /lectures/then %}}
{{% /lectures/code %}}

## For the staff at health centre 5

"So what do I tell my staff?" asks the nurse.

In Chicago heat was quick, with most of its extra deaths on the hot day and the
next three. Cold was slow, adding nothing on the day and then raising deaths
for about two weeks. So the staff should go on counting for days after a hot
or a cold day.

A study of the 1995 week found the risk highest among ill people who were cut
off from others and had no air conditioning.[^8] Those are the people to
visit.

The sizes are less certain than the pattern. Counts of deaths set against a
thermometer cannot show what caused a death, although the medical examiner's
count points the same way. The worst days went far beyond the usual curve, and
the heat effect leans on the summer of 1995.
Leave that summer out and the four factors of a 30 °C day, multiplied, fall from
1.43 to
1.20. The temperature with the fewest
deaths also differs between climates, so Chicago's curve and its numbers belong
to Chicago.

[^1]: The National Morbidity, Mortality, and Air Pollution Study, from the R
    package gamair by Simon Wood (GPL). Peng, R. D., & Welty, L. J. (2004).
    The NMMAPSdata package. *R News*, 4(2).

[^2]: Whitman, S., Good, G., Donoghue, E. R., Benbow, N., Shou, W., & Mou,
    S. (1997). Mortality in Chicago attributed to the July 1995 heat wave.
    *American Journal of Public Health*, 87(9), 1515-1518.
    <https://doi.org/10.2105/ajph.87.9.1515>

[^3]: Bhaskaran, K., Gasparrini, A., Hajat, S., Smeeth, L., &
    Armstrong, B. (2013). Time series regression studies in environmental
    epidemiology. *International Journal of Epidemiology*, 42(4), 1187-1195.
    <https://doi.org/10.1093/ije/dyt092>

[^4]: Gasparrini, A., Armstrong, B., & Kenward, M. G. (2010). Distributed lag
    non-linear models. *Statistics in Medicine*, 29(21), 2224-2234.
    <https://doi.org/10.1002/sim.3940>

[^5]: Gasparrini, A., Guo, Y., Hashizume, M., et al. (2015). Mortality risk
    attributable to high and low ambient temperature: a multicountry
    observational study. *The Lancet*, 386(9991), 369-375.
    <https://doi.org/10.1016/S0140-6736(14)62114-0>

[^6]: Kaiser, R., Le Tertre, A., Schwartz, J., Gotway, C. A., Daley, W. R.,
    & Rubin, C. H. (2007). The effect of the 1995 heat wave in Chicago on
    all-cause and cause-specific mortality. *American Journal of Public
    Health*, 97(S1), S158-S162. <https://doi.org/10.2105/AJPH.2006.100081>

[^7]: Janes, H., Sheppard, L., & Lumley, T. (2005). Case-crossover
    analyses of air pollution exposure data: referent selection strategies and
    their implications for bias. *Epidemiology*, 16(6), 717-726.
    <https://doi.org/10.1097/01.ede.0000181315.18836.9d>. On counting by
    matched days: Armstrong, B. G., Gasparrini, A., & Tobias, A. (2014).
    Conditional Poisson models: a flexible alternative to conditional logistic
    case cross-over analysis. *BMC Medical Research Methodology*, 14, 122.
    <https://doi.org/10.1186/1471-2288-14-122>

[^8]: Semenza, J. C., Rubin, C. H., Falter, K. H., et al. (1996).
    Heat-related deaths during the July 1995 heat wave in Chicago. *New England
    Journal of Medicine*, 335(2), 84-90.
    <https://doi.org/10.1056/NEJM199607113350203>
