---
title: Small Numbers Every Week
description: >-
  A health centre sees a handful of patients a week, and a bell curve forecasts
  fewer than none. Counts get their own forecast: a chance for every whole
  number, a season, and a share of last week.
date: 2021-05-22T00:00:00.000Z
weight: 80
tags:
  - time-series
  - counts
  - forecasting
  - simulation
  - r
math: true
params:
  kind: lecture
---


The Monday number for the last week of 2023 has arrived from health centre 5:
7 patients with watery diarrhoea. The nurse there is counting
packets of rehydration salts. "How many next week?"

You average every week of 2022 and 2023, which gives 4.3, measure
the spread, 4.2, and draw a bell curve. "Nine weeks in ten," you say, "between −3 and
11."

"Minus three patients," says the doctor. "Will they bring some salts back?"

[Rain Before Fever](/lectures/time-series/regression/) dealt with a whole
country's dengue, thousands of cases a month. **When a week brings three cases,
or none, what replaces the bell curve and the logarithm?**

The district is invented, the one of [The Monday
Report](/lectures/community-epidemiology/surveillance/), and every count here is
**simulated**. We learn from 2022 and 2023 and keep 2024 hidden. In
3 of those 104 weeks no report came. They are
blank, which is not zero.

{{% lectures/code %}}

``` r
reports <- read.csv("../../data/reports.csv") # simulated
counts <- matrix(reports$cases, nrow = 156)   # weeks by centres
monday <- as.Date("2022-01-03") + 7 * (0:155)
y <- counts[, 5]     # health centre 5
learn <- y[1:104]    # 2022 and 2023; 2024 stays hidden
c(last_week = learn[104], weeks = sum(!is.na(learn)),
  blank = sum(is.na(learn)))
```

    last_week     weeks     blank 
            7       101         3 

``` r
average <- mean(learn, na.rm = TRUE)
spread <- sd(learn, na.rm = TRUE)
bell <- average + qnorm(c(0.05, 0.95)) * spread
below <- pnorm(0, average, spread)
round(c(average = average, spread = spread, low = bell[1],
        high = bell[2], below_zero = below), 2)
```

       average     spread        low       high below_zero 
          4.32       4.24      -2.65      11.28       0.15 

{{% /lectures/code %}}

## A bell curve has no floor

A bell curve is symmetrical: it reaches as far below its middle as above it.
Small counts are lopsided. They stop at zero and trail off upwards, as
<a href="#fig-bell" class="quarto-xref">Figure 1</a> shows. The curve puts 15% of its belief below zero.

<figure id="fig-bell">
<img src="figures/fig-bell-1.svg" alt="A bar chart of weekly counts from 0 to 28, piled up between 1 and 5 with a long thin tail to the right. A smooth bell curve over it is centred near 4.3 and runs well to the left of zero, where no bar can be." loading="lazy">
<figcaption>Figure 1: Simulated. How many of 101 weeks at centre 5 had each count, and the bell curve with the same average and spread. The shaded part lies below zero.</figcaption>
</figure>

The usual repair for a long tail is the logarithm, which
[Two Kinds of Memory](/lectures/time-series/arima/) used for dengue. But zero
has no logarithm, so people add something first, usually 1. Why 1? No reason in
particular.

{{% lectures/walkthrough id="1" %}}
What is a typical week of these three?
<!--slot-->

1.  Take three weeks in a row at the centre.

    4, 7, 0 patients

2.  Add 1 to each, average their logarithms, go back, and take the 1 off again.

    typical week = 2.4

3.  Do the same, adding a tenth in place of 1.

    typical week = 1.3

{{% lectures/result %}}

The same three weeks give 2.4 or
1.3 patients, depending on a number that we made up.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
three <- learn[57:59]
# average the logarithms, then go back
typical <- function(x, add) exp(mean(log(x + add))) - add
three
```

    [1] 4 7 0

``` r
c(add_1 = typical(three, 1), add_tenth = typical(three, 0.1))
```

        add_1 add_tenth 
     2.419952  1.327844 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Hyndman and Athanasopoulos say that whole numbers hardly matter once counts
are at least 100, and do when they are 0, 1 and 2.[^1] O'Hara and Kotze tested
logarithms on simulated counts and advise against them.[^2]

{{% lectures/code %}}

``` r
pile <- data.frame(cases = 0:max(learn, na.rm = TRUE))
pile$weeks <- tabulate(learn + 1, nbins = nrow(pile))
curve <- data.frame(x = seq(-9, 29, 0.1))
curve$weeks <- sum(!is.na(learn)) *
  dnorm(curve$x, average, spread)
ggplot(pile, aes(cases, weeks)) +
  geom_col(width = 0.8, fill = "#0f7981", colour = NA) +
  geom_area(data = curve[curve$x <= 0, ], aes(x),
            fill = "#8a4b00", alpha = 0.45) +
  geom_line(data = curve, aes(x), linewidth = 0.9) +
  geom_vline(xintercept = 0, linetype = "22") +
  labs(x = "Patients in a week", y = "Weeks")
```

{{% lectures/then %}}
What is a typical week of these three?
{{% /lectures/then %}}
{{% /lectures/code %}}

## A chance for every whole number

So give up the smooth curve. Picture a row of jars labelled 0, 1, 2, 3 and
onwards, and a hundred marbles to share among them. A forecast says how many
marbles go into each jar. There is no jar for minus one patient, or for two and
a half.

The plainest way to fill the jars is the
[**Poisson distribution**](/lectures/biostatistics/glm/). It is what you get
when many people each have a small chance of falling ill, separately and at a
steady rate. It needs one number, the average. And it promises that the
**variance**, the average squared distance from that average, is the same
number. Do our weeks keep the promise?

{{% lectures/walkthrough id="2" %}}
How much do six weeks scatter?
<!--slot-->

1.  Average the last six weeks of 2023.

    (4 + 2 + 4 + 3 + 10 + 7) / 6 = 5

2.  Square each distance from 5, add, and divide by one less than six.

    (1 + 9 + 1 + 4 + 25 + 4) / 5 = 8.8

3.  Poisson promises 5. The extra needs a second number, called k.

    k = 5² / (8.8 − 5) = 6.6

{{% lectures/result %}}

These weeks vary more than Poisson allows: 8.8 against 5. Six
weeks could do that by luck, so look at more.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{variance} = \mu + \frac{\mu^2}{k}$$

\(\mu\) is the average. A large \(k\) brings us back to Poisson.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
six <- learn[99:104] # the last six weeks of 2023
m <- mean(six)
v <- var(six)
k_six <- m^2 / (v - m)
c(mean = m, variance = v, k = k_six)
```

        mean variance        k 
    5.000000 8.800000 6.578947 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Over all 101 weeks the variance is
17.9 against an average of 4.3, partly
because of the season. Counts that spread more than Poisson allows are
**overdispersed**. The **negative binomial** distribution of [One Child, Thirty
Others](/lectures/statistics/counts/) makes room for it with that dial k: the
smaller k is, the wilder the weeks.

## A line that multiplies, and knows the season

The rains bring more diarrhoea, so the average should change with the season.
As in [One Child, Thirty Others](/lectures/statistics/counts/), we draw a line
for the logarithm of the *expected* count. We never take the logarithm of a single
week, so a week with no patient is no trouble. Back from logarithms, each influence
*multiplies* the expected count. The season is a smooth wave one year long, and
the counts scatter around it as a negative binomial: **negative binomial
regression**.

At centre 5 the model expects
2.9 times as many patients in the
busiest week of the year as in the quietest (95% interval 2.0 to
4.5).

A trend was tempting too: growth of 39% a year (95%
interval 6% to 81%). Yet
this invented district has none. The growth came from five outbreak weeks in
early 2023. Without them it is 20%, and over all three years
3%. So we leave the trend out, and <a href="#fig-season" class="quarto-xref">Figure 2</a> shows
what remains.

<figure id="fig-season">
<img src="figures/fig-season-1.svg" alt="Weekly counts over 2022 and 2023 as dots. A wavy line, high early in each year and low in the middle, runs through them inside a shaded band that widens when the line is high and stops at or above zero. Five triangles early in 2023 stand high, up to 28, most of them far above the band." loading="lazy">
<figcaption>Figure 2: Simulated. The expected count at centre 5 (line) and the range that should hold 90 weeks in 100 (band). The band never goes below zero. Triangles are the five planted outbreak weeks.</figcaption>
</figure>

For the first week of 2024, <a href="#fig-chances" class="quarto-xref">Figure 3</a> gives every whole number its chance.
This replaces the bell.

<figure id="fig-chances">
<img src="figures/fig-chances-1.svg" alt="Bars for counts from 0 to 18, rising from a small bar at zero to the tallest at 3 and 4 and then falling slowly. Dots for the Poisson stand higher than the bars in the middle and lower at both ends. A dashed line marks the 5 patients who came." loading="lazy">
<figcaption>Figure 3: Simulated. The chance of each count in the first week of 2024, forecast from 2022 and 2023. Bars: negative binomial. Dots: Poisson. The week brought 5.</figcaption>
</figure>

The negative binomial expects 5.6 patients, and its 70% range runs
from 2 to 10. The Poisson range, from
3 to 8, is surer of itself. The race will test
that.

{{% lectures/deeper %}}
The regression written out, and what to check
<!--slot-->

With \(\mu_t\) the expected count in week <span class="lc-nowrap">\(t\),</span>

$$\log \mu_t = \beta_0 + \beta_1 s_t + \beta_2 c_t$$

$$s_t = \sin\frac{2 \pi t}{52.18}$$

$$c_t = \cos\frac{2 \pi t}{52.18}$$

The count \(Y_t\) is Poisson with mean <span class="lc-nowrap">\(\mu_t\),</span> or negative binomial with mean
\(\mu_t\) and variance <span class="lc-nowrap">\(\mu_t + \mu_t^2 / k\).</span> A sine and a cosine together
make a wave of any height and any peak week. A second pair, twice as fast, would
allow a lopsided season. The population served is taken to be steady; if it
grew, its logarithm would enter with a coefficient of 1 (an offset).

Our function and the ready-made one agree:

Three checks. Do the weeks scatter as much as the model says? Are there as many
zeros as it expects? Does what is left over follow itself?

The squared leftovers, scaled, average 2.76 under Poisson,
where 1 is the promise, and 1.04 under the negative binomial.
Zeros: 5 seen, 8.9 expected by the
negative binomial and 3.4 by Poisson. A count with many
more zeros than either expects would need its own part for them. Neighbouring
leftovers correlate at 0.36. That is the subject of the next section.

{{% lectures/code %}}

``` r
rbind(ours = c(season$beta, k = season$k),
      package = c(coef(model), model$theta))
```

                                                k
    ours    1.395001 0.4430803 0.3012406 3.084848
    package 1.395001 0.4430803 0.3012405 3.084848

``` r
use <- !is.na(learn)
left <- (learn - usual[1:104]) /
  sqrt(usual[1:104] + usual[1:104]^2 / season$k)
dispersion <- sum(left[use]^2) / (sum(use) - 3)
p_mu <- exp(drop(wave[1:104, ] %*% plain$beta))[use]
dispersion_pois <- sum((learn[use] - p_mu)^2 / p_mu) /
  (sum(use) - 3)
zeros <- c(seen = sum(learn[use] == 0),
  negbin = sum(dnbinom(0, size = season$k,
                       mu = usual[1:104][use])),
  poisson = sum(dpois(0, p_mu)))
follow <- cor(left[-1], left[-104], use = "complete.obs")
c(dispersion = dispersion, poisson = dispersion_pois,
  follows = follow)
```

    dispersion    poisson    follows 
     1.0353066  2.7625518  0.3587305 

``` r
round(zeros, 1)
```

       seen  negbin poisson 
        5.0     8.9     3.4 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# the season: a wave one year long
week <- 1:156
wave <- cbind(1, sin(2 * pi * week / 52.18),
                 cos(2 * pi * week / 52.18))
# y: counts from the first week on, fitted by likelihood
fit <- function(y, memory = FALSE, poisson = FALSE, share = NULL,
                X = wave) {
  X <- X[seq_along(y), , drop = FALSE]
  before <- c(NA, y[-length(y)]) # last week's count
  use <- !is.na(y) & !(memory & is.na(before))
  n <- ncol(X)
  free <- memory && is.null(share)
  a_of <- function(p) {
    if (free) plogis(p[n + 1]) else if (memory) share else 0
  }
  k_of <- function(p) if (poisson) Inf else exp(p[length(p)])
  minus_loglik <- function(p) {
    mu <- exp(drop(X[use, , drop = FALSE] %*% p[1:n]))
    if (memory) mu <- mu + a_of(p) * before[use]
    -sum(dnbinom(y[use], mu = mu, size = k_of(p), log = TRUE))
  }
  start <- c(log(mean(y[use])), rep(0, n - 1),
             if (free) -1.4, if (!poisson) 1)
  best <- optim(start, minus_loglik, method = "BFGS",
                control = list(maxit = 1000, reltol = 1e-10))
  list(beta = best$par[1:n], a = a_of(best$par),
       k = k_of(best$par), loglik = -best$value)
}
season <- fit(learn)
usual <- exp(drop(wave %*% season$beta))
c(k = season$k, busiest = max(usual[1:52]),
  quietest = min(usual[1:52]))
```

           k  busiest quietest 
    3.084848 6.894733 2.361594 

``` r
# busiest over quietest week, and how sure we are of it
model <- glm.nb(count ~ s + c, data = data.frame(count = learn,
  s = wave[1:104, 2], c = wave[1:104, 3]))
set.seed(2)
draws <- mvrnorm(10000, coef(model), vcov(model))
ratio <- quantile(exp(2 * sqrt(draws[, 2]^2 + draws[, 3]^2)),
                  c(0.025, 0.975))
round(ratio, 1)
```

     2.5% 97.5% 
      2.0   4.5 

``` r
two_years <- data.frame(count = learn, s = wave[1:104, 2],
  c = wave[1:104, 3], years = week[1:104] / 52.18)
yearly <- function(data) { # factor a year, 95% interval
  model <- glm.nb(count ~ s + c + years, data = data)
  row <- coef(summary(model))["years", ]
  exp(row[[1]] + c(0, -1.96, 1.96) * row[[2]])
}
with_outbreak <- yearly(two_years)
without <- yearly(two_years[-(60:64), ]) # five weeks left out
three_years <- yearly(data.frame(count = y, s = wave[, 2],
  c = wave[, 3], years = week / 52.18))
round(rbind(with_outbreak, without, three_years), 2)
```

                  [,1] [,2] [,3]
    with_outbreak 1.39 1.06 1.81
    without       1.20 0.93 1.54
    three_years   1.03 0.89 1.19

``` r
past <- data.frame(week_of = monday[1:104], count = learn,
  usual = usual[1:104],
  low = qnbinom(0.05, size = season$k, mu = usual[1:104]),
  high = qnbinom(0.95, size = season$k, mu = usual[1:104]),
  planted = 1:104 %in% 60:64)
ggplot(past, aes(week_of)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.2) +
  geom_line(aes(y = usual), colour = "#0f7981", linewidth = 1) +
  geom_point(aes(y = count, shape = planted, colour = planted),
             size = 1.9, na.rm = TRUE) +
  scale_shape_manual(values = c(16, 17), guide = "none") +
  scale_colour_manual(values = c("#161c26", "#8a4b00"),
                      guide = "none") +
  labs(x = NULL, y = "Patients in the week")
```

``` r
plain <- fit(learn, poisson = TRUE)
next_nb <- usual[105]
next_pois <- exp(sum(wave[105, ] * plain$beta))
range_nb <- qnbinom(c(0.15, 0.85), size = season$k, mu = next_nb)
range_pois <- qpois(c(0.15, 0.85), next_pois)
rbind(negative_binomial = c(expect = next_nb, range_nb),
      poisson = c(next_pois, range_pois))
```

                        expect     
    negative_binomial 5.637608 2 10
    poisson           5.567455 3  8

``` r
jars <- data.frame(cases = 0:18,
  nb = dnbinom(0:18, size = season$k, mu = next_nb),
  poisson = dpois(0:18, next_pois))
ggplot(jars, aes(cases)) +
  geom_col(aes(y = 100 * nb), width = 0.8, fill = "#0f7981",
           colour = NA) +
  geom_point(aes(y = 100 * poisson), colour = "#8a4b00",
             size = 2.4) +
  geom_vline(xintercept = y[105], linetype = "22") +
  labs(x = "Patients next week", y = "Chance (in 100)")
```

{{% lectures/then %}}
The regression written out, and what to check
{{% /lectures/then %}}
{{% /lectures/code %}}

## Does last week count?

Where illness passes from person to person, a high week can bring
another. So split the expected count into two parts:

- a background with its season, there whatever happened last week;
- a share of last week's count, which comes back this week.

Held and colleagues built models for surveillance counts on this split.[^3]
They are often called the **endemic part** and the **epidemic part**.[^4]
The second is the echo of
[Two Kinds of Memory](/lectures/time-series/arima/), counted in patients.

{{% lectures/walkthrough id="3" %}}
How many patients does the model expect next week?
<!--slot-->

1.  The season alone gives the background for the first week of 2024.

    4.35 patients

2.  Add the share, 0.26, of last week's 7.

    4.35 + 0.26 × 7 = 6.2

3.  Had last week brought nobody, only 4.35 would be left.

4.  Had its report been missing, we would not write 0. We first expect that week
    from the one before, which had 10.

    4.18 + 0.26 × 10 = 6.8

    4.35 + 0.26 × 6.8 = 6.1

{{% lectures/result %}}

After a week of 7 the model expects 6.2, and the
chances spread around that number as before. The week brought 5.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
base <- background[105]
if_seven <- base + mem$a * learn[104]
if_none <- base
# had last week's report been missing: expect it first
guess <- background[104] + mem$a * learn[103]
if_blank <- base + mem$a * guess
round(c(base = base, seven = if_seven, none = if_none,
        blank = if_blank), 2)
```

     base seven  none blank 
     4.35  6.18  4.35  6.13 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

At centre 5 the share is 0.26 (a rough 95% interval:
0.10 to 0.44). Before believing that, hide the five
outbreak weeks and fit again.

{{% lectures/keynumber %}}
0.09
<!--slot-->

of last week's count comes back once the five outbreak weeks are hidden, against
0.26 with them.

{{% /lectures/keynumber %}}

Plausible values for that smaller share run from 0.00 to
0.28, and at the other seven centres the share is
0.05 or less. Here we can peek at
how the counts were made: a seasonal level, luck, and two outbreaks added by
hand. Nobody infected anybody. The extra patients at centre 5 arrived over
several weeks, so high followed high.

{{% lectures/takeaway %}}

The "epidemic part" is whatever follows last week's count. The name is no proof
that anybody infected anybody.

{{% /lectures/takeaway %}}

Real outbreaks are a matter for [the Monday
report](/lectures/community-epidemiology/surveillance/) and for somebody who goes and looks.

{{% lectures/deeper %}}
Endemic and epidemic, and other ways to let the past in
<!--slot-->

The model of this section is

$$\mu_t = \nu_t + a \, y_{t-1}$$

$$\log \nu_t = \beta_0 + \beta_1 s_t + \beta_2 c_t$$

with a negative binomial count around <span class="lc-nowrap">\(\mu_t\).</span> The share \(a\) is kept from 0
to 1. The interval holds every \(a\) whose best log-likelihood is within half of
3.84 of the highest (a **profile likelihood** interval). With the share at its
edge of 0 it is only approximate. Weeks whose own or whose previous count is
blank are left out of the fit.

A blank week in a forecast is filled with its expected value. That gives the
right expected count, because the model adds, but a range slightly too narrow.
Drawing the blank week many times, as in the next section, gives the range too.

Other choices:

- Put \(\log(y_{t-1} + 1)\) into the logarithm of <span class="lc-nowrap">\(\mu_t\).</span> Last week then
  multiplies, and can lower the count as well as raise it.
- Add <span class="lc-nowrap">\(b \, \mu_{t-1}\),</span> last week's *expected* count, so that the memory
  reaches further back. Fokianos and colleagues study this **Poisson
  autoregression**.[^5]
- Let several places or diseases feed one another, as Paul and colleagues
  do.[^6] The R package `surveillance` fits such models. We do not have it
  here, so we wrote the likelihood ourselves.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
mem <- fit(learn, memory = TRUE)
background <- exp(drop(wave %*% mem$beta))
# plausible shares: those nearly as likely as the best one
shares <- seq(0, 0.7, 0.02)
height <- sapply(shares, function(a) {
  fit(learn, memory = TRUE, share = a)$loglik
})
likely <- range(shares[height > mem$loglik - qchisq(0.95, 1) / 2])
hidden <- learn
hidden[60:64] <- NA # the five weeks of the outbreak
calm <- fit(hidden, memory = TRUE)
calm_height <- sapply(shares, function(a) {
  fit(hidden, memory = TRUE, share = a)$loglik
})
calm_likely <- range(shares[calm_height >
                     calm$loglik - qchisq(0.95, 1) / 2])
others <- sapply(c(1:4, 6:8), function(centre) {
  fit(counts[1:104, centre], memory = TRUE)$a
})
round(c(share = mem$a, low = likely[1], high = likely[2],
        without_outbreak = calm$a, low = calm_likely[1],
        high = calm_likely[2]), 2)
```

               share              low             high without_outbreak 
                0.26             0.10             0.44             0.09 
                 low             high 
                0.00             0.28 

``` r
round(others, 2)
```

    [1] 0.00 0.00 0.00 0.00 0.00 0.00 0.05

{{% lectures/then %}}
How many patients does the model expect next week?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Would it know a memory if it saw one?

Perhaps our method cannot find a memory at all. So we make series whose truth
we choose: 156 weeks with a season and a share that we set. All are
**simulated**, 300 of each kind.

With a true share of 0.4, the middle answer was 0.37, and 95
in 100 answers lay between 0.17 and
0.52. So the method finds a memory that is there,
roughly, and leans a little low.

With no memory at all, a model that knows the season answered
0.00 in the middle. A model that ignores it answered
0.22: high weeks come in the same months, so last
week seems to tell something. A season passes for a memory (<a href="#fig-truth" class="quarto-xref">Figure 4</a>).

<figure id="fig-truth">
<img src="figures/fig-truth-1.svg" alt="Three histograms of estimated shares from 0 to 0.7. Top, true share 0.4: a hill centred near 0.37. Middle, no memory and season in the model: a tall spike at zero. Bottom, no memory and season left out: a hill centred near 0.22, well away from the dashed line at zero." loading="lazy">
<figcaption>Figure 4: Simulated series whose truth we chose: the share of last week that the model found. Dashed line: the truth.</figcaption>
</figure>
{{% lectures/code %}}

``` r
# simulated series: a season, a share of last week, k = 5
make <- function(share, level) {
  x <- numeric(156)
  last <- 4
  for (t in week) {
    mu <- exp(sum(wave[t, ] * c(log(level), 0.3, 0.4)))
    x[t] <- rnbinom(1, size = 5, mu = mu + share * last)
    last <- x[t]
  }
  x
}
set.seed(8)
found <- replicate(300, fit(make(0.4, 2.5), memory = TRUE)$a)
set.seed(9)
none <- replicate(300, {
  x <- make(0, 4)
  c(knows = fit(x, memory = TRUE)$a,
    ignores = fit(x, memory = TRUE, X = wave[, 1, drop = FALSE])$a)
})
quantile(found, c(0.025, 0.5, 0.975))
```

         2.5%       50%     97.5% 
    0.1662756 0.3680871 0.5227754 

``` r
apply(none, 1, median)
```

           knows      ignores 
    8.484466e-05 2.166194e-01 

``` r
kinds <- c("True share 0.4", "No memory, season in model",
           "No memory, season left out")
answers <- data.frame(
  share = c(found, none["knows", ], none["ignores", ]),
  kind = factor(rep(kinds, each = 300), levels = kinds))
truths <- data.frame(kind = factor(kinds, levels = kinds),
                     share = c(0.4, 0, 0))
ggplot(answers, aes(share)) +
  geom_histogram(binwidth = 0.04, boundary = -0.02,
                 fill = "#0f7981", colour = NA) +
  geom_vline(data = truths, aes(xintercept = share),
             linetype = "22", linewidth = 0.9) +
  facet_wrap(~kind, ncol = 1, scales = "free_y") +
  labs(x = "Share of last week that was found", y = "Series")
```

{{% /lectures/code %}}

## Several weeks ahead, play it out

For the week after next, the model needs a last week that has not happened. So
we invent one. Draw a count for week one from its chances, use it to draw week
two, and carry on, 10,000 times. Each run is a possible month of whole
numbers, none below zero.

With that share of 0.26, the echo dies fast. After a week of 22, as in the outbreak, the expected counts
of the next four weeks would be 10.1,
7.2, 6.5 and 6.5.

The runs also answer what matters for the salts: how many patients in the next
four weeks *together*? In <a href="#fig-total" class="quarto-xref">Figure 5</a> the middle run has 24,
and 9 runs in 10 have 38 or fewer.

<figure id="fig-total">
<img src="figures/fig-total-1.svg" alt="A histogram of four-week totals, a lopsided hill that peaks a little below 24 and trails off to the right. A dashed line at 38 marks the point below which nine runs in ten fall." loading="lazy">
<figcaption>Figure 5: Simulated futures: patients at centre 5 in the first four weeks of 2024 together. Nine runs in ten stay at or below the dashed line, 38.</figcaption>
</figure>

Do not add weekly limits. The numbers that each week stays within 9 times in 10
add up to 48. Four heavy weeks in a
row are much rarer than one. The runs also treat the fitted numbers as exact, so
the real doubt is somewhat wider.

{{% lectures/code %}}

``` r
play <- function(last, f, weeks = 105:108, runs = 10000) {
  out <- matrix(0, runs, length(weeks))
  for (h in seq_along(weeks)) {
    mu <- exp(sum(wave[weeks[h], ] * f$beta)) + f$a * last
    out[, h] <- rnbinom(runs, size = f$k, mu = mu)
    last <- out[, h]
  }
  out
}
set.seed(11)
paths <- play(learn[104], mem)
total <- rowSums(paths)
quantile(total, c(0.15, 0.5, 0.85, 0.9))
```

    15% 50% 85% 90% 
     15  24  35  38 

``` r
ends <- apply(paths, 2, quantile, 0.9)
c(sum_of_weekly_ends = sum(ends))
```

    sum_of_weekly_ends 
                    48 

``` r
echo <- Reduce(function(last, t) background[t] + mem$a * last,
               105:108, accumulate = TRUE, init = 22)[-1]
round(echo, 1)
```

    [1] 10.1  7.2  6.5  6.5

``` r
ggplot(data.frame(total = total), aes(total)) +
  geom_histogram(binwidth = 2, fill = "#0f7981", colour = NA) +
  geom_vline(xintercept = quantile(total, 0.9),
             linetype = "22", linewidth = 0.9) +
  coord_cartesian(xlim = c(0, 70)) +
  labs(x = "Patients in four weeks", y = "Runs")
```

{{% /lectures/code %}}

## A race on weeks it had not seen

One centre gives only 51 weeks of 2024, too few to
tell good forecasters apart. So all eight centres race, each week forecast from
the weeks before it: 386 forecasts. The score is
the weighted interval score of
[Seventy Per Cent Sure](/lectures/time-series/scoring/), a miss in patients,
smaller being better. In an invented district we can also enter a forecaster who
knows how the ordinary weeks were made.

{{% lectures/table id="tbl-race" %}}

<div class="table-scroll">

| Forecaster               | Score | 70% ranges held |
|:-------------------------|------:|----------------:|
| Bell curve               |  1.53 |             75% |
| Logarithm, 1 added       |  1.36 |             73% |
| Poisson with season      |  1.43 |             67% |
| Negative binomial        |  1.36 |             78% |
| The same, with last week |  1.36 |             78% |
| Knows the truth          |  1.35 |             78% |

</div>

<!--slot-->
Table 1: Simulated counts, eight centres, 2024, one week ahead, 386 forecasts. A lower score is better.
{{% /lectures/table %}}

In <a href="#tbl-race" class="quarto-xref">Table 1</a> the bell curve has the worst score. It trails the negative binomial by
0.16 patients a forecast (rough 95% interval
0.08 to 0.25), and its range for nine
in ten started below zero in 386 of 386 forecasts.

Poisson ranges are too narrow. A range of whole numbers should hold *more* than
70 in 100, even when the model is right, since each end takes in a whole jar.
The truth-teller's held 78%, Poisson's only
67%, and its score is 0.06 worse
(0.02 to 0.10).

Adding last week gained nothing we can see: the gap is
0.00 (−0.02 to
0.01).

The logarithm did as well as the count model on this score. But that rests on
the 1. Add a tenth instead and its score worsens to
1.49. Over all the forecasts, the patients it expects
go from 1,687 to 2,030, when
1,705 came. The count model expected 1,652,
not as close as the first, but with no number to choose.

The count model scores 1.36 and the truth-teller
1.35. What is left is mostly luck: no model will say
which week brings none and which brings nine.

{{% lectures/deeper %}}
How the race was run, and what a report needs
<!--slot-->

At each starting week every model is fitted again, to all weeks before. A
quantile of a count is the smallest whole number at which the chances from 0
upwards add to the stated level. The interval for each gap redraws blocks of
four weeks, the same blocks for all centres, so it says little about other
years.

Counts allow the **logarithmic score** without any trick: minus the logarithm of
the chance given to the count that came. Czado and colleagues give this and
other checks made for counts.[^7]

One centre at a time the order shifts, which is why we pooled. At centre 2 an
outbreak was planted in 2024, and no model here could see its first week coming.
At centre 5 the count model trails the truth-teller by more than elsewhere:
1.24 against
1.13. Two other ways to learn show what
the outbreak of 2023 did there.

A trend would have made it worse, 1.37. Hiding the
outbreak weeks would have made it better,
1.17, though in real life nobody is sure
which weeks to hide.

The truth-teller's numbers come from the script that made the district. The
logarithm's expected count is \(e^{m + s^2/2}\) less the added number, with
\(m\) and \(s\) the mean and spread on the logarithmic scale.

For a report, give the place and the week, what a count is (patients who came,
not people ill), the model and its distribution, what was done with blank weeks,
and the score and coverage on weeks not used for fitting.

{{% lectures/code %}}

``` r
sapply(c("poisson", "negbin", "last"), function(m) {
  -mean(sapply(entries, function(e) e[[m]]$logp))
})
```

     poisson   negbin     last 
    2.577289 2.394320 2.403194 

``` r
# the score by centre
round(t(sapply(split(data.frame(score),
  sapply(entries, `[[`, "centre")), colMeans)), 2)
```

      bell logs tenth poisson negbin last truth
    1 1.70 1.50  1.66    1.51   1.47 1.48  1.47
    2 2.18 1.90  2.06    2.06   1.90 1.90  1.98
    3 1.28 1.14  1.17    1.14   1.13 1.13  1.10
    4 1.24 1.21  1.34    1.29   1.21 1.20  1.23
    5 1.35 1.21  1.34    1.32   1.24 1.23  1.13
    6 1.50 1.33  1.51    1.39   1.32 1.33  1.32
    7 1.53 1.42  1.44    1.48   1.45 1.45  1.40
    8 1.40 1.15  1.32    1.18   1.15 1.14  1.14

``` r
centres <- sapply(entries, `[[`, "centre")
years <- cbind(wave, week / 52.18) # the season and a trend
at5 <- sapply(entries[centres == 5], function(e) {
  past <- counts[1:(e$t - 1), 5]
  trend <- fit(past, X = years)
  past[60:64] <- NA # the outbreak weeks hidden
  calm_past <- fit(past)
  mark <- function(f, x) {
    mu <- exp(sum(x[e$t, ] * f$beta))
    q <- qnbinom(probs, size = f$k, mu = mu)
    2 * mean((e$y - q) * (probs - (e$y < q)))
  }
  c(with_trend = mark(trend, years),
    outbreak_hidden = mark(calm_past, wave))
})
round(rowMeans(at5), 2)
```

         with_trend outbreak_hidden 
               1.37            1.17 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
probs <- c(0.05, 0.1, 0.15, 0.25, 0.5, 0.75, 0.85, 0.9, 0.95)
# the truth, from district.R: only an invented place has one
villages <- read.csv("../../data/villages.csv")
served <- tapply(villages$people, villages$centre, sum)
true_mean <- function(centre, t) {
  served[[centre]] * 1.15 / 1000 *
    (1 + 0.45 * cos(2 * pi * (t - 4) / 52.18))
}
# logarithms: fit a wave to log(count + add), then go back
on_logs <- function(past, t, add = 1) {
  x <- wave[seq_along(past), ]
  line <- lm(log(past + add) ~ x[, 2] + x[, 3])
  mid <- sum(coef(line) * wave[t, ])
  s <- summary(line)$sigma
  list(q = exp(qnorm(probs, mid, s)) - add,
       expect = exp(mid + s^2 / 2) - add)
}
# the model's forecast of week t from the weeks before it
counted <- function(past, t, came, ...) {
  f <- fit(past, ...)
  full <- past # blanks get their expected value
  base <- exp(drop(wave %*% f$beta))
  for (i in which(is.na(full))) {
    full[i] <- base[i] + f$a * c(0, full)[i]
  }
  mu <- base[t] + f$a * full[t - 1]
  list(q = qnbinom(probs, size = f$k, mu = mu), expect = mu,
       logp = dnbinom(came, size = f$k, mu = mu, log = TRUE))
}
entries <- list()
for (centre in 1:8) {
  for (t in 105:156) {
    y_now <- counts[t, centre]
    if (is.na(y_now)) next # a blank week cannot be marked
    past <- counts[1:(t - 1), centre]
    all_past <- qnorm(probs, mean(past, na.rm = TRUE),
                      sd(past, na.rm = TRUE))
    entries[[length(entries) + 1]] <- list(
      centre = centre, t = t, y = y_now,
      bell = list(q = all_past),
      logs = on_logs(past, t),
      tenth = on_logs(past, t, 0.1),
      poisson = counted(past, t, y_now, poisson = TRUE),
      negbin = counted(past, t, y_now),
      last = counted(past, t, y_now, memory = TRUE),
      truth = list(q = qnbinom(probs, size = 6,
                               mu = true_mean(centre, t))))
  }
}
truth <- sapply(entries, `[[`, "y")
when <- sapply(entries, `[[`, "t")
quantiles <- function(m) t(sapply(entries, function(e) e[[m]]$q))
wis <- function(q) { # as in "Seventy Per Cent Sure"
  loss <- 0
  for (j in seq_along(probs)) {
    miss <- truth - q[, j]
    loss <- loss + miss * (probs[j] - (miss < 0))
  }
  2 * loss / length(probs)
}
who <- c("bell", "logs", "tenth", "poisson", "negbin", "last",
         "truth")
score <- sapply(who, function(m) wis(quantiles(m)))
held <- sapply(who, function(m) {
  q <- quantiles(m)
  mean(truth >= q[, 3] & truth <= q[, 7])
})
round(rbind(score = colMeans(score), held = held), 3)
```

           bell  logs tenth poisson negbin  last truth
    score 1.528 1.362 1.487   1.426  1.363 1.362 1.349
    held  0.751 0.725 0.813   0.668  0.777 0.782 0.777

``` r
# weeks hang together: draw blocks of four weeks, many times
set.seed(1)
draws <- replicate(2000, {
  first <- sample(105:153, 13, replace = TRUE)
  tabulate(c(outer(first, 0:3, "+")) - 104, nbins = 52)
})
gap <- function(a, b) { # score of a minus score of b
  d <- score[, a] - score[, b]
  sums <- tapply(d, factor(when, 105:156), sum)
  n <- tabulate(when - 104, nbins = 52)
  redrawn <- colSums(draws * c(sums)) / colSums(draws * n)
  c(gap = mean(d), quantile(redrawn, c(0.025, 0.975)))
}
gaps <- rbind(bell = gap("bell", "negbin"),
  poisson = gap("poisson", "negbin"),
  last = gap("last", "negbin"),
  logs = gap("logs", "negbin"))
round(gaps, 3)
```

               gap   2.5% 97.5%
    bell     0.165  0.083 0.249
    poisson  0.062  0.025 0.100
    last    -0.001 -0.016 0.010
    logs    -0.001 -0.017 0.013

``` r
lower_end <- sum(quantiles("bell")[, 1] < 0)
came <- sum(truth)
expected <- c(
  with_1 = sum(sapply(entries, function(e) e$logs$expect)),
  with_tenth = sum(sapply(entries, function(e) e$tenth$expect)),
  negbin = sum(sapply(entries, function(e) e$negbin$expect)))
c(came = came, round(expected))
```

          came     with_1 with_tenth     negbin 
          1705       1687       2030       1652 

{{% lectures/then %}}
How the race was run, and what a report needs
{{% /lectures/then %}}
{{% /lectures/code %}}

## What to tell the nurse

"For next week expect about 6 patients. Seven chances in ten say
2 to 10, and nine in ten say 11 or fewer. If
far more come, do not wait for the forecast to catch up. Tell the district."

So a chance for every whole number replaces the bell curve, and a model of the
average replaces the logarithm of each count. Use a negative binomial when weeks
scatter more than Poisson allows, give it the season, try last week, and ask
what made any memory you find.

"My patients do not come by the week," says the nurse. Weekly numbers hide
single days. What does one hot day do? That is
[The Heat and the Day After](/lectures/time-series/exposure/).

{{% lectures/code %}}

``` r
least <- qnbinom(0.9, size = season$k, mu = next_nb)
c(expect = next_nb, low = range_nb[1], high = range_nb[2],
  nine_in_ten = least)
```

         expect         low        high nine_in_ten 
       5.637608    2.000000   10.000000   11.000000 

{{% /lectures/code %}}

[^1]: Hyndman, R. J., & Athanasopoulos, G. (2021). *Forecasting: Principles
    and Practice* (3rd ed.). OTexts. Section 13.2, time series of counts:
    <https://otexts.com/fpp3/counts.html>.

[^2]: O'Hara, R. B., & Kotze, D. J. (2010). Do not log-transform count data.
    *Methods in Ecology and Evolution*, 1(2), 118-122.
    <https://doi.org/10.1111/j.2041-210X.2010.00021.x>

[^3]: Held, L., Höhle, M., & Hofmann, M. (2005). A statistical framework for
    the analysis of multivariate infectious disease surveillance counts.
    *Statistical Modelling*, 5(3), 187-199.
    <https://doi.org/10.1191/1471082x05st098oa>

[^4]: Meyer, S., Held, L., & Höhle, M. (2017). Spatio-temporal analysis of
    epidemic phenomena using the R package surveillance. *Journal of Statistical
    Software*, 77(11). <https://doi.org/10.18637/jss.v077.i11>

[^5]: Fokianos, K., Rahbek, A., & Tjøstheim, D. (2009). Poisson
    autoregression. *Journal of the American Statistical Association*, 104(488),
    1430-1439. <https://doi.org/10.1198/jasa.2009.tm08270>

[^6]: Paul, M., Held, L., & Toschke, A. M. (2008). Multivariate modelling of
    infectious disease surveillance data. *Statistics in Medicine*, 27(29),
    6250-6267. <https://doi.org/10.1002/sim.3440>

[^7]: Czado, C., Gneiting, T., & Held, L. (2009). Predictive model
    assessment for count data. *Biometrics*, 65(4), 1254-1261.
    <https://doi.org/10.1111/j.1541-0420.2009.01191.x>
