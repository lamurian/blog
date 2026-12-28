---
title: Rain Before Fever
description: >-
  It rained for weeks, so should the hospital get the beds ready? We ask what
  rain, warmth and El Niño tell us about dengue before it comes, why a season
  fools us, and how much any of it helps a forecast.
date: 2021-05-15T00:00:00.000Z
weight: 70
tags:
  - time-series
  - regression
  - forecasting
  - dengue
  - climate
  - simulation
  - r
math: true
params:
  kind: lecture
---


[Seventy Per Cent Sure](/lectures/time-series/scoring/) ended on the doctor's
complaint. Our forecasts know only their own past, and everybody says that rain
comes before dengue. Now the health officer walks in. "It rained for weeks. Get
the beds ready."

The mosquitoes that carry dengue breed in standing water, so the idea is a
natural one. The doctor wants a number: how many more beds, and when? **Does
the rain, or El Niño, tell us about dengue before it comes, and by how much
does that help a forecast?**

The dengue figures are the real reports from Indonesia that we have met before,
by month from 2015 to 2024, all provinces added up. February 2016 and September
2020 are blank.[^1] The weather comes from a computer weather model that is
fed with observations. It is not from rain gauges, and it looks at one point in
each province, its largest city. We average the provinces, counting each by the
number of its people.[^2]

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
climate <- read.csv("../../data/climate.csv")
# cases of all provinces, 2015 to 2024; two months are blank
monthly <- as.vector(tapply(dengue$cases,
  list(dengue$month, dengue$year), sum))
y <- log(monthly)
m <- rep(1:12, 10)   # calendar month
year <- rep(2015:2024, each = 12)
# national climate: each province counts by its people
people <- tapply(dengue$population, dengue$province, mean)
w <- as.vector(people[climate$province])
national <- function(x) {
  when <- list(climate$month, climate$year)
  as.vector(tapply(x * w, when, sum) / tapply(w, when, sum))
}
rain <- national(climate$rain)        # 2014 to 2024
warmth <- national(climate$temperature)
nino <- national(climate$nino)
# the value k months before each month of dengue
before <- function(x, k) x[(13:132) - k]
c(months = length(monthly), blank = sum(is.na(monthly)))
```

    months  blank 
       120      2 

{{% /lectures/code %}}

## Everything with a season agrees

Picture a village where ice cream is sold and people drown. Both rise in summer.
Nobody would blame the drownings on ice cream. Summer drives them both.

Dengue and rain have their summers too. <a href="#fig-season" class="quarto-xref">Figure 1</a> shows the ten-year average
of each calendar month. The rain peaks in February and is lowest in August. The
cases peak in January and are lowest in September and October.

<figure id="fig-season">
<img src="figures/fig-season-1.svg" alt="Two panels of twelve bars, January to December. Upper panel, dengue cases: high in January at about 17,800, falling to about 6,600 in October, rising slowly after. Lower panel, rain: high from December to March, lowest in August." loading="lazy">
<figcaption>Figure 1: The average of each calendar month, 2015 to 2024.</figcaption>
</figure>

So a first attempt looks like a triumph. Set each month's cases against the rain
of the month before, all months together, and the correlation is 0.44.
[Correlation](/lectures/biostatistics/cor/) runs from −1 to 1, and 0 means no
straight-line link.

It proves little. A calendar on the wall would "predict" dengue too. The
season is a **common cause**, or at least a common timetable, of rain, of
mosquitoes and of much else. To learn what rain adds, we have to take the
season out.[^3]

{{% lectures/takeaway %}}

Two things with a season will agree with each other. Compare March with March,
and May with May.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
# rain one month before against the cases, month by month
raw <- cor(y, before(rain, 1), use = "complete.obs")
raw
```

    [1] 0.4385382

``` r
usual_cases <- tapply(monthly, m, mean, na.rm = TRUE)
usual_rain <- tapply(before(rain, 0), m, mean)
round(rbind(cases = usual_cases, rain = usual_rain))
```

              1     2     3     4     5     6    7    8    9   10   11   12
    cases 17778 14911 15075 13105 12575 10210 8627 7352 6706 6604 7655 8346
    rain     10    12     9     8     5     5    3    3    4    6    9   10

``` r
panels <- c("Dengue cases (thousands)", "Rain (mm a day)")
season <- data.frame(month = rep(1:12, 2),
  value = c(usual_cases / 1000, usual_rain),
  panel = factor(rep(panels, each = 12), levels = panels))
ggplot(season, aes(month, value, fill = panel)) +
  geom_col(width = 0.75, colour = NA) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981"),
                    guide = "none") +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = 1:12,
    labels = c("J", "F", "M", "A", "M", "J",
               "J", "A", "S", "O", "N", "D")) +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## Was a wet March followed by a bad May?

The course asks whether the rain of March tells us about the fever of May. The
fair comparison is with other years. Was this March wetter than a usual March?
Was the May that followed worse than a usual May?

{{% lectures/walkthrough id="1" %}}
What followed the wettest Marches?
<!--slot-->

1.  Average the ten Marches and the ten Mays.

    March rain: 9.0 mm a day. May cases:
    12,575.

2.  The wettest March was in 2021, with 11.4.
    See how its May compares.

    6,677 / 12,575 =
    0.53 of usual

3.  The next wettest was in 2020, with
    11.1.

    10,725 / 12,575 =
    0.85 of usual

4.  Now the worst May of all, in 2024. Its March had 9.7,
    only a little wet.

    32,020 / 12,575 =
    2.55 times usual

{{% lectures/result %}}

The two wettest Marches were followed by Mays below the usual. Three years
prove nothing either way, so we need all the months.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
march <- setNames(before(rain, 0)[m == 3], 2015:2024)
may <- setNames(monthly[m == 5], 2015:2024)
wettest <- names(sort(march, decreasing = TRUE))[1:2]
round(march, 1)
```

    2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 
     9.0  8.2  7.7  9.2  7.8 11.1 11.4  8.4  7.9  9.7 

``` r
round(may / mean(may), 2)
```

    2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 
    0.94 1.52 0.43 0.44 1.00 0.85 0.53 0.99 0.75 2.55 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The distance of a month from its usual value for that time of year is called an
**anomaly**. We take it for dengue (on the scale of ratios, as before) and for
rain, warmth and El Niño. Then we ask how strongly dengue goes with each, the
same month and up to eight months later. That gap in time is the
[lag](/lectures/time-series/order/).

El Niño is a warming of the central Pacific that shifts weather far away. It is
measured by how many degrees warmer than usual that stretch of ocean is. In
these data, El Niño months were drier and warmer than usual in Indonesia.

<figure id="fig-lead">
<img src="figures/fig-lead-1.svg" alt="Three panels of bars for 0 to 8 months before. Rain: small bars near zero at 0 to 2 months, then bars below zero, down to −0.44. Warmth: bars above zero, highest at 3 months, 0.64. El Nino: bars above zero, highest at 4 months, 0.57." loading="lazy">
<figcaption>Figure 2: Correlation of the dengue anomaly with the rain, warmth and El Niño of some months before. The season is taken out of all four.</figcaption>
</figure>

<a href="#fig-lead" class="quarto-xref">Figure 2</a> is bad news for the officer. With the season gone, rain shows little
link with dengue in the same month or the two after: the correlations are
0.14, 0.13 and 0.05. Four to six
months later it even goes with fewer cases (−0.22 to
−0.40). Warmth and El Niño go with *more* dengue, at their
strongest 0.64 three months later and 0.57 four
months later.

Those last bars look impressive. How impressive should they be?

{{% lectures/code %}}

``` r
usual <- function(x) x - ave(x, m, FUN = function(z) {
  mean(z, na.rm = TRUE)
})
dengue_off <- usual(y)
drivers <- list(Rain = rain, Warmth = warmth, "El Nino" = nino)
lead <- sapply(drivers, function(x) {
  sapply(0:8, function(k) {
    cor(dengue_off, usual(before(x, k)), use = "complete.obs")
  })
})
rownames(lead) <- 0:8
round(lead, 2)
```

       Rain Warmth El Nino
    0  0.14   0.42    0.33
    1  0.13   0.49    0.42
    2  0.05   0.58    0.50
    3 -0.11   0.64    0.55
    4 -0.22   0.63    0.57
    5 -0.34   0.56    0.56
    6 -0.40   0.49    0.53
    7 -0.44   0.39    0.48
    8 -0.43   0.28    0.41

``` r
nino_link <- c(
  rain = cor(usual(before(nino, 0)), usual(before(rain, 0))),
  warmth = cor(usual(before(nino, 0)), usual(before(warmth, 0))))
round(nino_link, 2)
```

      rain warmth 
     -0.45   0.62 

``` r
shown <- data.frame(months = rep(0:8, 3), r = c(lead),
  what = factor(rep(names(drivers), each = 9),
                levels = names(drivers),
                labels = c("Rain", "Warmth", "El Ni\u00f1o")))
ggplot(shown, aes(months, r)) +
  geom_col(width = 0.65, colour = NA) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  facet_wrap(~what, ncol = 1) +
  scale_x_continuous(breaks = 0:8) +
  scale_y_continuous(breaks = c(-0.4, 0, 0.4)) +
  labs(x = "Months before", y = "Correlation")
```

{{% /lectures/code %}}

## A warm year is not twelve witnesses

A rumour heard from twelve neighbours who all had it from one is still one
report. Monthly series are like that. A warm month is usually followed by a warm
month, and a bad month of dengue by a bad month.

We can see the damage where we know the answer. A computer makes two
**simulated** series of 120 months that have nothing to do with each other.
Each has a strong [echo](/lectures/time-series/arima/): a month keeps nine
tenths of the month before. Then we fit a line between them in the ordinary
way, which treats every month as a fresh witness.

{{% lectures/keynumber %}}
49%
<!--slot-->

of simulated pairs of unrelated series are declared "significantly" linked by
the ordinary line. The test promises 5%.

{{% /lectures/keynumber %}}

This is the [nonsense correlation](/lectures/time-series/stationarity/) again,
and no wandering is needed. Memory is enough.

{{% lectures/walkthrough id="2" %}}
What are our ten years worth?
<!--slot-->

1.  Measure how alike neighbouring months are, as a correlation. The dengue
    anomaly has 0.93 and the warmth anomaly
    0.81. Multiply them.

    0.93 × 0.81 =
    0.75

2.  Turn the product into the share of each month that counts.

    (1 − 0.75) /
    (1 + 0.75) =
    0.141

3.  Apply that share to our months with a count.

    118 × 0.141 =
    17

{{% lectures/result %}}

For a link with warmth, ten years are worth about
17 separate months. With El Niño, which changes
more slowly still, about 6.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$n_{\text{worth}} \approx n \, \frac{1 - r_x r_y}{1 + r_x r_y}$$

\(n\) is the number of months, \(r_x\) and \(r_y\) the correlation of each
series with itself one month before. It assumes a simple echo in both, so
take it as a rough guide.[^4]

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
filled <- dengue_off # blanks filled halfway, for this sum only
gap <- which(is.na(filled))
filled[gap] <- (filled[gap - 1] + filled[gap + 1]) / 2
next_month <- function(x) acf(x, plot = FALSE)$acf[2]
memory <- c(dengue = next_month(filled),
  warmth = next_month(usual(before(warmth, 0))),
  nino = next_month(usual(before(nino, 0))),
  rain = next_month(usual(before(rain, 0))))
memory <- round(memory, 2) # two decimals, as by hand
memory
```

    dengue warmth   nino   rain 
      0.93   0.81   0.97   0.55 

``` r
seen <- sum(!is.na(monthly))
shrink <- (1 - memory[["dengue"]] * memory[-1]) /
  (1 + memory[["dengue"]] * memory[-1])
round(seen * shrink)
```

    warmth   nino   rain 
        17      6     38 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

With so little news, a correlation of 0.57 can easily be luck.
We need a method that knows the months are not separate.

{{% lectures/deeper %}}
Two cures: model the leftovers, or prewhiten
<!--slot-->

The same simulated pairs, fitted with a model that lets the leftovers echo,
were declared linked in 7% of cases, far nearer
the promised 5%.

**Prewhitening** is the other cure, used to choose lags. Fit an autoregression
to the predictor's anomaly, so that only its surprises are left. Pass dengue
through the *same* filter. Then correlate the two at each lag. If the predictor
is unrelated, these correlations are roughly noise, within about
<span class="lc-nowrap">\(\pm 2 / \sqrt{n}\).</span>

{{% lectures/table %}}
<div class="table-scroll">

| Months before |  Rain | Warmth | El Niño |
|--------------:|------:|-------:|--------:|
|             0 |  0.11 |   0.13 |   −0.03 |
|             1 |  0.15 |   0.05 |   −0.12 |
|             2 |  0.10 |   0.20 |    0.11 |
|             3 | −0.07 |   0.41 |    0.17 |
|             4 | −0.15 |   0.30 |    0.21 |
|             5 | −0.21 |   0.17 |    0.00 |
|             6 | −0.23 |   0.14 |   −0.07 |

</div>
<!--slot-->
Correlations after prewhitening. Beyond about 0.19 is more than chance usually gives.
{{% /lectures/table %}}

The tall bars of <a href="#fig-lead" class="quarto-xref">Figure 2</a> shrink to a fraction. Warmth two to four months
before is over the line, most clearly at three (0.41), and El
Niño four months before is just over it (0.21). Rain five and six months before is over it
on the side of *fewer* cases. Prewhitening is for looking, and its answers
depend on the filter chosen.

{{% lectures/code %}}

``` r
white <- sapply(drivers, function(x) {
  xa <- usual(before(x, 0))
  a <- ar(xa, order.max = 3)$ar
  through <- function(z) {
    as.vector(stats::filter(z, c(1, -a), sides = 1))
  }
  xw <- through(xa)
  yw <- through(filled)
  sapply(0:6, function(k) {
    cor(head(xw, 120 - k), yw[(1 + k):120], use = "complete.obs")
  })
})
rownames(white) <- 0:6
round(white, 2)
```

       Rain Warmth El Nino
    0  0.11   0.13   -0.03
    1  0.15   0.05   -0.12
    2  0.10   0.20    0.11
    3 -0.07   0.41    0.17
    4 -0.15   0.30    0.21
    5 -0.21   0.17    0.00
    6 -0.23   0.14   -0.07

``` r
round(2 / sqrt(110), 2) # roughly, the line for chance
```

    [1] 0.19

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(7)
echo <- function(n = 120) {
  as.vector(arima.sim(list(ar = 0.9), n))
}
tries <- replicate(500, {
  a <- echo()
  b <- echo() # made apart from a
  line <- summary(lm(a ~ b))$coefficients["b", 4]
  with_memory <- tryCatch({
    f <- arima(a, order = c(1, 0, 0), xreg = b)
    abs(coef(f)[["b"]]) / sqrt(f$var.coef["b", "b"]) > 1.96
  }, error = function(e) NA)
  c(line = line < 0.05, memory = with_memory)
})
alarms <- rowMeans(tries, na.rm = TRUE)
alarms
```

      line memory 
      0.49   0.07 

{{% lectures/then %}}
What are our ten years worth?
{{% /lectures/then %}}
{{% lectures/then %}}
Two cures: model the leftovers, or prewhiten
{{% /lectures/then %}}
{{% /lectures/code %}}

## Let the leftovers remember

Draw a **regression**, a line that explains the cases by the time of year and
by one thing outside. Instead of pretending that what it leaves over is fresh
each month, give these leftovers a memory: the two-month echo of [Two Kinds of Memory](/lectures/time-series/arima/).
The line and the memory are fitted together. This is called **regression with
ARIMA errors**.[^5]

For the time of year we add up smooth waves, one that rises and falls once a
year, one twice, and so on. They are called **Fourier terms**. Smooth series
need only a pair or two. Ours needs all six, because January jumps. All nine
times it stood above the December just before, typically
1.9 times as
high. The file does not say why.

Now we try rain, warmth and El Niño, one at a time, from the same month to six
months before. <a href="#fig-effects" class="quarto-xref">Figure 3</a> shows what each is worth, the ordinary way and with
memory. To compare them, each is measured by a typical swing from usual:
1.7 mm of rain a day,
0.44 °C of warmth,
0.90 °C of El Niño.

<figure id="fig-effects">
<img src="figures/fig-effects-1.svg" alt="Three panels for rain, warmth and El Nino, 0 to 6 months before. Triangles for the ordinary line often lie far from zero. Circles for the model with memory lie mostly near zero with intervals that cross it. Clear exceptions: warmth 3 months before, about 8%, and El Nino 2 to 5 months before, up to about 40%." loading="lazy">
<figcaption>Figure 3: Percent more dengue for one typical swing above usual, some months before, with 95% confidence intervals. Each point is a separate model, with the season in it.</figcaption>
</figure>

The ordinary line finds something almost everywhere. With memory, most of it
melts. For rain, not one of the seven single months stands clear. Take rain two
months before, the rain of March for the fever of May. A typical swing goes
with 2.6% more cases, and plausible values run from
−0.3% to 5.5%.

Two things do stand. A warm swing goes with 8% more
cases three months later (95% confidence interval
4% to 13%). A typical
El Niño swing goes with 40% more four months
later (18% to
66%).

Be careful all the same. We looked 21 times. If nothing were linked at all,
about one look in 20 would still seem clear by luck. These two are strong enough
to survive that, but they are the best of many, so their size is probably
flattered. Warmth stands out at one lag only, which is odd for something that
changes slowly. And ten years hold just two strong spells of El Niño.

{{% lectures/deeper %}}
The model, the waves for April, and the checks
<!--slot-->

Let \(y_t\) be the logarithm of the cases in month <span class="lc-nowrap">\(t\),</span> and \(x_{t-k}\) the
predictor \(k\) months before:

$$y_t = a + S_t + b \, x_{t-k} + \eta_t$$

$$\eta_t = \phi_1 \eta_{t-1} + \phi_2 \eta_{t-2} + e_t$$

Here \(S_t\) is the season, \(\eta_t\) the leftover and \(e_t\) its fresh
surprise. The season is a sum of \(K\) pairs of waves,

$$S_t = \sum_{j=1}^{K} \left( s_j \sin \tfrac{2 \pi j t}{12} + c_j \cos \tfrac{2 \pi j t}{12} \right)$$

with \(s_6\) left out, since that sine is always zero. That leaves 11 numbers,
as many as one for each month but one.

**April by hand, first pair.** April is month 4, where the slow sine is
0.866 and the slow cosine −0.500:

$$0.445 \times 0.866 = 0.385$$

$$0.026 \times (-0.500) = -0.013$$

Together 0.372. The other five pairs add
−0.137. The total, 0.235, means that April
stands at 1.27 times the level of a middle month, about
11,700 cases.

**Twenty-one looks.** To allow for them, ask each look to pass a line 21 times
stricter than the usual one (Bonferroni's rule). Estimate divided by standard
error must then pass 3.04 instead of 1.96.

Warmth has 3.52 and El Niño 3.89. The best of
the single rain months has 1.78.

**How many pairs?** AICc, lower being better, as in
[Two Kinds of Memory](/lectures/time-series/arima/):

From one pair to six, the models lie
80, 77, 71, 60, 38, 0 points behind the best. The
surprises of the chosen model pass the Ljung-Box test (p =
0.62): if they were pure noise, autocorrelations this large
would turn up about 62 times in 100. That does not
prove there is no memory left.

Blank months are left blank. With them, the fitting routine can stop far from the best fit
without a warning, so we start the search in several places.

{{% lectures/code %}}

``` r
base <- remember(y, waves())
co <- coef(base)
# April is month 4 of the wave
april <- waves(t = 4)
parts <- co[colnames(april)] * april[1, ]
pair <- tapply(parts, as.integer(sub("[a-z]+", "", names(parts))),
               sum)
round(april[1, 1:2], 3)
```

      sin1   cos1 
     0.866 -0.500 

``` r
round(co[c("sin1", "cos1")], 3)
```

     sin1  cos1 
    0.445 0.026 

``` r
round(pair, 3)
```

         1      2      3      4      5      6 
     0.372 -0.099 -0.053  0.056  0.001 -0.042 

``` r
round(c(sum = sum(pair), times = exp(sum(pair))), 3)
```

      sum times 
    0.235 1.265 

``` r
round(exp(co[["intercept"]] + sum(pair))) # April's cases
```

    [1] 11737

``` r
z_of <- function(x) {
  f <- remember(y, cbind(waves(), x = x))
  coef(f)[["x"]] / sqrt(f$var.coef["x", "x"])
}
z <- c(warmth = z_of(before(warmth, 3)),
       nino = z_of(before(nino, 4)),
       rain = z_of(before(rain, 2)))
round(c(z, line = qnorm(1 - 0.025 / 21)), 2)
```

    warmth   nino   rain   line 
      3.52   3.89   1.78   3.04 

``` r
aicc <- function(f) {
  k <- length(coef(f)) + 1
  AIC(f) + 2 * k * (k + 1) / (f$nobs - k - 1)
}
score <- sapply(1:6, function(K) aicc(remember(y, waves(K))))
round(score - min(score))
```

    [1] 80 77 71 60 38  0

``` r
test <- Box.test(residuals(base), 24, "Ljung-Box", fitdf = 2)
round(test$p.value, 2)
```

    [1] 0.62

{{% /lectures/code %}}
{{% /lectures/deeper %}}

And the officer's "weeks of rain"? Average the rain of a month and the two
before it, and a small signal appears: 14% more cases for a
typical swing of 1.4 mm a day (7% to
22%). We found it only after trying several stretches of
months. The rain of three to eight months before points the other way
(−18%). Take the three-month rain as a hint to test on new
data.

{{% lectures/deeper %}}
How fragile are these three?
<!--slot-->

We change one choice at a time: how the provinces are averaged, which years are
used, and how the season is handled. The last row compares each month with a
year before, the model of Two Kinds of Memory, in place of the waves.

{{% lectures/table %}}
<div class="table-scroll">

| Check           | Warmth | El Niño | Rain |
|:----------------|-------:|--------:|-----:|
| As above        |     8% |     40% |  14% |
| Provinces equal |    12% |     40% |  13% |
| By their cases  |     9% |     40% |  14% |
| 2015 to 2019    |    10% |     37% |  15% |
| 2020 to 2024    |     7% |     61% |  10% |
| Year before     |     8% |     41% |  14% |

</div>
<!--slot-->
Percent more cases for a typical swing: warmth 3 months before, El Niño 4, rain over 3 months.
{{% /lectures/table %}}

The signs hold in every row. The sizes move, some by half as much again.
Averaging warmth
over one city per province is rough, and the two halves of the record are short.

{{% lectures/code %}}

``` r
three <- function(people_weight, keep = 1:120, differ = FALSE) {
  w <<- people_weight # the weights used by national()
  xs <- list(warm = before(national(climate$temperature), 3),
             nino = before(national(climate$nino), 4),
             rain = (before(national(climate$rain), 0) +
                     before(national(climate$rain), 1) +
                     before(national(climate$rain), 2)) / 3)
  s <- c(swing[["Warmth"]], swing[["El Nino"]], s3)
  sapply(1:3, function(i) {
    X <- cbind(x = xs[[i]])
    if (!differ) X <- cbind(waves(), X)
    f <- remember(y[keep], X[keep, , drop = FALSE],
                  seasonal = c(0, as.numeric(differ),
                               as.numeric(differ)))
    100 * (exp(coef(f)[["x"]] * s[i]) - 1)
  })
}
by_people <- w
cases_of <- tapply(dengue$cases, dengue$province, sum,
                   na.rm = TRUE)
checks <- rbind(
  "As above" = three(by_people),
  "Provinces equal" = three(rep(1, nrow(climate))),
  "By their cases" = three(as.vector(cases_of[climate$province])),
  "2015 to 2019" = three(by_people, keep = 1:60),
  "2020 to 2024" = three(by_people, keep = 61:120),
  "Year before" = three(by_people, differ = TRUE))
w <- by_people
colnames(checks) <- c("warmth", "nino", "rain")
round(checks)
```

                    warmth nino rain
    As above             8   40   14
    Provinces equal     12   40   13
    By their cases       9   40   14
    2015 to 2019        10   37   15
    2020 to 2024         7   61   10
    Year before          8   41   14

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# pairs of waves: one a year, two a year, and so on to six
waves <- function(pairs = 6, t = 1:120) {
  z <- do.call(cbind, lapply(seq_len(pairs), function(k) {
    z <- cbind(sin(2 * pi * k * t / 12), cos(2 * pi * k * t / 12))
    colnames(z) <- paste0(c("sin", "cos"), k)
    z
  }))
  # the sine of six waves a year is always zero
  z[, colnames(z) != "sin6", drop = FALSE]
}
# regression whose leftovers follow ARIMA; several starts,
# keep the highest likelihood
remember <- function(y, X, order = c(2, 0, 0),
                     seasonal = c(0, 0, 0)) {
  terms <- order[1] + order[3] + seasonal[1] + seasonal[3]
  # NA: arima starts the regression part from an ordinary line
  line <- rep(NA, ncol(X) + (order[2] + seasonal[2] == 0))
  from <- function(first) {
    init <- if (!is.null(first)) {
      c(first, rep(0, terms - length(first)), line)
    }
    tryCatch(suppressWarnings(do.call(arima, list(x = y,
      order = order,
      seasonal = list(order = seasonal, period = 12),
      xreg = X, init = init, method = "ML",
      optim.control = list(maxit = 1000)))),
      error = function(e) NULL)
  }
  fits <- list(from(NULL), from(0.5))
  if (order[1] > 1) fits <- c(fits, list(from(c(1.3, -0.4))))
  fits <- Filter(Negate(is.null), fits)
  fits[[which.max(sapply(fits, function(f) f$loglik))]]
}
```

``` r
swing <- sapply(drivers, function(x) sd(usual(before(x, 0))))
# percent more cases for one typical swing, with 95% interval
as_percent <- function(b, se, s) {
  100 * (exp((b + c(0, -1.96, 1.96) * se) * s) - 1)
}
plain_line <- function(x, s) {
  co <- summary(lm(y ~ waves() + x))$coefficients["x", ]
  as_percent(co[1], co[2], s)
}
with_memory <- function(x, s) {
  f <- remember(y, cbind(waves(), x = x))
  as_percent(coef(f)[["x"]], sqrt(f$var.coef["x", "x"]), s)
}
ways <- c("Ordinary line", "With memory")
effects <- do.call(rbind, lapply(names(drivers), function(d) {
  do.call(rbind, lapply(0:6, function(k) {
    x <- before(drivers[[d]], k)
    v <- rbind(plain_line(x, swing[[d]]),
               with_memory(x, swing[[d]]))
    data.frame(what = d, months = k, way = ways,
               est = v[, 1], low = v[, 2], high = v[, 3])
  }))
}))
kept <- effects[effects$way == "With memory", ]
print(cbind(kept[, 1:2], round(kept[, 4:6], 1)),
      row.names = FALSE)
```

        what months  est   low high
        Rain      0  1.3  -1.5  4.1
        Rain      1  1.3  -1.6  4.2
        Rain      2  2.6  -0.3  5.5
        Rain      3 -1.5  -4.4  1.4
        Rain      4 -1.6  -4.5  1.4
        Rain      5 -0.5  -3.3  2.5
        Rain      6  0.3  -2.5  3.2
      Warmth      0  2.8  -1.8  7.7
      Warmth      1 -2.6  -7.1  2.1
      Warmth      2 -0.9  -5.5  3.9
      Warmth      3  8.4   3.7 13.4
      Warmth      4  2.3  -2.3  7.2
      Warmth      5 -1.4  -5.6  3.1
      Warmth      6  0.1  -4.2  4.6
     El Nino      0  5.5 -14.2 29.7
     El Nino      1  8.2 -11.9 32.9
     El Nino      2 24.8   4.0 49.6
     El Nino      3 34.4  13.2 59.5
     El Nino      4 40.1  18.2 66.1
     El Nino      5 22.5   2.0 47.1
     El Nino      6 19.5  -1.0 44.3

``` r
pick <- function(d, k) kept[kept$what == d & kept$months == k, ]
```

``` r
effects$what <- factor(effects$what, levels = names(drivers),
  labels = c("Rain", "Warmth", "El Ni\u00f1o"))
effects$way <- factor(effects$way, levels = ways)
ggplot(effects, aes(months, est, colour = way, shape = way)) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_linerange(aes(ymin = low, ymax = high), linewidth = 0.7,
                 position = position_dodge(width = 0.55)) +
  geom_point(size = 2.4,
             position = position_dodge(width = 0.55)) +
  scale_colour_manual(NULL, values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(NULL, values = c(17, 16)) +
  facet_wrap(~what, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = 0:6) +
  scale_y_continuous(breaks = function(v) pretty(v, 3)) +
  labs(x = "Months before", y = "More cases (%)")
```

{{% lectures/then %}}
The model, the waves for April, and the checks
{{% /lectures/then %}}

``` r
rain3 <- (before(rain, 0) + before(rain, 1) + before(rain, 2)) / 3
older <- rowMeans(sapply(3:8, function(k) before(rain, k)))
s3 <- sd(usual(rain3))
together <- with_memory(rain3, s3)
long_ago <- with_memory(older, sd(usual(older)))
round(rbind(recent_three = together, three_to_eight = long_ago))
```

                   [,1] [,2] [,3]
    recent_three     14    7   22
    three_to_eight  -18  -25   -9

{{% lectures/then %}}
How fragile are these three?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The rain that has not fallen yet

A forecast of May made in February cannot know the rain of April. There are
three ways out. Guess it as the usual rain for that month, use only weather
that has already happened, or cheat and use the true future, to see what
knowing it would be worth.

We put this to the test of
[Seventy Per Cent Sure](/lectures/time-series/scoring/). Its best forecaster was
ARIMA, which knows only past cases. We hand it the weather, again as a
regression with memory. Each forecast is marked with the same **weighted
interval score**: a miss in cases that also charges for wide ranges. Lower is
better. The months are the same, from 2020 to 2024, forecast one month and three
months ahead. For rain we take the three-month average. As a second set we take warmth three
months before and El Niño four months before.

{{% lectures/table id="tbl-race" %}}
<div class="table-scroll">

| Forecast uses                   | 1 month | 3 months |
|:--------------------------------|--------:|---------:|
| Past cases only                 |   1,052 |    2,275 |
| and rain already fallen         |   1,033 |    2,248 |
| and rain, unseen months guessed |   1,055 |    2,024 |
| and warmth, El Niño             |     964 |    1,822 |
| and the true rain (cheating)    |     993 |    1,955 |

</div>
<!--slot-->
Table 1: Weighted interval score in cases, by months ahead. Lower is better.
{{% /lectures/table %}}

With past cases only, ARIMA scores 1,052 one month ahead,
just as in the last chapter. Warmth and El Niño do best, at
964. Three months ahead the gap is wider:
1,822 against 2,275, about
20% lower. All the
weather they use there has already happened. Rain helps less, and even the true
rain, which nobody has, does not catch them (<a href="#tbl-race" class="quarto-xref">Table 1</a>).

{{% lectures/deeper %}}
The forecast test, and what to report
<!--slot-->

The model is refitted at every starting point. Its range comes from the normal
curve on the logarithm, and it leaves out the doubt about the coefficients and
about guessed rain. With blank months the search is started in two places. The
starting values of the weather part are left missing, so that the fitting routine
finds them itself. With more than one predictor it searches in turned coordinates, where
values typed by hand mislead it.

The score in cases is ruled by outbreak months. Scoring the logarithms counts
each month's miss as a ratio. And a 70% range should hold the truth 70 times in
100.

On the logarithms warmth and El Niño lower the score by
5% at one month and 8% at three, less than
in cases. Three months ahead, the interval for that gain runs from
−0.05 to 0.06. The 70% ranges held
58% of the time without weather and
66% with warmth and El Niño.

{{% lectures/table %}}
<div class="table-scroll">

| Year | Past only | Warmth, El Niño |
|:-----|----------:|----------------:|
| 2020 |     1,510 |             933 |
| 2021 |     1,828 |           1,835 |
| 2022 |     2,883 |           3,177 |
| 2023 |     1,299 |             944 |
| 2024 |     3,789 |           2,147 |

</div>
<!--slot-->
Score three months ahead, year by year.
{{% /lectures/table %}}

The gain is uneven: the weather helped in
three years of five, most of all in 2024.

A forecaster in real time would face more: late and revised reports, weather
that takes a while to appear, and an El Niño number that is an average over
three months. For a report, say which predictors and lags were tried and how
they were chosen, how future values were filled in, the same model without them,
and the ranges.

{{% lectures/code %}}

``` r
logs <- mark("logs")
round(logs, 3)
```

              1     3
    past  0.091 0.208
    old   0.091 0.209
    guess 0.095 0.200
    warm  0.087 0.192
    true  0.089 0.196

``` r
held <- mark("held")
round(100 * held)
```

           1  3
    past  68 58
    old   66 61
    guess 61 69
    warm  68 66
    true  68 58

``` r
saved <- 100 * (1 - logs["warm", ] / logs["past", ])
on_logs <- rbind("1 month" = gain(1, "warm", "logs"),
  "3 months" = gain(3, "warm", "logs"))
round(on_logs, 3)
```

              gain   2.5% 97.5%
    1 month  0.004 -0.014 0.015
    3 months 0.016 -0.052 0.063

``` r
ahead3 <- made[made$h == 3 & made$model %in% c("past", "warm"), ]
by_year <- tapply(ahead3$score,
  list(year[ahead3$t], factor(ahead3$model, c("past", "warm"))),
  mean)
round(by_year)
```

         past warm
    2020 1510  933
    2021 1828 1835
    2022 2883 3177
    2023 1299  944
    2024 3789 2147

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Is the gain real? Five years are few. Drawing the months again in blocks of a year, the
gain from warmth and El Niño three months ahead could be anything from a loss of
175 to a gain of 1,039 (a rough
95% interval). One month ahead the interval spans zero too.
The gain may be nothing. And we picked the lags after looking at all ten years, the test years
included, which flatters them.

{{% lectures/takeaway %}}

Five years of testing may be too few to show that a link helps a forecast.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
probs <- c(0.05, 0.1, 0.15, 0.25, 0.5, 0.75, 0.85, 0.9, 0.95)
warm3 <- before(warmth, 3)
nino4 <- before(nino, 4)
old_rain <- function(h) {
  (before(rain, h) + before(rain, h + 1) +
     before(rain, h + 2)) / 3
}
# the ARIMA of "Seventy Per Cent Sure", from the months up to o;
# X holds the weather, if any
fit_to <- function(o, X = NULL) {
  from <- function(first) {
    # NA: arima finds its own start for the weather part
    init <- c(first, rep(NA, if (is.null(X)) 0 else ncol(X)))
    tryCatch(suppressWarnings(do.call(arima, list(x = y[1:o],
      order = c(2, 0, 0),
      seasonal = list(order = c(0, 1, 1), period = 12),
      xreg = if (!is.null(X)) X[1:o, , drop = FALSE], init = init,
      method = "ML", optim.control = list(maxit = 1000)))),
      error = function(e) NULL)
  }
  fits <- Filter(Negate(is.null),
    list(from(c(0.5, 0, -0.5)), from(c(1, -0.3, -0.5))))
  fits[[which.max(sapply(fits, function(f) f$loglik))]]
}
# nine quantiles of the forecast, h months after o
quantiles <- function(f, o, h, X = NULL) {
  p <- predict(f, n.ahead = h,
    newxreg = if (!is.null(X)) X[o + 1:h, , drop = FALSE])
  exp(p$pred[h] + qnorm(probs) * p$se[h])
}
# what a forecaster at month o would put for later rain
cm <- rep(1:12, 11)
guessed <- function(x, o) {
  later <- (o + 13):132
  usually <- tapply(x[1:(o + 12)], cm[1:(o + 12)], mean)
  x[later] <- usually[cm[later]]
  x
}
three <- function(x) {
  (before(x, 0) + before(x, 1) + before(x, 2)) / 3
}
X_rain <- cbind(rain = rain3)
X_warm <- cbind(warm = warm3, nino = nino4)
made <- do.call(rbind, lapply(58:119, function(o) {
  past <- fit_to(o)
  wet <- fit_to(o, X_rain)
  warm <- fit_to(o, X_warm)
  r <- guessed(rain, o)
  horizons <- Filter(function(h) o + h >= 61 && o + h <= 120,
                     c(1, 3))
  do.call(rbind, lapply(horizons, function(h) {
    X_old <- cbind(rain = old_rain(h))
    q <- rbind(
      past = quantiles(past, o, h),
      old = quantiles(fit_to(o, X_old), o, h, X_old),
      guess = quantiles(wet, o, h, cbind(rain = three(r))),
      warm = quantiles(warm, o, h, X_warm),
      true = quantiles(wet, o, h, X_rain))
    colnames(q) <- probs
    data.frame(h = h, t = o + h, model = rownames(q), q,
               check.names = FALSE, row.names = NULL)
  }))
}))
made <- made[!is.na(monthly[made$t]), ] # blank months: no mark
```

``` r
# weighted interval score: twice the average pinball loss
wis <- function(q, obs) {
  loss <- sapply(seq_along(probs), function(j) {
    pmax(probs[j] * (obs - q[, j]),
         (1 - probs[j]) * (q[, j] - obs))
  })
  2 * rowMeans(loss)
}
q <- as.matrix(made[, as.character(probs)])
obs <- monthly[made$t]
made$score <- wis(q, obs)
made$logs <- wis(log(q), log(obs)) # on the scale of ratios
made$held <- obs >= q[, "0.15"] & obs <= q[, "0.85"]
models <- c("past", "old", "guess", "warm", "true")
mark <- function(what) {
  tapply(made[[what]], list(factor(made$model, models), made$h),
         mean)
}
score <- mark("score")
round(score)
```

             1    3
    past  1052 2275
    old   1033 2248
    guess 1055 2024
    warm   964 1822
    true   993 1955

``` r
# blocks of 12 months drawn again, as in "Seventy Per Cent Sure"
n <- sum(made$h == 1 & made$model == "past")
set.seed(1)
blocks <- replicate(5000, {
  first <- sample(n - 11, 5, replace = TRUE)
  (rep(first, each = 12) + 0:11)[1:n]
})
gain <- function(h, model, what = "score") {
  of <- function(m) made[[what]][made$h == h & made$model == m]
  d <- of("past") - of(model)
  draws <- apply(blocks, 2, function(i) mean(d[i]))
  c(gain = mean(d), quantile(draws, c(0.025, 0.975)))
}
gains <- rbind(gain(1, "warm"), gain(3, "warm"),
               gain(1, "guess"), gain(3, "guess"))
rownames(gains) <- c("warm 1", "warm 3", "guess 1", "guess 3")
round(gains)
```

            gain 2.5% 97.5%
    warm 1    88  -75   167
    warm 3   452 -175  1039
    guess 1   -3 -126    71
    guess 3  251  -33   497

{{% lectures/then %}}
The forecast test, and what to report
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the officer can be told

"So rain means nothing?" asks the officer. That is too strong. A single wet
month told us nothing clear in national figures. Three wet months together may add a little. Warmer months and
El Niño were followed by more dengue. Adding them improved the score of our best
forecaster, by an amount that luck could still explain.

None of this shows a cause. El Niño moves warmth and rain together. Immunity in
the population, mosquito control and the way cases are reported are not in our
file. [What If We Did?](/lectures/causal-inference/question/) is about what it takes
to say "because".

A national sum also blends places that differ. A study of Indonesia's provinces
found that climate and dengue hang together so differently from one to another
that one national way of predicting will not do.[^6] And climate does not
always help: for dengue in Mexico, adding it to seasonal models of the past
counts did not significantly improve the forecasts.[^7]

For the beds: next month, the latest counts do most of the work. A few months
out, watch warm months and El Niño, give a range, and say that the evidence
rests on a few years. Do not order beds on rain alone.

"Fine," says the officer. "That works for a whole country. One of our health
centres had seven patients in all of last week." Can the same tools count that few?
That is [Small Numbers Every Week](/lectures/time-series/counts/).

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0).

[^2]: Rain and temperature: NASA Langley Research Center, POWER project,
    <https://power.larc.nasa.gov/>, fetched in December 2026. El Niño: the
    Oceanic Niño Index of the NOAA Climate Prediction Center, an average over
    three months, <https://www.cpc.ncep.noaa.gov/data/indices/oni.ascii.txt>.

[^3]: For more on seasons, confounders and delays in studies of this
    kind: Bhaskaran, K., Gasparrini, A., Hajat, S., Smeeth, L., & Armstrong, B.
    (2013). Time series regression studies in environmental epidemiology.
    *International Journal of Epidemiology*, 42(4), 1187-1195.
    <https://doi.org/10.1093/ije/dyt092>

[^4]: Bretherton, C. S., Widmann, M., Dymnikov, V. P., Wallace, J. M., &
    Bladé, I. (1999). The effective number of spatial degrees of freedom of a
    time-varying field. *Journal of Climate*, 12(7), 1990-2009.
    <https://doi.org/10.1175/1520-0442(1999)012%3C1990:TENOSD%3E2.0.CO;2>. It
    also reviews the effective sample size for correlating two time series.

[^5]: Hyndman, R. J., & Athanasopoulos, G. (2021). *Forecasting: Principles
    and Practice* (3rd ed.). OTexts. Chapter 10 treats regression with ARIMA
    errors, Fourier terms and lagged predictors: <https://otexts.com/fpp3/>.

[^6]: Djaafara, B. A., et al. (2026). Dengue transmission heterogeneity
    across Indonesia's archipelago: climate-driven spatiotemporal patterns and
    policy implications. *PLOS Neglected Tropical Diseases*, 20(3), e0014135.
    <https://doi.org/10.1371/journal.pntd.0014135>

[^7]: Johansson, M. A., Reich, N. G., Hota, A., Brownstein, J. S., &
    Santillana, M. (2016). Evaluating the performance of infectious disease
    forecasts: a comparison of climate-driven and seasonal dengue forecasts for
    Mexico. *Scientific Reports*, 6, 33707.
    <https://doi.org/10.1038/srep33707>
