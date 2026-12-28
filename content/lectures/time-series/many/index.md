---
title: Thirty-Three Provinces
description: >-
  Forecasts of dengue for thirty-three provinces are added up and do not match
  the forecast for the country. Does one province run ahead of another, does its
  past help, and how do we make the numbers add up?
date: 2021-06-26T00:00:00.000Z
weight: 130
tags:
  - time-series
  - forecasting
  - dengue
  - simulation
  - r
math: true
params:
  kind: lecture
---


[The Level Nobody Sees](/lectures/time-series/state-space/) followed one line,
the whole country's. It is a sum over thirty-three provinces. Do they move
together, and do thirty-three series know more than one?

The district health officer's question is more urgent. At the end of November 2024 you forecast December for each province of Indonesia and for the whole country,
one at a time, each from its own past. "I added up your provinces and got
11,100," says the officer. "Your forecast
for the country says 11,500. Which one do I send?"

So we ask: **does one province run ahead of another, does its past help to
forecast the other, and how do we make thirty-three forecasts add up to the
forecast for the country?**

The numbers are real reports of cases by province and month, 2015 to
2024.[^1] February 2016 and September 2020 are blank everywhere. Where a
forecast needs a blank month, it takes a value between the neighbouring months,
and no such value is ever scored. Our forecaster is deliberately plain: the
calendar month, and the last two months of the same place, a short
[echo](/lectures/time-series/arima/).

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
dengue <- dengue[order(dengue$province, dengue$year,
                       dengue$month), ]
prov <- unique(dengue$province)
# one column for each province, one row for each month
cases <- sapply(prov,
  function(p) dengue$cases[dengue$province == p])
m <- rep(1:12, 10) # calendar month
island <- dengue$island[match(prov, dengue$province)]
c(provinces = ncol(cases), months = nrow(cases),
  blank = sum(is.na(rowSums(cases))), zeros = sum(cases == 0,
  na.rm = TRUE))
```

    provinces    months     blank     zeros 
           33       120         2        54 

``` r
# a zero where a typical month has 50 cases or more is taken
# to be a report that never arrived
typical <- apply(cases, 2, median, na.rm = TRUE)
lost <- which(cases == 0 & rep(typical >= 50, each = 120))
clean <- replace(cases, lost, NA)
# 40 series: the country, 6 groups of islands, 33 provinces
S <- rbind(1,
  t(sapply(unique(island), function(g) +(island == g))),
  diag(33))
rownames(S) <- c("Indonesia", unique(island), prov)
colnames(S) <- prov
forty <- cases %*% t(S) # totals of what was reported
forty[, prov] <- clean
logs <- log(forty + 1)
months <- model.matrix(~ factor(m))[, -1] # calendar month
back <- function(x, k) c(rep(NA, k), head(x, -k))
# a series as it was known at the end of month o
upto <- function(x, o) {
  x <- x[1:o]
  for (t in which(is.na(x))) {
    x[t] <- if (t < o) {
      mean(x[c(t - 1, t + 1)], na.rm = TRUE)
    } else x[t - 1]
  }
  c(x, rep(NA, 120 - o))
}
# the forecaster: a regression for the month h ahead on the
# calendar month and the last two months (and, later, others)
direct <- function(y, z, o, h, extra = NULL) {
  X <- cbind(1, months, back(z, h), back(z, h + 1))
  if (!is.null(extra)) {
    X <- cbind(X, apply(as.matrix(extra), 2, back, k = h))
  }
  ok <- which(complete.cases(X, y) & seq_along(y) <= o)
  f <- lm.fit(X[ok, ], y[ok])
  b <- ifelse(is.na(f$coefficients), 0, f$coefficients)
  left <- rep(NA, 120)
  left[ok] <- f$residuals
  list(mid = sum(X[o + h, ] * b), left = left,
       rows = length(ok), numbers = ncol(X))
}
# nine quantiles: past misses laid around the forecast
probs <- c(0.05, 0.1, 0.15, 0.25, 0.5, 0.75, 0.85, 0.9, 0.95)
full <- which(complete.cases(logs)) # months nothing is missing
spread <- function(f, o) {
  miss <- f$left[full[full <= o]]
  miss <- miss[!is.na(miss)]
  pmax(quantile(exp(f$mid + miss) - 1, probs), 0)
}
```

``` r
# every one of the 40 series on its own, from every origin
own_fits <- function(h) {
  origins <- (61 - h):(120 - h) # targets in 2020 to 2024
  lapply(origins, function(o) {
    known <- apply(logs, 2, upto, o = o)
    fits <- lapply(colnames(logs), function(s) {
      direct(logs[, s], known[, s], o, h)
    })
    q <- t(sapply(fits, spread, o = o))
    rownames(q) <- colnames(logs)
    list(o = o, known = known, q = q,
      mid = sapply(fits, function(f) f$mid),
      left = sapply(fits, function(f) f$left))
  })
}
one_ahead <- own_fits(1)
three_ahead <- own_fits(3)
last <- one_ahead[[60]] # made in November for December 2024
december <- last$q[, "50%"]
opening <- c(country = december[["Indonesia"]],
  provinces_added = sum(december[prov]),
  happened = forty[[120, "Indonesia"]])
round(opening)
```

            country provinces_added        happened 
              11465           11092           14212 

{{% /lectures/code %}}

## Thirty-three calendars

First, each province's busiest month in an average year.

<figure id="fig-peaks">
<img src="figures/fig-peaks-1.svg" alt="A map of Indonesia made of 33 squares, one for each province, each labelled with its busiest month. January appears on 23 squares and February on 6. April is on Jakarta and Bali, September on North Sumatra and November on West Kalimantan. East Nusa Tenggara and South Kalimantan are darkest." loading="lazy">
<figcaption>Figure 1: The busiest month of an average year. Darker means a stronger season: the busiest month stands further above the quietest.</figcaption>
</figure>

In <a href="#fig-peaks" class="quarto-xref">Figure 1</a> 23 provinces peak in January and
6 in February. Be careful with January: across the country,
every January stood above the December before it, and the file does not say why.

Size differs far more. West Java reports about
2,200 cases in an average
month, Maluku about 17. And
54 times, a province reports no case at all for
a month. Remember those zeros.

Dengue can travel. In Thailand, a wave that returned about every
three years spread out from Bangkok at roughly 148 km a month.[^2] We ask
something smaller: does one province run a few months ahead of another?

{{% lectures/code %}}

``` r
usual <- apply(cases, 2,
  function(x) tapply(x, m, mean, na.rm = TRUE))
peak <- apply(usual, 2, which.max)
table(month.abb[peak])
```

    Apr Feb Jan Nov Sep 
      2   6  23   1   1 

``` r
swing <- apply(usual, 2, max) / apply(usual, 2, min)
round(range(swing), 1)
```

    [1]  1.7 19.1

``` r
round(sort(colMeans(cases, na.rm = TRUE))[c(1, 33)])
```

       Maluku West Java 
           17      2187 

``` r
spots <- unique(dengue[, c("province", "column", "row")])
map <- merge(data.frame(province = prov, label = month.abb[peak],
  swing = swing), spots)
map$band <- cut(map$swing, c(1, 2, 4, 8, Inf),
  c("under 2 times", "2 to 4", "4 to 8", "over 8"))
shade <- c("#e3f1f2", "#b5dadd", "#5aabb1", "#0a4f55")
names(shade) <- levels(map$band)
map$ink <- ifelse(map$swing > 4, "white", "#161c26")
isles <- data.frame(
  column = c(3.6, 2.4, 6.8, 10.7, 13.3, 9),
  row = c(1, 8, 2, 2, 6.2, 9.1),
  name = c("Sumatra", "Java", "Kalimantan", "Sulawesi",
           "Maluku,\nPapua", "Bali and east"))
ggplot(map, aes(column, row)) +
  geom_tile(aes(fill = band), colour = "white", linewidth = 1) +
  geom_text(aes(label = label, colour = ink)) +
  geom_text(data = isles, aes(label = name), lineheight = 0.9) +
  scale_fill_manual(values = shade, name = NULL) +
  scale_colour_identity() +
  scale_y_reverse() +
  coord_fixed(clip = "off") +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank(),
        legend.key.size = grid::unit(0.9, "lines"))
```

{{% /lectures/code %}}

## A shared season can point the wrong way

Slide one line along the other and see at which shift they fit best. The [correlation](/lectures/biostatistics/cor/) at each shift is the
**cross-correlation**.

We try it first where we know the answer. A computer makes two **simulated**
districts. What surprises the first turns up in the second two months later, so
the first runs ahead. Both have a season, and the second district's season
peaks two months before the first's.

<figure id="fig-sim">
<img src="figures/fig-sim-1.svg" alt="Three bar charts over shifts from 6 months behind to 6 ahead. As recorded, a smooth wave of bars with its top at -2 months, 0.79. Season taken out, a hill with its top at 2 months, 0.64. Season and memory taken out, one clear bar at 2 months, 0.46, and small bars elsewhere." loading="lazy">
<figcaption>Figure 2: Simulated. The truth is that the first district leads by two months (dashed line).</figcaption>
</figure>

As recorded, the best fit in <a href="#fig-sim" class="quarto-xref">Figure 2</a> is at −2 months:
the second district seems to lead. That is exactly backwards, because its
season comes first.

So take out each month's usual value and keep the distance from it, the
[anomaly](/lectures/time-series/regression/). The best shift moves to the right
one, 2, on a broad hill, because each series also
remembers its own past. Take that memory out too, keeping only each month's
surprise (**prewhitening**), and one bar stands, at 2.

<figure id="fig-pair">
<img src="figures/fig-pair-1.svg" alt="Two bar charts over shifts from 6 months behind to 6 ahead. As recorded, a broad hill of bars with its top at the same month, 0.77. Season and memory taken out, one tall bar at the same month, 0.43, a small one where Jakarta leads by one month, 0.13, and the rest near zero." loading="lazy">
<figcaption>Figure 3: Right of zero, Jakarta leads. Dashed lines: roughly how far chance goes.</figcaption>
</figure>

Now real neighbours. As recorded, Jakarta and West Java fit at almost any
small shift (<a href="#fig-pair" class="quarto-xref">Figure 3</a>). With season and memory out, one tall bar remains, at
the same month (0.43). The bar for Jakarta a month ahead
(0.13) is within reach of chance. Mostly the two move together.

So do the others. With each season taken out, 95% of
all pairs of provinces still rise and fall together to some degree. The typical
correlation in the same month is 0.46.

{{% lectures/deeper %}}
Cross-correlation written out, and how often each way is right
<!--slot-->

For two series \(x\) and <span class="lc-nowrap">\(y\),</span> the cross-correlation at shift \(k\) is the
correlation of \(x_t\) with <span class="lc-nowrap">\(y_{t+k}\).</span> A positive \(k\) means that \(x\) comes
first. Prewhitening fits a memory to <span class="lc-nowrap">\(x\),</span> here two months,

$$x_t = a_0 + a_1 x_{t-1} + a_2 x_{t-2} + u_t$$

and keeps the surprises <span class="lc-nowrap">\(u_t\).</span> It then passes \(y\) through the same filter:

$$w_t = y_t - a_1 y_{t-1} - a_2 y_{t-2}$$

[Rain Before Fever](/lectures/time-series/regression/) did the same with the
weather. If \(y\) has nothing to do with <span class="lc-nowrap">\(x\),</span> the values after filtering stay
roughly within <span class="lc-nowrap">\(\pm 2 / \sqrt{n}\).</span>

One simulated pair could be lucky. Here are 400 more, built the same way.

The recorded series put the best shift on the wrong side of zero in
100% of the runs. With the season out, the shift was
exactly two months in 78%, and with the memory out as
well in 98%.

Prewhitening is a way of looking. Its answer depends on the filter, and a lead
shorter than a month cannot be seen in monthly counts.

{{% lectures/code %}}

``` r
pair_once <- function() {
  a <- as.vector(arima.sim(list(ar = 0.7), n + 2))
  b <- numeric(n + 2)
  noise <- rnorm(n + 2, sd = 0.8)
  for (s in 3:(n + 2)) {
    b[s] <- 0.5 * b[s - 1] + 0.5 * a[s - 2] + noise[s]
  }
  three_ways(a[-(1:2)] + 3 * cos(2 * pi * (1:n - 3) / 12),
             b[-(1:2)] + 3 * cos(2 * pi * (1:n - 1) / 12))
}
set.seed(2)
found <- replicate(400, apply(pair_once(), 1, best))
right <- rowMeans(found == 2)
backwards <- rowMeans(found < 0)
round(rbind(right, backwards), 2)
```

              recorded season memory
    right            0   0.78   0.98
    backwards        1   0.00   0.00

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
n <- 120
a <- as.vector(arima.sim(list(ar = 0.7), n + 2))
b <- numeric(n + 2)
noise <- rnorm(n + 2, sd = 0.8)
for (s in 3:(n + 2)) {
  # the truth: b takes up a, two months later
  b[s] <- 0.5 * b[s - 1] + 0.5 * a[s - 2] + noise[s]
}
first <- a[-(1:2)] + 3 * cos(2 * pi * (1:n - 3) / 12) # March
second <- b[-(1:2)] + 3 * cos(2 * pi * (1:n - 1) / 12) # January
# correlation of x now with y k months later
lags <- -6:6
cross <- function(x, y) {
  sapply(lags, function(k) {
    i <- max(1, 1 - k):min(length(x), length(x) - k)
    cor(x[i], y[i + k], use = "complete.obs")
  })
}
anomaly <- function(x) {
  x - ave(x, m, FUN = function(z) mean(z, na.rm = TRUE))
}
# prewhiten: the memory of x, taken out of both series
whiten <- function(x, y) {
  n <- length(x)
  w <- lm.fit(cbind(1, x[2:(n - 1)], x[1:(n - 2)]),
              x[3:n])$coefficients
  f <- function(z) {
    z[3:n] - w[2] * z[2:(n - 1)] - w[3] * z[1:(n - 2)]
  }
  cross(f(x), f(y))
}
three_ways <- function(x, y) {
  rbind(recorded = cross(x, y),
        season = cross(anomaly(x), anomaly(y)),
        memory = whiten(anomaly(x), anomaly(y)))
}
made <- three_ways(first, second)
colnames(made) <- lags
round(made, 2)
```

                -6   -5    -4    -3    -2   -1     0    1     2     3     4     5
    recorded -0.37 0.02  0.38  0.67  0.79 0.73  0.47 0.14 -0.21 -0.53 -0.67 -0.63
    season    0.08 0.07 -0.02 -0.03  0.04 0.17  0.24 0.46  0.64  0.54  0.49  0.31
    memory    0.12 0.10 -0.08 -0.10 -0.07 0.13 -0.12 0.12  0.46  0.00  0.23  0.07
                 6
    recorded -0.39
    season    0.14
    memory   -0.08

``` r
best <- function(r) lags[which.max(r)]
```

``` r
ways <- c("As recorded", "Season taken out",
          "Season and memory taken out")
bars <- function(r, ways) {
  data.frame(lag = rep(lags, each = length(ways)), r = c(r),
    way = factor(ways, levels = ways))
}
ggplot(bars(made, ways), aes(lag, r)) +
  geom_col(width = 0.7, fill = "#0f7981", colour = NA) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_vline(xintercept = 2, linetype = "dashed",
             linewidth = 0.5) +
  facet_wrap(~way, ncol = 1) +
  scale_x_continuous(breaks = seq(-6, 6, 2)) +
  labs(x = "Months by which the first district leads",
       y = "Correlation")
```

``` r
filled <- function(x) upto(x, 120)
jk <- filled(log(cases[, "Jakarta"] + 1))
wj <- filled(log(cases[, "West Java"] + 1))
real <- three_ways(jk, wj)
colnames(real) <- lags
round(real, 2)
```

                -6    -5   -4    -3   -2   -1    0    1    2    3     4     5     6
    recorded -0.12 -0.02 0.16  0.36 0.58 0.71 0.77 0.66 0.47 0.23 -0.01 -0.20 -0.31
    season    0.25  0.32 0.40  0.49 0.60 0.69 0.72 0.64 0.50 0.35  0.20  0.06 -0.06
    memory   -0.10  0.06 0.08 -0.10 0.12 0.11 0.43 0.13 0.01 0.00  0.01  0.03 -0.09

``` r
line <- 2 / sqrt(118) # roughly, how far chance goes
```

``` r
ggplot(bars(real[c(1, 3), ], ways[c(1, 3)]), aes(lag, r)) +
  geom_col(width = 0.7, fill = "#0f7981", colour = NA) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_hline(yintercept = c(-line, line), linetype = "dashed",
             linewidth = 0.4) +
  facet_wrap(~way, ncol = 1) +
  scale_x_continuous(breaks = seq(-6, 6, 2)) +
  labs(x = "Months by which Jakarta leads", y = "Correlation")
```

``` r
# season out of every province, then all pairs, same month
apart <- apply(log(clean + 1), 2,
  function(x) anomaly(filled(x)))
same_month <- cor(apart)[upper.tri(diag(33))]
round(c(typical = median(same_month),
        positive = mean(same_month > 0)), 2)
```

     typical positive 
        0.46     0.95 

{{% lectures/then %}}
Cross-correlation written out, and how often each way is right
{{% /lectures/then %}}
{{% /lectures/code %}}

## Does the neighbour's past help?

A forecaster would ask it another way. Forecast West Java from its own past.
Then let the forecast also see Jakarta's past. If the misses shrink by more
than luck would shrink them, Jakarta's past carries something. Clive Granger
proposed this idea, and it is called **Granger causality**.[^3]

{{% lectures/walkthrough id="1" %}}
Does Jakarta's past help to forecast West Java?
<!--slot-->

1.  Explain this month's cases in West Java, on the scale of ratios, by the
    calendar month and its own two months before. Square what is left over in
    each of 112 months, and add up.

    9.135

2.  Do it again, with Jakarta's two months before as well.

    8.003

3.  More numbers always fit the past better, so judge the fall. Share it over
    the 2 numbers added, and compare with what is left for each of the 96
    spare months.

    (9.135 − 8.003) / 2 = 0.566

    0.566 / (8.003 / 96) =
    6.79

{{% lectures/result %}}

Each added number removes 6.8 times as much as an average spare
month holds. Useless numbers would give a ratio near 1.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$F = \frac{(R_0 - R_1) / q}{R_1 / \nu}$$

\(R_0\) and \(R_1\) are the two sums, \(q\) the numbers added, \(\nu\) the
spare months: months less all numbers fitted.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
y <- log(cases[, "West Java"] + 1)
x <- log(cases[, "Jakarta"] + 1)
both <- na.omit(data.frame(now = y, month = factor(m),
  own1 = back(y, 1), own2 = back(y, 2),
  nb1 = back(x, 1), nb2 = back(x, 2)))
alone <- lm(now ~ month + own1 + own2, data = both)
helped <- lm(now ~ month + own1 + own2 + nb1 + nb2,
             data = both)
miss <- c(sum(resid(alone)^2), sum(resid(helped)^2))
free <- df.residual(helped)
f_value <- ((miss[1] - miss[2]) / 2) / (miss[2] / free)
round(c(alone = miss[1], helped = miss[2], F = f_value), 3)
```

     alone helped      F 
     9.135  8.003  6.788 

``` r
anova(alone, helped) # the same F, ready made
```

    Analysis of Variance Table

    Model 1: now ~ month + own1 + own2
    Model 2: now ~ month + own1 + own2 + nb1 + nb2
      Res.Df    RSS Df Sum of Sq      F   Pr(>F)   
    1     98 9.1351                                
    2     96 8.0032  2    1.1319 6.7884 0.001748 **
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
p_jk <- pf(f_value, 2, free, lower.tail = FALSE)
```

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

If Jakarta's past held nothing extra, a fall this large would turn up in only
about 2 tries in 1,000 (p = 0.002), taking the
leftovers to be unrelated and equally spread. So Jakarta "Granger-causes" West
Java. With only one month of each past, though, the same test finds nothing
clear.

{{% lectures/deeper %}}
The test checked: lags, halves and leftovers
<!--slot-->

The two lines are **nested**: the first is the second with two coefficients set
to zero. The F test compares such a pair. We check its assumptions and try
other choices.

With one month of each past the p-value is 0.42, with two, three
and four months 0.002, 0.004 and
0.0003. So the answer depends on how much past we let in. The
other way round, West Java's past helping Jakarta, gives
p = 0.13. In 2015 to 2019 alone Jakarta's help gives
p = 0.005, in 2020 to 2024 alone p = 0.37.

The leftovers pass the Ljung-Box test of
[Two Kinds of Memory](/lectures/time-series/arima/) (p =
0.31), which does not prove that they are pure noise. The rows
with a blank month, and the two months after it, are dropped.

{{% lectures/code %}}

``` r
# p-value: does the past of x help to forecast y?
helps <- function(y, x, extra = NULL, p = 2, keep = 1:120) {
  base <- cbind(1, months,
    sapply(1:p, function(k) back(y, k)), extra)
  more <- cbind(base, sapply(1:p, function(k) back(x, k)))
  ok <- intersect(which(complete.cases(more, y)), keep)
  r0 <- sum(.lm.fit(base[ok, ], y[ok])$residuals^2)
  r1 <- sum(.lm.fit(more[ok, ], y[ok])$residuals^2)
  df <- length(ok) - ncol(more)
  pf((r0 - r1) / p / (r1 / df), p, df, lower.tail = FALSE)
}
lengths <- sapply(1:4, function(p) helps(y, x, p = p))
names(lengths) <- paste(1:4, "months")
signif(lengths, 2)
```

    1 months 2 months 3 months 4 months 
     0.42000  0.00170  0.00390  0.00028 

``` r
reverse <- helps(x, y)
halves <- c(helps(y, x, keep = 1:60),
            helps(y, x, keep = 61:120))
signif(c(reverse = reverse, early = halves[1],
         late = halves[2]), 2)
```

    reverse   early    late 
     0.1300  0.0051  0.3700 

``` r
box <- Box.test(resid(helped), 12, "Ljung-Box")
round(box$p.value, 2)
```

    [1] 0.31

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## The name promises too much

The test did not find that dengue travels from Jakarta to West Java. It found
that one past helps to forecast another series, in the data at hand.

One trap is a shared cause. Suppose rain reaches one valley a month before the
next, and mosquitoes follow it. The first valley's cases will help to forecast
the second's, though nothing passes between them.

In a **simulation** of exactly that, the test declared that the first valley
"Granger-causes" the second in 999 of 1,000
runs. Told about the rain, it did so in 55,
close to the 50 that chance allows. Shared causes are real: across Southeast Asia, dengue
rose together in the hot El Niño years of 1997 and 1998.[^4]

The other trap is the number of questions. We picked one pair. With
thirty-three provinces there are 33 × 32 ordered pairs to try.

{{% lectures/keynumber %}}
1,056
<!--slot-->

pairs of provinces in which the past of one might help to forecast the other.

{{% /lectures/keynumber %}}

If no past helped anywhere, about 53 pairs would still
pass at the usual line of p below 0.05. We find 242.
The strongest is odd: Lampung "causes" West Kalimantan, far away. Were
there no link, a result this strong would come up about
1.5 times in 100 million.

Look before you publish. Lampung reports 0 cases in
December 2016, between 127 the month before and
487 the month after. West Kalimantan reports none from October to
December. These are almost surely
reports that never arrived. We set aside every zero in a province that usually
reports 50 cases or more a month, 27 in all, and the star pair
falls to p = 0.07. From here on such zeros count as blanks.

<figure id="fig-many">
<img src="figures/fig-many-1.svg" alt="A histogram of p-values from 0 to 1 in twenty bars. The first bar, p below 0.05, is by far the tallest with 265 pairs. The dashed line at about 53 marks what chance alone would give. The bars fall steadily and are below the line at the right." loading="lazy">
<figcaption>Figure 4: The p-values of all pairs. With no past of any use, the bars would be near the dashed line.</figcaption>
</figure>

Still 265 pairs pass (<a href="#fig-many" class="quarto-xref">Figure 4</a>), far more than chance.
If each test also sees the warmth and El Niño of earlier months,
195 pass. If it sees the recent past of the rest of the
country, 143. Much of it was movement that many provinces
share. The rest these data cannot explain.

Does Jakarta's help last on new months?

On the weighted interval score of
[Seventy Per Cent Sure](/lectures/time-series/scoring/), where lower is better,
West Java's forecast, refitted each month on earlier data only, scored 480 without Jakarta and
477 with it, one month ahead. Three months ahead it did
worse with it, 731 against 695.

{{% lectures/takeaway %}}

Granger causality means that one past helped to forecast another series. It does
not mean that one causes the other, or that it will help next year.

{{% /lectures/takeaway %}}

Causes are for [What If We Did?](/lectures/causal-inference/question/) and
[Reading the Arrows](/lectures/causal-inference/diagrams/).

{{% lectures/code %}}

``` r
set.seed(3)
runs <- replicate(1000, {
  rain <- rnorm(122)
  p <- rain[2:121] + rnorm(120) # rain of a month before
  q <- rain[1:120] + rnorm(120) # rain of two months before
  c(without = helps(q, p),
    known = helps(q, p, extra = rain[1:120]))
})
alarm <- rowMeans(runs < 0.05)
round(alarm, 2)
```

    without   known 
       1.00    0.06 

``` r
pairs <- expand.grid(from = prov, to = prov,
                     stringsAsFactors = FALSE)
pairs <- pairs[pairs$from != pairs$to, ]
try_all <- function(z, extra = function(a, b) NULL) {
  mapply(function(a, b) {
    helps(z[, b], z[, a], extra = extra(a, b))
  }, pairs$from, pairs$to)
}
recorded <- try_all(log(cases + 1))
c(tried = nrow(pairs), by_chance = 0.05 * nrow(pairs),
  below_0.05 = sum(recorded < 0.05))
```

         tried  by_chance below_0.05 
        1056.0       52.8      242.0 

``` r
top <- pairs[which.min(recorded), ]
top
```

           from              to
    906 Lampung West Kalimantan

``` r
signif(min(recorded), 2)
```

    [1] 1.5e-08

``` r
y_from <- cases[, top$from]
y_to <- cases[, top$to]
rbind(from = y_from[22:26], to = y_to[22:26]) # late 2016
```

         [,1] [,2] [,3] [,4] [,5]
    from   69  127    0  487  432
    to      0    0    0  151  106

``` r
blanked <- try_all(log(clean + 1))
top_again <- blanked[which.min(recorded)]
round(c(blanked_months = length(lost), p_again = top_again), 3)
```

     blanked_months p_again.Lampung 
             27.000           0.069 

``` r
sum(blanked < 0.05)
```

    [1] 265

``` r
people <- tapply(dengue$population, dengue$province, mean)
climate <- read.csv("../../data/climate.csv")
w <- as.vector(people[climate$province])
national <- function(v) {
  when <- list(climate$month, climate$year)
  as.vector(tapply(v * w, when, sum) / tapply(w, when, sum))
}
# warmth 3 months before and El Nino 4 months before
weather <- cbind(national(climate$temperature)[13:132 - 3],
                 national(climate$nino)[13:132 - 4])
rest <- function(a, b) {
  total <- log(rowSums(cases[, !prov %in% c(a, b)]) + 1)
  cbind(back(total, 1), back(total, 2))
}
told <- try_all(log(clean + 1), function(a, b) weather)
told_more <- try_all(log(clean + 1), rest)
left <- c(as_before = sum(blanked < 0.05),
  weather = sum(told < 0.05), country = sum(told_more < 0.05))
left
```

    as_before   weather   country 
          265       195       143 

``` r
ggplot(data.frame(p = blanked), aes(p)) +
  geom_histogram(binwidth = 0.05, boundary = 0,
                 colour = "white") +
  geom_hline(yintercept = nrow(pairs) / 20,
             linetype = "dashed", linewidth = 0.7) +
  labs(x = "p-value", y = "Pairs")
```

``` r
score_two <- function(h, with_nb) {
  zy <- log(cases[, "West Java"] + 1)
  zx <- log(cases[, "Jakarta"] + 1)
  q <- t(sapply((61 - h):(120 - h), function(o) {
    f <- direct(zy, upto(zy, o), o, h,
                extra = if (with_nb) {
                  cbind(upto(zx, o), back(upto(zx, o), 1))
                })
    spread(f, o)
  }))
  obs <- cases[61:120, "West Java"]
  mean(wis(q, obs), na.rm = TRUE)
}
# weighted interval score, as in "Seventy Per Cent Sure"
wis <- function(q, obs) {
  loss <- sapply(seq_along(probs), function(j) {
    pmax(probs[j] * (obs - q[, j]),
         (1 - probs[j]) * (q[, j] - obs))
  })
  2 * rowMeans(loss)
}
ahead2 <- rbind(c(score_two(1, FALSE), score_two(1, TRUE)),
                c(score_two(3, FALSE), score_two(3, TRUE)))
round(ahead2)
```

         [,1] [,2]
    [1,]  480  477
    [2,]  695  731

{{% /lectures/code %}}

## Let every province listen

Perhaps one neighbour was too few, and thirty-three series know more together
than one does alone. When every series is explained by the past of all, the set of equations is a **vector autoregression**.

We add to each forecast the latest month of others: their average, as one
number; each other province of its island group; or all thirty-two. Each is
scored on months it had not seen, 2020 to 2024.

{{% lectures/table id="tbl-var" %}}

<div class="table-scroll">

| Each province's forecast sees    | 1 month | 3 months |
|:---------------------------------|--------:|---------:|
| Its own past only                |   1,997 |    3,470 |
| and the average of the others    |   1,959 |    3,501 |
| and each province of its islands |   2,074 |    3,929 |
| and all 32 others                |   6,347 |  297,532 |

</div>

<!--slot-->
Table 1: Scores added over the 33 provinces, by months ahead. Lower is better.
{{% /lectures/table %}}

The more elaborate way does not win (<a href="#tbl-var" class="quarto-xref">Table 1</a>). Borrowing the average helps a
little one month ahead, 2%, which is
within luck. Three months ahead it helps nothing.

The larger models are worse. With all thirty-two, an equation has dozens of
numbers to set, at first from hardly more months. It learns their accidents by
heart, and three months ahead goes wildly wrong. Borrowing with more care,
small places leaning on neighbours, is the matter of
[Neighbours Know Something](/lectures/bayesian-statistics/maps/).

{{% lectures/deeper %}}
The vector autoregression written out
<!--slot-->

Let \(z_{i,t}\) be the logarithm of one plus the cases of province \(i\) in
month <span class="lc-nowrap">\(t\).</span> The forecaster on its own is

$$z_{i,t+h} = c_{i,m} + a_i z_{i,t} + b_i z_{i,t-1} + e_{i,t}$$

with one level \(c_{i,m}\) for each calendar month, a separate fit for each
horizon <span class="lc-nowrap">\(h\).</span> The vector autoregression adds the others:

$$\text{the same} + \sum_{j \ne i} d_{ij} \, z_{j,t}$$

Each equation is an ordinary `lm` fit, and the set is a vector autoregression
with two months of a province's own past and one of the others'. With all
provinces that is 46 numbers an equation and more than a thousand \(d_{ij}\) in
all.

One month ahead, the gain from the average, added over provinces in a month, is
38 cases, with plausible values from −66 to
140 (a rough 95% interval from blocks of 12 months). At the
first starting point the largest model has
53 months for its numbers.

The ranges here are the past misses laid around each forecast. A large model
misses little in the months it was fitted to, so its ranges are too narrow, and
the score punishes that. The conclusion does not rest on the ranges: the plain
distance of the middle forecast from the truth, added over provinces, is
3,244, 3,194, 3,330 and
8,107 for the four rows of the table.

Three months ahead, 4 of the large fits had fewer months than
numbers, and some numbers could not be set at all. The software sets them
aside without stopping.

Is the plain forecaster any good? "The same as last month" scores
2,179 one month ahead, against 1,997, and is beaten
in 25 of 33 provinces. More lags, other sums of
neighbours or a penalty on the large model might do better. Choosing among them
by these five years would be choosing on the test.

{{% lectures/code %}}

``` r
med <- function(r) {
  sapply(1:33, function(i) {
    mean(abs(r$mid[i, ] - cases[61:120, i])[
      !is.na(clean[61:120, i])])
  })
}
own_mid <- list(mid = own_q(one_ahead)[, "50%", ])
misses <- c(own = sum(med(own_mid)),
  sapply(race1, function(r) sum(med(r))))
round(misses)
```

         own  average  islands everyone 
        3244     3194     3330     8107 

``` r
short <- race3$everyone$short
short
```

    [1] 4

``` r
# "the same as last month", with its own past changes
naive <- sapply(1:33, function(i) {
  q <- t(sapply(60:119, function(o) {
    z <- upto(logs[, prov[i]], o)[1:o]
    pmax(exp(z[o] + quantile(diff(z), probs)) - 1, 0)
  }))
  x <- wis(q, cases[61:120, i])
  mean(x[!is.na(clean[61:120, i])])
})
c(naive = sum(naive), own_better = sum(own1 < naive))
```

         naive own_better 
      2179.436     25.000 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
own_q <- function(fits) sapply(fits, function(f) f$q[prov, ],
                               simplify = "array")
# score of each province, months with a count, 2020 to 2024
by_province <- function(q) { # q: province x quantile x month
  sapply(1:33, function(i) {
    x <- wis(t(q[i, , ]), cases[61:120, i])
    mean(x[!is.na(clean[61:120, i])])
  })
}
others <- list(
  average = function(known, p) {
    rowMeans(known[, setdiff(prov, p)])
  },
  islands = function(known, p) {
    known[, setdiff(prov[island == island[prov == p]], p)]
  },
  everyone = function(known, p) known[, setdiff(prov, p)])
listen <- function(fits, h, who) {
  short <- 0
  q <- sapply(fits, function(one) {
    t(sapply(prov, function(p) {
      f <- direct(logs[, p], one$known[, p], one$o, h,
                  extra = others[[who]](one$known, p))
      if (f$rows < f$numbers) short <<- short + 1
      spread(f, one$o)
    }))
  }, simplify = "array")
  list(score = by_province(q), short = short,
       mid = q[, "50%", ])
}
sizes <- names(others)
race1 <- lapply(setNames(sizes, sizes),
  function(who) listen(one_ahead, 1, who))
race3 <- lapply(setNames(sizes, sizes),
  function(who) listen(three_ahead, 3, who))
scores <- cbind(
  h1 = c(own = sum(by_province(own_q(one_ahead))),
         sapply(race1, function(r) sum(r$score))),
  h3 = c(sum(by_province(own_q(three_ahead))),
         sapply(race3, function(r) sum(r$score))))
round(scores)
```

               h1     h3
    own      1997   3470
    average  1959   3501
    islands  2074   3929
    everyone 6347 297532

``` r
own1 <- by_province(own_q(one_ahead))
better <- sapply(race1, function(r) sum(r$score < own1))
better
```

     average  islands everyone 
          17        6        0 

``` r
# months hang together: draw blocks of 12 months, many times
months_scored <- which(!is.na(rowSums(cases))[61:120])
by_month <- function(q) {
  rowSums(sapply(1:33, function(i) {
    x <- wis(t(q[i, , ]), cases[61:120, i])
    ifelse(is.na(clean[61:120, i]), 0, x)
  }))[months_scored]
}
set.seed(1)
size <- length(months_scored)
blocks <- replicate(5000, {
  start <- sample(size - 11, 5, replace = TRUE)
  (rep(start, each = 12) + 0:11)[1:size]
})
range95 <- function(d) {
  quantile(apply(blocks, 2, function(i) mean(d[i])),
           c(0.025, 0.975))
}
avg_q <- sapply(one_ahead, function(one) {
  t(sapply(prov, function(p) {
    spread(direct(logs[, p], one$known[, p], one$o, 1,
      extra = others$average(one$known, p)), one$o)
  }))
}, simplify = "array")
gain <- by_month(own_q(one_ahead)) - by_month(avg_q)
gain_range <- range95(gain)
round(c(gain = mean(gain), gain_range))
```

     gain  2.5% 97.5% 
       38   -66   140 

{{% lectures/then %}}
The vector autoregression written out
{{% /lectures/then %}}
{{% /lectures/code %}}

## Forecasts that add up

Counts of the country, six groups of islands and thirty-three provinces add up
exactly. Forty forecasts made one by one do not.

<figure id="fig-gap">
<img src="figures/fig-gap-1.svg" alt="Bars for each month from 2020 to 2024, above and below zero. They go from −19% to 28%, most within 15 per cent of zero." loading="lazy">
<figcaption>Figure 5: Sum of the provinces’ forecasts against the country’s, one month ahead.</figcaption>
</figure>

The typical gap one month ahead is 7%, and it has been
as wide as 28% (<a href="#fig-gap" class="quarto-xref">Figure 5</a>). Part of it is arithmetic: each
forecast is the middle of a lopsided range, and the middles of parts need not
add to the middle of the whole.

There are three ways out. **Bottom up** adds the provinces. **Top down**
keeps the country and cuts it by each province's share of past cases.
**Reconciliation** lets every forecast give way, the less reliable ones more.

{{% lectures/walkthrough id="2" %}}
How do three forecasts come to agree?
<!--slot-->

Imagine a country of two provinces, Jakarta and West Java. For December 2024
the forecasts are 276 cases, 2,166 cases, and
2,488 for the two together.

1.  Find the gap.

    2,488 − (276 + 2,166) = 46

2.  The three have typically missed by 241, 813 and
    895 cases. Square these, and take each square as a share of
    the three.

    4%, 43% and 53%

3.  Each takes its share of the gap: the provinces move up, the total down.

    276 + 2 = 278

    2,166 + 20 = 2,186

    2,488 − 24 = 2,464

{{% lectures/result %}}

Now 278 + 2,186 = 2,464, the same as the total.
Jakarta, with the smallest misses, hardly moved.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$r_i = \hat y_i \pm g \times \frac{v_i}{v_1 + v_2 + v_3}$$

\(\hat y_i\) is a forecast, \(r_i\) the reconciled one, \(g\) the gap and \(v_i\)
the typical squared miss.
Parts take the plus sign, the total the minus.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
pair_names <- c("Jakarta", "West Java")
duo <- log(rowSums(cases[, pair_names]) + 1)
three_series <- cbind(logs[, pair_names], duo)
fc <- sapply(1:3, function(i) {
  y <- three_series[, i]
  f <- direct(y, upto(y, 119), 119, 1)
  fitted <- exp(y - f$left) - 1
  c(mid = unname(spread(f, 119)["50%"]),
    miss = sqrt(mean((exp(y) - 1 - fitted)^2, na.rm = TRUE)))
})
colnames(fc) <- c("Jakarta", "West Java", "Together")
round(fc)
```

         Jakarta West Java Together
    mid      276      2166     2488
    miss     241       813      895

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Bottom up would have sent 2,442, and top down given Jakarta
22% of 2,488. December brought
382 and 2,792 cases: all three forecasts were
too low. Making numbers agree does not make them right.

Forty series need a matrix.

{{% lectures/table id="tbl-rec" %}}

<div class="table-scroll">

| Method                     | Country | Islands | Provinces |
|:---------------------------|--------:|--------:|----------:|
| Each on its own            |   1,131 |   1,463 |     1,997 |
| Bottom up                  |   1,385 |   1,618 |     1,997 |
| Top down                   |   1,131 |   2,630 |     4,008 |
| Reconciled, equal weights  |   1,148 |   1,421 |     1,915 |
| Reconciled, by past misses |   1,290 |   1,527 |     1,927 |

</div>

<!--slot-->
Table 2: One month ahead, 2020 to 2024. Scores in cases, added within a level. Lower is better.
{{% /lectures/table %}}

Only the first row of <a href="#tbl-rec" class="quarto-xref">Table 2</a> does not add up. Bottom up makes the country
22% worse: its middle forecast missed by
2,227 cases on average, against 1,828. Top down
multiplies the provinces' score by 2.0, since
a fixed share cannot follow a province's own season.

Reconciliation is mixed. With equal weights the provinces gain
4% and the country loses
2%. Weighted by past misses, the gain is
3% and the loss
14%. Three months ahead the gain for
the provinces all but vanishes. The method is that of Wickramasuriya and
colleagues;[^5] its promise of smaller errors rests on conditions that these
forecasts need not meet.

{{% lectures/deeper %}}
Reconciliation with a matrix, and ranges that add up
<!--slot-->

Stack the forty counts in a vector \(y\) and the thirty-three provinces in
<span class="lc-nowrap">\(b\).</span> Then <span class="lc-nowrap">\(y = S b\),</span> where \(S\) has a row of ones for the country, a row
for each island group and the unit matrix for the provinces. Reconciliation
finds provinces from all forty forecasts <span class="lc-nowrap">\(\hat y\),</span> then adds up:

$$r = S G \hat y$$

$$G = (S^\top W^{-1} S)^{-1} S^\top W^{-1}$$

\(W\) says how wrong the forecasts usually are. The identity matrix gives equal
weights (ordinary least squares). The diagonal of squared past misses gives the
second kind. The full table of how misses go together, pulled part of the way
towards its diagonal to make it steady, gives the method called MinT with
shrinkage.

The matrix gives 277, 2,186, 2,464 for the two provinces
and their total, the walkthrough's numbers before rounding.

**Ranges that add up.** Adding the ends of thirty-three ranges gives no range
for the sum. Instead we take whole past months: the misses of all forty series
in one month, laid around today's forecasts. That gives a set of possible
futures, and each future is reconciled.[^6] Quantiles are read off at the end.
The country's own 70% range held in 54% of months, and the
reconciled one in 58%, short of the promise. Both are laid
from misses in the months used to fit, which makes them too narrow.

A reconciled count can fall below zero; here that happens in
1.0% of the possible futures, and we set those to zero,
which breaks the sum by a case or so.

{{% lectures/table %}}
<div class="table-scroll">

| Method          | Country | Islands | All 33 |
|:----------------|--------:|--------:|-------:|
| Each on its own |   2,323 |   3,011 |  3,470 |
| Bottom up       |   2,505 |   3,009 |  3,470 |
| Top down        |   2,323 |   3,163 |  4,115 |
| Equal weights   |   2,349 |   2,921 |  3,477 |
| By past misses  |   2,489 |   2,977 |  3,457 |
| Shrunk          |   2,513 |   2,998 |  3,481 |

</div>
<!--slot-->
Three months ahead.
{{% /lectures/table %}}

**Luck.** Drawing months in blocks of a year, as above, one month ahead with
equal weights the provinces' gain runs from
47 to 164 cases and the
country's loss from 9 to 38
(rough 95% intervals). Both are small beside the scores, and these months are
few.

**The middles.** The sum of the provinces' middle forecasts fell short of the
country's own by 3% in a typical month one month ahead, and
by 10% three months ahead.

One month ahead, shrinkage gives 1,286 for the country,
1,515 for the islands and 1,936 for the
provinces. Pick the weights before looking at the scores.

{{% lectures/code %}}

``` r
dim(S)
```

    [1] 40 33

``` r
W <- diag(c(fc["miss", 1:2], fc["miss", 3])^2)
S2 <- rbind(c(1, 0), c(0, 1), c(1, 1))
G <- solve(t(S2) %*% solve(W, S2), t(S2) %*% solve(W))
exact <- as.vector(S2 %*% G %*% fc["mid", ])
round(exact)
```

    [1]  277 2186 2464

``` r
negative <- mean(sapply(rec1, function(r) r$negative))
round(c(shrunk_1 = L1[["shrunk", 1]],
        shrunk_3 = L3[["shrunk", 3]],
        negative = 100 * negative), 1)
```

    shrunk_1 shrunk_3 negative 
      1286.3   3481.3      1.0 

``` r
inside <- function(rec, way, i) {
  q <- t(sapply(rec, function(r) r$q[[way]][, i]))
  mean(forty[61:120, i] >= q[, "15%"] &
       forty[61:120, i] <= q[, "85%"], na.rm = TRUE)
}
held <- c(own = inside(rec1, "own", 1),
          misses = inside(rec1, "misses", 1))
round(held, 2)
```

       own misses 
      0.54   0.58 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
gap_of <- function(fits) {
  sapply(fits, function(f) {
    sum(f$q[prov, "50%"]) / f$q["Indonesia", "50%"] - 1
  })
}
gap1 <- gap_of(one_ahead)
gap3 <- gap_of(three_ahead)
round(c(typical = median(abs(gap1)), low = min(gap1),
        high = max(gap1), middle = median(gap1)), 3)
```

    typical     low    high  middle 
      0.068  -0.193   0.283  -0.030 

``` r
round(c(typical = median(abs(gap3)), middle = median(gap3)), 3)
```

    typical  middle 
      0.131  -0.105 

``` r
when <- seq(as.Date("2020-01-01"), by = "month",
            length.out = 60)
ggplot(data.frame(when, gap = 100 * gap1), aes(when, gap)) +
  geom_col(width = 25, fill = "#0f7981", colour = NA) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  labs(x = NULL, y = "Gap (%)")
```

{{% lectures/then %}}
How do three forecasts come to agree?
{{% /lectures/then %}}

``` r
# samples: whole past months of misses, laid around the
# forecasts, so that provinces keep their good and bad months
gmat <- function(W) {
  solve(t(S) %*% solve(W, S), t(S) %*% solve(W))
}
shrink <- function(E) { # covariance, pulled to its diagonal
  E <- scale(E, scale = FALSE)
  n <- nrow(E)
  V <- crossprod(E) / n
  X <- sweep(E, 2, sqrt(diag(V)), "/")
  R <- crossprod(X) / n
  U <- (crossprod(X^2) - n * R^2) * n / (n - 1)^3
  diag(U) <- 0
  R2 <- R^2
  diag(R2) <- 0
  lambda <- max(0, min(1, sum(U) / sum(R2)))
  diag_V <- diag(diag(V))
  (1 - lambda) * V + lambda * diag_V
}
ways_40 <- c("own", "up", "down", "equal", "misses", "shrunk")
reconcile <- function(fits) {
  lapply(fits, function(f) {
    o <- f$o
    rows <- full[full <= o]
    rows <- rows[complete.cases(f$left[rows, ])]
    E <- f$left[rows, ]
    samples <- pmax(exp(sweep(E, 2, f$mid, "+")) - 1, 0)
    fitted <- exp(logs[rows, ] - E) - 1
    errors <- (exp(logs[rows, ]) - 1) - fitted # in cases
    bottom <- samples[, 8:40]
    past <- which(!is.na(forty[1:o, 1]))
    shares <- colSums(forty[past, prov], na.rm = TRUE)
    shares <- shares / sum(shares)
    through <- function(W) samples %*% t(S %*% gmat(W))
    all_ways <- list(own = samples, up = bottom %*% t(S),
      down = outer(samples[, 1], as.vector(S %*% shares)),
      equal = through(diag(40)),
      misses = through(diag(colMeans(errors^2))),
      shrunk = through(shrink(errors)))
    negative <- mean(all_ways$misses < 0)
    list(q = lapply(all_ways, function(x) {
      apply(pmax(x, 0), 2, quantile, probs)
    }), negative = negative)
  })
}
rec1 <- reconcile(one_ahead)
rec3 <- reconcile(three_ahead)
# mean score of each series; then add by level
level_scores <- function(rec) {
  t(sapply(ways_40, function(way) {
    s <- sapply(1:40, function(i) {
      q <- t(sapply(rec, function(r) r$q[[way]][, i]))
      x <- wis(q, forty[61:120, i])
      mean(x[!is.na((if (i > 7) clean[61:120, i - 7]
                     else forty[61:120, i]))])
    })
    c(country = s[1], islands = sum(s[2:7]),
      provinces = sum(s[8:40]))
  }))
}
L1 <- level_scores(rec1)
L3 <- level_scores(rec3)
round(L1)
```

           country islands provinces
    own       1131    1463      1997
    up        1385    1618      1997
    down      1131    2630      4008
    equal     1148    1421      1915
    misses    1290    1527      1927
    shrunk    1286    1515      1936

``` r
round(L3)
```

           country islands provinces
    own       2323    3011      3470
    up        2505    3009      3470
    down      2323    3163      4115
    equal     2349    2921      3477
    misses    2489    2977      3457
    shrunk    2513    2998      3481

``` r
# the country: distance of the middle forecast from the truth
far <- sapply(c(own = "own", up = "up"), function(way) {
  mid <- sapply(rec1, function(r) r$q[[way]]["50%", 1])
  mean(abs(forty[61:120, 1] - mid), na.rm = TRUE)
})
round(far)
```

     own   up 
    1828 2227 

``` r
# equal weights against "on its own", month by month
change <- function(i) {
  get <- function(way) {
    q <- t(sapply(rec1, function(r) r$q[[way]][, i]))
    x <- wis(q, forty[61:120, i])
    x[is.na(if (i > 7) clean[61:120, i - 7] else
            forty[61:120, i])] <- 0
    x
  }
  (get("equal") - get("own"))[months_scored]
}
country_range <- range95(change(1))
provinces_range <- range95(rowSums(sapply(8:40, change)))
round(rbind(country = country_range,
            provinces = provinces_range))
```

              2.5% 97.5%
    country      9    38
    provinces -164   -47

{{% lectures/then %}}
Reconciliation with a matrix, and ranges that add up
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the officer can send

Provinces move together, and Jakarta and West Java within the month. A past
that seems to help another often reflects shared movement, luck or lost
reports. On new months, borrowing gave next to nothing.

For the totals, send one set that adds up, reconciled by a rule chosen
beforehand, and say that it was made to agree. It is not much sharper. It does
stop two departments planning for two countries.

"The hospital wants next year's number by four o'clock," says the officer. "One
page." We have more tools than one page can hold. Which go on it? That is [The Forecast on One Page](/lectures/time-series/practice/).

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0). Weather: NASA
    Langley Research Center, POWER project, <https://power.larc.nasa.gov/>, and
    the Oceanic Niño Index of the NOAA Climate Prediction Center.

[^2]: Cummings, D. A. T., Irizarry, R. A., Huang, N. E., Endy, T. P.,
    Nisalak, A., Ungchusak, K., & Burke, D. S. (2004). Travelling waves in the
    occurrence of dengue haemorrhagic fever in Thailand. *Nature*, 427, 344-347.
    <https://doi.org/10.1038/nature02225>

[^3]: Granger, C. W. J. (1969). Investigating causal relations by
    econometric models and cross-spectral methods. *Econometrica*, 37(3), 424.
    <https://doi.org/10.2307/1912791>. The paper itself warns that causes left
    out, or records taken too seldom, can mislead.

[^4]: van Panhuis, W. G., Choisy, M., Xiong, X., et al. (2015).
    Region-wide synchrony and traveling waves of dengue across eight countries
    in Southeast Asia. *Proceedings of the National Academy of Sciences*,
    112(42), 13069-13074. <https://doi.org/10.1073/pnas.1501375112>

[^5]: Wickramasuriya, S. L., Athanasopoulos, G., & Hyndman, R. J. (2019).
    Optimal forecast reconciliation for hierarchical and grouped time series
    through trace minimization. *Journal of the American Statistical
    Association*, 114(526), 804-819.
    <https://doi.org/10.1080/01621459.2018.1448825>

[^6]: Hyndman, R. J., & Athanasopoulos, G. (2021). *Forecasting: Principles
    and Practice* (3rd ed.). OTexts. Chapter 11 treats bottom up, top down,
    reconciliation and simulated futures:
    <https://otexts.com/fpp3/hierarchical.html>.
