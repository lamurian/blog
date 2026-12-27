---
title: Three Things in One Line
description: >-
  Are deaths going up, or is it only winter? A moving average, STL, and singular
  spectrum analysis, which slides a window along a series and lets the series
  show its own trend and season.
date: 2021-04-10T00:00:00.000Z
weight: 20
math: true
tags:
  - time-series
  - decomposition
  - singular-spectrum-analysis
  - r
params:
  kind: lecture
---


The weekly deaths of the United States are on your screen, the second series
of [Shuffle the Months](/lectures/time-series/order/). The week ending 9
September 2017 had 50,983 deaths, the week ending 13
January 2018 67,501. "Are deaths going up," the doctor asks,
"or is it only winter?"

These are real, final counts of deaths from all causes, 2014 to 2019.[^1]
Each week stands for tens of thousands of people.

One weekly count holds at least three things. The **trend** is the slow drift
underneath. The **season** is the rise and fall that returns with the calendar.
The **rest** is what neither explains. Pulling them apart is called
**decomposition**.

{{% lectures/code %}}

``` r
weekly <- read.csv("../../data/weekly-deaths.csv")
weekly <- subset(weekly, year <= 2019)
weekly$ending <- as.Date(weekly$ending)
deaths <- weekly$all
n_weeks <- length(deaths)
table(weekly$year) # 2014 has 53 weeks
```

    2014 2015 2016 2017 2018 2019 
      53   52   52   52   52   52 

``` r
september <- which(weekly$ending == as.Date("2017-09-09"))
january <- which(weekly$ending == as.Date("2018-01-13"))
weekly[c(september, january), c("ending", "all")]
```

            ending   all
    193 2017-09-09 50983
    211 2018-01-13 67501

``` r
# that January week against the same week of the other years
with(subset(weekly, week == week[january]),
     setNames(influenza, year))
```

    2014 2015 2016 2017 2018 2019 
    1910 2368 1260 1599 2886 1316 

{{% /lectures/code %}}

## A ruler gives any answer you like

The quickest test is a ruler. Lay a straight line through a full year of weeks
and see whether it rises. A full year sounds safe, since it holds every season
once. We do it three times, changing only the month we start in.

<figure id="fig-ruler">
<img src="figures/fig-ruler-1.svg" alt="Weekly deaths from 2014 to 2019, high every winter and low every summer. Three straight lines each cover one year. The one starting in April 2016 rises steeply, about 9,000 a year. Those starting in January and October 2016 fall." loading="lazy">
<figcaption>Figure 1: Three straight lines, each fitted to one year of weekly deaths. The starting month decides the direction.</figcaption>
</figure>

In <a href="#fig-ruler" class="quarto-xref">Figure 1</a> the line started in April 2016 climbs by
9,000 deaths a week in a year. Started in January it
falls by 2,900, in October by
5,200. The season has to be taken out first.

{{% lectures/code %}}

``` r
ruler <- function(start) {
  i <- which(weekly$ending >= as.Date(start))[1] + 0:51
  line <- lm(deaths[i] ~ i)
  list(data = data.frame(ending = weekly$ending[i],
                         fit = fitted(line)),
       a_year = unname(coef(line)[2]) * 52)
}
starts <- c(January = "2016-01-01", April = "2016-04-01",
            October = "2016-10-01")
rulers <- lapply(starts, ruler)
round(sapply(rulers, function(r) r$a_year))
```

    January   April October 
      -2910    9011   -5185 

``` r
library(ggplot2)
lines3 <- do.call(rbind, lapply(names(rulers), function(m) {
  data.frame(rulers[[m]]$data, start = paste("From", m))
}))
ggplot(weekly, aes(ending, deaths / 1000)) +
  geom_line(colour = "#9aa0a6", linewidth = 0.6) +
  geom_line(data = lines3,
            aes(y = fit / 1000, colour = start, linetype = start),
            linewidth = 1.2) +
  scale_colour_manual(NULL,
    values = c("#8a4b00", "#0f7981", "#161c26")) +
  scale_linetype_manual(NULL,
    values = c("solid", "longdash", "11")) +
  labs(x = NULL, y = "Deaths a week (thousands)")
```

{{% /lectures/code %}}

## Average the year away

Seen from far off, a bumpy road loses its bumps and keeps its slope. We can
blur a series by replacing each week with the average of itself and its
neighbours. This is a **moving average**.

{{% lectures/walkthrough id="1" %}}
How does a moving average work?
<!--slot-->

1.  Take the six weeks from the one ending 30 December 2017, in thousands of
    deaths, rounded.

    61, 66, 68, 65, 63, 61

2.  Average the first three. The result belongs to the middle one, week 2.

    (61 + 66 + 68) / 3 = 65.0

3.  Move on one week, and again, to the end.

    weeks 3, 4 and 5: 66.3, 65.3, 63.0

{{% lectures/result %}}

The jagged 61, 66, 68, 65, 63, 61 become a gentler
65.0, 66.3, 65.3, 63.0. The first and last week get no
value, since they lack a neighbour.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
in_peak <- weekly$ending >= as.Date("2017-12-30") &
  weekly$ending <= as.Date("2018-02-03")
six <- round(deaths[in_peak] / 1000)
six
```

    [1] 61 66 68 65 63 61

``` r
three <- stats::filter(six, rep(1 / 3, 3), sides = 2)
round(as.vector(three), 1)
```

    [1]   NA 65.0 66.3 65.3 63.0   NA

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Three weeks only smooth the jitter. Make the average 53 weeks wide, half a year
on each side, and it always holds about one of every week of the year. Winter
and summer cancel.

<figure id="fig-average">
<img src="figures/fig-average-1.svg" alt="Weekly deaths in grey with their 53-week moving average as a nearly smooth line, rising from about 50,500 in mid-2014 to about 54,800 in mid-2019. The line is missing for the first and last half year." loading="lazy">
<figcaption>Figure 2: The 53-week moving average climbs steadily. It stops half a year short of each end.</figcaption>
</figure>

The line in <a href="#fig-average" class="quarto-xref">Figure 2</a> rises from 50,480 to
54,754. The price is that the first and last 26 weeks
have no value, and the newest weeks are the ones people ask about. Nor does it
give a season.

For that, average all the first weeks of the year, all the second weeks, and so
on. A refined version is **STL**, which
[Same as Last Year?](/lectures/statistics/time/) uses on dengue. It draws small
local lines in place of plain averages and can let the season change slowly. But
it must be told how long a season is, here 52 weeks, although a year holds a
little more.[^2]

{{% lectures/deeper %}}
Moving averages, STL, and a year of 52.18 weeks
<!--slot-->

A centred moving average of odd width \(2h + 1\) is

$$T_t = \frac{1}{2h+1} \sum_{j=-h}^{h} y_{t+j}$$

For an even period, such as 12 months, average two neighbouring 12-month
averages. The two end months then get half weight, and each calendar month
counts once.

**Adding** says <span class="lc-nowrap">\(y_t = T_t + S_t + R_t\).</span> **Multiplying** says
<span class="lc-nowrap">\(y_t = T_t S_t R_t\),</span> which is adding after taking logarithms. Use it when the
swing grows with the level. Here the yearly average moved by only
8%, and the two give nearly the same trend.

STL repeats two steps. It smooths each week-of-year pile across the years with
a local regression (**loess**), then smooths what remains along time.
`s.window` says how fast the season may change (`"periodic"`: not at all), and
`robust = TRUE` turns down the voice of odd weeks. Settings are choices, so we
try four.

The rise of the trend from 2014 to 2019 runs from 4,489
to 4,758 across these settings. Adding gives
4,489 and multiplying
4,472.

A year holds \(365.25 / 7 = 52.18\) weeks. STL counts in whole steps, so with a
period of 52 the calendar slips by about a week over our six years. 2014 has 53
weekly reports. Every step is still seven days, so the series itself is regular.

{{% lectures/code %}}

``` r
rise <- function(trend) {
  mean(trend[weekly$year == 2019]) -
    mean(trend[weekly$year == 2014])
}
settings <- expand.grid(season = c("periodic", "13"),
                        robust = c(FALSE, TRUE))
settings$rise <- mapply(function(s, r) {
  if (s != "periodic") s <- as.numeric(s)
  rise(stl(ts(deaths, frequency = 52), s.window = s,
           robust = r)$time.series[, "trend"])
}, as.character(settings$season), settings$robust)
settings
```

        season robust     rise
    1 periodic  FALSE 4489.293
    2       13  FALSE 4534.322
    3 periodic   TRUE 4757.621
    4       13   TRUE 4711.496

``` r
log_fit <- stl(ts(log(deaths), frequency = 52),
               s.window = "periodic")$time.series
round(c(added = rise(stl_trend),
        multiplied = rise(exp(log_fit[, "trend"]))))
```

         added multiplied 
          4489       4472 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

STL was told how long the season is. Could a series show that by itself?

{{% lectures/code %}}

``` r
year_wide <- as.vector(
  stats::filter(deaths, rep(1 / 53, 53), sides = 2))
have <- which(!is.na(year_wide))
round(year_wide[range(have)])
```

    [1] 50480 54754

``` r
weekly$ending[range(have)]
```

    [1] "2014-07-05" "2019-06-29"

``` r
ggplot(weekly, aes(ending, deaths / 1000)) +
  geom_line(colour = "#9aa0a6", linewidth = 0.6) +
  geom_line(aes(y = year_wide / 1000), colour = "#0f7981",
            linewidth = 1.3, na.rm = TRUE) +
  labs(x = NULL, y = "Deaths a week (thousands)")
```

``` r
stl_fit <- stl(ts(deaths, frequency = 52),
               s.window = "periodic")$time.series
stl_trend <- as.vector(stl_fit[, "trend"])
stl_season <- as.vector(stl_fit[, "seasonal"])
round(stl_trend[c(1, n_weeks)])
```

    [1] 48449 55462

``` r
round(range(stl_season))
```

    [1] -3823  7244

{{% lectures/then %}}
Moving averages, STL, and a year of 52.18 weeks
{{% /lectures/then %}}
{{% /lectures/code %}}

## Let the line show its own shapes

That is the aim of **singular spectrum analysis**, or **SSA**. Nina Golyandina of St Petersburg and colleagues wrote
much of its theory.[^3] It assumes no period and no model in advance.

Picture a card with a slot that shows a few weeks at a time. Copy what shows,
slide the card on by one week, and copy again. Stand the copies side by side.
Whatever keeps coming back in the series keeps coming back in the copies, and a
computer can find the few **shapes** out of which all of them can be built.

A slot two weeks wide can be worked by hand, on the same six weeks.

{{% lectures/walkthrough id="2" %}}
What does SSA do with six weeks and a window of two?
<!--slot-->

1.  Cut the six weeks into windows of two and stand them side by side, one
    window to a column.

    61   66   68   65   63

    66   68   65   63   61

2.  Find the shapes. Our first and last week are equal, and then the two shapes
    are "both the same" and "one up, one down". Give each a **weight**. For the
    first, add the two numbers in each column, square, total and halve. For the
    second, do the same with their differences.

    same: 41,767

    step: 23

3.  "Both the same" has 99.9% of the
    weight. Keep it alone: each column becomes its average, twice.

    63.5, 67, 66.5, 64, 62

4.  Each inner week now sits in two columns. Average those two copies. The
    first and last week have only one.

    week 2: (63.5 + 67) / 2 = 65.25

{{% lectures/result %}}

The smooth line is 63.5, 65.25, 66.75, 65.25, 63, 62, with a value for all six
weeks.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
X <- rbind(six[-6], six[-1])      # the five windows
X
```

         [,1] [,2] [,3] [,4] [,5]
    [1,]   61   66   68   65   63
    [2,]   66   68   65   63   61

``` r
weight <- c(same = sum(colSums(X)^2) / 2,
            step = sum(diff(X)^2) / 2)
weight
```

     same  step 
    41767    23 

``` r
average <- colMeans(X)
average
```

    [1] 63.5 67.0 66.5 64.0 62.0

``` r
smooth2 <- ssa(six, 2)$parts[, 1] # the same, by machine
smooth2
```

    [1] 63.50 65.25 66.75 65.25 63.00 62.00

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Week 2 equals a quarter of week 1, half of itself and a quarter of week 3. So a
two-week window has led us back to a moving average. With a long window SSA goes
its own way, because nobody tells the computer what the shapes look like.

The four moves have names. Cutting and stacking is **embedding**, finding shapes
and weights is the **singular value decomposition**, choosing which shapes
belong together is **grouping**, and averaging the copies back into one line is
**diagonal averaging**. Two choices are ours: the width of the slot, called the
**window**, and the grouping.

{{% lectures/deeper %}}
SSA written out, with two checks on our code
<!--slot-->

Take a series \(x_1, \dots, x_N\) and a window <span class="lc-nowrap">\(L\),</span> and let <span class="lc-nowrap">\(K = N - L + 1\).</span>
**Embedding** builds the trajectory matrix. Its column \(j\) is the window that
starts at week <span class="lc-nowrap">\(j\):</span>

$$\mathbf{X}_{ij} = x_{i+j-1}$$

It has \(L\) rows and \(K\) columns, and each diagonal running from lower left
to upper right holds one value. The **singular value decomposition** writes it
as a sum of simple tables:

$$\mathbf{X} = \sum_{m} \sqrt{\lambda_m} \, U_m V_m^{\mathsf T}$$

\(U_m\) is the \(m\)th shape, of length \(L\) and unit size. \(V_m\) says how
much of it each window holds, and \(\lambda_m\) is its weight. The shapes are
the eigenvectors of <span class="lc-nowrap">\(\mathbf{X}\mathbf{X}^{\mathsf T}\).</span> **Grouping** adds up
the terms of a set of shapes. **Diagonal averaging** turns that table back into
a series: the value for week \(n\) is the mean of all cells with
<span class="lc-nowrap">\(i + j - 1 = n\).</span> The series of all groups add up to the original.

First check. For a window of two with equal first and last values,
\(\mathbf{X}\mathbf{X}^{\mathsf T}\) has the same number \(a\) twice on its
diagonal and \(b\) twice off it. Its eigenvectors are \((1, 1)\) and
<span class="lc-nowrap">\((1, -1)\),</span> each divided by <span class="lc-nowrap">\(\sqrt{2}\),</span> with weights \(a + b\) and
<span class="lc-nowrap">\(a - b\).</span>

Second check. Golyandina shows that, away from the two ends, the part that
comes from one shape \(u\) is a fixed filter on the data:

$$\tilde{x}_n = \sum_{|j| < L} c_j \, x_{n-j}$$

$$c_j = \frac{1}{L} \sum_{k=1}^{L-|j|} u_k u_{k+|j|}$$

If the shape is perfectly flat, the \(c_j\) form a triangle: a moving average
that trusts near weeks most.

The filter and the code agree on all 211 middle weeks to within
\(10^{-6}\) of a death, and the parts add back to the data.

This is **Basic SSA**: no mean is subtracted first. A variant for stationary
series (Toeplitz SSA) and others exist. In real work the R package
`Rssa` does all of this quickly, with plots for choosing groups.[^4]

{{% lectures/code %}}

``` r
year_window <- ssa(deaths, 52)
u <- year_window$shapes[, 1]
L <- 52
cj <- sapply(-(L - 1):(L - 1), function(j)
  sum(u[1:(L - abs(j))] * u[(1 + abs(j)):L]) / L)
middle <- L:(n_weeks - L + 1)
by_filter <- as.vector(stats::filter(deaths, cj))[middle]
largest_gap <- max(abs(by_filter - year_window$parts[middle, 1]))
largest_gap
```

    [1] 1.018634e-10

``` r
stopifnot(largest_gap < 1e-6)
all_parts <- ssa(deaths, 52, keep = 52)$parts
max(abs(rowSums(all_parts) - deaths)) # the parts add up
```

    [1] 1.382432e-10

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ssa <- function(x, L, keep = 14) {
  X <- t(embed(x, L))[L:1, ]      # windows side by side
  s <- svd(X)                     # shapes and their sizes
  week <- row(X) + col(X) - 1     # the week in each cell
  times <- tabulate(week)         # copies of each week
  back <- function(M) as.vector(rowsum(c(M), c(week))) / times
  parts <- sapply(seq_len(min(keep, L)), function(i)
    back(s$d[i] * tcrossprod(s$u[, i], s$v[, i])))
  list(shapes = s$u, weights = s$d^2, parts = parts,
       times = times)
}
```

{{% lectures/then %}}
What does SSA do with six weeks and a window of two?
{{% /lectures/then %}}
{{% lectures/then %}}
SSA written out, with two checks on our code
{{% /lectures/then %}}
{{% /lectures/code %}}

## A series whose parts we know

First a test with a known answer. This series is **simulated**: we wrote a trend
that climbs with a gentle bend and a season whose swing grows, then added random
noise. It is as long as the real one, 313 weeks.

The window is 156 weeks, three years. It helps that this is about half the
series and close to whole years.

SSA came back with one slowly rising shape and two pairs of waves, a year and
half a year long. Why pairs? Two copies of a wave, a quarter of a wave apart,
can be mixed to start anywhere in the window. We put the first shape in the
trend, the pairs in the season and all else in the rest.

<figure id="fig-sim">
<img src="figures/fig-sim-1.svg" alt="Two panels on simulated data over 313 weeks. In the trend panel, the true line climbs with a gentle bend; SSA gives a straighter line close to it and STL follows the bend with more wiggle. In the season panel, the true waves grow over the years; SSA grows with them, while STL repeats the same year, too large early and too small late." loading="lazy">
<figcaption>Figure 3: Simulated data: the truth (thick), and what SSA and STL recovered.</figcaption>
</figure>

Over 20 such series, SSA typically missed the true trend by
350 deaths a week and the true season by
400. STL missed by
290 and
510. STL follows our bent trend a little better, and SSA the
growing season, which a repeating one cannot follow.

{{% lectures/deeper %}}
Window, grouping, and when parts will not separate
<!--slot-->

Two parts are **separable** when SSA can put them into different shapes. The
check is the **w-correlation** between two reconstructed series. It is a
correlation without subtracting means, in which week \(n\) counts \(w_n\)
times, once for each copy of it in the trajectory matrix:

$$\rho^{(w)} = \frac{\sum_n w_n a_n b_n}
{\sqrt{\sum_n w_n a_n^2 \sum_n w_n b_n^2}}$$

Near 0, the parts keep apart. Near 1 or <span class="lc-nowrap">\(-1\),</span> they belong together. Waves are
separated exactly only when both \(L\) and \(K\) hold whole periods, and
approximately when the series is long. Two parts of equal weight can
also mix, whatever their periods.

Golyandina's advice: a window near half the length, a multiple of the period if
there is one, and a smaller one if the trend is complicated. For that case Golyandina
and Korobeynikov use **sequential SSA**: a small window first, to take out the
trend, then a large one on what remains. We compare on simulated
series with no bend, our bend and twice our bend.

{{% lectures/table %}}
<div class="table-scroll">

| Bend   | One window | Two passes | STL |
|:-------|-----------:|-----------:|----:|
| None   |        161 |        239 | 291 |
| Ours   |        339 |        260 | 293 |
| Double |        618 |        314 | 296 |

</div>
<!--slot-->
Typical miss of the trend, deaths a week, 10 series.
{{% /lectures/table %}}

A single shape cannot hold a strong bend. The two passes mind it much less. With our
bend and one window, the miss is 232 in the
middle and 643 in the half year at each end:
the ends rest on fewer windows.

Now the window itself, on five series with our bend.

A window of 26 weeks, half a year, is too short to tell the yearly
wave from the trend, which is then off by
1,306. From one year up, the errors are of a few
hundred. The grouping was held fixed here. In real work you choose it again for
each window, by looking at the shapes and at the w-correlations.

A sentence for a report: "We used Basic SSA with a window of 156 weeks; the
first eigentriple formed the trend and eigentriples 2 to 5, 12 and 13 the
season; the w-correlation between trend and season was below 0.01."

{{% lectures/code %}}

``` r
two_passes <- function(y, small = 52, large = 156) {
  trend <- ssa(y, small, keep = 1)$parts[, 1]
  rest <- ssa(y - trend, large, keep = 6)
  list(trend = trend, season = rowSums(rest$parts[, 1:4]),
       rest = rest)
}
ends <- c(1:26, n_weeks - 0:25) # half a year at each end
by_bend <- sapply(c(0, 600, 1200), function(bend) {
  truth <- pretend(bend)
  rowMeans(sapply(1:10, function(seed) {
    y <- draw(truth, seed)
    one <- ssa(y, 156, keep = 1)$parts[, 1]
    both <- two_passes(y)$trend
    loess <- stl(ts(y, frequency = 52),
                 s.window = "periodic")$time.series[, "trend"]
    c(one = miss(one, truth$trend),
      two = miss(both, truth$trend),
      stl = miss(loess, truth$trend),
      one_middle = miss(one[-ends], truth$trend[-ends]),
      one_ends = miss(one[ends], truth$trend[ends]))
  }))
})
colnames(by_bend) <- c("none", "ours", "double")
round(by_bend)
```

               none ours double
    one         161  339    618
    two         239  260    314
    stl         291  293    296
    one_middle  143  232    389
    one_ends    217  643   1239

``` r
widths <- c(26, 52, 104, 156)
by_window <- sapply(widths, function(L) {
  rowMeans(sapply(1:5, function(seed) {
    y <- draw(truth, seed)
    score(y, truth, ssa(y, L, keep = 5))[1:2]
  }))
})
colnames(by_window) <- widths
round(by_window)
```

                 26  52 104 156
    ssa_trend  1306 225 292 323
    ssa_season 1439 514 393 388

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
t <- 1:n_weeks
wave <- 2 * pi * (t - 2) / (365.25 / 7) # one turn a year
pretend <- function(bend) {
  list(trend = 50000 + 4500 * (t - 1) / (n_weeks - 1) +
         bend * sin(2 * pi * (t - 1) / (n_weeks - 1)),
       season = (3500 + 1500 * (t - 1) / (n_weeks - 1)) *
         cos(wave) + 900 * cos(2 * wave))
}
truth <- pretend(600)
draw <- function(truth, seed) {
  set.seed(seed)
  noise <- arima.sim(list(ar = 0.7), n_weeks, sd = 700)
  truth$trend + truth$season + as.vector(noise)
}
made_up <- draw(truth, 1)
sim <- ssa(made_up, 156)
round(100 * sim$weights[2:5] / sum(sim$weights[-1]), 1)
```

    [1] 44.6 44.2  2.1  2.0

``` r
miss <- function(found, true) sqrt(mean((found - true)^2))
score <- function(y, truth, fit = ssa(y, 156, keep = 5)) {
  s <- stl(ts(y, frequency = 52),
           s.window = "periodic")$time.series
  c(ssa_trend = miss(fit$parts[, 1], truth$trend),
    ssa_season = miss(rowSums(fit$parts[, 2:5]), truth$season),
    stl_trend = miss(s[, "trend"], truth$trend),
    stl_season = miss(s[, "seasonal"], truth$season))
}
many <- rowMeans(sapply(1:20, function(seed)
  score(draw(truth, seed), truth)))
round(many)
```

     ssa_trend ssa_season  stl_trend stl_season 
           354        401        291        511 

``` r
sim_stl <- stl(ts(made_up, frequency = 52),
               s.window = "periodic")$time.series
who <- c("Truth", "SSA", "STL")
panels <- c("Trend (thousands)", "Season (thousands)")
seen <- data.frame(
  week = t,
  value = c(truth$trend, sim$parts[, 1], sim_stl[, "trend"],
            truth$season, rowSums(sim$parts[, 2:5]),
            sim_stl[, "seasonal"]) / 1000,
  who = factor(rep(rep(who, each = n_weeks), 2), levels = who),
  panel = factor(rep(panels, each = 3 * n_weeks),
                 levels = panels))
ggplot(seen, aes(week, value, colour = who, linetype = who,
                 linewidth = who)) +
  geom_line() +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(NULL,
    values = c("#b0b4b8", "#0f7981", "#8a4b00")) +
  scale_linetype_manual(NULL,
    values = c("solid", "solid", "longdash")) +
  scale_linewidth_manual(NULL, values = c(2.4, 0.9, 0.7)) +
  labs(x = "Week (simulated)", y = NULL)
```

{{% lectures/then %}}
Window, grouping, and when parts will not separate
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the real weeks are made of

Now the real deaths, with the same window.

<figure id="fig-shapes">
<img src="figures/fig-shapes-1.svg" alt="Four panels over a window of 156 weeks. The first is a single gently rising line. The second shows two waves a year long, one a quarter of a wave behind the other. The third shows two waves half a year long, and the fourth two waves a quarter of a year long." loading="lazy">
<figcaption>Figure 4: Shapes SSA found in three-year windows of real deaths: the trend, then three pairs of waves.</figcaption>
</figure>

The first shape in <a href="#fig-shapes" class="quarto-xref">Figure 4</a> is the trend. It holds the sheer size of the
counts, so it carries almost all the weight. Of what remains, the yearly pair holds
81%, the half-year pair
5.2% and the quarter-year pair
1.2%. We chose the window with the calendar
in mind, but nobody told the method which waves to find.

The grouping is our judgement. A pair about
39 weeks long weighs more than the quarter-year
pair, but fits no calendar, so it stays in the rest.

Do the parts keep to themselves? A score called the **w-correlation** is near 1
for two series that belong together and near 0 for two that share nothing.
Between the two halves of the yearly wave it is 0.99, between trend
and season 0.00.

<figure id="fig-parts">
<img src="figures/fig-parts-1.svg" alt="Three panels, 2014 to 2019. In the first, weekly deaths in grey with two trend lines that rise together from near 50,100 to near 55,600; STL's starts lower and bends more. In the second, two seasonal waves peaking each winter, STL's with sharper peaks. In the third, the rest from SSA, mostly small, with a tall spike in January 2018." loading="lazy">
<figcaption>Figure 5: Real deaths taken apart by SSA (solid) and STL (dashed).</figcaption>
</figure>

In <a href="#fig-parts" class="quarto-xref">Figure 5</a> the two methods tell much the same story. STL accepts any pattern
that repeats every 52 weeks, so its winters are sharper. Ours is built from
three smooth waves, and part of a narrow peak lands in the rest.

{{% lectures/code %}}

``` r
fit <- ssa(deaths, 156)
period <- function(u) {   # the length of the strongest wave
  s <- spec.pgram(u, pad = 20, taper = 0, demean = FALSE,
                  detrend = FALSE, plot = FALSE)
  1 / s$freq[which.max(s$spec)]
}
rest_share <- fit$weights / sum(fit$weights[-1])
data.frame(shape = 2:13,
  weeks = round(sapply(2:13, function(i) period(fit$shapes[, i])),
                1),
  percent = round(100 * rest_share[2:13], 1))
```

       shape weeks percent
    1      2  52.7    40.8
    2      3  51.1    40.2
    3      4  26.0     2.6
    4      5  25.8     2.6
    5      6 146.7     1.2
    6      7  75.0     0.9
    7      8 116.4     0.9
    8      9  39.2     0.8
    9     10  37.5     0.7
    10    11  75.0     0.6
    11    12  13.1     0.6
    12    13  13.0     0.6

``` r
kinds <- c("Trend", "A wave a year long", "Half a year long",
           "A quarter of a year long")
picked <- c(1, 2, 3, 4, 5, 12, 13)
sign1 <- sign(sum(fit$shapes[, 1]))
shown <- data.frame(
  week = rep(1:156, length(picked)),
  value = as.vector(fit$shapes[, picked]) *
    rep(c(sign1, rep(1, 6)), each = 156),
  kind = factor(rep(kinds[c(1, 2, 2, 3, 3, 4, 4)], each = 156),
                levels = kinds),
  which = rep(c("a", "a", "b", "a", "b", "a", "b"), each = 156))
ggplot(shown, aes(week, value, colour = which,
                  linetype = which)) +
  geom_line(linewidth = 0.8, show.legend = FALSE) +
  facet_wrap(~kind, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  labs(x = "Week within the window", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
ssa_trend <- fit$parts[, 1]
ssa_season <- rowSums(fit$parts[, c(2:5, 12, 13)])
ssa_rest <- deaths - ssa_trend - ssa_season
wcor <- function(parts, times) {
  G <- crossprod(parts * sqrt(times))
  G / sqrt(outer(diag(G), diag(G)))
}
within <- wcor(fit$parts[, 2:3], fit$times)[1, 2]
between <- wcor(cbind(ssa_trend, ssa_season, ssa_rest),
                fit$times)
round(within, 2)
```

    [1] 0.99

``` r
round(between, 3)
```

               ssa_trend ssa_season ssa_rest
    ssa_trend          1      0.000    0.000
    ssa_season         0      1.000    0.014
    ssa_rest           0      0.014    1.000

``` r
panels <- c("Deaths and trend (thousands)", "Season (thousands)",
            "Rest, SSA (thousands)")
long <- function(value, panel, method) {
  data.frame(ending = weekly$ending, value = value / 1000,
             panel = factor(panel, levels = panels),
             method = method)
}
both <- rbind(long(ssa_trend, panels[1], "SSA"),
  long(stl_trend, panels[1], "STL"),
  long(ssa_season, panels[2], "SSA"),
  long(stl_season, panels[2], "STL"),
  long(ssa_rest, panels[3], "SSA"))
raw <- long(deaths, panels[1], "data")
ggplot(both, aes(ending, value)) +
  geom_line(data = raw, colour = "#b0b4b8", linewidth = 0.5) +
  geom_line(aes(colour = method, linetype = method),
            linewidth = 0.8) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(NULL, values = c("solid", "longdash")) +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## Going up, or only winter?

Now compare the doctor's two weeks part by part.

{{% lectures/walkthrough id="3" %}}
Why were there so many more deaths in that January week?
<!--slot-->

1.  September 2017: trend, season and rest add up to the count.

    53,803 −3,752 +932 = 50,983

2.  January 2018, the same way.

    54,096 +6,146 +7,259 = 67,501

3.  Subtract September from January, part by part.

    trend: +293

    season: +9,898

    rest: +6,327

{{% lectures/result %}}

Of about 16,500 more deaths a week, the trend explains
about 300, the usual season
9,900 and the rest, mostly this particular winter,
6,300.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
split_weeks <- data.frame(total = deaths, trend = ssa_trend,
  season = ssa_season, rest = ssa_rest)[c(september, january), ]
round(split_weeks)
```

        total trend season rest
    193 50983 53803  -3752  932
    211 67501 54096   6146 7259

``` r
change <- diff(as.matrix(split_weeks))[1, ]
round(change)
```

     total  trend season   rest 
     16518    293   9898   6327 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So between those two weeks it was nearly all winter, a usual one and on top of
it a hard one. STL, with its sharper winters, would call more of it usual.
Neither method says why it was hard. The certificates give a
hint: influenza or pneumonia was the underlying cause of
2,886 deaths that week, more than in the same week
of any other of these years.

Over six years, though, deaths did go up. Here is how far the
average week of 2019 stood above that of 2014.

{{% lectures/table %}}
<div class="table-scroll">

| Method                          | Rise in deaths a week |
|:--------------------------------|----------------------:|
| Plain averages of the two years |                 4,300 |
| SSA, window of three years      |                 4,400 |
| SSA, window of two years        |                 4,100 |
| SSA, two passes                 |                 3,700 |
| STL                             |                 4,500 |
| STL, odd weeks played down      |                 4,800 |

</div>
<!--slot-->
The rise of the trend from 2014 to 2019.
{{% /lectures/table %}}
{{% lectures/keynumber %}}
4,400
<!--slot-->

more deaths in an average week of 2019 than of 2014, by SSA with a three-year
window.

{{% /lectures/keynumber %}}

The methods run from 3,700 to 4,800. That
spread shows how much our choices matter. It is no confidence interval, which
none of them hands out by itself. Part of the rise is only more people: in
[Shuffle the Months](/lectures/time-series/order/) the yearly count grew, from
2015 to 2019, about twice as fast as the rate per person. Within one year, SSA's season swings by
8,000 to 10,800 deaths a week from low to
high.

{{% lectures/takeaway %}}

Deaths went up, and the swing from summer to winter was about twice as large as
six years of rise. Compare a winter with a winter.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
swing <- tapply(ssa_season, weekly$year,
                function(x) diff(range(x)))
round(swing)
```

     2014  2015  2016  2017  2018  2019 
     8031  8447  8984  9640 10563 10814 

``` r
passes <- two_passes(deaths)
narrower <- ssa(deaths, 104, keep = 5)
year_mean <- tapply(deaths, weekly$year, mean)
rises <- c(plain = year_mean[["2019"]] - year_mean[["2014"]],
           three_years = rise(ssa_trend),
           two_years = rise(narrower$parts[, 1]),
           passes = rise(passes$trend),
           stl = rise(stl_trend),
           robust = rise(stl(ts(deaths, frequency = 52),
             s.window = "periodic",
             robust = TRUE)$time.series[, "trend"]))
round(rises)
```

          plain three_years   two_years      passes         stl      robust 
           4250        4413        4079        3723        4489        4758 

{{% /lectures/code %}}

## What "seasonally adjusted" hides

Reports often give a **seasonally adjusted** figure: the count with the season
taken away, which leaves trend and rest.

<figure id="fig-adjusted">
<img src="figures/fig-adjusted-1.svg" alt="Seasonally adjusted weekly deaths in grey around a smooth rising trend line. The adjusted values mostly stay within about two thousand of it, except for a sharp spike of about seven thousand above it in January 2018." loading="lazy">
<figcaption>Figure 6: Deaths with SSA’s season taken away. The winter of 2017 to 2018 still stands out.</figcaption>
</figure>

<a href="#fig-adjusted" class="quarto-xref">Figure 6</a> is good for spotting the unusual. The January week reads
61,355. It also hides three things.

First, the winter: 67,501 people died that week, whatever the
adjusted figure says. Second, the method: with STL's season the week reads
60,257. Third, the newest values still
move. With data only up to that week, the same recipe puts the trend
there at 55,089. Two more years of data put it at
54,096.

{{% lectures/code %}}

``` r
adjusted <- deaths - ssa_season
round(adjusted[c(september, january)])
```

    [1] 54735 61355

``` r
round(deaths[january] - stl_season[january])
```

    [1] 60257

``` r
# what we would have said with data only up to that week
then <- ssa(deaths[1:january], 156, keep = 1)$parts[january, 1]
round(c(trend_then = then, trend_later = ssa_trend[january]))
```

     trend_then trend_later 
          55089       54096 

``` r
ggplot(weekly, aes(ending, adjusted / 1000)) +
  geom_line(colour = "#80868d", linewidth = 0.6) +
  geom_line(aes(y = ssa_trend / 1000), colour = "#0f7981",
            linewidth = 1.2) +
  labs(x = NULL, y = "Adjusted deaths (thousands)")
```

{{% /lectures/code %}}

## A season that changes

One more line, the monthly dengue cases of Indonesia, 2015 to 2024.[^5]
Two months are blank. To run the method we put into each a value between its
neighbours, an invention.

Dengue's swing grows with its level: it was far wider in 2016, a high year, than
in 2018, a quiet one. So the season should multiply the trend, and taking
logarithms turns multiplying into adding. SSA also needs two passes here, a
one-year window for the slow waves and a five-year window on what remains. The
second pass finds a pair of waves
12 months long, unprompted.

<figure id="fig-dengue">
<img src="figures/fig-dengue-1.svg" alt="Two panels, 2015 to 2024. On top, monthly cases on a logarithmic scale with a slow wavy trend that sinks around 2017 and 2021 and rises to its highest in 2024. Below, the season as a factor around 1. STL repeats the same shape every year. SSA's wave is larger in the early years, from a top-to-bottom ratio of 3.3 in 2015 to 2.3 in 2024." loading="lazy">
<figcaption>Figure 7: Dengue: cases with SSA’s slow trend, and the season as a factor on that trend, by SSA (solid) and STL (dashed).</figcaption>
</figure>

In <a href="#fig-dengue" class="quarto-xref">Figure 7</a> SSA's season shrinks: its top is
3.3 times its bottom in 2015 and
2.3 times in 2024. STL, as we set it, says
2.8 every year. Single years differ
so much that ten of them cannot settle whether dengue's season has really
weakened.

{{% lectures/deeper %}}
Dengue: why one window was not enough
<!--slot-->

With one window of 60 months, the slow waves of several years and the yearly
season have nearly the same weight. SSA then has no reason to prefer one split
to another, and it hands back mixtures.

The four shapes after the first have similar weights, and their w-correlations
run from 0.73 to 0.94: they
cannot be grouped by two and two. After the slow waves are taken out, the yearly
pair stands alone.

Does the shrinking season survive other choices? We let STL change its season
too, and widen or narrow SSA's second window.

Every method that may change draws a weaker season late on. Fitted one year at a
time, though, the swing jumps between 1.2 and
4.9. With a window this long, a pair of shapes draws a wave
that changes only slowly, so the smoothness of SSA's decline is partly the
method's.

{{% lectures/code %}}

``` r
one_window <- ssa(logs, 60)
round(100 * one_window$weights[2:5] /
        sum(one_window$weights[-1]), 1)
```

    [1] 18.0 17.6 15.7 13.6

``` r
tangle <- wcor(one_window$parts[, 2:5], one_window$times)
round(tangle, 2)
```

         [,1] [,2] [,3] [,4]
    [1,] 1.00 0.73 0.94 0.84
    [2,] 0.73 1.00 0.83 0.83
    [3,] 0.94 0.83 1.00 0.89
    [4,] 0.84 0.83 0.89 1.00

``` r
round(wcor(season_fit$parts[, 1:4], season_fit$times), 2)
```

         [,1] [,2] [,3] [,4]
    [1,] 1.00 0.99 0.02 0.01
    [2,] 0.99 1.00 0.01 0.01
    [3,] 0.02 0.01 1.00 1.00
    [4,] 0.01 0.01 1.00 1.00

``` r
round(times(stl(ts(logs, frequency = 12),
  s.window = 7)$time.series[, "seasonal"]), 1)
```

    2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 
     3.2  3.2  3.2  3.1  3.2  3.1  2.5  2.3  2.3  2.3 

``` r
narrow <- rowSums(ssa(logs - slow, 48)$parts[, 1:2])
round(times(narrow), 1)
```

    2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 
     2.7  2.6  2.5  2.6  2.6  2.5  2.3  2.1  2.0  1.9 

``` r
# one yearly wave fitted to each year on its own
m <- rep(1:12, 10)
alone <- sapply(2015:2024, function(a) {
  i <- year == a
  wave <- lm((logs - slow)[i] ~ cos(2 * pi * m[i] / 12) +
               sin(2 * pi * m[i] / 12))
  exp(2 * sqrt(sum(coef(wave)[2:3]^2)))
})
round(alone, 1)
```

     [1] 4.4 2.7 1.8 1.6 4.9 4.8 1.9 1.2 1.6 3.8

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
monthly <- as.vector(tapply(dengue$cases,
  list(dengue$month, dengue$year), sum))
logs <- log(monthly)
gap <- which(is.na(logs))
logs[gap] <- (logs[gap - 1] + logs[gap + 1]) / 2
year <- rep(2015:2024, each = 12)
tapply(monthly, year, function(x) diff(range(x, na.rm = TRUE)))
```

     2015  2016  2017  2018  2019  2020  2021  2022  2023  2024 
    16412 22939  9161  2386 23290 17274 10137 11551  4665 21322 

``` r
slow <- ssa(logs, 12, keep = 1)$parts[, 1]
season_fit <- ssa(logs - slow, 60)
dengue_season <- rowSums(season_fit$parts[, 1:2])
round(sapply(1:2, function(i) period(season_fit$shapes[, i])), 1)
```

    [1] 12.1 12.0

``` r
# the top of each year's season, divided by its bottom
times <- function(s) exp(tapply(s, year, function(x)
  diff(range(x))))
dengue_stl <- stl(ts(logs, frequency = 12),
                  s.window = "periodic")$time.series
round(times(dengue_season), 1)
```

    2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 
     3.3  3.0  2.7  2.6  2.5  2.4  2.3  2.3  2.3  2.3 

``` r
round(times(dengue_stl[, "seasonal"]), 1)
```

    2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 
     2.8  2.8  2.8  2.8  2.8  2.8  2.8  2.8  2.8  2.8 

``` r
month <- seq(as.Date("2015-01-01"), by = "month",
             length.out = 120)
panels <- c("Cases and trend (thousands)", "Season (times)")
curve <- function(value, panel, method) {
  data.frame(month, value, method = method,
             panel = factor(panel, levels = panels))
}
waves <- rbind(curve(exp(slow) / 1000, panels[1], "SSA"),
  curve(exp(dengue_season), panels[2], "SSA"),
  curve(exp(dengue_stl[, "seasonal"]), panels[2], "STL"))
cases <- curve(monthly / 1000, panels[1], "data")
ggplot(waves, aes(month, value)) +
  geom_line(data = cases, colour = "#80868d", linewidth = 0.6,
            na.rm = TRUE) +
  geom_line(aes(colour = method, linetype = method),
            linewidth = 1) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_y_log10(breaks = function(r) {
    if (max(r) > 3) c(3, 10, 30) else c(0.6, 1, 1.6)
  }) +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(NULL, values = c("solid", "longdash")) +
  labs(x = NULL, y = NULL)
```

{{% lectures/then %}}
Dengue: why one window was not enough
{{% /lectures/then %}}
{{% /lectures/code %}}

## What is left over

SSA let the series show its own shapes and left two choices in our hands.[^6]
What it leaves over in the deaths is not yet noise. One week's rest resembles the
next's, with an
[autocorrelation](/lectures/time-series/order/) of
0.78. It wanders: above zero for a while,
then below. Is it going anywhere, or only walking? That is the question of
[The Drunkard's Walk](/lectures/time-series/stationarity/).

[^1]: National Center for Health Statistics. Weekly counts of deaths by
    state and select causes, 2014-2019, final counts by the week in which the
    deaths occurred. Public domain, <https://data.cdc.gov/d/3yf8-kanr>.

[^2]: Hyndman, R. J., & Athanasopoulos, G. (2021). *Forecasting: Principles
    and Practice* (3rd ed.). OTexts. Chapter 3 covers moving averages,
    decomposition, seasonal adjustment and STL: <https://otexts.com/fpp3/>.

[^3]: Golyandina, N. (2020). Particularities and commonalities of singular
    spectrum analysis as a method of time series analysis and signal
    processing. *WIREs Computational Statistics*, 12(4), e1487.
    <https://doi.org/10.1002/wics.1487>. Free version:
    <https://arxiv.org/abs/1907.02579>.

[^4]: Golyandina, N., & Korobeynikov, A. (2014). Basic Singular Spectrum
    Analysis and forecasting with R. *Computational Statistics & Data
    Analysis*, 71, 934-954. <https://doi.org/10.1016/j.csda.2013.04.009>. Free
    version: <https://arxiv.org/abs/1206.6910>.

[^5]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0).

[^6]: For the full treatment, as further reading: Golyandina, N., &
    Zhigljavsky, A. (2020). *Singular Spectrum Analysis for Time Series* (2nd
    ed.). Springer. <https://doi.org/10.1007/978-3-662-62436-4>
