---
title: Shuffle the Months
description: >-
  Somebody sorts ten years of monthly dengue counts from small to large, and
  every average survives. What is lost is everything that depends on order: how
  months lean on their neighbours, the season, the trend and the waves.
date: 2021-04-03T00:00:00.000Z
weight: 10
tags:
  - time-series
  - dengue
  - autocorrelation
  - r
math: true
params:
  kind: lecture
---


The district health officer keeps a sheet with ten years of dengue on it, one
number for each month. You find the doctor at the officer's desk, busy with the
computer. A minute later the numbers stand in a new order, from the smallest to
the largest.

"Tidier," says the doctor. The officer turns pale.

Nothing has been deleted. Every number is still there, and each is still
correct. So what is wrong? **What do we lose if we shuffle the months?**

Dengue is a viral illness that mosquitoes pass from person to person. The sheet
holds the cases reported in Indonesia each month from 2015 to 2024, all
provinces added together.[^1] These are real reports. A **reported** case is
one that somebody recognised and wrote down, so many infections are missing. Two
months are blank in every province, February 2016 and September 2020, and we
will come back to them.

## The pile survives, the story does not

Think of a tune. Play its notes sorted from low to high and nothing is missing,
yet the tune is gone. So we take the 118 numbers of the sheet three
ways: as they happened, sorted as the doctor left them, and shuffled like a deck
of cards.

Ask each of the three for its summaries. The total is the same. The mean is
10,744 cases a month in all three, and the median, the value in the
middle, is 8,787. The highest month, the lowest and the shape of
the [histogram](/lectures/biostatistics/intro/) stay put. None of these ever
asked which month came first.

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Three rows of thin bars, one bar for each month. In the first, as it happened, the bars rise and fall in smooth waves. In the second, sorted, they form one smooth ramp from about 2,400 to 32,000. In the third, shuffled, tall and short bars stand side by side with no pattern." loading="lazy">
<figcaption>Figure 1: The same 118 numbers three times. Only the top row is what happened. The narrow gaps are the blank months, kept in their places when shuffling.</figcaption>
</figure>

The top row of <a href="#fig-three" class="quarto-xref">Figure 1</a> has slopes: you can follow each wave up and down. In
the bottom row a very high month may stand beside a very low one.

A list of numbers in which the order in time is part of the information is
called a **time series**. Keep the numbers and lose the order, and what remains
is only a pile.

Look again at the middle row. A shuffled sheet looks like a mess, and a careful
person becomes suspicious. A sorted sheet looks calm and believable, and shows
dengue climbing for ten years, which never happened.

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
monthly <- as.vector(tapply(dengue$cases,
  list(dengue$month, dengue$year), sum))
month <- seq(as.Date("2015-01-01"), by = "month",
  length.out = length(monthly))
pile <- monthly[!is.na(monthly)]
length(monthly)
```

    [1] 120

``` r
length(pile)
```

    [1] 118

``` r
set.seed(11)
shuffled <- monthly
shuffled[!is.na(monthly)] <- sample(pile)
piles <- list(happened = monthly, sorted = sort(pile),
              shuffled = shuffled)
sapply(piles, function(x) {
  c(total = sum(x, na.rm = TRUE), mean = mean(x, na.rm = TRUE),
    median = median(x, na.rm = TRUE),
    highest = max(x, na.rm = TRUE))
})
```

              happened     sorted   shuffled
    total   1267837.00 1267837.00 1267837.00
    mean      10744.38   10744.38   10744.38
    median     8787.00    8787.00    8787.00
    highest   32292.00   32292.00   32292.00

``` r
library(ggplot2)
rows <- c("As it happened", "Sorted by the doctor", "Shuffled")
three <- data.frame(
  place = c(seq_along(monthly), seq_along(pile),
            seq_along(shuffled)),
  cases = c(monthly, sort(pile), shuffled) / 1000,
  row = factor(rep(rows, lengths(piles)), levels = rows))
ggplot(three, aes(place, cases)) +
  geom_col(width = 0.85, colour = NA, na.rm = TRUE) +
  facet_wrap(~row, ncol = 1) +
  scale_x_continuous(breaks = c(1, 30, 60, 90, 120)) +
  labs(x = "Place in the line", y = "Cases (thousands)")
```

{{% /lectures/code %}}

## Neighbours are alike

So the order held something. What, exactly? Think of the weather. Days that sit
side by side resemble each other more than days picked at random.

Do our months do the same? Two drawn blindly from the pile differ by
7,400 cases on average. Two that stand side by side in the
real series differ by only 2,300.

A picture shows it better. Make one dot for every month. Its height is the count
of that month, and its place from left to right is the count of the month
before. This is a **lag plot**. The **lag** is how far apart in time the two
months are, here one month.

<figure id="fig-lag">
<img src="figures/fig-lag-1.svg" alt="Four square scatter plots. One month apart, the dots hug the slanted line, more loosely at high counts, and the number is 0.77. Six months apart they form a shapeless cloud, −0.03. Twelve months apart a cloud with a faint tilt, 0.13. Shuffled months, one apart, a shapeless cloud, 0.02." loading="lazy">
<figcaption>Figure 2: Each dot sets one month against an earlier one. On the slanted line the two are equal. The number in each title, explained below, is near 1 when the dots follow a rising line and near 0 when they do not.</figcaption>
</figure>

In the first square of <a href="#fig-lag" class="quarto-xref">Figure 2</a> the dots crowd along the line: after a low month
comes a low one. In the last, shuffled, the month before tells us nothing.

The numbers in the titles are worth making by hand once, on six months in a row,
April to September 2019, in thousands of cases.

{{% lectures/walkthrough id="1" %}}
How alike are neighbouring months?
<!--slot-->

1.  The six counts are 14, 13, 10, 8, 5, 4, and their mean is
    9 thousand. Write how far each month is from the mean.

    +5, +4, +1, −1, −4, −5

2.  Multiply each distance by the one that follows it, and add up. Two neighbours
    on the same side of the mean give a plus.

    20 +4 −1 +4 +20 = 47

3.  Divide by the sum of the squared distances, which is 84.

    47 / 84 = 0.56

4.  Now shuffle the six: 13, 10, 5, 8, 4, 14. The squares still
    add up to 84, but the neighbours have changed.

    4 −4 +4 +5 −25 = −16

    −16 / 84 = −0.19

{{% lectures/result %}}

The same six numbers give 0.56 in order and
−0.19 shuffled. Of the 720 ways to line
them up, only 8 reach the value of the real
order.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$r_1 = \frac{\sum_{t=1}^{n-1} (y_t - \bar{y})(y_{t+1} - \bar{y})}
{\sum_{t=1}^{n} (y_t - \bar{y})^2}$$

\(y_t\) is the count in month <span class="lc-nowrap">\(t\),</span> \(\bar{y}\) the mean and \(n\) the number
of months.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
six <- round(monthly[month >= "2019-04-01" &
                     month <= "2019-09-01"] / 1000)
six
```

    [1] 14 13 10  8  5  4

``` r
set.seed(7)
mixed <- sample(six)
mixed
```

    [1] 13 10  5  8  4 14

``` r
lag_one <- function(x) {
  away <- x - mean(x)
  sum(head(away, -1) * away[-1]) / sum(away^2)
}
round(c(in_order = lag_one(six), shuffled = lag_one(mixed)), 2)
```

    in_order shuffled 
        0.56    -0.19 

``` r
round(acf(six, plot = FALSE)$acf[2], 2) # the same, ready made
```

    [1] 0.56

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

What you have computed is the **autocorrelation**: the
[correlation](/lectures/biostatistics/cor/) of a series with itself, moved along
by one step or more. Near 1, high follows high. Near 0, the earlier value is no
guide along a straight line. Below 0, high tends to follow low.

{{% lectures/keynumber %}}
0.77
<!--slot-->

is the autocorrelation of the monthly dengue counts one month apart, over all
ten years.

{{% /lectures/keynumber %}}

Six months apart it is −0.03 and twelve months apart 0.13.
The likeness is strong between neighbours and gone after half a year.

{{% lectures/deeper %}}
Autocorrelation written out, and why your number may differ
<!--slot-->

For a lag of \(k\) steps the usual estimate is

$$r_k = \frac{\sum_{t=1}^{n-k} (y_t - \bar{y})(y_{t+k} - \bar{y})}
{\sum_{t=1}^{n} (y_t - \bar{y})^2}$$

One mean and one sum of squares, from the whole series, serve every lag. This is
what `acf` does, and it is not the ordinary correlation of the pairs, which
takes a mean and a spread from each side of the pairs. With blanks,
`na.action = na.pass` uses the pairs that are complete and adjusts the divisors.
The blanks stay in their places.

Three honest answers to "one month apart": 0.77 from
`acf`, 0.82 as a correlation of pairs, and
0.87 on logarithms with the two blanks filled from
their neighbours. The last is the figure in
[Same as Last Year?](/lectures/statistics/time/). Say which you used.

Small steps between neighbours and a high autocorrelation are two views of one
thing. For any series without blanks the squared steps add up exactly to

$$\sum_{t=1}^{n-1} (y_{t+1} - y_t)^2 = 2 (1 - r_1) S - E$$

Here \(S\) is the sum of squared distances from the mean, and \(E\) collects
the squared distances of the first and the last value alone:

$$E = (y_1 - \bar{y})^2 + (y_n - \bar{y})^2$$

For the six months, both sides are 24. In a long series
\(E\) hardly matters, so steps that are small beside the spread and an
\(r_1\) near 1 say the same.

{{% lectures/code %}}

``` r
filled <- log(monthly)
gap <- which(is.na(filled))
filled[gap] <- (filled[gap - 1] + filled[gap + 1]) / 2
versions <- c(
  acf = r[1],
  cor_of_pairs = cor(monthly[-1], head(monthly, -1),
    use = "complete.obs"),
  log_filled = acf(filled, plot = FALSE)$acf[2])
round(versions, 2)
```

             acf cor_of_pairs   log_filled 
            0.77         0.82         0.87 

``` r
ends <- off[c(1, length(off))]^2
c(steps = sum(diff(six)^2),
  formula = 2 * (1 - lag_one(six)) * sum(off^2) - sum(ends))
```

      steps formula 
         24      24 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
apart_any <- mean(dist(pile))      # any two months of the pile
apart_next <- mean(abs(diff(monthly)), na.rm = TRUE) # neighbours
round(c(any_two = apart_any, neighbours = apart_next))
```

       any_two neighbours 
          7391       2346 

``` r
r <- acf(monthly, lag.max = 24, na.action = na.pass,
  plot = FALSE)$acf[-1]
r_shuffled <- acf(shuffled, lag.max = 1, na.action = na.pass,
  plot = FALSE)$acf[2]
round(c(one = r[1], six = r[6], twelve = r[12],
  shuffled = r_shuffled), 2)
```

         one      six   twelve shuffled 
        0.77    -0.03     0.13     0.02 

``` r
pairs_at <- function(x, k, title) {
  data.frame(before = head(x, -k), after = x[-(1:k)],
             panel = title)
}
titles <- c(paste("1 month apart:", two(r[1])),
  paste("6 months apart:", two(r[6])),
  paste("12 months apart:", two(r[12])),
  paste("Shuffled, 1:", two(r_shuffled)))
dots <- rbind(pairs_at(monthly, 1, titles[1]),
  pairs_at(monthly, 6, titles[2]),
  pairs_at(monthly, 12, titles[3]),
  pairs_at(shuffled, 1, titles[4]))
dots$panel <- factor(dots$panel, levels = titles)
dots <- na.omit(dots)
ggplot(dots, aes(before / 1000, after / 1000)) +
  geom_abline(colour = "#8a4b00", linewidth = 0.5) +
  geom_point(alpha = 0.55, size = 1.6) +
  facet_wrap(~panel, ncol = 2) +
  coord_equal(xlim = c(0, 34), ylim = c(0, 34)) +
  scale_x_continuous(breaks = c(0, 15, 30)) +
  scale_y_continuous(breaks = c(0, 15, 30)) +
  labs(x = "Earlier month (thousands)",
       y = "Later month (thousands)")
```

{{% lectures/then %}}
How alike are neighbouring months?
{{% /lectures/then %}}
{{% lectures/then %}}
Autocorrelation written out, and why your number may differ
{{% /lectures/then %}}
{{% /lectures/code %}}

## Could luck have done this?

A doubter may say that any line of numbers shows some pattern. So let luck try.
We shuffle the months 10,000 times and compute the autocorrelation one
month apart each time.

<figure id="fig-luck">
<img src="figures/fig-luck-1.svg" alt="Histogram of the autocorrelation one month apart in 10,000 shuffled series. It forms a narrow hill centred near zero, from −0.29 to 0.35. A vertical line marked as it happened stands far to the right, at 0.77." loading="lazy">
<figcaption>Figure 3: 10,000 shuffles of the months gather around zero. The real order, 0.77, is far outside.</figcaption>
</figure>

The highest of all the shuffles in <a href="#fig-luck" class="quarto-xref">Figure 3</a> reaches 0.35. If
the order of the months did not matter, we would practically never see
0.77.

So the order matters. This does not show why, nor that one month's cases *caused*
the next month's. Something slow, such as the weather, may lie behind both, and
counts alone cannot tell.

And the doctor's sorted sheet? Its autocorrelation is
0.95, higher than the truth: a
wonderful memory, all of it made by sorting.

{{% lectures/takeaway %}}

A pile of numbers can tell you how much. Only their order can tell you when, and
what may come next.

{{% /lectures/takeaway %}}

That sentence can be turned into a test, for those who want one.

{{% lectures/deeper %}}
Shuffling as a test, and what it takes for granted
<!--slot-->

The **null hypothesis** is that every order of these 118 numbers
was equally likely. A shuffle then makes a series as believable as the real one.
This is a **permutation test**, the shuffle that
[Asking a Fair Question](/lectures/biostatistics/hypothesis/) uses on patients. The p-value counts
the shuffles whose value reaches that of the real order, with the real order
counted as one more:

$$p = \frac{1 + \#\{r^{*} \ge r_1\}}{1 + 10\,000}$$

Here no shuffle does, so \(p\) is 0.0001: if order
did not matter, a value this high would turn up at most about once in ten
thousand tries. Rejecting the hypothesis says that some order is there. A trend,
a season, a slow wave or a memory from month to month would each be enough.

The middle 95 in 100 shuffles lie between
−0.18 and 0.18. The dashed
band that software draws on autocorrelation plots, <span class="lc-nowrap">\(\pm 1.96 / \sqrt{n}\),</span> is
0.18 here, nearly the same. The band is meant for one lag at
a time. Draw 24 lags from pure noise and one or so will step outside by chance.
The average of the shuffles is a little below zero, close to <span class="lc-nowrap">\(-1/n\).</span>

{{% lectures/code %}}

``` r
n <- length(pile)
round(quantile(lucky, c(0.025, 0.975)), 2)
```

     2.5% 97.5% 
    -0.18  0.18 

``` r
round(c(-1.96, 1.96) / sqrt(n), 2) # the textbook band
```

    [1] -0.18  0.18

``` r
round(c(mean = mean(lucky), theory = -1 / n), 3)
```

      mean theory 
    -0.008 -0.008 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
lucky <- replicate(10000, {
  x <- monthly
  x[!is.na(x)] <- sample(pile)
  acf(x, lag.max = 1, na.action = na.pass, plot = FALSE)$acf[2]
})
round(c(lowest = min(lucky), highest = max(lucky),
  real = r[1]), 2)
```

     lowest highest    real 
      -0.29    0.35    0.77 

``` r
sum(lucky >= r[1])
```

    [1] 0

``` r
ggplot(data.frame(r = lucky), aes(r)) +
  geom_histogram(binwidth = 0.025, colour = NA) +
  geom_vline(xintercept = r[1], colour = "#8a4b00",
             linewidth = 1) +
  annotate("text", x = r[1] - 0.03, y = Inf,
           label = "as it\nhappened", hjust = 1, vjust = 1.2,
           colour = "#8a4b00", lineheight = 0.9) +
  scale_x_continuous(limits = c(-0.4, 1),
                     breaks = seq(-0.4, 0.8, 0.4)) +
  labs(x = "Autocorrelation, one month apart", y = "Shuffles")
```

{{% lectures/then %}}
Shuffling as a test, and what it takes for granted
{{% /lectures/then %}}
{{% /lectures/code %}}

## Three habits hidden in the order

What kinds of order can a series have? Here is a second set of real numbers: all
deaths in the United States, week by week, from 2014 to 2019.[^2] Each
number stands for tens of thousands of people.

Lay the six years on top of each other, so that each first week sits above the
other first weeks. This is a **seasonal plot**.

<figure id="fig-season">
<img src="figures/fig-season-1.svg" alt="Six lines of weekly deaths over weeks 1 to 53, one for each year from 2014 to 2019. All are high in the first weeks and the last, and lowest around weeks 28 to 35, near 47,000 to 51,000. The line for 2019 lies mostly above the line for 2015 except in the early weeks. One grey line rises to about 67,500 in the second week." loading="lazy">
<figcaption>Figure 4: Deaths in the United States, one line a year. Every year dips in summer, and 2019 runs mostly above 2015.</figcaption>
</figure>

The first habit in <a href="#fig-season" class="quarto-xref">Figure 4</a> is the **season**: a rise and fall tied to the
calendar, which returns after a fixed time. In all six years the lowest week fell
between late July and the end of August, and the highest between late December
and early March. Some winters are much worse than others, as early 2018 shows.

The second is the **trend**: a slow drift that goes on beneath the seasons. An
average week had 50,500 deaths in 2014 and
54,700 in 2019.

The autocorrelation feels the season too. Half a year apart it is
−0.51, winter set against summer. A year apart it climbs back to
0.68.

The third habit is the **cycle**: rises and falls with no fixed
length.[^3] Go back to the dengue waves.

Add up each year, and 2016, 2019, 2022 and
2024 stand above the years beside them. The gaps are
3, 3 and 2
years, and the heights differ greatly. Nothing in the calendar sets them. Dengue
also has a season, which
[Who, Where, When](/lectures/community-epidemiology/description/) draws, so one line carries
a season and longer waves at once. Ten years show only a few waves. From inside
one, a rise of several years can pass for a trend.

{{% lectures/code %}}

``` r
weekly <- read.csv("../../data/weekly-deaths.csv")
weekly <- subset(weekly, year <= 2019)
weekly$ending <- as.Date(weekly$ending)
nrow(weekly)
```

    [1] 313

``` r
average_week <- tapply(weekly$all, weekly$year, mean)
round(average_week)
```

     2014  2015  2016  2017  2018  2019 
    50480 51958 52473 53932 54462 54730 

``` r
top <- sapply(split(weekly, weekly$year),
  function(y) format(y$ending[which.max(y$all)]))
bottom <- sapply(split(weekly, weekly$year),
  function(y) format(y$ending[which.min(y$all)]))
top
```

            2014         2015         2016         2017         2018         2019 
    "2015-01-03" "2015-01-10" "2016-12-31" "2017-12-30" "2018-01-13" "2019-03-09" 

``` r
bottom
```

            2014         2015         2016         2017         2018         2019 
    "2014-08-30" "2015-08-15" "2016-07-23" "2017-07-29" "2018-07-28" "2019-08-24" 

``` r
r_week <- acf(weekly$all, lag.max = 52, plot = FALSE)$acf[-1]
round(c(one = r_week[1], half = r_week[26], year = r_week[52]), 2)
```

      one  half  year 
     0.96 -0.51  0.68 

``` r
weekly$kind <- ifelse(weekly$year %in% c(2015, 2019),
  as.character(weekly$year), "other years")
weekly$kind <- factor(weekly$kind,
  levels = c("2015", "2019", "other years"))
ggplot(weekly, aes(week, all / 1000, group = year,
    colour = kind, linetype = kind, linewidth = kind)) +
  geom_line() +
  scale_colour_manual(NULL,
    values = c("#0f7981", "#8a4b00", "#b0b4b8")) +
  scale_linetype_manual(NULL,
    values = c("longdash", "solid", "solid")) +
  scale_linewidth_manual(NULL, values = c(0.9, 0.9, 0.6)) +
  scale_x_continuous(breaks = c(1, 13, 26, 39, 52)) +
  labs(x = "Week of the year",
       y = "Deaths a week (thousands)")
```

``` r
yearly <- tapply(dengue$cases, dengue$year, sum, na.rm = TRUE)
yearly
```

      2015   2016   2017   2018   2019   2020   2021   2022   2023   2024 
    129689 172055  68364  65591 138126 105560  73518 143266 114720 256948 

``` r
# years with more cases than the year before and the year after
higher <- diff(yearly) > 0
peak <- c(FALSE, higher) & c(!higher, TRUE)
peaks <- as.integer(names(yearly)[peak])
peaks
```

    [1] 2016 2019 2022 2024

``` r
diff(peaks)
```

    [1] 3 3 2

{{% /lectures/code %}}

## The calendar plays tricks

The order is in the dates, and our calendar is an untidy ruler. February has 28
or 29 days and March 31, and sometimes that decides which month looks worse.

{{% lectures/walkthrough id="2" %}}
Was March 2018 worse than February?
<!--slot-->

1.  Take the two counts. February 2018 had 5,061 reported cases
    and March had 5,212.

2.  Divide each by the days in the month.

    February: 5,061 / 28 = 180.8

    March: 5,212 / 31 = 168.1

{{% lectures/result %}}

March had more cases, yet February had more cases a day. Dengue was not rising
from February to March. March is only longer.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
two_months <- monthly[month %in%
  as.Date(c("2018-02-01", "2018-03-01"))]
two_months
```

    [1] 5061 5212

``` r
round(two_months / c(28, 31), 1)
```

    [1] 180.8 168.1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Weeks fit months even worse. File each week of deaths under the month in which
it ends, and every month gets four weeks or five.

<figure id="fig-weeks">
<img src="figures/fig-weeks-1.svg" alt="Two time plots of US deaths by month, 2014 to 2019. In the upper one, the total of each month, the months with five weeks stick out as sharp spikes, about a quarter higher than their neighbours. In the lower one, the average week of each month, the spikes are gone and a smooth winter peak and summer low remain, drifting upwards." loading="lazy">
<figcaption>Figure 5: Monthly totals jump whenever a month holds five weeks (triangles). The average week of each month does not.</figcaption>
</figure>

In the upper panel of <a href="#fig-weeks" class="quarto-xref">Figure 5</a> a five-week month has on average
24% more deaths than a
four-week one. The jump comes from the filing alone.

Years can do it too: a year of weekly reports has 52 weeks, and now and then 53.
Here 2014 has 53. Its total was only
1.0% below that of 2015,
while its average week was
2.8% below.
The extra week hides most of the gap.

Holidays bend a series too, when being counted needs an open clinic or office.
Some move about the calendar, as Easter and Eid al-Fitr do. Our deaths are filed
by the week in which people died, so late paperwork does not shift them.

A slower trap: a country gains people every year, so a count can rise while each
person's risk stays put. A **rate** divides the count by the number of people.

Take 2015 and 2019, years of 52 weeks each. The count of deaths rose by
5.3% and the rate per 100,000
people by only 2.7%, from
840 to 862.[^4] About half of the rise came with
more people. These numbers do not explain the rest; an older population is one
thing to check.

{{% lectures/code %}}

``` r
weekly$month <- as.Date(format(weekly$ending, "%Y-%m-01"))
by_month <- aggregate(all ~ month, weekly, sum)
by_month$weeks <- as.vector(table(weekly$month))
by_month$a_week <- by_month$all / by_month$weeks
table(by_month$weeks)
```

     4  5 
    47 25 

``` r
round(tapply(by_month$all, by_month$weeks, mean))
```

         4      5 
    212736 263586 

``` r
round(tapply(by_month$a_week, by_month$weeks, mean))
```

        4     5 
    53184 52717 

``` r
kinds <- c("Total of the month", "Average week of the month")
both <- data.frame(
  month = rep(by_month$month, 2),
  deaths = c(by_month$all, by_month$a_week) / 1000,
  weeks = factor(rep(by_month$weeks, 2)),
  what = factor(rep(kinds, each = nrow(by_month)),
                levels = kinds))
ggplot(both, aes(month, deaths)) +
  geom_line(colour = "#80868d", linewidth = 0.5) +
  geom_point(aes(shape = weeks, colour = weeks), size = 2) +
  facet_wrap(~what, ncol = 1, scales = "free_y") +
  scale_shape_manual("Weeks in the month", values = c(16, 17)) +
  scale_colour_manual("Weeks in the month",
    values = c("#0f7981", "#8a4b00")) +
  labs(x = NULL, y = "Deaths (thousands)")
```

``` r
totals <- tapply(weekly$all, weekly$year, sum)
table(weekly$year)
```

    2014 2015 2016 2017 2018 2019 
      53   52   52   52   52   52 

``` r
# how far 2014 lies below 2015, in per cent
round(100 * (1 - totals[["2014"]] / totals[["2015"]]), 1)
```

    [1] 1

``` r
week_2014 <- average_week[["2014"]]
round(100 * (1 - week_2014 / average_week[["2015"]]), 1)
```

    [1] 2.8

``` r
# mid-year population of the United States, World Bank
people <- c("2015" = 321815121, "2019" = 330226227)
deaths <- totals[names(people)]
rate <- deaths / people * 100000
round(rate, 1)
```

     2015  2019 
    839.5 861.8 

``` r
round(100 * (c(count = deaths[[2]] / deaths[[1]],
  rate = rate[[2]] / rate[[1]]) - 1), 1)
```

    count  rate 
      5.3   2.7 

{{% /lectures/code %}}

## A blank is not a zero

Now the two empty months. Dengue did not stop; the source has no figure. There
are two tempting ways to tidy this up, and both do damage.

The first is to let the computer skip blanks as it adds up the provinces. The
total of nothing is zero, so both months silently become months without dengue.

The second is to delete the empty lines. Then January 2016 and March 2016 pose
as neighbours, and everything after them slides up. Line
109 of the sheet should be January 2024, with
26,945 cases. After deleting, it holds March 2024, with
32,292. A program that counts twelve lines to a year now puts
every later season in the wrong place.

Blanks also spoil sums. The yearly totals for 2016 and 2020 are each a month
short.

So keep the line and leave it empty. A series with one entry for every step of
the same length is called **regular**, as our months and weeks are, near enough.
A patient's blood pressure, taken whenever they happen to come in, is
**irregular**. There "one step back" may mean a week or a year, and order without
dates is not enough.

{{% lectures/deeper %}}
Dates, gaps and 53 weeks: before you compute anything
<!--slot-->

Build the calendar first and hang the counts on it. `aggregate` with a formula
drops the blank rows without a word, and `merge` with the full calendar brings
them back as blanks.

`have` has 118 rows and `full` has 120. Sort by date
before using anything that looks back a step: `diff`, `acf`, `lag` and moving
averages all trust the row order.

For monthly counts, divide by `days` when a difference of a few per cent would
matter. For weekly data, keep the date on which each week ends. A year holds a
little more than 52 weeks, so some years get a 53rd, and "week 10" does not
fall on the same day every year. A `ts` object with `frequency = 52` will slowly
slip; `frequency = 365.25 / 7` does not count in whole weeks. Check what your
method assumes.

For irregular data, work with the time between observations. Filling a regular
grid by copying the last value forward invents data and tends to raise the
autocorrelation.

{{% lectures/code %}}

``` r
calendar <- data.frame(year = rep(2015:2024, each = 12),
  month = rep(1:12, 10))
have <- aggregate(cases ~ year + month, data = dengue, sum)
full <- merge(calendar, have, all.x = TRUE)
full <- full[order(full$year, full$month), ] # order matters
c(rows_without = nrow(have), rows_full = nrow(full))
```

    rows_without    rows_full 
             118          120 

``` r
series <- ts(full$cases, start = c(2015, 1), frequency = 12)
```

``` r
first <- seq(as.Date("2015-01-01"), by = "month",
  length.out = 121)
days <- as.integer(diff(first))
a_day <- full$cases / days
table(diff(weekly$ending)) # every step is 7 days
```

      7 
    312 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# skipping the blanks while adding turns them into zeros
zeroed <- as.vector(tapply(dengue$cases,
  list(dengue$month, dengue$year), sum, na.rm = TRUE))
zeroed[is.na(monthly)]
```

    [1] 0 0

``` r
# deleting the empty lines moves every later month up
january24 <- which(month == as.Date("2024-01-01"))
c(true = monthly[january24], after_deleting = pile[january24])
```

              true after_deleting 
             26945          32292 

``` r
format(month[!is.na(monthly)][january24])
```

    [1] "2024-03-01"

{{% lectures/then %}}
Dates, gaps and 53 weeks: before you compute anything
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the officer gets back

The officer sorts the sheet by date again, and you can say what was at stake.
Shuffling keeps everything about *how much*: the total, the mean, the median,
the spread. It destroys everything about *when*: that neighbouring months are
alike, that the calendar brings a season, that the level drifts, and that large
waves come and go.

So look at a time series in order first: against time, one year on top of
another, and against its own past. Check the calendar and the blanks before
believing any of it.[^5] A forecast leans on that order, as
[Same as Last Year?](/lectures/statistics/time/) shows.[^6]

A trend, a season and longer waves can sit on top of one another in a single
line. A count that rises in December may be any of them. Can we pull them apart?
That is the business of
[Three Things in One Line](/lectures/time-series/decomposition/).

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0).

[^2]: National Center for Health Statistics. Weekly counts of deaths by
    state and select causes, 2014-2019, final counts by the week in which the
    deaths occurred. Public domain,
    <https://data.cdc.gov/d/3yf8-kanr>.

[^3]: Hyndman, R. J., & Athanasopoulos, G. (2021). *Forecasting: Principles
    and Practice* (3rd ed.). OTexts. Chapter 2 draws the same three patterns and
    the plots used here: <https://otexts.com/fpp3/>.

[^4]: World Bank, World Development Indicators, total population of the
    United States, as fetched in December 2026 (CC BY 4.0),
    <https://data.worldbank.org/indicator/SP.POP.TOTL?locations=US>.

[^5]: Bhaskaran, K., Gasparrini, A., Hajat, S., Smeeth, L., &
    Armstrong, B. (2013). Time series regression studies in environmental
    epidemiology. *International Journal of Epidemiology*, 42(4), 1187-1195.
    <https://doi.org/10.1093/ije/dyt092>. Their analysis, too, begins by
    describing the series.

[^6]: For a wide survey of the field, to dip into rather than read through:
    Petropoulos, F., et al. (2022). Forecasting: theory and practice.
    *International Journal of Forecasting*, 38(3), 705-871.
    <https://doi.org/10.1016/j.ijforecast.2021.11.001>
