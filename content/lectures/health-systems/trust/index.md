---
title: The Forecast and the Facts
description: >-
  Should a minister believe a model? We test our own simulated district, fit a
  toy village to real measles, and set the forecast for Scotland's minimum price
  of alcohol beside what was later observed.
date: 2024-12-07T00:00:00.000Z
weight: 180
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/trust/
  - /lectures/health-system/trust/slide/
params:
  kind: lecture
---


"The model says," begins the adviser, who is writing to the minister, "that
visits are best."

"Which one?" asks the doctor.

We have built
[a bath](/lectures/health-systems/stocks/),
[a morning queue](/lectures/health-systems/queues/),
[twenty thousand lives](/lectures/health-systems/microsimulation/) and
[a village of 1861](/lectures/health-systems/agents/). The last one looked so
real that it was tempting to quote.

"The one with the twenty thousand lives."

"Checked by whom? And with how much does a visit lower blood pressure?"

That model follows the adults of our district, who are **simulated**: made by a
computer. Its prices are invented, its death rates and some effects real.
So what is "the model says" worth?

## Built right, or built for this

A road map without a single misprint is still the wrong map for somebody on
foot. Models have the same two ways to fail.

First, does the program do what we meant it to do? We can ask it questions
whose answers we already know.

{{% lectures/walkthrough id="1" %}}
Is our model built as we drew it?
<!--slot-->

1.  Tell the model that people eat no less salt at all. Nobody should be saved.
    In ten runs it avoids this many deaths.

    0, 0, 0, 0, 0, 0, 0, 0, 0, 0

2.  Now let them eat 2 grams less a day instead of 1. With the same luck for
    everybody, no run may do worse.

    10 of 10 runs do at least as well

{{% lectures/result %}}

The model passes both tests. That shows two mistakes are absent, not that all
are.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# loads the simulated district and the course's model
source("../files/policy.R", chdir = TRUE)
with_setting <- function(name, value) {
  s <- settings
  s[[name]] <- value
  s
}
# deaths avoided in ten runs, each with other luck
ten_runs <- function(option, s = settings)
  sapply(1:10, function(k) try_option(option, s, k)$deaths)
```

``` r
salt_none <- ten_runs("salt", with_setting("grams", 0))
salt_one <- ten_runs("salt")
salt_two <- ten_runs("salt", with_setting("grams", 2))
rbind(salt_none, salt_one, salt_two)
```

              [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8] [,9] [,10]
    salt_none    0    0    0    0    0    0    0    0    0     0
    salt_one    45   38   34   29   45   33   47   39   34    35
    salt_two    88   80   67   66   89   72   88   70   71    76

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

As the last chapter said, checking that the program does what we meant is
**verification**: was it built right?

The other question is whether the right thing was built for what we ask. That
is **validation**. A task force of modellers in health lists ways to test
it.[^1] In plain words:

{{% lectures/table %}}
<div class="table-scroll">

| Ask                                             | Its name            |
|:------------------------------------------------|:--------------------|
| Do people who know the place believe its parts? | face validity       |
| Do other models of the problem agree?           | cross validity      |
| Does it agree with what happened?               | external validity   |
| Did it say so before it happened?               | predictive validity |

</div>
<!--slot-->
Four tests of a model against something outside it.
{{% /lectures/table %}}

The task force calls the last two the strongest. For our district we can run
neither: nothing will ever happen in it.

A model can also agree with numbers that were put into it. Without any policy,
ours loses about as many people in its first year as the real death rates it
was built from would predict. That proves little.

{{% lectures/code %}}

``` r
first_year <- sapply(1:10, function(k)
  sum(follow(seed = k) == 1, na.rm = TRUE))
rates <- table_of_life$m[findInterval(people$age, table_of_life$age)]
c(model = mean(first_year), rates = sum(1 - exp(-rates)))
```

       model    rates 
    180.7000 180.3963 

{{% /lectures/code %}}

## Turn the knobs until it fits

Some numbers in a model nobody has measured. How often does a child with
measles pass it to another at home? One remedy is to try values until the model
looks like something that did happen. This is **calibration**.

[The last chapter](/lectures/health-systems/agents/) built a **simulated** copy
of the children of Hagelloch, a village in Germany where measles went through in
1861. Their families, school classes and first days of illness are real.[^2]
A sick child could pass measles on at home, in class or anywhere in the village,
with three daily chances. That chapter chose them and left the fitting to us. We
keep its rules, try five values of each chance, and run every combination.

Which is best?

{{% lectures/walkthrough id="2" %}}
How far is the best setting from the record?
<!--slot-->

1.  Count the real children falling ill in each of eight weeks from 30 October.

    2, 6, 6, 50, 74, 38, 11, 0

2.  Do the same for the model, as the average of its 20 runs.

    1, 7, 19, 35, 67, 36, 10, 2

3.  Take the difference in each week, ignoring which is larger.

    1, 1, 13, 15, 7, 2, 1, 2

4.  Add them and divide by the eight weeks.

    42 / 8 =
    5.2 children a week

{{% lectures/result %}}

At its best the model misses by about 5 children a week.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The last chapter's choice misses by 18 a week, for its
wave comes two weeks early. The winner is not alone. Of 125
settings, 12 come within 2 children a week of it. <a href="#fig-fit" class="quarto-xref">Figure 1</a> shows
the winner, the choice and two other good fits.

<figure id="fig-fit">
<img src="figures/fig-fit-1.svg" alt="Grey bars for the real cases by week: 2, 6, 6, 50, 74, 38, 11, 0. Three fitted lines rise late, roughly with the bars, and lie close together, though in them 12, 9 and 41 in 100 children caught measles at home. A fourth line, the chances of the last chapter, peaks two weeks before the bars do." loading="lazy">
<figcaption>Figure 1: Children falling ill each week: the real record of 1861 as bars, our simulated village as lines, with the last chapter’s chances and with three that fit better. The key says how many in 100 caught measles at home.</figcaption>
</figure>

The curve cannot tell where the children caught it. Among the good fits, between
9 and 41 in 100 did so at home.

Does that matter for a decision? The last chapter closed the classes once five
children were ill, and the most children ill at once fell by nearly half. In
every good fit, closing still spares hardly any child. How far it lowers that
worst day is another matter.

{{% lectures/keynumber %}}
5 to 27 in 100
<!--slot-->

how much lower the worst day is with the classes closed, in settings that fit
the record about equally well.

{{% /lectures/keynumber %}}

A calibrated model agrees with the past, perhaps for the wrong reason. So ask it
something it was not tuned to. In the record, 26 of the
30 children of the first school class fell ill
in the fourth week. None of the good settings gets beyond
9. Something about that class is not in our
model.

{{% lectures/deeper %}}
Closing the classes, and what we did not fit
<!--slot-->

In the good fits closing spares between 0.1 and
2.2 children of 188. These are averages of
20 runs, of this model. One built with other rules need not agree.

Some good settings sit at the edge of the values we tried, so a wider grid
would add more of them. We kept the last chapter's days of infection and illness
and its one first child, and fitted none of them. Statisticians who studied this
outbreak in full also used where each house stood, and compared models with and
without house, class and distance.[^3] Calibration methods are often reported
thinly: a review of cancer models found that of the articles that described
theirs, only about half said how they judged the fit.[^4]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
measles <- read.csv("../../data/measles.csv")   # real
onset <- as.Date(measles$prodrome)
day <- as.integer(onset - min(onset))           # 0 is 30 October
n <- nrow(measles)
home <- as.integer(factor(measles$family))
form <- as.integer(factor(measles$class))
at_school <- measles$class != "preschool"
first_ill <- which.min(day)

runs <- 20
set.seed(1861)
luck <- array(runif(n * runs * 150), c(n, runs, 150))

# The rules of the last chapter. Chances are per day, from one
# ill child to one well child. A child is ill and catching for
# six days, from the eighth day after infection.
village_run <- function(p_home, p_class, p_village,
                        days = 56, close_at = Inf) {
  ill <- matrix(NA_real_, n, runs)   # day each child falls ill
  ill[first_ill, ] <- 0
  closed <- logical(runs)
  from <- c(home = 0, class = 0, village = 0)
  for (t in seq_len(days) - 1) {
    sick <- !is.na(ill) & t >= ill & t < ill + 6
    closed <- closed | colSums(sick) >= close_at
    a <- -log(1 - p_home) * rowsum(sick + 0, home)[home, ]
    b <- -log(1 - p_class) * rowsum(sick + 0, form)[form, ] *
      (at_school & rep(!closed, each = n))
    g <- -log(1 - p_village) * rep(colSums(sick), each = n)
    push <- a + b + g
    new <- is.na(ill) & luck[, , t + 1] < 1 - exp(-push)
    ill[new] <- t + 8
    from <- from + c(sum((a / push)[new]), sum((b / push)[new]),
                     sum((g / push)[new]))
  }
  list(ill = ill, from = from / sum(from))
}
weekly <- function(x)
  tabulate(x[!is.na(x) & x < 56] %/% 7 + 1, 8)
```

``` r
real <- weekly(day)
grid <- expand.grid(
  p_home = c(0.05, 0.1, 0.25, 0.4, 0.6),
  p_class = c(0.005, 0.01, 0.02, 0.05, 0.1),
  p_village = c(0.0004, 0.0008, 0.0016, 0.003, 0.005))
curves <- matrix(0, nrow(grid), 8)
for (i in seq_len(nrow(grid))) {
  r <- village_run(grid$p_home[i], grid$p_class[i],
                   grid$p_village[i])
  curves[i, ] <- round(weekly(r$ill) / runs)
  grid$gap[i] <- mean(abs(curves[i, ] - real))
  grid$home[i] <- round(100 * r$from[["home"]])
  # first class, ill in the fourth week
  first <- r$ill[measles$class == "first", ]
  grid$week4[i] <- sum(first >= 21 & first < 28, na.rm = TRUE) / runs
}
good <- which(grid$gap <= min(grid$gap) + 2)
best <- which.min(grid$gap)
least <- good[which.min(grid$home[good])]
most <- good[which.max(grid$home[good])]
# the chances the last chapter chose
chosen <- which(grid$p_home == 0.25 & grid$p_class == 0.05 &
                  grid$p_village == 0.0008)
grid[c(good, chosen), ]
```

        p_home p_class p_village    gap home week4
    58    0.25   0.010    0.0016  7.250   36  4.60
    59    0.40   0.010    0.0016  6.125   40  5.05
    60    0.60   0.010    0.0016  5.875   41  5.25
    80    0.60   0.005    0.0030  6.750   36  5.20
    81    0.05   0.010    0.0030  5.250   12  5.55
    82    0.10   0.010    0.0030  5.250   19  5.95
    83    0.25   0.010    0.0030  5.750   28  7.25
    84    0.40   0.010    0.0030  6.125   31  7.70
    85    0.60   0.010    0.0030  6.750   33  8.30
    101   0.05   0.005    0.0050  5.750    9  7.15
    102   0.10   0.005    0.0050  6.125   15  7.55
    103   0.25   0.005    0.0050  7.000   23  8.45
    43    0.25   0.050    0.0008 18.375   39 14.55

``` r
library(ggplot2)
picked <- c(best, least, most, chosen)
tags <- paste0(c("Closest: ", "Least at home: ", "Most at home: ",
                 "Last chapter's choice: "),
               grid$home[picked], " in 100")
lines <- data.frame(
  week = rep(1:8, 4),
  ill = as.vector(t(curves[picked, ])),
  setting = factor(rep(tags, each = 8), tags))
ggplot(lines, aes(week, ill)) +
  geom_col(data = data.frame(week = 1:8, ill = real),
           fill = "#d5d8dc") +
  geom_line(aes(colour = setting, linetype = setting),
            linewidth = 0.9) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00", "#161c26",
                                 "#7a3b8f")) +
  scale_linetype_manual(values = c("solid", "dashed", "dotdash",
                                   "dotted")) +
  scale_x_continuous(breaks = 1:8) +
  labs(x = "Week, from 30 October 1861", y = "Children falling ill",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "bottom",
        legend.key.width = unit(2.6, "lines")) +
  guides(colour = guide_legend(ncol = 1),
         linetype = guide_legend(ncol = 1))
```

``` r
# children ill on each day, one row a run
ill_by_day <- function(ill)
  sapply(0:149, function(t)
    colSums(t >= ill & t < ill + 6, na.rm = TRUE))
close_classes <- function(i) {
  p <- grid[i, ]
  open <- village_run(p$p_home, p$p_class, p$p_village, 150)$ill
  shut <- village_run(p$p_home, p$p_class, p$p_village, 150,
                      close_at = 5)$ill
  worst <- function(ill) mean(apply(ill_by_day(ill), 1, max))
  c(fewer = mean(colSums(!is.na(open)) - colSums(!is.na(shut))),
    lower = 100 * (1 - worst(shut) / worst(open)))
}
closing <- sapply(good, close_classes)
round(t(apply(closing, 1, range)), 1)
```

          [,1] [,2]
    fewer  0.1  2.2
    lower  4.8 27.2

``` r
round(close_classes(chosen), 1)
```

    fewer lower 
     11.4  44.2 

{{% /lectures/code %}}

## A forecast with a date on it

Our district will never answer back. Scotland did. From 1 May 2018 a unit of
alcohol, 10 millilitres, could not be sold there below 50 pence. Before the
price began, the University of Sheffield forecast its effects for the Scottish
government, with a model running from prices to drinking to disease.

"The model says 5.7% less drinking," the adviser recalls.

"Which one?" says the doctor again. That was the forecast of 2012.[^5] A
rebuilt model in 2016 said 3.5% less.[^6] We test the later one.

Afterwards Public Health Scotland compared the alcohol sold over three years
with sales in England and Wales.[^7] A study in *The Lancet* compared deaths
caused **only** by alcohol with those in England, up to the end of
2020.[^8]

<figure id="fig-forecast">
<img src="figures/fig-forecast-1.svg" alt="Two panels. Less alcohol: forecast 3.5 per cent, observed 3.0 per cent with a range from 1.8 to 4.2. Deaths avoided a year: forecast 58 in year 1, 93 in year 5 and 121 in year 20; observed 156 with a range from 69 to 243." loading="lazy">
<figcaption>Figure 2: Real published figures: the 2016 forecast as circles, what was later estimated from observation as triangles with their plausible ranges. The two sides do not count the same deaths over the same time.</figcaption>
</figure>

Before comparing, look at what each number counts.

{{% lectures/table %}}
<div class="table-scroll">

|  | Forecast | Observed |
|:-----------------------|:-----------------------|:-----------------------|
| Drinking | what people say they drink | what is sold |
| Deaths | all in which alcohol plays a part | only those it alone causes |
| Time, for deaths | years 1 to 20, data of 2014 | May 2018 to December 2020 |
| Without the price | computed by the model | England stands in |

</div>
<!--slot-->
Not the same thing, on any line.
{{% /lectures/table %}}

The observation is no bare fact either, since it needs a guess of Scotland
without the price. The last ten of its months fall in the pandemic.
Stopping before the pandemic, the study's authors found much the same fall in
deaths. Pretending that the price had started six months early, they found
little.

On drinking the forecast was near: 3.0% was observed, plausibly 1.8 to 4.2%. On
deaths it was far too low, figure against figure: 156 fewer a year, against 58
forecast for the first year and 93 for the fifth. The observed range is wide,
69 to 243, and its low end is not far from the forecast.

Why? These are possible explanations, not findings. The heaviest drinkers may
have cut down more than the model assumed. Deaths may follow drinking faster
than its delays allow. The observed figure may be too high, by chance or because
England is an imperfect stand-in. The counting does not explain it: the
forecast's list of deaths is the longer one.

{{% lectures/code %}}

``` r
drink <- "Alcohol: % less"
dead <- "Deaths avoided a year"
facts <- data.frame(
  panel = factor(rep(c(drink, dead), c(2, 4)), c(drink, dead)),
  row = c("Forecast", "Observed", "Forecast, year 1",
          "Forecast, year 5", "Forecast, year 20", "Observed"),
  value = c(3.5, 3.0, 58, 93, 121, 156),
  low = c(NA, 1.8, NA, NA, NA, 69),
  high = c(NA, 4.2, NA, NA, NA, 243))
facts$shown <- c("3.5", "3.0", "58", "93", "121", "156")
facts$kind <- ifelse(is.na(facts$low), "forecast", "observed")
facts$row <- factor(facts$row, rev(unique(facts$row[c(3:6, 1)])))
ggplot(facts, aes(value, row, colour = kind, shape = kind)) +
  geom_segment(aes(x = low, xend = high, yend = row),
               data = subset(facts, !is.na(low)), linewidth = 1) +
  geom_point(size = 3.5) +
  geom_text(aes(label = shown), vjust = -1, show.legend = FALSE) +
  facet_wrap(~panel, ncol = 1, scales = "free") +
  scale_colour_manual(values = c(forecast = "#0f7981",
                                 observed = "#8a4b00")) +
  scale_x_continuous(limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.08))) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.8))) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## The raw numbers say it failed

The Office for National Statistics counts
deaths that alcohol alone causes, much the same kind as the study's.[^9]

<figure id="fig-raw">
<img src="figures/fig-raw-1.svg" alt="Two lines from 2001 to 2021. Scotland is high, near 28 in the early years, falls to about 18 in 2012 and ends near 22. England is much lower, near 9 to 11, and jumps to about 14 in 2020 and 2021. After the dotted line in 2018 both rise by 2020 and 2021." loading="lazy">
<figcaption>Figure 3: Real deaths caused only by alcohol, per 100,000 people, adjusted for age. The dotted line marks the start of the minimum price in Scotland.</figcaption>
</figure>

By 2021 Scotland's rate was higher than before the price. England, which had no
such price, had risen too, and by more.

{{% lectures/walkthrough id="3" %}}
What did Scotland do, set against England?
<!--slot-->

1.  Compare 2017, the last full year before, with 2020, the last year of the
    study. Scotland first.

    21.5 / 20.5 =
    1.05

2.  Now England.

    13 / 11.1 =
    1.17

3.  Divide one growth by the other.

    1.05 /
    1.17 =
    0.90

{{% lectures/result %}}

Scotland ended about 10% lower than if it had
grown as England did.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
rate <- function(where, when)
  scot$rate[scot$place == where & scot$year == when]
grown <- sapply(c("Scotland", "England"), function(p)
  rate(p, 2020) / rate(p, 2017))
relative <- grown[["Scotland"]] / grown[["England"]]
c(grown, relative = relative)
```

     Scotland   England  relative 
    1.0487805 1.1711712 0.8954972 

``` r
# the same sum from other starting years: % lower than England's path
other <- sapply(2015:2017, function(y)
  100 * (1 - (rate("Scotland", 2020) / rate("Scotland", y)) /
             (rate("England", 2020) / rate("England", y))))
round(setNames(other, 2015:2017))
```

    2015 2016 2017 
      13   18   10 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This sum is crude: start from 2016 and it says 18%. The study
used monthly figures from 2012, with trends and seasons. The method is told in
[A Rule and a Neighbour](/lectures/community-epidemiology/evaluation/) and [The Day the Law
Changed](/lectures/time-series/intervention/).

Critics have stronger points. They call the evaluation selective: its claim
about deaths rests on one study, others are passed over, and the evidence is
not conclusive.[^10] An outside statistician found the analysis "generally
okay" and still had doubts: it is not an experiment, and could so large a fall
show so soon, when many such deaths follow years of drinking?[^11]

{{% lectures/code %}}

``` r
scot <- read.csv("../files/scotland.csv")   # real
pair <- subset(scot, place != "Wales")
ggplot(pair, aes(year, rate, colour = place)) +
  geom_vline(xintercept = 2018.33, linetype = "dotted",
             colour = "#484d54") +
  geom_line(linewidth = 1) +
  geom_text(data = subset(pair, year == 2002),
            aes(label = place), vjust = -1) +
  annotate("text", x = 2018, y = 30, label = "price starts",
           hjust = 1, colour = "#484d54") +
  scale_colour_manual(values = c(Scotland = "#0f7981",
                                 England = "#8a4b00")) +
  scale_y_continuous(limits = c(0, 31)) +
  labs(x = "Year", y = "Deaths per 100,000") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
What did Scotland do, set against England?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Which way would it tip?

Back to our district. We cannot test it against events, but we can shake it.
Move one uncertain number across a believable range and watch the answer. This
is **sensitivity analysis**. The range for visits is what the trial behind them
left open. The other two we chose.

<figure id="fig-shake">
<img src="figures/fig-shake-1.svg" alt="Three horizontal bars. Free tablets, 7 to 11 mm Hg: 4 to 5 deaths avoided. Visits, 3.2 to 7.1 mm Hg: 36 to 81, with 59 at the value used. Less salt, 0.3 to 2 grams a day: 11 to 76, with 38 at the value used. The bars for visits and salt overlap widely." loading="lazy">
<figcaption>Figure 4: Deaths avoided in 20 years in the simulated district, one uncertain number moved from low to high. The point is the value we used. Means of 40 runs.</figcaption>
</figure>

Tablets stay at the bottom. Visits and salt overlap. If a visit lowers pressure
by 3.2 mm Hg, visits avoid about 36 deaths, and
salt already does as well with 1 gram less a day. If the food makers manage 2
grams, salt reaches 76. If they manage 0.3, it
falls to 11.

Visits also come out well partly because the sum charges nothing for finding
people never told, which means measuring in every house.

The bars are not all our doubt. We moved one number at a time, and whatever the
model leaves out does not move at all.

{{% lectures/deeper %}}
Sheffield had shaken its model too
<!--slot-->

The 2016 report reran its model with other assumptions, for the twentieth
year. Adjusting for drinking that surveys miss, or using another
estimate of how buyers answer prices, raised the fall in drinking from 3.5% to
4.5 or 4.8%, and the deaths avoided from 121 a year to 215 or 196. Removing any
protective effect of alcohol barely moved them: 117. One number travels further
than its range.

The evaluation also estimated deaths that alcohol only partly causes, 112 fewer
a year (2 to 222), and says that the two counts should not be added.

The bars average 40 runs. With the ten used to test the program, visits avoid
61 instead of 59: chance is one more
doubt, and the easiest to reduce.

{{% lectures/code %}}

``` r
ten <- mean(ten_runs("visits"))
round(ten)
```

    [1] 61

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
opt <- read.csv("../files/options.csv")
range_of <- function(o) unlist(opt[opt$option == o, c("low", "high")])
# 40 runs for each bar, as in the chapter that built the model
forty <- function(option, s = settings)
  mean(sapply(1:40, function(k) try_option(option, s, k)$deaths))
shake <- function(option, name, values)
  sapply(values, function(v) forty(option, with_setting(name, v)))
tablets <- shake("tablets", "tablet",
  c(range_of("tablets")[1], 9, range_of("tablets")[2]))
visits <- shake("visits", "visit",
  c(range_of("visits")[1], 5.2, range_of("visits")[2]))
salt <- shake("salt", "grams", c(0.3, 1, 2))
bars <- rbind(tablets, visits, salt)
colnames(bars) <- c("low", "used", "high")
round(bars, 1)
```

             low used high
    tablets  3.6  4.3  5.1
    visits  35.7 58.7 80.8
    salt    10.9 38.0 76.2

``` r
tags <- c("Free tablets\n7 to 11 mm Hg",
          "Visits\n3.2 to 7.1 mm Hg",
          "Less salt\n0.3 to 2 g a day")
sway <- data.frame(option = factor(tags, rev(tags)), bars)
ggplot(sway, aes(y = option)) +
  geom_segment(aes(x = low, xend = high, yend = option),
               linewidth = 7, colour = "#0f7981") +
  geom_point(aes(x = used), size = 3, colour = "#ffffff") +
  geom_text(aes(x = low - 2.5, label = round(low)), hjust = 1) +
  geom_text(aes(x = high + 2.5, label = round(high)), hjust = 0) +
  scale_x_continuous(limits = c(-8, 95), breaks = 0:3 * 25) +
  labs(x = "Deaths avoided in 20 years", y = NULL)
```

{{% lectures/then %}}
Sheffield had shaken its model too
{{% /lectures/then %}}
{{% /lectures/code %}}

## A passport for a model

No model arrives with proof. It can arrive with papers. These ten questions
need no mathematics.

1.  What question was it built to answer?
2.  Who built it, who paid, and can others read it?
3.  What is in it, and what was left out?
4.  How was it checked for mistakes?
5.  Do people who know the place believe its parts?
6.  Which numbers were measured, borrowed or guessed?
7.  Which were tuned until it fitted, and do other values fit as well?
8.  Has it ever said something before it happened?
9.  Which assumption, changed within reason, changes the answer?
10. Who will check it against what happens, and when?

Ours fails number 8, and at number 10 the answer is nobody. Its code can be
read in [the chapter that built it](/lectures/health-systems/microsimulation/),
which answers part of number 2. Forecasts that are made again and again can
also be scored, as in [Keeping Score](/lectures/time-series/scoring/).

A model can also be held up as a shield: not my choice, the model's. A group of
scholars put the rule for both sides: modellers must not project more certainty
than their models deserve, and politicians must not be allowed to "offload
accountability to models of their choosing".[^12]

{{% lectures/takeaway %}}

A model is an argument that can be inspected. Believe it as far as its passport
goes, and keep the choice your own.

{{% /lectures/takeaway %}}

The adviser rewrites the letter. "In our simulation, with invented prices,
visits put off the most deaths, if finding people costs nothing. If a visit does
little and the food makers do much, less salt wins. Nobody has tested this
against events."

"Longer," says the director.

"Truer," says the doctor. "Which future have you assumed?"

No passport answers that. We know how far to trust the model. The future still
will not sign anything. What to choose all the same is the subject of
[Good Enough in Every Future](/lectures/health-systems/robust/).

[^1]: Eddy DM, Hollingworth W, Caro JJ, Tsevat J, McDonald KM, Wong JB
    (2012). Model transparency and validation: a report of the ISPOR-SMDM
    Modeling Good Research Practices Task Force-7. *Value in Health*, 15(6),
    843-850. <https://doi.org/10.1016/j.jval.2012.04.012>

[^2]: Pfeilsticker A (1863) and Oesterle H (1992), doctoral theses,
    University of Tübingen, as the data set `measles_hagelloch_1861` of the R
    package `outbreaks`. That the 188 were all the children who could catch
    measles is from Groendyke C, Welch D, Hunter DR (2012), *Biometrics*,
    68(3), 755-765. <https://doi.org/10.1111/j.1541-0420.2012.01748.x>

[^3]: Neal PJ, Roberts GO (2004). Statistical inference and model selection
    for the 1861 Hagelloch measles epidemic. *Biostatistics*, 5(2), 249-261.
    <https://doi.org/10.1093/biostatistics/5.2.249>

[^4]: Stout NK, Knudsen AB, Kong CY, McMahon PM, Gazelle GS (2009).
    Calibration methods used in cancer simulation models and suggested reporting
    guidelines. *PharmacoEconomics*, 27(7), 533-545.
    <https://doi.org/10.2165/11314830-000000000-00000>

[^5]: Scottish Parliament Information Centre (12 April 2024). *The Alcohol
    (Minimum Pricing) (Scotland) Act 2012 (Continuation) Order 2024*, SB 24-17.
    <https://www.parliament.scot/chamber-and-committees/research-prepared-for-parliament/research-briefings/2024/4/12/2417>

[^6]: Angus C, Holmes J, Pryce R, Meier P, Brennan A (2016).
    *Model-based appraisal of the comparative impact of Minimum Unit Pricing and
    taxation policies in Scotland*. University of Sheffield.
    <https://www.sheffield.ac.uk/media/10380/download>

[^7]: Public Health Scotland (June 2023). *Evaluating the impact of minimum
    unit pricing for alcohol in Scotland: final report*.
    <https://publichealthscotland.scot/media/20366/evaluating-the-impact-of-minimum-unit-pricing-for-alcohol-in-scotland-final-report.pdf>

[^8]: Wyper GMA, Mackay DF, Fraser C, Lewsey J, Robinson M, Beeston C,
    Giles L (2023). Evaluating the impact of alcohol minimum unit pricing on
    deaths and hospitalisations in Scotland: a controlled interrupted time
    series study. *Lancet*, 401(10385), 1361-1370.
    <https://doi.org/10.1016/S0140-6736(23)00497-X>

[^9]: Office for National Statistics. *Alcohol-specific deaths in the UK*,
    registrations to 2021, Open Government Licence v3.0.
    <https://www.ons.gov.uk/peoplepopulationandcommunity/healthandsocialcare/causesofdeath/datasets/alcoholspecificdeathsintheukmaindataset>

[^10]: Scottish Parliament Information Centre, SB 24-17, as above, which
    reports these criticisms by those opposed to the policy.

[^11]: Science Media Centre (21 March 2023). Expert reaction to a study of
    alcohol-related deaths and hospitalisations in Scotland: comment by
    Professor Kevin McConway.
    <https://www.sciencemediacentre.org/expert-reaction-to-study-looking-at-alcohol-related-deaths-and-hospitalisations-in-scotland-since-the-minimum-unit-pricing-for-alcohol-policy-was-brought-in/>

[^12]: Saltelli A, Bammer G, Bruno I and others (2020). Five ways to
    ensure that models serve society: a manifesto. *Nature*, 582, 482-484.
    <https://doi.org/10.1038/d41586-020-01812-9>
