---
title: The Shape of Danger
description: >-
  A survival curve that flattens seems to say that the worst is over. We turn
  curves into rates of danger, meet a lifetime shaped like a bathtub, and see
  why a group can grow safer while nobody in it does.
date: 2021-09-25T00:00:00.000Z
weight: 40
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/hazard/
  - /lectures/survival/hazard/slide/
params:
  kind: lecture
---


"When a patient has got through the first stretch," says the doctor, "I tell
them that the worst is behind them." It is kindly meant.

"Is it?" asks the statistician.

[Two Curves, One Question](/lectures/survival-analysis/logrank/) asked whether two
survival curves differ. A curve says how many are left. The doctor's sentence is
about how dangerous it is *now*, for somebody who is still here.

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
# the cohort, as every chapter that uses it starts
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$years <- cohort$months / 12 # time watched
# a lung cancer trial of the US Veterans' Administration
c(cohort = nrow(cohort), died = sum(cohort$died))
```

    cohort   died 
      9218   1712 

``` r
c(trial = nrow(veteran), died = sum(veteran$status))
```

    trial  died 
      137   128 

{{% /lectures/code %}}

## A flat curve is not a safe one

We borrow 137 patients with lung cancer from an old trial of
the US Veterans' Administration, long used for teaching. By the end of its file
128 had died. We put its two treatment groups together
and ask only when people died.

The obvious way to find the dangerous time is to look where the curve falls
fastest. We cut the first year into quarters of 90 days and read the fall in
each.

{{% lectures/table %}}
<div class="table-scroll">

| Quarter | Curve falls (points) | Of those alive at its start, died |
|:--------|---------------------:|----------------------------------:|
| First   |                   54 |                               54% |
| Second  |                   24 |                               52% |
| Third   |                    8 |                               35% |
| Fourth  |                    5 |                               38% |

</div>
<!--slot-->
The fall of the curve shrinks far more than the danger.
{{% /lectures/table %}}

The curve falls 54 points in the first quarter and
5 in the fourth. It looks as if the disease had become
10 times gentler. But by the fourth quarter few were left
to die. Of those still alive when it began, 38 in 100 were
dead before it ended, against 54 in 100 in the first. The
danger did ease, though far less than the curve suggests.

A quiet ward with few patients need not be a safe one. To judge the danger we
must count deaths against those who are still in the room, the **risk set** of
[When Does the Clock Start?](/lectures/survival-analysis/time-zero/).

{{% lectures/code %}}

``` r
whole <- survfit(Surv(time, status) ~ 1, data = veteran)
at <- summary(whole, times = c(0, 90, 180, 270, 360))
alive <- 100 * at$surv
fall <- -diff(alive)          # points of the curve lost
of_room <- fall / alive[1:4]  # share of those still alive
round(data.frame(fall, of_room = 100 * of_room), 1)
```

      fall of_room
    1 53.6    53.6
    2 24.2    52.1
    3  7.8    35.2
    4  5.4    37.5

{{% /lectures/code %}}

## Deaths for each year somebody was there

People leave the room all the time, by dying or by passing out of our sight. So
we count the time each one spent in it. One person watched for a year gives one
**person-year**, as in [Eleven Years Later](/lectures/community-epidemiology/cohort/). Cut the
time into pieces. In each piece, divide the deaths by the person-years lived in
it.

That chapter's people serve us here: 9,218 US adults of 40 to 79,
examined from 2005 to 2010 and followed through public death records to the end
of 2019. A few details were altered to protect them. We count them as they are,
so they do not stand for all US adults.

{{% lectures/walkthrough id="1" %}}
Is the worst over after the first year?
<!--slot-->

1.  In the first year after the examination, divide the deaths by the
    person-years.

    104 / 9,179 = 0.0113

2.  Do the same for the tenth year.

    154 / 7,170 = 0.0215

3.  Multiply by 1,000, to read them as deaths per 1,000 person-years.

    11.3 and 21.5

{{% lectures/result %}}

No. Among those still there in the tenth year, death came
1.9 times as fast as in the first.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
two <- c(1, 10) # the first and the tenth year
rbind(deaths = deaths[two], lived = lived[two])
```

                 1       10
    deaths  104.00  154.000
    lived  9178.75 7169.833

``` r
round(rate[two], 1)
```

       1   10 
    11.3 21.5 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

What we have computed, piece by piece, has a name. The **hazard** is how fast
death comes at a given time, among those still there.[^1] It is a speed, the
number of deaths for so much time lived. A hazard is not the chance that you will
die.

{{% lectures/deeper %}}
The same numbers from a regression
<!--slot-->

A rate in pieces is also what a **Poisson regression** gives, the model for
counts of [One Child, Thirty Others](/lectures/statistics/counts/). The count is
the deaths in a piece. The person-time enters as an **offset**: the logarithm of
the time, with its multiplier held at 1, so that the model describes deaths for
each unit of time. With one term for each piece and no constant, the
exponential of each term is that piece's rate.

The three agree. The largest gap between them is
0.000001 deaths per 1,000
person-years, the rounding of the fitting routine. It is no accident. If the hazard is constant within a piece,
the likelihood of the censored survival times is, apart from a constant, that of
Poisson counts with mean hazard times person-time.[^2] Nobody has to believe
that the deaths are a Poisson sample.

The regression is worth having because it takes more columns: age, sex or
treatment multiply the rates. That leads to the hazard ratio of
[The Baseline Nobody Needs](/lectures/survival-analysis/cox/).

A 95% confidence interval for a rate from \(d\) deaths comes from the Poisson
distribution. A quick version is the rate times or divided by
<span class="lc-nowrap">\(\exp(1.96 / \sqrt{d})\).</span> The figures of this chapter use the exact one.

{{% lectures/code %}}

``` r
table1 <- data.frame(piece = factor(1:15), deaths, lived)
fit_table <- glm(deaths ~ 0 + piece, family = poisson,
                 offset = log(lived), data = table1)
# the same fit from one row for each person and year
fit_rows <- glm(died ~ 0 + factor(piece), family = poisson,
                offset = log(pt), data = long)
same <- cbind(by_hand = rate,
              table = 1000 * exp(coef(fit_table)),
              rows = 1000 * exp(coef(fit_rows)))
round(same[c(1, 2, 10, 15), ], 3)
```

       by_hand  table   rows
    1   11.331 11.331 11.331
    2   11.693 11.693 11.693
    10  21.479 21.479 21.479
    15  36.398 36.398 36.398

``` r
max(abs(same - rate))
```

    [1] 1.345655e-06

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Pieces need a width, chosen by us. We can also do without them.

{{% lectures/code %}}

``` r
# one row for each person in each year of follow-up
long <- survSplit(Surv(years, died) ~ ., data = cohort,
                  cut = 1:14, episode = "piece")
long$pt <- long$years - long$tstart # person-years in the piece
deaths <- c(tapply(long$died, long$piece, sum))
lived <- c(tapply(long$pt, long$piece, sum))
rate <- 1000 * deaths / lived
round(rbind(deaths, lived, rate)[, c(1:5, 10, 15)], 1)
```

                1      2      3      4      5     10    15
    deaths  104.0  106.0  124.0  110.0  118.0  154.0  16.0
    lived  9178.8 9065.2 8947.4 8832.8 8719.2 7169.8 439.6
    rate     11.3   11.7   13.9   12.5   13.5   21.5  36.4

{{% lectures/then %}}
Is the worst over after the first year?
{{% /lectures/then %}}
{{% lectures/then %}}
The same numbers from a regression
{{% /lectures/then %}}
{{% /lectures/code %}}

## Adding the danger up

A car has a speedometer and a trip meter. The hazard is the speedometer. The trip
meter adds up all the danger passed so far, and it can be read without choosing
any pieces.

At each death, add one divided by the number then in the room. One death among
ten adds a tenth. The running total is the **cumulative hazard**, and this way of
building it is the **Nelson-Aalen estimate**.[^3] Try it on the six people
whom [Eleven Years Later](/lectures/community-epidemiology/cohort/) picked by hand to show the
possible endings.

{{% lectures/walkthrough id="2" %}}
How much danger had built up after the third death?
<!--slot-->

1.  At year 3.3 six are watched and one dies.

    add 1/6

2.  At year 10.4 four are watched and one dies. One other has
    left alive.

    add 1/4

3.  At year 12.5 two are watched and one dies.

    add 1/2

{{% lectures/result %}}

The total is 0.92. It is a tally of danger, not a share of
people, and it can pass 1.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat H(t) = \sum_{t_i \le t} \frac{d_i}{n_i}$$

\(d_i\) die at time <span class="lc-nowrap">\(t_i\),</span> out of \(n_i\) then watched.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
ids <- c(81, 6064, 872, 2580, 247, 26) # the six, by number
few <- cohort[match(ids, cohort$person), ]
few$watched <- 6:1 # in the room just before each ending
few$added <- few$died / few$watched
few$total <- cumsum(few$added)
print(few[, c("years", "died", "watched", "total")],
      digits = 2, row.names = FALSE)
```

     years died watched total
       3.3    1       6  0.17
       9.2    0       5  0.17
      10.4    1       4  0.42
      11.2    0       3  0.42
      12.5    1       2  0.92
      14.6    0       1  0.92

``` r
theirs <- survfit(Surv(years, died) ~ 1, data = few)
round(theirs$cumhaz, 3)
```

    [1] 0.167 0.167 0.417 0.417 0.917 0.917

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

What matters is the slope. Where the total climbs steeply, the hazard is high. A
straight line means a steady hazard, a line that bends upwards a rising one, and
a line that bends over a falling one. <a href="#fig-cumhaz" class="quarto-xref">Figure 1</a> draws it for everybody.

<figure id="fig-cumhaz">
<img src="figures/fig-cumhaz-1.svg" alt="Two panels. In the cohort, over 15 years, the total curves upwards to 0.29 and lies under the straight dotted line. In the lung cancer trial, over 999 days, the total climbs fast at first and then more slowly, lying mostly above the dotted line." loading="lazy">
<figcaption>Figure 1: Danger built up. The dotted straight line is what a steady hazard would draw. Our cohort sags below it: the danger rises. The trial bulges above it for most of the way: the danger falls.</figcaption>
</figure>

The eye is poor at judging slopes. To see a shape itself, a much larger group
helps: a whole country.

{{% lectures/deeper %}}
Hazard, built-up hazard and survival
<!--slot-->

Let \(T\) be the time of death. The hazard at time \(t\) is the chance of dying
in a short stretch that follows, given alive at <span class="lc-nowrap">\(t\),</span> for each unit of time:

$$h(t) = \lim_{\Delta \to 0}
  \frac{P(T < t + \Delta \mid T \ge t)}{\Delta}$$

The cumulative hazard is the area under it, and survival follows from it:

$$H(t) = \int_0^t h(u)\, du$$

$$S(t) = e^{-H(t)}$$

So a hazard \(h\) held steady for one unit of time kills a share
<span class="lc-nowrap">\(1 - e^{-h}\),</span> never more than all, however large \(h\) is. For small \(h\) the
share is close to <span class="lc-nowrap">\(h\).</span>

For our six, \(e^{-\hat H}\) after the third death is
0.40, while the Kaplan-Meier curve stands at
0.31. With so few the two recipes differ. With the
whole cohort, \(\hat H\) at 15 years is
0.2896 and \(-\ln\) of the Kaplan-Meier curve is
0.2899. In R the fitted object of `survfit`
holds both, as `cumhaz` and `surv`.[^4]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
total <- function(fit, name) {
  data.frame(t = c(0, fit$time), H = c(0, fit$cumhaz),
             who = name)
}
all_cohort <- survfit(Surv(years, died) ~ 1, data = cohort)
names2 <- c("Our cohort (years)", "Lung cancer trial (days)")
built <- rbind(total(all_cohort, names2[1]),
               total(whole, names2[2]))
built$who <- factor(built$who, levels = names2)
ends <- do.call(rbind, lapply(split(built, built$who),
                              function(x) x[nrow(x), ]))
ggplot(built, aes(t, H)) +
  geom_segment(data = ends, aes(x = 0, y = 0, xend = t, yend = H),
               linetype = "dotted") +
  geom_step(colour = "#0f7981", linewidth = 0.9) +
  facet_wrap(~who, ncol = 1, scales = "free") +
  labs(x = "Time since the start", y = "Danger built up")
```

{{% /lectures/code %}}

## A lifetime looks like a bathtub

The United States publishes, for each year of age, the share who die before their
next birthday. From that **life table** we get a hazard at every age. We take
the table for 2010.

<figure id="fig-bathtub">
<img src="figures/fig-bathtub-1.svg" alt="Two curves for males and females against age from 0 to 100, on a logarithmic scale. Both start high at birth, at about 7 per 1,000, plunge to under 0.1 near age 10, rise sharply in the teens, more for males, and then climb almost in a straight line to about 450 per 1,000 at age 100." loading="lazy">
<figcaption>Figure 2: The hazard of death at each age, United States, 2010. Note the scale: each step up is ten times the one below.</figcaption>
</figure>

A new baby is in real danger. The danger then falls fast, to its lowest near age
10, and climbs for the rest of life. High at both ends and
low between, the shape is called a **bathtub**. From 40 on, a man's hazard grows
by about 9% with each year of age, which doubles it
every 8 years or so.

{{% lectures/keynumber %}}
54
<!--slot-->

is the age at which the yearly danger of death for a US male was again as high as
in the first year of life, in 2010.

{{% /lectures/keynumber %}}

For females it was 58. Read the curve with one care. It places
different people side by side, the babies of 2010 beside the eighty-year-olds of
2010. It is not the life of any one person, who will grow old under other
conditions.

{{% lectures/code %}}

``` r
# daily hazard in the table, turned into deaths per 1,000 a year
table2010 <- 1000 * 365.25 * unclass(survexp.us[, , "2010"])
ages <- 0:100
round(table2010[as.character(c(0, 10, 20, 54, 80, 100)), ], 2)
```

         sex
    age     male female
      0     6.69   5.57
      10    0.07   0.09
      20    1.08   0.39
      54    7.20   4.27
      80   61.99  43.90
      100 449.76 384.70

``` r
male <- table2010[as.character(ages), "male"]
female <- table2010[as.character(ages), "female"]
ages[which.min(male)]
```

    [1] 10

``` r
again <- c(male = min(ages[ages > 1 & male > male[1]]),
           female = min(ages[ages > 1 & female > female[1]]))
again
```

      male female 
        54     58 

``` r
# growth for each year of age from 40 to 90
growth <- coef(lm(log(male[41:91]) ~ ages[41:91]))[[2]]
c(factor = exp(growth), doubles_in = log(2) / growth)
```

        factor doubles_in 
      1.089785   8.061658 

``` r
tub <- data.frame(age = rep(ages, 2), h = c(male, female),
                  sex = rep(c("Male", "Female"), each = 101))
ggplot(tub, aes(age, h, colour = sex, linetype = sex)) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("longdash", "solid")) +
  scale_y_log10(breaks = c(0.1, 1, 10, 100),
                labels = c("0.1", "1", "10", "100")) +
  scale_x_continuous(breaks = seq(0, 100, 20)) +
  labs(x = "Age (years)", y = "Deaths per 1,000 a year",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## Our cohort is climbing the far wall

Now back to the doctor's question, for our cohort. Its hazard rose with the
years. Perhaps that is only because everybody in it grew a year older each year.
The life tables of those years can say what to expect: for each person, the
hazard for their sex at the age they had reached, added up over the time
watched.

<figure id="fig-expected">
<img src="figures/fig-expected-1.svg" alt="Fifteen dots that rise from about 11 deaths per 1,000 person-years in the first year to about 36 in the fifteenth, with error bars that widen at the right. A dashed line, the life table's expectation, rises through them, inside every bar." loading="lazy">
<figcaption>Figure 3: Dots: the cohort’s death rate in each year of follow-up, with 95% confidence intervals. Dashed: what the life table expects of people of the same ages and sexes.</figcaption>
</figure>

The dots of <a href="#fig-expected" class="quarto-xref">Figure 3</a> follow the dashed line. In all,
1,712 people died where the table expects about
1,804. For these people the worst was not behind them
after one year, or after ten, for the plainest reason. They were getting older.

The last dots rest on those examined earliest and have wide bars. The match does
not show that the cohort stands for the whole country. It shows that growing
older, as the table describes it, is enough to account for the climb.

{{% lectures/code %}}

``` r
expected <- pyears(
  Surv(years * 365.25, died) ~
    tcut(rep(0, nrow(cohort)), 365.25 * 0:15),
  data = cohort, scale = 365.25, ratetable = survexp.us,
  rmap = list(age = (age + 0.5) * 365.25, sex = sex,
              year = as.Date(paste0(year + 1, "-01-01"))))
# by hand: time lived times the table's hazard, at the age and
# calendar year reached (the tables end in 2014)
h <- unclass(survexp.us) * 365.25
now <- as.character(pmin(long$year + long$piece, 2014))
haz <- function(age) h[cbind(as.character(age), long$sex, now)]
by_hand <- sum(long$pt * (haz(long$age + long$piece - 1) +
                            haz(long$age + long$piece)) / 2)
c(died = sum(expected$event),
  table_expects = sum(expected$expected), by_hand = by_hand)
```

             died table_expects       by_hand 
         1712.000      1804.400      1802.922 

``` r
by_year <- data.frame(
  year = 1:15, deaths = deaths,
  cohort = rate,
  table = 1000 * c(expected$expected) / c(expected$pyears))
by_year$low <- 1000 * qchisq(0.025, 2 * deaths) / 2 / lived
by_year$high <- 1000 * qchisq(0.975, 2 * deaths + 2) / 2 / lived
round(by_year[c(1, 5, 10, 15), ], 1)
```

       year deaths cohort table  low high
    1     1    104   11.3  12.3  9.3 13.7
    5     5    118   13.5  16.0 11.2 16.2
    10   10    154   21.5  23.1 18.2 25.2
    15   15     16   36.4  32.6 20.8 59.1

``` r
ggplot(by_year, aes(year, cohort)) +
  geom_line(aes(y = table), linetype = "dashed",
            colour = "#8a4b00", linewidth = 0.9) +
  geom_pointrange(aes(ymin = low, ymax = high),
                  colour = "#0f7981") +
  scale_x_continuous(breaks = c(1, 3, 5, 7, 9, 11, 13, 15)) +
  labs(x = "Year of follow-up",
       y = "Deaths per 1,000 a year")
```

{{% /lectures/code %}}

## A smooth line, tried where we know the answer

Yearly pieces are jagged. Narrower pieces are more jagged, and wider ones hide
what happens inside them. A gentler way is to slide a window along the time axis.
At each moment, we count the deaths near it, those closest counting most, against
the people then in the room.[^5] The result is a **smoothed hazard**.

A method should be tried where the answer is known. So **we simulate**: invented
patients of two kinds, half each. A frail one faces a steady hazard of 30 deaths
per 100 patient-months, a sturdy one a steady 5. Nobody's danger ever changes.

<figure id="fig-sim">
<img src="figures/fig-sim-1.svg" alt="Two flat dotted lines at 30 and 5 per 100 per month. Between them a dashed curve starts at 17.5 and sinks towards 5, and a solid smoothed line follows it closely, wobbling a little." loading="lazy">
<figcaption>Figure 4: Simulated data, 2,000 invented patients. Each one’s hazard is one of the two dotted lines, for ever. The group’s true hazard falls, and the smoothed line finds it.</figcaption>
</figure>

In <a href="#fig-sim" class="quarto-xref">Figure 4</a> the smoothed line stays close to the truth, with a little wobble.
Now look at what the truth does. The group's hazard falls from
17.5 to 5.1 deaths per 100 patient-months,
although no patient's hazard moved at all. The frail tend to
die early and leave the room. Those who remain are more and more the sturdy
ones.[^6]

{{% lectures/takeaway %}}

A falling danger in a group does not show that anybody in it is getting safer.

{{% /lectures/takeaway %}}

That was invented. The same thing can hide in real data.

{{% lectures/deeper %}}
How the line is smoothed, and how far to trust it
<!--slot-->

Each death is a step of height \(d_i / n_i\) on the trip meter. The smoother
spreads each step over a window of half-width <span class="lc-nowrap">\(b\),</span> with most weight in the
middle:

$$\hat h(t) = \frac{1}{b} \sum_i
  K\left(\frac{t - t_i}{b}\right) \frac{d_i}{n_i}$$

$$K(u) = \frac{3}{4} (1 - u^2), \qquad |u| \le 1$$

Near time zero half the window has no data, and this plain sum comes out too low.
So the weights are adjusted within the part that exists (a local linear
correction), which is why the code is longer than the formula.

The width \(b\) is our choice. We repeated the simulation 300 times with
as few patients as the trial had, 137, and asked for the
hazard at six months.

The truth is 9.6 deaths per 100 patient-months. With a narrow
window (\(b\) of 1.5 months) 95 runs in 100 gave from 5.0 to
14.4. With a wide one (8 months) they gave
8.4 to 12.4: steadier, but the
average, 10.2, has moved off the truth. That is the price of
smoothing. Show more than one width before believing a bump.

An alternative is a Poisson regression on many narrow pieces with a smooth curve
for time, which chooses the smoothness from the data.

On the same simulated patients it also lands near the truth. The kernel smoother
applied to the trial gives <a href="#fig-real" class="quarto-xref">Figure 5</a>.

<figure id="fig-real">
<img src="figures/fig-real-1.svg" alt="Two smoothed hazard lines over the first year, in deaths per 100 a month. Both are highest early, near 35, and are about 15 by six months. The narrow window wiggles around the wide one." loading="lazy">
<figcaption>Figure 5: The lung cancer trial, both treatments together, smoothed with two window widths. Where the two disagree, neither is to be trusted.</figcaption>
</figure>
{{% lectures/code %}}

``` r
set.seed(1)
runs <- replicate(300, {
  x <- invent(137)
  sapply(c(1.5, 4, 8),
         function(b) smooth_hazard(x$months, x$died, b, 6))
})
at6 <- rbind(mean = rowMeans(runs),
             apply(runs, 1, quantile, c(0.025, 0.975)))
colnames(at6) <- c("b = 1.5", "b = 4", "b = 8")
round(100 * at6, 1)
```

          b = 1.5 b = 4 b = 8
    mean      9.2   9.6  10.2
    2.5%      5.0   7.1   8.4
    97.5%    14.4  12.9  12.4

``` r
round(100 * truth(6), 1)
```

    [1] 9.6

``` r
library(mgcv)
monthly <- survSplit(Surv(months, died) ~ ., data = pretend,
                     cut = 1:29, episode = "m")
monthly$pt <- monthly$months - monthly$tstart
monthly <- aggregate(cbind(died, pt) ~ m, data = monthly,
                     FUN = sum)
monthly$mid <- monthly$m - 0.5
wavy <- gam(died ~ s(mid), family = poisson, offset = log(pt),
            data = monthly, method = "REML")
curve <- predict(wavy, data.frame(mid = checks, pt = 1),
                 type = "response")
round(100 * rbind(truth = truth(checks), gam = c(curve)), 1)
```

             1   2   3   4
    truth 17.5 9.6 6.2 5.1
    gam   17.2 9.4 6.4 4.4

``` r
days <- seq(0, 360, 3)
two_widths <- do.call(rbind, lapply(c(30, 75), function(b) {
  data.frame(t = days, width = paste(b, "days"),
    h = 3000 * smooth_hazard(veteran$time, veteran$status,
                             b, days))
}))
ggplot(two_widths, aes(t, h, colour = width, linetype = width)) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_continuous(breaks = seq(0, 360, 90)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Days", y = "Deaths per 100 a month",
       colour = "Half-width", linetype = "Half-width") +
  theme(legend.position = "top")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
frail <- 0.30; sturdy <- 0.05 # hazards a month, both steady
invent <- function(n) { # simulated patients
  weak <- rbinom(n, 1, 0.5)
  death <- rexp(n, ifelse(weak == 1, frail, sturdy))
  stop <- runif(n, 12, 30) # when our watching ends
  data.frame(months = pmin(death, stop),
             died = as.numeric(death <= stop))
}
# the hazard of the two kinds together, known exactly
truth <- function(t) {
  (frail * exp(-frail * t) + sturdy * exp(-sturdy * t)) /
    (exp(-frail * t) + exp(-sturdy * t))
}
set.seed(2026)
pretend <- invent(2000)
```

``` r
# kernel smoother of the Nelson-Aalen steps, width b,
# corrected at the two ends
smooth_hazard <- function(time, status, b, at) {
  f <- survfit(Surv(time, status) ~ 1)
  when <- f$time[f$n.event > 0]
  step <- (f$n.event / f$n.risk)[f$n.event > 0]
  sapply(at, function(t) {
    lo <- max(-1, (t - max(time)) / b) # window that has data
    hi <- min(1, t / b)
    m <- function(F) 0.75 * (F(hi) - F(lo))
    s0 <- m(function(u) u - u^3 / 3)
    s1 <- m(function(u) u^2 / 2 - u^4 / 4)
    s2 <- m(function(u) u^3 / 3 - u^5 / 5)
    u <- (t - when) / b
    w <- 0.75 * (1 - u^2) * (u >= lo & u <= hi)
    sum(w * (s2 - s1 * u) * step) / (s0 * s2 - s1^2) / b
  })
}
grid <- seq(0, 24, 0.25)
line <- smooth_hazard(pretend$months, pretend$died, 3, grid)
checks <- c(0, 6, 12, 24)
round(100 * rbind(truth = truth(checks),
  smooth = smooth_hazard(pretend$months, pretend$died, 3,
                         checks)), 1)
```

           [,1] [,2] [,3] [,4]
    truth  17.5  9.6  6.2  5.1
    smooth 18.4  9.7  5.9  4.1

``` r
sim_lines <- data.frame(t = rep(grid, 2),
  h = 100 * c(truth(grid), line),
  what = rep(c("True, group", "Smoothed"), each = length(grid)))
ggplot(sim_lines, aes(t, h, colour = what, linetype = what)) +
  geom_hline(yintercept = 100 * c(frail, sturdy),
             linetype = "dotted") +
  geom_line(linewidth = 1) +
  annotate("text", x = 24, y = 100 * c(frail, sturdy) + c(1.8, -2.2),
           hjust = 1, label = c("each frail one", "each sturdy one")) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_continuous(breaks = seq(0, 24, 6)) +
  scale_y_continuous(limits = c(0, 33)) +
  labs(x = "Months", y = "Deaths per 100 a month",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
How the line is smoothed, and how far to trust it
{{% /lectures/then %}}
{{% /lectures/code %}}

## The weakest leave the room first

In the lung cancer trial a doctor had scored each patient at the start, from 0 to
100, by how well they could manage. Higher is better. We draw a line at 50, our
own choice, and follow the two sides apart.

<figure id="fig-karno">
<img src="figures/fig-karno-1.svg" alt="Points with error bars in four time stretches. For the weaker patients the hazard starts at about 93 per 100 per month, then about 40 and 13. For the stronger ones it is about 11, 17, 28 and 14, with no early peak. The later bars for the weaker patients are very long." loading="lazy">
<figcaption>Figure 6: Lung cancer trial, hazard in four stretches of time, with 95% confidence intervals, for 52 patients with a score of 50 or less and 85 with more.</figcaption>
</figure>

The two shapes in <a href="#fig-karno" class="quarto-xref">Figure 6</a> differ. Among the weaker patients the hazard in the
first month is 93 deaths per 100 patient-months (95%
confidence interval 63 to 131), and it falls
steeply after. That does not mean 93 in 100 died:
32 of the 52 did. A patient who dies on the third
day adds only three days to the time, so deaths can pile up fast against little
of it.

The stronger patients show no early peak. Their hazard starts at
11 (5 to 21), and
the three later stretches are all higher, though the bars overlap. For them there
is no sign that the first month was the worst.

So the falling hazard of the whole trial comes, at least in good part, from who
was left. The weaker patients tended to die first, and the average fell as the
mix changed. The weaker group's own fall may be real, or it may be more sorting
among patients who differ in ways nobody scored. Counts of deaths in a group
cannot tell these two apart. The same sorting can mislead when the hazards of two
treatments are compared later on.[^7]

At the bedside, "those who got through the first months did better afterwards, as
a group" may be true. "Your danger is now lower" does not follow. And an old trial's numbers belong to nobody in the
clinic today.

{{% lectures/code %}}

``` r
veteran$group <- ifelse(veteran$karno <= 50,
                        "Score 50 or less", "Score over 50")
parts <- survSplit(Surv(time, status) ~ ., data = veteran,
                   cut = c(30, 90, 180), episode = "piece")
parts$months <- (parts$time - parts$tstart) / 30
g <- aggregate(cbind(status, months) ~ piece + group,
               data = parts, FUN = sum)
g$rate <- 100 * g$status / g$months # per 100 patient-months
g$low <- 100 * qchisq(0.025, 2 * g$status) / 2 / g$months
g$high <- 100 * qchisq(0.975, 2 * g$status + 2) / 2 / g$months
print(g, digits = 2, row.names = FALSE)
```

     piece            group status months rate  low high
         1 Score 50 or less     32     35   93 63.4  131
         2 Score 50 or less     11     28   40 19.7   71
         3 Score 50 or less      3     23   13  2.7   38
         4 Score 50 or less      4     16   24  6.6   62
         1    Score over 50      9     82   11  5.0   21
         2    Score over 50     21    126   17 10.3   26
         3    Score over 50     27     97   28 18.4   41
         4    Score over 50     21    149   14  8.7   21

``` r
table(veteran$group)
```

    Score 50 or less    Score over 50 
                  52               85 

``` r
weak <- g[g$group == "Score 50 or less", ]
strong <- g[g$group == "Score over 50", ]
first <- with(veteran[veteran$karno <= 50, ],
              c(died = sum(status == 1 & time <= 30), n = length(time)))
first
```

    died    n 
      32   52 

``` r
stretch <- c("Month 1", "Months\n2 and 3", "Months\n4 to 6",
             "Later")
g$stretch <- factor(stretch[g$piece], levels = stretch)
ggplot(g, aes(stretch, rate, colour = group, shape = group)) +
  geom_pointrange(aes(ymin = low, ymax = high), size = 0.8,
                  position = position_dodge(width = 0.45)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_y_log10(breaks = c(3, 10, 30, 100)) +
  labs(x = NULL, y = "Deaths per 100 a month",
       colour = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## A shape with one number

Sometimes we want the whole shape in a formula. The simplest says that the hazard
never changes, like the chance of a six on each throw of a die. It is the
**exponential** model. Its hazard is all the deaths divided by all the time.

The **Weibull** model lets the hazard rise or fall steadily, set by one number,
the **shape**. Below 1 it falls, at 1 it is flat, above 1 it rises.

For the whole trial the shape is 0.85, with plausible
values from 0.75 to 0.97 (a 95%
confidence interval): a falling hazard. For our cohort it is
1.31 (1.25 to
1.37): a rising one. A formula cannot draw a bathtub
with one number, and it will carry its shape past the data without blinking.
[After the Trial Ends](/lectures/health-economics/survival/) shows what rests on that.

{{% lectures/deeper %}}
The Weibull hazard, and what the score does to it
<!--slot-->

With shape \(k\) and scale \(\lambda\) (a time):

$$h(t) = \frac{k}{\lambda}
  \left(\frac{t}{\lambda}\right)^{k - 1}$$

$$S(t) = \exp\left(-(t / \lambda)^{k}\right)$$

At \(k = 1\) this is the exponential. `survreg` reports the logarithm of
\(\lambda\) as its intercept and \(1/k\) as its "scale", which is a different
thing under the same word. Always check against the Nelson-Aalen steps.

<figure id="fig-weibull">
<img src="figures/fig-weibull-1.svg" alt="A rising step line of built-up danger over 999 days. A smooth Weibull curve that bends over follows it in the first year better than the straight exponential line does. Far out, where few patients are left, both wander from the steps." loading="lazy">
<figcaption>Figure 7: The trial: Nelson-Aalen steps, with the exponential (straight) and the Weibull.</figcaption>
</figure>

Now let the score enter the model, each patient with a time scale of their own
but one common shape:

With the score in the model the shape is
0.98
(0.86 to
1.11): close to flat. The fall seen in
the whole group fits with a mixture of patients with different steady
dangers. This is one model's reading, not proof that any one patient's hazard is
flat, and [What the Residuals Say](/lectures/survival-analysis/checks/) is about testing
such a model.

Moving the line does not change the picture much: with the cut at 40, 50, 60 or
70 the shape below runs from 0.75 to
0.84 and above from 1.02 to
1.24.

For a paper: state the time scale, how the hazard was estimated (width of pieces
or of the window), give a Weibull shape with its interval if you use one, and
say that a group's shape is not a patient's.

{{% lectures/code %}}

``` r
k <- 1 / w_trial$scale
lambda <- exp(coef(w_trial))[[1]]
t <- seq(0, 999, 3)
models <- data.frame(t = rep(t, 2),
  H = c(t * exp(-coef(e_trial))[[1]], (t / lambda)^k),
  model = rep(c("Exponential", "Weibull"), each = length(t)))
ggplot(models, aes(t, H)) +
  geom_step(data = total(whole, ""), aes(t, H)) +
  geom_line(aes(colour = model, linetype = model),
            linewidth = 0.9) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("longdash", "solid")) +
  labs(x = "Days", y = "Danger built up",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

``` r
w_score <- survreg(Surv(time, status) ~ karno, data = veteran)
weibull_shape(w_score)
```

    shape   low  high 
     0.98  0.86  1.11 

``` r
AIC(e_trial, w_trial, w_score)
```

            df      AIC
    e_trial  1 1504.442
    w_trial  2 1500.182
    w_score  3 1458.072

``` r
# the split at other places: shape on each side
sides <- sapply(c(40, 50, 60, 70), function(cut) {
  sapply(list(veteran$karno <= cut, veteran$karno > cut),
         function(i) weibull_shape(survreg(
           Surv(time, status) ~ 1, data = veteran[i, ]))[[1]])
})
dimnames(sides) <- list(c("at or below", "above"),
                        paste("cut", c(40, 50, 60, 70)))
sides
```

                cut 40 cut 50 cut 60 cut 70
    at or below   0.84   0.75   0.80   0.79
    above         1.02   1.08   1.13   1.24

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
weibull_shape <- function(fit) { # survreg's scale is 1 / shape
  k <- nrow(fit$var) # the last row is the log of the scale
  se <- sqrt(fit$var[k, k])
  round(c(shape = 1 / fit$scale,
          low = exp(-log(fit$scale) - 1.96 * se),
          high = exp(-log(fit$scale) + 1.96 * se)), 2)
}
w_trial <- survreg(Surv(time, status) ~ 1, data = veteran)
# a time of 0 has no logarithm: none here after this filter
w_cohort <- survreg(Surv(years, died) ~ 1,
                    data = cohort[cohort$years > 0, ])
s_trial <- weibull_shape(w_trial)
s_cohort <- weibull_shape(w_cohort)
rbind(trial = s_trial, cohort = s_cohort)
```

           shape  low high
    trial   0.85 0.75 0.97
    cohort  1.31 1.25 1.37

``` r
e_trial <- survreg(Surv(time, status) ~ 1, data = veteran,
                   dist = "exponential")
c(by_hand = sum(veteran$status) / sum(veteran$time),
  survreg = exp(-coef(e_trial))[[1]])
```

       by_hand    survreg 
    0.00768169 0.00768169 

{{% lectures/then %}}
The Weibull hazard, and what the score does to it
{{% /lectures/then %}}
{{% /lectures/code %}}

## When is the most dangerous day?

It depends on who is asked, and since when. In a lifetime, the first year is a
peak that only later middle age matches, and old age climbs far above it. Our
cohort's danger ran higher late than early. The lung cancer trial, as a group,
was at its worst in the first weeks. Its stronger patients were not.

None of this names a day. A table by year of age cannot, and neither can a
trial of this size. "The worst is behind you" is true of some groups after some
events. Before saying it, look at the hazard, and ask who has left the room.

Danger has a shape, and every patient has their own. How to compare people
without knowing the shape is
[The Baseline Nobody Needs](/lectures/survival-analysis/cox/).

[^1]: Clark, T. G., Bradburn, M. J., Love, S. B., & Altman, D. G. (2003).
    Survival analysis part I: basic concepts and first analyses. *British Journal
    of Cancer*, 89(2), 232-238. <https://doi.org/10.1038/sj.bjc.6601118>

[^2]: Holford, T. R. (1980). The analysis of rates and of survivorship
    using log-linear models. *Biometrics*, 36(2), 299-305.
    <https://doi.org/10.2307/2529982>

[^3]: Nelson, W. (1972). Theory and applications of hazard plotting for
    censored failure data. *Technometrics*, 14(4), 945-966.
    <https://doi.org/10.1080/00401706.1972.10488991>

[^4]: Aalen, O. (1978). Nonparametric inference for a family of counting
    processes. *The Annals of Statistics*, 6(4), 701-726.
    <https://doi.org/10.1214/aos/1176344247>

[^5]: Ramlau-Hansen, H. (1983). Smoothing counting process intensities by
    means of kernel functions. *The Annals of Statistics*, 11(2), 453-466.
    <https://doi.org/10.1214/aos/1176346152>

[^6]: Vaupel, J. W., & Yashin, A. I. (1985). Heterogeneity's ruses: some
    surprising effects of selection on population dynamics. *The American
    Statistician*, 39(3), 176-185.
    <https://doi.org/10.1080/00031305.1985.10479424>

[^7]: Hernán, M. A. (2010). The hazards of hazard ratios. *Epidemiology*,
    21(1), 13-15. <https://doi.org/10.1097/EDE.0b013e3181c1ea43>
