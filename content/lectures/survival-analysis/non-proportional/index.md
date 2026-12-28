---
title: When the Ratio Changes
description: >-
  A single hazard ratio says that a treatment works, but not in which year. We
  watch a ratio fade, see why even a fair trial loses its balance among
  survivors, and give an answer in months instead.
date: 2021-10-16T00:00:00.000Z
weight: 70
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/non-proportional/
  - /lectures/survival/non-proportional/slide/
params:
  kind: lecture
---


The doctor has a study of breast cancer open, with a finger on one line. Hormone
treatment: hazard ratio 0.69.

"So it works," says the doctor.

"In which year?" asks the statistician.

"All of them. It is one number."

"It is one number because we asked for one."

[What the Residuals Say](/lectures/survival-analysis/checks/) ended on one promise that
deserves a chapter. The [Cox model](/lectures/survival-analysis/cox/) reports one
**hazard ratio**: the danger of an event at any moment in one group, divided by
that in the other, among those still waiting for it. **Proportional hazards** is
the promise that this ratio stays the same from the first day to the last.

We borrow patients from the German Breast Cancer Study Group, treated between
1984 and 1989. In all of them the cancer had reached the lymph nodes. The file
holds 686, of whom 246 got hormone treatment,
the drug tamoxifen. We time the first of two events: the cancer comes back, or
the patient dies. 299 had one of them.

One warning comes before any reading of the number. The study recruited
720 patients,[^1] and only 473 of them had their
treatment drawn by chance.[^2] Patients who would not leave it to chance
could choose.[^3] The file does not say who did which, so the two groups
may have differed from the start. Among those drawn by lot, the published ratio,
allowing for other traits, was 0.75. Its plausible values ran
from 0.54 to 1.04, which includes no difference at all.

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
breast <- gbsg # breast cancer, Germany, 1984 to 1989
# months to recurrence or death, or to the last visit
breast$months <- breast$rfstime * 12 / 365.25
c(patients = nrow(breast), events = sum(breast$status),
  hormone = sum(breast$hormon))
```

    patients   events  hormone 
         686      299      246 

``` r
one <- coxph(Surv(months, status) ~ hormon, data = breast)
one_hr <- c(exp(coef(one))[[1]], exp(confint(one))[1, ])
round(one_hr, 2)
```

            2.5 % 97.5 % 
      0.69   0.54   0.89 

{{% /lectures/code %}}

## Year by year, the number jumps about

First we try giving each year its own ratio, comparing only those still waiting
when it began.

{{% lectures/table id="tbl-years" %}}

<div class="table-scroll">

| When         | Events | Ratio | 95% interval |
|:-------------|-------:|------:|-------------:|
| Year 1       |     56 |  0.48 | 0.25 to 0.91 |
| Year 2       |    109 |  0.89 | 0.60 to 1.31 |
| Year 3       |     59 |  0.57 | 0.32 to 1.01 |
| After year 3 |     75 |  0.72 | 0.45 to 1.15 |

</div>

<!--slot-->
Table 1: The hazard ratio for hormone treatment, one year at a time.
{{% /lectures/table %}}

A story is there for the taking in <a href="#tbl-years" class="quarto-xref">Table 1</a>: a strong start, a weak second
year, a return. The intervals are too wide to carry it. All four have room for
0.69.

There is a test made for this question. If the ratio truly stayed the same, data
straying from that at least this much would turn up in about
63 studies in 100
(p = 0.63).[^4] It takes for granted that
patients who drop out of view would have fared like those who stayed.

So this file shows no sign that the ratio moves. That is not the same as showing
that it stands still. A study of this size can miss a fair amount of movement.

{{% lectures/code %}}

``` r
# one row for each patient in each year of follow-up
yearly <- survSplit(Surv(months, status) ~ ., data = breast,
                    cut = c(12, 24, 36), episode = "year")
by_year <- coxph(Surv(tstart, months, status) ~
                 hormon:strata(year), data = yearly)
years_hr <- cbind(exp(coef(by_year)), exp(confint(by_year)))
rownames(years_hr) <- c("year 1", "year 2", "year 3", "later")
events <- c(table(yearly$year[yearly$status == 1]))
round(cbind(events, ratio = years_hr), 2)
```

      events      2.5 % 97.5 %
    1     56 0.48  0.25   0.91
    2    109 0.89  0.60   1.31
    3     59 0.57  0.32   1.01
    4     75 0.72  0.45   1.15

``` r
zph <- cox.zph(one)
zph
```

           chisq df    p
    hormon 0.227  1 0.63
    GLOBAL 0.227  1 0.63

{{% /lectures/code %}}

## A score that wears off

What does a ratio that does move look like? We need a plainer case. It comes
from the lung cancer trial of the US Veterans' Administration, with 137
patients and 128 deaths. A doctor had scored each patient at
the start, from 0 to 100, by how well they could manage. This is the
**Karnofsky score**, which [The Shape of Danger](/lectures/survival-analysis/hazard/)
used to split the patients in two.

As one number, the answer is 0.72
(0.65 to 0.79, a 95% confidence interval). Each 10 points more went with a hazard
0.72 times as high, at any moment. Now we cut the time where the
hazard chapter cut it, and let each stretch have its own ratio.

<figure id="fig-karno">
<img src="figures/fig-karno-1.svg" alt="Four points with error bars. The ratio is 0.59 in days 1 to 30 and 0.65 in days 31 to 90, both clearly below 1. It is 1.08 in days 91 to 180 and 0.91 later, with bars that cross 1." loading="lazy">
<figcaption>Figure 1: Lung cancer trial, hazard ratio for 10 points more on the score, in four stretches of time, with 95% confidence intervals. The dashed line is the single ratio, 0.72. At 1 the score tells nothing.</figcaption>
</figure>

In <a href="#fig-karno" class="quarto-xref">Figure 1</a> the score tells a great deal for three months. After day 90 the
ratio sits near 1, with intervals wide enough to hide an effect either way. If it had truly
stayed the same all along, data straying this far would turn up in about
3 studies in 10,000 (p \< 0.001).

The score is a photograph of day one, and a person on day 120 may look nothing
like it. Also, the low scorers still there by then are an unusual lot, since so
many others have died. These data cannot separate the two. Nor do they show that
the patient's condition stops mattering: nobody scored it again.

{{% lectures/code %}}

``` r
score <- coxph(Surv(time, status) ~ karno, data = veteran)
# ratio for 10 points more, with its 95% interval
ten <- exp(10 * c(coef(score), confint(score)))
round(ten, 2)
```

    karno             
     0.72  0.65  0.79 

``` r
pieces <- survSplit(Surv(time, status) ~ ., data = veteran,
                    cut = c(30, 90, 180), episode = "piece")
moving <- coxph(Surv(tstart, time, status) ~ karno:strata(piece),
                data = pieces)
stretch <- exp(10 * cbind(coef(moving), confint(moving)))
rownames(stretch) <- c("days 1-30", "31-90", "91-180", "later")
round(stretch, 2)
```

                   2.5 % 97.5 %
    days 1-30 0.59  0.51   0.69
    31-90     0.65  0.53   0.79
    91-180    1.08  0.84   1.39
    later     0.91  0.69   1.21

``` r
score_zph <- cox.zph(score)
score_zph
```

           chisq df       p
    karno     13  1 0.00032
    GLOBAL    13  1 0.00032

``` r
when <- c("Days\n1 to 30", "Days\n31 to 90", "Days\n91 to 180",
          "After\nday 180")
drawn_score <- data.frame(when = factor(when, levels = when),
  ratio = stretch[, 1], low = stretch[, 2], high = stretch[, 3])
ggplot(drawn_score, aes(when, ratio)) +
  geom_hline(yintercept = 1, linetype = "dotted") +
  geom_hline(yintercept = ten[[1]], linetype = "dashed",
             colour = "#8a4b00") +
  geom_pointrange(aes(ymin = low, ymax = high), size = 0.8,
                  colour = "#0f7981") +
  scale_y_log10(breaks = c(0.5, 0.7, 1, 1.4)) +
  labs(x = NULL, y = "Hazard ratio, 10 points")
```

{{% /lectures/code %}}

## One number, as many answers as stopping days

So what did the single 0.72 mean? It is a kind of average over all
the deaths. Which deaths there are depends on how long the study watched.

{{% lectures/table id="tbl-stop" %}}

<div class="table-scroll">

| Watch ends   | Deaths | Ratio, 10 points |
|:-------------|-------:|-----------------:|
| Day 30       |     41 |             0.59 |
| Day 90       |     73 |             0.61 |
| Day 180      |    103 |             0.69 |
| Day 360      |    118 |             0.71 |
| The last day |    128 |             0.72 |

</div>

<!--slot-->
Table 2: The same patients, watched for shorter or longer.
{{% /lectures/table %}}

In <a href="#tbl-stop" class="quarto-xref">Table 2</a> the patients are the same in every row. A study with money for
three months would report 0.61.

To see this where we know the truth, we **simulate**: invented patients, and a
treatment that halves their hazard for one year and then does nothing. Followed
for one year they give a ratio of 0.51, for two years
0.71, and for five 0.82. A hazard
ratio without the length of follow-up is half a sentence.

{{% lectures/deeper %}}
Letting the ratio move, and testing whether it does
<!--slot-->

The Cox model with proportional hazards has one coefficient \(\beta\) for all
times. We can let it depend on time:

$$h(t \mid x) = h_0(t)\, e^{\beta(t)\, x}$$

**Split time.** `survSplit` cuts each patient's follow-up into rows with a start
and a stop, and `strata` gives each piece its own <span class="lc-nowrap">\(\beta\).</span> This is what both
analyses above do. The cuts make \(\beta(t)\) jump, which no biology does.

**An interaction with time.** A smooth choice is
<span class="lc-nowrap">\(\beta(t) = \beta_1 + \beta_2 \ln t\).</span> The `tt` argument of `coxph` builds the
product at each death. Multiplying a column by the follow-up time in the data
would be wrong, since that uses the future.

The ratio for 10 points is then 0.68 on day 30,
0.79 on day 90 and 0.95 on day 360.

**The test** of Grambsch and Therneau asks whether the scaled Schoenfeld
residuals, which [What the Residuals Say](/lectures/survival-analysis/checks/) is about,
trend with a chosen function of time. The choice changes p, so name it.

Over these four choices p runs from 0.0002 to
0.02 for the score, and from
0.56 to 0.65 for hormone
treatment.

A test of this kind finds trifles in very large studies and misses much in small
ones. So also plot the ratio against time, and judge the size of the change.

**What to do about it.** If the offending trait is only there to be adjusted
for, give each of its levels its own baseline (`strata`). If it is the thing you
ask about, split time or add an interaction, or change the question to a time,
as below and in [Time That Stretches](/lectures/survival-analysis/aft/). A change of
treatment or a new value measured on the way is another matter, for [He Had to
Live to Get the Heart](/lectures/survival-analysis/time-dependent/).

The simulated check above puts 100,000 invented patients in each group, so that
chance plays little part. Each dies when their built-up hazard reaches a draw
from an exponential distribution, and the watch ends for all on one day.

{{% lectures/code %}}

``` r
drift <- coxph(Surv(time, status) ~ karno + tt(karno),
  data = veteran, tt = function(x, t, ...) x * log(t))
summary(drift)$coefficients[, c(1, 3, 5)]
```

                     coef   se(coef)     Pr(>|z|)
    karno     -0.08372264 0.01678256 6.079692e-07
    tt(karno)  0.01340784 0.00419595 1.396258e-03

``` r
day <- c(30, 90, 360)
at_day <- exp(10 * (coef(drift)[[1]] +
                      coef(drift)[[2]] * log(day)))
names(at_day) <- paste("day", day)
round(at_day, 2)
```

     day 30  day 90 day 360 
       0.68    0.79    0.95 

``` r
ways <- c("km", "identity", "rank", "log")
p_ways <- sapply(ways, function(w) {
  c(score = cox.zph(score, transform = w)$table[1, "p"],
    hormone = cox.zph(one, transform = w)$table[1, "p"])
})
signif(p_ways, 2)
```

                 km identity    rank    log
    score   0.00032    0.021 0.00022 0.0012
    hormone 0.63000    0.650 0.63000 0.5600

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The obvious repair is to report a ratio for each stretch, as we did. It has a
catch of its own.

{{% lectures/code %}}

``` r
# the same patients, with the watch ending on a given day
ended <- function(day) {
  fit <- coxph(Surv(pmin(time, day), status == 1 & time <= day) ~
                 karno, data = veteran)
  c(day = day, deaths = fit$nevent,
    ratio = exp(10 * coef(fit))[[1]])
}
stops <- t(sapply(c(30, 90, 180, 360, max(veteran$time)), ended))
round(stops, 2)
```

         day deaths ratio
    [1,]  30     41  0.59
    [2,]  90     73  0.61
    [3,] 180    103  0.69
    [4,] 360    118  0.71
    [5,] 999    128  0.72

``` r
# SIMULATED patients. Treatment halves the hazard for one year,
# then does nothing. Without it: 0.4 deaths per person-year.
set.seed(70)
many <- 1e5
treated <- rep(0:1, each = many)
tally <- rexp(2 * many)          # built-up hazard at death
first <- 0.4 * ifelse(treated == 1, 0.5, 1) # year 1
death <- ifelse(tally < first, tally / first,
                1 + (tally - first) / 0.4)
follow <- sapply(c(one = 1, two = 2, five = 5), function(end) {
  fit <- coxph(Surv(pmin(death, end), death <= end) ~ treated)
  exp(coef(fit))[[1]]
})
round(follow, 2)
```

     one  two five 
    0.51 0.71 0.82 

{{% lectures/then %}}
Letting the ratio move, and testing whether it does
{{% /lectures/then %}}
{{% /lectures/code %}}

## Even a fair trial loses its balance

When chance draws the treatments, two groups are alike on the first day: about
as many tough and as many frail people in each. Chance promises nothing about
day 400. Hernán warned that every later ratio is taken among survivors.[^5]

To watch it happen we invent people of two kinds, whom nobody can tell apart.
Untreated, a frail one has 60 chances in 100
of dying in any year, a sturdy one 5. The
treatment halves this for **every person, every year**.

{{% lectures/walkthrough id="1" %}}
Who is still there to compare?
<!--slot-->

1.  In year 1 each group has 1,000 frail and 1,000 sturdy people. Deaths,
    untreated and then treated:

    600 + 50 = 650

    300 + 25 = 325

    The ratio is 0.50.

2.  Three years pass. Who is left at the start of year 4?

    untreated: 64 frail, 857 sturdy

    treated: 343 frail, 927 sturdy

3.  In year 4, untreated:

    38 + 43 = 81 of
    921

    that is 8.8 in 100

4.  In year 4, treated:

    103 + 23 = 126 of
    1,270

    that is 9.9 in 100

{{% lectures/result %}}

In year 4 the ratio is 1.13. The treatment seems
to harm, though it halves the risk of each person in every year.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
left <- round(rbind(untreated = start_of(4, "untreated"),
                    treated = start_of(4, "treated")))
dead <- round(left * dying)
first_year <- 1000 * dying
left
```

              frail sturdy
    untreated    64    857
    treated     343    927

``` r
dead
```

              frail sturdy
    untreated    38     43
    treated     103     23

``` r
share <- rowSums(dead) / rowSums(left)
round(100 * share, 1)
```

    untreated   treated 
          8.8       9.9 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Nobody was harmed. The treatment kept frail people alive, so by year 4 the
treated group holds many more of them. A group still partly frail is compared
with one that has nearly lost its frail.

<figure id="fig-frail">
<img src="figures/fig-frail-1.svg" alt="Two panels. Above, the yearly ratio of treated to untreated rises from 0.50 in year 1 past 1 in year 4 to 1.21 in year 6. Below, the share still alive falls in both groups, and the treated curve stays above the untreated one throughout." loading="lazy">
<figcaption>Figure 2: Invented people. Above: the ratio, year by year, climbs past 1. Below: after the start, more of the treated are always alive.</figcaption>
</figure>

Real patients differ in many unseen ways. So a later ratio can drift toward 1,
or past it, though the treatment does the same to everybody as before. The
fading score may be partly this.

Hernán's example was a large trial of hormone therapy after the menopause, a
different treatment from ours. For heart disease its one ratio was
1.24, with 1.81 in the first year and
0.70 from the sixth on. The late figure need not mean that
the therapy came to protect anybody.

{{% lectures/takeaway %}}

A ratio for a later stretch compares only those still there, and they are no
longer the two groups that started.

{{% /lectures/takeaway %}}

The drift can be written down.

{{% lectures/deeper %}}
Why the ratio of two groups drifts
<!--slot-->

Give person \(i\) an unseen factor <span class="lc-nowrap">\(Z_i\),</span> the **frailty**, so that their hazard
is <span class="lc-nowrap">\(Z_i\, r^{x_i} h_0(t)\),</span> with \(x_i = 1\) if treated. The treatment
multiplies everybody's hazard by <span class="lc-nowrap">\(r\).</span> The hazard of a group is the average
over those still alive, and so the ratio of the groups is

$$\mathrm{HR}(t) = r \,
  \frac{E[Z \mid T > t,\ x = 1]}{E[Z \mid T > t,\ x = 0]}$$

At the start the two averages are equal. Later the untreated have lost more of
their frail, and the fraction rises above 1. If \(Z\) follows a gamma
distribution with mean 1 and variance <span class="lc-nowrap">\(\theta\),</span> and \(H_0(t)\) is the built-up
hazard, then

$$\mathrm{HR}(t) = r \,
  \frac{1 + \theta H_0(t)}{1 + \theta r H_0(t)}$$

With \(r = 0.5\) it starts at 0.5 and climbs towards 1. With two kinds of
people, as in our invented example, it can pass 1 for a while.

The same averaging is one reason why a Cox ratio changes when a strong trait is
added to the model, even if the trait was perfectly balanced between the groups.
The survival curves of the two randomised groups do not have this fault: they
count everybody from the start.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# INVENTED people: 1,000 frail and 1,000 sturdy in each group
dying <- rbind(untreated = c(frail = 0.60, sturdy = 0.05),
               treated = c(frail = 0.30, sturdy = 0.025))
start_of <- function(year, g) 1000 * (1 - dying[g, ])^(year - 1)
risk <- function(year, g) { # share of those left who die
  left <- start_of(year, g)
  sum(left * dying[g, ]) / sum(left)
}
years <- 1:6
later <- data.frame(year = years,
  untreated = sapply(years, risk, "untreated"),
  treated = sapply(years, risk, "treated"))
later$ratio <- later$treated / later$untreated
round(later, 3)
```

      year untreated treated ratio
    1    1     0.325   0.162 0.500
    2    2     0.213   0.140 0.657
    3    3     0.133   0.119 0.892
    4    4     0.088   0.099 1.126
    5    5     0.067   0.083 1.239
    6    6     0.057   0.069 1.208

{{% lectures/then %}}
Who is still there to compare?
{{% /lectures/then %}}

``` r
share_alive <- function(g) {
  sapply(1:7, function(y) 100 * sum(start_of(y, g)) / 2000)
}
panels <- c("Ratio in that year, treated to untreated",
            "Still alive (%)")
frail_alive <- data.frame(year = rep(0:6, 2),
  value = c(share_alive("untreated"), share_alive("treated")),
  group = rep(c("Untreated", "Treated"), each = 7),
  panel = factor(panels[2], levels = panels))
frail_ratio <- data.frame(year = years, value = later$ratio,
  panel = factor(panels[1], levels = panels))
ggplot(mapping = aes(year, value)) +
  geom_hline(data = frail_ratio[1, ], aes(yintercept = 1),
             linetype = "dotted") +
  geom_line(data = frail_ratio, linewidth = 0.9) +
  geom_point(data = frail_ratio, size = 2.5) +
  geom_line(data = frail_alive,
            aes(colour = group, linetype = group),
            linewidth = 0.9) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_continuous(breaks = 0:6) +
  labs(x = "Years", y = NULL, colour = NULL, linetype = NULL) +
  theme(legend.position = "bottom")
```

{{% /lectures/code %}}

## Months instead of ratios

So leave ratios aside. Give each patient a counter that runs while they are
alive and free of the cancer, and stops at 60 months. The average score of a
group is its **restricted mean survival time**:
restricted, because we look no further than a chosen **horizon**.

It is also the area under the survival curve from the start to the
horizon.[^6] Try it on five patients who got no hormones, picked by hand,
with months rounded.

{{% lectures/walkthrough id="2" %}}
How many of 60 months did five patients get?
<!--slot-->

Their months are 12, 24, 30, 48 and 66. The third
and fifth left the watch without an event.

1.  Until month 12 the curve stands at 1.

    area: 12 × 1.0 = 12.0

2.  One of five has an event. The curve drops to 4/5 until month 24.

    area: 12 × 0.8 = 9.6

3.  One of four has an event: 0.8 × 3/4 =
    0.6. Leaving at month 30 makes no step, so the curve stays
    until month 48.

    area: 24 × 0.6 = 14.4

4.  One of the last two has an event. The curve halves and runs to the horizon.

    area: 12 × 0.3 = 3.6

5.  Add the four rectangles.

    12.0 + 9.6 + 14.4 + 3.6 = 39.6

{{% lectures/result %}}

On average these five had 39.6 of the first 60 months alive and
free of the cancer.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\mathrm{RMST}(\tau) = \int_0^{\tau} \hat S(t)\, dt$$

\(\hat S\) is the Kaplan-Meier curve and \(\tau\) the horizon.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
five <- breast[match(c(1339, 512, 511, 382, 828), breast$pid), ]
five$m <- round(five$months)
five[, c("pid", "m", "status", "hormon")]
```

         pid  m status hormon
    16  1339 12      1      0
    71   512 24      1      0
    204  511 30      0      0
    58   382 48      1      0
    48   828 66      0      0

``` r
five_km <- survfit(Surv(m, status) ~ 1, data = five)
five_area <- summary(five_km, rmean = 60)$table[["rmean"]]
five_area
```

    [1] 39.6

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-area" class="quarto-xref">Figure 3</a> does the same for everybody, group by group.

<figure id="fig-area">
<img src="figures/fig-area-1.svg" alt="Two falling step curves over 60 months with the space between them shaded. The curve with hormone treatment lies above the curve without after the first few months. At 60 months they stand at 58 and 44 percent." loading="lazy">
<figcaption>Figure 3: Alive and free of recurrence, up to 60 months. The area under each curve is its average, 41.5 months without hormones and 46.5 with. The shaded area between them is the difference.</figcaption>
</figure>
{{% lectures/keynumber %}}
4.9 months
<!--slot-->

more alive and free of recurrence, on average, in the first five years among
those who got hormone treatment than among those who did not (95% confidence
interval 1.8 to 8.1).

{{% /lectures/keynumber %}}

This is a difference between two averages, not a gift of months to any one
patient. And since some patients chose their treatment, it describes the two
groups without proving that the drug set them apart. Allowing for age, tumour
and hormone receptors leaves the hazard ratio about where it was, but nobody can
allow for what was not written down.

{{% lectures/deeper %}}
The area and its uncertainty, in base R
<!--slot-->

The standard error comes from the same ingredients as Greenwood's for a curve.
Each death time \(t_i\) counts by the area \(A_i\) that lies after it, between
\(t_i\) and <span class="lc-nowrap">\(\tau\):</span>

$$\mathrm{Var} = \sum_{t_i \le \tau} A_i^2 \,
  \frac{d_i}{n_i (n_i - d_i)}$$

with \(d_i\) events among \(n_i\) then watched.

Ours and `survfit` agree. The difference of two independent groups has the
standard error <span class="lc-nowrap">\(\sqrt{se_0^2 + se_1^2}\).</span>

A method should also find a truth that we put in. In the **simulated** treatment
of one year above, the exact areas over five years follow from the hazards. We
draw 1,000 small invented studies, with patients leaving the watch after two to
eight years.

The true difference is 4.5 months, the average estimate
4.6, and the 95% intervals hold the truth in
95 studies of 100.

**The horizon.** It must lie where enough people are still watched. At 60 months
121 of ours were, at 84 months
3. Median follow-up, in
the sense of [The Last Step of the Curve](/lectures/survival-analysis/curves/), was
54 months. A test of the difference in areas is possible, and it has
little power when curves cross and the areas cancel.

Adjusted, the ratio is 0.71 (0.55 to 0.91), against
0.69 unadjusted.

**For a paper.** "Restricted mean recurrence-free survival up to 60 months was
46.5 months with and 41.5 months without
hormone therapy (difference 4.9, 95% confidence interval
1.8 to 8.1; Kaplan-Meier areas, unadjusted).
Treatment was randomised in only part of the cohort." State the horizon, and
whether it was fixed in advance.

{{% lectures/code %}}

``` r
area <- function(time, died, tau) {
  t <- sort(unique(time[died == 1 & time <= tau]))
  n <- sapply(t, function(u) sum(time >= u))
  d <- sapply(t, function(u) sum(time == u & died == 1))
  wide <- diff(c(0, t, tau))
  high <- c(1, cumprod(1 - d / n))
  rect <- wide * high
  after <- rev(cumsum(rev(rect[-1]))) # area beyond each death
  v <- ifelse(n > d, after^2 * d / (n * (n - d)), 0)
  c(rmst = sum(rect), se = sqrt(sum(v)))
}
ours <- sapply(0:1, function(g) {
  with(breast[breast$hormon == g, ], area(months, status, 60))
})
ours
```

              [,1]      [,2]
    rmst 41.549539 46.460734
    se    1.008668  1.246612

``` r
rbind(rmst, rmst_se)
```

             hormon=0  hormon=1
    rmst    41.549539 46.460734
    rmst_se  1.008668  1.246612

``` r
# true difference in years, from the hazards
truth <- (1 - exp(-0.2)) / 0.2 +
  exp(-0.2) * (1 - exp(-1.6)) / 0.4 - (1 - exp(-2)) / 0.4
set.seed(71)
one_study <- function() {
  g <- rep(0:1, each = 200)
  tally <- rexp(400)
  first <- ifelse(g == 1, 0.2, 0.4)
  death <- ifelse(tally < first, tally / first,
                  1 + (tally - first) / 0.4)
  end <- runif(400, 2, 8)
  a <- sapply(0:1, function(k) {
    area(pmin(death, end)[g == k], (death <= end)[g == k], 5)
  })
  d <- a[[1, 2]] - a[[1, 1]]
  se <- sqrt(sum(a[2, ]^2))
  c(diff = d, covers = abs(d - truth) < 1.96 * se)
}
sims <- rowMeans(replicate(1000, one_study()))
c(truth = truth, sims)
```

        truth      diff    covers 
    0.3782641 0.3863938 0.9470000 

``` r
follow_up <- survfit(Surv(months, 1 - status) ~ 1, data = breast)
follow_up
```

    Call: survfit(formula = Surv(months, 1 - status) ~ 1, data = breast)

           n events median 0.95LCL 0.95UCL
    [1,] 686    387     54    51.6    56.4

``` r
full <- coxph(Surv(months, status) ~ hormon + age + meno + size +
              factor(grade) + nodes + pgr + er, data = breast)
adjusted <- c(exp(coef(full))[["hormon"]],
              exp(confint(full))["hormon", ])
round(adjusted, 2)
```

            2.5 % 97.5 % 
      0.71   0.55   0.91 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
curves <- survfit(Surv(months, status) ~ hormon, data = breast)
within <- summary(curves, rmean = 60)$table
rmst <- within[, "rmean"]
rmst_se <- within[, "se(rmean)"]
gain <- rmst[[2]] - rmst[[1]]
gain <- gain + c(0, -1.96, 1.96) * sqrt(sum(rmst_se^2))
round(rmst, 1)
```

    hormon=0 hormon=1 
        41.5     46.5 

``` r
round(gain, 1)
```

    [1] 4.9 1.8 8.1

``` r
mark <- summary(curves, times = 60)
apart <- diff(mark$surv)
apart <- apart + c(0, -1.96, 1.96) * sqrt(sum(mark$std.err^2))
round(100 * mark$surv)
```

    [1] 44 58

``` r
round(100 * apart)
```

    [1] 14  5 24

``` r
step_of <- function(g) {
  km <- survfit(Surv(months, status) ~ 1,
                data = breast[breast$hormon == g, ])
  stepfun(km$time, c(1, km$surv))
}
grid <- seq(0, 60, 0.25)
without <- 100 * step_of(0)(grid)
with_h <- 100 * step_of(1)(grid)
lines <- data.frame(month = rep(grid, 2),
  alive = c(without, with_h),
  group = rep(c("No hormones", "Hormones"), each = length(grid)))
ggplot(lines, aes(month, alive)) +
  geom_ribbon(data = data.frame(month = grid),
    inherit.aes = FALSE,
    aes(month, ymin = pmin(without, with_h),
        ymax = pmax(without, with_h)),
    fill = "grey80") +
  geom_line(aes(colour = group, linetype = group),
            linewidth = 0.9) +
  annotate("text", x = 46, y = 92,
           label = paste("gap:", num(gain[1], 1), "months")) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_continuous(breaks = seq(0, 60, 12)) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Months", y = "Alive, no recurrence (%)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
The area and its uncertainty, in base R
{{% /lectures/then %}}
{{% /lectures/code %}}

## So, in which year?

Now the statistician's question has an honest answer. We read both curves at the
end of each year, and add up the area as we go.

{{% lectures/table id="tbl-gap" %}}

<div class="table-scroll">

| End of | Without | With | Months gained |
|:-------|--------:|-----:|--------------:|
| Year 1 |      90 |   95 |           0.1 |
| Year 2 |      73 |   78 |           0.9 |
| Year 3 |      61 |   71 |           2.0 |
| Year 4 |      51 |   65 |           3.4 |
| Year 5 |      44 |   58 |           4.9 |

</div>

<!--slot-->
Table 3: Still free of both events (in 100), and the months gained up to each point.
{{% /lectures/table %}}

At five years, 14 more in 100 of those on hormones were free of
both events (5 to 24, a 95% confidence
interval). The
months build up slowly. By the end of year 1 the gap has earned
0.1 months, and most of the 4.9 come in
years 3 to 5. The first year had the most striking ratio and the least to show
in months: both curves start at 100 and had little time to part.

<a href="#tbl-gap" class="quarto-xref">Table 3</a> says when the two groups stood apart, not when the drug did its work: a
patient spared in year 1 still counts in year 4. But each row compares everybody
from the start, so in a trial drawn wholly by lot it keeps chance's balance.

{{% lectures/code %}}

``` r
ends <- seq(12, 60, 12)
at_end <- summary(curves, times = ends)
alive <- matrix(at_end$surv, length(ends))
gained <- sapply(ends, function(h) {
  diff(summary(curves, rmean = h)$table[, "rmean"])
})
round(cbind(month = ends, without = 100 * alive[, 1],
            with = 100 * alive[, 2], gained), 1)
```

             month without with gained
    hormon=1    12    89.7 95.0    0.1
    hormon=1    24    72.5 78.5    0.9
    hormon=1    36    60.6 70.8    2.0
    hormon=1    48    50.8 64.5    3.4
    hormon=1    60    43.7 58.1    4.9

{{% /lectures/code %}}

## Choose before you look

Every cut and every horizon gives another number, and it is easy to keep the one
we like. Choose them before
seeing the curves, from what matters to patients, and say so.[^7] We chose our
five years with the file open, so take them as description.

[Two Curves, One Question](/lectures/survival-analysis/logrank/) left the lung trial with
curves that cross and a ratio near 1. Of the first 365 days, patients on the
standard treatment lived 119 on average and those on the new one
112: a difference of −7 days
(95% confidence interval −45 to +32). That is no proof that the two are
alike. An area adds early and late together, so it cannot show a crossing.

So what if a treatment helps later, or only at first? One ratio blurs it. Show
the curves, say how long you watched, and give the gap at stated times and the
months within a stated horizon.

A ratio of dangers is hard to feel. Months within five years are easier, yet
they stop at five years, and the doctor wants more. "Do not tell me about
hazards. How much longer?" [Time That Stretches](/lectures/survival-analysis/aft/) tries
to answer in time itself.

{{% lectures/code %}}

``` r
lung <- survfit(Surv(time, status) ~ trt, data = veteran)
year <- summary(lung, rmean = 365)$table
days <- year[, "rmean"]
worse <- diff(days) +
  c(0, -1.96, 1.96) * sqrt(sum(year[, "se(rmean)"]^2))
round(days)
```

    trt=1 trt=2 
      119   112 

``` r
round(c(difference = worse[1], low = worse[2], high = worse[3]))
```

    difference        low       high 
            -7        -45         32 

{{% /lectures/code %}}

[^1]: Royston, P., & Altman, D. G. (2013). External validation of a
    Cox prognostic model: principles and methods. *BMC Medical Research
    Methodology*, 13, 33. <https://doi.org/10.1186/1471-2288-13-33>

[^2]: Schumacher, M., et al. (1994). Randomized 2 x 2 trial evaluating
    hormonal treatment and the duration of chemotherapy in node-positive breast
    cancer patients. *Journal of Clinical Oncology*, 12(10), 2086-2093.
    <https://doi.org/10.1200/JCO.1994.12.10.2086>

[^3]: Schmoor, C., Olschewski, M., & Schumacher, M. (1996). Randomized and
    non-randomized patients in clinical trials: experiences with comprehensive
    cohort studies. *Statistics in Medicine*, 15(3), 263-271.
    <https://doi.org/10.1002/(SICI)1097-0258(19960215)15:3%3C263::AID-SIM165%3E3.0.CO;2-K>

[^4]: Grambsch, P. M., & Therneau, T. M. (1994). Proportional hazards
    tests and diagnostics based on weighted residuals. *Biometrika*, 81(3),
    515-526. <https://doi.org/10.1093/biomet/81.3.515>

[^5]: Hernán, M. A. (2010). The hazards of hazard ratios. *Epidemiology*,
    21(1), 13-15. <https://doi.org/10.1097/EDE.0b013e3181c1ea43>

[^6]: Royston, P., & Parmar, M. K. (2013). Restricted mean survival time:
    an alternative to the hazard ratio for the design and analysis of randomized
    trials with a time-to-event outcome. *BMC Medical Research Methodology*, 13,
    152. <https://doi.org/10.1186/1471-2288-13-152>

[^7]: Uno, H., et al. (2014). Moving beyond the hazard ratio in quantifying the
    between-group difference in survival analysis. *Journal of Clinical
    Oncology*, 32(22), 2380-2385. <https://doi.org/10.1200/JCO.2014.55.2208>
