---
title: He Had to Live to Get the Heart
description: >-
  Patients who got a new heart lived far longer than those who did not. Part of
  that is owed to the wait itself, since nobody gets a heart after dying. We
  give each day its own label, and see what is left of the difference.
date: 2021-10-30T00:00:00.000Z
weight: 90
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/time-dependent/
  - /lectures/survival/time-dependent/slide/
params:
  kind: lecture
---


The doctor puts a sheet on your desk. "The plan for the drug. Done."

It is the sentence for the new drug, grown into the comparison from our records.
We prescribe the new drug, write down who gets it, and in two years compare them
with those who do not. One line is still blank, the day the clock starts for
somebody who never gets it. Our clinic has followed [nobody at
all](/lectures/survival-analysis/time-zero/), so the doctor brings proof from
elsewhere.

"It has been done. At Stanford, people who got a new heart had a hazard ratio
of 0.27."

The statistician, who keeps asking from when, reads the sheet. "They had to live
to get it."

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
j <- jasa # one row for each person accepted
j$id <- seq_len(nrow(j))
# days watched, the day of acceptance counted as day 1
j$days <- j$futime + 1
c(people = nrow(j), new_heart = sum(j$transplant),
  died = sum(j$fustat))
```

       people new_heart      died 
          103        69        75 

``` r
summary(j$wait.time) # days from acceptance to a new heart
```

       Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
       0.00    9.00   25.00   37.68   45.00  309.00      34 

``` r
ever_km <- survfit(Surv(days, fustat) ~ transplant, data = j)
ever_km
```

    Call: survfit(formula = Surv(days, fustat) ~ transplant, data = j)

                  n events median 0.95LCL 0.95UCL
    transplant=0 34     30     21      12      50
    transplant=1 69     45    285     153     852

``` r
ever <- coxph(Surv(days, fustat) ~ transplant, data = j)
ever_hr <- ratio(ever)
round(ever_hr, 2)
```

            2.5 % 97.5 % 
      0.27   0.17   0.43 

{{% /lectures/code %}}

## Those with a new heart lived longer

Stanford University's heart transplant programme accepted 103 people for a new heart from 1967 to
1974.[^1] Then they waited for a donor. 69 got a heart,
and 75 had died by the last record, in April 1974. The doctor
draws one [curve](/lectures/survival-analysis/curves/) for those who got a heart
and one for those who did not.

<figure id="fig-naive">
<img src="figures/fig-naive-1.svg" alt="Two falling step curves of the share still alive against days since acceptance. The curve of those who ever got a new heart lies far above the curve of those who did not. Half of the first group had died by day 285, half of the second by day 21." loading="lazy">
<figcaption>Figure 1: People sorted by whether they ever got a new heart. The curves lie far apart, and the comparison is unfair.</figcaption>
</figure>

Half of those without a new heart had died by day
21, and half of those with one by day
285. A [Cox
model](/lectures/survival-analysis/cox/) puts the **hazard ratio** at
0.27 (0.17 to 0.43, a 95% confidence interval). The doctor
reads that as danger at any moment cut to about a quarter.

{{% lectures/code %}}

``` r
steps <- summary(ever_km, times = 0:1000, extend = TRUE)
drawn <- data.frame(day = steps$time, alive = 100 * steps$surv,
  group = ifelse(steps$strata == "transplant=1",
                 "Got a heart", "Did not"))
ggplot(drawn, aes(day, alive, colour = group)) +
  geom_line(aes(linetype = group), linewidth = 0.9) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("longdash", "solid")) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Days since acceptance", y = "Still alive (%)",
       colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## To get it, they had to wait for it

For half of those who got one, the operation came
25 days or more after acceptance. To be
counted on the new-heart side, a person first had to live until then.

<a href="#fig-lines" class="quarto-xref">Figure 2</a> shows five patients, picked by hand.

<figure id="fig-lines">
<img src="figures/fig-lines-1.svg" alt="Five horizontal lines from day zero, patients A to E. A and B never got a heart and their lines are dashed throughout, ending in death at days 6 and 85. C, D and E are dashed until days 36, 83 and 26, then solid until death at days 39, 219 and 153." loading="lazy">
<figcaption>Figure 2: Five patients. The dashed part of a line is the wait, the thick solid part is life with the new heart. A cross is a death.</figcaption>
</figure>

Sorted by the end of the story, the dashed days of C, D and E count for the new
heart. Yet a death during them would have put that person in the other group. A
stretch in which nobody can die and still be counted in their group is called
**immortal time**.[^2]

The doctor's blank line is the same stretch. A patient seen in spring and
prescribed the drug in autumn has to be alive in autumn, and the months between
must not be counted for the drug.

{{% lectures/walkthrough id="1" %}}
Where do the days of these five belong?
<!--slot-->

1.  By the end of the story, A and B never got a heart. All days of C, D and E go
    to the new heart.

    never: 6 + 85 = 91 days, 2
    deaths

    ever: 411 days, 3 deaths

2.  For each 1,000 days that is

    never: 22.0

    ever: 7.3

3.  Now put every waiting day with the waiting. C, D and E waited
    36, 83, 26 days.

    waiting: 236 days, 2 deaths

    new heart: 266 days, 3 deaths

4.  For each 1,000 days that is

    waiting: 8.5

    new heart: 11.3

{{% lectures/result %}}

With the days where they were lived, the advantage of the new heart is gone.
Five people are far too few to show more than that.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
had <- !is.na(five$swap)
waited <- ifelse(had, five$swap, five$days)
after <- five$days - waited
never_d <- sum(five$days[!had])
ever_d <- sum(five$days[had])
rbind(by_end = c(never = never_d, ever = ever_d),
      by_day = c(sum(waited), sum(after)))
```

           never ever
    by_end    91  411
    by_day   236  266

``` r
deaths <- c(sum(five$fustat[!had]), sum(five$fustat[had]))
per1000 <- function(d, t) 1000 * d / t
per1000(deaths, c(never_d, ever_d))
```

    [1] 21.97802  7.29927

``` r
per1000(deaths, c(sum(waited), sum(after)))
```

    [1]  8.474576 11.278195

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/code %}}

``` r
# swap: the day from which the new heart counts
j$swap <- j$wait.time + 1
# one person had the operation and died on the same day:
# that person gets half a day with the new heart
same <- which(j$swap == j$days)
j$swap[same] <- j$swap[same] - 0.5
five <- j[c(2, 9, 4, 24, 11), ] # picked by hand
five$who <- LETTERS[1:5]
five[, c("who", "wait.time", "days", "fustat")]
```

       who wait.time days fustat
    2    A        NA    6      1
    9    B        NA   85      1
    4    C        35   39      1
    24   D        82  219      1
    11   E        25  153      1

``` r
states <- c("Waiting", "With a new heart")
got <- five[!is.na(five$swap), ]
parts <- rbind(
  data.frame(who = five$who, from = 0, state = states[1],
    to = ifelse(is.na(five$swap), five$days, five$swap)),
  data.frame(who = got$who, from = got$swap, state = states[2],
             to = got$days))
level <- paste("Patient", rev(five$who))
parts$name <- factor(paste("Patient", parts$who), level)
five$name <- factor(paste("Patient", five$who), level)
ggplot(parts, aes(y = name)) +
  geom_segment(aes(x = from, xend = to, yend = name,
                   colour = state, linetype = state,
                   linewidth = state)) +
  geom_point(data = five, aes(x = days), shape = 4, size = 3.5,
             stroke = 1.4, colour = "#161c26") +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("22", "solid")) +
  scale_linewidth_manual(values = c(1, 2.4)) +
  labs(x = "Days since acceptance", y = NULL, colour = NULL,
       linetype = NULL, linewidth = NULL)
```

{{% lectures/then %}}
Where do the days of these five belong?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Moving the days is not enough

For all 103 people we cut each patient with a new heart in two, a
waiting part without a death and a part that begins with the operation.

{{% lectures/table id="tbl-moved" %}}

<div class="table-scroll">

| Group                   | Deaths |   Days | Per 1,000 days |
|:------------------------|-------:|-------:|---------------:|
| Never got a heart       |     30 |  3,287 |            9.1 |
| Got one, all their days |     45 | 28,667 |            1.6 |
| Days spent waiting      |     30 |  5,956 |            5.0 |
| Days with a new heart   |     45 | 25,998 |            1.7 |

</div>

<!--slot-->
Table 1: All patients and the same deaths, with the days sorted in two ways.
{{% /lectures/table %}}

In <a href="#tbl-moved" class="quarto-xref">Table 1</a> the rate with a new heart goes from
0.17 of the other rate to
0.34. That still looks
like a large benefit.

[Danger need not stay level](/lectures/survival-analysis/hazard/), and here it
is highest soon after acceptance, when nearly everybody is waiting. So we
compare within the same stretch.

{{% lectures/table id="tbl-stretch" %}}

<div class="table-scroll">

| Since acceptance | Waiting | New heart |
|:-----------------|--------:|----------:|
| Day 1 to 30      |     8.3 |      10.1 |
| Day 31 to 90     |     6.9 |       6.8 |
| Day 91 to 365    |     2.7 |       1.6 |
| After a year     |     0.0 |       0.6 |

</div>

<!--slot-->
Table 2: Deaths for each 1,000 days, stretch by stretch since acceptance.
{{% /lectures/table %}}

Within each stretch of <a href="#tbl-stretch" class="quarto-xref">Table 2</a> the two are much closer. The counts are
small, and after a year nobody died on the waiting side.

{{% lectures/code %}}

``` r
before <- data.frame(id = j$id, start = 0,
  stop = ifelse(is.na(j$swap), j$days, j$swap),
  died = ifelse(is.na(j$swap), j$fustat, 0), heart = 0)
g <- j[!is.na(j$swap), ]
later <- data.frame(id = g$id, start = g$swap, stop = g$days,
  died = g$fustat, heart = 1)
rows <- rbind(before, later)
rows <- rows[order(rows$id, rows$start), ]
c(people = nrow(j), rows = nrow(rows), deaths = sum(rows$died))
```

    people   rows deaths 
       103    172     75 

``` r
tally <- function(deaths, days) {
  c(deaths = sum(deaths), days = round(sum(days)),
    per_1000 = 1000 * sum(deaths) / sum(days))
}
all_rates <- with(rows, rbind(
  never = tally(j$fustat[is.na(j$swap)], j$days[is.na(j$swap)]),
  ever = tally(g$fustat, g$days),
  waiting = tally(died[heart == 0], (stop - start)[heart == 0]),
  new_heart = tally(died[heart == 1], (stop - start)[heart == 1])))
round(all_rates, 2)
```

              deaths  days per_1000
    never         30  3287     9.13
    ever          45 28667     1.57
    waiting       30  5956     5.04
    new_heart     45 25998     1.73

``` r
pieces <- survSplit(Surv(start, stop, died) ~ ., data = rows,
                    cut = c(30, 90, 365), episode = "stretch")
pieces$len <- pieces$stop - pieces$start
s <- aggregate(cbind(died, len) ~ heart + stretch, pieces, sum)
s$per_1000 <- 1000 * s$died / s$len
s
```

      heart stretch died     len   per_1000
    1     0       1   17  2039.5  8.3353763
    2     1       1    6   591.5 10.1437025
    3     0       2    9  1308.0  6.8807339
    4     1       2   17  2508.0  6.7783094
    5     0       3    4  1509.0  2.6507621
    6     1       3   14  8979.0  1.5591937
    7     0       4    0  1099.0  0.0000000
    8     1       4    8 13920.0  0.5747126

{{% /lectures/code %}}

## Give every day its own label

A [Cox model](/lectures/survival-analysis/cox/) compares at each death, among
those still watched that day, the **risk set**. We give each of them the label
of that day.

{{% lectures/walkthrough id="2" %}}
Who was in the room when patient A died?
<!--slot-->

1.  A died on day 6. That day 94 people were still watched.

2.  12 of them had a new heart by then, and 82 were
    waiting.

3.  Give each person one slip in a hat. If a new heart made no difference, the
    chance that a death that day falls on somebody who has one is

    12 / 94 = 13 in 100

4.  By the end of the story, 68 of the same people are new-heart
    patients, which is 72 in 100.

5.  But 56 of those were still waiting. Had one of them died that
    day, the file would have called them never transplanted.

{{% lectures/result %}}

The room holds 12 people with a new heart, although
68 of them would get one in the end.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$P(\text{it is person } i) = \frac{r^{x_i(t)}}{\sum_j r^{x_j(t)}}$$

\(x_j(t)\) is 1 if person \(j\) has a new heart on day <span class="lc-nowrap">\(t\),</span> otherwise 0. The
sum runs over everybody in the room, and \(r\) is the hazard ratio.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
day <- five$days[1]
room <- j[j$days >= day, ]
now <- sum(!is.na(room$swap) & room$swap < day)
someday <- sum(room$transplant)
c(day = day, in_room = nrow(room), new_heart_by_then = now,
  new_heart_someday = someday,
  died_that_day = sum(room$days == day & room$fustat == 1))
```

                  day           in_room new_heart_by_then new_heart_someday 
                    6                94                12                68 
        died_that_day 
                    2 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

For the computer, a patient becomes one row for each label they carried.

{{% lectures/table id="tbl-rows" %}}

<div class="table-scroll">

| Patient |      Days | New heart | Died at end |
|:--------|----------:|:----------|:------------|
| A       |    0 to 6 | No        | Yes         |
| C       |   0 to 36 | No        | No          |
| C       |  36 to 39 | Yes       | Yes         |
| D       |   0 to 83 | No        | No          |
| D       | 83 to 219 | Yes       | Yes         |

</div>

<!--slot-->
Table 3: Three of our five, written as rows.
{{% /lectures/table %}}

A value that can change from row to row, like the new heart in <a href="#tbl-rows" class="quarto-xref">Table 3</a>, is
called a **time-dependent covariate**.

{{% lectures/keynumber %}}
1.14
<!--slot-->

is the hazard ratio for a new heart, once every day has its own label (95%
confidence interval 0.63 to 2.05).

{{% /lectures/keynumber %}}

If a new heart made no difference at all, a ratio at least this far from 1 would
turn up in about 67 studies in 100 (p = 0.67). That
does not show that it made none. The data allow danger cut by a third as well as
danger doubled.

{{% lectures/takeaway %}}

The ratio of 0.27 came from sorting people by the end of
their story. Labelled day by day it is 1.14, and the file
cannot say whether a new heart lengthened lives.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The rows, the model, and a ratio that changes
<!--slot-->

Mantel and Byar set out this way of comparing in 1974, on heart transplant
data.[^3] The hazard now depends on the value at the moment:

$$h(t \mid x) = h_0(t)\, e^{\beta\, x(t)}$$

Each death at time \(t_i\) contributes to the [partial
likelihood](/lectures/survival-analysis/cox/)

$$\frac{e^{\beta x_i(t_i)}}
  {\sum_{j \in R(t_i)} e^{\beta x_j(t_i)}}$$

A row from `start` to `stop` is in the risk set \(R(t)\) if
`start` \(< t \le\) `stop`. Only the last row of a person may hold their death.

The rows above are made in base R. `tmerge` builds them from the dates, and the
package also ships them ready made as `heart`.

**Conventions.** We add one day to everybody, so that somebody who died on the day
of acceptance was watched for one day. A person transplanted on day \(d\) counts
as waiting through that day. The one who died on the day of the operation gets
half a day with the new heart.

**Stretches by hand.** A Poisson regression of deaths on the new heart and the
four stretches, with the logarithm of the days as offset, is the model behind
<a href="#tbl-stretch" class="quarto-xref">Table 2</a>.

It gives 0.99 (0.57 to 1.72), close to the Cox model
with its far finer matching.

**Other traits.** Age, the year of acceptance and earlier heart surgery were all
known on day one, and go into the same rows.

The ratio is then 0.99 (0.54 to 1.83).

**Does one ratio do for all days?** If the unadjusted ratio
were the same all along, data straying from that at least as far as ours would
turn up in about 77 studies in 100
(p = 0.77), by the test of [What the Residuals
Say](/lectures/survival-analysis/checks/).

**Two reasons to cut time.** [When the Ratio
Changes](/lectures/survival-analysis/non-proportional/) cut everybody at the same times,
because the *effect* might change. Here each patient is cut on their own day,
because the *patient* changed. The two can be combined: an operation may be
dangerous at first and helpful later.

Against waiting, the ratio is 1.20 in the first 60 days
(0.64 to 2.27) and
0.97 afterwards (0.39 to
2.42). Another cut gives other numbers, so choose it before
looking. This file is too small to settle it.

**Copying a trial.** Records can copy a trial only if every label is known on
the day it is used. A label that changes means cutting the time there, or
starting the clock again on a day chosen in advance. See [The Trial We Could Not
Run](/lectures/causal-inference/target-trial/).

**For a paper.** "Transplantation was analysed as a time-dependent covariate in
a Cox model with time since acceptance (hazard ratio 1.14,
95% confidence interval 0.63 to 2.05). It was not allocated at random."

{{% lectures/code %}}

``` r
facts <- j[, c("id", "days", "swap", "fustat")]
built <- tmerge(facts, facts, id = id,
  death = event(days, fustat), new = tdc(swap))
by_tmerge <- coxph(Surv(tstart, tstop, death) ~ new, data = built)
ready <- coxph(Surv(start, stop, event) ~ transplant,
               data = heart)
round(rbind(ours = daily_hr, tmerge = ratio(by_tmerge),
            ready_made = ratio(ready)), 3)
```

                     2.5 % 97.5 %
    ours       1.136 0.629  2.049
    tmerge     1.136 0.629  2.049
    ready_made 1.136 0.629  2.049

``` r
pm <- glm(died ~ heart + factor(stretch) + offset(log(len)),
          family = poisson, data = pieces)
by_stretch <- exp(c(coef(pm)[["heart"]],
                    confint.default(pm)["heart", ]))
round(by_stretch, 2)
```

            2.5 % 97.5 % 
      0.99   0.57   1.72 

``` r
full <- merge(rows, j[, c("id", "age", "accept.dt", "surgery")])
full$year <- as.numeric(full$accept.dt -
                        as.Date("1967-11-01")) / 365.25
adj <- coxph(Surv(start, stop, died) ~ heart + age + year +
             surgery, data = full)
adj_hr <- ratio(adj)
round(adj_hr, 2)
```

            2.5 % 97.5 % 
      0.99   0.54   1.83 

``` r
zph <- cox.zph(daily)
zph
```

           chisq df    p
    heart  0.088  1 0.77
    GLOBAL 0.088  1 0.77

``` r
# split the days with a new heart, 60 days after the operation
hearts <- rows[rows$heart == 1, ]
at <- hearts$start + 60
early <- hearts
early$stop <- pmin(hearts$stop, at)
early$died <- hearts$died * (hearts$stop <= at)
late <- hearts[hearts$stop > at, ]
late$start <- late$start + 60
three <- rbind(cbind(rows[rows$heart == 0, ], phase = "wait"),
  cbind(early, phase = "early"), cbind(late, phase = "late"))
three$phase <- factor(three$phase, c("wait", "early", "late"))
by_phase <- coxph(Surv(start, stop, died) ~ phase, data = three)
phase_hr <- cbind(exp(coef(by_phase)), exp(confint(by_phase)))
round(phase_hr, 2)
```

                    2.5 % 97.5 %
    phaseearly 1.20  0.64   2.27
    phaselate  0.97  0.39   2.42

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
daily <- coxph(Surv(start, stop, died) ~ heart, data = rows)
daily_hr <- ratio(daily)
round(daily_hr, 2)
```

            2.5 % 97.5 % 
      1.14   0.63   2.05 

``` r
daily_p <- summary(daily)$coefficients[1, "Pr(>|z|)"]
daily_p
```

    [1] 0.6728806

{{% lectures/then %}}
The rows, the model, and a ratio that changes
{{% /lectures/then %}}
{{% /lectures/code %}}

## A heart that does nothing

How much of the first answer was the wait alone? To find out, we let the
computer make the patients. Each simulated person gets a day of death
and, independently, a day on which a heart would arrive. Whoever is still alive
then gets it, and it changes **nothing**.

We make 1,000 such programmes of 103 people, with waits and lifetimes
like the real ones, and analyse each in three ways (the third comes below).

<figure id="fig-nothing">
<img src="figures/fig-nothing-1.svg" alt="Three histograms of hazard ratios from simulated studies. With labels from the end of the story they pile up around 0.16, far below the truth of 1. With the label of each day, and with a start on day 30, they pile up around 1." loading="lazy">
<figcaption>Figure 3: 1,000 simulated programmes in which a new heart does nothing, so that the true ratio is 1 (solid line). The dotted line is the ratio that the real file gave with labels from the end.</figcaption>
</figure>

The top panel of <a href="#fig-nothing" class="quarto-xref">Figure 3</a> sorts by the end of the story. The middle
programme reports a ratio of
0.16 for a heart that does nothing. In
every one of the 1,000
the gap would pass the usual test for a real benefit.

{{% lectures/keynumber %}}
96 in 100
<!--slot-->

simulated programmes with a heart that does nothing gave a ratio as low as the
real file's 0.27, or lower.

{{% /lectures/keynumber %}}

So the real ratio of 0.27 is no evidence that the hearts
helped. With the label of each day, the simulated answer comes back to
1.01.

{{% lectures/deeper %}}
What went into the simulation
<!--slot-->

The time to death without a new heart is a Weibull fitted to the waiting days of
the real file. Its shape, 0.65, means a danger that falls as time
goes on. The time until a heart arrives is a second Weibull, and the watch ends in
April 1974 for everybody, as it did. A programme has on average
70 new hearts and
88 deaths, against 69 and
75 in the file. It is a sketch, not a copy.

The method with the label of the day should raise a false alarm about 5 times
in 100. It does so 5.2 times in 100.

How large the false benefit is depends on the shape of the danger. Here the same
is run with a danger that stays level, with the same middle lifetime.

The middle ratio is then 0.25: still a large benefit from
nothing, though a smaller one. Suissa showed the same pattern for rates: the bias
grows with the immortal time, and is stronger when the danger falls.

{{% lectures/code %}}

``` r
half <- scale * log(2)^(1 / shape) # middle lifetime, days
set.seed(91)
level <- replicate(1000, programme(1, half / log(2)))
level_mid <- median(level["ever", ])
round(level_mid, 2)
```

    [1] 0.25

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The doctor's plan has the same design. Everybody who dies before a prescription
could be written is counted against the other side. The doctor takes the sheet
back.

"Who did better is the wrong question," says the doctor. "From which day did
each of them carry the label? And who could never have carried it?"

"There are ways," says the statistician, who until now has mostly asked. "Cut the
records into rows, as we did. Stand on one day and look only back. Or let lots
decide who gets the drug, on a day we name."

{{% lectures/code %}}

``` r
# time to death without a new heart, and time to a heart
w <- rows[rows$heart == 0, ]
alive_fit <- survreg(Surv(stop, died) ~ 1, data = w)
waits <- survreg(Surv(stop, !is.na(j$swap)) ~ 1, data = w)
watch <- as.numeric(as.Date("1974-04-01") - j$accept.dt) + 1

# one SIMULATED programme; the new heart does nothing
programme <- function(shape, scale, n = nrow(j)) {
  death <- ceiling(rweibull(n, shape, scale))
  wait <- ceiling(rweibull(n, 1 / waits$scale,
                           exp(coef(waits))))
  end <- pmin(death, sample(watch, n, replace = TRUE))
  died <- as.numeric(end == death)
  got <- wait < end
  two <- data.frame(start = c(rep(0, n), wait[got]),
    stop = c(ifelse(got, wait, end), end[got]),
    died = c(ifelse(got, 0, died), died[got]),
    heart = rep(0:1, c(n, sum(got))))
  on <- end > 30 # still there on day 30
  had <- (got & wait <= 30)[on]
  by_end <- coxph(Surv(end, died) ~ got)
  by_day <- coxph(Surv(start, stop, died) ~ heart, data = two)
  by_mark <- coxph(Surv(end[on] - 30, died[on]) ~ had)
  c(ever = exp(coef(by_end))[[1]], daily = exp(coef(by_day))[[1]],
    day30 = exp(coef(by_mark))[[1]], hearts = sum(got),
    deaths = sum(died),
    false_win = coef(by_end)[[1]] < 0 &&
      summary(by_end)$coefficients[1, 5] < 0.05,
    daily_alarm = summary(by_day)$coefficients[1, 5] < 0.05)
}
set.seed(90)
shape <- 1 / alive_fit$scale
scale <- exp(coef(alive_fit))[[1]]
sims <- replicate(1000, programme(shape, scale))
middle <- apply(sims[1:3, ], 1, median)
spread <- quantile(sims["ever", ], c(0.025, 0.975))
round(rbind(middle), 2)
```

           ever daily day30
    middle 0.16  1.01     1

``` r
round(spread, 2)
```

     2.5% 97.5% 
     0.08  0.28 

``` r
round(rowMeans(sims[c("hearts", "deaths", "false_win",
                      "daily_alarm"), ]), 3)
```

         hearts      deaths   false_win daily_alarm 
         69.641      87.542       1.000       0.052 

``` r
as_low <- mean(sims["ever", ] <= ever_hr[1])
as_low
```

    [1] 0.96

``` r
ways <- c("Ever got a heart", "Label of the day",
          "Start on day 30")
many <- data.frame(ratio = c(t(sims[1:3, ])[, 1:3]),
  way = factor(rep(ways, each = ncol(sims)), ways))
ggplot(many, aes(ratio)) +
  geom_histogram(bins = 45, fill = "#0f7981", colour = "white") +
  geom_vline(xintercept = 1) +
  geom_vline(data = data.frame(way = factor(ways[1], ways)),
             aes(xintercept = ever_hr[1]), linetype = "dotted",
             linewidth = 1.1, colour = "#8a4b00") +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2)) +
  facet_wrap(~way, ncol = 1) +
  labs(x = "Hazard ratio, new heart against none",
       y = "Simulated studies")
```

{{% lectures/then %}}
What went into the simulation
{{% /lectures/then %}}
{{% /lectures/code %}}

## Pick a day and start there

The trouble was a label that used the future. So stand on one day, say day 30,
and look only back. Who is still watched, and which of them has a new heart *by
now*? Count survival from that day on, and never change the label. This is a
**landmark analysis**.[^4]

<figure id="fig-landmark">
<img src="figures/fig-landmark-1.svg" alt="Two panels of step curves. Counted from day 30, the curves of 33 people with a new heart and 46 without cross early and then stay fairly close. Counted from day 90, the curve with a new heart lies above the curve of the 11 people without one." loading="lazy">
<figcaption>Figure 4: Survival counted from a landmark day, for those alive then, by whether they had a new heart by that day.</figcaption>
</figure>
{{% lectures/table id="tbl-landmark" %}}

<div class="table-scroll">

| Start  | With heart | Ratio | 95% interval |
|:-------|-----------:|------:|-------------:|
| Day 30 |   33 of 79 |  1.05 | 0.61 to 1.83 |
| Day 60 |   45 of 64 |  0.81 | 0.41 to 1.60 |
| Day 90 |   40 of 51 |  0.57 | 0.23 to 1.45 |

</div>

<!--slot-->
Table 4: The same question asked on three landmark days.
{{% /lectures/table %}}

The side without a heart on day 30 includes 30 people
who got one later, which blurs the contrast.

Read down <a href="#tbl-landmark" class="quarto-xref">Table 4</a>. The later the day, the lower the ratio. By day 90 only
11 people are on the side without,
and the other side has already lost many who died soon after an operation. Each
day asks about different people. Every interval holds 1 with room to spare.

The price of a landmark analysis is that the day is a choice. Make it before
looking. Ours we made with the file open.

{{% lectures/deeper %}}
More landmark days
<!--slot-->
{{% lectures/table id="tbl-many" %}}

<div class="table-scroll">

| Day | With heart | Ratio | 95% interval |
|----:|-----------:|------:|-------------:|
|   7 |   13 of 92 |  1.68 | 0.88 to 3.23 |
|  14 |   21 of 88 |  1.44 | 0.81 to 2.56 |
|  30 |   33 of 79 |  1.05 | 0.61 to 1.83 |
|  45 |   41 of 68 |  1.01 | 0.55 to 1.87 |
|  60 |   45 of 64 |  0.81 | 0.41 to 1.60 |
|  90 |   40 of 51 |  0.57 | 0.23 to 1.45 |
| 120 |   37 of 46 |  0.53 | 0.19 to 1.46 |
| 180 |   35 of 41 |  1.20 | 0.27 to 5.23 |

</div>

<!--slot-->
Table 5: Eight landmark days.
{{% /lectures/table %}}

The ratios run from 0.53 to
1.68. Somebody who wanted a particular answer could pick
a day for it. A landmark analysis also gives an ordinary Kaplan-Meier curve from
the landmark day, which is its strength. It discards everybody who died or left
before that day, and it ignores every change after it.

{{% lectures/code %}}

``` r
more <- t(sapply(c(7, 14, 30, 45, 60, 90, 120, 180), at_day))
colnames(more)[6:8] <- c("hr", "low", "high")
round(more[, c("day", "people", "with_heart", "hr", "low",
               "high")], 2)
```

         day people with_heart   hr  low high
    [1,]   7     92         13 1.68 0.88 3.23
    [2,]  14     88         21 1.44 0.81 2.56
    [3,]  30     79         33 1.05 0.61 1.83
    [4,]  45     68         41 1.01 0.55 1.87
    [5,]  60     64         45 0.81 0.41 1.60
    [6,]  90     51         40 0.57 0.23 1.45
    [7,] 120     46         37 0.53 0.19 1.46
    [8,] 180     41         35 1.20 0.27 5.23

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# those still watched after day L, labelled as of day L
standing <- function(L) {
  d <- j[j$days > L, ]
  d$had <- as.numeric(!is.na(d$swap) & d$swap <= L)
  d$on <- d$days - L
  d
}
at_day <- function(L) {
  d <- standing(L)
  fit <- coxph(Surv(on, fustat) ~ had, data = d)
  c(day = L, people = nrow(d), with_heart = sum(d$had),
    got_one_later = sum(d$had == 0 & d$transplant == 1),
    deaths = sum(d$fustat), hr = ratio(fit))
}
marks <- t(sapply(c(30, 60, 90), at_day))
colnames(marks)[6:8] <- c("hr", "low", "high")
round(marks, 2)
```

         day people with_heart got_one_later deaths   hr  low high
    [1,]  30     79         33            30     52 1.05 0.61 1.83
    [2,]  60     64         45            11     39 0.81 0.41 1.60
    [3,]  90     51         40             5     26 0.57 0.23 1.45

``` r
panel <- paste("From day", c(30, 90))
both <- do.call(rbind, lapply(1:2, function(i) {
  d <- standing(c(30, 90)[i])
  f <- survfit(Surv(on, fustat) ~ had, data = d)
  s <- summary(f, times = 0:700, extend = TRUE)
  data.frame(on = s$time, alive = 100 * s$surv,
    group = ifelse(s$strata == "had=1", "New heart by then",
                   "Not yet"),
    panel = panel[i])
}))
ggplot(both, aes(on, alive, colour = group)) +
  geom_line(aes(linetype = group), linewidth = 0.9) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  facet_wrap(~panel, ncol = 1) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Days after the landmark day", y = "Still alive (%)",
       colour = NULL, linetype = NULL)
```

{{% lectures/then %}}
More landmark days
{{% /lectures/then %}}
{{% /lectures/code %}}

## Values that move while we watch

A patient on the drug would come back for blood tests, and the doctor asks what
to do with a value that changes at each visit. The liver patients of [the Mayo
Clinic trial](/lectures/survival-analysis/cox/) had such tests, among them
**bilirubin**, a pigment that builds up when the liver fails.

<figure id="fig-bili">
<img src="figures/fig-bili-1.svg" alt="Four small panels of bilirubin over years on a doubling scale. Patient P rises steeply before death within about two years. Patient Q stays low for years and then rises before death. Patient R stays low and dies all the same. Patient S rises slowly and is alive when last seen." loading="lazy">
<figcaption>Figure 5: Bilirubin of four patients. Each step holds the last value until the next visit. A cross is a death, a circle means alive when last seen.</figcaption>
</figure>

Now there is a new row at each visit.

Each doubling of the day-one value goes with a hazard
2.09 times as high. Each doubling of the latest value
goes with one 2.44 times as high
(2.18 to 2.74, a 95%
confidence interval).

The model holds each value until the next visit, though disease does not wait for
appointments. And a row may use only what was known on its first day, never a
line drawn towards a later result.

{{% lectures/code %}}

``` r
# every visit of the trial's patients; status 2 is death
seen <- pbcseq
last <- !duplicated(seen$id, fromLast = TRUE)
seen$until <- ifelse(last, seen$futime, c(seen$day[-1], 0))
seen$dies <- as.numeric(last & seen$status == 2)
first <- seen[!duplicated(seen$id), ]
c(patients = nrow(first), visits = nrow(seen),
  deaths = sum(seen$dies))
```

    patients   visits   deaths 
         312     1945      140 

``` r
c(rows_that_go_backwards = sum(seen$until <= seen$day))
```

    rows_that_go_backwards 
                         0 

``` r
ids <- c(17, 8, 6, 2) # picked by hand
who <- paste("Patient", c("P", "Q", "R", "S"))
four <- seen[seen$id %in% ids, ]
four$name <- factor(who[match(four$id, ids)], who)
ends <- four[!duplicated(four$id, fromLast = TRUE), ]
ends$end <- ifelse(ends$status == 2, "Died", "Alive")
path <- rbind(four[, c("name", "day", "bili")],
  data.frame(name = ends$name, day = ends$futime,
             bili = ends$bili))
path <- path[order(path$name, path$day), ]
ggplot(path, aes(day / 365.25, bili)) +
  geom_step(colour = "#0f7981", linewidth = 0.9) +
  geom_point(data = four, size = 2) +
  geom_point(data = ends, aes(x = futime / 365.25, shape = end),
             size = 3.5, stroke = 1.4, colour = "#161c26") +
  scale_shape_manual(values = c(Died = 4, Alive = 1)) +
  scale_y_log10(breaks = c(0.5, 1, 2, 5, 10)) +
  facet_wrap(~name, ncol = 2) +
  labs(x = "Years", y = "Bilirubin (mg/dL)", shape = NULL)
```

``` r
start <- coxph(Surv(futime, status == 2) ~ log2(bili),
               data = first)
moving <- coxph(Surv(day, until, dies) ~ log2(bili), data = seen)
bili_hr <- rbind(day_one = ratio(start),
                 latest = ratio(moving))
round(bili_hr, 2)
```

                 2.5 % 97.5 %
    day_one 2.09  1.84   2.37
    latest  2.44  2.18   2.74

{{% /lectures/code %}}

## Inside the patient or outside

The weather and the date go on whether or not this patient is alive. They are
**external**. Bilirubin is measured *in* the patient, exists only while the
patient is alive, and responds to the illness. It is **internal**.[^5]

That has a price. From day one, such a model cannot draw a survival curve for a
person. A curve for five years would need five years of their bilirubin, and
whoever had that would know they had lived. A landmark analysis can still draw one
from the landmark day.

{{% lectures/deeper %}}
Joint models, in brief
<!--slot-->

The latest value explains the deaths far better than the day-one value: on the
same 140 deaths and the same rooms, the log partial likelihood
rises from −660 to −583. (This record of
visits follows the patients longer than the day-one file, and so holds more
deaths.)

The rows treat each blood test as exact and unchanged until the next. A **joint
model** drops both pretences. It fits two things at once: a path for the value in
each patient, with that patient's own level and slope, and a hazard that depends
on where the path is now.[^6]

A rising bilirubin may also be the route by which a treatment works, and holding
it equal then hides the effect. A new heart is awkward too, because a doctor
decides it and only a living patient can get it. When treatment answers to how
the patient is doing, see [The Doctor
Reacts](/lectures/causal-inference/time-varying/).

The path smooths out the noise of single tests and fills the gaps between visits.
For a patient still alive it can give a forecast that is redone at each visit.
The price is a model for the path, which can be wrong, and more computing. In R
the packages `JM` and `JMbayes2` fit such models. They are not among the tools of
this course, so we fit none.

{{% /lectures/deeper %}}

## Under the blank line

With every day under its own label, the ratio for a new heart is
1.14 (0.63 to 2.05). The file cannot say whether the
operation lengthened lives or shortened them. Nobody drew lots for the hearts.
Who got one, and when, depended on donors and on decisions that are not all in
the file, and anyone who died before being accepted is not in it at all. These
people were treated between 1967 and 1974, so nothing here says what a heart
transplant does for anybody today. The model also takes for granted one ratio
for all days, and that people who left the watch fared like those who stayed.

The doctor rules a line through the plan. Under the blank that was never filled
in, the doctor writes that a label must be known on the day it is used.

[^1]: Crowley, J., & Hu, M. (1977). Covariance analysis of heart
    transplant survival data. *Journal of the American Statistical Association*,
    72(357), 27-36. <https://doi.org/10.1080/01621459.1977.10479903>

[^2]: Suissa, S. (2008). Immortal time bias in pharmacoepidemiology.
    *American Journal of Epidemiology*, 167(4), 492-499.
    <https://doi.org/10.1093/aje/kwm324>

[^3]: Mantel, N., & Byar, D. P. (1974). Evaluation of response-time data
    involving transient states: an illustration using heart-transplant data.
    *Journal of the American Statistical Association*, 69(345), 81-86.
    <https://doi.org/10.1080/01621459.1974.10480131>

[^4]: Anderson, J. R., Cain, K. C., & Gelber, R. D. (1983). Analysis of
    survival by tumor response. *Journal of Clinical Oncology*, 1(11), 710-719.
    <https://doi.org/10.1200/jco.1983.1.11.710>

[^5]: Fisher, L. D., & Lin, D. Y. (1999). Time-dependent covariates in the
    Cox proportional-hazards regression model. *Annual Review of Public Health*,
    20(1), 145-157. <https://doi.org/10.1146/annurev.publhealth.20.1.145>

[^6]: Rizopoulos, D. (2012). *Joint Models for Longitudinal and
    Time-to-Event Data*. Chapman and Hall/CRC.
    <https://doi.org/10.1201/b12208>
