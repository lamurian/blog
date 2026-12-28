---
title: Would It Happen Again?
description: >-
  Before the team publishes, the psychologist asks it to attack its own result.
  We run every defensible analysis of the simulated trial, rehearse the next one
  on the computer, and write what the clinic may say to a patient with chest
  pain and no heart disease found.
date: 2023-10-14T00:00:00.000Z
weight: 160
tags:
  - psychology
  - replication
  - power
  - r
math: true
aliases:
  - /lectures/stats-in-psych/replication/
  - /lectures/stats-in-psych/replication/slide/
params:
  kind: lecture
---


The doctor has written a draft and wants it sent. It reports that in the
[practice trial](/lectures/psychological-statistics/constructs/#is-three-points-a-lot),
counselling against friendly phone calls,[^1] the counselled patients ended
with a lower depression score (PHQ-9, 0 to 27), and it proposes counselling for
everybody. The director, holding the budget, asks what that would cost. The
psychologist reads to the end and asks, "Would it happen again?"

The job of attacking the draft falls to you, who look after the numbers at this
heart clinic (see the
[first chapter](/lectures/psychological-statistics/constructs/)). Nothing that
survives can show that counselling works.

## A small p-value is not a promise

"The p-value is below 0.001," says the doctor. "So it will happen again." A
**p-value** says how often a gap this large or larger would turn up if
counselling made no difference. It says nothing about a second study.

Take a study that lands exactly on the usual line for "significant", p = 0.05.
Suppose, generously, that its gap is the true one, and run it again at the same
size. Chance pushes the new result up or down. The truth sits on the line, so the
repeat falls on either side of it, like a tossed coin.

So a repeat is "significant" half the time, far short of the 95 times in 100
that the doctor had in mind. After p = 0.01 it is 73 times in 100, and after
p = 0.001 it is 91, if the next study is
alike and the first estimate was not lucky. This chance of finding an effect that
is really there is called [**power**](/lectures/statistics/power/).[^2]

{{% lectures/code %}}

``` r
p <- c(0.05, 0.01, 0.001)
z <- qnorm(1 - p / 2) # how far out the first result was
setNames(round(pnorm(z - qnorm(0.975)), 2), p)
```

     0.05  0.01 0.001 
     0.50  0.73  0.91 

{{% /lectures/code %}}

## A hundred studies, done again

The Open Science Collaboration repeated 100 studies from three psychology
journals, with high power.[^3]

{{% lectures/keynumber %}}
36%
<!--slot-->

of the repeats had a "significant" result. Of the original studies, 97% had one.

{{% /lectures/keynumber %}}

Their effects were on average half as large. A repeat can fail by chance, since
even with 80% power one repeat in five misses a real effect. The first estimate may have
been too large, or the people may differ. One of the studies may be weak,
mistaken or, rarely, made up. One failed **replication** cannot tell these apart.
"It did not replicate, so it was fraud" is as wrong as the doctor's promise.

## Try enough and something turns up

A second reason needs no bad intention. Picture a poor archer who shoots at a
barn wall and then paints the target around the arrow. An analyst does the same
in sensible steps, such as trying another outcome, allowing for sex or dropping
those who missed sessions. Each can be defended. The trouble is choosing after seeing which one
"works". This is **the garden of forking paths**. Try it on a
computer-made study where the treatment does nothing.

{{% lectures/walkthrough id="1" %}}
How often does a study of nothing find something?
<!--slot-->

1.  Invent a study with two groups of 40, 1,000 times over. With one analysis
    chosen beforehand, some still say p below 0.05: **false alarms**.

    58 of 1,000

2.  Measure depression, anxiety and their sum, and report whichever works.

    103 of 1,000

3.  Allow for sex and the starting score, or not, as you please.

    148 of 1,000

4.  Keep everybody, or only those with at least 8 sessions, or drop extreme
    scores. That makes 18 analyses of one study.

    222 of 1,000

{{% lectures/result %}}

The best of 18 analyses "finds" something in
22% of studies of nothing, although a
single test at this level should do so in about 5%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
no_effect <- function(n = 40) {
  distress <- rnorm(2 * n)
  noisy <- function() distress + rnorm(2 * n)
  data.frame(arm = rep(0:1, each = n), # the arm does nothing
             sex = rbinom(2 * n, 1, 0.5), start = noisy(),
             dep = noisy(), anx = noisy(),
             sessions = rbinom(2 * n, 12, 0.75))
}
```

``` r
outcomes <- c("dep", "anx", "I(dep + anx)")
models <- c(paste(outcomes, "~ arm"),
            paste(outcomes, "~ arm + start + sex"))
all_p <- function(d) {
  who <- list(everybody = d,
    regulars = subset(d, sessions >= 8),
    no_outliers = subset(d, abs(scale(dep)) < 2 &
                            abs(scale(anx)) < 2))
  sapply(who, function(g) sapply(models, function(m)
    summary(lm(as.formula(m), g))$coefficients["arm", 4]))
}
set.seed(2026)
forks <- replicate(1000, all_p(no_effect()))
found <- function(rows, cols) {
  mean(apply(forks[rows, cols, , drop = FALSE], 3, min) < 0.05)
}
alarms <- c(planned_one = found(1, 1),
  three_outcomes = found(1:3, 1), and_adjustment = found(1:6, 1),
  and_patients = found(1:6, 1:3))
alarms
```

       planned_one three_outcomes and_adjustment   and_patients 
             0.058          0.103          0.148          0.222 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Simulations and two experiments by Simmons, Nelson and Simonsohn showed the
same.[^4]

## Every road through our trial

The practice trial offered choices too. Before the data came, the psychologist had
written down one analysis, the change from week 0 to week 12. To see what the
other choices would have done, we show every sensible road. A **multiverse analysis** repeats the analysis under every reasonable choice, to
see how much the answer depends on the choosing.[^5]

We vary what is compared, who counts, and what else is allowed for, which makes
36 analyses. Each gives a **gap** at week 12: counselling minus
phone calls, in points. Below zero means that counselled patients did better.
Each has its 95% confidence interval.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Top: points with vertical intervals rising gently from left to right, from about minus 2.9 to minus 2.4. Every interval lies wholly below the zero line. The triangle is the leftmost point. Bottom: rows of squares for what is compared, which patients, other facts and therapists. Week 12 alone and weekly averages on finishers gather on the right, nearer zero; straight lines on everybody and the change since week 0 gather on the left." loading="lazy">
<figcaption>Figure 1: Practice trial (simulated), the gap in every analysis, with 95% intervals. Squares show the choices made; the triangle was written down first.</figcaption>
</figure>

In <a href="#fig-curve" class="quarto-xref">Figure 1</a> every interval lies below zero, so the direction does not depend on
these choices, though the size does. The analysis written down first, the
triangle, finds as large a gap as any. It was chosen first, so an honest report
gives it as planned, adds that the other roads mostly find less, and shows
beside it the
2.75
points between patients who started at the same score. In
34 of the 36, the interval also includes gaps
smaller than 2 points, the smallest that the psychologist thinks [worth
having](/lectures/psychological-statistics/effect/).

The picture does **not** show what all roads share, which is the same patients,
therapists and questionnaire and the same invented answers. If patients reported
better scores because they knew they were counselled, or if the
70 who left fared far worse than their last scores
suggest, every analysis is wrong together.

{{% lectures/takeaway %}}

All 36 analyses favour counselling, by
2.4 to 2.9
points, and 34 of them cannot rule out less than 2. They
are still one invented study.

{{% /lectures/takeaway %}}

So "they all agree, so it is true" is a misreading, because a multiverse tests
our choices and leaves the data as they were. Since we drew it after seeing the
results, it is also **exploratory**, found by looking.

{{% lectures/deeper %}}
The analyses choice by choice, and a real trial that is less kind
<!--slot-->

[Would You Believe This Study?](/lectures/biostatistics/appraisal/) met a cousin
of the forking paths, many questions asked of one folder. Here one question is
asked in many ways, and earlier chapters used several of them: week 12 alone in [How Big Is a
Point?](/lectures/psychological-statistics/effect/), the change and ANCOVA in [Two Groups,
Many Visits](/lectures/psychological-statistics/anova/), a mixed model in [Patients Belong
to Therapists](/lectures/psychological-statistics/mixed/). What is compared matters most: week 12 alone gives
2.4 points on average and the change
since week 0 gives 2.8, mostly because the
counselled patients happened to start a little higher.

Five things are compared: the week 12 score alone; the change from week 0;
**ANCOVA**, which compares week 12 scores of patients who started equal; and two
**mixed models**, which follow each patient over all 13 weekly scores, one with
straight lines and one with its own average for each week. Only the mixed models
can use patients who left. The other facts are age, sex, heart disease, travel
time, stress and insomnia, all from before the trial, allowed for or not.
Therapists can be ignored, given a level of their own, or, in the mixed models,
their own effect of counselling too.

{{% lectures/table %}}
<div class="table-scroll">

| Compared        | Patients  | Counselled lower by (95% interval) |
|:----------------|:----------|-----------------------------------:|
| Week 12 alone   | Finished  |                2.45 (1.37 to 3.54) |
| Change          | Finished  |                2.93 (1.99 to 3.87) |
| Week 0 allowed  | Finished  |                2.75 (1.89 to 3.61) |
| Straight lines  | Finished  |                2.62 (1.55 to 3.68) |
| Straight lines  | Everybody |                2.87 (1.91 to 3.83) |
| Weekly averages | Finished  |                2.42 (1.28 to 3.56) |
| Weekly averages | Everybody |                2.61 (1.56 to 3.66) |

</div>
<!--slot-->
Seven of the analyses: no other facts allowed for. Change means since week 0; week 0 allowed is ANCOVA.
{{% /lectures/table %}}

In the mixed models, keeping everybody gives
2.72 points on average, finishers only
2.59. Allowing for the other facts narrows the
intervals, from 2.08 to
1.79 points wide. The therapist terms barely move
them. In 7 of the 36 fits the data could not pin
down everything we asked about therapists (a "singular" fit). We keep those fits
and say so.

Another outcome is the share who improved by 5 points or more. It is not counted
in points, so it cannot join the picture.

Among those who finished,
52% of counselled patients got
5 points better, against
30% of the others. Plausible values
for the difference run from 9 to
36 percentage points (a 95% confidence interval).

In a paper the multiverse would read like this:

> In a simulated trial, we repeated the analysis in 36 ways that
> differed in model, patients, covariates and treatment of therapists. The gap
> at week 12 (counselling minus calls) ranged from
> -2.93 to -2.40
> PHQ-9 points, and all 95% intervals excluded zero. These analyses were not
> planned and are reported as exploratory.

**A real trial is less kind.**

Real data can leave less room. A **real** trial with 100 patients tried Beating
the Blues, a computer program for a talking therapy, against usual care.[^6]
Suppose the program made no difference. Leave out the patients' antidepressants
and how long they had been depressed, and a gap this large would turn up in
about 5 trials in 100. Allow for them, and it is about
17. Only the first is called "significant", and
neither shows that the program does nothing. Whoever reports one should report
the other.

Depression was measured with another questionnaire, the Beck Depression
Inventory, where higher is worse. The two facts are whether a patient took
antidepressants, and how long the
depression had already lasted. Each analysis is a mixed model.

{{% lectures/table %}}
<div class="table-scroll">

| Allowed for          | Program lower by (points) |     p |
|:---------------------|--------------------------:|------:|
| Neither              |                       3.3 | 0.048 |
| Antidepressants      |                       2.4 | 0.168 |
| Length of depression |                       3.2 | 0.053 |
| Both                 |                       2.4 | 0.171 |

</div>
<!--slot-->
A real trial: the verdict depends on what is allowed for.
{{% /lectures/table %}}

The gap moves from 2.4 to
3.3 points, and allowing for
antidepressants does most of the moving.

{{% lectures/code %}}

``` r
hits <- with(done, tapply(phq - end >= 5, arm, sum))
patients <- as.vector(table(done$arm))
round(hits / patients, 2)
```

          calls counselling 
           0.30        0.52 

``` r
apart <- prop.test(rev(hits), rev(patients))$conf.int
round(apart[1:2], 2) # counselling minus calls, 95% interval
```

    [1] 0.09 0.36

``` r
blues <- read.csv("../../data/beatblues.csv") # real patients
blues$treatment <- factor(blues$treatment, c("usual", "program"))
months <- c(2, 3, 5, 8)
long <- reshape(blues, direction = "long", idvar = "patient",
  varying = paste0("bdi_", months), v.names = "bdi",
  timevar = "month", times = months)
sets <- c(none = "", drug = "+ drug", episode = "+ episode",
          both = "+ drug + episode")
real <- sapply(sets, function(extra) {
  f <- paste("bdi ~ bdi_0 + month + treatment", extra,
             "+ (1 + month | patient)")
  fit <- lmerTest::lmer(as.formula(f), long)
  est <- summary(fit)$coefficients["treatmentprogram", ]
  c(gap = est[[1]], p = est[[5]])
})
round(real, 3)
```

          none   drug episode   both
    gap -3.261 -2.372  -3.217 -2.367
    p    0.048  0.168   0.053  0.171

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(lme4)
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
therapy$arm <- factor(therapy$arm, c("calls", "counselling"))
therapy$counselled_week <- with(therapy,
  week * (arm == "counselling"))
therapy$after <- as.numeric(therapy$counselled_week > 0)
one <- subset(therapy, week == 0) # one row a patient
one$end <- therapy$phq[therapy$week == 12]
one$change <- one$end - one$phq
done <- subset(one, !is.na(end))
c(patients = nrow(one), with_week_12 = nrow(done))
```

        patients with_week_12 
             302          232 

``` r
roads <- rbind(
  expand.grid(stringsAsFactors = FALSE,
    analysis = c("week 12 only", "change score", "ANCOVA"),
    patients = "complete", covariates = c("no", "yes"),
    therapists = c("ignored", "level")),
  expand.grid(stringsAsFactors = FALSE,
    analysis = c("straight lines", "weekly means"),
    patients = c("complete", "everybody"),
    covariates = c("no", "yes"),
    therapists = c("ignored", "level", "level and effect")))
nrow(roads)
```

    [1] 36

``` r
formulas <- c("week 12 only" = "end ~ arm",
  "change score" = "change ~ arm", "ANCOVA" = "end ~ phq + arm",
  "straight lines" = "phq ~ week * arm + (1 + week | patient)",
  "weekly means" =
    "phq ~ factor(week) * arm + (1 + week | patient)")
road <- function(analysis, patients, covariates, therapists) {
  mixed <- analysis %in% c("straight lines", "weekly means")
  f <- formulas[[analysis]]
  if (covariates == "yes") f <- paste(f,
    "+ age + sex + disease + travel + stress + insomnia")
  if (therapists == "level") f <- paste(f, "+ (1 | therapist)")
  if (therapists == "level and effect") f <- paste(f,
    if (analysis == "straight lines")
      "+ (1 + counselled_week | therapist)"
    else "+ (1 + after | therapist)")
  data <- if (mixed) therapy else done
  if (patients == "complete")
    data <- subset(data, patient %in% done$patient)
  fit <- if (mixed || therapists != "ignored") {
    suppressMessages(lmer(as.formula(f), data,
      control = lmerControl(optimizer = "bobyqa")))
  } else lm(as.formula(f), data)
  b <- if (inherits(fit, "lm")) coef(fit) else fixef(fit)
  w <- 0 * b # which coefficients add up to the gap at week 12
  w["armcounselling"] <- 1
  if (analysis == "straight lines") w["week:armcounselling"] <- 12
  if (analysis == "weekly means")
    w["factor(week)12:armcounselling"] <- 1
  gap <- sum(w * b)
  se <- sqrt(drop(t(w) %*% as.matrix(vcov(fit)) %*% w))
  data.frame(gap, low = gap - 1.96 * se, high = gap + 1.96 * se,
             flat = !inherits(fit, "lm") && isSingular(fit))
}
roads <- cbind(roads, do.call(rbind, Map(road, roads$analysis,
  roads$patients, roads$covariates, roads$therapists)))
rownames(roads) <- NULL
mixed_row <- roads$analysis %in%
  c("straight lines", "weekly means")
usual <- roads$covariates == "no" &
  roads$therapists == ifelse(mixed_row, "level", "ignored")
cbind(roads[usual, c("analysis", "patients")],
      round(roads[usual, c("gap", "low", "high")], 2))
```

             analysis  patients   gap   low  high
    1    week 12 only  complete -2.45 -3.54 -1.37
    2    change score  complete -2.93 -3.87 -1.99
    3          ANCOVA  complete -2.75 -3.61 -1.89
    21 straight lines  complete -2.62 -3.68 -1.55
    22   weekly means  complete -2.42 -3.56 -1.28
    23 straight lines everybody -2.87 -3.83 -1.91
    24   weekly means everybody -2.61 -3.66 -1.56

``` r
library(ggplot2)
roads <- roads[order(roads$gap), ]
roads$rank <- seq_len(nrow(roads))
roads$planned <- with(roads, analysis == "change score" &
  covariates == "no" & therapists == "ignored")
title <- "Gap in PHQ-9 points"
top <- ggplot(cbind(roads, part = title), aes(rank, gap)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_linerange(aes(ymin = low, ymax = high),
                 colour = "grey55") +
  geom_point(aes(shape = planned, size = planned)) +
  scale_shape_manual(values = c(16, 17)) +
  scale_size_manual(values = c(2, 4)) +
  scale_y_continuous(breaks = c(0, -2, -4)) +
  facet_wrap(~part) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none", axis.text.x = element_blank(),
        panel.grid.major.x = element_blank())
parts <- c("analysis", "patients", "covariates", "therapists")
dots <- do.call(rbind, lapply(parts, function(v)
  data.frame(rank = roads$rank, part = v, choice = roads[[v]])))
dots$part <- factor(dots$part, parts, c("What is compared",
  "Which patients", "Six other facts allowed for", "Therapists"))
words <- c("week 12 only" = "Week 12 alone",
  "change score" = "Change", "ANCOVA" = "Week 0 allowed",
  "straight lines" = "Straight lines",
  "weekly means" = "Weekly averages",
  "complete" = "Finished", "everybody" = "Everybody",
  "no" = "No", "yes" = "Yes", "ignored" = "Ignored",
  "level" = "Level", "level and effect" = "Level + effect")
dots$choice <- factor(dots$choice, rev(names(words)), rev(words))
bottom <- ggplot(dots, aes(rank, choice)) +
  geom_point(shape = 15, size = 1.8) +
  facet_wrap(~part, ncol = 1, scales = "free_y") +
  labs(x = "36 analyses, sorted by the gap", y = NULL) +
  theme(axis.text.x = element_blank(),
        panel.grid.major.x = element_blank())
both <- rbind(ggplotGrob(top), ggplotGrob(bottom))
panels <- both$layout$t[grep("^panel", both$layout$name)]
both$heights[panels] <- grid::unit(c(6, 5, 2, 2, 3), "null")
grid::grid.newpage()
grid::grid.draw(both)
```

``` r
c(analyses = nrow(roads), nearest_zero = max(roads$gap),
  furthest = min(roads$gap),
  all_below_zero = sum(roads$high < 0)) |> round(2)
```

          analyses   nearest_zero       furthest all_below_zero 
             36.00          -2.40          -2.93          36.00 

``` r
size <- -roads$gap
width <- roads$high - roads$low
mixed <- roads$analysis %in% c("straight lines", "weekly means")
sapply(split(size, roads$analysis), mean) |> round(2)
```

            ANCOVA   change score straight lines   week 12 only   weekly means 
              2.66           2.83           2.77           2.44           2.54 

``` r
sapply(split(size[mixed], roads$patients[mixed]), mean) |>
  round(2)
```

     complete everybody 
         2.59      2.72 

``` r
sapply(split(width, roads$covariates), mean) |> round(2)
```

      no  yes 
    2.08 1.79 

``` r
sapply(split(width[mixed], roads$therapists[mixed]), mean) |>
  round(2)
```

             ignored            level level and effect 
                1.97             1.91             2.03 

{{% lectures/then %}}
The analyses choice by choice, and a real trial that is less kind
{{% /lectures/then %}}
{{% /lectures/code %}}

## Do not plan for the effect you found

The team wants a second trial, just big enough to find the gap we saw. But
whoever measures only the fish that stay in a wide-meshed net will think the lake
is full of large fish. "Significant" is such a net, so published results tend to
be too large. Let the computer draw the
gap that each of 10,000 small trials would find, with 25 patients in each group
and a true gap of exactly 2 points.

<figure id="fig-curse">
<img src="figures/fig-curse-1.svg" alt="Two histograms of the gap found, one above the other. The upper one, trials with p of 0.05 or more, rises to a peak near the true value of 2 and stops short at 2.5 points. The lower one, trials with p below 0.05, starts at 2.5 points and falls away, mostly ending by 5." loading="lazy">
<figcaption>Figure 2: Invented trials with a true gap of 2 points (dashed line). Nearly all the ‘significant’ ones overstate it.</figcaption>
</figure>

On average the trials find 2.0 points, the truth.
The 36% that reach "significance" find
3.3 points on average. This is often called the
**winner's curse**. Gelman and Carlin advise estimating such exaggeration when
planning a study.[^7] So we plan for the **smallest gap worth having**, 2
points at week 12, not for the gap just found. That 2 is a judgement.

{{% lectures/code %}}

``` r
spread <- sd(done$end)         # of week 12 scores, simulated
se <- spread * sqrt(2 / 25)    # uncertainty of a small trial
set.seed(1)
seen <- rnorm(10000, mean = 2, sd = se) # gaps they would find
sig <- abs(seen) > 1.96 * se
c(significant = mean(sig), all_trials = mean(seen),
  significant_ones = mean(seen[sig])) |> round(2)
```

         significant       all_trials significant_ones 
                0.36             1.99             3.28 

``` r
tried <- data.frame(seen, result = factor(sig, c(FALSE, TRUE),
  c("p 0.05 or more", "p below 0.05: \"significant\"")))
ggplot(tried, aes(seen)) +
  geom_histogram(binwidth = 0.25, boundary = 0,
                 fill = "#0f7981") +
  geom_vline(xintercept = 2, linetype = "dashed") +
  facet_wrap(~result, ncol = 1) +
  labs(x = "Gap the trial found (points)", y = "Trials")
```

{{% /lectures/code %}}

## Rehearse the next trial

The next trial has repeated visits, therapists and leavers, which are too much
for [simple formulas](/lectures/biostatistics/power/). So we let the computer
try it out, many times over, as a theatre company rehearses before opening
night.

{{% lectures/walkthrough id="2" %}}
Are 200 patients enough?
<!--slot-->

1.  Invent 200 patients and 8 therapists. Draw by lot who gets counselling, and
    set the true gap at week 12 to 2 points.

2.  Make them as untidy as our simulated trial: patients and therapists differ,
    scores are noisy, and people leave, more often after a high score.

3.  Analyse each invented trial as we plan to analyse the real one, and note
    whether the gap is found.

4.  Do this 150 times and count.

{{% lectures/result %}}

With 200 patients and 8 therapists, the gap is found in about
71 of every 100 invented trials. With 16 therapists, in
85.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
full <- lmer(phq ~ week * arm + (1 + week | patient) +
  (1 + counselled_week | therapist), data = therapy)
v <- as.data.frame(VarCorr(full))
v <- v[is.na(v$var2), c("grp", "var1", "sdcor")]
v
```

            grp            var1     sdcor
    1   patient     (Intercept) 3.4796044
    2   patient            week 0.2039065
    4 therapist     (Intercept) 0.9192045
    5 therapist counselled_week 0.0759406
    7  Residual            <NA> 1.9259325

``` r
visits <- subset(therapy, week %in% c(0, 6, 12))
calls_mean <- with(subset(visits, arm == "calls"),
                   tapply(phq, week, mean, na.rm = TRUE))
wide <- reshape(visits[c("patient", "week", "phq")],
  idvar = "patient", timevar = "week", direction = "wide")
left_6 <- glm(is.na(phq.6) ~ phq.0, binomial, wide)
left_12 <- glm(is.na(phq.12) ~ phq.6, binomial, wide,
               subset = !is.na(phq.6))
```

``` r
gift <- 12 * v$sdcor[4] # therapist effects, week 12, in points
next_trial <- function(n, k, gap = 2, sd_gift = gift) {
  therapist <- rep_len(1:k, n)
  arm <- ave(runif(n), therapist, FUN = rank) %% 2 # by lot
  d <- data.frame(patient = rep(1:n, each = 3),
                  week = c(0, 6, 12))
  i <- d$patient
  j <- therapist[i]
  treated <- arm[i] * (d$week > 0)
  score <- rep(calls_mean, n) +
    rnorm(n, 0, v$sdcor[1])[i] +              # patient level
    rnorm(n, 0, v$sdcor[2])[i] * d$week +     # patient pace
    rnorm(k, 0, v$sdcor[3])[j] +              # therapist level
    treated * (rnorm(k, 0, sd_gift)[j] -      # therapist effect
                 gap * c(0, 0.7, 1)) +        # week 6: most of it
    rnorm(3 * n, 0, v$sdcor[5])               # noise
  score <- matrix(pmin(pmax(round(score), 0), 27), nrow = 3)
  gone_6 <- runif(n) <
    plogis(cbind(1, score[1, ]) %*% coef(left_6))
  gone_12 <- gone_6 | runif(n) <
    plogis(cbind(1, score[2, ]) %*% coef(left_12))
  score[2, gone_6] <- NA
  score[3, gone_12] <- NA
  cbind(d, phq = c(score), visit = factor(d$week), therapist = j,
        counselled = treated,
        arm = factor(c("calls", "counselling")[arm[i] + 1]))
}
```

``` r
primary <- phq ~ visit * arm + (1 + week | patient) +
  (1 | therapist) + (0 + counselled | therapist)
analyse <- function(d, k) {
  fit <- suppressMessages(lmer(primary, d,
    control = lmerControl(calc.derivs = FALSE)))
  t <- summary(fit)$coefficients["visit12:armcounselling", 3]
  c(found = t < -qt(0.975, k - 1), flat = isSingular(fit))
}
rehearse <- function(n, k, gap = 2, sd_gift = gift) {
  rowMeans(replicate(150,
    analyse(next_trial(n, k, gap, sd_gift), k)))
}
```

``` r
plans <- data.frame(
  patients = c(100, 200, 300, 100, 200, 300, 200, 200),
  therapists = c(8, 8, 8, 16, 16, 16, 8, 8),
  gap = c(2, 2, 2, 2, 2, 2, 0, 2),
  spread = c(1, 1, 1, 1, 1, 1, 1, 2)) # times ours
set.seed(2028)
result <- t(mapply(function(n, k, gap, times)
  rehearse(n, k, gap, times * gift),
  plans$patients, plans$therapists, plans$gap, plans$spread))
plans <- cbind(plans, round(result, 2))
plans
```

      patients therapists gap spread found flat
    1      100          8   2      1  0.45 0.33
    2      200          8   2      1  0.71 0.16
    3      300          8   2      1  0.78 0.12
    4      100         16   2      1  0.59 0.29
    5      200         16   2      1  0.85 0.11
    6      300         16   2      1  0.96 0.10
    7      200          8   0      1  0.02 0.15
    8      200          8   2      2  0.48 0.09

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
<figure id="fig-power">
<img src="figures/fig-power-1.svg" alt="Two rising lines. The share of trials that find the gap climbs with the number of patients, from about half at 100 patients to between roughly 80 and 95 percent at 300. The line for 16 therapists, with triangles and dashed, lies above the line for 8 therapists, with circles and solid. A dotted line marks 80 percent." loading="lazy">
<figcaption>Figure 3: Trials invented from the practice trial (simulated), 150 a point. Bars show how far chance could move each; the dotted line is 80%.</figcaption>
</figure>

With 100 patients and 8 therapists (<a href="#fig-power" class="quarto-xref">Figure 3</a>), the gap is found in
45% of runs, close to tossing a coin. The smallest plan
we tried that reaches 80% has 200 patients and
16 therapists. A careful team adds a margin, because every
input is a guess from one invented trial. We also know poorly, from only 16
therapists, how much the effect of counselling differs between them. If it
differs twice as much as we assumed, 200 patients and 8 therapists reach
48% instead of
71%. More patients do not shrink that difference; more
therapists average it out.

{{% lectures/deeper %}}
What went into the rehearsal, and how far to trust it
<!--slot-->

The sizes of the differences come from a mixed model of our simulated trial. Each
is a standard deviation, a typical distance from the average.

{{% lectures/table %}}
<div class="table-scroll">

| What differs                                | Points |
|:--------------------------------------------|-------:|
| Patients, in level                          |   3.48 |
| Patients, in pace a week                    |   0.20 |
| Therapists, in level                        |   0.92 |
| Therapists, in what counselling adds a week |   0.08 |
| Chance noise in one score                   |   1.93 |

</div>
<!--slot-->
Standard deviations used to invent the trials, in PHQ-9 points.
{{% /lectures/table %}}

The therapists' spread in what counselling adds comes to
0.9 points by week 12. Weekly averages start from the phone
calls group. The chance of leaving before the next visit depends on the last
score. Visits are at weeks 0, 6 and 12, and we assume, as in our trial, that most of
the gap, 70%, is there by week 6. With 300 patients, 8 therapists reach
78% and 16 reach 96%.

The model we rehearse has an average for each visit in each group, a level and a
pace for each patient, and a level and an effect for each therapist. The gap
counts as found if it points the right way and its t value, the gap divided by
its uncertainty, passes the limit for one less than the number of therapists.
That is a cautious choice when therapists are few.

{{% lectures/table %}}
<div class="table-scroll">

| Patients | Therapists | True gap  | Found |
|---------:|-----------:|:----------|------:|
|      100 |          8 | 2         |   45% |
|      200 |          8 | 2         |   71% |
|      300 |          8 | 2         |   78% |
|      100 |         16 | 2         |   59% |
|      200 |         16 | 2         |   85% |
|      300 |         16 | 2         |   96% |
|      200 |          8 | 0         |    2% |
|      200 |          8 | 2, uneven |   48% |

</div>
<!--slot-->
All the plans we rehearsed, 150 trials each. Uneven: therapists differ twice as much.
{{% /lectures/table %}}

With 150 trials, a share near 80% has a **Monte Carlo error**, the wobble from
using a finite number of runs, of about
3 percentage points. Another seed would move
it by about that much. Between 9 and
33% of the fits were singular, more often when the
trial was small. The row with no gap checks the test itself: it cries "found" in
2% of trials, where one side of a 5% test
should give about 2 or 3%. There is no sign that it is too generous.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
shown <- subset(plans, gap == 2 & spread == 1)
shown$mc <- sqrt(shown$found * (1 - shown$found) / 150)
shown$Therapists <- factor(shown$therapists)
ggplot(shown, aes(patients, found, colour = Therapists,
                  linetype = Therapists, shape = Therapists)) +
  geom_hline(yintercept = 0.8, linetype = "dotted") +
  geom_line(linewidth = 0.9) +
  geom_pointrange(aes(ymin = found - 1.96 * mc,
                      ymax = found + 1.96 * mc), size = 0.7) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_y_continuous(limits = c(0, 1),
    labels = function(x) paste0(100 * x, "%")) +
  scale_x_continuous(breaks = c(100, 200, 300)) +
  labs(x = "Patients", y = "Trials that find the gap")
```

{{% /lectures/code %}}

## Write it down, then let others check

**Preregistration** means writing the question and the analysis down, dated and
public, before seeing the outcomes, so that the archer paints the target
first.[^8]
In a **registered report**, a journal accepts the plan before there are results.
In one comparison in psychology, the first hypothesis was supported in 96% of
ordinary reports and 44% of registered ones, perhaps because of less selective publishing and fewer false
alarms.[^9] Neither step repairs a poor
questionnaire or a coding mistake.

Our plan asks whether counselling lowers the PHQ-9 more than friendly calls by week
12, in at least 200 patients with 16
therapists. Any answer above 0 on item 9 of the questionnaire, about thoughts of
being better off dead or of hurting oneself, is followed up by a person the same
day. If the
whole interval lies below 2 points of benefit, we do not roll out. If it holds
both 0 and 2, we cannot tell, and we say so.

Reporting standards called JARS ask authors to keep
planned findings apart from those found by looking.[^10] Share
what lets a stranger repeat the numbers, and the data if you may. Removing names
does not make data anonymous, and answers about mood are sensitive.

{{% lectures/deeper %}}
For your own study: the full plan, a checklist, and further methods
<!--slot-->
<div class="table-scroll">

| Item | Our next trial |
|:-----------------------------------|:-----------------------------------|
| Question | In our heart patients, does counselling lower the PHQ-9 more than friendly calls by week 12? |
| Primary outcome | PHQ-9 total at week 12 (also measured at 0 and 6) |
| Smallest gap worth having | 2 points (a judgement of the team) |
| Size | at least 200 patients and 16 therapists, with the arm drawn by lot within therapist |
| Model | the mixed model below |
| Test | the gap at week 12 (`visit12:armcounselling`), two sided, t limit on therapists minus 1; no looks in between |
| Excluded | under 18, already in psychological treatment, cannot answer the form; nobody after the lot |
| Those who leave | all scores stay in; then counselled leavers are made 3, 6 and 9 points worse |
| Secondary | sessions attended; share 5 or more points better; patients with pain and no heart disease |
| Safety | any answer above 0 on item 9 is followed up by a person the same day |
| What would change our mind | interval wholly below 2 points of benefit: we do not roll out. Interval holds both 0 and 2: we cannot tell, and say so |

</div>

    phq ~ visit * arm +
      (1 + week | patient) +
      (1 | therapist) +
      (0 + counselled | therapist)

Share the code, and data only with consent; otherwise share made-up data of the
same shape and say so. A preregistered plan may still change, and the paper then
says why.

Keeping the scores of those who left assumes that they are **missing at random**:
that, given what was recorded, leaving tells us nothing more about the missing
scores. Making the counselled leavers worse tests how much the answer leans on
that.

{{% lectures/table %}}
<div class="table-scroll">

| Report | Taught in |
|:-----------------------------------|:-----------------------------------|
| What was measured, who was excluded and why | [You Cannot Weigh Sadness](/lectures/psychological-statistics/constructs/) |
| Reliability in *your* sample, and evidence of validity | [Ask Again Tomorrow](/lectures/psychological-statistics/reliability/), [Now Commit to It](/lectures/psychological-statistics/cfa/), [The Same Question, Another Person](/lectures/psychological-statistics/invariance/) |
| Intended and reached sample size, and why | this chapter |
| Who came, who left, how missing data were handled | [Patients Belong to Therapists](/lectures/psychological-statistics/mixed/), [Who Comes Back Next Week?](/lectures/psychological-statistics/glmer/) |
| Effect sizes with confidence intervals, exact p-values | [How Big Is a Point?](/lectures/psychological-statistics/effect/) |
| The model, its assumptions, and problems with fitting it | [Two Groups, Many Visits](/lectures/psychological-statistics/anova/), [Patients Belong to Therapists](/lectures/psychological-statistics/mixed/) |
| Protection against many tests; planned and unplanned analyses | this chapter |
| Who knew which arm a patient was in (blinding) | [Asking a Fair Question](/lectures/biostatistics/hypothesis/) |

</div>
<!--slot-->
A short selection from the reporting standards of the American Psychological
Association, and where the course teaches each point.
{{% /lectures/table %}}

Also report the **seeds**, the starting numbers that make the computer's dice
fall the same way again, and the versions of the software.

This chapter ran on R version 4.3.3 (2024-02-29), with lme4
1.1-35.3, lmerTest 3.1-3 and ggplot2
4.0.5.

The course leaves whole families of methods untouched. **Bayesian estimation**
gives plausible values for the gap, given the data and a stated prior
belief.[^11] **Network models** drop the hidden "depression" and let symptoms
act on each other, and you should check how stable such a network
is.[^12] **Latent class analysis** looks for unseen groups with different
patterns of answers.[^13] **Intensive longitudinal data**, such as a question on
a phone several times a day, follow one person's mood over time.[^14]

{{% lectures/code %}}

``` r
info <- sessionInfo()
info$R.version$version.string
```

    [1] "R version 4.3.3 (2024-02-29)"

``` r
used <- c(info$otherPkgs, info$loadedOnly["lmerTest"])
sapply(used, function(p) p$Version)
```

       ggplot2       lme4     Matrix   lmerTest 
       "4.0.5" "1.1-35.3"    "1.6-5"    "3.1-3" 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## The 125 patients

In the folder of real patients,[^15] of the 164 without heart
disease 125 still
reported chest pain, 16 of them typical angina, the kind that
sounds most like the heart. The psychologist once said "Ask them" about these
patients, and the doctor answered "In numbers".

- A feeling [becomes a score](/lectures/psychological-statistics/constructs/) by adding
  [steps that need not be equal](/lectures/psychological-statistics/ordinal/), and the
  score [wobbles from week to week](/lectures/psychological-statistics/reliability/).
- Students' answers [do not fall neatly](/lectures/psychological-statistics/efa/) into the
  questionnaires they came from; [another grouping fits about as
  well](/lectures/psychological-statistics/cfa/).
- ["Tired" behaves a little differently](/lectures/psychological-statistics/invariance/)
  with a heart condition.
- Students' [stress goes with
  depression](/lectures/psychological-statistics/regression/), but
  [arrows can be turned round](/lectures/psychological-statistics/sem/) with the same fit.
- In the practice trial, counselled patients [ended
  2.4 to 2.9
  points lower](/lectures/psychological-statistics/anova/), partly [through less avoiding
  of activity](/lectures/psychological-statistics/path/) if the arrows are right. Whether
  counselling also [fills empty chairs](/lectures/psychological-statistics/glmer/) is
  undecided.
- A therapy for insomnia [does well on
  average](/lectures/psychological-statistics/meta/). One more clinic could see anything
  from about nothing to a lot, and the hint that small trials report more is weak.

The folder's patients were examined in the 1980s and cannot be asked anything.
Nothing in this course measured their mood, so we have never shown that any of
them was anxious or depressed, and nothing here explains their pain. The clinic
does see people today who hurt although their examinations find no heart
disease, and they can be asked.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see chapter 5 of Biostatistics
heart$disease <- heart$target == 0
well <- subset(heart, !disease)
c(without_disease = nrow(well), chest_pain = sum(well$cp > 0),
  typical_angina = sum(well$cp == 3))
```

    without_disease      chest_pain  typical_angina 
                164             125              16 

{{% /lectures/code %}}

## What would have to be true

The doctor leaves the draft unsent. "What would have to be true," the doctor
asks, "for this to happen again with our patients?" An invented trial cannot say.
The director will not fund counselling for everybody, but will cost one
registered trial of at least 200 patients and
16 therapists. The psychologist takes the plan to the ethics
committee. Meanwhile the team writes what it may say today to a patient with
pain in whom no heart disease has been found.

> Your examination did not find heart disease. We do not yet know why you have
> pain, and we are not saying that you imagine it. If the pain is new, worse or
> different, come at once. May we ask you how you have been, in a few questions?
> You may say no.

Whether talking then helps is for the next trial, and the answer may be no. A
score from those questions is a reason to talk and cannot diagnose anything.
Clipped to the note is a blank PHQ-9. Across the top of it you have written who
will read question nine that same day.

[^1]: `therapy.csv`, simulated for this course by the script
    [`therapy.R`](/lectures/data/therapy.R);
    [download the file](/lectures/data/therapy.csv). Only the patient number,
    age, sex and disease come from the heart data below.

[^2]: [How Sure, How Many?](/lectures/biostatistics/power/) met these
    numbers as "observed power": power computed from a result already in.

[^3]: Open Science Collaboration (2015). Estimating the reproducibility of
    psychological science. *Science*, 349(6251), aac4716.
    <https://doi.org/10.1126/science.aac4716>. Of the original effects, 47% lay
    inside the 95% confidence interval of the replication, and 39% of the
    studies were rated as replicated.

[^4]: Simmons, J. P., Nelson, L. D., & Simonsohn, U. (2011).
    False-positive psychology. *Psychological Science*, 22(11), 1359--1366.
    <https://doi.org/10.1177/0956797611417632>.

[^5]: Steegen, S., Tuerlinckx, F., Gelman, A., & Vanpaemel, W. (2016).
    Increasing transparency through a multiverse analysis. *Perspectives on
    Psychological Science*, 11(5), 702--712.
    <https://doi.org/10.1177/1745691616658637>.

[^6]: Proudfoot, J., Goldberg, D., Mann, A., Everitt, B., Marks, I., & Gray,
    J. A. (2003). Computerized, interactive, multimedia cognitive-behavioural
    program for anxiety and depression in general practice. *Psychological
    Medicine*, 33(2), 217--227. <https://doi.org/10.1017/S0033291702007225>. The
    data are `BtheB` from the R package HSAUR3, licensed GPL-2;
    [download the file](/lectures/data/beatblues.csv).

[^7]: Gelman, A., & Carlin, J. (2014). Beyond power calculations:
    assessing Type S (sign) and Type M (magnitude) errors. *Perspectives on
    Psychological Science*, 9(6), 641--651.
    <https://doi.org/10.1177/1745691614551642>.

[^8]: Nosek, B. A., Ebersole, C. R., DeHaven, A. C., & Mellor, D. T. (2018).
    The preregistration revolution. *Proceedings of the National Academy of
    Sciences*, 115(11), 2600--2606. <https://doi.org/10.1073/pnas.1708274114>.

[^9]: Scheel, A. M., Schijen, M. R. M. J., & Lakens, D. (2021). An excess of
    positive results: comparing the standard psychology literature with
    registered reports. *Advances in Methods and Practices in Psychological
    Science*, 4(2). <https://doi.org/10.1177/25152459211007467>.

[^10]: Appelbaum, M., Cooper, H., Kline, R. B., Mayo-Wilson, E., Nezu, A. M.,
    & Rao, S. M. (2018). Journal article reporting standards for quantitative
    research in psychology. *American Psychologist*, 73(1), 3--25.
    <https://doi.org/10.1037/amp0000191>. The list of items is in the APA's
    [JARS-Quant Table 1](https://apastyle.apa.org/jars/quant-table-1.pdf).

[^11]: Kruschke, J. K., & Liddell, T. M. (2018). The Bayesian New Statistics.
    *Psychonomic Bulletin & Review*, 25(1), 178--206.
    <https://doi.org/10.3758/s13423-016-1221-4>.

[^12]: Epskamp, S., Borsboom, D., & Fried, E. I. (2018). Estimating
    psychological networks and their accuracy: a tutorial paper. *Behavior
    Research Methods*, 50(1), 195--212.
    <https://doi.org/10.3758/s13428-017-0862-1>.

[^13]: Nylund-Gibson, K., & Choi, A. Y. (2018). Ten frequently asked questions
    about latent class analysis. *Translational Issues in Psychological Science*,
    4(4), 440--461. <https://doi.org/10.1037/tps0000176>.

[^14]: Hamaker, E. L., & Wichers, M. (2017). No time like the present:
    discovering the hidden dynamics in intensive longitudinal data. *Current
    Directions in Psychological Science*, 26(1), 10--15.
    <https://doi.org/10.1177/0963721416666518>.

[^15]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the widely
    shared [heart.csv](/lectures/data/heart.csv), which has its own column codes.
