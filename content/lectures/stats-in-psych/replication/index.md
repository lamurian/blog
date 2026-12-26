---
title: Would It Happen Again?
description: >-
  Before the team publishes, the psychologist asks it to attack its own result.
  We run every defensible analysis of the simulated trial, rehearse the next one
  on the computer, and say what may now be told to 125 patients.
date: 2026-12-26T00:00:00.000Z
weight: 160
tags:
  - psychology
  - replication
  - power
  - r
math: true
params:
  kind: lecture
---


The doctor has a draft. The counselled patients ended the trial lower on the
PHQ-9, the depression score from 0 to 27 where higher is worse. "Publish it,"
says the doctor, "and offer counselling to everybody." The director asks what
that costs. The psychologist asks something else. "Would it happen again?"

The trial is **simulated**.[^1] Nobody was randomised to counselling or to
friendly phone calls, and it says nothing about whether counselling works. You can
start here if you know what a confidence interval is.

## A small p-value is not a promise

The doctor has an answer ready. "The p-value is below 0.001. So it will happen
again, almost surely."

It does not say that. Suppose a study found p = 0.05, and the truth is exactly
the effect it found, which is generous. How often would a second study of the
same size reach p below 0.05?

About half the time, not 95 times in 100. [How Sure, How
Many?](/lectures/biostatistics/power/) met these numbers as "observed power". A
tiny p-value does better, if the next study is alike and the first estimate was
not lucky.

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
journals, with high power and the original materials where they could.[^2]
Of the originals, 97% had a significant result, of the replications 36%. The
replication effects were on average half the size. Of the original effects, 47%
lay inside the 95% confidence interval of the replication, and 39% were rated as
replicated.

A replication can fail for several reasons. Chance: with 80% power, one repeat
in five misses a real effect. The first estimate was too large. The new patients
or therapists differ. The second study was weaker, or the first was analysed
until something appeared. Someone made a mistake, or in rare cases made data up.
One failed replication cannot tell these apart, so "it did not replicate,
therefore it was fraud" is as wrong as the doctor's promise.

## Try enough, and nothing becomes something

One reason needs no bad intention. An archer shoots at a barn wall and then
paints the target around the arrow. An analyst does it in sensible steps: the
anxiety score may be the better outcome, one should adjust for sex, those who
missed many sessions should go. Each step can be defended. The trouble is
choosing after seeing which one "works". This is called **the garden of forking
paths**.

Let us try it where we know that **nothing works**. In a new simulation,
separate from our trial, the arm has no effect on anything.

The choices are three outcomes (depression, anxiety, their sum), with or
without adjustment, and three sets of patients: 18 analyses of one trial.

One analysis chosen beforehand raises a false alarm in
6% of these trials, close to the promised
5%. Report the best of the 18 and it is
22%. Simmons, Nelson and Simonsohn showed
with simulations and two experiments that such freedom in collecting and
analysing data dramatically raises the rate of false positives.[^3]
[Would You Believe This Study?](/lectures/biostatistics/appraisal/) asked many
questions of one folder. Here there is one question, asked in 18 ways.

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

## Every road through our trial

Which analysis of our trial did we choose? We used several: week 12 alone in
[How Big Is a Point?](/lectures/stats-in-psych/effect/), the change score and
ANCOVA in [Two Groups, Many Visits](/lectures/stats-in-psych/anova/), a mixed
model in [the therapists' chapter](/lectures/stats-in-psych/mixed/). The
psychologist had written down one beforehand, the change from week 0 to week 12.

The repair is to show them all. A **multiverse analysis** repeats the analysis
under every reasonable choice, to see how much the answer depends on the
choosing.[^4] The choices are:

- the analysis: week 12 only, change from week 0, ANCOVA, or a mixed model with
  straight lines or with its own mean for each week;
- the patients: those with a week 12 score, or everybody (mixed models only);
- covariates from before the trial: none, or age, sex, heart disease, travel
  time, stress and insomnia;
- therapists: ignored, with a level of their own, or (mixed models only) with
  their own effect of counselling too.

One function turns a row of this table into a model, and returns the gap at
week 12, counselling minus calls, with a 95% interval.

These are roads without covariates. In 7 of the
36 fits, `isSingular()` was TRUE: the data could not tell apart
what we asked about therapists. We keep those fits and say so.

Now all of them in one picture, a **specification curve**: the estimates sorted
by size, and below each one the choices that made it.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Top: points with vertical intervals rising gently from left to right, from about minus 2.9 to minus 2.4. Every interval lies wholly below the zero line. Bottom: a grid of dots for analysis, patients, covariates and therapists. Week 12 only and weekly means on complete patients gather on the right, nearer zero; straight lines on everybody and the change score gather on the left." loading="lazy">
<figcaption>Figure 1: SIMULATED trial: the gap at week 12, counselling minus calls, from every analysis, sorted by size, with 95% intervals. The dots below show the choices behind each one. The triangle is the analysis written down beforehand.</figcaption>
</figure>

"5 points or more better" cannot share the axis, so we compare the shares of
complete patients who got there.

All 36 intervals in <a href="#fig-curve" class="quarto-xref">Figure 1</a> lie below zero. The gap runs
from 2.4 to
2.9 points: the direction does not depend on
these choices, the size does. The analysis matters most. Week 12 alone gives
2.44 points on average and the change
score 2.83, mostly because of the chance
gap at week 0. Keeping everybody in the mixed models gives
2.72 points, complete patients only
2.59. Covariates narrow the intervals, from
2.08 to 1.79
points wide. The therapist term barely moves them. And
52% of counselled patients got
5 points better, against
30% of the others, a difference of 9 to 36 percentage
points.

The analysis written down beforehand (the triangle) gives
2.93 points, at the large end.
It stays the main result because it was chosen first, and an honest report says
that most other roads find less.

The picture does **not** show what all roads share: the same 302 invented
patients, the same lot, therapists and questionnaire. If patients report better
scores because they know they were counselled, or if those who left fared far
worse than their last scores suggest, every dot is wrong together. A multiverse
tests our choices, not our data. Drawn after seeing the results, it is
**exploratory**.

In a paper it would read like this:

> In a simulated trial, we repeated the analysis in 36 ways that
> differed in model, patients, covariates and treatment of therapists. The gap
> at week 12 (counselling minus calls) ranged from
> -2.93 to -2.40
> PHQ-9 points, and all 95% intervals excluded zero. These analyses were not
> planned and are reported as exploratory.

The common misreading is "36 analyses agree, so it is true". They
are one study, looked at 36 times.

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
top <- ggplot(cbind(roads, part = " "), aes(rank, gap)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_linerange(aes(ymin = low, ymax = high),
                 colour = "grey55") +
  geom_point(aes(shape = planned, size = planned)) +
  scale_shape_manual(values = c(16, 17)) +
  scale_size_manual(values = c(2, 3.5)) +
  facet_grid(part ~ .) + # an empty strip, to line up with below
  labs(x = NULL, y = "Gap (PHQ-9 points)") +
  theme(legend.position = "none", axis.text.x = element_blank())
parts <- c("analysis", "patients", "covariates", "therapists")
dots <- do.call(rbind, lapply(parts, function(v)
  data.frame(rank = roads$rank, part = v, choice = roads[[v]])))
dots$part <- factor(dots$part, parts,
  c("Analysis", "Patients", "Covariates", "Therapists"))
bottom <- ggplot(dots, aes(rank, choice)) +
  geom_point(shape = 15, size = 2) +
  facet_grid(part ~ ., scales = "free_y", space = "free_y") +
  labs(x = "Analyses, sorted by the gap", y = NULL) +
  theme(strip.text.y = element_text(angle = 0))
both <- rbind(ggplotGrob(top), ggplotGrob(bottom))
panels <- both$layout$t[grep("^panel", both$layout$name)]
both$heights[panels] <- grid::unit(c(8, 5, 2, 2, 3), "null")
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

{{% /lectures/code %}}

## A real trial is less kind

Real data can leave less room. `beatblues.csv` holds 100 patients of a **real**
trial of Beating the Blues, a computer program for cognitive behavioural
therapy, against usual care.[^5] A mixed model, with four choices of
covariates:

The score is the Beck Depression Inventory, higher is worse. With `drug`
(taking antidepressants) and `episode` (how long the illness had lasted), p is
0.17. Without them it is
0.048. The estimate moves from
2.4 to
3.3 points, and `drug` does most of it. Whoever reports one of these
should report the other.

{{% lectures/code %}}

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

## Do not plan for the effect you found

The team wants a second trial. The tempting plan is to power it for the gap we
just saw. But published "significant" results, especially from small studies,
tend to be too large. Imagine many trials of 25 patients an arm, when the true
gap is 2 points.

<figure id="fig-curse">
<img src="figures/fig-curse-1.svg" alt="Two histograms of the gap found, one above the other. The upper one, trials without a significant result, is centred a little below the true value of 2. The lower one, significant trials, lies almost wholly to the right of it, mostly between 2 and 6 points." loading="lazy">
<figcaption>Figure 2: Invented trials of 25 patients an arm with a true gap of 2 points (dashed line). The lower panel holds only the trials with p below 0.05.</figcaption>
</figure>

On average the trials find the truth. The
36% that reach significance find
3.3 points, more than the truth by a factor of
1.6. This is often called the **winner's
curse**. Gelman and Carlin advise estimating such exaggeration when planning a
study.[^6] So we plan for the **smallest gap worth having**. The psychologist says 2 points at
week 12, the bound of [How Big Is a
Point?](/lectures/stats-in-psych/effect/). That is a judgement, and it is
written down as one.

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
tried <- data.frame(seen, result = ifelse(sig,
  "Significant", "Not significant"))
ggplot(tried, aes(seen)) +
  geom_histogram(binwidth = 0.25, boundary = 0,
                 fill = "#0f7981") +
  geom_vline(xintercept = 2, linetype = "dashed") +
  facet_wrap(~result, ncol = 1) +
  labs(x = "Gap found (PHQ-9 points)", y = "Trials")
```

{{% /lectures/code %}}

## Rehearse the next trial

[Power](/lectures/biostatistics/power/) has formulas for simple designs. Ours
has repeated visits, therapists and people who leave. So we invent the next
trial many times, analyse each one, and count how often the gap is found. That
way we can put in everything we know.

What we know comes from a mixed model of our (simulated) trial. The column
`sdcor` holds how much patients and therapists differ, and the noise.

The next trial measures at weeks 0, 6 and 12. The chance of leaving before the
next visit rises with the last score. We assume that the gap is mostly there by
week 6, as in our trial.

Then the analysis that we intend to use: a mean for each visit in each arm, a
level and a pace for each patient, a level and an effect for each therapist. We
call the gap found if it is in the right direction and its t value passes the
limit for one less than the number of therapists, a cautious choice when
therapists are few.

Each row is 150 invented trials, so a share near 0.8 has a Monte Carlo error of
about 3 percentage points. Another seed
would move it by that much. `flat` is again the share of singular fits, which are
common when therapists are few.

<figure id="fig-power">
<img src="figures/fig-power-1.svg" alt="Two rising lines. Power climbs with the number of patients, from about half at 100 patients to between roughly 80 and 95 percent at 300. The line for 16 therapists, with triangles and dashed, lies at or above the line for 8 therapists, with circles and solid." loading="lazy">
<figcaption>Figure 3: Invented trials based on the SIMULATED one: how often a true gap of 2 points is found, by number of patients and therapists, 150 trials each. Bars are 95% Monte Carlo intervals; the dotted line is 80%.</figcaption>
</figure>

With 100 patients and 8 therapists the trial finds a 2 point gap in about
45% of runs, close to tossing a coin. With 200
patients it is 71% with 8 therapists and
85% with 16. With 300 it is
78% and 96%. The row with
gap 0 checks the test itself. Without any effect it cries "found" in
2% of trials, where one side of a 5% test
should give about 2 or 3%. So it is not too generous.

The last row doubles how much therapists differ in what their counselling adds,
from our 0.9 points. At 200 patients and 8 therapists the
power goes from 71% to
48%. We know that spread poorly, from 16
therapists. More patients do not shrink it; more therapists average it out.

The fewest patients that reach 80% here are 200, with
16 therapists. A careful team takes a margin, because every
input is a guess from one invented trial.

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
  labs(x = "Patients", y = "Gap found")
```

{{% /lectures/code %}}

## Write it down first

**Preregistration** means writing the question and the analysis down, dated and
public, before seeing the outcomes. It separates what was predicted from what
was found by looking.[^7] In a **registered report**, a journal reviews the
plan and decides to publish before there are results. In one comparison in
psychology, the first hypothesis was supported in 96% of ordinary reports and in
44% of registered reports.[^8] The authors suggest that less selective
publishing and fewer false alarms are a plausible reason. Neither repairs a
poor questionnaire, a weak comparison or a coding mistake. Plans may change, and
the paper then says why.

Here is ours.

<div class="table-scroll">

| Item | Our next trial |
|:-----------------------------------|:-----------------------------------|
| Question | In our heart patients, does counselling lower the PHQ-9 more than friendly calls by week 12? |
| Primary outcome | PHQ-9 total at week 12 (also measured at 0 and 6) |
| Smallest gap worth having | 2 points (a judgement of the team) |
| Size | At least 200 patients and 16 therapists, drawn by lot within therapist |
| Model | `lmer(phq ~ visit * arm + (1 + week \| patient) + (1 \| therapist) + (0 + counselled \| therapist))` |
| Test | `visit12:armcounselling`, two sided, t limit on therapists minus 1; no looks in between |
| Excluded | Under 18, already in psychological treatment, cannot answer the form. Nobody after the lot |
| Those who leave | All scores stay in (missing at random). Then counselled leavers are made 3, 6 and 9 points worse |
| Secondary | Sessions attended; share 5 or more points better; patients with pain and no heart disease |
| Safety | Any answer above 0 on item 9 (thoughts of death or self-harm) is followed up by a person the same day |
| What would change our mind | Interval wholly below 2 points of benefit: we do not roll out. Interval holds both 0 and 2: we cannot tell, and say so |

</div>

## Report it so that it can be checked

The American Psychological Association's reporting standards, JARS, ask among
other things to keep primary, secondary and exploratory hypotheses apart.[^9]
A short selection, with where this course teaches each point:

<div class="table-scroll">

| Report | Taught in |
|:-----------------------------------|:-----------------------------------|
| What was measured, who was excluded and why | [constructs](/lectures/stats-in-psych/constructs/) |
| Reliability in *your* sample, and evidence of validity | [reliability](/lectures/stats-in-psych/reliability/), [cfa](/lectures/stats-in-psych/cfa/), [invariance](/lectures/stats-in-psych/invariance/) |
| Intended and reached sample size, and why | this chapter |
| Who came, who left, how missing data were handled | [mixed](/lectures/stats-in-psych/mixed/), [glmer](/lectures/stats-in-psych/glmer/) |
| Effect sizes with confidence intervals, exact p-values | [effect](/lectures/stats-in-psych/effect/) |
| The model, its assumptions, and problems with fitting it | [anova](/lectures/stats-in-psych/anova/), [mixed](/lectures/stats-in-psych/mixed/) |
| Protection against many tests; planned and unplanned analyses | this chapter |
| Who knew which arm a patient was in (blinding) | [hypothesis](/lectures/biostatistics/hypothesis/) |

</div>

Then share what lets a stranger repeat the numbers: code, seeds, versions, and
the data if you may. Removing names does not make data anonymous, and answers
about mood are sensitive. Share with consent, or share simulated data with the
same structure and say so. `sessionInfo()` prints the versions; this is the part
that matters here.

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

## Where to go from here

**Bayesian estimation** gives plausible values for the gap, given the data and a
stated prior belief.[^10] **Network models** drop the hidden "depression" and
let symptoms act on each other, and you should check how stable such a network
is.[^11] **Latent class analysis** looks for unseen groups with different
patterns of answers.[^12] **Intensive longitudinal data**, such as a question on
a phone several times a day, follow one person's mood over time.[^13]

## The 125 patients

The course began with a line in the folder.[^14]

125 patients without heart disease still reported chest pain.
What can the team say now?

- A feeling becomes a score by adding answers
  ([constructs](/lectures/stats-in-psych/constructs/)), and the steps between
  the words need not be equal
  ([ordinal](/lectures/stats-in-psych/ordinal/)).
- The score wobbles from week to week
  ([reliability](/lectures/stats-in-psych/reliability/)).
- The students' questions do not fall neatly into the questionnaires they came
  from, and another grouping fits about as well
  ([efa](/lectures/stats-in-psych/efa/), [cfa](/lectures/stats-in-psych/cfa/)).
- "Tired" behaves a little differently in people with a heart condition
  ([invariance](/lectures/stats-in-psych/invariance/),
  [irt](/lectures/stats-in-psych/irt/)).
- In students, stress goes with depression
  ([regression](/lectures/stats-in-psych/regression/)), but arrows between their
  feelings can be turned round with the same fit
  ([sem](/lectures/stats-in-psych/sem/)).
- In invented patients, those counselled ended
  2.4 to 2.9
  points lower ([effect](/lectures/stats-in-psych/effect/),
  [anova](/lectures/stats-in-psych/anova/),
  [mixed](/lectures/stats-in-psych/mixed/)). Part may run through avoiding
  activity, if the arrows are right
  ([path](/lectures/stats-in-psych/path/)). Whether counselling also fills
  empty chairs is undecided ([glmer](/lectures/stats-in-psych/glmer/)).
- Another treatment, for insomnia, does well on average, but one more setting
  could see anything from about nothing to a lot, and the hint that small trials
  report more is weak ([meta](/lectures/stats-in-psych/meta/)).

What the team cannot say matters more. These patients never filled in a
questionnaire in the real data. Everything about their mood in this course is
simulated or borrowed. We have never shown that they are anxious or depressed,
and their pain is not thereby explained.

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

## Monday

The doctor does not send the draft. An invented trial is practice, not
evidence. The director does not fund counselling for everybody, and agrees to
cost one registered trial instead.

The psychologist takes the plan to the ethics committee. When it agrees, the
team does what nobody has done in sixteen chapters: it asks the patients. The
words for the clinic are these.

> Your examination did not find heart disease. We do not yet know why you have
> pain, and we are not saying that you imagine it. If the pain is new, worse or
> different, come at once. May we ask you how you have been, in a few questions?
> You may say no.

A score from those questions will be a reason to talk, not a diagnosis. Whether
talking then helps is for the next trial, and the answer may be no.

This is the end of the course. Every chapter is on [the course
page](/lectures/stats-in-psych/). When the director asks what counselling costs
and what it buys, [another course](/lectures/health-econ/) begins there.

[^1]: `therapy.csv`, simulated for this course by the script
    [`therapy.R`](/lectures/data/therapy.R);
    [download the file](/lectures/data/therapy.csv). Only the patient number,
    age, sex and disease come from the heart data below.

[^2]: Open Science Collaboration (2015). Estimating the reproducibility of
    psychological science. *Science*, 349(6251), aac4716.
    <https://doi.org/10.1126/science.aac4716>.

[^3]: Simmons, J. P., Nelson, L. D., & Simonsohn, U. (2011).
    False-positive psychology. *Psychological Science*, 22(11), 1359--1366.
    <https://doi.org/10.1177/0956797611417632>.

[^4]: Steegen, S., Tuerlinckx, F., Gelman, A., & Vanpaemel, W. (2016).
    Increasing transparency through a multiverse analysis. *Perspectives on
    Psychological Science*, 11(5), 702--712.
    <https://doi.org/10.1177/1745691616658637>.

[^5]: Proudfoot, J., Goldberg, D., Mann, A., Everitt, B., Marks, I., & Gray,
    J. A. (2003). Computerized, interactive, multimedia cognitive-behavioural
    program for anxiety and depression in general practice. *Psychological
    Medicine*, 33(2), 217--227. <https://doi.org/10.1017/S0033291702007225>. The
    data are `BtheB` from the R package HSAUR3, licensed GPL-2;
    [download the file](/lectures/data/beatblues.csv).

[^6]: Gelman, A., & Carlin, J. (2014). Beyond power calculations:
    assessing Type S (sign) and Type M (magnitude) errors. *Perspectives on
    Psychological Science*, 9(6), 641--651.
    <https://doi.org/10.1177/1745691614551642>.

[^7]: Nosek, B. A., Ebersole, C. R., DeHaven, A. C., & Mellor, D. T. (2018).
    The preregistration revolution. *Proceedings of the National Academy of
    Sciences*, 115(11), 2600--2606. <https://doi.org/10.1073/pnas.1708274114>.

[^8]: Scheel, A. M., Schijen, M. R. M. J., & Lakens, D. (2021). An excess of
    positive results: comparing the standard psychology literature with
    registered reports. *Advances in Methods and Practices in Psychological
    Science*, 4(2). <https://doi.org/10.1177/25152459211007467>.

[^9]: Appelbaum, M., Cooper, H., Kline, R. B., Mayo-Wilson, E., Nezu, A. M.,
    & Rao, S. M. (2018). Journal article reporting standards for quantitative
    research in psychology. *American Psychologist*, 73(1), 3--25.
    <https://doi.org/10.1037/amp0000191>. The list of items is in the APA's
    [JARS-Quant Table 1](https://apastyle.apa.org/jars/quant-table-1.pdf).

[^10]: Kruschke, J. K., & Liddell, T. M. (2018). The Bayesian New Statistics.
    *Psychonomic Bulletin & Review*, 25(1), 178--206.
    <https://doi.org/10.3758/s13423-016-1221-4>.

[^11]: Epskamp, S., Borsboom, D., & Fried, E. I. (2018). Estimating
    psychological networks and their accuracy: a tutorial paper. *Behavior
    Research Methods*, 50(1), 195--212.
    <https://doi.org/10.3758/s13428-017-0862-1>.

[^12]: Nylund-Gibson, K., & Choi, A. Y. (2018). Ten frequently asked questions
    about latent class analysis. *Translational Issues in Psychological Science*,
    4(4), 440--461. <https://doi.org/10.1037/tps0000176>.

[^13]: Hamaker, E. L., & Wichers, M. (2017). No time like the present:
    discovering the hidden dynamics in intensive longitudinal data. *Current
    Directions in Psychological Science*, 26(1), 10--15.
    <https://doi.org/10.1177/0963721416666518>.

[^14]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the widely
    shared [heart.csv](/lectures/data/heart.csv), which has its own column codes.
