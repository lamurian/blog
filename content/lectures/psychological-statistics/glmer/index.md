---
title: Who Comes Back Next Week?
description: >-
  Empty chairs cost a clinic time, and some patients miss far more than others.
  We give every patient a habit of their own, ask what distance does to
  attendance, and find that words in an experiment are a sample too.
date: 2023-09-16T00:00:00.000Z
weight: 120
tags:
  - psychology
  - r
  - regression
math: true
aliases:
  - /lectures/stats-in-psych/glmer/
  - /lectures/stats-in-psych/glmer/slide/
params:
  kind: lecture
---


Three o'clock at the heart clinic, and the chair is empty. [The
psychologist](/lectures/psychological-statistics/constructs/) waits ten minutes
and closes the file. "People who want
to get better come," says the doctor. The clinic's planner, whose job is to keep
the chairs filled, has no theory. "I book rooms," the planner tells you, the
person who looks after the numbers. "Tell me who comes back next week."

The clinic's own records cannot answer yet, so we practise on the
[practice trial](/lectures/psychological-statistics/constructs/#is-three-points-a-lot),
with counselling against friendly phone calls, weekly for twelve weeks.[^1]
For each week it records whether the patient came to the session or took the
call.

The **odds** of coming compare appointments kept with appointments missed, so
keeping nine and missing one gives odds of 9 to 1. [Predicting Yes or No](/lectures/biostatistics/glm/) has more.

## Count the empty chairs

<a href="#fig-chairs" class="quarto-xref">Figure 1</a> shows every patient of the practice trial who lives 32 minutes from
the clinic, one way.

<figure id="fig-chairs">
<img src="figures/fig-chairs-1.svg" alt="A grid of eleven patients by twelve weeks, with a filled square for an appointment kept and a cross for one missed. Some rows are all squares. One patient has five crosses among twelve weeks. One row has a single square in week 1 and is blank after it." loading="lazy">
<figcaption>Figure 1: Practice trial (simulated). All patients who live 32 minutes away, one row each. Same journey, very different records. A blank means that the patient had left the trial.</figcaption>
</figure>

Part of the difference is luck, for even a steady patient misses a week now and
then. It also matters what is counted. Once a patient leaves the trial, the later
weeks are not marked as missed. So "patients kept
86% of their appointments" refers to people
still taking part. Leaving is not pure chance either, since those who left lived
farther away, as
[Two Groups, Many Visits](/lectures/psychological-statistics/anova/) found.

{{% lectures/code %}}

``` r
library(lme4)
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
therapy$arm <- factor(therapy$arm,
                      levels = c("calls", "counselling"))
weeks <- therapy[!is.na(therapy$attended), ]
weeks$travel10 <- weeks$travel / 10 # minutes, in tens
c(rows = nrow(weeks), patients = length(unique(weeks$patient)),
  percent_came = round(100 * mean(weeks$attended), 1))
```

            rows     patients percent_came 
            3185          302           86 

``` r
table(weeks$week) # patients still in the trial
```

      1   2   3   4   5   6   7   8   9  10  11  12 
    302 292 288 279 277 265 263 257 249 243 238 232 

``` r
library(ggplot2)
same <- weeks[weeks$travel == 32, ]
kept <- aggregate(attended ~ patient, data = same, FUN = sum)
kept$of <- as.vector(table(same$patient))
kept <- kept[order(kept$attended / kept$of, kept$of), ]
same$row <- match(same$patient, kept$patient)
same$what <- factor(same$attended, c(1, 0), c("came", "missed"))
ggplot(same, aes(week, row, shape = what, colour = what)) +
  geom_point(size = 4.5, stroke = 1.3) +
  scale_shape_manual(values = c(15, 4)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = c(1, 4, 8, 12)) +
  scale_y_continuous(breaks = seq_len(nrow(kept)),
                     labels = paste(kept$attended, "of", kept$of)) +
  labs(x = "Week of the trial", y = "Appointments kept",
       shape = NULL, colour = NULL) +
  theme(panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## One percentage for each patient

The planner's first idea is to give every patient one number, the share of
appointments kept, and to compare the two groups of the trial.

Counselled patients kept 2.1 percentage
points more. Plausible values run from 1.7 points
fewer to 5.9 more (a 95% confidence interval). With
no real difference, a gap this large either way would turn up in about
27 trials in 100 (p =
0.27).

The method is broken all the same. A patient seen for one week scores 0% or 100%
and weighs as much as one seen for twelve. 114 of
302 patients are stuck at 100%, a ceiling that the usual comparison
of two averages knows nothing about. And the week has vanished, so we cannot ask
whether attendance wears off.

{{% lectures/code %}}

``` r
share <- aggregate(attended ~ patient + arm, data = weeks,
                   FUN = mean)
seen <- table(weeks$patient) # weeks each patient was in
c(never_missed = sum(share$attended == 1),
  one_week_only = sum(seen == 1))
```

     never_missed one_week_only 
              114            10 

``` r
by_arm <- split(share$attended, share$arm)
percent <- t.test(by_arm$counselling, by_arm$calls)
round(100 * c(gap = -diff(percent$estimate)[[1]],
              low = percent$conf.int[1],
              high = percent$conf.int[2]), 1)
```

     gap  low high 
     2.1 -1.7  5.9 

``` r
round(percent$p.value, 2)
```

    [1] 0.27

{{% /lectures/code %}}

## Three thousand strangers

So we keep every appointment. Each is a yes or a no, and the standard tool for
that is **logistic regression**. It describes how the odds of coming change with
the distance, with the week of the trial and with counselling.

Fed all 3,185 appointments, it says that
counselling raises attendance. With no real difference, a gap this large would
turn up either way in only about
13 trials in 1,000.

The good news treats these as
3,185 unrelated people. They come from
302, asked again and again. A patient's twelfth
week says nothing new about how far away that patient lives. The method is sure
because it thinks that it has met far more people than it has.

{{% lectures/code %}}

``` r
naive <- glm(attended ~ travel10 + week + arm,
             family = binomial, data = weeks)
round(cbind(coef(summary(naive))[, c(1, 2, 4)],
            confint.default(naive)), 3)
```

                   Estimate Std. Error Pr(>|z|)  2.5 % 97.5 %
    (Intercept)       2.759      0.164    0.000  2.438  3.081
    travel10         -0.208      0.026    0.000 -0.260 -0.157
    week             -0.046      0.015    0.002 -0.075 -0.016
    armcounselling    0.256      0.104    0.013  0.053  0.459

{{% /lectures/code %}}

## Give every patient a habit

Think of two patients who live equally far. One comes through rain and the other
finds a reason to stay at home. Each has a habit that nobody measured and that
lasts from week to week.

A **logistic mixed model** gives each patient such a habit, a private push up or
down on the odds of coming that is the same every week. Each therapist gets one
too. The push is called a
[**random intercept**](/lectures/psychological-statistics/mixed/).

The model does not fit 302 habits one by one. It
assumes that most patients are near the middle and few far out, in a bell curve,
and estimates how wide the curve is. It also takes for granted that habit has
nothing to do with distance. We count travel in tens of minutes.

{{% lectures/deeper %}}
The model in full, and a warning about units
<!--slot-->

The model works on the **log-odds**, the logarithm of the odds, where adding up
is safe: there is no floor and no ceiling.

$$\begin{aligned}
\text{log-odds} = {} & \text{common line} \\
& + \text{patient} + \text{therapist}
\end{aligned}$$

The command is `glmer()`, from the R package `lme4`. It estimates by maximum
likelihood with its default, the Laplace approximation.

Why tens of minutes? Suppose the folder had stored travel in seconds. The
information is the same. We collect what R says about it.

R complains that the predictors are on very different scales and that the model
"failed to converge": the search for the best estimates could not confirm that
it had arrived. A common reflex is to try another search method, here the one
called `bobyqa`. We try that, and then the honest repair, a sensible unit.

{{% lectures/table %}}
<div class="table-scroll">

| Travel counted in     | Per 10 minutes |      Fit |
|:----------------------|---------------:|---------:|
| Seconds               |         -0.238 | -1213.94 |
| Seconds, other search |         -0.207 | -1214.53 |
| Tens of minutes       |         -0.238 | -1213.94 |

</div>
<!--slot-->
Only the unit and the search changed. A higher fit is better.
{{% /lectures/table %}}

The warned first try had in fact arrived. Changing only the search did worse,
and still complained. Changing the unit removed the complaint. In minutes the
model also runs quietly; we keep tens because "per ten minutes" is easier to
say. When `glmer` warns, look at the scale of your predictors first.

Here is what the finished model prints.

`Family: binomial (logit)` says that the outcome is yes or no, on the log-odds
scale. `AIC` and its neighbours are for comparing models. Under
`Random effects`, read `Std.Dev.`, the width of the bell curve: patients spread
with 0.81 log-odds, therapists with
0.32. The line below counts rows,
patients and therapists. Check it: it shows whether R understood who is who.
Under `Fixed effects`, `(Intercept)` is the log-odds for a typical patient (no
push either way, therapist included) in the calls group, at week 0 and no
travel. Nobody is there, but every prediction starts from it. The other rows are
changes in log-odds.

Do the therapists earn their line? We fit the model without them.

{{% lectures/table %}}
<div class="table-scroll">

| In log-odds                | Without therapists |   With |
|:---------------------------|-------------------:|-------:|
| Travel, per 10 minutes     |             -0.231 | -0.238 |
| Week                       |             -0.048 | -0.048 |
| Counselling                |              0.287 |  0.292 |
| Uncertainty of counselling |              0.157 |  0.151 |
| Spread of patients         |              0.881 |  0.811 |

</div>
<!--slot-->
The same model without and with a push for each therapist.
{{% /lectures/table %}}

Without a therapist term, the differences between therapists are booked to their
patients, whose spread grows. The other numbers move little. A likelihood ratio
test favours keeping therapists (p =
.029). With only
16 of them, their spread is a rough figure.

{{% lectures/code %}}

``` r
weeks$seconds <- weeks$travel * 60
said <- character() # what R complains about
in_seconds <- function(...) {
  withCallingHandlers(
    glmer(attended ~ seconds + week + arm +
            (1 | patient) + (1 | therapist),
          family = binomial, data = weeks, ...),
    warning = function(w) {
      said <<- c(said, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
}
first <- in_seconds()
writeLines(strwrap(said, 60))
```

    Some predictor variables are on very different scales:
    consider rescaling
    Model failed to converge with max|grad| = 0.0206914 (tol =
    0.002, component 1)
    Model is nearly unidentifiable: very large eigenvalue -
    Rescale variables?;Model is nearly unidentifiable: large
    eigenvalue ratio - Rescale variables?

``` r
said <- character()
second <- in_seconds(control = glmerControl(optimizer = "bobyqa"))
length(said) # number of complaints this time
```

    [1] 3

``` r
model <- glmer(attended ~ travel10 + week + arm +
                 (1 | patient) + (1 | therapist),
               family = binomial, data = weeks)
data.frame(
  fit = c("seconds", "seconds, bobyqa", "tens of minutes"),
  per_10_min = round(c(600 * fixef(first)[["seconds"]],
                       600 * fixef(second)[["seconds"]],
                       fixef(model)[["travel10"]]), 3),
  logLik = round(c(logLik(first), logLik(second),
                   logLik(model)), 2))
```

                  fit per_10_min   logLik
    1         seconds     -0.238 -1213.94
    2 seconds, bobyqa     -0.207 -1214.53
    3 tens of minutes     -0.238 -1213.94

``` r
print(summary(model), correlation = FALSE)
```

    Generalized linear mixed model fit by maximum likelihood (Laplace
      Approximation) [glmerMod]
     Family: binomial  ( logit )
    Formula: attended ~ travel10 + week + arm + (1 | patient) + (1 | therapist)
       Data: weeks

         AIC      BIC   logLik deviance df.resid 
      2439.9   2476.3  -1213.9   2427.9     3179 

    Scaled residuals: 
        Min      1Q  Median      3Q     Max 
    -4.1013  0.2367  0.3011  0.3959  1.1522 

    Random effects:
     Groups    Name        Variance Std.Dev.
     patient   (Intercept) 0.6580   0.8112  
     therapist (Intercept) 0.1038   0.3222  
    Number of obs: 3185, groups:  patient, 302; therapist, 16

    Fixed effects:
                   Estimate Std. Error z value Pr(>|z|)    
    (Intercept)     3.13076    0.23556  13.291  < 2e-16 ***
    travel10       -0.23824    0.03998  -5.959 2.54e-09 ***
    week           -0.04782    0.01591  -3.005  0.00266 ** 
    armcounselling  0.29158    0.15106   1.930  0.05359 .  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
without <- glmer(attended ~ travel10 + week + arm + (1 | patient),
                 family = binomial, data = weeks)
sapply(list(without = without, with = model), function(m) {
  round(c(fixef(m)[-1],
          se_arm = sqrt(diag(vcov(m)))[[4]],
          sd_patient = attr(VarCorr(m)$patient, "stddev")[[1]]),
        3)
})
```

                   without   with
    travel10        -0.231 -0.238
    week            -0.048 -0.048
    armcounselling   0.287  0.292
    se_arm           0.157  0.151
    sd_patient       0.881  0.811

``` r
round(anova(without, model)[["Pr(>Chisq)"]][2], 3)
```

    [1] 0.029

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## What distance does

A mixed model reports **odds ratios**, which say what each change multiplies the
odds by for patients with the same habit and therapist. Below 1 lowers the odds, above 1
raises them.

{{% lectures/table %}}
<div class="table-scroll">

| What changes           | Odds multiplied by | Plausible range |
|:-----------------------|-------------------:|----------------:|
| 10 minutes more travel |               0.79 |    0.73 to 0.85 |
| One week later         |               0.95 |    0.92 to 0.98 |
| Counselling, not calls |               1.34 |   0.996 to 1.80 |

</div>
<!--slot-->
Practice trial (simulated). The plausible ranges are 95% confidence intervals.
{{% /lectures/table %}}

Longer journeys and later weeks lower the odds. Counselling raises them in our data, but its
range starts just below 1, which would mean no effect. With no real effect, a
gap this large either way would turn up in about
5 trials in 100 (p =
0.054). The data do not settle
whether counselled patients come more often, and they do not show that
counselling makes no difference.

Odds are not chances, so let us follow one patient.

{{% lectures/walkthrough id="1" %}}
What do ten more minutes do to one patient?
<!--slot-->

1.  Take a patient with a middling habit who lives 30 minutes away and gets the
    phone calls, in week 6. The model gives a chance of coming of 89.4%.

2.  Turn the chance into odds, which count the chance of coming for each chance
    of not coming.

    89.4 / 10.6 = 8.4

3.  Move this patient ten minutes farther away, and multiply the odds by the
    number from the table.

    8.4 × 0.79 = 6.6

4.  Turn the odds back into a chance.

    6.6 / (6.6 + 1) = 87%

{{% lectures/result %}}

The odds are multiplied by 0.79, yet the chance falls only from
89% to 87%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
x30 <- predict(model, data.frame(travel10 = 3, week = 6,
                                 arm = "calls"), re.form = NA)
now <- round(100 * plogis(x30)[[1]], 1) # typical patient, percent
odds <- round(now / (100 - now), 1)
times <- round(exp(fixef(model)[["travel10"]]), 2)
farther <- round(odds * times, 1)
c(chance = now, odds = odds, times = times, new_odds = farther,
  new_chance = round(100 * farther / (farther + 1)))
```

        chance       odds      times   new_odds new_chance 
         89.40       8.40       0.79       6.60      87.00 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So "0.79 means 21% fewer visits" is wrong, because
a high chance moves much less than the odds. The link between distance and missed
visits also does not show that moving the clinic would change anybody.

{{% lectures/deeper %}}
Three analyses of one trial
<!--slot-->

Psycholinguistics had our first habit, with percentages of correct answers.
Jaeger showed that an ANOVA on proportions can give spurious results, even after
the usual transformation, and advised logistic mixed models.[^2]

The second analysis, plain logistic regression, can be repaired without random
intercepts: add up each patient's errors before squaring them, so that a patient
counts once. These are **cluster-robust** standard errors.

{{% lectures/table %}}
<div class="table-scroll">

| Analysis           |  10 minutes farther |          Counselling |
|:-------------------|--------------------:|---------------------:|
| Weeks as strangers | 0.81 (0.77 to 0.85) |  1.29 (1.05 to 1.58) |
| Grouped by patient | 0.81 (0.76 to 0.87) |  1.29 (0.98 to 1.71) |
| Mixed model        | 0.79 (0.73 to 0.85) | 1.34 (0.996 to 1.80) |

</div>
<!--slot-->
Odds ratios with 95% intervals, practice trial (simulated). Only the first rules out no effect of counselling.
{{% /lectures/table %}}

For travel, the first interval is too narrow: compare it with the second, which
has the same estimate. For counselling it matters more, since only the first
interval leaves out 1. The mixed model's estimates are also a little further
from 1 than those of plain regression. That is not an error in either. They
answer different questions, as the next section shows. The three p-values for
counselling are .27 from percentages,
.013 from weeks taken as strangers
and .054 from the mixed model.

{{% lectures/code %}}

``` r
score <- model.matrix(naive) * residuals(naive, "response")
per_patient <- rowsum(score, weeks$patient) # a row a patient
grouped <- vcov(naive) %*% crossprod(per_patient) %*% vcov(naive)
terms <- c("travel10", "armcounselling")
look <- function(b, v) {
  se <- sqrt(diag(as.matrix(v)))[terms]
  round(cbind(estimate = b[terms], low = b[terms] - 1.96 * se,
              high = b[terms] + 1.96 * se), 3)
}
look(coef(naive), vcov(naive)) # weeks as strangers
```

                   estimate    low   high
    travel10         -0.208 -0.260 -0.157
    armcounselling    0.256  0.053  0.459

``` r
look(coef(naive), grouped)     # weeks grouped by patient
```

                   estimate    low   high
    travel10         -0.208 -0.277 -0.140
    armcounselling    0.256 -0.023  0.535

``` r
look(fixef(model), vcov(model)) # mixed model
```

                   estimate    low   high
    travel10         -0.238 -0.317 -0.160
    armcounselling    0.292 -0.005  0.588

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ci <- confint(model, parm = "beta_", method = "Wald")
round(exp(cbind(ratio = fixef(model), ci))[-1, ], 2)
```

                   ratio 2.5 % 97.5 %
    travel10        0.79  0.73   0.85
    week            0.95  0.92   0.98
    armcounselling  1.34  1.00   1.80

{{% lectures/then %}}
What do ten more minutes do to one patient?
{{% /lectures/then %}}
{{% lectures/then %}}
Three analyses of one trial
{{% /lectures/then %}}
{{% /lectures/code %}}

## One patient or the waiting room

We followed one patient, and the mixed model's odds ratio describes just that,
the same patient with the same habit and therapist, ten minutes farther away.
Such a comparison is called **conditional**. The planner asks about everybody who
lives at one distance, keen and reluctant together, which is a
**population average**.

The two are not the same, and three imagined patients show why.

{{% lectures/walkthrough id="2" %}}
Is the typical patient also the average one?
<!--slot-->

1.  All three live 30 minutes away, get the phone calls and are in week 6. Their
    habits are reluctant, middling and keen, one typical step (a standard
    deviation) apart. Their chances of coming are 77.8%, 89.4% and
    95.3%.

2.  The keen one gains little on the middle one, being near the top already, and
    the reluctant one loses more. The gain is
    5.9 points and the loss
    11.6 points.

3.  Average the three.

    (77.8 + 89.4 + 95.3) / 3 = 87.5%

{{% lectures/result %}}

The average, 87.5%, is below the typical patient's
89.4%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
three <- plogis(x30 + c(-1, 0, 1) * spread)
pct <- round(100 * three, 1)
c(reluctant = pct[1], middling = pct[2], keen = pct[3],
  mean = round(mean(pct), 1))
```

    reluctant  middling      keen      mean 
         77.8      89.4      95.3      87.5 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The model does the same with a thousand imagined patients spread along the bell
curve, and gets 86.7%. <a href="#fig-curves" class="quarto-xref">Figure 2</a> repeats this at
every distance.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Falling curves of the chance of coming against travel time from 0 to 110 minutes. Four thin grey curves lie far apart, the lowest dropping to about 15 percent. A dashed curve for the typical patient runs slightly above a solid curve for the average of patients." loading="lazy">
<figcaption>Figure 2: Practice trial (simulated). Chance of coming in week 6, phone calls, by travel time. Thin lines show patients one and two typical steps below and above the middle one.</figcaption>
</figure>

From 30 to 40 minutes the average chance falls from 86.7% to
84.0%, about 3%
fewer visits. Plain logistic regression aimed at this average all along and
lands close to it, though it claimed too much certainty.

Habit matters a great deal. With the same therapist, the phone calls, week 6 and
a journey of 30 minutes, the model puts the chance of coming between
63% and
98% for 95 patients in 100.

{{% lectures/code %}}

``` r
spread <- sqrt(sum(unlist(VarCorr(model)))) # patient, therapist
average <- function(log_odds, spread) {
  shifts <- qnorm(ppoints(1000)) * spread # 1000 patients
  sapply(log_odds, function(x) mean(plogis(x + shifts)))
}
at <- data.frame(travel10 = c(1, 3, 6, 9), week = 6,
                 arm = "calls")
x <- predict(model, at, re.form = NA) # shift zero
data.frame(minutes = 10 * at$travel10,
           typical = round(plogis(x), 3),
           average = round(average(x, spread), 3),
           glm = round(predict(naive, at, type = "response"), 3))
```

      minutes typical average   glm
    1      10   0.931   0.910 0.907
    2      30   0.894   0.867 0.865
    3      60   0.804   0.773 0.775
    4      90   0.668   0.646 0.648

{{% lectures/then %}}
Is the typical patient also the average one?
{{% /lectures/then %}}

``` r
line <- data.frame(travel10 = seq(0, 11, 0.1), week = 6,
                   arm = "calls")
eta <- predict(model, line, re.form = NA)
minutes <- 10 * line$travel10
few <- do.call(rbind, lapply(c(-2, -1, 1, 2), function(k)
  data.frame(minutes, k, chance = plogis(eta + k * spread))))
two <- data.frame(minutes,
  chance = c(plogis(eta), average(eta, spread)),
  who = rep(c("typical patient", "average of patients"),
            each = length(eta)))
ggplot(two, aes(minutes, chance)) +
  geom_line(data = few, aes(group = k), colour = "grey60") +
  geom_line(aes(linetype = who, colour = who), linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  scale_y_continuous(limits = c(0, 1), breaks = 0:4 / 4,
                     labels = paste0(0:4 * 25, "%")) +
  labs(x = "Travel to the clinic (minutes)",
       y = "Chance of coming", colour = NULL, linetype = NULL)
```

``` r
x <- predict(model, data.frame(travel10 = c(3, 4), week = 6,
                               arm = "calls"), re.form = NA)
at_30_40 <- average(x, spread)
at_30_40
```

            1         2 
    0.8666557 0.8395464 

``` r
exp(diff(qlogis(at_30_40))) # the population's odds ratio
```

            2 
    0.8050506 

``` r
sd_patient <- attr(VarCorr(model)$patient, "stddev")[[1]]
mor <- exp(sqrt(2) * sd_patient * qnorm(0.75))
mor
```

    [1] 2.167942

``` r
x30 <- predict(model, data.frame(travel10 = 3, week = 6,
                                 arm = "calls"), re.form = NA)
round(plogis(x30 + c(-1.96, 0, 1.96) * sd_patient), 2)
```

    [1] 0.63 0.89 0.98

{{% /lectures/code %}}

## Empty chairs by travel time

For each travel time we average over all kinds of habit, and over counselling
and calls half and half, since we cannot tell those two apart well. We take week
6, the middle of the trial.

{{% lectures/keynumber %}}
21
<!--slot-->

of every 100 appointments stay empty among patients an hour from the clinic, by
the model's reckoning (plausible values 16 to
26). Ten minutes away it is
8.

{{% /lectures/keynumber %}}

That is 2.6 times
as many empty chairs, booking for booking. <a href="#fig-planner" class="quarto-xref">Figure 3</a> draws the whole line. To
check it, the dots show what patients did keep, over all weeks, in groups of 15
minutes of travel.

<figure id="fig-planner">
<img src="figures/fig-planner-1.svg" alt="A line with a band falls from about 93 percent near zero minutes to about 60 percent at 105 minutes, the band widening to the right. Large dots lie close to the line. Two tiny dots for the longest journeys lie below it." loading="lazy">
<figcaption>Figure 3: Practice trial (simulated). Predicted chance of coming in week 6 (line, with its 95% band) and appointments kept (dots, larger for more appointments).</figcaption>
</figure>

Where the dots are large, the line passes close. The two lowest, beyond 90
minutes, lie under it and hold only
4 patients. The band is a
little too narrow, since it leaves out the doubt about how much patients differ.
These are chances for patients still in the trial. They give the planner no names
of who will miss next week.

{{% lectures/code %}}

``` r
plan <- expand.grid(travel10 = seq(0.5, 10.5, 0.5), week = 6,
                    arm = c("calls", "counselling"))
design <- model.matrix(~ travel10 + week + arm, plan)
x <- drop(design %*% fixef(model))
v <- as.matrix(vcov(model))
se <- sqrt(rowSums((design %*% v) * design))
plan$chance <- average(x, spread)
plan$low <- average(x - 1.96 * se, spread)
plan$high <- average(x + 1.96 * se, spread)
plan <- aggregate(cbind(chance, low, high) ~ travel10,
                  data = plan, FUN = mean)
empty <- plan[plan$travel10 %in% c(1, 3, 6, 9), ]
data.frame(minutes = 10 * empty$travel10,
           empty_of_100 = round(100 * (1 - empty$chance)),
           low = round(100 * (1 - empty$high)),
           high = round(100 * (1 - empty$low)))
```

      minutes empty_of_100 low high
    1      10            8   6   11
    2      30           12   9   15
    3      60           21  16   26
    4      90           33  24   42

``` r
group <- cut(weeks$travel, seq(0, 120, 15), include.lowest = TRUE)
seen_share <- data.frame(
  minutes = tapply(weeks$travel, group, mean),
  chance = tapply(weeks$attended, group, mean),
  rows = as.vector(table(group)))
ggplot(plan, aes(10 * travel10, chance)) +
  geom_ribbon(aes(ymin = low, ymax = high),
              fill = "#0f7981", alpha = 0.2) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = na.omit(seen_share),
             aes(minutes, chance, size = rows),
             colour = "#8a4b00") +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Travel to the clinic (minutes)",
       y = "Chance of coming") +
  guides(size = "none")
```

{{% /lectures/code %}}

## Words are a sample too

"You treated the patients as a sample of patients," says the psychologist. "In
my old laboratory we forgot that the words were a sample too."

Neither the folder nor the practice trial has words, so we take a real
experiment. A string of letters appears, and you decide whether it is a word.[^3] We
use only the real words, common or rare, with many look-alikes (other words one
letter away) or few. The answer is again yes or no, here right or wrong.

<figure id="fig-crossed">
<img src="figures/fig-crossed-1.svg" alt="Two grids. On the left, patients against therapists: the marks form a neat staircase, each patient in one column only. On the right, persons against 60 words: marks are scattered all over, about half of each column filled." loading="lazy">
<figcaption>Figure 4: Who meets whom. Left, practice trial (simulated), where each patient has one therapist (nested). Right, every fifth word of the experiment, where persons and words meet in many combinations (crossed).</figcaption>
</figure>

In the trial each patient has one therapist, so patients are **nested** in
therapists. In the experiment 25 people and
300 words meet in many combinations, so they are
**crossed**. The question is whether look-alikes help common words less than
rare ones.

{{% lectures/table %}}
<div class="table-scroll">

| Words  | Few look-alikes | Many |
|:-------|----------------:|-----:|
| Rare   |            94.0 | 95.6 |
| Common |            99.7 | 99.1 |

</div>
<!--slot-->
Percent of real words recognised, averaged over people. Look-alikes change rare words the most.
{{% /lectures/table %}}

Look-alikes add 1.6 points for rare words and take
about half a point from common ones. The traditional way averages over the words
and compares the people. It finds an **interaction**, meaning that the effect of
one thing depends on another. If there were none, a pattern this strong would turn up in
about 2 experiments in 100 (p =
0.018).

But it treats these words as the only words in the language. We want to speak
about other words too. So the model gets a habit for each word, easy or hard,
crossed with the habit of each person.

Now the interaction is no longer established. With none at all, one this large
either way would turn up in about
6 experiments in 100 (p =
0.058). The words get only a little of
the credit, for the same model without them already gives p =
0.054. Most of the step comes from
leaving percentages for odds, which behave differently near 100%. What the words
add is honest doubt, since every estimate becomes less certain.

{{% lectures/deeper %}}
The word models, and how many slopes
<!--slot-->

With "rare" and "few look-alikes" as the starting point, the model's numbers are
changes in log-odds: the advantage of common words among words with few
look-alikes, what look-alikes add among rare words, and the interaction. Words
differ about as much as people do. In chances:

{{% lectures/table %}}
<div class="table-scroll">

| Word, look-alikes | Typical | Average |
|:------------------|--------:|--------:|
| Rare, few         |    96.9 |    93.9 |
| Common, few       |    99.9 |    99.7 |
| Rare, many        |    98.0 |    95.8 |
| Common, many      |    99.6 |    99.1 |

</div>
<!--slot-->
Percent correct: a typical person with a typical word, and the average over people and words.
{{% /lectures/table %}}

Rare words with few look-alikes are missed most. A typical person with a typical
word does better than the average over people and words, the gap we met with
attendance. The average is close to the percentages in the data.

Leaving out the words makes every standard error smaller:

{{% lectures/table %}}
<div class="table-scroll">

| Standard error of | People only | With words |
|:------------------|------------:|-----------:|
| Starting point    |        0.25 |       0.31 |
| Common words      |        0.58 |       0.63 |
| Many look-alikes  |        0.21 |       0.29 |
| Interaction       |        0.69 |       0.77 |

</div>
<!--slot-->
In log-odds.
{{% /lectures/table %}}

Baayen and colleagues showed how to model persons and items crossed,[^4]
and Judd and colleagues showed that leaving out either sample can bias the
analysis substantially.[^5]

Does it help more to some people than to others that a word is common? The model
can give each person a private effect of how common a word is, its frequency: a
**random slope**, written `(frequency | person)`. With it or without, common
words keep a large advantage and the interaction is not established. Each
person saw all four kinds of word, so each could have an own effect of
frequency, of look-alikes and of both together: the **maximal** model. Words get
no slope, since each word is of one kind only.

Barr and colleagues advise exactly that for a confirmatory test, since leaving
out slopes can raise the rate of false alarms.[^6] Matuschek and colleagues
answer that the maximal model can lose much power, and that the data should have
a say in which terms stay.[^7] Both wrote about linear mixed models; the
same pull is felt here. Try it.

{{% lectures/table %}}
<div class="table-scroll">

| Fit                 | Frequency (SE) | Interaction p |
|:--------------------|---------------:|--------------:|
| No slope            |    3.12 (0.63) |          .058 |
| Slope (singular)    |    2.62 (0.67) |          .058 |
| Slope, other search |    2.79 (0.75) |          .059 |
| Maximal (singular)  |    3.43 (1.31) |          .186 |

</div>
<!--slot-->
Four fits of the same data, in log-odds.
{{% /lectures/table %}}

A **singular** fit is one where part of the random structure has collapsed: a
spread of zero, or shifts that move in perfect step, such as a correlation of
exactly 1 or -1. The first slope model is singular. The same model, on the same
data, searched with `bobyqa`, is not, and it fits better (log-likelihood
-415.75 against
-415.94). So the first search had stopped short.
The maximal model stays singular: 25 people, who are
nearly always right, cannot fill a table of four spreads and six correlations.

An honest analyst fixes the order of retreat before looking: the maximal model,
then another search method, then fewer correlations or slopes, keeping the slope
of the effect in question. Then report every step. For the effect of frequency
we would report the model with a frequency slope, searched with `bobyqa`, and
say that the maximal model was singular. If the question is the interaction,
Barr and colleagues would want its slope too, which only the maximal model has,
and there p is .19.

{{% lectures/code %}}

``` r
slope <- glmer(correct ~ frequency * density +
                 (frequency | person) + (1 | item),
               family = binomial, data = real)
bobyqa <- glmerControl(optimizer = "bobyqa",
                       optCtrl = list(maxfun = 1e5))
again <- update(slope, control = bobyqa)
maximal <- update(again, . ~ frequency * density +
                    (frequency * density | person) + (1 | item))
report <- function(m) {
  s <- coef(summary(m))
  data.frame(logLik = round(logLik(m)[1], 2),
             singular = isSingular(m),
             freq = round(s[2, 1], 2),
             freq_se = round(s[2, 2], 2),
             inter_p = round(s[4, 4], 3))
}
fits <- list(none = crossed, slope = slope,
             bobyqa = again, maximal = maximal)
do.call(rbind, lapply(fits, report))
```

             logLik singular freq freq_se inter_p
    none    -418.40    FALSE 3.12    0.63   0.058
    slope   -415.94     TRUE 2.62    0.67   0.058
    bobyqa  -415.75    FALSE 2.79    0.75   0.059
    maximal -413.89     TRUE 3.43    1.31   0.186

``` r
sapply(list(slope = slope, bobyqa = again), function(m)
  round(attr(VarCorr(m)$person, "correlation")[1, 2], 2))
```

     slope bobyqa 
     -1.00  -0.84 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
words <- read.csv("../../data/words.csv")
real <- words[words$stimulus == "word", ]
real$frequency <- factor(real$frequency, c("low", "high"))
real$density <- factor(real$density, c("low", "high"))
c(people = length(unique(real$person)),
  words = length(unique(real$item)))
```

    people  words 
        25    300 

``` r
one <- unique(weeks[c("patient", "therapist")])
range(table(one$patient))  # therapists per patient
```

    [1] 1 1

``` r
range(table(real$person))  # words per person
```

    [1] 140 150

``` r
range(table(real$item))    # persons per word
```

    [1]  5 21

``` r
one <- one[order(one$therapist), ]
nr <- as.numeric(factor(real$item))
some <- real[nr %% 5 == 0, ] # every fifth word, to be seen
meet <- rbind(
  data.frame(design = "Nested: trial", x = one$therapist,
             y = seq_len(nrow(one))),
  data.frame(design = "Crossed: words", x = some$person,
             y = as.numeric(factor(some$item))))
meet$design <- factor(meet$design, unique(meet$design))
ggplot(meet, aes(x, y)) +
  geom_tile(fill = "#0f7981") +
  facet_wrap(~design, scales = "free") +
  labs(x = "Therapist (left) or person (right)",
       y = "Patient (left) or word (right)")
```

``` r
p <- with(real, tapply(correct,
                       list(person, frequency, density), mean))
round(100 * apply(p, 2:3, mean), 1) # frequency by density
```

          low high
    low  94.0 95.6
    high 99.7 99.1

``` r
gain <- p[, , "high"] - p[, , "low"] # what density adds
paired <- t.test(gain[, "high"], gain[, "low"], paired = TRUE)
round(c(t = paired$statistic[[1]], p = paired$p.value), 3)
```

         t      p 
    -2.547  0.018 

``` r
crossed <- glmer(correct ~ frequency * density +
                   (1 | person) + (1 | item),
                 family = binomial, data = real)
VarCorr(crossed)
```

     Groups Name        Std.Dev.
     item   (Intercept) 0.98887 
     person (Intercept) 0.90845 

``` r
round(coef(summary(crossed)), 3)
```

                              Estimate Std. Error z value Pr(>|z|)
    (Intercept)                  3.438      0.307  11.205    0.000
    frequencyhigh                3.121      0.628   4.966    0.000
    densityhigh                  0.461      0.295   1.564    0.118
    frequencyhigh:densityhigh   -1.456      0.766  -1.899    0.058

``` r
cells <- expand.grid(
  frequency = factor(c("low", "high"), c("low", "high")),
  density = factor(c("low", "high"), c("low", "high")))
x <- predict(crossed, cells, re.form = NA)
cells$typical <- round(100 * plogis(x), 1)
s <- sqrt(sum(unlist(VarCorr(crossed))))
cells$average <- round(100 * average(x, s), 1)
cells
```

      frequency density typical average
    1       low     low    96.9    93.9
    2      high     low    99.9    99.7
    3       low    high    98.0    95.8
    4      high    high    99.6    99.1

``` r
people <- glmer(correct ~ frequency * density + (1 | person),
                family = binomial, data = real)
round(cbind(se_without = coef(summary(people))[, 2],
            se_with = coef(summary(crossed))[, 2]), 2)
```

                              se_without se_with
    (Intercept)                     0.25    0.31
    frequencyhigh                   0.58    0.63
    densityhigh                     0.21    0.29
    frequencyhigh:densityhigh       0.69    0.77

``` r
round(coef(summary(people))[4, 4], 3)
```

    [1] 0.054

{{% lectures/then %}}
The word models, and how many slopes
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the program put in

A program made the practice trial, so here we can open it and see what it put
in.

{{% lectures/table %}}
<div class="table-scroll">

| What changes           | Put in | Found |
|:-----------------------|-------:|------:|
| 10 minutes more travel |   0.78 |  0.79 |
| One week later         |   0.93 |  0.95 |
| Counselling, not calls |   1.49 |  1.34 |

</div>
<!--slot-->
Practice trial (simulated). Odds ratios put in, and ours.
{{% /lectures/table %}}

All three built values lie inside our plausible ranges. Counselling really does
raise attendance in the practice trial, by more than we estimated, and our data
could not show it for sure. That is why "not significant" never means "no
difference".

{{% lectures/deeper %}}
For a paper, two more numbers, and what was built in
<!--slot-->

A sentence for the paper:

> In a simulated trial, 3,185 appointments of
> 302 patients were analysed with a logistic mixed
> model with random intercepts for patients (SD 0.81) and
> 16 therapists (SD
> 0.32). Conditional on patient and
> therapist, the odds of attending were lower with each 10 minutes of travel (OR
> 0.79, 95% CI
> 0.73 to 0.85) and with each
> week (OR 0.95, 95% CI
> 0.92 to 0.98). The difference
> between counselling and calls was uncertain (OR
> 1.34, 95% CI
> 0.996 to
> 1.80).

Name the software, the estimation method (here `glmer`'s default, the Laplace
approximation) and how any warning was resolved.

The **median odds ratio** puts the spread among patients into one number. Take
two patients at random who match in everything in the model, and divide the
larger odds by the smaller. The median of that ratio over many pairs depends on
the patient spread alone.[^8] With \(\sigma\) the standard deviation of
patients, it is <span class="lc-nowrap">\(\exp(\sqrt{2}\,\sigma \times 0.6745)\).</span> Here it is
2.2, about as much as
32 extra minutes of travel.

The average curve also has its own odds ratio, from 30 to 40 minutes:
0.81, against
0.79 for one patient. The average falls more
gently on the log-odds scale. Here the two are close. With more spread between
patients they part further.

The program behind the trial, `therapy.R`, also let attendance depend a little on
age, which our model left out. It built the spread of patients' habits as 0.9
log-odds and of therapists' as 0.5. We found 0.81 and
0.32.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
built <- c(travel10 = -0.25, week = -0.07, armcounselling = 0.4)
round(cbind(built, found = fixef(model)[names(built)],
            ci[names(built), ]), 3)
```

                   built  found  2.5 % 97.5 %
    travel10       -0.25 -0.238 -0.317 -0.160
    week           -0.07 -0.048 -0.079 -0.017
    armcounselling  0.40  0.292 -0.005  0.588

{{% /lectures/code %}}

## What the planner can book on

The planner wants it on one line.

{{% lectures/takeaway %}}

In the practice trial about 21 appointments
in 100 stayed empty an hour from the clinic (95% confidence interval
16 to 26) and
8 ten minutes away. Whether counselling
fills chairs was not settled.

{{% /lectures/takeaway %}}

These figures come from a made-up trial, so they show how the clinic could work
such a thing out from its own appointment book.

"And counselling," asks the planner, "does that bring them in?" You will not
promise it. The odds ratio leaned that way but its range still reaches 1.

[^1]: `therapy.csv`, simulated for this course by the script `therapy.R`;
    [download the file](/lectures/data/therapy.csv). Only the patient number,
    age, sex and disease come from Janosi, A., Steinbrunn, W., Pfisterer, M., &
    Detrano, R. (1989). *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning
    Repository. <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^2]: Jaeger, T. F. (2008). Categorical data analysis: Away from ANOVAs
    (transformation or not) and towards logit mixed models. *Journal of Memory
    and Language*, 59(4), 434--446. <https://doi.org/10.1016/j.jml.2007.11.007>.

[^3]: `words.csv`, the lexical decision part of the data set `fhch2010` of
    the R package `afex` (GPL);
    [download the file](/lectures/data/words.csv). The experiment: Freeman, E.,
    Heathcote, A., Chalmers, K., & Hockley, W. (2010). Item effects in
    recognition memory for words. *Journal of Memory and Language*, 62(1),
    1--18. <https://doi.org/10.1016/j.jml.2009.09.004>.

[^4]: Baayen, R. H., Davidson, D. J., & Bates, D. M. (2008). Mixed-effects
    modeling with crossed random effects for subjects and items. *Journal of
    Memory and Language*, 59(4), 390--412.
    <https://doi.org/10.1016/j.jml.2007.12.005>.

[^5]: Judd, C. M., Westfall, J., & Kenny, D. A. (2012). Treating stimuli as a
    random factor in social psychology. *Journal of Personality and Social
    Psychology*, 103(1), 54--69. <https://doi.org/10.1037/a0028347>.

[^6]: Barr, D. J., Levy, R., Scheepers, C., & Tily, H. J. (2013). Random
    effects structure for confirmatory hypothesis testing: Keep it maximal.
    *Journal of Memory and Language*, 68(3), 255--278.
    <https://doi.org/10.1016/j.jml.2012.11.001>.

[^7]: Matuschek, H., Kliegl, R., Vasishth, S., Baayen, H., & Bates, D.
    (2017). Balancing Type I error and power in linear mixed models. *Journal of
    Memory and Language*, 94, 305--315.
    <https://doi.org/10.1016/j.jml.2017.01.001>.

[^8]: Merlo, J., Chaix, B., Ohlsson, H., et al. (2006). A brief conceptual
    tutorial of multilevel analysis in social epidemiology: using measures of
    clustering in multilevel logistic regression to investigate contextual
    phenomena. *Journal of Epidemiology and Community Health*, 60(4), 290--297.
    <https://doi.org/10.1136/jech.2004.029454>.
