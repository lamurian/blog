---
title: Who Comes Back Next Week?
description: >-
  Empty chairs cost a clinic time, and some patients miss far more than others.
  A logistic mixed model for attendance, one patient against the whole waiting
  room, and words that are a sample too.
date: 2026-12-26T00:00:00.000Z
weight: 120
tags:
  - psychology
  - r
  - regression
math: true
params:
  kind: lecture
---


Three o'clock, and the chair is empty. The psychologist waits ten minutes and
closes the file. "People who want to get better come," says the doctor. The
clinic's planner has no theory. "I book rooms. Tell me who comes back next
week."

We can ask the clinic's trial. It is **simulated**.[^1] Our patients were
drawn by lot into counselling or friendly phone calls, weekly for twelve weeks.
The column `attended` is 1 if the patient came to that week's session or took
the call, and 0 if not.

If you start here, you need logistic regression and odds ratios, which
[Predicting Yes or No](/lectures/biostatistics/glm/) teaches. Random intercepts
belong to [Patients Belong to Therapists](/lectures/stats-in-psych/mixed/), and
we remind you of them in a line.

## Count the empty chairs

Be exact about what is counted. A row is a week in which a patient was still in
the trial. Week 0 is not there, and the weeks after somebody left are not
counted as missed. So "attendance is 86%"
means: of the appointments of people still taking part. Leaving is not random
here, and
[Patients Belong to Therapists](/lectures/stats-in-psych/mixed/) discusses what
that does. The column `travel` is the one-way journey in minutes.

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

{{% /lectures/code %}}

## One percentage for each patient

The first idea is tidy. Give each patient a percentage of appointments kept,
and compare the arms with a t-test.

Counselled patients kept 2.1
percentage points more, p = .27.
Three things are wrong with the way we got there. A patient seen for one week
scores 0% or 100%, and weighs as much as a patient seen for twelve.
114 of 302 patients stand at 100%, against
a ceiling that the t-test knows nothing about. And the week has vanished, so we
cannot ask whether attendance wears off.

Psycholinguistics had the same habit, with percentages correct. Jaeger showed
that an ANOVA on proportions can give spurious results, even after the usual
transformation, and advised logistic mixed models.[^2]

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

The second idea keeps every row. Attendance is a yes or a no, so we use
logistic regression.

Now counselling raises attendance, p =
.013.
The price of this good news is an assumption: that the 3185 rows are
3185 unrelated people. They are 302
people, asked again and again. Travel and arm belong to the patient. Seeing the
same patient a twelfth time tells us nothing new about what distance does.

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

Think of two patients who live equally far. One comes through rain. The other
finds a reason. Each has a habit that we did not measure and that lasts from
week to week.

A **logistic mixed model** gives every patient a private shift up or down on the
log-odds scale of coming, and every therapist another:

$$\text{log-odds} = \text{common line} + \text{patient} + \text{therapist}$$

The model does not estimate 302 free numbers. It
assumes that the shifts scatter around zero in a bell curve, and estimates how
wide the bell is. It also assumes that a patient's habit is unrelated to the
distance travelled. These are the **random intercepts** of
[the chapter before](/lectures/stats-in-psych/mixed/), now for a yes or no. The
command is `glmer()`.

## Mind the units

Why tens of minutes? Suppose the folder had stored travel in seconds. The
information is the same. We collect what R says about it.

"Failed to converge" means that the search for the best estimates could not
confirm that it had arrived. A common reflex is to try another search method,
here the one called `bobyqa`. We try that, and then the honest repair, a
sensible unit.

A higher `logLik` is a better fit. The warned first try had in fact arrived.
Changing only the method did worse, and still complained. Changing the unit
removed the complaint. In minutes the model also runs quietly; we keep tens
because "per ten minutes" is easier to say. When `glmer` warns, look at the
scale of your predictors first.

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

{{% /lectures/code %}}

## Read the output

`Family: binomial (logit)` says that the outcome is yes or no, on the log-odds
scale. `AIC` and its neighbours are for comparing models.

Under `Random effects`, read `Std.Dev.`, the width of the bell. Patients spread
with 0.81 log-odds,
therapists with
0.32. The line below
counts rows, patients and therapists. Check it: it shows whether R understood
who is who.

Under `Fixed effects`, `(Intercept)` is the log-odds for a typical patient
(shift zero) in the calls arm, at week 0 and no travel. Nobody is there, but
every prediction starts from it. The other rows are changes in log-odds. We turn
them into odds ratios.

Each ten minutes of travel multiplies the odds of coming by
0.79. Each week of the trial
multiplies them by 0.95.
Counselling multiplies them by
1.34, but the interval runs
from 0.996, just on the side of no
effect (a ratio of 1), to
1.80, and p =
.054.
The data do not settle whether counselled patients come more often.

Do the therapists earn their line? We fit the model without them.

Without a therapist term, the differences between therapists are booked to their
patients, whose spread grows. The other numbers move little. The comparison
favours keeping therapists. With only
16 of them, their spread is a rough figure.

{{% lectures/code %}}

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
ci <- confint(model, parm = "beta_", method = "Wald")
round(exp(cbind(ratio = fixef(model), ci))[-1, ], 2)
```

                   ratio 2.5 % 97.5 %
    travel10        0.79  0.73   0.85
    week            0.95  0.92   0.98
    armcounselling  1.34  1.00   1.80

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

## Three answers, side by side

For travel, the plain regression promised a narrow interval. One repair keeps
`glm` and adds up each patient's errors before squaring them, so that a patient
counts once. These are **cluster-robust** standard errors.

The first interval for travel is too narrow: compare it with the second, which
has the same estimate. For the arm it matters more, since only the first
interval leaves out zero. The mixed model's estimates are also a little further
from zero than those of `glm`. That is not an error in either. They answer
different questions. So one trial has now given three p-values for the arm:
.27 from percentages,
.013
from weeks taken as strangers and
.054
from the mixed model.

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

## One patient, or the waiting room?

The odds ratio of `glmer` is **conditional**: it compares the same patient, with
the same habit and therapist, ten minutes farther away. The `glm` estimate is a
**population average**: it compares everybody who lives at one distance with
everybody who lives ten minutes farther.

To see the gap, we draw the curve of a typical patient (shift zero) and the
average of the curves of many patients. We imagine 1,000 of them, spread as the
model says patients and therapists differ.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Falling curves of the chance of coming against travel time from 0 to 110 minutes. Four thin grey curves lie far apart, the lowest dropping to about 15 percent. A dashed curve for the typical patient runs slightly above a solid curve for the average of patients." loading="lazy">
<figcaption>Figure 1: SIMULATED trial: chance of coming in week 6, calls arm, by travel time. Thin lines: patients one and two standard deviations below and above the typical one.</figcaption>
</figure>

The averages agree closely with `glm`, which was aiming at them all along. Its
fault was the uncertainty. The typical patient comes more often than the
average, because near the top of the scale a keen patient cannot gain as much
as a reluctant one loses.

The average curve also falls more gently on the log-odds scale. Here is its
own odds ratio, from 30 to 40 minutes.

It is 0.81, against
0.79 for one patient. Here the
two are close. With more spread between patients they part further. The planner
needs the average, because every booked patient fills or empties a chair, not
only the typical one.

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

``` r
library(ggplot2)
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
  geom_line(data = few, aes(group = k), colour = "grey70") +
  geom_line(aes(linetype = who, colour = who), linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  scale_y_continuous(limits = c(0, 1)) +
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

{{% /lectures/code %}}

## How different are the patients?

A standard deviation of log-odds means little to anybody. The **median odds
ratio** helps. Take two patients at random who match in everything in the model,
and divide the larger odds by the smaller. The median of that ratio, over many
pairs, is a function of the patient spread alone.[^3]

The median odds ratio is 2.2, about as much as
32 extra minutes of travel.
The second line says it in chances. Take one therapist, the calls arm, week 6:
95% of patients who live 30 minutes away have a chance of coming between
63% and
98%. Two patients with the same
journey can be very different bookings.

{{% lectures/code %}}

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

## What the planner gets

For each travel time we average over patients, and over the two arms, half and
half, since we cannot tell them apart well. We take week 6, the middle of the
trial. The band carries the uncertainty of
the fixed effects only, so it is a little too narrow.

<figure id="fig-planner">
<img src="figures/fig-planner-1.svg" alt="A line with a band falls from about 93 percent near zero minutes to about 60 percent at 105 minutes, the band widening to the right. Large dots lie close to the line. Two tiny dots for the longest journeys lie below it." loading="lazy">
<figcaption>Figure 2: SIMULATED trial: predicted chance of coming in week 6 by travel time (line, 95% band), and the share of appointments kept in all weeks by patients grouped in steps of 15 minutes (dots; size shows how many).</figcaption>
</figure>

The dots are a check: the model should pass near what was seen. In
<a href="#fig-planner" class="quarto-xref">Figure 2</a> it does where the dots are large. The two lowest dots, beyond 90
minutes, lie under the line, and hold only
4 patients. The planner can
expect
2.6 times as many
empty chairs from patients an hour away as from those ten minutes away. These numbers are for
patients still in the trial. They say that distant patients come less, not that
moving the clinic would change anybody. And nothing here lets us promise that
counselling fills chairs.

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
  labs(x = "Travel to the clinic (minutes)",
       y = "Chance of coming", size = "Appointments")
```

{{% /lectures/code %}}

## Words are a sample too

"You treated our patients as a sample of patients," says the psychologist. "In
my old laboratory we forgot that the words were a sample too."

We leave the clinic for a classic experiment: a string of letters appears, and
you decide whether it is a word.[^4] We use only the trials with real
words. They are common or rare (`frequency`), with many look-alike words or few
(`density`). The outcome is again a yes or no: `correct`.

<figure id="fig-crossed">
<img src="figures/fig-crossed-1.svg" alt="Two grids. On the left, patients against therapists: the marks form a neat staircase, each patient in one column only. On the right, persons against 60 words: marks are scattered all over, about half of each column filled." loading="lazy">
<figcaption>Figure 3: Who meets whom. Left, SIMULATED trial: each patient has one therapist (nested). Right, every fifth word of the experiment: persons and words meet in many combinations (crossed).</figcaption>
</figure>

Patients are **nested** in therapists: each belongs to one. Persons and words
are **crossed**: each person sees many words, and many persons see each word.

The traditional analysis averages over the words, so that each person has four
percentages, and compares them within persons. Does density help common words
less than rare ones?

Look-alikes add 1.6 points for rare
words and take 0.5 from common ones,
and p = .018: an "interaction". But
this test treats the words as if they were the only words in the language. It
asks whether other people, reading *these* words, would show the pattern. We
want to speak about other words too. Baayen and colleagues showed how a mixed
model with persons and items crossed does that,[^5] and Judd and colleagues
showed that leaving out either sample can bias the analysis
substantially.[^6]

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

{{% /lectures/code %}}

## Two shifts that cross

The model gets a shift for each person and one for each word.

Words differ about as much as people do. With `low` as the first level,
`frequencyhigh` is the advantage of common over rare words among words with few
look-alikes, and `densityhigh` what look-alikes add among rare words. The last
row is the interaction. In chances:

Common words are almost always recognised. Rare words with few look-alikes are
missed most. A typical person with a typical word does better than the average
over people and words, the gap we met with attendance. The `average` column is
close to the percentages in the data above.

The interaction now has p =
.058. Before you
credit the words with that change, fit the model without them.

Without words, p is already
.054. So the step
from the paired test is mostly not about words. It comes from leaving
percentages for log-odds: near 100%, a gap in one and a gap in the other behave
differently. What the words add is honest width, larger standard errors in
every row.

{{% lectures/code %}}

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

{{% /lectures/code %}}

## How many slopes?

Perhaps frequency also matters more to some people than to others. That is a
**random slope**, `(frequency | person)`. Each person saw all four kinds of
word, so we could let each have an own effect of frequency, of density and of
both together: the **maximal** model. Words get no slope, since each word is of
one kind only.

Barr and colleagues advise exactly that for a confirmatory test, since leaving
out slopes can raise the rate of false alarms.[^7] Matuschek and colleagues
answer that the maximal model can lose much power, and that the data should
have a say in which terms stay.[^8] Both wrote about linear mixed
models; the same pull is felt here. Try it.

A **singular** fit is one where part of the random structure has collapsed: a
spread of zero, or shifts that move in perfect step, such as a correlation of
exactly 1 or -1. The first slope model is
singular. The same model, on the same data, searched with `bobyqa`, is not, and
its `logLik` is higher. So the first search had stopped short. The maximal
model stays singular: 25 people, who are nearly always right, cannot fill a
table of four spreads and six correlations.

An honest analyst fixes the order of retreat before looking: the maximal model,
then another search method, then fewer correlations or slopes, keeping the
slope of the effect in question. Then report every step. We would report the
model with a frequency slope, searched with `bobyqa`, and say that the maximal
model was singular. The frequency effect is large in all four. The interaction
is not established in any of them, and in the maximal model p is
.19.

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

## What goes in the paper

> In a simulated trial, 3185 appointments of
> 302 patients were analysed with a logistic mixed
> model with random intercepts for patients (SD
> 0.81) and
> 16 therapists (SD
> 0.32). Conditional on
> patient and therapist, the odds of attending were lower with each 10 minutes
> of travel (OR 0.79, 95% CI
> 0.73 to
> 0.85) and with each week (OR
> 0.95, 95% CI
> 0.92 to
> 0.98). The difference between counselling
> and calls was uncertain (OR
> 1.34, 95% CI
> 0.996 to
> 1.80).

Name the software, the estimation method (here `glmer`'s default, the Laplace
approximation) and how any warning was resolved.

The common misreading has two layers. An odds ratio of
0.79 is not
21% fewer visits: from 30 to
40 minutes the average chance falls from
86.7% to
84.0%, about
3% fewer. And the
0.79 is a statement about one
patient, not about the clinic's population.

## How close did we come?

The trial is simulated, so we can open `therapy.R`. It built attendance from
travel, week, arm, a little from age (which our model left out), and a habit for
each patient and therapist.

All three built values lie inside their intervals. Counselling really does raise
attendance in this invented world, by more than we estimated, and our data could
not show it for sure. The spreads were built as 0.9 for patients and 0.5 for
therapists; we found 0.81 and
0.32.

We know more about who comes: distance, the week, and a habit of each person's
own. Earlier chapters found that counselled patients' depression scores fell
further in this trial. The psychologist has the next question: *how* does
counselling help? That is
[What Carries the Effect?](/lectures/stats-in-psych/path/).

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

[^1]: `therapy.csv`, simulated for this course by the script `therapy.R`;
    [download the file](/lectures/data/therapy.csv). Only the patient number,
    age, sex and disease come from Janosi, A., Steinbrunn, W., Pfisterer, M., &
    Detrano, R. (1989). *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning
    Repository. <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^2]: Jaeger, T. F. (2008). Categorical data analysis: Away from ANOVAs
    (transformation or not) and towards logit mixed models. *Journal of Memory
    and Language*, 59(4), 434--446. <https://doi.org/10.1016/j.jml.2007.11.007>.

[^3]: Merlo, J., Chaix, B., Ohlsson, H., et al. (2006). A brief conceptual
    tutorial of multilevel analysis in social epidemiology: using measures of
    clustering in multilevel logistic regression to investigate contextual
    phenomena. *Journal of Epidemiology and Community Health*, 60(4), 290--297.
    <https://doi.org/10.1136/jech.2004.029454>.

[^4]: `words.csv`, the lexical decision part of the data set `fhch2010` of
    the R package `afex` (GPL);
    [download the file](/lectures/data/words.csv). The experiment: Freeman, E.,
    Heathcote, A., Chalmers, K., & Hockley, W. (2010). Item effects in
    recognition memory for words. *Journal of Memory and Language*, 62(1),
    1--18. <https://doi.org/10.1016/j.jml.2009.09.004>.

[^5]: Baayen, R. H., Davidson, D. J., & Bates, D. M. (2008). Mixed-effects
    modeling with crossed random effects for subjects and items. *Journal of
    Memory and Language*, 59(4), 390--412.
    <https://doi.org/10.1016/j.jml.2007.12.005>.

[^6]: Judd, C. M., Westfall, J., & Kenny, D. A. (2012). Treating stimuli as a
    random factor in social psychology. *Journal of Personality and Social
    Psychology*, 103(1), 54--69. <https://doi.org/10.1037/a0028347>.

[^7]: Barr, D. J., Levy, R., Scheepers, C., & Tily, H. J. (2013). Random
    effects structure for confirmatory hypothesis testing: Keep it maximal.
    *Journal of Memory and Language*, 68(3), 255--278.
    <https://doi.org/10.1016/j.jml.2012.11.001>.

[^8]: Matuschek, H., Kliegl, R., Vasishth, S., Baayen, H., & Bates, D.
    (2017). Balancing Type I error and power in linear mixed models. *Journal of
    Memory and Language*, 94, 305--315.
    <https://doi.org/10.1016/j.jml.2017.01.001>.
