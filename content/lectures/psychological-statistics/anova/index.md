---
title: Two Groups, Many Visits
description: >-
  Counselled patients and called patients both feel better, so did counselling
  do more? We look for parallel lines, compare the two changes, and give
  everybody the same starting line, in a simulated trial with three visits.
date: 2023-07-15T00:00:00.000Z
weight: 30
tags:
  - psychology
  - r
  - hypothesis
math: true
aliases:
  - /lectures/stats-in-psych/anova/
  - /lectures/stats-in-psych/anova/slide/
params:
  kind: lecture
---


The psychologist has brought a habit from the journals to your desk at the heart
clinic. It takes the two groups of a trial one at a time, tests in each whether
the scores fell, and compares the verdicts. "Before we do that to anything that
matters," says the psychologist, "I want to see it work where we know the
answer."

The place to try it is [the practice
trial](/lectures/psychological-statistics/constructs/#is-three-points-a-lot) of
counselling against friendly phone calls, which a program made up and in which
each patient was drawn by lot into one of the two.[^1] Its patients filled
in the PHQ-9 every week, nine questions about the last two weeks added to a
score from 0 to 27. More means more symptoms of depression, and the score is for
screening and makes no diagnosis. The doctor, who wants a clear finding, can
already see that the counselled patients end lower. "Both groups feel better,"
says the psychologist. "Did the counselled patients improve *more*?"

Two tools come up on the way. A **t-test** asks whether two averages differ by
more than chance would easily make, and an **analysis of variance**, ANOVA, asks
the same of several averages at once. See
[Do the Sick Differ?](/lectures/biostatistics/par-meandiff/)

## One row for each patient

A trial calls its two groups **arms**. We take three visits, week 0 before
anything began and then weeks 6 and 12. Each patient gets one row with the
three scores side by side.

{{% lectures/table %}}
<div class="table-scroll">

| Arm         | Week 0 | Week 6 | Week 12 |
|:------------|-------:|-------:|--------:|
| Phone calls |      6 |      6 |       4 |
| Phone calls |     10 |     15 |      16 |
| Counselling |     18 |      9 |       6 |
| Counselling |     11 |     10 |      14 |

</div>
<!--slot-->
Practice trial (simulated): four patients. Scores go down for some and up for others.
{{% /lectures/table %}}

Not everybody stayed to the end. Of the 302 patients,
232 have all three scores, 110 with phone
calls and 122 with counselling. We work with
those, and come to the other 70 further down.

{{% lectures/code %}}

``` r
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
therapy$arm <- factor(therapy$arm,
                      levels = c("calls", "counselling"))
three <- therapy[therapy$week %in% c(0, 6, 12),
                 c("patient", "arm", "week", "phq")]
wide <- reshape(three, idvar = c("patient", "arm"),
                timevar = "week", direction = "wide")
done <- wide[complete.cases(wide), ]
c(randomised = nrow(wide), complete = nrow(done))
```

    randomised   complete 
           302        232 

``` r
table(done$arm)
```

          calls counselling 
            110         122 

{{% /lectures/code %}}

## A test for each arm

The habit takes one arm at a time and compares each patient's score at week 12
with their own score at week 0. This is a **paired t-test**.

With phone calls the score fell by 2.1 points on
average (plausible values 1.4 to
2.8, a 95% confidence interval), with counselling
by 5.0
(4.4 to
5.6). If nothing had changed in an arm, a
fall this large would be very rare. The number that says how rare, the
**p-value**, is below 0.001 in both.

It is tempting to conclude from this that both treatments work, or that
counselling works better because of its p-value. Neither follows. Scores can
fall for many reasons, time being one, and no group of patients went without any
contact. Besides, neither test ever compares the two arms.

In its second form the habit says that the treatments differ when one arm is
"significant", with a p-value below 0.05, and the other is not. Here is a case
where we know the answer. We draw two small groups of 15, both from the patients
who got phone calls, test the fall in each, and repeat this 2,000 times.

{{% lectures/table %}}
<div class="table-scroll">

| "Significant" in | Share of tries |
|:-----------------|---------------:|
| Neither group    |            25% |
| Exactly one      |            49% |
| Both groups      |            26% |

</div>
<!--slot-->
Practice trial (simulated): two groups of 15 with the same phone calls, drawn 2,000 times.
{{% /lectures/table %}}

In 49% of the tries, one group is "significant"
and the other is not, although both had the same calls. Bland and Altman showed
the same with simulated trials, where it happened in up to half of them although
the treatments did not differ.[^2] The habit is common. A survey of 513
neuroscience articles found 157 that set out to compare two effects, and 79 of
them did it in this way.[^3] "So it fails," says the
psychologist. We have to compare the two changes themselves.

{{% lectures/code %}}

``` r
done$change <- done$phq.12 - done$phq.0
each_arm <- sapply(split(done$change, done$arm), function(x) {
  test <- t.test(x) # the same as a paired t-test
  c(mean = mean(x), low = test$conf.int[1],
    high = test$conf.int[2], p = test$p.value)
})
signif(t(each_arm), 3)
```

                 mean   low  high        p
    calls       -2.06 -2.78 -1.35 8.69e-08
    counselling -4.99 -5.62 -4.36 8.49e-31

``` r
calls <- done$change[done$arm == "calls"]
set.seed(1)
stars <- replicate(2000, {
  a <- t.test(sample(calls, 15, replace = TRUE))$p.value
  b <- t.test(sample(calls, 15, replace = TRUE))$p.value
  (a < 0.05) + (b < 0.05) # how many of the two are "significant"
})
table(stars) / 2000
```

    stars
         0      1      2 
    0.2515 0.4870 0.2615 

{{% /lectures/code %}}

## Look for parallel lines

Before any test, we look at every patient.

<figure id="fig-patients">
<img src="figures/fig-patients-1.svg" alt="Two panels, phone calls and counselling, each full of thin grey lines that cross in all directions between 0 and about 22 points. In both panels the thick mean line falls, more steeply in the counselling panel." loading="lazy">
<figcaption>Figure 1: Practice trial (simulated): each patient seen at all three visits (thin lines) and the average of each arm (thick lines).</figcaption>
</figure>

In both arms plenty of thin lines in
<a href="#fig-patients" class="quarto-xref">Figure 1</a> go up. Our question is about the two thick ones. So we lay them on
one picture and add a third, dotted line for the path of the counselled patients
if they had changed exactly as the called patients did.

<figure id="fig-parallel">
<img src="figures/fig-parallel-1.svg" alt="Two mean lines that start close together near 12 points. The phone calls line, with round points, falls to about 9.5. The counselling line, with triangles, falls to 7. A dotted line parallel to the calls line ends near 10, about three points above the counselling line." loading="lazy">
<figcaption>Figure 2: Practice trial (simulated): the average of each arm. The dotted line starts where counselling started and runs beside the phone calls.</figcaption>
</figure>

If counselling added nothing, its line would follow the dotted one, apart from
chance. It does not. At week 0 the counselled patients were
0.5 points higher than the called ones, by the luck of the draw.
At week 6 they were 1.5 points lower, and by week 12,
2.5 points lower.

A gap that changes means lines that are not parallel. This is called an
**interaction**, which means that the change over the weeks depends on the arm. Four
totals show how large it is over the whole twelve weeks.

{{% lectures/walkthrough id="1" %}}
How much more did the counselled patients improve?
<!--slot-->

1.  Add up the scores of the 110 patients with phone calls at
    week 0, and again at week 12. Divide the drop in the total by the number of
    patients.

    (1,267 − 1,040)
    / 110 = 2.06

2.  Do the same for the 122 counselled patients.

    (1,463 − 854)
    / 122 = 4.99

3.  Both arms fell. Take the fall with phone calls away from the fall with
    counselling.

    4.99 − 2.06 =
    2.93

{{% lectures/result %}}

The counselled patients improved by 2.9 points more than
the called patients.

{{% /lectures/result %}}
{{% lectures/formula %}}

The fall of an arm is its mean at week 0 minus its mean at week 12:

$$f = \bar{y}_0 - \bar{y}_{12}$$

The number we want is the difference between the two falls, counselling
\(C\) and phone calls <span class="lc-nowrap">\(P\):</span>

$$d = f_C - f_P$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
totals <- with(long, tapply(phq, list(arm, week), sum))
totals[, c("0", "12")]
```

                   0   12
    calls       1267 1040
    counselling 1463  854

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The fall with phone calls came without counselling, through time, a friendly
voice and whatever else.

{{% lectures/code %}}

``` r
library(ggplot2)
colours <- c(calls = "#8a4b00", counselling = "#0f7981")
long <- three[three$patient %in% done$patient, ]
ggplot(long, aes(week, phq)) +
  geom_line(aes(group = patient), colour = "grey55",
            alpha = 0.3) +
  stat_summary(aes(colour = arm), fun = mean, geom = "line",
               linewidth = 1.8, show.legend = FALSE) +
  scale_colour_manual(values = colours) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  facet_wrap(~arm, labeller = as_labeller(c(
    calls = "Phone calls", counselling = "Counselling"))) +
  theme(panel.spacing = unit(2, "lines")) +
  labs(x = "Week", y = "Depression score")
```

``` r
means <- aggregate(phq ~ arm + week, data = long, FUN = mean)
start_gap <- diff(means$phq[means$week == 0])
parallel <- data.frame(week = c(0, 6, 12),
  phq = means$phq[means$arm == "calls"] + start_gap)
ggplot(means, aes(week, phq)) +
  geom_line(aes(colour = arm, linetype = arm), linewidth = 1) +
  geom_point(aes(colour = arm, shape = arm), size = 3) +
  geom_line(data = parallel, linetype = "dotted") +
  annotate("text", x = 9, y = 10.8, label = "if parallel") +
  scale_colour_manual(values = colours,
    labels = c("Phone calls", "Counselling")) +
  scale_linetype_discrete(
    labels = c("Phone calls", "Counselling")) +
  scale_shape_discrete(
    labels = c("Phone calls", "Counselling")) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  labs(x = "Week", y = "Average depression score",
       colour = NULL, linetype = NULL, shape = NULL)
```

``` r
by_visit <- with(long, tapply(phq, list(arm, week), mean))
gap <- by_visit["counselling", ] - by_visit["calls", ]
round(gap, 2)
```

        0     6    12 
     0.47 -1.50 -2.45 

{{% lectures/then %}}
How much more did the counselled patients improve?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Could chance bend the lines that much?

The method that asks whether the bend is more than chance is the **mixed
factorial ANOVA**. "Mixed" because it mixes two kinds of grouping. The arm
differs *between* patients, since each is in one arm only. The week changes
*within* patients, since each is seen at every visit.

Think of two sorting trays. Into the first goes whatever makes one patient
higher than another all through the trial, since some people simply score high.
Into the second go each patient's ups and downs from visit to visit. Our
question is about change, so it is answered from the second tray, where there is
far less noise to see through.

If the two arms had truly changed alike, a departure from parallel lines as
large as ours would turn up in fewer than 1 trial in 1,000 (p \< 0.001). We
reject the idea that they changed alike.

With three visits, that says only that the arms changed differently *somewhere*
along the way. The psychologist had a sharper question and wrote it down before
looking at the data, which was whether the change from week 0 to week 12 differs
between the arms. A single comparison chosen in advance is a **planned
contrast**.

Its size is the 2.9 points worked out above, and the
test is a t-test on one change for each patient. An extra improvement from
2.0 to 3.9 points is
plausible (a 95% confidence interval).

{{% lectures/deeper %}}
The two tables behind the test, and other looks
<!--slot-->

The mixed *model* of [a later chapter](/lectures/psychological-statistics/mixed/) is a
different tool with a similar name.

R must be told what is a category. If the week stays a number, `aov` fits one
straight slope instead of three separate visits. If the patient stays a number,
it treats the identity number as a quantity, and the result is nonsense.

The formula `arm * week` asks for the arm, the week and their interaction.
`Error(patient / week)` says that the visits belong to patients.

{{% lectures/table %}}
<div class="table-scroll">

| Line        | Tray    |  df |     F |
|:------------|:--------|----:|------:|
| Arm         | between |   1 |   5.5 |
| Week        | within  |   2 | 157.9 |
| Arm by week | within  |   2 |  25.0 |

</div>
<!--slot-->
The three lines of the two tables, simulated trial.
{{% /lectures/table %}}

The two tables are called **strata**, the two trays of the story. The column
"df", degrees of freedom, counts the steps a line is free to take: 2 for week,
because there are two steps between three visits. F is the mean square of the
line, its sum of squares shared out over those steps, divided by the mean square
of the leftover scatter in the same tray. For arm by week that is
129.0 / 5.2.

The upper table holds the differences *between* patients, as if each had been
boiled down to one average score. Its arm line asks whether that average differs
between the arms. It is **not** our answer: the average includes week 0, before
anybody had been counselled. You get the same F by squaring a t-test on the
three-visit averages.

The lower table holds the changes *within* a patient. Its week line asks whether
the mean score changed over the visits, both arms together. It did, and that
says nothing about counselling. The line arm by week is the answer.

The leftover mean square is 5.2 in the lower table
against 42.2 in the upper one, because each patient's
own level has been taken out. Read the output from the bottom: with an
interaction, the lines above it are averages over things that differ, and should
not be sold as "the effect".

### The planned contrast is an old friend

With phone calls set as the first level of the arm, every difference reads as
counselling minus phone calls. The planned contrast is nothing more than a
two-sample t-test on the changes, the version with equal variances. An ANOVA of
weeks 0 and 12 alone would give an interaction F of exactly the square of its t,
37.3. For two arms and two visits,
the t-test is all you need.

### Each visit by itself

The other way to take an interaction apart is to compare the arms at each visit.
These comparisons are called **simple effects**.

{{% lectures/table %}}
<div class="table-scroll">

| Week |  Gap | 95% interval |     p, Holm |
|:-----|-----:|-------------:|------------:|
| 0    |  0.5 |  -0.6 to 1.5 |        0.38 |
| 6    | -1.5 | -2.6 to -0.4 |       0.016 |
| 12   | -2.5 | -3.5 to -1.4 | below 0.001 |

</div>
<!--slot-->
Counselling minus phone calls at each visit, simulated trial.
{{% /lectures/table %}}

Count the looks. Three here, and if we also compare every pair of visits inside
each arm, six more: nine tests for one trial. Each is another chance of a
[false alarm](/lectures/biostatistics/hypothesis/). Holm's method raises the
p-values to pay for the three looks. Weeks 6 and 12 survive it.

The test at week 0 deserves a remark. The arms were drawn by lot, so any gap
before the start is chance. Testing it asks a question whose answer we already
know. Report the two starting means, without a p-value.

{{% lectures/code %}}

``` r
long$patient <- factor(long$patient)
long$week <- factor(long$week)
str(long)
```

    'data.frame':   696 obs. of  4 variables:
     $ patient: Factor w/ 232 levels "1","2","4","5",..: 1 1 1 2 2 2 3 3 3 4 ...
     $ arm    : Factor w/ 2 levels "calls","counselling": 1 1 1 2 2 2 2 2 2 1 ...
     $ week   : Factor w/ 3 levels "0","6","12": 1 2 3 1 2 3 1 2 3 1 ...
     $ phq    : int  6 6 4 7 3 4 7 4 4 15 ...

``` r
fit <- aov(phq ~ arm * week + Error(patient / week),
           data = long)
summary(fit)
```

    Error: patient
               Df Sum Sq Mean Sq F value Pr(>F)  
    arm         1    234   233.9   5.543 0.0194 *
    Residuals 230   9706    42.2                 
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Error: patient:week
               Df Sum Sq Mean Sq F value   Pr(>F)    
    week        2 1631.8   815.9  157.90  < 2e-16 ***
    arm:week    2  258.1   129.0   24.97 5.05e-11 ***
    Residuals 460 2376.8     5.2                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
average <- rowMeans(done[c("phq.0", "phq.6", "phq.12")])
t.test(average ~ done$arm, var.equal = TRUE)$statistic^2
```

           t 
    5.542703 

``` r
visits <- c("phq.0", "phq.6", "phq.12")
looks <- sapply(visits, function(v) {
  test <- t.test(done[[v]][done$arm == "counselling"],
                 done[[v]][done$arm == "calls"])
  c(gap = -diff(test$estimate)[[1]], low = test$conf.int[1],
    high = test$conf.int[2], p = test$p.value)
})
signif(t(looks), 2)
```

             gap   low high       p
    phq.0   0.47 -0.58  1.5 3.8e-01
    phq.6  -1.50 -2.60 -0.4 7.8e-03
    phq.12 -2.50 -3.50 -1.4 1.3e-05

``` r
signif(p.adjust(looks["p", ], "holm"), 2)
```

      phq.0   phq.6  phq.12 
    3.8e-01 1.6e-02 3.8e-05 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The test takes some things for granted. One is that patients do not influence
each other, and that is shaky here because they share 16 therapists, whom this
analysis ignores. We return to it in
[Patients Belong to Therapists](/lectures/psychological-statistics/mixed/). Another is that
changes between any two visits vary about equally. They do not here, and a
standard correction leaves the answer as it was.

{{% lectures/deeper %}}
What the test takes for granted
<!--slot-->

The test assumes that patients do not influence each other, that the leftover
scatter is roughly normal, and that it is alike in the two arms. We check the
last two on the changes. The PHQ-9 also has a floor at zero, so we count who
stands on it.

The two spreads are alike, and there is no sign against normal changes. A few
patients, mostly counselled ones (10
against 3), ended at zero and could
not improve further. If anything, that trims the advantage of counselling a
little.

### Does the order matter?

`aov` gives each term only what the terms *before* it have not explained, and in
[the two-way ANOVA](/lectures/biostatistics/par-meandiff/) the order mattered.
Here every patient has all three visits, so arm and week do not overlap and the
order should not matter. We check.

The same numbers as before.

### The assumption with the odd name

With three or more visits there is one more assumption, **sphericity**: the
change between any two visits should vary equally from patient to patient. We
met it with
[repeated measures](/lectures/biostatistics/par-meandiff/#three-visits). In
base R, the tools for it want the wide table, one column for each visit.

The spreads of the changes are 3.3 points from
week 0 to 6, 2.6 from 6 to 12 and
3.6 from 0 to 12. They are not equal, and
Mauchly's test agrees: spreads this unequal would be very rare if sphericity
held.

The table under that test has a trap. `X = ~1` means "set each patient's overall
level aside and look at the differences between visits". The rows are then named
after the other factors. The row `(Intercept)` is the effect of **week**, and
the row `arm` is **arm by week**. Its F is the one we had from `aov`.

`Pr(>F)` assumes sphericity. `G-G Pr` is the Greenhouse-Geisser correction,
which shrinks both degrees of freedom by the factor "epsilon" printed above the
table, here 0.885 (`H-F Pr` is a milder version). It makes the p-value
larger. Here the conclusion stays.

### Everybody has every visit

The test above also had a complete set of scores for each patient. Does `aov`
sort it out if it gets all the rows, those of patients who left included?

It does not stop, and it does not remove the patients who left. It drops only
their empty rows and keeps their other scores. Now week and arm by week turn up
in *both* tables, and R warns that the `Error()` model is singular. There is no
single line left to report. The wide-table ANOVA used for sphericity simply
removes everybody with a gap.

{{% lectures/code %}}

``` r
tapply(done$change, done$arm, sd)
```

          calls counselling 
        3.77164     3.52909 

``` r
tapply(done$change, done$arm,
       function(x) shapiro.test(x)$p.value)
```

          calls counselling 
      0.2031520   0.3568732 

``` r
table(done$arm, at_zero_at_12 = done$phq.12 == 0)
```

                 at_zero_at_12
                  FALSE TRUE
      calls         107    3
      counselling   112   10

``` r
swapped <- aov(phq ~ week * arm + Error(patient / week),
               data = long)
summary(swapped)[["Error: patient:week"]]
```

               Df Sum Sq Mean Sq F value   Pr(>F)    
    week        2 1631.8   815.9  157.90  < 2e-16 ***
    week:arm    2  258.1   129.0   24.97 5.05e-11 ***
    Residuals 460 2376.8     5.2                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
several <- lm(cbind(phq.0, phq.6, phq.12) ~ arm, data = done)
left <- resid(several) # score minus the arm's mean that week
c("0 to 6" = sd(left[, 2] - left[, 1]),
  "6 to 12" = sd(left[, 3] - left[, 2]),
  "0 to 12" = sd(left[, 3] - left[, 1]))
```

      0 to 6  6 to 12  0 to 12 
    3.280987 2.620469 3.638149 

``` r
mauchly.test(several, X = ~1)
```

        Mauchly's test of sphericity
        Contrasts orthogonal to
        ~1


    data:  SSD matrix from lm(formula = cbind(phq.0, phq.6, phq.12) ~ arm, data = done)
    W = 0.87014, p-value = 1.21e-07

``` r
spher <- anova(several, X = ~1, test = "Spherical")
spher
```

    Analysis of Variance Table


    Contrasts orthogonal to
    ~1

    Greenhouse-Geisser epsilon: 0.8851
    Huynh-Feldt epsilon:        0.8914

                 Df       F num Df den Df     Pr(>F)     G-G Pr     H-F Pr
    (Intercept)   1 157.902      2    460 0.0000e+00 0.0000e+00 0.0000e+00
    arm           1  24.974      2    460 5.0516e-11 5.0285e-10 4.4275e-10
    Residuals   230                                                       

``` r
printed <- grep("Greenhouse", attr(spher, "heading"),
                value = TRUE)
eps <- as.numeric(sub(".*: ", "", printed))
eps * c(spher[["num Df"]][2], spher[["den Df"]][2])
```

    [1]   1.7702 407.1460

``` r
all_rows <- three
all_rows$patient <- factor(all_rows$patient)
all_rows$week <- factor(all_rows$week)
everyone <- aov(phq ~ arm * week + Error(patient / week),
                data = all_rows)
summary(everyone)
```

    Error: patient
               Df Sum Sq Mean Sq F value   Pr(>F)    
    arm         1    280  280.04   7.807 0.005543 ** 
    week        2    582  290.81   8.108 0.000373 ***
    arm:week    2     47   23.41   0.653 0.521466    
    Residuals 296  10617   35.87                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Error: patient:week
               Df Sum Sq Mean Sq F value   Pr(>F)    
    week        2 1703.8   851.9  160.20  < 2e-16 ***
    arm:week    2  301.8   150.9   28.38 2.16e-12 ***
    Residuals 493 2621.6     5.3                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
contrast <- lm(change ~ arm, data = done)
round(cbind(estimate = coef(contrast), confint(contrast)), 2)
```

                   estimate 2.5 % 97.5 %
    (Intercept)       -2.06 -2.75  -1.38
    armcounselling    -2.93 -3.87  -1.98

{{% lectures/then %}}
The two tables behind the test, and other looks
{{% /lectures/then %}}
{{% lectures/then %}}
What the test takes for granted
{{% /lectures/then %}}
{{% /lectures/code %}}

## Give everybody the same starting line

By chance, the counselled patients started 0.5 points higher.
Week 0 matters, because patients who start high tend to end high. So there is a fairer
comparison. Put side by side a counselled and a called patient who *started with
the same score*, and ask where each ended. Doing this for all patients at once
is the **analysis of covariance**, ANCOVA. For each arm it draws a straight line
through the scores at week 12 against the scores at week 0, with the two lines
held parallel.

<figure id="fig-ancova">
<img src="figures/fig-ancova-1.svg" alt="Scatter plot of score at week 12 against score at week 0. Two parallel rising lines run through the cloud, the counselling line, dashed, lower than the phone calls line, solid, by a little under three points everywhere." loading="lazy">
<figcaption>Figure 3: Practice trial (simulated): where each patient started and ended. At any starting score the counselling line is the lower one. Dots are moved slightly, to be seen.</figcaption>
</figure>

Each dot in <a href="#fig-ancova" class="quarto-xref">Figure 3</a> is a patient. Both lines rise, and two patients in the
same arm who started one point apart are expected to end
0.63 points apart. The answer to our question is
the vertical distance between the lines.

{{% lectures/keynumber %}}
2.75
<!--slot-->

points lower is where counselled patients end at week 12, compared with called
patients who started at the same score, on average. Plausible values run from
1.89 to
3.61 (a 95% confidence interval).

{{% /lectures/keynumber %}}

There are three common ways to deal with week 0, and they give three answers.

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Three horizontal intervals, all well left of zero. The estimate from week 12 only is closest to zero with the widest interval, the change score is furthest from zero, and ANCOVA lies between them with the narrowest interval." loading="lazy">
<figcaption>Figure 4: Practice trial (simulated): counselling minus phone calls at week 12, three ways. Below zero favours counselling. Bars are 95% confidence intervals.</figcaption>
</figure>

All three in <a href="#fig-three" class="quarto-xref">Figure 4</a> put counselling ahead. They differ in how much of the
lucky gap at week 0 they count.

Week 12 alone takes none of it, and finds 2.45 points. The change
score takes all of it, and finds
2.93. ANCOVA takes only as much
as a starting score really carries over to week 12, and finds
2.75.

In a randomised trial the gap at the start is luck, so all three aim at the same
truth. ANCOVA gets there with the narrowest interval. Ours is also the very case
that Vickers and Altman describe. The counselled patients started worse by
chance, so week 12 alone understates the benefit, the change score overstates
it, and ANCOVA is not misled.[^4] Choose it before you see the results. We
had written down the change, so a report gives that as the planned answer. We
lead with ANCOVA and say that we planned otherwise.

Without the lot, this harmony ends. The change score and ANCOVA can then
disagree badly, and neither is right in every case. Ask how people got into
their groups.

{{% lectures/deeper %}}
ANCOVA's fine print, and groups that nobody drew by lot
<!--slot-->

ANCOVA assumes a straight-line relation, the same slope in both arms, and
leftover scatter that is normal and alike.

The slopes differ by 0.07, interval
-0.14 to 0.28. That is
no sign of a difference, not proof that there is none. If the slopes did differ,
the gap would depend on where a patient started, and one number would not
describe it. Nothing speaks against the other assumptions.

Of the three answers, ANCOVA's is the most precise: its interval is
1.73 points wide, against
1.89 for the change score and
2.17 for week 12 alone.

### When the arms are not drawn by lot

Without randomisation, the two methods can give opposite stories, a puzzle often
called Lord's paradox. Two invented examples, separate from our trial, show it.
In both, **nothing works**: every person has a lasting level, and each score is
that level plus noise.

In the first, the groups already differed, like the patients of two clinics.

The change score says, rightly, that nothing happened. ANCOVA reports a
difference of 1.4 points. In the second, all come from
one population, and whoever scores above 12 gets counselling.

{{% lectures/table %}}
<div class="table-scroll">

| How the groups arose          | Change score | ANCOVA |
|:------------------------------|-------------:|-------:|
| They already differed         |         0.01 |   1.36 |
| Chosen for a high first score |        -1.69 |  -0.13 |

</div>
<!--slot-->
Invented data in which nothing works.
{{% /lectures/table %}}

Now it is the other way round. ANCOVA is about right, and the change score
reports an improvement of 1.7 points that did not
happen. People picked for a high score tend to score lower next time, which is
[regression to the mean](/lectures/statistics/error/).

Neither method wins everywhere. Lüdtke and Robitzsch sum it up: ANCOVA assumes
that everything which confounds the comparison has been measured, while the
change score can remove unmeasured confounders only under strong assumptions,
among them that the first score did not steer who got treated.[^5]
Randomisation spares us the argument.

{{% lectures/code %}}

``` r
slopes <- lm(phq.12 ~ phq.0 * arm, data = done)
round(c(difference = coef(slopes)[[4]],
        confint(slopes)[4, ]), 2)
```

    difference      2.5 %     97.5 % 
          0.07      -0.14       0.28 

``` r
shapiro.test(resid(ancova))$p.value
```

    [1] 0.4382023

``` r
tapply(resid(ancova), done$arm, sd)
```

          calls counselling 
       3.422092    3.218217 

``` r
both_ways <- function(before, after, group) {
  c(change = coef(lm(after - before ~ group))[[2]],
    ancova = coef(lm(after ~ before + group))[[3]])
}
set.seed(1)
group <- rep(0:1, each = 1000)
level <- rnorm(2000, mean = 10 + 4 * group, sd = 3)
before <- level + rnorm(2000, sd = 2)
after <- level + rnorm(2000, sd = 2)
clinics <- both_ways(before, after, group)
round(clinics, 2)
```

    change ancova 
      0.01   1.36 

``` r
level <- rnorm(2000, mean = 12, sd = 3)
before <- level + rnorm(2000, sd = 2)
after <- level + rnorm(2000, sd = 2)
chosen <- both_ways(before, after, as.numeric(before > 12))
round(chosen, 2)
```

    change ancova 
     -1.69  -0.13 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ancova <- lm(phq.12 ~ phq.0 + arm, data = done)
set.seed(1) # move the dots the same way every time
ggplot(done, aes(phq.0, phq.12, colour = arm)) +
  geom_jitter(aes(shape = arm), width = 0.25, height = 0.25,
              alpha = 0.6) +
  geom_line(aes(y = fitted(ancova), linetype = arm),
            linewidth = 1) +
  scale_colour_manual(values = colours,
    labels = c("Phone calls", "Counselling")) +
  scale_shape_discrete(
    labels = c("Phone calls", "Counselling")) +
  scale_linetype_discrete(
    labels = c("Phone calls", "Counselling")) +
  labs(x = "Score at week 0", y = "Score at week 12",
       colour = NULL, shape = NULL, linetype = NULL)
```

``` r
round(cbind(estimate = coef(ancova), confint(ancova)), 2)
```

                   estimate 2.5 % 97.5 %
    (Intercept)        2.21  0.84   3.58
    phq.0              0.63  0.52   0.73
    armcounselling    -2.75 -3.61  -1.89

``` r
models <- list("week 12 only" = lm(phq.12 ~ arm, data = done),
               "change from week 0" = contrast,
               "ANCOVA" = ancova)
ways <- do.call(rbind, lapply(models, function(m) {
  ci <- confint(m)["armcounselling", ]
  data.frame(estimate = coef(m)[["armcounselling"]],
             low = ci[[1]], high = ci[[2]])
}))
round(ways, 2)
```

                       estimate   low  high
    week 12 only          -2.45 -3.54 -1.37
    change from week 0    -2.93 -3.87 -1.98
    ANCOVA                -2.75 -3.61 -1.89

``` r
ways$method <- factor(rownames(ways), rev(names(models)))
ggplot(ways, aes(estimate, method, xmin = low, xmax = high)) +
  geom_pointrange() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  annotate("text", x = -0.1, y = 3.4, label = "no gap",
           hjust = 1) +
  scale_y_discrete(labels = c(
    "week 12 only" = "Week 12\nonly",
    "change from week 0" = "Change\nscore",
    "ANCOVA" = "ANCOVA"),
    expand = expansion(add = c(0.5, 0.8))) +
  labs(x = "Counselling minus calls (points)", y = NULL)
```

``` r
start_gap <- gap[["0"]] # counselling minus calls at week 0
raw <- ways["week 12 only", "estimate"]
share <- c(raw = 0, change = 1, ancova = coef(ancova)[["phq.0"]])
round(raw - share * start_gap, 2)
```

       raw change ancova 
     -2.45  -2.93  -2.75 

{{% lectures/then %}}
ANCOVA's fine print, and groups that nobody drew by lot
{{% /lectures/then %}}
{{% /lectures/code %}}

## Those who left

So far we have left 70 patients out, a similar number from each
arm. They lived farther from the clinic, on average
43 minutes against
34, and they had scored higher before the
trial, 12.9 points against
11.8. Those who were still there at week
6 show something more.

{{% lectures/table %}}
<div class="table-scroll">

| Score at week 6 | Stayed | Left later |
|:----------------|-------:|-----------:|
| Phone calls     |    9.9 |       12.8 |
| Counselling     |    8.4 |        8.7 |

</div>
<!--slot-->
Practice trial (simulated). With phone calls, those who later left were already doing worse.
{{% /lectures/table %}}

So those who stayed are not a fair sample of those drawn by lot, and our
results above describe them alone. Giving the ANOVA every row does
not mend this, as the box on what the test takes for granted shows. A
[mixed model](/lectures/psychological-statistics/mixed/) uses every score that exists,
under a stated assumption about why patients left.

{{% lectures/code %}}

``` r
wide$left <- is.na(wide$phq.12)
table(wide$arm, left = wide$left)
```

                 left
                  FALSE TRUE
      calls         110   34
      counselling   122   36

``` r
start <- therapy[therapy$week == 0, ]
start$left <- wide$left[match(start$patient, wide$patient)]
aggregate(cbind(travel, phq_screen, phq) ~ left, data = start,
          FUN = mean)
```

       left   travel phq_screen      phq
    1 FALSE 34.26724   11.79741 11.76724
    2  TRUE 42.54286   13.44286 12.85714

``` r
week_6 <- aggregate(phq.6 ~ left + arm, data = wide, FUN = mean)
week_6
```

       left         arm     phq.6
    1 FALSE       calls  9.854545
    2  TRUE       calls 12.750000
    3 FALSE counselling  8.352459
    4  TRUE counselling  8.705882

{{% /lectures/code %}}

## A share of the variation

A paper will also ask for **eta squared**, a share of the variation. There are
several, and for this one effect ours run from 2% to
15%, so say which you mean.

{{% lectures/deeper %}}
For a paper: eta squared, and the sentence
<!--slot-->

The most useful size is in points: 2.9 points more
improvement. Papers usually add eta squared. There are two that you should know.

**Partial** eta squared is the interaction's share of the interaction plus the
leftover *changes*. The differences between patients are not in the bottom of
the fraction. **Generalised** eta squared puts them back.[^6] It leaves out
only what the design itself made, here the arm and the week on their own. So the
first is 10% and the second 2%, for
the same effect in the same patients.

Had our 696 scores come from 696 different people, partial
eta squared would equal the generalised value. It also moves when we change only
the analysis of the one effect.

{{% lectures/table %}}
<div class="table-scroll">

| Analysis                 | Eta squared |
|:-------------------------|------------:|
| Mixed ANOVA, generalised |       0.021 |
| Week 12 only, partial    |       0.079 |
| Mixed ANOVA, partial     |       0.098 |
| Change score, partial    |       0.140 |
| ANCOVA, partial          |       0.147 |

</div>
<!--slot-->
Practice trial (simulated): one effect, five values.
{{% /lectures/table %}}

So do not compare a partial eta squared from a within-patient design with one
from separate groups,[^7] and say which of the two you report.

The sentence for a paper:

> Of 302 randomised patients, 232 had PHQ-9 scores at
> weeks 0, 6 and 12 and were analysed (simulated data). The change over the
> visits differed between the arms, arm by week interaction
> *F*(1.77, 407.1)
> = 24.97, *p* \< .001 (Greenhouse-Geisser corrected),
> partial η² = .10, generalised η² =
> .02. At week 12, adjusted for the score
> at week 0, the counselling arm scored
> 2.75 points lower than the
> calls arm (95% CI 1.89
> to 3.61).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
between <- summary(fit)[["Error: patient"]][[1]][["Sum Sq"]]
within <- summary(fit)[["Error: patient:week"]][[1]][["Sum Sq"]]
interaction <- within[2]
patients <- between[2] # left over between patients
error <- within[3]     # left over within patients
partial <- interaction / (interaction + error)
general <- interaction / (interaction + patients + error)
c(partial = partial, generalised = general)
```

        partial generalised 
     0.09794650  0.02091183 

``` r
partial_of <- function(m) {
  t <- summary(m)$coefficients["armcounselling", "t value"]
  t^2 / (t^2 + df.residual(m))
}
round(sapply(models, partial_of), 3)
```

          week 12 only change from week 0             ANCOVA 
                 0.079              0.140              0.147 

{{% /lectures/code %}}

## On average, yes

"Did they improve more?" asks the psychologist again. "On average, yes," you
answer. In the practice trial, among the patients who stayed, counselled
patients ended lower than called patients who had started at the same score.
The average difference was
2.75 points on the scale of 27 (95%
interval 1.89 to
3.61).

{{% lectures/takeaway %}}

In the practice trial the counselled patients who stayed ended
2.75 points lower on average, and
7 of the
122 still ended higher than they started.

{{% /lectures/takeaway %}}

The doctor wants to add that the interaction is significant, so counselling
works and the calls do not. The interaction says only that the arms did not
change alike. It does not say that one arm stood still, at which visit they
parted or by how much. The lot decided who was counselled and nothing else,
which is why the difference can be put down to counselling, provided the
patients who left have not spoiled the comparison. And since a program wrote
every answer, what we have learnt is how to analyse such a trial.

[^1]: `therapy.csv`, simulated for this course by the script `therapy.R`;
    [download the file](/lectures/data/therapy.csv). Only the patient number,
    age, sex and disease come from Janosi, A., Steinbrunn, W., Pfisterer, M., &
    Detrano, R. (1989). *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning
    Repository. <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^2]: Bland, J. M., & Altman, D. G. (2011). Comparisons against baseline
    within randomised groups are often used and can be highly misleading.
    *Trials*, 12, 264. <https://doi.org/10.1186/1745-6215-12-264>.

[^3]: Nieuwenhuis, S., Forstmann, B. U., & Wagenmakers, E.-J. (2011).
    Erroneous analyses of interactions in neuroscience: a problem of
    significance. *Nature Neuroscience*, 14(9), 1105--1107.
    <https://doi.org/10.1038/nn.2886>.

[^4]: Vickers, A. J., & Altman, D. G. (2001). Analysing controlled trials
    with baseline and follow up measurements. *BMJ*, 323(7321), 1123--1124.
    <https://doi.org/10.1136/bmj.323.7321.1123>.

[^5]: Lüdtke, O., & Robitzsch, A. (2025). ANCOVA versus change score for the
    analysis of two-wave data. *The Journal of Experimental Education*, 93(2),
    363--395. <https://doi.org/10.1080/00220973.2023.2246187>.

[^6]: Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
    statistics: Measures of effect size for some common research designs.
    *Psychological Methods*, 8(4), 434--447.
    <https://doi.org/10.1037/1082-989X.8.4.434>.

[^7]: Lakens, D. (2013). Calculating and reporting effect sizes to
    facilitate cumulative science: a practical primer for t-tests and ANOVAs.
    *Frontiers in Psychology*, 4, 863. <https://doi.org/10.3389/fpsyg.2013.00863>.
