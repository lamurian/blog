---
title: Patients Belong to Therapists
description: >-
  Thirteen scores of one patient are not thirteen patients, and some patients
  share a therapist. A model that gives everybody their own line takes this into
  account, keeps those who left, and then meets a real trial.
date: 2023-09-09T00:00:00.000Z
weight: 110
tags:
  - psychology
  - r
  - mixed-models
  - missing-data
math: true
aliases:
  - /lectures/stats-in-psych/mixed/
  - /lectures/stats-in-psych/mixed/slide/
params:
  kind: lecture
---


The director of the heart clinic pays the therapists, and has been told that
counselled patients ended with lower depression scores than those who got phone
calls. The pencil is out. "Was it the therapy," the director asks you, "or was it
the therapist?" You look after the clinic's numbers, and the question deserves a
test.

The scores come from the
[practice trial](/lectures/psychological-statistics/constructs/#is-three-points-a-lot),
made up by a program with counselling against friendly phone calls, weekly for
twelve weeks, and 16 therapists who each did both.[^1] The score is the
PHQ-9, nine questions about the last two weeks that add up to a number from 0 to
27. Higher means more symptoms of depression, and it screens without
diagnosing.

[Two Groups, Many Visits](/lectures/psychological-statistics/anova/) compared
the two groups at three visits, dropped everybody who missed one and ignored the
therapists. This question needs the therapists back, and the patients who left.
All you need is that a [straight line](/lectures/biostatistics/cor/) can sum up
how one number changes with another.

## Thirteen scores of one patient

The file has a score for each patient for every week from 0, before anything
began, to 12, or until the patient left, which makes 3,487
scores. A trial calls its two groups **arms**. It is tempting to draw, for each
arm, one straight line through all its scores.

That line treats one person asked thirteen times as thirteen people. We can catch
the shortcut at week 0, where every patient has one score and a plain comparison
of two groups is honest. There the **standard error**, roughly how much the gap
between the arms would wander with another set of patients, is
0.45 points. The line through every row claims
0.26, as if it had seen
far more patients than exist.

{{% lectures/code %}}

``` r
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
therapy$arm <- factor(therapy$arm,
                      levels = c("calls", "counselling"))
scored <- subset(therapy, !is.na(phq))
start <- subset(therapy, week == 0)
c(rows = nrow(therapy), scores = nrow(scored),
  patients = nrow(start),
  therapists = length(unique(start$therapist)))
```

          rows     scores   patients therapists 
          3926       3487        302         16 

``` r
range(table(start$therapist, start$arm))
```

    [1]  9 10

``` r
naive <- lm(phq ~ week * arm, data = therapy)
round(summary(naive)$coefficients, 3)
```

                        Estimate Std. Error t value Pr(>|t|)
    (Intercept)           11.830      0.187  63.350    0.000
    week                  -0.231      0.028  -8.398    0.000
    armcounselling         0.011      0.257   0.043    0.966
    week:armcounselling   -0.228      0.038  -6.028    0.000

``` r
at_start <- t.test(phq ~ arm, data = start, var.equal = TRUE)
c(t_test = at_start$stderr,
  naive = summary(naive)$coefficients["armcounselling", 2])
```

       t_test     naive 
    0.4487599 0.2574611 

{{% /lectures/code %}}

## Give everybody their own line

So we look at patients one at a time, here twelve drawn at random.

<figure id="fig-patients">
<img src="figures/fig-patients-1.svg" alt="Twelve small panels of weekly scores with a fitted line. The lines start at very different heights, from about 6 to about 20 points, and slope differently: most fall, some steeply, a few are flat or rise. Points scatter a couple of points around each line." loading="lazy">
<figcaption>Figure 1: Practice trial (simulated). Weekly PHQ-9 scores of twelve patients drawn at random, each with a straight line through that patient’s own scores.</figcaption>
</figure>

The lines in <a href="#fig-patients" class="quarto-xref">Figure 1</a> start at very different heights and tilt in different
ways. So we describe one average line for each arm. Each patient's line is that
average, moved up or down and tilted a little more or less steeply. A therapist
can move the lines of all their patients up or down too.

The personal shift in height is called a **random intercept**, the personal tilt
a **random slope**. "Random" here means that we treat these patients and therapists as drawn from a
larger crowd, and estimate how much the crowd differs.

A model with average lines and random shifts is a **mixed model**. It uses every
score there is, so a patient who left in week 4 still counts with the weeks they
gave.

{{% lectures/keynumber %}}
72%
<!--slot-->

of the variation in scores at the start comes from lasting differences between
patients. Therapists account for 5%, and the
rest is wobble from week to week.

{{% /lectures/keynumber %}}
{{% lectures/deeper %}}
The model in symbols, and beside simpler methods
<!--slot-->

For patient \(p\) with therapist \(t\) in week <span class="lc-nowrap">\(w\),</span> in the calls arm:

$$\begin{aligned}
\text{score} = {} & (b_0 + u_p + v_t) \\
& + (b_1 + s_p)\,w + \text{noise}
\end{aligned}$$

Here \(b_0\) and \(b_1\) are the average start and the average weekly change,
the fixed effects. The patient's own shift in level, <span class="lc-nowrap">\(u_p\),</span> is the random
intercept, and the own shift in slope, <span class="lc-nowrap">\(s_p\),</span> the random slope. The therapist
adds <span class="lc-nowrap">\(v_t\).</span> Counselling adds its own terms to \(b_0\) and <span class="lc-nowrap">\(b_1\).</span>

The function `lmer()` from `lme4` fits the model, and `lmerTest` adds
p-values.[^2] In its formula, `(1 + week | patient)` asks for an own level and
slope for each patient, `(1 | therapist)` for an own level for each therapist.
Rows with an empty score are dropped, not whole patients. `REML` is the usual way
of estimating these models.

The random effects are spreads, and the column `Std.Dev.` is the one to read, in
points. A **standard deviation** is a
[typical distance from the average](/lectures/biostatistics/intro/).

{{% lectures/table %}}
<div class="table-scroll">

| What differs (simulated trial)    | Standard deviation, points |
|:----------------------------------|---------------------------:|
| Patients, where they start        |                        3.5 |
| Patients, change in a week        |                       0.21 |
| Therapists, their patients' level |                        0.9 |
| Wobble from week to week          |                        1.9 |

</div>
<!--slot-->
Practice trial (simulated). Patients differ far more from one another than therapists do.
{{% /lectures/table %}}

Patients differ in pace by 0.21 points a week, which over
12 weeks is 2.5 points. `Corr` is -0.15: a slight
tendency for those who start higher to fall faster.

The **fixed effects** are the average lines. `(Intercept)`: the calls arm starts at
11.8. `week`: it falls 0.20 points a week.
`armcounselling`: the gap at week 0, 0.04 points, is what the lot
left by chance. `week:armcounselling` answers the question: counselled patients
fall 0.24 points a week more.

The column `df` holds degrees of freedom by Satterthwaite's approximation, a few
hundred at most and nowhere near 3,487. The model knows how many
people it has. The other common method, Kenward-Roger, needs the package
`pbkrtest`, which is not installed here.

The share of the variation that belongs to patients or to therapists is each
variance divided by the sum of the variances at week 0. It is called the
[**intraclass correlation**](/lectures/statistics/dependence/), ICC, a cousin of the one in
[Ask Again Tomorrow](/lectures/psychological-statistics/reliability/).

ANCOVA compares week 12 between patients who started at the same score. It uses
two scores of each patient who has both. The mixed model uses every score of all
302, assumes straight lines, and treats the start differently.

The quick line through every row can now be put beside the model too. In between
the two lies a model in which patients differ in level only.

{{% lectures/table %}}
<div class="table-scroll">

| Standard error      | Every row new | Own level | Own level and slope |
|:--------------------|--------------:|----------:|--------------------:|
| Gap at week 0       |         0.257 |     0.422 |               0.419 |
| Extra change a week |         0.038 |     0.020 |               0.032 |

</div>
<!--slot-->
Practice trial (simulated), how sure each model claims to be, in points.
{{% /lectures/table %}}

For the gap at week 0, a comparison between patients, the quick error is far too
small. For the extra weekly change it is *larger* than the mixed model's, because
the plain regression does not use the fact that each patient is compared with
themselves. Allowing levels only goes too far the other way: it takes every
patient to change at the same pace, and is too sure by a wide margin.

The estimates differ too. The plain regression has the calls arm falling
0.23 points a week instead of
0.20. It averages whoever is still there, and those
who left had been scoring higher.

{{% lectures/code %}}

``` r
intercepts <- lmer(phq ~ week * arm + (1 | patient) +
                     (1 | therapist), data = therapy)
se <- function(m) summary(m)$coefficients[, "Std. Error"]
round(cbind(naive = se(naive), intercepts = se(intercepts),
            slopes = se(fit)), 3)
```

                        naive intercepts slopes
    (Intercept)         0.187      0.389  0.384
    week                0.028      0.014  0.023
    armcounselling      0.257      0.422  0.419
    week:armcounselling 0.038      0.020  0.032

``` r
round(cbind(naive = coef(naive), slopes = fixef(fit)), 3)
```

                         naive slopes
    (Intercept)         11.830 11.813
    week                -0.231 -0.195
    armcounselling       0.011  0.036
    week:armcounselling -0.228 -0.242

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
colours <- c(calls = "#8a4b00", counselling = "#0f7981")
says <- c(calls = "Phone calls", counselling = "Counselling")
set.seed(7)
some <- sample(start$patient, 12)
twelve <- subset(scored, patient %in% some)
ggplot(twelve, aes(week, phq, colour = arm, shape = arm)) +
  geom_point() +
  geom_smooth(aes(linetype = arm), method = "lm",
              formula = y ~ x, se = FALSE, linewidth = 0.7) +
  facet_wrap(~patient, ncol = 3, labeller = as_labeller(
    function(n) paste("Patient", n))) +
  scale_colour_manual(values = colours, labels = says) +
  scale_shape_discrete(labels = says) +
  scale_linetype_discrete(labels = says) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  scale_y_continuous(breaks = c(5, 15)) +
  labs(x = "Week", y = "PHQ-9 score", colour = NULL,
       shape = NULL, linetype = NULL)
```

``` r
library(lme4)
library(lmerTest)
fit <- lmer(phq ~ week * arm + (1 + week | patient) +
              (1 | therapist), data = therapy)
summary(fit, correlation = FALSE)
```

    Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    lmerModLmerTest]
    Formula: phq ~ week * arm + (1 + week | patient) + (1 | therapist)
       Data: therapy

    REML criterion at convergence: 15864.6

    Scaled residuals: 
        Min      1Q  Median      3Q     Max 
    -3.8778 -0.6140  0.0005  0.6355  4.1003 

    Random effects:
     Groups    Name        Variance Std.Dev. Corr 
     patient   (Intercept) 12.10777 3.4796        
               week         0.04492 0.2119   -0.15
     therapist (Intercept)  0.88762 0.9421        
     Residual               3.70806 1.9256        
    Number of obs: 3487, groups:  patient, 302; therapist, 16

    Fixed effects:
                         Estimate Std. Error        df t value Pr(>|t|)    
    (Intercept)          11.81280    0.38381  34.38522  30.778  < 2e-16 ***
    week                 -0.19524    0.02307 260.86963  -8.463 1.90e-15 ***
    armcounselling        0.03590    0.41881 286.25791   0.086    0.932    
    week:armcounselling  -0.24189    0.03176 259.98396  -7.616 4.87e-13 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
at_0 <- subset(as.data.frame(VarCorr(fit)), is.na(var2) &
                 (is.na(var1) | var1 == "(Intercept)"))
share <- setNames(at_0$vcov / sum(at_0$vcov), at_0$grp)
round(share, 2)
```

      patient therapist  Residual 
         0.72      0.05      0.22 

{{% lectures/then %}}
The model in symbols, and beside simpler methods
{{% /lectures/then %}}
{{% /lectures/code %}}

## Twelve weeks of a small weekly number

On average, the scores of counselled patients fall 0.24 points a
week faster than those of called patients. A quarter of a point
will not move the director, so we turn it into the gap after twelve weeks.

{{% lectures/walkthrough id="1" %}}
How far apart are the two arms at week 12?
<!--slot-->

1.  Add up the extra fall of the counselled patients over 12 weeks.

    12 × 0.2419 = 2.903

2.  The counselled arm started a little higher, by the luck of the draw. Take that
    head start off.

    2.903 − 0.036 =
    2.867

{{% lectures/result %}}

At week 12, counselled patients score about 2.9 points lower
than called patients, by the mixed model with straight lines.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(g_0\) for the gap between the arms at week 0 and \(g_w\) for the extra
change a week, both counted as counselling minus calls:

$$g_{12} = g_0 + 12\,g_w$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
week_12 <- c(0, 0, 1, 12) # 1 x gap at week 0, 12 x extra
gap12 <- contest1D(fit, week_12, confint = TRUE)
round(gap12[c("Estimate", "lower", "upper")], 2)
```

      Estimate lower upper
    1    -2.87 -3.83  -1.9

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Plausible values run from 1.9 to 3.8 points
(a 95% confidence interval).
[Two Groups, Many Visits](/lectures/psychological-statistics/anova/) used ANCOVA,
which compares patients who started at the same score, and from the
232 who had a score at week 12 it found
2.75 points. The two calculations differ and agree
well.

{{% lectures/code %}}

``` r
wide <- reshape(subset(therapy, week %in% c(0, 12),
                       c(patient, arm, week, phq)),
                idvar = c("patient", "arm"), timevar = "week",
                direction = "wide")
ancova <- lm(phq.12 ~ phq.0 + arm, data = wide)
round(c(gap = coef(ancova)[[3]], confint(ancova)[3, ]), 2)
```

       gap  2.5 % 97.5 % 
     -2.75  -3.61  -1.89 

{{% /lectures/code %}}

## Two reviews do not make a ranking

A new restaurant has two reviews, both terrible. You would hardly call it the
worst in town. You suspect bad luck and guess something between its reviews and
the usual restaurant, whereas with 200 reviews you would believe them.

The model does the same with patients. <a href="#fig-shrink" class="quarto-xref">Figure 2</a> shows three who left early,
picked for the steepest lines of their own, and three drawn from those with all
13 scores.

<figure id="fig-shrink">
<img src="figures/fig-shrink-1.svg" alt="Six panels, each with three lines. In the top row each patient has only a few points, and the dashed line from those points alone shoots steeply up or down, leaving the range of the scale, while the solid line stays much closer to the dotted average. In the bottom row, with thirteen points each, dashed and solid lines almost coincide." loading="lazy">
<figcaption>Figure 2: Practice trial (simulated). With few scores, the model trusts the average more. Top row, patients who left early, picked for their steep lines. Bottom row, drawn from those with all 13 scores.</figcaption>
</figure>

With only 2 scores, a patient's own line shoots off, and
the model pulls it back towards the average of their arm. This is **partial
pooling**, and the pull is called **shrinkage**. With thirteen scores the
patient's own data win.

Fitted alone, patients' weekly changes run from a fall of
2.0 points to a rise of 3.0; in
the model, only from a fall of 0.8 to a rise of
0.3. Kept up for 12 weeks, the steepest line of all would cover
36 points, on a scale that ends at 27. The
model does not believe that, and neither should you.

{{% lectures/code %}}

``` r
own <- t(sapply(split(scored, scored$patient),
                function(d) coef(lm(phq ~ week, data = d))))
n_scores <- table(scored$patient)
few <- names(n_scores)[n_scores <= 4]
steep <- few[order(-abs(own[few, "week"]))][1:3]
set.seed(3)
chosen <- c(steep, sample(names(n_scores)[n_scores == 13], 3))
six <- do.call(rbind, lapply(chosen, function(p) {
  person <- start[start$patient == p,
                  c("patient", "arm", "therapist")]
  d <- merge(person, data.frame(week = 0:12))
  d$alone <- own[p, 1] + own[p, 2] * d$week
  d$model <- predict(fit, newdata = d)
  d$average <- predict(fit, newdata = d, re.form = NA)
  d
}))
six$panel <- factor(six$patient, levels = chosen,
  labels = paste0("Patient ", chosen, "\n", n_scores[chosen],
                  " scores"))
seen <- subset(scored, patient %in% chosen)
seen$panel <- six$panel[match(seen$patient, six$patient)]
kind <- c("Own scores only", "Mixed model", "Arm average")
ggplot(six, aes(week)) +
  geom_point(aes(y = phq), data = seen) +
  geom_line(aes(y = alone, linetype = kind[1], colour = kind[1])) +
  geom_line(aes(y = model, linetype = kind[2], colour = kind[2]),
            linewidth = 0.8) +
  geom_line(aes(y = average, linetype = kind[3],
                colour = kind[3])) +
  scale_linetype_manual(breaks = kind,
    values = setNames(c("dashed", "solid", "dotted"), kind)) +
  scale_colour_manual(breaks = kind,
    values = setNames(c("#8a4b00", "#0f7981", "#333333"), kind)) +
  coord_cartesian(ylim = c(0, 27)) +
  facet_wrap(~panel) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  labs(x = "Week", y = "PHQ-9 score", linetype = NULL,
       colour = NULL)
```

``` r
b <- coef(fit)$patient # average plus the patient's own shift
counselled <- start$arm[match(rownames(b), start$patient)] ==
  "counselling"
model <- b$week + b$`week:armcounselling` * counselled
slopes <- rbind(alone = range(own[, "week"]),
                mixed_model = range(model))
colnames(slopes) <- c("lowest", "highest")
round(slopes, 1)
```

                lowest highest
    alone         -2.0     3.0
    mixed_model   -0.8     0.3

{{% /lectures/code %}}

## The therapists' share

The director's question has two halves. The first is whether some therapists'
patients simply do better than others, and the second whether counselling does
more in some hands than in others.

On the first, they do, typically by about 0.9 points, though that
figure is poorly known. If therapists made no difference at all, a pattern this strong would turn up in
fewer than 1 study in 100 (p = 0.009). Yet this
cannot explain the gap between the arms. Every therapist had
9 or
10 patients in each arm, so one who is
good with everybody helps both arms alike.

For the second half, we let each therapist have their own effect of counselling,
a little more or less fall each week than the average.

{{% lectures/deeper %}}
Therapists: two alarms, and why not to rank them
<!--slot-->

The function `ranova()` removes each random term in turn and asks how much worse
the model fits. A standard deviation of 0.94 points between therapists' patients has
a 95% interval from 0.3 to 1.6: how large it is stays
poorly known.

The obvious move is to let the gap between the arms differ between therapists, a
random slope of `arm`.

This gives two alarms. **Failed to converge**: the computer climbs towards the best fitting
numbers, and cannot confirm that it stands on top. And a `Corr` of 1.000 between
therapist level and effect. A correlation stuck at 1 or -1, or a variance at 0,
is called a **singular** fit: the data cannot tell apart the things you asked
for. `isSingular()` answers FALSE here, because its tolerance is strict, so read
the correlations yourself.

Do not ignore it, and do not delete terms until the warning stops. The advice of
`lme4` is to try other optimisers, other ways of climbing, with `allFit()`.

All optimisers reach the same height, so the computer did find the top, and the
convergence warning is a false alarm. The correlation of 1 is no false alarm: it
stays. Simplify the term, or ask a better one, and report what you did.

Here the term asks the wrong question. `arm` is the gap **at week 0**, before
anybody had been counselled. The effect of counselling is the extra *weekly*
change, so that is what must be allowed to differ.

{{% lectures/table %}}
<div class="table-scroll">

| Therapists' effect      | Change a week | Std. error |  df |
|:------------------------|--------------:|-----------:|----:|
| Same for all therapists |        -0.242 |      0.032 | 260 |
| May differ              |        -0.241 |      0.036 |  40 |

</div>
<!--slot-->
Practice trial (simulated), with no warning now.
{{% /lectures/table %}}

The degrees of freedom fall from 260 to
40.

The raw scores at week 12 name therapist 8 as best, the
model therapist 3. The raw averages spread
4.2 points against the model's
2.6. The plot of therapists that follows is called a **caterpillar plot**.

A study of 1,800 therapists in everyday practice cites a review that puts their
share of the differences in outcome at about 5%, and concludes that estimating
such a share well takes at least 40 therapists with 30 patients
each.[^3]

{{% lectures/code %}}

``` r
first_try <- lmer(phq ~ week * arm + (1 + week | patient) +
                    (1 + arm | therapist), data = therapy)
first_try@optinfo$conv$lme4$messages
```

    [1] "Model failed to converge with max|grad| = 0.00215563 (tol = 0.002, component 1)"

``` r
VarCorr(first_try)
```

     Groups    Name           Std.Dev. Corr  
     patient   (Intercept)    3.47628        
               week           0.21195  -0.150
     therapist (Intercept)    0.79760        
               armcounselling 0.27901  1.000 
     Residual                 1.92562        

``` r
tries <- summary(allFit(first_try, verbose = FALSE))
round(cbind(loglik = tries$llik,
            corr = tries$sdcor[, "therapist.armcounselling"]), 3)
```

                                     loglik corr
    bobyqa                        -7932.162    1
    Nelder_Mead                   -7932.162    1
    nlminbwrap                    -7932.162    1
    nloptwrap.NLOPT_LN_NELDERMEAD -7932.162    1
    nloptwrap.NLOPT_LN_BOBYQA     -7932.162    1

``` r
therapy$counselled_week <- with(therapy,
  week * (arm == "counselling"))
by_therapist <- lmer(phq ~ week * arm + (1 + week | patient) +
    (1 + counselled_week | therapist), data = therapy)
VarCorr(by_therapist)
```

     Groups    Name            Std.Dev. Corr  
     patient   (Intercept)     3.479604       
               week            0.203906 -0.144
     therapist (Intercept)     0.919205       
               counselled_week 0.075941 0.089 
     Residual                  1.925933       

``` r
round(rbind(
  same_for_all = summary(fit)$coefficients[4, 1:3],
  may_differ = summary(by_therapist)$coefficients[4, 1:3]), 3)
```

                 Estimate Std. Error      df
    same_for_all   -0.242      0.032 259.984
    may_differ     -0.241      0.036  40.290

``` r
anova(fit, by_therapist, refit = FALSE)
```

    Data: therapy
    Models:
    fit: phq ~ week * arm + (1 + week | patient) + (1 | therapist)
    by_therapist: phq ~ week * arm + (1 + week | patient) + (1 + counselled_week | therapist)
                 npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)
    fit             9 15883 15938 -7932.3    15865                     
    by_therapist   11 15883 15951 -7930.6    15861 3.3227  2     0.1899

``` r
end <- subset(scored, week == 12)
raw <- tapply(end$phq, end$therapist, mean)
level <- ranef(fit)$therapist[, 1]
c(best_raw = which.min(raw)[[1]],
  best_model = which.min(level)[[1]])
```

      best_raw best_model 
             8          3 

``` r
round(c(raw = diff(range(raw)), model = diff(range(level))), 1)
```

      raw model 
      4.2   2.6 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

In this model the effect of counselling varies between therapists by about
0.9 points over the trial. The data cannot show that this is more than chance: if all
therapists had the same effect, differences like these would turn up in about
2 studies in 10 (p = 0.19). That does not show
that they are alike.

The answer to the trial stays at 0.24 points a week, but it is
less certain. If therapists may differ, we are learning partly from 16
therapists, not only from 302 patients.

<figure id="fig-therapists">
<img src="figures/fig-therapists-1.svg" alt="Two panels of sixteen dots with horizontal intervals, one row per therapist. Nearly all intervals cross zero and overlap one another heavily; only one therapist, at the bottom of the level panel, stands clear of zero." loading="lazy">
<figcaption>Figure 3: Practice trial (simulated). Therapists differ less surely than their order suggests. Each dot is how far one therapist is from the average, with a 95% interval. Left of zero means lower scores, or a larger fall under counselling.</figcaption>
</figure>

In <a href="#fig-therapists" class="quarto-xref">Figure 3</a> the intervals overlap, and nearly every one crosses zero, the
average. A ranking by raw average scores would be worse still, since those mix in
which arm a patient was in, who left, and pure luck.

So the therapists did not make the gap between the arms, though its size may
depend somewhat on who gives the counselling.

{{% lectures/code %}}

``` r
ranova(fit)
```

    ANOVA-like table for random-effects: Single term deletions

    Model:
    phq ~ week + arm + (1 + week | patient) + (1 | therapist) + week:arm
                                 npar  logLik   AIC     LRT Df Pr(>Chisq)    
    <none>                          9 -7932.3 15883                          
    week in (1 + week | patient)    7 -8034.6 16083 204.573  2  < 2.2e-16 ***
    (1 | therapist)                 8 -7935.7 15888   6.846  1   0.008885 ** 
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
confint(fit, "sd_(Intercept)|therapist", oldNames = FALSE,
        quiet = TRUE)
```

                                 2.5 %   97.5 %
    sd_(Intercept)|therapist 0.3338483 1.585259

{{% lectures/then %}}
Therapists: two alarms, and why not to rank them
{{% /lectures/then %}}

``` r
effects <- as.data.frame(ranef(by_therapist, condVar = TRUE))
effects <- subset(effects, grpvar == "therapist")
slope <- effects$term == "counselled_week"
times <- ifelse(slope, 12, 1) # weekly slope to 12 weeks
effects$value <- times * effects$condval
effects$half <- 1.96 * times * effects$condsd
effects$what <- ifelse(slope, "Effect of counselling",
                       "Level of their patients")
effects$what <- factor(effects$what, unique(effects$what))
order_by <- effects$grp[!slope][order(effects$value[!slope])]
effects$grp <- factor(effects$grp, levels = order_by)
ggplot(effects, aes(value, grp)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = value - half, xmax = value + half),
                  size = 0.3) +
  facet_wrap(~what) +
  theme(panel.spacing = unit(2, "lines")) +
  labs(x = "PHQ-9 points from the average", y = "Therapist")
```

{{% /lectures/code %}}

## Those who left

Now for the 70 patients who left before week 12,
34 from phone calls and
36 from counselling. The model keeps
every score they gave and assumes that the rest are **missing at random**.

Leaving need not have been a coin toss for this to hold. It may depend on what we
*have seen*, such as a high score last week, provided that nothing we have *not
seen*, such as a bad week after the last visit, plays a part.

Keeping them matters. With the 232 complete patients only, the
same model finds a gap of 2.62 points at week 12 instead of
2.87. The complete patients had started lower, so
dropping the others changes who the answer is about.

No data can test the assumption, because the evidence would be in the scores we
do not have. So we ask how wrong it would have to be. Suppose the counselled
patients who left did *worse* than the model expects, and those who left the
calls did not.

{{% lectures/walkthrough id="2" %}}
How much worse would the counselled leavers have to be?
<!--slot-->

1.  Find the share of counselled patients who left.

    36 /
    158 = 0.228

2.  Each point that they were worse than expected shrinks the gap by that share of
    a point.

3.  The weakest plausible gap is 1.90 points. Ask how many
    points wipe it out.

    1.90 / 0.228 = 8.3

{{% lectures/result %}}

"No difference" becomes plausible only if the counselled leavers were
8.3 points worse than expected, about
3 times the gap itself.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(\delta\) for the extra points and \(q\) for the share who left, both in
the counselling arm, the gap, counselling minus calls, becomes

$$g_{12}(\delta) = g_{12} + q\,\delta$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
gone <- tapply(last < 12, arm_of, mean)
worse_by <- c(0, 3, 6, 9, 12)
shift <- worse_by * gone[["counselling"]]
round(data.frame(worse_by, gap = gap12$Estimate + shift,
  low = gap12$lower + shift, high = gap12$upper + shift), 2)
```

      worse_by   gap   low  high
    1        0 -2.87 -3.83 -1.90
    2        3 -2.18 -3.15 -1.22
    3        6 -1.50 -2.46 -0.53
    4        9 -0.82 -1.78  0.15
    5       12 -0.13 -1.10  0.83

``` r
tip <- -gap12$upper / gone[["counselling"]]
round(tip, 1)
```

    [1] 8.3

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Whether leavers could be that much worse is for somebody who knows the patients
to judge. In the practice trial they are no worse than expected, because the
program was written that way.

{{% lectures/deeper %}}
What the model assumes about leavers
<!--slot-->

Missing at random means that those who left would have gone on like similar
patients who stayed. So anything that drives both leaving and the score belongs
in the model. If leavers in both arms were worse by the
same amount, the gap would barely move, because about as large a share left each.
The shortcut with worse leavers also keeps the width of the interval. The full
method fills in the missing scores many times, as
[The Trial with a Price Tag](/lectures/health-economics/trial/) does. Schafer and
Graham recommend that or methods like ours, and discuss what to do when data are
not missing at random.[^4]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
last <- tapply(scored$week, scored$patient, max)
arm_of <- start$arm[match(names(last), start$patient)]
table(arm_of, left = last < 12)
```

                 left
    arm_of        FALSE TRUE
      calls         110   34
      counselling   122   36

``` r
stayed <- subset(therapy,
                 patient %in% names(last)[last == 12])
fit_stayed <- update(fit, data = stayed)
round(sapply(list(complete_only = fit_stayed, everybody = fit),
  function(m) c(patients = ngrps(m)[["patient"]],
    start_calls = fixef(m)[[1]], extra_a_week = fixef(m)[[4]],
    gap_12 = contest1D(m, week_12)$Estimate)), 2)
```

                 complete_only everybody
    patients            232.00    302.00
    start_calls          11.40     11.81
    extra_a_week         -0.23     -0.24
    gap_12               -2.62     -2.87

{{% lectures/then %}}
How much worse would the counselled leavers have to be?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The change was faster early on

The model drew straight lines. To see whether that is fair, we give every week
its own average instead.

<figure id="fig-bend">
<img src="figures/fig-bend-1.svg" alt="Two falling lines over 12 weeks, counselling below calls, with points around them. The counselling points drop faster than the line during the first six weeks and then level off, crossing below the line in the middle." loading="lazy">
<figcaption>Figure 4: Practice trial (simulated). Counselled patients improve fast at first, then slowly. Average PHQ-9 score from the straight-line model (lines) and with a separate average for each week (points).</figcaption>
</figure>

Counselled patients improve fast at first and then level off, so
0.24 points a week is an average pace. With an average for each
week, the gap at week 12 is 2.61 points, not
2.87. The answer survives.

{{% lectures/deeper %}}
Checking the model, and writing it up
<!--slot-->

The near match with ANCOVA is partly luck: keeping those who left made the gap
larger, and so did the straight line.

The model takes the noise and the patients' own shifts to be roughly
bell-shaped. In <a href="#fig-qq" class="quarto-xref">Figure 5</a> the points stray a little at the ends, which is no cause
for complaint.

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Three panels of points against a straight line. In each the points follow the line closely, with only the last few at the ends straying a little." loading="lazy">
<figcaption>Figure 5: Practice trial (simulated). Points close to the line mean a shape close to a bell curve.</figcaption>
</figure>

The scale stops at 0, and 3% of the scores
sit on that floor, too few to worry much about. The model with its own average
for each week fits better, judged by a smaller `AIC`, a score that rewards a good
fit and charges for every extra number.

The practice trial has one advantage.
[`therapy.R`](/lectures/data/therapy.R) says what is true. Counselling takes 2.7
extra points off by week 12, most of it in the first six weeks, a little less in
the recorded scores, which cannot go below 0. With straight
lines we got 2.9, and we saw the bend. Therapists differ in level
with a standard deviation of 1 (we found 0.94) and in effect by 0.09
a week (we found 0.076). The noise is 1.9, before rounding (we
found 1.93).

Patients' own pace was set at 0.12; we found 0.21, because other
changes in the script, such as avoiding less, also differ between patients and
end up there. Leaving depends on the last score seen, and on travel time, which
has nothing to do with the scores. So "missing at random" holds here.

In a paper, say what was random, how it was fitted and what you assumed.

> In a simulated trial, 3,487 PHQ-9 scores of
> 302 patients were analysed with a linear mixed model (REML, `lme4`
> and `lmerTest`, Satterthwaite degrees of freedom): week, arm and their
> interaction, random intercepts and slopes of week for patients, and for 16
> therapists a random intercept and a random slope of the counselled weeks.
> Scores fell 0.24 points a week more with counselling (95% CI
> 0.17 to 0.31), a gap of
> 2.9 points at week 12 (1.8 to
> 3.9). Missing scores (70 patients left early)
> were assumed missing at random. Change was faster early on; with a separate
> mean for each week the gap at week 12 was 2.6 points.

{{% lectures/code %}}

``` r
parts_of <- c("Wobble", "Levels", "Slopes")
normal <- rbind(
  data.frame(part = parts_of[1], x = resid(fit)),
  data.frame(part = parts_of[2], x = ranef(fit)$patient[, 1]),
  data.frame(part = parts_of[3], x = ranef(fit)$patient[, 2]))
normal$part <- factor(normal$part, parts_of)
ggplot(normal, aes(sample = x)) +
  stat_qq(size = 0.8) +
  stat_qq_line() +
  facet_wrap(~part, scales = "free") +
  scale_x_continuous(breaks = c(-2, 0, 2)) +
  labs(x = "Where a bell curve puts it", y = "Value found")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
free <- lmer(phq ~ factor(week) * arm + (1 + week | patient) +
               (1 | therapist), data = therapy)
grid <- expand.grid(week = 0:12,
                    arm = factor(levels(therapy$arm),
                                 levels(therapy$arm)))
grid$line <- predict(fit, newdata = grid, re.form = NA)
grid$weekly <- predict(free, newdata = grid, re.form = NA)
ggplot(grid, aes(week, colour = arm)) +
  geom_line(aes(y = line, linetype = arm)) +
  geom_point(aes(y = weekly, shape = arm), size = 2.5) +
  scale_colour_manual(values = colours, labels = says) +
  scale_shape_discrete(labels = says) +
  scale_linetype_discrete(labels = says) +
  scale_x_continuous(breaks = seq(0, 12, 2)) +
  labs(x = "Week", y = "Mean PHQ-9 score", colour = NULL,
       linetype = NULL, shape = NULL)
```

``` r
anova(fit, free)
```

    Data: therapy
    Models:
    fit: phq ~ week * arm + (1 + week | patient) + (1 | therapist)
    free: phq ~ factor(week) * arm + (1 + week | patient) + (1 | therapist)
         npar   AIC   BIC  logLik deviance  Chisq Df Pr(>Chisq)    
    fit     9 15871 15926 -7926.3    15853                         
    free   31 15831 16022 -7884.4    15769 83.735 22  3.897e-09 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
weekly_gap <- with(grid, weekly[arm == "counselling"] -
                     weekly[arm == "calls"])
round(setNames(weekly_gap, 0:12)[c("0", "6", "12")], 2)
```

        0     6    12 
     0.38 -1.78 -2.61 

{{% lectures/then %}}
Checking the model, and writing it up
{{% /lectures/then %}}
{{% /lectures/code %}}

## A real trial looks duller

The psychologist wants to see the method on patients that no program made.
Beating the Blues is a computer program that teaches cognitive behavioural
therapy, a talking therapy that works on thoughts and habits. A real trial
compared it with usual care, and we have 100 of its patients.[^5] The outcome
is the Beck Depression Inventory, another questionnaire where higher is worse.
There are no therapists in the file, so only patients get their own lines. As in
ANCOVA, the model also allows for each patient's score before treatment.

Only 52 of the 100 have a score at month 8. There is
also a choice to make, whether the model should allow for antidepressants and for
how long the illness had lasted, both recorded at entry. Either answer can be
defended.

{{% lectures/table %}}
<div class="table-scroll">

| Also allowed for                   |  Gap | 95% interval |     p |
|:-----------------------------------|-----:|-------------:|------:|
| Antidepressants, length of illness | -2.4 |  -5.7 to 1.0 |  0.17 |
| Neither                            | -3.3 | -6.5 to -0.1 | 0.048 |

</div>
<!--slot-->
Real trial, program minus usual care, in points over the follow-up. Below zero favours the program.
{{% /lectures/table %}}

With the two extras, these 100 patients cannot rule out no difference: if the
program did nothing, chance alone would give a gap at least this large in about
17 trials in 100 (p = 0.17).
Without them, the interval just excludes zero (p = 0.048), so
the model has to be written down before anybody sees the results. The published
report, on 167 adults, found the program better.[^6] We have only a part of
its data and cannot check the rest. Our model also assumes "missing at random",
and in this real trial nothing was built to make that true.

{{% lectures/code %}}

``` r
blues <- read.csv("../../data/beatblues.csv") # real patients
blues$treatment <- factor(blues$treatment,
                          levels = c("usual", "program"))
months <- c(2, 3, 5, 8)
colSums(!is.na(blues[paste0("bdi_", c(0, months))]))
```

    bdi_0 bdi_2 bdi_3 bdi_5 bdi_8 
      100    97    73    58    52 

``` r
long <- reshape(blues, direction = "long", idvar = "patient",
  varying = paste0("bdi_", months), v.names = "bdi",
  timevar = "month", times = months)
real <- lmer(bdi ~ bdi_0 + drug + episode + month + treatment +
               (1 + month | patient), data = long)
plain <- update(real, . ~ . - drug - episode)
rows <- sapply(list(with_drug_episode = real, without = plain),
  function(m) {
    est <- summary(m)$coefficients["treatmentprogram", ]
    ci <- confint(m, "treatmentprogram", method = "Wald")
    c(gap = est[[1]], low = ci[1], high = ci[2], p = est[[5]])
  })
round(rows, 3)
```

         with_drug_episode without
    gap             -2.367  -3.261
    low             -5.730  -6.459
    high             0.997  -0.063
    p                0.171   0.048

{{% /lectures/code %}}

## Sixteen is too few to rank

Back with the director, one number in the practice trial's model needs care. The
gap between the arms is 0.04 points, and chance alone would easily
make one that large (p = 0.93). A hurried reader concludes that
counselling did nothing. That line is the gap at week 0, when nothing had been
done, and the answer lies in the extra weekly change.

"So can these numbers tell me which therapist is best?" asks the director. They cannot.
Sixteen therapists, with intervals that overlap, are too few to rank.

{{% lectures/takeaway %}}

In the practice trial the therapists did not make the gap. Counselled patients
ended 2.9 points lower at week 12 by the mixed model (95%
confidence interval 1.9 to 3.8), and each of
16 therapists had worked in both arms.

{{% /lectures/takeaway %}}

[^1]: `therapy.csv`, simulated for this course by the script `therapy.R`;
    [download the file](/lectures/data/therapy.csv). Only the patient number,
    age, sex and disease come from Janosi, A., Steinbrunn, W., Pfisterer, M., &
    Detrano, R. (1989). *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning
    Repository. <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^2]: Bates, D., Mächler, M., Bolker, B., & Walker, S. (2015). Fitting linear
    mixed-effects models using lme4. *Journal of Statistical Software*, 67(1).
    <https://doi.org/10.18637/jss.v067.i01>. For a gentle tutorial, see Brown,
    V. A. (2021). An introduction to linear mixed-effects modeling in R.
    *Advances in Methods and Practices in Psychological Science*, 4(1).
    <https://doi.org/10.1177/2515245920960351>.

[^3]: Schiefele, A.-K., and others (2017). Reliability of therapist
    effects in practice-based psychotherapy research: A guide for the planning
    of future studies. *Administration and Policy in Mental Health and Mental
    Health Services Research*, 44(5), 598--613.
    <https://doi.org/10.1007/s10488-016-0736-3>.

[^4]: Schafer, J. L., & Graham, J. W. (2002). Missing data: Our view of the
    state of the art. *Psychological Methods*, 7(2), 147--177.
    <https://doi.org/10.1037/1082-989X.7.2.147>.

[^5]: Proudfoot, J., Goldberg, D., Mann, A., Everitt, B., Marks, I., & Gray,
    J. A. (2003). Computerized, interactive, multimedia cognitive-behavioural
    program for anxiety and depression in general practice. *Psychological
    Medicine*, 33(2), 217--227. <https://doi.org/10.1017/S0033291702007225>. The
    data are `BtheB` from the R package HSAUR3, licensed GPL-2;
    [download the file](/lectures/data/beatblues.csv).

[^6]: The abstract of that report describes 167 adults and reports
    significantly greater improvement in depression and anxiety with the
    program, at the end of treatment and up to six months later.
