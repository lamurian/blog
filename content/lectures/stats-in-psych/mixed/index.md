---
title: Patients Belong to Therapists
description: >-
  Thirteen scores of one patient are not thirteen patients, and 16 therapists
  are not one. A mixed model on a simulated trial handles both, keeps the
  patients who left, and then meets a real trial.
date: 2026-12-26T00:00:00.000Z
weight: 110
tags:
  - psychology
  - r
  - mixed-models
  - missing-data
math: true
params:
  kind: lecture
---


The doctor is pleased: the counselled patients ended with lower depression
scores. The director, who pays the therapists, has a different question. "Was it
the therapy, or was it the therapist?"

The score is the PHQ-9, from 0 to 27, where higher is worse. The trial is
**simulated**.[^1] Our patients were drawn by lot into counselling or
friendly phone calls, and 16 therapists did both. It says nothing about whether
counselling works. In [Two Groups, Many
Visits](/lectures/stats-in-psych/anova/) we used weeks 0, 6 and 12, dropped
everybody with a gap, and ignored the therapists. We promised to repair both.

You need to know what [a regression line](/lectures/biostatistics/cor/) is.

## Thirteen rows are not thirteen patients

The file has one row per patient and week, 0 to 12. After a patient leaves,
the score is empty.

Every therapist has 9 or
10 patients in each arm. The quickest
analysis puts all 3,487 scores into one
regression. The term `week * arm` gives each arm its own straight line.

`lm()` believes that every row is a new, unrelated person. Asking one person 13
times is not asking 13 people. We can catch it at week 0, where each patient has
one score and a plain t-test is honest.

The standard error says how unsure we are about the gap between the arms at the
start. From 302 patients it is
0.45 points. The regression claims
0.26, as if it
had far more patients than exist. For comparisons *between* patients, its
intervals are too narrow. For changes *within* patients the error can go the
other way. We compare when we have something better.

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

## Look at people first

Here are twelve patients, drawn at random, each with a line of their own.

<figure id="fig-patients">
<img src="figures/fig-patients-1.svg" alt="Twelve small panels of weekly scores with a fitted line. The lines start at very different heights, from about 6 to about 20 points, and slope differently: most fall, some steeply, a few are flat or rise. Points scatter a couple of points around each line." loading="lazy">
<figcaption>Figure 1: SIMULATED trial: weekly PHQ-9 of twelve patients drawn at random, each with a straight line fitted to that patient alone.</figcaption>
</figure>

Everybody has a level of their own and a slope of their own. So we describe one
average line for each arm, plus each person's **deviation** from it. For
patient \(p\) with therapist \(t\) in week <span class="lc-nowrap">\(w\),</span> in the calls arm:

$$\text{score} = (b_0 + u_p + v_t) + (b_1 + s_p)\,w + \text{noise}$$

Here \(b_0\) and \(b_1\) are the average start and the average weekly change. The
patient's own shift in level, <span class="lc-nowrap">\(u_p\),</span> is a **random intercept**. The own shift in
slope, <span class="lc-nowrap">\(s_p\),</span> is a **random slope**. The therapist adds <span class="lc-nowrap">\(v_t\).</span> Counselling adds
its own terms to \(b_0\) and <span class="lc-nowrap">\(b_1\).</span>

"Random" does not mean haphazard. It means that we treat these patients and
therapists as drawn from a larger crowd, and estimate how much the crowd
varies. The averages \(b\) are the **fixed effects**. A model with both kinds is a
**mixed model**.

{{% lectures/code %}}

``` r
library(ggplot2)
colours <- c(calls = "#8a4b00", counselling = "#0f7981")
set.seed(7)
some <- sample(start$patient, 12)
twelve <- subset(scored, patient %in% some)
ggplot(twelve, aes(week, phq, colour = arm, shape = arm)) +
  geom_point() +
  geom_smooth(aes(linetype = arm), method = "lm",
              formula = y ~ x, se = FALSE, linewidth = 0.7) +
  facet_wrap(~patient, ncol = 4) +
  scale_colour_manual(values = colours) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  labs(x = "Week", y = "PHQ-9 score", colour = NULL,
       shape = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## One model for everybody

`lmer()` from `lme4` fits it, and `lmerTest` adds p-values.[^2] The formula
`(1 + week | patient)` asks for an own level and slope for each patient,
`(1 | therapist)` for an own level for each therapist. Rows with an empty score
are dropped, not whole patients.

Read it from the top. `REML` is the usual way of estimating these models.
`Random effects` are spreads, and `Std.Dev.` is the column to read, in points.

- Patients differ in starting level with a standard deviation of
  3.5 points.
- They differ in pace by 0.21 points a week, which over
  12 weeks is 2.5 points.
- `Corr` of -0.15: a slight tendency for those who start
  higher to fall faster.
- Therapists differ in level by 0.9 points.
- `Residual`, 1.9 points, is the week to week wobble
  around a patient's own line.

`Fixed effects` describe the average lines. `(Intercept)`: the calls arm starts
at 11.8. `week`: it falls
0.20 points a week. `armcounselling`: the gap **at week
0**, 0.04 points, is what chance left after the lot.
`week:armcounselling` **answers the question**: counselled patients fall
0.24 points a week *more*.

The `df` column holds degrees of freedom by Satterthwaite's approximation, a
few hundred at most and nowhere near 3,487. The
model knows how many people it has. (The other common method, Kenward-Roger,
needs the package `pbkrtest`, which is not installed here.)

How much of the variation at week 0 belongs to whom? Each variance divided by
their sum is an **intraclass correlation**, ICC.

Lasting differences between patients make up
72%, therapists
5%, the rest is wobble. That first number is
why 13 scores are not 13 people.

{{% lectures/code %}}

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

{{% /lectures/code %}}

## Twelve weeks of a small weekly number

"A quarter of a point a week" means little at a meeting. At week 12 the gap is
the gap at week 0 plus 12 times the extra weekly change.

The mixed model says counselled patients end
2.87 points lower, the analysis of covariance of
the earlier chapter 2.75. They agree well,
and they are not the same calculation. ANCOVA uses two scores of the
232 patients who have both. The mixed model uses every
score of all 302, assumes straight lines, and handles the start
differently. We test the first two differences below.

{{% lectures/code %}}

``` r
week_12 <- c(0, 0, 1, 12) # 1 x gap at week 0, 12 x extra
gap12 <- contest1D(fit, week_12, confint = TRUE)
round(gap12[c("Estimate", "lower", "upper")], 2)
```

      Estimate lower upper
    1    -2.87 -3.83  -1.9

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

## What the naive fit got wrong

In the middle of the comparison is a model in which patients differ in level
only.

For `armcounselling`, a comparison between patients, the naive error is far too
small. For `week:armcounselling` it is *larger* than the mixed model's, because
`lm()` does not use the fact that each patient is compared with themselves.
Allowing levels only goes too far the other way: it takes every patient to
change at the same pace, and is too sure by a wide margin.

The estimates differ too. `lm()` has the calls arm falling
0.23 a week instead of
0.20. It averages whoever is still there,
and, as we will see, those who left had been scoring higher.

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

## Two reviews do not make a ranking

A new restaurant has two reviews, both terrible. Is it the worst in town? You
suspect bad luck, and guess something between its reviews and the usual
restaurant. With 200 reviews you would believe them.

The mixed model does the same with patients. Below, three patients who left
early and had the steepest lines of their own, and three drawn at random from
those with all 13 scores.

<figure id="fig-shrink">
<img src="figures/fig-shrink-1.svg" alt="Six panels. In the top row each patient has only a few points, and the dashed line from those points alone shoots steeply up or down, leaving the range of the scale, while the solid line stays much closer to the dotted average. In the bottom row, with thirteen points each, dashed and solid lines almost coincide." loading="lazy">
<figcaption>Figure 2: SIMULATED trial: a line fitted to each patient alone (dashed), the mixed model’s line for that patient (solid) and the average of their arm (dotted). Top row: left early, steepest own lines. Bottom row: drawn from the complete patients.</figcaption>
</figure>

With few scores the model leans towards the average: this is **partial
pooling**, and the pull is called **shrinkage**. With 13 scores the patient's
own data win. The same happens to every patient's slope.

Alone, the slopes run from -2.0 to
3.0 points a week. Kept up for 12 weeks,
the steepest would cover 36 points, on a
scale that ends at 27. The model does not believe that, and neither should you.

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
  labels = paste0(chosen, ", ", n_scores[chosen], " scores"))
seen <- subset(scored, patient %in% chosen)
seen$panel <- six$panel[match(seen$patient, six$patient)]
ggplot(six, aes(week)) +
  geom_point(aes(y = phq), data = seen) +
  geom_line(aes(y = alone, linetype = "alone")) +
  geom_line(aes(y = model, linetype = "mixed model")) +
  geom_line(aes(y = average, linetype = "arm average")) +
  scale_linetype_manual(values = c(alone = "dashed",
    "mixed model" = "solid", "arm average" = "dotted")) +
  coord_cartesian(ylim = c(0, 27)) +
  facet_wrap(~panel) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  labs(x = "Week", y = "PHQ-9 score", linetype = NULL)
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

## Was it the therapist?

Do therapists differ at all? `ranova()` removes each random term in turn and
asks how much worse the model fits.

The line `(1 | therapist)` has p =
0.009: their patients score at
different levels. How different is poorly known. The interval for the standard
deviation runs from 0.3 to
1.6 points. A level shared by both arms also cancels
when we compare arms within a therapist.

The director means something else: does counselling work better with some
therapists? The obvious move is a random slope of `arm`.

Two alarms. **Failed to converge**: the computer climbs towards the best fitting
numbers, and cannot confirm that it stands on top. And a `Corr` of 1.000 between
therapist level and effect. A correlation stuck at 1 or -1, or a variance at 0,
is called a **singular** fit: the data cannot tell apart the things you asked
for. `isSingular()` answers FALSE here, because its tolerance is strict, so
read the correlations yourself.

Do not ignore it, and do not delete terms until the warning stops. `lme4`'s own
advice is to try other optimisers, other ways of climbing, with `allFit()`.

All optimisers reach the same height, so the computer did find the top, and by
`lme4`'s advice the convergence warning is then a false alarm. The correlation
of 1 is no false alarm: it stays. Simplify the term, or ask a better one, and
report what you did. Here the term asks the wrong question. `arm` is the gap **at week 0**, before anybody had been
counselled. The effect of counselling is the extra *weekly* change, so that is
what must be allowed to differ.

No warning now. Therapists' effects spread by
0.076 points a week, about
0.9 points over the trial. The test does not
show that this is more than chance (p = 0.19), which is
not showing that all therapists are alike. But look at the answer to the trial:
the estimate hardly moves, its error grows, and the `df` fall from
260 to
40. If therapists may differ, we
are learning partly from 16 therapists and not from
302 patients. We keep the term: the design has therapists delivering
the treatment.

<figure id="fig-therapists">
<img src="figures/fig-therapists-1.svg" alt="Two panels of sixteen dots with horizontal intervals, one row per therapist. Nearly all intervals cross zero and overlap one another heavily; only one therapist, at the bottom of the level panel, stands clear of zero." loading="lazy">
<figcaption>Figure 3: SIMULATED trial: each therapist’s deviation from the average, with 95% intervals. Left: level of their patients. Right: extra PHQ-9 change over 12 weeks under counselling (negative is better).</figcaption>
</figure>

This is a **caterpillar plot**. Read the overlap, not the order. And never rank
therapists by their raw average scores.

The raw averages name therapist 8 as best, the model
therapist 3. Raw averages mix in which arm a patient was
in, who left and pure luck, and they spread
4.2 points against the model's
2.6.

So, was it the therapist? Not the gap between the arms: a therapist who is good
with everybody lifts both arms alike. The *size* of the gap
may depend somewhat on who gives the counselling.

Sixteen therapists are few. A study of 1,800 therapists in
everyday practice cites a review that puts their share of outcome differences at
about 5%, and concludes that estimating such a share well takes at least 40
therapists with 30 patients each.[^3]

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

## Those who left

Now the second promise.

70 patients left before week 12. Their scores up to then are all
in the fit. The model assumes that they are **missing at random**. That does not
mean that leaving was a coin toss. It means that leaving may depend on what we
*have seen*, such as a high score last week, but not on what we have *not seen*,
such as a bad week after the last visit. Given what we saw, those who left would
have gone on like similar patients who stayed. So anything that drives both
leaving and the score belongs in the model.

What difference does keeping them make? We fit the same model to complete
patients only.

The complete patients started lower, and their gap at week 12 is
2.62 points against
2.87 for everybody. Throwing people away changes
who the answer is about.

No data can tell us whether "missing at random" is true, because the evidence
would be in the scores we do not have. What we can do is ask: how wrong would it
have to be? Suppose that the counselled patients who left did *worse* than the
model expects, by some number of points, while those who left the calls did as
expected. That moves the gap by that number times the share who left.

The interval first reaches zero when the counselled leavers are
8.3 points worse than expected, about
3 times the gap itself. Whether that could happen is a question for the clinic, not for R. If
leavers in *both* arms were worse by the same amount, the gap would barely move,
because about as many left each. This shortcut keeps the width of the interval.
The full version fills in the missing scores many times, as [The Trial with a
Price Tag](/lectures/health-econ/trial/) does with multiple imputation. Schafer
and Graham recommend that or likelihood methods like ours, and discuss what to
do when data are not missing at random.[^4]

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

## Check the model

Residuals and random effects should look roughly normal: points near the line.

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Three panels of points against a straight line. In each the points follow the line closely, with only the last few at the ends straying a little." loading="lazy">
<figcaption>Figure 4: SIMULATED trial: normal quantile plots of the residuals, the patients’ levels and the patients’ slopes.</figcaption>
</figure>

The points stray a little at the ends, which is no cause for complaint. The
scale stops at 0, and
3% of the scores sit on that floor, too few
to worry much about. The bigger question is the straight line. A model with
`factor(week)` gives every week its own mean.

<figure id="fig-bend">
<img src="figures/fig-bend-1.svg" alt="Two falling lines over 12 weeks, counselling below calls, with points around them. The counselling points drop faster than the line during the first six weeks and then level off, crossing below the line in the middle." loading="lazy">
<figcaption>Figure 5: SIMULATED trial: average PHQ-9 by week and arm from the straight-line model (lines) and from the model with a separate mean for each week (points).</figcaption>
</figure>

The weekly means fit better (smaller `AIC`): counselled patients improve fast in
the first half and slowly after. So "0.24 a week" is an
average pace, not a constant one. At week 12 the free model has a gap of
2.61 points, a little less than the straight
line's 2.87. The answer survives.

This also shows that the near agreement with ANCOVA's
2.75 is partly luck. Keeping those who left
made the gap larger, and so did the straight line.

{{% lectures/code %}}

``` r
normal <- rbind(
  data.frame(part = "Residuals", x = resid(fit)),
  data.frame(part = "Patient level",
             x = ranef(fit)$patient[, 1]),
  data.frame(part = "Patient slope",
             x = ranef(fit)$patient[, 2]))
ggplot(normal, aes(sample = x)) +
  stat_qq(size = 0.8) +
  stat_qq_line() +
  facet_wrap(~part, scales = "free") +
  labs(x = "Normal quantile", y = "Value")
```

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
  scale_colour_manual(values = colours) +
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

{{% /lectures/code %}}

## A real trial looks duller

Beating the Blues is a computer program that teaches cognitive behavioural
therapy. `beatblues.csv` holds 100 patients from a real trial of it against
usual care.[^5] The outcome is the Beck Depression Inventory, where higher
is worse. There are no therapists in the file, so only patients get a random
part. The score before treatment goes in as a covariate, as in ANCOVA.

Only 52 of 100 patients have a score at month 8. The
first column also adjusts for antidepressants (`drug`) and for how long the
illness had lasted (`episode`), as recorded at entry. With them, the program arm
scores 2.4 points lower on average over the
follow-up, interval -5.7 to
1.0: these 100 patients cannot rule out no
difference. Without them, the gap is 3.3 and
the interval just excludes zero.

So one defensible choice says "p = 0.17" and
another "p = 0.048". The data did not change. That
is why the model is written down before anybody looks. The published report of
this trial describes 167 adults, and its abstract reports significantly greater
improvement in depression and anxiety with the program, at the end of treatment
and up to six months later. We have a part of it, and we cannot check the rest.
The model again assumes that the missing are missing at random, and here nobody
wrote it so.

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

## What was built in

The invented trial has one advantage:
[`therapy.R`](/lectures/data/therapy.R) says what is true. Counselling takes
2.7 extra points off by week 12, most of it in the first six weeks. We got
2.9 with straight lines, and saw the bend.
Therapists differ in level with a standard deviation of 1 (we found
0.94) and in effect by 0.09 a week (we found
0.076). The noise is 1.9, before rounding (we found
1.93). Patients' own pace was set at 0.12; we found
0.21, because other changes in the script, such as
avoiding less, also differ between patients and end up there. Leaving depends on
the last score seen, and on travel time, which has nothing to do with the scores.
So "missing at random" holds here, because we wrote it so.

## In the paper

Say what was random, how it was fitted and what you assumed.

> In a simulated trial, 3,487 PHQ-9
> scores of 302 patients were analysed with a linear mixed model
> (REML, `lme4` and `lmerTest`, Satterthwaite degrees of freedom): week, arm and their
> interaction, random intercepts and slopes of week for patients, and for 16
> therapists a random intercept and a random slope of the counselled weeks.
> Scores fell
> 0.24 points a week more with counselling (95% CI
> 0.17 to 0.31), a gap of
> 2.9 points at week 12
> (1.8 to 3.9).
> Missing scores (70 patients left early) were assumed missing
> at random. Change was faster early on; with a separate mean for each week the
> gap at week 12 was 2.6 points.

The common misreading looks at `armcounselling`, sees p =
0.93, and reports that counselling did nothing. That line
is the gap at week 0, when nothing had been done. With `week * arm` in the
model, the effect over time is in the interaction.

We can tell the director: counselled patients improved more, also when
therapists may differ, and we cannot say much about which therapist is better.
But the file also holds an `attended` column with many zeros. Those who stayed got better. Who comes back at all?
That is [Who Comes Back Next
Week?](/lectures/stats-in-psych/glmer/)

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
