---
title: It Depends on Whom You Ask
description: >-
  Students who report more stress report more symptoms of depression, but not
  all of them by the same amount. Blocks of predictors, an interaction with
  insomnia, and a check of whether that interaction survives a change of scale.
date: 2026-12-26T00:00:00.000Z
weight: 40
tags:
  - psychology
  - regression
  - r
math: true
params:
  kind: lecture
---


"Stress makes people depressed," says the doctor, who has seen it often enough.

The psychologist puts down the coffee. "All people equally?"

Nobody answers. The doctor has a point and the psychologist has a question, and
both can be put to data. A new reader needs three things. The **PHQ-9** is a
questionnaire of nine questions on depression, and its sum runs from 0 to 27. A
*perceived stress* score from 14 questions runs from 0 to 56. The **Insomnia
Severity Index** (ISI), seven questions on poor sleep, runs from 0 to 28. How a
line and a multiple regression work is in
[Drawing the Line](/lectures/biostatistics/cor/). We start where it stopped.

## The students' answers

Our heart patients answered no questions about stress. So we borrow the answers
of students at a medical university in China who filled in all the
questionnaires online in 2021.[^1] They are not our patients, and nothing
here is about patients.

The file comes untidied. The lines below drop impossible ages and careless
answers, and add up the scores. Why they look like this is told in
[You Cannot Weigh Sadness](/lectures/stats-in-psych/constructs/).

We have 3,188 students. Depression score and
stress correlate at 0.65, a strong
tendency. It does not show that stress *makes* anybody anything. Each student
answered once, in one sitting. Stress may feed low mood, low mood may make
everything feel stressful, or a third thing may feed both. The doctor's sentence
has to become: students who report more stress also report more symptoms of
depression.

{{% lectures/code %}}

``` r
mind <- read.csv("../../data/mind.csv")
# seven stress items are stored reversed, see "You Cannot Weigh Sadness"
pressed <- mind[paste0("pss", 1:14)]
turned <- c(4, 5, 6, 7, 9, 10, 13)
pressed[turned] <- 6 - pressed[turned]
same_button <- apply(pressed, 1, function(x) length(unique(x)) == 1)
too_fast <- mind$phq_sec < 1 | mind$pss_sec < 1
mind <- mind[mind$age >= 18 & mind$age <= 60 &
               !same_button & !too_fast, ]
mind$phq <- rowSums(mind[paste0("phq", 1:9)])
mind$gad <- rowSums(mind[paste0("gad", 1:7)])
mind$isi <- rowSums(mind[paste0("isi", 1:7)])
mind$stress <- rowSums(mind[paste0("pss", 1:14)]) - 14 # 0 to 56
nrow(mind)
```

    [1] 3188

``` r
round(cor(mind[c("phq", "stress", "isi", "gad")]), 2)
```

            phq stress  isi  gad
    phq    1.00   0.65 0.64 0.76
    stress 0.65   1.00 0.52 0.61
    isi    0.64   0.52 1.00 0.58
    gad    0.76   0.61 0.58 1.00

{{% /lectures/code %}}

## Blocks, in an order chosen beforehand

Psychologists often add predictors in **blocks** and ask at each step what the
newcomers add. This is **hierarchical regression**. (It has nothing to do with
*hierarchical models* for patients nested in therapists, which are in
[Patients Belong to Therapists](/lectures/stats-in-psych/mixed/).)

Our blocks follow the question. First the background, age and sex. Then stress,
which the doctor named. Then insomnia, to see what sleep adds to what stress
already tells us.

Read the table row by row. `Res.Df` counts the students minus the coefficients.
`RSS` is what is left unexplained, the sum of squared misses. `Sum of Sq` is how
much the new block removed from it. The **F test** of a row asks: if the true
coefficients of these newcomers were all zero, how often would chance alone
remove this much or more? (When `anova()` gets several models, every F is
measured against the noise left by the largest one.)

The F for stress is enormous. With thousands of students that was to be
expected, so ask *how much* each block adds. \(R^2\) is the share of the
differences in PHQ-9 that the model accounts for, and its change from step to
step is written <span class="lc-nowrap">\(\Delta R^2\).</span>

Age and sex account for almost nothing, 0.2%. With stress
\(R^2\) rises to 0.422, and with insomnia to
0.552. The F tests assume students who answered
independently, straight-line relations, even scatter and roughly bell-shaped
errors. The last two hold poorly here, which we come back to. Now let insomnia
go first.

The same final model, a different story. Entered first, insomnia adds
0.415 to \(R^2\) and stress only
0.136. Stress and insomnia go together, so
part of what they explain is shared, and whoever enters first is given all of
it. The order is a decision, made before the analysis for a reason you can
state. The output cannot tell you the right one.

{{% lectures/code %}}

``` r
m0 <- lm(phq ~ 1, data = mind)
m1 <- lm(phq ~ age + sex, data = mind)      # block 1
m2 <- update(m1, . ~ . + stress)            # block 2
m3 <- update(m2, . ~ . + isi)               # block 3
anova(m0, m1, m2, m3)
```

    Analysis of Variance Table

    Model 1: phq ~ 1
    Model 2: phq ~ age + sex
    Model 3: phq ~ age + sex + stress
    Model 4: phq ~ age + sex + stress + isi
      Res.Df   RSS Df Sum of Sq         F    Pr(>F)    
    1   3187 40248                                     
    2   3185 40177  2      71.0    6.2702  0.001915 ** 
    3   3184 23249  1   16927.7 2987.7802 < 2.2e-16 ***
    4   3183 18034  1    5215.2  920.4918 < 2.2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
r2 <- sapply(list(m1, m2, m3), function(m) summary(m)$r.squared)
data.frame(step = 1:3, r2 = round(r2, 3),
           change = round(diff(c(0, r2)), 3))
```

      step    r2 change
    1    1 0.002  0.002
    2    2 0.422  0.421
    3    3 0.552  0.130

``` r
other <- update(m1, . ~ . + isi)            # sleep before stress
r2_other <- c(r2[1], summary(other)$r.squared, r2[3])
round(diff(r2_other), 3)  # added by insomnia, then by stress
```

    [1] 0.415 0.136

{{% /lectures/code %}}

## Standard deviations as a currency

The doctor asks which counts more, stress or sleep. A point of stress and a
point of insomnia are different coins. A common exchange rate is the standard
deviation (SD), the usual distance of a student from the average. Subtract the
mean, divide by the SD, and fit again.

The left column is in PHQ-9 points per unit of the predictor. The right column
holds the **standardised coefficients**: students one SD higher in stress, alike
in the rest, score 0.43 SD higher in
PHQ-9. For insomnia it is 0.42. Among these
students the two are about equal.

A standardised coefficient lets you compare predictors *within one sample and
one model*. It does not travel well. The SD of age here is only
2 years, so "one SD of age" would be something else in a
general clinic. Another sample with a wider range of stress gets another number
for the same slope in points. And a larger one does not show that changing that
thing would help more.

{{% lectures/code %}}

``` r
z <- function(x) (x - mean(x)) / sd(x)
std <- lm(z(phq) ~ z(age) + sex + z(stress) + z(isi), data = mind)
round(cbind(points = coef(m3), in_sd = coef(std)), 3)
```

                points  in_sd
    (Intercept) -0.315  0.005
    age         -0.047 -0.027
    sexmale     -0.054 -0.015
    stress       0.187  0.431
    isi          0.438  0.421

``` r
round(sapply(mind[c("phq", "stress", "isi", "age")], sd), 1)
```

       phq stress    isi    age 
       3.6    8.2    3.4    2.0 

{{% /lectures/code %}}

## Cut the sleepers in two

Now the psychologist's question. Does the same stress weigh more on somebody who
sleeps badly? The quickest way is to cut the students at the median ISI into
better and worse sleepers, and give each half its own stress slope.

Per point of stress, the PHQ-9 is 0.157
points higher among better sleepers and
0.317 among
worse ones, about twice as much. It looks like a finding. But look at what "worse" means. The
median is 2, on a scale that reaches 28. A study of people
from the community found that a score of 10 best picked out those with
insomnia.[^2] In our "worse" group,
87% score below that.

The cut also treats a 3 and a 25 as the same person, and a 2 and a 3 as
opposites. The price shows in <span class="lc-nowrap">\(R^2\):</span> 0.512,
*less* than the 0.552 of our third step, which had no
interaction at all. A review of this habit concluded that cutting a scale in two
is rarely defensible and often misleads.[^3]

{{% lectures/code %}}

``` r
median(mind$isi)
```

    [1] 2

``` r
mind$sleep <- ifelse(mind$isi > median(mind$isi),
                     "worse", "better")
halves <- lm(phq ~ age + sex + stress * sleep, data = mind)
round(coef(halves), 3)
```

          (Intercept)               age           sexmale            stress 
                0.283            -0.041             0.056             0.157 
           sleepworse stress:sleepworse 
               -1.090             0.160 

``` r
table(mind$sleep)
```

    better  worse 
      1824   1364 

``` r
summary(halves)$r.squared
```

    [1] 0.5121452

{{% /lectures/code %}}

## Let the slope slide

Keep insomnia as a number. Picture stress as a slope that students walk up, and
sleep as a dial that sets how steep it is. Each point on the dial tilts the
slope a little more. In a model this is a third predictor, the **product** of
stress and insomnia, and `R` writes `stress * isi` for both of them and their
product. This is **moderation**, and the product term is the **interaction**.

$$\text{PHQ-9} = b_0 + \dots + b_1\,\text{stress} + b_2\,\text{ISI}
+ b_3\,\text{stress} \times \text{ISI}$$

Read three lines of the table.

- `stress`, 0.160: the slope of stress **for a
  student whose ISI is 0**.
- `isi`, 0.161: the slope of insomnia **for a
  student whose stress score is 0**.
- `stress:isi`, 0.0113: how much the slope
  of stress grows for each further point of ISI.

So at ISI 10 the slope of stress is
0.160 plus 10 times
0.0113. The arithmetic can also be read the
other way round: the slope of insomnia grows with stress by the same amount.
The data do not say which is the "moderator". Our question does.

{{% lectures/code %}}

``` r
m4 <- lm(phq ~ age + sex + stress * isi, data = mind)
signif(coef(summary(m4)), 3)
```

                Estimate Std. Error t value  Pr(>|t|)
    (Intercept)   0.3640    0.44800   0.811  4.17e-01
    age          -0.0535    0.02080  -2.580  1.01e-02
    sexmale      -0.0353    0.08930  -0.395  6.93e-01
    stress        0.1600    0.00693  23.000 1.49e-108
    isi           0.1610    0.03790   4.260  2.15e-05
    stress:isi    0.0113    0.00143   7.880  4.39e-15

``` r
anova(m3, m4)
```

    Analysis of Variance Table

    Model 1: phq ~ age + sex + stress + isi
    Model 2: phq ~ age + sex + stress * isi
      Res.Df   RSS Df Sum of Sq      F    Pr(>F)    
    1   3183 18034                                  
    2   3182 17688  1    345.33 62.123 4.395e-15 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

{{% /lectures/code %}}

## Move the zero

A stress score of exactly 0 is rare, yet the insomnia line of the table spoke
about such a student. Coefficients of predictors inside a product are read where
the other one is zero. So we may move zero to a place we care about, such as the
average. This is **centring**, like measuring height from the street instead of
from sea level.

Compare the columns. The interaction, 0.0113,
is the same. So are all the predictions, apart from rounding in the far decimals.
The coefficient of stress moved from
0.160 to
0.193, because it now speaks about a student
with average insomnia (ISI 2.9). Insomnia moved
from 0.161 to
0.369, now at average stress. The constant moved
too. It is still the prediction for a woman aged 0, since we did not centre age,
so ignore it.

The product also became far less correlated with stress. That does not improve
the model, which is the same model. Centring changes where you read it.

{{% lectures/code %}}

``` r
mind$stress_c <- mind$stress - mean(mind$stress)
mind$isi_c <- mind$isi - mean(mind$isi)
c4 <- lm(phq ~ age + sex + stress_c * isi_c, data = mind)
round(cbind(raw = coef(m4), centred = coef(c4)), 4)
```

                    raw centred
    (Intercept)  0.3636  4.3860
    age         -0.0535 -0.0535
    sexmale     -0.0353 -0.0353
    stress       0.1595  0.1927
    isi          0.1613  0.3687
    stress:isi   0.0113  0.0113

``` r
max(abs(fitted(m4) - fitted(c4))) # any prediction changed?
```

    [1] 2.176037e-13

``` r
c(cor(mind$stress, mind$stress * mind$isi),
  cor(mind$stress_c, mind$stress_c * mind$isi_c))
```

    [1] 0.6338949 0.1967524

{{% /lectures/code %}}

## Slopes at three kinds of night

To report an interaction, give the slope of stress at chosen values of
insomnia, the **simple slopes**. A routine choice is the mean and one SD on
either side. Here the mean minus one SD is
-0.5, a score nobody can have. So
we choose 0 (no complaint), 5, and 10. Moving the zero to each value in turn
gives the slope there, with its interval.

<figure id="fig-slopes">
<img src="figures/fig-slopes-1.svg" alt="Three rising straight lines of predicted depression score against stress from 4 to 32. The dotted line for ISI 10 is highest and steepest, the dashed line for ISI 5 is in the middle, and the solid line for ISI 0 is lowest and flattest." loading="lazy">
<figcaption>Figure 1: Predicted PHQ-9 of students (female, average age) against stress, at three insomnia scores, with 95% confidence bands.</figcaption>
</figure>

The three lines in <a href="#fig-slopes" class="quarto-xref">Figure 1</a> open like a fan. Now say how wide, since
"significant" does not.

Take two students one SD of stress apart,
8 points. With no insomnia complaint, their expected
PHQ-9 scores differ by 1.3 points. At ISI 10 they
differ by 2.2. The interaction adds
0.009 to <span class="lc-nowrap">\(R^2\),</span>
under one percent of the differences between students. This model estimates it
precisely, and it is small.

{{% lectures/code %}}

``` r
slope_at <- function(v) {
  m <- lm(phq ~ age + sex + stress * I(isi - v), data = mind)
  c(isi = v, slope = coef(m)[["stress"]], confint(m)["stress", ])
}
slopes <- t(sapply(c(0, 5, 10), slope_at))
round(slopes, 3)
```

         isi slope 2.5 % 97.5 %
    [1,]   0 0.160 0.146  0.173
    [2,]   5 0.216 0.202  0.230
    [3,]  10 0.272 0.248  0.296

``` r
library(ggplot2)
new <- expand.grid(stress = 4:32, isi = c(0, 5, 10),
                   age = mean(mind$age), sex = "female")
new <- cbind(new, predict(m4, new, interval = "confidence"))
new$sleep <- factor(paste("ISI", new$isi),
                    levels = c("ISI 0", "ISI 5", "ISI 10"))
colours <- c("#0f7981", "#8a4b00", "#161c26")
ggplot(new, aes(stress, fit, colour = sleep, linetype = sleep)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr, fill = sleep),
              alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = colours) +
  scale_fill_manual(values = colours) +
  labs(x = "Stress score", y = "Predicted PHQ-9",
       colour = NULL, linetype = NULL, fill = NULL)
```

``` r
apart <- slopes[, "slope"] * sd(mind$stress)
setNames(round(apart, 2), c("ISI 0", "ISI 5", "ISI 10"))
```

     ISI 0  ISI 5 ISI 10 
      1.31   1.77   2.23 

``` r
summary(m4)$r.squared - summary(m3)$r.squared
```

    [1] 0.008580239

{{% /lectures/code %}}

## Is it the sleep, or the ruler?

Before the psychologist is declared right, look at the raw averages, with no
model at all. We sort students into three groups of stress and three of
insomnia.

From the lowest to the highest stress group, the mean of students with ISI 0
rises by 2.3 points, and that of
students with ISI 8 or more by
4.2. The gap *grows* with insomnia.
Yet the first mean is multiplied by
4.7, and the second only by
1.8. The ratio *shrinks* with
insomnia. (One corner holds only 13
students, so do not lean on it.)

Think of two rents, one raised from 100 to 200 and one from 500 to 800. Which
rose more? In money the second, in percent the first. Both answers are right.

<figure id="fig-scale">
<img src="figures/fig-scale-1.svg" alt="Two panels with three rising lines each, one per insomnia group. In points the lines spread apart as stress rises. On the logarithm the same lines draw closer together as stress rises." loading="lazy">
<figcaption>Figure 2: Mean PHQ-9 of students by stress group and insomnia group, in points and as the logarithm of the same means.</figcaption>
</figure>

This matters because the PHQ-9 is no kitchen scale.
27% of these students score 0, the floor, and a
long tail reaches up. Adding up answers does not promise that the step from 1 to
2 points is as large as the step from 15 to 16. An interaction that appears or vanishes when the outcome
is rescaled is called *removable*, and bounded scales with floors are a place to
expect it.[^4] Fitting a straight-line model to such outcomes can produce
interactions that are not there.[^5] So we fit ours in other ways. One
model adds curves for stress and for insomnia. One takes the logarithm of the
score plus 1. One is a **quasi-Poisson** model, which works on ratios and allows
the scatter to be wider than a Poisson count would have
([the family of models](/lectures/biostatistics/glm/)).

The estimates are on different scales, so compare signs and the size of t, not
the numbers. There is one more worry. Our linear model assumes the same scatter
everywhere, and here the misses grow as the predicted score grows. **Robust
standard errors** (the version called HC3) do without that assumption and take
a few lines.

Here is the verdict, and it is less tidy than the fan in <a href="#fig-slopes" class="quarto-xref">Figure 1</a>.

- The scatter is indeed uneven: the SD of the misses is
  1.3 points in the fifth of students with the lowest
  predictions and 3.3 in the fifth with the highest.
  With robust errors the interval of the interaction is wider, and still clear
  of zero.
- Once stress and insomnia may each bend, the interaction falls from
  0.0113 to
  0.0050, and its robust interval
  includes zero. The curved model also fits better. A good part of the fan was
  curve: a product of two correlated predictors can soak up a curve.
- On both scales that work with ratios the interaction **changes sign**. In proportion, stress
  goes with a smaller rise among poor sleepers.

So: in PHQ-9 points, the stress slope is steeper among those with more insomnia,
partly because the relations are curved. In ratios it is flatter. "Poor sleep
amplifies the effect of stress" is more than these data can say. Report the
scale you chose and why. Points are what a clinic reads, which is a reason, not
a proof. Whether points on such answers may be treated as numbers at all is the
question of the next chapter.

One smaller check comes from knowing the questionnaire. Question 3 of the PHQ-9
asks about sleep, so insomnia sits partly inside the outcome.

Without that question the interaction in points stays much the same.

{{% lectures/code %}}

``` r
mind$s_group <- cut(mind$stress, c(-1, 14, 22, 56),
  labels = c("14 or less", "15 to 22", "23 or more"))
mind$i_group <- cut(mind$isi, c(-1, 0, 7, 28),
  labels = c("0", "1 to 7", "8 or more"))
cells <- tapply(mind$phq, mean,
  INDEX = list(isi = mind$i_group, stress = mind$s_group))
round(cells, 2)
```

               stress
    isi         14 or less 15 to 22 23 or more
      0               0.61     1.61       2.87
      1 to 7          1.89     3.19       5.76
      8 or more       5.23     6.45       9.44

``` r
table(mind$i_group, mind$s_group)
```

               
                14 or less 15 to 22 23 or more
      0                539      287        121
      1 to 7           481      833        616
      8 or more         13       64        234

``` r
round(cbind(points = cells[, 3] - cells[, 1],
            times = cells[, 3] / cells[, 1]), 2)
```

              points times
    0           2.25  4.67
    1 to 7      3.87  3.05
    8 or more   4.21  1.81

``` r
long <- as.data.frame(as.table(cells))
both <- rbind(
  data.frame(long, value = long$Freq, scale = "Points"),
  data.frame(long, value = log(long$Freq), scale = "Logarithm"))
both$scale <- factor(both$scale, c("Points", "Logarithm"))
ggplot(both, aes(stress, value, group = isi, colour = isi,
                 linetype = isi, shape = isi)) +
  geom_line() +
  geom_point(size = 3) +
  facet_wrap(~scale, scales = "free_y") +
  scale_colour_manual(values = colours) +
  labs(x = "Stress score", y = "Mean PHQ-9, or its logarithm",
       colour = "ISI", linetype = "ISI", shape = "ISI") +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
```

``` r
curved <- update(m4, . ~ . + I(stress^2) + I(isi^2))
logged <- update(m4, log(phq + 1) ~ .)
ratio <- glm(formula(m4), family = quasipoisson, data = mind)
versions <- list(points = m4, "points, curves" = curved,
                 "log(phq + 1)" = logged, "quasi-Poisson" = ratio)
t(sapply(versions, function(m) {
  signif(coef(summary(m))["stress:isi", c(1, 3)], 3)
}))
```

                   Estimate t value
    points          0.01130    7.88
    points, curves  0.00500    2.30
    log(phq + 1)   -0.00300   -8.24
    quasi-Poisson  -0.00484  -14.00

``` r
summary(ratio)$dispersion
```

    [1] 1.760891

``` r
robust <- function(m) {
  X <- model.matrix(m)
  e <- resid(m) / (1 - hatvalues(m))
  bread <- solve(crossprod(X))
  v <- bread %*% crossprod(X * e) %*% bread
  est <- coef(m)[["stress:isi"]]
  se <- sqrt(diag(v))[["stress:isi"]]
  c(b = est, se = se,
    low = est - 1.96 * se, high = est + 1.96 * se)
}
signif(rbind(points = robust(m4), curves = robust(curved)), 3)
```

                b      se      low   high
    points 0.0113 0.00198  0.00739 0.0152
    curves 0.0050 0.00299 -0.00087 0.0109

``` r
c(summary(m4)$r.squared, summary(curved)$r.squared)
```

    [1] 0.5605110 0.5734263

``` r
mind$phq_no_sleep <- mind$phq - mind$phq3
no_sleep <- update(m4, phq_no_sleep ~ .)
signif(coef(summary(no_sleep))["stress:isi", ], 3)
```

      Estimate Std. Error    t value   Pr(>|t|) 
      1.08e-02   1.30e-03   8.32e+00   1.26e-16 

{{% /lectures/code %}}

## Add anxiety and the question changes

"Control for anxiety," says the doctor. The GAD-7 score correlates with the
PHQ-9 at 0.76.

The stress coefficient falls from
0.19 to
0.10. Nothing is wrong with the arithmetic:
the variance inflation factor, which says how much overlap among predictors
widens the uncertainty, is modest. What changed is the question. We now compare
students with *the same anxiety score* who differ in stress. Anxiety is so close
to depression, and to stress, that holding it still removes much of what we
wanted to study. A smaller coefficient is no sign that stress "was really
anxiety". The interaction, too, shrinks to
0.002.

{{% lectures/code %}}

``` r
g3 <- update(m3, . ~ . + gad)
round(cbind(without = coef(m3)[c("stress", "isi")],
            with_gad = coef(g3)[c("stress", "isi")]), 3)
```

           without with_gad
    stress   0.187    0.100
    isi      0.438    0.257

``` r
c(summary(m3)$r.squared, summary(g3)$r.squared)
```

    [1] 0.5519307 0.6712902

``` r
# variance inflation factor of stress
1 / (1 - summary(lm(stress ~ age + sex + isi + gad,
                    data = mind))$r.squared)
```

    [1] 1.70991

``` r
coef(update(m4, . ~ . + gad))[["stress:isi"]]
```

    [1] 0.002050632

{{% /lectures/code %}}

## A control that makes things up

The doctor likes controlling: "more controls, safer answer". The clinic can show
why not. Invent 5,000 people. Two things, **unrelated** to each other, can get a
person referred to a heart clinic: a worrying heart tracing, and being very
worried. These people are simulated, not our patients.

<figure id="fig-collider">
<img src="figures/fig-collider-1.svg" alt="A round cloud of dots with no tilt. The referred people, drawn as triangles, fill its upper right corner beyond a diagonal edge, and a line fitted to them falls from left to right." loading="lazy">
<figcaption>Figure 3: SIMULATED people. Referred people (triangles) show a falling line, although tracing and worry are unrelated among all 5,000.</figcaption>
</figure>

Among the referred, a calmer person tends to have a worse tracing, because
something had to bring them in. Referral is a **collider**: two causes run into
it. Looking only at the referred, or adding referral as a "control", creates an
association between things that had none. Which variables to hold still depends
on what you believe causes what, and no output can tell you.[^6][^7]
Draw that belief before choosing the controls. Our heart folder holds referred
people too.

{{% lectures/code %}}

``` r
set.seed(2020)                 # simulated people
ecg <- rnorm(5000)             # how worrying the tracing is
worry <- rnorm(5000)           # how worried the person is
referred <- ecg + worry + rnorm(5000, sd = 0.5) > 1.5
cor(ecg, worry)                      # everybody
```

    [1] 0.01113174

``` r
cor(ecg[referred], worry[referred])  # the clinic's folder
```

    [1] -0.5435695

``` r
coef(lm(worry ~ ecg))[["ecg"]]
```

    [1] 0.01085702

``` r
coef(lm(worry ~ ecg + referred))[["ecg"]]
```

    [1] -0.2204128

``` r
drawn <- data.frame(ecg, worry,
  who = ifelse(referred, "referred", "not referred"))
ggplot(drawn, aes(ecg, worry, colour = who, shape = who)) +
  geom_point(alpha = 0.4) +
  geom_smooth(data = drawn[referred, ], method = "lm",
              formula = y ~ x, se = FALSE, show.legend = FALSE) +
  scale_colour_manual(values = c("#9aa0a6", "#8a4b00")) +
  labs(x = "Heart tracing (standard units)",
       y = "Worry (standard units)", colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## The table and the sentence

A paper shows the steps side by side, with intervals. We use the centred
scores, and leave the constants out.

<div class="table-scroll">

|  | Step 1 | Step 2 | Step 3 | Step 4 |
|:-----------|:--------------|:---------------|:---------------|:---------------|
| Age | -0.041 (-0.103, 0.020) | -0.053 (-0.099, -0.006) | -0.047 (-0.088, -0.006) | -0.053 (-0.094, -0.013) |
| Male | -0.261 (-0.524, 0.002) | 0.069 (-0.131, 0.269) | -0.054 (-0.230, 0.123) | -0.035 (-0.210, 0.140) |
| Stress |  | 0.282 (0.271, 0.294) | 0.187 (0.175, 0.199) | 0.193 (0.181, 0.205) |
| Insomnia |  |  | 0.438 (0.410, 0.466) | 0.369 (0.336, 0.402) |
| Stress x insomnia |  |  |  | 0.011 (0.008, 0.014) |
| R squared | 0.002 | 0.422 | 0.552 | 0.561 |
| Change | 0.002 | 0.421 | 0.130 | 0.009 |

</div>

The upper rows are coefficients in PHQ-9 points with 95% confidence intervals
(ordinary, not robust). And the sentence:

> Among 3,188 students, the association of
> stress with the PHQ-9 score was steeper at higher insomnia scores (interaction
> *b* = 0.011, robust 95% CI
> 0.007 to
> 0.015, \(\Delta R^2\) =
> 0.009). The score was
> 0.16 points higher per point of stress at ISI 0
> and 0.27 at ISI 10. The interaction shrank when
> curved terms were added, and reversed on a ratio scale.

The **common misreading** is to lift one line out of a model with an
interaction: "stress is worth
0.19 points". That is the slope at average
insomnia only. In the uncentred model it is
0.16, at ISI 0. Neither is "the effect of
stress", and "effect" is already too strong for one questionnaire on one day.

{{% lectures/code %}}

``` r
steps <- list(m1, update(m1, . ~ . + stress_c),
              update(m1, . ~ . + stress_c + isi_c), c4)
names(steps) <- paste("Step", 1:4)
rows <- c(Age = "age", Male = "sexmale", Stress = "stress_c",
          Insomnia = "isi_c",
          "Stress x insomnia" = "stress_c:isi_c")
entry <- function(term, m) {
  if (!term %in% names(coef(m))) return("")
  ci <- confint(m)[term, ]
  sprintf("%.3f (%.3f, %.3f)", coef(m)[[term]], ci[1], ci[2])
}
body <- sapply(steps, function(m) sapply(rows, entry, m = m))
r2_all <- sapply(steps, function(m) summary(m)$r.squared)
fit <- rbind("R squared" = sprintf("%.3f", r2_all),
  "Change" = sprintf("%.3f", diff(c(0, r2_all))))
knitr::kable(rbind(body, fit))
```

{{% /lectures/code %}}

## What we tell the doctor

Students who report more stress report more symptoms of depression. Counted in
points, the link is somewhat steeper for those who sleep badly. Counted in
ratios, it is flatter for them. We cannot say that stress causes the symptoms, nor that
better sleep would soften it.

The psychologist has one more doubt. "We gave 'several days' a 1 and 'nearly
every day' a 3. Then we added and averaged them. May we?" That is
[How Far Is "Often" from "Always"?](/lectures/stats-in-psych/ordinal/)

[^1]: Su, Z. (2023). *Data from: Temporal dynamics in psychological
    assessments* &#91;Dataset&#93;. Zenodo. <https://doi.org/10.5281/zenodo.10423537>.
    Licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We
    use [a random 4,000 of the 24,292 students](/lectures/data/mind.csv). The
    paper of the data: Su, Z., and others (2024). *Scientific Data*, 11, 1046.
    <https://doi.org/10.1038/s41597-024-03888-8>

[^2]: Morin, C. M., Belleville, G., Bélanger, L., & Ivers, H. (2011). The
    Insomnia Severity Index: psychometric indicators to detect insomnia cases and
    evaluate treatment response. *Sleep*, 34(5), 601-608.
    <https://doi.org/10.1093/sleep/34.5.601>

[^3]: MacCallum, R. C., Zhang, S., Preacher, K. J., & Rucker, D. D.
    (2002). On the practice of dichotomization of quantitative variables.
    *Psychological Methods*, 7(1), 19-40.
    <https://doi.org/10.1037/1082-989X.7.1.19>

[^4]: Rohrer, J. M., & Arslan, R. C. (2021). Precise answers to vague
    questions: issues with interactions. *Advances in Methods and Practices in
    Psychological Science*, 4(2). <https://doi.org/10.1177/25152459211007368>

[^5]: Domingue, B. W., Kanopka, K., Trejo, S., Rhemtulla, M., &
    Tucker-Drob, E. M. (2024). Ubiquitous bias and false discovery due to model
    misspecification in analysis of statistical interactions. *Psychological
    Methods*, 29(6), 1164-1179. <https://doi.org/10.1037/met0000532>

[^6]: Wysocki, A. C., Lawson, K. M., & Rhemtulla, M. (2022). Statistical
    control requires causal justification. *Advances in Methods and Practices in
    Psychological Science*, 5(2). <https://doi.org/10.1177/25152459221095823>

[^7]: Rohrer, J. M. (2018). Thinking clearly about correlations and
    causation: graphical causal models for observational data. *Advances in
    Methods and Practices in Psychological Science*, 1(1), 27-42.
    <https://doi.org/10.1177/2515245917745629>
