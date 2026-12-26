---
title: Drawing the Line
description: >-
  Older patients in the folder reach a lower highest heart rate. Saying how
  much, how sure we are, and what to expect for the next patient takes a
  correlation, a straight line, and some care about what neither of them can
  tell.
date: 2020-12-03T00:00:00.000Z
weight: 8
tags:
  - correlation
  - regression
  - r
math: true
aliases:
  - /note/biostat-ukrida/10-cor/
  - /note/biostat-ukrida/10-cor/slide/
  - /lectures/biostat-ukrida/11-lm/
  - /lectures/biostat-ukrida/11-lm/slide/
  - /note/biostat-ukrida/11-lm/
  - /note/biostat-ukrida/11-lm/slide/
params:
  kind: lecture
---


The doctor is watching a patient on the treadmill. "Seventy years old, and the
heart got to 130. Is that low? A thirty-year-old would do better, surely. How
much better?"

Age is not a group. It is a number, and so is the highest heart rate, and we
want to know how one goes with the other.

## The cloud leans

``` r
heart <- read.csv("../../data/heart.csv")
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
range(heart$age)
```

    [1] 29 77

``` r
range(heart$thalach)
```

    [1]  71 202

One point per patient, age across and highest heart rate up. The dashed lines
mark the two means.

``` r
library(ggplot2)
ggplot(heart, aes(age, thalach)) +
  geom_point(alpha = 0.6) +
  geom_vline(xintercept = mean(heart$age), linetype = "dashed") +
  geom_hline(yintercept = mean(heart$thalach),
             linetype = "dashed") +
  labs(x = "Age (years)", y = "Highest heart rate (beats/min)")
```

<figure id="fig-cloud">
<img src="figures/fig-cloud-1.svg" alt="Scatter plot of highest heart rate against age. The points form a wide cloud that falls from upper left to lower right. Dashed lines at age 54 and heart rate 150 cut it into four quarters, with more points in the upper left and lower right." loading="lazy">
<figcaption>Figure 1: Age and highest heart rate of 303 patients. The dashed lines are the two means.</figcaption>
</figure>

The cloud in <a href="#fig-cloud" class="quarto-xref">Figure 1</a> leans: high on the left, low on the right. It is also
wide. "Older means slower" is true here as a tendency, and false for plenty of
pairs of patients. "It leans" will not survive the doctor's next question, which
is how much.

## Deviations, now in pairs

In [the first chapter](/lectures/biostat-ukrida/01-intro/) we measured spread by
each patient's deviation from the mean. Now every patient has two deviations, one
in age and one in heart rate. Multiply them.

A patient older than average with a slower heart than average gives a positive
number times a negative one, which is negative. So does a young patient with a
fast heart. The other two quarters of the plot give positive products. Add up all
the products and the quarters with more, and more distant, patients win. Averaged
the same way as the variance, this is the **covariance**:

$$s_{xy} = \frac{1}{n-1} \sum_{i=1}^n (x_i - \bar{x})(y_i - \bar{y})$$

The covariance of a variable with itself is its variance.

``` r
dx <- heart$age - mean(heart$age)
dy <- heart$thalach - mean(heart$thalach)
sum(dx * dy) / (nrow(heart) - 1)
```

    [1] -82.90332

``` r
cov(heart$age, heart$thalach)
```

    [1] -82.90332

``` r
# the same patients, with age counted in months
cov(12 * heart$age, heart$thalach)
```

    [1] -994.8398

The sign is negative, as the picture promised. The size is another matter. It is
-82.9 in "years times beats per minute", and
if we count age in months it becomes twelve times as large without a single heart
noticing. A covariance cannot say whether a lean is strong.

## Take the units away

Divide each deviation by the standard deviation of its variable, and the years
and beats cancel. What is left is **Pearson's correlation coefficient**:

$$r = \frac{s_{xy}}{s_x \, s_y}$$

It always lies between \(-1\) and \(1\). At \(-1\) or \(1\) the points sit exactly
on a straight line, falling or rising. At 0 there is no straight-line tendency.

``` r
cor(heart$age, heart$thalach)
```

    [1] -0.3985219

``` r
cor(12 * heart$age, heart$thalach)
```

    [1] -0.3985219

``` r
round(cor(heart[, c("age", "thalach", "oldpeak")]), 2)
```

              age thalach oldpeak
    age      1.00   -0.40    0.21
    thalach -0.40    1.00   -0.34
    oldpeak  0.21   -0.34    1.00

Here \(r\) is -0.4, in years or in months. The
last command gives a **correlation matrix**, every pair at once, a quick first
look before any model. (`cov()` on several columns gives a covariance matrix.)

Note that \(r\) is not the steepness of the cloud. It says how closely the points
keep to *some* straight line.

## Could chance have tilted it?

These 303 patients are a sample. Perhaps in the population of such patients age
and heart rate have no linear relationship, and our sample leans by luck. The
null hypothesis is that the population correlation \(\rho\) is 0. If it is true,
then under the assumptions below the following has a t distribution with
\(n - 2\) degrees of freedom:

$$t = r \sqrt{\frac{n-2}{1-r^2}}$$

``` r
pearson <- cor.test(heart$age, heart$thalach)
pearson
```

        Pearson's product-moment correlation

    data:  heart$age and heart$thalach
    t = -7.5386, df = 301, p-value = 5.628e-13
    alternative hypothesis: true correlation is not equal to 0
    95 percent confidence interval:
     -0.4892312 -0.2992831
    sample estimates:
           cor 
    -0.3985219 

A correlation this far from 0, in either direction, would be very rare if
\(\rho\) were 0: the p-value is far below 0.001. More useful is the confidence
interval, from -0.49 to
-0.3. A weak to
moderate downward tendency, and the interval stays well away from 0. (The interval is computed on a stretched scale,
\(\operatorname{artanh} r\), because \(r\) cannot pass \(\pm 1\).)

The test asks for three things. The patients must be independent of each other;
one row of the file appears twice, which we accept as harmless among 303. The
relationship must be roughly a straight line, which <a href="#fig-cloud" class="quarto-xref">Figure 1</a> allows. And for the
p-value and interval to be exact, the two variables together should follow a
bell-shaped cloud, the *bivariate normal* distribution. A Shapiro-Wilk test
rejects normality for each variable alone (p =
0.006 for age, and below 0.001 for heart
rate), so ours cannot be exactly that. With this many patients the t test stands
up well to that, and a method that uses only ranks, further down, will agree.

## One number, four stories

Before believing any \(r\), plot the data. The statistician Francis Anscombe made
four small data sets to show why, and they come with `R` as `anscombe`.

``` r
sapply(1:4, function(i) cor(anscombe[, i], anscombe[, i + 4]))
```

    [1] 0.8164205 0.8162365 0.8162867 0.8165214

Four correlations that agree to two decimals. Now look.

``` r
quartet <- data.frame(
  set = rep(paste("Set", 1:4), each = 11),
  x = unlist(anscombe[, 1:4]),
  y = unlist(anscombe[, 5:8])
)
ggplot(quartet, aes(x, y)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, colour = "#8a4b00") +
  facet_wrap(~set)
```

<figure id="fig-anscombe">
<img src="figures/fig-anscombe-1.svg" alt="Four scatter plots with the same rising straight line. The first is an ordinary noisy trend, the second a smooth curve, the third a perfect line with one point far above it, and the fourth a vertical column of points plus a single point far to the right." loading="lazy">
<figcaption>Figure 2: Anscombe’s four data sets. All have r close to 0.82 and almost the same fitted line.</figcaption>
</figure>

Only the first set is what you imagine on hearing "\(r = 0.82\)". The second is a
curve. In the third, one point spoils a perfect line. In the
fourth, one point makes the whole correlation: remove it and \(x\) does not vary
at all.

## When order is enough

The doctor now asks about `oldpeak`, the dip in the ECG trace during exercise. Does
a deeper dip go with a lower highest heart rate? `oldpeak` is strongly skewed,
and 99 patients have exactly 0.

``` r
ggplot(heart, aes(oldpeak, thalach)) +
  geom_point(alpha = 0.6) +
  labs(x = "oldpeak (mm)", y = "Highest heart rate (beats/min)")
```

<figure id="fig-oldpeak">
<img src="figures/fig-oldpeak-1.svg" alt="Scatter plot of highest heart rate against oldpeak. A tall column of points stands at zero, and the rest spread to the right, thinning out up to a single point at 6.2, drifting downwards." loading="lazy">
<figcaption>Figure 3: Highest heart rate against oldpeak. Many patients share the value 0.</figcaption>
</figure>

Pearson's \(r\) uses distances, so a few far points weigh a lot. Suppose a tired
typist turned the largest value, 6.2, into 62.

``` r
typo <- heart$oldpeak
typo[which.max(typo)] <- 62
cor(heart$oldpeak, heart$thalach)
```

    [1] -0.3441869

``` r
cor(typo, heart$thalach)
```

    [1] -0.1188299

``` r
cor(heart$oldpeak, heart$thalach, method = "spearman")
```

    [1] -0.4332405

``` r
cor(typo, heart$thalach, method = "spearman")
```

    [1] -0.4332405

One wrong number out of 303, and \(r\) loses most of its size. The last two do not
move at all. They are **Spearman's \(\rho\)**, which replaces every value by its
rank (1 for the smallest, 2 for the next, ties sharing the average rank) and then
computes Pearson's correlation of the ranks. The typist left the largest value
the largest. (The same letter
serves for Pearson's population correlation, a different thing.)

``` r
cor(rank(heart$oldpeak), rank(heart$thalach))
```

    [1] -0.4332405

Books often give a shortcut with the rank differences \(d_i\),
\(\rho = 1 - \frac{6 \sum d_i^2}{n(n^2-1)}\). It is exact only without ties, and
we have plenty.

**Kendall's \(\tau\)** asks something even plainer. Take two patients. They are
*concordant* if the one with the larger `oldpeak` also has the larger heart rate,
and *discordant* if it is the other way round. With \(n_c\) concordant and \(n_d\)
discordant pairs out of \(n_0 = n(n-1)/2\),

$$\tau_a = \frac{n_c - n_d}{n_0}, \qquad
\tau_b = \frac{n_c - n_d}{\sqrt{(n_0 - n_x)(n_0 - n_y)}}$$

where \(n_x\) and \(n_y\) count the pairs tied in each variable. `R` computes
\(\tau_b\), which allows for ties. A third kind, \(\tau_c\), is for ordinal
tables with unequal numbers of categories.

``` r
cor.test(heart$oldpeak, heart$thalach,
         method = "kendall", exact = FALSE)
```

        Kendall's rank correlation tau

    data:  heart$oldpeak and heart$thalach
    z = -7.5439, p-value = 4.56e-14
    alternative hypothesis: true tau is not equal to 0
    sample estimates:
           tau 
    -0.3068433 

So \(\tau_b\) is -0.31
and Spearman's \(\rho\) is
-0.43. They are on
different scales, so do not compare one with the other. Both say: a deeper dip
tends to come with a lower highest heart rate. Both assume independent patients
and values that can be put in order, and they describe a tendency in one
direction, not a straight line. `cor.test()` gives no interval for them, so we
resample the patients, as if the folder were the population. The middle 95% of
the results serves as an interval.

``` r
set.seed(1)
again <- replicate(2000, {
  i <- sample(nrow(heart), replace = TRUE)
  cor(heart$oldpeak[i], heart$thalach[i], method = "spearman")
})
quantile(again, c(0.025, 0.975))
```

          2.5%      97.5% 
    -0.5220933 -0.3351913 

For age and heart rate, Spearman's \(\rho\) is
-0.4, the same as
\(r\) to two decimals. No outlier was carrying our result.

## A correlation does not predict

"A seventy-year-old," says the doctor. "What should the heart reach?"

"The correlation is \(-0.40\)" has no beats per minute in it. We need a line:

$$\hat{y} = b_0 + b_1 x$$

Here \(\hat{y}\) is the predicted heart rate at age \(x\), \(b_1\) the **slope**
and \(b_0\) the **intercept**. But which line? Let us be naive and try a few,
all through the point of means, with different slopes. Each line misses each
patient by some vertical distance, vertical because heart rate is what we
predict. As with the variance, we square the misses and add them up.

``` r
miss <- function(b1) {
  older <- heart$age - mean(heart$age)
  guess <- mean(heart$thalach) + b1 * older
  sum((heart$thalach - guess)^2)
}
slopes <- c(0, -0.5, -1, -2)
data.frame(slope = slopes, total_miss = sapply(slopes, miss))
```

      slope total_miss
    1   0.0   158443.2
    2  -0.5   139634.0
    3  -1.0   133279.9
    4  -2.0   157937.4

``` r
grid <- data.frame(slope = seq(-2.5, 0.5, by = 0.02))
grid$total <- sapply(grid$slope, miss)
ggplot(grid, aes(slope, total)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_vline(xintercept = coef(lm(thalach ~ age, heart))[2],
             linetype = "dashed") +
  labs(x = "Slope (beats/min per year)",
       y = "Sum of squared misses")
```

<figure id="fig-valley">
<img src="figures/fig-valley-1.svg" alt="A smooth U-shaped curve of total squared miss against slope. It is lowest at a slope of about minus 1 and rises on both sides." loading="lazy">
<figcaption>Figure 4: The total squared miss for every slope. The lowest point is the best line.</figcaption>
</figure>

The curve in <a href="#fig-valley" class="quarto-xref">Figure 4</a> has one bottom. Algebra finds it exactly, and [the last section](#where-the-best-line-comes-from)
shows how. The line with the smallest sum of squares, the **least squares** line,
has

$$b_1 = \frac{s_{xy}}{s_x^2} = r \, \frac{s_y}{s_x}, \qquad
b_0 = \bar{y} - b_1 \bar{x}$$

The slope is the covariance over the variance of age. `lm()`, for *linear model*,
does the sums.

``` r
fit <- lm(thalach ~ age, data = heart)
coef(summary(fit))
```

                  Estimate Std. Error   t value     Pr(>|t|)
    (Intercept) 204.289210   7.348451 27.800307 3.980834e-85
    age          -1.005077   0.133324 -7.538604 5.628107e-13

``` r
confint(fit)
```

                     2.5 %      97.5 %
    (Intercept) 189.828364 218.7500547
    age          -1.267442  -0.7427117

``` r
cov(heart$age, heart$thalach) / var(heart$age)
```

    [1] -1.005077

## What the two numbers say

The slope is -1.01: between patients one year apart in age,
the average highest heart rate is about one beat per minute lower in the older
one. The 95% interval is -1.27 to
-0.74. These are different people measured once, so we
have not watched anybody's heart slow down.

The intercept is 204, the predicted highest heart rate at age
0. We have no newborns, and would not put one on a treadmill. The intercept is
only where the line has to start in order to pass through the cloud. Our
seventy-year-old gets \(204 - 1.01
\times 70\), about
134. The 130 on the treadmill is
ordinary.

## The rule everybody knows

"We never needed your line," says the doctor. "The highest heart rate is 220
minus age." That rule of thumb has a slope of \(-1\). Ours is
-1.01. Do they agree?

``` r
gap <- heart$thalach - (220 - heart$age)
t.test(gap)$conf.int
```

    [1] -18.36172 -13.61187
    attr(,"conf.level")
    [1] 0.95

``` r
mean(gap)
```

    [1] -15.9868

``` r
mean(gap > 0)
```

    [1] 0.2145215

``` r
tapply(gap, heart$disease, mean)
```

         FALSE       TRUE 
     -9.036364 -24.297101 

``` r
ggplot(heart, aes(age, thalach)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE, colour = "#8a4b00") +
  geom_abline(intercept = 220, slope = -1, linetype = "dashed") +
  labs(x = "Age (years)", y = "Highest heart rate (beats/min)")
```

<figure id="fig-rule">
<img src="figures/fig-rule-1.svg" alt="The scatter plot of heart rate against age with two falling lines that are nearly parallel. The dashed line of the rule runs about 16 beats above the solid fitted line, so most points lie below it." loading="lazy">
<figcaption>Figure 5: The least squares line (solid) and the rule 220 minus age (dashed).</figcaption>
</figure>

The lines in <a href="#fig-rule" class="quarto-xref">Figure 5</a> are nearly parallel, and ours runs far lower. On average a
patient stays 16 beats short of the rule (95% interval
14 to 18), and only
21% exceed it. This does not show that the rule is
wrong. These patients came with a suspected heart problem, and some may have had
to stop early. Even those without disease fall short, by
9 beats. It shows that the rule is a poor
expectation for *this* clinic.

Nor can \(r\) measure agreement. A thermometer that reads
ten degrees high correlates perfectly with a correct one. To compare two ways of
measuring the same thing, look at the differences, or use a concordance or
intraclass correlation.

## How much does age explain?

Without knowing age, our best guess for anyone is the mean. With age, it is the
line. Compare the squared misses of the two:

$$R^2 = 1 - \frac{\sum (y_i - \hat{y}_i)^2}{\sum (y_i - \bar{y})^2}$$

``` r
summary(fit)$r.squared
```

    [1] 0.1588197

``` r
cor(heart$age, heart$thalach)^2
```

    [1] 0.1588197

``` r
sigma(fit)
```

    [1] 21.04254

``` r
sd(heart$thalach)
```

    [1] 22.90516

The line removes 16% of the variation; with
one predictor, \(R^2\) is simply \(r^2\). The typical miss, the *residual
standard error*, shrinks only from 22.9 to
21 beats. A p-value can be tiny while the predictions
remain rough. They answer different questions.

## What the line leaves behind

The model says \(y_i = \beta_0 + \beta_1 x_i + \varepsilon_i\). The
\(\beta\)'s are the unknown population line and \(\varepsilon_i\) is the unknown
error of patient \(i\). What we can see is the **residual**,
\(e_i = y_i - \hat{y}_i\), our estimate of it. If the model is right, the
residuals should look like noise.

``` r
heart$residual <- resid(fit)
ggplot(heart, aes(age, residual)) +
  geom_point(alpha = 0.6) +
  geom_hline(yintercept = 0) +
  labs(x = "Age (years)", y = "Residual (beats/min)")
```

<figure id="fig-resid">
<img src="figures/fig-resid-1.svg" alt="Residuals of the line plotted against age, scattered around a horizontal line at zero with no clear curve or funnel. The points reach further below zero than above it." loading="lazy">
<figcaption>Figure 6: Residuals against age. A curve or a funnel here would be a warning.</figcaption>
</figure>

No bend and no funnel is obvious. To ask more sharply: does adding a curve,
age squared, help? And do the *squared* residuals change with age? The second is
the Breusch-Pagan test, in Koenker's form, short enough to write ourselves.

``` r
curve <- lm(thalach ~ age + I(age^2), data = heart)
anova(fit, curve)
```

    Analysis of Variance Table

    Model 1: thalach ~ age
    Model 2: thalach ~ age + I(age^2)
      Res.Df    RSS Df Sum of Sq      F Pr(>F)
    1    301 133279                           
    2    300 132784  1     495.8 1.1202 0.2907

``` r
spread <- lm(I(residual^2) ~ age, data = heart)
bp <- nrow(heart) * summary(spread)$r.squared
pchisq(bp, df = 1, lower.tail = FALSE)
```

    [1] 0.3443381

Neither gives a reason to reject a straight line with even spread, which is not
proof that both hold. Now normality, with a plot that would give a straight
diagonal for bell-shaped residuals.

``` r
ggplot(heart, aes(sample = residual)) +
  geom_qq() +
  geom_qq_line() +
  labs(x = "Normal quantiles", y = "Residual quantiles")
shapiro.test(heart$residual)
```

        Shapiro-Wilk normality test

    data:  heart$residual
    W = 0.96181, p-value = 3.824e-07

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Quantile-quantile plot. The points follow the diagonal in the middle but fall below it at the lower end and flatten under it at the upper end, the shape of a skew towards low values." loading="lazy">
<figcaption>Figure 7: Normal quantile plot of the residuals. The lower end bends away from the line.</figcaption>
</figure>

Not normal: the long tail points downwards. How much that matters depends on what
you want from the model.

| Assumption | If it fails | Here |
|:-----------------------|:-----------------------|:-----------------------|
| Straight line | the slope describes the wrong shape | no sign of a curve |
| Independent patients | standard errors are wrong | one duplicated row |
| Even spread | intervals are too wide in places, too narrow in others | no sign against it |
| Normal errors | prediction intervals are off; the slope's interval hardly, with many patients | does not hold |

## Holding the others constant

"Older patients are also sicker," says the doctor. "Is it age, or the disease?"
A line can take more than one predictor:

$$\hat{y} = b_0 + b_1 x_1 + b_2 x_2 + \dots + b_k x_k$$

Least squares works as before. A yes-or-no variable enters as 0 or 1. We add sex
(1 male), chest pain in exercise (`exang`) and disease.

``` r
more <- lm(thalach ~ age + sex + exang + disease, data = heart)
round(cbind(estimate = coef(more), confint(more)), 2)
```

                estimate  2.5 % 97.5 %
    (Intercept)   200.96 186.95 214.97
    age            -0.79  -1.04  -0.55
    sex             1.50  -3.38   6.38
    exang         -11.79 -16.88  -6.71
    diseaseTRUE   -11.65 -16.74  -6.56

``` r
summary(more)$r.squared
```

    [1] 0.3227643

Read each coefficient as a comparison of patients who *differ in that variable
and are alike in the others*. For the same sex, chest pain and disease status,
a year of age goes with 0.79 beats less, not
1.01: part of the raw slope belonged to the company that
age keeps. Exercise angina and disease each go with about 12 beats less. For sex,
the interval reaches from -3.4 to
6.4: we cannot tell, which is not the same as no
difference. \(R^2\) rose to 0.32.

\(R^2\) never falls when you add a variable, even a useless one. To ask whether
the three newcomers are worth it together, compare the two models with an
**F test**, or compare *adjusted* \(R^2\).

``` r
anova(fit, more)
```

    Analysis of Variance Table

    Model 1: thalach ~ age
    Model 2: thalach ~ age + sex + exang + disease
      Res.Df    RSS Df Sum of Sq      F   Pr(>F)    
    1    301 133279                                 
    2    298 107303  3     25976 24.047 5.79e-14 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

They are. The same tool covers what you already know. A line with only the 0 or 1
of disease is the equal-variance t test from
[chapter 6](/lectures/biostat-ukrida/06-par-meandiff/): the slope is the
difference between the two means, and t is the same apart from its sign. With three or more groups it is one-way ANOVA,
and with groups plus a number like age it is called ANCOVA.

``` r
coef(summary(lm(thalach ~ disease, data = heart)))
```

                 Estimate Std. Error   t value      Pr(>|t|)
    (Intercept) 158.46667   1.619508 97.848655 3.258501e-230
    diseaseTRUE -19.36522   2.399744 -8.069703  1.697338e-14

``` r
two <- t.test(thalach ~ disease, data = heart, var.equal = TRUE)
two$statistic
```

           t 
    8.069703 

The model has a habit to watch: it gives everybody the same age slope. Let the
slope differ by disease and see.

``` r
differ <- lm(thalach ~ age * disease + sex + exang, data = heart)
anova(more, differ)
```

    Analysis of Variance Table

    Model 1: thalach ~ age + sex + exang + disease
    Model 2: thalach ~ age * disease + sex + exang
      Res.Df    RSS Df Sum of Sq      F  Pr(>F)  
    1    298 107303                              
    2    297 105209  1    2094.4 5.9124 0.01563 *
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
coef(differ)[c("age", "age:diseaseTRUE")]
```

                age age:diseaseTRUE 
         -1.0230247       0.6184454 

It fits better: about 1.0 beats per year without
disease, and 0.4 with
it. We went looking for that, so treat it as a lead to follow, not a finding.

Two more cautions. Predictors that nearly repeat each other make coefficients
unstable (**multicollinearity**; age is only weakly related to the other three
here). And *stepwise* selection, where a computer adds and drops variables until
the scores look pleasant, overstates what was found. With many candidates,
ridge or lasso regression is a better start.

## For the average, or for her?

Ask the line about age 55 and it can mean two things.

``` r
new <- data.frame(age = 55)
predict(fit, new, interval = "confidence")
```

         fit      lwr      upr
    1 149.01 146.6253 151.3947

``` r
predict(fit, new, interval = "prediction")
```

         fit      lwr      upr
    1 149.01 107.5323 190.4877

The **confidence interval** is about the average of all patients aged 55: where
is the population line? The **prediction interval** is about the next single
patient of 55, who has her own error on top of our doubt about the line.

``` r
ages <- data.frame(age = 29:77)
band <- cbind(ages, predict(fit, ages, interval = "prediction"))
ggplot(heart, aes(age)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), data = band,
              fill = "#0f7981", alpha = 0.15) +
  geom_point(aes(y = thalach), alpha = 0.4) +
  geom_smooth(aes(y = thalach), method = "lm",
              colour = "#8a4b00", fill = "#8a4b00") +
  labs(x = "Age (years)", y = "Highest heart rate (beats/min)")
```

<figure id="fig-bands">
<img src="figures/fig-bands-1.svg" alt="Scatter plot with the fitted line. A narrow dark band hugs the line, widening a little at both ends. A much wider pale band contains nearly all the points." loading="lazy">
<figcaption>Figure 8: The narrow band is the 95% confidence interval for the line, the wide band the 95% prediction interval for a new patient.</figcaption>
</figure>

At 55 the line is pinned down to within a few beats. The patient is not: anything
from about 108 to 190 is unremarkable. More patients would narrow the first band
towards nothing and leave the second much as it is. And since the errors are not
normal, check where the misses fall.

``` r
p <- suppressWarnings(predict(fit, interval = "prediction"))
c(below = sum(heart$thalach < p[, "lwr"]),
  above = sum(heart$thalach > p[, "upr"]))
```

    below above 
       12     1 

(The warning we silenced says these are intervals for new patients, tried on old
ones.) About
96%
fall inside, as advertised, but nearly all the rest fall below.

## Where the line stops

Two temptations remain.

The first is to read a cause. Age and heart rate move together, and so do
`oldpeak` and heart rate. Neither shows that one produces the other. A third
thing may move both, the arrow may point the other way (a sick heart can end the
test early), and holding three variables constant holds nothing else constant.

The second is to leave the data. Our patients are 29 to
77 years old. The line will cheerfully tell you about a
five-year-old, and it says that the heart rate reaches zero at about age
200. It knows nothing about anyone outside
the range it was fitted to.

## What we tell the doctor

> Among our 303 patients, older ones reach a lower highest heart rate:
> about one beat per minute less per year of age (95% interval
> 0.7 to 1.3), and about
> 0.8 when we compare patients alike in sex, exercise
> angina and disease. Age alone explains little:
> for 30% of patients the line is off by more than 20 beats. Patients
> here fall well short of 220 minus age.

The doctor nods, and looks at the treadmill. "Fine. But I do not treat heart
rates. I want a yes or a no. Does *this* patient have the disease?"

A line predicts a number, and it is happy to predict 1.3 or \(-0.2\) of a
diagnosis. Yes or no needs a different curve, and that is
[Predicting Yes or No](/lectures/biostat-ukrida/12-glm/).

## Where the best line comes from

We want the \(b_0\) and \(b_1\) that make this sum as small as possible:

$$S(b_0, b_1) = \sum_{i=1}^n (y_i - b_0 - b_1 x_i)^2$$

**Step 1.** At the minimum, both partial derivatives are zero (a partial
derivative changes one unknown and holds the other still). For \(b_0\):

$$\frac{\partial S}{\partial b_0} = -2 \sum (y_i - b_0 - b_1 x_i) = 0$$

so \(\sum y_i - n b_0 - b_1 \sum x_i = 0\). Divide by \(n\):

$$b_0 = \bar{y} - b_1 \bar{x}$$

The best line passes through the point of means.

**Step 2.** Put this \(b_0\) back into \(S\), which leaves one unknown:

$$S(b_1) = \sum \big( (y_i - \bar{y}) - b_1 (x_i - \bar{x}) \big)^2$$

**Step 3.** Differentiate with respect to \(b_1\) and set to zero:

$$-2 \sum (x_i - \bar{x}) \big( (y_i - \bar{y}) - b_1 (x_i - \bar{x}) \big) = 0$$

**Step 4.** Split the sum and solve. This needs ages that are not all equal.

$$b_1 = \frac{\sum (x_i - \bar{x})(y_i - \bar{y})}{\sum (x_i - \bar{x})^2}
= \frac{s_{xy}}{s_x^2}$$

It is one sum divided by another, not a sum of fractions. Dividing top and bottom
by \(n - 1\) gives covariance over variance.

**Step 5.** A zero derivative could also be a maximum. It is not: \(S(b_1)\) is a
parabola in \(b_1\) whose squared term, \(b_1^2 \sum (x_i - \bar{x})^2\), is
positive, so it opens upwards, as <a href="#fig-valley" class="quarto-xref">Figure 4</a> showed.

With more predictors there is one such equation per coefficient, solved together
with matrices. There is also a second road to the same line. If the errors are
independent and normal with variance \(\sigma^2\), the log-likelihood of the data
is

$$\ell = -\frac{n}{2} \ln(2 \pi \sigma^2) - \frac{S(\beta_0, \beta_1)}{2 \sigma^2}$$

Making it as large as possible over the \(\beta\)'s means making \(S\) as small as
possible: **maximum likelihood** and least squares agree. They differ slightly on
the spread, where likelihood divides \(S\) by \(n\) and `lm()` reports the square
root of \(S/(n-2)\), a correction in the spirit of Bessel's.
