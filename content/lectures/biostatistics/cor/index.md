---
title: Drawing the Line
description: >-
  Older patients in the folder reach a lower highest heart rate. Saying how
  much, how sure we are, and what to expect for the next patient takes a
  correlation, a straight line, and some care about what neither of them can
  tell.
date: 2020-12-03T00:00:00.000Z
weight: 80
tags:
  - correlation
  - regression
  - r
math: true
aliases:
  - /lectures/biostat-ukrida/10-cor/
  - /lectures/biostat-ukrida/10-cor/slide/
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

Each patient in [the folder](/lectures/biostatistics/intro/) did such an
exercise test. Age is not a group. It is a number, and so is the highest heart
rate, and we want to know how one goes with the other.

## The cloud leans

One dot for each patient: age across, highest heart rate up.

<figure id="fig-cloud">
<img src="figures/fig-cloud-1.svg" alt="Scatter plot of highest heart rate against age. The points form a wide cloud that falls from upper left to lower right. Dashed lines at age 54 and heart rate 150 cut it into four quarters, with more points in the upper left and lower right." loading="lazy">
<figcaption>Figure 1: All 303 patients. Dashed lines mark the two averages.</figcaption>
</figure>

The cloud in <a href="#fig-cloud" class="quarto-xref">Figure 1</a> leans: high on the left, low on the right. The dashed
lines cut it into quarters: 190 patients are younger than average with a
faster heart, or older with a slower one. So
"older means slower" is a tendency, false for plenty of pairs of patients. And
"it leans" does not tell the doctor how much.

{{% lectures/code %}}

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

``` r
library(ggplot2)
ggplot(heart, aes(age, thalach)) +
  geom_point(alpha = 0.6) +
  geom_vline(xintercept = mean(heart$age), linetype = "dashed") +
  geom_hline(yintercept = mean(heart$thalach),
             linetype = "dashed") +
  labs(x = "Age (years)", y = "Highest heart rate")
```

{{% /lectures/code %}}

## Deviations, now in pairs

A patient's **deviation** is the distance from the average: below zero under it,
above zero over it. Now everybody has two, one for age and one for heart rate.
Multiply them. An old patient with a slow heart, or a young one with a fast
heart, gives a number below zero. The other two kinds give a number above zero.
The total of all these products tells which way the cloud leans.

{{% lectures/walkthrough id="1" %}}
Do age and heart rate of five patients pull in opposite directions?
<!--slot-->

1.  Find the five averages.

    age 50.8, heart rate 170

2.  Multiply each patient's two deviations.

    +12.2 × −20.0 = −244.0  
    −13.8 × +17.0 = −234.6  
    −9.8 × +2.0 = −19.6  
    +5.2 × +8.0 = +41.6  
    +6.2 × −7.0 = −43.4

3.  Add them, and share the total among 4, one fewer than the patients.

    −500 / 4 =
    −125

{{% lectures/result %}}

Below zero: among these five, older goes with a slower heart. This average
product is called the **covariance**.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$s_{xy} = \frac{1}{n-1} \sum_{i=1}^n (x_i - \bar{x})(y_i - \bar{y})$$

\(x_i\) is the age of one patient and \(y_i\) the heart rate, \(\bar{x}\) and
\(\bar{y}\) are their averages, \(n\) is the number of patients, and \(\sum\)
means "add them all up". The covariance of a variable with itself is its
variance.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
five <- heart[1:5, c("age", "thalach")]
years <- five$age - mean(five$age)
beats <- five$thalach - mean(five$thalach)
data.frame(five, years, beats, product = years * beats)
```

      age thalach years beats product
    1  63     150  12.2   -20  -244.0
    2  37     187 -13.8    17  -234.6
    3  41     172  -9.8     2   -19.6
    4  56     178   5.2     8    41.6
    5  57     163   6.2    -7   -43.4

``` r
sum(years * beats) / (5 - 1)
```

    [1] -125

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

For all 303 patients it is
−82.9, in "years times beats per minute".
Count age in months and it becomes
−995, without a single heart noticing. A
covariance cannot say whether a lean is strong.

{{% lectures/code %}}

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

{{% /lectures/code %}}

## Take the units away

Each measure has its own yardstick, the
**standard deviation**: the typical distance of a patient from the average. For
age it is 9.1 years, for heart rate
22.9 beats. Measure in such steps and the units cancel.

In short, divide the covariance by both yardsticks:
−82.9 / (9.1 ×
22.9) = −0.40, in years or in months. This is
**Pearson's correlation coefficient**, written r. It runs from −1 to 1. At either
end, all dots sit exactly on a straight line. At 0 there is no straight-line lean.

<figure id="fig-scale">
<img src="figures/fig-scale-1.svg" alt="Three small clouds of dots side by side. With r of 0 the cloud is round and shows no direction. With r of minus 0.4 it falls gently from left to right. With r of minus 0.9 the dots crowd along a falling line." loading="lazy">
<figcaption>Figure 2: Made-up dots with three strengths of lean. Ours is the middle one.</figcaption>
</figure>

Ours, in <a href="#fig-scale" class="quarto-xref">Figure 2</a>, is a weak to moderate downward lean. It says how closely
the dots keep to *some* straight line, not how steep that line is.

{{% lectures/code %}}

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

``` r
set.seed(1)
x <- scale(rnorm(150))[, 1]
noise <- scale(resid(lm(rnorm(150) ~ x)))[, 1]
wanted <- c(0, -0.4, -0.9)
made_up <- do.call(rbind, lapply(wanted, function(w) {
  data.frame(lean = w, x = x, y = w * x + sqrt(1 - w^2) * noise)
}))
made_up$lean <- factor(made_up$lean, levels = wanted,
  labels = paste0("r = ", c("0", "\u22120.4", "\u22120.9")))
ggplot(made_up, aes(x, y)) +
  geom_point(size = 0.8, alpha = 0.7) +
  facet_wrap(~lean) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank(),
        panel.border = element_rect(fill = NA, colour = "#dadbdb"))
```

{{% /lectures/code %}}

## Could chance have tilted it?

Our patients are a sample. Perhaps among all patients like them age and heart
rate are unrelated, and we lean by luck. So write the heart rates on cards,
shuffle, and deal one to each patient. Any lean left is pure luck.

In 10,000 such deals, the most lopsided reached
0.21, up or down. Ours is 0.40.

The usual test agrees: with no straight-line link at all, a lean this strong
would turn up in far fewer than 1 study in 1,000 (p below 0.001). Plausible
values for all such patients run from −0.49 to
−0.30 (a 95% confidence interval).

The test takes for granted independent patients, a roughly straight trend and a
bell-shaped cloud. The last does not quite hold, which hardly matters here.

{{% lectures/code %}}

``` r
set.seed(1)
shuffled <- replicate(10000,
                      cor(heart$age, sample(heart$thalach)))
max(abs(shuffled))
```

    [1] 0.2142042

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

{{% /lectures/code %}}

## One number, four stories

The statistician Francis Anscombe made up four small sets of data as a warning.
All four have a correlation of 0.82.

<figure id="fig-anscombe">
<img src="figures/fig-anscombe-1.svg" alt="Four scatter plots with the same rising straight line. The first is an ordinary noisy trend, the second a smooth curve, the third a perfect line with one point far above it, and the fourth a vertical column of points plus a single point far to the right." loading="lazy">
<figcaption>Figure 3: Anscombe’s four made-up data sets. All have r close to 0.82 and almost the same fitted line.</figcaption>
</figure>

In <a href="#fig-anscombe" class="quarto-xref">Figure 3</a>, only the first set is what you imagine. The second is a curve.
In the third, one point spoils a perfect line. In the fourth, one point makes the
whole correlation.

{{% lectures/takeaway %}}

Plot the data before you believe a correlation.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
sapply(1:4, function(i) cor(anscombe[, i], anscombe[, i + 4]))
```

    [1] 0.8164205 0.8162365 0.8162867 0.8165214

``` r
titles <- c("A noisy trend", "A curve",
            "One odd point", "One point does it all")
quartet <- data.frame(
  set = factor(rep(titles, each = 11), levels = titles),
  x = unlist(anscombe[, 1:4]),
  y = unlist(anscombe[, 5:8])
)
ggplot(quartet, aes(x, y)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, colour = "#8a4b00") +
  facet_wrap(~set, ncol = 2) +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## When order is enough

The doctor now asks about the heart's electrical trace (the ECG). During
exercise it can dip below its level at rest, called ST depression. Do deeper dips
go with a lower highest heart rate? 99 patients have a
dip of exactly 0, and a few reach far out, as <a href="#fig-oldpeak" class="quarto-xref">Figure 4</a> shows.

<figure id="fig-oldpeak">
<img src="figures/fig-oldpeak-1.svg" alt="Scatter plot of highest heart rate against ST depression. A tall column of points stands at zero, and the rest spread to the right, thinning out up to a single point at 6.2, drifting downwards." loading="lazy">
<figcaption>Figure 4: Highest heart rate against the dip in the ECG.</figcaption>
</figure>

Pearson's correlation works with distances, so a few far points weigh a lot.
Suppose a tired typist turned the largest dip, 6.2 mm, into
62.

The cure is to keep only the order, as
[When the Bell Curve Breaks](/lectures/biostatistics/nonpar-meandiff/) did: swap
each value for its rank, 1 for the smallest, and correlate the ranks. This is
**Spearman's rho**. The typist's 62 is still just the largest, so nothing moves.

{{% lectures/table %}}
<div class="table-scroll">

| Kind of correlation     | As recorded | With the typo |
|:------------------------|------------:|--------------:|
| Pearson, uses distances |       -0.34 |         -0.12 |
| Spearman, uses ranks    |       -0.43 |         -0.43 |

</div>
<!--slot-->
One wrong number changes only one of them.
{{% /lectures/table %}}

With ranks, plausible values run from −0.52 to
−0.34 (a 95% interval): a deeper dip tends to come
with a lower highest heart rate. This assumes independent patients and speaks of
direction, not of a straight line.

{{% lectures/deeper %}}
For the student: testing r, ranks and Kendall's tau
<!--slot-->

**The formula for r.** With \(s_{xy}\) the covariance and <span class="lc-nowrap">\(s_x\),</span> \(s_y\)
the two standard deviations:

$$r = \frac{s_{xy}}{s_x \, s_y}$$

**The test of r.** The null hypothesis is that the correlation in the
population, <span class="lc-nowrap">\(\rho\),</span> is 0. If it is true, and the assumptions hold, this
follows a t distribution with \(n - 2\) degrees of freedom:

$$t = r \sqrt{\frac{n-2}{1-r^2}}$$

Here it is \(t\) = −7.54 with 301
degrees of freedom. For the exact p-value and interval, the two variables
together should follow a *bivariate normal* distribution. A Shapiro-Wilk test
rejects normality for each variable alone (p =
0.006 for age, and below 0.001 for heart
rate), so ours cannot be exactly that. With this many patients the t test stands
up well. One row of the file appears twice, which we accept as harmless among
303.

**Every pair at once.** A **correlation matrix** is a quick first look before
any model. A covariance matrix does the same with covariances.

{{% lectures/table %}}
<div class="table-scroll">

|            |   Age | Heart rate | ST dip |
|:-----------|------:|-----------:|-------:|
| Age        |  1.00 |      -0.40 |   0.21 |
| Heart rate | -0.40 |       1.00 |  -0.34 |
| ST dip     |  0.21 |      -0.34 |   1.00 |

</div>
<!--slot-->
Pearson's r between each pair.
{{% /lectures/table %}}

**Spearman's rho.** It replaces every value by its rank, with ties sharing the
average rank, and then computes Pearson's correlation of the ranks. We can check
the recipe by ranking the columns ourselves.

The same letter \(\rho\) also stands for the population value of Pearson's
<span class="lc-nowrap">\(r\),</span> a different thing. `cor.test()` gives no interval for Spearman's, so the
interval above comes from the [**bootstrap**](/lectures/statistics/bootstrap/): we resample the patients, as if the
folder were the population, and take the middle 95% of the results.

**Ranks and our first pair.** For age and heart rate, Spearman's rho is
−0.40 too, the same as
Pearson's r to two decimals. No odd value was carrying our first result.

**Kendall's tau** is a second measure built on order. Take two patients. They are
*concordant* if the one with the deeper dip also has the higher heart rate, and
*discordant* if it is the other way round. With \(n_c\) concordant and \(n_d\)
discordant pairs out of <span class="lc-nowrap">\(n_0 = n(n-1)/2\),</span> and ties allowed for,

$$\tau_b = \frac{n_c - n_d}{\sqrt{(n_0 - n_x)(n_0 - n_y)}}$$

where \(n_x\) and \(n_y\) count the pairs tied in each variable.

For the dip and heart rate it is
−0.31. It is on a
different scale from Spearman's rho, so do not compare the two.

None of these measures *agreement*: a thermometer that reads ten degrees high
correlates perfectly with a correct one.

{{% lectures/code %}}

``` r
cor(rank(heart$oldpeak), rank(heart$thalach))
```

    [1] -0.4332405

``` r
cor(heart$oldpeak, heart$thalach, method = "kendall")
```

    [1] -0.3068433

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ggplot(heart, aes(oldpeak, thalach)) +
  geom_point(alpha = 0.6) +
  labs(x = "ST depression (mm)", y = "Highest heart rate")
```

``` r
typo <- heart$oldpeak
typo[which.max(typo)] <- 62
both <- cbind(as_recorded = heart$oldpeak, with_typo = typo)
cor(both, heart$thalach) # Pearson
```

                      [,1]
    as_recorded -0.3441869
    with_typo   -0.1188299

``` r
cor(both, heart$thalach, method = "spearman")
```

                      [,1]
    as_recorded -0.4332405
    with_typo   -0.4332405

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

{{% lectures/then %}}
For the student: testing r, ranks and Kendall's tau
{{% /lectures/then %}}
{{% /lectures/code %}}

## A correlation does not predict

"A seventy-year-old," says the doctor. "What should the heart reach?"

"The correlation is −0.40" has no beats in it. We need a line that turns
an age into a heart rate. Try one, and see how far it misses each patient, up or
down.

<figure id="fig-miss">
<img src="figures/fig-miss-1.svg" alt="Faint dots for all patients and a gently falling line. Eight highlighted patients are each joined to the line by an upright stroke, some from above and some from below." loading="lazy">
<figcaption>Figure 5: One line we might try, and its misses for eight patients.</figcaption>
</figure>

Square each miss, so that above and below cannot cancel, and add them all up.
The smaller the total, the better the line.

The **slope** is how many beats a line moves per year of age. A flat line, slope
0, guesses the average for everybody. Tilt it downwards about the middle, and the total
falls, then climbs again.

<figure id="fig-valley">
<img src="figures/fig-valley-1.svg" alt="A smooth U-shaped curve of total squared miss against slope. It is lowest at a slope of about minus 1 and rises on both sides." loading="lazy">
<figcaption>Figure 6: The total squared miss for every slope. The dashed line marks the best one.</figcaption>
</figure>

The curve in <a href="#fig-valley" class="quarto-xref">Figure 6</a> has one bottom: the **least squares** line.

{{% lectures/deeper %}}
The algebra of the best line and R squared
<!--slot-->

Here \(\hat{y}\) is the predicted heart rate at age <span class="lc-nowrap">\(x\),</span> \(b_1\) the slope and
\(b_0\) the **intercept**:

$$\hat{y} = b_0 + b_1 x$$

We want the \(b_0\) and \(b_1\) that make this sum as small as possible:

$$S(b_0, b_1) = \sum_{i=1}^n (y_i - b_0 - b_1 x_i)^2$$

**Step 1.** At the minimum, both partial derivatives are zero (a partial
derivative changes one unknown and holds the other still). For <span class="lc-nowrap">\(b_0\):</span>

$$\frac{\partial S}{\partial b_0} = -2 \sum (y_i - b_0 - b_1 x_i) = 0$$

so <span class="lc-nowrap">\(\sum y_i - n b_0 - b_1 \sum x_i = 0\).</span> Divide by <span class="lc-nowrap">\(n\):</span>

$$b_0 = \bar{y} - b_1 \bar{x}$$

The best line passes through the point of means.

**Step 2.** Put this \(b_0\) back into <span class="lc-nowrap">\(S\),</span> which leaves one unknown:

$$S(b_1) = \sum \big( (y_i - \bar{y}) - b_1 (x_i - \bar{x}) \big)^2$$

**Step 3.** Differentiate with respect to \(b_1\) and set to zero:

$$-2 \sum (x_i - \bar{x}) \big( (y_i - \bar{y}) - b_1 (x_i - \bar{x}) \big) = 0$$

**Step 4.** Split the sum and solve. This needs ages that are not all equal.

$$b_1 = \frac{\sum (x_i - \bar{x})(y_i - \bar{y})}{\sum (x_i - \bar{x})^2}$$

Dividing top and bottom by \(n - 1\) gives covariance over variance, and since
<span class="lc-nowrap">\(r = s_{xy} / (s_x s_y)\):</span>

$$b_1 = \frac{s_{xy}}{s_x^2} = r \, \frac{s_y}{s_x}$$

**Step 5.** A zero derivative could also be a maximum. It is not: \(S(b_1)\) is a
parabola in \(b_1\) whose squared term, <span class="lc-nowrap">\(b_1^2 \sum (x_i - \bar{x})^2\),</span> is
positive, so it opens upwards, as <a href="#fig-valley" class="quarto-xref">Figure 6</a> showed.

With more predictors there is one such equation per coefficient, solved together
with matrices. In R, `lm()`, for *linear model*, does the sums.

**R squared** compares the squared misses of the line with those of the average:

$$R^2 = 1 - \frac{\sum (y_i - \hat{y}_i)^2}{\sum (y_i - \bar{y})^2}$$

With one predictor, \(R^2\) is <span class="lc-nowrap">\(r^2\).</span> The typical miss around the line is called the
*residual standard error*.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(4) # the same eight every time
shown <- sample(nrow(heart), 8)
tried <- -0.5
heart$guess <- mean(heart$thalach) +
  tried * (heart$age - mean(heart$age))
ggplot(heart, aes(age, thalach)) +
  geom_point(alpha = 0.12) +
  geom_line(aes(y = guess), linewidth = 1) +
  geom_segment(aes(xend = age, yend = guess), data = heart[shown, ],
               colour = "#8a4b00", linewidth = 1.2) +
  geom_point(data = heart[shown, ], colour = "#8a4b00", size = 3) +
  labs(x = "Age (years)", y = "Highest heart rate")
```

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
  scale_y_continuous(labels = function(x) {
    format(x, big.mark = ",", scientific = FALSE)
  }) +
  labs(x = "Slope of the line", y = "Total squared miss")
```

{{% /lectures/code %}}

## What the two numbers say

{{% lectures/keynumber %}}
1.0
<!--slot-->

beat per minute lower, on average, for each extra year of age. Plausible values
run from 0.74 to 1.27 (a 95% interval).

{{% /lectures/keynumber %}}

These are different people measured once, so we have not watched any heart slow
down.

{{% lectures/walkthrough id="2" %}}
What does the line expect of a patient aged 70?
<!--slot-->

1.  Start at the line's height at age 0, the **intercept**.

    204.3

2.  Take off the slope for each of the 70 years.

    204.3 − 1.005 × 70 = 133.9

{{% lectures/result %}}

The line expects about 134 beats per minute at age 70. The 130 on the
treadmill is a little below that.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat{y} = b_0 + b_1 x$$

\(\hat{y}\) is the predicted heart rate at age <span class="lc-nowrap">\(x\),</span> \(b_0\) the intercept and
\(b_1\) the slope, which is negative here.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

We have no newborns, and would not put one on a treadmill. The intercept only
places the line in the cloud. Whether "a little
below" matters depends on how widely patients scatter.

{{% lectures/code %}}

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

{{% /lectures/code %}}

## The rule everybody knows

"We never needed your line," says the doctor. "The highest heart rate is 220
minus age." That rule loses one beat a year, and so does ours. Do they agree?

<figure id="fig-rule">
<img src="figures/fig-rule-1.svg" alt="The scatter plot of heart rate against age with two falling lines that are nearly parallel. The dashed line of the rule runs about 16 beats above the solid fitted line, so most points lie below it." loading="lazy">
<figcaption>Figure 7: Our line (solid) and the rule 220 minus age (dashed).</figcaption>
</figure>

In <a href="#fig-rule" class="quarto-xref">Figure 7</a> ours runs far lower. On average a
patient stays 16 beats short of the rule (95% interval
14 to 18), and only
21% exceed it. This does not show that the rule is
wrong. These patients came with a suspected heart problem, and some may have had
to stop early. Even those without heart disease fall short, by
9 beats. It is a poor expectation for *this*
clinic.

{{% lectures/code %}}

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
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = FALSE, colour = "#8a4b00") +
  geom_abline(intercept = 220, slope = -1, linetype = "dashed",
              linewidth = 0.9) +
  labs(x = "Age (years)", y = "Highest heart rate")
```

{{% /lectures/code %}}

## How much does age explain?

Without age we would guess the average for everyone: the flat line.

The sloping line removes 16% of the total
squared miss. This share is called **R squared**. A typical miss shrinks only
from 22.9 to 21.0 beats, and for
30% of patients the line is off by more
than 20.

{{% lectures/takeaway %}}

A link can be beyond doubt and the prediction for one patient still rough.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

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

{{% /lectures/code %}}

## What the line leaves behind

Each miss is called a **residual**. If a straight line fits, the residuals should
look like noise: no bend, no funnel.

<figure id="fig-resid">
<img src="figures/fig-resid-1.svg" alt="Residuals of the line plotted against age, scattered around a horizontal line at zero with no clear curve or funnel. The points reach further below zero than above it." loading="lazy">
<figcaption>Figure 8: How far each patient lies from the line.</figcaption>
</figure>

In <a href="#fig-resid" class="quarto-xref">Figure 8</a> neither is obvious. But dots reach further down than up, so the
misses are lopsided. With this many patients that hardly troubles the slope. It
matters when we predict one patient.

{{% lectures/deeper %}}
Checking what a straight line assumes
<!--slot-->

The model says \(y_i = \beta_0 + \beta_1 x_i + \varepsilon_i\). The \(\beta\)'s
are the unknown population line and \(\varepsilon_i\) is the unknown error of
patient <span class="lc-nowrap">\(i\).</span> The residual \(e_i = y_i - \hat{y}_i\) is our estimate of it.

To ask more sharply about shape and spread: does adding a curve, age squared,
help? And do the *squared* residuals change with age? The second is the
Breusch-Pagan test, in Koenker's form, short enough to write ourselves.

The curve adds little (p = 0.29), and the
spread shows no clear change with age (p =
0.34). Neither gives a reason to
reject a straight line with even spread, which is not proof that both hold. Now
normality, with a plot that would give a straight diagonal for bell-shaped
residuals.

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Quantile-quantile plot. The points follow the diagonal in the middle but fall below it at the lower end and flatten under it at the upper end, the shape of a skew towards low values." loading="lazy">
<figcaption>Figure 9: Normal quantile plot of the residuals. The lower end bends away from the line.</figcaption>
</figure>

A Shapiro-Wilk test rejects normality (p below 0.001): the long tail points
downwards. How much that matters depends on what you want from the model.

<div class="table-scroll">

| Assumption | If it fails | Here |
|:-----------------------|:-----------------------|:-----------------------|
| Straight line | the slope describes the wrong shape | no sign of a curve |
| Independent patients | standard errors are wrong | one duplicated row |
| Even spread | intervals too wide or too narrow in places | no sign against it |
| Normal errors | prediction intervals are off; the slope's hardly, with many patients | does not hold |

</div>
{{% lectures/code %}}

``` r
ggplot(heart, aes(sample = residual)) +
  geom_qq() +
  geom_qq_line() +
  labs(x = "Expected if bell-shaped", y = "Miss (beats per minute)")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
heart$residual <- resid(fit)
ggplot(heart, aes(age, residual)) +
  geom_point(alpha = 0.6) +
  geom_hline(yintercept = 0) +
  labs(x = "Age (years)", y = "Miss (beats per minute)")
```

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

``` r
shapiro.test(heart$residual)
```

        Shapiro-Wilk normality test

    data:  heart$residual
    W = 0.96181, p-value = 3.824e-07

{{% lectures/then %}}
Checking what a straight line assumes
{{% /lectures/then %}}
{{% /lectures/code %}}

## Holding the others constant

"Older patients are also sicker," says the doctor. "Is it age, or the disease?"

Those with heart disease are on average
4 years
older. So compare like with like: same sex, same diagnosis, same answer on
chest pain during exercise, one year apart in age. A line with several measures
does this at once.

{{% lectures/table %}}
<div class="table-scroll">

| Difference in          | Beats per minute | Plausible range |
|:-----------------------|-----------------:|----------------:|
| One year older         |             -0.8 |    -1.0 to -0.5 |
| Man, not woman         |             +1.5 |     -3.4 to 6.4 |
| Chest pain in exercise |            -11.8 |   -16.9 to -6.7 |
| Heart disease          |            -11.6 |   -16.7 to -6.6 |

</div>
<!--slot-->
Each row compares patients alike in the other three.
{{% /lectures/table %}}

A year of age now goes with 0.8 beats less, not
1.0: part of the first slope came from older patients being more
often ill. For sex, the range runs from a little lower to a good deal higher, so
we cannot tell, which is not the same as no difference. The four measures
together remove 32% of the squared miss.

{{% lectures/deeper %}}
More predictors: F test, one slope or two, and your t test
<!--slot-->

A line can take any number of predictors:

$$\hat{y} = b_0 + b_1 x_1 + b_2 x_2 + \dots + b_k x_k$$

Least squares works as before. A yes-or-no variable enters as 0 or 1. Read each
coefficient as a comparison of patients who differ in that variable and are
alike in the others.

\(R^2\) never falls when you add a variable, even a useless one. To ask whether
the three newcomers are worth it together, compare the two models with an
**F test**.

They are (p below 0.001).

The model gives everybody the same age slope. Let the slope differ by disease
and see.

It fits better (p = 0.016): a year of age
goes with about 1.0 beats less without disease, and
0.4 less with it. We went
looking for that, so treat it as a lead to follow, not a finding.

**The line has met your t test.** A line with only the 0 or 1 of disease as
predictor is the equal-variance t test of
[Do the Sick Differ?](/lectures/biostatistics/par-meandiff/). The slope is the
difference between the two means, and t is the same apart from its sign. With
three or more groups the same model is one-way ANOVA.

One warning for models with many predictors: if two of them nearly repeat each
other, their coefficients become unstable. This is **multicollinearity**, and it
is not our trouble here, where age is only weakly related to the other three.

{{% lectures/code %}}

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

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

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

{{% lectures/then %}}
More predictors: F test, one slope or two, and your t test
{{% /lectures/then %}}
{{% /lectures/code %}}

## For the average, or for one patient?

Ask the line about age 55 and it can mean two things. The *average* ride to work
can be known precisely; how long *your* ride takes this morning cannot.

Where the average of all patients of 55 lies is a **confidence interval**. Where
the next single patient lands is a **prediction interval**, wider, because that
patient brings their own luck.

{{% lectures/table %}}
<div class="table-scroll">

| What we ask about           | Heart rate, 95% range |
|:----------------------------|----------------------:|
| Average of patients aged 55 |            147 to 151 |
| One new patient aged 55     |            108 to 190 |
| One new patient aged 70     |             92 to 176 |

</div>
<!--slot-->
One patient is far less predictable than the average.
{{% /lectures/table %}}
<figure id="fig-bands">
<img src="figures/fig-bands-1.svg" alt="Scatter plot with the fitted line. A narrow dark band hugs the line, widening a little at both ends. A much wider pale band contains nearly all the points." loading="lazy">
<figcaption>Figure 10: Narrow band: the average patient of each age. Wide band: one new patient.</figcaption>
</figure>

More patients would shrink the narrow band in <a href="#fig-bands" class="quarto-xref">Figure 10</a> towards nothing, not
the wide one. The misses are lopsided, so check who falls outside.

About 96%
fall inside the wide band, but of the rest 12
fall below it and only 1 above.

So the 130 on the treadmill is well inside the range for age 70. Inside means
common among patients sent to this clinic. It does not mean a healthy heart.

{{% lectures/code %}}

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

``` r
ages <- data.frame(age = 29:77)
band <- cbind(ages, predict(fit, ages, interval = "prediction"))
ggplot(heart, aes(age)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), data = band,
              fill = "#0f7981", alpha = 0.15) +
  geom_point(aes(y = thalach), alpha = 0.4) +
  geom_smooth(aes(y = thalach), method = "lm",
              colour = "#8a4b00", fill = "#8a4b00") +
  labs(x = "Age (years)", y = "Highest heart rate")
```

``` r
# R warns that these are the patients we fitted on; we know
p <- suppressWarnings(predict(fit, interval = "prediction"))
c(below = sum(heart$thalach < p[, "lwr"]),
  above = sum(heart$thalach > p[, "upr"]))
```

    below above 
       12     1 

{{% /lectures/code %}}

## Where the line stops

One temptation is to read a cause. Neither age and heart rate,
nor the ECG dip and heart rate, show that one produces the other. A sick heart
might deepen the dip and also end the test early. Holding three things constant
holds nothing else constant.

Another is to leave the data. Our patients are 29 to
77 years old. The line will cheerfully tell you about a
five-year-old, and it says the heart rate reaches zero at about age
200.

## What we tell the doctor

> Among our 303 patients, older ones reach a lower highest heart rate:
> about one beat per minute less for each year of age (95% interval
> 0.7 to 1.3), and about
> 0.8 when we compare patients alike in sex, heart
> disease and chest pain during exercise. Age alone explains little: for
> 30% of patients the line is off by more
> than 20 beats. Patients here fall well short of 220 minus age.

The doctor nods, and looks at the treadmill. "Fine. But I do not treat heart
rates. I want a yes or a no. Does *this* patient have the disease?"

A line predicts a number, and it is happy to predict more than one whole
diagnosis, or less than none. Yes or no needs a different curve, and that is
[Predicting Yes or No](/lectures/biostatistics/glm/).
