---
title: It Depends on Whom You Ask
description: >-
  Students who report more stress report more symptoms of depression, but not
  all of them by the same amount. Whether poor sleep changes that, and whether
  the answer survives measuring it another way.
date: 2023-07-22T00:00:00.000Z
weight: 40
tags:
  - psychology
  - regression
  - r
math: true
aliases:
  - /lectures/stats-in-psych/regression/
  - /lectures/stats-in-psych/regression/slide/
params:
  kind: lecture
---


"Stress makes people depressed," says the doctor, a senior physician at the
heart clinic where you look after the numbers.

The psychologist, the newest of the team, puts down the coffee. "All people equally?"

Our patients answered no questions about stress, so we try both sentences on
students, with three questionnaires. Each adds up several answers into one
**score**, as described in
[You Cannot Weigh Sadness](/lectures/psychological-statistics/constructs/), and
a higher score means more trouble.

{{% lectures/table %}}
<div class="table-scroll">

| Score | Asks about | Runs from |
|:-----------------------|:-----------------------|:-----------------------|
| PHQ-9, nine questions | symptoms of depression | 0 to 27 |
| Stress, 14 questions | how stressful life has felt | 0 to 56 |
| Insomnia Severity Index (ISI), seven questions | poor sleep | 0 to 28 |

</div>
<!--slot-->
Three scores. None of them is a diagnosis.
{{% /lectures/table %}}

A line drawn through the students' scores has a **slope**, which is how many
points higher the depression score is for each further point of stress.
[Drawing the Line](/lectures/biostatistics/cor/) shows how a line is fitted.
The psychologist wants to know whether that slope is the same for everyone.

## What the students answered

The 3,188 students at a medical university in China who answered online
in 2021 filled in all three.[^1] Impossible ages and careless answers are
already thrown out. Students who report more stress tend to report more
symptoms of depression. The two scores have a **correlation** of
0.65, on a scale where 0 means no
straight-line link and 1 a perfect one, so the tendency is strong.

It does not show that stress *makes* anybody anything. Each student answered
once, in one sitting. Stress may feed low mood, low mood may make everything
feel stressful, or a third thing may feed both. The doctor's sentence therefore
has to shrink to this one. Students who report more stress also report more
symptoms of depression.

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

## Whoever goes first takes the shared part

To see whether sleep has a say, we add what we know in **blocks**, first age and
sex, then stress, which the doctor named, then insomnia. At each step we ask how
much more of the differences between students' depression scores the model
accounts for.
This share is called **R squared**, and the method **hierarchical
regression**.

Age and sex account for almost nothing, 0.2%.
Adding stress takes the share to 42%, and adding insomnia to
55%. Now let insomnia go in before stress.

<figure id="fig-order">
<img src="figures/fig-order-1.svg" alt="Two stacked bars of equal length, about 55% each. With stress first, stress gets 42% and sleep 13%. With sleep first, sleep gets 41% and stress only 14%." loading="lazy">
<figcaption>Figure 1: The same total, shared out in two ways. Age and sex go in first both times and add too little to see.</figcaption>
</figure>

In <a href="#fig-order" class="quarto-xref">Figure 1</a> the final model is the same and the credit is shared out
differently. Stress and poor sleep go together, so part of what they account
for is shared, and whoever goes first gets it. The order is a decision, made
before the analysis for a reason you can state.

Neither gain is a fluke of chance. The test that says so takes for granted
students who answered independently, straight-line links, and misses that
scatter evenly, in a bell shape. The last two are shaky here. Put on a common
scale, stress and insomnia weigh about the same.

{{% lectures/deeper %}}
Testing the blocks, weighing stress against sleep, and overlap
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Block added | Removed |     F |        p |
|:------------|--------:|------:|---------:|
| Age and sex |      71 |     6 |    0.002 |
| Stress      |  16,928 | 2,988 | \< 0.001 |
| Insomnia    |   5,215 |   920 | \< 0.001 |

</div>
<!--slot-->
The F test of each block.
{{% /lectures/table %}}

Hierarchical regression has nothing to do with *hierarchical models* for
patients grouped under therapists, which are in
[Patients Belong to Therapists](/lectures/psychological-statistics/mixed/).

What a model leaves unexplained is measured by adding up its squared misses over
all students. Before any predictor this is
40,248; "Removed" is how much each block
takes off. The **F test** of a block asks: if the true coefficients of these
newcomers were all zero, how often would chance alone remove this much or more?
For age and sex, about 2 times in
1,000; for the other two, practically never. (When several models are compared
at once, every F is measured against the noise left by the largest one.) The
change in \(R^2\) from step to step is written <span class="lc-nowrap">\(\Delta R^2\).</span> (In the printout,
`Res.Df` counts the students minus the coefficients.)

**The order.** It cannot be read from the computer output. It is a decision
about the question, and it should be written down before the analysis.

**Which counts more?** A point of stress and a point of insomnia are different
coins. A common exchange rate is the **standard deviation** (SD), the usual
distance of a student from the average. Subtract the mean from each score,
divide by the SD, and fit again.

{{% lectures/table %}}
<div class="table-scroll">

| Predictor   | Per point or year | Per SD |
|:------------|------------------:|-------:|
| Age (years) |            -0.047 | -0.027 |
| Male        |            -0.054 | -0.015 |
| Stress      |             0.187 |  0.431 |
| Insomnia    |             0.438 |  0.421 |

</div>
<!--slot-->
Coefficients in points of the depression score, and standardised. Male compares with female.
{{% /lectures/table %}}

The numbers in the last column are **standardised coefficients**: students one
SD higher in stress, alike in the rest, score
0.43 SD higher in depression score. For
insomnia it is 0.42. (Male is not divided by
an SD: that row is in SDs of the depression score, male against female.)

A standardised coefficient lets you compare predictors *within one sample and
one model*. It does not travel well. The SD of age here is only
2 years, so "one SD of age" would be something else in a
general clinic. Another sample with a wider range of stress gets another number
for the same slope in points. And a larger one does not show that changing that
thing would help more.

**Overlap.** Predictors that go together, such as stress, insomnia and anxiety,
widen the uncertainty of each other's slopes. This is **collinearity**. The
**variance inflation factor** says by how much. For stress, with age, sex,
insomnia and the anxiety score in the model, it is
1.7,
which is modest.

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
{{% /lectures/deeper %}}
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

``` r
library(ggplot2)
bars <- data.frame(row = c(2, 2, 1, 1),
  part = c("Stress", "Sleep", "Sleep", "Stress"),
  share = 100 * c(diff(r2), diff(r2_other)))
bars$end <- 100 * r2[1] + ave(bars$share, bars$row, FUN = cumsum)
bars$start <- bars$end - bars$share
bars$label <- sprintf("%s\n%.0f%%", bars$part, bars$share)
ggplot(bars) +
  geom_rect(aes(xmin = start, xmax = end, ymin = row - 0.4,
                ymax = row + 0.4, fill = part),
            colour = "white") +
  geom_text(aes((start + end) / 2, row, label = label),
            colour = "white", lineheight = 0.95) +
  scale_fill_manual(values = c(Stress = "#0f7981",
                               Sleep = "#8a4b00"),
                    guide = "none") +
  scale_y_continuous(breaks = c(2, 1),
                     labels = c("Stress\nfirst", "Sleep\nfirst")) +
  labs(x = "Share accounted for (%)", y = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% lectures/then %}}
Testing the blocks, weighing stress against sleep, and overlap
{{% /lectures/then %}}
{{% /lectures/code %}}

## Cut the sleepers in two

The psychologist's question comes next, whether the same stress goes with a
bigger rise among people who sleep badly. The quickest way to look is to cut the
students at the **median** insomnia score, the one in the middle, and give each
half its own stress slope.

Per point of stress, the depression score is
0.16 points higher among the better
sleepers and
0.32 among
the worse ones, which is twice as steep. The label "worse" promises more than
it holds.

<figure id="fig-cut">
<img src="figures/fig-cut-1.svg" alt="Bar chart of insomnia scores. A tall bar at 0 and most students below 7, with a thin tail to 28. Scores 0 to 2 are one colour, labelled better, and 3 and above another, labelled worse. A dashed line at 10 stands far to the right of the cut." loading="lazy">
<figcaption>Figure 2: Insomnia scores of the students. The cut at the middle score calls everybody from 3 upwards a worse sleeper.</figcaption>
</figure>

The middle score is only 2, out of 28. A study of
people from the community found that a score of 10 best picked out those with
insomnia.[^2] In our "worse" group,
87% score below that
(<a href="#fig-cut" class="quarto-xref">Figure 2</a>).

The cut also treats a 3 and a 25 alike, and a 2 and a 3 as opposites. It throws
so much away that the two halves account for
51% of the differences, *less* than the
55% we had with one slope for everybody. A review of this
habit concluded that it is rarely defensible and often misleads.[^3]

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

``` r
counts <- as.data.frame(table(isi = mind$isi))
counts$isi <- as.numeric(as.character(counts$isi))
counts$sleep <- ifelse(counts$isi > median(mind$isi),
                       "worse", "better")
ggplot(counts, aes(isi, Freq, fill = sleep)) +
  geom_col(colour = NA, width = 0.85) +
  geom_vline(xintercept = 9.5, linetype = "dashed") +
  annotate("text", x = 10.3, y = Inf, hjust = 0, vjust = 1.3,
           label = "10 or more:\nthe score that\npicks out insomnia") +
  scale_fill_manual(
    values = c(better = "#0f7981", worse = "#8a4b00"),
    labels = c(better = "\"better\": 0 to 2",
               worse = "\"worse\": 3 to 28")) +
  labs(x = "Insomnia score", y = "Students", fill = NULL)
```

{{% /lectures/code %}}

## A dial instead of a cut

So keep insomnia as a number. Picture the depression score climbing a ramp as
stress rises, and insomnia as a dial that sets how steep the ramp is. Each click, one point of
insomnia score, tilts the ramp by the same small amount. That is
**moderation**. The model gets one extra ingredient, stress multiplied by
insomnia, and the size of each click is called the **interaction**.

{{% lectures/walkthrough id="1" %}}
How steep is the stress slope at an insomnia score of 10?
<!--slot-->

1.  With no insomnia complaint, score 0, each point of stress goes with this many
    points of depression score.

    0.16

2.  Each point of insomnia adds a little to that slope.

    0.011

3.  Ten points of insomnia add ten times as much.

    10 × 0.011 = 0.11

4.  Put the two together.

    0.16 + 0.11 = 0.27

{{% lectures/result %}}

At an insomnia score of 10, each point of stress goes with
0.27 points more
depression score, against 0.16 with no
complaint.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\begin{aligned}
\text{PHQ-9} = {}& b_0 + \dots \\
&{}+ b_1\,\text{stress} + b_2\,\text{ISI} \\
&{}+ b_3\,\text{stress} \times \text{ISI}
\end{aligned}$$

The dots stand for age and sex. The slope of stress is
<span class="lc-nowrap">\(b_1 + b_3\,\text{ISI}\),</span> and \(b_3\) is the interaction.

{{% /lectures/formula %}}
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
{{% /lectures/walkthrough %}}

So "the slope of stress" needs a dial setting. We
may also move the dial's zero to the average student, which is called
**centring**. The slope of stress then reads
0.19,
and it is the same model.

{{% lectures/deeper %}}
Move the zero: what centring changes
<!--slot-->

The model has three lines to read, and each has a condition.

{{% lectures/table %}}
<div class="table-scroll">

| Term                  | Read it               | Coefficient |
|:----------------------|:----------------------|------------:|
| Stress                | at insomnia 0         |       0.160 |
| Insomnia              | at stress 0           |       0.161 |
| Stress times insomnia | per point of insomnia |      0.0113 |

</div>
<!--slot-->
The model with the product, before centring.
{{% /lectures/table %}}

A stress score of exactly 0 is rare, yet the insomnia row speaks about such a
student. Coefficients of predictors inside a product are read where the other one
is zero. So we may move zero to a place we care about, such as the average. It is
like measuring height from the street instead of from sea level.

After centring, the interaction is still
0.0113, and so are all the predictions,
apart from rounding in the far decimals. The coefficient of stress moved from
0.160 to
0.193, because it now speaks about a student
with average insomnia (score 2.9). Insomnia moved
from 0.161 to
0.369, now at average stress. The constant moved
too. It is still the prediction for a woman aged 0, since we did not centre age,
so ignore it.

The arithmetic can also be read the other way round: the slope of insomnia grows
with stress by the same amount. The data do not say which of the two is the
"moderator". Our question does.

For the simple slopes below, zero is moved to 0, 5 and 10 in turn. A common
habit takes the average insomnia and one standard deviation either side. Here
the average minus one SD is
−0.5, a score nobody can
have.

The product also became far less correlated with stress
(0.20 instead of
0.63). That does not
improve the model, which is the same model. Centring changes where you read it.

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
{{% /lectures/deeper %}}

## Three nights, three slopes

To show an interaction, draw the slope of stress at a few chosen amounts of
insomnia, the **simple slopes**. We choose 0 (no complaint), 5 and 10.

<figure id="fig-slopes">
<img src="figures/fig-slopes-1.svg" alt="Three rising straight lines of expected depression score against stress from 4 to 32. The long-dashed line for insomnia score 10 is highest and steepest, the short-dashed line for 5 is in the middle, and the solid line for 0 is lowest and flattest." loading="lazy">
<figcaption>Figure 3: Expected depression score of students (female, average age) by stress, at three insomnia scores. The bands show plausible values (95% confidence intervals).</figcaption>
</figure>

The lines in <a href="#fig-slopes" class="quarto-xref">Figure 3</a> open like a fan. Calling the interaction
"significant" would not say how wide the fan is.

Take two students 8 stress points apart, a typical
step from the average (one **standard deviation**). With no insomnia complaint, their expected
depression scores differ by 1.3 points. At an insomnia
score of 10, they differ by 2.2.

{{% lectures/keynumber %}}
0.9%
<!--slot-->

of the differences in depression score between students is all that letting the
slope tilt adds to the account.

{{% /lectures/keynumber %}}

This model estimates the tilt precisely, and finds it small. Its size also
depends on how we count, which is easy to see with money.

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
new <- expand.grid(stress = 4:32, isi = c(0, 5, 10),
                   age = mean(mind$age), sex = "female")
new <- cbind(new, predict(m4, new, interval = "confidence"))
new$sleep <- factor(new$isi)
colours <- c("#0f7981", "#8a4b00", "#161c26")
ggplot(new, aes(stress, fit, colour = sleep, linetype = sleep)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr, fill = sleep),
              alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = colours) +
  scale_fill_manual(values = colours) +
  labs(x = "Stress score", y = "Expected depression score",
       colour = "Insomnia score", linetype = "Insomnia score",
       fill = "Insomnia score")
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

Think of two rents, one raised from 100 to 200 and one from 500 to 800. The
second rose more in money and the first rose more in per cent, and both answers
are right.

Now put the model away. Sort the students into three groups by stress and three
by insomnia, and take the mean depression score in each of the nine corners.

{{% lectures/walkthrough id="2" %}}
Does stress go with a bigger rise among poor sleepers?
<!--slot-->

1.  At insomnia score 0, the mean depression score goes from the lowest stress group
    (14 or less) to the highest (23 or more).

    from 0.61 to 2.87

2.  The same for an insomnia score of 8 or more.

    from 5.23 to 9.44

3.  To count in points, subtract. The poor sleepers rise more.

    no complaint: 2.87 − 0.61 = 2.3

    8 or more: 9.44 − 5.23 = 4.2

4.  To count in ratios, divide. The poor sleepers rise less.

    no complaint: 2.87 / 0.61 = 4.7 times

    8 or more: 9.44 / 5.23 = 1.8 times

{{% lectures/result %}}

In points the gap between low and high stress grows with insomnia. As a ratio it
shrinks.

{{% /lectures/result %}}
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

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-scale" class="quarto-xref">Figure 4</a> draws all nine means twice, on the right on a **logarithm** scale,
where equal ratios take equal steps. (One corner holds only
13 students.)

<figure id="fig-scale">
<img src="figures/fig-scale-1.svg" alt="Two panels, each with three rising lines, one for each insomnia group, over three stress groups. The means are written at the points. In points the lines spread apart as stress rises. On the logarithm scale the same lines draw closer together." loading="lazy">
<figcaption>Figure 4: The same nine means of students. In points the lines spread apart as stress rises; on a ratio scale they draw together.</figcaption>
</figure>

For a depression score it is not obvious which of the two ways of counting is
right, because the score is no kitchen scale.
27% of these students score 0, the floor, and a
long tail reaches up. Adding up answers does not promise that the step from 1 to
2 points is as large as the step from 15 to 16. An interaction that appears or
vanishes when the outcome is measured another way is called **removable**, and a
floor is a place to expect it.[^4] Straight-line models on such scores can
even produce interactions that are not there.[^5]

{{% lectures/code %}}

``` r
long <- as.data.frame(as.table(cells))
both <- rbind(
  data.frame(long, value = long$Freq, scale = "In points"),
  data.frame(long, value = log(long$Freq), scale = "In ratios"))
both$scale <- factor(both$scale, c("In points", "In ratios"))
ggplot(both, aes(stress, value, group = isi, colour = isi,
                 linetype = isi, shape = isi)) +
  geom_line() +
  geom_point(size = 2.5) +
  geom_text(aes(label = sprintf("%.1f", Freq),
                vjust = ifelse(isi == "0", 1.8, -0.8)),
            show.legend = FALSE) +
  facet_wrap(~scale, scales = "free_y") +
  scale_x_discrete(labels = c("14 or\nless", "15 to\n22",
                              "23 or\nmore")) +
  scale_colour_manual(values = colours) +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  labs(x = "Stress score", y = "Mean depression score",
       colour = "Insomnia", linetype = "Insomnia",
       shape = "Insomnia") +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## Four ways of asking

We therefore fit the question in four ways and see whether the tilt survives.

{{% lectures/table %}}
<div class="table-scroll">

| How we fit it             | With more insomnia, the stress slope is |
|:--------------------------|:----------------------------------------|
| Straight lines, in points | Steeper                                 |
| Curves allowed, in points | Steeper, but far less; maybe not at all |
| Logarithm of the score    | Flatter                                 |
| A count model, in ratios  | Flatter                                 |

</div>
<!--slot-->
One question, four fair ways to ask it.
{{% /lectures/table %}}

When stress and insomnia may each bend, the interaction falls to less than
half, and the model fits better. A good part of the fan was curve, because a
product of two things that go together can soak up a bend. The last two fits
count in ratios, and there the tilt changes direction. The scatter is also
uneven, with a typical miss that grows from about 1.3 to
3.3 points as predictions rise.
[Allowing for that](/lectures/statistics/diagnostics/) widens the doubt about the straight-line result, but it stays above zero.

A clinic reads points, so we lead with points and say that we did. The other scale is not wrong for that.

{{% lectures/deeper %}}
The four fits and the robust errors, in numbers
<!--slot-->

The first change lets stress and insomnia each bend, by adding their squares. The
second takes the logarithm of the score plus 1. The third is a **quasi-Poisson**
model, which works on ratios and lets the scatter be wider than a Poisson count
would have ([the family of models](/lectures/biostatistics/glm/)); here the
variance is 1.8 times that of a
Poisson count.

{{% lectures/table %}}
<div class="table-scroll">

| Version             | Interaction | t value |
|:--------------------|------------:|--------:|
| Points              |      0.0113 |     7.9 |
| Points, with curves |      0.0050 |     2.3 |
| Logarithm           |     -0.0030 |    -8.2 |
| Quasi-Poisson       |     -0.0048 |   -14.0 |

</div>
<!--slot-->
The scales differ, so compare signs and t values, not the interactions themselves.
{{% /lectures/table %}}

The t value is the estimate divided by its standard error. **Robust standard
errors** (the version called HC3) do without the assumption of even scatter and
take a few lines of code.

{{% lectures/table %}}
<div class="table-scroll">

| In points      | Interaction | Robust 95% interval |
|:---------------|------------:|--------------------:|
| Straight lines |      0.0113 |    0.0074 to 0.0152 |
| With curves    |      0.0050 |   -0.0009 to 0.0109 |

</div>
<!--slot-->
Plausible values of the interaction in points.
{{% /lectures/table %}}

The curved model accounts for 0.573 of
the differences against 0.561 for the
straight one.

One more worry comes from knowing the questionnaire. The third question of the
PHQ-9 asks about sleep, so insomnia sits partly inside the outcome. Without that
question, the interaction in points is
0.0108 against
0.0113: much the same.

{{% lectures/code %}}

``` r
mind$phq_no_sleep <- mind$phq - mind$phq3
no_sleep <- update(m4, phq_no_sleep ~ .)
signif(coef(summary(no_sleep))["stress:isi", ], 3)
```

      Estimate Std. Error    t value   Pr(>|t|) 
      1.08e-02   1.30e-03   8.32e+00   1.26e-16 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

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

{{% lectures/then %}}
The four fits and the robust errors, in numbers
{{% /lectures/then %}}
{{% /lectures/code %}}

## Holding anxiety still

"Control for anxiety," says the doctor. The anxiety score (GAD-7, seven
questions) has a correlation of 0.76
with the depression score.

With anxiety held still, the slope of stress (in the model without the product)
falls from 0.19 to
0.10. The arithmetic is right, and the
question has changed. We now compare students with *the same anxiety score*,
and anxiety is so close to depression and stress that this removes much of what
we wanted to study. A smaller number is no sign that stress "was really
anxiety". The interaction shrinks too.

The doctor still thinks more controls are safer. To show why not, we invent
5,000 people. They are **simulated** and none is a patient of ours. A worrying heart tracing
and being very worried have nothing to do with each other, yet either can get a
person referred to a heart clinic.

<figure id="fig-collider">
<img src="figures/fig-collider-1.svg" alt="A round cloud of dots with no tilt. The referred people, drawn as triangles, fill its upper right corner beyond a diagonal edge, and a line fitted to them falls from left to right." loading="lazy">
<figcaption>Figure 5: Simulated people. Among those referred (triangles) the line falls, although tracing and worry are unrelated among all 5,000.</figcaption>
</figure>

Among all 5,000, the correlation of tracing and worry is
0.01, next to nothing. Among the referred
it is −0.54. A calmer
person there tends to have a worse tracing, because something had to bring them
in (<a href="#fig-collider" class="quarto-xref">Figure 5</a>). Referral is a **collider**, which two causes run into.
Looking only at the referred, or "controlling" for referral, makes a link between
two things that had none.

Which things to hold still depends on what you believe causes what, and no
computer can tell you.[^6] So draw that belief first.[^7] The
patients in our folder were all sent for an examination, which makes them
referred people too.

A paper would want the steps laid out in full.

{{% lectures/deeper %}}
For a paper: the table and the sentence
<!--slot-->

A paper shows the steps side by side, with intervals. We use the centred scores,
and leave the constants out.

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

The upper rows are coefficients in points of the depression score, with 95%
confidence intervals (ordinary, not robust). And the sentence:

> Among 3,188 students, the association of stress with the PHQ-9 score was
> steeper at higher insomnia scores (interaction *b* =
> 0.011, robust 95% CI
> 0.007 to
> 0.015, \(\Delta R^2\) =
> 0.009). The score
> was 0.16 points higher per point of stress
> at ISI 0 and 0.27 at ISI 10. The interaction
> shrank when curved terms were added, and reversed on a ratio scale.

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
{{% /lectures/deeper %}}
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
  labs(x = "Heart tracing (0 is average)",
       y = "Worry (0 is average)", colour = NULL, shape = NULL)
```

{{% lectures/then %}}
For a paper: the table and the sentence
{{% /lectures/then %}}
{{% /lectures/code %}}

## A smaller sentence for the doctor

The doctor would like one number, such as "stress is worth
0.19 points". That is the slope at average
insomnia only, and in a model with an interaction no single slope speaks for
everybody. "Effect" would also be too strong a word for questionnaires filled
in once, on one day.

{{% lectures/takeaway %}}

Per point of stress, students' depression scores are
0.16 points higher with no insomnia
complaint and 0.27 higher at an insomnia
score of 10. Counted in ratios, the slope is flatter for poor sleepers.

{{% /lectures/takeaway %}}

"So stress does not weigh the same," says the doctor. "In points it goes with a
bigger rise among poor sleepers," you answer, "and in ratios with a smaller
one. Neither way of counting shows that stress causes the symptoms, or that
better sleep would soften them."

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
