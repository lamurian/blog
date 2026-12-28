---
title: One Model Underneath
description: >-
  The t-test, the analysis of variance and the straight line are one model that
  is given different columns. A column of 0 and 1 turns two averages into a
  slope, and the same idea compares patients of equal age and shows when one gap
  depends on something else.
date: 2021-01-02T00:00:00.000Z
weight: 100
tags:
  - regression
  - hypothesis
  - r
math: true
params:
  kind: lecture
---


A sheet of paper hangs on the doctor's office door at the heart clinic. It lists
the questions that the doctor asks about [the folder of 303
patients](/lectures/statistics/variation/) examined at the Cleveland Clinic in
the 1980s, and beside each one the test that answers it.

{{% lectures/table id="tbl-sheet" %}}
<div class="table-scroll">

| The doctor asks                       | The sheet says         |
|:--------------------------------------|:-----------------------|
| Do the sick reach a lower heart rate? | t-test                 |
| Did cholesterol change?               | paired t-test          |
| Do four kinds of chest pain differ?   | analysis of variance   |
| Does heart rate fall with age?        | correlation, line      |
| Still a gap at equal age?             | analysis of covariance |
| Same gap at every age?                | two-way analysis       |

</div>
<!--slot-->
Table 1: The doctor's sheet.
{{% /lectures/table %}}

The statistician, down from the office upstairs, takes a red pen to
the right-hand column of <a href="#tbl-sheet" class="quarto-xref">Table 1</a> and strikes out every entry except the line.
"Keep that one. The rest are the same thing." The doctor, who has used the sheet
for years, asks for proof.

## A line through yes and no

The doctor starts with the top row. "A line needs something to run along, such
as age. Sick or not sick is a yes or a no."

"Then give it numbers," says the statistician. "No is 0. Yes is 1."

The file has 303 rows, and one row appears twice, so we count
302 different patients. In this copy the diagnosis is stored back to
front, in all 303 rows, and we use it repaired. We compare the highest heart
rate on an exercise test in the 138 with heart disease and the 164
without.

<figure id="fig-line">
<img src="figures/fig-line-1.svg" alt="Two upright columns of dots, patients without disease at 0 and patients with disease at 1. A straight line falls from the average of the first column, 158 beats a minute, to the average of the second, 139." loading="lazy">
<figcaption>Figure 1: One dot, one patient. The best straight line runs from the average of one pile to the average of the other.</figcaption>
</figure>

Lay the best line through the dots of <a href="#fig-line" class="quarto-xref">Figure 1</a>. Best means, as in
[Drawing the Line](/lectures/biostatistics/cor/), the one with the smallest total
of squared misses. No number beats a column's average at that, so the line runs
from one average to the other.

Its **slope**, the rise for one step to the right, is the step from "no disease"
to "disease", so it *is* the difference of the averages,
−19.3 beats a minute. A column of 0 and 1 works like a switch, off
or on. Books call it an **indicator** or **dummy variable**.

"And how sure are we?" asks the doctor.

{{% lectures/walkthrough id="1" %}}
Does the slope have the same t as the t-test?
<!--slot-->

1.  Pool the two standard deviations into the typical miss around the line.

    19.2 and 22.6 give 20.8

2.  Find the standard error of a gap between 164 and 138 patients.

    20.8 × √(1/164 + 1/138) = 2.41

3.  Count the standard errors from zero to the slope.

    −19.28 / 2.41 = −8.0

{{% lectures/result %}}

The line's t is 8.0 in size, and so is the t-test's.
With no true difference, a t at least that far from zero would turn up less than
once in a billion times.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$s_p^2 = \frac{(n_0-1)s_0^2 + (n_1-1)s_1^2}{n_0+n_1-2}$$

$$t = \frac{\bar{y}_1 - \bar{y}_0}{s_p \sqrt{1/n_0 + 1/n_1}}$$

\(\bar{y}\) is an average, \(s\) a standard deviation and \(n\) a number of
patients; 0 and 1 name the groups.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
pooled <- sqrt(((n0 - 1) * s0^2 + (n1 - 1) * s1^2) /
                 (n0 + n1 - 2))
se <- pooled * sqrt(1 / n0 + 1 / n1)
c(pooled = pooled, se = se, t = (m1 - m0) / se)
```

       pooled        se         t 
    20.820594  2.405111 -8.014848 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So patients with disease reach 19.3 beats less, with plausible values from
14.5 to 24.0
(a 95% confidence interval). The line takes patients to be independent, misses
to be roughly bell-shaped and both columns to scatter about equally. That is
Student's t-test. For two groups, stay with Welch's, used in
[Do the Sick Differ?](/lectures/biostatistics/par-meandiff/), which drops the
last condition. Here they nearly agree.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv")) # drop a copy
# the label is reversed, see chapter 5 of Biostatistics
heart$disease <- as.numeric(heart$target == 0)
nrow(heart)
```

    [1] 302

``` r
aggregate(thalach ~ disease, data = heart, FUN = mean)
```

      disease  thalach
    1       0 158.3780
    2       1 139.1014

``` r
# patients, average and spread of each group
well <- heart$thalach[heart$disease == 0]
sick <- heart$thalach[heart$disease == 1]
n0 <- length(well)
n1 <- length(sick)
m0 <- mean(well)
m1 <- mean(sick)
s0 <- sd(well)
s1 <- sd(sick)
```

``` r
library(ggplot2)
two <- c("#0f7981", "#8a4b00") # one colour for each group
means <- data.frame(disease = 0:1, thalach = c(m0, m1))
set.seed(1) # scatter the dots the same way every time
ggplot(heart, aes(disease, thalach)) +
  geom_jitter(aes(colour = factor(disease)), width = 0.09,
              height = 0, alpha = 0.4, show.legend = FALSE) +
  geom_line(data = means, linewidth = 1) +
  geom_point(data = means, size = 3.5) +
  geom_label(data = means, aes(label = round(thalach, 1)),
             nudge_x = c(0.24, -0.24)) +
  scale_colour_manual(values = two) +
  scale_x_continuous(breaks = 0:1,
                     labels = c("0: no disease", "1: disease"),
                     limits = c(-0.3, 1.3)) +
  labs(x = NULL, y = "Highest heart rate")
```

``` r
line <- lm(thalach ~ disease, data = heart)
signif(coef(summary(line)), 3)
```

                Estimate Std. Error t value  Pr(>|t|)
    (Intercept)    158.0       1.63   97.40 4.20e-229
    disease        -19.3       2.41   -8.01  2.48e-14

``` r
confint(line)["disease", ]
```

        2.5 %    97.5 % 
    -24.00962 -14.54357 

``` r
t.test(thalach ~ disease, data = heart, var.equal = TRUE)
```

        Two Sample t-test

    data:  thalach by disease
    t = 8.0148, df = 300, p-value = 2.476e-14
    alternative hypothesis: true difference in means between group 0 and group 1 is not equal to 0
    95 percent confidence interval:
     14.54357 24.00962
    sample estimates:
    mean in group 0 mean in group 1 
           158.3780        139.1014 

{{% lectures/then %}}
Does the slope have the same t as the t-test?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Four kinds of pain, three switches

The doctor cannot see how one line could serve four groups. The file numbers the kinds of chest pain 0 to 3: none, atypical angina, pain
that sounds as if it is not from the heart (non-anginal), and typical angina.
One line along those numbers would claim that the four are even steps in a fixed
order. Their average heart rates go up, down, then stay about level, so no
straight line fits.

So give the kinds switches. One kind is the **ground floor**, here no symptoms.
Each of the other three gets a switch of its own.

{{% lectures/table id="tbl-switches" %}}

<div class="table-scroll">

| Chest pain  | Atypical | Non-anginal | Typical |
|:------------|---------:|------------:|--------:|
| typical     |        0 |           0 |       1 |
| non-anginal |        0 |           1 |       0 |
| atypical    |        1 |           0 |       0 |
| atypical    |        1 |           0 |       0 |
| no symptoms |        0 |           0 |       0 |

</div>

<!--slot-->
Table 2: The switches of the first five patients in the file. 1 is on, 0 is off.
{{% /lectures/table %}}

Such a table is the **design matrix**. The model's answer is the ground floor
plus whatever is switched on. Least squares chooses all four
numbers at once.

<figure id="fig-steps">
<img src="figures/fig-steps-1.svg" alt="Four horizontal rows of dots, one for each kind of chest pain. A dashed line marks the average without symptoms, 141 beats a minute. Arrows lead from it to the averages of the other three kinds, which lie 22, 15 and 15 beats higher." loading="lazy">
<figcaption>Figure 2: Each switch is one step from the ground floor (dashed) to the average of its own patients (thick mark).</figcaption>
</figure>

In <a href="#fig-steps" class="quarto-xref">Figure 2</a> the ground floor is 140.5 beats, the average without
symptoms, and the switches add 21.9, 14.9 and
15.4.

{{% lectures/deeper %}}
Least squares is a shadow: the algebra under every row
<!--slot-->

Write the \(n\) outcomes as a column <span class="lc-nowrap">\(y\),</span> the design matrix as \(X\) with
\(p\) columns, and the numbers we seek as <span class="lc-nowrap">\(b\).</span> The model's answers are <span class="lc-nowrap">\(Xb\),</span>
and we want the \(b\) with the smallest sum of squared misses,
<span class="lc-nowrap">\(\lVert y - Xb \rVert^2\).</span>

Take two patients, the first two in the file, and a model with the ground floor
only. Their two heart rates are one point in a plane. The model can only answer
both with the same number, so its answers fill one straight line. The closest
answer is where a perpendicular from the point meets that line: the shadow of
the point, lit from straight above the line.

<figure id="fig-shadow">
<img src="figures/fig-shadow-1.svg" alt="A point at 150 across and 187 up, and a rising diagonal line on which both values are equal. A dashed segment leaves the point, meets the line at a right angle at 168.5 across and 168.5 up." loading="lazy">
<figcaption>Figure 3: Two patients, one point. The closest answer the model can give is the foot of the perpendicular: their average, twice.</figcaption>
</figure>

With more patients and more columns the picture is the same. All answers \(Xb\)
fill a flat space, and the best one, <span class="lc-nowrap">\(\hat{y} = X\hat{b}\),</span> is the shadow of
\(y\) on it. What is left over, <span class="lc-nowrap">\(y - \hat{y}\),</span> stands at a right angle to
every column:

$$X^\top (y - X\hat{b}) = 0$$

$$X^\top X \hat{b} = X^\top y$$

These are the **normal equations**. That their solution is the best needs one
line. For any other <span class="lc-nowrap">\(b\),</span> the right angle kills the cross term, as in
Pythagoras:

$$\begin{aligned}
\lVert y - Xb \rVert^2 &= \lVert y - X\hat{b} \rVert^2 \\
&\quad + \lVert X(\hat{b} - b) \rVert^2
\end{aligned}$$

The last term cannot be negative. If no column can be made from the others, we
may solve:

$$\hat{b} = (X^\top X)^{-1} X^\top y$$

The answers are then <span class="lc-nowrap">\(\hat{y} = Hy\),</span> with the **hat matrix**

$$H = X (X^\top X)^{-1} X^\top$$

It puts the hat on <span class="lc-nowrap">\(y\).</span> It is symmetric, \(HH = H\) (the shadow of a shadow is
itself), and its diagonal adds to <span class="lc-nowrap">\(p\).</span> Each diagonal entry says how strongly a
patient pulls their own answer, their **leverage**, which
[The Country That Bends the Line](/lectures/statistics/diagnostics/) puts to
work.

**How sure?** Suppose <span class="lc-nowrap">\(y = X\beta + \varepsilon\),</span> where the errors
\(\varepsilon\) average zero, have one variance \(\sigma^2\) and are
uncorrelated. Then \(\hat{b} = \beta + (X^\top X)^{-1}X^\top \varepsilon\). So
\(\hat{b}\) is right on average, and

$$\operatorname{Var}(\hat{b}) = \sigma^2 (X^\top X)^{-1}$$

The leftovers are <span class="lc-nowrap">\((I - H)\varepsilon\),</span> and their expected sum of squares is
<span class="lc-nowrap">\(\sigma^2 (n - p)\).</span> So <span class="lc-nowrap">\(s^2\),</span> that sum divided by <span class="lc-nowrap">\(n - p\),</span> estimates
\(\sigma^2\) without bias.

**Gauss-Markov.** Under the same conditions (the model is right, no column is
made from others, errors average zero, with equal variance and no correlation),
least squares has the smallest variance of all estimators that are linear in
\(y\) and unbiased. For let another one be
\(\left[(X^\top X)^{-1}X^\top + D\right] y\). To be unbiased it needs
<span class="lc-nowrap">\(DX = 0\).</span> Its variance is then
\(\sigma^2 \left[(X^\top X)^{-1} + DD^\top\right]\), and \(DD^\top\) can only
add. No bell curve is needed for this. The t and F distributions are exact only
with normal errors, and with many patients they are close anyway.

**Checks, for the two groups.** The standard deviations are 19.2 and
22.6 beats, close enough. The misses are not quite bell-shaped (a
Shapiro-Wilk test gives p =
0.002), which with
302 patients matters little for averages.

{{% lectures/code %}}

``` r
pair <- heart$thalach[1:2]
foot <- rep(mean(pair), 2)
ggplot() +
  geom_abline(slope = 1, intercept = 0, linewidth = 0.8) +
  annotate("segment", x = pair[1], y = pair[2], xend = foot[1],
           yend = foot[2], linetype = "dashed") +
  annotate("point", x = c(pair[1], foot[1]),
           y = c(pair[2], foot[2]), size = 3) +
  annotate("text", x = pair[1] + 2, y = pair[2],
           label = "what we saw", hjust = 0) +
  annotate("text", x = foot[1] + 2, y = foot[2] - 2,
           label = "best answer", hjust = 0) +
  coord_fixed(xlim = c(140, 200), ylim = c(140, 200)) +
  labs(x = "Patient 1", y = "Patient 2")
```

``` r
y <- heart$thalach
b <- solve(crossprod(X), crossprod(X, y))
cbind(by_hand = drop(b), lm = coef(pains))
```

                      by_hand        lm
    (Intercept)     140.53846 140.53846
    painatypical     21.88154  21.88154
    painnon-anginal  14.86852  14.86852
    paintypical      15.41806  15.41806

``` r
H <- X %*% solve(crossprod(X)) %*% t(X)
c(diagonal_sum = sum(diag(H)), twice = max(abs(H %*% H - H)))
```

    diagonal_sum        twice 
    4.000000e+00 1.387779e-17 

``` r
s2 <- sum((y - X %*% b)^2) / (nrow(X) - ncol(X))
rbind(by_hand = sqrt(diag(s2 * solve(crossprod(X)))),
      lm = coef(summary(pains))[, "Std. Error"])
```

            (Intercept) painatypical painnon-anginal paintypical
    by_hand    1.773986      3.48533        2.894801     4.76585
    lm         1.773986      3.48533        2.894801     4.76585

{{% /lectures/code %}}
{{% /lectures/deeper %}}

What the sheet wants to know is whether the kinds differ at all, which means
asking whether the three switches *together* help.

{{% lectures/walkthrough id="2" %}}
Do the three switches together help?
<!--slot-->

1.  Without switches everybody gets the overall average. Add up the squared
    misses.

    157,896

2.  With the switches the total is smaller.

    134,107, a gain of 23,789

3.  Share the gain among the 3 switches.

    23,789 / 3 = 7,930

4.  Share what is left among the patients, less 4 for the numbers fitted.

    134,107 / 298 = 450

5.  Divide one share by the other.

    7,930 / 450 = 17.6

{{% lectures/result %}}

F is 17.6. If the four true averages were equal, F would typically be
near 1, and chance reaches one at least this large less than once in a billion times.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$F = \frac{(R_0 - R_1) / (p_1 - p_0)}{R_1 / (n - p_1)}$$

\(R\) is a sum of squared misses and \(p\) a number of columns, 0 for the small
model and 1 for the large one. \(n\) is the number of patients.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
none <- lm(thalach ~ 1, data = heart) # ground floor only
c(without = deviance(none), with = deviance(pains))
```

     without     with 
    157896.0 134107.4 

``` r
anova(pains)
```

    Analysis of Variance Table

    Response: thalach
               Df Sum Sq Mean Sq F value   Pr(>F)    
    pain        3  23789  7929.5   17.62 1.48e-10 ***
    Residuals 298 134107   450.0                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That is an **analysis of variance**, on the same conditions as before. (With the
copied row kept, [Do the Sick Differ?](/lectures/biostatistics/par-meandiff/)
got 17.8.) It does not say which steps matter.

{{% lectures/deeper %}}
Other codings, other questions
<!--slot-->

The switches are one way to turn four kinds into three columns. Any three
columns that, with the ones, can tell the four apart give the same fitted
averages, the same
misses and the same F. What changes is what each number *means*, and so which
question its t-test asks. A set of such columns is a **coding**, and
`contrasts()` sets it.

<div class="table-scroll">

| Coding    |   1st |  2nd |  3rd |
|:----------|------:|-----:|-----:|
| Treatment |  21.9 | 14.9 | 15.4 |
| Sum       | -13.0 |  8.8 |  1.8 |
| Helmert   |  10.9 |  1.3 |  0.8 |
| Our own   |  17.4 |  7.0 | -3.0 |

</div>

- **Treatment** (the switches, the usual choice in R): the ground floor is one
  group, each number a step from it.
- **Sum**: the floor is the plain average of the four group averages. The numbers
  are how far the first three groups (none, atypical, non-anginal) lie from it.
- **Helmert**: each group against the average of those before it. R's version
  divides these differences by 2, 3 and 4.
- **Our own**: any pain against none; atypical against non-anginal; typical
  against the average of those two.

For your own questions, write one row of weights for each number you want,
including the floor, and invert the table. The columns of the inverse are the
coding. Schad and colleagues walk through this with the matrices written
out.[^1]

Choose the questions before you see the averages. We wrote ours after seeing
them, so a p-value for one of these would flatter us. [Looking Too Often](/lectures/statistics/multiplicity/)
says why that matters.

{{% lectures/code %}}

``` r
coded <- function(coding) {
  d <- heart
  contrasts(d$pain) <- coding
  lm(thalach ~ pain, data = d)
}
treat <- coded(contr.treatment(4))
sums <- coded(contr.sum(4))
helm <- coded(contr.helmert(4))
# our own questions: one row for each number we want
wanted <- rbind(
  floor = c(1, 1, 1, 1) / 4,
  any_pain = c(-3, 1, 1, 1) / 3,
  atyp_vs_non = c(0, 1, -1, 0),
  typ_vs_both = c(0, -1, -1, 2) / 2)
own <- coded(solve(wanted)[, -1])
fits <- list(treat, sums, helm, own)
sapply(fits, function(f) anova(f)$`F value`[1])
```

    [1] 17.62022 17.62022 17.62022 17.62022

``` r
round(sapply(fits, coef), 2)
```

                  [,1]   [,2]   [,3]   [,4]
    (Intercept) 140.54 153.58 153.58 153.58
    pain2        21.88 -13.04  10.94  17.39
    pain3        14.87   8.84   1.31   7.01
    pain4        15.42   1.83   0.79  -2.96

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
heart$pain <- factor(heart$cp, levels = 0:3,
  labels = c("none", "atypical", "non-anginal", "typical"))
X <- model.matrix(~ pain, data = heart)
head(unname(X), 5) # ground floor, then the three switches
```

         [,1] [,2] [,3] [,4]
    [1,]    1    0    0    1
    [2,]    1    0    1    0
    [3,]    1    1    0    0
    [4,]    1    1    0    0
    [5,]    1    0    0    0

``` r
pains <- lm(thalach ~ pain, data = heart)
round(coef(pains), 1)
```

        (Intercept)    painatypical painnon-anginal     paintypical 
              140.5            21.9            14.9            15.4 

``` r
table(heart$pain)
```

           none    atypical non-anginal     typical 
            143          50          86          23 

``` r
floor4 <- coef(pains)[[1]] # the ground floor
step <- coef(pains)[-1]    # what each switch adds
means4 <- tapply(heart$thalach, heart$pain, mean)
```

``` r
rows4 <- c("No symptoms", "Atypical\nangina",
           "Non-anginal\npain", "Typical\nangina")
dots <- data.frame(thalach = heart$thalach,
                   row = 5 - as.integer(heart$pain))
marks <- data.frame(row = 4:1, mean = as.numeric(means4))
arrows <- marks[-1, ]
set.seed(1)
ggplot(dots, aes(thalach, row)) +
  geom_jitter(height = 0.16, width = 0, alpha = 0.25) +
  geom_vline(xintercept = floor4, linetype = "dashed") +
  geom_segment(data = arrows, linewidth = 1.1, colour = two[1],
    aes(x = floor4, xend = mean, y = row + 0.3,
        yend = row + 0.3),
    arrow = arrow(length = unit(2.2, "mm"))) +
  geom_point(data = marks, aes(mean, row), shape = 124,
             size = 9, colour = "#161c26") +
  geom_label(data = arrows, linewidth = 0, fill = "white",
    aes(x = mean + 4, y = row + 0.34,
        label = sprintf("%+.1f", mean - floor4)), hjust = 0) +
  scale_y_continuous(breaks = 4:1, labels = rows4) +
  scale_x_continuous(limits = c(70, 205)) +
  labs(x = "Highest heart rate (beats a minute)", y = NULL)
```

{{% lectures/then %}}
Least squares is a shadow: the algebra under every row
{{% /lectures/then %}}
{{% lectures/then %}}
Do the three switches together help?
{{% /lectures/then %}}
{{% lectures/then %}}
Other codings, other questions
{{% /lectures/then %}}
{{% /lectures/code %}}

## At the same age, 16 beats

Patients with disease are older, and older hearts reach less. How much of the
gap is only age? The obvious repair is to compare patients of the same age, year by year.

But of 41 ages, 36 have fewer than five patients with disease
or fewer than five without. A column need not be a switch, though. It may hold a measurement, and then its
number is a slope. Give the model both the disease switch and age.

<figure id="fig-parallel">
<img src="figures/fig-parallel-1.svg" alt="Scatter plot of highest heart rate against age, with two falling parallel lines. The dashed line for patients with disease runs 16 beats below the solid line for patients without." loading="lazy">
<figcaption>Figure 4: Two lines, one slope. At every age the model puts patients with disease 16 beats lower.</figcaption>
</figure>

The result in <a href="#fig-parallel" class="quarto-xref">Figure 4</a> is two parallel lines. Each year of age goes with
0.80 beats less, and the switch moves the whole line down by
16.0. A switch and a measurement together are called
**analysis of covariance**.

{{% lectures/walkthrough id="3" %}}
Where did 3 of the 19 beats go?
<!--slot-->

1.  Patients with disease are older on average, in years.

    56.60 − 52.59 = 4.02

2.  The model takes 0.804 beats off for each year.

    4.02 × 0.804 =
    3.23

3.  Take that out of the plain gap.

    19.28 − 3.23 =
    16.05

{{% lectures/result %}}

About 3 of the 19 beats go with age.
The other 16 remain between patients of the same age.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat{b}_d = (\bar{y}_1 - \bar{y}_0) - \hat{b}_a (\bar{a}_1 - \bar{a}_0)$$

\(\hat{b}_d\) is the model's number for disease and \(\hat{b}_a\) for age,
\(\bar{y}\) the average heart rate and \(\bar{a}\) the average age of a group,
1 with disease and 0 without. It holds exactly in this model.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
older <- diff(tapply(heart$age, heart$disease, mean))[[1]]
raw <- coef(line)[["disease"]]
c(older = older, age_part = slope * older,
  raw = raw, rest = raw - slope * older, model = adj)
```

         older   age_part        raw       rest      model 
      4.016083  -3.230932 -19.276600 -16.045668 -16.045668 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Age takes a small part of the gap, and most of it stays.

{{% lectures/keynumber %}}
16
<!--slot-->

beats a minute is how much lower the highest heart rate is with heart disease
than without, at the same age. Plausible values run from 11 to
21 (a 95% confidence interval).

{{% /lectures/keynumber %}}

The doctor, who hopes to start a walking programme, sees an opening. "If disease costs these
patients 16 beats," says the doctor, "walking might win some of
them back." The model cannot say that. It reads "at the same age" off its two
lines, which compare people with disease and other people without it, each
measured once. Nobody was made younger or set to walk, and nothing shows that
disease *causes* the gap. Only what has a column is held equal, and medicines that slow the heart have
none here.
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/) shows
what can hide behind a gap.

{{% lectures/code %}}

``` r
cells <- table(heart$age, heart$disease)
fewest <- apply(cells, 1, min) # the smaller group at each age
c(ages = nrow(cells), none = sum(fewest == 0),
  under_five = sum(fewest < 5))
```

          ages       none under_five 
            41          7         36 

``` r
both <- lm(thalach ~ disease + age, data = heart)
signif(coef(summary(both)), 3)
```

                Estimate Std. Error t value Pr(>|t|)
    (Intercept)  201.000      6.910   29.10 4.26e-89
    disease      -16.000      2.320   -6.91 2.92e-11
    age           -0.804      0.128   -6.28 1.17e-09

``` r
round(confint(both), 2)
```

                 2.5 % 97.5 %
    (Intercept) 187.09 214.27
    disease     -20.62 -11.48
    age          -1.06  -0.55

``` r
adj <- coef(both)[["disease"]] # the gap at equal age
slope <- coef(both)[["age"]]   # beats for each year
```

``` r
grp <- factor(heart$disease,
              labels = c("no disease", "disease"))
lines2 <- data.frame(
  grp = factor(levels(grp), levels = levels(grp)),
  at0 = coef(both)[[1]] + c(0, adj), slope = slope)
low <- coef(both)[[1]] + adj + slope * 72
ggplot(heart, aes(age, thalach, colour = grp, shape = grp)) +
  geom_point(alpha = 0.4) +
  geom_abline(data = lines2, linewidth = 1.1,
    aes(intercept = at0, slope = slope, colour = grp,
        linetype = grp)) +
  annotate("segment", x = 72, xend = 72, y = low,
           yend = low - adj, linewidth = 0.8,
           arrow = arrow(ends = "both",
                         length = unit(1.6, "mm"))) +
  annotate("label", x = 72, y = low - adj + 17, linewidth = 0,
           label = sprintf("%.0f beats", abs(adj))) +
  scale_colour_manual(values = two) +
  labs(x = "Age (years)", y = "Highest heart rate",
       colour = NULL, shape = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Where did 3 of the 19 beats go?
{{% /lectures/then %}}
{{% /lectures/code %}}

## One switch changes another

"You drew the two lines parallel," says the doctor. "Who told you they were?" We told the model to. To see the cost, we turn to a larger file of the systolic blood pressure (the upper number) in
5,250 US adults of 18 and
over, from a national health survey of 2017 and 2018. We use no survey weights,
so the numbers speak for these people, not for the country.

How far apart are men and women, at three ages? A model with a switch for "man"
and two for the older age groups has a single number for being a man,
1.5 mm Hg. It *must* report that gap at every age.

<figure id="fig-sexage">
<img src="figures/fig-sexage-1.svg" alt="Two panels of blood pressure rising over three age groups, one line for women and one for men. In the upper panel, the plain model, the lines are parallel, with men 1.5 higher throughout. In the lower panel, the real averages, men start 8.5 above women, meet them in middle age and end 3.9 below." loading="lazy">
<figcaption>Figure 5: Numbers along the top: men minus women, in mm Hg. The plain model repeats one gap. The people themselves show three.</figcaption>
</figure>

In the lower panel of <a href="#fig-sexage" class="quarto-xref">Figure 5</a>, men under 40 are
8.5 mm Hg above women (a 95% confidence interval of
7.3 to 9.6). From 40 to 59 they are
about level: 0.4 (−1.5 to
2.2). From 60 on, men are 3.9 *below*
(2.0 to 5.8).

The repair is two more switches, each on only when two others are: "man and 40
to 59", and "man and 60 or older".

{{% lectures/table id="tbl-six" %}}

<div class="table-scroll">

| Switch                            | mm Hg |
|:----------------------------------|------:|
| Ground floor: a woman of 18 to 39 | 110.8 |
| Man                               |  +8.5 |
| Aged 40 to 59                     | +15.4 |
| Aged 60 or older                  | +28.0 |
| Man and 40 to 59                  |  -8.1 |
| Man and 60 or older               | -12.4 |

</div>

<!--slot-->
Table 3: The six numbers of the model with the extra switches.
{{% /lectures/table %}}

A man of 60 or older gets what is on in <a href="#tbl-six" class="quarto-xref">Table 3</a>, 110.8 +
8.5 + 28.0 − 12.4 =
134.9. Such switches are an **interaction**, in
which the effect of one thing depends on another. Were the true gap the same at
all ages, chance would let two such switches gain this much less than once in a
billion times.

A hurried report would read the row "Man" and call men's pressure
8.5 mm Hg higher. With an interaction in the model, a switch's
own number speaks for the ground floor only, here ages 18 to 39.

These data cannot say why the gap turns over, since the ages hold different
people and many older ones take medicine. Scatter is also unequal, so each
interval above comes from its own age group.

Back to the heart, where each group can have its own slope. If the true lines
were parallel, slopes at least this different would turn up in about
1 study in 100 (p = 0.01). The disease switch
now reads −53.5 beats. That is the gap on the ground
floor, at age 0, among newborns on a treadmill. At our patients' ages it is about 26 beats at 40 (95% interval 17 to
35) and 13 at 60 (8 to
18). The doctor's 16 is a middle value of a gap
that seems to narrow with age.

{{% lectures/deeper %}}
Comparing two models: why t squared is F, and three kinds of sums of squares
<!--slot-->

Let a small model with \(p_0\) columns be part of a large one with <span class="lc-nowrap">\(p\).</span> Their
sums of squared misses are \(R_0\) and <span class="lc-nowrap">\(R\),</span> and

$$F = \frac{(R_0 - R)/(p - p_0)}{R/(n-p)}$$

If the extra columns truly add nothing, and the errors are independent, normal
and equally spread, F follows the F distribution with \(p - p_0\) and \(n - p\)
degrees of freedom. `anova(small, large)` does this.

**Is age a straight line?** The same comparison answers it. Add the square of
age to the model with parallel lines:

The bend adds next to nothing (p = 0.66). That is no proof of a
straight line, only no sign against one.
[The Line That Saw Nothing](/lectures/statistics/curves/) has better ways to
look.

**When scatter is unequal**, as in the blood pressures (standard deviations from
12 to 22 mm Hg), this F is not exact. One
check is to weigh each person by one over the variance of their sex and age
group:

F goes from 57 to
71, still far beyond chance. The interaction stands.

**One extra column: <span class="lc-nowrap">\(F = t^2\).</span>** Call the new column <span class="lc-nowrap">\(z\).</span> Take from it
whatever the old columns can already say, and keep the rest, <span class="lc-nowrap">\(\tilde{z}\).</span> It is
at a right angle to all old columns, so adding it leaves their part of the
shadow alone. The new coefficient is the shadow of \(y\) on <span class="lc-nowrap">\(\tilde{z}\):</span>

$$\hat{b}_z = \frac{\tilde{z}^\top y}{\tilde{z}^\top \tilde{z}}$$

By Pythagoras the misses drop by
\(R_0 - R = \hat{b}_z^2\, \tilde{z}^\top\tilde{z}\). The variance of
\(\hat{b}_z\) is <span class="lc-nowrap">\(\sigma^2 / \tilde{z}^\top\tilde{z}\),</span> with \(\sigma^2\)
estimated by <span class="lc-nowrap">\(s^2 = R/(n-p)\).</span> So

$$t^2 = \frac{\hat{b}_z^2\, \tilde{z}^\top\tilde{z}}{s^2} = \frac{R_0 - R}{s^2} = F$$

**Types I, II and III.** With two factors the "gain from a term" depends on what
is already in the model. Sex and disease in our patients are badly
**unbalanced**: most of the women had no disease, most of the men did.

<div class="table-scroll">

| Term           |      I |     II |    III |
|:---------------|-------:|-------:|-------:|
| Disease        | 27,847 | 28,413 | 16,281 |
| Sex            |    907 |    907 |    186 |
| Disease by sex |  1,842 |  1,842 |  1,842 |

</div>

- **Type I** adds the terms in the order written, here disease first. Each gets
  what the earlier ones left. This is what `anova()` of one model reports.
- **Type II** adds each main effect after the other, without the interaction. It
  asks about disease "for equal sex", and is at home when the interaction is
  small.
- **Type III** takes each term last of all. For disease, with sum coding, it
  asks whether the plain average of the two gaps, women's and men's, is zero, however many
  patients stand behind each. With switches instead of sum coding, the same
  recipe would test disease in women only: the ground floor again.

The last term is the same in all three. When every combination holds the same
number of patients, all three agree throughout. There is no correct type, only
the question you meant.

{{% lectures/code %}}

``` r
curved <- lm(thalach ~ disease + age + I(age^2), data = heart)
anova(both, curved)
```

    Analysis of Variance Table

    Model 1: thalach ~ disease + age
    Model 2: thalach ~ disease + age + I(age^2)
      Res.Df    RSS Df Sum of Sq      F Pr(>F)
    1    299 114883                           
    2    298 114806  1    76.966 0.1998 0.6552

``` r
w <- 1 / ave(bp$sbp, bp$sex, bp$group, FUN = var)
heavy <- anova(lm(sbp ~ sex + group, data = bp, weights = w),
               lm(sbp ~ sex * group, data = bp, weights = w))
heavy
```

    Analysis of Variance Table

    Model 1: sbp ~ sex + group
    Model 2: sbp ~ sex * group
      Res.Df  RSS Df Sum of Sq      F    Pr(>F)    
    1   5246 5386                                  
    2   5244 5244  2    141.98 70.989 < 2.2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
c(t_squared = coef(summary(line))[2, 3]^2,
  F = anova(line)$`F value`[1])
```

    t_squared         F 
     64.23779  64.23779 

``` r
c(t_squared = coef(summary(crossed))[4, 3]^2,
  F = anova(both, crossed)$F[2])
```

    t_squared         F 
      6.69553   6.69553 

``` r
heart$female <- factor(heart$sex, labels = c("female", "male"))
heart$ill <- factor(heart$disease, labels = c("no", "yes"))
table(heart$female, heart$ill)
```

            
              no yes
      female  72  24
      male    92 114

``` r
M <- model.matrix(~ ill * female, data = heart,
  contrasts.arg = list(ill = "contr.sum",
                       female = "contr.sum"))
rss <- function(cols) {
  deviance(lm(heart$thalach ~ 0 + M[, cols]))
}
# columns: 1 floor, 2 disease, 3 sex, 4 their product
one <- c(disease = rss(1) - rss(1:2),
         sex = rss(1:2) - rss(1:3),
         both = rss(1:3) - rss(1:4))
two_ <- c(rss(c(1, 3)) - rss(1:3), rss(1:2) - rss(1:3),
          one[[3]])
three <- c(rss(c(1, 3, 4)) - rss(1:4),
           rss(c(1, 2, 4)) - rss(1:4), one[[3]])
round(cbind(I = one, II = two_, III = three))
```

                I    II   III
    disease 27847 28413 16281
    sex       907   907   186
    both     1842  1842  1842

``` r
# the built-in check of type III
summed <- lm(thalach ~ ill * female, data = heart,
  contrasts = list(ill = "contr.sum", female = "contr.sum"))
drop1(summed, . ~ ., test = "F")
```

    Single term deletions

    Model:
    thalach ~ ill * female
               Df Sum of Sq    RSS    AIC F value    Pr(>F)    
    <none>                  127301 1833.2                      
    ill         1   16281.4 143582 1867.6 38.1134 2.179e-09 ***
    female      1     186.2 127487 1831.7  0.4358   0.50965    
    ill:female  1    1841.6 129143 1835.6  4.3111   0.03872 *  
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

{{% /lectures/code %}}
{{% /lectures/deeper %}}

What the disease switch reads depends on where we count age from, which is ours
to choose.

{{% lectures/deeper %}}
Centring, estimated means, and columns that say the same thing
<!--slot-->

**Centring** subtracts a constant from a measured column, often its average. The
lines, the misses and the test of the interaction stay as they were. The floor moves, and with it the
question behind the disease switch: centred at the mean age,
54.4 years, it is the gap at that age,
−16.5 beats. Centred at 40 or
60, it gave the two gaps and intervals in the text.

**Scaling.** A slope per year and a step between groups are not comparable.
Gelman proposes to divide each measured column by two standard deviations, so
that its number compares a high value with a low one, much as a switch
does.[^2] Two standard deviations of age are
18 years, which go with
14.6 beats, beside
16.0 for disease. This helps reading. It does not say which
matters more in the body.

**Estimated means** are the model's answers for patients you describe. Ask it
about both groups at the same age:

At 54.4 years the model expects
156.9 beats without disease and
140.9 with, where the plain averages were
158.4 and 139.1. Their difference is the adjusted gap. In a
model with interactions, say at which values, or over which mixture of people,
you average.

**Collinearity** is columns that can nearly be made from one another. From the
step above, the variance of one coefficient is <span class="lc-nowrap">\(\sigma^2/\tilde{z}^\top
\tilde{z}\).</span> If the other columns explain a share \(R_j^2\) of column <span class="lc-nowrap">\(j\),</span>
then \(\tilde{z}^\top\tilde{z} = (1 - R_j^2) \sum (x_{ij} - \bar{x}_j)^2\), so
the variance is multiplied by the **variance inflation factor**

$$\text{VIF}_j = \frac{1}{1 - R_j^2}$$

Disease and age overlap little (VIF 1.05). In the raw interaction
model the disease switch and the product are almost one column (VIF
43), because age is never near zero. Centring brings it to
1.06. That is no free gain in knowledge: the raw number had a wide
interval because it described age 0, where we know nothing.

{{% lectures/code %}}

``` r
heart$age_c <- heart$age - mean(heart$age)
centred <- lm(thalach ~ disease * age_c, data = heart)
rbind(raw = coef(crossed), centred = coef(centred))
```

            (Intercept)   disease      age disease:age
    raw        213.9282 -53.50009 -1.05638    0.679594
    centred    156.4394 -16.51623 -1.05638    0.679594

``` r
round(confint(centred)["disease", ], 1)
```

     2.5 % 97.5 % 
     -21.1  -12.0 

``` r
same_age <- data.frame(disease = 0:1, age = mean(heart$age))
means_at <- predict(both, same_age, interval = "confidence")
round(cbind(same_age, means_at), 1)
```

      disease  age   fit   lwr   upr
    1       0 54.4 156.9 153.9 159.9
    2       1 54.4 140.9 137.5 144.2

``` r
diff(means_at[, "fit"])
```

            2 
    -16.04567 

``` r
vif <- function(model) {
  X <- model.matrix(model)[, -1, drop = FALSE]
  sapply(colnames(X), function(j) {
    others <- X[, colnames(X) != j, drop = FALSE]
    1 / (1 - summary(lm(X[, j] ~ others))$r.squared)
  })
}
list(parallel = vif(both), raw = vif(crossed),
     centred = vif(centred))
```

    $parallel
     disease      age 
    1.051582 1.051582 

    $raw
        disease         age disease:age 
      42.695132    1.670865   45.512277 

    $centred
          disease         age_c disease:age_c 
         1.058155      1.670865      1.654117 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The doctor asks what, then, each row of the sheet had been.

{{% lectures/code %}}

``` r
bp <- read.csv("../../data/bp.csv")
bp <- bp[!is.na(bp$sbp), ]
bp$sex <- factor(bp$sex, levels = c("female", "male"))
bp$group <- cut(bp$age, c(17, 39, 59, Inf),
                labels = c("18 to 39", "40 to 59", "60 and up"))
table(bp$sex, bp$group)
```

            
             18 to 39 40 to 59 60 and up
      female      922      836       943
      male        825      744       980

``` r
cell <- tapply(bp$sbp, list(bp$sex, bp$group), mean)
round(cell, 1)
```

           18 to 39 40 to 59 60 and up
    female    110.8    126.2     138.8
    male      119.3    126.6     134.9

``` r
gap <- cell["male", ] - cell["female", ] # men minus women
plain_model <- lm(sbp ~ sex + group, data = bp)
full_model <- lm(sbp ~ sex * group, data = bp)
same <- coef(plain_model)[["sexmale"]] # its one gap
```

``` r
grid <- expand.grid(sex = levels(bp$sex),
                    group = levels(bp$group))
panels <- c("Plain model: parallel by order",
            "The real averages")
shown <- rbind(
  data.frame(grid, sbp = predict(plain_model, grid),
             panel = panels[1]),
  data.frame(grid, sbp = predict(full_model, grid),
             panel = panels[2]))
shown$panel <- factor(shown$panel, levels = panels)
tags <- data.frame(
  group = rep(levels(bp$group), 2),
  label = sub("-", "\u2212",
              sprintf("%.1f", c(rep(same, 3), gap))),
  panel = factor(rep(panels, each = 3), levels = panels))
ggplot(shown, aes(group, sbp)) +
  geom_line(aes(colour = sex, linetype = sex, group = sex),
            linewidth = 1) +
  geom_point(aes(colour = sex, shape = sex), size = 3) +
  geom_text(data = tags, aes(y = 146, label = label)) +
  facet_wrap(~panel, ncol = 1) +
  scale_colour_manual(values = two,
                      labels = c("women", "men")) +
  scale_linetype_discrete(labels = c("women", "men")) +
  scale_shape_discrete(labels = c("women", "men")) +
  scale_y_continuous(limits = c(108, 149)) +
  labs(x = "Age (years)", y = "Systolic pressure (mm Hg)",
       colour = NULL, linetype = NULL, shape = NULL) +
  theme(legend.position = "top")
```

``` r
signif(coef(summary(full_model)), 3)
```

                           Estimate Std. Error t value  Pr(>|t|)
    (Intercept)              111.00      0.583  190.00  0.00e+00
    sexmale                    8.45      0.848    9.97  3.34e-23
    group40 to 59             15.40      0.845   18.20  5.81e-72
    group60 and up            28.00      0.819   34.20 2.77e-231
    sexmale:group40 to 59     -8.09      1.230   -6.58  5.24e-11
    sexmale:group60 and up   -12.40      1.170  -10.60  7.84e-26

``` r
anova(plain_model, full_model)
```

    Analysis of Variance Table

    Model 1: sbp ~ sex + group
    Model 2: sbp ~ sex * group
      Res.Df     RSS Df Sum of Sq      F    Pr(>F)    
    1   5246 1677431                                  
    2   5244 1641775  2     35656 56.945 < 2.2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
crossed <- lm(thalach ~ disease * age, data = heart)
signif(coef(summary(crossed)), 3)
```

                Estimate Std. Error t value Pr(>|t|)
    (Intercept)   214.00      8.540   25.00 2.84e-75
    disease       -53.50     14.700   -3.65 3.09e-04
    age            -1.06      0.160   -6.61 1.81e-10
    disease:age     0.68      0.263    2.59 1.01e-02

``` r
anova(both, crossed)
```

    Analysis of Variance Table

    Model 1: thalach ~ disease + age
    Model 2: thalach ~ disease * age
      Res.Df    RSS Df Sum of Sq      F  Pr(>F)  
    1    299 114883                              
    2    298 112358  1    2524.5 6.6955 0.01014 *
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
# the gap between the two lines at ages 40 and 60
at <- function(a) {
  f <- lm(thalach ~ disease * I(age - a), data = heart)
  c(gap = coef(f)[[2]], confint(f)[2, ])
}
rbind(at40 = at(40), at60 = at(60))
```

               gap     2.5 %     97.5 %
    at40 -26.31633 -35.34441 -17.288255
    at60 -12.72445 -17.90813  -7.540772

{{% lectures/then %}}
Comparing two models: why t squared is F, and three kinds of sums of squares
{{% /lectures/then %}}
{{% lectures/then %}}
Centring, estimated means, and columns that say the same thing
{{% /lectures/then %}}
{{% /lectures/code %}}

## Which test was which

{{% lectures/table id="tbl-which" %}}
<div class="table-scroll">

| On the sheet | Columns added | Question to the model |
|:-----------------------|:-----------------------|:-----------------------|
| One-sample or paired t-test | none | Is the floor at the claimed value? |
| t-test | one switch | Is the step zero? |
| Analysis of variance | several switches | Do they help? |
| Correlation | one measurement | Is the slope zero? |
| Analysis of covariance | switch, measurement | Is the step zero at equal value? |
| Two-way analysis | switches, products | Do the products help? |

</div>
<!--slot-->
Table 4: Six rows, one model. For paired data the outcome is each change.
{{% /lectures/table %}}

Run a row both ways and you get the same t or F, and the same p. We checked the
paired row on a *simulated* follow-up, since our patients were seen once.

The rank tests are nearly the same models too, and a few tests stay outside.

{{% lectures/deeper %}}
Rank tests, and what lies outside the line
<!--slot-->

The rank tests of
[When the Bell Curve Breaks](/lectures/biostatistics/nonpar-meandiff/) are
*nearly* the same models, fitted to ranks.[^3] In 1,000 small studies of
20 of our patients a group, the rank-sum p-value and that of a line
through the ranks never differed by more than
0.01.

Welch's test and exact tests lie outside. A yes or no, or a count, needs
**generalized linear models**, a wider family with our line in it.[^4]
[Predicting Yes or No](/lectures/biostatistics/glm/) has one. Repeated readings
of one patient need [mixed models](/lectures/psychological-statistics/mixed/).

{{% lectures/code %}}

``` r
set.seed(1)
apart <- replicate(1000, {
  i <- c(sample(which(heart$disease == 0), 20),
         sample(which(heart$disease == 1), 20))
  value <- heart$thalach[i]
  group <- heart$disease[i]
  rank_test <- wilcox.test(value ~ group, exact = FALSE)
  rank_line <- lm(rank(value) ~ group)
  abs(rank_test$p.value - p_of(rank_line))
})
max(apart)
```

    [1] 0.009734358

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
p_of <- function(model, row = 2) coef(summary(model))[row, 4]
# one sample: do the sick reach 150?
sick <- heart$thalach[heart$disease == 1]
c(test = t.test(sick, mu = 150)$p.value,
  model = p_of(lm(I(sick - 150) ~ 1), 1))
```

            test        model 
    8.307298e-08 8.307298e-08 

``` r
# paired: the SIMULATED follow-up, not real patients
follow <- read.csv("../../data/followup.csv")
c(test = t.test(follow$chol_6, follow$chol_0,
                paired = TRUE)$p.value,
  model = p_of(lm(I(chol_6 - chol_0) ~ 1, follow), 1))
```

            test        model 
    2.338806e-09 2.338806e-09 

``` r
# correlation and slope
c(test = cor.test(heart$age, heart$thalach)$p.value,
  model = p_of(lm(thalach ~ age, heart)))
```

            test        model 
    9.858304e-13 9.858304e-13 

``` r
# analysis of variance
c(test = summary(aov(thalach ~ pain, heart))[[1]][1, 5],
  model = anova(pains)[1, 5])
```

            test        model 
    1.479927e-10 1.479927e-10 

{{% lectures/then %}}
Rank tests, and what lies outside the line
{{% /lectures/then %}}
{{% /lectures/code %}}

## The sheet comes off the door

{{% lectures/takeaway %}}

The rows on the sheet are one model with different columns. Heart patients with
disease reach a highest heart rate 19 beats lower than those
without, or 16 at equal age (11 to
21), a gap that seems to narrow with age.

{{% /lectures/takeaway %}}

Every row asks for independent patients, straight lines where we drew them,
similar scatter and, with few patients, a rough bell.

The doctor takes the sheet off the door and asks once more about walking. You say
that the 16 beats are a gap between patients with and without
disease, and say nothing about what walking would do for any of them.

[^1]: Schad, D. J., Vasishth, S., Hohenstein, S., & Kliegl, R. (2020). How to
    capitalize on a priori contrasts in linear (mixed) models: A tutorial.
    *Journal of Memory and Language*, 110, 104038.
    <https://doi.org/10.1016/j.jml.2019.104038>

[^2]: Gelman, A. (2008). Scaling regression inputs by dividing by two
    standard deviations. *Statistics in Medicine*, 27(15), 2865-2873.
    <https://doi.org/10.1002/sim.3107>

[^3]: Conover, W. J., & Iman, R. L. (1981). Rank transformations as a
    bridge between parametric and nonparametric statistics. *The American
    Statistician*, 35(3), 124-129. Their abstract presents many rank tests as
    the usual recipes applied to ranks.
    <https://doi.org/10.1080/00031305.1981.10479327>

[^4]: Nelder, J. A., & Wedderburn, R. W. M. (1972). Generalized linear
    models. *Journal of the Royal Statistical Society, Series A*, 135(3),
    370. <https://doi.org/10.2307/2344614>
