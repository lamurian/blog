---
title: The Line That Saw Nothing
description: >-
  A straight line through age and diastolic pressure finds next to nothing,
  while the averages at each age draw a hill. Splines and penalised curves let a
  line bend where the data bend, and show what lines and cut-offs throw away,
  for blood pressure and for weight and death.
date: 2021-01-16T00:00:00.000Z
weight: 120
tags:
  - regression
  - uncertainty
  - r
math: true
params:
  kind: lecture
---


The doctor comes up the stairs with a finding. "Age has nothing to do with the
diastolic pressure." That is the lower of the two numbers, the pressure between
heartbeats. "I ran a line through 5,236 adults. It is flat."

"How do you know?" says the statistician.

"The line explains 1 part in 1,000."

"That tells me about the line."

The adults are real: people of 18 and over from NHANES, a US national health
survey, examined in 2017 and 2018 (297 had no reading). We
ignore the survey's weights, so what follows speaks of these people and not of
the whole US.

{{% lectures/code %}}

``` r
bp <- read.csv("../../data/bp.csv")
bp <- bp[!is.na(bp$dbp), ] # those with a diastolic reading
nrow(bp)
```

    [1] 5236

``` r
line <- lm(dbp ~ age, data = bp)
coef(summary(line))
```

                   Estimate  Std. Error    t value   Pr(>|t|)
    (Intercept) 71.41582281 0.474539515 150.494997 0.00000000
    age          0.02138074 0.008925258   2.395532 0.01663118

``` r
summary(line)$r.squared
```

    [1] 0.001095202

{{% /lectures/code %}}

## A flat line through a hill

The doctor's [straight line](/lectures/biostatistics/cor/) rises by
0.2 mm Hg for every ten years of age. How much of
the differences between people goes with a line is measured by **R squared**: 0
for none of it, 1 for all. Here it is 0.001.

The slope is small, yet more than luck would easily give. If there were no
straight-line trend at all, a slope at least this steep would turn up in about
2 samples in 100
(p = 0.02).

<a href="#fig-flat" class="quarto-xref">Figure 1</a> shows the people, and then only the average at each age.

<figure id="fig-flat">
<img src="figures/fig-flat-1.svg" alt="Two panels of diastolic pressure against age from 18 to 80, each with a nearly flat straight line. The upper panel is a broad cloud of dots. The lower panel shows one average for each age, and these form a clear hill: low in youth, highest around 50, low again at 80, far from the straight line at both ends and in the middle." loading="lazy">
<figcaption>Figure 1: The same straight line, on every person and on the average at each age. The second scale is stretched. US adults, NHANES 2017-2018.</figcaption>
</figure>

The lower panel is anything but flat. People of 18 average
64 mm Hg, people of 50 average 78, and people
of 80 are back to 66. The line was asked one question: up or
down, per year of age? Up for thirty years and then down for thirty comes to
roughly neither.

{{% lectures/takeaway %}}

A line that finds nothing has looked only for a line.

{{% /lectures/takeaway %}}

A warning before the hill gets a story. The picture compares different people at
one moment, and does not follow anyone growing old. The older ones were born in other
decades, they are the ones still alive, and 6 in 10 of
those aged 70 and over take medicine for blood pressure. A study that did follow
untreated people over the years also saw diastolic pressure rise and, after 50 to
60, fall.[^1] (In our file 80 means 80 or older.)

{{% lectures/code %}}

``` r
library(ggplot2)
by_age <- aggregate(dbp ~ age, data = bp, FUN = mean)
views <- c("Every person", "The average at each age")
people <- data.frame(age = bp$age, dbp = bp$dbp, view = views[1])
means <- data.frame(by_age, view = views[2])
people$view <- factor(people$view, levels = views)
means$view <- factor(means$view, levels = views)
ggplot(mapping = aes(age, dbp)) +
  geom_point(data = people, alpha = 0.12, size = 0.7) +
  geom_point(data = means, size = 1.8) +
  geom_abline(intercept = coef(line)[1], slope = coef(line)[2],
              colour = "#8a4b00", linewidth = 1) +
  facet_wrap(~view, ncol = 1, scales = "free_y") +
  labs(x = "Age (years)", y = "Diastolic pressure (mm Hg)")
```

{{% /lectures/code %}}

## Young and old throws the hill away

"Forget lines," says the doctor. "Young and old. Cut at 60." Turning a
measurement into two groups is called **dichotomising**.

{{% lectures/walkthrough id="1" %}}
What does a cut at 60 say about people of 18, 59 and 61?
<!--slot-->

1.  Everybody under 60 gets one number, the average of them all, in mm Hg.

    73.4

2.  Everybody from 60 on gets another.

    70.9

3.  Now look at the averages of people aged exactly 18, 59 and 61.

    64.1, 75.3 and 76.1

{{% lectures/result %}}

The cut gives 18 and 59 the same number, though people of those ages differ by
11 mm Hg on average. It gives 59 and 61 different
numbers, though they differ by 0.8.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
bp$old <- bp$age >= 60
bp$three <- cut(bp$age, c(17, 39, 59, Inf),
                labels = c("18-39", "40-59", "60 up"))
aggregate(dbp ~ old, data = bp, FUN = mean)
```

        old      dbp
    1 FALSE 73.40620
    2  TRUE 70.87402

``` r
c(two = summary(lm(dbp ~ old, data = bp))$r.squared,
  three = summary(lm(dbp ~ three, data = bp))$r.squared)
```

           two      three 
    0.01033576 0.07446639 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The two groups go with 1% of the differences between
people, three groups with 7%. <a href="#fig-groups" class="quarto-xref">Figure 2</a> shows why.

<figure id="fig-groups">
<img src="figures/fig-groups-1.svg" alt="Two panels over the same hill of dots. In the first, two flat steps, one up to 59 and one from 60, lie at almost the same height and cut straight through the hill. In the second, three flat steps rise and then fall, following the hill roughly, with sudden jumps at 40 and 60." loading="lazy">
<figcaption>Figure 2: Dots are the average at each age. A group (line) gives everybody inside it the same number, and jumps at the border.</figcaption>
</figure>

Cut-offs cost something even when the truth *is* a straight line. To see it we
**simulate** patients in whom a measurement really does raise an outcome,
steadily, and test for the link with the number and with "low half or high
half".

With 100 patients, the number finds the link 81
times in 100, the two halves only 61 times. To
get level again, the halves need about 157 patients. Altman and Royston put it
this way: splitting at the middle costs as much as throwing away a third of the
data.[^2]

"Then," says the doctor, "I will find the cut where the difference shows." That
is worse.

In simulated studies where there is nothing to find, trying every cut and keeping
the best gives a "significant" difference (p below 0.05)
41 times in 100; a single cut fixed beforehand,
5. The hunt is
[many tests in a coat](/lectures/statistics/multiplicity/).

{{% lectures/deeper %}}
Why a split at the middle costs a third
<!--slot-->

Let \(X\) be standard normal, and let the outcome <span class="lc-nowrap">\(Y\),</span> also standardised, have
correlation \(\rho\) with it in a straight-line way:
<span class="lc-nowrap">\(E(Y \mid X) = \rho X\).</span> Replace \(X\) by <span class="lc-nowrap">\(D\),</span> which is 1 above the middle (0)
and 0 below. Then

$$\operatorname{Cov}(D, Y) = \rho \, E(X \cdot D)$$

The expectation is the integral of \(x\) times the normal density \(\varphi(x)\)
over the positive half, which is <span class="lc-nowrap">\(\varphi(0) = 1/\sqrt{2\pi}\).</span> The variance of
\(D\) is <span class="lc-nowrap">\(1/4\).</span> So

$$\operatorname{Corr}(D, Y) = \frac{\rho / \sqrt{2\pi}}{1/2}$$

$$\operatorname{Corr}(D, Y)^2 = \frac{2}{\pi} \, \rho^2$$

and \(2/\pi\) is 0.64. For a weak link, what a study can detect
grows with the number of patients times the squared correlation. So the split
needs <span class="lc-nowrap">\(\pi/2\),</span> about 1.57, times as many patients, and 100 of
157 is the 64% that is kept.

Cut elsewhere and it gets worse. With the cut at the point <span class="lc-nowrap">\(c\),</span> above which
lies a share <span class="lc-nowrap">\(q\),</span> the same steps give
<span class="lc-nowrap">\(\rho^2 \, \varphi(c)^2 / (q(1-q))\).</span>

The result assumes a normal \(X\) and a straight truth. With a hill, a cut can
lose nearly everything.
[True Numbers, False Picture](/lectures/data-visualization/distortion/) watches a hunt for
a cut-off on real patients.

{{% lectures/code %}}

``` r
kept <- function(q) dnorm(qnorm(1 - q))^2 / (q * (1 - q))
round(c(half = kept(0.5), top_fifth = kept(0.2),
        top_tenth = kept(0.1)), 2)
```

         half top_fifth top_tenth 
         0.64      0.49      0.34 

``` r
set.seed(3)
x <- rnorm(1e6)
y <- 0.29 * x + rnorm(1e6)
cor(x > 0, y)^2 / cor(x, y)^2 # by simulation
```

    [1] 0.6444692

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So the doctor keeps the number and asks for a line that bends.

{{% lectures/code %}}

``` r
steps <- function(group, view) {
  value <- ave(bp$dbp, group)
  one <- unique(data.frame(age = bp$age, value, group))
  data.frame(one, view = view)
}
views <- c("Cut at 60", "Three groups")
both <- rbind(steps(bp$old, views[1]), steps(bp$three, views[2]))
both$view <- factor(both$view, levels = views)
ggplot(both, aes(age)) +
  geom_point(data = by_age, aes(y = dbp), alpha = 0.6, size = 1.3) +
  geom_line(aes(y = value, group = group), colour = "#8a4b00",
            linewidth = 1.4) +
  facet_wrap(~view, ncol = 1) +
  labs(x = "Age (years)", y = "Diastolic pressure (mm Hg)")
```

``` r
# SIMULATED: here the truth really is a straight line
one_study <- function(n) {
  x <- rnorm(n)
  y <- 0.29 * x + rnorm(n)
  high <- x > median(x)
  c(number = cor.test(x, y)$p.value,
    halves = t.test(y[high], y[!high], var.equal = TRUE)$p.value)
}
set.seed(1)
found100 <- rowMeans(replicate(5000, one_study(100)) < 0.05)
found157 <- rowMeans(replicate(5000, one_study(157)) < 0.05)
rbind(found100, found157)
```

             number halves
    found100 0.8146 0.6148
    found157 0.9452 0.7938

``` r
# SIMULATED: 100 patients, and x has nothing to do with y
one_hunt <- function() {
  x <- runif(100)
  y <- rnorm(100)
  p <- sapply(sort(x)[10:90], function(cut)
    t.test(y[x > cut], y[x <= cut], var.equal = TRUE)$p.value)
  c(best_cut = min(p) < 0.05, middle_cut = p[41] < 0.05)
}
set.seed(2)
hunted <- rowMeans(replicate(2000, one_hunt()))
hunted
```

      best_cut middle_cut 
        0.4125     0.0475 

{{% lectures/then %}}
Why a split at the middle costs a third
{{% /lectures/then %}}
{{% /lectures/code %}}

## A polynomial bends everywhere at once

The oldest way is to give the line a second ingredient, age times age, which
draws one smooth arch.

Its R squared is 0.138. Add higher powers of age for more
freedom. Such a curve, a **polynomial**, has a flaw: every power runs across all
ages, so one end pulls at the other. To watch that, we *invent* a change.
Pretend that everybody of 70 and over had read 10 mm Hg higher, and fit again.
An honest curve should move for the old only.

<figure id="fig-bump">
<img src="figures/fig-bump-1.svg" alt="Four small panels of the change in the fitted curve against age. The dashed true change is zero below 70 and ten from 70 on. The straight line tilts, falling by over 2 at age 18 and rising at 80. The age-squared curve rises at 18 and dips in the middle. The curve up to the fifth power waves up and down below 70. The spline, met in the next section, stays almost flat at zero up to the sixties and then rises." loading="lazy">
<figcaption>Figure 3: How far each fitted curve moves after our invented rise at 70 and over. The dashed step is what really changed.</figcaption>
</figure>

At 18, where nothing was touched, the straight line's answer in <a href="#fig-bump" class="quarto-xref">Figure 3</a> drops
by 2.5 mm Hg and the parabola's rises by
1.8. The last panel, our next tool, moves by
0.1.

{{% lectures/code %}}

``` r
squares <- lm(dbp ~ age + I(age^2), data = bp)
coef(squares)
```

    (Intercept)         age    I(age^2) 
    42.40049166  1.39746486 -0.01398868 

``` r
summary(squares)$r.squared
```

    [1] 0.1379436

``` r
library(splines)
# INVENTED: everybody of 70 and over reads 10 mm Hg more
bumped <- bp
bumped$dbp <- bp$dbp + 10 * (bp$age >= 70)
ways <- list(
  "Straight line" = dbp ~ age,
  "Age squared" = dbp ~ poly(age, 2),
  "Up to 5th power" = dbp ~ poly(age, 5),
  "Spline" = dbp ~ ns(age, 4))
ages <- data.frame(age = 18:80)
moved <- sapply(ways, function(f)
  predict(lm(f, bumped), ages) - predict(lm(f, bp), ages))
rownames(moved) <- ages$age
round(moved[c("18", "30", "50", "75"), ], 1)
```

       Straight line Age squared Up to 5th power Spline
    18          -2.5         1.8             0.9   -0.1
    30          -0.9        -0.7             0.0    0.1
    50           1.7        -0.6            -0.7   -0.3
    75           5.0         7.2             8.6    7.6

``` r
kinds <- factor(names(ways), levels = names(ways))
shift <- data.frame(age = ages$age, change = c(moved),
                    way = rep(kinds, each = nrow(ages)))
truth <- data.frame(age = c(18, 70, 70, 80),
                    change = c(0, 0, 10, 10))
ggplot(shift, aes(age, change)) +
  geom_line(data = truth, linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 1.1) +
  facet_wrap(~way, ncol = 2) +
  labs(x = "Age (years)", y = "Change (mm Hg)")
```

{{% /lectures/code %}}

## A ruler that bends where you let it

We want a ruler with joints. Start with one.

{{% lectures/walkthrough id="2" %}}
What does a ruler with one hinge at 50 say at 30 and at 70?
<!--slot-->

1.  At the hinge, age 50, the ruler reads, in mm Hg:

    80.12

2.  Below 50 it climbs 0.478 a year. At 30, twenty years earlier:

    80.12 − 20 × 0.478 =
    70.6

3.  Above 50 it falls 0.474 a year. At 70:

    80.12 − 20 × 0.474 =
    70.6

{{% lectures/result %}}

The hinged ruler gives 30 and 70 about the same pressure, well below that at 50.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{pressure} = b_0 + b_1 \, x + b_2 \, \max(x - 50, \, 0)$$

\(x\) is age, and \(\max(x - 50, 0)\) is the number of years past 50, or 0 before
that.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
hinge <- lm(dbp ~ age + pmax(age - 50, 0), data = bp)
coef(hinge)
```

          (Intercept)               age pmax(age - 50, 0) 
           56.2081273         0.4781777        -0.9519458 

``` r
summary(hinge)$r.squared
```

    [1] 0.1377186

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

One hinge already gives an R squared of 0.138. But the corner is
sharp, and we chose 50 after looking at the hill.

Draughtsmen drew smooth lines with a thin bent strip. Its namesake, the
**spline**, is made of pieces of curve joined at chosen ages, the **knots**, so
smoothly that no joint shows.
Beyond the outer knots we make it run straight, which keeps the ends calm (a
**natural**, or restricted, cubic spline).

Use few knots, decide how many before looking at results, and spread them by the
data: here at the ages below which a quarter, half and three quarters of the
people fall, plus one at each end.

<figure id="fig-spline">
<img src="figures/fig-spline-1.svg" alt="A smooth hill-shaped curve with a narrow shaded band runs through the dots of average diastolic pressure by age. It rises from about 64 at age 18 to about 78 near age 50 and falls to about 66 at 80. Dotted vertical lines mark knots at 18, 34, 51, 65, 80." loading="lazy">
<figcaption>Figure 4: A natural spline with its knots (dotted). The shading holds plausible values for the average at each age (95%); dots are the observed averages.</figcaption>
</figure>
{{% lectures/keynumber %}}
14%
<!--slot-->

of the differences in diastolic pressure between these adults go with their age,
once the line may bend. The straight one found 0.1%.

{{% /lectures/keynumber %}}

Most differences between people stay unexplained. Here, anything from one inner
knot to seven tells the same story. A review of spline software found that such
choices matter more than which kind of spline is used.[^3]

{{% lectures/deeper %}}
Building the spline by hand
<!--slot-->

A spline is still a line in disguise: the model adds up fixed curves of age,
called **basis functions**, each times a weight that least squares chooses.

The plainest way to write a cubic spline adds to \(1, x, x^2, x^3\) one
**truncated power** \((x - \xi_k)^3_+\) for every inner knot <span class="lc-nowrap">\(\xi_k\):</span> zero up
to the knot, a cube after it. Value, slope and curvature of that cube all start
at zero, so the joint does not show.

A **natural** spline must be straight beyond the outer knots. Let there be \(K\)
knots, outer ones included, each with its cube. Left of the first knot only the
polynomial is left, so straightness forces the weights of \(x^2\) and \(x^3\) to
be 0. Right of the last knot the second derivative is
<span class="lc-nowrap">\(6 \sum \gamma_k (x - \xi_k)\),</span> with \(\gamma_k\) the weights of the cubes. It
vanishes for every \(x\) only if

$$\sum_k \gamma_k = 0$$

$$\sum_k \gamma_k \, \xi_k = 0$$

So of \(K + 4\) numbers, four are tied and \(K\) remain: with our five knots, a
level and four shapes. One set of curves that obeys the rules by itself is

$$d_k(x) = \frac{(x - \xi_k)^3_+ - (x - \xi_K)^3_+}{\xi_K - \xi_k}$$

with the basis <span class="lc-nowrap">\(1\),</span> \(x\) and <span class="lc-nowrap">\(d_k(x) - d_{K-1}(x)\).</span> R's `ns()` uses another
set, better behaved in the computer. Both describe the same family of curves, so
the fitted values must agree.

<figure id="fig-basis">
<img src="figures/fig-basis-1.svg" alt="Two panels against age. The upper shows four smooth curves, each rising and falling over a different stretch of ages. The lower shows the same curves stretched by their weights, and a black curve, their sum, with the hill shape of the fitted spline." loading="lazy">
<figcaption>Figure 5: Above, the four curves that R builds the spline from. Below, each times its fitted weight, and their sum (black), which is the spline without its level.</figcaption>
</figure>
{{% lectures/code %}}

``` r
k <- c(18, knots, 80) # five knots
cube <- function(u) pmax(u, 0)^3
d <- function(x, j) {
  (cube(x - k[j]) - cube(x - k[5])) / (k[5] - k[j])
}
H <- with(bp, cbind(age, d(age, 1) - d(age, 4),
                    d(age, 2) - d(age, 4), d(age, 3) - d(age, 4)))
own <- lm(bp$dbp ~ H)
max(abs(fitted(own) - fitted(smooth))) # no difference
```

    [1] 6.536993e-13

``` r
B <- predict(ns(bp$age, 4), ages$age)
weights <- coef(smooth)[-1]
views <- c("The building blocks", "Weighted, and added up")
block <- rep(c("1", "2", "3", "4"), each = nrow(ages))
parts <- data.frame(age = ages$age, block,
  value = c(B, sweep(B, 2, weights, "*")),
  view = rep(views, each = length(B)))
total <- data.frame(age = ages$age, value = drop(B %*% weights),
                    view = views[2])
parts$view <- factor(parts$view, levels = views)
total$view <- factor(total$view, levels = views)
ggplot(parts, aes(age, value)) +
  geom_line(aes(colour = block, linetype = block), linewidth = 0.9) +
  geom_line(data = total, linewidth = 1.3) +
  facet_wrap(~view, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00",
                                 "#484d54", "#0f7981")) +
  labs(x = "Age (years)", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

"Who chose the knots?" asks the doctor.

{{% lectures/code %}}

``` r
smooth <- lm(dbp ~ ns(age, 4), data = bp)
knots <- attr(ns(bp$age, 4), "knots")
knots
```

    [1] 34 51 65

``` r
summary(smooth)$r.squared
```

    [1] 0.1409506

``` r
band <- data.frame(ages, predict(smooth, ages,
                                 interval = "confidence"))
ggplot(band, aes(age)) +
  geom_vline(xintercept = c(18, knots, 80), linetype = "dotted") +
  geom_point(data = by_age, aes(y = dbp), alpha = 0.5, size = 1.3) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), fill = "#0f7981",
              alpha = 0.25) +
  geom_line(aes(y = fit), colour = "#0f7981", linewidth = 1.1) +
  labs(x = "Age (years)", y = "Diastolic pressure (mm Hg)")
```

{{% lectures/then %}}
Building the spline by hand
{{% /lectures/then %}}
{{% /lectures/code %}}

## The price of a wiggle

We did. There is another way: give the curve plenty of freedom and charge it for
wiggling. A **penalty** sets the exchange rate between running near the points
and staying calm. <a href="#fig-wiggle" class="quarto-xref">Figure 6</a> shows three rates on 300 people drawn by lot from
ours, few enough for trouble.

<figure id="fig-wiggle">
<img src="figures/fig-wiggle-1.svg" alt="Three panels of the same 300 dots. Too stiff: the solid curve is a nearly straight line that misses the hill. Too loose: the solid curve jerks up and down, chasing small clumps of points. About right: a smooth hill that stays close to the dashed curve from all the people." loading="lazy">
<figcaption>Figure 6: Curves from 300 people (solid) under three penalties. The dashed curve comes from everybody.</figcaption>
</figure>

A penalised curve's **effective degrees of freedom** are roughly the count of
free numbers it has spent. The stiff curve
spends 1, as a straight line does, and the loose one
19. The bottom one spends 3.4, with a
penalty that the computer chose from the data by a rule called REML.[^4] With
all 5,236 people it affords 6.1: more
people can pay for more shape.

A model that adds up such curves and other measurements is an **additive
model**. The price is that the data chose the shape you then describe, and a very
local feature may be smoothed away.

{{% lectures/deeper %}}
Penalised least squares, REML and the trace
<!--slot-->

Write the curve as a sum of basis functions, <span class="lc-nowrap">\(f(x) = \sum_j \beta_j b_j(x)\),</span>
and put the basis values of all people in a matrix <span class="lc-nowrap">\(X\).</span> A **penalised** fit
minimises

$$\lVert y - X\beta \rVert^2 + \lambda \int f''(x)^2 \, dx$$

The integral of the squared second derivative is large for a wiggly curve and 0
for a straight line. It is a quadratic form <span class="lc-nowrap">\(\beta^\top S \beta\),</span> so setting
the derivative to zero gives

$$\hat\beta = (X^\top X + \lambda S)^{-1} X^\top y$$

The fitted values are <span class="lc-nowrap">\(\hat y = H y\),</span> with

$$H = X (X^\top X + \lambda S)^{-1} X^\top$$

For ordinary least squares the trace of <span class="lc-nowrap">\(H\),</span> the sum of its diagonal, is the
number of coefficients. With a penalty it is a number in between, and that is
the effective degrees of freedom (here with 1 for the level).

**Choosing <span class="lc-nowrap">\(\lambda\).</span>** Read the penalty as a belief: the wiggly parts of
\(\beta\) are random draws whose variance shrinks as \(\lambda\) grows.
**Restricted maximum likelihood** (REML) picks the \(\lambda\) that makes the
data most probable after the unpenalised part, a straight line, has been
removed. With \(M\) unpenalised columns it minimises

$$(n - M) \log D + \log \lvert X^\top X + \lambda S \rvert - r \log \lambda$$

where \(D\) is the minimised value of the penalised sum of squares and \(r\) the
rank of <span class="lc-nowrap">\(S\).</span> Both claims can be checked against `mgcv`.

Another choice is to hide part of the data and see which \(\lambda\) predicts it
best, which is [cross-validation](/lectures/artificial-intelligence/workflow/)
or a shortcut to it.

{{% lectures/code %}}

``` r
X <- model.matrix(full) # a level and nine basis functions
S <- matrix(0, 10, 10)
S[-1, -1] <- full$smooth[[1]]$S[[1]]
XtX <- crossprod(X)
A <- solve(XtX + full$sp * S)
beta <- A %*% crossprod(X, bp$dbp)
c(gap = max(abs(beta - coef(full))),
  trace = sum(diag(A %*% XtX)), mgcv = sum(full$edf))
```

             gap        trace         mgcv 
    3.352476e-09 7.101931e+00 7.101931e+00 

``` r
values <- eigen(S, symmetric = TRUE)$values
rank <- sum(values > 1e-8 * max(values))
reml <- function(log_lambda) {
  P <- XtX + exp(log_lambda) * S
  b <- solve(P, crossprod(X, bp$dbp))
  D <- sum((bp$dbp - X %*% b)^2) +
    exp(log_lambda) * sum(b * (S %*% b))
  (nrow(X) - (10 - rank)) * log(D) +
    determinant(P)$modulus[1] - rank * log_lambda
}
c(ours = optimise(reml, c(-10, 15))$minimum,
  mgcv = unname(log(full$sp)))
```

          ours       mgcv 
    -0.1450704 -0.1375704 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(mgcv)
set.seed(1)
few <- bp[sample(nrow(bp), 300), ]
stiff <- gam(dbp ~ s(age, k = 20), data = few, sp = 1e5)
loose <- gam(dbp ~ s(age, k = 20), data = few, sp = 1e-5)
right <- gam(dbp ~ s(age, k = 20), data = few, method = "REML")
spent <- sapply(list(stiff = stiff, loose = loose, right = right),
                function(m) sum(m$edf) - 1) # without the level
spent
```

        stiff     loose     right 
     1.000189 18.926685  3.423916 

``` r
full <- gam(dbp ~ s(age), data = bp, method = "REML")
sum(full$edf) - 1
```

    [1] 6.101931

``` r
views <- c("Too stiff", "Too loose", "About right")
fits <- list(stiff, loose, right)
drawn <- do.call(rbind, lapply(1:3, function(i)
  data.frame(age = ages$age, dbp = predict(fits[[i]], ages),
             view = views[i])))
drawn$view <- factor(drawn$view, levels = views)
whole <- data.frame(age = ages$age, dbp = predict(full, ages))
ggplot(drawn, aes(age, dbp)) +
  geom_point(data = few, alpha = 0.3, size = 1) +
  geom_line(data = whole, linetype = "dashed") +
  geom_line(colour = "#8a4b00", linewidth = 1.2) +
  facet_wrap(~view, ncol = 1) +
  coord_cartesian(ylim = c(50, 95)) +
  labs(x = "Age (years)", y = "Diastolic pressure (mm Hg)")
```

{{% lectures/then %}}
Penalised least squares, REML and the trace
{{% /lectures/then %}}
{{% /lectures/code %}}

## Read the picture and its band

The doctor wants the coefficients. They are weights of building blocks, and mean
nothing one at a time. Read a curve like a growth chart: go to an age, look up.

{{% lectures/table id="tbl-read" %}}
<div class="table-scroll">

| Age | Average (mm Hg) | 95% interval |
|----:|----------------:|-------------:|
|  20 |            65.1 | 64.2 to 66.0 |
|  35 |            73.9 | 73.2 to 74.7 |
|  50 |            78.0 | 77.2 to 78.7 |
|  65 |            73.3 | 72.6 to 74.1 |
|  80 |            65.8 | 64.7 to 66.8 |

</div>
<!--slot-->
Table 1: The additive model's curve at five ages.
{{% /lectures/table %}}

Each interval holds plausible values for the average at that age (95%
confidence), not for one person, who may be far from it. A clinic often asks for
a difference.

{{% lectures/walkthrough id="3" %}}
How much lower is the average at 70 than at 50?
<!--slot-->

1.  Read the curve at 50 and at 70, in mm Hg.

    77.953 and 70.597

2.  Subtract.

    77.953 − 70.597 = 7.356

3.  Go 1.96 standard errors of the difference to each side. The computer works
    that standard error out from the fitted curve.

    7.356 ± 1.96 × 0.557

{{% lectures/result %}}

The average at 70 is lower by 7.4 mm Hg, with plausible values from
6.3 to 8.4 (a 95%
confidence interval).

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
two <- predict(full, data.frame(age = c(50, 70)),
               type = "lpmatrix")
gap <- two[2, ] - two[1, ]
c(at = two %*% coef(full),
  difference = sum(gap * coef(full)),
  se = sqrt(drop(gap %*% vcov(full) %*% gap)))
```

           at1        at2 difference         se 
    77.9530850 70.5971431 -7.3559419  0.5572285 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That compares different people. It is not what will happen to your patient over
the next twenty years.

{{% lectures/takeaway %}}

Read a curve by its picture and its band, not by its coefficients.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Testing the bend, wider bands, men and women, past the data
<!--slot-->

**Is the bend more than chance?** A plot of what a straight line leaves over,
as in [The Country That Bends the Line](/lectures/statistics/diagnostics/),
shows a bend before any test does. For the test: a straight line is a special
case of a
natural spline, so the two models can be compared by the drop in squared error,
as in [One Model Underneath](/lectures/statistics/linear-model/).

F is 284 on 3 and 5,231 degrees of
freedom. It takes for granted roughly equal scatter at all ages, which holds
well enough (10 to 12 mm Hg from one age band
to another), and independent people. The survey in fact drew people in
[clusters](/lectures/statistics/dependence/), which all our intervals ignore, so
they may be somewhat too narrow. A small p counts against the straight line; it does not say that this
spline is right.
Do not use the test to decide whether to keep the bend and then report as if
you had not looked.

**Which band?** The shading is **pointwise**: at each single age the interval is
built to catch the truth 95 times in 100. A band that catches the *whole* curve
that often must be wider. We can find how much wider by drawing many plausible
curves and noting how far each strays at its worst age.

Use 3.0 standard errors in place of 1.96 when the claim is about
the shape as a whole.

**Two curves.** An [interaction](/lectures/statistics/linear-model/) between a
curve and a group is a curve for each group.

The two hills differ by more than chance would easily make
(p = 0.0003).
Men peak at 47, women at
51, and the curves are up to
6 mm Hg apart.

**Which curve predicts best?** Ten times over, fit on nine tenths of the people
and predict the other tenth.

The typical miss for a new person, in mm Hg, barely separates the three curves,
and all beat the line. [Overfitting](/lectures/artificial-intelligence/algorithms/)
would show here as a flexible model doing worse on the hidden tenth.

**Does the hill depend on a few choices?** Leaving out readings below 40, or the
people aged 80 and over, or everybody on medicine, barely moves the top of the
hill.

**Past the data.** Beyond its data a polynomial can lose its head altogether.

Fit powers up to the sixth on people of 30 to 70 only, and it answers
137 mm Hg at 18 and 106 at 80, where the real averages
are 64 and 66. Any **extrapolation**, reading a
curve past its data, rests on the assumed shape alone. A natural spline
continues straight, which is calm and may still be wrong, as when
[survival curves are stretched](/lectures/health-economics/survival/).
*Fractional polynomials* are another family of bends, built from a few chosen
powers such as the square root or the reciprocal. There is no agreed best way to
choose the shape of a measurement's effect.[^5] Choosing shapes and
columns from the data has a price that
[Does It Work in Budapest?](/lectures/statistics/selection/) takes up.

{{% lectures/code %}}

``` r
test <- anova(line, smooth)
test
```

    Analysis of Variance Table

    Model 1: dbp ~ age
    Model 2: dbp ~ ns(age, 4)
      Res.Df    RSS Df Sum of Sq      F    Pr(>F)    
    1   5234 752344                                  
    2   5231 647009  3    105335 283.87 < 2.2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
band_of_age <- cut(bp$age, c(17, 29, 39, 49, 59, 69, 80))
spread <- tapply(resid(smooth), band_of_age, sd)
round(spread, 1)
```

    (17,29] (29,39] (39,49] (49,59] (59,69] (69,80] 
        9.9    11.0    11.0    11.3    11.7    11.7 

``` r
library(MASS)
grid <- predict(full, ages, type = "lpmatrix")
set.seed(1)
curves <- mvrnorm(10000, coef(full), vcov(full))
se <- sqrt(rowSums((grid %*% vcov(full)) * grid))
strays <- abs(grid %*% (t(curves) - coef(full))) / se
wider <- quantile(apply(strays, 2, max), 0.95)
wider
```

         95% 
    2.968015 

``` r
bp$sex <- factor(bp$sex)
alike <- lm(dbp ~ ns(age, 4) + sex, data = bp)
apart <- lm(dbp ~ ns(age, 4) * sex, data = bp)
anova(alike, apart)
```

    Analysis of Variance Table

    Model 1: dbp ~ ns(age, 4) + sex
    Model 2: dbp ~ ns(age, 4) * sex
      Res.Df    RSS Df Sum of Sq      F    Pr(>F)    
    1   5230 633225                                  
    2   5226 630652  4      2573 5.3303 0.0002784 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
men <- predict(apart, data.frame(ages, sex = "male"))
women <- predict(apart, data.frame(ages, sex = "female"))
c(men = ages$age[which.max(men)],
  women = ages$age[which.max(women)])
```

      men women 
       47    51 

``` r
max(abs(men - women))
```

    [1] 5.749997

``` r
set.seed(1)
fold <- sample(rep(1:10, length.out = nrow(bp)))
miss <- function(fit) {
  squared <- unlist(lapply(1:10, function(i) {
    model <- fit(bp[fold != i, ])
    (bp$dbp[fold == i] - predict(model, bp[fold == i, ]))^2
  }))
  sqrt(mean(squared))
}
typical <- c(
  line = miss(function(d) lm(dbp ~ age, d)),
  three_groups = miss(function(d) lm(dbp ~ three, d)),
  squared = miss(function(d) lm(dbp ~ poly(age, 2), d)),
  spline = miss(function(d) lm(dbp ~ ns(age, 4), d)),
  additive = miss(function(d)
    gam(dbp ~ s(age), data = d, method = "REML")))
round(typical, 2)
```

            line three_groups      squared       spline     additive 
           11.99        11.54        11.14        11.13        11.13 

``` r
top <- function(d) {
  fit <- predict(lm(dbp ~ ns(age, 4), data = d), ages)
  c(age = ages$age[which.max(fit)], top = max(fit), at80 = fit[[63]])
}
round(rbind(all = top(bp),
            no_low = top(bp[bp$dbp >= 40, ]),
            under_80 = top(bp[bp$age < 80, ]),
            untreated = top(bp[bp$treated %in% 0, ])), 1)
```

              age  top at80
    all        50 78.3 65.6
    no_low     50 78.3 66.4
    under_80   49 78.2 64.9
    untreated  50 77.2 66.4

``` r
middle <- bp[bp$age >= 30 & bp$age <= 70, ]
sixth <- lm(dbp ~ poly(age, 6), data = middle)
wild <- predict(sixth, data.frame(age = c(18, 80)))
wild
```

           1        2 
    137.2310 105.9555 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
chosen <- data.frame(age = c(20, 35, 50, 65, 80))
p <- predict(full, chosen, se.fit = TRUE)
read <- data.frame(chosen, fit = p$fit,
                   low = p$fit - 1.96 * p$se.fit,
                   high = p$fit + 1.96 * p$se.fit)
round(read, 1)
```

      age  fit  low high
    1  20 65.1 64.2 66.0
    2  35 73.9 73.2 74.7
    3  50 78.0 77.2 78.7
    4  65 73.3 72.6 74.1
    5  80 65.8 64.7 66.8

``` r
knitr::kable(
  data.frame(read$age, num(read$fit, 1),
             paste(num(read$low, 1), "to", num(read$high, 1))),
  col.names = c("Age", "Average (mm Hg)", "95% interval"),
  align = "rrr", row.names = FALSE)
```

{{% lectures/then %}}
How much lower is the average at 70 than at 50?
{{% /lectures/then %}}
{{% lectures/then %}}
Testing the bend, wider bands, men and women, past the data
{{% /lectures/then %}}
{{% /lectures/code %}}

## Thin, heavy, and nine years later

The doctor has one more straight line. "Body mass index and death. Nothing
there either." (The body mass index, BMI, is weight in kilograms divided by
height in metres, twice.)

These are other real people: US adults of 40 to 79, examined by the same survey
from 2005 to 2010 and followed to the end of 2019. We ask
who died within nine years, holding age and sex equal, with
[logistic regression](/lectures/biostatistics/glm/) (a model for the risk of a
yes-or-no event) and a bendable curve for BMI.

Of 9,109 people, 1,169 died in that time
(25, followed a little short of nine years, count as alive). The straight
line finds little: with no straight-line trend at all, one
this steep would turn up in about 10 studies in 100
(p = 0.10).

The curve finds a great deal. For a man of 60 it puts the risk at
30% with a BMI of 18, lowest near 28 at about
12%, and 22% at 45. In the upper panel of
<a href="#fig-bmi" class="quarto-xref">Figure 7</a> it is a lopsided U, often called a J, and its arms cancel in a straight
line.

<figure id="fig-bmi">
<img src="figures/fig-bmi-1.svg" alt="Two panels of risk against body mass index from 17 to 45. Upper, everybody: a solid curve starts above 30 percent at the thin end, falls steeply to about 12 percent in the upper twenties and rises to above 20 percent at 45, while a dashed straight-model line rises only slightly. Lower, never smokers without heart disease: the curve starts low, around 7 percent, and rises gently and steadily, with no left arm." loading="lazy">
<figcaption>Figure 7: Risk of death within nine years for a man of 60, with 95% bands. Above also the straight-line model (dashed). US adults, 2005 to 2010.</figcaption>
</figure>

Now the caution. Illness can make people lose weight before it kills them.
Smokers tend to be thinner:
48 in 100 of
those with a BMI of 20 or less smoked at the time, against
19
in 100 of those from 25 to 30.

So we fit again on the 4,173 who had never smoked and had no
known heart disease at the start. In the lower panel the left arm is gone: the
curve runs from about
7% at a BMI of 18
up to 12% at 45.
Trust its thin end little, since only 92 of them had a BMI of 20 or
less, and 6 died. A much larger pooled study, kept to
never-smokers without long-term illness who had survived five years, found death
rates lowest at a BMI of 20 to 25, and higher on both sides.[^6]

The shape depends on who is in the sample. No curve here says what anybody
should weigh: none can tell a weight that harms from an illness that changes the
weight.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
sum(cohort$died == 0 & cohort$months < 108) # followed a bit short
```

    [1] 25

``` r
cohort <- cohort[!is.na(cohort$bmi), ]
c(people = nrow(cohort), dead = sum(cohort$dead))
```

    people   dead 
      9109   1169 

``` r
straight <- glm(dead ~ bmi + age + sex, binomial, data = cohort)
coef(summary(straight))["bmi", ]
```

       Estimate  Std. Error     z value    Pr(>|z|) 
    0.008508339 0.005239695 1.623823369 0.104413511 

``` r
bent <- gam(dead ~ s(bmi) + age + sex, family = binomial,
            data = cohort, method = "REML")
man <- data.frame(bmi = c(18, 22, 25, 28, 35, 40, 45),
                  age = 60, sex = "male")
round(100 * predict(bent, man, type = "response"), 1)
```

       1    2    3    4    5    6    7 
    30.1 16.3 13.0 12.4 14.7 18.3 22.4 

``` r
healthy <- cohort[which(cohort$smoking == "never" &
                          cohort$heart == 0), ]
c(people = nrow(healthy), dead = sum(healthy$dead))
```

    people   dead 
      4173    305 

``` r
thin <- healthy$bmi <= 20
c(thin = sum(thin), dead = sum(healthy$dead[thin]))
```

    thin dead 
      92    6 

``` r
bent_healthy <- gam(dead ~ s(bmi) + age + sex, family = binomial,
                    data = healthy, method = "REML")
round(100 * predict(bent_healthy, man, type = "response"), 1)
```

       1    2    3    4    5    6    7 
     6.7  7.3  7.8  8.4  9.7 10.8 12.0 

``` r
span <- data.frame(bmi = seq(17, 45, 0.25), age = 60, sex = "male")
views <- c("Everybody", "Never smoked, no heart disease")
curve_of <- function(model, view) {
  p <- predict(model, span, se.fit = TRUE)
  data.frame(bmi = span$bmi, risk = plogis(p$fit),
             low = plogis(p$fit - 1.96 * p$se.fit),
             high = plogis(p$fit + 1.96 * p$se.fit),
             view = factor(view, levels = views))
}
two_panels <- rbind(curve_of(bent, views[1]),
                    curve_of(bent_healthy, views[2]))
flat_one <- data.frame(bmi = span$bmi,
  risk = predict(straight, span, type = "response"),
  view = factor(views[1], levels = views))
ggplot(two_panels, aes(bmi, risk)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.25) +
  geom_line(colour = "#0f7981", linewidth = 1.1) +
  geom_line(data = flat_one, linetype = "dashed", linewidth = 0.9) +
  facet_wrap(~view, ncol = 1) +
  scale_y_continuous(labels = function(y) paste0(100 * y, "%"),
                     limits = c(0, NA)) +
  labs(x = "Body mass index", y = "Dead within 9 years")
```

{{% /lectures/code %}}

## What we tell the doctor

> Age has plenty to do with diastolic pressure in these adults: the average goes
> from about 64 mm Hg at 18 up to
> 78 around 50 and down to
> 66 at 80. A straight line cannot
> say so, and two age groups hardly can. Keep measurements as numbers, let them
> bend, and show the curve with its band. It compares people; it does not follow
> one.

The statistician nods. Pressure is a measurement. What about things that we
count, such as how many children one sick child infects?
That is [One Child, Thirty Others](/lectures/statistics/counts/).

[^1]: Franklin, S. S., Gustin, W., Wong, N. D., Larson, M. G., Weber,
    M. A., Kannel, W. B., & Levy, D. (1997). Hemodynamic patterns of age-related
    changes in blood pressure: the Framingham Heart Study. *Circulation*, 96(1),
    308-315. <https://doi.org/10.1161/01.cir.96.1.308>

[^2]: Altman, D. G., & Royston, P. (2006). The cost of dichotomising
    continuous variables. *BMJ*, 332(7549), 1080.
    <https://doi.org/10.1136/bmj.332.7549.1080>. More in Royston, P., Altman,
    D. G., & Sauerbrei, W. (2006). Dichotomizing continuous predictors in
    multiple regression: a bad idea. *Statistics in Medicine*, 25(1), 127-141.
    <https://doi.org/10.1002/sim.2331>

[^3]: Perperoglou, A., Sauerbrei, W., Abrahamowicz, M., & Schmid, M.
    (2019). A review of spline function procedures in R. *BMC Medical Research
    Methodology*, 19, 46. <https://doi.org/10.1186/s12874-019-0666-3>

[^4]: REML stands for restricted maximum likelihood. Wood, S. N. (2011). Fast
    stable restricted maximum likelihood and marginal likelihood estimation of
    semiparametric generalized linear models. *Journal of the Royal Statistical
    Society: Series B*, 73(1), 3-36.
    <https://doi.org/10.1111/j.1467-9868.2010.00749.x>

[^5]: Sauerbrei, W., Perperoglou, A., Schmid, M., and others (2020).
    State of the art in selection of variables and functional forms in
    multivariable analysis: outstanding issues. *Diagnostic and Prognostic
    Research*, 4, 3. <https://doi.org/10.1186/s41512-020-00074-3>

[^6]: The Global BMI Mortality Collaboration (2016). Body-mass index and
    all-cause mortality: individual-participant-data meta-analysis of 239
    prospective studies in four continents. *The Lancet*, 388(10046), 776-786.
    <https://doi.org/10.1016/S0140-6736(16)30175-1>
