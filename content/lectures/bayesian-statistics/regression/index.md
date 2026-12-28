---
title: A Line with a Doubt
description: >-
  The doctor asks how fast blood pressure rises with age, and what to expect for
  one person. A Bayesian line answers with a cloud of lines, and shows that
  knowing the average well says little about the next one.
date: 2022-10-15T00:00:00.000Z
weight: 50
tags:
  - regression
  - uncertainty
  - r
math: true
aliases:
  - /lectures/bayes/regression/
  - /lectures/bayes/regression/slide/
params:
  kind: lecture
---


A woman of sixty is waiting at the heart clinic to have her blood pressure
taken. Before anyone puts the cuff on her, the doctor stops you. "Write down
what it will read," says the doctor. "And tell me how fast pressure rises with
age. Everybody knows that it does."

You are new, and the clinic's [numbers are yours](/lectures/bayesian-statistics/updating/).
The folder of 303 records of patients examined at the Cleveland Clinic in the
1980s has an age, a sex and one blood pressure for each, but no height or weight.
So we use US adults examined in 2017 and 2018 for the health survey
NHANES.[^1] They are not our patients, and we ignore the survey's weights,
so the results speak of those examined and not of all US adults.

Of its 5,533 adults, 5,250 have a blood
pressure, and 5,179 of these also have a **body mass index**, which
is weight in kilograms divided by height in metres, squared. The pressure is the
**systolic** one, the upper number, in mm Hg.

We want the average at every age and the next single woman too. For that we draw
a [straight line](/lectures/biostatistics/cor/) with the
[program we tested](/lectures/bayesian-statistics/computation/).

{{% lectures/code %}}

``` r
bp <- read.csv("../../data/bp.csv") # US adults, not our patients
d <- bp[!is.na(bp$sbp) & !is.na(bp$bmi), ]
d$age10 <- (d$age - 50) / 10   # decades from age 50
d$male <- as.numeric(d$sex == "male")
d$bmi5 <- (d$bmi - 30) / 5     # steps of 5 from 30
c(adults = nrow(bp), with_both = nrow(d))
```

       adults with_both 
         5533      5179 

{{% /lectures/code %}}

## Fifteen people, three answers

A study often starts small. So draw 15 of the adults at random, and lay through
them the line that misses them least, known as **least squares**. Its **tilt**,
or slope, is what ten more years of age add to the line.

The tilt comes out at 7.2 mm Hg. Draw another 15 and it is
−0.4. A third draw gives 8.1.

Each of these lines looks as definite as the others, although 15 people cannot
settle the tilt. We would rather have all the lines that could be true, each with
how much to believe it. That collection is the **posterior**, meaning what to
believe after seeing the data, and it starts from the **prior**, what we
believed before.

{{% lectures/code %}}

``` r
draw15 <- function(seed) {
  set.seed(seed)
  d[sample(nrow(d), 15), ]
}
slopes <- sapply(1:3, function(seed) {
  coef(lm(sbp ~ age10, data = draw15(seed)))[2]
})
round(slopes, 1)
```

    age10 age10 age10 
      7.2  -0.4   8.1 

{{% /lectures/code %}}

## Lines before any data

A line needs a **level**, its pressure at one chosen age, and a tilt. We count
age from 50, so that the level speaks of 50-year-olds. Counted from birth, it
would be the pressure of a newborn, read off a line drawn through adults.

We take the mild priors of
[Where Beliefs Come From](/lectures/bayesian-statistics/priors/). Under them an average at 50 below
105 or above 145 mm Hg would surprise us, and so would ten years that add or
take off more than 10. We did not adjust them to the three lines above.

<figure id="fig-priors">
<img src="figures/fig-priors-1.svg" alt="Forty straight lines over ages 18 to 80 in a broad band between about 90 and 170 mm Hg, some rising and some falling." loading="lazy">
<figcaption>Figure 1: Forty lines from the prior, drawn before any data.</figcaption>
</figure>

In <a href="#fig-priors" class="quarto-xref">Figure 1</a> pressure may fall with age as readily as rise, so the data have to
settle the direction. No line strays anywhere near zero.

{{% lectures/deeper %}}
The model and its priors, written out
<!--slot-->

Each person's pressure lies around the line in a bell curve whose standard
deviation \(\sigma\) is the **spread**:

$$y_i \sim \text{Normal}(\alpha + \beta a_i, \; \sigma)$$

Here \(a_i\) is age in decades from 50, and the survey records every age above
80 as 80. Our priors are

$$\alpha \sim \text{Normal}(125, 10)$$

$$\beta \sim \text{Normal}(0, 5)$$

$$\log \sigma \sim \text{Normal}(\log 18, \, 0.4)$$

In the fuller model below, the prior of \(\beta\) is used for every tilt and
difference.

One detail of `brms`: it centres all predictors itself, so its prior for the
`Intercept` sits at the **average** of the predictors. In the whole file the
average age is 49.7, as good as 50. The reported intercept
is the level where every column is zero. Centring also loosens the tie between
level and tilt that made the ridge in
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
set.seed(5)
drawn <- data.frame(level = rnorm(40, 125, 10),
                    tilt = rnorm(40, 0, 5))
drawn$young <- drawn$level + drawn$tilt * (18 - 50) / 10
drawn$old <- drawn$level + drawn$tilt * (80 - 50) / 10
ggplot(drawn) +
  geom_segment(aes(x = 18, xend = 80, y = young, yend = old),
               colour = "#0f7981", alpha = 0.5) +
  labs(x = "Age (years)", y = "Pressure (mm Hg)")
```

{{% /lectures/code %}}

## A cloud of lines

Now the program, Stan, sees the first 15 people. A line is believed as much as
the prior allowed it, multiplied by its **likelihood**, which is how probably
people scattered around that line would give these 15 readings. Stan returns
4,000 lines, and the more believable a line is, the more often one like it turns
up.

<figure id="fig-cloud">
<img src="figures/fig-cloud-1.svg" alt="Two panels of pressure against age. In the upper panel, 15 dots and a wide bundle of lines that fans out at both ends. In the lower panel, 5,179 dots and a hundred lines so close together that they look like one thick line rising with age." loading="lazy">
<figcaption>Figure 2: A hundred believable lines from 15 people, and a hundred from 5,179. Dots are people; some lie off the scale.</figcaption>
</figure>

The upper panel of <a href="#fig-cloud" class="quarto-xref">Figure 2</a> is the answer for 15 people: a cloud of lines,
widest at the ends. The middle tilt is 5.5 mm Hg for ten
years, with a 95% **credible interval** from 0.5 to
10.4. Given the model and the prior, the tilt lies in that
range with a probability of 95%.

Least squares said 7.2. The prior pulled it down, and a
shortcut shows how hard.

{{% lectures/walkthrough id="1" %}}
How far does the prior pull the tilt of 15 people?
<!--slot-->

1.  Least squares gives a tilt and its give or take, the **standard error**.

    7.2, give or take 2.65

2.  A source that wavers less counts for more, so its weight is 1 divided by its
    give or take, squared. The prior says 0, give or take 5.

    prior: 1 / 5² = 0.040

    data: 1 / 2.65² = 0.142

3.  Take the weighted average of the prior's 0 and the data's 7.2.

    (0.040 x 0 + 0.142 x 7.2) /
    0.182 = 5.6

{{% lectures/result %}}

The tilt moves from 7.2 to about 5.6. Stan, which
also treats the spread as unknown, says 5.5.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{tilt} = \frac{w_0 \cdot 0 + w_1 b}{w_0 + w_1}$$

<span class="lc-nowrap">\(w_0 = 1/5^2\),</span> <span class="lc-nowrap">\(w_1 = 1/\text{se}^2\),</span> and \(b\) is the least squares
tilt. It is exact if the spread is known.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
line15 <- coef(summary(lm(sbp ~ age10, data = few)))
# rounded as in the steps, so that they can be redone by hand
b <- round(line15["age10", "Estimate"], 1)
se <- round(line15["age10", "Std. Error"], 2)
weight <- c(prior = 1 / 5^2, data = 1 / se^2)
pulled <- sum(weight * c(0, b)) / sum(weight)
round(c(b = b, se = se, weight, pulled = pulled,
        doubt = 1 / sqrt(sum(weight))), 3)
```

         b     se  prior   data pulled  doubt 
     7.200  2.650  0.040  0.142  5.621  2.341 

``` r
# the same weights for everybody
se_all <- coef(summary(lm(sbp ~ age10, data = d)))[2, 2]
share <- (1 / 5^2) / (1 / se_all^2)
share # the prior's weight beside the data's
```

    [1] 0.0006808301

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is the weighted average of
[Curves That Stay in the Family](/lectures/bayesian-statistics/families/), for a tilt instead
of a mean. With all 5,179 adults the tilt is 5.2
(5.0 to 5.5), so this time the prior pulled the right way. That
is partly luck, because a prior centred on zero would also drag down a true tilt
of 10. What we can rely on is that it stops 15 people from claiming something
wild.

In the lower panel the cloud has closed into what looks like one line. There the
prior weighs about one part in 1,500 of what the data
weigh, and least squares gives nearly the same answer.

{{% lectures/deeper %}}
With a flat prior you get least squares back
<!--slot-->

If the prior is flat for the level, for every tilt and for <span class="lc-nowrap">\(\log \sigma\),</span>
the posterior needs no engine. It is the conjugate sum with an unknown spread of
[Curves That Stay in the Family](/lectures/bayesian-statistics/families/), now for a line. The
coefficients follow a t distribution centred on least squares, with its standard
errors, so the 95% credible intervals equal its confidence intervals, and the
range for a new person equals its prediction interval.[^2] We check this in
base R, and compare our weak priors with it.

The two ranges differ only by the luck of 4,000 draws, and no estimate from
Stan differs from least squares by more than 0.1
mm Hg.

{{% lectures/code %}}

``` r
least <- lm(sbp ~ age10 * male + bmi5, data = d)
set.seed(4)
df <- least$df.residual
s2 <- df * sigma(least)^2 / rchisq(4000, df) # spread, unknown
z <- matrix(rnorm(4000 * 5), 4000)
beta <- sweep(z %*% chol(vcov(least)) * sqrt(s2) / sigma(least),
              2, coef(least), "+")
# a woman of 60 with body mass index 30
x60 <- c(1, 1, 0, 0, 0)
her <- data.frame(age10 = 1, male = 0, bmi5 = 0)
next_flat <- beta %*% x60 + rnorm(4000, 0, sqrt(s2))
rbind(flat = quantile(next_flat, c(0.025, 0.975)),
      lm = predict(least, her, interval = "prediction")[, 2:3])
```

             2.5%    97.5%
    flat 99.69769 164.9612
    lm   99.09597 165.4165

``` r
round(cbind(lm = coef(least), stan = fixef(fit)[, 1]), 2)
```

                    lm   stan
    (Intercept) 125.59 125.59
    age10         6.66   6.65
    male          1.86   1.85
    bmi5          1.90   1.90
    age10:male   -3.03  -3.02

``` r
gap <- max(abs(coef(least) - fixef(fit)[, 1]))
gap
```

    [1] 0.01670408

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
suppressPackageStartupMessages(library(brms))
priors <- c(prior(normal(125, 10), class = Intercept),
            prior(normal(0, 5), class = b),
            prior(lognormal(log(18), 0.4), class = sigma))
# everybody: each sex its own slope, and body mass index
fit <- brm(sbp ~ age10 * male + bmi5, data = d, prior = priors,
           chains = 4, iter = 2000, cores = 1, seed = 1,
           refresh = 0, silent = 2)
fixef(fit)
```

                 Estimate Est.Error        Q2.5      Q97.5
    Intercept  125.594905 0.3207591 124.9623436 126.209002
    age10        6.651107 0.1789087   6.2926631   6.988334
    male         1.850666 0.4782259   0.9025262   2.814345
    bmi5         1.895222 0.1597709   1.5791572   2.209453
    age10:male  -3.015826 0.2503736  -3.4949209  -2.521580

``` r
few <- draw15(1)
# the same compiled program, age only
small <- update(fit, formula. = sbp ~ age10, newdata = few,
                recompile = FALSE, chains = 4, iter = 2000,
                cores = 1, seed = 2, refresh = 0, silent = 2)
whole <- update(small, newdata = d, recompile = FALSE,
                chains = 4, iter = 2000, cores = 1, seed = 3,
                refresh = 0, silent = 2)
slope15 <- fixef(small)["age10", c("Estimate", "Q2.5", "Q97.5")]
slope_all <- fixef(whole)["age10", c("Estimate", "Q2.5", "Q97.5")]
round(rbind(fifteen = slope15, everybody = slope_all), 2)
```

              Estimate Q2.5 Q97.5
    fifteen       5.50 0.51 10.37
    everybody     5.22 4.96  5.47

``` r
bundle <- function(f, name) {
  w <- as.matrix(f)[seq(40, 4000, 40),
                    c("b_Intercept", "b_age10")]
  data.frame(young = w[, 1] + w[, 2] * (18 - 50) / 10,
             old = w[, 1] + w[, 2] * (80 - 50) / 10,
             who = name)
}
names2 <- c("15 people", paste(num(nrow(d)), "people"))
clouds <- rbind(bundle(small, names2[1]),
                bundle(whole, names2[2]))
dots <- rbind(data.frame(few[, c("age", "sbp")], who = names2[1]),
              data.frame(d[, c("age", "sbp")], who = names2[2]))
dots$who <- factor(dots$who, names2)
clouds$who <- factor(clouds$who, names2)
size <- ifelse(dots$who == names2[1], 2.5, 0.5)
dark <- ifelse(dots$who == names2[1], 0.9, 0.1)
ggplot(clouds) +
  geom_point(data = dots, aes(age, sbp), size = size,
             alpha = dark) +
  geom_segment(aes(x = 18, xend = 80, y = young, yend = old),
               colour = "#0f7981", alpha = 0.15) +
  facet_wrap(~who, ncol = 1) +
  coord_cartesian(ylim = c(80, 180)) +
  labs(x = "Age (years)", y = "Pressure (mm Hg)")
```

{{% lectures/then %}}
How far does the prior pull the tilt of 15 people?
{{% /lectures/then %}}
{{% lectures/then %}}
With a flat prior you get least squares back
{{% /lectures/then %}}
{{% /lectures/code %}}

## Men and women get their own lines

[One Model Underneath](/lectures/statistics/linear-model/) found in this survey
that men have the higher pressure when young and women when old. So each sex
gets its own tilt, and body mass index comes in too. As there, each number
compares people who are alike in the other things. This first model gives
everybody the same scatter around the line.

{{% lectures/table %}}
<div class="table-scroll">

| What                   | mm Hg |   95% interval |
|:-----------------------|------:|---------------:|
| Woman of 50, index 30  | 125.6 | 125.0 to 126.2 |
| Ten years older: women |  +6.7 |     6.3 to 7.0 |
| Ten years older: men   |  +3.6 |     3.3 to 4.0 |
| Man, not woman, at 50  |  +1.8 |     0.9 to 2.8 |
| Index 5 higher         |  +1.9 |     1.6 to 2.2 |

</div>
<!--slot-->
The first row is a pressure, the others are differences. Index: body mass index.
{{% /lectures/table %}}

Women's pressure is higher by 6.7 mm Hg for each ten years of
age, men's by 3.6. Men start higher, and the lines cross at about
56.

Given this model, the probability that
the women's line is steeper than the men's by more than 2.5 mm Hg for ten years
is about 98 in 100, a sentence that no p-value can say.

It does not let us say that age *causes* this rise, or that anyone's pressure
will climb by that much each decade, because these are different people measured
once. Many of the older ones take medicine that lowers pressure, and the oldest are
those who lived that long. Some studies did follow the same people. In one long
study, systolic pressure in people without treatment rose in a straight line from
30 to 84.[^3] An analysis of four studies found a steeper rise in
women.[^4]

{{% lectures/code %}}

``` r
w <- as.matrix(fit)
middle <- function(v) {
  unname(quantile(v, c(0.5, 0.025, 0.975)))
}
women <- middle(w[, "b_age10"])
men <- middle(w[, "b_age10"] + w[, "b_age10:male"])
rows <- rbind(
  level = middle(w[, "b_Intercept"]), women = women, men = men,
  male = middle(w[, "b_male"]), bmi = middle(w[, "b_bmi5"]))
round(rows, 2)
```

            [,1]   [,2]   [,3]
    level 125.60 124.96 126.21
    women   6.65   6.29   6.99
    men     3.64   3.29   3.99
    male    1.85   0.90   2.81
    bmi     1.90   1.58   2.21

``` r
steeper <- mean(-w[, "b_age10:male"] > 2.5)
cross <- 50 - 10 * median(w[, "b_male"] / w[, "b_age10:male"])
c(steeper = steeper, cross = cross)
```

     steeper    cross 
     0.97975 56.12926 

{{% /lectures/code %}}

## The average woman, and the one waiting

"Never mind the lines," says the doctor. "She is sitting there. What will the
cuff say?" We suppose that her body mass index is 30.

{{% lectures/walkthrough id="2" %}}
Where will the next woman of 60 land?
<!--slot-->

1.  Read the average off the women's line: the level at 50, plus one step of
    ten years.

    125.6 + 6.7 = 132.3

2.  We doubt where the line runs there, typically by 0.4 mm Hg.
    The women themselves lie around it, typically by 16.9, the
    spread.

3.  The two add up as squares, and the doubt about the line all but vanishes.

    √(0.4² + 16.9²) = 16.9

4.  In a bell curve, 95 in 100 lie within 1.96 times that of the middle.

    132.3 ± 33

{{% lectures/result %}}

The average of such women is 132.3 mm Hg
(131.5 to 133.0). The next one woman could be anywhere from about
99 to 165.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$s_{\text{next}} = \sqrt{s_{\text{line}}^2 + \sigma^2}$$

\(s_{\text{line}}\) is the doubt about the average at her age, \(\sigma\) the
spread of people around the line. The engine does this draw by draw, and gets
100 to 165.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
who <- data.frame(age10 = 1, male = 0, bmi5 = 0)
set.seed(6)
average <- posterior_epred(fit, newdata = who)  # the line there
one <- posterior_predict(fit, newdata = who)    # plus a person
level <- median(w[, "b_Intercept"])
step <- median(w[, "b_age10"])
spread <- median(w[, "sigma"])
doubt <- sd(average)
total <- sqrt(doubt^2 + spread^2)
middle60 <- round(level, 1) + round(step, 1)
by_hand <- middle60 + c(-1.96, 1.96) * total
round(rbind(average = middle(average), next_one = middle(one)), 1)
```

              [,1]  [,2]  [,3]
    average  132.3 131.5 133.0
    next_one 132.1 100.1 165.2

``` r
round(c(doubt = doubt, spread = spread, total = total), 2)
```

     doubt spread  total 
      0.37  16.91  16.91 

``` r
round(by_hand)
```

    [1]  99 165

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/keynumber %}}
99 to 165
<!--slot-->

mm Hg is where this first model expects the next woman of 60, with 95%
probability.

{{% /lectures/keynumber %}}

So there are two doubts, and more data treats them very differently. We can ask
both clouds of <a href="#fig-cloud" class="quarto-xref">Figure 2</a> about a person of 60.

{{% lectures/table %}}
<div class="table-scroll">

| At age 60       |  15 people | 5,179 people |
|:----------------|-----------:|-------------:|
| The average     | 115 to 131 |   131 to 132 |
| The next person |  89 to 158 |    98 to 167 |

</div>
<!--slot-->
95% ranges of systolic pressure, in mm Hg.
{{% /lectures/table %}}

This draw of 15 runs low, and its range for the average only just reaches the one
from everybody, which has shrunk to a sliver. The range for one person
stays tens of mm Hg wide, however many we count.

{{% lectures/code %}}

``` r
sixty <- data.frame(age10 = 1)
ask <- function(f) {
  set.seed(7)
  list(average = middle(posterior_epred(f, newdata = sixty)),
       one = middle(posterior_predict(f, newdata = sixty)))
}
a15 <- ask(small)
a_all <- ask(whole)
round(rbind(a15$average, a15$one, a_all$average, a_all$one), 1)
```

          [,1]  [,2]  [,3]
    [1,] 123.0 114.9 131.2
    [2,] 123.1  88.9 158.5
    [3,] 131.5 131.0 132.1
    [4,] 131.6  98.0 166.7

{{% /lectures/code %}}

## One spread does not fit all ages

Our model gave a woman of 25 and a woman of 75 the same spread,
17 mm Hg. If that is right, about 5 in 100 people should fall
outside their own 95% range at every age.

The counts in <a href="#tbl-outside" class="quarto-xref">Table 1</a> say otherwise, with too few of the young outside and
too many of the old. So we let the spread have a line of its own, which may grow
or shrink with age.

{{% lectures/table id="tbl-outside" %}}

<div class="table-scroll">

| Age         | One spread | Growing spread |
|:------------|-----------:|---------------:|
| 18 to 39    |        1.3 |            3.6 |
| 40 to 59    |        5.6 |            6.2 |
| 60 and over |        9.4 |            4.4 |

</div>

<!--slot-->
Table 1: People out of 100 who fall outside their 95% range. It should be about 5.
{{% /lectures/table %}}
<figure id="fig-misses">
<img src="figures/fig-misses-1.svg" alt="A cloud of dots of the misses against age, narrow at 18 and much wider at 80, reaching further up than down. Two dashed horizontal lines lie well outside the young people and inside many of the old. Two solid curves start close to the middle at age 18 and widen steadily to age 80." loading="lazy">
<figcaption>Figure 3: How far each person lies from the line. One spread for all (dashed) is too wide for the young and too narrow for the old. The solid range opens with age.</figcaption>
</figure>

The young and the old are now much closer to 5 in 100, though the middle group
is no better. The spread grows by about 16% with every ten years, so
in <a href="#fig-misses" class="quarto-xref">Figure 3</a> the range now opens like a trumpet. We ask again about women with
a body mass index of 30.

{{% lectures/takeaway %}}

At 25 the next such woman is expected between 88 and
132 mm Hg, at 60, the age of the woman waiting, between
94 and 169, and at 75 between
95 and 188.

{{% /lectures/takeaway %}}

The misses still reach further
up than down. Of 100 people, 3.9 lie above their range and
0.8 below, which a symmetrical bell cannot follow, and that
fault stays in our model.

{{% lectures/deeper %}}
A line for the spread, and what else could move the answer
<!--slot-->

The second model has a line for the logarithm of the spread, which keeps the
spread positive. Its prior at the average is the one used before:

$$\log \sigma_i = \gamma_0 + \gamma_1 a_i$$

In `brms` this is `bf(sbp ~ ..., sigma ~ age10)`, and \(e^{\gamma_1}\) is the
factor for ten years. The women's tilt in this model is
6.2 and the men's
3.5: young,
less spread-out people now count for more. The probability that the women's
line is steeper by more than 2.5 falls from 98 to
86 in 100: it is
only as good as its model. A straight line is still a choice:
[The Line That Saw Nothing](/lectures/statistics/curves/) shows diastolic
pressure, the lower number, rising and falling.

**Medicine.** Leaving out everybody on treatment is no cure, since it removes
mainly people whose pressure had been high. Here is least squares for both
groups:

The women's tilt goes from 6.7 to
6.0, the men's from
3.6 to 3.4.
Neither is "the effect of age". A report must say which people it describes.

{{% lectures/code %}}

``` r
untreated <- d[!(d$treated %in% 1), ]
both <- sapply(list(all = d, untreated = untreated), function(x) {
  k <- coef(lm(sbp ~ age10 * male + bmi5, data = x))
  c(women = k[["age10"]], men = k[["age10"]] + k[["age10:male"]])
})
round(both, 1)
```

          all untreated
    women 6.7       6.0
    men   3.6       3.4

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
wide <- brm(
  bf(sbp ~ age10 * male + bmi5, sigma ~ age10), data = d,
  prior = c(
    prior(normal(125, 10), class = Intercept),
    prior(normal(0, 5), class = b),
    prior(normal(2.89, 0.4), class = Intercept, dpar = sigma),
    prior(normal(0, 0.3), class = b, dpar = sigma)),
  chains = 4, iter = 1000, cores = 1, seed = 8,
  refresh = 0, silent = 2)
fixef(wide)
```

                      Estimate   Est.Error        Q2.5       Q97.5
    Intercept       125.344851 0.326191083 124.7124987 125.9799969
    sigma_Intercept   2.768599 0.010219463   2.7490459   2.7879415
    age10             6.219757 0.170009377   5.8756974   6.5459314
    male              2.088090 0.455495374   1.1832741   3.0073752
    bmi5              2.306635 0.135444169   2.0366419   2.5755729
    age10:male       -2.741752 0.236059161  -3.2063189  -2.2616922
    sigma_age10       0.149176 0.005606221   0.1383684   0.1604733

``` r
band <- cut(d$age, c(17, 39, 59, 80),
            c("18 to 39", "40 to 59", "60 and over"))
outside <- function(f) {
  r <- predictive_interval(f, prob = 0.95)
  out <- d$sbp < r[, 1] | d$sbp > r[, 2]
  list(share = 100 * tapply(out, band, mean),
       above = 100 * mean(d$sbp > r[, 2]),
       below = 100 * mean(d$sbp < r[, 1]))
}
set.seed(9)
out1 <- outside(fit)
out2 <- outside(wide)
round(rbind(one = out1$share, growing = out2$share), 1)
```

            18 to 39 40 to 59 60 and over
    one          1.3      5.6         9.4
    growing      3.6      6.2         4.4

``` r
round(c(above = out2$above, below = out2$below), 1)
```

    above below 
      3.9   0.8 

``` r
grows <- 100 * (exp(fixef(wide)["sigma_age10", 1]) - 1)
grows
```

    [1] 16.08773

``` r
miss <- data.frame(age = d$age,
                   miss = d$sbp - fitted(wide)[, "Estimate"])
ws <- fixef(wide)[, "Estimate"]
ages <- data.frame(age = 18:80)
ages$half <- 1.96 * exp(ws["sigma_Intercept"] +
  ws["sigma_age10"] * (ages$age - 50) / 10)
flat <- 1.96 * spread
ggplot(miss, aes(age, miss)) +
  geom_point(size = 0.5, alpha = 0.15) +
  geom_hline(yintercept = c(-flat, flat), linetype = "dashed",
             linewidth = 0.8) +
  geom_line(data = ages, aes(age, half), colour = "#8a4b00",
            linewidth = 1) +
  geom_line(data = ages, aes(age, -half), colour = "#8a4b00",
            linewidth = 1) +
  coord_cartesian(ylim = c(-60, 80)) +
  labs(x = "Age (years)", y = "Miss (mm Hg)")
```

``` r
ages3 <- data.frame(age10 = c(-2.5, 1, 2.5), male = 0, bmi5 = 0)
set.seed(10)
at3 <- posterior_predict(wide, newdata = ages3)
ranges <- apply(at3, 2, middle)
round(ranges)
```

         [,1] [,2] [,3]
    [1,]  110  131  140
    [2,]   88   94   95
    [3,]  132  169  188

{{% lectures/then %}}
A line for the spread, and what else could move the answer
{{% /lectures/then %}}
{{% /lectures/code %}}

## One wild reading

We add to the 15 one more person by hand, chosen on purpose as the highest
reading of anyone under 30 in the file.

It is a man of 25 with 185 mm Hg. Among
5,179 people he is hardly noticed, since leaving him out moves no
number of the least squares line by more than 0.1.
Among 16 he drags the tilt from 5.5 down to
1.1.

The bell curve holds a reading so far from its line to be next to impossible,
so the line tilts to bring it closer. A curve with thicker tails, **Student's t
distribution**, expects a wild value now and then, and is less
impressed.[^5] The engine also learns how thick the tails should be.

<figure id="fig-wild">
<img src="figures/fig-wild-1.svg" alt="Fifteen dots of pressure against age and one triangle high at the left, age 25 and 185 mm Hg. A solid line rises with age. A dashed line, fitted with the triangle, is nearly flat. A dotted line lies between them." loading="lazy">
<figcaption>Figure 4: Fifteen people and one more (the triangle). Lines: without him (solid), with him and a bell (dashed), with him and thick tails (dotted).</figcaption>
</figure>

With thick tails the tilt with him is 2.2 instead of
1.1, and without him 4.9. He
still pulls, only less. Sixteen people cannot show how common wild values are,
so the protection is partial. Deleting him would be no answer. The reading may
well be right, and then he is the one who most needs a doctor.

{{% lectures/deeper %}}
Student's t, the engine's checks, and what to report
<!--slot-->

The t distribution replaces the bell for each person:

$$y_i \sim \text{Student}(\nu, \; \alpha + \beta a_i, \; \sigma)$$

The **degrees of freedom** \(\nu\) set the tails. Small values mean thick
tails; large ones give back the bell. Our prior is the default of `brms`,
<span class="lc-nowrap">\(\text{Gamma}(2, 0.1)\).</span> With 16 people the posterior mean of \(\nu\) is
14, with a 95% interval from
2 to
48: hardly known. Here
\(\sigma\) is a scale, not the standard deviation. For other recipes see
[The Country That Bends the Line](/lectures/statistics/diagnostics/).

The checks of the engine, explained in
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/), for every fit of
this chapter:

Divergences: 0. The largest R-hat is
1.004 and the smallest effective sample size is
about 1,200.

**What to report.** "Systolic pressure of 5,179 adults (NHANES
2017-2018, unweighted) was modelled on age, sex, their interaction and body
mass index, with a residual standard deviation whose logarithm was linear in
age. Priors were normal: mean 125 and standard deviation 10 for the pressure of
an average person, mean 0 and standard deviation 5 for each tilt or difference,
and mean log 18 and standard deviation 0.4 for the logarithm of the spread
there (0 and 0.3 for its change per decade).
The model was fitted with `brms` in Stan (4 chains of 1,000 draws, half
discarded). Pressure was higher by 6.2 mm Hg per
decade of age in women (95% credible interval
5.9 to
6.5)." Add the men's slope, the checks,
how the ranges were compared with the data, and that the line for the spread
was added after seeing them.

{{% lectures/code %}}

``` r
check <- function(f) {
  s <- summary(f)
  cols <- c("Rhat", "Bulk_ESS", "Tail_ESS")
  tab <- rbind(s$fixed[, cols], s$spec_pars[, cols])
  nuts <- nuts_params(f)
  c(diverged = sum(nuts$Value[nuts$Parameter == "divergent__"]),
    rhat = max(tab$Rhat),
    ess = min(tab$Bulk_ESS, tab$Tail_ESS))
}
fits <- list(fit = fit, small = small, whole = whole,
             wide = wide, bell16 = bell16, thick16 = thick16,
             thick15 = thick15)
checks <- t(sapply(fits, check))
round(checks, 3)
```

            diverged  rhat      ess
    fit            0 1.002 2636.080
    small          0 1.002 2276.033
    whole          0 1.001 2765.412
    wide           0 1.004 1210.911
    bell16         0 1.002 2402.726
    thick16        0 1.001 2127.667
    thick15        0 1.003 2128.963

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
under30 <- d[d$age < 30, ]
young <- under30[which.max(under30$sbp), ]
young[, c("age", "sex", "sbp")]
```

         age  sex   sbp
    4457  25 male 185.3

``` r
more <- rbind(few, young)
bell16 <- update(small, newdata = more, recompile = FALSE,
                 chains = 4, iter = 2000, cores = 1, seed = 11,
                 refresh = 0, silent = 2)
# the same line, thicker tails; nu says how thick
thick16 <- brm(sbp ~ age10, data = more, family = student(),
               prior = c(priors,
                         prior(gamma(2, 0.1), class = nu)),
               chains = 4, iter = 2000, cores = 1, seed = 12,
               refresh = 0, silent = 2)
thick15 <- update(thick16, newdata = few, recompile = FALSE,
                  chains = 4, iter = 2000, cores = 1, seed = 13,
                  refresh = 0, silent = 2)
slope <- sapply(list(bell15 = small, bell16 = bell16,
                     thick15 = thick15, thick16 = thick16),
                function(f) fixef(f)["age10", 1])
round(slope, 2)
```

     bell15  bell16 thick15 thick16 
       5.50    1.06    4.86    2.25 

``` r
# and among everybody, where this is one of thousands
without <- d[d$person != young$person, ]
moved <- max(abs(coef(lm(sbp ~ age10 * male + bmi5, without)) -
                   coef(least)))
moved
```

    [1] 0.0275198

``` r
kinds <- c("bell15", "bell16", "thick16")
both_of <- c("Intercept", "age10")
three <- t(sapply(list(small, bell16, thick16),
                  function(f) fixef(f)[both_of, 1]))
segs <- data.frame(
  kind = factor(kinds, kinds),
  young = three[, 1] + three[, 2] * (18 - 50) / 10,
  old = three[, 1] + three[, 2] * (80 - 50) / 10)
ggplot(few, aes(age, sbp)) +
  geom_point(size = 2.5) +
  geom_point(data = young, shape = 17, size = 4,
             colour = "#8a4b00") +
  geom_segment(aes(x = 18, xend = 80, y = young, yend = old,
                   linetype = kind), data = segs,
               inherit.aes = FALSE, linewidth = 0.9) +
  scale_linetype_manual(values = c("solid", "dashed", "dotted"),
                        guide = "none") +
  labs(x = "Age (years)", y = "Pressure (mm Hg)")
```

{{% lectures/then %}}
Student's t, the engine's checks, and what to report
{{% /lectures/then %}}
{{% /lectures/code %}}

## Written down before the cuff

So here is the note, written before anyone touches her.

> Among US adults examined in 2017 and 2018, systolic pressure was higher at
> older ages. In the model that lets the spread grow with age, it was higher by
> about 6.2 mm Hg for each ten years in women and
> 3.5 in men. The
> simpler model, with one spread for all, says 6.7 and
> 3.6. For a woman of sixty with a body mass index of 30 I expect
> between 94 and 169 mm Hg, with 95%
> probability if the model holds. The simpler model also puts the average of
> women like her within about 1 mm Hg.

The doctor reads it twice. "From 94 to
169. You have told me almost nothing about her."

That is what a survey can tell about a woman of her age and build. To know her
pressure, we would do better to measure it, and no line from a survey
says what pressure is healthy or who needs treatment. The doctor picks up the
cuff.

[^1]: National Center for Health Statistics. *National Health and
    Nutrition Examination Survey*, 2017-2018.
    <https://wwwn.cdc.gov/nchs/nhanes/>. US government data. Each pressure is a
    mean of up to four readings.

[^2]: Further reading: Gelman, A., Carlin, J. B., Stern, H. S., Dunson,
    D. B., Vehtari, A., & Rubin, D. B. *Bayesian Data Analysis* (3rd ed.),
    <https://sites.stat.columbia.edu/gelman/book/>. For `brms`: Bürkner, P.-C.
    (2017). brms: An R package for Bayesian multilevel models using Stan.
    *Journal of Statistical Software*, 80(1).
    <https://doi.org/10.18637/jss.v080.i01>

[^3]: Franklin, S. S., Gustin, W., Wong, N. D., and others (1997).
    Hemodynamic patterns of age-related changes in blood pressure: the
    Framingham Heart Study. *Circulation*, 96(1), 308-315.
    <https://doi.org/10.1161/01.cir.96.1.308>

[^4]: Ji, H., Kim, A., Ebinger, J. E., and others (2020). Sex differences in
    blood pressure trajectories over the life course. *JAMA Cardiology*, 5(3).
    <https://doi.org/10.1001/jamacardio.2019.5306>

[^5]: Kruschke, J. K. (2013). Bayesian estimation supersedes the t test.
    *Journal of Experimental Psychology: General*, 142(2), 573-603.
    <https://doi.org/10.1037/a0029146>. It compares two groups, not a line.
