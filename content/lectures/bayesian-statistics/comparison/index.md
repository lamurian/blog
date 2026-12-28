---
title: Which Model Deserves the Vote?
description: >-
  Three models of blood pressure draw nearly the same curve and disagree about
  the next person. We judge them by people they have not seen, let them share
  the vote, and find out why a second honest judge can answer otherwise.
date: 2022-11-12T00:00:00.000Z
weight: 90
tags:
  - probability-theory
  - uncertainty
  - regression
  - r
math: true
aliases:
  - /lectures/bayes/comparison/
  - /lectures/bayes/comparison/slide/
params:
  kind: lecture
---


Three forecasts of one blood pressure are on your screen at the heart clinic,
where the [numbers are your job](/lectures/bayesian-statistics/updating/). All are for a woman of 75.
One model expects her reading between 109 and
175 mm Hg, another between
95 and 186.

"Suppose two models can both invent data like ours," says the doctor. "Which do
I believe?"

A [check against made-up data](/lectures/bayesian-statistics/checking/) can
sink a model but cannot pick the best survivor.

{{% lectures/code %}}

``` r
bp <- read.csv("../../data/bp.csv") # US adults, not our patients
d <- bp[!is.na(bp$sbp) & !is.na(bp$bmi), ]
d$age10 <- (d$age - 50) / 10   # decades from age 50
d$age_sq <- d$age10^2          # lets a line bend
d$male <- as.numeric(d$sex == "male")
d$bmi5 <- (d$bmi - 30) / 5     # steps of 5 from 30
nrow(d)
```

    [1] 5179

``` r
suppressPackageStartupMessages(library(brms))
priors <- c(prior(normal(125, 10), class = Intercept),
            prior(normal(0, 5), class = b),
            prior(lognormal(log(18), 0.4), class = sigma))
straight <- brm(sbp ~ age10 * male + bmi5, data = d,
                prior = priors, chains = 4, iter = 1000,
                cores = 1, seed = 1, refresh = 0, silent = 2)
# the same compiled program, with two more columns
bent <- update(straight,
               formula. = sbp ~ (age10 + age_sq) * male + bmi5,
               newdata = d, recompile = FALSE, chains = 4,
               iter = 1000, cores = 1, seed = 2,
               refresh = 0, silent = 2)
# a second line, for the logarithm of the spread
trumpet <- brm(
  bf(sbp ~ age10 * male + bmi5, sigma ~ age10), data = d,
  prior = c(
    prior(normal(125, 10), class = Intercept),
    prior(normal(0, 5), class = b),
    prior(normal(2.89, 0.4), class = Intercept, dpar = sigma),
    prior(normal(0, 0.3), class = b, dpar = sigma)),
  chains = 4, iter = 1500, cores = 1, seed = 3,
  refresh = 0, silent = 2)
models <- list(straight = straight, bent = bent,
               trumpet = trumpet)
```

``` r
ages <- data.frame(age10 = (18:80 - 50) / 10, male = 0, bmi5 = 0)
ages$age_sq <- ages$age10^2
# the average woman, and 95% of single women around her
band <- function(f) {
  mu <- posterior_epred(f, newdata = ages)
  s <- posterior_epred(f, newdata = ages, dpar = "sigma")
  mid <- colMeans(mu)
  half <- 1.96 * sqrt(colMeans(s^2) + apply(mu, 2, var))
  data.frame(age = 18:80, mid = mid, low = mid - half,
             high = mid + half)
}
bands <- lapply(models, band)
at <- function(name, age, what) {
  bands[[name]][bands[[name]]$age == age, what]
}
for (a in c(25, 50, 75)) {
  print(round(sapply(bands, function(b) {
    unlist(b[b$age == a, c("mid", "low", "high")])
  })))
}
```

         straight bent trumpet
    mid       109  110     110
    low        76   77      88
    high      142  143     131
         straight bent trumpet
    mid       126  124     125
    low        92   91      94
    high      159  157     157
         straight bent trumpet
    mid       142  144     141
    low       109  110      95
    high      175  177     186

{{% /lectures/code %}}

## Three models, one curve

The forecasts were learned from US adults examined in 2017 and 2018 for the
health survey NHANES.[^1] They are not our patients, but our folder has no
height or weight. We leave the survey's weights out. Each model predicts the
**systolic** pressure (the upper number) from age, sex and body mass index, for
the 5,179 adults with a reading and an index recorded.

- The **Straight** model is a straight line with age, and people scatter around
  it as widely at 25 as at 75.
- The **Bent** model lets the line curve.
- The **Trumpet** model keeps the line straight and lets the scatter change with
  age.

Each goes from a **prior** (belief before the data) to a **posterior** (belief
after).

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Three panels of systolic pressure against age, for the straight, bent and trumpet models, over dots for women with a body mass index near 30. The middle line rises in much the same way in all three. In the straight and bent panels the 95% range is a band of constant width. In the trumpet panel it is narrow at 18 and opens steadily to a wide band at 80." loading="lazy">
<figcaption>Figure 1: Women with body mass index 30. The middles are similar and the ranges for the next woman differ.</figcaption>
</figure>

In <a href="#fig-three" class="quarto-xref">Figure 1</a> the middle lines are hard to tell apart, with the average for a
woman of 50 at 124 to 126 mm Hg. The
disagreement is about the next woman, and it grows with age.

{{% lectures/code %}}

``` r
library(ggplot2)
kinds <- c("Straight", "Bent", "Trumpet")
lines3 <- do.call(rbind, lapply(1:3, function(i) {
  cbind(bands[[i]], model = factor(kinds[i], kinds))
}))
women <- d[d$male == 0 & abs(d$bmi - 30) <= 2, c("age", "sbp")]
ggplot(lines3, aes(age)) +
  geom_point(data = women, aes(age, sbp), size = 0.6,
             alpha = 0.25) +
  geom_line(aes(y = mid), linewidth = 1) +
  geom_line(aes(y = low), colour = "#8a4b00", linewidth = 0.9) +
  geom_line(aes(y = high), colour = "#8a4b00", linewidth = 0.9) +
  facet_wrap(~model, ncol = 1) +
  coord_cartesian(ylim = c(70, 190)) +
  labs(x = "Age (years)", y = "Pressure (mm Hg)")
```

{{% /lectures/code %}}

## The closest fit is the wrong prize

A bent line can follow the luck of the people it learned from as well as their
trend. So a model marked on its own lessons looks better than it is, which
[Does It Work in Budapest?](/lectures/statistics/selection/) calls
**optimism**.

To mark a forecast we take the probability the model gave to what did happen,
and its **logarithm**, the "ln" key of a calculator. A certainty that came true
scores 0, a less probable truth scores further below 0, and higher totals are
better. This is the **logarithmic score**, met
[elsewhere](/lectures/time-series/scoring/) with its sign turned.

A yes or no is easiest to mark. A measles record from Hagelloch, a German
village, in 1861, names the probable source of nearly every case, worked out
later.[^2] We take the first five children of the first two school
classes. In the first class 4 of the 5 passed it on, in the second 3. **All alike** gives every child the same chance of that, and **By class**
gives each class its own.

Marked on the ten children that taught them, "all alike" scores
−6.13 and "by class" −5.97, so the freer model
wins.

{{% lectures/code %}}

``` r
measles <- read.csv("../../data/measles.csv")
# how many others each child is the likely source of
measles$infected <- tabulate(measles$infector,
                             nbins = nrow(measles))
ten <- rbind(head(measles[measles$class == "first", ], 5),
             head(measles[measles$class == "second", ], 5))
passed <- ten$infected > 0
first <- ten$class == "first"
# the chance of "yes", starting from one yes and one no
chance <- function(x) (sum(x) + 1) / (length(x) + 2)
score <- function(p, x) sum(log(ifelse(x, p, 1 - p)))
own_alike <- score(chance(passed), passed)
own_class <- score(chance(passed[first]), passed[first]) +
  score(chance(passed[!first]), passed[!first])
c(alike = own_alike, by_class = own_class)
```

        alike  by_class 
    -6.134093 -5.972095 

``` r
stopifnot(sum(passed[first]) == 4, sum(passed[!first]) == 3)
```

{{% /lectures/code %}}

## Hide one child

The repair is to hide one child, learn from the other nine and mark the forecast
for the hidden one. This is **leave-one-out
cross-validation**, a cousin of the hidden groups in
[Before the Machine Starts](/lectures/artificial-intelligence/workflow/).

{{% lectures/walkthrough id="1" %}}
Which model forecasts a hidden child better?
<!--slot-->

1.  Forecast a "yes" as in [One Patient at a Time](/lectures/bayesian-statistics/updating/),
    with the yeses seen plus one, divided by all seen plus two.

2.  Take all alike first. Hide a child who passed it on. Of the other 9, 6 did,
    so "yes" got 7/11. Hide one who did not, and "no" got 3/11.

3.  Add the ten logarithms.

    7 × ln(7/11) + 3 × ln(3/11) = −7.06

4.  Now by class. In the first class four children get 4/6 and one gets 1/6.

    4 × ln(4/6) + ln(1/6) = −3.41

5.  In the second class three get 3/6 and two get 2/6.

    3 × ln(3/6) + 2 × ln(2/6) = −4.28

{{% lectures/result %}}

All alike scores −7.06 and by class −7.69. On
children it has not seen, the simpler model does better.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
hidden_score <- function(x) {
  sum(sapply(seq_along(x), function(i) {
    p <- chance(x[-i])
    log(if (x[i]) p else 1 - p)
  }))
}
loo_alike <- hidden_score(passed)
loo_class <- hidden_score(passed[first]) +
  hidden_score(passed[!first])
c(alike = loo_alike, by_class = loo_class)
```

        alike  by_class 
    -7.061745 -7.690286 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

With five children to a class, learning two chances costs more than it tells.

With all 98 children of both classes the order turns back, with
−59 for "by class" and −68 for "all alike". So we
judge a model by what it says about people it has not seen.

{{% lectures/code %}}

``` r
two <- measles[measles$class != "preschool", ]
yes <- two$infected > 0
one <- two$class == "first"
all_alike <- hidden_score(yes)
all_class <- hidden_score(yes[one]) + hidden_score(yes[!one])
c(children = nrow(two), alike = all_alike, by_class = all_class)
```

     children     alike  by_class 
     98.00000 -67.91993 -58.55759 

{{% /lectures/code %}}

## Thousands of refits for the price of one

Hiding each adult in turn would mean 5,179 fits of each model. A
shortcut avoids them. The posterior is thousands of believable versions of a
model. To forget one person, we count each version less the more probable it
made that person's reading. With the most extreme weights smoothed, this is
**Pareto smoothed importance sampling**.[^3]

A warning light marks anybody whose absence reweighting cannot imitate, and in
these three models none lit.

{{% lectures/table %}}
<div class="table-scroll">

| Comparison            | Score ahead | Give or take |
|:----------------------|------------:|-------------:|
| Trumpet over straight |         326 |           30 |
| Trumpet over bent     |         321 |           30 |
| Bent over straight    |           6 |            4 |

</div>
<!--slot-->
Differences in the score for people left out.
{{% /lectures/table %}}

The **standard error**, the give or take, says how far a difference could move
with other people. The trumpet leads by about 11 of them, so
it forecasts new people far better. The bend's lead is a hint at most and tiny. It raises the probability given to a typical
reading by about 0.1 in 100, where the trumpet
raises it by 7 in 100. As a rough guide, a total
difference below about 4 is small, and then its standard error is unreliable
too.[^4]

{{% lectures/keynumber %}}
326 ± 30
<!--slot-->

is how far the trumpet leads the straight line in the score for people left
out. The bend is worth 6 ± 4.

{{% /lectures/keynumber %}}
{{% lectures/deeper %}}
The score, its standard error and the shortcut's weights
<!--slot-->

For person <span class="lc-nowrap">\(i\),</span> \(p(y_i \mid y_{-i})\) is the probability (for a pressure, the
density) of their reading under the posterior from everybody else. The score of
a model, called **elpd** (expected log predictive density), is estimated by

$$\text{elpd} = \sum_{i=1}^{n} \log p(y_i \mid y_{-i})$$

With draws \(\theta_s\) from the posterior of **all** the data, draw \(s\) gets
the weight

$$r_{is} = \frac{1}{p(y_i \mid \theta_s)}$$

and the forecast for person \(i\) is the weighted average. Its largest weights
are replaced by values from a generalised Pareto distribution fitted to them.
The shape of that fit is the warning light, Pareto <span class="lc-nowrap">\(\hat k\).</span> The authors
found the estimate good up to 0.7; above it, refit without that person.
(`loo` lowers the line a little when there are few draws.) The largest here is
0.31. In `brms`, `loo(fit, reloo = TRUE)` does the refits.

The standard error of a difference comes from the pieces
<span class="lc-nowrap">\(d_i\),</span> one model's score for person \(i\) minus the other's:

$$\text{se} = \sqrt{n \; \text{Var}(d_i)}$$

`loo()` also reports `p_loo`, the effective number of unknowns: how much better
a model does on its own data than on people left out. It is
7.1 for the straight model, which
has 6 unknowns. Multiplied by <span class="lc-nowrap">\(-2\),</span> the score lives on the scale of
[AIC](/lectures/statistics/selection/). Least squares confirms it in base R:
minus half its AIC is
−21,998, and the shortcut gives
−21,999.

The engine's checks, explained in
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/):

Divergences: 0. The largest R-hat is
1.008.

{{% lectures/code %}}

``` r
least <- lm(sbp ~ age10 * male + bmi5, data = d)
c(from_aic = -AIC(least) / 2,
  loo = loos$straight$estimates["elpd_loo", 1])
```

     from_aic       loo 
    -21998.09 -21998.66 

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
checks <- t(sapply(models, check))
round(checks, 3)
```

             diverged  rhat      ess
    straight        0 1.003 1273.818
    bent            0 1.002 1199.230
    trumpet         0 1.008 1620.958

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
loos <- lapply(models[c("trumpet", "bent", "straight")], loo)
pointwise <- sapply(loos, function(x) x$pointwise[, "elpd_loo"])
total <- colSums(pointwise)
worst <- max(sapply(loos, function(x) {
  max(x$diagnostics$pareto_k)
}))
# a difference and its standard error, person by person
gap <- function(a, b) {
  each <- pointwise[, a] - pointwise[, b]
  c(diff = sum(each), se = sd(each) * sqrt(length(each)))
}
loo_compare(loos)
```

             elpd_diff se_diff
    trumpet     0.0       0.0 
    bent     -320.5      29.8 
    straight -326.2      30.0 

``` r
rbind(bent_straight = gap("bent", "straight"),
      trumpet_bent = gap("trumpet", "bent"),
      trumpet_straight = gap("trumpet", "straight"))
```

                           diff        se
    bent_straight      5.660544  4.126727
    trumpet_bent     320.511623 29.824276
    trumpet_straight 326.172167 30.042717

``` r
worst
```

    [1] 0.3120002

{{% lectures/then %}}
The score, its standard error and the shortcut's weights
{{% /lectures/then %}}
{{% /lectures/code %}}

## The child who broke the shortcut

[Yes, No, How Many](/lectures/bayesian-statistics/outcomes/) counted how many others each of
the 188 children infected, class by class, in two ways. The **Poisson** model
knows only a class's average, and the **negative binomial** also learns how
uneven its children are. The Poisson's made-up epidemics
never had a child as busy as the record's busiest. Now both forecast each hidden
child.

This time a warning light comes on, for the first-class child who is the likely
source of 30 others. Without that child the class looks
far less uneven, and reweighting cannot imitate that. For the negative binomial
the shortcut scored the child at
−13.0. Fitting again without the child
gives −14.7, so the shortcut had flattered the model.
The honest sum is cheap, so we do it for all.

<figure id="fig-child">
<img src="figures/fig-child-1.svg" alt="Dots of the difference in score against the number of others a child infected. Most dots lie near zero, slightly above it for the 126 children who infected nobody and slightly below it for children who infected one to three. The differences rise with larger counts, and a single triangle for the child who infected 30 stands far above all the rest, at about 36." loading="lazy">
<figcaption>Figure 2: Lead of the negative binomial for each hidden child. The triangle is the busiest child.</figcaption>
</figure>

The negative binomial leads by 87, give or take
39, and 36 of that comes from the one child
(<a href="#fig-child" class="quarto-xref">Figure 2</a>). The other children alone give a lead of
51, give or take 16. With one
extreme child and one model plainly wrong, even the standard error is shaky. So
the check that the Poisson failed weighs as much with us as this sum does.

{{% lectures/deeper %}}
Leave-one-out from a grid
<!--slot-->

Within a class, child \(i\) infects \(y_i\) others. The models and priors are
those of [Yes, No, How Many](/lectures/bayesian-statistics/outcomes/): the logarithm of the
average is \(N(0, 1)\) beforehand, and that of \(k\) is <span class="lc-nowrap">\(N(0, 1.5^2)\).</span>

`loo()` needs no Stan, only the logarithm of each child's probability under each
draw. We draw 4,000 points from the grid in proportion to their posterior
weight. The exact answer uses an identity. With posterior weights \(w_g\) on the
grid points <span class="lc-nowrap">\(\theta_g\),</span>

$$\frac{1}{p(y_i \mid y_{-i})} = \sum_g \frac{w_g}{p(y_i \mid \theta_g)}$$

So the fit without child \(i\) never has to be run. The shortcut lit its warning
for 1 child under the Poisson and 2 under the negative
binomial. Its total for the Poisson is
−315.1 against an exact
−315.1, and for the negative binomial
−226.2 against
−227.9.

The draws are random, so the shortcut moves with the seed, most for the child it
warns about. The exact sum does not move.

{{% lectures/code %}}

``` r
round(rbind(
  shortcut = c(pois = short_pois$estimates["elpd_loo", 1],
               negbin = short_nb$estimates["elpd_loo", 1]),
  exact = colSums(exact)), 1)
```

               pois negbin
    shortcut -315.1 -226.2
    exact    -315.1 -227.9

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
measles$class <- factor(measles$class,
  levels = c("preschool", "first", "second"))
log_mean <- seq(-4, 3, 0.02) # logarithm of the average count
log_k <- seq(-6, 5, 0.04)    # logarithm of k, the evenness
both <- expand.grid(a = log_mean, b = log_k)
normed <- function(h) exp(h - max(h)) / sum(exp(h - max(h)))
grid_fit <- function(y) {
  one <- dnorm(log_mean, 0, 1, log = TRUE)
  two <- dnorm(both$a, 0, 1, log = TRUE) +
    dnorm(both$b, 0, 1.5, log = TRUE)
  for (v in unique(y)) {
    times <- sum(y == v)
    one <- one + times * dpois(v, exp(log_mean), log = TRUE)
    two <- two + times * dnbinom(v, size = exp(both$b),
                                 mu = exp(both$a), log = TRUE)
  }
  list(pois = normed(one), negbin = normed(two))
}
fits <- lapply(split(measles$infected, measles$class), grid_fit)
```

``` r
# 4000 draws by 188 children: the log probability of each count
set.seed(1)
log_lik_pois <- log_lik_nb <- matrix(0, 4000, nrow(measles))
exact <- matrix(0, nrow(measles), 2,
                dimnames = list(NULL, c("pois", "negbin")))
for (cl in levels(measles$class)) {
  p <- fits[[cl]]
  a <- sample(length(log_mean), 4000, TRUE, p$pois)
  b <- sample(nrow(both), 4000, TRUE, p$negbin)
  for (i in which(measles$class == cl)) {
    y <- measles$infected[i]
    pois <- dpois(y, exp(log_mean), log = TRUE)
    nb <- dnbinom(y, size = exp(both$b), mu = exp(both$a),
                  log = TRUE)
    log_lik_pois[, i] <- pois[a]
    log_lik_nb[, i] <- nb[b]
    # on a grid the answer without child i is also exact
    exact[i, ] <- -log(c(sum(p$pois / exp(pois)),
                         sum(p$negbin / exp(nb))))
  }
}
library(loo)
short_pois <- loo(log_lik_pois, r_eff = rep(1, nrow(measles)))
short_nb <- loo(log_lik_nb, r_eff = rep(1, nrow(measles)))
big <- which.max(measles$infected)
k_big <- c(pois = short_pois$diagnostics$pareto_k[big],
           negbin = short_nb$diagnostics$pareto_k[big])
rbind(warning_light = k_big,
      shortcut = c(short_pois$pointwise[big, "elpd_loo"],
                   short_nb$pointwise[big, "elpd_loo"]),
      honest = exact[big, ])
```

                       pois     negbin
    warning_light   1.74569   1.134651
    shortcut      -51.08538 -12.974205
    honest        -51.09106 -14.689921

``` r
rbind(all = c(sum(ahead), se_of(ahead)),
      without = c(sum(ahead[-big]), se_of(ahead[-big])))
```

                [,1]     [,2]
    all     87.19897 39.41264
    without 50.79783 15.74874

``` r
ahead[big]
```

    [1] 36.40114

``` r
who <- data.frame(infected = measles$infected, ahead = ahead,
                  big = seq_along(ahead) == big)
ggplot(who, aes(infected, ahead, shape = big)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(size = 3, alpha = 0.6) +
  scale_shape_manual(values = c(16, 17), guide = "none") +
  labs(x = "Others the child infected",
       y = "Negative binomial ahead by")
```

{{% lectures/then %}}
Leave-one-out from a grid
{{% /lectures/then %}}
{{% /lectures/code %}}

## Let them share the vote

No model has to take everything. A forecast can be a **blend**, so much of the
belief from one and the rest from the other. We choose the shares that score
best on the hidden people, which is called **stacking**.[^5] Try it on the
30 children of the first class.

<figure id="fig-blend">
<img src="figures/fig-blend-1.svg" alt="A curve of the score for hidden children against the share given to the negative binomial, from 0 to 100 in 100. It starts far below the panel, climbs steeply, tops out a little above the middle, and falls gently to the right-hand end, which stays well above the left." loading="lazy">
<figcaption>Figure 3: In the first class the best blend (triangle) lies between the two models.</figcaption>
</figure>

Alone, the Poisson scores −109, far off the bottom of <a href="#fig-blend" class="quarto-xref">Figure 3</a>,
and the negative binomial −73. The best blend,
54 in 100 of the negative binomial, scores
−70. The Poisson loses on its own and still earns a large
share, because it crowds its belief on ordinary counts, while the negative
binomial spreads its belief to leave room for wild ones.

Among the pressure models the bent line gets 4 in 100 and the
straight one 2. But leave out the trumpet, and the bent line
takes 83 in 100, although we
could not be sure that it is better at all.

{{% lectures/takeaway %}}

The trumpet takes 94 in 100 of the vote. A share measures how much a model
helps the forecast and is no probability that the model is true.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Stacking, and other ways to average
<!--slot-->

Stacking picks the shares <span class="lc-nowrap">\(w_m\),</span> none below zero and summing to 1, that
maximise

$$\sum_{i=1}^{n} \log \sum_{m} w_m \, p_m(y_i \mid y_{-i})$$

`loo_model_weights()` does this for `brms` or `loo` objects. The older
**Bayesian model averaging** weighs each model by its marginal likelihood times
its prior probability. It assumes that one of the models is true, drifts towards
a single model as data grow, and inherits the sensitivity to wide priors. Yao
and colleagues recommend stacking when, as usual, none of the models is
true.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
one <- measles$class == "first"
blend <- function(share) {
  sum(log(share * exp(exact[one, "negbin"]) +
            (1 - share) * exp(exact[one, "pois"])))
}
best <- optimize(blend, c(0, 1), maximum = TRUE)
c(poisson = blend(0), negbin = blend(1),
  best_share = best$maximum, best = best$objective)
```

         poisson       negbin   best_share         best 
    -109.2739070  -72.5268566    0.5361253  -70.1639230 

``` r
# the same from the package
stacking_weights(exact[one, ])
```

    Method: stacking
    ------
           weight
    model1 0.464 
    model2 0.536 

``` r
shares <- seq(0, 1, 0.005)
curve1 <- data.frame(share = 100 * shares,
                     score = sapply(shares, blend))
peak <- data.frame(share = 100 * best$maximum,
                   score = best$objective)
ggplot(curve1, aes(share, score)) +
  geom_line(colour = "#0f7981", linewidth = 1.1) +
  geom_point(data = peak, shape = 17, size = 4,
             colour = "#8a4b00") +
  coord_cartesian(ylim = c(best$objective - 12,
                           best$objective + 1)) +
  labs(x = "Share of the negative binomial, in 100",
       y = "Score of the blend")
```

``` r
share_all <- stacking_weights(exact)
share3 <- stacking_weights(pointwise)
share2 <- stacking_weights(pointwise[, c("bent", "straight")])
round(100 * c(share_all), 1)
```

    model1 model2 
       6.7   93.3 

``` r
round(100 * c(share3), 1)
```

    model1 model2 model3 
      94.0    3.8    2.2 

``` r
round(100 * c(share2), 1)
```

    model1 model2 
      83.3   16.7 

{{% /lectures/code %}}

## A second judge, before any data

"I did not ask for forecasts," says the doctor. "Do men and women in their
forties differ in blood pressure, yes or no?"

Here a model with a difference and one without each say, before seeing the data,
what they expect. The **Bayes factor** is how many times more probable the data
are under one than under the other.[^6]

{{% lectures/walkthrough id="2" %}}
Is there a difference? Weigh two forecasts of the gap.
<!--slot-->

1.  The survey has 388 women and 353 men aged 40 to 49. The
    men average 123.6 mm Hg, the women
    120.8.

    gap 2.78, give or take 1.19

2.  **No difference** expects a gap near 0, off only by luck, which is a bell
    curve of width 1.19. Its height at the gap we saw is

    0.0217

3.  **A difference** says beforehand that the true gap is probably within 10
    mm Hg of 0, a bell of width 5. We add the luck and read the height.

    √(5² + 1.19²) = 5.14

    height 0.0670

4.  Divide one height by the other.

    0.0670 /
    0.0217 = 3.1

{{% lectures/result %}}

The gap we saw is about 3 times as probable with a difference as
without.

{{% /lectures/result %}}
{{% lectures/formula %}}

The height of a bell curve of width \(w\) at the gap <span class="lc-nowrap">\(g\):</span>

$$h = \frac{1}{w \sqrt{2 \pi}} \, e^{-g^2 / (2 w^2)}$$

The width is the standard deviation.
[A Line with a Doubt](/lectures/bayesian-statistics/regression/) gave a difference the same
prior, of width 5.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
forties <- bp[!is.na(bp$sbp) & bp$age >= 40 & bp$age <= 49, ]
y <- forties$sbp
man <- forties$sex == "male"
gap_sex <- mean(y[man]) - mean(y[!man])
# one spread for both, and the standard error of the gap
s <- sqrt((sum((y[man] - mean(y[man]))^2) +
             sum((y[!man] - mean(y[!man]))^2)) / (length(y) - 2))
se <- s * sqrt(1 / sum(man) + 1 / sum(!man))
# Bayes factor for "a difference" against "none"
bf <- function(width) {
  dnorm(gap_sex, 0, sqrt(se^2 + width^2)) / dnorm(gap_sex, 0, se)
}
p_value <- 2 * pnorm(-abs(gap_sex / se))
c(women = sum(!man), men = sum(man), gap = gap_sex, se = se,
  p = p_value, bf = bf(5))
```

          women         men         gap          se           p          bf 
    388.0000000 353.0000000   2.7830561   1.1890907   0.0192584   3.0912530 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

With the usual test, a gap this large in either direction would turn up about
2 times in 100 if there were no difference at all
(p = 0.02).

"Why 5?" says the doctor. "Nobody knows anything about this gap. Give it a
width of 100, or 1,000."

<figure id="fig-width">
<img src="figures/fig-width-1.svg" alt="Three panels against the width of the prior, from 5 to 1,000 mm Hg. Top: the estimated gap between men and women stays between about 2.6 and 2.8 with a 95% interval from about 0.4 to 5.1. Middle: the Bayes factor for a difference falls steadily on a logarithmic scale, from 3 through 1 at a width near 20 to about 0.02. Bottom: the lead of the model with a difference in leave-one-out score is a flat line a little under 2." loading="lazy">
<figcaption>Figure 4: A wider prior leaves the estimate in place and collapses the Bayes factor, while leaving one out hardly notices.</figcaption>
</figure>

The estimate hardly cares (<a href="#fig-width" class="quarto-xref">Figure 4</a>): at width 100 the gap lies between
0.5 and 5.1
mm Hg with a probability of 95% (a **credible interval**). The Bayes factor
cares enormously, and at that width it is 5 to 1 *against* a
difference.

{{% lectures/keynumber %}}
54 to 1
<!--slot-->

against a difference is the Bayes factor with a prior of width 1,000 mm Hg,
from data that lean the other way at width 5.

{{% /lectures/keynumber %}}

A model that allows a gap of hundreds of mm Hg has spread its forecast very
thin, so "no difference" wins by default. This is **Lindley's
paradox**.[^7]

{{% lectures/code %}}

``` r
posterior <- function(width) {
  keep <- width^2 / (width^2 + se^2)
  mid <- keep * gap_sex
  half <- 1.96 * sqrt(keep) * se
  c(width = width, gap = mid, low = mid - half, high = mid + half,
    bf = bf(width))
}
round(t(sapply(c(5, 20, 100, 1000), posterior)), 3)
```

         width   gap   low  high    bf
    [1,]     5 2.634 0.367 4.901 3.091
    [2,]    20 2.773 0.447 5.100 0.909
    [3,]   100 2.783 0.452 5.113 0.184
    [4,]  1000 2.783 0.452 5.114 0.018

``` r
# leaving one person out, with and without a difference
loo_gap <- function(width) {
  score_of <- function(x, doubt) {
    all_x <- crossprod(x) / s^2
    all_y <- crossprod(x, y) / s^2
    sapply(seq_along(y), function(i) {
      xi <- x[i, ]
      v <- solve(all_x - tcrossprod(xi) / s^2 + doubt)
      m <- v %*% (all_y - xi * y[i] / s^2)
      dnorm(y[i], sum(xi * m), sqrt(s^2 + sum(xi * (v %*% xi))),
            log = TRUE)
    })
  }
  # a flat prior for the women's level in both
  each <- score_of(cbind(1, man), diag(c(0, 1 / width^2))) -
    score_of(cbind(rep(1, length(y))), matrix(0, 1, 1))
  c(diff = sum(each), se = sd(each) * sqrt(length(each)))
}
loo_widths <- sapply(c(5, 20, 100, 1000), loo_gap)
round(loo_widths, 2)
```

         [,1] [,2] [,3] [,4]
    diff 1.79 1.75 1.75 1.75
    se   2.21 2.33 2.34 2.34

``` r
widths <- exp(seq(log(5), log(1000), length.out = 40))
post <- as.data.frame(t(sapply(widths, posterior)))
looed <- sapply(widths, function(w) loo_gap(w)[["diff"]])
panels <- c("Estimated gap (mm Hg)", "Bayes factor for a gap",
            "Lead when left out")
long <- function(value, i, low = NA, high = NA) {
  data.frame(width = widths, value = value, low = low,
             high = high, panel = factor(panels[i], panels))
}
three <- rbind(long(post$gap, 1, post$low, post$high),
               long(log10(post$bf), 2), long(looed, 3))
# the middle panel holds logarithms: label it with the factors
ticks <- function(lim) {
  if (lim[1] >= -1) return(pretty(lim, 4))
  log10(c(0.03, 0.1, 0.3, 1, 3))
}
factors <- function(at) {
  if (any(at < -1, na.rm = TRUE)) signif(10^at, 1) else at
}
level <- data.frame(panel = factor(panels, panels),
                    at = c(0, 0, 0))
ggplot(three, aes(width, value)) +
  geom_hline(data = level, aes(yintercept = at),
             linetype = "dashed") +
  geom_ribbon(aes(ymin = low, ymax = high), alpha = 0.2,
              fill = "#0f7981",
              data = three[!is.na(three$low), ]) +
  geom_line(colour = "#0f7981", linewidth = 1.1) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_x_log10(breaks = c(5, 20, 100, 1000),
                labels = c("5", "20", "100", "1,000")) +
  scale_y_continuous(breaks = ticks, labels = factors) +
  labs(x = "Width of the prior for the gap", y = NULL)
```

{{% /lectures/code %}}

## Why the two judges disagree

Leave-one-out gives the model with a difference a lead of
1.8, give or take
2.2, at every width, too small to matter. It asks
which model forecasts the next person better **after** learning from the others,
when the prior's width is forgotten. The Bayes factor asks which had bet more on
what happened **before** any data, so the prior is the bet.

To forecast, hide people. To weigh a claim of exactly no difference, use a Bayes
factor, say beforehand how large a difference you would believe, and show what
other widths give.[^8] Neither says whether 3 mm Hg matters
to anybody's health.

{{% lectures/deeper %}}
Bayes factors the long way, and the ten children again
<!--slot-->

The probability of the data under a model, before seeing them, averages the
likelihood over the prior. It is the **marginal likelihood**:

$$p(y \mid M) = \int p(y \mid \theta) \, p(\theta) \, d\theta$$

The Bayes factor is the ratio of two of these. Our walkthrough used only the
gap, which carries all that the data say about it when the spread is taken as
known and both models share a flat prior for the women's level. We checked it by brute
force, and by a second route (the posterior's height at 0 against the prior's,
the Savage-Dickey ratio). All three give 3.09 at width 5.

The marginal likelihood is also a product of forecasts made one at a time, each
from the children before, the first from the prior alone, as with the two ill
patients in [One Patient at a Time](/lectures/bayesian-statistics/updating/). We did that for
the ten children, with a flat prior for each chance.

That is 1.4 to 1 for "all alike", hardly anything.

For regression models `brms` offers `hypothesis()` (Savage-Dickey) and
`bayes_factor()` (bridge sampling), which needs far more draws than estimation
does. Schad and colleagues set out how to check that such a number is stable.

**What to report.** "Models were compared by approximate leave-one-out
cross-validation (`loo`, Pareto smoothed importance sampling). Differences in
expected log predictive density are given with standard errors. For observations
with \(\hat k > 0.7\) the exact leave-one-out value was used." For a Bayes
factor, give both priors and the factor over a range of widths.

{{% lectures/code %}}

``` r
brute <- integrate(function(g) {
  dnorm(gap_sex, g, se) * dnorm(g, 0, 5)
}, -40, 40)$value / dnorm(gap_sex, 0, se)
keep <- 25 / (25 + se^2)
dickey <- dnorm(0, 0, 5) /
  dnorm(0, keep * gap_sex, sqrt(keep) * se)
c(walkthrough = bf(5), brute = brute, savage_dickey = dickey)
```

      walkthrough         brute savage_dickey 
         3.091253      3.091253      3.091253 

``` r
in_turn <- function(x) {
  prod(sapply(seq_along(x), function(i) {
    p <- chance(x[seq_len(i - 1)])
    if (x[i]) p else 1 - p
  }))
}
ml_alike <- in_turn(passed)
ml_class <- in_turn(passed[first]) * in_turn(passed[!first])
c(alike = ml_alike, by_class = ml_class,
  bf = ml_alike / ml_class)
```

           alike     by_class           bf 
    0.0007575758 0.0005555556 1.3636363636 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Neighbours who give it away

Hiding one supposes that the hidden case is like the next one. Data in time order can break this.

Guess each day's new measles cases in Hagelloch from the day before and the day
after, then from the two days before. The peek at tomorrow gains
9 points, give or take
9. With two days each way against four days back
it gains 31. A real forecast has no tomorrow, so leave out the whole
future.

Groups leak too. The 188 children come from
69 families. Hide one child and the brothers and
sisters stay. For a new household, hide whole households. Our pressure scores
speak of another person from the places the survey visited.

{{% lectures/code %}}

``` r
onset <- as.Date(measles$prodrome)
daily <- tabulate(as.integer(onset - min(onset)) + 1)
# a gamma belief about the daily rate (shape 0.5, rate 0.1),
# updated by the days seen; the forecast is negative binomial.
# Neighbouring days are not independent: the se is rough.
day_score <- function(t, seen) {
  total <- 0.5 + sum(daily[seen])
  dnbinom(daily[t], size = total,
          mu = total / (0.1 + length(seen)), log = TRUE)
}
days <- 3:(length(daily) - 1)
around <- sapply(days, function(t) day_score(t, c(t - 1, t + 1)))
before <- sapply(days, function(t) day_score(t, c(t - 2, t - 1)))
c(around = sum(around), before = sum(before),
  gain = sum(around - before), se = se_of(around - before))
```

         around      before        gain          se 
     -99.370118 -108.508760    9.138642    8.541936 

``` r
# the same with two and three days on each side
wider <- sapply(2:3, function(k) {
  t_k <- (2 * k + 1):(length(daily) - k)
  sum(sapply(t_k, function(t) {
    day_score(t, c((t - k):(t - 1), (t + 1):(t + k))) -
      day_score(t, (t - 2 * k):(t - 1))
  }))
})
wider
```

    [1] 31.35632 39.13387

{{% /lectures/code %}}

## The note on blood pressure

Keep the model you can explain when two are a few points apart, and repair
models that fail a check before ranking them. The best forecaster may be wrong
for a [question of cause](/lectures/statistics/selection/), and no mark says
what pressure is healthy. Your note to the doctor follows.

> To forecast pressure, let the scatter grow with age. Whether the line also
> bends hardly matters. Men in their forties had about 3 mm Hg
> more than women, plausibly 0.5 to
> 5.1 (a 95% credible interval). A yes or no
> depends on what one thought possible beforehand, so we would rather give you
> the size.

[^1]: National Center for Health Statistics. *National Health and
    Nutrition Examination Survey*, 2017-2018.
    <https://wwwn.cdc.gov/nchs/nhanes/>. US government data. Each pressure is a
    mean of up to four readings.

[^2]: The record of Albert Pfeilsticker (1863), with sources worked out by
    Heike Oesterle (1992), as distributed in the R package outbreaks.

[^3]: Vehtari, A., Gelman, A., & Gabry, J. (2017). Practical Bayesian
    model evaluation using leave-one-out cross-validation and WAIC. *Statistics
    and Computing*, 27(5), 1413-1432.
    <https://doi.org/10.1007/s11222-016-9696-4>

[^4]: Sivula, T., Magnusson, M., Matamoros, A. A., & Vehtari, A. (2025).
    Uncertainty in Bayesian leave-one-out cross-validation based model
    comparison. *Bayesian Analysis*. <https://doi.org/10.1214/25-BA1569>. The
    trouble they find: models that predict alike, a badly wrong model with
    outliers, and fewer than about 100 observations.

[^5]: Yao, Y., Vehtari, A., Simpson, D., & Gelman, A. (2018). Using stacking
    to average Bayesian predictive distributions. *Bayesian Analysis*, 13(3),
    917-1007. <https://doi.org/10.1214/17-BA1091>

[^6]: Kass, R. E., & Raftery, A. E. (1995). Bayes factors. *Journal of the
    American Statistical Association*, 90(430), 773-795.
    <https://doi.org/10.1080/01621459.1995.10476572>

[^7]: Lindley, D. V. (1957). A statistical paradox. *Biometrika*,
    44(1-2), 187-192. <https://doi.org/10.1093/biomet/44.1-2.187>

[^8]: Schad, D. J., Nicenboim, B., Bürkner, P.-C., Betancourt, M., &
    Vasishth, S. (2023). Workflow techniques for the robust use of Bayes
    factors. *Psychological Methods*, 28(6), 1404-1426.
    <https://doi.org/10.1037/met0000472>
