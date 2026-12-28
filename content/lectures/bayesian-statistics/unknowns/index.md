---
title: Everything Unknown Is a Parameter
description: >-
  At one hospital nobody's cholesterol was measured, a cuff wobbles, and many
  patients outlive the study. All three leave a number that we do not know. We
  treat each as one, and see what still has to be taken on trust.
date: 2022-12-03T00:00:00.000Z
weight: 120
tags:
  - missing-data
  - measurement-error
  - uncertainty
  - r
math: true
aliases:
  - /lectures/bayes/unknowns/
  - /lectures/bayes/unknowns/slide/
params:
  kind: lecture
---


The doctor closes [the magnesium trials](/lectures/bayesian-statistics/evidence/) with a
complaint. Those tables were complete, and ours never are. At one hospital
nobody's cholesterol was measured. A cuff gives a different number each time.
When a study closes, many patients are still alive. "Three troubles, three
repairs?"

"One," says the statistician. "Each time there is a number you do not know."

## Nobody measured it

The blanks come from three other hospitals of the Heart Disease collection:
real patients of the 1980s, not ours.[^1]

Cholesterol is missing for 23 of
294 patients in Budapest,
56 of 200 in Long
Beach, California, and all 123 in Zurich and
Basel, filed as Switzerland. A written zero counts as blank, a disguise that
[What the Blanks Know](/lectures/statistics/missing/) unmasked.

We could drop all 202 patients with a blank. Then Switzerland
is gone, and the loss is not a fair sample: 81 in 100 of them
had heart disease, against 50 of the rest. Or we could write
the others' average, 247 mg/dL, into every blank. Then they all
share one value, and since it lies above 240, a common limit for high
cholesterol, every one of them counts as high.

We know a better way. Nobody has seen the slope of a line either, so we
hold a spread of values, each believed more or less: before the data the
**prior**, after them the **posterior**
([One Patient at a Time](/lectures/bayesian-statistics/updating/)). A blank is also a number
that nobody has seen. Any unknown number that a model holds a belief about is a
**parameter**. We can build the belief about one blank by hand.

{{% lectures/walkthrough id="1" %}}
What is this Swiss patient's cholesterol?
<!--slot-->

1.  The patient is a man of 56 without chest pain. In the other two hospitals,
    find the men in their fifties without chest pain who were measured.

    78 look-alikes

2.  Leaving out the few at either end, 95 in 100 of their values lie between, in
    mg/dL,

    127 and 408

3.  Count those with 240 or more.

    36 / 78 = 0.46

{{% lectures/result %}}

The value stays unknown. It is probably between
127 and 408, and 240 or
more with a chance of about 46 in 100.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$P(\text{high}) \approx \frac{\text{high look-alikes}}{\text{all look-alikes}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
swiss_man <- which(h$hospital == "switzerland" & h$sex == 1 &
                     h$age == 56 & h$cp == 4)[1]
like <- h$chol[!is.na(h$chol) & h$sex == 1 & h$cp == 4 &
                 h$age >= 50 & h$age <= 59]
c(look_alikes = length(like), high = sum(like >= 240))
```

    look_alikes        high 
             78          36 

``` r
quantile(like, c(0.025, 0.5, 0.975))
```

       2.5%     50%   97.5% 
    126.825 230.500 408.050 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That is a **distribution**: the values it may take, and how often each turns up
among people alike. It rests on a Swiss man being like men measured elsewhere.

{{% lectures/code %}}

``` r
h <- read.csv("../../data/hospitals.csv")
h$chol[h$chol == 0] <- NA      # a zero means: not measured
h$disease <- as.numeric(h$num > 0)
counts <- data.frame(
  patients = c(table(h$hospital)),
  blank = c(tapply(is.na(h$chol), h$hospital, sum)),
  ill = c(tapply(h$disease, h$hospital, mean)))
counts
```

                patients blank       ill
    budapest         294    23 0.3605442
    longbeach        200    56 0.7450000
    switzerland      123   123 0.9349593

``` r
filled <- mean(h$chol, na.rm = TRUE)   # the average of the rest
ill <- tapply(h$disease, is.na(h$chol), mean)
c(average = filled, ill_measured = ill[["FALSE"]],
  ill_blank = ill[["TRUE"]])
```

         average ill_measured    ill_blank 
     246.9349398    0.4987952    0.8069307 

{{% lectures/then %}}
What is this Swiss patient's cholesterol?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The blanks are filled while the model learns

A model can match on more things than look-alikes allow. One line says what
cholesterol to expect from age, sex, chest pain and hospital, with people
scattered around it ([A Line with a Doubt](/lectures/bayesian-statistics/regression/)). A
second says how the chance of heart disease goes with cholesterol and the same
things ([Yes, No, How Many](/lectures/bayesian-statistics/outcomes/)). Both are fitted at
once, and every blank is one more unknown beside their slopes. Think of turns:
given the lines, draw each blank; given the filled table, draw the lines again
([From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/)).[^2]

{{% lectures/keynumber %}}
202
<!--slot-->

more unknowns, one for each blank, beside the dozen or so that describe the two
lines.

{{% /lectures/keynumber %}}

The model also knows that this patient has heart disease. In its draws the value
is 240 or more with a chance of 60 in 100,
against 46 by hand (<a href="#fig-one" class="quarto-xref">Figure 1</a>). Much of the gap is the choice of
look-alikes: 56 in 100 of the Budapest men are that
high and 35 of the Long Beach men, and we told the
model to take the Swiss for Budapest's kind.

<figure id="fig-one">
<img src="figures/fig-one-1.svg" alt="Two histograms of cholesterol, one above the other. Both are broad humps from about 100 to 400 mg/dL or beyond, with the bars from 240 up shaded darker. A single vertical line at 247 cuts through each." loading="lazy">
<figcaption>Figure 1: One blank, seen two ways. Darker: 240 or more. The line is the average that would be filled in.</figcaption>
</figure>

Two questions for all 617: how many have high cholesterol, and how
do the odds of heart disease change from 225 to 275 mg/dL, other things equal?

{{% lectures/table id="tbl-ways" %}}

<div class="table-scroll">

| The blanks       | Patients |  High, in 100 | Odds times |
|:-----------------|---------:|--------------:|-----------:|
| Drop them        |      415 |            49 |       1.29 |
| Fill the average |      617 |            66 |       1.30 |
| Inside the model |      617 | 51 (45 to 55) |       1.29 |

</div>

<!--slot-->
Table 1: High: 240 mg/dL or more. Odds times: at 275 mg/dL against 225.
{{% /lectures/table %}}

The count in <a href="#tbl-ways" class="quarto-xref">Table 1</a> moves a lot. The average says two in three are high. The
model says about half, somewhere from 45 to 55 in 100.
Dropping rows speaks of 415 patients and not of Switzerland.

{{% lectures/takeaway %}}

A blank is a number to be unsure about. Filling it in once hides the doubt.

{{% /lectures/takeaway %}}

The odds hardly move: 1.29 inside the model (95%
**credible interval**, the range that holds it with 95% probability given model
and prior, 1.07 to 1.57).
Blanks do not always bite. These sit in a predictor, mostly where nearly
everybody is ill, which tells little either way. And odds among hospital
patients do not show what cholesterol *causes*.

{{% lectures/deeper %}}
The two lines written out, `mi()`, and the checks
<!--slot-->

Cholesterol leans to the right, so the first line is for its logarithm,
<span class="lc-nowrap">\(c_i = \log(\text{mg/dL} / 250) / 0.2\).</span> One step is about a fifth more. Call
the other things <span class="lc-nowrap">\(x_i\).</span> The two lines are

$$c_i \sim \text{Normal}(x_i \gamma, \; \sigma)$$

$$\text{logit}\, p_i = x_i \beta + \theta c_i$$

where \(p_i\) is the chance of disease. The unknowns are
\(\gamma, \sigma, \beta, \theta\) **and every \(c_i\) that is blank**. For a
blank one, the belief given everything else is the product of both lines:

$$p(c_i) \propto N(c_i \mid x_i \gamma, \sigma)\, P(y_i \mid c_i)$$

\(y_i\) is 1 for disease. The first factor is the look-alikes, the second the
patient's own outcome. A model that fills blanks without the outcome assumes
\(\theta = 0\) while filling, and pulls \(\theta\) towards nothing.

In `brms`, `chol | mi()` says "this column has blanks, give each a parameter",
and `mi(chol)` uses the filled column as a predictor. The Stan program that
`brms` writes lists the blanks among its parameters, as unknown numbers like any
slope.

**Priors.** Intercepts and slopes of the disease curve: normal with mean 0 and
standard deviation 1.5. Slopes of the cholesterol line: 0.4 steps, which is
about 8 in 100, or 20 mg/dL. That includes the Swiss one, for which there is no
datum. `0 + Intercept` keeps `brms` from centring the columns, which this empty
one would otherwise make hard to sample. The 123
Swiss blanks and the Swiss slope also move together, which slows the engine, so
this fit runs longer than the others.

**Does the line fit?** For the patients whose cholesterol we know, the model
should expect about as many high values as there are.

It expects 50 in 100
(46 to 54), and
49 are. A line for cholesterol itself, without the
logarithm, expects too many.

Divergences: 0. Largest R-hat:
1.005. Smallest effective sample size: about
890. These are explained in
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/).

**What to report.** "Cholesterol was missing in 202 of
617 patients (all 123 in Switzerland among them). It was modelled jointly with
disease (`brms`, `mi()`), assuming missingness unrelated to the value given age,
sex, chest pain and hospital, and Swiss cholesterol like that of Budapest
patients with a prior standard deviation of 20 mg/dL."

{{% lectures/code %}}

``` r
program <- strsplit(stancode(fit), "\n")[[1]]
block <- grep("^parameters \\{", program)
cat(program[block + 0:7], sep = "\n")
```

    parameters {
      vector[Kc_disease] b_disease;  // regression coefficients
      real Intercept_disease;  // temporary intercept for centered predictors
      vector[Ksp_disease] bsp_disease;  // special effects coefficients
      vector[Nmi_chol] Ymi_chol;  // estimated missings
      vector[K_chol] b_chol;  // regression coefficients
      real<lower=0> sigma_chol;  // dispersion parameter
    }

``` r
cols <- c("Intercept", "age", "male", "nopain", "longbeach",
          "swiss")
X <- cbind(1, as.matrix(blanks[!is.na(blanks$chol), cols[-1]]))
mu <- w[, paste0("b_chol_", cols)] %*% t(X)
expected_high <- rowMeans(pnorm(to_step(239.5), mu,
                                w[, "sigma_chol"],
                                lower.tail = FALSE))
round(c(model = middle(expected_high), real = mean(high(seen))), 3)
```

    model1 model2 model3   real 
     0.502  0.463  0.539  0.489 

``` r
check <- function(f) {
  s <- summary(f)
  tab <- rbind(s$fixed[, 5:7], s$spec_pars[, 5:7])
  nuts <- nuts_params(f)
  c(diverged = sum(nuts$Value[nuts$Parameter == "divergent__"]),
    rhat = max(tab[, 1]), ess = min(tab[, 2:3]))
}
checks <- t(sapply(list(inside = fit, drop = drop_rows,
                        average = use_average), check))
round(checks, 3)
```

            diverged  rhat      ess
    inside         0 1.001  893.851
    drop           0 1.005 2469.609
    average        0 1.003 2499.458

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
suppressPackageStartupMessages(library(brms))
# cholesterol on a ratio scale: it leans to the right
to_step <- function(mg) log(mg / 250) / 0.2
to_mg <- function(step) 250 * exp(0.2 * step)
blanks <- data.frame(
  disease = h$disease,
  chol = to_step(h$chol),       # NA where blank
  age = (h$age - 55) / 10,      # decades from 55
  male = h$sex,
  nopain = as.numeric(h$cp == 4),
  longbeach = as.numeric(h$hospital == "longbeach"),
  swiss = as.numeric(h$hospital == "switzerland"))
two_lines <-
  bf(disease ~ mi(chol) + age + male + nopain + longbeach +
       swiss, family = bernoulli()) +
  bf(chol | mi() ~ 0 + Intercept + age + male + nopain +
       longbeach + swiss, family = gaussian()) +
  set_rescor(FALSE)
priors <- c(
  prior(normal(0, 1.5), class = Intercept, resp = disease),
  prior(normal(0, 1.5), class = b, resp = disease),
  prior(normal(0, 0.4), class = b, resp = chol),
  prior(normal(0, 1), class = b, coef = Intercept, resp = chol),
  prior(exponential(1), class = sigma, resp = chol))
fit <- brm(two_lines, data = blanks, prior = priors,
           chains = 4, iter = 3000, cores = 1, seed = 1,
           refresh = 0, silent = 2)
fixef(fit)
```

                         Estimate  Est.Error        Q2.5       Q97.5
    disease_Intercept -2.00746275 0.32270353 -2.63579753 -1.40308763
    disease_age        0.42691168 0.13527761  0.16765809  0.70078572
    disease_male       1.08902345 0.31809038  0.47693115  1.72886340
    disease_nopain     1.90890465 0.21484413  1.49197256  2.33103790
    disease_longbeach  0.90738568 0.26669165  0.39502415  1.42987203
    disease_swiss      2.48042718 0.39940933  1.72194098  3.29375938
    chol_Intercept    -0.14106366 0.14516236 -0.42841948  0.13454810
    chol_age           0.10258458 0.07194350 -0.03711034  0.24317093
    chol_male         -0.11133391 0.14891972 -0.40109940  0.17810857
    chol_nopain        0.31381892 0.12093856  0.07572689  0.54670978
    chol_longbeach    -0.31441192 0.14601206 -0.59915453 -0.02395123
    chol_swiss         0.03526869 0.39213001 -0.74075980  0.80625892
    disease_michol     0.25296630 0.09970204  0.06504494  0.45214199

``` r
# the same compiled program on the other two tables
drop_rows <- update(
  fit, newdata = blanks[!is.na(blanks$chol), ], recompile = FALSE,
  chains = 4, iter = 2000, cores = 1, seed = 2,
  refresh = 0, silent = 2)
averaged <- blanks
averaged$chol[is.na(averaged$chol)] <- to_step(filled)
use_average <- update(
  fit, newdata = averaged, recompile = FALSE,
  chains = 4, iter = 2000, cores = 1, seed = 3,
  refresh = 0, silent = 2)
```

``` r
w <- as.matrix(fit)
guess <- to_mg(w[, grep("^Ymi_chol", colnames(w))])
high <- function(x) x >= 239.5     # 240 or more, as recorded
seen <- h$chol[!is.na(h$chol)]
# share with high cholesterol among all, one for each draw
share <- (sum(high(seen)) + rowSums(high(guess))) / nrow(h)
middle <- function(v) {
  unname(quantile(v, c(0.5, 0.025, 0.975)))
}
# odds of disease: 275 mg/dL against 225
odds <- function(f) {
  slope <- as.matrix(f)[, "bsp_disease_michol"]
  middle(exp(slope * (to_step(275) - to_step(225))))
}
ways <- rbind(drop = odds(drop_rows), average = odds(use_average),
              inside = odds(fit))
highs <- c(drop = mean(high(seen)),
           average = (sum(high(seen)) + sum(is.na(h$chol)) *
                        high(filled)) / nrow(h))
round(ways, 2)
```

            [,1] [,2] [,3]
    drop    1.29 1.06 1.57
    average 1.30 1.08 1.58
    inside  1.29 1.07 1.57

``` r
round(c(highs, inside = middle(share)), 3)
```

       drop average inside1 inside2 inside3 
      0.489   0.656   0.506   0.451   0.554 

``` r
his <- guess[, which(which(is.na(h$chol)) == swiss_man)]
round(middle(his))
```

    [1] 257 151 426

``` r
mean(high(his))
```

    [1] 0.6021667

``` r
# the look-alikes of each hospital
where <- h$hospital[!is.na(h$chol) & h$sex == 1 & h$cp == 4 &
                      h$age >= 50 & h$age <= 59]
local <- tapply(like >= 240, where, mean)
local
```

     budapest longbeach 
    0.5609756 0.3513514 

``` r
library(ggplot2)
panels <- c("Look-alikes", "Model, same patient")
two <- rbind(data.frame(chol = like, panel = panels[1]),
             data.frame(chol = c(his), panel = panels[2]))
two$panel <- factor(two$panel, panels)
two$high <- two$chol >= 240
ggplot(two, aes(chol, fill = high)) +
  geom_histogram(binwidth = 20, boundary = 240) +
  geom_vline(xintercept = filled, linewidth = 0.8) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c("#9aa0a6", "#8a4b00"),
                    guide = "none") +
  coord_cartesian(xlim = c(60, 480)) +
  labs(x = "Cholesterol (mg/dL)", y = NULL) +
  theme(axis.text.y = element_blank())
```

{{% lectures/then %}}
The two lines written out, `mi()`, and the checks
{{% /lectures/then %}}
{{% /lectures/code %}}

## A reading that wobbles

Now nothing is blank. Take 9,218 real US adults of 40 to
79 from a national health survey, 2005 to 2010, linked to death records up to
2019, in which a few details are altered to protect people.[^3] We ask how
death within nine years goes with systolic pressure, the upper number. We take
pressure alone, so older age rides along: this compares people and shows no
effect of pressure.

As recorded, each 10 mm Hg goes with 16% higher odds of death.
**Now we add noise ourselves** to every reading, up or down, typically 15 mm Hg,
as a poor cuff would. The same sum gives 11%. Noise in a
predictor pulls its slope towards zero, however many people we count
([The Ruler That Wobbles](/lectures/statistics/error/)). The repair needs one
fact from outside, the size of the noise. Then each person's true pressure is one
more unknown, with a clue: the reading.

{{% lectures/walkthrough id="2" %}}
A cuff that errs by 15 reads 170. What is the pressure?
<!--slot-->

1.  Readings differ from person to person, with a variance (the spread,
    squared) of 601 in all. The cuff's own part of that is

    15² = 225

2.  The rest belongs to the people. As a share:

    (601 - 225) / 601 = 0.63

3.  From the average reading, 127, go only that share of the way to 170.

    127 + 0.63 x (170 - 127) = 154

4.  The doubt that is left is typically

    √(0.63 x 225) = 12 mm Hg

{{% lectures/result %}}

The pressure is most plausibly about 154, and with 95% probability
between 131 and 177.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{best} = \bar{w} + \lambda\,(w - \bar{w})$$

$$\lambda = 1 - \frac{\sigma_u^2}{s_w^2}$$

\(w\) is the reading, \(\bar{w}\) and \(s_w^2\) the average and variance of all
readings, \(\sigma_u\) the cuff's error. It takes pressures to follow a bell
curve.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# rounded as in the steps
all_var <- round(var(reading))
noise_var <- 15^2
kept <- round((all_var - noise_var) / all_var, 2)
crowd <- round(mean(reading))
best <- crowd + kept * (170 - crowd)
give <- sqrt(kept * noise_var)
c(all = all_var, kept = kept, best = best, give = give)
```

          all      kept      best      give 
    601.00000   0.63000 154.09000  11.90588 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A high reading is partly high pressure and partly bad luck: the weighted average
of [Curves That Stay in the Family](/lectures/bayesian-statistics/families/). The full model
takes turns again. It draws a true pressure for each person, from the reading
and from whether they died, learns how pressures are spread, and then learns the
line for death from them.[^4]

<figure id="fig-slope">
<img src="figures/fig-slope-1.svg" alt="Three horizontal intervals for how much the odds of death rise per 10 mm Hg. As recorded, about 1.16. With added noise taken at face value, clearly lower, about 1.11. With the noise modelled, back up to about 1.18, with a wider interval that covers the recorded value." loading="lazy">
<figcaption>Figure 2: Noise that is believed flattens the slope. Modelled, it comes back, with more doubt.</figcaption>
</figure>

The model says 19% higher odds (95% credible interval
14 to 23) in <a href="#fig-slope" class="quarto-xref">Figure 2</a>, where the spoiled
readings, taken at their word, said 11%, and the recorded ones,
our stand-in for the truth, 16%. It is a little high, and less sure:
knowing that a ruler wobbles does not steady it.

{{% lectures/deeper %}}
The sampler: its steps, its checks, a known truth
<!--slot-->

The unknowns are the line <span class="lc-nowrap">\((a, b)\),</span> the crowd \((m, \tau)\) and all true
pressures <span class="lc-nowrap">\(p_i\).</span> The reading is <span class="lc-nowrap">\(w_i = p_i + u_i\),</span> with
\(u_i \sim N(0, 15^2)\) and <span class="lc-nowrap">\(p_i \sim N(m, \tau^2)\).</span>

Without the outcome, \(p_i\) given \(w_i\) is normal, with the middle and spread
of the walkthrough. Step 1 proposes from that and keeps the proposal with a
chance that depends only on how well it explains whether this person died, a
**Metropolis** step. Step 3 is the walker of
[What We Believed Before](/lectures/statistics/bayes/#a-walker-in-the-fog) on
the line. The priors are flat.

A shortcut agrees. Dividing the shrunken slope (on the log odds scale) by
\(\lambda\) is called **regression calibration**. On the same readings it gives
18% higher odds, the sampler 19%.

The recorded pressures are no true truth, so we also try an invented one, a
**simulation**: 9,218 people, bell-shaped pressures, and odds that rise
by exactly 16% per 10 mm Hg.

One data set carries its own luck. Here the true pressures would give
15%, the noisy readings give 7%, and the sampler
12% (8 to 17), an interval that holds
the 16 we put in. Over 100 such data sets the shortcut averages
16%, and believing the readings
10%.
R-hat is at most 1.003 and the effective sample size at least
about 540.

`brms` writes the same kind of model as
`bf(dead ~ mi(reading), family = bernoulli()) + bf(reading | mi(error) ~ 1)`,
with the size of the noise in a column `error`. Its Stan program lists the true
values among the parameters. We read that program and did not fit it.

{{% lectures/code %}}

``` r
fix_by <- function(error) {
  lambda <- 1 - error^2 / var(reading)
  exp(log(believed[1]) / lambda)
}
round(sapply(c(ten = 10, fifteen = 15, twenty = 20), fix_by), 3)
```

        ten.odds fifteen.odds  twenty.odds 
           1.135        1.184        1.373 

``` r
set.seed(11)
true_p <- rnorm(9218, 127, 19)
died <- rbinom(9218, 1, plogis(-2 + log(1.16) * (true_p - 130) / 10))
noisy_p <- true_p + rnorm(9218, 0, 15)
slope_of <- function(y, p) {
  coef(glm(y ~ I(p / 10), family = binomial))[[2]]
}
test <- sapply(four(noisy_p, died, error = 15),
               function(ch) ch[, 2])
known <- c(perfect = exp(slope_of(died, true_p)),
           believed = exp(slope_of(died, noisy_p)),
           middle(exp(test)))
round(known, 3)
```

     perfect believed                            
       1.151    1.074    1.125    1.079    1.174 

``` r
# 100 more such data sets, with the shortcut in place of sampling
many <- sapply(1:100, function(i) {
  p <- rnorm(9218, 127, 19)
  y <- rbinom(9218, 1, plogis(-2 + log(1.16) * (p - 130) / 10))
  w <- p + rnorm(9218, 0, 15)
  b <- slope_of(y, w)
  exp(c(believed = b, mended = b / (1 - 15^2 / var(w))))
})
round(rowMeans(many), 3)
```

    believed   mended 
       1.096    1.160 

``` r
ess <- c(real = rstan::ess_bulk(slopes), known = rstan::ess_bulk(test))
rhat <- c(real = rstan::Rhat(slopes), known = rstan::Rhat(test))
round(rbind(ess, rhat), 3)
```

            real   known
    ess  542.289 568.708
    rhat   1.003   1.003

{{% /lectures/code %}}
{{% /lectures/deeper %}}

A yes or no at nine years threw something away: *when*.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
dead <- as.numeric(cohort$died == 1 & cohort$months <= 108)
c(people = nrow(cohort), died_in_9_years = sum(dead))
```

             people died_in_9_years 
               9218            1221 

``` r
set.seed(1)   # the noise is ours, typically 15 mm Hg
reading <- cohort$sbp + rnorm(nrow(cohort), 0, 15)
line <- function(p) {
  g <- glm(dead ~ I(p / 10), family = binomial)
  setNames(exp(c(coef(g)[2], confint.default(g)[2, ])),
           c("odds", "low", "high"))
}
recorded <- line(cohort$sbp)
believed <- line(reading)
round(rbind(recorded, believed), 3)
```

              odds   low  high
    recorded 1.163 1.130 1.198
    believed 1.112 1.085 1.138

{{% lectures/then %}}
A cuff that errs by 15 reads 170. What is the pressure?
{{% /lectures/then %}}

``` r
sampler <- function(reading, dead, error, draws = 2500) {
  n <- length(reading)
  p <- reading                    # true pressures: a first guess
  centre <- mean(reading)
  spread <- sqrt(var(reading) - error^2)
  start <- glm(dead ~ I((reading - 130) / 10), family = binomial)
  line <- unname(coef(start))
  step <- t(chol(vcov(start))) * 1.7
  loglik <- function(line, p) {   # for each person
    eta <- line[1] + line[2] * (p - 130) / 10
    dead * eta - log1p(exp(eta))
  }
  now <- loglik(line, p)
  out <- matrix(NA, draws, 2)
  for (i in seq_len(draws)) {
    # 1. each true pressure, from its reading and the outcome
    part <- spread^2 / (spread^2 + error^2)
    new <- rnorm(n, centre + part * (reading - centre),
                 sqrt(part) * error)
    then <- loglik(line, new)
    keep <- log(runif(n)) < then - now
    p[keep] <- new[keep]
    now[keep] <- then[keep]
    # 2. the crowd of pressures, from the true ones
    centre <- rnorm(1, mean(p), spread / sqrt(n))
    spread <- sqrt(sum((p - centre)^2) / rchisq(1, n))
    # 3. the line for death, from the true pressures
    new <- line + as.vector(step %*% rnorm(2))
    then <- loglik(new, p)
    if (log(runif(1)) < sum(then) - sum(now)) {
      line <- new
      now <- then
    }
    out[i, ] <- line
  }
  out[-(1:500), ]                 # drop the warm-up
}
four <- function(...) {           # four chains
  lapply(1:4, function(k) {
    set.seed(k)
    sampler(...)
  })
}
```

``` r
chains <- four(reading, dead, error = 15)
slopes <- sapply(chains, function(ch) ch[, 2])
modelled <- middle(exp(slopes))
round(modelled, 3)
```

    [1] 1.187 1.143 1.232

``` r
rows <- c("As recorded", "Noise added,\nbelieved",
          "Noise added,\nmodelled")
three <- data.frame(rbind(recorded, believed, modelled))
names(three) <- c("mid", "low", "high")
three$what <- factor(rows, rev(rows))
ggplot(three, aes(mid, what)) +
  geom_vline(xintercept = recorded[1], linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = what),
               linewidth = 1, colour = "#0f7981") +
  geom_point(size = 3.2) +
  labs(x = "Odds of death per 10 mm Hg, times", y = NULL)
```

{{% lectures/then %}}
The sampler: its steps, its checks, a known truth
{{% /lectures/then %}}
{{% /lectures/code %}}

## Alive at least this long

For those who died, the time watched is the time of death.
For the living, the time of death is a number that nobody knows yet, but it is
larger than the time watched. Such a time is **censored**
([When Does the Clock Start?](/lectures/survival-analysis/time-zero/)): a blank with a
floor.

To test a model past what it saw, we draw 2,000 of these adults by lot and
**pretend that the study closed after 4 years**.

By then 93 had died and 1,907 were
alive. Writing "died at 4 years" for the living would kill everybody, and
dropping them leaves a study in which everybody died.

Instead we give the time of death a curve, the **Weibull**, whose danger rises or
falls steadily, shifted by age, sex and pressure
([Time That Stretches](/lectures/survival-analysis/aft/)). A death tells it a time. A
living person tells it "later than 4".

{{% lectures/walkthrough id="3" %}}
Alive when we stopped looking. Alive at eight years?
<!--slot-->

Take a man of 70 with a pressure of 150, alive at 4 years.

1.  Of 1,000 such men, the fitted curve has this many alive at 4 years and at 8.

    891 and 779

2.  Our man is one of the 891. The others drop out.

3.  Among those, count who reach 8 years.

    779 / 891 =
    0.87

{{% lectures/result %}}

The time of death is beyond 8 years with a probability of about
87 in 100, and between 4 and 8 years with about
13.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$P(T > 8 \mid T > 4) = \frac{S(8)}{S(4)}$$

\(T\) is the unknown time of death and \(S(t)\) the curve's share still alive at
\(t\) years.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Now draw every living person a time of death beyond 4 years, again and again.

<figure id="fig-ahead">
<img src="figures/fig-ahead-1.svg" alt="Share dead against years since the examination. A stepped line of what happened and a shaded band from the model rise together up to 4 years. After the dashed line at 4 years the observed line runs near the upper edge of the band, which widens." loading="lazy">
<figcaption>Figure 3: The model saw only what is left of the dashed line. Band: its 95% credible interval for the share dead. Line: what happened.</figcaption>
</figure>

It expects 98 of the 1,907 to die between
years 4 and 8 (95% range 66 to 139). In fact
133 did: inside the range, near its top, and the middle guess fell
26% short (<a href="#fig-ahead" class="quarto-xref">Figure 3</a>). The curve's shape filled
in the unseen years, and we took it on trust.

{{% lectures/deeper %}}
The likelihood with a floor, `cens()`, and the checks
<!--slot-->

A person who died at \(t\) contributes the density \(f(t)\) to the likelihood. A
person alive at \(c\) contributes the chance of lasting longer:

$$S(c) = \int_c^\infty f(t)\, dt$$

The right side says: every possible value of the unknown time, weighted by how
likely it is. So there are two ways to the same posterior. Give each censored
time a parameter with a floor and draw it, or add them all up at once, which is
what Stan does with `years | cens(alive)`
([likelihood](/lectures/statistics/likelihood/)). We drew the times afterwards.
For a Weibull with shape \(k\) and scale <span class="lc-nowrap">\(s\),</span> a time beyond \(c\) is

$$T = s \left( (c/s)^k + E \right)^{1/k}$$

where \(E\) is a draw from the exponential distribution with mean 1. In `brms`
the line predicts the logarithm of the *mean* time <span class="lc-nowrap">\(\mu\),</span> so
<span class="lc-nowrap">\(s = \mu / \Gamma(1 + 1/k)\).</span>

The priors are normal around 3.5 (standard deviation 1.5) for the log mean time
of an average person, normal around 0 (0.5) for slopes, and Gamma(4, 3) for the
shape.

Divergences: 0. The shape is
1.11: a danger that rises with time, if at all, slowly.
The mean survival that such a fit implies lies far beyond anything watched, and
should not be quoted.

**What to report.** "Time to death was modelled with a Weibull regression on
systolic pressure, age and sex (`brms`), follow-up cut at 4 years, with
censored times entered as such. Predictions beyond 4 years extrapolate the
Weibull shape."

{{% lectures/code %}}

``` r
s <- summary(floor_fit)
round(rbind(s$fixed, s$spec_pars)[, c(1, 3:6)], 3)
```

              Estimate l-95% CI u-95% CI  Rhat Bulk_ESS
    Intercept    4.459    3.856    5.157 1.004  925.149
    p           -0.063   -0.149    0.031 1.002 1333.049
    age         -0.657   -0.873   -0.466 1.003 1070.440
    male        -0.373   -0.737   -0.029 1.002 1682.042
    shape        1.114    0.930    1.323 1.003  947.646

``` r
floor_check <- check(floor_fit)
round(floor_check, 3)
```

    diverged     rhat      ess 
       0.000    1.004  925.149 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
few <- cohort[sample(nrow(cohort), 2000), ]
few$years <- few$months / 12
early <- data.frame(
  years = pmin(few$years, 4),                 # time watched
  alive = as.numeric(!(few$died == 1 & few$years <= 4)),
  p = (few$sbp - 130) / 10,
  age = (few$age - 60) / 10,
  male = as.numeric(few$sex == "male"))
table(alive = early$alive)
```

    alive
       0    1 
      93 1907 

``` r
floor_fit <- brm(
  years | cens(alive) ~ p + age + male, data = early,
  family = weibull(),
  prior = c(prior(normal(3.5, 1.5), class = Intercept),
            prior(normal(0, 0.5), class = b),
            prior(gamma(4, 3), class = shape)),
  chains = 4, iter = 1000, cores = 1, seed = 4,
  refresh = 0, silent = 2)
fixef(floor_fit)
```

                 Estimate  Est.Error       Q2.5       Q97.5
    Intercept  4.45942300 0.33629353  3.8559676  5.15664483
    p         -0.06286821 0.04541879 -0.1488514  0.03083746
    age       -0.65710450 0.10683156 -0.8727815 -0.46551497
    male      -0.37289370 0.17859404 -0.7366612 -0.02929323

``` r
d <- as.matrix(floor_fit)
k <- d[, "shape"]
B <- d[, c("b_Intercept", "b_p", "b_age", "b_male")]
# Weibull scale, one row a draw and one column a person
scale_of <- function(X) exp(B %*% t(X)) / gamma(1 + 1 / k)
# a man of 70 with a pressure of 150
one <- scale_of(rbind(c(1, 2, 1, 1)))
at4 <- median(exp(-(4 / one)^k))
at8 <- median(exp(-(8 / one)^k))
round(1000 * c(at4, at8))
```

    [1] 891 779

``` r
living <- which(early$alive == 1)
X <- cbind(1, early$p, early$age, early$male)
scales <- scale_of(X)
set.seed(5)
# Weibull times that are known to be beyond 4 years
luck <- matrix(rexp(length(k) * length(living)), length(k))
death <- scales[, living] * ((4 / scales[, living])^k + luck)^(1 / k)
expected <- middle(rowSums(death <= 8))
actual <- sum(few$died == 1 & few$years > 4 & few$months <= 96)
c(expected = expected, actual = actual)
```

    expected1 expected2 expected3    actual 
           98        66       139       133 

``` r
years <- seq(0, 8, 0.25)
ahead <- t(sapply(years, function(t) {
  middle(rowMeans(1 - exp(-(t / scales)^k)))
}))
ahead <- data.frame(years = years, mid = ahead[, 1],
                    low = ahead[, 2], high = ahead[, 3])
ahead$real <- sapply(years, function(t) {
  mean(few$died == 1 & few$months <= 12 * t)
})
ggplot(ahead, aes(years)) +
  geom_ribbon(aes(ymin = 100 * low, ymax = 100 * high),
              fill = "#0f7981", alpha = 0.3) +
  geom_step(aes(y = 100 * real), linewidth = 0.9) +
  geom_vline(xintercept = 4, linetype = "dashed") +
  annotate("text", x = 3.8, y = 11, label = "study closes",
           hjust = 1) +
  scale_y_continuous(breaks = c(0, 5, 10)) +
  labs(x = "Years since the examination",
       y = "Dead, in 100")
```

{{% lectures/then %}}
The likelihood with a floor, `cens()`, and the checks
{{% /lectures/then %}}
{{% /lectures/code %}}

## One repair, three clues

Each unknown gets a distribution, and later sums carry its doubt, which a value
filled in once cannot. Statisticians have long put blanks
and censored values under one roof, as data only coarsely known.[^5] Even
"which of two kinds of patient is this?" is an unknown number, which a **mixture
model** draws with the rest.
[Multiple imputation](/lectures/statistics/missing/) does the same in separate
steps.

{{% lectures/takeaway %}}

A blank has no clue of its own, a noisy reading has a blurred one, and a
censored time has a floor.

{{% /lectures/takeaway %}}

## What we still take on trust

A model always returns a distribution. Whether it sits in the right place, it
cannot check.

**Why is it blank?** We **simulate** 600 patients whose cholesterol we know, and
hide about a third in three ways: by lot; more often in the old, whose age is
written down; and more often when the cholesterol itself is high.

<figure id="fig-trust">
<img src="figures/fig-trust-1.svg" alt="Three rows. Hidden by lot: cross and dot both lie near the line of the truth, 59 in 100. Old hidden more often: the cross falls a little to the left, the dot sits on the line. High values hidden more often: cross and dot both lie far to the left, near 40 in 100, with a narrow interval." loading="lazy">
<figcaption>Figure 4: Simulated patients, share with high cholesterol. Line: truth. Cross: values seen. Dot: model, 95% interval.</figcaption>
</figure>

The truth is 59 in 100. By lot, the model says 57.
When the old go unmeasured, the values seen run low (54) and the
model puts them right (59), because it knows each age. When high
values hide themselves, it says 41 (38 to
44): badly wrong, and as sure as before (<a href="#fig-trust" class="quarto-xref">Figure 4</a>).

A real file does not say which of the three it is. Blanks that do not depend on
the hidden value, given what is written down, are called **missing at random**,
and that is assumed, never shown.[^6]

**Are the Swiss like the others?** The file cannot say. We told the model: like Budapest patients of the same age, sex and chest pain, give
or take 8 in 100, about 20 mg/dL.

<figure id="fig-swiss">
<img src="figures/fig-swiss-1.svg" alt="A histogram of the model's draws for the Swiss difference, a bell centred on zero and spread from about minus 25 to plus 25 per cent, lying exactly under the smooth curve of the prior." loading="lazy">
<figcaption>Figure 5: Swiss against Budapest: what we told the model (line) and what it believes after the data (bars).</figcaption>
</figure>

The model learnt nothing and handed our assumption back (<a href="#fig-swiss" class="quarto-xref">Figure 5</a>). Had Swiss
cholesterol run 30 mg/dL higher, about 77 in 100 Swiss patients
would be high rather than 59; 30 lower, about 40.

**Other givens.** We knew the cuff's error because we made it. Believe 10 mm Hg
and the slope from the same readings is 14%; believe 20, and it
is 37%. A real study must measure it, by reading people twice. A
censored time assumes that those no longer watched fare like those watched.

{{% lectures/deeper %}}
When the blank depends on itself
<!--slot-->

Let \(R\) say that a value is seen. The model uses
\(p(\text{values} \mid \ldots)\) learnt from the seen ones, and gives it to the
unseen. That is right if

$$P(R \mid c, x, y) = P(R \mid x, y)$$

so that the chance of being seen does not depend on the value \(c\) once the
rest is given. If it does, the seen are a filtered crowd, and no amount of them
shows what was filtered out.

The honest moves are to add columns that explain who is missing, and to vary the
guess and report what changes: shift the imputed values, as above, or write a
model for \(R\) itself, which rests on assumptions just as strong. See
[What the Blanks Know](/lectures/statistics/missing/) for the shift, and
[The Missing Rows](/lectures/causal-inference/selection/) for what missing rows do to
questions about causes.

In our simulation the slope fared better than the share. In truth the odds at
275 mg/dL are 1.49 times those
at 225. The fits say 1.71 with hiding by lot,
1.79 by age and 1.64 by the
value itself. All three intervals hold the truth, though all sit above it, the
luck of one draw of patients. A hiding that depends on the predictor alone can
leave a regression slope roughly in place while it wrecks the predictor's
average.
Divergences in the three fits: 0.

{{% lectures/code %}}

``` r
round(t(sapply(hidden, function(x) x$odds)), 2)
```

          [,1] [,2] [,3]
    lot   1.71 1.42 2.10
    age   1.79 1.46 2.22
    value 1.64 1.29 2.12

``` r
hide_checks <- t(sapply(hidden, function(x) x$check))
round(hide_checks, 3)
```

          diverged  rhat      ess
    lot          0 1.006 1171.300
    age          0 1.003 1003.544
    value        0 1.005 1030.979

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(5)
n <- 600
age <- rnorm(n)
male <- rbinom(n, 1, 0.75)
nopain <- rbinom(n, 1, 0.5)
cholest <- 0.4 * age + 1.2 * rnorm(n)  # in the model's steps
p_ill <- plogis(-1 + 0.4 * cholest + 0.5 * age + male +
                  1.5 * nopain)
town <- data.frame(disease = rbinom(n, 1, p_ill), chol = cholest,
                   age, male, nopain, longbeach = 0, swiss = 0)
chance <- list(lot = rep(1 / 3, n),
               age = plogis(-1 + 2 * age),
               value = plogis(-1.2 + 2 * cholest / 1.2))
u <- runif(n)
truth <- mean(high(to_mg(cholest)))
truth
```

    [1] 0.5933333

``` r
hidden <- lapply(chance, function(p) {
  d <- town
  d$chol[u < p] <- NA
  f <- update(fit, newdata = d, recompile = FALSE, chains = 4,
              iter = 1000, cores = 1, seed = 7,
              refresh = 0, silent = 2)
  draws <- as.matrix(f)
  g <- to_mg(draws[, grep("^Ymi_chol", colnames(draws))])
  left <- to_mg(d$chol[!is.na(d$chol)])
  list(seen = mean(high(left)),
       model = middle((sum(high(left)) + rowSums(high(g))) / n),
       odds = odds(f),
       check = check(f))
})
res <- t(sapply(hidden, function(x) c(seen = x$seen, x$model)))
round(res, 3)
```

           seen                  
    lot   0.574 0.575 0.552 0.602
    age   0.537 0.592 0.562 0.620
    value 0.401 0.410 0.382 0.437

``` r
why <- c("Hidden by lot", "Old hidden\nmore often",
         "High values\nhidden more")
tr <- data.frame(why = factor(why, rev(why)), 100 * res)
names(tr)[2:5] <- c("seen", "mid", "low", "high")
ggplot(tr, aes(mid, why)) +
  geom_vline(xintercept = 100 * truth, linewidth = 0.8) +
  geom_segment(aes(x = low, xend = high, yend = why),
               linewidth = 1, colour = "#0f7981") +
  geom_point(size = 3.2, colour = "#0f7981") +
  geom_point(aes(x = seen), shape = 4, size = 3.5, stroke = 1.2,
             colour = "#8a4b00") +
  labs(x = "High cholesterol, in 100", y = NULL)
```

``` r
shift <- 20 * w[, "b_chol_swiss"]  # per cent, nearly
round(c(mean = mean(shift), sd = sd(shift)), 1)
```

    mean   sd 
     0.7  7.8 

``` r
swiss_guess <- guess[, h$hospital[is.na(h$chol)] == "switzerland"]
moved <- sapply(c(lower = -30, as_told = 0, higher = 30),
                function(by) median(rowMeans(high(swiss_guess + by))))
round(moved, 2)
```

      lower as_told  higher 
       0.40    0.59    0.77 

``` r
ggplot(data.frame(shift = shift), aes(shift)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 1.6,
                 fill = "#9aa0a6") +
  stat_function(fun = dnorm, args = list(0, 8), linewidth = 0.9) +
  labs(x = "Swiss against Budapest (%)", y = NULL) +
  theme(axis.text.y = element_blank())
```

{{% lectures/then %}}
When the blank depends on itself
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> About 51 in 100 of the 617 patients have high
> cholesterol (45 to 55), if blanks do not hide high or low
> values and the Swiss resemble patients elsewhere. The second cannot be checked
> at all.

A drawn value is for counting. It never goes into a patient's record: a patient
who needs a cholesterol needs a blood test.

"So a blank borrows from its own row," says the doctor. "Our next report is by
province, and some provinces have hardly any people. Can a place borrow from
next door?"

Next: [Neighbours Know Something](/lectures/bayesian-statistics/maps/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The `mi()` terms
    below come from `brms`: Bürkner, P.-C. (2017). *Journal of Statistical
    Software*, 80(1). <https://doi.org/10.18637/jss.v080.i01>

[^2]: Tanner, M. A., & Wong, W. H. (1987). The calculation of posterior
    distributions by data augmentation. *Journal of the American Statistical
    Association*, 82(398), 528-540.
    <https://doi.org/10.1080/01621459.1987.10478458>

[^3]: National Center for Health Statistics. *National Health and
    Nutrition Examination Survey*, 2005-2010, with the public-use linked
    mortality files. <https://wwwn.cdc.gov/nchs/nhanes/>. US government data.
    Our analyses do not use the survey's weights.

[^4]: Richardson, S., & Gilks, W. R. (1993). A Bayesian approach to
    measurement error problems in epidemiology using conditional independence
    models. *American Journal of Epidemiology*, 138(6), 430-442.
    <https://doi.org/10.1093/oxfordjournals.aje.a116875>

[^5]: Heitjan, D. F., & Rubin, D. B. (1991). Ignorability and coarse
    data. *The Annals of Statistics*, 19(4), 2244-2253.
    <https://doi.org/10.1214/aos/1176348396>

[^6]: Rubin, D. B. (1976). Inference and missing data. *Biometrika*, 63(3),
    581-592. <https://doi.org/10.1093/biomet/63.3.581>. For Bayesian analysis
    the process that makes blanks may then be left out, if its parameters are
    also separate from those of interest.
