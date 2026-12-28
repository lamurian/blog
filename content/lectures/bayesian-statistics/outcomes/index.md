---
title: Yes, No, How Many
description: >-
  A yes or no, a count, an answer such as "several days": each changes the last
  step of a model. When a small group never says yes, a prior keeps the model
  from being infinitely sure.
date: 2022-10-22T00:00:00.000Z
weight: 60
tags:
  - probability-theory
  - uncertainty
  - regression
  - r
math: true
aliases:
  - /lectures/bayes/outcomes/
  - /lectures/bayes/outcomes/slide/
params:
  kind: lecture
---


The doctor is writing a page of advice at the heart clinic and reads you one line
of it. "Women with typical angina need not fear heart disease." Typical angina is
the textbook pain of a heart short of blood. "Not one woman in the folder who had
it was ill," says the doctor, with the pen still moving.

A line like that passes [your desk](/lectures/bayesian-statistics/updating/) first. The
folder holds 303 records of patients examined at the Cleveland Clinic in the
1980s, and you ask the doctor to wait.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
women <- heart[heart$sex == 0, ]
women$typical <- as.numeric(women$cp == 3) # typical angina
tab <- table(typical = women$typical, disease = women$disease)
tab
```

           disease
    typical FALSE TRUE
          0    68   24
          1     4    0

{{% /lectures/code %}}

## The line stays, the last step changes

Much of what a clinic writes down is a yes or no, a count or a phrase such as
"several days". As with the
[blood pressures](/lectures/bayesian-statistics/regression/), what we know about
a person still moves something along a line. What changes is how the line turns
into an answer.

{{% lectures/table %}}
<div class="table-scroll">

| Answer          | The line moves    | Luck then picks        |
|:----------------|:------------------|:-----------------------|
| A pressure      | the average       | a value around it      |
| Yes or no       | the chance        | yes or no, like a coin |
| A count         | the average count | 0, 1, 2 and so on      |
| Ordered answers | a hidden amount   | the step it falls on   |

</div>
<!--slot-->
Four kinds of answer, four last steps.
{{% /lectures/table %}}

The rest is as before. The **prior**, what we believed before the data, combines
with the **likelihood**, which is how well each value explains the data, into the
**posterior**, what to believe now.

## Four women, and a model that is sure

One record is in the folder twice, which leaves 302 patients, and
96 of them are women. All had an X-ray of the arteries of the heart,
and "heart disease" means at least one artery narrowed by more than half. Our
copy had the diagnosis written backwards, and we use the repaired one.[^1]

{{% lectures/table %}}
<div class="table-scroll">

| Chest pain         | Women | With heart disease |
|:-------------------|------:|-------------------:|
| Typical angina     |     4 |                  0 |
| Any other, or none |    92 |                 24 |

</div>
<!--slot-->
One corner of the folder is empty.
{{% /lectures/table %}}

A yes or no is usually modelled by **logistic regression**
([Predicting Yes or No](/lectures/biostatistics/glm/)). Its line works on the
**odds**, the chance of yes divided by the chance of no, and typical angina
multiplies the odds by some number. Ordinary software looks for the number under
which these 96 women are most probable.

It finds no such number. With nobody ill among the 4, multiplying the odds by
one in a thousand explains them better than by one in a hundred, one in a million
better still, and so on without end. The software counts in units that each
divide the odds by about 2.7. It stops only because it is told to, reporting
−5.5 after 5 steps and
−25.5 after 25, with an error bar
that runs from "never" to "always".

This is called **separation**, meaning a group in which every answer is the
same.[^2] Taken at its word, the model says that a woman with typical angina
cannot have heart disease. The doctor's sentence says the same, and
four women cannot show it, so no advice should rest on it.

{{% lectures/code %}}

``` r
runs <- function(steps) { # stop the search after so many steps
  m <- glm(disease ~ typical, family = binomial, data = women,
           control = list(maxit = steps, epsilon = 1e-30))
  c(steps = steps, coef(summary(m))["typical", 1:2])
}
search <- t(sapply(c(5, 10, 15, 25), runs))
signif(search, 3)
```

         steps Estimate Std. Error
    [1,]     5    -5.52   8.09e+00
    [2,]    10   -10.50   9.85e+01
    [3,]    15   -15.50   1.20e+03
    [4,]    25   -25.50   1.78e+05

{{% /lectures/code %}}

## The prior brings the model back

Picture a landscape whose height says how well each multiplier fits. From the data
alone it climbs towards "never" and then runs flat, with no top. A prior that
calls wild multipliers unlikely pulls the flat part down.

Ours says that typical angina most likely changes little, that a multiplier of 10
either way is quite possible, and that beyond about
130 times up or down we would be surprised. For
the other women's level we expect anything from about
5 to 95 in 100.[^3]

<figure id="fig-hill">
<img src="figures/fig-hill-1.svg" alt="Three stacked curves over the odds multiplier, from far below one in 10,000 to above 100. The curve of the data alone is flat at its highest on the whole left side and falls to nothing to the right of one. The prior is a wide bell centred at one. The posterior, both together, is a hill with its top below one and a long tail to the left that sinks to nothing." loading="lazy">
<figcaption>Figure 1: What typical angina does to the odds. The data never come down on the left. The prior does.</figcaption>
</figure>

In <a href="#fig-hill" class="quarto-xref">Figure 1</a> the dashed line marks "makes no difference". By the data alone, that
explains the women only about 30% as well as "never" does.

{{% lectures/keynumber %}}
9 in 100
<!--slot-->

is the chance of heart disease we now give the next woman with typical angina.
Given this model and prior, the share among such women lies between nearly none
and 39 in 100 with 95% probability (a credible interval).

{{% /lectures/keynumber %}}

For the 92 other women the answer is 26 in 100
(18 to 35), about what plain counting
gives.

{{% lectures/deeper %}}
The model, the grid and Stan
<!--slot-->

For woman <span class="lc-nowrap">\(i\),</span> with \(y_i = 1\) for disease and \(t_i = 1\) for typical angina:

$$y_i \sim \text{Bernoulli}(p_i)$$

$$\log \frac{p_i}{1 - p_i} = a + b\, t_i$$

$$a \sim N(0,\, 1.5^2), \quad b \sim N(0,\, 2.5^2)$$

\(a\) is the level of the other women and \(b\) the push of typical angina, both
in log odds, so that \(e^b\) is the odds multiplier. With two unknowns a grid is
exact enough to be the yardstick. Its code is in the R code of this section.
The same model also runs in Stan through `brms`.

The checks pass (they are explained in
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/#did-the-engine-run)).
Stan puts the chance at 9 in 100, the grid at
9, and the upper ends at 37 and
39. Draws carry some luck, so we quote the grid.

`brms` normally centres the predictors and puts the prior on the intercept at the
average person. The formula above switches that off.

**For a report.** "Disease was modelled by logistic regression on typical angina,
with normal priors of mean 0 and standard deviation 1.5 on the level of the other
women and 2.5 on the log odds ratio. No woman with typical angina (0 of 4) had
disease, so the maximum likelihood estimate does not exist. The posterior mean
risk was 9% (95% credible interval
0.1 to 39%), and it was sensitive
to the prior."

{{% lectures/code %}}

``` r
suppressPackageStartupMessages(library(brms))
# "0 + Intercept" puts the first prior on the other women,
# not on the average woman
yes_no <- brm(
  disease ~ 0 + Intercept + typical,
  data = transform(women, disease = as.numeric(disease)),
  family = bernoulli(),
  prior = c(
    prior(normal(0, 1.5), class = b, coef = Intercept),
    prior(normal(0, 2.5), class = b, coef = typical)),
  chains = 4, iter = 2000, cores = 1, seed = 1,
  refresh = 0, silent = 2
)
check <- function(fit) {
  s <- posterior::summarise_draws(fit)
  nuts <- nuts_params(fit)
  c(divergences = sum(nuts$Value[nuts$Parameter ==
                                   "divergent__"]),
    rhat = max(s$rhat, na.rm = TRUE),
    ess = min(s$ess_bulk, s$ess_tail, na.rm = TRUE))
}
round(check(yes_no), 3)
```

    divergences        rhat         ess 
          0.000       1.004    1778.428 

``` r
d <- as.matrix(yes_no)
stan <- plogis(d[, "b_Intercept"] + d[, "b_typical"])
stan <- c(mean = mean(stan), quantile(stan, c(0.025, 0.975)))
round(100 * rbind(grid = typical, stan = stan), 1)
```

         mean low high
    grid  8.6 0.1 39.4
    stan  8.5 0.1 37.0

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# log likelihood: a is the level of the other women,
# b the push of typical angina, both as log odds
fits <- function(a, b) {
  y0 * plogis(a, log.p = TRUE) +
    (n0 - y0) * plogis(-a, log.p = TRUE) +
    y1 * plogis(a + b, log.p = TRUE) +
    (n1 - y1) * plogis(-(a + b), log.p = TRUE)
}
# the posterior on a grid, for a prior of a given width on b
posterior <- function(width) {
  g <- expand.grid(a = seq(-2.3, 0.1, 0.01),
                   b = seq(-60, 15, 0.02))
  h <- fits(g$a, g$b) + dnorm(g$a, 0, 1.5, log = TRUE) +
    dnorm(g$b, 0, width, log = TRUE)
  g$p <- exp(h - max(h))
  g$p <- g$p / sum(g$p)
  g
}
# average and 95% range of a chance, weighted over the grid
range95 <- function(chance, p) {
  o <- order(chance)
  w <- cumsum(p[o])
  c(mean = sum(chance * p),
    low = chance[[o[which(w >= 0.025)[1]]]],
    high = chance[[o[which(w >= 0.975)[1]]]])
}
ours <- posterior(2.5)
typical <- range95(plogis(ours$a + ours$b), ours$p)
others <- range95(plogis(ours$a), ours$p)
round(100 * rbind(typical, others), 1)
```

            mean  low high
    typical  8.6  0.1 39.4
    others  26.2 17.9 35.4

``` r
library(ggplot2)
b <- seq(-12, 5, 0.05)
data_only <- sapply(b, function(x) {
  optimize(fits, c(-4, 2), b = x, maximum = TRUE)$objective
})
kinds <- c("The data alone", "The prior", "Posterior: both")
panel <- function(x, y, i) {
  data.frame(b = x, height = y / max(y),
             kind = factor(kinds[i], levels = kinds))
}
margin <- tapply(ours$p, ours$b, sum)
at <- sort(unique(ours$b))
keep <- at >= -12 & at <= 5
curves <- rbind(panel(b, exp(data_only - max(data_only)), 1),
                panel(b, dnorm(b, 0, 2.5), 2),
                panel(at[keep], as.vector(margin)[keep], 3))
ggplot(curves, aes(b, height)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_area(fill = "#0f7981", alpha = 0.2) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  facet_wrap(~kind, ncol = 1) +
  scale_x_continuous(
    breaks = log(c(1e-4, 1e-2, 1, 100)),
    labels = c("1/10,000", "1/100", "1", "100")) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Typical angina multiplies the odds by", y = NULL)
```

{{% lectures/then %}}
The model, the grid and Stan
{{% /lectures/then %}}
{{% /lectures/code %}}

## Part of the answer we brought ourselves

Try it first with the pocket of cards from
[One Patient at a Time](/lectures/bayesian-statistics/updating/).

{{% lectures/walkthrough id="1" %}}
What do two imagined women do to none out of four?
<!--slot-->

1.  The women with typical angina give 0 cards "ill" and 4 cards
    "not ill". Counting alone says

    0 / 4 = 0 in 100

2.  Add two imagined women before the first real one, one ill and one not.

    (0 + 1) / (4 + 2) = 1 / 6

3.  Turn that into patients.

    about 17 in 100

{{% lectures/result %}}

With two imagined women the answer is 17 in 100. All of
it above zero comes from the prior.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

We ran the full model again with narrower and far wider
priors.

<figure id="fig-priors">
<img src="figures/fig-priors-1.svg" alt="Two panels of three intervals each, for a narrow, our and a very wide prior. For the four women with typical angina the dots fall from about 17 through 9 to 2 in 100, and the upper ends from about 45 to 21. For the 92 other women the three intervals are the same, around 26 in 100." loading="lazy">
<figcaption>Figure 2: Chance of heart disease (dot: average, line: 95% credible interval) under three priors.</figcaption>
</figure>

In <a href="#fig-priors" class="quarto-xref">Figure 2</a> the 92 other women get the same answer from all three priors:
the data drown them. For the 4 women the chance moves from
17 to
9 to
2 in 100.

The wide prior sounds modest, but it holds it quite possible that a chest pain multiplies the odds by a million, or divides them
by a million. The data rule out the first, so it leans towards "never".
[Where Beliefs Come From](/lectures/bayesian-statistics/priors/) met the same
trouble with flat priors.

All three agree that the share is below
45 in 100. The four
women on their own could not promise that much, because the usual exact
calculation for none out of four, which knows nothing of the others, allows
anything from 0 to 60 in 100. So data about
something never seen can show that it is uncommon, while how rare it is comes
largely from the prior.

Three other hospitals in the same records can test "never".

Among their 6 women with typical angina,
1 had heart disease. The hospitals differ too much
to settle the share, but a single ill woman is enough to end "never".

None of this makes typical angina reassuring. These women were all sent for an
X-ray of the arteries, and why each was sent shapes who is in the folder.

{{% lectures/deeper %}}
Other priors, and other ways out
<!--slot-->

**A long-tailed prior.** Gelman and colleagues proposed a Cauchy distribution with
scale 2.5 as a default for such coefficients: it always gives an answer. It also
has very long tails. Ghosh and colleagues showed that under separation the
posterior can inherit them, and advise a normal or a t distribution with more
than 1 degree of freedom.[^4]

Here it gives 6 in 100 (up to 35).

**Without Bayes.** Two classical repairs. A profile likelihood interval keeps
every value of \(b\) whose best fit is not much worse than the best of all. It has
no lower end.

Its upper end is a chance of 37 in 100.

Firth's correction adds a penalty to the likelihood, the same as a particular
prior (Jeffreys'), to reduce the bias of the usual estimate.[^5] It also
keeps the estimate finite here. For a table like ours it amounts to half a woman
in each of the four corners.

That gives 10 in 100 for the women with typical angina.

Albert and Anderson call our case quasi-complete separation, since only one of
the groups is uniform.

**With more predictors** separation hides better: a combination of columns can
split the yes from the no. Warning signs are estimates of 10 or more on the
log-odds scale, huge standard errors and a warning about chances of 0 or 1. Put
priors on every coefficient, after putting the predictors on comparable scales,
and report what a second prior gives. Do not drop the column: it is often the one
that matters.

{{% lectures/code %}}

``` r
g <- expand.grid(a = seq(-2.3, 0.1, 0.02),
                 b = seq(-600, 15, 0.1))
h <- fits(g$a, g$b) + dnorm(g$a, 0, 1.5, log = TRUE) +
  dcauchy(g$b, 0, 2.5, log = TRUE)
p <- exp(h - max(h))
cauchy <- range95(plogis(g$a + g$b), p / sum(p))
round(100 * cauchy, 1)
```

    mean  low high 
     6.1  0.0 35.4 

``` r
best <- function(b) {
  optimize(fits, c(-4, 2), b = b, maximum = TRUE)
}
top <- best(-50)$objective
drop <- qchisq(0.95, 1) / 2
b_up <- uniroot(function(b) top - best(b)$objective - drop,
                c(-10, 10))$root
upper <- plogis(best(b_up)$maximum + b_up)
round(100 * upper)
```

    [1] 37

``` r
half <- (tab["1", "TRUE"] + 0.5) / (n1 + 1)
round(100 * half)
```

    [1] 10

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
widths <- c(narrow = 1, ours = 2.5, wide = 10)
under <- lapply(widths, posterior)
both <- function(g) {
  rbind(typical = range95(plogis(g$a + g$b), g$p),
        others = range95(plogis(g$a), g$p))
}
tried <- lapply(under, both)
round(100 * t(sapply(tried, function(x) x["typical", ])), 1)
```

           mean low high
    narrow 17.4 3.0 45.0
    ours    8.6 0.1 39.4
    wide    2.1 0.0 21.1

``` r
round(100 * t(sapply(tried, function(x) x["others", ])), 1)
```

           mean  low high
    narrow 25.8 17.7 35.0
    ours   26.2 17.9 35.4
    wide   26.5 18.1 35.9

``` r
rows <- c("Narrow prior", "Our prior", "Very wide\nprior")
groups <- c(paste(n1, "women with typical angina"),
            paste(n0, "other women"))
spread <- do.call(rbind, lapply(1:3, function(i) {
  data.frame(prior = factor(rows[i], levels = rev(rows)),
             group = factor(groups, levels = groups),
             100 * tried[[i]])
}))
ggplot(spread, aes(mean, prior)) +
  geom_pointrange(aes(xmin = low, xmax = high),
                  colour = "#0f7981", linewidth = 1) +
  facet_wrap(~group, ncol = 1) +
  scale_x_continuous(limits = c(0, 50)) +
  labs(x = "Chance of heart disease, in 100", y = NULL)
```

``` r
others3 <- read.csv("../../data/hospitals.csv")
her <- others3$sex == 0 & others3$cp == 1 # 1 is typical here
elsewhere <- c(women = sum(her),
               with_disease = sum(others3$num[her] > 0))
elsewhere
```

           women with_disease 
               6            1 

{{% lectures/then %}}
Other priors, and other ways out
{{% /lectures/then %}}
{{% /lectures/code %}}

## Counts need a second knob

While the page waits, the doctor brings a count. The measles record of Hagelloch,
a German village, from 1861 lists 188 children, and for nearly every
one the child who probably passed it on. A researcher worked that out long
afterwards.[^6]
[One Child, Thirty Others](/lectures/statistics/counts/) told the story. The
doctor wants to know which school class spread it most.

{{% lectures/table %}}
<div class="table-scroll">

| Children     | How many | Others they infected | Infected nobody |
|:-------------|---------:|---------------------:|----------------:|
| Preschool    |       90 |                   34 |              70 |
| First class  |       30 |                   87 |               7 |
| Second class |       68 |                   63 |              49 |

</div>
<!--slot-->
First-class children are few and account for much.
{{% /lectures/table %}}

A count cannot fall below zero, so the line now multiplies an **average count**.
For the luck around it the first choice is the **Poisson** distribution, which is
what many small, separate chances produce. It has one knob, the average, and its
scatter follows from that.

[Curves That Stay in the Family](/lectures/bayesian-statistics/families/) showed counts far more
spread than that allows. The repair is the **negative binomial** distribution,
with a second knob, **k**, for the scatter. A large k gives the Poisson again. A
small k means that most children pass it to nobody and a few to many.

We fit both to each class with the same mild prior, under which a sick child
infects on average somewhere between 0.14 and
7 others.

<figure id="fig-counts">
<img src="figures/fig-counts-1.svg" alt="Two panels. In the first, the average number of others infected is about 0.4 for preschool, 2.8 for first class and 0.9 for second class under both models, but the negative binomial intervals are much wider. In the second, the number of children in 100 who infect nobody, the Poisson puts first class near 6 and second class near 40, far from the crosses of the record at 23 and 72, while the negative binomial intervals lie around the crosses." loading="lazy">
<figcaption>Figure 3: Each class under a Poisson and a negative binomial model (95% credible intervals), with the record.</figcaption>
</figure>

In the upper panel of <a href="#fig-counts" class="quarto-xref">Figure 3</a> the two models agree on the averages and
disagree on the doubt. The negative binomial ranges are
1.7 to 2.8 times as wide. The lower panel says
which to trust: of 100 sick second-class children the Poisson expects
40 to infect nobody, the second knob says
70, and in the record it was
72.

A first-class child is the likely source of about
2.9 others, a second-class child of
1.0. That is about
3 times as many, though anything from
1.4 to 6 times is
plausible (a 95% credible interval).

One first-class child is the
likely source for 30 of the class's 87 infections. First-class
children also fell ill early, when nearly everybody around them could still catch
it. And every source is a reconstruction.

Here the prior rescued almost nothing. With 30 to
90 children a class, no average is more than
0.1 from plain division.

{{% lectures/deeper %}}
Counts: the model, and what to check
<!--slot-->

For child \(i\) in class <span class="lc-nowrap">\(c\),</span> with \(y_i\) others infected:

$$y_i \sim \text{NegBin}(\mu_c,\, k_c)$$

$$\log \mu_c \sim N(0,\, 1)$$

$$\log k_c \sim N(0,\, 1.5^2)$$

The chance of infecting nobody is \(e^{-\mu}\) for a Poisson and

$$P(0) = \left(\frac{k}{k + \mu}\right)^{k}$$

for a negative binomial. With typical values for the first class, \(\mu\) =
2.9 and \(k\) = 0.85, that is 6 against
29 in 100.

The variance is <span class="lc-nowrap">\(\mu + \mu^2 / k\),</span> where a Poisson has <span class="lc-nowrap">\(\mu\).</span> `brms` calls
\(k\) the `shape`. Its own formula, `shape ~ 0 + class`, gives each class its
own.

**One glance at the fit.** A model should be able to produce data like ours. The
lower panel of <a href="#fig-counts" class="quarto-xref">Figure 3</a> looks at one feature, the zeros. Another is the tail:
how often a first-class child would infect 30 or more. The negative
binomial says about 1 time in 1,000. The Poisson says
practically never. In between it does less well: it expects 22 in 100
to infect five or more, and in the record 2 of 30 did.
[Can the Model Fake Our Data?](/lectures/bayesian-statistics/checking/) does this properly.

**Without that child** the first class averages
2.0 others instead of 2.9. A
result that rests so much on one person should be reported with and without.

**What the model leaves out.** It treats children as independent. Cases in an
outbreak are not: each child infected is one that nobody else can infect.

**For a report.** "The number of others infected was modelled as negative
binomial, with mean and shape for each school class. Priors: standard normal on
the log mean, normal with standard deviation 1.5 on the log shape."

{{% lectures/code %}}

``` r
mu <- exp(d[, "b_classfirst"])
k <- exp(d[, "b_shape_classfirst"])
tail_nb <- mean(pnbinom(most - 1, size = k, mu = mu,
                        lower.tail = FALSE))
tail_pois <- ppois(most - 1, raw$mean[2], lower.tail = FALSE)
signif(c(negbin = tail_nb, poisson = tail_pois), 2)
```

     negbin poisson 
    1.0e-03 1.7e-20 

``` r
# five or more others, in the model and in the record
five <- mean(pnbinom(4, size = k, mu = mu, lower.tail = FALSE))
seen <- sum(measles$infected[measles$class == "first"] >= 5)
round(c(model_in_100 = 100 * five, record = seen), 1)
```

    model_in_100       record 
            21.8          2.0 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
measles <- read.csv("../../data/measles.csv")
# how many others each child is the likely source of
measles$infected <- tabulate(measles$infector,
                             nbins = nrow(measles))
measles$class <- factor(measles$class,
  levels = c("preschool", "first", "second"))
raw <- aggregate(infected ~ class, data = measles, function(y)
  c(children = length(y), infected = sum(y),
    nobody = sum(y == 0), mean = mean(y)))
raw <- data.frame(class = raw$class, raw$infected)
raw
```

          class children infected nobody      mean
    1 preschool       90       34     70 0.3777778
    2     first       30       87      7 2.9000000
    3    second       68       63     49 0.9264706

``` r
# one unknown for each class: a grid is enough
log_mean <- seq(-4, 3, 0.001)
poisson <- lapply(split(measles$infected, measles$class),
  function(y) {
    h <- sum(y) * log_mean - length(y) * exp(log_mean) +
      dnorm(log_mean, 0, 1, log = TRUE)
    p <- exp(h - max(h))
    p / sum(p)
  })
t(sapply(poisson, function(p)
  round(range95(exp(log_mean), p), 2)))
```

              mean  low high
    preschool 0.39 0.27 0.53
    first     2.87 2.30 3.50
    second    0.93 0.71 1.17

``` r
# an average and a scatter for each class: two knobs each
counts <- brm(
  bf(infected ~ 0 + class, shape ~ 0 + class),
  data = measles, family = negbinomial(),
  prior = c(
    prior(normal(0, 1), class = b),
    prior(normal(0, 1.5), class = b, dpar = shape)),
  chains = 4, iter = 2000, cores = 1, seed = 2,
  refresh = 0, silent = 2
)
round(check(counts), 3)
```

    divergences        rhat         ess 
          0.000       1.001    1842.177 

``` r
d <- as.matrix(counts)
summaries <- do.call(rbind, lapply(levels(measles$class),
  function(cl) {
    mu <- exp(d[, paste0("b_class", cl)])
    k <- exp(d[, paste0("b_shape_class", cl)])
    w <- poisson[[cl]]
    lambda <- exp(log_mean)
    even <- rep(1 / length(mu), length(mu))
    rows <- rbind(
      range95(mu, even), range95(lambda, w),
      range95((k / (k + mu))^k, even),
      range95(exp(-lambda), w))
    data.frame(class = cl,
      model = rep(c("Negative binomial", "Poisson"), 2),
      what = rep(c("average", "nobody"), each = 2),
      rows, k = median(k), mu = mean(mu))
  }))
cbind(summaries[, 1:3], round(summaries[, 4:6], 2))
```

           class             model    what mean  low high
    1  preschool Negative binomial average 0.41 0.24 0.66
    2  preschool           Poisson average 0.39 0.27 0.53
    3  preschool Negative binomial  nobody 0.77 0.68 0.85
    4  preschool           Poisson  nobody 0.68 0.59 0.76
    5      first Negative binomial average 2.87 1.81 4.43
    6      first           Poisson average 2.87 2.30 3.50
    7      first Negative binomial  nobody 0.30 0.17 0.45
    8      first           Poisson  nobody 0.06 0.03 0.10
    9     second Negative binomial average 1.01 0.55 1.81
    10    second           Poisson average 0.93 0.71 1.17
    11    second Negative binomial  nobody 0.70 0.59 0.80
    12    second           Poisson  nobody 0.40 0.31 0.49

``` r
panels <- c("Others one child infects, on average",
            "Of 100 sick children, infect nobody")
shown <- c("Preschool", "First class", "Second class")
models <- c("Poisson", "Negative binomial", "The record")
tidy <- function(x) {
  factor(x, levels = levels(measles$class), labels = shown)
}
draws <- summaries
scale <- ifelse(draws$what == "nobody", 100, 1)
draws[c("mean", "low", "high")] <-
  scale * draws[c("mean", "low", "high")]
record <- data.frame(
  class = rep(raw$class, 2), model = "The record",
  what = rep(c("average", "nobody"), each = 3),
  mean = c(raw$mean, 100 * raw$nobody / raw$children))
dress <- function(x) {
  x$class <- tidy(x$class)
  x$class <- factor(x$class, levels = rev(shown))
  x$model <- factor(x$model, levels = models)
  x$panel <- factor(x$what, c("average", "nobody"), panels)
  x
}
draws <- dress(draws)
record <- dress(record)
nudge <- position_dodge(width = 0.7)
ggplot(rbind(draws[names(record)], record),
       aes(mean, class, colour = model, shape = model)) +
  geom_linerange(data = draws, aes(xmin = low, xmax = high),
                 position = position_dodge2(width = 0.7),
                 linewidth = 1, show.legend = FALSE) +
  geom_point(position = position_dodge2(width = 0.7), size = 3) +
  facet_wrap(~panel, ncol = 1, scales = "free_x") +
  scale_colour_manual(values =
    c("#8a4b00", "#0f7981", "#161c26")) +
  scale_shape_manual(values = c(17, 16, 4)) +
  guides(colour = guide_legend(nrow = 2),
         shape = guide_legend(nrow = 2)) +
  labs(x = NULL, y = NULL, colour = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Counts: the model, and what to check
{{% /lectures/then %}}
{{% /lectures/code %}}

## An answer such as "several days"

A US health survey, NHANES, asked adults, who are not our patients, how often in
two weeks they had felt tired or had little energy.[^7] The four answers, from "not at all" to "nearly every
day", have an order but no known distance, as
[How Far Is "Often" from "Always"?](/lectures/psychological-statistics/ordinal/) explains.
(Its form also asks about thoughts of self-harm. We do not use that question. In
a clinic, any such answer is followed up the same day.)

The model imagines a hidden amount of tiredness, cut into four by three **cut
points**, like fences across a field. What we know about a person moves that
person along the field, and the fences stay put.

{{% lectures/walkthrough id="2" %}}
Of 100 women of 65 with a heart condition, how many give each answer?
<!--slot-->

1.  The model puts the three fences at −0.01, 1.36 and
    2.00, and a heart condition shifts a person by 0.70
    towards more tired, on the log-odds scale of logistic regression.

2.  Take the shift from each fence.

    −0.71, 0.66, 1.31

3.  Turn each into a share below that fence, as in logistic regression.

    33, 66, 79 in 100

4.  The share between two fences is the difference. Out come the four answers.

    33, 33, 13, 21 in 100

{{% lectures/result %}}

About 33 in 100 say "not at all", and
21 say "nearly every day".

{{% /lectures/result %}}
{{% lectures/formula %}}

$$P(\text{below fence } j) = \frac{1}{1 + e^{-(c_j - s)}}$$

\(c_j\) is the fence and \(s\) the shift of this person.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

<a href="#tbl-hundred" class="quarto-xref">Table 1</a> adds the doubt, and the women without a heart condition.

{{% lectures/table id="tbl-hundred" %}}

<div class="table-scroll">

| Tired                   | No heart condition | Heart condition |
|:------------------------|-------------------:|----------------:|
| Not at all              |      50 (47 to 52) |   33 (31 to 35) |
| Several days            |      30 (28 to 31) |   33 (31 to 34) |
| More than half the days |        9 (8 to 10) |   13 (12 to 14) |
| Nearly every day        |      12 (11 to 13) |   21 (19 to 23) |

</div>

<!--slot-->
Table 1: What the model expects of 100 women aged 65, with 95% credible intervals.
{{% /lectures/table %}}

With a heart condition, about 17 more women in 100
(14 to 19) are tired at least several days, and
9 more (8 to 11) nearly every day. These
are all in those surveys told of coronary heart disease or a
heart attack, and as many others of the same sex and age. So no share here is a
share of the population, and none shows that the heart causes the tiredness.

With 5,054 people the prior hardly matters, and fitted without one
the model gives the same odds ratio, 2.0. But cut the file small
and the empty corner returns. Of the 6 women under 30 with a heart
condition, not one answered "not at all". Counting alone says that such a woman
is never free of tiredness. The model says that at 25 about 26
in 100 are. It borrows from everybody else, through one set of fences and one
straight line for age, and it is only as good as those two assumptions.

{{% lectures/deeper %}}
Ordered answers: the model, the checks and a report
<!--slot-->

With \(Y\) the answer, numbered 1 to 4, and cut points
<span class="lc-nowrap">\(c_1 < c_2 < c_3\):</span>

$$\log \frac{P(Y \le j)}{P(Y > j)} = c_j - s$$

$$s = b_h h + b_d d + b_m m$$

\(h\) is 1 with a heart condition, \(d\) is age in decades from 65 and \(m\) is 1
for a man. This is the **cumulative logit**, or proportional odds, model: one
shift for all three fences.[^8] \(e^{b_h}\) is the odds ratio,
2.01 (1.80 to
2.24).

In `brms` the prior of `class = Intercept` is the prior on the fences, taken at
the average person. It allows each fence a share anywhere from nearly none to
nearly all.

**What can fail.** The single shift. On these data the odds ratio grows somewhat
with the cut, which
[the chapter on this question](/lectures/psychological-statistics/ordinal/#does-one-number-serve-all-three-fences)
examines. In `brms`, `cs()` gives a predictor its own shift for each fence in
some other ordinal families, such as `acat`. The survey's sampling weights and
clusters are ignored.

**For a report.** "Tiredness was modelled with a cumulative logit model (normal
priors: standard deviation 2 on the cut points, 1 on coefficients). At the same
age and sex the odds of a higher answer with a heart condition were
2.01 times as high (95% credible interval
1.80 to 2.24)."

{{% lectures/code %}}

``` r
plain <- MASS::polr(ordered(tired) ~ heart + decades + male,
                    data = nhanes)
round(c(without_prior = exp(coef(plain)[["heart"]]),
        with_prior = median(exp(d[, "b_heart"]))), 2)
```

    without_prior    with_prior 
             2.01          2.01 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
nhanes <- read.csv("../../data/nhanes.csv")
nhanes$tired <- nhanes$phq4 + 1          # 1 to 4, in order
nhanes$decades <- (nhanes$age - 65) / 10 # 0 means 65 years
nhanes$male <- as.numeric(nhanes$sex == "male")
# count alike people together: the same fit, much faster
alike <- aggregate(people ~ tired + heart + decades + male,
                   data = transform(nhanes, people = 1), sum)
c(people = sum(alike$people), heart = sum(nhanes$heart),
  rows = nrow(alike))
```

    people  heart   rows 
      5054   2527    733 

``` r
steps <- brm(
  tired | weights(people) ~ heart + decades + male,
  data = alike, family = cumulative("logit"),
  prior = c(prior(normal(0, 2), class = Intercept), # fences
            prior(normal(0, 1), class = b)),
  chains = 4, iter = 2000, cores = 1, seed = 3,
  refresh = 0, silent = 2
)
round(check(steps), 3)
```

    divergences        rhat         ess 
          0.000       1.001    1923.613 

``` r
round(fixef(steps), 2)
```

                 Estimate Est.Error  Q2.5 Q97.5
    Intercept[1]    -0.01      0.05 -0.11  0.09
    Intercept[2]     1.36      0.06  1.24  1.47
    Intercept[3]     2.00      0.06  1.88  2.13
    heart            0.70      0.06  0.59  0.81
    decades         -0.09      0.02 -0.13 -0.04
    male            -0.58      0.06 -0.69 -0.46

``` r
d <- as.matrix(steps)
fences <- d[, paste0("b_Intercept[", 1:3, "]")]
# shares of the four answers, for a woman of 65, in each draw
shares <- function(heart) {
  below <- plogis(fences - heart * d[, "b_heart"])
  t(apply(cbind(0, below, 1), 1, diff))
}
without <- shares(0)
with_heart <- shares(1)
round(100 * rbind(colMeans(without), colMeans(with_heart)), 1)
```

         b_Intercept[1] b_Intercept[2] b_Intercept[3]     
    [1,]           49.7           29.8            8.6 11.9
    [2,]           32.9           32.9           12.8 21.3

{{% lectures/then %}}
Ordered answers: the model, the checks and a report
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the page may say

Our prior mattered for the four women, about whom
the data say very little, and hardly at all for the measles classes, where the
second knob did the work.

"So what do I write instead?" asks the doctor.

{{% lectures/takeaway %}}

"Never" cannot stand. For the next woman with typical angina we say about
9 in 100, perhaps as much as
39, and the low end rests more on our prior than on our
patients.

{{% /lectures/takeaway %}}

The doctor copies all of it onto the page, the part about the prior too, where
"need not fear heart disease" had been.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989). *Heart
    Disease* &#91;dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. CC BY 4.0.

[^2]: Albert, A., & Anderson, J. A. (1984). On the existence of maximum
    likelihood estimates in logistic regression models. *Biometrika*, 71(1),
    1-10. <https://doi.org/10.1093/biomet/71.1.1>

[^3]: Gelman, A., Jakulin, A., Pittau, M. G., & Su, Y.-S. (2008). A weakly
    informative default prior distribution for logistic and other regression
    models. *The Annals of Applied Statistics*, 2(4), 1360-1383.
    <https://doi.org/10.1214/08-AOAS191>. We use a normal curve with the scale of
    2.5 that they suggest for theirs.

[^4]: Ghosh, J., Li, Y., & Mitra, R. (2018). On the use of Cauchy prior
    distributions for Bayesian logistic regression. *Bayesian Analysis*, 13(2),
    359-383. <https://doi.org/10.1214/17-BA1051>

[^5]: Firth, D. (1993). Bias reduction of maximum likelihood estimates.
    *Biometrika*, 80(1), 27-38. <https://doi.org/10.1093/biomet/80.1.27>

[^6]: The record of Albert Pfeilsticker (1863), with sources worked out by
    Heike Oesterle (1992), as distributed in the R package outbreaks.

[^7]: National Center for Health Statistics. *National Health and Nutrition
    Examination Survey*, 2005 to 2018 and 2021 to 2023.
    <https://wwwn.cdc.gov/nchs/nhanes/>. US government data. We use an extract of
    5,054 adults: all who had been told of coronary heart disease or a heart
    attack, and as many others of the same sex and age.

[^8]: Bürkner, P.-C., & Vuorre, M. (2019). Ordinal regression models in
    psychology: A tutorial. *Advances in Methods and Practices in Psychological
    Science*, 2(1), 77-101. <https://doi.org/10.1177/2515245918823199>
