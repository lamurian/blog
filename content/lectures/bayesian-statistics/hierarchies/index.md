---
title: Borrowing, Done Properly
description: >-
  A health centre with four patients shows a miracle. How far we believe it
  depends on how much it borrows from the other centres, and the data of all the
  centres help to decide how much that is.
date: 2022-10-29T00:00:00.000Z
weight: 70
tags:
  - probability-theory
  - uncertainty
  - mixed-models
  - r
math: true
aliases:
  - /lectures/bayes/hierarchies/
  - /lectures/bayes/hierarchies/slide/
params:
  kind: lecture
---


"One line for everybody," says the doctor. "But my patients come from health
centres, and no two centres are alike." A sheet of paper follows. "Centre 8.
Four patients. A year later their upper blood pressure was down by
40 points on average, and all four were under control.
Whatever they do there, copy it."

The points are millimetres of mercury (mm Hg), and the centre is one of
32 in a **real** trial in Ghana of adults whose
high blood pressure was not under control.[^1] Chance decided the care of
each centre as a whole. At 16 centres patients got
health insurance only, and at the other 16 also care
led by nurses. Centre 8 had no nurse-led care.

They are the first four on its list with a reading a year later. We treat them
as all it has reported so far, and set its other patients aside to judge us. No
other centre's first four did as well, which is why they reached this desk.

"Four patients," says the director. "That is nothing."

"It is four patients," says **the statistician**. How far should we believe
them, how much should centre 8 borrow from the other centres, and who decides
how much?

{{% lectures/code %}}

``` r
ghana <- read.csv("../../data/ghana.csv") # a real trial
ghana$fall <- ghana$sbp_0 - ghana$sbp_12  # mm Hg, over a year
done <- ghana[!is.na(ghana$fall), ]
done$nth <- ave(done$person, done$centre, FUN = seq_along)
four <- done[done$centre == 8 & done$nth <= 4, ]
four[, c("arm", "sbp_0", "sbp_12", "dbp_12", "fall")]
```

              arm sbp_0 sbp_12 dbp_12 fall
    171 insurance 153.7  133.3   87.3 20.4
    173 insurance 175.7  111.0   67.3 64.7
    174 insurance 165.0   99.7   66.3 65.3
    175 insurance 139.0  129.0   80.0 10.0

{{% /lectures/code %}}

## All alike, or all apart

A new restaurant has four reviews, all five stars. You neither expect perfection
nor ignore them.

There are two lazy answers. The first takes centre 8 at its word:
40.1 mm Hg. Every centre speaks only for itself, which is called **no
pooling** (to pool is to put together). The second says that centres with the
same kind of care are really alike, so centre 8 gets the average of all
patients at insurance-only centres, 16.5 mm Hg. This is **full
pooling**.

The first believes every lucky streak, the second no good centre. The answer
lies between.

{{% lectures/code %}}

``` r
alone <- mean(four$fall)
# the day on which centre 8 had reported four patients
day <- done[done$centre != 8 | done$nth <= 4, ]
alike <- mean(day$fall[day$arm == "insurance"])
c(alone = alone, all_alike = alike)
```

        alone all_alike 
     40.10000  16.45134 

{{% /lectures/code %}}

## Borrow as much as the noise asks for

Patients of one centre differ a great deal, so an average of four is shaky.
Centres differ too, in their **true level**: the average fall that a centre
would show with endless patients. If true levels hardly differ, a striking
average is mostly luck, and the centre should borrow a lot from the others. If
they differ widely, its own record deserves belief.

{{% lectures/walkthrough id="1" %}}
What should we believe about centre 8 after four patients?
<!--slot-->

1.  The four falls, in mm Hg, and their average.

    20.4, 64.7, 65.3, 10.0

    average 40.1

2.  A patient is typically 18.5 mm Hg away from the centre's level. An average of
    four is typically off by half of that.

    18.5 / √4 = 9.25

3.  The next section's model says that the usual level of such a centre is
    16.7, and that true levels are typically 3.6 from it. Compare
    the squares of the two spreads.

    centres: 13.0

    luck: 85.6

4.  The weight of the four patients is the centres' part of the total.

    13.0 / (13.0 + 85.6) = 0.13

5.  Move from the usual towards the centre's average by that share.

    16.7 + 0.13 × (40.1 − 16.7) = 19.8

{{% lectures/result %}}

We believe in a fall of 19.8 mm Hg. The miracle said
40.1.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$w = \frac{\tau^2}{\tau^2 + \sigma^2 / n}$$

$$\text{estimate} = w \, \bar{y} + (1 - w) \, \mu$$

\(\bar{y}\) is the centre's own average of \(n\) patients, \(\mu\) the usual,
\(\tau\) the spread between centres and \(\sigma\) the spread of patients.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
u <- round(usual, 1)    # usual at insurance-only centres
b <- round(between, 1)  # spread of the true levels
w <- round(within, 1)   # spread of patients in a centre
noise <- w / sqrt(4)    # how far an average of four is off
own <- b^2 / (b^2 + noise^2) # weight of the centre's own four
believed <- u + own * (round(alone, 1) - u)
c(noise = noise, weight = own, believed = believed)
```

         noise     weight   believed 
     9.2500000  0.1315436 19.7781192 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So much for the miracle.

{{% lectures/keynumber %}}
87
<!--slot-->

parts in 100 of the gap between centre 8 and the usual are put down to luck.

{{% /lectures/keynumber %}}

Centre 8 had 20 more patients with a reading, whom the sum never
saw. Their pressure fell by 18.1 mm Hg on average. One centre
proves little, so we test the rule further down.

{{% lectures/code %}}

``` r
suppressPackageStartupMessages(library(brms))
fit <- brm(
  fall ~ 0 + arm + (1 | centre), data = day,
  prior = c(
    prior(normal(15, 10), class = b),     # usual of each kind
    prior(normal(0, 5), class = sd),      # spread between centres
    prior(normal(0, 20), class = sigma)), # spread of patients
  chains = 4, iter = 2000, cores = 1, seed = 70,
  refresh = 0, silent = 2)
usual <- fixef(fit)["arminsurance", "Estimate"]
between <- VarCorr(fit)$centre$sd[1, "Estimate"]
within <- VarCorr(fit)$residual__$sd[1, "Estimate"]
round(c(usual = usual, between = between, within = within), 1)
```

      usual between  within 
       16.7     3.6    18.5 

{{% lectures/then %}}
What should we believe about centre 8 after four patients?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Thirty-two centres lend to each other

The usual and the two spreads come from one model for all centres. Each
centre has a true level of its own, the levels of one kind
of care scatter around the usual for that kind, and patients scatter around the
level of their centre.

This is **partial pooling**, in a **hierarchical** model: patients inside
centres. [Patients Belong to Therapists](/lectures/psychological-statistics/mixed/) calls
its relative a mixed model. [What We Believed
Before](/lectures/statistics/bayes/) let these centres borrow once. This time
the spread between them is uncertain too, and the model carries that doubt.

<figure id="fig-shrink">
<img src="figures/fig-shrink-1.svg" alt="Two panels of 16 health centres each, insurance only and insurance with nurses. In each, rings for the centres' own averages spread from about 7 to 28 mm Hg, and the dots they move to stay much closer to the upright line. Centre 8 moves from 40 to 20." loading="lazy">
<figcaption>Figure 1: The real trial. Each centre’s own average (ring) is drawn towards the usual for its kind of care (upright line). The dot is what we believe. Centre 8, with four patients, travels furthest.</figcaption>
</figure>

In <a href="#fig-shrink" class="quarto-xref">Figure 1</a> the dots scatter much less than the rings, and the centre with
four patients moves most. The full model puts it at 19.9, a
shade above our sum by hand, because it also doubts the two spreads. Three
examples:

{{% lectures/table %}}
<div class="table-scroll">

| Centre (patients) | All apart | All alike | In between |
|:------------------|----------:|----------:|-----------:|
| 8 (4)             |      40.1 |      16.5 |       19.9 |
| 29 (26)           |      27.7 |      19.6 |       23.4 |
| 3 (19)            |       6.8 |      16.5 |       12.7 |

</div>
<!--slot-->
Fall in upper pressure in mm Hg, three ways.
{{% /lectures/table %}}

Given every patient with a reading, the model puts centre 8 at
18.8 mm Hg. Across
centres with nurses the upper pressure fell 2.9 mm Hg further, with a 95% credible
interval from −0.8 to
6.6: given model and priors, it lies there with 95%
probability. [Better for
Whom?](/lectures/causal-inference/heterogeneity/) found 2.9 (−1.0 to 6.8) from the same
centres.

No centre had both kinds of care. So the data cannot say what nurses did for
any one centre. Each centre can have a level of its own, but
not an effect of its own. What if every group had tried both?

{{% lectures/code %}}

``` r
centres <- data.frame(
  centre = 1:32,
  arm = as.vector(tapply(day$arm, day$centre, `[`, 1)),
  n = as.vector(table(day$centre)),
  own = as.vector(tapply(day$fall, day$centre, mean)))
draws <- posterior_epred(fit, newdata = centres)
centres$est <- colMeans(draws)
centres[c(8, 29, 3), ]
```

       centre       arm  n      own      est
    8       8 insurance  4 40.10000 19.88276
    29     29    nurses 26 27.70385 23.35205
    3       3 insurance 19  6.80000 12.66981

``` r
library(ggplot2)
label <- c(insurance = "Insurance only",
           nurses = "Insurance and nurses")
centres$kind <- factor(label[centres$arm], levels = label)
centres$row <- ave(centres$own, centres$arm,
                   FUN = function(x) rank(x, ties.method = "first"))
middle <- data.frame(kind = factor(label, levels = label),
                     usual = fixef(fit)[, "Estimate"])
eight <- centres[8, ]
ggplot(centres, aes(y = row)) +
  geom_vline(data = middle, aes(xintercept = usual),
             colour = "#484d54") +
  geom_segment(aes(x = own, xend = est, yend = row),
               colour = teal) +
  geom_point(aes(x = own), shape = 1, size = 2.2, colour = teal,
             stroke = 0.9) +
  geom_point(aes(x = est), size = 2.2, colour = teal) +
  geom_segment(data = eight, aes(x = own, xend = est, yend = row),
               colour = brown, linewidth = 1) +
  geom_point(data = eight, aes(x = own), shape = 1, size = 3,
             colour = brown, stroke = 1.2) +
  geom_point(data = eight, aes(x = est), size = 3,
             colour = brown) +
  geom_text(data = eight, aes(x = own, label = "centre 8"),
            hjust = 1, vjust = 1.8, colour = brown) +
  facet_wrap(~kind, ncol = 1) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Average fall in upper pressure (mm Hg)",
       y = "Centres")
```

``` r
full <- update(fit, newdata = done, recompile = FALSE, chains = 4,
               iter = 2000, cores = 1, seed = 71, refresh = 0,
               silent = 2)
dr <- as_draws_df(full)
gain <- dr$b_armnurses - dr$b_arminsurance
c(mean = mean(gain), quantile(gain, c(0.025, 0.975)))
```

          mean       2.5%      97.5% 
     2.8872406 -0.7790592  6.6166156 

{{% /lectures/code %}}

## With both at hand, the effect can vary

Another trial, this one **simulated**, can show it. In its story
16 therapists each
counselled some patients of our clinic and only phoned others, by lot. Patients
scored their depressive symptoms weekly for twelve weeks from 0 to 27, higher
being worse (the PHQ-9, a screening score and no diagnosis). Nobody was treated,
so it says nothing about counselling.

We draw a straight line through each patient's weekly scores. Its **slope** is
the change in points a week. A therapist's effect is the slope of the counselled
patients minus that of the phoned ones, and every therapist has one.

Taken one at a time, the effects run from −0.49 to
0.01 points a week, where below zero favours counselling. After
partial pooling they run from −0.31 to
−0.16.

<figure id="fig-therapists">
<img src="figures/fig-therapists-1.svg" alt="Sixteen rows, one for each therapist. The rings spread from about minus 0.49 to 0.01 points a week. The dots they move to lie between minus 0.31 and minus 0.16, around a line at minus 0.23." loading="lazy">
<figcaption>Figure 2: Simulated trial. Each therapist’s effect of counselling, taken alone (ring) and after borrowing from the others (dot). Further left is better for counselling.</figcaption>
</figure>

The model puts the spread of the true effects at about 0.08
points a week (95% credible interval 0.01 to
0.17), and the script that invented the trial used
0.09. With 18 patients or so each, a
ranking would mostly rank luck.

{{% lectures/deeper %}}
The two models, their checks, and a report
<!--slot-->

For patient \(i\) at centre <span class="lc-nowrap">\(j\),</span> with kind of care <span class="lc-nowrap">\(k\):</span>

$$y_{ij} \sim N(\theta_j, \sigma^2)$$

$$\theta_j \sim N(\mu_{k}, \tau^2)$$

The priors are <span class="lc-nowrap">\(\mu_k \sim N(15, 10^2)\),</span> and normal curves cut off at zero for
\(\tau\) (scale 5) and \(\sigma\) (scale 20). For \(\tau\) that says it is
unlikely to pass 10 mm Hg. `(1 | centre)` in the formula is the second line.

In the therapy model each patient's slope \(s_i\) has a known standard error
\(e_i\) from that patient's own line, so that somebody who left after three
weeks counts for less. `se(se, sigma = TRUE)` adds the spread of patients
around their therapist. `(arm | therapist)` gives each therapist a level and an
effect of their own, which may be linked. 10 patients
with fewer than three scores have no line and are left out. A mixed model of all
weekly scores at once, as in
[Patients Belong to Therapists](/lectures/psychological-statistics/mixed/), wastes less.

R-hat is at most 1.005, the smallest effective
sample size is 729 and there are
0 divergences, as
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/#did-the-engine-run)
asks.

The package `lme4` fits the same model without priors.

On all centres it puts the spread at 3.5 mm Hg, against
3.3 here, and then weighs as if that number were certain. The
posterior of `brms`[^2] runs from 0.8 to
5.5. We then picked four centres whose averages
happen to lie close. There `lme4` reports a spread of exactly zero, and so would
give all four the same level.

116 of 757 patients have no fall to
analyse. Leaving them out assumes that they are like the others of their centre
in what they would have shown. [What the Blanks
Know](/lectures/statistics/missing/) asks what if not.

**For a report.** "Falls in systolic pressure were modelled with a normal
hierarchical model, with a random level for each health centre around the mean
of its trial arm (half-normal prior, scale 5 mm Hg, on the standard deviation
between centres), using the 641 patients with both readings. The fall was 2.9 mm Hg larger in the nurse-led
arm (95% credible interval −0.8 to
6.6); the standard deviation between centres was
3.3 mm Hg (posterior median)."

{{% lectures/code %}}

``` r
check <- function(fit) {
  s <- posterior::summarise_draws(fit)
  nuts <- nuts_params(fit)
  c(divergences = sum(nuts$Value[nuts$Parameter ==
                                   "divergent__"]),
    rhat = max(s$rhat, na.rm = TRUE),
    ess = min(s$ess_bulk, s$ess_tail, na.rm = TRUE))
}
checked <- rbind(four_at_8 = check(fit), all = check(full),
                 therapists = check(effects))
round(checked, 3)
```

               divergences  rhat      ess
    four_at_8            0 1.005  952.069
    all                  0 1.005  728.793
    therapists           0 1.003 1710.143

``` r
classic <- lme4::lmer(fall ~ 0 + arm + (1 | centre), data = done)
round(as.data.frame(lme4::VarCorr(classic))$sdcor, 2)
```

    [1]  3.54 18.35

``` r
close <- subset(day, centre %in% c(1, 2, 9, 10))
few <- lme4::lmer(fall ~ 1 + (1 | centre), data = close)
as.data.frame(lme4::VarCorr(few))$sdcor[1]
```

    [1] 0

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
scored <- subset(therapy, !is.na(phq))
own_line <- function(d) {
  if (nrow(d) < 3) return(NULL)
  line <- summary(lm(phq ~ week, d))$coefficients
  data.frame(d[1, c("patient", "therapist", "arm")],
             slope = line[2, 1], se = line[2, 2])
}
patients <- do.call(rbind, lapply(
  split(scored, scored$patient), own_line))
nrow(patients)
```

    [1] 292

``` r
effects <- brm(
  slope | se(se, sigma = TRUE) ~ arm + (arm | therapist),
  data = patients,
  prior = c(prior(normal(0, 0.5), class = Intercept),
            prior(normal(0, 0.5), class = b),
            prior(normal(0, 0.2), class = sd),
            prior(normal(0, 0.5), class = sigma)),
  chains = 4, iter = 4000, cores = 1, seed = 72, refresh = 0,
  silent = 2, control = list(adapt_delta = 0.95))
# each therapist alone: counselled minus phoned, points a week
s <- median(as_draws_df(effects)$sigma)
patients$weight <- 1 / (patients$se^2 + s^2)
apart <- sapply(1:16, function(j) {
  d <- patients[patients$therapist == j, ]
  m <- tapply(d$weight * d$slope, d$arm, sum) /
    tapply(d$weight, d$arm, sum)
  m[["counselling"]] - m[["calls"]]
})
together <- coef(effects)$therapist[, "Estimate",
                                    "armcounselling"]
round(rbind(apart = range(apart), together = range(together)), 2)
```

              [,1]  [,2]
    apart    -0.49  0.01
    together -0.31 -0.16

``` r
ladder <- data.frame(apart, together = as.vector(together),
                     row = rank(apart, ties.method = "first"))
ggplot(ladder, aes(y = row)) +
  geom_vline(xintercept = fixef(effects)["armcounselling", 1],
             colour = "#484d54") +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_segment(aes(x = apart, xend = together, yend = row),
               colour = teal) +
  geom_point(aes(x = apart), shape = 1, size = 2.2,
             colour = teal, stroke = 0.9) +
  geom_point(aes(x = together), size = 2.2, colour = teal) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Counselled minus phoned (points a week)",
       y = "Therapists")
```

{{% lectures/then %}}
The two models, their checks, and a report
{{% /lectures/then %}}
{{% /lectures/code %}}

## Does borrowing come closer to the truth?

A real centre hides its true level, so we invent districts. Each **simulated** district has 32 centres with 4, 8, 20 or 40
patients, eight of each. We set the true levels, around 18 mm Hg with a spread
of 4, and patients scatter as in Ghana. We do this 1,000 times.

A typical miss is 6.0 mm Hg for each centre alone,
4.0 with all alike and 3.2 with
partial pooling.

Now do what the doctor did and pick, in each district, the best-looking centre
of four patients. On average it shows a fall of 32 mm Hg.
Its true level is 20, and partial pooling had said
20.

<figure id="fig-error">
<img src="figures/fig-error-1.svg" alt="Two panels of typical error against how far a centre's true level is from the middle. For centres of 4 patients the error of a centre alone is flat near 9 mm Hg, and borrowing rises from 2 to about 7.5. For centres of 40 patients alone is flat near 3, and borrowing rises from 2 to about 3.5, crossing it at about 5 mm Hg." loading="lazy">
<figcaption>Figure 3: Simulated districts. Borrowing (solid) gains most for ordinary centres. The further a centre truly is from the middle the less it gains, and large centres far out do better alone (dashed).</figcaption>
</figure>

It is not closer for every centre. Borrowing pulls towards the middle, which helps an ordinary centre
and hurts an extraordinary one. Of all simulated centres it comes closer for
67 in 100. Of the few more than two spreads from the middle,
5 in 100, it comes closer for only 31 in
100. The catch is that four patients cannot tell you which centres those are.

{{% lectures/takeaway %}}

Partial pooling misses less on the whole, and is slow to credit the rare centre
that really is extraordinary. The cure is more patients.

{{% /lectures/takeaway %}}

The arithmetic behind that is short.

{{% lectures/deeper %}}
Which centres gain, exactly
<!--slot-->

Suppose the spread \(\tau\) were known, so that the weight \(w\) is fixed. Write
\(e^2 = \sigma^2 / n\) for the noise of a centre's average and \(d\) for the
distance of its true level from the usual. The average squared miss of the
centre alone is <span class="lc-nowrap">\(e^2\).</span> With borrowing it is

$$w^2 e^2 + (1 - w)^2 d^2$$

The first part is what is left of the noise, the second the error of pulling a
centre that really is different. Borrowing wins when

$$d^2 < 2\tau^2 + e^2$$

For a centre of four with \(\tau = 4\) and \(\sigma = 18\) that is up to
10.6 mm Hg, and for a centre of forty up to
6.3. Averaged over centres whose \(d\) comes from
the same spread, borrowing always wins. This gain from shrinking many averages
together is the idea behind Stein's estimator.[^3]

The simulation computes the weighted average for a whole range of spreads and
weights each by how well it explains the district, as a grid in
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/) does. It takes the
spread of patients as known, which saves Stan 1,000 runs.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# the weighted average, for every possible spread tau,
# and each spread weighted by how well it explains the centres
grid_fit <- function(own, se, prior, tau,
                     kind = rep(1, length(own))) {
  k <- as.integer(factor(kind))
  at <- sapply(tau, function(t) {
    v <- t^2 + se^2 # variance of a centre's average
    mu <- (rowsum(own / v, k) / rowsum(1 / v, k))[k]
    fits <- -0.5 * (sum(log(v)) + sum((own - mu)^2 / v) +
                      sum(log(rowsum(1 / v, k))))
    w <- t^2 / v
    c(fits, w * own + (1 - w) * mu)
  })
  p <- prior(tau) * exp(at[1, ] - max(at[1, ]))
  p <- p / sum(p)
  list(est = as.vector(at[-1, ] %*% p), tau = tau, p = p)
}
```

``` r
size <- rep(c(4, 8, 20, 40), each = 8)
district <- function() {
  truth <- rnorm(32, 18, 4)
  alone <- rnorm(32, truth, 18 / sqrt(size))
  partial <- grid_fit(alone, 18 / sqrt(size),
                      prior = function(t) dnorm(t, 0, 5),
                      tau = seq(0.1, 30, 0.2))$est
  data.frame(size, truth, alone,
             alike = weighted.mean(alone, size), partial)
}
set.seed(8)
sims <- do.call(rbind, replicate(1000, district(),
                                 simplify = FALSE))
miss <- function(guess) sqrt(mean((guess - sims$truth)^2))
round(sapply(sims[c("alone", "alike", "partial")], miss), 1)
```

      alone   alike partial 
        6.0     4.0     3.2 

``` r
fours <- split(sims[sims$size == 4, ], rep(1:1000, each = 8))
best <- do.call(rbind, lapply(fours, function(d) {
  d[which.max(d$alone), ]
}))
round(colMeans(best[c("alone", "truth", "partial")]), 1)
```

      alone   truth partial 
       32.1    20.3    20.4 

``` r
sims$away <- abs(sims$truth - 18)
sims$band <- cut(sims$away, seq(0, 10, 2), labels = c(1, 3, 5, 7, 9))
ways <- c(alone = "Each alone", partial = "Borrowing")
curve <- do.call(rbind, lapply(names(ways), function(way) {
  d <- sims[sims$size %in% c(4, 40) & !is.na(sims$band), ]
  d$sq <- (d[[way]] - d$truth)^2
  out <- aggregate(sq ~ band + size, d, mean)
  data.frame(away = as.numeric(as.character(out$band)),
             panel = paste("Centres of", out$size, "patients"),
             error = sqrt(out$sq), way = ways[[way]])
}))
curve$panel <- factor(curve$panel, levels = unique(curve$panel))
ggplot(curve, aes(away, error, colour = way, linetype = way)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~panel, ncol = 1) +
  scale_colour_manual(values = c("Each alone" = brown,
                                 "Borrowing" = teal)) +
  scale_linetype_manual(values = c("Each alone" = "dashed",
                                   "Borrowing" = "solid")) +
  scale_x_continuous(breaks = seq(1, 9, 2)) +
  scale_y_continuous(breaks = c(0, 3, 6, 9)) +
  expand_limits(y = 0) +
  labs(x = "True level: mm Hg from the middle",
       y = "Typical miss (mm Hg)", colour = NULL,
       linetype = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## A new centre is a stranger

Next month a new centre opens. Without patients of its own, all we know about
it is the usual and the spread between centres.

{{% lectures/table %}}
<div class="table-scroll">

| Centre                 | True level in mm Hg (95% interval) |
|:-----------------------|:-----------------------------------|
| New, insurance only    | 16.6 (8.9 to 24.0)                 |
| New, with nurses       | 19.5 (12.1 to 27.4)                |
| Centre 29, with nurses | 23.2 (18.1 to 29.1)                |

</div>
<!--slot-->
Two centres without patients, and one with 26.
{{% /lectures/table %}}

The new centres have wider intervals. More patients elsewhere would not narrow
them much, since we do not know which centre this one will turn out to be. Nurses raise the forecast, yet a new centre with nurses beats a new one
without, in true level, in only about 73
cases of 100. For one
patient there the 95% range runs from a rise of
20 to a fall of
57 mm Hg.

{{% lectures/code %}}

``` r
new <- data.frame(centre = c(33, 34), arm = c("insurance", "nurses"))
set.seed(73)
level <- posterior_epred(full, newdata = new,
                         allow_new_levels = TRUE,
                         sample_new_levels = "gaussian")
patient <- posterior_predict(full, newdata = new,
                             allow_new_levels = TRUE,
                             sample_new_levels = "gaussian")
old <- posterior_epred(full, newdata = centres[c(29, 8), ])
range95 <- function(x) quantile(x, c(0.025, 0.975))
rbind(new = colMeans(level), old = colMeans(old))
```

            [,1]     [,2]
    new 16.56220 19.50918
    old 23.15948 18.79328

``` r
apply(level, 2, range95)
```

               [,1]    [,2]
    2.5%   8.924617 12.1409
    97.5% 23.965483 27.4047

``` r
apply(old, 2, range95)
```

              [,1]     [,2]
    2.5%  18.11532 13.86418
    97.5% 29.09687 24.46975

``` r
apply(patient, 2, range95)
```

               [,1]      [,2]
    2.5%  -19.86010 -17.86403
    97.5%  56.67611  56.07732

{{% /lectures/code %}}

## Who decides how much?

The spread between centres settles the argument. It is learnt from the centres,
starting from a **prior**, what we believe before the data, about how unlike
health centres can be.

{{% lectures/table %}}
<div class="table-scroll">

| Spread we expected | 3 other centres | 31 others |
|:-------------------|----------------:|----------:|
| under 4 mm Hg      |            17.6 |      18.7 |
| under 10 (ours)    |            23.5 |      19.9 |
| under 40           |            30.9 |      20.2 |
| anything to 60     |            32.9 |      20.3 |

</div>
<!--slot-->
Fall in mm Hg that we believe for centre 8 after four patients, under four priors on the spread.
{{% /lectures/table %}}

With 31 other centres the priors barely disagree. With three, they run from 17.6, nearly full pooling, to
32.9, most of the way to the miracle. Three centres tell us very little
about how much centres differ.

{{% lectures/takeaway %}}

With many centres the data decide how much to borrow. With few, you do, through
your prior.

{{% /lectures/takeaway %}}

So with few groups, write down the prior on the spread, say why, and show what
another one gives, as [Where Beliefs Come From](/lectures/bayesian-statistics/priors/)
advises. Gelman recommends a gentle prior on the spread itself and warns against
a once popular "know-nothing" choice.[^4]

{{% lectures/deeper %}}
The know-nothing prior that was not
<!--slot-->

The popular choice was an inverse-gamma distribution with tiny numbers, such as
0.001 and 0.001, on the variance <span class="lc-nowrap">\(\tau^2\).</span> Gelman shows that when the data
cannot rule out a spread near zero, the answer depends strongly on the tiny
number chosen. The same paper suggests a uniform or a half-t prior on \(\tau\) itself,
the half-t when groups are few. Ours, a half-normal, falls off faster than
those half-t curves, so it holds more firmly against large spreads.

With three other centres that prior puts 19 in 100 of the posterior on
a spread under 0.5 mm Hg, where centres are all but identical, and believes
25.3 for centre 8.

The table is computed on a grid of spreads from 0.05 to 60, with the spread of
patients fixed at 18.4 and a flat prior on the usual. For our own prior
and all centres it gives 19.9, and Stan gave
19.9.

May nurses make centres more alike, or less? The model so far gives both kinds
one spread. We can let each kind have its own.

The spread is about 4.5 mm Hg at insurance-only
centres (95% credible interval 1.5 to
7.9) and 2.0 with nurses
(0.2 to 5.0). Sixteen
centres of each kind cannot tell.

{{% lectures/code %}}

``` r
habit <- function(t) (t^2)^(-1.001) * exp(-0.001 / t^2) * 2 * t
d <- centres[c(8, 1:3), ]
grid_habit <- grid_fit(d$own, se8 / sqrt(d$n), habit,
                       tau = seq(0.05, 60, 0.1))
spread_below <- sum(grid_habit$p[grid_habit$tau < 0.5])
round(c(share_below_half = spread_below,
        centre_8 = grid_habit$est[1]), 2)
```

    share_below_half         centre_8 
                0.19            25.31 

``` r
by_kind <- sapply(c("insurance", "nurses"), function(a) {
  d <- done[done$arm == a, ]
  own <- tapply(d$fall, d$centre, mean)
  g <- grid_fit(own, se8 / sqrt(as.vector(table(d$centre))),
                priors[[2]], tau = seq(0.05, 30, 0.05))
  g$tau[findInterval(c(0.025, 0.5, 0.975), cumsum(g$p)) + 1]
})
by_kind
```

         insurance nurses
    [1,]      1.45   0.15
    [2,]      4.45   1.95
    [3,]      7.85   5.05

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
priors <- list(
  "under 4 mm Hg" = function(t) dnorm(t, 0, 2),
  "under 10 (ours)" = function(t) dnorm(t, 0, 5),
  "under 40" = function(t) dnorm(t, 0, 20),
  "anything to 60" = function(t) rep(1, length(t)))
se8 <- sqrt(sum((day$fall - ave(day$fall, day$centre))^2) /
              (nrow(day) - 32))
for_eight <- function(others, prior) {
  d <- centres[c(8, others), ]
  grid_fit(d$own, se8 / sqrt(d$n), prior,
           tau = seq(0.05, 60, 0.1), kind = d$arm)$est[1]
}
says <- data.frame(
  three = sapply(priors, for_eight, others = 1:3),
  all = sapply(priors, for_eight, others = (1:32)[-8]))
round(says, 1)
```

                    three  all
    under 4 mm Hg    17.6 18.7
    under 10 (ours)  23.5 19.9
    under 40         30.9 20.2
    anything to 60   32.9 20.3

{{% lectures/then %}}
The know-nothing prior that was not
{{% /lectures/then %}}
{{% /lectures/code %}}

## With few centres the engine can get stuck

Few groups with little data trouble the engine too. Take eight insurance-only
centres and only the first four patients of each, and write the model in Stan in
the obvious way, one unknown level for every centre.

Stan complains: 47 of its 4,000 rides ended
in a **divergence**, a ride on which the skateboard of
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/#did-the-engine-run)
lost its track. The draws cannot be trusted, and <a href="#fig-funnel" class="quarto-xref">Figure 4</a> shows why.

<figure id="fig-funnel">
<img src="figures/fig-funnel-1.svg" alt="Two scatter plots shaped like funnels, wide at large spreads and narrowing around 14 mm Hg at small spreads. In the top one the dots stop near a spread of 1 mm Hg and brown divergent dots lie along the lower part. In the bottom one the dots reach far below 1 and none are brown." loading="lazy">
<figcaption>Figure 4: Draws for the level of centre 8 and the spread between centres. Written the obvious way (top), the engine diverges (brown) and leaves the narrow neck at the bottom unexplored. Written the other way (below), it goes all the way down.</figcaption>
</figure>

A large spread lets a centre's level roam: the wide mouth of this **funnel**. A
small one crowds every level close to the usual: the narrow neck. A step that suits the mouth overshoots in the neck.

The cure is to describe each centre by how many spreads it lies from the usual,
as we call a child tall for their age instead of giving centimetres. Model,
priors and data stay the same, and there are now
0 divergences. This version finds that
7 in 100 of our belief lies on spreads under 1 mm Hg,
where the first one went in only 3 of its 4,000
draws. It is called the **non-centred** form. `brms` writes its models like that
by itself, which is why our earlier fits ran quietly.

{{% lectures/deeper %}}
Two ways to write one model, and why not just smaller steps
<!--slot-->

The centred form draws each level directly, the non-centred one draws a
standard distance \(z_j\) and builds the level from it:

$$\theta_j \sim N(\mu, \tau^2)$$

$$\theta_j = \mu + \tau z_j, \quad z_j \sim N(0, 1)$$

Our program holds both, with a switch. Both describe the same belief. Only
the directions in which the engine moves differ. The second suits groups with
little data. With much data in every group the first can be the better one,
though by then there is often little need to borrow.[^5]

A first thing people try is to take smaller steps, with `adapt_delta`. Stan's
guide calls that a last resort and would rather see the model rewritten.[^6]

With smaller steps the divergences fall from
47 to
7, and the draws reach further down. The
effective sample size of the spread is still only
370, against
1,645 for the non-centred form. Another
seed gives other counts. In most runs the first version hardly goes below 1 mm
Hg, and in some a chain sticks down there for a while instead.

{{% lectures/code %}}

``` r
careful <- rstan::sampling(
  compiled, data = c(little, centred = 1), chains = 4,
  iter = 2000, cores = 1, seed = 1, refresh = 0,
  control = list(adapt_delta = 0.99))
steps <- function(fit) {
  c(divergences = rstan::get_num_divergent(fit),
    ess_spread = rstan::summary(fit, pars = "tau")$summary[, "n_eff"],
    under_1 = mean(as.matrix(fit)[, "tau"] < 1))
}
tried <- rbind(obvious = steps(obvious), careful = steps(careful),
               non_centred = steps(other))
round(tried, 3)
```

                divergences ess_spread under_1
    obvious              47    611.165   0.001
    careful               7    370.151   0.038
    non_centred           0   1645.335   0.066

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
program <- "
data {
  int<lower=1> J;          // number of centres
  vector[J] y;             // their own averages
  vector<lower=0>[J] se;   // how far each may be off
  int<lower=0, upper=1> centred;
}
parameters {
  real mu;                 // the usual level
  real<lower=0> tau;       // spread between centres
  vector[J] z;
}
transformed parameters {
  vector[J] theta;         // true levels of the centres
  if (centred == 1) theta = z;
  else theta = mu + tau * z;
}
model {
  mu ~ normal(15, 10);
  tau ~ normal(0, 5);
  if (centred == 1) z ~ normal(mu, tau);
  else z ~ normal(0, 1);
  y ~ normal(theta, se);
}
"
compiled <- rstan::stan_model(model_code = program)
first <- done[done$nth <= 4 & done$centre <= 8, ]
little <- list(J = 8, se = rep(se8 / sqrt(4), 8),
               y = as.vector(tapply(first$fall, first$centre, mean)))
```

``` r
obvious <- rstan::sampling(
  compiled, data = c(little, centred = 1), chains = 4,
  iter = 2000, cores = 1, seed = 1, refresh = 0)
```

    Warning: There were 47 divergent transitions after warmup. See
    https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
    to find out why this is a problem and how to eliminate them.

    Warning: Examine the pairs() plot to diagnose sampling problems

``` r
rstan::get_num_divergent(obvious)
```

    [1] 47

``` r
other <- rstan::sampling(
  compiled, data = c(little, centred = 0), chains = 4,
  iter = 2000, cores = 1, seed = 75, refresh = 0)
rstan::get_num_divergent(other)
```

    [1] 0

``` r
pairs_of <- function(fit, way) {
  m <- as.matrix(fit)
  sp <- rstan::get_sampler_params(fit, inc_warmup = FALSE)
  data.frame(level = m[, "theta[8]"], tau = m[, "tau"], way,
             diverged = unlist(lapply(sp, function(s) {
               s[, "divergent__"] == 1
             })))
}
both <- rbind(pairs_of(obvious, "The obvious way"),
              pairs_of(other, "The other way"))
both$way <- factor(both$way, levels = unique(both$way))
half <- both[seq(1, nrow(both), 2), ] # enough to see the shape
ggplot(both, aes(level, tau)) +
  geom_point(data = half, colour = teal, alpha = 0.3, size = 0.8) +
  geom_point(data = both[both$diverged, ], colour = brown,
             shape = 4, size = 2.4, stroke = 1) +
  facet_wrap(~way, ncol = 1) +
  scale_y_log10(limits = c(0.03, 40),
                breaks = c(0.1, 1, 10),
                labels = c("0.1", "1", "10")) +
  coord_cartesian(xlim = c(-10, 50)) +
  labs(x = "Level of centre 8 (mm Hg)",
       y = "Spread between centres (mm Hg)")
```

{{% lectures/then %}}
Two ways to write one model, and why not just smaller steps
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> After four patients, centre 8 is probably a little above the usual: about
> 20 mm Hg, nothing like 40. A centre borrows more
> when it has fewer patients and when centres are more alike. Thirty-two
> centres settle that well enough here. With four, you would have to take my
> word, or give me yours. So copy nothing yet. Count the next patients.

"Your models grow," says the doctor. "Would we notice if one were nonsense?"

The engine warns when it has lost its way, not when the model is wrong. That
takes another test, in [Can the Model Fake Our
Data?](/lectures/bayesian-statistics/checking/)

[^1]: Ogedegbe, G., and others (2018). Health insurance coverage with or
    without a nurse-led task shifting strategy for hypertension control: a
    pragmatic cluster randomized trial in Ghana. *PLOS Medicine*, 15(5),
    e1002561. <https://doi.org/10.1371/journal.pmed.1002561>. Data:
    <https://zenodo.org/records/4949370> (CC0). The authors' own model finds a
    difference of 3.6 mm Hg (95% confidence interval 0.5 to 6.1). The analyses
    here are ours.

[^2]: Bürkner, P.-C. (2017). brms: An R package for Bayesian multilevel
    models using Stan. *Journal of Statistical Software*, 80(1).
    <https://doi.org/10.18637/jss.v080.i01>

[^3]: Efron, B., & Morris, C. (1975). Data analysis using Stein's estimator
    and its generalizations. *Journal of the American Statistical Association*,
    70(350), 311-319. <https://doi.org/10.1080/01621459.1975.10479864>

[^4]: Gelman, A. (2006). Prior distributions for variance parameters in
    hierarchical models. *Bayesian Analysis*, 1(3), 515-534.
    <https://doi.org/10.1214/06-BA117A>

[^5]: Betancourt, M., & Girolami, M. (2015). Hamiltonian Monte Carlo
    for hierarchical models. In *Current Trends in Bayesian Methodology with
    Applications*. CRC Press. <https://doi.org/10.1201/b18502-5>

[^6]: Stan Development Team. *Runtime warnings and convergence problems*.
    <https://mc-stan.org/learn-stan/diagnostics-warnings.html>
