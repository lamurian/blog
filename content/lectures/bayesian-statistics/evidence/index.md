---
title: The Magnesium Affair
description: >-
  Many small trials said a cheap treatment halves deaths after a heart attack,
  and one huge trial said it does nothing. We put twenty-two real trials
  together and ask what a sceptic should have believed at the time.
date: 2022-11-26T00:00:00.000Z
weight: 110
tags:
  - probability-theory
  - uncertainty
  - meta-analysis
  - r
math: true
aliases:
  - /lectures/bayes/evidence/
  - /lectures/bayes/evidence/slide/
params:
  kind: lecture
---


[May We Stop Now?](/lectures/bayesian-statistics/trials/) ended with the director putting a
pile on the desk: 22 trials of one cheap drug after a heart
attack. One trial at a time, we can manage. What do we do with these?

The drug is **magnesium**, dripped into a vein. In 1991 an overview of seven
small trials, with 1,301 patients, reported 55% lower odds of death, and asked
for large trials to check.[^1] In 1993 the title of an article called magnesium "an
effective, safe, simple, and inexpensive intervention".[^2] In 1995 a trial
of 58,050 patients, known as ISIS-4,
counted 2,216 deaths with magnesium and 2,103
without.[^3]

"So which do I believe?" asks the doctor. **The statistician** asks two things
back. "What should we have believed in 1993, before the big one? And how do we
put trials together?"

These are real trials, gathered by a systematic review:[^4] patients and
deaths, with magnesium and without. The usual way of adding up trials is in
[One Study Is an Anecdote](/lectures/psychological-statistics/meta/).

{{% lectures/code %}}

``` r
library(metadat)
trials <- dat.li2007 # real trials, deaths after a heart attack
names(trials)[4:7] <- c("died_mg", "n_mg", "died_no", "n_no")
trials$name <- paste(trials$study, trials$year)
c(trials = nrow(trials), first = min(trials$year),
  last = max(trials$year))
```

    trials  first   last 
        22   1984   2004 

``` r
head(trials[, c("name", "died_mg", "n_mg", "died_no", "n_no")], 4)
```

                name died_mg n_mg died_no n_no
    1    Morton 1984       1   40       2   36
    2 Rasmussen 1986       4   56      14   74
    3     Smith 1986       2   92       7   93
    4   Abraham 1987       1   48       1   46

{{% /lectures/code %}}

## Each trial gives one number, and a doubt

Each trial becomes one number, as in
[May We Stop Now?](/lectures/bayesian-statistics/trials/#seven-against-seventeen): the
**logarithm of the odds ratio**, the odds of death with magnesium over the odds
without. Below 0 means fewer deaths with magnesium. Its **variance**, the doubt
squared, is large when deaths are few.

{{% lectures/walkthrough id="1" %}}
What does one trial say, and how much does it weigh?
<!--slot-->

Take the trial by Woods and colleagues from 1992.

1.  With magnesium 90 of 1,150 died, without it
    118 of 1,150. Divide one odds by the other.

    (90 / 1,060) / (118 / 1,032) = 0.74

2.  Take the logarithm.

    ln 0.74 = −0.30

3.  Add one over each of the four counts.

    1/90 + 1/1,060 + 1/118 + 1/1,032 = 0.0215

4.  The **weight** of a trial is one over its variance.

    1 / 0.0215 = 46.5

{{% lectures/result %}}

The odds ratio is 0.74, plausibly 0.56 to 0.99 (a 95%
confidence interval), and the trial weighs 46.5.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(a\) and \(b\) dead and alive with magnesium, \(c\) and \(d\) without, and
ln the natural logarithm:

$$y = \ln \frac{a/b}{c/d}$$

$$se^2 = \frac{1}{a} + \frac{1}{b} + \frac{1}{c} + \frac{1}{d}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# log odds ratio and its standard error, for every trial
half <- with(trials, ifelse(died_mg == 0 | died_no == 0, 0.5, 0))
alive_mg <- trials$n_mg - trials$died_mg + half
alive_no <- trials$n_no - trials$died_no + half
dead_mg <- trials$died_mg + half
dead_no <- trials$died_no + half
trials$y <- log((dead_mg / alive_mg) / (dead_no / alive_no))
trials$se <- sqrt(1 / dead_mg + 1 / alive_mg +
                  1 / dead_no + 1 / alive_no)
woods <- trials[trials$study == "Woods", ]
round(c(odds_ratio = exp(woods$y), log = woods$y, se = woods$se,
        weight = 1 / woods$se^2), 3)
```

    odds_ratio        log         se     weight 
         0.743     -0.298      0.147     46.516 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-forest" class="quarto-xref">Figure 1</a> shows all 22.

<figure id="fig-forest">
<img src="figures/fig-forest-1.svg" alt="A forest plot of 22 trials. Most dots lie left of the dashed line at 1, many near 0.3 to 0.6, with very long lines. Two very large trials, ISIS-4 in 1995 and MAGIC in 2000, sit on the line at 1 with lines too short to see." loading="lazy">
<figcaption>Figure 1: Real trials, oldest at the top, with 95% confidence intervals. Most small ones lie left of 1.</figcaption>
</figure>

The simplest way to add them up is the weighted average from the last chapter,
now with trials in the place of the prior and the data.

{{% lectures/walkthrough id="2" %}}
What do three trials say together?
<!--slot-->

1.  Three trials from before 1993 give these logarithms and weights.

    Rasmussen 1986: −1.110, weight 2.8

    Singh 1990: −0.675, weight 3.5

    Woods 1992: −0.298, weight 46.5

2.  Multiply each logarithm by its weight and add.

    2.8 × (−1.110) + 3.5 × (−0.675)

    \+ 46.5 × (−0.298) = −19.3

3.  Divide by the total weight and undo the logarithm.

    −19.3 / 52.8 = −0.37

    exp(−0.37) = 0.69

{{% lectures/result %}}

Together: odds ratio 0.69, plausibly 0.53 to 0.91. The
largest of the three holds 88% of the weight.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
few <- c("Rasmussen 1986", "Singh 1990", "Woods 1992")
three <- trials[trials$name %in% few, ]
w <- 1 / three$se^2
pooled <- sum(w * three$y) / sum(w)
data.frame(trial = three$name, log_or = round(three$y, 2),
           weight = round(w, 1))
```

               trial log_or weight
    1 Rasmussen 1986  -1.11    2.8
    2     Singh 1990  -0.68    3.5
    3     Woods 1992  -0.30   46.5

``` r
together <- c(or = 0, low = -1.96, high = 1.96) / sqrt(sum(w))
round(exp(pooled + together), 2)
```

      or  low high 
    0.69 0.53 0.91 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That sum pretends that all trials measured one and the same number. Did they?

{{% lectures/code %}}

``` r
library(ggplot2)
forest <- trials
forest$name <- factor(forest$name, levels = rev(forest$name))
forest$big <- ifelse(forest$n_mg > 2000, "huge", "other")
ggplot(forest, aes(exp(y), name, colour = big, shape = big)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_linerange(aes(xmin = exp(y - 1.96 * se),
                     xmax = exp(y + 1.96 * se))) +
  geom_point(size = 2.6) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 4)) +
  coord_cartesian(xlim = c(0.07, 5)) +
  scale_colour_manual(values = c(huge = "#8a4b00",
                                 other = "#0f7981")) +
  scale_shape_manual(values = c(huge = 15, other = 16)) +
  labs(x = "Odds ratio of death (below 1: fewer)", y = NULL) +
  theme(legend.position = "none")
```

{{% lectures/then %}}
What do three trials say together?
{{% /lectures/then %}}
{{% /lectures/code %}}

## One truth, or a truth for every trial?

The trials differed: in how ill the patients were, how much magnesium they got
and how soon. Perhaps each has **its own true odds ratio**, scattered around an
average. How far they typically scatter is the **spread** between trials.

A trial's doubt now has two parts, its own luck and
the spread, and a huge trial can remove only the first.

We do not know the spread, so it gets a **prior**, what we believe before seeing
the data. Ours guesses a factor of about 1.4 between a typical trial and the average, and would be greatly
surprised by one beyond 2.7 times. The average gets a very wide prior. The data turn both into a
**posterior**, what to believe now. With only two unknowns, a
[grid](/lectures/bayesian-statistics/computation/) does the sums.

Now the same 22 trials give two answers. With one truth for all,
the odds ratio is 0.99, plausibly 0.94 to 1.05. With a truth for
each, the average is 0.59, plausibly 0.41 to 0.80. These are 95%
**credible intervals**: given the priors and the model, the value lies in the
range with a probability of 95%. The reason is weight. With one truth, ISIS-4
holds 75% of it; with the spread these trials suggest,
13%.

Each trial's own effect can now borrow from the others, as health centres do in
[Borrowing, Done Properly](/lectures/bayesian-statistics/hierarchies/). A trial from 1990 with
1 death with magnesium and
9 without has an odds ratio of
0.10. Read beside the others, its best guess is
0.48.

{{% lectures/deeper %}}
The model, and the sums on the grid
<!--slot-->

Each trial's log odds ratio \(y_i\) is taken as normal around its own true
value <span class="lc-nowrap">\(\theta_i\),</span> with the standard error \(se_i\) taken as known. The true
values are normal around the average \(\mu\) with spread \(\tau\) (tau):

$$y_i \sim N(\theta_i,\; se_i^2)$$

$$\theta_i \sim N(\mu,\; \tau^2)$$

The priors are \(\mu \sim N(0, 2^2)\) and \(\tau\) half-normal with scale 0.5,
that is, a normal curve with its negative half folded away. Given <span class="lc-nowrap">\(\tau\),</span> the
posterior of \(\mu\) is normal, with variance \(V\) and mean <span class="lc-nowrap">\(M\):</span>

$$V = \left( \frac{1}{s_0^2} + \sum_i \frac{1}{se_i^2 + \tau^2} \right)^{-1}$$

$$M = V \left( \frac{m_0}{s_0^2} + \sum_i \frac{y_i}{se_i^2 + \tau^2} \right)$$

Here \(m_0\) and \(s_0\) are the prior's mean and standard deviation. The data's
support for each \(\tau\) also has a formula, so only \(\tau\) needs a grid. The
posterior of \(\mu\) is a mixture of normal curves, one for each <span class="lc-nowrap">\(\tau\),</span> and
the true effect of a new trial is the same mixture with variance
<span class="lc-nowrap">\(V + \tau^2\).</span> A single trial's effect, given \(\mu\) and <span class="lc-nowrap">\(\tau\),</span> is pulled
from \(y_i\) towards \(\mu\) by the share <span class="lc-nowrap">\(se_i^2 / (se_i^2 + \tau^2)\).</span>

Two trials have a group without any death, where the logarithm breaks. We added
half a person to each of their four counts.

In `brms` the same model is one line,
`brm(y | se(se) ~ 1 + (1 | name), data = trials, prior = priors)`, with
`priors` set to `c(prior(normal(0, 2), class = Intercept), prior(normal(0, 0.5), class = sd))`.

{{% /lectures/deeper %}}

Which answer is right? Higgins and Spiegelhalter, who studied this case,
argue that neither is, once the huge trial is in.[^5] As we see it, one
supposes no differences though the trials disagree. The other lets ISIS-4 count as little
more than one voice among many. So we go back in time.

{{% lectures/code %}}

``` r
taus <- seq(0.0025, 8, 0.005) # possible spreads between trials
half_normal <- function(scale) function(t) dnorm(t, 0, scale)
# y, se: the trials; m0, s0: prior of the average (log odds ratio)
fit <- function(y, se, prior = half_normal(0.5), m0 = 0, s0 = 2,
                tau = taus) {
  V <- M <- loglik <- numeric(length(tau))
  for (i in seq_along(tau)) {
    v <- se^2 + tau[i]^2
    V[i] <- 1 / (1 / s0^2 + sum(1 / v))     # doubt of the average
    M[i] <- V[i] * (m0 / s0^2 + sum(y / v)) # its middle
    loglik[i] <- (log(V[i]) - sum(log(v)) - sum(y^2 / v) -
                  m0^2 / s0^2 + M[i]^2 / V[i]) / 2
  }
  w <- exp(loglik - max(loglik)) * prior(tau)
  list(tau = tau, w = w / sum(w), M = M, V = V)
}
```

``` r
# middle and 95% range of a mixture of bell curves
mix_q <- function(w, m, s, p = c(0.5, 0.025, 0.975)) {
  sapply(p, function(pp) {
    uniroot(function(x) sum(w * pnorm(x, m, s)) - pp,
            c(-20, 20), tol = 1e-8)$root
  })
}
average <- function(f) exp(mix_q(f$w, f$M, sqrt(f$V)))
next_trial <- function(f) {
  exp(mix_q(f$w, f$M, sqrt(f$V + f$tau^2)))
}
# the same sum if all trials share one truth (no spread)
one_truth <- function(y, se, m0 = 0, s0 = 2) {
  V <- 1 / (1 / s0^2 + sum(1 / se^2))
  M <- V * (m0 / s0^2 + sum(y / se^2))
  exp(M + c(0, -1.96, 1.96) * sqrt(V))
}
```

``` r
all22 <- fit(trials$y, trials$se)
sums <- rbind(one_truth = one_truth(trials$y, trials$se),
              own_truths = average(all22))
colnames(sums) <- c("odds_ratio", "low", "high")
round(sums, 2)
```

               odds_ratio  low high
    one_truth        0.99 0.94 1.05
    own_truths       0.59 0.41 0.80

``` r
spread <- approx(cumsum(all22$w), all22$tau, 0.5)$y
weights <- cbind(one_truth = 1 / trials$se^2,
                 own_truths = 1 / (trials$se^2 + spread^2))
share <- prop.table(weights, 2)[trials$study == "ISIS-4", ]
round(c(spread = spread, share), 2)
```

        spread  one_truth own_truths 
          0.41       0.75       0.13 

{{% /lectures/code %}}

## Replay the years

As in [One Patient at a Time](/lectures/bayesian-statistics/updating/), yesterday's posterior
is today's prior. <a href="#fig-years" class="quarto-xref">Figure 2</a> adds the trials in the file's order. The top two panels start with an open mind,
our very wide prior. The bottom one is a **hard sceptic**, who starts from "no difference" and would be very
surprised by an average odds ratio below 0.75 or above 1.33. That is our own
choice. The director's
[sceptical prior](/lectures/bayesian-statistics/trials/#put-the-doubt-on-the-scales) of the
last chapter is milder: it gives an odds ratio below 0.6 only 2.5 chances in
100.

<figure id="fig-years">
<img src="figures/fig-years-1.svg" alt="Three panels against the number of trials, each with a band around a line. With one truth the line falls to near 0.4, climbs to 0.65, then jumps to about 1.05 at the fourteenth trial and stays near 1. With own truths it stays near 0.6 throughout, after ISIS-4 too. The hard sceptic's line starts at 1 and sinks slowly to about 0.8, with the band touching 1 until late in the series." loading="lazy">
<figcaption>Figure 2: The average odds ratio after each new trial, with 95% credible intervals. Dotted line: where ISIS-4 comes in.</figcaption>
</figure>

The top panel lurches when ISIS-4 arrives. The middle one hardly notices.

{{% lectures/code %}}

``` r
hard <- log(4 / 3) / 1.96        # 95% of belief: 0.75 to 1.33
director <- log(0.6) / qnorm(0.025) # 2.5 in 100 below 0.6
ways <- c("One truth", "Own truths", "Own truths, hard sceptic")
o <- order(trials$year)
years <- do.call(rbind, lapply(seq_along(o), function(k) {
  y <- trials$y[o[1:k]]
  se <- trials$se[o[1:k]]
  data.frame(k = k, way = factor(ways, levels = ways), rbind(
    one_truth(y, se), average(fit(y, se)),
    average(fit(y, se, s0 = hard))))
}))
names(years)[3:5] <- c("or", "low", "high")
round(years[years$k %in% c(11, 14, 22), 3:5], 2)
```

         or  low high
    31 0.65 0.51 0.83
    32 0.57 0.33 0.83
    33 0.81 0.65 1.04
    40 1.02 0.96 1.08
    41 0.56 0.35 0.84
    42 0.82 0.65 1.02
    64 0.99 0.94 1.05
    65 0.59 0.41 0.80
    66 0.78 0.64 0.94

``` r
ggplot(years, aes(k, or)) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_vline(xintercept = 14, linetype = "dotted") +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.25) +
  geom_line(colour = "#0f7981", linewidth = 0.9) +
  facet_wrap(~way, ncol = 1) +
  scale_y_log10(breaks = c(0.25, 0.5, 1, 2)) +
  coord_cartesian(ylim = c(0.2, 2.5)) +
  labs(x = "Trials seen", y = "Odds ratio of death")
```

{{% /lectures/code %}}

## What should we have believed in 1993?

The file dates 11 trials to 1992 or earlier, with
3,669 patients. We stand there, before any huge trial.

{{% lectures/table %}}
<div class="table-scroll">

| Way of adding up         | Odds ratio |    95% range |
|:-------------------------|-----------:|-------------:|
| One truth, open mind     |       0.65 | 0.51 to 0.83 |
| One truth, hard sceptic  |       0.78 | 0.65 to 0.93 |
| Own truths, open mind    |       0.57 | 0.33 to 0.83 |
| Own truths, director     |       0.70 | 0.52 to 0.94 |
| Own truths, hard sceptic |       0.81 | 0.65 to 1.04 |
| Next trial, open mind    |       0.58 | 0.20 to 1.26 |

</div>
<!--slot-->
What the trials up to 1992 supported, before ISIS-4.
{{% /lectures/table %}}

A doctor in 1993 needs the last row, **the next trial**. It has its own true
value, scattered around the average, so its forecast, the
[predictive](/lectures/bayesian-statistics/updating/#who-walks-in-next) range, is wider.

{{% lectures/keynumber %}}
0.20 to 1.26
<!--slot-->

is where the open mind in 1993 put the true odds ratio of the next trial, with a
probability of 95%.

{{% /lectures/keynumber %}}

That range holds "no benefit", and even some harm. ISIS-4 came in at
1.06, inside the forecast though near its edge: a true value
that high or higher had about 5 chances in 100.

{{% lectures/takeaway %}}

The average of past trials is not a promise about the next one.

{{% /lectures/takeaway %}}

So how sceptical should we have been? The director's milder doubt leaves the
range below 1: 0.70
(0.52 to 0.94). The hard sceptic says
0.81
(0.65 to 1.04): promising, and not proven. With
one truth, even this doubter is persuaded. Higgins and Spiegelhalter found the same: scepticism would have tempered the early
enthusiasm only together with a spread between trials.

{{% lectures/deeper %}}
Three checks, and a sentence for a paper
<!--slot-->

**Exact counts.** The model treated each log odds ratio as normal, which is
rough for a trial with one death. We can do without it. Given the total number of
deaths in a trial, the number in the magnesium group has a known distribution
for any odds ratio. It needs no half persons. We use it on the same grid.

The exact version gives 0.56 (0.38 to 0.76) for the average of all
22, against 0.59 (0.41 to 0.80) before: a little
further from 1, and the same story.

**A known truth.** Here the trials are **simulated**. We draw an average and a
spread from a prior, then 11 trials with the standard errors of the
early ones, and analyse them with that same prior. A 95% range should then hold
the truth in 95 runs of 100, for the average and for one more trial.

In our run they did so 96 and 95 times in 100.

**The classical numbers.** The review reported 0.99 (0.94 to 1.04) with one
truth and 0.66 (0.53 to 0.82) with random effects, its name for own truths. The common recipe of DerSimonian and Laird, coded by hand, follows.

It gives 0.66 (0.53 to 0.82), the review's second
result. It plugs in one value for the spread,
where the posterior averages over all of them.

**For a report.** "We combined 11 randomised trials with a normal
random-effects model on the log odds ratio (priors: average normal with mean 0
and standard deviation 2; spread half-normal with scale 0.5). The average odds
ratio of death was 0.57 (95% credible
interval 0.33 to 0.83), and the 95% predictive
interval for the true effect in a new trial
0.20 to 1.26. With a sceptical prior for the average
(standard deviation 0.15) it was
0.81
(0.65 to 1.04)."

{{% lectures/code %}}

``` r
theta <- seq(-7, 5, 0.02) # possible true log odds ratios
chance <- sapply(seq_len(nrow(trials)), function(i) {
  x <- trials$died_mg[i]
  n1 <- trials$n_mg[i]
  n2 <- trials$n_no[i]
  dead <- x + trials$died_no[i]
  k <- max(0, dead - n2):min(dead, n1) # what could have been
  base <- lchoose(n1, k) + lchoose(n2, dead - k)
  l <- sapply(theta, function(t) {
    z <- base + t * k
    base[k == x] + t * x - max(z) - log(sum(exp(z - max(z))))
  })
  exp(l - max(l))
})
mu <- seq(-1.6, 0.6, 0.01)
tau <- seq(0.01, 1.5, 0.01)
post <- sapply(tau, function(t) { # rows mu, columns tau
  cell <- outer(mu, theta, function(m, th) {
    pnorm(th + 0.01, m, t) - pnorm(th - 0.01, m, t)
  })
  colSums(t(log(cell %*% chance))) + dnorm(mu, 0, 2, log = TRUE) +
    dnorm(t, 0, 0.5, log = TRUE)
})
post <- exp(post - max(post))
cdf <- cumsum(rowSums(post)) / sum(post)
exact <- exp(approx(cdf, mu + 0.005, c(0.5, 0.025, 0.975))$y)
round(exact, 2)
```

    [1] 0.56 0.38 0.76

``` r
set.seed(1)
se92 <- trials$se[early]
hit <- replicate(2000, {
  m <- rnorm(1, 0, 0.5)
  t <- abs(rnorm(1, 0, 0.5))
  y <- rnorm(length(se92), rnorm(length(se92), m, t), se92)
  f <- fit(y, se92, s0 = 0.5, tau = seq(0.01, 2.5, 0.02))
  c(average = sum(f$w * pnorm(m, f$M, sqrt(f$V))),
    next_trial = sum(f$w * pnorm(rnorm(1, m, t), f$M,
                                 sqrt(f$V + f$tau^2))))
})
inside <- rowMeans(hit > 0.025 & hit < 0.975)
inside
```

       average next_trial 
        0.9610     0.9505 

``` r
w <- 1 / trials$se^2
q <- sum(w * (trials$y - sum(w * trials$y) / sum(w))^2)
t2 <- max(0, (q - nrow(trials) + 1) / (sum(w) - sum(w^2) / sum(w)))
w2 <- 1 / (trials$se^2 + t2)
dl <- exp(sum(w2 * trials$y) / sum(w2) +
          c(0, -1.96, 1.96) / sqrt(sum(w2)))
round(dl, 2)
```

    [1] 0.66 0.53 0.82

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
f92 <- fit(trials$y[early], trials$se[early])
h92 <- fit(trials$y[early], trials$se[early], s0 = hard)
d92 <- fit(trials$y[early], trials$se[early], s0 = director)
then <- rbind(
  "One truth, open mind" =
    one_truth(trials$y[early], trials$se[early]),
  "One truth, hard sceptic" =
    one_truth(trials$y[early], trials$se[early], s0 = hard),
  "Own truths, open mind" = average(f92),
  "Own truths, director" = average(d92),
  "Own truths, hard sceptic" = average(h92),
  "Next trial, open mind" = next_trial(f92))
colnames(then) <- c("or", "low", "high")
round(then, 2)
```

                               or  low high
    One truth, open mind     0.65 0.51 0.83
    One truth, hard sceptic  0.78 0.65 0.93
    Own truths, open mind    0.57 0.33 0.83
    Own truths, director     0.70 0.52 0.94
    Own truths, hard sceptic 0.81 0.65 1.04
    Next trial, open mind    0.58 0.20 1.26

``` r
below <- function(f, new = FALSE) {
  sum(f$w * pnorm(0, f$M, sqrt(f$V + new * f$tau^2)))
}
isis_y <- trials$y[trials$study == "ISIS-4"]
higher <- sum(f92$w * pnorm(isis_y, f92$M, sqrt(f92$V + f92$tau^2),
                            lower.tail = FALSE))
```

{{% lectures/then %}}
Three checks, and a sentence for a paper
{{% /lectures/then %}}
{{% /lectures/code %}}

## A guess that matters when trials are few

With a handful of trials, the data can barely say how much trials differ, and
the prior on the spread speaks loudly. We try four. One allows no spread. One comes from experience: a study of 14,886
meta-analyses found that for deaths, in trials of a drug against a dummy or
usual care, the spread is mostly small.[^6] Then
ours, and a wide one.

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="Three panels of horizontal intervals on a logarithmic scale, for four priors on the spread. With three trials, the thin line grows from short with a small prior to very long with a wide one, from below 0.05 to beyond 5. With 11 and with 22 trials the three priors that allow a spread give similar averages, and the thin line still grows with a wider prior. In the bottom panel the row without any spread sits apart, at 1." loading="lazy">
<figcaption>Figure 3: Four priors for the spread. Thick: 95% range of the average. Thin: of the next trial.</figcaption>
</figure>

With three trials, the next trial's range runs from 0.13 to 0.91 under
the small prior and from 0.03 to 5.73 under the wide one (<a href="#fig-spread" class="quarto-xref">Figure 3</a>).
With all 22, the average hardly depends on which prior with a
spread we pick: 0.58 to 0.64. What still matters
is whether there is any spread at all.

The forecast of 1993 depends on the choice too. With the small prior it runs
from 0.32 to 0.97, and ISIS-4 would have fallen outside.

{{% lectures/code %}}

``` r
turner <- function(t) dlnorm(t^2, -4.06, 1.45) * 2 * t
guesses <- list("Small (other\nreviews)" = turner,
                "Ours" = half_normal(0.5),
                "Wide" = half_normal(2))
sizes <- c("First 3 trials" = 3, "11 trials, to 1992" = 11,
           "All 22 trials" = 22)
spreads <- do.call(rbind, lapply(names(sizes), function(s) {
  i <- o[seq_len(sizes[s])]
  y <- trials$y[i]
  se <- trials$se[i]
  none <- one_truth(y, se)
  fits <- lapply(guesses, function(p) fit(y, se, prior = p))
  data.frame(
    trials = s, prior = c("None", names(guesses)),
    rbind(none, t(sapply(fits, average))),
    rbind(none, t(sapply(fits, next_trial))))
}))
names(spreads)[3:8] <- c("or", "low", "high",
                         "or_new", "low_new", "high_new")
spreads$trials <- factor(spreads$trials, levels = names(sizes))
spreads$prior <- factor(spreads$prior,
                        levels = rev(c("None", names(guesses))))
# 95% ranges: of the average (low, high) and of the next trial
data.frame(k = rep(sizes, each = 4),
           prior = gsub("\n", " ", spreads$prior),
           round(spreads[c("low", "high")], 2),
           next_low = round(spreads$low_new, 2),
           next_high = round(spreads$high_new, 2),
           row.names = NULL)
```

        k                 prior  low high next_low next_high
    1   3                  None 0.14 0.81     0.14      0.81
    2   3 Small (other reviews) 0.14 0.84     0.13      0.91
    3   3                  Ours 0.13 0.95     0.10      1.32
    4   3                  Wide 0.10 1.63     0.03      5.73
    5  11                  None 0.51 0.83     0.51      0.83
    6  11 Small (other reviews) 0.40 0.82     0.32      0.97
    7  11                  Ours 0.33 0.83     0.20      1.26
    8  11                  Wide 0.30 0.84     0.15      1.56
    9  22                  None 0.94 1.05     0.94      1.05
    10 22 Small (other reviews) 0.45 0.83     0.27      1.28
    11 22                  Ours 0.41 0.80     0.21      1.47
    12 22                  Wide 0.39 0.80     0.19      1.58

``` r
ggplot(spreads, aes(or, prior)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_linerange(aes(xmin = low_new, xmax = high_new),
                 linewidth = 0.4, colour = "#161c26") +
  geom_linerange(aes(xmin = low, xmax = high),
                 linewidth = 2.2, colour = "#0f7981",
                 alpha = 0.8) +
  geom_point(size = 2.6) +
  facet_wrap(~trials, ncol = 1) +
  scale_x_log10(breaks = c(0.05, 0.2, 0.5, 1, 2, 5)) +
  coord_cartesian(xlim = c(0.04, 6)) +
  labs(x = "Odds ratio of death", y = NULL)
```

{{% /lectures/code %}}

## Why might small trials flatter?

[May We Stop Now?](/lectures/bayesian-statistics/trials/#the-winner-looks-too-good) showed that
early winners look too good. Do small trials? Plot each result against its doubt
(<a href="#fig-funnel" class="quarto-xref">Figure 4</a>). If small trials were only noisier, they would scatter evenly
around the large ones. They mostly lie on one side.

<figure id="fig-funnel">
<img src="figures/fig-funnel-1.svg" alt="A funnel plot. Two very precise trials sit at the top on an odds ratio of 1. Further down, as trials get less precise, most dots lie left of 1, many left of the dashed funnel's middle, and few to the right." loading="lazy">
<figcaption>Figure 4: Precise trials at the top. Dashed: where 95% would fall if all shared one truth.</figcaption>
</figure>

What is known? The review found that the trials disagree more than chance
allows, and judged publication bias likely: a small trial that finds nothing may
never appear in print. Other causes are possible. Small trials may be run less
strictly and flatter the treatment, or their patients may really differ.

One proposed difference was timing: give magnesium early, and it works. A later
trial gave it early to 6,213 patients at
high risk and counted 475 deaths with it
and 472 without.[^7] These counts
cannot tell us how much each cause contributes.

{{% lectures/deeper %}}
A line through the funnel
<!--slot-->

One way to allow for small-study effects adds a term in the standard error:

$$\theta_i \sim N(\mu + \beta \, se_i,\; \tau^2)$$

Then \(\mu\) is the effect that a trial without any chance error would be
expected to find, and \(\beta\) measures the tilt of the funnel. We give both a
wide prior, <span class="lc-nowrap">\(N(0, 2^2)\),</span> and compute on the same grid of spreads.

With the trials up to 1992 the answer is 0.82
(0.39 to 1.57): a question left wide open. With all
22 it is 0.95 (0.63 to 1.17). The line
assumes that imprecision itself marks the bias, in a straight line. A tilt can
also come from real differences or from chance. Treat this as one more analysis
to report, never as the corrected truth.

{{% lectures/code %}}

``` r
line <- function(y, se, tau = seq(0.0025, 2, 0.005)) {
  X <- cbind(1, se)
  fits <- lapply(tau, function(t) {
    v <- se^2 + t^2
    P <- diag(1 / 4, 2) + crossprod(X / sqrt(v)) # precision
    b <- solve(P, crossprod(X, y / v))
    list(b = b, V = solve(P),
         lik = -(sum(log(v)) + log(det(P)) + sum(y^2 / v) -
                 sum(b * (P %*% b))) / 2)
  })
  lik <- sapply(fits, `[[`, "lik")
  w <- exp(lik - max(lik)) * dnorm(tau, 0, 0.5)
  w <- w / sum(w)
  mu <- sapply(fits, function(f) f$b[1])
  s <- sqrt(sapply(fits, function(f) f$V[1, 1]))
  list(mu = exp(mix_q(w, mu, s)),
       slope = sum(w * sapply(fits, function(f) f$b[2])))
}
then_line <- line(trials$y[early], trials$se[early])
now_line <- line(trials$y, trials$se)
round(rbind(early = then_line$mu, all = now_line$mu), 2)
```

          [,1] [,2] [,3]
    early 0.82 0.39 1.57
    all   0.95 0.63 1.17

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Can we trust old trials only partly?

{{% lectures/code %}}

``` r
funnel <- data.frame(or = exp(trials$y), se = trials$se,
                     when = ifelse(early, "to 1992", "later"))
edge <- expand.grid(se = seq(0, 1.7, 0.05), side = c(-1.96, 1.96))
edge$or <- exp(log(one22[1]) + edge$side * edge$se)
ggplot(funnel, aes(or, se)) +
  geom_vline(xintercept = 1, linetype = "dotted") +
  geom_line(aes(group = side), data = edge, linetype = "dashed") +
  geom_point(aes(colour = when, shape = when), size = 2.6) +
  annotate("text", x = 1.15, y = 0.04, hjust = 0,
           label = "ISIS-4, MAGIC") +
  scale_x_log10(breaks = c(0.1, 0.3, 1, 3)) +
  scale_y_reverse() +
  scale_colour_manual(values = c("#8a4b00", "#0f7981"),
                      breaks = c("later", "to 1992")) +
  scale_shape_manual(values = c(17, 16),
                     breaks = c("later", "to 1992")) +
  coord_cartesian(xlim = c(0.08, 5)) +
  labs(x = "Odds ratio of death", y = "Standard error",
       colour = NULL, shape = NULL)
```

{{% lectures/then %}}
A line through the funnel
{{% /lectures/then %}}
{{% /lectures/code %}}

## Old trials at a discount

Stand in 1993 once more, and suppose our own hospital runs a trial that finds no
difference at all. This trial is **invented**. We let it grow from 100 to 30,000
patients in each group, with 9 deaths in every 100. How much should the old
trials pull its result? We lump them into one summary and try three rules.

- **All of it.** The old trials count as part of ours.
- **A quarter of it.** Their weight is cut to a quarter, chosen in advance: a
  **power prior**.
- **With a way out.** Half our belief says "our trial is like the old ones",
  half says "it could show anything". The result moves belief towards the half
  that fits: a **robust mixture**.[^8]

<figure id="fig-borrow">
<img src="figures/fig-borrow-1.svg" alt="Three curves against the size of the new trial, from 100 to 30,000 a group. All start near 0.7 and rise towards 1, the value the new trial found. In small trials the curve taking a quarter of the history lies highest. From about 1,500 patients a group the curve with a way out overtakes it and reaches 1 by a few thousand. The curve taking all of the history stays lowest." loading="lazy">
<figcaption>Figure 5: Our belief about an invented trial that finds no difference. Dotted: the old trials alone.</figcaption>
</figure>

A small trial cannot contradict anybody, so every rule leans on the old ones. As
the new one grows, the first two keep the same amount of history, which only gets
outweighed. The third notices the clash and lets go (<a href="#fig-borrow" class="quarto-xref">Figure 5</a>).

{{% lectures/walkthrough id="3" %}}
How much are the old trials still believed after ISIS-4?
<!--slot-->

1.  Lumped, the old trials forecast a log odds ratio of −0.43, give or take
    0.12. ISIS-4 found 0.06, give or take
    0.03.

2.  Count the distance in units of the combined doubt,
    0.127.

    (0.06 − (−0.43)) / 0.127 = 3.8

3.  Read how high each half's bell curve is at ISIS-4's result.

    like the old ones: 0.002

    could be anything: 0.199

4.  Share the belief out in proportion to start times height.

    0.5 × 0.002 / (0.5 × 0.002 + 0.5 × 0.199) = 0.01

{{% lectures/result %}}

Belief in "like the old ones" falls from 50 to 1 in 100.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
isis_se <- trials$se[trials$study == "ISIS-4"]
apart <- (isis_y - h_mean) / sqrt(h_var + isis_se^2)
fits_old <- dnorm(isis_y, h_mean, sqrt(h_var + isis_se^2))
fits_any <- dnorm(isis_y, 0, sqrt(2^2 + isis_se^2))
left <- 0.5 * fits_old / (0.5 * fits_old + 0.5 * fits_any)
signif(c(apart = apart, old = fits_old, anything = fits_any,
         left = left), 3)
```

       apart      old anything     left 
     3.84000  0.00198  0.19900  0.00986 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

For ISIS-4 the rule hardly matters: even all of the old trials move its result
only from 1.06 to
1.03. Discounts matter for trials
of ordinary size.

Lumped together, the old trials forecast sharply, and ISIS-4 fell far outside.
With a spread the forecast was wide, and ISIS-4 fell inside. Letting trials
differ is itself a discount.

{{% lectures/takeaway %}}

How far old trials should count depends on how well they agree, with each
other and with the new one.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The two discounts in symbols
<!--slot-->

A **power prior** raises the likelihood of the old data \(D_0\) to a power
\(a\) between 0 and 1:

$$p(\theta \mid D_0, a) \propto p(D_0 \mid \theta)^{a} \, p(\theta)$$

For a normal summary this divides the old variance by <span class="lc-nowrap">\(a\).</span> Here \(a\) is
chosen, and the new data have no say in it.

A **mixture prior** for the new trial's effect has an old part \(p_1\) and a
vague part <span class="lc-nowrap">\(p_0\):</span>

$$p(\theta) = w\, p_1(\theta) + (1-w)\, p_0(\theta)$$

After the new data <span class="lc-nowrap">\(y\),</span> each part is updated as usual. With \(m_1\) and
\(m_0\) for how probable \(y\) is under each part, \(w\) becomes

$$w' = \frac{w\, m_1}{w\, m_1 + (1-w)\, m_0}$$

A vague part that
is wider still would let the old trials keep more weight, so its width is a
choice to report. Schmidli and colleagues build the old part from a model with a
spread between studies: its forecast for the next trial.

**For a report.** "Earlier trials entered through a robust mixture prior
(weight 0.5 on their pooled estimate, 0.5 on a normal prior with standard
deviation 2). We also report the results without them and with them in full."

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
h_var <- 1 / sum(1 / trials$se[early]^2) # the old trials, lumped
h_mean <- h_var * sum(trials$y[early] / trials$se[early]^2)
# y, se: the new trial; w: belief in "like the old ones";
# share: how much of the old trials' weight counts
borrow <- function(y, se, w = 0.5, share = 1) {
  m0 <- c(h_mean, 0)
  s0 <- c(sqrt(h_var / share), 2)
  belief <- c(w, 1 - w) * dnorm(y, m0, sqrt(s0^2 + se^2))
  v <- 1 / (1 / s0^2 + 1 / se^2)
  list(w = belief[1] / sum(belief), se = sqrt(v),
       m = v * (m0 / s0^2 + y / se^2))
}
# the invented trial: 9 deaths in 100 in both groups
se_of <- function(n) sqrt(2 * (1 / (0.09 * n) + 1 / (0.91 * n)))
pull <- function(n, ...) {
  b <- borrow(0, se_of(n), ...)
  exp(mix_q(c(b$w, 1 - b$w), b$m, b$se, p = 0.5))
}
rules <- c("All of it", "A quarter of it", "With a way out")
n <- round(10^seq(2, log10(30000), length.out = 60))
curves <- data.frame(
  n = n, rule = factor(rep(rules, each = 60), levels = rules),
  or = c(sapply(n, pull, w = 1),
         sapply(n, pull, w = 1, share = 0.25),
         sapply(n, pull)))
at <- sapply(c(all = 1, quarter = 0.25), function(s) {
  pull(1000, w = 1, share = s)
})
round(c(at, way_out = pull(1000)), 2)
```

        all quarter way_out 
       0.77    0.88    0.85 

``` r
round(c(old = exp(h_mean), way_out_10000 = pull(10000),
        all_10000 = pull(10000, w = 1)), 2)
```

              old way_out_10000     all_10000 
             0.65          1.00          0.94 

``` r
ggplot(curves, aes(n, or, colour = rule, linetype = rule)) +
  geom_hline(yintercept = 1) +
  geom_hline(yintercept = exp(h_mean), linetype = "dotted") +
  geom_line(linewidth = 1) +
  scale_x_log10(breaks = c(100, 1000, 10000),
                labels = c("100", "1,000", "10,000")) +
  scale_colour_manual(values = c("#8a4b00", "#161c26", "#0f7981")) +
  scale_linetype_manual(values = c("solid", "dashed", "longdash")) +
  labs(x = "Patients in each group of the new trial",
       y = "Odds ratio", colour = NULL, linetype = NULL) +
  guides(colour = guide_legend(ncol = 1),
         linetype = guide_legend(ncol = 1))
```

{{% lectures/then %}}
How much are the old trials still believed after ISIS-4?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

In 1993 the fair answer was "promising, and not proven". To put trials together,
we give each a number and a weight, let their truths differ, and say where the
next one might land. We ask a sceptic, look hard at small studies, and show what
other choices give. With the big trial in, no single average is a safe
summary.

None of this says which patients should get magnesium. The odds ratios describe
patients in trials run decades ago, under the care of their day.

"And every one of those tables was complete," says the doctor. In them, every patient is either dead or alive. Ours never is: at one hospital nobody's cholesterol was
measured. What do we do with a blank?

Next: [Everything Unknown Is a Parameter](/lectures/bayesian-statistics/unknowns/).

[^1]: Teo, K. K., Yusuf, S., Collins, R., Held, P. H., & Peto, R. (1991).
    Effects of intravenous magnesium in suspected acute myocardial infarction:
    overview of randomised trials. *BMJ*, 303(6816), 1499-1503.
    <https://doi.org/10.1136/bmj.303.6816.1499>

[^2]: Yusuf, S., Teo, K., & Woods, K. (1993). Intravenous magnesium in acute
    myocardial infarction. An effective, safe, simple, and inexpensive
    intervention. *Circulation*, 87(6), 2043-2046.
    <https://doi.org/10.1161/01.cir.87.6.2043>

[^3]: ISIS-4 Collaborative Group (1995). ISIS-4: a randomised factorial trial
    assessing early oral captopril, oral mononitrate, and intravenous magnesium
    sulphate in 58,050 patients with suspected acute myocardial infarction. *The
    Lancet*, 345(8951), 669-685.
    <https://doi.org/10.1016/S0140-6736(95)90865-X>. The counts of deaths are
    those in the review's data.

[^4]: Li, J., Zhang, Q., Zhang, M., & Egger, M. (2007). Intravenous magnesium
    for acute myocardial infarction. *Cochrane Database of Systematic Reviews*,
    CD002755. <https://doi.org/10.1002/14651858.CD002755.pub2>. We read the
    counts from the data set `dat.li2007` of the R package
    [metadat](https://cran.r-project.org/package=metadat).

[^5]: Higgins, J. P. T., & Spiegelhalter, D. J. (2002). Being sceptical
    about meta-analyses: a Bayesian perspective on magnesium trials in
    myocardial infarction. *International Journal of Epidemiology*, 31(1),
    96-104. <https://doi.org/10.1093/ije/31.1.96>

[^6]: Turner, R. M., Davey, J., Clarke, M. J., Thompson, S. G., & Higgins,
    J. P. T. (2012). Predicting the extent of heterogeneity in meta-analysis,
    using empirical data from the Cochrane Database of Systematic Reviews.
    *International Journal of Epidemiology*, 41(3), 818-827.
    <https://doi.org/10.1093/ije/dys041>

[^7]: Magnesium in Coronaries (MAGIC) Trial Investigators (2002). Early
    administration of intravenous magnesium to high-risk patients with acute
    myocardial infarction in the Magnesium in Coronaries (MAGIC) Trial: a
    randomised controlled trial. *The Lancet*, 360(9341), 1189-1196.
    <https://doi.org/10.1016/S0140-6736(02)11278-5>. The data set dates this
    trial to 2000.

[^8]: Schmidli, H., et al. (2014). Robust meta-analytic-predictive priors
    in clinical trials with historical control information. *Biometrics*, 70(4),
    1023-1032. <https://doi.org/10.1111/biom.12242>
