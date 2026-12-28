---
title: Looking Too Often
description: >-
  A monthly peek at a trial can turn a drug that does nothing into a winner. How
  to plan the looks, the questions and the subgroups, so that luck does not
  write the report.
date: 2020-12-26T00:00:00.000Z
weight: 90
tags:
  - hypothesis
  - study-design
  - r
math: true
params:
  kind: lecture
---


The trial that we [planned](/lectures/statistics/design/) is running. "Just a
quick look at the results, every month," says the doctor. "Looking cannot change
what the drugs do."

"It cannot," says the statistician. "It changes what you will say about them."

"How do you know?" asks the doctor, delighted.

"An experiment," says the statistician.

## Look often, and a useless drug wins

Our trial is invented. Every month, 10 more patients on the drug and 10 on a
dummy tablet have their blood pressure measured. Both groups draw from the same
bell, so the drug truly does nothing.

At the end of each month we compare everybody so far: the difference between the
groups, divided by its
[standard error](/lectures/statistics/variation/), the amount such a difference
scatters from trial to trial. This **test statistic** hovers around zero for a
useless drug. At one moment chosen in advance it lies beyond 1.96, above or
below, 5 times in 100. Beyond that line the p-value is below 0.05.

<figure id="fig-paths">
<img src="figures/fig-paths-1.svg" alt="Forty grey wandering lines of the test statistic over 20 months, mostly between minus 2 and 2. One dark line crosses a dashed line at 1.96 or minus 1.96 in month 5 and comes back to near zero by month 20." loading="lazy">
<figcaption>Figure 1: Forty simulated trials of a useless drug. The dark one, picked by us, is beyond the line at 1.96 in month 5 and ends near zero.</figcaption>
</figure>

Follow the dark line in <a href="#fig-paths" class="quarto-xref">Figure 1</a>. Had the doctor looked in month
5 and stopped, a useless drug would be in the hospital newsletter.
How often is a useless trial beyond the line at one look or more?

{{% lectures/table %}}
<div class="table-scroll">

| Looks | False alarms in 100 trials |
|------:|---------------------------:|
|     1 |                          5 |
|     2 |                          8 |
|     5 |                         14 |
|    10 |                         19 |
|    20 |                         25 |

</div>
<!--slot-->
Simulated trials of a useless drug, looks spread evenly, 1.96 each time.
{{% /lectures/table %}}
{{% lectures/keynumber %}}
25 in 100
<!--slot-->

trials of a useless drug raise a false alarm when somebody looks 20 times and
takes 1.96 each time.

{{% /lectures/keynumber %}}

The plan promised 5. The doctor only looked.

{{% lectures/code %}}

``` r
looks <- 20        # one look a month
trials <- 100000   # trials of a drug that does nothing
set.seed(90)
# each month's own comparison, as a test statistic
month <- matrix(rnorm(trials * looks), trials, looks)
# everybody so far: add up, divide by the root of the months
z <- t(apply(month, 1, cumsum))
z <- sweep(z, 2, sqrt(1:looks), "/")
round(z[1:3, 1:6], 2)
```

          [,1]  [,2]  [,3]  [,4]  [,5]  [,6]
    [1,]  0.08  0.03  0.44 -0.14  0.32  0.61
    [2,] -0.15 -0.47 -0.58 -1.58 -1.65 -0.93
    [3,] -0.88  0.16  0.07 -0.03 -1.16 -0.68

``` r
library(ggplot2)
shown <- c(1:39, star)
paths <- data.frame(
  trial = rep(shown, looks),
  month = rep(1:looks, each = length(shown)),
  z = as.vector(z[shown, ]))
dark <- paths[paths$trial == star, ]
ggplot(paths, aes(month, z, group = trial)) +
  geom_line(colour = "grey65", linewidth = 0.35) +
  geom_hline(yintercept = c(-1.96, 1.96), linetype = "dashed") +
  geom_line(data = dark, colour = "#0f7981", linewidth = 1.3) +
  geom_point(data = dark[first[star], ], size = 3.2) +
  labs(x = "Month", y = "Test statistic")
```

``` r
how_many <- c(1, 2, 5, 10, 20)
rate <- sapply(how_many, function(k)
  mean(rowSums(abs(z[, 1:k, drop = FALSE]) > 1.96) > 0))
rbind(looks = how_many, false_alarms = round(rate, 3))
```

                  [,1]  [,2]  [,3]   [,4]   [,5]
    looks        1.000 2.000 5.000 10.000 20.000
    false_alarms 0.049 0.082 0.141  0.194  0.249

{{% /lectures/code %}}

## Each look is another ticket

Each look is a lottery ticket. It wins if the statistic is past the line then. Twenty separate tickets, like 20 unrelated
questions, would give at least one win 64 times in 100
([Would You Believe This Study?](/lectures/biostatistics/appraisal/)). Our
tickets are related: month 12 holds all the patients of month 11 and only 20
more. Related tickets win less often than separate ones, and still far more often
than one. Look for ever, and a useless drug will almost surely cross one day.

The obvious repair is to share the 5% out, a twentieth for each of 20 looks: a
statistic beyond 3.02 instead of 1.96. This is
**Bonferroni's** rule.

It is too safe. Only 1.9 useless trials in 100 now cross,
although we were prepared to accept 5, and a higher bar misses more drugs that
work.

{{% lectures/deeper %}}
The looks are one walk, and the bars can be computed
<!--slot-->

Let \(S_k\) be the sum of the first \(k\) monthly values, each a standard normal
when the drug does nothing. The statistic at look \(k\) is
<span class="lc-nowrap">\(Z_k = S_k / \sqrt{k}\).</span> For an earlier look <span class="lc-nowrap">\(j\),</span> \(S_k\) is \(S_j\) plus
independent news, so the covariance of \(S_j\) and \(S_k\) is the variance of
<span class="lc-nowrap">\(S_j\),</span> which is <span class="lc-nowrap">\(j\).</span> Therefore

$$\operatorname{Corr}(Z_j, Z_k) = \frac{j}{\sqrt{jk}} = \sqrt{j/k}$$

In general, let \(t\) be the fraction of all the information that has arrived,
between 0 and 1. Two looks have correlation \(\sqrt{s/t}\) for <span class="lc-nowrap">\(s < t\).</span>

The walk \(B(t) = Z(t)\sqrt{t}\) has independent steps, and the variance of a
step is its length. This is **Brownian motion**. A drug that works adds a drift
<span class="lc-nowrap">\(\theta t\),</span> where \(\theta\) is the statistic expected at the end.

That gives an exact calculation. Let \(f_k\) be the density of \(B(t_k)\) among
trials that crossed no bar at the looks before. With \(\Delta_k = t_k - t_{k-1}\) and
\(\varphi\) the standard normal density,

$$f_k(b) = \int f_{k-1}(a)\, g_k(b - a)\, da$$

$$g_k(x) = \frac{1}{\sqrt{\Delta_k}}\,
\varphi\!\left(\frac{x - \theta\Delta_k}{\sqrt{\Delta_k}}\right)$$

The integral runs over the places that were still inside the bars at the look
before. The part of each step that lands outside the new bar is the chance of
crossing first at this look. A short function does it, by cutting the inside
into 400 thin slices.

It agrees with the simulated 24.9 in 100 for 20 looks, and
with the simulated bars. Bonferroni's
rule rests on a cruder fact: the chance that any of several things happens is at
most the sum of their chances, however they are related. So it is always safe,
and wasteful when they overlap.

The same walk describes a difference in shares, an odds ratio or a hazard ratio,
approximately, with information counted in patients or events. If the spread of
the measurements must be estimated, one turns each bar into a p-value and holds
the t-test to that.

{{% lectures/code %}}

``` r
c(simulated = cor(z[, 5], z[, 20]), theory = sqrt(5 / 20))
```

    simulated    theory 
     0.501352  0.500000 

``` r
# chance that |Z| first goes beyond its bar at each look
crossing <- function(bar, t, drift = 0, slices = 400) {
  at <- 0; mass <- 1; first <- numeric(length(t))
  for (k in seq_along(t)) {
    step <- t[k] - c(0, t)[k]; sd <- sqrt(step)
    to <- at + drift * step; edge <- bar[k] * sqrt(t[k])
    out <- pnorm(-edge, to, sd) + pnorm(-edge, -to, sd)
    first[k] <- sum(mass * out)
    wide <- 2 * edge / slices
    at <- -edge + wide * (seq_len(slices) - 0.5)
    mass <- drop(outer(at, to, dnorm, sd = sd) %*% mass) * wide
  }
  first
}
sum(crossing(rep(1.96, 20), (1:20) / 20)) # 20 looks at 1.96
```

    [1] 0.247899

``` r
# the two sets of five bars, solved exactly
five <- (1:5) / 5
solve_for <- function(bars, from, to) uniroot(function(x)
  sum(crossing(bars(x), five)) - 0.05, c(from, to))$root
c(pocock = solve_for(function(x) rep(x, 5), 2, 3),
  obf_last = solve_for(function(x) x / sqrt(five), 1.8, 2.5))
```

      pocock obf_last 
    2.413172 2.040077 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

"Then do not waste it," says the doctor.

{{% lectures/code %}}

``` r
bar <- qnorm(1 - 0.05 / 20 / 2)
c(bar = bar, false_alarms = mean(rowSums(abs(z) > bar) > 0))
```

             bar false_alarms 
        3.023341     0.019270 

{{% lectures/then %}}
The looks are one walk, and the bars can be computed
{{% /lectures/then %}}
{{% /lectures/code %}}

## Spend the 5% on purpose

The doctor settles for five looks, after each fifth of the patients. Before the
first one we write down a bar for each, so that all five together raise a false
alarm 5 times in 100. Two sets of bars are famous. **Pocock's** asks the same
every time. **O'Brien and Fleming's** asks a very high bar early and ends near
the usual one. We find both by letting 400,000 useless trials run and noting how
far each one ever got (<a href="#fig-bars" class="quarto-xref">Figure 2</a>).

<figure id="fig-bars">
<img src="figures/fig-bars-1.svg" alt="Line chart of the bar at five looks. Pocock's bar is level at 2.41. O'Brien and Fleming's starts at 4.55 and falls to 2.04 at the fifth look. A dotted line marks 1.96, the bar for a single look." loading="lazy">
<figcaption>Figure 2: To stop the trial, the statistic must pass the bar, up or down. Simulated.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
Look 2 of 5: stop or go on?
<!--slot-->

1.  An invented trial plans 250 patients a group. At the second look it has 100.
    Pressure is 6.2 mm Hg lower on the drug. Single readings have a standard
    deviation of 17, taken as known.

2.  The standard error of the difference, in mm Hg:

    17 × √(2 / 100) = 2.40

3.  The test statistic:

    6.2 / 2.40 = 2.58

4.  Pocock's bar is 2.41. O'Brien and Fleming's at look 2 is

    2.04 × √(5 / 2) = 3.22

{{% lectures/result %}}

Pocock's plan stops the trial. O'Brien and Fleming's goes on. Whichever was
written down first decides.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$z = \frac{d}{\sigma \sqrt{2/n}}$$

\(d\) is the difference between the groups, \(\sigma\) the standard deviation of
single readings, taken as known, and \(n\) the patients in each group.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
se <- 17 * sqrt(2 / 100) # 100 patients a group, spread 17
c(se = se, z = 6.2 / se, p = 2 * pnorm(-6.2 / se))
```

             se           z           p 
    2.404163056 2.578860026 0.009912694 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Now let the drug work, with a true effect of 4.3
mm Hg, which one look at the end finds about 8 times in 10.

{{% lectures/table %}}
<div class="table-scroll">

| Plan                 | False alarms | Drug found | Patients used |
|:---------------------|-------------:|-----------:|--------------:|
| One look, at the end |            5 |         81 |          100% |
| Five looks at 1.96   |           14 |         85 |           57% |
| Bonferroni           |            3 |         66 |           75% |
| Pocock               |            5 |         72 |           70% |
| O'Brien-Fleming      |            5 |         80 |           80% |

</div>
<!--slot-->
Simulated, per 100 trials. Patients used is the average share when the drug works.
{{% /lectures/table %}}

Five looks at 1.96 find the drug most often, as a smoke alarm that rings all
day never misses a fire. Pocock's plan stops sooner and pays for it: it finds the
drug 72 times in 100 instead of
81. O'Brien and Fleming's gives up
almost nothing and still saves a fifth of the patients on average.

Meetings rarely fall on exact fifths. **Alpha spending** copes: fix beforehand
how much of the 5% may be used up by each fraction of the trial, and work out the
bar when the meeting comes. The date must not depend on how the results
look.[^1]

Who looks? In larger trials, a **data monitoring committee**. Treating doctors do
not, so that a hint of a winner cannot steer whom they enrol. The bar guides the
committee. Harm may stop a trial on weaker evidence than benefit.

{{% lectures/deeper %}}
Spending functions, and giving up early
<!--slot-->

A **spending function** \(\alpha(t)\) says how much false alarm may be used up
by fraction <span class="lc-nowrap">\(t\).</span> It starts at 0 and ends at 0.05. Two common ones imitate the
two plans. With \(\Phi\) the standard normal cumulative distribution,

$$\alpha_{OF}(t) = 2 - 2\,\Phi\!\left(1.96 / \sqrt{t}\right)$$

$$\alpha_{P}(t) = 0.05 \ln\{1 + (e - 1)\,t\}$$

<figure id="fig-spend">
<img src="figures/fig-spend-1.svg" alt="Two curves rising from 0 to 5 per cent over the fraction of information. The Pocock-like curve rises early and fast. The O'Brien-Fleming-like curve stays near zero until about a third, then climbs steeply." loading="lazy">
<figcaption>Figure 3: How much of the 5% each rule lets us use by a given fraction of the trial.</figcaption>
</figure>

At each look, solve for the bar that brings the total spent up to
<span class="lc-nowrap">\(\alpha(t_k)\).</span> Earlier bars stay as they were. Here the looks fall at 30%,
55%, 80% and the end.

**Giving up.** A trial may also stop because success has become unlikely, which
is called **futility**. The tool is **conditional power**: the chance of ending
beyond 1.96 given the statistic \(z\) now, at fraction <span class="lc-nowrap">\(t\),</span> if the drift from
here on is <span class="lc-nowrap">\(\theta\).</span> The rest of the walk is normal with mean
\(\theta(1-t)\) and variance <span class="lc-nowrap">\(1-t\),</span> so it equals

$$\Phi\!\left(\frac{z\sqrt{t} + \theta(1-t) - 1.96}{\sqrt{1-t}}\right)$$

Say that half way \(z\) is 0.5.

If the drug is as good as hoped, success still has a
39 in 100 chance. If it goes on as it has so
far, 4 in 100. Stopping for futility
does not add false alarms. It does lose some power, since a few slow starters
would have won.

**Other routes.** Newer anytime-valid methods stay correct however often one
looks and whenever one stops, at the price of wider intervals. A
[Bayesian](/lectures/statistics/bayes/) probability of benefit is computed the
same way whatever the stopping plan, but that does not hold false alarms at 5%:
with a flat prior, "stop when the probability passes 97.5%" is the 1.96 line
again, for benefit.

A trial watched with a belief instead of a bar is in
[May We Stop Now?](/lectures/bayesian-statistics/trials/).

{{% lectures/code %}}

``` r
of_like <- function(t) 2 - 2 * pnorm(1.96 / sqrt(t))
p_like <- function(t) 0.05 * log(1 + (exp(1) - 1) * t)
ggplot(data.frame(t = c(0.01, 1)), aes(t)) +
  stat_function(fun = function(t) 100 * p_like(t),
                colour = "#8a4b00", linetype = "dashed",
                linewidth = 1) +
  stat_function(fun = function(t) 100 * of_like(t),
                colour = "#0f7981", linewidth = 1) +
  annotate("text", x = 0.25, y = 3, label = "Pocock-like") +
  annotate("text", x = 0.72, y = 1,
           label = "O'Brien-Fleming-like", hjust = 0.3) +
  labs(x = "Fraction of the information",
       y = "Alpha used (%)")
```

``` r
when <- c(0.30, 0.55, 0.80, 1)
spend <- function(alpha) {
  bar <- numeric(0)
  for (k in seq_along(when)) {
    too_much <- function(x)
      sum(crossing(c(bar, x), when[1:k])) - alpha(when[k])
    bar[k] <- uniroot(too_much, c(1, 8))$root
  }
  bar
}
round(rbind(of = spend(of_like), pocock = spend(p_like)), 2)
```

           [,1] [,2] [,3] [,4]
    of     3.58 2.65 2.24 2.06
    pocock 2.31 2.36 2.35 2.37

``` r
cp <- function(z, t, drift)
  pnorm((z * sqrt(t) + drift * (1 - t) - 1.96) / sqrt(1 - t))
c(as_planned = cp(0.5, 0.5, drift),
  as_so_far = cp(0.5, 0.5, 0.5 / sqrt(0.5)))
```

    as_planned  as_so_far 
    0.39274066 0.03820902 

``` r
set.seed(93)
end <- 0.5 * sqrt(0.5) + rnorm(100000, drift * 0.5, sqrt(0.5))
mean(end > 1.96) # the planned drift, by simulation
```

    [1] 0.39244

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(91)
fifth <- matrix(rnorm(400000 * 5), ncol = 5) # news of each fifth
walk <- function(m) {
  for (k in 2:5) m[, k] <- m[, k - 1] + m[, k]
  sweep(m, 2, sqrt(1:5), "/")
}
nothing <- walk(fifth)
farthest <- function(m) do.call(pmax, as.data.frame(m))
pocock <- quantile(farthest(abs(nothing)), 0.95)[[1]]
# O'Brien-Fleming: the bar at look k is last * sqrt(5 / k)
scaled <- sweep(abs(nothing), 2, sqrt(1:5 / 5), "*")
last <- quantile(farthest(scaled), 0.95)[[1]]
obf <- last * sqrt(5 / 1:5)
round(rbind(pocock = rep(pocock, 5), obrien_fleming = obf), 2)
```

                   [,1] [,2] [,3] [,4] [,5]
    pocock         2.41 2.41 2.41 2.41 2.41
    obrien_fleming 4.55 3.22 2.63 2.28 2.04

``` r
bars <- data.frame(look = rep(1:5, 2),
                   bar = c(rep(pocock, 5), obf),
                   plan = rep(c("Pocock", "O'Brien-Fleming"),
                              each = 5))
ggplot(bars, aes(look, bar, colour = plan, linetype = plan,
                 shape = plan)) +
  geom_hline(yintercept = 1.96, linetype = "dotted") +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  annotate("text", x = 1, y = 1.72, hjust = 0,
           label = "1.96, for one look only") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  ylim(1.6, 4.7) +
  labs(x = "Look", y = "Bar for the statistic",
       colour = NULL, linetype = NULL, shape = NULL)
```

{{% lectures/then %}}
Look 2 of 5: stop or go on?
{{% /lectures/then %}}

``` r
drift <- 4.3 / (17 * sqrt(2 / 250)) # expected statistic at end
set.seed(92)
works <- walk(matrix(rnorm(400000 * 5), ncol = 5) +
                drift / sqrt(5))
plans <- list(
  "One look, at the end" = c(Inf, Inf, Inf, Inf, 1.96),
  "Five looks at 1.96" = rep(1.96, 5),
  "Bonferroni" = rep(qnorm(1 - 0.05 / 10), 5),
  "Pocock" = rep(pocock, 5),
  "O'Brien-Fleming" = obf)
run <- function(bar) {
  over <- sweep(abs(works), 2, bar, ">")
  stop <- ifelse(rowSums(over) > 0,
                 max.col(over, ties.method = "first"), 5)
  end <- cbind(seq_along(stop), stop)
  list(stop = stop, win = over[end] & works[end] > 0,
       false = mean(rowSums(
         sweep(abs(nothing), 2, bar, ">")) > 0))
}
ran <- lapply(plans, run)
score <- data.frame(
  false = sapply(ran, function(r) 100 * r$false),
  found = sapply(ran, function(r) 100 * mean(r$win)),
  patients = sapply(ran, function(r) 100 * mean(r$stop) / 5))
round(score)
```

                         false found patients
    One look, at the end     5    81      100
    Five looks at 1.96      14    85       57
    Bonferroni               3    66       75
    Pocock                   5    72       70
    O'Brien-Fleming          5    80       80

{{% lectures/then %}}
Spending functions, and giving up early
{{% /lectures/then %}}
{{% /lectures/code %}}

## A winner stopped early looks too good

What do the trials that stopped for success
report?

<figure id="fig-early">
<img src="figures/fig-early-1.svg" alt="Two falling lines over five looks. Trials stopped at the first look report 10 mm Hg under Pocock's plan and 16 under O'Brien and Fleming's, against a true 4.3. Those ending at the fifth look report about the truth or a little less." loading="lazy">
<figcaption>Figure 4: Average effect reported by simulated trials that stopped for success at each look.</figcaption>
</figure>

Those that stop at Pocock's first look report 10 mm Hg on
average, more than twice the true 4.3. With few patients, only a lucky, large
difference clears the bar. O'Brien and Fleming's first bar is cleared by about 1
trial in 2,000, and those few report
nearly four times the truth. Published trials lean the same way: those stopped
early for benefit reported clearly larger effects than others on the same
questions.[^2]

{{% lectures/takeaway %}}

You may look. Fix the looks and their bars before the first one, and expect an
early winner to shrink.

{{% /lectures/takeaway %}}

"We also have a questionnaire," says the doctor. "Surely that is a different
problem."

{{% lectures/code %}}

``` r
reported <- function(plan) {
  r <- ran[[plan]]
  at <- cbind(seq_along(r$stop), r$stop)
  drop <- works[at] * 17 * sqrt(2 / (50 * r$stop)) # in mm Hg
  tapply(drop[r$win], r$stop[r$win], mean)
}
early_p <- reported("Pocock")
early_of <- reported("O'Brien-Fleming")
round(rbind(pocock = early_p, obrien_fleming = early_of), 1)
```

                      1   2   3   4   5
    pocock          9.9 6.9 5.6 4.8 4.2
    obrien_fleming 16.4 8.8 6.2 4.7 3.8

``` r
winners <- data.frame(
  look = rep(1:5, 2), drop = c(early_p, early_of),
  plan = rep(c("Pocock", "O'Brien-Fleming"), each = 5))
ggplot(winners, aes(look, drop, colour = plan, linetype = plan,
                    shape = plan)) +
  geom_hline(yintercept = 4.3, linetype = "dashed") +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  annotate("text", x = 1, y = 2.9, hjust = 0,
           label = "Truth, 4.3") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  ylim(0, 18) +
  labs(x = "Look at which the trial stopped",
       y = "Reported drop (mm Hg)",
       colour = NULL, linetype = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Hundreds of questions at once

The same problem, sideways. Some students who filled in forms online in 2021
answered 37 items on mood, worry, sleep and stress.[^3] We clean the answers
as in [You Cannot Weigh Sadness](/lectures/psychological-statistics/constructs/) and keep
3,188 students. Does each item differ between women and men, and does it go
with age? That is 74 questions.

One at a time, 25 of the 74 pass 0.05. Bonferroni keeps
10, because it guards against even one false find
among them all.

For leads to check later we can ask something gentler: of the things we call
finds, what share is false? Its expected value is the **false discovery rate**,
a cousin of "[of those we alarmed, how many were
sick?](/lectures/artificial-intelligence/evaluation/)"

Benjamini and Hochberg's rule holds it at 5%, for questions that are unrelated
or tend to move together.[^4] Sort the p-values. Draw a line
that rises evenly from near zero to 0.05 at the last one. Find the last p-value
on or under the line, and keep it with all before it. Try it on seven sleep
items.

{{% lectures/walkthrough id="2" %}}
Which of seven sleep items go with age?
<!--slot-->

1.  Sort the seven p-values, smallest first.

    0.0019, 0.0033, 0.012, 0.042,

    0.38, 0.53, 0.74

2.  The line at rank 1 is 0.05 / 7, at rank 2 twice that, and so on.

    0.007, 0.014, 0.021, 0.029,

    0.036, 0.043, 0.050

3.  Compare rank by rank. The first 3 p-values are under the line. The
    fourth, 0.042, is over 0.029, and so are the
    rest.

{{% lectures/result %}}

We keep 3 items. The plain 0.05 would keep 4,
Bonferroni's rule 2.

{{% /lectures/result %}}
{{% lectures/formula %}}

Keep the \(k\) smallest p-values, where \(k\) is the largest rank \(i\) with

$$p_{(i)} \le \frac{i}{m} \times 0.05$$

\(p_{(i)}\) is the p-value of rank \(i\) and \(m\) the number of questions.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
sleep <- sort(p_age[paste0("isi", 1:7)])
line <- 0.05 * 1:7 / 7
data.frame(rank = 1:7, p = signif(sleep, 2),
           line = signif(line, 2), under = sleep <= line)
```

         rank      p   line under
    isi6    1 0.0019 0.0071  TRUE
    isi5    2 0.0033 0.0140  TRUE
    isi3    3 0.0120 0.0210  TRUE
    isi2    4 0.0420 0.0290 FALSE
    isi1    5 0.3800 0.0360 FALSE
    isi4    6 0.5300 0.0430 FALSE
    isi7    7 0.7400 0.0500 FALSE

``` r
p.adjust(sleep, "BH") <= 0.05 # the same answer
```

     isi6  isi5  isi3  isi2  isi1  isi4  isi7 
     TRUE  TRUE  TRUE FALSE FALSE FALSE FALSE 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A find need not be large: the strongest of these correlations with age is
0.05. Over all 74 questions the rule keeps
20.

Which finds are false? Only a simulation can tell: we invent 200
questions, 20 with a real effect and 180 with none.

<figure id="fig-slant">
<img src="figures/fig-slant-1.svg" alt="Sorted p-values rising from left to right, with a straight line rising more slowly. The first 11 points are marked as kept. Circles, which are real effects, dominate on the left and crosses, which are nothing, on the right." loading="lazy">
<figcaption>Figure 5: A simulated study, picked as typical, its 20 smallest p-values. Kept: 11, of which 1 false.</figcaption>
</figure>

In <a href="#fig-slant" class="quarto-xref">Figure 5</a> some kept points sit above the line, which is allowed because a
later one is under it. Averaged over 10,000 such studies:

{{% lectures/table %}}
<div class="table-scroll">

| Rule               | Real found (of 20) | False finds | Share false |
|:-------------------|-------------------:|------------:|------------:|
| 0.05 each time     |               17.0 |         9.0 |       33.9% |
| Bonferroni         |                5.0 |         0.0 |        0.8% |
| Benjamini-Hochberg |               10.0 |         0.5 |        4.5% |

</div>
<!--slot-->
Simulated studies of 200 questions, 20 of them real.
{{% /lectures/table %}}

Bonferroni almost never errs, and misses three real effects in four. The slanted
line's 5% is an average over studies. It does not point at the false find in
yours.

{{% lectures/deeper %}}
Why the slanted line keeps its promise
<!--slot-->

Let \(m\) questions include \(m_0\) with nothing there. Let \(R\) be the number
we call finds and \(V\) the number of those that are false.

$$\text{FDR} = E\!\left[\frac{V}{\max(R, 1)}\right]$$

Compare the **family-wise error rate**, <span class="lc-nowrap">\(P(V \ge 1)\),</span> which Bonferroni, Holm
([When the Bell Curve Breaks](/lectures/biostatistics/nonpar-meandiff/)) and
Tukey ([Do the Sick Differ?](/lectures/biostatistics/par-meandiff/)) hold down.

**Proof for independent tests**, with a target <span class="lc-nowrap">\(q\).</span> A p-value with nothing
there is uniform, so <span class="lc-nowrap">\(P(p_j \le c) = c\).</span> Take one such question <span class="lc-nowrap">\(j\).</span> The rule
finds \(R = k\) things and \(j\) among them when <span class="lc-nowrap">\(p_j \le qk/m\).</span> Now set
\(p_j\) to 0 and apply the rule again, calling the number of finds <span class="lc-nowrap">\(R_j\).</span> A
p-value that was already kept can shrink without changing the number kept. So
the event "\(p_j \le qk/m\) and \(R = k\)" is the event
"\(p_j \le qk/m\) and \(R_j = k\)". And \(R_j\) does not depend on <span class="lc-nowrap">\(p_j\).</span>
Independence then gives

$$P\!\left(p_j \le \tfrac{qk}{m},\, R = k\right)
= \frac{qk}{m}\, P(R_j = k)$$

Each such find adds \(1/k\) to the share. Summing over <span class="lc-nowrap">\(k\),</span>

$$\sum_k \frac{1}{k} \cdot \frac{qk}{m}\, P(R_j = k) = \frac{q}{m}$$

and over the \(m_0\) empty questions, <span class="lc-nowrap">\(\text{FDR} = q\, m_0 / m\).</span> In our
simulation that is 0.05 × 180 / 200 = 0.045, and we saw
0.045.

**Related tests.** The rule still holds under a kind of positive dependence,
which is often assumed for questionnaire items, though we have not proven it
for ours. Under any dependence at all, divide \(q\) by
<span class="lc-nowrap">\(1 + \tfrac12 + \dots + \tfrac1m\).</span> This is the Benjamini-Yekutieli rule, much
stricter.

**Relatives.** The "BH-adjusted p-value" from `p.adjust()` is the smallest \(q\)
at which that question would be kept. Storey's **q-value** also estimates the
share \(m_0/m\) from the p-values and gains power when many effects are real.
For trials with ranked aims there are other tools. **Gatekeeping** tests the
second aim only if the first one succeeds; in a fixed order each may then use
the full 5%. **Closed testing** is the general idea behind it and behind Holm:
reject a hypothesis only if every bundle of hypotheses that contains it is also
rejected, each tested at 5%.

{{% lectures/code %}}

``` r
c(divide_by = sum(1 / seq_along(p)),
  finds = sum(p.adjust(p, "BY") <= 0.05))
```

    divide_by     finds 
     4.888022 14.000000 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

"Does the treatment work in women?" asks the doctor. "In the old?"

{{% lectures/code %}}

``` r
mind <- read.csv("../../data/mind.csv")
# seven stress items are stored reversed, see "You Cannot Weigh Sadness"
pressed <- mind[paste0("pss", 1:14)]
turned <- c(4, 5, 6, 7, 9, 10, 13)
pressed[turned] <- 6 - pressed[turned]
same_button <- apply(pressed, 1,
                     function(x) length(unique(x)) == 1)
too_fast <- mind$phq_sec < 1 | mind$pss_sec < 1
mind <- mind[mind$age >= 18 & mind$age <= 60 &
               !same_button & !too_fast, ]
items <- c(paste0("phq", 1:9), paste0("gad", 1:7),
           paste0("isi", 1:7), paste0("pss", 1:14))
p_sex <- sapply(items, function(i)
  t.test(mind[[i]] ~ mind$sex)$p.value)
p_age <- sapply(items, function(i)
  cor.test(mind[[i]], mind$age)$p.value)
p <- c(p_sex, p_age)
c(students = nrow(mind), questions = length(p),
  below_0.05 = sum(p < 0.05),
  bonferroni = sum(p < 0.05 / length(p)),
  false_discovery = sum(p.adjust(p, "BH") <= 0.05))
```

           students       questions      below_0.05      bonferroni false_discovery 
               3188              74              25              10              20 

{{% lectures/then %}}
Which of seven sleep items go with age?
{{% /lectures/then %}}

``` r
real <- rep(c(TRUE, FALSE), c(20, 180))
ask <- function() 2 * pnorm(-abs(rnorm(200, mean = 3 * real)))
rules <- function(p) list(
  "0.05 each time" = p < 0.05,
  "Bonferroni" = p < 0.05 / 200,
  "Benjamini-Hochberg" = p.adjust(p, "BH") <= 0.05)
set.seed(94)
many <- replicate(10000, sapply(rules(ask()), function(found) c(
  real = sum(found & real), false = sum(found & !real),
  share = sum(found & !real) / max(sum(found), 1))))
average <- apply(many, 1:2, mean)
round(average, 3)
```

          0.05 each time Bonferroni Benjamini-Hochberg
    real          17.014      5.044             10.012
    false          8.991      0.045              0.534
    share          0.339      0.008              0.045

``` r
o <- order(one)[1:20]
ranked <- data.frame(rank = 1:20, p = one[o],
  truth = ifelse(real[o], "Real effect", "Nothing there"))
ggplot(ranked, aes(rank, p)) +
  annotate("rect", xmin = 0.3, xmax = sum(found) + 0.5,
           ymin = -Inf, ymax = Inf, fill = "#0f7981",
           alpha = 0.1) +
  geom_abline(slope = 0.05 / 200, intercept = 0) +
  geom_point(aes(shape = truth, colour = truth), size = 2.6,
             stroke = 1.1) +
  annotate("text", x = 1, y = max(ranked$p), hjust = 0,
           label = "Kept") +
  scale_shape_manual(values = c(4, 16)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  labs(x = "Rank", y = "p-value", shape = NULL, colour = NULL)
```

{{% lectures/then %}}
Why the slanted line keeps its promise
{{% /lectures/then %}}
{{% /lectures/code %}}

## One birth sign gets nothing from aspirin

In ISIS-2, a real trial in heart attack that we met when
[planning our own](/lectures/statistics/design/), aspirin lowered deaths from
heart and blood vessels within five weeks from about
11.8 to
9.4 per 100. Its
investigators then split the patients by star sign. For Gemini and Libra, aspirin
looked slightly worse than the dummy, by a margin that meant nothing. One of
them later held it up as a warning.[^5]

We redo the joke in a simulation, with aspirin equally good under every sign.

<figure id="fig-signs">
<img src="figures/fig-signs-1.svg" alt="Twelve horizontal intervals, one for each star sign, of deaths prevented per 100 patients. They scatter around the true 2.5. Two of the points lie at or below zero and many intervals include zero." loading="lazy">
<figcaption>Figure 6: A simulated trial, picked to have two signs at or below zero. The true effect is the same for all (dashed). Bars: 95% confidence intervals.</figcaption>
</figure>

In <a href="#fig-signs" class="quarto-xref">Figure 6</a> chance sorts good signs from bad. Huge as the
trial is, at least one sign shows no benefit in 58
of 100 such simulations. Split a trial that
finds its effect 8 times in 10 the same way, and at least one group shows none about
94 times in 100.

"Does it work in this slice?" is the wrong question. The useful one is "does the
effect *differ* between the groups?", called an **interaction**.

{{% lectures/walkthrough id="3" %}}
It works in men and not in women?
<!--slot-->

1.  In an invented blood pressure trial the drop is 5.0 mm Hg in men (standard
    error 1.9) and 2.9 in women, a third of the patients (2.6). Against zero, p is
    0.008 and 0.26.

2.  The difference between the drops, in mm Hg:

    5.0 − 2.9 = 2.1

3.  Its standard error, larger than either:

    √(1.9² + 2.6²) = 3.22

4.  The statistic for the difference:

    2.1 / 3.22 = 0.65

{{% lectures/result %}}

p = 0.51. Plausible values of the difference run
from −4.2 to 8.4 mm Hg.
We cannot say that the drug acts differently, or that it acts the same.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$z = \frac{d_1 - d_2}{\sqrt{SE_1^2 + SE_2^2}}$$

\(d_1\) and \(d_2\) are the effects in two separate groups, \(SE_1\) and
\(SE_2\) their standard errors.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
effect <- c(men = 5.0, women = 2.9) # drop in mm Hg
se <- c(men = 1.9, women = 2.6)
round(2 * pnorm(-effect / se), 3) # each against zero
```

      men women 
    0.008 0.265 

``` r
gap <- effect[[1]] - effect[[2]]
se_gap <- sqrt(sum(se^2))
c(gap = gap, se = se_gap, p = 2 * pnorm(-gap / se_gap))
```

          gap        se         p 
    2.1000000 3.2202484 0.5143214 

``` r
gap + c(-1.96, 1.96) * se_gap
```

    [1] -4.211687  8.411687

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The women were fewer, so their estimate was vaguer. A flat slice is a poor
reason to withhold a treatment from anybody.

{{% lectures/takeaway %}}

"It works in one group and not in the other" needs a test of the difference.

{{% /lectures/takeaway %}}

Name a few subgroups before the trial, with the direction you expect, and doubt
those that turn up later.[^6] A real difference also takes
[far more patients](/lectures/statistics/power/) to catch than the effect itself.

{{% lectures/deeper %}}
One test for twelve groups
<!--slot-->

With many groups, test them together. Give each estimate \(d_i\) the weight
<span class="lc-nowrap">\(w_i = 1/SE_i^2\),</span> let \(\bar d\) be the weighted mean, and compute

$$Q = \sum_{i=1}^{12} w_i (d_i - \bar{d})^2$$

If the true effect is the same in all, \(Q\) follows roughly a chi-squared
distribution with 11 degrees of freedom. Compare it with the tempting shortcut:
pick the best and the worst sign after seeing them, and test those two.

The joint test raises a false alarm about as often as it promises. The shortcut
finds a "difference" between best and worst in
72 trials of 100, where there is none. In a
regression the same question is a test of the interaction terms, all at once
([Predicting Yes or No](/lectures/biostatistics/glm/) fits such models).

{{% lectures/code %}}

``` r
set.seed(96)
both <- replicate(10000, {
  s <- by_sign()
  d <- s[, 1] - s[, 2]
  v <- s[, 1] * (1 - s[, 1]) / each[[1]] +
    s[, 2] * (1 - s[, 2]) / each[[2]]
  Q <- sum((d - weighted.mean(d, 1 / v))^2 / v)
  hi <- which.max(d); lo <- which.min(d)
  far <- (d[hi] - d[lo]) / sqrt(v[hi] + v[lo])
  c(all_twelve = pchisq(Q, 11, lower.tail = FALSE) < 0.05,
    best_against_worst = 2 * pnorm(-far) < 0.05)
})
rowMeans(both)
```

            all_twelve best_against_worst 
                0.0497             0.7172 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
isis <- read.csv("../../data/isis2.csv")
given <- isis$aspirin == 1
patients <- tapply(isis$patients, given, sum) # without, with
deaths <- tapply(isis$deaths, given, sum)
each <- round(patients / 12) # patients per sign and arm
by_sign <- function() {
  without <- rbinom(12, each[[1]], deaths[[1]] / patients[[1]])
  with <- rbinom(12, each[[2]], deaths[[2]] / patients[[2]])
  cbind(without = without / each[[1]], with = with / each[[2]])
}
set.seed(95)
again <- replicate(20000, {
  s <- by_sign()
  sum(s[, "without"] <= s[, "with"]) # signs with no benefit
})
mean(again > 0)
```

    [1] 0.58315

``` r
signs <- c("Aries", "Taurus", "Gemini", "Cancer", "Leo", "Virgo",
           "Libra", "Scorpio", "Sagittarius", "Capricorn",
           "Aquarius", "Pisces")
slices <- data.frame(sign = factor(signs, levels = rev(signs)),
                     gain, low = gain - half, high = gain + half)
ggplot(slices, aes(gain, sign)) +
  geom_vline(xintercept = 0) +
  geom_vline(xintercept = truth, linetype = "dashed") +
  geom_pointrange(aes(xmin = low, xmax = high),
                  colour = "#0f7981") +
  labs(x = "Deaths prevented per 100 patients", y = NULL)
```

{{% lectures/then %}}
It works in men and not in women?
{{% /lectures/then %}}
{{% lectures/then %}}
One test for twelve groups
{{% /lectures/then %}}
{{% /lectures/code %}}

## When to leave the bar where it is

Experts do not fully agree. One question, named before the data, is tested at 5%
as it is. Several tests that feed one decision, such as "recommend the drug if
any of four outcomes improves", need adjusting, as Bender and Lange argue.
Rothman held that for observations of nature, leaving p-values alone leads to
fewer errors and saves real leads.[^7] A middle way is to call a search exploratory and show all of
it.

No rule repairs a look or a question that nobody reports.
[Would It Happen Again?](/lectures/psychological-statistics/replication/) follows that
trail.

## What we tell the doctor

How often may we look before luck finds us? As often as the plan says, if each
look has its bar, or its share of the 5%, fixed beforehand, and the timing does
not follow the results. Twenty unplanned looks at 1.96 turn a false alarm rate
of 5 in 100 into about 25.

The statistician writes half a page: five looks with O'Brien and Fleming's bars,
for a committee's eyes; sex and age as the only subgroups; all else
exploratory.

"And under statistical methods," says the doctor, "one test for every outcome?"
We have asked one question at a time, with a test for each. Are they really so
many tests? [One Model Underneath](/lectures/statistics/linear-model/) takes that
up.

[^1]: Armitage, P., McPherson, C. K., & Rowe, B. C. (1969). Repeated
    significance tests on accumulating data. *Journal of the Royal Statistical
    Society. Series A*, 132(2), 235. <https://doi.org/10.2307/2343787>.
    Pocock, S. J. (1977). Group sequential methods in the design and analysis of
    clinical trials. *Biometrika*, 64(2), 191-199.
    <https://doi.org/10.1093/biomet/64.2.191>. O'Brien, P. C., & Fleming, T. R.
    (1979). A multiple testing procedure for clinical trials. *Biometrics*,
    35(3), 549. <https://doi.org/10.2307/2530245>. DeMets, D. L., & Lan, K. K. G.
    (1994). Interim analysis: the alpha spending function approach. *Statistics
    in Medicine*, 13(13-14), 1341-1352.
    <https://doi.org/10.1002/sim.4780131308>. For methods that may look at any
    time: Ramdas, A., and others (2023). Game-theoretic statistics and safe
    anytime-valid inference. *Statistical Science*, 38(4), 576-601.
    <https://doi.org/10.1214/23-STS894>

[^2]: Bassler, D., and others (2010). Stopping randomized trials early for
    benefit and estimation of treatment effects. *JAMA*, 303(12), 1180-1187.
    <https://doi.org/10.1001/jama.2010.310>. Relative risks in the stopped
    trials were on average 0.71 times those of the others.

[^3]: Su, Z. (2023). Data from: Temporal dynamics in psychological
    assessments. Zenodo, CC BY 4.0. <https://doi.org/10.5281/zenodo.10423537>

[^4]: Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery
    rate. *Journal of the Royal Statistical Society Series B*, 57(1), 289-300.
    <https://doi.org/10.1111/j.2517-6161.1995.tb02031.x>. For related tests:
    Benjamini, Y., & Yekutieli, D. (2001). *The Annals of Statistics*, 29(4),
    1165-1188. <https://doi.org/10.1214/aos/1013699998>

[^5]: Sleight, P. (2000). Subgroup analyses in clinical trials: fun to look
    at, but don't believe them! *Current Controlled Trials in Cardiovascular
    Medicine*, 1(1), 25-27. <https://doi.org/10.1186/cvm-1-1-025>. The trial:
    ISIS-2 Collaborative Group (1988). *The Lancet*, 332(8607), 349-360.
    <https://doi.org/10.1016/S0140-6736(88)92833-4>

[^6]: Rothwell, P. M. (2005). Subgroup analysis in randomised controlled
    trials: importance, indications, and interpretation. *The Lancet*,
    365(9454), 176-186. <https://doi.org/10.1016/S0140-6736(05)17709-5>

[^7]: Bender, R., & Lange, S. (2001). Adjusting for multiple testing: when and
    how? *Journal of Clinical Epidemiology*, 54(4), 343-349.
    <https://doi.org/10.1016/S0895-4356(00)00314-0>. Rothman, K. J. (1990). No
    adjustments are needed for multiple comparisons. *Epidemiology*, 1(1),
    43-46. <https://doi.org/10.1097/00001648-199001000-00010>
