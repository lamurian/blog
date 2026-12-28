---
title: Can the Model Fake Our Data?
description: >-
  A model that fits can invent data. If its inventions look nothing like the
  record, we learn what it gets wrong. Then we test the program itself, with
  data whose truth we made up.
date: 2022-11-05T00:00:00.000Z
weight: 80
tags:
  - probability-theory
  - uncertainty
  - epidemiology
  - r
math: true
aliases:
  - /lectures/bayes/checking/
  - /lectures/bayes/checking/slide/
params:
  kind: lecture
---


The models have grown.
[Borrowing, Done Properly](/lectures/bayesian-statistics/hierarchies/) gave every health centre
a level of its own. "I follow a little less each time," says the doctor. "Would
you notice if the thing were nonsense?"

**The statistician** does not defend it. "Ask it to invent an epidemic."

We have a real one to set beside it: measles in Hagelloch, a German village, in
1861. The record lists 188 children, and for nearly every one the likely source
of the infection. So we can count how many others each child infected. The
sources were worked out long afterwards, so every count is a
reconstruction.[^1]

126 children infected nobody. One child infected
30.

{{% lectures/code %}}

``` r
measles <- read.csv("../../data/measles.csv")
# how many others each child is the likely source of
measles$infected <- tabulate(measles$infector,
                             nbins = nrow(measles))
measles$class <- factor(measles$class,
  levels = c("preschool", "first", "second"))
y <- split(measles$infected, measles$class)
record <- unlist(y, use.names = FALSE)
c(children = length(record), infections = sum(record),
  nobody = sum(record == 0), most = max(record))
```

      children infections     nobody       most 
           188        184        126         30 

{{% /lectures/code %}}

## A model can write its own record

A model is a recipe for making data. So far we ran it backwards, from the record
to what we should believe. Run forwards, it takes a plausible value of each
unknown and hands every child a count by chance: a village that never existed.

Start with the simplest recipe for counts, the **Poisson** distribution: what
many small, separate chances produce. Its one knob is the average number that a
sick child infects. Each school class gets its own.

The **posterior**, what to believe about an average after seeing the data, comes
from a [grid](/lectures/bayesian-statistics/computation/). Now invent.

{{% lectures/walkthrough id="1" %}}
How does the model invent one first class?
<!--slot-->

1.  Draw one average for the first class from the posterior. It came out as

    2.80

2.  Give each of the 30 children a count by Poisson luck. Sorted,

    0 1 1 1 1 1 2 2 2 2 2 2 3 3 3 3 3 3 3 3 3 3 4 4 4 4 4 5 5 5

3.  Note how many infected nobody, and the most that one child infected.

    1 and 5

4.  In the real first class they are

    7 and 30

{{% lectures/result %}}

No child here is like the busiest one in Hagelloch. One invention could be bad
luck, so we make thousands.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
set.seed(3)
average <- exp(sample(log_mu, 1, prob = pois$first))
invented <- rpois(length(y$first), average)
c(average = round(average, 2), nobody = sum(invented == 0),
  most = max(invented))
```

    average  nobody    most 
        2.8     1.0     5.0 

``` r
sort(invented)
```

     [1] 0 1 1 1 1 1 2 2 2 2 2 2 3 3 3 3 3 3 3 3 3 3 4 4 4 4 4 5 5 5

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A fresh average each time carries our doubt about it into the inventions, which
form the **posterior predictive** distribution: data the model
expects, having seen ours.

Can you tell the invented from the real? In <a href="#fig-lineup" class="quarto-xref">Figure 1</a> one panel is the record.
The other five were written by the Poisson model.

<figure id="fig-lineup">
<img src="figures/fig-lineup-1.svg" alt="Six bar charts labelled A to F, each of 188 children. In five the bar at zero is near 90, the counts die out by about ten, and the triangle stands below ten. In panel D the bar at zero is far taller, 126, and the triangle stands alone at 30." loading="lazy">
<figcaption>Figure 1: One of these six epidemics is real. Bars: children by how many others they infected. Triangle: the busiest child.</figcaption>
</figure>

You found it at once: it is D. No invented village has so many children
who infected nobody, or one child so far from the rest.

{{% lectures/keynumber %}}
15
<!--slot-->

is the most that any child infected in 10,000 villages
invented by the Poisson model. In the record one child infected 30.

{{% /lectures/keynumber %}}

The trouble is the kind of luck we chose.

{{% lectures/deeper %}}
The fake data, written out
<!--slot-->

With \(y\) the record, \(y^{\text{rep}}\) an invented one and \(\theta\) the
unknowns, the posterior predictive distribution is

$$p(y^{\text{rep}} \mid y) =$$

$$\int p(y^{\text{rep}} \mid \theta)\, p(\theta \mid y)\, d\theta$$

Drawing does the integral: take \(\theta\) from the posterior, then
\(y^{\text{rep}}\) from the model with that <span class="lc-nowrap">\(\theta\).</span>

For child \(i\) of class \(c\) the two models and their priors are

$$y_i \sim \text{Poisson}(\mu_c)$$

$$y_i \sim \text{NegBin}(\mu_c,\, k_c)$$

$$\log \mu_c \sim N(0,\, 1)$$

$$\log k_c \sim N(0,\, 1.5^2)$$

With a fitted `brms` model, `posterior_predict()` does both steps, and
`pp_check()` draws the record among the inventions, for instance with
`type = "stat"` and `stat = "max"`. Gabry and colleagues set out such pictures
as one part of a working routine.[^2]

This is the prior predictive check of
[Where Beliefs Come From](/lectures/bayesian-statistics/priors/), run after the data. There
the unknowns come from the prior, and the question is whether the prior is
sensible. Here they come from the posterior.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
log_mu <- seq(-4, 3, 0.01) # grid for the log of the average
# Poisson: the posterior on the grid, prior N(0, width) on it
fit_pois <- function(y, at = log_mu, width = 1) {
  h <- sum(y) * at - length(y) * exp(at) +
    dnorm(at, 0, width, log = TRUE)
  p <- exp(h - max(h))
  p / sum(p)
}
pois <- lapply(y, fit_pois)
sapply(pois, function(p) round(sum(p * exp(log_mu)), 2))
```

    preschool     first    second 
         0.39      2.87      0.93 

{{% lectures/then %}}
How does the model invent one first class?
{{% /lectures/then %}}

``` r
# R invented villages; one row each, classes in order
invent_pois <- function(R) {
  do.call(cbind, lapply(names(y), function(cl) {
    mu <- exp(sample(log_mu, R, TRUE, pois[[cl]]))
    matrix(rpois(R * length(y[[cl]]), mu), R)
  }))
}
set.seed(1)
fake_pois <- invent_pois(10000)
dim(fake_pois)
```

    [1] 10000   188

``` r
library(ggplot2)
panels <- do.call(rbind, lapply(1:6, function(i) {
  data.frame(panel = LETTERS[i], others = 0:30,
             children = tabulate(shown[i, ] + 1, nbins = 31))
}))
busiest <- data.frame(panel = LETTERS[1:6],
                      others = apply(shown, 1, max))
ggplot(panels, aes(others, children)) +
  geom_col(fill = "#0f7981", width = 0.8) +
  geom_point(data = busiest, aes(y = 14), shape = 25, size = 3,
             fill = "#8a4b00", colour = "#8a4b00") +
  facet_wrap(~panel, ncol = 2) +
  labs(x = "Others one child infected", y = "Children")
```

{{% /lectures/code %}}

## Ask about what the model was not told

[Yes, No, How Many](/lectures/bayesian-statistics/outcomes/) gave counts a second knob,
**k**, for how unequal the children are. That model is the **negative
binomial**. A small k means that most children infect nobody and a few infect
many. Again each class gets its own.

A record holds 188 numbers. So we pick a few **features** and compute each on
every invented record, choosing them for what the model is for: how often a child
infects nobody, how large one share can be, how much children differ. That spread
is the **standard deviation**, a typical distance from the average.

<figure id="fig-features">
<img src="figures/fig-features-1.svg" alt="Four panels of two overlapping histograms. Children who infected nobody: the Poisson heaps around 90, well left of the record at 126, the negative binomial around the record. Most by one child: the Poisson is a narrow heap below 16, the negative binomial is wide and reaches past the record at 30. Spread: the same picture, the record at 2.6 far right of the Poisson. Infections in all: both heaps sit on the record at 184." loading="lazy">
<figcaption>Figure 2: Four features of 10,000 invented villages per model, and of the record (dashed line). A few negative binomial villages lie beyond the frame.</figcaption>
</figure>

In <a href="#fig-features" class="quarto-xref">Figure 2</a> the Poisson villages have 75 to 105 children
who infect nobody, where the record has 126. The negative binomial
ones have 109 to 141. Their busiest child infects
8 to 38, and in 6 villages of
100 some child reaches 30. Each range holds 95 of 100 villages.

In the last panel both models invent about the right number of infections, even
the Poisson. That is no achievement: each was fitted to the average. A feature
that the fit was bound to get right proves little.

{{% lectures/takeaway %}}

Test a model on features it was not fitted to, chosen for what you want to use it
for.

{{% /lectures/takeaway %}}

Look class by class too: a whole can fit while its parts do not. In the second
class 49 children infected nobody. The Poisson
expects 17 to 37,
the negative binomial
37 to 57.
So the second knob passes. Is it finished?

{{% lectures/code %}}

``` r
log_k <- seq(-6, 5, 0.02) # grid for the log of k
# negative binomial: the posterior on a grid of two unknowns
fit_nb <- function(y, m = log_mu, s = log_k) {
  g <- expand.grid(m = m, s = s)
  mu <- exp(g$m)
  k <- exp(g$s)
  # the part of the likelihood that depends on k alone
  alone <- sapply(exp(s), function(k) {
    sum(lgamma(y + k) - lgamma(k))
  })
  h <- rep(alone, each = length(m)) +
    length(y) * k * log(k / (k + mu)) +
    sum(y) * log(mu / (k + mu)) +
    dnorm(g$m, 0, 1, log = TRUE) +
    dnorm(g$s, 0, 1.5, log = TRUE)
  p <- exp(h - max(h))
  data.frame(g, p = p / sum(p))
}
nb <- lapply(y, fit_nb)
invent_nb <- function(R) {
  do.call(cbind, lapply(names(y), function(cl) {
    g <- nb[[cl]]
    i <- sample(nrow(g), R, TRUE, g$p)
    matrix(rnbinom(R * length(y[[cl]]), size = exp(g$s[i]),
                   mu = exp(g$m[i])), R)
  }))
}
set.seed(2)
fake_nb <- invent_nb(10000)
```

``` r
features <- function(m) {
  data.frame(nobody = rowSums(m == 0), most = apply(m, 1, max),
             spread = apply(m, 1, sd), total = rowSums(m))
}
seen <- features(rbind(record))
f_pois <- features(fake_pois)
f_nb <- features(fake_nb)
round(seen, 2)
```

           nobody most spread total
    record    126   30   2.63   184

``` r
round(sapply(f_pois, quantile, c(0.025, 0.5, 0.975)), 2)
```

          nobody most spread total
    2.5%      75    5   1.06   148
    50%       90    7   1.30   183
    97.5%    105   10   1.60   223

``` r
round(sapply(f_nb, quantile, c(0.025, 0.5, 0.975)), 2)
```

          nobody most spread total
    2.5%     109    8   1.38   119
    50%      126   15   2.20   185
    97.5%    141   38   4.03   288

``` r
names4 <- c(nobody = "Infected nobody",
            most = "Most by one child",
            spread = "Standard deviation",
            total = "Infections in all")
wide <- c(nobody = 2, most = 1, spread = 0.2, total = 8)
frame <- c(nobody = Inf, most = 40, spread = 8, total = 360)
models <- c("Poisson", "Negative binomial")
heaps <- do.call(rbind, lapply(names(names4), function(f) {
  do.call(rbind, Map(function(x, model) {
    x <- x[[f]][x[[f]] <= frame[f]]
    n <- table(floor(x / wide[f] + 1e-9))
    left <- (as.numeric(names(n))) * wide[f]
    # whole numbers sit in the middle of their bar
    if (f != "spread") left <- left - 0.5
    data.frame(f = f, model = model, left = left,
               right = left + wide[f],
               share = as.vector(n) / 100)
  }, list(f_pois, f_nb), models))
}))
heaps$panel <- factor(names4[heaps$f], names4)
heaps$model <- factor(heaps$model, models)
lines <- data.frame(panel = factor(names4, names4),
                    at = unlist(seen[names(names4)]))
ggplot(heaps) +
  geom_rect(aes(xmin = left, xmax = right, ymin = 0,
                ymax = share, fill = model, colour = model),
            alpha = 0.5) +
  geom_vline(data = lines, aes(xintercept = at),
             linetype = "dashed", linewidth = 0.9) +
  facet_wrap(~panel, ncol = 2, scales = "free") +
  scale_x_continuous(n.breaks = 4) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981")) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  labs(x = NULL, y = "Of 100 invented villages", fill = NULL,
       colour = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## The better model still misses something

The first class is the hard one. <a href="#fig-miss" class="quarto-xref">Figure 3</a> sorts its 30 children
by how many they infected.

<figure id="fig-miss">
<img src="figures/fig-miss-1.svg" alt="Six groups, from none infected to 30 or more. For 0 the cross, 7, is near the dot. For 1 or 2 and 3 or 4 the crosses, 11 and 10, lie above the dots. For 5 to 9 the cross is at 1 while the dot is near 5, and for 10 to 29 the cross is at 0 and the dot near 2." loading="lazy">
<figcaption>Figure 3: First class: the record (crosses), and the average (dot) and 95% range (line) of the negative binomial’s invented classes.</figcaption>
</figure>

To reach the one child with 30, the model sets k low. That also
promises several children with 5, 10 or 20, and Hagelloch's first class has
hardly any. The model expects
22 in 100 first-class children to infect five
or more, as the Stan fit in [Yes, No, How Many](/lectures/bayesian-statistics/outcomes/) also
found, and in the record 2 of 30 did.

How surprised should we be? Count how often the model invents something at least
as far off.

{{% lectures/walkthrough id="2" %}}
How often does the model give so few children with five or more?
<!--slot-->

1.  Take 20 invented first classes. In each, count the children who infected five
    or more.

    7 3 6 9 8 9 3 7 3 12 6 5 5 2 5 6 7 6 4 6

2.  The record has 2. Count the inventions with
    2 or fewer.

    1 of 20

3.  Twenty are few, so take all 10,000.

    6 in 100

{{% lectures/result %}}

If first-class children were as the model says, a class with
2 or fewer such children would turn up about
6 times in 100.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
twenty <- five[1:20]
twenty
```

     [1]  7  3  6  9  8  9  3  7  3 12  6  5  5  2  5  6  7  6  4  6

``` r
sum(twenty <= sum(y$first >= 5))
```

    [1] 1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That share is a **posterior predictive p-value**, a chance for data given the
model and what it learned. It is not the chance that the model is right.

We found this feature in the record itself. Had we asked for children
with 5 to 29, the share would have been
2
in 100. A window chosen with the data in view can be tuned to look strange, so
treat the miss as a lead.

One miss needs no p-value. With 188 children, at most
187 can have caught measles from another child. In
48 of 100 negative binomial villages,
more do. Each count is drawn on its own, as if the supply of children never ran
out, and neither knob can mend that.

{{% lectures/code %}}

``` r
first <- fake_nb[, length(y$preschool) + seq_along(y$first)]
cuts <- c(-1, 0, 2, 4, 9, 29, Inf)
groups <- c("0", "1 or 2", "3 or 4", "5 to 9", "10 to 29",
            "30 or more")
grouped <- function(x) table(cut(x, cuts, groups))
have <- grouped(y$first)
expect <- apply(first, 1, grouped)
round(rbind(record = have, model = rowMeans(expect)), 1)
```

             0 1 or 2 3 or 4 5 to 9 10 to 29 30 or more
    record 7.0   11.0     10    1.0      0.0          1
    model  8.9    9.6      5    4.8      1.7          0

``` r
five <- rowSums(first >= 5)
c(record = sum(y$first >= 5), model = mean(five))
```

    record  model 
    2.0000 6.5101 

``` r
miss <- data.frame(
  group = factor(groups, rev(groups)),
  model = rowMeans(expect),
  low = apply(expect, 1, quantile, 0.025),
  high = apply(expect, 1, quantile, 0.975),
  record = as.vector(have))
ggplot(miss, aes(y = group)) +
  geom_linerange(aes(xmin = low, xmax = high),
                 colour = "#0f7981", linewidth = 1) +
  geom_point(aes(x = model), colour = "#0f7981", size = 3) +
  geom_point(aes(x = record), shape = 4, size = 4, stroke = 1.2) +
  labs(x = "Children, of 30", y = "Others infected")
```

{{% lectures/then %}}
How often does the model give so few children with five or more?
{{% /lectures/then %}}
{{% /lectures/code %}}

## A p-value with a soft spot

An ordinary p-value compares the data with a model fixed beforehand. Ours
compares the record with a model that has already learned from it. The data are
used twice.

So the usual reading fails. We **simulated** 1,000 classes from the
model itself, with an average and a k of our choice, and checked each. When the
model is true, an ordinary p-value lands below 0.05 or above 0.95 in 10 classes of
100. Ours did so in at most 5 of 1,000, for any
of four features. The fit follows the data wherever they go.

{{% lectures/deeper %}}
How soft is it? A test with a truth we set
<!--slot-->

Each simulated class has 30 children, average 3 and k 0.8. We
fit it, invent 1,000 new classes from its posterior, and note the share
above the observed value, counting ties half. The four features are the average,
the children who infected nobody, the most by one child and the spread.

<figure id="fig-soft">
<img src="figures/fig-soft-1.svg" alt="Four histograms of p-values between 0 and 1. For the average they pile up tightly around one half. For the children who infected nobody, the most and the spread they are also heaped away from the ends, less sharply." loading="lazy">
<figcaption>Figure 4: Posterior predictive p-values for 1,000 simulated classes from the model itself. A usual p-value would give flat bars at the dashed line.</figcaption>
</figure>

In <a href="#fig-soft" class="quarto-xref">Figure 4</a> all four pile up away from the ends, the average most tightly.

Meng studied this: a test at level \(\alpha\) built on such a p-value often errs
less than \(\alpha\) of the time, and never more than <span class="lc-nowrap">\(2\alpha\),</span> when unknowns
and data are both drawn anew.[^3] So a small value is telling. A middling one
is weak praise.

{{% lectures/code %}}

``` r
soft <- data.frame(p = as.vector(ps),
                   f = factor(rep(names(four), each = 1000),
                              names(four),
                              c("Average", "Infected nobody",
                                "Most by one child", "Spread")))
ggplot(soft, aes(p)) +
  geom_histogram(breaks = seq(0, 1, 0.05), fill = "#0f7981") +
  geom_hline(yintercept = 50, linetype = "dashed") +
  facet_wrap(~f, ncol = 2, scales = "free_y") +
  scale_x_continuous(breaks = c(0, 0.5, 1)) +
  labs(x = "p-value", y = "Simulated classes")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
four <- list(Average = mean, Nobody = function(x) sum(x == 0),
             Most = max, Spread = sd)
one_p <- function() {
  data <- rnbinom(30, size = 0.8, mu = 3)
  g <- fit_nb(data, seq(-3, 4, 0.05), seq(-5, 5, 0.1))
  i <- sample(nrow(g), 1000, TRUE, g$p)
  new <- matrix(rnbinom(30 * 1000, size = exp(g$s[i]),
                        mu = exp(g$m[i])), 1000)
  sapply(four, function(f) {
    x <- apply(new, 1, f)
    mean(x > f(data)) + mean(x == f(data)) / 2
  })
}
set.seed(4)
ps <- t(replicate(1000, one_p()))
extreme <- colMeans(ps < 0.05 | ps > 0.95)
round(100 * extreme, 1)
```

    Average  Nobody    Most  Spread 
        0.0     0.0     0.5     0.0 

{{% lectures/then %}}
How soft is it? A test with a truth we set
{{% /lectures/then %}}
{{% /lectures/code %}}

## A check has failed. Now what?

First, go back to the record. The busiest child, 7 years old and in the
first class, fell ill when only
5
children had shown symptoms before. Nearly all the others in the record had yet to
fall ill.

Without this child the first class averages 2.0, with a
**variance**, the standard deviation squared, of 2.5. A Poisson
wants the two equal, and here they are close. The typical k of the class climbs
from 0.9 to 3.8: its low value rests on one child. We keep
the child in, since nobody has shown that the count is wrong.

Second, ask what the model is for. For the average of a class it may well do.
For the chance that the next case infects ten others, we have just seen reason to
doubt it.

Third, change the model only for a reason we can name. One is time: who fell ill
early met more children who could still catch it
([Who Gave It to Whom?](/lectures/community-epidemiology/transmission/)). Then check again.
Adding parts until every heap sits on its dashed line would only teach the model
the check.

Fourth, report the miss. Gelman and colleagues treat such rounds of fitting,
checking and changing as normal work.[^4]

{{% lectures/code %}}

``` r
rest <- y$first[y$first < max(y$first)]
g <- fit_nb(rest)
by_k <- tapply(g$p, g$s, sum) # posterior of log k alone
k_rest <- exp(log_k[which(cumsum(by_k) >= 0.5)[1]])
by_k <- tapply(nb$first$p, nb$first$s, sum)
k_all <- exp(log_k[which(cumsum(by_k) >= 0.5)[1]])
round(c(mean = mean(rest), variance = var(rest),
        k_with = k_all, k_without = k_rest), 2)
```

         mean  variance    k_with k_without 
         1.97      2.53      0.85      3.82 

{{% /lectures/code %}}

## Is the program itself right?

So far we doubted the model. But every number came from a program that we wrote,
and a slip in a program raises no complaint. The data cannot help, since nobody
knows the true average of Hagelloch.

So make a world where somebody does. We play nature: draw a true average from the
prior, **simulate** data with it, hand only the data to the program, and ask for
draws. With nine draws, truth and draws are like ten people from one crowd lined
up by height. The truth should take each of the ten places equally often. This is
**simulation-based calibration**.[^5]

We test a small problem: 10 children and one Poisson average, which the prior
puts near 1 and seldom below 0.4 or above
2.7.

{{% lectures/walkthrough id="3" %}}
Where does the truth fall among nine draws?
<!--slot-->

1.  Draw a true average from the prior. Keep it from the program.

    0.66

2.  Let 10 simulated children get counts around it.

    2 0 0 1 1 1 2 0 0 0

3.  Give the counts to the program and take 9 draws of the average, sorted.

    0.49 0.49 0.52 0.63 0.63 0.68 0.70 0.72 0.85

4.  Count the draws below the truth.

    5 of 9

{{% lectures/result %}}

The truth took place 6 of 10, counted from the bottom.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
at <- seq(-3, 3, 0.01)
one_round <- function(draws = 9) {
  truth <- exp(rnorm(1, 0, 0.5))      # from the prior
  children <- rpois(10, truth)        # simulated data
  p <- fit_pois(children, at, width = 0.5)
  drawn <- exp(sample(at, draws, TRUE, p))
  list(truth = truth, children = children,
       drawn = sort(drawn), below = sum(drawn < truth))
}
set.seed(5)
rounds <- replicate(5, one_round(), simplify = FALSE)
str(rounds[[1]])
```

    List of 4
     $ truth   : num 0.657
     $ children: int [1:10] 2 0 0 1 1 1 2 0 0 0
     $ drawn   : num [1:9] 0.487 0.487 0.517 0.631 0.631 ...
     $ below   : int 5

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Here are five simulated rounds.

{{% lectures/table %}}
<div class="table-scroll">

| Round | True average | Infections seen | Draws below |
|------:|-------------:|----------------:|------------:|
|     1 |         0.66 |               7 |           5 |
|     2 |         1.34 |              12 |           7 |
|     3 |         1.60 |              24 |           1 |
|     4 |         3.16 |              37 |           3 |
|     5 |         0.96 |              10 |           5 |

</div>
<!--slot-->
Five simulated rounds. The last column runs 0 to 9.
{{% /lectures/table %}}

## Two thousand rounds, and a planted fault

With 19 draws a round, the truth has 20 places. A test is worth something only if
it can fail, so we also plant faults. One program gets the prior's spread as a
**variance**: 0.25, the square, where it expects 0.5. One silently loses the
children who infected nobody. One never reads the data.

<figure id="fig-rank">
<img src="figures/fig-rank-1.svg" alt="Four histograms with twenty bars each. As written: flat along the dashed line. Variance as spread: a U, tall at both ends. Zeros thrown away: a slope falling steeply from the left. Data never read: flat, like the first." loading="lazy">
<figcaption>Figure 5: Where the simulated truth fell among 19 draws, in 2,000 rounds. A right program stays near the dashed line, mostly inside the grey band.</figcaption>
</figure>

The shapes in <a href="#fig-rank" class="quarto-xref">Figure 5</a> can be read. With the variance fault the truth falls
outside all 19 draws in 27 of 100 rounds, where
10 would be fair. A **U** means that the program is too sure, and a
hump in the middle that it is too unsure. Without its zeros the program puts the
average too high, so the truth lands among the lowest draws: a **slope**.

And the program that never read the data? It is flat. It hands back the prior,
where the truths came from, and passes.[^6]

{{% lectures/deeper %}}
Why the histogram must be flat, and how to run it on your model
<!--slot-->

Draw \(\theta_0\) from the prior and \(y\) from the model. The pair comes from
<span class="lc-nowrap">\(p(\theta)\, p(y \mid \theta)\),</span> which also equals <span class="lc-nowrap">\(p(y)\, p(\theta \mid y)\).</span>
So given <span class="lc-nowrap">\(y\),</span> the truth \(\theta_0\) is one draw from the posterior. Add
\(L\) more draws \(\theta_1, \dots, \theta_L\) from a correct program and all
\(L + 1\) are alike. The **rank** of the truth,

$$r = \#\{\, l : \theta_l < \theta_0 \,\}$$

is then equally likely to be any of <span class="lc-nowrap">\(0, 1, \dots, L\).</span> Talts and colleagues
made this a general procedure. Cook, Gelman and Rubin had used the same idea to
validate software.[^7] The grey band holds each single bar 99 times
in 100 for a right program, so among 20 bars one may stray.

**The blind spot closed.** Any quantity computed from the unknowns and the data
can be ranked. Modrák and colleagues recommend the likelihood, how probable the
data are under a value. For the blind program the truth explains its own data
far better than most draws from the prior do.

The truth now takes the highest place in 18 of 100 rounds,
where 5 would be fair. The program is caught.

**With Stan.** The loop is the same: compile once, then for each round simulate,
call `rstan::sampling`, and rank. Draws from a sampler follow one another
closely, so keep only every few, or the histogram bends for that reason alone.
How sampling itself can fail is in
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/#did-the-engine-run).

{{% lectures/code %}}

``` r
set.seed(6)
top <- replicate(2000, {
  truth <- rnorm(1, 0, 0.5)
  y <- rpois(10, exp(truth))
  p <- faults[["Data never read"]](y)
  drawn <- sample(at, 19, TRUE, p)
  loglik <- function(m) sum(dpois(y, exp(m), log = TRUE))
  sum(sapply(drawn, loglik) < loglik(truth))
})
tabulate(top + 1, nbins = 20)
```

     [1]   3   0   7  14  20  24  34  37  59  67  84  82 118 125 137 165 193 227 246
    [20] 358

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So a flat histogram is one test passed, on data such as the prior produces.

{{% lectures/takeaway %}}

Calibration asks whether the program computes what the model says. A posterior
predictive check asks whether what the model says looks like the world.

{{% /lectures/takeaway %}}

The Poisson program is correct, and its model could not have written Hagelloch.

{{% lectures/deeper %}}
The program behind the numbers above, tested
<!--slot-->

The negative binomial has two unknowns, so we rank both. The priors are the ones
used on the measles, the function is the same on a coarser grid, and each of
1,000 rounds makes a simulated class of 30.

If the program were right, bars at least this uneven would turn up in about
29 of 100 such tests for
the average and 28 for k (a
chi-square test of equal shares). We see no sign of a fault.

**A limit.** Suppose we had typed the variance, 2.25, for the spread of 1.5
on log k.

The average k of the first class would move from
0.91 to 0.90, too little
for this test to notice. The average has a spread of 1, and 1 squared is still 1.
A test sees only a fault that changes the answers enough.

**For a report.** "Models were fitted on a grid. Posterior predictive checks used
10,000 replicated data sets and features chosen for the use of the model;
the negative binomial reproduced zeros and the largest count but predicted more
first-class children with five or more secondary cases than observed. The
program was tested by simulation-based calibration with 1,000 data
sets."

{{% lectures/code %}}

``` r
m2 <- seq(-5, 5, 0.05)
s2 <- seq(-7.5, 7.5, 0.05)
set.seed(7)
two_ranks <- replicate(1000, {
  m <- rnorm(1, 0, 1)
  s <- rnorm(1, 0, 1.5)
  y <- rnbinom(30, size = exp(s), mu = exp(m))
  g <- fit_nb(y, m2, s2)
  i <- sample(nrow(g), 19, TRUE, g$p)
  c(average = sum(g$m[i] + runif(19, -0.025, 0.025) < m),
    k = sum(g$s[i] + runif(19, -0.025, 0.025) < s))
})
counts <- apply(two_ranks + 1, 1, tabulate, nbins = 20)
t(counts)
```

            [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8] [,9] [,10] [,11] [,12] [,13]
    average   49   51   49   47   61   35   53   56   58    45    36    45    55
    k         41   55   56   51   49   51   53   57   56    53    29    54    52
            [,14] [,15] [,16] [,17] [,18] [,19] [,20]
    average    60    51    60    57    44    43    45
    k          39    52    60    48    51    55    38

``` r
chi <- colSums((counts - 50)^2 / 50)
round(pchisq(chi, 19, lower.tail = FALSE), 2)
```

    average       k 
       0.29    0.28 

``` r
mean_k <- function(g, extra = 1) {
  sum(exp(g$s) * g$p * extra) / sum(g$p * extra)
}
slip <- sapply(nb, function(g) {
  swap <- dnorm(g$s, 0, 2.25) / dnorm(g$s, 0, 1.5)
  c(right = mean_k(g), slipped = mean_k(g, swap))
})
round(slip, 3)
```

            preschool first second
    right       0.394 0.905  0.218
    slipped     0.375 0.903  0.208

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
faults <- list(
  "As written" = function(y) fit_pois(y, at, width = 0.5),
  "Variance as spread" =
    function(y) fit_pois(y, at, width = 0.25),
  "Zeros thrown away" =
    function(y) fit_pois(y[y > 0], at, width = 0.5),
  "Data never read" =
    function(y) fit_pois(y[0], at, width = 0.5))
places <- function(program, rounds = 2000) {
  set.seed(6) # the same truths and data for every program
  replicate(rounds, {
    truth <- rnorm(1, 0, 0.5)
    y <- rpois(10, exp(truth))
    drawn <- sample(at, 19, TRUE, program(y)) +
      runif(19, -0.005, 0.005) # smooth out the grid
    sum(drawn < truth)
  })
}
ranks <- lapply(faults, places)
sapply(ranks, function(r) tabulate(r + 1, nbins = 20))
```

          As written Variance as spread Zeros thrown away Data never read
     [1,]        106                298               496              86
     [2,]        103                133               279             104
     [3,]        102                103               197             122
     [4,]        102                 77               155              82
     [5,]        118                 71               118             114
     [6,]         99                 74               121             106
     [7,]         86                 63                84              98
     [8,]         91                 68                76              90
     [9,]         91                 58                58             100
    [10,]         93                 67                60              97
    [11,]         92                 62                61             106
    [12,]         98                 58                46             110
    [13,]        107                 64                47              94
    [14,]         94                 68                46             104
    [15,]        117                 88                37              95
    [16,]         97                 87                34             105
    [17,]        104                 94                28              86
    [18,]         99                 94                22             103
    [19,]        102                122                21             105
    [20,]         99                251                14              93

``` r
bars <- do.call(rbind, lapply(names(ranks), function(n) {
  data.frame(program = n, place = 1:20,
             rounds = tabulate(ranks[[n]] + 1, nbins = 20))
}))
bars$program <- factor(bars$program, names(faults))
ggplot(bars, aes(place, rounds)) +
  annotate("rect", xmin = 0.5, xmax = 20.5, ymin = fair[1],
           ymax = fair[2], alpha = 0.2) +
  geom_col(fill = "#0f7981", width = 0.85) +
  geom_hline(yintercept = 100, linetype = "dashed") +
  facet_wrap(~program, ncol = 2, scales = "free_y") +
  scale_x_continuous(breaks = c(1, 10, 20)) +
  scale_y_continuous(n.breaks = 4) +
  labs(x = "Place of the truth, of 20", y = "Rounds")
```

{{% lectures/then %}}
Why the histogram must be flat, and how to run it on your model
{{% /lectures/then %}}
{{% lectures/then %}}
The program behind the numbers above, tested
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> The Poisson village gave itself away at once. The negative binomial gets the
> children who infected nobody, and the size of the largest share. In the first
> class it promises more middling spreaders than there were, and it can infect
> more children than the village has. I would use it for averages, and not to
> foretell who spreads how far. The program passed its test, which says only that
> the sums are done right.

"So a check can sink a model and never crown one,"
says the doctor. "Suppose two models can both invent data like ours. Which do I
believe?"

That is the next chapter,
[Which Model Deserves the Vote?](/lectures/bayesian-statistics/comparison/).

[^1]: The record of Albert Pfeilsticker (1863), with sources worked out by
    Heike Oesterle (1992), as distributed in the R package outbreaks.

[^2]: Gabry, J., Simpson, D., Vehtari, A., Betancourt, M., & Gelman, A.
    (2019). Visualization in Bayesian workflow. *Journal of the Royal Statistical
    Society: Series A*, 182(2), 389-402. <https://doi.org/10.1111/rssa.12378>

[^3]: Meng, X.-L. (1994). Posterior predictive p-values. *The Annals of
    Statistics*, 22(3), 1142-1160. <https://doi.org/10.1214/aos/1176325622>

[^4]: Gelman, A., Vehtari, A., Simpson, D., et al. (2020). Bayesian
    workflow. <https://arxiv.org/abs/2011.01808>

[^5]: Talts, S., Betancourt, M., Simpson, D., Vehtari, A., & Gelman, A.
    (2018). Validating Bayesian inference algorithms with simulation-based
    calibration. <https://arxiv.org/abs/1804.06788>

[^6]: Modrák, M., Moon, A. H., Kim, S., et al. (2025). Simulation-based
    calibration checking for Bayesian computation: The choice of test quantities
    shapes sensitivity. *Bayesian Analysis*, 20(2), 461-488.
    <https://doi.org/10.1214/23-BA1404>

[^7]: Cook, S. R., Gelman, A., & Rubin, D. B. (2006). Validation of software
    for Bayesian models using posterior quantiles. *Journal of Computational and
    Graphical Statistics*, 15(3), 675-692.
    <https://doi.org/10.1198/106186006X136976>
