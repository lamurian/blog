---
title: A Machine for the Boring Part
description: >-
  The doctor asks why we drew straight lines. We let random forests and
  penalised regression draw the shapes instead, see why that alone gives a wrong
  answer, and what gives the answer an honest interval again.
date: 2022-06-04T00:00:00.000Z
weight: 60
tags:
  - causal-inference
  - machine-learning
  - r
math: true
aliases:
  - /lectures/causal/robust/
  - /lectures/causal/robust/slide/
params:
  kind: lecture
---


The doctor has been reading how you worked out the smokers' weight and has a
finger on the formula. "You chose nine columns and straight lines," says the
doctor. "Why?"

The director of our heart clinic decides what gets paid for, and you look
after the numbers there
([What If We Did?](/lectures/causal-inference/question/) starts the story). The page on the doctor's desk is about US smokers aged 25 to 74, who
were examined between 1971 and 1975 and again in 1982. Of the 1,566 weighed
both times, 403 had stopped smoking. We asked how much more weight
they would have gained, on average, had all of them stopped rather than none
([If They Had Not Quit](/lectures/statistics/causal/)). The answer was
3.4 kg, with a 95% confidence interval, worked out here by a
formula, from 2.4 to 4.5. Its ends differ a
little from the first chapter's, which came from redrawing the sample. For it we
wrote by hand a formula for who stops, from nine things measured about each
person.

"The nine columns we argued for," says the statistician. "The straight lines,
and a few curves, were habit."

Which things to hold still is a question about
[what causes what](/lectures/causal-inference/diagrams/). The shape of their
influence is a question about patterns, and finding patterns is something
machines are good at. The doctor would like a machine to choose the shape, and
you would like to know whether the interval around its answer can still be
trusted.

{{% lectures/code %}}

``` r
nhefs <- read.csv("../../data/nhefs.csv")
smokers <- nhefs[!is.na(nhefs$gain), ] # weighed again in 1982
for (v in c("sex", "race", "education", "exercise", "active")) {
  smokers[[v]] <- factor(smokers[[v]])
}
n <- nrow(smokers)
q <- smokers$quit # 1 stopped smoking, 0 did not
gain <- smokers$gain
# the formula of the statistics course: who stops
model_quit <- quit ~ sex + race + age + I(age^2) + education +
  cigarettes + I(cigarettes^2) + years + I(years^2) +
  exercise + active + weight_71 + I(weight_71^2)
chance <- fitted(glm(model_quit, binomial, smokers))
w <- ifelse(q == 1, 1 / chance, 1 / (1 - chance))
part <- sapply(0:1, function(k) {
  v <- w[q == k]
  y <- gain[q == k]
  c(mean = weighted.mean(y, v),
    var = sum(v^2 * (y - weighted.mean(y, v))^2) / sum(v)^2)
})
by_hand <- diff(part["mean", ])
by_hand_ci <- by_hand + c(-1.96, 1.96) * sqrt(sum(part["var", ]))
c(by_hand, by_hand_ci)
```

    [1] 3.440603 2.410619 4.470588

{{% /lectures/code %}}

## A straight line cannot see a valley

Lay a spirit level across a valley with one end on each rim, and it reads level.
A straight-line formula does the same to anything that is high at both ends and
low in the middle, and reports that nothing goes on there.

Before a machine gets the smokers, it sits an exam whose answers we know. A
computer makes up 1,000 **simulated** people for each study, with five numbers
about each, all between −2 and 2. People far from the middle on the first number
are treated more often and also end up with higher results, treated or not. So
are people above zero on the second, where there is a sudden jump. The third
number shifts the result evenly, and the last two do nothing. **The treatment
adds exactly 2 points to everybody's result.**

We give a straight-line model all five numbers from the first study. It answers
3.3 points (95% confidence interval
3.1 to 3.6), far from 2. The model
cannot see the valley, so it credits the treatment with part of what the valley
did. <a href="#fig-shape" class="quarto-xref">Figure 1</a> shows what it missed.

<figure id="fig-shape">
<img src="figures/fig-shape-1.svg" alt="Two panels against the first number, from minus 2 to 2. Top, the result without treatment: the truth is a deep U, the straight line is almost flat, and the forest follows the U but cuts off its ends. Bottom, the chance of being treated: again the truth is a U, the straight line is flat, and the forest is a jagged U." loading="lazy">
<figcaption>Figure 1: Simulated people. The truth (dark line) bends along the first number. A straight line lies flat across it, and a forest follows it, roughly.</figcaption>
</figure>

We could have written the valley into the formula ourselves. With real patients
nobody tells us where the valleys are, so the machine gets to look for them.

{{% lectures/code %}}

``` r
# SIMULATED: invented people, five numbers each
world <- function(n = 1000) {
  x <- matrix(runif(5 * n, -2, 2), n, 5,
              dimnames = list(NULL, paste0("x", 1:5)))
  valley <- x[, 1]^2 # high at both ends
  jump <- x[, 2] > 0 # a sudden step up
  a <- rbinom(n, 1, plogis(-1.2 + 0.6 * valley + jump))
  y <- 2 * a + 1.5 * valley + 2 * jump + x[, 3] + rnorm(n)
  list(x = x, a = a, y = y)
}
set.seed(3)
study <- world()
line <- lm(study$y ~ study$a + study$x)
line_est <- c(coef(line)[[2]], confint(line)[2, ])
round(line_est, 2)
```

            2.5 % 97.5 % 
      3.32   3.07   3.58 

``` r
library(ggplot2)
library(randomForest)
x <- study$x
no <- study$a == 0
set.seed(1)
forest_y <- randomForest(x[no, ], study$y[no], ntree = 200,
                         nodesize = 5, mtry = 3)
forest_a <- suppressWarnings(
  randomForest(x, study$a, ntree = 200, nodesize = 50, mtry = 3))
line_y <- lm(study$y[no] ~ ., data.frame(x[no, ]))
line_a <- glm(study$a ~ ., binomial, data.frame(x))
# set everybody's first number to g, then average
along <- function(predictor) {
  sapply(seq(-2, 2, 0.1), function(g) {
    z <- x
    z[, 1] <- g
    mean(predictor(z))
  })
}
grid <- seq(-2, 2, 0.1)
jump <- x[, 2] > 0
panel <- c("Result without treatment", "Chance of being treated")
who <- c("Truth", "Straight line", "Forest")
curves <- data.frame(
  first = grid,
  panel = factor(rep(panel, each = 3 * length(grid)), panel),
  who = factor(rep(who, each = length(grid), times = 2), who),
  value = c(
    sapply(grid, function(g) 1.5 * g^2 + mean(2 * jump + x[, 3])),
    along(function(z) predict(line_y, data.frame(z))),
    along(function(z) predict(forest_y, z)),
    sapply(grid, function(g) {
      mean(plogis(-1.2 + 0.6 * g^2 + jump))
    }),
    along(function(z) predict(line_a, data.frame(z),
                              type = "response")),
    along(function(z) predict(forest_a, z))))
ggplot(curves, aes(first, value, colour = who, linetype = who)) +
  geom_line(linewidth = 1) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("grey20", brown, teal)) +
  scale_linetype_manual(values = c("solid", "22", "solid")) +
  labs(x = "The first number", y = NULL,
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## Let a forest guess

A [random forest](/lectures/artificial-intelligence/algorithms/) averages many
decision trees, each a chain of yes-or-no questions. Nobody has to tell it about
valleys or jumps.

The obvious plan uses two forests. One learns the results of treated people, the
other of untreated people. We ask both about everybody, with treatment and
without, and average the differences. This is
[standardisation](/lectures/community-epidemiology/standardisation/) with a machine writing
the formula. It is called a **plug-in**, because whatever the machine says goes
straight into the answer.

On the first study the plug-in says 2.3 points, much better than
the straight line and still off.

To keep its forecasts steady, a forest averages people who are roughly alike.
This shaves the peaks and fills the valleys. For a forecast, a little shaving is
a good bargain. For an effect it leaves a difference between treated and
untreated people that nothing removes, and more people shrink it only slowly.
Penalised regression, which
[pulls its own numbers towards zero](/lectures/artificial-intelligence/algorithms/),
has the same habit by design.

We also need an interval, and no simple formula gives one for a plug-in. Below we
even lend it the true spread of its answers from study to study, which no real
analyst has. It does not help much, because an interval that is narrow and sits
in the wrong place keeps the truth out.[^1] What we need is a way to measure
how wrong the forecasts are and to correct for it.

{{% lectures/code %}}

``` r
# a forest; for a 0/1 column its average is the share of ones
grow <- function(x, y, leaf, trees) {
  suppressWarnings(randomForest(x, y, ntree = trees,
                                nodesize = leaf, mtry = 3))
}
# learn from the people in `old`, forecast those in `new`
forecast <- function(x, a, y, old, new, leaf = 5, trees = 50) {
  yes <- grow(x[old & a == 1, ], y[old & a == 1], leaf, trees)
  no <- grow(x[old & a == 0, ], y[old & a == 0], leaf, trees)
  share <- grow(x[old, ], a[old], 50, trees)
  data.frame(m1 = predict(yes, x[new, ]),
             m0 = predict(no, x[new, ]),
             e = predict(share, x[new, ]))
}
everyone <- rep(TRUE, 1000)
set.seed(1)
own <- forecast(study$x, study$a, study$y, everyone, everyone)
plug <- mean(own$m1 - own$m0)
plug
```

    [1] 2.287502

{{% /lectures/code %}}

## Two forecasts, one correction

We have something to check the forecasts against. For each person we know what
happened in the group they were really in. Where the forest says too little
about treated people, we can see it and add the difference back.

A treated person of a kind that is rarely treated must speak for many others, as
in [weighting](/lectures/statistics/causal/). So each error is divided by the
person's chance of being in their group. A third forest estimates that chance,
the [propensity score](/lectures/statistics/causal/).

{{% lectures/walkthrough id="1" %}}
How is one person's forecast corrected?
<!--slot-->

1.  For one treated person in the first study, the forests forecast
    2.72 points with treatment and −0.04 without.

    2.72 − (−0.04) =
    2.76

2.  The person's actual result was 3.32.

    The forecast missed by 3.32 − 2.72 =
    0.60.

3.  The chance of treatment for such a person is 25 in 100.
    Divide the error by it.

    0.60 / 0.25 = 2.40

4.  Add the correction to the difference.

    2.76 + 2.40 =
    5.16

{{% lectures/result %}}

This person contributes about 5 points. The answer is the average
over all 1,000 people.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$d = m_1 - m_0 + \frac{y - m_1}{e}$$

\(m_1\) and \(m_0\) are the two forecasts, \(y\) the result and \(e\) the
chance of treatment. This is the form for a treated person.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# a forecast difference and its correction, one per person
scores <- function(a, y, f) {
  e <- pmin(pmax(f$e, 0.05), 0.95) # no chance beyond 5 or 95%
  f$m1 - f$m0 + a * (y - f$m1) / e -
    (1 - a) * (y - f$m0) / (1 - e)
}
# a treated person, missed by more than half a point, with
# a chance of treatment as near 25 in 100 as we can find
seen <- which(study$a == 1 & abs(study$y - own$m1) > 0.5)
i <- seen[which.min(abs(own$e[seen] - 0.25))]
d <- scores(study$a, study$y, own)
c(study$y[i], unlist(own[i, ]), score = d[i])
```

                         m1          m0           e       score 
     3.32097799  2.71504381 -0.04415006  0.25349367  5.14952646 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

One such number can be far from 2, and only the average means something. The
recipe is [doubly robust](/lectures/statistics/causal/), which means that it has
two models and so two chances to be right.

{{% lectures/deeper %}}
The score in full, and why two errors multiply
<!--slot-->

With \(A\) the treatment (1 or 0), \(Y\) the result, \(\hat m_1\) and
\(\hat m_0\) the two forecasts and \(\hat e\) the estimated chance:

$$d_i = \hat m_1 - \hat m_0 + c_1 - c_0$$

$$c_1 = \frac{A_i (Y_i - \hat m_1)}{\hat e}$$

$$c_0 = \frac{(1 - A_i)(Y_i - \hat m_0)}{1 - \hat e}$$

The estimate is the mean of the <span class="lc-nowrap">\(d_i\).</span> Its standard error is their standard
deviation divided by <span class="lc-nowrap">\(\sqrt{n}\),</span> and the 95% limits are the estimate plus and
minus 1.96 standard errors. The method is also called **augmented inverse
probability weighting** (AIPW).

Why is it forgiving? Treat the forecasts as fixed, made without looking at this
person. Then the average error left in the treated half of the score is

$$E\left[\frac{(\hat e - e)(\hat m_1 - m_1)}{\hat e}\right]$$

where \(e\) and \(m_1\) are the true chance and the true mean result, and \(E\)
averages over people. The untreated half is alike. The plug-in carries the
error of \(\hat m_1\) as it is. Here that error is **multiplied** by the error
of the chance. If both shrink as people are added, even slowly (each faster
than <span class="lc-nowrap">\(1/n^{1/4}\)),</span> their product shrinks faster than <span class="lc-nowrap">\(1/\sqrt{n}\),</span> and so
faster than the interval narrows. A score with this property is called
**orthogonal**: small mistakes in the forecasts hardly move it.

{{% /lectures/deeper %}}

For the first study the average is 2.2 points, hardly better
than the plug-in's 2.3. The fault lies in how the forests were
grown.

## Never let it mark its own work

Give pupils the exam questions as homework, and their marks say little about
what they can do with a new one. Each person helped to grow the trees that then
forecast that person, so the forest partly hands their result back. The errors
look small, the correction is small, and the interval built from them is narrow.

The cure is to cut the people into parts. The forests learn from all parts but
one and forecast the part they have not seen. Then the parts swap roles, until
everybody has been forecast by forests that never met them. This is
**cross-fitting**, shown with five parts in <a href="#fig-folds" class="quarto-xref">Figure 2</a>. To save computing time,
our simulation uses two halves.

<figure id="fig-folds">
<img src="figures/fig-folds-1.svg" alt="A grid of five rows, one for each round, and five columns, one for each part of the people. In each row one tile is marked forecast and the other four learn. The marked tile moves one step to the right from row to row, so every part is forecast exactly once." loading="lazy">
<figcaption>Figure 2: Cross-fitting with five parts. In each round one part is forecast by forests grown on the other four.</figcaption>
</figure>

Then we run the whole experiment 100 times, with 1,000 new invented people each
time, and note whether each method's 95% interval holds the true value, 2.

{{% lectures/table id="tbl-many" %}}

<div class="table-scroll">

| Method                       | Average answer | Intervals holding 2 |
|:-----------------------------|---------------:|--------------------:|
| Straight lines               |           3.26 |                   0 |
| Forest plug-in               |           2.28 |                  12 |
| Corrected on the same people |           2.23 |                   6 |
| Corrected, cross-fitted      |           2.00 |                  98 |

</div>

<!--slot-->
Table 1: Simulated, 100 studies with a true effect of 2. A 95% interval should hold it about 95 times.
{{% /lectures/table %}}

On the people they learnt from, the forests' typical error (its standard
deviation) was 0.52 points, and on new people it was
1.26. The invented luck alone has a standard deviation of
1, so no honest forecaster can beat that.

<figure id="fig-coverage">
<img src="figures/fig-coverage-1.svg" alt="Three panels of 100 short horizontal lines each, with an upright line at the truth, 2. Plug-in: nearly all lines lie to the right of 2, and 12 cross it. Corrected on the same people: very narrow lines, again to the right, 6 cross it. Cross-fitted: wider lines centred on 2, and 98 cross it." loading="lazy">
<figcaption>Figure 3: Simulated. The interval of each of 100 studies, for three methods. The upright line is the truth, 2.</figcaption>
</figure>

In <a href="#fig-coverage" class="quarto-xref">Figure 3</a> most of the plug-in's intervals miss the truth. Correcting it
with forests that had seen the answers barely moves the estimates, and the
intervals stay narrow and in the wrong place. Cross-fitting brings the answers
to the truth.

{{% lectures/keynumber %}}
98
<!--slot-->

of 100 cross-fitted intervals held the true effect in the simulation, against
6 when the forests marked their own work.

{{% /lectures/keynumber %}}

A count from 100 studies can be off by a few, so read it as close to the
promised 95. This pairing of a corrected score with cross-fitting is called
**double machine learning**,[^2] since a machine learns both the results and
who gets treated. A simulation study in epidemiology came to a similar
result.[^3] It is no promise for every study, since forests need enough people
to learn from.

{{% lectures/deeper %}}
What a practising analyst needs: forests, chances and parts
<!--slot-->

**The chance of treatment** is here a forest that averages the 0s and 1s, with
large end groups (at least 50 people). A forest built to vote on "treated or
not" reports the share of trees voting yes, which is no estimate of a chance
and can pile up near 0 and 1. We also hold every chance between 5 and 95 in 100, so that
nobody counts for more than 20. When many chances sit at that fence, the groups
hardly overlap, and no forest repairs it
([Nobody to Compare With](/lectures/causal-inference/overlap/)).

**The settings** (number of trees, size of the end groups) are chosen by how
well they forecast people not used in growing, never by the effect they give.
A forest's own [out-of-bag](/lectures/artificial-intelligence/algorithms/)
forecasts are a kind of cross-fitting; plain cross-fitting works for any
machine.

**The number of parts.** Two halves leave each forest only half the people to
learn from. Five or ten parts are usual, at more computing time.

**The split is random**, so another split gives another answer. Repeat it and
report the middle one.

Five splits of the first study gave answers from 1.76 to
2.07 points.

{{% lectures/code %}}

``` r
set.seed(10)
again <- replicate(5, {
  f <- crossfit(study$x, study$a, study$y, parts = 2)
  mean(scores(study$a, study$y, f))
})
round(again, 2)
```

    [1] 2.07 2.05 2.05 1.76 2.00

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
grid5 <- expand.grid(part = 1:5, round = 1:5)
turn <- grid5$part == grid5$round
grid5$role <- ifelse(turn, "Forecast", "Learn")
ggplot(grid5, aes(part, factor(round, 5:1))) +
  geom_tile(aes(fill = role), width = 0.93, height = 0.85) +
  geom_text(aes(label = role, colour = role)) +
  scale_fill_manual(
    values = c(Forecast = brown, Learn = "#d9dbdd")) +
  scale_colour_manual(values = c(Forecast = "white",
                                 Learn = "grey15")) +
  scale_x_continuous(position = "top", breaks = 1:5) +
  labs(x = "Part of the people", y = "Round") +
  theme(legend.position = "none",
        panel.grid.major = element_blank())
```

``` r
crossfit <- function(x, a, y, parts, ...) {
  fold <- sample(rep(1:parts, length.out = length(y)))
  f <- data.frame(m1 = y, m0 = y, e = y)
  for (k in 1:parts) {
    f[fold == k, ] <- forecast(x, a, y, fold != k, fold == k, ...)
  }
  f
}
# average of the scores, with its 95% interval
answer <- function(d) {
  half <- 1.96 * sd(d) / sqrt(length(d))
  c(estimate = mean(d), low = mean(d) - half,
    high = mean(d) + half)
}
one_study <- function(i) {
  s <- world()
  line <- lm(s$y ~ s$a + s$x)
  own <- forecast(s$x, s$a, s$y, everyone, everyone)
  cross <- crossfit(s$x, s$a, s$y, parts = 2)
  # the size of the errors on one's own group
  miss <- function(f) sd(s$y - ifelse(s$a == 1, f$m1, f$m0))
  list(
    line = c(estimate = coef(line)[[2]],
             low = confint(line)[2, 1],
             high = confint(line)[2, 2]),
    plug = mean(own$m1 - own$m0),
    own = answer(scores(s$a, s$y, own)),
    cross = answer(scores(s$a, s$y, cross)),
    miss = c(own = miss(own), new = miss(cross)),
    keep = list(a = s$a, y = s$y, f = cross))
}
set.seed(2023)
runs <- lapply(1:100, one_study)
```

``` r
get <- function(name) sapply(runs, `[[`, name)
plugs <- get("plug")
miss <- rowMeans(get("miss"))
# the plug-in is lent the true spread of its answers
results <- list(
  line = get("line"),
  plug = rbind(estimate = plugs,
               low = plugs - 1.96 * sd(plugs),
               high = plugs + 1.96 * sd(plugs)),
  own = get("own"),
  cross = get("cross"))
average <- sapply(results, function(r) mean(r["estimate", ]))
holds <- sapply(results, function(r) {
  sum(r["low", ] <= 2 & r["high", ] >= 2)
})
round(rbind(average, holds), 2)
```

            line  plug  own cross
    average 3.26  2.28 2.23     2
    holds   0.00 12.00 6.00    98

``` r
round(miss, 2)
```

     own  new 
    0.52 1.26 

``` r
method <- c("Plug-in", "Same people", "Cross-fitted")
lines <- do.call(rbind, lapply(1:3, function(k) {
  r <- results[[k + 1]]
  data.frame(method = factor(method[k], method), study = 1:100,
             low = r["low", ], high = r["high", ])
}))
lines$truth <- ifelse(lines$low <= 2 & lines$high >= 2,
                      "Holds 2", "Misses 2")
ggplot(lines, aes(y = study, colour = truth)) +
  geom_vline(xintercept = 2, linewidth = 0.4) +
  geom_segment(aes(x = low, xend = high, yend = study),
               linewidth = 0.7) +
  facet_wrap(~method, ncol = 3) +
  scale_colour_manual(values = c("Holds 2" = teal,
                                 "Misses 2" = brown)) +
  scale_x_continuous(breaks = c(2, 2.4)) +
  labs(x = "Effect (points)", y = "Study", colour = NULL) +
  theme(legend.position = "top", axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% lectures/then %}}
What a practising analyst needs: forests, chances and parts
{{% /lectures/then %}}
{{% /lectures/code %}}

## Back to the smokers

The forests have passed the exam, so the doctor wants to hear what they say
about the smokers. Those not weighed again in 1982, 63 of them, are left
out as before. We cut the others into five parts, grow larger forests, do this
with three random splits and report the middle answer. A second machine is the **lasso**, a
penalised regression that
[keeps only the terms that earn their place](/lectures/artificial-intelligence/algorithms/).
We hand it the nine columns, every pair of them and some squares.

{{% lectures/walkthrough id="2" %}}
How much does stopping add, by cross-fitted forests?
<!--slot-->

1.  Forests grown without a smoker forecast that smoker's weight change, if
    they stop and if they carry on. Average the difference over all 1,566.

    3.37 kg

2.  Divide each smoker's error by the chance of what they did. For those who
    carried on, turn the sign round. Average these corrections.

    0.26 kg

3.  Add the two.

    3.37 + 0.26 = 3.63 kg

4.  The 1,566 contributions have a standard deviation of
    20.7 kg. Divide by the square root of their number.

    20.7 / √1,566 = 0.524 kg

5.  Go 1.96 of these each way.

    3.63 ± 1.96 × 0.524

{{% lectures/result %}}

Stopping adds 3.6 kg on average (95% confidence interval
2.6 to 4.7), if the nine columns
account for who stopped.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat\tau = \frac{1}{n} \sum_{i=1}^{n} d_i$$

$$SE = \frac{s_d}{\sqrt{n}}$$

\(d_i\) is one smoker's contribution, \(s_d\) their standard deviation, \(n\)
the number of smokers and \(\hat\tau\) the estimated effect.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

The contributions spread widely, because weight changes differ a lot between
people and some errors are divided by a small chance. The lasso goes through the
same steps.

The lasso answers 3.4 kg (95% confidence interval
2.4 to 4.3). <a href="#fig-smokers" class="quarto-xref">Figure 4</a> sets the two
machines beside our formulas and two plug-ins.

<figure id="fig-smokers">
<img src="figures/fig-smokers-1.svg" alt="Five estimates on a scale from 2 to 5 kg. By hand: 3.4 with an interval from 2.4 to 4.5. Cross-fitted forests: 3.6, from 2.6 to 4.7. Cross-fitted lasso: 3.4, from 2.4 to 4.3. Plug-ins without intervals: one forest 2.9, two forests 3.4." loading="lazy">
<figcaption>Figure 4: US smokers: extra weight gain with stopping. Lines are 95% confidence intervals. The plug-ins (open circles) come with none.</figcaption>
</figure>

The cross-fitted machines agree with the formulas we wrote, so for these smokers
the shape did not matter much. We could not have known that without trying.

{{% lectures/takeaway %}}

For the smokers, cross-fitted forests give 3.6 kg and the
lasso 3.4 kg, close to the 3.4 kg of the
formulas written by hand.

{{% /lectures/takeaway %}}

The two plug-ins differ from each other, 2.9 and
3.4 kg, although both ask forests about the same people.
Neither of them says which to believe.

{{% lectures/deeper %}}
The targeted step: repairing the forecasts themselves
<!--slot-->

**Targeted maximum likelihood estimation** (TMLE) uses the same three
ingredients in another order.[^4] It first nudges the forecasts until their
weighted errors average zero, and then does the plug-in. The nudge is one number,
found by regressing the errors on a column made from the chances,
<span class="lc-nowrap">\(H = A/\hat e - (1 - A)/(1 - \hat e)\):</span>

$$\hat m^*_A = \hat m_A + \epsilon H$$

For the smokers it gives 3.6 kg with forests
(2.6 to 4.6) and
3.4 kg with the lasso (2.4 to
4.3). In the 100 simulated studies it averaged
2.08 for a truth of 2, and
90 intervals held it, against
98 for the added correction. Both have the same large-sample
behaviour. Ours is the simplest, linear form of the nudge. TMLE software usually
makes it on a logistic scale, which keeps the forecasts inside the range of the
outcome.

{{% lectures/code %}}

``` r
target <- function(a, y, f) {
  e <- pmin(pmax(f$e, 0.05), 0.95)
  h <- a / e - (1 - a) / (1 - e)
  missed <- y - ifelse(a == 1, f$m1, f$m0)
  step <- sum(h * missed) / sum(h^2) # least squares
  f$m1 <- f$m1 + step / e            # the nudged forecasts
  f$m0 <- f$m0 - step / (1 - e)
  missed <- y - ifelse(a == 1, f$m1, f$m0)
  answer(f$m1 - f$m0 + h * missed)
}
forest_t <- target(q, gain, cf)
lasso_t <- target(q, gain, lf)
round(rbind(forest_t, lasso_t), 2)
```

             estimate  low high
    forest_t     3.61 2.58 4.63
    lasso_t      3.36 2.40 4.33

``` r
sims <- sapply(runs, function(r) with(r$keep, target(a, y, f)))
c(average = mean(sims["estimate", ]),
  holds = sum(sims["low", ] <= 2 & sims["high", ] >= 2))
```

      average     holds 
     2.081631 90.000000 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
X <- smokers[, c("sex", "race", "age", "education", "cigarettes",
                 "years", "exercise", "active", "weight_71")]
set.seed(1)
splits <- lapply(1:3, function(s) {
  crossfit(X, q, gain, parts = 5, leaf = 20, trees = 200)
})
tries <- sapply(splits, function(f) answer(scores(q, gain, f)))
mid <- order(tries["estimate", ])[2] # the middle split
cf <- splits[[mid]]
forest_cf <- tries[, mid]
round(tries, 2)
```

             [,1] [,2] [,3]
    estimate 3.54 3.69 3.63
    low      2.52 2.63 2.60
    high     4.56 4.76 4.65

``` r
library(glmnet)
# every column, every pair of columns, four squares
Z <- model.matrix(~ .^2 + I(age^2) + I(cigarettes^2) +
                    I(years^2) + I(weight_71^2), X)[, -1]
dim(Z)
```

    [1] 1566  101

``` r
learn <- function(rows, v, ...) {
  cv.glmnet(Z[rows, ], v[rows], nfolds = 5,
            lambda.min.ratio = 0.01, ...)
}
guess <- function(fit, rows, ...) {
  as.vector(predict(fit, Z[rows, ], s = "lambda.min", ...))
}
lasso_split <- function(s) {
  fold <- sample(rep(1:5, length.out = n))
  f <- data.frame(m1 = gain, m0 = gain, e = gain)
  for (k in 1:5) {
    old <- fold != k
    new <- fold == k
    f$m1[new] <- guess(learn(old & q == 1, gain), new)
    f$m0[new] <- guess(learn(old & q == 0, gain), new)
    f$e[new] <- guess(learn(old, q, family = "binomial"), new,
                      type = "response")
  }
  f
}
set.seed(1)
lassos <- lapply(1:3, lasso_split)
ltries <- sapply(lassos, function(f) answer(scores(q, gain, f)))
lmid <- order(ltries["estimate", ])[2]
lf <- lassos[[lmid]]
lasso_cf <- ltries[, lmid]
round(ltries, 2)
```

             [,1] [,2] [,3]
    estimate 3.36 3.27 3.49
    low      2.40 2.28 2.48
    high     4.33 4.25 4.51

``` r
# one forest with "stopped" as just another column
set.seed(1)
single <- randomForest(cbind(X, quit = q), gain, ntree = 500)
one_forest <- mean(predict(single, cbind(X, quit = 1)) -
                     predict(single, cbind(X, quit = 0)))
# two forests, asked about the people they learnt from
all_in <- rep(TRUE, n)
own_s <- forecast(X, q, gain, all_in, all_in,
                  leaf = 20, trees = 200)
two_forests <- mean(own_s$m1 - own_s$m0)
c(one_forest, two_forests)
```

    [1] 2.871461 3.394641

``` r
ways <- c("Formulas by hand", "Forests,\ncross-fitted",
          "Lasso,\ncross-fitted", "One forest,\nplug-in",
          "Two forests,\nplug-in")
est <- data.frame(
  way = factor(ways, rev(ways)),
  kg = c(by_hand, forest_cf[1], lasso_cf[1],
         one_forest, two_forests),
  low = c(by_hand_ci[1], forest_cf[2], lasso_cf[2], NA, NA),
  high = c(by_hand_ci[2], forest_cf[3], lasso_cf[3], NA, NA))
ggplot(est, aes(kg, way)) +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.25,
                colour = teal, orientation = "y", na.rm = TRUE) +
  geom_point(aes(shape = is.na(low)), size = 3) +
  geom_text(aes(label = sprintf("%.1f", kg)), vjust = -0.8) +
  scale_shape_manual(values = c(16, 1)) +
  scale_x_continuous(limits = c(2, 5)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.8))) +
  labs(x = "Extra gain with stopping (kg)", y = NULL) +
  theme(legend.position = "none")
```

{{% lectures/then %}}
The targeted step: repairing the forecasts themselves
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the machine cannot choose

"Then give it everything," says the doctor, "and let it sort things out."

It cannot sort out causes. A forest uses whatever helps to forecast, among the
columns it is handed. Back in the simulation, we run the cross-fitted recipe 20
more times with faults that we build in. First we hide the second number, the
one with the jump, as if nobody had written it down. Then we add a column that
the treatment itself changes, such as a blood test taken halfway, through which
part of the effect runs.

With the second number hidden, the answer averages
2.4 points, and with the halfway test added
it averages 1.3. The truth is still 2, and the
recipe gives no warning.

A missing cause leaves the groups unalike. A column changed by the treatment
[takes away part of the effect](/lectures/causal-inference/diagrams/). Methods
that pick columns by how well they forecast can pick harmful ones.[^5] So
somebody has to choose the columns, write them down and only then hand them
over.

{{% lectures/deeper %}}
Another form of double machine learning, and the report
<!--slot-->

**Residuals on residuals.** Take from each result what the other columns would
forecast, and from each treatment its chance. Then regress the first leftover on
the second:

$$\hat\theta = \frac{\sum_i \tilde A_i \tilde Y_i}{\sum_i \tilde A_i^2}$$

Here \(\tilde A = A - \hat e\) and <span class="lc-nowrap">\(\tilde Y = Y - \hat m\),</span> where \(\hat m\)
forecasts the result without knowing the treatment. If the effect differs between
people, \(\theta\) is an average that counts most those
[who could go either way](/lectures/causal-inference/overlap/).

With forests it gives 3.6 kg for the smokers
(2.7 to 4.5).

**For a report**, say what was chosen by people and what by the machine: "The
average effect was estimated by augmented inverse probability weighting with
random forests for outcome and treatment, five-fold cross-fitting and the median
of three splits, adjusting for nine variables chosen beforehand:
3.6 kg (95% confidence interval
2.6 to 4.7), assuming no unmeasured
confounding." Add the settings, the range of the chances
(0.03 to 0.63 here) and how many were held at
the limits (2).

The interval is a large-study promise. It asks that both forecasts get better as
people are added, that people do not influence each other, and that nothing
which drives both treatment and result is missing.

{{% lectures/code %}}

``` r
m <- cf$e * cf$m1 + (1 - cf$e) * cf$m0 # result, group unknown
ra <- q - cf$e
ry <- gain - m
theta <- sum(ra * ry) / sum(ra^2)
se <- sqrt(sum(ra^2 * (ry - theta * ra)^2)) / sum(ra^2)
c(theta, theta - 1.96 * se, theta + 1.96 * se)
```

    [1] 3.606652 2.689415 4.523889

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The figures speak of people who smoked in the 1970s. Whatever they weighed afterwards, those who stopped had done their health a
far bigger favour than the kilos took back.

"So the boring part can go to the machine," says the doctor.

"The shapes can," says the statistician. "For these smokers the forests and the
lasso say what our formulas said. Had one cause been hidden from them, they
would have given another answer with no warning, as they did in their exam. So
the nine columns are still ours to argue for."

{{% lectures/code %}}

``` r
set.seed(9)
faults <- replicate(20, {
  s <- world()
  run <- function(x, y) {
    mean(scores(s$a, y, crossfit(x, s$a, y, parts = 2)))
  }
  halfway <- s$a + rnorm(1000, sd = 0.5) # changed by treatment
  # the effect is still 2, of which 1.5 goes through `halfway`
  y2 <- s$y - 1.5 * s$a + 1.5 * halfway
  c(hidden = run(s$x[, -2], s$y),
    after = run(cbind(s$x, halfway), y2))
})
round(rowMeans(faults), 2)
```

    hidden  after 
      2.40   1.27 

{{% lectures/then %}}
Another form of double machine learning, and the report
{{% /lectures/then %}}
{{% /lectures/code %}}

[^1]: Naimi, A. I., Mishler, A. E., & Kennedy, E. H. (2023). Challenges in
    obtaining valid causal effect estimates with machine learning algorithms.
    *American Journal of Epidemiology*, 192(9), 1536-1544.
    <https://doi.org/10.1093/aje/kwab201>

[^2]: Chernozhukov, V., Chetverikov, D., Demirer, M., Duflo, E., Hansen, C.,
    Newey, W., & Robins, J. (2018). Double/debiased machine learning for
    treatment and structural parameters. *The Econometrics Journal*, 21(1),
    C1-C68. <https://doi.org/10.1111/ectj.12097>

[^3]: Zivich, P. N., & Breskin, A. (2021). Machine learning for causal
    inference: on the use of cross-fit estimators. *Epidemiology*, 32(3),
    393-401. <https://doi.org/10.1097/EDE.0000000000001332>

[^4]: Luque-Fernandez, M. A., Schomaker, M., Rachet, B., & Schnitzer, M. E.
    (2018). Targeted maximum likelihood estimation for a binary treatment: a
    tutorial. *Statistics in Medicine*, 37(16), 2530-2546.
    <https://doi.org/10.1002/sim.7628>

[^5]: Hernán, M. A., & Robins, J. M. *Causal Inference: What If*, chapter 18
    (version of August 2026), free at <https://miguelhernan.org/whatifbook>.
