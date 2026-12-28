---
title: Seven Thousand Answers, Twenty-Five People
description: >-
  Seven thousand reaction times from twenty-five people look like a mountain of
  evidence. We find out what they are worth, why the usual error bar comes out
  far too short, and how to repair it.
date: 2021-02-20T00:00:00.000Z
weight: 170
tags:
  - sampling
  - uncertainty
  - mixed-models
  - r
math: true
params:
  kind: lecture
---


A colleague down the corridor has run an experiment. A string of letters appears
on a screen, and a person presses a key: word, or no word. The doctor has the
file and is delighted. "Seven thousand answers. We must be sure."

"Of how many people?" asks the statistician.

"Twenty-five."

The file is real, and not about our patients.[^1]
In it 25 people judge up to
600 strings each, real words and made-up ones.
Of 7,358 answers, 7,096 are correct, and we use the
times of those. [The Ruler That Wobbles](/lectures/statistics/error/) ended with
two readings of one person. Are a hundred readings of ten people a hundred facts?

{{% lectures/code %}}

``` r
words <- read.csv("../../data/words.csv")
right <- words[words$correct == 1, ] # times of correct answers
right$y <- log(right$rt)             # logarithm of the seconds
c(answers = nrow(words), correct = nrow(right),
  people = length(unique(right$person)),
  strings = length(unique(words$item)))
```

    answers correct  people strings 
       7358    7096      25     600 

{{% /lectures/code %}}

## Seven thousand answers, far too sure

Start with the typical time to answer. A few very slow answers would drag an
ordinary average up, so we average the logarithms of the times and turn back
into seconds (the geometric mean).

It is 1.02 seconds. The doctor takes the spread of the answers
and divides by the square root of their number, as in [Two Honest
Teams](/lectures/statistics/variation/): plausible values run from
1.01 to 1.03 seconds (a 95% confidence
interval). The clinic has never owned anything so precise.

The statistician puts the recipe to a test. Draw 12 of the people by lot, write
"coffee" beside their names, and compare the two groups' answers. Nobody drinks
anything, so any gap is the work of the lot. Over 2,000 such lotteries an honest
test should call about 5 in 100 significant (p below 0.05).

A test that compares the answers calls 84 in 100.

<figure id="fig-lottery">
<img src="figures/fig-lottery-1.svg" alt="Histogram of the gap in typical answer time between two randomly drawn groups of people. It spreads from about 30 per cent below zero to 29 above. Two dashed lines, 2 per cent either side of zero, enclose only a narrow strip in the middle." loading="lazy">
<figcaption>Figure 1: Gaps between two groups made by lot, with imaginary coffee. The dashed lines mark as far as the recipe believes chance can reach.</figcaption>
</figure>

An imaginary cup of coffee "works" most of the time. The recipe was handed
7,096 answers and believes that it has met
7,096 people. It has met 25. Ask one person a
thousand times and you know that person well, and still nothing about the next
one.

{{% lectures/code %}}

``` r
middle <- mean(right$y)
se_usual <- sd(right$y) / sqrt(nrow(right))
usual <- exp(middle + c(-1.96, 0, 1.96) * se_usual)
usual # low end, typical time, high end, in seconds
```

    [1] 1.007508 1.017654 1.027903

``` r
own <- tapply(right$y, right$person, mean) # one number a person
set.seed(1)
lottery <- replicate(2000, {
  chosen <- sample(25, 12) # the imaginary coffee drinkers
  coffee <- right$person %in% chosen
  c(gap = 100 * (mean(right$y[coffee]) - mean(right$y[!coffee])),
    by_answer = t.test(right$y[coffee], right$y[!coffee])$p.value,
    by_person = t.test(own[chosen], own[-chosen])$p.value)
})
alarms <- rowMeans(lottery[c("by_answer", "by_person"), ] < 0.05)
alarms
```

    by_answer by_person 
        0.838     0.043 

``` r
allowed <- 100 * 1.96 * sd(right$y) * sqrt(2 / (nrow(right) / 2))
allowed # gap that the recipe puts down to chance, per cent
```

    [1] 2.004042

``` r
library(ggplot2)
ggplot(data.frame(gap = lottery["gap", ]), aes(gap)) +
  geom_histogram(binwidth = 2, boundary = 0) +
  geom_vline(xintercept = c(-allowed, allowed),
             linetype = "dashed", linewidth = 0.8) +
  labs(x = "Gap between the two groups (%)", y = "Lotteries")
```

{{% /lectures/code %}}

## One person sounds like that person

Give each person a line of their own.

<figure id="fig-people">
<img src="figures/fig-people-1.svg" alt="Twenty-five rows of dots, one for each person, sorted by typical answer time, on a scale of seconds. Within a row the dots spread widely, but whole rows are shifted against each other: the typical time runs from 0.72 seconds in the bottom row to 1.65 in the top row." loading="lazy">
<figcaption>Figure 2: One row a person: 60 of their answers picked by lot, and a mark at their typical time.</figcaption>
</figure>

The rows in <a href="#fig-people" class="quarto-xref">Figure 2</a> overlap, yet they sit in different places: typical
times run from 0.72 to 1.65 seconds.
Two answers from one row tend to be closer than two from different rows.

How much closer is the **intraclass correlation**, called intracluster in
[Thirty Villages](/lectures/community-epidemiology/survey/): 0 if two answers of one person
are no more alike than those of strangers, 1 if they are copies. Here it is
0.29. About 29 parts in 100 of all the variation (in
the logarithms) are lasting differences between people.

{{% lectures/walkthrough id="1" %}}
What are 7,096 answers worth?
<!--slot-->

1.  Share the answers out over the people.

    7,096 / 25 = 283.8 each

2.  Each further answer of a person partly repeats the others. What this costs
    is the **design effect**.

    1 + 282.8 × 0.289 = 82.7

3.  Divide the answers by it.

    7,096 / 82.7 ≈ 86

{{% lectures/result %}}

For the typical time, our 7,096 answers are worth about
86 answers from as many different people.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{design effect} = 1 + (m - 1)\,\rho$$

\(m\) is the number of answers a person, \(\rho\) (rho) the intraclass
correlation.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
m <- nrow(right) / length(own) # answers a person, on average
deff <- 1 + (m - 1) * rho      # design effect
c(per_person = m, design_effect = deff,
  worth = nrow(right) / deff)
```

       per_person design_effect         worth 
        283.84000      82.71972      85.78366 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That smaller number is the **effective sample size**: how many independent
answers would tell us as much as the ones we have.

{{% lectures/keynumber %}}
86
<!--slot-->

independent answers: what 7,096 answers from 25
people are worth for the typical time.

{{% /lectures/keynumber %}}

All 284 answers of one person are worth about 3.4 from
different people, and more asking would never lift that past
3.5.

Repaired, plausible values for the typical time run from
0.92 to 1.12 seconds (95% confidence
interval), about 10 times as wide as
the doctor's.

{{% lectures/takeaway %}}

One more answer from the same person is worth far less than one from a new
person.

{{% /lectures/takeaway %}}

Why, in symbols:

{{% lectures/deeper %}}
The variance of a mean when answers come in bunches
<!--slot-->

Write answer \(j\) of person \(i\) as a common value, plus the person's own shift,
plus noise:

$$y_{ij} = \mu + u_i + e_{ij}$$

The shifts \(u_i\) have variance <span class="lc-nowrap">\(\tau^2\),</span> the noise \(e_{ij}\) has variance
<span class="lc-nowrap">\(\omega^2\),</span> and all are independent. So one answer has variance
<span class="lc-nowrap">\(\sigma^2 = \tau^2 + \omega^2\),</span> and two answers of one person have covariance
<span class="lc-nowrap">\(\tau^2\).</span> Their correlation is

$$\rho = \frac{\tau^2}{\tau^2 + \omega^2}$$

Person \(i\) gives \(m_i\) answers. Their sum has \(m_i\) variances and
\(m_i(m_i - 1)\) covariances:

$$\operatorname{Var}\Big(\sum_j y_{ij}\Big) = m_i \sigma^2 \big(1 + (m_i - 1)\rho\big)$$

People are independent, so add over people and divide by the square of
<span class="lc-nowrap">\(n = \sum m_i\):</span>

$$\operatorname{Var}(\bar{y}) = \frac{\sigma^2}{n} \Big(1 + \Big(\frac{\sum m_i^2}{n} - 1\Big)\rho\Big)$$

The first factor is what independent answers would give. The bracket is the
design effect. With equal groups of \(m\) it is <span class="lc-nowrap">\(1 + (m-1)\rho\).</span> Unequal groups
make \(\sum m_i^2 / n\) larger than the average group, so they cost more. With
\(G\) people and \(m\) answers each,

$$\operatorname{Var}(\bar{y}) = \frac{\tau^2}{G} + \frac{\omega^2}{Gm}$$

More answers shrink only the second term. That is why one person is never worth
more than \(1/\rho\) independent answers.

**Estimating <span class="lc-nowrap">\(\rho\).</span>** From an analysis of variance, with \(B\) the mean square
between people, \(W\) the mean square within, and \(m_0\) an average group size
corrected for unequal groups:

$$\hat\rho = \frac{B - W}{B + (m_0 - 1)\,W}$$

A random-intercept model estimates \(\tau^2\) and \(\omega^2\) directly. Here
it gives \(\rho\) = 0.289, the analysis of variance
0.289. The formula for unequal groups gives a design effect of
82.8. The ratio of the two
variances of the mean, block by block and answer by answer, makes no use of
\(\rho\) and gives 83.8.

In a simulation with no real data, 25 people and 284 answers each, the averages
scatter by 0.1083; the formula says
0.1082.

The model assumes that people are independent of each other and that any two
answers of one person are equally alike. Answers that are closer in time could
be more alike still. Treating repeats as if they were separate people is often
called **pseudoreplication**.

{{% lectures/code %}}

``` r
library(lme4)
parts <- as.data.frame(VarCorr(
  lmer(y ~ 1 + (1 | person), data = right)))$vcov
round(c(anova = rho, mixed_model = parts[1] / sum(parts)), 3)
```

          anova mixed_model 
          0.289       0.289 

``` r
size <- as.vector(table(right$person))
round(c(formula = 1 + (sum(size^2) / sum(size) - 1) * rho,
        variances = (se_blocks / se_usual)^2), 1)
```

      formula variances 
         82.8      83.8 

``` r
set.seed(3)
means <- replicate(4000, {
  shift <- rep(rnorm(25, sd = sqrt(0.29)), each = 284)
  mean(shift + rnorm(25 * 284, sd = sqrt(0.71)))
})
c(simulated = sd(means),
  formula = sqrt((1 + 283 * 0.29) / (25 * 284)))
```

    simulated   formula 
    0.1082839 0.1081665 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The doctor wants to get to the words.

{{% lectures/code %}}

``` r
each <- data.frame(person = as.integer(names(own)),
                   typical = exp(as.vector(own)),
                   row = rank(as.vector(own)))
set.seed(2)
shown <- do.call(rbind, lapply(split(right, right$person),
  function(p) p[sample(nrow(p), 60), ]))
shown$row <- each$row[match(shown$person, each$person)]
ggplot(shown, aes(rt, row)) +
  geom_point(size = 0.9, alpha = 0.35) +
  geom_point(data = each, aes(typical), shape = 124, size = 5,
             colour = "#8a4b00", stroke = 2) +
  scale_x_log10(breaks = c(0.25, 0.5, 1, 2, 4)) +
  labs(x = "Time to answer (seconds)", y = "Person") +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
icc <- function(y, group) {
  group <- as.integer(factor(group))
  size <- tabulate(group)
  n <- sum(size)
  k <- length(size)
  centre <- rowsum(y, group)[, 1] / size
  between <- sum(size * (centre - mean(y))^2) / (k - 1)
  within <- sum((y - centre[group])^2) / (n - k)
  m0 <- (n - sum(size^2) / n) / (k - 1)
  (between - within) / (between + (m0 - 1) * within)
}
rho <- icc(right$y, right$person)
rho
```

    [1] 0.2889256

{{% lectures/then %}}
What are 7,096 answers worth?
{{% /lectures/then %}}

``` r
# leftovers added up person by person
sums <- tapply(right$y - middle, right$person, sum)
se_blocks <- sqrt(25 / 24 * sum(sums^2)) / nrow(right)
honest <- exp(middle + c(-1, 1) * qt(0.975, 24) * se_blocks)
c(usual = se_usual, honest = se_blocks,
  ratio = se_blocks / se_usual)
```

          usual      honest       ratio 
    0.005112352 0.046810355 9.156325240 

``` r
honest
```

    [1] 0.9239368 1.1208778

{{% lectures/then %}}
The variance of a mean when answers come in bunches
{{% /lectures/then %}}
{{% /lectures/code %}}

## It depends on the question

"Are real words answered faster than made-up ones?" asks the doctor.

The coffee lottery compared **between** people, so all that makes people differ
landed in the gap. The lottery's gaps had a
standard error (their typical size) of 9 per cent,
where the recipe claimed about 1.

Words against made-up words is a comparison **within** each person. A slow person
is slow at both, and setting one against the other cancels the slowness, as with
[before and after](/lectures/biostatistics/par-meandiff/) in the same patient.
We give such a gap as the difference of the logarithms, times 100, which for
small gaps reads as a percentage.

<figure id="fig-gaps">
<img src="figures/fig-gaps-1.svg" alt="Twenty-five dots sorted from bottom to top. 16 lie to the right of zero, quicker with real words, and 9 to the left. They run from about 10 slower to 29 quicker. The average is about 5 quicker." loading="lazy">
<figcaption>Figure 3: One dot a person: how much quicker that person was with real words than with made-up ones. The solid line is the average, the dashed one no difference.</figcaption>
</figure>

In <a href="#fig-gaps" class="quarto-xref">Figure 3</a>, 16 of the 25 people were quicker with
real words, on average by 5.3, with a standard error of
2.1. Comparing people with themselves is far sharper than the
9 between them.

Yet the recipe for separate answers claims 1.0, still too small by
half. Cancelling a person's speed does not cancel their own way with words. In one
person real words win by 29, in another they lose by
10. Chance alone would spread these gaps by about 4;
they spread by 10. The effect itself differs between people, and
only more people can average that out.

{{% lectures/code %}}

``` r
typical <- with(right, tapply(y, list(person, stimulus), mean))
gap <- 100 * (typical[, "nonword"] - typical[, "word"])
fit <- lm(y ~ stimulus, data = right)
pooled <- -100 * coef(fit)[[2]]           # words quicker by
se_fit <- 100 * summary(fit)$coefficients[2, 2] # usual error
round(c(mean = mean(gap), sd = sd(gap), quicker = sum(gap > 0),
        pooled = pooled, usual_se = se_fit), 2)
```

        mean       sd  quicker   pooled usual_se 
        5.26    10.49    16.00     5.24     1.02 

``` r
pairs <- data.frame(gap = sort(gap), row = seq_along(gap))
pairs$way <- ifelse(pairs$gap > 0, "quicker with words",
                    "slower")
ggplot(pairs, aes(gap, row, colour = way, shape = way)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = mean(gap), linewidth = 0.8) +
  geom_point(size = 3.2) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Quicker with real words (about %)", y = "Person",
       colour = NULL, shape = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
spread <- with(right, tapply(y, list(person, stimulus), var))
count <- table(right$person, right$stimulus)
noise <- 100 * sqrt(mean(rowSums(spread / count)))
c(seen = sd(gap), from_noise_alone = noise,
  se = sd(gap) / sqrt(25))
```

                seen from_noise_alone               se 
           10.493953         4.298349         2.098791 

{{% /lectures/code %}}

## One person, one block

Can we get the honest error without a model? Take the leftovers, each answer
minus what is expected for its kind of word. The usual recipe lets every leftover
fall either side on its own, so that they largely cancel. Those of one person
often lean the same way and pile up. So add them up person by person first, and
see how much the 25 totals differ: each person is one block.

This is a **cluster-robust standard error**, the block being the cluster, and the
sandwich of [The Country That Bends the
Line](/lectures/statistics/diagnostics/) with a person as one slice.

{{% lectures/table %}}
<div class="table-scroll">

| How it is counted       | Standard error |  95% range |
|:------------------------|---------------:|-----------:|
| Every answer on its own |            1.0 | 3.2 to 7.2 |
| Each person a block     |            2.1 | 0.9 to 9.5 |
| Redraw whole people     |            2.1 | 1.3 to 9.4 |
| One number a person     |            2.1 | 0.9 to 9.6 |

</div>
<!--slot-->
Words are quicker by about 5. Only counting every answer as a new person gives a narrow range.
{{% /lectures/table %}}

To redraw is to use [the bootstrap](/lectures/statistics/bootstrap/), with each
person's answers kept together.

{{% lectures/walkthrough id="2" %}}
How much quicker are real words?
<!--slot-->

1.  The average and standard deviation of the 25 gaps:

    5.26 and 10.49

2.  Divide the spread by the square root of the number of people.

    10.49 / 5 = 2.10

3.  Go 2.06 standard errors to each side, the
    [t value](/lectures/biostatistics/par-meandiff/) for 25 people.

    5.26 − 2.06 × 2.10 =
    0.9

    5.26 + 2.06 × 2.10 =
    9.6

{{% lectures/result %}}

Real words are quicker by between 0.9 and
9.6 per cent or so (95% confidence interval). With no
advantage on average, one this large either way would turn up in about
2 experiments in 100 (p =
0.02).

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

This takes for granted that people are independent and no gap is wildly out of
line. It speaks about these words only; other words would be [a new draw
too](/lectures/psychological-statistics/glmer/).

A [mixed model](/lectures/psychological-statistics/mixed/) also reaches
2.1, if it gives each person an own gap; with only an own
speed it says 0.9. Any file with several rows for a patient
holds the same trap. Count rows as patients, and a treatment that does nothing can
look proven.

{{% lectures/takeaway %}}

Count the people, centres or villages that chance picked, and only then what is
inside them.

{{% /lectures/takeaway %}}

In full:

{{% lectures/deeper %}}
The sandwich with blocks, and three ways to check it
<!--slot-->

Least squares gives <span class="lc-nowrap">\(\hat\beta = (X'X)^{-1}X'y\).</span> Let block \(g\) have rows
\(X_g\) and errors <span class="lc-nowrap">\(\varepsilon_g\).</span> Then

$$\hat\beta - \beta = (X'X)^{-1} \sum_{g} X_g' \varepsilon_g$$

Blocks are independent, errors inside a block need not be. So the variance of
the sum is the sum of one variance a block, and we put the leftovers \(e_g\) in
place of the errors:[^2]

$$\hat V = c\,(X'X)^{-1} \Big(\sum_g X_g' e_g e_g' X_g\Big) (X'X)^{-1}$$

$$c = \frac{G}{G-1} \cdot \frac{n-1}{n-k}$$

\(G\) is the number of blocks, \(n\) of rows, \(k\) of coefficients. This
correction is often called CR1. Without \(c\) the estimate runs low.
With one row a block it is the robust error of single observations. For a plain
average of equal blocks it comes to the standard deviation of the block averages
divided by <span class="lc-nowrap">\(\sqrt{G}\).</span>

It assumes that blocks are independent, that the line is right on average, and
that there are many blocks. Nothing is assumed about how answers hang together
inside one.

**Check 1** is the bootstrap of people in the table. **Check 2**, the
**jackknife**, leaves one person out at a time. The gap then stays between
4.2 and 5.9, so no single person
drives it. The jackknife error is
2.08, the sandwich
2.08.

**Check 3** asks what happens when the words are a sample as well. Answers are
then alike within a person and within a word, and the two ways cross. Add the two
block variances and take off the one for the overlap, here a single answer. The
error grows from 2.08 to
2.18.

{{% lectures/code %}}

``` r
left_out <- sapply(1:25, function(i) {
  -100 * coef(lm(y ~ stimulus, right[right$person != i, ]))[[2]]
})
range(left_out)
```

    [1] 4.225755 5.868533

``` r
c(jackknife = sqrt(24 / 25 * sum((left_out - mean(left_out))^2)),
  sandwich = se_person)
```

    jackknife  sandwich 
     2.082778  2.083068 

``` r
by <- function(block) cluster_se(fit, block)[[2]]^2
both_ways <- by(right$person) + by(right$item) -
  by(paste(right$person, right$item))
round(100 * c(person = sqrt(by(right$person)),
              word = sqrt(by(right$item)),
              two_way = sqrt(both_ways)), 2)
```

     person    word two_way 
       2.08    1.20    2.18 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Twenty-five blocks passed. The doctor's next study has eight.

{{% lectures/code %}}

``` r
cluster_se <- function(model, block) {
  X <- model.matrix(model)
  bread <- solve(crossprod(X))
  totals <- rowsum(X * resid(model), block) # one row a block
  G <- nrow(totals)
  grow <- G / (G - 1) * (nrow(X) - 1) / (nrow(X) - ncol(X))
  sqrt(diag(bread %*% crossprod(totals) %*% bread * grow))
}
se_person <- 100 * cluster_se(fit, right$person)[[2]]
# redraw whole people, 4,000 times
total <- with(right, tapply(y, list(person, stimulus), sum))
set.seed(4)
redrawn <- replicate(4000, {
  i <- sample(25, replace = TRUE)
  mean_of <- colSums(total[i, ]) / colSums(count[i, ])
  100 * (mean_of[["nonword"]] - mean_of[["word"]])
})
round(c(usual = se_fit, blocks = se_person,
        bootstrap = sd(redrawn), one_a_person = sd(gap) / 5), 2)
```

           usual       blocks    bootstrap one_a_person 
            1.02         2.08         2.05         2.10 

``` r
paired <- t.test(gap)
round(c(mean = mean(gap), sd = sd(gap), se = sd(gap) / 5,
        t = qt(0.975, 24), low = paired$conf.int[1],
        high = paired$conf.int[2]), 3)
```

      mean     sd     se      t    low   high 
     5.262 10.494  2.099  2.064  0.930  9.594 

``` r
signif(paired$p.value, 2)
```

    [1] 0.019

``` r
library(lme4)
speed <- lmer(y ~ stimulus + (1 | person), data = right)
both <- lmer(y ~ stimulus + (stimulus | person), data = right)
se_mixed <- 100 * c(own_speed = sqrt(vcov(speed)[2, 2]),
                    own_gap_too = sqrt(vcov(both)[2, 2]))
round(se_mixed, 2)
```

      own_speed own_gap_too 
           0.87        2.10 

{{% lectures/then %}}
The sandwich with blocks, and three ways to check it
{{% /lectures/then %}}
{{% /lectures/code %}}

## With few blocks, even the honest error is short

A block error is learnt from the blocks. With few of them it is a rough
estimate, and on average too small.

To see this we **simulate** trials in health centres. Half the centres get a new
kind of care, which does nothing. A centre has 14 to 26 patients, and its
patients are a little alike (intraclass correlation 0.05). How often does a "95%"
interval hold the truth, which is no difference?

<figure id="fig-few">
<img src="figures/fig-few-1.svg" alt="Three lines over the number of centres, from 6 to 32. A dashed line marks 95. Intervals that count patients as strangers stay near 83 in 100 throughout. Block errors with 1.96 rise from 81 at 6 centres to 93 at 32. Repaired block errors stay between 92 and 94." loading="lazy">
<figcaption>Figure 4: Simulated trials: block errors fail with few centres unless repaired. Counting patients as strangers fails at every size.</figcaption>
</figure>

In <a href="#fig-few" class="quarto-xref">Figure 4</a>, counting patients one by one holds the truth about
83 times in 100. Block errors with the usual 1.96
manage 84 with 8 centres and
93 with 32. Two repairs help: stretch the error a
little, and replace 1.96 by the larger t value for the number of blocks. Then 8
centres give 92. With very unequal or very few
blocks, even that can fall short.[^3]

Now [a real trial](/lectures/community-epidemiology/trial/). In Ghana, chance gave
32 health centres either health
insurance, or insurance and nurses trained to treat high blood pressure.[^4] We compare
systolic (upper) pressure after 12 months between patients who started at the
same pressure: 641 had both readings.

{{% lectures/table %}}
<div class="table-scroll">

| Counted as    | Standard error |   95% range |
|:--------------|---------------:|------------:|
| Strangers     |           1.41 | -5.0 to 0.6 |
| Centre blocks |           1.96 | -6.2 to 1.8 |
| Mixed model   |           1.93 | -6.1 to 1.8 |

</div>
<!--slot-->
Ghana: change that nurses make to pressure at 12 months, in mm Hg. All three estimates are about -2.2.
{{% /lectures/table %}}

Counted as strangers, the patients give a range that only just passes zero.
Counted as 32 centres, it runs from
6.2 mm Hg lower with nurses to 1.8
higher. That does not show that nurses add nothing. The authors' own analysis, of
the change in pressure and allowing for centres, found a fall 3.6 mm Hg larger
with nurses (95% confidence interval 0.5 to 6.1).

{{% lectures/code %}}

``` r
one_trial <- function(G) {
  size <- sample(14:26, G, replace = TRUE)
  centre <- rep(1:G, size)
  arm <- rep(rep(0:1, G / 2), size)
  y <- rnorm(G, sd = sqrt(0.05))[centre] + # the centre's own
    rnorm(sum(size), sd = sqrt(0.95))      # the patient's own
  X <- cbind(1, arm)
  bread <- solve(crossprod(X))
  b <- drop(bread %*% crossprod(X, y))
  e <- y - drop(X %*% b)
  alone <- sqrt(sum(e^2) / (length(y) - 2) * bread[2, 2])
  totals <- rowsum(X * e, centre)
  blocks <- sqrt((bread %*% crossprod(totals) %*% bread)[2, 2])
  grow <- sqrt(G / (G - 1) * (length(y) - 1) / (length(y) - 2))
  abs(b[[2]]) < c(1.96 * alone, 1.96 * blocks,
                  qt(0.975, G - 2) * grow * blocks)
}
centres <- c(6, 8, 12, 16, 24, 32)
set.seed(5)
holds <- sapply(centres, function(G)
  100 * rowMeans(replicate(4000, one_trial(G))))
colnames(holds) <- centres
rownames(holds) <- c("patients", "blocks", "repaired")
round(holds, 1)
```

                6    8   12   16   24   32
    patients 83.2 82.0 83.8 83.9 83.8 83.0
    blocks   80.8 84.4 89.0 91.5 92.8 92.8
    repaired 93.3 92.3 94.2 94.2 94.5 94.5

``` r
recipe <- c("Patients as strangers", "Centre blocks",
            "Blocks, repaired")
lines <- data.frame(centres = rep(centres, each = 3),
  holds = as.vector(holds),
  recipe = factor(rep(recipe, length(centres)), recipe))
ggplot(lines, aes(centres, holds, colour = recipe,
                  shape = recipe, linetype = recipe)) +
  geom_hline(yintercept = 95, linetype = "dashed") +
  geom_line(linewidth = 0.9) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981",
                                 "#161c26")) +
  scale_x_continuous(breaks = centres) +
  scale_y_continuous(breaks = c(80, 85, 90, 95),
                     limits = c(79, 96)) +
  labs(x = "Number of centres", y = "Holding the truth (%)",
       colour = NULL, shape = NULL, linetype = NULL) +
  guides(colour = guide_legend(ncol = 2))
```

``` r
ghana <- read.csv("../../data/ghana.csv") # a real trial
seen <- ghana[!is.na(ghana$sbp_0) & !is.na(ghana$sbp_12), ]
trial_fit <- lm(sbp_12 ~ arm + sbp_0, data = seen)
nurses <- coef(trial_fit)[["armnurses"]]
se_patient <- summary(trial_fit)$coefficients["armnurses", 2]
se_centre <- cluster_se(trial_fit, seen$centre)[["armnurses"]]
model <- lmer(sbp_12 ~ arm + sbp_0 + (1 | centre), data = seen)
se_model <- sqrt(vcov(model)["armnurses", "armnurses"])
nurses_model <- fixef(model)[["armnurses"]]
ci_patient <- nurses + c(-1.96, 1.96) * se_patient
ci_centre <- nurses + c(-1, 1) * qt(0.975, 30) * se_centre
ci_model <- nurses_model + c(-1, 1) * qt(0.975, 30) * se_model
ways <- rbind(patient = c(nurses, se_patient, ci_patient),
              centre = c(nurses, se_centre, ci_centre),
              model = c(nurses_model, se_model, ci_model))
colnames(ways) <- c("nurses", "se", "low", "high")
round(ways, 2)
```

            nurses   se   low high
    patient  -2.20 1.41 -4.96 0.56
    centre   -2.20 1.96 -6.19 1.80
    model    -2.15 1.93 -6.10 1.79

{{% /lectures/code %}}

## This person, or people in general?

We have met two cures, block errors and a mixed model. For times they agreed.
For yes-or-no answers they need not, because they answer [different questions](/lectures/psychological-statistics/glmer/).

An **invented** experiment shows why. A word is flashed for a shorter or a longer
time, and longer is easier. Each person's chance of a correct answer climbs along
an S-shaped curve, some far to the left of others.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Nine thin S-shaped curves of the chance of a correct answer against how long the word is shown, shifted sideways against each other. A thick curve through their middle, the average of all people, rises clearly more gently than each thin one. A dashed S-curve marks the middle person." loading="lazy">
<figcaption>Figure 5: Invented people. The thin curves are equally steep; their average, the thick line, is flatter. Dashed: the middle person.</figcaption>
</figure>

The average in <a href="#fig-curves" class="quarto-xref">Figure 5</a> is flatter because at any moment some people are near
the top or bottom, where little moves.

A mixed model describes one thin curve, what longer showing does for a given
person: the **conditional** effect. **Estimating equations** (GEE) describe the
thick one, the **population average**. They model the average, make a working
guess at how alike one person's answers are, and take block errors, so that the
guess is allowed to be wrong.[^5]

Our real answers can be read both ways. An **odds ratio** says what real words
multiply the odds of a correct answer by (right answers for each wrong one).

{{% lectures/table %}}
<div class="table-scroll">

| Whose chance        | Made-up (%) | Real (%) | Odds ratio |
|:--------------------|------------:|---------:|-----------:|
| Average over people |        95.8 |     97.1 |       1.47 |
| A middling person   |        96.4 |     97.9 |       1.71 |

</div>
<!--slot-->
Percent correct, for two different questions.
{{% /lectures/table %}}

Neither ratio is firm. Answer by answer, the average one looks settled
(p = 0.003). Counted in blocks, if real and made-up words were
equally easy on average, a gap this large either way would turn up in about
13 experiments in 100 (p = 0.13). That does
not show that they are equally easy.

So which question do you have? To plan for a whole clinic, ask for the average.
To say what a change does for a given person, ask the mixed model, whose "person"
rests on assumptions. Which to prefer is argued over.[^6]

Estimating equations by hand:

{{% lectures/deeper %}}
Estimating equations in twenty lines
<!--slot-->

Person \(i\) has answers \(y_i\) with expected values <span class="lc-nowrap">\(\mu_i\),</span> where a **link**
ties \(\mu\) to the columns: <span class="lc-nowrap">\(g(\mu) = X\beta\).</span> The estimate solves

$$\sum_i D_i' V_i^{-1} (y_i - \mu_i) = 0$$

Here \(D_i\) is the slope of \(\mu_i\) in <span class="lc-nowrap">\(\beta\),</span> and \(V_i\) the working
variance: each answer's own variance, joined by a correlation matrix. With an
**exchangeable** correlation every pair of answers from one person has the same
<span class="lc-nowrap">\(\alpha\).</span> The recipe goes round: fit <span class="lc-nowrap">\(\beta\),</span> estimate \(\alpha\) from the
leftovers, fit again. The error is a sandwich with one term a person, so it
stays right in large samples of people even if \(\alpha\) is the wrong shape of
guess, as long as the model for the average is right.

For times the link is the identity, and the method should agree with two packaged
ones that assume an exchangeable correlation: generalised least squares from
`nlme` and a random intercept from `lme4`. It does, apart from small differences
in how \(\alpha\) is estimated: 0.282 by hand. The error of the
gap is 2.1 with the sandwich and
0.9 when the guess is trusted, as
`nlme` does.

For correct answers the same function gives an odds ratio of
1.47, a robust error of
0.24 in the log odds ratio, and an
\(\alpha\) of only 0.006. Small as that is, with some
hundreds of answers a person it matters.

Where answers are missing, estimating equations take for granted that they are
missing for reasons unrelated to what they would have been, as
[What the Blanks Know](/lectures/statistics/missing/) explains. Our times are
those of correct answers, and speak only for correct answers.

{{% lectures/code %}}

``` r
gee <- function(X, y, id, family) {
  b <- glm.fit(X, y, family = family)$coefficients
  rows <- split(seq_along(y), id)
  repeat {
    eta <- drop(X %*% b)
    mu <- family$linkinv(eta)
    s <- sqrt(family$variance(mu))
    r <- (y - mu) / s                  # standardised leftovers
    D <- X * family$mu.eta(eta) / s    # standardised slopes
    pair <- sapply(rows, function(i) sum(r[i])^2 - sum(r[i]^2))
    pairs_in_all <- sum(lengths(rows) * (lengths(rows) - 1))
    scale <- sum(r^2) / (length(y) - ncol(X))
    alpha <- sum(pair) / pairs_in_all / scale
    part <- lapply(rows, function(i) { # D' R^-1, one person
      shrink <- alpha / (1 + (length(i) - 1) * alpha)
      W <- sweep(D[i, ], 2, shrink * colSums(D[i, ]))
      list(bread = crossprod(W, D[i, ]) / (1 - alpha),
           score = drop(crossprod(W, r[i])) / (1 - alpha))
    })
    bread <- solve(Reduce(`+`, lapply(part, `[[`, "bread")))
    score <- do.call(rbind, lapply(part, `[[`, "score"))
    step <- drop(bread %*% colSums(score))
    b <- b + step
    if (max(abs(step)) < 1e-8) break
  }
  list(b = b, alpha = alpha,
       se = sqrt(diag(bread %*% crossprod(score) %*% bread)))
}
```

``` r
times <- gee(model.matrix(fit), right$y, right$person,
             gaussian())
pack <- nlme::gls(y ~ stimulus, data = right,
  correlation = nlme::corCompSymm(form = ~ 1 | person))
round(rbind(by_hand = times$b, gls = coef(pack),
            lmer = fixef(speed)), 4)
```

            (Intercept) stimulusword
    by_hand       0.043      -0.0526
    gls           0.043      -0.0526
    lmer          0.043      -0.0526

``` r
round(c(by_hand = times$alpha, gls = coef(
  pack$modelStruct$corStruct, unconstrained = FALSE)[[1]]), 3)
```

    by_hand     gls 
      0.282   0.290 

``` r
round(rbind(by_hand_robust = times$se,
            gls_model = sqrt(diag(vcov(pack)))), 4)
```

                   (Intercept) stimulusword
    by_hand_robust      0.0474       0.0207
    gls_model           0.0469       0.0087

``` r
right_or_wrong <- gee(model.matrix(crude), words$correct,
                      words$person, binomial())
round(c(odds_ratio = exp(right_or_wrong$b[["real"]]),
        se = right_or_wrong$se[["real"]],
        alpha = right_or_wrong$alpha), 4)
```

    odds_ratio         se      alpha 
        1.4693     0.2409     0.0063 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

And how much flatter:

{{% lectures/deeper %}}
Why the average curve is flatter
<!--slot-->

Let a person's log-odds of a correct answer be <span class="lc-nowrap">\(\eta + u\),</span> where \(\eta\) is
set by the word and \(u\) is the person's shift, normal with standard deviation
<span class="lc-nowrap">\(\sigma\).</span> The share over all people is the average of the logistic function
<span class="lc-nowrap">\(F(\eta + u)\).</span>

The logistic curve is close to a normal one, \(F(x) \approx \Phi(cx)\) with
<span class="lc-nowrap">\(c = 16\sqrt{3}/(15\pi)\).</span> Take \(Z\) standard normal, independent of <span class="lc-nowrap">\(u\):</span>

$$\operatorname{E}\,\Phi\big(c(\eta + u)\big) = P(Z - cu \le c\eta)$$

The left side of the inequality is normal with variance
<span class="lc-nowrap">\(1 + c^2 \sigma^2\),</span> so

$$\operatorname{E}\,F(\eta + u) \approx F\left(\frac{\eta}{\sqrt{1 + c^2 \sigma^2}}\right)$$

Since <span class="lc-nowrap">\(c^2 \approx 0.346\),</span> an effect \(\beta\) for one person shows on average
as about

$$\beta_{\text{average}} \approx \frac{\beta}{\sqrt{1 + 0.346\,\sigma^2}}$$

A check by numerical integration, with \(\beta = 1\) around the middle of the
curve, gives 0.61 for
<span class="lc-nowrap">\(\sigma = 2\),</span> where the formula says 0.65. It is
close for small \(\sigma\) and runs a little high for large ones.

This assumes a shift in level only. Where the effect differs between people too,
as with our real words, the spread is not the same for both kinds of word, and it
is safer to integrate each one and compare.

Averaged over its own crowd, the mixed model gives
95.8 and 97.0 per cent
correct and an odds ratio of 1.43, close to
what was observed.

{{% lectures/code %}}

``` r
average <- function(eta, sigma) {
  integrate(function(u) plogis(eta + u) * dnorm(u, sd = sigma),
            -Inf, Inf)$value
}
spreads <- c(0.5, 1, 2, 4)
round(rbind(sigma = spreads,
  exact = sapply(spreads, function(s)
    qlogis(average(0.5, s)) - qlogis(average(-0.5, s))),
  formula = 1 / sqrt(1 + 0.346 * spreads^2)), 3)
```

             [,1]  [,2]  [,3]  [,4]
    sigma   0.500 1.000 2.000 4.000
    exact   0.945 0.828 0.607 0.365
    formula 0.959 0.862 0.648 0.391

``` r
V <- VarCorr(personal)$person
sigma <- sqrt(c(V[1, 1], sum(V))) # made-up, real
both_kinds <- c(average(fixef(personal)[[1]], sigma[1]),
  average(sum(fixef(personal)), sigma[2]))
round(c(sigma = sigma, correct = 100 * both_kinds,
        odds_ratio = exp(diff(qlogis(both_kinds)))), 2)
```

        sigma1     sigma2   correct1   correct2 odds_ratio 
          0.60       0.87      95.78      97.01       1.43 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
time <- seq(-5, 5, length.out = 101)
shift <- qnorm((1:9) / 10, sd = 2) # nine people, middle one is 0
each_curve <- data.frame(
  time = rep(time, 9), person = rep(1:9, each = 101),
  chance = plogis(rep(time, 9) + rep(shift, each = 101)))
everyone <- data.frame(time = time, chance = sapply(time,
  function(t) mean(plogis(t + qnorm(ppoints(1000), sd = 2)))))
ggplot(each_curve, aes(time, 100 * chance)) +
  geom_line(aes(group = person), colour = "#b4b7ba") +
  geom_line(data = each_curve[each_curve$person == 5, ],
            linetype = "dashed", linewidth = 0.8) +
  geom_line(data = everyone, colour = "#0f7981",
            linewidth = 1.5) +
  labs(x = "Time the word is shown (invented units)",
       y = "Chance of a correct answer (%)")
```

``` r
words$real <- as.integer(words$stimulus == "word")
crude <- glm(correct ~ real, family = binomial, data = words)
log_or <- coef(crude)[["real"]] # average over people
se_log <- c(alone = summary(crude)$coefficients["real", 2],
            blocks = NA)
# block errors for a yes-or-no model
X <- model.matrix(crude)
p <- fitted(crude)
bread <- solve(crossprod(X * (p * (1 - p)), X))
totals <- rowsum(X * (words$correct - p), words$person)
V <- bread %*% crossprod(totals) %*% bread * 25 / 24
se_log["blocks"] <- sqrt(V["real", "real"])
p_alone <- summary(crude)$coefficients["real", 4]
p_blocks <- 2 * pt(-abs(log_or / se_log[["blocks"]]), 24)
personal <- glmer(correct ~ real + (real | person),
                  family = binomial, data = words)
log_or_person <- fixef(personal)[["real"]]
round(c(average = exp(log_or), person = exp(log_or_person)), 2)
```

    average  person 
       1.47    1.71 

``` r
round(se_log, 3)
```

     alone blocks 
     0.128  0.246 

``` r
signif(c(alone = p_alone, blocks = p_blocks), 2)
```

     alone blocks 
    0.0027 0.1300 

{{% lectures/then %}}
Estimating equations in twenty lines
{{% /lectures/then %}}
{{% lectures/then %}}
Why the average curve is flatter
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> No. If a hundred readings of ten people hang together as these answers do, they
> are worth about 28 for an average over people. Comparing each person with themselves gets more out of
> them, but it is still the people you count. Report how many people and how many
> readings, and compute the error in blocks of people.

The 28 belongs to these reaction times. Blood pressure
or a questionnaire has a correlation of its own, to be estimated.

Readings of one person hang together. So do the months of one country: this
month's dengue cases say much about next month's. That helps with the next
question, how many beds to keep free: [Same as Last
Year?](/lectures/statistics/time/)

[^1]: `words.csv`, the lexical decision part of the data set `fhch2010` of
    the R package `afex` (GPL);
    [download the file](/lectures/data/words.csv). The experiment: Freeman, E.,
    Heathcote, A., Chalmers, K., & Hockley, W. (2010). Item effects in
    recognition memory for words. *Journal of Memory and Language*, 62(1),
    1-18. <https://doi.org/10.1016/j.jml.2009.09.004>

[^2]: Williams, R. L. (2000). A note on robust variance estimation for
    cluster-correlated data. *Biometrics*, 56(2), 645-646. A short proof that the
    estimator, long used in surveys, applies widely.
    <https://doi.org/10.1111/j.0006-341X.2000.00645.x>

[^3]: Cameron, A. C., & Miller, D. L. (2015). A practitioner's guide to
    cluster-robust inference. *Journal of Human Resources*, 50(2), 317-372. It
    gives this correction, two-way clustering, and what goes wrong with few
    clusters: at least use a correction and a t distribution, and expect some
    excess of false alarms even then. <https://doi.org/10.3368/jhr.50.2.317>

[^4]: Ogedegbe, G., et al. (2018). Health insurance coverage with or without
    a nurse-led task shifting strategy for hypertension control: A pragmatic
    cluster randomized trial in Ghana. *PLOS Medicine*, 15(5), e1002561.
    <https://doi.org/10.1371/journal.pmed.1002561>

[^5]: Liang, K. Y., & Zeger, S. L. (1986). Longitudinal data analysis using
    generalized linear models. *Biometrika*, 73(1), 13-22.
    <https://doi.org/10.1093/biomet/73.1.13>

[^6]: Hubbard, A. E., et al. (2010). To GEE or not to GEE: comparing
    population average and mixed models for estimating the associations between
    neighborhood risk factors and health. *Epidemiology*, 21(4), 467-474. It
    argues for the average; not everybody agrees.
    <https://doi.org/10.1097/EDE.0b013e3181caeb90>
