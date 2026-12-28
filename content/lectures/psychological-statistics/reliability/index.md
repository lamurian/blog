---
title: Ask Again Tomorrow
description: >-
  One patient scores 8 on a depression questionnaire and 12 a week later. Before
  we call that worse, we ask how much the ruler wobbles: again tomorrow, again
  with other questions, and again through another person.
date: 2023-08-05T00:00:00.000Z
weight: 60
tags:
  - psychology
  - reliability
  - r
math: true
aliases:
  - /lectures/stats-in-psych/reliability/
  - /lectures/stats-in-psych/reliability/slide/
params:
  kind: lecture
---


The doctor lays two sheets on the table. "Same patient, same nine questions, one
week apart. First 8, now 12. That is worse."

The psychologist does not reach for the sheets. "Do you own a bathroom scale?
Step on it, step off, and step on again."

A loose scale says 70 kilograms, then 72. Before we read a change in a person, we
must know how far the ruler moves by itself. The numbers at this [heart
clinic](/lectures/psychological-statistics/constructs/) are your job.
**If we asked again, would we get the same number?** We can ask on another day,
with other questions, or through another person.

The nine questions are the **PHQ-9**, about symptoms of depression in the last
two weeks. They add up to a depression score from 0 to 27, where higher means
more symptoms and 10 to 14 is usually called moderate. It is a screening score
and not a diagnosis.

## Two mornings, two numbers

Both sheets come from the [practice
trial](/lectures/psychological-statistics/constructs/#is-three-points-a-lot) of
counselling against friendly phone calls.[^1] Each patient filled in the
PHQ-9 once, and again a week later, before anything was done. This is called
**test-retest**.

{{% lectures/keynumber %}}
73
<!--slot-->

of 302 patients moved by 4 points or more in that week, with nothing
done to them. That is about one in 4.

{{% /lectures/keynumber %}}

So patient 187, who went from 8 to 12, is one of many. The average of all
patients hardly moved, from 12.2 to
12.0, although single patients went up and down.

{{% lectures/code %}}

``` r
th <- read.csv("../../data/therapy.csv") # SIMULATED
w0 <- th[th$week == 0, ]
change <- w0$phq - w0$phq_screen
w0[w0$patient == 187, c("patient", "phq_screen", "phq")]
```

         patient phq_screen phq
    2406     187          8  12

``` r
table(cut(abs(change), c(-1, 1, 3, 30),
          labels = c("0 or 1", "2 or 3", "4 or more")))
```

       0 or 1    2 or 3 4 or more 
          130        99        73 

{{% /lectures/code %}}

## Correlation does not notice a shift

The obvious way to compare the two weeks is a
[correlation](/lectures/biostatistics/cor/), which says how closely two lists of
numbers rise together, 1 being perfect. Now suppose that in the second week every
patient had scored 3 points higher.

The correlation is 0.70 both times. It asks
only whether those who were high the first time are high again. A scale that always adds 3 kilograms correlates perfectly
with a correct one.

A picture does notice. For each patient, take the **difference** between the two
scores and set it against their **average**.

<figure id="fig-agree">
<img src="figures/fig-agree-1.svg" alt="Two panels of dots forming a wide horizontal band. In the left panel the solid line of the average difference lies at zero and the dashed limits near plus and minus 6. In the right panel the whole band sits 3 points higher." loading="lazy">
<figcaption>Figure 1: Practice trial (simulated). About 95 in 100 patients fall between the dashed lines. The solid line is the average difference and the triangle is patient 187. Dots are nudged apart.</figcaption>
</figure>

On the left of <a href="#fig-agree" class="quarto-xref">Figure 1</a> the dots scatter around zero, about as widely at low
scores as at high ones. Most differ by less than
6 points. On the right the whole cloud has moved up.

{{% lectures/code %}}

``` r
first <- w0$phq_screen
second <- w0$phq
c(as_recorded = cor(first, second),
  shifted = cor(first, second + 3))
```

    as_recorded     shifted 
      0.7025937   0.7025937 

``` r
library(ggplot2)
panels <- c("As recorded", "Second 3 higher")
pairs <- do.call(rbind, lapply(1:2, function(i) {
  s <- second + c(0, 3)[i]
  data.frame(panel = panels[i], patient = w0$patient,
             mean = (first + s) / 2, diff = s - first)
}))
lines <- do.call(rbind, lapply(panels, function(p) {
  d <- pairs$diff[pairs$panel == p]
  data.frame(panel = p, at = mean(d) + c(-1.96, 0, 1.96) * sd(d),
             kind = c("limit", "average", "limit"))
}))
ggplot(pairs, aes(mean, diff)) +
  geom_hline(data = lines, aes(yintercept = at, linetype = kind),
             show.legend = FALSE) +
  geom_point(alpha = 0.4, position = position_jitter(
    width = 0.2, height = 0.2, seed = 1)) +
  geom_point(data = pairs[pairs$patient == 187, ], shape = 17,
             size = 4, colour = "#8a4b00") +
  scale_linetype_manual(values = c(average = "solid",
                                   limit = "dashed")) +
  facet_wrap(~panel) +
  labs(x = "Average of the two scores",
       y = "Second score minus first")
```

{{% /lectures/code %}}

## A number that notices

Think of telling people apart in a shaky photograph. If they stand far apart
compared with the shake, you know who is who. Shoulder to shoulder, the same
shake mixes them up.

The **intraclass correlation**, or ICC, is built on this. It is near 1 when
patients differ far more from each other than each differs from one week to the
next, and near 0 when two sheets of one person are no more alike than sheets of
two people.

The ICC can count a shift of everybody as an error, called **absolute agreement**, or
forgive it. We compare patients with their own earlier scores, so we count
it.[^2] With the 3 added points, absolute agreement falls to
0.56, while the forgiving
version stays at
0.70.

{{% lectures/deeper %}}
The ICC by hand, and which line to read
<!--slot-->

The ICC asks how much of all the variation among the sheets comes from patients
really differing. It is built from three **mean squares** of a two-way analysis of variance:
how much patients differ (<span class="lc-nowrap">\(M_p\)),</span> how much the two occasions differ
(<span class="lc-nowrap">\(M_t\)),</span> and what is left over (<span class="lc-nowrap">\(M_r\)).</span> With \(n\) patients and two
occasions,

$$\text{consistency} = \frac{M_p - M_r}{M_p + M_r}$$

Absolute agreement adds the price of a shift to the bottom,

$$s = 2\,(M_t - M_r)/n$$

$$\text{agreement} = \frac{M_p - M_r}{M_p + M_r + s}$$

As recorded, both are 0.70,
since the two weekly averages were almost equal. The simulated patients have no
memory, so they cannot show what remembering would do.

In practice people call `psych::ICC`, which prints six lines. These are the six
for the shifted scores.

<div class="table-scroll">

| Line  | Score          | Occasions           |  ICC |
|:------|:---------------|:--------------------|-----:|
| ICC1  | one sheet      | occasions not named | 0.50 |
| ICC2  | one sheet      | shift counts        | 0.56 |
| ICC3  | one sheet      | shift forgiven      | 0.70 |
| ICC1k | average of two | occasions not named | 0.67 |
| ICC2k | average of two | shift counts        | 0.71 |
| ICC3k | average of two | shift forgiven      | 0.83 |

</div>

Choosing the line takes two decisions.[^3] The clinic uses one sheet, so
take a "single" line. The lines ending in `k` describe the average of both
sheets, and look better. And a shift is an error when we compare a score with an
earlier one, so take absolute agreement, as Koo and Li advise for any test and
retest. That is `ICC2`. (`ICC3` is consistency, and `ICC1` suits designs where
one occasion cannot be told from another. Koo and Li call the retest model
"mixed" where `psych` says "random", and note that the formula is the same.)

{{% /lectures/deeper %}}

As recorded, the ICC is 0.70. Plausible
values run from
0.64 to
0.76 (a 95% confidence interval).
Koo and Li suggest reading that whole range: below 0.5 is poor, 0.5 to 0.75
moderate, 0.75 to 0.9 good, above 0.9
excellent. Ours is moderate, and only just reaches good.

All this takes for granted that nobody changed in between, or remembered their
ticks. In the study that introduced the scale, real patients
answered again by telephone within 48 hours. The two scores correlated at 0.84,
with nearly the same average.[^4] An ICC also belongs to a group, and
patients who are much alike are harder to tell apart, so theirs is lower.

{{% lectures/code %}}

``` r
icc <- function(first, second) {
  n <- length(first)
  long <- data.frame(score = c(first, second),
    patient = factor(rep(1:n, 2)),
    time = factor(rep(1:2, each = n)))
  ms <- anova(lm(score ~ patient + time, long))[["Mean Sq"]]
  who <- ms[1]; time <- ms[2]; rest <- ms[3]
  c(consistency = (who - rest) / (who + rest),
    agreement = (who - rest) /
      (who + rest + 2 * (time - rest) / n))
}
round(rbind(as_recorded = icc(first, second),
            shifted = icc(first, second + 3)), 2)
```

                consistency agreement
    as_recorded         0.7      0.70
    shifted             0.7      0.56

``` r
psych::ICC(data.frame(first, second = second + 3), lmer = FALSE)
```

    Call: psych::ICC(x = data.frame(first, second = second + 3), lmer = FALSE)

    Intraclass correlation coefficients 
                             type  ICC   F df1 df2       p lower bound upper bound
    Single_raters_absolute   ICC1 0.50 3.0 301 302 3.2e-21       0.414        0.58
    Single_random_raters     ICC2 0.56 5.7 301 301 1.1e-46       0.069        0.77
    Single_fixed_raters      ICC3 0.70 5.7 301 301 1.1e-46       0.641        0.76
    Average_raters_absolute ICC1k 0.67 3.0 301 302 3.2e-21       0.586        0.74
    Average_random_raters   ICC2k 0.71 5.7 301 301 1.1e-46       0.129        0.87
    Average_fixed_raters    ICC3k 0.83 5.7 301 301 1.1e-46       0.781        0.86

     Number of subjects = 302     Number of Judges =  2
    See the help file for a discussion of the other 4 McGraw and Wong estimates,

``` r
real <- psych::ICC(data.frame(first, second), lmer = FALSE)
shown <- c("ICC", "lower bound", "upper bound")
round(real$results[2, shown], 2) # our pair, the ICC2 line
```

                         ICC lower bound upper bound
    Single_random_raters 0.7        0.64        0.76

{{% /lectures/code %}}

## Ask again with other questions

A retest needs two visits. With one sheet we can still ask whether the nine
questions pull together. The practice trial records only totals, so for this we
turn to students at a medical university in China who answered online in
2021.[^5]

Think of dice. Throw nine and add them, and the totals bunch in the middle,
because a six here is cancelled by a one there. Glue them so that all nine show
the same face, and the totals run from 9 to 54. If people high on one
question tend to be high on the others, their totals spread out in the same
way. **Cronbach's alpha** measures how far a questionnaire has
gone from loose dice, which give about 0, towards glued ones, which give 1.

For the PHQ-9 in these 3,188 students, alpha is
0.86, so the questions pull together well.

{{% lectures/code %}}

``` r
mind <- read.csv("../../data/mind.csv")
# seven stress items are stored reversed, see "You Cannot Weigh Sadness"
pressed <- mind[paste0("pss", 1:14)]
turned <- c(4, 5, 6, 7, 9, 10, 13)
pressed[turned] <- 6 - pressed[turned]
same_button <- apply(pressed, 1, function(x) length(unique(x)) == 1)
too_fast <- mind$phq_sec < 1 | mind$pss_sec < 1
mind <- mind[mind$age >= 18 & mind$age <= 60 &
               !same_button & !too_fast, ]
mind$phq <- rowSums(mind[paste0("phq", 1:9)])
mind$gad <- rowSums(mind[paste0("gad", 1:7)])
mind$isi <- rowSums(mind[paste0("isi", 1:7)])
mind$stress <- rowSums(mind[paste0("pss", 1:14)]) - 14 # 0 to 56
```

``` r
items <- mind[paste0("phq", 1:9)]
a <- psych::alpha(items)
round(a$total[c("raw_alpha", "average_r")], 2)
```

     raw_alpha average_r
          0.86       0.4

``` r
round(cbind(a$item.stats[c("mean", "r.drop")],
            alpha_without = a$alpha.drop$raw_alpha), 2)
```

         mean r.drop alpha_without
    phq1 0.58   0.66          0.84
    phq2 0.48   0.66          0.84
    phq3 0.47   0.59          0.85
    phq4 0.53   0.70          0.83
    phq5 0.34   0.57          0.85
    phq6 0.41   0.64          0.84
    phq7 0.38   0.58          0.85
    phq8 0.16   0.49          0.85
    phq9 0.07   0.39          0.86

``` r
alpha_of <- function(x) {
  k <- ncol(x)
  apart <- sum(sapply(x, var))  # the variances, added up
  together <- var(rowSums(x))   # the variance of the sum
  k / (k - 1) * (1 - apart / together)
}
c(apart = sum(sapply(items, var)), together = var(rowSums(items)))
```

       apart together 
     2.98534 12.62867 

``` r
scales <- list(PHQ9 = paste0("phq", 1:9),
  GAD7 = paste0("gad", 1:7), ISI = paste0("isi", 1:7),
  stress = paste0("pss", 1:14))
alphas <- sapply(scales, function(s) alpha_of(mind[s]))
round(alphas, 2)
```

      PHQ9   GAD7    ISI stress 
      0.86   0.89   0.86   0.85 

{{% /lectures/code %}}

## A high alpha can hide a lot

The stress scale has an odd member. Its twelfth question, about thinking of
things that had to be done, has a correlation of -0.08
with the sum of the other 13, so it does not go with them at all. Alpha is still
0.85. We keep the question, as the scale is
published.

We can push this further by letting the computer make 1,000 people with two
traits that have nothing to do with each other, and asking ten questions about
each trait. The two sets of ten do not correlate, yet all twenty together have an
alpha of 0.81. So a high alpha does not show that
the questions measure one thing.

Sijtsma says that alpha is unrelated to the internal structure
of a test.[^6] Part of the reason is length. Alpha climbs as questions are
added, even when they go together no more closely than before.

{{% lectures/code %}}

``` r
stress <- mind[paste0("pss", 1:14)]
with_rest <- cor(stress$pss12, rowSums(stress[-12]))
c(item12_with_rest = with_rest, alpha_14 = alpha_of(stress),
  alpha_13 = alpha_of(stress[-12])) |> round(2)
```

    item12_with_rest         alpha_14         alpha_13 
               -0.08             0.85             0.87 

``` r
set.seed(2026) # simulated people
one <- rnorm(1000)
other <- rnorm(1000)
ask <- function(trait) {
  sapply(1:10, function(i) trait + rnorm(1000, sd = 1.2))
}
x <- data.frame(ask(one), ask(other))
c(first_ten = alpha_of(x[1:10]), second_ten = alpha_of(x[11:20]),
  all_twenty = alpha_of(x),
  r_between = cor(rowSums(x[1:10]), rowSums(x[11:20]))) |>
  round(2)
```

     first_ten second_ten all_twenty  r_between 
          0.87       0.86       0.81      -0.03 

``` r
heap <- mind[c(scales$PHQ9, scales$GAD7, scales$ISI)]
average_r <- function(x) mean(cor(x)[lower.tri(cor(x))])
sapply(list(PHQ9 = items, all23 = heap), function(x) {
  c(questions = ncol(x), average_r = average_r(x),
    alpha = alpha_of(x))
}) |> round(2)
```

              PHQ9 all23
    questions 9.00 23.00
    average_r 0.40  0.38
    alpha     0.86  0.93

{{% /lectures/code %}}

## Omega gives each question its own weight

Alpha treats every question as an equally good witness. They seldom are.
**McDonald's omega** supposes one hidden quantity behind the answers, and lets
each question follow it more or less closely. For the PHQ-9 omega is
0.86 and alpha
0.86. Here the fuss makes no difference.

{{% lectures/deeper %}}
Alpha by hand, question by question, and omega
<!--slot-->

Alpha is counted from **variances**: the variance is the
[standard deviation](/lectures/biostatistics/intro/) multiplied by itself. For
the PHQ-9 it takes four steps.

1.  Add up the variances of the nine questions, one by one:
    2.985.
2.  Take the variance of the total score:
    12.629. Loose dice would give about the
    same number as step 1.
3.  One minus the first over the second:
    0.764.
4.  Stretch by 9/8, so that nine glued dice would give exactly 1. The result is
    0.86.

With \(k\) questions, \(s_i^2\) the variance of question \(i\) and \(s_X^2\)
that of the total,

$$\alpha = \frac{k}{k-1}\left(1 - \frac{\sum s_i^2}{s_X^2}\right)$$

With standardised questions, alpha depends on only two things, the number of
questions and their average correlation <span class="lc-nowrap">\(\bar r\):</span>

$$\alpha = \frac{k\,\bar r}{1 + (k-1)\,\bar r}$$

The course's scales for anxiety, insomnia and stress have alphas from
0.85 to 0.89, much as
the PHQ-9.

Put the depression, anxiety and insomnia questions into one heap of 23. Their
average correlation is 0.38, *lower* than the
0.40 of the PHQ-9, yet alpha is *higher*:
0.93. Nobody would call 23 questions about three
complaints a purer measure than nine about one.

<figure id="fig-length">
<img src="figures/fig-length-1.svg" alt="Three rising curves that flatten out, for average correlations 0.1, 0.2 and 0.4. Higher correlation gives a higher curve, and every curve climbs as questions are added. The points at 9 and 23 questions lie close to the top curve." loading="lazy">
<figcaption>Figure 2: Alpha by the formula, against the number of questions, for three average correlations. The two points are the students’ PHQ-9 and the heap of 23 questions.</figcaption>
</figure>

In <a href="#fig-length" class="quarto-xref">Figure 2</a>, every added question pushes alpha up.

{{% lectures/table %}}
<div class="table-scroll">

| Question                   | With the rest | Loading |
|:---------------------------|--------------:|--------:|
| little interest            |          0.66 |    0.73 |
| feeling down               |          0.66 |    0.73 |
| sleep                      |          0.59 |    0.63 |
| tired                      |          0.70 |    0.77 |
| appetite                   |          0.57 |    0.61 |
| feeling a failure          |          0.64 |    0.69 |
| concentration              |          0.58 |    0.62 |
| slow or restless           |          0.49 |    0.52 |
| better off dead, self-harm |          0.39 |    0.41 |

</div>
<!--slot-->
The nine questions in the students' answers. Question 9 is at the bottom of both.
{{% /lectures/table %}}

"With the rest" is the correlation of a question with the sum of the other
eight. Leaving out any one question puts alpha between
0.83 and
0.86. Question 9, about thoughts of
being better off dead or of hurting oneself, goes least with the others. That is
no reason to remove it. Few students answered above 0, an answer that in a real
clinic is followed up by a person the same day.

A **one-factor model** gives each question a **loading**: how closely it follows
the hidden quantity. The loadings run from
0.41 to
0.77. Omega is the share of the variation
in the sum that the hidden quantity accounts for. With loadings \(\lambda_i\)
and left-over variances <span class="lc-nowrap">\(\psi_i\),</span> both from correlations,

$$\omega = \frac{\left(\sum \lambda_i\right)^2}{\left(\sum \lambda_i\right)^2 + \sum \psi_i}$$

Working from correlations acts as if every question had the same spread. In
`psych::omega`, read `omega.tot`. With one factor the function also warns that
its "hierarchical" omega means nothing, so the code silences it.
`psych::alpha` warns on the stress scale, and suggests reversing question 12.

When the assumptions of alpha fail, such as equal loadings, alpha is in many
circumstances too low, and McNeish argues for moving on.[^7] Flora shows
that there are several omegas, and that the right one depends on the model that
fits.[^8] How to test whether a model fits is the subject of [Now Commit to
It](/lectures/psychological-statistics/cfa/).

{{% lectures/code %}}

``` r
grid <- expand.grid(k = 2:40, r = c(0.1, 0.2, 0.4))
grid$alpha <- with(grid, k * r / (1 + (k - 1) * r))
ours <- data.frame(k = c(9, 23),
  alpha = c(alpha_of(items), alpha_of(heap)),
  label = c("PHQ-9", "23 questions"))
ggplot(grid, aes(k, alpha)) +
  geom_line(aes(linetype = factor(r), colour = factor(r)),
            linewidth = 1) +
  geom_point(data = ours, size = 3, colour = "black") +
  geom_text(data = ours, aes(label = label), nudge_y = 0.07) +
  scale_colour_manual(values = c("#9aa0a6", "#8a4b00",
                                 "#0f7981")) +
  labs(x = "Number of questions", y = "Alpha",
       linetype = "Average correlation",
       colour = "Average correlation")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
f <- factanal(items, factors = 1)
round(f$loadings[, 1], 2)
```

    phq1 phq2 phq3 phq4 phq5 phq6 phq7 phq8 phq9 
    0.73 0.73 0.63 0.77 0.61 0.69 0.62 0.52 0.41 

``` r
common <- sum(f$loadings)^2
common / (common + sum(f$uniquenesses)) # omega, by hand
```

    [1] 0.860281

``` r
o <- suppressWarnings(suppressMessages(
  psych::omega(items, nfactors = 1, plot = FALSE)))
o$omega.tot
```

    [1] 0.8609875

{{% lectures/then %}}
Alpha by hand, question by question, and omega
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ask somebody else

Sometimes the answer comes from another person. In a study of 1971, each of 30
psychiatric patients got a diagnosis from six raters.[^9] People who guess
agree sometimes, so plain agreement flatters. **Kappa** asks how much
of the room above guessing the raters won. It is 0 when they do no better than
guessing and 1 when they always agree.

Here, in Fleiss' version for many raters, kappa is
0.43, with a rough 95% interval from 0.32 to
0.53. That is clearly better than chance
and far from complete. In
44% of pairs, two raters gave the
same patient different diagnoses.

{{% lectures/deeper %}}
Kappa for two raters, and for six
<!--slot-->

**Cohen's kappa** is for two raters. With \(p_o\) the share of patients on whom
they agree and \(p_e\) the share that chance would give,

$$\kappa = \frac{p_o - p_e}{1 - p_e}$$

The first two columns of labels agree on 73% of
patients, where chance would give 24%, so kappa is
0.65. Take this only as an illustration. In this
study the raters differed from patient to patient, so the first column is not a
person. Across all 15 pairs of columns, kappa runs from
0.08 to 0.86.

**Fleiss' kappa** was made for six raters who may differ from patient to
patient.[^10] It counts, for each
patient, the share of pairs of ratings that agree, and compares the average with
chance: 56% of pairs agree here, where
chance would give 22%. Our R setup has
no package for it, and it takes a few lines. The interval is a
[**bootstrap**](/lectures/statistics/bootstrap/): draw new samples of 30 patients from these 30, 2,000 times, and
see how kappa varies. The labels in [the file](/lectures/data/diagnoses.csv) are
depression, neurosis, personality disorder, schizophrenia and other, and some,
such as neurosis, are no longer used.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
dx <- read.csv("../../data/diagnoses.csv")
labels <- sort(unique(unlist(dx[-1])))
cohen <- function(a, b) {
  both <- table(factor(a, labels), factor(b, labels))
  agree <- sum(diag(both)) / sum(both)
  chance <- sum(rowSums(both) * colSums(both)) / sum(both)^2
  c(agree = agree, chance = chance,
    kappa = (agree - chance) / (1 - chance))
}
two <- cohen(dx$rater1, dx$rater2)
round(two, 2)
```

     agree chance  kappa 
      0.73   0.24   0.65 

``` r
every <- combn(6, 2, function(j) {
  cohen(dx[[j[1] + 1]], dx[[j[2] + 1]])[["kappa"]]
})
round(range(every), 2)
```

    [1] 0.08 0.86

``` r
counts <- t(apply(dx[-1], 1,
                  function(x) table(factor(x, labels))))
fleiss <- function(counts) {
  m <- 6 # ratings per patient
  agree <- mean((rowSums(counts^2) - m) / (m * (m - 1)))
  chance <- sum(colMeans(counts / m)^2)
  c(agree = agree, chance = chance,
    kappa = (agree - chance) / (1 - chance))
}
round(fleiss(counts), 2)
```

     agree chance  kappa 
      0.56   0.22   0.43 

``` r
set.seed(2026) # new samples of 30 patients
boot <- replicate(2000, fleiss(counts[sample(30, replace = TRUE),
                                      ])[["kappa"]])
round(quantile(boot, c(0.025, 0.975)), 2)
```

     2.5% 97.5% 
     0.32  0.53 

{{% /lectures/code %}}

## How far must one patient move?

Back to patient 187. A reliability lies between 0 and 1, and the doctor wants
points. The **standard error of measurement**, or SEM, turns one into the other.
It is the typical distance between one score and the person's usual level.
Jacobson and Truax then ask that a change be larger than wobble alone would
usually give.[^11]

{{% lectures/walkthrough id="1" %}}
Is a move from 8 to 12 more than wobble?
<!--slot-->

1.  Take the standard deviation in week 0: how far a patient typically is from
    the average.

    3.89 points

2.  The ICC of 0.70 is the share of
    that spread that is real, counted in squared distances. The square root of
    the rest, times the spread, is the SEM.

    3.89 ×
    \(\sqrt{0.297}\) =
    2.12

3.  A difference of two scores wobbles more than one score, by the square root
    of 2.

    2.12 × 1.41 =
    3.00

4.  Allow for luck. With no real change, only about 5 patients in 100 would
    move further than 1.96 times this.

    3.00 × 1.96 =
    5.88

{{% lectures/result %}}

Scores are whole numbers, so we believe a change from
6 points up. Patient 187 moved
4.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{SEM} = SD \times \sqrt{1 - \text{reliability}}$$

A change divided by the wobble of a difference is the **reliable change
index**, and it counts as reliable beyond 1.96:

$$\text{RCI} = \frac{x_2 - x_1}{\sqrt{2} \times \text{SEM}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
reliability <- c(alpha_students = alpha_of(items),
                 retest_trial = icc(first, second)[["agreement"]])
sem <- sd(w0$phq) * sqrt(1 - reliability)
round(cbind(reliability, sem, band = 1.96 * sem,
            change = 1.96 * sqrt(2) * sem), 2)
```

                   reliability  sem band change
    alpha_students        0.86 1.46 2.86   4.05
    retest_trial          0.70 2.12 4.16   5.88

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That threshold is close to the dashed limits of <a href="#fig-agree" class="quarto-xref">Figure 1</a>. Around one score, a rough 95% band reaches 1.96 SEMs each way. A score of 8 fits
a usual level of about 4 to
12, and 12 one of about
8 to
16. **A loose ruler alone could have
produced these two sheets.**

A change smaller than the wobble does not show that a patient changed, and it
does not show that they stayed the same. One SEM for everybody is also a
simplification, since a score can be surer in one part of the scale than in
another, as [a later chapter](/lectures/psychological-statistics/irt/) shows.

## The practice trial, patient by patient

A change can be real and still leave somebody unwell. So Jacobson and Truax call
a patient recovered only after a change large enough to believe that also ends
in the healthy range. "Recovered" is their word, not a diagnosis. We take **below 10**, a cut that
agreed well with interviews in the study of the scale.

In <a href="#fig-change" class="quarto-xref">Figure 3</a>, "better" means a reliable fall without crossing from 10 or more
to below 10. Only patients who began at 10 or more can recover.

<figure id="fig-change">
<img src="figures/fig-change-1.svg" alt="Two scatter plots, phone calls and counselling, of week 12 against week 0 scores. Most patients lie inside a diagonal band of no reliable change. Below the band, recovered patients, drawn as triangles, sit in the lower right area and are more numerous under counselling. A few crosses above the band, in the phone calls panel only, are patients who became worse." loading="lazy">
<figcaption>Figure 3: Practice trial (simulated). Between the dashed lines a change is too small to believe. Dotted lines mark 10. Dots are nudged apart.</figcaption>
</figure>

Of those who started at 10 or more and stayed, 36 of
86 counselled patients recovered in the practice trial,
against 17 of 74 with phone calls. Another
70 patients left before week 12 and are in neither
count.

In both arms most patients show no clear change, which leaves open whether
anything happened to them. The average of a hundred patients is much steadier
than one. A high score also tends to fall next time by luck alone, which is why
we compare the two arms.

{{% lectures/code %}}

``` r
w12 <- th[th$week == 12, c("patient", "phq")]
trial <- merge(w0[c("patient", "arm", "phq")], w12,
  by = "patient", suffixes = c("_0", "_12"))
done <- trial[!is.na(trial$phq_12), ]
classify <- function(need) {
  fall <- done$phq_0 - done$phq_12
  crossed <- done$phq_0 >= 10 & done$phq_12 < 10
  status <- ifelse(fall > need, "better", "unclear")
  status[fall > need & crossed] <- "recovered"
  status[fall < -need] <- "worse"
  factor(status, c("recovered", "better", "unclear", "worse"))
}
need <- 1.96 * sqrt(2) * sem
done$status <- classify(need[["retest_trial"]])
table(done$arm, done$status) # retest ICC
```

                 
                  recovered better unclear worse
      calls              17      7      82     4
      counselling        36     18      68     0

``` r
table(done$arm, classify(need[["alpha_students"]])) # alpha
```

                 
                  recovered better unclear worse
      calls              17     16      73     4
      counselling        43     21      58     0

``` r
limit <- need[["retest_trial"]]
shown_as <- c("recovered", "better", "no clear change", "worse")
ggplot(done, aes(phq_0, phq_12, colour = status,
                 shape = status)) +
  geom_abline(slope = 1, intercept = c(-limit, limit),
              linetype = "dashed") +
  geom_hline(yintercept = 9.5, linetype = "dotted") +
  geom_vline(xintercept = 9.5, linetype = "dotted") +
  geom_point(size = 2, position = position_jitter(
    width = 0.25, height = 0.25, seed = 1)) +
  facet_wrap(~arm, labeller = as_labeller(
    c(calls = "Phone calls", counselling = "Counselling"))) +
  coord_fixed() +
  scale_colour_manual(labels = shown_as, values = c("#0f7981",
      "#161c26", "#80868d", "#8a4b00")) +
  scale_shape_manual(labels = shown_as,
                     values = c(17, 15, 1, 4)) +
  guides(colour = guide_legend(nrow = 2),
         shape = guide_legend(nrow = 2)) +
  labs(x = "PHQ-9 at week 0", y = "PHQ-9 at week 12",
       colour = NULL, shape = NULL)
```

``` r
high <- done[done$phq_0 >= 10, ] # only they can "recover"
rec <- tapply(high$status == "recovered", high$arm, sum)
of <- table(high$arm)
rbind(recovered = rec, started_at_10_or_more = of)
```

                          calls counselling
    recovered                17          36
    started_at_10_or_more    74          86

{{% /lectures/code %}}

## A loose ruler hides what is there

Low reliability does more than blur one patient. It weakens every relation we
try to see. Add invented noise to the students' scores, as wide as their own
spread, and watch the correlation of depression with stress.

It drops from 0.65 to
0.47 with one loose ruler, and to
0.34 with two.

The original scores are not perfect either. A classic correction divides the
correlation by the square root of both reliabilities, and lifts it from
0.65 to
0.76, if those
reliabilities are right. [Arrows Between Things
Unseen](/lectures/psychological-statistics/sem/) builds this into the model itself.

{{% lectures/code %}}

``` r
set.seed(2026) # the noise is invented
noisy <- function(x) x + rnorm(length(x), sd = sd(x))
phq_loose <- noisy(mind$phq)
stress_loose <- noisy(mind$stress)
c(as_they_are = cor(mind$phq, mind$stress),
  one_loose = cor(phq_loose, mind$stress),
  both_loose = cor(phq_loose, stress_loose)) |> round(2)
```

    as_they_are   one_loose  both_loose 
           0.65        0.47        0.34 

``` r
corrected <- function(x, y) {
  cor(rowSums(mind[x]), rowSums(mind[y])) /
    sqrt(alpha_of(mind[x]) * alpha_of(mind[y]))
}
c(phq_stress = corrected(scales$PHQ9, scales$stress),
  phq_gad = corrected(scales$PHQ9, scales$GAD7)) |> round(2)
```

    phq_stress    phq_gad 
          0.76       0.87 

{{% /lectures/code %}}

## Steady and wrong

Age is perfectly repeatable and no measure of depression. **Validity** asks
whether a score means what we say it means. One check is whether it goes with
what it should, and not with what it should not.

{{% lectures/table %}}
<div class="table-scroll">

| Compared with the PHQ-9     | Correlation |
|:----------------------------|------------:|
| Anxiety                     |        0.76 |
| Insomnia                    |        0.64 |
| Stress                      |        0.65 |
| Age                         |       -0.02 |
| Seconds spent on a question |        0.26 |

</div>
<!--slot-->
The students' scores also go with the time they took.
{{% /lectures/table %}}

A depression score should go with anxiety, insomnia and stress, and it does. Age
says little, with students mostly of one age. We did not ask for the last row,
in which students with a score of 0 answered faster. Ticking "not at all" may need less
thought, or some did not think at all. These data cannot say.

Corrected for reliability, the correlation with anxiety is
0.87, high enough that the
two may be one distress under two names. Stronger evidence of validity comes from
an independent interview, as in the study of the scale.

It is easy to hear "alpha is 0.86,
so the scale is valid", or its cousin, "so it measures one thing". Neither
follows. Alpha only says that the questions vary together enough for their sum
to be fairly
consistent, in these people, at one sitting.

{{% lectures/deeper %}}
For the paper
<!--slot-->

When you report a reliability, say which one, in which people, and in which
form.

> In a simulated trial (*n* = 302), one-week test-retest reliability of
> the PHQ-9 was ICC = 0.70 (two-way, absolute
> agreement, single measure; 95% CI
> 0.64 to
> 0.76), with a standard error of
> measurement of 2.1 points. A change of
> 6 points or more was counted as reliable.

In the study of the scale, a score of 10 or more picked up 88 in 100 people
whom an interview found to have major depression (the sensitivity), and cleared
88 in 100 without it (the specificity). Other cuts are possible, so choose yours
before you look.

{{% lectures/table %}}
<div class="table-scroll">

| After 12 weeks            | Counselling | Phone calls |
|:--------------------------|------------:|------------:|
| Recovered                 |          36 |          17 |
| Better, but not recovered |          18 |           7 |
| No clear change           |          68 |          82 |
| Worse                     |           0 |           4 |

</div>
<!--slot-->
Practice trial (simulated), patients who stayed. No clear change is the largest group.
{{% /lectures/table %}}

For the students: "internal consistency of the PHQ-9 was alpha =
0.86 and omega =
0.86 (one factor, *n* =
3,188)".

For change over time, prefer the retest figure. Alpha comes from one sitting and
cannot see a bad night or a good week. With the students' alpha, a change of
5 points would do. Say which
one you used, because it moves the counts. With alpha in place of the retest ICC, recovered counselled patients
rise from
36 to
43.
The patients are the same. Only our belief about the ruler moved. Jacobson and
Truax use test-retest reliability in their worked example. A published alpha
also comes from other people with another spread. [How Big Is a
Point?](/lectures/psychological-statistics/effect/) used a published 5 points for one
patient; our retest asks for more.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
others <- mind[c("gad", "isi", "stress", "age", "phq_sec")]
round(sapply(others, cor, mind$phq), 2)
```

        gad     isi  stress     age phq_sec 
       0.76    0.64    0.65   -0.02    0.26 

``` r
tapply(mind$phq_sec, mind$phq == 0, median) # seconds a question
```

    FALSE  TRUE 
     3.71  2.16 

{{% /lectures/code %}}

## The two sheets again

{{% lectures/takeaway %}}

A move of 4 points in one patient is inside what this score does by itself. In
the practice trial's retest it takes
6 points before we believe a
change.

{{% /lectures/takeaway %}}

"So is this patient worse?" asks the doctor, with the 8 and the 12 still on the
table. You say that the two sheets cannot tell, either way. "Then somebody should
ask the patient how the week went," says the psychologist.

[^1]: Simulated by the script
    [`therapy.R`](/lectures/data/therapy.R) from `heart.csv`: Janosi, A.,
    Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>,
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The
    [simulated file](/lectures/data/therapy.csv).

[^2]: Koo, T. K., & Li, M. Y. (2016). A guideline of selecting and reporting
    intraclass correlation coefficients for reliability research. *Journal of
    Chiropractic Medicine*, 15(2), 155-163.
    <https://doi.org/10.1016/j.jcm.2016.02.012>

[^3]: Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: uses
    in assessing rater reliability. *Psychological Bulletin*, 86(2), 420-428.
    <https://doi.org/10.1037/0033-2909.86.2.420>

[^4]: Kroenke, K., Spitzer, R. L., & Williams, J. B. W. (2001). The PHQ-9:
    validity of a brief depression severity measure. *Journal of General
    Internal Medicine*, 16(9), 606-613.
    <https://doi.org/10.1046/j.1525-1497.2001.016009606.x>

[^5]: Su, Z. (2023). *Data from: Temporal dynamics in psychological
    assessments* &#91;Dataset&#93;. Zenodo. <https://doi.org/10.5281/zenodo.10423537>.
    Licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We
    use [a random 4,000 of the 24,292 students](/lectures/data/mind.csv). The
    paper of the data: Su, Z., and others (2024). *Scientific Data*, 11, 1046.
    <https://doi.org/10.1038/s41597-024-03888-8>

[^6]: Sijtsma, K. (2009). On the use, the misuse, and the very limited
    usefulness of Cronbach's alpha. *Psychometrika*, 74(1), 107-120.
    <https://doi.org/10.1007/s11336-008-9101-0>

[^7]: McNeish, D. (2018). Thanks coefficient alpha, we'll take it from
    here. *Psychological Methods*, 23(3), 412-433.
    <https://doi.org/10.1037/met0000144>

[^8]: Flora, D. B. (2020). Your coefficient alpha is probably wrong, but
    which coefficient omega is right? *Advances in Methods and Practices in
    Psychological Science*, 3(4), 484-501.
    <https://doi.org/10.1177/2515245920951747>

[^9]: The data `diagnoses` of the R package irr, GPL (2 or later), which takes
    them from Fleiss (1971), <https://doi.org/10.1037/h0031619>.
    [Our copy](/lectures/data/diagnoses.csv).

[^10]: Fleiss, J. L. (1971). Measuring nominal scale agreement among many
    raters. *Psychological Bulletin*, 76(5), 378-382.
    <https://doi.org/10.1037/h0031619>

[^11]: Jacobson, N. S., & Truax, P. (1991). Clinical significance: a statistical
    approach to defining meaningful change in psychotherapy research. *Journal
    of Consulting and Clinical Psychology*, 59(1), 12-19.
    <https://doi.org/10.1037/0022-006X.59.1.12>
