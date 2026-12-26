---
title: Ask Again Tomorrow
description: >-
  One patient scores 8 on a depression questionnaire and 12 a week later. Before
  we call that worse, we ask how much the ruler wobbles: again tomorrow, again
  with other questions, and again through another person.
date: 2026-12-26T00:00:00.000Z
weight: 60
tags:
  - psychology
  - reliability
  - r
math: true
params:
  kind: lecture
---


The doctor lays two sheets on the table. "Same patient, same nine questions, one
week apart. First 8, now 12. That is worse."

The psychologist does not reach for the sheets. "Do you own a bathroom scale?
Step on it, step off, and step on again."

A loose scale says 70 kilograms, then 72. Before we read a change in a person, we have to know how far the ruler moves by itself.
So this chapter asks one question: **if we asked again, would we get the same
number?** We ask again tomorrow, with other questions, and through another
person.

The nine questions are the **PHQ-9**, about symptoms of depression in the last
two weeks, added to a score from 0 to 27. Higher means more symptoms, and 10 to
14 is usually called moderate. It is a screening score and not a diagnosis. [You
Cannot Weigh Sadness](/lectures/stats-in-psych/constructs/) shows how it is
built.

## Two mornings, two numbers

The patient comes from a trial of counselling for our heart patients, and the
trial is **simulated**. Nobody was randomised and nobody answered these
questions.[^1] The file holds two PHQ-9 scores taken before anything was
done: `phq_screen`, and `phq` in week 0, one week later.

Patient 187 is no freak. Among 302 patients,
73 moved by 4 points or more in that week, about one in
4. Some went up and some went down, and the
average hardly moved: 12.2, then
12.0.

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

The obvious way to compare two occasions is to
[correlate](/lectures/biostatistics/cor/) them. Now suppose that something went
wrong in the second week, and every patient scored 3 points higher.

The correlation is 0.70 both times. It asks
whether patients who were high the first time are high the second time. It does
not ask whether they got *the same number*. A scale that always adds 3 kilograms
correlates perfectly with a correct one.

The picture that does notice puts the **difference** of the two scores against
their **mean**, one dot for each patient.

<figure id="fig-agree">
<img src="figures/fig-agree-1.svg" alt="Two panels of dots forming a wide horizontal band. In the left panel the solid line of the average difference lies at zero and the dashed limits near plus and minus 6. In the right panel the whole band sits 3 points higher." loading="lazy">
<figcaption>Figure 1: SIMULATED patients. Second minus first PHQ-9 score against the mean of the two, as recorded and with 3 points added to every second score. The large triangle is patient 187; dashed lines enclose about 95% of patients.</figcaption>
</figure>

On the left of <a href="#fig-agree" class="quarto-xref">Figure 1</a> the dots scatter around zero, about as widely at low
scores as at high ones. Most patients differ by less than
6 points either way. On the right the whole cloud has
moved up.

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
panels <- c("As recorded", "Second score 3 higher")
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
  labs(x = "Mean of the two scores", y = "Second minus first")
```

{{% /lectures/code %}}

## A number that notices

The number that goes with this picture is the **intraclass correlation**, ICC. It
asks how much of the variation among all the scores comes from patients being
different from each other. It is near 1 when the two sheets of each patient agree,
and near 0 when two sheets of one person are no more alike than sheets of two
people.

It is built from three **mean squares** of a two-way analysis of variance: how
much patients differ, how much the two occasions differ, and what is left over.
We can count the difference between occasions against the scale (**absolute
agreement**) or forgive it (**consistency**).

As recorded, both are 0.70,
since the two averages were almost equal. After the shift, consistency stays at
0.70 and agreement falls to
0.56.

In practice people call `psych::ICC`. Here it is on the shifted scores.

And for our pair as recorded, the one line we need.

Choosing the line takes two decisions.[^2][^3] The clinic uses one sheet,
so take a "Single" line. The lines ending in `k` describe the average of both
sheets, and look better. And a shift is an error when we compare a score with an
earlier one, so take absolute agreement, as Koo and Li advise for any test and
retest. That is `ICC2`. (`ICC3` is consistency, and `ICC1` suits designs where one
occasion cannot be told from another. Koo and Li call the retest model "mixed"
where `psych` says "random", and note that the formula is the same.)

Our pair gives 0.70, 95% confidence interval
0.64 to
0.76. Koo and Li suggest reading the
interval: below 0.5 poor, 0.5 to 0.75 moderate, 0.75 to 0.9 good, above 0.9
excellent. Ours is moderate, and only just reaches good.

A retest assumes that nobody changed in between. Wait too long and people do.
Come back too soon and they may remember their ticks. Our simulated patients
have no memory, so they cannot show that. In the study that introduced the scale, real patients answered at a
clinic and again by telephone within 48 hours, and the two scores correlated at
0.84, with nearly the same average both times.[^4] An ICC also belongs to a
group: among people who are much alike, the same ruler gets a lower one.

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
questions pull together.

The simulated file holds only totals, so we borrow the single answers of
students at a medical university in China, who filled in the
questionnaires online in 2021.[^5] They are not our patients. We clean them as
everywhere in this course.

The usual number is **Cronbach's alpha**. We take three things from the long report of
`psych::alpha`.

- `raw_alpha` is alpha, 0.86 for the
  3,188 students.
- `average_r` is the average correlation between two questions.
- `r.drop` is how well a question goes with the sum of the *other* eight, and
  `alpha_without` is alpha if we removed it.

The ninth question, about thoughts of being better off dead or of hurting
oneself, goes least with the rest. Few students answered above 0. That is no
reason to remove it. In a real clinic an
answer above 0 is followed up by a person the same day.

What does alpha measure? If questions were unrelated, the variance of their sum
would be just the nine variances added up. When people who are high on one are
high on the others, the sum spreads much wider. Alpha is built from that excess.

For the PHQ-9 the nine variances add up to
3.0, and the variance of the sum is
12.6. All four questionnaires land between
0.85 and 0.89.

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

The stress scale has a secret. Its twelfth question asks how often one found
oneself thinking about things that had to be done.

Question 12 correlates -0.08 with the sum of the other
13. It does not go with them at all, and alpha is still
0.85. (`psych::alpha` does warn here, and
suggests reversing the item.) We keep it in the score, as the scale is published,
and we know about it.

It can be worse. Invent 1,000 people with two traits that have **nothing** to do
with each other, and ask ten questions about each.

The two halves do not correlate, yet all twenty questions together have an alpha
of 0.81. **A high alpha does not show that the
questions measure one thing.** Sijtsma puts it bluntly: alpha is unrelated to the
internal structure of a test.[^6]

Part of the reason is length. With standardised questions, alpha depends on only
two things, the number of questions \(k\) and their average correlation
<span class="lc-nowrap">\(\bar r\):</span>

$$\alpha = \frac{k\,\bar r}{1 + (k-1)\,\bar r}$$

Put the depression, anxiety and insomnia questions into one heap of 23.

The heap has a *lower* average correlation and a *higher* alpha,
0.93. Nobody would say that 23 questions about
three complaints are a purer measure than nine about one.

<figure id="fig-length">
<img src="figures/fig-length-1.svg" alt="Three rising curves that flatten out, for average correlations 0.1, 0.2 and 0.4. Higher correlation gives a higher curve, and every curve climbs as questions are added. The points at 9 and 23 questions lie close to the top curve." loading="lazy">
<figcaption>Figure 2: Alpha by the formula, against the number of questions, for three average correlations. The two points are the students’ PHQ-9 and the heap of 23 questions.</figcaption>
</figure>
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

## Omega gives each question its own weight

Alpha treats every question as an equally good witness. They seldom are. A
**one-factor model** supposes one hidden quantity behind the answers, and gives
each question a **loading**: how closely it follows that quantity.
**McDonald's omega** is the share of the variation in the sum that the hidden
quantity accounts for. The code below works from correlations, as if every
question had the same spread.

The loadings run from 0.41 to
0.77, with question 9 at the bottom again. In
`psych::omega`, read `omega.tot`. With one factor the function also warns that
its "hierarchical" omega means nothing, so we silenced it.

Omega is 0.86 and alpha
0.86. Here the fuss makes no difference. When the assumptions of alpha fail, such as
equal loadings, it is in many circumstances too low, and McNeish argues for
moving on.[^7] Flora shows that there are several omegas, and that the
right one depends on the model that fits.[^8] How to
test whether a model fits is the subject of [Now Commit to
It](/lectures/stats-in-psych/cfa/).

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

{{% /lectures/code %}}

## Ask somebody else

Sometimes the number comes from a person. The file `diagnoses.csv` holds
30 psychiatric patients, each given one label by six raters.[^9] It is from 1971,
and so are the labels: depression, neurosis, personality disorder, schizophrenia
and other. Some, such as neurosis, are no longer used.

The first idea is to count how often two columns of labels agree. But two people
who guess will agree sometimes. **Cohen's kappa** asks how much of the room above
chance was won.

The two columns agree on 73% of patients, where
chance would give 24%, so kappa is
0.65. Take this only as an illustration. In this
study the raters differed from patient to patient, so `rater1` is a column and
not a person. Try all 15 pairs of columns.

Depending on the two columns, kappa runs from 0.08
to 0.86.

**Fleiss' kappa** was made for this design.[^10] It counts, for each patient,
the share of pairs of ratings that agree, and compares the average with chance.
Our R setup has no package for it, and it takes a few lines.

Kappa is 0.43, with a rough 95%
bootstrap interval from 0.32 to
0.53. Agreement is clearly better than
chance and far from complete. In
44% of pairs of ratings, two raters
gave the same patient different names.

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

Now back to patient 187. A reliability is a number between 0 and 1, and the
doctor wants points. The **standard error of measurement** (SEM) turns one into
the other. It is the typical distance between a score and the person's usual
level:

$$\text{SEM} = SD \times \sqrt{1 - \text{reliability}}$$

A change compares two scores, and each wobbles. So the wobble of a difference is
\(\sqrt{2}\) times the SEM. A change beyond 1.96 times that would be surprising
if nothing had happened. Jacobson and Truax call a change divided by this wobble
the **reliable change index**.[^11]

Which reliability goes in? We try both, with the SD of the trial at week 0.

`band` is half the width of a rough 95% band around one score. `change` is how far
one patient must move before we believe it. Scores are whole numbers, so with the
retest ICC the move has to be at least
6 points. With alpha,
5 would do. The retest figure,
5.9, is almost the dashed
limit of <a href="#fig-agree" class="quarto-xref">Figure 1</a>, found by another road.

For patient 187, a score of 8 is compatible with a usual level of about
4 to
12, and a score of 12 with about
8 to
16. **A loose ruler alone could have
produced these two sheets.** This does not show that the patient is unchanged. It
says that the sheets alone cannot show a change. Somebody should ask.

For change over time, prefer the retest figure. Alpha comes from one sitting and
cannot see a bad night or a good week, and Jacobson and Truax use test-retest
reliability in their worked example. A published alpha also comes from other
people with another spread. [How Big Is a
Point?](/lectures/stats-in-psych/effect/) used a published 5 points. Our retest
asks for more. And one SEM for everybody is a simplification: [Is a Tired Heart a
Sad Heart?](/lectures/stats-in-psych/irt/) shows that precision differs along the
scale.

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

## The trial, patient by patient

A change can be real and still leave somebody unwell. Jacobson and Truax ask for
two things before calling a patient recovered: a reliable change, and an end in
the range of healthy people. We take **below 10**. In the study of the scale, 10
or more found major depression with a sensitivity and a specificity of 88%,
judged against an interview. Other cuts are possible, so choose yours before you
look.

`better` means reliably better without crossing the line, and `unclear` means no
reliable change. Patients who began below 10 cannot "recover". The second table
uses alpha, and there more patients count as changed: recovered counselled
patients rise from 36
to 43.
The patients are the same. Only our belief about the ruler moved.

<figure id="fig-change">
<img src="figures/fig-change-1.svg" alt="Two scatter plots, calls and counselling, of week 12 against week 0 scores. Most patients lie inside a diagonal band of no reliable change. Below the band, recovered patients, drawn as triangles, sit in the lower right area and are more numerous under counselling. A few crosses above the band, in the calls panel only, are patients who became worse." loading="lazy">
<figcaption>Figure 3: PHQ-9 at week 0 and week 12 in the SIMULATED trial. Dashed lines bound the changes that are not reliable (retest ICC); dotted lines separate scores below 10 from scores of 10 or more. Points are shifted slightly so that they do not hide each other.</figcaption>
</figure>

Of those who started at 10 or more and stayed,
36 of 86 counselled patients recovered,
against 17 of 74 with phone calls. The largest
group in both arms is `unclear`. That does not mean that nothing happened to
them. One patient's change is a small signal on a loose ruler, while the average
of a hundred patients is much steadier. Some falls from high scores are also
luck, which is why we compare arms. And 70 patients
left before week 12 and are in neither table.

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
ggplot(done, aes(phq_0, phq_12, colour = status,
                 shape = status)) +
  geom_abline(slope = 1, intercept = c(-limit, limit),
              linetype = "dashed") +
  geom_hline(yintercept = 9.5, linetype = "dotted") +
  geom_vline(xintercept = 9.5, linetype = "dotted") +
  geom_point(size = 2, position = position_jitter(
    width = 0.25, height = 0.25, seed = 1)) +
  facet_wrap(~arm) +
  coord_fixed() +
  scale_colour_manual(values = c("#0f7981", "#161c26",
                                 "#80868d", "#8a4b00")) +
  scale_shape_manual(values = c(17, 15, 1, 4)) +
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

Low reliability does more than blur one patient. It weakens every relation we try
to see. To show it, we loosen the students' rulers on purpose, by adding random
noise as wide as the scores' own spread.

The people and their troubles are the same, and the correlation falls by about
half. The scores we started with are not perfect either. A classic correction
divides a correlation by the square root of both reliabilities.

This estimates what scores without noise would show, if the reliabilities are
right.
[Arrows Between Things Unseen](/lectures/stats-in-psych/sem/) builds the idea
into the model itself.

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

A scale can give the same number every time and measure the wrong thing. Age is
perfectly repeatable and no measure of depression. **Validity** asks whether a
score means what we say it means. One check is whether it goes with what it
should, and not with what it should not.

The PHQ-9 goes with anxiety, insomnia and stress, as a depression score should.
It does not go with age, though with students mostly of one age that says little.
It also goes somewhat with the seconds spent per question,
0.26, which we did not ask for.
Students with a score of 0 answered faster than the others. Ticking "not at all"
may need less thought, or some did not think at all. These data cannot say.

Corrected for reliability, the correlation with anxiety was
0.87. Are these two things,
or one distress under two names? Stronger evidence of validity comes from an
independent interview, as in the study of the scale.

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

## For the paper

Say which reliability, in which people, and in which form.

> In a simulated trial (*n* = 302), one-week test-retest reliability of
> the PHQ-9 was ICC = 0.70 (two-way, absolute
> agreement, single measure; 95% CI
> 0.64 to
> 0.76), with a standard error of
> measurement of 2.1 points. A change of
> 6 points or more was counted as reliable.

For the students: "internal consistency of the PHQ-9 was alpha =
0.86 and omega =
0.86 (one factor, *n* =
3,188)".

The **common misreading** is "alpha = 0.86, so
the scale is valid", or its cousin, "so it measures one thing". Alpha says that
the questions vary together enough for their sum to be fairly consistent in
these people, at one sitting. Our two unrelated traits reached
0.81.

## What we tell the doctor

A change of 4 points in one patient is within what this ruler does by itself. We
would look again, and ask.

The psychologist is not finished. "The scale is steady. But is it *one* thing
that it measures?" There are 23 questions on one sheet. The next chapter is [How
Many Things Are We Asking?](/lectures/stats-in-psych/efa/)

[^1]: Simulated by the script
    [`therapy.R`](/lectures/data/therapy.R) from `heart.csv`: Janosi, A.,
    Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>,
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The
    [simulated file](/lectures/data/therapy.csv).

[^2]: Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: uses
    in assessing rater reliability. *Psychological Bulletin*, 86(2), 420-428.
    <https://doi.org/10.1037/0033-2909.86.2.420>

[^3]: Koo, T. K., & Li, M. Y. (2016). A guideline of selecting and reporting
    intraclass correlation coefficients for reliability research. *Journal of
    Chiropractic Medicine*, 15(2), 155-163.
    <https://doi.org/10.1016/j.jcm.2016.02.012>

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
