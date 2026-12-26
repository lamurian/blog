---
title: When the Bell Curve Breaks
description: >-
  A third of the patients sit at exactly zero and a long tail runs to the right,
  so the average describes nobody. Replacing measurements by their ranks gives
  tests for one group, two groups, repeated visits and several groups, at a
  price worth knowing.
date: 2020-11-15T00:00:00.000Z
weight: 70
tags:
  - r
  - hypothesis
math: true
aliases:
  - /lectures/biostat-ukrida/08-nonpar-meandiff/
  - /lectures/biostat-ukrida/08-nonpar-meandiff/slide/
  - /note/biostat-ukrida/08-nonpar-meandiff/
  - /note/biostat-ukrida/08-nonpar-meandiff/slide/
  - /lectures/biostat-ukrida/09-nonpar-meandiff-2/
  - /lectures/biostat-ukrida/09-nonpar-meandiff-2/slide/
  - /note/biostat-ukrida/09-nonpar-meandiff-2/
  - /note/biostat-ukrida/09-nonpar-meandiff-2/slide/
params:
  kind: lecture
---


The column the doctor slid across the desk, `oldpeak`, comes from the exercise
test. "On the electrocardiogram," the doctor explains, "the stretch after the
tall spike can sink lower than it sits at rest. We call it ST depression, and it
can mean the heart muscle is short of blood. Do the sick patients have more of
it?"

It is measured in millimetres. "Do the same" means [comparing two
groups](/lectures/biostatistics/par-meandiff/), this time on a column that is
no bell. First we load the folder and repair the label.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
heart$group <- ifelse(heart$disease, "Disease", "No disease")
sick <- heart$oldpeak[heart$disease]
well <- heart$oldpeak[!heart$disease]
```

{{% /lectures/code %}}

## The average describes nobody

Before any test, we look.

<figure id="fig-oldpeak">
<img src="figures/fig-oldpeak-1.svg" alt="Bar chart of ST depression. A very tall bar at zero holds 99 patients. The rest are low bars that thin out to the right as far as 6.2 mm. The mean line stands to the right of the median line." loading="lazy">
<figcaption>Figure 1: ST depression in all 303 patients. The solid line is the mean, the dashed line the median.</figcaption>
</figure>

<a href="#fig-oldpeak" class="quarto-xref">Figure 1</a> is no bell. 99 patients, about a third, sit
at exactly zero. To the right, a long thin tail runs out
to 6.2 mm. The mean is 1.04 mm.
59% of the patients are
below it, and the crowd at zero is a whole millimetre away.

{{% lectures/code %}}

``` r
mean(heart$oldpeak)
```

    [1] 1.039604

``` r
median(heart$oldpeak)
```

    [1] 0.8

``` r
sum(heart$oldpeak == 0)
```

    [1] 99

``` r
library(ggplot2)
ggplot(heart, aes(oldpeak)) +
  geom_histogram(binwidth = 0.1, colour = NA) +
  geom_vline(xintercept = mean(heart$oldpeak)) +
  geom_vline(xintercept = median(heart$oldpeak),
             linetype = "dashed") +
  labs(x = "ST depression (mm)", y = "Patients")
```

{{% /lectures/code %}}

## Would the t-test really break?

It is tempting to say that the data are not normal, so the t-test is forbidden.
That is too quick. The t-test leans on the bell shape of the *mean*, not of the
patients, and the [central limit theorem](/lectures/biostatistics/data/)
pushes averages towards a bell as groups grow. With well over a hundred patients
in each of our groups, the t-test is fairly robust.

The trouble shows in small groups. Suppose we had only ten patients. We draw ten
at random from the folder and ask the one-sample t-test machinery for a 95%
confidence interval of the mean.

The interval starts below zero, at a depression that cannot exist. It also lies
entirely below the folder's mean of 1.04. We picked
this draw to make the point, so it proves nothing on its own. To be fair, we
draw ten thousand times and count, building the same interval from its formula.
A good 95% interval should miss the truth on each side about 2.5% of the time.

Now we run it with ten patients, and with as many as the folder holds.

With ten patients the interval misses 7.8% of the
time instead of 5%, and nearly all the misses are on one side:
7.2% fall wholly below the truth and
0.6% wholly above. With 303 the total is
4.8%, close to what was promised.

So the t-test did not collapse. What broke first is the mean as a summary, and
after it the small-sample promises.

{{% lectures/code %}}

``` r
set.seed(2)
few <- sample(heart$oldpeak, 10)
few
```

     [1] 0.2 0.0 1.0 1.6 0.0 0.0 0.2 0.0 0.0 0.0

``` r
t.test(few)$conf.int
```

    [1] -0.09470879  0.69470879
    attr(,"conf.level")
    [1] 0.95

``` r
truth <- mean(heart$oldpeak)
misses <- function(n) {
  rowMeans(replicate(10000, {
    x <- sample(heart$oldpeak, n, replace = TRUE)
    ci <- mean(x) + c(-1, 1) * qt(0.975, n - 1) * sd(x) / sqrt(n)
    c(all_below = ci[2] < truth, all_above = ci[1] > truth)
  }))
}
```

``` r
set.seed(1)
small <- misses(10)
large <- misses(303)
rbind(ten = small, all_303 = large)
```

            all_below all_above
    ten        0.0717    0.0062
    all_303    0.0290    0.0188

{{% /lectures/code %}}

## Keep the order, drop the distance

Line the patients up from lowest to highest and give them numbers: 1 for the
smallest, 2 for the next, and so on. Each number is a **rank**. When several
patients tie, they share the average of the places they occupy.

We try it on ten patients, five with disease and five without.

Two patients at 0.8 wanted places 4 and 5, so each got 4.5. The patient at 3 got
rank 10, and would still get rank 10 with a value of 30. Ranks keep who is above
whom and forget by how much, so a long tail cannot drag them anywhere.

Methods built this way are often called **non-parametric**: they do not assume
that the data follow a bell or any other particular curve. They do still make
assumptions, and we will name them.

{{% lectures/code %}}

``` r
set.seed(1)
pick <- c(sample(which(heart$disease), 5),
          sample(which(!heart$disease), 5))
ten <- heart[pick, c("group", "oldpeak")]
ten$rank <- rank(ten$oldpeak)
ten[order(ten$rank), ]
```

             group oldpeak rank
    74  No disease     0.0  1.0
    21  No disease     0.5  2.0
    85  No disease     0.6  3.0
    233    Disease     0.8  4.5
    294    Disease     0.8  4.5
    7   No disease     1.3  6.0
    106 No disease     1.5  7.0
    179    Disease     2.5  8.0
    208    Disease     2.6  9.0
    216    Disease     3.0 10.0

{{% /lectures/code %}}

## One group: the sign test

"One millimetre," the doctor says, "is a common line for calling an exercise test
positive. Are my sick patients typically past it?"

The bluntest way to ask is to note, for each patient, only the side of the line.
If 1 mm really were the middle of such patients, one who is off the line would be
as likely to be above it as below, like a fair coin. That is the
**sign test**, and it is the [binomial test](/lectures/biostatistics/independence/)
under another name. The 10 patients at exactly 1 mm take neither side
and are left out.

The same test object holds a 95% interval for the share above the line.

Of the patients off the line, 82 are above and 46 below, a share of
0.64 above, with a 95% interval from
0.55 to 0.72. A
split at least this lopsided would be rare if both sides were equally likely
(*p* = 0.0019). The test assumes only that the patients
are a fair sample and independent of one another.

For a figure in millimetres, give the median with its own interval. It comes from
the sorted values, again using the binomial distribution.

The median of the patients with disease is 1.4 mm, with a 95%
interval from 1.2 to 1.8 mm.

{{% lectures/code %}}

``` r
above <- sum(sick > 1)
below <- sum(sick < 1)
c(above = above, below = below)
```

    above below 
       82    46 

``` r
sign_test <- binom.test(above, above + below)
sign_test$p.value
```

    [1] 0.001862469

``` r
sign_test$conf.int
```

    [1] 0.5510952 0.7234869
    attr(,"conf.level")
    [1] 0.95

``` r
s <- sort(sick)
k <- qbinom(0.025, length(s), 0.5)
c(median = median(s), low = s[k], high = s[length(s) + 1 - k])
```

    median    low   high 
       1.4    1.2    1.8 

{{% /lectures/code %}}

## One group: the signed-rank test

The sign test treats 1.1 mm and 6 mm alike. The **Wilcoxon signed-rank test**
listens a little more. Take each patient's distance from 1 mm, rank the distances
by size, then add up the ranks of those above the line and those below. Patients
exactly on the line are left out again. Here are the five sick patients from our
ten.

The two patients below the line were only just below it, so they get the lowest
ranks. The test turns this imbalance into a p-value. On all the patients with
disease:

The p-value is far smaller than the sign test's. Before we celebrate, we check
the assumption that comes with it. Ranking distances from both sides together
only makes sense if the values are **symmetric** around their centre: a distance
of 2 mm should be about as likely downwards as upwards.

It is not so. From the median you can go 1.4 mm down and
4.8 mm up. The upper quartile is further from the median
than the lower one. A small p-value from this test can then come from the lopsided
shape as well as from the location, and its estimate
(1.55 mm, a "pseudomedian") is not the
median. For the doctor's question we report the sign test. More power is no use
when the assumption that buys it is false.

{{% lectures/code %}}

``` r
d <- round(ten$oldpeak[1:5] - 1, 1) # rounding keeps ties tied
data.frame(distance = d, rank = rank(abs(d)), side = sign(d))
```

      distance rank side
    1     -0.2  1.5   -1
    2     -0.2  1.5   -1
    3      1.6  4.0    1
    4      1.5  3.0    1
    5      2.0  5.0    1

``` r
c(above = sum(rank(abs(d))[d > 0]),
  below = sum(rank(abs(d))[d < 0]))
```

    above below 
       12     3 

``` r
signed <- wilcox.test(round(sick - 1, 1), conf.int = TRUE)
signed$p.value
```

    [1] 1.062564e-05

``` r
1 + signed$estimate
```

    (pseudo)median 
          1.550008 

``` r
quantile(sick)
```

      0%  25%  50%  75% 100% 
     0.0  0.6  1.4  2.5  6.2 

{{% /lectures/code %}}

## Two groups: the rank-sum test

Back to the first question: disease against no disease.

<figure id="fig-two">
<img src="figures/fig-two-1.svg" alt="Two bar charts, one above the other. Without disease, nearly half the patients are at zero and few pass 2 mm. With disease, fewer are at zero and the values spread as far as 6 mm." loading="lazy">
<figcaption>Figure 2: ST depression in patients without and with heart disease.</figcaption>
</figure>

<a href="#fig-two" class="quarto-xref">Figure 2</a> shows two different shapes. The **Wilcoxon rank-sum test**, also called
the **Mann-Whitney U test**, ranks everybody together and adds up the ranks of
one group. In our ten patients the sick have ranks 4.5, 4.5, 8, 9 and 10, a sum
of 36. Five patients cannot have a sum below 1 + 2 + 3 + 4 + 5 = 15, so take
that away. What is left, 21, is called <span class="lc-nowrap">\(U\).</span>

It has a second meaning. Pair each sick patient with each healthy one, which
makes 5 × 5 = 25 pairs, and count the pairs where the sick one is higher (a tie
counts half). You get 21 again. So \(U\) divided by the number of pairs estimates
something you can say to the doctor: the chance that a random patient with disease
has more ST depression than a random patient without.

$$\hat{P} = \frac{U}{n_1 n_2} \quad \text{estimates} \quad P(X > Y) + \tfrac{1}{2} P(X = Y)$$

Here \(X\) is a value from the first group, \(Y\) one from the second, and
<span class="lc-nowrap">\(n_1\),</span> \(n_2\) are the group sizes. For all 303 patients we count every pair,
and repeat the count on resampled patients (a **bootstrap**) to get an interval.

Then the test.

R calls its statistic `W`; it is our <span class="lc-nowrap">\(U\).</span> A sick patient beats a healthy one,
ties counting half, with probability 0.74 (95% interval 0.68 to
0.80), where 0.5 would mean no tendency either way. The p-value is
tiny. Medians of 1.4 mm and 0.2 mm tell the same story.

R uses a normal approximation here, corrected for ties. The details are at the
end of this chapter.

{{% lectures/code %}}

``` r
ggplot(heart, aes(oldpeak, fill = group)) +
  geom_histogram(binwidth = 0.2, center = 0, colour = NA) +
  facet_wrap(~group, ncol = 1) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981"),
                    guide = "none") +
  labs(x = "ST depression (mm)", y = "Patients")
```

``` r
beats <- function(x, y) {
  mean(outer(x, y, ">") + outer(x, y, "==") / 2)
}
p_hat <- beats(sick, well)
set.seed(1)
again <- replicate(2000, {
  beats(sample(sick, replace = TRUE),
        sample(well, replace = TRUE))
})
ci <- quantile(again, c(0.025, 0.975))
c(estimate = p_hat, ci)
```

     estimate      2.5%     97.5% 
    0.7399209 0.6845389 0.7962286 

``` r
two <- wilcox.test(sick, well)
two
```

        Wilcoxon rank sum test with continuity correction

    data:  sick and well
    W = 16848, p-value = 2.407e-13
    alternative hypothesis: true location shift is not equal to 0

{{% /lectures/code %}}

## What the rank-sum test does not test

It is often called a test of medians. It is not, in general. Its null hypothesis
is that both groups come from one distribution, and it notices when values from
one group tend to be larger than values from the other. Look at
two sets of invented numbers, not patients, built to have the same median.

Both medians are 1, yet `b` beats `a` with probability
0.66 and the p-value is very small. You may read the test as
a difference in medians only if the two distributions have the same shape and
differ by a shift. Ours do not: compare the two panels of <a href="#fig-two" class="quarto-xref">Figure 2</a>. So we report
the probability, and the two medians beside it as description.

The test also assumes that the patients are independent, within and between the
groups. It does not assume a bell, or symmetry.

{{% lectures/code %}}

``` r
a <- c(rep(0, 40), rep(1, 21), rep(1.2, 40))
b <- c(rep(0.8, 40), rep(1, 21), rep(3, 40))
c(median(a), median(b))
```

    [1] 1 1

``` r
beats(b, a)
```

    [1] 0.6568474

``` r
wilcox.test(b, a)$p.value
```

    [1] 8.500107e-05

{{% /lectures/code %}}

## The same people twice

"And the exercise programme?" the doctor asks. "Are they less short of breath?"

For this we have a follow-up of 60 patients. **It is simulated**: these visits
never happened, and the numbers are here to practise on. Each patient rated
breathlessness from 0 (none) to 4 (severe) at month 0, 3 and 6. This is
**ordinal** data. A 3 is worse than a 2, but nothing says the step from 1 to 2
equals the step from 3 to 4.

The same person was measured twice, so the two columns are not independent, and we
work with each patient's change. A negative number means less breathless. The
sign test asks only for the direction, and it leaves out those who did not
change. So does the signed-rank test.

Of the 49 patients who changed, 44 got better and
5 got worse; 11 did not change. The share improving
among those who changed is 0.9
(0.78 to
0.97). The paired signed-rank test also uses the
size of each change.

Both point the same way. The signed-rank test assumes that the changes are
symmetric when nothing is going on, and it takes their sizes as comparable, which
is a mild stretch for a 0 to 4 score. The sign test needs neither. And neither can
say the *programme* did it: there is no comparison group.

{{% lectures/code %}}

``` r
follow <- read.csv("../../data/followup.csv")
change <- follow$breath_6 - follow$breath_0
table(change)
```

    change
    -2 -1  0  1 
     9 35 11  5 

``` r
better <- sum(change < 0)
worse <- sum(change > 0)
paired_sign <- binom.test(better, better + worse)
paired_sign$p.value
```

    [1] 7.597158e-09

``` r
paired_sign$conf.int
```

    [1] 0.7777233 0.9660283
    attr(,"conf.level")
    [1] 0.95

``` r
paired <- wilcox.test(follow$breath_6, follow$breath_0,
                      paired = TRUE, exact = FALSE)
paired$p.value
```

    [1] 5.207886e-08

{{% /lectures/code %}}

## Several groups: Kruskal-Wallis

"Chest pain," says the doctor. "We record four kinds. Does the depression differ
between them?"

Six pairs of groups could mean six tests, and each new test is another chance of
a false alarm. The **Kruskal-Wallis test** asks one question first. It ranks all
303 patients together and checks whether the average rank differs between groups
by more than chance would produce.

Here are the mean depression and the mean rank in each group.

<figure id="fig-pain">
<img src="figures/fig-pain-1.svg" alt="Four horizontal box plots. The groups with no symptoms and with typical angina have medians near 1.2 mm. The non-anginal group is lower and the atypical group has a median of zero." loading="lazy">
<figcaption>Figure 3: ST depression by kind of chest pain. Each dot is a patient, the box holds the middle half.</figcaption>
</figure>

A difference this large in average rank would be very unlikely if all four groups
shared one distribution (*H* = 42.5, 3 degrees of
freedom). The last number, often called epsilon squared, says that the group
explains about 14% of the
variation in ranks. Like its two-group cousin, the test assumes independent
patients, and reads as a test of medians only if the shapes match. In <a href="#fig-pain" class="quarto-xref">Figure 3</a>
they do not.

It says that *something* differs, not what. For that we test the pairs, each
ranked on its own, with the
**Holm correction**: the smallest of the six p-values is multiplied by 6, the next
by 5, and so on, and no adjusted value may be smaller than the one before it.
This keeps the chance of even one false alarm at 5% or less.

Five of the six pairs differ at the 5% level. The exception is no symptoms against
typical angina, at \(\hat{P}\) = 0.48, with a wide interval
because only 23 patients had typical angina. That is not proof that
the two are alike; we just cannot tell them apart. Compare no symptoms with
atypical angina, where the first wins
77% of pairings.

Most patients with no symptoms turned out to have disease, as we saw in
[chapter 5](/lectures/biostatistics/independence/). The kind of pain is
associated with ST depression; it is not shown to cause it.

{{% lectures/code %}}

``` r
heart$pain <- factor(heart$cp, levels = 0:3, labels = c(
  "no symptoms", "atypical", "non-anginal", "typical"
))
heart$rank <- rank(heart$oldpeak)
aggregate(cbind(oldpeak, rank) ~ pain, data = heart, FUN = mean)
```

             pain   oldpeak     rank
    1 no symptoms 1.3832168 176.9720
    2    atypical 0.3160000  92.2000
    3 non-anginal 0.7977011 136.4770
    4     typical 1.3913043 185.4565

``` r
set.seed(1)
ggplot(heart, aes(oldpeak, pain)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(height = 0.2, width = 0, alpha = 0.3) +
  labs(x = "ST depression (mm)", y = NULL)
```

``` r
kw <- kruskal.test(oldpeak ~ pain, data = heart)
kw
```

        Kruskal-Wallis rank sum test

    data:  oldpeak by pain
    Kruskal-Wallis chi-squared = 42.512, df = 3, p-value = 3.124e-09

``` r
unname(kw$statistic) / (nrow(heart) - 1)
```

    [1] 0.1407679

``` r
pairwise.wilcox.test(heart$oldpeak, heart$pain,
                     p.adjust.method = "holm", exact = FALSE)
```

        Pairwise comparisons using Wilcoxon rank sum test with continuity correction 

    data:  heart$oldpeak and heart$pain 

                no symptoms atypical non-anginal
    atypical    3.4e-08     -        -          
    non-anginal 0.0021      0.0044   -          
    typical     0.7979      1.8e-05  0.0200     

    P value adjustment method: holm 

``` r
none <- heart$oldpeak[heart$pain == "no symptoms"]
atyp <- heart$oldpeak[heart$pain == "atypical"]
typ <- heart$oldpeak[heart$pain == "typical"]
c(vs_atypical = beats(none, atyp), vs_typical = beats(none, typ))
```

    vs_atypical  vs_typical 
      0.7720979   0.4832776 

``` r
set.seed(1)
quantile(replicate(2000, beats(sample(none, replace = TRUE),
                               sample(typ, replace = TRUE))),
         c(0.025, 0.975))
```

         2.5%     97.5% 
    0.3686379 0.5985102 

{{% /lectures/code %}}

## Three visits: Friedman

The follow-up has a third time point. Kruskal-Wallis would treat the 180 scores as
180 different people. The **Friedman test** ranks *within each patient* instead:
which of your three visits was your best, which your worst?

Rank 1 goes to a patient's least breathless visit and rank 3 to the worst, with
ties sharing. Here are the three visits side by side.

<figure id="fig-breath">
<img src="figures/fig-breath-1.svg" alt="Three bar charts of scores 0 to 4. From month 0 to month 6 the bars move towards the low scores: fewer patients score 3 or 4 and more score 0 or 1." loading="lazy">
<figcaption>Figure 4: Breathlessness at three visits in the simulated follow-up of 60 patients.</figcaption>
</figure>

The average rank falls from visit to visit, and <a href="#fig-breath" class="quarto-xref">Figure 4</a> shows the same drift.
If the three scores of each patient could have come in any order, a statistic
this large, on 2 degrees of freedom, would be very unlikely. Kendall's <span class="lc-nowrap">\(W\),</span> here
0.36, runs from 0 (the patients disagree about which visit was
worst) to 1 (they all rank the visits the same way). The test assumes that
patients are independent of each other; the visits of one patient need not be.

Which visits differ? Pairwise signed-rank tests, again with Holm.

All three comparisons show more patients improving than worsening, with adjusted
p-values below 0.05. Remember that these patients are invented.

{{% lectures/code %}}

``` r
visit <- c("breath_0", "breath_3", "breath_6")
breath <- as.matrix(follow[visit])
ranks <- t(apply(breath, 1, rank))
colnames(ranks) <- c("rank_0", "rank_3", "rank_6")
cbind(breath, ranks)[1:4, ]
```

         breath_0 breath_3 breath_6 rank_0 rank_3 rank_6
    [1,]        2        2        1    2.5    2.5    1.0
    [2,]        3        3        2    2.5    2.5    1.0
    [3,]        2        1        1    3.0    1.5    1.5
    [4,]        3        2        2    3.0    1.5    1.5

``` r
colMeans(ranks)
```

      rank_0   rank_3   rank_6 
    2.466667 2.058333 1.475000 

``` r
long <- data.frame(
  month = rep(paste("Month", c(0, 3, 6)), each = nrow(follow)),
  score = c(breath)
)
ggplot(long, aes(score)) +
  geom_bar() +
  facet_wrap(~month) +
  labs(x = "Breathlessness (0 none, 4 severe)", y = "Patients")
```

``` r
fr <- friedman.test(breath)
fr
```

        Friedman rank sum test

    data:  breath
    Friedman chi-squared = 42.838, df = 2, p-value = 4.986e-10

``` r
kendall <- unname(fr$statistic) / (nrow(breath) * 2)
kendall
```

    [1] 0.356986

``` r
pairs <- list("0 to 3" = c(1, 2), "3 to 6" = c(2, 3),
              "0 to 6" = c(1, 3))
result <- sapply(pairs, function(i) {
  d <- breath[, i[2]] - breath[, i[1]]
  p <- wilcox.test(breath[, i[2]], breath[, i[1]],
                   paired = TRUE, exact = FALSE)$p.value
  c(better = sum(d < 0), worse = sum(d > 0), p = p)
})
result <- data.frame(t(result))
result$p <- signif(p.adjust(result$p, "holm"), 2)
result
```

           better worse       p
    0 to 3     24     7 4.2e-03
    3 to 6     29     5 8.1e-05
    0 to 6     44     5 1.6e-07

{{% /lectures/code %}}

## The price of ranks

Ignoring distance has a price. Make the worst value among the sick ten times larger.

The mean moves; the median and the rank test do not. If that value is a typing
error, good. If it is a patient whose heart is in real trouble, the rank test
cannot tell that from merely being the highest.

Nor do ranks easily give an answer in millimetres. R can estimate a shift from
them, but only by assuming that the two shapes match. The t-test still works
here, and it says something useful:

On average the sick have 0.75 to
1.25 mm more depression, worth reporting beside
the probability.

And if the data really are bell-shaped, ranks waste a little. In large samples the
rank-sum test then needs about 5% more patients than the t-test for the same
power; the sign test needs over half as many again. With heavy tails it can be the
other way round.

So choose by the question and the design, before looking at the results: which
quantity do you care about, and were the measurements paired? Running a normality
test and then letting it pick is a poor rule. It flags harmless departures in
large samples, misses serious ones in small samples, and the final p-value no
longer means quite what it says.

<div class="table-scroll">

| Question | Parametric | Non-parametric |
|:-----------------------|:-----------------------|:-----------------------|
| One group against a value | one-sample t-test | sign test; signed-rank |
| Two separate groups | Welch t-test | rank-sum (Mann-Whitney) |
| Same people twice | paired t-test | signed-rank; sign test |
| Three or more groups | one-way ANOVA | Kruskal-Wallis |
| Same people, three or more times | repeated-measures ANOVA | Friedman |

</div>

The note for the doctor reads:

> ST depression is skewed, with a third of patients at zero. Pair a patient with
> disease and one without, and the sick one has more of it about
> 74% of the time, a tie counting half. The medians are
> 1.4 and 0.2 mm.

We can tell groups apart. But age is not a group. How does the highest heart rate change with age? That is for
[Drawing the Line](/lectures/biostatistics/cor/).

{{% lectures/code %}}

``` r
far <- sick
far[which.max(far)] <- 10 * max(sick)
c(mean(sick), mean(far))
```

    [1] 1.585507 1.989855

``` r
c(median(sick), median(far))
```

    [1] 1.4 1.4

``` r
wilcox.test(sick, well)$statistic
```

        W 
    16848 

``` r
wilcox.test(far, well)$statistic
```

        W 
    16848 

``` r
round(t.test(sick, well)$conf.int, 2)
```

    [1] 0.75 1.25
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}

## The arithmetic behind the p-values

For the rank-sum test, if the two distributions are the same, \(U\) has a mean of
<span class="lc-nowrap">\(n_1 n_2 / 2\).</span> Its spread shrinks when values are tied, because tied patients
carry less information. With <span class="lc-nowrap">\(N = n_1 + n_2\),</span> and \(t_j\) patients sharing the
\(j\)-th distinct value:

$$\sigma_U^2 = \frac{n_1 n_2}{12} \left( N + 1 - \frac{\sum_j (t_j^3 - t_j)}{N (N - 1)} \right)$$

The 0.5 is a continuity correction, because \(U\) moves in steps and the normal
curve does not. The result is the p-value that `wilcox.test` printed.

Kruskal-Wallis compares the rank sum \(R_i\) of each of \(k\) groups of size
<span class="lc-nowrap">\(n_i\).</span> Friedman does the same with the rank sum \(R_j\) of each of \(k\) visits
over \(n\) patients. Without ties:

$$H = \frac{12}{N (N + 1)} \sum_{i=1}^{k} \frac{R_i^2}{n_i} - 3 (N + 1)$$

$$Q = \frac{12}{n k (k + 1)} \sum_{j=1}^{k} R_j^2 - 3 n (k + 1)$$

When nothing is going on, both follow roughly a \(\chi^2\) distribution with
\(k - 1\) degrees of freedom. Only large values count against the null
hypothesis. R applies a correction for ties to both.

{{% lectures/code %}}

``` r
n1 <- length(sick)
n2 <- length(well)
N <- n1 + n2
t_j <- table(c(sick, well))
sigma <- sqrt(n1 * n2 / 12 *
  (N + 1 - sum(t_j^3 - t_j) / (N * (N - 1))))
z <- (p_hat * n1 * n2 - n1 * n2 / 2 - 0.5) / sigma
2 * pnorm(-z)
```

    [1] 2.406979e-13

{{% /lectures/code %}}
