---
title: When the Bell Curve Breaks
description: >-
  A third of the patients sit at exactly zero and a long tail runs to the right,
  so the average describes nobody. Lining the patients up and keeping only their
  places gives tests for one group, two groups, repeated visits and several
  groups, at a price worth knowing.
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


The column the doctor slid across the desk comes from the exercise test. "An
electrocardiogram traces the heart's electricity," the doctor explains. "The
stretch after its tall spike can sink lower than it sits at rest. We call that
**ST depression**, and it can mean the heart muscle is short of blood. Do the
sick patients have more of it?"

It is measured in millimetres. Answering means [comparing two
groups](/lectures/biostatistics/par-meandiff/) again.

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
<img src="figures/fig-oldpeak-1.svg" alt="Bar chart of ST depression. A very tall bar at zero holds 99 patients. The rest are low bars that thin out to the right as far as 6.2 mm. The mean line, at 1.04 mm, stands to the right of the median line, at 0.8 mm." loading="lazy">
<figcaption>Figure 1: All 303 patients. The solid line is the mean, the dashed line the median, the value in the middle.</figcaption>
</figure>

<a href="#fig-oldpeak" class="quarto-xref">Figure 1</a> is no bell. 99 patients, about a third,
sit at exactly zero, and a long thin tail runs to the right, out to
6.2 mm. The **mean**, the usual average, is
1.04 mm, yet
59% of the patients are below it.
It describes hardly anyone. The **median**, the value in the middle when the
patients stand in order, is 0.8 mm. Can we trust a test
that is built on averages?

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
  geom_vline(xintercept = mean(heart$oldpeak),
             colour = "#8a4b00", linewidth = 0.8) +
  geom_vline(xintercept = median(heart$oldpeak),
             linetype = "dashed", linewidth = 0.8) +
  annotate("text", x = 1.3, y = 85, hjust = 0, colour = "#8a4b00",
           label = sprintf("mean %.2f mm", mean(heart$oldpeak))) +
  annotate("text", x = 1.3, y = 68, hjust = 0,
           label = sprintf("median %.1f mm",
                           median(heart$oldpeak))) +
  labs(x = "ST depression (mm)", y = "Patients")
```

{{% /lectures/code %}}

## Would the t-test really break?

The [t-test](/lectures/biostatistics/par-meandiff/) compares averages. It needs
no bell shape in the patients, only, roughly, in the averages that sample after
sample would give. [Those lean towards a
bell](/lectures/biostatistics/data/) as samples grow, so with well over a
hundred patients in each group the test is fairly sturdy.

With small groups, trouble starts. We draw ten patients at random and compute a
**95% confidence interval**, a range of plausible values for the average.

The range runs from −0.09 to 0.69 mm. It
starts below zero, which cannot exist, and lies wholly below the folder's
average of 1.04. We picked this draw to make the
point, so it proves nothing.

Think of the interval as a ring thrown at a peg, the folder's average. The maker
promises only 5 misses in 100, short as often as long. We throw ten thousand
times with samples of ten, and again with samples as large as the folder.

{{% lectures/table %}}
<div class="table-scroll">

| Patients drawn | Wholly too low | Wholly too high |
|:---------------|---------------:|----------------:|
| Promised       |           2.5% |            2.5% |
| 10             |           7.2% |            0.6% |
| 303            |           2.9% |            1.9% |

</div>
<!--slot-->
Misses in 10,000 throws. With ten patients, nearly all are on one side.
{{% /lectures/table %}}

With ten patients it misses 7.8% of the time, almost always
too low. With 303 it misses 4.8%, close to the
promise. So the t-test did not collapse. The average broke first, and then the
promises made for small groups.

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

A race result says who came first and second, not by how many seconds. Line the
patients up from lowest to highest and number them, 1 for the smallest. That
number is a **rank**, and patients who tie share the average of their places.
We try it on five patients with disease and five without, drawn at random.

<figure id="fig-ranks">
<img src="figures/fig-ranks-1.svg" alt="Ten horizontal lines, one a patient, from the smallest ST depression at the bottom to the largest at the top. The ranks run 1, 2, 3, 4.5, 4.5, 6, 7, 8, 9 and 10. The values are 0, 0.5, 0.6, 0.8, 0.8, 1.3, 1.5, 2.5, 2.6 and 3 mm. The three highest all have heart disease." loading="lazy">
<figcaption>Figure 2: Ten patients in order, with each rank on the left.</figcaption>
</figure>

In <a href="#fig-ranks" class="quarto-xref">Figure 2</a>, two patients at 0.8 mm wanted places 4 and 5, so each got 4.5.
The patient at 3 mm would still be rank 10 at 30 mm.

{{% lectures/takeaway %}}

Ranks keep who is above whom, and forget by how much.

{{% /lectures/takeaway %}}

Such methods are called **non-parametric**: they assume no particular curve,
though they still assume some things.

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

"One millimetre," says the doctor, "is a common line for calling an exercise
test positive. Are my sick patients typically past it?"

The bluntest way notes only which side of the line each patient is on.
Suppose patients like these showed no leaning, as likely above 1 mm as below.
Then each one off the line would be like a toss of a fair coin. This is the
**sign test**: the [binomial](/lectures/biostatistics/data/) test for
coin tosses under another name.

{{% lectures/walkthrough id="1" %}}
Are patients with disease typically past 1 mm?
<!--slot-->

1.  Of the patients with disease, set aside those at exactly 1 mm.

    138 − 10 = 128

2.  Count each side.

    above 1 mm: 82; below: 46

3.  With no leaning, expect half on each side.

    128 / 2 = 64

4.  Find the share above.

    82 / 128 = 0.64

{{% lectures/result %}}

Yes. With no leaning, a split this lopsided would turn up about
2 times in 1,000
(*p* = 0.0019).

{{% /lectures/result %}}
{{% lectures/formula %}}

With no leaning, the number above the line, <span class="lc-nowrap">\(X\),</span> follows a binomial
distribution with \(n = 128\) and <span class="lc-nowrap">\(P = 0.5\).</span> The p-value counts
both tails:

$$p = 2 \Pr(X \ge 82)$$

The interval for the median comes from the sorted values, again using the
binomial distribution.

{{% /lectures/formula %}}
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

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That chance is the **p-value**. It does not say how big the lean is, so we add
ranges.

Plausible values for the share above 1 mm run from
55% to 72%. The median of
the sick is 1.4 mm, with plausible values from
1.2 to 1.8 mm (both 95% confidence intervals). The
test only needs a fair sample of patients who do not affect one another.

A sharper tool, the **Wilcoxon signed-rank test**, also listens to how far each
patient is from 1 mm. It asks that values be **symmetric** around their middle,
and ours are not, so we report the sign test. The box below shows why.

{{% lectures/deeper %}}
The signed-rank test, and why we pass it over
<!--slot-->

The sign test counts a patient at 1.1 mm and one at 6 mm alike. The signed-rank
test listens a little more: it ranks each patient's distance from 1 mm, and adds
up the ranks on each side. Take the five sick patients among our ten.

{{% lectures/table %}}
<div class="table-scroll">

| Distance (mm) | Rank of its size | Side  |
|--------------:|-----------------:|:------|
|          -0.2 |              1.5 | below |
|          -0.2 |              1.5 | below |
|          +1.6 |              4.0 | above |
|          +1.5 |              3.0 | above |
|          +2.0 |              5.0 | above |

</div>
<!--slot-->
Ranks are given to the distances, ignoring the side.
{{% /lectures/table %}}

Patients exactly on the line are left out. The two below 1 mm are only just
below, so they get the lowest ranks: the ranks below add up to
3, the ranks above to 12.
The more uneven the two sums, the smaller the p-value.

On all the sick patients its p-value is far smaller than the sign test's, which
looks like stronger evidence. But it asks that the values be **symmetric**: 2 mm below the middle about
as likely as 2 mm above. Ours are not. From the median you can go
1.4 mm down and 4.8 mm up. A
sharper tool is no use when its assumption is false, so we report the sign test.

Under the null hypothesis of no shift, and with symmetric values, each rank is
as likely to fall above as below. On all the sick patients the test is very
clear (*p* \< 0.001). The estimate that comes with it,
1.55 mm, is a **pseudomedian**: the median
of the averages of all pairs of values, a patient paired with themselves
included. When the values are symmetric it equals the median. Here the upper
quartile is further from the median than the lower one, so a small p-value can
come from the lopsided shape as well as from where the middle is. More
[power](/lectures/biostatistics/power/), a better chance to spot a real lean, is
no use when the assumption that buys it is false.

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
{{% /lectures/deeper %}}
{{% lectures/code %}}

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

{{% lectures/then %}}
The signed-rank test, and why we pass it over
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two groups: the rank-sum test

<figure id="fig-two">
<img src="figures/fig-two-1.svg" alt="Two bar charts, one above the other. Without disease, nearly half the patients are at zero and few pass 2 mm. With disease, fewer are at zero and the values spread as far as 6 mm." loading="lazy">
<figcaption>Figure 3: ST depression with and without heart disease.</figcaption>
</figure>

<a href="#fig-two" class="quarto-xref">Figure 3</a> shows two shapes. To compare them, stage a tournament: each patient
with disease plays a match against each patient without, and the higher value
wins. A tie counts half. The **Wilcoxon rank-sum test**, or **Mann-Whitney U
test**, counts these wins, and ranks give a shortcut.

{{% lectures/walkthrough id="2" %}}
How often does a sick patient beat a healthy one?
<!--slot-->

We use the ten patients of <a href="#fig-ranks" class="quarto-xref">Figure 2</a>.

1.  Add up the ranks of the five with disease.

    4.5 + 4.5 + 8 + 9 + 10 = 36

2.  Take away the smallest sum five ranks can have.

    36 − (1 + 2 + 3 + 4 + 5) =
    21

3.  Check by playing: count the healthy patients that each sick one beats.

    3 + 3 + 5 + 5 + 5 = 21

4.  Divide by the number of matches.

    21 / 25 =
    0.84

{{% lectures/result %}}

The sick patient wins 84% of
the matches, by either route.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(R_1\) the rank sum of the first group, <span class="lc-nowrap">\(n_1\),</span> \(n_2\) the group
sizes and \(U\) the number of wins:

$$U = R_1 - \frac{n_1 (n_1 + 1)}{2}$$

$$\hat{P} = \frac{U}{n_1 n_2}$$

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Ten patients are too few, so we play all 22,770 matches.

{{% lectures/keynumber %}}
74%
<!--slot-->

of the time, a random patient with disease has more ST depression than a random
one without, a tie counting half. Plausible values run from 68% to
80% (a 95% confidence interval).

{{% /lectures/keynumber %}}

An even contest would be 50%. If there were no difference at all, such a lead
would almost never turn up (*p* \< 0.001). Still, the groups overlap:
the healthy patient wins 21% of the matches
outright, and 10% are ties. So ST depression
alone does not settle whether someone is sick.

{{% lectures/deeper %}}
The fine print of the rank-sum test
<!--slot-->

With \(X\) a value from the first group and \(Y\) one from the second, the share
of wins, <span class="lc-nowrap">\(\hat{P}\),</span> estimates this probability:

$$P(X > Y) + \tfrac{1}{2} P(X = Y)$$

The interval comes from a [**bootstrap**](/lectures/statistics/bootstrap/): we draw new patients from our own, with
the same patient allowed twice, count the wins again, and repeat 2,000 times.
The middle 95% of those counts is the interval.

`R` calls its statistic `W`; it is our <span class="lc-nowrap">\(U\).</span> For groups this large it gets the
p-value from a bell curve, corrected for ties. If the two distributions are the
same, \(U\) has a mean of <span class="lc-nowrap">\(n_1 n_2 / 2\).</span> Its spread shrinks when values are
tied, because tied patients carry less information. With <span class="lc-nowrap">\(N = n_1 + n_2\),</span> and
\(t_j\) patients sharing the \(j\)-th distinct value:

$$T = \sum_j (t_j^3 - t_j)$$

$$\sigma_U^2 = \frac{n_1 n_2}{12} \left( N + 1 - \frac{T}{N (N - 1)} \right)$$

The 0.5 is a continuity correction, because \(U\) moves in steps and the bell
curve does not. The result is the same p-value as the one from the test
function.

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
{{% /lectures/deeper %}}

But what exactly did that test test?

{{% lectures/code %}}

``` r
ggplot(heart, aes(oldpeak, fill = group)) +
  geom_histogram(binwidth = 0.2, center = 0, colour = NA) +
  facet_wrap(~group, ncol = 1, labeller = as_labeller(c(
    "Disease" = "With heart disease",
    "No disease" = "Without heart disease"
  ))) +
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

{{% lectures/then %}}
The fine print of the rank-sum test
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the rank-sum test does not test

It is often called a test of medians. It notices something else: whether values
from one group tend to be larger. Here are two sets of invented numbers, not
patients. Set A is 40 zeros, 21 ones and 40 values
of 1.2. Set B is 40 values of 0.8, 21 ones and 40 threes.

Both have a median of 1. Yet B beats A in
66% of matches, and if both came from one spread of values this
would rarely happen (*p* \< 0.001). You may read the
test as a difference in medians only if both groups have the same shape and one
is shifted along. Our patients' groups do not (<a href="#fig-two" class="quarto-xref">Figure 3</a>), so we report the share
of wins, with the medians (1.4 mm with disease, 0.2
without) as description. The test also needs independent patients, but no bell.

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

"And the exercise programme?" asks the doctor. "Are they less short of breath?"

Our follow-up of 60 patients **is simulated**: these visits never happened. Breathlessness runs from 0 (none) to 4 (severe), at month 0, 3 and 6.
Such scores have an order, but their steps need not be equal (**ordinal** data).
We take each patient's change from month 0 to 6.

In these simulated patients, 44 got better, 5 got worse and
11 did not change. The sign test drops those who did not
change. Of the rest, 90% improved (95% confidence
interval 78% to 97%).
If better and worse were equally likely, such a split would almost never happen
(*p* \< 0.001).

The signed-rank test agrees (*p* \< 0.001). It takes two more
things for granted: that changes up and down would look alike if nothing were
going on, and that their sizes can be compared, a mild stretch for such a score.
Neither test can say that the *programme* did it: there is no comparison group.

The follow-up has a month 3 too. For all three visits at once there is the
**Friedman test**, which ranks each patient's own three scores. In these invented
patients breathlessness falls from visit to visit, more than chance would usually
give; a box further down has the numbers.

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

"Chest pain," says the doctor. "We record typical angina, atypical angina, pain
that is not angina, and no symptoms. Does the depression differ between them?"
[Angina](/lectures/biostatistics/intro/) is the pain of a heart short of blood.

Six pairs could mean six tests, each another chance of a false alarm. The
**Kruskal-Wallis test** asks one question first. It is one race with four teams:
rank everyone together and compare the teams' average ranks.

<figure id="fig-pain">
<img src="figures/fig-pain-1.svg" alt="Four horizontal box plots of ST depression. The groups with no symptoms and with typical angina have medians near 1.2 mm. The group whose pain is not angina is lower, and the atypical angina group has a median of zero." loading="lazy">
<figcaption>Figure 4: Each dot is a patient, each box holds the middle half of a group.</figcaption>
</figure>

If all four groups shared one spread of values, average ranks this far apart
would almost never turn up (*p* \< 0.001). But that says only that
*something* differs. So we compare the pairs, with stricter p-values because
there are six (the **Holm correction**).
Five of them are
still beyond what chance would usually give.

In <a href="#fig-pain" class="quarto-xref">Figure 4</a>, atypical angina sits low: against it, a patient with no symptoms
has the higher value in 77% of matches. The one pair not
told apart is no symptoms against typical angina, close to even at 48%
(95% confidence interval 37% to 60%, wide
because only 23 had typical angina). That is not proof they are
alike. Most
patients with no symptoms turned out to have disease, as we saw in
[The Label That Lied](/lectures/biostatistics/independence/). The kind of pain goes with
ST depression; nothing here shows that it causes it.

{{% lectures/deeper %}}
Three visits (Friedman), and Kruskal-Wallis and Holm in numbers
<!--slot-->

Kruskal-Wallis gives a statistic \(H\) = 42.5 on 3
degrees of freedom. A related number, often called epsilon squared,
<span class="lc-nowrap">\(H / (N - 1)\),</span> says that the kind of chest pain explains about
14% of the variation in ranks. The
test takes independent patients for granted, and reads as a test of medians only
if the shapes match, which in <a href="#fig-pain" class="quarto-xref">Figure 4</a> they do not.

The Holm correction multiplies the smallest of the six p-values by 6, the next
by 5, and so on, and no adjusted value may be smaller than the one before it.
This keeps the chance of even one false alarm at 5% or less.

{{% lectures/table %}}
<div class="table-scroll">

| Chest pain      | Patients | Mean (mm) | Average rank |
|:----------------|---------:|----------:|-------------:|
| No symptoms     |      143 |      1.38 |          177 |
| Atypical angina |       50 |      0.32 |           92 |
| Not angina      |       87 |      0.80 |          136 |
| Typical angina  |       23 |      1.39 |          185 |

</div>
<!--slot-->
ST depression by kind of chest pain.
{{% /lectures/table %}}
{{% lectures/table %}}
<div class="table-scroll">

| Pair of groups          |  Adjusted p |
|:------------------------|------------:|
| No symptoms, atypical   | below 0.001 |
| No symptoms, not angina |      0.0021 |
| No symptoms, typical    |         0.8 |
| Atypical, not angina    |      0.0044 |
| Atypical, typical       | below 0.001 |
| Not angina, typical     |        0.02 |

</div>
<!--slot-->
All six pairs, after the Holm correction.
{{% /lectures/table %}}

**Three visits.** The **Friedman test** ranks *within each patient*: rank 1
for your least breathless visit, 3 for your worst. The first patient scored 2, 2
and 1, so the ranks are 2.5, 2.5 and 1.

<figure id="fig-breath">
<img src="figures/fig-breath-1.svg" alt="Three bar charts of scores 0 to 4, one for each visit. From month 0 to month 6 the bars move towards the low scores: fewer patients score 3 or 4 and more score 0 or 1." loading="lazy">
<figcaption>Figure 5: Breathlessness at three visits of 60 patients in the simulated follow-up.</figcaption>
</figure>

The average rank falls from 2.47 to
2.06 to 1.48, and
<a href="#fig-breath" class="quarto-xref">Figure 5</a> shows the same drift. If each patient's three scores could come in
any order, this would almost never happen (*p* \< 0.001). Every pair of
visits shows more improving than worsening, more than chance would usually
give.
These patients are invented.

Friedman's statistic is \(Q\) = 42.8 on 2 degrees
of freedom. **Kendall's W**, \(W = Q / (n (k - 1))\) for \(n\) patients and \(k\)
visits, runs from 0 (patients disagree about which visit was worst) to 1 (they
all order the visits alike). Here it is 0.36. The test takes
patients to be independent of each other; the visits of one patient need not be.

{{% lectures/table %}}
<div class="table-scroll">

| Months | Better | Worse |  Adjusted p |
|:-------|-------:|------:|------------:|
| 0 to 3 |     24 |     7 |      0.0042 |
| 3 to 6 |     29 |     5 | below 0.001 |
| 0 to 6 |     44 |     5 | below 0.001 |

</div>
<!--slot-->
Simulated follow-up, signed-rank tests with Holm.
{{% /lectures/table %}}

Kruskal-Wallis compares the rank sum \(R_i\) of each of \(k\) groups of size
<span class="lc-nowrap">\(n_i\).</span> Friedman does the same with the rank sum \(R_j\) of each of \(k\) visits
over \(n\) patients. Each first adds up the squared rank sums:

$$S = \sum_{i=1}^{k} \frac{R_i^2}{n_i}$$

$$V = \sum_{j=1}^{k} R_j^2$$

Then, without ties:

$$H = \frac{12 S}{N (N + 1)} - 3 (N + 1)$$

$$Q = \frac{12 V}{n k (k + 1)} - 3 n (k + 1)$$

When nothing is going on, both follow roughly a \(\chi^2\) distribution with
\(k - 1\) degrees of freedom. Only large values count against the null
hypothesis. Both functions correct for ties.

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
{{% /lectures/deeper %}}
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
  scale_y_discrete(labels = c(
    "no\nsymptoms", "atypical\nangina", "not\nangina",
    "typical\nangina"
  )) +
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

{{% lectures/then %}}
Three visits (Friedman), and Kruskal-Wallis and Holm in numbers
{{% /lectures/then %}}
{{% /lectures/code %}}

## The price of ranks

Ignoring distance has a price. Make the worst value among the sick ten times larger.

The sick's average moves from 1.59 to
1.99 mm; the median and the rank test do not budge. Good if it
is a typing error. But if this patient's heart is in real trouble, ranks cannot
tell that from merely being highest.

Nor do ranks readily answer in millimetres, unless the two shapes match. The
t-test still can.

Plausible values for how much more the sick have on average run from
0.75 to
1.25 mm (a 95% confidence interval).

So choose the test by the question and the design, before you see the results:
what do you want to know, and were the same people measured twice?

{{% lectures/deeper %}}
Which test for which question
<!--slot-->

Methods that assume a bell or another curve are called **parametric**. Each
question has one of those and a rank method beside it.

{{% lectures/table %}}
<div class="table-scroll">

| Question                         | Compare averages        | Compare ranks     |
|:-----------------------|:-----------------------|:-----------------------|
| One group against a value        | one-sample t-test       | sign; signed-rank |
| Two separate groups              | Welch t-test            | rank-sum          |
| Same people twice                | paired t-test           | signed-rank; sign |
| Three or more groups             | one-way ANOVA           | Kruskal-Wallis    |
| Same people, three or more times | repeated-measures ANOVA | Friedman          |

</div>
<!--slot-->
The tests of the [previous chapter](/lectures/biostatistics/par-meandiff/) and their rank partners. ANOVA means analysis of variance.
{{% /lectures/table %}}

If the data really are bell-shaped, ranks waste a little. In large samples the
rank-sum test then needs about 5% more patients than the t-test for the same
power; the sign test needs over half as many again. With heavy tails, where far
values are common, it can be the other way round.

Testing first whether the data look bell-shaped, and letting that pick the
method, is a poor rule. It flags harmless departures in large samples, misses
serious ones in small samples, and the final p-value no longer means quite what
it says.

{{% /lectures/deeper %}}

This is the note for the doctor:

> ST depression is lopsided, with a third of patients at zero. Pair a patient
> with disease and one without, and the sick one has more of it about
> 74% of the time, a tie counting half. The medians are
> 1.4 and 0.2 mm. The groups overlap, so this alone is
> no diagnosis.

We can tell groups apart. But age is not a group. How does the highest heart rate
change with age? That is for [Drawing the Line](/lectures/biostatistics/cor/).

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
