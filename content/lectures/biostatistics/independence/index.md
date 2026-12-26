---
title: The Label That Lied
description: >-
  You compare the sick and the healthy, find a gap far too large to be luck, and
  it makes no medical sense. To find out why, we count patients in small tables,
  ask what luck alone would do, and go back to the original file.
date: 2020-10-09T00:00:00.000Z
weight: 50
tags:
  - hypothesis
  - r
math: true
aliases:
  - /lectures/biostat-ukrida/05-independence/
  - /lectures/biostat-ukrida/05-independence/slide/
  - /note/biostat-ukrida/05-independence/
  - /note/biostat-ukrida/05-independence/slide/
params:
  kind: lecture
---


The planning is over. The doctor slides the folder over and taps one
column, headed "target". "That is the diagnosis. One means heart disease. Tell me
who the sick ones are. Men or women? The ones with chest pain on exercise, or
without?"

A fair request. We have a yes or no for every patient, and have just spent
[a chapter](/lectures/biostatistics/power/) on how sure to be before we believe a
difference. What could go wrong?

## Two shares, side by side

The folder also notes whose chest began to hurt during an exercise test. For now we take the column at its word, and work out in each group
the **proportion** marked sick, as on
[our first morning](/lectures/biostatistics/intro/).

As told, 75% of the women are sick and
45% of the men. Without chest pain on
exercise it is 70%, and *with* it only
23%, although such pain is a classic
warning sign.

Hold that thought. We will run a test, to learn it, but not write it up yet.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
aggregate(target ~ sex, data = heart, FUN = mean)
```

      sex    target
    1   0 0.7500000
    2   1 0.4492754

``` r
aggregate(target ~ exang, data = heart, FUN = mean)
```

      exang    target
    1     0 0.6960784
    2     1 0.2323232

{{% /lectures/code %}}

## Count both ways at once

A share hides how many patients stand behind it. So picture four pigeonholes,
and each patient's card dropping into exactly one. Such a grid of counts is a
**contingency table**.

{{% lectures/table id="tbl-pain" %}}

<div class="table-scroll">

| Chest pain on exercise | Marked healthy | Marked sick | All |
|:-----------------------|---------------:|------------:|----:|
| No                     |             62 |         142 | 204 |
| Yes                    |             76 |          23 |  99 |
| All                    |            138 |         165 | 303 |

</div>

<!--slot-->
Table 1: Every patient sits in exactly one cell.
{{% /lectures/table %}}

The totals at the edges are the **margins**. The rows of <a href="#tbl-pain" class="quarto-xref">Table 1</a> look very
different. Could luck alone have dealt them that way?

{{% lectures/code %}}

``` r
pain <- table(exang = heart$exang, target = heart$target)
addmargins(pain)
```

         target
    exang   0   1 Sum
      0    62 142 204
      1    76  23  99
      Sum 138 165 303

{{% /lectures/code %}}

## What would no relation look like?

Suppose chest pain had nothing to do with that column. Then the
99 patients with pain would be like any 99 cards
pulled from the folder, with about the usual share marked sick. That supposition
is our [**null hypothesis**](/lectures/biostatistics/hypothesis/), the claim we
try to knock down.

{{% lectures/walkthrough id="1" %}}
How many would be marked sick if pain made no difference?
<!--slot-->

1.  Find the share marked sick in the whole folder.

    165 / 303 = 54.5%

2.  Give the same share to the 99 patients with pain.

    99 × 165 / 303 = 53.9

3.  Set it beside what the folder holds.

    23 seen, 53.9 expected

{{% lectures/result %}}

With no relation we would expect about 54 of the
99 to be marked sick. We see 23.

{{% /lectures/result %}}
{{% lectures/formula %}}

For the cell in row \(i\) and column <span class="lc-nowrap">\(j\),</span> with \(n\) patients in all:

$$E_{ij} = \frac{\text{row total}_i \times \text{column total}_j}{n}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
expected <- outer(rowSums(pain), colSums(pain)) / sum(pain)
round(expected, 1)
```

         0     1
    0 92.9 111.1
    1 45.1  53.9

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Each dot in <a href="#fig-expected" class="quarto-xref">Figure 1</a> is a patient with pain.

<figure id="fig-expected">
<img src="figures/fig-expected-1.svg" alt="Two blocks of 99 dots. In the first, what we would expect with no relation, 54 dots are filled, marked sick. In the second, what the file holds, only 23 are filled." loading="lazy">
<figcaption>Figure 1: Far fewer are marked sick than chance would give.</figcaption>
</figure>

## One number for the whole table

We want one number for how far the grid we see is from the grid we expected. As with [the spread of cholesterol](/lectures/biostatistics/intro/), we
square each gap, so that nothing cancels. Then we weigh it against the count expected there: 30
patients off is a lot where you expected 50, and little where you expected 5,000.
Add the four up, and you have Pearson's **chi-squared** statistic (said
"kye-squared").

{{% lectures/walkthrough id="2" %}}
How far is our table from one with no relation?
<!--slot-->

1.  In one cell, take what we expect from what we see. All four gaps are this big.

    23 − 53.9 = −30.9

2.  Square the gap, to lose the minus sign.

    30.9² is about 955

3.  Divide it by the expected count of each of the four cells.

    955 / 92.9 = 10.3

    955 / 111.1 = 8.6

    955 / 45.1 = 21.2

    955 / 53.9 = 17.7

4.  Add up the four.

    10.3 + 8.6 + 21.2 + 17.7 = 57.8

{{% lectures/result %}}

The statistic is 57.8. With no relation, it would pass
3.8 only one time in 20.

{{% /lectures/result %}}
{{% lectures/formula %}}

\(O\) is an observed count and \(E\) the expected one:

$$\chi^2 = \sum_{i,j} \frac{(O_{ij} - E_{ij})^2}{E_{ij}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
x2 <- sum((pain - expected)^2 / expected)
x2
```

    [1] 57.7993

``` r
pchisq(x2, df = 1, lower.tail = FALSE)
```

    [1] 2.902737e-14

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So if the two were unrelated, a number this large or larger would turn up less
than once in a trillion tries. That is the **p-value**. It is not the chance that
they are unrelated.

The test assumes one row per patient and no tiny expected counts. The same sum for men
against women gives a p-value of about
2
in a million. Neither odd result looks like luck. That is no reason yet to
believe them.

## When the numbers are small

"And the young ones?" asks the doctor. "Under forty." As told,
12 of 13 without chest pain are sick, and none of
the 3 with it. With only 16 patients, three of the
four expected counts are below 5, too few to trust the chi-squared test. With so
few we can instead count every possibility.

Picture 16 names in a hat, 4 marked healthy
and 12 sick. Draw 3 without
putting any back: those are the patients with chest pain. If pain makes no
difference, that is all that happened. All three came out healthy. How often does
a hat do that?

{{% lectures/walkthrough id="3" %}}
How surprising is it that all three are marked healthy?
<!--slot-->

1.  Count the different sets of 3 names you can draw.
    Order does not matter, so divide by the 6 orders of three.

    16 × 15 × 14 / 6 = 560

2.  Count the sets made only of healthy names: leave out one of the
    4 each time.

    4 sets

3.  Every set is as likely as any other, so divide.

    4 / 560 = 0.0071

{{% lectures/result %}}

The hat gives three healthy names in about 7 draws out of
1,000.

{{% /lectures/result %}}
{{% lectures/formula %}}

The top counts the ways to draw \(x\) of the 4 healthy names and the rest from
the other 12. The bottom counts all draws of 3. This is the
**hypergeometric distribution**:

$$P(X = x) = \frac{\binom{4}{x} \binom{12}{3 - x}}{\binom{16}{3}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
chance <- dhyper(0:3, m = sum(young$target == 0),
                 n = sum(young$target == 1),
                 k = sum(young$exang == 1))
round(setNames(chance, 0:3), 4)
```

         0      1      2      3 
    0.3929 0.4714 0.1286 0.0071 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
<figure id="fig-hyper">
<img src="figures/fig-hyper-1.svg" alt="Bar chart of the chance of each number of healthy names among three drawn: none 39 percent, one 47 percent, two 13 percent, and a barely visible 0.7 percent for all three, which is marked as what we saw." loading="lazy">
<figcaption>Figure 2: What the hat gives if chest pain makes no difference. We saw the rarest result: all three marked healthy.</figcaption>
</figure>

**Fisher's exact test** adds up the chances of every result no more likely than
ours. In <a href="#fig-hyper" class="quarto-xref">Figure 2</a> only ours is that rare, so its p-value is
0.0071. The chi-squared test would have claimed
0.0009, about
8
times too small. When expected counts are small, use Fisher.

{{% lectures/deeper %}}
The small print of the two tests
<!--slot-->

**Degrees of freedom.** With the margins fixed, a 2 by 2 table has only one free
cell: choose one count and the other three follow. So the chi-squared curve used
above has one degree of freedom. A table with \(r\) rows and \(c\) columns has
<span class="lc-nowrap">\((r - 1)(c - 1)\).</span> The table of pain kinds further down has 3,
and its smallest expected count is
10.5.

**Yates' correction.** Counts move in whole steps while the curve is smooth, and
in a 2 by 2 table this tends to make the p-value come out a little small. Yates
shrinks every gap by half a patient before squaring:

$$\chi^2_{\text{Yates}} = \sum_{i,j} \frac{(|O_{ij} - E_{ij}| - 0.5)^2}{E_{ij}}$$

`R` applies it to 2 by 2 tables unless you say `correct = FALSE`. That is why its
statistic below differs a little from the one worked out by hand. With counts
like ours it hardly matters. With the young patients it matters: Yates, at
0.0096, comes much closer to
Fisher than the plain test does.

The last number is the same test for sex, where the smallest expected count is
about
44.

**Assumptions.** A common rule asks for an expected count of at least 5 in every
cell. For chest pain all are above 45.

**Two sides.** Fisher's test as used here is two-sided, the default in `R`. It is
not simply a one-sided p-value doubled.

**A trick in the code.** A share of patients is found here as a mean: the mean of
a column of zeros and ones is the proportion of ones.

{{% lectures/code %}}

``` r
chisq.test(pain)
```

        Pearson's Chi-squared test with Yates' continuity correction

    data:  pain
    X-squared = 55.945, df = 1, p-value = 7.454e-14

``` r
chisq.test(table(heart$sex, heart$target))$p.value
```

    [1] 1.876778e-06

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
young <- subset(heart, age < 40)
few <- table(exang = young$exang, target = young$target)
few
```

         target
    exang  0  1
        0  1 12
        1  3  0

``` r
chisq.test(few)$expected
```

         target
    exang    0    1
        0 3.25 9.75
        1 0.75 2.25

{{% lectures/then %}}
How surprising is it that all three are marked healthy?
{{% /lectures/then %}}

``` r
library(ggplot2)
draws <- data.frame(healthy = 0:3, p = chance)
draws$label <- sprintf(ifelse(draws$p < 0.01, "%.1f%%", "%.0f%%"),
                       100 * draws$p)
ggplot(draws, aes(healthy, p)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = label), vjust = -0.5) +
  annotate("text", x = 3, y = 0.13, label = "we saw\nthis",
           lineheight = 0.9) +
  scale_y_continuous(limits = c(0, 0.55), breaks = c(0, 0.25, 0.5),
                     labels = c("0", "25%", "50%")) +
  labs(x = "Healthy names among the 3 drawn", y = "Chance")
```

``` r
fisher.test(few)$p.value
```

    [1] 0.007142857

``` r
chisq.test(few, correct = FALSE)$p.value
```

    [1] 0.0008740872

``` r
chisq.test(few)$p.value
```

    [1] 0.009636671

{{% lectures/then %}}
The small print of the two tests
{{% /lectures/then %}}
{{% /lectures/code %}}

## How big is the difference?

A p-value says how surprising, not how big: a small difference in a huge crowd
can have a tiny one. So we compare the
groups directly, in three common ways. One share minus the other is the **difference**.
One share divided by the other is the **risk ratio**. The **odds ratio** divides
odds instead: sick against healthy, as at the racetrack,
23 to 76 with pain and
142 to 62 without.

{{% lectures/table id="tbl-size" %}}

<div class="table-scroll">

| Measure              |        Estimate | Plausible values |
|:---------------------|----------------:|-----------------:|
| Difference in shares | 46 points lower |   36 to 57 lower |
| Risk ratio           |            0.33 |     0.23 to 0.48 |
| Odds ratio           |            0.13 |     0.08 to 0.23 |

</div>

<!--slot-->
Table 2: Chest pain against none, with the column read as told.
{{% /lectures/table %}}

Each comes with a **95% confidence interval**, the plausible values. "No
difference" would be 0 in the first row of <a href="#tbl-size" class="quarto-xref">Table 2</a> and 1 in the others, and all
three stay far from it. The two ratios are far apart: an odds ratio is not a risk
ratio when the thing counted is common.

{{% lectures/deeper %}}
The three measures, step by step
<!--slot-->

Write \(p_1\) and \(p_0\) for the shares marked sick with and without chest pain.

$$\text{difference} = p_1 - p_0$$

$$\text{risk ratio} = \frac{p_1}{p_0}$$

$$\text{odds ratio} = \frac{p_1 / (1 - p_1)}{p_0 / (1 - p_0)}$$

Strictly, the second is a ratio of **prevalences** here, since we saw each
patient only once and watched nobody over time.

**Turn the columns round** and the difference merely changes sign. The odds
ratio turns upside down, from 0.13 to
7.57. The risk ratio does not: it becomes
2.53, not 1 divided by
0.33. It depends on which outcome you count, so
say which.

The intervals are the usual ones for large samples: the estimate, plus and minus
1.96 standard errors. For the two ratios this is done on the log scale and then
turned back, which is why their intervals are not the same width on both sides.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
effect <- function(tab) {
  n <- rowSums(tab)
  p <- tab[, 2] / n # share in the second column, by row
  odds <- p / (1 - p)
  est <- c(difference = p[[2]] - p[[1]],
           risk_ratio = p[[2]] / p[[1]],
           odds_ratio = odds[[2]] / odds[[1]])
  se <- c(sqrt(sum(p * (1 - p) / n)),
          sqrt(sum(1 / tab[, 2] - 1 / n)),
          sqrt(sum(1 / tab)))
  centre <- c(est[1], log(est[2:3]))
  low <- centre - 1.96 * se
  high <- centre + 1.96 * se
  low[2:3] <- exp(low[2:3])
  high[2:3] <- exp(high[2:3])
  round(cbind(est, low, high), 2)
}
```

``` r
effect(pain)
```

                 est   low  high
    difference -0.46 -0.57 -0.36
    risk_ratio  0.33  0.23  0.48
    odds_ratio  0.13  0.08  0.23

{{% /lectures/code %}}

## Something is wrong

Read as told, our data make strange claims. Chest pain on exercise goes with
*less* disease. Women are much sicker than men, although at these ages coronary
disease is more common in men. And the heart tracing, which can dip during exercise as another warning sign,
dips less in the "sick": 0.58 mm
against 1.59 on average. They are
younger, too.

You could invent a story for each. When they all point the same way, the simplest
explanation is that the column is the wrong way round.

That is a suspicion, not a proof. Changing data because we dislike the result is
how bad research is made. We need evidence from outside the file.

{{% lectures/code %}}

``` r
aggregate(cbind(oldpeak, age) ~ target, data = heart, FUN = mean)
```

      target   oldpeak      age
    1      0 1.5855072 56.60145
    2      1 0.5830303 52.49697

{{% /lectures/code %}}

## Back to the source

Our file is a copy. The original, saved here as
[cleveland.csv](/lectures/data/cleveland.csv), records the diagnosis in five
grades, from no disease upward. We match the two files on six facts that together
identify a person.

All 303 rows found their original, and the record of chest pain
agrees in every one. The diagnosis does not. Everyone our copy calls sick has **no** disease, and
everyone it calls healthy has it. Not some rows: all of them.

{{% lectures/keynumber %}}
303
<!--slot-->

of the 303 rows in our copy had the diagnosis the wrong way
round.

{{% /lectures/keynumber %}}

The label lied. We do not know who turned it round, or when. Anybody can repeat
the match.

{{% lectures/code %}}

``` r
cleveland <- read.csv("../../data/cleveland.csv")
key <- c("age", "sex", "trestbps", "chol", "thalach", "oldpeak")
anyDuplicated(cleveland[key]) # 0: no two originals share a key
```

    [1] 0

``` r
matched <- merge(heart, cleveland, by = key,
                 suffixes = c("", "_uci"))
nrow(matched)
```

    [1] 303

``` r
all(matched$exang == matched$exang_uci)
```

    [1] TRUE

``` r
table(target = matched$target, disease = matched$num > 0)
```

          disease
    target FALSE TRUE
         0     0  138
         1   165    0

{{% /lectures/code %}}

## Repairing the label

The repair is to read 0 as disease and 1 as no disease. Every later chapter
starts this way.

The test gives the very same statistic and p-value as before. Yet now 77% of
patients with chest pain on exercise have disease, against
30% without.

<figure id="fig-flip">
<img src="figures/fig-flip-1.svg" alt="Two panels of horizontal bars. With the file read as told, women (75 percent) and patients without exercise chest pain (70 percent) look sickest. After the repair, women are at 25 percent and men at 55, and patients with exercise chest pain are at 77 percent against 30 without." loading="lazy">
<figcaption>Figure 3: The same patients under the two readings of the column. The repair turns every comparison round.</figcaption>
</figure>

<a href="#fig-flip" class="quarto-xref">Figure 3</a> is the whole lesson. Swapping two columns only moves numbers to other
cells, so the sum is the same. A tiny p-value said that the two
things are related. It never said what either of them means.

{{% lectures/takeaway %}}

A p-value cannot see a wrong label.

{{% /lectures/takeaway %}}

With chest pain on exercise, the share with disease is higher by
46 points (plausible values
36 to
57). In men it is higher than
in women by
30 points
(19 to
41).

{{% lectures/code %}}

``` r
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
repaired <- table(exang = heart$exang, disease = heart$disease)
repaired
```

         disease
    exang FALSE TRUE
        0   142   62
        1    23   76

``` r
chisq.test(repaired)
```

        Pearson's Chi-squared test with Yates' continuity correction

    data:  repaired
    X-squared = 55.945, df = 1, p-value = 7.454e-14

``` r
groups <- c("Women", "Men", "No exercise\npain", "Exercise\npain")
shares <- function(sick) {
  c(mean(sick[heart$sex == 0]), mean(sick[heart$sex == 1]),
    mean(sick[heart$exang == 0]), mean(sick[heart$exang == 1]))
}
readings <- c("As the file tells it", "After the repair")
both <- data.frame(
  group = factor(rep(groups, 2), levels = rev(groups)),
  reading = factor(rep(readings, each = 4), levels = readings),
  share = c(shares(heart$target == 1), shares(heart$disease))
)
ggplot(both, aes(share, group, fill = reading)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * share)),
            hjust = -0.15) +
  facet_wrap(~reading, ncol = 1) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 0.92), breaks = c(0, 0.25, 0.5, 0.75),
                     labels = c("0", "25%", "50%", "75%")) +
  labs(x = "Share with heart disease", y = NULL)
```

``` r
effect(repaired)
```

                est  low  high
    difference 0.46 0.36  0.57
    risk_ratio 2.53 2.00  3.19
    odds_ratio 7.57 4.35 13.17

``` r
effect(table(sex = heart$sex, disease = heart$disease))
```

                est  low high
    difference 0.30 0.19 0.41
    risk_ratio 2.20 1.53 3.18
    odds_ratio 3.68 2.15 6.29

{{% /lectures/code %}}

## What else the original shows

There are smaller faults too. Where the original has a blank, for a count of
heart vessels or for another heart test, our copy wrote a number. Average the vessel count without knowing, and a
missing value turns into a fourth blood vessel. One man also appears twice, and a
woman with disease is missing: 303 rows, but
302 patients, not one row each. Leaving the
repeat out changes nothing we conclude.

{{% lectures/deeper %}}
How the two files were matched
<!--slot-->

The six facts are age, sex, resting blood pressure, cholesterol, highest heart
rate in the test and the dip in the tracing. No two patients in the original
share all six, so each of our rows can find one partner at most. All
303 found one.

The column for chest pain on exercise agrees in every matched pair. The diagnosis
was then crossed between the files: `target` in ours against `num` in the
original, where 0 is no disease and 1 to 4 are disease.

For the two other columns, the tables of codes show which of our numbers stand
where the original has an empty cell, written `<NA>`: a `ca` of 4 and a `thal`
of 0.

The repeated row is found by asking which rows of our copy appear more than once:
a man of 38, once in the original. The missing patient is the
row of the original whose six facts appear nowhere in ours: a woman of
60 with disease. In all, 5 rows have a
vessel count of 4 and 2 a test code of 0.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
table(ca = matched$ca, uci = matched$ca_uci, useNA = "ifany")
```

       uci
    ca    0   1   2   3 <NA>
      0 175   0   0   0    0
      1   0  65   0   0    0
      2   0   0  38   0    0
      3   0   0   0  20    0
      4   0   0   0   0    5

``` r
table(thal = matched$thal, uci = matched$thal_uci,
      useNA = "ifany")
```

        uci
    thal   3   6   7 <NA>
       0   0   0   0    2
       1   0  18   0    0
       2 166   0   0    0
       3   0   0 117    0

``` r
twice <- duplicated(heart) | duplicated(heart, fromLast = TRUE)
heart[twice, key]
```

        age sex trestbps chol thalach oldpeak
    164  38   1      138  175     173       0
    165  38   1      138  175     173       0

``` r
found <- do.call(paste, cleveland[key]) %in%
  do.call(paste, heart[key])
cleveland[!found, c(key, "num")]
```

        age sex trestbps chol thalach oldpeak num
    185  60   0      158  305     161       0   1

``` r
one <- unique(heart)
chisq.test(table(one$exang, one$disease))$p.value
```

    [1] 9.556466e-14

{{% /lectures/code %}}

## A bigger table

"Chest pain is more than a yes or no," says the doctor. "We noted what kind,
too." *Angina* is the pain of a heart short of blood; atypical angina is only
partly like it.

{{% lectures/table id="tbl-kinds" %}}

<div class="table-scroll">

| Kind of pain reported   | Patients | With disease |
|:------------------------|---------:|-------------:|
| No symptoms             |      143 |          73% |
| Atypical angina         |       50 |          18% |
| Pain that is not angina |       87 |          21% |
| Typical angina          |       23 |          30% |

</div>

<!--slot-->
Table 3: Disease is most common among those who reported no symptoms.
{{% /lectures/table %}}

Again, luck alone would give a table this uneven less than once in a trillion
tries. That is evidence that the four groups do not share one
proportion of disease. It does not say which of them differ.

Do not read the first row of <a href="#tbl-kinds" class="quarto-xref">Table 3</a> as advice: everyone here was sent for investigation, so those without symptoms
were sent for some other reason.

{{% lectures/code %}}

``` r
kinds <- table(cp = heart$cp, disease = heart$disease)
kinds
```

       disease
    cp  FALSE TRUE
      0    39  104
      1    41    9
      2    69   18
      3    16    7

``` r
chisq.test(kinds)
```

        Pearson's Chi-squared test

    data:  kinds
    X-squared = 81.686, df = 3, p-value < 2.2e-16

{{% /lectures/code %}}

## The same people, twice

"Some of them went through an exercise programme," the doctor says. "Fewer get
chest pain in exercise now, surely?"

For this we use a follow-up of 60 of these patients, and it is **simulated**: a
script made it up, and these visits never happened.

In this simulation, 20 had pain at the start and
9 after six months. Running the chi-squared test on the
two visits would treat 120 answers as
120 people. They are 60 people asked twice, and
the second answer leans on the first.

**McNemar's test** looks only at who switched.
45 gave the same answer both times and say
nothing about change. Of the other 15, 13 lost their pain and
2 gained it.

If the share with pain had not really changed, each switch would be a fair coin,
as likely one way as the other. A fair coin tossed 15 times lands
13 or more times on one side, either side, about
7 times in 1,000
(p = 0.0074).

The share with pain fell by 18 points, plausible values about
7 to 30. Did the
programme do that? We cannot say: there is no comparison group. Medicines or
time could explain it. The test says that the share moved, not
why. And these numbers are invented.

{{% lectures/deeper %}}
McNemar in full, and the function for each test
<!--slot-->

Call the two kinds of switcher \(b\) and <span class="lc-nowrap">\(c\).</span> The exact version of the test is
a binomial test: \(b\) heads in \(b + c\) tosses of a fair coin. The approximate
version is a chi-squared with one degree of freedom, with a correction for counts
that move in steps:

$$\chi^2 = \frac{(|b - c| - 1)^2}{b + c}$$

Its p-value here is 0.0098, close to the exact
0.0074. With so few switchers, report
the exact one.

The exact test also prints the share of switchers who lost their pain. The doctor
wants the change in the share of all \(n\) patients instead, so it gets a
large-sample interval of its own: the fall, plus and minus 1.96 times

$$\frac{\sqrt{b + c - (b - c)^2 / n}}{n}$$

Which test goes with which data, and its function in `R`. The first two need a
different patient in every count.

<div class="table-scroll">

| Your data | Use |
|:-----------------------------------|:-----------------------------------|
| Two sets of categories, expected counts of 5 or more | `chisq.test()` |
| Two sets of categories, small expected counts | `fisher.test()` |
| The same people, yes or no, twice | `mcnemar.test()`, or `binom.test()` on the switchers |

</div>
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
followup <- read.csv("../../data/followup.csv")
change <- table(month0 = followup$angina_0,
                month6 = followup$angina_6)
addmargins(change)
```

          month6
    month0  0  1 Sum
       0   38  2  40
       1   13  7  20
       Sum 51  9  60

``` r
lost <- change["1", "0"] # had pain, then none
gained <- change["0", "1"] # no pain, then pain
binom.test(lost, lost + gained)
```

        Exact binomial test

    data:  lost and lost + gained
    number of successes = 13, number of trials = 15, p-value = 0.007385
    alternative hypothesis: true probability of success is not equal to 0.5
    95 percent confidence interval:
     0.5953973 0.9834241
    sample estimates:
    probability of success 
                 0.8666667 

``` r
mcnemar.test(change)
```

        McNemar's Chi-squared test with continuity correction

    data:  change
    McNemar's chi-squared = 6.6667, df = 1, p-value = 0.009823

``` r
fall <- (lost - gained) / 60
se <- sqrt(lost + gained - (lost - gained)^2 / 60) / 60
round(c(fall = fall, low = fall - 1.96 * se,
        high = fall + 1.96 * se), 3)
```

     fall   low  high 
    0.183 0.066 0.301 

{{% /lectures/code %}}

## What we can tell the doctor

> Our copy had the diagnosis reversed in all 303 rows. Repaired,
> disease is found in 77% of patients
> with chest pain on exercise and
> 30% without, and in
> 55% of men and
> 25% of women. These are patients sent
> for investigation, and an association is not a cause.

Next time, small counts call for Fisher's test, and repeat answers for
McNemar's. Whatever you use, report the size of the difference with its interval, and first
check that the columns mean what they claim.

The doctor is quiet for a while, then turns a page. "Right. So do the sick differ
in how fast their hearts can go?" The label is repaired. Now we compare something
measured, not counted: heart rate, in
[Do the Sick Differ?](/lectures/biostatistics/par-meandiff/).
