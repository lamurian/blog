---
title: The Label That Lied
description: >-
  You compare the sick and the healthy, find a difference with a tiny p-value,
  and it makes no medical sense. Tracking down why takes contingency tables, the
  chi-squared and Fisher tests, effect sizes, and a visit to the original file.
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


The planning is over. The doctor slides the folder across the desk and taps one
column, `target`. "That is the diagnosis. One means heart disease. Tell me who the
sick ones are. Men or women? The ones with chest pain on exercise, or without?"

A fair request. We have two groups and a yes-or-no answer for every patient, and
we have just spent [a chapter](/lectures/biostatistics/power/) on how sure to be
before we believe a difference. What could go wrong?

## Two proportions, side by side

The mean of a column of zeros and ones is the proportion of ones. So the share of
"sick" patients in each group is one line per question. Here `sex` is 1 for men,
and `exang` is 1 for patients whose chest hurt during the exercise test.

As told, 75% of the women are sick, against
45% of the men. Among patients
without exercise chest pain it is
70%, and among those *with* it
only 23%.

Hold that thought. The tempting next step is to run a test, admire the tiny
p-value and start writing. We will run the test, because we need to learn it. We
will not write yet.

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

Proportions hide how many patients stand behind them. A **contingency table**
keeps the counts: one variable down the side, the other across the top, and every
patient in exactly one cell.

The sums at the edges are the **margins**: 99 patients had exercise
chest pain, 165 are marked sick, and there are 303 in all.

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

Our null hypothesis is that chest pain and `target` are unrelated. If so, the
share marked sick should be the same with and without chest pain, namely the
overall share, 165 out of 303. Apply that share to the
99 patients with pain and you get the count we would expect in
that cell. The same reasoning fills every cell:

$$E_{ij} = \frac{\text{row total}_i \times \text{column total}_j}{n}$$

With no relation we would expect about 54 sick patients
among those with chest pain. We see 23.

{{% lectures/code %}}

``` r
expected <- outer(rowSums(pain), colSums(pain)) / sum(pain)
round(expected, 1)
```

         0     1
    0 92.9 111.1
    1 45.1  53.9

{{% /lectures/code %}}

## One number for the whole table

Each cell has a gap between what we **observed**, <span class="lc-nowrap">\(O\),</span> and what we expected,
<span class="lc-nowrap">\(E\).</span> Squaring removes the signs, as it did for the standard deviation. Dividing
by \(E\) judges each gap against its own size: a gap of 30 is large beside 50 and
small beside 5,000. Add up the cells and we have Pearson's **chi-squared**
statistic:

$$\chi^2 = \sum_{i,j} \frac{(O_{ij} - E_{ij})^2}{E_{ij}}$$

If the null hypothesis is true, this number follows, roughly, a chi-squared
distribution. A 2 by 2 table with fixed margins has only one free cell: choose one
count and the other three follow. So there is one **degree of freedom**.

The approximation assumes that each row is a different patient, and that the
expected counts are not small; a common rule asks for at least 5 in every cell.
Ours are all above 45. Keep the first assumption in mind.

So if chest pain and `target` were unrelated, a statistic this large or larger
would turn up less than once in a trillion tries. `R` does all of this in one
function, and gets a slightly different number:

The difference is **Yates' correction**. Counts move in whole steps, while the
chi-squared curve is smooth, and in a 2 by 2 table this tends to make the p-value
come out a little small. Yates shrinks every gap by half a patient before squaring:

$$\chi^2_{\text{Yates}} = \sum_{i,j} \frac{(|O_{ij} - E_{ij}| - 0.5)^2}{E_{ij}}$$

`R` applies it to 2 by 2 tables unless you say `correct = FALSE`. With counts like
ours it hardly matters. The second line is the same test for sex, where the
smallest expected count is about
44.
Its p-value is tiny too. So both odd results are far too large to
be chance. That is no reason yet to believe them.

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

## When the numbers are small

"And the young ones?" asks the doctor. "Under forty."

16 patients, and three of the four expected counts are below 5. `R`
warns that the chi-squared approximation may be incorrect. For a table like this
we do not need an approximation, because we can count every possibility.

Take the margins as given: 16 young patients, of whom
4 are marked healthy (`target` 0), and
3 of whom had chest pain. If the two are unrelated, those
3 are like names drawn from a hat. We draw **without
replacement**, since nobody can be drawn twice. The number of "healthy" names in
the draw then follows the **hypergeometric distribution**:

$$P(X = x) = \frac{\binom{4}{x} \binom{12}{3 - x}}{\binom{16}{3}}$$

The top counts the ways to draw \(x\) of the 4 marked healthy and the rest from
the other 12. The bottom counts all possible draws. In `R` it is `dhyper()`:

<figure id="fig-hyper">
<img src="figures/fig-hyper-1.svg" alt="Bar chart of four probabilities: about 0.39 for none of the three, 0.47 for one, 0.13 for two, and a barely visible 0.007 for all three, which is marked as observed." loading="lazy">
<figcaption>Figure 1: The chances of each count of patients marked healthy among the three young ones with pain, if chest pain and target were unrelated. We observed three.</figcaption>
</figure>

**Fisher's exact test** adds up the probability of every table that is no more
likely than the one we saw. In <a href="#fig-hyper" class="quarto-xref">Figure 1</a> only the observed bar qualifies. That is
a two-sided test, the default in `R`, and it is not simply a one-sided p-value
doubled.

The exact answer is 0.0071. The plain
chi-squared claims
0.0009,
about 8 times too small. Yates comes much closer. When expected counts are
small, use Fisher.

Read the table as told, though, and it says that
12 of 13 young patients without chest pain are
sick, and none of the 3 with it. Odd, again.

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

``` r
chance <- dhyper(0:3, m = sum(young$target == 0),
                 n = sum(young$target == 1),
                 k = sum(young$exang == 1))
round(setNames(chance, 0:3), 4)
```

         0      1      2      3 
    0.3929 0.4714 0.1286 0.0071 

``` r
library(ggplot2)
draws <- data.frame(healthy = 0:3, p = chance)
ggplot(draws, aes(healthy, p)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%.3f", p)), vjust = -0.5) +
  annotate("text", x = 3, y = 0.09, label = "observed") +
  scale_y_continuous(limits = c(0, 0.55)) +
  labs(x = "Marked healthy among the 3 with chest pain",
       y = "Probability")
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

{{% /lectures/code %}}

## How big is the difference?

A p-value says how surprising the data would be if there were no relation. It
says nothing about how strong the relation is. For that we have three measures,
each comparing the group with chest pain to the group without:

- the **difference in proportions**, one share minus the other;
- the **risk ratio**, one share divided by the other (strictly a ratio of
  prevalences here, since we saw each patient once);
- the **odds ratio**, the same division using odds, <span class="lc-nowrap">\(p / (1 - p)\).</span>

Each needs a confidence interval. This function computes all three, with the
usual large-sample intervals, built on the log scale for the two ratios:

Patients with exercise chest pain are marked sick
46 percentage points *less*
often. That is about a third as often, with odds about an eighth as high. The
intervals stay far from "no difference", which is 0 for the difference and 1 for
the ratios. Note how far apart the two ratios are: an odds ratio is not a risk
ratio when the outcome is common.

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

Time to put the clues on the table. Read as told, our data claim that:

- chest pain on exertion, a classic sign of a heart short of blood, goes with
  *less* disease;
- among people sent in for a heart problem, women are much sicker than men,
  although at these ages coronary disease is more common in men.

More clues are easy to check. `oldpeak` measures a dip in the heart tracing
during exercise, another classic warning sign.

The "sick" patients have *less* of that dip, and they are younger. You could
invent a story for any one of these. You should not need a new story for every
one, when they all point the same way. The simplest explanation is that nothing medical is going
on, and `target` is the wrong way round.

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

Our file is a copy. The UCI repository has the original, saved here with column
names added as [cleveland.csv](/lectures/data/cleveland.csv). Its
diagnosis is `num`: 0 for no disease, 1 to 4 for disease. The patients are in a
different order, so we match them on six columns that together identify a person.

No two patients in the original share all six values, so each of our rows can
find one partner at most. Now match them, and cross the two diagnoses:

Getting 303 rows out means every one of ours found its original. The chest pain column agrees
in every one, so that is not the culprit. And look at the last table. Every
patient with `target` 1 has **no** disease in the original. Every patient with
`target` 0 has it. Not some rows: all of them.

The label lied. We do not know who turned it round, or when. We do know that it
happened, and you can run the lines above to see it yourself.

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

The fix is one line, and every later chapter starts with it.

Compare this with the first test. The same statistic,
55.9, and the same p-value. Yet now
77% of patients with exercise
chest pain have disease, against
30% without.

<figure id="fig-flip">
<img src="figures/fig-flip-1.svg" alt="Two panels of horizontal bars. With target equal to 1 read as disease, women (75 percent) and patients without exercise chest pain (70 percent) look sickest. With the repaired label, women are at 25 percent and men at 55, and patients with exercise chest pain are at 77 percent against 30 without." loading="lazy">
<figcaption>Figure 2: The same patients under the two readings of the column. The repaired label turns every comparison round.</figcaption>
</figure>

<a href="#fig-flip" class="quarto-xref">Figure 2</a> is the whole lesson. **A p-value cannot see a wrong label.** Swapping the
two columns of a table moves the same numbers to other cells, and the sum comes
out the same. A tiny p-value was evidence that the two columns are related. It
never said what either of them means.

Here are the effect sizes again, this time for disease:

With exercise chest pain the share with disease is higher by
46 points. The difference has
merely changed sign, and the odds ratio has turned upside down, from
0.13 to
7.57. The risk ratio has not: it is
2.53, and not 1 divided by
0.33. A risk ratio depends on which outcome you
count, so say which. The second table compares men with women. The share with
disease is higher in men by
30
points.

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
shares <- function(sick) {
  c("women" = mean(sick[heart$sex == 0]),
    "men" = mean(sick[heart$sex == 1]),
    "no chest pain" = mean(sick[heart$exang == 0]),
    "chest pain" = mean(sick[heart$exang == 1]))
}
both <- data.frame(
  group = factor(rep(names(shares(heart$disease)), 2),
                 levels = rev(names(shares(heart$disease)))),
  reading = rep(c("As told", "Repaired"), each = 4),
  share = c(shares(heart$target == 1), shares(heart$disease))
)
ggplot(both, aes(share, group)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * share)),
            hjust = -0.15) +
  facet_wrap(~reading) +
  theme(panel.spacing.x = unit(2, "lines")) +
  scale_x_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1),
                     labels = c("0", "50%", "100%")) +
  labs(x = "Share with disease", y = NULL)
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

The two files, side by side, show two smaller problems. Our copy has a
column `ca`, a count of heart vessels from 0 to 3, and `thal`, a test result with
three codes. Compare them with the original:

The original leaves some cells empty, shown as `<NA>`. Our copy filled them with
numbers: a `ca` of 4 and a `thal` of 0 both mean *missing*. Average `ca` without
knowing this and missing data becomes a fourth vessel.

Now the first assumption of our tests, one row per patient. It is worth checking:

One man of 38 appears twice in our copy, and once in the original. And one woman
of 60 in the original is not in our copy at all. We have 303 rows but
only 302 patients.

Leaving the repeated row out of the repaired table changes nothing we would
conclude:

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

"Chest pain is more than a yes or no," says the doctor. "We noted what kind, too."
The chi-squared test is not limited to 2 by 2. The column `cp` holds four kinds of
chest pain as the patient described it: 0 no symptoms, 1 atypical angina, 2 pain that is
not angina, 3 typical angina.

A table with \(r\) rows and \(c\) columns has \((r - 1)(c - 1)\) degrees of
freedom, here 3, and the smallest expected count is
10.5. The tiny p-value is evidence that
the four groups do not share one proportion of disease. It does not say which of
them differ. The
highest share is among patients who reported no chest pain at all. Do not read
that as advice: everyone here was sent for investigation, so those without pain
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

For this we use `followup.csv`, and it is **simulated**. A script made it up for
60 of these patients, to give us something measured twice. These visits never
happened. `angina_0` is chest pain in exercise at the start, `angina_6` after six
months.

In this simulation, 20 of 60 had pain at the start and
9 after six months. The habit from earlier says: put the
two time points in a table and run the chi-squared test. That treats 120 answers
as 120 different people. They are 60 people, asked twice, and a person's second
answer leans on the first. The independence assumption is broken, so whatever
p-value it prints cannot be trusted.

**McNemar's test** starts from the people themselves. The
45 who gave the same answer both times tell
us nothing about change. The news is in the other
15: 13 lost their pain and
2 gained it. If the share with pain did not really change, each
of these switches is as likely to go one way as the other, a fair coin. So the
exact version is a binomial test, and the approximate version is a chi-squared
with one degree of freedom, <span class="lc-nowrap">\((|b - c| - 1)^2 / (b + c)\),</span> where \(b\) and \(c\)
are the two kinds of switcher.

The exact p-value is
0.0074 and the corrected
approximation gives 0.0098. With so few
switchers, report the exact one. The binomial output describes the share of
switchers who lost their pain. The doctor wants the change in the share of all
patients, so we compute that with a large-sample interval of its own, rough with
so few switchers:

The share fell by 18 points, with a 95% confidence interval of
about 7 to
30. Did the programme do that? We cannot say.
There is no comparison group. Medicines, caution, a better day for the second
test, or simply time could all change the answer. The test tells us the share
moved, not why. And here the numbers are invented.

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

> The diagnosis column in our copy was reversed in all 303 rows; I checked
> it against the original. With it repaired, disease is found in
> 77% of patients with exercise chest pain and 30% of those without,
> and in 55% of men and 25% of women. These are patients sent
> for investigation, not people off the street, and an association is not a cause.

And for next time, which test goes with which data. The first two need a different
patient in every count.

<div class="table-scroll">

| Your data | Use |
|:-----------------------------------|:-----------------------------------|
| Two categorical variables, expected counts 5 or more | `chisq.test()` |
| Two categorical variables, small expected counts | `fisher.test()` |
| The same people, yes or no, twice | `mcnemar.test()`, or `binom.test()` on the switchers |

</div>

Whatever you use, report the size of the difference with its interval, and before
any of it, check that the columns mean what they claim.

The doctor is quiet for a while, then turns a page. "Right. So do the sick differ
in how fast their hearts can go?" The label is repaired. Now we compare something
measured, not counted: heart rate, in
[Do the Sick Differ?](/lectures/biostatistics/par-meandiff/).
