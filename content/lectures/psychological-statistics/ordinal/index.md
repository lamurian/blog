---
title: How Far Is "Often" from "Always"?
description: >-
  Answers such as "several days" come in an order, but nobody has measured the
  steps between them. A model that uses nothing but the order shows when an
  ordinary average of the answers can be trusted, and when it cannot.
date: 2023-07-29T00:00:00.000Z
weight: 50
tags:
  - psychology
  - regression
  - r
math: true
aliases:
  - /lectures/stats-in-psych/ordinal/
  - /lectures/stats-in-psych/ordinal/slide/
params:
  kind: lecture
---


The doctor has a form and a pencil. "'Several days' is 1. 'More than half the
days' is 2. 'Nearly every day' is 3. Add them up. It is arithmetic."

"Is it?" says the psychologist. "Is the step from 0 to 1 as long as the step
from 2 to 3?"

Think of a race. First, second and third place give the order of the runners,
not the seconds between them. You can compute the average place of a running
club, but what would it measure? Answers on a questionnaire are such places:
**ordinal**, in order, with steps of unknown length.

The form on the desk is the **PHQ-9**, nine questions about symptoms of
depression in the last two weeks. Each answer counts from 0, "not at all", to 3,
"nearly every day", so the sum runs from 0 to 27.
[The previous chapter](/lectures/psychological-statistics/regression/) treated such sums as
ordinary numbers. Were we allowed to?

## One question about being tired

Our clinic did not ask its patients, so we borrow answers that adults in the
United States gave to an interviewer in a national health survey, 2005 to
2023.[^1]

We take everyone of 20 or older who had been told of coronary heart disease or a
heart attack and answered all nine questions, 2,527
people, and as many who had never been told so, of the same sex and about the
same age. This **matching** makes the groups alike in sex and age, so no share
here is the share in any population. None of these people is our patient.

Our question is the fourth, "feeling tired or having little energy". (The ninth
asks about thoughts of being better off dead or of self-harm. We do not use it.
In a real clinic, a person follows up any answer to it above "not at all" the
same day.)

<figure id="fig-bars">
<img src="figures/fig-bars-1.svg" alt="Horizontal bars in pairs, one pair for each of four answers. Without a heart condition, not at all is 59%, several days 27%, more than half the days 7% and nearly every day 8%. With one, the shares are 43%, 30%, 10% and 17%." loading="lazy">
<figcaption>Figure 1: Tiredness in US adults with and without a heart condition, matched on sex and age. Each group adds up to 100%.</figcaption>
</figure>

With a heart condition, <a href="#fig-bars" class="quarto-xref">Figure 1</a> shows, "not at all" is rarer and every other
answer more common. But how big is the difference as a whole, and how sure are
we?

{{% lectures/code %}}

``` r
nhanes <- read.csv("../../data/nhanes.csv")
nhanes$group <- factor(nhanes$heart,
  labels = c("no heart condition", "heart condition"))
nhanes$decades <- (nhanes$age - 65) / 10 # 0 means 65 years
answers <- c("not at all", "several days",
             "more than half the days", "nearly every day")
counts <- table(nhanes$group, nhanes$phq4)
shares <- prop.table(counts, 1) # shares within each group
counts
```

                        
                            0    1    2    3
      no heart condition 1486  682  168  191
      heart condition    1095  753  256  423

``` r
round(shares, 3)
```

                        
                             0     1     2     3
      no heart condition 0.588 0.270 0.066 0.076
      heart condition    0.433 0.298 0.101 0.167

``` r
library(ggplot2)
long <- as.data.frame(shares)
names(long) <- c("group", "answer", "share")
long$answer <- factor(long$answer, 0:3, answers)
greys <- c("#d5dada", "#9fcbce", "#2b7f86", "#0b474d")
broken <- setNames(c("not at all", "several\ndays",
  "more than half\nthe days", "nearly\nevery day"), answers)
beside <- position_dodge2(reverse = TRUE, padding = 0.1)
ggplot(long, aes(share, answer, fill = group)) +
  geom_col(position = beside, width = 0.8) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * share)),
            position = position_dodge2(0.8, reverse = TRUE),
            hjust = -0.15) +
  scale_fill_manual(values = c("#9fcbce", "#0b474d")) +
  scale_x_continuous(limits = c(0, 0.72), breaks = NULL) +
  scale_y_discrete(limits = rev, labels = broken) +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## The doctor takes an average

The doctor averages the numbers of the answers.

{{% lectures/walkthrough id="1" %}}
What is the doctor's average in each group?
<!--slot-->

1.  With a heart condition, count the people who gave answer 0, 1, 2 and 3.

    1,095; 753; 256; 423

2.  Add up the numbers of their answers, and share the total among them.

    753 + 2 × 256 +
    3 × 423 = 2,534

    2,534 / 2,527 =
    1.00

3.  Do the same without a heart condition.

    1,591 / 2,527 =
    0.63

{{% lectures/result %}}

The averages are 1.00 with a
heart condition and 0.63
without.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The usual test for two averages, the
[t-test](/lectures/biostatistics/par-meandiff/), gives the difference of
0.37 a range of plausible values, from 0.32 to
0.43 (a 95% confidence interval). If the true averages were
equal, such a gap would almost never turn up. The test takes for granted that
people answer independently of one another.

The catch is in step two, which counts "more than half the days" as worth
exactly two of "several days". Nobody measured that. A difference of 0.37 of a
step is a length only if the steps have lengths.

{{% lectures/code %}}

``` r
naive <- t.test(phq4 ~ group, data = nhanes)
naive
```

        Welch Two Sample t-test

    data:  phq4 by group
    t = -13.184, df = 4876, p-value < 2.2e-16
    alternative hypothesis: true difference in means between group no heart condition and group heart condition is not equal to 0
    95 percent confidence interval:
     -0.4286616 -0.3176779
    sample estimates:
    mean in group no heart condition    mean in group heart condition 
                           0.6296003                        1.0027701 

{{% /lectures/code %}}

## Then the doctor takes sides

"Fine," says the doctor. "Tired or not tired." A yes or no needs no steps. Let
any tiredness count as yes, and compare the groups by their **odds**: how many
say yes for each one who says no.

{{% lectures/walkthrough id="2" %}}
How much higher are the odds of being tired with a heart condition?
<!--slot-->

1.  Without a heart condition, divide the number with some tiredness by the
    number with none.

    1,041 / 1,486 = 0.70

2.  Do the same with a heart condition.

    1,432 / 1,095 = 1.31

3.  Divide the second odds by the first.

    1.31 / 0.70 = 1.87

{{% lectures/result %}}

The odds are 1.87 times as high with a heart condition:
the **odds ratio**.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

An odds ratio of 1 would mean no difference. Comparing people of the same age and
sex, with [logistic regression](/lectures/biostatistics/glm/), the usual model
for a yes or no, gives
1.89.

But four ordered answers can be cut in three places. Draw the line higher and the
odds ratio climbs: 2.25 for "more than half the days" or
worse, 2.49 for "nearly every day" alone. Each cut throws
information away, and whoever chooses the cut chooses the headline.

{{% lectures/code %}}

``` r
cut_at <- function(k) {
  m <- glm(phq4 >= k ~ heart + decades + sex,
           family = binomial, data = nhanes)
  c(cut = k, exp(c(or = coef(m)[["heart"]],
                   confint.default(m)["heart", ])))
}
cuts <- t(sapply(1:3, cut_at))
round(cuts, 2)
```

         cut   or 2.5 % 97.5 %
    [1,]   1 1.89  1.69   2.12
    [2,]   2 2.25  1.95   2.60
    [3,]   3 2.49  2.07   2.98

{{% /lectures/code %}}

## A tiredness we cannot see

We want all four answers in their order, without saying how long the steps are.
Imagine that each person carries some amount of tiredness, smooth, with no gaps,
and compares it with three fences in their head. Below the first fence the answer
is "not at all", between the first and the second "several days", and so on. The
fences may stand at any distance from each other.

Now let everybody stand along a line, from fresh to exhausted. The crowd makes a
hill, here bell-shaped. Suppose that a heart condition adds the same amount of
tiredness to everyone, while the fences stay put. We place the fences so that the
group without a heart condition gets exactly its own four shares. Then we push
its hill to the right by 0.7, a trial value, and count again.

The pushed hill puts 41% of people at "not at all" and
14% at "nearly every day". The heart group said
43% and 17%: close, with a single push.

<figure id="fig-fences">
<img src="figures/fig-fences-1.svg" alt="Two bell-shaped hills, one above the other, crossed by the same three dashed upright lines. The lower hill sits to the right of the upper one, so less of it lies left of the first line and more of it right of the last line." loading="lazy">
<figcaption>Figure 2: The fences stay, the hill moves: below, it is pushed 0.7 to the right. US adults without a heart condition set the fences.</figcaption>
</figure>
{{% lectures/code %}}

``` r
fences <- qlogis(cumsum(shares[1, 1:3])) # group without
pushed <- diff(c(0, plogis(fences - 0.7), 1))
round(rbind("pushed curve" = unname(pushed),
            "heart, seen" = shares[2, ]), 3)
```

                     0     1     2     3
    pushed curve 0.415 0.335 0.109 0.141
    heart, seen  0.433 0.298 0.101 0.167

``` r
x <- seq(-5, 7, 0.01)
curve <- data.frame(x, y = c(dlogis(x), dlogis(x - 0.7)),
  group = factor(rep(levels(nhanes$group), each = length(x)),
                 levels(nhanes$group)))
curve$answer <- factor(answers[findInterval(curve$x, fences) + 1],
                       answers)
ggplot(curve, aes(x, y)) +
  geom_area(aes(fill = answer), position = "identity") +
  geom_line() +
  geom_vline(xintercept = fences, linetype = "dashed") +
  facet_wrap(~group, ncol = 1) +
  scale_fill_manual(values = greys) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = "Hidden tiredness, less to more", y = NULL,
       fill = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Let the model place the fences

**Proportional odds regression** finds the best push and the best fences from
everybody at once, allowing for age and sex.

Its best push is 0.70, close to the 0.7 we tried. It turns
into an odds ratio.

{{% lectures/keynumber %}}
2.01
<!--slot-->

times as high: the odds of answering above a fence, with a heart condition, at
the same age and sex. Plausible values run from
1.81 to 2.24 (a 95%
confidence interval).

{{% /lectures/keynumber %}}

The model assumes that this one number holds at all three fences: that is what
"proportional odds" means.[^2] To a patient, chances are easier to say.

{{% lectures/table %}}
<div class="table-scroll">

| Answer                  | No heart condition | Heart condition |
|:------------------------|-------------------:|----------------:|
| not at all              |                 50 |              33 |
| several days            |                 30 |              33 |
| more than half the days |                  9 |              13 |
| nearly every day        |                 12 |              21 |

</div>
<!--slot-->
What the model expects of 100 women aged 65. Rounded, so a column may not add to 100.
{{% /lectures/table %}}

The **common misreading** is "heart patients are twice as likely to be tired".
An odds ratio is not a ratio of chances. At least several days of tiredness is
expected in about 50 of 100 such women without a heart
condition and 67 with one: 1.3
times the chance. The chance of "nearly every day" is 1.8 times as high.

{{% lectures/deeper %}}
The fitted model, line by line
<!--slot-->

The function is `polr()` from the `MASS` package. `ordered()` tells it that the
answers have an order, and `Hess = TRUE` keeps what is needed for standard
errors. It is also called the **cumulative logit** model. It assumes that people
answer independently, and that age acts in a straight line on the log-odds scale.
The bell-shaped hill is a curve called the **logistic**. The survey sampled
people in clusters and with unequal chances, which we ignore.

**Coefficients** are pushes of the hidden tiredness, in log-odds. `heart` is
0.70; positive means towards higher answers. `decades`
is −0.09: each ten years older goes with slightly less
tiredness at the same sex and heart status. `sexmale` is
−0.58: men report less than women.

**Intercepts** are the three fences: −0.01,
1.36 and 2.00. `0|1` is the fence between
answers 0 and 1. They belong to the reference person, a woman of 65 without a
heart condition. The formula behind them is

$$\log \frac{P(Y \le k)}{P(Y > k)} = \zeta_k - \eta$$

$$\eta = b_1 h + b_2 d + b_3 m$$

where \(Y\) is the answer and \(\zeta_k\) is the fence above answer <span class="lc-nowrap">\(k\).</span> In the
second line \(h\) is 1 with a heart condition, \(d\) is age in decades from 65,
and \(m\) is 1 for a man. Note
the **minus**. `polr()` puts it there so that a positive coefficient means higher
answers. Software that writes a plus gives the opposite sign, so check before you
copy a number.

**Std. Error** and **t value** are as usual, but no p-value is printed. A t value
beyond about 2 either way means that the data fit badly with "no push". For
`heart` it is 12.9, about as large as the t-test's
13.2: on this question the two agree. (The t-test
does not need bell-shaped answers, because with thousands of people the *means*
behave well, but it does need the codes to be numbers.) For the
fences it asks whether a fence stands at zero, which nobody wants to know. The
**deviance** and **AIC** only serve to compare models fitted to
[the same people](/lectures/biostatistics/glm/). Better than a p-value is an
interval: `confint()` gives one for each coefficient, and `exp()` turns both into
odds ratios.

The odds ratio belongs to the *fences*, not to single answers. The chance of
answering exactly "several days" is only 1.1
times as high, because tiredness moves people into that answer and out of it at
the same time. Nor is it a fact about "nearly every day" alone, since the model
claims it for every fence.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
fit <- MASS::polr(ordered(phq4) ~ heart + decades + sex,
                  data = nhanes, Hess = TRUE)
summary(fit)
```

    Call:
    MASS::polr(formula = ordered(phq4) ~ heart + decades + sex, data = nhanes, 
        Hess = TRUE)

    Coefficients:
               Value Std. Error t value
    heart    0.69998    0.05428  12.897
    decades -0.08631    0.02235  -3.862
    sexmale -0.57677    0.05627 -10.250

    Intercepts:
        Value    Std. Error t value 
    0|1  -0.0117   0.0536    -0.2187
    1|2   1.3567   0.0572    23.7205
    2|3   2.0037   0.0626    32.0175

    Residual Deviance: 11489.01 
    AIC: 11501.01 

``` r
ratios <- exp(cbind(or = coef(fit), confint(fit)))
round(ratios, 2)
```

              or 2.5 % 97.5 %
    heart   2.01  1.81   2.24
    decades 0.92  0.88   0.96
    sexmale 0.56  0.50   0.63

``` r
who <- data.frame(heart = c(0, 1), decades = 0, sex = "female")
probs <- predict(fit, who, type = "probs")
rownames(probs) <- levels(nhanes$group)
round(probs, 3)
```

                           0     1     2     3
    no heart condition 0.497 0.298 0.086 0.119
    heart condition    0.329 0.329 0.128 0.214

``` r
# the heart row by hand: move the fences, take differences
round(unname(diff(c(0, plogis(fit$zeta - coef(fit)["heart"]),
                    1))), 3)
```

    [1] 0.329 0.329 0.128 0.214

``` r
at_least <- sapply(2:4, function(k)
  rowSums(probs[, k:4, drop = FALSE]))
times <- at_least[2, ] / at_least[1, ]
round(times, 2)     # "at least" answers 1, 2 and 3
```

    [1] 1.33 1.67 1.80

``` r
round(probs[2, ] / probs[1, ], 2) # each answer alone
```

       0    1    2    3 
    0.66 1.10 1.49 1.80 

{{% /lectures/code %}}

## Does one number serve all three fences?

Averaged over each group, the model's chances lie close to what people said. But
does one odds ratio serve all three fences? We lay the three yes-or-no cuts
beside it.

<figure id="fig-cuts">
<img src="figures/fig-cuts-1.svg" alt="Three dots with upright intervals rise from left to right, from about 1.9 to about 2.5. A dashed line in a shaded band near 2.0 runs across. The first dot lies just below it and the third well above it. A dotted line at 1, no difference, is far below all of them." loading="lazy">
<figcaption>Figure 3: Odds ratio at each cut (dots, 95% intervals) and the single one (dashed line, band). US adults.</figcaption>
</figure>

They climb, and the last one sits above the band. A formal test, for the heart
condition alone, says that this is more than chance: if one number were enough, a
misfit this large would turn up in only about 6 samples in
1,000. With 5,054 people a test notices small things, though, and
that model misses no share by more than 1.6
percentage points.

The model also assumes the same push at every age. That assumption fits worse:
the odds ratio is 3.0 under 55 and 1.7 from
75. Our verdict is that the direction is clear at every fence, and
2.0 is a fair summary. It understates the difference
at the top answer and among younger people, and a report should say both.

{{% lectures/deeper %}}
How we checked, and what to report
<!--slot-->

For <a href="#fig-check" class="quarto-xref">Figure 4</a> we average the model's predicted chances over the people of each
group and lay them beside the observed shares. A good picture is not yet a check
of the main assumption.

<figure id="fig-check">
<img src="figures/fig-check-1.svg" alt="Two panels, one per group, with four answers in each. Filled circles for the observed shares and crosses for the model's chances lie close together for every answer." loading="lazy">
<figcaption>Figure 4: The model’s chances lie close to the shares that people gave. US adults.</figcaption>
</figure>

The formal test compares a model with the heart condition alone against the
eight observed shares themselves. It rejects (\(p\) =
0.006). Part of the trouble is the shape of the hill. With a
normal curve in place of the logistic (a **probit** model) the same test gives
\(p\) = 0.19.

For age, we fit the model within four age bands.

{{% lectures/table %}}
<div class="table-scroll">

| Age         | People | Odds ratio |
|:------------|-------:|-----------:|
| 20 to 54    |    676 |       3.00 |
| 55 to 64    |  1,132 |       1.98 |
| 65 to 74    |  1,588 |       2.07 |
| 75 and over |  1,547 |       1.71 |

</div>
<!--slot-->
Heart condition against none, adjusted for sex.
{{% /lectures/table %}}

Letting the odds ratio change with age improves the model (\(p\) =
0.008). The file records every age of 80 or more as 80.

Had the cuts differed widely, or pointed in opposite directions, we would report
them one by one, or use a model that lets the odds ratio differ between fences
(**partial** proportional odds). Other families of ordinal models exist
too.[^3]

Another job is to find out what a set of questions measures. For that, a
simulation study advised methods made for ordered answers when there are fewer
than five to choose from.[^4] Ours have four. We meet those methods in
[Now Commit to It](/lectures/psychological-statistics/cfa/).

A sentence for a paper:

> Among 5,054 US adults, matched on sex and
> age, those ever told of coronary heart disease or a heart attack reported
> feeling tired or having little energy more often (proportional odds ratio
> 2.01, 95% CI
> 1.81 to
> 2.24, adjusted for age and sex). The odds
> ratio rose from 1.89 at the lowest cut to
> 2.49 at the highest, and was larger in younger
> people.

{{% lectures/code %}}

``` r
model <- as.data.frame(as.table(average))
names(model) <- names(long)
model$answer <- factor(model$answer, 0:3, answers)
both <- rbind(data.frame(long, what = "observed"),
              data.frame(model, what = "model"))
ggplot(both, aes(share, answer, shape = what, colour = what)) +
  geom_point(size = 3, stroke = 1.2) +
  facet_wrap(~group) +
  scale_shape_manual(values = c(model = 4, observed = 16)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_x_continuous(labels = function(x) paste0(100 * x, "%")) +
  scale_y_discrete(limits = rev, labels = broken) +
  labs(x = "Share of the group", y = NULL,
       shape = NULL, colour = NULL)
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
average <- rowsum(fitted(fit), nhanes$group) /
  as.vector(table(nhanes$group))
round(average, 3)
```

                           0     1     2     3
    no heart condition 0.594 0.255 0.065 0.086
    heart condition    0.425 0.314 0.104 0.158

``` r
one <- MASS::polr(ordered(phq4) ~ heart, data = nhanes,
                  Hess = TRUE)
free <- -2 * sum(counts * log(shares)) # deviance of the shares
misfit <- deviance(one) - free
p_one <- pchisq(misfit, df = 2, lower.tail = FALSE)
c(misfit = misfit, p = p_one)
```

          misfit            p 
    10.168494864  0.006193546 

``` r
# model minus observed, in percentage points
off <- predict(one, data.frame(heart = 0:1), type = "probs") -
  unclass(shares)
rownames(off) <- levels(nhanes$group)
round(100 * off, 1)
```

                          0    1    2    3
    no heart condition  0.6 -1.5 -0.1  1.1
    heart condition    -0.8  1.6  0.2 -1.0

``` r
# the same with a normal curve for the hidden tiredness
bell <- update(one, method = "probit")
p_bell <- pchisq(deviance(bell) - free, 2, lower.tail = FALSE)
p_bell
```

    [1] 0.1928508

``` r
band <- cut(nhanes$age, c(19, 54, 64, 74, 80),
  labels = c("20 to 54", "55 to 64", "65 to 74", "75 and over"))
or_in <- function(d) {
  m <- MASS::polr(ordered(phq4) ~ heart + sex, data = d,
                  Hess = TRUE)
  exp(coef(m)[["heart"]])
}
by_age <- sapply(split(nhanes, band), or_in)
round(by_age, 2)
```

       20 to 54    55 to 64    65 to 74 75 and over 
           3.00        1.98        2.07        1.71 

``` r
table(band)
```

    band
       20 to 54    55 to 64    65 to 74 75 and over 
            676        1132        1588        1547 

``` r
varies <- update(fit, . ~ . + heart:decades) # differs by age
p_age <- pchisq(deviance(fit) - deviance(varies), 1,
                lower.tail = FALSE)
p_age
```

    [1] 0.008155264

``` r
ggplot(as.data.frame(cuts), aes(cut, or)) +
  annotate("rect", xmin = 0.6, xmax = 3.4, fill = "#0f7981",
           ymin = ratios["heart", 2], ymax = ratios["heart", 3],
           alpha = 0.2) +
  geom_hline(yintercept = ratios["heart", 1],
             linetype = "dashed") +
  geom_hline(yintercept = 1, linetype = "dotted") +
  annotate("text", x = 0.6, y = 1.14, label = "1 = no difference",
           hjust = 0) +
  annotate("text", x = 3.4, y = 1.62, label = "single odds ratio",
           hjust = 1, colour = "#0f7981") +
  geom_pointrange(aes(ymin = `2.5 %`, ymax = `97.5 %`)) +
  scale_y_continuous(limits = c(1, 3.05)) +
  scale_x_continuous(breaks = 1:3, labels = c(
    "several days\nor more", "more than half\nor more",
    "nearly every\nday")) +
  labs(x = "Answer counted as yes", y = "Odds ratio")
```

{{% lectures/then %}}
How we checked, and what to report
{{% /lectures/then %}}
{{% /lectures/code %}}

## When does the average mislead?

Here the doctor's average and the model agree. So why bother? Two things can go
wrong with an average.

The first is the step lengths. We tried other numbers for the answers, keeping
their order, such as guessed days out of 14. Measured against the spread of the
answers, the gap between the groups hardly moved. That is not luck. At all three cuts the heart group has more people
above the line, so no numbering that keeps the order can turn the result round.
If the cuts pointed in different directions, the numbering could decide which
group comes out higher.

{{% lectures/deeper %}}
Trying other numbers, and why the result cannot flip
<!--slot-->

To compare the numberings, we measure each gap between the groups in
[standard deviations](/lectures/psychological-statistics/effect/), a yardstick for how
much the answers vary.

{{% lectures/table %}}
<div class="table-scroll">

| Numbers for the four answers | Gap in standard deviations |
|:-----------------------------|---------------------------:|
| 0, 1, 2, 3                   |                       0.37 |
| 0, 1, 2, 5: long last step   |                       0.36 |
| 0, 3, 4, 5: long first step  |                       0.36 |
| 0, 4, 9.5, 13: days          |                       0.37 |

</div>
<!--slot-->
Four numberings, much the same gap.
{{% /lectures/table %}}

Take any scores \(s_0 < s_1 < s_2 < s_3\) for the four answers. The difference
between two means can be built from the three cuts. Here \(d_k\) is the
difference between the groups in the share at answer \(k\) or above.

$$\begin{aligned}
\Delta = {} & (s_1 - s_0)\,d_1 \\
  & + (s_2 - s_1)\,d_2 \\
  & + (s_3 - s_2)\,d_3
\end{aligned}$$

Every step \(s_k - s_{k-1}\) is positive. So if the three \(d_k\) are all
positive, the difference \(\Delta\) is positive too.

Here they are 0.155, 0.127, 0.092. With steps of 1 their sum,
0.37, is the difference between the means.

{{% lectures/code %}}

``` r
above <- sapply(1:3, function(k)
  tapply(nhanes$phq4 >= k, nhanes$group, mean))
d <- above[2, ] - above[1, ]
round(d, 3)
```

    [1] 0.155 0.127 0.092

``` r
sum(d) # steps of 1: the difference between the means
```

    [1] 0.3731698

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
codes <- list("0 1 2 3" = 0:3, "long last step" = c(0, 1, 2, 5),
  "long first step" = c(0, 3, 4, 5), "days" = c(0, 4, 9.5, 13))
recoded <- t(sapply(codes, function(s) {
  y <- s[nhanes$phq4 + 1]
  pooled <- sqrt(mean(tapply(y, nhanes$group, var)))
  c(gap_in_sd = unname(diff(tapply(y, nhanes$group, mean))) /
      pooled, t = -t.test(y ~ nhanes$group)$statistic[[1]])
}))
round(recoded, 2)
```

                    gap_in_sd     t
    0 1 2 3              0.37 13.18
    long last step       0.36 12.62
    long first step      0.36 12.79
    days                 0.37 13.12

{{% lectures/then %}}
Trying other numbers, and why the result cannot flip
{{% /lectures/then %}}
{{% /lectures/code %}}

## The same level, a different spread

The second trap is nastier. Suppose two groups have the *same* average hidden
tiredness, but one is more varied. We invent such people. They are
**simulated**: not our patients, and not from the survey.

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="Two bell-shaped hills with the same centre, one above the other. The upper one is tall and narrow, the lower one low and wide. Three dashed upright lines stand right of the centre. Much more of the wide hill lies beyond the last line." loading="lazy">
<figcaption>Figure 5: SIMULATED people: the same centre, different widths, the same fences.</figcaption>
</figure>

In <a href="#fig-spread" class="quarto-xref">Figure 5</a> the fences stand right of the centre, so most people answer "not
at all", the lowest there is: the floor. The varied group's exhausted people
climb over more fences, while its very fresh ones can only say "not at all". So the average answer is 0.61 in
the less varied group and 0.98 in the more varied one.
The gap in the answers is far too large for chance. Yet the average tiredness
underneath is the same. Treating ordered answers as numbers
can show differences that are not there, hide real ones, and even reverse
them.[^5]

Proportional odds is fooled too: it gives both groups the same spread, and
reports a push that is not there. The three cuts give a warning, with odds
ratios from 1.2 to 3.5, far apart.

Our real cuts climb too, though much less. Are people with a heart condition
simply more varied? We let the second group's hill have a width of its own.

For the US adults that hill comes out 1.07 times as wide,
hardly wider, and still sits higher, by 0.40 of the other
group's spread (95% CI 0.34 to
0.47). If tiredness is roughly bell-shaped underneath,
the higher answers are not a trick of the spread.

{{% lectures/deeper %}}
Giving each group its own spread
<!--slot-->

The model is an **ordered probit with unequal spreads**: normal hills, the same
fences for both groups, and for the second group its own mean and spread. Base R
can fit it. We ask `optim()` for the fences, the second mean and the second
spread that make the observed counts most probable. The first group's mean is set
to 0 and its spread to 1, so the other numbers are measured in its units. For the simulated people, whom we built ourselves, it finds a mean of about 0 and twice the spread, as we
made them, where proportional odds reports a push of
0.43 that does not exist. Their t-test had a t
value of 12. Liddell and Kruschke also report that
averaging several questions does not cure this.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(2020) # SIMULATED people
hidden <- c(rnorm(2500, sd = 1), rnorm(2500, sd = 2))
group <- rep(c("narrow", "wide"), each = 2500)
answer <- findInterval(hidden, c(0.2, 1.1, 1.4)) # fences
round(tapply(hidden, group, mean), 2) # hidden means
```

    narrow   wide 
     -0.03  -0.03 

``` r
fooled <- t.test(answer ~ group)
fooled
```

        Welch Two Sample t-test

    data:  answer by group
    t = -11.885, df = 4565.1, p-value < 2.2e-16
    alternative hypothesis: true difference in means between group narrow and group wide is not equal to 0
    95 percent confidence interval:
     -0.4282397 -0.3069603
    sample estimates:
    mean in group narrow   mean in group wide 
                  0.6108               0.9784 

``` r
z <- seq(-5, 5, 0.01)
kinds <- c("SIMULATED: less varied", "SIMULATED: more varied")
drawn <- data.frame(z, y = c(dnorm(z), dnorm(z, sd = 2)),
  group = factor(rep(kinds, each = length(z)), kinds))
drawn$answer <- factor(
  answers[findInterval(drawn$z, c(0.2, 1.1, 1.4)) + 1], answers)
ggplot(drawn, aes(z, y)) +
  geom_area(aes(fill = answer), position = "identity") +
  geom_line() +
  geom_vline(xintercept = c(0.2, 1.1, 1.4), linetype = "dashed") +
  facet_wrap(~group, ncol = 1) +
  scale_fill_manual(values = greys) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = "Hidden tiredness, less to more", y = NULL,
       fill = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
sim <- MASS::polr(ordered(answer) ~ group, Hess = TRUE)
round(coef(summary(sim))["groupwide", ], 2)
```

         Value Std. Error    t value 
          0.43       0.06       7.83 

``` r
sim_cuts <- sapply(1:3, function(k)
  exp(coef(glm(answer >= k ~ group, binomial))[[2]]))
round(sim_cuts, 2)
```

    [1] 1.22 2.76 3.51

``` r
hidden_fit <- function(tab) {
  minus_log_lik <- function(q) { # 3 fences, mean, log spread
    cuts_at <- c(-Inf, q[1:3], Inf)
    if (is.unsorted(cuts_at)) return(1e10)
    p <- rbind(diff(pnorm(cuts_at)),
               diff(pnorm(cuts_at, q[4], exp(q[5]))))
    -sum(tab * log(p))
  }
  best <- optim(c(0, 0.5, 1, 0, 0), minus_log_lik,
                method = "BFGS", hessian = TRUE)
  se <- sqrt(diag(solve(best$hessian)))
  c(mean = best$par[4], low = best$par[4] - 1.96 * se[4],
    high = best$par[4] + 1.96 * se[4], spread = exp(best$par[5]))
}
found <- rbind(simulated = hidden_fit(table(group, answer)),
               "US adults" = hidden_fit(counts))
round(found, 2)
```

              mean   low high spread
    simulated  0.0 -0.12 0.12   1.99
    US adults  0.4  0.34 0.47   1.07

{{% /lectures/code %}}

## Nine questions are not one

"And my sum of nine?" asks the doctor. We give simulated people of the same two
kinds nine questions each, every answer with its own bit of chance, and add them
up. Both kinds still have the same average tiredness.

{{% lectures/table %}}
<div class="table-scroll">

| The fences stand  | Less varied | More varied |
|:------------------|------------:|------------:|
| To one side       |         7.6 |         9.4 |
| Around the centre |        13.7 |        13.6 |

</div>
<!--slot-->
SIMULATED people: average sum of nine answers, 0 to 27.
{{% /lectures/table %}}

With the fences to one side, the sums still differ, because nine questions add
the same tilt nine times, with less noise. Fences evenly around the
centre give sums that agree, because the two sides balance out.

So a sum is a reasonable tool for comparing groups that differ mainly in level
and have about the same spread. The group higher underneath then has the higher
average sum. The gap in points is still squeezed near the floor, and that
floor is crowded: 33% of the people in this file score 0 on the
whole PHQ-9. Be careful with a single question, a crowded
floor, or unequal spreads.

{{% lectures/code %}}

``` r
set.seed(2021) # SIMULATED: same hidden means, spreads 1 and 2
person <- c(rnorm(2500, sd = 1), rnorm(2500, sd = 2))
sum_of_nine <- function(at)
  rowSums(replicate(9, findInterval(person + rnorm(5000), at)))
low <- sum_of_nine(c(0.2, 1.1, 1.4))  # fences on one side
middle <- sum_of_nine(c(-1, 0, 1))    # fences around the middle
sums <- rbind("one side" = tapply(low, group, mean),
              middle = tapply(middle, group, mean))
round(sums, 1)
```

             narrow wide
    one side    7.6  9.4
    middle     13.7 13.6

{{% /lectures/code %}}

## What we tell the doctor

In this survey, people told of a heart condition report tiredness more often than
others of their sex and about their age. One question does not measure
depression, and a survey that asks once cannot say what made anybody
tired. We also ignored how the survey drew and weighted its people, so read this as
a description of these people, not of the nation, with somewhat more uncertainty
than shown.
Tiredness is also what a sick heart does, and that worry returns in
[Is a Tired Heart a Sad Heart?](/lectures/psychological-statistics/irt/)

{{% lectures/takeaway %}}

Adding up words is not forbidden. It is an assumption, and now we know how to
look at it.

{{% /lectures/takeaway %}}

The psychologist has the next doubt already. "Ask the
same person next week. Would you get the same answer?" That is
[Ask Again Tomorrow](/lectures/psychological-statistics/reliability/).

[^1]: National Center for Health Statistics. *National Health and
    Nutrition Examination Survey*, 2005 to 2018 and 2021 to 2023.
    <https://wwwn.cdc.gov/nchs/nhanes/>. US government public use files, without
    a DOI, to be used for statistics only. We use
    [an extract of 5,054 adults](/lectures/data/nhanes.csv).

[^2]: Gambarota, F., & Altoè, G. (2024). Ordinal regression models made
    easy: a tutorial on parameter interpretation, data simulation and power
    analysis. *International Journal of Psychology*, 59(6), 1263-1292.
    <https://doi.org/10.1002/ijop.13243>

[^3]: Bürkner, P.-C., & Vuorre, M. (2019). Ordinal regression models in
    psychology: a tutorial. *Advances in Methods and Practices in Psychological
    Science*, 2(1), 77-101. <https://doi.org/10.1177/2515245918823199>

[^4]: Rhemtulla, M., Brosseau-Liard, P. É., & Savalei, V. (2012). When
    can categorical variables be treated as continuous? A comparison of robust
    continuous and categorical SEM estimation methods under suboptimal
    conditions. *Psychological Methods*, 17(3), 354-373.
    <https://doi.org/10.1037/a0029315>

[^5]: Liddell, T. M., & Kruschke, J. K. (2018). Analyzing ordinal data
    with metric models: what could possibly go wrong? *Journal of Experimental
    Social Psychology*, 79, 328-348. <https://doi.org/10.1016/j.jesp.2018.08.009>
