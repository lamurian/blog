---
title: How Far Is "Often" from "Always"?
description: >-
  Answers such as "several days" come in an order, but nobody has measured the
  steps between them. A proportional odds model uses the order alone, and shows
  when an ordinary mean of the answers can be trusted and when it cannot.
date: 2026-12-26T00:00:00.000Z
weight: 50
tags:
  - psychology
  - regression
  - r
math: true
params:
  kind: lecture
---


The doctor has a form and a pencil. "'Several days' is 1. 'More than half the
days' is 2. 'Nearly every day' is 3. Add them up. It is arithmetic."

"Is it?" says the psychologist. "Is the step from 0 to 1 as long as the step
from 2 to 3?"

Think of a race. First, second and third place tell you the order of the
runners. They do not tell you the seconds between them. The winner may be a
hair ahead of the second runner, and the third may still be on the far bend.
The average place of a running club is something you can compute. It is harder
to say what it measures.

Answers on a questionnaire are such places. They are **ordinal**: in order,
with steps of unknown length. A new reader needs one more thing. The
**PHQ-9** is a questionnaire of nine questions about symptoms of depression in
the last two weeks. Each question has the four answers above, with "not at all"
as 0, and the sum runs from 0 to 27. In
[the last chapter](/lectures/stats-in-psych/regression/) we treated such sums
as ordinary numbers. Today we take one question and ask what we were allowed to
do.

## One question about being tired

Our clinic did not ask its patients, so we borrow answers from adults in the
United States, who took part in a national health survey between 2005 and 2023.
An interviewer read them the questions.[^1] The file holds every adult of
20 or older who had ever been told of coronary heart disease or a heart attack,
and answered all nine questions, and as many others of the same sex and about
the same age. This is called **matching**. It
makes the two groups alike in sex and age, and it means that no share in this
chapter is the share in any population. None of these people is our patient.

We take question 4, "feeling tired or having little energy". (The ninth
question of the PHQ-9 asks about thoughts of being better off dead or of
self-harm. We do not use it here. In a real clinic, a person follows up any
answer to it above "not at all" the same day.)

We have 5,054 people, half in each group.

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

{{% /lectures/code %}}

## Look before you compute

<figure id="fig-bars">
<img src="figures/fig-bars-1.svg" alt="Two horizontal stacked bars of four answers each. In the group without a heart condition, not at all fills well over half of the bar. In the heart condition group it fills less than half, and nearly every day takes a share more than twice as large." loading="lazy">
<figcaption>Figure 1: Answers of US adults to “feeling tired or having little energy”, with and without a heart condition, matched on sex and age.</figcaption>
</figure>

<a href="#fig-bars" class="quarto-xref">Figure 1</a> says most of it. People with a heart condition answer "not at all"
less often and every other answer more often. "Nearly every day" goes from
8% to 17%. But how big
is that, and how sure are we?

{{% lectures/code %}}

``` r
library(ggplot2)
long <- as.data.frame(shares)
names(long) <- c("group", "answer", "share")
long$answer <- factor(long$answer, 0:3, answers)
greys <- c("#d5dada", "#9fcbce", "#2b7f86", "#0b474d")
ggplot(long, aes(share, group, fill = answer)) +
  geom_col(position = position_stack(reverse = TRUE),
           width = 0.65) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * share),
                group = answer,
                colour = answer %in% answers[3:4]),
            position = position_stack(0.5, reverse = TRUE),
            show.legend = FALSE) +
  scale_fill_manual(values = greys) +
  scale_colour_manual(values = c("#161c26", "white")) +
  scale_y_discrete(limits = rev) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = "Share of the group", y = NULL, fill = NULL)
```

{{% /lectures/code %}}

## The doctor takes an average

The doctor codes the answers 0 to 3 and compares the means with a
[t-test](/lectures/biostatistics/par-meandiff/).

The means are 0.63 and
1.00, a difference of
0.37 (95% CI 0.32 to
0.43). The p-value is tiny: if the two true means were
equal, a difference this large would almost never turn up.

The test assumes independent people. It does not need bell-shaped answers,
because with thousands of people the *means* behave well. But it needs the codes
to be numbers. A mean of 0.63 is somewhere
between "not at all" and "several days", and
0.37 of a step is a length only if the steps have lengths.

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

"Fine. Tired or not tired." A yes or no needs no steps, and
[logistic regression](/lectures/biostatistics/glm/) gives an odds ratio. But
where is the line between yes and no? Four ordered answers can be cut in three
places. We try all three, adjusting for age and sex.

Count any tiredness as yes (cut 1), and people with a heart condition have
1.89 times the odds. Count only "nearly every
day" (cut 3), and it is 2.49 times. The three are
on the same side of 1, but they are not the same: they climb. Each cut also
throws away information. It treats "several days" and "nearly every day" as
equal, or "not at all" and "several days". And whoever chooses the cut chooses
the headline.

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

Imagine that each person carries an amount of tiredness, a smooth quantity with
no gaps. The form cannot take it. So the person compares it with three fences in
their head. Below the first fence the answer is "not at all", between the first
and second "several days", and so on. The fences may stand at any distance from
each other. That is the point: we no longer claim that the steps are equal.

Now suppose that people with a heart condition carry more tiredness, all by the
same amount, while the fences stay where they are. We can try this with a bell-shaped
curve called the logistic. We place the fences so that the group without a heart
condition gets exactly its own shares. Then we push the curve to the right by
0.7, a trial value.

One push changes all four shares at once, and they land near what the heart
group answered. <a href="#fig-fences" class="quarto-xref">Figure 2</a> shows the idea.

<figure id="fig-fences">
<img src="figures/fig-fences-1.svg" alt="Two bell curves, one above the other, crossed by the same three dashed vertical lines. The lower curve sits to the right of the upper one, so less of it lies left of the first line and more of it right of the last line." loading="lazy">
<figcaption>Figure 2: A hidden tiredness cut into four answers by three fences. The fences come from US adults without a heart condition; the lower curve is the same curve pushed 0.7 to the right.</figcaption>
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
  labs(x = "Hidden tiredness (no unit of its own)",
       y = "Density of people", fill = NULL)
```

{{% /lectures/code %}}

## Let the model place the fences

The model that finds the push and the fences is **proportional odds
regression**, also called the **cumulative logit** model. In `R` it is `polr()`
from the `MASS` package. `ordered()` tells it that the answers have an order, and
`Hess = TRUE` keeps what is needed for standard errors.

The model assumes that people answer independently, and that age acts in a
straight line on the log-odds scale. The survey sampled people in clusters and
with unequal chances, which we ignore, so the true uncertainty is probably
somewhat larger than shown.

**Coefficients** are pushes of the hidden tiredness, in log-odds.
`heart` is 0.70, near our trial value.
Positive means towards higher answers. `decades` is
-0.09: each ten years older goes with
slightly less tiredness at the same sex and heart status. `sexmale` is
-0.58: men report less than women.

**Intercepts** are the three fences. `0|1` is the fence between answers 0 and 1.
They belong to the reference person, a woman of 65 without a heart condition.
The formula behind them is

$$\log \frac{P(Y \le k)}{P(Y > k)} = \zeta_k - (b_1\,\text{heart} +
b_2\,\text{decades} + b_3\,\text{male})$$

where \(Y\) is the answer and \(\zeta_k\) is the fence above answer <span class="lc-nowrap">\(k\).</span> Note
the **minus**. `polr` puts it there so that a positive coefficient means higher
answers. Software that writes a plus gives the opposite sign, so check before
you copy a number.

**Std. Error** and **t value** are as usual, but no p-value is printed. A t
value beyond about 2 either way means that the data fit badly with "no push".
For the fences it asks whether a fence stands at zero, which nobody wants to
know. The **deviance** and **AIC** at the bottom only
serve to compare models fitted to
[the same people](/lectures/biostatistics/glm/).

Better than a p-value is an interval. `confint()` gives one for each
coefficient, and `exp()` turns both into odds ratios.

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

{{% /lectures/code %}}

## From odds to something a doctor can say

The odds ratio for `heart` is 2.01 (95% CI
1.81 to
2.24). In plain words: take any of the three
fences. Among people of the same age and sex, the odds of answering above it are
about 2 times as high with a heart condition. One
number serves all three fences, and that is what "proportional odds"
means.[^2]

Odds are still [not risk](/lectures/biostatistics/glm/). A doctor can use the
chance of each answer, which the model gives for any person.

Of 100 women of 65 without a heart condition, the model expects about
12 to feel tired nearly every day. Of 100 with one, it
expects about 21. The model saw the survey's answers
without its weights, so take these as a description of these people, and not of
the nation.

Do the model's chances match what people said? We average its predicted chances
over the people of each group and lay them beside the observed shares.

<figure id="fig-check">
<img src="figures/fig-check-1.svg" alt="Two panels, one per group, with four answers in each. Filled circles for observed shares and crosses for predicted chances lie close together for every answer." loading="lazy">
<figcaption>Figure 3: Observed shares of each answer and the average chances predicted by the proportional odds model, US adults.</figcaption>
</figure>

<a href="#fig-check" class="quarto-xref">Figure 3</a> looks good. A good picture is not yet a check of the main assumption.

{{% lectures/code %}}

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
average <- rowsum(fitted(fit), nhanes$group) /
  as.vector(table(nhanes$group))
round(average, 3)
```

                           0     1     2     3
    no heart condition 0.594 0.255 0.065 0.086
    heart condition    0.425 0.314 0.104 0.158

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
  scale_y_discrete(limits = rev) +
  labs(x = "Share of the group", y = NULL,
       shape = NULL, colour = NULL)
```

{{% /lectures/code %}}

## Does one number serve all three fences?

The model claims one odds ratio for every fence. We have already estimated the
three separately, so we can lay them beside the single one.

<figure id="fig-cuts">
<img src="figures/fig-cuts-1.svg" alt="Three points with intervals that rise from left to right, from about 1.9 to about 2.5. A dashed line in a shaded band near 2.0 runs across. The first point lies just below it and the third well above it." loading="lazy">
<figcaption>Figure 4: Odds ratios for a heart condition at each of the three cuts (points, 95% CI), and the single proportional odds ratio (dashed line, band). US adults.</figcaption>
</figure>

They do climb, and the last one sits above the band. A simple formal test, for
`heart` alone, asks how much worse the model does than the eight observed shares
themselves.

The test rejects (\(p\) = 0.006). With
5,054 people it can see small departures, so
look at their size: that model misses no share by more than
1.6 percentage points. Part of the trouble
is the shape of the curve. With a normal curve in place of the logistic (a
**probit** model) the same test gives
\(p\) = 0.19.

One number also assumes the same push at every age. Look.

This departure is larger. The odds ratio is 3.0 under
55 and 1.7 from 75, and letting it change with age
improves the model (\(p\) = 0.008). (The file records every
age of 80 or more as 80.)

Our verdict: the direction is clear at every fence. As one summary,
2.0 is fair. It understates the difference
at the top answer and among younger people, and a report should say both. Had
the cuts differed widely, or pointed in opposite directions, we would report
them one by one, or use a model that lets the odds ratio differ between fences
(**partial** proportional odds). Other families of ordinal models exist
too.[^3]

{{% lectures/code %}}

``` r
ggplot(as.data.frame(cuts), aes(cut, or)) +
  annotate("rect", xmin = 0.6, xmax = 3.4, fill = "#0f7981",
           ymin = ratios["heart", 2], ymax = ratios["heart", 3],
           alpha = 0.2) +
  geom_hline(yintercept = ratios["heart", 1],
             linetype = "dashed") +
  geom_pointrange(aes(ymin = `2.5 %`, ymax = `97.5 %`)) +
  scale_x_continuous(breaks = 1:3, labels = c(
    "several days\nor more", "more than half\nor more",
    "nearly every\nday")) +
  labs(x = "Answer counted as yes", y = "Odds ratio")
```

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

{{% /lectures/code %}}

## When does the average mislead?

On this question the t-test and the model agree: heart condition, higher
answers, a ratio of estimate to standard error near
13. So why bother? Two different things can go
wrong with a mean.

**The step lengths.** With any scores <span class="lc-nowrap">\(s_0 < s_1 < s_2 < s_3\),</span> the difference
between two means can be built from the three cuts:

$$\text{difference} = (s_1 - s_0)\,d_1 + (s_2 - s_1)\,d_2 + (s_3 - s_2)\,d_3$$

Here \(d_k\) is the difference between the groups in the share at answer \(k\)
or above.

All three are positive. So *no* choice of increasing scores can turn the result
round. We can try some. The last row guesses how many of 14 days each answer
means.

The [gap in standard deviations](/lectures/stats-in-psych/effect/) stays near
0.37. When the cuts point in different directions,
some negative and some positive, the choice of scores *can* decide the sign.

**The spread.** The second problem is nastier. Suppose two groups have the
*same* average hidden tiredness, but one is more varied: more people very fresh,
and more people exhausted. Most answers pile up at "not at all", the floor. Here
we invent such people. They are simulated: not our patients, and not from the
survey.

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="A tall narrow bell curve, solid, and a low wide one, dashed, share the same centre at zero. Three dotted vertical lines stand to the right of the centre. Much more of the wide curve lies beyond the last line." loading="lazy">
<figcaption>Figure 5: SIMULATED people. Two hidden curves with the same centre and different spreads, and the fences that turn them into answers 0 to 3.</figcaption>
</figure>

The hidden means are equal, yet the mean answers are
0.61 and
0.98, with a t value of
12. The fences stand to the right of the centre,
so the wide group's exhausted people are counted higher, while its very fresh
people can only say "not at all". Treating ordered answers as numbers can
produce differences that are not there, hide ones that are, and even reverse
them.[^4]

Proportional odds does not save us, because it gives both groups the same
spread. But the three cuts give a warning.

The model reports a push of
0.43 that does not exist. The cuts run
from 1.2 to 3.5, far
apart.

Our real cuts climb too, though much less. Could heart patients simply be more
varied? A normal curve with its own spread for the second group can tell. This
is an **ordered probit with unequal spreads**, and base `R` can fit it: we ask
`optim()` for the fences, the second mean and the second spread that make the
counts most probable.

The mean and spread are those of the second group, in units of the first group's
spread. For the simulated people it finds a mean of about 0 and twice the
spread, which is how we made them. For the US adults it finds a spread of
1.07, hardly wider, and a mean
0.40 higher (95% CI
0.34 to
0.47). If tiredness is roughly bell-shaped
underneath, the higher answers are not a trick of the spread.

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
z <- seq(-6, 6, 0.02)
drawn <- data.frame(z, y = c(dnorm(z), dnorm(z, sd = 2)),
  group = rep(c("narrow", "wide"), each = length(z)))
ggplot(drawn, aes(z, y, colour = group, linetype = group)) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = c(0.2, 1.1, 1.4), linetype = "dotted") +
  annotate("text", x = c(-1.2, 0.65, 1.25, 2.4), y = 0.43,
           label = 0:3, size = 3.5) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Hidden tiredness", y = "Density",
       colour = NULL, linetype = NULL)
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

"And my sum of nine?" asks the doctor. Surely nine answers make a smooth number.
We give each simulated person nine items, each with its own noise, and add them.
The hidden means are still equal.

With all fences on one side of the centre, which crowds people at the floor,
the means of the sums are 7.6 and
9.4. Nine items did not cure it: adding them adds
the same tilt nine times, with less noise. Liddell and Kruschke report the same,
that averaging several items does not solve the problem. When the
fences sit evenly around the middle, the sums agree, here by symmetry.

So when is a sum fine? When the groups differ mainly in level and have about the
same spread, the group that is higher underneath also has the higher mean sum.
The *size* in points is still squeezed near the floor, where a sum cannot go
below 0. That floor is crowded: 33%
of the people in this file score 0 on the whole PHQ-9. For comparing groups
like these, a total score is a reasonable tool. Be more careful with a single
item, a crowded floor, or groups with unequal spreads. For factor models, a
simulation study advised methods made for ordered answers when items have fewer
than five answer options.[^5] Ours have four. We meet those methods in
[Now Commit to It](/lectures/stats-in-psych/cfa/).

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

## The sentence for a paper

> Among 5,054 US adults, matched on sex and
> age, those ever told of coronary heart disease or a heart attack reported
> feeling tired or having little energy more often (proportional odds ratio
> 2.01, 95% CI
> 1.81 to
> 2.24, adjusted for age and sex). The odds
> ratio rose from 1.89 at the lowest cut to
> 2.49 at the highest, and was larger in younger
> people.

The **common misreading** is "heart patients are twice as likely to be tired".
An odds ratio is not a ratio of chances. For our woman of 65:

The chance of being tired on at least several days is
1.3 times as high, and of being tired nearly every day
1.8 times. The odds ratio also belongs to the *fences*,
not to single answers: the chance of answering exactly "several days" is only
1.1 times as high, because tiredness
moves people into that answer and out of it at the same time. Nor is it a fact
about "nearly every day" alone, since the model claims it for every fence.

{{% lectures/code %}}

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

## What we tell the doctor

In this survey, people who have been told of a heart condition report tiredness
more often than others of their age and sex. One question is not a measure of depression, and a
survey taken once cannot say what made anybody tired. Tiredness is also what a
sick heart does, and that worry returns in
[Is a Tired Heart a Sad Heart?](/lectures/stats-in-psych/irt/)

The arithmetic on words is not forbidden. It is an assumption, and now we know
how to look at it.

The answers are in order. The psychologist has the next doubt already. "Ask the
same person next week. Would you get the same answer?" That is
[Ask Again Tomorrow](/lectures/stats-in-psych/reliability/).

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

[^4]: Liddell, T. M., & Kruschke, J. K. (2018). Analyzing ordinal data
    with metric models: what could possibly go wrong? *Journal of Experimental
    Social Psychology*, 79, 328-348. <https://doi.org/10.1016/j.jesp.2018.08.009>

[^5]: Rhemtulla, M., Brosseau-Liard, P. É., & Savalei, V. (2012). When
    can categorical variables be treated as continuous? A comparison of robust
    continuous and categorical SEM estimation methods under suboptimal
    conditions. *Psychological Methods*, 17(3), 354-373.
    <https://doi.org/10.1037/a0029315>
