---
title: Is a Tired Heart a Sad Heart?
description: >-
  Adults with a heart condition report more tiredness. Item response theory puts
  people and questions on one line, shows where the PHQ-9 measures well, and
  finds how much of that tiredness the other symptoms do not explain.
date: 2026-12-26T00:00:00.000Z
weight: 100
tags:
  - psychology
  - irt
  - r
math: true
params:
  kind: lecture
---


"Of course they are tired," says the doctor. "Their heart is weak. You cannot
count that as low mood."

"Some of it may be low mood," says the psychologist. "Some may be the heart.
The form has one box for both."

The **PHQ-9** is a questionnaire of nine questions
about symptoms of depression in the last two weeks. Each is answered from 0,
"not at all", to 3, "nearly every day", and the sum runs from 0 to 27. Our
clinic's folder has no such answers, so we borrow them from adults in the
United States, interviewed in a national health survey.[^1] Half had been
told that they have coronary heart disease or had a heart attack. The others
were **matched** to them on sex and age. None of them is our patient.

The last chapter,
[The Same Question, Another Person](/lectures/stats-in-psych/invariance/),
found nearly the same ruler in both groups, with one question that looked odd:
number 4, "feeling tired or having little energy". How odd it looked depended
on the model. The chapter ended by asking how much that question tells us about
mood in a person with a sick heart. Now we take it apart, answer by answer.

## Count who is tired

The first idea is to compare the shares. We count an answer above "not at all"
as yes, for all nine questions.

People with a heart condition are more often tired:
57% against 41%, as
[an earlier chapter](/lectures/stats-in-psych/ordinal/) saw. But they also say
yes more often to every other question, from little interest (`phq1`) to the
last one. (Question 9, `phq9`, asks about thoughts of being better off dead or
of self-harm. In a real clinic, a person follows up any answer to it above "not
at all" the same day.)

So the comparison says little. Perhaps these people are tired because they are
lower in mood all round. The useful question is narrower: **among people with
the same level of depression, do those with a heart condition say "tired" more
often?** For that we need a level that is not just a count of boxes.

{{% lectures/code %}}

``` r
library(mirt)
nhanes <- read.csv("../../data/nhanes.csv")
nhanes$group <- factor(nhanes$heart,
  labels = c("no heart condition", "heart condition"))
items <- nhanes[paste0("phq", 1:9)]
yes <- as.data.frame(1 * (items > 0)) # 0 against 1, 2 or 3
share <- rowsum(yes, nhanes$group) /
  as.vector(table(nhanes$group))
round(t(share), 3)
```

         no heart condition heart condition
    phq1              0.209           0.303
    phq2              0.198           0.306
    phq3              0.327           0.448
    phq4              0.412           0.567
    phq5              0.182           0.281
    phq6              0.130           0.201
    phq7              0.139           0.212
    phq8              0.094           0.165
    phq9              0.038           0.066

{{% /lectures/code %}}

## A jumper and a bar

Picture a high jumper and a bar. Whether the bar is cleared depends on how high
the jumper can go and on how high the bar is. In **item response theory**
(IRT), a person and a question stand on one line. The person's place is their
level of depression, called \(\theta\) (theta). The question's place is its
**difficulty**: the level at which a person says yes with a chance of one half. A difficult
question, like a high bar, is cleared only by people far up the line.

Questions can also differ in how **sharp** they are. With a sharp one, people a
little below the bar almost all say no, and people a little above almost all
say yes. With a blunt one, the chance creeps up slowly, and one answer tells us
less about where a person stands.

$$\text{log-odds of yes} = a\,(\theta - b)$$

Here \(b\) is the difficulty and \(a\) is the sharpness, called
**discrimination**. It is [logistic regression](/lectures/biostatistics/glm/)
with a predictor that nobody has seen. The model estimates it from all nine
answers together.

We start with yes or no, although this throws something away. Of those who
reported any tiredness, 25%
said "nearly every day", and they now count the same as "several days". The
**Rasch model** makes all questions equally sharp. The **two-parameter logistic
model** (2PL) gives each its own sharpness. Both are one line with the `mirt`
package.[^2]

{{% lectures/code %}}

``` r
rasch <- mirt(yes, 1, itemtype = "Rasch", verbose = FALSE)
two <- mirt(yes, 1, itemtype = "2PL", verbose = FALSE)
pars <- function(m)
  coef(m, IRTpars = TRUE, simplify = TRUE)$items
table2 <- cbind(rasch_b = pars(rasch)[, "b"],
                a = pars(two)[, "a"], b = pars(two)[, "b"])
round(table2, 2)
```

         rasch_b    a    b
    phq1    1.79 2.61 0.79
    phq2    1.82 3.18 0.77
    phq3    0.77 1.57 0.42
    phq4    0.06 2.20 0.04
    phq5    2.00 1.77 1.02
    phq6    2.67 2.57 1.18
    phq7    2.56 2.30 1.17
    phq8    3.11 2.18 1.45
    phq9    4.51 2.26 2.07

``` r
spread <- coef(rasch, simplify = TRUE)$cov[1] # variance of people
spread
```

    [1] 4.388294

{{% /lectures/code %}}

## Read the curves

Each question now has a curve: the chance of yes along the line. In the 2PL,
0 is the average person in these data and 1 is one standard deviation above.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Nine small panels, each with an S-shaped curve rising from 0 to 1. The curve for tired rises earliest, at the average level. The curve for thoughts of death or self-harm rises last, two standard deviations above. The curves for feeling down and little interest are steepest, the one for sleep the flattest." loading="lazy">
<figcaption>Figure 1: Item characteristic curves from the 2PL model: the chance of answering above “not at all” to each question of the PHQ-9, US adults. The dotted line marks each question’s difficulty.</figcaption>
</figure>

**Difficulty.** Tiredness is the lowest bar, at
\(b\) = 0.04: a person of average level says
yes about half of the time. Thoughts of death or self-harm stand at
2.1, far up the line.

**Discrimination.** Feeling down (\(a\) =
3.2) separates people far more sharply than
sleep (1.6). Poor sleep has many causes.
Tiredness, at 2.2, is in the middle.

The Rasch column uses a longer line, on which people have a variance of
4.4 and not 1. In the units of the 2PL, that is one
sharpness of \(\sqrt{4.4}\) =
2.1 for every question. So do not compare the two
columns of difficulty number by number. Is the extra freedom of the 2PL worth
it?

The test asks whether all nine could be equally sharp. It rejects that
(\(\chi^2\) = 201 on 8 df,
\(p\) \< 0.001), and the AIC is lower for the 2PL. We let each question have its
own sharpness.

{{% lectures/code %}}

``` r
library(ggplot2)
questions <- c("1 little interest", "2 feeling down", "3 sleep",
  "4 tired", "5 appetite", "6 feeling a failure",
  "7 concentration", "8 slow or restless",
  "9 death or self-harm")
line <- matrix(seq(-3, 4, 0.05))
curves <- do.call(rbind, lapply(1:9, function(i)
  data.frame(question = questions[i], theta = line[, 1],
    p = probtrace(extract.item(two, i), line)[, 2])))
half <- data.frame(question = questions, b = pars(two)[, "b"])
ggplot(curves, aes(theta, p)) +
  geom_vline(data = half, aes(xintercept = b),
             linetype = "dotted") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  facet_wrap(~question) +
  scale_y_continuous(breaks = c(0, 0.5, 1)) +
  labs(x = expression("Level of depression " * theta),
       y = "Chance of yes")
```

``` r
compared <- anova(rasch, two)
compared
```

               AIC    SABIC       HQ      BIC    logLik      X2 df p
    rasch 36837.15 36870.66 36860.02 36902.43 -18408.58             
    two   36651.92 36712.23 36693.08 36769.42 -18307.96 201.231  8 0

{{% /lectures/code %}}

## Now all four answers

The **graded response model** keeps every answer. It puts three fences on the
line for each question: one to pass from "not at all" to "several days", one
more to "more than half the days", and one to "nearly every day". These are the
fences of [the proportional odds model](/lectures/stats-in-psych/ordinal/),
now with the unseen level of depression as the predictor.

`b1` to `b3` are the fences: the level at which a person has an even chance of
giving that answer or a higher one. For tired they stand at
0.04, 1.08 and
1.53. The gaps are unequal, as we suspected of
ordered answers.

<figure id="fig-answers">
<img src="figures/fig-answers-1.svg" alt="Four curves. Not at all starts near 1 and falls. Several days and more than half the days are hills, the first peaking at about half a standard deviation above average. Nearly every day rises from near 0 to near 1." loading="lazy">
<figcaption>Figure 2: Chance of each of the four answers to “tired or little energy” along the line, graded response model, US adults. Dotted lines mark the three fences.</figcaption>
</figure>
{{% lectures/code %}}

``` r
graded <- mirt(items, 1, itemtype = "graded", verbose = FALSE)
g <- pars(graded)
round(g, 2)
```

            a   b1   b2   b3
    phq1 2.44 0.82 1.57 2.02
    phq2 3.05 0.78 1.50 1.91
    phq3 1.60 0.42 1.29 1.80
    phq4 2.09 0.04 1.08 1.53
    phq5 1.84 1.00 1.77 2.24
    phq6 2.66 1.16 1.80 2.17
    phq7 2.26 1.18 1.84 2.23
    phq8 2.15 1.46 2.07 2.48
    phq9 2.38 2.02 2.58 2.85

``` r
answers <- c("not at all", "several days",
             "more than half the days", "nearly every day")
prob <- probtrace(extract.item(graded, 4), line)
tired <- data.frame(theta = line[, 1], p = c(prob),
  answer = factor(rep(answers, each = nrow(line)), answers))
ggplot(tired, aes(theta, p, colour = answer,
                  linetype = answer)) +
  geom_vline(xintercept = g["phq4", 2:4], linetype = "dotted") +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00",
                                 "#161c26", "#6b7076")) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(x = expression("Level of depression " * theta),
       y = "Chance", colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## Where the questionnaire sees well

A sharp question tells us a lot about people near its fences and little about
people far from them. IRT calls this **information**. The information of the
nine questions adds up to that of the test, and the **standard error** of a
person's level is one divided by its square root.

`fscores()` estimates each person's place on the line.

<figure id="fig-info">
<img src="figures/fig-info-1.svg" alt="Three panels over the same line. Information is near zero one standard deviation below average and high from 1 to 2.5. The standard error falls from above 1.5 on the left to under 0.3 between 1 and 2. The histogram has a tall bar at the far left and most people at or below average." loading="lazy">
<figcaption>Figure 3: Test information and standard error of the PHQ-9 along the line, graded response model, and below them the estimated levels of the 5,054 US adults.</figcaption>
</figure>

Read the middle panel. At one standard deviation
**above** average the standard error is 0.29. At average
it is 0.48. At one below it is
1.1, wider than the spread of the people themselves.
The PHQ-9 sees well among people with many symptoms and hardly tells apart
those with few. That is no surprise: all its fences stand at average or above,
because it was built to find depression.[^3]

And most people are where it sees badly. The tall bar on the left holds the
1,678 people who answered "not at
all" to everything. [Ask Again Tomorrow](/lectures/stats-in-psych/reliability/)
gave one standard error of measurement for everybody and warned that this was a
simplification. The picture shows why. `mirt` can still average it into one
reliability, 0.72, which hides the shape.

{{% lectures/code %}}

``` r
score <- fscores(graded, full.scores = TRUE,
                 full.scores.SE = TRUE)
nhanes$theta <- score[, "F1"]
nhanes$se <- score[, "SE_F1"]
nhanes$total <- rowSums(items)
```

``` r
grid <- matrix(seq(-1.5, 3.5, 0.05))
info <- testinfo(graded, grid)
panels <- c("Information", "Standard error", "People")
seen <- data.frame(theta = grid[, 1], y = c(info, 1 / sqrt(info)),
  panel = factor(rep(panels[1:2], each = nrow(grid)), panels))
people <- data.frame(theta = nhanes$theta,
                     panel = factor("People", panels))
ggplot(seen, aes(theta)) +
  geom_line(aes(y = y), colour = "#0f7981", linewidth = 1) +
  geom_histogram(data = people, binwidth = 0.2,
                 fill = "#0f7981") +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  labs(x = expression("Level of depression " * theta), y = NULL)
```

{{% /lectures/code %}}

## A score with its error bar

Each person now has a level and a standard error. By default `fscores()` also
uses what it knows about people in general, so a person with little information
is drawn towards the middle. Everybody with a sum of 0 gets the same level,
-0.94, with a standard error of
0.7. How do these levels
compare with the plain sum?

The rank correlation is
0.98: the
two put people in nearly the same order. For many purposes the sum is enough.

Yet the same sum can hide different places. The
94 people with a total of 10 lie between
0.77 and 1.37. Our two
invented patients both score 10. One ticks sleep, tiredness and appetite, the
other interest, mood and failure. The second pattern comes from the sharper
questions, and the model places it higher:
1.34 against
0.90, each with a standard error of about
0.3. The model sees a difference,
and for one person it lies within the error.

{{% lectures/code %}}

``` r
cor(nhanes$theta, nhanes$total, method = "spearman")
```

    [1] 0.9837795

``` r
ten <- nhanes$theta[nhanes$total == 10]
range(ten)
```

    [1] 0.7740915 1.3735554

``` r
invented <- rbind(body = c(0, 0, 3, 3, 3, 0, 0, 1, 0),
                  mind = c(3, 3, 0, 0, 0, 3, 1, 0, 0))
patterns <- fscores(graded, response.pattern = invented)
cbind(total = rowSums(invented), patterns)
```

         total        F1     SE_F1
    body    10 0.9024772 0.3248625
    mind    10 1.3367308 0.3363693

{{% /lectures/code %}}

## Does the model fit?

`M2` compares what the model expects of single answers and pairs of answers
with what was seen. The exact test rejects, as is usual with thousands of
people. The size of the misfit is small by the
[usual indices](/lectures/stats-in-psych/cfa/): RMSEA
0.050, CFI 0.988, SRMSR
0.040. So one dimension serves well enough here. The
model also assumes that two answers have nothing in common beyond <span class="lc-nowrap">\(\theta\).</span>
`Q3` looks for pairs that still go together after the level is taken out. Its
largest value, 0.08, for concentration and
slowness, is small.

{{% lectures/code %}}

``` r
fit <- M2(graded, type = "C2")
round(fit[c("M2", "df", "p", "RMSEA", "CFI", "SRMSR")], 3)
```

               M2 df p RMSEA   CFI SRMSR
    stats 369.138 27 0  0.05 0.988  0.04

``` r
q3 <- residuals(graded, type = "Q3", verbose = FALSE)
diag(q3) <- NA
max(q3, na.rm = TRUE)
```

    [1] 0.07777257

{{% /lectures/code %}}

## The same question for both?

Back to tiredness. A question shows **differential item functioning** (DIF)
when two people at the same level, one from each group, have different chances
of its answers.

To test it we need a common line. The trick is **anchors**: questions that we
take to work alike in both groups. They tie the two groups to one ruler, and
the question under test is left free to differ. We first hold all nine equal,
while the mean and spread of the heart group may differ. Then we free one
question at a time, so that the other eight are its anchors.

Each row is a likelihood ratio test: does the model fit better when this
question has its own sharpness (`a1`) and fences (`d1` to `d3`, which `mirt`
keeps in another form than `b`) in each group? We ran nine tests, so chance had
[nine tries](/lectures/biostatistics/hypothesis/). `holm` corrects for that.

Tired stands out: \(\chi^2\) = 31 on 4 df, still
\(p\) \< 0.001 after correction. No other question comes near:
the smallest of their uncorrected p-values is
0.06. That does not prove that they are alike.
It says we did not see a difference. Sleep, which showed a slightly larger gap
than expected in the last chapter, does not stand out here
(\(p\) = 0.13).

One snag: while testing the others, tired was among their anchors. So we free
tired for good and test the other eight again.

Nothing new turns up, so we keep all eight as anchors.

What is different about tiredness? We look at its discrimination and fences in
each group. Here 0 is the average of those without a heart condition.

With a heart condition the fences stand a little lower, so each answer is
reached at a slightly lower level. The estimate of \(a\) is also smaller,
1.8 against 2.2: in a
heart patient, the tired question seems to say a bit less about the level. The test
was for all four numbers together, so we do not read much into any one.

{{% lectures/code %}}

``` r
same <- multipleGroup(items, 1, group = nhanes$group,
  itemtype = "graded", verbose = FALSE,
  invariance = c(names(items), "free_means", "free_var"))
dif <- DIF(same, c("a1", "d1", "d2", "d3"), scheme = "drop",
           verbose = FALSE)
tests <- data.frame(X2 = dif$X2, df = dif$df, p = dif$p,
  holm = p.adjust(dif$p, "holm"), row.names = rownames(dif))
round(tests, 3)
```

             X2 df     p  holm
    phq1  4.426  4 0.351 1.000
    phq2  5.062  4 0.281 1.000
    phq3  7.030  4 0.134 0.806
    phq4 31.098  4 0.000 0.000
    phq5  4.940  4 0.293 1.000
    phq6  8.807  4 0.066 0.491
    phq7  8.989  4 0.061 0.491
    phq8  3.266  4 0.514 1.000
    phq9  5.656  4 0.226 1.000

``` r
odd <- multipleGroup(items, 1, group = nhanes$group,
  itemtype = "graded", verbose = FALSE, SE = TRUE,
  invariance = c(names(items)[-4], "free_means", "free_var"))
again <- DIF(odd, c("a1", "d1", "d2", "d3"), scheme = "drop",
  items2test = names(items)[-4], verbose = FALSE)
round(setNames(p.adjust(again$p, "holm"), rownames(again)), 2)
```

    phq1 phq2 phq3 phq5 phq6 phq7 phq8 phq9 
    1.00 1.00 0.56 1.00 1.00 0.67 1.00 1.00 

``` r
by_group <- coef(odd, IRTpars = TRUE, simplify = TRUE)
own <- sapply(by_group[levels(nhanes$group)],
              function(m) m$items["phq4", ])
round(own, 2)
```

       no heart condition heart condition
    a                2.19            1.85
    b1               0.29            0.15
    b2               1.38            1.25
    b3               1.85            1.74

{{% /lectures/code %}}

## How much does it matter?

A small p-value does not say that a difference is large. So we ask the model: at the same level, what answer from 0
to 3 does it expect in each group?

<figure id="fig-dif">
<img src="figures/fig-dif-1.svg" alt="Upper panel: two rising curves from 0 to 3 that lie very close, the dashed one for a heart condition slightly higher between minus 1 and 2. Lower panel: their difference, a low hill that peaks at about 0.16 points and dips just below zero above 2." loading="lazy">
<figcaption>Figure 4: Expected answer to “tired or little energy” at each level of depression for US adults with and without a heart condition, and the difference between the two curves.</figcaption>
</figure>

At the same level, people with a heart condition lean a little more towards
"tired", most around the average, and not at all far up the line. At most the
gap is 0.16 points on a scale of 0 to 3.

Now the total. The other eight questions are held equal, so the whole effect
comes from this one. We average it
over the levels of the heart group, and split the gap between the totals.

The totals differ by 1.67 points. The model's own
version of that gap is 1.62, close and not equal,
because it takes the levels to follow a normal curve. Of this, the odd
behaviour of the tired question makes 0.11 points.
The rest, 1.51 points, comes from the
heart group standing higher on the line, by
0.38 standard deviations in this matched sample.

How sure is the small number? We draw the estimates many times from their
uncertainty and compute it each time.

The odd behaviour of the tired question adds 0.11
points (95% interval 0.06 to
0.16), about 7% of the
gap between the totals. It is far below the 2 to 5 points that
[How Big Is a Point?](/lectures/stats-in-psych/effect/) discussed as changes
that matter.

So here is the honest answer to the title. On the tired question itself, the
groups differ by 0.37 points. About
0.11 of that, roughly
31%, is not explained by the level
that the other symptoms show. The rest of the extra tiredness goes with that
level, and so does nearly all of the gap in the totals.

The size depends on the model. The last chapter, with a linear factor model,
put the extra of the tired question at 0.15 points. Ours is
0.11, and 0.15 lies inside our interval. With ordered
answers, a factor model there found only weak evidence for any difference. With
two factors, one of them bodily, the sign of trouble in tiredness grew much
weaker. Our figure assumes one dimension, so take it as an estimate under that
assumption and not as settled.

The data cannot say that the heart causes the unexplained part. Medicines such
as beta blockers, poor sleep, other illness or age could each do it. The method also leans on its anchors. If a
heart condition pushed all nine answers in step, it would look like a higher
level and no DIF at all.

{{% lectures/code %}}

``` r
expected <- function(group, theta) {
  item <- extract.item(extract.group(odd, group), 4)
  drop(probtrace(item, theta) %*% 0:3)
}
with_it <- expected("heart condition", line)
without <- expected("no heart condition", line)
parts <- c("Expected answer", "Heart minus no heart")
both <- data.frame(theta = line[, 1],
  y = c(with_it, without, with_it - without),
  panel = factor(rep(parts, c(2, 1) * nrow(line)), parts),
  group = rep(c("heart condition", "no heart condition",
                "difference"), each = nrow(line)))
ggplot(both, aes(theta, y, colour = group, linetype = group)) +
  geom_line(linewidth = 1) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(breaks = unique(both$group)[1:2],
    values = c("heart condition" = "#8a4b00",
      "no heart condition" = "#0f7981",
      "difference" = "#161c26")) +
  scale_linetype_manual(breaks = unique(both$group)[1:2],
    values = c("heart condition" = "dashed",
      "no heart condition" = "solid",
      "difference" = "solid")) +
  labs(x = expression("Level of depression " * theta),
       y = "Points", colour = NULL, linetype = NULL)
```

``` r
moments <- coef(odd, simplify = TRUE)
mu <- moments[["heart condition"]]$means[[1]]
s <- sqrt(moments[["heart condition"]]$cov[1])
z <- matrix(seq(-6, 6, 0.02))
w <- dnorm(z, mu, s) / sum(dnorm(z, mu, s)) # heart group
w0 <- dnorm(z) / sum(dnorm(z))             # the others
total <- function(group)
  expected.test(extract.group(odd, group), z)
tired_part <- sum(w * (expected("heart condition", z) -
                       expected("no heart condition", z)))
model_gap <- sum(w * total("heart condition")) -
  sum(w0 * total("no heart condition"))
gap <- function(x) unname(diff(tapply(x, nhanes$group, mean)))
seen_gap <- gap(nhanes$total)
round(c(observed = seen_gap, model = model_gap,
        tired_item = tired_part,
        higher_level = model_gap - tired_part), 2)
```

        observed        model   tired_item higher_level 
            1.67         1.62         0.11         1.51 

``` r
gap(nhanes$phq4) # the tired question alone
```

    [1] 0.3731698

``` r
v <- mod2values(odd)
v <- v[v$est, ]
use <- v$item == "phq4" |
  (v$item == "GROUP" & v$group == "heart condition")
key <- paste(v$name, v$parnum, sep = ".")[use]
set.seed(2020)
draws <- MASS::mvrnorm(2000, v$value[use], vcov(odd)[key, key])
points <- function(q) { # a, 3 fences, twice; mean, variance
  fences <- function(p) # expected answer: 3 chances added
    rowSums(sapply(p[2:4], function(d) plogis(p[1] * z + d)))
  weight <- dnorm(z, q[9], sqrt(q[10]))
  sum(weight * (fences(q[5:8]) - fences(q[1:4]))) / sum(weight)
}
ci <- quantile(apply(draws, 1, points), c(0.025, 0.975))
round(ci, 2)
```

     2.5% 97.5% 
     0.06  0.16 

{{% /lectures/code %}}

## What to do in a clinic

**Keep the question.** One standard deviation below average, it supplies
45%
of all the information the PHQ-9 has there, where it is already scarce.

**Do not read a total as mood alone.** A patient with a heart condition who
scores high on sleep, tiredness and appetite needs a conversation about both
mood and body. In 1,019 outpatients with stable coronary disease, bodily
symptoms such as fatigue predicted later heart attacks, strokes, heart failure
or death somewhat more strongly than mood and thinking symptoms did, though the
two intervals overlapped considerably.[^4] So tiredness is worth hearing
whatever causes it. In a study of 323 patients in hospital with coronary
disease, fatigue was the most common symptom. A cluster of loss of interest, low
mood, guilt, thoughts of suicide and irritability went with clinical
depression.[^5] Ask about those.

## Who uses this, and what to write

Large exams use IRT so that scores from different versions of a test can be
compared. Adaptive questionnaires use it to choose each next question from the
answers so far. Researchers use it to put different scales on one line, to look
for DIF and to build short forms.[^6]

> In 5,054 US adults matched on sex and age,
> a graded response model showed differential item functioning by heart
> condition for the PHQ-9 tiredness item only
> (\(\chi^2\)(4) = 31.1, \(p\) \< 0.001,
> Holm corrected; other items anchoring). At equal levels of depression it added
> 0.11 points to the total of those with a heart
> condition (95% interval 0.06 to
> 0.16), a small part of the observed difference of
> 1.67 points. The estimate assumes one dimension.

The **common misreading** is "it shows DIF, so the question is bad". DIF does not say
why a question behaves differently, or that it matters. Here it is small, and how clearly it
shows depends on the model. A second
misreading is to take \(\theta\) for the truth about a person. It is an estimate
from nine answers, under a model, with an error bar that is wide for most people
in these data. It is no diagnosis. We also ignored the survey's weights and clusters.

## Now, the trial

"So the ruler is nearly the same for my patients," says the doctor. Nearly, and
we have a fair idea by how much it differs.

We trust the ruler now. So the doctor goes back to our **simulated** trial of
counselling against phone calls, and the psychologist notices a column that we
have ignored. Each patient saw one of 16 therapists. Was it the therapy, or was
it the therapist? That is
[Patients Belong to Therapists](/lectures/stats-in-psych/mixed/).

[^1]: National Center for Health Statistics. *National Health and Nutrition
    Examination Survey*, 2005 to 2018 and 2021 to 2023.
    <https://wwwn.cdc.gov/nchs/nhanes/>. US government public use files, without
    a DOI, to be used for statistics only. We use
    [an extract of 5,054 adults](/lectures/data/nhanes.csv).

[^2]: Chalmers, R. P. (2012). mirt: a multidimensional item response theory
    package for the R environment. *Journal of Statistical Software*, 48(6).
    <https://doi.org/10.18637/jss.v048.i06>

[^3]: Another depression scale, of 19 questions and given to adolescents,
    was also most discriminating at higher levels: Edelen, M. O., & Reeve, B. B. (2007). Applying item response
    theory (IRT) modeling to questionnaire development, evaluation, and
    refinement. *Quality of Life Research*, 16(S1), 5-18.
    <https://doi.org/10.1007/s11136-007-9198-0>

[^4]: Hoen, P. W., Whooley, M. A., Martens, E. J., Na, B., van Melle, J. P.,
    & de Jonge, P. (2010). Differential associations between specific depressive
    symptoms and cardiovascular prognosis in patients with stable coronary heart
    disease. *Journal of the American College of Cardiology*, 56(11), 838-844.
    <https://doi.org/10.1016/j.jacc.2010.03.080>

[^5]: McGuire, A., Eastwood, J.-A., Hays, R. D., Macabasco-O'Connell, A.,
    & Doering, L. V. (2014). Depressed or not depressed: untangling symptoms of
    depression in patients hospitalized with coronary heart disease. *American
    Journal of Critical Care*, 23(2), 106-116.
    <https://doi.org/10.4037/ajcc2014146>

[^6]: Reise, S. P., & Waller, N. G. (2009). Item response theory and
    clinical measurement. *Annual Review of Clinical Psychology*, 5(1), 27-48.
    <https://doi.org/10.1146/annurev.clinpsy.032408.153553>
