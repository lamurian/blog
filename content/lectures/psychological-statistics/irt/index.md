---
title: Is a Tired Heart a Sad Heart?
description: >-
  Adults with a heart condition report more tiredness. We put people and
  questions on one line, see where the PHQ-9 measures well, and find how much of
  the extra tiredness the other symptoms do not explain.
date: 2023-09-02T00:00:00.000Z
weight: 100
tags:
  - psychology
  - irt
  - r
math: true
aliases:
  - /lectures/stats-in-psych/irt/
  - /lectures/stats-in-psych/irt/slide/
params:
  kind: lecture
---


"Of course they are tired," says the doctor. "Their heart is weak. You cannot
count that as low mood."

"Some of it may be low mood," says the psychologist. "Some may be the heart.
The form has one box for both."

The form is the **PHQ-9**, nine questions about symptoms of depression in the
last two weeks. Each is answered from 0, "not at all", to 3, "nearly every
day", and the total runs from 0 to 27. It screens: a score is not a diagnosis.
Our folder has no such answers, so we borrow them from adults in the United
States, interviewed in a national health survey.[^1] Half had been told of
coronary heart disease or a heart attack. The others were **matched** to them
on sex and age. None of them is our patient.

[The Same Question, Another Person](/lectures/psychological-statistics/invariance/)
found nearly the same ruler in both groups, with one question that looked odd:
number 4, "feeling tired or having little energy". Now we take that question
apart, answer by answer.

## Counting who is tired is not enough

The first idea is to compare shares. Call any answer above "not at all" a yes.

<figure id="fig-shares">
<img src="figures/fig-shares-1.svg" alt="Nine questions, each with two points for the share who answered above not at all. In every row the point for a heart condition lies to the right of the point for no heart condition. The row tired has the highest shares, about 57 against 41 per cent." loading="lazy">
<figcaption>Figure 1: US adults, matched on sex and age. Those with a heart condition say yes more often to all nine questions, not only to tiredness.</figcaption>
</figure>

People with a heart condition are more often tired,
57% against 41%, as
[an earlier chapter](/lectures/psychological-statistics/ordinal/) saw. But <a href="#fig-shares" class="quarto-xref">Figure 1</a>
shows that they also say yes more often to every other question. Question 9 asks about thoughts of being better off
dead or of self-harm. In a real clinic, a person follows up any answer to it
above "not at all" the same day. And because the groups were matched, none of
these shares describes any population.

So the comparison says little. Perhaps these people are tired because they are
lower in mood all round. The useful question is narrower.

{{% lectures/takeaway %}}

Among people at the same level of depression, do those with a heart condition
say "tired" more often?

{{% /lectures/takeaway %}}

For that we need a level that is more than a count of boxes.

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

``` r
library(ggplot2)
questions <- c("1 little interest", "2 feeling down", "3 sleep",
  "4 tired", "5 appetite", "6 feeling a failure",
  "7 concentration", "8 slow or restless",
  "9 death or self-harm")
yes_share <- data.frame(
  question = factor(rep(questions, 2), rev(questions)),
  group = rep(rownames(share), each = 9),
  percent = 100 * c(t(share)))
two_colours <- c("heart condition" = "#8a4b00",
                 "no heart condition" = "#0f7981")
ggplot(yes_share, aes(percent, question, colour = group,
                      shape = group)) +
  geom_point(size = 3) +
  scale_colour_manual(values = two_colours) +
  scale_shape_manual(values = c(17, 16)) +
  scale_x_continuous(limits = c(0, 60)) +
  labs(x = "Said yes (%)", y = NULL, colour = NULL,
       shape = NULL)
```

{{% /lectures/code %}}

## A jumper and a bar

Picture a high jumper and a bar. Whether the jump succeeds depends on the
jumper and on the bar, and near the jumper's limit it is a toss of a coin.

**Item response theory** (IRT) treats a questionnaire like this. People and
questions stand on one line. A person's place is their **level of depression**. A
question's place is its **difficulty**: the level at which a person says yes
with a chance of one half. A difficult question is a high bar, which only
people far up the line are likely to clear.

Questions also differ in how **sharp** they are. With a sharp question, people a
little below the bar mostly say no and people a little above mostly say yes.
With a blunt one, the chance creeps up slowly, and one answer tells us less
about where a person stands.

Nobody can see the level. A model, which is a simplified description fitted to
the data, estimates it from all nine answers together. We count along the line
in steps. The average person in these data stands at 0, and one step is one
[standard deviation](/lectures/biostatistics/intro/), the usual yardstick of how
far people differ. To begin, we keep only yes or no. That throws something away,
so we will soon go back to all four answers.

In <a href="#fig-curves" class="quarto-xref">Figure 2</a> each question has its own curve. Tiredness is the lowest bar:
its curve reaches one half at
0.04, about the average. The bar for
thoughts of death or self-harm stands
2.1 steps up. Sleep has the bluntest of
the marked curves, and poor sleep has many causes.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Nine S-shaped curves rising from 0 to 1 along the level of depression. The curve for tired rises first and reaches one half at the average level. The curve for thoughts of death or self-harm rises last, two steps above average. Feeling down is the steepest of those marked and sleep the flattest." loading="lazy">
<figcaption>Figure 2: US adults: the chance of answering above “not at all”, one curve for each question. Further right is a higher bar, steeper is sharper.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
What do a low bar and a sharp question look like in numbers?
<!--slot-->

1.  Take a person at the average level. Ask for the chance of yes on two
    questions.

    Tired: 48 in 100.

    Feeling down: 8 in 100.

2.  Go from half a step below the bar of "feeling down" to half a step above it.

    From 17 in 100 to 83 in 100.

3.  Do the same around the bar of sleep.

    From 31 in 100 to 69 in 100.

{{% lectures/result %}}

Tiredness is a low bar: an average person is about as likely to say yes as no.
Feeling down is a sharp question and sleep a blunt one.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
chance <- function(i, level)
  unname(probtrace(extract.item(two, i), matrix(level))[, 2])
bar <- pars(two)[, "b"]
average <- c(tired = chance(4, 0), down = chance(2, 0))
down <- chance(2, bar[[2]] + c(-0.5, 0.5))
sleep <- chance(3, bar[[3]] + c(-0.5, 0.5))
round(average, 2)
```

    tired  down 
     0.48  0.08 

``` r
round(rbind(down, sleep), 2)
```

          [,1] [,2]
    down  0.17 0.83
    sleep 0.31 0.69

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/deeper %}}
Two simpler models: Rasch and 2PL
<!--slot-->

The level is usually written \(\theta\) (theta). The curves come from

$$\text{log-odds of yes} = a\,(\theta - b)$$

Here \(b\) is the difficulty and \(a\) the sharpness, called
**discrimination**. It is [logistic regression](/lectures/biostatistics/glm/)
with a predictor that nobody has seen.

Yes or no throws something away. Of those who reported any tiredness,
25% said "nearly every day",
and they now count the same as "several days". The **Rasch model** makes all
questions equally sharp. The **two-parameter logistic model** (2PL), used
above, gives each its own sharpness. Both are one line with the `mirt`
package.[^2]

<div class="table-scroll">

| Question           | Rasch b |   a | 2PL b |
|:-------------------|--------:|----:|------:|
| little interest    |    1.79 | 2.6 |  0.79 |
| feeling down       |    1.82 | 3.2 |  0.77 |
| sleep              |    0.77 | 1.6 |  0.42 |
| tired              |    0.06 | 2.2 |  0.04 |
| appetite           |    2.00 | 1.8 |  1.02 |
| feeling a failure  |    2.67 | 2.6 |  1.18 |
| concentration      |    2.56 | 2.3 |  1.17 |
| slow or restless   |    3.11 | 2.2 |  1.45 |
| death or self-harm |    4.51 | 2.3 |  2.07 |

</div>

The Rasch column uses a longer line, on which people have a variance of
4.4 and not 1. In the units of the 2PL, that is one
sharpness of \(\sqrt{4.4}\) =
2.1 for every question. So do not compare the two
columns of difficulty number by number.

Is the extra freedom of the 2PL worth it? A [likelihood ratio test](/lectures/statistics/likelihood/) asks whether
all nine could be equally sharp.

It rejects that: if they were, a difference in fit this large would turn up in
fewer than 1 study in 1,000 (\(\chi^2\) = 201 on
8 df, \(p\) \< 0.001). The AIC, which rewards fit and charges
for each extra number, is lower for the 2PL. We let each question have its own
sharpness.

{{% lectures/code %}}

``` r
compared <- anova(rasch, two)
compared
```

               AIC    SABIC       HQ      BIC    logLik      X2 df p
    rasch 36837.15 36870.66 36860.02 36902.43 -18408.58             
    two   36651.92 36712.23 36693.08 36769.42 -18307.96 201.231  8 0

{{% /lectures/code %}}
{{% /lectures/deeper %}}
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

``` r
line <- matrix(seq(-3, 4, 0.05))
curves <- do.call(rbind, lapply(1:9, function(i)
  data.frame(question = questions[i], theta = line[, 1],
    p = probtrace(extract.item(two, i), line)[, 2])))
picked <- questions[c(4, 2, 3, 9)]
marked <- subset(curves, question %in% picked)
marked$question <- factor(marked$question, picked)
ggplot(marked, aes(theta, p)) +
  geom_hline(yintercept = 0.5, colour = "#6b7076",
             linewidth = 0.3) +
  geom_line(data = subset(curves, !question %in% picked),
            aes(group = question), colour = "#b9bdc3") +
  geom_line(aes(colour = question, linetype = question),
            linewidth = 1.1) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981",
                                 "#161c26", "#0f7981")) +
  scale_linetype_manual(
    values = c("solid", "longdash", "dotdash", "dotted")) +
  guides(colour = guide_legend(nrow = 2)) +
  scale_y_continuous(breaks = c(0, 0.5, 1),
                     labels = c("0", "1 in 2", "1")) +
  labs(x = "Level of depression (0 is average)",
       y = "Chance of yes", colour = NULL, linetype = NULL)
```

{{% lectures/then %}}
What do a low bar and a sharp question look like in numbers?
{{% /lectures/then %}}
{{% lectures/then %}}
Two simpler models: Rasch and 2PL
{{% /lectures/then %}}
{{% /lectures/code %}}

## Four answers, three fences

Now we keep every answer. The **graded response model** puts three fences on
the line for each question: one to pass from "not at all" to "several days",
one more to "more than half the days", and one to "nearly every day". A fence
is the level at which a person has an even chance of giving that answer or a
higher one, as in
[the proportional odds model](/lectures/psychological-statistics/ordinal/).

<figure id="fig-answers">
<img src="figures/fig-answers-1.svg" alt="Four curves. Not at all starts near 1 and falls. Several days and more than half the days are hills, the first peaking at about half a standard deviation above average. Nearly every day rises from near 0 to near 1." loading="lazy">
<figcaption>Figure 3: US adults: the chance of each of the four answers to “tired or little energy”. Dotted lines mark the three fences.</figcaption>
</figure>

For tiredness the fences stand at 0.04,
1.08 and 1.53.
The gaps are unequal, as we suspected of ordered answers (<a href="#fig-answers" class="quarto-xref">Figure 3</a>).

The model takes for granted that one level lies behind all nine answers. The
checks say that this serves well enough here.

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
  labs(x = "Level of depression (0 is average)",
       y = "Chance", colour = NULL, linetype = NULL)
```

``` r
score <- fscores(graded, full.scores = TRUE,
                 full.scores.SE = TRUE)
nhanes$theta <- score[, "F1"]
nhanes$se <- score[, "SE_F1"]
nhanes$total <- rowSums(items)
```

{{% /lectures/code %}}

## The questionnaire sees one end better

A ruler with marks only at one end measures badly at the other. A question tells
us much about people near its fences and little about people far away. IRT
calls this **information**, and it adds up over the nine questions. The more of
it at some level, the smaller the **standard error**: how unsure we are about
where a person there stands.

<figure id="fig-info">
<img src="figures/fig-info-1.svg" alt="Three panels over the same line. Information is near zero one standard deviation below average and high from 1 to 2.5. The standard error falls from above 1.5 on the left to under 0.3 between 1 and 2. The histogram has a tall bar at the far left and most people at or below average." loading="lazy">
<figcaption>Figure 4: The PHQ-9 is least unsure above the average level, and the 5,054 US adults mostly stand lower than that.</figcaption>
</figure>

At one step **above** average the standard error is
0.29. At average it is 0.48.
At one step below it is 1.1, more than a whole step
(<a href="#fig-info" class="quarto-xref">Figure 4</a>). The PHQ-9 sees well among people with many symptoms and hardly
tells apart those with few. That is no surprise: all its fences stand at average
or above, because it was built to find depression.[^3]
[Ask Again Tomorrow](/lectures/psychological-statistics/reliability/) gave one standard
error of measurement for everybody and warned that this was a simplification.
The picture shows why. And many people are where it sees badly.

{{% lectures/keynumber %}}
1,678
<!--slot-->

of the 5,054 adults answered "not at all" to
all nine questions. The PHQ-9 cannot tell any one of them from another.

{{% /lectures/keynumber %}}

The model also gives each person a level of their own, with its error bar.
Mostly it puts people in the same order as the plain total does.

{{% lectures/deeper %}}
A level for each person, and whether one line fits
<!--slot-->

How does a person's level compare with the plain total? Line everybody up by
total, then by level, and the two lines are nearly the same: a rank correlation
of 0.98,
where 1 means the same order. For many purposes the total is enough.

Yet the same total can hide different places. The 94 people with a
total of 10 lie between 0.77 and
1.37. Here are two invented patients. Each says
"nearly every day" to three questions and has one more point elsewhere.

{{% lectures/table %}}
<div class="table-scroll">

| Patient | Nearly every day        | Total | Level (error) |
|:--------|:------------------------|------:|--------------:|
| A       | sleep, tired, appetite  |    10 |   0.90 (0.32) |
| B       | interest, mood, failure |    10 |   1.34 (0.34) |

</div>
<!--slot-->
Two invented patients with the same total.
{{% /lectures/table %}}

B ticked the sharper questions, and the model places B higher. But the
standard errors are about 0.3 each,
and for one person the difference lies within them.

By default the software also uses what it knows about people in general, so a
person with little information is drawn towards the middle. Everybody with a
total of 0 gets the same level, -0.94, with a
standard error of 0.7.

`M2` compares what the model expects of single answers and pairs of answers
with what was seen. The exact test rejects, as is usual with thousands of
people. The size of the misfit is small by the
[usual indices](/lectures/psychological-statistics/cfa/): RMSEA
0.050, CFI 0.988, SRMSR
0.040.

The model also assumes that two answers have nothing in common beyond the level.
`Q3` looks for pairs that still go together after the level is taken out. Its
largest value, 0.08, for concentration and
slowness, is small.

The software can also average its precision over everybody into one
reliability, 0.72, which hides how much
precision varies along the line.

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
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
grid <- matrix(seq(-1.5, 3.5, 0.05))
info <- testinfo(graded, grid)
panels <- c("How much is learnt (information)",
  "How unsure we are (standard error)", "Number of people")
seen <- data.frame(theta = grid[, 1], y = c(info, 1 / sqrt(info)),
  panel = factor(rep(panels[1:2], each = nrow(grid)), panels))
people <- data.frame(theta = nhanes$theta,
                     panel = factor(panels[3], panels))
ggplot(seen, aes(theta)) +
  geom_line(aes(y = y), colour = "#0f7981", linewidth = 1) +
  geom_histogram(data = people, binwidth = 0.2,
                 fill = "#0f7981") +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  labs(x = "Level of depression (0 is average)", y = NULL)
```

{{% lectures/then %}}
A level for each person, and whether one line fits
{{% /lectures/then %}}
{{% /lectures/code %}}

## One question, two bars?

Back to tiredness. Take two jumpers who can jump equally high, one from each
group. They should have the same chance at every bar. If one of them has a
better chance at the tired bar, that bar stands lower for their group. When people at the
same level, in different groups, have different chances of the answers to a
question, it shows **differential item functioning**, or DIF.

To test for it we need both groups on one line. The trick is **anchors**:
questions that we take to work alike in both, while one question is left free to
differ. We test the nine one at a time, each with the other eight as anchors.
The heart group as a whole may still stand higher. That is not DIF.

Only tiredness stands out. If it worked alike in both groups, a difference as
large as ours would turn up in fewer than 1 study in 1,000, even allowing for
our [nine tries](/lectures/biostatistics/hypothesis/). For the other eight
questions we did not see a difference, which does not prove that there is none.

{{% lectures/deeper %}}
The nine tests, and what differs about tiredness
<!--slot-->

We first hold all nine questions equal in the two groups, while the mean and
spread of the heart group may differ. Then each test frees one question.

<div class="table-scroll">

| Question           | Chi-squared, 4 df |        p | p after Holm |
|:-------------------|------------------:|---------:|-------------:|
| little interest    |               4.4 |    0.351 |        1.000 |
| feeling down       |               5.1 |    0.281 |        1.000 |
| sleep              |               7.0 |    0.134 |        0.806 |
| tired              |              31.1 | \< 0.001 |     \< 0.001 |
| appetite           |               4.9 |    0.293 |        1.000 |
| feeling a failure  |               8.8 |    0.066 |        0.491 |
| concentration      |               9.0 |    0.061 |        0.491 |
| slow or restless   |               3.3 |    0.514 |        1.000 |
| death or self-harm |               5.7 |    0.226 |        1.000 |

</div>

Each is a likelihood ratio test: does the model fit better when this question
has its own sharpness (`a1`) and fences (`d1` to `d3`, which `mirt` keeps in
another form than <span class="lc-nowrap">\(b\))</span> in each group? We ran nine tests, so chance had nine
tries, and Holm's correction allows for that. Tiredness has \(\chi^2\) =
31 on 4 df, still \(p\) \< 0.001 after correction.
The smallest uncorrected p-value among the others is
0.06. Sleep, which showed a slightly larger gap
than expected in the last chapter, does not stand out here
(\(p\) = 0.13).

One snag: while testing the others, tiredness was among their anchors. So we
free it for good and test the other eight again.

Nothing new turns up, so we keep all eight as anchors. What is different about
tiredness? Here 0 is the average of those without a heart condition.

<div class="table-scroll">

| Tired question | No heart condition | Heart condition |
|:---------------|-------------------:|----------------:|
| Sharpness      |               2.19 |            1.85 |
| First fence    |               0.29 |            0.15 |
| Second fence   |               1.38 |            1.25 |
| Third fence    |               1.85 |            1.74 |

</div>

With a heart condition the fences stand a little lower, so each answer is
reached at a slightly lower level. The estimate of sharpness is also smaller,
1.8 against 2.2: in a
heart patient, the tired question seems to say a bit less about the level. The
test was for all four numbers together, so we do not read much into any one.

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
{{% /lectures/deeper %}}

## Small, but there

A difference can be clear and still small. So we ask the model: at
the same level, what answer from 0 to 3 does it expect in each group?

<figure id="fig-dif">
<img src="figures/fig-dif-1.svg" alt="Upper panel: two rising curves from 0 to 3 that lie very close, the dashed one for a heart condition slightly higher between minus 1 and 2. Lower panel: their difference, a low hill that peaks at about 0.16 points and dips just below zero above 2." loading="lazy">
<figcaption>Figure 5: US adults. The expected answer to “tired or little energy” and below it the extra with a heart condition. Here 0 is the average of those without one.</figcaption>
</figure>

In <a href="#fig-dif" class="quarto-xref">Figure 5</a> the two curves nearly touch. People with a heart condition lean a
little more towards "tired", most around the average and not at all far up the
line. At most the extra is 0.16 points.

{{% lectures/walkthrough id="2" %}}
How much of the extra tiredness is left at the same level?
<!--slot-->

1.  On the tired question alone, scored 0 to 3, the heart group is higher on
    average.

    0.37 points more

2.  At the same level, the model finds it still higher, but by less.

    0.11 points

3.  Take that away. The rest goes with a higher level of depression.

    0.37 − 0.11 =
    0.26 points

4.  Set the left-over part beside the gap between the total scores, 0 to 27.

    0.11 of 1.67 points

{{% lectures/result %}}

At the same level, about 31% of the
extra tiredness remains. It is only about
7% of the gap between the totals.

{{% /lectures/result %}}
{{% lectures/code %}}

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
{{% /lectures/walkthrough %}}

That is the answer to our title. Heart patients are not simply more tired: they
report more of the other symptoms too, and most of the extra tiredness goes with
that. A small part does not. For the 0.11 points,
plausible values run from 0.06 to
0.16 (a 95% confidence interval), far below the 2 to 5 points that
[How Big Is a Point?](/lectures/psychological-statistics/effect/) treated as changes that
matter.

The size depends on the method. The last chapter's factor model put it at 0.15
points, inside our interval, and found only weak evidence of any difference
once answers were treated as ordered. Our line treats all nine symptoms as one thing, bodily ones
such as sleep included. When the last chapter split off a bodily side, the
trouble with tiredness grew much weaker. So our number is an estimate under one
assumption.

Nor can these data say that the heart causes the extra. Medicines such as beta
blockers, poor sleep, other illness or age could each do it. And the method
leans on its anchors: if a heart condition pushed all nine answers in step, it
would look like a higher level and no DIF at all. We also ignored the survey's
weights and clusters.

{{% lectures/deeper %}}
The research, a sentence for a report, and other uses
<!--slot-->

Why is tiredness worth hearing? In 1,019 outpatients with stable coronary
disease, bodily symptoms such as fatigue predicted later heart attacks,
strokes, heart failure or death somewhat more strongly than mood and thinking
symptoms did, though the two intervals overlapped considerably.[^4] In a
study of 323 patients in hospital with coronary disease, which we meet again
below, fatigue was the most common symptom.

The totals differ by 1.67 points. The model's own
version of that gap is 1.62, close and not equal,
because it takes the levels to follow a normal curve. Of this,
0.11 points come from the odd behaviour of the tired
question. The rest, 1.51 points, comes
from the heart group standing higher on the line, by
0.38 steps in this matched sample. For the interval, we drew
the model's estimates 2,000 times from their uncertainty and computed the small
number each time.

> In 5,054 US adults matched on sex and age,
> a graded response model showed differential item functioning by heart
> condition for the PHQ-9 tiredness item only
> (\(\chi^2\)(4) = 31.1, \(p\) \< 0.001,
> Holm corrected; other items anchoring). At equal levels of depression it added
> 0.11 points to the total of those with a heart
> condition (95% interval 0.06 to
> 0.16), a small part of the observed difference of
> 1.67 points. The estimate assumes one dimension.

Large exams use IRT so that scores from different versions of a test can be
compared. Adaptive questionnaires use it to choose each next question from the
answers so far. Researchers use it to put different scales on one line, to look
for DIF and to build short forms.[^5]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
expected <- function(group, theta) {
  item <- extract.item(extract.group(odd, group), 4)
  drop(probtrace(item, theta) %*% 0:3)
}
with_it <- expected("heart condition", line)
without <- expected("no heart condition", line)
parts <- c("Expected answer (0 to 3)",
           "Extra with a heart condition")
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
  labs(x = "Level of depression",
       y = "Points", colour = NULL, linetype = NULL)
```

{{% lectures/then %}}
How much of the extra tiredness is left at the same level?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Keep the question

Should the clinic drop the question? No. One step below average, where information is already scarce, it
supplies
45%
of all the information that the PHQ-9 has there.

But do not read a total as mood alone. A heart patient who scores high on sleep,
tiredness and appetite needs a conversation about both mood and body. Tiredness
is worth hearing whatever causes it. Ask too about loss of interest, low mood,
guilt, thoughts of suicide and irritability: in patients in hospital with
coronary disease, that cluster went with clinical depression.[^6]

The **common misreading** is "it shows DIF, so the question is bad". DIF does
not say why a question behaves differently, or that it matters. Nor is a
person's level the truth about them. It is an estimate from nine answers, with a
wide error bar for many people here, and no diagnosis.

## Now, the trial

"So the ruler is nearly the same for my patients," says the doctor. Nearly, and
we have a fair idea by how much it differs.

We trust the ruler now. So the doctor goes back to our **simulated** trial of
counselling against phone calls, and the director, who pays the therapists,
notices something that we have ignored. Each patient saw one of 16 therapists.
Was it the therapy, or was it the therapist? That is
[Patients Belong to Therapists](/lectures/psychological-statistics/mixed/).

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

[^5]: Reise, S. P., & Waller, N. G. (2009). Item response theory and
    clinical measurement. *Annual Review of Clinical Psychology*, 5(1), 27-48.
    <https://doi.org/10.1146/annurev.clinpsy.032408.153553>

[^6]: McGuire, A., Eastwood, J.-A., Hays, R. D., Macabasco-O'Connell, A.,
    & Doering, L. V. (2014). Depressed or not depressed: untangling symptoms of
    depression in patients hospitalized with coronary heart disease. *American
    Journal of Critical Care*, 23(2), 106-116.
    <https://doi.org/10.4037/ajcc2014146>
