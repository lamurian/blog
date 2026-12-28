---
title: The Model That Was 95% Right
description: >-
  A salesperson offers the doctor a model that is right 95 times in 100. To find
  out what such a number is worth, we take apart the mistakes of our own models,
  and end with what no score can show.
date: 2022-04-09T00:00:00.000Z
weight: 60
tags:
  - machine-learning
  - r
math: true
aliases:
  - /lectures/aidv-fkui/08-ml-eval/
  - /lectures/aidv-fkui/08-ml-eval/slide/
  - /note/aidv-fkui/08-ml-eval/
  - /note/aidv-fkui/08-ml-eval/slide/
params:
  kind: lecture
---


A salesperson sits in the doctor's office and lays a glossy brochure on the
desk. It offers a screening model for heart disease, and the largest thing on the
front page is the sentence *right 95 times in 100*. Under it lies a second
brochure, about a machine that reads chest X-rays.

"Ninety-five," says the doctor, who will be the one to act on its alarms.
"That is better than anything you have shown me. Surely that settles it?"

Looking after the numbers at this heart clinic, you have so far shown the doctor
only models that learnt from
[the old folder](/lectures/artificial-intelligence/introduction/), 303 records
from the Cleveland Clinic of the 1980s for 302 patients.[^1]

A model here is a rule that takes a patient's measurements and says "ill" or
"healthy". Screening means asking it about many people, to find those who need a
closer look. First we try to earn that number cheaply.

## A model that never finds anybody

Take a **made-up** town of 1,000 people, of whom 50 are ill. Our model is one
line long, and whoever you are it says "healthy".

{{% lectures/keynumber %}}
95%
<!--slot-->

of its answers are right, and it does not find a single ill person. It could be
replaced by a sticker.

{{% /lectures/keynumber %}}

The salesperson's model may be far better than a sticker, but the brochure's
number cannot tell us. The share of right answers, the **accuracy**, counts every
mistake the same and does not say *which* kind was made. In a clinic that matters
most.

{{% lectures/code %}}

``` r
ill_1000 <- rep(c(TRUE, FALSE), c(50, 950))
says_ill <- rep(FALSE, 1000) # the model: "healthy", always

mean(says_ill == ill_1000)   # share of right answers
```

    [1] 0.95

``` r
sum(says_ill & ill_1000)     # ill people found
```

    [1] 0

{{% /lectures/code %}}

## Two ways to be wrong

A smoke alarm can shriek at burnt toast or sleep through a fire, and nobody
calls those the same mistake. A patient is ill or not, and a model raises an
alarm or not, so four things can happen.

<div class="table-scroll">

|  | Model says healthy | Model says ill |
|:-----------------------|:-----------------------|:-----------------------|
| Patient is healthy | left in peace (true negative) | false alarm (false positive) |
| Patient is ill | missed case (false negative) | found (true positive) |

</div>

Counting the patients in each of the four gives the **confusion matrix**. Its
two kinds of mistake are those of the [courtroom](/lectures/biostatistics/power/),
with "healthy" assumed until shown otherwise. A false alarm convicts the innocent
(type I) and a missed case lets the guilty walk (type II).

## Open the drawer

From a coat pocket the doctor takes the page signed
[before any model ran](/lectures/artificial-intelligence/workflow/), and the key
to the drawer. We open it once, to see what our own models really do. As before, the
[backwards diagnosis](/lectures/biostatistics/independence/) is turned the right
way round and the repeated record is dropped.

The 90 patients in the drawer are the **test patients**. Two models
learn from the other 212. One is a
[logistic regression](/lectures/biostatistics/glm/), which adds up weighted
measurements into a risk. The other is a
[random forest](/lectures/artificial-intelligence/algorithms/), in which many
decision trees vote.

The forest shows at once why any were hidden. Asked about the patients it learnt
from, it gets 100% of them
right, because it has
learnt them [by heart](/lectures/artificial-intelligence/workflow/).

We raise the alarm at a probability of 50% or more. Of the 90 test
patients, 36 are ill.

{{% lectures/table %}}
<div class="table-scroll">

| What happened          | Logistic regression | Forest |
|:-----------------------|--------------------:|-------:|
| Ill, found             |                  28 |     25 |
| Ill, missed            |                   8 |     11 |
| Healthy, false alarm   |                  10 |     13 |
| Healthy, left in peace |                  44 |     41 |

</div>
<!--slot-->
The forest does worse on both kinds of mistake.
{{% /lectures/table %}}
{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed
heart$disease <- factor(heart$target == 0,
                        labels = c("no", "yes"))
heart <- heart[, c("disease", "age", "sex", "trestbps", "chol",
                   "thalach", "exang", "oldpeak")]
set.seed(2020)
test_rows <- sample(nrow(heart), 90)
train <- heart[-test_rows, ]
test <- heart[test_rows, ]
```

``` r
library(randomForest)
logit <- glm(disease ~ ., family = binomial, data = train)
set.seed(2020)
forest <- randomForest(disease ~ ., data = train)

p_logit <- predict(logit, test, type = "response")
p_forest <- predict(forest, test, type = "prob")[, "yes"]
ill <- test$disease == "yes"
```

``` r
mean(predict(forest, train) == train$disease)
```

    [1] 1

``` r
cells <- function(p, threshold = 0.5) {
  alarm <- p >= threshold
  c(TP = sum(alarm & ill), FP = sum(alarm & !ill),
    FN = sum(!alarm & ill), TN = sum(!alarm & !ill))
}
rbind(logistic = cells(p_logit), forest = cells(p_forest))
```

             TP FP FN TN
    logistic 28 10  8 44
    forest   25 13 11 41

{{% /lectures/code %}}

## Finding the ill

The doctor's first worry is the patient sent home with a sick heart. So we look
only at the ill and ask what share raised the alarm. That is the
**sensitivity**, also called **recall**. Among the healthy, the share left in
peace is the **specificity**.

{{% lectures/walkthrough id="1" %}}
How well does the logistic regression do with each crowd?
<!--slot-->

1.  Take the 36 ill patients. The alarm rang for
    28 of them.

    28 / 36 =
    78%

2.  Take the 54 healthy patients. It stayed quiet for
    44 of them.

    44 / 54 =
    81%

{{% lectures/result %}}

Sensitivity 78%, specificity
81%.

{{% /lectures/result %}}
{{% lectures/formula %}}

TP stands for true positives, FN for false negatives, and so on.

$$\text{sensitivity} = \frac{TP}{TP + FN}$$

$$\text{specificity} = \frac{TN}{TN + FP}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
scores <- function(n) {
  c(accuracy = (n[["TP"]] + n[["TN"]]) / sum(n),
    sensitivity = n[["TP"]] / (n[["TP"]] + n[["FN"]]),
    specificity = n[["TN"]] / (n[["TN"]] + n[["FP"]]),
    precision = n[["TP"]] / (n[["TP"]] + n[["FP"]]))
}
rbind(logistic = scores(cells(p_logit)),
      forest = scores(cells(p_forest))) |> round(2)
```

             accuracy sensitivity specificity precision
    logistic     0.80        0.78        0.81      0.74
    forest       0.73        0.69        0.76      0.66

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The sticker has a specificity of 100% and a sensitivity of zero, so the pair
gives it away. On the test patients its accuracy would be 60%,
the share who are healthy (52% among the
training patients). Read any accuracy against that floor.
The logistic regression's is 80%.

## How many alarms are real

A patient for whom the alarm has gone off wants to know how worried to be. Of the logistic regression's
38 alarms,
28 were real, which is
74%. This is **precision**, or
positive predictive value. Sensitivity starts from who is ill and looks at what
the model said. Precision starts from what the model said and looks at who is
ill.

## The same model in a healthier town

In a street where fires almost never happen, a good smoke alarm mostly rings
for toast.

The patients in the folder had been sent for examination, and many were ill. Now
we take the logistic regression to the made-up town of 1,000 people, where only 5
in 100 are.
Suppose, generously, that its sensitivity and specificity stay the same there.

<figure id="fig-crowd">
<img src="figures/fig-crowd-1.svg" alt="A grid of 1,000 small marks, one for each person. In the upper block, the 215 people with an alarm, only the first 39 marks are filled squares for ill people and the other 176 are open circles for healthy people. In the lower block, the 785 without an alarm, 11 are ill and the rest healthy." loading="lazy">
<figcaption>Figure 1: A made-up town of 1,000 people, one mark each. Most alarms are for healthy people.</figcaption>
</figure>
{{% lectures/walkthrough id="2" %}}
If 5 in 100 are ill, how many alarms are real?
<!--slot-->

1.  Of the 50 ill, it finds the same share as before.

    50 × 28/36 = 39 true alarms

2.  Of the 950 healthy, it alarms the same share as before.

    950 × 10/54 = 176 false
    alarms

3.  Ask what share of all the alarms is real.

    39 / (39 + 176) = 18%

{{% lectures/result %}}

Only about 18 alarms in 100 are real, against
74 in 100 among the test patients.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{precision} = \frac{TP}{TP + FP}$$

For any share \(\pi\) of ill people, with sensitivity \(s\) and specificity
<span class="lc-nowrap">\(c\):</span>

$$\text{precision} = \frac{s\,\pi}{s\,\pi + (1 - c)(1 - \pi)}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
sens <- scores(cells(p_logit))[["sensitivity"]]
spec <- scores(cells(p_logit))[["specificity"]]

# alarms among 1,000 people, of whom 50 are ill
round(c(true = sens * 50, false = (1 - spec) * 950))
```

     true false 
       39   176 

``` r
precision_at <- function(prevalence) {
  true_alarm <- sens * prevalence
  false_alarm <- (1 - spec) * (1 - prevalence)
  true_alarm / (true_alarm + false_alarm)
}
round(precision_at(c(0.40, 0.20, 0.05, 0.01)), 2)
```

    [1] 0.74 0.51 0.18 0.04

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The share of people who are ill is the **prevalence**. Keep the model, change
the prevalence, and you get <a href="#fig-prevalence" class="quarto-xref">Figure 2</a>.

<figure id="fig-prevalence">
<img src="figures/fig-prevalence-1.svg" alt="A curve that starts at zero and rises steeply, then flattens towards 100 percent. At a prevalence of 5 percent the precision is below 20 percent. At the dashed line, a prevalence of 40 percent, it is about 74 percent." loading="lazy">
<figcaption>Figure 2: If sensitivity and specificity stay as measured, the rarer the disease, the fewer alarms are real. The dashed line marks the test patients.</figcaption>
</figure>

A result [moves the odds](/lectures/artificial-intelligence/mathematics/) from
wherever they started. "Ninety-five in a hundred *of whom*?" asks the doctor.

{{% lectures/code %}}

``` r
library(ggplot2)
s <- scores(cells(p_logit))
found <- round(50 * s[["sensitivity"]])
false_alarms <- round(950 * (1 - s[["specificity"]]))
block <- function(n_ill, n_healthy, top) {
  i <- seq_len(n_ill + n_healthy) - 1
  data.frame(x = i %% 40, y = top - i %/% 40,
             who = rep(c("Ill", "Healthy"), c(n_ill, n_healthy)))
}
alarmed <- found + false_alarms
top_2 <- -ceiling(alarmed / 40) - 2
crowd <- rbind(block(found, false_alarms, 0),
               block(50 - found, 950 - false_alarms, top_2))
heads <- data.frame(
  y = c(1.6, top_2 + 1.6),
  label = paste(c("Alarm:", "No alarm:"),
                c(alarmed, 1000 - alarmed), "people"))
ggplot(crowd, aes(x, y)) +
  geom_point(aes(colour = who, shape = who), size = 1.6) +
  geom_text(data = heads, aes(x = -0.5, label = label),
            hjust = 0) +
  scale_colour_manual(values = c(Ill = "#8a4b00",
                                 Healthy = "#0f7981")) +
  scale_shape_manual(values = c(Ill = 15, Healthy = 1)) +
  guides(colour = guide_legend(override.aes = list(size = 3))) +
  labs(x = NULL, y = NULL, colour = NULL, shape = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
If 5 in 100 are ill, how many alarms are real?
{{% /lectures/then %}}

``` r
percent <- function(x) paste0(100 * x, "%") # axis labels
ggplot(data.frame(prevalence = c(0, 1)), aes(prevalence)) +
  stat_function(fun = precision_at, linewidth = 1,
                colour = "#0f7981") +
  geom_vline(xintercept = mean(ill), linetype = "dashed") +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  labs(x = "Share of people who are ill",
       y = "Alarms that are real")
```

{{% /lectures/code %}}

## The threshold is ours to choose

Nothing obliges us to raise the alarm at 50%. That line is the **threshold**, and
it works like the dial that sets how touchy a smoke alarm is (<a href="#fig-threshold" class="quarto-xref">Figure 3</a>).

<figure id="fig-threshold">
<img src="figures/fig-threshold-1.svg" alt="Two rows of dots. Healthy patients crowd towards low risks and ill patients towards high ones, but the rows overlap widely, with dots of both kinds on each side of the dashed line at 50 percent." loading="lazy">
<figcaption>Figure 3: Each test patient’s risk. The groups overlap, so no line, such as the dashed one at 50%, separates them cleanly.</figcaption>
</figure>
{{% lectures/table %}}
<div class="table-scroll">

| Alarm from | Ill found | Ill missed | False alarms |
|-----------:|----------:|-----------:|-------------:|
|        20% |        34 |          2 |           31 |
|        50% |        28 |          8 |           10 |
|        80% |        17 |         19 |            1 |
|        90% |        10 |         26 |            1 |

</div>
<!--slot-->
A lower line trades missed cases for false alarms.
{{% /lectures/table %}}

A computer cannot tell us which line is best. Suppose a missed case is
as bad as four false alarms. Take five patients who each have a 20% risk: on
average one is ill. Alarm all five, and you raise four false alarms. Alarm none,
and you miss one case. It is a tie, so alarm from 20% upwards, which is 1 in
(1 + 4).

This works only if the probabilities can be trusted, and somebody has to supply
that "four". And choose the line on the training patients: peek at the test
patients, and the test score becomes flattering.

Scores called F1 and Jaccard squeeze both worries into one number and weigh them
equally, which nobody in the clinic believes is right.

{{% lectures/deeper %}}
One number for two worries: F1 and Jaccard
<!--slot-->

If precision and recall both matter, an average of the two seems natural. Take a
timid model, which raises the alarm only at a probability of 0.98 or more.

Its one alarm is right, so its precision is 100%. It misses
35 of the 36 ill, so its recall is
3%. The plain mean awards it
0.51. In the limit, precision 1 and recall 0, the
plain mean still says 0.5, a generous mark for finding nobody. Nor does a
higher line always give better precision: it is
94% with the line at 0.8 and
91% at 0.9.

The **F1 score** is the harmonic mean instead, which stays close to the smaller
of the two. Here it says 0.05,
and in that limit it says 0.

$$\begin{aligned} F_1 &= \frac{2 \cdot \text{precision} \cdot \text{recall}}{\text{precision} + \text{recall}} \\ &= \frac{2\,TP}{2\,TP + FP + FN} \end{aligned}$$

A close relative is the **Jaccard index**. Take the patients who are ill *or*
raised the alarm, and ask what share are both.

$$J = \frac{TP}{TP + FP + FN}$$

With the alarm at 0.5 again, accuracy is 0.80 and Jaccard
0.61. Accuracy counts the true negatives, while Jaccard
and F1 ignore them.

{{% lectures/code %}}

``` r
n <- cells(p_logit, threshold = 0.98)
n
```

    TP FP FN TN 
     1  0 35 54 

``` r
precision <- n[["TP"]] / (n[["TP"]] + n[["FP"]])
recall <- n[["TP"]] / (n[["TP"]] + n[["FN"]])

round(c(plain_mean = (precision + recall) / 2,
        F1 = 2 * precision * recall / (precision + recall)), 2)
```

    plain_mean         F1 
          0.51       0.05 

``` r
n <- cells(p_logit)
correct <- n[["TP"]] + n[["TN"]]
either <- n[["TP"]] + n[["FP"]] + n[["FN"]]
round(c(accuracy = correct / sum(n),
        jaccard = n[["TP"]] / either), 2)
```

    accuracy  jaccard 
        0.80     0.61 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1) # scatter the dots the same way every time
ggplot(data.frame(p = p_logit, disease = test$disease),
       aes(p, disease, colour = disease, shape = disease)) +
  geom_jitter(height = 0.2, width = 0, size = 2) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(labels = percent) +
  scale_y_discrete(labels = c(no = "Healthy", yes = "Ill")) +
  labs(x = "Risk given by the model", y = NULL) +
  theme(legend.position = "none")
```

``` r
threshold <- c(0.2, 0.5, 0.8, 0.9)
cbind(threshold, t(sapply(threshold, cells, p = p_logit)))
```

         threshold TP FP FN TN
    [1,]       0.2 34 31  2 23
    [2,]       0.5 28 10  8 44
    [3,]       0.8 17  1 19 53
    [4,]       0.9 10  1 26 53

{{% lectures/then %}}
One number for two worries: F1 and Jaccard
{{% /lectures/then %}}
{{% /lectures/code %}}

## Every setting at once

To compare two models, turn the dial through every position, noting the share
of the healthy alarmed and of the ill found.

<figure id="fig-roc">
<img src="figures/fig-roc-1.svg" alt="Two stepped curves running from the bottom left corner to the top right, both bulging far above the dotted diagonal. They cross each other several times and stay close together." loading="lazy">
<figcaption>Figure 4: The two models on the test patients. The dotted diagonal is guessing.</figcaption>
</figure>

This is the **ROC curve** (<a href="#fig-roc" class="quarto-xref">Figure 4</a>), for "receiver operating
characteristic". A good model climbs towards the top left
corner, finding many of the ill for few false alarms.

The **area under the curve**, or AUC, is easiest to see as a game. We draw one
ill and one healthy patient and check whether the ill one got the higher risk.
One pair got 51% (ill) and
12% (healthy), which is the right order. Another
got 27% and 53%,
which is the wrong one.

The area is the share of all 1,944
such pairs in the right order. Guessing gives 0.5 and perfect ordering 1. Our
logistic regression scores 0.86 and our forest
0.85.

{{% lectures/deeper %}}
What the curve does not see
<!--slot-->

If ill and healthy people keep getting scores like these, the ROC curve does not
move when the disease becomes rarer. So where disease is rare, plot precision
against recall as well, to see the flood of false alarms.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
roc <- function(p, model) {
  threshold <- c(Inf, sort(unique(p), decreasing = TRUE))
  data.frame(
    model = model,
    false_alarms = sapply(threshold, \(t) mean(p[!ill] >= t)),
    found = sapply(threshold, \(t) mean(p[ill] >= t)))
}
curves <- rbind(roc(p_logit, "logistic"), roc(p_forest, "forest"))
```

``` r
models <- c(forest = "Forest", logistic = "Logistic regression")
ggplot(curves, aes(false_alarms, found,
                   colour = model, linetype = model)) +
  geom_abline(linetype = "dotted") +
  geom_path(linewidth = 0.9) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981"),
                      labels = models) +
  scale_linetype_discrete(labels = models) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  coord_equal() +
  labs(x = "Healthy who are alarmed", y = "Ill who are found",
       colour = NULL, linetype = NULL)
```

``` r
auc <- function(p, ill) {
  gap <- outer(p[ill], p[!ill], "-") # all ill-healthy pairs
  mean((gap > 0) + 0.5 * (gap == 0)) # a tie counts half
}
round(c(logistic = auc(p_logit, ill),
        forest = auc(p_forest, ill)), 3)
```

    logistic   forest 
       0.860    0.849 

{{% /lectures/code %}}

## When the model says 80%

A forecaster who says "80% chance of rain" should see rain on about 80 of 100
such days. Likewise, of patients told "your risk is 80%", about 80 in 100
should be ill. This is **calibration**. The area under the curve cannot see it,
because it cares only about order.

<figure id="fig-calibration">
<img src="figures/fig-calibration-1.svg" alt="Four points with long upright lines, rising from the lower left to the upper right. The two middle points lie below the dotted diagonal, the outer two close to it, and every line crosses the diagonal." loading="lazy">
<figcaption>Figure 5: On the dotted line, announced risk and reality agree.</figcaption>
</figure>

For a rough check we sort the test patients into four groups by announced risk
(<a href="#fig-calibration" class="quarto-xref">Figure 5</a>). The line through each point shows where the true share could
plausibly lie (an exact 95% confidence interval).

Mostly in the two middle groups, the model promises more disease than turned
up: overall 46% announced, 40% ill. Yet
every line reaches the diagonal. That is not proof of calibration. With so few
patients, a middle group could be off by 20 points and we might not see it.

{{% lectures/code %}}

``` r
bin <- cut(p_logit, c(0, 0.25, 0.5, 0.75, 1))
calib <- do.call(rbind, lapply(levels(bin), \(b) {
  found <- ill[bin == b]
  ci <- binom.test(sum(found), length(found))$conf.int
  data.frame(patients = length(found),
             predicted = mean(p_logit[bin == b]),
             observed = mean(found), low = ci[1], high = ci[2])
}))
round(calib, 2)
```

      patients predicted observed  low high
    1       31      0.13     0.10 0.02 0.26
    2       21      0.36     0.24 0.08 0.47
    3       14      0.64     0.50 0.23 0.77
    4       24      0.88     0.88 0.68 0.97

``` r
ggplot(calib, aes(predicted, observed)) +
  geom_abline(linetype = "dotted") +
  geom_pointrange(aes(ymin = low, ymax = high),
                  colour = "#0f7981") +
  geom_text(aes(label = paste("n =", patients)),
            hjust = -0.2, vjust = 1.3) +
  coord_equal(xlim = c(0, 1.15), ylim = c(0, 1)) +
  scale_x_continuous(breaks = seq(0, 1, 0.25), labels = percent) +
  scale_y_continuous(labels = percent) +
  labs(x = "Risk the model announced", y = "Share who were ill")
```

{{% /lectures/code %}}

## Ninety patients are not many

Other patients would give other numbers, and we can imitate that. Put the
90 names in a hat, draw one, note it and put it back,
90 times. Score both models on this new crowd, and repeat 2,000
times. This is the [**bootstrap**](/lectures/statistics/bootstrap/).

For the logistic regression, plausible values of the area run from
0.77 to 0.93 (a 95%
confidence interval), which spans decent to excellent. In accuracy it leads the forest
by 7 points, but
plausible values run from 1 point behind to
14 points ahead.

So we cannot say which of the two is more accurate. That does not make them
equal. All this also holds the two fitted models fixed. Another random seed alone
moves the forest's accuracy by several points, so the real uncertainty is wider.

{{% lectures/deeper %}}
The comparison of the two models, in full
<!--slot-->
<div class="table-scroll">

| Test patients  | Forest wrong | Forest right |
|:---------------|-------------:|-------------:|
| Logistic wrong |           15 |            3 |
| Logistic right |            9 |           63 |

</div>

Looking patient by patient, those that both models get right, or both wrong,
cannot separate them. They disagree about 12 patients: the logistic regression is right on
9 of them, the forest on 3. If neither
were better, each disagreement would be a coin toss, and a split at least this
lopsided, either way, would turn up with probability
0.15 (the p-value). We cannot
reject that they are equally accurate. This is the exact
form of McNemar's test. It assumes only that the patients are independent of
each other.

Our forest has the same settings as the one in
[Letting the Machine Try](/lectures/artificial-intelligence/algorithms/), with another random
seed. The bootstrap draws the same patients for both models each time, so their gap
is compared like with like. In area under the curve, the logistic regression
scores 0.86 and the forest 0.85.
The gap is 0.01, with a 95% interval
from -0.04 to 0.06.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
right_logit <- (p_logit >= 0.5) == ill
right_forest <- (p_forest >= 0.5) == ill

set.seed(2020)
boot <- replicate(2000, {
  i <- sample(nrow(test), replace = TRUE)
  a <- auc(p_logit[i], ill[i])
  b <- auc(p_forest[i], ill[i])
  c(auc_logistic = a, auc_forest = b, auc_gap = a - b,
    accuracy_gap = mean(right_logit[i]) - mean(right_forest[i]))
})
ci <- apply(boot, 1, quantile, c(0.025, 0.975))
round(ci, 2)
```

          auc_logistic auc_forest auc_gap accuracy_gap
    2.5%          0.77       0.76   -0.04        -0.01
    97.5%         0.93       0.93    0.06         0.14

``` r
table(logistic = right_logit, forest = right_forest)
```

            forest
    logistic FALSE TRUE
       FALSE    15    3
       TRUE      9   63

``` r
one_right <- sum(right_logit != right_forest)
only_logit <- sum(right_logit & !right_forest)
binom.test(only_logit, one_right)$p.value
```

    [1] 0.1459961

{{% /lectures/code %}}

## When the answer is a number

"Before the exercise test," the doctor asks, "can you guess how high this
patient's heart rate will go?" Then there are no four cells, only how far off
we were. Our best guess misses by
16 beats a minute on average.
Giving everybody the same number misses by
17.

{{% lectures/deeper %}}
Scoring a guessed number: from average miss to AIC
<!--slot-->

We let three guessers try on the test patients. The first says the average of
the training patients. The other two use a
[linear regression](/lectures/biostatistics/cor/), a recipe that adds up
weighted measurements.

{{% lectures/table %}}
<div class="table-scroll">

| What the guesser uses          | Average miss (beats a minute) |
|:-------------------------------|------------------------------:|
| The same number for everybody  |                          17.1 |
| Blood pressure and cholesterol |                          17.3 |
| Also age and sex               |                          15.9 |

</div>
<!--slot-->
How far off each guess of the highest heart rate was.
{{% /lectures/table %}}

The average size of a miss is called the **mean absolute error** (MAE). The
short regression does slightly worse than not looking at the patient at all. The
longer one is better, but only by about one beat a minute, and most of the
differences between patients remain unexplained.

With \(y_i\) the true value and \(\hat{y}_i\) the guess, the mean absolute
error is

$$\text{MAE} = \frac{1}{n} \sum_{i=1}^n |y_i - \hat{y}_i|$$

The **mean squared error** (MSE) squares each miss first, so large misses count
for more, and its **root** brings it back to beats per minute.

$$\text{RMSE} = \sqrt{\frac{1}{n} \sum_{i=1}^n (y_i - \hat{y}_i)^2}$$

**R squared** compares the squared misses with those of a guesser who always
says the mean of the test patients, <span class="lc-nowrap">\(\bar{y}\):</span>

$$R^2 = 1 - \frac{\sum (y_i - \hat{y}_i)^2}{\sum (y_i - \bar{y})^2}$$

<div class="table-scroll">

| Guesser | RMSE | R squared |
|:--------|-----:|----------:|
| Average | 21.7 |     0.000 |
| Short   | 22.0 |    -0.025 |
| Longer  | 20.2 |     0.132 |

</div>

On new data R squared has no floor at zero. The short model scores
-0.025: it does slightly worse than
not looking at the patient at all. The longer one reaches
0.13.

You will also meet **AIC** and **BIC**, which reward fit and charge for each
parameter, BIC more heavily at our sample size. Lower is better, for models
fitted to the same data. The short model has an AIC of 1943
and the longer 1907. Their BIC values are
1957 and 1927, so both favour the longer
model.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
short <- lm(thalach ~ trestbps + chol, data = train)
longer <- lm(thalach ~ age + sex + trestbps + chol, data = train)

errors <- function(guess) {
  y <- test$thalach
  e <- y - guess
  c(MAE = mean(abs(e)), MSE = mean(e^2), RMSE = sqrt(mean(e^2)),
    R2 = 1 - sum(e^2) / sum((y - mean(y))^2))
}
sapply(list(average = rep(mean(train$thalach), nrow(test)),
            short = predict(short, test),
            longer = predict(longer, test)), errors) |> round(3)
```

         average   short  longer
    MAE   17.112  17.287  15.934
    MSE  471.612 483.195 409.131
    RMSE  21.717  21.982  20.227
    R2     0.000  -0.025   0.132

{{% /lectures/code %}}

## What no score shows

"What is missing?" asks the doctor. These patients were examined in the 1980s, at one hospital, after somebody
already suspected heart disease. A screening model meets a different crowd.
Ours also needs an exercise test, so it cannot screen anyone without one. Only
3 test patients are women with heart disease, so we
know next to nothing about the sensitivity for women.

The two mistakes also land on different people. A missed case goes home with a
sick heart and a reassuring piece of paper. A false alarm brings worry and more
tests, some with risks of their own. A score takes no account of this unless
somebody builds it in.

The folder itself shows the last gap. Suppose we had never noticed that the
diagnosis was back to front, and had trained and tested on it upside down.

The area under the curve would be the same, 0.86, and
so would the accuracy, 80%. But what that
model called the risk of disease would have been the chance of being healthy.

{{% lectures/takeaway %}}

With the diagnosis upside down the model still scored
0.86 and 80%. A score
compares a model with the recorded answers and cannot tell whether they are
right.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
upside <- train
upside$disease <- factor(train$disease == "no",
                         labels = c("no", "yes"))
wrong <- glm(disease ~ ., family = binomial, data = upside)
p_wrong <- predict(wrong, test, type = "response")

round(c(repaired = auc(p_logit, ill),
        reversed = auc(p_wrong, !ill)), 3)
```

    repaired reversed 
        0.86     0.86 

{{% /lectures/code %}}

## Not yet

So we do not yet know whether to buy. Before anyone signs, these questions go to
the salesperson.

- On whom was it tested, and how many of them were ill?
- What are the four counts behind the percentage?
- Where does the threshold sit?
- Were the test patients kept away from the training?
- Has anyone tried it on patients like ours?

The salesperson takes the list, promises to come back with the numbers and
leaves. The doctor reads our own copy of the list once more. "And none of these would have told us
that our labels were backwards," the doctor says, and keeps the brochure without
signing it.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which has its own
    column codes.
