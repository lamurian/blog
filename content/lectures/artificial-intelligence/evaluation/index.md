---
title: The Model That Was 95% Right
description: >-
  A salesperson offers the doctor a model that is right 95 times in 100. To find
  out what such a number is worth, we take apart the mistakes of our own models,
  and end with what no score can show.
date: 2020-10-30T00:00:00.000Z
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


A salesperson is sitting in the doctor's office with a glossy brochure. It
offers a screening model for heart disease, and the largest thing on the front
page is a sentence: *right 95 times in 100*.

The doctor turns to you. "We have just watched
[machines learn from our folder](/lectures/artificial-intelligence/algorithms/), and they give
answers. This one gives better answers than ours, by the look of it. Should we
buy it?"

A model here is a rule that takes a patient's measurements and says "ill" or
"healthy". Before we are impressed, let us try to earn that number ourselves,
with as little effort as possible.

## A model that never finds anybody

Here is **a made-up example** with round numbers. Imagine 1,000 people, of whom
50 are ill. Our model is one line long: whoever you are, it says "healthy".

It is right 95% of the time and finds
nobody. It could be replaced by a sticker.

This does not show that the salesperson's model is a sticker, only that the
number on the brochure cannot tell us. The share of right answers, the
**accuracy**, pours every mistake into one bucket. It does not say *which*
mistake was made, and in a clinic that is the whole question.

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

A patient is ill or not, and the model raises an alarm or not. Counting the
patients in each of the four combinations gives the **confusion matrix**.

<div class="table-scroll">

|                    | Model says healthy  | Model says ill      |
|:-------------------|:--------------------|:--------------------|
| Patient is healthy | true negative (TN)  | false positive (FP) |
| Patient is ill     | false negative (FN) | true positive (TP)  |

</div>

Two of the cells are mistakes. A **false positive** is a false alarm. A **false
negative** is a missed case. If "healthy" is what we assume until shown
otherwise (the null hypothesis), these are the type I and type II errors of the
[courtroom chapter](/lectures/biostatistics/power/): convicting the
innocent, and letting the guilty walk.

## Back to the folder

To see real mistakes we need real models, so we make two. We take the folder and
drop the one patient who appears twice. As
[chapter 5 of the statistics course](/lectures/biostatistics/independence/)
showed, the column `target` is reversed in this copy, so we repair it first.
Then we set 90 patients aside and keep them out of sight.

One is a [logistic regression](/lectures/biostatistics/glm/), the other a
random forest like the
[last chapter's](/lectures/artificial-intelligence/algorithms/), with the same settings but
another random seed. Both learn from the
212 training patients only, then give each test patient a
probability of disease.

Why hide 90 patients? Ask the forest about those it learnt from.

It gets 100% of them
right. It has memorised them. From here on we judge
on the test set.

Now the four cells. We raise the alarm when the probability is 0.5 or more.

Of the 90 test patients, 36 are ill. The logistic
regression misses 8 of them and raises
10 false alarms. The forest does worse on both counts:
11 missed and 13 false alarms.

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

## Of the sick, how many did we find?

The doctor's first worry is the patient sent home with a sick heart. So we look
only at the ill, and ask what share raised the alarm. This is **recall**, which
medicine calls **sensitivity**. Among the healthy, the share left in peace is
the **specificity**.

$$\text{sensitivity} = \frac{TP}{TP + FN}$$

$$\text{specificity} = \frac{TN}{TN + FP}$$

The sticker has a specificity of 100% and a sensitivity of zero, so the pair
gives it away. Here are our models, with one extra column for later.

The logistic regression finds
78% of the ill and leaves
81% of the healthy alone.
Its accuracy is 80%. On these
patients the sticker would score 60%, the share who are
healthy. That is the floor any accuracy has to be read against. (Among the
training patients that share was 52%.)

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

## Of those we alarmed, how many were sick?

Now stand where the patient stands. The alarm has gone off. How worried should
they be? We look only at the alarms, and ask what share were right. That is
**precision**, also called the positive predictive value.

$$\text{precision} = \frac{TP}{TP + FP}$$

Sensitivity starts from the truth and asks about the model. Precision starts
from the model and asks about the truth. For the logistic regression,
28 of
38 alarms were real, which is
74%.

## The same model in a healthier town

Our patients had been sent to a heart clinic, and many were ill. Suppose we take
the model to people among whom only 5 in 100 are ill, and suppose, generously,
that it keeps its sensitivity and specificity there.

The false alarms now come from a crowd of 950 healthy people, and they swamp the
true ones. Precision falls from
74% to about
18%. Most people who hear the alarm are fine.

<figure id="fig-prevalence">
<img src="figures/fig-prevalence-1.svg" alt="A curve that starts at zero and rises steeply, then flattens towards one. At a prevalence of 5 percent the precision is below 0.2. At the dashed line, a prevalence of 40 percent, it is about 0.74." loading="lazy">
<figcaption>Figure 1: Precision of the logistic regression as the disease becomes more common, assuming that sensitivity and specificity stay as measured. The dashed line marks the test patients.</figcaption>
</figure>

The share of people who are ill is the **prevalence**. Precision is computed
among the alarms, which come from the ill and the healthy alike, so the mix
decides it (<a href="#fig-prevalence" class="quarto-xref">Figure 1</a>). This is the updating of a belief from
[How a Machine Sees a Patient](/lectures/artificial-intelligence/mathematics/): a result moves
the odds, but from wherever they started.

So our first question for the salesperson is: 95 in 100 *of whom*?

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

``` r
library(ggplot2)
ggplot(data.frame(prevalence = c(0, 1)), aes(prevalence)) +
  stat_function(fun = precision_at, linewidth = 1,
                colour = "#0f7981") +
  geom_vline(xintercept = mean(ill), linetype = "dashed") +
  labs(x = "Share of people who are ill", y = "Precision")
```

{{% /lectures/code %}}

## One number for two worries

People like one number. If precision and recall both matter, why not average
them? Try a timid model: raise the alarm only above 0.98.

Its one alarm is right, so its precision is 100%. It misses
35 of the 36 ill, so its recall is
3%. The plain mean awards it about one half. In the
limit, precision 1 and recall 0, the plain mean still says 0.5, a generous mark
for finding nobody.

The **F1 score** is the harmonic mean instead, which stays close to the smaller
of the two:

$$\begin{aligned} F_1 &= \frac{2 \cdot \text{precision} \cdot \text{recall}}{\text{precision} + \text{recall}} \\ &= \frac{2\,TP}{2\,TP + FP + FN} \end{aligned}$$

In that limit it says 0. A close relative is the **Jaccard index**. Take the
patients who are ill *or* raised the alarm, and ask what share are both.

$$J = \frac{TP}{TP + FP + FN}$$

Accuracy counts the true negatives, while Jaccard and F1 ignore them. All three
treat a missed case and a false alarm as equally bad, which nobody in the clinic believes.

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

## The threshold is ours to choose

Why did we raise the alarm at 0.5? No law says so. Here is what the line has to
separate.

<figure id="fig-threshold">
<img src="figures/fig-threshold-1.svg" alt="Two rows of dots. Healthy patients crowd towards low probabilities and ill patients towards high ones, but the rows overlap widely, with dots of both kinds on each side of the dashed line at 0.5." loading="lazy">
<figcaption>Figure 2: Predicted probability for each of the 90 test patients, by what they turned out to have. The dashed line is a threshold of 0.5.</figcaption>
</figure>

The two rows in <a href="#fig-threshold" class="quarto-xref">Figure 2</a> overlap. Move the line to the left and you catch
more of the ill, along with more of the healthy.

At 0.2 we miss 2 patients and pay with
31 false alarms. At 0.8 there is
1 false alarm, and
19 ill patients go home reassured. Precision does
not even rise steadily: it is
94% at 0.8 and
91% at 0.9.

Which row is best is not a question about computers. If the probabilities can be
trusted, and a missed case is four times as bad as a false alarm, alarm from 0.2
upwards, because <span class="lc-nowrap">\(1 / (1 + 4) = 0.2\).</span> Someone has to supply that "four". And
the line should be chosen on the training data. Pick it by peeking at the test
patients and the test score becomes flattering.

{{% lectures/code %}}

``` r
set.seed(1) # scatter the dots the same way every time
ggplot(data.frame(p = p_logit, disease = test$disease),
       aes(p, disease, colour = disease, shape = disease)) +
  geom_jitter(height = 0.2, width = 0, size = 2) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Predicted probability of disease", y = "Disease") +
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

{{% /lectures/code %}}

## Every threshold at once

To compare two models without settling on a line, we can try every line. For
each threshold we note the share of the healthy who were alarmed, and the share
of the ill who were found.

<figure id="fig-roc">
<img src="figures/fig-roc-1.svg" alt="Two stepped curves running from the bottom left corner to the top right, both bulging far above the dotted diagonal. They cross each other several times and stay close together." loading="lazy">
<figcaption>Figure 3: ROC curves of the two models on the 90 test patients. The dotted diagonal is what guessing would give.</figcaption>
</figure>

This is the **ROC curve** (<a href="#fig-roc" class="quarto-xref">Figure 3</a>), for "receiver operating characteristic". A good
model climbs towards the top left
corner, finding many of the ill for few false alarms.

The area under the curve has a plain meaning. Draw one ill and one healthy
patient at random. The area is the chance that the model gives the ill one the
higher probability, so we can compute it by comparing every such pair.

Guessing gives 0.5 and perfect ordering gives 1. Our models put the pair in the
right order about 86 and
85 times in 100.

If ill and healthy people keep getting scores like these, the ROC curve does not
move when the disease becomes rarer. Where disease is rare, plot precision
against recall too: it shows the flood of false alarms that the ROC curve keeps
to itself.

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
ggplot(curves, aes(false_alarms, found,
                   colour = model, linetype = model)) +
  geom_abline(linetype = "dotted") +
  geom_path(linewidth = 0.9) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  coord_equal() +
  labs(x = "Healthy who are alarmed (1 - specificity)",
       y = "Ill who are found (sensitivity)")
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

## Does 80% mean 80%?

The area under the curve cares only about order. Halve every probability and it
does not change. But the doctor will tell a patient "your risk is 80%", and that
sentence is true only if, among patients given 80%, about 80 in 100 are ill.
This is **calibration**.

For a rough check, we sort the test patients into four bins and compare the
average prediction in each with the share who were ill.

<figure id="fig-calibration">
<img src="figures/fig-calibration-1.svg" alt="Four points with long vertical error bars, rising from the lower left to the upper right. The two middle points lie below the dotted diagonal, the outer two close to it, and every bar crosses the diagonal." loading="lazy">
<figcaption>Figure 4: Calibration of the logistic regression: share of ill patients in four bins of predicted probability, with exact 95% confidence intervals and the number of patients. On the dotted line prediction and reality agree.</figcaption>
</figure>

Mostly in the two middle bins, the model promises more disease than turned up.
Overall it predicts 46% where
40% were ill. Yet every interval in <a href="#fig-calibration" class="quarto-xref">Figure 4</a>
reaches the dotted line. That is not proof of calibration: with so few patients,
a middle bin could be off by 20 points and we might not see it.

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
  scale_x_continuous(breaks = seq(0, 1, 0.25)) +
  labs(x = "Predicted probability", y = "Share who were ill")
```

{{% /lectures/code %}}

## Ninety patients are not many

Other patients would give other numbers. How different? We use the
**bootstrap**: draw 90 patients from our 90, with replacement, score both
models on them, and do it two thousand times.

The area for the logistic regression is 0.86,
with a 95% interval from 0.77 to
0.93. That stretches from decent to
excellent. The gap between the two models is
0.01 in area, with an
interval from -0.04 to
0.06.

In accuracy the logistic regression leads by
7 percentage points.
Because both models saw the same patients, we can
look patient by patient. Those they both get right, or both wrong, cannot
separate them.

Of the 12 disagreements, the logistic regression is right in
9 and the forest in 3.
If neither model were better, each disagreement would be a coin toss, and a
split at least this lopsided would turn up with probability
0.15. This is the
exact form of McNemar's test, which assumes only that patients are independent
of each other.

We cannot reject the idea that the two are equally accurate. That does not make
them equal: the interval for the accuracy gap runs from
-1 to
14 points. All of this also holds the two
fitted models fixed. Another random seed alone moves this forest's accuracy by
several points, and another training set would give other models, so the real
uncertainty is wider still.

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
patient's heart rate will go?" The answer is a number, so there are no four
cells, only how far off we were.

We compare three guessers on the test patients: one that always says the average
of the training patients, a regression on blood pressure and cholesterol, and a
regression that also knows age and sex.

With \(y_i\) the true value and \(\hat{y}_i\) the guess, the **mean absolute
error** is the average size of a miss. The **mean squared error** squares each
miss first, so large misses count for more, and its **root** brings it back to
beats per minute.

$$\text{MAE} = \frac{1}{n} \sum_{i=1}^n |y_i - \hat{y}_i|$$

$$\text{RMSE} = \sqrt{\frac{1}{n} \sum_{i=1}^n (y_i - \hat{y}_i)^2}$$

The longer model is off by
16 beats on average, with an RMSE
of 20.

**R squared** compares the squared misses with those of a guesser who always
says the mean of the test patients:

$$R^2 = 1 - \frac{\sum (y_i - \hat{y}_i)^2}{\sum (y_i - \bar{y})^2}$$

On new data it has no floor at zero. The short model scores
-0.025: it does slightly
worse than not looking at the patient at all. The longer one reaches
0.13, which leaves most of
the differences between patients unexplained.

You will also meet **AIC** and **BIC**,
which reward fit and charge for each parameter, BIC more heavily at our sample
size. Lower is better, for models fitted to the same data: here 1943 against 1907 and
1957 against 1927, both in favour of the
longer model.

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

The doctor asks what is missing.

These patients were examined in the 1980s, at one hospital. They had already
been sent for examination because someone suspected heart disease. A screening
model meets a different crowd. Ours also needs results from an exercise test, so
it cannot screen anyone who has not had one.

Among the test patients only 3 are women with heart disease, so we know
next to nothing about the sensitivity for women.

The two mistakes also land on different people. A missed case goes home with a
sick heart and a reassuring piece of paper. A false alarm brings worry and more
tests, some of which carry risks of their own. No score knows this unless
somebody puts it in.

And there is what this folder has already taught us. Suppose we had never found
the reversed label, and had trained and tested on it upside down.

The same area, and the same accuracy of
80%. What that model called the
risk of disease would have been the chance of being healthy, and its marks would
have been just as good. A score compares a model with its labels. It cannot ask
whether the labels are right.

So we do not yet know whether to buy. Ask the salesperson on whom it was tested and how many of them were ill. Ask for the four
cells, not one percentage, and where the threshold sits. Ask whether the test
patients were kept away from the training, and whether anyone has tried it on
patients like ours.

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

## The next brochure

The salesperson listens to the list, promises to come back with the numbers, and packs up.
At the door there is one more brochure. "This one does not need measurements at
all. It reads X-rays."

The doctor looks at you. Our folder has seven columns that somebody measured and wrote
down. A picture has none. What would a machine learn from there, and would anything we
have said today still hold?

The second question is easy. Four cells, a threshold, calibration, an interval: a score
does not care what went into the model. The first one takes a new kind of model, in
[Can It Read a Picture?](/lectures/artificial-intelligence/neural-networks/)[^1]

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which has its own
    column codes.
