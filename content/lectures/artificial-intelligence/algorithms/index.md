---
title: Letting the Machine Try
description: >-
  Can a machine learn who is sick from seven measurements? We let similar
  patients vote, let 500 small question trees argue, put a price on every
  measurement, and then hide the diagnosis to see what the machine finds alone.
date: 2022-04-02T00:00:00.000Z
weight: 50
tags:
  - machine-learning
  - r
math: true
aliases:
  - /lectures/aidv-fkui/07-ml-algo/
  - /lectures/aidv-fkui/07-ml-algo/slide/
  - /note/aidv-fkui/07-ml-algo/
  - /note/aidv-fkui/07-ml-algo/slide/
params:
  kind: lecture
---


The first model you try is right about every patient it has seen. All 212 of
them, sick and well, get the diagnosis that stands in their record.

A senior doctor at your heart clinic, who meets every new patient, wants to know
whether a machine can tell who has heart disease. To find out you have
[303 records](/lectures/artificial-intelligence/introduction/) made at the
Cleveland Clinic in the 1980s.[^1] They cover 302 people, because one is in
twice, and their diagnosis has to be turned the right way round before anything
runs.

The machine may use seven measurements: age, sex, resting blood pressure,
cholesterol, highest heart rate, chest pain on exercise and the dip in the heart
tracing (ECG) during exercise, in millimetres.

## The page the doctor signed

The doctor signed a page
[before the machine started](/lectures/artificial-intelligence/workflow/). It puts 90 patients aside in a drawer, the
**test set**, which this chapter never opens. The machine learns from the other
212, the training patients, and every choice is judged on patients it has not
seen.

The score to beat belongs to the laziest guess there is, which says "no disease"
to everybody. It is wrong for 102 of the
212, or 48%. A machine that gets the diagnoses along with the measurements does
**supervised learning**.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed
heart$disease <- factor(heart$target == 0,
                        labels = c("no", "yes"))
heart <- heart[, c("disease", "age", "sex", "trestbps",
                   "chol", "thalach", "exang", "oldpeak")]
set.seed(2020)
test_rows <- sample(nrow(heart), 90)
train <- heart[-test_rows, ]
test <- heart[test_rows, ]
```

``` r
table(train$disease)
```

     no yes 
    110 102 

{{% /lectures/code %}}

## A perfect score that means nothing

The model with the perfect record only memorises. Given a patient, it finds the
most similar one it has been shown and copies that patient's diagnosis. This is
the **nearest neighbour**, the doctor's habit of thinking back cut down to one
patient.

"Similar" means that their measurements lie a
[small distance](/lectures/artificial-intelligence/mathematics/) apart.
Cholesterol spreads over hundreds of units while exercise pain is just 0 or 1,
so cholesterol would do nearly all the deciding. We therefore count each
measurement in **standard deviations**, the usual distance of a patient from the
average.

It is right every time because the most similar patient to anybody in its memory
is that same person. To see how it does with new patients without
opening the drawer, we let it memorise 150 and ask about the other 62.

{{% lectures/keynumber %}}
35%
<!--slot-->

of the 62 hidden patients got the wrong diagnosis. The same method
made no mistake at all on the patients it had memorised.

{{% /lectures/keynumber %}}

The machine had learnt the 150 patients with all their quirks, as though the
quirks belonged to the disease. This **overfitting** also let a model learn from
[columns of random numbers](/lectures/artificial-intelligence/workflow/).

{{% lectures/code %}}

``` r
library(class)
x <- train[, -1] # the seven measurements
rescale <- function(new, by) {
  scale(new, colMeans(by), apply(by, 2, sd))
}
z <- rescale(x, x)
again <- knn(z, z, train$disease, k = 1)
mean(again == train$disease)
```

    [1] 1

``` r
set.seed(2020)
new <- sample(nrow(train), 62)
known <- x[-new, ]
guess <- knn(rescale(known, known), rescale(x[new, ], known),
             train$disease[-new], k = 1)
mean(guess != train$disease[new])
```

    [1] 0.3548387

{{% /lectures/code %}}

## Ask more than one neighbour

One neighbour may be an odd case. So ask several of the most similar patients and
let them vote. This is **k nearest neighbours**, or kNN, where k stands for the
number of patients asked.

{{% lectures/walkthrough id="1" %}}
What do seven neighbours say about the first hidden patient?
<!--slot-->

1.  The patient is a man aged 47.
    Measure the distance to each of the 150 patients in memory, over all
    seven measurements.

2.  Keep the seven closest, and look up their diagnoses, nearest first.

    not sick, not sick, not sick, sick, not sick, not sick, not sick

3.  Count the votes.

    not sick 6, sick 1

{{% lectures/result %}}

The vote says no disease.
The patient has it.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
near <- rescale(known, known)
here <- rescale(x[new[1], ], known)
away <- sqrt(colSums((t(near) - c(here))^2))
table(train$disease[-new][order(away)[1:7]])
```

     no yes 
      6   1 

``` r
train$disease[new[1]] # the truth
```

    [1] yes
    Levels: no yes

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

One vote on one patient proves little either way, so we count mistakes over many
patients.

## Choosing the number of neighbours

We have to choose the number of neighbours beforehand, and such a setting is a **hyperparameter**.

One hidden group of 62 might be easy or hard by luck. So we use
**cross-validation**. We deal the training patients into ten groups, hide each
group in turn and learn from the other nine, rescaling afresh each time. Then we
deal twenty times and average.

<figure id="fig-k">
<img src="figures/fig-k-1.svg" alt="Line chart. The dashed line for memorised patients starts at zero mistakes for one neighbour, rises quickly and levels off near 22 percent. The solid line for hidden patients starts near 27 percent, stays fairly flat between 22 and 26 percent and is lowest, marked by a dot, at 29 neighbours. The faint single deals wiggle widely around it." loading="lazy">
<figcaption>Figure 1: Mistakes by number of neighbours. The solid line is for hidden patients, averaged over twenty deals (faint), and the dashed line for memorised ones.</figcaption>
</figure>

In <a href="#fig-k" class="quarto-xref">Figure 1</a> the dashed line flatters. The solid line tells what to expect from
strangers, and is lowest at 29 neighbours, with 23% wrong.
The bottom of that line is flat, though, and single deals picked anything from
3 to 55. Since we chose the number by this score, the
score now flatters us a little too.

The rescaling earned its place, since without it the machine is wrong for
38%, and no other number of neighbours closes the gap.

{{% lectures/deeper %}}
Other distances, and other ways to hide patients
<!--slot-->

Rescaling gives every measurement an average of 0 and a standard deviation of 1,
with both numbers learnt from the training patients only.

Strictly, kNN trains nothing: it stores every patient and does all its work when
you ask.

We measured the straight-line, or Euclidean, distance. Manhattan distance adds up
the gaps one measurement at a time, Minkowski distance covers both with one extra
setting, and Hamming distance counts mismatches between categories.

Our cross-validation is called ten-fold, each group being one fold. Its full name
is k-fold, with a k that has nothing to do with neighbours, sorry. Ten is only a
habit. Hiding one patient at a time is **leave-one-out**. Hiding every possible group of \(p\) patients is
leave-\(p\)-out, which soon takes forever.

None of these suit data that arrive over time, because they let the model learn
from next year to predict last year. There, use **rolling validation**: learn
from the past, test on the period just after, move forward, repeat.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cv_error <- function(k, fold, prepare = rescale) {
  guess <- train$disease
  for (f in 1:10) {
    out <- fold == f
    guess[out] <- knn(prepare(x[!out, ], x[!out, ]),
                      prepare(x[out, ], x[!out, ]),
                      train$disease[!out], k = k)
  }
  mean(guess != train$disease)
}
```

``` r
set.seed(1)
split_once <- function() {
  sample(rep(1:10, length.out = nrow(train)))
}
folds <- replicate(20, split_once())
ks <- seq(1, 61, by = 2)
errors <- apply(folds, 2, function(fold) {
  sapply(ks, cv_error, fold = fold)
})
best_k <- ks[which.min(rowMeans(errors))]
best_k
```

    [1] 29

``` r
range(ks[apply(errors, 2, which.min)])
```

    [1]  3 55

``` r
library(ggplot2)
seen <- sapply(ks, function(k) {
  mean(knn(z, z, train$disease, k = k) != train$disease)
})
curve <- data.frame(
  k = ks, error = c(rowMeans(errors), seen),
  on = rep(c("hidden patients", "memorised patients"),
           each = length(ks)))
ggplot(curve, aes(k, error)) +
  geom_line(aes(y = c(errors), group = rep(1:20, each = 31)),
            data.frame(k = rep(ks, 20)), colour = "grey80") +
  geom_line(aes(colour = on, linetype = on), linewidth = 1) +
  annotate("point", x = best_k, y = min(rowMeans(errors)),
           size = 3.5, colour = "#0f7981") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(labels = function(v) paste0(100 * v, "%")) +
  labs(x = "Number of neighbours asked", y = "Diagnosed wrongly",
       colour = NULL, linetype = NULL)
```

``` r
raw <- function(new, by) new # leave the units as they are
mean(apply(folds, 2, cv_error, k = best_k, prepare = raw))
```

    [1] 0.3768868

{{% /lectures/code %}}

## Asking questions instead

At the bedside the doctor asks questions, one after another, and a
**decision tree** does the same. It finds the
yes-or-no question that best separates sick from healthy, then asks again inside
each answer.

To compare questions, the tree needs to measure how **mixed** a group is. Draw a
patient from the group, put them back and draw again. In a group with nobody sick
the two diagnoses never differ, and in a half-and-half group they differ every
other time. The chance that they differ is the measure.

{{% lectures/walkthrough id="2" %}}
Is a deep dip in the ECG a good first question?
<!--slot-->

1.  Before any question, 102 of the 212 patients are sick.

    two draws differ 50 times in 100

2.  Ask: is the dip 1.85 mm or more? Yes for 47 patients, of whom
    41 are sick.

    they differ 22 times in 100

3.  No for 165 patients, of whom 61 are sick.

    they differ 47 times in 100

4.  Average the two, giving every patient the same weight.

    (47 × 22 +
    165 × 47) / 212 = 41

{{% lectures/result %}}

Mixing falls from 50 to 41 in 100, more than with any other
first question.

{{% /lectures/result %}}
{{% lectures/formula %}}

If a share \(p\) of a group is sick, two draws differ with probability

$$2p(1-p)$$

It is zero for a group that is all one kind and largest at half and half. The
usual name is the Gini impurity.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
mixed <- function(sick) {
  2 * mean(sick) * (1 - mean(sick)) * length(sick)
}
best_cut <- function(column, d) {
  v <- sort(unique(d[[column]]))
  cuts <- (head(v, -1) + tail(v, -1)) / 2
  left <- sapply(cuts, function(cut) {
    low <- d[[column]] < cut
    mixed(d$disease[low] == "yes") +
      mixed(d$disease[!low] == "yes")
  })
  data.frame(column, cut = cuts[which.min(left)],
             mixture = min(left) / nrow(d))
}
do.call(rbind, lapply(names(x), best_cut, d = train))
```

        column    cut   mixture
    1      age  54.50 0.4410487
    2      sex   0.50 0.4752814
    3 trestbps 158.00 0.4762692
    4     chol 273.50 0.4785320
    5  thalach 150.50 0.4286658
    6    exang   0.50 0.4125255
    7  oldpeak   1.85 0.4120993

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The machine tries every measurement at every cut. The dip wins only just, and
with a few different patients pain on exercise would come first. Below 1.85 mm the search
starts again, and there pain on exercise is best.

<figure id="fig-tree">
<img src="figures/fig-tree-1.svg" alt="A dot for each patient, by ECG dip from left to right and pain on exercise, no below and yes above. A vertical line at 1.85 mm cuts off a right-hand region where 41 of 47 are sick. A horizontal line divides the left region into patients with pain, where 30 of 46 are sick, and without pain, where 31 of 119 are sick." loading="lazy">
<figcaption>Figure 2: Two questions on the training patients. A dip of 1.85 mm or more? If not, pain on exercise?</figcaption>
</figure>

A new patient gets the majority verdict where they land: in <a href="#fig-tree" class="quarto-xref">Figure 2</a>, sick with a
deep dip or with pain, otherwise not. A tree is easy to explain at the bedside. It
is also unsteady, and if you let it keep asking, it memorises.

{{% lectures/code %}}

``` r
low <- subset(train, oldpeak < 1.85)
do.call(rbind, lapply(names(x), best_cut, d = low))
```

        column    cut   mixture
    1      age  56.50 0.4261748
    2      sex   0.50 0.4350302
    3 trestbps 158.00 0.4373081
    4     chol 272.00 0.4335690
    5  thalach 169.50 0.4241414
    6    exang   0.50 0.4043534
    7  oldpeak   0.75 0.4390460

``` r
leaf <- with(train, ifelse(oldpeak >= 1.85, "deep dip",
                    ifelse(exang == 1, "pain", "neither")))
table(leaf, disease = train$disease)
```

              disease
    leaf       no yes
      deep dip  6  41
      neither  88  31
      pain     16  30

``` r
set.seed(1)
groups <- table(leaf, train$disease)[c("deep dip", "pain",
                                       "neither"), ]
tally <- sprintf("%d of %d sick", groups[, "yes"],
                 rowSums(groups))
ggplot(train, aes(oldpeak, exang)) +
  geom_jitter(aes(colour = disease, shape = disease),
              height = 0.2, width = 0.05, size = 2) +
  geom_vline(xintercept = 1.85) +
  annotate("segment", x = -0.1, xend = 1.85,
           y = 0.5, yend = 0.5) +
  annotate("text", x = c(4.1, 0.8, 0.8), y = c(0.5, 1.4, -0.4),
           label = tally, fontface = "bold") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      labels = c("no disease", "disease")) +
  scale_shape_discrete(labels = c("no disease", "disease")) +
  scale_y_continuous(breaks = 0:1, labels = c("no", "yes"),
                     limits = c(-0.5, 1.5)) +
  labs(x = "ECG dip (mm)", y = "Pain on exercise",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Five hundred trees that disagree

A **random forest** turns that unsteadiness to use. Think of 500 junior doctors,
each trained on a slightly different set of patients, who then vote. Each tree
draws 212 patients at random, one by one and putting each back, so that some come
twice and others not at all. At every question it may pick from only two randomly
chosen measurements.

The most popular first question opens only 127 of the 500
trees, and averaging their opinions is steadier than trusting one.

Each tree's draw misses about a third of the patients, so every patient can be
judged by the trees that never saw them. This free test on strangers is called
**out of bag**, and by it the forest is wrong for 25%. On the
patients it learnt from, it makes
no mistake at all.

A forest can also report which measurements it leaned on. One common score for
this rates a column of made-up random numbers above exercise pain.

{{% lectures/deeper %}}
Inside the forest: what it leaned on, its dials, and numbers
<!--slot-->

**What it leaned on.** A forest can report how much it used each measurement. To
see whether to believe it, we slip in a column of pure random numbers, made up on
the spot.

The first score adds up how much each measurement reduced the mixing. The second
shuffles one measurement among the patients a tree never saw, and records how
much accuracy is lost.

<figure id="fig-importance">
<img src="figures/fig-importance-1.svg" alt="Two dot charts, one above the other. In the upper one, mixing removed, random noise scores higher than sex, exercise pain and blood pressure. In the lower one, accuracy lost when shuffled, noise sits at about zero with cholesterol, and the ECG dip is clearly first." loading="lazy">
<figcaption>Figure 3: Two scores of importance, with made-up random noise (triangle) added to the seven measurements.</figcaption>
</figure>

According to the upper panel of <a href="#fig-importance" class="quarto-xref">Figure 3</a>, random noise matters more than
sex or exercise pain. A measurement with many different values offers many places
to cut, and some cut always looks useful by chance. Shuffling is not fooled so
easily. Even so, importance has limits. Related measurements share the credit. It
does not say in which direction a measurement acts. And it describes what this
model used, not what causes disease.

**Its dials.** You can set the number of trees, the number of measurements tried
at each question (`mtry` in the code), and how small a group may get before the
questions stop. More trees do no harm beyond the waiting. For the second dial, we
ask the out-of-bag error, averaged over ten forests.

Here, trying fewer does better. With all seven, the trees grow more alike, and
averaging them helps less. We stay with the usual setting, two, though one does a
little better here.

**Its mistakes, by kind.** Of the 110 patients
without disease the forest calls 22 sick, and of
the 102 with disease it misses
31. To a patient these two kinds of mistake are
very different.

**A number instead of a vote.** For a number, such as the highest heart rate, the
same machines take an average where they took a vote. The nearest neighbours are
averaged, and so are the trees.

The forest misses by about 20 beats a minute, against
23 for guessing the average every time, which is a real
but modest gain. Neither method can predict beyond the values it has seen.

{{% lectures/code %}}

``` r
set.seed(1)
noisy <- cbind(train, noise = rnorm(nrow(train)))
suspect <- randomForest(disease ~ ., noisy, importance = TRUE)
by_gini <- importance(suspect, type = 2)[, 1]
by_shuffle <- importance(suspect, type = 1, scale = FALSE)[, 1]
```

``` r
plain <- c(age = "Age", sex = "Sex", trestbps = "Blood pressure",
           chol = "Cholesterol", thalach = "Heart rate",
           exang = "Exercise pain", oldpeak = "ECG dip",
           noise = "Random noise")
order_by <- plain[names(sort(by_shuffle))]
panels <- c("Mixing removed",
            "Accuracy lost if shuffled (points)")
scores <- data.frame(
  column = factor(rep(plain[names(by_gini)], 2), order_by),
  score = c(by_gini, 100 * by_shuffle),
  measure = factor(rep(panels, each = length(by_gini)), panels))
ggplot(scores, aes(score, column)) +
  geom_point(aes(shape = column == "Random noise"), size = 3,
             show.legend = FALSE) +
  facet_wrap(~ measure, ncol = 1, scales = "free_x") +
  labs(x = NULL, y = NULL)
```

``` r
sapply(c(one = 1, two = 2, four = 4, all = 7), function(m) {
  mean(sapply(1:10, function(seed) {
    set.seed(seed)
    randomForest(disease ~ ., train, mtry = m)$err.rate[500, 1]
  }))
})
```

          one       two      four       all 
    0.2250000 0.2481132 0.2773585 0.2891509 

``` r
set.seed(1)
rate <- randomForest(thalach ~ age + sex + trestbps + chol +
                       exang + oldpeak, data = train)
sqrt(rate$mse[500]) # typical miss, out of bag
```

    [1] 19.71842

``` r
sd(train$thalach)   # typical miss if we guess the mean
```

    [1] 23.39156

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(randomForest)
set.seed(1)
forest <- randomForest(disease ~ ., data = train)
first <- sapply(1:500, function(i) {
  as.character(getTree(forest, i, labelVar = TRUE)$`split var`[1])
})
table(first)
```

    first
         age     chol    exang  oldpeak      sex  thalach trestbps 
          67       24      114      127       22      105       41 

``` r
forest
```

    Call:
     randomForest(formula = disease ~ ., data = train) 
                   Type of random forest: classification
                         Number of trees: 500
    No. of variables tried at each split: 2

            OOB estimate of  error rate: 25%
    Confusion matrix:
        no yes class.error
    no  88  22   0.2000000
    yes 31  71   0.3039216

{{% lectures/then %}}
Inside the forest: what it leaned on, its dials, and numbers
{{% /lectures/then %}}
{{% /lectures/code %}}

## Too many columns

Perhaps measurements matter in pairs, such as pain on exercise *at a certain
age*. If we multiply every pair as well, 7 measurements become 28. We hand them to
[logistic regression](/lectures/biostatistics/glm/), which gives each one a
weight and turns the weighted sum into a chance of disease.

It is then wrong for 17% of the
patients it saw and 26% of hidden ones,
because with so many weights it has room to chase noise.

The cure is to charge for the weights, as an airline charges for every kilo. You
leave at home what is not worth its price, and pack the rest lightly. This is
**regularisation**, and one way of charging, the **lasso**, pushes many weights
to exactly zero.

To set the price, cross-validation tries many, and we take the highest that does
about as well as the best. The lasso then keeps 7 of 28,
which are six measurements and one pair, age with heart rate. Cholesterol stays
at home. On
hidden patients it is wrong for about 22%, which flatters a little,
since the same patients chose the price.

<figure id="fig-paths">
<img src="figures/fig-paths-1.svg" alt="Twenty-eight lines start at zero on the left, where the price is high, and spread apart as it falls. The ECG dip, exercise pain and, with a negative weight, heart rate leave zero first and are among the seven coloured lines. The other coloured lines are age, sex, blood pressure and age times heart rate. All grey lines are still at zero at the chosen price." loading="lazy">
<figcaption>Figure 4: The lasso’s weights. Coloured lines are kept at the chosen price (dashed line), grey ones are still zero there.</figcaption>
</figure>

In <a href="#fig-paths" class="quarto-xref">Figure 4</a> a high price silences everything, and as it falls the measurements
join one by one. A dropped measurement is not proved useless, since of two similar ones
the lasso may keep either.

{{% lectures/deeper %}}
The price written out: ridge, lasso and elastic net
<!--slot-->

A weight is a **coefficient**. Instead of only fitting the data as well as
possible, a regularised model makes the following as small as it can.

$$\text{misfit} + \lambda \sum_j \left( \alpha |\beta_j| + \frac{1 - \alpha}{2} \beta_j^2 \right)$$

The \(\beta_j\) are the coefficients and \(\lambda\) is the price. With
\(\alpha = 0\) we charge for squares, called **ridge**, which shrinks all
coefficients but removes none: here it keeps all 28. With \(\alpha = 1\) we
charge for absolute sizes, the **lasso**. In between lies the **elastic net**.

The package `glmnet` fits them all, and `cv.glmnet` picks \(\lambda\) by
cross-validation. We took `lambda.1se`, the strongest penalty whose error is
within one standard error of the best, in other words within the noise. It is a
simpler model that is about as good.

To save lines, the columns here were rescaled once, using all training patients.
For plain logistic regression this changes no prediction. For the penalised fits
it lets each hidden group into the means and spreads, a small leak.

{{% /lectures/deeper %}}

An older way to separate the sick from the healthy uses bell curves.

{{% lectures/deeper %}}
Boundaries from bell curves
<!--slot-->

**Discriminant analysis** imagines each group as a cloud with a bell shape in
many dimensions, and draws the boundary where one cloud becomes more likely than
the other. **LDA** (linear) assumes that both clouds have the same spread and
correlations, which gives a straight boundary. **QDA** (quadratic) lets them
differ, which gives a curved one.

The bell shape is plainly false here: sex and exercise pain only take 0 and 1,
and the ECG dip is skewed. Equal spread fails too, with a standard deviation of
the dip of 0.74 mm in patients
without disease against
1.32 mm in the sick. Both
methods still run.

Judged by leave-one-out, LDA is wrong for
24%
and QDA for
25%.
They classify reasonably anyway. Do not trust their stated probabilities.

{{% lectures/code %}}

``` r
library(MASS)
mean(lda(disease ~ ., train, CV = TRUE)$class != train$disease)
```

    [1] 0.2358491

``` r
mean(qda(disease ~ ., train, CV = TRUE)$class != train$disease)
```

    [1] 0.254717

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
X <- model.matrix(~ .^2, as.data.frame(z))[, -1]
sick <- train$disease == "yes"
full <- glm(sick ~ X, family = binomial)
mean((fitted(full) > 0.5) != sick)
```

    [1] 0.1698113

``` r
missed <- sapply(1:10, function(f) {
  out <- folds[, 1] == f
  b <- coef(glm(sick[!out] ~ X[!out, ], family = binomial))
  sum((cbind(1, X[out, ]) %*% b > 0) != sick[out])
})
sum(missed) / nrow(train)
```

    [1] 0.259434

``` r
library(glmnet)
tune <- function(a) {
  cv.glmnet(X, train$disease, family = "binomial",
            alpha = a, foldid = folds[, 1])
}
fits <- lapply(c(ridge = 0, elastic = 0.5, lasso = 1), tune)
sapply(fits, function(f) unname(f$nzero[f$index["1se", ]]))
```

      ridge elastic   lasso 
         28       7       7 

``` r
kept <- coef(fits$lasso, s = "lambda.1se")[, 1]
data.frame(coefficient = round(kept[kept != 0], 2))
```

                coefficient
    (Intercept)       -0.01
    age                0.07
    sex                0.22
    trestbps           0.15
    thalach           -0.30
    exang              0.38
    oldpeak            0.52
    age:thalach        0.14

``` r
wrong <- cv.glmnet(X, train$disease, family = "binomial",
                   foldid = folds[, 1], type.measure = "class")
wrong$cvm[fits$lasso$index["1se", ]]
```

    [1] 0.2216981

``` r
path <- fits$lasso$glmnet.fit
paths <- data.frame(term = rownames(path$beta),
                    penalty = rep(path$lambda, each = 28),
                    beta = as.vector(as.matrix(path$beta)))
paths <- subset(paths, penalty > 0.008)
paths$kept <- paths$term %in% names(kept)[kept != 0]
ends <- subset(paths, penalty == min(penalty) & kept)
ends <- ends[order(ends$beta), ]
gap <- 0.09 * seq_len(nrow(ends)) # keep the labels apart
ends$at <- cummax(ends$beta - gap) + gap
plain <- c(age = "age", sex = "sex", trestbps = "blood pressure",
           thalach = "heart rate", exang = "exercise pain",
           oldpeak = "ECG dip",
           "age:thalach" = "age \u00d7 heart rate")
ggplot(paths, aes(penalty, beta, group = term)) +
  geom_line(aes(colour = kept, linewidth = kept),
            show.legend = FALSE) +
  geom_vline(xintercept = fits$lasso$lambda.1se,
             linetype = "dashed") +
  geom_text(aes(y = at, label = plain[term]), ends,
            hjust = -0.05) +
  annotate("text", x = fits$lasso$lambda.1se, y = -0.62,
           label = "chosen price", hjust = -0.08) +
  scale_x_continuous(transform = c("log10", "reverse"),
                     breaks = c(0.2, 0.01),
                     labels = c("high price", "low price"),
                     expand = expansion(c(0.02, 0.5))) +
  scale_colour_manual(values = c("grey75", "#0f7981")) +
  scale_linewidth_manual(values = c(0.4, 0.9)) +
  labs(x = NULL, y = "Weight in the model")
```

{{% lectures/then %}}
Boundaries from bell curves
{{% /lectures/then %}}
{{% /lectures/code %}}

## Now hide the diagnosis

Suppose nobody had written down who was sick. Finding groups with no answer sheet
is **unsupervised learning**. **k-means** works like two meeting points in a
crowded square. Everyone walks to the nearer one, each point moves to the middle
of its crowd, and everyone chooses again, until nobody switches. Our square has
seven directions, one for each measurement.

{{% lectures/table %}}
<div class="table-scroll">

| Found by machine | No disease | Disease |
|:-----------------|-----------:|--------:|
| Group 1          |         86 |      30 |
| Group 2          |         24 |      72 |

</div>
<!--slot-->
Two groups made without the diagnosis, then compared with it.
{{% /lectures/table %}}

The group numbers mean nothing, so we match them the best way, group 2 as
"sick". Then 158 of 212 agree with the diagnosis. That is far
from perfect, and far better than the 110 of the lazy
guess, from a method that never saw an answer.

Other ways of grouping give other answers. One agrees with the diagnosis less
often, another puts all but two patients in a single group, and a third merely
sorts people by sex and exercise pain.

{{% lectures/deeper %}}
Other ways to find groups
<!--slot-->

**Hierarchical clustering** starts with every patient alone and keeps merging the
two closest groups until one remains. That gives a tree you can cut anywhere. But
"closest groups" can be defined in several ways, called linkage.

Ward's linkage agrees with the diagnosis for only
140 patients. Complete linkage, on
the same data, puts 210 patients in one group and
2 in the other.

**Density-based clustering** (`dbscan`) looks for crowded regions separated by
emptier ones, and may leave loners out as noise, in a group numbered 0. You set
how near is near (`eps`) and how many make a crowd (`minPts`).

It found three crowds: women without exercise pain, men without it, and men with
it. Every woman with pain, and a few others, became noise. It has rediscovered
our two yes-or-no measurements. After rescaling, the two values of each stand
about two standard deviations apart, a gap wider than `eps`. The crowds differ in
how many are sick, but only because sex and pain are tied to the diagnosis. With
`eps` at 2.2 the gaps close, and the number of crowds drops to
1.

A random forest can cluster too, by counting how often two patients land in the
same end group of a tree.

{{% lectures/code %}}

``` r
ward <- cutree(hclust(dist(z), "ward.D2"), k = 2)
table(ward, train$disease)
```

        
    ward no yes
       1 57  87
       2 53  15

``` r
complete <- cutree(hclust(dist(z), "complete"), k = 2)
table(complete)
```

    complete
      1   2 
    210   2 

``` r
library(dbscan)
dense <- dbscan(z, eps = 1.8, minPts = 5)
table(group = dense$cluster,
      paste0("sex", x$sex, " pain", x$exang))
```

         
    group sex0 pain0 sex0 pain1 sex1 pain0 sex1 pain1
        0          6         17          3          7
        1         43          0          0          0
        2          0          0         89          0
        3          0          0          0         47

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
means <- kmeans(z, centers = 2, nstart = 25)
table(group = means$cluster, disease = train$disease)
```

         disease
    group no yes
        1 86  30
        2 24  72

{{% lectures/then %}}
Other ways to find groups
{{% /lectures/then %}}
{{% /lectures/code %}}

## It always finds something

To see what k-means does when there are no groups at all, we scatter
212 artificial points at random and ask it for two groups anyway.

<figure id="fig-noise">
<img src="figures/fig-noise-1.svg" alt="A square evenly filled with random dots. k-means has coloured one half as one group and the other half as another, with a straight border through the middle." loading="lazy">
<figcaption>Figure 5: Artificial points scattered at random, split by k-means into two groups.</figcaption>
</figure>

The two halves in <a href="#fig-noise" class="quarto-xref">Figure 5</a> look convincing, and there is nothing behind them.
A clustering method returns groups whether or not there are any, so whether they
exist has to be checked separately.

{{% lectures/code %}}

``` r
set.seed(1)
nothing <- matrix(runif(2 * nrow(train)), ncol = 2)
found <- factor(kmeans(nothing, 2, nstart = 25)$cluster)
ggplot(data.frame(nothing), aes(X1, X2)) +
  geom_point(aes(colour = found, shape = found), size = 2) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  coord_equal() +
  labs(x = NULL, y = NULL, colour = "Group", shape = "Group") +
  theme(axis.text = element_blank())
```

{{% /lectures/code %}}

## Seven dimensions on a flat page

A statue cannot be printed on a page, so we photograph it from the angle that
shows the most. **Principal component analysis** (PCA) does this with seven
measurements. The direction in which the patients differ most becomes a first new
axis, and the widest one left, at right angles, the second.

<figure id="fig-pca">
<img src="figures/fig-pca-1.svg" alt="Scatter plot of the patients on the two new axes. Diseased patients lie mostly to the right and the others mostly to the left, with a broad overlap in the middle." loading="lazy">
<figcaption>Figure 6: Training patients on the two new axes, marked by the diagnosis that PCA never saw.</figcaption>
</figure>

The sick tend to the right in <a href="#fig-pca" class="quarto-xref">Figure 6</a>, with much overlap. PCA looks for spread
and knows nothing of disease, so its axes need not point towards the sick. The two axes also hold only
48% of the variation between
patients, so the page hides the rest.

{{% lectures/deeper %}}
What an axis is made of, and two relatives of PCA
<!--slot-->

Each axis is a weighted mix of the measurements. The first runs towards older
age, higher blood pressure, a lower peak heart rate, exercise pain and a deeper
dip.

**Independent component analysis** unmixes overlapping signals, like voices at a
party. **Factor analysis** explains many measurements by a few hidden traits.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
pca <- prcomp(x, scale. = TRUE)
round(summary(pca)$importance[2:3, 1:4], 2)
```

                           PC1  PC2  PC3  PC4
    Proportion of Variance 0.3 0.18 0.14 0.12
    Cumulative Proportion  0.3 0.48 0.62 0.74

``` r
round(pca$rotation[, 1:2], 2)
```

               PC1   PC2
    age       0.47 -0.23
    sex       0.00  0.64
    trestbps  0.31 -0.25
    chol      0.17 -0.56
    thalach  -0.51 -0.24
    exang     0.43  0.32
    oldpeak   0.45  0.05

``` r
places <- data.frame(pca$x, disease = train$disease)
ggplot(places, aes(PC1, PC2)) +
  geom_point(aes(colour = disease, shape = disease), size = 2) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      labels = c("no disease", "disease")) +
  scale_shape_discrete(labels = c("no disease", "disease")) +
  labs(x = "First new axis", y = "Second new axis",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## The scores so far

The machine has learnt something about who is sick.

{{% lectures/table %}}
<div class="table-scroll">

| Method        | Diagnosed wrongly |
|:--------------|------------------:|
| Lazy guess    |               48% |
| One neighbour |               35% |
| 29 neighbours |               23% |
| Random forest |               25% |
| Lasso         |               22% |

</div>
<!--slot-->
Every method beats the lazy guess. Each was checked a little differently, so a point or two decides nothing.
{{% /lectures/table %}}

Without the diagnosis it also finds groups, some related to disease and some not.

{{% lectures/takeaway %}}

The method that was right about every patient it had memorised was wrong for
35% of new ones. Asked for 29 neighbours instead of one, it
was wrong for 23%.

{{% /lectures/takeaway %}}

"So which one do I use?" asks the doctor. "And when it says sick, how often is it
right?"

You cannot tell yet. The table counts every mistake alike, although
sending a sick person home is far worse than alarming a healthy one. It comes
from one clinic, long ago. The 90 patients in the drawer have still not been
seen, and nothing here is ready to tell a patient anything.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.
