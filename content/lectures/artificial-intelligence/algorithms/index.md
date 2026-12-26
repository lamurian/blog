---
title: Letting the Machine Try
description: >-
  Can a machine learn who is sick from seven measurements? We let neighbours
  vote, grow a forest of trees that disagree, shrink a crowd of coefficients,
  and then hide the diagnosis to see what the machine finds on its own.
date: 2020-10-23T00:00:00.000Z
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


The doctor has been reading about machines that recognise faces and beat people
at board games. The folder of 303 heart patients is still on your desk.

"Seven measurements," the doctor says. "Age, sex, blood pressure, cholesterol,
highest heart rate, chest pain on exercise, and the dip in the ECG. Can a machine
learn from those who is sick?"

## The plan is on the wall

What would count was settled [before the machine started](/lectures/artificial-intelligence/workflow/).
The question: from these seven measurements, does a patient have heart
disease?[^1] Ninety patients are locked in a drawer as the test set, and nothing in
this chapter will look at them. All learning and choosing happens on the others, and
every choice is judged on patients the machine has not seen.

The lazy guess to beat says "no disease" to everybody:

It is right for 110 of 212 patients, about
52%.

First we hand the machine the measurements together with the right answers, which is
supervised learning. Later we take the answers away.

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

The simplest learner memorises. Faced with a patient, it finds the most similar
one it has seen and copies the diagnosis. This is the **nearest neighbour**.

"Similar" means a small distance, as when
[a machine first looked at a patient](/lectures/artificial-intelligence/mathematics/). But
cholesterol spreads over hundreds of units, while exercise pain is 0 or 1. Left
alone, cholesterol would decide who is similar. So we give every column a mean of
0 and a standard deviation of 1, using numbers learnt from the training patients
only.

Every single patient correct. Do not tell the doctor yet. Each patient's nearest
neighbour was that very patient.

To imitate new patients without opening the drawer, hide some training patients
from the machine. Let it memorise 150 and ask it about the other 62.

The error climbs from zero to 35%.
The machine had learnt the patients, quirks and all, as if they were the disease. It
is the same overfitting that let a model learn from columns of noise. Memory is all this
one has.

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

One neighbour may be an odd case. So ask the \(k\) most similar patients and let
them vote. This is **k nearest neighbours**, or kNN. Here are the seven
neighbours of the first patient we hid:

The majority says no. The patient has the disease. A vote of neighbours can be
wrong, so we count mistakes over many patients. There is no training in any real sense: kNN stores every
patient and does all its work when you ask. We measured straight-line
(Euclidean) distance. Manhattan distance adds up the gaps column by column,
Minkowski distance covers both with one extra setting, and Hamming distance
counts mismatches between categories.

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

## How many neighbours?

The machine cannot learn \(k\) the way it learns from patients. We choose it
beforehand. Such a setting is a **hyperparameter**.

One group of 62 hidden patients would give an answer that depends on who is in it, so
we use the ten-fold cross-validation from the plan. (Its full name is k-fold, with
another <span class="lc-nowrap">\(k\),</span> sorry.) The scaling is learnt afresh inside each fold, or the hidden
patients would leak into it.

One division into ten parts is still a matter of luck, so we draw twenty of them
and average.

<figure id="fig-k">
<img src="figures/fig-k-1.svg" alt="Line chart. The dashed training error starts at zero for one neighbour, rises quickly and levels off near 0.22. The solid cross-validation error starts near 0.27, stays fairly flat around 0.22 to 0.26 and is lowest near 29 neighbours. The faint single divisions wiggle widely around it." loading="lazy">
<figcaption>Figure 1: Error against the number of neighbours. Solid: cross-validation, averaged over twenty divisions (each faint line is one). Dashed: error on the patients the machine learnt from.</figcaption>
</figure>

The dashed line in <a href="#fig-k" class="quarto-xref">Figure 1</a> is the flatterer: perfect at <span class="lc-nowrap">\(k = 1\).</span> The solid line
tells what to expect from strangers. Too few neighbours follow every quirk. Very
many would drown the neighbourhood in the whole clinic. The lowest average is at
<span class="lc-nowrap">\(k = 29\),</span> with 23% wrong. But the
valley is flat, and single divisions picked anything from
3 to
55. And because we *chose* \(k\) by this
number, it now flatters us a little too.

Was the scaling worth it?

Without it, 38%
wrong, against 23% with it and
48% for the lazy guess. Letting the
unscaled columns choose their own \(k\) does not close the gap.

Ten folds is a habit, not a law. Hiding one patient at a time is
**leave-one-out**; hiding every possible group of \(p\) is leave-\(p\)-out, which
soon takes forever. None of these suit data that arrive in time, because they let
the model learn from next year to predict last year. There, use **rolling
validation**: learn from the past, test on the period just after, move forward,
repeat.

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
curve <- data.frame(k = ks, error = c(rowMeans(errors), seen),
                    on = rep(c("new patients", "seen patients"),
                             each = length(ks)))
ggplot(curve, aes(k, error)) +
  geom_line(aes(y = c(errors), group = rep(1:20, each = 31)),
            data.frame(k = rep(ks, 20)), colour = "grey80") +
  geom_line(aes(colour = on, linetype = on), linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Neighbours (k)", y = "Share wrong", colour = NULL,
       linetype = NULL)
```

``` r
raw <- function(new, by) new # leave the units as they are
mean(apply(folds, 2, cv_error, k = best_k, prepare = raw))
```

    [1] 0.3768868

{{% /lectures/code %}}

## Asking questions instead

A doctor does not measure distances between patients. A doctor asks questions. A
**decision tree** does the same: it finds the yes-or-no question that best
separates sick from healthy, then repeats inside each answer.

"Best" needs a score. If a share \(p\) of a group is sick, \(2p(1-p)\) says how
mixed it is: zero for a pure group, largest at half and half. For every column we
try every cut and keep the one that leaves the least mixture.

The winner is `oldpeak`, the ECG dip, cut at 1.85 mm. `exang` comes so close that
a few different patients would swap them. Now repeat among those below the cut:

Here exercise pain asks the best question. Two questions give three groups:

Drawn on the data, the two questions look like this.

<figure id="fig-tree">
<img src="figures/fig-tree-1.svg" alt="Dots of training patients by ECG dip and exercise pain. A vertical line at 1.85 mm cuts off a right-hand region that is mostly diseased. A horizontal line divides the left region into patients without pain, mostly healthy, and with pain, mostly diseased." loading="lazy">
<figcaption>Figure 2: Two questions drawn on the data. First: is the ECG dip 1.85 mm or more? If not: was there pain on exercise?</figcaption>
</figure>

In <a href="#fig-tree" class="quarto-xref">Figure 2</a>, 41 of the
47 patients with a deep dip are sick, and so are
30 of the 46
with pain only. Of the 119 with neither, just
31 are. A tree is easy to explain at the bedside. It is also
unsteady, and if you let it keep asking, it memorises like our nearest neighbour.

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
ggplot(train, aes(oldpeak, exang)) +
  geom_jitter(aes(colour = disease, shape = disease),
              height = 0.2, width = 0.05, size = 2) +
  geom_vline(xintercept = 1.85) +
  annotate("segment", x = -0.1, xend = 1.85,
           y = 0.5, yend = 0.5) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(breaks = 0:1, labels = c("no", "yes")) +
  labs(x = "ECG dip, oldpeak (mm)", y = "Pain on exercise")
```

{{% /lectures/code %}}

## Five hundred trees that disagree

A **random forest** turns the unsteadiness to use. It grows many trees, each on a
random resample of the patients (drawn with replacement, so some appear twice and
others not at all), and at every question it lets the tree consider
only a few randomly drawn columns. Then the trees vote.

The trees cannot even agree on the first question, partly because each may look
at only two columns there. Averaging many differing opinions is steadier than
trusting one.

The next chapter explains the confusion matrix printed there. Look
at the error labelled OOB, for **out of bag**. Each tree's resample misses
about a third of the patients, so every patient can be judged by the trees that
never saw them. It is a test on new patients that comes for free:
25% wrong. On the patients it learnt
from, the same forest makes
0% errors. We know
what to think of that.

The forest's own dials are the number of trees, the number of columns tried at
each question (`mtry`), and how small a group may get before the questions stop.
More trees do no harm beyond the waiting. For `mtry`, we ask the OOB error:

Here, trying fewer columns does better. With all seven, the trees grow more
alike, and averaging them helps less. We stay with the default, two, though one
does a little better here.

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

{{% /lectures/code %}}

## Which measurements matter?

A forest can report how much it leaned on each column. To see whether to believe
it, we slip in a column of pure random numbers.

The first measure adds up how much each column reduced the mixture. The second
shuffles a column among the out-of-bag patients and records how much accuracy is
lost.

<figure id="fig-importance">
<img src="figures/fig-importance-1.svg" alt="Two dot charts. In the left one, mixture removed, the noise column scores higher than sex, exercise pain and blood pressure. In the right one, accuracy lost when shuffled, noise sits at about zero with cholesterol, and the ECG dip is clearly first." loading="lazy">
<figcaption>Figure 3: Two measures of importance, with a column of random noise (triangle) added to the seven measurements.</figcaption>
</figure>

According to the left panel of <a href="#fig-importance" class="quarto-xref">Figure 3</a>, random noise matters more than
sex or exercise pain. A column with many different values offers many places to
cut, and some cut always looks useful by chance. Shuffling is not fooled so
easily. Even so, importance has limits. Correlated columns share the credit. It
does not say in which direction a column acts. And it describes what this model
used, not what causes disease.

{{% lectures/code %}}

``` r
set.seed(1)
noisy <- cbind(train, noise = rnorm(nrow(train)))
suspect <- randomForest(disease ~ ., noisy, importance = TRUE)
by_gini <- importance(suspect, type = 2)[, 1]
by_shuffle <- importance(suspect, type = 1, scale = FALSE)[, 1]
```

``` r
order_by <- names(sort(by_shuffle))
panels <- c("Mixture removed", "Accuracy lost if shuffled")
scores <- data.frame(
  column = factor(rep(names(by_gini), 2), levels = order_by),
  score = c(by_gini, by_shuffle),
  measure = factor(rep(panels, each = length(by_gini)), panels))
ggplot(scores, aes(score, column)) +
  geom_point(aes(shape = column == "noise"), size = 3,
             show.legend = FALSE) +
  facet_wrap(~ measure, scales = "free_x") +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## A number instead of a vote

For a number, such as the highest heart rate, the same machines take an
**average** where they took a vote. kNN averages its neighbours; a forest
averages its trees.

The forest misses by about 20 beats per minute,
against 23 for guessing the average every time. A real
gain, and a modest one. Neither method can predict beyond the values it has seen.

{{% lectures/code %}}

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

## Too many columns

What if measurements matter in pairs, such as pain on exercise *at a certain
age*? Adding the product of every pair turns 7 columns into 28. We first try the
logistic regression from
[predicting yes or no](/lectures/biostatistics/glm/):

It looks good on the patients it saw and much worse on the others. With 29
numbers to estimate from 212 patients, it has room to chase noise. (To
save lines, the columns here were scaled once, using all training patients. For
plain logistic regression this changes no prediction. For the penalised fits
below it lets each hidden part into the means and spreads, a small leak.)

**Regularisation** charges the model for large coefficients. Instead of only
fitting the data as well as possible, it minimises

$$\text{misfit} + \lambda \sum_j \left( \alpha |\beta_j| + \frac{1 - \alpha}{2} \beta_j^2 \right)$$

The \(\beta_j\) are the coefficients and \(\lambda\) is the price. With
\(\alpha = 0\) we charge for squares, called **ridge**, which shrinks all
coefficients but removes none. With \(\alpha = 1\) we charge for absolute sizes,
the **lasso**, which pushes many to exactly zero. In between lies the **elastic
net**. The package `glmnet` fits them all, and `cv.glmnet` picks \(\lambda\) by
cross-validation.

We took `lambda.1se`, the strongest penalty whose error is within one standard
error of the best, in other words within the noise. It is a simpler model that is
about as good. Ridge keeps all 28.
The lasso keeps 7: six of the original measurements and one
product, and drops cholesterol. How often does it err on hidden patients?

About 22% of the time, a
figure that flatters a little, since the same folds chose the penalty.

<figure id="fig-paths">
<img src="figures/fig-paths-1.svg" alt="Twenty-eight lines start at zero on the left, where the penalty is strong, and spread apart as it weakens. The ECG dip, exercise pain and, in the negative direction, heart rate leave zero first and are among the seven coloured lines. Most other lines stay at zero until well past the chosen penalty." loading="lazy">
<figcaption>Figure 4: Lasso coefficient paths. The penalty weakens from left to right. Coloured lines are the terms kept at the chosen penalty (vertical line).</figcaption>
</figure>

Read <a href="#fig-paths" class="quarto-xref">Figure 4</a> from left to right: a strong penalty silences everything, and as
it weakens the columns speak up one by one. A dropped column is not proved
useless. Of two similar ones, the lasso may keep either.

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
gap <- 0.05 * seq_len(nrow(ends)) # keep the labels apart
ends$at <- cummax(ends$beta - gap) + gap
ggplot(paths, aes(penalty, beta, group = term)) +
  geom_line(aes(colour = kept, linewidth = kept),
            show.legend = FALSE) +
  geom_vline(xintercept = fits$lasso$lambda.1se,
             linetype = "dashed") +
  geom_text(aes(y = at, label = term), ends,
            hjust = -0.1, size = 3.5) +
  scale_x_continuous(transform = c("log10", "reverse"),
                     expand = expansion(c(0.02, 0.2))) +
  scale_colour_manual(values = c("grey75", "#0f7981")) +
  scale_linewidth_manual(values = c(0.4, 0.9)) +
  labs(x = "Penalty (lambda)", y = "Coefficient")
```

{{% /lectures/code %}}

## Boundaries from bell curves

**Discriminant analysis** imagines each group as a cloud with a bell shape in
many dimensions, and draws the boundary where one cloud becomes more likely than
the other. **LDA** assumes both clouds have the same spread and correlations,
which gives a straight boundary. **QDA** lets them differ, which gives a curved
one.

The bell shape is plainly false here: sex and exercise pain only take 0 and 1,
and `oldpeak` is skewed. Equal spread fails too, with a standard deviation of
`oldpeak` of 0.74 in the healthy
against 1.32 in the sick. Both
still run, and `CV = TRUE` gives leave-one-out guesses:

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

## Now hide the diagnosis

Suppose nobody had recorded who was sick. Can the machine find groups by itself?
**k-means** places \(k\) centres, gives each patient to the nearest one, moves
each centre to the middle of its patients, and repeats. We ask for two groups,
and only afterwards open the diagnosis.

The group numbers are arbitrary. Matched the best way round, they agree with the
diagnosis for 158 of
212 patients. That is far from perfect, and far better than
52%, from a method that never saw an
answer.

**Hierarchical clustering** starts with every patient alone and keeps merging the
two closest groups until one remains, giving a tree you can cut anywhere. But
"closest groups" can be defined in several ways, called linkage.

Ward's linkage agrees for only
140 patients. Complete linkage, on
the same data, puts 210 patients in one group and
2 in the other.

**Density-based clustering** (`dbscan`) looks for crowded regions separated by
emptier ones, and may leave loners in group 0 as noise. You set how near is near
(`eps`) and how many make a crowd (`minPts`).

It found three crowds: women without exercise pain, men without it, and men with
it. The women with pain became noise. It has rediscovered our two yes-or-no
columns. After scaling, the two values of each stand about two standard
deviations apart, a gap wider than `eps`. The crowds differ in how many are sick,
but only because sex and pain are tied to the diagnosis. With `eps` at 2.2 the
gaps close, and the number of crowds drops to 1.

(A random forest can cluster too, by counting how often two patients land in the
same leaf.)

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

## It always finds something

Here are 212 points scattered completely at random. There are no
groups in them. We ask for two anyway.

<figure id="fig-noise">
<img src="figures/fig-noise-1.svg" alt="A square evenly filled with random dots. k-means has coloured one half as one group and the other half as another, with a straight border through the middle." loading="lazy">
<figcaption>Figure 5: Points drawn uniformly at random, split by k-means into two groups.</figcaption>
</figure>

<a href="#fig-noise" class="quarto-xref">Figure 5</a> looks most convincing, and means nothing. A clustering method returns
groups because that is its job. Whether they exist is a question you have to put
separately.

{{% lectures/code %}}

``` r
set.seed(1)
nothing <- matrix(runif(2 * nrow(train)), ncol = 2)
found <- factor(kmeans(nothing, 2, nstart = 25)$cluster)
ggplot(data.frame(nothing), aes(X1, X2)) +
  geom_point(aes(colour = found, shape = found), size = 2) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  coord_equal() +
  labs(x = NULL, y = NULL, colour = "Group", shape = "Group")
```

{{% /lectures/code %}}

## Seven dimensions on a flat page

We cannot draw seven columns. **Principal component analysis** (PCA) builds new
axes as weighted sums of them: the first along the direction in which patients
differ most, the second along the most of what is left, at right angles.

<figure id="fig-pca">
<img src="figures/fig-pca-1.svg" alt="Scatter plot of the first two components. Diseased patients lie mostly to the right and healthy ones mostly to the left, with a broad overlap in the middle." loading="lazy">
<figcaption>Figure 6: Training patients on the first two principal components, marked by the diagnosis that PCA never saw.</figcaption>
</figure>

The first axis runs towards older age, a lower heart rate, exercise pain and a
deeper ECG dip. The sick tend that way in <a href="#fig-pca" class="quarto-xref">Figure 6</a>, with much overlap. These two
axes hold 48% of the variation, so
the page hides the rest. PCA seeks spread, not disease, and the two need not point
the same way. Related tools: independent component analysis unmixes overlapping
signals, like voices at a party, and factor analysis explains columns by a few
hidden traits.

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
  scale_colour_manual(values = c("#0f7981", "#8a4b00"))
```

{{% /lectures/code %}}

## Answers, but are they good?

The machine can learn something about who is sick. Neighbours vote, forests vote,
the lasso adds up a short list, and all do better on new patients than the lazy
guess, as far as these checks on hidden patients can tell. Without the diagnosis it finds
groups, some of them related to disease and some not.

The doctor listens and asks the obvious thing. "So which one do I use? And when
it says sick, how often is it right?"

We cannot say yet. We counted all mistakes alike, although missing a sick patient
is not the same as alarming a healthy one. And the 90 patients are still in the
drawer. The machine gives answers. Whether they are any good is the subject of
[the next chapter](/lectures/artificial-intelligence/evaluation/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.
