---
title: Before the Machine Starts
description: >-
  Training a model takes a second. Knowing afterwards whether it learnt anything
  takes a plan: what to predict, when, for whom, and which patients to hide. We
  see a model learn pure noise, and a careful check be fooled by it.
date: 2026-12-26T00:00:00.000Z
weight: 40
tags:
  - machine-learning
  - study-design
  - r
math: true
params:
  kind: lecture
---


"Go on, then," says the doctor. "You have the folder, and the machine can measure
and improve. Let it learn who is sick."

Your hand is already on the keyboard. The training itself is one line, and takes
less than a second. But if the machine comes back and says "88% right", what will we
have learnt? Perhaps something about hearts. Perhaps only something about these
302 sheets of paper. Which of the two depends on what we decide *now*, before it
starts.

## A wish is not a question

"Who is sick" is a wish. A machine needs something it can be wrong about, and that
takes four decisions.

- **What** exactly do we predict? Here, the diagnosis in the folder, as recorded by
  the clinic: heart disease, yes or no.
- **For whom?** Patients who are sent to a clinic like this one. Not everybody in the
  street.
- **When?** At the moment the exercise test is finished, and before anything else is
  done.
- **What then?** Somebody must act differently on a yes than on a no. If nobody
  would, stop here and save everybody the work.

The third decision looks harmless, and it changes the data. Which columns do we know
at that moment? The folder also contains `ca`, a count of heart vessels from a separate
X-ray examination, and `thal`, the result of a heart scan. When the exercise test ends, neither has been
done. A model that asks for them may well score higher, and it could not answer at the
moment we need it. It would first have to order the examinations it was meant to help us
choose.

So we keep seven measurements that are ready when the test ends. A model that peeks
at anything from later is said to have a **leak**. It is the most common way to be
brilliant on paper.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the statistics course
heart$disease <- factor(heart$target == 0,
                        labels = c("no", "yes"))
heart <- heart[, c("disease", "age", "sex", "trestbps",
                   "chol", "thalach", "exang", "oldpeak")]
dim(heart)
```

    [1] 302   8

{{% /lectures/code %}}

## Hide some patients first

The question is about the *next* patient, and we do not have that one. So we make some.
We take 90 patients at random, put them in a drawer and lock it. This is the **test
set**. The others are the **training set**, and all learning, trying and choosing
happens there.

The drawer is opened once, at the very end, when nothing can be changed any more.
Open it earlier, change something, and open it again, and the test patients have
helped to build the model. Then they are no longer strangers to it. (Strictly, we are
late. We have already looked at everybody while drawing. A purist locks the drawer on
the first day.)

Why 90? It is a compromise. Every patient in the drawer is one we cannot learn from,
and with too few in there the final score would be little more than a guess. With 302 patients
neither side gets what it would like. With a million the choice would hardly matter. When
the disease is rare, chance could also leave the drawer without a single sick patient, so one
draws from the sick and the healthy separately. That is a **stratified** split.

Before leaving the drawer alone, we also write down the score to beat. The laziest
model says "no disease" to everybody.

A model that is right 52% of the time has
learnt nothing yet.

{{% lectures/code %}}

``` r
set.seed(2020)
test_rows <- sample(nrow(heart), 90)
train <- heart[-test_rows, ]
test <- heart[test_rows, ]
c(train = nrow(train), test = nrow(test))
```

    train  test 
      212    90 

``` r
mean(train$disease == "no")
```

    [1] 0.5188679

{{% /lectures/code %}}

## A machine that learns noise

Now an experiment. We use logistic regression, a model that
[weighs the columns](/lectures/biostatistics/glm/) and turns the sum into a
probability. First we count its mistakes on the patients it learnt from.

Then we give it more to learn from, and the extra columns are **rubbish on purpose**: random
numbers, made up on the spot, which have nothing to do with anybody's heart. An
honest learner would ignore them. To see whether this one does, we hold back 62
training patients, called a **validation set** or hold-out, and count its mistakes on them as
well.

<figure id="fig-noise">
<img src="figures/fig-noise-1.svg" alt="Two lines starting close together, at about 0.21 and 0.25. As noise columns are added, the error on seen patients falls almost to zero at 60 columns, while the error on hidden patients climbs to about 0.4." loading="lazy">
<figcaption>Figure 1: Share of wrong answers as columns of pure noise are added, averaged over 30 repetitions.</figcaption>
</figure>

Follow the two lines in <a href="#fig-noise" class="quarto-xref">Figure 1</a>. The more rubbish we add, the *better* the model
does on the patients it has seen, until it makes no mistakes at all. On the hidden
ones it gets steadily worse, up to 39% wrong. It
found, among many random numbers, the ones that happen to separate these particular patients,
and learnt them by heart.

This is **overfitting**: learning the examples instead of what they have in
common. The opposite is **underfitting**, a model too simple to pick up what is there, like
our lazy one. It does badly on everybody, seen and hidden. In
between lies the model we want, and only the hidden patients can tell us where.

So nothing in this course will be judged on patients it learnt from. A score on
them measures memory.

{{% lectures/code %}}

``` r
share_wrong <- function(model, patients) {
  says_yes <- predict(model, patients, type = "response") > 0.5
  mean(says_yes != (patients$disease == "yes"))
}
try_with <- function(extra) {
  noise <- as.data.frame(matrix(rnorm(212 * extra), 212))
  both <- cbind(train, noise)
  hidden <- sample(212, 62)
  model <- suppressWarnings(
    glm(disease ~ ., family = binomial, data = both[-hidden, ]))
  c(seen = share_wrong(model, both[-hidden, ]),
    hidden = share_wrong(model, both[hidden, ]))
}
set.seed(1)
extra <- c(0, 10, 20, 30, 40, 50, 60, 80)
wrong <- sapply(extra, function(k) {
  rowMeans(replicate(30, try_with(k)))
})
colnames(wrong) <- extra
round(wrong, 2)
```

              0   10   20   30   40   50   60   80
    seen   0.21 0.19 0.17 0.15 0.11 0.03 0.01 0.00
    hidden 0.24 0.28 0.28 0.31 0.31 0.35 0.36 0.39

``` r
library(ggplot2)
curve <- data.frame(
  extra, wrong = c(wrong["seen", ], wrong["hidden", ]),
  on = rep(c("patients it saw", "hidden patients"),
           each = length(extra)))
ggplot(curve, aes(extra, wrong, colour = on, linetype = on)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(limits = c(0, 0.5)) +
  labs(x = "Columns of noise added", y = "Share wrong",
       colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## Hidden once is luck

One validation set, then, and we are safe? Hide 62 other patients, and see. The model
is the plain one, without any noise.

The same recipe on the same folder is wrong for anything from
18% to 40% of the hidden patients,
depending on who was hidden. If you try ten models, each with its own hidden group, the
winner may simply have had an easy group.

A fairer way is to let everybody be hidden once. Deal the patients into ten
groups. Hide the first, learn from the other nine, and count the mistakes. Then hide
the second, and so on. This is **cross-validation**, and each group is a **fold**.

Ten repetitions now agree much better, between
23% and 25%. The model learns
from more patients each time, and every patient counts exactly once. It costs
ten trainings instead of one, which is usually cheap. The price is that it
judges a *recipe*, not one finished model. When the recipe is chosen, train
it once more on everybody outside the drawer.

{{% lectures/code %}}

``` r
set.seed(2020)
once <- replicate(10, {
  hidden <- sample(212, 62)
  model <- glm(disease ~ ., binomial, data = train[-hidden, ])
  share_wrong(model, train[hidden, ])
})
round(sort(once), 2)
```

     [1] 0.18 0.23 0.27 0.27 0.27 0.29 0.29 0.31 0.31 0.40

``` r
cross_validate <- function(patients) {
  n <- nrow(patients)
  fold <- sample(rep(1:10, length.out = n))
  wrong <- sapply(1:10, function(f) {
    model <- glm(disease ~ ., binomial, patients[fold != f, ])
    share_wrong(model, patients[fold == f, ]) * sum(fold == f)
  })
  sum(wrong) / n
}
set.seed(1)
often <- replicate(10, cross_validate(train))
round(sort(often), 2)
```

     [1] 0.23 0.23 0.24 0.24 0.24 0.24 0.25 0.25 0.25 0.25

{{% /lectures/code %}}

## The careful check that was fooled

Cross-validation sounds safe. Here is how people break it without noticing.

Suppose a laboratory sends 1,000 measurements for each of 212 patients. That is too many, so we
first pick the ten that go best with the diagnosis, and then cross-validate
a model on those ten. Sensible?

Let us do it with **made-up data**: 1,000 columns of random numbers and a
"diagnosis" decided by chance. There is nothing to find. Any honest check must
report about 50% wrong.

Picking the columns first gives 30% wrong, far better than
chance. There is a paper in that, and every word of it would be false. The hidden
patients were hidden from the *model*, but they had already voted on the columns.
Pick the ten columns anew inside each fold, from the nine groups that are not hidden,
and the miracle is gone: 48% wrong.

So the rule is wider than it seemed. **Everything that learns from the data belongs
inside the fold**: choosing columns, filling in gaps, computing the mean and spread for
scaling. Other leaks to look for:

- **The same patient on both sides.** Our file had one patient twice. In
  imaging, one person may have five scans. Split by person, not by row.
- **The future.** With data collected over years, learn from the earlier ones and test on
  the later ones, as you will have to in real life.
- **A telltale column.** A ward number, a drug, a type of scanner, any trace of a
  decision already made by somebody who knew.

If a result is too good to be true, look for the leak before you look for a
journal.

{{% lectures/code %}}

``` r
one_check <- function(pick_first) {
  x <- matrix(rnorm(212 * 1000), 212)     # 1,000 columns of noise
  ill <- sample(rep(0:1, each = 106))     # a diagnosis by chance
  fold <- sample(rep(1:10, length.out = 212))
  top_ten <- function(rows) {
    order(-abs(cor(x[rows, ], ill[rows])))[1:10]
  }
  chosen <- top_ten(1:212)                # uses everybody
  wrong <- sapply(1:10, function(f) {
    learn <- which(fold != f)
    if (!pick_first) chosen <- top_ten(learn)
    b <- glm.fit(cbind(1, x[learn, chosen]), ill[learn],
                 family = binomial())$coefficients
    says_yes <- cbind(1, x[-learn, chosen]) %*% b > 0
    sum(says_yes != ill[-learn])
  })
  sum(wrong) / 212
}
set.seed(1)
first <- mean(replicate(20, one_check(TRUE)))
inside <- mean(replicate(20, one_check(FALSE)))
round(c(pick_first = first, pick_inside = inside), 2)
```

     pick_first pick_inside 
           0.30        0.48 

{{% /lectures/code %}}

## The whole road

Training was one line. Around it lies the rest of the work.

<div class="table-scroll">

| Step | The question it answers | What goes wrong without it |
|:-----------------------|:-----------------------|:-----------------------|
| Frame | What, for whom, when, and what then? | a perfect answer nobody needs |
| Collect | Do these patients resemble the next one? | learning about somebody else |
| Look and clean | Does each column mean what it says? | learning from a 4 that is no 4 |
| Split | Who stays in the drawer? | nothing left to judge with |
| Train and choose | Which recipe does best on hidden patients? | learning noise |
| Test, once | How good is the final one? | believing your own hope |
| Try elsewhere | Does it hold in another clinic? | a model of one building |
| Use and watch | Does it help, and still next year? | trust that outlives its reason |

</div>

People draw this as a circle, since what you learn in one step often sends you back
to an earlier one. You may go back as often as you like, with one exception: the
drawer.

It helps to write the plan down before you start, and to have someone else keep it.
Not because you would cheat. Because after three weeks of trying, everybody finds a
good reason to look just once more.

## Now let it try

The plan is on one page. The question: from seven measurements, taken by
the end of the exercise test, does a patient have heart disease? The data:
212 patients to learn from, and 90 in the drawer. The score
to beat: 48% wrong, for the model that never
finds anybody. Choices are made by cross-validation, with everything inside the fold.

The doctor reads it and signs at the bottom. "It says nothing about *how* the
machine learns."

It does not, and that was on purpose. The plan holds for any method. Now we can
afford to try a few, in
[Letting the Machine Try](/lectures/artificial-intelligence/algorithms/).[^1]

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.
