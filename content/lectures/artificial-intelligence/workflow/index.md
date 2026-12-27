---
title: Before the Machine Starts
description: >-
  Training a model takes a second. Knowing afterwards whether it learnt anything
  takes a plan: what to predict, when, for whom, and which patients to hide. We
  see a model learn pure noise, and a careful check be fooled by it.
date: 2022-03-26T00:00:00.000Z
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

Your hand is already on the keyboard. The folder holds 303 records of
patients with a suspected heart problem.[^1] One record is in there twice,
which leaves 302 different people. To **train** a machine is to
let it adjust a rule until it fits patients whose answers we know. The rule that
comes out is called a **model**.

Training takes less than a second. But if the machine comes back and says "88%
right", what will we have learnt? Perhaps something about hearts. Perhaps only
something about these 302 sheets of paper. Which of the two
depends on what we decide *now*, before it starts.

## A wish is not a question

"Who is sick" is a wish. A machine needs something it can be wrong about, and that
takes four decisions.

- **What** exactly do we predict? Here, the diagnosis in the folder, as recorded by
  the clinic: heart disease, yes or no.
- **For whom?** Patients sent to a clinic like this one, not everybody in the
  street.
- **When?** As soon as the exercise test ends, and before anything else is done.
  In that test the heart is recorded while the patient exercises.
- **What then?** Somebody must act differently on a yes than on a no. If nobody
  would, stop here and save everybody the work.

The third decision looks harmless, and it changes the data. A forecaster who reads
tomorrow's newspaper is never wrong, and no use to anybody today. A machine can
cheat in the same way, by reading something that is only known later.

The folder also holds a count of heart vessels from a separate X-ray examination,
and the result of a heart scan. When the exercise test ends, we have neither. A
model that asks for them may well score higher, and it could not answer when we
need it. It would first have to order the examinations it was meant to help us
choose.

So we keep seven measurements that are ready in time: age, sex, resting blood
pressure, cholesterol, the highest heart rate in the test, chest pain during
exercise, and a change the exercise leaves on the heart tracing (ECG). A model
that peeks at anything from later has a **leak**. It is the most common way to be
brilliant on paper.

{{% lectures/deeper %}}
The file behind the plan
<!--slot-->

The two columns that come too late are `ca`, the number of major vessels coloured
by fluoroscopy, and `thal`, the result of a thallium heart scan. Other columns,
such as the kind of chest pain, would also be ready in time, so our seven are a
choice and not the only one possible.

The diagnosis in this copy of the file is written the wrong way round. We use the
repaired label. [The Label That Lied](/lectures/biostatistics/independence/)
shows how the fault was found. The row that appears twice is counted once.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
heart$disease <- factor(heart$target == 0,
                        labels = c("no", "yes"))
heart <- heart[, c("disease", "age", "sex", "trestbps",
                   "chol", "thalach", "exang", "oldpeak")]
dim(heart)
```

    [1] 302   8

{{% /lectures/code %}}

## Hide some patients first

The question is about the *next* patient, and we do not have that one. So we make
some, the way a teacher locks away the exam questions until the day. We take
90 patients at random, put them in a drawer and lock it. This is the **test set**.
The other 212 are the **training set**, and all learning,
trying and choosing happens there.

The drawer is opened once, at the very end, when nothing can be changed any more.
Open it earlier, change something, open it again, and the test patients have
helped to build the model. Then they are no longer strangers to it.

{{% lectures/deeper %}}
How big a drawer, and who goes in
<!--slot-->

Why 90? It is a compromise. Every patient in the drawer is one we cannot learn
from, and with too few in there the final score would be little more than a guess.
With 302 patients neither side gets what it would like. With a million
the choice would hardly matter.

When few patients are sick, chance could leave the drawer without a single one of
them. One then draws from the sick and from the healthy separately, so that both
sets get their share. This is a **stratified** split.

Strictly, we are late. We have already looked at everybody while
[drawing them](/lectures/artificial-intelligence/visualization/). A purist locks
the drawer on the first day.

{{% /lectures/deeper %}}

Before we leave the drawer alone, we ask what a model gets without learning
anything. The laziest one of all says "no disease" to everybody, without looking
at them.

{{% lectures/keynumber %}}
48%
<!--slot-->

wrong is the score to beat. The lazy model is right for
110 of the 212 training patients, and finds
none of the sick.

{{% /lectures/keynumber %}}

A model that is right 52% of the time has learnt
nothing yet. A real one has to do better. But better on whom?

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

A student who learns last year's answers by heart gets full marks on last year's
paper, and is lost on a new one. Can a machine do that?

We try it with **logistic regression**, a model that
[gives each measurement a weight](/lectures/biostatistics/glm/), adds them up and
turns the sum into a chance of disease. If the chance is above one half, it says yes.

Then we hand it extra measurements that are **rubbish on purpose**: columns of
random numbers, made up on the spot. An honest learner would ignore them. To see
whether this one does, we hide 62 of the training patients and let it learn from
the other 150. The hidden ones are a **validation set**: a small drawer of our
own, inside the training set. We do this 30 times with fresh rubbish, count the
mistakes on both groups, and average.

<figure id="fig-noise">
<img src="figures/fig-noise-1.svg" alt="Two lines. With no noise added they start close together: 21% wrong on patients the model saw and 24% on hidden ones. With 80 columns of noise the line for seen patients has fallen to zero and the line for hidden patients has climbed to 39%." loading="lazy">
<figcaption>Figure 1: More made-up noise: better on patients it saw, worse on hidden ones.</figcaption>
</figure>

In <a href="#fig-noise" class="quarto-xref">Figure 1</a>, with no rubbish, the model is wrong for
21% of the patients it saw and
24% of the hidden ones. Add rubbish, and it does
*better* on those it has seen, until it makes no mistakes at all. On the hidden
ones it gets worse, up to 39% wrong. It found, among
all those random numbers, some that happen to separate these particular patients,
and learnt them by heart.

This is **overfitting**: learning the examples instead of what they have in
common. The opposite, **underfitting**, is a model too simple to pick up what is
there, like our lazy one, which does badly on everybody. The model we want lies in
between, and only hidden patients can tell us where.

{{% lectures/takeaway %}}

A score on the patients a model learnt from measures its memory.

{{% /lectures/takeaway %}}

So nothing in this course will be judged on patients it learnt from.

{{% lectures/deeper %}}
The noise experiment in numbers
<!--slot-->
{{% lectures/table id="tbl-noise" %}}

<div class="table-scroll">

| Noise columns | Patients it saw | Hidden patients |
|--------------:|----------------:|----------------:|
|             0 |             21% |             24% |
|            10 |             19% |             28% |
|            20 |             17% |             28% |
|            30 |             15% |             31% |
|            40 |             11% |             31% |
|            50 |              3% |             35% |
|            60 |              1% |             36% |
|            80 |              0% |             39% |

</div>

<!--slot-->
Table 1: Average share wrong over 30 runs.
{{% /lectures/table %}}

A validation set is also called a **hold-out**.

With 80 noise columns beside the 7 real ones, the model has 88 numbers to set (a
weight for each column and a starting value) and only 150 patients to set them
with. That is room enough to fit every one of them. The fitting software warns
when this happens, and the experiment silences the warning.

{{% /lectures/deeper %}}

The hidden patients saved us. But how far can one hidden group be trusted?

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
names_at <- data.frame(
  extra = c(0, 0), wrong = c(0.46, 0.04),
  on = c("hidden patients", "patients it saw"))
ggplot(curve, aes(extra, wrong, colour = on, linetype = on)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  geom_text(data = names_at, aes(label = on), hjust = 0) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_linetype_discrete(guide = "none") +
  scale_y_continuous(limits = c(0, 0.5),
                     labels = function(y) paste0(100 * y, "%")) +
  labs(x = "Columns of made-up noise added",
       y = "Share of patients wrong")
```

{{% /lectures/code %}}

## Hidden once is luck

One validation set, then, and we are safe? Take the model without any noise, so
that the **recipe** stays the same: the same kind of model, fed the same seven
measurements. It learns from 150 patients and is judged on 62, ten times over with
a different 62.

The same recipe on the same folder is wrong for anything from
18% to 40% of the hidden patients, depending on
who was hidden. If you try ten models, each with its own hidden group, the winner
may simply have had an easy group.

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

{{% /lectures/code %}}

## Everybody takes a turn

A fairer way is to let every patient be hidden once. Deal them into ten groups,
like cards. Hide the first group, learn from the other nine, and count the
mistakes. Then hide the second, and so on, as <a href="#fig-folds" class="quarto-xref">Figure 2</a> shows.

<figure id="fig-folds">
<img src="figures/fig-folds-1.svg" alt="A square grid of ten rounds by ten groups of patients. In each round one group is dark and the other nine are light, and the dark one moves one place along each time. The mistakes on the dark group in rounds one to ten are 7, 4, 4, 3, 6, 6, 9, 6, 1, 4." loading="lazy">
<figcaption>Figure 2: One round to a row. The dark square is the hidden group, with its mistakes.</figcaption>
</figure>

This is **cross-validation**, and each group is a **fold**. Now we can count.

{{% lectures/walkthrough id="1" %}}
How often is the recipe wrong, if everybody is hidden once?
<!--slot-->

1.  Deal the 212 training patients into ten groups.

    2 groups of 22 and
    8 of 21

2.  Add up the mistakes of the ten rounds.

    7 + 4 + 4 + 3 + 6 + 6 + 9 + 6 + 1 + 4 = 50

3.  Every patient was hidden exactly once, so divide by all of them.

    50 / 212 =
    24%

{{% lectures/result %}}

The recipe is wrong for about 24 patients in
100, each judged by a model that had never seen them.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(m_k\) the mistakes in fold \(k\) and \(n\) the number of patients:

$$\text{share wrong} = \frac{1}{n} \sum_{k=1}^{10} m_k$$

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Another deal would give other groups. So we deal ten times over, and compare that
with the ten single hidden groups.

<figure id="fig-luck">
<img src="figures/fig-luck-1.svg" alt="Two rows of ten dots on one scale of share wrong. With one group of 62 hidden, the dots are scattered from 18% to 40%. With everybody hidden once, they sit close together between 23% and 25%." loading="lazy">
<figcaption>Figure 3: One recipe, ten times each way. Cross-validation hardly moves.</figcaption>
</figure>

In <a href="#fig-luck" class="quarto-xref">Figure 3</a> the ten deals lie close together, between 23% and
25% wrong. Each model learns from more patients, and every
patient is judged exactly once. It costs ten trainings instead of one, which is
usually cheap. Still, all ten deals used the same 212 people, so their
agreement does not settle how the recipe will do on new ones.

One catch: cross-validation judges a *recipe*, not one finished model.
When the recipe is chosen, train it once more on everybody outside the drawer.

{{% lectures/code %}}

``` r
set.seed(1)
fold <- sample(rep(1:10, length.out = nrow(train)))
mistakes <- sapply(1:10, function(f) {
  model <- glm(disease ~ ., binomial, train[fold != f, ])
  share_wrong(model, train[fold == f, ]) * sum(fold == f)
})
mistakes <- round(mistakes)
mistakes
```

     [1] 7 4 4 3 6 6 9 6 1 4

``` r
rounds <- expand.grid(group = 1:10, turn = 1:10)
rounds$hidden <- rounds$group == rounds$turn
counts <- data.frame(group = 1:10, turn = 1:10, mistakes)
ggplot(rounds, aes(group, turn)) +
  geom_tile(aes(fill = hidden), colour = "white", linewidth = 1.5) +
  geom_text(data = counts, aes(label = mistakes),
            colour = "white") +
  scale_fill_manual(values = c("#cfe3e4", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(breaks = 1:10, expand = c(0, 0)) +
  scale_y_reverse(breaks = 1:10, expand = c(0, 0)) +
  labs(x = "Group of patients", y = "Round") +
  theme(panel.grid.major = element_blank())
```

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

``` r
ways <- c("One group of 62 hidden", "Everybody hidden once")
spread <- data.frame(
  wrong = round(c(once, often), 2),
  how = factor(rep(ways, each = 10), levels = ways))
spread$stack <- ave(spread$wrong, spread$how, spread$wrong,
                    FUN = seq_along)
ggplot(spread, aes(wrong, stack)) +
  geom_point(size = 3) +
  facet_wrap(~how, ncol = 1) +
  scale_x_continuous(limits = c(0.15, 0.45),
                     labels = function(x) paste0(100 * x, "%")) +
  scale_y_continuous(limits = c(0.5, 4.5)) +
  labs(x = "Share of hidden patients wrong", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## The careful check that was fooled

Cross-validation sounds safe. Here is how people break it without noticing.

Suppose a laboratory sends 1,000 measurements for each of 212
patients. That is too many, so we first pick the ten that go best with the
diagnosis, and then cross-validate a model on those ten. Sensible?

Let us try it on **made-up data**: 1,000 columns of random numbers, and a
"diagnosis" handed out by chance to half the patients. There is nothing to find,
so an honest check must report about 50% wrong.

{{% lectures/keynumber %}}
30%
<!--slot-->

wrong is what this check reported, on average, for data with nothing in them.

{{% /lectures/keynumber %}}

That is far better than chance. There is a paper in it, and every word of the
paper would be false.

To see how, give five patients a diagnosis by tossing a coin. Then fill a thousand
columns about them with more coin tosses. By luck alone, about
31 of those columns (1,000 divided by 32) will match the diagnosis for all five, and look like a
discovery. Random measurements do the same, more faintly. We chose our ten columns
using all 212 patients, including those we hid afterwards. The hidden
patients were hidden from the *model*, but they had already voted on the columns.

So pick the ten anew in every round, from the nine groups that are not hidden.

<figure id="fig-leak">
<img src="figures/fig-leak-1.svg" alt="Two rows of twenty dots. When the ten columns are picked first, every dot lies between 25% and 33% wrong, well left of a dashed line at 50%. When they are picked inside each round, the dots scatter around that line, from 42% to 58%." loading="lazy">
<figcaption>Figure 4: Twenty sets of made-up data. Only picking inside lands near 50%.</figcaption>
</figure>

With that repair the miracle is gone: 48% wrong on average, as <a href="#fig-leak" class="quarto-xref">Figure 4</a> shows.

{{% lectures/takeaway %}}

Everything that learns from the data belongs inside the fold.

{{% /lectures/takeaway %}}

That covers choosing columns, filling in gaps, and working out the averages and
spreads used to put measurements on one scale. There are other leaks to look for.

- **The same patient on both sides.** Our file had one patient twice. In imaging,
  one person may have five scans. Split by person, not by row.
- **The future.** With data collected over years, learn from the earlier ones and
  test on the later ones, as you will have to in real life.
- **A telltale column.** A ward number, a drug, a type of scanner: any trace of a
  decision already made by somebody who knew.

If a result is too good to be true, look for the leak before you look for a
journal.

{{% lectures/deeper %}}
How the made-up check was run
<!--slot-->

Each of the 1,000 columns holds random numbers from a bell curve. Exactly 106 of
the 212 patients are called sick, chosen by chance. "Go best with the diagnosis"
means the ten columns with the strongest correlation, in either direction. The
model is a logistic regression on those ten, judged by ten-fold
cross-validation, and the whole thing is repeated on 20 fresh sets of data for
each way of picking.

{{% /lectures/deeper %}}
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

``` r
set.seed(1)
tries <- c(replicate(20, one_check(TRUE)),
           replicate(20, one_check(FALSE)))
```

``` r
ways <- c("Columns picked first", "Picked inside each round")
dots <- data.frame(
  wrong = round(tries, 2),
  how = factor(rep(ways, each = 20), levels = ways))
dots$stack <- ave(dots$wrong, dots$how, dots$wrong,
                  FUN = seq_along)
ggplot(dots, aes(wrong, stack)) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  geom_point(size = 2.5) +
  facet_wrap(~how, ncol = 1) +
  scale_x_continuous(limits = c(0.2, 0.65),
                     labels = function(x) paste0(100 * x, "%")) +
  scale_y_continuous(limits = c(0.5, max(dots$stack) + 0.5)) +
  labs(x = "Share wrong (dashed: pure guessing)", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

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

The 4 that is no 4 is in our own file: in the count of heart vessels, it means
that the number is missing. People draw these steps as a circle, since one often
sends you back to an earlier one. Go back as often as you like, with one
exception: the drawer.

It helps to write the plan down before you start, and to have someone else keep
it. Not because you would cheat. Because after three weeks of trying, everybody
finds a good reason to look just once more.

## Now let it try

The plan fits on one page.

- **Question:** from seven measurements, ready when the exercise test ends, does a
  patient have heart disease?
- **Data:** 212 patients to learn from, and 90 in the
  drawer.
- **Score to beat:** 48% wrong, for the model
  that never finds anybody.
- **Rule:** choices are made by cross-validation, with everything inside the fold.

The doctor reads it and signs at the bottom. "It says nothing about *how* the
machine learns."

It does not, and that was on purpose. The plan holds for any method. Now we can
afford to try a few, in
[Letting the Machine Try](/lectures/artificial-intelligence/algorithms/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, collected at the
    Cleveland Clinic in the 1980s.
