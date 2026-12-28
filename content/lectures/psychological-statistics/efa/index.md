---
title: How Many Things Are We Asking?
description: >-
  Students answered 23 questions about low mood, anxiety and sleep on one sheet.
  Factor analysis asks how many hidden things sit behind the answers, and how
  much of that number is our own choice.
date: 2023-08-12T00:00:00.000Z
weight: 70
tags:
  - psychology
  - factor-analysis
  - r
math: true
aliases:
  - /lectures/stats-in-psych/efa/
  - /lectures/stats-in-psych/efa/slide/
params:
  kind: lecture
---


Before any search for factors, you cut the students into
two halves and
put one of them away. The psychologist, who [has
joined](/lectures/psychological-statistics/constructs/) the heart clinic where you
look after the numbers, has laid one long sheet on the table.

It holds 23 questions from three questionnaires, one after the other. "Three
questionnaires, so three totals to add up," says the doctor. "Perhaps," says the
psychologist. "Is this one distress, or several?"

A scale can give [steady scores](/lectures/psychological-statistics/reliability/)
and still mix two things. The sheet holds the **PHQ-9**, nine questions about
symptoms of depression, the **GAD-7**, seven about anxiety, and the **Insomnia
Severity Index**, seven about poor sleep. Each answer is a small whole number. It
starts at 0 for no trouble and goes up to 3, or up to 4 on the sleep questions.

## One half now, one half in a drawer

Our heart patients have not filled in this sheet. The answers come from students
at a medical university in China who answered online in 2021.[^1] We clean
them as in [the first chapter](/lectures/psychological-statistics/constructs/)
and let chance cut the students who remain.

We look at one half, 1,594 students, as freely as we like. The
other goes into a drawer. Whatever we find today is shaped by these students,
luck and all, so a test of it will need students who had no part in shaping
it.

{{% lectures/code %}}

``` r
mind <- read.csv("../../data/mind.csv")
# seven stress items are stored reversed, see "You Cannot Weigh Sadness"
pressed <- mind[paste0("pss", 1:14)]
turned <- c(4, 5, 6, 7, 9, 10, 13)
pressed[turned] <- 6 - pressed[turned]
same_button <- apply(pressed, 1, function(x) length(unique(x)) == 1)
too_fast <- mind$phq_sec < 1 | mind$pss_sec < 1
mind <- mind[mind$age >= 18 & mind$age <= 60 &
               !same_button & !too_fast, ]
mind$phq <- rowSums(mind[paste0("phq", 1:9)])
mind$gad <- rowSums(mind[paste0("gad", 1:7)])
mind$isi <- rowSums(mind[paste0("isi", 1:7)])
mind$stress <- rowSums(mind[paste0("pss", 1:14)]) - 14 # 0 to 56
set.seed(2020)
half <- sample(nrow(mind), floor(nrow(mind) / 2))
explore <- mind[half, ]
confirm <- mind[-half, ]
items <- c(paste0("phq", 1:9), paste0("gad", 1:7),
           paste0("isi", 1:7))
x <- explore[items]
dim(x)
```

    [1] 1594   23

{{% /lectures/code %}}

## Look before you count

Start with how each of the 23 questions goes with each other one.
A [**correlation**](/lectures/biostatistics/cor/) says how closely two answers
move together, from 0 for not at all to 1 for perfect step. There are
253 pairs, so we colour them instead of reading them.

<figure id="fig-heat">
<img src="figures/fig-heat-1.svg" alt="Square grid of 23 by 23 cells in blocks for the depression, anxiety and sleep questions, darker where two answers go together more closely. Every pair is above zero. The darkest block is among the anxiety questions, a second among the sleep questions. The depression block is paler and hard to tell from its links with anxiety." loading="lazy">
<figcaption>Figure 1: How closely each pair of the 23 questions goes together, in the first half of the students. Darker is closer.</figcaption>
</figure>

No pair goes the opposite way. A student who reports more of one trouble tends
to report more of the others, which speaks for "one distress". Yet <a href="#fig-heat" class="quarto-xref">Figure 1</a> has
darker squares along its diagonal, which speaks for "several".

The doctor's answer was three things for three questionnaires. That is what
their authors set out to ask, and the answers may have done something else. So we
average the correlations block by block.

{{% lectures/table %}}
<div class="table-scroll">

| Questions  | Depression | Anxiety | Sleep |
|:-----------|-----------:|--------:|------:|
| Depression |       0.40 |    0.40 |  0.32 |
| Anxiety    |       0.40 |    0.53 |  0.34 |
| Sleep      |       0.32 |    0.34 |  0.46 |

</div>
<!--slot-->
Average correlation within and between the three sets of questions.
{{% /lectures/table %}}

Depression goes with anxiety as closely as with itself, so between those two
the averages show no border.

{{% lectures/code %}}

``` r
library(ggplot2)
R <- cor(x)
cells <- as.data.frame(as.table(R), responseName = "r")
cells$r[cells$Var1 == cells$Var2] <- NA
kind <- rep(c("Depression", "Anxiety", "Sleep"), c(9, 7, 7))
kind <- factor(kind, unique(kind))
number <- c(1:9, 1:7, 1:7)
i <- match(cells$Var1, items)
j <- match(cells$Var2, items)
cells$across <- kind[i]
cells$down <- kind[j]
cells$q1 <- factor(number[i])
cells$q2 <- factor(number[j], 9:1)
ggplot(cells, aes(q1, q2, fill = r)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  facet_grid(down ~ across, scales = "free", space = "free") +
  scale_fill_gradient(low = "white", high = "#0b5a61",
                      limits = c(0, 0.7), breaks = c(0, 0.3, 0.6),
                      na.value = "grey80") +
  labs(x = "Question", y = "Question", fill = "Correlation") +
  theme(legend.key.width = unit(1.3, "cm"),
        panel.grid.major = element_blank(),
        panel.spacing = unit(3, "pt"))
```

``` r
sheet <- factor(rep(c("PHQ", "GAD", "ISI"), c(9, 7, 7)),
                c("PHQ", "GAD", "ISI"))
up <- upper.tri(R)
round(tapply(R[up], list(sheet[row(R)[up]], sheet[col(R)[up]]),
             mean), 2)
```

        PHQ  GAD  ISI
    PHQ 0.4 0.40 0.32
    GAD  NA 0.53 0.34
    ISI  NA   NA 0.46

{{% /lectures/code %}}

## A wind behind the trees

Look out of a window at a row of trees. Several bend the same way at once. You
cannot see the wind, but you do not suppose that the trees agreed among
themselves. One hidden thing pulls them all. Some bend far, some hardly, and
each also shakes a little in its own way.

**Factor analysis** reads the answers like this. A hidden thing, the **factor**,
pulls several answers at once. How hard it pulls one question is that question's
**loading**, a number usually between -1 and 1, and the further from 0, the
harder the pull. What no factor accounts for is the question's own shake, which
is something special to it plus plain noise.

The picture misleads in one way. The wind is real, while a factor is only our
guess at what might move the answers together.

We do not say in advance which question belongs to which factor, so this is
**exploratory** factor analysis. It leaves us choices, such as how many factors.
Each choice changes the result, and a review found that researchers often choose
badly.[^2]

{{% lectures/deeper %}}
The factor model in one line, and why not principal components
<!--slot-->

All answers are first put on the same scale, with a mean of 0 and a standard
deviation of 1. With three factors, one student's answer \(z\) to one question is
read as

$$z = l_1 F_1 + l_2 F_2 + l_3 F_3 + u$$

Each \(F\) is this student's strength of one hidden thing, each \(l\) is this
question's loading on it, and \(u\) is the own part. The share of a question
that the factors leave unexplained is its **uniqueness**. The share that they do
explain is its **communality**.

Exploratory factor analysis lets every question load on every factor and sees
what comes out. The choices along the way are how to find the factors, how many
to keep and how to turn them. Here the factors are found by **minimum residual** extraction,
which looks for the loadings that leave as little of the correlations
unexplained as possible.

You may think of
[principal component analysis](/lectures/artificial-intelligence/algorithms/#seven-dimensions-on-a-flat-page).
It summarises *all* the variation in the answers, including what each question
keeps to itself. We want to explain only what the questions **share**, which is
another question.

{{% /lectures/deeper %}}

## How many winds?

Each factor carries part of what the questions have in common. Its size is
called an **eigenvalue**, roughly how many questions' worth it holds. Line the
factors up from the largest and they drop steeply, then level off, like the
rubble (the *scree*) at the foot of a cliff.

But even pure random numbers give eigenvalues above zero. So
**parallel analysis** makes fake answers with no factors in them, for as many
students and questions as ours, and keeps only the factors that beat the
fake ones.[^3]

<figure id="fig-scree">
<img src="figures/fig-scree-1.svg" alt="Two lines across factors 1 to 10. The students' line, solid with circles, falls steeply from above the frame to 1.3 and 0.6, then flattens, and crosses the dashed line of random data, with triangles, between the fifth and the sixth factor." loading="lazy">
<figcaption>Figure 2: One factor towers, then the line bends. Students against the average of random data of the same size.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
How many factors beat random numbers?
<!--slot-->

1.  Make 20 sets of random answers. For each place in line, set the bar that
    95 in 100 such sets stay under, here close to the best of the 20.

2.  The students' first factor clears its bar by far.

    9.03 against 0.33

3.  The next four do too. Here is the fifth.

    0.23 against 0.13

4.  The sixth falls short, so we stop.

    0.07 against 0.12

{{% lectures/result %}}

Parallel analysis suggests 5 factors.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
bar <- apply(parallel$values, 2, quantile, 0.95)
pair <- rbind(students = parallel$fa.values[c(1, 5, 6)],
              to_beat = bar[paste0("Fsim", c(1, 5, 6))])
colnames(pair) <- paste("factor", c(1, 5, 6))
round(pair, 2)
```

             factor 1 factor 5 factor 6
    students     9.03     0.23     0.07
    to_beat      0.33     0.13     0.12

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We take that as advice. The count depends on how many students answered.
With more of them, random numbers settle closer to zero, and ever smaller
leftovers can beat them.

Given five random groups of 300 students from our half, it suggests
3 or 4 factors. Given all
1,594, it suggests 5. In a clinical sample of
22,362 patients it mostly found four factors in the PHQ-9 alone.[^4] A
factor can be more than chance and still too small to mean much.

{{% lectures/code %}}

``` r
library(psych)
options(mc.cores = 1)   # one core, so that the seed holds
set.seed(2020)          # for the random data
parallel <- fa.parallel(x, fm = "minres", plot = FALSE)
```

    Parallel analysis suggests that the number of factors =  5  and the number of components =  2 

``` r
round(parallel$fa.values[1:7], 2)
```

    [1] 9.03 1.25 0.59 0.29 0.23 0.07 0.03

``` r
round(parallel$fa.sim[1:7], 2)
```

    [1] 0.27 0.19 0.17 0.15 0.12 0.11 0.08

``` r
scree <- data.frame(factor = rep(1:10, 2),
  value = c(parallel$fa.values[1:10], parallel$fa.sim[1:10]),
  data = rep(c("students", "random numbers"), each = 10))
scree$data <- factor(scree$data, c("students", "random numbers"))
ggplot(scree, aes(factor, value, colour = data, shape = data,
                  linetype = data)) +
  geom_line() +
  geom_point(size = 3) +
  annotate("text", x = 2.3, y = 1.45, hjust = 0,
    label = sprintf("factor 1: %.1f, above the frame",
                    parallel$fa.values[1])) +
  coord_cartesian(ylim = c(-0.1, 1.5)) +
  scale_x_continuous(breaks = 1:10) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Factor", y = "Size (eigenvalue)", colour = NULL,
       shape = NULL, linetype = NULL)
```

{{% lectures/then %}}
How many factors beat random numbers?
{{% /lectures/then %}}

``` r
set.seed(2020)
small <- sapply(1:5, function(i) {
  some <- x[sample(nrow(x), 300), ]
  invisible(capture.output(p <- fa.parallel(some, plot = FALSE)))
  p$nfact
})
small
```

    [1] 4 4 4 3 4

{{% /lectures/code %}}

## Three, four or five

So we try three, four and five, and see what each extra factor adds. A question
counts as part of a factor when its loading on it is 0.3 or more. The factor
names are our own labels, and we justify them further down.

{{% lectures/table %}}
<div class="table-scroll">

| Factors | Explained | What you get                            |
|--------:|----------:|:----------------------------------------|
|       3 |       49% | Anxiety, insomnia, low mood             |
|       4 |       51% | The sleep questions split nearly in two |
|       5 |       53% | One factor holds a single question      |

</div>
<!--slot-->
More factors explain little more of the variation in the answers.
{{% /lectures/table %}}

The fifth factor is a stub, since only "slow or restless" reaches 0.3 on it. A factor
with fewer than three questions is generally weak and unstable.[^5]

There is still something to be said for five factors. Their anxiety factor is exactly
the GAD-7, and their depression factor holds 8 of the nine
PHQ-9 questions. With three factors, PHQ-9 questions 6 to 9 sit with anxiety
instead. A reader who chose four or five would not be wrong.

We choose **three**. Our question is whether the sheet holds different kinds of
complaint. The fourth factor is a finer cut of one kind, sleep, and the fifth is
almost empty. This is a judgement, and we say so. What changes with the number,
such as where PHQ-9 questions 6 to 9 belong, we will not lean on.

{{% lectures/code %}}

``` r
solve_for <- function(k) {
  fa(x, nfactors = k, rotate = "oblimin", fm = "minres")
}
three <- solve_for(3)
four <- solve_for(4)
five <- solve_for(5)
members <- function(f) {
  apply(unclass(f$loadings), 2, function(l) {
    paste(names(l)[l >= 0.3], collapse = " ")
  })
}
members(three)
```

                                                         MR1 
    "phq6 phq7 phq8 phq9 gad1 gad2 gad3 gad4 gad5 gad6 gad7" 
                                                         MR2 
                   "phq3 isi1 isi2 isi3 isi4 isi5 isi6 isi7" 
                                                         MR3 
                                       "phq1 phq2 phq4 phq6" 

``` r
members(four)
```

                                                         MR1 
    "phq6 phq7 phq8 phq9 gad1 gad2 gad3 gad4 gad5 gad6 gad7" 
                                                         MR2 
                             "phq3 isi1 isi2 isi3 isi4 isi7" 
                                                         MR3 
                             "phq1 phq2 phq3 phq4 phq5 phq6" 
                                                         MR4 
                                            "isi5 isi6 isi7" 

``` r
members(five)
```

                                          MR1 
         "gad1 gad2 gad3 gad4 gad5 gad6 gad7" 
                                          MR3 
    "phq1 phq2 phq3 phq4 phq5 phq6 phq7 phq8" 
                                          MR2 
              "phq3 isi1 isi2 isi3 isi4 isi7" 
                                          MR4 
                        "isi4 isi5 isi6 isi7" 
                                          MR5 
                                       "phq8" 

``` r
sapply(list(three = three, four = four, five = five),
       function(f) round(mean(f$communality), 3))
```

    three  four  five 
    0.489 0.510 0.529 

{{% /lectures/code %}}

## Turn the map until the streets run with the page

The factors can be turned, like a map in your hands. Turning moves no street. It
only makes the map easier to read. In factor analysis this is **rotation**. The
factors explain exactly as much as before, while the loadings shift so that each
question leans mainly on one factor.

The choice is whether the factors may correlate, that is, rise and fall
together. An older favourite, **varimax**, forbids it. **Oblimin** allows it.
Moods do not come in sealed boxes, so we allow it. The factors turn out to
correlate a lot, anxiety with insomnia at 0.61, anxiety with
low mood at 0.56, insomnia with low mood at
0.43. Now watch what forbidding it does to one question,
"cannot stop worrying".

{{% lectures/table %}}
<div class="table-scroll">

| Loading on | May correlate | May not |
|:-----------|--------------:|--------:|
| Anxiety    |          0.72 |    0.66 |
| Insomnia   |         -0.03 |    0.21 |
| Low mood   |          0.10 |    0.32 |

</div>
<!--slot-->
"Cannot stop worrying" is plainly an anxiety question only when the factors may correlate.
{{% /lectures/table %}}

Forbidden to correlate, the factors leak what they share into small loadings
everywhere. A second loading of 0.2 or more shows up in
8 questions when they may correlate and in
22 when they may not. Allowing it forces nothing,
and as Costello and Osborne point out, unrelated factors would still come out
unrelated.

{{% lectures/code %}}

``` r
upright <- fa(x, nfactors = 3, rotate = "varimax", fm = "minres")
round(three$Phi, 2)
```

         MR1  MR2  MR3
    MR1 1.00 0.61 0.56
    MR2 0.61 1.00 0.43
    MR3 0.56 0.43 1.00

``` r
both <- rbind(oblimin = three$loadings["gad2", ],
              varimax = upright$loadings["gad2", ])
round(both, 2)
```

             MR1   MR2  MR3
    oblimin 0.72 -0.03 0.10
    varimax 0.66  0.21 0.32

``` r
second <- function(f) {
  apply(abs(unclass(f$loadings)), 1, function(l) sort(l)[2])
}
c(oblimin = sum(second(three) >= 0.2),
  varimax = sum(second(upright) >= 0.2))
```

    oblimin varimax 
          8      22 

{{% /lectures/code %}}

## Read the loadings line by line

The names come from what loads on each factor, not from the questionnaires.
Each panel of <a href="#fig-loadings" class="quarto-xref">Figure 3</a> is one factor, and a longer line means a harder
pull.

<figure id="fig-loadings">
<img src="figures/fig-loadings-1.svg" alt="Three panels of horizontal lines ending in points, one panel per factor. On low mood, the long lines belong to depression questions 1, 2 and 4. On anxiety, to the seven anxiety questions, with depression questions 6 to 9 shorter. On insomnia, to the seven sleep questions and depression question 3." loading="lazy">
<figcaption>Figure 3: Loadings of the 23 questions on three factors that may correlate, in the first half of the students. The dashed line marks 0.3.</figcaption>
</figure>

- **Insomnia** is the cleanest. All seven sleep questions load on it.
- **Anxiety** takes all seven GAD-7 questions.
- The third rests on **little interest, feeling down and tired**, and weakly on
  appetite. We call it *low mood*, on purpose a smaller word than depression.
- PHQ-9 questions 6 to 9 lean towards anxiety, weakly. One of them, feeling a
  failure, leans on low mood too.

PHQ-9 question 9 asks about thoughts of being better off dead or of hurting
oneself. In a real clinic an answer above 0 to it is followed up by a person the
same day, whatever its loading.

One line of the figure belongs to the depression questionnaire's own question on
sleep.

{{% lectures/keynumber %}}
0.60
<!--slot-->

is its loading on the insomnia factor. On low mood, where
its own questionnaire would put it, the loading is only
0.28.

{{% /lectures/keynumber %}}

The answers put it with the other sleep questions, and kept it there with four
and five factors, though the pull from low mood grew. Nobody told the analysis
what any question says. Poor sleep is a symptom of depression and also a
complaint of its own.

{{% lectures/deeper %}}
Every loading, cross-loadings and weak questions
<!--slot-->

Each question stands under the factor on which it loads most. D, A and S stand
for the depression, anxiety and sleep questionnaires, and the wording is in
<a href="#fig-loadings" class="quarto-xref">Figure 3</a>. The last column is the question's uniqueness, the share that the
three factors leave unexplained.

<div class="table-scroll">

| No. | Low mood | Anxiety | Insomnia |  Own |
|:----|---------:|--------:|---------:|-----:|
| D1  |     0.64 |    0.11 |     0.09 | 0.43 |
| D4  |     0.63 |    0.13 |     0.13 | 0.38 |
| D2  |     0.54 |    0.29 |     0.01 | 0.45 |
| D5  |     0.30 |    0.26 |     0.14 | 0.66 |
| A5  |    -0.16 |    0.81 |    -0.02 | 0.48 |
| A4  |     0.00 |    0.75 |     0.05 | 0.39 |
| A2  |     0.10 |    0.72 |    -0.03 | 0.42 |
| A3  |     0.12 |    0.67 |     0.03 | 0.41 |
| A6  |     0.10 |    0.66 |     0.05 | 0.43 |
| A7  |    -0.02 |    0.63 |     0.05 | 0.58 |
| A1  |     0.26 |    0.48 |     0.06 | 0.51 |
| D6  |     0.34 |    0.44 |     0.04 | 0.49 |
| D8  |     0.11 |    0.42 |     0.08 | 0.71 |
| D9  |     0.08 |    0.39 |     0.05 | 0.77 |
| D7  |     0.22 |    0.36 |     0.12 | 0.64 |
| S1  |    -0.02 |   -0.04 |     0.83 | 0.36 |
| S4  |     0.10 |   -0.07 |     0.78 | 0.39 |
| S7  |     0.02 |    0.03 |     0.75 | 0.39 |
| S2  |    -0.20 |    0.15 |     0.72 | 0.45 |
| D3  |     0.28 |   -0.03 |     0.60 | 0.45 |
| S3  |    -0.17 |    0.17 |     0.52 | 0.67 |
| S5  |     0.22 |    0.04 |     0.50 | 0.58 |
| S6  |     0.06 |    0.14 |     0.40 | 0.71 |

</div>

Costello and Osborne call a question that loads 0.32 or more on two factors a
**cross-loading**. Here that is one question,
feeling a failure.

Some questions are **weak**: the factors explain less than 40% of them, a line
the same authors use. They are
appetite; concentration; slow or restless; better off dead, self-harm; waking early; noticeable. A weak question is
not a bad one. It may ask about something that no other question shares, and a
clinician may still want the answer.

A student's score on a factor is only an estimate. On a measure where 1 would
be a perfect estimate, the scores reach 0.90 for
anxiety, 0.90 for insomnia and
0.81 for low mood.

With four factors, the sleep questions split. How poor sleep shows in the day
(it interferes, others notice, it worries you) gets a factor of its own, apart
from the trouble with the night. The worry sits in both.

In the code's output, the factors are called MR1 (anxiety), MR2 (insomnia) and
MR3 (low mood) when there are three.

{{% lectures/code %}}

``` r
code <- paste0(rep(c("D", "A", "S"), c(9, 7, 7)),
               c(1:9, 1:7, 1:7))
tab <- data.frame(code,
  round(L[, c("low_mood", "anxiety", "insomnia")], 2),
  own = round(three$uniquenesses, 2))
tab <- tab[order(c(2, 3, 1)[max.col(L)], -apply(L, 1, max)), ]
knitr::kable(tab, row.names = FALSE, digits = 2,
  col.names = c("No.", "Low mood", "Anxiety", "Insomnia",
                "Own"))
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
asks <- c("little interest", "feeling down", "sleep", "tired",
  "appetite", "feeling a failure", "concentration",
  "slow or restless", "better off dead, self-harm",
  "nervous", "cannot stop worrying", "worrying too much",
  "trouble relaxing", "restless", "irritable", "afraid",
  "falling asleep", "staying asleep", "waking early",
  "dissatisfied", "interferes", "noticeable", "worried")
question <- paste(rep(c("PHQ", "GAD", "ISI"), c(9, 7, 7)),
                  c(1:9, 1:7, 1:7), asks)
L <- unclass(three$loadings)
colnames(L) <- c("anxiety", "insomnia", "low_mood")
```

``` r
moods <- c("Low\nmood", "Anxiety", "Insomnia")
long <- data.frame(item = factor(question, rev(question)),
  sheet = sheet,
  loading = c(L[, "low_mood"], L[, "anxiety"], L[, "insomnia"]),
  factor = factor(rep(moods, each = 23), moods))
ggplot(long, aes(loading, item, shape = sheet, colour = sheet)) +
  geom_vline(xintercept = 0.3, linetype = "dashed") +
  geom_segment(aes(xend = 0, yend = item)) +
  geom_point(size = 2.2) +
  facet_wrap(~factor) +
  scale_x_continuous(breaks = c(0, 0.5), labels = c("0", "0.5")) +
  scale_colour_manual(
    values = c("#0f7981", "#8a4b00", "#161c26")) +
  guides(colour = "none", shape = "none") +
  labs(x = "Loading", y = NULL) +
  theme(panel.spacing = unit(8, "pt"))
```

{{% lectures/then %}}
Every loading, cross-loadings and weak questions
{{% /lectures/then %}}
{{% /lectures/code %}}

## Answers that come in steps

Each answer is a step on a short ladder, and on
20 of the 23 questions more than
half of the students stand on the lowest step, 0. Our method is happier with
something smoother, so we ran it again in two other ways.

Another way of fitting the factors changes next to nothing. A correlation made
for steps moves two questions,
feeling down and appetite, from low mood to anxiety. It also
makes the factors more alike, with correlations up to
0.69.

The sleep and anxiety questions still hold together. The border between low
mood and anxiety is drawn faintly, and questions cross it when the method
changes.

{{% lectures/deeper %}}
Checking the choices, and writing them up
<!--slot-->

**The count.** Parallel analysis also counts 2 "components".
These come from the eigenvalues of the plain correlations, which is how Horn
first proposed the test. The third of them is a near tie with the random data,
and with most other random seeds that count is 3.

**The extraction.** Maximum likelihood is the other common method, and it
assumes bell-shaped answers. Here 43% to
93% answer 0, depending on the question. For answers
far from a bell, Costello and Osborne advise principal axis factoring, to which
minimum residual is a close relative. No loading differs between it and maximum
likelihood by more than
0.03.

**The correlations.** Ordinary correlations between such lopsided steps come out
low. A **polychoric correlation** supposes a smooth quantity behind each set of
steps and estimates the correlation of those. The software warns here, and our
page hides it: not all questions have the same number of answers, and some pairs
of answers occurred in no student, so it added a little to the empty cells. Two
questions change sides. Each leans on both sides in either version.

{{% lectures/table %}}
<div class="table-scroll">

| Question, correlations  | Low mood | Anxiety |
|:------------------------|---------:|--------:|
| feeling down, plain     |     0.54 |    0.29 |
| feeling down, for steps |     0.44 |    0.51 |
| appetite, plain         |     0.30 |    0.26 |
| appetite, for steps     |     0.28 |    0.33 |

</div>
<!--slot-->
Loadings of the two questions that changed sides.
{{% /lectures/table %}}

**For a paper.** Name the method, the rotation, the rule for the number and the
sample. Fabrigar and others ask authors to think about these choices, and a
reader needs them to disagree.

> In a random half of the sample
> (*n* = 1,594 students), we ran an exploratory factor analysis of
> the 23 items of the PHQ-9, GAD-7 and ISI (minimum residual
> extraction, oblimin rotation, Pearson correlations). Parallel analysis
> suggested 5 factors; we retained three for interpretability
> (anxiety, insomnia, low mood; factor correlations
> 0.43 to
> 0.61), explaining
> 49% of item variance. The PHQ-9 sleep item loaded
> mainly on insomnia.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
round(range(colMeans(x == 0)), 2)
```

    [1] 0.43 0.93

``` r
ml <- fa(x, nfactors = 3, rotate = "oblimin", fm = "ml")
round(max(abs(unclass(ml$loadings) - unclass(three$loadings))), 2)
```

    [1] 0.03

``` r
poly <- fa(x, nfactors = 3, rotate = "oblimin", fm = "minres",
           cor = "poly")
largest <- function(f) {
  colnames(L)[max.col(unclass(f$loadings))]
}
moved <- largest(three) != largest(poly)
P <- unclass(poly$loadings)
colnames(P) <- colnames(L)
data.frame(plain = largest(three), round(P, 2),
           row.names = items)[moved, ]
```

            plain anxiety insomnia low_mood
    phq2 low_mood    0.51     0.03     0.44
    phq5 low_mood    0.33     0.22     0.28

``` r
round(poly$Phi, 2)
```

         MR1  MR2  MR3
    MR1 1.00 0.69 0.55
    MR2 0.69 1.00 0.39
    MR3 0.55 0.39 1.00

{{% /lectures/code %}}

## An old doubt about the stress scale

[The first chapter](/lectures/psychological-statistics/constructs/) found that question
12 of the stress scale, about things you have to accomplish, does not go with
the other thirteen. A single factor agrees, since the question shares almost
nothing with them. It stays in the sum, as published.

{{% lectures/deeper %}}
One factor or two for the stress scale
<!--slot-->

Half of the scale's 14 questions are worded as trouble, and half as coping
(already reversed in the file). We ask for one factor, then two.

{{% lectures/table %}}
<div class="table-scroll">

| Question    | One factor | Two: A | Two: B |
|:------------|-----------:|-------:|-------:|
| 1, trouble  |       0.60 |   0.77 |  -0.04 |
| 2, trouble  |       0.65 |   0.78 |   0.01 |
| 3, trouble  |       0.62 |   0.77 |  -0.01 |
| 4, coping   |       0.47 |  -0.15 |   0.73 |
| 5, coping   |       0.59 |  -0.07 |   0.82 |
| 6, coping   |       0.63 |   0.00 |   0.78 |
| 7, coping   |       0.72 |   0.31 |   0.53 |
| 8, trouble  |       0.42 |   0.50 |   0.00 |
| 9, coping   |       0.72 |   0.27 |   0.58 |
| 10, coping  |       0.54 |   0.12 |   0.52 |
| 11, trouble |       0.46 |   0.55 |   0.00 |
| 12, trouble |      -0.06 |   0.26 |  -0.34 |
| 13, coping  |       0.65 |   0.30 |   0.46 |
| 14, trouble |       0.59 |   0.61 |   0.09 |

</div>
<!--slot-->
Loadings of the 14 stress questions.
{{% /lectures/table %}}

With one factor, question 12 loads
-0.06. With two, factor B gathers
exactly the seven coping questions, 4 to 7, 9, 10 and 13, and factor A those
worded as trouble. Question 12 goes a little with the trouble questions, and a
little with feeling able. The split follows the wording. It may be only wording,
or feeling overwhelmed and feeling able may be two things. These answers cannot
tell which.

{{% lectures/code %}}

``` r
pss <- explore[paste0("pss", 1:14)]
one <- fa(pss, nfactors = 1)
two <- fa(pss, nfactors = 2, rotate = "oblimin")
round(cbind(one = one$loadings[, 1], unclass(two$loadings)), 2)
```

            one   MR1   MR2
    pss1   0.60  0.77 -0.04
    pss2   0.65  0.78  0.01
    pss3   0.62  0.77 -0.01
    pss4   0.47 -0.15  0.73
    pss5   0.59 -0.07  0.82
    pss6   0.63  0.00  0.78
    pss7   0.72  0.31  0.53
    pss8   0.42  0.50  0.00
    pss9   0.72  0.27  0.58
    pss10  0.54  0.12  0.52
    pss11  0.46  0.55  0.00
    pss12 -0.06  0.26 -0.34
    pss13  0.65  0.30  0.46
    pss14  0.59  0.61  0.09

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## What we have found, and what we have named

The analysis has given us columns of numbers. It has not found three disorders or
three places in the brain, and it does not sort students into groups. The names
are ours, and another reader might call the third factor "loss of energy".

It would be wrong to report that factor analysis proved there are three
disorders. Another slip treats a student's score on a factor as exact, although
it is an estimate with error, as in
[Ask Again Tomorrow](/lectures/psychological-statistics/reliability/), and least exact for
low mood, which has few strong questions.

None of this forbids adding up the PHQ-9. The study of 22,362 patients found
more than one factor in both the PHQ-9 and the GAD-7, closely correlated, and
still judged their sum scores justified as measures of severity.

{{% lectures/code %}}

``` r
setNames(round(three$R2.scores, 2), colnames(L))
```

     anxiety insomnia low_mood 
        0.90     0.90     0.81 

{{% /lectures/code %}}

## Several, and close relatives

The psychologist's question has an answer for these students. The sheet holds
more than one kind of complaint. The sleep questions sort most cleanly, while
worry and low mood have no sharp line between them and several of the depression
questions fall on the border. Three is our choice among defensible numbers, made
with three questionnaires in our hands.

{{% lectures/takeaway %}}

In 1,594 students the 23 questions sort into three
closely related factors (correlating 0.43
to 0.61), a number we chose where
parallel analysis suggested 5, and the PHQ-9's sleep question
goes with insomnia (loading 0.60 against
0.28 on low mood).

{{% /lectures/takeaway %}}

We found this structure by looking, and anyone can find a structure that way.
What we expect to see in the other half has to be written down before anybody
opens the drawer. Its 1,594 students have helped to choose
nothing.

[^1]: Su, Z. (2023). *Data from: Temporal dynamics in psychological
    assessments* &#91;Dataset&#93;. Zenodo. <https://doi.org/10.5281/zenodo.10423537>.
    Licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We
    use [a random 4,000 of the 24,292 students](/lectures/data/mind.csv). The
    paper of the data: Su, Z., and others (2024). *Scientific Data*, 11, 1046.
    <https://doi.org/10.1038/s41597-024-03888-8>

[^2]: Fabrigar, L. R., Wegener, D. T., MacCallum, R. C., & Strahan, E. J.
    (1999). Evaluating the use of exploratory factor analysis in psychological
    research. *Psychological Methods*, 4(3), 272-299.
    <https://doi.org/10.1037/1082-989X.4.3.272>

[^3]: Horn, J. L. (1965). A rationale and test for the number of factors in
    factor analysis. *Psychometrika*, 30(2), 179-185.
    <https://doi.org/10.1007/BF02289447>

[^4]: Stochl, J., Fried, E. I., Fritz, J., Croudace, T. J., Russo, D. A.,
    Knight, C., Jones, P. B., & Perez, J. (2022). On dimensionality, measurement
    invariance, and suitability of sum scores for the PHQ-9 and the GAD-7.
    *Assessment*, 29(3), 355-366. <https://doi.org/10.1177/1073191120976863>

[^5]: Costello, A. B., & Osborne, J. (2005). Best practices in
    exploratory factor analysis: four recommendations for getting the most from
    your analysis. *Practical Assessment, Research, and Evaluation*, 10, 7.
    <https://doi.org/10.7275/jyj1-4868>
