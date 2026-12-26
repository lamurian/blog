---
title: How Many Things Are We Asking?
description: >-
  Students answered 23 questions about low mood, anxiety and sleep on one sheet.
  Exploratory factor analysis asks how many things sit behind the answers, and
  how much of that number is our own choice.
date: 2026-12-26T00:00:00.000Z
weight: 70
tags:
  - psychology
  - factor-analysis
  - r
math: true
params:
  kind: lecture
---


The psychologist lays one sheet on the table. It has 23 questions from three
questionnaires, one after the other. The doctor sees three totals to add up.

"Perhaps," says the psychologist. "Is this one distress, or several?"

A scale can give [steady scores](/lectures/stats-in-psych/reliability/) and
still mix two things. A new reader needs little. The **PHQ-9** asks nine
questions on symptoms of depression, the **GAD-7** seven on anxiety, and the
**Insomnia Severity Index** (ISI) seven on poor sleep. Each answer is a small
whole number, 0 to 3, or 0 to 4 on the ISI. A
[correlation](/lectures/biostatistics/cor/) says how closely two answers move
together.

## One half now, one half in a drawer

Our heart patients did not fill in this sheet. We use the answers of students at
a medical university in China who did, online, in 2021.[^1] Nothing here is
about patients.

The first lines clean the file, as in
[You Cannot Weigh Sadness](/lectures/stats-in-psych/constructs/). Then the
students are cut into two halves at random.

We look at `explore`, 1,594 students, as
freely as we like. `confirm` goes into a drawer. Whatever we find today was
shaped by these particular students, chance and all. To test it we need students
who had no part in shaping it, and that is the work of the next chapter.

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

Start with a picture of how each of the 23 questions goes with
each other one. There are 253 pairs. Each cell shows a
correlation times 100, so 45 means 0.45. The darker the cell, the higher the
number, and the lines separate the three questionnaires.

<figure id="fig-heat">
<img src="figures/fig-heat-1.svg" alt="Square grid of 23 by 23 numbered cells, darker where the number is higher. All numbers are positive. The darkest block is among the seven anxiety questions, a second block among the seven insomnia questions, and the nine depression questions form a paler block that is hard to tell from their links with anxiety." loading="lazy">
<figcaption>Figure 1: Correlations, times 100, among the 23 questions in the explore half of the students. Lines separate PHQ-9, GAD-7 and ISI.</figcaption>
</figure>

Every number is positive. A student who reports more of one trouble tends to
report more of the others, which speaks for "one distress". Yet there are darker
blocks in <a href="#fig-heat" class="quarto-xref">Figure 1</a>, which speaks for "several".

The quick answer is "three questionnaires, so three things". That is what the
authors of the questionnaires set out to ask. It need not be what the answers
did. Average the correlations block by block.

The depression questions agree with each other at
0.40 on average, and with the anxiety
questions at 0.40. These averages show no
border between those two. Sorting 253 pairs
by eye will not settle it.

You may think of
[principal component analysis](/lectures/artificial-intelligence/algorithms/#seven-dimensions-on-a-flat-page).
It summarises *all* the variation in the answers, including what each question
keeps to itself. We want to explain only what the questions **share**, which is
another question.

{{% lectures/code %}}

``` r
library(ggplot2)
R <- cor(x)
cells <- as.data.frame(as.table(R), responseName = "r")
cells$r[cells$Var1 == cells$Var2] <- NA
ggplot(cells, aes(factor(Var1, items),
                  factor(Var2, rev(items)), fill = r)) +
  geom_tile() +
  geom_text(aes(label = round(100 * r), colour = r > 0.45),
            size = 2.5, na.rm = TRUE) +
  geom_vline(xintercept = c(9.5, 16.5)) +
  geom_hline(yintercept = c(7.5, 14.5)) +
  scale_fill_gradient(low = "white", high = "#0b5a61",
                      na.value = "grey90") +
  scale_colour_manual(values = c("#161c26", "white")) +
  guides(fill = "none", colour = "none") +
  labs(x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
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
pulls several answers at once. How strongly it pulls one question is that
question's **loading**, a number usually between \(-1\) and 1. What no factor
accounts for is the question's own part, its **uniqueness**. It holds both what
is special about the question and plain noise. With three winds,

$$\text{answer} = l_1 F_1 + l_2 F_2 + l_3 F_3 + \text{own part}$$

where each \(F\) is a student's strength of one hidden thing and each \(l\) is
this question's loading on it. All answers are first put on the same scale
(mean 0, standard deviation 1). **Exploratory** factor analysis (EFA) lets every
question load on every factor and sees what comes out. The choices along the
way, how to extract, how many factors and how to turn them, each change the
result. A review found that researchers often make them badly.[^2]

## How many winds?

Each factor comes with an **eigenvalue**, roughly how many questions' worth of
shared variation it carries. Drawn in order, they fall steeply and then level
off, like the rubble (the *scree*) at the foot of a cliff. But even pure random
numbers give eigenvalues above zero. **Parallel analysis** therefore makes data
with no factors at all, of the same size, and keeps only the factors that beat
them.[^3]

<figure id="fig-scree">
<img src="figures/fig-scree-1.svg" alt="Two lines across factors 1 to 10. The students' line, solid with circles, falls steeply from above the frame to 1.3 and 0.6, then flattens, and crosses the dashed line of random data, with triangles, between the fifth and the sixth factor." loading="lazy">
<figcaption>Figure 2: Scree plot for the 23 questions of students in the explore half, with the average of random data of the same size. The first factor lies above the frame.</figcaption>
</figure>

One factor towers over the rest, then comes the bend. `fa.parallel()` counts the
factors that beat 95 in 100 of the random data sets (the dashed line of
<a href="#fig-scree" class="quarto-xref">Figure 2</a> shows their average), and says 5.

Take that as advice. The same function also counts 2
"components". These come from the eigenvalues of the plain correlation matrix,
which is how Horn first proposed the test. The third of them is a near tie with
the random data, and with most other seeds that count is 3. The advice also
depends on how many students answered. With more, random data become flatter, and ever smaller
leftovers beat them. Here are five random groups of 300 from our half.

With 300 students the advice is 3 or 4,
with 1,594 it is 5. In a large
clinical sample of 22,362 patients, parallel analysis mostly found four factors
in the PHQ-9 alone.[^4] A factor can be more than chance and still too
small to mean much.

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
  labs(x = "Factor", y = "Eigenvalue", colour = NULL,
       shape = NULL, linetype = NULL)
```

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

So we fit three, four and five, and list for each factor the questions that load
0.3 or more on it. `rotate` is explained in a moment, and `fm = "minres"` looks
for the loadings that leave the smallest correlations unexplained.

The last line is the share of the answers' variation that the factors explain.
It climbs only from 49% with
three to 53% with five. `psych`
calls the factors MR1, MR2 and so on. In the three-factor solution MR1 holds the
anxiety questions, MR2 the sleep questions and MR3 the first depression
questions.

The fourth factor cuts the ISI nearly in two. Questions 5 to 7 (whether the
poor sleep interferes, shows and worries) get a factor of their own, apart from
the trouble with the night itself. Question 7 belongs to both. The fifth is a
stub. Only one question,
phq8 (slow or restless), reaches 0.3 on it. A factor with
fewer than three questions is generally weak and unstable.[^5]

Now the honest part. The five-factor solution has virtues. Its anxiety factor is
exactly the GAD-7, and its depression factor holds
8 of the nine
PHQ-9 questions. In the three-factor solution, PHQ-9 questions 6 to 9 sit with
anxiety. A reader who chose four or five would not be wrong.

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

The factors can be turned, like a map in your hands. Turning changes no street
and no distance. It only makes the map easier to read. In factor analysis this
is **rotation**: the factors explain exactly as much as before, and the loadings
move so that each question leans mainly on one.

**Varimax**, long popular, keeps the factors at right angles, which means
uncorrelated. **Oblimin** is *oblique*: it lets them correlate. Moods do not come
in sealed boxes, so we let them, and then look how much they do.

The first table holds the correlations between the factors:
0.61, 0.56 and
0.43. That is a lot. Varimax pretends they are
all 0. The shared part has to go somewhere, so it leaks into small loadings
everywhere. "Cannot stop worrying" (`gad2`) is a clear one-factor question under
oblimin and spreads over three under varimax. A second loading of 0.2 or more
appears in 8 questions with oblimin and in
22 with varimax. If factors really are
uncorrelated, oblimin finds that too, as Costello and Osborne point out.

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

Now we name the factors, after looking at what loads on them. The table puts
each question under its largest loading. `own` is the uniqueness.

<div class="table-scroll">

| item | asks                       | low_mood | anxiety | insomnia |  own |
|:-----|:---------------------------|---------:|--------:|---------:|-----:|
| phq1 | little interest            |     0.64 |    0.11 |     0.09 | 0.43 |
| phq4 | tired                      |     0.63 |    0.13 |     0.13 | 0.38 |
| phq2 | feeling down               |     0.54 |    0.29 |     0.01 | 0.45 |
| phq5 | appetite                   |     0.30 |    0.26 |     0.14 | 0.66 |
| gad5 | restless                   |    -0.16 |    0.81 |    -0.02 | 0.48 |
| gad4 | trouble relaxing           |     0.00 |    0.75 |     0.05 | 0.39 |
| gad2 | cannot stop worrying       |     0.10 |    0.72 |    -0.03 | 0.42 |
| gad3 | worrying too much          |     0.12 |    0.67 |     0.03 | 0.41 |
| gad6 | irritable                  |     0.10 |    0.66 |     0.05 | 0.43 |
| gad7 | afraid                     |    -0.02 |    0.63 |     0.05 | 0.58 |
| gad1 | nervous                    |     0.26 |    0.48 |     0.06 | 0.51 |
| phq6 | feeling a failure          |     0.34 |    0.44 |     0.04 | 0.49 |
| phq8 | slow or restless           |     0.11 |    0.42 |     0.08 | 0.71 |
| phq9 | better off dead, self-harm |     0.08 |    0.39 |     0.05 | 0.77 |
| phq7 | concentration              |     0.22 |    0.36 |     0.12 | 0.64 |
| isi1 | falling asleep             |    -0.02 |   -0.04 |     0.83 | 0.36 |
| isi4 | dissatisfied               |     0.10 |   -0.07 |     0.78 | 0.39 |
| isi7 | worried                    |     0.02 |    0.03 |     0.75 | 0.39 |
| isi2 | staying asleep             |    -0.20 |    0.15 |     0.72 | 0.45 |
| phq3 | sleep                      |     0.28 |   -0.03 |     0.60 | 0.45 |
| isi3 | waking early               |    -0.17 |    0.17 |     0.52 | 0.67 |
| isi5 | interferes                 |     0.22 |    0.04 |     0.50 | 0.58 |
| isi6 | noticeable                 |     0.06 |    0.14 |     0.40 | 0.71 |

</div>
<figure id="fig-loadings">
<img src="figures/fig-loadings-1.svg" alt="Three panels of horizontal bars ending in points, one per factor. On low mood, the long bars belong to depression questions 1, 2 and 4. On anxiety, to the seven anxiety questions, with depression questions 6 to 9 shorter. On insomnia, to the seven sleep questions and depression question 3." loading="lazy">
<figcaption>Figure 3: Loadings of the 23 questions on three obliquely rotated factors, students in the explore half. The dashed line marks 0.3.</figcaption>
</figure>

Item 9 asks about thoughts of being better off dead or of hurting oneself. In a
real clinic an answer above 0 to it is followed up by a person the same day,
whatever its loading.

Read the table factor by factor, with <a href="#fig-loadings" class="quarto-xref">Figure 3</a> beside it.

- **Insomnia** is the cleanest. All seven ISI questions load on it.
- **Anxiety** takes all seven GAD-7 questions.
- The third factor rests on **little interest, feeling down and tired**. We call
  it *low mood*, on purpose a smaller word than depression.
- PHQ-9 questions 6 to 9 lean towards anxiety, weakly. This is the part that
  moved when we changed the number of factors.

Costello and Osborne call a question that loads 0.32 or more on two factors a
**cross-loading**. Here that is
phq6, feeling a failure,
which belongs a bit to both anxiety and low mood.

Some questions are **weak**: the factors explain less than 40% of them, a line
the same authors use. They are
phq5, phq7, phq8, phq9, isi3, isi6. A weak question is
not a bad one. It may ask about something that no other question shares, and a
clinician may still want the answer.

Now savour one line. `phq3` is the PHQ-9's question on sleep. It was printed in
a depression questionnaire, but it loads
0.60 on insomnia and
0.28 on low mood. The answers put it with
the other sleep questions. Its largest loading stayed there with four and five
factors too, though the pull from low mood grew a little. Nobody told the analysis what any question says. Poor sleep is a symptom of
depression and also a complaint of its own, and we carry this question to the
next chapter.

{{% lectures/code %}}

``` r
asks <- c("little interest", "feeling down", "sleep", "tired",
  "appetite", "feeling a failure", "concentration",
  "slow or restless", "better off dead, self-harm",
  "nervous", "cannot stop worrying", "worrying too much",
  "trouble relaxing", "restless", "irritable", "afraid",
  "falling asleep", "staying asleep", "waking early",
  "dissatisfied", "interferes", "noticeable", "worried")
L <- unclass(three$loadings)
colnames(L) <- c("anxiety", "insomnia", "low_mood")
tab <- data.frame(item = items, asks = asks,
  round(L[, c("low_mood", "anxiety", "insomnia")], 2),
  own = round(three$uniquenesses, 2))
tab <- tab[order(c(2, 3, 1)[max.col(L)], -apply(L, 1, max)), ]
knitr::kable(tab, row.names = FALSE)
```

``` r
long <- data.frame(item = factor(paste(items, asks),
    rev(paste(items, asks))),
  sheet = sheet,
  loading = c(L[, "low_mood"], L[, "anxiety"], L[, "insomnia"]),
  factor = factor(rep(c("low mood", "anxiety", "insomnia"),
    each = 23), c("low mood", "anxiety", "insomnia")))
ggplot(long, aes(loading, item, shape = sheet, colour = sheet)) +
  geom_vline(xintercept = 0.3, linetype = "dashed") +
  geom_segment(aes(xend = 0, yend = item)) +
  geom_point(size = 2.5) +
  facet_wrap(~factor) +
  scale_colour_manual(
    values = c("#0f7981", "#8a4b00", "#161c26")) +
  labs(x = "Loading", y = NULL, shape = NULL, colour = NULL)
```

{{% /lectures/code %}}

## Answers that come in steps

The answers are not measurements on a ruler. They are steps, and most students
stand on the lowest one.

Between 43% and
93% answer 0, depending on the question. So
we check our choices in two ways. The first is the extraction. Maximum
likelihood (`fm = "ml"`) is the other common method, and it assumes bell-shaped
answers. For answers far from that, Costello and Osborne advise principal axis
factoring, to which minres is a close relative.

It hardly matters: no loading differs by more than that. The second check matters
more. Ordinary correlations between such lopsided steps come out low. A **polychoric
correlation** supposes a smooth quantity behind each set of steps and estimates
the correlation of those. One argument to `fa()` asks for it.

`psych` warns here, and our page hides it: not all questions have the same number
of answers, and some pairs of answers occurred in no student, so it added a
little to the empty cells. The broad picture stays. The sleep questions, `phq3`
among them, hold together, and so do the anxiety questions. But
phq2 and phq5 change sides, from low mood to
anxiety. Both sit near the fence in either version. The factor correlations rise
as well, up to 0.69. So the
border between low mood and anxiety is drawn faintly: questions cross it when
the method changes.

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

## A question for the stress scale

[The first chapter](/lectures/stats-in-psych/constructs/) left a doubt. Question
12 of the 14-question stress scale, thinking about things you have to
accomplish, did not go with the rest. Half of that scale is worded as trouble,
half as coping (already reversed in the file). We ask for one factor, then two.

With one factor, `pss12` loads
-0.06: it shares almost nothing with what
the others share. With two, MR2 gathers exactly the seven positively worded
questions, 4 to 7, 9, 10 and 13, and MR1 those worded as trouble. `pss12` goes a
little with the trouble questions, and a little with feeling able. The split
follows the wording. It may be only wording, or feeling overwhelmed and feeling
able may be two things. These answers cannot tell which. The scale stays as
published, `pss12` included.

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

## What a factor is not

A factor is a pattern in the answers. The analysis did not find three disorders,
or three places in the brain. It does not sort students into groups. It gave us
columns of numbers, and **the names are ours**. Another reader might call the
third factor "loss of energy".

The **common misreading** is "factor analysis proved that there are three
disorders". A second one treats a factor's score for one student as exact.

These numbers say how much of each factor an estimated score can recover, at
best 1. Low mood, with few strong questions, does worst. A score is an estimate
with error, as in [Ask Again Tomorrow](/lectures/stats-in-psych/reliability/).

Does this forbid adding up the PHQ-9? No. The study of 22,362 patients found
more than one factor in both the PHQ-9 and the GAD-7, closely correlated, and
still judged their sum scores justified as measures of severity.

{{% lectures/code %}}

``` r
setNames(round(three$R2.scores, 2), colnames(L))
```

     anxiety insomnia low_mood 
        0.90     0.90     0.81 

{{% /lectures/code %}}

## The sentence for a paper

Name the method, the rotation, the rule for the number and the sample. These are
the choices that Fabrigar and others ask authors to think about, and a reader
needs them to disagree.

> In a random half of the sample
> (*n* = 1,594 students), we ran an exploratory
> factor analysis of the 23 items of the PHQ-9, GAD-7 and ISI
> (minimum residual extraction, oblimin rotation, Pearson correlations).
> Parallel analysis suggested 5 factors; we retained three for
> interpretability (anxiety, insomnia, low mood; factor correlations
> 0.43 to
> 0.61), explaining
> 49% of item variance. The
> PHQ-9 sleep item loaded mainly on insomnia.

## What we tell the psychologist

Several, and close relatives. The sleep questions sort most cleanly. Worry and
low mood can be told apart, but not by a sharp line, and several of the
depression questions fall on the border. Three is our choice among defensible
ones, made with three questionnaires in our hands.

And there is the catch. We found this structure by looking. Anyone can find one
by looking. The drawer is still shut, and
1,594 students wait in it. Before we open
it, we must write down what we expect to find. That is
[Now Commit to It](/lectures/stats-in-psych/cfa/).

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
