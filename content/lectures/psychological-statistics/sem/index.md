---
title: Arrows Between Things Unseen
description: >-
  Stress, sleep, anxiety and mood, each measured by questions that carry noise.
  A structural equation model measures them and connects them in one step, and
  then shows that arrows turned round fit just as well.
date: 2023-09-30T00:00:00.000Z
weight: 140
tags:
  - psychology
  - lavaan
  - sem
  - r
math: true
aliases:
  - /lectures/stats-in-psych/sem/
  - /lectures/stats-in-psych/sem/slide/
params:
  kind: lecture
---


Stress, sleep, anxiety and mood are written on a napkin in the canteen of our
heart clinic, and three people are drawing arrows between them. The doctor, who
knows the medicine, draws one from stress to sleep and from sleep to everything
else. The director, who pays for treatment, sends every arrow out of stress,
because one cause would be cheaper to treat. The psychologist, who wants to know
how people feel, draws one backwards, from low mood to sleep. "Have you never
lain awake feeling bad?"

You look after the clinic's numbers (the
[first chapter](/lectures/psychological-statistics/constructs/) tells how the
team met), so you are asked which napkin the data prefer. The plainest version
of the question is whether poor sleep brings low mood or low mood spoils sleep.

The folder of heart patients has nothing on either. The answers come instead
from students at a medical university in China who answered online in
2021.[^1] Their four questionnaires ask about symptoms of depression (our
"mood"), anxiety, insomnia (our "sleep") and stress, and the scores screen for
symptoms without diagnosing anything. Each student answered once. This is a
**cross-section**, like a single photograph, and no arrow in this chapter is
proven to be a cause.

## Draw it with the totals

The obvious start is to add up each questionnaire into a **sum score** and to
draw arrows between the four totals. We choose one napkin, in which stress feeds
insomnia, stress and insomnia feed anxiety, and all three feed depression. A
model that puts numbers on such a drawing is a **path model**, as in
[What Carries the Effect?](/lectures/psychological-statistics/path/). We fit it to
1,594 students, the half set aside for
testing, without the careless answers
([You Cannot Weigh Sadness](/lectures/psychological-statistics/constructs/) says how).

To compare questionnaires we count in **standard deviations**, where one is a
typical distance of a student from the average. Take two students equal in
stress and one standard deviation apart in insomnia. On average they are
0.35 standard deviations apart in anxiety, and that is
the number on the arrow from insomnia to anxiety (plausible values
0.29 to 0.40,
a 95% confidence interval). It looks finished, and the doctor nods.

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
nrow(confirm)
```

    [1] 1594

``` r
library(lavaan)
sums_path <- '
  isi ~ stress
  gad ~ stress + isi
  phq ~ stress + isi + gad
'
pa <- sem(sums_path, data = confirm, estimator = "MLR")
paths_of <- function(fit) { # the arrows, standardised
  s <- standardizedSolution(fit)
  s <- s[s$op == "~", ]
  data.frame(from = s$rhs, to = s$lhs,
             std = round(s$est.std, 2),
             low = round(s$ci.lower, 2),
             high = round(s$ci.upper, 2))
}
paths_of(pa)
```

        from  to  std  low high
    1 stress isi 0.52 0.48 0.55
    2 stress gad 0.42 0.38 0.47
    3    isi gad 0.35 0.29 0.40
    4 stress phq 0.22 0.18 0.26
    5    isi phq 0.25 0.20 0.30
    6    gad phq 0.49 0.44 0.54

{{% /lectures/code %}}

## Noise moves the arrows

A total carries noise from a question misread, a bad morning or a box ticked in
haste.
[Ask Again Tomorrow](/lectures/psychological-statistics/reliability/) showed that noise
weakens the link between two scores. With several arrows it does something more
awkward. To see it, we add invented noise, as large as the score's own spread,
to every student's stress total, and fit the same drawing again.

{{% lectures/table %}}
<div class="table-scroll">

| Arrow                  | As answered | Noisy stress |
|:-----------------------|------------:|-------------:|
| Stress to insomnia     |        0.52 |         0.38 |
| Stress to anxiety      |        0.42 |         0.23 |
| Insomnia to anxiety    |        0.35 |         0.48 |
| Stress to depression   |        0.22 |         0.14 |
| Insomnia to depression |        0.25 |         0.28 |
| Anxiety to depression  |        0.49 |         0.55 |

</div>
<!--slot-->
Noise in the stress score alone also changes arrows between other things.
{{% /lectures/table %}}

The arrows out of stress shrank, as expected. But the arrow from insomnia to
anxiety **grew**, although we did not touch a single answer about sleep or
anxiety.

Think of a leaky filter. Comparing students who are equal in stress is meant to
filter stress out first. With a noisy stress score the filter leaks, and what
leaks through is credited to insomnia. The scores we started with are noisy
too, only less, so some of our arrows are probably too small and others too
large.

{{% lectures/code %}}

``` r
set.seed(2026) # the noise is invented
loose <- confirm
loose$stress <- loose$stress +
  rnorm(nrow(loose), sd = sd(loose$stress))
pa_loose <- sem(sums_path, data = loose, estimator = "MLR")
data.frame(paths_of(pa)[c("from", "to")],
           as_is = paths_of(pa)$std,
           noisy = paths_of(pa_loose)$std)
```

        from  to as_is noisy
    1 stress isi  0.52  0.38
    2 stress gad  0.42  0.23
    3    isi gad  0.35  0.48
    4 stress phq  0.22  0.14
    5    isi phq  0.25  0.28
    6    gad phq  0.49  0.55

{{% /lectures/code %}}

## Measure first, then connect

The cure is to treat stress as a **hidden thing**, also called a factor. Nobody
can see it, but each of several questions catches a part of it. What the
questions share is our measure of stress, and what belongs to one question alone
is left behind as noise. A **structural equation model**, or SEM, fits two
models together. The **measurement model** says which questions measure which
hidden thing. The **structural model** is a path model between the hidden
things.

<figure id="fig-idea">
<img src="figures/fig-idea-1.svg" alt="A diagram with four ovals at the corners of a square: Stress top left, Insomnia top right, Anxiety bottom left and Depression bottom right. Each oval has thin arrows to three small squares of question names. One square, phq3, receives arrows from both Insomnia and Depression. Thick arrows join the ovals: from Stress to the other three, from Insomnia to Anxiety and Depression, and from Anxiety to Depression." loading="lazy">
<figcaption>Figure 1: The model in outline. Squares are questions, and grey lines show what each one measures. Teal arrows between the hidden things are the path model. Only a few of the 29 questions are drawn.</figcaption>
</figure>

James Anderson and David Gerbing recommended **two steps**: get the measurement
model right first, then add the arrows.[^2] If both go in at once and the
fit is poor, you cannot tell whether the questions or the arrows are to blame.

{{% lectures/deeper %}}
Which questions measure what, and how well
<!--slot-->

Depression, anxiety and insomnia are measured by their own questionnaires, with
one exception. The third depression question asks about sleep, so it counts for
insomnia too, as settled in [Now Commit to It](/lectures/psychological-statistics/cfa/).

Stress needs a choice. Seven questions of the stress scale are worded as trouble
and seven as coping. The seven on coping gather into a second factor that
follows the wording, and question 12 stands apart: see
[How Many Things Are We Asking?](/lectures/psychological-statistics/efa/). So stress is
measured by the six questions worded as trouble that behave. In the model, the
factors get a capital letter, to tell the hidden thing from the total.

`MLR` is maximum likelihood with a correction for answers that are far from a
bell curve. The robust CFI is 0.930, the RMSEA
0.052 and the SRMR 0.039. By
the usual guide numbers this is a lukewarm fit that we can work with, not a good
one.

The chapter on [reliability](/lectures/psychological-statistics/reliability/) promised to
build a correction for noise into the model. Here it is, checked by hand on the
six stress questions and anxiety.

The two totals correlate at 0.70. Divided by the square root of the two
reliabilities (Cronbach's alpha), this becomes
0.82. The model says
0.84 for the hidden things, so
the correction by hand and the model nearly agree.

{{% lectures/code %}}

``` r
measure <- '
  Stress     =~ pss1 + pss2 + pss3 + pss8 + pss11 + pss14
  Depression =~ phq1 + phq2 + phq3 + phq4 + phq5 +
                phq6 + phq7 + phq8 + phq9
  Anxiety    =~ gad1 + gad2 + gad3 + gad4 + gad5 + gad6 + gad7
  Insomnia   =~ isi1 + isi2 + isi3 + isi4 + isi5 + isi6 +
                isi7 + phq3
'
m1 <- cfa(measure, data = confirm, estimator = "MLR",
          std.lv = TRUE)
```

``` r
fit_row <- function(fit) {
  m <- fitMeasures(fit, c("chisq.scaled", "df.scaled",
    "cfi.robust", "rmsea.robust", "srmr"))
  names(m) <- c("chisq", "df", "cfi", "rmsea", "srmr")
  round(m, 3)
}
fit_row(m1)
```

       chisq       df      cfi    rmsea     srmr 
    1380.565  370.000    0.930    0.052    0.039 

``` r
round(lavInspect(m1, "cor.lv"), 2)
```

               Stress Dprssn Anxity Insomn
    Stress       1.00                     
    Depression   0.84   1.00              
    Anxiety      0.84   0.86   1.00       
    Insomnia     0.63   0.67   0.62   1.00

``` r
alpha_of <- function(x) {
  k <- ncol(x)
  k / (k - 1) * (1 - sum(apply(x, 2, var)) / var(rowSums(x)))
}
six <- paste0("pss", c(1, 2, 3, 8, 11, 14))
confirm$stress6 <- rowSums(confirm[six])
r <- cor(confirm$stress6, confirm$gad)
rel <- c(alpha_of(confirm[six]),
         alpha_of(confirm[paste0("gad", 1:7)]))
round(c(sums = r, corrected = r / sqrt(prod(rel))), 2)
```

         sums corrected 
         0.70      0.82 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Step one passes, but only just. A score called CFI says how well the model
accounts for the way the answers go together. It runs up to 1, and 0.95 or more
is usually called good. Ours is 0.930, enough to work
with and no more. Stress and anxiety, as hidden things, now go together at
0.84, where 0 means no link and
1 a perfect one (their **correlation**). The totals that a
clinic would add up correlate at only 0.60.
Part of that gap is the choice of stress questions, and part is noise.

{{% lectures/code %}}

``` r
library(ggplot2)
at <- data.frame(
  name = c("Stress", "Insomnia", "Anxiety", "Depression"),
  x = c(0, 3, 0, 3), y = c(2, 2, 0, 0)) # a square
rx <- 0.55 # half the width and the height of an oval
ry <- 0.24
place <- function(d, rx = 0.55) { # where each arrow runs
  i <- match(d$from, at$name)
  j <- match(d$to, at$name)
  dx <- at$x[j] - at$x[i]
  dy <- at$y[j] - at$y[i]
  edge <- 1 / sqrt((dx / rx)^2 + (dy / ry)^2)
  d$x <- at$x[i] + edge * dx
  d$y <- at$y[i] + edge * dy
  d$xend <- at$x[j] - edge * dx
  d$yend <- at$y[j] - edge * dy
  # the two diagonals cross, so their numbers sit off centre
  part <- ifelse(dx != 0 & dy != 0, 0.3, 0.5)
  a <- pmin(i, j)
  b <- pmax(i, j)
  d$lx <- at$x[a] + part * (at$x[b] - at$x[a])
  d$ly <- at$y[a] + part * (at$y[b] - at$y[a])
  # on a level arrow the number sits outside the square
  d$ly <- d$ly + ifelse(dy == 0, sign(at$y[i] - 1) * 0.19, 0)
  d
}
angle <- seq(0, 2 * pi, length.out = 60)
ovals_of <- function(rx) do.call(rbind, lapply(1:4, function(k)
  data.frame(name = at$name[k], x = at$x[k] + rx * cos(angle),
             y = at$y[k] + ry * sin(angle))))
head_of <- arrow(length = unit(8, "pt"), type = "closed")
no_axes <- theme(axis.text = element_blank(),
  axis.title = element_blank(),
  panel.grid.major = element_blank())

links_drawn <- place(data.frame(
  from = c("Stress", "Stress", "Stress", "Insomnia",
           "Insomnia", "Anxiety"),
  to = c("Insomnia", "Anxiety", "Depression", "Anxiety",
         "Depression", "Depression")))
# three questions for each hidden thing
boxes <- data.frame(
  of = rep(c("Stress", "Insomnia", "Anxiety", "Depression"),
           each = 3),
  x = rep(c(-0.95, 3.95, -0.95, 3.95), each = 3),
  y = rep(c(2, 2, 0, 0), each = 3) + c(0.45, 0, -0.45))
sleep <- data.frame(of = c("Insomnia", "Depression"),
                    x = 3.62, y = 1) # the question on two
tails <- rbind(boxes, sleep)
tails$x0 <- at$x[match(tails$of, at$name)]
tails$y0 <- at$y[match(tails$of, at$name)]
ggplot() +
  geom_segment(aes(x0, y0, xend = x, yend = y), data = tails,
               colour = "#9a9fa6") +
  geom_segment(aes(x, y, xend = xend, yend = yend),
    data = links_drawn, colour = "#0f7981", linewidth = 1.2,
    arrow = head_of) +
  geom_polygon(aes(x, y, group = name), data = ovals_of(rx),
               fill = "white", colour = "#0f7981") +
  geom_point(aes(x, y), data = boxes, shape = 22, size = 4,
             fill = "white", colour = "#6b7078") +
  geom_text(aes(x, y, label = name), data = at) +
  geom_label(aes(x, y), label = "sleep\nquestion",
             data = sleep[1, ], fill = "white",
             label.r = unit(0, "pt")) +
  no_axes
```

{{% lectures/then %}}
Which questions measure what, and how well
{{% /lectures/then %}}
{{% /lectures/code %}}

## The arrows between hidden things

<figure id="fig-model">
<img src="figures/fig-model-1.svg" alt="Four ovals at the corners of a square, Stress top left, Insomnia top right, Anxiety bottom left and Depression bottom right, joined by six arrows with numbers. The largest are Stress to Anxiety 0.74, Stress to Insomnia 0.63 and Anxiety to Depression 0.50. Smaller are Stress to Depression 0.32, Insomnia to Depression 0.16 and Insomnia to Anxiety 0.15." loading="lazy">
<figcaption>Figure 2: The same napkin between hidden things, without the questions. Each number is the strength of its arrow, in standard deviations; thicker means larger.</figcaption>
</figure>

Read the largest arrow first. Two students equal in insomnia and one standard
deviation apart in stress are, on average,
0.74 standard deviations apart in anxiety. Stress also has its own arrow to depression,
0.32 (95% interval 0.21 to
0.42). Insomnia adds little, to anxiety or to depression, though
all six arrows are clearly away from 0.

Arrows can also be chained. Stress to anxiety to depression is an **indirect
path**. Students higher in stress are higher in anxiety, and higher anxiety goes
with higher depression. The drawing splits the
0.84 between stress and
depression into such routes, and a box further down adds them up. A route is a
way along the arrows as we drew them, not a process that anyone has watched.

{{% lectures/code %}}

``` r
links <- '
  Insomnia   ~ s_i * Stress
  Anxiety    ~ s_a * Stress + i_a * Insomnia
  Depression ~ s_d * Stress + i_d * Insomnia + a_d * Anxiety
  through_anxiety := s_a * a_d
  through_sleep   := s_i * i_d
  through_both    := s_i * i_a * a_d
  total := s_d + through_anxiety + through_sleep + through_both
'
m2 <- sem(paste(measure, links), data = confirm,
          estimator = "MLR", std.lv = TRUE)
```

``` r
est <- parameterEstimates(m2, standardized = TRUE)
shown <- est[est$op == "~",
             c("lhs", "rhs", "est", "se", "z", "std.all")]
print(format(shown, digits = 2), row.names = FALSE)
```

            lhs      rhs  est    se    z std.all
       Insomnia   Stress 0.81 0.048 17.1    0.63
        Anxiety   Stress 1.38 0.090 15.4    0.74
        Anxiety Insomnia 0.22 0.054  4.0    0.15
     Depression   Stress 0.72 0.126  5.7    0.32
     Depression Insomnia 0.28 0.060  4.8    0.16
     Depression  Anxiety 0.60 0.081  7.5    0.50

``` r
round(lavInspect(m2, "r2")[c("Insomnia", "Anxiety",
                             "Depression")], 2)
```

      Insomnia    Anxiety Depression 
          0.40       0.71       0.80 

``` r
draw <- function(d, rx = 0.55) { # d: from, to, std, low, high
  d <- place(d, rx)
  d$size <- abs(d$std)
  d$zero <- ifelse(d$low < 0 & d$high > 0,
                   "interval includes 0", "interval excludes 0")
  if (is.null(d$turned)) d$turned <- FALSE
  one <- function(rows, colour, type) geom_segment(
    aes(x, y, xend = xend, yend = yend, linewidth = size,
        linetype = zero), data = rows, colour = colour,
    arrow = arrow(length = unit(8, "pt"), type = type))
  ggplot() +
    one(d[!d$turned, ], "#0f7981", "open") +
    one(d[d$turned, ], "#8a4b00", "closed") +
    geom_polygon(aes(x, y, group = name), data = ovals_of(rx),
                 fill = "white", colour = "#484d54") +
    geom_text(aes(x, y, label = name), data = at) +
    geom_label(aes(lx, ly, label = sprintf("%.2f", std)),
               data = d, fill = "white") +
    scale_linewidth(range = c(0.4, 2), limits = c(0, 1),
                    guide = "none") +
    scale_linetype_manual(values = c(
      "interval excludes 0" = "solid",
      "interval includes 0" = "dashed"), guide = "none") +
    coord_cartesian(xlim = c(-rx - 0.05, 3.05 + rx),
                    ylim = c(-0.35, 2.35)) +
    no_axes
}
draw(paths_of(m2))
```

{{% /lectures/code %}}

## A perfect fit that means nothing

You might expect the fit to say whether the arrows are right.

Four hidden things make six pairs, and we drew one arrow for each. The drawing
rules nothing out, so there is nothing the data could object to. Such a drawing is called **saturated**.

{{% lectures/takeaway %}}

The CFI is 0.930 without the arrows and
0.930 with them, so it judges the questions and says
nothing about which way the arrows run.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
rbind(measurement = fit_row(m1), with_arrows = fit_row(m2))
```

                   chisq  df  cfi rmsea  srmr
    measurement 1380.565 370 0.93 0.052 0.039
    with_arrows 1380.565 370 0.93 0.052 0.039

{{% /lectures/code %}}

## What the totals got wrong

Now for the leaky filter. <a href="#fig-sums" class="quarto-xref">Figure 3</a> adds a third version in between: totals
with exactly the six stress questions that the hidden factor uses.

<figure id="fig-sums">
<img src="figures/fig-sums-1.svg" alt="A dot chart with one row for each of six arrows and three markers per row: totals with 14 stress questions, totals with six stress questions, and hidden things. For the three arrows from stress, the sum of 14 questions is lowest, the sum of six questions in between or close to it, and the hidden things highest. For the two arrows from insomnia to anxiety and depression the order is reversed: the values between hidden things, about 0.15, are lowest. For anxiety to depression all three lie near 0.45 to 0.50." loading="lazy">
<figcaption>Figure 3: The same six arrows from three models, with 95% intervals. Totals make the arrows from stress too weak and those from insomnia too strong.</figcaption>
</figure>

The two arrows from insomnia were **too large** in the totals, with
0.35 to anxiety against
0.15 between the hidden things. The arrows
from stress were **too small**, the one to anxiety by far the most:
0.42 against
0.74. More than half of the doctor's arrow from
sleep to anxiety is gone, and we read most of that loss as stress which the
totals had failed to hold equal. This cure is only as good as the measurement
model. Noise that two questions share, unknown to the model, stays in.

{{% lectures/code %}}

``` r
six_path <- gsub("stress", "stress6", sums_path)
pa6 <- sem(six_path, data = confirm, estimator = "MLR")
kinds <- c("totals, 14 stress questions",
           "totals, 6 stress questions",
           "hidden things")
plain <- c(isi = "Insomnia", gad = "Anxiety", phq = "Depression",
           stress = "Stress", stress6 = "Stress")
tidy <- function(fit, kind) {
  p <- paths_of(fit)
  if (kind != kinds[3]) {
    p$from <- unname(plain[p$from])
    p$to <- unname(plain[p$to])
  }
  cbind(p, model = factor(kind, kinds))
}
all3 <- rbind(tidy(pa, kinds[1]), tidy(pa6, kinds[2]),
              tidy(m2, kinds[3]))
all3$arrow <- paste(all3$from, "to", tolower(all3$to))
all3$arrow <- factor(all3$arrow, rev(unique(all3$arrow)))
# the three versions of one arrow sit a little above each other
all3$row <- as.numeric(all3$arrow) -
  0.22 * (as.numeric(all3$model) - 2)
ggplot(all3, aes(std, row, colour = model, shape = model)) +
  geom_pointrange(aes(xmin = low, xmax = high), size = 0.5) +
  scale_y_continuous(breaks = 1:6,
                     labels = levels(all3$arrow)) +
  scale_colour_manual(values = c("#8a4b00", "#6b7078",
                                 "#0f7981")) +
  labs(x = "Strength of the arrow", y = NULL,
       colour = NULL, shape = NULL) +
  guides(colour = guide_legend(ncol = 1),
         shape = guide_legend(ncol = 1)) +
  theme(legend.location = "plot")
```

{{% /lectures/code %}}

## Turn the arrows round

Back to the napkins, and to your question. Take only two of the four things,
insomnia and depression.

{{% lectures/walkthrough id="1" %}}
Does poor sleep bring low mood, or the other way round?
<!--slot-->

1.  The two hidden things go together at 0.67.

2.  Say that poor sleep comes first. With nothing else in the drawing, the arrow
    to low mood has the correlation itself as its strength, and gives it back.

    sleep → mood: 0.67

3.  Say that low mood comes first, and turn the arrow round.

    mood → sleep: 0.67

{{% lectures/result %}}

Both drawings explain the link completely. The data cannot say which came first.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
both <- lavInspect(m2, "cor.lv")["Insomnia", "Depression"]
round(both, 2)
```

    [1] 0.67

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The same happens with four hidden things. The psychologist wants depression to start
it all, somebody else wants anxiety and depression to change places, and a third
wants sleep first. All three drawings, and ours, fit exactly equally well. These
are **equivalent models**, and no amount of data of this kind can choose between
them.

<figure id="fig-equivalent">
<img src="figures/fig-equivalent-1.svg" alt="Four panels, each with the same four ovals and six numbered arrows. In our napkin all arrows are teal and Insomnia to Anxiety is 0.15. With depression first, arrows leave Depression for the three others, and the arrow between Insomnia and Anxiety is 0.02 and dashed. With anxiety and depression swapped, the arrow runs from Depression to Anxiety with 0.54. With sleep first, one brown arrow runs from Insomnia to Stress with 0.63 and the other numbers equal those of our napkin." loading="lazy">
<figcaption>Figure 4: Four drawings that fit the same students equally well. Brown arrows with solid heads point the other way than on our napkin. A dashed arrow has a 95% interval that includes 0.</figcaption>
</figure>

The numbers change, and so does the advice. On our napkin, the arrow from
insomnia to depression is a small 0.16.
With depression first, the arrow from depression to insomnia is
0.67. The arrow
from insomnia to anxiety drops to 0.02, with a range that
includes 0. A reader would report that "poor sleep does not add to anxiety".

{{% lectures/keynumber %}}
24
<!--slot-->

orders for four things in a row. Draw all six arrows forwards in any of them,
and the drawing fits these students exactly as well.

{{% /lectures/keynumber %}}

MacCallum and others looked at 53 published applications. Equivalent models
existed routinely, often in large numbers, and were almost always
ignored.[^3]

Since the fit cannot decide, something else has to.

- **Time.** A cause comes before its effect, so measure the same people
  repeatedly. One occasion can mislead badly about a process that runs over
  time.[^4]
- **Experiments.** Treat insomnia in half of the people, chosen by lot, and see
  what else changes.
- **Knowledge.** Some arrows are impossible, since nothing you feel today changes your
  year of birth.

None of this is in our file. And all four drawings assume that nothing outside
them, such as an illness or money worries, drives the four things.

{{% lectures/code %}}

``` r
stories <- c(
  "depression first" = '
    Insomnia ~ Depression
    Stress   ~ Depression + Insomnia
    Anxiety  ~ Depression + Insomnia + Stress',
  "anxiety and depression swapped" = '
    Insomnia   ~ Stress
    Depression ~ Stress + Insomnia
    Anxiety    ~ Stress + Insomnia + Depression',
  "sleep first" = '
    Stress     ~ Insomnia
    Anxiety    ~ Insomnia + Stress
    Depression ~ Insomnia + Stress + Anxiety')
others <- lapply(stories, function(s)
  sem(paste(measure, s), data = confirm, estimator = "MLR",
      std.lv = TRUE))
all4 <- c(list("our napkin" = m2), others)
t(sapply(all4, fit_row))
```

                                      chisq  df  cfi rmsea  srmr
    our napkin                     1380.565 370 0.93 0.052 0.039
    depression first               1380.565 370 0.93 0.052 0.039
    anxiety and depression swapped 1380.564 370 0.93 0.052 0.039
    sleep first                    1380.564 370 0.93 0.052 0.039

{{% lectures/then %}}
Does poor sleep bring low mood, or the other way round?
{{% /lectures/then %}}

``` r
pair <- function(p) paste(p$from, p$to)
ours <- pair(paths_of(m2))
quad <- do.call(rbind, lapply(names(all4), function(n) {
  p <- paths_of(all4[[n]])
  p$turned <- !pair(p) %in% ours
  p$panel <- factor(n, names(all4))
  p
}))
draw(quad, rx = 1.15) +
  facet_wrap(~panel, labeller = label_wrap_gen(20))
```

{{% /lectures/code %}}

## Bet on a missing arrow

A model can only be wrong where it claims something. Suppose somebody bets that
stress is linked to depression *only through* sleep and anxiety, with no direct
arrow. Now the data can object, and they do. If there were truly no direct
arrow, and the rest of the drawing were right, a loss of fit this large would
almost never turn up. Then ask how much it matters, because with
1,594 students a test notices small things.

{{% lectures/table %}}
<div class="table-scroll">

|                                  | With the arrow | Without |
|:---------------------------------|---------------:|--------:|
| Arrow from anxiety to depression |           0.50 |    0.75 |
| Stress with depression, rebuilt  |           0.84 |    0.78 |
| Fit (CFI)                        |          0.930 |   0.927 |

</div>
<!--slot-->
Leaving out one arrow hardly moves the fit and changes the story.
{{% /lectures/table %}}

The arrow we removed was 0.32, not a
trifle, and its work moves to anxiety. Yet the fit score barely moves, because
one missing arrow is a small matter among 29 questions. And the test speaks
about this arrow *given the direction of the others*.

{{% lectures/deeper %}}
The arrows one by one, the routes, and the test
<!--slot-->

**Four routes.** Stress is the start of the drawing, so the routes from stress to
depression add up to their correlation. Along each route, multiply the arrows.

<div class="table-scroll">

| Route from stress to depression | Strength |
|:--------------------------------|---------:|
| direct                          |     0.32 |
| through anxiety: 0.74 × 0.50    |     0.37 |
| through insomnia: 0.63 × 0.16   |     0.10 |
| through insomnia, then anxiety  |     0.05 |
| all four                        |     0.84 |

</div>

Stress to insomnia is 0.63, anxiety to
depression 0.50, insomnia to anxiety
0.15 and to depression
0.16.

**Sums against factors.** Insomnia's arrow to depression was
0.25 in the totals and is
0.16 between the hidden things. Totals of
the same six stress questions that the factor uses give stress to anxiety
0.56, so part of its growth came from leaving out
the other eight questions and much of it from noise. David Cole and Kristopher Preacher describe this: when the measures in a
path model contain error, arrows may come out too large or too small, and even a little
error can make a valid model look wrong.[^5] Factors with several questions
each are one of their remedies.

**The other drawings.** With depression first, depression feeds stress with
0.75. In the swapped drawing depression
feeds anxiety with 0.54, about as strongly
as anxiety fed depression before. "Sleep first" turns one arrow and changes no
number, yet now poor sleep produces stress.

**Reading lavaan.** In the code, `~` reads "is predicted by" and `=~` "is measured by". For the
totals, `std` is the standardised coefficient: how many standard deviations the
target differs for one standard deviation of the source, with the other sources
held equal. `low` and `high` are its 95% interval.

In the longer table for the hidden things, `lhs` is where an arrow ends and
`rhs` where it starts. `est` is in an awkward unit, because a hidden thing has
none of its own, so read `std.all`. `se` belongs to `est`, and `z` is their
ratio. All six `z` are far from 0. A label in front of an arrow (`s_i *`, stress
to insomnia) lets us multiply arrows with `:=`, and `sem()` fits both parts at
once.

`r2` is R squared for the hidden things. The arrows into depression account for
80% of the differences between students in the
depression factor, for anxiety 71% and for
insomnia 40%. Where the fits of equivalent models
differ in a last digit, that is the computer's rounding.

The model with the bet and the model without are **nested**: one is the other
with an arrow removed. `lavTestLRT()` compares them with a scaled chi-squared
difference test, which respects the correction of `MLR`. The difference is
39.6 on 1 degree of freedom.

{{% /lectures/deeper %}}

It also pays to try a reasonable rival measurement model.
[Now Commit to It](/lectures/psychological-statistics/cfa/) has one, which moves four of
the nine depression questions to anxiety.

It fits just as well, with a CFI of 0.930, and the arrow from
anxiety to depression becomes 0.42 instead
of 0.50.

{{% lectures/code %}}

``` r
less <- '
  Insomnia   ~ Stress
  Anxiety    ~ Stress + Insomnia
  Depression ~ Insomnia + Anxiety
'
m3 <- sem(paste(measure, less), data = confirm,
          estimator = "MLR", std.lv = TRUE)
lavTestLRT(m3, m2)
```

    Scaled Chi-Squared Difference Test (method = "satorra.bentler.2001")

    lavaan NOTE:
        The "Chisq" column contains standard test statistics, not the
        robust test that should be reported per model. A robust difference
        test is a function of two standard (not robust) statistics.
     
        Df   AIC   BIC  Chisq Chisq diff Df diff Pr(>Chisq)    
    m2 370 64752 65101 2155.5                                  
    m3 371 64804 65148 2209.8     39.597       1  3.122e-10 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
rbind(all_arrows = fit_row(m2), one_left_out = fit_row(m3))
```

                    chisq  df   cfi rmsea  srmr
    all_arrows   1380.565 370 0.930 0.052 0.039
    one_left_out 1415.821 371 0.927 0.053 0.040

``` r
paths_of(m3)[, 1:3]
```

          from         to  std
    1   Stress   Insomnia 0.64
    2   Stress    Anxiety 0.78
    3 Insomnia    Anxiety 0.13
    4 Insomnia Depression 0.21
    5  Anxiety Depression 0.75

``` r
rival <- '
  Stress     =~ pss1 + pss2 + pss3 + pss8 + pss11 + pss14
  Depression =~ phq1 + phq2 + phq4 + phq5
  Anxiety    =~ gad1 + gad2 + gad3 + gad4 + gad5 + gad6 +
                gad7 + phq6 + phq7 + phq8 + phq9
  Insomnia   =~ isi1 + isi2 + isi3 + isi4 + isi5 + isi6 +
                isi7 + phq3
'
m4 <- sem(paste(rival, links), data = confirm,
          estimator = "MLR", std.lv = TRUE)
rbind(ours = fit_row(m2), rival = fit_row(m4))
```

             chisq  df  cfi rmsea  srmr
    ours  1380.565 370 0.93 0.052 0.039
    rival 1380.581 371 0.93 0.052 0.040

``` r
paths_of(m4)[, 1:3]
```

          from         to  std
    1   Stress   Insomnia 0.65
    2   Stress    Anxiety 0.73
    3 Insomnia    Anxiety 0.18
    4   Stress Depression 0.31
    5 Insomnia Depression 0.21
    6  Anxiety Depression 0.42

{{% /lectures/code %}}

## A hidden thing can be a pace

A hidden thing can also be where a patient's depression score starts, or how
fast it changes over twelve weeks. We try this on the
[practice trial](/lectures/psychological-statistics/constructs/#is-three-points-a-lot),
counselling against friendly phone calls, as a lesson about the method.[^6]
A model with these two hidden things is a **latent growth curve**, and in it
counselling changes the pace just as much as in the mixed model of
[Patients Belong to Therapists](/lectures/psychological-statistics/mixed/).

{{% lectures/deeper %}}
The trial, seen as a curve
<!--slot-->

The two hidden things are a **level** at the start and a **pace**. The level has
loading 1 on every weekly score, the pace a loading equal to the week. Because
we fix the loadings, the factors mean what we say.

Here is the mixed model of that chapter without the therapists, fitted by maximum
likelihood like ours.

The effect of counselling on pace is -0.242 points a week,
and the mixed model's `week:counselled` is
-0.242. It is one model seen from
two sides: a random intercept is a level factor, a random slope is a pace
factor. `missing = "fiml"` uses every score that is there, as `lmer` does, and
rests on the same assumption about those who left. We ignore the 16 therapists
here, which the mixed model need not do.

What does this side add? That chapter found that change is not straight: it is
faster in the first six weeks. So let the data draw the shape of time. We fix the
loadings of week 0 at 0 and of week 12 at 12, and leave the eleven between them
free.

<figure id="fig-growth">
<img src="figures/fig-growth-1.svg" alt="Two panels, friendly calls and counselling, over weeks 0 to 12. In both, the scores fall. The solid curve falls more steeply than the dashed line up to week 6 and more slowly after. The bend is clearer under counselling. The points of late weeks lie a little below the curves." loading="lazy">
<figcaption>Figure 5: Practice trial (simulated). Average depression score of those still answering each week (points), and each arm’s curve from the growth model: straight (dashed) or shaped by the data (solid).</figcaption>
</figure>

The loading of week 6 is 8.9 out of 12, where a straight
line has 6: about 75% of the change is done by then. The
small zigzags in the solid line are probably noise, since nothing holds the
loadings smooth. The fit gains, with CFI from
0.975 to 0.993, for
eleven more numbers. The gap between the arms at week 12 goes from
2.88 to 2.47 points. The mixed model chapter also
found a smaller gap once it gave up straight lines. The price: both arms are
given the same shape and differ only in how far they go. Late on, many points
lie under the curves. Those who left, who had been scoring higher, are probably
the reason: they are missing from the points but not from the model.

{{% lectures/code %}}

``` r
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
wide <- reshape(therapy[c("patient", "arm", "week", "phq")],
  idvar = c("patient", "arm"), timevar = "week",
  direction = "wide", sep = "")
wide$counselled <- as.numeric(wide$arm == "counselling")
scores <- paste0("phq", 0:12)
level <- paste("Level =~",
               paste0("1*", scores, collapse = " + "))
pace <- paste("Pace =~",
              paste0(0:12, "*", scores, collapse = " + "))
rest <- paste(c("Level + Pace ~ counselled", # arm
  paste0(scores, " ~~ e*", scores)), # one noise for all weeks
  collapse = "\n")
g1 <- growth(paste(level, pace, rest, sep = "\n"),
             data = wide, missing = "fiml")
paths <- parameterEstimates(g1)
paths[paths$op == "~", c("lhs", "rhs", "est", "se")]
```

         lhs        rhs    est    se
    27 Level counselled  0.029 0.430
    28  Pace counselled -0.242 0.032

``` r
library(lme4)
therapy$counselled <- as.numeric(therapy$arm == "counselling")
mm <- lmer(phq ~ week * counselled + (1 + week | patient),
           data = therapy, REML = FALSE)
round(fixef(mm), 3)
```

        (Intercept)            week      counselled week:counselled 
             11.813          -0.195           0.029          -0.242 

``` r
free <- paste("Pace =~ 0*phq0 +",
  paste(scores[2:12], collapse = " + "), "+ 12*phq12")
g2 <- growth(paste(level, free, rest, sep = "\n"),
             data = wide, missing = "fiml")
fits <- c("chisq", "df", "cfi", "rmsea")
rbind(straight = fitMeasures(g1, fits),
      free = fitMeasures(g2, fits)) |> round(3)
```

               chisq  df   cfi rmsea
    straight 212.995 109 0.975 0.056
    free     126.245  98 0.993 0.031

``` r
curve_of <- function(fit, arm, model) {
  p <- parameterEstimates(fit)
  get <- function(l, op, r = "")
    p$est[p$lhs == l & p$op == op & p$rhs == r]
  shape <- p$est[p$op == "=~" & p$lhs == "Pace"]
  start <- get("Level", "~1") +
    arm * get("Level", "~", "counselled")
  slope <- get("Pace", "~1") +
    arm * get("Pace", "~", "counselled")
  data.frame(week = 0:12, phq = start + shape * slope,
    model = model, arm = c("calls", "counselling")[arm + 1])
}
curves <- rbind(
  curve_of(g1, 0, "straight"), curve_of(g1, 1, "straight"),
  curve_of(g2, 0, "free"), curve_of(g2, 1, "free"))
seen <- aggregate(phq ~ week + arm, data = therapy, FUN = mean)
ggplot(curves, aes(week, phq)) +
  geom_point(data = seen) +
  geom_line(aes(linetype = model)) +
  facet_wrap(~arm, labeller = as_labeller(c(
    calls = "Friendly calls",
    counselling = "Counselling"))) +
  scale_linetype_manual(values = c(free = "solid",
                                   straight = "dashed"),
    labels = c("shaped by the data", "straight")) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  labs(x = "Week", y = "PHQ-9 score", linetype = NULL)
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/deeper %}}
Before you report a model
<!--slot-->

**How many people?** The model with the arrows estimates
65 numbers from
1,594 students. No count of people per
number holds for every model. What you need depends on how good the questions
are, how many measure each factor, how large the arrows are and how much is
missing. For your own study, simulate data from the model you expect and see how
often the arrows come out. With too few people `lavaan` may fail to converge or
report impossible values, such as a negative variance. Then draw a smaller
model. Cole and Preacher name other remedies too: better measures, simpler
models, and a correction of each total for its error.

**What to show.** Report the measurement model and its loadings, not only the
arrows. In the rival model, "Depression" is only low mood, loss of interest,
tiredness and appetite, which is why anxiety's arrow to it changes.

**The paragraph for the paper.**

> In a random half of a student sample (*n* =
> 1,594, one occasion) we fitted a
> structural equation model with lavaan 0.6-17
> (robust maximum likelihood). The measurement model had four factors (robust
> CFI 0.930, RMSEA 0.052, SRMR
> 0.039). The structural part was saturated and adds no
> test of fit. Stress was associated with insomnia
> (β = 0.63) and anxiety
> (β = 0.74), insomnia with anxiety
> (β = 0.15), and depression with anxiety
> (β = 0.50), stress
> (β = 0.32, 95% CI 0.21 to
> 0.42) and insomnia
> (β = 0.16). The directions were assumed.
> Models with other directions fit identically, and the data cannot show cause.

{{% /lectures/deeper %}}

## Back to the napkin

"The model fits, so stress causes depression" is the misreading to expect, along
with its parent, "this is causal modelling, so it proves causes". The arrows
were our input, and the program estimated how strong they would have to be *if*
they ran as we drew them.

So you turn the napkin over and tell the three what you can. Measured with less
noise, stress goes closely with anxiety and depression, and on our napkin sleep
has less of a separate part than the totals suggested. Whether poor sleep or low
mood comes first, one sitting cannot say, since both directions fit these
students equally well. That takes the same people followed over time, or an
experiment that treats the sleep of half of them, chosen by lot.

[^1]: Su, Z. (2023). *Data from: Temporal dynamics in psychological
    assessments* &#91;Dataset&#93;. Zenodo. <https://doi.org/10.5281/zenodo.10423537>.
    Licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
    [mind.csv](/lectures/data/mind.csv) is a random 4,000 of its 24,292
    students, left untidied on purpose.

[^2]: Anderson, J. C., & Gerbing, D. W. (1988). Structural equation
    modeling in practice: A review and recommended two-step approach.
    *Psychological Bulletin*, 103(3), 411-423.
    <https://doi.org/10.1037/0033-2909.103.3.411>

[^3]: MacCallum, R. C., Wegener, D. T., Uchino, B. N., & Fabrigar, L. R.
    (1993). The problem of equivalent models in applications of covariance
    structure analysis. *Psychological Bulletin*, 114(1), 185-199.
    <https://doi.org/10.1037/0033-2909.114.1.185>

[^4]: Maxwell, S. E., & Cole, D. A. (2007). Bias in cross-sectional
    analyses of longitudinal mediation. *Psychological Methods*, 12(1), 23-44.
    <https://doi.org/10.1037/1082-989X.12.1.23>

[^5]: Cole, D. A., & Preacher, K. J. (2014). Manifest variable path analysis:
    Potentially serious and misleading consequences due to uncorrected
    measurement error. *Psychological Methods*, 19(2), 300-315.
    <https://doi.org/10.1037/a0033805>

[^6]: Simulated by the script
    [`therapy.R`](/lectures/data/therapy.R) from `heart.csv`: Janosi, A.,
    Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>,
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The
    [simulated file](/lectures/data/therapy.csv).
