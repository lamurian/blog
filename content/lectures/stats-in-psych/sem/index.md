---
title: Arrows Between Things Unseen
description: >-
  Stress, sleep, anxiety and mood, each measured by questions that carry noise.
  A structural equation model measures them and connects them in one step, and
  then shows that arrows turned round fit just as well.
date: 2026-12-26T00:00:00.000Z
weight: 140
tags:
  - psychology
  - lavaan
  - sem
  - r
math: true
params:
  kind: lecture
---


Four words stand on one napkin: stress, sleep, anxiety, mood. The doctor draws
an arrow from stress to sleep, and from sleep to everything else. The director
sends all arrows out of stress, because one cause would be cheaper to treat. The
psychologist draws one from low mood back to sleep. "You have never lain awake
feeling bad?"

You ask which napkin the data prefer. Keep that question. The answer is the
most useful thing in this chapter.

The answers come from students at a medical university in China who filled in
four questionnaires online in 2021, not from our heart patients.[^1] The
PHQ-9 asks about symptoms of depression, the GAD-7 about anxiety, the Insomnia
Severity Index (ISI) about sleep, and the Perceived Stress Scale (PSS) about
stress. Each student answered on one occasion. This is a **cross-section**, and
no arrow in this chapter is proven to be a cause.

A new reader needs two ideas.
[Now Commit to It](/lectures/stats-in-psych/cfa/) measures a thing we cannot
see by several questions, and
[What Carries the Effect?](/lectures/stats-in-psych/path/) draws arrows
between things and estimates them with the package `lavaan`.

## Draw it with the totals

The cleaning is the one that every chapter with these students uses, explained
in [You Cannot Weigh Sadness](/lectures/stats-in-psych/constructs/). We work in
the half called `confirm`, as in the chapter on confirming factors.

The quickest model uses the four sum scores. We pick one napkin: stress feeds
insomnia; stress and insomnia feed anxiety; all three feed depression. In
`lavaan`, `~` reads "is predicted by".

`std` is the standardised coefficient: how many standard deviations the target
differs for one standard deviation of the source, with the other sources held
equal. `low` and `high` are its 95% interval. It looks finished. Insomnia has a
solid arrow to anxiety, 0.35, and the doctor nods.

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

A sum score is not the thing itself. It carries noise: a question misread, a
bad morning, a box ticked in haste.
[Ask Again Tomorrow](/lectures/stats-in-psych/reliability/) showed that noise
weakens a correlation. In a model with several arrows it does something more
awkward. To show it, we add invented noise to the stress score only, and fit
the same model again.

The arrows out of stress shrank. That was expected. But the arrow from insomnia
to anxiety **grew**, from 0.35 to
0.48, although we did not touch a single answer
about sleep or anxiety.

Think of a leaky filter. "Holding stress equal" filters stress out before
insomnia and anxiety are compared. With a noisy stress score the filter leaks,
and what leaks through is credited to insomnia. The scores we started with are
noisy too, just less. So which of our arrows are too small, and which too
large?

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

A **structural equation model** (SEM) is two models that you already know,
fitted together. The **measurement model** is a confirmatory factor analysis:
which questions measure which hidden thing. The **structural model** is a path
model between the hidden things. A questionnaire's noise stays with its
questions, and the arrows run between what the questions share.

<figure id="fig-idea">
<img src="figures/fig-idea-1.svg" alt="A diagram with four ovals, Stress on the left, Insomnia at the top, Anxiety at the bottom and Depression on the right. Each oval has thin arrows to three small squares of question names. One square, phq3, receives arrows from both Insomnia and Depression. Thick arrows join the ovals: from Stress to the other three, from Insomnia to Anxiety and Depression, and from Anxiety to Depression." loading="lazy">
<figcaption>Figure 1: A structural equation model of the students’ answers, in outline. Grey arrows and squares measure; teal arrows between ovals are the path model. Only a few of the 29 questions are drawn.</figcaption>
</figure>

James Anderson and David Gerbing recommended doing it in **two steps**: get the
measurement model right first, then add the structure.[^2] If both go in
at once and the fit is poor, you cannot tell whether the questions or the arrows
are to blame.

{{% lectures/code %}}

``` r
library(ggplot2)
at <- data.frame(
  name = c("Stress", "Insomnia", "Anxiety", "Depression"),
  x = c(0, 1.6, 1.6, 3.2), y = c(1, 2.1, -0.1, 1))
rx <- 0.6 # half the width and the height of an oval
ry <- 0.24
place <- function(d) { # where each arrow starts and ends
  i <- match(d$from, at$name)
  j <- match(d$to, at$name)
  dx <- at$x[j] - at$x[i]
  dy <- at$y[j] - at$y[i]
  edge <- 1 / sqrt((dx / rx)^2 + (dy / ry)^2)
  d$x <- at$x[i] + edge * dx
  d$y <- at$y[i] + edge * dy
  d$xend <- at$x[j] - edge * dx
  d$yend <- at$y[j] - edge * dy
  # two arrows cross, so their numbers sit off centre
  part <- ifelse(abs(dx) > 2 | abs(dy) > 1.5, 0.32, 0.5)
  a <- pmin(i, j)
  b <- pmax(i, j)
  d$lx <- at$x[a] + part * (at$x[b] - at$x[a])
  d$ly <- at$y[a] + part * (at$y[b] - at$y[a])
  d
}
angle <- seq(0, 2 * pi, length.out = 60)
ovals <- do.call(rbind, lapply(1:4, function(k) data.frame(
  name = at$name[k], x = at$x[k] + rx * cos(angle),
  y = at$y[k] + ry * sin(angle))))
head_of <- arrow(length = unit(8, "pt"), type = "closed")

links_drawn <- place(data.frame(
  from = c("Stress", "Stress", "Stress", "Insomnia",
           "Insomnia", "Anxiety"),
  to = c("Insomnia", "Anxiety", "Depression", "Anxiety",
         "Depression", "Depression")))
boxes <- data.frame(
  item = c("pss1", "pss2", "pss3", "isi1", "isi2", "isi3",
           "gad1", "gad2", "gad3", "phq1", "phq2", "phq4",
           "phq3"),
  of = c(rep(c("Stress", "Insomnia", "Anxiety",
               "Depression"), each = 3), "Insomnia"),
  x = c(-1.15, -1.15, -1.15, 0.85, 1.6, 2.35, 0.85, 1.6, 2.35,
        4.35, 4.35, 4.35, 3.2),
  y = c(1.5, 1, 0.5, 2.85, 2.85, 2.85, -0.85, -0.85, -0.85,
        1.5, 1, 0.5, 2.1))
tails <- rbind(boxes, data.frame(item = "phq3",
  of = "Depression", x = 3.2, y = 2.1))
tails$x0 <- at$x[match(tails$of, at$name)]
tails$y0 <- at$y[match(tails$of, at$name)]
ggplot() +
  geom_segment(aes(x0, y0, xend = x, yend = y), data = tails,
               colour = "#9a9fa6") +
  geom_segment(aes(x, y, xend = xend, yend = yend),
    data = links_drawn, colour = "#0f7981", linewidth = 1.2,
    arrow = head_of) +
  geom_polygon(aes(x, y, group = name), data = ovals,
               fill = "white", colour = "#0f7981") +
  geom_text(aes(x, y, label = name), data = at, size = 4.8) +
  geom_label(aes(x, y, label = item), data = boxes,
             fill = "white", label.r = unit(0, "pt"),
             size = 4.4) +
  theme_void()
```

{{% /lectures/code %}}

## Step one: the measurement

Depression, anxiety and insomnia are the three questionnaires, with `phq3`, the
question on sleep, on insomnia too, as settled in the chapter on confirming
factors. Stress needs a choice. Seven PSS questions are worded as trouble and
seven as coping. The seven on coping gather into a second factor that
follows the wording, and `pss12` stands apart: see
[How Many Things Are We Asking?](/lectures/stats-in-psych/efa/). So stress is
measured by the six questions worded as trouble that behave. The factors get a
capital letter, to tell the hidden thing from the sum.

`MLR` is maximum likelihood with a correction for answers that are far from a
bell curve. The robust CFI is 0.930, the RMSEA
0.052 and the SRMR 0.039. By
the usual guide numbers this is a lukewarm fit that we can work with, not a good
one.

Look at the correlations between hidden things. Stress and anxiety stand at
0.84. The sums that a clinic
would add up, with all 14 PSS questions, correlate at only
0.60. Part of that gap is the choice of
questions and part is noise. The chapter on reliability promised to build a
correction for noise into the model. Here it is, checked by hand on the six
questions.

The correction by hand and the model nearly agree.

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

## Step two: the arrows

We add the same napkin as before, now between the factors. A label in front of
an arrow (`s_i *`, stress to insomnia) lets us multiply arrows with `:=`.
`sem()` fits both parts at once.

<figure id="fig-model">
<img src="figures/fig-model-1.svg" alt="Four ovals joined by six arrows with numbers. The largest are Stress to Anxiety 0.74, Stress to Insomnia 0.63 and Anxiety to Depression 0.50. Smaller are Stress to Depression 0.32, Insomnia to Depression 0.16 and Insomnia to Anxiety 0.15." loading="lazy">
<figcaption>Figure 2: Students, confirm half. The structural model with standardised coefficients; the questions behind each oval are not drawn.</figcaption>
</figure>

Read it line by line. `lhs` is where an arrow ends and `rhs` where it starts.
`est` is in an awkward unit, because a hidden thing has none of its own, so read
`std.all`. `se` belongs to `est`, and `z` is their ratio. All six `z` are far
from 0.

- Stress to insomnia, 0.63: students one
  standard deviation higher in stress are
  0.63 standard deviations higher in insomnia.
- Stress to anxiety, 0.74, the strongest link.
  Insomnia adds little to it, 0.15.
- Into depression: anxiety 0.50, stress
  0.32 (95% interval 0.21 to
  0.42), insomnia 0.16.

`r2` is R squared for the hidden things. The arrows into depression account for
80% of the differences between students in the
depression factor, for anxiety
71% and for insomnia
40%.

One **indirect path**, in words, as this drawing has it: students higher in
stress are higher in anxiety, and higher anxiety goes with higher depression.
The two arrows multiplied, 0.74 times
0.50, give
0.37 for this route. Add the direct arrow
0.32, the route
through sleep, 0.10, and the one through both,
0.05, and you get 0.84: the correlation
of stress with depression. The model has divided that correlation into routes.
The drawing decided how.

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
draw <- function(d, size = 4.2) { # d: from, to, std, low, high
  d <- place(d)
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
    geom_polygon(aes(x, y, group = name), data = ovals,
                 fill = "white", colour = "#484d54") +
    geom_text(aes(x, y, label = name), data = at, size = size) +
    geom_label(aes(lx, ly, label = sprintf("%.2f", std)),
               data = d, fill = "white", size = size) +
    scale_linewidth(range = c(0.4, 2), limits = c(0, 1),
                    guide = "none") +
    scale_linetype_manual(values = c(
      "interval excludes 0" = "solid",
      "interval includes 0" = "dashed"), guide = "none") +
    coord_cartesian(xlim = c(-0.62, 3.82),
                    ylim = c(-0.35, 2.35)) +
    theme_void(base_size = 13)
}
draw(paths_of(m2))
```

{{% /lectures/code %}}

## A perfect fit that means nothing

Compare the fit of the measurement model alone with the fit after the arrows
were added.

They are the same to the last digit. Four factors have six correlations, and we
drew six arrows. Nothing was claimed to be absent, so there is nothing to test.
Such a structure is called **saturated**.

The CFI of 0.930 is a verdict on the questions and
their factors. It says **nothing** about these arrows. Reading it as support for
the arrows is one of the most common misunderstandings of SEM.

{{% lectures/code %}}

``` r
rbind(measurement = fit_row(m1), with_arrows = fit_row(m2))
```

                   chisq  df  cfi rmsea  srmr
    measurement 1380.565 370 0.93 0.052 0.039
    with_arrows 1380.565 370 0.93 0.052 0.039

{{% /lectures/code %}}

## What the sums got wrong

Now we can answer the question about the leaky filter. The figure adds a third
version between the sums and the factors: sums with exactly the six stress
questions that the factor uses.

<figure id="fig-sums">
<img src="figures/fig-sums-1.svg" alt="A dot chart with one row for each of six arrows and three markers per row. For the three arrows from stress, the sum of 14 questions is lowest, the sum of six questions in between or close to it, and the hidden factors highest. For the two arrows from insomnia to anxiety and depression the order is reversed: the factor values, about 0.15, are lowest. For anxiety to depression all three lie near 0.45 to 0.50." loading="lazy">
<figcaption>Figure 3: Students, confirm half. The same six arrows from three models, standardised, with 95% intervals.</figcaption>
</figure>

The two arrows from insomnia were **too large** in the sums:
0.35 to anxiety against
0.15 between the factors, and
0.25 to depression against
0.16. The arrows from stress were **too
small**, the one to anxiety by far the most: 0.42
against 0.74. With the same six questions it is
0.56, so part of that gap came from the other
eight questions and much of it from noise. More than half of the doctor's arrow
from sleep to anxiety was stress that the sums had failed to hold equal.

David Cole and Kristopher Preacher describe this: with fallible measures in a
path analysis, coefficients may be overestimated or underestimated, and even a
little error can make a valid model look wrong.[^3] Factors with several
questions each are one of their remedies. It is only as good as the measurement
model. Noise that two questions share, and that the model does not know about,
is not removed.

{{% lectures/code %}}

``` r
six_path <- gsub("stress", "stress6", sums_path)
pa6 <- sem(six_path, data = confirm, estimator = "MLR")
kinds <- c("sums, PSS-14", "sums, 6 stress questions",
           "hidden factors")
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
  labs(x = "Standardised coefficient", y = NULL,
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Turn the arrows round

Back to the napkins. The psychologist wants depression to start it. A colleague
wants anxiety and depression to change places, and somebody wants sleep first.
We fit all three.

Four stories, one chi-squared, one CFI, one RMSEA. These are **equivalent
models**. (A last digit that differs is the computer's rounding.) They rebuild
the same correlations exactly, so no amount of data of
this kind can choose between them.

<figure id="fig-equivalent">
<img src="figures/fig-equivalent-1.svg" alt="Four panels, each with the same four ovals and six numbered arrows. In our napkin all arrows are teal and Insomnia to Anxiety is 0.15. With depression first, arrows leave Depression for the three others, and the arrow between Insomnia and Anxiety is 0.02 and dashed. With anxiety and depression swapped, the arrow runs from Depression to Anxiety with 0.54. With sleep first, one brown arrow runs from Insomnia to Stress with 0.63 and the other numbers equal those of our napkin." loading="lazy">
<figcaption>Figure 4: Students, confirm half. Four structural models with identical fit. Brown arrows with solid heads point the other way than in our first model; a dashed arrow has an interval that includes 0.</figcaption>
</figure>

The numbers change, and so does the advice. On our napkin, sleep has a small
arrow to anxiety, 0.15. Put depression first,
and it is 0.02 with an interval around 0,
which a reader would report as "poor sleep does not add to anxiety". There
depression feeds stress with
0.75. In the swapped model depression
feeds anxiety with 0.54, about as
strongly as anxiety fed depression before. "Sleep first" turns one arrow and
changes no number, yet now poor sleep produces stress. Four things can be put in a row in
24 orders, and every order gives a model with exactly this fit.

MacCallum and others looked at 53 published applications and found that
equivalent models existed routinely, often in large numbers, and were almost
always ignored.[^4]

What can decide, if fit cannot?

- **Time.** A cause comes before its effect, so measure the same people
  repeatedly. One occasion can mislead badly about a process that runs over
  time.[^5]
- **Experiments.** Treat insomnia in half of the people, chosen by lot, and see
  what else changes.
- **Knowledge.** Some arrows are impossible: nothing you feel today changes your
  year of birth.

None of this is in our file. And all four stories share one assumption: nothing
outside the drawing drives the four things. An illness or money worries could.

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

``` r
pair <- function(p) paste(p$from, p$to)
ours <- pair(paths_of(m2))
quad <- do.call(rbind, lapply(names(all4), function(n) {
  p <- paths_of(all4[[n]])
  p$turned <- !pair(p) %in% ours
  p$panel <- factor(n, names(all4))
  p
}))
draw(quad, size = 3.5) + facet_wrap(~panel) +
  theme(strip.text = element_text(face = "bold", size = 13))
```

{{% /lectures/code %}}

## Bet on a missing arrow

A model can only be wrong where it claims something. Suppose somebody bets that
stress is linked to depression *only through* sleep and anxiety. That removes
one arrow, and now the data can object. The two models are **nested**, and
`lavTestLRT()` compares them with a scaled chi-squared difference test, which
respects the correction of `MLR`.

The difference is 39.6 on 1 degree of
freedom. If the arrow were truly zero, and the rest of the model right, such a
value would almost never occur, so we reject the bet. Now ask how big the damage is, because with
1,594 students a test notices small things.

- The arrow we removed was 0.32, not a
  trifle.
- Without it, the model rebuilds the correlation of stress with depression as
  0.78 instead of 0.84.
- Its work moves to anxiety, whose arrow to depression grows from
  0.50 to
  0.75.
- CFI only falls from 0.930 to
  0.927.

The last line is a warning. One missing arrow is a small matter among 29
questions, so the fit indices hardly move, while the story changes a great deal.
And the test speaks about this arrow *given the direction of the others*.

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

{{% /lectures/code %}}

## The trial, seen as a curve

Factors need not be feelings. Our trial of counselling against friendly phone
calls is **simulated**: nobody was randomised and nobody answered.[^6] Its
PHQ-9 was taken every week from 0 to 12. Give each patient two hidden things, a
**level** at the start and a **pace**. Every weekly score "measures" them: the
level with loading 1, the pace with loading equal to the week. Because we fix
the loadings, the factors mean what we say. This is a **latent growth curve**.

[Patients Belong to Therapists](/lectures/stats-in-psych/mixed/) fitted a mixed
model to these scores. Here it is without the therapists, fitted by maximum
likelihood like ours.

The effect of counselling on pace is -0.242 points a week,
and the mixed model's `week:counselled` is
-0.242. It is one model seen from
two sides: a random intercept is a level factor, a random slope is a pace
factor. `missing = "fiml"` uses every score that is there, as `lmer` does, and
rests on the same assumption about those who left. We ignore the 16 therapists
here, which the mixed model need not do.

What does this side add? That chapter found that change is not
straight: faster in the first six weeks. So let the data draw the shape of time.
We fix the loadings of week 0 at 0 and of week 12 at 12, and leave the eleven
between them free.

<figure id="fig-growth">
<img src="figures/fig-growth-1.svg" alt="Two panels, calls and counselling, over weeks 0 to 12. In both, the scores fall. The solid curve falls more steeply than the dashed line up to week 6 and more slowly after. The bend is clearer under counselling. The points of late weeks lie a little below the curves." loading="lazy">
<figcaption>Figure 5: SIMULATED trial. Mean PHQ-9 of those still answering each week (points), and the average curve of each arm from the growth model with straight lines (dashed) and with free loadings (solid).</figcaption>
</figure>

The loading of week 6 is 8.9 out of 12, where a straight
line has 6: about 75% of the change is done by then. The
small zigzags in the solid line are probably noise, since nothing holds the
loadings smooth. The fit gains, with CFI from 0.975 to
0.993, for eleven more numbers. The gap between the
arms at week 12 goes from 2.88 to 2.47 points. The
mixed model chapter also found a smaller gap once it gave up straight lines. The
price: both arms are given the same shape and differ only in how far they go.
Late on, many points lie under the curves. Those who left, who had been
scoring higher, are probably the reason: they are missing from the points but
not from the model.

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
  facet_wrap(~arm) +
  scale_linetype_manual(values = c(free = "solid",
                                   straight = "dashed")) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  labs(x = "Week", y = "PHQ-9 score", linetype = NULL)
```

{{% /lectures/code %}}

## How many people?

The model `m2` estimates 65 numbers from
1,594 students. No count of people per
number holds for every model. What you need depends on how good the questions
are, how many measure each factor, how large the arrows are and how much is
missing. For your own study, simulate data from the model you expect and see how
often the arrows come out. With too few people `lavaan` may fail to converge or
report impossible values, such as a negative variance. Then draw a smaller
model. Cole and Preacher name other remedies too: better measures, simpler
models, and a correction of each sum for its error.

Two more habits. Report the measurement model and its loadings, not only the
arrows. And check that a conclusion does not hang on one reasonable choice. The
rival measurement model of the chapter on confirming factors (PHQ-9 questions 6
to 9 on anxiety) is one.

It fits as well, CFI 0.930. There "Depression" is only
low mood, loss of interest, tiredness and appetite, and anxiety's arrow to it is
0.42, not
0.50.

{{% lectures/code %}}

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

## What goes in the paper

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

The common misreading is "the model fits, so stress causes depression". Its
parent is "this is causal modelling, so it proves causes". The arrows were our
input. The program estimated how strong they would have to be, *if* they ran as
we drew them.

## What we tell the doctor

Measured with less noise, stress goes closely with anxiety and depression. On
our napkin, sleep has less of a separate part than the totals suggested. Which of them moves
first, we do not know. The napkin stays a napkin until somebody follows people
over time or changes one thing on purpose.

The director looks up. "Our model fits our people. What did everyone else
find?" For that we need other people's studies, many of them:
[One Study Is an Anecdote](/lectures/stats-in-psych/meta/).

[^1]: Su, Z. (2023). *Data from: Temporal dynamics in psychological
    assessments* &#91;Dataset&#93;. Zenodo. <https://doi.org/10.5281/zenodo.10423537>.
    Licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
    [mind.csv](/lectures/data/mind.csv) is a random 4,000 of its 24,292
    students, left untidied on purpose.

[^2]: Anderson, J. C., & Gerbing, D. W. (1988). Structural equation
    modeling in practice: A review and recommended two-step approach.
    *Psychological Bulletin*, 103(3), 411-423.
    <https://doi.org/10.1037/0033-2909.103.3.411>

[^3]: Cole, D. A., & Preacher, K. J. (2014). Manifest variable path analysis:
    Potentially serious and misleading consequences due to uncorrected
    measurement error. *Psychological Methods*, 19(2), 300-315.
    <https://doi.org/10.1037/a0033805>

[^4]: MacCallum, R. C., Wegener, D. T., Uchino, B. N., & Fabrigar, L. R.
    (1993). The problem of equivalent models in applications of covariance
    structure analysis. *Psychological Bulletin*, 114(1), 185-199.
    <https://doi.org/10.1037/0033-2909.114.1.185>

[^5]: Maxwell, S. E., & Cole, D. A. (2007). Bias in cross-sectional
    analyses of longitudinal mediation. *Psychological Methods*, 12(1), 23-44.
    <https://doi.org/10.1037/1082-989X.12.1.23>

[^6]: Simulated by the script
    [`therapy.R`](/lectures/data/therapy.R) from `heart.csv`: Janosi, A.,
    Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>,
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The
    [simulated file](/lectures/data/therapy.csv).
