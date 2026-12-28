---
title: Which Error Bar?
description: >-
  Two means, two sets of whiskers, and an editor who asks what they are. We draw
  one gap in heart rate four ways, find that each tells a different story, and
  send back the difference with the patients still in it.
date: 2022-09-24T00:00:00.000Z
weight: 40
tags:
  - data-visualization
  - r
  - uncertainty
math: true
aliases:
  - /lectures/dataviz/uncertainty/
  - /lectures/dataviz/uncertainty/slide/
params:
  kind: lecture
---


The patients are on the page at last, and the doctor's question is still open. On
the heart tracing the two means are a millimetre apart. How sure are we of that?

The editor has a similar question about another gap. The next figure in the returned pile
compares the highest heart rate that patients reached in an exercise test, without
and with heart disease. It shows two averages, each a dot with a little line
through it. Such a line is an **error bar**, or whisker (not the whisker of a box plot, which
reaches out to patients). The editor has circled
them and written three words: "What are these?"

## Two dots and some whiskers

The patients are real, examined at the Cleveland Clinic in the 1980s.[^1] We
drop the row that appears twice and put right the
[label that was turned around](/lectures/biostatistics/independence/). That
leaves 164 patients without heart disease and
138 with it. This is the figure we sent.

<figure id="fig-sent">
<img src="figures/fig-sent-1.svg" alt="Two dots with short vertical whiskers and no patients. Without disease the dot is near 158, with disease near 139. The whiskers are very short compared with the distance between the dots. Nothing says what the whiskers show." loading="lazy">
<figcaption>Figure 1: The figure as we sent it. Highest heart rate in patients without and with heart disease.</figcaption>
</figure>

Each dot is the **mean**, the average of its group. The caption of <a href="#fig-sent" class="quarto-xref">Figure 1</a> does
not say what the line through it is. We had not chosen it either. Told nothing,
the software drew one **standard error** on each side, a quantity we will meet in
a moment. The software decided, and we signed.

Geoff Cumming, Fiona Fidler and David Vaux wrote eight rules for error
bars.[^2] The first is the plainest: say in the figure legend what the bars
are. The second is to say how many patients stand behind each one. Our figure
breaks both.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
heart$disease <- heart$target == 0
heart$group <- factor(heart$disease,
                      labels = c("No disease", "Disease"))
table(heart$group)
```

    No disease    Disease 
           164        138 

``` r
library(ggplot2)
ggplot(heart, aes(group, thalach)) +
  stat_summary() +
  labs(x = NULL, y = "Highest heart rate")
```

{{% /lectures/code %}}

## Two questions, four whiskers

Think of your way to work. "How long will it take tomorrow?" and "How long does it
take on average?" are different questions. A year of notes pins the average down
closely, and tomorrow is still anybody's guess. Whiskers split the same way. Some
show how much single patients differ, and some how sure we are of their average.

{{% lectures/table id="tbl-lengths" %}}

<div class="table-scroll">

| Whisker                 | About    | No disease | Disease |
|:------------------------|:---------|-----------:|--------:|
| Standard deviation      | patients |       19.2 |    22.6 |
| 95% prediction interval | patients |       38.0 |    44.8 |
| Standard error          | the mean |        1.5 |     1.9 |
| 95% confidence interval | the mean |        3.0 |     3.8 |

</div>

<!--slot-->
Table 1: Four whiskers from the same patients: the length of one side, in beats a minute.
{{% /lectures/table %}}

The first two rows of <a href="#tbl-lengths" class="quarto-xref">Table 1</a> are about patients. The **standard deviation** (SD) says how far a typical patient lies from the mean
of the group, as in [Meet the Patients](/lectures/biostatistics/intro/). The
**95% prediction interval** (PI) is a range in which the next patient of the same
kind should fall, 95 times in 100, if the values are roughly bell-shaped.

The other two are about the mean. The **standard error** (SE) says how much the
mean would typically move if we repeated the study with new patients of the same
kind. The **95% confidence interval** (CI) is a range for the **true mean**, the
average of all patients of that kind. It is made by a method that catches the true
mean in 95 studies out of 100 when its assumptions hold.

All four are built from how much the patients differ and how many there are.

{{% lectures/deeper %}}
The sums behind the four whiskers
<!--slot-->

Here are the four for the patients with disease.

1.  Start with the standard deviation of their highest heart rates, in beats a
    minute.

    SD = 22.6

2.  For the standard error, divide it by the square root of the number of
    patients, the number that times itself gives 138.

    22.6 / 11.75 = 1.92

3.  For the confidence interval, stretch the standard error by a number close
    to 2.

    1.977 × 1.92 = 3.8

4.  For the prediction interval, stretch the standard deviation by the same
    number, and a touch more because the mean is itself uncertain.

    1.977 × 22.6 × 1.0036 = 44.8

So the same 138 patients give a whisker of
1.9 beats, or
44.8, or two lengths in between. In symbols:

$$SE = \frac{SD}{\sqrt{n}}$$

$$CI = \bar{x} \pm t \times SE$$

$$PI = \bar{x} \pm t \times SD \times \sqrt{1 + 1/n}$$

Here \(n\) is the number of patients, \(\bar{x}\) their mean, and \(t\) a number
close to 2 that depends on <span class="lc-nowrap">\(n\),</span> taken from Student's t-distribution.

Now imagine groups of other sizes, whose patients differ as much as ours with
disease do.

{{% lectures/table id="tbl-sizes" %}}

<div class="table-scroll">

| Patients |  SE |   CI |   PI |
|---------:|----:|-----:|-----:|
|       10 | 7.1 | 16.2 | 53.6 |
|       40 | 3.6 |  7.2 | 46.3 |
|      160 | 1.8 |  3.5 | 44.8 |
|      640 | 0.9 |  1.8 | 44.4 |

</div>

<!--slot-->
Table 2: More patients shorten the whiskers on the mean, not the differences between patients. Length of one side, in beats a minute.
{{% /lectures/table %}}

In <a href="#tbl-sizes" class="quarto-xref">Table 2</a>, four times as many patients halve the standard error. They cut the
confidence interval by a little more than half, because \(t\) also shrinks. The
standard deviation stays at 22.6, while the prediction interval
falls towards about twice that.

{{% lectures/code %}}

``` r
s <- rate["SD", "Disease"]
n <- c(10, 40, 160, 640)
t <- qt(0.975, n - 1)
round(data.frame(n, SD = s, SE = s / sqrt(n),
                 CI = t * s / sqrt(n),
                 PI = t * s * sqrt(1 + 1 / n)), 1)
```

        n   SD  SE   CI   PI
    1  10 22.6 7.1 16.2 53.6
    2  40 22.6 3.6  7.2 46.3
    3 160 22.6 1.8  3.5 44.8
    4 640 22.6 0.9  1.8 44.4

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
spread <- function(x) {
  n <- length(x)
  t <- qt(0.975, n - 1) # close to 2
  c(n = n, mean = mean(x), SD = sd(x),
    SE = sd(x) / sqrt(n),
    CI = t * sd(x) / sqrt(n),
    PI = t * sd(x) * sqrt(1 + 1 / n))
}
rate <- sapply(split(heart$thalach, heart$group), spread)
round(rate, 1)
```

         No disease Disease
    n         164.0   138.0
    mean      158.4   139.1
    SD         19.2    22.6
    SE          1.5     1.9
    CI          3.0     3.8
    PI         38.0    44.8

{{% lectures/then %}}
The sums behind the four whiskers
{{% /lectures/then %}}
{{% /lectures/code %}}

## One gap, four stories

[Draw It Honestly](/lectures/artificial-intelligence/visualization/#show-the-patients)
named three of these and told you to say which one you drew. Here are all four
side by side, on one axis.

<figure id="fig-four">
<img src="figures/fig-four-1.svg" alt="Four panels on one vertical axis, each with the same two means, 158 without disease and 139 with. With standard deviations, about 19 and 23, the whiskers overlap. With prediction intervals, about 38 and 45, they overlap for most of their length. With standard errors, about 1.5 and 1.9, and with confidence intervals, about 3 and 4, the whiskers are short and far apart." loading="lazy">
<figcaption>Figure 2: Mean highest heart rate, with four kinds of whisker, one kind in each panel. 164 patients without heart disease and 138 with it. The number beside each mean is the length of one whisker, in beats.</figcaption>
</figure>

The dots for the means in <a href="#fig-four" class="quarto-xref">Figure 2</a> never move. They stand at 158 and
139 in every panel,
19 beats a minute apart. What moves is
the story a reader takes away.

With the **standard error** we see two sharp and separate things. It is easy to
believe that a patient's heart rate all but settles the diagnosis. With the
**confidence interval** the whiskers are twice as long and the story is much the
same: these two *averages* are well apart. With the **standard deviation** the
whiskers overlap, and the groups look like neighbours. With the **prediction
interval** they overlap for most of their length, and a reader may wonder whether
there is any gap at all.

{{% lectures/takeaway %}}

All four whiskers are correct. A whisker does not say which question it answers,
so the caption must.

{{% /lectures/takeaway %}}

More patients shorten the whiskers on the mean: four times as many halve the
standard error. The standard deviation stays where it is, and the prediction
interval settles near twice that. A large enough study can make the whiskers on a
mean as short as you like. It cannot make patients more alike.

A name under the figure may still not be enough, because researchers themselves
misread whiskers. So we had better know what ours promises.

{{% lectures/code %}}

``` r
kinds <- c(SD = "Standard deviation",
           PI = "95% prediction interval",
           SE = "Standard error",
           CI = "95% confidence interval")
four <- do.call(rbind, lapply(names(kinds), function(k) {
  data.frame(kind = kinds[[k]], group = levels(heart$group),
             mean = rate["mean", ], half = rate[k, ])
}))
four$kind <- factor(four$kind, levels = kinds)
four$group <- factor(four$group, levels = levels(heart$group))
```

``` r
two <- c("#0f7981", "#8a4b00")
ggplot(four, aes(group, mean, colour = group, shape = group)) +
  geom_errorbar(aes(ymin = mean - half, ymax = mean + half),
                width = 0.15, linewidth = 1) +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.1f", half)), hjust = 0,
            nudge_x = 0.14) +
  facet_wrap(~kind) +
  scale_x_discrete(expand = expansion(add = c(0.4, 0.8))) +
  scale_colour_manual(values = two) +
  guides(colour = "none", shape = "none") +
  labs(x = NULL, y = "Highest heart rate (beats a minute)")
```

{{% /lectures/code %}}

## What 95% promises

Our paper will use confidence intervals. The tempting reading is this: "there is a
95% chance that the true mean lies between these two numbers". It is wrong.

Think of ring toss. A good thrower lands the ring over the peg 95 times in 100.
The peg stays put, the ring flies, and once a ring is down it is either around the
peg or it is not. The 95 describes the thrower. In the same way, one computed
interval either contains the true mean or does not. The 95% belongs to the
*method*: of very many studies, each with its own interval, about 95 in 100 catch
the truth, provided the assumptions hold.[^3] And in research the peg is
invisible.

We can make it visible. Let the 138 patients with disease play
the whole population, so that we know the true mean, and run 2,000 pretend studies
of 30 patients drawn from them.

The interval caught the true mean in 95% of the studies,
as its label says. A real study has one interval and no way of knowing whether it
is a miss. The method takes for granted that patients do not depend on one
another, one reason we dropped the repeated row, and that an average varies
roughly like a bell curve, which groups of this size
[usually deliver](/lectures/biostatistics/data/#averages-behave).

One more misreading is common: a confidence interval does not hold 95% of the
patients. That is the job of a prediction interval.

{{% lectures/deeper %}}
How readers see whiskers, and softer shapes
<!--slot-->

In one study, authors of articles in psychology, behavioural neuroscience and
medicine were asked on a website to move two means with error bars until the
difference was just significant at the 5% level, the usual mark for more than
chance. From 473 responses, the abstract concludes that many researchers have
severe misconceptions about how error bars relate to significance, and do not
adequately tell confidence intervals from standard error bars.[^4]

Some authors avoid the whole matter by drawing no uncertainty. Jessica Hullman
surveyed 90 people who make charts for others, recruited on social media, and
interviewed 13 well-known designers. Most of those surveyed wanted uncertainty
shown more often, and many had left it out all the same. The reason they gave most
often was not wanting to confuse or overwhelm the reader.[^5] These were not
authors of medical papers, but the temptation will be familiar.

A whisker with hard ends also invites a yes or no reading, inside or outside.
Michael Correll and Michael Gleicher tested alternatives to bars with error bars,
among them two without hard ends. A **gradient** interval is solid within the 95%
interval and fades out beyond it. A **violin** is wide where the true mean is more
plausible and narrow where it is less.[^6] It has the shape of a violin plot,
but it describes the mean, not the patients.

<figure id="fig-shapes">
<img src="figures/fig-shapes-1.svg" alt="Two panels with the same two groups. In the left panel each mean is a solid block, about 155 to 161 without disease and 135 to 143 with, with soft ends. In the right panel each is a spindle shape, widest at 158 and 139, tapering away. The two groups do not touch." loading="lazy">
<figcaption>Figure 3: Uncertainty about each mean highest heart rate. Left: solid within the 95% confidence interval, fading outside. Right: width follows the t-distribution around the mean. Neither shows the spread of patients.</figcaption>
</figure>

In crowdsourced experiments on a general audience, with questions about polls,
weather and money, both shapes of <a href="#fig-shapes" class="quarto-xref">Figure 3</a> gave judgements closer to what the
statistics would support than *bar charts* with error bars did. Readers of bar
charts judged values inside the bar more likely than values above it, and expected
larger differences. A box plot drawn around the mean, with no bar, also did well
on some of these measures, so part of the gain may come from dropping the bar. The
authors add that how much this matters for real decisions is hard to say, and they
did not test the plain dot with whiskers that we have been drawing. Treat these
shapes as a good option, not a duty.

{{% lectures/code %}}

``` r
y <- seq(120, 180, 0.25)
cloud <- do.call(rbind, lapply(1:2, function(i) {
  t <- (y - rate["mean", i]) / rate["SE", i]
  df <- rate["n", i] - 1
  data.frame(x = i, y = y, group = levels(heart$group)[i],
             solid = pmin(1, 2 * pt(-abs(t), df) / 0.05),
             width = 0.4 * dt(t, df) / dt(0, df))
}))
cloud$group <- factor(cloud$group, levels(heart$group))
across <- data.frame(off = seq(-0.25, 0.25, 0.01))
gradient <- merge(transform(cloud, kind = "Gradient"), across)
violin <- transform(cloud[cloud$width > 0.002, ], kind = "Violin")
ggplot(mapping = aes(y = y, fill = group)) +
  geom_raster(aes(x = x + off, alpha = solid), gradient) +
  geom_ribbon(aes(xmin = x - width, xmax = x + width), violin) +
  facet_wrap(~kind) +
  scale_fill_manual(values = two) +
  scale_alpha_identity() +
  scale_x_continuous(breaks = 1:2, limits = c(0.4, 2.6),
                     labels = levels(heart$group)) +
  guides(fill = "none") +
  labs(x = NULL, y = "Highest heart rate (beats a minute)")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
sick <- heart$thalach[heart$disease]
set.seed(1)
caught <- replicate(2000, {
  ci <- t.test(sample(sick, 30, replace = TRUE))$conf.int
  ci[1] <= mean(sick) && mean(sick) <= ci[2]
})
mean(caught)
```

    [1] 0.95

{{% lectures/then %}}
How readers see whiskers, and softer shapes
{{% /lectures/then %}}
{{% /lectures/code %}}

## Overlap is not a test

The doctor has found a shortcut. "So if the two whiskers do not touch, the
difference is real, and if they do, it is not."

For heart rate the whiskers are so far apart that the shortcut does no harm. Try it
on blood pressure at rest in the same patients, counted in millimetres of mercury
(mm Hg).

<figure id="fig-overlap">
<img src="figures/fig-overlap-1.svg" alt="Left panel: two means, about 129 and 134 mm Hg, whose confidence intervals overlap a little, near 131. Right panel: the difference, about 5 mm Hg, with an interval from about 1 to 9 that stays above the dashed line at zero." loading="lazy">
<figcaption>Figure 4: Resting blood pressure in 164 patients without and 138 with heart disease. Left: the mean of each group with its 95% confidence interval. Right: the difference of the two means with its 95% confidence interval; the dashed line marks no difference.</figcaption>
</figure>

On the left of <a href="#fig-overlap" class="quarto-xref">Figure 4</a> the two 95% confidence intervals share some ground. On
the right is the difference itself.

{{% lectures/walkthrough id="1" %}}
Do two overlapping intervals mean no difference?
<!--slot-->

1.  Read the two mean blood pressures, with disease and without, each with half
    the length of its 95% confidence interval.

    134.40 ± 3.15 and 129.25 ± 2.50

2.  The two intervals share a stretch of values. By the doctor's rule there is
    nothing to report.

    131.2 to 131.7

3.  Now subtract one mean from the other.

    134.40 − 129.25 = 5.15

4.  The difference needs a whisker of its own. The two halves do not simply add.
    They combine like the short sides of a right triangle, whose long side is
    shorter than both together.

    √(3.15² + 2.50²) = 4.02

{{% lectures/result %}}

The difference is about 5 mm Hg, and plausible
values run from 1.1 to
9.2 (a 95% confidence interval). Zero is not
among them, although the two groups' intervals overlap.

{{% /lectures/result %}}
{{% lectures/formula %}}

For two independent groups with half-lengths \(a\) and <span class="lc-nowrap">\(b\),</span> the half-length for
the difference is roughly

$$\sqrt{a^2 + b^2}$$

The interval in the result comes from Welch's t-test, which gives almost the same.

For reading other people's figures, Cumming and colleagues give a rule for two
independent groups of at least 10. When two 95% confidence intervals overlap by
half of one whisker, the p-value is about 0.05. When they only touch, it is about
0.01. Our two overlap by
0.5
mm Hg, much less than half a whisker, and p is 0.012, as the
rule would have us expect.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

If there were no difference at all, a gap this large or larger, either way, would
turn up in about 12 studies in 1,000
(p = 0.012).

{{% lectures/takeaway %}}

If the question is about a difference, draw the difference with its interval.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
bp <- sapply(split(heart$trestbps, heart$group), spread)
round(rbind(low = bp["mean", ] - bp["CI", ],
            mean = bp["mean", ],
            high = bp["mean", ] + bp["CI", ]), 1)
```

         No disease Disease
    low       126.8   131.2
    mean      129.2   134.4
    high      131.7   137.6

``` r
ill <- heart$trestbps[heart$disease]
well <- heart$trestbps[!heart$disease]
test <- t.test(ill, well)
round(c(difference = mean(ill) - mean(well),
        low = test$conf.int[1], high = test$conf.int[2]), 1)
```

    difference        low       high 
           5.1        1.1        9.2 

``` r
signif(test$p.value, 2)
```

    [1] 0.012

``` r
panels <- c("Each group", "Disease minus no disease")
points <- data.frame(
  panel = factor(panels[c(1, 1, 2)], levels = panels),
  what = factor(c("No disease", "Disease", "Difference"),
                c("No disease", "Disease", "Difference")),
  y = c(bp["mean", ], mean(ill) - mean(well)),
  low = c(bp["mean", ] - bp["CI", ], test$conf.int[1]),
  high = c(bp["mean", ] + bp["CI", ], test$conf.int[2]))
zero <- data.frame(panel = factor(panels[2], levels = panels))
ggplot(points, aes(what, y)) +
  geom_hline(aes(yintercept = 0), zero, linetype = "dashed") +
  geom_pointrange(aes(ymin = low, ymax = high),
                  linewidth = 1, size = 0.7) +
  facet_wrap(~panel, scales = "free") +
  labs(x = NULL, y = "Resting blood pressure (mm Hg)")
```

{{% /lectures/code %}}

## The mean is not the patient

Suppose we now do everything properly. A reader could still leave with the wrong
idea.

Jake Hofman, Daniel Goldstein and Jessica Hullman asked people recruited online to
imagine a game in which a better piece of equipment might help them win.[^7]
In truth it would win in 57 games of 100. One half saw average results with 95%
prediction intervals, and guessed 67 on average. The other half saw the same data
with 95% confidence intervals.

{{% lectures/keynumber %}}
86
<!--slot-->

wins in 100 games was the average guess of those readers, against a truth of 57.
They were also willing to pay more for the equipment.

{{% /lectures/keynumber %}}

Short whiskers on a mean looked like a big effect on a person. In a second
experiment, the same confidence intervals on a taller axis, with room for the
spread of outcomes, helped only in part.

These were members of the public playing an invented game, not clinicians reading
a trial. Whether experts are misled in the same way is open, though the authors
suspect so. For comparing groups, Cumming and colleagues advise whiskers about the
mean, not the standard deviation.

That need not clash with what the game showed, if we show both things: how sure we
are of the means, and how patients spread around them. A prediction interval shows
that spread well only if single patients follow a bell curve, and ours do not
quite. With this many patients, we can simply show them.

{{% lectures/deeper %}}
Does a bell curve fit these heart rates?
<!--slot-->

A prediction interval asks more of the data than a confidence interval does:
single patients, not just averages, must follow a bell curve, and more patients do
not help with that. So we check.

A bell curve would leave about four of 164 patients below the
prediction interval and four above. Without disease there are
7 below and
1 above:
the heart rates have a longer tail downwards than upwards.

The interval holds about the right share of patients, but sits too high. Its ends
are 120 and
196, while the middle 95% of the patients
themselves run from 115 to
188. With disease, too, the
upper end is generous: 184 against
176.

{{% lectures/code %}}

``` r
sapply(split(heart$thalach, heart$group), function(x) {
  half <- spread(x)[["PI"]]
  c(below = sum(x < mean(x) - half),
    above = sum(x > mean(x) + half),
    bottom = quantile(x, 0.025, names = FALSE),
    top = quantile(x, 0.975, names = FALSE))
})
```

           No disease Disease
    below       7.000   3.000
    above       1.000   1.000
    bottom    115.000  95.425
    top       187.925 175.725

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Can a reader count patients instead of reading whiskers? Yes, and the box below
shows two ways.

{{% lectures/deeper %}}
Patients you can count
<!--slot-->

Intervals are a language. Counting is something everybody already does. So take
one patient without disease and one with, and ask who reached the higher heart
rate. Over every possible pair of our patients, the one with disease is higher in
only 25
of 100. We can also draw such pairs at random, twenty times over.

<figure id="fig-draws">
<img src="figures/fig-draws-1.svg" alt="Twenty small panels, each with a circle and a triangle joined by a line. In the eleven other panels the line falls from the patient without disease to the patient with it, in some only slightly. Nine panels are marked reversed, and there the line rises." loading="lazy">
<figcaption>Figure 5: Twenty draws of two patients, one without heart disease (circle) and one with it (triangle). Panels marked ‘reversed’ are those where the patient with disease reached the higher heart rate.</figcaption>
</figure>

Our page shows 9 reversed pairs out of 20. Over all possible pairs
the one with disease is higher in 25 of 100, which would be
about 5 panels. We drew a page from the far end: only about
3 pages in 100 show as many as ours, or
more. Choosing another random draw until the picture agreed with us would be easy,
and we will not. Twenty draws are a small sample too.

The idea comes from Hullman, Paul Resnick and Eytan Adar, whose **hypothetical
outcome plots** show draws one after another, as an animation.[^8] Their readers
judged how often one quantity exceeds another much more accurately that way than
from error bars or violins. For a single quantity the three did about equally well
on most questions. Our page stands still. Laying the draws side by side is *our*
adaptation: the authors mention it as a possibility, and did not test it.

Pairs drawn at random wobble from one page to the next. For a steadier picture,
line up one group from the lowest heart rate to the highest, and pick twenty
values at even steps along the line. Each dot then stands for one patient in
twenty. This is a **quantile dotplot**.

<figure id="fig-dots">
<img src="figures/fig-dots-1.svg" alt="Two panels of twenty stacked dots. Without disease, 15 dots lie at or above the dashed line at 150 and 5 below. With disease, 7 lie at or above it and 13 below." loading="lazy">
<figcaption>Figure 6: Highest heart rate as quantile dotplots: in each panel, one dot is one patient in twenty, placed in steps of 5 beats. The dashed line marks 150 beats a minute.</figcaption>
</figure>

The doctor likes 150 beats a minute as the mark of a patient who gave the test a
fair go. Of 20 patients without disease, how many reach it? Count the dots in
<a href="#fig-dots" class="quarto-xref">Figure 6</a> from the dashed line rightwards:
15. With disease:
7. No formula is needed.

Matthew Kay and colleagues introduced these plots for bus arrival times, with dots
taken from a model's prediction rather than straight from the data.[^9] In their
online experiment, a plot of 20 dots gave probability estimates that scattered less
than those from a smooth curve. A plot of 100 dots did not, presumably because
nobody counts that far. They studied bus riders, not patients.

{{% lectures/code %}}

``` r
well <- heart$thalach[!heart$disease]
set.seed(1)
a <- sample(well, 20, replace = TRUE)
b <- sample(sick, 20, replace = TRUE)
sum(b > a) # pairs where the patient with disease is higher
```

    [1] 9

``` r
title <- ifelse(b > a, paste(1:20, "reversed"), 1:20)
draws <- data.frame(
  draw = factor(rep(title, 2), levels = title),
  group = factor(rep(levels(heart$group), each = 20),
                 levels = levels(heart$group)),
  rate = c(a, b))
ggplot(draws, aes(group, rate)) +
  geom_line(aes(group = draw), colour = "grey60") +
  geom_point(aes(colour = group, shape = group), size = 2.5) +
  facet_wrap(~draw, ncol = 4) +
  scale_colour_manual(values = two) +
  scale_x_discrete(labels = NULL) +
  scale_y_continuous(breaks = c(125, 175),
                     expand = expansion(mult = 0.15)) +
  labs(x = NULL, y = "Highest heart rate (beats a minute)",
       colour = NULL, shape = NULL)
```

``` r
higher <- mean(outer(sick, well, ">"))
round(100 * higher)
```

    [1] 25

``` r
pages <- replicate(2000, sum(sample(sick, 20, TRUE) >
                               sample(well, 20, TRUE)))
mean(pages >= sum(b > a)) # pages with at least as many
```

    [1] 0.031

``` r
p <- (1:20 - 0.5) / 20
dots <- data.frame(
  group = rep(levels(heart$group), each = 20),
  rate = c(quantile(well, p), quantile(sick, p)))
dots$bin <- floor(dots$rate / 5) * 5 + 2.5
dots$stack <- ave(dots$rate, dots$group, dots$bin,
                  FUN = seq_along)
table(dots$group, dots$rate >= 150)
```

                
                 FALSE TRUE
      Disease       13    7
      No disease     5   15

``` r
dots$group <- factor(dots$group, levels = levels(heart$group))
ggplot(dots, aes(bin, stack, colour = group)) +
  geom_vline(xintercept = 150, linetype = "dashed") +
  geom_point(size = 4) +
  facet_wrap(~group, ncol = 1) +
  scale_colour_manual(values = two) +
  scale_y_continuous(limits = c(0.5, 6), breaks = NULL) +
  guides(colour = "none") +
  labs(x = "Highest heart rate (beats a minute)", y = NULL)
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## The figure we send back

Now we can give the editor the patients, the means with a named interval, and the
difference with its own.

<figure id="fig-repaired">
<img src="figures/fig-repaired-1.svg" alt="Under the title, two stacks of dots on one heart rate axis. The patients without disease centre near 158, those with disease near 139, and the two shapes overlap widely. A short black line marks each mean. A second panel shows the difference, about 19 beats, with an interval from about 14 to 24, well away from a dashed line at zero." loading="lazy">
<figcaption>Figure 7: Highest heart rate in an exercise test: 164 patients without heart disease and 138 with it, all examined for a suspected heart problem at the Cleveland Clinic. Above: one dot a patient, in steps of 4 beats, and each mean with its 95% confidence interval. Below: the difference of the means with its 95% confidence interval. The dashed line marks no difference.</figcaption>
</figure>

Read <a href="#fig-repaired" class="quarto-xref">Figure 7</a> from the top. The two shapes overlap, so a single heart rate
does not sort a patient into sick or well. Take one patient from each group: the
one without disease has the higher rate in
75
pairs of 100, not in all of them (ties count as half). The black whiskers do not come near each
other, so the means differ by more than chance would easily produce. Below is the
size of that difference: 19 beats a minute, with a 95%
confidence interval from 14 to
24.

And what we may not say. The figure does not show that disease lowered anybody's
heart rate. The patients with disease are also older, and heart rate
[falls with age](/lectures/biostatistics/par-meandiff/#how-big-is-the-gap). The
interval covers the luck of which patients came in. It does not cover how they
were chosen, or how each test was run and when it was stopped.

Beside the old figure goes a short list, for every figure with error bars:

1.  Say what the whiskers are, and how many patients stand behind each.
2.  If the point is a difference, draw the difference with its interval.
3.  Show the patients, or their spread, as well as the mean.
4.  Check what your interval assumes.

{{% lectures/code %}}

``` r
gap <- t.test(well, sick)
heart$bin <- floor(heart$thalach / 4) * 4 + 2
stack <- ave(heart$thalach, heart$group, heart$bin,
             FUN = seq_along)
base <- c("No disease" = 1.7, "Disease" = 0)
heart$y <- base[as.character(heart$group)] + 0.06 * stack
panels <- c("Patients, with each mean",
            "Difference in means (no disease minus disease)")
heart$panel <- factor(panels[1], levels = panels)
marks <- data.frame(
  panel = factor(panels[c(1, 1, 2)], levels = panels),
  x = c(rate["mean", ], -diff(gap$estimate)),
  low = c(rate["mean", ] - rate["CI", ], gap$conf.int[1]),
  high = c(rate["mean", ] + rate["CI", ], gap$conf.int[2]),
  y = c(base - 0.15, 0))
```

``` r
rows <- data.frame(panel = factor(panels[1], levels = panels),
                   y = base + 0.62, label = names(base))
none <- data.frame(panel = factor(panels[2], levels = panels))
ggplot(marks, aes(x, y)) +
  geom_point(aes(bin, y, colour = group), heart, size = 1) +
  geom_vline(aes(xintercept = 0), none, linetype = "dashed") +
  geom_pointrange(aes(xmin = low, xmax = high),
                  linewidth = 1, size = 0.6) +
  geom_text(aes(70, y, label = label), rows, hjust = 0) +
  facet_wrap(~panel, ncol = 1, scales = "free") +
  scale_colour_manual(values = two) +
  scale_y_continuous(breaks = NULL,
                     expand = expansion(add = 0.15)) +
  guides(colour = "none") +
  labs(title = paste("Highest heart rate is lower with disease",
                     "on average,\nyet many patients overlap"),
       x = "Beats a minute", y = NULL)
```

{{% /lectures/code %}}

## Next morning

The doctor reads the caption twice, which from the doctor is applause. "Good. But
that was one morning, one test each. Do our patients get *better* over time?"

Our whiskers cannot help there. They compare different people. When the same
patients are measured twice, whiskers on the two means say nothing about how much
each one changed, and Cumming and colleagues give that a rule of its own. What
happens when the average falls, and some patients do not, is the subject of [The Average Went Down](/lectures/data-visualization/change/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: Cumming, G., Fidler, F., & Vaux, D. L. (2007). Error bars in
    experimental biology. *The Journal of Cell Biology*, 177(1), 7--11.
    <https://doi.org/10.1083/jcb.200611141>. Guidance, written for experimental
    biology.

[^3]: Greenland, S., Senn, S. J., Rothman, K. J., Carlin, J. B., Poole, C.,
    Goodman, S. N., & Altman, D. G. (2016). Statistical tests, P values, confidence
    intervals, and power: a guide to misinterpretations. *European Journal of
    Epidemiology*, 31(4), 337--350. <https://doi.org/10.1007/s10654-016-0149-3>

[^4]: Belia, S., Fidler, F., Williams, J., & Cumming, G. (2005). Researchers
    misunderstand confidence intervals and standard error bars. *Psychological
    Methods*, 10(4), 389--396. <https://doi.org/10.1037/1082-989X.10.4.389>

[^5]: Hullman, J. (2020). Why authors don't visualize uncertainty. *IEEE
    Transactions on Visualization and Computer Graphics*, 26(1), 130--139.
    <https://doi.org/10.1109/TVCG.2019.2934287>

[^6]: Correll, M., & Gleicher, M. (2014). Error bars considered harmful:
    exploring alternate encodings for mean and error. *IEEE Transactions on
    Visualization and Computer Graphics*, 20(12), 2142--2151.
    <https://doi.org/10.1109/TVCG.2014.2346298>

[^7]: Hofman, J. M., Goldstein, D. G., & Hullman, J. (2020). How visualizing
    inferential uncertainty can mislead readers about treatment effects in
    scientific results. *Proceedings of CHI 2020*, 1--12.
    <https://doi.org/10.1145/3313831.3376454>. The numbers are from the first
    experiment, where the text beside each chart matched the chart.

[^8]: Hullman, J., Resnick, P., & Adar, E. (2015). Hypothetical outcome plots
    outperform error bars and violin plots for inferences about reliability of
    variable ordering. *PLOS ONE*, 10(11), e0142444.
    <https://doi.org/10.1371/journal.pone.0142444>

[^9]: Kay, M., Kola, T., Hullman, J. R., & Munson, S. A. (2016). When (ish) is
    my bus? User-centered visualizations of uncertainty in everyday, mobile
    predictive systems. *Proceedings of CHI 2016*, 5092--5103.
    <https://doi.org/10.1145/2858036.2858558>
