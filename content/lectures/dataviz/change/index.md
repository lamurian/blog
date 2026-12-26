---
title: The Average Went Down
description: >-
  The journal sends back a single falling line under a proud title. We give each
  patient a line of their own, find some who went the other way, and learn to
  draw a change instead of two averages. Then somebody asks for a second axis.
date: 2026-12-26T00:00:00.000Z
weight: 50
tags:
  - data-visualization
  - r
params:
  kind: lecture
---


The next figure in the editor's pile has one line in it. It starts high at month 0,
steps down at month 3 and again at month 6, and above it stands a headline you may
remember from [your review of the study](/lectures/biostatistics/appraisal/): "Our
exercise programme lowers cholesterol."

The editor has written underneath: "Please show the patients, not only their
average. And how do you know what lowered it?"

The first request puzzles the doctor. "It is the same data. The average of the
patients is the patients."

## One line, going down

The follow-up of 60 patients is **simulated**. Their starting values come from the
folder,[^1] but the six months that follow never happened. We read the file and
ask for the three averages.

Mean cholesterol was 285 mg/dL at the start,
275 at three months and 264 at six. Here
is the figure as it went to the journal.

<figure id="fig-sent">
<img src="figures/fig-sent-1.svg" alt="A single line with three dots under the title: Our exercise programme lowers cholesterol. Mean cholesterol falls from about 285 at month 0 to 275 at month 3 and 264 at month 6. The vertical axis starts just below the lowest mean." loading="lazy">
<figcaption>Figure 1: The figure as we sent it: mean cholesterol of 60 patients at months 0, 3 and 6. Its title claims what these data cannot show. Simulated data.</figcaption>
</figure>

Before we touch the drawing, the title has to go. These patients were chosen
*because* their cholesterol was 240 or more, and there is nobody without the
programme to compare them with. People picked for a high reading tend to read lower
the next time, whatever happens in between. This is regression to the mean, and the
statistics course [shows it at work](/lectures/biostatistics/appraisal/#would-they-have-fallen-anyway)
on invented people who are given nothing at all. No redrawing repairs a missing
comparison group. A figure can say what was measured, and no more.

That leaves the line. It is made of three averages, one for each visit. It cannot
say whether every patient came down by a little, or some came down a lot while
others went up. Both would draw this line. The sentence in the doctor's head is
"cholesterol came down", and the editor is asking: in whom?

{{% lectures/code %}}

``` r
followup <- read.csv("../../data/followup.csv") # simulated
nrow(followup)
```

    [1] 60

``` r
range(followup$chol_0)
```

    [1] 240 409

``` r
months <- c(0, 3, 6)
chol <- as.matrix(followup[c("chol_0", "chol_3", "chol_6")])
means <- data.frame(month = months, chol = colMeans(chol))
round(means$chol, 1)
```

    [1] 285.1 275.4 263.8

``` r
library(ggplot2)
ggplot(means, aes(month, chol)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = months) +
  labs(title = "Our exercise programme lowers cholesterol",
       x = "Month", y = "Mean cholesterol (mg/dL)")
```

{{% /lectures/code %}}

## Give every patient a line

So we draw every patient. The plot wants one row for each reading, and the file has
one row for each patient, so we stack the three columns.

<figure id="fig-all">
<img src="figures/fig-all-1.svg" alt="Sixty crossing lines in sixty colours between about 170 and 440 mg/dL. Most slope gently downwards, but they zigzag and cross so much that hardly any single patient can be followed." loading="lazy">
<figcaption>Figure 2: Cholesterol of each of the 60 patients at months 0, 3 and 6, one colour per patient. Simulated data.</figcaption>
</figure>

The editor asked for patients and, in <a href="#fig-all" class="quarto-xref">Figure 2</a>, has them. This is a **spaghetti
plot**, and the name is not a compliment. The sixty colours mean nothing, and a
legend for them would be taller than the plot.

Still, it has told us something that the mean did not: lines go both ways. We count
who ended lower, who ended higher, and who did what the average did, going down at
both steps.

At month 6, 51 patients were lower than at the start,
1 was the same and 8 were
higher. The changes run from a fall of 79 to a rise of
35. And only 18 of the 60 came down at both
steps. The line of means describes a journey that most of them did not make.

{{% lectures/code %}}

``` r
long <- data.frame(patient = rep(followup$patient, 3),
                   month = rep(months, each = 60),
                   chol = c(chol))
followup$change <- followup$chol_6 - followup$chol_0
long$rose <- rep(followup$change > 0, 3)
nrow(long)
```

    [1] 180

``` r
ggplot(long, aes(month, chol, colour = factor(patient))) +
  geom_line() +
  scale_x_continuous(breaks = months) +
  labs(x = "Month", y = "Cholesterol (mg/dL)") +
  theme(legend.position = "none")
```

``` r
with(followup, c(lower = sum(change < 0), same = sum(change == 0),
                 higher = sum(change > 0)))
```

     lower   same higher 
        51      1      8 

``` r
down_twice <- with(followup, chol_3 < chol_0 & chol_6 < chol_3)
c(fell_at_both_steps = sum(down_twice))
```

    fell_at_both_steps 
                    18 

``` r
c(largest_fall = min(followup$change),
  largest_rise = max(followup$change))
```

    largest_fall largest_rise 
             -79           35 

{{% /lectures/code %}}

## Grey for most, colour for a few

The first way out of the spaghetti is to keep every line and let most of them fall
back. We draw them grey, pick out the ones our sentence is about, and lay the mean
on top.

<figure id="fig-grey">
<img src="figures/fig-grey-1.svg" alt="Many thin grey lines with eight dashed orange ones among them, which end higher than they began. A thick dark line for the mean falls gently from 285 to 264, far less than the spread between patients." loading="lazy">
<figcaption>Figure 3: The same 60 lines. Dashed orange: patients whose cholesterol was higher at month 6 than at month 0. Thick: the mean. Simulated data.</figcaption>
</figure>

Now the eight can be found, and the mean is seen for what it is: a gentle slope
through a wide crowd. Note how the coloured lines were chosen. "Higher at month 6
than at month 0" is a rule, it applies to everybody, and it is written on the
figure. Picking three patients who illustrate your point nicely is not highlighting.
It is casting.

{{% lectures/code %}}

``` r
up <- long[long$rose, ]
ggplot(long, aes(month, chol, group = patient)) +
  geom_line(colour = "grey75") +
  geom_line(data = up, colour = "#8a4b00", linetype = "42",
            linewidth = 0.8) +
  geom_line(data = means, aes(group = 1), linewidth = 2,
            colour = "#161c26") +
  scale_x_continuous(breaks = months) +
  labs(subtitle = paste("Dashed: higher at month 6 than at the",
                        "start\nThick: mean of all 60"),
       x = "Month", y = "Cholesterol (mg/dL)")
```

{{% /lectures/code %}}

## A small chart for each

The second way out is small multiples: one little chart per patient, all on the same
axes. The order matters. We sort from the largest fall to the largest rise, so that
a patient's place means something.

<figure id="fig-multiples">
<img src="figures/fig-multiples-1.svg" alt="Sixty small line charts in six rows of ten. The first panels slope steeply down, the middle ones gently down with many zigzags, and the last eight, dashed orange, end higher than they started." loading="lazy">
<figcaption>Figure 4: One panel per patient, from the largest fall (top left) to the largest rise (bottom right) between month 0 and month 6. Month runs left to right. Dashed orange: higher at month 6. Simulated data.</figcaption>
</figure>

Nothing overlaps in <a href="#fig-multiples" class="quarto-xref">Figure 4</a>. Any patient can be followed, including the ones
who went down and came back. The price is that each chart is the size of a stamp,
and comparing the height of two stamps far apart is work.

Which serves the reader better, one chart or many? One experiment speaks to it.
Sixteen engineering students read invented time series, with two, four or eight
lines.[^2] With all lines in one chart they were quicker at finding which was
highest at a given moment. With a chart each they were quicker at comparing values
taken from different lines at different times. Neither made them more often right,
and more lines made them slower and less accurate. That goes up to eight lines. We
found no experiment with anything like sixty patients, so for our case this is
reasoning, not evidence.

{{% lectures/code %}}

``` r
long$place <- rep(rank(followup$change, ties.method = "first"), 3)
ggplot(long, aes(month, chol, colour = rose, linetype = rose)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~place, ncol = 10) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(breaks = c(200, 300, 400)) +
  labs(x = NULL, y = "Cholesterol (mg/dL)") +
  theme(strip.text = element_blank(),
        axis.text.x = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.position = "none")
```

{{% /lectures/code %}}

## Sort the changes

The third way out asks what we care about. If it is the change, draw the change and
nothing else: one bar per patient, sorted. Cancer trials often show the sizes of
tumours like this and call it a waterfall plot.

<figure id="fig-sorted">
<img src="figures/fig-sorted-1.svg" alt="Sixty bars in rising order. Fifty-one point down from zero, the longest to minus 79. One patient has no bar, having not changed. Eight short bars point up at the right, the longest to plus 35." loading="lazy">
<figcaption>Figure 5: Change in cholesterol from month 0 to month 6, one bar per patient, sorted. Bars below zero are falls. Simulated data.</figcaption>
</figure>

Who fell, who rose and how much are all visible in <a href="#fig-sorted" class="quarto-xref">Figure 5</a>, and nothing tangles.
Bars are right here because a change has a true zero, so their length means
something. What is lost is where each patient started, and month 3.

{{% lectures/code %}}

``` r
followup$place <- rank(followup$change, ties.method = "first")
ggplot(followup, aes(place, change, fill = change > 0)) +
  geom_col(width = 0.8, colour = NA) +
  geom_hline(yintercept = 0) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Patients, sorted", y = "Change (mg/dL)") +
  theme(legend.position = "none", axis.text.x = element_blank(),
        panel.grid.major.x = element_blank())
```

{{% /lectures/code %}}

## Two readings of one person belong together

"Sixty lines, sixty stamps, sixty bars," says the doctor. "Journals print means with
error bars. Do that."

We can. Each month gets its mean and 95% confidence interval.

<figure id="fig-bars">
<img src="figures/fig-bars-1.svg" alt="Three dots falling from 285 to 264, each with a long vertical error bar of about 11 mg/dL either way. The interval of month 0 and that of month 6 overlap very slightly, near 275." loading="lazy">
<figcaption>Figure 6: Mean cholesterol at each month with its own 95% confidence interval. 60 patients, simulated data.</figcaption>
</figure>

The interval for month 0 reaches down to 275.2, and that for
month 6 up to 275.3. They overlap. It is tempting to conclude
that there is barely a difference here.

Those bars answer how well we know the average cholesterol at one visit, among
people who differ a great deal from each other. They say nothing about how much each
person changed. To see that, we do something outrageous and give every patient the
month 6 reading of a randomly drawn one.

The sixty readings of each month are the same as before, so the dots and bars of
<a href="#fig-bars" class="quarto-xref">Figure 6</a> would not move by a hair. The changes are now quite different. Their
standard deviation goes from 23 to 57.
The interval for the mean fall, which ran from
15 to
27 mg/dL, now runs from
7 to 36. The
figure cannot tell our patients from a shuffled deck, so neither can its reader.

The reason is that a patient who starts high tends to stay high. The correlation
between month 0 and month 6 is 0.85.
So people differ much more from each other than each differs from their own starting
point. A guide to error bars in experimental biology makes this a rule: for repeated
measurements on the same subjects, intervals drawn at each time are irrelevant to
comparisons over time.[^3] The authors of a review of physiology papers
illustrate it with three sets of paired data: nearly the same means and standard
errors, and quite different patterns of change in the individuals behind
them.[^4] Paired data have to be drawn as pairs, or as differences.

{{% lectures/code %}}

``` r
ci <- apply(chol, 2, function(x) t.test(x)$conf.int)
means$low <- ci[1, ]
means$high <- ci[2, ]
round(means, 1)
```

           month  chol   low  high
    chol_0     0 285.1 275.2 295.1
    chol_3     3 275.4 263.6 287.1
    chol_6     6 263.8 252.3 275.3

``` r
ggplot(means, aes(month, chol)) +
  geom_line(colour = "grey60") +
  geom_pointrange(aes(ymin = low, ymax = high),
                  colour = "#0f7981", linewidth = 1) +
  scale_x_continuous(breaks = months) +
  labs(x = "Month", y = "Mean cholesterol (mg/dL)")
```

``` r
about <- function(x) c(mean = mean(x), sd = sd(x),
                       low = t.test(x)$conf.int[1],
                       high = t.test(x)$conf.int[2])
set.seed(1)
mixed <- sample(followup$chol_6) - followup$chol_0
round(rbind(own = about(followup$change),
            shuffled = about(mixed)))
```

             mean sd low high
    own       -21 23 -27  -15
    shuffled  -21 57 -36   -7

{{% /lectures/code %}}

## Draw the change itself

We want to talk about the change, so we compute it for each patient and then take the
mean and interval of those. This is what a paired t test works with.

The mean change is a fall of 21 mg/dL, with a 95%
confidence interval from 15 to
27. Now we put it in the picture: the
readings on the left, the changes on the right, one dot for each patient, the mean
and its interval beside them, and a line at zero.

<figure id="fig-estimate">
<img src="figures/fig-estimate-1.svg" alt="Two panels. On the left, sixty thin lines and a thick mean that falls gently. On the right, sixty dots for the changes, mostly below a zero line, eight orange triangles above it, and to their right the mean change near minus 21 with a short interval that stays well below zero." loading="lazy">
<figcaption>Figure 7: Left: every patient at months 0, 3 and 6, and the mean (thick). Right: each patient’s change from month 0 to month 6, with the mean change and its 95% confidence interval. Orange dashed lines and triangles: higher at month 6. Simulated data.</figcaption>
</figure>

The right panel of <a href="#fig-estimate" class="quarto-xref">Figure 7</a> holds two different kinds of spread, and shows both.
The dots say how much patients differ, from 79 down to
35 up. The short bar says how well we know their average.
Nobody can mistake one for the other while both are in view. The bar is about patients
like these. It is not a forecast for the next one, and it is not the effect of the
programme.

A layout like this is called an **estimation graphic**: the data, and beside them the
difference with its interval. A letter in *Nature Methods* made the case for it and
offered free software to draw it.[^5] Weigh it for what it is. It is a two-page
letter, not a study. We could not tell whether it was peer reviewed, and the longer
preprint that we read was not. It argues for a design and does not test it on
readers. We find the argument good.

{{% lectures/code %}}

``` r
round(about(followup$change), 1)
```

     mean    sd   low  high 
    -21.3  23.5 -27.4 -15.3 

``` r
panels <- c("Cholesterol (mg/dL)", "Change by month 6 (mg/dL)")
panel <- function(i) factor(panels[i], panels)
set.seed(1) # scatter the dots the same way every time
dots <- data.frame(x = runif(60, -1, 0.3), y = followup$change,
                   rose = followup$change > 0, panel = panel(2))
gain <- about(followup$change)
avg <- data.frame(x = 0.9, y = gain[["mean"]], panel = panel(2),
                  low = gain[["low"]], high = gain[["high"]])
long$panel <- panel(1)
estimate <- ggplot(mapping = aes(colour = rose)) +
  geom_line(data = long, aes(month, chol, group = patient,
                             linetype = rose)) +
  geom_line(data = cbind(means, panel = panel(1)),
            aes(month, chol), colour = "#161c26", linewidth = 2) +
  geom_hline(data = avg, aes(yintercept = 0)) +
  geom_point(data = dots, aes(x, y, shape = rose), size = 2) +
  geom_pointrange(data = avg, aes(x, y, ymin = low, ymax = high),
                  colour = "#161c26", linewidth = 1.2) +
  facet_wrap(~panel, scales = "free") +
  scale_x_continuous(breaks = function(range)
    if (diff(range) > 4) months else numeric(0)) +
  scale_colour_manual(values = c("grey60", "#8a4b00")) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none")
estimate
```

{{% /lectures/code %}}

## Before against after

There is one more way to show pairs. Put the first reading across, the last reading
up, and draw the line on which the two are equal.

<figure id="fig-scatter">
<img src="figures/fig-scatter-1.svg" alt="Scatter plot of 60 patients with a diagonal line of no change. Most circles lie below the line and eight orange triangles above it. All points are to the right of a dashed vertical line at 240 on the month 0 axis, while at month 6 many are below 240." loading="lazy">
<figcaption>Figure 8: Cholesterol at month 6 against cholesterol at month 0. On the diagonal, no change; below it, lower at month 6. Nobody under 240 at month 0 was chosen. Simulated data.</figcaption>
</figure>

Below the diagonal of <a href="#fig-scatter" class="quarto-xref">Figure 8</a> a patient ended lower, above it higher, and the
distance from the line shows by how much. The picture also shows how these people
were picked. There is a wall at 240 on the month 0 axis and none on the other, where
17 patients now read under 240. A reader who sees that
wall can start to doubt the old headline without being told.

If what you follow is an event, such as death or a return to hospital, none of these
will do, and you want a survival curve. We have no times to events. For how to draw
one, see the advice of Pocock, Clayton and Altman,[^6] and a survey of 1,174
people by Morris and colleagues, who mostly favoured adding a table of the numbers
still at risk and confidence intervals.[^7] Those were preferences, not tests of
understanding.

{{% lectures/code %}}

``` r
ggplot(followup, aes(chol_0, chol_6, colour = change > 0,
                     shape = change > 0)) +
  geom_abline(slope = 1, intercept = 0) +
  geom_vline(xintercept = 240, linetype = "dashed") +
  geom_point(size = 2.5) +
  annotate("text", x = 226, y = 430, angle = 90, hjust = 1,
           label = "none chosen under 240") +
  annotate("text", x = 390, y = 415, hjust = 1,
           label = "no change") +
  coord_equal(xlim = c(170, 430), ylim = c(170, 430)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Month 0 (mg/dL)", y = "Month 6 (mg/dL)") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## Two axes, any story you like

"Breathlessness got better too," says the doctor. "Put both on one plot.
Cholesterol on the left axis, breathlessness on the right. When two lines cross,
people sit up."

They do. The score runs from 0, none, to 4, severe. The plotting library draws a
second axis only if we write down how to convert the first into the second. Between
mg/dL and a breathlessness score there is no conversion, so we are free to invent
one. This function takes the month at which we would like the lines to cross, and how
many mg/dL one point of breathlessness should be worth on paper.

<figure id="fig-early">
<img src="figures/fig-early-1.svg" alt="Two falling lines that cross at month 1.5. The solid breathlessness line starts above the dashed cholesterol line and ends far below it. The right axis runs from about 1.4 to 2.6." loading="lazy">
<figcaption>Figure 9: Mean cholesterol (left axis) and mean breathlessness (right axis). The right axis was chosen to make the lines cross at a month and a half. Simulated data.</figcaption>
</figure>

A reader of <a href="#fig-early" class="quarto-xref">Figure 9</a> sees breathlessness racing down and overtaking cholesterol
early on. Now we slide and stretch the right axis, and touch nothing else.

<figure id="fig-late">
<img src="figures/fig-late-1.svg" alt="Two falling lines that cross at month 4.5. Now cholesterol starts above breathlessness, falls more steeply and ends below it. The right axis runs from 0 to 4." loading="lazy">
<figcaption>Figure 10: The same six means. The right axis now runs over the whole score, and the lines cross at month 4.5. Simulated data.</figcaption>
</figure>

In <a href="#fig-late" class="quarto-xref">Figure 10</a> it is cholesterol that falls faster and ends underneath. Both figures
are labelled, both use the same six numbers, and the second right axis even covers
the whole score, which looks like a virtue. The crossing is made entirely of our choice. A chart of data should
not let you decide in advance where its most striking feature will be.

What do experiments say? A much cited study of two scales showed *one* series at
two magnifications to fifteen people, so it cannot answer this.[^8] Closer
is an experiment with 68 undergraduates, who answered questions about line charts
with two series and two axes.[^9] Each chart came in two versions with the same
data: in one the axes covered the same range, in the other they did not. Right
answers fell from 81 in 100 to 16. The limits: students, only four such charts, and
series of the same kind, such as the tanks of two imaginary countries. With
cholesterol and breathlessness there is not even a "same range" to choose. Not
everybody would ban two axes. A case study from financial trading argues that they
help experts to notice when two prices stop moving together, though it reports no
experiment.[^10] A second axis that only restates the first in other units, mg/dL
and mmol/L, is harmless: there is still one line.

For our readers we draw two panels, one above the other, with months that line up.

<figure id="fig-panels">
<img src="figures/fig-panels-1.svg" alt="Two panels sharing the month axis. Above, breathlessness on a scale from 0 to 4 falls from 2.3 to 1.5. Below, cholesterol falls from 285 to 264." loading="lazy">
<figcaption>Figure 11: Mean cholesterol and mean breathlessness, each on its own panel. The breathlessness panel shows the whole score from 0 to 4. Simulated data.</figcaption>
</figure>

There is no crossing to admire, and each scale stands next to its own line. Do not
forget that a mean score hides people too. We count them.

Breathlessness was lower at month 6 in 44 patients, unchanged in
11 and worse in 5.

{{% lectures/code %}}

``` r
scores <- followup[c("breath_0", "breath_3", "breath_6")]
breath <- colMeans(scores)
both <- data.frame(month = rep(months, 2),
  what = rep(c("Cholesterol", "Breathlessness"), each = 3))
two_axes <- function(cross, worth) {
  here <- approx(months, means$chol, cross)$y
  there <- approx(months, breath, cross)$y
  both$height <- c(means$chol, here + worth * (breath - there))
  ggplot(both, aes(month, height, colour = what,
                   linetype = what)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2.5) +
    scale_x_continuous(breaks = months) +
    scale_y_continuous("Mean cholesterol (mg/dL)",
      limits = c(240, 305), sec.axis = sec_axis(
        ~ there + (. - here) / worth, "Mean breathlessness")) +
    scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
    labs(x = "Month", colour = NULL, linetype = NULL)
}
```

``` r
two_axes(cross = 1.5, worth = 60)
```

``` r
two_axes(cross = 4.5, worth = 17)
```

``` r
apart <- data.frame(month = both$month,
  value = c(means$chol, breath),
  what = rep(c("Cholesterol (mg/dL)", "Breathlessness (0 to 4)"),
             each = 3))
ends <- data.frame(month = 0, value = c(0, 4),
                   what = "Breathlessness (0 to 4)")
ggplot(apart, aes(month, value)) +
  geom_blank(data = ends) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(size = 2.5) +
  facet_wrap(~what, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = months) +
  labs(x = "Month", y = NULL)
```

``` r
moved <- followup$breath_6 - followup$breath_0
c(better = sum(moved < 0), same = sum(moved == 0),
  worse = sum(moved > 0))
```

    better   same  worse 
        44     11      5 

{{% /lectures/code %}}

## What goes back to the editor

The repaired figure is <a href="#fig-estimate" class="quarto-xref">Figure 7</a>. It lacks only a title that says what was
measured.

<figure id="fig-repaired">
<img src="figures/fig-repaired-1.svg" alt="Title: after six months cholesterol was lower on average, and higher in 8 of 60. Subtitle: simulated data, patients chosen for a high first reading, no comparison group. Below, the same two panels as before: patients' lines with the mean, and their changes with the mean change and its interval below zero." loading="lazy">
<figcaption>Figure 12: Cholesterol of 60 patients offered an exercise programme, chosen because it was 240 mg/dL or more, with no comparison group. Left: each patient and the mean (thick). Right: changes from month 0 to month 6, with the mean change and its 95% confidence interval. Orange: higher at month 6. Simulated data.</figcaption>
</figure>

Set <a href="#fig-repaired" class="quarto-xref">Figure 12</a> beside <a href="#fig-sent" class="quarto-xref">Figure 1</a>. Every patient is now in it, including the
8 who went up. The change is drawn as a change, with its
uncertainty. The title reports what was seen and gives the programme no credit, and
the line under it says why.

That answers the editor's first request. The second, what lowered it, is answered
too: with these data we cannot say. That is an answer, and it fits in a subtitle.

The doctor reads it twice, mourns the old headline briefly, and signs. Then they take
the next figure from the pile and hold it at arm's length. "Every number in this one
is right. I have checked them myself. So why do I not believe it?"

Can a picture still lie when all its numbers are true? That is the question of
[True Numbers, False Picture](/lectures/dataviz/distortion/).

{{% lectures/code %}}

``` r
estimate + labs(
  title = paste0("After six months, cholesterol was lower on ",
                 "average\nand higher in ",
                 sum(followup$change > 0), " of 60 patients"),
  subtitle = paste("Simulated. Chosen for a high first reading.",
                   "No comparison group."))
```

{{% /lectures/code %}}

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The follow-up in
    [followup.csv](/lectures/data/followup.csv) is simulated by us from these
    records.

[^2]: Javed, W., McDonnel, B., & Elmqvist, N. (2010). Graphical perception of
    multiple time series. *IEEE Transactions on Visualization and Computer Graphics*,
    16(6), 927--934. <https://doi.org/10.1109/TVCG.2010.162>

[^3]: Cumming, G., Fidler, F., & Vaux, D. L. (2007). Error bars in experimental
    biology. *The Journal of Cell Biology*, 177(1), 7--11.
    <https://doi.org/10.1083/jcb.200611141>. Guidance; the rule about repeated
    measurements is rule 8.

[^4]: Weissgerber, T. L., Milic, N. M., Winham, S. J., & Garovic, V. D.
    (2015). Beyond bar and line graphs: time for a new data presentation paradigm.
    *PLOS Biology*, 13(4), e1002128. <https://doi.org/10.1371/journal.pbio.1002128>

[^5]: Ho, J., Tumkaya, T., Aryal, S., Choi, H., & Claridge-Chang, A. (2019). Moving
    beyond P values: data analysis with estimation graphics. *Nature Methods*, 16(7),
    565--566. <https://doi.org/10.1038/s41592-019-0470-3>. The preprint is at
    <https://doi.org/10.1101/377978>.

[^6]: Pocock, S. J., Clayton, T. C., & Altman, D. G. (2002). Survival plots of
    time-to-event outcomes in clinical trials: good practice and pitfalls.
    *The Lancet*, 359(9318), 1686--1689.
    <https://doi.org/10.1016/S0140-6736(02)08594-X>

[^7]: Morris, T. P., Jarvis, C. I., Cragg, W., Phillips, P. P. J.,
    Choodari-Oskooei, B., & Sydes, M. R. (2019). Proposals on Kaplan--Meier plots in
    medical research and a survey of stakeholder views: KMunicate. *BMJ Open*, 9(9),
    e030215. <https://doi.org/10.1136/bmjopen-2019-030215>

[^8]: Isenberg, P., Bezerianos, A., Dragicevic, P., & Fekete, J.-D. (2011). A
    study on dual-scale data charts. *IEEE Transactions on Visualization and Computer
    Graphics*, 17(12), 2469--2478. <https://doi.org/10.1109/TVCG.2011.160>

[^9]: Rho, J., Rau, M. A., Bharti, S. K., Luu, R., McMahan, J., Wang, A., & Zhu, X.
    (2024). Various misleading visual features in misleading graphs: do they truly
    deceive us? *Proceedings of the Annual Meeting of the Cognitive Science Society*,
    46. [Full text](https://pages.cs.wisc.edu/~jerryzhu/pub/RhoCogSci2024.pdf). A
    conference paper without a DOI. Three of its authors have since published
    "Comparing the deceptive impact of misleading data visualizations" in *Computers &
    Education* (<https://doi.org/10.1016/j.compedu.2025.105508>), which we could not
    read, so nothing here rests on it.

[^10]: Brath, R., Hagerman, C., & Sorenson, E. (2020). Why two y-axes (Y2Y): a
    case study for visual correlation with dual axes. *2020 24th International
    Conference Information Visualisation (IV)*, 38--44.
    <https://doi.org/10.1109/IV51561.2020.00016>
