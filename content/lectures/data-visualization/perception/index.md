---
title: What the Eye Does First
description: >-
  A figure with one question and a sentence for a title still takes three looks.
  We find out which comparisons the eye makes well, and repair it step by step
  until it needs one.
date: 2022-09-10T00:00:00.000Z
weight: 20
tags:
  - data-visualization
  - r
aliases:
  - /lectures/dataviz/perception/
  - /lectures/dataviz/perception/slide/
params:
  kind: lecture
---


The doctor is holding the next figure from the editor's pile. "This one has a
sentence. It has one question. And I still have to look at it three times before I
see it."

This is annoying, because it has passed
[the slip on the wall](/lectures/data-visualization/purpose/): we know the reader, the question
and the answer. What we have not asked is what the reader's eyes must do to get from
the picture to that answer.

## It passes the slip and still fails

The figure is about the kind of chest pain recorded for each patient. The folder
holds the records of heart patients examined at the Cleveland Clinic in the
1980s.[^1] As before, we drop a row that appears twice and put right a label
that had been [turned around](/lectures/biostatistics/independence/).

**Angina** is chest pain that comes from a heart short of blood. The records sort it
into *typical* angina and *atypical* angina, which is only partly like the typical
kind. They keep a class for pain that is not angina, and one for patients with no
chest pain symptoms at all, the *asymptomatic*.

The editor got a **stacked bar** chart: one bar for each group of patients, cut into
coloured pieces, one for each kind of chest pain.

<figure id="fig-sent">
<img src="figures/fig-sent-1.svg" alt="Two stacked bars, patients without and with heart disease, under the title: Most patients with heart disease had no symptoms of chest pain. Each bar has four coloured pieces named in a legend. The piece for no symptoms is on top of both bars, small and high up in the first, large and reaching far down in the second." loading="lazy">
<figcaption>Figure 1: The figure as we sent it. Kind of chest pain in 302 patients examined at the Cleveland Clinic, without and with heart disease.</figcaption>
</figure>

Nothing in <a href="#fig-sent" class="quarto-xref">Figure 1</a> is wrong. It answers one question, the title says the answer,
the labels are words and every patient is counted once. The title is even a
surprise, which should help. Now try to check it against the picture.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
heart$disease <- heart$target == 0
```

``` r
heart$kind <- factor(heart$cp, levels = 0:3, labels = c(
  "No symptoms", "Atypical angina",
  "Non-anginal pain", "Typical angina"))
heart$group <- factor(heart$disease,
  labels = c("Without disease", "With disease"))
counts <- table(heart$kind, heart$group)
counts
```

                      
                       Without disease With disease
      No symptoms                   39          104
      Atypical angina               41            9
      Non-anginal pain              68           18
      Typical angina                16            7

``` r
library(ggplot2)
heading <- paste("Most patients with heart disease had",
                 "\nno symptoms of chest pain")
ggplot(heart, aes(group, fill = kind)) +
  geom_bar(width = 0.6) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(title = heading, x = NULL, y = "Patients", fill = NULL)
```

{{% /lectures/code %}}

## The eyes have errands to run

"Most patients with heart disease had no symptoms." The word "most" needs something
to compare with, so you want two pieces, one from each bar. Then the chase begins.

{{% lectures/walkthrough id="1" %}}
What does it take to check the title against the picture?
<!--slot-->

1.  Find "No symptoms" in the legend, the key that says which colour is which. Go
    back to the bars: it is the top piece of each.

2.  In the bar with disease the piece starts near 34 and ends
    at 138. Subtract.

    138 − 34 = 104

3.  Do the same in the bar without disease.

    164 − 125 = 39

4.  The bars are not equally tall, so take each piece as a share of its own bar.

    104 / 138 = 75%

    39 / 164 = 24%

{{% lectures/result %}}

The title is true: 75% of the patients with disease had no
symptoms, against 24% of those without. Finding that out took a
trip to the legend, two subtractions and two divisions.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
percent <- 100 * prop.table(counts, margin = 2)
round(percent)
```

                      
                       Without disease With disease
      No symptoms                   24           75
      Atypical angina               25            7
      Non-anginal pain              41           13
      Typical angina                10            5

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Steps 2, 3 and 4 are the doctor's three looks. The two pieces start at very different
heights, so you cannot lay one against the other. And the last step is arithmetic
that nobody at a journal will do for us.

Some things did come at once: the bar on the right is shorter, there are four
colours, and one block is large. A review of the research on visual communication
puts it this way: we take in the overall look of many values fast, but compare one
group of them with another slowly.[^2] Our title is such a comparison. We
asked the reader for the slow thing and hid it behind a legend.

{{% lectures/deeper %}}
How slow is slow?
<!--slot-->

Most models of how we compare allow only a few comparisons at a time, and some only
one. In one experiment, people looked at many small charts of two bars each. Finding
the largest bar among them was nearly instant. Finding the chart whose two bars were
in the opposite order was extremely slow.[^3]

A reader of <a href="#fig-sent" class="quarto-xref">Figure 1</a> has eight coloured pieces and no hint about which two to look at
first.

{{% /lectures/deeper %}}

## Some comparisons are better than others

Even a patient reader can compare badly. Picture two children standing on different
steps of a staircase. How much taller is one than the other? You have to guess the
height of the steps and allow for it. Stand them on the same floor and you simply
see it.

Charts work in much the same way. In 1984 William Cleveland and Robert McGill proposed
that the basic tasks of reading a graph can be put in order of accuracy.[^4]
A quarter of a century later Jeffrey Heer and Michael Bostock ran the test again, with
people recruited on the web, and the order came out much as before.[^5]

<div class="table-scroll">

| The eye compares | As in | Accuracy in their test |
|:-----------------------|:-----------------------|:-----------------------|
| position on a common scale | dots, bars side by side | best |
| length without a common start | pieces of a stacked bar | clearly worse |
| angle | slices of a pie | about like length |
| area | bubbles, boxes within boxes | worst |

</div>

We met a short version of this list in
[Draw It Honestly](/lectures/artificial-intelligence/visualization/#the-eye-is-better-at-some-things).
Our two pieces are in the second row: they have lengths, and no common floor. The
order comes from comparing two values, which is what our title does. For other tasks
it can change.

{{% lectures/deeper %}}
Where the order comes from, and where it stops
<!--slot-->

Cleveland and McGill tested parts of their order, and advised drawing with tasks as
high in it as possible. Among the charts that they said needed radical surgery was the
divided bar chart, which is what we sent. Among the replacements they offered were dot
charts.

In Heer and Bostock's test, each person saw two marked values in a chart and made a
quick judgment: what percentage is the smaller one of the larger? Dozens of people
judged each chart.

The order rests on that task, the ratio of two values. Steven Franconeri, reviewing
how viewers read charts, points out that for other tasks, such as judging the average
or the spread of many values at once, the advantage of position can disappear or even
reverse, with shades of colour doing better.

{{% /lectures/deeper %}}

## You can test your own eyes

Here are three pairs of shapes. For each, write down what percentage the smaller is of
the larger. Look once, answer, move on. In panel 1 compare the areas of the circles,
in panel 2 the lengths of the bars, and in panel 3 the heights of the dots above the
line. The answers may or may not be alike, so judge each pair by itself.

<figure id="fig-eyes">
<img src="figures/fig-eyes-1.svg" alt="Three panels. Panel 1 shows a larger and a smaller circle. Panel 2 shows a shorter bar that starts high up and a longer bar that starts low. Panel 3 shows two dots at different heights above one shared line." loading="lazy">
<figcaption>Figure 2: Three pairs. What percentage is the smaller of the larger? Areas in panel 1, lengths in panel 2, heights above the line in panel 3.</figcaption>
</figure>

All three pairs in <a href="#fig-eyes" class="quarto-xref">Figure 2</a> show the same two numbers, 39 and
68: the patients without disease who had no symptoms, and those who had
pain that is not angina. The smaller is 57% of the larger, every
time.

How far apart were your three answers? Perhaps not far. One reader and one try prove
nothing, and the order in the table comes from many people judging many charts. But
notice which panel you answered without hesitating.

{{% lectures/code %}}

``` r
pair <- counts[c("No symptoms", "Non-anginal pain"), 1]
ratio <- pair[[1]] / pair[[2]]  # smaller over larger
turn <- seq(0, 2 * pi, length.out = 100)
circle <- function(x, r, id) data.frame(
  x = x + r * cos(turn), y = 45 + r * sin(turn), id, panel = "1. Areas")
areas <- rbind(circle(26, 23, "large"),
               circle(69, 23 * sqrt(ratio), "small"))
bars <- data.frame(x = c(22, 54), y = c(46, 6),
                   size = 68 * c(ratio, 1), panel = "2. Lengths")
dots <- data.frame(x = c(28, 62), y = 68 * c(1, ratio),
                   panel = "3. Heights")
ggplot() +
  geom_polygon(aes(x, y, group = id), areas, fill = "grey45") +
  geom_rect(aes(xmin = x, xmax = x + 14,
                ymin = y, ymax = y + size), bars,
            fill = "grey45") +
  geom_point(aes(x, y), dots, size = 3.5, colour = "black") +
  geom_hline(aes(yintercept = y),
             data.frame(y = 0, panel = "3. Heights")) +
  facet_wrap(~panel) +
  coord_fixed(xlim = c(0, 95), ylim = c(0, 90)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank(),
        strip.text = element_text(hjust = 0.5))
```

{{% /lectures/code %}}

## Put the two numbers on one floor

Now the repair. The two numbers of the sentence should be positions on one scale, and
shares of their own group, as in step 4, so that unequal groups no longer matter.
This time the figure does the arithmetic. And instead of stacking the pieces, we
stand them side by side.

<figure id="fig-baseline">
<img src="figures/fig-baseline-1.svg" alt="Four pairs of bars side by side, one pair for each kind of chest pain, with a legend for the two groups. In the pair for no symptoms the bar with disease reaches about 75 percent and the bar without about 24. In the other three pairs the bar without disease is the taller." loading="lazy">
<figcaption>Figure 3: Kind of chest pain as a share of each group. 164 patients without and 138 with heart disease.</figcaption>
</figure>

<a href="#fig-baseline" class="quarto-xref">Figure 3</a> is a large step. The two bars for no symptoms stand next to each other,
and one is about three times the other. You see it without subtracting anything.

{{% lectures/takeaway %}}

Put the two numbers that your sentence compares on the same floor.

{{% /lectures/takeaway %}}

You still have to work a little. The legend is up there and the bars are down here.
The four kinds come in the order of their codes, which means something to the file
and nothing to you.

{{% lectures/code %}}

``` r
rows <- as.data.frame(percent, responseName = "percent")
names(rows)[1:2] <- c("kind", "group")
rows$n <- as.vector(counts)
two <- c("#0f7981", "#8a4b00")
ggplot(rows, aes(kind, percent, fill = group)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = two) +
  scale_x_discrete(labels = function(x) sub(" ", "\n", x)) +
  labs(x = NULL, y = "Share of the group (%)", fill = NULL)
```

{{% /lectures/code %}}

## Sort, pair and name

Three changes, none of which touches a number.

**Sort by value.** The codes have no meaning, so we order the kinds by their share
among the patients with disease. The order now says something by itself.

**Keep together what belongs together.** Each kind of pain gets one row, with one dot
for each group, and a line connects the two dots. This is a **dot chart**. Common
advice for guiding a reader's comparisons is exactly this: place the values close,
connect them, or give them a common colour. The advice rests on how vision groups
things. Steven Franconeri, reviewing this research, notes that almost no work has
tested it on real charts, so take it as sensible rather than proven.

**Write the names on the data.** A legend makes the reader carry a colour across the
page and back. A name beside the dot removes the journey.

<figure id="fig-rows">
<img src="figures/fig-rows-1.svg" alt="Dot chart with four rows joined by grey lines. The top row, no symptoms, has a dot without disease near 24 percent and a triangle with disease near 75, both named. Below come non-anginal pain, atypical angina and typical angina, where the triangles all lie left of the dots." loading="lazy">
<figcaption>Figure 4: The same shares, sorted, with one row for each kind of chest pain. 164 patients without and 138 with heart disease.</figcaption>
</figure>

The shapes in <a href="#fig-rows" class="quarto-xref">Figure 4</a> differ as well as the colours, so the two groups stay apart
on a black and white printer. The top row is the longest, and in the other three
the two groups change places. That is the overall pattern, which the eye takes in
fast, and it now agrees with what we want to say.

{{% lectures/code %}}

``` r
sick <- subset(rows, group == "With disease")
rows$kind <- factor(rows$kind,
                    levels = sick$kind[order(sick$percent)])
top <- subset(rows, kind == "No symptoms")
ggplot(rows, aes(percent, kind)) +
  geom_line(aes(group = kind), colour = "grey70", linewidth = 1) +
  geom_point(aes(colour = group, shape = group), size = 3.5) +
  geom_text(aes(label = group, colour = group), top,
            vjust = -1.2, fontface = "bold") +
  scale_colour_manual(values = two) +
  scale_x_continuous(limits = c(0, 90)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.9))) +
  labs(x = "Share of the group (%)", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## Clear away, then point

The faint gridlines and the axis are there to let the reader estimate values. If we
write the values beside the dots, they can go. Do not
drop gridlines and leave nothing in their place: in another of Heer and Bostock's
experiments, people compared values more accurately with gridlines than
without.

Then we point. Only one row is the story, so it keeps its strong colours and gets the
counts. The other rows turn pale, and stay. Last, the title says the whole sentence.

<figure id="fig-focus">
<img src="figures/fig-focus-1.svg" alt="Dot chart under the title: No symptoms of chest pain: three in four patients with heart disease, one in four without. The top row is in strong colour: 24 percent, 39 of 164, without disease, and 75 percent, 104 of 138, with disease. Three pale rows follow: non-anginal pain 41 and 13 percent, atypical angina 25 and 7, typical angina 10 and 5, the smaller value being the group with disease." loading="lazy">
<figcaption>Figure 5: Kind of chest pain as a share of 164 patients without and 138 patients with heart disease, Cleveland Clinic. Circles: without disease. Triangles: with disease.</figcaption>
</figure>

Hold <a href="#fig-focus" class="quarto-xref">Figure 5</a> beside <a href="#fig-sent" class="quarto-xref">Figure 1</a>. The same 302 patients, the same two
facts about each. The reader needed the legend, two subtractions and a correction for
unequal bars. Now the reader needs to look.

Highlighting is choosing for the reader. That is why the other three rows are pale and
not gone. A reader who doubts our story can check what we passed over, and will find
three kinds of pain that were all more common *without* disease.

Has this clearing and pointing been tested? In one experiment 24 young people saw charts for ten seconds
each, then redrew them from memory and wrote down what they showed. A chart with one
highlighted pattern and a sentence about it made them recall that pattern more often
than a cluttered or a merely tidied chart did.[^6] It is a small study of memory,
not of how fast a chart is understood, and some readers found the highlighted charts
pushy.

{{% lectures/deeper %}}
What the experiment on clutter and focus showed, and did not
<!--slot-->

Six charts were each drawn three ways: cluttered, **decluttered** (tidied, with
needless lines and colours removed), and decluttered with one highlighted pattern and
a sentence about it. Students and community members at one university saw all six
charts, two in each of the three versions.

In what they wrote down afterwards, the odds of naming the highlighted pattern were
about three times as high after the focused version as after the cluttered one, and
two and a half times as high as after the decluttered one. Odds are the chance that
something happens divided by the chance that it does not, so this does not mean three
times as many people. The redrawn charts pointed the same way. Decluttering alone did
not clearly change what they remembered. It did make the charts look more professional
to them.

Read that with care. There were 24 people, all young. The study measured what they
remembered, not how fast or how well they understood a chart in front of them, and
the authors say they do not know whether it carries over. The highlight came with a
sentence, so we cannot tell which of the two did the work. And some readers found the
focused charts pushy, as if they had an agenda. One author writes books that give
this very advice, and for that reason stayed out of the analysis of the data.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
rows$main <- rows$kind == "No symptoms"
rows$label <- paste0(round(rows$percent), "%")
with_counts <- paste0(rows$label, "\n", rows$n, " of ",
                      colSums(counts)[rows$group])
rows$label[rows$main] <- with_counts[rows$main]
# is this the right-hand dot of its row?
right <- rows$percent == ave(rows$percent, rows$kind, FUN = max)
heading <- paste("No symptoms of chest pain: three in four",
  "patients\nwith heart disease, one in four without")
ggplot(rows, aes(percent, kind, colour = group, alpha = main)) +
  geom_line(aes(group = kind), colour = "grey60") +
  geom_point(aes(shape = group), size = 3.5) +
  geom_text(aes(label = label), alpha = 1, colour = "#161c26",
            hjust = ifelse(right, 0, 1), lineheight = 0.9,
            nudge_x = ifelse(right, 2.5, -2.5)) +
  geom_text(aes(label = group), subset(rows, main),
            vjust = -1.8, fontface = "bold") +
  scale_colour_manual(values = two) +
  scale_alpha_manual(values = c(0.35, 1)) +
  scale_x_continuous(limits = c(-8, 100)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.9))) +
  labs(title = heading, x = NULL, y = NULL) +
  theme(legend.position = "none", axis.text.x = element_blank(),
        panel.grid.major = element_blank(),
        plot.title.position = "plot")
```

{{% /lectures/code %}}

## What we can now say

You take the new figure to the nurse at the front desk again, for ten seconds. "Most of
the sick ones had no symptoms. Most of the others had some." That is the sentence, from
somebody who was not told it.

It is a sentence about these patients. "No symptoms" describes what was recorded about
their chest pain, not what happened on the treadmill: of the
143 patients in that class,
80 had chest pain in the exercise
test. All of these patients had also been sent for a heart examination. The folder does
not say why somebody without chest pain was sent, and the figure is no reason to tell a
person in the street that feeling nothing is a bad sign.

The repair, for the slip on the wall:

1.  Which two numbers does the sentence compare?
2.  Are they positions on one scale, in the same units?
3.  Are things sorted, and is what belongs together close or connected?
4.  Can every mark be named without a trip to a legend?
5.  After clearing away, can the reader still check what you did not highlight?

## The doctor asks where the patients are

The doctor looks at the figure once, nods, and takes the next one from the pile. It is
about the heart tracing, or ECG: how far one stretch of it sags during exercise, in
millimetres. Two bars show the average. One reaches
0.59 mm for the patients without disease,
the other 1.59 mm for those with it.

By everything in this chapter it is a fine figure: two bars on a common floor, clearly
named, one plainly taller. You read it in one look.

"Very clear," says the doctor. "Where are the patients?"

There are 302 of them, and two bar tops. A figure can be read at a glance
and still not show what was measured. That is the next repair:
[Nobody Lives in the Bar](/lectures/data-visualization/distribution/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: Franconeri, S. L., Padilla, L. M., Shah, P., Zacks, J. M., & Hullman, J.
    (2021). The science of visual data communication: what works. *Psychological
    Science in the Public Interest*, 22(3), 110--161.
    <https://doi.org/10.1177/15291006211051956>. It has a published correction,
    <https://doi.org/10.1177/15291006221099494>.

[^3]: Franconeri, S. L. (2021). Three perceptual tools for seeing and understanding
    visualized data. *Current Directions in Psychological Science*, 30(5), 367--375.
    <https://doi.org/10.1177/09637214211009512>. A review. The experiment on finding
    bars is by Nothelfer and Franconeri, as reported there.

[^4]: Cleveland, W. S., & McGill, R. (1984). Graphical perception: theory,
    experimentation, and application to the development of graphical methods.
    *Journal of the American Statistical Association*, 79(387), 531--554.
    <https://doi.org/10.1080/01621459.1984.10478080>

[^5]: Heer, J., & Bostock, M. (2010). Crowdsourcing graphical perception: using
    Mechanical Turk to assess visualization design. *Proceedings of CHI 2010*,
    203--212. <https://doi.org/10.1145/1753326.1753357>

[^6]: Ajani, K., Lee, E., Xiong, C., Knaflic, C. N., Kemper, W., & Franconeri, S.
    (2022). Declutter and focus: empirically evaluating design guidelines for
    effective data communication. *IEEE Transactions on Visualization and Computer
    Graphics*, 28(10), 3351--3364. <https://doi.org/10.1109/TVCG.2021.3068337>
