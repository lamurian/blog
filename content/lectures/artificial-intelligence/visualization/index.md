---
title: Draw It Honestly
description: >-
  A bar chart shows cholesterol towering in the sick, and the room gasps. We
  redraw it until the difference has the size it really has, and on the way let
  the pictures find something in the folder that no table had shown.
date: 2022-03-12T00:00:00.000Z
weight: 20
tags:
  - data-visualization
  - r
math: true
params:
  kind: lecture
---


The doctor is back from a meeting and puts a printed slide on your desk.
"Cholesterol in our own patients. Somebody drew it for the meeting, and the room
gasped. Look at that bar."

You look at that bar. It is about four times as tall as its neighbour. Do the
sick really have so much more cholesterol, or can a chart make a small
difference look huge?

## The bar that towers

We have the same folder as in
[Could a Machine Do That?](/lectures/artificial-intelligence/introduction/):
real patients, sent to a heart clinic in Cleveland in the 1980s.[^1] One
record appears twice in the file, so we count 302 people. The column
that says who has heart disease was stored back to front, and we use it
repaired.

So we can draw the same slide. It compares two groups by their **mean**
cholesterol. The mean is the ordinary average: add up the values and share the
total equally. Cholesterol is a fatty substance in the blood, counted here in
milligrams per tenth of a litre (mg/dL).

<figure id="fig-cut">
<img src="figures/fig-cut-1.svg" alt="Two bars. The bar for patients with disease reaches 251 mg/dL and looks several times as tall as the bar for patients without, which reaches 243. The upright axis starts at 240 instead of zero." loading="lazy">
<figcaption>Figure 1: The slide from the meeting: mean cholesterol, on an axis that starts at 240.</figcaption>
</figure>

Every number in <a href="#fig-cut" class="quarto-xref">Figure 1</a> is correct. The means are
243 and 251 mg/dL,
8.4 apart. But look where the
upright axis begins: at 240, not at zero. We do not read a bar by its number. We
read it by its length, and most of the length has been cut away.

Photograph two friends, one 170 cm tall and one 176 cm, and crop the picture at
168 cm. One head now rises 2 cm above the edge and the other 8 cm. In the photo,
there is four times as much of one friend as of the other. The slide did the
same to cholesterol, and we can measure by how much.

{{% lectures/walkthrough id="1" %}}
How many times taller does the cut axis make one bar look?
<!--slot-->

1.  Take the two means, in mg/dL.

    without disease 242.64, with disease
    251.09

2.  Compare the means themselves.

    251.09 / 242.64 =
    1.03

3.  Now keep only what the slide shows, the part above 240.

    without disease 2.64, with disease
    11.09

4.  Compare those two stumps.

    11.09 /
    2.64 =
    4.2

{{% lectures/result %}}

The picture says 4.2
times. The data say 1.03 times, which is
3% more.

{{% /lectures/result %}}
{{% lectures/formula %}}

With means \(a\) and <span class="lc-nowrap">\(b\),</span> and an axis that starts at <span class="lc-nowrap">\(c\),</span> the eye sees

$$\frac{b - c}{a - c}$$

The data say <span class="lc-nowrap">\(b / a\).</span> The two agree when <span class="lc-nowrap">\(c = 0\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
round((means$chol[2] - 240) / (means$chol[1] - 240), 1)
```

    [1] 4.2

``` r
round(means$chol[2] / means$chol[1], 2)
```

    [1] 1.03

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That gives the first rule of honest drawing.

{{% lectures/takeaway %}}

A bar starts at zero, because its length is the message.

{{% /lectures/takeaway %}}

Here is the slide redrawn by that rule.

<figure id="fig-zero">
<img src="figures/fig-zero-1.svg" alt="Two bars of nearly the same height, about 243 and 251 mg/dL, on an axis that starts at zero." loading="lazy">
<figcaption>Figure 2: The same two means, with bars that start at zero.</figcaption>
</figure>

<a href="#fig-zero" class="quarto-xref">Figure 2</a> is honest and dull. It also hides more than it shows. Two numbers, and
all that ink.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
heart$disease <- factor(heart$target == 0,
                        labels = c("no", "yes"))
means <- aggregate(chol ~ disease, heart, mean)
means
```

      disease     chol
    1      no 242.6402
    2     yes 251.0870

``` r
library(ggplot2)
bars <- ggplot(means, aes(disease, chol)) +
  geom_col(width = 0.6) +
  scale_x_discrete(labels = c("No disease", "Disease")) +
  labs(x = NULL, y = "Mean cholesterol (mg/dL)")
bars + coord_cartesian(ylim = c(240, 252),
                       expand = c(bottom = FALSE))
```

{{% lectures/then %}}
How many times taller does the cut axis make one bar look?
{{% /lectures/then %}}

``` r
bars
```

{{% /lectures/code %}}

## Show the patients

Where have the 302 patients gone? A mean speaks for them, like a
spokesperson for a crowd, and we could just as well let the crowd appear. We
draw one dot for each patient and lay the mean on top.

A mean on its own also looks surer than it is. Had the clinic seen another few
hundred patients like these, it would have come out a little differently. So
each mean gets a margin, the **95% confidence interval**: the range of means
that fit these data.

<figure id="fig-patients">
<img src="figures/fig-patients-1.svg" alt="Two columns of dots, both spreading from about 130 to 410 mg/dL, with one dot at 564 among those without disease. The columns overlap almost completely. The two means, each in a narrow box, sit close together near 243 and 251." loading="lazy">
<figcaption>Figure 3: Cholesterol of every patient (dots). The line in each box is the mean of the group, and the box is its 95% confidence interval.</figcaption>
</figure>

Nobody gasps at <a href="#fig-patients" class="quarto-xref">Figure 3</a>. The two clouds of dots lie side by side, and the
gap between the means is lost in them. Knowing a patient's cholesterol, you
could hardly guess the group.

The gap is not even certain. On average the sick could plausibly be anything
from 3 mg/dL *lower* than the others to
20 mg/dL *higher* (a 95% confidence interval, which takes
each patient to be independent of the rest). A gap of zero is among them, so the folder
cannot tell us that the groups differ. Nor does it show that they are the same.

This axis does not start at zero, and that is fine. A dot is read by its
*position*, not its length, so an axis for dots may cover just the range of the
data.

Such margins are usually drawn as little bars, and those need a name every
time. A bar can show how much patients differ, how unsure the mean is, or
a confidence interval, and the three differ greatly in length. A bar without a
name is decoration.

{{% lectures/deeper %}}
Three little bars that look alike
<!--slot-->

The **standard deviation** says how far patients typically lie from their mean.
The **standard error** says how unsure the mean is: it is the standard deviation
divided by the square root of the number of patients, so it shrinks as the group
grows. The 95% confidence interval reaches roughly two standard errors to each
side of the mean.

{{% lectures/table %}}
<div class="table-scroll">

| The bar shows           | No disease |    Disease |
|:------------------------|-----------:|-----------:|
| Standard deviation      |     +/- 53 |     +/- 49 |
| Standard error          |    +/- 4.2 |    +/- 4.2 |
| 95% confidence interval | 234 to 251 | 243 to 259 |

</div>
<!--slot-->
Three kinds of bar for mean cholesterol, in mg/dL.
{{% /lectures/table %}}

Whether two groups differ is a question about the gap, so look at the interval
for the gap, not at whether two bars overlap. The gap here comes from a Welch
t-test, which compares two means and lets the groups differ in spread. If there
were no difference at all, a gap this large or larger, in either direction,
would turn up in about
16 studies in 100
(p = 0.16).

{{% lectures/code %}}

``` r
bars_of <- function(x) {
  se <- sd(x) / sqrt(length(x))
  c(sd = sd(x), se = se, t.test(x)$conf.int)
}
three <- sapply(split(heart$chol, heart$disease), bars_of)
round(three, 1)
```

          no   yes
    sd  53.5  49.5
    se   4.2   4.2
       234.4 242.8
       250.9 259.4

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
interval <- function(x) {
  ci <- t.test(x)$conf.int
  data.frame(y = mean(x), ymin = ci[1], ymax = ci[2])
}
t.test(chol ~ disease, heart)$conf.int
```

    [1] -20.113891   3.220465
    attr(,"conf.level")
    [1] 0.95

``` r
set.seed(1) # scatter the dots the same way every time
ggplot(heart, aes(disease, chol)) +
  geom_jitter(width = 0.2, height = 0, colour = "grey65") +
  stat_summary(fun.data = interval, geom = "crossbar",
               width = 0.6, colour = "#8a4b00",
               fill = "white", alpha = 0.85, linewidth = 0.6) +
  scale_x_discrete(labels = c("No disease", "Disease")) +
  labs(x = NULL, y = "Cholesterol (mg/dL)")
```

{{% lectures/then %}}
Three little bars that look alike
{{% /lectures/then %}}
{{% /lectures/code %}}

## The eye is better at some things

Why trust dots more than bars, and bars more than a pie? In the 1980s William
Cleveland and Robert McGill tested how accurately people read values off a
chart.[^2] Judging position along a shared scale came out best. Length
did well, angles did worse, and areas and shades of colour worse still.

Try it on yourself. Here are our patients in six age groups, first as slices of
a pie. Which slice is third largest?

<figure id="fig-pie">
<img src="figures/fig-pie-1.svg" alt="Pie chart with six slices, one for each age group, in shades of one colour. Apart from the smallest slice, the sizes are hard to rank by eye." loading="lazy">
<figcaption>Figure 4: Patients by age group, as angles. Which slice is third largest?</figcaption>
</figure>

<figure id="fig-ages">
<img src="figures/fig-ages-1.svg" alt="Dot chart of six age groups in order. 55-59 is the largest with 69 patients, then 50-54 with 56, under 45 with 55, 60-64 with 49, 65 and over with 41, and 45-49 the smallest with 32." loading="lazy">
<figcaption>Figure 5: The same six numbers, as positions on one axis.</figcaption>
</figure>

In <a href="#fig-pie" class="quarto-xref">Figure 4</a> you hesitate. In <a href="#fig-ages" class="quarto-xref">Figure 5</a> the answer is there before the question:
under 45, with 55 patients, one fewer than the group aged 50 to
54. A pie can still show that one part is about half of a whole. It is a poor
tool for a ranking.

{{% lectures/code %}}

``` r
heart$group <- cut(heart$age, c(0, 44, 49, 54, 59, 64, 99),
                   labels = c("under 45", "45-49", "50-54",
                              "55-59", "60-64", "65 and over"))
by_age <- as.data.frame(table(group = heart$group))
```

``` r
ggplot(by_age, aes("", Freq, fill = group)) +
  geom_col(width = 1, colour = "white") +
  coord_polar(theta = "y") +
  scale_fill_brewer(palette = "BuGn") +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme(axis.text = element_blank(), panel.grid = element_blank(),
        legend.position = "right")
```

``` r
ggplot(by_age, aes(Freq, group)) +
  geom_segment(aes(xend = 0), colour = "grey80") +
  geom_point(size = 3) +
  geom_text(aes(label = Freq), hjust = -0.8) +
  scale_x_continuous(limits = c(0, 75)) +
  labs(x = "Patients", y = NULL)
```

{{% /lectures/code %}}

## Colour has to mean something

Now a question worth asking: how do age and the highest heart rate in an
exercise test go together, with and without disease? In such a test a patient
exercises harder and harder while the heart is watched. In a **scatter plot**
every patient is one mark, placed sideways by age and upwards by heart rate.

<figure id="fig-scatter">
<img src="figures/fig-scatter-1.svg" alt="Scatter plot. Heart rate falls with age overall. Triangles for patients with disease tend to lie below the circles for patients without, with much overlap." loading="lazy">
<figcaption>Figure 6: Age and highest heart rate. Colour and shape both tell who has heart disease.</figcaption>
</figure>

Older patients tend to reach lower rates, and patients with disease tend to sit
lower too, though the two groups overlap a great deal. The colour in
<a href="#fig-scatter" class="quarto-xref">Figure 6</a> carries a third fact, so it earns its place. In <a href="#fig-cut" class="quarto-xref">Figure 1</a> a second
colour would have carried nothing.

And not everybody sees your colours. In people of European descent about 8 in
100 men and 1 in 250 women are red-green colour-blind, and elsewhere the share
is often lower.[^3] In a full lecture hall somebody probably is. That is why
disease has its own shape in <a href="#fig-scatter" class="quarto-xref">Figure 6</a> as well. If the picture survives a
black-and-white printer, it will survive the audience.

{{% lectures/deeper %}}
Which colours for which column
<!--slot-->

What kind of colour you need depends on what the column is:

- **Categories** without an order get distinct colours of similar strength, and
  only a handful of them.
- **Amounts** get one colour from light to dark, so that more looks like more.
- **Amounts with a middle**, such as above and below normal, get two colours
  that meet in a pale one.

A rainbow fails at the last two. It has no obvious order, and it draws borders
where the numbers have none.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
two <- c("#0f7981", "#8a4b00")
ggplot(heart, aes(age, thalach, colour = disease,
                  shape = disease)) +
  geom_point(size = 2, alpha = 0.7) +
  scale_colour_manual(values = two) +
  labs(x = "Age (years)",
       y = "Highest heart rate\n(beats a minute)",
       colour = "Heart disease", shape = "Heart disease")
```

{{% /lectures/code %}}

## A picture finds what no table showed

So far we knew what we wanted to show. The other use of a chart is to find out
what we do not know. Take resting blood pressure, which has given us no trouble.

A **histogram** is a row of bars that shows how many patients have which value.
Usually each bar takes in a band of neighbouring values. Let us not.

<figure id="fig-heaping">
<img src="figures/fig-heaping-1.svg" alt="Comb-like bar chart. Tall spikes stand at 110, 120, 130, 140, 150 and 160, with much lower bars at the values between them and few at odd numbers." loading="lazy">
<figcaption>Figure 7: Resting blood pressure, one bar for each value in mm Hg.</figcaption>
</figure>

Nature does not make combs like <a href="#fig-heaping" class="quarto-xref">Figure 7</a>. No heart has a taste for round
numbers. If the last digit were left to the patient, about 10 readings in 100
would end in a zero. How many do?

{{% lectures/keynumber %}}
54%
<!--slot-->

of the blood pressures end in a zero, where chance would give about 10%.

{{% /lectures/keynumber %}}

For cholesterol and heart rate we find about what chance would give,
9% and 13%. So the spikes are
most likely not in the patients. They come from whoever read the gauge and
rounded to something neat.

It matters. A rule such as "treat from 140" sits exactly on a spike. The folder
has 32 patients at 140 and
12 at 138, and two such patients may differ only in
who held the stethoscope. No average gave this away, and a histogram with wide
bars would have covered it up.

{{% lectures/takeaway %}}

Draw every column of new data by itself, at least once with very narrow bars.

{{% /lectures/takeaway %}}

A doubter might say that the gauge itself explains the zeros. It explains only
some of them.

{{% lectures/deeper %}}
Could the gauge explain the spikes?
<!--slot-->

Many pressure gauges are marked in steps of 2 mm Hg. Somebody who reads to the
nearest mark writes only even numbers, and then one reading in five ends in a
zero by chance, not one in ten. That would explain why only
11% of our readings are odd numbers.
It cannot explain 54% ending in zero. Preferring some
last digits over others is called **digit preference**.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ggplot(heart, aes(trestbps)) +
  geom_bar(width = 0.9, colour = NA) +
  scale_x_continuous(breaks = seq(100, 200, 20)) +
  labs(x = "Resting blood pressure (mm Hg)", y = "Patients")
```

``` r
ends_in_0 <- function(x) round(100 * mean(x %% 10 == 0))
sapply(heart[c("trestbps", "chol", "thalach")], ends_in_0)
```

    trestbps     chol  thalach 
          54        9       13 

{{% /lectures/code %}}

## One idea in each panel

You now want sex in the picture as well. A fourth symbol, a fourth colour, and
<a href="#fig-scatter" class="quarto-xref">Figure 6</a> becomes a puzzle. Draw the same small chart several times instead,
on the same axes. These are **small multiples**: like two photos taken from the
same spot, they let the eye jump from one to the other and compare.

Each group also gets a straight line, the one that runs closest to its marks, to
show which way they drift.

<figure id="fig-panels">
<img src="figures/fig-panels-1.svg" alt="Two panels with the same axes. Among men the line for patients with disease runs below the line for those without, and both fall with age. Among women the line for patients with disease rises and meets the falling line of the others near 65. The women's panel has far fewer patients with disease, 24 against 114 among men." loading="lazy">
<figcaption>Figure 8: Highest heart rate against age, for women and men, with a straight line for each group.</figcaption>
</figure>

Among men the line for the sick runs below the other at every age. Among women
the line of the sick goes *up*, as if their hearts could beat faster with every
birthday. Count the triangles before you believe it: there are
24 sick women, against
114 sick men.

For these women, plausible values run from
1.3 beats a
minute *less* for each year of age to
2.3 beats *more* (a
95% confidence interval, which trusts that a straight line is the right shape).
The folder cannot even say whether that line should go up or down. Yet the
software draws it just as firmly through 24 patients as through 24,000. So keep
the marks in the picture and let readers judge for themselves.

A machine that learns from this folder will also know little about ill women.
Keep that in mind until the end of the course. And if you wonder how badly a
line can mislead, there are [four famous
examples](/lectures/biostatistics/cor/#one-number-four-stories).

{{% lectures/code %}}

``` r
heart$who <- factor(heart$sex, labels = c("Women", "Men"))
ggplot(heart, aes(age, thalach, colour = disease,
                  shape = disease)) +
  geom_point(size = 1.8, alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) +
  facet_wrap(~who) +
  scale_colour_manual(values = two) +
  labs(x = "Age (years)",
       y = "Highest heart rate\n(beats a minute)",
       colour = "Heart disease", shape = "Heart disease")
```

``` r
sick_women <- subset(heart, sex == 0 & disease == "yes")
round(confint(lm(thalach ~ age, sick_women))["age", ], 1)
```

     2.5 % 97.5 % 
      -1.3    2.3 

{{% /lectures/code %}}

## Draw for yourself, then for others

Most charts you make are for finding something out, and belong in the bin
afterwards. A chart that **explores** is quick, plain and for you. A chart that
**explains** is for someone who has ten seconds. It makes one point, says it in
the title, and drops what does not serve it.

What should have been on the slide? Not cholesterol. The highest heart rate does
differ:

<figure id="fig-final">
<img src="figures/fig-final-1.svg" alt="Two rows of dots under the title: Patients with heart disease reach a lower heart rate. Those with disease average about 139 beats a minute, those without about 158. The rows overlap, but the boxes around the two means are clearly apart." loading="lazy">
<figcaption>Figure 9: The slide we would hand back. Each dot is a patient. The line in each box is the mean, and the box is its 95% confidence interval.</figcaption>
</figure>

Here is a gap of 19 beats a minute between the
averages, drawn at its real size, with the patients who disagree left in. Plausible values for it run
from 14 to 24 beats (a 95% confidence
interval), far from zero.

The title states what we saw. It does not say that disease causes the lower
rate, because the picture cannot know that. The sick are also older, on average
57 years against 53, and heart rate
tends to fall with age.

{{% lectures/code %}}

``` r
set.seed(1)
ggplot(heart, aes(thalach, disease)) +
  geom_jitter(height = 0.2, width = 0, colour = "grey65") +
  stat_summary(fun.data = interval, geom = "crossbar",
               width = 0.6, colour = "#8a4b00", fill = "white",
               alpha = 0.6, linewidth = 0.7, orientation = "y") +
  scale_y_discrete(labels = c("No disease", "Disease")) +
  labs(
    title = "Patients with heart disease reach a lower heart rate",
    x = "Highest heart rate (beats a minute)",
    y = NULL) +
  theme(plot.title.position = "plot")
```

``` r
rate <- aggregate(thalach ~ disease, heart, mean)
round(rate$thalach)
```

    [1] 158 139

``` r
round(t.test(thalach ~ disease, heart)$conf.int, 1)
```

    [1] 14.5 24.1
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}

## Which chart, then?

Start from the question, not from the menu of your software. The **median** in
the second row is the value in the middle once everybody stands in line.

{{% lectures/table %}}
<div class="table-scroll">

| You ask | Draw |
|:---|:---|
| What values does a column take? | histogram, or every value |
| Do groups differ? | dots per group, with a mean or median |
| Do two numbers go together? | scatter plot |
| How does something change over time? | line |
| How do counts compare? | bars from zero, or dots, sorted |
| Does it hold in every subgroup? | small multiples |

</div>
<!--slot-->
A starting point for choosing a chart.
{{% /lectures/table %}}

Then ask three things of the result. Is anything drawn bigger than it is? Can
the reader see how many patients there are, and how unsure we are? Would it work
without colour?

So can a chart make a small difference look huge? Easily, as the meeting found
out, and without a single wrong number.

You hand the doctor the new slide. The doctor looks at it for a while. "So this
is two columns. Three with the colour, four with the panels. But when a new
patient walks in I want to compare them with the old ones on *everything*."

Paper gives us two directions and a few tricks. A machine is not bound to paper.
How it compares patients on all columns at once is the subject of
[How a Machine Sees a Patient](/lectures/artificial-intelligence/mathematics/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which you can
    [download](/lectures/data/heart.csv).

[^2]: Cleveland, W. S., & McGill, R. (1985). Graphical perception and
    graphical methods for analyzing scientific data. *Science*, 229(4716),
    828--833. <https://doi.org/10.1126/science.229.4716.828>

[^3]: Birch, J. (2012). Worldwide prevalence of red-green color deficiency.
    *Journal of the Optical Society of America A*, 29(3), 313--320.
    <https://doi.org/10.1364/JOSAA.29.000313>
