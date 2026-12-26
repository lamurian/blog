---
title: Draw It Honestly
description: >-
  A bar chart shows cholesterol towering in the sick, and the room gasps. We
  redraw it until the difference has the size it really has, and on the way let
  the pictures find something in the folder that no table had shown.
date: 2026-12-26T00:00:00.000Z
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

You look at that bar. It is about four times as tall as its neighbour.

## The bar that towers

We have the same folder, so we can draw the same slide.

<figure id="fig-cut">
<img src="figures/fig-cut-1.svg" alt="Two bars. The bar for patients with disease reaches 251 and looks several times as tall as the bar for patients without, which reaches 243. The vertical axis starts at 240 instead of zero." loading="lazy">
<figcaption>Figure 1: The slide from the meeting: mean cholesterol, on an axis that starts at 240.</figcaption>
</figure>

Every number in <a href="#fig-cut" class="quarto-xref">Figure 1</a> is correct. The means are
243 and 251, a difference of
8.4 mg/dL. But we do not read a bar by its number. We
read it by its length, and the length was cut off below 240. What is left of the
bars stands in a ratio of

The picture says 4.2 times.
The data say 1.03 times. So the first rule
of honest drawing: **a bar starts at zero**, because its length is the message.

<figure id="fig-zero">
<img src="figures/fig-zero-1.svg" alt="Two bars of nearly the same height, about 243 and 251, on an axis that starts at zero." loading="lazy">
<figcaption>Figure 2: The same two means, with bars that start at zero.</figcaption>
</figure>

<a href="#fig-zero" class="quarto-xref">Figure 2</a> is honest and dull. It also hides more than it shows. Two numbers, and
all that ink.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the statistics course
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
  labs(x = "Heart disease", y = "Mean cholesterol (mg/dL)")
bars + coord_cartesian(ylim = c(240, 252),
                       expand = c(bottom = FALSE))
```

``` r
round((means$chol[2] - 240) / (means$chol[1] - 240), 1)
```

    [1] 4.2

``` r
round(means$chol[2] / means$chol[1], 2)
```

    [1] 1.03

``` r
bars
```

{{% /lectures/code %}}

## Show the patients

Where are the 302 patients? A mean stands in for them, and we could just as well
show them. We draw one dot for each, and lay the mean on top with its 95% confidence
interval, the range of means that fit these data.

<figure id="fig-patients">
<img src="figures/fig-patients-1.svg" alt="Two columns of dots, both spreading from about 130 to 410 with one dot at 564 among those without disease. The columns overlap almost completely. The two means, with short error bars, sit close together near 243 and 251." loading="lazy">
<figcaption>Figure 3: Cholesterol of every patient (dots), with the mean of each group and its 95% confidence interval.</figcaption>
</figure>

Nobody gasps at <a href="#fig-patients" class="quarto-xref">Figure 3</a>. The two clouds lie side by side, and the gap between
the means is lost in them. The confidence interval for the difference includes
zero. Knowing a patient's cholesterol, you could hardly guess the group.

This axis does not start at zero, and that is fine. A dot is read by its
*position*, not its length, so an axis for dots may cover just the range of the
data.

Little bars like these need a label every time. They can show the
standard deviation (how much patients differ), the standard error (how unsure
the mean is), or a confidence interval, and the three differ greatly in length. A
bar without a name is decoration.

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
  geom_jitter(width = 0.15, height = 0, colour = "grey65") +
  stat_summary(fun.data = interval, colour = "#8a4b00",
               linewidth = 1, size = 0.8) +
  labs(x = "Heart disease", y = "Cholesterol (mg/dL)")
```

{{% /lectures/code %}}

## The eye is better at some things

Why trust dots more than bars, and bars more than, say, a pie? In the 1980s William
Cleveland and Robert McGill tested what people read off a chart
accurately.[^1] Position along a common axis came out best. Length did
well, angles did worse, and areas and shades of colour worse still.

Try it. Here are our patients by age group, first as slices.

<figure id="fig-pie">
<img src="figures/fig-pie-1.svg" alt="Pie chart with six slices in shades of one colour. Apart from the smallest slice, the sizes are hard to rank by eye." loading="lazy">
<figcaption>Figure 4: Patients by age group, as angles. Which slice is third largest?</figcaption>
</figure>

<figure id="fig-ages">
<img src="figures/fig-ages-1.svg" alt="Dot chart of six age groups in order. 55 to 59 is the largest with 69 patients, then 50 to 54 with 56, under 45 with 55, 60 to 64 with 49, 65 and over with 41, and 45 to 49 the smallest with 32." loading="lazy">
<figcaption>Figure 5: The same six numbers, as positions on one axis.</figcaption>
</figure>

In <a href="#fig-pie" class="quarto-xref">Figure 4</a> you hesitate. In <a href="#fig-ages" class="quarto-xref">Figure 5</a> the answer is there before the
question: under 45, by one patient. A pie can still show that one part is about half of a
whole. It cannot show a ranking.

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

Now a question worth asking: how do age and the highest heart rate in an exercise
test go together, in the sick and in the healthy?

<figure id="fig-scatter">
<img src="figures/fig-scatter-1.svg" alt="Scatter plot. Heart rate falls with age in both groups. Triangles for patients with disease lie mostly below the circles for patients without, with much overlap." loading="lazy">
<figcaption>Figure 6: Age and highest heart rate. Colour and shape both tell who has heart disease.</figcaption>
</figure>

The colour in <a href="#fig-scatter" class="quarto-xref">Figure 6</a> carries a third column, so it earns its place. In
<a href="#fig-cut" class="quarto-xref">Figure 1</a> a second colour would have carried nothing. What kind of colour you need
depends on what the column is:

- **Categories** without an order get distinct colours of similar strength, and only
  a handful of them.
- **Amounts** get one colour from light to dark, so that more looks like more.
- **Amounts with a middle**, such as above and below normal, get two colours that
  meet in a pale one.

A rainbow fails at the last two. It has no obvious order, and it draws borders where the
numbers have none.

And not everybody sees your colours. In people of European descent about 8 in 100
men and 1 in 250 women are red-green colour-blind, and elsewhere the share is often
lower.[^2] In a full lecture hall somebody probably is. That is why disease has its own
shape in <a href="#fig-scatter" class="quarto-xref">Figure 6</a> as well. If the picture survives a black-and-white printer, it
will survive the audience.

{{% lectures/code %}}

``` r
two <- c("#0f7981", "#8a4b00")
ggplot(heart, aes(age, thalach, colour = disease,
                  shape = disease)) +
  geom_point(size = 2, alpha = 0.7) +
  scale_colour_manual(values = two) +
  labs(x = "Age (years)", y = "Highest heart rate",
       colour = "Heart disease", shape = "Heart disease")
```

{{% /lectures/code %}}

## A picture finds what no table showed

So far we knew what we wanted to show. The other use of a chart is to find
out what we do not know. Take blood pressure, a column that has given us no trouble.
Usually a histogram puts neighbouring values together. Let us not.

<figure id="fig-heaping">
<img src="figures/fig-heaping-1.svg" alt="Comb-like bar chart. Tall spikes stand at 110, 120, 130, 140, 150 and 160, with much lower bars at the even numbers between them and hardly any at odd numbers." loading="lazy">
<figcaption>Figure 7: Resting blood pressure, one bar for each value in mm Hg.</figcaption>
</figure>

Nature does not make combs like <a href="#fig-heaping" class="quarto-xref">Figure 7</a>. How many readings end in a zero?

If the last digit were left to the patient, about 10 in 100 would. For cholesterol
and heart rate, that is what we find, more or less. For blood pressure it is
54. Those spikes are not in the patients. They come from
whoever read the gauge and rounded to something neat.

It matters. A rule such as "treat from 140" sits exactly on a spike, and a patient
at 138 and one at 140 may differ only in who held the stethoscope. No average gave
this away, and a histogram with wide bars would have covered it up. When you meet
new data, draw every column by itself, and at least once with very
narrow bars.

{{% lectures/code %}}

``` r
ggplot(heart, aes(trestbps)) +
  geom_bar(width = 0.8) +
  scale_x_continuous(breaks = seq(100, 200, 10)) +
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

You now want sex in the picture as well. A fourth symbol, a fourth colour, and <a href="#fig-scatter" class="quarto-xref">Figure 6</a>
becomes a puzzle. Draw the same small chart several times
instead, on the same axes. These are **small multiples**.

<figure id="fig-panels">
<img src="figures/fig-panels-1.svg" alt="Two panels with the same axes. Among men the line for patients with disease runs below the line for those without, and both fall with age. Among women the line for patients with disease rises and meets the falling line of the others near 65. The women's panel has far fewer patients with disease, 24 against 114 among men." loading="lazy">
<figcaption>Figure 8: Highest heart rate against age, for women and men, with a straight line for each group.</figcaption>
</figure>

Because the axes are shared, the eye can jump from one panel of <a href="#fig-panels" class="quarto-xref">Figure 8</a> to the
other. Among men the sick lie lower at every age. Among women the line of the sick goes *up*
with age, as if their hearts grew faster over the years. Count the triangles before
you believe it: 24, against
114 men.

Per year of age, anything from
1.3 beats less to
2.3 more would fit these women. The
line is a claim that the data do not back. The software draws it just as firmly through
24 patients as through 24,000, so keep the dots in the picture and let readers judge
for themselves.

A machine that learns from this folder will also know little about ill women. Keep
that in mind until the end of the course. And if you wonder how badly
a line can mislead, there are [four famous
examples](/lectures/biostatistics/cor/#one-number-four-stories).

{{% lectures/code %}}

``` r
heart$who <- factor(heart$sex, labels = c("Women", "Men"))
ggplot(heart, aes(age, thalach, colour = disease,
                  shape = disease)) +
  geom_point(size = 1.8, alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  facet_wrap(~who) +
  scale_colour_manual(values = two) +
  labs(x = "Age (years)", y = "Highest heart rate",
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

Most charts you make are for finding something out, and belong in the bin afterwards. A chart that
**explores** is quick, plain and for you. A chart that **explains** is for someone who
has ten seconds. It makes one point, says it in the title, and drops what does not
serve it.

What should have been on the slide? Not cholesterol. The highest heart rate does
differ:

<figure id="fig-final">
<img src="figures/fig-final-1.svg" alt="Two rows of dots under the title: Patients with heart disease reach a lower heart rate. Those with disease average about 139 beats a minute, those without about 158. The rows overlap, but the means are clearly apart." loading="lazy">
<figcaption>Figure 9: The slide we would hand back. Each dot is a patient; the marker is the mean with its 95% confidence interval.</figcaption>
</figure>

A gap of 19 beats, drawn at its real size, with the patients who
disagree left in. The title states what we saw. It does not say that one causes the
other, because the picture cannot know that.

{{% lectures/code %}}

``` r
set.seed(1)
ggplot(heart, aes(thalach, disease)) +
  geom_jitter(height = 0.15, width = 0, colour = "grey65") +
  stat_summary(fun.data = interval, colour = "#8a4b00",
               linewidth = 1, size = 0.8, orientation = "y") +
  scale_y_discrete(labels = c("No disease", "Disease")) +
  labs(
    title = "Patients with heart disease reach a lower heart rate",
    x = "Highest heart rate in an exercise test (beats a minute)",
    y = NULL)
```

``` r
rate <- aggregate(thalach ~ disease, heart, mean)
round(rate$thalach)
```

    [1] 158 139

{{% /lectures/code %}}

## Which chart, then?

Start from the question, not from the menu of your software.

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

Then ask three things of the result. Is anything drawn bigger than it is? Can the
reader see how many patients there are, and how unsure we are? Would it work without
colour?

You hand the doctor the new slide. The doctor looks at it for a while. "So this is
two columns. Three with the colour, four with the panels. But when a new patient
walks in I want to compare them with the old ones on *everything*."

Paper gives us two directions and a few tricks. A machine is not bound to paper. How
it compares patients on all columns at once is the subject of
[How a Machine Sees a Patient](/lectures/artificial-intelligence/mathematics/).

[^1]: Cleveland, W. S., & McGill, R. (1985). Graphical perception and
    graphical methods for analyzing scientific data. *Science*, 229(4716),
    828--833. <https://doi.org/10.1126/science.229.4716.828>

[^2]: Birch, J. (2012). Worldwide prevalence of red-green color deficiency.
    *Journal of the Optical Society of America A*, 29(3), 313--320.
    <https://doi.org/10.1364/JOSAA.29.000313>
