---
title: The Average Went Down
description: >-
  The journal sends back a single falling line under a proud title. We give each
  patient a line of their own, find some who went the other way, and learn to
  draw a change instead of two averages. Then somebody asks for a second axis.
date: 2022-10-01T00:00:00.000Z
weight: 50
tags:
  - data-visualization
  - r
math: true
aliases:
  - /lectures/dataviz/change/
  - /lectures/dataviz/change/slide/
params:
  kind: lecture
---


"Our exercise programme lowers cholesterol." The doctor typed that headline and
is fond of it. It sits over a single line that steps down from the first visit to
the last, and under the line the editor has written, "Please show the patients,
not only their average. And how do you know what lowered it?"

This is one of the figures you drew for the doctor's article about the heart patients,
which the journal has [sent back](/lectures/data-visualization/purpose/). The folder
holds the records of 302 people whose hearts were examined at the Cleveland Clinic in
the 1980s. The clinic's exercise programme starts next year, so six months of it have
been made up by computer, to practise how it will be judged. This rehearsal takes 60
of the folder's patients with a cholesterol of 240 mg/dL or more, keeps their real
starting values[^1] and invents their readings at month 3 and month 6. Nobody in
this rehearsal goes without the programme. The article shows it on its last pages as
the plan. The doctor typed over the practice figure what the clinic hopes to print in
a year, and the editor has read it as a result.

"It is the same data," says the doctor, who is puzzled by the first half of the
note. "The average of the patients is the patients."

## One line, going down

Cholesterol is a fatty substance in the blood, counted in milligrams per tenth of
a litre (mg/dL).

The average (also called the mean) was 285 mg/dL at the start,
275 at three months and 264 at six. Here is
what went to the journal.

<figure id="fig-sent">
<img src="figures/fig-sent-1.svg" alt="A single line with three dots under the title: Our exercise programme lowers cholesterol. Average cholesterol falls from about 285 at month 0 to 275 at month 3 and 264 at month 6. The vertical axis starts just below the lowest average." loading="lazy">
<figcaption>Figure 1: The figure as we sent it, with average cholesterol at three visits. Its title claims what these data cannot show. Simulated data.</figcaption>
</figure>

The headline has to go first, even as a hope for next year, because this design
could not deliver it. These patients were chosen *because* their cholesterol was
240 or more, and there is nobody without the programme to compare them with. A
high reading is often partly a passing high, from a heavy week or an unlucky day.
So people picked for a high reading tend to read lower the next time, whatever
happens in between. This is **regression to the mean**, and the biostatistics
course
[shows it at work](/lectures/biostatistics/appraisal/#would-they-have-fallen-anyway)
on invented people who are given nothing at all.

Redrawing the figure cannot supply the missing comparison group, so the new one
will have to say only what was measured. Even the plain statement that
cholesterol came down leaves open in whom it did. The line is made of three
averages, and it would look the same if every patient had come down a little or
if some had come down a lot while others went up.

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
       x = "Month", y = "Average cholesterol (mg/dL)")
```

{{% /lectures/code %}}

## Give every patient a line

A class can do better on average while some of its pupils do worse, and a group
of patients can too. We take the first five in the file, few enough to check by
hand.

{{% lectures/walkthrough id="1" %}}
Can the average fall while some patients go up?
<!--slot-->

1.  For each patient, take the month 0 reading away from the month 6 reading. A
    plus sign means cholesterol went up.

    285 − 250 = +35  
    250 − 294 = −44  
    265 − 283 = −18  
    321 − 340 = −19  
    299 − 273 = +26

2.  Add up the five changes and share the total among five.

    +35 −44 −18 −19 +26 = −20  
    −20 / 5 = −4

3.  Now do it the doctor's way and average each visit first, then subtract.

    Month 0: 1,440 / 5 = 288  
    Month 6: 1,420 / 5 = 284  
    284 − 288 = −4

{{% lectures/result %}}

Both ways say the average fell by 4 mg/dL, and
2 of the 5 patients went up.

{{% /lectures/result %}}
{{% lectures/formula %}}

Call a patient's first reading <span class="lc-nowrap">\(x_i\),</span> the last <span class="lc-nowrap">\(y_i\),</span> and the change
<span class="lc-nowrap">\(d_i = y_i - x_i\).</span> The average change always equals the change of the averages:

$$\bar{d} = \bar{y} - \bar{x}$$

The averages cannot show how the \(d_i\) are spread around <span class="lc-nowrap">\(\bar{d}\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
few <- head(followup, 5)
few[c("chol_0", "chol_6", "change")]
```

      chol_0 chol_6 change
    1    250    285     35
    2    294    250    -44
    3    283    265    -18
    4    340    321    -19
    5    273    299     26

``` r
mean(few$change)
```

    [1] -4

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The doctor's arithmetic is sound, and it still hides the two who went up. To see all sixty we draw one line each.

<figure id="fig-all">
<img src="figures/fig-all-1.svg" alt="Sixty crossing lines in sixty colours between about 170 and 440 mg/dL. Most slope gently downwards, but they zigzag and cross so much that hardly any single patient can be followed." loading="lazy">
<figcaption>Figure 2: One line and one colour for each of the 60 patients. Lines go down and up, and hardly any can be followed. Simulated data.</figcaption>
</figure>

The editor has patients now, in <a href="#fig-all" class="quarto-xref">Figure 2</a>. This is a **spaghetti
plot**, and the name is not a compliment. The sixty colours mean nothing, and a
legend for them would be taller than the plot.

Still, lines go both ways. So we count.

{{% lectures/keynumber %}}
8 of 60
<!--slot-->

patients had higher cholesterol at month 6 than at the start, although the average
fell.

{{% /lectures/keynumber %}}

Another 51 were lower and 1
was the same. The changes run from a fall of 79 to a
rise of 35 mg/dL. And only 18 came down
both from month 0 to 3 and from month 3 to 6. The line of averages describes a
journey that most patients did not make.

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

{{% lectures/then %}}
Can the average fall while some patients go up?
{{% /lectures/then %}}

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
back. We draw them grey, pick out the ones our sentence is about, and lay the
average on top.

<figure id="fig-grey">
<img src="figures/fig-grey-1.svg" alt="Many thin grey lines with eight dashed orange ones among them, which end higher than they began. A thick dark line for the average falls gently from 285 to 264, far less than the spread between patients." loading="lazy">
<figcaption>Figure 3: Grey for most. Dashed orange lines ended higher at month 6 than they began. The thick line is the average. Simulated data.</figcaption>
</figure>

Now the 8 can be found, and the average is a gentle
slope through a wide crowd. "Higher at month 6 than at month 0" is a rule. It
applies to everybody, and it is written on the figure. Had we coloured three
patients who happen to suit our sentence, the page would look much the same, and
the reader could not know how they were chosen.

{{% lectures/deeper %}}
Small charts, sorted bars, before against after
<!--slot-->

Every picture here starts from a table with one row for each reading, not one for
each patient, so the code first stacks the three visits.

**A chart for each.** This is called **small multiples**: many little charts, all on the same axes. The
order matters. We sort from the largest fall to the largest rise, so that a
patient's place means something.

<figure id="fig-multiples">
<img src="figures/fig-multiples-1.svg" alt="Sixty small line charts in six rows of ten. The first panels slope steeply down, the middle ones gently down with many zigzags, and the last eight, dashed orange, end higher than they started." loading="lazy">
<figcaption>Figure 4: One chart a patient, from the largest fall (top left) to the largest rise (bottom right). Dashed orange: higher at month 6. Simulated data.</figcaption>
</figure>

Nothing overlaps in <a href="#fig-multiples" class="quarto-xref">Figure 4</a>. Any patient can be followed, including the
ones who went down and came back. The price is that each chart is the size of a
stamp, and comparing the height of two stamps far apart is work.

Which serves the reader better, one chart or many? In one experiment, sixteen
engineering students read invented series over time, with two, four or eight
lines.[^2] With all lines in one chart they were quicker at finding which was
highest at a given moment. With a chart each they were quicker at comparing
values taken from different lines at different times. Neither made them more
often right, and more lines made them slower and less accurate. That goes up to
eight lines. We found no experiment with anything like sixty patients, so for our
case this is reasoning, not evidence.

**Sorted changes.** If the change is what we care about, we can draw it and
nothing else: one bar for each patient. Cancer trials often show the sizes of
tumours like this and call it a **waterfall plot**.

<figure id="fig-sorted">
<img src="figures/fig-sorted-1.svg" alt="Sixty bars in rising order. Fifty-one point down from zero, the longest to minus 79. One patient has no bar, having not changed. Eight short bars point up at the right, the longest to plus 35." loading="lazy">
<figcaption>Figure 5: Change by month 6, one bar a patient, sorted. Bars below zero are falls. Simulated data.</figcaption>
</figure>

Who fell, who rose and how much are all visible in <a href="#fig-sorted" class="quarto-xref">Figure 5</a>, and nothing
tangles. Bars are right here because a change has a true zero, so their length
means something. What is lost is where each patient started, and month 3.

**Before against after.** Put the first reading across, the last reading up, and
draw the line on which the two are equal.

<figure id="fig-scatter">
<img src="figures/fig-scatter-1.svg" alt="Scatter plot of 60 patients with a diagonal line of no change. Most circles lie below the line and eight orange triangles above it. All points are to the right of a dashed vertical line at 240 on the month 0 axis, while at month 6 many are below 240." loading="lazy">
<figcaption>Figure 6: Month 6 against month 0. Below the diagonal, lower at month 6. Nobody under 240 at month 0 was chosen. Simulated data.</figcaption>
</figure>

Below the diagonal of <a href="#fig-scatter" class="quarto-xref">Figure 6</a> a patient ended lower, above it higher, and the
distance from the line shows by how much. The picture also shows how these people
were picked. There is a wall at 240 on the month 0 axis and none on the other,
where 17 patients now read under 240. A reader who
sees that wall can start to doubt the old headline without being told.

If what you follow is an event, such as death or a return to hospital, none of the
pictures in this chapter will do, and you want a survival curve. We have no times
to events. For how to draw one, see the advice of Pocock, Clayton and
Altman,[^3] and a survey of 1,174 people by Morris and colleagues, who mostly
favoured adding a table of the numbers still at risk and confidence
intervals.[^4] Those were preferences, not tests of understanding.

{{% lectures/code %}}

``` r
long$place <- rep(rank(followup$change, ties.method = "first"), 3)
ggplot(long, aes(month, chol, colour = rose, linetype = rose)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~place, ncol = 10) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(breaks = c(200, 400)) +
  labs(x = NULL, y = "Cholesterol (mg/dL)") +
  theme(strip.text = element_blank(),
        axis.text.x = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.position = "none")
```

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
{{% /lectures/deeper %}}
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
                        "start\nThick: average of all 60"),
       x = "Month", y = "Cholesterol (mg/dL)") +
  theme(plot.title.position = "plot")
```

{{% lectures/then %}}
Small charts, sorted bars, before against after
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two readings of one person belong together

"Sixty lines," says the doctor. "Journals print averages with error bars. Do
that."

We can. Each visit gets its average and a **95% confidence interval**, which is
the range of values that the data leave plausible for the average of patients like
these at that visit.

<figure id="fig-bars">
<img src="figures/fig-bars-1.svg" alt="Three dots falling from 285 to 264, each with a long vertical error bar of about 11 mg/dL either way. The interval of month 0 and that of month 6 overlap very slightly, near 275." loading="lazy">
<figcaption>Figure 7: Average cholesterol at each visit, with its own 95% confidence interval. Simulated data.</figcaption>
</figure>

The bar at month 0 reaches down to 275.2, and the bar
at month 6 up to 275.3. They overlap, and it is
tempting to conclude that there is barely a difference.

That reads the bars wrongly. They say how well we know the average at one visit,
among people who differ a great deal from each other. They say nothing about how
much each person changed. To see that, we give our
five patients each other's month 6 readings.

{{% lectures/walkthrough id="2" %}}
What if each patient got somebody else's month 6?
<!--slot-->

1.  Pass every month 6 reading one patient down the list. The last goes to the
    first.

    299, 285, 250, 265, 321

2.  Take each patient's month 0 reading away again.

    +49, −9, −33, −75, +48

3.  Average the new changes.

    −20 / 5 = −4

{{% lectures/result %}}

Each visit has the same five readings as before, so its average and error bar do
not move. The average change is still −4. But
the changes now run from a fall of 75 to a rise of
49. Before, they ran from a fall of
44 to a rise of 35.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
passed <- few$chol_6[c(5, 1:4)]
passed - few$chol_0
```

    [1]  49  -9 -33 -75  48

``` r
mean(passed - few$chol_0)
```

    [1] -4

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The same trick works on all sixty. We shuffle the month 6 readings like a deck of
cards and deal them out again.

Every dot and bar of <a href="#fig-bars" class="quarto-xref">Figure 7</a> stays exactly where it was. Yet the typical
distance of a change from the average change, the **standard deviation**, goes
from 23 to 57 mg/dL. The confidence
interval for the average fall, which ran from
15 to
27, now runs from
7 to
36. The figure cannot tell our patients from a
shuffled deck, so neither can its reader.

The reason is that a patient who starts high tends to stay high. A guide to error
bars in experimental biology makes a rule of it. When the same subjects are
measured again and again, bars drawn at each time are irrelevant to comparisons
over time.[^5] Two readings of one person have to be drawn as a pair or as
their difference.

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
  labs(x = "Month", y = "Average cholesterol (mg/dL)")
```

{{% lectures/then %}}
What if each patient got somebody else's month 6?
{{% /lectures/then %}}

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

So we take each patient's change first, and then the average and interval of
those 60 numbers.

The average change is a fall of 21 mg/dL, with
a 95% confidence interval from 15
to 27. The interval takes for granted
that one patient's change tells nothing about another's.

<figure id="fig-estimate">
<img src="figures/fig-estimate-1.svg" alt="Two panels. On the left, sixty thin lines at months 0, 3 and 6 and a thick average that falls gently. On the right, sixty dots for the changes, mostly below a zero line, eight orange triangles above it, and to their right the average change near minus 21 with a short interval that stays well below zero." loading="lazy">
<figcaption>Figure 8: Every patient and the average (thick) on the left, and on the right each change with the average change and its 95% confidence interval. Orange dashes and triangles mark patients higher at month 6. Simulated data.</figcaption>
</figure>

The right panel of <a href="#fig-estimate" class="quarto-xref">Figure 8</a> shows two different kinds of spread. The dots say
how much patients differ, from 79 down to
35 up. The short bar says how well we know their average.
It is no forecast for the next patient, and nothing in either panel measures what
a programme would do.

A layout like this is called an **estimation graphic**, with the data and beside them
the difference with its interval.

{{% lectures/deeper %}}
The numbers behind the pairs
<!--slot-->

How firmly do people keep their place? The **correlation** between month 0 and
month 6 is 0.85, where 1
means that month 6 follows month 0 exactly along a straight line, and 0 that there
is no straight-line link.

One shuffle could be a fluke, so we try 2,000.

The standard deviation of the shuffled changes ran from 46 to
70, and never came near the 23 of
the patients' own.

The authors of a review of physiology papers show the same problem with three sets
of paired data: nearly the same averages and standard errors, and quite different
patterns of change in the individuals behind them.[^6]

The interval for the average change is the one a **paired t test** works
with. With \(\bar{d}\) the average change,
\(s_d\) its standard deviation, \(n\) the number of patients and \(t\) a number from
a table, close to 2 here, the interval is

$$\bar{d} \pm t \times \frac{s_d}{\sqrt{n}}$$

It assumes that patients are independent and that the average of
60 changes behaves like a draw from a bell curve. To check the
second, we redraw 60 changes from our own, with repeats, 10,000
times, and keep the middle 95% of the averages. This is a [**bootstrap**](/lectures/statistics/bootstrap/), and it
needs no bell curve.

It gives a fall of 15 to
27 mg/dL, the same as before.

A letter in *Nature Methods* made the case for estimation graphics and offered
free software to draw them.[^7] Weigh it for what it is. It is a two-page letter,
not a study. We could not tell whether it was peer reviewed, and the longer
preprint that we read was not. It argues for a design and does not test it on
readers. We find the argument good.

{{% lectures/code %}}

``` r
set.seed(1)
spread <- replicate(2000,
  sd(sample(followup$chol_6) - followup$chol_0))
range(spread)
```

    [1] 45.68339 69.53225

``` r
set.seed(1)
again <- replicate(10000,
  mean(sample(followup$change, replace = TRUE)))
quantile(again, c(0.025, 0.975))
```

         2.5%     97.5% 
    -27.41667 -15.31667 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
round(about(followup$change), 1)
```

     mean    sd   low  high 
    -21.3  23.5 -27.4 -15.3 

``` r
panels <- c("Cholesterol (mg/dL)", "Change (mg/dL)")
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
  scale_x_continuous(
    breaks = function(r) if (diff(r) > 4) months else numeric(0),
    labels = function(b) if (length(b)) paste("month", b)) +
  scale_colour_manual(values = c("grey60", "#8a4b00")) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none")
estimate
```

{{% lectures/then %}}
The numbers behind the pairs
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two axes, any story you like

"Breathlessness got better in the practice run too," says the doctor. "Put both on one plot.
Cholesterol on the left axis, breathlessness on the right. When two lines cross,
people sit up."

They do. The breathlessness score, simulated like the rest, runs from 0 (none) to
4 (severe). The software draws a second axis only if we say how to convert the
first into the second. Between mg/dL and a breathlessness score there is no
conversion, so we are free to invent one. We choose the month where we want the
lines to cross, and how far one point of breathlessness should reach on paper.

<figure id="fig-early">
<img src="figures/fig-early-1.svg" alt="Two falling lines that cross at month 1.5. The solid breathlessness line starts above the dashed cholesterol line and ends far below it. The right axis runs from about 1.4 to 2.6." loading="lazy">
<figcaption>Figure 9: Two averages on two axes. The right axis was chosen so that the lines cross at a month and a half. Simulated data.</figcaption>
</figure>

A reader of <a href="#fig-early" class="quarto-xref">Figure 9</a> sees breathlessness racing down and overtaking cholesterol
early on. Now we slide and stretch the right axis, and touch nothing else.

<figure id="fig-late">
<img src="figures/fig-late-1.svg" alt="Two falling lines that cross at month 4.5. Now cholesterol starts above breathlessness, falls more steeply and ends below it. The right axis runs from 0 to 4." loading="lazy">
<figcaption>Figure 10: The same six averages. Only the right axis changed, and the lines now cross at month 4.5. Simulated data.</figcaption>
</figure>

In <a href="#fig-late" class="quarto-xref">Figure 10</a> it is cholesterol that falls faster and ends underneath. Both figures
are labelled and use the same six numbers. The second right axis even covers the
whole score. The crossing is entirely our choice.

Readers can be fooled by this. In an experiment, 68 undergraduates answered
questions about line charts with two series and two axes.[^8] Each chart came in two
versions with the same data. In one the axes covered the same range, in the other
they did not. Right answers fell from 81 in 100 to 16. It is a small study:
students, only four such charts, and series of the same kind, such as the tanks of
two imaginary countries. With cholesterol and breathlessness there is not even a
"same range" to choose.

So we draw two panels with matching months.

<figure id="fig-panels">
<img src="figures/fig-panels-1.svg" alt="Two panels sharing the month axis. Above, breathlessness on a scale from 0 to 4 falls from 2.3 to 1.5. Below, cholesterol falls from 285 to 264." loading="lazy">
<figcaption>Figure 11: One panel each, months lined up, and the whole breathlessness score from 0 to 4. Simulated data.</figcaption>
</figure>

There is no crossing to admire, and each scale stands next to its own line. An
average score hides people too, so we count them.

Breathlessness was lower at month 6 in 44 patients, unchanged in
11 and worse in 5.

{{% lectures/deeper %}}
Other views on two axes
<!--slot-->

A much cited study of two scales showed *one* series at two magnifications to
fifteen people, so it cannot answer our question.[^9] Not everybody would
ban two axes. A case study from financial trading argues that they help experts to
notice when two prices stop moving together, though it reports no
experiment.[^10] A second axis that only restates the first in other units,
mg/dL and mmol/L, is harmless: there is still one line.

One more caution. An average of a score from 0 to 4 treats every step as equally
big, which is another reason to count who got better and who got worse.

{{% /lectures/deeper %}}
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
    scale_y_continuous("Average cholesterol (mg/dL)",
      limits = c(240, 305), sec.axis = sec_axis(
        ~ there + (. - here) / worth, "Average breathlessness")) +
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

## A new headline

For the figure that goes back we keep the estimation graphic and give it a title
that says what was measured.

<figure id="fig-repaired">
<img src="figures/fig-repaired-1.svg" alt="Title: after six months cholesterol was lower on average, and higher in 8 of 60. Subtitle: simulated data, patients chosen for a high first reading, no comparison group. Below, the same two panels as before: patients' lines with the average, and their changes with the average change and its interval below zero." loading="lazy">
<figcaption>Figure 12: A rehearsal of an exercise programme with 60 patients chosen for a cholesterol of 240 mg/dL or more, and no comparison group. Each patient is on the left, and each change on the right with their average and its 95% confidence interval. Orange marks patients higher at month 6. Simulated data.</figcaption>
</figure>

Set <a href="#fig-repaired" class="quarto-xref">Figure 12</a> beside <a href="#fig-sent" class="quarto-xref">Figure 1</a>. Every patient is in it now. The title gives the programme no credit, and the line under
it says why.

{{% lectures/takeaway %}}

In the rehearsal, average cholesterol fell by
21 mg/dL (95% interval
15 to
27) while
8 of 60 patients ended higher. With
nobody outside the programme, nothing here says what lowered it.

{{% /lectures/takeaway %}}

The doctor reads the new title, says that the old headline was a good one, and
signs.

{{% lectures/code %}}

``` r
estimate + labs(
  title = paste0("After six months, cholesterol was lower on ",
                 "average\nand higher in ",
                 sum(followup$change > 0), " of 60 patients"),
  subtitle = paste("Simulated. Chosen for a high first reading.",
                   "No comparison group.")) +
  theme(plot.title.position = "plot")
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

[^3]: Pocock, S. J., Clayton, T. C., & Altman, D. G. (2002). Survival plots of
    time-to-event outcomes in clinical trials: good practice and pitfalls.
    *The Lancet*, 359(9318), 1686--1689.
    <https://doi.org/10.1016/S0140-6736(02)08594-X>

[^4]: Morris, T. P., Jarvis, C. I., Cragg, W., Phillips, P. P. J.,
    Choodari-Oskooei, B., & Sydes, M. R. (2019). Proposals on Kaplan--Meier plots in
    medical research and a survey of stakeholder views: KMunicate. *BMJ Open*, 9(9),
    e030215. <https://doi.org/10.1136/bmjopen-2019-030215>

[^5]: Cumming, G., Fidler, F., & Vaux, D. L. (2007). Error bars in experimental
    biology. *The Journal of Cell Biology*, 177(1), 7--11.
    <https://doi.org/10.1083/jcb.200611141>. Guidance; the rule about repeated
    measurements is rule 8.

[^6]: Weissgerber, T. L., Milic, N. M., Winham, S. J., & Garovic, V. D.
    (2015). Beyond bar and line graphs: time for a new data presentation paradigm.
    *PLOS Biology*, 13(4), e1002128. <https://doi.org/10.1371/journal.pbio.1002128>

[^7]: Ho, J., Tumkaya, T., Aryal, S., Choi, H., & Claridge-Chang, A. (2019). Moving
    beyond P values: data analysis with estimation graphics. *Nature Methods*, 16(7),
    565--566. <https://doi.org/10.1038/s41592-019-0470-3>. The preprint is at
    <https://doi.org/10.1101/377978>.

[^8]: Rho, J., Rau, M. A., Bharti, S. K., Luu, R., McMahan, J., Wang, A., & Zhu, X.
    (2024). Various misleading visual features in misleading graphs: do they truly
    deceive us? *Proceedings of the Annual Meeting of the Cognitive Science Society*,
    46. [Full text](https://pages.cs.wisc.edu/~jerryzhu/pub/RhoCogSci2024.pdf). A
    conference paper without a DOI. Three of its authors have since published
    "Comparing the deceptive impact of misleading data visualizations" in *Computers &
    Education* (<https://doi.org/10.1016/j.compedu.2025.105508>), which we could not
    read, so nothing here rests on it.

[^9]: Isenberg, P., Bezerianos, A., Dragicevic, P., & Fekete, J.-D. (2011). A
    study on dual-scale data charts. *IEEE Transactions on Visualization and Computer
    Graphics*, 17(12), 2469--2478. <https://doi.org/10.1109/TVCG.2011.160>

[^10]: Brath, R., Hagerman, C., & Sorenson, E. (2020). Why two y-axes (Y2Y): a
    case study for visual correlation with dual axes. *2020 24th International
    Conference Information Visualisation (IV)*, 38--44.
    <https://doi.org/10.1109/IV51561.2020.00016>
