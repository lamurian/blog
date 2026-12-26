---
title: True Numbers, False Picture
description: >-
  A figure says that high cholesterol goes with heart disease, and every number
  in it is right. We find out who chose the cut-off, try all the others, and
  learn to tell a finding from a picture of noise.
date: 2026-12-26T00:00:00.000Z
weight: 60
tags:
  - data-visualization
  - r
params:
  kind: lecture
---


The editor did not complain about the next figure in the pile. The doctor does.
They hold it at arm's length, as if it might go off. "I checked the numbers. Every
one is right. I still do not believe it."

You know the figure. You drew it.

## Every number is right

The folder is the same: heart patients at the Cleveland Clinic, collected in the
1980s.[^1] As before, we drop the row that appears twice and repair the label
that had been [turned around](/lectures/biostatistics/independence/).

The figure splits the 302 patients at a cholesterol of 280 mg/dL and
asks how many on each side have heart disease. We will want to split them elsewhere
too, so we write the split as a function of the cut-off.

<figure id="fig-picked">
<img src="figures/fig-picked-1.svg" alt="Two bars on an axis from zero. Below 280, 42 percent of 232 patients had heart disease. At 280 or above, 59 percent of 70 patients had it. The title says that heart disease was more common with high cholesterol." loading="lazy">
<figcaption>Figure 1: Share of patients with heart disease, split at a cholesterol of 280 mg/dL. 302 patients examined for a suspected heart problem.</figcaption>
</figure>

<a href="#fig-picked" class="quarto-xref">Figure 1</a> keeps the rules. The bars start at zero. The labels are words, the
counts are printed, and the title says the answer, as we learnt in
[What Is This Figure For?](/lectures/dataviz/purpose/). The share goes from
42% to 59%, and the 95% confidence interval for
that gap, from 3 to 31 points, stays above
zero.

So what is there not to believe?

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the statistics course
heart$disease <- heart$target == 0
nrow(heart)
```

    [1] 302

``` r
compare <- function(cut) {
  high <- heart$chol >= cut
  n <- c(sum(high), sum(!high))
  ill <- c(sum(heart$disease[high]), sum(heart$disease[!high]))
  ci <- 100 * prop.test(ill, n)$conf.int
  data.frame(cut, n_high = n[1], n_low = n[2],
             high = 100 * ill[1] / n[1],
             low = 100 * ill[2] / n[2],
             lower = ci[1], upper = ci[2])
}
at280 <- compare(280)
round(at280)
```

      cut n_high n_low high low lower upper
    1 280     70   232   59  42     3    31

``` r
library(ggplot2)
sides <- data.frame(
  group = factor(c("below 280", "280 or above"),
                 levels = c("below 280", "280 or above")),
  share = c(at280$low, at280$high),
  n = c(at280$n_low, at280$n_high))
ggplot(sides, aes(group, share)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0(round(share), "% of ", n)),
            vjust = -0.6) +
  scale_y_continuous(limits = c(0, 75)) +
  labs(title = paste("Heart disease was more common",
                     "\nwith high cholesterol"),
       x = "Cholesterol (mg/dL)", y = "With heart disease (%)")
```

{{% /lectures/code %}}

## Who chose 280?

"Who says 280 is high?" asks the doctor.

Nobody does. A widely used American guideline of 2001 called total cholesterol
high from 240, and desirable below 200.[^2] No guideline gave us 280. You did.
You tried 240, then 260, then 280, and stopped when the two bars stopped looking
alike. It did not feel like cheating. It felt like looking.

Then we should look at all of it. Here are the neighbours.

At 300 the finding is gone: 48% against
45%. At the guideline's 240 it is
51% against 40%, with an interval
that reaches below zero. A line of cholesterol that matters at 280 and not at 300
would be an odd piece of biology.

{{% lectures/code %}}

``` r
round(do.call(rbind, lapply(c(240, 280, 300), compare)))
```

      cut n_high n_low high low lower upper
    1 240    155   147   51  40    -1    23
    2 280     70   232   59  42     3    31
    3 300     44   258   48  45   -15    20

{{% /lectures/code %}}

## All the cut-offs at once

Three cut-offs are still a choice of three. We can draw every one. To be
reasonable, a cut-off has to leave at least 30 patients on each side. That is a
choice too, so it goes in the caption.

<figure id="fig-cuts">
<img src="figures/fig-cuts-1.svg" alt="A jagged line of the gap against the cut-off from 189 to 309 mg/dL, inside a wide band. It starts below zero, climbs to about 17 points near 275, falls back to near zero around 300 and rises again at the right end. Dashed lines mark 240, 280 and 300; the line at 280 is close to the peak." loading="lazy">
<figcaption>Figure 2: The gap in the share with heart disease, at or above the cut-off minus below, for every whole cut-off that leaves at least 30 patients on each side. The band is the 95% confidence interval of each gap.</figcaption>
</figure>

This is the figure that answers the doctor. In <a href="#fig-cuts" class="quarto-xref">Figure 2</a> the gap is anything from
-7 to 17 points, depending on where we
cut. The band stays above zero for 38 of the 121
cut-offs and includes it for the rest. Our 280 sits close to the peak, which is at
274. We did not invent a number. We picked the one
that flattered the story.

It is worse than that, because the interval at 280 does not know that we searched.
How often would a search like ours find something in a folder where cholesterol
has nothing to do with disease? We can make such a folder by shuffling the
diagnoses, and let the search run on it, a thousand times.

A single honest test gives a false alarm one time in twenty. In the shuffled
folders, a search over all the cut-offs found a "significant" gap in
40% of cases. And
10% of them had a best cut-off
at least as convincing as ours.

The cure is dull. Fix the cut-off before you look, take it from somewhere else, and
say where. Or do not cut at all, which is where this chapter will end up.

{{% lectures/code %}}

``` r
reasonable <- function(k) {
  min(sum(heart$chol >= k), sum(heart$chol < k)) >= 30
}
cuts <- Filter(reasonable, 100:400)
every <- do.call(rbind, lapply(cuts, compare))
every$gap <- every$high - every$low
range(every$cut)
```

    [1] 189 309

``` r
round(range(every$gap))
```

    [1] -7 17

``` r
marked <- data.frame(cut = c(240, 280, 300))
ggplot(every, aes(cut, gap)) +
  geom_ribbon(aes(ymin = lower, ymax = upper),
              fill = "#0f7981", alpha = 0.2) +
  geom_hline(yintercept = 0) +
  geom_segment(data = marked, aes(xend = cut, y = -28, yend = 32),
               linetype = "dashed", colour = "#8a4b00") +
  geom_line(colour = "#0f7981", linewidth = 0.8) +
  geom_text(data = marked, aes(cut, 36, label = cut),
            colour = "#8a4b00") +
  labs(x = "Cut-off for high cholesterol (mg/dL)",
       y = "Gap (percentage points)")
```

``` r
above <- outer(heart$chol, cuts, ">=")   # one column per cut-off
best <- function(ill) {
  n_high <- colSums(above)
  n_low <- nrow(above) - n_high
  ill_high <- colSums(above & ill)
  gap <- ill_high / n_high - (sum(ill) - ill_high) / n_low
  p <- mean(ill)
  # the gap in standard errors, at the most convincing cut-off
  max(abs(gap) / sqrt(p * (1 - p) * (1 / n_high + 1 / n_low)))
}
set.seed(7)
shuffled <- replicate(1000, best(sample(heart$disease)))
mean(shuffled > 1.96)
```

    [1] 0.402

``` r
mean(shuffled >= best(heart$disease))
```

    [1] 0.098

{{% /lectures/code %}}

## Bins make stories too

A histogram cuts as well, many times over. We choose how wide the bins are and
where the first one starts, and most programs choose for us without asking. Here is
the share with disease in bins of cholesterol, four ways.

<figure id="fig-bins">
<img src="figures/fig-bins-1.svg" alt="Four panels of connected dots. With bins 10 wide the line jumps between 0 and 100 percent. Bins 20 wide from 120 show a sharp spike between 280 and 300. The same width from 130 moves and lowers the peaks. Bins 40 wide look like a gentle step up at 280." loading="lazy">
<figcaption>Figure 3: Share with heart disease in bins of cholesterol, for four choices of bin width and start. The area of a dot shows how many patients are in the bin. One patient at 564 lies off the picture.</figcaption>
</figure>

The same patients give noise, a spike, a saw and a staircase. Any one panel, alone
on a page, would be believed. <a href="#fig-bins" class="quarto-xref">Figure 3</a> suggests a habit: try several bins before
you choose one, and if the story appears in only one of them, it belongs to the
bins. Small dots deserve little trust. A bin with one patient can only say 0% or
100%.

{{% lectures/code %}}

``` r
by_bin <- function(width, start) {
  bin <- floor((heart$chol - start) / width)
  data.frame(
    chol = start + width * (sort(unique(bin)) + 0.5),
    share = 100 * as.vector(tapply(heart$disease, bin, mean)),
    patients = as.vector(table(bin)),
    bins = paste0("width ", width, ", from ", start))
}
binned <- rbind(by_bin(10, 120), by_bin(20, 120),
                by_bin(20, 130), by_bin(40, 120))
```

``` r
ggplot(binned, aes(chol, share)) +
  geom_line(colour = "grey60") +
  geom_point(aes(size = patients), colour = "#0f7981") +
  facet_wrap(~bins) +
  coord_cartesian(xlim = c(120, 420)) +
  scale_size_area(max_size = 5) +
  labs(x = "Cholesterol (mg/dL)", y = "With heart disease (%)",
       size = "Patients")
```

{{% /lectures/code %}}

## Where the axis starts

The doctor remembers the slide with the towering bar, from
[Draw It Honestly](/lectures/artificial-intelligence/visualization/#the-bar-that-towers).
"Bars start at zero. I know that one." A bar is read by its length. A dot on a line
is read by its position, so its axis need not start at zero. That does not make the
choice harmless.

Here is the highest heart rate that patients reached in the exercise test, as a
mean for each age group, on three axes.

<figure id="fig-range">
<img src="figures/fig-range-1.svg" alt="Three panels with the same falling line of six dots. From zero, it is a slight slope near the top. Cut to fit the means, it plunges from top to bottom. Spanning nine patients in ten, it falls through about a third of the height." loading="lazy">
<figcaption>Figure 4: Mean highest heart rate by age group (labelled by its first year), on three axes: from zero, cut to fit the means, and spanning the heart rates of the middle nine patients in ten.</figcaption>
</figure>

The youngest and the oldest group differ by
27 beats a minute. The first panel of <a href="#fig-range" class="quarto-xref">Figure 4</a>
calls that a detail, the second a collapse.

The evidence says that readers follow the picture. Across five studies of bar
graphs, a cut axis made differences look larger, 83.5% of participants showed the
effect, and it persisted after they had been taught about it.[^3] We could read
only the abstract of that paper. Small online experiments then found the effect in
line charts too, with no clear difference from bar charts, and warning marks such
as a broken axis did not cure it.[^4] Yet the same authors refuse the simple
rule that every axis should start at zero. Sometimes a small difference matters,
and an axis from zero hides it. Their advice is to choose the scale by the size of
difference that matters.

So ask before you draw. What difference would make the doctor act? For heart rate we
have no rule from anywhere, and we should not pretend to. We choose the third panel,
where a gap is large if it is large compared with how patients differ, and we say in
the caption that this is what the axis spans. Somebody may disagree. They can, now
that it is written down.

{{% lectures/code %}}

``` r
heart$group <- cut(heart$age, c(0, 44, 49, 54, 59, 64, 99),
                   labels = c("<45", "45", "50", "55", "60", "65"))
ages <- aggregate(thalach ~ group, heart, mean)
ages
```

      group  thalach
    1   <45 164.9636
    2    45 155.3438
    3    50 151.4821
    4    55 145.2174
    5    60 142.2857
    6    65 137.8293

``` r
spread <- quantile(heart$thalach, c(0.05, 0.95))
round(spread)   # nine patients in ten lie in between
```

     5% 95% 
    108 182 

``` r
axes <- c("from zero", "fit to the means", "9 patients in 10")
limits <- data.frame(
  axis = factor(axes, levels = axes),
  bottom = c(0, min(ages$thalach), spread[1]),
  top = c(200, max(ages$thalach), spread[2]))
ggplot(merge(ages, limits), aes(group, thalach, group = 1)) +
  geom_blank(aes(y = bottom)) +
  geom_blank(aes(y = top)) +
  geom_line(colour = "#0f7981") +
  geom_point() +
  facet_wrap(~axis, scales = "free_y") +
  labs(x = "Age group", y = "Highest heart rate")
```

{{% /lectures/code %}}

## Wide or tall

Limits are not the only dial. The same line, on the same axis, can be drawn in any
shape.

<figure id="fig-wide">
<img src="figures/fig-wide-1.svg" alt="A wide, low chart. The line of six mean heart rates descends gently from left to right." loading="lazy">
<figcaption>Figure 5: Mean highest heart rate by age group, drawn wide.</figcaption>
</figure>

<figure id="fig-tall">
<img src="figures/fig-tall-1.svg" alt="A narrow, high chart of the same six means. The line descends steeply." loading="lazy">
<figcaption>Figure 6: The same data and the same axis limits, drawn tall.</figcaption>
</figure>

<a href="#fig-wide" class="quarto-xref">Figure 5</a> shows a gentle decline. <a href="#fig-tall" class="quarto-xref">Figure 6</a> shows an emergency. No number differs.
Nothing tells you the right shape either, so pick one that you would still defend if
the trend went the other way, and use it for every panel that readers will compare.

{{% lectures/code %}}

``` r
trend <- ggplot(ages, aes(group, thalach, group = 1)) +
  geom_line(colour = "#0f7981") +
  geom_point() +
  coord_cartesian(ylim = spread) +
  labs(x = "Age group", y = "Heart rate")
trend + theme(aspect.ratio = 0.22)   # height over width
```

``` r
trend + theme(aspect.ratio = 2.2)
```

{{% /lectures/code %}}

## The old tricks work

These dials, and a few cruder ones, have been tested together. In an online
experiment, people saw a chart either drawn plainly or distorted, with the numbers
printed on it, and were asked how big a difference or a change was, from 1 for
slight to 5 for substantial.[^5]

<div class="table-scroll">

| Trick, and the average answer | Plain chart | Distorted chart |
|:---|:---|:---|
| bar axis cut | 1.45 | 2.77 |
| value drawn as the radius of a circle, not its area | 1.71 | 2.71 |
| line chart reshaped | 1.39 | 3.19 |

</div>

A fourth trick, an axis turned upside down, did more than inflate. With the plain
chart 39 of 40 people said correctly whether things had got better or worse. With
the upside down one, 7 of 38 did. These were paid workers on a website looking at
made-up scenes, not doctors reading a journal, but the printed numbers did not save
them.

Outside the laboratory, a team collected charts that people on the internet had
complained about, and sorted 1,143 of them into 74 kinds of fault.[^6] A cut axis
was the most common, with 171 charts. Read that with care. It is a collection of
complaints, not a survey of charts, so it cannot say how common any fault is. A
trick that nobody notices is not in it.

## Twenty pictures of nothing

There is one choice left, and it leaves no trace in the figure: which figure. Here
are twenty. Every one is **artificial**, 25 pairs of random numbers with nothing to
do with each other.

<figure id="fig-noise">
<img src="figures/fig-noise-1.svg" alt="Twenty small scatter plots with fitted lines. Most lines are nearly flat. A few slope clearly up or down, although every panel is random numbers." loading="lazy">
<figcaption>Figure 7: Artificial data: twenty scatter plots of 25 pairs of independent random numbers, each with a fitted line.</figcaption>
</figure>

Look at panel 15 of <a href="#fig-noise" class="quarto-xref">Figure 7</a>. Its correlation is
0.49 with p =
0.013. Shown alone, with two real column names on its axes,
it would be a finding. With twenty independent tries, the chance that at least one
passes the usual 0.05 is 64%.

Exploring a folder by eye is making such tries, fast and without counting. In an
experiment, 28 students explored made-up data sets, where the truth was known, with
a tool that drew charts, and wrote down what they found. Over 60% of it was
false.[^7] Testing those findings on fresh data removed most of the false
ones. Testing them on the same data also worked well, if the test counted every
comparison the student had looked at, not only the ones written down. So keep the
charts you did not show, and say how many there were.

{{% lectures/code %}}

``` r
set.seed(20)
noise <- data.frame(panel = rep(1:20, each = 25),
                    x = rnorm(500), y = rnorm(500))
tests <- lapply(split(noise, noise$panel),
                function(d) cor.test(d$x, d$y))
r <- sapply(tests, function(t) unname(t$estimate))
p <- sapply(tests, function(t) t$p.value)
```

``` r
ggplot(noise, aes(x, y)) +
  geom_point(size = 1) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#8a4b00", linewidth = 0.8) +
  facet_wrap(~panel, ncol = 5) +
  labs(x = "Random number", y = "Another one") +
  theme(axis.text = element_blank())
```

{{% /lectures/code %}}

## Find the real one

How do you know that what you see is more than the eye at work? There is a test
that needs no formula, and it is run like a police line-up.[^8] Draw the real
plot among plots of the same data with one column shuffled, so that any relation in
them is chance. Then ask somebody who has not seen the data to find the odd one.

We do not print the positions yet. First, age against highest heart rate. Pick the
panel that does not belong, and write down its number.

<figure id="fig-lineup-age">
<img src="figures/fig-lineup-age-1.svg" alt="Twenty small scatter plots of the same kind, numbered 1 to 20. In one of them the cloud of dots slopes downwards; the others look shapeless." loading="lazy">
<figcaption>Figure 8: A line-up: highest heart rate against age. One panel is the real data, the other nineteen have the heart rates shuffled between patients.</figcaption>
</figure>

Now cholesterol, which is why we are here. Each panel shows the patients without
and with disease, and a bar at each mean. In nineteen panels the diagnoses are
shuffled. Pick again.

<figure id="fig-lineup-chol">
<img src="figures/fig-lineup-chol-1.svg" alt="Twenty small panels, numbered 1 to 20, each with two columns of dots and a short bar at each mean. All look much alike; in some the bars differ a little in height." loading="lazy">
<figcaption>Figure 9: A line-up: cholesterol of patients without and with heart disease, with the means. One panel is the real data, the other nineteen have the diagnoses shuffled.</figcaption>
</figure>

One more thing before the answer. If you have seen a plot of age against heart rate
before, you are no longer a clean witness for the first line-up. Ask a colleague
who has not.

{{% lectures/code %}}

``` r
lineup <- function(data, column) {
  real <- sample(20, 1)
  panels <- lapply(1:20, function(i) {
    if (i != real) data[[column]] <- sample(data[[column]])
    cbind(data, panel = i)
  })
  list(data = do.call(rbind, panels), real = real)
}
set.seed(11)
rate <- lineup(heart, "thalach")
set.seed(14)
chol <- lineup(heart, "disease")
```

``` r
ggplot(rate$data, aes(age, thalach)) +
  geom_point(size = 0.5) +
  facet_wrap(~panel, ncol = 5) +
  labs(x = "Age", y = "Highest heart rate") +
  theme(axis.text = element_blank())
```

``` r
set.seed(13) # scatter the dots the same way every time
ggplot(chol$data, aes(disease, chol)) +
  geom_jitter(width = 0.2, height = 0, size = 0.3,
              colour = "grey60") +
  stat_summary(fun = mean, geom = "crossbar", width = 0.7,
               colour = "#8a4b00") +
  facet_wrap(~panel, ncol = 5) +
  scale_x_discrete(labels = c("no", "yes")) +
  labs(x = "Heart disease", y = "Cholesterol (mg/dL)")
```

{{% /lectures/code %}}

## Now you may know

The heart rates are real in panel 2. The cholesterol is real in panel
9.

If you found the first, that counts for something. A viewer who could see no
difference would hit it one time in twenty, the same bar as p = 0.05. The second is
harder. The real gap between the means is 8.4 mg/dL,
and shuffling alone did as well or better in 1
of the other nineteen panels. Missing it does not prove that there is no relation.
It says only that in this picture you could not tell it from chance.

A line-up judges the plot you give it. It would not have saved <a href="#fig-picked" class="quarto-xref">Figure 1</a>, unless
every decoy had been allowed to choose its own cut-off.

{{% lectures/code %}}

``` r
spread_of <- function(d) diff(tapply(d$chol, d$disease, mean))
gaps <- sapply(split(chol$data, chol$data$panel),
               function(d) abs(spread_of(d)))
sum(gaps >= gaps[chol$real])   # panels with a gap this large
```

    [1] 2

{{% /lectures/code %}}

## A true picture of wrong data

Everything so far assumed that the folder is right. It was not. Our file arrived
with the diagnosis [reversed](/lectures/biostatistics/independence/), and a chart
drawn from it could follow every rule and still call the sick healthy. Researchers
call such a chart a **mirage**: it reads as plausible, and a closer look at the
chart, the data or the analysis behind it casts serious doubt on it.[^9] Mirages can
start at any step, from collecting a value to reading a picture. No rule about axes
catches that one.

## Nobody meant any harm

Some figures are built to mislead. Most of the faults in this chapter need no such
plan. The cut-off was chosen by somebody looking for a signal. The bins were a
program's default. The axis was fitted to the data by the software, the shape to the
space on the slide, the best of twenty charts was the one worth showing. The
collectors of complaints also saw charts whose authors had clearly tried not to
mislead, and were beaten by awkward data. Intent matters for what we think of
the author. It changes nothing for the reader, who is misled either way. So the
questions are for every figure, your own first.

1.  Who chose the cut-offs, bins and limits, and before or after seeing the data?
2.  Do the other reasonable choices tell the same story?
3.  Can I see the data uncut?
4.  What difference would matter, and does the picture give it its size?
5.  How many charts were looked at before this one?
6.  Could somebody new pick it out of a line-up?
7.  Where did the data come from, and has anyone checked them?

## What goes back to the editor

The honest figure needs no cut-off. Every patient gets a dot, at 0 if the
examination found no disease and at 100 if it did. Through them runs a smooth curve
for the share with disease, from the same kind of
[model](/lectures/biostatistics/glm/) as in the statistics course.

<figure id="fig-honest">
<img src="figures/fig-honest-1.svg" alt="Under the title Cholesterol alone says little about who had heart disease, two rows of dots at 0 and 100 percent cover much the same range of cholesterol. A curve rises gently from under 40 percent on the left towards 70 percent on the far right, inside a band that widens greatly where patients are few." loading="lazy">
<figcaption>Figure 10: Heart disease and cholesterol in 302 patients examined for a suspected heart problem. Each dot is a patient (scattered a little so that they can be seen). The line is a logistic regression, the band its 95% confidence interval.</figcaption>
</figure>

The curve in <a href="#fig-honest" class="quarto-xref">Figure 10</a> goes from 42% at 200 to
50% at 300, and the band is wide enough to hold a flat line. It
has a choice in it too: it can only rise or fall, so it would smooth over a real
step. We say that in the text, with the bins and the cut-off figure in the
supplement for anyone who wants to check.

The doctor looks at the two rows of dots for a long time. "Less exciting."

"Yes."

"I believe it."

The figure is honest, for a colleague. A patient waiting at the desk has been
looking at it upside down, and then the right way up. "My cholesterol is on there
somewhere," the patient says. "So what is my risk?"

The curve does not answer that, and reading it out would be a mistake. What the
person at the desk needs is the subject of
[A Figure for the Patient](/lectures/dataviz/audience/).

{{% lectures/code %}}

``` r
fit <- glm(disease ~ chol, binomial, heart)
curve <- data.frame(chol = min(heart$chol):max(heart$chol))
est <- predict(fit, curve, se.fit = TRUE)
curve$share <- 100 * plogis(est$fit)
curve$low <- 100 * plogis(est$fit - 1.96 * est$se.fit)
curve$high <- 100 * plogis(est$fit + 1.96 * est$se.fit)
at <- predict(fit, data.frame(chol = c(200, 300)),
              type = "response")
round(100 * at)
```

     1  2 
    42 50 

``` r
set.seed(3) # scatter the dots the same way every time
ggplot(curve, aes(chol, share)) +
  geom_jitter(data = heart, aes(chol, 100 * disease),
              width = 0, height = 3, size = 1,
              colour = "grey55") +
  geom_ribbon(aes(ymin = low, ymax = high),
              fill = "#0f7981", alpha = 0.25) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  labs(title = paste("Cholesterol alone says little about",
                     "\nwho had heart disease"),
       x = "Cholesterol (mg/dL)", y = "With heart disease (%)")
```

{{% /lectures/code %}}

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: Expert Panel on Detection, Evaluation, and Treatment of High Blood
    Cholesterol in Adults. (2001). Executive summary of the third report of the
    National Cholesterol Education Program (Adult Treatment Panel III). *JAMA*,
    285(19), 2486--2497. <https://doi.org/10.1001/jama.285.19.2486>

[^3]: Yang, B. W., Vargas Restrepo, C., Stanley, M. L., & Marsh, E. J. (2021).
    Truncating bar graphs persistently misleads viewers. *Journal of Applied
    Research in Memory and Cognition*, 10(2), 298--311.
    <https://doi.org/10.1016/j.jarmac.2020.10.002>

[^4]: Correll, M., Bertini, E., & Franconeri, S. (2020). Truncating the
    y-axis: threat or menace? *Proceedings of CHI 2020*, 1--12.
    <https://doi.org/10.1145/3313831.3376222>

[^5]: Pandey, A. V., Rall, K., Satterthwaite, M. L., Nov, O., & Bertini, E.
    (2015). How deceptive are deceptive visualizations? An empirical analysis of
    common distortion techniques. *Proceedings of CHI 2015*, 1469--1478.
    <https://doi.org/10.1145/2702123.2702608>

[^6]: Lo, L. Y.-H., Gupta, A., Shigyo, K., Wu, A., Bertini, E., & Qu, H. (2022).
    Misinformed by visualization: what do we learn from misinformative
    visualizations? *Computer Graphics Forum*, 41(3), 515--525.
    <https://doi.org/10.1111/cgf.14559>

[^7]: Zgraggen, E., Zhao, Z., Zeleznik, R., & Kraska, T. (2018).
    Investigating the effect of the multiple comparisons problem in visual
    analysis. *Proceedings of CHI 2018*, 1--12.
    <https://doi.org/10.1145/3173574.3174053>

[^8]: Wickham, H., Cook, D., Hofmann, H., & Buja, A. (2010). Graphical
    inference for infovis. *IEEE Transactions on Visualization and Computer
    Graphics*, 16(6), 973--979. <https://doi.org/10.1109/TVCG.2010.161>

[^9]: McNutt, A., Kindlmann, G., & Correll, M. (2020). Surfacing
    visualization mirages. *Proceedings of CHI 2020*, 1--16.
    <https://doi.org/10.1145/3313831.3376420>
