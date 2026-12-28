---
title: True Numbers, False Picture
description: >-
  A figure says that high cholesterol goes with heart disease, and every number
  in it is right. We find out who chose the cut-off, try all the others, and
  learn to tell a finding from a picture of noise.
date: 2022-10-08T00:00:00.000Z
weight: 60
tags:
  - data-visualization
  - r
aliases:
  - /lectures/dataviz/distortion/
  - /lectures/dataviz/distortion/slide/
params:
  kind: lecture
---


The editor did not complain about the next figure. The doctor does. They hold it at arm's length, as if it might go off. "Every number in this one is right. I
have checked them myself. So why do I not believe it?"

You know the figure. You drew it.

## Every number is right

The figure comes from the same folder of real heart patients, examined at the
Cleveland Clinic in the 1980s.[^1] As before, we drop the row that appears
twice and repair the [diagnosis that had been turned
around](/lectures/biostatistics/independence/), which leaves 302
patients.

It splits them by **cholesterol**, a fat in the blood, at 280 mg/dL (milligrams
per tenth of a litre). Such a dividing line is a **cut-off**.

<figure id="fig-picked">
<img src="figures/fig-picked-1.svg" alt="Two bars on an axis from zero. Below 280, 42 percent of 232 patients had heart disease. At 280 or above, 59 percent of 70 patients had it. The title says that heart disease was more common with high cholesterol." loading="lazy">
<figcaption>Figure 1: Heart disease below and above 280 mg/dL, in 302 patients examined for a suspected heart problem.</figcaption>
</figure>

<a href="#fig-picked" class="quarto-xref">Figure 1</a> keeps the rules of
[What Is This Figure For?](/lectures/data-visualization/purpose/): bars from zero, counts
printed, the answer in the title. The gap between the bars is
17 **percentage points**, one percentage minus the
other. Plausible values for it run from 3 to
31 points (a **95% confidence interval**), all above zero, the
value that means no gap. So what is there not to believe?

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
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

{{% lectures/walkthrough id="1" %}}
What if the cut-off moves from 280 to 300?
<!--slot-->

1.  At 280, what share on each side has disease?

    above: 41 of 70 = 59%

    below: 97 of 232 = 42%

2.  Do the same at 300.

    above: 21 of 44 = 48%

    below: 117 of 258 = 45%

3.  See who changed sides: the patients from 280 to 299.

    26 patients, 20 of them with disease

{{% lectures/result %}}

Which side we put 26 patients on decided what our figure said.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
at300 <- compare(300)
count <- function(keep) c(sum(heart$disease[keep]), sum(keep))
sides <- rbind(high280 = count(heart$chol >= 280),
               low280 = count(heart$chol < 280),
               high300 = count(heart$chol >= 300),
               low300 = count(heart$chol < 300),
               moved = count(heart$chol >= 280 &
                               heart$chol < 300))
colnames(sides) <- c("ill", "patients")
sides
```

            ill patients
    high280  41       70
    low280   97      232
    high300  21       44
    low300  117      258
    moved    20       26

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The guideline's 240 gives 51% against
40%, with plausible values for the gap that reach below
zero. At 300 the plausible values are wide, so this is no proof that the gap there
is nil. But cholesterol that matters at 280 and not at 300 would be an odd piece of biology.

{{% lectures/code %}}

``` r
round(do.call(rbind, lapply(c(240, 280, 300), compare)))
```

      cut n_high n_low high low lower upper
    1 240    155   147   51  40    -1    23
    2 280     70   232   59  42     3    31
    3 300     44   258   48  45   -15    20

{{% lectures/then %}}
What if the cut-off moves from 280 to 300?
{{% /lectures/then %}}
{{% /lectures/code %}}

## All the cut-offs at once

Three cut-offs are still a choice of three. We can draw every one that leaves at
least 30 patients on each side, a rule that is itself a choice.

<figure id="fig-cuts">
<img src="figures/fig-cuts-1.svg" alt="A jagged line of the gap against the cut-off from 189 to 309 mg/dL, inside a wide band. It starts below zero, climbs to about 17 points near 275, falls back to near zero around 300 and rises again at the right end. Dashed lines mark 240, 280 and 300; the line at 280 is close to the peak." loading="lazy">
<figcaption>Figure 2: The gap between the two shares, above minus below, at every cut-off. The band holds the plausible values.</figcaption>
</figure>

Each point of the line in <a href="#fig-cuts" class="quarto-xref">Figure 2</a> is a possible figure. The gap runs
from 7 points the other way (less disease above the
cut-off) to 17 points. The band lies wholly above zero at only
38 of the 121 cut-offs. Our 280 sits close to
the highest point of the line, at 274 mg/dL. We did not invent a number. We
picked one that flattered the story.

Worse, the interval at 280 does not know that we searched. How often does such a
search find something where there is nothing? We **shuffle** the diagnoses among
the patients, so that cholesterol has nothing to do with
them. Then we try every cut-off, and do all this a thousand times.

{{% lectures/keynumber %}}
40%
<!--slot-->

of the shuffled folders had a cut-off with a "significant" gap: one that a single
test, planned in advance, would not put down to chance.

{{% /lectures/keynumber %}}

A planned test raises such a false alarm only one time in twenty. And about 1
shuffled folder in 6 had
a cut-off at least as convincing as our 280.

{{% lectures/takeaway %}}

The interval around a cut-off does not know how many others you tried.

{{% /lectures/takeaway %}}

The cure is dull. Fix the cut-off before you look, take it from somewhere else,
and say where. Or [do not cut at all](/lectures/statistics/curves/), which is where we will end up.

{{% lectures/deeper %}}
How we counted what the search is worth
<!--slot-->

In each shuffled folder we compare the two shares at all 121 cut-offs.
A gap of 10 points means more when both sides are large, so we count each gap in
**standard errors**, its usual wobble by chance alone. We keep the largest, in
either direction. A gap beyond 1.96 standard errors would pass a single test at
the usual 5% level.

In the real folder the most convincing cut-off by this measure is
246, not 280.
Of the shuffled folders, 10%
matched or beat it. That is the chance to quote for the search as a whole.

At the guideline's 240, plausible values run from
1 point below zero to
23 above. At 300, with only 44 patients
above the line, they run from 15 below to
20 above.

The intervals come from `prop.test`, which makes them a little wider than the
plain formula. The band in <a href="#fig-cuts" class="quarto-xref">Figure 2</a> is drawn one cut-off at a time: each
interval speaks for its own cut-off and knows nothing of the search.

{{% /lectures/deeper %}}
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
  labs(x = "Cut-off for cholesterol (mg/dL)",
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

``` r
p <- mean(heart$disease)
# each cut-off's gap in standard errors, in the real folder
every$z <- with(every, abs(gap / 100) /
  sqrt(p * (1 - p) * (1 / n_high + 1 / n_low)))
every$cut[which.max(every$z)]
```

    [1] 246

``` r
mean(shuffled >= every$z[every$cut == 280])
```

    [1] 0.165

{{% /lectures/code %}}

## Bins make stories too

A **histogram** cuts too, many times over, sorting patients into **bins** of
cholesterol. Somebody, often a program, chooses how wide the bins are and where
the first one starts. The same patients can then look like noise, a spike or a
staircase. Try several. A story that appears in only one of them belongs to the
bins.

{{% lectures/deeper %}}
The same patients in four sets of bins
<!--slot-->
<figure id="fig-bins">
<img src="figures/fig-bins-1.svg" alt="Four panels of connected dots. With bins 10 wide the line jumps between 0 and 100 percent. Bins 20 wide from 120 show a sharp spike between 280 and 300. The same width from 130 moves and lowers the peaks. Bins 40 wide look like a gentle step up at 280." loading="lazy">
<figcaption>Figure 3: Share with heart disease in bins of cholesterol, for four choices of bin width and start. The area of a dot shows how many patients are in the bin. One patient at 564 lies off the picture.</figcaption>
</figure>

In <a href="#fig-bins" class="quarto-xref">Figure 3</a>, any one panel, alone on a page, would be believed. Small dots
deserve little trust: a bin with one patient can only say 0% or 100%.

{{% lectures/code %}}

``` r
by_bin <- function(width, start) {
  bin <- floor((heart$chol - start) / width)
  data.frame(
    chol = start + width * (sort(unique(bin)) + 0.5),
    share = 100 * as.vector(tapply(heart$disease, bin, mean)),
    patients = as.vector(table(bin)),
    bins = paste0("Bins of ", width, ", from ", start))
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
{{% /lectures/deeper %}}

## Where the axis starts

The doctor remembers the towering bar from
[Draw It Honestly](/lectures/artificial-intelligence/visualization/#the-bar-that-towers).
"Bars start at zero. I know that one." A bar is read by its length. A dot on a line
is read by its position, so its axis need not start there. That does not make the
choice harmless. Here is the highest heart rate that patients reached in the
exercise test, averaged for each age group.

<figure id="fig-range">
<img src="figures/fig-range-1.svg" alt="Three panels with the same falling line of six average heart rates. From zero, it is a slight slope near the top. Cut to fit the averages, it plunges from top to bottom. Spanning nine patients in ten, it falls through about a third of the height." loading="lazy">
<figcaption>Figure 4: Heart rate by age group, on three axes. The third runs from 108 to 182, where nine patients in ten lie.</figcaption>
</figure>

The youngest and oldest groups differ by 27
beats a minute. The first panel of <a href="#fig-range" class="quarto-xref">Figure 4</a> calls that a detail, the second a
collapse. In experiments, readers follow the picture: a cut axis made differences
look larger, in bar charts[^3] and in line charts.[^4] Yet the authors of
the second study refuse the rule that every axis should start at zero. Sometimes a
small difference matters, and an axis from zero hides it.

So ask what difference would make the doctor act. For heart rate we have no rule,
so we choose the third panel, where a gap looks large if it is large next to how
patients differ. The caption says so, and others may disagree.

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
axes <- c("from zero", "cut to fit", "9 in 10")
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
  scale_x_discrete(breaks = c("<45", "55", "65")) +
  labs(x = "Age group", y = "Highest heart rate")
```

{{% /lectures/code %}}

## Wide or tall

The same line, on the same axis, can also take any shape.

<figure id="fig-wide">
<img src="figures/fig-wide-1.svg" alt="A wide, low chart. The line of six average heart rates descends gently from left to right." loading="lazy">
<figcaption>Figure 5: Average highest heart rate by age group, drawn wide.</figcaption>
</figure>

<figure id="fig-tall">
<img src="figures/fig-tall-1.svg" alt="A narrow, high chart of the same six averages. The line descends steeply." loading="lazy">
<figcaption>Figure 6: The same data and axis limits, drawn tall.</figcaption>
</figure>

<a href="#fig-wide" class="quarto-xref">Figure 5</a> shows a gentle decline, <a href="#fig-tall" class="quarto-xref">Figure 6</a> an emergency. Nothing tells you the right
shape, so pick one you would still defend if the trend went the other way.

{{% lectures/code %}}

``` r
trend <- ggplot(ages, aes(group, thalach, group = 1)) +
  geom_line(colour = "#0f7981") +
  geom_point() +
  coord_cartesian(ylim = spread) +
  scale_x_discrete(breaks = c("<45", "55", "65")) +
  labs(x = "Age group", y = "Heart rate")
trend + theme(aspect.ratio = 0.22)   # height over width
```

``` r
trend + theme(aspect.ratio = 2.2)
```

{{% /lectures/code %}}

## The old tricks work

In an online experiment, people judged charts with the numbers printed on them.
A cut axis, or a line chart of another shape, made a difference look much bigger. With the axis
upside down, only 7 of 38 could say whether things had got better or worse, against
39 of 40 with the plain chart.[^5] They were paid website workers judging
made-up scenes, not doctors. Still, the printed numbers did not save them. And in
a collection of complaints about real charts, a
cut axis was the most common fault.[^6]

{{% lectures/deeper %}}
The experiments and the complaints, in numbers
<!--slot-->

The people in the experiment answered from 1 for a slight difference or change to
5 for a substantial one.

<div class="table-scroll">

| Trick, and the average answer | Plain chart | Distorted chart |
|:---|---:|---:|
| bar axis cut | 1.45 | 2.77 |
| value drawn as the radius of a circle, not its area | 1.71 | 2.71 |
| line chart reshaped | 1.39 | 3.19 |

</div>

The two studies of cut axes add more. Across five studies of bar graphs, 83.5% of
participants showed the effect, and it persisted after they had been taught about
it. We could read only the abstract of that paper. Small online experiments then
found the effect in line charts too, with no clear difference from bar charts, and
warning marks such as a broken axis did not cure it. Their authors advise choosing
the scale by the size of difference that matters.

For the complaints, a team collected charts that people on the internet had
objected to, and sorted 1,143 of them into 74 kinds of fault. A cut axis led, with
171 charts. Read that with care. It is a collection of complaints, not a survey of
charts, so it cannot say how common any fault is. A trick that nobody notices is
not in it. The team also saw charts whose authors had clearly tried not to
mislead, and were beaten by awkward data.

{{% /lectures/deeper %}}

## Twenty pictures of nothing

One choice leaves no trace in the figure: which figure. Here are twenty, all
**artificial**: 25 pairs of random numbers with nothing to do with each other.

<figure id="fig-noise">
<img src="figures/fig-noise-1.svg" alt="Twenty small scatter plots with fitted lines. Most lines are nearly flat. A few slope clearly up or down, although every panel is random numbers." loading="lazy">
<figcaption>Figure 7: Artificial data: twenty plots of 25 pairs of unrelated random numbers, each with a fitted line.</figcaption>
</figure>

Look at panel 15 of <a href="#fig-noise" class="quarto-xref">Figure 7</a>. Its **correlation**, a score from
−1 to 1 for how closely dots follow a straight line, is
0.49. If nothing linked the numbers, a score that
far from zero would turn up in about 13 tries in 1,000
(p = 0.013). Shown alone, with two real measurements on its
axes, it would be a finding. But with twenty unrelated tries, the chance that at
least one gets a p below the usual 0.05 is 64%.

Exploring by eye makes such tries without counting them. In an experiment, over
60% of what 28 students reported from charts of made-up data was false.[^7]
Testing on fresh data removed most of the false findings. Testing on the same data
also worked well, if it counted every comparison looked at, not only those written
down. So keep the charts you did not show, and say
how many there were.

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

Is what you see more than your eye at work? One test needs no formula and runs
like a police line-up.[^8] Hide the real plot among plots of the same data
with one column shuffled, so that any relation in them is chance. Then ask somebody
who has not seen the data to find the odd one.

First, age against highest heart rate. Write down the number of the panel that
does not belong.

<figure id="fig-lineup-age">
<img src="figures/fig-lineup-age-1.svg" alt="Twenty small scatter plots of the same kind, numbered 1 to 20. In one of them the cloud of dots slopes downwards; the others look shapeless." loading="lazy">
<figcaption>Figure 8: A line-up: highest heart rate against age. In nineteen panels the heart rates are shuffled.</figcaption>
</figure>

Now cholesterol, which is why we are here. Pick again.

<figure id="fig-lineup-chol">
<img src="figures/fig-lineup-chol-1.svg" alt="Twenty small panels, numbered 1 to 20, each with two columns of dots and a short bar at each average. All look much alike; in some the bars differ a little in height." loading="lazy">
<figcaption>Figure 9: A line-up: cholesterol without and with disease, a bar at each average. Nineteen panels are shuffled.</figcaption>
</figure>

If you have seen age plotted against heart rate before, you are no longer a clean
witness for the first line-up. Ask a colleague who has not.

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
  scale_y_continuous(breaks = c(200, 400)) +
  labs(x = "Heart disease", y = "Cholesterol (mg/dL)")
```

{{% /lectures/code %}}

## Now you may know

In the first line-up the real heart rates are in panel 2. In the second,
the real cholesterol is in panel 9.

If you found the first, that counts: a blind guess hits it one time in twenty,
the same odds as the usual 0.05. The second is harder. The real gap between
the averages is 8.4 mg/dL, and shuffling alone did as
well or better in 1 of the other nineteen
panels. Missing it does not prove that there is no relation. It says only that in
this picture you could not tell it from chance.

A line-up judges only the plot you give it. It would not have caught
<a href="#fig-picked" class="quarto-xref">Figure 1</a>, unless every decoy had been allowed to choose its own cut-off.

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

All this took the folder to be right. Yet our file arrived with the diagnosis
[reversed](/lectures/biostatistics/independence/). A chart drawn from it could follow every rule and still
call the sick healthy. Researchers call such a chart a **mirage**: it reads as
plausible, and a closer look at the chart, the data or the analysis casts serious
doubt on it.[^9] No rule about axes catches that.

## Nobody meant any harm

Some figures are built to mislead. Most faults here need no such plan: a search
for a signal, a program's default or the best of twenty charts is enough. Intent matters for what we think of
the author. It changes nothing for the reader, who is misled either way. So ask
these of every figure, your own first.

1.  Who chose the cut-offs, bins and limits, before or after seeing the data?
2.  Do other reasonable choices tell the same story?
3.  Can I see the data uncut?
4.  What difference would matter, and is it drawn at that size?
5.  How many charts were looked at before this one?
6.  Could somebody new pick it out of a line-up?
7.  Has anyone checked where the data came from?

## What goes back to the editor

The honest figure needs no cut-off. Every patient gets a dot, at the top with
disease and at the bottom without. Through them runs a
smooth curve for the share with disease at each level of cholesterol.

<figure id="fig-honest">
<img src="figures/fig-honest-1.svg" alt="Under the title Cholesterol alone says little about who had heart disease, two rows of dots at 0 and 100 percent cover much the same range of cholesterol. A curve rises gently from under 40 percent on the left towards 70 percent on the far right, inside a band that widens greatly where patients are few." loading="lazy">
<figcaption>Figure 10: One dot for each of 302 heart clinic patients. The band holds the plausible values of the curve.</figcaption>
</figure>

The curve in <a href="#fig-honest" class="quarto-xref">Figure 10</a> rises from 42% at 200 to
50% at 300. The band is wide enough to hold a flat line, so
these data cannot tell a gentle rise from none. That is no proof that cholesterol
does not matter, and no curve from this folder could show what causes what.

The curve is a choice too: it can only rise or fall, so it would smooth over a
real step.

{{% lectures/deeper %}}
What the curve is, and what it assumes
<!--slot-->

The curve is a **logistic regression**, the same kind of model as in
[Predicting Yes or No](/lectures/biostatistics/glm/). It turns cholesterol into a
chance of disease that always stays between 0 and 100%.

It assumes that each extra mg/dL multiplies the odds of disease by the same
factor. The odds are the chance of having it divided by the chance of not having
it. So the curve can bend gently but never turn back.

The band is the 95% confidence interval, worked out on the scale of those odds and
turned back into percentages. It holds the plausible values at each level of
cholesterol taken one at a time. It is widest where patients are few.

In the article we would say that the curve cannot show a step, and add the
histograms and the cut-off figure as a supplement, for anyone who wants to check.

{{% /lectures/deeper %}}

The doctor looks at the two rows of dots for a long time. "Less exciting."

"Yes."

"I believe it."

The figure is honest, for a colleague. A patient waiting at the desk has been
looking at it upside down, and then the right way up. "My cholesterol is on there
somewhere," the patient says. "So what is my risk?"

Reading it off the curve would be a mistake: everybody on it had been sent for a
heart examination. What this person needs is the subject of [A Figure for the Patient](/lectures/data-visualization/audience/).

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
