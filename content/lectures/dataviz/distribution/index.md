---
title: Nobody Lives in the Bar
description: >-
  Two bars say that exercise moves the ECG further in patients with heart
  disease. The doctor asks where the patients are. We put them back, one kind of
  plot at a time, and see what each of those hides as well.
date: 2026-12-26T00:00:00.000Z
weight: 30
tags:
  - data-visualization
  - r
  - distributions
params:
  kind: lecture
---


The next figure in the editor's pile is easy to read. It has one question, two bars
and a clear answer. You are about to tick it off when the doctor reads over your
shoulder.

The bars show a column called `oldpeak`. During an exercise test an ECG traces the
heart, and one stretch of each beat, the ST segment, may sink below where it lay at
rest. `oldpeak` is how far it sank, in millimetres. A 0 means it did not, and a deeper
drop is a classic warning that part of the heart muscle is short of blood.

## Two bars give two numbers

We read the same folder as before: heart patients at the Cleveland Clinic, in the
1980s.[^1] You can [download the file](/lectures/data/heart.csv). We drop the row
that appears twice and put right the
[label that was turned around](/lectures/biostatistics/independence/).

The bars are the mean of each group.

<figure id="fig-bar">
<img src="figures/fig-bar-1.svg" alt="Two bars. The bar for patients without heart disease reaches about 0.6 mm, the bar for patients with disease about 1.6 mm. There is nothing else in the picture." loading="lazy">
<figcaption>Figure 1: The figure as it came back: mean ST depression in exercise, without and with heart disease, in 302 patients.</figcaption>
</figure>

Nothing in <a href="#fig-bar" class="quarto-xref">Figure 1</a> is wrong. The means are 0.59 and
1.59 mm, the axis starts at zero, and the
[trick with the cut off bar](/lectures/artificial-intelligence/visualization/#the-bar-that-towers)
is nowhere in sight.

The doctor looks at it for a moment. "And where are the patients?"

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the statistics course
heart$disease <- heart$target == 0
heart$group <- factor(heart$disease,
                      labels = c("No disease", "Disease"))
table(heart$group)
```

    No disease    Disease 
           164        138 

``` r
means <- aggregate(oldpeak ~ group, heart, mean)
means
```

           group   oldpeak
    1 No disease 0.5865854
    2    Disease 1.5855072

``` r
library(ggplot2)
ggplot(means, aes(group, oldpeak)) +
  geom_col(width = 0.6) +
  labs(x = NULL, y = "Mean ST depression (mm)")
```

{{% /lectures/code %}}

## The bar says less, and suggests more

A bar of means keeps one number for each group. It does not say how many patients
there were, how far apart they lay or what shape they made. Very different sets of
values can give the same two bars. In a review of 703 research articles from leading
physiology journals, 85.6% had at least one bar graph, and only 13.4% had a
scatter of the single values.[^2] The groups behind those bars were often
tiny: in the median paper the smallest had four observations.

A bar also adds something that is not in the data. It looks like a container. In a
series of experiments, people saw a bar that showed a mean and judged how likely it
was that some value belonged to the data behind it.[^3] Values inside the bar
seemed likelier than values just as far from the mean on the other side of its end. In
the first experiment, with error bars drawn, students gave a point inside the bar 5.0
on a nine point scale, and other students gave the matching point above the bar 3.0.
The bias is not in everybody. When people were asked to rate both points, 73% called
them equally likely, and the rest still leaned to the point inside. These were
students, ferry passengers and online volunteers, not cardiologists.

And the bar covers the wrong stretch of the axis, as a primer written after a review
of blood vessel journals points out.[^4] It paints everything from zero up to
the mean, whether anybody is there or not, and then it stops.

85 of our patients lie higher than the taller bar, one of
them at 6.2 mm. The picture does not reach them.

You might hope that this is a solved problem. An automated screening of 227,998 open
access papers from 23 fields found that in 2020, bars of continuous data appeared in
4% to 58% of papers, depending on the field, although some fields had
improved.[^5]

All of this concerns bars that stand for a middle. A bar for a **count** or a **share**
is fine, because the bar is the number. "How many patients have no drop at all" is a
good question for a bar.

{{% lectures/code %}}

``` r
top <- max(means$oldpeak)
sum(heart$oldpeak > top)
```

    [1] 85

``` r
max(heart$oldpeak)
```

    [1] 6.2

{{% /lectures/code %}}

## The quick repair goes below zero

The doctor wants to see how far the patients spread. You know a fix: draw a line one
standard deviation each way from the top of each bar. The standard deviation measures
how far patients tend to lie from their mean.

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="The same two bars with a vertical line on each. The line on the bar for patients without disease reaches below zero, to about minus 0.2 mm. A dashed line marks zero." loading="lazy">
<figcaption>Figure 2: The quick repair: mean ST depression, with a line from one standard deviation below the mean to one above.</figcaption>
</figure>

In <a href="#fig-spread" class="quarto-xref">Figure 2</a> the line for patients without disease runs down to
-0.20 mm. This column has no negative
values, and cannot have any. The arithmetic is right and the picture is nonsense.

The reason is in the table. Without disease the mean is
0.59 but the median, the middle patient, is
0.2, and 73 of the 164 patients sit at
exactly 0. A mean and a standard deviation describe a symmetrical heap well. This is
a pile against a wall. The authors of the physiology review argue that a mean with
such a line often leads readers to assume a symmetrical heap with no strays.

Which lines a figure should carry, and what each one means, is the next chapter. No
line will rescue this figure. We have to stop summing up and show.

{{% lectures/code %}}

``` r
stats <- do.call(rbind, lapply(split(heart$oldpeak, heart$group),
  function(x) data.frame(n = length(x), mean = mean(x),
    sd = sd(x), median = median(x), zero = sum(x == 0))))
round(stats, 2)
```

                 n mean   sd median zero
    No disease 164 0.59 0.78    0.2   73
    Disease    138 1.59 1.30    1.4   25

``` r
stats$group <- factor(rownames(stats), levels(heart$group))
ggplot(stats, aes(group, mean)) +
  geom_col(width = 0.6) +
  geom_linerange(aes(ymin = mean - sd, ymax = mean + sd),
                 linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = 2) +
  labs(x = NULL, y = "ST depression (mm)")
```

{{% /lectures/code %}}

## A dot for every patient

The simplest honest figure draws each patient once. Dots with the same value would
print on top of each other, so we **jitter** them, which means we scatter them a
little.

<figure id="fig-dots">
<img src="figures/fig-dots-1.svg" alt="Two horizontal bands of dots. Without disease most dots crowd at the far left, at zero and just above, and a few reach 4 mm. With disease the dots spread from zero to about 6 mm, again with a dense clump at zero." loading="lazy">
<figcaption>Figure 3: ST depression in exercise, one dot for each of 302 patients, scattered up and down within their group.</figcaption>
</figure>

Note `width = 0`. Jitter may move a dot across its group, never along the thing we
measured. Left to itself, `geom_jitter()` moves both, and some patients would again
drop below zero.

<a href="#fig-dots" class="quarto-xref">Figure 3</a> shows every patient, the two who go furthest, and that the groups share most
of the scale. It misleads where it is crowded. At zero, 73 patients
without disease share one narrow column. You can see that there are many. You cannot
see whether there are 40 or 80. Transparency helps a little, and printing the count
helps more.

{{% lectures/code %}}

``` r
set.seed(3) # the same scatter every time
two <- c("#0f7981", "#8a4b00")
dots <- ggplot(heart, aes(oldpeak, group, colour = group)) +
  scale_colour_manual(values = two, guide = "none") +
  scale_y_discrete(limits = rev) +
  labs(x = "ST depression (mm)", y = NULL)
dots + geom_jitter(width = 0, height = 0.25, alpha = 0.5)
```

{{% /lectures/code %}}

## Bins decide what a histogram shows

A histogram cuts the scale into **bins** and draws the number of patients in each.
Nothing overlaps. But you choose the width of a bin, and the choice is not innocent.
Here are the same patients with bins of 1 mm and of 0.1 mm, the step in which the
values were written down.

<figure id="fig-hist">
<img src="figures/fig-hist-1.svg" alt="Four histograms. With bins of 1 mm, both groups fall off step by step from a tall first bar, gently among patients with disease. With bins of 0.1 mm, both show a tall spike at exactly zero, and patients with disease show a second heap around 1 to 1.4 mm. The narrow bars have a comb shape, with even tenths taller than odd ones." loading="lazy">
<figcaption>Figure 4: The same ST depression values in bins of 1 mm (top) and of 0.1 mm (bottom), for patients without and with heart disease.</figcaption>
</figure>

In the top row of <a href="#fig-hist" class="quarto-xref">Figure 4</a> the patients with disease look like a gentle slope
downhill. In the bottom row there are two heaps: 25 patients whose
trace did not move, then few, then many around 1 to 1.4 mm. The wide bins added the
zeros to their neighbours and poured the two heaps into one.

The narrow bins show something else. The bars make a comb.

Apart from the zeros, 164 values end in an even digit and
40 in an odd one. Hearts do not prefer 0.2 to 0.3. Probably
somebody who read the trace did, as
[somebody who read the blood pressures](/lectures/artificial-intelligence/visualization/#a-picture-finds-what-no-table-showed)
preferred round numbers.

So try several widths before you pick one, start narrow, and write the width in the
caption. When many values are exactly zero, give zero a bar of its own.

{{% lectures/code %}}

``` r
wide <- transform(heart, bins = "Bins of 1 mm")
narrow <- transform(heart, bins = "Bins of 0.1 mm")
binned <- function(d, width) {
  geom_histogram(data = d, colour = NA,
                 breaks = seq(-0.05, 6.95, width))
}
ggplot(mapping = aes(oldpeak)) +
  binned(wide, 1) +
  binned(narrow, 0.1) +
  facet_grid(factor(bins, c("Bins of 1 mm", "Bins of 0.1 mm")) ~
               group, scales = "free_y") +
  labs(x = "ST depression (mm)", y = "Patients")
```

``` r
tenth <- round(10 * heart$oldpeak[heart$oldpeak > 0])
table(last_digit = ifelse(tenth %% 2 == 0, "even", "odd"))
```

    last_digit
    even  odd 
     164   40 

{{% /lectures/code %}}

## A box plot keeps five numbers

A box plot draws a line at the median and a box around the middle half of the
patients. A whisker runs out to the furthest patient within one and a half box
lengths, and anybody beyond gets a dot of their own.

<figure id="fig-box">
<img src="figures/fig-box-1.svg" alt="Two horizontal box plots. Without disease the box runs from 0 to about 1 mm with the median line close to its left end, and no whisker on the left. With disease the box runs from 0.6 to 2.5 mm with the median at 1.4, and whiskers from 0 to about 4.4. A few single dots lie to the right of both." loading="lazy">
<figcaption>Figure 5: Box plots of ST depression: median, middle half of the patients, whiskers, and single patients far out.</figcaption>
</figure>

<a href="#fig-box" class="quarto-xref">Figure 5</a> is compact and compares groups at a glance, and you can stack a dozen of them.
It shows that the middle half of the sick lies further out, and that the groups
overlap.

It cannot show the pile. Without disease the box starts at zero and has no left
whisker. It would start there if a quarter of the group sat at zero. In fact
45 in 100 do. Among patients with disease the
box runs smoothly across the two heaps, and 25 zeros are folded into an
ordinary whisker. This is not bad luck with our folder. Two researchers built six sets
of numbers that look quite different and give exactly the same box plot.[^6]

{{% lectures/code %}}

``` r
dots + geom_boxplot(width = 0.5)
```

{{% /lectures/code %}}

## A violin smooths, even past zero

A violin plot replaces the box with a curve. Think of each patient as a small mound of
sand; the outline of all the sand together is the **density**, mirrored to make the
violin. Where it is fat, patients are frequent.

<figure id="fig-violin">
<img src="figures/fig-violin-1.svg" alt="Two violin shapes of equal greatest width. The one for patients without disease has a large bulge at zero and a small one near 1.4 mm. The one for patients with disease is broad, with a slight bulge at zero and the widest part near 1.2 mm. Both reach left of the zero line, where no value can be." loading="lazy">
<figcaption>Figure 6: Violin plots of ST depression, drawn without cutting the curves at the smallest and largest value. The dashed line is zero.</figcaption>
</figure>

<a href="#fig-violin" class="quarto-xref">Figure 6</a> brings back some of the shape that the box hid: among patients with disease
the curve swells near zero and again near 1.2 mm, gently. Then look left of the dashed line.
A mound of sand under a patient at zero spills both ways.

About 25% of the curve for patients without
disease lies below zero, where nobody can be. Left to its defaults, `geom_violin()`
cuts each curve at the smallest and largest value. That hides the spill but does not
give the sand back. The option `bounds = c(0, Inf)` folds it back above zero.

The width of the mounds is a choice too, like the width of a bin. Wider mounds would
melt the two heaps together. And a smooth outline looks equally sure of itself whether it rests
on a thousand patients or on ten.

{{% lectures/code %}}

``` r
dots + geom_violin(trim = FALSE, scale = "width") +
  geom_vline(xintercept = 0, linetype = 2)
```

``` r
spill <- function(x) {
  round(100 * mean(pnorm(0, mean = x, sd = bw.nrd0(x))))
}
sapply(split(heart$oldpeak, heart$group), spill)
```

    No disease    Disease 
            25         12 

{{% /lectures/code %}}

## Cloud, rain and box together

Each plot so far has a blind spot that another one covers. A **raincloud plot** puts
three views together: half a violin (the cloud), every patient (the rain) and a slim
box.[^7] Software packages exist, but three layers of ggplot2 are enough.

For the cloud we ask R for the density and fold the part below zero back, by adding a
mirror image of the values.

Then we stack the layers, one panel for each group. The cloud stands on zero height,
and the box and the rain hang below it.

<figure id="fig-rain">
<img src="figures/fig-rain-1.svg" alt="Two panels. In each, a filled curve above, a slim box plot under it and a band of dots at the bottom. The curve for patients without disease is a tall sharp peak at zero with a long low tail. The curve for patients with disease is much lower, highest at zero, with a shoulder near 1.2 mm." loading="lazy">
<figcaption>Figure 7: Raincloud plot of ST depression: a density curve folded at zero, a box plot, and one jittered dot for each of 302 patients.</figcaption>
</figure>

The box draws no dots of its own, because the rain already shows everybody. In
<a href="#fig-rain" class="quarto-xref">Figure 7</a> you get the shape from the cloud, the median from the box, and the pile and
the strays from the rain.

It is still not the whole truth. The cloud smooths, the rain overlaps, and three layers
need a caption that names them. The paper we took the idea from is a tutorial. It did
not test whether readers understand rainclouds better, and its authors say that they
may not suit data with a great many repeated measurements.

{{% lectures/code %}}

``` r
cloud <- function(g) {
  x <- heart$oldpeak[heart$group == g]
  d <- density(c(x, -x), bw = bw.nrd0(x),
               from = 0, to = max(x))
  data.frame(group = factor(g, levels(heart$group)), x = d$x,
             height = 1.2 * d$y) # doubled for the fold, then 0.6
}
clouds <- rbind(cloud("No disease"), cloud("Disease"))
```

``` r
set.seed(3)
rain <- ggplot(heart, aes(oldpeak, colour = group)) +
  geom_ribbon(data = clouds, aes(x, ymin = 0, ymax = height),
              inherit.aes = FALSE, fill = "grey80") +
  geom_boxplot(aes(y = -0.1), width = 0.12,
               outlier.shape = NA) +
  facet_wrap(~group, ncol = 1) +
  scale_colour_manual(values = two, guide = "none") +
  labs(x = "ST depression (mm)", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
rain + geom_point(aes(y = -0.33), size = 1.2, alpha = 0.5,
    position = position_jitter(width = 0, height = 0.1))
```

{{% /lectures/code %}}

## Eight patients cannot fill a violin

We have more than a hundred patients in each group. Many studies have far fewer. So
let us draw eight patients at random from each group, four times over, and give them
the full treatment.

<figure id="fig-eight">
<img src="figures/fig-eight-1.svg" alt="Four panels, each with two groups of eight dots behind a violin and a box. The shapes differ from panel to panel: bulges, waists and box widths change, and the gap between the groups looks large in some draws and smaller in others." loading="lazy">
<figcaption>Figure 8: Four random draws of eight patients per group from the same 302, each shown as violin, box plot and dots.</figcaption>
</figure>

Every panel of <a href="#fig-eight" class="quarto-xref">Figure 8</a> comes from the same folder, and each tells its own story,
with smooth confident outlines. The bulges are not features of heart patients. They
are features of which eight we happened to get. How far can the middle of eight
wander?

In a thousand draws the median of eight patients without disease ran from
0 to 1.55 mm, and with disease from 0 to
3.4 mm. A box drawn around such a median pretends to know too much, and a
violin pretends to know more.

For very small groups, the primer on blood vessel journals advises showing the dots
with a line at the median, and adding a box or violin only when there are enough values
to sum up. Its simulated examples make the point about shape: it was plain with 100
values, harder to make out with 20 and impossible with 5. The authors also say that
there is no clear rule for how large is large enough.

{{% lectures/code %}}

``` r
set.seed(5)
draws <- do.call(rbind, lapply(1:4, function(i) {
  rows <- sapply(split(seq_len(nrow(heart)), heart$group),
                 sample, size = 8)
  data.frame(heart[rows, c("oldpeak", "group")],
             draw = paste("Draw", i))
}))
ggplot(draws, aes(oldpeak, group, colour = group)) +
  geom_violin(fill = "grey90") +
  geom_boxplot(width = 0.2, outlier.shape = NA) +
  geom_point(size = 1.8) +
  facet_wrap(~draw) +
  scale_colour_manual(values = two, guide = "none") +
  scale_y_discrete(limits = rev) +
  labs(x = "ST depression (mm)", y = NULL)
```

``` r
set.seed(5)
sapply(split(heart$oldpeak, heart$group), function(x)
  range(replicate(1000, median(sample(x, 8)))))
```

         No disease Disease
    [1,]       0.00     0.0
    [2,]       1.55     3.4

{{% /lectures/code %}}

## Choose by how many and by what you ask

So there is no best plot. There are two questions to ask before choosing one. The first
is how many patients are in each group.

<div class="table-scroll">

| Patients per group | Draw                                 |
|:-------------------|:-------------------------------------|
| up to about 15     | every dot, with a line at the median |
| some dozens        | dots with a box over them            |
| hundreds or more   | box, violin, raincloud or histogram  |

</div>

The second is what the reader wants to know.

<div class="table-scroll">

| The reader asks                   | Draw                                   |
|:----------------------------------|:---------------------------------------|
| What shape do the values make?    | histogram, at more than one width      |
| Do the groups differ?             | dots, boxes or rainclouds on one scale |
| How many have exactly this value? | a count, in words or as a bar          |

</div>

The borders in the first table are rules of thumb, ours, in the spirit of that advice.
No experiment that we have read fixes them.

## The figure that goes back

We have 164 and 138 patients, the reader asks whether the groups
differ, and the zeros matter. A raincloud fits, with one change. Jitter hid how many
dots sit at zero, so we stack equal values instead: 25 to a column, with more columns
beside it where needed. Now the size of a stack shows how many patients share a value.

<figure id="fig-final">
<img src="figures/fig-final-1.svg" alt="Under the title, two rainclouds. Without heart disease, a tall, three column block of dots at zero, short stacks up to about 2 mm, a sharp cloud peak at zero and a box from 0 to about 1 mm. With heart disease, one column at zero, stacks spread as far as 4 mm, a box from 0.6 to 2.5 mm and single dots out to about 6 mm. The two groups overlap over most of the scale." loading="lazy">
<figcaption>Figure 9: ST depression in exercise in 302 patients examined at the Cleveland Clinic. Cloud: density, folded at zero. Box: median and middle half. Each dot is one patient; equal values are stacked downward, 25 to a column.</figcaption>
</figure>

The title says what the picture shows, and the labels say how many patients it rests
on. Here is what we can now say, which the two bars could not.

Half of the patients without heart disease had a drop of 0.2 mm or
less, and 73 of the 164 had none. Half of those with disease
had a drop of 1.4 mm or more, yet 25 of the
138 had none at all. And 25
patients without disease went deeper than 1.4 mm, the middle of the sick. Where
only the counts matter, a small bar or a sentence will do.

The doctor studies the new figure for longer than the old one. "So the sick sink
further. They also overlap. There is about a millimetre between the means. How sure
are you of that millimetre? If we had examined another three hundred people, would it
still be there?"

The dots cannot answer that. They show how patients differ, not how much a mean or a
difference might change. That calls for a different kind of line, and there are
several that look alike. The next chapter is
[Which Error Bar?](/lectures/dataviz/uncertainty/).

{{% lectures/code %}}

``` r
k <- ave(heart$oldpeak, heart$group, heart$oldpeak,
         FUN = seq_along) - 1 # 0, 1, 2 for equal values
heart$x_dot <- heart$oldpeak + 0.025 * (k %/% 25)
heart$y_dot <- -0.22 - 0.03 * (k %% 25)
heads <- paste0(rownames(stats), ": ", stats$n, " patients,\n",
  stats$zero, " at exactly 0, median ", stats$median, " mm")
names(heads) <- rownames(stats)
```

``` r
rain +
  geom_point(data = heart, aes(x_dot, y_dot), size = 0.55) +
  facet_wrap(~group, ncol = 1,
             labeller = as_labeller(heads)) +
  labs(title = paste("The trace sank further with heart",
                     "disease,\nbut the groups overlap"))
```

``` r
deep <- stats$median[2]
sum(heart$oldpeak[!heart$disease] > deep)
```

    [1] 25

{{% /lectures/code %}}

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: Weissgerber, T. L., Milic, N. M., Winham, S. J., & Garovic, V. D. (2015).
    Beyond bar and line graphs: time for a new data presentation paradigm. *PLOS
    Biology*, 13(4), e1002128. <https://doi.org/10.1371/journal.pbio.1002128>

[^3]: Newman, G. E., & Scholl, B. J. (2012). Bar graphs depicting averages are
    perceptually misinterpreted: the within-the-bar bias. *Psychonomic Bulletin &
    Review*, 19(4), 601--607. <https://doi.org/10.3758/s13423-012-0247-5>

[^4]: Weissgerber, T. L., Winham, S. J., Heinzen, E. P., and others (2019).
    Reveal, don't conceal: transforming data visualization to improve transparency.
    *Circulation*, 140(18), 1506--1518.
    <https://doi.org/10.1161/CIRCULATIONAHA.118.037777>

[^5]: Riedel, N., Schulz, R., Kazezian, V., & Weissgerber, T. (2022). Replacing bar
    graphs of continuous data with more informative graphics: are we making progress?
    *Clinical Science*, 136(15), 1139--1156. <https://doi.org/10.1042/CS20220287>

[^6]: Matejka, J., & Fitzmaurice, G. (2017). Same stats, different graphs:
    generating datasets with varied appearance and identical statistics through
    simulated annealing. *Proceedings of CHI 2017*, 1290--1294.
    <https://doi.org/10.1145/3025453.3025912>

[^7]: Allen, M., Poggiali, D., Whitaker, K., Marshall, T. R., van Langen, J., &
    Kievit, R. A. (2021). Raincloud plots: a multi-platform tool for robust data
    visualization (version 2). *Wellcome Open Research*, 4, 63.
    <https://doi.org/10.12688/wellcomeopenres.15191.2>
