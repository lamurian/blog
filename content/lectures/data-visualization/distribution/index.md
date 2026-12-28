---
title: Nobody Lives in the Bar
description: >-
  Two bars say that exercise moves the ECG further in patients with heart
  disease. The doctor asks where the patients are. We put them back, one kind of
  plot at a time, and see what each of those hides as well.
date: 2022-09-17T00:00:00.000Z
weight: 30
tags:
  - data-visualization
  - r
  - distributions
aliases:
  - /lectures/dataviz/distribution/
  - /lectures/dataviz/distribution/slide/
params:
  kind: lecture
---


"This one I can explain," says the doctor, and lays the next figure of the article on
your desk. It is about an exercise test, during which an ECG records the heart's
electrical signal, and the doctor reads such traces every week. "Watch this stretch of
each beat, the **ST segment**. If it sags below where it lay at rest, we worry that
part of the heart muscle is short of blood."

How far it sank, in millimetres, is the **ST depression**, and 0 means that it did not
sink. The figure has one question, two bars and a clear answer, and you read it in one
look. The figure is one of those that the journal
[sent back](/lectures/data-visualization/purpose/). Behind it are 302 people who came
to the Cleveland Clinic in the 1980s with a suspected heart problem.

## Two bars give two numbers

You can [download the file](/lectures/data/heart.csv).[^1] We have dropped its
repeated row and put right the
[reversed diagnosis](/lectures/biostatistics/independence/).

Each bar shows the **mean** of its group, the total shared out equally.

<figure id="fig-bar">
<img src="figures/fig-bar-1.svg" alt="Two bars. The bar for patients without heart disease reaches about 0.6 mm, the bar for patients with disease about 1.6 mm. There is nothing else in the picture." loading="lazy">
<figcaption>Figure 1: The figure as it came back, with two means and none of the 302 patients.</figcaption>
</figure>

Both bars are correct. The mean is 0.59 mm without
heart disease and 1.59 mm with it, and the axis
starts at zero, so
[no cut axis stretches the gap](/lectures/artificial-intelligence/visualization/#the-bar-that-towers).

The doctor taps the bars. "And where are the patients?"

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

A bar of means keeps one number for each group. It does not say how many patients there
were, how far apart they lay or what shape they made, and very different sets of values
can give the same two bars.

A bar also adds something that is not in the data. It looks like a glass filled up to
the mean, and what is in a glass seems to belong there. In experiments, people tended
to think a value inside the bar likelier than one just as far beyond its end.[^2]
Not everybody did, and those asked were not cardiologists.

The bar also paints the wrong stretch of the axis, as a primer written after a review
of blood vessel journals points out.[^3] It covers everything from zero up to
the mean, whether anybody is there or not.

Of our patients, 85 lie higher than the taller bar, one at
6.2 mm, where the picture does not reach.

All this concerns bars that stand for a middle. A bar for a **count** or a **share** is
fine, because the bar is the number.

{{% lectures/deeper %}}
What studies of bars and small groups found
<!--slot-->

In a review of 703 articles from leading physiology journals, 85.6% had at least one
bar graph, and only 13.4% had a scatter of the single values. The groups behind the
bars were often tiny: in the median paper the smallest had four observations. The
authors argue that a bar with an error line often leads readers to assume a
symmetrical heap of values with no strays.[^4]

The experiments on the bar as a container showed people a bar that stood for a mean,
and asked how likely it was that some value belonged to the data behind it. In the
first one, with error bars
drawn, students gave a point inside the bar 5.0 on a nine point scale, and other
students gave the matching point above the bar 3.0. When people were asked to rate
both points, 73% called them equally likely, and the rest still leaned to the point
inside. These were students, ferry passengers and online volunteers.

You might hope that bar graphs are a solved problem. An automated screening of 227,998
open access papers from 23 fields found that in 2020, bars of continuous data appeared
in 4% to 58% of papers, depending on the field, although some fields had
improved.[^5]

For very small groups, the primer on blood vessel journals advises showing the dots
with a line at the median, and adding a box or violin only when there are enough values
to sum up. It also drew simulated values to show when a shape can be seen. It was plain with 100 values, harder to make out with 20 and impossible
with 5.

{{% /lectures/deeper %}}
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

The doctor wants to see the spread. The usual fix is a line from the top of each bar,
one standard deviation up and one down. The **standard deviation** is a kind of typical
distance between a patient and the mean
([Meet the Patients](/lectures/biostatistics/intro/) builds it by hand).

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="The same two bars with a vertical line on each. The line on the bar for patients without disease reaches below zero, to about minus 0.2 mm. A dashed line marks zero." loading="lazy">
<figcaption>Figure 2: With the quick repair, the line for patients without disease runs below zero (dashed).</figcaption>
</figure>

In <a href="#fig-spread" class="quarto-xref">Figure 2</a> the line for patients without disease runs below zero. The mean is
0.59 mm and the standard deviation
0.78 mm, so one standard deviation down lands at about
−0.2 mm. The records hold no value under
zero, and cannot. The arithmetic is right and the picture makes no sense.

The reason shows in the **median**, the value of the patient in the middle once
everybody is lined up from smallest to largest. Without disease it is only
0.2 mm, far below the mean.

{{% lectures/keynumber %}}
73
<!--slot-->

of the 164 patients without heart disease have a value of exactly 0: their
trace did not sink at all.

{{% /lectures/keynumber %}}

A mean and a standard deviation describe a symmetrical heap well. These values are piled
against a wall at zero, and no line on top of a bar will show that. We have to show the
patients themselves.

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

The simplest honest figure draws each patient once. Equal values would print on top of
each other, so we **jitter** the dots, which means scattering them a little up and down.
We never move them sideways, because left to right is the measurement itself.

<figure id="fig-dots">
<img src="figures/fig-dots-1.svg" alt="Two horizontal bands of dots. Without disease most dots crowd at the far left, at zero and just above, and a few reach 4 mm. With disease the dots spread from zero to about 6 mm, again with a dense clump at zero." loading="lazy">
<figcaption>Figure 3: One dot for each of 302 patients. The groups share most of the scale.</figcaption>
</figure>

<a href="#fig-dots" class="quarto-xref">Figure 3</a> shows everybody, down to the two who go furthest. It misleads where it is
crowded. At zero, 73 patients without disease share one narrow column,
and although you can see that there are many, you cannot tell whether there are 40 or
80. See-through dots help a little, and printing the count helps more.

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

A **histogram** sorts the patients into trays by their value, then draws a bar as tall
as each tray is full. You choose how wide a tray, or **bin**, should be, and the choice
changes what you see. Here are bins of 1 mm and of 0.1 mm, the step in which the values
were written down.

<figure id="fig-hist">
<img src="figures/fig-hist-1.svg" alt="Four histograms. With bins of 1 mm, both groups fall off step by step from a tall first bar, gently among patients with disease. With bins of 0.1 mm, both show a tall spike at exactly zero, and patients with disease show a second heap around 1 to 1.4 mm. The narrow bars have a comb shape, with even tenths taller than odd ones." loading="lazy">
<figcaption>Figure 4: With disease, wide bins (top) hide a second heap that narrow bins (bottom) show.</figcaption>
</figure>

In the top row of <a href="#fig-hist" class="quarto-xref">Figure 4</a> the patients with disease look like a gentle slope
downhill. In the bottom row there are two heaps, 25 patients at zero,
then few, then many around 1 to 1.4 mm. The wide bins tipped the zeros in with their
neighbours and poured the two heaps into one.

The narrow bars also make a comb, and that says something about whoever read the
traces.

{{% lectures/deeper %}}
A comb in the narrow bins
<!--slot-->

Of the 204 values above zero, 164 end in an even
digit, as 1.2 does, and only 40 in an odd one. Hearts do not
prefer 0.2 to 0.3. Probably somebody who read the trace did, as
[somebody who read the blood pressures](/lectures/artificial-intelligence/visualization/#a-picture-finds-what-no-table-showed)
preferred round numbers.

{{% lectures/code %}}

``` r
tenth <- round(10 * heart$oldpeak[heart$oldpeak > 0])
table(last_digit = ifelse(tenth %% 2 == 0, "even", "odd"))
```

    last_digit
    even  odd 
     164   40 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So try several widths, start narrow, and write the width in the caption. When many
values are exactly zero, give zero a bar of its own.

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

{{% lectures/then %}}
A comb in the narrow bins
{{% /lectures/then %}}
{{% /lectures/code %}}

## A box plot keeps five numbers

Line up one group from smallest to largest, and cut the line into four equal parts. A
**box plot** draws the cuts. The box holds the middle half of the patients, with a line
at the median. A **whisker** runs from each end of the box to the furthest patient
within one and a half box lengths, and anybody beyond gets a dot.

<figure id="fig-box">
<img src="figures/fig-box-1.svg" alt="Two horizontal box plots. Without disease the box runs from 0 to about 1 mm with the median line close to its left end, and no whisker on the left. With disease the box runs from 0.6 to 2.5 mm with the median at 1.4, and whiskers from 0 to about 4.4. A few single dots lie to the right of both." loading="lazy">
<figcaption>Figure 5: Box plots keep the middle and the ends, not the pile at zero.</figcaption>
</figure>

<a href="#fig-box" class="quarto-xref">Figure 5</a> compares groups at a glance, and you can stack a dozen. It shows that the
middle half of those with disease lies further out, and that the groups overlap.

It cannot show the pile. A box starts at zero, with no left whisker, as soon as a
quarter of its group sits there. Without disease
45 in 100 do, and the picture cannot tell you.
With disease, 25 zeros vanish into an ordinary whisker. Other data can
hide just as much, since two researchers built six quite different sets of numbers with
exactly the same box plot.[^6]

{{% lectures/code %}}

``` r
dots + geom_boxplot(width = 0.5)
```

{{% /lectures/code %}}

## A violin smooths, even past zero

A **violin plot** replaces the box with a curve. Picture a small mound of sand poured
onto the value of each patient. The outline of all the sand together is the
[**density**](/lectures/statistics/distributions/), and the violin is that outline with
its mirror image. Where it is fat, patients are frequent.

<figure id="fig-violin">
<img src="figures/fig-violin-1.svg" alt="Two violin shapes of equal greatest width. The one for patients without disease has a large bulge at zero and a small one near 1.4 mm. The one for patients with disease is broad, with a slight bulge at zero and the widest part near 1.2 mm. Both reach left of the zero line, where no value can be." loading="lazy">
<figcaption>Figure 6: The curves, not cut off, run past zero (dashed), where nobody is.</figcaption>
</figure>

<a href="#fig-violin" class="quarto-xref">Figure 6</a> brings back some shape that the box hid. With disease, the curve swells
gently near zero and again near 1.2 mm. But a mound under a patient at zero spills both
ways. About 25% of the curve for patients without
disease lies left of the dashed line, below zero, where nobody can be.

The width of the mounds is a choice, like the width of a bin, and wider mounds would
melt the two heaps together. A smooth outline also looks equally sure of itself whether
it rests on a thousand patients or on ten.

{{% lectures/deeper %}}
Drawing software can push patients below zero
<!--slot-->

Two settings in the code of this chapter concern the floor at zero.

Jitter can shift a dot up and down, and also sideways. The code asks for `width = 0`,
which switches the sideways shift off. Left to itself, `geom_jitter()` shifts both ways,
and some patients would drop below zero.

Left to its defaults, `geom_violin()` cuts each curve at the smallest and the largest
value. That hides the spill but does not give the sand back. The option
`bounds = c(0, Inf)` folds it back above zero. <a href="#fig-violin" class="quarto-xref">Figure 6</a> was drawn with the cut
switched off, so that you can see the spill.

Each mound is a bell curve. For patients without disease its standard deviation is
0.25 mm, the width that R picks
by default. The share below zero adds up the part of every mound that lies there.

{{% /lectures/deeper %}}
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
three views together: half a violin (the cloud), every patient as a dot (the rain) and
a slim box.[^7] Our cloud is folded at zero, so that sand which would spill below is
tipped back above.

{{% lectures/deeper %}}
How the raincloud is built
<!--slot-->

In the file and the code, ST depression is the column `oldpeak`. For the cloud we ask
for the density of the values together with their mirror image below zero, keep the
part above zero and double it.

Then three layers of `ggplot2` are stacked, one panel for each group. The cloud stands
on a baseline, and the box and the rain hang below it. The box draws no dots of its
own, because the rain already shows everybody. Software packages for rainclouds exist,
but three layers are enough. The authors of the tutorial say that rainclouds may not
suit data with a great many repeated measurements.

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

{{% /lectures/code %}}
{{% /lectures/deeper %}}
<figure id="fig-rain">
<img src="figures/fig-rain-1.svg" alt="Two panels. In each, a filled curve above, a slim box plot under it and a band of dots at the bottom. The curve for patients without disease is a tall sharp peak at zero with a long low tail. The curve for patients with disease is much lower, highest at zero, with a shoulder near 1.2 mm." loading="lazy">
<figcaption>Figure 7: A curve, a box and one dot per patient, in three layers.</figcaption>
</figure>

In <a href="#fig-rain" class="quarto-xref">Figure 7</a> the shape comes from the cloud, the median from the box, and the pile and
the strays from the rain. Some faults remain, since the cloud smooths, the rain
overlaps and three layers need a caption that names them. The tutorial we took the idea
from did not test whether readers understand rainclouds better.

{{% lectures/code %}}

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

Many studies have far fewer patients than we do. Deal four hands from one deck of
cards, and the hands differ although the deck does not. So we draw eight patients at
random from each group, four times over.

<figure id="fig-eight">
<img src="figures/fig-eight-1.svg" alt="Four panels, each with two groups of eight dots behind a violin and a box. The shapes differ from panel to panel: bulges, waists and box widths change, and the gap between the groups looks large in some draws and smaller in others." loading="lazy">
<figcaption>Figure 8: Eight patients per group drawn four times over, and the shapes change each time.</figcaption>
</figure>

Every panel of <a href="#fig-eight" class="quarto-xref">Figure 8</a> comes from the same folder, and each shows smooth, confident
outlines of its own. The bulges come from which eight patients we happened to draw and
tell us nothing about heart patients.

The median of eight moves a long way too. In a thousand draws, it ran from
0 to 1.55 mm without disease and from 0 to
3.4 mm with it. A box drawn around such a median pretends to know too much,
and a violin pretends to know more.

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

No plot is best for everything. The first thing that decides is how many patients are
in each group.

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

The borders in the first table are our own rules of thumb. No experiment that we have
read fixes them, and the primer on blood vessel journals says there is no clear rule.

## Where the patients are

The article's reader asks whether the groups differ, and the zeros matter. A raincloud
fits, with one change. Jitter hid how many dots sit at zero, so we stack equal values
instead, 25 to a column, and the size of a stack shows how many patients share a value.

<figure id="fig-final">
<img src="figures/fig-final-1.svg" alt="Under the title, two rainclouds. Without heart disease, a tall, three column block of dots at zero, short stacks up to about 2 mm, a sharp cloud peak at zero and a box from 0 to about 1 mm. With heart disease, one column at zero, stacks spread as far as 4 mm, a box from 0.6 to 2.5 mm and single dots out to about 6 mm. The two groups overlap over most of the scale." loading="lazy">
<figcaption>Figure 9: ST depression in 302 patients examined at the Cleveland Clinic. The cloud shows the density, folded at zero, and the box the median and middle half. One dot a patient, 25 to a column.</figcaption>
</figure>

The title of <a href="#fig-final" class="quarto-xref">Figure 9</a> says two things, and two bars could have shown only the first.
The doctor wants to know where the patients are, and now each of them can be found.

{{% lectures/walkthrough id="1" %}}
Did the trace sink further with heart disease?
<!--slot-->

1.  Compare the patients at zero: 73 of 164 without disease,
    25 of 138 with it.

    45 and 18 in 100

2.  Find the median, the line in each box, in the same order.

    0.2 mm and 1.4 mm

3.  Look for overlap: how many without disease went deeper than the middle patient with
    disease?

    25 of 164 patients

{{% lectures/result %}}

Typically it did, by the two medians, and yet the two groups still overlap.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The doctor runs a finger along the stack at zero and then along the dots further out.
With heart disease the trace typically sank
further, with a median of 1.4 mm against 0.2 mm. But
25 of the 164 patients without
disease went deeper than the middle patient with it, so one value from one trace does
not say who is sick.

{{% lectures/code %}}

``` r
k <- ave(heart$oldpeak, heart$group, heart$oldpeak,
         FUN = seq_along) - 1 # 0, 1, 2 for equal values
heart$x_dot <- heart$oldpeak + 0.035 * (k %/% 25)
heart$y_dot <- -0.22 - 0.03 * (k %% 25)
heads <- paste0(rownames(stats), ": ", stats$n, " patients,\n",
  stats$zero, " at exactly 0, median ", stats$median, " mm")
names(heads) <- rownames(stats)
```

``` r
rain +
  geom_point(data = heart, aes(x_dot, y_dot), size = 0.7, shape = 16) +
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

[^2]: Newman, G. E., & Scholl, B. J. (2012). Bar graphs depicting averages are
    perceptually misinterpreted: the within-the-bar bias. *Psychonomic Bulletin &
    Review*, 19(4), 601--607. <https://doi.org/10.3758/s13423-012-0247-5>

[^3]: Weissgerber, T. L., Winham, S. J., Heinzen, E. P., and others (2019).
    Reveal, don't conceal: transforming data visualization to improve transparency.
    *Circulation*, 140(18), 1506--1518.
    <https://doi.org/10.1161/CIRCULATIONAHA.118.037777>

[^4]: Weissgerber, T. L., Milic, N. M., Winham, S. J., & Garovic, V. D. (2015).
    Beyond bar and line graphs: time for a new data presentation paradigm. *PLOS
    Biology*, 13(4), e1002128. <https://doi.org/10.1371/journal.pbio.1002128>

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
