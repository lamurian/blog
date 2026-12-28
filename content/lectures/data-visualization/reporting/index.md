---
title: Show Your Work
description: >-
  The editor wants the data, the code and the missing patients. We count every
  row of the file, write a caption that stands alone, draw one figure twice to
  see that a script repeats itself, and hand in the first figure again.
date: 2022-10-22T00:00:00.000Z
weight: 80
tags:
  - data-visualization
  - r
  - reproducibility
aliases:
  - /lectures/dataviz/reporting/
  - /lectures/dataviz/reporting/slide/
params:
  kind: lecture
---


The stranger in the waiting room is not the only one who wants to check. The editor writes again, and
this time the letter starts kindly. "The figures are
clear now. Could you send us the data and the code, and tell us where the missing
patients are? The article says 303 in one place and 302 in another."

The doctor reads it twice. "Nobody is missing. I counted them." Then, after a
moment: "Which number did I count?"

A clear figure asks to be believed. This chapter is about the other half, letting a
reader check it.

## Which is it, 303 or 302?

The quick repair is to type 302 over every 303. The numbers would agree until
somebody typed the next one by hand, and we still could not say why there were two.
So we go back to the file of heart patients from the Cleveland Clinic, collected in
the 1980s.[^1]

A guest list with one name written twice has more lines than guests. Our file has
303 rows, and one man of 38 fills two of them, the same in every column.
The original data hold him once.

{{% lectures/keynumber %}}
302
<!--slot-->

patients stand behind the 303 rows of the file.

{{% /lectures/keynumber %}}

So the article should say 302 patients, and call 303 what it
is: rows.

{{% lectures/code %}}

``` r
rows <- read.csv("../../data/heart.csv")
heart <- unique(rows)
# the label is reversed, see the biostatistics course
heart$disease <- heart$target == 0
c(rows = nrow(rows), patients = nrow(heart))
```

        rows patients 
         303      302 

``` r
twice <- duplicated(rows) | duplicated(rows, fromLast = TRUE)
rows[twice, c("age", "sex", "trestbps", "chol", "ca", "thal")]
```

        age sex trestbps chol ca thal
    164  38   1      138  175  4    2
    165  38   1      138  175  4    2

{{% /lectures/code %}}

## Four vessels that nobody counted

The doctor wants one more figure. For each patient the file counts the major heart
vessels, 0 to 3, that showed up under fluoroscopy, a kind of moving X-ray. "Do more
vessels go with more disease?"

<figure id="fig-four">
<img src="figures/fig-four-1.svg" alt="A line with five points. The share with disease is 26 percent at 0 vessels, then 68, 82 and 85 percent at 1, 2 and 3, and falls to 25 percent at 4. The point at 4 rests on only four patients." loading="lazy">
<figcaption>Figure 1: A figure with a mistake in it: heart disease by number of vessels, every number taken at face value.</figcaption>
</figure>

<a href="#fig-four" class="quarto-xref">Figure 1</a> tells a fine story: the share with disease climbs from
26% to 85%, and then four
vessels protect you. You could write a paragraph about that.

Please do not. Where no result was recorded, the original file leaves the
cell empty, and this copy filled it with a 4. It is as if a clerk wrote 99 for an age
that nobody asked, and a computer took it for a very old patient. A second column,
the result of a heart scan, hides the same trap: there a 0 means "not recorded".

So first we say what is missing: the vessel count for 4
patients and the scan result for 2.

{{% lectures/takeaway %}}

A code for "missing" looks like any other number, until somebody says what it means.

{{% /lectures/takeaway %}}

Now the figure again, with those 4 set apart rather than
dropped. Each line is a **95% confidence interval**, the range of true shares that fit
the data reasonably well
([more about intervals](/lectures/biostatistics/data/)).

<figure id="fig-vessels">
<img src="figures/fig-vessels-1.svg" alt="Dots with horizontal intervals. The share rises from 26 percent with 0 vessels, 45 of 175 patients, to 68, 82 and 85 percent with 1, 2 and 3. Below a dashed line, the 4 patients with no number recorded, 1 of them with disease, have an interval from about 1 to 78 percent." loading="lazy">
<figcaption>Figure 2: Heart disease by number of vessels, in 302 patients, with 95% intervals. Those with no number are shown apart.</figcaption>
</figure>

In <a href="#fig-vessels" class="quarto-xref">Figure 2</a> the climb remains and the collapse has gone. The interval for the
patients without a number is so wide that it says almost nothing. We do not know why
those results are missing. If the reason has to do with being ill, leaving people out can tilt a result,
so we say how many.

{{% lectures/deeper %}}
Rows, patients and lines of three kinds
<!--slot-->

Count rows instead of patients and the vessel count is missing
5 times, not 4: the man with two rows is
one of the four.

The intervals in this chapter are the ones that R's `prop.test` gives for a single
share. They are called Wilson score intervals, here with a small widening called a
continuity correction. The interval for the gap between two shares, in the last
figure, comes from the same function. The 95% describes the method: over many
repeats of a study, about 95 in 100 intervals built this way would hold the true
value.

A caption has to name its lines, because a line through a dot may be a standard
deviation, a standard error or a confidence interval, and they differ greatly in
length. [Which Error Bar?](/lectures/data-visualization/uncertainty/) tells them apart.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ill <- tapply(heart$disease, heart$ca, sum)
total <- table(heart$ca)
vessels <- data.frame(ca = 0:4, ill = as.vector(ill),
                      total = as.vector(total))
vessels$percent <- 100 * vessels$ill / vessels$total
```

``` r
library(ggplot2)
ggplot(vessels, aes(ca, percent)) +
  geom_line(colour = "grey60") +
  geom_point(size = 3, colour = "#0f7981") +
  geom_text(aes(label = paste(ill, "of", total)),
            vjust = c(2, -1.1, -1.1, -1.1, 2)) +
  scale_x_continuous(expand = expansion(add = 0.4)) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Number of major vessels",
       y = "Heart disease (%)")
```

``` r
heart$vessels <- factor(heart$ca, levels = 0:4,
  labels = c("0", "1", "2", "3", "not recorded"))
heart$ca[heart$ca == 4] <- NA
heart$thal[heart$thal == 0] <- NA
complete <- complete.cases(heart[c("ca", "thal")])
c(no_ca = sum(is.na(heart$ca)), no_thal = sum(is.na(heart$thal)),
  lacking_either = sum(!complete), complete = sum(complete))
```

             no_ca        no_thal lacking_either       complete 
                 4              2              6            296 

``` r
share <- function(ill, total) {
  ci <- mapply(function(x, n) prop.test(x, n)$conf.int,
               ill, total)
  data.frame(ill, total, percent = 100 * ill / total,
             low = 100 * ci[1, ], high = 100 * ci[2, ])
}
ill <- as.vector(tapply(heart$disease, heart$vessels, sum))
shown <- share(ill, as.vector(table(heart$vessels)))
shown$vessels <- levels(heart$vessels)
```

``` r
shown$label <- paste0(shown$vessels, ": ", shown$ill, " of ",
                      shown$total)
shown$label <- factor(shown$label, levels = rev(shown$label))
ggplot(shown, aes(percent, label)) +
  geom_hline(yintercept = 1.5, linetype = 2, colour = "grey60") +
  geom_pointrange(aes(xmin = low, xmax = high,
                      shape = vessels == "not recorded"),
                  colour = "#0f7981", fill = "white",
                  size = 0.7, show.legend = FALSE) +
  scale_shape_manual(values = c(16, 21)) +
  scale_x_continuous(limits = c(0, 100)) +
  labs(x = "Patients with heart disease (%)",
       y = "Number of major vessels")
```

{{% /lectures/code %}}

## Draw where the patients went

The editor's question is about movement: how many came in, who left, and why. A
**flow chart** shows that with boxes and arrows, and is rarer than it should be. An
automated screen of 227,998 open-access biology and medical papers found flow charts
in fewer than 25% of them.[^2]

<figure id="fig-flow">
<img src="figures/fig-flow-1.svg" alt="Flow chart. 303 rows in the file lead down to 302 patients, after 1 repeated row, a man of 38, is taken off to the side. 302 patients, all in the main figure, lead down to 296 patients with both results, after 6 with a result not recorded, the vessel count for 4 and the scan for 2." loading="lazy">
<figcaption>Figure 3: Where the patients went, from 303 rows to 296 patients with both results.</figcaption>
</figure>

The second box of <a href="#fig-flow" class="quarto-xref">Figure 3</a> matters most. Chest pain in exercise and the diagnosis
are recorded for all 302, so our main figure loses nobody. Only work that
needs the vessel count and the scan is down to 296. One number for the
whole article would hide that.

{{% lectures/code %}}

``` r
boxes <- data.frame(
  x = c(0, 0, 0, 1.15, 1.15), y = c(2, 1, 0, 1.5, 0.5),
  label = c(
    paste(nrow(rows), "rows in the file"),
    paste0(nrow(heart), " patients\nall in the main figure"),
    paste0(sum(complete), " patients\nwith both results"),
    paste0(nrow(rows) - nrow(heart),
           " repeated row:\na man of 38"),
    paste0(sum(!complete), " not recorded:\nvessels for ",
           sum(is.na(heart$ca)), ",\nscan for ",
           sum(is.na(heart$thal)))))
```

``` r
tip <- arrow(length = unit(7, "pt"), type = "closed")
ggplot(boxes, aes(x, y)) +
  annotate("segment", x = 0, y = c(1.83, 0.76),
           yend = c(1.24, 0.24), arrow = tip) +
  annotate("segment", x = 0, xend = 0.82, y = c(1.5, 0.5),
           arrow = tip) +
  geom_label(aes(label = label),
             label.padding = unit(8, "pt")) +
  scale_x_continuous(limits = c(-0.55, 1.65)) +
  scale_y_continuous(limits = c(-0.25, 2.2)) +
  theme(axis.text = element_blank(),
        axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Say how the label was repaired

The editor did not ask about the label, which is why we have to tell. This copy calls
the sick healthy and the healthy sick. A repair should be declared, and checked as you
check any copy, against the original.
[The Label That Lied](/lectures/biostatistics/independence/) did so with the
[original file](/lectures/data/cleveland.csv).

All 302 patients are there, and after the repair the diagnosis agrees
for 302 of them. The original also holds a
woman of 60 with disease, and no pain in the exercise test, whom our copy lacks: the repeated row sits
in her place. Would she matter?

{{% lectures/walkthrough id="1" %}}
Would the missing patient change the answer?
<!--slot-->

1.  Among our patients without pain in exercise, count those with heart disease.

    62 of 203 = 30.5%

2.  Add her to them.

    63 of 204 = 30.9%

{{% lectures/result %}}

Both round to 31%, and the 77%
with pain does not move. Our answer stands, and we still report her.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
found <- do.call(paste, cleveland[key]) %in%
  do.call(paste, heart[key])
cleveland[!found, c("age", "sex", "exang", "num")]
```

        age sex exang num
    185  60   0     0   1

``` r
full <- tapply(cleveland$num > 0, cleveland$exang, mean)
round(100 * full)
```

     0  1 
    31 77 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/code %}}

``` r
cleveland <- read.csv("../../data/cleveland.csv")
key <- c("age", "sex", "trestbps", "chol", "thalach", "oldpeak")
matched <- merge(heart, cleveland, by = key,
                 suffixes = c("", "_uci"))
table(repaired = matched$disease, original = matched$num > 0)
```

            original
    repaired FALSE TRUE
       FALSE   164    0
       TRUE      0  138

{{% lectures/then %}}
Would the missing patient change the answer?
{{% /lectures/then %}}
{{% /lectures/code %}}

## A caption that stands alone

Figures travel to slides and meetings without their article. So cut out the figure and
its caption, and hand them to someone who has nothing else.

A guide to better figures says that captions are not optional: a caption explains how
to read the figure, adds what cannot be drawn, and thinks ahead to the questions that
people would ask.[^3] That is advice from experience, not a tested finding. "Chest
pain and heart disease" names a topic and nothing else. A reader wants to know what the
marks and lines are, who was counted and where, who was left out, and what not to
conclude. A long caption is cheaper than a reader who guesses.

{{% lectures/deeper %}}
The caption, built one question at a time
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| The reader asks | The caption adds |
|:---------------------|:-------------------------------------------------|
| What are the marks? | Points are the percentage of patients in whom heart disease was found, with and without chest pain in the exercise test. |
| What are the lines around them? | Lines are 95% confidence intervals of each percentage. |
| Who, how many and from where? | 302 patients examined for a suspected heart problem at the Cleveland Clinic in the 1980s. |
| Who is left out? | One repeated row of 303 was removed, and nobody for a missing value. This copy lacks one patient of the original. Its reversed diagnosis was repaired and checked. |
| What should I not conclude? | These are patients, not people in general, and two things found together need not be cause and effect. |

</div>
<!--slot-->
Five questions, and what each one adds.
{{% /lectures/table %}}

It is long, and most of it is one sentence a question. The details of the check can go
in the methods; the fact of the repair stays with the picture.

Nor should its numbers be typed by hand. Let the computer fill them in from the data,
or an article comes to say 303 on one page and 302 on another.

{{% /lectures/deeper %}}

## Say what you looked at and did not show

The [first chapter](/lectures/data-visualization/purpose/) dropped things from a figure, and said
that this is not hiding if the text says what else we looked at. Now we pay that debt.

{{% lectures/table %}}
<div class="table-scroll">

| We looked at | In the article |
|:-----------------------------------------|:-----------------------------|
| Pain in exercise and disease | the main figure |
| The same, women and men apart | a second figure |
| Kind of pain, heart rate, cholesterol, ST depression (a dip in the heart tracing) | redrawn |
| Other cut-offs and groupings | in the supplement |
| The simulated follow-up | every patient, labelled |
| Age with heart rate; vessels and scan | named; missing counted |

</div>
<!--slot-->
The list that goes into the article.
{{% /lectures/table %}}

The follow-up in that list is not real: we simulated later visits for 60 patients. One
more sentence has to go in, the least comfortable. We chose the main comparison after
looking at the data, so it describes these patients and tests no idea we had
beforehand. A reader who knows what we tried can judge how
much to
[trust the one we picked](/lectures/biostatistics/appraisal/#how-often-did-we-try).

## Show what went badly

Our article has no harms to report: nobody in the folder was treated, and the
simulated follow-up records nothing that went wrong. We will not invent side effects
in order to draw them. Your next study may have some, and they deserve figures as
much as the good news does.

{{% lectures/deeper %}}
If your study did harm, draw it
<!--slot-->

Harms from trials are often printed as long tables of counts. A consensus study looked
at 28 kinds of plot for them and recommended 10, with a decision tree that starts from
what was measured.[^4] For instance, it recommends a dot plot to put many
yes-or-no events side by side. For the time until one event, it recommends a
[Kaplan-Meier curve](/lectures/statistics/survival/), a stepped line that follows who is still free of the event, with
the numbers still at risk. We have no data on time to an event, so we draw none.

Know what kind of evidence this is. The group was mostly statisticians from UK trial
units, with two clinicians and a graphics designer. They voted. No patients took part,
and the authors say so. It is informed advice about what to try, not an experiment
showing that readers understand these plots better.

Our own troubles are not flattering either, from the repeated row to the absent
patient. They deserve the same openness, and all of them go into the article.

{{% /lectures/deeper %}}

## Send the script, not the picture

"The data and the code," says the editor. A finished picture is like a photograph of a
cake: it does not tell anybody how to bake it. The recipe is the **script**, a file of instructions that the computer follows
from the raw data to the finished figure.

Researchers have written down ten rules for work that others can repeat.[^5]
They are advice, not a study: record how every result was made, do not edit data by
hand, note program versions and random seeds, and share the scripts. For a figure, that means no value copied into a
spreadsheet and no label nudged into place by hand in a drawing program.

Does our script give the same picture twice? Do not assume it. We had it draw twice
and compared the files. We did the same with a plot that scatters its dots at random,
to stop patients from hiding behind each other.

Our figure, whose dots are placed by rule, gave the same file both times. The
scattered one did not, until it was given a **seed**, a starting number that makes the
random draws repeat. This shows that a script repeats itself on one computer, not that
the figure is right. What it rules out is a picture that nobody, not even its author,
can make again.

{{% lectures/deeper %}}
Fingerprints, versions and more than a picture
<!--slot-->

To compare two files, the code takes the **fingerprint** of each, a short code that
changes if any byte of the file changes. Two files with the same fingerprint are
taken to be the same.

A script can give another picture when the programs under it change, and another
computer with other fonts may draw it a hair differently. So note what you built it
with.

This chapter was built with R version 4.3.3 (2024-02-29) and ggplot2
4.0.5.

Readers can also be given more than a picture. One group built a free web tool for
interactive line graphs in small studies, where readers can look at individual
patterns of change.[^6] It is a tool and an argument for it, not a test of
whether readers understand more.

{{% lectures/code %}}

``` r
R.version.string
```

    [1] "R version 4.3.3 (2024-02-29)"

``` r
packageVersion("ggplot2")
```

    [1] '4.0.5'

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
now <- function() {
  heart <- unique(read.csv("../../data/heart.csv"))
  heart$disease <- heart$target == 0 # the label is reversed
  ill <- as.vector(tapply(heart$disease, heart$exang, sum))
  n <- as.vector(table(heart$exang))
  rows <- paste0(c("Without", "With"), " pain\n", ill, " of ", n)
  rows <- factor(c(rows, "Gap between\nthe two"),
                 c(rows, "Gap between\nthe two"))

  groups <- share(ill, n)
  groups$row <- rows[1:2] # with pain, the higher share, on top
  groups$panel <- "shares"
  test <- prop.test(rev(ill), rev(n))
  gap <- data.frame(row = rows[3], panel = "the gap",
                    percent = 100 * diff(ill / n),
                    low = 100 * test$conf.int[1],
                    high = 100 * test$conf.int[2])

  dots <- do.call(rbind, lapply(1:2, function(g) {
    i <- seq_len(n[g]) - 1
    k <- c(6, 3)[g] # rows of dots: about as wide either way
    data.frame(x = 100 * (i %/% k + 0.5) / ceiling(n[g] / k),
               y = g - 0.12 - 0.09 * (i %% k),
               found = i < ill[g], panel = "shares")
  }))
  gap$panel <- factor(gap$panel, c("shares", "the gap"))
  groups$panel <- factor(groups$panel, levels(gap$panel))
  dots$panel <- factor(dots$panel, levels(gap$panel))

  ggplot(groups, aes(percent, row)) +
    geom_pointrange(aes(xmin = low, xmax = high), size = 0.7,
      linewidth = 1, colour = "#0f7981",
      position = position_nudge(y = 0.12)) +
    geom_text(aes(label = paste0(round(percent), "%")),
              vjust = -0.6, fontface = "bold",
              position = position_nudge(y = 0.12)) +
    geom_point(aes(x, y, shape = found), data = dots,
               colour = "#0f7981", size = 1.3) +
    geom_pointrange(aes(xmin = low, xmax = high), data = gap,
      shape = 18, size = 1, linewidth = 1, colour = "#8a4b00") +
    geom_text(aes(label = paste(round(percent), "points")),
              data = gap, vjust = -1, colour = "#8a4b00") +
    scale_shape_manual(values = c(1, 16), guide = "none") +
    scale_x_continuous(limits = c(0, 100)) +
    scale_y_discrete(expand = expansion(add = c(0.75, 0.6))) +
    facet_grid(panel ~ ., scales = "free_y", space = "free_y") +
    labs(title = paste("Heart disease was more common\n",
                       "with chest pain in exercise", sep = ""),
         subtitle = "Among patients sent for a heart examination",
         x = "With heart disease (%), gap in points", y = NULL) +
    theme(plot.title.position = "plot",
          strip.text.y = element_blank(),
          panel.spacing.y = unit(1.5, "lines"))
}
```

``` r
same <- function(picture) {
  files <- c(tempfile(), tempfile())
  for (f in files)
    ggsave(f, picture, device = "svg", width = 7, height = 4.6)
  unname(tools::md5sum(files[1]) == tools::md5sum(files[2]))
}
scatter <- function(position) {
  ggplot(heart, aes(exang, chol)) +
    geom_point(position = position)
}
c(ours = same(now()),
  no_seed = same(scatter(position_jitter(width = 0.2))),
  seed = same(scatter(position_jitter(width = 0.2, seed = 1))))
```

       ours no_seed    seed 
       TRUE   FALSE    TRUE 

{{% lectures/then %}}
Fingerprints, versions and more than a picture
{{% /lectures/then %}}
{{% /lectures/code %}}

## Before you attach the data

We can attach ours: these records were published for research under the CC BY 4.0
licence, which lets anyone share and adapt them with credit. Most clinic data are not
like that. Before you share patient data, find out what the patients agreed to, what
your ethics committee approved and what the law where you work allows.

Taking the names off may not be enough. "The woman of 60 on the third floor" names
nobody, and may still point to one person. Six ordinary facts, such as age, sex and
cholesterol, were enough to find every one of our patients in the original file. That
was useful for us, and it is also a warning.

## The whole course on one page

The doctor wants one sheet to pin beside the slip of paper on the wall.

<div class="table-scroll">

| Chapter | Before a figure leaves your desk |
|:-----------------------------------|:-----------------------------------|
| [What Is This Figure For?](/lectures/data-visualization/purpose/) | A reader, one question, one sentence. |
| [What the Eye Does First](/lectures/data-visualization/perception/) | Common scale, sorted, labelled directly. |
| [Nobody Lives in the Bar](/lectures/data-visualization/distribution/) | Show the patients, not only their mean. |
| [Which Error Bar?](/lectures/data-visualization/uncertainty/) | Name the interval. Draw the difference. |
| [The Average Went Down](/lectures/data-visualization/change/) | Pairs as pairs. A change without a comparison is not an effect. |
| [True Numbers, False Picture](/lectures/data-visualization/distortion/) | Justify cut-offs and axes. Not the best of many tries. |
| [A Figure for the Patient](/lectures/data-visualization/audience/) | Readable without colour, or by ear. Says whom it is about. |
| [Show Your Work](/lectures/data-visualization/reporting/) | Caption stands alone. Who is left out. A script. |

</div>

## The first figure, once more

This is what we sent the first time, still speaking in the short codes of the file.

<figure id="fig-sent">
<img src="figures/fig-sent-1.svg" alt="Two panels of overlapping dots, for patients without and with heart disease. Position shows age and highest heart rate, four colours show the kind of chest pain, and circles or triangles show chest pain in exercise. Heart rate falls with age, one colour is more frequent among patients with disease, and so are the triangles; nothing says which of these is the point." loading="lazy">
<figcaption>Figure 4: The figure as we sent it. Age, highest heart rate, kind of chest pain, chest pain in exercise and heart disease in 302 patients.</figcaption>
</figure>

And this is what goes now.

<figure id="fig-final">
<img src="figures/fig-final-1.svg" alt="Dot chart titled Heart disease was more common with chest pain in exercise, among patients sent for a heart examination. On top, with pain, 77 percent, 76 of 99 patients, most of their small dots filled. Below, without pain, 31 percent, 62 of 203 patients, most of their dots open. The two intervals are far apart. A separate row gives the gap between the two, 46 points, with an interval from about 35 to 57." loading="lazy">
<figcaption>Figure 5: Heart disease by chest pain in the exercise test, in 302 patients examined for a suspected heart problem at the Cleveland Clinic in the 1980s (UCI Heart Disease). Small dots are patients, filled if disease was found; large points are percentages, the diamond is the gap between them, and lines are 95% confidence intervals. One repeated row of 303 was removed; nobody is left out for a missing value. This copy of the data lacks one patient of the original file, and its reversed diagnosis was repaired and checked against that file. The comparison was chosen after looking at the data. Pain and disease going together in patients does not show that one causes the other, and these shares are not anybody’s risk in the street.</figcaption>
</figure>

The message of <a href="#fig-final" class="quarto-xref">Figure 5</a> is the one from the
[first chapter](/lectures/data-visualization/purpose/). New since then: every patient is a dot,
filled or open, so it reads without colour. The gap between the two percentages has
its own row and interval, and the subtitle says who these people were.

{{% lectures/code %}}

``` r
ggplot(heart, aes(age, thalach, colour = factor(cp),
                  shape = factor(exang))) +
  geom_point(size = 2) +
  facet_wrap(~disease) +
  labs(colour = "cp", shape = "exang")
```

``` r
caption <- paste0(
  "Heart disease by chest pain in the exercise test, in ",
  nrow(heart), " patients examined for a suspected heart ",
  "problem at the Cleveland Clinic in the 1980s (UCI Heart ",
  "Disease). Small dots are patients, filled if disease was ",
  "found; large points are percentages, the diamond is the gap ",
  "between them, and lines are 95% confidence intervals. One ",
  "repeated row of ", nrow(rows), " was removed; nobody is left ",
  "out for a missing value. This copy of the data lacks one ",
  "patient of the original file, and its reversed diagnosis was ",
  "repaired and checked against that file. The comparison was ",
  "chosen after looking at the data. Pain and disease going ",
  "together in patients does not show that one causes the ",
  "other, and these shares are not anybody's risk in the street.")
```

``` r
now()
```

{{% /lectures/code %}}

## The letter goes out

You write the reply.

> Dear editor. The data and the code are attached. The file has 303 rows and
> 302 patients, because one is listed twice. For 6 of them
> we lack the vessel count or the scan result, which the main figure does not use. One
> patient of the original is not in our copy. The diagnosis column was reversed; we
> repaired and checked it. All figures are redrawn.

The doctor reads it, changes nothing, which is new, and signs. What the editor will
say, we do not know.

It started on [a first morning](/lectures/biostatistics/intro/), with a question about
what a typical patient looks like. Since then you have described these people,
compared them, caught a fault in their records, taught
[a machine](/lectures/artificial-intelligence/introduction/) to guess about them, and
learnt to show what you found so that somebody else can check it. The letter is in
the post. The folder is on your desk. All the chapters are on the
[lectures page](/lectures/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: Riedel, N., Schulz, R., Kazezian, V., & Weissgerber, T. (2022). Replacing
    bar graphs of continuous data with more informative graphics: are we making
    progress? *Clinical Science*, 136(15), 1139--1156.
    <https://doi.org/10.1042/cs20220287>. The papers came from 23 fields and were
    published from 2010 to 2020.

[^3]: Rougier, N. P., Droettboom, M., & Bourne, P. E. (2014). Ten simple rules
    for better figures. *PLOS Computational Biology*, 10(9), e1003833.
    <https://doi.org/10.1371/journal.pcbi.1003833>. Rule 4.

[^4]: Phillips, R., Cro, S., Wheeler, G., et al. (2022). Visualising harms in
    publications of randomised controlled trials: consensus and recommendations. *BMJ*,
    377, e068983. <https://doi.org/10.1136/bmj-2021-068983>

[^5]: Sandve, G. K., Nekrutenko, A., Taylor, J., & Hovig, E. (2013). Ten simple
    rules for reproducible computational research. *PLOS Computational Biology*, 9(10),
    e1003285. <https://doi.org/10.1371/journal.pcbi.1003285>

[^6]: Weissgerber, T. L., Garovic, V. D., Savic, M., Winham, S. J., & Milic,
    N. M. (2016). From static to interactive: transforming data visualization to
    improve transparency. *PLOS Biology*, 14(6), e1002484.
    <https://doi.org/10.1371/journal.pbio.1002484>
