---
title: Show Your Work
description: >-
  The editor wants the data, the code and the missing patients. We follow every
  row of the file, write a caption that stands alone, rebuild a figure twice to
  prove that a script can, and hand in the first figure again.
date: 2026-12-26T00:00:00.000Z
weight: 80
tags:
  - data-visualization
  - r
  - reproducibility
params:
  kind: lecture
---


The editor writes again, and this time the letter starts kindly. "The figures are
clear now. Could you send us the data and the code, and tell us where the missing
patients are? The article says 303 in one place and 302 in another."

The doctor reads it twice. "Nobody is missing. I counted them." Then, after a
moment: "Which number did I count?"

A clear figure asks to be believed. This chapter is about the other half, letting a
reader check it.

## Which is it, 303 or 302?

The quick repair is to search the article for 303 and type 302 over it. The numbers
would then agree, until somebody typed the next one by hand, and we still could not
say why there were two. So we go back to the file.[^1]

The file has 303 rows and 302 different ones. Here is the one
that is there twice.

A man of 38 is listed twice, the same in every column. The original data hold him
once. So 303 counts rows, 302 counts patients, and the article
should say patients. Where it mentions 303, it should say what they were.

{{% lectures/code %}}

``` r
rows <- read.csv("../../data/heart.csv")
heart <- unique(rows)
# the label is reversed, see the statistics course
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

While you are at it, the doctor wants one more figure. The column `ca` counts major
heart vessels, 0 to 3, picked out by fluoroscopy, a kind of moving X-ray. "Do more
vessels go with more disease?" It is a fair question, and the column is all numbers.

<figure id="fig-four">
<img src="figures/fig-four-1.svg" alt="A line with five points. The share with disease is 26 percent at 0 vessels, then 68, 82 and 85 percent at 1, 2 and 3, and falls to 25 percent at 4. The point at 4 rests on only four patients." loading="lazy">
<figcaption>Figure 1: A figure with a mistake in it: the share of patients with heart disease by the number in the column ca, taking every number at face value.</figcaption>
</figure>

<a href="#fig-four" class="quarto-xref">Figure 1</a> tells a fine story. The share climbs from 26%
to 85%, and then four vessels protect you: only
25%. You could write a paragraph about it.

Please do not. The original file has no 4. It leaves the cell empty, and this copy
filled the gap with a number. In the same way, a `thal` of 0 means that no result
was recorded. A computer cannot know that. It draws a 4 to the right of a 3, joins
them with a line and takes the average. So we say what is missing, before anything
else.

That leaves `ca` missing for 4 patients and `thal` for
2. Nobody lacks both, so 296 of
302 are complete on the two. (Count rows instead, and `ca` is missing five times: the man of 38 is one of
the four.)

Now the figure again. We could drop the 4. Better to show
them, set apart, so the reader knows that they exist.

<figure id="fig-vessels">
<img src="figures/fig-vessels-1.svg" alt="Dots with horizontal intervals. The share rises from 26 percent with 0 vessels, 45 of 175 patients, to 68, 82 and 85 percent with 1, 2 and 3. Below a dashed line, the 4 patients with no number recorded, 1 of them with disease, have an interval from about 1 to 78 percent." loading="lazy">
<figcaption>Figure 2: Share of patients with heart disease by the number of major vessels coloured, with 95% confidence intervals (Wilson, continuity corrected). 302 patients; for 4 the number was not recorded, and they are shown apart.</figcaption>
</figure>

In <a href="#fig-vessels" class="quarto-xref">Figure 2</a> the climb is still there, and the collapse has gone. The share for
the 4 patients without a number has an interval so wide that
it says almost nothing, which is correct. We do not know why their results are
missing.
If the reason has something to do with being ill, leaving people out can tilt a
result, so we say how many and for which column.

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
  labs(x = "Major vessels coloured (ca)",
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
       y = "Major vessels coloured")
```

{{% /lectures/code %}}

## Draw where the patients went

The editor's question is about movement: how many came in, who left, and why. A
paragraph can say it. A **flow chart** shows it, and is rarer than it should be. A
study that screened 227,998 open-access papers with an automated tool, from 23
biomedical and biological fields, published from 2010 to 2020, found flow charts in
fewer than 25% of them.[^2]

Ours has two steps, and we can draw it with boxes and arrows.

<figure id="fig-flow">
<img src="figures/fig-flow-1.svg" alt="Flow chart. 303 rows in the file lead down to 302 patients, after 1 repeated row, a man of 38, is taken off to the side. 302 patients, all in the main figure, lead down to 296 patients with ca and thal, after 6 whose values were not recorded, ca for 4 and thal for 2." loading="lazy">
<figcaption>Figure 3: Where the patients went. All 302 are in the figure of chest pain and disease; a figure that uses both ca and thal is down to 296.</figcaption>
</figure>

Read <a href="#fig-flow" class="quarto-xref">Figure 3</a> from the top. The second box matters most: chest pain in exercise and
the diagnosis are recorded for every one of the 302, so our main figure
loses nobody. The last box applies only to work that needs `ca` and `thal`. A single
number for the whole article would hide that.

{{% lectures/code %}}

``` r
boxes <- data.frame(
  x = c(0, 0, 0, 1.15, 1.15), y = c(2, 1, 0, 1.5, 0.5),
  label = c(
    paste(nrow(rows), "rows in the file"),
    paste0(nrow(heart), " patients\nall in the main figure"),
    paste0(sum(complete), " patients\nwith ca and thal"),
    paste0(nrow(rows) - nrow(heart),
           " repeated row:\na man of 38"),
    paste0(sum(!complete), " not recorded:\nca for ",
           sum(is.na(heart$ca)), ", thal for ",
           sum(is.na(heart$thal)))))
```

``` r
tip <- arrow(length = unit(7, "pt"), type = "closed")
ggplot(boxes, aes(x, y)) +
  annotate("segment", x = 0, y = c(1.83, 0.76),
           yend = c(1.24, 0.24), arrow = tip) +
  annotate("segment", x = 0, xend = 0.82, y = c(1.5, 0.5),
           arrow = tip) +
  geom_label(aes(label = label), size = 4.4,
             label.padding = unit(8, "pt")) +
  scale_x_continuous(limits = c(-0.55, 1.65)) +
  scale_y_continuous(limits = c(-0.25, 2.2)) +
  theme_void()
```

{{% /lectures/code %}}

## Say how the label was repaired

The editor did not ask about the label, which is why we have to tell. This copy of
the data codes disease backwards. A figure that rests on a repaired column should say
that it was repaired, and how anyone can tell that the repair is right.
[The Label That Lied](/lectures/biostatistics/independence/) proved it against the
[original file](/lectures/data/cleveland.csv), and the proof is short enough to run
again.

All 302 patients find their original, and
302 of them agree with its diagnosis. So
the sentence for the article is: "The diagnosis column of the copy we used is
reversed; we repaired it and checked every patient against the original file."

That check turns up one more patient to report. The original holds somebody whom our
copy lacks.

She is a woman of 60 with disease and without pain in the exercise test. The
repeated row stands where she should be. We cannot add her by wishing, but we can ask
whether it matters: from the original file, the shares are
77% with pain and 31% without,
the same as ours when rounded. We report her, and that.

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

## A caption that stands alone

Figures travel. They end up in a slide at a meeting, without the article around
them. So here is a test: cut out the figure and its caption, and hand them to someone
who has nothing else.

A guide to better figures puts it as a rule, that captions are not optional: the
caption explains how to read the figure and adds what cannot be drawn, and its author
has to think in advance of the questions people would ask.[^3] That is advice
from experience rather than a tested finding, and it gives us a method. Take a poor
caption, and answer the questions one at a time.

> Chest pain and heart disease.

It names the topic and nothing else. *What are the marks?*

> Points are the percentage of patients in whom heart disease was found, with and
> without chest pain in the exercise test.

*What are the lines around them?* A line without a name may be a standard deviation,
a standard error or a confidence interval, and they differ greatly in length.

> Lines are 95% confidence intervals of each percentage.

*Who, how many and from where?*

> 302 patients examined for a suspected heart problem at the Cleveland
> Clinic in the 1980s (UCI Heart Disease data).

*Who is left out?*

> One repeated row of 303 was removed. No patient is left out for a
> missing value. This copy of the data lacks one patient of the original file. Its
> reversed diagnosis column was repaired and checked against that file.

*What should the reader not conclude?*

> These are patients, not people in general, and an association is not a cause.

It is long, and most of it is one sentence per question. A long caption is cheaper
than a reader who guesses. The details of the check can go in the methods; the fact
of the repair stays with the picture.

Notice also that the numbers should not be typed. A caption written by hand is how an
article comes to say 303 on one page and 302 on another. R can
put the caption together from the data, and we will do that for the last figure.

## Say what you looked at and did not show

In the [first chapter](/lectures/dataviz/purpose/) we dropped columns from a figure,
and said that this is not hiding as long as the text says what else we looked at. Now
we pay that debt.

<div class="table-scroll">

| We looked at                            | In the article                 |
|:----------------------------------------|:-------------------------------|
| Disease by chest pain in exercise       | the main figure                |
| The same, for women and men apart       | a second figure                |
| Kind of pain, ST depression, heart rate | redrawn, one figure each       |
| Cholesterol                             | redrawn without a cut-off      |
| The cut-offs and bins we tried          | in the supplement              |
| The simulated follow-up                 | every patient, and labelled    |
| Age against highest heart rate          | named, not shown               |
| `ca` and `thal`                         | named, with the number missing |

</div>

One more sentence has to go in, and it is the least comfortable. We chose the
comparison for the main figure after looking at the data. That makes it a description of
these patients, not the test of an idea we had beforehand. A reader who knows how many
things we tried can judge how much to
[trust the one we picked](/lectures/biostatistics/appraisal/#how-often-did-we-try).

## Show what went badly

Our article has no harms to report. The folder holds one examination for each
patient, and nobody in it was treated. The follow-up has a programme, but it is
simulated and has no column for what went wrong. We will not invent side effects in
order to draw them.

Your next study may have them, and they deserve figures as much as the good news
does. Harms from trials are often printed as long tables of counts. A consensus study
looked at 28 kinds of plot for them and recommended 10, with a decision tree that
starts from what was measured.[^4] For instance, it recommends a dot plot to
put many yes-or-no events side by side, and a Kaplan-Meier curve with numbers still at
risk for the time until one event.

Know what kind of evidence this is. The group was mostly statisticians from UK trial
units, with two clinicians and a graphics designer. They voted. No patients took
part, and the authors say so. It is informed advice about what to try, not an
experiment showing that readers understand these plots better.

The same spirit applies to our own troubles. A repeated row, a number that means
"missing", a reversed label and an absent patient are not flattering. They are in the
flow chart, the caption and the methods.

## Send the script, not the picture

"The data and the code," says the editor. Ten rules for reproducible computing, which
are advice from researchers rather than a study, ask for a few plain habits: keep track of how every result was made, do not edit data by
hand, note the versions of your programs and the seeds of your random numbers, and
give access to the scripts.[^5]

For a figure that means one script that goes from the raw file to the finished
picture. No values copied into a spreadsheet, and no label nudged into place in a
drawing program. If a label is in the wrong place, change the code.

Here is ours. It reads the raw file, removes the repeated row, repairs the label and
draws. Each patient is a small dot, filled for disease.

Does it give the same picture twice? Do not assume it. Save it twice and compare the
two files by their fingerprint, a short code that changes if any byte changes. We try
it on our figure, and on one that scatters its dots at random, as we often do to keep
patients from hiding behind each other.

The dots of our figure are placed by rule, so it comes out the same. The scattered
one differs from itself until it is given a seed, a starting number that makes the
random draws repeat. Then note what you built it with.

This test shows that the script repeats itself on one computer. It does not show that
the figure is right, and another computer with other fonts may draw it a hair
differently. What it rules out is a picture that nobody, its author included, can make
again.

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

``` r
R.version.string
```

    [1] "R version 4.3.3 (2024-02-29)"

``` r
packageVersion("ggplot2")
```

    [1] '4.0.5'

{{% /lectures/code %}}

## Before you attach the data

We can attach ours. These records were published for research under the CC BY 4.0
licence, which lets anyone share and adapt them with credit. Most clinic data are
not like that. Before you share patient data, find out what the patients agreed to,
what your ethics committee approved and what the law where you work allows. Taking
the names off may not be enough. Our two files have no names, and six ordinary columns
(age, sex, trestbps, chol, thalach, oldpeak) were enough to find every one of our patients in
the original. That was useful for us, and it is also a warning.

Readers can also be given more than a picture. One group built a free web tool for
interactive line graphs in small studies, where readers can look at individual
patterns of change.[^6] It is a tool and an argument for it, not a test of
whether readers understand more.

## The whole course on one page

The doctor wants a checklist on one sheet, to pin beside the slip of paper that is
already on the wall.

<div class="table-scroll">

| Chapter | Before a figure leaves your desk |
|:-----------------------------------|:-----------------------------------|
| [What Is This Figure For?](/lectures/dataviz/purpose/) | Name the reader. One question, and its answer in a sentence. |
| [What the Eye Does First](/lectures/dataviz/perception/) | Position on a common scale, sorted, labelled directly. |
| [Nobody Lives in the Bar](/lectures/dataviz/distribution/) | Show the patients, not only their mean. |
| [Which Error Bar?](/lectures/dataviz/uncertainty/) | Name the interval. If the question is a difference, draw it. |
| [The Average Went Down](/lectures/dataviz/change/) | Draw pairs as pairs. A change without a comparison is not an effect. |
| [True Numbers, False Picture](/lectures/dataviz/distortion/) | Justify cut-offs and axes. Do not send the best of many tries. |
| [A Figure for the Patient](/lectures/dataviz/audience/) | Readable without colour, with alt text, honest about whom it applies to. |
| [Show Your Work](/lectures/dataviz/reporting/) | Caption stands alone. Say who is left out. A script rebuilds it. |

</div>

## The first figure, once more

This is what we sent the first time.

<figure id="fig-sent">
<img src="figures/fig-sent-1.svg" alt="Two panels of overlapping dots, for patients without and with heart disease. Position shows age and highest heart rate, four colours show the kind of chest pain, and circles or triangles show chest pain in exercise. Heart rate falls with age, one colour is more frequent among patients with disease, and so are the triangles; nothing says which of these is the point." loading="lazy">
<figcaption>Figure 4: The figure as we sent it. Age, highest heart rate, kind of chest pain (cp), chest pain in exercise (exang) and heart disease in 302 patients.</figcaption>
</figure>

And this is what goes now. The caption is put together by code.

<figure id="fig-final">
<img src="figures/fig-final-1.svg" alt="Dot chart titled Heart disease was more common with chest pain in exercise, among patients sent for a heart examination. On top, with pain, 77 percent, 76 of 99 patients, most of their small dots filled. Below, without pain, 31 percent, 62 of 203 patients, most of their dots open. The two intervals are far apart. A separate row gives the gap between the two, 46 points, with an interval from about 35 to 57." loading="lazy">
<figcaption>Figure 5: Heart disease found at examination, by chest pain in the exercise test, in 302 patients examined for a suspected heart problem at the Cleveland Clinic in the 1980s (UCI Heart Disease). Each small dot is one patient, filled if disease was found. Large points are percentages, the diamond is the gap between them, and the lines are 95% confidence intervals (R’s prop.test, continuity corrected). One repeated row of 303 was removed; nobody is left out for a missing value. This copy of the data lacks one patient of the original file. Its reversed diagnosis column was repaired and checked against that file. The comparison was chosen after looking at the data. An association in patients, not a cause, and not anybody’s risk in the street.</figcaption>
</figure>

The message of <a href="#fig-final" class="quarto-xref">Figure 5</a> is the one from the
[first chapter](/lectures/dataviz/purpose/). The rest is what we learnt since. The two
shares sit on one scale with the higher one on top, and each is labelled where it is.
Every patient is there as a dot, filled or open, so it reads without colour. The gap
has its own row and its own interval, instead of being left to the reader's
subtraction. The axis runs the whole way from 0 to 100. The subtitle says who these
people were, and the caption says the rest.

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
  "Heart disease found at examination, by chest pain in the ",
  "exercise test, in ", nrow(heart), " patients examined for a ",
  "suspected heart problem at the Cleveland Clinic in the 1980s ",
  "(UCI Heart Disease). Each small dot is one patient, filled ",
  "if disease was found. Large points are percentages, the ",
  "diamond is the gap between them, and the lines are 95% ",
  "confidence intervals (R's prop.test, continuity corrected). ",
  "One repeated row of ", nrow(rows), " was removed; nobody is ",
  "left out for a missing value. This copy of the data lacks one ",
  "patient of the original file. Its reversed diagnosis column ",
  "was repaired and checked against that file. The ",
  "comparison was chosen after looking at the data. An ",
  "association in patients, not a cause, and not anybody's risk ",
  "in the street.")
```

``` r
now()
```

{{% /lectures/code %}}

## The letter goes out

You write the reply.

> Dear editor. The data and the code are attached. The file has 303 rows and
> 302 patients, because one is listed twice; 302 is the
> number. We lack `ca` or `thal` for 6 of them, but nothing that the
> main figure uses. One patient of the original is not in our copy. The diagnosis column
> was reversed; we repaired and checked it. All figures are redrawn.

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
    <https://doi.org/10.1042/cs20220287>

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
