---
title: A Figure for the Patient
description: >-
  A patient reads the figure we drew for a journal and asks what their risk is.
  We draw a hundred people, check that the picture survives without colour and
  without sight, and say plainly what it cannot tell them.
date: 2026-12-26T00:00:00.000Z
weight: 70
tags:
  - data-visualization
  - r
  - accessibility
params:
  kind: lecture
---


The patient at the front desk has given up on the cholesterol figure. The nurse has
pinned another of ours to the wall, the main one, as it went to the journal. The
patient looks at it for a long time, and then at you.

"So what is my risk?"

It is a fair question. You take the figure down, hand it over, and hope that it will do
the answering.

## The figure for the editor fails at the desk

The figure comes from [What Is This Figure For?](/lectures/dataviz/purpose/). We made
it from the records of heart patients at the Cleveland Clinic, collected in the
1980s.[^1] We read the file, drop a row that appears twice, repair a label that
had been [turned around](/lectures/biostatistics/independence/), and count who had
heart disease, with and without chest pain brought on by an exercise test.

Columns `0` and `1` are without and with the pain. Here is the figure as it was sent,
with 95% confidence intervals.

<figure id="fig-journal">
<img src="figures/fig-journal-1.svg" alt="Two dots with horizontal intervals under the title: Heart disease was more common in patients with chest pain in exercise. With pain 77 percent, interval 67 to 84. Without pain 31 percent, interval 24 to 37." loading="lazy">
<figcaption>Figure 1: The figure for the journal. Share of 302 heart clinic patients in whom heart disease was found, with 95% confidence intervals.</figcaption>
</figure>

The patient turns <a href="#fig-journal" class="quarto-xref">Figure 1</a> a little, as if that might help. "Which dot is me? And
what are the sticks?"

To a reader of medical journals this is an easy chart. It asks for percentages, a
scale, two groups and an idea of what an interval is. Many people have not been given
those tools. Researchers built a short test of **graph literacy**, the skill of reading
health information from graphs, and gave it to national samples of adults aged 25 to
69 in Germany and the United States. The abstract reports that about a third of each
population had both low graph literacy and low **numeracy**, which is skill with
numbers.[^2] One reader in three is not a rare case. It may well be the person
at your desk.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the statistics course
heart$disease <- heart$target == 0
total <- tapply(heart$disease, heart$exang, length)
ill <- tapply(heart$disease, heart$exang, sum)
rbind(total, ill, percent = round(100 * ill / total))
```

              0  1
    total   203 99
    ill      62 76
    percent  31 77

``` r
ci <- mapply(function(x, n) prop.test(x, n)$conf.int,
             ill, total)
pain <- data.frame(
  group = c("No pain in exercise", "Pain in exercise"),
  percent = 100 * ill / total,
  low = 100 * ci[1, ], high = 100 * ci[2, ])
```

``` r
library(ggplot2)
ggplot(pain, aes(percent, group)) +
  geom_pointrange(aes(xmin = low, xmax = high), size = 0.8,
                  linewidth = 1, colour = "#0f7981") +
  geom_text(aes(label = paste0(round(percent), "%")),
            vjust = -1.1) +
  scale_x_continuous(limits = c(0, 100)) +
  labs(title = paste("Heart disease was more common in",
                     "patients\nwith chest pain in exercise"),
       x = "Patients with heart disease (%)", y = NULL)
```

{{% /lectures/code %}}

## Neither number is your risk

Before we draw anything better, we owe the patient an honest answer, and it is not
77 or 31.

Look at who was counted. These patients had been sent to a heart clinic in the 1980s,
because somebody was already worried about their hearts. People in the street were not
in the folder. Even among the patients without the pain, 31%
had heart disease, and nobody should carry that number out of the building as the
share for everybody.

Look also at *when* the disease was there. The examination found it, or did not, at
the time of the visit. Nobody waited to see who would fall ill later. In everyday
speech a risk is the chance of something that has not happened yet. We have no such
number. We have the share of a group in which something was already there.

The honest reply goes like this. "This says how often the examination found heart
disease in people who were sent to a heart clinic long ago. It is not your risk, and it
says nothing about what will happen to you. What holds for you is something to talk
over with the doctor."

That is not medical advice. It also has to be on the figure, because a patient may take
the sheet home, and your careful reply will not go with it.

## A hundred people, counted

Percentages ask the reader to imagine a hundred of something. We can draw the hundred.
A chart with one small symbol for each person, some of them marked, is called an
**icon array**.

The research on explaining risks to patients has been gathered in a review of 91
studies. Its abstract reports that visual aids, icon arrays and bar graphs, improved
patients' understanding and satisfaction. It also warns that most of the studies were
small and very different from each other.[^3] It does not tell us
how our own two figures would compare.

No new package is needed. A person is a round head on a squarish body, both polygons.
We draw one and copy it to a hundred places, ten to a row.

A drawing of people needs no axes, and filled against outline tells them apart
without any colour.

Of every hundred patients without the pain, 31 had the disease,
rounded to whole people. Which 31? The software does not care, so
here they are twice: thrown in at random, and filled up from the bottom row.

<figure id="fig-scattered">
<img src="figures/fig-scattered-1.svg" alt="Two grids of 100 person symbols. In both, 31 are filled. On the left they are strewn over the whole grid and hard to count. On the right they fill the three bottom rows and one place in the fourth." loading="lazy">
<figcaption>Figure 2: The same 31 of 100 people, scattered at random and sorted. Patients without chest pain in exercise, scaled to 100.</figcaption>
</figure>

Count the filled people on the left of <a href="#fig-scattered" class="quarto-xref">Figure 2</a>. On the right you count three
rows and one. Scattering may look like chance, but it makes the number hard to read.
Nothing we read tests this; it is a matter of what can be counted.

Now both groups, and three rules that are ours rather than proven. Each group gets **a
hundred people**, although one stands for 203 patients and the other for
99, so that the reader compares like with like. Both are filled **the
same way**, from the bottom. And the **real counts** stay in the caption, so that
rounding hides nothing.

<figure id="fig-arrays">
<img src="figures/fig-arrays-1.svg" alt="Two grids of 100 person symbols. Without chest pain in the exercise test 31 are filled, a little over three rows. With chest pain 77 are filled, almost eight rows." loading="lazy">
<figcaption>Figure 3: Heart disease in 100 patients of each group. Without chest pain in exercise 62 of 203 patients, with it 76 of 99.</figcaption>
</figure>

The patient counts rows in <a href="#fig-arrays" class="quarto-xref">Figure 3</a>. "Three, and nearly eight." That is the
comparison, without a percentage, an axis or a stick.

{{% lectures/code %}}

``` r
turn <- seq(0, 2 * pi, length.out = 24)
person <- rbind(
  data.frame(part = "head", px = 0.17 * cos(turn),
             py = 0.24 + 0.17 * sin(turn)),
  data.frame(part = "body",
             px = c(-0.3, -0.3, -0.15, 0.15, 0.3, 0.3),
             py = c(-0.43, -0.07, 0.04, 0.04, -0.07, -0.43)))
hundred <- function(found, panel) {
  spot <- expand.grid(col = 1:10, row = 1:10)
  spot$disease <- ifelse(found, "Found", "Not found")
  spot$panel <- panel
  merge(spot, person, by = NULL)
}
```

``` r
icons <- function(data) {
  ggplot(data, aes(col + px, row + py, fill = disease,
                   group = interaction(col, row, part))) +
    geom_polygon(colour = "#161c26", linewidth = 0.3) +
    facet_wrap(~panel) +
    coord_equal() +
    scale_fill_manual(values = c("Found" = "#8a4b00",
                                 "Not found" = "white")) +
    labs(fill = "Heart disease") +
    theme_void(base_size = 14, base_family = "sans") +
    theme(legend.position = "top",
          strip.text = element_text(margin = margin(b = 6)))
}
```

``` r
set.seed(7) # the same throw every time
few <- round(pain$percent[1])
sorted <- seq_len(100) <= few
both <- rbind(hundred(sample(sorted), "Scattered"),
              hundred(sorted, "Sorted"))
both$panel <- factor(both$panel, c("Scattered", "Sorted"))
icons(both)
```

``` r
per100 <- round(pain$percent)
words <- paste0(c("No chest pain", "Chest pain"),
                " in the test\n", per100, " of 100 had disease")
arrays <- rbind(hundred(seq_len(100) <= per100[1], words[1]),
                hundred(seq_len(100) <= per100[2], words[2]))
arrays$panel <- factor(arrays$panel, levels = words)
```

``` r
icons(arrays)
```

{{% /lectures/code %}}

## Numbers first, ratios later

A newspaper would put it another way. With the pain, heart disease was
2.5 times as common. It is true, and it
loses the thing the patient wants to know, which is how common.
2.5 times could mean 77 against 31 in a
hundred. It could as well mean 5 against 2 in a thousand.

The review backs a preference for absolute numbers, in a neighbouring case. When the
effect of a treatment was given as an **absolute** difference (so many fewer in a
hundred), readers were more accurate than when it was given as a **relative** one (so
much less than before). The absolute form also seemed less likely to sway their
decision. A third form, the number of patients who must be treated for one to benefit,
made understanding worse. We compare two groups, not a treatment and its
absence, so this is a borrowing.

What about "77 of 100" against "77%"? Here the abstract is plain:
the comparison of frequencies (such as 1 in 5) with percentages (such as 20%) was
**inconclusive**. We write "of 100" because it matches the hundred people in the
picture, not because it has been shown to be better.

## The picture changes how big it feels

An icon array is not a neutral window. In two experiments, one with 59 people aged 62
to 77 and one with 112 students, icon arrays made readers more accurate about how much
a risk was reduced, even when the numbers were already given clearly. The same
abstract reports that risks shown this way were judged **less serious** than the same
risks in numbers. With 1,000 icons instead of 100, readers found them more serious,
and the reduction larger.[^4]

So the size of our crowd is a decision, and it moves how people feel. We keep a
hundred, because a hundred can be counted by rows. Picking the size that
frightens or soothes as you would like would not be honest.

And where are the confidence intervals? They have left the picture. The numbers still
are not exact: with the pain the interval ran from 67% to
84%, without it from 24% to
37%. How to show that to the public is less settled than you might
hope. A review of the subject found limited experimental evidence on how the different
kinds of picture are understood, and noted that the success of some depends on the
reader's numeracy.[^5] An interval also covers only the luck of which
patients were counted. It says nothing about whether patients from the 1980s resemble
you, which is the larger doubt. We decide, without proof, to say that doubt in words
on the sheet, to call the counts inexact there, and to keep the ranges for anyone who
asks.

## A rainbow loses the order

The patient is not the only reader we forget. Some do not see colour as we do. How
many, and which kinds of colour suit which data, is in
[Draw It Honestly](/lectures/artificial-intelligence/visualization/#colour-has-to-mean-something).
It also says that a rainbow fails for amounts. Here is what that failure looks like.

The doctor wants a second sheet for the ward, showing where our patients are, by age
and by highest heart rate in the test. We count them in boxes. Then we make two
scales of 101 colours each, a rainbow and an even one, both from base R.

To see what is left without colour, we take each colour's lightness and make a grey of
the same lightness. The function `convertColor` measures it on a scale from 0 (black)
to 100 (white).

Read the columns from top to bottom, from the smallest amount to the largest. The even
scale gets darker at every step, by roughly the same amount. The rainbow gets lighter,
then darker, then lighter again. Its two ends are both a red of almost the same
lightness. Now colour the boxes, with a key below each
picture, and then take the colour away.

<figure id="fig-colours">
<img src="figures/fig-colours-1.svg" alt="Four panels of the same grid of 30 boxes with a colour key below each. In the rainbow, the fullest box and the empty boxes are the same red, and in grey the middle of the key is light while both ends are medium grey, so the order is lost. The even scale runs from pale yellow for none to dark purple for many, and in grey still from light to dark." loading="lazy">
<figcaption>Figure 4: Number of the 302 patients by age (years, from) and highest heart rate (beats a minute, from), in a rainbow and in an even scale, each also in grey. The strip is the key.</figcaption>
</figure>

In <a href="#fig-colours" class="quarto-xref">Figure 4</a>, look at the rainbow in colour. The fullest box holds 26 patients,
those under 45 with a highest heart rate from 160 to 179. It is red. So are the two boxes
with nobody at all, for patients of 60 and over at 180 and over. In grey all three are the
same middle grey, and the darkest boxes are not the fullest ones. The even scale reads both
ways: darker means more.

A paper on the misuse of colour in science makes the same case. Rainbow scales draw
borders where the data have none, have no obvious order, and fail many readers with
colour-vision deficiency. It recommends scales whose lightness changes evenly, which
also survive printing in grey.[^6] It is advice with measurements of the colours,
not a test of readers. Our test is cheaper still: print it in grey and look.

{{% lectures/code %}}

``` r
heart$years <- cut(heart$age, c(0, 44, 49, 54, 59, 64, 99),
  labels = c("<45", "45", "50", "55", "60", "65+"))
heart$rate <- cut(heart$thalach, c(0, 119, 139, 159, 179, 250),
  labels = c("<120", "120", "140", "160", "180+"))
boxes <- as.data.frame(table(x = heart$years, y = heart$rate))
most <- max(boxes$Freq)
scales <- list(Rainbow = rainbow(101),
               Even = hcl.colors(101, "viridis", rev = TRUE))
```

``` r
lightness <- function(colour) {
  rgb1 <- t(col2rgb(colour)) / 255
  convertColor(rgb1, "sRGB", "Lab")[, "L"]
}
to_grey <- function(colour) {
  lab <- cbind(lightness(colour), 0, 0)
  grey_rgb <- convertColor(lab, "Lab", "sRGB")
  rgb(pmin(pmax(grey_rgb, 0), 1))
}
steps <- c("none" = 1, "a quarter" = 26, "half" = 51,
           "three quarters" = 76, "most" = 101)
sapply(scales, function(s)
  setNames(round(lightness(s[steps])), names(steps)))
```

                   Rainbow Even
    none                53   90
    a quarter           90   73
    half                91   58
    three quarters      39   36
    most                54   16

``` r
round(lightness(scales$Rainbow[c(1, 101)]))
```

    [1] 53 54

``` r
rainbow(101)[c(1, 101)]
```

    [1] "#FF0000" "#FF000F"

``` r
paint <- function(name, grey) {
  pick <- scales[[name]]
  if (grey) pick <- to_grey(pick)
  data.frame(
    x = c(as.numeric(boxes$x), seq(0.5, 6.5, length = 101)),
    y = c(as.numeric(boxes$y), rep(-0.2, 101)),
    wide = c(rep(0.96, nrow(boxes)), rep(0.07, 101)),
    tall = c(rep(0.96, nrow(boxes)), rep(0.5, 101)),
    colour = c(pick[1 + round(100 * boxes$Freq / most)], pick),
    panel = paste(name, if (grey) "in grey" else "in colour"))
}
painted <- rbind(paint("Rainbow", FALSE), paint("Rainbow", TRUE),
                 paint("Even", FALSE), paint("Even", TRUE))
painted$panel <- factor(painted$panel, unique(painted$panel))
ends <- data.frame(x = c(0.5, 6.5), label = c(0, most))
```

``` r
ggplot(painted, aes(x, y)) +
  geom_tile(aes(width = wide, height = tall, fill = colour)) +
  geom_text(aes(x, -0.9, label = label), ends, size = 3.5) +
  facet_wrap(~panel, ncol = 2) +
  scale_fill_identity() +
  scale_x_continuous(breaks = 1:6, labels = levels(boxes$x)) +
  scale_y_continuous(breaks = 1:5, labels = levels(boxes$y)) +
  labs(x = "Age, from (years)", y = "Highest heart rate, from") +
  theme(panel.grid = element_blank(),
        text = element_text(size = 16),
        axis.text = element_text(size = 12))
```

{{% /lectures/code %}}

## Somebody only hears it

Some readers never see the picture. A screen reader speaks the **alt text**, the
description that travels with an image.

What should the description say? Lundgard and Satyanarayan sorted 2,147 sentences
that people had written about charts into four levels.[^7]

<div class="table-scroll">

| Level | It says                    | For our figure                        |
|:------|:---------------------------|:--------------------------------------|
| 1     | what the chart is made of  | two grids of 100 symbols, some filled |
| 2     | numbers and comparisons    | 77 of 100 against 31 of 100           |
| 3     | the pattern you notice     | far more with the pain, but not all   |
| 4     | what it means in the world | why this might matter to a clinic     |

</div>

Then 30 blind and 90 sighted readers ranked descriptions by how useful they were. The
two groups did not agree. Sighted readers favoured levels 3 and 4. Blind readers
favoured levels 2 and 3, and most of them said firmly that a description should not
carry the author's interpretations or background. So a sighted author cannot go by their own taste. The
study asked what readers preferred, about bar, line and scatter charts, not what they
understood.

Here is an alt text that is easy to write.

> Chart of chest pain and heart disease. Two grids of little people with a legend. Some
> are filled in brown, others are white.

All of it is level 1, and after it the listener still does not know a single number.
Here is a better one.

> Heart disease was found in 77 of 100 patients with chest pain during an exercise
> test, and in 31 of 100 without it. So it was far more common with the pain, but the
> pain did not settle the matter either way. These were patients sent to a heart clinic
> in the 1980s. The numbers are not your risk.

It gives numbers, then the pattern. The last two sentences are background, which the
blind readers ranked low and many wanted left out. We keep them anyway, and that is our
judgement. They are not an opinion about the data. They say who was counted, and words
drawn inside a picture are silent to a screen reader, so they must be said again
here.

## The title is what stays

Above the picture goes one line, and it may be all that is remembered. Researchers
showed people two charts on political topics, with titles that stressed something
other than what the chart stressed, or that the chart did not show at all. Asked later
for the main message, many gave only the topic. But more repeated the title's message
than the chart's. In the first case 34 answers in 100 followed the title and 14 the
chart, in the second 32 and 21. Most readers, from 72 to 87 in 100 across the
conditions, still called the information neutral.[^8] There was no group with
matching titles to compare with, and these were not patients. It is still a warning.

Try three titles on our sheet.

<div class="table-scroll">

| Title                            | What is wrong                    |
|:---------------------------------|:---------------------------------|
| Chest pain means heart disease   | 23 in 100 with the pain had none |
| Your risk with chest pain is 77% | it is not yours, and not a risk  |
| Chest pain and heart disease     | names the topic and says nothing |

</div>

A fourth try says who was counted, what was found and in which direction. "At a heart
clinic, heart disease was found more often in patients with chest pain in the exercise
test." It is longer. Leaving any part out would say more than we know.

## The sheet we hand over

Now the parts go together: the hundred people, the counts, the title, and the warning
on the picture itself, in words that do not need a course.

<figure id="fig-patient">
<img src="figures/fig-patient-1.svg" alt="Heart disease was found in 77 of 100 patients with chest pain during an exercise test, and in 31 of 100 without it. So it was far more common with the pain, but the pain did not settle the matter either way. These were patients sent to a heart clinic in the 1980s. The numbers are not your risk." loading="lazy">
<figcaption>Figure 5: For patients. Heart disease found in 76 of 99 patients with chest pain during an exercise test and in 62 of 203 without, each scaled to 100. Cleveland Clinic, 1980s.</figcaption>
</figure>

The alt text of <a href="#fig-patient" class="quarto-xref">Figure 5</a> is the better one from above, word for word.

One test is left, from the first chapter. Give the sheet to somebody who has not been
told, take it back, and ask what it said. Then ask a second question: "And what does it say about you?" If the answer is "I have a
77 per cent chance", the sheet has failed, however handsome it is. Then
change it and try a fresh reader. One or two readers are not a study, but they can
catch a fault that you cannot.

The patient at the desk reads it through once. "Most of the ones with the pain had it,
and about three in ten of the others. These were people at a heart clinic a long time ago.
So it is not about me." They fold the sheet, ask where to sit, and take it with them.

{{% lectures/code %}}

``` r
heading <- paste(
  "At a heart clinic, heart disease was",
  "found more often in patients with",
  "chest pain in the exercise test",
  sep = "\n")
warning_text <- paste(
  "These patients had been sent to a heart clinic in the 1980s.",
  "These numbers are not your risk.",
  "They do not say what will happen to you.",
  "The counts are not exact.",
  sep = "\n")
icons(arrays) +
  labs(title = heading, caption = warning_text) +
  theme(plot.title = element_text(face = "bold"),
        plot.title.position = "plot",
        plot.caption = element_text(hjust = 0, size = 14,
                                    margin = margin(t = 10)),
        plot.caption.position = "plot",
        plot.margin = margin(6, 6, 6, 6))
```

{{% /lectures/code %}}

## What we can now say

- A figure for a journal is not a figure for a patient.
- Show **a hundred people**, sorted, the same way for each group, with the real counts
  nearby.
- Give **absolute numbers** before ratios.
- Say **who was counted**, and what the number is not.
- Use colour with **even steps**, and look at it in grey.
- Write the alt text for **the one who hears it**, with the numbers in it.
- Let the **title** claim what the data carry and no more.

While the patient was folding the sheet, a stranger in the waiting room had been
reading it over their shoulder. "Seventy-seven," says the stranger. "Says who? How
would anyone check that?"

A title cannot answer that. It takes the counts, the people left out, the repaired
label and the code, set out so that somebody else can run them. That is the next chapter,
[Show Your Work](/lectures/dataviz/reporting/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: Galesic, M., & Garcia-Retamero, R. (2011). Graph literacy: a
    cross-cultural comparison. *Medical Decision Making*, 31(3), 444--457.
    <https://doi.org/10.1177/0272989X10373805>. We read the abstract only.

[^3]: Zipkin, D. A., Umscheid, C. A., Keating, N. L., et al. (2014).
    Evidence-based risk communication: a systematic review. *Annals of Internal
    Medicine*, 161(4), 270--280. <https://doi.org/10.7326/M14-0295>. We read the
    abstract only.

[^4]: Galesic, M., Garcia-Retamero, R., & Gigerenzer, G. (2009). Using icon
    arrays to communicate medical risks: overcoming low numeracy. *Health
    Psychology*, 28(2), 210--216. <https://doi.org/10.1037/a0014474>. We read the
    abstract only.

[^5]: Spiegelhalter, D., Pearson, M., & Short, I. (2011). Visualizing
    uncertainty about the future. *Science*, 333(6048), 1393--1400.
    <https://doi.org/10.1126/science.1191181>. We read the abstract only.

[^6]: Crameri, F., Shephard, G. E., & Heron, P. J. (2020). The misuse of colour
    in science communication. *Nature Communications*, 11, 5444.
    <https://doi.org/10.1038/s41467-020-19160-7>

[^7]: Lundgard, A., & Satyanarayan, A. (2022). Accessible visualization via
    natural language descriptions: a four-level model of semantic content. *IEEE
    Transactions on Visualization and Computer Graphics*, 28(1), 1073--1083.
    <https://doi.org/10.1109/TVCG.2021.3114770>

[^8]: Kong, H.-K., Liu, Z., & Karahalios, K. (2019). Trust and recall of information
    across varying degrees of title-visualization misalignment. *Proceedings of the
    2019 CHI Conference on Human Factors in Computing Systems*, 1--13.
    <https://doi.org/10.1145/3290605.3300576>
