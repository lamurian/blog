---
title: A Figure for the Patient
description: >-
  A patient reads the figure we drew for a journal and asks what their risk is.
  We draw a hundred people, check that the picture survives without colour and
  without sight, and say plainly what it cannot tell them.
date: 2022-10-15T00:00:00.000Z
weight: 70
tags:
  - data-visualization
  - r
  - accessibility
aliases:
  - /lectures/dataviz/audience/
  - /lectures/dataviz/audience/slide/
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

The figure comes from [What Is This Figure For?](/lectures/data-visualization/purpose/). Behind
it are 302 heart patients examined at the Cleveland Clinic in the
1980s.[^1] It compares those with and without chest pain brought on by an
exercise test. We first dropped a row listed twice and repaired a
[reversed diagnosis](/lectures/biostatistics/independence/).

<figure id="fig-journal">
<img src="figures/fig-journal-1.svg" alt="Two dots with horizontal intervals under the title: Heart disease was more common in patients with chest pain in exercise. With pain in exercise, 76 of 99 patients: 77 percent, interval 67 to 84. Without, 62 of 203 patients: 31 percent, interval 24 to 37." loading="lazy">
<figcaption>Figure 1: The figure for the journal. Heart disease in 302 heart clinic patients, with 95% confidence intervals.</figcaption>
</figure>

The patient turns <a href="#fig-journal" class="quarto-xref">Figure 1</a> a little, as if that might help. "Which dot is me? And
what are the sticks?"

Each dot is a group's share with heart disease. Each stick, a **95% confidence
interval**, marks the values of that share that remain plausible
([Which Error Bar?](/lectures/data-visualization/uncertainty/) says more).

A reader of medical journals finds this easy. It takes percentages, a scale and the
idea of an interval, tools that many people lack. Researchers built a short test of **graph literacy**, the skill of
reading health information from graphs, and gave it to national samples of adults aged
25 to 69 in Germany and the United States.[^2] In each of the two countries:

{{% lectures/keynumber %}}
1 in 3
<!--slot-->

adults, or about that, had both low graph literacy and low **numeracy**, which is skill
with numbers.

{{% /lectures/keynumber %}}

It may well be the person at your desk.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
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
  group = paste0(c("No pain", "Pain"), " in exercise\n",
                 ill, " of ", total, " patients"),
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

We owe the patient an honest answer, and it is not
77 or 31.

Ask a garage how often cars have faults, and you learn about cars that worried
somebody, not about those parked in your street. Our patients had been sent to a heart
clinic because somebody was worried about their hearts. Even without the pain,
31% had heart disease, and nobody should take that for the
share in the street.

And a risk is usually the chance of something that has not happened yet. What we have is disease that was there at the visit. Nobody waited to see who would fall ill later.

The honest reply goes like this. "This says how often the examination found heart
disease in people who were sent to a heart clinic long ago. It is not your risk, and it
says nothing about what will happen to you. What holds for you is something to talk
over with the doctor."

That is not medical advice. The reply belongs on the figure too, since the sheet may go home without you.

{{% lectures/takeaway %}}

A share counted in a heart clinic's folder is not the risk of the person at your desk.

{{% /lectures/takeaway %}}

## A hundred people, counted

Percentages ask the reader to imagine a hundred of something. So we draw the hundred,
one small symbol per person, some of them marked. This is an **icon array**.

{{% lectures/deeper %}}
How are the little people drawn?
<!--slot-->

No new package is needed. A person is a round head on a squarish body, both polygons.
We draw one and copy it to a hundred places, ten to a row.

A drawing of people needs no axes. A filled figure against an outline tells them apart
without any colour.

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
    labs(x = NULL, y = NULL, fill = "Heart disease") +
    theme(axis.text = element_blank(),
          panel.grid.major = element_blank(),
          strip.text = element_text(hjust = 0.5,
                                    margin = margin(b = 6)))
}
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

A review of 91 studies reports that icon arrays and bar graphs improved patients'
understanding. Most of the studies were small and very different, and the review does
not tell us how our two figures would compare.[^3]

Without the pain, 31 in every hundred had the disease. Which
31? Here they are twice: thrown in at random, and filled up
from the bottom row.

<figure id="fig-scattered">
<img src="figures/fig-scattered-1.svg" alt="Two grids of 100 person symbols. In both, 31 are filled. On the left they are strewn over the whole grid and hard to count. On the right they fill the three bottom rows and one place in the fourth." loading="lazy">
<figcaption>Figure 2: The same 31 of 100 people, scattered and sorted. Patients without chest pain in exercise.</figcaption>
</figure>

Try counting the left side of <a href="#fig-scattered" class="quarto-xref">Figure 2</a>. On the right it is three rows and one.
Nothing we read tests this; it is a matter of what can be counted.

We follow three rules of our own, none of them proven. Each group gets **a hundred
people**, to compare like with like. Both are filled **the same way**. And the **real
counts** stay in the caption.

{{% lectures/walkthrough id="1" %}}
How many of each hundred do we fill in?
<!--slot-->

1.  Count, in each group, the patients with heart disease.

    Without the pain: 62 of 203

    With the pain: 76 of 99

2.  Scale each group to a hundred, and round to whole people.

    62 / 203 × 100 = 30.5,
    so 31

    76 / 99 × 100 = 76.8,
    so 77

{{% lectures/result %}}

Fill 31 of the first hundred and
77 of the second.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}
<figure id="fig-arrays">
<img src="figures/fig-arrays-1.svg" alt="Two grids of 100 person symbols. Without chest pain in the exercise test 31 are filled, a little over three rows. With chest pain 77 are filled, almost eight rows." loading="lazy">
<figcaption>Figure 3: Heart disease in 100 patients of each group. Without chest pain in exercise 62 of 203 patients, with it 76 of 99.</figcaption>
</figure>

The patient counts rows in <a href="#fig-arrays" class="quarto-xref">Figure 3</a>. "Three, and nearly eight." That is the
comparison, without a percentage, an axis or a stick.

{{% lectures/code %}}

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

A newspaper would say that heart disease was
2.5 times as common with the pain. True, but that is like "half price" with no price:
2.5 times could mean 77 against
31 in a hundred, or 5 against 2 in a thousand.

So give the **absolute** difference first, 46 more in every
hundred. The **relative** one, "times as common", can follow. The same review found
absolute differences better understood, but for treatments, so we are borrowing. On
"of 100" against "%" it was **inconclusive**. We write "of 100" to match the picture.

{{% lectures/deeper %}}
What else did the review find about numbers?
<!--slot-->

When the effect of a treatment was given as an absolute difference (so many fewer in a
hundred), readers were more accurate than when it was given as a relative one (so much
less than before). The absolute form also seemed less likely to sway their decision. A
third form, the number of patients who must be treated for one to benefit, made
understanding worse. The comparison that stayed inconclusive was between frequencies
(such as 1 in 5) and percentages (such as 20%). We know this from the abstract only.

{{% /lectures/deeper %}}

## The picture changes how big it feels

An icon array is not a neutral window. In two experiments, icon arrays made readers more accurate about how much a risk was reduced,
yet the same risks felt **less serious** than when given in numbers. With 1,000 icons instead of 100, they felt more serious.[^4]

So the size of our crowd is a decision. We keep a hundred, which can be counted by
rows. Choosing one to frighten or soothe would not be honest.

## The sticks are gone, the doubt is not

The little people have no sticks, but the numbers still are not exact. With the pain,
plausible values run from 67 to 84 in a
hundred, without it from 24 to 37 (95%
confidence intervals). How best to show that to the public is not settled.[^5]

An interval also covers only the luck of which patients were counted. Whether patients
from the 1980s resemble you is the larger doubt. We decide, without proof, to say so in
words on the sheet, to call the counts inexact there, and to keep the ranges for anyone
who asks.

## A rainbow loses the order

Some readers do not see colour as we do.
[Draw It Honestly](/lectures/artificial-intelligence/visualization/#colour-has-to-mean-something)
says how many there are, and that a rainbow fails for amounts. The reason is easy to try. Line up red, green and blue from least to most: there is no
right answer. With pale, middle and dark grey it is easy.

The doctor wants a ward sheet of our patients by age and highest heart rate. We count
them in boxes, colour the boxes with a rainbow and with an even, pale-to-dark scale,
then turn each colour into an equally light grey.

<figure id="fig-colours">
<img src="figures/fig-colours-1.svg" alt="Four panels of the same grid of 30 boxes with a colour key below each. In the rainbow, the fullest box and the empty boxes are the same red, and in grey the middle of the key is light while both ends are medium grey, so the order is lost. The even scale runs from pale yellow for none to dark purple for many, and in grey still from light to dark." loading="lazy">
<figcaption>Figure 4: Our 302 patients by age and highest heart rate (beats a minute). Axis labels show where a band starts.</figcaption>
</figure>

In the rainbow of <a href="#fig-colours" class="quarto-xref">Figure 4</a>, the fullest box, with 26 patients (under 45,
highest heart rate 160 to 179), is red. So are the two boxes with nobody in them (age 60
and over, heart rate 180 and over). In grey all three look the same, and the darkest boxes are not the fullest ones. In the even scale, darker means
more.

A paper on the misuse of colour in science recommends scales whose lightness changes
evenly.[^6] That rests on measuring colours, not on testing readers. Our test is
cheaper still: print it in grey and look.

{{% lectures/deeper %}}
How light is each colour?
<!--slot-->

The two scales have 101 colours each, both from base R. The function `convertColor`
measures the lightness of a colour from 0 (black) to 100 (white), and a grey of the
same lightness is what remains without the colour.

{{% lectures/table %}}
<div class="table-scroll">

| Amount         | Rainbow | Even |
|:---------------|--------:|-----:|
| None           |      53 |   90 |
| A quarter      |      90 |   73 |
| Half           |      91 |   58 |
| Three quarters |      39 |   36 |
| Most           |      54 |   16 |

</div>
<!--slot-->
Lightness of five colours, from 0 (black) to 100.
{{% /lectures/table %}}

The even scale gets darker at every step, by roughly the same amount. The rainbow gets
lighter, then darker, then lighter again. Its two ends are both a red of almost the
same lightness.

The paper's complaints about rainbow scales are these: they draw borders where the data
have none, they have no obvious order, and they fail many readers with colour-vision
deficiency. Scales with even steps in lightness also survive printing in grey.

{{% lectures/code %}}

``` r
round(lightness(scales$Rainbow[c(1, 101)]))
```

    [1] 53 54

``` r
rainbow(101)[c(1, 101)]
```

    [1] "#FF0000" "#FF000F"

{{% /lectures/code %}}
{{% /lectures/deeper %}}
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
  geom_text(aes(x, -0.95, label = label), ends) +
  facet_wrap(~panel, ncol = 2) +
  scale_fill_identity() +
  scale_x_continuous(breaks = 1:6, labels = levels(boxes$x)) +
  scale_y_continuous(breaks = 1:5, labels = levels(boxes$y)) +
  labs(x = "Age, from (years)", y = "Highest heart rate, from") +
  theme(panel.grid.major = element_blank())
```

{{% lectures/then %}}
How light is each colour?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Somebody only hears it

Some readers never see the picture. Their screen reader, software that reads a page
aloud, speaks the **alt text**, an image's description. Imagine reading
our figure to somebody over the telephone.

A study asked blind and sighted readers which kinds of description they found
useful.[^7] Blind readers favoured numbers and patterns, and most said firmly
that a description should not carry the author's interpretations or background.
Sighted readers ranked differently, so a sighted author cannot go by their own taste.
The study measured preference, not understanding.

{{% lectures/deeper %}}
What are the four levels of a description?
<!--slot-->

Lundgard and Satyanarayan sorted 2,147 sentences that people had written about charts
into four levels.

<div class="table-scroll">

| Level | It says                    | For our figure                        |
|:------|:---------------------------|:--------------------------------------|
| 1     | what the chart is made of  | two grids of 100 symbols, some filled |
| 2     | numbers and comparisons    | 77 of 100 against 31 of 100           |
| 3     | the pattern you notice     | far more with the pain, but not all   |
| 4     | what it means in the world | why this might matter to a clinic     |

</div>

Then 30 blind and 90 sighted readers ranked descriptions by how useful they were.
Sighted readers favoured levels 3 and 4. Blind readers favoured levels 2 and 3. The
charts in the study were bar, line and scatter charts.

{{% /lectures/deeper %}}

A bad alt text is easy to write.

> Chart of chest pain and heart disease. Two grids of little people with a legend. Some
> are filled in brown, others are white.

It gives the listener no number at all. Here is a better one.

> Heart disease was found in 77 of 100 patients with chest pain during an
> exercise test, and in 31 of 100 without it. So it was far more common with
> the pain, but the pain did not settle the matter either way. These were patients sent
> to a heart clinic in the 1980s. The numbers are not your risk.

It gives numbers, then the pattern. The last two sentences are background, which blind
readers ranked low. We keep them by our own judgement. They say who was counted, which is no opinion, and
a screen reader cannot read words drawn inside a picture.

## The title is what stays

Like a headline, the title may be all that is remembered. Researchers showed people
political charts whose titles stressed a different point from the chart's, or one the chart did not show. Many remembered only the topic. But more repeated the title's message than the
chart's, and most still called the information neutral.[^8] There was no matching
title to compare with, and these were not patients. It is still a warning.

<div class="table-scroll">

| Title for our sheet              | What is wrong                    |
|:---------------------------------|:---------------------------------|
| Chest pain means heart disease   | 23 in 100 with the pain had none |
| Your risk with chest pain is 77% | it is not yours, and not a risk  |
| Chest pain and heart disease     | names the topic and says nothing |

</div>

Our title is longer: "At a heart clinic, heart disease was found more often in patients
with chest pain in the exercise test." Leaving any part out would say more than we
know.

## The sheet we hand over

Now the parts go together.

<figure id="fig-patient">
<img src="figures/fig-patient-1.svg" alt="Heart disease was found in 77 of 100 patients with chest pain during an exercise test, and in 31 of 100 without it. So it was far more common with the pain, but the pain did not settle the matter either way. These were patients sent to a heart clinic in the 1980s. The numbers are not your risk." loading="lazy">
<figcaption>Figure 5: For patients. Heart disease in 76 of 99 with chest pain in the exercise test and in 62 of 203 without, each scaled to 100. Cleveland Clinic, 1980s.</figcaption>
</figure>

The sheet's alt text is the better one from above. One test is left, from [the first chapter](/lectures/data-visualization/purpose/). Give the sheet
to somebody who has not been told, take it back, and ask what it said. Then ask: "And
what does it say about you?" If the answer is "I have a 77 per cent
chance", the sheet has failed. Change it and try a fresh reader. One or two readers
are not a study, but they can catch a fault that you cannot.

The patient at the desk reads it through once. "Most of the ones with the pain had it,
and about three in ten of the others. These were people at a heart clinic a long time
ago. So it is not about me." They fold the sheet, ask where to sit, and take it with
them.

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

- A figure for a journal is not one for a patient.
- Draw **a hundred people** per group, sorted and filled alike, with real counts.
- Give **absolute numbers** before ratios.
- Say **who was counted**, and what the number is not.
- Use colour in **even steps**, and look at it in grey.
- Put the numbers in the **alt text**, for the one who hears it.
- Let the **title** claim no more than the data carry.

While the patient was folding the sheet, a stranger in the waiting room had been
reading it over their shoulder. "Seventy-seven," says the stranger. "Says who? How
would anyone check that?"

A title cannot answer that. It takes the counts, the people left out, the repaired
label and the code, set out so that somebody else can run them. That is the next
chapter, [Show Your Work](/lectures/data-visualization/reporting/).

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
    abstract only. One experiment had 59 people aged 62 to 77, the other 112
    students. The gain in accuracy held even when the numbers were already given
    clearly. With 1,000 icons, readers also found the reduction larger.

[^5]: Spiegelhalter, D., Pearson, M., & Short, I. (2011). Visualizing
    uncertainty about the future. *Science*, 333(6048), 1393--1400.
    <https://doi.org/10.1126/science.1191181>. We read the abstract only.
    The review found limited experimental evidence on how the different kinds of
    picture are understood, and noted that the success of some depends on the
    reader's numeracy.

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
    <https://doi.org/10.1145/3290605.3300576>. Asked later for the main message,
    34 answers in 100 followed the title and 14 the chart in the first case, and
    32 and 21 in the second. From 72 to 87 in 100 readers, across the conditions,
    called the information neutral.
