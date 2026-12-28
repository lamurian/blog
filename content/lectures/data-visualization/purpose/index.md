---
title: What Is This Figure For?
description: >-
  The journal sends our figure back: every value in it is correct, and nobody
  can say what it shows. We find out why its authors did not notice, and draw it
  again from a single sentence.
date: 2022-09-03T00:00:00.000Z
weight: 10
tags:
  - data-visualization
  - r
math: true
aliases:
  - /lectures/dataviz/purpose/
  - /lectures/dataviz/purpose/slide/
params:
  kind: lecture
---


The study is written, the doctor has signed it, and three weeks later there is a
letter from the journal. The editor is polite about the statistics. Then comes the
last paragraph: "We could not tell what your figures say. Please send new ones."

The doctor puts the letter on your desk, on top of the folder. "What is there to
tell? Everything is in them."

That turns out to be the problem, and the subject of this course: how to report data
so that a reader gets it at a glance, and can check that it is true.

## Everything is in it

The folder holds the records of heart patients examined at the Cleveland Clinic in
the 1980s.[^1] You can
[meet them](/lectures/biostatistics/intro/) or
[download the file](/lectures/data/heart.csv). We drop a row that appears twice, and
put right a diagnosis that the file had
[turned around](/lectures/biostatistics/independence/). That leaves 302
patients, 138 of them with heart disease. And this is the figure we
sent.

<figure id="fig-sent">
<img src="figures/fig-sent-1.svg" alt="Two panels of overlapping dots, for patients without and with heart disease. Position shows age and highest heart rate, four colours show the kind of chest pain, and circles or triangles show chest pain in exercise. Heart rate falls with age, one colour is more frequent among patients with disease, and so are the triangles; nothing says which of these is the point." loading="lazy">
<figcaption>Figure 1: The figure as we sent it. Age, highest heart rate, kind of chest pain, chest pain in exercise and heart disease in 302 patients.</figcaption>
</figure>

Look at <a href="#fig-sent" class="quarto-xref">Figure 1</a> for ten seconds and say what it shows.

There is nothing false in it. Each mark is a patient. Left to right is age, and
bottom to top is the highest heart rate reached in an exercise test. Colour is the
kind of chest pain the patient came with, and a triangle means chest pain during the
test. The right-hand panel, headed TRUE, holds the patients with heart disease.

No axis has been bent. You could find the 58-year-old with the highest heart rate, if
you had an afternoon. What you cannot do is name the figure's point. A dozen things
can be compared, and the picture does not say which of them matters.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
heart$disease <- heart$target == 0
nrow(heart)
```

    [1] 302

``` r
sum(heart$disease)
```

    [1] 138

``` r
library(ggplot2)
ggplot(heart, aes(age, thalach, colour = factor(cp),
                  shape = factor(exang))) +
  geom_point(size = 2) +
  facet_wrap(~disease) +
  labs(colour = "cp", shape = "exang")
```

{{% /lectures/code %}}

## We knew the answer

So why did three people look at this figure, nod, and send it?

Tap the rhythm of a song you know on a table. In your head the whole tune plays
along. The person across the table hears knocks.

We were tapping. We had spent weeks on one result: patients who get chest pain in the
exercise test have heart disease more often. So our eyes go to the triangles, see that
most of them stand on the right, and report that all is well. The editor does not know
that the triangles are the story. To the editor they are triangles.

This is the **curse of knowledge**: once we know something, it is hard to picture not
knowing it. It has been tested on charts. Students read a short story about some data,
saw a graph of it, and were asked what somebody who had *not* read the story would
notice first. Most of them named the pattern from their own story.[^2] They were
looking at graphs that others had made. The authors expect the effect to be stronger
for one's own graphs, but they did not test that.

{{% lectures/deeper %}}
The experiments behind the curse of knowledge
<!--slot-->

There were four experiments. Each graph held several patterns, and each version of
the story was about a different one. The students were told to ignore what they knew
when they said what a new reader would see. Knowing the story still steered their
answer.

The limits matter. The students had not drawn the graphs, so the study says nothing
directly about authors. The authors also suggest remedies, such as asking somebody
else to look, and say that these have not been tested.

{{% /lectures/deeper %}}

It is still a good reason to be suspicious of your own nodding.

{{% lectures/takeaway %}}

The person least able to judge whether a figure is clear is the one who drew it.

{{% /lectures/takeaway %}}

Looking harder does not help, then. We need something to hold the figure against.

## Write the sentence first

Before you draw, write down one sentence. To write it you must answer three questions.

- **Who reads it?** Readers of a medical journal. They know what angina is, pain from
  a heart short of blood. They have not seen our folder, and will not learn our codes.
- **What do they ask?** One question, not five.
- **What is the answer?** In plain words, with a number in it.

Some charts are made to find the sentence. That is **exploring**, like emptying a
drawer onto the floor to see what is there. Others pass the sentence on. That is
**explaining**: handing somebody the one thing they need. Exploring is honest work,
but its charts are
[for you and not for the reader](/lectures/artificial-intelligence/visualization/#draw-for-yourself-then-for-others).

{{% lectures/takeaway %}}

If you cannot write the answer in a sentence, you are not ready to draw it.

{{% /lectures/takeaway %}}

<a href="#fig-sent" class="quarto-xref">Figure 1</a> fails here at once, because it tries to answer at least three questions.

<div class="table-scroll">

| The reader asks | What the answer needs |
|:-----------------------------------|:-----------------------------------|
| Do patients with pain in exercise have the disease more often? | Pain in exercise, disease |
| Does the highest heart rate fall with age? | Age, heart rate |
| Which kind of chest pain goes with the disease? | Kind of pain, disease |

</div>

Each is fair, and each needs only two things from the folder. We put them all into one
picture to save space, and lost all three. So we choose the first, which the article is
about.

Dropping the rest is not hiding, as long as the text says what else you looked at. A
figure is a claim with its evidence, not the storeroom.

## One question, one figure

For the answer we count. The two groups differ in size, so bare counts would mislead,
and we turn each into a share of its own group.

{{% lectures/walkthrough id="1" %}}
How often was disease found, with and without the pain?
<!--slot-->

1.  Split the patients by whether they had chest pain in exercise.

    99 with pain, 203 without

2.  In each group, count the patients in whom heart disease was found.

    76 with pain, 62 without

3.  Divide each count by the size of its group.

    76 / 99 =
    77%

    62 / 203 =
    31%

{{% lectures/result %}}

Heart disease was found in 77% of the patients
with chest pain in exercise, and in 31% of
those without.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(x\) the number of patients with the disease in a group and \(n\) the size of
that group, the share in percent is

$$p = 100 \times \frac{x}{n}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
total <- tapply(heart$disease, heart$exang, length)
ill <- tapply(heart$disease, heart$exang, sum)
rbind(total, ill, percent = round(100 * ill / total))
```

              0  1
    total   203 99
    ill      62 76
    percent  31 77

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That is our sentence, and the figure has only to show it. Another 99
such patients would probably not give exactly 77%
again. So each share gets a **95% confidence interval**, the range of true shares that
fit our data reasonably well
([more about intervals](/lectures/biostatistics/data/)).

{{% lectures/deeper %}}
Where the intervals come from
<!--slot-->

The interval is the one that R's `prop.test` gives for a single share, known as the
Wilson score interval, with a small widening called a continuity correction.

The 95% describes the method. If the whole study were repeated many times, with an
interval built each time, about 95 in 100 of those intervals would hold the true
share. The interval allows for the luck of which patients came through the door. It
cannot allow for who gets sent to such a clinic, or for mistakes in the records.

{{% lectures/code %}}

``` r
share <- function(ill, total) {
  ci <- mapply(function(x, n) prop.test(x, n)$conf.int,
               ill, total)
  data.frame(ill, total, percent = 100 * ill / total,
             low = 100 * ci[1, ], high = 100 * ci[2, ])
}
pain <- share(ill, total)
pain$group <- paste0(c("No pain", "Pain"), " in exercise\n",
                     ill, " of ", total, " patients")
round(pain[c("percent", "low", "high")])
```

      percent low high
    0      31  24   37
    1      77  67   84

{{% /lectures/code %}}
{{% /lectures/deeper %}}

In the new figure a dot marks each share, and the line through it is its interval.

<figure id="fig-answer">
<img src="figures/fig-answer-1.svg" alt="Two dots with horizontal intervals under the title: Heart disease was more common in patients with chest pain in exercise. With pain, 76 of 99 patients, 77 percent, interval 67 to 84. Without pain, 62 of 203 patients, 31 percent, interval 24 to 37. The intervals are far apart." loading="lazy">
<figcaption>Figure 2: Share of patients in whom heart disease was found, with 95% confidence intervals. 302 patients examined for a suspected heart problem at the Cleveland Clinic.</figcaption>
</figure>

Compare <a href="#fig-answer" class="quarto-xref">Figure 2</a> with what the editor got. All four changes followed from the
sentence.

- The **title** says the answer. The old figure had none.
- The **labels** are words. Short codes, TRUE and FALSE are names for a computer.
- The **counts** show that the 77% rests on
  99 patients.
- What did not serve the sentence is **gone**: age, heart rate, the four colours.

The caption says what the dots and lines are, and who the patients were. Captions are
not optional: a figure cannot explain how to read itself.[^3]

{{% lectures/code %}}

``` r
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

## Where the sentence stops

A title that states the answer can state too much, and readers will believe it. So we
test the sentence once more.

It says "more common in", not "caused by". Two things that turn up together are
**associated**, which does not show that one brings about the other. The patients with
pain also differ from the rest in other ways, as
[the last chapter of the biostatistics course](/lectures/biostatistics/appraisal/#something-walks-in-with-the-pain)
shows.

It says "patients". These people had been sent to a heart clinic because somebody was
worried. Even those without the pain had the disease in 31% of
cases. That is not the risk of a healthy person who gets through an exercise test in
comfort, which is why the caption says who they were.

And it does not say "2.5 times as common",
although that is true and sounds more exciting. A ratio alone hides where it started,
so we print both percentages.

## Graph or table?

The doctor has read the new figure and has a question, which is a good sign. "Is that
so for the women too?"

We can answer with a table or with a graph. Here is the table.

{{% lectures/table %}}
<div class="table-scroll">

| Sex   | Pain |   Disease | Share | 95% interval |
|:------|:-----|----------:|------:|-------------:|
| Women | No   |  10 of 74 |   14% |      7 to 24 |
| Women | Yes  |  14 of 22 |   64% |     41 to 82 |
| Men   | No   | 52 of 129 |   40% |     32 to 49 |
| Men   | Yes  |  62 of 77 |   81% |     70 to 88 |

</div>
<!--slot-->
Heart disease by sex and by chest pain in exercise. The interval is in percent.
{{% /lectures/table %}}

Every number is there, to be looked up and copied. Now answer the doctor from it. You
have to find two rows, subtract, remember the result, find two more, and subtract
again. The table holds the answer, and leaves the work to you.

<figure id="fig-sexes">
<img src="figures/fig-sexes-1.svg" alt="Two panels, women and men. In each, a line rises from patients without pain to patients with pain: among women from 14 to 64 percent, among men from 40 to 81 percent. The interval for women with pain is wide, from about 41 to 82 percent, and rests on 22 patients." loading="lazy">
<figcaption>Figure 3: Share of patients in whom heart disease was found, by chest pain in exercise, for women and men, with 95% confidence intervals.</figcaption>
</figure>

In <a href="#fig-sexes" class="quarto-xref">Figure 3</a> the answer is a slope, and you see it twice before you have read a
number. Yes, for the women too. They start lower than the men, and the line goes up in
both panels.

It is tempting to go on. The line of the women climbs by
50 percentage points (the plain difference between
two percentages), that of the men by 40. Is the pain
a stronger sign in women? The interval for the women with pain rests on
22 patients and runs from 41% to
82%. The figure cannot settle that. Nor does it show that the
two climbs are equal: with so few women with pain there is no telling, and the long
upright line lets you see it.

So which should we send? Three statisticians once went through the tables in an issue
of a journal of their own field. Nearly all, they concluded, were there for comparing,
and graphs do that better.[^4]

{{% lectures/deeper %}}
Sixty tables of numbers
<!--slot-->

They counted 60 tables of numbers in that one issue and redrew seven of them as
graphs, in about the same space. A table still wins when the reader wants the exact
number, for instance to use it in a calculation.

They were also honest about the price: a good graph takes more work, for the author
and at first for the reader. This is the judgement of experts who redrew tables, not
an experiment on readers.

{{% /lectures/deeper %}}

So choose by what the reader wants to do.

<div class="table-scroll">

| The reader wants to           | Give them  |
|:------------------------------|:-----------|
| compare, or see a pattern     | a graph    |
| look up or reuse exact values | a table    |
| know one or two numbers       | a sentence |

</div>

Our two percentages would also fit in a sentence. They earn a figure because the whole
article rests on them.

{{% lectures/code %}}

``` r
parts <- aggregate(disease ~ exang + sex, heart, function(x)
  c(ill = sum(x), total = length(x)))
sexes <- cbind(parts[c("exang", "sex")],
               share(parts$disease[, "ill"],
                     parts$disease[, "total"]))
sexes$sex <- c("Women", "Men")[sexes$sex + 1]
sexes$exang <- c("No pain", "Pain")[sexes$exang + 1]
print(sexes, digits = 2, row.names = FALSE)
```

       exang   sex ill total percent low high
     No pain Women  10    74      14   7   24
        Pain Women  14    22      64  41   82
     No pain   Men  52   129      40  32   49
        Pain   Men  62    77      81  70   88

``` r
sexes$panel <- factor(sexes$sex, levels = c("Women", "Men"))
ggplot(sexes, aes(exang, percent, group = panel)) +
  geom_line(colour = "grey60") +
  geom_pointrange(aes(ymin = low, ymax = high),
                  colour = "#0f7981") +
  geom_text(aes(label = paste(ill, "of", total)),
            hjust = -0.2) +
  facet_wrap(~panel) +
  scale_x_discrete(expand = expansion(add = c(0.4, 0.9))) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Chest pain in exercise",
       y = "Patients with heart disease (%)")
```

{{% /lectures/code %}}

## Ask somebody who does not know

We wrote the sentence and drew the figure from it. We are now exactly as cursed as
before, only with a better figure. There is one test left, and we cannot take it
ourselves.

Find someone who has not read the article: a colleague from another ward, or whoever is
at the coffee machine. Show them the figure and its caption for ten seconds. Take it
away, and ask: "What did it say?" Then be quiet. If you explain, you are testing your
explanation.

If the answer matches your sentence, send the figure. If not, the figure is wrong, not
the colleague. Ask two or three people, because one may be lucky. The authors of the
experiments suggest much the same, and say that nobody has tested yet how well it
works. It costs ten seconds.

You take both figures to the nurse at the front desk, first the one we sent. The nurse
looks at it politely. "Is it about age?" Then the new one. "More of the ones with
pain are ill."

That is the sentence.

## What goes back to the editor

So why could nobody say what the first figure showed, when every number in it was
right? It offered several questions at once and answered none out loud, and we knew the
answer too well to notice. The repair was mostly not drawing. For every other figure in
the article, the same slip of paper goes on the wall:

1.  Who reads this?
2.  What one question does it answer?
3.  What is the answer, in a sentence, with a number?
4.  Does the sentence claim more than the data can carry?
5.  What did someone say who had not been told?

The doctor pins it up, picks the next figure from the pile, and frowns. "This one has a
sentence. It has one question. And I still have to look at it three times before I
see it."

So a clear purpose is not enough. Some pictures make us work even when they know what
they want, because of what the eye can and cannot do by itself. That is the next
chapter: [What the Eye Does First](/lectures/data-visualization/perception/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: Xiong, C., van Weelden, L., & Franconeri, S. (2020). The curse of knowledge
    in visual data communication. *IEEE Transactions on Visualization and Computer
    Graphics*, 26(10), 3051--3062. <https://doi.org/10.1109/TVCG.2019.2917689>

[^3]: Rougier, N. P., Droettboom, M., & Bourne, P. E. (2014). Ten simple rules
    for better figures. *PLOS Computational Biology*, 10(9), e1003833.
    <https://doi.org/10.1371/journal.pcbi.1003833>. Rules 1, 2 and 4 are the ones used
    here: know your audience, identify your message, captions are not optional.

[^4]: Gelman, A., Pasarica, C., & Dodhia, R. (2002). Let's practice what we preach:
    turning tables into graphs. *The American Statistician*, 56(2), 121--130.
    <https://doi.org/10.1198/000313002317572790>
