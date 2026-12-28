---
title: You Cannot Weigh Sadness
description: >-
  Many patients without heart disease still report chest pain, so a psychologist
  joins the team. Before anybody asks them how they feel, we learn to score a
  questionnaire, and find out which answers not to trust.
date: 2023-07-01T00:00:00.000Z
weight: 10
tags:
  - psychology
  - measurement
  - data-cleaning
  - r
math: true
aliases:
  - /lectures/stats-in-psych/constructs/
  - /lectures/stats-in-psych/constructs/slide/
params:
  kind: lecture
---


The doctor has brought you the folder of heart patients again, the one from
[Meet the Patients](/lectures/biostatistics/intro/).[^1] Each row is one
patient who was sent for a heart examination. One row appears twice, so we keep
it once, and we repair the diagnosis column, which
[came to us reversed](/lectures/biostatistics/independence/).

Then you count something that does not fit.

{{% lectures/keynumber %}}
125
<!--slot-->

of the 164 patients without heart disease still reported chest
pain.

{{% /lectures/keynumber %}}

For 16 of them it was typical angina, the pain that the
textbooks connect with a heart short of blood. "What else could it be?" says the
doctor, who has run out of arteries to look at. A new colleague pulls up a
chair, a psychologist. "Ask them," says the psychologist. "In numbers," says the
doctor.

The folder cannot say why these patients had pain. It records no mood, sleep or
stress. So how do you put a number on how somebody feels? We practise on
students, far from our clinic.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see chapter 5 of Biostatistics
heart$disease <- heart$target == 0
well <- heart[!heart$disease, ]
c(without_disease = nrow(well),
  chest_pain = sum(well$cp > 0),
  typical_angina = sum(well$cp == 3))
```

    without_disease      chest_pain  typical_angina 
                164             125              16 

{{% /lectures/code %}}

## Ask them what, exactly?

The obvious question is short. "Are you sad, yes or no?"

It fails. People draw the line in different places: one says yes after a bad
afternoon, another only after a bad month. There is nothing in between. And if that one answer is a slip of the
finger, nothing can correct it.

Think of a parent at night without a thermometer, who decides about a fever quite
well from a hot forehead, shivering and thirst. No single sign is proof.
Together they point somewhere. Sadness, anxiety and stress are like that, and no
thermometer for them exists. Psychologists call such a thing a **construct**:
something we cannot observe directly, and infer from several answers that should
move together if it is there.

## Nine questions, one number

The **PHQ-9**, the Patient Health Questionnaire, has nine questions on
depression. Each question, or **item**, asks how often something bothered you in
the last two weeks, from "not at all" (stored as 0) to "nearly every day" (3).
An answer on such a short, ordered ladder is called a **Likert** answer. Our
file holds a random part of the answers of students at a medical university in China, given online in
2021.[^2]

<figure id="fig-two">
<img src="figures/fig-two-1.svg" alt="Two panels of nine bars, one for each question. The first student answers 1 to five questions, 2 to two and 0 to two. The second answers 3 to two questions, 2 to one, 1 to one and 0 to the other five." loading="lazy">
<figcaption>Figure 1: Two students’ answers, from 0 (not at all) to 3 (nearly every day).</figcaption>
</figure>

Add up each student's nine bars, and both reach 9. That total is
the **sum score**, from 0 to 27. The routes differ: the first says "several
days" to many things, the second "nearly every day" to two. A sum forgets which
questions it came from, which is often a price worth paying.

One question should never disappear into a sum. The ninth asks about thoughts of
being better off dead or of self-harm. In a real clinic, any answer above 0 is
followed up by a person the same day, whatever the total. Adding also assumes
roughly equal steps on the ladder, which
[a later chapter](/lectures/psychological-statistics/ordinal/) questions.

{{% lectures/code %}}

``` r
raw <- read.csv("../../data/mind.csv")
two <- raw[raw$person %in% c(2, 3809),
           c("person", paste0("phq", 1:9))]
two$total <- rowSums(two[-1])
two
```

         person phq1 phq2 phq3 phq4 phq5 phq6 phq7 phq8 phq9 total
    2         2    1    1    1    1    1    0    2    2    0     9
    3809   3809    3    0    0    1    0    3    2    0    0     9

``` r
library(ggplot2)
asked <- c("Little interest", "Feeling down", "Sleep", "Tired",
           "Appetite", "Feeling a failure", "Concentrating",
           "Slow or restless", "Better off dead\nor self-harm")
answers <- data.frame(
  student = rep(c("First student", "Second student"), each = 9),
  item = factor(rep(asked, 2), levels = rev(asked)),
  score = c(unlist(two[1, paste0("phq", 1:9)]),
            unlist(two[2, paste0("phq", 1:9)])))
ggplot(answers, aes(score, item)) +
  geom_col(orientation = "y") +
  geom_text(aes(label = score), nudge_x = 0.35) +
  facet_wrap(~student) +
  scale_x_continuous(limits = c(0, 3.6), breaks = 0:3) +
  labs(x = "Answer", y = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## A band is not a diagnosis

A score of 9 on its own says little. So the authors of the PHQ-9
cut the scale into named stretches, called **bands**.[^3]

<div class="table-scroll">

| Score    | Band              |
|:---------|:------------------|
| 0 to 4   | minimal           |
| 5 to 9   | mild              |
| 10 to 14 | moderate          |
| 15 to 19 | moderately severe |
| 20 to 27 | severe            |

</div>

Both students are "mild", one point short of the next word. A 9 and a 10 are
nearly the same, yet carry different names. The bands are signposts on a
continuous road.

Nor is a band a diagnosis. The authors tried the form on patients of primary
care and of obstetrics and gynaecology clinics, and had some of them
interviewed by a mental health professional. Of 100 with major
depression at the interview, a score of 10 or more picked up 88 and missed 12.
Of 100 without it, 88 stayed below 10, and 12 were flagged all the same.

{{% lectures/takeaway %}}

A score is a screening result: a reason to talk to somebody, not a diagnosis.

{{% /lectures/takeaway %}}

Three more questionnaires in the file work the same way: the GAD-7 on anxiety,
the Insomnia Severity Index (ISI) on sleep, and the Perceived Stress Scale (PSS)
on stress. Before we add any
of them, we look in the file.

{{% lectures/code %}}

``` r
bands <- c("minimal", "mild", "moderate",
           "moderately severe", "severe")
cut(two$total, c(-1, 4, 9, 14, 19, 27), labels = bands)
```

    [1] mild mild
    Levels: minimal mild moderate moderately severe severe

{{% /lectures/code %}}

## Ages of 1 and 99

The ages run from 1 to 99. We keep adults from 18
to 60, which leaves out 36 records. Of those, 32 are 17 year
olds, who may well be real students. That is a choice, and it
belongs in the report. Impossible ages announce themselves. A wrong answer on a
stress question looks exactly like a right one.

{{% lectures/code %}}

``` r
range(raw$age)
```

    [1]  1 99

``` r
outside <- raw$age < 18 | raw$age > 60
table(raw$age[outside])
```

     1 10 13 17 99 
     1  1  1 32  1 

{{% /lectures/code %}}

## Do as the textbook says

The stress scale has a twist.[^4] Seven of its fourteen questions are
negative, such as feeling nervous. Seven are positive, such as feeling
confident. The file stores answers from 1 (never) to 5 (very often).

"Very often nervous" means much stress, "very often confident" little. So the
textbooks say: **reverse** the positive items before you add, taking 6 minus
the answer, so that a high number always means more stress.

We do as told, and test the result: stress and depression should surely rise
together. A [correlation](/lectures/biostatistics/cor/) measures that, from 0
for no straight-line link to 1 for rising in perfect step, and below 0 when one
falls as the other rises.

Added as stored, stress and depression correlate at
0.50. After we do the correct thing, at
0.14. Following the manual has nearly destroyed a
link that almost anybody would have bet on. We have seen
[a label lie](/lectures/biostatistics/independence/) before. Perhaps somebody
had already reversed these items, and we have just turned them back.

{{% lectures/code %}}

``` r
items <- paste0("pss", 1:14)
turned <- c(4, 5, 6, 7, 9, 10, 13) # worded positively
flipped <- raw[items]
flipped[turned] <- 6 - flipped[turned]
phq <- rowSums(raw[paste0("phq", 1:9)])
c(as_stored = cor(rowSums(raw[items]), phq),
  reversed = cor(rowSums(flipped), phq))
```

    as_stored  reversed 
    0.5042050 0.1376057 

{{% /lectures/code %}}

## One student, two stories

Look at one of the quick students.

{{% lectures/walkthrough id="1" %}}
What did this student press?
<!--slot-->

1.  The file says 1 on all seven negative items, and 5 on all seven positive
    ones.

2.  First story: nothing is reversed yet. This student was never nervous and very
    often confident, a calm person.

3.  Second story: the positive items are already reversed, so each 5 was a 1 on
    the screen. The student pressed "never" fourteen times.

4.  Look at the clock. A typical stress question took this student
    0.51 seconds.

{{% lectures/result %}}

To be that calm person, this student had to read each sentence and jump across
the scale in half a second. One button all the way down is easier. Still, one
student cannot settle it.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

In all, 191
records have exactly this pattern. We need the crowd.

{{% lectures/code %}}

``` r
one <- rbind(in_the_file = unlist(raw[raw$person == 27, items]),
             turned_back = unlist(flipped[raw$person == 27, ]))
colnames(one) <- 1:14
one
```

                1 2 3 4 5 6 7 8 9 10 11 12 13 14
    in_the_file 1 1 1 5 5 5 5 1 5  5  1  1  5  1
    turned_back 1 1 1 1 1 1 1 1 1  1  1  1  1  1

``` r
raw$pss_sec[raw$person == 27]
```

    [1] 0.51

{{% /lectures/code %}}

## Ask the fast ones, and the slow

The two stories predict different things about careful readers. If nothing is
reversed, a calm one scores low on negative items and high on positive ones, so
the two sums pull apart. If the positive items are already reversed, both sums
measure stress and rise together.

So we sort the students by their seconds for one question (the middle of their
fourteen times), and correlate the two sums in each group.

<figure id="fig-speed">
<img src="figures/fig-speed-1.svg" alt="Six points, one for each speed group. Under 1 second the correlation is strongly negative, near -0.8. From 1 to 2 seconds it is close to zero. From 2 seconds on it is positive, between about 0.3 and 0.5. A dashed line marks zero." loading="lazy">
<figcaption>Figure 2: Students, by seconds for one stress question. Bars show plausible values (95% confidence intervals).</figcaption>
</figure>

From 2 seconds up, the two kinds of item rise together. In the slowest group
the positive items, as stored, also rise with depression, at
0.46. If a 5 there meant "very often
confident", the more depressed would be the more confident. So the items are
already reversed.

The 597 students under 1 second give
−0.80. Many pressed one button from top to
bottom, or nearly: 217 used one button all fourteen times,
and half used one button at least 13 times. Press "never" throughout and
the file shows low negative and high positive items; press "often" and it shows
the reverse. The button manufactures a negative correlation. The group from 1 to
2 seconds sits near zero, a mixture of the two habits.

{{% lectures/deeper %}}
Speed by speed, and what the paper says
<!--slot-->

Each kind of item on its own, correlated with the depression score (PHQ-9):

{{% lectures/table %}}
<div class="table-scroll">

| Seconds   | Students | Negative items | Positive items |
|:----------|---------:|---------------:|---------------:|
| under 1   |      597 |           0.66 |          -0.47 |
| 1 to 2    |      320 |           0.62 |           0.23 |
| 2 to 3    |      722 |           0.70 |           0.45 |
| 3 to 4    |      870 |           0.65 |           0.49 |
| 4 to 5    |      729 |           0.67 |           0.53 |
| 5 or more |      762 |           0.67 |           0.46 |

</div>
<!--slot-->
Students. Items as stored, correlated with PHQ-9.
{{% /lectures/table %}}

The negative items rise with depression at every speed. The positive items, as
stored, do so from 1 second up, and go the other way below it.

Our reversal did not quite destroy the link between stress and depression. Among
the fastest students the reversed total still correlates with the depression
score at
0.58.
Turning the values back restores the button, and a high button on one sheet
tends to go with a high button on the next. From 2 seconds up the reversed total
gives −0.03.

We also looked for scoring rules. The article[^5] describes who answered and
how the seconds were timed, and its text says nothing about reversing. The
published stress total is counted from 0, and we do not know whether the web
form or a later script turned the values round. For scoring details it points to the authors' code
repository, where we found the fourteen questions without answer options or
scoring direction. We could not open the supplementary table, which may say
more.

{{% /lectures/deeper %}}

The article by the makers of the data says nothing about reversing. But the stress total that
they publish is the plain sum of the stored answers in all rows but one. Whoever
turned the values round, for scoring it makes no difference: **add them as they
are**.

{{% lectures/takeaway %}}

Before you reverse a question, find out whether somebody already has.

{{% /lectures/takeaway %}}

That settles the direction. It does not settle whom to believe.

{{% lectures/code %}}

``` r
negative <- rowSums(raw[items[-turned]])
positive <- rowSums(raw[items[turned]])
pace <- cut(raw$pss_sec, c(0, 1, 2, 3, 4, 5, Inf), right = FALSE,
            labels = c("under 1", "1 to 2", "2 to 3",
                       "3 to 4", "4 to 5", "5 or more"))
speed <- do.call(rbind, lapply(split(seq_along(pace), pace),
  function(i) {
    data.frame(students = length(i),
               two_kinds = cor(negative[i], positive[i]),
               negative_phq = cor(negative[i], phq[i]),
               positive_phq = cor(positive[i], phq[i]))
  }))
round(speed, 2)
```

              students two_kinds negative_phq positive_phq
    under 1        597     -0.80         0.66        -0.47
    1 to 2         320     -0.09         0.62         0.23
    2 to 3         722      0.34         0.70         0.45
    3 to 4         870      0.41         0.65         0.49
    4 to 5         729      0.47         0.67         0.53
    5 or more      762      0.43         0.67         0.46

``` r
library(ggplot2)
speed$pace <- factor(rownames(speed), levels = rev(rownames(speed)))
ends <- sapply(split(seq_along(pace), pace), function(i)
  cor.test(negative[i], positive[i])$conf.int)
speed$low <- ends[1, ]
speed$high <- ends[2, ]
ggplot(speed, aes(two_kinds, pace)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = low, xmax = high), size = 0.8,
                  colour = "#0f7981") +
  geom_text(aes(x = two_kinds - 0.14 * (abs(two_kinds) < 0.2),
                label = sprintf("%.2f", two_kinds)),
            nudge_y = 0.38) +
  annotate("text", x = -0.42, y = "5 or more",
           label = "pull apart") +
  annotate("text", x = 0.42, y = "under 1",
           label = "rise together") +
  scale_x_continuous(limits = c(-0.95, 0.75)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.7))) +
  labs(x = "Negative with positive items",
       y = "Seconds a question")
```

{{% /lectures/code %}}

## One cleaning, for every chapter

Every later chapter that uses these students keeps a record only if

- the age is from 18 to 60;
- the finger did not stay on one button for all fourteen stress questions;
- a typical question took at least a second, on both the PHQ-9 and the PSS.

{{% lectures/table %}}
<div class="table-scroll">

| Step                      | Records |
|:--------------------------|--------:|
| Records in the file       |   4,000 |
| Age outside 18 to 60      |      36 |
| One button throughout     |     249 |
| Under a second a question |     527 |
| Records left              |   3,188 |

</div>
<!--slot-->
Students. A record that breaks several rules is counted at the first.
{{% /lectures/table %}}

The last two rules remove about
19 records in
100. No check catches every careless answer.[^6] Ours will have removed a
few honest people and kept a few who clicked at random. The line at one second
is our choice; half a second or two seconds change the link between stress and
depression little. Pick yours before you see your result, and report it.

{{% lectures/deeper %}}
Is one second the right line?
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Line  | Students | Mean PHQ-9 | Link with stress |
|:------|---------:|-----------:|-----------------:|
| 0.5 s |    3,531 |       3.31 |             0.60 |
| 1 s   |    3,188 |       3.44 |             0.65 |
| 2 s   |    2,524 |       3.91 |             0.66 |

</div>
<!--slot-->
The other two rules are kept.
{{% /lectures/table %}}

The mean depression score creeps up as the line gets stricter, because the
faster students that it removes had reported fewer symptoms.

To find who pressed one button throughout, the positive items are first turned
back, so that they read as they were pressed. The scores add them as stored.

{{% lectures/code %}}

``` r
sapply(c("0.5 s" = 0.5, "1 s" = 1, "2 s" = 2), function(limit) {
  keep <- !outside & !same_button &
    raw$phq_sec >= limit & raw$pss_sec >= limit
  x <- raw[keep, ]
  dep <- rowSums(x[paste0("phq", 1:9)])
  stress <- rowSums(x[items]) - 14
  c(students = nrow(x), mean_phq = mean(dep),
    with_stress = cor(stress, dep))
}) |> round(2)
```

                  0.5 s     1 s     2 s
    students    3531.00 3188.00 2524.00
    mean_phq       3.31    3.44    3.91
    with_stress    0.60    0.65    0.66

{{% /lectures/code %}}
{{% /lectures/deeper %}}

With the rules applied, stress and depression correlate at
0.65. Reverse the seven items once more and it is
−0.01: no link
at all. A last check finds one stress question, about things you have to
accomplish, that does not go with the other thirteen. We keep it, because that
is the scale as published.

{{% lectures/deeper %}}
Does every question go with the rest?
<!--slot-->

Correlate each stress question with the sum of the other thirteen. After any
reversing, all should be positive.

<figure id="fig-items">
<img src="figures/fig-items-1.svg" alt="Fourteen horizontal lines from zero, one for each stress question. Thirteen reach to the right, to between about 0.4 and 0.65. Question 12, things to accomplish, points slightly left of zero." loading="lazy">
<figcaption>Figure 3: Students after cleaning. How each stress question goes with the other thirteen: only question 12 does not.</figcaption>
</figure>

Question 12 asks about thinking of things you have to accomplish, which a calm,
busy person may well do. The chapter on
[structure](/lectures/psychological-statistics/efa/) is the place to question it.

{{% lectures/code %}}

``` r
rest <- function(i) {
  cor(mind[[i]], rowSums(mind[setdiff(items, i)]))
}
round(sapply(items, rest), 2)
```

     pss1  pss2  pss3  pss4  pss5  pss6  pss7  pss8  pss9 pss10 pss11 pss12 pss13 
     0.50  0.59  0.56  0.46  0.59  0.62  0.66  0.38  0.66  0.49  0.42 -0.08  0.58 
    pss14 
     0.56 

``` r
agree <- data.frame(question = factor(1:14, levels = 14:1),
                    r = sapply(items, rest),
                    odd = items == "pss12")
ggplot(agree, aes(r, question, colour = odd, shape = odd)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_segment(aes(x = 0, xend = r, yend = question),
               linewidth = 1) +
  geom_point(size = 3) +
  annotate("text", x = 0.04, y = "12", hjust = 0,
           label = "things to accomplish") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_shape_manual(values = c(16, 17), guide = "none") +
  scale_x_continuous(limits = c(-0.15, 0.7)) +
  labs(x = "Correlation with the other 13",
       y = "Stress question")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
mind <- read.csv("../../data/mind.csv")
# seven stress items are stored reversed, see "You Cannot Weigh Sadness"
pressed <- mind[paste0("pss", 1:14)]
turned <- c(4, 5, 6, 7, 9, 10, 13)
pressed[turned] <- 6 - pressed[turned]
same_button <- apply(pressed, 1, function(x) length(unique(x)) == 1)
too_fast <- mind$phq_sec < 1 | mind$pss_sec < 1
mind <- mind[mind$age >= 18 & mind$age <= 60 &
               !same_button & !too_fast, ]
mind$phq <- rowSums(mind[paste0("phq", 1:9)])
mind$gad <- rowSums(mind[paste0("gad", 1:7)])
mind$isi <- rowSums(mind[paste0("isi", 1:7)])
mind$stress <- rowSums(mind[paste0("pss", 1:14)]) - 14 # 0 to 56
```

``` r
c(start = nrow(raw),
  age = sum(outside),
  same_button = sum(same_button & !outside),
  too_fast = sum(too_fast & !same_button & !outside),
  left = nrow(mind))
```

          start         age same_button    too_fast        left 
           4000          36         249         527        3188 

{{% lectures/then %}}
Is one second the right line?
{{% /lectures/then %}}
{{% lectures/then %}}
Does every question go with the rest?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Who answered?

The 3,188 students left are 21 years old on
average, and 67% are women. They
studied at Xinxiang Medical University and answered Chinese versions of the
scales in early 2021, during the pandemic.

They are not our patients, who are mostly middle-aged or older, in another
country, and sent in about their hearts. We may borrow the **method**, not the
numbers, and we may not assume that "feeling tired" says the same about a
student and a [heart patient](/lectures/psychological-statistics/invariance/).

## Now there are scores

<figure id="fig-scores">
<img src="figures/fig-scores-1.svg" alt="Four histograms. Depression, anxiety and insomnia scores pile up at or near zero and trail off to the right. Stress scores form a rough hill centred near 18." loading="lazy">
<figcaption>Figure 4: The four sum scores of 3,188 students. Each bar is one point of the score, and each panel has its own axes.</figcaption>
</figure>

Depression, anxiety and insomnia have a **floor**: many students sit at the
lowest possible value, 46% of them on
anxiety, and the scale cannot tell them apart. These shapes are **skewed**,
with a long tail to the right, so report the
[median and quartiles](/lectures/biostatistics/intro/). Stress makes a hill
instead.

Most students score "minimal" on depression, but a total hides single answers.
On the question about death and self-harm, 200 answered
above 0, and 18 of them had a total in the
"minimal" band. We cannot know what happened to any of these students. A real study plans, before the first answer comes in, who reads that
question and how soon.

And never write "6 in 100 students are
depressed". That many screened at 10 or more, once, on a form they filled in
themselves.

{{% lectures/deeper %}}
For a report: the methods sentence, means and bands
<!--slot-->

In a methods section, this is the sentence:

> Depression was measured with the PHQ-9 (total 0 to 27). From 4,000
> records we excluded 36 with an age outside 18 to 60,
> 249 that gave the same response to all 14 PSS
> items, and 527 with a median below 1 s
> per question on the PHQ-9 or PSS. PSS items were stored already
> reverse-scored and were summed as stored. The median PHQ-9 score of the
> 3,188 students was 3 (quartiles
> 0 and 5), and
> 5.6% scored 10 or more.

Every decision that changes a score is in it, so that a reader can judge or
repeat it.[^7]

About the students, the paper adds that they heard of the survey through their
class counsellors and took part voluntarily, in February and March 2021. It
says nothing about a follow-up.

The median is the score in the middle, and the middle half lies between the
quartiles. In the "minimal" depression band are
68% of the students.

{{% lectures/table %}}
<div class="table-scroll">

| Score      | Median | Middle half | At zero |
|:-----------|-------:|------------:|--------:|
| Depression |      3 |      0 to 5 |     27% |
| Anxiety    |      1 |      0 to 3 |     46% |
| Insomnia   |      2 |      0 to 4 |     30% |
| Stress     |     18 |    13 to 24 |      0% |

</div>
<!--slot-->
Students. The median is the score in the middle.
{{% /lectures/table %}}

Later chapters also quote the mean, with the
[standard deviation](/lectures/biostatistics/intro/) (SD), a typical distance
from the mean. For skewed scores the median says more.

{{% lectures/table %}}
<div class="table-scroll">

| Score      | Mean |  SD |
|:-----------|-----:|----:|
| Depression |  3.4 | 3.6 |
| Anxiety    |  2.0 | 2.9 |
| Insomnia   |  2.9 | 3.4 |
| Stress     | 18.4 | 8.2 |

</div>
<!--slot-->
Students after cleaning.
{{% /lectures/table %}}
{{% lectures/table %}}
<div class="table-scroll">

| Depression band   | Students |
|:------------------|---------:|
| minimal           |    2,164 |
| mild              |      847 |
| moderate          |      133 |
| moderately severe |       37 |
| severe            |        7 |

</div>
<!--slot-->
PHQ-9 bands. A band is not a diagnosis.
{{% /lectures/table %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
labels <- c("Depression", "Anxiety", "Insomnia", "Stress")
scores <- data.frame(
  scale = factor(rep(labels, each = nrow(mind)), levels = labels),
  score = c(mind$phq, mind$gad, mind$isi, mind$stress))
ggplot(scores, aes(score)) +
  geom_histogram(binwidth = 1) +
  facet_wrap(~scale, scales = "free", ncol = 2) +
  labs(x = "Sum score", y = "Students")
```

``` r
summary_of <- function(x) {
  c(mean = mean(x), sd = sd(x), median = median(x),
    zero = mean(x == 0))
}
four <- c("phq", "gad", "isi", "stress")
round(sapply(mind[four], summary_of), 2)
```

            phq  gad  isi stress
    mean   3.44 2.05 2.95  18.41
    sd     3.55 2.87 3.42   8.19
    median 3.00 1.00 2.00  18.00
    zero   0.27 0.46 0.30   0.00

``` r
band <- cut(mind$phq, c(-1, 4, 9, 14, 19, 27), labels = bands)
as.data.frame(table(band))
```

                   band Freq
    1           minimal 2164
    2              mild  847
    3          moderate  133
    4 moderately severe   37
    5            severe    7

{{% /lectures/code %}}

## Is three points a lot?

The team, meanwhile, has run a trial of counselling against friendly phone
calls in our heart patients, with a PHQ-9 every week. **The trial is
simulated.** A script made up every answer, no patient was counselled, and it
says nothing about whether counselling works.

{{% lectures/table %}}
<div class="table-scroll">

| Group       | Before | Week 12 |
|:------------|-------:|--------:|
| Counselling |   12.0 |     7.0 |
| Phone calls |   11.5 |     9.5 |

</div>
<!--slot-->
Simulated trial: mean depression score of the patients still there at week 12.
{{% /lectures/table %}}

The counselled patients end
2.5 points lower, though
they started 0.5
higher. Compare patients who started at the same score, and the gap is
2.75 points, with plausible values from
1.89 to 3.61 (a 95%
confidence interval). Only 232 of
302 patients still had a score at week 12, which
is a problem for another day.

"Three points," says the director, who holds the clinic's budget. "Is that a
lot?"

We can now put a number on how somebody feels: ask several questions, check the
answers, add them up, and remember what the sum cannot say. We cannot yet say
how big a point is. That is the next chapter,
[How Big Is a Point?](/lectures/psychological-statistics/effect/)

{{% lectures/code %}}

``` r
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
last <- subset(therapy, week == 12 & !is.na(phq))
aggregate(phq ~ arm, data = last, FUN = mean)
```

              arm      phq
    1       calls 9.454545
    2 counselling 7.000000

``` r
first <- subset(therapy, week == 0 & patient %in% last$patient)
starts <- with(first, tapply(phq, arm, mean))
ends <- with(last, tapply(phq, arm, mean))
# compare patients who started at the same score
both <- merge(last[c("patient", "arm", "phq")],
              first[c("patient", "phq")],
              by = "patient", suffixes = c("_12", "_0"))
fit <- lm(phq_12 ~ arm + phq_0, data = both)
gap <- -coef(fit)[["armcounselling"]]
plausible <- sort(unname(-confint(fit)["armcounselling", ]))
c(gap = gap, low = plausible[1], high = plausible[2])
```

         gap      low     high 
    2.752389 1.889879 3.614898 

{{% /lectures/code %}}

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the widely
    shared [heart.csv](/lectures/data/heart.csv), which has its own column codes.

[^2]: Su, Z. (2023). *Data from: Temporal dynamics in psychological
    assessments* &#91;Dataset&#93;. Zenodo. <https://doi.org/10.5281/zenodo.10423537>.
    Licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
    [mind.csv](/lectures/data/mind.csv) is a random 4,000 of its 24,292
    students, left untidied on purpose.

[^3]: Kroenke, K., Spitzer, R. L., & Williams, J. B. W. (2001). The PHQ-9:
    validity of a brief depression severity measure. *Journal of General
    Internal Medicine*, 16(9), 606-613.
    <https://doi.org/10.1046/j.1525-1497.2001.016009606.x>

[^4]: Cohen, S., Kamarck, T., & Mermelstein, R. (1983). A global measure of
    perceived stress. *Journal of Health and Social Behavior*, 24(4), 385-396.
    <https://doi.org/10.2307/2136404>

[^5]: Su, Z., Liu, R., Wei, Y., et al. (2024). Temporal dynamics in
    psychological assessments: a novel dataset with scales and response times.
    *Scientific Data*, 11, 1046. <https://doi.org/10.1038/s41597-024-03888-8>

[^6]: Meade, A. W., & Craig, S. B. (2012). Identifying careless responses
    in survey data. *Psychological Methods*, 17(3), 437-455.
    <https://doi.org/10.1037/a0028085>

[^7]: Flake, J. K., & Fried, E. I. (2020). Measurement schmeasurement:
    questionable measurement practices and how to avoid them. *Advances in
    Methods and Practices in Psychological Science*, 3(4), 456-465.
    <https://doi.org/10.1177/2515245920952393>
