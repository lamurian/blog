---
title: Meet the Patients
description: >-
  A folder with 303 heart patients lands on your desk, and somebody asks what a
  typical patient looks like. Answering honestly takes a proportion, two kinds
  of average, and a way to say how much people differ.
date: 2020-09-05T00:00:00.000Z
weight: 10
tags:
  - descriptive-statistics
  - r
math: true
aliases:
  - /lectures/biostat-ukrida/01-intro/
  - /lectures/biostat-ukrida/01-intro/slide/
  - /note/biostat-ukrida/01-intro/
  - /note/biostat-ukrida/01-intro/slide/
params:
  kind: lecture
---


It is your first morning at the heart clinic, where you have been hired to look
after the numbers. Before you find the coffee machine, a senior doctor puts a
folder on your desk.

"303 patients," the doctor says. "They are not ours. They were
examined at the Cleveland Clinic in the 1980s, every one of them sent there with a
suspected heart problem, and the records were published for research.[^1]
This is a copy of a copy. We start keeping records of our own next year. Until
then this folder is what we have, and I think there is a paper in it."

The paper can wait. At noon the doctor is presenting the folder to the rest of the
clinic and wants one thing from you before then, which is what a typical patient
looks like.

## Reading the folder does not help

The obvious way to get to know the patients is to read about them. The folder is
one large table, with a row for each patient and a column for each thing that was
written down about them.

{{% lectures/table %}}
<div class="table-scroll">

| Age | Sex   | Blood pressure | Cholesterol |
|----:|:------|---------------:|------------:|
|  63 | Man   |            145 |         233 |
|  37 | Man   |            130 |         250 |
|  41 | Woman |            130 |         204 |
|  56 | Man   |            120 |         236 |
|  57 | Woman |            120 |         354 |
|  57 | Man   |            140 |         192 |

</div>
<!--slot-->
The first six patients. Blood pressure at rest is in mm Hg, cholesterol in mg/dL.
{{% /lectures/table %}}

Cholesterol is a fatty substance in the blood, counted here in milligrams per
tenth of a litre (mg/dL). You can
[download the whole file](/lectures/data/heart.csv).

These are real people, and the rows are all that anybody here will ever know of
them.

Now read the rows again. The first patient is a 63-year-old man,
the second a 37-year-old man, the third a 41-year-old
woman. By the sixth you will have forgotten the first, and there are
297 to go. Reading gives us one person at a time, and the doctor
asked for something that no single row contains.

So we have to replace many numbers with a few, and lose as little as we can on
the way. That work is called **descriptive statistics**.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
head(heart[, c("age", "sex", "trestbps", "chol", "thalach")])
```

      age sex trestbps chol thalach
    1  63   1      145  233     150
    2  37   1      130  250     187
    3  41   0      130  204     172
    4  56   1      120  236     178
    5  57   0      120  354     163
    6  57   1      140  192     148

{{% /lectures/code %}}

## Counting is already an answer

The simplest thing to do with a pile of records is to count it.

There are 303 patients, and 207 of them are men.

By itself "207 men" says little. It would be nearly everybody
in a folder of 210 and almost nobody in a folder of ten thousand, so a count needs
its total beside it. Divide the one by the other and you have a **proportion**,
the share of the whole. Here it is 68 men in
every 100 patients, about two in three.

The same sum answers a question with some medicine in it. By a common rule of
thumb, a cholesterol of 240 mg/dL or more counts as high.

155 of our patients are that high, or
51%, which is roughly every second one.

You now have something for noon. Two in three are men, and half have high
cholesterol. But "high" puts a 241 and a 400 under one word, and the doctor will
want to know how high.

{{% lectures/code %}}

``` r
nrow(heart)
```

    [1] 303

``` r
sum(heart$sex == 1)
```

    [1] 207

``` r
mean(heart$chol >= 240)
```

    [1] 0.5115512

{{% /lectures/code %}}

## The average lies

One number for everybody's cholesterol ought to be the average. Picture five
patients who pool their cholesterol and share it out in equal parts, as friends
split a bill. We take the first five in the folder, few enough to check by hand.

{{% lectures/walkthrough id="1" %}}
What is the average cholesterol of the first five patients?
<!--slot-->

1.  Add up their five values, in mg/dL.

    233 + 250 + 204 + 236 + 354 = 1,277

2.  Share the total out equally among them.

    1,277 / 5 = 255.4

{{% lectures/result %}}

The average is 255.4 mg/dL, and
4 of the 5 patients are below it.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\bar{x} = \frac{1}{n} \sum_{i=1}^{n} x_i$$

\(x_i\) is the value of one patient, \(n\) the number of patients, and
<span class="lc-nowrap">\(\bar{x}\),</span> said "x bar", their average. The sign \(\sum\) means "add them all
up".

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
five <- heart$chol[1:5]
five
```

    [1] 233 250 204 236 354

``` r
mean(five)
```

    [1] 255.4

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We asked for a typical patient and got a number that describes none of the five.
The fifth patient, with 354, is the reason. This equal share is called the
**mean**, and one very large value lifts it for everybody.

The whole folder shows the same thing more gently. A **histogram** draws all the
patients at once, and each of its bars counts the patients in one narrow band of
cholesterol.

<figure id="fig-centre">
<img src="figures/fig-centre-1.svg" alt="Histogram of cholesterol. Most patients lie between 150 and 350 mg/dL, with a long thin tail to the right that ends in a single patient at 564. The mean, 246, stands slightly to the right of the median, 240." loading="lazy">
<figcaption>Figure 1: All 303 patients. A thin tail reaches to the right, and the mean (solid line) stands a little above the median (dashed line), the value in the middle.</figcaption>
</figure>

Most patients in <a href="#fig-centre" class="quarto-xref">Figure 1</a> stand together, but a thin tail reaches to the
right, all the way to one woman of 67 with a
cholesterol of 564. The mean leans towards that tail, so that more than half of the patients are below the mean.

Nothing is wrong with the mean as a sum. It is everybody's equal share, and for a
question about the total it is the right number. It misleads when we take it for
the patient in the middle.

{{% lectures/takeaway %}}

The mean is everybody's equal share, and more than half of our patients are below
it.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
library(ggplot2)
ggplot(heart, aes(chol)) +
  geom_histogram(binwidth = 15) +
  geom_vline(xintercept = mean(heart$chol), colour = "#8a4b00",
             linewidth = 0.8) +
  geom_vline(xintercept = median(heart$chol),
             linetype = "dashed", linewidth = 0.8) +
  annotate("text", x = mean(heart$chol) + 8, y = Inf,
           label = "mean", hjust = 0, vjust = 1.5,
           colour = "#8a4b00") +
  annotate("text", x = median(heart$chol) - 8, y = Inf,
           label = "median", hjust = 1, vjust = 1.5) +
  labs(x = "Cholesterol (mg/dL)", y = "Patients")
```

{{% /lectures/code %}}

## Ask the one in the middle

If we want the patient in the middle, we can go and find that patient. Line the
five up from lowest to highest, as children are lined up for a class photograph,
and point at the third. In order, their values are
204, 233, **236**,
250, 354.

This is the **median**, the value in the middle once everybody stands in line.
Suppose the highest of the five had 3,540 instead of
354. The mean would jump to
893, and the median
would stay at 236, because it looks at the order and ignores the
distance.

With an even number of patients nobody stands exactly in the middle, and the
median is halfway between the two who are closest.

{{% lectures/keynumber %}}
240
<!--slot-->

mg/dL is the median cholesterol of all 303 patients. About half of
them are below it and about half above.

{{% /lectures/keynumber %}}

The mean is 246. When the two sides of the data mirror
each other, mean and median agree. Where they part, the mean has usually moved
towards the longer tail, so the gap between the two says something about the
shape before anything is drawn.

{{% lectures/deeper %}}
The median with an odd and an even number
<!--slot-->

Sort the values first and number them from the lowest. The brackets in
\(x_{(1)}, x_{(2)}, \dots\) say "after sorting". The median \(m\) of an odd
number of values is the one in the middle place:

$$m = x_{\left(\frac{n+1}{2}\right)}$$

For an even number it lies halfway between the two middle places:

$$m = \frac{1}{2} \left(x_{\left(\frac{n}{2}\right)} + x_{\left(\frac{n}{2} + 1\right)}\right)$$

With five patients, \(n\) is odd and the median is the value in place 3. Let the
sixth patient join the line. Now \(n\) is even, and the median lies halfway
between places 3 and 4:

{{% lectures/code %}}

``` r
six <- heart$chol[1:6]
sort(six)
```

    [1] 192 204 233 236 250 354

``` r
median(six)
```

    [1] 234.5

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So the typical patient has a cholesterol of about 240, and it
is a quarter to twelve.

{{% lectures/code %}}

``` r
sort(five)
```

    [1] 204 233 236 250 354

``` r
median(five)
```

    [1] 236

``` r
mean(heart$chol)
```

    [1] 246.264

``` r
median(heart$chol)
```

    [1] 240

{{% lectures/then %}}
The median with an odd and an even number
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two groups, one average

There is time for one more look. The records also say what kind of chest pain
each patient described. *Angina* is the pain of a heart that gets too little
blood. **Atypical angina** is only partly like it, and **non-anginal pain** does
not sound as if it came from the heart. We compare these two groups.

The first has 50 patients and a mean cholesterol of
245 mg/dL. The second has
87 and a mean of 243. By
everything this morning has taught us, they are the same kind of patient.

<figure id="fig-groups">
<img src="figures/fig-groups-1.svg" alt="Two rows of dots, one dot for each patient, each with a line at its mean near 244 mg/dL. With atypical angina the dots stay between 157 and 342. With non-anginal pain they stretch from 126 to 417, and one patient stands far off at 564." loading="lazy">
<figcaption>Figure 2: Two chest-pain groups with nearly the same mean (the upright line) and a different scatter.</figcaption>
</figure>

Each dot in <a href="#fig-groups" class="quarto-xref">Figure 2</a> is a patient. The first group keeps fairly close
together, from 157 to
342. The second wanders further out on both sides,
from 126 to 564. Tell
the doctor "about 240" for both, and you would be right on
average and wrong about a good many people. The two groups differ in their
**spread**, which is how far the patients lie from one another.

{{% lectures/code %}}

``` r
pain <- subset(heart, cp %in% c(1, 2))
aggregate(chol ~ cp, data = pain, FUN = mean)
```

      cp     chol
    1  1 244.7800
    2  2 243.1724

``` r
kinds <- c("Atypical angina", "Non-anginal pain")
pain$kind <- factor(pain$cp, labels = kinds)
middle <- aggregate(chol ~ kind, data = pain, FUN = mean)
set.seed(1) # scatter the dots the same way every time
ggplot(pain, aes(chol, 0)) +
  geom_jitter(height = 0.3, width = 0, alpha = 0.6, size = 2) +
  geom_vline(data = middle, aes(xintercept = chol)) +
  facet_wrap(~kind, ncol = 1) +
  labs(x = "Cholesterol (mg/dL)", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## The distances that cancel out

Spread can be a number too. Stand at the mean and measure how far each patient
is from you, and on which side. That is the patient's **deviation**, the value
minus the mean. It is below zero for a patient under the mean and above zero for
one over it.

<figure id="fig-balance">
<img src="figures/fig-balance-1.svg" alt="Five horizontal bars start at the mean, 255.4 mg/dL, one for each patient. Four reach to the left, by 22.4, 5.4, 51.4 and 19.4. One reaches to the right, by 98.6, as far as the other four together." loading="lazy">
<figcaption>Figure 3: Four of the five patients lie below their mean of 255.4 mg/dL and one far above it.</figcaption>
</figure>

We want one number for all five, so we take the mean of the deviations.

{{% lectures/walkthrough id="2" %}}
How far are the five patients from their mean, on average?
<!--slot-->

1.  Take the mean, 255.4, away from each value.

    −22.4, −5.4, −51.4, −19.4, +98.6

2.  Add them all up. Those below the mean cancel the one above it.

    −98.6 +
    98.6 = 0

3.  So drop the minus signs, and add again.

    22.4 + 5.4 + 51.4 + 19.4 + 98.6 =
    197.2

4.  Share that total equally among the five.

    197.2 / 5 =
    39.4

{{% lectures/result %}}

On average, one of these five patients is
39 mg/dL away from their mean. This is the
**mean absolute deviation**.

{{% /lectures/result %}}
{{% lectures/formula %}}

The deviations of any set of values from their own mean add up to zero:

$$\sum_{i=1}^{n} (x_i - \bar{x}) = 0$$

The mean absolute deviation takes each one without its sign:

$$\text{MAD} = \frac{1}{n} \sum_{i=1}^{n} |x_i - \bar{x}|$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
round(mean(deviation), 10)
```

    [1] 0

``` r
mean(abs(deviation))
```

    [1] 39.44

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The zero in step two is no accident. The mean is the balance point of the data,
like the pivot of a seesaw, so the distances below it always cancel those above
it, with five patients or with five thousand.

{{% lectures/code %}}

``` r
deviation <- five - mean(five)
deviation
```

    [1] -22.4  -5.4 -51.4 -19.4  98.6

``` r
who <- paste("Patient", 1:5)
gap <- data.frame(patient = factor(who, levels = rev(who)),
                  chol = five, away = five - mean(five))
gap$side <- ifelse(gap$away < 0, "below", "above")
gap$label <- sprintf("%+.1f", gap$away)
gap$nudge <- ifelse(gap$away < 0, 1.2, -0.2)
ggplot(gap, aes(chol, patient, colour = side)) +
  geom_vline(xintercept = mean(five), linewidth = 0.6) +
  geom_segment(aes(xend = mean(five), yend = patient),
               linewidth = 2) +
  geom_point(size = 3.5) +
  geom_text(aes(label = label, hjust = nudge)) +
  scale_colour_manual(
    values = c(above = "#8a4b00", below = "#0f7981"),
    guide = "none"
  ) +
  scale_x_continuous(limits = c(178, 385)) +
  labs(x = "Cholesterol (mg/dL)", y = NULL)
```

{{% lectures/then %}}
How far are the five patients from their mean, on average?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Square them, then go back

A second way to lose the minus signs is to square each distance, which means
multiplying it by itself. A square is never negative, so nothing cancels. Most of
statistics went this way, because squares are far easier for the mathematics
that comes later.

{{% lectures/walkthrough id="3" %}}
What is the standard deviation of the five patients?
<!--slot-->

1.  Square each distance.

    501.76; 29.16; 2,641.96; 376.36; 9,721.96

2.  Add up the squares.

    13,271.2

3.  Share the total among 4, one fewer than the number of
    patients. Shared among all five, it would guess too low for patients at
    large.

    13,271.2 / 4 =
    3,317.8

4.  Take the square root, the number that times itself gives the one above.

    √3,317.8 = 57.6

{{% lectures/result %}}

The standard deviation is 57.6 mg/dL. It is larger than the
39.4 from before, because squaring gives the
patient furthest away more say.

{{% /lectures/result %}}
{{% lectures/formula %}}

The variance \(s^2\) is what step three gives, and the standard deviation \(s\)
is its square root:

$$s^2 = \frac{1}{n-1} \sum_{i=1}^n (x_i - \bar{x})^2$$

$$s = \sqrt{s^2}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
sum(deviation^2)
```

    [1] 13271.2

``` r
var(five)
```

    [1] 3317.8

``` r
sd(five)
```

    [1] 57.60035

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The number from step three is the **variance**. It counts in squared units, and
nobody has a feeling for those. Its square root, the **standard deviation**, is
back in mg/dL and works as a typical distance from the mean. The larger it is,
the more the patients differ.

{{% lectures/table %}}
<div class="table-scroll">

| Chest pain       | Mean | Standard deviation |
|:-----------------|-----:|-------------------:|
| Atypical angina  |  245 |                 43 |
| Non-anginal pain |  243 |                 60 |

</div>
<!--slot-->
Cholesterol in mg/dL: the same centre, a different spread.
{{% /lectures/table %}}

The means are nearly the same, and the standard deviations are
43 and
60. What the eye saw in <a href="#fig-groups" class="quarto-xref">Figure 2</a> now has a
number.

{{% lectures/deeper %}}
Why divide by one less?
<!--slot-->

We squared five distances and then shared them among four. The reason starts with
the doctor, who does not really care about these 303 people alone.
The question behind the question is about *all* patients like them, including the
ones who will walk in tomorrow.

All of them together are the **population**, and its true values are called
**parameters**. We only ever hold a **sample**, and what we compute from it, the
**statistics**, are our best guesses at those parameters.

For the spread, the plain average of the squares guesses too low. We measure each
distance from the mean of our own sample, and no other number gives those
patients a smaller sum of squares. Measured from the true mean, which we do not
know, the squares would add up to more.

We can watch this happen. Pretend for a moment that the folder is the whole
population, so that we know the true variance. Then draw five patients at random,
putting each one back before the next draw. Guess the variance both ways, and
repeat ten thousand times.

{{% lectures/table %}}
<div class="table-scroll">

| Way of guessing   | Variance |
|:------------------|---------:|
| Divide by 5       |    2,182 |
| Divide by 4       |    2,728 |
| The true variance |    2,678 |

</div>
<!--slot-->
Average of 10,000 guesses, in squared mg/dL.
{{% /lectures/table %}}

Dividing by the number of patients falls well short of the truth. Dividing by one
less lands close to it. This is **Bessel's correction**, and the functions for
variance and standard deviation in `R` apply it for you. With five patients it
matters a lot; with 303 you would hardly notice. Strictly, it mends
the variance: its square root, the standard deviation, still runs a touch low.

{{% lectures/code %}}

``` r
set.seed(1)
guesses <- replicate(10000, {
  x <- sample(heart$chol, 5, replace = TRUE)
  squares <- (x - mean(x))^2
  c(divide_by_n = sum(squares) / 5,
    divide_by_n_minus_1 = sum(squares) / 4)
})
rowMeans(guesses)
```

            divide_by_n divide_by_n_minus_1 
               2182.111            2727.638 

``` r
# The true variance of the folder
mean((heart$chol - mean(heart$chol))^2)
```

    [1] 2677.561

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The standard deviation is measured from the mean, and so it shares the mean's
weakness for extreme values.

{{% lectures/code %}}

``` r
aggregate(chol ~ cp, data = pain, FUN = sd)
```

      cp     chol
    1  1 43.22617
    2  2 60.25685

{{% lectures/then %}}
Why divide by one less?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Cut the line into equal parts

The median has a spread of its own kind. The median cuts the line of patients in
half. Cut the line into four equal parts instead, and the three cut points are
the **quartiles**.

About a quarter of the patients are below 211 and
about a quarter above 274.5, so the middle half lives
between those two values. The width of that stretch,
63.5 mg/dL, is the
**interquartile range**. A **box plot** is a drawing of these numbers.

<figure id="fig-box">
<img src="figures/fig-box-1.svg" alt="Box plot of cholesterol. The box, marked middle half, runs from 211 to 274.5 with a line at 240. Lines reach out from it to 126 and to 360, and five separate dots lie beyond, the last at 564." loading="lazy">
<figcaption>Figure 4: The box holds the middle half of the patients, and the thick line in it is the median. Patients far from the box are drawn one by one.</figcaption>
</figure>

The woman at 564 stands alone on the far right. Had her value
been 1,000, the box would not have moved, and the plot would still show her.

{{% lectures/deeper %}}
Quantiles, and where the lines of a box plot stop
<!--slot-->

Any cut that leaves a chosen share of the values below it is a **quantile**. The
quartiles leave a quarter, a half and three quarters below, and you can ask for
whichever share you like. There are several rules for a cut that falls between
two patients, so two programs may differ a little.

In <a href="#fig-box" class="quarto-xref">Figure 4</a> each line stops at the furthest patient who is within one and a half
times the interquartile range of the box. Here that is
about 95 mg/dL, and
5 patients lie further out. This is a rule
for drawing. It does not say that their values are wrong.

The two kinds of spread need not agree. Here is the width of the middle half in
the two chest-pain groups:

It is 70 mg/dL for atypical angina and
56 for non-anginal pain, so the group with
the larger standard deviation has the narrower middle half. The standard
deviation listens to the few patients far out, and the quartiles do not.

{{% lectures/code %}}

``` r
aggregate(chol ~ cp, data = pain, FUN = IQR)
```

      cp chol
    1  1   70
    2  2   56

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
quantile(heart$chol)
```

       0%   25%   50%   75%  100% 
    126.0 211.0 240.0 274.5 564.0 

``` r
ggplot(heart, aes(chol)) +
  geom_boxplot() +
  annotate("text", x = median(heart$chol), y = 0.55,
           label = "middle half") +
  annotate("text", x = 470, y = 0.2, label = "far from the rest") +
  scale_y_continuous(limits = c(-0.45, 0.65)) +
  labs(x = "Cholesterol (mg/dL)") +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% lectures/then %}}
Quantiles, and where the lines of a box plot stop
{{% /lectures/then %}}
{{% /lectures/code %}}

## Five minutes to noon

Which numbers go to the doctor? A centre travels with its own kind of spread.

- Where the data are roughly balanced, the mean goes with the standard deviation.
- Where there is a long tail or a few extreme values, the median goes with the
  first and third quartile.

Our cholesterol has a tail, so the note uses the second pair.

{{% lectures/deeper %}}
For a report, and the symbols in one place
<!--slot-->

Call the number of patients \(n\) and the size of the group we care about <span class="lc-nowrap">\(g\).</span>
The proportion is then

$$p = \frac{g}{n}$$

The R code of this chapter finds a proportion with a mean: a comparison such as
"240 or more?" gives `TRUE` or `FALSE` for each patient, `R` counts those as 1
and 0, and the mean of ones and zeros is the share of ones.

A sentence in a paper says which pair it gives. For balanced data: "cholesterol
was 246 ± 52 mg/dL (mean ±
standard deviation)", written <span class="lc-nowrap">\(\bar{x} \pm s\).</span> For data with a tail, like ours:
"median cholesterol was 240 mg/dL (first and third quartile
211 and 274.5)". A proportion
goes with its count, as in "207 of 303
(68%) were men", so that a reader can see how
many people stand behind it.

Statistics keeps the sample and the population apart by giving them different
letters. You will meet these throughout the course.

<div class="table-scroll">

| Meaning                 | Sample (statistic) | Population (parameter) |
|:------------------------|:-------------------|:-----------------------|
| Data element            | \(x\)              | \(X\)                  |
| Number of elements      | \(n\)              | \(N\)                  |
| Proportion              | \(p\)              | \(P\)                  |
| Median                  | \(m\)              | \(M\)                  |
| Mean                    | \(\bar{x}\)        | \(\mu\)                |
| Standard deviation      | \(s\)              | \(\sigma\)             |
| Variance                | \(s^2\)            | \(\sigma^2\)           |
| Correlation coefficient | \(r\)              | \(\rho\)               |

</div>
{{% /lectures/deeper %}}

The note for the doctor has four sentences.

> We have 303 patients, about two thirds of them men. Their median
> cholesterol is 240 mg/dL, and the middle half lies between
> 211 and 274.5.
> Half of them are at or above the usual limit. One patient, at 564,
> deserves a second look.

Four sentences for 303 lives leave a great deal out. Nothing in them
misleads, and that was the job. The note describes people who were sent to one
clinic with a suspected heart problem, decades ago, and it says nothing about
people in the street.

The doctor reads it, nods, and stops at the last line. "This one with
564. Is she *unusual*, or does such a patient simply turn up now
and then?"

You can say that she is far from the centre. How surprised anybody should be is a
question about chance, and nobody has put that question to the folder yet. The
doctor looks at the clock, folds the note and takes it to the meeting.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which has its own
    column codes.
