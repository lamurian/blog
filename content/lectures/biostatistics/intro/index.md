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


It is your first morning at the heart clinic. Before you find the coffee
machine, a senior doctor puts a folder on your desk. It holds the records of
303 patients who came in with a suspected heart problem.

"Have a look," the doctor says. "I am presenting these patients at noon. Tell me
what a typical one looks like."

It sounds like a small favour. It will take us this whole chapter, and the
patients in this folder will stay with us for the rest of the course.

## Reading the folder does not help

The obvious way to get to know the patients is to read about them. In `R`, the
folder is a file, and opening it takes one line. We then look at the first few
rows and a few of the columns.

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

Each row is a patient and each column is something we know about them: age in
years, sex (1 for male, 0 for female), blood pressure at rest, cholesterol, and
the highest heart rate reached during an exercise test. You can
[download the same file](/lectures/data/heart.csv) and follow along.

These are real people. Their records were collected at the Cleveland Clinic in
the 1980s and published for research.[^1] The folder has already been
copied many times since, and copies have a habit of going wrong. Remember that.
It will matter in a later chapter.

Now read the rows again. The first patient is a 63-year-old man, the second a
37-year-old man, the third a 41-year-old woman. By the sixth you will have
forgotten the first, and there are 297 to go. Reading gives us individuals. The
doctor asked for something that no single row contains.

So we need to replace many numbers with a few, and lose as little as possible on
the way. That is what descriptive statistics is for.

## Counting is already an answer

Start with the simplest thing we can do to a pile of records, which is to count it.

``` r
nrow(heart)
```

    [1] 303

``` r
sum(heart$sex == 1)
```

    [1] 207

There are 303 patients, and 207 of them are men.
We call the total number of elements \(n\).

On its own, "207 men" says little. It would be nearly
everybody in a folder of 210, and almost nobody in a folder of ten thousand. A
count needs the total beside it, so we divide one by the other and get a
**proportion**, where \(g\) is the size of the group we care about:

$$p = \frac{g}{n}$$

Let us use it on a question with some medicine in it. By a common rule of thumb,
a cholesterol of 240 mg/dL or more counts as high. How many of our patients are
there?

``` r
mean(heart$chol >= 240)
```

    [1] 0.5115512

About 51%, so roughly every second patient.
(The comparison gives `TRUE` or `FALSE` for each patient. `R` counts those as 1
and 0, which is why their mean is the proportion.)

We have something to say at noon: *two in three are men, and half have high
cholesterol.* But "high" squeezes a 241 and a 400 into the same word. The doctor
will ask how high.

## The average lies

One number to stand for everybody's cholesterol: surely that is the average. Take
the first five patients, few enough to check by hand.

``` r
five <- heart$chol[1:5]
five
```

    [1] 233 250 204 236 354

``` r
mean(five)
```

    [1] 255.4

Add them up, divide by how many there are. We write each value as \(x_i\) and
their average, or **mean**, as \(\bar{x}\):

$$\bar{x} = \frac{1}{n} \sum_{i=1}^{n} x_i$$

Now look at what we got. The mean is 255, yet four of the five
patients are *below* it. We asked for a typical patient and got a number that
describes none of them. The culprit is the fifth patient, with 354. The
mean shares everything out equally, so one very large value lifts it for everyone.

Does this still happen with the whole folder?

``` r
library(ggplot2)
ggplot(heart, aes(chol)) +
  geom_histogram(binwidth = 15) +
  geom_vline(xintercept = mean(heart$chol)) +
  geom_vline(xintercept = median(heart$chol),
             linetype = "dashed") +
  labs(x = "Cholesterol (mg/dL)", y = "Patients")
```

<figure id="fig-centre">
<img src="figures/fig-centre-1.svg" alt="Histogram of cholesterol. Most patients lie between 150 and 350 mg/dL, with a long thin tail to the right that ends in a single patient at 564. The mean line stands slightly to the right of the median line." loading="lazy">
<figcaption>Figure 1: Cholesterol of all 303 patients. The solid line is the mean, the dashed line the median.</figcaption>
</figure>

It does, more gently. Most patients in <a href="#fig-centre" class="quarto-xref">Figure 1</a> stand together in the middle,
but a thin tail reaches to the right, all the way to one woman of
67 with a cholesterol of 564.
That tail has no partner on the left, and the mean leans towards it.

The mean is not wrong. It tells the truth about the *total*: it is what everybody
would have if cholesterol were shared out evenly. It misleads us only when we
take it for the patient in the middle.

## Ask the one in the middle

If we want the patient in the middle, we could simply go and find them. Line the
five patients up from lowest to highest and point at the third.

``` r
sort(five)
```

    [1] 204 233 236 250 354

``` r
median(five)
```

    [1] 236

This is the **median**. The fifth patient could have a cholesterol of 354 or of
3,540, and the median would not move, because it cares about the order and not
the distance.

With an even number of patients nobody stands exactly in the middle, so we take
the two who come closest and split the difference:

$$m = \begin{cases} x_{\left(\frac{n+1}{2}\right)} & \text{if } n \text{ is odd} \\ \frac{1}{2} \left(x_{\left(\frac{n}{2}\right)} + x_{\left(\frac{n}{2} + 1\right)} \right) & \text{if } n \text{ is even} \end{cases}$$

The brackets around the index mean "after sorting". Our folder has an odd number,
so one patient does stand in the middle:

``` r
mean(heart$chol)
```

    [1] 246.264

``` r
median(heart$chol)
```

    [1] 240

The dashed line in <a href="#fig-centre" class="quarto-xref">Figure 1</a> is the median, 240, and the
solid one is the mean, 246. When the two agree, the data
are roughly balanced around the centre. When they part, the mean has gone towards
the longer tail. The gap between them is a clue you get for free.

So the typical patient has a cholesterol of about 240. It is a quarter to twelve.
Are we done?

## Two groups, one average

Before you close the folder, try one more thing. The clinic coded the kind of
chest pain each patient described. Compare the patients with code 1 and code 2:

``` r
pain <- subset(heart, cp %in% c(1, 2))
aggregate(chol ~ cp, data = pain, FUN = mean)
```

      cp     chol
    1  1 244.7800
    2  2 243.1724

The averages are 245 and
243. By everything we have learnt so far,
these are the same patients. Now look at them.

``` r
set.seed(1) # scatter the dots the same way every time
ggplot(pain, aes(chol, factor(cp))) +
  geom_jitter(height = 0.15, width = 0, alpha = 0.6) +
  labs(x = "Cholesterol (mg/dL)", y = "Chest-pain code")
```

<figure id="fig-groups">
<img src="figures/fig-groups-1.svg" alt="Two rows of dots, one dot per patient. Both rows centre near 240 mg/dL. Group 1 stays between about 160 and 340, while group 2 stretches from about 125 to 420, with one patient at 564." loading="lazy">
<figcaption>Figure 2: Cholesterol in two chest-pain groups with nearly the same mean.</figcaption>
</figure>

The first group keeps close together. The second wanders much further out on both
sides. Tell the doctor "about 240" for both, and you would be right on average
and wrong about a good number of people. A centre without a **spread** is half an
answer.

## The distances that cancel out

How far is a patient from the average? Subtract and see. We call this the
**deviation**, \(x_i - \bar{x}\).

``` r
deviation <- five - mean(five)
deviation
```

    [1] -22.4  -5.4 -51.4 -19.4  98.6

One number per patient again. We want one number for all, so we do what worked
before and average them:

``` r
round(mean(deviation), 10)
```

    [1] 0

Zero. Try any other five patients and you will get zero again. The mean is
the balance point of the data, so the distances above it always cancel the
distances below it. This is a property of the mean, and no larger sample will
save us.

The trouble is the minus signs. One way out is to drop them, which gives the
**mean absolute deviation**:

``` r
mean(abs(deviation))
```

    [1] 39.44

"On average, a patient is 39 away from the mean." It
is a perfectly good answer, and easy to explain. The other way out is to square
each deviation, which removes the sign as well, and then average the squares.
That gives the **variance**. Most of statistics went this way, because squares are
far easier to work with in the mathematics that comes later.

Squares have one drawback: the unit is squared too, and nobody has a feeling for
mg²/dL². So we take the square root at the end and are back in mg/dL. That is the
**standard deviation**:

$$s = \sqrt{\frac{1}{n-1} \sum_{i=1}^n (x_i - \bar{x})^2}$$

Squaring also gives distant patients more say, so expect it to be a little larger
than the mean absolute deviation. For our two groups:

``` r
aggregate(chol ~ cp, data = pain, FUN = sd)
```

      cp     chol
    1  1 43.22617
    2  2 60.25685

Nearly the same centre, but a spread of 43
against 60. What we saw in <a href="#fig-groups" class="quarto-xref">Figure 2</a> now
has a number.

## Why divide by one less?

You may have noticed something odd in that formula. We averaged \(n\) squares, but
we divided by \(n - 1\).

The doctor does not really care about these 303 people alone. The question behind
the question is about *all* patients like them, including the ones who will walk
in tomorrow. All of them together are the **population**, and its true values are
called **parameters**. We only ever hold a **sample**, and what we compute from it,
the **statistics**, are our best guesses at those parameters.

For the spread, the plain average guesses too low. We measure each distance from
the mean of our own sample, and that mean sits as close to its own patients as any
number can. The true mean would be further away.

We can watch this happen. Pretend for a moment that the folder is the whole
population, so that we know the true variance. Then draw five patients at random,
guess the variance both ways, and repeat ten thousand times.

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

Dividing by \(n\) falls well short of the truth. Dividing by \(n - 1\) lands close
to it. This is **Bessel's correction**, and `sd()` and `var()` in `R` apply it for
you. With five patients it matters a lot; with 303 you would hardly notice.

## Cutting the line into equal parts

The standard deviation measures distance from the mean, so it inherits the mean's
weakness for extreme values. If we trust the median more, we can describe the
spread in the same spirit: line everybody up and see where the cuts fall.

The median cuts the line in half. Cut it into four equal parts instead and we get
the **quartiles**. Any such cut is a **quantile**, and we can ask for whichever we
like.

``` r
quantile(heart$chol)
```

       0%   25%   50%   75%  100% 
    126.0 211.0 240.0 274.5 564.0 

A quarter of the patients are below 211, and a quarter
are above 274.5. The middle half lives between those two,
in the **interquartile range**. A box plot is a drawing of these numbers:

``` r
ggplot(heart, aes(chol)) +
  geom_boxplot() +
  labs(x = "Cholesterol (mg/dL)") +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

<figure id="fig-box">
<img src="figures/fig-box-1.svg" alt="Horizontal box plot of cholesterol. The box runs from 211 to about 275 with a line at 240. The whiskers reach from 126 to about 360, and five separate points lie beyond them, the last at 564." loading="lazy">
<figcaption>Figure 3: The box holds the middle half of the patients, and the thick line in it is the median. Points far from the box are drawn one by one.</figcaption>
</figure>

The woman at 564 stands alone on the far right. She has not moved
the box, and the plot does not hide her either.

## Five minutes to noon

Which numbers do we hand over? A centre always travels with its own kind of spread:

- when the data are roughly balanced, the mean and standard deviation, written
  \(\bar{x} \pm s\);
- when there is a long tail or a few extreme values, the median with the first and
  third quartile.

Our cholesterol values have a tail, so we take the second. This is the note that
goes back to the doctor:

> We have 303 patients, about two thirds of them men. Their median
> cholesterol is 240 mg/dL, and the middle half lies between
> 211 and 274.5.
> Half of them are at or above the usual limit. One patient, at 564,
> deserves a second look.

Four short sentences for 303 lives. A great deal is missing, but nothing in it is
misleading, and that was the job.

The doctor reads it, nods, and stops at the last line. "This one with
564. Is that *unusual*, or do we just see such a patient now and
then?"

We can say she is far from the centre. We cannot yet say how surprised to be. For
that we need to know what chance alone can do, and that is the
[next chapter](/lectures/biostatistics/data/).

## The symbols in one place

Statistics keeps the sample and the population apart by giving them different
letters. You will meet these throughout the course.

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

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which has its own
    column codes.
