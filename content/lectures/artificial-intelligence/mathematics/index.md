---
title: How a Machine Sees a Patient
description: >-
  A new patient walks in and the doctor asks for the most similar one in the
  folder. To answer, a machine must say in numbers what "similar" means, find a
  better guess step by step, and change its mind when new evidence arrives.
date: 2022-03-19T00:00:00.000Z
weight: 30
tags:
  - mathematics
  - machine-learning
  - r
math: true
aliases:
  - /lectures/aidv-fkui/04-math-ml/
  - /lectures/aidv-fkui/04-math-ml/slide/
  - /note/aidv-fkui/04-math-ml/
  - /note/aidv-fkui/04-math-ml/slide/
params:
  kind: lecture
---


You work at a heart clinic. You keep a folder with 303 records of
patients who came in with a suspected heart problem, one of them entered twice, and a
senior doctor keeps asking about them. We have
[drawn them](/lectures/artificial-intelligence/visualization/) two and three
columns at a time, and paper will not take many more.

This morning a new patient walks in. The doctor reads the chart, then turns to
you. "Find me the patient in our folder who is most like this one. I want to know
how that one did."

An experienced person would skim the records and say "that one". A machine must
be told what "like" means, in numbers.

## A patient is a row of numbers

These are real records from the Cleveland Clinic, collected in the
1980s.[^1] You can [download the file](/lectures/data/heart.csv). We take
patient 216 out of the folder to play the newcomer.

{{% lectures/table %}}
<div class="table-scroll">

| What was measured                  | Patient 216 |
|:-----------------------------------|------------:|
| Age in years                       |          43 |
| Blood pressure at rest (mm Hg)     |         132 |
| Cholesterol (mg/dL)                |         341 |
| Highest heart rate in exercise     |         136 |
| Dip in the heart tracing (ECG), mm |         3.0 |

</div>
<!--slot-->
The newcomer, as the machine sees this person.
{{% /lectures/table %}}

Such a list of numbers, in a fixed order, is called a **vector**: swap age and cholesterol, and you have
described somebody very strange.

{{% lectures/deeper %}}
Scalars, matrices, tensors and vector spaces
<!--slot-->

A single number, such as an age of 43, is a **scalar**. An ordered
list of numbers is a **vector**. A table of vectors stacked row by row is a
**matrix**, and ours has 303 rows and 5 columns.

A **tensor**, as programmers use the word, is a block of numbers with any number
of directions. We get one by counting patients by sex, chest pain during
exercise, and kind of chest pain all at once.

Two sexes, by two answers, by four kinds of pain: a block, not a sheet. Graphics
processors are popular in machine learning because they do such arithmetic in
bulk.

We can calculate with whole patients. Adding two vectors adds age to age and
cholesterol to cholesterol, and multiplying by a scalar stretches every entry.
That gives, for instance, the patient halfway between patients 162 and 99, and
the average patient, all 303 vectors added and divided by 303.
Neither of them need exist.

A collection in which you may add any two members, or multiply one by any number,
and always stay inside is a **vector space**, provided the usual rules of
arithmetic hold. All lists of five numbers form one, including people aged minus
40. Our patients are 303 points in a much larger space.

The **dimension** of the space is the number of independent directions you can
move in: with five columns, five.

{{% lectures/code %}}

``` r
counts <- table(sex = heart$sex, exang = heart$exang,
                cp = heart$cp)
dim(counts)
```

    [1] 2 2 4

``` r
(X[162, ] + X[99, ]) / 2
```

         age trestbps     chol  thalach  oldpeak 
       49.00   131.00   328.50   164.00     1.55 

``` r
round(colMeans(X), 1)
```

         age trestbps     chol  thalach  oldpeak 
        54.4    131.6    246.3    149.6      1.0 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
cols <- c("age", "trestbps", "chol", "thalach", "oldpeak")
X <- as.matrix(heart[, cols])
rownames(X) <- 1:nrow(X) # label each row with its patient
dim(X)
```

    [1] 303   5

``` r
X[216, ]
```

         age trestbps     chol  thalach  oldpeak 
          43      132      341      136        3 

{{% lectures/then %}}
Scalars, matrices, tensors and vector spaces
{{% /lectures/then %}}
{{% /lectures/code %}}

## Nearest means a distance

Take only age and cholesterol. Each patient is then a dot on paper, and "most
like" means nearest by ruler.

The machine tries everybody and keeps the shortest distance. This **nearest
neighbour** is
patient 162, whom we call A. Patient 99, or B, is exactly the newcomer's age.

{{% lectures/table %}}
<div class="table-scroll">

| Patient  | Age (years) | Cholesterol (mg/dL) |
|:---------|------------:|--------------------:|
| Newcomer |          43 |                 341 |
| A        |          55 |                 342 |
| B        |          43 |                 315 |

</div>
<!--slot-->
The newcomer and two candidates.
{{% /lectures/table %}}

Which would you call more similar? The ruler decides by Pythagoras' rule.

{{% lectures/walkthrough id="1" %}}
Who is nearer to the newcomer in years and mg/dL, A or B?
<!--slot-->

1.  Take the gaps between the newcomer and A.

    12 years and
    1 mg/dL

2.  Square each gap (multiply it by itself), add, and take the square root.

    √(12² +
    1²) =
    12.0

3.  Do the same for B, who has no gap in age.

    √(0² + 26²) =
    26

{{% lectures/result %}}

The ruler says A is nearer:
12.0
against 26.

{{% /lectures/result %}}
{{% lectures/formula %}}

This is **Euclidean distance** between two patients \(\mathbf{u}\) and
<span class="lc-nowrap">\(\mathbf{v}\),</span> and it works for any number \(n\) of columns:

$$d(\mathbf{u}, \mathbf{v}) = \sqrt{\sum_{i=1}^{n} (u_i - v_i)^2}$$

The sign \(\sum\) means "add them all up", once for each column.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

This straight-line length is called **Euclidean distance**, and its verdict is
odd: 12 years of age counted for less than
26 mg/dL of cholesterol. The ruler treats a
year and a mg/dL as equal lengths. Cholesterol runs over hundreds of
units and age over a few dozen, so the bigger numbers do nearly all the deciding.

{{% lectures/code %}}

``` r
nearest <- function(table, who, p = 2) {
  gaps <- sweep(table, 2, table[who, ]) # subtract one patient
  d <- rowSums(abs(gaps)^p)^(1 / p)     # p = 2 is Euclidean
  d[who] <- Inf                         # not yourself
  unname(which.min(d))
}
two <- X[, c("age", "chol")]
a <- nearest(two, 216)
two[c(216, a), ]
```

        age chol
    216  43  341
    162  55  342

{{% /lectures/code %}}

## Change the unit, change the patient

Much of the world writes cholesterol in mmol/L, which is mg/dL divided by 38.67.
Same patients, same blood, different numbers.

Now the gap in cholesterol between the newcomer and B shrinks to
0.7, and the ruler answers with
patient 99, our B. The unit on the lab report should not decide who is like
whom.

{{% lectures/code %}}

``` r
mmol <- two
mmol[, "chol"] <- mmol[, "chol"] / 38.67
b <- nearest(mmol, 216)
two[b, ]
```

     age chol 
      43  315 

{{% /lectures/code %}}

## Give every column the same say

The fix is to ask of each gap whether it is large for that column. The yardstick
is the **standard deviation**, a kind of typical distance from the average
([Meet the Patients](/lectures/biostatistics/intro/) builds it): about
9 years for age, 52 mg/dL for
cholesterol. Counting gaps in standard deviations is called **standardising**.

{{% lectures/walkthrough id="2" %}}
Who is nearer once each gap is counted in standard deviations?
<!--slot-->

1.  Divide each gap by the standard deviation of its column. A has two gaps.

    12 / 9.1 =
    1.32

    1 / 51.8 =
    0.02

2.  B has only one, in cholesterol.

    26 / 51.8 =
    0.50

3.  Pythagoras, as before, turns A's two gaps into one distance.

    √(1.32² +
    0.02²) =
    1.32

{{% lectures/result %}}

Now B is nearer:
0.50
against
1.32
standard deviations.

{{% /lectures/result %}}
{{% lectures/formula %}}

From each value \(x\) we subtract the column's mean <span class="lc-nowrap">\(\bar{x}\),</span> then divide by
its standard deviation <span class="lc-nowrap">\(s\):</span>

$$z = \frac{x - \bar{x}}{s}$$

The mean drops out when we take the gap between two patients.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
Z <- scale(X)
round(apply(X[, c("age", "chol")], 2, sd), 1)
```

     age chol 
     9.1 51.8 

``` r
round(Z[c(216, 99, 162), c("age", "chol")], 2)
```

          age chol
    216 -1.25 1.83
    99  -1.25 1.33
    162  0.07 1.85

``` r
nearest(Z[, c("age", "chol")], 216)
```

    [1] 99

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Nobody else in the folder is nearer than B. And the unit no longer matters,
because dividing by the standard deviation removes it.

<figure id="fig-neighbour">
<img src="figures/fig-neighbour-1.svg" alt="Scatter plot of age against cholesterol near the newcomer, aged 43 with cholesterol 341. A dashed circle of radius 12 passes through patient A, a large dot, aged 55, cholesterol 342. A narrow tall solid ellipse passes through patient B, a large triangle, aged 43, cholesterol 315, directly below the cross." loading="lazy">
<figcaption>Figure 1: The newcomer (cross) and two candidates. The dashed circle reaches the nearest patient in years and mg/dL, A (patient 162). The solid ellipse reaches the nearest in standard deviations, B (patient 99).</figcaption>
</figure>

In <a href="#fig-neighbour" class="quarto-xref">Figure 1</a>, "equally far" in years and mg/dL is a circle. In standard
deviations it becomes a tall ellipse: a gap in cholesterol is now cheap, and a gap
in age is dear.

Is patient 216 a freak case? Let every patient take a turn as the newcomer.

{{% lectures/keynumber %}}
152
<!--slot-->

of the 303 patients are given a different "nearest patient" by the two
rulers.

{{% /lectures/keynumber %}}

Standardising gives each column an equal say. That is a choice, and a doctor might
think that age matters more.

{{% lectures/code %}}

``` r
library(ggplot2)
me <- two[216, ]
turn <- seq(0, 2 * pi, length.out = 200)
std <- Z[, c("age", "chol")]
r_raw <- sqrt(sum((two[a, ] - me)^2))
r_std <- sqrt(sum((std[99, ] - std[216, ])^2))
ring <- function(rx, ry, ruler) data.frame(
  age = me["age"] + rx * cos(turn),
  chol = me["chol"] + ry * sin(turn), ruler = ruler)
rings <- rbind(
  ring(r_raw, r_raw, "years and mg/dL"),
  ring(r_std * sd(X[, "age"]), r_std * sd(X[, "chol"]),
       "standard deviations"))
pick <- data.frame(two[c(a, 99), ])
names_ab <- paste(c("A: patient", "B: patient"), c(a, 99))
ggplot(heart, aes(age, chol)) +
  geom_point(colour = "grey70") +
  geom_path(aes(colour = ruler, linetype = ruler), data = rings,
            linewidth = 0.9) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  annotate("point", x = me["age"], y = me["chol"], shape = 4,
           size = 4, stroke = 1.5, colour = "black") +
  annotate("text", x = me["age"], y = 372, label = "newcomer") +
  geom_point(data = pick, size = 4, shape = c(16, 17),
             colour = c("#8a4b00", "#0f7981")) +
  annotate("label", x = pick$age + c(3, -3), y = pick$chol,
           hjust = c(0, 1), label = names_ab) +
  coord_fixed(xlim = c(10, 76), ylim = c(308, 374)) +
  labs(x = "Age (years)", y = "Cholesterol (mg/dL)",
       colour = NULL, linetype = NULL)
```

``` r
differ <- sapply(1:303, function(i) {
  nearest(two, i) != nearest(std, i)
})
sum(differ)
```

    [1] 152

{{% /lectures/code %}}

## There is more than one way to walk

In a city of square blocks you cannot cut through buildings: you add the blocks
east to the blocks north. Adding up gaps like that is **Manhattan distance**.
Other rulers look mostly at the largest gap, or at the direction in which a
patient differs from average. They can name somebody else.

{{% lectures/deeper %}}
Other rulers, and what earns the name "distance"
<!--slot-->

Manhattan distance is <span class="lc-nowrap">\(\sum |u_i - v_i|\).</span> Euclidean and Manhattan are two
members of one family, **Minkowski distance**:

$$d_p(\mathbf{u}, \mathbf{v}) = \left( \sum_{i=1}^{n} |u_i - v_i|^p \right)^{1/p}$$

With \(p = 1\) it is Manhattan, with \(p = 2\) Euclidean. As \(p\) grows, the
largest single gap takes over. Our nearest-patient function already accepts
<span class="lc-nowrap">\(p\).</span>

At \(p = 1\) and \(p = 2\) the answer is patient 99. At \(p = 10\) it is patient
45, who is not the best in total but has no single large
gap.

Mathematicians ask four things of a distance, or **metric**:

- it is never negative;
- it is zero only from a point to itself;
- it is the same there as back;
- a detour through a third point is never shorter than going directly.

The last is the **triangle inequality**. Minkowski distance passes for any
<span class="lc-nowrap">\(p \geq 1\).</span> For \(p\) below 1 it fails: with <span class="lc-nowrap">\(p = 0.5\),</span> going from \((0,0)\)
to \((1,1)\) directly costs 4, while stopping at \((1,0)\) costs
<span class="lc-nowrap">\(1 + 1 = 2\).</span> The second rule is about points, not people. Two different
patients of the same age and cholesterol are at distance zero, as far as those
two columns can see.

A distance can come from a **norm**, a rule for the length of one vector. The
distance between two patients is then the length of their difference. Stretch a
vector by a scalar and its length stretches by as much, without its sign.

One step further is the **inner product**, which turns two vectors into one
scalar. The usual one, the dot product, multiplies matching entries and adds
them. It gives us lengths, \(\|\mathbf{u}\| = \sqrt{\mathbf{u} \cdot \mathbf{u}}\),
and also angles:

$$\cos \theta = \frac{\mathbf{u} \cdot \mathbf{v}}{\|\mathbf{u}\| \, \|\mathbf{v}\|}$$

This is **cosine similarity**. It is 1 when two vectors point the same way,
whatever their lengths, and \(-1\) when they point in opposite ways. After
standardising, the direction says *how* a patient differs from average (young,
with high cholesterol, say) and the length says *how much*.

This gives yet another answer: patient 286, a little older with lower
cholesterol, but leaning away from average in almost exactly the same direction.

On raw numbers the same calculation is nearly useless. Every age and cholesterol
is positive, so all patients point into the same corner, and no similarity falls
below 0.94.

Grouping similar patients and squeezing many columns into few also rest on these
lengths and angles. All of this assumes flat space; a pilot crossing the curved
Earth needs another ruler.

{{% lectures/code %}}

``` r
zz <- Z[, c("age", "chol")]
sapply(c(1, 2, 10), function(p) nearest(zz, 216, p))
```

    [1] 99 99 45

``` r
X[45, c("age", "chol")]
```

     age chol 
      39  321 

``` r
cosine <- function(u, v) sum(u * v) / sqrt(sum(u^2) * sum(v^2))
alike <- apply(zz, 1, cosine, v = zz[216, ])
alike[216] <- -Inf
unname(which.max(alike))
```

    [1] 286

``` r
X[286, c("age", "chol")]
```

     age chol 
      46  311 

``` r
raw <- apply(two, 1, cosine, v = two[216, ]) # no standardising
range(raw)
```

    [1] 0.9494736 1.0000000

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The choice of columns can change the answer too. With all five, each standardised, the closest
patient is number 281.

But everybody has drifted apart. The closest patient was
0.50 standard deviations away with two columns, and is
1.27 away with five. With hundreds of columns even the
nearest might be far off, unless we had vastly more patients. This is the
**curse of dimensionality**.

The doctor wanted to know how that one did. Patient 99 had no heart disease; patient
281 had heart disease. Our ruler and columns decide which
story the doctor hears, and one similar patient is no diagnosis.

{{% lectures/takeaway %}}

Mathematics offers rulers. Choosing one is our decision, and we have to say
which.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
nearest(Z, 216)
```

    [1] 281

``` r
round(X[c(216, 281), ], 1)
```

        age trestbps chol thalach oldpeak
    216  43      132  341     136     3.0
    281  42      136  315     125     1.8

``` r
far <- function(table) sqrt(colSums((t(table) - table[216, ])^2))
c(two = min(far(zz)[-216]), five = min(far(Z)[-216]))
```

          two      five 
    0.5016327 1.2706621 

{{% /lectures/code %}}

## Learning means being less wrong

The doctor has a new question. "What highest heart rate should I expect in an
exercise test, at this age?" With age along the bottom and heart rate up the
side, we want a straight line through the cloud of dots.

The naive way is to run it through two patients, say the first two in the folder.

<figure id="fig-line">
<img src="figures/fig-line-1.svg" alt="Scatter plot of highest heart rate against age. Heart rate falls with age, with wide scatter. A solid line runs through the middle of the cloud. A dashed line through two large dots falls more steeply and lies above the cloud at young ages." loading="lazy">
<figcaption>Figure 2: Age and highest heart rate. The dashed line runs through patients 1 and 2 (large dots). The solid line is the best straight line for all patients.</figcaption>
</figure>

The third patient already misses the dashed line in <a href="#fig-line" class="quarto-xref">Figure 2</a>, and no straight
line passes through all 303. Since we cannot be right, we aim to be
less wrong, and we need one number for how wrong a line is. Take each
patient's miss, the upright gap between dot and line, square it, and average over
everybody. This is the **cost**, and smaller is better.

{{% lectures/table %}}
<div class="table-scroll">

| Line                     | Cost | Typical miss |
|:-------------------------|-----:|-------------:|
| Through patients 1 and 2 |  614 |           25 |
| Flat: age ignored        |  523 |           23 |
| Best straight line       |  440 |           21 |

</div>
<!--slot-->
Typical miss: the square root of the cost, in beats a minute.
{{% /lectures/table %}}

A flat line, the same heart rate at every age, beats our line through two
patients. Two were too few to learn from.

{{% lectures/code %}}

``` r
A <- cbind(1, heart$age[1:2])
line <- solve(A, heart$thalach[1:2])
line
```

    [1] 239.653846  -1.423077

``` r
c(predicted = line[1] + line[2] * heart$age[3],
  observed = heart$thalach[3])
```

    predicted  observed 
     181.3077  172.0000 

``` r
library(ggplot2)
best <- coef(lm(thalach ~ age, heart))
both <- data.frame(
  which = c("best line", "through patients 1 and 2"),
  start = c(best[1], line[1]), slope = c(best[2], line[2]))
ggplot(heart, aes(age, thalach)) +
  geom_point(colour = "grey70") +
  geom_abline(aes(intercept = start, slope = slope,
                  colour = which, linetype = which),
              data = both, linewidth = 1) +
  geom_point(data = heart[1:2, ], size = 4, colour = "black") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  labs(x = "Age (years)", y = "Highest heart rate",
       colour = NULL, linetype = NULL)
```

``` r
x <- as.vector(scale(heart$age))
y <- heart$thalach
cost <- function(a, b) mean((y - a - b * x)^2)
c(flat_at_zero = cost(0, 0), flat_at_mean = cost(mean(y), 0))
```

    flat_at_zero flat_at_mean 
      22917.0990     522.9149 

{{% /lectures/code %}}

## Walking downhill

The best line in that table came from algebra. A machine can also feel its way
there. Picture
every possible line as a spot in a landscape, with its cost as the height of the
ground. We stand in fog and cannot see the lowest spot, but we can feel which way
the ground tilts under our feet.

So we feel the tilt, take a step downhill, and feel again. This is **gradient
descent**, the gradient being the mathematician's word for the tilt. The size of
the steps is set by a number called the **learning rate**.

{{% lectures/deeper %}}
Two equations, the cost and the gradient
<!--slot-->

The line says: highest heart rate is \(a\) + \(b\) × age. Through two patients,
that is two equations in two unknowns, which in matrix form is one equation:

$$\begin{bmatrix} 1 & 63 \\ 1 & 37 \end{bmatrix}
\begin{bmatrix} a \\ b \end{bmatrix} =
\begin{bmatrix} 150 \\ 187 \end{bmatrix}$$

Had the two patients been the same age, the matrix would be **singular**: it has
no inverse, and there is no single answer. By hand, we have \(a + 63b = 150\) and
<span class="lc-nowrap">\(a + 37b = 187\).</span> Write the numbers side by side:

$$\left[\begin{array}{cc|c} 1 & 63 & 150 \\ 1 & 37 & 187 \end{array}\right]$$

Three moves keep the solution unchanged: swap two rows, multiply a row by a
number other than zero, or add a multiple of one row to another. Subtract the
second row from the first:

$$\left[\begin{array}{cc|c} 0 & 26 & -37 \\ 1 & 37 & 187 \end{array}\right]$$

The first row now reads <span class="lc-nowrap">\(26b = -37\),</span> so <span class="lc-nowrap">\(b = -37/26 \approx -1.42\).</span> The second
gives <span class="lc-nowrap">\(a = 187 - 37b \approx 239.7\),</span> as the code finds. Clearing one unknown after another in this
way, then working back through the rows, is **Gaussian elimination**.

The **cost function** averages the squared misses of all \(n\) patients:

$$J(a, b) = \frac{1}{n} \sum_{i=1}^{n} \left( y_i - a - b x_i \right)^2$$

Here \(y\) is the highest heart rate, and \(x\) is age, standardised for the same
reason as before: both unknowns then live on comparable scales. So \(a\) is the
expected heart rate at the average age, and \(b\) the change for one standard
deviation of age. The squared misses add up to a squared length, so this is
Euclidean distance again.

The **derivative** is how much the cost changes when one number moves a tiny bit.
With two numbers there are two such slopes, and the vector of both is the
**gradient**:

$$\nabla J = \begin{bmatrix} \partial J / \partial a \\ \partial J / \partial b \end{bmatrix}$$

The two slopes are:

$$\frac{\partial J}{\partial a} = -\frac{2}{n} \sum (y_i - a - b x_i)$$

$$\frac{\partial J}{\partial b} = -\frac{2}{n} \sum (y_i - a - b x_i)\, x_i$$

The gradient points uphill, so we step the other way, by the gradient times the
learning rate, and repeat. We start at <span class="lc-nowrap">\(a = 0\),</span> \(b = 0\) and take 50 steps,
then compare with the least-squares line that `lm()` finds directly by algebra.

A function shaped like a bowl with one valley is **convex**: a straight string
tied between any two points on it never dips below the surface. Downhill then
leads to *the* bottom. A **concave** function is the bowl upside down, with a
single top, so we **minimise a convex** function and **maximise a concave** one.

{{% lectures/code %}}

``` r
gradient <- function(a, b) {
  miss <- y - a - b * x
  c(a = -2 * mean(miss), b = -2 * mean(miss * x))
}
walk <- function(rate, steps) {
  path <- matrix(0, steps + 1, 2,
                 dimnames = list(NULL, c("a", "b")))
  for (i in 1:steps) {
    here <- path[i, ]
    path[i + 1, ] <- here - rate * gradient(here[1], here[2])
  }
  path
}
```

``` r
round(tail(walk(0.1, 50), 1), 2)
```

               a     b
    [51,] 149.64 -9.13

``` r
round(coef(lm(y ~ x)), 2)
```

    (Intercept)           x 
         149.65       -9.13 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

We start with a line that says everybody's heart stands still, and take 50 steps
with a learning rate of 0.1. The walker ends where algebra does, to within a hundredth of a beat.
That line falls by
about 1.0 beats a minute for each year
of age.
It describes this folder; how sure we can be of it is a matter for
[Drawing the Line](/lectures/biostatistics/cor/). Why walk at all? Many models
have no formula that gives the answer at once.

## A step too far

A small step is safe but slow, and a large one can overshoot. We try four
learning rates.

<figure id="fig-walk">
<img src="figures/fig-walk-1.svg" alt="Two panels showing the same U-shaped curve with its lowest point near a slope of minus 9. With rate 0.1 the points move down one side to the bottom. With rate 1.05 the points zigzag from side to side, each higher than the last." loading="lazy">
<figcaption>Figure 3: The cost for each slope of the line, with its height held at the best value, and ten steps from a flat line. Small steps slide to the bottom; steps that are too big climb.</figcaption>
</figure>

After 20 steps, the walker with a learning rate of 0.01 is still far up
the hill.
With 0.1 or 0.9 it is close to the lowest possible cost,
440, though at 0.9 it gets there by jumping from side to
side. With 1.05 every jump lands higher than the last, as <a href="#fig-walk" class="quarto-xref">Figure 3</a> shows.

Our landscape is a bowl with a single valley, a shape called **convex**. Many
costs in machine learning, those of neural networks among them, have several
valleys, and where you end up depends on where you started.

{{% lectures/code %}}

``` r
rates <- c(0.01, 0.1, 0.9, 1.05)
data.frame(rate = rates, cost = sapply(rates, function(r) {
  end <- walk(r, 20)[21, ]
  cost(end["a"], end["b"])
}))
```

      rate         cost
    1 0.01   10458.0775
    2 0.10     442.8538
    3 0.90     442.8506
    4 1.05 1016903.0306

``` r
curve <- data.frame(b = seq(-32, 14, 0.5))
paths <- rbind(
  data.frame(rate = "rate 0.1: settles",
             b = walk(0.1, 10)[, "b"]),
  data.frame(rate = "rate 1.05: climbs",
             b = walk(1.05, 10)[, "b"]))
height <- function(b) sapply(b, cost, a = mean(y))
curve$cost <- height(curve$b)
paths$cost <- height(paths$b)
ggplot(paths, aes(b, cost)) +
  geom_line(data = curve, colour = "grey55") +
  geom_path(colour = "#8a4b00") +
  geom_point(colour = "#8a4b00", size = 2) +
  facet_wrap(~rate) +
  labs(x = "Slope of the line", y = "Cost")
```

{{% /lectures/code %}}

## Believing means updating

The doctor's next question: "This one gets chest pain during exercise. How likely
is heart disease now?"

The diagnosis in our folder was recorded backwards, as the first course
[found out](/lectures/biostatistics/independence/). We repair it, and count.

{{% lectures/table %}}
<div class="table-scroll">

| Diagnosis        | Pain | No pain | All |
|:-----------------|-----:|--------:|----:|
| Heart disease    |   76 |      62 | 138 |
| No heart disease |   23 |     142 | 165 |
| All              |   99 |     204 | 303 |

</div>
<!--slot-->
Patients by diagnosis and exercise chest pain.
{{% /lectures/table %}}

Before we ask about the pain, 46% of the
patients have disease.
This one has the pain, so only the pain column counts:
76 of 99, or
77%.

This is **conditional probability**: the chance of one thing once we know
another.

Think of exercise pain as a test. Tests are usually described the other way
round. Of the patients *with* disease,
55% had the pain: its **sensitivity**. Of those *without*,
86% had none: its **specificity**. So exercise pain misses many
people with disease. Do not mix up the two directions: "how many of the sick have
pain?" is not "how many with pain are sick?".

Both are estimates: plausible values run from
46% to 64% for
sensitivity and 80% to
91% for specificity (95%
[confidence intervals](/lectures/biostatistics/data/)). A rule
called **Bayes' theorem** turns one direction into the other.

{{% lectures/deeper %}}
Bayes' theorem, and what a probability is
<!--slot-->

The chance of \(A\) once we know \(B\) is the share of \(B\) cases that are also
<span class="lc-nowrap">\(A\):</span>

$$P(A \mid B) = \frac{P(A \text{ and } B)}{P(B)}$$

Only when \(A\) and \(B\) are unrelated does \(P(A \text{ and } B)\) equal
<span class="lc-nowrap">\(P(A) P(B)\),</span> and then knowing \(B\) changes nothing.

With \(D\) for disease and \(+\) for pain, Bayes' theorem reads:

$$P(D \mid +) = \frac{P(+ \mid D) \, P(D)}{P(+)}$$

The chance of pain at all, <span class="lc-nowrap">\(P(+)\),</span> adds up both ways of getting it:

$$\begin{aligned} P(+) ={} & P(+ \mid D) \, P(D) \\
& + P(+ \mid \text{no } D) \, P(\text{no } D) \end{aligned}$$

\(P(D)\) is what we believed before, the [**prior**](/lectures/statistics/bayes/). \(P(D \mid +)\) is what we
believe after, the **posterior**. The confidence intervals above treat patients
as independent.

The same 77% as by counting.

Statisticians differ on what these probabilities are. A frequentist reads a
probability as how often something happens over many repeats and treats the truth
about a population as fixed and unknown. A Bayesian also lets probability
describe how sure we are about that unknown truth, and uses Bayes' theorem to
update it as data arrive.

{{% lectures/code %}}

``` r
bayes <- function(prior) {
  sens * prior / (sens * prior + (1 - spec) * (1 - prior))
}
bayes(mean(heart$disease))
```

    [1] 0.7676768

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# the label is reversed, see the biostatistics course
heart$disease <- heart$target == 0
counts <- table(disease = heart$disease, pain = heart$exang)
counts
```

           pain
    disease   0   1
      FALSE 142  23
      TRUE   62  76

``` r
sens <- counts["TRUE", "1"] / sum(counts["TRUE", ])
spec <- counts["FALSE", "0"] / sum(counts["FALSE", ])
c(sensitivity = sens, specificity = spec)
```

    sensitivity specificity 
      0.5507246   0.8606061 

``` r
ci_sens <- binom.test(counts["TRUE", "1"], sum(counts["TRUE", ]))
ci_spec <- binom.test(counts["FALSE", "0"],
                      sum(counts["FALSE", ]))
rbind(sensitivity = ci_sens$conf.int,
      specificity = ci_spec$conf.int)
```

                     [,1]      [,2]
    sensitivity 0.4637931 0.6354321
    specificity 0.7982163 0.9095393

{{% lectures/then %}}
Bayes' theorem, and what a probability is
{{% /lectures/then %}}
{{% /lectures/code %}}

## The same test in a different crowd

Our patients came in with a suspected heart problem. Now try the same test where
disease is rare, say 1 in 100, a number made up for the argument. We also assume
that sensitivity and specificity stay as they are, which is optimistic: they can
change with the kind of people tested.

{{% lectures/walkthrough id="3" %}}
Disease is rare and the patient has the pain. How likely is disease?
<!--slot-->

1.  Picture 10,000 people, 1 in 100 of them with disease.

    100 with disease, 9,900 without

2.  Of the 100, the same share as in our folder has the pain.

    100 × 76/138: about 55

3.  Some of the 9,900 have it too.

    9,900 × 23/165: about
    1,380

4.  Find the share with disease among all with pain.

    55 / (55 + 1,380) =
    3.8%

{{% lectures/result %}}

With the pain, the chance of disease is now about
4%, not 77%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
bayes(0.01)
```

    [1] 0.03837609

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The healthy swamp the sick. The test did not change; only the starting point
moved.

<figure id="fig-prior">
<img src="figures/fig-prior-1.svg" alt="A rising curve from 0 to 100 per cent. The horizontal axis is the chance of disease before the test, the vertical axis the chance after exercise pain. The curve lies above the dashed diagonal. A dot at 1% before gives about 4% after; a dot at 46% before gives 77% after." loading="lazy">
<figcaption>Figure 4: Chance of disease after exercise pain, for each chance before the test. The dots mark the rare crowd (1%) and the folder.</figcaption>
</figure>

<a href="#fig-prior" class="quarto-xref">Figure 4</a> shows every starting point at once. On the dashed line, a test would
teach nothing.

{{% lectures/takeaway %}}

A test result moves the chance you started with. You cannot read it without
knowing where you started.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
odds <- data.frame(prior = seq(0, 1, 0.005))
odds$after <- bayes(odds$prior)
marks <- data.frame(prior = c(0.01, mean(heart$disease)))
marks$after <- bayes(marks$prior)
percent <- function(v) paste0(100 * v, "%")
ggplot(odds, aes(prior, after)) +
  geom_abline(linetype = "dashed", colour = "grey55") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = marks, size = 3, colour = "#8a4b00") +
  annotate("text", x = marks$prior + c(0.04, -0.03),
           y = marks$after + c(-0.03, 0.03), hjust = c(0, 1),
           label = c("rare crowd", "our folder")) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  labs(x = "Chance of disease before the test",
       y = "Chance after exercise pain")
```

{{% /lectures/code %}}

## It could start right away

A patient is a vector, likeness is a
distance, learning is a walk downhill, and evidence moves a probability. For more,
see [What Counts as Unusual?](/lectures/biostatistics/data/) on chance, and
[Predicting Yes or No](/lectures/biostatistics/glm/) on predicting disease from
many columns at once.

"Fine," says the doctor, who has been waiting. "Can it learn who is sick?"

The machine can measure, improve and update a belief. It could start right away.
But how would we know that it had learnt anything? That needs a plan first, in
[Before the Machine Starts](/lectures/artificial-intelligence/workflow/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which has its own
    column codes.
