---
title: How a Machine Sees a Patient
description: >-
  A new patient walks in and the doctor asks for the most similar one in the
  folder. To answer, a machine needs vectors and distances, a way to be less
  wrong, and a way to change its mind.
date: 2020-10-09T00:00:00.000Z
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


You work at a heart clinic. You keep a folder with the records of 303 patients
who came in with a suspected heart problem, and a senior doctor keeps asking
about them. We have [drawn them](/lectures/artificial-intelligence/visualization/)
two and three columns at a time, and paper will not take many more.

This morning a new patient walks in. The doctor reads the chart, then turns to
you. "Find me the patient in our folder who is most like this one. I want to know
how that one did."

An experienced person would skim the records and say "that one". A machine has
only numbers, so we must say what "like" means in numbers.

## A patient is a row of numbers

We open the folder and pick the columns a machine can do arithmetic with: age in
years, resting blood pressure, cholesterol in mg/dL, the highest heart rate in an
exercise test (`thalach`), and a measure of how the ECG changes under exercise
(`oldpeak`).

These are real records from the Cleveland Clinic, collected in the 1980s.[^1]
You can [download the file](/lectures/data/heart.csv) and follow along.

We take patient 216 out of the folder to play the newcomer.

A single number, such as an age of 43, is a **scalar**.
An ordered list of numbers, such as the five above, is a **vector**. A table of
vectors stacked row by row is a **matrix**, and ours has 303 rows and
5 columns. The order inside a vector matters.

A **tensor**, as programmers use the word, is a block of numbers with any number
of directions. We get one by counting patients by sex, chest pain during exercise
(`exang`), and kind of chest pain (`cp`) all at once.

Two sexes, by two answers, by four kinds of pain: a block, not a sheet. Graphics
processors are popular in machine learning because they do such arithmetic in
bulk.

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

``` r
counts <- table(sex = heart$sex, exang = heart$exang,
                cp = heart$cp)
dim(counts)
```

    [1] 2 2 4

{{% /lectures/code %}}

## Patients can be added and stretched

We can calculate with whole patients. Adding two vectors adds age to age and
cholesterol to cholesterol, and multiplying by a scalar stretches every entry.
That gives, for instance, the patient halfway between two others:

The second result is the "average patient", all 303 vectors added and divided by
303. That patient need not exist.

A collection in which you may add any two members, or multiply one by any number,
and always stay inside is a **vector space**, provided the usual rules of
arithmetic hold. All lists of five numbers form one, including people aged minus
40. Our patients are 303 points in a much larger space.

The **dimension** of the space is the number of independent directions you can
move in: with five columns, five.

{{% lectures/code %}}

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

## Nearest means a distance

"Most like" now translates as nearest. To keep it visible, we start with age and
cholesterol only.

The distance we know from school is a ruler laid between two points. By
Pythagoras we square the gap in each direction, add, and take the square root.
This is **Euclidean distance**, and it works for any number \(n\) of columns:

$$d(\mathbf{u}, \mathbf{v}) = \sqrt{\sum_{i=1}^{n} (u_i - v_i)^2}$$

In `R` we subtract the newcomer from every row, and pick the smallest total.

The newcomer is 43 with a cholesterol of 341. The
machine answers with patient 162, who is 55: the cholesterol
matches almost exactly, and the ages are 12 years
apart. Would you call that the most similar person?

The ruler treats one year and one mg/dL as the same length. Cholesterol runs over
hundreds of units and age over a few dozen, so cholesterol does nearly all the
deciding, only because its numbers are bigger.

Much of the world writes cholesterol in mmol/L, which is mg/dL
divided by 38.67. Same patients, same blood, different numbers:

Now the answer is patient 99. The unit on the lab
report should not decide that.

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

The fix is to stop measuring in years and mg/dL, and measure in **standard
deviations**, the usual distance of a patient from the average
([Meet the Patients](/lectures/biostatistics/intro/) builds it). From each
value we subtract the column's mean, then divide by its standard deviation. This
is **standardising**.

A standard deviation is about 9 years of age and
52 mg/dL of cholesterol. Twelve years is a large step on
the first scale, and 26 mg/dL a modest one on
the second. So the machine now picks patient 99, the same age as the newcomer.
It no longer matters which unit the laboratory used.

<a href="#fig-neighbour" class="quarto-xref">Figure 1</a> draws both rulers. In raw numbers, "equally far" is a circle. After standardising, the same idea drawn in years and mg/dL is
a tall ellipse: a gap in cholesterol is now cheap, and a gap in age is dear.

<figure id="fig-neighbour">
<img src="figures/fig-neighbour-1.svg" alt="Scatter plot of age against cholesterol near the newcomer, aged 43 with cholesterol 341. A dashed circle of radius 12 passes through patient A, a large dot, aged 55, cholesterol 342. A narrow tall solid ellipse passes through patient B, a large triangle, aged 43, cholesterol 315, directly below the cross." loading="lazy">
<figcaption>Figure 1: The newcomer (cross) and two candidates. The dashed circle reaches the nearest patient in raw numbers, A (patient 162). The solid ellipse reaches the nearest after standardising, B (patient 99).</figcaption>
</figure>

Is patient 216 a freak case? Let every patient take a turn as the newcomer.

For 152 of the 303, standardising changes which patient `nearest()` names. Note what we
decided, though: standardising gives each column an equal say. That is a choice. A
doctor might think age matters more.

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
  ring(r_raw, r_raw, "raw"),
  ring(r_std * sd(X[, "age"]), r_std * sd(X[, "chol"]),
       "standardised"))
pick <- data.frame(two[c(a, 99), ])
names_ab <- paste(c("A: patient", "B: patient"), c(a, 99))
ggplot(heart, aes(age, chol)) +
  geom_point(colour = "grey70") +
  geom_path(aes(colour = ruler, linetype = ruler), data = rings,
            linewidth = 0.9) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  annotate("point", x = me["age"], y = me["chol"], shape = 4,
           size = 4, stroke = 1.5, colour = "black") +
  geom_point(data = pick, size = 4, shape = c(16, 17),
             colour = c("#8a4b00", "#0f7981")) +
  annotate("label", x = pick$age + c(3, -3), y = pick$chol,
           hjust = c(0, 1), label = names_ab) +
  coord_fixed(xlim = c(2, 92), ylim = c(306, 372)) +
  labs(x = "Age (years)", y = "Cholesterol (mg/dL)")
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

A ruler is not the only way to measure. In a city of square blocks you cannot cut
through buildings, so you add the blocks east to the blocks north. That is
**Manhattan distance**, <span class="lc-nowrap">\(\sum |u_i - v_i|\).</span> Euclidean and Manhattan are two
members of one family, **Minkowski distance**:

$$d_p(\mathbf{u}, \mathbf{v}) = \left( \sum_{i=1}^{n} |u_i - v_i|^p \right)^{1/p}$$

With \(p = 1\) it is Manhattan, with \(p = 2\) Euclidean. As \(p\) grows, the
largest single gap takes over. Our `nearest()` already accepts <span class="lc-nowrap">\(p\):</span>

At \(p = 1\) and \(p = 2\) the answer is patient 99. At \(p = 10\) it is patient
45, who is not the best in total but has no single large gap. The columns matter
more than <span class="lc-nowrap">\(p\),</span> however. With all five:

Patient 281 is now the closest. The price is that everybody also drifts further apart:

With five columns the closest patient is more than twice as far away as with two.
Add hundreds of columns and our 303 points become lonely: the nearest neighbour
may not be near at all, and you need far more patients to fill the space. This is
the **curse of dimensionality**.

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

## What earns the name "distance"

Mathematicians ask four things of a distance, or **metric**:

- it is never negative;
- it is zero only from a point to itself;
- it is the same there as back;
- a detour through a third point is never shorter than going directly.

The last is the **triangle inequality**. Minkowski distance passes for any
<span class="lc-nowrap">\(p \geq 1\).</span> For \(p\) below 1 it fails: with <span class="lc-nowrap">\(p = 0.5\),</span> going from \((0,0)\)
to \((1,1)\) directly costs 4, while stopping at \((1,0)\) costs
<span class="lc-nowrap">\(1 + 1 = 2\).</span> The second rule is about points, not people. Two
different patients of the same age and cholesterol are at distance zero, as far
as those two columns can see.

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

Yet another answer: patient 286, a little older with lower cholesterol, but leaning
away from average in almost exactly the same direction. On raw numbers the same
calculation is nearly useless. Every age and cholesterol is positive, so all
patients point into the same corner, and no similarity falls below
0.94.

So which is *the* most similar patient? Mathematics will not say. It offers
rulers, and we choose one and say which. Grouping similar patients and squeezing
many columns into few also rest on these lengths and angles. All of this assumes flat
space; a pilot crossing the curved Earth needs another ruler.

{{% lectures/code %}}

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

## Learning means being less wrong

The doctor has a new question. "What highest heart rate should I expect at this
age?" We want a line: `thalach` = \(a\) + \(b\) × age.

The naive way is to run the line through two patients. Two points give two
equations in two unknowns, which in matrix form is one equation:

$$\begin{bmatrix} 1 & 63 \\ 1 & 37 \end{bmatrix}
\begin{bmatrix} a \\ b \end{bmatrix} =
\begin{bmatrix} 150 \\ 187 \end{bmatrix}$$

`solve()` finds the unknowns.

The third patient already misses the line, and no straight line passes through
all 303. (Had the first two patients been the same age, the matrix would be
**singular**: it has no inverse, and there is no single answer. The
[last section](#solving-two-equations-by-hand) does the sum by hand.)

Since we cannot be right, we aim to be less wrong. We need a number that says how
wrong a line is, a **cost function**. The usual one takes each patient's miss,
squares it, and averages:

$$J(a, b) = \frac{1}{n} \sum_{i=1}^{n} \left( y_i - a - b x_i \right)^2$$

Here \(y\) is `thalach`, and \(x\) is age, standardised for the same reason as
before: both unknowns then live on comparable scales. So \(a\) is the expected
heart rate at the average age, and \(b\) the change for one standard deviation of
age. The squared misses add up to a squared length, so this is Euclidean
distance again.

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
x <- as.vector(scale(heart$age))
y <- heart$thalach
cost <- function(a, b) mean((y - a - b * x)^2)
c(flat_at_zero = cost(0, 0), flat_at_mean = cost(mean(y), 0))
```

    flat_at_zero flat_at_mean 
      22917.0990     522.9149 

{{% /lectures/code %}}

## Walking downhill

Picture the cost as a landscape: every pair \((a, b)\) is a spot, and its cost is
the height. We stand in fog and want the lowest spot. We can only feel the
ground tilt under our feet.

That tilt is the **derivative**: how much the cost changes when one number moves a
tiny bit. With two numbers there are two such slopes, and the vector of both is
the **gradient**:

$$\nabla J = \begin{bmatrix} \partial J / \partial a \\ \partial J / \partial b \end{bmatrix}
= \begin{bmatrix} -\frac{2}{n} \sum (y_i - a - b x_i) \\ -\frac{2}{n} \sum (y_i - a - b x_i)\, x_i \end{bmatrix}$$

The gradient points uphill, so we step the other way, by the gradient times a
**learning rate**. Repeat. This is **gradient descent**.

We start at <span class="lc-nowrap">\(a = 0\),</span> <span class="lc-nowrap">\(b = 0\),</span> a line that says everybody's heart stands still,
and take 50 steps. Then we compare with `lm()`, which finds the least-squares line
directly by algebra.

The walker knew only the slope under its feet, yet stopped within a hundredth of
the algebra.
Back in ordinary units, the line loses about
1.0 beats per minute for each
year of age. That describes this folder; how sure we can be of it is a matter for
[Drawing the Line](/lectures/biostatistics/cor/).

Why bother, when `lm()` is one line? Many models have no such formula.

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

## A step too far

A small step is safe but slow, and a large one can overshoot. We try four learning rates for 20 steps each:

The lowest possible cost is about 440. At 0.01
the walker is still far up the hill. At 0.1 it is nearly there. At 0.9 it jumps
over the bottom each time, lands a little lower on the other side, and is just as
nearly there. At 1.05 every jump lands higher than the last, and more steps only
make it worse. <a href="#fig-walk" class="quarto-xref">Figure 2</a> shows the slope \(b\) doing this.

<figure id="fig-walk">
<img src="figures/fig-walk-1.svg" alt="Two panels showing the same parabola with its lowest point near a slope of minus 9. With rate 0.1 the points move down one side to the bottom. With rate 1.05 the points zigzag from side to side, each higher than the last." loading="lazy">
<figcaption>Figure 2: Cost against the slope b, with a held at its best value, and ten steps from b = 0. Small steps slide to the bottom; steps that are too big climb.</figcaption>
</figure>

The landscape here is a bowl with a single valley. A function like that is
**convex**: a straight string tied between any two points on it never dips below
the surface. Downhill then leads to *the* bottom. A **concave** function is the
bowl upside down, with a single top, so we **minimise a convex** function and
**maximise a concave** one. Many
cost functions in machine learning, those of neural networks among them, have
hills and several valleys, and where you end up depends on where you started.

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
  data.frame(rate = "rate 0.1", b = walk(0.1, 10)[, "b"]),
  data.frame(rate = "rate 1.05", b = walk(1.05, 10)[, "b"]))
height <- function(b) sapply(b, cost, a = mean(y))
curve$cost <- height(curve$b)
paths$cost <- height(paths$b)
ggplot(paths, aes(b, cost)) +
  geom_line(data = curve, colour = "grey55") +
  geom_path(colour = "#8a4b00") +
  geom_point(colour = "#8a4b00", size = 2) +
  facet_wrap(~rate) +
  labs(x = "Slope b", y = "Cost")
```

{{% /lectures/code %}}

## Believing means updating

The doctor's next question: "This one gets chest pain during exercise. How likely
is heart disease now?"

The diagnosis in our folder was recorded backwards, as the first course
[found out](/lectures/biostatistics/independence/). One line repairs it, and
then we count.

Before the test, the chance of disease in this folder is
138 of 303, or 46%. Now we
learn that the patient has the pain. That leaves only the right-hand column:
76 of 99 have disease,
77%.

This is **conditional probability**: the chance of \(A\) once we know \(B\) is the
share of \(B\) cases that are also <span class="lc-nowrap">\(A\).</span>

$$P(A \mid B) = \frac{P(A \text{ and } B)}{P(B)}$$

Only when \(A\) and \(B\) are unrelated does \(P(A \text{ and } B)\) equal
<span class="lc-nowrap">\(P(A) P(B)\),</span> and then knowing \(B\) changes nothing.

A test is usually described the other way round. **Sensitivity** is the chance of the pain given disease.
**Specificity** is the chance of no pain given no disease.

The last lines are 95%
[confidence intervals](/lectures/biostatistics/data/), which treat patients as
independent. The data are compatible with a sensitivity of about
46% to 64% and a
specificity of about 80% to
91%. So exercise pain misses many people with
disease.

**Bayes' theorem** turns these around. With \(D\) for disease and \(+\) for pain:

$$P(D \mid +) = \frac{P(+ \mid D) \, P(D)}
{P(+ \mid D) \, P(D) + P(+ \mid \text{no } D) \, P(\text{no } D)}$$

\(P(D)\) is what we believed before, the **prior**. \(P(D \mid +)\) is what we
believe after, the **posterior**.

The same 77% as by counting.

{{% lectures/code %}}

``` r
# the label is reversed, see the statistics course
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

``` r
bayes <- function(prior) {
  sens * prior / (sens * prior + (1 - spec) * (1 - prior))
}
bayes(mean(heart$disease))
```

    [1] 0.7676768

{{% /lectures/code %}}

## The same test in a different crowd

Our 303 patients came in with a suspected heart problem.
Now use the same test on a crowd where disease is rare, say 1 in 100. That number
is made up for the sake of the argument. We also assume that sensitivity and
specificity stay as they are, which is optimistic: they can change with the kind
of people tested.

A positive test now means about 4% chance of disease.
Picture 10,000 people. About 55 of the 100 with disease have the pain,
and so do about 1,380 of the 9,900 without it.
Among everyone with pain, the healthy swamp the sick. Only the
starting point moved. <a href="#fig-prior" class="quarto-xref">Figure 3</a> shows every starting point at once.

<figure id="fig-prior">
<img src="figures/fig-prior-1.svg" alt="A rising curve from zero to one. The horizontal axis is the chance of disease before the test, the vertical axis the chance after exercise pain. The curve lies above the diagonal. A dot at 1% before gives about 4% after; a dot at 46% before gives 77% after." loading="lazy">
<figcaption>Figure 3: Chance of disease after exercise pain, for each chance before the test. The dots mark the rare crowd (1%) and the folder.</figcaption>
</figure>

The dashed line is a test that teaches nothing.

Statisticians differ on what these probabilities are. A frequentist reads a
probability as how often something happens over many repeats and treats the truth
about a population as fixed and unknown; a Bayesian also lets probability
describe how sure we are about that unknown truth, and uses Bayes' theorem to
update it as data arrive.

{{% lectures/code %}}

``` r
bayes(0.01)
```

    [1] 0.03837609

``` r
odds <- data.frame(prior = seq(0, 1, 0.005))
odds$after <- bayes(odds$prior)
marks <- data.frame(prior = c(0.01, mean(heart$disease)))
marks$after <- bayes(marks$prior)
ggplot(odds, aes(prior, after)) +
  geom_abline(linetype = "dashed", colour = "grey55") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = marks, size = 3, colour = "#8a4b00") +
  labs(x = "Chance of disease before the test",
       y = "Chance after exercise pain")
```

{{% /lectures/code %}}

## It could start right away

Patient 99 is nearest in age and cholesterol after standardising,
patient 281 on all five measurements. A patient is a vector, likeness is a distance, learning is a walk
downhill, and evidence moves a probability. The distributions behind those
probabilities are in
[What Counts as Unusual?](/lectures/biostatistics/data/), and a model that
predicts disease from many columns at once is in
[Predicting Yes or No](/lectures/biostatistics/glm/).

"Fine," says the doctor, who has been waiting. "Can it learn who is sick?"

The machine can measure, improve and update a belief. It could start right away. But
how would we know that it had learnt anything? That needs a plan first, in
[Before the Machine Starts](/lectures/artificial-intelligence/workflow/).

## Solving two equations by hand

We had \(a + 63b = 150\) and <span class="lc-nowrap">\(a + 37b = 187\).</span> Write the numbers side by side:

$$\left[\begin{array}{cc|c} 1 & 63 & 150 \\ 1 & 37 & 187 \end{array}\right]$$

Three moves keep the solution unchanged: swap two rows, multiply a row by a
number other than zero, or add a multiple of one row to another. Subtract the
second row from the first:

$$\left[\begin{array}{cc|c} 0 & 26 & -37 \\ 1 & 37 & 187 \end{array}\right]$$

The first row now reads <span class="lc-nowrap">\(26b = -37\),</span> so <span class="lc-nowrap">\(b = -37/26 \approx -1.42\).</span> The second
gives <span class="lc-nowrap">\(a = 187 - 37b \approx 239.7\),</span> as `solve()` found. Clearing one unknown
after another in this way, then working back through the rows, is **Gaussian
elimination**.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which has its own
    column codes.
