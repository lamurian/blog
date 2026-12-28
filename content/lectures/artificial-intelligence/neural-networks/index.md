---
title: Can It Read a Picture?
description: >-
  A second brochure offers a machine that reads X-rays. To judge it we build a
  neural network small enough to see through, slide a window over a picture, and
  catch a machine that is right for the wrong reason.
date: 2022-04-16T00:00:00.000Z
weight: 70
tags:
  - machine-learning
  - deep-learning
  - r
math: true
params:
  kind: lecture
---


The picture on your screen is a dark, grainy square with a bright round spot.
Our folder holds no pictures, so every picture in this
chapter is artificial, drawn by our own code.

Beside the keyboard lies the salesperson's second brochure, for a machine that
reads chest X-rays by *deep learning* and finds signs of pneumonia. "Which
hospital did it learn from?" asks the doctor, before anybody has praised it.

At [the heart clinic](/lectures/artificial-intelligence/introduction/) the
numbers are your job, and until now they came in columns. Our own models read
seven measurements for each of 302 patients, taken from 303 records made at the
Cleveland Clinic in the 1980s.

## A picture is a table of numbers

Think of painting by numbers with tiny squares. A digital picture is a grid of
points, and every point holds one number, from 0 for black to 1 for white. Ours
is 28 points by 28.

<figure id="fig-corner">
<img src="figures/fig-corner-1.svg" alt="A grid of five rows and seven columns of grey squares, each with its number. The squares on the left are dark, with numbers from 0.2 to 0.4. Those on the right are light, with numbers from 0.6 to 0.8." loading="lazy">
<figcaption>Figure 1: Artificial picture at the left edge of the spot. A low number is dark.</figcaption>
</figure>

We could treat these numbers (<a href="#fig-corner" class="quarto-xref">Figure 1</a>) as measurements, write them out row
after row in one long line, and give the line to a
[logistic regression](/lectures/biostatistics/glm/). Two things go wrong.

The first is size. A picture of 512 points by 512
gives 262,144 columns, from perhaps a few thousand patients.
A model with far more numbers to learn than patients can
[learn the patients by heart](/lectures/artificial-intelligence/workflow/).

{{% lectures/code %}}

``` r
set.seed(1)
grain <- matrix(rnorm(28 * 28, mean = 0.3, sd = 0.06), 28)
draw <- function(row, col, radius = 3) {
  away <- sqrt((row(grain) - row)^2 + (col(grain) - col)^2)
  grain + 0.4 * (away <= radius)
}
picture <- draw(row = 10, col = 18)
round(picture[8:12, 13:19], 1) # a corner of it
```

         [,1] [,2] [,3] [,4] [,5] [,6] [,7]
    [1,]  0.3  0.3  0.4  0.7  0.7  0.7  0.6
    [2,]  0.2  0.3  0.4  0.7  0.7  0.8  0.6
    [3,]  0.2  0.3  0.8  0.7  0.6  0.8  0.7
    [4,]  0.4  0.2  0.3  0.6  0.6  0.7  0.7
    [5,]  0.3  0.3  0.3  0.7  0.7  0.6  0.7

``` r
library(ggplot2)
corner <- expand.grid(row = 8:12, col = 13:19)
corner$value <- round(picture[cbind(corner$row, corner$col)], 1)
ggplot(corner, aes(col, -row)) +
  geom_tile(aes(fill = value), colour = "white") +
  geom_text(aes(label = sprintf("%.1f", value),
                colour = value > 0.5)) +
  scale_fill_gradient(low = "black", high = "white",
                      limits = c(0, 1)) +
  scale_colour_manual(values = c("white", "black")) +
  theme(legend.position = "none", axis.text = element_blank(),
        axis.title = element_blank(), panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## A table does not know its neighbours

The second trouble is worse. If you unravel a knitted scarf, you keep all the
wool and lose the scarf. One long row keeps every number, but the model is never
told which were neighbours.

We make two more pictures from ours. In one the spot is wiped away, and in the
other it is moved down and to the left.

<figure id="fig-moved">
<img src="figures/fig-moved-1.svg" alt="Three grainy dark squares. The first has a bright spot towards the upper right. The second has no spot and is marked 2.2. The third has the same spot towards the lower left and is marked 3.0." loading="lazy">
<figcaption>Figure 2: Artificial pictures, with their distance from the first one.</figcaption>
</figure>

A table compares two pictures point by point and adds up the differences into one
[distance](/lectures/artificial-intelligence/mathematics/), and a smaller distance
means more alike. By that measure the empty picture in <a href="#fig-moved" class="quarto-xref">Figure 2</a> is the more
like ours. A moved spot is wrong in two
places, where it was and where it is now, and a removed spot in only one.

{{% lectures/code %}}

``` r
distance <- function(a, b) sqrt(sum((a - b)^2))
c(spot_gone = distance(picture, grain),
  spot_moved = distance(picture, draw(row = 17, col = 11)))
```

     spot_gone spot_moved 
      2.154066   3.046309 

``` r
pixels <- function(m, name) {
  data.frame(row = c(row(m)), col = c(col(m)), value = c(m), name)
}
titles <- c(
  "The first",
  sprintf("No spot: %.1f", distance(picture, grain)),
  sprintf("Moved: %.1f",
          distance(picture, draw(row = 17, col = 11))))
trio <- rbind(pixels(picture, titles[1]),
              pixels(grain, titles[2]),
              pixels(draw(row = 17, col = 11), titles[3]))
trio$name <- factor(trio$name, titles)
ggplot(trio, aes(col, -row, fill = value)) +
  geom_raster() +
  scale_fill_gradient(low = "black", high = "white",
                      limits = c(0, 1)) +
  facet_wrap(~name) +
  coord_equal() +
  theme(legend.position = "none", axis.text = element_blank(),
        axis.title = element_blank(), panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Look through a small window

Your eye takes in a picture piece by piece. So we take a small window, 3 points
by 3, with nine numbers of its own. We lay it on a corner, multiply each point by
the number on top of it, add up the nine results and write the sum down. Then we
slide one step on and repeat.

Our first window has -1 down its left column, 0 in the middle and 1 on the right.

{{% lectures/walkthrough id="1" %}}
What does the window find at the left edge of the spot?
<!--slot-->

1.  Read the nine points under the window.

    0.3, 0.4, 0.7

    0.3, 0.8, 0.7

    0.2, 0.3, 0.6

2.  Add the right column, which counts for.

    0.7 + 0.7 + 0.6 =
    2.0

3.  Add the left column, which counts against.

    0.3 + 0.3 + 0.2 =
    0.8

4.  Subtract left from right.

    2.0 - 0.8 =
    1.2

{{% lectures/result %}}

The answer is 1.2, well above zero, so here
the picture gets brighter to the right. On a patch of plain dark field it gives
0.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$s = \sum_{i=1}^{3} \sum_{j=1}^{3} w_{ij} \, x_{ij}$$

\(x_{ij}\) is a point under the window, \(w_{ij}\) the window's number on top of it,
\(s\) the answer.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
patch <- round(picture[9:11, 14:16], 1)
patch
```

         [,1] [,2] [,3]
    [1,]  0.3  0.4  0.7
    [2,]  0.3  0.8  0.7
    [3,]  0.2  0.3  0.6

``` r
sum(patch * edge)
```

    [1] 1.2

``` r
flat <- round(picture[20:22, 4:6], 1) # plain dark field
round(sum(flat * edge), 10)
```

    [1] 0

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The answers make a new picture (<a href="#fig-window" class="quarto-xref">Figure 3</a>). A second window, of nine equal numbers,
takes the average and smooths the grain away.

<figure id="fig-window">
<img src="figures/fig-window-1.svg" alt="Three square grey images. Left: a grainy dark field with a bright round spot. Middle: the edge window turns the left border of the spot bright and its right border dark, on an even grey. Right: the averaging window gives a smoother picture of the same spot." loading="lazy">
<figcaption>Figure 3: An artificial picture, and what two windows make of it.</figcaption>
</figure>

The edge window lights up the left side of the spot and darkens the right. This
sliding is called **convolution**. It suits pictures because the window has only nine
numbers, its **weights**, however large the picture. And when the spot moves, the
window's answer moves with it. A machine that can find something in one corner can
therefore find it everywhere.

We chose those nine numbers by hand, as the doctor chose the age of 55 for
[the card](/lectures/artificial-intelligence/introduction/). Here too, examples
could settle them, in a machine that learns in several steps.

{{% lectures/code %}}

``` r
slide_over <- function(image, window) {
  k <- nrow(window)
  stops <- nrow(image) - k + 1
  out <- matrix(0, stops, stops)
  for (r in 1:stops) for (s in 1:stops) {
    out[r, s] <- sum(image[r:(r + k - 1), s:(s + k - 1)] * window)
  }
  out
}
edge <- matrix(c(-1, 0, 1), 3, 3, byrow = TRUE)
edge
```

         [,1] [,2] [,3]
    [1,]   -1    0    1
    [2,]   -1    0    1
    [3,]   -1    0    1

{{% lectures/then %}}
What does the window find at the left edge of the spot?
{{% /lectures/then %}}

``` r
as_points <- function(m, name) {
  m <- (m - min(m)) / (max(m) - min(m)) # stretch to 0..1
  data.frame(row = c(row(m)), col = c(col(m)), value = c(m), name)
}
three <- rbind(
  as_points(picture, "The picture"),
  as_points(slide_over(picture, edge), "Edge window"),
  as_points(slide_over(picture, matrix(1 / 9, 3, 3)), "Average"))
three$name <- factor(three$name, unique(three$name))
ggplot(three, aes(col, -row, fill = value)) +
  geom_raster() +
  scale_fill_gradient(low = "black", high = "white") +
  facet_wrap(~name) +
  coord_equal() +
  theme(legend.position = "none", axis.text = element_blank(),
        axis.title = element_blank(), panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## One unit is an old friend

Back to our seven measurements. A **neuron**, or unit, does two things. It keeps score, adding up the measurements, each multiplied by a
weight that counts for or against. Then it bends the total, for instance by
squeezing it into a fixed range.

Bend the total into a risk between 0 and 1, and one unit is a
[logistic regression](/lectures/biostatistics/glm/), to the letter. A **neural
network** is many units in **layers**. The first layer looks at the measurements
and the next at the answers of the first, as a senior doctor listens to the
juniors.

Without the bend the layers would be wasted. With it, a network can say "a high heart rate is a good sign, unless there is pain". The
name comes from nerve cells, and that is about as far as the likeness goes.

{{% lectures/deeper %}}
A unit and a network in symbols
<!--slot-->

Why would the layers be wasted without the bend? Change rupiah into dollars, then
dollars into euros, and you have done nothing that one exchange rate could not do.

A unit with seven inputs \(x_1, \dots, x_7\) computes a score <span class="lc-nowrap">\(z\),</span> then bends it:

$$z = w_0 + w_1 x_1 + \dots + w_7 x_7$$

$$\text{output} = f(z)$$

The \(w\) are the weights. \(w_0\) is a constant that shifts the whole score, and \(f\)
is the bend, or **activation function**. With the logistic curve
<span class="lc-nowrap">\(f(z) = 1 / (1 + e^{-z})\),</span> this is logistic regression.

Our network has 8 units in one **hidden layer**, between the measurements and the
answer. Their bend is `tanh`, another S-shaped curve, which runs from -1 to 1. The unit
at the end combines the eight answers and uses the logistic curve, so that the result
is a risk. That makes 73 weights: 8 for each hidden unit (seven measurements
and a constant), and 9 to combine them.

{{% /lectures/deeper %}}

## Build one

The 90 test patients, whose drawer
[we opened once](/lectures/artificial-intelligence/evaluation/), are left out, and
the network learns from the other 212. It puts
eight units between the seven measurements and the answer, 73 weights in
all.

It learns by [walking downhill](/lectures/artificial-intelligence/mathematics/#walking-downhill),
where height is how wrong the network is. From random weights, it feels which way
the ground falls and takes a small step. Blame for a wrong
answer is passed back layer by layer, as from a spoiled dish to each cook. This is
**backpropagation**.

As a check, 62 of the training patients sit out while the network learns from the
remaining 150, and every 25 steps we ask how wrong it is on both
groups. The score is
the **loss**, which is small for a good guess and large for a confident mistake.

<figure id="fig-learning">
<img src="figures/fig-learning-1.svg" alt="Two curves against the number of learning steps. For the patients the network saw, the loss falls steadily towards zero. For hidden patients it dips a little at once, is lowest at the dotted line near the left edge, and then climbs to about double." loading="lazy">
<figcaption>Figure 4: How wrong the network is. The dotted line marks its best moment on hidden patients.</figcaption>
</figure>

On the patients it learns from, the network keeps improving (<a href="#fig-learning" class="quarto-xref">Figure 4</a>). On the
hidden ones it is at its best at the first check after the start, at 25 steps,
and further study makes it worse. It is learning its patients by heart, which we called
[overfitting](/lectures/artificial-intelligence/workflow/). The simplest cure is to
stop in time, called **early stopping**.

{{% lectures/deeper %}}
Passing the blame back, and other ways to stop learning by heart
<!--slot-->

The loss here is the **log loss**. If \(p\) is the risk that the network gives a
patient, that patient costs

$$\begin{cases} -\log p & \text{if ill} \\ -\log (1 - p) & \text{if healthy} \end{cases}$$

and the loss \(L\) is the average over all patients.

Each step needs to know how \(L\) changes when one weight changes a little. For the
weights next to the answer this is as in logistic regression. For the inner weights the
**chain rule** multiplies the changes along the way: weight, hidden unit, answer, loss.
Doing this from the answer backwards is backpropagation. In the code, `miss` is what
the answer got wrong, `blame` is each hidden unit's share of it, and `bend` is the
slope of `tanh`.

We looked only every 25 steps. Looking after every single one of the first 80 steps
finds the lowest point even earlier:

Looked at this closely, the hidden patients are served best after 6
steps.

The race between the models was run five times, with different divisions, and the
results averaged. The 50 steps of the early version were chosen after watching some of the same
patients, which if anything flatters the network.

Early stopping is one cure. Another charges a price for large weights, as
[ridge and the lasso](/lectures/artificial-intelligence/algorithms/) do. A third,
**dropout**, switches off random units during training, so that no unit can lean on
another.

{{% lectures/code %}}

``` r
set.seed(2020)
out <- sample(nrow(x), 62) # the same hidden patients
one <- start(7, 8)         # the same first weights
each <- numeric(80)
for (i in 1:80) {
  one <- learn(one, seen, y[-out], steps = 1)
  each[i] <- loss(one, hidden, y[out])
}
which.min(each)
```

    [1] 6

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
heart$disease <- factor(heart$target == 0,
                        labels = c("no", "yes"))
heart <- heart[, c("disease", "age", "sex", "trestbps", "chol",
                   "thalach", "exang", "oldpeak")]
set.seed(2020)
test_rows <- sample(nrow(heart), 90)
train <- heart[-test_rows, ]
x <- as.matrix(train[, -1])
y <- as.numeric(train$disease == "yes")
```

``` r
answer <- function(net, x) {
  hidden <- cbind(1, tanh(cbind(1, x) %*% net$inner))
  list(hidden = hidden, p = plogis(drop(hidden %*% net$outer)))
}
learn <- function(net, x, y, steps, rate = 0.5) {
  for (i in seq_len(steps)) {
    a <- answer(net, x)
    miss <- (a$p - y) / length(y)
    bend <- 1 - a$hidden[, -1]^2 # slope of tanh
    blame <- (miss %o% net$outer[-1]) * bend
    net$outer <- net$outer - rate * drop(t(a$hidden) %*% miss)
    net$inner <- net$inner - rate * t(cbind(1, x)) %*% blame
  }
  net
}
start <- function(inputs, units) {
  list(inner = matrix(rnorm((inputs + 1) * units, sd = 0.5),
                      ncol = units),
       outer = rnorm(units + 1, sd = 0.5))
}
```

``` r
rescale <- function(new, by) {
  scale(new, colMeans(by), apply(by, 2, sd))
}
loss <- function(net, x, y) {
  p <- answer(net, x)$p
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
set.seed(2020)
out <- sample(nrow(x), 62)
seen <- rescale(x[-out, ], x[-out, ])
hidden <- rescale(x[out, ], x[-out, ])
net <- start(7, 8)
watch <- data.frame()
for (step in seq(0, 1500, by = 25)) {
  watch <- rbind(watch, data.frame(
    step, loss = c(loss(net, seen, y[-out]),
                   loss(net, hidden, y[out])),
    on = c("patients it saw", "hidden patients")))
  net <- learn(net, seen, y[-out], steps = 25)
}
on_hidden <- subset(watch, on == "hidden patients")
best_step <- on_hidden$step[which.min(on_hidden$loss)]
best_step
```

    [1] 25

``` r
ggplot(watch, aes(step, loss, colour = on, linetype = on)) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = best_step, linetype = "dotted") +
  annotate("text", x = 70, y = 1.4, hjust = 0, lineheight = 0.9,
           label = "best for the\nhidden patients") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Learning steps", y = "Loss (lower is better)",
       colour = NULL, linetype = NULL)
```

{{% lectures/then %}}
Passing the blame back, and other ways to stop learning by heart
{{% /lectures/then %}}
{{% /lectures/code %}}

## A race against logistic regression

We race it against the plain logistic regression, by
[cross-validation](/lectures/artificial-intelligence/workflow/). Each model learns
from nine tenths of the 212 patients and is tested on the rest, and the
tenths take turns. The network enters twice, after 50 steps, still early, and
after 2,000.

{{% lectures/table %}}
<div class="table-scroll">

| Model                | Wrong in 100 |
|:---------------------|-------------:|
| Logistic regression  |           23 |
| Network, 50 steps    |           23 |
| Network, 2,000 steps |           33 |

</div>
<!--slot-->
Wrong answers per 100 new patients.
{{% /lectures/table %}}

The network that kept studying does clearly worse, and stopping early only draws level.
All that machinery has bought us nothing.

Our seven columns already mean something, since people did the hard part by deciding what to measure. A neural network earns its keep when nobody can say
which numbers matter, as with the points of a picture, and when examples are plentiful.
With a small table the
simple model comes first, and it is often the one to keep.

{{% lectures/code %}}

``` r
one_round <- function() {
  fold <- sample(rep(1:10, length.out = nrow(x)))
  says <- matrix(NA, nrow(x), 3)
  for (f in 1:10) {
    inside <- fold != f
    a <- rescale(x[inside, ], x[inside, ])
    b <- rescale(x[!inside, ], x[inside, ])
    logit <- glm.fit(cbind(1, a), y[inside], family = binomial())
    short <- learn(start(7, 8), a, y[inside], steps = 50)
    long <- learn(short, a, y[inside], steps = 1950)
    says[!inside, ] <- cbind(
      plogis(drop(cbind(1, b) %*% logit$coefficients)),
      answer(short, b)$p, answer(long, b)$p)
  }
  colMeans((says > 0.5) != y)
}
set.seed(1)
wrong <- rowMeans(replicate(5, one_round()))
names(wrong) <- c("logistic", "stopped_early", "network")
round(wrong, 2)
```

         logistic stopped_early       network 
             0.23          0.23          0.33 

{{% /lectures/code %}}

## Stack the windows

A **convolutional network** stacks sliding windows in layers, and learns their weights
by the same walk downhill. The first layer tends to find edges and spots, much like
ours. The next finds combinations of edges, and a few layers on, a unit may answer to
something like a rib. **Deep** means no more than that there are many layers.

Nobody tells it what an edge is, and it needs a great many examples. In 2016 a network learnt to
spot diabetic eye disease in photographs of the back of the eye. Shown one eye that
needed a specialist and one that did not, it ranked the first higher about 99 times in
100. It had learnt from 128,175 pictures graded by eye doctors.[^1] Few clinics
have so many, so one borrows the early layers of a network trained on other pictures,
since edges are edges, and trains only the last ones. This is **transfer
learning**.

In a Swedish trial, some 80,000
women had their breast X-rays read either by two radiologists, as usual, or with
software that picked which pictures needed a second reader. That meant 46,345
readings instead of 83,231, and in this early analysis no fewer cancers were
found.[^2] The machine did not replace the doctors. It helped decide where to look
twice.

## Right for the wrong reason

"Suppose it learnt from thousands of X-rays," says the doctor. "Could it still
have learnt the wrong thing?"

It could, and we can show how on small **artificial** pictures from a hospital we
made up. Half are of ill patients and have a faint spot (<a href="#fig-hospital" class="quarto-xref">Figure 5</a>). The very ill are X-rayed in bed, with a
portable device that prints a bright mark in the corner. So 9 in 10 of the ill have the
mark, and 1 in 10 of the healthy.

<figure id="fig-hospital">
<img src="figures/fig-hospital-1.svg" alt="Two grainy grey squares. In the one for an ill patient, a small box surrounds a slightly brighter patch, and a short white bar sits in the top right corner. The one for a healthy patient has the same grain with neither." loading="lazy">
<figcaption>Figure 5: Two artificial pictures. We boxed the faint spot, and the machine gets no box.</figcaption>
</figure>

We train a single unit, a logistic regression, on all 144 points of 600 such pictures. On new ones from
the same hospital it is right 89% of the time. A second hospital uses the portable device for ill and
healthy equally often.

{{% lectures/keynumber %}}
52%
<!--slot-->

of the second hospital's pictures are judged correctly. A coin would get about 50%.

{{% /lectures/keynumber %}}
<figure id="fig-shortcut">
<img src="figures/fig-shortcut-1.svg" alt="A grid of 12 by 12 squares, teal where brightness counts towards ill and brown where it counts towards healthy. The two squares in the top right corner, labelled the mark, are by far the darkest teal. Paler teal is scattered over the middle, with no clear shape." loading="lazy">
<figcaption>Figure 6: Artificial data. How much each point counts.</figcaption>
</figure>

The weights show where it was looking, which was mostly at the mark
(<a href="#fig-shortcut" class="quarto-xref">Figure 6</a>). It learnt who gets X-rayed in bed. Such a rule is called a
**shortcut**. By its own lights the machine did nothing wrong, since the mark
really was the best clue in its pile.

{{% lectures/takeaway %}}

Right 89% of the time at its own hospital and
52% at one where the corner mark meant nothing,
the machine had learnt whatever told its examples apart.

{{% /lectures/takeaway %}}

It happens to real networks. In 2018 researchers trained networks to find pneumonia,
with 158,323 chest X-rays. A network could tell from the picture alone which of two
hospital systems it came from, almost every time. Pneumonia was far more common in one
of them, so knowing the system was worth a lot. The model that did best on the hospitals it
learnt from did clearly worse on a third system's pictures.[^3] Something similar
was found in systems that claimed to see COVID-19 on X-rays.[^4] A test on
pictures from the same pile will not show this.

{{% lectures/deeper %}}
What the shortcut machine was, and what the mark alone would score
<!--slot-->

It is a [logistic regression](/lectures/biostatistics/glm/) on all 144 points, with a
penalty that keeps the weights small
([ridge](/lectures/artificial-intelligence/algorithms/)). The size of the penalty was
chosen by cross-validation on the 600 training pictures.

A rule that looked at the corner and nothing else would be right about 9 times in 10 at
home, because about 9 in 10 of the ill have the mark and about 9 in 10 of the healthy do
not. Our machine's 89% is no better than that. In the
second hospital such a rule is a coin.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(glmnet)
one_picture <- function(ill, mark) {
  m <- matrix(rnorm(144, 0.3, 0.1), 12)
  if (ill) {
    at <- sample(3:10, 2, replace = TRUE)
    r <- at[1] + 0:1
    s <- at[2] + 0:1
    m[r, s] <- m[r, s] + 0.2
  }
  if (mark) m[1, 11:12] <- 0.9
  c(m)
}
hospital <- function(n, mark_if_ill, mark_if_healthy) {
  ill <- rep(c(TRUE, FALSE), each = n / 2)
  mark <- runif(n) < ifelse(ill, mark_if_ill, mark_if_healthy)
  list(ill = ill, x = t(mapply(one_picture, ill, mark)))
}
set.seed(1)
home <- hospital(600, 0.9, 0.1)
model <- cv.glmnet(home$x, home$ill, family = "binomial",
                   alpha = 0)
right <- function(at) {
  mean((predict(model, at$x, s = "lambda.min") > 0) == at$ill)
}
result <- c(home = right(hospital(600, 0.9, 0.1)),
            elsewhere = right(hospital(600, 0.5, 0.5)))
round(result, 2)
```

         home elsewhere 
         0.89      0.52 

``` r
set.seed(3)
ill_one <- matrix(one_picture(TRUE, TRUE), 12)
set.seed(3) # the same grain, without spot and mark
well_one <- matrix(one_picture(FALSE, FALSE), 12)
titles <- c("Ill: spot and mark", "Healthy: neither")
pair <- rbind(pixels(ill_one, titles[1]),
              pixels(well_one, titles[2]))
pair$name <- factor(pair$name, titles)
spot <- which(ill_one - well_one > 0.1, arr.ind = TRUE)
spot <- spot[spot[, "row"] > 1, ] # leave the mark out
box <- data.frame(
  name = factor(titles[1], titles),
  xmin = min(spot[, "col"]) - 0.5, xmax = max(spot[, "col"]) + 0.5,
  ymin = -max(spot[, "row"]) - 0.5, ymax = -min(spot[, "row"]) + 0.5)
ggplot(pair) +
  geom_raster(aes(col, -row, fill = value)) +
  geom_rect(data = box, aes(xmin = xmin, xmax = xmax,
                            ymin = ymin, ymax = ymax),
            fill = NA, colour = "#3fe0d0", linewidth = 1) +
  scale_fill_gradient(low = "black", high = "white",
                      limits = c(0, 1)) +
  facet_wrap(~name) +
  coord_equal() +
  theme(legend.position = "none", axis.text = element_blank(),
        axis.title = element_blank(), panel.grid.major = element_blank())
```

``` r
weights <- matrix(coef(model, s = "lambda.min")[-1], 12)
map <- data.frame(row = c(row(weights)), col = c(col(weights)),
                  weight = c(weights))
ggplot(map, aes(col, -row, fill = weight)) +
  geom_tile(colour = "grey90") +
  annotate("rect", xmin = 10.5, xmax = 12.5, ymin = -1.5,
           ymax = -0.5, fill = NA, colour = "black",
           linewidth = 1) +
  annotate("text", x = 12.5, y = 0.3, hjust = 1,
           label = "the mark") +
  scale_fill_gradient2(low = "#8a4b00", mid = "white",
                       high = "#0f7981", breaks = c(-1, 0, 3),
                       labels = c("healthy", "neither", "ill")) +
  coord_equal() +
  labs(fill = "A bright point here says") +
  theme(legend.title.position = "top",
        legend.key.width = grid::unit(1.8, "cm"),
        axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Machines that read

The same bricks, laid differently, read text. A **language model** says, given the
words so far, how likely each next word is. The tiniest one only counts. In four
**invented** notes, "chest" is followed by "pain" 3 times out
of 4, so it bets on "pain".

A large language model has read an enormous amount of text and looks back over thousands of words.
To continue a text well takes
grammar, facts and something like reasoning, so it can summarise a letter or explain
a result. But at the root it is trained to
produce a *likely* text, and a likely sentence can be false. When it is wrong, it is
wrong in the same confident tone, sometimes with a reference that does not exist. So
use it where someone can check the answer, and think twice before you paste a patient
into somebody else's computer.

{{% lectures/deeper %}}
The smallest language model, and what attention is for
<!--slot-->

The four notes are "no chest pain at rest", "chest pain on exercise", "chest clear" and
"chest pain since monday". The model keeps, for each word, a count of the words that
came right after it. That is all it knows. After "pain" it has no favourite: "at", "on"
and "since" each came once.

A large language model makes the same kind of bet. It looks back not at one word but at
thousands, with a mechanism called **attention** that weighs which earlier words matter
for the next one. Networks built around it are **transformers**.[^5]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
notes <- "no chest pain at rest . chest pain on exercise .
          chest clear . chest pain since monday ."
words <- scan(text = notes, what = "", quiet = TRUE)
after <- function(word) {
  table(words[which(words == word) + 1])
}
after("chest")
```

    clear  pain 
        1     3 

``` r
after("pain")
```

       at    on since 
        1     1     1 

{{% /lectures/code %}}

## Two more questions

"It is no brain, then," says the doctor.

It is weighted sums, bent and stacked, that walked downhill on a large pile of
examples. It can use patterns that no one has put into words, but it learns whatever separates the pile, whether that is a sick
lung or a mark in the corner, and it cannot tell which. A machine that reads
pictures can therefore be right for the wrong reason.

The list for the salesperson gets two more questions. In which *other* hospitals
was it tested? And where does it look? The doctor puts the second brochure on top
of the first. The salesperson has not yet sent an answer to either.[^6]

[^1]: Gulshan, V., Peng, L., Coram, M., et al. (2016). Development and
    validation of a deep learning algorithm for detection of diabetic retinopathy in
    retinal fundus photographs. *JAMA*, 316(22), 2402--2410.
    <https://doi.org/10.1001/jama.2016.17216>. Each training picture was graded three to
    seven times. The "99 times in 100" is the area under the ROC curve, 0.99 in two
    separate test sets.

[^2]: Lång, K., Josefsson, V., Larsson, A. M., et al. (2023). Artificial
    intelligence-supported screen reading versus standard double reading in the
    Mammography Screening with Artificial Intelligence trial (MASAI). *The Lancet
    Oncology*, 24(8), 936--944. <https://doi.org/10.1016/S1470-2045(23)00298-X>

[^3]: Zech, J. R., Badgeley, M. A., Liu, M., et al. (2018). Variable generalization
    performance of a deep learning model to detect pneumonia in chest radiographs.
    *PLoS Medicine*, 15(11), e1002683. <https://doi.org/10.1371/journal.pmed.1002683>

[^4]: DeGrave, A. J., Janizek, J. D., & Lee, S. I. (2021). AI for radiographic
    COVID-19 detection selects shortcuts over signal. *Nature Machine Intelligence*.
    <https://doi.org/10.1038/s42256-021-00338-7>

[^5]: Vaswani, A., Shazeer, N., Parmar, N., et al. (2017). Attention is all
    you need. <https://arxiv.org/abs/1706.03762>

[^6]: The folder is Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). All pictures and notes in
    this chapter are artificial.
