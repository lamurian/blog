---
title: Can It Read a Picture?
description: >-
  The salesperson returns with a machine that reads X-rays. To judge it we build
  a neural network small enough to see through, slide a window over a picture,
  and catch a machine that is right for the wrong reason.
date: 2026-12-26T00:00:00.000Z
weight: 70
tags:
  - machine-learning
  - deep-learning
  - r
math: true
params:
  kind: lecture
---


The salesperson is back a week later, and the new brochure lies open on the table. This
machine does not want measurements. It reads chest X-rays, by *deep learning*, and the cover shows a brain
made of light.

"Ours needed seven numbers," says the doctor. "This one needs a photograph. What does
it do that ours cannot?"

There are no pictures in our folder. So wherever this chapter needs one, **we draw it
ourselves, and it shows no patient**. The rest is our own data, a page of code, and
no brain.

## A picture is a table of numbers

A digital picture is a grid. Every point holds a number, here 0 for black up to 1
for white. We draw one of 28 by 28 points: a dark, grainy field with a
bright round spot.

That is all the machine gets. You can see the edge of the spot in the numbers if you
look for it. A real X-ray is the same thing with more rows and columns.

Then why not use what we have? Turn the grid into one long row and give it to a
[logistic regression](/lectures/biostatistics/glm/), or look for the
[nearest neighbour](/lectures/artificial-intelligence/mathematics/). Two things go wrong.
The first is size. A modest picture of 512 by 512 points has
262,144 columns, and so as many weights to learn, from
perhaps a few thousand patients. We
[know how that ends](/lectures/artificial-intelligence/workflow/). The second is worse.

By distance, the picture is closer to one with *no* spot than to one with the
same spot a little further down and to the left. To a table, column 200 and column 201 are
as different as age and cholesterol. It has no idea that they are
neighbours, or that a spot is a spot wherever it sits.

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
distance <- function(a, b) sqrt(sum((a - b)^2))
c(spot_gone = distance(picture, grain),
  spot_moved = distance(picture, draw(row = 17, col = 11)))
```

     spot_gone spot_moved 
      2.154066   3.046309 

{{% /lectures/code %}}

## Look through a small window

You do not look at a picture all at once either. Take a small window, say 3 by 3
points. Slide it over the picture, and at each stop ask the same small question:
how well does what I see match the pattern in my window? Multiply point by point,
add up, write the sum down, move on.

This window answers to places that are darker on the left and brighter on the right.
Another one, of nine equal weights, takes the average and so smooths the grain away.

<figure id="fig-window">
<img src="figures/fig-window-1.svg" alt="Three square grey images. Left: a grainy dark field with a bright round spot. Middle: the edge window turns the left border of the spot bright and its right border dark, on an even grey. Right: the averaging window gives a smoother picture of the same spot." loading="lazy">
<figcaption>Figure 1: An artificial picture, drawn by the code above, and what two sliding windows make of it.</figcaption>
</figure>

The operation is called **convolution**, and <a href="#fig-window" class="quarto-xref">Figure 1</a> shows why it suits pictures.
The window has nine weights, however large the picture. And when the spot moves, the
answer moves along with it and is otherwise the same. Learning to find something in one
corner is learning to find it everywhere.

We chose those nine numbers by hand, though. That should sound familiar. In the
[first chapter](/lectures/artificial-intelligence/introduction/) the doctor said "55",
and then we let the folder choose. Here too: leave the nine numbers open, and let
examples settle them. For that we need a machine that can learn in several steps, one
on top of the other.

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

``` r
library(ggplot2)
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
  theme_void(base_size = 14) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## One unit is an old friend

Back to our seven measurements. A **neuron**, in this trade, does two things. It
adds up its inputs, each with a weight, and bends the result.

$$\text{output} = f(w_0 + w_1 x_1 + \dots + w_7 x_7)$$

If the bend \(f\) is the S-shaped logistic curve, this is logistic regression, to the
letter. A **neural network** is many of these, in **layers**. The units of the first
layer look at the measurements. The units of the next look at the answers of the first.

The bend matters. A weighted sum of weighted sums is again a weighted sum, so without
it ten layers could do no more than one. With it, a network can say "a high heart rate
is a good sign, unless there is pain".

The name comes from nerve cells, and that is about as far as the likeness goes.

## Build one

We take the training patients and leave the 90 in the drawer alone. They have had
their day, in [the last chapter](/lectures/artificial-intelligence/evaluation/).

How does it learn? By
[walking downhill](/lectures/artificial-intelligence/mathematics/#walking-downhill).
Start with random weights and measure how wrong the answers are. Then ask for each
weight which way is less wrong, and take a small step. For the outer weights that
question is easy. For the inner ones the blame has to be passed back through the layer
in between, by the chain rule. This is **backpropagation**.

The bend inside is `tanh`, another S-shaped curve. With eight units in the hidden layer
there are 73 weights: eight for each unit (seven measurements and a
constant), and nine to combine them. We hide 62 training patients, let the network learn
from the others, and every 25 steps ask how wrong it is on both groups. "Wrong" is the
**log loss** here, which punishes a confident mistake more than a timid one.

<figure id="fig-learning">
<img src="figures/fig-learning-1.svg" alt="Two curves against the number of steps. The loss on patients it saw falls steadily towards zero. The loss on hidden patients drops at once, reaches its lowest point at the dotted line near the left edge, and then climbs to well above where it began." loading="lazy">
<figcaption>Figure 2: Loss of the network while it learns. The dotted line marks the step where the hidden patients were served best.</figcaption>
</figure>

You have seen the shape of <a href="#fig-learning" class="quarto-xref">Figure 2</a> before. On the patients it knows, the
network keeps improving. On the hidden ones it is at its best after
25 steps, and further study makes it worse. One cure is simply to stop
there, called **early stopping**. Others charge for large weights, as ridge and the
lasso did, or switch off random units during training, called **dropout**.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the statistics course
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
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Learning steps", y = "Loss", colour = NULL,
       linetype = NULL)
```

{{% /lectures/code %}}

## Was it worth it?

Now a fair comparison with the plain logistic regression, on the same folds.
The network gets 50 steps in one version and 2,000 in the other.

The network that kept learning is wrong for
33% of the hidden patients. Stopped early it comes
to 23%, and the plain logistic regression to
23%. All that machinery has bought us nothing.

That is no accident. We have 212 patients and seven columns, each of which
already means something. The doctor did the hard part when choosing what to measure. A
neural network earns its keep when nobody can say which numbers matter, as with the
points of a picture, and when there are a great many examples. On small tables, try the
simple model first, and often last.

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

Now put the two ideas together. A **convolutional network** has layers of sliding
windows whose weights are learnt by the very same steps downhill. The first layer tends
to end up with edges and spots, much like ours. The next slides its windows over the
answers of the first, and finds combinations of edges. A few layers on, a unit may
answer to something like a rib or a lesion. **Deep** means no more than this: many
layers.

Nobody tells it what an edge is. The price is appetite. In 2016 a network learnt to spot
diabetic eye disease in photographs of the retina, with an area under the ROC curve of
0.99 in two separate test sets. It had learnt from 128,175 images, each graded three to
seven times by eye doctors.[^1]

Few clinics have that. So one starts from a network trained on another large pile of
pictures, keeps the early layers, since edges are edges, and trains the last ones on
one's own few thousand. This is **transfer learning**.

What such a machine is good *for* is a different question from its score. In a Swedish
trial, some 80,000 women had their mammograms read either by two radiologists, as usual,
or with software that decided which ones needed a second reader. The software group took
46,345 readings instead of 83,231, and in this early analysis no fewer cancers were
found.[^2] The machine did not replace the doctors. It helped decide where to look
twice.

## Right for the wrong reason

"So this one learnt from thousands of X-rays," says the doctor. "Then it knows what
pneumonia looks like."

Perhaps. Let us draw 600 small pictures, all **artificial**. Half are "ill" and have a
faint spot somewhere. There is one more thing. In this imaginary hospital the very ill
are X-rayed in bed, with a portable device that prints a small bright mark in the
corner. So 9 in 10 of the ill have the mark, and 1 in 10 of the healthy.

The model is a logistic regression on all 144 points, with a penalty. On new pictures
from the same hospital it is right 89% of the time. In a
second hospital, where the portable device is used for ill and healthy alike, it gets
52%, and a coin gets 50. Where was it looking?

<figure id="fig-shortcut">
<img src="figures/fig-shortcut-1.svg" alt="A grid of 12 by 12 squares. The two squares in the top right corner, where the mark is printed, are the darkest. The others are pale, slightly green in the middle, with no clear shape." loading="lazy">
<figcaption>Figure 3: The weight the model gives to each point of the artificial pictures. The mark is printed in the top right corner.</figcaption>
</figure>

Mostly at the mark (<a href="#fig-shortcut" class="quarto-xref">Figure 3</a>), with a pale haze over the middle, where spots may turn
up. It learnt who gets X-rayed in bed. Such a rule is called a
**shortcut**, and the model did nothing wrong by its own lights: the mark really was the
best clue in the pile.

It happens to real networks. In 2018 researchers trained networks to find pneumonia in
158,323 chest X-rays from three hospital systems. A network could tell
from the picture alone which of two systems it came from almost every time. Since
pneumonia was far more common in one of them, that alone was worth a lot. The
model that did best at home did clearly worse on pictures from the third.[^3]
Something similar was found in systems that claimed to see COVID-19 on
X-rays.[^4]

No test set drawn from the same pile will show this. You have to take the machine
somewhere else, and look at where it looks.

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
weights <- matrix(coef(model, s = "lambda.min")[-1], 12)
map <- data.frame(row = c(row(weights)), col = c(col(weights)),
                  weight = c(weights))
ggplot(map, aes(col, -row, fill = weight)) +
  geom_tile(colour = "grey90") +
  scale_fill_gradient2(low = "#8a4b00", mid = "white",
                       high = "#0f7981") +
  coord_equal() +
  theme_void(base_size = 14)
```

{{% /lectures/code %}}

## Machines that read

The same bricks, laid differently, read text. A **language model** does one thing: given
the words so far, it says how likely each next word is. The smallest one only counts.
Here are four **invented** notes.

After "chest" it bets on "pain", 3 to 1. A large language model makes the same kind of
bet, with two differences. It has read an enormous amount of text. And it looks back not
at one word but at thousands, with a mechanism called **attention** that weighs which
earlier words matter for the next one. Networks built around it are
**transformers**.[^5]

That explains both faces of these systems. To continue a text well you need grammar,
facts and something that looks like reasoning, so they can summarise a letter or explain
a result. But at the root they are trained to produce a *likely* text, and a likely
sentence can be false. When they are wrong, they are wrong in the same confident tone,
sometimes with a reference that does not exist. So use them where someone can check the
answer, and think twice before you paste a patient into somebody else's computer.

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

## What we ask the salesperson

"It is no brain, then," says the doctor.

It is weighted sums, bent and stacked, that slid downhill on a large pile of examples.
This is a remarkable thing, and it can use patterns that no one has put into words. It
learns whatever separates the pile, a lesion or a mark in the corner, and does not know
the difference.

So our questions from last time still stand, and there are two new ones. In which *other*
hospitals was it tested? And where does it look?

The salesperson promises to send a report. The doctor closes the brochure. "Suppose all
the answers are good, and we switch it on next Monday. And then it misses somebody. Who
answers for it?" That is the
[last question of this course](/lectures/artificial-intelligence/practice/).[^6]

[^1]: Gulshan, V., Peng, L., Coram, M., et al. (2016). Development and
    validation of a deep learning algorithm for detection of diabetic retinopathy in
    retinal fundus photographs. *JAMA*, 316(22), 2402--2410.
    <https://doi.org/10.1001/jama.2016.17216>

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

[^6]: Our patients: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). All pictures and notes in
    this chapter are artificial.
