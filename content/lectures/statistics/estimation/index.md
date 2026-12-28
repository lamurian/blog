---
title: The Best Guess
description: >-
  Three colleagues find three typical reaction times in one pile of data. To
  choose, say what you want to know, then judge each recipe by what it would do
  on many other samples.
date: 2020-11-21T00:00:00.000Z
weight: 40
tags:
  - descriptive-statistics
  - sampling
  - r
math: true
params:
  kind: lecture
---


[The last chapter](/lectures/statistics/distributions/) drew the whole shape of
chance. Now the statistician wants one number to speak for such a shape.

"How long does it take to decide that a string of letters is a word?" asks the
doctor. The psychologist has something to practise on from their old laboratory,
a real experiment by Freeman and colleagues.[^1] 25 people saw
strings of letters, one at a time. For each they pressed a button for "word" or
"not a word", and a clock ran until they did. These are not our patients, and
their times say nothing about anybody's heart.

## Three numbers and a vote

Three colleagues each go away to find the typical time.

The doctor adds up all 7,358 times and divides by how many there
are. That is the [mean](/lectures/biostatistics/intro/),
1.135 seconds.

The statistician lines the times up and takes the one in the middle, the
**median**: 0.953 seconds.

The psychologist has a habit from the laboratory: set aside the fastest tenth
and the slowest tenth, and average what is left. This is a **trimmed mean**,
here 1.036 seconds.

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Histogram of reaction times. It rises steeply to a peak below one second and falls away in a long right tail. Three upright lines stand close together: the median at 0.953, the trimmed mean at 1.036 and the mean at 1.135 seconds." loading="lazy">
<figcaption>Figure 1: All 7,358 answers, three typical times. The few slower than 3.5 seconds are out of view.</figcaption>
</figure>

<a href="#fig-three" class="quarto-xref">Figure 1</a> shows why they differ. A time cannot go below zero but can go a long
way up, so the pile has a long right tail. The tail pulls the mean upwards:
63 answers in 100 were quicker than it.

The doctor proposes a vote. There are three voters and three candidates, and
each voter is fond of their own. The doctor then offers the trimmed mean, since
it is in the middle and nobody can be offended. "In the middle of three
opinions," says the statistician. "Opinions about what?"

All three sums are correct. A vote cannot choose between them, because none of
the three has been given a job.

{{% lectures/code %}}

``` r
words <- read.csv("../../data/words.csv")
rt <- words$rt # seconds, one row for each answer
centre <- c(mean = mean(rt), median = median(rt),
            trimmed = mean(rt, trim = 0.1))
length(rt)
```

    [1] 7358

``` r
round(centre, 3)
```

       mean  median trimmed 
      1.135   0.953   1.036 

``` r
library(ggplot2)
kinds <- c("Median", "Trimmed", "Mean")
shown <- factor(paste(kinds, num(centre[c(2, 3, 1)], 3)))
shown <- factor(shown, levels = as.character(shown))
marks <- data.frame(which = shown, at = centre[c(2, 3, 1)])
ggplot(words, aes(rt)) +
  geom_histogram(binwidth = 0.1, boundary = 0,
                 fill = "#a9cdd0") +
  geom_vline(data = marks, linewidth = 0.9,
             aes(xintercept = at, colour = which,
                 linetype = which)) +
  scale_colour_manual(values = c("#161c26", "#8a4b00",
                                 "#0f7981")) +
  scale_linetype_manual(values = c("dashed", "dotted",
                                   "solid")) +
  coord_cartesian(xlim = c(0, 3.5)) +
  labs(x = "Time to decide (seconds)", y = "Answers",
       colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## What did you want to know?

Before asking which recipe is best, name the dish. The doctor is booking a room
for a new volunteer and needs to know how long the answering will take. The
volunteer asks something else: how long does one decision usually take?

{{% lectures/walkthrough id="1" %}}
How long will 300 decisions take?
<!--slot-->

1.  Multiply the number of strings by the mean time.

    300 × 1.135 = 341 seconds

2.  Try the same with the median.

    300 × 0.953 = 286 seconds

3.  See how much the second booking falls short.

    341 − 286 = 55 seconds

{{% lectures/result %}}

Book for the mean: about 5.7 minutes of deciding, not
counting pauses. The median would leave you about
55 seconds short.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
strings <- 300 # about what each person in the experiment saw
round(strings * centre[c("mean", "median")]) # seconds
```

      mean median 
       341    286 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Only the mean gives the total back when multiplied by the count, which is also
why [a budget is paid in means](/lectures/health-economics/trial/#the-budget-is-paid-in-means).
The volunteer asks about the middle answer, and there the median serves.

Three words keep this straight. The **estimand** is what you want to know, such
as the mean time of all such answers: the dish you ordered. An **estimator** is
the recipe, such as "add up and divide". An **estimate** is what the recipe
makes from the data in front of you, such as 1.135
seconds: tonight's plate.

{{% lectures/takeaway %}}

Say what you want to know before you choose how to guess it.

{{% /lectures/takeaway %}}

## Cook it many times

Suppose the target is the mean time, and a small new study has 20 answers. Is
"add up and divide" still the recipe to use?

A cook is not judged by one dinner. To judge a recipe we need many samples, and
a truth to compare them with. So we pretend that the 7,358 times
are all the answers there are. Then the truth is known:
1.135 seconds. We draw 20 times at random, putting each
back before the next draw, try all three recipes on them, and do this 10,000
times.

It is a pretence in another way too. The times come from 25 people, and
[answers of one person hang together](/lectures/statistics/dependence/). Our
draws ignore that.

<figure id="fig-dinners">
<img src="figures/fig-dinners-1.svg" alt="Three histograms under one another, with a solid line at the target, 1.135 seconds. The mean is centred on the line. The trimmed mean is centred lower, at 1.05, and the median lower still, at 0.97. The trimmed mean is the narrowest." loading="lazy">
<figcaption>Figure 2: 10,000 samples of 20 answers, drawn by computer from the real times. Each recipe makes a pile of its own.</figcaption>
</figure>

Each pile in <a href="#fig-dinners" class="quarto-xref">Figure 2</a> shows what one recipe would have said on other days:
its [sampling distribution](/lectures/statistics/variation/). Where is its
centre? The mean's pile is centred on the target. The trimmed
mean's centre is at 1.05 seconds and the median's at
0.97, both below it. The gap between a recipe's average
result and the target is its **bias**.

How widely does it scatter? The square of the pile's
[standard deviation](/lectures/biostatistics/intro/) is its **variance**. Here
the mean scatters most, with a standard deviation of 0.131
seconds, against 0.125 for the median and
0.115 for the trimmed mean.

So the mean is right on average and jumpy. The trimmed mean is steadier, and it
aims low.

{{% lectures/code %}}

``` r
three <- function(x) {
  c(mean = mean(x), median = median(x),
    trimmed = mean(x, trim = 0.1))
}
set.seed(40)
dinners <- replicate(10000,
  three(sample(rt, 20, replace = TRUE)))
round(rowMeans(dinners), 3)      # the centre of each pile
```

       mean  median trimmed 
      1.134   0.973   1.049 

``` r
round(apply(dinners, 1, sd), 3)  # its scatter
```

       mean  median trimmed 
      0.131   0.125   0.115 

``` r
keys <- c("mean", "trimmed", "median")
titles <- c("Mean", "Trimmed mean", "Median")
piles <- data.frame(
  recipe = factor(rep(titles, each = 10000), titles),
  value = as.vector(t(dinners[keys, ])))
ends <- c("Target", "Centre of the pile")
marks <- data.frame(
  recipe = factor(rep(titles, 2), titles),
  line = factor(rep(ends, each = 3), ends),
  at = c(rep(centre[["mean"]], 3), cen[keys]))
ggplot(piles, aes(value)) +
  geom_histogram(binwidth = 0.03, fill = "#a9cdd0") +
  geom_vline(data = marks, linewidth = 0.8,
             aes(xintercept = at, linetype = line,
                 colour = line)) +
  scale_colour_manual(values = c("#161c26", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  facet_wrap(~recipe, ncol = 1) +
  coord_cartesian(xlim = c(0.7, 1.7)) +
  labs(x = "Result from 20 answers (seconds)", y = "Samples",
       colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## One score for two kinds of miss

We want one number to rank them. For each sample, take the distance between the
result and the target, and square it. A miss below then counts like a miss
above, and a large miss counts for much more than a small one. Average over all
samples. This is the **mean squared error**, and it splits neatly into the
variance plus the bias squared. Small is good.

Try it on an even smaller study, of ten answers, drawn 40,000 times. Here the
trimmed mean drops the fastest and the slowest and averages the other eight.

{{% lectures/walkthrough id="2" %}}
With ten answers, which recipe scores better for the mean time?
<!--slot-->

1.  The mean of ten answers is centred on the target, so it has no bias. Its
    score is its variance.

    0 + 0.0359 = 0.0359

2.  The trimmed mean is centred 0.075 seconds too low. Square
    that.

    0.075 × 0.075 = 0.0056

3.  Add its variance, which is smaller.

    0.0056 + 0.0287 = 0.0343

4.  Take square roots to get back to seconds: a typical size of miss.

    √0.0359 = 0.189 for the mean

    √0.0343 = 0.185 for the trimmed mean

{{% lectures/result %}}

The trimmed mean scores better, although it is off on average. It wins by a
whisker.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{MSE} = \text{variance} + \text{bias}^2$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
target <- mean(rt) # the mean of the whole pile
draw <- function(n) {
  replicate(40000, three(sample(rt, n, replace = TRUE)))
}
score <- function(g) {
  data.frame(recipe = rownames(g),
    bias = rowMeans(g) - target,
    variance = rowMeans((g - rowMeans(g))^2),
    mse = rowMeans((g - target)^2))
}
set.seed(41)
days <- draw(10)
ten <- score(days)
ten
```

             recipe         bias   variance        mse
    mean       mean  0.001016075 0.03587423 0.03587526
    median   median -0.147077665 0.03081245 0.05244429
    trimmed trimmed -0.075033550 0.02870118 0.03433122

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Read the score for what it is. The trimmed mean was not nearer on most days: it
beat the mean in only 39 samples in 100. It wins because its
bad days are less bad. It missed by more than 0.4 seconds in
1.6 samples in 100, and the mean in
3.3.

<figure id="fig-score">
<img src="figures/fig-score-1.svg" alt="Stacked bars for three recipes at 10, 20 and 200 answers. With 10, the trimmed mean is slightly shortest. With 20, the mean is shortest, and with 200 it is far shortest, while the bars of the median and the trimmed mean are almost all bias." loading="lazy">
<figcaption>Figure 3: Computer draws from the real times, aiming at the mean. Each bar is a score, split into scatter and bias. Shorter is better; each panel has its own scale.</figcaption>
</figure>

The win does not last. In <a href="#fig-score" class="quarto-xref">Figure 3</a> the mean is already best with 20 answers.
Scatter shrinks as answers pile up, but a bias stays where it is. A little
bias can be a good bargain when data are few, and a poor one when they are many.

{{% lectures/deeper %}}
Why the score splits in two, and a bias that pays
<!--slot-->

Call the estimator \(T\) and the target <span class="lc-nowrap">\(\theta\).</span> Add and subtract the average
result <span class="lc-nowrap">\(E(T)\),</span> and write \(b = E(T) - \theta\) for the bias:

$$E(T - \theta)^2 = E\big(T - E(T) + b\big)^2$$

Opening the square gives three terms:

$$E\big(T - E(T)\big)^2 + 2b\,E\big(T - E(T)\big) + b^2$$

The middle one is zero, since \(T - E(T)\) averages to zero. What is left is
<span class="lc-nowrap">\(\text{Var}(T) + b^2\).</span> The identity also holds among the simulated samples of
ten: for all three recipes, variance plus squared bias gives the score, up to
the computer's rounding.

**When bias pays handsomely.** Estimate each person's mean time from only 10 of
their answers. Then pull all 25 means towards their common average, each by the
same share, and by more the noisier they are:

$$\hat\mu_i = \bar{m} + c\,(m_i - \bar{m})$$

$$c = \max\left(0,\ 1 - \frac{(k-3)\,v}{\sum_i (m_i - \bar{m})^2}\right)$$

Here \(m_i\) is the mean of person <span class="lc-nowrap">\(i\),</span> \(\bar{m}\) the average of those
means, \(k = 25\) the number of people and \(v\) the noise variance of one such
mean. This is the **James-Stein estimator**. Each shrunk mean is biased. Yet for
independent normal means with a common, known <span class="lc-nowrap">\(v\),</span> and \(k\) of at least 4,
the total mean squared error is smaller than that of the plain means, whatever
the true values are.[^2] Our noise is neither normal nor equal, so we check.
The yardstick is each person's mean over all their *other* answers.

Over 2,000 random picks of 10 answers, the score falls from
0.0293 to 0.0226, by
23%. The gain is for the
group: the shrunk value is nearer for 56 people in
100, not for all. Mixed models pull the same way, as in
[two reviews do not make a ranking](/lectures/psychological-statistics/mixed/#two-reviews-do-not-make-a-ranking).

{{% lectures/code %}}

``` r
round(ten$variance + ten$bias^2 - ten$mse, 12)
```

    [1] 0 0 0

``` r
by_person <- split(words$rt, words$person)
one_go <- function(i) {
  pick <- lapply(by_person, function(x) sample(length(x), 10))
  few <- mapply(function(x, p) x[p], by_person, pick)
  rest <- mapply(function(x, p) mean(x[-p]), by_person, pick)
  raw <- colMeans(few)
  noise <- mean(apply(few, 2, var)) / 10
  keep <- max(0, 1 - 22 * noise / sum((raw - mean(raw))^2))
  shrunk <- mean(raw) + keep * (raw - mean(raw))
  c(plain = mean((raw - rest)^2),
    shrunk = mean((shrunk - rest)^2),
    nearer = mean(abs(shrunk - rest) < abs(raw - rest)))
}
set.seed(45)
stein <- rowMeans(sapply(1:2000, one_go))
round(stein, 4)
```

     plain shrunk nearer 
    0.0293 0.0226 0.5611 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
sizes <- c("10 answers", "20 answers", "200 answers")
all3 <- rbind(ten, twenty, many)
all3$size <- factor(rep(sizes, each = 3), sizes)
all3$name <- factor(rep(c("Mean", "Median", "Trimmed"), 3),
                    c("Trimmed", "Median", "Mean"))
parts <- c("Scatter (variance)", "Bias, squared")
long <- rbind(
  data.frame(all3[c("size", "name")], part = parts[1],
             value = all3$variance),
  data.frame(all3[c("size", "name")], part = parts[2],
             value = all3$bias^2))
long$part <- factor(long$part, rev(parts))
ggplot(long, aes(value, name, fill = part)) +
  geom_col() +
  facet_wrap(~size, ncol = 1, scales = "free_x") +
  scale_fill_manual(values = c("#8a4b00", "#0f7981"),
                    breaks = parts) +
  scale_x_continuous(n.breaks = 4) +
  labs(x = "Mean squared error", y = NULL, fill = NULL)
```

{{% lectures/then %}}
Why the score splits in two, and a bias that pays
{{% /lectures/then %}}
{{% /lectures/code %}}

## A clean bell, then a few wild values

On the lopsided pile the recipes aim at different places. To compare their
steadiness alone, take a shape that looks the same on both sides. Then all three
aim at the same centre.

This part is simulated. We draw 20 values from a
[bell curve](/lectures/statistics/distributions/), 20,000 times, and measure each
recipe's variance. Count the mean's as 1.

On the clean bell the median's variance is 1.46 and
the trimmed mean's 1.06. The mean wins. What does
the difference cost?

{{% lectures/walkthrough id="3" %}}
How many more patients does the median need?
<!--slot-->

1.  With a value that has a standard deviation of 1, the mean of 20 patients has
    this variance.

    1 / 20 = 0.050

2.  The median of 20 patients has a larger one.

    1.46 / 20 =
    0.073

3.  A variance shrinks in step with the number of patients. So multiply the
    patients by the same factor.

    1.46 × 20 =
    29

{{% lectures/result %}}

On a clean bell, about 29 patients judged by
their median are as steady as 20 judged by their mean. That is nearly half as
many again to find and follow.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

A recipe that gets the most out of every value is called **efficient**. On a
clean bell, no recipe without bias beats the mean.

{{% lectures/deeper %}}
How steady can a recipe be?
<!--slot-->

**The median of a large sample.** Let \(m\) be the true median, \(f\) the
density and \(F\) the [cumulative
distribution](/lectures/statistics/distributions/). The sample median lies below
\(m + d\) when more than half of the values do. The number that do is binomial,
with chance <span class="lc-nowrap">\(F(m + d) \approx \tfrac12 + f(m)\,d\).</span> For large \(n\) it is
nearly normal, with mean \(n(\tfrac12 + f(m)\,d)\) and variance close to
<span class="lc-nowrap">\(n/4\).</span> So the chance that it passes \(n/2\) is about

$$\Phi\big(2 f(m) \sqrt{n}\, d\big)$$

where \(\Phi\) is the area of the standard bell to the left. That is the curve
of a normal variable with mean 0 and this variance:

$$\text{Var}(\text{median}) \approx \frac{1}{4\,n\,f(m)^2}$$

For a normal curve with standard deviation <span class="lc-nowrap">\(\sigma\),</span> \(f(m)\) is
<span class="lc-nowrap">\(1/(\sigma\sqrt{2\pi})\),</span> so the variance is <span class="lc-nowrap">\(\pi\sigma^2/(2n)\).</span> Against the
mean's <span class="lc-nowrap">\(\sigma^2/n\),</span> the ratio is <span class="lc-nowrap">\(\pi/2\).</span>

At 20 values the ratio is still below <span class="lc-nowrap">\(\pi/2\).</span> With 401 a simulation gives
1.58. On the reaction times the formula needs the height of the
density at the median, which we estimated by smoothing. With 200 answers it
gives a variance of 0.0016, and a simulation
0.0016.

**The floor.** For an unbiased estimator of \(\theta\) from \(n\) independent
values, under smoothness conditions,

$$\text{Var}(T) \ge \frac{1}{n\,I(\theta)}$$

This is the **Cramér-Rao bound**. \(I(\theta)\) is the **Fisher information** in
one value, the average of the squared slope of the log density as \(\theta\)
moves. For the centre of a bell, <span class="lc-nowrap">\(I = 1/\sigma^2\),</span> so the floor is
\(\sigma^2/n\) and the mean sits on it. Biased estimators are not bound by it.
[The next chapter](/lectures/statistics/likelihood/) meets this information
again.

On the bell with wild values the floor is far below what the mean reaches. In
large samples no unbiased recipe can have less than 1.25 on the
scale of this chapter's comparison, where the mean has
3.4.

{{% lectures/code %}}

``` r
set.seed(46)
big <- 401 * var(replicate(20000, median(rnorm(401))))
c(simulated = big, theory = pi / 2)
```

    simulated    theory 
     1.584460  1.570796 

``` r
# the reaction times, with 200 answers a sample
dens <- density(rt, bw = "SJ")
height <- approx(dens$x, dens$y, median(rt))$y
set.seed(47)
seen <- var(replicate(20000,
  median(sample(rt, 200, replace = TRUE))))
c(simulated = seen, theory = 1 / (4 * 200 * height^2))
```

      simulated      theory 
    0.001600482 0.001575661 

``` r
f <- function(x) 0.9 * dnorm(x) + 0.1 * dnorm(x, sd = 5)
slope <- function(x) {
  -x * (0.9 * dnorm(x) + 0.1 * dnorm(x, sd = 5) / 25)
}
info <- integrate(function(x) slope(x)^2 / f(x), -60, 60)$value
1 / info # floor for n times the variance, large samples
```

    [1] 1.252853

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Real data are seldom so tidy. Now let 1 value in 10 come from a bell five times
as wide, standing for a sneeze, a phone call or a slip in typing. Wild values
fall on both sides, so the centre stays where it was.

<figure id="fig-wild">
<img src="figures/fig-wild-1.svg" alt="Dot chart with three rows. On a clean bell the scatter is 1.0 for the mean, 1.1 for the trimmed mean and 1.5 for the median. With wild values it is 3.4 for the mean, 1.5 for the trimmed mean and 1.7 for the median." loading="lazy">
<figcaption>Figure 4: Simulated samples of 20: scatter of each recipe, where 1 is the mean on a clean bell. Wild values hurt the mean most.</figcaption>
</figure>

The mean, best a moment ago, is now far the worst in <a href="#fig-wild" class="quarto-xref">Figure 4</a>.

{{% lectures/keynumber %}}
3.4×
<!--slot-->

is how much the mean's variance grows when 1 value in 10 is wild. The trimmed
mean's goes to 1.5 and the median's to
1.7, on the same scale.

{{% /lectures/keynumber %}}

A recipe that still does well when the assumptions are a little wrong is
**robust**. One rough measure is the **breakdown point**: the share of spoilt
values that can drag the result as far as they like. For the mean, one value is
enough. The 10% trimmed mean holds until more than one value in ten is spoilt,
and the median until half are.

Do not carry this straight back to the reaction times. Their long tail is all on
one side, and robustness cannot tell you which target you wanted.

{{% lectures/deeper %}}
Huber's compromise, and how hard one value can pull
<!--slot-->

The mean makes the sum of squared distances \((x_i - t)^2\) as small as it can,
the median the sum of plain distances <span class="lc-nowrap">\(|x_i - t|\).</span> Huber proposed to square
the small distances and to count the large ones only in proportion.[^3] With
<span class="lc-nowrap">\(u = (x_i - t)/s\),</span> where \(s\) measures the spread robustly, each value costs

$$\rho(u) = \tfrac12 u^2 \quad \text{if } |u| \le k$$

$$\rho(u) = k|u| - \tfrac12 k^2 \quad \text{if } |u| > k$$

A very large \(k\) gives the mean, a \(k\) near 0 the median. `huber()` in the R
package MASS takes \(k = 1.5\) and the median absolute deviation for <span class="lc-nowrap">\(s\).</span>

On the scale of the comparison above it scores
1.04 on the clean bell, so it costs little there, and
1.48 with wild values, as good as any of the three.

The **influence** of a value is how far it can move the result. Make up 19 tidy
values, add a twentieth, and slide it from far left to far right.

<figure id="fig-influence">
<img src="figures/fig-influence-1.svg" alt="Four panels. For the mean the line climbs straight without limit. For the median it makes a small step and stays flat. For the trimmed mean and for Huber's estimator it climbs near the middle and then goes flat." loading="lazy">
<figcaption>Figure 5: 19 made-up values and one that moves. How far it shifts each result, times 20, the number of values. Only the mean has no limit.</figcaption>
</figure>
{{% lectures/code %}}

``` r
MASS::huber(rt)$mu
```

    [1] 1.042887

``` r
huber_of <- function(x) MASS::huber(x)$mu
set.seed(48)
huber_v <- sapply(list(clean = bell, wild = wild), function(s) {
  20 * var(replicate(20000, huber_of(s(20))))
})
round(huber_v, 2)
```

    clean  wild 
     1.04  1.48 

``` r
tidy <- qnorm((1:19 - 0.5) / 19)
z <- seq(-6, 6, 0.1)
recipes <- list(Mean = mean, Median = median,
  "Trimmed" = function(x) mean(x, trim = 0.1),
  Huber = huber_of)
pull <- do.call(rbind, lapply(names(recipes), function(r) {
  f <- recipes[[r]]
  moved <- sapply(z, function(v) f(c(tidy, v)) - f(tidy))
  data.frame(recipe = r, z = z, moved = 20 * moved)
}))
pull$recipe <- factor(pull$recipe, names(recipes))
ggplot(pull, aes(z, moved)) +
  geom_line(colour = "#0f7981", linewidth = 0.9) +
  facet_wrap(~recipe, ncol = 2) +
  labs(x = "The added value", y = "Pull on the result")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
bell <- function(n) rnorm(n)
# 1 value in 10 from a bell five times as wide
wild <- function(n) {
  rnorm(n, sd = ifelse(runif(n) < 0.1, 5, 1))
}
spread <- function(shape) {
  20 * apply(replicate(20000, three(shape(20))), 1, var)
}
set.seed(43)
clean_v <- spread(bell)
wild_v <- spread(wild)
round(rbind(clean_v, wild_v), 2)
```

            mean median trimmed
    clean_v 1.01   1.46    1.06
    wild_v  3.38   1.73    1.50

{{% lectures/then %}}
How steady can a recipe be?
{{% /lectures/then %}}

``` r
worlds <- c("Clean bell", "1 in 10 wild")
names3 <- c("Mean", "Median", "Trimmed mean")
dots <- data.frame(
  recipe = factor(rep(names3, 2), rev(names3)),
  world = factor(rep(worlds, each = 3), worlds),
  v = c(clean_v, wild_v))
ggplot(dots, aes(v, recipe, colour = world, shape = world)) +
  geom_line(aes(group = recipe), colour = "#dadbdb",
            linewidth = 2) +
  geom_point(size = 3.5) +
  geom_text(aes(label = num(v, 1)), vjust = -0.9,
            show.legend = FALSE) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_x_continuous(limits = c(0.5, 3.8)) +
  labs(x = "Scatter (variance, compared)", y = NULL,
       colour = NULL, shape = NULL)
```

{{% lectures/then %}}
Huber's compromise, and how hard one value can pull
{{% /lectures/then %}}
{{% /lectures/code %}}

## Does more data help?

Now give the recipes more and more answers. Add a silly one for comparison: the
mean of the first ten answers, whatever else arrives. We let 40 imagined studies
grow from 10 answers to 5,000, drawing from the real times.

<figure id="fig-more">
<img src="figures/fig-more-1.svg" alt="Three panels of thin lines against the number of answers. The mean of all answers narrows like a funnel onto the solid line at 1.135. The mean of the first ten stays as wide as it began. The median narrows onto a lower dashed line at 0.953." loading="lazy">
<figcaption>Figure 6: 40 studies drawn by computer from the real times. The solid line is the mean time, the dashed one the median time.</figcaption>
</figure>

In the top panel of <a href="#fig-more" class="quarto-xref">Figure 6</a> the studies close in on the mean time like a
funnel. With 5,000 answers all 40 lie between 1.12 and
1.15 seconds. A recipe is **consistent** for a target if,
as the data grow, the chance of missing it by more than any margin you name
goes to zero.

The mean of the first ten never gets there, though you collect all year. Its
average is right, so it has no bias. It just does not listen: unbiased, and not
consistent.

The median narrows too, onto 0.953 seconds. It is
consistent for the median time. As a guess at the mean time, it grows more and
more sure of the wrong number.

The other combination exists too. The variance divided by the number of values
is biased and consistent.

{{% lectures/deeper %}}
Why divide by one less, and should we?
<!--slot-->

[Meet the Patients](/lectures/biostatistics/intro/) showed by simulation that
dividing the squared distances by \(n\) guesses the variance too low. Here is
why. Take independent values with mean \(\mu\) and variance <span class="lc-nowrap">\(\sigma^2\),</span> and
call the sum of squared distances <span class="lc-nowrap">\(S\):</span>

$$S = \sum (x_i - \bar{x})^2$$

For any sample, this is the same as

$$S = \sum (x_i - \mu)^2 - n(\bar{x} - \mu)^2$$

On average, the first sum on the right is <span class="lc-nowrap">\(n\sigma^2\).</span> The average of
\((\bar{x} - \mu)^2\) is the variance of the mean, <span class="lc-nowrap">\(\sigma^2/n\),</span> since
[variances of independent values add](/lectures/statistics/probability/). So

$$E(S) = n\sigma^2 - \sigma^2 = (n-1)\,\sigma^2$$

Dividing by \(n - 1\) gives <span class="lc-nowrap">\(s^2\),</span> which is unbiased. Its square root <span class="lc-nowrap">\(s\),</span>
the standard deviation, is still biased: a square root bends, and the average of
the roots falls below the root of the average. We check with samples of five
cholesterol values from our [heart patients](/lectures/biostatistics/intro/),
drawn with replacement.

The truth is 2,678. Dividing by 5 averages 2,148,
dividing by 4 2,685, as near as this many draws come. The
standard deviation averages 46.9 against
51.7.

**Unbiased is not the same as best.** For normal values, the sum of squares
divided by \(d\) has this mean squared error, in units of <span class="lc-nowrap">\(\sigma^4\):</span>

$$\frac{2(n-1)}{d^2} + \left(\frac{n-1}{d} - 1\right)^2$$

It is smallest at <span class="lc-nowrap">\(d = n + 1\).</span>

With <span class="lc-nowrap">\(n = 5\),</span> dividing by 4, 5 and 6 scores 0.50,
0.36 and 0.33, and a simulation agrees. So
dividing by 6 is biased and has the smallest score. We keep \(n - 1\) because
many later formulas are built on it. Both \(n\) and \(n - 1\) give consistent
recipes, since the gap between them fades.

**Score and consistency.** If the mean squared error goes to zero, the estimator
is consistent, since \(P(|T - \theta| > \varepsilon) \le
\text{MSE}/\varepsilon^2\) (Chebyshev).

{{% lectures/code %}}

``` r
chol <- read.csv("../../data/heart.csv")$chol
truth <- mean((chol - mean(chol))^2) # of these 303 values
set.seed(44)
squares <- replicate(200000, {
  x <- sample(chol, 5, replace = TRUE)
  sum((x - mean(x))^2)
})
guess <- c(by_n = mean(squares / 5),
           by_n_1 = mean(squares / 4))
round(c(guess, truth = truth))
```

      by_n by_n_1  truth 
      2148   2685   2678 

``` r
root <- c(mean_s = mean(sqrt(squares / 4)), true = sqrt(truth))
round(root, 1)
```

    mean_s   true 
      46.9   51.7 

``` r
set.seed(50)
z <- replicate(200000, {
  x <- rnorm(5)
  sum((x - mean(x))^2)
})
d <- c(4, 5, 6)
rbind(divide_by = d,
  simulated = sapply(d, function(k) mean((z / k - 1)^2)),
  formula = 8 / d^2 + (4 / d - 1)^2)
```

                  [,1]      [,2]      [,3]
    divide_by 4.000000 5.0000000 6.0000000
    simulated 0.499992 0.3597738 0.3330228
    formula   0.500000 0.3600000 0.3333333

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(49)
sizes <- c(10, 20, 50, 100, 200, 500, 1000, 2000, 5000)
one_study <- function(i) {
  x <- sample(rt, 5000, replace = TRUE)
  data.frame(study = i, n = sizes,
    all = sapply(sizes, function(n) mean(x[1:n])),
    ten = mean(x[1:10]),
    mid = sapply(sizes, function(n) median(x[1:n])))
}
studies <- do.call(rbind, lapply(1:40, one_study))
last <- studies[studies$n == 5000, ]
round(sapply(last[c("all", "ten", "mid")], range), 3)
```

           all   ten   mid
    [1,] 1.118 0.886 0.937
    [2,] 1.150 1.431 0.969

``` r
panels <- c("Mean of all answers", "Mean of the first ten",
            "Median of all answers")
long <- data.frame(studies[c("study", "n")],
  panel = factor(rep(panels, each = nrow(studies)), panels),
  value = c(studies$all, studies$ten, studies$mid))
middle <- data.frame(panel = factor(panels[3], panels),
                     at = centre[["median"]])
ggplot(long, aes(n, value)) +
  geom_line(aes(group = study), colour = "#0f7981",
            alpha = 0.35) +
  geom_hline(yintercept = centre[["mean"]]) +
  geom_hline(data = middle, aes(yintercept = at),
             linetype = "dashed", linewidth = 0.8) +
  facet_wrap(~panel, ncol = 1) +
  scale_x_log10(breaks = c(10, 100, 1000, 5000),
                labels = c("10", "100", "1,000", "5,000")) +
  coord_cartesian(ylim = c(0.7, 1.7)) +
  labs(x = "Answers in the study", y = "Seconds")
```

{{% lectures/then %}}
Why divide by one less, and should we?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What to tell the doctor

{{% lectures/table %}}
<div class="table-scroll">

| You want to know | Use | Watch out |
|------------------------|------------------------|------------------------|
| A total: time, cost, doses | Mean | One huge value moves it far |
| What a usual case is like | Median | It does not give a total back |
| The centre of a symmetric pile with wild values | Trimmed mean | Say how much you trim |
| The centre of a clean bell | Mean | Look whether it is one |

</div>
<!--slot-->
Which recipe for which question.
{{% /lectures/table %}}

For booking the room, answer with the mean, 1.135
seconds a decision. For the volunteer, the median,
0.953. "Best" belongs to a recipe, for a target, on a
certain shape of data, with a certain amount of it.

Two cautions. Decide before looking whether you will trim and what you will
leave out. Trying several cuts and keeping the number you like is a different
recipe, and no score above describes it. The choice matters: Ratcliff found the
mean and standard deviation much more affected by stray values and cut-offs than
robust measures are,[^4] and Whelan warns that comparing means alone can
miss real differences.[^5]

And an odd value is a question, to be looked at before anything is done with it.
All times in our file lie between 0.2 and 5
seconds, which suggests that somebody set limits before it reached us. Its
description does not say.

These answers return in
[Words are a sample too](/lectures/psychological-statistics/glmer/#words-are-a-sample-too),
and skewed groups are compared in
[When the Bell Curve Breaks](/lectures/biostatistics/nonpar-meandiff/).

Somebody handed us these three recipes. Where do good ones come from? The next chapter,
[Which World Fits?](/lectures/statistics/likelihood/), starts to answer.

[^1]: `words.csv`, the lexical decision part of the data set `fhch2010` of
    the R package `afex` (GPL);
    [download the file](/lectures/data/words.csv). The experiment: Freeman, E.,
    Heathcote, A., Chalmers, K., & Hockley, W. (2010). Item effects in
    recognition memory for words. *Journal of Memory and Language*, 62(1),
    1-18. <https://doi.org/10.1016/j.jml.2009.09.004>.

[^2]: James and Stein showed this in 1961. The result is reviewed, with examples,
    in: Efron, B., & Morris, C. (1975). Data analysis using Stein's estimator and
    its generalizations. *Journal of the American Statistical Association*,
    70(350), 311-319. <https://doi.org/10.1080/01621459.1975.10479864>.

[^3]: Huber, P. J. (1964). Robust estimation of a location parameter. *The
    Annals of Mathematical Statistics*, 35(1), 73-101.
    <https://doi.org/10.1214/aoms/1177703732>.

[^4]: Ratcliff, R. (1993). Methods for dealing with reaction time
    outliers. *Psychological Bulletin*, 114(3), 510-532.
    <https://doi.org/10.1037/0033-2909.114.3.510>.

[^5]: Whelan, R. (2008). Effective analysis of reaction time data. *The
    Psychological Record*, 58(3), 475-482.
    <https://doi.org/10.1007/BF03395630>.
