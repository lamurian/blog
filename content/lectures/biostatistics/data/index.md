---
title: What Counts as Unusual?
description: >-
  One patient has a cholesterol of 564. Saying how surprised to be means
  learning what chance does on its own: probability, distributions, the bell
  curve, and why averages behave better than people.
date: 2020-09-15T00:00:00.000Z
weight: 20
tags:
  - descriptive-statistics
  - r
  - probability-theory
math: true
aliases:
  - /lectures/biostat-ukrida/02-data/
  - /lectures/biostat-ukrida/02-data/slide/
  - /note/biostat-ukrida/02-data/
  - /note/biostat-ukrida/02-data/slide/
params:
  kind: lecture
---


The doctor still has your note in hand. "This woman with 564. Is that *unusual*,
or do we just see such a patient now and then?"

"Unusual" is a claim about chance. To judge it we need to know what chance does
when nothing special is going on.

## One of a kind is not enough

The quick answer: only one patient in 303 has a cholesterol of 564, so it is
rare. But how many other values are held by a single patient?

Of the 152 different values in the folder, 62
belong to exactly one patient. Being the only one is nothing special. With fine
enough measurements, everybody is the only one.

The better question is how often chance produces a value *at least this high*.
Counting gives one in 303 again, which only says that she is the highest. Somebody
has to be. For more we need a model of how values arise, and the model depends on
what kind of value we have.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
counts <- table(heart$chol)
length(counts)
```

    [1] 152

``` r
sum(counts == 1)
```

    [1] 62

{{% /lectures/code %}}

## What kind of number is this

Every column in the file is stored as a number, and `R` will average any of them
without complaint. Here is the kind of chest pain.

The average chest pain is 0.97, which means nothing. The
codes are names: 0 is no symptoms, 1 atypical angina, 2 pain that is not angina,
3 typical angina. Swap them and the patients stay the same while the average
changes. Counting each name, as `table()` does, makes sense.

Data come in a few kinds, and the kind decides which arithmetic makes sense.

<div class="table-scroll">

| Kind       | What the values are | In the folder            | What makes sense    |
|:-----------|:--------------------|:-------------------------|:--------------------|
| Nominal    | names               | `sex`, `cp`              | counts, proportions |
| Ordinal    | names with an order | `slope`                  | also the median     |
| Discrete   | counts              | `ca`                     | also the mean       |
| Continuous | measurements        | `chol`, `age`, `thalach` | also the mean       |

</div>

`slope` records whether part of the heart tracing goes down, stays flat or goes up
during exercise. The order is real, but "up minus flat" is not a quantity. A pain
score from 0 to 10 is the same: people average it anyway, and so assume that all
its steps are equal.

`ca` counts blood vessels seen on an X-ray, so it cannot be 1.5. Mind the trap:
five rows hold a 4, which means *missing*, and `R` would average it as a fourth
vessel. Cholesterol is continuous. It is written in whole
mg/dL, but nothing in the blood jumps from 240 to 241.

Numeric data split once more. A **ratio** scale has a true zero, so "twice as
much" means something: 400 mg/dL is twice 200. An **interval** scale has equal
steps but an arbitrary zero, like temperature in Celsius. All the measurements in
our folder are ratio scales. We can turn one into an interval scale by moving its
zero to the average:

After the move, 400 is apparently -3.3 times 200.
The ratio is nonsense; the difference of 200 has survived.

{{% lectures/code %}}

``` r
mean(heart$cp)
```

    [1] 0.9669967

``` r
table(heart$cp)
```

      0   1   2   3 
    143  50  87  23 

``` r
two <- c(200, 400)
two[2] / two[1]
```

    [1] 2

``` r
moved <- two - mean(heart$chol)
moved[2] / moved[1]
```

    [1] -3.323013

``` r
diff(moved)
```

    [1] 200

{{% /lectures/code %}}

## Chance is counting patients

Pick one patient's record from the folder at random, each equally likely. The
**probability** of an event is then the share of records in which it happens.
Take chest
pain brought on by the exercise test, the column `exang`:

The probability is 0.327. Now suppose somebody tells us
which kind of chest pain the patient reported at the start. Does the number stay
put?

It does not. Among patients classed as asymptomatic (code 0) it is
0.56, and among the rest
0.12. This is a
**conditional probability**, written <span class="lc-nowrap">\(P(A \mid B)\):</span> the probability of \(A\)
among the cases where \(B\) is true.

When knowing \(B\) changes nothing, the two events are **independent**, and the
probability that both happen is the product <span class="lc-nowrap">\(P(A)\,P(B)\).</span> In general it is
<span class="lc-nowrap">\(P(A)\,P(B \mid A)\).</span> Fasting blood sugar above 120 mg/dL (`fbs`) is a good
candidate for independence from exercise pain:

0.053 against
0.049: close. Real data
rarely match exactly, and judging when a gap is more than chance comes later.

The product rule also handles several draws. How likely is it that three
different patients all have cholesterol of 240 or more? After each high one is
taken, fewer remain.

If arithmetic is not to your taste, let the computer draw three patients a hundred
thousand times and count.

Both give about 0.13. Simulation is how we will check any
answer we are unsure of.

{{% lectures/code %}}

``` r
mean(heart$exang == 1)
```

    [1] 0.3267327

``` r
mean(heart$exang[heart$cp == 0])
```

    [1] 0.5594406

``` r
mean(heart$exang[heart$cp != 0])
```

    [1] 0.11875

``` r
sugar <- heart$fbs == 1
pain <- heart$exang == 1
mean(sugar & pain)
```

    [1] 0.05280528

``` r
mean(sugar) * mean(pain)
```

    [1] 0.04852465

``` r
n <- nrow(heart)
k <- sum(heart$chol >= 240)
k / n * (k - 1) / (n - 1) * (k - 2) / (n - 2)
```

    [1] 0.1325952

``` r
set.seed(1)
all_high <- replicate(100000,
  all(sample(heart$chol, 3) >= 240))
mean(all_high)
```

    [1] 0.13406

{{% /lectures/code %}}

## Small samples are wild

Draw patients one at a time, putting each
record back, and after every draw compute the share with exercise pain so far.

<figure id="fig-running">
<img src="figures/fig-running-1.svg" alt="A line that swings widely over the first few dozen draws, then settles closer and closer to a dashed horizontal line near 0.33." loading="lazy">
<figcaption>Figure 1: Share of drawn patients with chest pain on exercise, as more are drawn. The dashed line is the share in the folder. The horizontal axis is logarithmic.</figcaption>
</figure>

The line in <a href="#fig-running" class="quarto-xref">Figure 1</a> jumps about at first and then calms down. The typical
error of a share from \(n\) independent draws is <span class="lc-nowrap">\(\sqrt{p(1-p)/n}\).</span> It shrinks
with the *square root* of <span class="lc-nowrap">\(n\):</span> to make it ten times smaller we need a hundred
times as many patients.

{{% lectures/code %}}

``` r
library(ggplot2)
set.seed(3)
picked <- sample(heart$exang, 3000, replace = TRUE)
running <- data.frame(draws = 1:3000,
                      share = cumsum(picked) / 1:3000)
ggplot(running, aes(draws, share)) +
  geom_line() +
  geom_hline(yintercept = mean(heart$exang),
             linetype = "dashed") +
  scale_x_log10() +
  labs(x = "Patients drawn", y = "Share with pain")
```

{{% /lectures/code %}}

## Of ten patients, how many

"Of the next ten patients, how many will have chest pain on exercise?" Nobody
knows. But we can list every possible answer with its probability. A number
decided by chance is a **random variable**, and that list is its
**distribution**.

We need three assumptions. Each patient either has the pain or does not. Each has
the same probability, for which we borrow the folder's
0.327. And one patient's answer tells us nothing about
the next. Then the count follows the **binomial** distribution, which `R` computes
with `dbinom()`.

<figure id="fig-binom">
<img src="figures/fig-binom-1.svg" alt="Bar chart over 0 to 10 patients. The tallest bar is at 3, about 0.26, with 2 and 4 next. Bars beyond 7 are barely visible." loading="lazy">
<figcaption>Figure 2: Probability of each possible number of patients with chest pain on exercise among ten.</figcaption>
</figure>

The most likely answer is three, yet anything from one to five would be
unremarkable. Six or more happens about
7 times in 100 with nothing going on at
all. If the doctor sees six on a Tuesday and announces an epidemic, you have a
number to offer. Cholesterol is not a count, though, and needs another kind of
model.

{{% lectures/code %}}

``` r
p <- mean(heart$exang)
ten <- data.frame(patients = 0:10,
                  probability = dbinom(0:10, 10, p))
ggplot(ten, aes(patients, probability)) +
  geom_col() +
  scale_x_continuous(breaks = 0:10) +
  labs(x = "Patients with pain, out of ten", y = "Probability")
```

``` r
sum(dbinom(6:10, size = 10, prob = p))
```

    [1] 0.07000236

{{% /lectures/code %}}

## A curve for measurements

A measurement can take any value in a range, so the probability of one exact
value is zero. Its model is a curve that shows **density**, and probability is the
*area* under a stretch of curve.

Many measurements on people pile up in the middle and thin out evenly on both
sides. The usual model is the **normal** curve, the bell. Two numbers fix it: the
mean says where it stands, the standard deviation how wide it is. About 68% of
its area lies within one standard deviation of the mean, 95% within two and 99.7%
within three. Do our patients oblige?

Close, but not the same. More patients huddle within one standard deviation than
the curve allows, and more stray beyond three. So look.

{{% lectures/code %}}

``` r
m <- mean(heart$chol)
s <- sd(heart$chol)
sapply(1:3, function(k) mean(abs(heart$chol - m) < k * s))
```

    [1] 0.7293729 0.9636964 0.9867987

``` r
pnorm(1:3) - pnorm(-(1:3))
```

    [1] 0.6826895 0.9544997 0.9973002

{{% /lectures/code %}}

## Does cholesterol follow it

Draw the histogram with the fitted bell on top. For comparison we add a second
candidate with a longer right tail: the **log-normal**, which says that the
*logarithm* of cholesterol is normal.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Histogram of cholesterol with two bell-shaped curves. The dashed curve peaks a little left of and above the solid one and follows the bars better. Far to the right, past 400, both curves are almost flat, and one small bar stands at 564." loading="lazy">
<figcaption>Figure 3: Cholesterol of 303 patients with two fitted curves: normal (solid) and log-normal (dashed).</figcaption>
</figure>

A histogram is a poor judge of tails. A **Q-Q plot** is better: it plots each of
our values, in order, against the value a normal curve would put in that
position. Normal data follow a straight line.

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Two panels of points with a straight reference line. In the panel for cholesterol the points at the upper right bend above the line, one far above. In the panel for the logarithm the points follow the line much more closely, with small departures at both ends and the highest point still above." loading="lazy">
<figcaption>Figure 4: Normal Q-Q plots of cholesterol and of its logarithm.</figcaption>
</figure>

On the left of <a href="#fig-qq" class="quarto-xref">Figure 4</a> the upper end bends away from the line. After taking
logarithms the points follow it much better. The ends still wander a little, and
one familiar point stays well above.

The **Shapiro-Wilk test** puts a number on that straightness. It starts from a
claim to be tested, the **null hypothesis**: the values are independent draws from
a normal distribution. Its **p-value** is the probability of data at least this
far from the claim, *if the claim is true*.

For cholesterol the p-value is far below 0.001, so we **reject** the claim.
For the logarithm it is 0.12,
and we fail to reject. That does not prove the log-normal right. It says these
patients give no clear reason to doubt it.

(One patient appears twice in the file, against the independence assumption.
Dropping the copy changes none of the conclusions here.)

{{% lectures/code %}}

``` r
mlog <- mean(log(heart$chol))
slog <- sd(log(heart$chol))
x <- 100:580
curves <- rbind(
  data.frame(x, density = dnorm(x, m, s), curve = "normal"),
  data.frame(x, density = dlnorm(x, mlog, slog),
             curve = "log-normal"))
ggplot(heart, aes(chol)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 15,
                 fill = "grey80") +
  geom_line(aes(x, density, linetype = curve, colour = curve),
            data = curves, linewidth = 0.8) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  labs(x = "Cholesterol (mg/dL)", y = "Density",
       colour = NULL, linetype = NULL)
```

``` r
both <- rbind(
  data.frame(value = heart$chol, scale = "cholesterol"),
  data.frame(value = log(heart$chol), scale = "logarithm"))
ggplot(both, aes(sample = value)) +
  stat_qq() +
  stat_qq_line() +
  facet_wrap(~scale, scales = "free_y") +
  labs(x = "Normal curve", y = "Our patients")
```

``` r
shapiro.test(heart$chol)$p.value
```

    [1] 5.364848e-09

``` r
shapiro.test(log(heart$chol))$p.value
```

    [1] 0.1197786

{{% /lectures/code %}}

## Testing the fit where it matters

A **goodness-of-fit** test asks whether data agree with a claimed distribution. We
care about the far right, so test the claim there. A normal curve puts
0.13% of patients more than three standard deviations
above the mean. Each patient is either beyond that line or not, which makes this
a job for the **binomial test**.

We expected 0.4 patients out there and found 4.
The p-value is 0.0008, and the 95%
confidence interval, the range of shares that fit what we saw, puts
the true share between 0.4% and
3.3%, well above the claimed
0.13%. We drew the line from the same
patients, and chose to look there after seeing them, so read the p-value as a
guide rather than an exact figure.

The **Kolmogorov-Smirnov test** compares the whole curve. It finds the largest gap
between the share of patients below a value and the share the curve predicts.

A p-value of 0.31, right after Shapiro-Wilk rejected the same
curve. The trouble is that this test assumes the mean and standard deviation were
fixed *before* seeing the data. We fitted them to the data, so the curve hugs the
patients more closely than it should, and the p-value comes out too large. (It
also dislikes tied values, hence the warning we silenced.)

We can repair this by simulating folders that really are normal, fitting a curve
to each in the same way, and seeing how often the gap is as large as ours.

Only about
3% of truly normal
folders show a gap as large as ours. That is the honest p-value, and the normal
curve is in trouble again. The **Anderson-Darling test** is a relative that gives
more weight to the tails, where our problem lives.

One more warning about all of these. With thousands of patients they reject curves
that are good enough for any practical purpose. With twenty they can let through
curves that are badly wrong. Always look at the plot beside the p-value.

{{% lectures/code %}}

``` r
above <- sum(heart$chol > m + 3 * s)
c(observed = above, expected = n * pnorm(-3))
```

     observed  expected 
    4.0000000 0.4090191 

``` r
fit <- binom.test(above, n, p = pnorm(-3))
fit$p.value
```

    [1] 0.0008294428

``` r
c(fit$conf.int)
```

    [1] 0.003608315 0.033453846

``` r
ks <- suppressWarnings(ks.test(heart$chol, "pnorm", m, s))
ks$p.value
```

    [1] 0.3096507

``` r
gap <- function(x) {
  test <- ks.test(x, "pnorm", mean(x), sd(x))
  unname(test$statistic)
}
set.seed(1)
fake <- suppressWarnings(replicate(10000,
  gap(round(rnorm(n, m, s)))))
mean(fake >= suppressWarnings(gap(heart$chol)))
```

    [1] 0.033

{{% /lectures/code %}}

## How surprised should we be

Ask each curve how likely a patient is to have 564 or more.

She is 6.1 standard deviations above the mean. The normal
curve says one patient in
2,300,000,000.
The log-normal says one in
65,000.
Same patient, same folder, and the answers differ by a factor of
35,000.
The normal curve failed our checks, so its answer is the one to distrust.

There is one more correction. We did not pick this patient at random. We picked
her *because* she is the highest of 303. The fair question is how often a folder
of this size contains anyone so high.

Under the normal curve, almost never. Under the log-normal, about one folder in
220. That is unusual, but it is
the kind of unusual that happens.

The answer rests on the curve being right where we have hardly any patients: only
4 are above 400. A curve fitted to the middle of the crowd
is guessing out there. It also says nothing about *why*. A
value like hers deserves a second measurement before it deserves a theory.

{{% lectures/code %}}

``` r
(564 - m) / s
```

    [1] 6.13026

``` r
tail <- c(
  normal = pnorm(564, m, s, lower.tail = FALSE),
  lognormal = plnorm(564, mlog, slog, lower.tail = FALSE))
1 / tail
```

          normal    lognormal 
    2.279575e+09 6.518159e+04 

``` r
1 - (1 - tail)^n
```

          normal    lognormal 
    1.329195e-07 4.637800e-03 

{{% /lectures/code %}}

## Averages behave

Single patients are unruly. What about averages? Draw 1, 5 or 30 patients at
random, average their cholesterol, and repeat ten thousand times for each size.

<figure id="fig-clt">
<img src="figures/fig-clt-1.svg" alt="Three histograms stacked. Single patients are widely spread with a long right tail. Averages of five are narrower and still slightly skewed. Averages of thirty form a narrow symmetric bell near 246." loading="lazy">
<figcaption>Figure 5: Cholesterol of single patients, and averages of 5 and of 30 patients, each drawn 10,000 times from the folder.</figcaption>
</figure>

The skew and the lonely 564 are there at the top and have all but vanished at the
bottom. This is the **central limit theorem**: the average of many independent
draws from one distribution is close to normal when there are enough of them,
whatever the shape of the original, provided its variance is finite. The more
skewed the original, the more draws it takes.

The bell also has a known width, called the **standard error**: the standard
deviation of the single values divided by <span class="lc-nowrap">\(\sqrt{n}\).</span>

So about 95 averages of 30 patients in 100
fall within 19 mg/dL of 246. We cannot say
what the next patient's cholesterol will be, but we can say quite well where the
average of thirty more patients like these will land.

{{% lectures/code %}}

``` r
set.seed(1)
sizes <- c("1 patient", "average of 5", "average of 30")
many <- function(size) {
  replicate(10000,
    mean(sample(heart$chol, size, replace = TRUE)))
}
means <- data.frame(
  size = factor(rep(sizes, each = 10000), levels = sizes),
  mean = c(many(1), many(5), many(30)))
ggplot(means, aes(mean)) +
  geom_histogram(binwidth = 6) +
  facet_wrap(~size, ncol = 1, scales = "free_y") +
  labs(x = "Cholesterol (mg/dL)", y = "Draws")
```

``` r
sd(means$mean[means$size == "average of 30"])
```

    [1] 9.540851

``` r
s / sqrt(30)
```

    [1] 9.462957

{{% /lectures/code %}}

## What we tell the doctor

> She is far above the rest and very rare under the curve that fits better. Just
> how rare, our patients cannot pin down. Measure her again. Averages over groups
> are another matter, and those we can predict.

The doctor seems satisfied, which is suspicious, and has the next thing ready. "So here is what I think. High cholesterol is why these people get
chest pain when they exercise."

Averages are predictable even when patients are not. That gives us a way to test
a claim about groups. Can we show it? First we have to turn it into
[a fair question](/lectures/biostatistics/hypothesis/).

## How long until the first

The doctor's question is answered. The rest collects other shapes of chance.

A student wants to examine one patient with exercise pain. How many patients must
they see? Keep the binomial assumptions, but now count the wait. This is the
**geometric** distribution.

On average the student sees 3.1 patients, counting the one they
wanted. The second line is the chance of 0, 1, 2 and 3 patients *without* pain
before the first with it, because that is what `dgeom()` counts. Still, there is a
14% chance that the first five patients all disappoint.

{{% lectures/code %}}

``` r
1 / p
```

    [1] 3.060606

``` r
dgeom(0:3, prob = p)
```

    [1] 0.32673267 0.21997843 0.14810429 0.09971378

``` r
(1 - p)^5
```

    [1] 0.1383368

{{% /lectures/code %}}

## How many walk in this hour

The folder has no arrival times, so here we suppose: walk-in patients arrive at an
average of 4 an hour, independently of one another, at a steady rate. The number
in one hour then follows the **Poisson** distribution.

An hour with nobody has probability 0.018. Eight or more
arrivals has 0.051, about one hour in
20, with nothing unusual happening.
Booked appointments would break the assumption of independent arrivals.

If exactly one patient came between nine and ten, at which minute? Under the same
assumptions no minute is favoured. That is the **uniform** distribution: every
value in a range equally likely. It is also what a computer draws from when it
randomises patients to groups.

{{% lectures/code %}}

``` r
dpois(0, lambda = 4)
```

    [1] 0.01831564

``` r
ppois(7, lambda = 4, lower.tail = FALSE)
```

    [1] 0.05113362

{{% /lectures/code %}}

## How long until the next one

Now turn the question round: how long until the next patient walks in? Waiting
time in this setting follows the **exponential** distribution. The wait for the
third patient, three exponential waits end to end, follows the **gamma**.

<figure id="fig-wait">
<img src="figures/fig-wait-1.svg" alt="Two curves over 0 to 90 minutes. The curve for the next patient starts high and falls steadily. The curve for the third patient starts at zero, peaks around 30 minutes and then falls." loading="lazy">
<figcaption>Figure 6: Waiting times at 4 arrivals an hour: for the next patient (exponential) and for the third (gamma).</figcaption>
</figure>

The curves in <a href="#fig-wait" class="quarto-xref">Figure 6</a> show density again.

The chance of waiting more than half an hour for the next patient is
0.135. The last two lines agree at
0.238, and they should: "the third patient takes over an hour"
and "at most two arrive in that hour" are the same event.

{{% lectures/code %}}

``` r
rate <- 4 / 60 # arrivals a minute
minutes <- 0:90
waits <- rbind(
  data.frame(minutes, wait = "next patient",
             density = dexp(minutes, rate)),
  data.frame(minutes, wait = "third patient",
             density = dgamma(minutes, 3, rate)))
ggplot(waits, aes(minutes, density, colour = wait,
                  linetype = wait)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Minutes", y = "Density", colour = NULL,
       linetype = NULL)
```

``` r
pexp(30, rate, lower.tail = FALSE)
```

    [1] 0.1353353

``` r
pgamma(60, shape = 3, rate = rate, lower.tail = FALSE)
```

    [1] 0.2381033

``` r
ppois(2, lambda = 4)
```

    [1] 0.2381033

{{% /lectures/code %}}

## Squares of bells

One last distribution, for the chapters to come. Square \(k\) independent values
from the standard normal curve (mean 0, standard deviation 1) and add them up.
The total follows the **chi-squared** distribution with \(k\)
**degrees of freedom**.

The mean is close to 3, the variance close to 6, and about 5% of totals lie
beyond the point that `qchisq()` gives. Tests of counted data add up squared, scaled
gaps in much this way.

{{% lectures/code %}}

``` r
set.seed(1)
z <- matrix(rnorm(3 * 10000), ncol = 3)
total <- rowSums(z^2)
c(mean = mean(total), variance = var(total))
```

        mean variance 
    3.021785 5.868483 

``` r
mean(total > qchisq(0.95, df = 3))
```

    [1] 0.0491

{{% /lectures/code %}}

## The distributions in one place

In `R`, prefix the name with `d` for probability or density, `p` for cumulative
probability, `q` for its reverse, and `r` for random draws.

<div class="table-scroll">

| Name | Probability or density | Mean | Variance | R |
|:--------------|:--------------|:--------------|:--------------|:--------------|
| Binomial | \(\binom{n}{x} p^x (1-p)^{n-x}\) | \(np\) | \(np(1-p)\) | `binom` |
| Geometric (trials) | \(p(1-p)^{x-1}\) | \(\frac{1}{p}\) | \(\frac{1-p}{p^2}\) | `geom` |
| Poisson | \(\frac{e^{-\lambda}\lambda^x}{x!}\) | \(\lambda\) | \(\lambda\) | `pois` |
| Uniform | \(\frac{1}{b-a}\) | \(\frac{a+b}{2}\) | \(\frac{(b-a)^2}{12}\) | `unif` |
| Exponential | \(\lambda e^{-\lambda x}\) | \(\frac{1}{\lambda}\) | \(\frac{1}{\lambda^2}\) | `exp` |
| Gamma | \(\frac{\beta^\alpha x^{\alpha-1} e^{-\beta x}}{\Gamma(\alpha)}\) | \(\frac{\alpha}{\beta}\) | \(\frac{\alpha}{\beta^2}\) | `gamma` |
| Normal | \(\frac{1}{\sigma\sqrt{2\pi}} e^{-\frac{(x-\mu)^2}{2\sigma^2}}\) | \(\mu\) | \(\sigma^2\) | `norm` |
| Chi-squared | gamma with <span class="lc-nowrap">\(\alpha = \frac{k}{2}\),</span> \(\beta = \frac{1}{2}\) | \(k\) | \(2k\) | `chisq` |

</div>

`dgeom()` counts the failures before the first success, one fewer than the trials
in the table.
