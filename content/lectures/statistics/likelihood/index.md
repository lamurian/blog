---
title: Which World Fits?
description: >-
  Six of ten patients had chest pain during an exercise test. Asking how often
  each possible world would hand us those six gives the likelihood, which picks
  the best explanation, says how sure we may be, and still works when no simple
  sum does.
date: 2020-11-28T00:00:00.000Z
weight: 50
tags:
  - probability-theory
  - uncertainty
  - r
math: true
params:
  kind: lecture
---


The doctor has drawn ten records from the folder of heart patients. Six of the
ten had chest pain during the exercise test, in which the patient works hard
while the heart is watched.

"Six in ten," says the doctor. "So that is the share among patients like these."

**The statistician**, down from upstairs for coffee, looks over the doctor's
shoulder. "Could be. Or the share is three in ten, and you met an unusual
handful. Or nine in ten. Ten patients cannot say which. They can say which of
those stories they would find least strange."

The folder holds 302 real patients of the Cleveland Clinic, from the
1980s (a record that sits there twice is counted once). The ten are picked
for the story: the computer drew ten by lot with seed 1, then 2, and so on (a
seed fixes which random numbers come out), and we kept the first draw with six.

Call each possible share a **world**: a way things might be, in which that share
of all such patients get pain on exercise. In every world each patient has the
same chance of it, independently of the others.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
for (seed in 1:1000) {
  set.seed(seed)
  ten <- heart$exang[sample(nrow(heart), 10)] # 1: had pain
  if (sum(ten) == 6) break
}
seed
```

    [1] 69

``` r
ten
```

     [1] 1 0 0 1 0 1 1 0 1 1

{{% /lectures/code %}}

## How probable is your world?

"Then how probable is the world of six in ten?" asks the doctor.

The ten cannot say. Suppose (we invent this) that there are two kinds of clinic,
where 3 and where 6 patients in 10 get pain, and yours could be either.

The first kind hands you six in ten 4 times in 100, the
second 25 times. If the two kinds are equally common, your
six comes from the second kind with probability 87%. If only
one clinic in a hundred is of the second kind, that falls to 6%. How
probable a world is depends on what was known before the patients walked in,
which is the road taken in
[What We Believed Before](/lectures/statistics/bayes/).

{{% lectures/code %}}

``` r
chance <- dbinom(6, 10, c(0.3, 0.6)) # six of ten in each kind
chance
```

    [1] 0.03675691 0.25082266

``` r
# how often the second kind is behind a six
equal <- chance[2] / sum(chance)
rare <- 0.01 * chance[2] / sum(c(0.99, 0.01) * chance)
c(equal = equal, rare = rare)
```

         equal       rare 
    0.87218525 0.06448287 

{{% /lectures/code %}}

## Turn the question round

The patients cannot say how probable a world is. Each world can say how probable
*they* are. So let each hand us ten patients, again and again.

<figure id="fig-deal">
<img src="figures/fig-deal-1.svg" alt="Three bar charts, one for each world, of the number of patients with pain among ten. In the world of 3 in 10 the bars peak at 3 and the bar at 6 is small, 4 in 100. In the world of 6 in 10 they peak at 6, which is 25 in 100. In the world of 9 in 10 they peak at 9 and the bar at 6 is barely visible, 1 in 100." loading="lazy">
<figcaption>Figure 1: Simulated: three worlds, 10,000 groups of ten from each. Brown: six with pain.</figcaption>
</figure>

In <a href="#fig-deal" class="quarto-xref">Figure 1</a>, six of ten is a rarity in the world of 3 in 10, an everyday thing
in the world of 6 in 10, and rarer still in the world of 9 in 10.

The binomial formula of
[What Counts as Unusual?](/lectures/biostatistics/data/) gives the chance of six
in ten for any share.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="A smooth curve over worlds from 0 to 100 percent. It rises from nothing, peaks at 60 percent at a height of about 25 percent, and falls back to nothing. Dots at every tenth: the one at 30 percent is low, at 60 percent on the top, at 90 percent very low." loading="lazy">
<figcaption>Figure 2: The likelihood: the chance of six in ten, world by world.</figcaption>
</figure>

The curve in <a href="#fig-curve" class="quarto-xref">Figure 2</a> is the **likelihood**: for each world, the chance that
it would give the data we saw. The data stay fixed and the world varies. So it
does not give the probabilities of the worlds. The area under it is
0.09, not 1, and means nothing. R. A. Fisher, who gave the
likelihood its name, warned in 1922 that it is no loose synonym for
probability.[^1] What has a meaning is one height against another: the
world of 6 in 10 gives our ten 6.8 times the chance that the world
of 3 in 10 gives them.[^2]

{{% lectures/takeaway %}}

A likelihood says how well each world explains the data. It does not say how
probable the world is.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
library(ggplot2)
worlds <- c(0.3, 0.6, 0.9)
names_w <- paste("World:", 10 * worlds, "in 10 get pain")
set.seed(1)
dealt <- do.call(rbind, lapply(1:3, function(i) {
  pain <- rbinom(10000, 10, worlds[i])
  data.frame(pain = 0:10, world = names_w[i],
             in100 = tabulate(pain + 1, 11) / 100)
}))
six <- dealt[dealt$pain == 6, ]
ggplot(dealt, aes(pain, in100)) +
  geom_col() +
  geom_col(data = six, fill = "#8a4b00") +
  geom_text(data = six, vjust = -0.4, colour = "#8a4b00",
            aes(y = pmax(in100, 29),
                label = paste("six:", round(in100), "in 100"))) +
  facet_wrap(~world, ncol = 1) +
  scale_x_continuous(breaks = 0:10) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3))) +
  labs(x = "Patients with pain, out of ten", y = "Groups in 100")
```

``` r
curve6 <- data.frame(p = seq(0, 1, 0.005))
curve6$chance <- dbinom(6, 10, curve6$p)
few <- data.frame(p = (1:9) / 10)
few$chance <- dbinom(6, 10, few$p)
few$dealt <- (1:9) %in% c(3, 6, 9)
percent <- function(x) paste0(round(100 * x), "%")
ggplot(curve6, aes(p, chance)) +
  geom_segment(data = few, aes(xend = p, yend = 0),
               colour = "#b4b7ba") +
  geom_line(linewidth = 1, colour = "#0f7981") +
  geom_point(data = few, aes(colour = dealt), size = 3) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_x_continuous(breaks = seq(0, 1, 0.2), labels = percent) +
  scale_y_continuous(labels = percent) +
  labs(x = "World: share who get pain",
       y = "Chance of six in ten")
```

{{% /lectures/code %}}

## The world at the top

The curve is highest at 60%. That world, the one that gives your data the best
chance, is the **maximum likelihood estimate**.

"I said that before the coffee," says the doctor. Now the answer has a reason,
and the reason works where nobody can tell what to divide by what.

Nor is the top the truth. Among all 302 patients, only
33 in 100 had pain. Exactly six in ten comes up about once in
19 draws from them, and we went looking for it.

{{% lectures/deeper %}}
Finding the top without looking
<!--slot-->

For \(k\) patients with pain among <span class="lc-nowrap">\(n\),</span> in a world with share <span class="lc-nowrap">\(p\),</span> the
likelihood is <span class="lc-nowrap">\(\binom{n}{k} p^k (1-p)^{n-k}\).</span> Its logarithm has the same top
and is easier to handle, because products become sums:

$$\ell(p) = k \ln p + (n-k) \ln(1-p)$$

We dropped <span class="lc-nowrap">\(\ln \binom{n}{k}\),</span> which does not contain \(p\) and so moves the
whole curve up or down without changing its shape. The slope is

$$\ell'(p) = \frac{k}{p} - \frac{n-k}{1-p} = \frac{k - np}{p(1-p)}$$

At the top the ground is flat. The slope is zero when <span class="lc-nowrap">\(k = np\),</span> so
<span class="lc-nowrap">\(\hat p = k/n\),</span> the hat marking an estimate. The slope is positive below
\(\hat p\) and negative above, so this is a peak. With \(k = 0\) or \(k = n\)
the slope is never zero, and the peak sits at the edge, 0 or 1.

**When there is no formula.** A computer can climb. `optim()` looks for a lowest
point, so we give it minus the logarithm of the likelihood. It also returns how
sharply the curve bends there, and one over the square root of the bend is the
standard error.

**The top can lean.** For measurements from a bell curve with mean \(\mu\) and
variance <span class="lc-nowrap">\(\sigma^2\),</span> the logarithm of the likelihood is

$$\ell = -\frac{n}{2}\ln \sigma^2 - \frac{\sum (x_i - \mu)^2}{2\sigma^2}$$

It peaks at \(\hat\mu = \bar x\) and
\(\hat\sigma^2 = \sum (x_i - \bar x)^2 / n\). That divides by <span class="lc-nowrap">\(n\),</span> not by
<span class="lc-nowrap">\(n - 1\),</span> and is too small on average, by the factor <span class="lc-nowrap">\((n-1)/n\).</span>

With 5 values the average is near 0.8. Maximum likelihood estimates usually get
close to the truth as data pile up, but in small samples they need not be unbiased.
[The Best Guess](/lectures/statistics/estimation/) is about such trade-offs.

{{% lectures/code %}}

``` r
minus <- function(p) -dbinom(6, 10, p, log = TRUE)
fit <- optim(0.5, minus, method = "L-BFGS-B",
             lower = 0.001, upper = 0.999, hessian = TRUE)
c(top = fit$par, se = 1 / sqrt(fit$hessian[1, 1]))
```

          top        se 
    0.5999997 0.1549186 

``` r
sqrt(0.6 * 0.4 / 10) # the formula
```

    [1] 0.1549193

``` r
set.seed(2)
ml <- replicate(100000, {
  x <- rnorm(5) # five values, true variance 1
  sum((x - mean(x))^2) / 5
})
mean(ml)
```

    [1] 0.798417

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
mean(heart$exang) # all patients
```

    [1] 0.3278146

``` r
dhyper(6, sum(heart$exang), sum(1 - heart$exang), 10)
```

    [1] 0.0514495

{{% lectures/then %}}
Finding the top without looking
{{% /lectures/then %}}
{{% /lectures/code %}}

## A sharp hill and a blunt one

Suppose (invented again) the doctor had found 60 in 100. Same top, different
hill. Divide each hill by its own height. This **relative likelihood** says what
fraction of the best chance each world gives the data.

<figure id="fig-width">
<img src="figures/fig-width-1.svg" alt="Two curves of relative likelihood, both with their top at 60 percent. The curve for 6 of 10 is broad, with a shaded range from 30 to 85 percent. The curve for 60 of 100 is narrow, shaded from 50 to 69 percent." loading="lazy">
<figcaption>Figure 3: 10 patients, and 100 (invented). Shaded: worlds that reach 0.147 of the best.</figcaption>
</figure>

The hill from ten patients in <a href="#fig-width" class="quarto-xref">Figure 3</a> is blunt: many worlds explain them
nearly as well as the best one. The width of the hill is how unsure we are. How
much worse is the statistician's first proposal?

{{% lectures/walkthrough id="1" %}}
How much worse does the world of 3 in 10 explain the ten?
<!--slot-->

1.  The chance of six in ten in the best world, 6 in 10:

    0.251

2.  The same chance in the world of 3 in 10:

    0.037

3.  Divide the second by the first. This is the relative likelihood.

    0.037 / 0.251 =
    0.147

{{% lectures/result %}}

The world of 3 in 10 gives the ten patients about one seventh of the chance that
the best world gives them.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{relative likelihood} = \frac{L(p)}{L(\hat p)}$$

\(L(p)\) is the likelihood of the world with share <span class="lc-nowrap">\(p\),</span> and \(\hat p\) the
share at the top.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
best <- dbinom(6, 10, 0.6)
other <- dbinom(6, 10, 0.3)
c(best = best, other = other, relative = other / best)
```

          best      other   relative 
    0.25082266 0.03675691 0.14654541 

``` r
log(other / best)
```

    [1] -1.92042

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A common custom keeps every world that reaches at least 0.147 of the
best (on the scale of logarithms, a drop of at most 1.92). In large samples such
a range catches the truth about 95 times in 100: it is a 95% confidence
interval. The world of 3 in 10 sits just inside. For six of ten the range runs
from
30% to 85%, for 60 of 100 from
50% to 69%.

{{% lectures/code %}}

``` r
# worlds within 1.92 of the top, for k patients of n
lr_range <- function(k, n) {
  drop <- qchisq(0.95, 1) / 2
  above <- function(p) {
    dbinom(k, n, p, log = TRUE) -
      dbinom(k, n, k / n, log = TRUE) + drop
  }
  c(if (k == 0) 0 else
      uniroot(above, c(1e-9, k / n), tol = 1e-9)$root,
    if (k == n) 1 else
      uniroot(above, c(k / n, 1 - 1e-9), tol = 1e-9)$root)
}
small <- lr_range(6, 10)
large <- lr_range(60, 100)
line <- exp(-qchisq(0.95, 1) / 2)
```

``` r
sizes <- c("6 of 10", "60 of 100")
hills <- do.call(rbind, lapply(1:2, function(i) {
  p <- seq(0.001, 0.999, 0.001)
  k <- c(6, 60)[i]
  n <- c(10, 100)[i]
  rel <- dbinom(k, n, p) / dbinom(k, n, k / n)
  data.frame(p, rel, size = factor(sizes[i], levels = sizes))
}))
cut_at <- exp(-qchisq(0.95, 1) / 2) # 0.147
ggplot(hills, aes(p, rel)) +
  geom_area(data = hills[hills$rel >= cut_at, ],
            fill = "#0f7981", alpha = 0.25) +
  geom_line(linewidth = 0.9, colour = "#0f7981") +
  geom_hline(yintercept = cut_at, linetype = "dashed") +
  facet_wrap(~size, ncol = 1) +
  scale_x_continuous(breaks = seq(0, 1, 0.2), labels = percent) +
  scale_y_continuous(breaks = c(0, 0.5, 1)) +
  labs(x = "World: share who get pain",
       y = "Relative likelihood")
```

{{% lectures/then %}}
How much worse does the world of 3 in 10 explain the ten?
{{% /lectures/then %}}
{{% /lectures/code %}}

## One curve, three rulers

There are three common ways to measure how far a world lies from the top
(<a href="#fig-rulers" class="quarto-xref">Figure 4</a>).

<figure id="fig-rulers">
<img src="figures/fig-rulers-1.svg" alt="The logarithm of the relative likelihood for six of ten, a hill with its top at 60 percent, and a dashed parabola that matches it at the top. At 30 percent three marks: a horizontal line to the top labelled distance, a short tangent labelled slope, and a vertical line labelled drop. A dotted line at minus 1.92 passes through the point. On the right the parabola lies well above the curve." loading="lazy">
<figcaption>Figure 4: Six of ten, seen from the world at 30%. Dashed: Wald’s parabola.</figcaption>
</figure>

The **Wald** ruler measures the distance sideways, in standard errors (the
typical miss of an estimate, met in
[Two Honest Teams](/lectures/statistics/variation/)), judged from how sharply
the curve bends at the top. The **score** ruler looks at the slope underfoot: a
steep slope says the top is far off. The **likelihood ratio** ruler measures the
drop.

On the world of 3 in 10 they disagree. Wald finds it
1.94 standard errors away, within the 1.96
allowed, and keeps it. Score finds it
2.07 away and throws it out. The likelihood
ratio keeps it by a hair. Ask the same of every world, and each hands back a
range.

{{% lectures/table %}}
<div class="table-scroll">

| Ruler            | From |  To |
|:-----------------|-----:|----:|
| Wald             |  30% | 90% |
| Score (Wilson)   |  31% | 83% |
| Likelihood ratio |  30% | 85% |
| "Exact"          |  26% | 88% |

</div>
<!--slot-->
Six of ten: plausible shares, 95% intervals.
{{% /lectures/table %}}

Edwin Wilson worked out the score range for a share in 1927.[^3] The fourth
recipe, often called exact, adds up binomial chances and is built to be
cautious. All reach down to the 33% of the whole folder.

Suppose instead that none of the ten had pain (invented).

The top is now at 0, and Wald's range runs from 0% to 0%: after ten patients, certainty that nobody
anywhere gets pain. The score range runs up to 28%,
the likelihood ratio range up to 17%.

And away from the edge? For each world we can add up how often, in ten patients,
a ruler's range contains it. That is its **coverage**.

<figure id="fig-coverage">
<img src="figures/fig-coverage-1.svg" alt="Three jagged curves over worlds from 0 to 100 percent. Wald stays mostly below the 95 line and plunges to nearly zero at both ends. Score and likelihood ratio jump up and down around 95, mostly between 85 and 100." loading="lazy">
<figcaption>Figure 5: Ten patients: how often each range contains the truth. Line: the promised 95.</figcaption>
</figure>

Averaged over all worlds in <a href="#fig-coverage" class="quarto-xref">Figure 5</a>, the Wald range catches the truth
77 times in 100 where it promised 95. The score and likelihood ratio
ranges both average about 95, though in some worlds both fall into the low
80s. Agresti and Coull reported in 1998 that Wald's interval catches too seldom, the
"exact" one more often than asked, and the score interval about as
promised.[^4]

With all 302 patients, the argument is over.

All three say about 28% to
38%, and differ by less than half a point.

{{% lectures/deeper %}}
Slope, curvature and three rulers
<!--slot-->

**Score and information.** Call the slope of the log likelihood the **score**,
<span class="lc-nowrap">\(U(p) = \ell'(p)\).</span> For a share,

$$U(p) = \frac{k - np}{p(1-p)}$$

In the world \(p\) itself, \(k\) averages \(np\) with variance <span class="lc-nowrap">\(np(1-p)\).</span> So
the score averages zero, and its variance is

$$I(p) = \frac{n}{p(1-p)}$$

This is the **Fisher information**. It also equals the average of
<span class="lc-nowrap">\(-\ell''(p)\),</span> the bend of the curve. Sharp hill, much information.

**Why the top is nearly normal.** At \(\hat p\) the slope is zero. Follow the
slope from the true \(p\) to \(\hat p\) as if it changed in a straight line:

$$0 = U(\hat p) \approx U(p) + \ell''(p)(\hat p - p)$$

Solve, and replace the bend by its average:

$$\hat p - p \approx \frac{U(p)}{I(p)}$$

The score is a sum of \(n\) independent pieces, one a patient, so the central
limit theorem makes it nearly normal with variance <span class="lc-nowrap">\(I\).</span> Dividing by \(I\)
gives \(\hat p \approx\) normal with mean \(p\) and variance <span class="lc-nowrap">\(1/I(p)\).</span> This
argument works for almost any likelihood, not only for shares.

**Three distances.** For a world <span class="lc-nowrap">\(p_0\):</span>

$$W = (\hat p - p_0)^2\, I(\hat p)$$

$$S = \frac{U(p_0)^2}{I(p_0)}$$

$$\mathit{LR} = 2\,[\ell(\hat p) - \ell(p_0)]$$

Each is compared with 3.84, which is <span class="lc-nowrap">\(1.96^2\):</span> the value that a chi-squared
variable with one degree of freedom passes 5 times in 100.

**Wilson's range** is every \(p\) with <span class="lc-nowrap">\(S \le z^2\),</span> where <span class="lc-nowrap">\(z = 1.96\):</span>

$$(\hat p - p)^2 \le z^2\, \frac{p(1-p)}{n}$$

This is quadratic in <span class="lc-nowrap">\(p\).</span> Collect the powers, with <span class="lc-nowrap">\(a = z^2/n\):</span>

$$(1 + a)\,p^2 - (2\hat p + a)\,p + \hat p^2 \le 0$$

The two roots are

$$p = \frac{\hat p + a/2 \pm \sqrt{a\,\hat p(1-\hat p) + a^2/4}}{1 + a}$$

The centre, <span class="lc-nowrap">\((\hat p + a/2)/(1+a)\),</span> is pulled from \(\hat p\) towards one half.

**When the three fail.** The argument above needs a log likelihood that is close
to a parabola. It breaks with few data, with a true value at or near the edge of
what is possible, and when the number of unknowns grows along with the data. It
also takes the model itself as right. The likelihood ratio and the score ranges
stay the same if the share is rewritten as odds; Wald's does not.

{{% lectures/code %}}

``` r
l <- function(p) dbinom(6, 10, p, log = TRUE)
U <- function(p) (6 - 10 * p) / (p * (1 - p))
info <- function(p) 10 / (p * (1 - p))
c(W = (0.6 - 0.3)^2 * info(0.6), S = U(0.3)^2 / info(0.3),
  LR = 2 * (l(0.6) - l(0.3)), limit = qchisq(0.95, 1))
```

           W        S       LR    limit 
    3.750000 4.285714 3.840840 3.841459 

``` r
a <- qnorm(0.975)^2 / 10
half <- sqrt(a * 0.6 * 0.4 + a^2 / 4)
(0.6 + a / 2 + c(-1, 1) * half) / (1 + a)
```

    [1] 0.3126738 0.8318197

``` r
score(6, 10)
```

    [1] 0.3126738 0.8318197

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
hill <- data.frame(p = seq(0.1, 0.95, 0.002))
hill$log <- dbinom(6, 10, hill$p, log = TRUE) -
  dbinom(6, 10, 0.6, log = TRUE)
hill$parab <- -(hill$p - 0.6)^2 / (2 * 0.6 * 0.4 / 10)
at <- dbinom(6, 10, 0.3, log = TRUE) -
  dbinom(6, 10, 0.6, log = TRUE)
slope <- 6 / 0.3 - 4 / 0.7
ggplot(hill, aes(p)) +
  geom_hline(yintercept = -qchisq(0.95, 1) / 2,
             linetype = "dotted") +
  geom_line(aes(y = parab), linetype = "dashed",
            colour = "#8a4b00", linewidth = 0.8) +
  geom_line(aes(y = log), colour = "#0f7981", linewidth = 1) +
  annotate("segment", x = 0.3, xend = 0.6, y = 0, yend = 0) +
  annotate("segment", x = 0.3, xend = 0.3, y = at, yend = 0) +
  annotate("segment", x = 0.23, xend = 0.37,
           y = at - 0.07 * slope, yend = at + 0.07 * slope,
           linewidth = 1.4) +
  annotate("point", x = 0.3, y = at, size = 3) +
  annotate("text", x = 0.45, y = 0.28, label = "distance") +
  annotate("text", x = 0.28, y = -0.7, label = "drop",
           hjust = 1) +
  annotate("text", x = 0.34, y = -2.5, label = "slope",
           hjust = 0) +
  annotate("text", x = 0.62, y = -2.8, label = "solid: curve",
           colour = "#0f7981") +
  annotate("text", x = 0.62, y = -3.4,
           label = "dashed: parabola", colour = "#8a4b00") +
  coord_cartesian(ylim = c(-4, 0.4)) +
  scale_x_continuous(breaks = seq(0, 1, 0.2), labels = percent) +
  labs(x = "World: share who get pain",
       y = "Log relative likelihood")
```

``` r
wald <- function(k, n) {
  p <- k / n
  p + c(-1, 1) * qnorm(0.975) * sqrt(p * (1 - p) / n)
}
score <- function(k, n) {
  prop.test(k, n, correct = FALSE)$conf.int[1:2]
}
exact <- function(k, n) binom.test(k, n)$conf.int[1:2]
rbind(wald = wald(6, 10), score = score(6, 10),
      ratio = lr_range(6, 10), exact = exact(6, 10))
```

               [,1]      [,2]
    wald  0.2963637 0.9036363
    score 0.3126738 0.8318197
    ratio 0.2999783 0.8543581
    exact 0.2623781 0.8784477

``` r
rbind(wald = wald(0, 10), score = score(0, 10),
      ratio = lr_range(0, 10), exact = exact(0, 10))
```

          [,1]      [,2]
    wald     0 0.0000000
    score    0 0.2775328
    ratio    0 0.1747533
    exact    0 0.3084971

``` r
p <- seq(0.001, 0.999, 0.001) # the worlds
coverage <- function(ruler, n = 10) {
  r <- sapply(0:n, ruler, n = n) # a range for every count
  sapply(p, function(w)
    sum(dbinom(0:n, n, w) * (r[1, ] <= w & w <= r[2, ])))
}
covers <- list(Wald = coverage(wald),
               "Score (Wilson)" = coverage(score),
               "Likelihood ratio" = coverage(lr_range))
sapply(covers, mean)
```

                Wald   Score (Wilson) Likelihood ratio 
           0.7698579        0.9542317        0.9458730 

``` r
sapply(covers, min)
```

                Wald   Score (Wilson) Likelihood ratio 
           0.0099550        0.8424326        0.8349687 

``` r
# in the worlds of 1, 3 and 5 in 10
sapply(covers, function(x) x[c(100, 300, 500)])
```

              Wald Score (Wilson) Likelihood ratio
    [1,] 0.6496866      0.9298092        0.9872048
    [2,] 0.8400996      0.9244035        0.9611604
    [3,] 0.8906250      0.9785156        0.8906250

``` r
caught <- data.frame(
  p = p, hit = 100 * unlist(covers),
  ruler = factor(rep(names(covers), each = length(p)),
                 levels = names(covers)))
ggplot(caught, aes(p, hit)) +
  geom_hline(yintercept = 95, colour = "#8a4b00") +
  geom_line(colour = "#0f7981", linewidth = 0.6) +
  facet_wrap(~ruler, ncol = 1) +
  scale_x_continuous(breaks = seq(0, 1, 0.2), labels = percent) +
  scale_y_continuous(limits = c(0, 100),
                     breaks = c(0, 50, 95)) +
  labs(x = "True share in that world",
       y = "Ranges that catch it, in 100")
```

``` r
k <- sum(heart$exang)
n <- nrow(heart)
rbind(wald = wald(k, n), score = score(k, n),
      ratio = lr_range(k, n), exact = exact(k, n))
```

               [,1]      [,2]
    wald  0.2748722 0.3807569
    score 0.2773240 0.3826305
    ratio 0.2764845 0.3820535
    exact 0.2751380 0.3839095

{{% lectures/then %}}
Slope, curvature and three rulers
{{% /lectures/then %}}
{{% /lectures/code %}}

## Nobody handed us a formula

Now a case where no plain average will do. We borrow 9,218 US adults, aged 40
to 79, examined from 2005 to 2010 and followed to the end of 2019 through public
death records (a few details are altered to protect people). They do not stand
for all US adults. Most were still alive at the end. Such a person is **censored**: we know that
they lived so long, and not how much longer.

Likelihood asks only for worlds, and for the chance of each person's record in
each. Take worlds with a **constant death rate**, the same risk at every moment
for everybody alive. A person who died after five years contributes the chance
of living five years and then dying. One alive after twelve contributes the
chance of living at least twelve. Multiply them all, for every rate, and look
for the top.

<figure id="fig-rate">
<img src="figures/fig-rate-1.svg" alt="A narrow bell-shaped curve over death rates from 16 to 19 per 1,000 person-years, with its top at 17.3 and a shaded range from about 16.5 to 18.1." loading="lazy">
<figcaption>Figure 6: A constant death rate, 9,218 US adults. Shaded: the 95% range.</figcaption>
</figure>

The hill in <a href="#fig-rate" class="quarto-xref">Figure 6</a> is narrow. Where is its top?

{{% lectures/walkthrough id="2" %}}
How often did death come?
<!--slot-->

1.  Count the deaths.

    1,712

2.  Add up the years that each person was watched, dead or alive. These are
    **person-years**.

    99,161

3.  Divide, and multiply by 1,000.

    1,000 × 1,712 / 99,161 = 17.3

{{% lectures/result %}}

The most likely constant rate is 17.3 deaths per 1,000
person-years, with plausible values from 16.5 to
18.1 (a 95% confidence interval).

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat h = \frac{d}{T}$$

\(\hat h\) is the rate at the top, \(d\) the number of deaths and \(T\) the
person-years.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
c(deaths = sum(cohort$died), years = sum(cohort$years))
```

      deaths    years 
     1712.00 99161.42 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is the sum of [Eleven Years Later](/lectures/community-epidemiology/cohort/).

{{% lectures/keynumber %}}
17.3
<!--slot-->

deaths per 1,000 person-years: the constant rate under which the records of the
living and the dead, taken together, are least surprising.

{{% /lectures/keynumber %}}

This trusts that those still alive would have gone on like the others, and that
the rate never changes. The second is plainly false.

In the first five years after the examination the rate was 12.6 per
1,000 person-years, after the tenth year 24.3, for people grow
older. Likelihood finds the best of the worlds we offer. It does not warn us
that all of them are poor.
[Most Are Still Alive](/lectures/statistics/survival/) offers better ones.

{{% lectures/deeper %}}
Censoring, and the same answer on another scale
<!--slot-->

**The likelihood.** With a constant rate <span class="lc-nowrap">\(h\),</span> the chance of being alive after
\(t\) years is <span class="lc-nowrap">\(e^{-ht}\).</span> A death at time \(t\) has density <span class="lc-nowrap">\(h e^{-ht}\).</span>
Let \(\delta_i\) be 1 if person \(i\) died and 0 if censored:

$$L(h) = \prod_i h^{\delta_i} e^{-h t_i} = h^d e^{-hT}$$

with \(d = \sum \delta_i\) and <span class="lc-nowrap">\(T = \sum t_i\).</span> Then

$$\ell(h) = d \ln h - hT$$

$$\ell'(h) = \frac{d}{h} - T, \qquad \ell''(h) = -\frac{d}{h^2}$$

So <span class="lc-nowrap">\(\hat h = d/T\),</span> with standard error <span class="lc-nowrap">\(\hat h / \sqrt d\),</span> and for
\(\ln h\) simply <span class="lc-nowrap">\(1/\sqrt d\).</span> This product assumes that the time of censoring
tells nothing about the time of death that the model does not already know, and
that one person's death says nothing about another's.

**By computer, and three ranges.** We climb on the scale of <span class="lc-nowrap">\(\ln h\),</span> and find
the likelihood ratio range too.

**Another scale.** A question often comes as something else than the rate: what
is the risk of dying within 10 years? Here it is <span class="lc-nowrap">\(g(h) = 1 - e^{-10h}\).</span> The
most likely world does not change when we rename the worlds, so the estimate is
<span class="lc-nowrap">\(g(\hat h)\).</span> This is the **invariance** of maximum likelihood.

For its standard error, replace
\(g\) near \(\hat h\) by a straight line with slope <span class="lc-nowrap">\(g'\).</span> A straight line
stretches a scatter by its slope:

$$SE[g(\hat h)] \approx |g'(\hat h)| \; SE(\hat h)$$

This is the **delta method**. Here <span class="lc-nowrap">\(g'(h) = 10 e^{-10h}\).</span> To check it, we
make up 2,000 cohorts in a world with our rate, with censoring times borrowed from those
who were alive at the end, and see how far the estimated risk scatters.

The 10-year risk is 15.9% with a standard error of
0.35 points. The simulation checks the arithmetic, not the
model: a Kaplan-Meier curve, which assumes no constant rate, gives
15.1%
at 10 years, and 6.1% at 5 years,
where the constant rate says
8.3%.

The same recipe gives the log odds of pain on exercise,
<span class="lc-nowrap">\(\ln \frac{p}{1-p}\),</span> whose standard error comes out as
<span class="lc-nowrap">\(\sqrt{1/k + 1/(n-k)}\):</span>

{{% lectures/code %}}

``` r
minus <- function(logh) -(d * logh - exp(logh) * years)
fit <- optim(log(0.01), minus, method = "BFGS", hessian = TRUE)
c(rate = 1000 * exp(fit$par), se_log = 1 / sqrt(fit$hessian),
  formula = 1 / sqrt(d))
```

           rate      se_log     formula 
    17.26477278  0.02416841  0.02416841 

``` r
below <- function(h) {
  d * log(h / rate) - (h - rate) * years + qchisq(0.95, 1) / 2
}
1000 * c(uniroot(below, c(0.014, rate), tol = 1e-9)$root,
         uniroot(below, c(rate, 0.021), tol = 1e-9)$root)
```

    [1] 16.45982 18.09556

``` r
1000 * rate_ci # Wald, on the log scale
```

    [1] 16.46601 18.10229

``` r
risk <- 1 - exp(-10 * rate)
se_risk <- 10 * exp(-10 * rate) * rate / sqrt(d)
watched <- cohort$years[cohort$died == 0]
set.seed(3)
again <- replicate(2000, {
  end <- sample(watched, nrow(cohort), replace = TRUE)
  t <- rexp(nrow(cohort), rate)
  h <- sum(t <= end) / sum(pmin(t, end))
  1 - exp(-10 * h)
})
c(risk = risk, delta = se_risk, simulated = sd(again))
```

           risk       delta   simulated 
    0.158566081 0.003510987 0.003517953 

``` r
library(survival) # a curve that assumes no constant rate
km <- survfit(Surv(years, died) ~ 1, data = cohort)
dead_by <- 1 - summary(km, times = c(5, 10))$surv
rbind(kaplan_meier = dead_by,
      constant_rate = 1 - exp(-c(5, 10) * rate))
```

                        [,1]      [,2]
    kaplan_meier  0.06096767 0.1508215
    constant_rate 0.08270293 0.1585661

``` r
k <- sum(heart$exang)
n <- nrow(heart)
c(log_odds = log(k / (n - k)), se = sqrt(1 / k + 1 / (n - k)))
```

      log_odds         se 
    -0.7180861  0.1225851 

``` r
coef(summary(glm(exang ~ 1, binomial, heart)))[1:2]
```

    [1] -0.7180861  0.1225851

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
cohort$years <- cohort$months / 12 # time watched
d <- sum(cohort$died)
years <- sum(cohort$years)
c(people = nrow(cohort), deaths = d, years = years)
```

      people   deaths    years 
     9218.00  1712.00 99161.42 

``` r
rate <- d / years
rate_ci <- rate * exp(c(-1.96, 1.96) / sqrt(d))
1000 * c(rate = rate, low = rate_ci[1], high = rate_ci[2])
```

        rate      low     high 
    17.26478 16.46601 18.10229 

``` r
grid <- data.frame(h = seq(16, 18.8, 0.005) / 1000)
logl <- d * log(grid$h) - grid$h * years
grid$rel <- exp(logl - (d * log(rate) - rate * years))
ggplot(grid, aes(1000 * h, rel)) +
  geom_area(data = grid[grid$rel >= exp(-1.92), ],
            fill = "#0f7981", alpha = 0.25) +
  geom_line(linewidth = 0.9, colour = "#0f7981") +
  geom_vline(xintercept = 1000 * rate, linetype = "dashed") +
  scale_y_continuous(breaks = c(0, 0.5, 1)) +
  labs(x = "Deaths per 1,000 person-years",
       y = "Relative likelihood")
```

{{% lectures/then %}}
How often did death come?
{{% /lectures/then %}}

``` r
later <- function(from, to) { # deaths per 1,000, in a window
  in_window <- pmax(0, pmin(cohort$years, to) - from)
  dead <- cohort$died == 1 & cohort$years > from &
    cohort$years <= to
  1000 * sum(dead) / sum(in_window)
}
early <- later(0, 5)
late <- later(10, 16)
c(first_5 = early, after_10 = late)
```

     first_5 after_10 
    12.56053 24.26133 

{{% lectures/then %}}
Censoring, and the same answer on another scale
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two stories, one judge

"The men in the folder seem to get pain more often than the women," says the
doctor. "Is that real?"

Tell it as two stories, one share for everybody or one for each sex, and compare
the tops of their likelihoods.

Pain came to 37% of the 206 men and
23% of the 96 women. Two shares make the
data 25 times as probable as one.

That sounds a lot. But more knobs never fit worse: even a split by coin toss fits
at least as well as one share. The **likelihood ratio test** asks how often a
useless knob gains this much. If men and women had the same share, a gap this
large would turn up about 1 time in 100
(p = 0.011). It takes independent patients and enough of each kind
for granted, and it does not say why the two differ.

Another way is to charge for every knob. **AIC** is minus twice the logarithm of
the likelihood at its top, plus 2 for each number estimated, and smaller is better:
384.1 for one share, 379.7 for two. It turns up in
[Predicting Yes or No](/lectures/biostatistics/glm/) and
[After the Trial Ends](/lectures/health-economics/survival/).

In the cohort, people with high blood pressure (or treatment for it) died at
25.1 per 1,000
person-years, the others at
10.4. No
useless knob gains anything like that. Yet those with high pressure were also older, so
this does not show that pressure did it all.

{{% lectures/deeper %}}
Why 1.92, and what a knob costs
<!--slot-->

**Where the number comes from.** Near its top a log likelihood with much data is
close to a parabola:

$$\ell(p_0) \approx \ell(\hat p) - \tfrac{1}{2}\, I\, (\hat p - p_0)^2$$

Rearranged, \(\mathit{LR} = 2[\ell(\hat p) - \ell(p_0)] \approx (\hat p - p_0)^2 I\).
If \(p_0\) is the truth, \(\hat p - p_0\) is nearly normal with variance
<span class="lc-nowrap">\(1/I\),</span> so \(\mathit{LR}\) is nearly the square of a standard normal value: a
chi-squared variable with one degree of freedom. It stays below 3.84 in 95
samples of 100. Half of 3.84 is 1.92, and <span class="lc-nowrap">\(e^{-1.92} = 0.147\).</span> With \(r\)
extra knobs the same argument gives \(r\) degrees of freedom. The result is
**Wilks' theorem**. It compares nested stories, one a special case of the other.

**A check by coin toss.** Split the patients into heads and tails at random and
give each side its own share. Here the extra knob is truly useless, so we can see
what it gains by luck alone. We did this 10,000 times.

A coin did as well as sex in 1.1 splits of 100,
close to the p-value of the test.

In these splits \(\mathit{LR}\) passed 3.84 in
4.8 of 100, where the theorem
says 5. AIC has a milder rule for one extra knob: it prefers the bigger story
when <span class="lc-nowrap">\(\mathit{LR} > 2\).</span> A useless knob gets through about 16 times in 100. AIC
aims at good prediction, not at guarding against false alarms. It compares
models fitted to the same data, nested or not.

**Where it breaks.** *A value on the edge.* Let a mean be known to be at least
zero, with a known spread of 1, and let zero be true. In half of all samples the best allowed value is zero
itself, and \(\mathit{LR}\) is exactly 0. It then passes 3.84 only 2.5 times in
100, not 5.

*Unknowns that grow with the data.* Measure 5,000 patients twice each, give every
patient a mean of their own, and estimate the variance of the measurement. More
patients bring more unknown means, and maximum likelihood settles on half the
truth.

{{% lectures/code %}}

``` r
loglik <- function(y) {
  sum(dbinom(y, 1, mean(y), log = TRUE))
}
real <- as.numeric(logLik(two) - logLik(one)) # gain of sex
set.seed(1)
gain <- replicate(10000, {
  coin <- rbinom(nrow(heart), 1, 0.5)
  loglik(heart$exang[coin == 1]) +
    loglik(heart$exang[coin == 0]) - loglik(heart$exang)
})
mean(gain >= real) # coins that do as well as sex
```

    [1] 0.0114

``` r
c(passes_3.84 = mean(2 * gain > qchisq(0.95, 1)),
  theory = 0.05)
```

    passes_3.84      theory 
         0.0478      0.0500 

``` r
c(passes_2 = mean(2 * gain > 2),
  theory = pchisq(2, 1, lower.tail = FALSE))
```

     passes_2    theory 
    0.1662000 0.1572992 

``` r
set.seed(4)
mean_hat <- replicate(100000, max(0, mean(rnorm(20))))
lr <- 20 * mean_hat^2
c(zero = mean(lr == 0), passes = mean(lr > qchisq(0.95, 1)))
```

       zero  passes 
    0.49781 0.02524 

``` r
set.seed(5)
level <- rnorm(5000, 130, 15)
first <- level + rnorm(5000, 0, 1) # true variance 1
second <- level + rnorm(5000, 0, 1)
middle <- (first + second) / 2
sum((first - middle)^2 + (second - middle)^2) / 10000
```

    [1] 0.5027945

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
table(heart$sex, heart$exang) # sex 1: men
```

       
          0   1
      0  74  22
      1 129  77

``` r
one <- glm(exang ~ 1, binomial, data = heart)
two <- glm(exang ~ sex, binomial, data = heart)
rbind(one = c(logLik(one), AIC(one)),
      two = c(logLik(two), AIC(two)))
```

             [,1]     [,2]
    one -191.0513 384.1026
    two -187.8273 379.6547

``` r
anova(one, two, test = "Chisq")
```

    Analysis of Deviance Table

    Model 1: exang ~ 1
    Model 2: exang ~ sex
      Resid. Df Resid. Dev Df Deviance Pr(>Chi)  
    1       301     382.10                       
    2       300     375.65  1   6.4479  0.01111 *
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
deaths <- tapply(cohort$died, cohort$high, sum)
time <- tapply(cohort$years, cohort$high, sum)
top <- function(d, t) d * log(d / t) - d # log likelihood there
gain_rate <- sum(top(deaths, time)) - top(sum(deaths), sum(time))
c(ratio_digits = gain_rate / log(10))
```

    ratio_digits 
        67.67861 

{{% lectures/then %}}
Why 1.92, and what a knob costs
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> Six of ten patients are least surprising in a world where 6 in 10 get pain on
> exercise. Worlds from about 30 to
> 85 in 100 explain them nearly as well. All
> 302 patients put the share at 33 in 100, with
> plausible values from 28 to
> 38 (a 95% confidence interval), for patients like these.

They had been sent to one clinic, decades ago. No likelihood turns them into
everybody.

The report on these patients once came back with "How do you know?" in the
margin. One answer: write down how probable the data are in every world, take
the world at the top, and say how far down the hill you still believe.

"And how sure are we of a median?" asks the doctor. Nothing on the statistician's
sheet says what world a median comes from. What if nobody can write the formula?
Then we let
[one sample speak a thousand times](/lectures/statistics/bootstrap/).

[^1]: Fisher, R. A. (1922). On the mathematical foundations of theoretical
    statistics. *Philosophical Transactions of the Royal Society of London.
    Series A*, 222, 309-368. <https://doi.org/10.1098/rsta.1922.0009>

[^2]: Etz, A. (2018). Introduction to the concept of likelihood and its
    applications. *Advances in Methods and Practices in Psychological Science*,
    1(1), 60-69. A short, gentle account, with the drop and Wald's distance for a coin.
    <https://doi.org/10.1177/2515245917744314>

[^3]: Wilson, E. B. (1927). Probable inference, the law of succession, and
    statistical inference. *Journal of the American Statistical Association*,
    22(158), 209-212. <https://doi.org/10.1080/01621459.1927.10502953>

[^4]: Agresti, A., & Coull, B. A. (1998). Approximate is better than
    "exact" for interval estimation of binomial proportions. *The American
    Statistician*, 52(2), 119-126.
    <https://doi.org/10.1080/00031305.1998.10480550>
