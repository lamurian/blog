---
title: What We Believed Before
description: >-
  A health centre reports a wonderful result from 19 patients, and the doctor
  wants to send everybody there. Writing down what we believed before the result
  says how much of it to believe now.
date: 2021-03-20T00:00:00.000Z
weight: 210
tags:
  - probability-theory
  - uncertainty
  - mixed-models
  - r
math: true
params:
  kind: lecture
---


The doctor has just put a printout on your desk at the heart clinic. It reports
a real trial in Kumasi, a city in Ghana, in which 32 public health centres
looked after adults whose high blood pressure was not under control.[^1] A
year later some had it below 140/90 mm Hg, which counts as under control, and
some did not.

"All the centres together managed about half," says the doctor. "Centre number
23 managed 16 of 19. That is 84 in 100. Whatever
they are doing, it works. If it were up to me, I would send everybody there."

You take it upstairs together. The statistician, who has been asking us awkward
things since [our own report](/lectures/statistics/variation/) went up there,
reads the line twice. "What would you have said about that centre yesterday,
before you saw this?"

"Nothing. I had never heard of it."

"Would you have bet that all its patients would do well? That none would?"

"Of course not."

"Then you did believe something. Let us write it down."

Writing such a belief down is the start of **Bayesian** statistics, named after
Thomas Bayes. This chapter only introduces it, and the course [Bayesian
Statistics](/lectures/bayesian-statistics/) goes further. Patients without both
pressure numbers at 12 months, 119 of 757, are
left out here, and [What the Blanks Know](/lectures/statistics/missing/) is
about people like them.

{{% lectures/code %}}

``` r
ghana <- read.csv("../../data/ghana.csv") # a real trial
ghana$ok <- ghana$sbp_12 < 140 & ghana$dbp_12 < 90
seen <- ghana[!is.na(ghana$sbp_12 + ghana$dbp_12), ]
k <- as.vector(tapply(seen$ok, seen$centre, sum))  # controlled
n <- as.vector(tapply(seen$ok, seen$centre, length)) # read
c(patients = nrow(ghana), with_reading = sum(n))
```

        patients with_reading 
             757          638 

``` r
c(controlled = sum(k), share = sum(k) / sum(n))
```

     controlled       share 
    323.0000000   0.5062696 

``` r
c(k = k[23], n = n[23], share = k[23] / n[23]) # centre 23
```

             k          n      share 
    16.0000000 19.0000000  0.8421053 

{{% /lectures/code %}}

## Somebody has to be top

The doctor ranks the centres and takes the winner, as most of us would. But centre
23 caught the eye only after all 32 had been looked at, so we need to know how
high the best of 32 gets when there is nothing to find. We **simulate** such a
district, with 32 centres of the real sizes in which every patient has the same
chance of control, 51 in 100.

<figure id="fig-luck">
<img src="figures/fig-luck-1.svg" alt="Two panels of 32 dots, sorted from lowest to highest share of patients with controlled pressure. The real centres rise from 16 to 84 in 100. The simulated identical centres also rise steadily, from 27 to 79 in 100. In each panel the top dot is marked." loading="lazy">
<figcaption>Figure 1: One dot, one health centre. Identical centres (below, simulated) also line up from poor to splendid.</figcaption>
</figure>

The identical centres in <a href="#fig-luck" class="quarto-xref">Figure 1</a> have a winner and a loser too. Over 10,000 such
districts the top centre typically shows 74 in 100 and
the bottom one 27, from luck alone.

Centre 23 does beat that, since only about
5 of 100 such districts have a winner as
high as 84. The ranking still cannot say how much of the
84 is luck. For that we need what we believed before, and we
practise on something small.

{{% lectures/code %}}

``` r
all_share <- sum(k) / sum(n)
set.seed(1)
same <- rbinom(32, n, all_share) / n # 32 identical centres
range(same)
```

    [1] 0.2727273 0.7857143

``` r
set.seed(2)
ends <- replicate(10000, {
  x <- rbinom(32, n, all_share) / n
  c(top = max(x), bottom = min(x))
})
apply(ends, 1, median)
```

          top    bottom 
    0.7368421 0.2727273 

``` r
mean(ends["top", ] >= k[23] / n[23])
```

    [1] 0.054

``` r
library(ggplot2)
kinds <- c("Real: 32 centres", "Simulated: 32 identical centres")
ladder <- data.frame(
  place = rep(1:32, 2),
  share = 100 * c(sort(k / n), sort(same)),
  kind = factor(rep(kinds, each = 32), levels = kinds))
ggplot(ladder, aes(place, share)) +
  geom_hline(yintercept = 100 * all_share, linetype = "dashed") +
  geom_point(size = 2.2) +
  geom_point(data = ladder[ladder$place == 32, ],
             colour = "#8a4b00", size = 4) +
  facet_wrap(~kind, ncol = 1) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Place in the ranking", y = "Controlled, in 100")
```

{{% /lectures/code %}}

## A belief, drawn as a curve

The ten patients of [Which World Fits?](/lectures/statistics/likelihood/) are
small enough. They were drawn from our folder of 303 patients examined at the
Cleveland Clinic in the 1980s, and six of them had chest pain during the exercise
test. A **world** is a possible share of all such patients who get that pain.

The doctor had an idea before seeing those ten. "At my last clinic it was about 3
in 10," says the doctor (a memory we invented).

Over every world we draw a height that says how much we believe in it before
seeing a patient. This curve is the **prior**. The patients give a second one, the
likelihood, which shows how often each world would hand us six of ten. We multiply
the two, world by world, so that a world stays high only if it was believable
*and* explains the data. Stretched until the area under it is 1 again, the result is the **posterior**, what to believe afterwards.

<figure id="fig-update">
<img src="figures/fig-update-1.svg" alt="Three humps over the share of patients with pain, from 0 to 100 percent. The dashed prior peaks near 25 percent, the dotted likelihood at 60 percent, and the solid posterior between them near 44 percent, taller and narrower than the other two." loading="lazy">
<figcaption>Figure 2: Before (dashed, invented), the ten patients (dotted) and after (solid). After lies between, and is narrower.</figcaption>
</figure>

In <a href="#fig-update" class="quarto-xref">Figure 2</a> the posterior lies between the old belief and the ten patients. For
curves like these the multiplying is only counting, because a prior is worth a
number of imaginary patients. The doctor's is worth ten, three of them with pain.

{{% lectures/walkthrough id="1" %}}
What does the doctor believe after the ten patients?
<!--slot-->

1.  Take the patients the doctor imagines, with and without pain.

    3 with, 7 without

2.  Take the patients we have seen.

    6 with, 4 without

3.  Add them up.

    9 with, 11 without

4.  Find the share with pain.

    9 / 20 =
    45 in 100

{{% lectures/result %}}

The doctor's best single figure moves from 30 to
45 in 100, and stops well short of the 60 seen
in the ten.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{mean after} = \frac{a + k}{a + b + n}$$

The prior counts as \(a\) patients with pain and \(b\) without. We then saw
\(k\) with pain among <span class="lc-nowrap">\(n\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
before <- c(pain = 3, none = 7)   # imagined patients
counted <- c(pain = 6, none = 4)  # seen patients
after <- before + counted
after
```

    pain none 
       9   11 

``` r
after[["pain"]] / sum(after)
```

    [1] 0.45

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
for (seed in 1:1000) { # the same ten as in the likelihood chapter
  set.seed(seed)
  ten <- heart$exang[sample(nrow(heart), 10)] # 1: had pain
  if (sum(ten) == 6) break
}
c(seed = seed, with_pain = sum(ten), patients = length(ten))
```

         seed with_pain  patients 
           69         6        10 

``` r
percent <- function(x) paste0(round(100 * x), "%")
p <- seq(0, 1, 0.005)
kinds <- c("before", "data", "after")
three <- data.frame(
  p = p,
  height = c(dbeta(p, 3, 7), dbeta(p, 7, 5), dbeta(p, 9, 11)),
  kind = factor(rep(kinds, each = length(p)), levels = kinds))
ggplot(three, aes(p, height, linetype = kind, colour = kind)) +
  geom_line(linewidth = 1) +
  annotate("text", x = 0.13, y = 2.75, label = "before",
           colour = "#8a4b00", hjust = 1) +
  annotate("text", x = 0.45, y = 3.95, label = "after",
           colour = "#0f7981") +
  annotate("text", x = 0.72, y = 2.55, label = "data",
           colour = "#161c26", hjust = 0) +
  scale_colour_manual(values =
    c("#8a4b00", "#161c26", "#0f7981")) +
  scale_linetype_manual(values = c("dashed", "dotted", "solid")) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(limits = c(0, 4.2), breaks = NULL) +
  labs(x = "World: share who get pain", y = "Belief") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
What does the doctor believe after the ten patients?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Now you may say it

Suppose you refuse to favour any share beforehand and start with all of them
equally believable. This is a **flat prior**, drawn as a level line. After six of
ten, the posterior has half of its area below 59 in 100 and
half above.

The central 95% of the area allows the sentence that everybody wants to say about
an interval. **Given this prior and this model, the share lies between
31 and 83 in 100 with a
probability of 95%.** This range is a 95% **credible interval**.

The confidence interval of [Two Honest Teams](/lectures/statistics/variation/)
promises only that its recipe catches the truth in about 95 samples of 100, and
gives no probability to the range in your hand.

"Given this model" is a real condition. The model takes our ten to be a fair draw,
each with the same chance of pain, and no prior turns patients sent to one heart
clinic into everybody.

{{% lectures/code %}}

``` r
# flat prior: 1 imagined patient with pain, 1 without
qbeta(c(0.025, 0.5, 0.975), 1 + 6, 1 + 4)
```

    [1] 0.3079047 0.5881096 0.8325119

{{% /lectures/code %}}

## Two colleagues, two beliefs

A colleague from the ward for the very ill would have said 7 in 10, just as
firmly (invented too), which is ten imaginary patients pointing the other way. We
show both of them our data.

<figure id="fig-priors">
<img src="figures/fig-priors-1.svg" alt="Two panels. After 10 patients the two posterior curves are broad and clearly apart, centred near 45 and 65 in 100. After 302 patients both are tall, narrow and almost on top of each other, near 33 and 34." loading="lazy">
<figcaption>Figure 3: Doctor (solid) and colleague (dashed), both invented priors, after 10 and after 302 patients.</figcaption>
</figure>

After ten patients the doctor stands at
45 in 100 and the colleague at
65. The folder has 302 different patients, one row appearing
twice, and 99 of them had pain. After all of them (<a href="#fig-priors" class="quarto-xref">Figure 3</a>) the two
stand at 33 and
34, so a moderate prior has
little say once there is much data.

With little data the prior matters. Write it down before seeing results and say
where it comes from, such as earlier studies, experts asked in a
structured way or a deliberately mild choice that only rules out the absurd. Then
try other reasonable priors and report how far the answer moves, which is called a
**sensitivity analysis**.[^2] A world that the prior calls impossible stays
impossible, whatever the data say.

{{% lectures/deeper %}}
Curves that stay in their family
<!--slot-->

**The family.** The **beta** distribution with numbers \(a\) and \(b\) has a
height proportional to <span class="lc-nowrap">\(p^{a-1}(1-p)^{b-1}\).</span> The likelihood of \(k\) with
pain among \(n\) is proportional to <span class="lc-nowrap">\(p^k (1-p)^{n-k}\).</span> Multiply:

$$p^{a-1}(1-p)^{b-1} \; p^{k}(1-p)^{n-k}$$

$$= p^{a+k-1}(1-p)^{b+n-k-1}$$

That is the beta with \(a+k\) and <span class="lc-nowrap">\(b+n-k\).</span> We never needed the constant that
makes the area 1, since only one constant can do it, and it is known for every
beta. A prior that gives a posterior of its own family is called
**conjugate**. The mean of a beta is <span class="lc-nowrap">\(a/(a+b)\),</span> so

$$\frac{a+k}{a+b+n} = w \, \frac{a}{a+b} + (1-w) \, \frac{k}{n}$$

with <span class="lc-nowrap">\(w = (a+b)/(a+b+n)\).</span> The answer is a weighted average of the prior mean
and the data, and the weight of the prior falls as \(n\) grows.

**Two worlds only.**
[How a Machine Sees a Patient](/lectures/artificial-intelligence/mathematics/#believing-means-updating)
used the same rule on a test, with the two worlds diseased or not.

**What did the prior expect?** Before the data, a prior and a model together say
how often each count should turn up. This is the **prior predictive**
distribution, and looking at it before the data is a check that the prior says
what its owner means.[^3] For \(k\) of \(n\) it is

$$P(k) = \binom{n}{k} \frac{B(a+k,\, b+n-k)}{B(a, b)}$$

where \(B\) is the beta function.

The doctor's prior expected six or more with pain only
11 times in 100. That is a mild surprise, worth saying
aloud, and no reason to change the prior after the fact.

**Flat is not empty.** A flat prior on the share is not flat on the odds
<span class="lc-nowrap">\(p/(1-p)\):</span> it says that odds below 1 and odds above 1 are equally likely, but
also that odds between 0 and 1 are as likely as all the odds from 1 to
infinity. No prior is flat on every scale.

{{% lectures/code %}}

``` r
six_or_more <- function(a, b) {
  k <- 6:10
  sum(choose(10, k) * beta(a + k, b + 10 - k) / beta(a, b))
}
c(flat = six_or_more(1, 1), doctor = six_or_more(3, 7),
  colleague = six_or_more(7, 3))
```

         flat    doctor colleague 
    0.4545455 0.1149083 0.7800667 

``` r
# the counting rule against brute force, on a fine grid
grid <- seq(0.0005, 0.9995, 0.001)
h <- dbeta(grid, 3, 7) * dbinom(6, 10, grid)
max(abs(h / sum(h * 0.001) - dbeta(grid, 9, 11)))
```

    [1] 6.661338e-15

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
prior <- rbind(doctor = c(3, 7), colleague = c(7, 3))
pain <- sum(heart$exang)
none <- sum(heart$exang == 0)
few <- prior + rep(c(6, 4), each = 2)
many <- prior + rep(c(pain, none), each = 2)
rbind(ten = few[, 1] / rowSums(few),
      all = many[, 1] / rowSums(many))
```

           doctor colleague
    ten 0.4500000 0.6500000
    all 0.3269231 0.3397436

``` r
sizes <- c("After 10 patients",
           paste("After all", nrow(heart), "patients"))
curves <- do.call(rbind, lapply(1:2, function(i) {
  post <- list(few, many)[[i]]
  data.frame(
    p = p,
    height = c(dbeta(p, post[1, 1], post[1, 2]),
               dbeta(p, post[2, 1], post[2, 2])),
    who = rep(c("Doctor", "Colleague"), each = length(p)),
    size = factor(sizes[i], levels = sizes))
}))
curves$who <- factor(curves$who, c("Doctor", "Colleague"))
ggplot(curves, aes(p, height, linetype = who, colour = who)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~size, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "World: share who get pain", y = "Belief",
       colour = NULL, linetype = NULL)
```

{{% lectures/then %}}
Curves that stay in their family
{{% /lectures/then %}}
{{% /lectures/code %}}

## A walker in the fog

"You did that with a pencil," says the doctor, who doubts that every pair of curves
is so obliging. Most are not. For any single world, though, we can still work out
prior times likelihood, which is the height of the hill at one point.

Picture a walker on that hill in thick fog, who feels the height underfoot and can
probe one other spot with a stick. The walker picks a spot a random step away. If
it is higher, the walker goes there. If it is lower, the walker goes there with a
chance equal to the ratio of the heights, and otherwise stays and counts the old
spot once more.

{{% lectures/walkthrough id="2" %}}
The walker is at 5 in 10 and probes 3 in 10. Does the walker go?
<!--slot-->

1.  Find the height where the walker stands, the chance of six in ten in that world.

    0.205

2.  Find the height at the probed spot.

    0.037

3.  It is lower, so divide the new by the old.

    0.037 / 0.205 = 0.18

{{% lectures/result %}}

The walker goes down to 3 in 10 about 18 times in 100, and
otherwise stays. A step uphill is always taken.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{chance to move} = \min\left(1, \frac{h_{\text{new}}}{h_{\text{old}}}\right)$$

\(h\) is prior times likelihood at a spot.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
here <- dbinom(6, 10, 0.5) # flat prior: the likelihood
there <- dbinom(6, 10, 0.3)
c(here = here, there = there, ratio = there / here)
```

          here      there      ratio 
    0.20507812 0.03675691 0.17923369 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is the **Metropolis algorithm**, published by physicists in
1953.[^4] In the long run the walker spends time
at each place in proportion to the height there, so the footprints are draws
from the posterior. Such methods are called **Markov chain Monte Carlo**, or
MCMC.

{{% lectures/deeper %}}
The walker in a dozen lines
<!--slot-->

**No constant needed.** The posterior is \(\pi(x) = c \, h(x)\) with an unknown
<span class="lc-nowrap">\(c\).</span> The walker only uses <span class="lc-nowrap">\(\pi(y)/\pi(x) = h(y)/h(x)\),</span> where \(c\) cancels.
In big models \(c\) is the part that nobody can compute.

**Why the footprints are right.** Take two spots with <span class="lc-nowrap">\(h(y) < h(x)\),</span> and let
\(q\) be the chance of probing one from the other, the same in both directions.
Suppose the walker's whereabouts already follow <span class="lc-nowrap">\(\pi\).</span> The traffic from \(x\)
to \(y\) is

$$\pi(x) \, q \, \frac{\pi(y)}{\pi(x)} = \pi(y) \, q$$

and the traffic from \(y\) to <span class="lc-nowrap">\(x\),</span> always accepted, is also <span class="lc-nowrap">\(\pi(y)\,q\).</span> The
two flows balance for every pair, which is called **detailed balance**. So
<span class="lc-nowrap">\(\pi\),</span> once reached, stays. That the walker does reach it also needs that every
part of the hill can be got to.

**Several walkers, one story.** Throw away the first steps, the **warm-up**, in
which the start still shows. Cut each remaining path in half. Let \(W\) be the
average variance within the halves, each of length <span class="lc-nowrap">\(L\),</span> and \(B\) be \(L\)
times the variance of their means. Then

$$\hat R = \sqrt{\frac{\frac{L-1}{L} W + \frac{1}{L} B}{W}}$$

It is near 1 when the halves look alike. Vehtari and colleagues ask for less than
1.01 with at least four walkers, and compute it after replacing the draws by
their ranks, which we skip.[^5]

The good walk has \(\hat R\) = 1.000. The walkers with tiny
steps have not left their corners, and give 14.5. Stride
matters both ways: tiny steps crawl, huge ones are nearly always refused.
Neighbouring footprints are alike, so 18,000 of them are worth
far fewer independent draws, the **effective sample size**.

**Bigger hills.** [Engines such as Stan](/lectures/bayesian-statistics/computation/)
send far cleverer walkers over far larger hills, and the same course goes on to
[comparing models](/lectures/bayesian-statistics/comparison/). *Bayes Rules!* by
Johnson, Ott and Dogucu is a gentle next step,
[free to read online](https://www.bayesrulesbook.com/).

{{% lectures/code %}}

``` r
height <- function(p) {        # prior times likelihood
  if (p <= 0 || p >= 1) return(0)
  dbinom(6, 10, p)             # the flat prior is 1 everywhere
}
walk <- function(start, steps, stride = 0.2) {
  here <- start
  path <- numeric(steps)
  for (i in seq_len(steps)) {
    there <- here + rnorm(1, 0, stride)
    if (runif(1) < height(there) / height(here)) here <- there
    path[i] <- here
  }
  path
}
```

``` r
set.seed(1)
starts <- c(0.02, 0.35, 0.75, 0.98)
paths <- sapply(starts, walk, steps = 5000)
```

``` r
rhat <- function(paths) {
  L <- nrow(paths) %/% 2
  halves <- cbind(paths[1:L, ], paths[L + 1:L, ])
  W <- mean(apply(halves, 2, var))
  B <- L * var(colMeans(halves))
  sqrt(((L - 1) / L * W + B / L) / W)
}
kept <- paths[-(1:500), ]
rhat(kept)
```

    [1] 1.000221

``` r
set.seed(2) # tiny steps, short walks
short <- sapply(starts, walk, steps = 100, stride = 0.01)
rhat(short)
```

    [1] 14.45995

``` r
rbind(walkers = quantile(kept, c(0.025, 0.5, 0.975)),
      formula = qbeta(c(0.025, 0.5, 0.975), 7, 5))
```

                 2.5%       50%     97.5%
    walkers 0.3175284 0.5897936 0.8295189
    formula 0.3079047 0.5881096 0.8325119

{{% /lectures/code %}}
{{% /lectures/deeper %}}

We send four walkers, from far apart, onto the hill for six of ten with a flat
prior.

<figure id="fig-walk">
<img src="figures/fig-walk-1.svg" alt="Four traces, one below the other, of a walker's position over 100 steps. The walkers start at 2, 35, 75 and 98 percent. Each is soon inside the shaded band from 31 to 83 percent and then wanders up and down within and around it, with flat stretches where a step was refused." loading="lazy">
<figcaption>Figure 4: Simulated: four walkers, their first 100 steps. The band holds the middle 95% of the posterior.</figcaption>
</figure>

In <a href="#fig-walk" class="quarto-xref">Figure 4</a> even those who start far out soon find the hill. Let each take 5,000
steps, drop the first 500 and pile up the footprints.

<figure id="fig-draws">
<img src="figures/fig-draws-1.svg" alt="A histogram of the walkers' positions over shares from 0 to 100 percent, with a smooth curve on top. The bars follow the curve closely: a single broad hill with its top at 60 percent." loading="lazy">
<figcaption>Figure 5: Bars: where four simulated walkers stood. Line: the curve from counting. The walkers never saw it.</figcaption>
</figure>

The footprints of <a href="#fig-draws" class="quarto-xref">Figure 5</a> put the middle at 59 in 100 and the
95% range from 32 to 83, where the formula said
31 to 83. Without a formula the
first check is that several walkers agree. Walkers that end up in different places
cannot be trusted, and agreement is still no proof.

{{% lectures/code %}}

``` r
trail <- data.frame(
  step = rep(0:100, 4),
  at = as.vector(rbind(starts, paths[1:100, ])),
  who = factor(rep(paste("Walker from", percent(starts)),
                   each = 101),
               levels = paste("Walker from", percent(starts))))
ggplot(trail, aes(step, at)) +
  annotate("rect", xmin = 0, xmax = 100, fill = "#0f7981",
           ymin = qbeta(0.025, 7, 5), ymax = qbeta(0.975, 7, 5),
           alpha = 0.15) +
  geom_line(linewidth = 0.6, colour = "#161c26") +
  facet_wrap(~who, ncol = 1) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1),
                     labels = percent) +
  labs(x = "Step", y = "Where the walker stands")
```

``` r
prints <- data.frame(at = as.vector(paths[-(1:500), ]))
ggplot(prints, aes(at)) +
  geom_histogram(aes(y = after_stat(density)),
                 binwidth = 0.025, boundary = 0) +
  stat_function(fun = dbeta, args = list(7, 5), linewidth = 1) +
  scale_x_continuous(limits = c(0, 1), labels = percent) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "World: share who get pain", y = "Footprints")
```

{{% /lectures/code %}}

## The centres borrow from each other

Now the statistician's question about yesterday has an answer. Centre 23 is one of
32 in one city, and together they tell us how such centres do on average and how
much they truly differ once luck is allowed for. That is a prior that nobody had to
invent. A model with these two floors, patients inside centres and centres inside a
city, is a **hierarchical model**. Fitted here, it says what a centre is worth
before its own patients are counted.

It is worth 23 imaginary patients, 12 of them with their
pressure under control. That is 51 in 100 on average, with 95
centres in 100 between 31 and
70. Now we count as before.

{{% lectures/walkthrough id="3" %}}
What is left of 16 out of 19?
<!--slot-->

1.  Take what every centre borrows from the others, as controlled out of all.

    11.6 of 23.0

2.  Take what centre 23 has seen itself.

    16 of 19

3.  Add them, and find the share.

    (11.6 + 16) / (23.0 + 19) =
    66 in 100

{{% lectures/result %}}

Our best figure for centre 23 is 66 in 100,
well below its own 84.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
borrowed <- c(controlled = a, all = a + b)
own <- c(controlled = k[23], all = n[23])
borrowed + own
```

    controlled        all 
      27.63729   42.02945 

``` r
(borrowed + own)[[1]] / (borrowed + own)[[2]]
```

    [1] 0.6575695

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
<figure id="fig-pull">
<img src="figures/fig-pull-1.svg" alt="32 rows, one for each centre, sorted by their own share. Each has a ring at its own share and a dot nearer to the average of 51 in 100. The rings reach from 16 to 84, the dots only from 35 to 66. The longest moves are at both ends. Centre 23, at the top, moves from 84 to 66 and stays highest." loading="lazy">
<figcaption>Figure 6: Each line is a centre, from its own share (ring) to the figure that borrows from the others (dot). Brown: centre 23.</figcaption>
</figure>

Every centre in <a href="#fig-pull" class="quarto-xref">Figure 6</a> moves towards the average, the far-out ones most of all.
With
14 patients 62 in 100 of the answer is
borrowed, and with 26 patients 47. This pull
is **shrinkage**, the same caution as with a
[restaurant with two reviews](/lectures/psychological-statistics/mixed/#two-reviews-do-not-make-a-ranking)
or a [small study with a huge effect](/lectures/psychological-statistics/meta/).

"Is it still the wonderful one?" asks the doctor. Partly. It is still first, and
given the model it is better than the average centre with a probability of about
98 in 100. The probability that it is the
best of all 32 is only about 34 in 100.

{{% lectures/keynumber %}}
66 in 100
<!--slot-->

is our figure for centre 23, down from 84, with a 95%
credible interval from 51 to
79.

{{% /lectures/keynumber %}}

This is the simple version, **empirical Bayes**: we estimated the prior from the
same 32 centres and then treated it as known, so the range is a little too
narrow.

{{% lectures/deeper %}}
How centres lend patients, and what to report
<!--slot-->

**Fitting the prior.** A centre's own share is unknown. Averaged over a beta
prior, the chance of its result \(k_j\) of \(n_j\) is the prior predictive
\(P(k_j)\) from above. We chose the \(a\) and \(b\) that make all 32 results
most probable, by maximum likelihood. A rough check without a computer search:
take the variance of the 32 shares, subtract what luck alone would give, and
call the rest <span class="lc-nowrap">\(\tau^2\).</span> Then <span class="lc-nowrap">\(a+b \approx m(1-m)/\tau^2 - 1\),</span> where \(m\) is
the overall share. It gives much the same number of imaginary patients, as the
code shows.

**The same pull for a measurement.** Let centre \(j\) have a true mean
<span class="lc-nowrap">\(\theta\),</span> drawn from a bell curve with mean \(\mu\) and variance <span class="lc-nowrap">\(\tau^2\).</span>
Its observed mean \(y\) scatters around \(\theta\) with variance
<span class="lc-nowrap">\(v = s^2/n_j\).</span> Prior times likelihood has the logarithm, up to a constant,

$$-\frac{(\theta - \mu)^2}{2\tau^2} - \frac{(y - \theta)^2}{2v}$$

With <span class="lc-nowrap">\(s\),</span> \(\mu\) and \(\tau\) taken as known, this is a parabola in <span class="lc-nowrap">\(\theta\),</span> so the posterior is a bell curve again. Its
top and variance follow from collecting the terms:

$$\text{mean} = B \mu + (1 - B) y, \qquad B = \frac{v}{v + \tau^2}$$

$$\text{variance} = (1 - B) \, v$$

\(B\) is the **shrinkage factor**: the share of the gap to the average that is
given up. It is large when a centre is noisy (\(v\) large) or when centres hardly
differ (\(\tau^2\) small). Here it is for the fall in systolic pressure over the
year, in mm Hg, at centre 23.

The centre's own fall of 25.2 mm Hg becomes
21.1, with \(B\) = 0.58. By this measure it was not
even first: the largest raw fall was 27.7.

**Three checks.** First, a ready-made mixed model,
[`glmer`](/lectures/psychological-statistics/glmer/), puts the bell curve on the log odds
instead of a beta on the share. Second, centres were randomised to two
kinds of care, so we let each kind have its own average. Third, we stop
pretending that \(a\) and \(b\) are known: we give their mean and their sum a
vague prior of their own and add up over a grid.

The mixed model says 66, pulling towards the average of its own
kind of care says 67, and the full version says 64,
from 48 to 82. The middle
holds, and the range is wider once \(a\) and \(b\) are no longer treated as
known.

**Does the model make data like ours?** A **posterior predictive** check invents
new data from the fitted model and compares them with the real ones.
Here we invent 10,000 districts of 32 centres each.

The spread, the top and the bottom of the real district all lie inside what the
model produces. The model could have failed this check and did not, which still
does not prove it.

**What to report.** Kruschke's guidelines ask, in short, for: the model and each
prior with its reason; how the posterior was computed, with the checks on the
walkers and the effective sample size; the posterior's centre and interval; any
rule used to decide; how the answer changes with other priors; and code and data
that others can run.[^6] A sentence for centre 23: "With a prior
estimated from all 32 centres, the share with controlled pressure was
66% (95% credible interval
51 to
79%)."

{{% lectures/code %}}

``` r
m <- sum(k) / sum(n)
tau2 <- var(k / n) - mean(m * (1 - m) / n)
c(tau = sqrt(tau2), imaginary = m * (1 - m) / tau2 - 1)
```

           tau  imaginary 
     0.1023891 22.8431759 

``` r
falls <- ghana[!is.na(ghana$sbp_0 - ghana$sbp_12), ]
falls$fall <- falls$sbp_0 - falls$sbp_12
fall <- tapply(falls$fall, falls$centre, mean)
size <- as.vector(table(falls$centre))
s2 <- sum((falls$fall - fall[falls$centre])^2) / (sum(size) - 32)
v <- s2 / size
t2 <- var(fall) - mean(v) # true variance between centres
mu <- mean(fall)
B <- v[23] / (v[23] + t2)
pulled_fall <- B * mu + (1 - B) * fall[[23]]
c(raw = fall[[23]], mu = mu, B = B, pulled = pulled_fall)
```

          raw        mu         B    pulled 
    25.247368 18.090309  0.581958 21.082260 

``` r
theta <- seq(0, 40, 0.01) # check on a grid
h <- dnorm(theta, mu, sqrt(t2)) *
  dnorm(fall[[23]], theta, sqrt(v[23]))
sum(theta * h) / sum(h)
```

    [1] 21.08226

``` r
centre <- data.frame(id = factor(1:32), k = k, n = n)
mixed <- lme4::glmer(cbind(k, n - k) ~ 1 + (1 | id),
                     data = centre, family = binomial)
glmer_23 <- plogis(coef(mixed)$id[23, 1])

arm <- ghana$arm[!duplicated(ghana$centre)] == "nurses"
minus_arm <- function(x) {
  s <- exp(x[3])
  m <- plogis(x[1:2])[arm + 1]
  -sum(lbeta(s * m + k, s * (1 - m) + n - k) -
         lbeta(s * m, s * (1 - m)))
}
two <- optim(c(0, 0, 3), minus_arm, method = "BFGS")$par
s <- exp(two[3])
arm_23 <- (s * plogis(two[2]) + k[23]) / (s + n[23])

g <- expand.grid(m = seq(0.35, 0.65, 0.005),
                 s = exp(seq(log(3), log(1000), length.out = 80)))
w <- mapply(function(m, s) {
  sum(lbeta(s * m + k, s * (1 - m) + n - k) -
        lbeta(s * m, s * (1 - m)))
}, g$m, g$s)
w <- exp(w - max(w)) # flat prior on the mean and on log(a + b)
set.seed(4)
j <- sample(nrow(g), 1e5, replace = TRUE, prob = w)
full <- rbeta(1e5, g$s[j] * g$m[j] + k[23],
              g$s[j] * (1 - g$m[j]) + n[23] - k[23])
round(100 * c(glmer = glmer_23, by_arm = arm_23,
              full = mean(full), quantile(full, c(0.025, 0.975))))
```

     glmer by_arm   full   2.5%  97.5% 
        66     67     64     48     82 

``` r
set.seed(5)
new <- replicate(10000, {
  y <- rbinom(32, n, rbeta(32, a, b)) / n
  c(spread = sd(y), top = max(y), bottom = min(y))
})
ours <- c(sd(k / n), max(k / n), min(k / n))
round(rbind(ours = ours,
            apply(new, 1, quantile, c(0.025, 0.5, 0.975))), 2)
```

          spread  top bottom
    ours    0.15 0.84   0.16
    2.5%    0.12 0.70   0.06
    50%     0.15 0.80   0.21
    97.5%   0.19 0.94   0.32

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
minus <- function(x) {
  a <- exp(x[1])
  b <- exp(x[2])
  -sum(lchoose(n, k) + lbeta(a + k, b + n - k) - lbeta(a, b))
}
fit <- optim(c(2, 2), minus, method = "BFGS")
a <- exp(fit$par[1])
b <- exp(fit$par[2])
c(a = a, b = b, imaginary = a + b, mean = a / (a + b))
```

             a          b  imaginary       mean 
    11.6372856 11.3921648 23.0294505  0.5053219 

``` r
qbeta(c(0.025, 0.975), a, b) # where the centres lie
```

    [1] 0.3069790 0.7027885

{{% lectures/then %}}
What is left of 16 out of 19?
{{% /lectures/then %}}

``` r
pulled <- (a + k) / (a + b + n)
round(100 * range(k / n))   # raw
```

    [1] 16 84

``` r
round(100 * range(pulled))  # pulled
```

    [1] 35 66

``` r
round(100 * (a + b) / (a + b + range(n))) # borrowed share, in 100
```

    [1] 62 47

``` r
move <- data.frame(raw = 100 * k / n, pulled = 100 * pulled,
                   star = seq_along(k) == 23)
move$row <- rank(move$raw, ties.method = "first")
ggplot(move, aes(y = row, colour = star)) +
  geom_vline(xintercept = 100 * a / (a + b),
             linetype = "dashed") +
  geom_segment(aes(x = raw, xend = pulled, yend = row),
               linewidth = 0.7) +
  geom_point(aes(x = raw), shape = 1, size = 2.4, stroke = 0.9) +
  geom_point(aes(x = pulled), size = 2.4) +
  annotate("text", x = 100 * k[23] / n[23], y = 34,
           label = "centre 23", colour = "#8a4b00") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_x_continuous(limits = c(0, 100)) +
  scale_y_continuous(breaks = NULL,
                     expand = expansion(add = c(1, 2))) +
  labs(x = "Controlled, in 100", y = "Centres")
```

``` r
set.seed(3) # 100,000 draws from each centre's posterior
draws <- sapply(1:32, function(j)
  rbeta(1e5, a + k[j], b + n[j] - k[j]))
c(best = mean(max.col(draws) == 23),
  above_average = mean(draws[, 23] > a / (a + b)))
```

             best above_average 
          0.34070       0.97817 

``` r
qbeta(c(0.025, 0.975), a + k[23], b + n[23] - k[23])
```

    [1] 0.5095559 0.7913783

{{% lectures/then %}}
How centres lend patients, and what to report
{{% /lectures/then %}}
{{% /lectures/code %}}

## Nobody is moved yet

You tell the doctor that before its patients were counted we would have said
51 in 100 about centre 23, with 95 chances in 100 between
31 and 70.

{{% lectures/takeaway %}}

After 16 of 19 patients under control, our figure for centre 23 is
66 in 100. It is probably a good centre, and probably less good
than it looks.

{{% /lectures/takeaway %}}

Nothing here says *why* it does well. Chance decided which centres got nurses
trained to treat, and centre 23 is one of 16 that did. Nobody was assigned by
chance to this one, so its patients, staff or cuff may differ.

"Do I have to do it this way every time?" asks the doctor. It pays when data are
few and there is real knowledge from before, when many small groups can lend to one
another, and when no formula fits. With much data and a mild prior the answers
usually come close to those of the other kind. Experts still argue about where
priors should come from and how to choose between hypotheses, and
[looking again and again](/lectures/statistics/multiplicity/) until the posterior
pleases still raises false alarms.

Nobody will be moved on the strength of a printout. The doctor will write to centre 23 to arrange a visit, watch what they do
there and count their next patients.

[^1]: Ogedegbe, G., Plange-Rhule, J., Gyamfi, J., and others (2018). Health
    insurance coverage with or without a nurse-led task shifting strategy for
    hypertension control: A pragmatic cluster randomized trial in Ghana. *PLOS
    Medicine*, 15(5), e1002561. <https://doi.org/10.1371/journal.pmed.1002561>.
    The shares here are our own counts from its data, not the trial's analysis.

[^2]: van de Schoot, R., and others (2021). Bayesian statistics and
    modelling. *Nature Reviews Methods Primers*, 1, 1.
    <https://doi.org/10.1038/s43586-020-00001-2>. A wide overview, with priors
    and how to get them from experts.

[^3]: Gabry, J., Simpson, D., Vehtari, A., Betancourt, M., & Gelman, A.
    (2019). Visualization in Bayesian workflow. *Journal of the Royal
    Statistical Society Series A*, 182(2), 389-402.
    <https://doi.org/10.1111/rssa.12378>

[^4]: Metropolis, N., Rosenbluth, A. W., Rosenbluth, M. N., Teller,
    A. H., & Teller, E. (1953). Equation of state calculations by fast computing
    machines. *The Journal of Chemical Physics*, 21(6), 1087-1092.
    <https://doi.org/10.1063/1.1699114>. The general form: Hastings, W. K.
    (1970). *Biometrika*, 57(1), 97-109. <https://doi.org/10.1093/biomet/57.1.97>

[^5]: Vehtari, A., Gelman, A., Simpson, D., Carpenter, B., & Bürkner, P.-C.
    (2021). Rank-normalization, folding, and localization: An improved R-hat for
    assessing convergence of MCMC. *Bayesian Analysis*, 16(2), 667-718.
    <https://doi.org/10.1214/20-BA1221>

[^6]: Kruschke, J. K. (2021). Bayesian analysis reporting guidelines.
    *Nature Human Behaviour*, 5(10), 1282-1291.
    <https://doi.org/10.1038/s41562-021-01177-7>
