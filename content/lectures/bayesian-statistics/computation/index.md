---
title: From a Grid to a Skateboard
description: >-
  The doctor wants to weigh ten unknown numbers at once, and a map of them
  cannot be drawn. We build a small machine that explores what it cannot see,
  compare it with Stan, and learn how to tell when it has failed.
date: 2022-10-08T00:00:00.000Z
weight: 40
tags:
  - probability-theory
  - uncertainty
  - r
math: true
aliases:
  - /lectures/bayes/computation/
  - /lectures/bayes/computation/slide/
params:
  kind: lecture
---


Two unknown numbers can be drawn as a map with a hill on it. The doctor wants a
bigger one.

"I know more than age," the doctor says. "I have sex, chest pain, blood
pressure, cholesterol. Put them all in and draw me that."

With a level to start from and nine measurements, that is ten unknown numbers,
and no paper has ten directions. We need an
engine that finds what to believe without seeing the whole picture. We will build one and check it against the one researchers use.

## A grid draws the whole map

How does the chance of heart disease change with age? We use the 302 different patients of the folder (one record appears twice),
with the [backwards label](/lectures/biostatistics/independence/) repaired.

A chance must stay between 0 and 100 in 100, so we use an S-shaped curve, the
**logistic regression** of
[Predicting Yes or No](/lectures/biostatistics/glm/). It has two unknowns. The
**level** is how likely the disease is at the average age,
54. The **tilt** is what ten more years do to the odds,
the chance of having the disease divided by the chance of not having it. A tilt
of "times 1" would mean that age makes no difference.

What we believe before seeing a patient, the **prior**, is mild, in the spirit
of [Where Beliefs Come From](/lectures/bayesian-statistics/priors/). We expect a level between
about 5 and 95 in 100, and ten
years to multiply or divide the odds by no more than about
7.

Each pair of level and tilt then gets a height: the prior, times the chance that
this pair would produce exactly our patients (the **likelihood**). Scaled to a
total of one, the heights are the **posterior**, what to believe now.

A surveyor would map such a hill by measuring it at every crossing of a street
grid. We take 201 levels and 201 tilts and compute the height at all
40,401 crossings. This is a **grid approximation**.

<figure id="fig-grid">
<img src="figures/fig-grid-1.svg" alt="A map over two unknowns: the chance of disease at the average age across, what ten years do to the odds upwards. One round dark hill has its top near 45 in 100 and near times 1.7, with two oval contour lines around it." loading="lazy">
<figcaption>Figure 1: The posterior as a map: darker means more believable. The inner line holds half of the belief, the outer one 95%.</figcaption>
</figure>

<a href="#fig-grid" class="quarto-xref">Figure 1</a> shows a single round hill. In people, the curve puts the disease at
29 in 100 patients like ours at 40 (from 20 to
38) and 59 in 100 at 65
(50 to 67). Ten years multiply the odds by about
1.7, with a 95% **credible interval** from 1.3
to 2.2: given this prior and model, the value lies in that range
with a probability of 95%.

This describes people sent to one heart clinic, not a cause, and it takes for
granted that the risk climbs steadily.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
y <- as.numeric(heart$disease)      # 1: heart disease
x <- (heart$age - mean(heart$age)) / 10 # decades from the average
```

``` r
# log of prior times likelihood, for many pairs at once
height <- function(a, b) {
  n <- max(length(a), length(b))
  a <- rep_len(a, n)
  b <- rep_len(b, n)
  eta <- outer(rep(1, length(x)), a) + outer(x, b)
  colSums(plogis((2 * y - 1) * eta, log.p = TRUE)) +
    dnorm(a, 0, 1.5, log = TRUE) + dnorm(b, 0, 1, log = TRUE)
}
grid <- expand.grid(a = seq(-0.9, 0.55, length.out = 201),
                    b = seq(-0.05, 1.1, length.out = 201))
h <- height(grid$a, grid$b)
grid$p <- exp(h - max(h))
grid$p <- grid$p / sum(grid$p)      # the posterior
```

``` r
# middle value and 95% range of anything computed on the grid
middle <- function(v, w) {
  o <- order(v)
  approx(cumsum(w[o]) - w[o] / 2, v[o], c(0.5, 0.025, 0.975),
         ties = "ordered")$y
}
odds <- exp(middle(grid$b, grid$p)) # ten years: odds times
at <- function(age) {
  middle(plogis(grid$a + grid$b * (age - mean(heart$age)) / 10),
         grid$p)
}
rbind(odds = odds, at40 = at(40), at65 = at(65))
```

              [,1]      [,2]      [,3]
    odds 1.6615485 1.2827420 2.1896681
    at40 0.2852568 0.1997340 0.3844193
    at65 0.5883173 0.5010704 0.6720191

``` r
library(ggplot2)
# the height at which the top of the hill holds a share of belief
cut_at <- function(share) {
  s <- sort(grid$p, decreasing = TRUE)
  s[which(cumsum(s) >= share)[1]]
}
shares <- c(0.35, 0.4, 0.45, 0.5, 0.55, 0.6)
times <- c(1, 1.25, 1.5, 2, 2.5)
ggplot(grid, aes(a, b)) +
  geom_raster(aes(fill = p)) +
  geom_contour(aes(z = p), colour = "#161c26",
               breaks = c(cut_at(0.95), cut_at(0.5))) +
  scale_fill_gradient(low = "white", high = "#0f7981",
                      guide = "none") +
  scale_x_continuous(breaks = qlogis(shares),
                     labels = paste0(100 * shares, "%"),
                     expand = c(0, 0)) +
  scale_y_continuous(breaks = log(times),
                     labels = paste("x", times),
                     expand = c(0, 0)) +
  coord_cartesian(xlim = c(-0.66, 0.3), ylim = c(0.05, 0.95)) +
  labs(x = "Level: chance at the average age",
       y = "Tilt: ten years, odds times")
```

{{% /lectures/code %}}

## Ten unknowns bury the grid

The doctor wants ten directions.

{{% lectures/walkthrough id="1" %}}
How long would a grid for ten unknowns take?
<!--slot-->

1.  Give each unknown 100 possible values. Two unknowns then make

    100 x 100 = 10,000 points

2.  Each further unknown multiplies the count by 100 again. Ten make

    1 followed by 20 zeros

3.  Let a fast computer do a million points a second. It needs that many seconds:

    1 followed by 14 zeros

4.  A year has about 31.6 million seconds.

    about 3.2 million years

{{% lectures/result %}}

A grid for ten unknowns would keep our computer busy for about
3.2 million years.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{points} = m^d$$

\(m\) is the number of values for each unknown and \(d\) the number of unknowns.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
values <- 100                       # for each unknown
points <- values^c(1, 2, 10)
points
```

    [1] 1e+02 1e+04 1e+20

``` r
seconds <- points[3] / 1e6          # a million points a second
years <- seconds / (60 * 60 * 24 * 365.25)
years
```

    [1] 3168809

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

One grain of sand half a millimetre wide for each point would make a heap of
about 12 cubic kilometres. And nearly all of
that work would be wasted.

With every new direction the hill fills less of the box around it. For a
bell-shaped hill and a grid with room to spare, about 29 points
in 100 fall where the belief is when there are two unknowns.

{{% lectures/keynumber %}}
2 in 1,000
<!--slot-->

is roughly the share of grid points that fall there with ten unknowns. The rest
measure empty ground.

{{% /lectures/keynumber %}}
{{% lectures/takeaway %}}

We do not need the whole map. We need to spend our time where the belief is.

{{% /lectures/takeaway %}}

A box holds the sums.

{{% lectures/deeper %}}
The sums behind the grid
<!--slot-->

Call the level <span class="lc-nowrap">\(a\),</span> the tilt <span class="lc-nowrap">\(b\),</span> the age in decades from the average \(x_i\)
and the label \(y_i\) (1 for disease). The curve and the priors are

$$p_i = \frac{1}{1 + e^{-(a + b x_i)}}$$

$$a \sim N(0,\, 1.5^2), \quad b \sim N(0,\, 1)$$

The posterior is proportional to the prior times the likelihood:

$$\pi(a, b) \propto \text{prior} \times L(a, b)$$

$$L(a, b) = \prod_i p_i^{y_i} (1 - p_i)^{1 - y_i}$$

The code works with its logarithm, since a product of 302 chances is too small
for a computer to hold. A summary of anything, such as the chance at 65, is that
thing computed at every point and weighted by the point's share of the total.
Two checks belong to every grid: almost no weight at its edges, and the same
answer from a finer one.

For the share of a box that matters, take a bell-shaped hill in \(d\) unknowns.
Measured in standard deviations, the region that holds 99% of it is a ball of
radius <span class="lc-nowrap">\(r\),</span> where \(r^2\) is the 99% point of a chi-squared distribution with
\(d\) degrees of freedom. Its share of a box from \(-5\) to \(5\) is

$$\frac{\pi^{d/2}\, r^d}{\Gamma(d/2 + 1)\; 10^d}$$

That ball is mostly shell. In many dimensions there is so much more room away
from the top than near it that the belief sits in a ring around the top, the
**typical set**. "Where the belief is" means there.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# share of a grid reaching 5 standard deviations each way that
# lies inside the region holding 99% of a bell-shaped hill
useful <- function(d) {
  pi^(d / 2) * qchisq(0.99, d)^(d / 2) / gamma(d / 2 + 1) / 10^d
}
useful(c(1, 2, 10))
```

    [1] 0.515165861 0.289351376 0.001717409

{{% /lectures/code %}}

## Walk, one direction at a time

[What We Believed Before](/lectures/statistics/bayes/#a-walker-in-the-fog) sent
a walker over a hill in thick fog. It tries a random step, always goes uphill,
sometimes goes down, and its footprints are draws from the posterior. It never
needs the whole map.

Now give it a harder hill. Count age from birth instead of from the average:
same patients, same beliefs. But the level is now the chance at
age 0, which depends on the tilt, since a steeper curve must start lower. The
round hill turns into a thin, slanting ridge, where most random steps land far
down its side and are refused.

So try changing one unknown at a time. Hold the tilt and look only along the
levels, a single street that a grid handles easily, and draw a new level there.
Then hold that level and draw a new tilt. This is **Gibbs
sampling**.[^1] No step is ever refused.

<figure id="fig-gibbs">
<img src="figures/fig-gibbs-1.svg" alt="Three panels with contour lines and a path on each. First, a long thin slanting ridge on which a random walker has covered only a short stretch. Second, the same ridge with a path of tiny right-angled zigzags that also covers a small part. Third, a round hill on which long horizontal and vertical moves cross the whole of it." loading="lazy">
<figcaption>Figure 2: Paths from one start (dot). On the ridge both methods creep. On the round hill, one direction at a time roams freely.</figcaption>
</figure>

In <a href="#fig-gibbs" class="quarto-xref">Figure 2</a>, moving only east or north crosses the slanting ridge in tiny
zigzags, and neighbouring draws are almost the same. The **effective sample
size** is the number of independent draws that would tell us as much. We let
four chains each make 1,000 draws on the ridge and dropped the first 100. For the
walker the other 3,600 are worth about 6
independent ones, for one direction at a time
50, and on the round hill
3,500 or more.

Counting age from its average cured it. With many unknowns not every ridge can
be straightened by hand, so we want a traveller that follows one.

{{% lectures/code %}}

``` r
m <- mean(heart$age) / 10
# the same beliefs, with the level counted at birth
ridge <- function(a0, b) height(a0 + b * m, b)

walker <- function(q, steps, height, stride) {
  out <- matrix(q, steps + 1, 2, byrow = TRUE)
  h <- height(q[1], q[2])
  for (i in seq_len(steps)) {
    there <- q + rnorm(2, 0, stride)
    h_there <- height(there[1], there[2])
    if (log(runif(1)) < h_there - h) {
      q <- there
      h <- h_there
    }
    out[i + 1, ] <- q
  }
  out
}
one_at_a_time <- function(q, turns, height, streets) {
  out <- matrix(q, 2 * turns + 1, 2, byrow = TRUE)
  for (i in seq_len(2 * turns)) {
    d <- 2 - i %% 2                  # level, tilt, level, ...
    s <- streets[[d]]
    h <- if (d == 1) height(s, q[2]) else height(q[1], s)
    q[d] <- sample(s, 1, prob = exp(h - max(h))) +
      runif(1, -0.5, 0.5) * (s[2] - s[1])
    out[i + 1, ] <- q
  }
  out
}
```

``` r
# four starts along the ridge: level at birth, tilt
starts <- list(c(-0.8, 0.1), c(-5.1, 0.9),
               c(-1.8, 0.3), c(-4, 0.7))
streets <- list(seq(-6, 0, 0.05), seq(0, 1.1, 0.01))
set.seed(1)
walked <- lapply(starts, walker, 1000, ridge, stride = 0.1)
turned <- lapply(starts, one_at_a_time, 1000, ridge, streets)
# the same method with age counted from its average
round_starts <- list(c(-0.7, 0), c(0.4, 1.1),
                     c(0.4, 0), c(-0.7, 1.1))
round_streets <- list(seq(-0.9, 0.5, 0.04), seq(0, 1.1, 0.04))
round_hill <- lapply(round_starts, one_at_a_time, 1000, height,
                     round_streets)

# tilts of the four chains side by side, after 100 to settle
tilts <- function(runs, every = 1) {
  sapply(runs, function(r) {
    r[seq(1, nrow(r), every), 2][102:1001]
  })
}
worth <- c(walker = rstan::ess_bulk(tilts(walked)),
           one_at_a_time = rstan::ess_bulk(tilts(turned, 2)),
           round_hill = rstan::ess_bulk(tilts(round_hill, 2)))
round(worth)
```

           walker one_at_a_time    round_hill 
                6            51          3515 

``` r
panels <- c("Ridge: walker, 100 steps",
            "Ridge: one at a time, 50 turns",
            "Round hill: one at a time, 50 turns")
path <- function(run, rows, panel) {
  data.frame(a = run[rows, 1], b = run[rows, 2],
             panel = factor(panels[panel], panels))
}
paths <- rbind(path(walked[[3]], 1:101, 1),
               path(turned[[3]], 1:101, 2),
               path(round_hill[[3]], 1:101, 3))
# contour lines of each hill
hill <- function(a, b, f, panel) {
  g <- expand.grid(a = a, b = b)
  h <- f(g$a, g$b)
  g$z <- h - max(h)
  g$panel <- factor(panels[panel], panels)
  g
}
thin <- hill(seq(-6, 0, length.out = 241),
             seq(0, 1.05, length.out = 101), ridge, 1)
hills <- rbind(thin,
               transform(thin, panel = factor(panels[2], panels)),
               hill(seq(-0.75, 0.4, length.out = 101),
                    seq(0, 1.05, length.out = 101), height, 3))
ggplot(paths, aes(a, b)) +
  geom_contour(data = hills, aes(z = z), colour = "#9aa0a6",
               breaks = -c(8, 4.6, 2, 0.5)) +
  geom_path(colour = "#8a4b00", linewidth = 0.6) +
  geom_point(data = paths[seq(1, nrow(paths), 101), ],
             size = 3, colour = "#161c26") +
  facet_wrap(~panel, ncol = 1, scales = "free") +
  labs(x = "Level", y = "Tilt") +
  theme(axis.text = element_blank())
```

{{% /lectures/code %}}

## Push off on a skateboard

Turn the hill upside down. The most believable spot is now the bottom of a bowl,
like one in a skate park, and unbelievable values are high up its walls.

Give a skater in the bowl a push in a random direction and with a random
strength. Stop them after a while: that spot is one draw. Push again from
there. The walker felt only the height. The skater also feels the
**slope**, which turns them back from the walls and leads them along the ridge.

This is **Hamiltonian Monte Carlo**, which physicists developed in the late
1980s.[^2] A computer cannot roll smoothly, so
it takes small straight steps: feel the slope, adjust the speed, move. The whole engine fits in under thirty lines. Tried on an invented ridge with a
known answer, a **simulation**, it found that answer.

{{% lectures/deeper %}}
The skateboard in under thirty lines
<!--slot-->

Call the position <span class="lc-nowrap">\(q\),</span> here all the unknowns together, and the velocity <span class="lc-nowrap">\(v\).</span>
The total energy is height plus motion:

$$H = -\log \pi(q) + \tfrac{1}{2}\, v^{\top} v$$

One small step of length <span class="lc-nowrap">\(\varepsilon\),</span> called a **leapfrog** step, is half a
change of velocity, a whole move, and the other half:

$$v \leftarrow v + \tfrac{\varepsilon}{2}\, \nabla \log \pi(q)$$

$$q \leftarrow q + \varepsilon\, v$$

then the first line once more. The end is accepted with probability

$$\min\left(1,\; e^{H_{\text{start}} - H_{\text{end}}}\right)$$

A sampler needs the height and the slope of its hill. For our curve, with the
table \(X\) of measurements (a first column of ones for the level), the slope
is <span class="lc-nowrap">\(X^{\top}(y - p)\),</span> minus the prior's pull \(q / s^2\) towards zero.

**A test with a known answer.** Before trusting it, we run it on a hill that we
invented, so this part is a **simulation**: a bell-shaped ridge in two unknowns,
each with mean 0 and standard deviation 1, and a correlation of 0.95.

It returns a mean of -0.01, a standard deviation of
1.04 and a correlation of 0.95, close to the 0, 1 and
0.95 that we built in.

**Is it fair?** One skate costs many evaluations of the hill, one walk only one.
So give the walker as many as the skater used on the ridge.

The walker's draws are then worth about 200, and the
skateboard's 4,000. A walker that learnt the shape of
the ridge and stepped along it would do much better than ours.

{{% lectures/code %}}

``` r
# one push, rolled for n small steps
skate <- function(q, step, n, hill, v = rnorm(length(q))) {
  energy <- function() -hill$height(q) + sum(v^2) / 2
  path <- matrix(q, n + 1, length(q), byrow = TRUE)
  total <- rep(energy(), n + 1)
  g <- hill$slope(q)
  for (i in seq_len(n)) {
    v <- v + step / 2 * g              # half from the slope
    q <- q + step * v                  # roll
    g <- hill$slope(q)                 # the slope here
    v <- v + step / 2 * g              # the other half
    path[i + 1, ] <- q
    total[i + 1] <- energy()
  }
  list(q = q, path = path, total = total)
}
```

``` r
# many pushes, each from where the last one ended
skateboard <- function(q, draws, step, most, hill) {
  out <- matrix(q, draws, length(q), byrow = TRUE)
  for (i in seq_len(draws)) {
    n <- sample(round(most / 2):most, 1)
    ride <- skate(q, step, n, hill)
    rise <- ride$total[n + 1] - ride$total[1]
    if (isTRUE(log(runif(1)) < -rise)) q <- ride$q
    out[i, ] <- q
  }
  out
}
```

``` r
logistic <- function(X, spread) {  # spread: the priors' s
  list(
    height = function(q) {
      sum(plogis((2 * y - 1) * (X %*% q), log.p = TRUE)) +
        sum(dnorm(q, 0, spread, log = TRUE))
    },
    slope = function(q) {
      as.vector(crossprod(X, y - plogis(X %*% q))) - q / spread^2
    })
}
round2 <- logistic(cbind(1, x), c(1.5, 1))
# the ridge: the same hill, level counted at birth
ridge2 <- list(
  height = function(q) round2$height(c(q[1] + q[2] * m, q[2])),
  slope = function(q) {
    s <- round2$slope(c(q[1] + q[2] * m, q[2]))
    c(s[1], s[2] + m * s[1])
  })
```

``` r
S <- solve(matrix(c(1, 0.95, 0.95, 1), 2))
invented <- list(
  height = function(q) -sum(q * (S %*% q)) / 2,
  slope = function(q) -as.vector(S %*% q))
set.seed(2)
test <- skateboard(c(2, 2), 4000, 0.25, 16, invented)
known <- c(mean = mean(test[, 1]), sd = sd(test[, 1]),
           correlation = cor(test)[1, 2])
round(known, 2)
```

           mean          sd correlation 
          -0.01        1.04        0.95 

``` r
set.seed(3)
skated <- lapply(starts, skateboard, 1100, 0.03, 60, ridge2)
worth_skate <- rstan::ess_bulk(
  sapply(skated, function(r) r[-(1:100), 2]))
set.seed(4)
# the same height as ridge(), written for one spot at a time
ridge_height <- function(a0, b) {
  a <- a0 + b * m
  sum(plogis((2 * y - 1) * (a + b * x), log.p = TRUE)) -
    (a / 1.5)^2 / 2 - b^2 / 2
}
long <- lapply(starts, walker, 45000, ridge_height, stride = 0.1)
worth_long <- rstan::ess_bulk(
  sapply(long, function(r) r[-(1:100), 2]))
round(c(skateboard = worth_skate, walker_45_times = worth_long))
```

         skateboard walker_45_times 
               3968             238 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
<figure id="fig-skate">
<img src="figures/fig-skate-1.svg" alt="Contour lines of the long thin slanting ridge. Six paths, each starting where the last ended, swing from side to side of the ridge while travelling along it, and together reach over much of its length." loading="lazy">
<figcaption>Figure 3: Six pushes on the ridge. Each line is one ride, and each dot where it ended.</figcaption>
</figure>

In <a href="#fig-skate" class="quarto-xref">Figure 3</a>, six pushes travel further than all those zigzags. On this ridge,
4,000 rides are worth about 4,000 independent draws.

There is one catch. In a bowl without friction, height and speed trade places,
and the total, the **energy**, stays the same. Small straight steps only come close to
that. If the total has risen at the end of a ride, we keep the new spot only
sometimes, as the walker did with a step downhill.

{{% lectures/walkthrough id="2" %}}
Does the skater's new spot count?
<!--slot-->

1.  At the start the skater stands above the bottom of the bowl, and the push
    adds energy of motion. Height plus motion:

    1.72 + 0.36 = 2.07

2.  After 40 small steps the skater is lower and faster.

    0.79 + 1.64 = 2.43

3.  A perfect bowl would keep the total. Ours rose by

    2.43 - 2.07 = 0.35

4.  Turn the rise into a chance of keeping the new spot. No rise gives 1.

    a rise of 0.35 gives 0.70

{{% lectures/result %}}

The new spot is kept about 70 times in 100.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{chance} = \min\left(1,\; e^{-\text{rise}}\right)$$

Height is measured so that one unit up means about 2.7 times less believable.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
set.seed(8)
push <- rnorm(2)
ride <- skate(c(-1.6, 0.26), 0.03, 40, ridge2, v = push)
top <- -optim(c(-3, 0.5), function(q) -ridge2$height(q),
              method = "BFGS",
              control = list(reltol = 1e-12))$value
up <- top - c(ridge2$height(c(-1.6, 0.26)),
              ridge2$height(ride$q))   # height above the bottom
total <- ride$total[c(1, 41)] + top    # height plus motion
moving <- total - up                   # energy of motion
rise <- total[2] - total[1]
round(rbind(up, moving, total), 2)
```

           [,1] [,2]
    up     1.72 0.79
    moving 0.36 1.64
    total  2.07 2.43

``` r
exp(-rise)
```

    [1] 0.7013645

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

How long should a step be? Short steps follow the bowl closely but take many to
get anywhere. Steps that are too long overshoot, and the path loses the bowl.

<figure id="fig-energy">
<img src="figures/fig-energy-1.svg" alt="Two panels showing the change in total energy along 100 steps. With steps of 0.025 it stays within a fraction of one unit of where it began. With steps of 0.05 it climbs to thousands of units and stays there, jumping up and down." loading="lazy">
<figcaption>Figure 4: The same push with two step lengths. With the longer one the total energy leaps into the thousands.</figcaption>
</figure>

In the lower panel of <a href="#fig-energy" class="quarto-xref">Figure 4</a> the skater has flown off the walls. Such a
ride is called a **divergence**, and it is thrown away.

{{% lectures/code %}}

``` r
set.seed(11)
now <- c(-1.6, 0.26)
rides <- list()
for (i in 1:6) {
  # finer steps than in the sampler, to draw a smooth line
  ride <- skate(now, 0.01, 3 * sample(30:60, 1), ridge2)
  rides[[i]] <- data.frame(a = ride$path[, 1], b = ride$path[, 2],
                           push = i)
  now <- ride$q
}
ends <- do.call(rbind, lapply(rides, function(r) r[nrow(r), ]))
ggplot(do.call(rbind, rides), aes(a, b)) +
  geom_contour(data = thin, aes(z = z), colour = "#9aa0a6",
               breaks = -c(8, 4.6, 2, 0.5)) +
  geom_path(aes(group = push), colour = "#8a4b00",
            linewidth = 0.6) +
  geom_point(data = ends, size = 3.2, colour = "#161c26") +
  labs(x = "Level", y = "Tilt") +
  theme(axis.text = element_blank())
```

{{% lectures/then %}}
Does the skater's new spot count?
{{% /lectures/then %}}

``` r
drift <- function(step) {
  r <- skate(c(-3, 0.5), step, 100, ridge2, v = c(-0.6, 0.2))
  data.frame(n = 0:100, rise = r$total - r$total[1],
             kind = paste("Steps of", step))
}
energy <- rbind(drift(0.025), drift(0.05))
ggplot(energy, aes(n, rise)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(colour = "#8a4b00", linewidth = 0.8) +
  facet_wrap(~kind, ncol = 1, scales = "free_y") +
  labs(x = "Step along one ride", y = "Change in total energy")
```

{{% /lectures/code %}}

## Stan turns the knobs

Somebody has to choose the steps and the length of a ride. **Stan**, a
language for writing down models, does it for us.[^3] It works out the slopes
itself, tunes the steps on its first draws (the **warm-up**, then thrown away),
and ends a ride when the path turns back.

We need not even write in Stan. The package `brms` does that from a line that
reads almost like "disease depends on age".[^4] Preparing the program takes
about a minute, drawing then takes seconds.

{{% lectures/table %}}
<div class="table-scroll">

| Method        | Odds times | 95% interval | In 100 at 65 |
|:--------------|-----------:|-------------:|-------------:|
| Grid          |       1.66 | 1.28 to 2.19 |           59 |
| One at a time |       1.67 | 1.28 to 2.17 |           59 |
| Skateboard    |       1.66 | 1.28 to 2.18 |           59 |
| Stan          |       1.65 | 1.29 to 2.19 |           59 |

</div>
<!--slot-->
Ten more years of age, computed four ways: the answers differ by little or nothing.
{{% /lectures/table %}}

The grid is the yardstick, with no luck in it. The three random methods land on
it.

Now for the doctor. Age and eight more measurements go in, each counted
in typical steps (standard deviations) so that they can be compared.

<figure id="fig-ten">
<img src="figures/fig-ten-1.svg" alt="Nine horizontal intervals on a scale of odds multipliers. Well to the right of 1: male sex, no chest pain and the ST dip. Well to the left: a higher highest heart rate. Fasting sugar sits on 1. Age, blood pressure, cholesterol and pain in exercise lean right, age, pressure and cholesterol with intervals that reach below 1." loading="lazy">
<figcaption>Figure 5: Nine of the ten unknowns, each as a middle value and a 95% credible interval (the tenth is the level). Right of the line: disease more often.</figcaption>
</figure>

<a href="#fig-ten" class="quarto-xref">Figure 5</a> shows each direction by itself: patients who differ in that one
measurement and are alike in the other eight. Our own skateboard, run on the
same ten unknowns, agrees with Stan: no estimate differs by more than 0.007 on the model's own scale.

These are patterns among patients sent to one clinic, not causes. Those who came
without chest pain had the disease more often. That does not make pain
protective: each patient had some reason to be sent.

{{% lectures/deeper %}}
A Stan program, line by line
<!--slot-->

The same model, written by hand. It serves any number of unknowns.

- `data` lists what Stan is given, with the type and the limits of each.
- `parameters` lists the unknowns. These are the directions of the hill.
- `model` adds up the height: each `~` line adds the logarithm of a prior or
  of the likelihood. `bernoulli_logit` turns \(X\beta\) into a chance by the
  logistic curve.

The largest difference from `brms` in an average is 0.004. To see
what `brms` wrote, call `stancode(fit)`. It centres the columns of \(X\) first,
so its prior on the level is a prior at the average patient. Our columns are
centred already, which is why the two programs agree.

**Saving the minute.** The program that `brms` writes for this kind of model
does not depend on the number of unknowns. So we fitted the ten with
`update(..., recompile = FALSE)`, without compiling again.

{{% lectures/code %}}

``` r
program <- "
data {
  int<lower=0> N;                  // patients
  int<lower=1> K;                  // unknowns
  matrix[N, K] X;                  // measurements, ones first
  array[N] int<lower=0, upper=1> y; // disease
  vector<lower=0>[K] spread;       // of the priors
}
parameters {
  vector[K] beta;                  // what we do not know
}
model {
  beta ~ normal(0, spread);        // prior
  y ~ bernoulli_logit(X * beta);   // likelihood
}
"
compiled <- rstan::stan_model(model_code = program)
by_hand <- rstan::sampling(
  compiled, refresh = 0, chains = 4, iter = 2000, cores = 1,
  seed = 9,
  data = list(N = length(y), K = 10, X = X10, y = y,
              spread = c(1.5, rep(1, 9))))
program10 <- rstan::summary(by_hand, pars = "beta")$summary
gap2 <- max(abs(program10[, "mean"] - stan10[, "Estimate"]))
gap2
```

    [1] 0.003637428

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
suppressPackageStartupMessages(library(brms))
two_data <- data.frame(y = y, decades = x)
fit <- brm(
  y ~ decades, data = two_data, family = bernoulli(),
  prior = c(prior(normal(0, 1.5), class = Intercept),
            prior(normal(0, 1), class = b)),
  chains = 4, iter = 2000, cores = 1, seed = 5,
  refresh = 0, silent = 2
)
fixef(fit)
```

                Estimate Est.Error       Q2.5     Q97.5
    Intercept -0.1878469 0.1172589 -0.4129182 0.0332919
    decades    0.5100380 0.1380677  0.2519944 0.7833314

``` r
# the skateboard on the round hill
set.seed(6)
quick <- lapply(round_starts, skateboard, 1100, 0.1, 16, round2)
draws <- list(
  turns = do.call(rbind, lapply(round_hill, function(r) {
    r[seq(203, 2001, 2), ]
  })),
  skate = do.call(rbind,
                  lapply(quick, function(r) r[-(1:100), ])),
  stan = as.matrix(fit)[, c("b_Intercept", "b_decades")]
)
summarise <- function(d) {
  o <- exp(quantile(d[, 2], c(0.5, 0.025, 0.975)))
  p <- plogis(d[, 1] + d[, 2] * (65 - mean(heart$age)) / 10)
  c(o, median(p))
}
four <- rbind(grid = c(odds, at(65)[1]),
              t(sapply(draws, summarise)))
colnames(four) <- c("odds", "low", "high", "at65")
round(four, 2)
```

          odds  low high at65
    grid  1.66 1.28 2.19 0.59
    turns 1.67 1.28 2.17 0.59
    skate 1.66 1.28 2.18 0.59
    stan  1.65 1.29 2.19 0.59

``` r
ten <- data.frame(
  age = heart$age, male = heart$sex,
  no_pain = as.numeric(heart$cp == 0),
  pressure = heart$trestbps, cholesterol = heart$chol,
  sugar = heart$fbs, heart_rate = heart$thalach,
  exercise_pain = heart$exang, st_dip = heart$oldpeak)
ten <- as.data.frame(scale(ten))  # in standard deviations
ten$y <- y
# the same kind of model: reuse the compiled program
big <- update(
  fit, formula. = y ~ age + male + no_pain + pressure +
    cholesterol + sugar + heart_rate + exercise_pain + st_dip,
  newdata = ten, recompile = FALSE, chains = 4, iter = 2000,
  cores = 1, seed = 7, refresh = 0, silent = 2
)
stan10 <- fixef(big)
round(stan10, 2)
```

                  Estimate Est.Error  Q2.5 Q97.5
    Intercept        -0.22      0.16 -0.54  0.10
    age               0.21      0.19 -0.15  0.59
    male              0.92      0.19  0.56  1.30
    no_pain           0.94      0.17  0.62  1.29
    pressure          0.28      0.17 -0.05  0.64
    cholesterol       0.30      0.17 -0.03  0.63
    sugar             0.00      0.16 -0.33  0.31
    heart_rate       -0.59      0.21 -1.01 -0.19
    exercise_pain     0.38      0.18  0.04  0.74
    st_dip            0.74      0.19  0.37  1.10

``` r
# our own sampler on the same ten unknowns
X10 <- cbind(1, as.matrix(ten[, 1:9]))
hill10 <- logistic(X10, c(1.5, rep(1, 9)))
set.seed(8)
own <- do.call(rbind, lapply(1:4, function(i) {
  skateboard(rnorm(10, 0, 0.5), 1100, 0.1, 20, hill10)[-(1:100), ]
}))
gap <- max(abs(colMeans(own) - stan10[, "Estimate"]))
gap
```

    [1] 0.006512011

``` r
names9 <- c("Age", "Male sex", "No chest pain", "Blood pressure",
            "Cholesterol", "Fasting sugar", "Highest heart rate",
            "Pain in exercise", "ST dip in ECG")
nine <- data.frame(
  what = factor(names9, rev(names9)),
  mid = stan10[-1, "Estimate"],
  low = stan10[-1, "Q2.5"], high = stan10[-1, "Q97.5"])
ratios <- c(0.5, 1, 2, 4)
ggplot(nine, aes(mid, what)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = what),
               linewidth = 0.9, colour = "#0f7981") +
  geom_point(size = 3) +
  scale_x_continuous(breaks = log(ratios),
                     labels = paste("x", ratios)) +
  labs(x = "One typical step: odds times", y = NULL)
```

{{% lectures/then %}}
A Stan program, line by line
{{% /lectures/then %}}
{{% /lectures/code %}}

## Did the engine run?

Draws arrive whether or not they can be trusted, so we start four chains in
different places. If each has explored the hill, their paths overlap.

<figure id="fig-trace">
<img src="figures/fig-trace-1.svg" alt="Two panels of four traces each over 200 draws. In the upper panel the four lines drift slowly and stay mostly apart. In the lower panel all four jump quickly over the same band and cover one another." loading="lazy">
<figcaption>Figure 6: The tilt in four chains, one colour each. Above, chains that have not met. Below, chains that tell one story.</figcaption>
</figure>

The upper panel of <a href="#fig-trace" class="quarto-xref">Figure 6</a> shows the zigzags. Three checks put numbers on
it.

- **R-hat** compares how far apart the chains are with how far each one roams.
  It is 1 when they agree. A common demand is below 1.01.[^5] For the upper
  chains it is 1.84.
- **Effective sample size**: the same authors ask for at least 400.
- **Divergences**: even a few warn that the skater could not follow some part
  of the hill, so that the answer may be off.[^6]

{{% lectures/walkthrough id="3" %}}
Can we trust Stan's run on the ten unknowns?
<!--slot-->

1.  Count the rides that flew out of the bowl.

    divergences: 0

2.  Take the worst R-hat of the ten unknowns, and hold it against 1.01.

    1.002 is below 1.01

3.  Take the smallest effective sample size, and hold it against 400.

    at least 2,900

{{% lectures/result %}}

All three checks pass: the engine explored this model's hill well.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
check <- function(fit) {
  nuts <- nuts_params(fit)
  table <- summary(fit)$fixed
  diverged <- nuts$Value[nuts$Parameter == "divergent__"]
  c(divergences = sum(diverged),
    rhat = max(table$Rhat),
    ess = min(table$Bulk_ESS, table$Tail_ESS))
}
checks <- check(big)
checks
```

    divergences        rhat         ess 
       0.000000    1.002206 2931.873876 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That is easy to read as "the model is right". It says no such thing. Our
two-unknown model passes too, and it insists that risk keeps climbing with age.
Of our patients aged 56 to 65,
62 in 100 have the disease. Of the
33 older ones, 48 in 100 do.
Chance in a small group, or a curve of the wrong shape? No check of the engine
can tell. That needs [a model that fakes data](/lectures/bayesian-statistics/checking/).

{{% lectures/takeaway %}}

A clean report says the engine explored the hill we built. It does not say that
we built the right hill.

{{% /lectures/takeaway %}}

A last box is for your own runs.

{{% lectures/deeper %}}
Running it yourself: settings, warnings and what to report
<!--slot-->

**The call.** `brm()` needs a formula, data, a `family` (`bernoulli()` for yes
or no) and priors; `default_prior()` lists what there is to set. We used
`chains = 4`, `iter = 2000` (half of it warm-up), `cores = 1`, a `seed`, and
`refresh = 0` with `silent = 2` to keep it quiet.

**R-hat and effective sample size.** The simple R-hat is in
[What We Believed Before](/lectures/statistics/bayes/). Stan's version, by
Vehtari and colleagues, first replaces the draws by their ranks and also looks
at the tails. With
\(N\) draws in all and \(\rho_t\) the correlation between draws \(t\) apart,

$$N_{\text{eff}} = \frac{N}{1 + 2 \sum_{t=1}^{\infty} \rho_t}$$

It can exceed \(N\) when neighbours tend to fall on opposite sides of the
middle. `neff_ratio(fit)` gives <span class="lc-nowrap">\(N_{\text{eff}} / N\).</span>

**When a check fails.**

- Divergences: ask for smaller steps with
  `control = list(adapt_delta = 0.99)`. If they stay, the model needs a
  stronger prior or to be written another way.
- High R-hat or a small effective sample size: run longer, and look at the
  traces. Chains that sit apart usually point at the model.
- Rides that hit the longest length allowed (`max_treedepth`): slow, though not
  wrong by itself.

**What to report.** "Disease was modelled by logistic regression on age, with a
normal prior of mean 0 and standard deviation 1.5 on the intercept and 1 on the
slope, fitted with `brms` in Stan (4 chains of 2,000 draws, half discarded).
All R-hat values were below 1.01 and there were no divergences. Each ten years
of age multiplied the odds by 1.65 (95% credible
interval 1.29 to 2.19)."

{{% lectures/code %}}

``` r
round(rbind(two = check(fit), ten = check(big)), 3)
```

        divergences  rhat      ess
    two           0 1.001 2634.828
    ten           0 1.002 2931.874

``` r
round(range(neff_ratio(big)), 2)
```

    [1] 0.43 0.90

``` r
rstan::get_num_max_treedepth(big$fit)
```

    [1] 0

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
early <- sapply(turned, function(r) r[seq(3, 401, 2), 2])
rhat_bad <- rstan::Rhat(early)
rhat_bad
```

    [1] 1.835551

``` r
kinds <- c("One at a time, on the ridge", "Stan")
stan4 <- as.array(fit)[1:200, , "b_decades"]
trace <- data.frame(
  draw = rep(1:200, 8), tilt = c(early, stan4),
  chain = factor(rep(rep(1:4, each = 200), 2)),
  kind = factor(rep(kinds, each = 800), kinds))
ggplot(trace, aes(draw, tilt, colour = chain)) +
  geom_line(linewidth = 0.4) +
  facet_wrap(~kind, ncol = 1) +
  scale_colour_manual(
    values = c("#0f7981", "#8a4b00", "#161c26", "#9aa0a6"),
    guide = "none") +
  scale_y_continuous(breaks = log(c(1, 1.5, 2, 2.5)),
                     labels = paste("x", c(1, 1.5, 2, 2.5))) +
  labs(x = "Draw", y = "Tilt: ten years, odds times")
```

{{% lectures/then %}}
Can we trust Stan's run on the ten unknowns?
{{% /lectures/then %}}
{{% lectures/then %}}
Running it yourself: settings, warnings and what to report
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> I cannot draw you ten unknowns, but I can explore them. The engine's checks are
> clean. Its answer is only as good as the model I gave it.

"Fine," says the doctor. "The engine runs. What do we drive?"

Something simpler than a yes or no: how blood pressure rises with age, and what
that means for one patient, in
[A Line with a Doubt](/lectures/bayesian-statistics/regression/).

[^1]: Gelfand, A. E., & Smith, A. F. M. (1990). Sampling-based approaches
    to calculating marginal densities. *Journal of the American Statistical
    Association*, 85(410), 398-409.
    <https://doi.org/10.1080/01621459.1990.10476213>. It reviews the Gibbs
    sampler beside two other methods.

[^2]: Duane, S., Kennedy, A. D., Pendleton, B. J., & Roweth, D. (1987).
    Hybrid Monte Carlo. *Physics Letters B*, 195(2), 216-222.
    <https://doi.org/10.1016/0370-2693(87)91197-X>. The history is told in
    Betancourt (2017), <https://arxiv.org/abs/1701.02434>.

[^3]: Carpenter, B., Gelman, A., Hoffman, M. D., and others (2017). Stan: A
    probabilistic programming language. *Journal of Statistical Software*,
    76(1). <https://doi.org/10.18637/jss.v076.i01>

[^4]: Bürkner, P.-C. (2017). brms: An R package for Bayesian multilevel
    models using Stan. *Journal of Statistical Software*, 80(1).
    <https://doi.org/10.18637/jss.v080.i01>

[^5]: Vehtari, A., Gelman, A., Simpson, D., Carpenter, B., & Bürkner,
    P.-C. (2021). Rank-normalization, folding, and localization: An improved
    R-hat for assessing convergence of MCMC. *Bayesian Analysis*, 16(2),
    667-718. <https://doi.org/10.1214/20-BA1221>

[^6]: Betancourt, M. (2017). *A conceptual introduction to Hamiltonian
    Monte Carlo*. arXiv:1701.02434. <https://arxiv.org/abs/1701.02434>
