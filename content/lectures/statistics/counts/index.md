---
title: One Child, Thirty Others
description: >-
  An average of just under one infection a child hides that two in three
  infected nobody. Counts need their own models, which let chances differ and
  show when an interval is far too sure of itself.
date: 2021-01-23T00:00:00.000Z
weight: 130
tags:
  - regression
  - probability-theory
  - epidemiology
  - r
math: true
params:
  kind: lecture
---


The doctor has written one sentence about measles and is rather pleased with
it. "Each sick child infected about one other."

It has reached your desk at the heart clinic, and [the statistician
upstairs](/lectures/statistics/variation/) will want to know what it rests on.
The answer is a register from Hagelloch, a German village, where measles went
round in 1861.[^1] It lists 188 children in
69 families, and 12 of
them died. For nearly every child it also names the one who probably passed the
disease on. Nobody saw measles pass, and the sources were worked out long
afterwards, so read each one as "probably".

The sentence comes from 184 infections shared over
188 children, which makes 0.98. **The
statistician**, reading upside down, says, "Show me the child who infected
one."

There are 21 such children. But 126
infected nobody, and one child is the likely source for 30
others. The average was bound to be near one, since a child catches measles only
once ([Who Gave It to
Whom?](/lectures/community-epidemiology/transmission/) says why). It says very
little about how the infections were shared, which was very unevenly.

{{% lectures/code %}}

``` r
measles <- read.csv("../../data/measles.csv")
# how many others each child is the likely source of
infected <- tabulate(measles$infector, nbins = nrow(measles))
c(children = length(infected), infections = sum(infected),
  mean = mean(infected), variance = var(infected))
```

       children  infections        mean    variance 
    188.0000000 184.0000000   0.9787234   6.9086358 

``` r
table(infected)
```

    infected
      0   1   2   3   4   6   7   8  30 
    126  21  16  12   6   2   3   1   1 

{{% /lectures/code %}}

## What luck alone would do

Luck alone would let some children infect more than others. Picture one sick child among 100 healthy ones, each with a small
chance, 1 in 100, of catching it from this child, whatever happens to the rest.
A computer can play this 10,000 times.

In 37 of 100 runs nobody catches it, in
36 one child does, in 19 two do. What
many small and separate chances produce is the **Poisson distribution**.

One number, the average, settles its whole shape. The **variance** (the average
squared distance from the mean) comes out equal to the mean, here
1.00 and 1.01. So a Poisson model is a
promise that the two are equal.

The doctor guesses that the measles children fit it, with the same expected
number, 0.98, for each and only luck between them.

{{% lectures/walkthrough id="1" %}}
If all children were alike, how many would infect nobody?
<!--slot-->

1.  The Poisson chance of a count of zero is *e* (about 2.718) raised to minus
    the average.

    *e*<sup>−0.98</sup> = 0.376

2.  Take that share of all the children.

    0.376 × 188 =
    71

{{% lectures/result %}}

Luck among equals would leave about 71 children
who infected nobody. The record has 126.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$P(Y = 0) = e^{-\lambda}$$

\(Y\) is the count for one child and \(\lambda\) its expected value.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
m <- mean(infected)
c(share = exp(-m), children = length(infected) * exp(-m))
```

         share   children 
     0.3757905 70.6486188 

``` r
dpois(0, m) # the same from R's own Poisson
```

    [1] 0.3757905

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
<figure id="fig-poisson">
<img src="figures/fig-poisson-1.svg" alt="Bar chart of how many others each child infected, from 0 to 8 and 9 or more, with dots for the Poisson. The bar at zero stands at 126, far above its dot near 71. At one and two the dots, near 69 and 34, stand far above the bars. From four on the bars are small but real, and the dots lie on the floor." loading="lazy">
<figcaption>Figure 1: Bars: the children of Hagelloch. Dots: what the Poisson expects from children who are all alike.</figcaption>
</figure>

<a href="#fig-poisson" class="quarto-xref">Figure 1</a> shows far more zeros than luck allows, too few ones and twos, and a
tail that should not be there. The variance is 6.9, about
7 times the mean, so these children break
the Poisson's promise.

{{% lectures/code %}}

``` r
set.seed(1)
# a made-up child, 100 others, each with a chance of 1 in 100
caught <- rbinom(10000, size = 100, prob = 0.01)
table(caught)
```

    caught
       0    1    2    3    4    5    6    7 
    3675 3624 1868  655  155   21    1    1 

``` r
c(mean = mean(caught), variance = var(caught))
```

         mean  variance 
    1.0063000 0.9955599 

{{% lectures/then %}}
If all children were alike, how many would infect nobody?
{{% /lectures/then %}}

``` r
library(ggplot2)
made <- factor(c(0:8, "9+"), levels = c(0:8, "9+"))
seen <- tabulate(pmin(infected, 9) + 1, nbins = 10)
m <- mean(infected)
poisson_n <- 188 * c(dpois(0:8, m), 1 - ppois(8, m))
counts <- data.frame(made, seen, poisson_n)
ggplot(counts, aes(made, seen)) +
  geom_col(aes(fill = "Children seen"), width = 0.75) +
  geom_point(aes(y = poisson_n, shape = "Poisson expects"),
             colour = "#8a4b00", size = 3.2) +
  scale_fill_manual(values = "#0f7981", name = NULL) +
  scale_shape_manual(values = 16, name = NULL) +
  guides(fill = guide_legend(order = 1), shape = guide_legend(order = 2)) +
  labs(x = "Others one child infected", y = "Children")
```

{{% /lectures/code %}}

## Some children had more chances

The Poisson assumed equal chances. But one child falls ill early, in a full
classroom, and another near the end, when nearly everybody around has had it.

We can build a village like that on the computer, in two steps. First every
child gets an expected number of their own, close to zero for most and large for
a few. Then Poisson luck works on each child's number.

In one such made-up village, 125 of 188 infect nobody and the busiest
child infects 15.

Counts that spread more than the Poisson allows are **overdispersed**. When the
expected numbers follow the lopsided curve used above (a gamma curve), the counts
follow the **negative binomial** distribution. Its two numbers are the average
and a dial called **k**. A large k means nearly equal chances, the Poisson again.
A small k means very unequal ones.

<figure id="fig-nb">
<img src="figures/fig-nb-1.svg" alt="The same bar chart with triangles for the negative binomial. The triangle at zero sits on the bar at 126. The other triangles fall off gently and stay close to the bars, out to a small one for 9 or more. No child infected five, though the model expects about 3." loading="lazy">
<figcaption>Figure 2: The same bars. Triangles: a negative binomial with k = 0.25, fitted to the children.</figcaption>
</figure>

The best k for these children is 0.25. With it the model expects
126 children who infect
nobody, and <a href="#fig-nb" class="quarto-xref">Figure 2</a> follows the rest reasonably well too.

The fifth of the children who infected most account for about
85 of every 100 infections. No child is to blame for that.
The model says that chances differed and is silent about why. The child with 30 is the likely source
for 26 of 29 classmates, and whoever rebuilt the chain had many
possible sources to choose among. The number may tell more about a school
class than about a child.

Unequal chances also change what an outbreak does. Suppose one sick child arrives where everybody can catch it, and each case
infects 3 others on average, a number we pick. The chain can still die by chance.

If all cases are alike, that happens about 6 times in
100. With k at 0.25, about 67 times. A small k
means outbreaks that mostly fizzle and now and then explode, as Lloyd-Smith and
colleagues described for several infections.[^2]

{{% lectures/deeper %}}
Where the two counts come from, and when a chain dies
<!--slot-->

**The Poisson.** Let \(Y\) count successes in \(n\) independent tries, each with
chance <span class="lc-nowrap">\(p = \lambda / n\):</span>

$$P(Y = y) = \binom{n}{y} p^y (1-p)^{n-y}$$

Regroup the factors:

$$\begin{aligned} & P(Y = y) = \\
& \quad \frac{n (n-1) \cdots (n-y+1)}{n^y} \\
& \quad \cdot \frac{\lambda^y}{y!} \\
& \quad \cdot \Big(1 - \frac{\lambda}{n}\Big)^{n-y} \end{aligned}$$

Let \(n\) grow with \(\lambda\) fixed. The first fraction goes to 1. The last
factor is <span class="lc-nowrap">\((1 - \lambda/n)^n\),</span> which goes to <span class="lc-nowrap">\(e^{-\lambda}\),</span> times
<span class="lc-nowrap">\((1 - \lambda/n)^{-y}\),</span> which goes to 1:

$$P(Y = y) \to \frac{\lambda^y e^{-\lambda}}{y!}$$

The variance, <span class="lc-nowrap">\(np(1-p) = \lambda (1 - \lambda/n)\),</span> goes to the mean
<span class="lc-nowrap">\(\lambda\).</span>

**The mixture.** Now let each child's rate \(\Lambda\) be drawn from a gamma
distribution with mean \(\mu\) and shape <span class="lc-nowrap">\(k\),</span> whose variance is <span class="lc-nowrap">\(\mu^2/k\),</span>
and let \(Y\) be Poisson with mean <span class="lc-nowrap">\(\Lambda\).</span> The variance splits into luck
around a child's own rate, plus differences between the rates:

$$\begin{aligned} \operatorname{Var}(Y)
&= E[\operatorname{Var}(Y \mid \Lambda)] \; + \\
& \qquad \operatorname{Var}(E[Y \mid \Lambda]) \\
&= E[\Lambda] + \operatorname{Var}(\Lambda) \\
&= \mu + \frac{\mu^2}{k} \end{aligned}$$

For the probabilities, average the Poisson probability over the gamma curve,
whose density is

$$g(\lambda) = \frac{(k/\mu)^k}{\Gamma(k)} \,
\lambda^{k-1} e^{-k \lambda / \mu}$$

$$P(Y = y) = \int_0^\infty
\frac{e^{-\lambda} \lambda^y}{y!} \, g(\lambda) \, d\lambda$$

Collecting the powers of \(\lambda\) leaves a gamma integral:

$$\begin{aligned}
& \int_0^\infty \lambda^{y+k-1} e^{-\lambda (1 + k/\mu)} \, d\lambda \\
& \quad = \frac{\Gamma(y+k)}{(1 + k/\mu)^{y+k}} \end{aligned}$$

Tidying up gives

$$\begin{aligned} P(Y = y) = {} & \frac{\Gamma(y+k)}{\Gamma(k) \, y!} \\
& \cdot \Big(\frac{k}{k+\mu}\Big)^{k} \\
& \cdot \Big(\frac{\mu}{k+\mu}\Big)^{y} \end{aligned}$$

This is the negative binomial. For \(y = 0\) it is <span class="lc-nowrap">\((1 + \mu/k)^{-k}\).</span>

The curve's variance is 4.7, the children's
6.9. Matching mean and variance alone gives
k = 0.16. The likelihood, which weighs the whole
shape ([Which World Fits?](/lectures/statistics/likelihood/)), gives
0.25, with a standard error of 0.05. Without the
one child it gives 0.32. The standard
error treats the children as independent draws from one curve. They are not:
early cases had more children left to infect. So read that error as rough, and
probably too small.

**Dying out.** A chain dies if the chain of every child infected by the first one
dies. With \(q\) the chance of dying and \(y\) such children, independent of each
other, that chance is <span class="lc-nowrap">\(q^y\).</span> Averaging over <span class="lc-nowrap">\(y\):</span>

$$q = G(q)$$

$$G(q) = E(q^Y)$$

$$G(q) = \Big(1 + \frac{R (1-q)}{k}\Big)^{-k}$$

\(G\) is the **probability generating function** and \(R\) the mean number
infected. \(q = 1\) always solves the equation. When \(R > 1\) there is one
smaller solution, and that is the answer. When \(R \le 1\) every chain dies.

The values for k = 1 and k = 0.16 are the ones Lloyd-Smith and colleagues quote
(0.33 and 0.76). The sum assumes that every case draws from the same
curve, independently, and that nobody runs out of people to infect.

{{% lectures/code %}}

``` r
rbind(binomial = dbinom(0:3, 10000, 0.98 / 10000),
      poisson = dpois(0:3, 0.98))
```

                  [,1]      [,2]      [,3]       [,4]
    binomial 0.3752931 0.3678233 0.1802330 0.05887012
    poisson  0.3753111 0.3678049 0.1802244 0.05887330

``` r
set.seed(3)
rate <- rgamma(1e5, shape = k, rate = k / m)
y <- rpois(1e5, rate)
rbind(simulated = c(var(y), mean(y == 0)),
      formula = c(m + m^2 / k, (1 + m / k)^-k))
```

                  [,1]      [,2]
    simulated 4.689786 0.6699700
    formula   4.739012 0.6691067

``` r
# k matched to mean and variance alone
m^2 / (var(infected) - m)
```

    [1] 0.1615369

``` r
# the probabilities by hand, and R's own
j <- 0:3
rbind(by_hand = gamma(j + k) / (gamma(k) * factorial(j)) *
        (k / (k + m))^k * (m / (k + m))^j,
      built_in = dnbinom(j, size = k, mu = m))
```

                  [,1]     [,2]       [,3]       [,4]
    by_hand  0.6691067 0.135247 0.06732633 0.04015075
    built_in 0.6691067 0.135247 0.06732633 0.04015075

``` r
# without the child with 30
glm.nb(infected[-big] ~ 1)$theta
```

    [1] 0.3200932

``` r
# play 4,000 outbreaks; stop one at 100 cases in a generation
set.seed(4)
fizzles <- function(k) {
  cases <- 1
  while (cases > 0 && cases < 100)
    cases <- sum(rnbinom(cases, size = k, mu = 3))
  cases == 0
}
rbind(k = c(0.16, k, 1),
      formula = sapply(c(0.16, k, 1), function(k) dies(3, k)),
      played = sapply(c(0.16, k, 1),
        function(k) mean(replicate(4000, fizzles(k)))))
```

                 [,1]      [,2]      [,3]
    k       0.1600000 0.2547410 1.0000000
    formula 0.7621883 0.6658784 0.3333331
    played  0.7572500 0.6600000 0.3270000

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(2)
# step 1: an expected number for each of 188 made-up children
expected <- rgamma(188, shape = 0.25, rate = 0.25)
# step 2: luck
made_up <- rpois(188, expected)
table(made_up)
```

    made_up
      0   1   2   3   4   5   6   7   8   9  14  15 
    125  26  10   8   7   2   3   2   2   1   1   1 

``` r
library(MASS)
negbin <- glm.nb(infected ~ 1)
k <- negbin$theta
c(mean = exp(coef(negbin))[[1]], k = k, se = negbin$SE.theta)
```

          mean          k         se 
    0.97872340 0.25474096 0.04981091 

``` r
188 * dnbinom(0, size = k, mu = mean(infected))
```

    [1] 125.7921

``` r
counts$negbin_n <- 188 * c(dnbinom(0:8, size = k, mu = m),
  1 - pnbinom(8, size = k, mu = m))
ggplot(counts, aes(made, seen)) +
  geom_col(aes(fill = "Children seen"), width = 0.75) +
  geom_point(aes(y = negbin_n, shape = "Negative binomial"),
             colour = "#8a4b00", size = 3.2) +
  scale_fill_manual(values = "#0f7981", name = NULL) +
  scale_shape_manual(values = 17, name = NULL) +
  guides(fill = guide_legend(order = 1), shape = guide_legend(order = 2)) +
  labs(x = "Others one child infected", y = "Children")
```

``` r
# chance that a chain from one case dies out: solve q = G(q)
dies <- function(R, k) {
  G <- function(q) (1 + R * (1 - q) / k)^-k
  uniroot(function(q) G(q) - q, c(0, 0.999))$root
}
c(alike = dies(3, 1e6), unequal = dies(3, k))
```

         alike    unequal 
    0.05952037 0.66587839 

{{% lectures/then %}}
Where the two counts come from, and when a chain dies
{{% /lectures/then %}}
{{% /lectures/code %}}

## A line that multiplies

The clinic also wants to know how often people with heart disease need to be
seen. The folder never recorded visits, but a large US household survey recorded how often each
person visited a doctor or other health provider in an office in 2022, and
whether they had ever been told that they had coronary heart disease.[^3] We
take 17,264 real adults, count each one once and ignore the survey's
weights, so we speak of these people, not of the US.

Adults told of heart disease made 12.6 visits on average, the
others 7.3. But they are also older, and age alone brings more
visits.

We want a line that holds age and sex equal, as in [One Model
Underneath](/lectures/statistics/linear-model/). A straight line for a count can
dip below zero. So the line is drawn for the **logarithm** of the expected count,
and each thing we know about a person then *multiplies* that count. The scatter
around it is taken to be Poisson. This is **Poisson regression**, and the
logarithm is its **link**, the bridge between the line and the average.

At equal age and sex, adults with heart disease visit
1.33 times as often, and a number of this kind is called a
**rate ratio**. Ten more years of
age multiply the visits by 1.19, and being a man by
0.69.

{{% lectures/walkthrough id="2" %}}
What does a ratio do to two women's visits?
<!--slot-->

1.  For a woman of 45 without heart disease the line expects this many visits a
    year.

    7.3

2.  With heart disease, multiply by the ratio.

    7.3 × 1.33 =
    9.6

3.  At 65 the starting number is higher.

    10.3 × 1.33 =
    13.7

{{% lectures/result %}}

The same ratio adds 2.4 visits a year at 45
and 3.4 at 65.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\log \mu = \beta_0 + \beta_1 h + \beta_2 a + \beta_3 s$$

\(\mu\) is the expected number of visits, \(h\) is 1 with heart disease, \(a\) is
age and \(s\) is 1 for a man. The ratio is <span class="lc-nowrap">\(e^{\beta_1}\).</span>

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

One ratio for all ages is a simplification. The raw ratio is
2.4 under 50 and
1.2 from 65 on. It is also only an association,
since going to doctors is how people get told of heart disease.

{{% lectures/code %}}

``` r
meps <- read.csv("../../data/meps.csv")
adults <- meps[which(meps$age >= 18 & !is.na(meps$heart)), ]
nrow(adults)
```

    [1] 17264

``` r
aggregate(visits ~ heart, data = adults, FUN = mean)
```

      heart    visits
    1     0  7.295739
    2     1 12.591213

``` r
pois <- glm(visits ~ heart + age + sex, family = poisson,
               data = adults) # sex: 1 male, 0 female
round(exp(coef(pois)), 3)
```

    (Intercept)       heart         age         sex 
          3.281       1.328       1.018       0.686 

{{% /lectures/code %}}

## The Poisson is far too sure

For the ratio of 1.33 the Poisson model leaves
1.30 to
1.35 plausible (a 95% confidence
interval). A range that narrow is only as good as the Poisson's promise, so we
have to check it.

{{% lectures/keynumber %}}
22 times
<!--slot-->

as much scatter around the line as the Poisson promises.

{{% /lectures/keynumber %}}

The zeros tell the same. The Poisson expects about
5 adults in 1,000 to make no visit, and
240 in 1,000 made none.

<figure id="fig-visits">
<img src="figures/fig-visits-1.svg" alt="A histogram of visits a year, highest at zero with about one adult in four, then falling steadily with a long tail. The Poisson line starts near zero, rises to a hump around five or six visits and drops to the floor by twenty. The negative binomial line falls with the bars from zero onwards." loading="lazy">
<figcaption>Figure 3: Visits in a year (bars, up to 30; 5 in 100 adults had more). The Poisson line misses both ends. The negative binomial line follows the bars.</figcaption>
</figure>

The Poisson treats every visit as a separate event. Visits come in bunches, such as one
complaint and then five follow-ups. A person with 40 visits is not 40 pieces of
evidence, so the data know less than the Poisson thinks.

There are three common repairs.[^4] **Quasi-Poisson** keeps the line and
stretches every standard error by the square root of the scatter. **Robust
standard errors** keep the line too, and measure the scatter from how far people
actually fall from it. The **negative binomial** replaces the Poisson.

{{% lectures/walkthrough id="3" %}}
How wide is the interval once we admit the scatter?
<!--slot-->

1.  On the log scale the ratio 1.33 is 0.283, with a
    Poisson standard error of 0.0096.

2.  The scatter is 22.4 times too large. Stretch the standard error by
    its square root.

    0.0096 × 4.73 =
    0.045

3.  Go 1.96 of those to each side, then undo the logarithm.

    0.283 ± 1.96 × 0.045

{{% lectures/result %}}

The interval now runs from 1.22 to
1.45, far wider than the Poisson's.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$e^{\hat\beta \pm 1.96 \, \text{SE} \sqrt{\hat\phi}}$$

\(\hat\phi\) is the measured scatter, 1 if the Poisson is right.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
est <- coef(pois)[["heart"]]
se <- sqrt(vcov(pois)["heart", "heart"])
c(log_ratio = est, se = se, stretched = se * sqrt(phi))
```

      log_ratio          se   stretched 
    0.283349209 0.009550175 0.045186080 

``` r
exp(est + c(-1.96, 1.96) * se * sqrt(phi))
```

    [1] 1.215049 1.450508

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/table %}}
<div class="table-scroll">

| Method            | Ratio | 95% interval | Error, times |
|:------------------|------:|-------------:|-------------:|
| Poisson           |  1.33 | 1.30 to 1.35 |          1.0 |
| Quasi-Poisson     |  1.33 | 1.22 to 1.45 |          4.7 |
| Robust errors     |  1.33 | 1.22 to 1.45 |          4.7 |
| Negative binomial |  1.37 | 1.25 to 1.50 |          4.9 |

</div>
<!--slot-->
Heart disease and visits, equal age and sex. Last column: the standard error as a multiple of the Poisson's.
{{% /lectures/table %}}

The negative binomial gives a slightly different ratio, because it gives less
weight to people who are expected to visit often.

{{% lectures/takeaway %}}

At equal age and sex, adults told of heart disease made
1.33 times as many visits. Every method finds more visits, and
the Poisson's standard error was about 5 times
too small.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Testing the scatter, and choosing a repair
<!--slot-->

**A test.** If the Poisson is right and the expected counts are not tiny,
\(X^2 = \sum (y - \mu)^2 / \mu\) is roughly chi-squared with \(n - p\) degrees of
freedom, so \(\hat\phi = X^2 / (n - p)\) is near 1. With small counts, regress
\(((y - \mu)^2 - y) / \mu\) on \(\mu\) instead: under the Poisson its average is
zero, and a slope above zero points to a variance of <span class="lc-nowrap">\(\mu + \alpha \mu^2\).</span>

**Robust errors** use each person's own miss in the middle of a "sandwich":

$$\hat V = B \Big( \sum_i (y_i - \mu_i)^2 x_i x_i^\top \Big) B$$

with <span class="lc-nowrap">\(B = (X^\top W X)^{-1}\).</span> They assume independent people, not any
particular variance. Members of one household are not independent, and we have
not allowed for that or for the survey's design.

**Linear or quadratic.** Quasi-Poisson says the variance is <span class="lc-nowrap">\(\phi \mu\),</span> a
straight line. The negative binomial says <span class="lc-nowrap">\(\mu + \mu^2/k\),</span> a curve. The two
give different weights to large and small counts, so their estimates can differ,
sometimes a lot. Ver Hoef and Boveng explain why, and plot the variance against
the mean to help choose.[^5]

<figure id="fig-variance">
<img src="figures/fig-variance-1.svg" alt="Twenty dots for groups with mean visits from about 2 to 13 and variances from about 30 to 305, rising with the mean. A line where variance equals mean runs far below them. The quasi-Poisson line runs through the dots. The negative binomial line is steeper, below the dots where visits are few." loading="lazy">
<figcaption>Figure 4: Adults in 20 groups by expected visits: the variance in each group against its mean, on log scales. The Poisson line is far below.</figcaption>
</figure>

In <a href="#fig-variance" class="quarto-xref">Figure 4</a> the groups with few visits lie nearer the straight line. There
the negative binomial expects too little spread, so neither curve is the last
word.

**A rootogram** shows fit count by count. Each bar is the square root of the
number seen, hung from the square root of the number expected. A bar that stops
above zero means the model expects too many; one that crosses zero, too few.

<figure id="fig-root">
<img src="figures/fig-root-1.svg" alt="Two panels of bars hanging from a curve. In the Poisson panel bars reach far below the zero line at none to two visits, stop well above it from about four to fourteen, and cross it again slightly beyond about twenty. In the negative binomial panel nearly all bars end close to the zero line." loading="lazy">
<figcaption>Figure 5: Hanging rootograms, 0 to 30 visits. Above, the Poisson; below, the negative binomial.</figcaption>
</figure>

**Unequal watching.** If person \(i\) is watched for \(t_i\) years, then
<span class="lc-nowrap">\(E(Y_i) = t_i \lambda_i\),</span> where \(\lambda_i\) is the rate per year, so

$$\log E(Y_i) = \log t_i + x_i^\top \beta$$

The term <span class="lc-nowrap">\(\log t_i\),</span> with its coefficient fixed at 1, is the **offset**. With
no columns at all the model returns events divided by person-years, here deaths
among US adults followed for years ([Eleven Years
Later](/lectures/community-epidemiology/cohort/)).

{{% lectures/code %}}

``` r
X2 <- sum((adults$visits - mu)^2 / mu)
c(X2 = X2, df = df.residual(pois),
  p = pchisq(X2, df.residual(pois), lower.tail = FALSE))
```

          X2       df        p 
    386391.4  17260.0      0.0 

``` r
extra <- ((adults$visits - mu)^2 - adults$visits) / mu
summary(lm(extra ~ 0 + mu))$coefficients
```

       Estimate Std. Error t value     Pr(>|t|)
    mu 2.367896  0.1707318 13.8691 1.668642e-43

``` r
group <- cut(rank(mu, ties.method = "first"), 20)
vm <- data.frame(mean = tapply(adults$visits, group, mean),
                 var = tapply(adults$visits, group, var))
at <- seq(min(vm$mean), max(vm$mean), length.out = 50)
kinds <- c("Poisson", "Quasi-Poisson", "Neg. binomial")
curves <- data.frame(mean = rep(at, 3),
  var = c(at, phi * at, at + at^2 / nb$theta),
  model = factor(rep(kinds, each = 50), levels = kinds))
ggplot(vm, aes(mean, var)) +
  geom_point(size = 2.2, colour = "#161c26") +
  geom_line(data = curves, linewidth = 0.9,
            aes(colour = model, linetype = model)) +
  scale_colour_manual(values = c("grey50", "#0f7981", "#8a4b00"),
                      name = NULL) +
  scale_linetype_manual(values = c("13", "solid", "52"),
                        name = NULL) +
  scale_x_log10() + scale_y_log10() +
  labs(x = "Mean visits", y = "Variance")
```

``` r
n <- nrow(adults)
obs <- sqrt(n * seen_v / 100)
root <- data.frame(lines_v, obs = rep(obs, 2),
                   exp = sqrt(n * lines_v$share / 100))
root$model <- factor(root$model,
  levels = c("Poisson", "Negative binomial"))
ggplot(root) +
  geom_rect(aes(xmin = visits - 0.4, xmax = visits + 0.4,
                ymin = exp - obs, ymax = exp), fill = "#b4b7ba") +
  geom_line(aes(visits, exp), colour = "#8a4b00") +
  geom_hline(yintercept = 0) +
  facet_wrap(~model, ncol = 1) +
  labs(x = "Visits in the year", y = "Square root of adults")
```

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$years <- cohort$months / 12
cohort <- cohort[cohort$years > 0, ]
rate <- glm(died ~ offset(log(years)), family = poisson,
            data = cohort)
c(model = exp(coef(rate))[[1]],
  by_hand = sum(cohort$died) / sum(cohort$years))
```

         model    by_hand 
    0.01726478 0.01726478 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# squared misses, each over the variance the Poisson promises
mu <- fitted(pois)
phi <- sum((adults$visits - mu)^2 / mu) / df.residual(pois)
phi
```

    [1] 22.38652

``` r
c(seen = mean(adults$visits == 0), poisson = mean(dpois(0, mu)))
```

           seen     poisson 
    0.240210843 0.005176153 

``` r
library(MASS)
nb <- glm.nb(visits ~ heart + age + sex, data = adults)
n_visits <- 0:30
share <- function(p)
  sapply(n_visits, function(y) 100 * mean(p(y)))
seen_v <- share(function(y) adults$visits == y)
lines_v <- data.frame(
  visits = rep(n_visits, 2),
  share = c(share(function(y) dpois(y, mu)),
    share(function(y) dnbinom(y, nb$theta, mu = fitted(nb)))),
  model = rep(c("Poisson", "Negative binomial"), each = 31))
ggplot(lines_v, aes(visits, share)) +
  geom_col(data = data.frame(visits = n_visits, share = seen_v),
           fill = "#b4b7ba", width = 0.8) +
  geom_line(aes(colour = model, linetype = model),
            linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      name = NULL) +
  scale_linetype_manual(values = c("solid", "42"), name = NULL) +
  labs(x = "Visits in the year", y = "Adults (%)")
```

{{% lectures/then %}}
How wide is the interval once we admit the scatter?
{{% /lectures/then %}}

``` r
# robust ("sandwich") standard error, by hand
X <- model.matrix(pois)
V <- vcov(pois)
robust <- V %*% crossprod(X * (adults$visits - mu)) %*% V
fits <- rbind(
  poisson = c(coef(pois)[["heart"]], se),
  quasi = c(coef(pois)[["heart"]], se * sqrt(phi)),
  robust = c(coef(pois)[["heart"]],
             sqrt(robust["heart", "heart"])),
  negbin = c(coef(nb)[["heart"]],
             sqrt(vcov(nb)["heart", "heart"])))
repairs <- data.frame(
  ratio = exp(fits[, 1]),
  low = exp(fits[, 1] - 1.96 * fits[, 2]),
  high = exp(fits[, 1] + 1.96 * fits[, 2]),
  times_se = fits[, 2] / se)
round(repairs, 2)
```

            ratio  low high times_se
    poisson  1.33 1.30 1.35     1.00
    quasi    1.33 1.22 1.45     4.73
    robust   1.33 1.22 1.45     4.66
    negbin   1.37 1.25 1.50     4.86

{{% lectures/then %}}
Testing the scatter, and choosing a repair
{{% /lectures/then %}}
{{% /lectures/code %}}

## Going at all, and going often

The doctor keeps looking at the tall bar at zero in <a href="#fig-visits" class="quarto-xref">Figure 3</a>. "A quarter
made no visit," the doctor says. "Surely they need a model of their own. Some
people never go."

"Look before you add," says the statistician. The negative binomial expects
25 adults in 100 with no
visit, and there are 24. The doctor takes
that as settled. "In total," says the statistician. "Now look at who they are."

<figure id="fig-zeros">
<img src="figures/fig-zeros-1.svg" alt="Two panels, without and with heart disease, each with three age groups, showing the share with no visit, dots as seen and triangles as the model says. Without heart disease the dots fall with age from 37 in 100 to 9, while the triangles fall much less. With heart disease the dots lie at 17, 10 and 5 in 100, each well left of its triangle." loading="lazy">
<figcaption>Figure 6: Share with no visit at all. The negative binomial gets the total right and several of the groups wrong.</figcaption>
</figure>

Of those with heart disease, 7 in 100 made no visit, and the model
says 18. In <a href="#fig-zeros" class="quarto-xref">Figure 6</a> errors in one group cancel errors in
another, so the total comes out right.

So the doctor was asking two things, whether a person goes at all and, for those
who go, how often. A **hurdle model** takes them one at a time. A [logistic
regression](/lectures/biostatistics/glm/) deals with any visit, and then a negative
binomial deals with those who went, adjusted for the fact that they cannot have
zero. [Spending
is split the same way](/lectures/health-economics/expenditure/).

Take two women of 65. Without heart disease, 89 in 100 are
expected to make at least one visit, and those who go make about
12. With it, 95 in 100 go, and they make about
15. Heart disease goes with going at all and with going more.

A related **zero-inflated** model supposes that some people could never have a
visit and that others merely had none this year. Which of the two to use depends
on which account makes sense for the people concerned.

The hurdle's first part misses none of the six groups by more than
2 in 100.

{{% lectures/deeper %}}
The two parts written out, and the zero-inflated cousin
<!--slot-->

Let \(\pi\) be the chance of any visit and \(f\) a negative binomial with mean
\(\mu\) and dial <span class="lc-nowrap">\(k\).</span> The **hurdle** model is

$$P(Y = 0) = 1 - \pi$$

$$P(Y = y) = \pi \, \frac{f(y)}{1 - f(0)}, \quad y > 0$$

The likelihood is a product of a part with only \(\pi\) and a part with only
\(\mu\) and <span class="lc-nowrap">\(k\),</span> so the two can be fitted separately. That is why `glm()` and a
few lines for the cut-off count are enough; the package `pscl` does it in one
call (see Zeileis and colleagues). Mind that \(\mu\) is the mean before cutting off zero. Those who
go have mean <span class="lc-nowrap">\(\mu / (1 - f(0))\).</span>

The **zero-inflated** model mixes a group of certain zeros, a share <span class="lc-nowrap">\(\omega\),</span>
with an ordinary count:

$$P(Y = 0) = \omega + (1 - \omega) f(0)$$

$$P(Y = y) = (1 - \omega) f(y), \quad y > 0$$

Its two parts share the zeros, so they must be fitted together. It can only add
zeros to what \(f\) gives. A hurdle can also remove them.

How much better is the hurdle here? Compare by AIC, which is
\(-2 \log L + 2 \times\) the number of fitted numbers (lower is better).

The hurdle's AIC is lower by 1,083. A sentence for a
paper: "At equal age and sex, adults told of coronary heart disease had higher
odds of any office-based visit (odds ratio 2.22, 95% CI
1.73 to 2.84) and, if they visited, more visits (ratio
of underlying means 1.32, 1.19 to
1.46; unweighted, hurdle negative binomial)." A lower AIC says
that it describes these data better. It does not say that two decisions are how
people behave.

{{% lectures/code %}}

``` r
aic_hurdle <- AIC(goes) + 2 * often$value + 2 * 5
c(negbin = AIC(nb), hurdle = aic_hurdle)
```

      negbin   hurdle 
    101178.7 100096.1 

``` r
round(exp(rbind(first = coef(goes)[2],
                second = often$par[2])), 2)
```

           heart
    first   2.22
    second  1.32

``` r
se2 <- sqrt(diag(solve(often$hessian)))[2]
round(exp(often$par[2] + c(-1.96, 1.96) * se2), 2)
```

    [1] 1.19 1.46

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
band <- cut(adults$age, c(17, 49, 64, 85),
            labels = c("18 to 49", "50 to 64", "65 and over"))
told <- factor(adults$heart, labels =
  c("No heart disease", "Heart disease"))
p0 <- dnbinom(0, size = nb$theta, mu = fitted(nb))
nil <- aggregate(
  cbind(seen = 100 * (adults$visits == 0), model = 100 * p0),
  by = list(band = band, told = told), FUN = mean)
nil
```

             band             told      seen    model
    1    18 to 49 No heart disease 36.863624 29.66264
    2    50 to 64 No heart disease 20.624409 23.67984
    3 65 and over No heart disease  9.257999 20.16904
    4    18 to 49    Heart disease 16.981132 23.70189
    5    50 to 64    Heart disease  9.545455 20.59634
    6 65 and over    Heart disease  5.426357 17.44854

``` r
ggplot(nil, aes(y = band)) +
  geom_point(aes(seen, shape = "Seen"), size = 3.5) +
  geom_point(aes(model, shape = "Negative binomial"),
             colour = "#8a4b00", size = 3.5) +
  scale_shape_manual(values = c(17, 16), name = NULL) +
  facet_wrap(~told, ncol = 1) +
  scale_y_discrete(limits = rev) +
  xlim(0, 45) +
  labs(x = "Adults with no visit (%)", y = NULL)
```

``` r
# part 1: any visit at all
adults$any <- adults$visits > 0
goes <- glm(any ~ heart + age + sex, family = binomial,
            data = adults)
# part 2: how many, among those who went (zero cut off)
went <- adults[adults$any, ]
W <- model.matrix(~ heart + age + sex, went)
minus_loglik <- function(p) {
  mu <- exp(drop(W %*% p[1:4]))
  size <- exp(p[5])
  -sum(dnbinom(went$visits, size, mu = mu, log = TRUE) -
         log1p(-dnbinom(0, size, mu = mu)))
}
often <- optim(c(coef(nb), log(nb$theta)), minus_loglik,
               method = "BFGS", hessian = TRUE)
# two women of 65, without and with heart disease
two <- data.frame(heart = 0:1, age = 65, sex = 0)
go <- predict(goes, two, type = "response")
mu65 <- exp(drop(model.matrix(~ heart + age + sex, two) %*%
                   often$par[1:4]))
size <- exp(often$par[5])
if_go <- mu65 / (1 - dnbinom(0, size, mu = mu65))
rbind(go_at_all = go, visits_if_go = if_go)
```

                          1          2
    go_at_all     0.8863647  0.9453149
    visits_if_go 11.9304110 15.0772375

``` r
# no visit at all, by group, as the hurdle's first part sees it
nil$hurdle <- aggregate(100 * (1 - fitted(goes)),
  by = list(band, told), FUN = mean)$x
nil
```

             band             told      seen    model    hurdle
    1    18 to 49 No heart disease 36.863624 29.66264 36.836440
    2    50 to 64 No heart disease 20.624409 23.67984 18.862683
    3 65 and over No heart disease  9.257999 20.16904 10.994936
    4    18 to 49    Heart disease 16.981132 23.70189 16.854078
    5    50 to 64    Heart disease  9.545455 20.59634  9.805161
    6 65 and over    Heart disease  5.426357 17.44854  5.361238

{{% lectures/then %}}
The two parts written out, and the zero-inflated cousin
{{% /lectures/then %}}
{{% /lectures/code %}}

## One recipe behind them all

Each model here needed a **distribution** for the scatter, a **line** that adds up
what we know, and a **link** that connects the line to the average.
That is a **generalised linear model**, which [logistic
regression](/lectures/biostatistics/glm/) already introduced.

{{% lectures/table id="tbl-recipe" %}}
<div class="table-scroll">

| What you have      | Scatter                      | The line is for |
|:-------------------|:-----------------------------|:----------------|
| a blood pressure   | bell curve                   | the mean        |
| ill or not         | coin toss                    | log-odds        |
| a count            | Poisson or negative binomial | log of the mean |
| a bill, above zero | gamma                        | log of the mean |

</div>
<!--slot-->
Table 1: One recipe, chosen by what was measured.
{{% /lectures/table %}}

The first row is the straight line of [One Model
Underneath](/lectures/statistics/linear-model/), the last how [health care bills are modelled](/lectures/health-economics/expenditure/).
Nelder and Wedderburn showed in 1972 that one method of computing serves a whole
family of such models.[^6]

{{% lectures/deeper %}}
One algorithm for all of them
<!--slot-->

Write the distribution of one outcome as

$$f(y) = \exp\Big\{ \frac{y \theta - b(\theta)}{\phi} + c(y, \phi) \Big\}$$

Then the mean is \(\mu = b'(\theta)\) and the variance <span class="lc-nowrap">\(\phi \, V(\mu)\),</span> with
<span class="lc-nowrap">\(V(\mu) = b''(\theta)\).</span> For the Poisson <span class="lc-nowrap">\(V(\mu) = \mu\),</span> for a yes or no
<span class="lc-nowrap">\(\mu(1-\mu)\),</span> for a negative binomial with known \(k\) it is
<span class="lc-nowrap">\(\mu + \mu^2/k\).</span>

With the line \(\eta = x^\top \beta\) and <span class="lc-nowrap">\(\eta = g(\mu)\),</span> the chain rule gives
the slope of the log likelihood, the **score**:

$$U(\beta) = \sum_i \frac{y_i - \mu_i}{\phi \, V(\mu_i)} \,
\frac{d\mu_i}{d\eta_i} \, x_i$$

Its expected curvature is <span class="lc-nowrap">\(X^\top W X / \phi\),</span> where

$$W_{ii} = \frac{(d\mu_i / d\eta_i)^2}{V(\mu_i)}$$

One Newton step with that curvature can be rearranged into a weighted least
squares fit of a **working response**:

$$z_i = \eta_i + \frac{y_i - \mu_i}{d\mu_i / d\eta_i}$$

$$\beta_{\text{new}} = (X^\top W X)^{-1} X^\top W z$$

Repeat until nothing moves. This is **iteratively reweighted least squares**.

Ten lines, two different models, the answers of `glm()`. When the link is the
natural one for the distribution (log for counts, logit for yes or no),
<span class="lc-nowrap">\(d\mu/d\eta = V(\mu)\),</span> and the score shrinks to <span class="lc-nowrap">\(X^\top (y - \mu) / \phi\):</span> at
the fit, what is left over is unrelated to every column. The dispersion
\(\phi\) cancels out of the step, which is why quasi-Poisson has the same
coefficients as Poisson.

{{% lectures/code %}}

``` r
irls <- function(X, y, family) {
  eta <- rep(family$linkfun(mean(y)), length(y))
  for (step in 1:25) {
    mu <- family$linkinv(eta)
    d <- family$mu.eta(eta)        # slope of mu in eta
    w <- d^2 / family$variance(mu) # weights
    z <- eta + (y - mu) / d        # working response
    beta <- solve(crossprod(X, w * X), crossprod(X, w * z))
    eta <- drop(X %*% beta)
  }
  drop(beta)
}
round(rbind(ours = irls(X, adults$visits, poisson()),
            glm = coef(pois)), 5)
```

         (Intercept)   heart     age      sex
    ours     1.18809 0.28335 0.01763 -0.37755
    glm      1.18809 0.28335 0.01763 -0.37755

``` r
round(rbind(ours = irls(X, adults$any, binomial()),
            glm = coef(goes)), 5)
```

         (Intercept)   heart    age      sex
    ours    -0.50709 0.79579 0.0394 -0.57767
    glm     -0.50709 0.79579 0.0394 -0.57767

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## The sentence, rewritten

The statistician's advice for any count is to ask whether the variance equals the
mean, and if not, to widen the errors or change the distribution. Then see
whether the zeros land on the right people.

The doctor goes back to the measles, strikes out "about one other" and takes some
trouble over what goes underneath. "Of 188 children, 126 are
recorded as the probable source of nobody, and one as the probable source of
30. The average is just under one, and a negative binomial with k
about 0.25 describes how unevenly they were shared. The sources were
worked out afterwards, and nothing here says that any child was to blame."

[^1]: The record of Albert Pfeilsticker (1863), with sources worked out
    by Heike Oesterle (1992), as distributed in the R package outbreaks.

[^2]: Lloyd-Smith, J. O., Schreiber, S. J., Kopp, P. E., & Getz, W. M.
    (2005). Superspreading and the effect of individual variation on disease
    emergence. *Nature*, 438, 355-359. <https://doi.org/10.1038/nature04153>

[^3]: Agency for Healthcare Research and Quality. Medical Expenditure Panel
    Survey, 2022 full year file (HC-243), <https://meps.ahrq.gov>. For
    statistical use only.

[^4]: Zeileis, A., Kleiber, C., & Jackman, S. (2008). Regression models
    for count data in R. *Journal of Statistical Software*, 27(8).
    <https://doi.org/10.18637/jss.v027.i08>

[^5]: Ver Hoef, J. M., & Boveng, P. L. (2007). Quasi-Poisson vs. negative
    binomial regression: how should we model overdispersed count data?
    *Ecology*, 88(11), 2766-2772. <https://doi.org/10.1890/07-0043.1>

[^6]: Nelder, J. A., & Wedderburn, R. W. M. (1972). Generalized linear
    models. *Journal of the Royal Statistical Society, Series A*, 135(3),
    370-384. <https://doi.org/10.2307/2344614>
