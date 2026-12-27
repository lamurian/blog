---
title: The Shape of Chance
description: >-
  The doctor holds out a pen and asks you to draw chance. Three pictures do it:
  a bar for each count, an area under a curve, and a running total that can be
  read forwards and backwards.
date: 2020-11-14T00:00:00.000Z
weight: 30
tags:
  - probability-theory
  - descriptive-statistics
  - r
math: true
params:
  kind: lecture
---


"Draw me chance," says the doctor, and holds out a pen.

The statistician upstairs keeps saying that our numbers could have come out
otherwise. The pile of team averages in
[Two Honest Teams](/lectures/statistics/variation/) was one picture of that.
The doctor can live with one chance at a time, and now wants all of them at
once, on one sheet of paper. **How do you draw chance itself?**

## A list is not a drawing

In 1861 measles swept through Hagelloch, a German village. The records say who
probably infected each sick child, so we can count how many others each child
passed it on to. A number that chance decides, like this one, is a **random
variable**. The obvious way to draw it is to write down what can happen.

The list reads: 0, 1, 2, 3, 4, 6, 7, 8, 30. It puts
"nobody" and "thirty others" side by side, as if one were as likely as the
other.

So give each value a bar, as tall as its chance. Pick one of the 188
children by lot: 126 of them infected nobody, a chance of
67 in 100. One child infected 30, a chance
of about 0.5 in 100.

<figure id="fig-pmf">
<img src="figures/fig-pmf-1.svg" alt="Bar chart from 0 to 30 others infected. One very tall bar at 0, about 67 percent. Bars near 11 percent at 1 and below 10 percent at 2, 3 and 4, tiny bars at 6, 7 and 8, and one tiny bar far out at 30." loading="lazy">
<figcaption>Figure 1: The chance that a child picked from the 188 infected a given number of others. All the bars together make 100%.</figcaption>
</figure>

<a href="#fig-pmf" class="quarto-xref">Figure 1</a> is a drawing of chance. Its name is the **probability mass function**,
or **PMF**: a rule that puts a chance on every value. Think of one whole unit of
chance, cut into lumps and set down on the values.

It answers "how often exactly this?", and shows that the average,
0.98 others a child, describes few of them. A bar for
each value works because we can count the values. What about a measurement?

{{% lectures/code %}}

``` r
measles <- read.csv("../../data/measles.csv")
# one entry a child: how many others name them as the source
source_child <- factor(measles$infector, levels = measles$case)
infected <- as.vector(table(source_child))
sort(unique(infected))
```

    [1]  0  1  2  3  4  6  7  8 30

``` r
table(infected)
```

    infected
      0   1   2   3   4   6   7   8  30 
    126  21  16  12   6   2   3   1   1 

``` r
values <- 0:max(infected)
pmf <- as.vector(table(factor(infected, levels = values))) /
  length(infected)
sum(pmf)
```

    [1] 1

``` r
library(ggplot2)
bars <- data.frame(others = values, chance = pmf)
ggplot(bars, aes(others, chance)) +
  geom_col(width = 0.8, colour = NA) +
  annotate("text", x = 1.2, y = 0.6, hjust = 0,
           label = sprintf("%.0f in 100\ninfected nobody",
                           100 * pmf[1])) +
  annotate("text", x = 30.5, y = 0.1, hjust = 1,
           label = "one child\ninfected 30") +
  scale_y_continuous(labels = percent) +
  labs(x = "Others infected by one child", y = "Chance")
```

{{% /lectures/code %}}

## Nobody has a heart rate of exactly 150

Our folder holds the highest heart rate that each patient reached in an
exercise test, in beats a minute. One row appears twice, so we have
302 different patients.[^1]

How many reached exactly 150? The folder says 7. But it
records whole beats, so a 150 stands for anything from about 149.5 to 150.5.
Measured to three decimals, we would expect nobody at 150.000.

Take the bell-shaped **normal** curve with our
patients' average, 150, and standard deviation (roughly the typical
distance from the average), 23. Ask it for narrower and narrower
windows around 150.

{{% lectures/table %}}
<div class="table-scroll">

| Window around 150 | Chance | Chance per beat |
|:------------------|-------:|----------------:|
| 10 beats          |    17% |           1.73% |
| 1 beat            |   1.7% |           1.74% |
| 0.1 beat          |  0.17% |           1.74% |
| 0.01 beat         | 0.017% |           1.74% |

</div>
<!--slot-->
The chance shrinks with the window. The chance per beat stays put.
{{% /lectures/table %}}

At no width at all there is no chance left. What survives the shrinking is the
chance *per beat*, so draw that. A histogram can, if each bar's *area* is the
share of patients in it. Narrow bars need far more patients than we have, so we
make them up from the model.

<figure id="fig-bins">
<img src="figures/fig-bins-1.svg" alt="Three histograms stacked with the same bell curve drawn over each. The top one, of 302 real patients in wide bars, follows the curve roughly and leans to the right. The middle one, of 10,000 simulated patients, follows it closely. The bottom one, of a million simulated patients in very narrow bars, is indistinguishable from the curve." loading="lazy">
<figcaption>Figure 2: Area is chance. Top: our patients. Below: patients simulated from the normal curve, more of them in narrower bars, until the tops trace the curve.</figcaption>
</figure>

The curve in <a href="#fig-bins" class="quarto-xref">Figure 2</a> is a **probability density function**, or **PDF**. The
chance of a value between two points is the area under the curve between them,
and the whole area is one. Its height, the **density**, says how thickly chance
lies near a value.

So a single exact value has chance zero, though some value does turn up. In the
clinic, "exactly 150" means a window, and a window has an area.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
rate <- heart$thalach # highest heart rate in the exercise test
nrow(heart)
```

    [1] 302

``` r
sum(rate == 150)
```

    [1] 7

``` r
m <- mean(rate)
s <- sd(rate)
c(mean = m, sd = s)
```

         mean        sd 
    149.56954  22.90353 

``` r
width <- c(10, 1, 0.1, 0.01)
chance <- pnorm(150 + width / 2, m, s) -
  pnorm(150 - width / 2, m, s)
data.frame(width, chance, per_beat = chance / width)
```

      width      chance   per_beat
    1 10.00 0.172780031 0.01727800
    2  1.00 0.017413918 0.01741392
    3  0.10 0.001741529 0.01741529
    4  0.01 0.000174153 0.01741530

``` r
set.seed(10)
groups <- list(rate, rnorm(1e4, m, s), rnorm(1e6, m, s))
widths <- c(20, 5, 1)
titles <- c("Our 302 patients, bars 20 beats wide",
            "10,000 simulated, bars 5 beats wide",
            "1,000,000 simulated, bars 1 beat wide")
titles <- factor(titles, levels = titles)
steps <- do.call(rbind, lapply(1:3, function(i) {
  x <- groups[[i]]
  w <- widths[i]
  breaks <- seq(floor(min(x) / w) * w, max(x) + w, by = w)
  h <- hist(x, breaks = breaks, plot = FALSE)
  data.frame(panel = titles[i], left = h$breaks[-length(breaks)],
             right = h$breaks[-1], density = h$density)
}))
bell <- expand.grid(beats = 60:240, panel = titles)
bell$density <- dnorm(bell$beats, m, s)
ggplot(steps) +
  geom_rect(aes(xmin = left, xmax = right, ymin = 0,
                ymax = density), fill = "grey75") +
  geom_line(aes(beats, density), data = bell, linewidth = 0.8,
            colour = "#0f7981") +
  facet_wrap(~panel, ncol = 1) +
  coord_cartesian(xlim = c(70, 230)) +
  scale_y_continuous(n.breaks = 3) +
  labs(x = "Highest heart rate (beats a minute)",
       y = "Share of patients per beat")
```

{{% /lectures/code %}}

## A height that passes one

Here is the trap. The curve in <a href="#fig-bins" class="quarto-xref">Figure 2</a> peaks near
0.017, which looks like a small chance. It is no chance at
all.

A district can have 5,000 people per square kilometre and only 200 people in
it. A density is a rate, so much per unit, and it changes with the unit.

In an experiment, 25 people saw strings of letters
and decided as fast as they could whether each was a word.[^2] Take the
person with the quickest middle time.

{{% lectures/walkthrough id="1" %}}
How tall is chance for a quick person?
<!--slot-->

1.  Count their answers that took from 0.6 up to 0.7 seconds, as a share of
    all of them.

    74 / 290 = 0.255

2.  That share is the area of one histogram bar. Its height is the area divided
    by its width, 0.1 seconds.

    0.255 / 0.1 = 2.6 per second

3.  Now write the same times in milliseconds. The bar is 100 wide.

    0.255 / 100 = 0.0026 per millisecond

{{% lectures/result %}}

The bar is 2.6 tall or 0.0026 tall,
depending on the unit. In both it holds 26 answers in 100.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
middle <- tapply(words$rt, words$person, median)
quick <- words$rt[words$person == which.min(middle)]
length(quick)
```

    [1] 290

``` r
inside <- sum(quick >= 0.6 & quick < 0.7)
share <- inside / length(quick)
c(share = share, per_s = share / 0.1, per_ms = share / 100)
```

          share       per_s      per_ms 
    0.255172414 2.551724138 0.002551724 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

No probability passes one, so a height of 2.6 cannot be
one. The area, 2.6 × 0.1, can.

{{% lectures/takeaway %}}

The height of a density is not a chance. Only an area under it is.

{{% /lectures/takeaway %}}

Moving a curve to another unit follows one rule.

{{% lectures/deeper %}}
Changing the ruler, and where the log-normal comes from
<!--slot-->

Let \(X\) have density <span class="lc-nowrap">\(f_X\),</span> and let <span class="lc-nowrap">\(Y = g(X)\),</span> where \(g\) only rises or
only falls and can be undone. For a rising <span class="lc-nowrap">\(g\),</span> "\(Y\) is at most \(y\)" is
the same event as "\(X\) is at most \(g^{-1}(y)\)":

$$F_Y(y) = F_X(g^{-1}(y))$$

Here \(F(y)\) is the chance of a value at most <span class="lc-nowrap">\(y\).</span> The density is its slope,
so differentiate with the chain rule. A falling \(g\) gives a minus sign, hence
the absolute value:

$$f_Y(y) = f_X(g^{-1}(y)) \left| \frac{d\, g^{-1}(y)}{dy} \right|$$

**Beats a second.** Now <span class="lc-nowrap">\(Y = X/60\),</span> so \(g^{-1}(y) = 60y\) and
<span class="lc-nowrap">\(f_Y(y) = 60\, f_X(60y)\).</span> The curve is squeezed sixty times narrower and
stands sixty times taller. Its peak, 1.05 per beat
a second, passes one here too. The rule and `dnorm()` give the same height.

**The log-normal.** Let \(Z\) be normal with mean \(\mu\) and standard deviation
<span class="lc-nowrap">\(\sigma\),</span> and <span class="lc-nowrap">\(Y = e^Z\).</span> Then <span class="lc-nowrap">\(g^{-1}(y) = \ln y\),</span> with slope <span class="lc-nowrap">\(1/y\):</span>

$$f_Y(y) = \frac{1}{y\,\sigma\sqrt{2\pi}}
\exp\left(-\frac{(\ln y - \mu)^2}{2\sigma^2}\right)$$

For reaction times, at 1.5 seconds this gives
0.414 per second, as does the built-in `dlnorm()`.
Simulated values near there, their share divided by the width of the stretch,
give 0.425.

{{% lectures/code %}}

``` r
60 * dnorm(60 * 2.5, m, s)  # by the rule
```

    [1] 1.044918

``` r
dnorm(2.5, m / 60, s / 60)  # R's own
```

    [1] 1.044918

``` r
dnorm(m / 60, m / 60, s / 60)  # the peak
```

    [1] 1.045103

``` r
mu <- mean(log(words$rt))
sigma <- sd(log(words$rt))
y <- 1.5
exp(-(log(y) - mu)^2 / (2 * sigma^2)) /
  (y * sigma * sqrt(2 * pi))
```

    [1] 0.4144208

``` r
dlnorm(y, mu, sigma)
```

    [1] 0.4144208

``` r
set.seed(2)
made <- exp(rnorm(1e5, mu, sigma))
mean(made > 1.4 & made < 1.6) / 0.2
```

    [1] 0.42535

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Areas are awkward to judge by eye. There is a way to turn each into a height.

{{% lectures/code %}}

``` r
words <- read.csv("../../data/words.csv")
length(unique(words$person))
```

    [1] 25

{{% lectures/then %}}
How tall is chance for a quick person?
{{% /lectures/then %}}
{{% lectures/then %}}
Changing the ruler, and where the log-normal comes from
{{% /lectures/then %}}
{{% /lectures/code %}}

## Walk along and add up

Walk along the drawing from left to right and keep adding up the chance you
pass. The running total starts at zero, never falls and ends at one. It is the
**cumulative distribution function**, or **CDF**: for any value, the chance of
getting that much *or less*.

<figure id="fig-area">
<img src="figures/fig-area-1.svg" alt="Two panels on the same heart rate axis. Above, a bell curve with the area left of 140 shaded. Below, an S-shaped curve rising from 0 to 100 percent, with a point at 140 beats about a third of the way up and a dashed line leading from it to the vertical axis." loading="lazy">
<figcaption>Figure 3: The normal model of heart rate, twice. The shaded area above, up to 140 beats, is the height of the point below: 34 in 100.</figcaption>
</figure>

In <a href="#fig-area" class="quarto-xref">Figure 3</a>, area above is height below, and where the upper curve is high the
lower one climbs steeply. A PDF is the slope of the CDF.

For counts the CDF climbs in steps, one as tall as each bar of the PMF. It also
needs no model. Line up our patients from the lowest rate to the
highest, and at each one go up by one part in 302. This staircase is
the **empirical CDF**, "taken from what we saw".

<figure id="fig-stairs">
<img src="figures/fig-stairs-1.svg" alt="Two staircases. The top one, for the measles children, jumps at once to about two thirds at zero others infected, climbs in a few steps and is almost full by eight. The bottom one, for heart rate, rises in many small steps in an S shape from about 70 to 200 beats, close to a dashed curve, with dotted lines leading down from 25, 50 and 75 percent to about 133, 152 and 166 beats." loading="lazy">
<figcaption>Figure 4: Both staircases climb from 0 to 100%. The counts take a few big steps. Our patients take many small ones, near the normal curve (dashed). Dotted lines mark a quarter, half and three quarters.</figcaption>
</figure>

On the lower staircase of <a href="#fig-stairs" class="quarto-xref">Figure 4</a>, go up at 140 beats and across to the
left: 30 patients in 100 are at or below. The normal
model said 34. Our patients are a little lopsided, and
the curve is not.

{{% lectures/takeaway %}}

Counts have a PMF, measurements have a PDF, and everything has a CDF.

{{% /lectures/takeaway %}}

One kind of number has neither a PMF nor a PDF.

{{% lectures/deeper %}}
The three definitions, and a number that is half count, half measure
<!--slot-->

For a random variable <span class="lc-nowrap">\(X\),</span> the CDF is defined for every real number <span class="lc-nowrap">\(x\):</span>

$$F(x) = P(X \le x)$$

It never falls, goes from 0 to 1, and at a jump takes the upper value, because
of the "or equal".

**Counts.** The PMF is the size of the jump at <span class="lc-nowrap">\(x\),</span> and the CDF adds the jumps
up:

$$p(x) = F(x) - F(x^-)$$

$$F(x) = \sum_{t \le x} p(t)$$

Here \(F(x^-)\) is the height just before <span class="lc-nowrap">\(x\).</span> Every \(p(x)\) is zero or more,
and they add to one.

**Measurements.** If \(F\) is an unbroken integral of some <span class="lc-nowrap">\(f\),</span> that \(f\) is
the PDF:

$$F(x) = \int_{-\infty}^{x} f(t)\, dt$$

Where \(f\) is continuous, <span class="lc-nowrap">\(f(x) = F'(x)\).</span> Also <span class="lc-nowrap">\(f \ge 0\),</span> the whole
integral is one, and

$$P(a < X \le b) = F(b) - F(a)$$

For a measurement it makes no difference whether the ends are included. For a
count it does.

**Neither.** The exercise test also records how far one stretch of the heart
tracing sinks, the *ST depression*, in millimetres. In
98 of 302 patients it does not sink at all.
That is a lump of chance at exactly zero, and the rest is spread above it. No
PMF describes the spread part and no PDF the lump, yet the CDF is still there.
With \(\pi\) the share of zeros and \(G\) the CDF of the others, for
<span class="lc-nowrap">\(x \ge 0\):</span>

$$F(x) = \pi + (1 - \pi)\, G(x)$$

Counted directly or built from the two parts, the chance of at most one
millimetre is 59 in 100. That is no surprise: it is the
same arithmetic. The folder records depth to a tenth of a millimetre, so strictly it is a count of
tenths. As a description of the sinking itself, the mixture is the better one.

{{% lectures/code %}}

``` r
depth <- heart$oldpeak
zeros <- mean(depth == 0)
others <- depth[depth > 0]
zeros
```

    [1] 0.3245033

``` r
mean(depth <= 1)
```

    [1] 0.5927152

``` r
zeros + (1 - zeros) * mean(others <= 1)
```

    [1] 0.5927152

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So far we gave a value and got a chance. The doctor asks the opposite.

{{% lectures/code %}}

``` r
top <- "PDF: how thickly chance lies"
low <- "CDF: chance up to here"
beats <- seq(70, 220, 0.5)
pair <- rbind(
  data.frame(panel = top, beats, y = dnorm(beats, m, s)),
  data.frame(panel = low, beats, y = pnorm(beats, m, s)))
pair$panel <- factor(pair$panel, c(top, low))
shade <- pair[pair$panel == top & pair$beats <= 140, ]
here <- data.frame(panel = factor(low, c(top, low)),
                   beats = 140, y = pnorm(140, m, s))
said <- data.frame(panel = factor(c(top, low), c(top, low)),
                   beats = c(70, 70), y = c(0.013, 0.66),
                   label = sprintf(c("this area:\n%.0f in 100",
                                     "this height:\n%.0f in 100"),
                                   100 * here$y))
ggplot(pair, aes(beats, y)) +
  geom_area(data = shade, fill = "#8a4b00", alpha = 0.35) +
  geom_line(linewidth = 0.8) +
  geom_segment(aes(x = 70, xend = beats, yend = y), data = here,
               linetype = "dashed", colour = "#8a4b00") +
  geom_vline(xintercept = 140, linetype = "dotted") +
  geom_point(data = here, colour = "#8a4b00", size = 3) +
  geom_text(aes(label = label), data = said, hjust = 0) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_y_continuous(labels = function(v) {
    if (max(v, na.rm = TRUE) > 0.1) percent(v) else v
  }) +
  labs(x = "Highest heart rate (beats a minute)", y = NULL)
```

``` r
counted <- "Measles: others infected"
beaten <- "Patients: highest heart rate"
seen <- sort(unique(rate))
stairs <- rbind(
  data.frame(panel = counted, x = c(-2, values),
             y = c(0, cumsum(pmf))),
  data.frame(panel = beaten, x = c(66, seen),
             y = c(0, ecdf(rate)(seen))))
stairs$panel <- factor(stairs$panel, c(counted, beaten))
on_patients <- function(...) {
  data.frame(panel = factor(beaten, c(counted, beaten)), ...)
}
model <- on_patients(x = 66:205, y = pnorm(66:205, m, s))
cuts <- on_patients(y = c(0.25, 0.5, 0.75),
                    x = quantile(rate, c(0.25, 0.5, 0.75)))
ggplot(stairs, aes(x, y)) +
  geom_segment(aes(x = 66, xend = x, yend = y), data = cuts,
               linetype = "dotted") +
  geom_segment(aes(xend = x, yend = 0), data = cuts,
               linetype = "dotted") +
  geom_line(data = model, linetype = "dashed",
            colour = "#8a4b00") +
  geom_step(colour = "#0f7981", linewidth = 0.8) +
  facet_wrap(~panel, ncol = 1, scales = "free_x") +
  scale_y_continuous(labels = percent) +
  labs(x = NULL, y = "Chance of this much or less")
```

{{% lectures/then %}}
The three definitions, and a number that is half count, half measure
{{% /lectures/then %}}
{{% /lectures/code %}}

## Read it backwards

"Which heart rate do 95 patients in 100 stay at or below?"

Start on the left of the staircase at 95%, walk across to a step and go down.
You land at 182 beats. The normal curve says
187.

This is the **quantile function**: you give it a share and it gives back a
value. At one half it returns the **median** of
[Meet the Patients](/lectures/biostatistics/intro/),
the patient in the middle: 152.5 beats. At a quarter and three quarters it returns the
**quartiles**, 133 and
166, with half the patients between them.

{{% lectures/keynumber %}}
182
<!--slot-->

beats a minute: at least 95 in 100 of our patients peaked there or lower. It is
about this folder, and says nothing about what is healthy.

{{% /lectures/keynumber %}}

Reading backwards is also how a computer invents patients, as for <a href="#fig-bins" class="quarto-xref">Figure 2</a>. It
draws a number between 0 and 1 with no favourites, takes that as a height, walks
across to the CDF and goes down.

<figure id="fig-back">
<img src="figures/fig-back-1.svg" alt="An S-shaped curve. Twenty thin horizontal lines start at random heights on the vertical axis, run right until they meet the curve, then drop to the horizontal axis. The drops crowd between about 120 and 180 beats and are sparse at both ends." loading="lazy">
<figcaption>Figure 5: Twenty simulated patients. Random heights on the left, spread without favourites, land mostly where the curve is steep.</figcaption>
</figure>

Steep means dense, so in <a href="#fig-back" class="quarto-xref">Figure 5</a> the made-up patients crowd where real chance
does. Do the same on the staircase and you pick one of the 302 real
patients at random, the move at the heart of
[the bootstrap](/lectures/statistics/bootstrap/).

{{% lectures/deeper %}}
Why running the CDF backwards works, and R's four letters
<!--slot-->

A staircase has flat parts and jumps, so "the value where \(F\) equals \(u\)"
may not exist or may not be single. The definition that always works takes the
first value where the CDF has reached <span class="lc-nowrap">\(u\),</span> for <span class="lc-nowrap">\(0 < u < 1\):</span>

$$Q(u) = \min \{x : F(x) \ge u\}$$

**Claim.** If \(U\) is uniform between 0 and 1, then \(X = Q(U)\) has CDF
<span class="lc-nowrap">\(F\).</span>

**Proof.** Since \(F\) never falls and takes the upper value at a jump,
\(Q(u) \le x\) happens exactly when <span class="lc-nowrap">\(u \le F(x)\).</span> And a uniform number is at
most \(c\) with chance <span class="lc-nowrap">\(c\).</span> So

$$P(Q(U) \le x) = P(U \le F(x)) = F(x)$$

The other way round, if \(F\) has no jumps, \(F(X)\) is uniform.

Try it with 100,000 uniform numbers. Of the heart rates made from them,
34.2% are 140 or less, and the curve says
33.8%. Binomial counts made the same way match
`dbinom()` to within a few in a thousand.

**Four letters.** For each named distribution, `R` has `d` (PMF or PDF), `p`
(CDF), `q` (quantile) and `r` (random draws): `dnorm`, `pnorm`, `qnorm`,
`rnorm`. For data, `ecdf()` gives the staircase.

**Sample quantiles differ.** `quantile(type = 1)` is exactly \(Q\) on the
staircase. `R`'s default joins the points with sloping lines, and `median()`
takes the middle of a flat step. Programs offer several such definitions, which
is one reason that two of them can report slightly different
quartiles.[^3]

{{% lectures/code %}}

``` r
set.seed(5)
u <- runif(1e5)
# a measurement
c(mean(qnorm(u, m, s) <= 140), pnorm(140, m, s))
```

    [1] 0.3424900 0.3380396

``` r
# a count: chest pain in exercise among ten patients
p <- mean(heart$exang == 1)
round(rbind(made = table(factor(qbinom(u, 10, p), 0:10)) / 1e5,
            exact = dbinom(0:10, 10, p))[, 1:6], 3)
```

              0     1     2     3     4     5
    made  0.019 0.094 0.203 0.261 0.221 0.129
    exact 0.019 0.092 0.202 0.262 0.224 0.131

``` r
# and back: F(X) is uniform
quantile(pnorm(rnorm(1e5, m, s), m, s), c(0.1, 0.5, 0.9))
```

           10%        50%        90% 
    0.09890806 0.49618240 0.89804182 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

On a busy morning the hard part is picking the tool.

{{% lectures/code %}}

``` r
quantile(rate, 0.95, type = 1) # patients
```

    95% 
    182 

``` r
qnorm(0.95, m, s)              # curve
```

    [1] 187.2425

``` r
quantile(rate, c(0.25, 0.5, 0.75))
```

       25%    50%    75% 
    133.25 152.50 166.00 

``` r
set.seed(4)
height <- runif(20)
made_up <- qnorm(height, m, s)
ways <- data.frame(height, made_up)
curve <- data.frame(beats = 70:230, chance = pnorm(70:230, m, s))
ggplot(ways) +
  geom_segment(aes(x = 70, xend = made_up, y = height,
                   yend = height), colour = "grey60") +
  geom_segment(aes(x = made_up, xend = made_up, y = height,
                   yend = 0), colour = "#8a4b00") +
  geom_point(aes(made_up, 0), colour = "#8a4b00", size = 2) +
  geom_line(aes(beats, chance), data = curve, linewidth = 1) +
  scale_y_continuous(labels = percent) +
  labs(x = "Highest heart rate (beats a minute)",
       y = "Random height")
```

{{% lectures/then %}}
Why running the CDF backwards works, and R's four letters
{{% /lectures/then %}}
{{% /lectures/code %}}

## Four questions, four tools

The first uses a count: 99 of 302 patients
had chest pain during the test. Give each of the next ten that chance,
independently, and the PMF is the **binomial** one of
[What Counts as Unusual?](/lectures/biostatistics/data/).

{{% lectures/table %}}
<div class="table-scroll">

| Question                                | Tool       |    Answer |
|:----------------------------------------|:-----------|----------:|
| Exactly 3 of the next 10 get chest pain | PMF        |       26% |
| A rate of at most 140                   | CDF        |       30% |
| A rate from 140 to 160                  | CDF, twice |       36% |
| The rate that 95% do not pass           | quantile   | 182 beats |

</div>
<!--slot-->
The first answer comes from a model, the other three are counted in our patients.
{{% /lectures/table %}}

"Between" takes one subtraction.

{{% lectures/walkthrough id="2" %}}
What is the chance of a highest rate from 140 to 160?
<!--slot-->

1.  Read the staircase at 160: the share of patients with 160 or less.

    193 / 302 = 63.9%

2.  Take off those below the range. Rates are whole beats, so that means 139 or
    less.

    85 / 302 = 28.1%

3.  Subtract.

    63.9% −
    28.1% =
    35.8%

4.  Ask the normal curve. A written 140 to 160 covers 139.5 to 160.5, so
    subtract its CDF at those two points.

    68.3% − 33.0% =
    35.3%

{{% lectures/result %}}

About 36 patients in 100 by
counting, and 35 by the curve.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$P(a < X \le b) = F(b) - F(a)$$

\(X\) is the patient's rate and \(F\) its CDF. Here \(a\) is just below the
range and \(b\) at its top.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
up_to_160 <- sum(rate <= 160)
up_to_139 <- sum(rate <= 139)
c(up_to_160, up_to_139, up_to_160 - up_to_139) / nrow(heart)
```

    [1] 0.6390728 0.2814570 0.3576159

``` r
pnorm(c(160.5, 139.5), m, s)
```

    [1] 0.6834041 0.3300953

``` r
diff(pnorm(c(139.5, 160.5), m, s))
```

    [1] 0.3533088

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

They agree closely here, though at 140 alone the curve was a few patients in
100 off.

{{% lectures/code %}}

``` r
p <- mean(heart$exang == 1) # chest pain in exercise
dbinom(3, 10, p)
```

    [1] 0.2621137

``` r
mean(rate <= 140)
```

    [1] 0.3013245

``` r
mean(rate >= 140 & rate <= 160)
```

    [1] 0.3576159

``` r
quantile(rate, 0.95, type = 1)
```

    95% 
    182 

{{% lectures/then %}}
What is the chance of a highest rate from 140 to 160?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Every shape has a story

There are many more shapes, and nobody learns them as a list. Each comes from a
story about how the number arose.

{{% lectures/table %}}
<div class="table-scroll">

| The story                            | The shape   | Drawn as |
|:-------------------------------------|:------------|:---------|
| How many of a fixed number say yes   | binomial    | PMF      |
| How many rare events fall in an hour | Poisson     | PMF      |
| How long until the next one          | exponential | PDF      |
| Many small pushes, added up          | normal      | PDF      |
| Many small pushes, multiplied        | log-normal  | PDF      |

</div>
<!--slot-->
The story first, then the shape. The formulas are in
[What Counts as Unusual?](/lectures/biostatistics/data/).
{{% /lectures/table %}}

Binomial and Poisson want events that do not influence each other, at a steady
chance or rate. Many small independent effects tend towards the normal curve
when added and the log-normal when multiplied.[^4] A story is a reason
to try a shape. Whether it fits is a separate question. If each child passed
measles on independently, at the same average rate, the count would be Poisson, and about
71 children would have infected nobody.
We found 126. Children differ, and
[One Child, Thirty Others](/lectures/statistics/counts/) takes that up.

For measurements there is a good test by eye. A **quantile plot**, or Q-Q plot,
asks the curve and the data the same backwards questions: which value has 1% at
or below, which has half, which has 99%?[^5] Each pair of answers is one dot.
If the curve is right, the dots lie on a straight line.

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Two panels of dots and a diagonal line. Against the normal curve the dots form a strong bend: the curve reaches below zero seconds at the fast end and stops far short of the slowest times. Against the log-normal the dots lie near the line for most of the range but leave it at the fastest and the slowest ends." loading="lazy">
<figcaption>Figure 6: 7,358 reaction times of 25 people, summed up at 200 places from fastest to slowest, against two curves fitted to them.</figcaption>
</figure>

In <a href="#fig-qq" class="quarto-xref">Figure 6</a> the normal curve expects
3 answers in 100 to take less than no
time at all. The log-normal does much better, though the slowest answers are
slower than it says and the fastest less fast. Real measurements are seldom
exactly any named shape.[^6] These also mix
25 people, each with their own pace, a matter for
[Seven Thousand Answers](/lectures/statistics/dependence/).

{{% lectures/deeper %}}
Averages from shapes, two numbers at once, and the other side of F
<!--slot-->

**Mean and variance.** A count's mean weighs each value by its chance, a
measurement's by its density. The variance does the same with squared distances
from the mean <span class="lc-nowrap">\(\mu\).</span> See [probability](/lectures/statistics/probability/) for
what they mean.

$$E[X] = \sum_x x\, p(x)$$

$$E[X] = \int x\, f(x)\, dx$$

$$\mathrm{Var}(X) = E\left[(X - \mu)^2\right]$$

For the measles counts the sums give a mean of 0.98 and a
variance of 6.9. For the normal curve,
integrating returns the 150 and
23 (standard deviation) that went in.

**Two at once.** Take age and heart rate, each cut in two. The share in each cell
is the **joint** distribution, the totals at the edges are the **marginal** ones,
and a row divided by its total is a **conditional** one.

Of the patients under 55, 70 in 100
reached 150, of the others 44. With
densities the sums become integrals:

$$f_X(x) = \int f(x, y)\, dy$$

$$f(y \mid x) = \frac{f(x, y)}{f_X(x)}$$

The two are **independent** when \(f(x, y) = f_X(x)\, f_Y(y)\) everywhere.
[Drawing the Line](/lectures/biostatistics/cor/) starts from such pairs.

**The other side of F.** For waiting times it is natural to ask who is still
waiting. That is the **survival function**, and the **hazard** is the rate of the
event among those still waiting:

$$S(t) = 1 - F(t)$$

$$h(t) = \frac{f(t)}{S(t)}$$

An exponential wait has the same hazard at every moment, here for 4 arrivals an
hour:

Both carry the same information as <span class="lc-nowrap">\(F\).</span>
[Most Are Still Alive](/lectures/statistics/survival/) works with them.

{{% lectures/code %}}

``` r
mu_kids <- sum(values * pmf)
c(mu_kids, sum((values - mu_kids)^2 * pmf))
```

    [1] 0.9787234 6.8718877

``` r
ex <- function(g) {
  integrate(function(x) g(x) * dnorm(x, m, s),
            m - 10 * s, m + 10 * s)$value
}
c(ex(identity), sqrt(ex(function(x) (x - m)^2)))
```

    [1] 149.56954  22.90353

``` r
age <- ifelse(heart$age < 55, "under 55", "55 or more")
fast <- ifelse(rate >= 150, "150 or more", "below 150")
joint <- prop.table(table(age, fast))
round(addmargins(joint), 2)
```

                fast
    age          150 or more below 150  Sum
      55 or more        0.23      0.29 0.53
      under 55          0.33      0.14 0.47
      Sum               0.56      0.44 1.00

``` r
round(prop.table(joint, margin = 1), 2)
```

                fast
    age          150 or more below 150
      55 or more        0.44      0.56
      under 55          0.70      0.30

``` r
t <- c(0.1, 0.5, 2)
dexp(t, 4) / pexp(t, 4, lower.tail = FALSE)
```

    [1] 4 4 4

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
rt <- words$rt
place <- ppoints(200)
has <- quantile(rt, place, names = FALSE)
kinds <- c("Normal", "Log-normal")
qq <- rbind(
  data.frame(curve = kinds[1],
             says = qnorm(place, mean(rt), sd(rt)), has),
  data.frame(curve = kinds[2], has,
             says = qlnorm(place, mean(log(rt)), sd(log(rt)))))
qq$curve <- factor(qq$curve, kinds)
ggplot(qq, aes(says, has)) +
  geom_abline(linewidth = 0.5) +
  geom_point(size = 1.2) +
  facet_wrap(~curve) +
  coord_fixed(xlim = c(-0.7, 4.5), ylim = c(0, 4.5)) +
  scale_x_continuous(breaks = c(0, 2, 4)) +
  labs(x = "What the curve says (seconds)",
       y = "What people did (seconds)")
```

{{% lectures/then %}}
Averages from shapes, two numbers at once, and the other side of F
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

The doctor gets the pen back, with a note:

> To draw chance, spread one unit of it over everything that can happen. For
> counts, stand a bar on each value: that is the PMF. For measurements, lay a
> curve and read areas: the PDF. Add up from the left and you have the CDF, which
> answers "at most" and "between", and read backwards says which value.

Our drawings show one village, one clinic and one experiment, and we chose the
smooth curves.

The doctor studies the reaction times. "Now I have to report them, and there is
room for one number." The average is
1.14 seconds and the median 0.95, and both
claim to be typical. We can draw the crowd. Which one number should speak for
it? That is [The Best Guess](/lectures/statistics/estimation/).

[^1]: Real patients of the Cleveland Clinic, from the 1980s: Heart Disease
    data, UCI Machine Learning Repository, CC BY 4.0,
    <https://doi.org/10.24432/C52P4X>.

[^2]: Freeman E, Heathcote A, Chalmers K, Hockley W (2010). Item effects in
    recognition memory for words. *Journal of Memory and Language* 62, 1-18.
    <https://doi.org/10.1016/j.jml.2009.09.004>. We use the answers to
    "word or not?" as shipped in the R package afex, wrong ones included.

[^3]: Hyndman R, Fan Y (1996). Sample quantiles in statistical packages.
    *The American Statistician* 50, 361-365.
    <https://doi.org/10.1080/00031305.1996.10473566>

[^4]: Limpert E, Stahel W, Abbt M (2001). Log-normal distributions
    across the sciences: keys and clues. *BioScience* 51, 341-352.
    <a href="https://doi.org/10.1641/0006-3568(2001)051%5B0341:LNDATS%5D2.0.CO;2" class="uri">https://doi.org/10.1641/0006-3568(2001)051&#91;0341:LNDATS&#93;2.0.CO;2</a>

[^5]: Wilk M, Gnanadesikan R (1968). Probability plotting methods for the
    analysis of data. *Biometrika* 55, 1-17.
    <https://doi.org/10.1093/biomet/55.1.1>

[^6]: In 440 large sets of school and psychological test scores, every
    one departed clearly from the normal curve. Micceri T (1989). The unicorn, the normal curve,
    and other improbable creatures. *Psychological Bulletin* 105, 156-166.
    <https://doi.org/10.1037/0033-2909.105.1.156>
