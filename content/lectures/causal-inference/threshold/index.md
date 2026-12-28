---
title: The Sixty-Fifth Birthday
description: >-
  A person of 64 and a person of 65 are nearly the same, yet a rule draws a line
  between them. We measure what changes at that line in a national survey, and
  say what the line cannot tell apart.
date: 2022-06-18T00:00:00.000Z
weight: 80
tags:
  - causal-inference
  - study-design
  - r
math: true
aliases:
  - /lectures/causal/threshold/
  - /lectures/causal/threshold/slide/
params:
  kind: lecture
---


Can a birthday be an experiment? "Here is one to try," says the health officer.
In the United States most residents become eligible at 65 for Medicare, a public
health insurance.[^1]

"What does being covered change," asks the director, "in what people pay and
whether they see a doctor? And a birthday is no lottery. Everybody sees it
coming."

"Coming, yes," says the statistician. "Nobody can move it."

These are real people, not our clinic's patients. A national survey of US
households noted for 2022 each person's age and insurance, what they paid out of
pocket for health care and how often they visited a doctor's office.[^2] We
use 21,559 people. Each counts with a **survey weight**, the number
of residents that the person stands for. Nothing here is advice about
insurance.

{{% lectures/code %}}

``` r
meps <- read.csv("../../data/meps.csv") # real people
no_age <- sum(is.na(meps$age))
meps <- meps[!is.na(meps$age), ]
for (v in c("paid", "visits", "weight")) {
  meps[[v]] <- as.numeric(meps[[v]])
}
meps$uninsured <- 100 * (meps$insurance == "none") # in 100
nrow(meps)
```

    [1] 21559

{{% /lectures/code %}}

## Old people are not a comparison

"Compare those past 65 with those under it," says the health officer.

Among adults under 65, 10 in 100 had no insurance at
any time in 2022, and from 65 on 0.4 in 100. The
older ones also made 10.7 visits in the year against
5.7.

"So insurance sends people to the doctor," says the director. "Or being
seventy does," says the doctor. Age is a confounder here
([Reading the Arrows](/lectures/causal-inference/diagrams/)), and people of one age are all
on the same side of 65. The rule leaves one side of every comparison empty
([Nobody to Compare With](/lectures/causal-inference/overlap/)).

{{% lectures/code %}}

``` r
adult <- meps[meps$age >= 18, ]
old <- adult$age >= 65
means <- function(v) {
  x <- adult[[v]]
  c(under_65 = weighted.mean(x[!old], adult$weight[!old]),
    from_65 = weighted.mean(x[old], adult$weight[old]))
}
crude <- rbind(uninsured = means("uninsured"),
               visits = means("visits"), paid = means("paid"))
round(crude, 1)
```

              under_65 from_65
    uninsured      9.7     0.4
    visits         5.7    10.7
    paid         921.3  1619.9

{{% /lectures/code %}}

## Look only at the birthday

A fairground ride admits children from 120 centimetres. Children of 119 and 121
are alike in nearly everything, except that one of them rides. If only that one
goes home dizzy, we blame the ride.

People of 64 and 65 are nearly the same too. A year of living changes bodies and
habits gently, while the rule changes all at once. So we follow each side up to
the rule's line and look for a step. This is **regression discontinuity**: lines
from a regression, with a break between them.[^3] The age that the rule
looks at is the **running variable**, and 65 is the **cut-off**.

Our survey gives age in whole years on 31 December 2022, so it cannot compare
people a week either side of a birthday. "64" means somebody who had not reached
65 by then. "65" means somebody who had that birthday during the year. The line
runs between the two.

<figure id="fig-ages">
<img src="figures/fig-ages-1.svg" alt="Dot chart of the uninsured share by age from 45 to 80. The dots fall unevenly from about 10 in 100 near age 45 to about 6 in 100 just before 65, then drop to 1.5 in 100 or less from 65 on. At 64 the share is 6.7 and at 65 it is 1.4." loading="lazy">
<figcaption>Figure 1: US residents with no insurance in the whole of 2022, one dot for each year of age. The dashed line marks the 65th birthday.</figcaption>
</figure>

The step in <a href="#fig-ages" class="quarto-xref">Figure 1</a> is easy to see. Its size is harder, since the share was
already drifting down and each age holds only a few hundred people.

{{% lectures/code %}}

``` r
by_age <- function(v, ages) {
  sapply(ages, function(a) {
    k <- meps$age == a
    weighted.mean(meps[[v]][k], meps$weight[k])
  })
}
round(by_age("uninsured", 60:69), 2)
```

     [1] 6.70 6.95 5.70 5.32 6.71 1.44 1.22 0.87 0.59 0.78

``` r
table(meps$age)[as.character(60:69)]
```

     60  61  62  63  64  65  66  67  68  69 
    303 318 347 300 308 333 346 342 323 269 

``` r
ages <- 45:80
dots <- data.frame(age = ages, share = by_age("uninsured", ages),
  side = ifelse(ages < 65, "Under 65", "65 and over"))
dots$side <- factor(dots$side, c("Under 65", "65 and over"))
ggplot(dots, aes(age, share, colour = side, shape = side)) +
  geom_vline(xintercept = 64.5, linetype = "dashed") +
  geom_point(size = 2.5) +
  scale_colour_manual(values = c(teal, brown)) +
  scale_shape_manual(values = c(16, 17)) +
  labs(x = "Age in years", y = "Uninsured, in 100",
       colour = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## Two lines, drawn by hand

Take three ages on each side. We draw a straight line through the dots before
65 and carry it forward, another through the dots after and carry it back.

{{% lectures/walkthrough id="1" %}}
How big is the step at the birthday?
<!--slot-->

1.  The shares with no insurance, in 100, at ages 62 to 64 and then 65 to 67:

    5.70, 5.32, 6.71

    1.44, 1.22, 0.87

2.  Before the line, the average sits at age 63. The slope is half the change
    over two years, and the line lies 1.5 years further on.

    5.91 + 1.5 × 0.51 =
    6.67

3.  After the line, the average sits at age 66, and we walk 1.5 years back.

    1.18 − 1.5 ×
    (−0.29) = 1.61

{{% lectures/result %}}

At the line, the earlier side says 6.7 in 100 and the
later side 1.6. The step is
−5.1 points.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{slope} = \frac{y_3 - y_1}{2}$$

$$\text{before: } \bar{y} + 1.5 \times \text{slope}$$

$$\text{after: } \bar{y} - 1.5 \times \text{slope}$$

\(y_1\) and \(y_3\) are the youngest and oldest of the three shares on one side,
\(\bar{y}\) the average of the three.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
left <- by_age("uninsured", 62:64)
right <- by_age("uninsured", 65:67)
slope <- c(left = (left[3] - left[1]) / 2,
           right = (right[3] - right[1]) / 2)
# the middle dot is 1.5 years from the line
at_line <- c(left = mean(left) + 1.5 * slope[["left"]],
             right = mean(right) - 1.5 * slope[["right"]])
rbind(left, right)
```

              [,1]     [,2]     [,3]
    left  5.697337 5.321937 6.711886
    right 1.443982 1.219632 0.873080

``` r
slope
```

          left      right 
     0.5072744 -0.2854510 

``` r
at_line
```

        left    right 
    6.671298 1.607075 

``` r
at_line[["right"]] - at_line[["left"]]
```

    [1] -5.064223

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A computer fits the lines to every person, so that an age with more people
counts more. From the same six ages it finds −5.08 points,
next to our −5.06.

{{% lectures/takeaway %}}

The step is the gap between two lines where they reach the cut-off, and not the
gap between two group averages.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
# lines on both sides of a birthday, h ages a side; the line
# runs between the ages first - 1 and first
jump <- function(y, h, first = 65, data = meps, leave = FALSE,
                 degree = 1, weights = data$weight) {
  before <- first - h:1
  after <- first + seq_len(h) - 1 + leave # leave out age first
  cut <- if (leave) first else first - 0.5
  k <- data$age %in% c(before, after) & !is.na(data[[y]])
  d <- data.frame(y = data[[y]][k], x = data$age[k] - cut,
    past = as.numeric(data$age[k] >= first), w = weights[k])
  d$w <- d$w / mean(d$w)
  fit <- lm(y ~ past * poly(x, degree, raw = TRUE), data = d,
            weights = w)
  # errors that let the scatter differ from person to person
  X <- model.matrix(fit)
  bread <- solve(crossprod(X, d$w * X))
  meat <- crossprod(X * (d$w * resid(fit)))
  v <- bread %*% meat %*% bread * nrow(d) / (nrow(d) - ncol(X))
  b <- coef(fit)
  se <- sqrt(v["past", "past"])
  c(jump = b[["past"]], se = se,
    low = b[["past"]] - 1.96 * se, high = b[["past"]] + 1.96 * se,
    left = b[[1]], right = b[[1]] + b[["past"]], n = nrow(d))
}
three <- jump("uninsured", 3)
round(three, 2)
```

       jump      se     low    high    left   right       n 
      -5.08    2.18   -9.37   -0.80    6.69    1.61 1976.00 

{{% /lectures/code %}}

## How far from the birthday may we look?

To judge the slope of a road at one spot, look at a few metres and every pebble
misleads you. Look at a kilometre and the road may have bent. The number of ages
we use on each side is the **bandwidth**.

{{% lectures/table id="tbl-windows" %}}

<div class="table-scroll">

| Ages a side | People | Step | 95% interval |
|------------:|-------:|-----:|-------------:|
|           3 |  1,976 | -5.1 | -9.4 to -0.8 |
|           5 |  3,189 | -4.4 | -7.6 to -1.3 |
|           7 |  4,401 | -4.4 | -7.0 to -1.7 |
|          10 |  6,153 | -3.6 | -5.8 to -1.4 |

</div>

<!--slot-->
Table 1: The step in the uninsured share with more or fewer ages on each side, in points.
{{% /lectures/table %}}

We took three ages only to keep the sum short. The rows of <a href="#tbl-windows" class="quarto-xref">Table 1</a> agree
on direction and roughly on size. Wider windows narrow the interval and ask a
straight line to hold over more years.

{{% lectures/keynumber %}}
4.4 points
<!--slot-->

lower is the share with no insurance all year just past the birthday, with five
ages a side. Plausible values run from 1.3 to
7.6 points (a 95% confidence interval).

{{% /lectures/keynumber %}}

That is a fall from about 6 in 100 to
1.5. The interval takes for granted that a straight line
has the right shape and that people's answers are unconnected. The survey drew
households in clusters, which our copy does not record.

{{% lectures/deeper %}}
The fit, its error and the whole years
<!--slot-->

For a person of age \(a\) let <span class="lc-nowrap">\(x = a - 64.5\),</span> and \(D = 1\) if <span class="lc-nowrap">\(a \ge 65\).</span> We
fit, by weighted least squares within the bandwidth,

$$y = \alpha + \tau D + \beta x + \gamma D x + \varepsilon$$

\(\tau\) is the step. \(\beta\) and \(\beta + \gamma\) are the two slopes.

**Why 64.5.** Ages are rounded down. People recorded as 64 on 31 December are on
average about 64.5 then, and those recorded as 65 about 65.5. The 65th birthday
lies midway, so the line belongs midway between the two dots. Treating rounded
ages as exact gives wrong answers, even when the shape of the curve is
right.[^4] With ages spread evenly within each year, midpoints and straight
lines deal with it.

**The error.** Ours lets the scatter differ from person to person (a
heteroscedasticity-consistent, or sandwich, error). A common habit is to group
the errors by age when age takes few values. Such intervals have been shown to
hold the truth less often than they claim, and not to guard against a wrong
shape, so we do not use them.[^5] No interval here includes the doubt
about the shape. The table of bandwidths is our rough guard.

**Other choices.** The weights are the survey's. They are adjusted to match
population totals in age bands that split at 65, one more reason to look without
them too. A *triangular* weight counts ages near the line more. A curve with a
squared term may bend.

Every one of these choices, with five and with ten ages a side, gives a step
down, of between 3.6 and 5.1 points.
The squared term is the least steady: with five ages a side its interval runs
from −10.3 to
0.1.

{{% lectures/code %}}

``` r
# the hand points, weighted by people, give the same as everybody
six <- meps[meps$age %in% 62:67, ]
cells <- data.frame(age = 62:67, y = by_age("uninsured", 62:67),
  w = as.vector(tapply(six$weight, six$age, sum)))
coef(lm(y ~ I(age >= 65) * I(age - 64.5), cells, weights = w))[2]
```

    I(age >= 65)TRUE 
           -5.084197 

``` r
triangle <- function(h) {
  meps$weight * pmax(0, 1 - abs(meps$age - 64.5) / h)
}
equal <- rep(1, nrow(meps))
other <- sapply(c(5, 10), function(h) {
  c(as_above = jump("uninsured", h)[["jump"]],
    unweighted = jump("uninsured", h, weights = equal)[["jump"]],
    triangular = jump("uninsured", h,
                      weights = triangle(h))[["jump"]],
    squared = jump("uninsured", h, degree = 2)[["jump"]],
    without_65 = jump("uninsured", h, leave = TRUE)[["jump"]])
})
colnames(other) <- c("h5", "h10")
round(other, 2)
```

                  h5   h10
    as_above   -4.43 -3.60
    unweighted -4.63 -3.87
    triangular -4.67 -4.01
    squared    -5.12 -4.65
    without_65 -4.61 -3.58

``` r
round(jump("uninsured", 5, degree = 2), 2)
```

       jump      se     low    high    left   right       n 
      -5.12    2.65  -10.32    0.08    6.85    1.73 3189.00 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Where could a bad choice of window or curve lead us?

{{% lectures/code %}}

``` r
widths <- c(3, 5, 7, 10)
wide <- t(sapply(widths, function(h) jump("uninsured", h)))
round(cbind(ages_a_side = widths, wide), 2)
```

         ages_a_side  jump   se   low  high left right    n
    [1,]           3 -5.08 2.18 -9.37 -0.80 6.69  1.61 1976
    [2,]           5 -4.43 1.61 -7.58 -1.28 5.92  1.49 3189
    [3,]           7 -4.36 1.34 -6.99 -1.73 5.86  1.49 4401
    [4,]          10 -3.60 1.13 -5.82 -1.39 5.01  1.40 6153

{{% lectures/then %}}
The fit, its error and the whole years
{{% /lectures/then %}}
{{% /lectures/code %}}

## A wide window can invent a step

Real records never tell us the true step. So we **simulate** people whose truth
we write ourselves. Their visits rise with age along a smooth S-shaped bend,
steepest around 65, and at the birthday jump by one visit a year.

<figure id="fig-sim">
<img src="figures/fig-sim-1.svg" alt="Four estimates of a step whose truth is 1 visit. Straight lines with 5 ages a side average 1.2, with a long bar around the truth. With 10 they average 1.8. With 20 they average 3.3, with a short bar that misses the truth entirely. A curve of the sixth degree averages 1.0, with a very long bar." loading="lazy">
<figcaption>Figure 2: Simulated people, 1,000 studies. Dots are average answers, bars hold 95 of every 100 studies, and the dashed line is the true step of one visit.</figcaption>
</figure>

Straight lines over twenty ages report 3.3
visits, with a short bar (<a href="#fig-sim" class="quarto-xref">Figure 2</a>). A line that cannot bend counts the bend as
part of the step, and is wrong with great confidence. A very wiggly curve (a
polynomial of the sixth degree) is right on average and useless in any one
study.[^6] So we keep the window modest and the line simple, and show more
than one.

{{% lectures/deeper %}}
How often do the intervals hold the truth?
<!--slot-->

An interval of 95% should hold the true step in about 95 studies of 100. In the
simulation above these did so:

With five ages a side the figure was 95 in 100,
with ten it was 84, and with twenty only
1 in 100. More ages made the wrong interval narrower
and therefore worse. The wiggly curve kept its promise
(96 in 100) at the price of an interval too
wide to use.

The simulation is one world with one bend. Where the truth is nearly straight, a
wide window does little harm. Nobody can tell from outside which world the data
came from, which is why the bandwidth is shown and not hidden. Rules that pick a
bandwidth from the data exist. Report what they chose and what happens around
it.

{{% lectures/code %}}

``` r
round(found["covers", ], 1)
```

      line5  line10  line20 curve20 
       95.0    83.5     1.3    95.5 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Could chance have made our own step?

{{% lectures/code %}}

``` r
ages <- 45:84
x <- ages - 64.5
past <- as.numeric(x > 0)
truth <- 1
world <- 6 + 6 * plogis((x - 0.5) / 3) + truth * past
one <- function(y, h, degree) {
  k <- abs(x) < h
  fit <- lm(y[k] ~ past[k] * poly(x[k], degree, raw = TRUE))
  s <- summary(fit)
  c(jump = coef(fit)[[2]],
    half = qt(0.975, s$df[2]) * s$coefficients[2, 2])
}
set.seed(80) # invented people, 300 of each age
studies <- replicate(1000, rnorm(40, world, 14 / sqrt(300)))
ways <- list(c(5, 1), c(10, 1), c(20, 1), c(20, 6))
runs <- lapply(ways,
  function(w) apply(studies, 2, one, w[1], w[2]))
found <- sapply(runs, function(r) {
  c(mean = mean(r["jump", ]),
    quantile(r["jump", ], c(0.025, 0.975)),
    covers = 100 * mean(abs(r["jump", ] - truth) < r["half", ]))
})
colnames(found) <- c("line5", "line10", "line20", "curve20")
round(found, 2)
```

           line5 line10 line20 curve20
    mean    1.18   1.83   3.32    1.03
    2.5%   -0.81   0.45   2.27   -2.91
    97.5%   3.06   3.15   4.31    4.95
    covers 95.00  83.50   1.30   95.50

``` r
labels <- c("Lines,\n5 ages", "Lines,\n10 ages",
            "Lines,\n20 ages", "Wiggly curve,\n20 ages")
sim <- data.frame(way = factor(labels, rev(labels)),
  mean = found["mean", ], low = found["2.5%", ],
  high = found["97.5%", ])
ggplot(sim, aes(mean, way)) +
  geom_vline(xintercept = truth, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = way),
               linewidth = 1, colour = teal) +
  geom_point(size = 3.5, colour = teal) +
  labs(x = "Step found (visits a year)", y = NULL)
```

{{% lectures/then %}}
How often do the intervals hold the truth?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Would any birthday do?

No rule that we know of changes insurance at 50. So we draw our line there, and
at many other ages under 65, and run the same recipe. Such **placebo** cut-offs
show how large a step can come from nothing much.

<figure id="fig-placebo">
<img src="figures/fig-placebo-1.svg" alt="Two panels of dots around zero. With 5 ages a side the false steps at ages 35 to 60 lie between -4.6 and 3.8 points, and the real one at 65 is -4.4, at the edge of that cloud. With 10 ages a side the false steps are within 2.3 of zero and the real one, -3.6, lies below them all." loading="lazy">
<figcaption>Figure 3: Steps in the uninsured share at false cut-offs below 65 (circles) and at 65 (triangle).</figcaption>
</figure>

Here is the uncomfortable part. With five ages a side,
one of the 26 false steps is larger
than the real one (<a href="#fig-placebo" class="quarto-xref">Figure 3</a>). A step of
that size can turn up where there is no rule. With ten ages a side none of the
16 false steps passes 2.3 points, well short of the
real 3.6. The step at 65 is there, but it does not tower
over the noise.

What the rule cannot touch should be quiet at the line. A step there would say
that the two sides differ in more than the rule.

{{% lectures/table id="tbl-traits" %}}

<div class="table-scroll">

| In 100 who are        | Step | 95% interval |
|:----------------------|-----:|-------------:|
| Women                 |  5.2 | -3.8 to 14.1 |
| Low income            | -2.0 |  -9.3 to 5.2 |
| Fair or poor health   | -0.8 |  -7.1 to 5.5 |
| Told of heart disease | -0.5 |  -4.7 to 3.7 |

</div>

<!--slot-->
Table 2: Steps at 65 in other things, in points, with five ages a side.
{{% /lectures/table %}}

Every interval in <a href="#tbl-traits" class="quarto-xref">Table 2</a> includes zero, though each could hide a small
step. Low income means under twice the official poverty line. With a wider
window the share with very low incomes does step down, perhaps because income
itself can change at 65.

People asked their age may round it to 60 or 65. Such **heaping** could put
the wrong people next to the line. Here age was worked out from the date of
birth, and 308 people are 64, 333 are 65 and 346 are 66.

{{% lectures/deeper %}}
More checks, and one that is less tidy
<!--slot-->

**Income again.** Low income can be set at several heights. Here are the steps
with ten ages a side:

The share below the poverty line steps down by
4.3 points and the share under 1.25 times it by
5.4, and both intervals miss zero (the second
runs from −9.3 to
−1.5). With several looks, some may miss by
chance. It may also be real: income can change at 65 with pensions and benefits,
so it is not a trait that the birthday cannot touch. Apart from sex, the file
holds no trait that is surely fixed long before 65.

**Placebo cut-offs.** The false windows overlap, so they are not independent
draws, and ages with more uninsured people scatter more. Read the figure as a
picture of the noise, not as a p-value. Past 65 almost nobody is uninsured, so
false lines there are flat and tell us nothing.

**The count of people.** A step in the number of people would suggest that some
had moved across the line, which matters where somebody can nudge a score. Fitted
like the others, with ten ages a side, it is 28 people on a
base of 319, and its interval runs from
−3 to 58 people. Nobody can nudge a date of birth taken down for another
purpose.

{{% lectures/code %}}

``` r
cuts <- sapply(1:4, function(top) {
  meps$p <- 100 * (meps$poverty <= top)
  jump("p", 10, data = meps)[c("jump", "low", "high")]
})
colnames(cuts) <- c("under1", "under1.25", "under2", "under4")
round(cuts, 1)
```

         under1 under1.25 under2 under4
    jump   -4.3      -5.4   -4.2   -1.7
    low    -7.8      -9.3   -9.3   -7.9
    high   -0.9      -1.5    0.8    4.6

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So the step in insurance is there, and modest.

{{% lectures/code %}}

``` r
placebo <- function(h, firsts) {
  data.frame(h = h, first = firsts, jump = sapply(firsts,
    function(a) jump("uninsured", h, first = a)[["jump"]]))
}
# every window ends before 65
fake <- rbind(placebo(5, 35:60), placebo(10, 40:55))
tapply(fake$jump, fake$h, range)
```

    $`5`
    [1] -4.555732  3.775841

    $`10`
    [1] -1.566051  2.344313

``` r
panel <- c("5 ages a side", "10 ages a side")
points <- rbind(
  data.frame(fake, real = "False"),
  data.frame(h = c(5, 10), first = 65,
    jump = c(five[["jump"]], ten[["jump"]]), real = "Real"))
points$panel <- factor(panel[match(points$h, c(5, 10))], panel)
ggplot(points, aes(first, jump, shape = real, colour = real)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_point(aes(size = real)) +
  facet_wrap(~panel, ncol = 1) +
  scale_shape_manual(values = c(False = 1, Real = 17)) +
  scale_colour_manual(values = c(False = teal, Real = brown)) +
  scale_size_manual(values = c(False = 2, Real = 4)) +
  labs(x = "Age at which the line was drawn",
       y = "Step (points)") +
  theme(legend.position = "none")
```

``` r
meps$woman <- 100 * (meps$sex == 0)
meps$low <- 100 * (meps$poverty <= 3) # under twice the line
meps$unwell <- 100 * (meps$health >= 4)
meps$heart_told <- 100 * meps$heart
traits <- c("woman", "low", "unwell", "heart_told")
same <- t(sapply(traits, jump, h = 5))
round(same[, 1:4], 1)
```

               jump  se  low high
    woman       5.2 4.6 -3.8 14.1
    low        -2.0 3.7 -9.3  5.2
    unwell     -0.8 3.2 -7.1  5.5
    heart_told -0.5 2.1 -4.7  3.7

``` r
people <- as.vector(table(meps$age)[as.character(55:74)])
heads <- data.frame(age = 55:74, people = people)
heap <- jump("people", 10, data = heads, weights = rep(1, 20))
round(heap, 1)
```

     jump    se   low  high  left right     n 
     27.7  15.5  -2.7  58.1 319.0 346.7  20.0 

{{% lectures/then %}}
More checks, and one that is less tidy
{{% /lectures/then %}}
{{% /lectures/code %}}

## Money and visits: no step we can see

Insurance is a means. The director asked about money paid and visits made. Both
are totals for a whole year, which makes trouble at age 65.

Somebody of 65 on 31 December had Medicare open by age for only part of the
year, about half on average. So 26 in 100 of them had public
insurance and no private one, between 17 at 64 and
44 at 66. Being uninsured escapes this, since one month
of cover counts. A year's total mixes the two sides. So we leave out age 65 and
carry both lines to it.

<figure id="fig-money">
<img src="figures/fig-money-1.svg" alt="Two panels of dots by age from 55 to 75. Money paid out of pocket scatters widely between about 1,000 and 2,200 dollars. Office visits rise slowly, from about 7 to about 11. In both panels the two straight lines arrive at age 65 at nearly the same height." loading="lazy">
<figcaption>Figure 4: Averages by age in 2022, with straight lines over ten ages a side. Age 65 (open circle) is left out of the lines.</figcaption>
</figure>
{{% lectures/table id="tbl-money" %}}

<div class="table-scroll">

| What, ages a side | Step |  95% interval |
|:------------------|-----:|--------------:|
| Paid, 5 ages      | -633 | -1,187 to -78 |
| Paid, 7 ages      | -177 |   -650 to 296 |
| Paid, 10 ages     |   39 |   -404 to 483 |
| Visits, 5 ages    | -1.4 |   -3.6 to 0.8 |
| Visits, 7 ages    | -0.4 |   -2.2 to 1.5 |
| Visits, 10 ages   |  0.1 |   -1.5 to 1.7 |

</div>

<!--slot-->
Table 3: Steps at 65 in yearly totals, age 65 left out. Money in US dollars.
{{% /lectures/table %}}

In <a href="#fig-money" class="quarto-xref">Figure 4</a> the lines arrive at 65 close together. In <a href="#tbl-money" class="quarto-xref">Table 3</a> every
interval for visits includes zero. Money is less steady: a fall of
633 dollars with five ages a side, with an interval that
stops short of zero, yet a rise of 39 with ten. One
interval in six that misses zero, while its neighbours disagree, is no finding.

Nor is this "no change". The intervals leave room for a fall of several hundred
dollars, or a rise of more than a visit a year. Studies with far more people
found that reaching 65 does increase the use of medical services.[^7] One year
of one survey may be too small to see it.

{{% lectures/code %}}

``` r
meps$pub <- 100 * (meps$insurance == "public")
round(by_age("pub", 63:68))
```

    [1] 20 17 26 44 47 48

``` r
show <- function(v, h) jump(v, h, leave = TRUE)
rows <- expand.grid(h = c(5, 7, 10), v = c("paid", "visits"),
                    stringsAsFactors = FALSE)
money <- t(mapply(show, rows$v, rows$h))
data.frame(rows, round(money[, 1:4], 1), row.names = NULL)
```

       h      v   jump    se     low  high
    1  5   paid -632.5 282.8 -1186.8 -78.3
    2  7   paid -177.2 241.3  -650.2 295.8
    3 10   paid   39.5 226.4  -404.3 483.3
    4  5 visits   -1.4   1.1    -3.6   0.8
    5  7 visits   -0.4   1.0    -2.2   1.5
    6 10 visits    0.1   0.8    -1.5   1.7

``` r
# and with age 65 kept, for comparison
round(sapply(c("paid", "visits"), function(v)
  jump(v, 5)[c("jump", "low", "high")]), 1)
```

           paid visits
    jump -135.3    0.2
    low  -584.0   -2.1
    high  313.4    2.4

``` r
ages <- 55:75
panel <- c("Paid out of pocket (US$)",
           "Office visits in the year")
vars <- c("paid", "visits")
spots <- do.call(rbind, lapply(1:2, function(i) {
  data.frame(age = ages, y = by_age(vars[i], ages),
             panel = panel[i])
}))
# the two fitted lines, age 65 left out
lines <- do.call(rbind, lapply(1:2, function(i) {
  d <- meps[meps$age %in% c(55:64, 66:75), ]
  d$x <- d$age - 65
  d$past <- as.numeric(d$age > 65)
  fit <- lm(d[[vars[i]]] ~ past * x, d, weights = weight)
  ends <- data.frame(past = c(0, 0, 1, 1), x = c(-10, 0, 0, 10))
  data.frame(age = ends$x + 65, panel = panel[i],
    past = ends$past, y = predict(fit, ends))
}))
spots$panel <- factor(spots$panel, panel)
lines$panel <- factor(lines$panel, panel)
spots$kind <- ifelse(spots$age == 65, "out",
                     ifelse(spots$age < 65, "before", "after"))
ggplot(spots, aes(age, y)) +
  geom_vline(xintercept = 65, linetype = "dashed",
             colour = "grey60") +
  geom_point(aes(shape = kind, colour = kind), size = 2.5) +
  geom_line(data = lines, aes(group = past), linewidth = 0.8) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_shape_manual(values = c(before = 16, after = 17,
                                out = 1)) +
  scale_colour_manual(values = c(before = teal, after = brown,
                                 out = "black")) +
  expand_limits(y = 0) +
  labs(x = "Age in years", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## What the line cannot tell apart

A step at 65 is the sum of everything that starts at 65. Medicare does. So may
other things: many people stop working around that age, begin to draw a pension
or gain other benefits. Our copy of the survey does not record work. This design
cannot separate Medicare from retirement.

The survey adds a line of its own. It fills in Medicare for some people of 65 and
over who did not report it, for instance if they receive Social Security, the
public pension. No such rule applies below 65. A part of the step may come from
this editing and not from any change in people's lives.

And the answer is local: it speaks of people near their 65th birthday, not of
covering somebody of 40. If the question is what *having Medicare* does, the
birthday only raises the chance of having it. Such a cut-off is **fuzzy**. The
birthday then serves as an [instrument](/lectures/causal-inference/instruments/): divide
the step in the result by the step in the share who have Medicare, the Wald
estimate, and the answer is about the compliers. Our copy does not say who has
Medicare.

{{% lectures/deeper %}}
For the analyst: fuzzy cut-offs and the report
<!--slot-->

In a fuzzy design the chance of the treatment \(T\) jumps at the cut-off, but not
from 0 to 1. The effect is a ratio of two steps:

$$\tau_F = \frac{\text{step in } y}{\text{step in } T}$$

It needs what any instrument needs, here at the line. The **exclusion
restriction**: the line acts on \(y\) only through <span class="lc-nowrap">\(T\).</span> **Monotonicity**:
nobody is moved the wrong way. People who have Medicare before 65, because of a
disability or certain illnesses, are always takers. Here \(T\) would be "on
Medicare". Dividing by the step in "insured at all" would be wrong, since the
birthday also swaps one insurance for another in many who stay insured. Fit both
steps with the same bandwidth, and take the error from the delta method or a
bootstrap. A division by a small step is unsteady
([Offered Is Not Taken](/lectures/causal-inference/instruments/) shows how).

**A recipe.** State the rule, the cut-off and how the running variable was
recorded. Plot averages by value before fitting. Fit a line on each side, at
several bandwidths chosen beforehand. Try false cut-offs, fixed traits and the
count of people. Name what else starts at the line. Avoid high-degree
polynomials.

Sharp rules are common in medicine too. In a South African study, people with HIV
whose count of a kind of immune cell was just under the line for starting
treatment had a 35% lower risk of dying at any moment than those just over it (95%
interval 6% to 55% lower).[^8] Among very ill people admitted to hospital in an
emergency in the United States, deaths within a week were about a point lower
just past 65.

**For a report**: "Among 3,189 people aged 60 to 69 in US
households in 2022, the weighted share uninsured all year stepped down by
4.4 points at age 65 (95% interval
1.3 to 7.6; local linear fits,
five ages a side, age in whole years taken at its midpoint, errors ignoring the
survey's clusters). With ten ages a side it was 3.6. The
design does not separate Medicare from retirement or from the survey's editing
of Medicare reports." The 188 people without an age at the end of the
year are left out.

{{% lectures/code %}}

``` r
round(c(five[c("jump", "low", "high", "n")],
        age_missing = no_age), 1)
```

           jump         low        high           n age_missing 
           -4.4        -7.6        -1.3      3189.0       188.0 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## What we tell the director

> At the 65th birthday, the share of US residents with no insurance all year
> dropped by about 4 points in 2022, from about
> 6 in 100 to under 2. We
> cannot see a change in what people paid or how often they went to a doctor,
> and we cannot rule one out. Other things start at 65 too.

So can a birthday be an experiment? It can stand in for one, close to the line,
for what changes there for no other reason. For a few in every hundred, the line
is the difference between a year with no insurance and a year with some. For
many more it changes which insurance they have. Whether it changes their wallet
or their health, this survey cannot say.

"Then bring a rule with more people," says the director. The health officer has
one: from July 2011, California would no longer let a driver skip the question
"Do you want to be an organ donor?" That is a line in time, not in age. What
would have happened without it? That is
[The State That Asked Again](/lectures/causal-inference/differences/).

[^1]: Medicare.gov, "Get started with Medicare" and "When does Medicare
    coverage start": <https://www.medicare.gov/basics/get-started-with-medicare>

[^2]: Agency for Healthcare Research and Quality. Medical Expenditure Panel
    Survey, 2022 full year consolidated data file (HC-243), documentation.
    <https://meps.ahrq.gov/data_files/pufs/h243/h243doc.pdf>

[^3]: The idea and the name go back to a study of students who received an
    award: Thistlethwaite, D. L., & Campbell, D. T. (1960).
    Regression-discontinuity analysis: an alternative to the ex post facto
    experiment. *Journal of Educational Psychology*, 51(6), 309-317.
    <https://doi.org/10.1037/h0044319>

[^4]: Dong, Y. (2015). Regression discontinuity applications with rounding
    errors in the running variable. *Journal of Applied Econometrics*, 30(3),
    422-446. <https://doi.org/10.1002/jae.2369>

[^5]: Kolesár, M., & Rothe, C. (2018). Inference in regression
    discontinuity designs with a discrete running variable. *American Economic
    Review*, 108(8), 2277-2304. <https://doi.org/10.1257/aer.20160945>

[^6]: Gelman, A., & Imbens, G. (2019). Why high-order polynomials should
    not be used in regression discontinuity designs. *Journal of Business &
    Economic Statistics*, 37(3), 447-456.
    <https://doi.org/10.1080/07350015.2017.1366909>

[^7]: Card, D., Dobkin, C., & Maestas, N. (2008). The impact of nearly
    universal insurance coverage on health care utilization: evidence from
    Medicare. *American Economic Review*, 98(5), 2242-2258.
    <https://doi.org/10.1257/aer.98.5.2242>. And the same authors (2009). Does
    Medicare save lives? *Quarterly Journal of Economics*, 124(2), 597-636.
    <https://doi.org/10.1162/qjec.2009.124.2.597>

[^8]: Bor, J., Moscoe, E., Mutevedzi, P., Newell, M.-L., & Bärnighausen, T.
    (2014). Regression discontinuity designs in epidemiology. *Epidemiology*,
    25(5), 729-737. <https://doi.org/10.1097/EDE.0000000000000138>
