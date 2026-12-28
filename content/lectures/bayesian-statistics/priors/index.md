---
title: Where Beliefs Come From
description: >-
  The director would like to write down any belief at all. A prior has to come
  from somewhere others can check, and it can be tested before the first patient
  arrives, by letting it invent patients of its own.
date: 2022-10-01T00:00:00.000Z
weight: 30
tags:
  - probability-theory
  - uncertainty
  - r
math: true
aliases:
  - /lectures/bayes/priors/
  - /lectures/bayes/priors/slide/
params:
  kind: lecture
---


[Curves That Stay in the Family](/lectures/bayesian-statistics/families/) made the sums easy,
and then the doctor confessed. "Six cases a month, and 130 give or take 5: I
made those up while you waited. Where is the first curve supposed to come from?"

The director has a pen ready. "So I can write down anything?"

"No," says **the statistician**.

In [One Patient at a Time](/lectures/bayesian-statistics/updating/) the director's belief,
that one patient in five sent here has heart disease, was a pocket of 100 cards:
20 "ill" and 80 not. Such a **prior**, what we believe before seeing the data,
needs a reason that others can check. Where does a good one come from, and how
do we notice a bad one before any data arrive?

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
bp <- read.csv("../../data/bp.csv")
adults <- bp[!is.na(bp$sbp), ]
c(heart_patients = nrow(heart),
  adults_with_reading = nrow(adults))
```

         heart_patients adults_with_reading 
                    302                5250 

{{% /lectures/code %}}

## Ask for a range, not for a curve

Ask how long the drive to the airport takes, and you hear "about forty
minutes, surely under an hour": a middle and a limit, not a curve. So the
statistician asks that way.

"Give me a middle value for the share, and two limits that you would be very
surprised to see crossed."

"About 20 in 100. Below 10 or above 30 would surprise me very much."

These people and answers are invented.

{{% lectures/walkthrough id="1" %}}
How many cards is the director's answer worth?
<!--slot-->

1.  Read "very surprised" as: 95 times in 100 the share is between the limits.
    For a hump-shaped curve that is about two **standard deviations**, the "give
    or take" of the last chapter, on each side.

    (30 − 10) / 4 = 5 in 100

2.  For a curve made of cards, the number of cards follows from the middle and
    the standard deviation.

    20 × 80 / 5² − 1 = 63

3.  Share the cards out as 20 in 100 "ill".

    63 × 0.20 = 12.6, say 13

4.  The others are "not ill".

    63 − 13 = 50

{{% lectures/result %}}

The director's words are worth about 13 "ill" cards and 50 "not ill".

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{cards} = \frac{m (1 - m)}{s^2} - 1$$

\(m\) is the middle and \(s\) the standard deviation, both as shares of 1.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
middle <- 0.20
limits <- c(0.10, 0.30)   # "very surprised" beyond these
spread <- diff(limits) / 4            # standard deviation
cards <- middle * (1 - middle) / spread^2 - 1
c(spread = spread, cards = cards,
  ill = middle * cards, well = (1 - middle) * cards)
```

    spread  cards    ill   well 
      0.05  63.00  12.60  50.40 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So the words have a size, as "give or take 5" was worth 16 women. The pocket of
100 cards, read back as words, says "very surprised below
13 or above 28". That is surer
than the director turns out to be (<a href="#fig-words" class="quarto-xref">Figure 1</a>).

<figure id="fig-words">
<img src="figures/fig-words-1.svg" alt="Two hump-shaped curves over the share with heart disease, both with their top near 20 in 100. The dashed curve for 100 cards is taller and narrower. The solid curve for 63 cards is lower and wider, and nearly fills the space between two dotted lines at 10 and 30." loading="lazy">
<figcaption>Figure 1: The director’s own limits, dotted, give a wider curve (solid) than the pocket of 100 cards (dashed). The answers are invented.</figcaption>
</figure>

Before accepting the curve, the statistician says it back differently. "So
of your next ten patients, five or more would be ill only 5 times
in 100?" The director agrees.

Be generous with limits. In experiments, the ranges people gave for numbers
were systematically too narrow.[^1] So ask: "If a trusted colleague said the
truth lies outside, would that be absurd?" If not, move the limit.
Structured ways of questioning experts exist to curb such habits.[^2] And if the old clinic was unlike ours, its patients should
count for less. The same questions settle how many months the doctor's memory of
dengue deserves.

{{% lectures/deeper %}}
Fitting a curve to the answers exactly
<!--slot-->

Ask for **quantiles**, which are values with a stated share of belief below
them, and never for the two numbers of a beta curve. A common set is a range, a
middle value with even odds on each side, and the two quarter points.

The walkthrough's shortcut uses the variance of a beta with numbers \(a\) and
<span class="lc-nowrap">\(b\),</span> mean <span class="lc-nowrap">\(m = a/(a+b)\):</span>

$$s^2 = \frac{m (1-m)}{a + b + 1}$$

The curve is not quite symmetric, so the shortcut is rough. A computer can
search for the \(a\) and \(b\) whose 2.5% and 97.5% points are the stated
limits.

It finds about 11 and 46, or 57 cards, close
to our 63. The difference is small beside the vagueness of such answers. With more quantiles than two numbers can meet, show the expert the
misfit and ask which answer to revise.

For a measurement with a bell-shaped prior, such as an average pressure, it is
simpler: the middle is halfway between the limits and the standard deviation is
a quarter of the distance.

For a rate with a gamma prior, as for the dengue counts, a middle \(m\) and a
standard deviation \(s\) give the worth in months, <span class="lc-nowrap">\(m / s^2\),</span> and the cases,
<span class="lc-nowrap">\(m^2 / s^2\).</span> Had the doctor's six cases come with "very surprised below 2 or
above 10" (again invented), then \(m = 6\) and <span class="lc-nowrap">\(s = 2\).</span>

That memory is worth 1.5 months, a little more than
the one month that the doctor first claimed. Discounting earlier patients is taken up in
[The Magnesium Affair](/lectures/bayesian-statistics/evidence/).

{{% lectures/code %}}

``` r
miss <- function(log_ab) {
  q <- qbeta(c(0.025, 0.975), exp(log_ab[1]), exp(log_ab[2]))
  sum((q - limits)^2)
}
best <- optim(log(c(13, 50)), miss,
              control = list(reltol = 1e-12))
ab <- exp(best$par)
c(a = ab[1], b = ab[2], cards = sum(ab),
  mean_in_100 = 100 * ab[1] / sum(ab))
```

              a           b       cards mean_in_100 
       10.84950    46.32881    57.17831    18.97485 

``` r
m <- 6
s <- (10 - 2) / 4
worth <- c(cases = m^2 / s^2, months = m / s^2)
worth
```

     cases months 
       9.0    1.5 

``` r
round(qgamma(c(0.025, 0.975), worth[["cases"]],
             worth[["months"]]), 1)
```

    [1]  2.7 10.5

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# the director's words (13, 50) and the earlier pocket (20, 80)
ranges <- rbind(words = qbeta(c(0.025, 0.975), 13, 50),
                pocket = qbeta(c(0.025, 0.975), 20, 80))
round(100 * ranges)
```

           [,1] [,2]
    words    12   31
    pocket   13   28

``` r
library(ggplot2)
x <- seq(0, 0.45, 0.002)
who <- c("63 cards", "100 cards")
curves <- data.frame(
  x = 100 * rep(x, 2),
  height = c(dbeta(x, 13, 50), dbeta(x, 20, 80)),
  who = factor(rep(who, each = length(x)), who))
ggplot(curves, aes(x, height, linetype = who, colour = who)) +
  geom_vline(xintercept = c(10, 30), linetype = "dotted") +
  geom_line(linewidth = 1) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Share with heart disease, in 100", y = "Belief",
       linetype = NULL, colour = NULL)
```

``` r
above <- 1 - pbeta(0.30, 13, 50) # share above 30 in 100
# chance of 0, 1, ..., 10 ill among the next ten patients
ten <- choose(10, 0:10) * beta(13 + 0:10, 50 + 10 - 0:10) /
  beta(13, 50)
five_up <- sum(ten[6:11])
round(100 * c(above_30 = above, five_or_more_of_10 = five_up), 1)
```

              above_30 five_or_more_of_10 
                   4.1                4.9 

{{% lectures/then %}}
Fitting a curve to the answers exactly
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two people who know nothing

A colleague wants no opinion at all: "Every share equally believable." That is
a **flat prior**.

Spread sand evenly along a rubber strip, then stretch one end. The sand is no
longer even, though nobody added a grain. A share can be stretched like that
too. The colleague counts "so many ill in 100". A nurse counts "one patient in
how many is ill". Both say they know nothing.

{{% lectures/walkthrough id="2" %}}
How much do they believe that fewer than 1 in 10 are ill?
<!--slot-->

1.  The colleague gives the same belief to 1 in 100, 2 in 100, and so on to 100
    in 100. Fewer than 10 in 100 are

    9 of the 100 values

2.  The nurse gives the same belief to "one in 1", "one in 2", and so on to "one
    in 100". Fewer than 1 in 10 are "one in 11" onwards, which is

    90 of the 100 values

{{% lectures/result %}}

With the same "no opinion", the colleague says 9 in 100
and the nurse 90 in 100.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
share <- 1:100 / 100   # colleague: 100 shares, equally likely
one_in <- 1:100        # nurse: "one in N", N equally likely
c(colleague = mean(share < 0.1), nurse = mean(1 / one_in < 0.1))
```

    colleague     nurse 
         0.09      0.90 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Software does this too. The S-shaped curve of
[Predicting Yes or No](/lectures/biostatistics/glm/) works with a level on a
longer scale, with no ends, and bends that level into a share. To "know nothing"
about the level, it is tempting to give it a very wide bell curve (<a href="#fig-flat" class="quarto-xref">Figure 2</a>).

<figure id="fig-flat">
<img src="figures/fig-flat-1.svg" alt="Three bar charts over shares from 0 to 100 in ten bars. First, flat on the share: all bars at 10. Second, a narrow bell on the level: bars near 11, a little lower at the two ends. Third, a wide bell on the level: two tall bars of about 41 at the first and last tenth and almost nothing between." loading="lazy">
<figcaption>Figure 2: Belief in each tenth of the share, for three priors. A wide bell on the hidden level piles it up at the two ends.</figcaption>
</figure>
{{% lectures/keynumber %}}
65 in 100
<!--slot-->

is the belief that the wide bell puts on shares below 1 or above 99 in 100.

{{% /lectures/keynumber %}}

It holds that a disease strikes nearly nobody or nearly everybody. A bell with a
standard deviation of 1.5 does so only 0.2 times in 100.

{{% lectures/deeper %}}
Why the scale changes the shape
<!--slot-->

If \(\theta\) is a share and \(\eta = \log\{\theta/(1-\theta)\}\) its **log
odds**, the densities are tied by the stretch between the two scales:

$$p(\eta) = p(\theta)\, \theta (1 - \theta)$$

A flat \(p(\theta) = 1\) therefore gives \(\eta\) the hump
<span class="lc-nowrap">\(\theta(1-\theta)\),</span> a logistic distribution with standard deviation about 1.8.
Going the other way, a normal prior on \(\eta\) with standard deviation \(s\)
piles the share up near 0 and 1 when \(s\) is large. The
standard deviations in <a href="#fig-flat" class="quarto-xref">Figure 2</a> are this <span class="lc-nowrap">\(s\).</span> The bars are exact areas,
\(\Phi(\eta_{\text{high}}/s) - \Phi(\eta_{\text{low}}/s)\).

No rule makes a prior flat on every scale at once. So the useful question is
what a prior says on a scale that a person understands. For regressions, Gelman
and colleagues propose putting every measurement on a common scale first, and
then using a mild bell-like prior with long tails that expects moderate
effects.[^3]

{{% /lectures/deeper %}}

So the colleague cannot escape having an opinion.

{{% lectures/takeaway %}}

No prior knows nothing. Flat on one scale is an opinion on another.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
# belief in each tenth of the share, for a bell-shaped level
tenths <- function(width) {
  diff(pnorm(qlogis(0:10 / 10), 0, width))
}
belief <- rbind(flat = rep(0.1, 10), narrow = tenths(1.5),
                wide = tenths(10))
round(100 * belief)
```

           [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8] [,9] [,10]
    flat     10   10   10   10   10   10   10   10   10    10
    narrow    7   11   11   11   11   11   11   11   11     7
    wide     41    3    2    2    2    2    2    2    3    41

``` r
extreme <- function(width) {  # share below 1 or above 99 in 100
  2 * pnorm(qlogis(0.01), 0, width)
}
round(100 * c(narrow = extreme(1.5), wide = extreme(10)), 1)
```

    narrow   wide 
       0.2   64.6 

``` r
panels <- c("Flat on the share",
            "Level: bell, standard deviation 1.5",
            "Level: bell, standard deviation 10")
bars <- data.frame(
  share = rep(seq(5, 95, 10), 3),
  belief = 100 * as.vector(t(belief)),
  panel = factor(rep(panels, each = 10), panels))
ggplot(bars, aes(share, belief)) +
  geom_col(width = 9, fill = "#0f7981") +
  facet_wrap(~panel, ncol = 1) +
  scale_x_continuous(breaks = seq(0, 100, 20)) +
  labs(x = "Share with heart disease, in 100",
       y = "Belief, in 100")
```

{{% /lectures/code %}}

## Let the prior invent patients

Now a doubt about pressure. We describe blood pressure by a straight line over
age, with three unknown numbers: the average at age 50, what ten more years add
(the **tilt**), and how far people of one age lie from that average. Each gets
a prior. What the three claim together is hard to see.

[The last chapter](/lectures/bayesian-statistics/families/) asked what a memory expects a
month to look like, its **prior predictive** forecast. Do that here: draw three
numbers from the priors, then a person of some age from that line, and repeat.
These people are **simulated**. Only their ages come from real adults,
5,250 examined in the United States in 2017 and 2018.[^4]

The first prior "knows nothing": the average at 50 may be anything from 400
below zero to 400 above, ten years may add or take off 200, and people may
typically lie up to 200 from the line. The second is what a doctor might say
(we invented it). The doctor would be very surprised if

- the average at 50 were below 105 or above 145 mm Hg;
- ten years more added or took off more than 10 mm Hg;
- people of one age typically lay closer than 8 or further than 40 mm Hg from
  their average.

<figure id="fig-invent">
<img src="figures/fig-invent-1.svg" alt="Two scatter plots of blood pressure against age, on the same vertical scale from minus 800 to 800. With the vague prior the dots are spread over the whole frame, half of them below zero. With the mild prior nearly all dots lie in a narrow strip inside the grey band." loading="lazy">
<figcaption>Figure 3: 400 simulated people from each prior. The grey band holds every reading of the real survey.</figcaption>
</figure>

The upper panel of <a href="#fig-invent" class="quarto-xref">Figure 3</a> is nonsense before any patient is measured. Under the first prior 50 in 100
invented people have a blood pressure below zero, and
15 in 100 one above 300. About
1 in 100 are above 700 mm Hg.

The mild prior invents 2 in 100 people below 70
and almost none above 250. About 16 in
100,000 are below zero, so it is not perfect.

Such a look at made-up data, before any real data are used, is a **prior
predictive check**.[^5] A prior like the mild one, which rules out the
absurd and little else, is called **weakly informative**.

{{% lectures/takeaway %}}

Judge a prior by the patients it makes up.

{{% /lectures/takeaway %}}

Units are where priors go wrong. "At most 10" was meant for ten years. Typed in
as "for every year", it lets an 80-year-old's pressure be
600 mm Hg above or below a 20-year-old's.

With all the real adults, both priors give the same line. A wide prior bites where data are thin or a model has many parts: an
[estimate that runs away](/lectures/bayesian-statistics/outcomes/), a
[spread between a few centres](/lectures/bayesian-statistics/hierarchies/), a
[test of no effect](/lectures/bayesian-statistics/comparison/).

{{% lectures/deeper %}}
The check in code, scaling, and software
<!--slot-->

The model is

$$y \sim N\left(\alpha + \beta \, \frac{\text{age} - 50}{10},\; \sigma^2\right)$$

and the two sets of priors are those in the chunk above: for the mild one,
<span class="lc-nowrap">\(\alpha \sim N(125, 10^2)\),</span> <span class="lc-nowrap">\(\beta \sim N(0, 5^2)\),</span> and
<span class="lc-nowrap">\(\log \sigma \sim N(\log 18, 0.4^2)\).</span>

Each simulated person here gets a fresh <span class="lc-nowrap">\(\alpha\),</span> \(\beta\) and <span class="lc-nowrap">\(\sigma\),</span>
which shows what the prior claims about one person. To see what it claims about
a whole study, draw the three numbers once, simulate a data set of the planned
size, and repeat, looking at several. Gabry and colleagues show a case in which
common "vague" priors produced data that were impossible for the
subject.

**Scale first.** Centre each measurement and express it in a unit in which a
step of one is a sensible step, such as a decade or a standard deviation. Then
one prior means the same thing for age and for cholesterol.

**In `brms`**, which [a later chapter](/lectures/bayesian-statistics/computation/) uses,
slopes get a flat prior unless you set one, so set them. It also places its
prior for the level at the average of the predictors, here the average age. To
mean "at 50", count `decades` from 50, write the formula as
`pressure ~ 0 + Intercept + decades`, and give the priors
`prior(normal(125, 10), class = b, coef = Intercept)`,
`prior(normal(0, 5), class = b, coef = decades)` and, for the spread,
`prior(lognormal(log(18), 0.4), class = sigma)`. Then
`brm(..., sample_prior = "only")` draws from the priors alone.

**Both priors on all the adults.** With the spread around the line taken as
known, the posterior of level and tilt has a formula.

{{% lectures/code %}}

``` r
X <- cbind(1, (adults$age - 50) / 10)
s <- sd(lm.fit(X, adults$sbp)$residuals) # spread around the line
fitted_with <- function(m, sd) {
  precision <- crossprod(X) / s^2 + diag(1 / sd^2)
  solve(precision, crossprod(X, adults$sbp) / s^2 + m / sd^2)
}
round(cbind(vague = fitted_with(c(0, 0), c(200, 100)),
            mild = fitted_with(c(125, 0), c(10, 5))), 2)
```

           [,1]   [,2]
    [1,] 126.42 126.42
    [2,]   5.27   5.26

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# level: average at 50; tilt: per ten years; spread: around it
invent <- function(n, level, tilt, spread) {
  age <- sample(adults$age, n, replace = TRUE)
  a <- rnorm(n, level[1], level[2])
  b <- rnorm(n, tilt[1], tilt[2])
  s <- spread(n)
  data.frame(age, pressure = rnorm(n, a + b * (age - 50) / 10, s))
}
set.seed(1)
vague <- invent(1e5, c(0, 200), c(0, 100),
                function(n) runif(n, 0, 200))
mild <- invent(1e5, c(125, 10), c(0, 5),
               function(n) rlnorm(n, log(18), 0.4))
claims <- function(d) {
  c(below_0 = mean(d$pressure < 0),
    below_70 = mean(d$pressure < 70),
    above_250 = mean(d$pressure > 250),
    above_300 = mean(d$pressure > 300),
    above_700 = mean(d$pressure > 700))
}
says <- rbind(vague = claims(vague), mild = claims(mild))
signif(100 * says, 2)
```

          below_0 below_70 above_250 above_300 above_700
    vague  50.000     60.0    19.000    15.000       1.1
    mild    0.016      1.8     0.023     0.001       0.0

``` r
kinds <- c("Prior that knows nothing", "Mild prior")
shown <- rbind(vague[1:400, ], mild[1:400, ])
shown$kind <- factor(rep(kinds, each = 400), kinds)
ggplot(shown, aes(age, pressure)) +
  annotate("rect", xmin = -Inf, xmax = Inf,
           ymin = min(adults$sbp), ymax = max(adults$sbp),
           fill = "#dadbdb") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(size = 1.1, alpha = 0.6) +
  facet_wrap(~kind, ncol = 1) +
  coord_cartesian(ylim = c(-800, 800)) +
  labs(x = "Age, years", y = "Pressure, mm Hg")
```

{{% lectures/then %}}
The check in code, scaling, and software
{{% /lectures/then %}}
{{% /lectures/code %}}

## A sceptic and an enthusiast

Is resting blood pressure higher in patients with heart disease, meaning an
artery of the heart narrowed by more than half? Before anybody computes the gap,
three colleagues, all invented, say what they expect.

{{% lectures/table %}}
<div class="table-scroll">

| Who          | Middle | Very surprised if the gap is |
|--------------|--------|------------------------------|
| Director     | 0      | beyond 5 either way          |
| Statistician | 0      | beyond 20 either way         |
| Doctor       | 15     | below 5 or above 25          |

</div>
<!--slot-->
The expected gap in mm Hg (ill minus not ill), written down first.
{{% /lectures/table %}}

The director holds a **sceptical prior**, centred on "no difference" and hard to
move. The doctor's is an **enthusiastic prior**, centred on a hoped-for
difference, and the statistician's is weakly informative. For two real
radiotherapy trials, clinicians' expectations were turned into a sceptical and
an enthusiastic prior.[^6] For watching a running trial, see [May We Stop Now?](/lectures/bayesian-statistics/trials/).

Now, among all 302 patients, the 138 with
heart disease have a pressure 5.1 mm Hg higher on average,
with a 95% confidence interval from
1.2 to
9.1. The **standard error**, the
typical miss of such a figure, is 2.0.

To combine a belief with it,
[the last chapter](/lectures/bayesian-statistics/families/) gave the rule: a weighted average,
where the surer side weighs more.

{{% lectures/walkthrough id="3" %}}
What does the sceptical director believe after all patients?
<!--slot-->

1.  The director expects 0, very surprised beyond 5. So the standard deviation
    is half of 5.

    5 / 2 = 2.5 mm Hg

2.  The weight of a side is one over its standard deviation squared.

    director: 1 / 2.5² = 0.16

    patients: 1 / 2.04² = 0.24

3.  Take the weighted average of 0 and 5.1.

    0.24 × 5.1 / 0.40 = 3.1

4.  The new doubt is one over the total weight, then the square root.

    √(1 / 0.40) = 1.6 mm Hg

{{% lectures/result %}}

The director now believes in 3.1 mm Hg, with a 95%
credible interval from about 0 to
6.2.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{mean after} = \frac{w_0 m_0 + w_1 d}{w_0 + w_1}$$

\(m_0\) is the prior's middle, \(d\) the gap in the data, and each \(w\) is one
over a standard deviation squared.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

A **credible interval** holds the unknown with the stated probability, given
the prior and the model. <a href="#fig-three" class="quarto-xref">Figure 4</a> follows all three colleagues as the patients
arrive in a shuffled order.

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Four panels of horizontal intervals for the director, statistician and doctor. Before any patient, the doctor sits far to the right of the other two. After 20 patients the three still differ widely. After 100 they are closer. After all 302 they are near 3, 5 and 7 mm Hg, with overlapping intervals." loading="lazy">
<figcaption>Figure 4: Three priors, then the same patients. Dots: middle values; lines: 95% credible intervals; cross: the patients’ own gap.</figcaption>
</figure>

After 20 patients the gap in the data is −2.3 mm Hg,
and the doctor still believes in 10: the prior does
the talking. Counted in patients, the director's prior is worth about
200, the doctor's 50 and the
statistician's 13. After all 302 the three stand at
3.1, 4.9 and
6.5 mm Hg. All three now think that the gap is very
probably above zero (97 in 100 or more). They disagree about
its size. That the gap is above 5 mm Hg gets 11 in 100 from the
director and 79 in 100 from the doctor.

302 patients do not settle the size. If the gap stayed the same, the
sceptic and the enthusiast would be within 1 mm Hg of each other only after
about 1,400 patients. Nor does any of it say why. The ill are
older, 57 years against
53, and all were sent for an X-ray. The
gap describes who came, not what heart disease does.

{{% lectures/deeper %}}
The sums, a check, and the sentence for a paper
<!--slot-->

The patients' gap \(d\) is treated as normally distributed around the true gap
\(\delta\) with a **known** standard error <span class="lc-nowrap">\(e\).</span> With a normal prior
<span class="lc-nowrap">\(\delta \sim N(m_0, s_0^2)\),</span> the posterior is normal with

$$\text{variance} = \frac{1}{1/s_0^2 + 1/e^2}$$

and mean equal to that variance times <span class="lc-nowrap">\(m_0/s_0^2 + d/e^2\).</span> Taking \(e\) from
the data as known is fine with hundreds of patients. With 20 it makes the
intervals somewhat too narrow, and a model that also treats the spread as
unknown is better.

**Against brute force**, we multiply prior and likelihood on a fine grid and
compare.

**A known truth.** All here is **simulated**: draw a true gap from a prior, draw
a study's gap around it, form the 95% interval, and count how often it holds
the truth. With the same prior for drawing and for analysing it should be 95 in
100. Then let the truth be 10 mm Hg and analyse with the sceptic's prior.

In our run the interval held the truth 95 times in 100 in the first
case and only 23 in the second. A sceptic is well protected against
noise and badly placed if the effect is real and large.

**For a report.** "We assumed a normal prior for the difference in mean resting
pressure with mean 0 and standard deviation 10 mm Hg, since a gap beyond 20
would surprise us. The posterior mean was 4.9 mm Hg (95% credible
interval 1.0 to 8.9). A
sceptical prior (standard deviation 2.5) gave 3.1
(0.0 to 6.2) and an
enthusiastic one (mean 15, standard deviation 5)
6.5
(2.9 to 10.2)."

{{% lectures/code %}}

``` r
g <- seq(-20, 30, 0.01)
h <- dnorm(g, 0, 2.5) * dnorm(full[["gap"]], g, full[["se"]])
h <- h / sum(h)
c(grid = sum(g * h), formula = sceptic[["mean"]])
```

        grid  formula 
    3.096079 3.096079 

``` r
set.seed(2)
covers <- function(truth, m, s, e = full[["se"]]) {
  d <- rnorm(length(truth), truth, e)
  v <- 1 / (1 / s^2 + 1 / e^2)
  mean(abs(v * (m / s^2 + d / e^2) - truth) < 1.96 * sqrt(v))
}
right <- covers(rnorm(1e5, 0, 2.5), 0, 2.5)
wrong <- covers(rep(10, 1e5), 0, 2.5)
c(same_prior = right, truth_10_sceptic = wrong)
```

          same_prior truth_10_sceptic 
             0.94999          0.23100 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# difference in mean pressure, ill minus not ill
gap <- function(d) {
  ill <- d$trestbps[d$disease]
  not <- d$trestbps[!d$disease]
  c(gap = mean(ill) - mean(not),
    se = sqrt(var(ill) / length(ill) + var(not) / length(not)))
}
set.seed(1)
arrival <- sample(nrow(heart)) # a shuffled order of arrival
data <- sapply(c(20, 100, nrow(heart)), function(n) {
  gap(heart[arrival[1:n], ])
})
colnames(data) <- c("n20", "n100", "all")
round(data, 1)
```

         n20 n100 all
    gap -2.3  5.4 5.1
    se   8.2  3.8 2.0

``` r
full <- data[, "all"]
```

``` r
# posterior of the gap: prior (middle m, sd s) and data
update_gap <- function(m, s, data) {
  w0 <- 1 / s^2                 # weight of the prior
  w1 <- 1 / data[["se"]]^2      # weight of the data
  mean <- (w0 * m + w1 * data[["gap"]]) / (w0 + w1)
  sd <- sqrt(1 / (w0 + w1))
  c(mean = mean, sd = sd, low = mean - 1.96 * sd,
    high = mean + 1.96 * sd)
}
sceptic <- update_gap(0, 2.5, full)
round(sceptic, 2)
```

    mean   sd  low high 
    3.10 1.58 0.00 6.19 

``` r
who <- c("Director", "Statistician", "Doctor")
mids <- c(0, 0, 15)
sds <- c(2.5, 10, 5)
at_start <- t(sapply(1:3, function(i) {
  c(mean = mids[i], low = mids[i] - 1.96 * sds[i],
    high = mids[i] + 1.96 * sds[i])
}))
seen <- lapply(1:3, function(j) {
  t(sapply(1:3, function(i) {
    u <- update_gap(mids[i], sds[i], data[, j])
    u[c("mean", "low", "high")]
  }))
})
rows <- c(list(at_start), seen)
names(rows) <- c("Before any patient", "After 20 patients",
                 "After 100 patients", "After all 302")
round(do.call(rbind, rows), 1)
```

          mean   low high
     [1,]  0.0  -4.9  4.9
     [2,]  0.0 -19.6 19.6
     [3,] 15.0   5.2 24.8
     [4,] -0.2  -4.9  4.5
     [5,] -1.4 -13.8 11.0
     [6,] 10.3   1.9 18.7
     [7,]  1.7  -2.4  5.7
     [8,]  4.7  -2.2 11.6
     [9,]  8.9   3.0 14.8
    [10,]  3.1   0.0  6.2
    [11,]  4.9   1.0  8.9
    [12,]  6.5   2.9 10.2

``` r
stages <- names(rows)
dots <- do.call(rbind, lapply(1:4, function(j) {
  data.frame(who = factor(who, rev(who)), rows[[j]],
             stage = factor(stages[j], stages))
}))
crosses <- data.frame(gap = data["gap", ],
                      stage = factor(stages[2:4], stages))
ggplot(dots, aes(mean, who)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = who),
               linewidth = 1, colour = "#0f7981") +
  geom_point(size = 3) +
  geom_point(data = crosses, aes(gap, y = 2), shape = 4,
             size = 4, stroke = 1.3, colour = "#8a4b00") +
  facet_wrap(~stage, ncol = 1) +
  labs(x = "Gap in resting pressure, mm Hg", y = NULL)
```

``` r
after <- seen[[3]]                     # all patients
sds_after <- sapply(1:3, function(i) {
  update_gap(mids[i], sds[i], full)[["sd"]]
})
# probability that the gap is above 0, and above 5
above <- function(x) {
  pnorm(x, after[, "mean"], sds_after, lower.tail = FALSE)
}
positive <- above(0)
over5 <- above(5)
round(100 * rbind(positive, over5))
```

             [,1] [,2] [,3]
    positive   98   99  100
    over5      11   49   79

``` r
# patients needed until sceptic and enthusiast are 1 mm Hg apart,
# if the gap in the data stayed as it is
apart <- function(n) {
  d <- c(gap = full[["gap"]],
         se = full[["se"]] * sqrt(nrow(heart) / n))
  update_gap(15, 5, d)[["mean"]] - update_gap(0, 2.5, d)[["mean"]]
}
needed <- uniroot(function(n) apart(n) - 1, c(100, 1e5))$root
needed
```

    [1] 1375.562

``` r
# how many patients each prior is worth
worth_gap <- nrow(heart) * full[["se"]]^2 / sds^2
round(worth_gap)
```

    [1] 200  13  50

{{% lectures/then %}}
The sums, a check, and the sentence for a paper
{{% /lectures/then %}}
{{% /lectures/code %}}

## Write it down before you look

A prior chosen after seeing the data counts the data twice. So:

1.  write each prior and its reason, with a date, before opening the data;
2.  let it invent patients, and fix it while that is still allowed;
3.  after the data, show what other reasonable priors give;
4.  if you changed a prior after looking, say so.

Reporting guidelines ask for the same.[^7] We have handled this folder
for several chapters, so our three priors are only for practice.

## Two unknowns make a map

Back to the line for pressure. For a pair of numbers, here the average
at 50 and the tilt, belief is a hill on a flat map. Here are our mild prior and what 20 real adults, picked at
random, make of it.

<figure id="fig-map">
<img src="figures/fig-map-1.svg" alt="A map with the average pressure at 50 across and the change per ten years upwards. A large dashed oval marks the prior, from about 100 to 150 across and minus 12 to 12 up. Inside it a much smaller dark hill with a solid ring lies above zero tilt." loading="lazy">
<figcaption>Figure 5: Our belief about the line as a map. Dashed ring: 95% of the mild prior. Dark hill and solid ring: after 20 adults.</figcaption>
</figure>

In <a href="#fig-map" class="quarto-xref">Figure 5</a> the wide ring of the prior shrinks to a small hill, centred near
127 mm Hg at 50 and a tilt of
3 per ten years. All 5,250 adults give
126 and 5.

So the director may not write down just anything. A prior answers a question
that a person can understand, is said back to them, invents patients who could
exist, and is written before the answer is known. The report shows what other
priors give.

"Lovely map," says the doctor. "Now add sex, chest pain, cholesterol." Two
unknowns we can draw. What about ten, or two hundred?

Next: [From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/).

{{% lectures/code %}}

``` r
set.seed(1)
few <- adults[sample(nrow(adults), 20), ]
map <- expand.grid(level = seq(98, 156, 0.5),
                   tilt = seq(-13, 14, 0.25),
                   spread = seq(6, 45, 1))
log_prior <- dnorm(map$level, 125, 10, log = TRUE) +
  dnorm(map$tilt, 0, 5, log = TRUE) +
  dlnorm(map$spread, log(18), 0.4, log = TRUE)
log_data <- 0
for (i in seq_len(nrow(few))) {
  line <- map$level + map$tilt * (few$age[i] - 50) / 10
  log_data <- log_data +
    dnorm(few$sbp[i], line, map$spread, log = TRUE)
}
# both as heights that add up to 1, summed over the spread
height <- function(l) {
  h <- exp(l - max(l))
  aggregate(p ~ level + tilt, FUN = sum,
            data = data.frame(map[, 1:2], p = h / sum(h)))
}
before <- height(log_prior)
after20 <- height(log_prior + log_data)
middle <- c(level = sum(after20$level * after20$p),
            tilt = sum(after20$tilt * after20$p))
round(middle, 1)
```

    level  tilt 
    127.2   3.2 

``` r
line <- coef(lm(sbp ~ I((age - 50) / 10), data = adults))
round(line, 1) # all adults, for comparison
```

         (Intercept) I((age - 50)/10) 
               126.4              5.3 

``` r
# the height above which a share of the belief lies
ring <- function(p, share = 0.95) {
  s <- sort(p, decreasing = TRUE)
  s[which(cumsum(s) >= share)[1]]
}
ggplot(after20, aes(level, tilt)) +
  geom_raster(aes(fill = p)) +
  geom_contour(aes(z = p), breaks = ring(after20$p),
               colour = "#161c26") +
  geom_contour(data = before, aes(z = p), breaks = ring(before$p),
               colour = "#8a4b00", linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dotted") +
  scale_fill_gradient(low = "white", high = "#0f7981",
                      guide = "none") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  labs(x = "Average at 50, mm Hg", y = "Ten years add, mm Hg")
```

{{% /lectures/code %}}

[^1]: Soll, J. B., & Klayman, J. (2004). Overconfidence in interval
    estimates. *Journal of Experimental Psychology: Learning, Memory, and
    Cognition*, 30(2), 299-314. <https://doi.org/10.1037/0278-7393.30.2.299>

[^2]: O'Hagan, A. (2019). Expert knowledge elicitation: subjective but
    scientific. *The American Statistician*, 73(sup1), 69-81.
    <https://doi.org/10.1080/00031305.2018.1518265>

[^3]: Gelman, A., Jakulin, A., Pittau, M. G., & Su, Y.-S. (2008). A weakly
    informative default prior distribution for logistic and other regression
    models. *The Annals of Applied Statistics*, 2(4), 1360-1383.
    <https://doi.org/10.1214/08-aoas191>

[^4]: Heart patients: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano,
    R. (1989). *Heart Disease* &#91;dataset&#93;. <https://doi.org/10.24432/C52P4X>,
    CC BY 4.0. Adults: National Health and Nutrition Examination Survey 2017 to
    2018, National Center for Health Statistics,
    <https://wwwn.cdc.gov/nchs/nhanes/>.

[^5]: Gabry, J., Simpson, D., Vehtari, A., Betancourt, M., & Gelman, A.
    (2019). Visualization in Bayesian workflow. *Journal of the Royal
    Statistical Society: Series A*, 182(2), 389-402.
    <https://doi.org/10.1111/rssa.12378>

[^6]: Parmar, M. K. B., Griffiths, G. O., Spiegelhalter, D. J., Souhami,
    R. L., Altman, D. G., & van der Scheuren, E. (2001). Monitoring of large
    randomised clinical trials: a new approach with Bayesian methods. *The
    Lancet*, 358(9279), 375-381.
    <https://doi.org/10.1016/S0140-6736(01)05558-1>

[^7]: Kruschke, J. K. (2021). Bayesian analysis reporting guidelines.
    *Nature Human Behaviour*, 5(10), 1282-1291.
    <https://doi.org/10.1038/s41562-021-01177-7>
