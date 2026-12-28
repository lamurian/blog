---
title: Better for Whom?
description: >-
  The average patient does better with the new care. Will mine? We see why the
  scale matters, how splitting a trial into groups invents differences, and how
  a claim that a treatment works better for some people can be tested.
date: 2022-07-23T00:00:00.000Z
weight: 130
tags:
  - causal-inference
  - study-design
  - machine-learning
  - r
math: true
aliases:
  - /lectures/causal/heterogeneity/
  - /lectures/causal/heterogeneity/slide/
params:
  kind: lecture
---


The last chapter,
[The Doctor Reacts](/lectures/causal-inference/time-varying/), ended with a medicine that
works on average. "My next patient is not an average," says the doctor.

The health officer brings a real trial from Ghana.[^1] Chance decided which
of 32 health centres let nurses treat high blood pressure, on top of health
insurance. The other centres gave insurance only. After a year, the upper number
of the blood pressure, in millimetres of mercury (mm Hg), had fallen
2.9 further with nurses. Plausible values run from
−1.0 to 6.8 (a 95% confidence
interval), as [Randomise the Village](/lectures/community-epidemiology/trial/) works out.

"So on average it does nothing," says the doctor. "In my patients it does."

Neither half follows. Our sum leaves room for a useful gain, and the authors,
with a fuller model, put their whole interval above zero. And when may we say
that an effect differs between kinds of people?

{{% lectures/code %}}

``` r
library(ggplot2)
ghana <- read.csv("../../data/ghana.csv") # a real trial
ghana$fall <- ghana$sbp_0 - ghana$sbp_12  # mm Hg, over a year
done <- ghana[!is.na(ghana$fall), ]
# which of the 32 centres had nurses
nurse <- as.vector(tapply(done$arm == "nurses", done$centre, any))
# one average for each centre, of the patients in `rows`
by_centre <- function(rows) {
  out <- rep(NA_real_, 32)
  m <- tapply(done$fall[rows], done$centre[rows], mean)
  out[as.integer(names(m))] <- m
  out
}
# nurse centres minus the others, with Welch's t test
compare <- function(x, z = nurse) {
  a <- x[z & !is.na(x)]
  b <- x[!z & !is.na(x)]
  va <- var(a) / length(a)
  vb <- var(b) / length(b)
  df <- (va + vb)^2 /
    (va^2 / (length(a) - 1) + vb^2 / (length(b) - 1))
  est <- mean(a) - mean(b)
  se <- sqrt(va + vb)
  half <- qt(0.975, df) * se
  c(est = est, se = se, low = est - half, high = est + half,
    p = 2 * pt(-abs(est / se), df))
}
whole <- compare(by_centre(seq_len(nrow(done))))
round(whole, 2)
```

      est    se   low  high     p 
     2.87  1.90 -1.03  6.77  0.14 

{{% /lectures/code %}}

## Nobody can show you their own benefit

Will it work for me? To know that, we would need one person's year with nurses
and the same year without. We only ever get one of the two
([What If We Did?](/lectures/causal-inference/question/)).

A weather forecast has the same trouble. "A 70% chance of rain" speaks of many
days like tomorrow, and a forecast of benefit speaks of many people like
you.[^2] The average effect among people who share some traits is called a
**conditional average effect**.

Like me in what? And better by which measure? The second sounds fussy, and it
decides the answer.

## A quarter off is a different saving

A shop takes a quarter off everything: much saved on a coat, little on a pair
of socks. A medicine that cuts risk is such a sale, and your risk is the price.

{{% lectures/walkthrough id="1" %}}
Who gains more from the same medicine?
<!--slot-->

1.  A medicine removes a quarter of everybody's risk of a stroke within five
    years. We made these numbers up.

    risk with it = risk without × 0.75

2.  Low risk: 4 in 100 becomes 3 in 100.

    spared: 1 in 100

3.  High risk: 20 in 100 becomes 15.

    spared: 5 in 100

4.  To spare one stroke, how many of each must take it?

    low: 100 / 1 = 100

    high: 100 / 5 = 20

{{% lectures/result %}}

The same medicine, with the same ratio, spares
5 times as many strokes among people at high
risk.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
ratio <- 0.75                     # a quarter off, invented
without <- c(low = 4, high = 20)  # strokes in 100, five years
treated <- ratio * without
fewer <- without - treated
rbind(without, treated, fewer, to_treat = 100 / fewer)
```

             low high
    without    4   20
    treated    3   15
    fewer      1    5
    to_treat 100   20

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Is it better for the second person? As a ratio, no. In strokes avoided, by far.
A difference between kinds of people, which
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/) called **effect
modification**, means something only once the scale is named. For a decision,
count the people helped.

{{% lectures/takeaway %}}

Before asking whether an effect differs, say what is measured: the ratio of the
risks, or the number of people spared.

{{% /lectures/takeaway %}}

The formulas follow.

{{% lectures/deeper %}}
Scales, and the quantity we are after
<!--slot-->

Write \(Y(1)\) and \(Y(0)\) for one person's result with and without the
treatment, and \(X\) for their traits. The conditional average effect is

$$\tau(x) = E\,[\,Y(1) - Y(0) \mid X = x\,]$$

For a yes-or-no result, let \(p_0(x)\) be the risk without treatment and
\(p_1(x)\) with it. The risk ratio is <span class="lc-nowrap">\(RR = p_1 / p_0\).</span> The risk difference is

$$p_0 - p_1 = p_0 \times (1 - RR)$$

and the number needed to treat is its inverse. So a risk ratio that is the same
for all, with risks \(p_0\) that differ, **must** give risk differences that
differ. Whenever a treatment does something and the starting risks differ, the
effect is uneven on at least one of the two scales. A logistic regression adds
its own scale, the odds ratio: an interaction term of zero there does not mean
that the risk differences are equal. For decisions, the PATH statement holds the absolute
difference to be the most relevant.

{{% /lectures/deeper %}}

Now, which patients should we look at?

## Trait by trait, something turns up

The obvious plan is to split the trial by one trait at a time and compare nurses
with insurance inside each group, a **subgroup analysis**. Each centre still
gives one average.

<figure id="fig-subgroups">
<img src="figures/fig-subgroups-1.svg" alt="Fifteen estimates with intervals, for everybody and for both sides of seven traits. Everybody: 2.9 mm Hg. Most intervals cross zero and overlap widely. Women stand out, 6.3 with an interval from 1.3 to 11.2, while men are at -0.9, from -7.9 to 6.1." loading="lazy">
<figcaption>Figure 1: The real trial in Ghana: the extra fall in pressure with nurses, inside 14 groups, one trait at a time. Lines are 95% confidence intervals.</figcaption>
</figure>

"There," says the doctor, a finger on <a href="#fig-subgroups" class="quarto-xref">Figure 1</a>. For women the nurses added
6.3 mm Hg (1.3 to
11.2), for men −0.9
(−7.9 to 6.1). "Nurses help women
and not men."

But we took seven looks
([Looking Too Often](/lectures/statistics/multiplicity/)), and there is a second
fault.

{{% lectures/code %}}

``` r
# seven traits, each splitting the patients in two
yes <- list(
  done$sex == "female", done$age >= 60, done$literate == 1,
  done$sbp_0 >= 150, done$dbp_0 >= 90, done$urban == 1,
  done$doctors > 0)
groups <- c(
  "Women", "Men", "60 or older", "Under 60",
  "Can read", "Cannot read", "Pressure 150 or more",
  "Pressure under 150", "Lower number 90 or more",
  "Lower number under 90", "Town centre", "Country centre",
  "Centre with a doctor", "Centre without")
# for each trait, two centre averages a centre
two <- lapply(yes, function(s) {
  cbind(by_centre(which(s)), by_centre(which(!s)))
})
each <- do.call(rbind, lapply(two, function(m) {
  rbind(compare(m[, 1]), compare(m[, 2]))
}))
round(data.frame(each, row.names = groups), 2)
```

                              est   se   low  high    p
    Women                    6.26 2.40  1.35 11.18 0.01
    Men                     -0.92 3.42 -7.92  6.09 0.79
    60 or older              2.60 3.28 -4.18  9.37 0.44
    Under 60                 2.42 1.93 -1.52  6.36 0.22
    Can read                 1.56 3.18 -4.97  8.08 0.63
    Cannot read              3.13 2.51 -2.05  8.31 0.23
    Pressure 150 or more     0.99 2.51 -4.17  6.14 0.70
    Pressure under 150       4.94 2.67 -0.56 10.44 0.08
    Lower number 90 or more  3.27 2.15 -1.15  7.69 0.14
    Lower number under 90    3.71 3.00 -2.46  9.87 0.23
    Town centre              1.35 3.05 -5.55  8.25 0.67
    Country centre           4.52 2.94 -2.20 11.23 0.16
    Centre with a doctor     3.84 2.34 -1.15  8.83 0.12
    Centre without           1.62 3.24 -5.70  8.94 0.63

``` r
forest <- data.frame(
  group = c("Everybody", groups),
  trait = factor(c(0, rep(1:7, each = 2))),
  rbind(whole, each))
forest$group <- factor(forest$group, rev(forest$group))
ggplot(forest, aes(est, group)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.3,
                linewidth = 0.7, colour = teal,
                orientation = "y") +
  geom_point(aes(shape = trait == 0), size = 2.6) +
  scale_shape_manual(values = c(16, 18)) +
  facet_grid(trait ~ ., scales = "free_y", space = "free_y") +
  labs(x = "Extra fall with nurses (mm Hg)", y = NULL) +
  theme(legend.position = "none",
        strip.text = element_blank(),
        panel.spacing = unit(4, "pt"))
```

{{% /lectures/code %}}

## Compare the groups with each other

One pupil passes with 61 marks, another fails with 59, and they hardly differ.
"Clear of zero for women, not for men" is such a pass mark. How far apart are
the two estimates?

{{% lectures/walkthrough id="2" %}}
Do the nurses help women more than men?
<!--slot-->

1.  In each centre, take the women's average fall minus the men's. That can be
    done in 31 centres.

2.  Average this gap in the nurse centres, then in the others.

    nurses: 9.96 mm Hg

    insurance only: 2.32 mm Hg

3.  Subtract: how much more the nurses added for women than for men.

    9.96 − 2.32 ≈ 7.65

4.  Its **standard error**, the amount it scatters from trial to trial, is
    4.05. Go about two of them each way.

    7.65 ± 2.05 × 4.05

{{% lectures/result %}}

The nurses added 7.6 mm Hg more for women than for men,
with plausible values from −0.6 to
15.9.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
women <- by_centre(which(done$sex == "female"))
men <- by_centre(which(done$sex == "male"))
gap <- women - men  # inside each centre
round(c(nurses = mean(gap[nurse], na.rm = TRUE),
        insurance = mean(gap[!nurse], na.rm = TRUE)), 2)
```

       nurses insurance 
         9.96      2.32 

``` r
inter <- compare(gap)
round(inter, 3)
```

       est     se    low   high      p 
     7.647  4.050 -0.645 15.939  0.069 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is an **interaction test**. If the nurses added the same for women and men,
a gap this large, either way, would turn up in about
7 trials in 100 (p = 0.069). It
takes for granted that centres are independent and their averages roughly
bell-shaped. Another sound sum, patient by patient, puts p below the usual line
of 0.05.

And we picked sex after seeing seven traits. To see what picking does, keep the
real centres, let the nurses add exactly 2.9 mm Hg for
everybody, and draw the lots again. In such a world no trait matters.

{{% lectures/keynumber %}}
64 in 100
<!--slot-->

redraws showed, for at least one of the seven traits, a gain that passed the
usual line in one group and not in the other. The nurses had added the same for
everybody.

{{% /lectures/keynumber %}}

Seven interaction tests add up too. In
42 of 100 redraws, some trait gave a p-value as
small as the one for sex. That is a hint at most. The published report of the
trial makes no claim about women and men.

A survey of 64 trials with claims about groups in their summaries counted 117
claims.
Only 46 were backed by an interaction test. Of those, just 5 had been tried again
in later research, and none of the 5 was confirmed.[^3]

{{% lectures/takeaway %}}

"It works here and not there" needs a test of the difference, a group named
before looking, and then new patients.

{{% /lectures/takeaway %}}

The sums are short.

{{% lectures/deeper %}}
The interaction test, the centres and the cost
<!--slot-->

With two groups of different people, the difference of their effects \(d_1\) and
\(d_2\) has

$$SE = \sqrt{SE_1^2 + SE_2^2}$$

and \((d_1 - d_2)/SE\) is compared with a normal curve. That is our sum for
traits of the centre (town, doctor). Women and men share centres, so their
effects are not independent. Taking the difference inside each centre first
allows for that.

**It costs patients.** Split a trial into two equal halves. Each half has a
standard error \(\sqrt{2}\) times that of the whole, and their difference twice
that of the whole. To catch a difference between groups as large as the overall
effect takes about four times as many patients
([Before the First Patient](/lectures/statistics/power/)).

**Many traits.** Bonferroni's rule would ask each of seven tests to pass
0.05 / 7 ≈ 0.007. Sex does not come near.

**Patient by patient.** A regression of the fall on arm, sex and their product,
with standard errors that allow patients of one centre to be alike, weighs
patients where our sum weighs centres. One may also adjust the last pressure for
the first one.

The first gives 7.6 mm Hg
(p = 0.036). Adjusted for the first reading, the same
difference is 6.1 mm Hg
(p = 0.069). Three reasonable sums give p-values on both
sides of 0.05. A finding that depends on which sum was chosen afterwards is not
one to act on.

{{% lectures/code %}}

``` r
# standard errors that allow for alike patients of a centre
robust <- function(fit, cluster) {
  X <- model.matrix(fit)
  bread <- solve(crossprod(X))
  meat <- crossprod(rowsum(X * residuals(fit), cluster))
  G <- length(unique(cluster))
  small <- G / (G - 1) * (nrow(X) - 1) / (nrow(X) - ncol(X))
  sqrt(diag(small * bread %*% meat %*% bread))
}
term <- function(fit) {
  est <- coef(fit)[["care:woman"]]
  se <- robust(fit, done$centre)[["care:woman"]]
  c(est = est, se = se, p = 2 * pt(-abs(est / se), 30))
}
done$care <- as.numeric(done$arm == "nurses")
done$woman <- as.numeric(done$sex == "female")
plain <- term(lm(fall ~ care * woman, done))
# last pressure, adjusted for the first: lower is better
adjusted <- term(lm(sbp_12 ~ sbp_0 + care * woman, done))
round(rbind(plain, adjusted), 3)
```

                est    se     p
    plain     7.612 3.457 0.036
    adjusted -6.089 3.231 0.069

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Is there a better way to find the people who gain more?

{{% lectures/code %}}

``` r
# the test of the difference, for any trait
differ <- function(m, z = nurse) {
  if (sum(!is.na(m[, 1] + m[, 2])) > 16) {
    compare(m[, 1] - m[, 2], z) # both kinds inside a centre
  } else {                      # a centre is of one kind
    a <- compare(m[, 1], z)
    b <- compare(m[, 2], z)
    est <- a[["est"]] - b[["est"]]
    se <- sqrt(a[["se"]]^2 + b[["se"]]^2)
    c(est = est, se = se, p = 2 * pnorm(-abs(est / se)))
  }
}
gain <- whole[["est"]]
redraw <- function() {
  z <- sample(nurse) # draw the lots again
  p <- sapply(two, function(m) {
    m <- m - gain * nurse + gain * z # same gain for everybody
    c(compare(m[, 1], z)[["p"]], compare(m[, 2], z)[["p"]],
      differ(m, z)[["p"]])
  })
  c(one_only = any(xor(p[1, ] < 0.05, p[2, ] < 0.05)),
    test = any(p[3, ] < 0.05),
    like_sex = any(p[3, ] <= inter[["p"]]))
}
set.seed(13)
lots <- rowMeans(replicate(4000, redraw()))
round(lots, 3)
```

    one_only     test like_sex 
       0.642    0.326    0.422 

{{% lectures/then %}}
The interaction test, the centres and the cost
{{% /lectures/then %}}
{{% /lectures/code %}}

## Sort by risk, not by one trait

Sort by price, the sale suggests. Risk is not one trait, since a young
smoker with diabetes may carry more than an old person with neither. So we put
all the traits into one forecast of risk, without telling it who was treated.
Then we sort people by it and compare the arms inside each part.

To check this, we need to know the truth. **The next trial is simulated**: a
computer makes up 6,000 people with high blood pressure, and a coin gives each a
tablet or a dummy. We count heart attacks and strokes over five years, and we
set the truth ourselves: the tablet takes 30% off everybody's risk, whatever
their traits.

Split by age alone, the trial seems to say that the tablet is for the old.

At 65 or older it spared 8.6 events in 100, below 65 only
3.3, and the difference passes an interaction test
(p = 0.008). The difference in people spared is true. Yet the ratios
of the risks are 0.71 and
0.73: age counts only because age
brings risk.

<figure id="fig-risk">
<img src="figures/fig-risk-1.svg" alt="Events spared per 100 people in four parts of the simulated trial, from lowest to highest risk, with intervals: 1.4, 2.1, 6.0 and 12.4. The true values, marked with crosses, are 1.8, 3.7, 6.3 and 11.7." loading="lazy">
<figcaption>Figure 2: SIMULATED trial in four equal parts by forecast risk. Higher risk, more events spared.</figcaption>
</figure>

In <a href="#fig-risk" class="quarto-xref">Figure 2</a> the benefit climbs from 1.4 events in 100
to 12.4, where the truth climbs from
1.8 to 11.7. A panel of
experts sets out this way, and holds that the number spared matters most for
decisions.[^4]

It sees only differences that travel with risk. Could a machine find the
others?

{{% lectures/code %}}

``` r
# SIMULATED: a trial of a tablet, 6,000 invented people
trial <- function(ratio, n = 6000) {
  x <- data.frame(
    age = round(runif(n, 45, 80)),
    pressure = round(rnorm(n, 155, 15)),
    smoker = rbinom(n, 1, 0.25),
    diabetes = rbinom(n, 1, 0.2),
    woman = rbinom(n, 1, 0.5))
  # five-year risk of heart attack or stroke without tablet
  risk <- with(x, plogis(-2 + 0.07 * (age - 62) +
    0.025 * (pressure - 155) + 0.7 * smoker + 0.8 * diabetes))
  tablet <- rbinom(n, 1, 0.5) # the coin
  event <- rbinom(n, 1, risk * ifelse(tablet == 1, ratio, 1))
  list(x = x, tablet = tablet, event = event, risk = risk,
       benefit = (1 - ratio) * risk)
}
set.seed(130)
works <- trial(ratio = 0.7) # takes 30% off every risk
set.seed(131)
idle <- trial(ratio = 1)    # does nothing for anybody

# events avoided per person among those in `rows`
spared <- function(s, rows = TRUE) {
  y <- s$event[rows]
  a <- s$tablet[rows]
  p1 <- mean(y[a == 1])
  p0 <- mean(y[a == 0])
  se <- sqrt(p1 * (1 - p1) / sum(a == 1) +
               p0 * (1 - p0) / sum(a == 0))
  c(est = p0 - p1, se = se, dummy = p0, tablet = p1)
}
```

``` r
old <- spared(works, works$x$age >= 65)
young <- spared(works, works$x$age < 65)
round(rbind(old, young), 3)
```

            est    se dummy tablet
    old   0.086 0.017 0.297  0.211
    young 0.033 0.011 0.123  0.090

``` r
round(c(old = old[["tablet"]] / old[["dummy"]],
        young = young[["tablet"]] / young[["dummy"]]), 2)
```

      old young 
     0.71  0.73 

``` r
z <- (old[["est"]] - young[["est"]]) /
  sqrt(old[["se"]]^2 + young[["se"]]^2)
2 * pnorm(-abs(z))
```

    [1] 0.008001563

``` r
# one forecast of risk from all traits, blind to the arm
score <- glm(works$event ~ ., binomial, works$x)
r <- fitted(score)
quarter <- cut(r, quantile(r, 0:4 / 4), include.lowest = TRUE,
               labels = FALSE)
quarters <- t(sapply(1:4, function(k) {
  c(spared(works, quarter == k),
    truth = mean(works$benefit[quarter == k]))
}))
round(quarters, 3)
```

           est    se dummy tablet truth
    [1,] 0.014 0.012 0.061  0.047 0.018
    [2,] 0.021 0.016 0.121  0.099 0.037
    [3,] 0.060 0.020 0.219  0.159 0.063
    [4,] 0.124 0.024 0.395  0.271 0.117

``` r
kinds <- c("Trial", "Truth")
q <- data.frame(
  quarter = factor(1:4, labels = c("Lowest\nrisk", "Second",
                                   "Third", "Highest\nrisk")),
  quarters)
ggplot(q, aes(quarter, 100 * est)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(ymin = 100 * (est - 1.96 * se),
                    ymax = 100 * (est + 1.96 * se)),
                width = 0.2, colour = teal, linewidth = 0.8) +
  geom_point(aes(shape = kinds[1]), size = 3, colour = teal) +
  geom_point(aes(y = 100 * truth, shape = kinds[2]), size = 3.5,
             colour = brown,
             position = position_nudge(x = 0.2)) +
  scale_shape_manual(values = c(Trial = 16, Truth = 4)) +
  labs(x = NULL, y = "Spared per 100", shape = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## Let a machine ask "for whom?"

Picture two doctors, one who has seen only the tablet, one only the dummy. Ask
each for your risk and subtract. A
[random forest](/lectures/artificial-intelligence/algorithms/) can play each
doctor: **two forests**. Or grow **one forest**, with "tablet or dummy" as one
more trait, and ask it twice.

Now take the doctor at their word, in a second simulated trial where the tablet
does nothing at all, for anybody.

<figure id="fig-learners">
<img src="figures/fig-learners-1.svg" alt="Two histograms of predicted benefit per 100, one above the other, both centred near zero. With two forests the bars reach from about -29 to 27. With one forest they are narrower, from about -8 to 11. The truth is a single line at zero." loading="lazy">
<figcaption>Figure 3: SIMULATED: a tablet that does nothing. Zero is the truth for everybody.</figcaption>
</figure>

Two forests tell 18% of the people that the
tablet spares them more than 5 events in 100, and
14% that it harms them by as much
(<a href="#fig-learners" class="quarto-xref">Figure 3</a>). All of it is noise, because a difference of two forecasts
keeps both their errors. One forest is tamer, and still spreads people out.
A study that compared such recipes found none best in every case.[^5]

A tree can instead hunt for groups, by up to two yes-or-no questions chosen to
make the benefit differ most. Then it shows us its luckiest group, like a
marksman who paints the target around the arrows. The cure: grow the tree on one
half of the people and measure its groups in the other half. This is **honest**
splitting.[^6]

{{% lectures/table id="tbl-honest" %}}

<div class="table-scroll">

| The tablet    | Same half | Other half | Truth |
|:--------------|----------:|-----------:|------:|
| Does nothing  |       6.6 |        0.5 |   0.0 |
| Takes 30% off |      16.6 |       10.0 |  10.7 |

</div>

<!--slot-->
Table 1: SIMULATED: events spared per 100 in the best-looking group, averaged over 100 halvings.
{{% /lectures/table %}}

In the half that grew it, a tree finds a group that gains even from a useless
tablet (<a href="#tbl-honest" class="quarto-xref">Table 1</a>). In the other half the gain all but vanishes. Where the
tablet works, the honest reading lands near the truth.

{{% lectures/deeper %}}
Recipes, scores and trees
<!--slot-->

The recipes have names. One model with the treatment as a column is the
**S-learner**, one model for each arm the **T-learner**. A third, the
**X-learner**, was built for trials in which one arm is much larger than the
other.

Trees and groups need one number for each person whose average is the effect.
The corrected score of
[A Machine for the Boring Part](/lectures/causal-inference/robust/) is such a number, and
its average inside a group estimates the effect in that group. In a trial the
chance of treatment is known, here one half. With one shared forecast \(\hat m\)
of the event, blind to the arm, the score for benefit is

$$d_i = 2\,(Y_i - \hat m_i)(1 - 2 A_i)$$

with \(Y\) the event and \(A\) the tablet (1 or 0). One score is very noisy;
only averages of many mean something.

Athey and Imbens called it honest to use one sample to choose the groups and
another to estimate their effects. In their simulations, 90% confidence
intervals made honestly held the truth about as often as promised, and those
made otherwise in only 74 to 84 cases of 100. Our tree is a plain
version of theirs, with a simpler rule for choosing a question. A **causal
forest** averages many honest trees.

Since we set the truth, we can score each recipe in the trial where the tablet
works.

The predicted benefits correlate with the true ones at
0.999 for the risk forecast,
0.72 for one forest and
0.62 for two. Their typical errors are
0.3,
3.4 and
4.8 events in 100. Two forests call the
tablet harmful for 16% of the people;
in truth it harms nobody. The risk forecast wins because its shape is the shape
we built in.

{{% lectures/code %}}

``` r
set.seed(1)
guesses <- list(
  two = two_forests(works, everyone),
  one = one_forest(works, everyone),
  # risk forecast times one ratio for all
  risk = local({
    k <- mean(works$event[works$tablet == 1]) /
      mean(works$event[works$tablet == 0])
    r * 2 / (1 + k) * (1 - k) # risk on dummy, times what goes
  }))
quality <- sapply(guesses, function(b) {
  c(correlation = cor(b, works$benefit),
    typical_error = sqrt(mean((b - works$benefit)^2)),
    share_harmed = mean(b < 0))
})
round(quality, 3)
```

                    two   one  risk
    correlation   0.624 0.723 0.999
    typical_error 0.048 0.034 0.003
    share_harmed  0.158 0.094 0.000

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(randomForest)
grow <- function(x, y) { # a forest that averages 0s and 1s
  suppressWarnings(randomForest(x, y, ntree = 200,
                                nodesize = 100, mtry = 2))
}
# predicted benefit: risk on dummy minus risk on tablet
two_forests <- function(s, old) {
  d <- old & s$tablet == 0
  t <- old & s$tablet == 1
  predict(grow(s$x[d, ], s$event[d]), s$x) -
    predict(grow(s$x[t, ], s$event[t]), s$x)
}
one_forest <- function(s, old) {
  f <- grow(cbind(s$x, tablet = s$tablet)[old, ], s$event[old])
  predict(f, cbind(s$x, tablet = 0)) -
    predict(f, cbind(s$x, tablet = 1))
}
everyone <- rep(TRUE, 6000)
set.seed(1)
idle_two <- two_forests(idle, everyone)
idle_one <- one_forest(idle, everyone)
share <- function(b) c(spared_over_5 = mean(b > 0.05),
                       harmed_over_5 = mean(b < -0.05))
round(rbind(two = share(idle_two), one = share(idle_one)), 3)
```

        spared_over_5 harmed_over_5
    two         0.183         0.138
    one         0.060         0.012

``` r
recipes <- c("One forest", "Two forests")
told <- data.frame(
  recipe = rep(recipes, each = 6000),
  benefit = 100 * c(idle_one, idle_two))
ggplot(told, aes(benefit)) +
  geom_histogram(binwidth = 2, boundary = 0, fill = teal,
                 colour = "white") +
  geom_vline(xintercept = 0, colour = brown, linewidth = 1) +
  facet_wrap(~recipe, ncol = 1) +
  labs(x = "Predicted to be spared, per 100", y = "People")
```

``` r
# the best yes-or-no question for the people in `rows`
split_once <- function(x, d, rows, small = 300) {
  best <- list(gain = 0)
  for (v in names(x)) {
    cuts <- unique(quantile(x[rows, v], 1:19 / 20, type = 1))
    for (cut in cuts) {
      low <- rows & x[[v]] <= cut
      high <- rows & x[[v]] > cut
      n1 <- sum(low)
      n2 <- sum(high)
      if (min(n1, n2) < small) next # groups of 300 or more
      gain <- n1 * n2 / (n1 + n2) *
        (mean(d[low]) - mean(d[high]))^2
      if (gain > best$gain) {
        best <- list(gain = gain, v = v, cut = cut)
      }
    }
  }
  best
}
# two questions deep, so up to four groups
grow_tree <- function(s, half) {
  m <- predict(glm(s$event ~ ., binomial, s$x, subset = half),
               s$x, type = "response")
  d <- 2 * (s$event - m) * (1 - 2 * s$tablet) # each one's score
  first <- split_once(s$x, d, half)
  side <- s$x[[first$v]] > first$cut
  group <- paste(side)
  for (k in c(FALSE, TRUE)) {
    q <- split_once(s$x, d, half & side == k)
    if (q$gain > 0) {
      group[side == k] <- paste(k, s$x[[q$v]] > q$cut)[side == k]
    }
  }
  group
}
# the group that looks best in one half, read in both
honest <- function(s) {
  half <- sample(rep(c(TRUE, FALSE), 3000))
  group <- grow_tree(s, half)
  g <- unique(group)
  seen <- sapply(g, function(k) {
    spared(s, half & group == k)[["est"]]
  })
  pick <- group == g[which.max(seen)]
  c(same = max(seen), other = spared(s, !half & pick)[["est"]],
    truth = mean(s$benefit[pick]))
}
set.seed(7)
trees_idle <- rowMeans(replicate(100, honest(idle)))
trees_works <- rowMeans(replicate(100, honest(works)))
round(rbind(trees_idle, trees_works), 3)
```

                 same other truth
    trees_idle  0.066 0.005 0.000
    trees_works 0.166 0.100 0.107

{{% lectures/then %}}
Recipes, scores and trees
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ask one half, check the other

"Better for some" is a ranking. So build it in one half of a trial, cut it in
the middle in the other half, and see whether those above gain more.

{{% lectures/walkthrough id="3" %}}
Does a ranking by risk hold up in new people?
<!--slot-->

1.  In the simulated trial where the tablet works, learn to forecast risk in
    one half.

2.  Rank the other 3,000 people by that forecast and cut in the middle.

3.  Above the middle, events in 100, dummy minus tablet:

    30.8 − 21.2 = 9.6 spared

4.  Below the middle:

    9.2 − 6.8 = 2.4 spared

5.  Subtract, and add the uncertainty, from a standard error of
    2.7.

    7.2 ± 1.96 × 2.7

{{% lectures/result %}}

The ranking holds up: 7.2 more events spared in 100 above the
middle than below (95% confidence interval
2.0 to
12.4).

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
set.seed(2)
learn <- sample(rep(c(TRUE, FALSE), 3000))
model <- glm(works$event ~ ., binomial, works$x, subset = learn)
guess <- predict(model, works$x, type = "response")
top <- !learn & guess > median(guess[!learn])
bottom <- !learn & !top
above <- spared(works, top)
below <- spared(works, bottom)
diff_half <- above[["est"]] - below[["est"]]
se_half <- sqrt(above[["se"]]^2 + below[["se"]]^2)
round(rbind(above, below), 3)
```

            est    se dummy tablet
    above 0.096 0.022 0.308  0.212
    below 0.024 0.014 0.092  0.068

``` r
round(c(diff_half, se_half), 3)
```

    [1] 0.072 0.027

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The forests sit the same exam, over 20 halvings, and each says how large a gap
it expects.

{{% lectures/table id="tbl-exam" %}}

<div class="table-scroll">

| Ranked by     | Promised | Found | Truth |
|:--------------|---------:|------:|------:|
| Risk forecast |      5.7 |   7.8 |   6.3 |
| Two forests   |     10.0 |   3.5 |   3.7 |
| One forest    |      5.2 |   3.9 |   4.1 |

</div>

<!--slot-->
Table 2: SIMULATED: extra events spared per 100, top half of a ranking against bottom half.
{{% /lectures/table %}}

The forests promise more than they deliver (<a href="#tbl-exam" class="quarto-xref">Table 2</a>). The risk forecast does
best, in a world we built so that benefit follows risk.

Now the real trial. In one half of the centres, 8 of each kind, two forests
learn from eight traits who gains most. We check in the other half, 200 ways.

<figure id="fig-check">
<img src="figures/fig-check-1.svg" alt="A histogram of 200 differences in mm Hg between the top and bottom half of the ranking, spread on both sides of zero, mostly from -10 to 6, centred near -1. A dashed line far to the right, at 10, marks what the forests promised." loading="lazy">
<figcaption>Figure 4: The real trial, halved 200 ways: extra gain of the top half over the bottom half, in fresh centres.</figcaption>
</figure>

The forests promised that their top half would gain about 10 mm Hg
more than the bottom half. In fresh centres the typical result was
−0.9, with 95 halvings in 100 between
−10.4 and 5.8 (<a href="#fig-check" class="quarto-xref">Figure 4</a>). Below zero,
the top half gained less.

So this trial shows no difference between kinds of patients that can be trusted.
That is not proof that none exists: half a trial of this size could only catch a
very large one.

{{% lectures/deeper %}}
What a practising analyst needs
<!--slot-->

**Before the data.** Name the few traits, the direction you expect and the
reason, and the scale. Plan enough patients to test them, or pool trials.[^7] In a cluster trial, keep the centres whole, in tests and in
halves.

**Risk first.** Build the risk forecast on both arms together, without the arm,
or take one from outside. Report for each part of the range the risk on each
arm, their difference and their ratio, all with intervals.

**Risk in the real trial.** Here the result is a pressure, so we forecast the
last reading from eight traits, blind to the arm, and split the patients at the
middle forecast.

Nurses added 1.8 mm Hg in the half with the
higher forecast and 3.8 in the other. The
difference is −2.0 (95% confidence
interval −8.4 to
4.4), far too wide to say anything.

**Effect models.** Models with many treatment-by-trait terms are riskier. The
PATH statement says not to fit such terms by ordinary regression, without a
penalty for complexity. We would add: check any model, forest or tree in people
it has not seen, best of all in another trial, and call its findings leads.

**What the check above leaves out.** The spread over halvings is no confidence
interval, since the same 32 centres are used again and again. A formal version
keeps one half untouched, or cross-fits and accounts for it. Forecasts learnt
from small halves are also weaker than those from all the data.

**A sentence for a report.** "Seven traits were examined after the fact. The
extra fall with nurses was larger in women than in men by
7.6 mm Hg (95% confidence interval
−0.6 to 15.9, p for interaction
0.069, centre averages, no allowance for the number of
traits). We regard this as a hypothesis for a new trial."

{{% lectures/code %}}

``` r
blind <- lm(sbp_12 ~ age + sex + literate + sbp_0 + dbp_0 +
              urban + doctors + nurses, done)
ahead <- predict(blind, done)
higher <- by_centre(which(ahead > median(ahead, na.rm = TRUE)))
lower <- by_centre(which(ahead <= median(ahead, na.rm = TRUE)))
by_forecast <- rbind(higher = compare(higher),
                     lower = compare(lower),
                     difference = compare(higher - lower))
round(by_forecast, 2)
```

                 est   se   low high    p
    higher      1.75 2.69 -3.74 7.25 0.52
    lower       3.76 2.34 -1.06 8.58 0.12
    difference -2.01 3.15 -8.44 4.42 0.53

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# benefit from a risk forecast and one ratio for everybody
by_risk <- function(s, old) {
  m <- glm(s$event ~ ., binomial, s$x, subset = old)
  r <- predict(m, s$x, type = "response")
  k <- mean(s$event[old & s$tablet == 1]) /
    mean(s$event[old & s$tablet == 0])
  r * 2 / (1 + k) * (1 - k)
}
# promised in one half, found in the other, and the truth
exam <- function(b, new) {
  top <- new & b > median(b[new])
  low <- new & !top
  c(promised = mean(b[top]) - mean(b[low]),
    found = spared(works, top)[["est"]] -
      spared(works, low)[["est"]],
    truth = mean(works$benefit[top]) -
      mean(works$benefit[low]))
}
recipes <- list(by_risk, two_forests, one_forest)
set.seed(3)
exams <- replicate(20, {
  learn <- sample(rep(c(TRUE, FALSE), 3000))
  sapply(recipes, function(f) exam(f(works, learn), !learn))
})
means <- apply(exams, 1:2, mean)
colnames(means) <- c("risk", "two", "one")
round(means, 3)
```

              risk   two   one
    promised 0.057 0.100 0.052
    found    0.078 0.035 0.039
    truth    0.063 0.037 0.041

``` r
X <- done[c("age", "sex", "literate", "sbp_0", "dbp_0",
            "urban", "doctors", "nurses")]
X$sex <- as.numeric(X$sex == "female")
full <- complete.cases(X)
half_check <- function() {
  half <- c(sample(which(nurse), 8), sample(which(!nurse), 8))
  old <- full & done$centre %in% half
  new <- full & !done$centre %in% half
  fit <- function(rows) {
    randomForest(X[rows, ], done$fall[rows], ntree = 200,
                 nodesize = 20, mtry = 3)
  }
  a <- fit(old & done$arm == "nurses")
  b <- fit(old & done$arm == "insurance")
  benefit <- rep(NA, nrow(done))
  benefit[full] <- predict(a, X[full, ]) - predict(b, X[full, ])
  top <- which(new & benefit > median(benefit[new]))
  low <- setdiff(which(new), top)
  c(promised = mean(benefit[top]) - mean(benefit[low]),
    found = compare(by_centre(top))[["est"]] -
      compare(by_centre(low))[["est"]])
}
set.seed(4)
halves <- replicate(200, half_check())
spread <- quantile(halves["found", ], c(0.025, 0.5, 0.975))
round(c(promised = median(halves["promised", ]), spread), 1)
```

    promised     2.5%      50%    97.5% 
        10.4    -10.4     -0.9      5.8 

``` r
promised <- median(halves["promised", ])
found <- data.frame(gap = halves["found", ])
ggplot(found, aes(gap)) +
  geom_histogram(binwidth = 2, boundary = 0, fill = teal,
                 colour = "white") +
  geom_vline(xintercept = 0, linewidth = 0.8) +
  geom_vline(xintercept = promised, linetype = "dashed",
             colour = brown, linewidth = 1) +
  annotate("text", x = promised + 0.6, y = 30, hjust = 0,
           label = "promised", colour = brown) +
  scale_x_continuous(limits = c(-18, 18),
                     breaks = seq(-15, 15, 5)) +
  labs(x = "Extra gain of the top half (mm Hg)",
       y = "Halvings")
```

{{% lectures/then %}}
What a practising analyst needs
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> We may say that a treatment works better for some people when the difference
> between the groups, on a scale we have named, is more than chance would give,
> in a split chosen before looking, and shows again in people who had no part in
> finding it. In Ghana we have no such difference. For your patient our best
> figure is still the average: a fall 2.9 mm Hg larger with
> nurses, somewhere from −1.0 to
> 6.8.

This is no reason to give nurses to women and keep them from men. The 32 centres
differ as well, and [Borrowing, Done Properly](/lectures/bayesian-statistics/hierarchies/)
comes back to them.

"So we have an answer for everybody," says the director. Every answer leans on
something. What would it take to break it? That is
[What Would Change Our Mind?](/lectures/causal-inference/sensitivity/).

[^1]: Ogedegbe, G., and others (2018). Health insurance coverage with or
    without a nurse-led task shifting strategy for hypertension control: a
    pragmatic cluster randomized trial in Ghana. *PLOS Medicine*, 15(5),
    e1002561. <https://doi.org/10.1371/journal.pmed.1002561>. Data:
    <https://zenodo.org/records/4949370> (CC0). The authors' own model finds a
    difference of 3.6 mm Hg (95% confidence interval 0.5 to 6.1).

[^2]: Kent, D. M., Steyerberg, E., & van Klaveren, D. (2018). Personalized
    evidence based medicine: predictive approaches to heterogeneous treatment
    effects. *BMJ*, k4245. <https://doi.org/10.1136/bmj.k4245>

[^3]: Wallach, J. D., and others (2017). Evaluation of evidence of
    statistical support and corroboration of subgroup claims in randomized
    clinical trials. *JAMA Internal Medicine*, 177(4), 554-560.
    <https://doi.org/10.1001/jamainternmed.2016.9125>

[^4]: Kent, D. M., and others (2020). The Predictive Approaches to Treatment
    effect Heterogeneity (PATH) statement. *Annals of Internal Medicine*,
    172(1), 35-45. <https://doi.org/10.7326/M18-3667>

[^5]: Künzel, S. R., Sekhon, J. S., Bickel, P. J., & Yu, B. (2019).
    Metalearners for estimating heterogeneous treatment effects using machine
    learning. *Proceedings of the National Academy of Sciences*, 116(10),
    4156-4165. <https://doi.org/10.1073/pnas.1804597116>

[^6]: Athey, S., & Imbens, G. (2016). Recursive partitioning for
    heterogeneous causal effects. *Proceedings of the National Academy of
    Sciences*, 113(27), 7353-7360. <https://doi.org/10.1073/pnas.1510489113>

[^7]: Rothwell, P. M. (2005). Subgroup analysis in randomised controlled
    trials: importance, indications, and interpretation. *The Lancet*,
    365(9454), 176-186. <https://doi.org/10.1016/S0140-6736(05)17709-5>
