---
title: How Wrong Could We Be?
description: >-
  Our answer, about two thousand dollars for each extra year of good life, rests
  on twelve guesses, some taken from a simulated trial. We move them one at a
  time, then all together, count how often the programme is worth its price, and
  ask what it would be worth to know more.
date: 2024-09-21T00:00:00.000Z
weight: 120
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/uncertainty/
  - /lectures/health-econ/uncertainty/slide/
params:
  kind: lecture
---


Your report is open on the director's desk at the page with one number on it. The
director is the one at our heart clinic who has to pay. The exercise programme for our heart patients, it
says, costs a little over two thousand US dollars of 2022 for each extra year of
good life.

"Two thousand dollars a QALY," says the director. "Exactly?"

A **QALY**, a quality-adjusted life year, is one year lived
[in full health](/lectures/health-economics/outcomes/). The number on the page is the
[incremental cost-effectiveness ratio](/lectures/health-economics/comparison/), or
ICER, which is the extra cost over usual care divided by the extra QALYs. It comes
from [a model](/lectures/health-economics/model/) that follows heart patients from
middle age, year by year, as they stay stable, have a heart attack or die.

You look after the clinic's numbers, so you have to say how far this one can be
trusted. Behind it is [our folder](/lectures/health-economics/scarcity/) of 303 rows and
302 patients, heart patients examined at
the Cleveland Clinic in the 1980s. The model
takes part of what it knows from our simulated trial of those patients, and
nothing here shows that exercise works.

## One number stands on twelve others

We run the model once with our best guess for everything, the **base case**. For each patient the programme adds US\$
602 of cost and 0.283 QALYs, which is
US\$ 2,128 per QALY. Running it again gives the same digits, which says
nothing about how sure we can be.

The model had to be told 12 numbers, its
**inputs**. Of these,
5 come from the simulated trial,
1 from a hospital price list, and
6 we chose ourselves. Even the cost of the
programme, which we "measured", multiplies simulated sessions and visits by unit
prices that we invented. A supervised
session costs US\$
4 because
we said so.

Whether US\$ 2,128 is good value depends on the **threshold**, the most
a health system should pay for one QALY. Indonesia has several, all shares of
**GDP a head**, the yearly output of the economy divided by its people.

US\$ 662 and 2,413 are a low and a high estimate of what the health
system gives up elsewhere when it spends money here.[^1] US\$ 4,731 and 14,192,
one and three times GDP a head, are limits in the Indonesian guideline of 2022.

{{% lectures/code %}}

``` r
source("../../data/model.R", chdir = TRUE)
extra <- compare()
round(extra, 3)
```

       cost    qaly 
    601.995   0.283 

``` r
base_icer <- extra[["cost"]] / extra[["qaly"]]
round(base_icer)
```

    [1] 2128

``` r
spending <- read.csv("../../data/spending.csv")
gdp <- with(spending, gdp_usd[code == "IDN" & year == 2022])
lim <- round(gdp * c(0.14, 0.51, 1, 3))
lim
```

    [1]   662  2413  4731 14192

``` r
usd <- format(lim, big.mark = ",", trim = TRUE)
```

{{% /lectures/code %}}

## Three ways of not knowing

In a game of dice nobody can name the next roll, even with a fair die. Whether the
die is fair is a second doubt, and whether the game is played with dice at all is
a third. Our report has all three.[^2]

The first is **chance between patients**. Take eight identical patients, each with
the model's rate of heart attacks, 0.1 a year, and let a computer
play out how long each waits for the first one, if nothing else happens.

The waits run from 1.4 to 28.9 years. Over
the hundreds of patients that the director pays for, such luck largely evens out.

The second is **doubt about the inputs**. Is the rate really
0.1, or 0.08? Only better evidence shrinks this doubt.

The third is **doubt about the structure**, meaning whether three states (stable,
after a heart attack, dead) and our rules for moving between them are a fair
picture at all. No range on an input measures that. More patients would even out
the first doubt but leave the other two where they are.

{{% lectures/code %}}

``` r
set.seed(1)
wait <- rexp(8, rate = base$rate_event)
round(sort(wait), 1)
```

    [1]  1.4  1.5  4.4  5.4  7.6 11.8 12.3 28.9

{{% /lectures/code %}}

## One doubt at a time

The model is like a machine with 12 dials, one for each input. The
simplest test turns one dial to the low end of what we believe, then to the high
end, and leaves the others alone. This is a **one-way sensitivity analysis**. Each
dial gets its own range, because we know some inputs far better than others. The
range holds the middle 95% of what we believe.

Stack the results for every input, longest bar on top, and we have a **tornado
diagram**.

<figure id="fig-tornado">
<img src="figures/fig-tornado-1.svg" alt="Tornado diagram of twelve inputs. The programme's effect on heart attacks is by far the longest bar, from about 1,200 to 11,500 dollars per QALY. The cost of a programme year runs from about 1,300 to 3,100 and the quality of life gained in the programme from about 1,650 to 3,000. The other nine bars are short and stay below 2,400." loading="lazy">
<figcaption>Figure 1: Cost per QALY with one input at either end of its 95% range. Solid line: base case. Dashed: thresholds. Inputs partly from a simulated trial, partly assumed. US$ of 2022.</figcaption>
</figure>

One bar in <a href="#fig-tornado" class="quarto-xref">Figure 1</a> dwarfs the rest: the programme's effect on heart
attacks. It is a [**hazard ratio**](/lectures/statistics/survival/), the rate of attacks with the programme against the
rate without. Our guess, 0.72, means
28% fewer. Its range, a shade wider at the top than the trial's
[interval of 0.45 to 1.14](/lectures/health-economics/survival/) because we
rounded its spread, runs from
0.45, far fewer attacks, to
1.15, somewhat more. That alone moves the cost of a QALY
from US\$ 1,155 to 11,522. No other input
can push it past US\$ 4,731 on its own. The cost of the programme and the gain in quality of
life can push it past US\$ 2,413. The other 9 inputs hardly
matter here.

Each bar assumes that everything else sits exactly where we guessed. In the real
world the programme can cost more than we thought *and* help less than we hoped.
Nor does the picture say how likely the end of a bar is.

{{% lectures/code %}}

``` r
limits <- function(name, share) {
  i <- inputs[inputs$name == name, ]
  switch(i$dist,
    normal = qnorm(share, i$value, i$se),
    lognormal = i$value * exp(qnorm(share, 0, i$se)),
    gamma = qgamma(share, (i$value / i$se)^2, i$value / i$se^2),
    beta = {
      size <- i$value * (1 - i$value) / i$se^2 - 1
      qbeta(share, i$value * size, (1 - i$value) * size)
    })
}
```

``` r
icer <- function(name, value) {
  p <- base
  p[[name]] <- value
  x <- compare(p)
  x[["cost"]] / x[["qaly"]]
}
tornado <- data.frame(input = inputs$name,
  low = mapply(limits, inputs$name, 0.025),
  high = mapply(limits, inputs$name, 0.975))
tornado$at_low <- mapply(icer, tornado$input, tornado$low)
tornado$at_high <- mapply(icer, tornado$input, tornado$high)
swing <- abs(tornado$at_high - tornado$at_low)
tornado <- tornado[order(-swing), ]
data.frame(input = tornado$input, at_low = round(tornado$at_low),
           at_high = round(tornado$at_high))[1:4, ]
```

            input at_low at_high
    1    hr_event   1155   11522
    2 c_programme   1337    3070
    3      u_gain   2996    1650
    4     c_after   2336    1885

``` r
library(ggplot2)
nice <- c(rate_event = "Rate of heart attacks",
  hr_event = "Effect on heart attacks",
  p_fatal = "Attacks that kill at once",
  smr_stable = "Death rate when stable",
  smr_after = "Death rate after attack",
  u_stable = "Quality of life, stable",
  u_after = "Quality after attack",
  u_gain = "Quality gain, programme",
  c_programme = "Cost of programme year",
  c_stable = "Cost of a stable year",
  c_after = "Cost of year after attack",
  c_event = "Cost of a heart attack")
bars <- data.frame(input = rep(tornado$input, 2),
  icer = c(tornado$at_low, tornado$at_high),
  end = factor(rep(c("low", "high"), each = nrow(tornado)),
               c("low", "high")))
bars$label <- factor(nice[bars$input],
                     levels = rev(nice[tornado$input]))
ggplot(bars, aes(icer, label, colour = end, shape = end)) +
  geom_vline(xintercept = base_icer) +
  geom_vline(xintercept = lim[2:3], linetype = "dashed") +
  geom_segment(aes(xend = base_icer, yend = label),
               linewidth = 3) +
  geom_point(size = 3) +
  annotate("text", x = lim[2:3] + 200, y = c(3, 1), hjust = 0,
           label = usd[2:3]) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = c(2000, 5000, 8000, 11000),
    labels = n0) +
  labs(x = "US$ per QALY", y = NULL,
       colour = "Input set", shape = "Input set")
```

``` r
top <- pmax(tornado$at_low, tornado$at_high)
tornado$input[top > lim[2]]
```

    [1] "hr_event"    "c_programme" "u_gain"     

``` r
tornado$input[top > lim[3]]
```

    [1] "hr_event"

{{% /lectures/code %}}

## All the doubts at once

So we turn all the dials together, drawing each input at random, likely values
more often than unlikely ones. We run the model and repeat 2,000 times. This is a **probabilistic sensitivity analysis**. Each draw is one version
of the world that our inputs allow.

{{% lectures/deeper %}}
The twelve inputs, how they are drawn, and a corner we cut
<!--slot-->

These are all the numbers the model is told. The **standard error** is our
statement of how far off each could be. Utility is how good a year of life is, on
a scale where full health is 1; the table calls it quality of life.

<div class="table-scroll">

| Input                     | Guess | Std. error | Source  |
|:--------------------------|------:|-----------:|:--------|
| Rate of heart attacks     |   0.1 |      0.017 | trial   |
| Effect on heart attacks   |  0.72 |       0.24 | trial   |
| Attacks that kill at once |   0.1 |       0.02 | assumed |
| Death rate when stable    |   1.3 |       0.13 | assumed |
| Death rate after attack   |     3 |        0.2 | assumed |
| Quality of life, stable   |  0.79 |      0.012 | trial   |
| Quality after attack      |  0.68 |       0.04 | assumed |
| Quality gain, programme   |  0.05 |      0.015 | trial   |
| Cost of programme year    |   252 |         45 | trial   |
| Cost of a stable year     |   250 |         40 | assumed |
| Cost of year after attack |   600 |        100 | assumed |
| Cost of a heart attack    |   816 |        120 | tariff  |

</div>

Knowing the rate of attacks exactly would not tell us who is who. That is chance,
and the model does not roll dice over it: it works out the average directly.

Doubt about an input and chance between patients differ as a
[standard error differs from a standard deviation](/lectures/data-visualization/uncertainty/).

Moving every input by a fifth for the tornado would be easy and arbitrary. For the
95% ranges, and for the draws, each input needs a **distribution**, a curve
that says which values are likely. The shape follows from what kind of number it
is, after the same report as above.

<div class="table-scroll">

| Input | Distribution | Why |
|:---|:---|:---|
| shares, quality of life | beta | stays between 0 and 1 |
| costs, attack rate | gamma | never negative, long right tail |
| ratios of rates | lognormal | half and double are equally far from 1 |
| gain in quality of life | normal | a difference, may fall below 0 |

</div>

The function `limits()` gives the value below which a chosen share of a
distribution lies, and `draw_inputs()` of the model file does one random draw of
all twelve. <a href="#fig-shapes" class="quarto-xref">Figure 2</a> shows 2,000 draws of four of them.

<figure id="fig-shapes">
<img src="figures/fig-shapes-1.svg" alt="Four histograms. The hazard ratio is skewed to the right, from about 0.35 to 1.4, centred near 0.72. The cost of a programme year runs from about 120 to 430 dollars. The quality of life after an attack is a hump around 0.68. The gain in quality of life is a symmetric bell around 0.05 that almost reaches 0." loading="lazy">
<figcaption>Figure 2: 2,000 drawn values of four inputs, one of each kind of distribution. The effect on attacks, the cost of a programme year and the quality gain rest on the simulated trial.</figcaption>
</figure>

Even with the hazard ratio at the high end of its range, the cost of a QALY stays
positive, although the programme is then assumed to cause more attacks. The model
still gives patients a better year of life while they exercise, so some QALYs are
gained, and they are expensive ones.

Why do the draws give a different ratio from the base case? Nothing has gone
wrong. The model is not a straight line: the average of its answers is not its answer at the average
inputs. The drawn hazard ratios have their middle near 0.72 but their
mean at 0.74. The ratio from
the draws is the mean cost divided by the mean QALYs. We never average 2,000
ratios: a negative ratio from a programme that does harm looks like a bargain.

We have also cut a corner. We drew every input on its own. In
7 of the draws, life
after a heart attack came out better than life before one. Inputs estimated
together, from the same patients, should be drawn together.

Differences that we can see between patients, such as age, are not doubt. They are
called heterogeneity, and they call for running the model group by group.

{{% lectures/code %}}

``` r
inputs[, c("name", "value", "se", "source")]
```

              name  value      se  source
    1   rate_event   0.10   0.017   trial
    2     hr_event   0.72   0.240   trial
    3      p_fatal   0.10   0.020 assumed
    4   smr_stable   1.30   0.130 assumed
    5    smr_after   3.00   0.200 assumed
    6     u_stable   0.79   0.012   trial
    7      u_after   0.68   0.040 assumed
    8       u_gain   0.05   0.015   trial
    9  c_programme 252.00  45.000   trial
    10    c_stable 250.00  40.000 assumed
    11     c_after 600.00 100.000 assumed
    12     c_event 816.00 120.000  tariff

``` r
pick <- c(hr_event = "Hazard ratio\n(lognormal)",
  c_programme = "Programme, US$\n(gamma)",
  u_after = "After attack\n(beta)",
  u_gain = "Quality gain\n(normal)")
shapes <- do.call(rbind, lapply(names(pick), function(n) {
  data.frame(input = pick[[n]],
             value = sapply(draws, function(p) p[[n]]))
}))
shapes$input <- factor(shapes$input, levels = pick)
ggplot(shapes, aes(value)) +
  geom_histogram(bins = 30) +
  facet_wrap(~input, scales = "free", ncol = 2) +
  scale_x_continuous(n.breaks = 3) +
  labs(x = NULL, y = "Draws")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

On the **cost-effectiveness plane** each draw is a dot. Further right means more
QALYs, higher up means more cost, and a dot below a dashed line is good value at
that threshold.

<figure id="fig-plane">
<img src="figures/fig-plane-1.svg" alt="A cloud of 2,000 points, nearly all with extra QALYs between 0 and 0.5 and extra cost between 200 and 1,000 dollars. A few lie left of zero QALYs. Three dashed lines rise from the origin: the line for 662 runs under almost the whole cloud, the line for 2,413 cuts through its middle, and the line for 4,731 passes above most of it." loading="lazy">
<figcaption>Figure 3: Extra cost and health per patient in 2,000 draws. Diamond: their mean. Cross: base case. Lines: thresholds. Inputs partly from a simulated trial.</figcaption>
</figure>

In all 2,000 draws the programme costs more than usual
care. In 18 it also gives fewer QALYs.

The average of the draws gives US\$ 2,259 per QALY, a little more
than the base case. For a model like ours, it is usually taken as the better
estimate of what to expect.

{{% lectures/code %}}

``` r
set.seed(1)
draws <- replicate(2000, draw_inputs(), simplify = FALSE)
results <- as.data.frame(t(sapply(draws, compare)))
round(head(results, 3), 3)
```

         cost  qaly
    1 786.639 0.245
    2 577.902 0.406
    3 737.380 0.265

{{% lectures/then %}}
The twelve inputs, how they are drawn, and a corner we cut
{{% /lectures/then %}}

``` r
ggplot(results, aes(qaly, cost)) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 0) +
  geom_point(alpha = 0.2, size = 1) +
  geom_abline(slope = lim[1:3], intercept = 0,
              linetype = "dashed") +
  annotate("label", x = c(0.58, 0.51, 0.255),
           y = c(0.58, 0.51, 0.255) * lim[1:3], label = usd[1:3]) +
  annotate("point", shape = 23, size = 5, fill = "#8a4b00",
           colour = "white", x = mean(results$qaly),
           y = mean(results$cost)) +
  annotate("point", x = extra[["qaly"]], y = extra[["cost"]],
           shape = 4, size = 4, stroke = 1.8) +
  coord_cartesian(xlim = c(-0.1, 0.65), ylim = c(0, 1350)) +
  labs(x = "Extra QALYs", y = "Extra cost (US$ of 2022)")
```

``` r
colMeans(results)
```

           cost        qaly 
    611.2147187   0.2705449 

``` r
mean_icer <- mean(results$cost) / mean(results$qaly)
round(mean_icer)
```

    [1] 2259

``` r
c(costs_more = sum(results$cost > 0),
  fewer_qalys = sum(results$qaly < 0))
```

     costs_more fewer_qalys 
           2000          18 

{{% /lectures/code %}}

## Counting the worlds that favour it

A cloud is hard to hand over in a meeting. For a given threshold, though, we can
turn each dot into money by taking what its extra QALYs are worth and subtracting
its extra cost. This is the **net monetary benefit**. Above zero, that world favours the programme.

{{% lectures/walkthrough id="1" %}}
Is the programme good value in one possible world?
<!--slot-->

1.  The first draw gains 0.245 QALYs. Price them at US\$ 2,413
    each.

    2,413 × 0.245 = 591

2.  Take away what it costs, US\$ 787.

    591 - 787 = -196

3.  The result is below zero, so that world is against it. The second draw, 0.406 QALYs for
    US\$ 578, does better.

    980 - 578 = 402

4.  Do the same for all 2,000 draws and count those above zero.

    1,109 of 2,000

{{% lectures/result %}}

At US\$ 2,413 a QALY, the programme is good value in
55% of the possible worlds.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{NB} = k \times \text{QALYs} - \text{cost}$$

NB is the net benefit and \(k\) the threshold. QALYs and cost are the extra ones,
over usual care.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
three <- data.frame(qaly = round(results$qaly[1:3], 3),
                    cost = round(results$cost[1:3]))
three$worth <- round(lim[2] * three$qaly)
three$net <- three$worth - three$cost
three
```

       qaly cost worth  net
    1 0.245  787   591 -196
    2 0.406  578   980  402
    3 0.265  737   639  -98

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Count at every threshold, join the points, and we have the **cost-effectiveness
acceptability curve**.

<figure id="fig-ceac">
<img src="figures/fig-ceac-1.svg" alt="An S-shaped curve from 0 at a threshold of zero, rising steeply between 1,000 and 3,000 dollars per QALY and flattening below 100%. Marked points: 0.55% at 662, 21% at 1,500, 55% at 2,413, 69% at 3,000, 88% at 4,731 and 98% at 14,192." loading="lazy">
<figcaption>Figure 4: Share of draws in which the programme is good value. Inputs partly from a simulated trial, partly assumed. US$ of 2022.</figcaption>
</figure>

Read <a href="#fig-ceac" class="quarto-xref">Figure 4</a> upwards from a threshold. At US\$ 662 the programme is good
value in 11 of the 2,000 draws, as good as never. At US\$
2,413 it is close to a toss-up. The curve never reaches 100%, because no price rescues a
draw that loses QALYs.

{{% lectures/keynumber %}}
88%
<!--slot-->

of the draws favour the programme when a QALY is worth US\$ 4,731, one GDP a
head.

{{% /lectures/keynumber %}}

What the curve does *not* say matters as much.[^3]

- It is not a [p-value](/lectures/biostatistics/hypothesis/), the chance of data
  at least this extreme if there were no effect. The curve gives the chance that
  the programme is good value, given our data, model and ranges.
- It is not the size of a mistake. A 45% chance of
  being wrong could mean wrong by a few dollars or by thousands.
- It does not choose for us. A decision due now should follow the net benefit
  averaged over all draws, even when we are far from 95% sure.[^4]

On today's evidence, at US\$ 2,413 that average is US\$ 42 per patient, so
the programme is the better choice. At US\$ 1,500 it is minus US\$
205, so usual care is.

{{% lectures/deeper %}}
When the likeliest winner is not the best on average
<!--slot-->

In the figures we mark our four thresholds and two round values between them,
1,500 and 3,000.

The option that wins most draws and the option that is best on average can differ,
and so it was proposed to draw a second line that follows the
best option on average, the cost-effectiveness frontier.[^5] In our draws
they differ only in a sliver of thresholds, but we can find it.

Between US\$ 2,238 and 2,259 per QALY the programme
wins more draws than it loses, and still loses on average.

The curve itself carries a little luck. With another set of random draws the
shares move: with 2,000 draws one standard error is about
1.1 points near the middle.

{{% lectures/code %}}

``` r
k <- 2000:2500
odd <- sapply(k, function(x) mean(net(x) > 0) > 0.5 &
                mean(net(x)) < 0)
range(k[odd])
```

    [1] 2238 2259

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
net <- function(k) k * results$qaly - results$cost
thresholds <- sort(c(lim, 1500, 3000))
chance <- sapply(thresholds, function(k) mean(net(k) > 0))
mean_net <- sapply(thresholds, function(k) mean(net(k)))
data.frame(threshold = thresholds, chance = round(chance, 4),
           mean_net = round(mean_net))
```

      threshold chance mean_net
    1       662 0.0055     -432
    2      1500 0.2140     -205
    3      2413 0.5545       42
    4      3000 0.6935      200
    5      4731 0.8820      669
    6     14192 0.9755     3228

{{% lectures/then %}}
Is the programme good value in one possible world?
{{% /lectures/then %}}

``` r
grid <- seq(0, 15000, 50)
curve <- data.frame(k = grid,
  chance = sapply(grid, function(k) mean(net(k) > 0)))
points <- data.frame(k = thresholds, chance = chance,
  label = paste0(signif(100 * chance, 2), "%"),
  above = c(-0.6, 0.8, 0.8, 1.3, 1.6, 1.6))
ggplot(curve, aes(k, chance)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = points, size = 3) +
  geom_text(data = points, aes(label = label, vjust = above),
            hjust = -0.2) +
  scale_x_continuous(breaks = c(0, lim[3], 10000, lim[4]),
    labels = n0) +
  scale_y_continuous(limits = c(0, 1.06),
    labels = function(y) paste0(100 * y, "%")) +
  labs(x = "Threshold (US$ per QALY)",
       y = "Draws that are good value")
```

{{% lectures/then %}}
When the likeliest winner is not the best on average
{{% /lectures/then %}}
{{% /lectures/code %}}

## What more research would be worth

"Fifty-five per cent," says the director. "Should we study it more?"

A study is worth something only if it could change what we do. Somebody with no
weather forecast decides once, for all days, whether to take an umbrella, and
somebody with a perfect forecast decides day by day. Our possible worlds are the
days, and what knowing the real one would gain is the **expected value of perfect
information**.

At US\$ 2,413 a QALY it is worth US\$ 115 per patient.
Suppose the decision will cover 10,000 patients, a number we have **invented** to
show the sum. Then knowing every input exactly would be worth about US\$
1,200,000. No real study tells us everything, so
this is a ceiling, since a study that costs more is not worth doing, while one
that costs less may be.[^6]

{{% lectures/takeaway %}}

Learning only the programme's effect on heart attacks would be worth US\$
96 of the US\$ 115 a patient that knowing
every input is worth.

{{% /lectures/takeaway %}}

So study whether the programme prevents
heart attacks, and follow people long enough to
[see them](/lectures/health-economics/survival/). The cost of a
programme year we can pin down far more cheaply, with a price list and an
attendance sheet.

{{% lectures/deeper %}}
How the value of knowing is worked out
<!--slot-->

Take only the first three draws, at US\$ 2,413 a QALY. Their net benefits are
-196, 402 and -98. Today we
must choose once for all three: on average the programme gains
36, so we choose it. If somebody told us which world is real,
we would take the programme only where it wins, and get
134 on average. Knowing is worth the difference,
98 per patient in this small
example. With all 2,000 draws it is 115.

In symbols, with NB for net benefit:

$$A = \text{mean}(\max(\text{NB}, 0))$$

$$B = \max(\text{mean}(\text{NB}), 0)$$

$$\text{EVPI} = A - B$$

Zero stands for usual care, whose extra net benefit is nothing by definition. The
value changes with the threshold, as <a href="#fig-evpi" class="quarto-xref">Figure 5</a> shows.

<figure id="fig-evpi">
<img src="figures/fig-evpi-1.svg" alt="A curve that is zero at low thresholds, climbs to a sharp peak of about 130 dollars near 2,300 dollars per QALY, and falls away to about 15 dollars at 14,192." loading="lazy">
<figcaption>Figure 5: What perfect knowledge would be worth for one patient, by threshold. Inputs partly from a simulated trial, partly assumed. US$ of 2022.</figcaption>
</figure>

At US\$ 662 perfect knowledge is worth US\$ 0.3: we
would say no, and are hardly ever wrong. At US\$ 4,731 it is worth US\$
37, or about US\$ 370,000
for 10,000 patients. The peak sits where the choice is closest, at US\$
2,259, where the programme's average net benefit is zero. A real count
would also discount future patients, and stop where the answer goes out of date.

Learning a single input is harder to value. Across the draws, we find the average net benefit for each value of the one
input, by fitting a smooth curve to the 2,000 points with regression. That curve
is what we would expect if we knew this input and nothing else. Then we apply the
same sum as before to the curve instead of the draws.[^7] The function
`partial()` does this.

{{% lectures/table %}}
<div class="table-scroll">

| If we learnt exactly     | Worth per patient (US\$) |
|:-------------------------|-------------------------:|
| Effect on heart attacks  |                       96 |
| Cost of a programme year |                       33 |
| Gain in quality of life  |                       20 |
| All twelve inputs        |                      115 |

</div>
<!--slot-->
At a threshold of US\$ 2,413 per QALY.
{{% /lectures/table %}}

The single values do not add up to the whole, and need not.

{{% lectures/code %}}

``` r
fine <- data.frame(k = sort(c(grid, mean_icer)))
fine$evpi <- sapply(fine$k, evpi)
points$evpi <- value
points$label <- round(value, ifelse(value < 1, 1, 0))
ggplot(fine, aes(k, evpi)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = points, size = 3) +
  geom_text(data = points, aes(label = label),
            hjust = -0.3, vjust = -0.4) +
  scale_x_continuous(breaks = c(0, lim[3], 10000, lim[4]),
    labels = n0) +
  ylim(0, 145) +
  labs(x = "Threshold (US$ per QALY)",
       y = "Value per patient (US$)")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
evpi <- function(k) {
  gain <- net(k)
  mean(pmax(gain, 0)) - max(mean(gain), 0)
}
value <- sapply(thresholds, evpi)
data.frame(threshold = thresholds, evpi = round(value, 1))
```

      threshold  evpi
    1       662   0.3
    2      1500  26.9
    3      2413 115.3
    4      3000  78.5
    5      4731  37.4
    6     14192  15.4

``` r
drawn <- do.call(rbind, lapply(draws, as.data.frame))
partial <- function(name, k) {
  fit <- fitted(lm(net(k) ~ poly(drawn[[name]], 4)))
  mean(pmax(fit, 0)) - max(mean(fit), 0)
}
one <- sapply(inputs$name, partial, k = lim[2])
round(sort(one, decreasing = TRUE)[1:4], 1)
```

       hr_event c_programme      u_gain     u_after 
           96.4        32.5        19.5         3.2 

``` r
patients <- 10000 # invented
signif(patients * c(evpi(lim[2]), evpi(lim[3])), 2)
```

    [1] 1200000  370000

{{% lectures/then %}}
How the value of knowing is worked out
{{% /lectures/then %}}
{{% /lectures/code %}}

## The assumptions nobody draws

Every one of the 2,000 worlds has three states, a constant rate of attacks and a
programme whose effect stops the day it ends. The draws cannot question what they
all share. For that we change the model itself, one assumption at a time. The
**discount rate** is how much less a dollar or a QALY counts for each year we
wait for it.

{{% lectures/table %}}
<div class="table-scroll">

| What we change                | US\$ per QALY |
|:------------------------------|--------------:|
| Nothing (base case)           |         2,128 |
| Programme of 1 year, not 3    |         2,036 |
| Programme for life (45 years) |         2,692 |
| No discounting                |         1,840 |
| Discounting 5% a year, not 3% |         2,301 |
| No effect on heart attacks    |         5,040 |

</div>
<!--slot-->
Each change alone. Model fed partly by a simulated trial.
{{% /lectures/table %}}

Of the changes to length and discounting, only the programme for life passes US\$
2,413, and none passes US\$ 4,731. Take away the effect on heart attacks
altogether, and all that remains is feeling better during
the programme. At US\$ 4,731 that is not quite enough to make it good
value.

One assumption has already failed a test. In three years the model lets
[fewer patients die](/lectures/health-economics/model/) than died in the simulated
trial.

These are only the assumptions that we could switch. The rate of attacks might
rise with age instead of staying constant, which is a choice of
[curve](/lectures/health-economics/survival/) our data cannot settle. People might
stop coming, the benefit might fade slowly, a second attack might matter, and
exercise might change who dies of other causes. No number of draws will say. All
we can do is list such assumptions, test those we can, and admit that their doubt
may be at least as large as the doubt we measured.

{{% lectures/code %}}

``` r
scenario <- function(p = base, ...) {
  x <- compare(p, ...)
  round(x[["cost"]] / x[["qaly"]])
}
no_effect <- base
no_effect$hr_event <- 1
years <- sapply(c(1, 3, 5, 45), function(y) scenario(years = y))
names(years) <- c("1 year", "3 years", "5 years", "45 years")
rates <- sapply(c(0, 0.03, 0.05),
                function(r) scenario(discount = r))
names(rates) <- c("0%", "3%", "5%")
years
```

      1 year  3 years  5 years 45 years 
        2036     2128     2213     2692 

``` r
rates
```

      0%   3%   5% 
    1840 2128 2301 

``` r
c(no_effect_on_attacks = scenario(no_effect))
```

    no_effect_on_attacks 
                    5040 

{{% /lectures/code %}}

## The answer to "exactly"

Exactly? No. What we can say comes from a model fed partly by a simulated trial.
Our best estimate is between US\$ 2,128 and 2,259 per
QALY. At US\$ 4,731, one GDP a head, the programme is probably worth it, with a
chance of 88%. At US\$ 2,413 it is close to a
toss-up and leans to yes, at 55%. At US\$ 662 it
is not worth it. The doubt that matters most is whether the programme prevents
heart attacks.

All of it is practice on a trial that never happened. We also
cannot say that the 95% ranges are right, since we chose some widths ourselves,
or how likely it is that the model is the right kind of model.

The doctor hears "probably worth it" and is delighted.

[^1]: Woods, B., Revill, P., Sculpher, M., & Claxton, K. (2016).
    Country-level cost-effectiveness thresholds: initial estimates and the need
    for further research. *Value in Health*, 19(8), 929--935.
    <https://doi.org/10.1016/j.jval.2016.02.017>. Rough estimates, carried over
    from a British one.

[^2]: Briggs, A. H., Weinstein, M. C., Fenwick, E. A. L., Karnon, J.,
    Sculpher, M. J., & Paltiel, A. D. (2012). Model parameter estimation and
    uncertainty: a report of the ISPOR-SMDM Modeling Good Research Practices
    Task Force-6. *Value in Health*, 15(6), 835--842.
    <https://doi.org/10.1016/j.jval.2012.04.014>. Advice by experts.

[^3]: Fenwick, E., Marshall, D. A., Levy, A. R., & Nichol, G. (2006). Using
    and interpreting cost-effectiveness acceptability curves: an example using
    data from a trial of management strategies for atrial fibrillation. *BMC
    Health Services Research*, 6, 52.
    <https://doi.org/10.1186/1472-6963-6-52>

[^4]: Claxton, K. (1999). The irrelevance of inference: a decision-making
    approach to the stochastic evaluation of health care technologies. *Journal
    of Health Economics*, 18(3), 341--364.
    <https://doi.org/10.1016/S0167-6296(98)00039-3>

[^5]: Fenwick, E., Claxton, K., & Sculpher, M. (2001). Representing
    uncertainty: the role of cost-effectiveness acceptability curves. *Health
    Economics*, 10(8), 779--787. <https://doi.org/10.1002/hec.635>

[^6]: Rothery, C., Strong, M., Koffijberg, H., Basu, A., Ghabri, S., Knies,
    S., Murray, J. F., Sanders Schmidler, G. D., Steuten, L., & Fenwick, E.
    (2020). Value of information analytical methods: report 2 of the ISPOR Value
    of Information Analysis Emerging Good Practices Task Force. *Value in
    Health*, 23(3), 277--286. <https://doi.org/10.1016/j.jval.2020.01.004>

[^7]: Strong, M., Oakley, J. E., & Brennan, A. (2014). Estimating
    multiparameter partial expected value of perfect information from a
    probabilistic sensitivity analysis sample: a nonparametric regression
    approach. *Medical Decision Making*, 34(3), 311--326.
    <https://doi.org/10.1177/0272989X13505910>. They use more flexible curves
    than our polynomial.
