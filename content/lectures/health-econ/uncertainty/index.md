---
title: How Wrong Could We Be?
description: >-
  Our model, fed partly by a simulated trial, says an exercise programme costs
  about two thousand dollars for each year of good life it adds. We move its
  inputs one at a time, then all at once, draw an acceptability curve, ask what
  a perfect answer would be worth, and end with the assumptions that no
  simulation can see.
date: 2026-12-26T00:00:00.000Z
weight: 120
tags:
  - health-economics
  - r
math: true
params:
  kind: lecture
---


The director holds the clinic's budget, and has our report open at the page with
the one number on it. The exercise programme for our heart patients, it says,
costs a little over two thousand US dollars of 2022 for each extra year of good
life.

"Two thousand dollars a QALY," says the director. "Exactly?"

A **QALY**, a quality-adjusted life year, is one year of life
[in full health](/lectures/health-econ/outcomes/). Two years at half of full
health also make one. The number on the page is the extra cost divided by the
extra QALYs, the [incremental cost-effectiveness
ratio](/lectures/health-econ/comparison/), or ICER. It comes from
[a model](/lectures/health-econ/model/) that follows heart patients from middle
age, year by year, through three states: stable, after a heart attack, and dead.

Part of what goes into that model comes from our trial of
302 patients, and that trial is
**simulated**. Their ages and sexes are real. The exercise, the heart
attacks and the answers about health never happened. Nothing here shows that
exercise works.

## One number stands on twelve others

We load the model and run it once, with our best guess for every input. This is
called the **base case**.

The programme adds US\$ 602 (of 2022) and
0.283 QALYs for each patient, which gives US\$
2,128 per QALY. Run it again and we get the
same digits. A computer is very consistent. That is not the same as being sure.

The model has 12 **inputs**, the numbers we have to give it before
it can answer.

The column `source` is the first confession. Some inputs come from the simulated
trial, one from a hospital tariff, and 6 are
assumed: we chose them. The column `se` is the **standard error**, our statement
of how far off each value could be. Even the cost of the programme, which we
"measured", multiplies simulated sessions, visits and nights by unit prices
that are illustrative, which means that we invented them. A supervised session costs US\$
4 because
we said so.

Whether US\$ 2,128 is good value depends on
the **threshold**, the most a health system should pay for one QALY. For
Indonesia we have several, and they are all shares of **GDP a head**, the yearly
output of the economy divided by its people.

The first two, US\$ 662 and 2,413 per QALY, are estimates of what the
health system gives up elsewhere when it spends money here.[^1] Then come
one GDP a head, US\$ 4,731, and three, US\$ 14,192, the limits in the
Indonesian guideline of 2022.
The base case lies under some of these and over others, so how far it could
move matters.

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

"Uncertain" covers three different things, and they need different
treatment.[^2] The advice in this chapter on ranges and shapes comes from
the same report.

The first is **chance between patients**, or stochastic uncertainty. Take eight patients who are identical,
each with the model's rate of a heart attack, 0.1 per year. We
ask how long each waits for the first one, if nothing else happens to them.

Same patient, same risk, and waits from 1.4 to
28.9 years. Knowing the rate exactly would not tell us who is
who. But the director pays for hundreds of patients, and over hundreds luck
largely evens out. Our model does not roll dice at all: it works out the average
directly.

The second is **doubt about the inputs**, or parameter uncertainty. Is the rate really
0.1, or is it 0.08? This does not even out over patients. If the
rate is wrong, it is wrong for every one of them. A larger study would shrink the
doubt. It is the difference between a standard deviation and a
[standard error](/lectures/dataviz/uncertainty/).

The third is **doubt about the structure**, or structural uncertainty: whether three states and our rules
for moving between them are a fair picture at all. There is no standard error for
that.

Patients also differ in ways we can see, such as age. That is not doubt. It is
called heterogeneity, and it is a reason to run the model separately for separate
groups.

{{% lectures/code %}}

``` r
set.seed(1)
wait <- rexp(8, rate = base$rate_event)
round(sort(wait), 1)
```

    [1]  1.4  1.5  4.4  5.4  7.6 11.8 12.3 28.9

{{% /lectures/code %}}

## One doubt at a time

The simplest test is to move one input to the low end of what we believe, run the
model, move it to the high end, run it again, and leave all others at the base
case. This is a **one-way sensitivity analysis**.

How far should we move it? Moving everything by a fifth is easy and arbitrary,
because we know some inputs much better than others. Instead we take the
range that holds the middle 95% of what we believe about each input. For that,
each input needs a **distribution**, a curve that says which values are likely.
The column `dist` in the inputs names it, and the next section says why. This
function returns the value below which a given share of the distribution lies.

Then we run the model at both ends of each input, and sort the inputs by how far
the ICER travels.

A picture of this table, longest bar on top, is called a **tornado diagram**,
after its shape.

<figure id="fig-tornado">
<img src="figures/fig-tornado-1.svg" alt="Tornado diagram of twelve inputs. The hazard ratio of the programme is by far the longest bar, from about 1,200 to 11,500 dollars per QALY. The cost of a programme year runs from about 1,300 to 3,100 and the utility gain from about 1,650 to 3,000. The other nine bars are short and stay below 2,400." loading="lazy">
<figcaption>Figure 1: ICER when one input moves to either end of its 95% range and the others stay at the base case. Solid line: base case. Dashed lines: thresholds. Inputs partly from a simulated trial, partly assumed. US$ of 2022.</figcaption>
</figure>

One bar dwarfs the rest. The **hazard ratio** says how the rate of heart attacks
with the programme compares with the rate without it: 0.72 means
28% lower. Its range runs from
0.45, far fewer attacks, to
1.15, somewhat more. Over that range the ICER goes from
US\$ 1,155 to US\$
11,522. It is the only input that
can, on its own, push the answer past US\$ 4,731. Past US\$ 2,413, the
cost of the programme and the utility gain can push it too. (**Utility** is how
good a year is, on a scale where full health is 1.) The other
9 hardly matter here.

Even at the high end the ICER stays positive, although the programme is then assumed
to cause more attacks. The model still gives patients a better year of life while they
exercise, so some QALYs are gained, and they are expensive ones.

The tornado has a weakness. Each bar assumes that everything else sits exactly
where we guessed. In the real world the programme can cost more than we thought
*and* help less than we hoped. Nor does the picture say how likely the end of a
bar is.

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
  hr_event = "Hazard ratio of programme",
  p_fatal = "Attacks that kill at once",
  smr_stable = "Death rate, stable",
  smr_after = "Death rate, after attack",
  u_stable = "Utility, stable",
  u_after = "Utility, after attack",
  u_gain = "Utility gain in programme",
  c_programme = "Cost of programme year",
  c_stable = "Cost of year, stable",
  c_after = "Cost of year, after attack",
  c_event = "Cost of a heart attack")
ends <- data.frame(input = rep(tornado$input, 2),
  icer = c(tornado$at_low, tornado$at_high),
  end = factor(rep(c("low", "high"), each = nrow(tornado)),
               c("low", "high")))
ends$label <- factor(nice[ends$input],
                     levels = rev(nice[tornado$input]))
ggplot(ends, aes(icer, label, colour = end, shape = end)) +
  geom_vline(xintercept = base_icer) +
  geom_vline(xintercept = lim[2:3], linetype = "dashed") +
  geom_segment(aes(xend = base_icer, yend = label),
               linewidth = 3) +
  geom_point(size = 3) +
  annotate("text", x = lim[2:3] + 140, y = 2, hjust = 0,
           label = usd[2:3]) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = seq(2000, 12000, 2000),
    labels = function(x) format(x, big.mark = ",")) +
  labs(x = "Extra cost per extra QALY (US$ of 2022)", y = NULL,
       colour = "Input at its", shape = "Input at its")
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

So we let every input move together. We draw one value for each input from its
distribution, run the model, write down the result, and repeat. This is a
**probabilistic sensitivity analysis**. The shape of each distribution follows
from what kind of number the input is.

<div class="table-scroll">

| Input | Distribution | Why |
|:-----------------------|:-----------------------|:-----------------------|
| shares and utilities | beta | stays between 0 and 1 |
| costs, the attack rate | gamma | never negative, with a long right tail |
| hazard and death rate ratios | lognormal | a ratio: half and double are equally far from 1 |
| utility gain | normal | a difference, which may fall below 0 |

</div>

The function `draw_inputs()` of the model file does one such draw. We make
2,000.

<figure id="fig-shapes">
<img src="figures/fig-shapes-1.svg" alt="Four histograms. The hazard ratio is skewed to the right, from about 0.35 to 1.4, centred near 0.72. The cost of a programme year runs from about 120 to 430 dollars. The utility after an attack is a hump around 0.68. The utility gain is a symmetric bell around 0.05 that almost reaches 0." loading="lazy">
<figcaption>Figure 2: 2,000 drawn values of four inputs, one of each kind of distribution. The hazard ratio, the cost of a programme year and the utility gain rest on the simulated trial.</figcaption>
</figure>

Each result is one version of the world that our inputs allow. We plot them on
the **cost-effectiveness plane**: extra QALYs across, extra cost up.

<figure id="fig-plane">
<img src="figures/fig-plane-1.svg" alt="A cloud of 2,000 points, nearly all with extra QALYs between 0 and 0.5 and extra cost between 200 and 1,000 dollars. A few lie left of zero QALYs. Three dashed lines rise from the origin: the line for 662 runs under almost the whole cloud, the line for 2,413 cuts through its middle, and the line for 4,731 passes above most of it." loading="lazy">
<figcaption>Figure 3: Extra cost and extra QALYs per patient in 2,000 draws. Diamond: mean of the draws. Cross: base case. A draw below a dashed line is good value at that threshold (US$ per QALY). Inputs partly from a simulated trial. US$ of 2022.</figcaption>
</figure>

All 2,000 draws cost more than usual
care. In 18 of them the programme also gives fewer QALYs,
so it loses on both counts. That is why we divide the mean cost by the mean
QALYs, and never average 2,000 ratios: a negative ratio from a programme that
harms looks like a bargain.

The means of the draws give US\$
2,259 per QALY, not
2,128. Nothing has gone wrong. The model is
not a straight line, and some distributions are lopsided: the drawn hazard ratios
have their middle near 0.72 but their mean at
0.74. For such a model the
mean over the draws is usually taken as the better estimate of what to expect.

We have also cut a corner. We drew every input on its own. In
7 of the draws, life
after a heart attack came out better than life before one. Inputs estimated
together, from the same patients, should be drawn together.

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

``` r
pick <- c(hr_event = "Hazard ratio (lognormal)",
  c_programme = "Programme year, US$ (gamma)",
  u_after = "Utility after attack (beta)",
  u_gain = "Utility gain (normal)")
shapes <- do.call(rbind, lapply(names(pick), function(n) {
  data.frame(input = pick[[n]],
             value = sapply(draws, function(p) p[[n]]))
}))
ggplot(shapes, aes(value)) +
  geom_histogram(bins = 30) +
  facet_wrap(~input, scales = "free") +
  labs(x = NULL, y = "Draws")
```

``` r
ggplot(results, aes(qaly, cost)) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 0) +
  geom_point(alpha = 0.2, size = 1) +
  geom_abline(slope = lim[1:3], intercept = 0,
              linetype = "dashed") +
  annotate("text", x = c(0.63, 0.545, 0.245),
           y = c(490, 1340, 1340), label = usd[1:3]) +
  annotate("point", shape = 23, size = 4, fill = "#8a4b00",
           colour = "white", x = mean(results$qaly),
           y = mean(results$cost)) +
  annotate("point", x = extra[["qaly"]], y = extra[["cost"]],
           shape = 4, size = 4, stroke = 1.5) +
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

## How often would we be right?

A cloud is hard to hand over in a meeting. For a given threshold, we can turn each
draw into money. The **net monetary benefit** is what the extra QALYs are worth at
the threshold, minus the extra cost. Above zero, that draw favours the programme.
We count how many do, and also take the average. To our four thresholds we add
1,500 and 3,000, two round values in between.

Doing this for every threshold gives the **cost-effectiveness acceptability
curve**.

<figure id="fig-ceac">
<img src="figures/fig-ceac-1.svg" alt="An S-shaped curve from 0 at a threshold of zero, rising steeply between 1,000 and 3,000 dollars per QALY and flattening below 100%. Marked points: 0.55% at 662, 21% at 1,500, 55% at 2,413, 69% at 3,000, 88% at 4,731 and 98% at 14,192." loading="lazy">
<figcaption>Figure 4: Share of 2,000 draws in which the programme has a positive net benefit, by threshold. Inputs partly from a simulated trial, partly assumed. US$ of 2022.</figcaption>
</figure>

Read it upwards from a threshold. At US\$ 662 the programme is good value
in 11 of the 2,000 draws: as good as never. At US\$
2,413 it is so in 55% of draws, close to
a coin toss. At US\$ 4,731 it is 88%. The
curve never reaches 100%, because no threshold can rescue a draw that loses
QALYs. With another seed these shares move a little: at 2,000 draws one standard
error is about 1.1 points near the middle.

It is just as important to know what the curve does *not* say.[^3]

- It is not a p-value. A [p-value](/lectures/biostatistics/hypothesis/) is the
  chance of data this extreme if a null hypothesis is true. The curve is the
  chance that the programme is good value at a threshold, given our data, our
  model and our distributions.
- It is not the size of a mistake. A
  45% chance of being wrong could mean wrong
  by a few dollars or by a few thousand.
- It does not choose for us. A decision that has to be made now should follow the
  mean net benefit, not wait for 95%.[^4] The most probable winner and the
  best on average can even differ, and so it was proposed to draw a second line
  that follows the best on average, the cost-effectiveness frontier.[^5]

In our draws they differ only in a sliver of thresholds, but we can find it.

Between US\$ 2,238 and
2,259 per QALY the programme wins more draws
than it loses, and still loses on average.

So on today's evidence the programme is the better choice at US\$ 2,413,
where its mean net benefit is US\$ 42 per patient. At
US\$ 1,500 usual care is the better choice: there the programme's mean net benefit
is minus US\$ 205.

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

``` r
grid <- seq(0, 15000, 50)
curve <- data.frame(k = grid,
  chance = sapply(grid, function(k) mean(net(k) > 0)))
points <- data.frame(k = thresholds, chance = chance,
  label = paste0(signif(100 * chance, 2), "%"),
  above = c(-0.8, 1.3, 1.3, 1.3, 1.3, 1.3))
ggplot(curve, aes(k, chance)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = points, size = 3) +
  geom_text(data = points, aes(label = label, vjust = above),
            hjust = -0.15) +
  scale_x_continuous(breaks = c(0, lim[2:3], 10000, lim[4]),
    labels = function(x) format(x, big.mark = ",")) +
  scale_y_continuous(limits = c(0, 1.02),
    labels = function(y) paste0(100 * y, "%")) +
  labs(x = "Threshold (US$ of 2022 per QALY)",
       y = "Chance of good value")
```

``` r
k <- 2000:2500
odd <- sapply(k, function(x) mean(net(x) > 0) > 0.5 &
                mean(net(x)) < 0)
range(k[odd])
```

    [1] 2238 2259

{{% /lectures/code %}}

## What would a perfect answer be worth?

"Fifty-five per cent," says the director. "Should we study it more?"

A study is worth something only if it could change what we do, and then only as
much as the better choice gains. Imagine that before deciding, somebody tells us
which of the 2,000 worlds is the real one. We would pick the better option in
that world, and never be wrong. Today we must pick one option for all worlds,
the one with the higher average. The difference between these two is the
**expected value of perfect information**, or EVPI:

$$\text{EVPI} = \text{mean}(\max(\text{net benefit}, 0)) - \max(\text{mean}(\text{net benefit}), 0)$$

Zero stands for usual care, whose extra net benefit is nothing by definition.

<figure id="fig-evpi">
<img src="figures/fig-evpi-1.svg" alt="A curve that is zero at low thresholds, climbs to a sharp peak of about 130 dollars near 2,300 dollars per QALY, and falls away to about 15 dollars at 14,192." loading="lazy">
<figcaption>Figure 5: Expected value of perfect information per patient, by threshold. Inputs partly from a simulated trial, partly assumed. US$ of 2022.</figcaption>
</figure>

At US\$ 662 perfect knowledge is worth US\$ 0.3 per
patient: we would say no, and we are hardly ever wrong. At US\$ 2,413 it is
worth US\$ 115, and at US\$ 4,731 only US\$
37. The peak sits where the choice is closest, at US\$
2,259, where the mean net benefit of the
programme is zero.

A study serves more than one patient. Suppose the decision will cover 10,000
patients, a number we have **invented** to show the sum.

At US\$ 2,413 perfect information is worth about US\$
1,200,000,
and at US\$ 4,731 about US\$
370,000.
This is a ceiling. No real study tells us everything, so a study that costs more
than the ceiling is not worth doing. One that costs less may be.[^6] A real
count would also discount future patients, and stop where the answer goes out of
date.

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
fine <- data.frame(k = sort(c(grid, mean_icer)))
fine$evpi <- sapply(fine$k, evpi)
points$evpi <- value
points$label <- round(value, ifelse(value < 1, 1, 0))
ggplot(fine, aes(k, evpi)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = points, size = 3) +
  geom_text(data = points, aes(label = label),
            hjust = -0.3, vjust = -0.4) +
  scale_x_continuous(breaks = c(0, lim[2:3], 10000, lim[4]),
    labels = function(x) format(x, big.mark = ",")) +
  ylim(0, 145) +
  labs(x = "Threshold (US$ of 2022 per QALY)",
       y = "EVPI per patient (US$)")
```

``` r
patients <- 10000 # invented
signif(patients * c(evpi(lim[2]), evpi(lim[3])), 2)
```

    [1] 1200000  370000

{{% /lectures/code %}}

## Which doubt to remove

A study does not measure everything. We can ask what it is worth to learn *one*
input exactly. The idea: across the draws, find the average net benefit for each
value of that input, by fitting a curve with regression. Then apply the EVPI sum
to the curve.[^7]

At US\$ 2,413, knowing the hazard ratio is worth US\$
96 of the US\$ 115. The cost of the
programme is worth US\$ 33 and the utility gain US\$
20. These do not add up to the whole, and need not. The
advice is clear all the same: if we study one thing, study whether the programme
prevents heart attacks, and follow people long enough to
[see them](/lectures/health-econ/survival/). The cost of a programme year we can
pin down far more cheaply, with a price list and an attendance sheet.

{{% lectures/code %}}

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

{{% /lectures/code %}}

## The assumptions nobody draws

Every one of the 2,000 worlds has three states, a constant rate of attacks and a
programme whose effect stops the day it ends. The draws cannot question what they
all share. For that we change the model itself, one assumption at a time, and
look at what happens. We can change how long the programme lasts, the discount
rate (how much less a dollar or a QALY counts for each year we wait for it), and
whether the programme affects heart attacks at all.

From one year of programme to 45, the ICER moves from US\$
2,036 to
2,692. From no discounting to 5%, it moves from
US\$ 1,840 to
2,301. None of these crosses US\$ 4,731, and
only the programme for life crosses US\$ 2,413. Take away the effect on heart attacks altogether, and the
ICER is US\$ 5,040: all that remains is
feeling better during the programme, and at US\$ 4,731 that is not quite
enough.

One assumption has already failed a test. In three years the model lets
[fewer patients die](/lectures/health-econ/model/) than died in the simulated trial.

These are only the assumptions that we thought of and could switch. What if the
rate of attacks rises with age instead of staying constant, a choice of
[curve](/lectures/health-econ/survival/) our data cannot settle? What if people
stop coming, if the benefit fades slowly, if a second attack matters, or if
exercise changes who dies of other causes? No number of draws will say. All we
can do is list such assumptions, test those we can, and admit that the doubt they
leave may be at least as large as the doubt we measured.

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

## What we can tell the director

"So, exactly?" No. Here is what we can say, all of it about a model fed partly by
a simulated trial.

- Our best estimate is between US\$
  2,128 and
  2,259 per QALY.
- At US\$ 4,731, one GDP a head, the programme is probably worth it: the
  chance is 88%.
- At US\$ 2,413 it is close to a toss-up, leaning to yes. At US\$ 662
  it is not worth it.
- The doubt that matters most is whether the programme prevents heart attacks.

And what we cannot say. We cannot say whether exercise works: our trial never
happened. We cannot say that the 95% ranges are right: for the assumed inputs we
chose the widths ourselves. We cannot put a probability on the model being the
right kind of model.

The director thinks about it. "Probably worth it, at the higher threshold. I can
work with probably." Then the director turns to the last page, which is empty.
"*Worth it* is one thing. I have to pay for it this year, for everybody who walks
in. What does that come to?"

Good value can still be too expensive. That is
[Worth It, but Can We Pay?](/lectures/health-econ/budget/)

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
