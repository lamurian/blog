---
title: Is It Worth It?
description: >-
  Two numbers on a napkin lead two people to opposite answers. We divide the
  extra cost by the extra health, draw it on a plane, drop the options that
  nobody should buy, and ask how much a year in good health may cost.
date: 2026-12-26T00:00:00.000Z
weight: 80
tags:
  - health-economics
  - r
math: true
params:
  kind: lecture
---


We have what each patient cost and we have their QALYs. A QALY, or
quality-adjusted life-year, is one year lived in full health. Two years in health
that counts for half make one QALY too. We built them in
[How Much Is a Better Year?](/lectures/health-econ/outcomes/)

So costs sit on one side and health on the other. At lunch the doctor, who wants
the exercise programme for everybody, turns a napkin over, writes down two numbers
and slides it to the director, who holds the budget. The numbers are what one QALY
costs in each group.

"Both are tiny," says the doctor. "Fund it."

"The programme's number is more than twice the other," says the director. "Why
would I buy the expensive one?"

One napkin, two readers, opposite answers. Both are reading numbers that cannot
settle the question.

## Two numbers on a napkin

The numbers come from our trial of the programme against usual care. The trial is
**simulated**. Nobody was ever randomised, and nothing here shows that exercise
works. Only the age, sex and diagnosis of the patients are real. The prices of a
session, a clinic visit and a night in hospital are **invented** by us too. All
money is in US dollars of 2022, and we count only what the payer of the care
pays. That is our own choice, as in
[What Does It Cost?](/lectures/health-econ/costs/). Indonesia's guideline for
assessing health technology asks for the wider view of society in its main
analysis.[^1]

We read [the file](/lectures/data/trial.csv) and turn the answers into QALYs and
the use of care into costs, as in the earlier chapters.

Now the mean cost and the mean QALYs of each group. The programme group happened
to start in slightly worse health, so we ask a regression what each group would
have had if both had started alike.

The last column is the napkin: US\$ 227 for a
QALY in usual care and US\$ 517 in the
programme. Each is an **average cost-effectiveness ratio**: all the money of a
group divided by all its health.

Ask what such a ratio compares a group with. With nothing: no money spent and no
QALYs lived. It would matter if the choice were between the programme and patients
who cost nothing and have no health at all. Nobody in this clinic faces that
choice. Without the programme our patients still get usual care, still have about
0.78 QALYs in the year and still cost about US\$
177. What we can buy, or not buy, is only the step from there.

<figure id="fig-napkin">
<img src="figures/fig-napkin-1.svg" alt="Two points close together near 0.8 QALYs, usual care low at about 180 dollars and the programme high at about 430. Two gentle dashed lines run to them from the origin. A short, much steeper solid line joins the two points." loading="lazy">
<figcaption>Figure 1: Mean cost against mean QALYs in the first year. Dashed: the two ratios on the napkin, each measured from nothing. Solid: the step from usual care to the programme. Simulated data, invented unit costs.</figcaption>
</figure>

In <a href="#fig-napkin" class="quarto-xref">Figure 1</a> the dashed lines rise gently and the solid one steeply. The napkin
described the dashed lines. The decision is about the solid one.

{{% lectures/code %}}

``` r
trial <- read.csv("../../data/trial.csv", na.strings = "",
  colClasses = c(eq_0 = "character", eq_6 = "character",
                 eq_12 = "character")) # simulated
values <- read.csv("../../data/eq5d.csv")
utility <- function(answers) {
  loss <- sapply(1:5, function(d) {
    level <- as.integer(substr(answers, d, d))
    values$loss[5 * (d - 1) + level]
  })
  1 - rowSums(loss)
}
trial$u_0 <- utility(trial$eq_0)
trial$u_6 <- utility(trial$eq_6)
trial$u_12 <- utility(trial$eq_12)
# from death on, the utility is 0
trial$u_6[trial$died == 1 & trial$death_month < 6] <- 0
trial$u_12[trial$died == 1 & trial$death_month < 12] <- 0
trial$qaly <- with(trial, (u_0 + 2 * u_6 + u_12) / 4)
trial$cost <- with(trial, 4 * sessions + 15 * visits + 60 * nights)
```

``` r
trial$arm <- factor(trial$arm, c("usual", "programme"))
fit <- lm(qaly ~ arm + u_0, data = trial)
start <- mean(trial$u_0[!is.na(trial$qaly)])
arms <- data.frame(arm = factor(levels(trial$arm),
                                levels(trial$arm)))
arms$cost <- as.vector(tapply(trial$cost, trial$arm, mean,
                              na.rm = TRUE))
arms$qaly <- unname(predict(fit,
  data.frame(arm = arms$arm, u_0 = start)))
data.frame(arm = arms$arm, cost = round(arms$cost),
           qaly = round(arms$qaly, 3),
           cost_per_qaly = round(arms$cost / arms$qaly))
```

            arm cost  qaly cost_per_qaly
    1     usual  177 0.781           227
    2 programme  430 0.831           517

``` r
library(ggplot2)
ggplot(arms, aes(qaly, cost)) +
  geom_segment(aes(x = 0, y = 0, xend = qaly, yend = cost),
               linetype = "dashed", colour = "grey55") +
  geom_line(linewidth = 1.2) +
  geom_point(aes(colour = arm, shape = arm), size = 3.5) +
  annotate("text", x = c(0.77, 0.80), y = c(465, 150),
           hjust = c(1, 0),
           label = c("programme", "usual care")) +
  annotate("text", x = 0.84, y = 290, hjust = 0,
           label = "the step\nwe can buy") +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 500)) +
  labs(x = "QALYs per patient",
       y = "Cost per patient (US$, 2022)") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## Divide the difference by the difference

So we take what the programme costs *more* and divide it by what it gives *more*.
This is the **incremental cost-effectiveness ratio**, or ICER. Incremental only
means extra. With \(C\) for mean cost, \(E\) for mean effect, 1 for the new
choice and 0 for what we would do otherwise:

$$\text{ICER} = \frac{C_1 - C_0}{E_1 - E_0} = \frac{\Delta C}{\Delta E}$$

The programme costs US\$ 252.50 more per patient and adds
0.050 QALYs, about
18 days in full health. That makes **about US\$
5,050 per QALY**. It is
about 10 times
the programme's number on the napkin.

Two things hide in that line. The first is the fair start. Comparing the raw means
would give a gain of only
0.037,
and a ratio of about US\$
6,800.
The second is that answers are missing. Costs are known
for all but 50 of the 302 patients, and QALYs
for all but 65. We use what we have, for now.

Neither difference is exact. These are their 95% confidence intervals, the ranges
of true values that fit reasonably well with the data:

The gain could plausibly be anything from
0.017 to 0.083 QALYs.
The top is about 5 times the bottom. Keep
that in mind.

{{% lectures/code %}}

``` r
extra_cost <- diff(arms$cost)
extra_qaly <- diff(arms$qaly)
data.frame(extra_cost, extra_qaly = round(extra_qaly, 3),
           icer = round(extra_cost / extra_qaly))
```

      extra_cost extra_qaly icer
    1    252.501       0.05 5053

``` r
gain_range <- confint(fit)["armprogramme", ]
gain_range
```

         2.5 %     97.5 % 
    0.01680987 0.08312252 

``` r
paid <- split(trial$cost, trial$arm)
t.test(paid$programme, paid$usual)$conf.int
```

    [1] 147.9703 357.0317
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}

## Four corners

A picture helps before a rule does. Put the extra health across and the extra
cost up, with what we do now at the centre. This is the **cost-effectiveness
plane**, and every new option lands in one of four corners.

<figure id="fig-plane">
<img src="figures/fig-plane-1.svg" alt="A square divided into four quadrants. Top right: more health, more money, a question of price. Top left: less health, more money, reject. Bottom right: more health, less money, accept. Bottom left: less health, less money, a question of price. A diagonal line through the centre has the area below it shaded. Our point lies in the top right quadrant, just above the line." loading="lazy">
<figcaption>Figure 2: The cost-effectiveness plane. The point is the programme against usual care in the first year. The line is a price of US$ 4,731 per QALY, explained below; the shaded side of it is good value at that price. Simulated data, invented unit costs.</figcaption>
</figure>

Two corners need no arithmetic. More health for less money is an easy yes, and we
say that the new option **dominates** the old one. Less health for more money is
an easy no: the new option is **dominated**. In the other two corners health is
traded against money, and somebody has to say at what price. Our programme is top
right, like many new things in medicine.

The corners matter, because the ratio forgets which one it came from. Here are two
invented options, each compared with usual care.

The same ratio twice, -10,000. A charges more and does harm. B saves money
and does good. A negative ICER therefore says nothing at all, and it should not be
reported as a number. Say which corner the option is in.

A positive ratio can mislead too. Bottom left, an option that saves money and
loses health also has a positive ICER. There the ratio is money *saved* for each
QALY *given up*, so a large one is good news. The rule runs backwards.

{{% lectures/code %}}

``` r
price <- 4731 # one GDP per person, computed further down
corner <- data.frame(
  x = c(0.004, -0.098, 0.098, -0.004),
  y = c(525, 525, -525, -525), side = c(0, 0, 1, 1),
  text = c("more health, more money:\nis it worth the price?",
           "less health, more money:\nno (dominated)",
           "more health, less money:\nyes (dominant)",
           "less health, less money:\nis the saving enough?"))
ggplot() +
  annotate("polygon", x = c(-0.1, 0.1, 0.1, -0.1),
           y = c(-0.1 * price, 0.1 * price, -590, -590),
           fill = "#0f7981", alpha = 0.1) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 0) +
  geom_abline(slope = price, linetype = "dashed") +
  geom_text(data = corner, aes(x, y, label = text, hjust = side),
            size = 3.6, lineheight = 0.95) +
  annotate("point", x = extra_qaly, y = extra_cost, size = 4,
           colour = "#8a4b00") +
  annotate("text", x = extra_qaly - 0.004, y = extra_cost + 20,
           label = "our trial", hjust = 1, vjust = 0) +
  coord_cartesian(xlim = c(-0.1, 0.1), ylim = c(-590, 590),
                  expand = FALSE) +
  labs(x = "Extra QALYs per patient",
       y = "Extra cost per patient (US$, 2022)")
```

``` r
two <- data.frame(option = c("A", "B"),
                  cost = c(500, -500), qaly = c(-0.05, 0.05))
two$icer <- two$cost / two$qaly
two
```

      option cost  qaly   icer
    1      A  500 -0.05 -10000
    2      B -500  0.05 -10000

{{% /lectures/code %}}

## What counts as a gain?

We measured health in QALYs. That is one choice out of four, and the choice names
the analysis.

<div class="table-scroll">

| Analysis | Health is counted as | An example of its answer |
|:-----------------------|:-----------------------|:-----------------------|
| Cost-minimisation (CMA) | the same in both, so left out | The hall is cheaper than the clinic for the same sessions |
| Cost-effectiveness (CEA) | one natural unit | Dollars per heart attack avoided |
| Cost-utility (CUA) | QALYs | Dollars per QALY, as here |
| Cost-benefit (CBA) | money | The gain is worth more, or less, than it costs |

</div>

Use **cost-effectiveness analysis** when one outcome is what matters, and the
options differ only in how much of it they give. It cannot say whether a heart
attack avoided is a better buy than a year without depression. **Cost-utility
analysis** can, because the QALY covers length and quality of life in one unit.
Many people, and many papers, call both of them cost-effectiveness. **Cost-benefit
analysis** puts a money value on the health itself, for instance by asking what
people would pay for it. That allows a comparison with a road or a school. It also
asks us to price a life, and what people say they would pay depends on what they
have.

**Cost-minimisation** is tempting, because it is easy: take the cheaper one. But
it is right only if the options are known to do equally well. A trial that finds
no significant difference has not shown that. Briggs and O'Brien announced the
"(near) death" of this method: the cases where it is appropriate are rare, and
effects and costs should be estimated together, with their uncertainty.[^2]

## Six ways to rehabilitate a heart

"You compare the programme with usual care," says the director. "I have been
offered other things." There are leaflets with a home plan, calls from a coach,
groups in a community hall, an app, and one-to-one supervision.

Here is such a choice. **Every number in it is invented**, for one patient and one
year, in US dollars of 2022.

The napkin method would rank them by the last column and keep usual care, which
has the lowest average, whatever a QALY is worth to us. We have seen why. With
several options the step is from each one to the next, and three moves find the
steps worth looking at.

First, sort by cost. Second, throw out every option that is **dominated**. The app
costs more than the group and gives less health, so nobody should buy it. Third,
work out the ICER of each remaining option against the one before it.

Read the last column downwards. Going from the leaflet to the phone coach costs
US\$ 15,000 per extra QALY. Going on from there
to the group costs only US\$ 2,727. If you were
willing to pay the first price, you would be delighted to pay the second, and jump
straight over the phone coach.

The phone coach is **extendedly dominated**: a mix of its two neighbours does
better. Suppose we give some patients the group and the others the leaflet.

With 27 in 100 in a group and the rest with a leaflet, the
average patient gets exactly the phone coach's health, for US\$
248 instead of US\$ 320. A clinic may refuse to
treat equal patients unequally, and that is a fair objection. It is an objection
of fairness, though, and arithmetic cannot raise it.

Now drop the phone coach and compute again, because its neighbours have changed.
This function repeats the moves until the ratios only rise.

What is left is the **efficiency frontier**: the options that are the best buy at
some price of a QALY.

<figure id="fig-frontier">
<img src="figures/fig-frontier-1.svg" alt="Cost against QALYs for six options. A rising line joins usual care, leaflet, group and one to one, growing steeper at each step: 2,000, 6,000 and 22,000 dollars per QALY. The phone coach lies above the line, extendedly dominated. The app lies above and to the left of the group, dominated." loading="lazy">
<figcaption>Figure 3: Six invented ways to deliver rehabilitation. The line is the efficiency frontier, and the figure on each step is its ICER in US$ per QALY.</figcaption>
</figure>

Read <a href="#fig-frontier" class="quarto-xref">Figure 3</a> as a price list. The first extra health is cheap. Each step
further up is dearer: the leaflet, then the group, then one to one. Which step is
the last one worth taking depends, once more, on the price of a QALY. The stepwise
method is in any textbook of the field.[^3]

{{% lectures/code %}}

``` r
rehab <- data.frame(
  option = c("Usual care", "Leaflet", "Phone coach", "Group",
             "App", "One to one"),
  cost = c(180, 200, 320, 380, 450, 600),
  qaly = c(0.790, 0.800, 0.808, 0.830, 0.818, 0.840)) # invented
transform(rehab, average = round(cost / qaly))
```

           option cost  qaly average
    1  Usual care  180 0.790     228
    2     Leaflet  200 0.800     250
    3 Phone coach  320 0.808     396
    4       Group  380 0.830     458
    5         App  450 0.818     550
    6  One to one  600 0.840     714

``` r
left <- subset(rehab, option != "App") # dominated by Group
left$icer <- c(NA, round(diff(left$cost) / diff(left$qaly)))
left
```

           option cost  qaly  icer
    1  Usual care  180 0.790    NA
    2     Leaflet  200 0.800  2000
    3 Phone coach  320 0.808 15000
    4       Group  380 0.830  2727
    6  One to one  600 0.840 22000

``` r
share <- (0.808 - 0.800) / (0.830 - 0.800)
c(share_in_group = share,
  cost = 200 + share * (380 - 200))
```

    share_in_group           cost 
         0.2666667    248.0000000 

``` r
frontier <- function(d) {
  d <- d[order(d$cost, -d$qaly), ]
  # dominated: a cheaper option gives at least as much health
  best <- c(-Inf, head(cummax(d$qaly), -1))
  d <- d[d$qaly > best, ]
  repeat {
    icer <- diff(d$cost) / diff(d$qaly)
    skip <- which(diff(icer) < 0) # the next step is cheaper
    if (length(skip) == 0) break
    d <- d[-(skip[1] + 1), ]
  }
  d$icer <- c(NA, round(diff(d$cost) / diff(d$qaly)))
  d
}
efficient <- frontier(rehab)
efficient
```

          option cost qaly  icer
    1 Usual care  180 0.79    NA
    2    Leaflet  200 0.80  2000
    4      Group  380 0.83  6000
    6 One to one  600 0.84 22000

``` r
rehab$on <- rehab$option %in% efficient$option
rehab$label <- rehab$option
rehab$label[3] <- "Phone coach\n(extendedly dominated)"
rehab$label[5] <- "App (dominated)"
# where each name sits beside its point
rehab$x <- rehab$qaly + c(0, 0.0012, -0.0012, 0.0012, -0.0012, 0)
rehab$y <- rehab$cost + c(-30, -22, 28, -20, 14, 30)
ggplot(rehab, aes(qaly, cost)) +
  geom_line(data = efficient, linewidth = 1, colour = "#0f7981") +
  geom_point(aes(colour = on, shape = on), size = 3.5) +
  geom_text(aes(x, y, label = label), size = 3.6,
            hjust = c(0.3, 0, 1, 0, 1, 1), lineheight = 0.95) +
  annotate("text", x = c(0.7945, 0.8185, 0.8352),
           y = c(218, 290, 520), hjust = c(1, 0, 1),
           colour = "#0f7981",
           label = format(efficient$icer[-1], big.mark = ",",
                          trim = TRUE)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(17, 16)) +
  coord_cartesian(xlim = c(0.782, 0.846), ylim = c(130, 640)) +
  labs(x = "QALYs per patient",
       y = "Cost per patient (US$, 2022)") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## A rule without division

Ratios have caused us some trouble: corners, order, neighbours. Suppose we simply
say what a QALY is worth, and call that amount <span class="lc-nowrap">\(k\).</span> Then each option's health
can be turned into money, and its cost subtracted. This is its **net monetary
benefit**:

$$\text{NMB} = k \times E - C$$

The option with the largest one wins. There is no division and no neighbour to
find. A common choice for \(k\) is a country's gross domestic product (GDP) per
person. We take Indonesia's for 2022 from the World Bank's figures.[^4]

At US\$ 4,731 a QALY the leaflet comes first. The
group gives more health, but its step costs
US\$ 6,000 per QALY, which is more than
<span class="lc-nowrap">\(k\).</span> The ICERs would have told us the same. They always agree, because for an
option that adds health, "the ICER is below \(k\)" and "the extra net benefit
\(k \, \Delta E - \Delta C\) is above zero" are the same sentence.

Net benefit can also be written in health. The **net health benefit**,
<span class="lc-nowrap">\(E - C / k\),</span> is the health an option gives, minus the health that its money
would have bought elsewhere. Stinnett and Mullahy proposed it mainly because
ratios behave badly when we try to express their uncertainty.[^5] Paulden
argues that we need not report ICERs at all.[^6]

And since \(k\) is disputed, we can let it vary. Each line below is one option's
net benefit, compared with usual care.

<figure id="fig-lines">
<img src="figures/fig-lines-1.svg" alt="Five straight lines rising with the price of a QALY. Usual care is the zero line. The highest is usual care up to 2,000 dollars, then the leaflet up to 6,000, then the group up to 22,000, then one to one. The phone coach and the app are never highest." loading="lazy">
<figcaption>Figure 4: Net monetary benefit of each invented option, minus that of usual care, at prices of a QALY from 0 to 30,000 US$. The highest line wins and the wide pale band follows it. Dotted: the price at which the winner changes.</figcaption>
</figure>

The winner in <a href="#fig-lines" class="quarto-xref">Figure 4</a> changes exactly at the ICERs of the frontier. The two
options off the frontier, dashed, are never on top, at any price.

{{% lectures/code %}}

``` r
spending <- read.csv("../../data/spending.csv")
gdp <- with(spending, gdp_usd[code == "IDN" & year == 2022])
net <- transform(rehab[c("option", "cost", "qaly")],
                 nmb = round(gdp * qaly - cost))
net[order(-net$nmb), ]
```

           option cost  qaly  nmb
    2     Leaflet  200 0.800 3585
    1  Usual care  180 0.790 3557
    4       Group  380 0.830 3547
    3 Phone coach  320 0.808 3503
    5         App  450 0.818 3420
    6  One to one  600 0.840 3374

``` r
k <- seq(0, 30000, 500)
lines <- do.call(rbind, lapply(1:6, function(i) data.frame(
  option = rehab$option[i], on = rehab$on[i], k = k,
  gain = k * (rehab$qaly[i] - rehab$qaly[1]) -
    (rehab$cost[i] - rehab$cost[1]))))
top <- aggregate(gain ~ k, data = lines, FUN = max)
ends <- subset(lines, k == 30000)
ends$y <- ends$gain + c(0, 0, 0, -30, 0, 45)
ggplot(lines, aes(k, gain)) +
  geom_line(data = top, linewidth = 5, colour = "#0f7981",
            alpha = 0.2) +
  geom_vline(xintercept = efficient$icer[-1],
             linetype = "dotted") +
  annotate("text", x = efficient$icer[-1] + 300, y = 1150,
           hjust = 0, size = 3.4,
           label = format(efficient$icer[-1], big.mark = ",",
                          trim = TRUE)) +
  geom_line(aes(group = option, linetype = on, colour = on),
            linewidth = 0.9) +
  geom_text(data = ends, aes(y = y, label = option), hjust = 0,
            nudge_x = 500, size = 3.6) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("42", "solid")) +
  scale_x_continuous(breaks = c(0, 10000, 20000, 30000),
    labels = c("0", "10,000", "20,000", "30,000")) +
  coord_cartesian(xlim = c(0, 37000)) +
  labs(x = "Price of a QALY, k (US$, 2022)",
       y = "Net benefit over usual care (US$)") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## How much may a QALY cost?

The price \(k\) is called the **threshold**. It can mean what people would be
willing to pay for a QALY. For somebody with a fixed budget it means something
harder: what is [given up](/lectures/health-econ/scarcity/). Money spent on our
programme is not spent on other care, and that care would have produced health.

No law of nature gives the number. A much used rule counts in multiples of GDP
per person. It grew from the work of a commission on health and the economy that
reported to the World Health Organization (WHO) in 2001. In 2005 authors writing
for a WHO project called an intervention very cost-effective if it averted a DALY
for less than one GDP per person, and cost-effective below three. A DALY, or disability-adjusted
life-year, is a year of healthy life lost, a cousin of the QALY.

The rule is also current practice. The Indonesian guideline of 2022, cited above,
calls an ICER of up to one GDP per person very cost-effective, and one between one
and three times GDP cost-effective. A threshold worked out for Indonesia may be used once there is
one.

Authors from WHO have since warned that a fixed threshold should never be the only
basis for a decision, least of all the common three times GDP. Such a number, they
note, also says nothing about
[whether we can afford](/lectures/health-econ/budget/) the programme.[^7]

Woods and colleagues tried to estimate what is actually given up. They started
from an estimate for the English health service and carried it to other countries
by assumptions about income. For Indonesia they got 14% to 51% of GDP per person,
which was US\$ 472 to 1,786 at the prices of 2013.[^8] They say that their
figures rest on limited data and strong assumptions.

We apply all of these to 2022, and ask three things of each. What is the threshold
in dollars? What is the programme's net benefit per patient? And how many QALYs
would its extra cost have bought elsewhere?

The programme adds 0.050 QALYs. At the lowest threshold
the same money would have bought 0.38
QALYs elsewhere, several times as much. At 51% of GDP it still buys more
elsewhere. At one GDP per person the programme loses narrowly, by US\$
16 a patient. It passes
only at three times GDP,
US\$ 14,192. In the words of the
Indonesian guideline, our result is cost-effective, though not very, because it
lies between one and three times GDP.

<figure id="fig-thresholds">
<img src="figures/fig-thresholds-1.svg" alt="Four lines of different steepness from the origin, for 662, 2,413, 4,731 and 14,192 dollars per QALY. The point at 0.05 QALYs and 253 dollars lies above the three flatter lines, only just above the 4,731 line, and well below the 14,192 line. A wide horizontal bar runs from 0.017 to 0.083 QALYs, and a shorter vertical one from about 150 to 360 dollars." loading="lazy">
<figcaption>Figure 5: Our first-year result against four thresholds, in US$ of 2022 per QALY. A point below a line is good value at that threshold. The bars are 95% confidence intervals, each difference on its own. Simulated data, invented unit costs.</figcaption>
</figure>

So the answer to "is it worth it?" is "at which threshold?" A sentence that calls
something cost-effective without naming one has left out the part that somebody
had to choose.

Look at the horizontal bar in <a href="#fig-thresholds" class="quarto-xref">Figure 5</a> too. Were the true gain at the lower
end of its interval, the same extra cost would mean about US\$
15,000 per QALY, above three times GDP.
At the upper end it would mean about US\$
3,000, below one. This rough look moves
only the health. The costs are uncertain as well, and the two may move together.

{{% lectures/code %}}

``` r
k <- c(woods_low = 0.14, woods_high = 0.51,
       one_gdp = 1, three_gdp = 3) * gdp
data.frame(threshold = round(k),
           net_benefit = round(k * extra_qaly - extra_cost),
           qaly_given_up = round(extra_cost / k, 3))
```

               threshold net_benefit qaly_given_up
    woods_low        662        -219         0.381
    woods_high      2413        -132         0.105
    one_gdp         4731         -16         0.053
    three_gdp      14192         457         0.018

``` r
money <- function(x) format(round(x), big.mark = ",")
ends <- data.frame(k = k, x = pmin(0.105, 540 / k))
ends$y <- ends$k * ends$x
ends$label <- paste(money(k), c("(14% of GDP)", "(51% of GDP)",
                    "(1 x GDP)", "(3 x GDP)"))
cost_range <- t.test(paid$programme, paid$usual)$conf.int
ggplot(ends) +
  geom_segment(aes(x = 0, y = 0, xend = x, yend = y),
               colour = "grey45") +
  geom_text(aes(x, y + 8, label = label), size = 3.6,
            hjust = c(1, 1, 1, 0), vjust = 0) +
  annotate("segment", x = gain_range[1], xend = gain_range[2],
           y = extra_cost, colour = "#8a4b00", linewidth = 1) +
  annotate("segment", x = extra_qaly, y = cost_range[1],
           yend = cost_range[2], colour = "#8a4b00",
           linewidth = 1) +
  annotate("point", x = extra_qaly, y = extra_cost, size = 4,
           colour = "#8a4b00") +
  coord_cartesian(xlim = c(0, 0.108), ylim = c(0, 580),
                  expand = FALSE) +
  labs(x = "Extra QALYs per patient",
       y = "Extra cost per patient (US$, 2022)")
```

{{% /lectures/code %}}

## What we can say

In this simulated trial, over one year, and counting what the payer of care pays
at invented prices, the programme costs US\$ 252.50 more
per patient than usual care and adds about 0.050 QALYs:
about US\$ 5,050 per QALY. At 14% or 51%
of GDP per person that is poor value. At one GDP it falls just short. At three it
is good value, if we take the estimate at its word. By Indonesia's current rule it
would pass, and by the estimates of what is given up it would not.

We cannot say that exercise works, because nobody was treated. We have counted one
year, and the patients will live longer than that. We cannot say whether the
clinic can pay for everybody. And one more thing is open.

The director folds the napkin and puts it away. "So it is US\$
5,050 a QALY, from one trial of
302 people, with gaps in it. How sure are you?"

That is the question of
[The Trial with a Price Tag](/lectures/health-econ/trial/).

[^1]: Suryawati, S., Nadjib, M., Hidayat, B., et al. (2022).
    [*Pedoman Umum Penilaian Teknologi Kesehatan di Indonesia*](https://repository.badankebijakan.kemkes.go.id/id/eprint/5670/1/PEDOMAN%20UMUM%20PENILAIAN%20TEKNOLOGI%20KESEHATAN%20DI%20INDONESIA.pdf).
    Komite Penilaian Teknologi Kesehatan. Jakarta: Badan Kebijakan Pembangunan
    Kesehatan. In Indonesian; perspective in section 5.2, threshold in 5.12.

[^2]: Briggs, A. H., & O'Brien, B. J. (2001). The death of cost-minimization
    analysis? *Health Economics*, 10(2), 179--184.
    <https://doi.org/10.1002/hec.584>

[^3]: Further reading: Drummond, M. F., Sculpher, M. J., Claxton, K.,
    Stoddart, G. L., & Torrance, G. W. (2015). *Methods for the Economic Evaluation
    of Health Care Programmes* (4th ed.). Oxford University Press.

[^4]: World Bank, World Development Indicators,
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). Our extract is
    [spending.csv](/lectures/data/spending.csv).

[^5]: Stinnett, A. A., & Mullahy, J. (1998). Net health benefits: a new
    framework for the analysis of uncertainty in cost-effectiveness analysis.
    *Medical Decision Making*, 18(2 Suppl), S68--S80.
    <https://doi.org/10.1177/0272989X98018002S09>

[^6]: Paulden, M. (2020). Calculating and interpreting ICERs and net benefit.
    *PharmacoEconomics*, 38(8), 785--807.
    <https://doi.org/10.1007/s40273-020-00914-6>. A correction was published:
    <https://doi.org/10.1007/s40273-020-00950-2>.

[^7]: Bertram, M. Y., Lauer, J. A., De Joncheere, K., Edejer, T.,
    Hutubessy, R., Kieny, M.-P., & Hill, S. R. (2016). Cost--effectiveness
    thresholds: pros and cons. *Bulletin of the World Health Organization*, 94(12),
    925--930. <https://doi.org/10.2471/BLT.15.164418>

[^8]: Woods, B., Revill, P., Sculpher, M., & Claxton, K. (2016). Country-level
    cost-effectiveness thresholds: initial estimates and the need for further
    research. *Value in Health*, 19(8), 929--935.
    <https://doi.org/10.1016/j.jval.2016.02.017>
