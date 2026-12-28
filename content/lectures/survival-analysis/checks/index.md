---
title: What the Residuals Say
description: >-
  A Cox model answers whatever we ask and never says that it is wrong. We look
  at what it leaves unexplained: who it expected to die, whether its ratios hold
  over time, and whether one patient moves the answer.
date: 2021-10-09T00:00:00.000Z
weight: 60
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/checks/
  - /lectures/survival/checks/slide/
params:
  kind: lecture
---


The statistician has struck one patient out of a file of 312 and
fitted the model again. With everybody in, a blood clotting time 10% longer went
with 1.33 times the hazard of dying. Without that one patient
it goes with 1.41.

"Nothing told us," says the doctor. "How would we have known?"

Answering that falls to you, who do the numbers at the [heart
clinic](/lectures/survival-analysis/time-zero/). The file is from a Mayo Clinic
trial of 1974 to 1984, 312 patients with a liver disease called
primary biliary cholangitis, 125 of whom died. On it we have
fitted a **Cox model**, explained in [The Baseline Nobody
Needs](/lectures/survival-analysis/cox/). It gives each patient slips in a hat.
When somebody in the **room**, the people still watched, dies, a patient with
twice the slips is twice as likely to be the one. The slips come from age,
swelling, bilirubin (a pigment that the liver should remove), albumin (a protein
it makes) and clotting time. We stop watching a patient on the day of a new
liver (19 got one).

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
# the 312 patients of the trial; death is the event, and a
# new liver ends the watching, as in the last chapter
liver <- pbc[!is.na(pbc$trt), ]
liver$dead <- as.numeric(liver$status == 2)
# the model of the last chapter
full <- coxph(Surv(time, dead) ~ age + edema + log(bili) +
              log(albumin) + log(protime), data = liver)
round(summary(full)$coefficients[, c(1, 3)], 3)
```

                   coef se(coef)
    age           0.033    0.009
    edema         0.786    0.299
    log(bili)     0.880    0.099
    log(albumin) -3.060    0.724
    log(protime)  3.014    1.024

``` r
c(patients = nrow(liver), died = sum(liver$dead),
  new_liver = sum(liver$status == 1))
```

     patients      died new_liver 
          312       125        19 

``` r
# an imaginary patient: 95 years old, bilirubin 40, no
# swelling, middling albumin and clotting time
doctors <- data.frame(age = 95, bili = 40, edema = 0,
  albumin = median(liver$albumin),
  protime = median(liver$protime))
answer <- summary(survfit(full, newdata = doctors),
                  times = 365.25)
round(100 * c(alive_after_a_year = answer$surv,
              low = answer$lower, high = answer$upper))
```

    alive_after_a_year                low               high 
                    22                  5                 99 

``` r
c(oldest = max(liver$age), highest_bili = max(liver$bili))
```

          oldest highest_bili 
        78.43943     28.00000 

``` r
# one patient left out, and the model fitted again
slow <- which.max(liver$protime) # longest clotting time
less <- update(full, data = liver[-slow, ])
per10 <- function(m) exp(coef(m)[["log(protime)"]] * log(1.1))
round(c(all = per10(full), one_left_out = per10(less)), 2)
```

             all one_left_out 
            1.33         1.41 

{{% /lectures/code %}}

## A good score can hide a bad shape

The doctor's first idea is a score. A common one takes every pair of patients in
which we can tell who died first, and asks whether the model had given that one
more slips. Ours is right in 84 of 100
such pairs.

To see whether that would catch a fault, we spoil the model on purpose. Our
model counts bilirubin in doublings, which gives 1 to 2 mg/dL the same weight as
8 to 16. We put it in as it stands instead, so that 1 to 2 weighs as much as 21
to 22.

The spoiled model is right in 83 of
100. A score for the whole file does not say where a model goes wrong. For that
we go back to the patients, one at a time.

{{% lectures/code %}}

``` r
# the same model with bilirubin as it stands
straight <- update(full, . ~ . - log(bili) + bili)
round(c(doublings = concordance(full)$concordance,
        as_it_stands = concordance(straight)$concordance), 3)
```

       doublings as_it_stands 
           0.844        0.828 

``` r
AIC(full, straight)
```

             df      AIC
    full      5 1090.593
    straight  5 1124.344

{{% /lectures/code %}}

## What was expected of each patient

[Two Curves, One Question](/lectures/survival-analysis/logrank/) set the deaths seen in a
group against the deaths expected. The same can be done for one person.

Picture a meter of danger for the room, like the trip meter of [The Shape of
Danger](/lectures/survival-analysis/hazard/). At each death it climbs by one divided by
the slips in the room. A patient's own reading is the meter times their slips,
taken when they leave. That is the number of deaths the model expected of them
while we watched. What happened is 1 or 0.

Take the six patients of [The Baseline Nobody
Needs](/lectures/survival-analysis/cox/). One with high bilirubin, above 2 mg/dL,
holds 2 slips and one with low 1.

{{% lectures/walkthrough id="1" %}}
Was the model surprised by patients C and D?
<!--slot-->

1.  The meter climbs when A, B and C die. The rooms then hold
    9, 7 and 6 slips.

    1/9 + 1/7 + 1/6 =
    0.42

2.  C has high bilirubin, so 2 slips, and dies at the third death.

    deaths expected = 2 × 0.42 =
    0.84

    seen minus expected = 1 − 0.84 =
    0.16

3.  D, also high, gets a new liver just after. No death was seen.

    deaths expected = 0.84

    seen minus expected = 0 − 0.84 =
    −0.84

{{% lectures/result %}}

C's death was about what was due. D passed through most of one death's worth of
danger and did not die while we watched.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$M = \delta - w \sum_{t_j \le T} \frac{1}{S_j}$$

\(\delta\) is 1 for a death seen and 0 otherwise, \(w\) the patient's slips,
\(T\) the day they left, and \(S_j\) the slips in the room at the death on day
<span class="lc-nowrap">\(t_j\).</span>

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Seen minus expected, for one patient, is called a **martingale
residual**.[^1] A **residual** is what a model leaves unexplained, as in
[The Country That Bends the Line](/lectures/statistics/diagnostics/). Above zero,
the patient died sooner than expected. Below zero, they lasted. The six were due
4 deaths between them and had 4.

With all five measurements, look at the two ends. A patient of
37 with fairly good values died after
7 months, when the model had expected
0.002 of a death. Nobody can end above 1, since we die
once. Below there is no floor. A patient of 57 with lasting
swelling was alive after 3.6 years, having been due
3.5 deaths, for the meter can pass 1.

{{% lectures/deeper %}}
Martingale residuals for all 312, by hand
<!--slot-->

With several measurements a patient's slips are <span class="lc-nowrap">\(e^{\beta^\top x}\),</span> and the
meter is Breslow's estimate of the cumulative shared hazard:

$$\hat H_0(t) = \sum_{t_j \le t}
  \frac{d_j}{\sum_{k \in R_j} e^{\hat\beta^\top x_k}}$$

$$\hat M_i = \delta_i - \hat H_0(T_i)\, e^{\hat\beta^\top x_i}$$

\(d_j\) die on day <span class="lc-nowrap">\(t_j\),</span> and \(R_j\) is the room then. We build both from sums
and compare with `residuals`. To compare like with like we take Breslow's way
with tied days.

Over the 312 patients the two never differ by more than rounding
error, far less than a millionth. The six agree too, with the ratio held at 2.

Martingale residuals are lopsided. **Deviance residuals** stretch them towards a
more even spread around zero,
\(\operatorname{sign}(M)\sqrt{-2\,[M + \delta \log(\delta - M)]}\), which helps
when hunting single patients. Ours run from
−2.6 to
3.2. With a skewed cloud, draw the
smooth line by `lowess` with `iter = 0`. Its default extra rounds treat the long
tail as outliers and pull the line away from the average, which is the thing we
want to see.

{{% lectures/code %}}

``` r
breslow <- update(full, ties = "breslow")
w <- exp(drop(model.matrix(breslow) %*% coef(breslow)))
days <- sort(unique(liver$time[liver$dead == 1]))
jump <- sapply(days, function(t) {
  sum(liver$dead[liver$time == t]) / sum(w[liver$time >= t])
})
H0 <- sapply(liver$time, function(t) sum(jump[days <= t]))
gap <- max(abs(liver$dead - H0 * w - residuals(breslow)))
# and the six, with the ratio held at 2
two <- coxph(Surv(time, dead) ~ high, data = six,
             ties = "breslow", init = log(2),
             control = coxph.control(iter.max = 0))
rbind(by_hand = six$left, residuals = residuals(two))
```

                     12         3        26          5          6          2
    by_hand   0.7777778 0.7460317 0.1587302 -0.8412698 0.07936508 -0.9206349
    residuals 0.7777778 0.7460317 0.1587302 -0.8412698 0.07936508 -0.9206349

``` r
c(largest_gap_312 = gap, sum = sum(left))
```

    largest_gap_312             sum 
       8.881784e-16    3.676226e-14 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
liver$high <- as.numeric(liver$bili > 2)
# the six of the last chapter, in order of leaving
six <- liver[match(c(12, 3, 26, 5, 6, 2), liver$id), ]
six$who <- LETTERS[1:6]
six$slips <- ifelse(six$high == 1, 2, 1)
# at each death, the meter climbs by 1 / slips in the room
death_time <- six$time[six$dead == 1]
room_slips <- sapply(death_time,
  function(t) sum(six$slips[six$time >= t]))
meter <- sapply(six$time,
  function(t) sum(1 / room_slips[death_time <= t]))
six$expected <- six$slips * meter
six$left <- six$dead - six$expected
print(six[, c("who", "slips", "dead", "expected", "left")],
      digits = 2, row.names = FALSE)
```

     who slips dead expected   left
       A     2    1     0.22  0.778
       B     1    1     0.25  0.746
       C     2    1     0.84  0.159
       D     2    0     0.84 -0.841
       E     1    1     0.92  0.079
       F     1    0     0.92 -0.921

``` r
left <- residuals(full) # seen minus expected, five measurements
due <- liver$dead - left
ends <- c(which.max(left), which.min(left))
data.frame(liver[ends, c("age", "bili", "edema", "dead")],
           years = round(liver$time[ends] / 365.25, 1),
           due = signif(due[ends], 2))
```

             age bili edema dead years    due
    87  37.27858  1.1     0    1   0.5 0.0024
    293 57.19644  8.5     1    0   3.6 3.5000

{{% lectures/then %}}
Martingale residuals for all 312, by hand
{{% /lectures/then %}}
{{% /lectures/code %}}

## What a healthy model leaves behind

Before judging our leftovers we need to see good ones. They never form an even
cloud around zero, even when all is well.

So we simulate. We keep the 312 patients and their measurements,
and let a computer decide who dies when, by the model's own kind of rule. These
deaths are invented, and for them the model is right by construction.

<figure id="fig-healthy">
<img src="figures/fig-healthy-1.svg" alt="Points of seen minus expected against bilirubin on a scale of doublings. Those who died spread from below zero up to 1, those not seen to die lie below zero, a few far down. A smooth line through all of them stays close to zero from left to right." loading="lazy">
<figcaption>Figure 1: Simulated deaths for 312 real patients’ measurements. The model is right here.</figcaption>
</figure>

<a href="#fig-healthy" class="quarto-xref">Figure 1</a> has two clouds. Those who died reach up towards 1, those not seen to
die sit below 0, and a few trail far down. None of that is a fault. What matters
is the line, the average leftover at each bilirubin. Near zero means that about
as many die as expected. Even here it wanders a little, by luck.

{{% lectures/code %}}

``` r
# a Weibull fit gives a complete rule for who dies when
rule <- survreg(Surv(time, dead) ~ age + edema + log(bili) +
                log(albumin) + log(protime), data = liver)
invent <- function() { # SIMULATED deaths, real measurements
  s <- liver[, c("age", "edema", "bili", "albumin", "protime")]
  death <- rweibull(nrow(s), shape = 1 / rule$scale,
                    scale = exp(predict(rule, type = "lp")))
  stop <- runif(nrow(s), 2.3, 12.5) * 365.25 # watching ends
  s$time <- pmin(death, stop)
  s$dead <- as.numeric(death <= stop)
  s
}
set.seed(60)
fake <- invent()
healthy <- update(full, data = fake)
c(real_deaths = sum(liver$dead), simulated = sum(fake$dead))
```

    real_deaths   simulated 
            125         124 

``` r
# one point a patient, and the average leftover as a line
points_of <- function(d, m, panel) {
  data.frame(bili = d$bili, left = m, panel = panel,
    end = ifelse(d$dead == 1, "Died", "Not seen to die"))
}
line_of <- function(d, m, panel) {
  s <- lowess(log2(d$bili), m, iter = 0)
  data.frame(bili = 2^s$x, left = s$y, panel = panel)
}
leftovers <- function(points, lines) {
  ggplot(points, aes(bili, left)) +
    geom_hline(yintercept = 0, colour = "grey50",
               linetype = "dashed") +
    geom_point(aes(colour = end, shape = end), size = 1.8) +
    geom_line(data = lines, linewidth = 1.2) +
    scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
    scale_shape_manual(values = c(16, 1)) +
    scale_x_continuous(transform = "log2",
                       breaks = c(0.5, 1, 2, 4, 8, 16)) +
    labs(x = "Bilirubin (mg/dL)", y = "Seen minus expected",
         colour = NULL, shape = NULL) +
    theme(legend.position = "top")
}
fake_left <- residuals(healthy)
leftovers(points_of(fake, fake_left, ""),
          line_of(fake, fake_left, ""))
```

{{% /lectures/code %}}

## Counting in doublings holds up

Counting bilirubin in doublings was a choice, and the real patients can be asked
whether it fits them. <a href="#fig-shape" class="quarto-xref">Figure 2</a> asks them, with each model in turn.

<figure id="fig-shape">
<img src="figures/fig-shape-1.svg" alt="Two panels of the real patients' leftovers against bilirubin. In the upper one, bilirubin as it stands, the smooth line is below zero at low values, rises above zero between 2 and 8 and falls below zero again at high values. In the lower one, in doublings, the line stays near zero and dips only at the highest values." loading="lazy">
<figcaption>Figure 2: The real patients. With bilirubin as it stands, the line bends. In doublings it is much flatter.</figcaption>
</figure>

We can also cut the patients into five groups by bilirubin and add up, in each,
the deaths seen and expected.

{{% lectures/table id="tbl-groups" %}}

<div class="table-scroll">

| Bilirubin | Died | Expected, as it stands | Expected, doublings |
|:----------|-----:|-----------------------:|--------------------:|
| Up to 1   |   17 |                     36 |                  20 |
| 1 to 2    |   24 |                     29 |                  28 |
| 2 to 4    |   34 |                     17 |                  23 |
| 4 to 8    |   25 |                     14 |                  24 |
| Over 8    |   25 |                     28 |                  30 |

</div>

<!--slot-->
Table 1: Deaths seen and expected. The straight version misses badly.
{{% /lectures/table %}}
{{% lectures/keynumber %}}
36
<!--slot-->

deaths were expected among the 116 patients with a
bilirubin up to 1 mg/dL, when bilirubin enters as it stands.
17 died.

{{% /lectures/keynumber %}}

In doublings the gaps mostly close. From 2 to 4 mg/dL, 34 died where 23 were
expected, but a more flexible curve does not fit clearly better, so we keep the
doublings. Above 1 mg/dL, then, a step from 1 to 2 tells
about as much as one from 8 to 16.

{{% lectures/deeper %}}
How to find the shape of a measurement
<!--slot-->

To ask what shape a measurement wants, leave it out, fit the rest, and plot the
leftovers against it. <a href="#fig-null" class="quarto-xref">Figure 3</a> does that for bilirubin.

<figure id="fig-null">
<img src="figures/fig-null-1.svg" alt="Leftovers against bilirubin on a scale of doublings, from a model without bilirubin. The smooth line is flat and below zero up to about 1, then climbs steadily to well above zero." loading="lazy">
<figcaption>Figure 3: Leftovers of a model without bilirubin, on a scale of doublings. Above 1 mg/dL the line climbs about evenly.</figcaption>
</figure>

A roughly straight climb on a scale says that the scale is about right. Here the
line is flat below 1 mg/dL, so the doubling rule is rough at the bottom. The
second check is to let the data bend the curve, with a natural spline of three
pieces in place of each straight term, and to see whether the fit gains enough.

If bilirubin's effect were straight in doublings, a bend at least as large as the
one fitted would turn up in about 13 files in 100
(p = 0.13), and AIC, where lower is better, changes by
only −0.2. For age, albumin and clotting
time the splines raise AIC. That is no proof of straightness: 125
deaths cannot see gentle bends. Compare the spoiled model: its AIC is
34 higher than ours.

{{% lectures/code %}}

``` r
without_bili <- update(full, . ~ . - log(bili))
r0 <- residuals(without_bili)
leftovers(points_of(liver, r0, ""), line_of(liver, r0, ""))
```

``` r
library(splines)
bend <- sapply(c("age", "log(bili)", "log(albumin)",
                 "log(protime)"), function(v) {
  f <- update(full, as.formula(
    paste(". ~ . -", v, "+ ns(", v, ", 3)")))
  c(p = anova(full, f)[2, 4], AIC_change = AIC(f) - AIC(full))
})
round(bend, 2)
```

                age log(bili) log(albumin) log(protime)
    p          0.63      0.13         0.84         0.64
    AIC_change 3.07     -0.15         3.65         3.10

``` r
free <- update(full, . ~ . - log(bili) + ns(log(bili), 3))
round(sums(liver$dead - residuals(free)), 1)
```

      (0,1]   (1,2]   (2,4]   (4,8] (8,Inf] 
       17.7    25.2    27.4    29.0    25.7 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ways <- c("Bilirubin as it stands", "Bilirubin in doublings")
ways <- factor(ways, levels = ways)
bent <- residuals(straight)
leftovers(
  rbind(points_of(liver, bent, ways[1]),
        points_of(liver, left, ways[2])),
  rbind(line_of(liver, bent, ways[1]),
        line_of(liver, left, ways[2]))) +
  facet_wrap(~panel, ncol = 1)
```

``` r
band <- cut(liver$bili, c(0, 1, 2, 4, 8, Inf))
sums <- function(x) c(tapply(x, band, sum))
groups <- cbind(patients = c(table(band)), died = sums(liver$dead),
  as_it_stands = sums(liver$dead - residuals(straight)),
  doublings = sums(due))
round(groups, 1)
```

            patients died as_it_stands doublings
    (0,1]        116   17         36.1      20.2
    (1,2]         71   24         29.4      27.5
    (2,4]         59   34         17.1      23.2
    (4,8]         37   25         14.2      24.3
    (8,Inf]       29   25         28.2      29.8

{{% lectures/then %}}
How to find the shape of a measurement
{{% /lectures/then %}}
{{% /lectures/code %}}

## Is the ratio the same all along?

The model also promises **proportional hazards**: whoever holds twice my slips
today holds twice in year eight. A leftover cannot tell early from late, so at
each death we ask who died, compared with who could have.

{{% lectures/walkthrough id="2" %}}
Was the one who died high more often than the room?
<!--slot-->

Count high as 1 and low as 0. At each death, subtract the average of the room,
weighted by slips, from the value of the one who died.

1.  A dies, high. Of the 9 slips, 6 are on high.

    1 − 6/9 = 0.33

2.  B dies, low. Of 7 slips, 4 are on high.

    0 − 4/7 = −0.57

3.  C dies, high. Of 6 slips, 4 are on high.

    1 − 4/6 = 0.33

4.  E dies, and only low patients are left.

    0 − 0 = 0

{{% lectures/result %}}

The differences add to 0.10, close to zero: a ratio of 2 is
near the best for these six.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$r_j = x_j - \bar{x}_j$$

\(x_j\) belongs to the one who died on day <span class="lc-nowrap">\(t_j\),</span> and \(\bar{x}_j\) is the
average of the room, each person weighted by their slips.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# at each death: the trait of who died, minus the room's
# average, each person counted by their slips
dies <- which(six$dead == 1)
# slips in the room that belong to patients with high bilirubin
high_slips <- sapply(dies, function(i) {
  sum((six$slips * six$high)[six$time >= six$time[i]])
})
room_high <- high_slips / room_slips
differ <- six$high[dies] - room_high
data.frame(who = six$who[dies], high = six$high[dies],
  room = round(room_high, 2), difference = round(differ, 2))
```

      who high room difference
    1   A    1 0.67       0.33
    2   B    0 0.57      -0.57
    3   C    1 0.67       0.33
    4   E    0 0.00       0.00

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Each difference is a **Schoenfeld residual**.[^2] If high bilirubin
mattered more early than late, early ones would lean above zero and late ones
below. Rescaled, each gives a very rough reading of the ratio at that death, and
a smooth line through the readings shows how the ratio moves.[^3]
<a href="#fig-time" class="quarto-xref">Figure 4</a> does it for clotting time, where the drift is clearest.

<figure id="fig-time">
<img src="figures/fig-time-1.svg" alt="Two panels over about 11 years, one dot for each death, widely scattered, with a smooth line and band. In the trial's patients the line starts a little above 2, falls to about 1 by year four and stays near there. In the simulated patients it wanders up and down between about 0.6 and 2, with no steady direction." loading="lazy">
<figcaption>Figure 4: The hazard ratio for a 10% longer clotting time, death by death, in the trial’s patients (top) and in simulated ones whose ratio never changes (bottom). Outside the frame lie 11 and 13 dots.</figcaption>
</figure>

In the trial's patients the line starts high and sinks towards 1, which means no
difference. A slow clot seems to have said much in the first two years and
little later. Luck alone moves the simulated line, which is not flat either.

A test puts a number on the drift, taking the shapes to be right and supposing
that leaving the study says nothing about danger. If the ratio for clotting time
were the same all along, a drift at least this marked would turn up in about
2 studies in 100 (p =
0.02). For swelling the figure is
4 in 100, and for all five together
6 in 100.

We took five looks. In 500 simulated files where no ratio ever changes, at least
one of the five fell below 0.05 in 23 of
100. So ours is a warning worth following up, and no proof. Nor would a large
p-value prove a ratio constant.

The shapes need to be right first, since a wrong one can pose as a changing
ratio. With bilirubin as it stands the same test points sharply at bilirubin
itself (p \< 0.001), and in doublings it
does not (p = 0.22).

{{% lectures/deeper %}}
The test, rebuilt from sums
<!--slot-->

Let the weight of measurement \(j\) drift as <span class="lc-nowrap">\(\beta_j + \gamma_j g(t)\).</span> The
test asks whether <span class="lc-nowrap">\(\gamma_j = 0\).</span> It is a **score test**: it needs only sums at
the fitted model, with each death's Schoenfeld residual \(r\) and the spread
\(V\) of the room around its average.

$$U = \sum_{\text{deaths}} g(t)\, r$$

$$I = \sum_{\text{deaths}}
  \begin{pmatrix} V & gV \\ gV & g^2 V \end{pmatrix}$$

The statistic is <span class="lc-nowrap">\(U^\top I^{-1} U\),</span> with zeros in the first part of \(U\) and
only the tested \(\gamma\) in the second. It is compared with a chi-squared
distribution with one degree of freedom for each <span class="lc-nowrap">\(\gamma\).</span> For <span class="lc-nowrap">\(g\),</span>
`cox.zph` takes by default the share already dead, from the Kaplan-Meier curve
just before each death.

Built from sums, the five statistics and the overall one equal those of
`cox.zph`: 5.35 for clotting time, for instance. Other choices of <span class="lc-nowrap">\(g\),</span> the days themselves or their ranks, give
somewhat different p-values: decide which before looking.

The simulation is the check on the method. With no drift put in, each single
test fell below 0.05 in 4 to
7 files of 100, close to the 5 promised, and
the overall test in 6. The single simulated file
of <a href="#fig-time" class="quarto-xref">Figure 4</a> was itself not spotless: its swelling gave p =
0.01. The fits also find the weights that were
put in: for log bilirubin 0.85,
and on average 0.86 came back.

{{% lectures/code %}}

``` r
X <- model.matrix(breslow)
km <- survfit(Surv(time, dead) ~ 1, data = liver)
before <- findInterval(liver$time, km$time, left.open = TRUE)
g <- 1 - c(1, km$surv)[before + 1]
g <- g - mean(g[liver$dead == 1])
U <- 0; I11 <- 0; I12 <- 0; I22 <- 0; res <- NULL
for (i in which(liver$dead == 1)) {
  room <- liver$time >= liver$time[i]
  share <- w[room] / sum(w[room])
  mid <- colSums(share * X[room, ])
  dev <- sweep(X[room, ], 2, mid)
  V <- crossprod(dev * sqrt(share))
  r <- X[i, ] - mid
  res <- rbind(res, r)
  U <- U + g[i] * r
  I11 <- I11 + V
  I12 <- I12 + g[i] * V
  I22 <- I22 + g[i]^2 * V
}
one <- sapply(1:5, function(j) {
  I <- rbind(cbind(I11, I12[, j]), c(I12[j, ], I22[j, j]))
  u <- c(rep(0, 5), U[j])
  sum(u * solve(I, u))
})
I <- rbind(cbind(I11, I12), cbind(t(I12), I22))
u <- c(rep(0, 5), U)
ours <- c(one, sum(u * solve(I, u)))
theirs <- cox.zph(breslow)$table[, "chisq"]
round(rbind(by_hand = ours, cox.zph = theirs), 3)
```

              age edema log(bili) log(albumin) log(protime) GLOBAL
    by_hand 0.572 4.294      1.51        0.156        5.348 10.547
    cox.zph 0.572 4.294      1.51        0.156        5.348 10.547

``` r
# the residuals themselves
in_order <- res[order(liver$time[liver$dead == 1]), ]
max(abs(in_order - residuals(breslow, "schoenfeld")))
```

    [1] 1.065814e-13

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
real_zph <- cox.zph(full)
fake_zph <- cox.zph(healthy)
real_zph
```

                  chisq df     p
    age           0.571  1 0.450
    edema         4.295  1 0.038
    log(bili)     1.512  1 0.219
    log(albumin)  0.153  1 0.696
    log(protime)  5.352  1 0.021
    GLOBAL       10.551  5 0.061

``` r
# readings that fall outside the frame of the figure
outside <- function(z) {
  ratio <- exp(z$y[, "log(protime)"] * log(1.1))
  sum(ratio < 0.35 | ratio > 12)
}
```

``` r
readings <- function(z, panel) {
  data.frame(years = z$time / 365.25, panel = panel,
    ratio = exp(z$y[, "log(protime)"] * log(1.1)))
}
both <- c("Our patients", "Simulated: never changes")
rd <- rbind(readings(real_zph, both[1]),
            readings(fake_zph, both[2]))
rd$panel <- factor(rd$panel, levels = both)
ggplot(rd, aes(years, ratio)) +
  geom_hline(yintercept = 1, linetype = "dashed",
             colour = "grey50") +
  geom_point(colour = "#0f7981", alpha = 0.6, size = 1.6) +
  geom_smooth(method = "lm", formula = y ~ splines::ns(x, 4),
              colour = "#8a4b00", fill = "#8a4b00",
              alpha = 0.2) +
  facet_wrap(~panel, ncol = 1) +
  scale_y_log10(breaks = c(0.5, 1, 2, 4, 8)) +
  scale_x_continuous(breaks = seq(0, 12, 2)) +
  coord_cartesian(ylim = c(0.35, 12)) +
  labs(x = "Years since joining", y = "Hazard ratio")
```

``` r
# 500 simulated files in which no ratio ever changes
set.seed(1)
flags <- replicate(500, {
  s <- invent()
  f <- update(full, data = s)
  p <- cox.zph(f)$table[, "p"]
  b <- coef(f)
  names(b) <- paste("weight", names(b))
  c(p < 0.05, any_of_five = any(p[1:5] < 0.05), b)
})
round(rowMeans(flags), 3)
```

                    age               edema           log(bili)        log(albumin) 
                  0.060               0.066               0.040               0.044 
           log(protime)              GLOBAL         any_of_five          weight age 
                  0.038               0.060               0.226               0.033 
           weight edema    weight log(bili) weight log(albumin) weight log(protime) 
                  0.907               0.861              -3.071               3.345 

{{% lectures/then %}}
The test, rebuilt from sums
{{% /lectures/then %}}
{{% /lectures/code %}}

## One patient alone

The statistician found that patient by striking out each in turn, in
312 new fits.

<figure id="fig-leave">
<img src="figures/fig-leave-1.svg" alt="Two panels of 312 dots each, lying almost on one level line. For ten years of age the ratio is 1.39, and one dot stands alone at 1.50. For 10% longer to clot it is 1.33, and one dot stands alone at 1.41." loading="lazy">
<figcaption>Figure 5: Each dot is the answer with one of the 312 patients left out. The dashed line is the answer with all of them.</figcaption>
</figure>

Almost anybody can leave without a trace. How far the answer moves when one does
is that patient's **influence**, and <a href="#fig-leave" class="quarto-xref">Figure 5</a> shows two with much of it.

One is aged 78, the oldest in the file, and alive after
4.8 years. Without them, ten more years of age
go with 1.50 times the hazard instead of
1.39.

The other is the patient the statistician struck out. Their blood took
17.1 seconds to clot, the longest of all, a sign of
danger. Yet their bilirubin was low and they were alive after
9.3 years.

Influence is not guilt. First [ask whether it is a
mistake](/lectures/statistics/diagnostics/). Here we can.

The same software package holds a second file, of these patients' visits. Its help
page says that some first values differ from the original, and names errors in
clotting time and age found after the first analysis. For this patient it gives 10.7 seconds, and no other first
clotting time differs. With the new value the ratio is
1.41 (95% confidence interval 1.14 to
1.75), as with the patient left out. The
1.33 leaned, it seems, on a wrong entry.

{{% lectures/deeper %}}
The shortcut called dfbeta, and the rest of the record
<!--slot-->

Refitting once for each patient is honest and, today, quick. The shortcut, called
**dfbeta**, estimates each patient's effect from one fit. A patient's **score
residual** is their own Schoenfeld residual, if they died, minus their share of
every death they sat in the room for. Multiplied by the variance of the weights
it approximates the change on leaving them out:

$$\text{dfbeta}_i \approx \hat\beta - \hat\beta_{(i)}$$

\(\hat\beta_{(i)}\) is the weight fitted without patient <span class="lc-nowrap">\(i\).</span> For the six
patients, at the best ratio, the sums by hand give the same six values as
`residuals` does.

For all 312 patients we can set the shortcut against the refit. For
what the oldest patient does to the weight of age, the shortcut says
−0.0059 and the refit −0.0075. For what the
slow clot does to the weight of clotting time, −0.46 and
−0.61. The shortcut finds the right people and understates
how far they reach, here by
22% and
24%. Use it to choose whom to look at,
then refit.

The two files differ in more than clotting time: a bilirubin of
2.0 instead of
14.4 for another patient, and some changes in
swelling.

With every first value of the later file in place of the original, ten more years
of age go with 1.45 times the hazard
instead of 1.39, a doubled bilirubin with
1.92 instead of
1.84, and 10% longer to clot with
1.45 instead of 1.33. The test for swelling
now gives p = 0.006. The broad picture
stands. We keep the original file, as [The Baseline Nobody
Needs](/lectures/survival-analysis/cox/) did, and say so. In a study of our own
we would correct the record and report both.

**How many deaths per measurement.** The file holds more than the five.

Had all 16 been in the running, there would be about
8 deaths for each.

**For a paper.** "We checked the model with martingale residuals (shape of each
measurement), scaled Schoenfeld residuals (proportional hazards) and dfbeta
(influence). One patient's clotting time, entered as
17.1 seconds, is given as
10.7 in a later file; with that value the hazard ratio
for a 10% longer time was 1.41 instead of
1.33."

{{% lectures/code %}}

``` r
best <- coxph(Surv(time, dead) ~ high, data = six,
              ties = "breslow")
w6 <- exp(coef(best))^six$high
in_room <- function(i) six$time >= six$time[i]
S <- sapply(dies, function(i) sum(w6[in_room(i)]))
avg <- sapply(dies, function(i) {
  sum((w6 * six$high)[in_room(i)]) / sum(w6[in_room(i)])
})
score <- sapply(1:6, function(k) {
  x <- six$high[k]
  own <- if (six$dead[k] == 1) x - avg[dies == k] else 0
  sat <- six$time[dies] <= six$time[k]
  own - w6[k] * sum((x - avg[sat]) / S[sat])
})
info <- sum(avg * (1 - avg))
rbind(by_hand = score / info,
      residuals = residuals(best, "dfbeta"))
```

                     12          3         26          5         6         2
    by_hand   0.3515667 -0.6891377 0.01123549 -0.4467771 0.3865563 0.3865563
    residuals 0.3515667 -0.6891377 0.01123549 -0.4467771 0.3865563 0.3865563

``` r
quick <- residuals(full, "dfbeta")
exact <- sweep(-jack, 2, coef(full), "+")
round(rbind(age_quick = quick[old, 1], age_refit = exact[old, 1],
  clot_quick = quick[slow, 5], clot_refit = exact[slow, 5]), 4)
```

                   253
    age_quick  -0.0059
    age_refit  -0.0075
    clot_quick -0.4643
    clot_refit -0.6124

``` r
later <- liver
vars <- c("age", "bili", "albumin", "protime", "edema")
later[, vars] <- first[, vars]
again <- update(full, data = later)
other <- which(abs(first$bili - liver$bili) > 0.01)
step <- c(10, 1, log(2), log(0.9), log(1.1))
round(exp(rbind(original = coef(full),
                later = coef(again)) %*% diag(step)), 2)
```

             [,1] [,2] [,3] [,4] [,5]
    original 1.39 2.19 1.84 1.38 1.33
    later    1.45 1.84 1.92 1.34 1.45

``` r
round(cox.zph(again)$table[, "p"], 3)
```

             age        edema    log(bili) log(albumin) log(protime)       GLOBAL 
           0.427        0.006        0.153        0.532        0.047        0.016 

``` r
measured <- setdiff(names(pbc),
                    c("id", "time", "status", "trt"))
length(measured)
```

    [1] 16

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# refit 312 times, each time without one patient
jack <- t(sapply(seq_len(nrow(liver)), function(i) {
  coef(update(full, data = liver[-i, ]))
}))
per_age <- exp(10 * jack[, "age"])
per_clot <- exp(log(1.1) * jack[, "log(protime)"])
old <- which.max(liver$age)
round(rbind(all = exp(10 * coef(full)[["age"]]),
            without_oldest = per_age[old]), 2)
```

                   [,1]
    all            1.39
    without_oldest 1.50

``` r
what <- c("10 years older", "10% longer to clot")
dots <- data.frame(patient = rep(seq_len(nrow(liver)), 2),
  ratio = c(per_age, per_clot),
  what = factor(rep(what, each = nrow(liver)), what))
all_in <- data.frame(what = factor(what, what),
  ratio = c(exp(10 * coef(full)[["age"]]), per10(full)))
odd <- dots[c(old, nrow(liver) + slow), ]
odd$name <- c("aged 78", "clot 17.1")
ggplot(dots, aes(patient, ratio)) +
  geom_hline(data = all_in, aes(yintercept = ratio),
             linetype = "dashed", colour = "grey50") +
  geom_point(colour = "#0f7981", size = 1.2) +
  geom_point(data = odd, colour = "#8a4b00", size = 3.5,
             shape = 18) +
  geom_text(data = odd, aes(label = name), hjust = 1.15) +
  facet_wrap(~what, ncol = 1, scales = "free_y") +
  labs(x = "Patient left out (number in the file)",
       y = "Hazard ratio")
```

``` r
# the same patients' first visit, from the file of all visits
first <- pbcseq[pbcseq$day == 0, ]
first <- first[match(liver$id, first$id), ]
differs <- abs(first$protime - liver$protime) > 0.01
data.frame(id = liver$id, original = liver$protime,
           later = first$protime)[differs, ]
```

         id original later
    107 107     17.1  10.7

``` r
mended <- liver
mended$protime[slow] <- first$protime[slow]
repaired <- update(full, data = mended)
round(exp(log(1.1) * c(per10 = coef(repaired)[["log(protime)"]],
      confint(repaired)["log(protime)", ])), 2)
```

     per10  2.5 % 97.5 % 
      1.41   1.14   1.75 

{{% lectures/then %}}
The shortcut called dfbeta, and the rest of the record
{{% /lectures/then %}}
{{% /lectures/code %}}

## What each finding calls for

{{% lectures/table %}}
<div class="table-scroll">

| What we see | What we do |
|------------------------------------|------------------------------------|
| Leftovers bend along a measurement | Change its shape, and say how we chose |
| A ratio drifts with time | Let the ratio change over time |
| One patient moves the answer | Check the record, and show both answers |
| Some patients far off | Look for something unmeasured that they share |

</div>
<!--slot-->
What each finding calls for.
{{% /lectures/table %}}

One more check needs no plot. What a survival model can carry is set by its
deaths more than its patients. We have 125 deaths for five
numbers, 25 each. A well-known simulation study found trouble
below about 10.[^4] A later one found that rule too strict in a range of
settings,[^5] and for a model meant to predict, the advice is to work the
number out.[^6] Every measurement that was tried should be counted, and a Mayo
group had chosen these five from a richer file on these very
patients.[^7] [Does It Work in Budapest?](/lectures/statistics/selection/)
shows what such choosing does.

## The model with its faults written beside it

We keep the model, and we write its faults beside it. One clotting time looks
wrong, and the ratios for clotting time and swelling may drift.

No check can speak for the doctor's 95-year-old with a bilirubin of 40. With no
swelling and middling values for the rest, the model puts
22 in 100 such patients alive a year later (95% confidence
interval 5 to 99). Nobody in the file
is older than 78 or has a bilirubin above
28.

{{% lectures/takeaway %}}

One wrong entry moved the clotting ratio from 1.33 to
1.41. A plot can show that a model is wrong, and it
cannot show that a model is right.

{{% /lectures/takeaway %}}

The patients here were treated between 1974 and 1984, and what we write beside
the model describes them. A calm plot says only that we found nothing wrong
where we looked, and it says nothing about a measurement that nobody took.

[^1]: Therneau, T. M., Grambsch, P. M., & Fleming, T. R. (1990).
    Martingale-based residuals for survival models. *Biometrika*, 77(1), 147-160.
    <https://doi.org/10.1093/biomet/77.1.147>

[^2]: Schoenfeld, D. (1982). Partial residuals for the proportional
    hazards regression model. *Biometrika*, 69(1), 239-241.
    <https://doi.org/10.1093/biomet/69.1.239>

[^3]: Grambsch, P. M., & Therneau, T. M. (1994). Proportional hazards
    tests and diagnostics based on weighted residuals. *Biometrika*, 81(3),
    515-526. <https://doi.org/10.1093/biomet/81.3.515>

[^4]: Peduzzi, P., Concato, J., Feinstein, A. R., & Holford, T. R. (1995).
    Importance of events per independent variable in proportional hazards
    regression analysis II. Accuracy and precision of regression estimates.
    *Journal of Clinical Epidemiology*, 48(12), 1503-1510.
    <https://doi.org/10.1016/0895-4356(95)00048-8>

[^5]: Vittinghoff, E., & McCulloch, C. E. (2007). Relaxing the rule of ten
    events per variable in logistic and Cox regression. *American Journal of
    Epidemiology*, 165(6), 710-718. <https://doi.org/10.1093/aje/kwk052>

[^6]: Riley, R. D., et al. (2019). Minimum sample size for developing a
    multivariable prediction model: part II, binary and time-to-event outcomes.
    *Statistics in Medicine*, 38(7), 1276-1296.
    <https://doi.org/10.1002/sim.7992>

[^7]: Dickson, E. R., Grambsch, P. M., Fleming, T. R., Fisher, L. D., &
    Langworthy, A. (1989). Prognosis in primary biliary cirrhosis: model for
    decision making. *Hepatology*, 10(1), 1-7.
    <https://doi.org/10.1002/hep.1840100102>
