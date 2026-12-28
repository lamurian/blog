---
title: The Baseline Nobody Needs
description: >-
  Thirteen people are still being watched, and one of them dies. The Cox model
  says how likely it was to be each of them, and so compares people without
  knowing how danger rises or falls over the years.
date: 2021-10-02T00:00:00.000Z
weight: 50
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/cox/
  - /lectures/survival/cox/slide/
params:
  kind: lecture
---


A hat on the desk between you and the doctor holds thirteen slips of paper, one
for each person still being watched 11.5 years after joining a study. At that
moment one of them died. "Which one was it likely to
be?" asks the doctor, and draws a slip to see.

This is the heart clinic where you look after the numbers and the doctor's
questions [have a *when* in them](/lectures/survival-analysis/time-zero/). Its
folder of 303 heart patients follows nobody, so the hat holds other people's
names.

The **hazard**, the danger of dying at this moment for those still alive, rises
and falls in ways nobody knows in advance. A **Cox model** compares people
without knowing them ([a first one is fitted
here](/lectures/statistics/survival/)).

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
# the 312 patients of the trial; status 2 is death,
# 1 a new liver (we stop watching then), 0 alive at the end
liver <- pbc[!is.na(pbc$trt), ]
liver$dead <- as.numeric(liver$status == 2)
c(patients = nrow(liver), died = sum(liver$dead),
  new_liver = sum(liver$status == 1))
```

     patients      died new_liver 
          312       125        19 

{{% /lectures/code %}}

## Thirteen people, one death

The thirteen come from 312 patients in a Mayo Clinic trial of 1974 to 1984, 125 of
whom died. They had primary biliary cholangitis, then called primary biliary
cirrhosis, in which the body's own defences slowly destroy the small ducts that
carry bile out of the liver. Our clinic treats hearts, but this trial followed
its patients for years.

Chance gave each of them either a drug, D-penicillamine, or a dummy pill. By
July 1986, 19 had also received a new liver, and we stop
watching each of those on the day of the transplant.

The last death in the file came 11.5 years after that
patient joined, when 13 people had been watched that long. They are
the [room](/lectures/survival-analysis/time-zero/), also called the **risk
set**, the people still watched who could die just then. With one slip each, as
in the hat of [Two Curves, One Question](/lectures/survival-analysis/logrank/),
everybody has a chance of 1 in 13.

But the thirteen are not alike. They joined aged
33 to 63, with bilirubin
from 0.6 to 2.1 milligrams per
decilitre. **Bilirubin** is a pigment that a healthy liver passes out into the
bile. When it builds up, the skin turns yellow.[^1]

With several measurements hardly anybody is like anybody else, so a curve for
each kind of person is out. A guessed shape for the danger could bend every
comparison.

{{% lectures/code %}}

``` r
last <- max(liver$time[liver$dead == 1]) # the last death
room <- liver[liver$time >= last, ]
room[, c("id", "time", "dead", "age", "bili", "albumin",
         "protime", "edema")]
```

       id time dead      age bili albumin protime edema
    2   2 4500    0 56.44627  1.1    4.14    10.6   0.0
    19 19 4232    0 49.56057  0.7    3.56    11.0   0.5
    29 29 4509    0 63.87680  0.7    3.78    10.6   0.0
    32 32 4523    0 53.99589  1.8    3.34    10.6   0.0
    40 40 4467    0 46.66940  1.3    3.34    11.0   0.0
    42 42 4453    0 33.69473  2.1    3.54    11.0   0.0
    43 43 4556    0 48.87064  1.1    3.64    10.6   0.0
    48 48 4427    0 49.13621  1.9    3.70    11.0   0.0
    58 58 4459    0 44.56947  0.7    4.08    10.6   0.0
    60 60 4365    0 58.38193  0.9    3.40    10.3   0.0
    61 61 4256    0 43.89870  0.6    3.94    13.0   0.0
    66 66 4191    1 46.45311  1.4    3.70    11.0   0.0
    71 71 4196    0 48.84600  1.2    3.57    11.5   0.0

{{% /lectures/code %}}

## More slips in the hat

Keep the hat, and drop the rule of one slip each. If my danger is twice yours,
put two slips with my name in for every one of yours. The chance that the next
death is mine is then my slips divided by all the slips in the hat.

Take three invented people, A with 1 slip, B with 2 and C with 5. The chance
that a death among them is C's is 5 in 8. Now make the day three times as
dangerous for everybody. The slips become 3, 6 and 15. The chance for C
is 15 in 24, which is 5 in 8 again.

So the danger of the day does not matter to who is likely to die, because it
multiplies everybody's slips and cancels out.

D. R. Cox proposed this in 1972.[^2] A person's hazard is a shared one, of any
shape over time, multiplied by a number of that person's own.
The shared part is the **baseline hazard**, and the model never has to say what
it looks like. One person's number divided by another's is their **hazard
ratio**. The model takes for granted that this ratio stays the same from the
first day to the last, a promise called **proportional hazards**.

{{% lectures/code %}}

``` r
slips <- c(A = 1, B = 2, C = 5) # three invented people
round(rbind(quiet_day = slips / sum(slips),
            bad_day = 3 * slips / sum(3 * slips)), 3)
```

                  A    B     C
    quiet_day 0.125 0.25 0.625
    bad_day   0.125 0.25 0.625

{{% /lectures/code %}}

## Six patients, four deaths

How many slips should a patient hold? The deaths have to tell us. Start with one
trait, bilirubin above 2 mg/dL, which we call high, a cut of ours to keep the
sums small. Somebody with high bilirubin holds some number of slips for each
one of somebody without. That number is the hazard ratio we are after.

<a href="#fig-six" class="quarto-xref">Figure 1</a> shows six patients of the trial, picked by hand.

<figure id="fig-six">
<img src="figures/fig-six-1.svg" alt="Six horizontal lines from year zero, patients A to F. A, C and D have high bilirubin, B, E and F low. A dies at 0.8 years, B at 2.8, C at 4.0, D gets a new liver at 4.1, E dies at 6.9 and F is alive at 12.3. A dashed vertical line marks each of the four deaths." loading="lazy">
<figcaption>Figure 1: Six patients. At each dashed line somebody dies, and the lines that reach it are the room.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
How well does a ratio of 2 explain these deaths?
<!--slot-->

High bilirubin gets 2 slips, low gets 1. At each death, what chance did the hat
give the person who died?

1.  After 0.8 years A dies, high. All six are in the room,
    three high and three low, which makes 9 slips.

    A had 2 / 9

2.  After 2.8 years B dies, low. Two high and three low are
    left, with 7 slips.

    B had 1 / 7

3.  After 4.0 years C dies, high. The room holds C, D, E and
    F, with 6 slips.

    C had 2 / 6

4.  After 6.9 years E dies. D has left with a new liver, so
    only E and F remain, both low.

    E had 1 / 2

5.  Multiply the four, to get the chance of this whole run of deaths.

    2/9 × 1/7 × 2/6 × 1/2 =
    0.0053

{{% lectures/result %}}

With a ratio of 1 the same product is 0.0042, and with 5 it
is 0.0045. Of the three, 2 explains these deaths best.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$L(r) = \prod_{\text{deaths } i} \frac{r_i}{\sum_{j \in R_i} r_j}$$

\(r_i\) is the number of slips of the one who died, and \(R_i\) is the room at
that death. Here \(r_j\) is \(r\) for high bilirubin and 1 for low.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# chance of each death as it happened, for a ratio r
chances <- function(r) {
  c(A = r / (3 * r + 3), B = 1 / (2 * r + 3),
    C = r / (2 * r + 2), E = 1 / 2)
}
tried <- sapply(c(one = 1, two = 2, five = 5), chances)
round(tried, 3)
```

        one   two  five
    A 0.167 0.222 0.278
    B 0.200 0.143 0.077
    C 0.250 0.333 0.417
    E 0.500 0.500 0.500

``` r
product <- apply(tried, 2, prod)
signif(product, 3)
```

        one     two    five 
    0.00417 0.00529 0.00445 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The last death told us nothing: with only one kind in the room, the chance is the
same whatever the ratio.

The product is called the **partial likelihood**.[^3] It uses who was in
the room and who died, in order, and ignores how long the gaps were, which in
large studies often loses very little precision.[^4]

Now let the ratio take every value and keep the one that makes the product
largest. <a href="#fig-try" class="quarto-xref">Figure 2</a> does it for our six and for all 312 patients.

<figure id="fig-try">
<img src="figures/fig-try-1.svg" alt="Two curves over hazard ratios from 0.25 to 32, on a scale of doublings. The curve for six patients is low and broad with its top at 2.3. The curve for all patients is a narrow peak with its top at 6.3." loading="lazy">
<figcaption>Figure 2: How well each ratio explains the deaths, with the best set to 100. Six patients can hardly choose. All 312 can.</figcaption>
</figure>

For the six, the top is at 2.30. Plausible values run from
0.2 to 26 (a 95% confidence interval),
which is to say that six people settle nearly nothing. For all
312, it is at 6.3 (4.3 to
9.2), so high bilirubin went with several times the danger.

{{% lectures/deeper %}}
The partial likelihood in symbols, checked two ways
<!--slot-->

The model is <span class="lc-nowrap">\(h(t \mid x) = h_0(t)\, e^{\beta x}\).</span> The slips of person \(j\)
are <span class="lc-nowrap">\(e^{\beta x_j}\),</span> and the hazard ratio for one step of \(x\) is
<span class="lc-nowrap">\(e^{\beta}\).</span> Given that somebody in the room \(R(t_i)\) dies at <span class="lc-nowrap">\(t_i\),</span> the
chance that it is person \(i\) is

$$\frac{h_0(t_i)\, e^{\beta x_i}}{\sum_{j \in R(t_i)}
  h_0(t_i)\, e^{\beta x_j}}$$

and \(h_0(t_i)\) cancels. Its logarithm, summed over all deaths, is what we
maximise:

$$\ell(\beta) = \sum_i \Big( \beta x_i -
  \ln \sum_{j \in R(t_i)} e^{\beta x_j} \Big)$$

Its slope is the sum over deaths of <span class="lc-nowrap">\(x_i - \bar{x}_i\),</span> the value of the one
who died minus the average in the room, each person weighted by their slips.
The best \(\beta\) is where the slope is zero. For the six it can be solved on
paper: the condition becomes <span class="lc-nowrap">\(r^2 - r - 3 = 0\),</span> so
<span class="lc-nowrap">\(r = (1 + \sqrt{13})/2\).</span>

For a check we maximise \(\ell\) numerically in base R, with `optimize`, and
take the standard error from the curvature at the top. The six patients give
2.3028, as on paper and as `coxph` does, with a standard
error of \(\beta\) of 1.23 both ways. For all
312, `coxph` with Breslow's ties gives
6.2602, against our
6.2602.

**Ties.** When two deaths carry the same day, we do not know which came first.
Breslow's way, used above, gives both the same full room. Efron's way, the
default of `coxph`, takes a part of the two out of the room for the second
death. The "exact" way treats the two as a choice of a pair.

Only 3 days have two deaths, so
the three agree to two figures. Times recorded in months or years tie far more
often, and then Efron's is the better default.

{{% lectures/code %}}

``` r
se <- sqrt(-1 / optimHess(best_six$maximum, log_pl, data = six))
c(on_paper = (1 + sqrt(13)) / 2, optimize = ratio[["six"]],
  coxph = exp(coef(cox_six))[[1]])
```

    on_paper optimize    coxph 
    2.302776 2.302776 2.302776 

``` r
c(by_hand = se[1], coxph = sqrt(vcov(cox_six)[1]))
```

     by_hand    coxph 
    1.229924 1.229924 

``` r
table(table(liver$time[liver$dead == 1])) # deaths on a day
```

      1   2 
    119   3 

``` r
sapply(c(breslow = "breslow", efron = "efron", exact = "exact"),
  function(how) exp(coef(coxph(Surv(time, dead) ~ high,
                               data = liver, ties = how))))
```

    breslow.high   efron.high   exact.high 
        6.260206     6.263158     6.263403 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Stretch or squeeze the time between events, keep their order, and the ratio does
not move.

{{% lectures/deeper %}}
Does it find a ratio we put there? A simulation
<!--slot-->

To test a method we need a truth, so we simulate. These patients are
invented. Half of 200 have a trait that doubles their hazard. The shared hazard
is flat, falling or rising. With a cumulative shared hazard <span class="lc-nowrap">\(H_0(t) = t^k\),</span> a
survival time is <span class="lc-nowrap">\(t = (E / e^{\beta x})^{1/k}\),</span> where \(E\) is drawn from an
exponential distribution.

Over 1,000 invented studies of each kind, the typical ratio is
2.00 with a falling hazard,
2.01 with a flat one and
2.03 with a rising one. The 95% intervals
hold the true 2 in 95 to
96 of 100 studies. The method was never told the
shape.

In the real data the same fact shows without any simulation. Replace every time
by its rank, first, second, third, and nothing changes.

{{% lectures/code %}}

``` r
# SIMULATED patients; the true hazard ratio is 2
one_study <- function(k) {
  x <- rep(0:1, each = 100)
  death <- (rexp(200) / 2^x)^(1 / k)
  end <- runif(200, 0, 3)         # watching stops
  fit <- coxph(Surv(pmin(death, end), death <= end) ~ x)
  ci <- confint(fit)
  c(log_ratio = coef(fit)[[1]],
    covers = ci[1] < log(2) && log(2) < ci[2])
}
set.seed(50)
shapes <- c(falling = 0.5, flat = 1, rising = 3)
sim <- sapply(shapes, function(k) {
  rowMeans(replicate(1000, one_study(k)))
})
rbind(typical_ratio = exp(sim["log_ratio", ]),
      intervals_holding_2 = sim["covers", ])
```

                         falling     flat   rising
    typical_ratio       2.002749 2.007467 2.032617
    intervals_holding_2 0.946000 0.949000 0.964000

``` r
ranked <- coxph(Surv(rank(time), dead) ~ high, data = liver,
                ties = "breslow")
c(days = coef(cox_all)[[1]], ranks = coef(ranked)[[1]])
```

        days    ranks 
    1.834213 1.834213 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
liver$high <- as.numeric(liver$bili > 2)
# six real patients, picked by hand, in order of leaving
six <- liver[match(c(12, 3, 26, 5, 6, 2), liver$id), ]
six$who <- LETTERS[1:6]
six$years <- six$time / 365.25
six[, c("who", "years", "bili", "high", "dead", "status")]
```

       who      years bili high dead status
    12   A  0.8323066  3.6    1    1      2
    3    B  2.7707050  1.4    0    1      2
    26   C  3.9534565  5.2    1    1      2
    5    D  4.1177276  3.4    1    0      1
    6    E  6.8528405  0.8    0    1      2
    2    F 12.3203285  1.1    0    0      0

``` r
ends <- c("Died", "New liver", "Alive")
six$end <- factor(ifelse(six$status == 2, ends[1],
                  ifelse(six$status == 1, ends[2], ends[3])),
                  levels = ends)
six$name <- factor(
  paste0(six$who, ifelse(six$high == 1, ", high", ", low")),
  levels = rev(paste0(six$who,
    ifelse(six$high == 1, ", high", ", low"))))
ggplot(six, aes(y = name, colour = factor(high))) +
  geom_vline(xintercept = six$years[six$dead == 1],
             linetype = "dashed", colour = "grey50") +
  geom_segment(aes(x = 0, xend = years, yend = name),
               linewidth = 1.3) +
  geom_point(aes(years, shape = end), size = 3.5,
             stroke = 1.4) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_shape_manual(values = c(4, 17, 1)) +
  labs(x = "Years watched", y = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
How well does a ratio of 2 explain these deaths?
{{% /lectures/then %}}

``` r
# log of the partial likelihood; b is the log of the ratio
log_pl <- function(b, data) {
  sum(sapply(which(data$dead == 1), function(i) {
    room <- data$time >= data$time[i]
    b * data$high[i] - log(sum(exp(b * data$high[room])))
  }))
}
best_six <- optimize(log_pl, c(-5, 5), data = six,
                     maximum = TRUE, tol = 1e-8)
best_all <- optimize(log_pl, c(-5, 5), data = liver,
                     maximum = TRUE, tol = 1e-8)
ratio <- exp(c(six = best_six$maximum,
               all = best_all$maximum))
ratio
```

         six      all 
    2.302776 6.260206 

``` r
cox_six <- coxph(Surv(time, dead) ~ high, data = six)
cox_all <- coxph(Surv(time, dead) ~ high, data = liver,
                 ties = "breslow")
ends_six <- exp(confint(cox_six))
ends_all <- exp(confint(cox_all))
rbind(six = c(exp(coef(cox_six)), ends_six),
      all = c(exp(coef(cox_all)), ends_all))
```

            high                    
    six 2.302776 0.2066991 25.654570
    all 6.260206 4.2609300  9.197565

``` r
grid <- 2^seq(-2, 5, 0.05)
relative <- function(data, best) {
  100 * exp(sapply(log(grid), log_pl, data = data) - best)
}
curve <- data.frame(ratio = rep(grid, 2),
  value = c(relative(six, best_six$objective),
            relative(liver, best_all$objective)),
  who = rep(c("Six", "All"), each = length(grid)))
ggplot(curve, aes(ratio, value, colour = who)) +
  geom_vline(xintercept = 1, linetype = "dotted") +
  geom_line(aes(linetype = who), linewidth = 0.9) +
  annotate("text", x = 0.55, y = 90, label = "six",
           colour = "#0f7981") +
  annotate("text", x = 16, y = 80,
           label = paste("all", nrow(liver)),
           colour = "#8a4b00") +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("longdash", "solid")) +
  scale_x_continuous(transform = "log2",
                     breaks = c(0.25, 1, 4, 16)) +
  labs(x = "Hazard ratio, high against low",
       y = "Best = 100") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
The partial likelihood in symbols, checked two ways
{{% /lectures/then %}}
{{% lectures/then %}}
Does it find a ratio we put there? A simulation
{{% /lectures/then %}}
{{% /lectures/code %}}

## Five measurements at once

Cutting at 2 makes 2.1 and 20 both just "high". The model can instead give slips
by the number itself. We count bilirubin in doublings, so that the step from 1 to
2 weighs as much as the step from 8 to 16. That shape is our choice, and a
choice like it can be checked against the deaths.

It can also take several measurements at once. A group at the Mayo Clinic built
a model from these very patients on five: age, bilirubin, albumin (a protein in
the blood), the time the blood takes to clot, and swelling from retained fluid.
It predicted survival well in 106 other patients.[^5] We use the same five.

{{% lectures/table id="tbl-ratios" %}}

<div class="table-scroll">

| One step            | Times | 95% interval |
|:--------------------|------:|-------------:|
| Twice the bilirubin |  1.84 | 1.61 to 2.10 |
| 10 years older      |  1.39 | 1.18 to 1.65 |
| 10% less albumin    |  1.38 | 1.19 to 1.60 |
| 10% longer to clot  |  1.33 | 1.10 to 1.61 |
| Lasting swelling    |  2.19 | 1.22 to 3.94 |

</div>

<!--slot-->
Table 1: Danger multiplied by each step, for patients alike in the other four.
{{% /lectures/table %}}

"Lasting swelling" in <a href="#tbl-ratios" class="quarto-xref">Table 1</a> is swelling that stays in spite of water pills,
against none. Swelling that is untreated, or gone with treatment, counts as half
a step.

{{% lectures/keynumber %}}
1.84
<!--slot-->

times the hazard for each doubling of bilirubin, between patients alike in the
other four measurements (95% confidence interval
1.61 to 2.10).

{{% /lectures/keynumber %}}

It is a ratio of dangers at any one moment. It does not say that
1.84 times as many die, nor that death comes
1.84 times sooner.

"So we bring the bilirubin down and they live longer," says the doctor. "Did
anybody bring it down?" asks the statistician. Nobody here had their bilirubin
lowered to see what would follow. A ratio tells who tends to die first and says
nothing about what would save them.

The steps of several measurements multiply, as two people from the doctor's
room show. We call them P and Q.

{{% lectures/walkthrough id="2" %}}
How many slips does P hold for each one of Q's?
<!--slot-->

1.  P joined at 53 and Q at
    44,
    9.4 years apart.

    the age step is 1.37 times

2.  Bilirubin is 1.8 against
    0.7.

    the bilirubin step is 2.30 times

3.  P has less albumin, 3.34 against
    4.08 grams per decilitre.

    the albumin step is 1.84 times

4.  Clotting time is the same and neither has swelling. Multiply.

    1.37 × 2.30 ×
    1.84 = 5.8

{{% lectures/result %}}

P holds about 6 slips for each slip of Q.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\frac{h_P(t)}{h_Q(t)} =
  e^{\beta_1 (x_{P1} - x_{Q1}) + \dots + \beta_5 (x_{P5} - x_{Q5})}$$

\(x_{P1}\) is P's first measurement and \(\beta_1\) its weight. The shared
hazard has cancelled, and so has \(t\) on the right side.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
pair <- room[match(c(32, 58), room$id),
             c("age", "bili", "albumin", "protime", "edema")]
rownames(pair) <- c("P", "Q")
pair
```

           age bili albumin protime edema
    P 53.99589  1.8    3.34    10.6     0
    Q 44.56947  0.7    4.08    10.6     0

``` r
x <- with(pair, cbind(age, edema, log(bili), log(albumin),
                      log(protime)))
factors <- exp(coef(full) * (x[1, ] - x[2, ]))
c(factors, together = prod(factors))
```

             age        edema    log(bili) log(albumin) log(protime)     together 
        1.367765     1.000000     2.296025     1.844801     1.000000     5.793453 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/deeper %}}
The five measurements by hand, strata, and the transplants
<!--slot-->

With five measurements the slips are <span class="lc-nowrap">\(e^{\beta^\top x}\),</span> and `optim` can
climb the same hill in five directions. It finds the coefficients of `coxph`
(with Breslow's ties) to about five decimals; that of log bilirubin is
0.879.

**Strata.** Nor must everybody share one baseline. Each stage of the disease, as
seen in a piece of liver under the microscope, can have its own, with deaths
compared only inside a room of one stage. These rooms are **strata**, and stage
itself then gets no ratio. With them the ratio for doubled bilirubin goes from 1.84 to
1.79, for 10% less albumin
from 1.38 to
1.28, and for lasting
swelling from 2.19 to
2.04. Stage 1 holds only
1 death, so it adds next to nothing.

**Transplants.** We stopped the watch at a new liver. That treats those
transplanted as if they would have gone on like others with the same
measurements. A new liver is not handed out by lot, so this is doubtful: here
those who got one had joined aged
41 on average, those who died aged
53. One check is to count death or
transplant, whichever comes first, as the event.

The ratios for bilirubin, albumin and swelling change little. That for 10 more
years falls from 1.39 to
1.21, and that for clotting time from
1.33 to
1.23. The two events answer
different questions, and neither says what would have happened with no
transplants. Endings that compete with death are taken up in [From Well to Ill to
Dead](/lectures/survival-analysis/multi-state/).

**For a paper.** "Hazard ratios for death were estimated with a Cox model (ties
by Efron's method), censoring patients at liver transplantation. The ratio for a
doubling of serum bilirubin was 1.84 (95%
confidence interval 1.61 to
2.10), adjusted for age, albumin, prothrombin time
and oedema." Report the number of events (125 here), and how
proportional hazards was checked.

{{% lectures/code %}}

``` r
X <- with(liver, cbind(age, edema, log(bili), log(albumin),
                       log(protime)))
X <- scale(X, scale = FALSE) # centred, for the search
minus_pl <- function(b) {
  eta <- drop(X %*% b)
  o <- order(liver$time, decreasing = TRUE)
  in_room <- cumsum(exp(eta[o])) # slips, latest first
  # everybody on the same day shares the same room
  in_room <- ave(in_room, liver$time[o], FUN = max)
  -sum((eta[o] - log(in_room))[liver$dead[o] == 1])
}
fit <- optim(rep(0, 5), minus_pl, method = "BFGS",
             control = list(reltol = 1e-12, maxit = 500))
breslow <- update(full, ties = "breslow")
rbind(by_hand = fit$par, coxph = coef(breslow))
```

                   age     edema log(bili) log(albumin) log(protime)
    by_hand 0.03326589 0.7846860 0.8792076    -3.053269     3.015682
    coxph   0.03326621 0.7846863 0.8792078    -3.053267     3.015679

``` r
table(stage = liver$stage, died = liver$dead)
```

         died
    stage  0  1
        1 15  1
        2 51 16
        3 77 43
        4 44 65

``` r
by_stage <- update(full, . ~ . + strata(stage))
round(exp(cbind(one_baseline = coef(full),
                by_stage = coef(by_stage)) * step), 2)
```

                 one_baseline by_stage
    age                  1.39     1.35
    edema                2.19     2.04
    log(bili)            1.84     1.79
    log(albumin)         1.38     1.28
    log(protime)         1.33     1.34

``` r
either <- coxph(update(formula(full),
  Surv(time, status > 0) ~ .), data = liver)
round(exp(cbind(death = coef(full),
                either = coef(either)) * step), 2)
```

                 death either
    age           1.39   1.21
    edema         2.19   2.12
    log(bili)     1.84   1.83
    log(albumin)  1.38   1.35
    log(protime)  1.33   1.23

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
full <- coxph(Surv(time, dead) ~ age + edema + log(bili) +
              log(albumin) + log(protime), data = liver)
summary(full)$coefficients[, c(1, 3)]
```

                        coef    se(coef)
    age           0.03322341 0.008658492
    edema         0.78585257 0.298968335
    log(bili)     0.88005627 0.098742453
    log(albumin) -3.05992605 0.724037064
    log(protime)  3.01401180 1.023945871

``` r
# one step of each measurement, as a person would say it
step <- c(age = 10, edema = 1, "log(bili)" = log(2),
          "log(albumin)" = log(0.9), "log(protime)" = log(1.1))
ratios <- exp(cbind(coef(full), confint(full)) * step)
ratios <- cbind(ratio = ratios[, 1],
                low = pmin(ratios[, 2], ratios[, 3]),
                high = pmax(ratios[, 2], ratios[, 3]))
round(ratios, 2)
```

                 ratio  low high
    age           1.39 1.18 1.65
    edema         2.19 1.22 3.94
    log(bili)     1.84 1.61 2.10
    log(albumin)  1.38 1.19 1.60
    log(protime)  1.33 1.10 1.61

{{% lectures/then %}}
How many slips does P hold for each one of Q's?
{{% /lectures/then %}}
{{% lectures/then %}}
The five measurements by hand, strata, and the transplants
{{% /lectures/then %}}
{{% /lectures/code %}}

## And the drug?

The doctor, with our new drug in mind, asks what became of the trial's.

On the drug 65 of
158 patients died, and on the dummy pill
60 of 154. The hazard with
the drug was 1.06 times the hazard without
(0.75 to 1.50). Adding the five
measurements gives 0.87 (0.61 to
1.26).

That is no visible difference, though it does not prove there is none, since
the first interval runs from 25% less danger to
50% more. An early report from the trial, on patients
with advanced disease, found no gain in survival either.[^6]

{{% lectures/code %}}

``` r
liver$drug <- as.numeric(liver$trt == 1)
table(drug = liver$drug, died = liver$dead)
```

        died
    drug  0  1
       0 94 60
       1 93 65

``` r
plain <- coxph(Surv(time, dead) ~ drug, data = liver)
with_five <- update(full, . ~ . + drug)
hr <- function(m) {
  exp(c(coef(m)[["drug"]], confint(m)["drug", ]))
}
drug_hr <- rbind(alone = hr(plain), with_five = hr(with_five))
round(drug_hr, 2)
```

                   2.5 % 97.5 %
    alone     1.06  0.75   1.50
    with_five 0.87  0.61   1.26

{{% /lectures/code %}}

## Back to the room

Now give each of the thirteen the slips that the five measurements earn, and
divide by all the slips in the hat.

<figure id="fig-room">
<img src="figures/fig-room-1.svg" alt="Thirteen points, one for each person, labelled with age and bilirubin and ordered by chance. The chances run from 2.5 to 14.7 in 100. The one who died is near the middle, at 7.5. A dashed line marks the equal share of 7.7." loading="lazy">
<figcaption>Figure 3: The chance, out of 100, that the death was each person’s. The dashed line is one slip each.</figcaption>
</figure>

In <a href="#fig-room" class="quarto-xref">Figure 3</a> the chances are far from equal, from 2.5 to
14.7 in 100. The person who did die held
7.5 in 100, almost what one slip each would give. The model had
others in front.

One room proves little. Over all 125 deaths, the one who died was
among the tenth of the room with the most slips 60 times,
where blind picking would manage about one time in ten. This flatters the model,
which learnt from these very deaths ([a fair test comes
later](/lectures/survival-analysis/prediction/)).

{{% lectures/code %}}

``` r
slips_all <- exp(predict(full, type = "lp"))
share <- slips_all[liver$time >= last]
room$chance <- 100 * share / sum(share)
room[order(-room$chance),
     c("age", "bili", "dead", "chance")]
```

            age bili dead    chance
    32 53.99589  1.8    0 14.723687
    48 49.13621  1.9    0 10.740344
    40 46.66940  1.3    0  9.691987
    71 48.84600  1.2    0  9.055517
    42 33.69473  2.1    0  8.039244
    60 58.38193  0.9    0  8.037794
    19 49.56057  0.7    0  7.540580
    66 46.45311  1.4    1  7.509077
    43 48.87064  1.1    0  6.187796
    29 63.87680  0.7    0  6.097506
    2  56.44627  1.1    0  5.367798
    61 43.89870  0.6    0  4.467234
    58 44.56947  0.7    0  2.541436

``` r
top <- max(room$chance)
died <- room$chance[room$dead == 1]
```

``` r
room$label <- paste0("age ", floor(room$age), ", bili ",
                     num(room$bili, 1))
room$label <- make.unique(room$label)
room$fate <- ifelse(room$dead == 1, "Died", "Lived on")
ggplot(room, aes(chance, reorder(label, chance))) +
  geom_vline(xintercept = 100 / nrow(room),
             linetype = "dashed", colour = "grey50") +
  geom_segment(aes(x = 0, xend = chance,
                   yend = reorder(label, chance)),
               colour = "grey75") +
  geom_point(aes(colour = fate, shape = fate), size = 3.5,
             stroke = 1.6) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(4, 16)) +
  labs(x = "Chance in 100", y = NULL, colour = NULL,
       shape = NULL) +
  theme(legend.position = "top")
```

``` r
# for each death: how much of the room held more slips
above <- sapply(which(liver$dead == 1), function(i) {
  room <- liver$time >= liver$time[i]
  mean(slips_all[room] > slips_all[i])
})
c(deaths = length(above), in_top_tenth = sum(above < 0.1))
```

          deaths in_top_tenth 
             125           60 

{{% /lectures/code %}}

## Getting the curve back

"Ratios," says the doctor. "How many are alive after five years?"

For that we need the shared hazard after all, and it can be rebuilt afterwards.
Each death is shared out over all the slips in the room at the time, and the
shares are added up over time. This is the running sum of hazard of [The Shape
of Danger](/lectures/survival-analysis/hazard/), counted in slips instead of
heads, and it gives a curve for any patient.

The doctor is already typing one in, 95 years old with a bilirubin of
40. The model answers at once, with decimals, although nobody in the file is older than
78 or has a bilirubin above
28. It answers whatever you ask it.

The obvious curve to stand for everybody is that of the average patient, aged
50. <a href="#fig-average" class="quarto-xref">Figure 4</a> shows what goes wrong.

<figure id="fig-average">
<img src="figures/fig-average-1.svg" alt="Three survival curves over ten years. The stepped curve of what was observed and the average of the patients' curves nearly coincide, at about 71 percent after five years. The curve of the average patient lies well above them for most of the first eight years, at 79 percent after five years, and ends below them." loading="lazy">
<figcaption>Figure 4: The curve of the average patient is not the average of the curves, and only the second follows what happened. The axis starts at 35.</figcaption>
</figure>

After five years the average patient's curve stands at
79 in 100 alive. In fact 71 in 100 were,
by the Kaplan-Meier estimate. A group holds the very ill, who die early, and the
well, who last. One person with middling measurements is neither, so that curve
starts too high and ends too low.

So give every patient a curve, and then average the
312 curves.[^7] That gives 71 in 100.

{{% lectures/deeper %}}
The baseline rebuilt, and adjusted curves
<!--slot-->

Breslow's estimate of the cumulative shared hazard is

$$\hat H_0(t) = \sum_{t_i \le t}
  \frac{d_i}{\sum_{j \in R(t_i)} e^{\hat\beta x_j}}$$

and a person with measurements \(x\) has the curve
\(\hat S(t \mid x) = \exp\{-\hat H_0(t)\, e^{\hat\beta x}\}\). With
\(\beta = 0\) it is the Nelson-Aalen estimate. For the six patients at the
fitted ratio, the sum by hand is 0.101 after the first death and
0.884 after the fourth, the same as `basehaz` gives.

A curve for one named patient, with its interval and a check of how good it is,
belongs to [What Do We Tell This
Patient?](/lectures/survival-analysis/prediction/).

**Adjusted curves** for two groups follow the same rule. Give everybody the drug
in the model, draw 312 curves and average them. Then give everybody the dummy
pill and do it again. Both averages are over the same people, so they differ
only in the treatment.

At five years the model puts 72 in 100 alive with the
drug and 70 without. The interval of the hazard ratio
above says how little this gap means.

{{% lectures/code %}}

``` r
r <- ratio[["six"]]
in_room <- c(3 * r + 3, 2 * r + 3, 2 * r + 2, 2) # slips
H0 <- cumsum(1 / in_room)
ours <- basehaz(update(cox_six, ties = "breslow"),
                centered = FALSE)
rbind(by_hand = H0,
      basehaz = ours$hazard[ours$time %in%
                              six$time[six$dead == 1]])
```

                 [,1]      [,2]      [,3]      [,4]
    by_hand 0.1009252 0.2324081 0.3837959 0.8837959
    basehaz 0.1009252 0.2324081 0.3837959 0.8837959

``` r
adjusted <- sapply(c(drug = 1, dummy = 0), function(v) {
  people <- liver
  people$drug <- v
  s <- survfit(with_five, newdata = people)
  rowMeans(summary(s, times = 365.25 * c(5, 10))$surv)
})
rownames(adjusted) <- c("5 years", "10 years")
round(100 * adjusted)
```

             drug dummy
    5 years    72    70
    10 years   47    44

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
km <- survfit(Surv(time, dead) ~ 1, data = liver)
typical <- survfit(full) # the patient with average values
each <- survfit(full, newdata = liver) # one curve a patient
when <- 365.25 * c(3, 5, 10)
alive <- rbind(
  observed = summary(km, times = when)$surv,
  mean_of_curves = rowMeans(summary(each, times = when)$surv),
  average_patient = summary(typical, times = when)$surv)
colnames(alive) <- c("3 years", "5 years", "10 years")
round(100 * alive)
```

                    3 years 5 years 10 years
    observed             81      71       44
    mean_of_curves       81      71       45
    average_patient      90      79       40

``` r
years <- seq(0, 10, 0.05)
at <- years * 365.25
names3 <- c("What happened (Kaplan-Meier)",
  paste("Mean of the", nrow(liver), "curves"),
  "Curve of the average patient")
drawn <- data.frame(years = rep(years, 3),
  alive = 100 * c(
    summary(km, times = at)$surv,
    rowMeans(summary(each, times = at)$surv),
    summary(typical, times = at)$surv),
  line = factor(rep(names3, each = length(years)), names3))
ggplot(drawn, aes(years, alive, colour = line)) +
  geom_line(aes(linetype = line, linewidth = line)) +
  scale_linewidth_manual(values = c(2.2, 0.9, 0.9)) +
  scale_colour_manual(
    values = c("grey70", "#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "22", "longdash")) +
  scale_x_continuous(breaks = seq(0, 10, 2)) +
  coord_cartesian(ylim = c(35, 100)) +
  labs(x = "Years since joining", y = "Still alive (%)",
       colour = NULL, linetype = NULL, linewidth = NULL) +
  guides(colour = guide_legend(ncol = 1),
         linetype = guide_legend(ncol = 1),
         linewidth = guide_legend(ncol = 1)) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
The baseline rebuilt, and adjusted curves
{{% /lectures/then %}}
{{% /lectures/code %}}

## The slip the doctor drew

{{% lectures/takeaway %}}

At each death the danger that everybody shares cancels, so no shape of it is
needed. Among these thirteen, even the likeliest to die had only
15 chances in 100.

{{% /lectures/takeaway %}}

Ratios and curves both take for granted that each ratio stays the same over the
years, and that those who leave the room would have gone on like others with the
same measurements, which is doubtful for the 19 with a
new liver.

These patients were seen between 1974 and 1984. Today the first treatment
advised for this disease is ursodeoxycholic acid,[^8] so none of these
numbers is a forecast for anybody who has it now.

[^1]: Morais, M. B., & Machado, M. V. (2022). Benign inheritable disorders
    of bilirubin metabolism manifested by conjugated hyperbilirubinemia: a
    narrative review. *United European Gastroenterology Journal*, 10(7),
    745-753. <https://doi.org/10.1002/ueg2.12279>

[^2]: Cox, D. R. (1972). Regression models and life-tables. *Journal of the
    Royal Statistical Society Series B*, 34(2), 187-202.
    <https://doi.org/10.1111/j.2517-6161.1972.tb00899.x>

[^3]: Cox, D. R. (1975). Partial likelihood. *Biometrika*, 62(2),
    269-276. <https://doi.org/10.1093/biomet/62.2.269>

[^4]: Efron, B. (1977). The efficiency of Cox's likelihood function for
    censored data. *Journal of the American Statistical Association*, 72(359),
    557-565. <https://doi.org/10.1080/01621459.1977.10480613>

[^5]: Dickson, E. R., Grambsch, P. M., Fleming, T. R., Fisher, L. D., &
    Langworthy, A. (1989). Prognosis in primary biliary cirrhosis: model for
    decision making. *Hepatology*, 10(1), 1-7.
    <https://doi.org/10.1002/hep.1840100102>

[^6]: Dickson, E. R., et al. (1985). Trial of penicillamine in advanced
    primary biliary cirrhosis. *New England Journal of Medicine*, 312(16),
    1011-1015. <https://doi.org/10.1056/NEJM198504183121602>

[^7]: Nieto, F. J., & Coresh, J. (1996). Adjusting survival curves for
    confounders: a review and a new method. *American Journal of Epidemiology*,
    143(10), 1059-1068. <https://doi.org/10.1093/oxfordjournals.aje.a008670>

[^8]: Drazilova, S., et al. (2024). The treatment of primary biliary
    cholangitis: from shadow to light. *Therapeutic Advances in
    Gastroenterology*, 17. <https://doi.org/10.1177/17562848241265782>
