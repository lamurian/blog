---
title: The Doctor Reacts
description: >-
  The doctor starts a medicine because the pressure rose, and the medicine then
  lowers the pressure. Holding pressure still gives a wrong answer, and so does
  leaving it alone. Two methods that avoid both.
date: 2022-07-16T00:00:00.000Z
weight: 120
tags:
  - causal-inference
  - confounding
  - r
math: true
aliases:
  - /lectures/causal/time-varying/
  - /lectures/causal/time-varying/slide/
params:
  kind: lecture
---


The doctor has been looking at the blood pressure around each patient's first
prescription, and recognises the habit. "That is how I work," says the doctor.
"It is high, I start the medicine, it comes down, and what I read next decides
what I do. So when you compare people, do you hold the pressure still or not?"

You look after the numbers at [the heart clinic](/lectures/causal-inference/question/),
and the director is still waiting for a figure to write under the six lines of
the question before signing the medicine's budget line. In the clinic's file are 2,500 patients with high blood pressure,
followed every third month for as long as three years, none treated at the
start and none giving up the medicine once on it. A heart attack or stroke followed 9.6 in
1,000 visits with it and 10.3 without it, which looks like no
difference. Yet the program that made the patients says that the medicine nearly
halves the risk, and the director wants to see that from the file.

{{% lectures/code %}}

``` r
clinic <- read.csv("../../data/clinic.csv") # simulated patients
n_people <- max(clinic$patient)
# per 1,000 visits, with and without the medicine
rate <- 1000 * tapply(clinic$event, clinic$medicine, mean)
started <- sum(tapply(clinic$medicine, clinic$patient, max))
c(patients = n_people, visits = nrow(clinic), started = started)
```

    patients   visits  started 
        2500    26090     1492 

``` r
round(rate, 1)
```

       0    1 
    10.3  9.6 

{{% /lectures/code %}}

## The pressure sends for the medicine

Our doctor works like a thermostat, which switches the heating on when a room is
cold and so changes the reading that switched it on. <a href="#fig-around" class="quarto-xref">Figure 1</a> follows the
1,492 patients who started, around their first prescription.

<figure id="fig-around">
<img src="figures/fig-around-1.svg" alt="A line over nine visits, from four before the start to four after. Average pressure climbs slowly from 151 to 158 mm Hg at the visit where the medicine starts, drops to 142 at the next visit and stays near there." loading="lazy">
<figcaption>Figure 1: Simulated patients who started the medicine, average upper blood pressure. The reading at visit 0 is taken before the first tablet.</figcaption>
</figure>

By the next visit the pressure has dropped from 158 to
142 mm Hg (millimetres of mercury). Not all of that is the medicine,
because a reading that sets off a prescription is often high partly by chance.
So the pressure at a visit is a *cause* of the prescription that may follow and
a *result* of the one that came before.

{{% lectures/code %}}

``` r
first <- with(clinic, tapply(visit[medicine == 1],
                             patient[medicine == 1], min))
since <- clinic$visit - first[as.character(clinic$patient)]
around <- tapply(clinic$pressure, since, mean)[as.character(-4:4)]
round(around, 1)
```

       -4    -3    -2    -1     0     1     2     3     4 
    151.1 152.3 153.2 153.4 158.1 141.5 141.8 142.2 142.8 

``` r
library(ggplot2)
brown <- "#8a4b00"
teal <- "#0f7981"
line <- data.frame(visit = -4:4, mmhg = as.vector(around))
ggplot(line, aes(visit, mmhg)) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  geom_line(colour = teal, linewidth = 0.9) +
  geom_point(size = 3) +
  geom_text(data = line[line$visit %in% c(-4, 0, 1, 4), ],
            aes(label = sprintf("%.0f", mmhg),
                hjust = ifelse(visit == 1, -0.3, 0.5),
                vjust = ifelse(visit == 1, -0.6, -1))) +
  annotate("text", x = 0.7, y = 137, hjust = 0,
           label = "on it") +
  annotate("text", x = 0.3, y = 137, hjust = 1,
           label = "not yet") +
  scale_x_continuous(breaks = -4:4) +
  scale_y_continuous(limits = c(135, 165)) +
  labs(x = "Visits since the first prescription",
       y = "Pressure (mm Hg)")
```

{{% /lectures/code %}}

## Hold it still, or not?

Take an invented table with round numbers, covering two visits and 2,000 people
who all have high pressure at the first. There a coin decides who
gets the medicine. Those who get it keep it. At the
second visit the doctor starts 3 in 4 of the others who are still high, and
none whose pressure has come down. Then we count heart attacks and strokes.

{{% lectures/table %}}
<div class="table-scroll">

| First medicine | Then pressure | Then medicine |  Events |
|:---------------|:--------------|:--------------|--------:|
| yes            | high          | yes           |  96/400 |
| yes            | lower         | yes           |  24/600 |
| no             | high          | yes           | 144/600 |
| no             | high          | no            |  60/200 |
| no             | lower         | no            |  20/200 |

</div>
<!--slot-->
An invented table. Each row is one history of two visits, with events over people.
{{% /lectures/table %}}
{{% lectures/walkthrough id="1" %}}
What do we get by comparing, two ways?
<!--slot-->

1.  Leave pressure alone and set everybody who had it twice against everybody
    who never had it.

    Twice, 120 of 1,000, which is
    12 in 100

    Never, 80 of 400, which is
    20 in 100

2.  Hold pressure still. Among those still high at visit 2 it is

    24 against 30 in 100

3.  Among those whose pressure is lower it is

    4 against 10 in 100

{{% lectures/result %}}

Left alone, the medicine seems to spare 8 in 100. Held
still, 6. We are about to see that it spares 14.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

**Leaving pressure alone** compares unlike people. Those who never had the
medicine are the ones the doctor let be, and half of them had come down, against
1 in 5 of all who started without it. They were healthier, so the medicine looks
weaker than it is.

**Holding it still** throws away much of what the medicine did. With it, only 4
in 10 are still high at visit 2, and without it 8 in 10. Comparing "at the same
pressure" asks what the medicine does apart from lowering pressure.

In the words of [Reading the Arrows](/lectures/causal-inference/diagrams/), the
second prescription asks us to hold the pressure and the first asks us to leave
it open (<a href="#fig-loop" class="quarto-xref">Figure 2</a>). One column of a file cannot do both.

<figure id="fig-loop">
<img src="figures/fig-loop-1.svg" alt="A causal diagram. Medicine at visit 1 points to Pressure at visit 2, to Medicine at visit 2 and to Heart attack or stroke. Pressure at visit 2 points to Medicine at visit 2 and to Heart attack or stroke, and Medicine at visit 2 points to it too. An unrecorded Usual pressure points to Pressure at visit 2 and, by way of later visits, to Heart attack or stroke." loading="lazy">
<figcaption>Figure 2: Two visits of the simulated clinic. The grey box is not in the file.</figcaption>
</figure>

Worse, behind the readings stands each person's usual pressure, which no file
records.

{{% lectures/deeper %}}
Holding pressure can invent an effect, and two usual models
<!--slot-->

In the drawing, the pressure at visit 2 is a **collider**: the first
prescription and the usual pressure both point into it. Holding it ties the two
together. Here is a second invented table where the medicine does **nothing**
to anybody's risk. Half the people are stubborn (their pressure tends to stay
high, and their risk is 30 in 100), half are mild (risk 10).

{{% lectures/table %}}
<div class="table-scroll">

| Pressure at visit 2 | No medicine | Medicine |
|:--------------------|------------:|---------:|
| Still high          |        22.5 |     27.5 |
| Lower               |        10.0 |     15.0 |
| Everybody           |        20.0 |     20.0 |

</div>
<!--slot-->
Events in 100 in an invented table: no effect at all.
{{% /lectures/table %}}

At each level of pressure the medicine seems harmful, though among everybody
it is 20 against 20. Among
those still high despite the medicine, the stubborn are
over-represented.[^1]

A regression does the same as these tables. On our clinic we fit two
[Cox models](/lectures/survival-analysis/cox/), without and with the pressure of the
moment.

With pressure left out, the hazard ratio of the medicine is
0.86, and with it held still it is 0.86 (95%
confidence intervals from about 0.66 to 1.1). By the
rules of the simulation, lasting treatment multiplies the odds of an event by
about 0.44, and the part that does not pass through pressure by
0.78. A model that lets a treatment
[start on the way](/lectures/survival-analysis/time-dependent/) does not help,
because it too must hold the pressure or leave it out.

{{% lectures/code %}}

``` r
kinds <- data.frame(
  medicine = rep(c("no", "yes"), each = 2),
  kind = rep(c("stubborn", "mild"), 2),
  people = 500, risk = rep(c(0.3, 0.1), 2),
  # how many of each kind are still high at visit 2
  high = c(500, 300, 350, 50))
kinds$lower <- kinds$people - kinds$high
held <- function(column) {
  by(kinds, kinds$medicine, function(k) {
    weighted.mean(k$risk, k[[column]])
  })
}
t_hi <- c(held("high"))
t_lo <- c(held("lower"))
t_all <- c(held("people"))
round(100 * rbind(t_hi, t_lo, t_all), 1)
```

            no  yes
    t_hi  22.5 27.5
    t_lo  10.0 15.0
    t_all 20.0 20.0

``` r
library(survival)
# each row is three months at risk, starting at the visit
clinic$from <- 3 * clinic$visit
m <- Surv(from, from + 3, event) ~ medicine + age + female +
  smoker + diabetes
left_alone <- coxph(m, clinic)
held_still <- coxph(update(m, . ~ . + pressure), clinic)
hr <- function(fit) {
  exp(c(coef(fit)[["medicine"]], confint(fit)["medicine", ]))
}
round(rbind(left_alone = hr(left_alone),
            held_still = hr(held_still)), 2)
```

                    2.5 % 97.5 %
    left_alone 0.86  0.66   1.13
    held_still 0.86  0.66   1.11

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# an invented table: medicine at visit 1 and 2, pressure between
toy <- data.frame(
  first = c(1, 1, 0, 0, 0), high = c(1, 0, 1, 1, 0),
  second = c(1, 1, 1, 0, 0),
  people = c(400, 600, 600, 200, 200),
  events = c(96, 24, 144, 60, 20))
# the share with an event among the chosen rows
share <- function(rows) {
  sum(toy$events[rows]) / sum(toy$people[rows])
}
toy
```

      first high second people events
    1     1    1      1    400     96
    2     1    0      1    600     24
    3     0    1      1    600    144
    4     0    1      0    200     60
    5     0    0      0    200     20

``` r
at <- data.frame(
  row.names = c("m1", "p2", "m2", "y", "u"),
  label = c("Medicine,\nvisit 1", "Pressure,\nvisit 2",
            "Medicine,\nvisit 2", "Heart attack\nor stroke",
            "Usual\npressure"),
  x = c(0, 2, 4, 3, 3), y = c(2.2, 2.2, 2.2, 0.4, 4.1),
  hidden = c(FALSE, FALSE, FALSE, FALSE, TRUE))
arrows <- data.frame(
  from = c("m1", "p2", "m1", "p2", "m2", "u", "u"),
  to = c("p2", "m2", "y", "y", "y", "p2", "y"))
p <- at[arrows$from, ]
q <- at[arrows$to, ]
cut_off <- pmin(0.62 / abs(q$x - p$x), 0.42 / abs(q$y - p$y))
seg <- data.frame(
  x = p$x + cut_off * (q$x - p$x), y = p$y + cut_off * (q$y - p$y),
  xend = q$x - cut_off * (q$x - p$x),
  yend = q$y - cut_off * (q$y - p$y), hidden = p$hidden)
tip <- grid::arrow(length = grid::unit(7, "pt"), type = "closed")
ggplot(at, aes(x, y)) +
  geom_segment(data = seg,
    aes(xend = xend, yend = yend, linetype = hidden),
    colour = "#484d54", arrow = tip) +
  # the second prescription also follows from the first
  annotate("curve", x = 0.2, y = 2.75, xend = 3.8, yend = 2.75,
           curvature = -0.22, colour = "#484d54", arrow = tip) +
  geom_label(aes(label = label, fill = hidden), lineheight = 0.9) +
  scale_fill_manual(values = c("white", "#dadbdb")) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  coord_cartesian(xlim = c(-0.55, 4.55), ylim = c(0.1, 4.4)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(), legend.position = "none",
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
Holding pressure can invent an effect, and two usual models
{{% /lectures/then %}}
{{% /lectures/code %}}

## Let the few stand for the many

A pollster who hears from one young person in four counts that one four times.
We can do the same with the people the doctor left alone.

{{% lectures/walkthrough id="2" %}}
What if nobody had the medicine? And everybody?
<!--slot-->

1.  Of 800 still high without the medicine, the doctor left only 200. Count
    each of them as 4. The 200 whose pressure came down were all left, and count
    as 1.

2.  Those never treated now stand for everybody who started without it.

    4 × 60 + 1 × 20 = 260 events in 1,000 people, or 26 in 100

3.  We can reach the same answer by playing the visits forward. Without medicine
    8 in 10 are high at visit 2.

    0.8 × 30 + 0.2 × 10 = 26 in 100

4.  With medicine at both visits, 4 in 10 are high.

    0.4 × 24 + 0.6 × 4 = 12 in 100

{{% lectures/result %}}

The medicine spares 26 − 12 = 14 in 100. Counting and playing forward
agree.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$w = \frac{1}{\text{chance of what was done}}$$

$$E[Y^{a}] = \sum_l E[Y \mid a, l] \, P(l \mid a_1)$$

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

We used the pressure to decide how much each person counts, and never compared
people "at the same pressure". Counting by weights is **inverse probability
weighting**, as in [If They Had Not Quit](/lectures/statistics/causal/), now
visit after visit. Playing the visits forward is the **g-formula**.[^2]

Our clinic has twelve visits, too many histories for a table. So a model
estimates, at each visit and for each person not yet on the medicine, the
chance that the doctor starts it. One over that chance gets large fast, so
something milder goes on top, namely the chance of the same choice *had the
doctor not looked at the pressure*. The ratio is a **stabilised weight**, and
the weights of the visits are multiplied together.

{{% lectures/walkthrough id="3" %}}
How much does one patient count?
<!--slot-->

1.  A simulated patient of 73. At the first visit the
    pressure is 175, and no prescription follows. The chance of
    that was 0.59 given the pressure, and
    0.88 ignoring it.

    0.88 / 0.59 = 1.49

2.  At visits 2 and 3 the pressure is 179 and
    181, with still no prescription. Multiply as we go.

    1.49 × 1.76 × 1.93 =
    5.04

3.  At visit 4 the pressure is 169 and the medicine starts, so
    we use the chances of starting.

    0.10 / 0.28 = 0.37

4.  5.04 × 0.37 = 1.85

{{% lectures/result %}}

While the doctor held back despite high readings, this patient came to count
for 5.0. Once treated, the count fell to
1.9.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$sw_k = \prod_{j \le k} \frac{P(A_j \mid A_{j-1}, V)}
{P(A_j \mid A_{j-1}, L_j, V)}$$

\(A\) medicine, \(L\) pressure, \(V\) age, sex, smoking and diabetes. The
rounded factors may differ in the last digit.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
who <- 1017 # waited three visits, then started
one <- which(clinic$patient == who & clinic$visit <= 3)
print(round(data.frame(
  clinic[one, c("visit", "pressure", "medicine")],
  ignoring = full$top[one], given = full$low[one],
  factor = full$step[one], weight = full$sw[one]), 2),
  row.names = FALSE)
```

     visit pressure medicine ignoring given factor weight
         0      175        0     0.12  0.41   1.49   1.49
         1      179        0     0.12  0.50   1.76   2.61
         2      181        0     0.11  0.54   1.93   5.04
         3      169        1     0.10  0.28   0.37   1.85

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Whoever did something unusual for their pressure counts for more. The average weight is 1.00,
as it should be. The largest is 39, for one person who went
9 visits without a prescription, mostly with raised pressure.

On these visits we fit a simple model of who has a heart attack or
stroke, from the medicine now and at the visit before, the visit, and what was
known at the start. The weights have dealt with the pressure, so it is left
out. Such a model of what *would* happen is a **marginal structural model**.
We ask it about all our patients twice, once with the medicine from the first
visit and once with none.

{{% lectures/code %}}

``` r
# what had happened before each visit (rows are in visit order)
with_past <- function(d) {
  new <- d$visit == 0
  d$prev <- ifelse(new, 0, c(0, d$medicine[-nrow(d)]))
  d$last <- ifelse(new, d$pressure, c(0, d$pressure[-nrow(d)]))
  d$avg <- d$pressure # average pressure at earlier visits
  d$share <- 0        # share of those readings taken on medicine
  total <- d$pressure
  taken <- d$prev
  for (k in 1:11) {
    i <- which(d$visit == k)
    d$avg[i] <- total[i - 1] / k
    d$share[i] <- taken[i - 1] / k
    total[i] <- total[i] + total[i - 1]
    taken[i] <- taken[i] + taken[i - 1]
  }
  d
}
# multiply a number along each patient's visits
so_far <- function(d, x) {
  for (k in 1:11) {
    i <- which(d$visit == k)
    x[i] <- x[i] * x[i - 1]
  }
  x
}
clinic <- with_past(clinic)
```

``` r
# logistic regression by Newton's steps; "count" says how often a
# row counts. Faster than glm(), for the many refits to come
logit <- function(X, y, count, start = NULL) {
  b <- if (is.null(start)) numeric(ncol(X)) else start
  for (i in 1:30) {
    p <- plogis(drop(X %*% b))
    step <- solve(crossprod(X, X * (count * p * (1 - p))),
                  crossprod(X, count * (y - p)))
    b <- b + drop(step)
    if (max(abs(step)) < 1e-6) {
      return(list(b = b, p = plogis(drop(X %*% b))))
    }
  }
  stop("no convergence")
}
designs <- function(d) {
  mm <- function(f) model.matrix(f, d)
  list(
    top = mm(~ age + female + smoker + diabetes + visit),
    bottom = mm(~ pressure + age + female + smoker + diabetes +
                  visit),
    stay_top = mm(~ medicine + age + smoker + diabetes + visit),
    stay_bottom = mm(~ pressure + medicine + age + smoker +
                       diabetes + visit))
}
weigh <- function(d, X, count = rep(1, nrow(d)), s = list(),
                  bottom = X$bottom) {
  # starting the medicine: only those not yet on it can
  free <- d$prev == 0
  fit <- function(M, y, rows, start) {
    f <- logit(M[rows, ], y[rows], count[rows], start)
    p <- rep(1, nrow(d))
    p[rows] <- f$p
    list(p = p, b = f$b)
  }
  top <- fit(X$top, d$medicine, free, s$top)
  low <- fit(bottom, d$medicine, free, s$low)
  step <- ifelse(!free, 1, ifelse(d$medicine == 1,
    top$p / low$p, (1 - top$p) / (1 - low$p)))
  sw <- so_far(d, step)
  # staying in the clinic, among those with no event
  ok <- d$event == 0
  st <- fit(X$stay_top, 1 - d$left, ok, s$st)
  sb <- fit(X$stay_bottom, 1 - d$left, ok, s$sb)
  stayed <- so_far(d, st$p / sb$p)
  # a visit is weighted for having stayed up to the visit before
  cw <- ifelse(d$visit == 0, 1, c(1, stayed[-nrow(d)]))
  list(sw = sw, cw = cw, w = sw * cw, step = step,
       top = top$p, low = low$p,
       start = list(top = top$b, low = low$b, st = st$b,
                    sb = sb$b))
}
X <- designs(clinic)
full <- weigh(clinic, X)
summary(full$sw)
```

       Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
     0.1264  0.6101  0.8318  1.0045  1.0476 39.0159 

``` r
# the same fit as glm() gives, up to rounding
free <- clinic$prev == 0
by_glm <- glm(medicine ~ pressure + age + female + smoker +
                diabetes + visit, binomial, clinic[free, ])
max(abs(coef(by_glm) - full$start$low))
```

    [1] 4.460432e-12

{{% lectures/then %}}
How much does one patient count?
{{% /lectures/then %}}

``` r
# what happens to re-weighted visits, by treatment and time
outcome <- function(d) {
  cbind(sapply(0:11, function(k) as.numeric(d$visit == k)),
        as.matrix(d[c("medicine", "prev", "age", "female",
                      "smoker", "diabetes")]))
}
M <- outcome(clinic)
msm_risk <- function(d, M, w, count = rep(1, nrow(d)),
                     start = NULL) {
  b <- logit(M, d$event, w * count, start)$b
  people <- d$visit == 0
  n <- count[people]
  V <- c("age", "female", "smoker", "diabetes")
  own <- drop(as.matrix(d[people, V]) %*% b[V])
  # everybody under one rule: a = 1 always, a = 0 never
  run <- function(a) {
    free <- 1
    sapply(1:12, function(k) {
      eta <- b[k] + own + a * b[["medicine"]]
      if (k > 1 && "prev" %in% names(b)) eta <- eta + a * b[["prev"]]
      free <<- free * (1 - plogis(eta))
      1 - weighted.mean(free, n)
    })
  }
  list(b = b, risk = rbind(with = run(1), never = run(0)))
}
by_weight <- msm_risk(clinic, M, full$w)
plain <- msm_risk(clinic, M, rep(1, nrow(clinic)))
round(100 * cbind(weighted = by_weight$risk[, 12],
                  as_they_come = plain$risk[, 12]), 1)
```

          weighted as_they_come
    with       8.7          9.9
    never     14.1         12.2

{{% /lectures/code %}}

## Or play the three years forward

The second road learns from the records how pressure moves from visit to visit,
with and without the medicine, and how risk depends on both. Then it gives all
our patients the medicine as they walk in, lets their pressure move visit after
visit and adds up the risk, then does the same with no medicine.

<figure id="fig-forward">
<img src="figures/fig-forward-1.svg" alt="Two panels over 36 months. Top, average pressure: with the medicine it drops after the first visit to about 138 mm Hg, without it stays about 151. Bottom, share with a heart attack or stroke so far: both lines rise from zero, ending at 9 in 100 with the medicine and 15 without. Dotted reference lines lie close to the solid ones, except that without the medicine the dotted one ends higher, near 17." loading="lazy">
<figcaption>Figure 3: Simulated patients under two rules. Solid: played forward from the file. Dotted: marks to measure against.</figcaption>
</figure>

The weights need a good guess about **the doctor** and playing forward one
about **the body**, so it is some comfort when they agree. Both take for granted
that nothing outside the file sways the doctor and also the risk.

{{% lectures/code %}}

``` r
g_risk <- function(d, noise, count = rep(1, nrow(d)),
                   pm = pressure ~ avg + share + prev + visit +
                     diabetes + age, start = NULL) {
  # 1. how pressure moves, from all visits after the first
  later <- d$visit > 0
  P <- model.matrix(pm, d[later, ])
  fit <- lm.wfit(P, d$pressure[later], count[later])
  b <- fit$coefficients
  spread <- sqrt(sum(count[later] * fit$residuals^2) /
                   sum(count[later]))
  # 2. how risk depends on pressure and medicine
  E <- model.matrix(~ pressure + medicine + age + smoker +
                      diabetes, d)
  e <- logit(E, d$event, count, start)$b
  # 3. play it forward, "copies" times for each patient
  copies <- nrow(noise) / sum(d$visit == 0)
  i <- rep(which(d$visit == 0), copies)
  x <- d[i, ]
  n <- count[i]
  term <- function(name, v) if (name %in% names(b)) b[[name]] * v
                            else 0
  own <- e[[1]] + e[["age"]] * x$age + e[["smoker"]] * x$smoker +
    e[["diabetes"]] * x$diabetes
  run <- function(a) {
    p <- x$pressure
    total <- taken <- 0
    free <- 1
    sapply(0:11, function(k) {
      if (k > 0) {
        p <<- b[[1]] + term("avg", total / k) +
          term("last", p) + term("share", taken / k) +
          term("prev", a) + term("visit", k) +
          term("diabetes", x$diabetes) + term("age", x$age) +
          spread * noise[, k]
        taken <<- taken + a
      }
      total <<- total + p
      # average pressure among those still free of an event
      now <- weighted.mean(p, n * free)
      free <<- free * (1 - plogis(own + e[["pressure"]] * p +
                                    e[["medicine"]] * a))
      c(risk = 1 - weighted.mean(free, n), pressure = now)
    })
  }
  with <- run(1)
  never <- run(0)
  list(b = b, spread = spread, e = e,
       risk = rbind(with = with["risk", ],
                    never = never["risk", ]),
       pressure = rbind(with = with["pressure", ],
                        never = never["pressure", ]))
}
set.seed(12)
noise <- matrix(rnorm(n_people * 40 * 11), ncol = 11)
by_play <- g_risk(clinic, noise)
round(100 * by_play$risk[, 12], 1)
```

     with never 
      8.7  14.8 

``` r
round(by_play$b, 2)
```

    (Intercept)         avg       share        prev       visit    diabetes 
          13.23        0.90       13.65      -14.16        0.09        0.25 
            age 
           0.02 

``` r
# the truth: half a million new people under each rule, nobody
# lost. The throws of the dice are those of truth() in clinic.R,
# without building the table of visits, which is slow
source("../../data/clinic.R", keep.source = TRUE)
world <- function(medicine, n = 5e5) {
  age <- round(runif(n, 45, 75))
  female <- rbinom(n, 1, 0.5)
  smoker <- rbinom(n, 1, 0.3)
  diabetes <- rbinom(n, 1, plogis(-1.8 + 0.03 * (age - 60)))
  usual <- rnorm(n, 150 + 0.25 * (age - 60) + 4 * diabetes, 11)
  here <- rep(TRUE, n)
  sapply(0:11, function(visit) {
    on <- if (visit > 0) medicine else 0
    pressure <- round(usual + 0.25 * visit - 14 * on +
                        rnorm(n, 0, 6))
    event <- rbinom(n, 1, plogis(
      -4.75 + 0.04 * (pressure - 150) + 0.05 * (age - 60) +
        0.6 * smoker + 0.6 * diabetes - 0.25 * medicine))
    now <- mean(pressure[here])
    here <<- here & event == 0
    c(risk = 1 - mean(here), pressure = now)
  })
}
# the same seed and rules give the same events as follow()
set.seed(9)
quick <- world(1, 1000)[["risk", 12]]
set.seed(9)
slow <- sum(follow(1000, function(v) 1, leaving = FALSE)$event)
stopifnot(isTRUE(all.equal(quick, slow / 1000)))
set.seed(2022)
true_with <- world(1)
true_never <- world(0)
truth <- c(with = true_with[["risk", 12]],
           never = true_never[["risk", 12]])
round(100 * truth, 1)
```

     with never 
      8.9  17.3 

``` r
panel <- c("Average pressure (mm Hg)",
           "Heart attack or stroke so far (in 100)")
rules <- c("Medicine from the start", "Never")
lines <- function(values, k, rule, what) {
  month <- if (k == 1) 3 * (0:11) else 3 * (0:12)
  data.frame(month = month, y = values, panel = panel[k],
             rule = rules[rule], what = what)
}
both <- rbind(
  lines(by_play$pressure["with", ], 1, 1, "played"),
  lines(by_play$pressure["never", ], 1, 2, "played"),
  lines(true_with["pressure", ], 1, 1, "truth"),
  lines(true_never["pressure", ], 1, 2, "truth"),
  lines(c(0, 100 * by_play$risk["with", ]), 2, 1, "played"),
  lines(c(0, 100 * by_play$risk["never", ]), 2, 2, "played"),
  lines(c(0, 100 * true_with["risk", ]), 2, 1, "truth"),
  lines(c(0, 100 * true_never["risk", ]), 2, 2, "truth"))
both$panel <- factor(both$panel, panel)
both$rule <- factor(both$rule, rules)
ggplot(both, aes(month, y, colour = rule,
                 group = paste(rule, what))) +
  geom_line(data = both[both$what == "played", ], linewidth = 0.9) +
  geom_point(data = both[both$what == "played" &
               both$month %% 6 == 0, ], aes(shape = rule),
             size = 2.5) +
  geom_line(data = both[both$what == "truth", ], linewidth = 0.9,
            linetype = "dotted", colour = "#161c26") +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c(teal, brown)) +
  scale_shape_manual(values = c(16, 17)) +
  scale_x_continuous(breaks = seq(0, 36, 6)) +
  labs(x = "Months from the first visit", y = NULL,
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Three answers against the truth

For <a href="#fig-result" class="quarto-xref">Figure 4</a> we drew whole patients again, 200 times, and redid every step.

<figure id="fig-result">
<img src="figures/fig-result-1.svg" alt="Three rows of two points with intervals. Pressure left alone: 10 with the medicine and 12 without, close together. Weights: 9 and 14. Played forward: 9 and 15. Dashed lines stand at 9 and 17." loading="lazy">
<figcaption>Figure 4: Simulated patients. Events in 100 within three years, with 95% intervals. Each dashed line is a mark to measure one rule against.</figcaption>
</figure>

With the pressure left alone, the medicine seems to spare
2.2 in 100. With the weights it spares
5.5 (95% confidence interval
1.9 to 9.0), and played forward 6.1
(2.8 to 9.0). The dashed lines in the figure mark what to measure these against,
8.4 in 100 apart.

{{% lectures/keynumber %}}
5.5
<!--slot-->

fewer heart attacks or strokes in 100 people over three years, by the weights. Simulated patients.

{{% /lectures/keynumber %}}

Both estimates fall short of that mark, although both intervals reach it. [The
copy of a trial](/lectures/causal-inference/target-trial/) gave 37 fewer in
1,000 from the same file, with an interval that included no difference. It
compared other rules by another method, so the two figures do not measure the
same thing. Both roads also allow for the 356 patients who
stopped coming, which here hardly matters.

{{% lectures/deeper %}}
The assumptions, the model and the weights, for your own data
<!--slot-->

Three things are assumed, at every visit. **No unmeasured
confounding**: given the past in the file, whether the doctor starts has
nothing to do with what would happen under either rule. Here that is true,
because the doctor's dice read only pressure and diabetes. **Positivity**:
whatever the past, both choices had some chance. **Consistency**: "the
medicine" means one thing.

The marginal structural model is for the chance of an event between visit
\(k\) and the next, among those still free of one:

$$\begin{aligned}
\operatorname{logit} h_k = {} & \alpha_k + \beta_1 a_k \\
& {} + \beta_2 a_{k-1} + \gamma' V
\end{aligned}$$

The risk within three years is one minus the product of <span class="lc-nowrap">\(1 - h_k\),</span> averaged
over the patients' own <span class="lc-nowrap">\(V\).</span>

The odds of an event are multiplied by 0.81 for being on the
medicine now, and by a further 0.71 for having been on it at
the visit before. The rules say roughly 0.78 and
0.57: the second term is the fall in pressure.

Without stabilising, the largest weight would be 363 instead
of 39. A common habit caps the weights at their 99th
percentile, here 4.6: this gives
6.3 fewer, and trades some bias for
less noise.[^3] Without the weights for leaving, the answer is
5.5; those weights lie between
0.88 and 1.36. The
26,090 weighted visits have an effective sample size of
13,015.

Report the estimand and the rules compared, both weight models, the mean and
largest weight, any capping, and an interval from resampling patients.

{{% lectures/code %}}

``` r
round(exp(by_weight$b[c("medicine", "prev")]), 2)
```

    medicine     prev 
        0.81     0.71 

``` r
gone <- full$cw
none_left <- msm_risk(clinic, M, full$sw)$risk[, 12]
w99 <- quantile(full$w, 0.99)
capped <- msm_risk(clinic, M, pmin(full$w, w99))$risk[, 12]
free <- clinic$prev == 0
unstab <- so_far(clinic, ifelse(!free, 1,
  ifelse(clinic$medicine == 1, 1 / full$low, 1 / (1 - full$low))))
ess <- function(w) sum(w)^2 / sum(w^2)
round(c(mean = mean(full$sw), max = max(full$sw),
        unstabilised_max = max(unstab),
        visits_worth = ess(full$w), visits = nrow(clinic)))
```

                mean              max unstabilised_max     visits_worth 
                   1               39              363            13015 
              visits 
               26090 

``` r
round(100 * rbind(no_leaving_weights = none_left, capped), 1)
```

                       with never
    no_leaving_weights  8.5  14.1
    capped              8.4  14.7

``` r
range(gone)
```

    [1] 0.8763865 1.3570391

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# redraw whole patients 200 times and do everything again
once <- function() {
  drawn <- tabulate(sample(n_people, replace = TRUE), n_people)
  count <- drawn[clinic$patient]
  w <- weigh(clinic, X, count, full$start)
  a <- msm_risk(clinic, M, w$w, count, by_weight$b)$risk[, 12]
  p <- msm_risk(clinic, M, 1, count, plain$b)$risk[, 12]
  g <- g_risk(clinic, noise[seq_len(n_people), ], count,
              start = by_play$e)$risk[, 12]
  c(plain = p, weights = a, play = g)
}
set.seed(21)
again <- replicate(200, once())
fewer <- again[c("plain.never", "weights.never", "play.never"), ] -
  again[c("plain.with", "weights.with", "play.with"), ]
limits <- apply(again, 1, quantile, c(0.025, 0.975))
gap_limits <- apply(fewer, 1, quantile, c(0.025, 0.975))
round(100 * limits, 1)
```

          plain.with plain.never weights.with weights.never play.with play.never
    2.5%         8.4        10.3          6.6          11.4       7.2       12.3
    97.5%       12.5        14.3         11.3          17.1      10.7       17.2

``` r
round(100 * gap_limits, 1)
```

          plain.never weights.never play.never
    2.5%         -1.1           1.9        2.8
    97.5%         5.1           9.0        9.0

``` r
ways <- c("Pressure\nleft alone", "Weights", "Played\nforward")
res <- data.frame(
  way = factor(rep(ways, each = 2), rev(ways)),
  rule = factor(rep(rules, 3), rules),
  y = 100 * c(est$plain, est$weights, est$play),
  low = 100 * c(limits[1, ]), high = 100 * c(limits[2, ]))
res$row <- as.numeric(res$way) +
  ifelse(res$rule == "Never", -0.17, 0.17)
ggplot(res, aes(y, row, colour = rule, shape = rule)) +
  geom_vline(xintercept = 100 * truth, linetype = "dashed") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.14,
                orientation = "y", linewidth = 0.8) +
  geom_point(size = 3.5) +
  scale_colour_manual(values = c(teal, brown)) +
  scale_shape_manual(values = c(16, 17)) +
  scale_y_continuous(breaks = 1:3, labels = rev(ways)) +
  labs(x = "Events in 100 within three years", y = NULL,
       colour = NULL, shape = NULL)
```

{{% lectures/then %}}
The assumptions, the model and the weights, for your own data
{{% /lectures/then %}}
{{% /lectures/code %}}

## When the doctor hardly ever hesitates

Both estimates fell short mostly because of this file. At its visits the rules
would bring 287 events on average, and chance dealt
260, with 21 of the missing ones at visits without the
medicine. So we run it again, as no real clinic can.

We also change one rule. Our doctor hesitates, so that at 170 mm Hg, without diabetes,
the chance of starting at a visit is
31 in 100. A strict doctor, who all but
follows a fixed limit, would start 97 in 100
of them.

<figure id="fig-strict">
<img src="figures/fig-strict-1.svg" alt="Four rows of dots, events spared in 100. With the usual doctor, weights and playing forward scatter around the dashed line at 8. With the strict doctor, playing forward stays near it, while the weights scatter very widely, some below zero, and average 5." loading="lazy">
<figcaption>Figure 5: Simulated clinics, 40 for each doctor. Dot: one clinic. Bar: average. Dashed: the same mark as before.</figcaption>
</figure>

With the usual doctor the two roads average 8.0 and
8.0, close to the mark of 8.4, and
single clinics scatter around it. None of the 40 had as few events as
ours.

With the strict one, hardly anybody with high pressure goes untreated for long,
so [positivity](/lectures/causal-inference/overlap/) wears thin. The few who do
must stand for all the rest, and in 9 clinics of 10 the weights answer anything
from −2.1 to 10.7, with an average of only
4.6. The warning sign is the largest weight, which is
typically 246 in these clinics against 35 with
the usual doctor.

Playing forward still averages 8.3. It fills the empty
places with its model of the body, which here is close to the rules. With real
patients nobody can say that.

{{% lectures/deeper %}}
The g-formula in symbols, wrong models and a third method
<!--slot-->

For two visits, with pressure <span class="lc-nowrap">\(L\),</span> medicine \(a_1, a_2\) and event <span class="lc-nowrap">\(Y\):</span>

$$E[Y^{a_1, a_2}] = \sum_{l} E[Y \mid a_1, l, a_2] \, P(l \mid a_1)$$

With many visits the sum runs over every possible history, so we simulate
histories instead.[^4] Our pressure model uses the average of earlier
readings, the share of them taken on medicine and the medicine at the last
visit. It can recover a person's usual pressure, roughly, because it looks at
all the past.

The table shows what a wrong choice does. Each number is events spared in 100;
the truth is 8.4.

{{% lectures/table %}}
<div class="table-scroll">

| Analysis                        | Our file | 40 clinics |
|:--------------------------------|---------:|-----------:|
| Weights, as above               |      5.5 |        8.0 |
| Forward, as above               |      6.1 |        8.0 |
| Weights blind to pressure       |      2.3 |        3.2 |
| Weighted model, no delay        |      5.1 |        7.5 |
| Forward: only last pressure     |      4.3 |        6.0 |
| Forward: medicine moves nothing |      1.4 |        2.9 |

</div>
<!--slot-->
Events spared in 100: two analyses, four slips.
{{% /lectures/table %}}

Weights that ignore the pressure give back the confounded answer. A pressure
model that forgets all but the last reading loses track of who has a high usual
pressure. One in which the medicine does not move pressure loses that whole
path. Leaving the delay out of the weighted model matters little here.

A third method, **g-estimation**, guesses how much the medicine does, takes
that much back out of each person's outcome, and keeps the guess under which
the doctor's next decision no longer has anything to do with what is
left.[^5]

All three are only as good as the file. Had the doctor also looked at
something unrecorded, such as how worried the patient seemed, no weighting or
playing forward would repair it.

{{% lectures/code %}}

``` r
blind <- weigh(clinic, X, bottom = X$top)
gp <- function(x) unname(x$risk[2, 12] - x$risk[1, 12])
first_noise <- noise[1:2500, ]
ours <- c(
  blind = gp(msm_risk(clinic, M, blind$w)),
  nodelay = gp(msm_risk(clinic, M[, colnames(M) != "prev"],
                        full$w)),
  lastonly = gp(g_risk(clinic, noise, pm = pressure ~ last +
                         prev + visit + diabetes + age)),
  nomed = gp(g_risk(clinic, noise,
                    pm = pressure ~ avg + visit + diabetes + age)))
wrong <- names(ours)
round(100 * rbind(ours, forty = m_u[wrong]), 1)
```

          blind nodelay lastonly nomed
    ours    2.3     5.1      4.3   1.4
    forty   3.2     7.5      6.0   2.9

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
chance <- function(d, pressure, medicine) {
  plogis(-4.75 + 0.04 * (pressure - 150) + 0.05 * (d$age - 60) +
           0.6 * d$smoker + 0.6 * d$diabetes - 0.25 * medicine)
}
on <- clinic$medicine == 1
tapply(clinic$pressure, clinic$medicine, mean)
```

           0        1 
    146.3687 144.9597 

``` r
tapply(clinic$diabetes, clinic$medicine, mean)
```

             0          1 
    0.08135296 0.18664657 

``` r
# by the rules: as they were, and the treated without medicine
real <- chance(clinic, clinic$pressure, clinic$medicine)
without <- chance(clinic, clinic$pressure + 14 * clinic$prev, 0)
1000 * c(treated = mean(real[on]), had_none = mean(without[on]),
         untreated = mean(real[!on]))
```

      treated  had_none untreated 
     10.09496  20.23990  11.69483 

``` r
c(events = sum(clinic$event), expected = sum(real))
```

      events expected 
    260.0000 287.0747 

``` r
# the same rules with one number changed
rules <- paste(deparse(follow), collapse = "\n")
new <- sub("0.09 *", "0.3 *", rules, fixed = TRUE)
stopifnot(new != rules)
strict <- eval(parse(text = new))
# a whole new clinic, analysed several ways
rerun <- function(i, doctor, extra) {
  set.seed(1000 + i)
  d <- with_past(doctor(2500))
  X <- designs(d)
  M <- outcome(d)
  w <- weigh(d, X)
  gap <- function(x) unname(x$risk[2, 12] - x$risk[1, 12])
  fit <- function(wt, M2 = M) gap(msm_risk(d, M2, wt))
  play <- function(...) {
    gap(g_risk(d, noise[1:2500, ], ...))
  }
  out <- c(weights = fit(w$w), play = play(),
           largest = max(w$sw), events = sum(d$event))
  if (extra) {
    blind <- weigh(d, X, bottom = X$top)
    out <- c(out, blind = fit(blind$w),
      nodelay = fit(w$w, M[, colnames(M) != "prev"]),
      lastonly = play(pm = pressure ~ last + prev + visit +
                        diabetes + age),
      nomed = play(pm = pressure ~ avg + visit + diabetes + age))
  }
  out
}
usual <- sapply(1:40, rerun, doctor = follow, extra = TRUE)
firm <- sapply(1:40, rerun, doctor = strict, extra = FALSE)
round(100 * rowMeans(usual[c("weights", "play"), ]), 1)
```

    weights    play 
          8       8 

``` r
round(100 * rowMeans(firm[c("weights", "play"), ]), 1)
```

    weights    play 
        4.6     8.3 

``` r
groups <- c("Usual doctor,\nweights", "Usual doctor,\nforward",
            "Strict doctor,\nweights", "Strict doctor,\nforward")
dots <- data.frame(
  who = factor(rep(groups, each = 40), rev(groups)),
  y = 100 * c(usual["weights", ], usual["play", ],
              firm["weights", ], firm["play", ]))
means <- aggregate(y ~ who, dots, mean)
set.seed(3)
ggplot(dots, aes(y, who)) +
  geom_vline(xintercept = 100 * true_fewer, linetype = "dashed") +
  geom_vline(xintercept = 0, colour = "#b4b7ba") +
  geom_jitter(height = 0.18, width = 0, alpha = 0.45,
              colour = teal) +
  geom_point(data = means, shape = "|", size = 10, colour = brown) +
  labs(x = "Events spared in 100", y = NULL)
```

{{% lectures/then %}}
The g-formula in symbols, wrong models and a third method
{{% /lectures/then %}}
{{% /lectures/code %}}

## Why the director saw nothing

Visits with and without the medicine show much the same pressure,
145 and 146 mm Hg, but the first got there with
help. They belong to people whose pressure once set off a prescription, and more
of them have diabetes (19 in 100 against
8).

By the rules of the program, without the medicine those visits would have
brought about 20 events in 1,000 where they had
10. The doctor picked the people at high risk and brought them down
to where the others stood.

{{% lectures/takeaway %}}

So the director's sum of 9.6 against 10.3 was
right, and it answered another question.

{{% /lectures/takeaway %}}

This too is no reason to start or stop a medicine.

## The director asks to see the program

The patients were made like this.

- Each person has a usual pressure, and each reading scatters around it.
- The doctor's chance of starting the medicine climbs with the pressure, and
  is higher with diabetes.
- From the next visit on, the medicine takes 14 mm Hg off.
- Risk rises with pressure, age, smoking and diabetes. The medicine also
  lowers it a little directly.

The dashed lines were the program's own answers. With the medicine from the
first visit, 8.9 in 100 have
a heart attack or stroke within three years, against
17.3 without it. The difference of
8.4 in 100 is the 84 in 1,000 that the
program gave for the six lines at the start. The doctor was right that the
medicine works.

The director had asked for that answer from the file, and the file gives less.
The director takes out the sheet with the six lines and writes under them what
the file found, 5.5 in 100 spared, with a 95% interval
of 1.9 to 9.0. Then the director signs the medicine's line.

{{% lectures/code %}}

``` r
writeLines(as.character(attr(follow, "srcref"))) # as in clinic.R
```

    function(n, plan = NULL, leaving = TRUE) {
      age <- round(runif(n, 45, 75))
      female <- rbinom(n, 1, 0.5)
      smoker <- rbinom(n, 1, 0.3)
      diabetes <- rbinom(n, 1, plogis(-1.8 + 0.03 * (age - 60)))
      usual <- rnorm(n, 150 + 0.25 * (age - 60) + 4 * diabetes, 11)
      medicine <- rep(0, n)
      here <- rep(TRUE, n)   # still followed, no event yet
      visits <- vector("list", 12)
      for (visit in 0:11) {
        # A year of ageing adds about 1 mm Hg; the medicine takes off 14.
        pressure <- round(usual + 0.25 * visit - 14 * medicine + rnorm(n, 0, 6))
        medicine <- if (!is.null(plan)) rep(plan(visit), n) else
          pmax(medicine, rbinom(n, 1, plogis(
            -2.6 + 0.09 * (pressure - 150) + 0.5 * diabetes)))
        # The risk before the next visit: through the pressure at this visit,
        # and a part of the medicine that does not go through the pressure.
        event <- rbinom(n, 1, plogis(
          -4.75 + 0.04 * (pressure - 150) + 0.05 * (age - 60) + 0.6 * smoker +
            0.6 * diabetes - 0.25 * medicine))
        left <- if (leaving) rbinom(n, 1, plogis(
          -4.4 + 0.02 * (pressure - 150) + 0.4 * smoker)) * (1 - event) else 0
        visits[[visit + 1]] <- data.frame(
          patient = seq_len(n), visit, age, female, smoker, diabetes,
          pressure, medicine, event, left)[here, ]
        here <- here & event == 0 & left == 0
      }
      rows <- do.call(rbind, visits)
      rows[order(rows$patient, rows$visit), ]
    }

``` r
round(100 * truth, 1)
```

     with never 
      8.9  17.3 

{{% /lectures/code %}}

[^1]: Hernán, M. A., & Robins, J. M. *Causal Inference: What If*, chapters
    19 to 21 (version of August 2026), free at
    <https://miguelhernan.org/whatifbook>.

[^2]: Robins, J. M., Hernán, M. A., & Brumback, B. (2000). Marginal
    structural models and causal inference in epidemiology. *Epidemiology*,
    11(5), 550-560. <https://doi.org/10.1097/00001648-200009000-00011>

[^3]: Cole, S. R., & Hernán, M. A. (2008). Constructing inverse probability
    weights for marginal structural models. *American Journal of Epidemiology*,
    168(6), 656-664. <https://doi.org/10.1093/aje/kwn164>

[^4]: Taubman, S. L., Robins, J. M., Mittleman, M. A., & Hernán, M. A.
    (2009). Intervening on risk factors for coronary heart disease: an
    application of the parametric g-formula. *International Journal of
    Epidemiology*, 38(6), 1599-1611. <https://doi.org/10.1093/ije/dyp192>

[^5]: Daniel, R. M., Cousens, S. N., De Stavola, B. L., Kenward, M. G., &
    Sterne, J. A. C. (2013). Methods for dealing with time-dependent
    confounding. *Statistics in Medicine*, 32(9), 1584-1618.
    <https://doi.org/10.1002/sim.5686>
