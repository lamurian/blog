---
title: A Thousand Patients Who Do Not Exist
description: >-
  The trial stops after three years and the patients do not. We follow an
  invented group of a thousand people from age 55 for the rest of their lives,
  and then try hard to catch the model out.
date: 2024-09-07T00:00:00.000Z
weight: 100
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/model/
  - /lectures/health-econ/model/slide/
params:
  kind: lecture
---


Your report on the trial is back on your desk. It said that in the first year the
exercise programme cost more for each patient and gave a little more health. The
director, who has to find the money for whatever our heart clinic buys, has
underlined four words, *in the first year*.

"What happens in year two?" asks the director. "And in year twenty?"

"Most of them are still alive," says the doctor. "And still better off."

"How many? How much better?"

You look after the clinic's numbers. Behind the report are the simulated trial
and, under it, our folder of 303 rows and 302 patients, heart patients examined
at the Cleveland Clinic in the 1980s
([Nothing Is Free](/lectures/health-economics/scarcity/)).

## Two easy answers, twenty times apart

Nothing in that trial says that exercise works. Its costs use prices **invented by
us**, and all money is in US dollars of 2022.

[The Trial with a Price Tag](/lectures/health-economics/trial/) gave us the first
year. Each patient cost US\$ 253 more and gained
0.050 more **QALYs** (quality-adjusted life years, each
a year lived in full health), or about
US\$ 5,050 for one.

If every later year looks like this one and the
clinic goes on paying, a QALY always costs about
US\$ 5,040, and the only return is feeling
better. The doctor suggests paying for one year, US\$ 252
in the model, and gaining 0.050 QALYs a year for
twenty years. That gives one whole QALY for US\$ 252, if nobody dies
and the good feeling outlives the exercise.

The two answers are twenty times apart and neither follows from the data, because
the trial counted costs for one year and followed people for three at most. We
need a **model**, a set of assumptions written so precisely that a computer can
follow them and a colleague can quarrel with them.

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
trial$offered <- trial$arm == "programme"
extra_cost <- coef(lm(cost ~ offered, trial))[[2]]
extra_qaly <- coef(lm(qaly ~ offered + u_0, trial))[[2]]
round(c(cost = extra_cost, qaly = extra_qaly,
        per_qaly = extra_cost / extra_qaly), 3)
```

        cost     qaly per_qaly 
     252.501    0.050 5053.437 

{{% /lectures/code %}}

## A tree is enough for one year

Over one year, a patient has a heart attack or does not. Picture a road that
forks. At a square we choose the way and at a circle chance chooses, and each road
ends in a bill. This drawing is a **decision tree**.

The chance of an attack within a year is
9.5% without the programme and
6.9% with it.

<figure id="fig-tree">
<img src="figures/fig-tree-1.svg" alt="A tree that splits from a square into the programme and usual care, and then at a circle into heart attack or no attack. With the programme the chance of an attack is 6.9 percent and the expected extra cost US$ 309. With usual care it is 9.5 percent and US$ 78." loading="lazy">
<figcaption>Figure 1: One year as a tree, with each bill in US$ of 2022. From a simulated trial.</figcaption>
</figure>

To read a tree, weigh each bill by the chance of getting there, and add up.

{{% lectures/walkthrough id="1" %}}
What does one year cost, with the programme and without?
<!--slot-->

1.  Of 10,000 patients on the programme, 695 have an attack. Each
    patient costs US\$ 252, and an attack US\$ 816 more.

    10,000 × 252 + 695 × 816 =
    3,087,120

    3,087,120 / 10,000 = 309 each

2.  With usual care only attacks cost extra, and 952 have one.

    952 × 816 / 10,000 =
    78 each

    309 − 78 =
    231

{{% lectures/result %}}

One year of the programme costs
US\$ 231 more per patient
and prevents 26 attacks among 1,000 people.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$E = p A + (1 - p) N$$

\(E\) is the average bill, \(p\) the chance of an attack, \(A\) the bill with an
attack and \(N\) without.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

In year two the tree breaks. Somebody who had no attack can have one next year,
so a new tree grows on that branch. With two possibilities a year, after 45
years there are more than 35 million million ends.

{{% lectures/code %}}

``` r
p_attack <- 1 - exp(-base$rate_event *
                    c(usual = 1, programme = base$hr_event))
paid <- c(usual = 0, programme = base$c_programme)
expected <- paid + p_attack * base$c_event
round(rbind(p_attack, expected), 3)
```

              usual programme
    p_attack  0.095     0.069
    expected 77.653   308.687

``` r
library(ggplot2)
branch <- data.frame(
  x = c(0, 0, 2, 2, 2, 2), y = c(0, 0, 1, 1, -1, -1),
  xend = c(2, 2, 4, 4, 4, 4),
  yend = c(1, -1, 1.55, 0.45, -0.45, -1.55))
pc <- sprintf("%.1f%%", 100 * c(p_attack, 1 - p_attack))
ends <- c(base$c_programme + base$c_event, base$c_programme,
          base$c_event, 0)
says <- data.frame(
  x = c(0.8, 0.8, 2.95, 2.95, 2.95, 2.95),
  y = c(0.85, -0.85, 1.65, 0.3, -0.3, -1.65),
  label = c("Programme", "Usual care",
            paste(c("Attack", "No attack"), pc[c(2, 4)]),
            paste(c("Attack", "No attack"), pc[c(1, 3)])))
ggplot() +
  geom_segment(aes(x, y, xend = xend, yend = yend), branch) +
  geom_text(aes(x, y, label = label), says) +
  annotate("point", x = 0, y = 0, shape = 15, size = 6) +
  annotate("point", x = 2, y = c(1, -1), shape = 21, size = 6,
           fill = "white") +
  annotate("text", x = 2.1, y = c(2.05, -2.05),
           label = paste0(c("With", "Without"), ": US$ ",
                          round(expected[c(2, 1)]),
                          " expected")) +
  annotate("text", x = 4.1, y = c(1.55, 0.45, -0.45, -1.55),
           hjust = 0, label = paste("US$", prettyNum(ends, ","))) +
  coord_cartesian(xlim = c(0, 4.9)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Three states and no memory

Picture a board game with three squares instead, one for stable, one for alive
after a heart attack and one for dead. Each patient is a piece on one of them. Once
a year dice are thrown and some pieces move.

<figure id="fig-states">
<img src="figures/fig-states-1.svg" alt="Three boxes. Stable has an arrow to After a heart attack and an arrow to Dead. After a heart attack has an arrow to Dead. Each living state also has a loop for staying. No arrow leads back." loading="lazy">
<figcaption>Figure 2: Three states, and the moves of one year.</figcaption>
</figure>

Each square is a **state**, and the game is a **Markov model**.[^1] A
**cohort**, a group who start together, plays it, and we work out what share
stands on each square. So the thousand patients of the title do not exist.

The model has **no memory**, so an attack last month and one ten years ago are
the same to it. That is wrong in medicine, and it is the price of a model that fits
on a page. The dice do change, as everybody gets older and when the programme
stops.

The dice need numbers, and it is easy to get them wrong. A **rate** counts events
for each unit of time watched. Ours, 0.1 a year,
means 10 attacks in every 100 years of watching patients.
At that rate the chance of an attack within one year is
9.5%, a little under
10%. Within three years it is
25.9%, well under 30%,
because whoever has had a first attack is no longer waiting for one.

{{% lectures/deeper %}}
A rate is not a chance, and two ways to leave
<!--slot-->

A **rate** counts events for each unit of time at risk, such as a patient-year,
one patient watched for one year, and can be any size. A
**probability**, or chance, is the share of people who have the event within a
period, and stays between 0 and 1.

Follow 1,000 people with a rate of 0.1 a year.
The queue of people still waiting shrinks even within a year, so the yearly chance
is 9.5%, not 10%. In the first year 95 of 1,000 have
an attack. In the second, 86 of the 905 left.
In the third, 78 of 819. Together that is
259, not 300.

If a rate \(r\) stays the same for a time <span class="lc-nowrap">\(t\),</span> the chance is one minus the
chance of getting through without the event:

$$p = 1 - e^{-rt}$$

Never multiply or divide a chance to change the length of a period. Go through
the rate.[^2]

There is also competition from other causes of death. A stable patient who dies
of something else first never has the attack, so the two **compete**. So we add the two rates, turn the
sum into the chance of leaving at all, and share that chance out in proportion to
the rates. This holds while both rates stay the same through the year.

For the death rate we take the **life table** of Indonesia in 2019 from the World
Health Organization.[^3] It gives the deaths per person-year, <span class="lc-nowrap">\(m\),</span> at each
age, for everybody. Our patients are heart patients, so we assume that they die
1.3 times as fast. At age 55:

With death competing, the chance of an attack falls a little, from
0.0952 to
0.0945. It matters more at 85 than at 55.

{{% lectures/code %}}

``` r
lifetable <- subset(read.csv("../../data/lifetable.csv"),
                    sex == "both")
m <- lifetable$m[lifetable$age == 55]
attack_rate <- base$rate_event
death_rate <- m * base$smr_stable # death without an attack
out <- attack_rate + death_rate
leave <- 1 - exp(-out)
c(attack_alone = 1 - exp(-attack_rate), leave = leave,
  attack = leave * attack_rate / out,
  death = leave * death_rate / out)
```

    attack_alone        leave       attack        death 
      0.09516258   0.10713376   0.09454216   0.01259160 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
arrows <- data.frame(x = c(1.7, 1.35, 4.65), y = c(2, 1.7, 1.7),
                     xend = c(3.9, 2.6, 3.4),
                     yend = c(2, 0.3, 0.3))
tip <- arrow(length = unit(0.3, "cm"), type = "closed")
boxes <- data.frame(x = c(1, 5, 3), y = c(2, 2, 0),
  label = c("Stable", "After a\nheart attack", "Dead"))
ggplot() +
  geom_segment(aes(x, y, xend = xend, yend = yend), arrows,
               arrow = tip) +
  annotate("curve", x = c(0.7, 4.7), xend = c(1.3, 5.3),
           y = c(2.3, 2.45), yend = c(2.3, 2.45), curvature = -1.6,
           arrow = tip) +
  annotate("text", x = c(1, 5), y = c(2.95, 3.1), label = "stays") +
  geom_label(aes(x, y, label = label), boxes,
             label.padding = unit(0.6, "lines")) +
  annotate("text", x = 2.8, y = 2.2,
           label = "attack, survived") +
  annotate("text", x = 1.8, y = 0.9, hjust = 1,
           label = "another cause,\nor a fatal attack") +
  annotate("text", x = 4.2, y = 0.9, hjust = 0, label = "dies") +
  coord_cartesian(xlim = c(0, 6), ylim = c(-0.4, 3.25)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
A rate is not a chance, and two ways to leave
{{% /lectures/then %}}
{{% /lectures/code %}}

## Twelve numbers go in

The model takes twelve numbers, six of them assumed.

<div class="table-scroll">

| Where from | What it tells the model |
|:-----------------------------------|:-----------------------------------|
| The simulated trial | how often attacks come (0.1 a year), what the programme does to that, how well people feel, what it costs |
| We assumed | how often an attack kills, how much faster heart patients die than others their age, life after an attack, yearly bills |
| A published tariff | the hospital bill for one attack |

</div>

The programme multiplies the attack rate by 0.72. This is a
**hazard ratio**, the rate with the programme divided by the rate without.
A **utility** says what a year in a state is worth, from 0 for dead
to 1 for full health
([How Much Is a Better Year?](/lectures/health-economics/outcomes/)).

{{% lectures/deeper %}}
Where each of the twelve numbers comes from
<!--slot-->

The model reads its inputs from [one file](/lectures/data/model-inputs.csv),
which says where each came from.

<div class="table-scroll">

| Input | Value | Where it comes from |
|:-----------------------|-----------------------:|:-----------------------|
| Heart attacks per patient-year, stable | 0.100 | simulated trial |
| Hazard ratio of the programme on attacks | 0.72 | simulated trial |
| Share of attacks that kill at once | 0.10 | assumed |
| Death rate, stable, times the life table | 1.3 | assumed |
| Death rate after an attack, times the life table | 3.0 | assumed |
| Utility, stable | 0.79 | simulated trial |
| Utility after an attack | 0.68 | assumed |
| Utility added while in the programme | 0.050 | simulated trial |
| Extra cost of a year in the programme | US\$ 252 | simulated trial, invented unit costs |
| Cost of a year, stable | US\$ 250 | assumed |
| Cost of a year after an attack | US\$ 600 | assumed |
| Hospital care for an attack | US\$ 816 | published tariff |

</div>

The tariff is Indonesia's case-based price of a heart attack in 2016,
Rp 12,118,800, taken from a published model,[^4] turned into dollars at
the 2022 rate of Rp 14,850 for a dollar and not raised for
inflation.

Can we rebuild the first input? We divide the attacks survived in usual care by
the years of follow-up, and allow for fatal ones, which hide among the deaths.

{{% lectures/code %}}

``` r
inputs <- read.csv("../../data/model-inputs.csv")
inputs[, c("name", "value", "source")]
```

              name  value  source
    1   rate_event   0.10   trial
    2     hr_event   0.72   trial
    3      p_fatal   0.10 assumed
    4   smr_stable   1.30 assumed
    5    smr_after   3.00 assumed
    6     u_stable   0.79   trial
    7      u_after   0.68 assumed
    8       u_gain   0.05   trial
    9  c_programme 252.00   trial
    10    c_stable 250.00 assumed
    11     c_after 600.00 assumed
    12     c_event 816.00  tariff

``` r
base <- setNames(as.list(inputs$value), inputs$name)
```

``` r
spending <- read.csv("../../data/spending.csv")
idn <- subset(spending, code == "IDN" & year == 2022)
rupiah <- 12118800 # one heart attack, from the published model
c(rate = idn$rate, dollars = rupiah / idn$rate)
```

          rate    dollars 
    14849.9000   816.0863 

``` r
usual_care <- subset(trial, arm == "usual")
survived <- with(usual_care, event == 1 &
                 (died == 0 | death_month > event_month))
patient_years <- sum(usual_care$event_month) / 12
c(attacks = sum(survived), patient_years = patient_years,
  rate = sum(survived) / patient_years / (1 - base$p_fatal))
```

          attacks patient_years          rate 
       30.0000000   332.6583333     0.1002029 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## One year, then forty-five

Take 1,000 stable people of 55 without the programme, and let one year pass.
Then 893 are still stable,
85 are alive after an attack and
22 are dead. Then comes the death
rate of age 56, and the same again, up to age 100. Each turn is a **cycle**, here
a year, and the record of where everybody stood is the **trace**.

{{% lectures/deeper %}}
The model year by year, in a table and in code
<!--slot-->

The moves of one year make a table, the **transition matrix**: each row is where
a patient starts, each column where they are a year later.

{{% lectures/table %}}
<div class="table-scroll">

| Out of 1,000    | Stable | After an attack |  Dead |
|:----------------|-------:|----------------:|------:|
| Stable          |    893 |              85 |    22 |
| After an attack |      0 |             970 |    30 |
| Dead            |      0 |               0 | 1,000 |

</div>
<!--slot-->
Where 1,000 people aged 55 are a year later, row by row.
{{% /lectures/table %}}

Each row adds up to 1,000, because everybody has to be somewhere.

Counting who is alive at the start of each year gives too many years lived, and
at the end too few.

The mean of the two counts is the **half-cycle correction**.[^5] Money and
health that come later also count for less (the next section says why). What
happens in the middle of year \(t\) gets the weight
<span class="lc-nowrap">\(1 / 1.03^{\,t - 0.5}\).</span> Discounting sits inside the model, because a total has
forgotten when things happened.

The start at 55 is close to the trial's mean age of 54.
In the code, one function returns the transition matrix for a year, and `%*%`
multiplies the numbers in each state by it. The whole model follows the cohort,
keeps each year's attacks, fatal ones included, halves the
cycles, prices each year, discounts and sums. A second function runs
it twice and subtracts.

Later chapters load all this from [model.R](/lectures/data/model.R). We load that
copy under another name and ask whether it says what ours says. It does.

The difference in cost divided by the difference in QALYs is the **incremental
cost-effectiveness ratio**, or ICER. With \(C\) for cost and \(Q\) for QALYs,
with the programme (1) and without (0):

$$\text{ICER} = \frac{C_1 - C_0}{Q_1 - Q_0}$$

{{% lectures/code %}}

``` r
mid <- (usual$trace[-1, ] + usual$trace[-46, ]) / 2
c(at_start = sum(usual$trace[-46, 1:2]),
  at_end = sum(usual$trace[-1, 1:2]),
  in_between = sum(mid[, 1:2]))
```

      at_start     at_end in_between 
      16.20820   15.20823   15.70822 

``` r
run_model <- function(p = base, programme = FALSE, years = 3,
                      start = 55, stop = 100, discount = 0.03) {
  cohort <- follow(p, programme, years, start, stop)
  trace <- cohort$trace
  events <- cohort$events
  cycles <- stop - start
  mid <- (trace[-1, ] + trace[-(cycles + 1), ]) / 2
  alive <- mid[, 1] + mid[, 2]
  treated <- programme * (seq_len(cycles) <= years)
  weight <- 1 / (1 + discount)^(seq_len(cycles) - 0.5)
  cost <- mid[, 1] * p$c_stable + mid[, 2] * p$c_after +
    events * p$c_event + treated * alive * p$c_programme
  qaly <- mid[, 1] * p$u_stable + mid[, 2] * p$u_after +
    treated * alive * p$u_gain
  list(cost = sum(weight * cost), qaly = sum(weight * qaly),
       life_years = sum(alive), trace = trace, events = events,
       yearly_cost = cost)
}
compare <- function(p = base, ...) {
  with_it <- run_model(p, programme = TRUE, ...)
  without <- run_model(p, programme = FALSE, ...)
  c(cost = with_it$cost - without$cost,
    qaly = with_it$qaly - without$qaly)
}
```

``` r
shared <- new.env()
source("../../data/model.R", local = shared, chdir = TRUE)
all.equal(run_model(programme = TRUE),
          shared$run_model(programme = TRUE))
```

    [1] TRUE

``` r
all.equal(run_model(), shared$run_model())
```

    [1] TRUE

``` r
all.equal(compare(years = 5), shared$compare(years = 5))
```

    [1] TRUE

{{% /lectures/code %}}
{{% /lectures/deeper %}}

We run the model twice from age 55, without the programme and with three years of
it, after which its effect stops. Three years in,
774 of 1,000 are still stable with the
programme and 712 without.

<figure id="fig-trace">
<img src="figures/fig-trace-1.svg" alt="Three panels over 45 years. Stable falls steadily from 1,000 to nearly none. After an attack rises to about 420 near year 10 and then falls. Dead rises to nearly 1,000. The programme and usual care lines lie close together, apart mostly in the first ten years." loading="lazy">
<figcaption>Figure 3: Where 1,000 people aged 55 end up, year by year. Dotted: the programme ends. Model; inputs partly from a simulated trial.</figcaption>
</figure>

The lines in <a href="#fig-trace" class="quarto-xref">Figure 3</a> nearly lie on each other, because the effect is small. The
gap between them shows more.

<figure id="fig-gap">
<img src="figures/fig-gap-1.svg" alt="Over 45 years, the difference in stable people climbs to about 60 more by year 3 and then shrinks towards zero. The difference in people after an attack mirrors it below zero. The difference in deaths stays small and negative." loading="lazy">
<figcaption>Figure 4: Programme minus usual care: the lead melts. Model, inputs partly from a simulated trial.</figcaption>
</figure>

The programme's lead is largest when it stops, and then melts. Most of what we buy is delay, which is
still worth something.

{{% lectures/takeaway %}}

In three years the programme prevents 64 attacks among the thousand,
and over the whole life only 16, because those spared run the usual
risk again.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
transition <- function(m, treated, p = base) {
  rate <- p$rate_event * if (treated) p$hr_event else 1
  out <- rate + m * p$smr_stable
  leave <- 1 - exp(-out)
  attack <- leave * rate / out
  survive <- attack * (1 - p$p_fatal)
  die <- 1 - exp(-m * p$smr_after)
  move <- rbind(stable = c(1 - leave, survive, leave - survive),
                after  = c(0, 1 - die, die),
                dead   = c(0, 0, 1))
  colnames(move) <- rownames(move)
  list(move = move, attack = attack)
}
```

``` r
year1 <- transition(m, treated = FALSE)
round(year1$move, 4)
```

           stable  after   dead
    stable 0.8929 0.0851 0.0220
    after  0.0000 0.9697 0.0303
    dead   0.0000 0.0000 1.0000

``` r
rowSums(year1$move)
```

    stable  after   dead 
         1      1      1 

``` r
cohort <- c(stable = 1000, after = 0, dead = 0)
round(cohort %*% year1$move, 1)
```

         stable after dead
    [1,]  892.9  85.1   22

``` r
follow <- function(p = base, programme = FALSE, years = 3,
                   start = 55, stop = 100) {
  cycles <- stop - start
  now <- c(stable = 1, after = 0, dead = 0)
  trace <- matrix(now, cycles + 1, 3, byrow = TRUE,
                  dimnames = list(NULL, names(now)))
  events <- numeric(cycles)
  for (t in 1:cycles) {
    m <- lifetable$m[findInterval(start + t - 1, lifetable$age)]
    year <- transition(m, programme && t <= years, p)
    events[t] <- now[["stable"]] * year$attack
    now[] <- drop(now %*% year$move)
    trace[t + 1, ] <- now
  }
  list(trace = trace, events = events)
}
```

``` r
usual <- follow()
offered <- follow(programme = TRUE)
round(1000 * usual$trace[1:4, ])
```

         stable after dead
    [1,]   1000     0    0
    [2,]    893    85   22
    [3,]    797   158   44
    [4,]    712   222   67

``` r
round(1000 * offered$trace[1:4, ])
```

         stable after dead
    [1,]   1000     0    0
    [2,]    918    62   20
    [3,]    843   117   40
    [4,]    774   166   60

{{% lectures/then %}}
The model year by year, in a table and in code
{{% /lectures/then %}}

``` r
states <- c("Stable", "After an attack", "Dead")
long <- data.frame(
  year = rep(0:45, 6),
  people = 1000 * c(offered$trace, usual$trace),
  state = factor(rep(rep(states, each = 46), 2), states),
  arm = rep(c("Programme", "Usual care"), each = 3 * 46))
ggplot(long, aes(year, people, colour = arm, linetype = arm)) +
  geom_vline(xintercept = 3, linetype = "dotted") +
  geom_line(linewidth = 0.8) +
  facet_wrap(~state, ncol = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(breaks = c(0, 500, 1000)) +
  labs(x = "Years from age 55", y = "People of 1,000",
       colour = NULL, linetype = NULL)
```

``` r
gap <- data.frame(
  year = rep(0:45, 3),
  people = 1000 * c(offered$trace - usual$trace),
  state = factor(rep(states, each = 46), states))
ggplot(gap, aes(year, people, colour = state,
                linetype = state)) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 3, linetype = "dotted") +
  geom_line(linewidth = 1) +
  annotate("text", x = 9, y = 56, hjust = 0,
           label = "programme ends") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00",
                                 "#161c26")) +
  labs(x = "Years from age 55", y = "Difference per 1,000",
       colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## The answer for a whole life

Now each year in each state gets its cost and its utility. What comes later,
money or health, counts for less today, by 3% a year, as Indonesia's guideline of
2017 asks.[^6] This is **discounting**
([What Does It Cost?](/lectures/health-economics/costs/)).

{{% lectures/table %}}
<div class="table-scroll">

| Per patient   | Programme | Usual care | Extra |
|:--------------|----------:|-----------:|------:|
| Cost (US\$)   |     5,994 |      5,392 |   602 |
| QALYs         |     9.133 |      8.850 | 0.283 |
| Years of life |     15.91 |      15.71 |  0.20 |

</div>
<!--slot-->
In US\$ of 2022. Cost and QALYs are discounted.
{{% /lectures/table %}}

The extra cost divided by the extra QALYs is the price of one more QALY, the
**incremental cost-effectiveness ratio** or ICER.

{{% lectures/keynumber %}}
US\$ 2,128
<!--slot-->

for one more QALY over a whole life.

{{% /lectures/keynumber %}}

Whether that is good value depends on what a QALY may cost. One yardstick is
Indonesia's gross domestic product (GDP) a head, US\$ 4,731,
which is what the country produces in a year for each person. Another is what
Woods and others estimate the health system gives up elsewhere when it spends,
at
US\$ 662 to 2,413 a QALY, a
rough figure carried over from a British estimate.[^7] Our price is well
under the first and near the top of the second
([Is It Worth It?](/lectures/health-economics/comparison/)).

{{% lectures/code %}}

``` r
with_it <- run_model(programme = TRUE)
without <- run_model()
both <- rbind(programme = unlist(with_it[1:3]),
              usual = unlist(without[1:3]))
both <- rbind(both, difference = both[1, ] - both[2, ])
data.frame(cost = round(both[, "cost"]),
           qaly = round(both[, "qaly"], 3),
           life_years = round(both[, "life_years"], 2))
```

               cost  qaly life_years
    programme  5994 9.133      15.91
    usual      5392 8.850      15.71
    difference  602 0.283       0.20

``` r
round(c(one_gdp_a_head = idn$gdp_usd,
        woods_low = 0.14 * idn$gdp_usd,
        woods_high = 0.51 * idn$gdp_usd))
```

    one_gdp_a_head      woods_low     woods_high 
              4731            662           2413 

{{% /lectures/code %}}

## Year two, year twenty

The director asked about year twenty, so we see what stopping the count early
does to the price.

<figure id="fig-horizon">
<img src="figures/fig-horizon-1.svg" alt="A falling curve. Counting 3 years the ratio is about US$ 4,000 per QALY, at 10 years about 2,700, and it levels off near 2,100 by 30 years. A dashed line lies at 4,731, and a shaded band runs from 662 to 2,413." loading="lazy">
<figcaption>Figure 5: The longer we count, the cheaper a QALY (US$ of 2022). Model, inputs partly from a simulated trial.</figcaption>
</figure>

Stop after three years and a QALY costs US\$ 3,983,
above the range of Woods. By
15 years the
price has dipped under the top of that range. The programme is paid for early and
pays back over decades. Prevention needs a long **time horizon**, the time that a
model covers.

{{% lectures/code %}}

``` r
horizon <- c(3, 5, 10, 15, 20, 30, 45)
so_far <- sapply(horizon, function(h) compare(stop = 55 + h))
by_horizon <- data.frame(years = horizon,
  per_qaly = so_far["cost", ] / so_far["qaly", ])
round(by_horizon)
```

      years per_qaly
    1     3     3983
    2     5     3431
    3    10     2708
    4    15     2385
    5    20     2229
    6    30     2134
    7    45     2128

``` r
ggplot(by_horizon, aes(years, per_qaly)) +
  annotate("rect", xmin = -Inf, xmax = Inf, alpha = 0.15,
           ymin = 0.14 * idn$gdp_usd, ymax = 0.51 * idn$gdp_usd) +
  geom_hline(yintercept = idn$gdp_usd, linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(size = 2.5) +
  annotate("text", x = 45, y = idn$gdp_usd + 250, hjust = 1,
           label = "one GDP a head") +
  annotate("text", x = 45, y = 1100, hjust = 1,
           label = "Woods and others: 14% to 51% of it") +
  scale_x_continuous(breaks = horizon[-2]) +
  scale_y_continuous(limits = c(0, 5200)) +
  labs(x = "Years counted from age 55",
       y = "US$ per QALY")
```

{{% /lectures/code %}}

## Where the gain comes from

Now switch one effect off and run it all again.

{{% lectures/table %}}
<div class="table-scroll">

| Effects switched on | Extra QALYs | US\$ per QALY |
|:--------------------|------------:|--------------:|
| Both                |       0.283 |         2,128 |
| Feeling better only |       0.139 |         5,040 |
| Fewer attacks only  |       0.144 |         4,195 |

</div>
<!--slot-->
Each effect alone is much dearer.
{{% /lectures/table %}}

With feeling better alone, we are back at the trial's first year. Avoided attacks add
0.144 QALYs
and take US\$ 98 off
the bill, much of it long after the paying has stopped.

We know the effect on attacks poorly. The hazard ratio is
0.72, with plausible values from
0.45 to 1.14 (a 95%
confidence interval). That includes 1, no effect on attacks, and then a QALY costs
US\$ 5,040, above both yardsticks.

"Three years," says the doctor. "Why not for life?"

A longer programme buys more QALYs, each dearer than the last, from
US\$ 2,036 a QALY for one year to 2,692
for life, because older patients have less life ahead. Nobody has watched decades
of exercise.

{{% lectures/code %}}

``` r
worlds <- list(
  both = base,
  feeling_better_only = replace(base, "hr_event", 1),
  fewer_attacks_only = replace(base, "u_gain", 0))
parts <- t(sapply(worlds, compare))
round(cbind(parts, per_qaly = parts[, 1] / parts[, 2]), 3)
```

                           cost  qaly per_qaly
    both                601.995 0.283 2128.392
    feeling_better_only 699.701 0.139 5040.000
    fewer_attacks_only  601.995 0.144 4194.713

``` r
library(survival)
ratio_of <- function(months, happened) {
  fit <- coxph(Surv(months, happened) ~ offered, data = trial)
  summary(fit)$conf.int[1, c(1, 3, 4)]
}
hazards <- rbind(
  attack_or_death = ratio_of(trial$event_month, trial$event),
  death = ratio_of(trial$death_month, trial$died))
round(hazards, 2)
```

                    exp(coef) lower .95 upper .95
    attack_or_death      0.72      0.45      1.14
    death                0.74      0.38      1.44

``` r
lengths <- c(1, 3, 5, 45)
by_length <- sapply(lengths, function(y) compare(years = y))
round(data.frame(years = lengths, cost = by_length["cost", ],
  qaly = by_length["qaly", ],
  per_qaly = by_length["cost", ] / by_length["qaly", ]), 3)
```

      years     cost  qaly per_qaly
    1     1  207.809 0.102 2036.305
    2     3  601.995 0.283 2128.392
    3     5  967.910 0.437 2212.604
    4    45 2842.015 1.056 2691.783

{{% /lectures/code %}}

## Trying to catch the model out

A model can run without error and still be nonsense. Ours passes three easy
tests. Everybody is somewhere every year, a programme with no effect costs money
for nothing, and without heart disease people live as long as other Indonesians.

The hardest test is against people, and asks how many in the trial had an attack
or died by year three, allowing for those not watched that long
([After the Trial Ends](/lectures/health-economics/survival/)).

{{% lectures/table %}}
<div class="table-scroll">

| Usual care, by year 3 | Trial | 95% interval | Model |
|:----------------------|------:|-------------:|------:|
| Attack or death       | 28.1% | 20.5 to 35.0 | 28.8% |
| Death                 | 13.5% |  7.8 to 18.9 |  6.7% |

</div>
<!--slot-->
The model against the simulated trial.
{{% /lectures/table %}}

First events agree, but the attack rate came from this same trial. Deaths are a
real test, and **the model fails it**: in usual care it has
6.7% dead, below the whole interval around the trial's
13.5%.

The failure may matter. We assumed that heart patients die
1.3 times as fast as others their age, which may be too low. With
that figure tripled the model's deaths come close to the trial's, and a QALY then
costs US\$ 3,049, because someone who
dies of something else cannot be spared an attack. Doubling the assumption for
after an attack as well gives 2,467. Both prices
lie above the range of Woods and under one GDP a head.

A serious analyst would **recalibrate** the inputs until the model
matches what was seen. We leave it as built, because the course uses it, and
report the failure.

{{% lectures/deeper %}}
The easy tests, and why too few die
<!--slot-->

The trial's figures for year three are Kaplan-Meier estimates, which allow for
patients not watched that long. Of the easy tests, the first asks whether
everybody is somewhere: the shares of every year must add up to one.

A programme with no effect on attacks and none on how people feel should only
cost money.

With no attacks and no extra death rate, our patients are ordinary Indonesians of
55, with 22.8
years to live. Heart patients get 15.7, which is
7.1 years
fewer, as we assumed they would.

Why do too few die? Everybody starts at 55, but that explains little: averaged
over the trial's ages, the life table's death rate is only
9%
higher. The life table may not suit these patients, and the assumed factor of
1.3 may be too low. After a survived attack the gap is wider: in
the trial 15 of 54 such patients died,
0.20 deaths a year of follow-up,
against 0.03 in the model.

Those are few deaths, but the published model behind our tariff also uses higher
chances of death in its heart attack state.

With the programme, the model has 22.6% with an attack or death
against the trial's 21.9%, and 6.0% dead
against 10.2%. That last one lies inside the trial's interval,
5.1 to
15.0%.

Three years also say little about later decades, and a recalibration must be
reported: what was changed, and why. The quick test in full:

{{% lectures/table %}}
<div class="table-scroll">

| Death factors           | Dead at year three | US\$ per QALY |
|:------------------------|-------------------:|--------------:|
| As built                |               6.7% |         2,128 |
| After an attack doubled |               7.4% |         1,928 |
| Stable tripled          |              13.0% |         3,049 |
| Both                    |              13.6% |         2,467 |

</div>
<!--slot-->
Usual care, with higher death factors.
{{% /lectures/table %}}
{{% lectures/code %}}

``` r
range(rowSums(with_it$trace))
```

    [1] 1 1

``` r
useless <- replace(base, c("hr_event", "u_gain"), list(1, 0))
round(compare(useless), 3)
```

       cost    qaly 
    699.701   0.000 

``` r
general <- replace(base, c("rate_event", "smr_stable"),
                   list(0, 1))
m_age <- lifetable$m[findInterval(55:99, lifetable$age)]
alive <- c(1, exp(-cumsum(m_age))) # share alive at each birthday
c(model = run_model(general)$life_years,
  life_table = sum(alive[-1] + alive[-46]) / 2,
  heart_patients = without$life_years)
```

             model     life_table heart_patients 
          22.83483       22.83483       15.70822 

``` r
after <- subset(trial, event == 1 &
                (died == 0 | death_month > event_month))
years_after <- sum(after$death_month - after$event_month) / 12
round(c(patients = nrow(after), deaths = sum(after$died),
        per_year = sum(after$died) / years_after), 2)
```

    patients   deaths per_year 
        54.0     15.0      0.2 

``` r
round(base$smr_after * m, 2) # the model's rate at age 55
```

    [1] 0.03

``` r
theirs <- c(age_55 = 0.050, age_65 = 0.131, age_75 = 0.326)
ours <- 1 - exp(-base$smr_after *
                lifetable$m[lifetable$age %in% c(55, 65, 75)])
round(rbind(theirs, ours), 3)
```

           age_55 age_65 age_75
    theirs   0.05  0.131  0.326
    ours     0.03  0.070  0.169

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
three_years <- function(months, happened) {
  fit <- survfit(Surv(months, happened) ~ arm, data = trial)
  s <- summary(fit, times = 36, extend = TRUE)
  data.frame(arm = c("programme", "usual"), trial = 1 - s$surv,
             low = 1 - s$upper, high = 1 - s$lower)
}
first <- three_years(trial$event_month, trial$event)
first$model <- 1 - c(with_it$trace[[4, "stable"]],
                     without$trace[[4, "stable"]])
deaths <- three_years(trial$death_month, trial$died)
deaths$model <- c(with_it$trace[[4, "dead"]],
                  without$trace[[4, "dead"]])
checks <- rbind(first, deaths)
checks[-1] <- round(checks[-1], 3)
cbind(event = rep(c("attack or death", "death"), each = 2),
      checks)
```

                event       arm trial   low  high model
    1 attack or death programme 0.219 0.148 0.283 0.226
    2 attack or death     usual 0.281 0.205 0.350 0.288
    3           death programme 0.102 0.051 0.150 0.060
    4           death     usual 0.135 0.078 0.189 0.067

``` r
stable <- 3 * base$smr_stable
attacked <- 2 * base$smr_after
tries <- list(as_built = base,
  after_doubled = replace(base, "smr_after", attacked),
  stable_tripled = replace(base, "smr_stable", stable),
  both = replace(base, c("smr_stable", "smr_after"),
                 list(stable, attacked)))
tried <- t(sapply(tries, function(p) {
  x <- compare(p)
  c(dead_3y = run_model(p)$trace[[4, "dead"]],
    per_qaly = x[["cost"]] / x[["qaly"]])
}))
round(tried, 3)
```

                   dead_3y per_qaly
    as_built         0.067 2128.392
    after_doubled    0.074 1927.559
    stable_tripled   0.130 3048.997
    both             0.136 2467.266

{{% lectures/then %}}
The easy tests, and why too few die
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the model leaves out

- **Three states.** No stroke, no heart failure.
- **One attack.** A second one, its bill and its harm are not counted.
- **A borrowed hazard ratio.** The 0.72 was measured on attack *or
  death*, and is used on attacks alone. The trial's ratio for death itself,
  0.74 (0.38 to
  1.44), goes unused.
- **The effect stops with the programme.** It might linger, or fade sooner.
- **Other deaths do not change.** Lives are saved only by preventing attacks.
- **Perhaps counted twice.** The trial's extra QALYs and costs may already hold
  part of what avoided attacks give and save.
- **One kind of patient.** Everybody starts at 55, men and women together.

## Under the four words

In a model built on a **simulated** trial, assumptions and a published tariff,
three years of the programme cost US\$ 602 more per patient
over a lifetime and gain 0.283 QALYs. That is
US\$ 2,128 of 2022 for each, under one GDP a head and near the
top of the range of Woods, provided that attacks are prevented and decades are
counted. The trial is make-believe and every input was taken as exact, so we cannot say
how sure we are.

One check failed, and the reply says so. The model lets too few patients die, and a
quick repair lifts the price above the range of Woods.

[^1]: Siebert, U., Alagoz, O., Bayoumi, A. M., Jahn, B., Owens, D. K., Cohen,
    D. J., & Kuntz, K. M. (2012). State-transition modeling: a report of the
    ISPOR-SMDM modeling good research practices task force-3. *Value in Health*,
    15(6), 812--820. <https://doi.org/10.1016/j.jval.2012.06.014>. Guidance; we read
    the abstract.

[^2]: Gidwani, R., & Russell, L. B. (2020). Estimating transition probabilities
    from published evidence: a tutorial for decision modelers. *PharmacoEconomics*,
    38(11), 1153--1164. <https://doi.org/10.1007/s40273-020-00937-z>. It also covers
    the harder case of several competing moves when only probabilities are published.

[^3]: World Health Organization. *Global Health Observatory: life tables,
    Indonesia, 2019*.
    <https://www.who.int/data/gho/data/themes/mortality-and-global-health-estimates>.
    Our copy is [lifetable.csv](/lectures/data/lifetable.csv).

[^4]: Dewi, P. E. N., Thavorncharoensap, M., & Rahajeng, B. (2024). Cost--utility
    analysis of using high-intensity statin among post-hospitalized acute coronary
    syndrome patients. *The Egyptian Heart Journal*, 76(1), 47.
    <https://doi.org/10.1186/s43044-024-00478-2>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^5]: Alarid-Escudero, F., Krijkamp, E., Enns, E. A., Yang, A., Hunink, M. G. M.,
    Pechlivanoglou, P., & Jalal, H. (2023). An introductory tutorial on cohort
    state-transition models in R using a cost-effectiveness analysis example.
    *Medical Decision Making*, 43(1), 3--20.
    <https://doi.org/10.1177/0272989X221103163>. A good next step, in base R. It uses
    a different correction within the cycle, Simpson's rule.

[^6]: Chavarina, K. K., Faradiba, D., Sari, E. N., Wang, Y., &
    Teerawattananon, Y. (2023). Health economic evaluations for Indonesia: a
    systematic review assessing evidence quality and adherence to the Indonesian
    Health Technology Assessment (HTA) Guideline. *The Lancet Regional Health -
    Southeast Asia*, 13, 100184. <https://doi.org/10.1016/j.lansea.2023.100184>

[^7]: Woods, B., Revill, P., Sculpher, M., & Claxton, K. (2016). Country-level
    cost-effectiveness thresholds: initial estimates and the need for further
    research. *Value in Health*, 19(8), 929--935.
    <https://doi.org/10.1016/j.jval.2016.02.017>
