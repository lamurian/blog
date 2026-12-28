---
title: The Vote
description: >-
  The council votes on home visits for a simulated district, and one hand stays
  down for good reasons. We put the whole course on one sheet, ask what a year
  could tell us, keep twelve questions, and go back to the first folder.
date: 2025-01-04T00:00:00.000Z
weight: 220
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/practice/
  - /lectures/health-system/practice/slide/
params:
  kind: lecture
---


Hands go up round the council table. The district, its council and the people
in this scene are **invented**, and the adults they are voting about are
**simulated**, made by computer.

The adviser counts eight. The ninth hand stays flat on the table, on top of the
two pages. It is the director's.

"You are against?" says the adviser.

"I read both pages," says the director. "Twice."

The motion is the one in [the brief](/lectures/health-systems/brief/): nurses
and volunteers visit people at home, poorest villages first, for a year, with
written rules for changing to less salt in food. There is US\$ 60,000 a year
(invented).

{{% lectures/code %}}

``` r
# loads the simulated district and the course's model
source("../files/policy.R", chdir = TRUE)
actors <- read.csv("../files/actors.csv")     # invented
staff <- read.csv("../files/staff.csv")       # simulated
heart <- read.csv("../../data/heart.csv")     # real patients
high <- people[people$high, ]
controlled <- sum(high$treated == 1 & high$sbp < 140 &
                    high$dbp < 90)
```

``` r
# As in the brief: forty runs, and one run without a policy
# for each seed, used for every option.
seeds <- 1:40
now <- lapply(seeds, function(k) follow(0, seed = k))
dead <- function(d, by = 20) sum(d <= by, na.rm = TRUE)
run <- function(option, s = settings) {
  r <- reach_of(option, s)
  each <- sapply(seeds, function(k) {
    new <- follow(r$drop, s, seed = k)
    gain <- years_lived(new) - years_lived(now[[k]])
    c(deaths = dead(now[[k]]) - dead(new),
      first = dead(now[[k]], 1) - dead(new, 1),
      years = sum(gain),
      poorest = sum(gain[people$wealth == 1]))
  })
  list(cost = r$cost, who = r$helped, helped = sum(r$helped),
       mean = rowMeans(each))
}
change <- function(...) modifyList(settings, list(...))
tablets <- run("tablets")
visits <- run("visits")
salt <- run("salt")
leave <- run("visits", change(reach = 0.4))  # nurses leave
weak <- run("visits", change(visit = 3.2))   # visits work less
refuse <- run("salt", change(grams = 0.3))   # makers cut little
double <- run("salt", change(grams = 2))     # they cut twice

m <- function(x) x$mean[["deaths"]]
grid <- rbind(c(m(tablets), m(visits), m(salt)),
              c(m(tablets), m(leave), m(salt)),
              c(m(tablets), m(weak), m(salt)),
              c(m(tablets), m(visits), m(refuse)),
              c(m(tablets), m(visits), m(double)))
colnames(grid) <- c("tablets", "visits", "salt")
worst <- apply(apply(grid, 1, max) - grid, 2, max) # regret
round(worst)
```

    tablets  visits    salt 
         72      17      48 

``` r
base <- sapply(now, dead)          # deaths without a policy
base1 <- sapply(now, dead, by = 1) # in the first year alone
share <- function(x)
  round(100 * x$mean[["poorest"]] / x$mean[["years"]])
```

``` r
# The small simulation of "The Nurse Decides", its rules kept:
# 4 visits owed a day, 45 minutes each, 27 minutes a patient.
year_of <- function(i, habit, found) {
  set.seed(2112 + i)
  here <- rbinom(300, staff$filled[i], 220 / 300)
  door <- rpois(300, staff$visits[i])
  time <- here * 420
  made <- floor(pmin(time, 180,
    pmax(habit * 180, time - door * 27)) / 45)
  sum(rbinom(300, made, found)) / 1200
}
set.seed(2112)
habit <- runif(72)
found <- runif(72, 0.6, 0.9)
reached <- mapply(year_of, 1:72, habit, found)
round(100 * range(reached))
```

    [1]  0 85

``` r
for_visits <- sum(actors$visits > 0)
against <- sum(actors$visits < 0)
served <- unique(people$village[visits$who])
left_out <- sum(people$high & !people$village %in% served)
adults <- sum(people$village %in% served)
never <- sum(visits$who & people$told == 0)
d_visits <- round(m(visits))
d_salt <- round(m(salt))
low <- round(m(refuse))
top <- round(m(double))
half_way <- (low + top) / 2
```

{{% /lectures/code %}}

## The whole course on one sheet

The adviser lays out eight steps.

{{% lectures/table id="tbl-steps" %}}

<div class="table-scroll">

| Step | What we found |
|:----------------|:------------------------------------------------------|
| [The problem](/lectures/health-systems/problem/) | 9 in 100 with high blood pressure have it under control |
| [Who stands where](/lectures/health-systems/actors/) | Visits: 12 of 20 actors for, 2 against |
| [The options](/lectures/health-systems/problem/) | Four, and US\$ 60,000 a year for one of them |
| [The weighing](/lectures/health-systems/tradeoffs/) | Three people, three sets of weights, three winners |
| [The model](/lectures/health-systems/microsimulation/) | Deaths put off in 20 years: visits 59, salt 38, tablets 4 |
| [The futures](/lectures/health-systems/robust/) | Worst regret in five futures: visits 17, salt 48 |
| [The door](/lectures/health-systems/implementation/) | One rule, 72 centres: 0 to 85 of 100 owed visits arrive |
| [The advice](/lectures/health-systems/brief/) | Two pages: visits for a year, four reasons to change |

</div>

<!--slot-->
Table 1: Actors are invented. Deaths, regret and centres are simulated.
{{% /lectures/table %}}

**Regret** is what we lose if the future turns out so that another choice would
have been better. If we carry on as now, about 4,770 adults die
in those 20 years.

## The hand that stayed down

The director does not dispute one line of the sheet. "Read it for price."

{{% lectures/walkthrough id="1" %}}
What does each dollar put off?
<!--slot-->

1.  Visits cost US\$ 58,954 a year and put off 59
    deaths. Divide.

    58,954 / 59 = US\$ 999
    a year for each death

2.  Less salt costs US\$ 20,399 and puts off 38.

    20,399 / 38 = US\$ 537

3.  Set one against the other.

    999 / 537 =
    1.9

{{% lectures/result %}}

For each dollar, less salt puts off nearly twice as many deaths. It also leaves
US\$ 39,601 a year unspent.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

"And that flatters you," says the director. Of the 4,211 people
to be visited, 3,170 were never told that their pressure is high. To
find them somebody measures in every house, among up to 16,809 adults.
**Our price for finding them is nothing.**

Salt needs no search. It reaches all 96 villages, also the
14 richer ones that visits skip, where
1,401 adults with high blood pressure live. It asks no nurse from
the far centres, many of which
[have too few](/lectures/health-systems/workforce/) already.

{{% lectures/walkthrough id="2" %}}
What price of finding would change the choice?
<!--slot-->

1.  Salt depends on the food makers. If they cut little, it puts off 11
    deaths. If they cut twice what we assumed, 76.

2.  The worst case for salt is a small cut: our regret is what visits would have
    done, minus 11. The worst case for visits is a double cut: 76 minus
    what visits do.

3.  The two regrets are equal when visits do as well as the point halfway.

    (11 + 76) / 2 = 43.5

4.  A price for finding means fewer people visited. At US\$ 4 a person, visits
    put off 45 deaths, still above halfway. At US\$ 5 they put off
    43, below it.

{{% lectures/result %}}

At about US\$ 5 more for each person, US\$ 19 in all, the
rule we used to defend visits points to salt instead.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}
<figure id="fig-price">
<img src="figures/fig-price-1.svg" alt="A line of deaths put off by visits falls from 59 with no cost of finding to 33 at 10 dollars a person. It crosses a dashed line at 43.5, halfway between salt if makers cut little, 11, and salt if they cut twice as much, 76, between 4 and 5 dollars." loading="lazy">
<figcaption>Figure 1: Each dollar spent on finding people is a dollar not spent on visits. Below the dashed line, the smallest-regret rule says salt. Simulated district, invented prices, 40 runs.</figcaption>
</figure>

The adviser has less to say back than you might like. No food maker has promised
a single gram. Visits lean a little more to the poor:
25 of every 100 years of life gained go to the poorest fifth,
against 22 with salt. And with the price as counted, visits have
the least to regret at worst, among five futures that we wrote ourselves. What
finding costs, nobody knows.

"Then find out in three villages," says the director, "before you promise
82."

Our answer, to start in waves and sign nothing long, is only half of one, since
a village that was promised visits will mind.

"Write down that I voted against," says the director, "and why." The records
officer does. The motion passes, eight to one. The council now knows what it will do.
It does not know who was right.

{{% lectures/code %}}

``` r
# the same visits, with a price for finding each person
extra <- c(2, 4, 5, 6, 8, 10)
dear <- sapply(extra, function(x)
  m(run("visits", change(c_visit = settings$c_visit + x))))
price <- data.frame(extra = c(0, extra),
                    deaths = c(m(visits), dear))
round(price)
```

      extra deaths
    1     0     59
    2     2     50
    3     4     45
    4     5     43
    5     6     40
    6     8     37
    7    10     33

``` r
library(ggplot2)
marks <- data.frame(
  y = c(top, half_way, low),
  text = c("Salt, makers cut twice as much", "Halfway",
           "Salt, makers cut little"))
ggplot(price, aes(extra, deaths)) +
  geom_hline(yintercept = c(top, low), colour = "#8a4b00") +
  geom_hline(yintercept = half_way, linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(colour = "#0f7981", size = 2.5) +
  geom_text(data = marks, aes(10, y, label = text),
            hjust = 1, vjust = -0.45) +
  annotate("text", x = 0.3, y = 61, label = "Visits", hjust = 0,
           vjust = -0.5, colour = "#0f7981") +
  scale_x_continuous(breaks = seq(0, 10, 2)) +
  scale_y_continuous(limits = c(0, 88)) +
  labs(x = "US$ a person for finding", y = "Deaths put off")
```

{{% /lectures/code %}}

## A year from now

Scotland's minimum price of alcohol was
[written to end after six years](/lectures/health-systems/policy/) unless the
parliament voted to keep it.[^1] Our visits get one year. The decision
carries
four **triggers**, values agreed in advance at which we act.

{{% lectures/table %}}
<div class="table-scroll">

| We watch, a year on | Trigger | Then |
|:-----------------------|:-----------------------|:-----------------------|
| Cost to find and visit one person | over US\$ 19 a year | stop widening, plan for salt |
| Share reached, of those with high pressure | under half | look again |
| Fall in pressure, visited against still waiting | under about 3 mm Hg | look again |
| Fall in salt eaten, if food makers agree to a cut | over about 1.6 g a day | move to salt |

</div>
<!--slot-->
The four triggers of the decision. District simulated, prices invented.
{{% /lectures/table %}}

Deaths are not in the table.

{{% lectures/keynumber %}}
5
<!--slot-->

deaths or so are all that visits put off in their first year in the model.
Without any policy the district's deaths in that year run from 150 to
205 in forty runs, by luck alone.

{{% /lectures/keynumber %}}

Twenty years do not help much. We hope for 59 deaths fewer, while luck
alone moves the district's count from 4,633 to 4,879.
In a year somebody will say that deaths went up, so visits failed, or down, so
they work. Neither follows.

So we watch nearer the door. The accounts give the cost, if somebody writes down
the nurses' hours. Reach comes from knocking on a sample of doors,
measuring, and asking whether anybody came, because visitors' forms do not list
the people they missed.

Pressure is the hard one. We measure 20 people in each of some villages about to
be visited, and 20 like them in each of as many that wait, and all of them again
a year later. We play that year 10,000 times on a computer, with rules we **invented**: one
person's change scatters by 15 mm Hg, and a whole village drifts by 2. In one
world visits lower pressure by 5.2 mm Hg more than usual care, as a trial in
rural South Asia found after two years.[^2] We assume it shows after one. In
the other world the fall is 2.

<figure id="fig-year">
<img src="figures/fig-year-1.svg" alt="Two histograms of the extra fall in blood pressure seen after a year. Where visits work as hoped it centres near 5 and about 10 years in 100 fall under the trigger of 3. Where visits barely work it centres near 2 and about 29 years in 100 stay above 3." loading="lazy">
<figcaption>Figure 2: What one year could show, with 10 villages on each side. Orange years pull the trigger: a false alarm above, a catch below. Simulated, with invented scatter.</figcaption>
</figure>
{{% lectures/table id="tbl-luck" %}}

<div class="table-scroll">

| Villages a side | False alarm, of 100 | Missed, of 100 |
|----------------:|--------------------:|---------------:|
|               5 |                  18 |             35 |
|              10 |                  10 |             29 |
|              20 |                   4 |             21 |
|              40 |                   1 |             13 |

</div>

<!--slot-->
Table 2: How often luck decides, simulated. More villages, fewer mistakes.
{{% /lectures/table %}}

A false alarm costs a meeting, since
this trigger only says to look again. A miss costs a year's money on visits that do
far less than hoped. If the true fall is 3.2 mm Hg, the low end of the trial's
range, the trigger fires in about 4 years of 10, even with
20 villages a side. Near the line, one year is close to a toss of a coin.

{{% lectures/deeper %}}
What the pretend year leaves out
<!--slot-->

The villages still waiting are richer, because the poorest go first. Suppose
their pressure drifts 1 mm Hg differently, so that visits look weaker than they
are. With 20 villages a side the false alarm then rises from
4 in 100 to about 17. More villages
narrow the scatter and leave the lean where it is, so we become surer of a
number that is 1 mm Hg too low. Drawing lots between two like villages for which
goes first would remove the lean on average, and the poorest would no longer all
go first.

Reach is kinder. Find 20 people with high pressure in each of 10 villages and
ask whether they were visited. A true reach of 8 in 10
almost never looks like less than half, and a true reach of 4 in 10 passes for
half or more in about 5 years of 100.

{{% lectures/code %}}

``` r
set.seed(9)
leaning <- mean(pretend(5.2, 20, lean = -1) < 3)
round(100 * leaning)
```

    [1] 17

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So the year can tell us the cost and the reach well, and the pressure only
roughly.

{{% lectures/takeaway %}}

Before you start, write down what would change your mind, and how often luck
alone would say it.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
# One pretend first year, many times. All these rules are ours.
# 20 people with high pressure a village, measured twice.
people_each <- 20
noise <- sqrt(15^2 / people_each + 2^2) # of one village's change
pretend <- function(true, villages, lean = 0, times = 10000) {
  side <- function() rowMeans(matrix(
    rnorm(times * villages, 0, noise), times))
  true + lean + side() - side()  # extra fall, visited villages
}
sizes <- c(5, 10, 20, 40)
set.seed(104)
alarm <- sapply(sizes, function(k) mean(pretend(5.2, k) < 3))
missed <- sapply(sizes, function(k) mean(pretend(2, k) >= 3))
middle <- mean(pretend(3.2, 20) < 3)
rbind(villages = sizes, alarm = round(100 * alarm),
      missed = round(100 * missed))
```

             [,1] [,2] [,3] [,4]
    villages    5   10   20   40
    alarm      18   10    4    1
    missed     35   29   21   13

``` r
worlds <- c("Visits work as hoped: 5.2", "Visits barely work: 2")
set.seed(7)
seen <- data.frame(
  world = factor(rep(worlds, each = 10000), worlds),
  fall = c(pretend(5.2, 10), pretend(2, 10)))
seen$fires <- seen$fall < 3
ggplot(seen, aes(fall, fill = fires)) +
  geom_histogram(binwidth = 0.5, boundary = 3) +
  geom_vline(xintercept = 3, linetype = "dashed") +
  facet_wrap(~world, ncol = 1) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(breaks = c(-3, 0, 3, 6, 9)) +
  coord_cartesian(xlim = c(-4, 11)) +
  labs(x = "Extra fall in pressure seen (mm Hg)", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
# share reached, asked at 200 doors in 10 villages; villages
# differ around the true share by about 0.15 (ours)
ask <- function(p, times = 10000) {
  size <- p * (1 - p) / 0.15^2 - 1
  here <- rbeta(times * 10, p * size, (1 - p) * size)
  rowMeans(matrix(rbinom(times * 10, 20, here), times)) / 20
}
set.seed(8)
false_reach <- mean(ask(0.8) < 0.5)
miss_reach <- mean(ask(0.4) >= 0.5)
round(100 * c(false_reach, miss_reach), 1)
```

    [1] 0 5

{{% lectures/then %}}
What the pretend year leaves out
{{% /lectures/then %}}
{{% /lectures/code %}}

## Twelve questions to take to the next one

Guides give a route: Bardach and Patashnik's has eight steps,[^3] and the
United States Centers for Disease Control and Prevention has a framework.[^4]
This list is ours. The first four are the least to ask, the next four make a
good analysis, and the last four the best we know.

1.  What is wrong, for whom, with no solution inside?
    [The Right Problem](/lectures/health-systems/problem/)
2.  Is carrying on as now among the options, and do the weights change the
    winner? [Weigh It in the Open](/lectures/health-systems/tradeoffs/)
3.  Are there the people for it?
    [Enough Nurses, Wrong Places](/lectures/health-systems/workforce/)
4.  Is the money there, every year, on time?
    [Follow the Money](/lectures/health-systems/money/)
5.  Who can say no?
    [Who Can Say No?](/lectures/health-systems/actors/)
6.  Where are people lost, and which people?
    [The Leaking Pipe](/lectures/health-systems/coverage/)
7.  What do those who do the work say?
    [What the Paper Says](/lectures/health-systems/documents/)
8.  Who gains, who pays, who is left out?
    [Twenty Thousand Lives](/lectures/health-systems/microsimulation/)
9.  Which numbers are real, borrowed or made up, and what is missing from the
    price? [A Province in a Box](/lectures/health-systems/simulation/)
10. What would change the answer, and by how much?
    [Good Enough in Every Future](/lectures/health-systems/robust/)
11. What has to happen at the last door?
    [The Nurse Decides](/lectures/health-systems/implementation/)
12. What will we watch, and at what value will we act?
    [Two Pages](/lectures/health-systems/brief/)

{{% lectures/deeper %}}
Ten mistakes this course warned against
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| The mistake | Where |
|:-----------------------------------|:-----------------------------------|
| A solution dressed as a problem: "we need vans" | [The Right Problem](/lectures/health-systems/problem/) |
| A rank read as a verdict | [Good, Compared to What?](/lectures/health-systems/performance/) |
| Nurses counted by heads, not by work | [Enough Nurses](/lectures/health-systems/workforce/) |
| Money signed taken for money arrived | [Follow the Money](/lectures/health-systems/money/) |
| An arrow that stops at the queue | [The Cure That Filled the Queue](/lectures/health-systems/feedback/) |
| A plan in its wrapper called a policy | [The Law on the Shelf](/lectures/health-systems/policy/) |
| Support added up, the veto forgotten | [Who Can Say No?](/lectures/health-systems/actors/) |
| A school judged in year four | [Water in the Bath](/lectures/health-systems/stocks/) |
| A short queue praised without asking who left | [The Eight O'Clock Queue](/lectures/health-systems/queues/) |
| The last nurse blamed for the whole chain | [The Nurse Decides](/lectures/health-systems/implementation/) |

</div>
<!--slot-->
Each is easier to see in somebody else's report.
{{% /lectures/table %}}
{{% /lectures/deeper %}}

## What we never opened

{{% lectures/table %}}
<div class="table-scroll">

| Left out | What you would miss |
|:-----------------------------------|:-----------------------------------|
| Law | what a government may require, and what a court may stop |
| Politics of global health | how states, donors and world bodies bargain |
| General equilibrium | wages, prices and other services moving when we hire or cut[^5] |
| Participatory methods, in depth | research done with and by local people rather than on them[^6] |

</div>
<!--slot-->
Four gaps among many.
{{% /lectures/table %}}

The last one shows. Nobody from the villages gave a weight, and the village
heads were not invited.

## Which chapter for which trouble

{{% lectures/table %}}
<div class="table-scroll">

| The trouble | Open |
|:-----------------------------------|:-----------------------------------|
| Who runs this, and is it any good? | [Nobody Runs It](/lectures/health-systems/whole/), [Good, Compared to What?](/lectures/health-systems/performance/) |
| Care exists and does not arrive | [The Leaking Pipe](/lectures/health-systems/coverage/), [Enough Nurses](/lectures/health-systems/workforce/), [Follow the Money](/lectures/health-systems/money/), [The Cure That Filled the Queue](/lectures/health-systems/feedback/) |
| A good plan goes nowhere | [The Law on the Shelf](/lectures/health-systems/policy/), [Why Now?](/lectures/health-systems/agenda/), [Who Can Say No?](/lectures/health-systems/actors/), [What the Paper Says](/lectures/health-systems/documents/) |
| We cannot choose | [The Right Problem](/lectures/health-systems/problem/), [Weigh It in the Open](/lectures/health-systems/tradeoffs/) |
| We cannot try it for real | [A Province in a Box](/lectures/health-systems/simulation/), [Water in the Bath](/lectures/health-systems/stocks/), [The Eight O'Clock Queue](/lectures/health-systems/queues/), [Twenty Thousand Lives](/lectures/health-systems/microsimulation/), [They Talk to Each Other](/lectures/health-systems/agents/), [The Forecast and the Facts](/lectures/health-systems/trust/), [Good Enough in Every Future](/lectures/health-systems/robust/) |
| It is decided, and then what? | [The Nurse Decides](/lectures/health-systems/implementation/), [Two Pages](/lectures/health-systems/brief/) |

</div>
<!--slot-->
The other 21 chapters, by what goes wrong.
{{% /lectures/table %}}

## The folder

The room empties. The senior doctor, who has no vote and has waited through all of it,
puts a folder on the table. You know it. It holds 303 patients, real ones, seen
at the Cleveland Clinic in the 1980s.[^7]

On your first morning the doctor asked
[what a typical one looks like](/lectures/biostatistics/intro/). We said that
about two thirds of them were men and that the median cholesterol was 240 mg/dL, and that one patient, at
564, deserved a second look. Every one of them had come to a
clinic and been measured.

The people we have just argued about are different. In our made-up district
4,918 adults have high blood pressure and have never been
told. If visits do what the model says, some 59 people will be alive
in twenty years who would not have been. Each run of the computer picks other
ones. In a real district nobody could name them at all.

The first course asked what a typical patient looks like. This one ends by
asking what we owe to people we will never meet. Counting hands does not answer it.
A council can do the sum in the open, name who is left out, keep the reason for
the no, and set a date to look again.

The senior doctor picks up the folder. "And you never found the coffee machine.
Down the corridor, on the left."

That is the end of this course, and of all the courses. They are
[where you left them](/lectures/).

[^1]: Scottish Parliament Information Centre (12 April 2024). *Alcohol
    (Minimum Pricing) (Scotland) Act 2012*, briefing SB 24-17.
    <https://www.parliament.scot/chamber-and-committees/research-prepared-for-parliament/research-briefings/2024/4/12/2417>

[^2]: Jafar TH, Gandhi M, de Silva HA, et al. A community-based
    intervention for managing hypertension in rural South Asia.
    *New England Journal of Medicine*. 2020. Abstract: 30 communities in
    Bangladesh, Pakistan and Sri Lanka; home visits by health workers, with
    training of doctors and coordination of care; systolic pressure fell
    5.2 mm Hg more than with usual care (95% confidence interval 3.2 to 7.1).
    <https://doi.org/10.1056/NEJMoa1911965>

[^3]: Bardach E, Patashnik EM. *A Practical Guide for Policy Analysis:
    The Eightfold Path to More Effective Problem Solving*. 7th ed. CQ Press;
    2023. Seen: the detailed contents,
    <https://www6g.senado.gov.br/institucional/biblioteca/arquivo-sumario-publicacao/A/20700>.

[^4]: Centers for Disease Control and Prevention. *Policy Analytical
    Framework*.
    <https://www.cdc.gov/polaris/php/policy-resources-trainings/policy-analytical.html>

[^5]: Economists call a tool for following such knock-on effects through a
    whole economy a computable general equilibrium model. One use in health:
    Smith RD, Yago M, Millar M, Coast J. Assessing the macroeconomic impact of a
    healthcare problem: the application of computable general equilibrium
    analysis to antimicrobial resistance. *Journal of Health Economics*. 2005.
    <https://doi.org/10.1016/j.jhealeco.2005.02.003>

[^6]: Cornwall A, Jewkes R. What is participatory research? *Social
    Science & Medicine*. 1995.
    <https://doi.org/10.1016/0277-9536(95)00127-s>

[^7]: Janosi A, Steinbrunn W, Pfisterer M, Detrano R (1989). *Heart
    Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.
