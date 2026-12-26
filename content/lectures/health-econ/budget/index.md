---
title: Worth It, but Can We Pay?
description: >-
  The programme may be good value, and the director still has to find the money
  by January. We count who could join, follow them year by year, ask which
  savings are real, and see how something worth its price can be too big to buy.
date: 2026-12-26T00:00:00.000Z
weight: 130
tags:
  - health-economics
  - r
math: true
params:
  kind: lecture
---


The [last chapter](/lectures/health-econ/uncertainty/) ended on a careful yes:
probably worth it. The director, who holds the budget, reads to the end of the page,
turns it over in case there is more, and says: "Good value. And next January?"

The doctor, who wants the exercise programme for everybody, looks at you.

## What we bring to the meeting

We have the result of [the model](/lectures/health-econ/model/). It follows heart
patients from age 55 for the rest of their lives, once with three years of the
exercise programme and once with usual care.

For each patient the programme adds US\$ 602 (2022) of cost and
0.283 **quality-adjusted life years** (QALYs), which are years
of life weighted by how good they are. Both are discounted at 3% a year. That is US\$
2,128 per QALY.

Whether that is good value depends on the **threshold**, the most we are prepared to
pay for one QALY. Ours is below one Indonesian GDP a head, US\$ 4,731 in
2022. It is near the top of another range, US\$ 662 to
2,413, an estimate of what a health system gives up per QALY when
it pays for something new. [Is It Worth It?](/lectures/health-econ/comparison/)
explains both.

Remember what is underneath. The model takes much of its input from a **simulated**
trial of 302 patients, in which only age, sex and diagnosis are real. These numbers
let us practise the method. They do not show that exercise works.

{{% lectures/code %}}

``` r
source("../../data/model.R", chdir = TRUE)
one <- compare()
round(one, 3)
```

       cost    qaly 
    601.995   0.283 

``` r
ratio <- one[["cost"]] / one[["qaly"]]    # US$ per QALY
round(ratio)
```

    [1] 2128

{{% /lectures/code %}}

## A sum that looks right

The director asked about money, and we have money per patient. Suppose 1,000 patients
a year could have the programme. Multiply.

About US\$ 602,000. It is quick, and it is not next January's bill.

First, the US\$ 602 is spread over a whole life. Second, it is **discounted**, so money
paid later counts for less in it. Third, not everybody joins at once, and in the
second year new patients arrive while last year's are still exercising.

The director asked what leaves the account, and when.

{{% lectures/code %}}

``` r
1000 * one[["cost"]]
```

    [1] 601995.4

{{% /lectures/code %}}

## Two questions, two sums

The second sum has a name. A **budget impact analysis** works out what adopting
something does to the spending of one particular payer, year by year. It sits beside
the cost-effectiveness analysis and does not replace it.

<div class="table-scroll">

|                | Cost-effectiveness | Budget impact                    |
|:---------------|:-------------------|:---------------------------------|
| Question       | Is it good value?  | Can we pay for it?               |
| Who is counted | a typical patient  | everyone here who takes it up    |
| How long       | the whole life     | a few budget years, often 1 to 5 |
| Later money    | discounted         | not discounted                   |
| Health         | counted, as QALYs  | not counted                      |
| Result         | cost per QALY      | money per year                   |

</div>

A task force of ISPOR, the society for health economics and outcomes research, lists
what goes in: who is eligible, what care they get now and would get then, how many
take up the new thing, what it all costs, and what changes in other costs of the
condition. It advises a simple cost calculator where that will do, or a model that
can follow patients who come and go, and alternative scenarios chosen from the point
of view of whoever decides.[^1]

Why no discounting? The budget holder must find the whole amount in the year it falls
due. A bill in year four is not smaller for being later, and a health budget can
seldom be invested in the meantime.[^2]

We keep the **payer's** view, so lost paid work stays out, and prices of 2022, though a
real budget would add price rises.

## From people to patients

How many patients are there? We invent a district and narrow it down.

**Every number in this table is invented.** The shares say nothing about how common
heart disease is in Indonesia or anywhere else.
In real work these four lines deserve most of the effort.

A patient is **eligible** when they meet the conditions for being offered the
programme. We have 1,000 new ones each year. People who
already live with heart disease are not in this count. They form a waiting list, which
a real analysis has to count. We come back to them.

{{% lectures/code %}}

``` r
funnel <- data.frame(
  step = c("live in the district",
           "newly found to have heart disease",
           "reached by a clinic with the programme",
           "able to exercise: eligible"),
  share = c(1, 0.008, 0.5, 0.5))            # all invented
funnel$people_a_year <- as.integer(500000 * cumprod(funnel$share))
funnel
```

                                        step share people_a_year
    1                   live in the district 1.000        500000
    2      newly found to have heart disease 0.008          4000
    3 reached by a clinic with the programme 0.500          2000
    4             able to exercise: eligible 0.500          1000

{{% /lectures/code %}}

## Five years, cohort by cohort

Eligible is not the same as joining. **Uptake** is the share who do. A new service is
rarely full on its first day, so we invent a slow start: 20% of the eligible in year
one, then 40%, 60%, 80% and 80%.

Those who join in the same year are a **cohort**, and each stays on the programme for
three years. Here are the places needed, before anybody dies.

A row follows one cohort, and a column is one budget year. Year
one needs 200 places. Year five needs
2,200.

Now the money. The model reports the cost of every year after joining, not
discounted, as `yearly_cost`. The difference between its two runs is what one patient
adds. We split it into what we **spend** on the programme and what we **save**, or
add, in other care. Every newcomer is treated like the model's patient of 55.

The columns are years since joining, and a minus sign is a saving. While the
programme runs, each patient costs about US\$ 220 a year more.
Afterwards the spending stops and a small saving remains, because fewer of these
patients have had a heart attack. The saving fades.

For budget year <span class="lc-nowrap">\(y\),</span> we add up all cohorts, each at its own stage. With \(n_k\)
patients joining in year <span class="lc-nowrap">\(k\),</span> and \(d_s\) the net cost of one patient in the
\(s\)th year after joining:

$$B_y = \sum_{k=1}^{y} n_k \, d_{\,y-k+1}$$

<figure id="fig-budget">
<img src="figures/fig-budget-1.svg" alt="Bars for five budget years. Spending above zero rises from 50 to 539 thousand dollars. Savings below zero are small, growing from 5 to 66 thousand. The net, marked with dots, rises from 45 to 473 thousand." loading="lazy">
<figcaption>Figure 1: What the programme adds to the district’s budget, in thousands of US$ (2022), not discounted. Above zero: spending on the programme. Below zero: savings in other care. Dots: the net, also written above each bar. The model rests partly on the simulated trial; the district and the uptake are invented.</figcaption>
</figure>

The programme adds US\$ 45,000 in year one and
US\$ 473,000 in year five. Over five years it adds
US\$ 1,307,000: spending of
US\$ 1,475,000, less savings of
US\$ 168,000.

The quick sum was far too high for year one, and less than half of the five-year
bill. A director who approves the small bill of year one has also
approved year five.

Nor does the bill go away. Suppose 800 patients keep joining each year, and look at
years 5, 6, 10 and 15.

In the model it settles at about US\$ 480,000 a year and stays
there.

{{% lectures/code %}}

``` r
uptake <- c(0.2, 0.4, 0.6, 0.8, 0.8)        # invented
joiners <- funnel$people_a_year[4] * uptake
years <- 1:5
since <- outer(years, years,                # year on programme
               function(cohort, year) year - cohort + 1)
places <- ifelse(since >= 1 & since <= 3, joiners, 0)
dimnames(places) <- list(joined = years, year = years)
places
```

          year
    joined   1   2   3   4   5
         1 200 200 200   0   0
         2   0 400 400 400   0
         3   0   0 600 600 600
         4   0   0   0 800 800
         5   0   0   0   0 800

``` r
colSums(places)
```

       1    2    3    4    5 
     200  600 1200 1800 2200 

``` r
with_it <- run_model(programme = TRUE)
without <- run_model()
net <- with_it$yearly_cost - without$yearly_cost
alive <- 1 - with_it$trace[, "dead"]
mid <- (head(alive, -1) + tail(alive, -1)) / 2    # mid-year
on <- mid * (seq_along(mid) <= 3)                 # on programme
spent <- base$c_programme * on
saved <- net - spent
first <- rbind(spent, saved, net)[, 1:6]
colnames(first) <- paste0("y", 1:6)               # since joining
round(first)
```

           y1  y2  y3  y4  y5 y6
    spent 250 245 239   0   0  0
    saved -25 -28 -29 -12 -10 -8
    net   225 217 210 -12 -10 -8

``` r
by_year <- function(per_patient, joiners) {
  sapply(seq_along(joiners),
         function(y) sum(joiners[1:y] * per_patient[y:1]))
}
budget <- rbind(spent = by_year(spent, joiners),
                saved = by_year(saved, joiners),
                net = by_year(net, joiners))
colnames(budget) <- paste("year", years)
round(budget / 1000)                        # thousand US$
```

          year 1 year 2 year 3 year 4 year 5
    spent     50    149    295    442    539
    saved     -5    -15    -32    -50    -66
    net       45    133    264    392    473

``` r
library(ggplot2)
parts <- data.frame(
  year = rep(years, 2),
  part = rep(c("spending, programme", "savings, other care"),
             each = 5),
  amount = c(budget["spent", ], budget["saved", ]) / 1000)
total <- data.frame(year = years, net = budget["net", ] / 1000,
                    top = budget["spent", ] / 1000)
ggplot(parts, aes(year, amount)) +
  geom_col(aes(fill = part), width = 0.7) +
  geom_hline(yintercept = 0) +
  geom_point(data = total, aes(y = net), colour = "#161c26",
             size = 3) +
  geom_text(data = total, nudge_y = 40,
            aes(y = top, label = paste("net", round(net)))) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981")) +
  labs(x = "Budget year", y = "Thousand US$ (2022)", fill = NULL)
```

``` r
later <- c(joiners, rep(800, 10))           # 800 go on joining
round(by_year(net, later)[c(5, 6, 10, 15)] / 1000)
```

    [1] 473 509 489 484

{{% /lectures/code %}}

## Is that a lot?

US\$ 473,000 means little on its own. Two comparisons
help. The first is what we would spend on the same patients anyway.

In year five the programme adds 47% to the
cost of looking after these patients.

The second is all health spending in a district like ours. In 2022 Indonesia spent
US\$ 127 a head on health, counting every payer and what families
paid themselves. For 500,000 people that is US\$
63.7 million, and year five takes
0.7% of it. Small, until you
recall that the director holds only part of that money, all of it promised.

And what does it buy? On the model's assumptions, the 2,800 who join in
these five years gain about 792 QALYs over their
lives, for a lifetime extra cost of about
US\$ 1,690,000. Both are discounted,
unlike the budget figures.

{{% lectures/code %}}

``` r
usual <- by_year(without$yearly_cost, joiners)
round(usual / 1000)
```

    [1]  68 206 418 703 997

``` r
round(100 * budget["net", ] / usual)        # extra, in percent
```

    year 1 year 2 year 3 year 4 year 5 
        66     65     63     56     47 

{{% /lectures/code %}}

## A freed bed is not a refund

The savings deserve a second look. Some are in the model, as fewer heart attacks.
Others are hidden inside its US\$ 252 for a year of the
programme, which is the difference in cost between the two arms of the simulated
trial. We open it up. The unit costs are invented.

The sessions themselves cost US\$ 278 a patient. Fewer visits
take off US\$ 9 and fewer nights in hospital
US\$ 16. What is left, US\$ 252.5, the model
takes as US\$ 252. How sure are we of the nights?

Not sure at all. The programme arm had 0.27 fewer nights a patient,
with a 95% confidence interval from 1.44 more nights to
1.99 fewer. Suppose the estimate is right, and holds in
each year of the programme. Year five then frees about 600
nights: the same as 1.7 beds kept full all year, spread across
every ward that admits these patients.

No money comes back for that. The next patient lies down in the bed, and the nurses
are paid as before. That is worth having, since somebody else gets care, but it is
**capacity** and not **cash**. Cash appears when you stop buying something: a closed
ward, a cancelled shift, a smaller order. The sessions, meanwhile, have to be paid
for. A careful director asks what the bill is if no saving ever arrives.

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
per_arm <- aggregate(cbind(sessions, visits, nights) ~ arm,
                     data = trial, FUN = mean)
per_arm
```

            arm sessions   visits   nights
    1 programme 69.57812 2.062500 2.007812
    2     usual  0.00000 2.685484 2.282258

``` r
unit <- c(sessions = 4, visits = 15, nights = 60)   # invented
extra <- unit * unlist(per_arm[1, -1] - per_arm[2, -1])
round(extra)
```

    sessions   visits   nights 
         278       -9      -16 

``` r
round(sum(extra), 1)
```

    [1] 252.5

``` r
test <- t.test(nights ~ factor(arm, c("usual", "programme")),
               data = trial)
round(test$estimate, 2)
```

        mean in group usual mean in group programme 
                       2.28                    2.01 

``` r
round(test$conf.int, 2)   # nights saved per patient: 95% CI
```

    [1] -1.44  1.99
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}

## Change the guesses

Price, uptake and patient numbers are guesses. One function lets us change them one at
a time. As the price of a programme year we take the model's extra cost.

The last row of the scenarios is the careful director's: every session paid at
US\$ 278 a year, and not one dollar saved.

<figure id="fig-scenarios">
<img src="figures/fig-scenarios-1.svg" alt="Dot plot of five-year cost. It runs from 0.57 million at half price to 2.61 million with 2,000 eligible a year. The first calculation is at 1.31 million. Counting no savings in cash raises it to 1.63 million." loading="lazy">
<figcaption>Figure 2: Extra spending over five years under ten scenarios, in millions of US$ (2022), not discounted. The dashed line is the first calculation. The district, the uptake and the changes of price are invented, and the model rests partly on the simulated trial.</figcaption>
</figure>

In <a href="#fig-scenarios" class="quarto-xref">Figure 2</a> the five-year bill runs from
US\$ 569,000 to
US\$ 2,614,000. It moves in simple proportion with
the number of eligible patients: twice the patients, twice the bill. A lower price
cuts it more than in proportion, because the savings stay the same. A waiting list
makes the first year much dearer. Counting no savings raises the five years to
US\$ 1,629,000.

What do these changes do to value?

A lower price improves the bill and the value together. Uptake and numbers change the
bill and leave the cost per QALY exactly where it was, at least in a model where
patient number 2,000 is treated as cheaply and as well as number one.

{{% lectures/code %}}

``` r
impact <- function(price = 252, uptake = c(.2, .4, .6, .8, .8),
                   eligible = 1000, waiting = 0) {
  p <- base
  p$c_programme <- price       # extra cost of a programme year
  d <- run_model(p, programme = TRUE)$yearly_cost -
    run_model(p)$yearly_cost
  joiners <- eligible * uptake
  joiners[1] <- joiners[1] + waiting
  by_year(d, joiners)
}
```

``` r
scenarios <- list(
  "as above" = impact(),
  "price a quarter lower" = impact(price = 189),
  "price half" = impact(price = 126),
  "price a quarter higher" = impact(price = 315),
  "slower uptake" = impact(uptake = c(.1, .2, .3, .4, .5)),
  "faster uptake" = impact(uptake = c(.4, .6, .8, .8, .8)),
  "500 eligible a year" = impact(eligible = 500),
  "2,000 eligible a year" = impact(eligible = 2000),
  "plus 1,000 waiting" = impact(waiting = 1000),
  "no saving in cash" =
    by_year(extra[["sessions"]] * on, joiners))
result <- t(sapply(scenarios, function(x)
  c(year_1 = x[1], year_5 = x[5], five_years = sum(x))))
round(result / 1000)                        # thousand US$
```

                           year_1 year_5 five_years
    as above                   45    473       1307
    price a quarter lower      33    338        938
    price half                 20    204        569
    price a quarter higher     57    608       1676
    slower uptake              22    259        676
    faster uptake              90    511       1692
    500 eligible a year        22    236        654
    2,000 eligible a year      90    946       2614
    plus 1,000 waiting        270    463       1938
    no saving in cash          55    595       1629

``` r
five <- data.frame(scenario = rownames(result),
                   cost = result[, "five_years"] / 1e6)
ggplot(five, aes(cost, reorder(scenario, cost))) +
  geom_vline(xintercept = five$cost[1], linetype = "dashed") +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.2f", cost)), nudge_x = 0.17) +
  expand_limits(x = c(0, 2.9)) +
  labs(x = "Million US$ (2022) over five years", y = NULL)
```

``` r
sapply(c(full = 252, quarter_less = 189, half = 126),
  function(price) {
    p <- base
    p$c_programme <- price
    x <- compare(p)
    round(x[["cost"]] / x[["qaly"]])        # US$ per QALY
  })
```

            full quarter_less         half 
            2128         1508          887 

{{% /lectures/code %}}

## Good value, and still too big

"If each patient is good value," says the doctor, "then more patients are more good
value. What is the problem?"

The problem is where the money comes from. A fixed budget pays for something new by
stopping something old. A threshold describes what is lost at the **margin**: the
last and weakest things the budget buys. A small programme pushes out only those. A
big one has to reach further in, to things that are better.

Here are four services that the director now pays for. They are **invented**. Each
has a budget and a cost per QALY, and a high cost per QALY means little health
for the money. All four are below the threshold of one GDP a head. The director would
give up the weakest first.

Take our programme for 100 patients, and then for all 2,800. To keep
it simple, we charge each patient's US\$ 602 at once.

<figure id="fig-margin">
<img src="figures/fig-margin-1.svg" alt="Four grey steps falling from 4,500 to 900 dollars per QALY, each wider than the one before. A dashed line at 2,128 lies below the first two steps and above the last two. A small programme takes money only from the first step; the full one reaches deep into the last." loading="lazy">
<figcaption>Figure 3: The health that the budget now buys, weakest first: four invented services. Dashed: our programme’s cost per QALY, from a model that rests partly on the simulated trial. Dotted: the money needed for 100 patients and for all joiners.</figcaption>
</figure>

For 100 patients the district gives up 13 QALYs and
gains 28. A good swap. For all joiners it
gives up 1,406 and gains
792. Health is lost, although the programme,
its price and its cost per QALY have not changed, and it still passes that threshold.

In <a href="#fig-margin" class="quarto-xref">Figure 3</a>, money from a step above the dashed line buys more health with us, and
from a step below it, less.

The ladder is made up, the point is not. Bilinski and colleagues argue that health
budgets are often too small for everything under a threshold, so that an intervention
can be good value and unaffordable. They ask analysts to report budget impact beside
cost-effectiveness, to set it against the current budget, and to say what might be
cut to make room. In a registry of cost-effectiveness studies from low- and
middle-income countries, they found a formal budget impact analysis in 12 of 384
articles.

{{% lectures/code %}}

``` r
services <- data.frame(                     # all invented
  service = c("A", "B", "C", "D"),
  budget = c(100, 200, 400, 1500) * 1000,
  per_qaly = c(4500, 3000, 1800, 900))
given_up <- function(money) {
  before <- c(0, head(cumsum(services$budget), -1))
  taken <- pmin(services$budget, pmax(0, money - before))
  sum(taken / services$per_qaly)            # QALYs lost
}
```

``` r
patients <- c(small = 100, all = sum(joiners))
money <- patients * one[["cost"]]
round(rbind(money,
            gained = patients * one[["qaly"]],
            given_up = sapply(money, given_up)))
```

             small     all
    money    60200 1685587
    gained      28     792
    given_up    13    1406

``` r
services$to <- cumsum(services$budget) / 1000
services$from <- services$to - services$budget / 1000
ggplot(services) +
  geom_rect(aes(xmin = from, xmax = to, ymax = per_qaly),
            ymin = 0, fill = "grey85", colour = "white") +
  geom_hline(yintercept = ratio, linetype = "dashed",
             colour = "#8a4b00", linewidth = 1) +
  geom_vline(xintercept = money / 1000, linetype = "dotted",
             colour = "#0f7981", linewidth = 1) +
  geom_label(aes((from + to) / 2, per_qaly - 300,
                 label = service)) +
  annotate("text", x = 1200, y = ratio + 250,
           label = "our programme") +
  annotate("text", x = money / 1000 + 30, y = 5000, hjust = 0,
           label = c("100 patients", "all joiners")) +
  labs(x = "Money taken from other services (thousand US$)",
       y = "US$ per QALY given up")
```

{{% /lectures/code %}}

## Three ways to make it fit

**Phase it in.** With the slower uptake the five years cost
US\$ 676,000 instead of
US\$ 1,307,000. But only
1,500 patients join instead of
2,800, and those left out gain nothing. It buys time to hire and
train, not better value.

**Pay less.** At half the price the bill more than halves, and each QALY gets cheaper. This assumes that a cheaper programme, with larger groups or fewer
sessions, does the same good. Nobody has tested that.

**Offer it to those at highest risk.** Suppose we could split the patients into two
equal halves, with 6 and 14 heart attacks per 100 patients a year where the model uses
10. These rates are invented, and we assume the programme lowers both in the same
proportion.

Serving only the higher-risk half costs
US\$ 628,000 over five years. Value improves
only a little: US\$ 2,024 per QALY in that half, against
US\$ 2,128 for everyone and US\$ 2,410 in the
half turned away. About 49% of the model's gain comes from
feeling better while on the programme, and that does not depend on risk.

So targeting halves the bill mostly by helping half as many. Each patient turned away
would have gained 0.259 QALYs, against
0.292 for those let in. A risk score also makes
mistakes. Somebody has to explain the line to the patient just below it.

{{% lectures/code %}}

``` r
halves <- sapply(c(lower = 0.06, higher = 0.14), function(rate) {
  p <- base
  p$rate_event <- rate
  d <- run_model(p, programme = TRUE)$yearly_cost -
    run_model(p)$yearly_cost
  x <- compare(p)
  c(five_years = round(sum(by_year(d, joiners / 2))),
    qaly_each = round(x[["qaly"]], 3),
    per_qaly = round(x[["cost"]] / x[["qaly"]]))
})
t(halves)
```

           five_years qaly_each per_qaly
    lower      684774     0.259     2410
    higher     627545     0.292     2024

{{% /lectures/code %}}

## How Indonesia asks for both

Indonesia's national health insurance, JKN, began in 2014, and by June 2022 it covered
241.7 million people. A committee for **health technology assessment** (HTA), formed
the same year, advises on what it should pay for. An assessment is a structured look
at what a technology does, what it costs and what follows from paying for it.[^3]

The guideline of 2022 treats budget impact as an inseparable part of the report: every
economic evaluation comes with one.[^4] Set our sum beside what it asks.

<div class="table-scroll">

| The guideline asks for                 | What we did     |
|:---------------------------------------|:----------------|
| The payer's view, direct medical costs | the same        |
| Five years, each year shown            | the same        |
| No discounting                         | the same        |
| A realistic course of implementation   | invented uptake |
| Alternative scenarios                  | nine            |
| Patients already ill, and new ones     | new ones only   |

</div>

The last row is our gap. The guideline wants **prevalent** patients, who already have
the disease, counted beside **incident** ones, newly found, since people treated today
may come for the new thing too. So the scenario "plus 1,000 waiting" is nearer to its
demand: US\$ 1,938,000 over five
years, for a waiting list whose size we made up.

The rules for the other sum differ. For cost-effectiveness the guideline asks for the
view of society, which adds costs such as lost work, while our model took the payer's.
Its thresholds are GDP a head: up to one per QALY it calls very cost-effective, and
one to three cost-effective, until a figure made for Indonesia exists. By that rule
our US\$ 2,128 per QALY is very cost-effective at a threshold of
US\$ 4,731, although it sits near the top of the range for what is given
up.

The committee weighs more than these numbers, among other things equity, ethics,
religion and affordability. It may advise to list a technology, delist it, negotiate
its price or restrict its use. Two of those are our lower price and our narrower
group. The advice is first published as interim, and stakeholders have 30 days to
object before it goes to the Minister of Health.

An earlier guideline appeared in 2017. The review above collected 84 economic
evaluations for Indonesia published up to 2021, more than half of them before 2019.
Only 2 cited that guideline, and only 8 had a budget impact analysis, although its
authors note that a ministry decree of 2017 calls for one. Some of them welcomed the
clearer process of 2022, and found the methods advice still too thin to guide an
inexperienced team.[^5] None of this tells us how often a study changed a
decision, so we will not guess.

## What we can say, and what we cannot

We can say that, on our assumptions, the programme adds about
US\$ 1,307,000 over five years, rising to about
US\$ 473,000 in year five, and buys about
792 QALYs over the lifetimes of those who join. The
bill grows for years after a modest start. The cost per QALY says nothing about its
size.

We cannot say that the district can afford it. That depends on what else the director
pays for, and our ladder of services was made up. We cannot say that the savings will
arrive as money. The district and the uptake are invented. The effect comes from a
simulated trial. And we looked only at the payer's account, not at what families
spend or lose.

The director reads this twice. "So you can say what it costs and what it buys," says
the director, and pushes the page back across the table. "Now tell me why I should
believe you."

A fair question for any economic study, ours included. It is the
[next chapter](/lectures/health-econ/appraisal/).

[^1]: Sullivan, S. D., Mauskopf, J. A., Augustovski, F., Caro, J. J., Lee, K. M.,
    Minchin, M., Orlewska, E., Penna, P., Rodriguez Barrios, J. M., & Shau, W. Y.
    (2014). Budget impact analysis: principles of good practice. Report of the ISPOR
    2012 Budget Impact Analysis Good Practice II Task Force. *Value in Health*, 17(1),
    5-14. <https://doi.org/10.1016/j.jval.2013.08.2291>

[^2]: Bilinski, A., Neumann, P., Cohen, J., Thorat, T., McDaniel, K., & Salomon,
    J. A. (2017). When cost-effective interventions are unaffordable: Integrating
    cost-effectiveness and budget impact in priority setting for global health
    programs. *PLoS Medicine*, 14(10), e1002397.
    <https://doi.org/10.1371/journal.pmed.1002397>

[^3]: Chavarina, K. K., Faradiba, D., Sari, E. N., Wang, Y., & Teerawattananon,
    Y. (2023). Health economic evaluations for Indonesia: a systematic review
    assessing evidence quality and adherence to the Indonesian Health Technology
    Assessment (HTA) Guideline. *The Lancet Regional Health - Southeast Asia*, 13,
    100184. <https://doi.org/10.1016/j.lansea.2023.100184>

[^4]: Suryawati, S., Nadjib, M., Hidayat, B., et al. (2022). *Pedoman Umum
    Penilaian Teknologi Kesehatan di Indonesia* &#91;General guideline for health technology
    assessment in Indonesia&#93;. Komite Penilaian Teknologi Kesehatan. Jakarta: Badan
    Kebijakan Pembangunan Kesehatan.
    <https://repository.badankebijakan.kemkes.go.id/id/eprint/5670/1/PEDOMAN%20UMUM%20PENILAIAN%20TEKNOLOGI%20KESEHATAN%20DI%20INDONESIA.pdf>

[^5]: Chavarina, K. K., Faradiba, D., & Teerawattananon, Y. (2023). Navigating
    HTA implementation: a review of Indonesia's revised HTA guideline. *The Lancet
    Regional Health - Southeast Asia*, 17, 100280.
    <https://doi.org/10.1016/j.lansea.2023.100280>
