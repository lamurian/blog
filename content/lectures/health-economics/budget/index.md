---
title: Worth It, but Can We Pay?
description: >-
  The programme may be good value, and the director still has to find the money
  by January. We count who could join, follow them year by year, ask which
  savings are real, and see how something worth its price can be too big to buy.
date: 2024-09-28T00:00:00.000Z
weight: 130
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/budget/
  - /lectures/health-econ/budget/slide/
params:
  kind: lecture
---


The doctor is still saying "probably worth it" when the director, who has to pay,
takes the doctor's page out of a drawer. "Good value," says the director. "And next January?"

The page asks for the exercise programme, supervised sessions for every heart
patient. You look after the numbers at this heart clinic, and the patients you have
to count are in a folder of 303 rows and 302 patients, heart patients examined at
the Cleveland Clinic in the 1980s.
[Nothing Is Free](/lectures/health-economics/scarcity/) tells how the page reached
the desk.

## What we bring to the meeting

[Our model](/lectures/health-economics/model/) follows heart patients from age 55 for life,
with three years of the exercise programme and without it. For each patient the
programme adds US\$ 602 (of 2022) and 0.283
**quality-adjusted life years**, or QALYs, each one a year in full health. Both figures
are **discounted**, so what comes later counts a little less. Together they give US\$
2,128 per QALY.

A **threshold** is the most we are prepared to pay for a QALY. Our figure is below
one Indonesian GDP a head, US\$ 4,731 in 2022, and near the top of an
estimate of what a health system
[gives up per QALY](/lectures/health-economics/comparison/), US\$
662 to 2,413. Much of the model comes
from the simulated trial, so these figures are no evidence that exercise works.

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

Suppose 1,000 patients a year could have the programme. Multiply the money per
patient by 1,000 and you get about US\$
602,000.

January's bill will be smaller. The US\$ 602 is spread over a whole
life and discounted, and not everybody joins at once.

{{% lectures/code %}}

``` r
1000 * one[["cost"]]
```

    [1] 601995.4

{{% /lectures/code %}}

## Two questions, two sums

A huge sack of rice can be the cheapest per kilo and still more than you can pay
today. Cost-effectiveness is the price per kilo. The director asks what you pay at the
till.

That second sum is a **budget impact analysis**. It works out, year by year, what
adopting something does to the spending of one particular payer.

<div class="table-scroll">

|                | Cost-effectiveness | Budget impact      |
|:---------------|:-------------------|:-------------------|
| Question       | Is it good value?  | Can we pay for it? |
| Who is counted | a typical patient  | all who take it up |
| How long       | the whole life     | often 1 to 5 years |
| Later money    | discounted         | not discounted     |
| Health         | counted            | not counted        |
| Result         | cost per QALY      | money per year     |

</div>

It counts only what the **payer** of the care spends, leaving out lost paid work,
and the first sum is still needed.

{{% lectures/deeper %}}
What goes into a budget impact analysis
<!--slot-->

A task force of ISPOR, the society for health economics and outcomes research, lists
the ingredients:[^1]

- who is eligible;
- what care they get now, and what they would get with the new thing;
- how many take it up;
- what it all costs;
- what changes in the other costs of the condition.

It advises a simple cost calculator where that will do, or a model that can follow
patients who come and go. Alternative scenarios should be chosen from the point of view
of whoever decides.

**Why no discounting?** The budget holder must find the whole amount in the year it
falls due. A bill in year four is not smaller for being later, and a health budget can
seldom be invested in the meantime.[^2] We keep prices of 2022, though a real
budget would add price rises.

In real work, counting who is eligible deserves the most effort.

**What researchers ask for.** Bilinski and colleagues ask analysts to report budget
impact beside cost-effectiveness, to set it against the current budget, and to say what
might be cut to make room. In a registry of cost-effectiveness studies from low- and
middle-income countries, they found a formal budget impact analysis in 12 of 384
articles.

{{% /lectures/deeper %}}

## From people to patients

We need a number of patients, so we pour the invented district through three
sieves.

{{% lectures/table %}}
<div class="table-scroll">

| Step                                       | Share passing |  People |
|:-------------------------------------------|--------------:|--------:|
| Live in the district                       |               | 500,000 |
| Newly found to have heart disease          |          0.8% |   4,000 |
| ... and reached by a clinic that offers it |           50% |   2,000 |
| ... and able to exercise: eligible         |           50% |   1,000 |

</div>
<!--slot-->
An invented district, in one year.
{{% /lectures/table %}}

These numbers say nothing about how common heart disease is. Those left at the end
are **eligible** to be offered the programme, 1,000 new ones a
year. People already living with heart disease form a waiting list, for later.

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

## Patients pile up

**Uptake** is the share of the eligible who join. We invent a slow
start, with 20% in year one, then 40%, 60%, 80% and 80%.

Those who join stay for three years, so the programme fills like a school that takes
in a new year group each autumn. Each year's intake is a **cohort**.

<figure id="fig-places">
<img src="figures/fig-places-1.svg" alt="Stacked bars of places for five budget years: 200, 600, 1,200, 1,800 and 2,200. Each bar stacks the cohorts still on the programme, at most three of them." loading="lazy">
<figcaption>Figure 1: Places needed, one shade for each year’s newcomers, before anybody dies. District and uptake are invented.</figcaption>
</figure>

Now the money, without discounting. In the model, where every newcomer is 55, each
patient on the programme adds about US\$ 220 a year, what we
**spend** less what we **save** on other care. Afterwards fewer heart attacks leave a
small saving for some years.

{{% lectures/walkthrough id="1" %}}
What does the programme add in year two?
<!--slot-->

1.  Last year's 200 are in their second year, at US\$ 217 each.

    200 × 217 = 43,400

2.  This year's 400 are in their first, at US\$ 225 each.

    400 × 225 = 90,000

3.  Add the two cohorts.

    43,400 + 90,000 =
    133,400

{{% lectures/result %}}

In year two the programme adds about US\$
133,000 to the district's spending.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(n_k\) patients joining in year <span class="lc-nowrap">\(k\),</span> and \(d_s\) the net cost of one patient
in the \(s\)th year after joining, budget year \(y\) costs

$$B_y = \sum_{k=1}^{y} n_k \, d_{\,y-k+1}$$

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}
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
library(ggplot2)
classes <- data.frame(year = rep(years, each = 5),
                      joined = factor(rep(years, 5)),
                      n = as.vector(places))
classes <- subset(classes, n > 0)
classes$ink <- ifelse(classes$joined %in% 1:2, "white", "#161c26")
tall <- data.frame(year = years, n = colSums(places))
ggplot(classes, aes(year, n, fill = joined)) +
  geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = n, colour = ink, group = joined),
            position = position_stack(vjust = 0.5, reverse = TRUE)) +
  geom_text(data = tall, aes(year, n, label = format(n, big.mark = ",",
            trim = TRUE)), inherit.aes = FALSE, vjust = -0.5,
            fontface = "bold") +
  scale_fill_manual(values = c("#0a4b50", "#0f7981", "#5fb0b5",
                               "#9fd0d3", "#d3ebec")) +
  scale_colour_identity() +
  expand_limits(y = 2450) +
  labs(x = "Budget year", y = "Places on the programme",
       fill = "Joined in year")
```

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

{{% /lectures/code %}}

## The bill grows

Carried over all five years, the sum gives the director's bill.

<figure id="fig-budget">
<img src="figures/fig-budget-1.svg" alt="Bars for five budget years. Spending above zero rises from 50 to 539 thousand dollars. Savings below zero are small, growing from 5 to 66 thousand. The net, marked with dots, rises from 45 to 473 thousand." loading="lazy">
<figcaption>Figure 2: Spending above zero, savings below, the net as a dot. Thousand US$ (2022), not discounted. Invented district and uptake, simulated trial.</figcaption>
</figure>

The programme adds US\$ 45,000 in year one and US\$
473,000 in year five, US\$
1,307,000 over the five. That is spending of US\$
1,475,000 less savings of US\$
168,000. The quick sum was far too high
for year one and less than half of the five-year bill. Approving the small first
year means approving the fifth.

Nor does the bill go away. If 800 keep joining each year, then from year five to year
fifteen it stays between about US\$
470,000 and
510,000 a year.

{{% lectures/code %}}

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
  part = rep(c("spent on programme", "saved elsewhere"),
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

## Beside what we already spend

Set US\$ 473,000 beside what we would spend on the same
patients anyway.

{{% lectures/keynumber %}}
47%
<!--slot-->

is what the programme adds, in year five, on top of the cost of looking after those
who have joined.

{{% /lectures/keynumber %}}

Against all health spending it is small. In 2022 Indonesia spent US\$
127 a head, all payers together. For 500,000 people that is US\$
63.7 million, and year five takes
0.7% of that. But the
director holds only part of that money, all of it promised.

In return, on the model's assumptions, the 2,800 who join
gain about 792 QALYs over their lives, at a lifetime
extra cost of about US\$ 1,690,000. Both are
discounted, unlike the bill.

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

## What a freed bed is worth

Part of the saving comes from fewer heart attacks. Another part hides inside the US\$
252 for a year of the programme. In the simulated trial, fewer
clinic visits and hospital nights pay back a little of the US\$
278 that the sessions cost, at invented prices.

The programme group had 0.27 fewer nights in hospital a patient.
Plausible values run from 1.44 more nights to
1.99 fewer (a 95% confidence interval, which takes each
patient's nights to be independent of the others'). We cannot tell whether nights are
saved, though some may well be.

{{% lectures/deeper %}}
Inside the US\$ 252, and how sure we are of the nights
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Per patient        | Programme | Usual care | Extra (US\$) |
|:-------------------|----------:|-----------:|-------------:|
| Sessions           |      69.6 |          0 |          278 |
| Clinic visits      |      2.06 |       2.69 |           -9 |
| Nights in hospital |      2.01 |       2.28 |          -16 |
| Together           |           |            |        252.5 |

</div>
<!--slot-->
Average use in the first year, patients with known costs, simulated trial. Invented prices: US\$ 4 a session, 15 a visit, 60 a night.
{{% /lectures/table %}}

The model takes US\$ 252 as the extra cost of a programme year.

Nights are known for 124 patients in usual care and
128 on the programme. Most spent none:
82%. One spent 53. That is
far from a bell curve.

The interval in the text is Welch's, which lets the two groups differ in spread and
leans on their averages behaving like a bell curve. As a check we redraw each group
from its own patients, 10,000 times, and take the difference each time. This is a
[**bootstrap**](/lectures/statistics/bootstrap/). The middle 95% of the differences runs from
-1.39 to 1.98, close to
Welch's -1.44 to 1.99. Both count
nights saved, so a minus sign means more nights.

Neither can mend missing answers. For 50 of the
302 patients the nights are unknown:
27 in usual care and
23 on the programme. [The Trial with a Price Tag](/lectures/health-economics/trial/) deals with that.

{{% lectures/code %}}

``` r
known <- lapply(split(trial$nights, trial$arm), na.omit)
sapply(known, function(x) {
  c(known = length(x), none = sum(x == 0), most = max(x))
})
```

          programme usual
    known       128   124
    none        107    99
    most         50    53

``` r
set.seed(1)
again <- replicate(10000,
  mean(sample(known$usual, replace = TRUE)) -
    mean(sample(known$programme, replace = TRUE)))
round(quantile(again, c(0.025, 0.975)), 2)
```

     2.5% 97.5% 
    -1.39  1.98 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Even if the estimate is right, and holds each programme year, year five frees about
600 nights, which is 1.7 beds kept full all year,
spread over many wards. The next patient takes the bed and the nurses are paid as
before. That gain is **capacity**, room to care for somebody else. **Cash** appears
only when you stop buying something, such as a ward or a shift, so a careful director
asks for the bill with no saving at all.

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

{{% lectures/then %}}
Inside the US\$ 252, and how sure we are of the nights
{{% /lectures/then %}}
{{% /lectures/code %}}

## Change the guesses

Price, uptake and numbers are guesses, so we change one at a time. "Price"
means the US\$ 252 a programme year adds. "No saving in cash" pays
every session, US\$ 278 a year, in full.

<figure id="fig-scenarios">
<img src="figures/fig-scenarios-1.svg" alt="Dot plot of five-year cost. It runs from 0.57 million at half price to 2.61 million with 2,000 eligible a year. The plan as it stands is at 1.31 million. Counting no savings in cash raises it to 1.63 million." loading="lazy">
<figcaption>Figure 3: Five-year bill, one guess changed at a time (dashed: as planned). Million US$ (2022), not discounted. Guesses invented, trial simulated.</figcaption>
</figure>

In <a href="#fig-scenarios" class="quarto-xref">Figure 3</a>, twice the eligible patients means twice the bill. A lower price cuts
it more than in proportion, because the savings stay the same. With no saving in cash,
five years cost US\$
1,629,000. A waiting list of 1,000,
all joining at once, lifts year one to US\$
270,000.

For value, a price a quarter lower brings the cost per QALY down to US\$
1,508, and half price to US\$ 887. Uptake and patient numbers
leave it exactly where it was, at least in a model that treats patient 2,000 as cheaply
and as well as patient one.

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
five$scenario[five$scenario == "as above"] <- "as planned"
ggplot(five, aes(cost, reorder(scenario, cost))) +
  geom_vline(xintercept = five$cost[1], linetype = "dashed") +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.2f", cost),
                hjust = ifelse(cost < five$cost[1], 1.3, -0.3))) +
  expand_limits(x = c(0, 2.9)) +
  labs(x = "Million US$ over five years", y = NULL)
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
value. So where is the problem?"

It lies in where the money comes from. A fixed budget pays for something new by
stopping something old. At home you first cancel what you would miss least, and so does
a budget. Those least missed services are at its **margin**, and a threshold
describes what is lost there. A small programme pushes
out only those. A big one reaches further in, to better things.

Here are four services the director pays for now, all **invented**, each costing
less per QALY than one GDP a head. A high cost per QALY means little health for the
money, so such a service goes first.

<figure id="fig-margin">
<img src="figures/fig-margin-1.svg" alt="Four grey steps falling from 4,500 to 900 dollars per QALY, each wider than the one before. A dashed line at 2,128 lies below the first two steps and above the last two. The money for 100 patients comes out of the first step only; the money for all 2,800 reaches deep into the last." loading="lazy">
<figcaption>Figure 4: Four invented services, weakest first. Dashed: our cost per QALY (simulated trial). Dotted: money for 100 patients and for all.</figcaption>
</figure>

To keep it simple, we charge each patient's lifetime US\$ 602 at once.
For 100 patients that is US\$ 60,200, all taken from service A.
At service A's US\$ 4,500 for each QALY, the district gives up
13 QALYs and gains
28, which is a good exchange. Service A is the weakest, the first a small programme would push out,
so its price is the yardstick. Serving all
2,800 reaches further down the list.

{{% lectures/walkthrough id="2" %}}
What does the district give up to serve all 2,800?
<!--slot-->

1.  Find the money, with the price rounded to a whole dollar.

    2,800 × 602 =
    1,685,600

2.  Stop services A, B and C. Each budget, divided by its cost per QALY, is the health
    lost.

    22 + 67 + 222
    = 311 QALYs

3.  Those three free US\$ 700,000. Take the rest from D.

    985,600 /
    900 =
    1,095
    QALYs

4.  Compare what is lost with what is gained.

    lost 1,406, gained
    792

{{% lectures/result %}}

The district loses health, because 614
more QALYs are given up than gained.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Only the size has changed. Price, cost per QALY and threshold are as before. In
<a href="#fig-margin" class="quarto-xref">Figure 4</a>, money from a step above the dashed line buys more health with us, and from
a step below it, less.

{{% lectures/takeaway %}}

The cost per QALY, US\$ 2,128, can say that the programme is worth buying at
one GDP a head, but not whether we can pay for it. In the invented district, 100
patients take 13 QALYs from elsewhere and gain
28, while all
2,800 take 1,406 and gain
792.

{{% /lectures/takeaway %}}

With made-up services, 1,406 is no finding about any
district. Bilinski and colleagues do argue that health budgets are often too small
for all that passes a threshold.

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
  annotate("text", x = 1200, y = ratio + 300,
           label = "our programme", colour = "#8a4b00") +
  annotate("text", x = money / 1000 + 30, y = 5000, hjust = 0,
           label = c("100 patients", "all 2,800")) +
  labs(x = "Money taken away (thousand US$)",
       y = "US$ per QALY given up")
```

{{% /lectures/code %}}

## Three ways to make it fit

{{% lectures/table %}}
<div class="table-scroll">

| Way                   | Five-year bill | Patients | Per QALY |
|:----------------------|---------------:|---------:|---------:|
| As planned            |      1,307,000 |    2,800 |    2,128 |
| Phase in slowly       |        676,000 |    1,500 |    2,128 |
| Pay half              |        569,000 |    2,800 |      887 |
| Higher-risk half only |        628,000 |    1,400 |    2,024 |

</div>
<!--slot-->
US\$ of 2022, on invented guesses and the model.
{{% /lectures/table %}}

Phasing in buys time to hire and train, but it leaves the cost per QALY as it was,
and those left out gain nothing. Paying half assumes that the groups of eight that a
nurse once suggested, or fewer sessions, would do the same good, which nobody has
tested. Choosing by risk halves the bill mostly by helping half as many, and
improves value only a little. A risk score also makes mistakes, and somebody has to
explain the line to the patient just below it.

{{% lectures/deeper %}}
Choosing patients by risk
<!--slot-->

Suppose we could split the patients into two equal halves, with 6 and 14 heart attacks
per 100 patients a year where the model uses 10. These rates are invented, and we
assume the programme lowers both in the same proportion.

The higher-risk half costs US\$ 2,024 per QALY, the half
turned away US\$ 2,410, and everyone together US\$
2,128. Why so close? About 49% of the model's gain
comes from feeling better while on the programme, and that does not depend on risk.
Each patient turned away would have gained 0.259
QALYs, against 0.292 for those let in.

{{% /lectures/deeper %}}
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

Indonesia's national health insurance has a committee that advises on what to pay for.
Its guideline of 2022 asks every economic evaluation for a budget impact
analysis.[^3] Our sum has one large gap, because the guideline also wants patients
who already live with the disease. With 1,000 of them waiting, a number we made up, five
years cost US\$
1,938,000.

{{% lectures/deeper %}}
Our sum beside the Indonesian guideline
<!--slot-->

The insurance, called JKN, began in 2014, and by June 2022 it covered 241.7 million
people. The committee for **health technology assessment** was formed the same year. An
assessment is a structured look at what a technology does, what it costs and what
follows from paying for it.[^4]

{{% lectures/table %}}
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
<!--slot-->
What the 2022 guideline asks of a budget impact analysis.
{{% /lectures/table %}}

Patients who already have a disease are **prevalent**, newly found ones **incident**.
The guideline counts both, since people treated today may come for the new thing too.

The rules for the other sum differ. For cost-effectiveness the guideline asks for the
view of society, which adds costs such as lost work, while our model took the payer's.
Its thresholds are GDP a head: up to one per QALY it calls very cost-effective, and one
to three cost-effective, until a figure made for Indonesia exists. By that rule our US\$
2,128 per QALY is very cost-effective at a threshold of US\$
4,731, although it sits near the top of the range for what is given up.

The committee weighs more than cost, among other things equity, ethics, religion and
affordability. It may advise to list a technology, delist it, negotiate its price or
restrict its use. Its advice is first published as interim, and
stakeholders have 30 days to object before it goes to the Minister of Health.

An earlier guideline appeared in 2017. The review cited above collected 84 economic
evaluations for Indonesia published up to 2021, more than half of them before 2019.
Only 2 cited that guideline, and only 8 had a budget impact analysis, although its
authors note that a ministry decree of 2017 calls for one. Some of those authors also
welcomed the clearer process of 2022, and found the methods advice still too thin to guide an inexperienced
team.[^5] None of this tells us how often a study changed a decision, so we will
not guess.

{{% /lectures/deeper %}}

## The doctor takes out a pen

On our assumptions, the programme adds about US\$
1,307,000 over five years and buys about
792 QALYs over the lifetimes of those who join. We
cannot say that the district can afford it, or that the savings will arrive as money.
District, uptake and services are invented, the effect comes from the simulated
trial, and we left out what families spend or lose.

The director turns the doctor's page round and pushes it across the desk. The doctor
reads the sum for all 2,800, with its
1,406 QALYs given up for
792 gained, then finds the word "everybody" on
the page and draws a line through it.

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

[^3]: Suryawati, S., Nadjib, M., Hidayat, B., et al. (2022). *Pedoman Umum
    Penilaian Teknologi Kesehatan di Indonesia* &#91;General guideline for health technology
    assessment in Indonesia&#93;. Komite Penilaian Teknologi Kesehatan. Jakarta: Badan
    Kebijakan Pembangunan Kesehatan.
    <https://repository.badankebijakan.kemkes.go.id/id/eprint/5670/1/PEDOMAN%20UMUM%20PENILAIAN%20TEKNOLOGI%20KESEHATAN%20DI%20INDONESIA.pdf>

[^4]: Chavarina, K. K., Faradiba, D., Sari, E. N., Wang, Y., & Teerawattananon,
    Y. (2023). Health economic evaluations for Indonesia: a systematic review
    assessing evidence quality and adherence to the Indonesian Health Technology
    Assessment (HTA) Guideline. *The Lancet Regional Health - Southeast Asia*, 13,
    100184. <https://doi.org/10.1016/j.lansea.2023.100184>

[^5]: Chavarina, K. K., Faradiba, D., & Teerawattananon, Y. (2023). Navigating
    HTA implementation: a review of Indonesia's revised HTA guideline. *The Lancet
    Regional Health - Southeast Asia*, 17, 100280.
    <https://doi.org/10.1016/j.lansea.2023.100280>
