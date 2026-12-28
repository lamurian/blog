---
title: What a Price Does to a Patient
description: >-
  The director would charge a small fee for each session and break even. We draw
  a demand curve, measure how strongly people react to a price, watch an easy
  comparison fail, and read an experiment that set the price by lot.
date: 2024-07-13T00:00:00.000Z
weight: 20
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/demand/
  - /lectures/health-econ/demand/slide/
params:
  kind: lecture
---


The director arrives at your desk looking pleased. The doctor's page asks for
supervised exercise classes for every heart patient, and the director, who holds
the budget, has found a way to have them and pay for them too. "Charge a small
fee for each session," says the director, "and we break even."

You look after the numbers at this heart clinic, where
[no budget covers everything](/lectures/health-economics/scarcity/). Before
anybody agrees to the fee, you want to know whether it would keep away the
patients who need care most.

## The sum that breaks even

To try the scheme we set up an invented clinic with one weekly exercise class of
50 places. The class is full while it is free and costs the same full or
empty. A place costs US\$ 4 in dollars of 2022, which is what our invented
prices give for one supervised session.

So the class costs US\$ 200 a week, and a fee of US\$ 4 from
50 patients brings in US\$ 200. The sum assumes that everybody
who comes for nothing will also come for US\$ 4. For one patient that is
small change, and for another it is the bus home.

{{% lectures/code %}}

``` r
units <- read.csv("../../data/unit-costs.csv")
fee <- units$usd[units$item == "session"] # invented, 2022 US$
places <- 50
week_cost <- places * fee    # paid whoever turns up
week_income <- places * fee  # everybody pays the fee
c(cost = week_cost, income = week_income)
```

      cost income 
       200    200 

{{% /lectures/code %}}

## Some stay away

Picture the patients at the door, each with a private limit on what they would pay
for one session. Put up a fee, and those whose limit is lower turn back. The
number left at each price is the **demand**, and its drawing is a
**demand curve**. We do not know ours, so we invent one.

<figure id="fig-demand">
<img src="figures/fig-demand-1.svg" alt="A line falls from 50 patients at no fee to 11 patients at a fee of 6 dollars. A shaded rectangle under the point at 4 dollars and 20 patients stands for an income of 80 dollars. A dashed curve of all fees and patient numbers that would bring in 200 dollars lies above and to the right of the demand line and never meets it." loading="lazy">
<figcaption>Figure 1: An invented demand curve, on which no fee brings in the US$ 200 that the class costs. Shaded: the income at a fee of US$ 4 (US$ of 2022).</figcaption>
</figure>

In <a href="#fig-demand" class="quarto-xref">Figure 1</a>, go from a price across to the solid line, then down. At nothing,
all 50 come. At US\$ 4, only 20
do.

The shaded rectangle, fee times patients, is the income. It comes to US\$
80 of the US\$ 200 needed. The curve
never reaches the dashed line, where the income would be US\$ 200, so on
this invented curve no fee pays for the class.

Had the clinic paid only for each patient who attends,
20 patients would balance the books as well
as 50. The books do not show who has stopped coming.

{{% lectures/code %}}

``` r
demand <- data.frame(fee = 0:6,  # invented, like the clinic
  patients = c(50, 41, 33, 26, 20, 15, 11))
demand$income <- demand$fee * demand$patients
demand
```

      fee patients income
    1   0       50      0
    2   1       41     41
    3   2       33     66
    4   3       26     78
    5   4       20     80
    6   5       15     75
    7   6       11     66

``` r
library(ggplot2)
even <- data.frame(patients = 25:50)
even$fee <- week_cost / even$patients
ggplot(demand, aes(patients, fee)) +
  annotate("rect", xmin = 0, xmax = 20, ymin = 0, ymax = 4,
           fill = "#0f7981", alpha = 0.15) +
  geom_path(colour = "#0f7981", linewidth = 1) +
  geom_point(size = 3) +
  geom_line(data = even, colour = "#8a4b00", linetype = "42",
            linewidth = 1) +
  annotate("text", x = 10, y = 2, label = "income\nUS$ 80") +
  annotate("text", x = 31, y = 7, hjust = 0,
           label = "income of US$ 200", colour = "#8a4b00") +
  annotate("text", x = 31, y = 1.4, label = "demand",
           colour = "#0f7981") +
  scale_y_continuous(breaks = 0:8) +
  labs(x = "Patients who come",
       y = "Fee per session (US$, 2022)")
```

{{% /lectures/code %}}

## How much is "some"?

A loss of three patients per dollar means one thing in a small clinic and another
in a large one, so economists compare percentages. The
**price elasticity of demand** is the percentage change in patients for each 1%
change in price. At -0.5, a price 10% higher goes with about 5% fewer patients,
and the minus sign says that one goes up as the other goes down.

Counted from where you start, a fee raised from US\$ 2 to US\$ 4 gives
-0.39, while lowering it back gives -1.3. The same two
points give two answers, and the repair is to start in the middle.

{{% lectures/walkthrough id="1" %}}
How strongly does the class react when the fee doubles?
<!--slot-->

1.  Divide the change in patients, from 33 to
    20, by the average of the two.

    (20 - 33) / 26.5 = -0.491

2.  Do the same for the fee.

    (4 - 2) / 3 = 0.667

3.  Divide the first by the second.

    -0.491 / 0.667 =
    -0.74

{{% lectures/result %}}

The answer is -0.74, whether the fee goes up or down.
This is the **arc elasticity**.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(q\) for the number of patients and \(p\) for the price, the ordinary
elasticity counts from the start:

$$e = \frac{(q_2 - q_1) / q_1}{(p_2 - p_1) / p_1}$$

The arc elasticity counts from the middle:

$$e_{arc} = \frac{(q_2 - q_1) \,/\, \frac{1}{2}(q_1 + q_2)}{(p_2 - p_1) \,/\, \frac{1}{2}(p_1 + p_2)}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
arc <- function(q1, q2, p1, p2) {
  quantity <- (q2 - q1) / ((q1 + q2) / 2)
  price <- (p2 - p1) / ((p1 + p2) / 2)
  quantity / price
}
round(c(up = arc(33, 20, 2, 4), down = arc(20, 33, 4, 2)), 2)
```

       up  down 
    -0.74 -0.74 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Between 0 and -1, demand is **inelastic**, so a higher fee loses some patients
and still raises more money. Below -1 it is **elastic**, and a higher fee loses
money. Our patients pay nothing today, and from a price of nothing this number
cannot tell a small fee from a huge one.

{{% lectures/deeper %}}
What if the price starts at nothing?
<!--slot-->

A rise from US\$ 0 to US\$ 4 is what percentage? Division by zero has no answer,
though `R` bravely offers one.

With ordinary percentages, `R` says that nobody reacts at all, which is nonsense:
it divided by an infinite percentage. The arc elasticity is
-0.43. But a fee of US\$ 400 that also left 20 patients
would give -0.43 as well.

From a price of zero, the change in price divided by the average price is always
2. The elasticity is half the relative change in patients, and the size of the fee
has dropped out. We need this twice: for the experiment below, and for our own
fee.

{{% lectures/code %}}

``` r
((20 - 50) / 50) / ((4 - 0) / 0) # ordinary percentages
```

    [1] 0

``` r
round(c(fee_4 = arc(50, 20, 0, 4),
        fee_400 = arc(50, 20, 0, 400)), 2)
```

      fee_4 fee_400 
      -0.43   -0.43 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
up <- ((20 - 33) / 33) / ((4 - 2) / 2)
down <- ((33 - 20) / 20) / ((2 - 4) / 4)
round(c(up = up, down = down), 2)
```

       up  down 
    -0.39 -1.30 

{{% lectures/then %}}
How strongly does the class react when the fee doubles?
{{% /lectures/then %}}
{{% lectures/then %}}
What if the price starts at nothing?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The easy comparison fails

To see whether real people take less care when it costs more, we can compare
people with and without insurance, which lowers the price a patient pays. We
have no data of our own on prices, so we turn to MEPS, a large US survey that
recorded the care of 21,747 people in 2022.[^1]

{{% lectures/table id="tbl-cover" %}}

<div class="table-scroll">

| In 2022                    | Insured | Uninsured |
|:---------------------------|--------:|----------:|
| Had any spending on care   |     88% |       45% |
| Spent on each (US\$, 2022) |   7,127 |     1,508 |
| Share the family paid      |     13% |       35% |

</div>

<!--slot-->
Table 1: The uninsured used less care, and their families paid a larger share (US, 2022, MEPS).
{{% /lectures/table %}}

The table looks like an answer. But people who expect rain carry umbrellas, and
people who expect to be ill look for insurance.

Only 1% of the uninsured were 65 or older,
since nearly all Americans of that age have public insurance. The insured are
also two different crowds. Those with public insurance only are far more often
old, unwell and poor than those with private insurance. So we compare people of
the same age.

<figure id="fig-age">
<img src="figures/fig-age-1.svg" alt="Two lines across five age groups. The insured line runs from about 78 to 97 percent, the uninsured line from about 34 to 72 percent. Both rise from young adulthood to old age, and the insured are far higher in every group." loading="lazy">
<figcaption>Figure 2: More of the insured had spending on care at every age (US, 2022, MEPS; unknown ages left out). Only 26 uninsured people were 65 or older.</figcaption>
</figure>

The gap in <a href="#fig-age" class="quarto-xref">Figure 2</a> survives at every age. Among adults of 18 to 64, allowing for
age, sex, income and how they rated their health moves it only from
40 to 36 people in every
100.

We cannot know whether the rest is the price. Falling ill can be what gets
somebody signed up, so the arrow also runs backwards. Adjusting also handles only
what was recorded, and trust in doctors or a clinic round the corner was not.

{{% lectures/deeper %}}
The survey and the adjustment, in detail
<!--slot-->

In our file, spending is everything paid for a person's care, by anybody, apart
from drugs bought without a prescription. Care that nobody paid for is mostly not
counted. Each person has a weight, the number of residents that the person stands
for, so that our averages describe the US population outside institutions.
Counted this way, 15% had no
spending at all.

{{% lectures/table %}}
<div class="table-scroll">

| Who                   | None | Private | Public only |
|:----------------------|-----:|--------:|------------:|
| 65 or older           |   1% |     12% |         34% |
| Health fair or poor   |   9% |      7% |         17% |
| Told of heart disease |   1% |      3% |         10% |
| Poor or nearly poor   |  23% |      6% |         36% |

</div>
<!--slot-->
Who holds which insurance: US households, 2022, weighted.
{{% /lectures/table %}}

Health was rated in the interview, and heart disease means that an adult was once
told of coronary heart disease.

The adjustment is a linear regression, as in
[Drawing the Line](/lectures/biostatistics/cor/), with "any spending" (yes or no)
as the outcome, the survey weights, and adults of 18 to 64 whose health was
recorded. We give no confidence intervals, because our file lacks the variables
that describe how the survey was sampled.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
meps <- read.csv("../../data/meps.csv")
meps$weight <- as.numeric(meps$weight) # room for big sums
meps$any <- meps$spending > 0
nrow(meps)
```

    [1] 21747

``` r
round(100 * weighted.mean(!meps$any, meps$weight), 1)
```

    [1] 15.2

``` r
meps$cover <- ifelse(meps$insurance == "none",
                     "uninsured", "insured")
use <- function(d) c(
  people = nrow(d),
  any_pct = 100 * weighted.mean(d$any, d$weight),
  mean_usd = weighted.mean(d$spending, d$weight),
  family_pct = 100 * sum(d$paid * d$weight) /
    sum(d$spending * d$weight))
used <- sapply(split(meps, meps$cover), use)
round(used)
```

               insured uninsured
    people       20277      1470
    any_pct         88        45
    mean_usd      7127      1508
    family_pct      13        35

``` r
pct <- function(x, w) 100 * weighted.mean(x, w, na.rm = TRUE)
who <- function(d) c(
  aged_65_plus = pct(d$age >= 65, d$weight),
  fair_or_poor = pct(d$health >= 4, d$weight),
  heart_disease = pct(d$heart == 1, d$weight),
  poor_or_near = pct(d$poverty <= 2, d$weight))
kinds <- sapply(split(meps, meps$insurance), who)
round(kinds)
```

                  none private public
    aged_65_plus     1      12     34
    fair_or_poor     9       7     17
    heart_disease    1       3     10
    poor_or_near    23       6     36

``` r
meps$years <- cut(meps$age, c(-1, 17, 34, 49, 64, 120),
  labels = c("0-17", "18-34", "35-49", "50-64", "65+"))
ages <- aggregate(cbind(users = any * weight, weight) ~
                    years + cover, data = meps, sum)
ages$share <- 100 * ages$users / ages$weight
ggplot(ages, aes(years, share, colour = cover, shape = cover,
                 linetype = cover, group = cover)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  expand_limits(y = c(0, 100)) +
  labs(x = "Age (years)", y = "With any spending (%)",
       colour = NULL, shape = NULL, linetype = NULL)
```

``` r
adults <- subset(meps, age >= 18 & age <= 64 & !is.na(health))
plain <- lm(any ~ cover, data = adults, weights = weight)
held <- lm(any ~ cover + age + sex + factor(health) +
             factor(poverty), data = adults, weights = weight)
gap <- 100 * c(plain = coef(plain)[["coveruninsured"]],
               held = coef(held)[["coveruninsured"]])
round(gap)
```

    plain  held 
      -40   -36 

{{% /lectures/code %}}

## An experiment that set the price by lot

The way out is to stop people choosing their price. From 1974 to 1981 the RAND
Health Insurance Experiment shuffled about 2,000 American families, more than
5,800 people, like cards and dealt them into insurance plans.[^2]

Families on **free care** paid nothing. Others paid a share of each bill, the
**coinsurance rate**, from 25% to 95%, up to a yearly limit set by family income.

Piles dealt by chance differ at the start only by chance, in what is recorded and
what is not. So a later difference too large for chance is the work of the plan,
**provided everybody stays where they were put**.

We do not have RAND's raw data, only the averages that Aron-Dine and others
published later.

<figure id="fig-rand">
<img src="figures/fig-rand-1.svg" alt="Two panels of points with horizontal intervals, one row for each of five plans with cost sharing. All points lie to the left of the zero line of free care. The share with any care is lower by 5 to 17 points, spending by about 380 to 850 dollars. The 95 percent plan is furthest left in both. The spending intervals are wide, and that of the 50 percent plan just crosses zero." loading="lazy">
<figcaption>Figure 3: Every plan that made families pay used less care than free care (RAND; US$ of 2011). Lines are 95% confidence intervals.</figcaption>
</figure>

In <a href="#fig-rand" class="quarto-xref">Figure 3</a> each dot is a plan set against free care, and its line is a range of
plausible values (a 95% confidence interval). Every dot lies left of the dashed
line: less than on free care. On the 95% plan, yearly spending per person fell
from US\$ 2,170 to
1,325, a drop of
39%, with plausible values for the drop
from US\$ 612 to
1,078.

The plans do not form a neat ladder, and the range for the small 50% plan reaches
past zero.

{{% lectures/keynumber %}}
17
<!--slot-->

fewer people in every 100 had any spending on care in a year on the 95% plan than
on free care.

{{% /lectures/keynumber %}}
{{% lectures/code %}}

``` r
plans <- c("Free care", "25% share", "Mixed", "50% share",
           "Individual deductible", "95% share")
rand <- data.frame(
  plan = factor(plans, plans),
  families = c(626, 224, 172, 130, 451, 382),
  any_diff = c(0, -7.9, -5.3, -10.0, -12.4, -17.0), # points
  any_se = c(NA, 1.5, 1.5, 1.9, 1.2, 1.5),
  usd_diff = c(0, -648, -377, -535, -473, -845), # 2011 US$
  usd_se = c(NA, 152, 178, 283, 121, 119),
  gone_pct = c(12, 26, 26, 21, 28, 37)) # refused or left
rand$any_pct <- 93.1 + rand$any_diff  # 93.1: free care
rand$usd <- 2170 + rand$usd_diff      # 2170: free care
rand[c("plan", "families", "any_pct", "usd")]
```

                       plan families any_pct  usd
    1             Free care      626    93.1 2170
    2             25% share      224    85.2 1522
    3                 Mixed      172    87.8 1793
    4             50% share      130    83.1 1635
    5 Individual deductible      451    80.7 1697
    6             95% share      382    76.1 1325

``` r
two <- c("Any spending\n(people in 100)",
         "Spent a year\n(US$, 2011)")
side <- function(i, diff, se) data.frame(plan = rand$plan,
  diff = diff, se = se, what = factor(two[i], two))
both <- rbind(side(1, rand$any_diff, rand$any_se),
              side(2, rand$usd_diff, rand$usd_se))
ggplot(subset(both, plan != "Free care"), aes(diff, plan)) +
  geom_vline(xintercept = 0, linetype = "42") +
  geom_pointrange(aes(xmin = diff - 1.96 * se,
                      xmax = diff + 1.96 * se),
                  colour = "#0f7981") +
  facet_wrap(~what, scales = "free_x") +
  scale_x_continuous(n.breaks = 3) +
  scale_y_discrete(limits = rev, labels = function(x) {
    sub("Individual deductible", "95% outside\nhospital", x)
  }) +
  labs(x = "Difference from free care (dashed)", y = NULL)
```

{{% /lectures/code %}}

## What the experiment does not settle

Some families did not stay. Of those offered free care, 12%
refused or left early, and on the 95% plan 37% did. A plan that
pays little is easy to turn down. If families who expected large bills turned it
down more often, those who stayed were healthier, and the plan looks thriftier
than it is. There is also less reason to send in a claim that will not be paid.

The economists who re-analysed it pushed both problems to a worst case. The gap
of 17 in 100 then shrinks to 8, and the gap in dollars does not survive. Their
verdict was that price does affect spending, but that the published sizes could
be a good deal too large.

You will meet "the RAND elasticity of -0.2" everywhere. Other fair ways of
summing up the same plans give from -0.04 to -0.6. These were families with adults
under 62, about fifty years ago. Ours are heart patients, many of them older, who
live somewhere else.

{{% lectures/deeper %}}
The plans, and can we get the published numbers back?
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Plan                  | Families | Any care | Spent (US\$) |
|:----------------------|---------:|---------:|-------------:|
| Free care             |      626 |    93.1% |        2,170 |
| 25% share             |      224 |    85.2% |        1,522 |
| Mixed                 |      172 |    87.8% |        1,793 |
| 50% share             |      130 |    83.1% |        1,635 |
| Individual deductible |      451 |    80.7% |        1,697 |
| 95% share             |      382 |    76.1% |        1,325 |

</div>
<!--slot-->
Averages per person and year, US\$ of 2011.
{{% /lectures/table %}}

The families lived in six places in the United States. The "mixed" plan charged 25%, and 50% for dental and outpatient mental care. The
"individual deductible" plan charged 95% outside hospital and nothing inside.
About one person in three who had a yearly limit reached it in a year. The plans
were drawn to spread age, income and health evenly, and the averages are adjusted
for the place and month in which a family joined.

The averages are per person-year (one person for one year), but the lot was drawn
for families, whose members are alike. The standard errors allow for that. Count
families, not person-years, when you judge how much evidence there is. Spending in
hospital moved much less than spending outside it, perhaps because serious illness
leaves less to choose. In dollars, most of the drop is already there on the 25%
plan: the big step is from free to paying something.

The famous -0.2 does not fall out of this table. It came from RAND's own model,
built on the experiment, of how episodes of illness start. What we can compute is
the arc elasticity from free care to the 95% and the 25% plans.

The paper reports -0.234 and -0.180. We get
-0.242 and
-0.176. Close, because from zero the price drops
out. (With the yearly limit, people on the 95% plan paid 76% of their bills on
average; that would change nothing.) The match is not exact, though, and rounding
of the printed averages might explain the gap, so we try that.

It cannot. Their number rests on something that the printed table does not show.
Our guess, and only a guess, is that they compared each pair of plans in a
separate adjusted analysis.

{{% lectures/code %}}

``` r
round(c(to_95 = arc(2170, 2170 - 845, 0, 0.95),
        to_25 = arc(2170, 2170 - 648, 0, 0.25)), 3)
```

     to_95  to_25 
    -0.242 -0.176 

``` r
ends <- expand.grid(free = c(2169.5, 2170.5),
                    less = c(844.5, 845.5))
round(range(with(ends, arc(free, free - less, 0, 0.95))), 4)
```

    [1] -0.2420 -0.2415

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Want, need and demand

A **want** is something a person would like to have. A **need**, as health
economists often use the word, is care that the person could benefit from. What
people demand also depends on what is in their pocket. Somebody with high blood
pressure and no complaints may need treatment that they neither want nor demand.

{{% lectures/deeper %}}
Why want care at all, and is more of it wasted?
<!--slot-->

Michael Grossman's answer, in 1972, was that we want health, and care is one way
to make it.[^3] In his model health is a **stock**, rather like savings: it
wears away, faster as we age, and we can top it up with time and money. A session
is bought for a benefit that comes later, if at all, and that the buyer often
cannot judge.

Economists call the extra care that people use when it is cheap **moral hazard**.
It sounds like an accusation, yet some of that care is worth having. In a
lottery for insurance in Oregon, met further down, the winners also had less
medical debt than the losers.

{{% /lectures/deeper %}}

A fee would be a fine filter if people gave up only the care that would not help
them.

## A price does not read the diagnosis

RAND looked at this. Two doctors who did not know the plan read the records of
1,132 adults admitted to hospital. They judged 22% of admissions inappropriate on
plans where every service cost something and 24% on free care, a difference that
could well be chance. Paying a share did not pick out the needless ones.[^4]

For the average participant, free care made no detectable difference to eight
measures of health and health habits. It did help people with poor eyesight to see
better, and lowered the diastolic pressure (the lower number) by 3 mm Hg in people
with low incomes and high blood pressure.[^5]

A later study is closer to a heart clinic. US public insurance gave 65-year-olds
a yearly drug budget, beyond which medicines cost much more, and the month of
birth decided, almost by accident, how large it was.
Those with smaller budgets took fewer drugs, and more of them died: with a budget
about a quarter smaller, the monthly death rate was about 14% higher. People at
high risk of a heart attack cut back on statins (cholesterol drugs) more than
people at low risk.[^6] This was not an experiment, though it comes close.

Lower prices have effects too. In 2008 Oregon drew lots among uninsured people
with low incomes for the chance to apply for public insurance. In the first year
the winners used more care and reported better health.[^7]

## Back to the fee

We have no elasticity of our own, so we try a range, starting with the famous
one.

{{% lectures/walkthrough id="2" %}}
If our patients reacted with an elasticity of -0.2, how much would the class be short?
<!--slot-->

1.  Find how many of the 50 stay. From free, a short rule does it.

    50 × (1 - 0.2) / (1 + 0.2) = 33.3

2.  Multiply by the fee to get the weekly income.

    33.3 × 4 = US\$ 133

3.  Take the income from the weekly cost.

    200 - 133 = US\$
    67

{{% lectures/result %}}

The class would be about US\$ 67 a week short,
with 17 of its 50 places empty.

{{% /lectures/result %}}
{{% lectures/formula %}}

From free, the arc elasticity is <span class="lc-nowrap">\((q_2 - q_1) / (q_1 + q_2)\).</span> Turned round:

$$q_2 = q_1 \, \frac{1 + e}{1 - e}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
e <- c(-0.04, -0.2, -0.6) # the range in the re-analysis
stay <- places * (1 + e) / (1 - e)
data.frame(elasticity = e, patients = round(stay, 1),
           income = round(fee * stay),
           short = round(week_cost - fee * stay))
```

      elasticity patients income short
    1      -0.04     46.2    185    15
    2      -0.20     33.3    133    67
    3      -0.60     12.5     50   150

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The same rule with the mildest reaction, -0.04, leaves the class about US\$
15 a week short. With the strongest, -0.6, it is
US\$ 150 short and has lost most of its patients.

These are not forecasts. From free, the size of the fee drops out, so the same
patient numbers would come out for a fee of US\$ 400, which nobody believes. They
were also measured on other people, for other care, under yearly limits.

One conclusion needs no elasticity at all. At a fee equal to the cost of a place,
the class breaks even only if **not one patient** stays away. A higher fee needs
fewer patients, at US\$ 8 only 25, but asks more of each.

## At the door

You report to the director that a fee may keep away patients who need care. The
lottery found less care where families paid a share, though it is less sure how
much less. Comparing the insured with the uninsured cannot measure that, however
we adjust. We cannot say how many of our patients a fee would keep away, whether
they needed the class, or whether the class does anybody good.

{{% lectures/takeaway %}}

A price keeps patients away and does not reliably spare those who need the care.
A fee of US\$ 4 covers our invented class only if all 50 patients
still come.

{{% /lectures/takeaway %}}

The director reads this twice. "If we try a fee, then," says the director,
"somebody counts who stops coming, and we find out who they are."

[^1]: Agency for Healthcare Research and Quality. (2024). *Medical Expenditure
    Panel Survey, HC-243: 2022 full year consolidated data file* &#91;Dataset&#93;.
    [Documentation and files](https://meps.ahrq.gov/mepsweb/data_stats/download_data_files_detail.jsp?cboPufNumber=HC-243).
    Our copy, [meps.csv](/lectures/data/meps.csv), keeps the people with a
    person-level weight and a few of the columns.

[^2]: Aron-Dine, A., Einav, L., & Finkelstein, A. (2013). The RAND Health
    Insurance Experiment, three decades later. *Journal of Economic Perspectives*,
    27(1), 197--222. <https://doi.org/10.1257/jep.27.1.197>. The figures used here
    are in its Tables 1 to 4. The shares refusing or leaving are adjusted for site
    and starting month, and leave out one site.

[^3]: Grossman, M. (1972). On the concept of health capital and the demand
    for health. *Journal of Political Economy*, 80(2), 223--255.
    <https://doi.org/10.1086/259880>

[^4]: Siu, A. L., Sonnenberg, F. A., Manning, W. G., Goldberg, G. A.,
    Bloomfield, E. S., Newhouse, J. P., & Brook, R. H. (1986). Inappropriate use of
    hospitals in a randomized trial of health insurance plans. *New England Journal
    of Medicine*, 315(20), 1259--1266.
    <https://doi.org/10.1056/NEJM198611133152005>

[^5]: Brook, R. H., Ware, J. E., Rogers, W. H., et al. (1983). Does free care
    improve adults' health? Results from a randomized controlled trial. *New
    England Journal of Medicine*, 309(23), 1426--1434.
    <https://doi.org/10.1056/NEJM198312083092305>

[^6]: Chandra, A., Flack, E., & Obermeyer, Z. (2024). The health costs of
    cost sharing. *The Quarterly Journal of Economics*, 139(4), 2037--2082.
    <https://doi.org/10.1093/qje/qjae015>

[^7]: Finkelstein, A., Taubman, S., Wright, B., et al. (2012). The Oregon
    health insurance experiment: evidence from the first year. *The Quarterly
    Journal of Economics*, 127(3), 1057--1106.
    <https://doi.org/10.1093/qje/qjs020>
