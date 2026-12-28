---
title: Paying for Bad Luck
description: >-
  One bad night can cost more than a year's wages. We find out why a group can
  carry what a person cannot, why a voluntary pool can empty itself, and how
  insurance changes what patients and clinics do.
date: 2024-07-20T00:00:00.000Z
weight: 30
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/insurance/
  - /lectures/health-econ/insurance/slide/
params:
  kind: lecture
---


The last chapter ended badly for the small fee: [a price keeps patients
away](/lectures/health-economics/demand/), also those who need care. The director, who
holds the budget, asks: "Then who pays when somebody falls ill?"

Think of an invented patient, with a wage and some savings. One night their chest
hurts, and by morning they are alive, on a ward and in debt. The amounts are made
up, in US dollars of 2022.

Their wage is US\$ 6,000 a year, their savings US\$ 4,000 and the
bill US\$ 8,400: 1.4 years of wages. After paying it
they have US\$ 1,600 to live on. The obvious advice is to
save for such a night. How large can it be?

{{% lectures/code %}}

``` r
wage <- 6000    # a year of wages, invented
savings <- 4000 # invented
bill <- 8400    # one night and what followed, invented
bill / wage
```

    [1] 1.4

{{% /lectures/code %}}

## A few people spend most of the money

The Medical Expenditure Panel Survey, MEPS, follows households in the United
States. For 2022 it records what was spent on each person's care, by insurer,
government and family together.[^1] People in institutions, such as nursing
homes, are not in it.

It is a sample, so each record has a **weight**, the number of people it stands
for. On average US\$ 6,765 was spent on each of
333 million people. Line them up, most expensive
first, and add up the money down the line.

<figure id="fig-unequal">
<img src="figures/fig-unequal-1.svg" alt="A curve that shoots upward and then flattens. The most expensive 1% of people account for 22% of spending, 5% for 50% and 10% for 66%. It lies far above the diagonal line of equal spending." loading="lazy">
<figcaption>Figure 1: A few people account for most health spending (MEPS 2022, weighted). Dashed: equal spending.</figcaption>
</figure>
{{% lectures/keynumber %}}
50%
<!--slot-->

of all health spending went on the most expensive 5 people in 100.

{{% /lectures/keynumber %}}

The cheaper half of the population accounted for only 3%. The person in
the middle of the line cost US\$ 1,361, far below the average, and
15% cost nothing at all. The amounts are American; the shape of
<a href="#fig-unequal" class="quarto-xref">Figure 1</a> is what matters.

{{% lectures/code %}}

``` r
meps <- read.csv("../../data/meps.csv")
meps$weight <- as.numeric(meps$weight) # large sums ahead
nrow(meps)
```

    [1] 21747

``` r
sum(meps$weight) / 1e6 # million people
```

    [1] 333.0533

``` r
average <- weighted.mean(meps$spending, meps$weight)
round(average)
```

    [1] 6765

``` r
ranked <- meps[order(-meps$spending), ]
people <- cumsum(ranked$weight) / sum(ranked$weight)
money <- cumsum(ranked$weight * ranked$spending)
money <- money / max(money)
top <- c(0.01, 0.05, 0.10, 0.50)
share <- sapply(top, function(p) max(money[people <= p]))
from <- sapply(top, function(p) min(ranked$spending[people <= p]))
data.frame(top, share = round(share, 3), from)
```

       top share  from
    1 0.01 0.217 80990
    2 0.05 0.497 30206
    3 0.10 0.659 16202
    4 0.50 0.972  1362

``` r
middle <- ranked$spending[which(people >= 0.5)[1]] # the median
nothing <- weighted.mean(meps$spending == 0, meps$weight)
c(median = middle, spent_nothing = round(nothing, 3))
```

           median spent_nothing 
         1361.000         0.152 

``` r
library(ggplot2)
curve <- data.frame(people = c(0, people), money = c(0, money))
curve <- curve[!duplicated(round(curve$people, 3)), ]
marks <- data.frame(people = top[1:3], money = share[1:3])
marks$text <- paste0("top ", 100 * marks$people, "%: ",
                     round(100 * marks$money), "%")
percent <- function(x) paste0(100 * x, "%")
comma <- function(x) format(x, big.mark = ",") # for axes
ggplot(curve, aes(people, money)) +
  geom_abline(linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = marks, size = 3, colour = "#8a4b00") +
  geom_text(data = marks, aes(label = text), hjust = 0,
            nudge_x = 0.02, nudge_y = c(0.075, 0, 0)) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  labs(x = "People, from the most expensive down",
       y = "Share of all spending")
```

{{% /lectures/code %}}

## Nobody can save for it alone

The top 1% begins at US\$ 80,990 in one year. Putting aside the whole
average, US\$ 6,765, every year would take 12
years to reach that. The bad year does not wait for the account to fill: it may be this one, or never
come. We can say fairly well how often expensive years happen, and hardly at all whose they
will be.

## A group can carry what one person cannot

So let people pay the same contribution, a **premium**, into a **pool** that pays
the bills.

Say such a night comes to one person in ten in a year, and ten people agree to
split any bill. If exactly one has it, each pays US\$ 840 instead of
one paying US\$ 8,400. But in about
7 years in 100, three or more have
it. Ten people are still gambling.

How large a group is safe? We draw 2,000 simulated groups of each size from the
real spending in MEPS and see what each costs per member.

<figure id="fig-pool">
<img src="figures/fig-pool-1.svg" alt="Four horizontal lines, one for each group size. For one person the line runs from 0 to about 55,000 dollars. For ten it ends near 23,000, for a hundred near 12,000, and for a thousand it is short, from about 5,600 to 8,300, around the average." loading="lazy">
<figcaption>Figure 2: Cost per member in 2,000 drawn groups. Line: the middle 95% of groups. Dot: the middle one. Dashed: the population average.</figcaption>
</figure>

Here a group of ten still has a 9% chance of
costing more than twice the average. With a thousand members, 95 groups in 100
cost between US\$ 5,600 and
8,300 a head (<a href="#fig-pool" class="quarto-xref">Figure 2</a>). This is the **law of large
numbers**: the average of many independent draws settles near the average of
all, as when [averages behaved better than single
patients](/lectures/biostatistics/data/#averages-behave). The catch is the word
*independent*: an epidemic strikes many at once, and then a large pool is not
much safer.

{{% lectures/takeaway %}}

Pooling does not make care cheaper. It swaps a small chance of a ruinous bill for
a sure, modest one.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
set.seed(1)
sizes <- c(1, 10, 100, 1000)
pools <- sapply(sizes, function(n) replicate(2000, mean(
  sample(meps$spending, n, replace = TRUE, prob = meps$weight))))
colnames(pools) <- sizes
spread <- apply(pools, 2, quantile, c(0.025, 0.5, 0.975))
round(spread)
```

              1    10   100 1000
    2.5%      0  1110  3812 5554
    50%    1448  4869  6330 6687
    97.5% 55261 22706 11588 8261

``` r
colMeans(pools > 2 * average) # groups at twice the average
```

         1     10    100   1000 
    0.1335 0.0940 0.0140 0.0000 

``` r
ranges <- data.frame(size = factor(sizes, rev(sizes)),
  low = spread[1, ], mid = spread[2, ], high = spread[3, ])
ggplot(ranges, aes(y = size)) +
  geom_vline(xintercept = average, linetype = "dashed") +
  geom_linerange(aes(xmin = low, xmax = high), linewidth = 2.5,
                 colour = "#0f7981") +
  geom_point(aes(x = mid), size = 4, colour = "#8a4b00") +
  scale_x_continuous(labels = comma) +
  scale_y_discrete(labels = c("1,000", "100", "10", "1")) +
  labs(x = "Cost per member (US$ of 2022)",
       y = "People in the group")
```

{{% /lectures/code %}}

## Why pay more than you expect to lose?

The **expected loss** is the chance times the loss: one in ten times
US\$ 8,400, or US\$ 840.
An insurer must charge at least that, and more to run its office. Why buy
something that costs more than it pays back on average?

Because a dollar is not always worth the same. The dollar that buys
this month's rice matters more than the one that buys a second pair of shoes.
Economists call what money is worth to a person its **utility**, and assume that
each extra dollar adds less than the one before. For an example we take the square
root of the money, the number that times itself gives the sum. That is our choice,
not a measurement of anybody.

{{% lectures/walkthrough id="1" %}}
What would our patient pay to be certain?
<!--slot-->

1.  Without insurance a year ends one of two ways, good nine times in ten and bad
    once. Left to live on:

    good: 10,000, bad: 1,600

2.  Count what each is worth to them: its square root.

    good: 100, bad: 40

3.  Average the two, each by its chance.

    0.9 × 100 + 0.1 × 40 = 94

4.  Which sure sum is worth 94 too?

    94 × 94 = 8,836

{{% lectures/result %}}

A sure US\$ 8,836 is as good to them as the gamble. So paying up to US\$
1,164 for full cover leaves them no worse off, although they
expect to lose only US\$ 840.

{{% /lectures/result %}}
{{% lectures/formula %}}

The average in step 3 is the **expected utility**. With \(p\) for the chance,
\(W\) for what the person has, \(L\) for the loss and \(u\) for utility:

$$\begin{aligned}
EU = {} & (1 - p)\, u(W) \\
 & + p\, u(W - L)
\end{aligned}$$

A utility curve that bends over like this one is called **concave**.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
wealth <- wage + savings # money to live on this year
chance <- 0.1            # of the bad night, invented
expected_loss <- chance * bill
eu <- (1 - chance) * sqrt(wealth) + chance * sqrt(wealth - bill)
sure <- eu^2 # the sure amount with the same utility
c(expected_loss = expected_loss, expected_utility = eu,
  sure_amount = sure, most_to_pay = wealth - sure)
```

       expected_loss expected_utility      sure_amount      most_to_pay 
                 840               94             8836             1164 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The curve is what a sure sum is worth, the straight line what a gamble is worth.

<figure id="fig-utility">
<img src="figures/fig-utility-1.svg" alt="A rising curve that bends over, with a straight dashed line beneath it from the bad year at 1,600 dollars to the good year at 10,000. At utility 94 a short orange bar joins a circle on the curve at 8,836 dollars to a triangle on the straight line at 9,160." loading="lazy">
<figcaption>Figure 3: The invented patient, with utility as the square root of money. From the circle to the triangle is what they would give up, beyond the expected loss, to be certain.</figcaption>
</figure>

Preferring a sure amount to a gamble with the same average is being **risk
averse**. It leaves room for an insurer, who can live on a premium above US\$
840 plus costs and below US\$ 1,164. This is a
model. Real people do not always follow it, and many cannot pay any premium.

{{% lectures/code %}}

``` r
shape <- data.frame(money = seq(0, 10500, 50))
shape$utility <- sqrt(shape$money)
years <- data.frame(money = c(wealth - bill, wealth))
years$utility <- sqrt(years$money)
both <- data.frame(money = c(sure, wealth - expected_loss),
                   utility = eu)
ggplot(shape, aes(money, utility)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_line(data = years, linetype = "dashed") +
  geom_line(data = both, colour = "#8a4b00", linewidth = 2) +
  geom_point(data = years, size = 3) +
  geom_point(data = both, size = 3, shape = c(16, 17),
             colour = "#8a4b00") +
  annotate("text", x = 2000, y = 37, hjust = 0, vjust = 1,
           label = "bad year:\n1,600 left") +
  annotate("text", x = 11000, y = 114, hjust = 1,
           label = "good year: 10,000") +
  annotate("segment", x = 9000, xend = 9000, y = 91, yend = 59) +
  annotate("text", x = 11000, y = 55, hjust = 1, vjust = 1,
           label = paste("both worth 94:", "8,836 for sure (circle)",
                         "or the gamble, 9,160",
                         "on average (triangle)", sep = "\n")) +
  scale_x_continuous(labels = comma,
                     breaks = c(0, 5000, 10000)) +
  coord_cartesian(xlim = c(0, 11000), ylim = c(0, 118)) +
  labs(x = "Money to live on (US$ of 2022)", y = "Utility")
```

{{% /lectures/code %}}

## The healthy walk out

So let us sell insurance at one price, as an insurer that cannot, or may not, ask
about health. Picture a buffet with a single price: the hungriest come, and as the price rises to cover them, light eaters
stay home. Buyers know their health better than the seller, so the most expensive
to insure are the keenest to buy. This is **adverse selection**.

{{% lectures/walkthrough id="2" %}}
Who is left when five people can leave?
<!--slot-->

1.  Five invented people each expect to cost this much in a year, in US\$. None
    will pay more than that.

    1,000 · 2,000 · 3,000 · 6,000 · 13,000

2.  The price is the average of all five.

    5,000

3.  The 3 who expect less than that leave. The new price is
    the average of the rest.

    6,000 · 13,000

    9,500

4.  The one expecting 6,000 leaves too.

    13,000

{{% lectures/result %}}

One person is left, paying exactly what they expect to cost, so nothing is shared.
Each rise in price drives out the cheaper buyers, which raises the price again.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
few <- c(1000, 2000, 3000, 6000, 13000) # invented
price1 <- mean(few)                     # everybody in
price2 <- mean(few[few >= price1])       # those who stayed
price3 <- mean(few[few >= price2])
c(price1, price2, price3)
```

    [1]  5000  9500 13000

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Does this happen with real spending? We expect each person in MEPS to cost the
average for their age and self-rated health, from US\$
1,780 for a child in excellent health to US\$ 34,329 for
someone of 65 or more in poor health.

Our simulated market is only as good as its assumptions. There is one price, the buyers' average expected cost,
with no office costs or profit. You buy if it is at most your own expected cost.
Insurance does not change spending.

With everybody in, the price is US\$ 6,554. After one round only
47% remain, and the price rises to US\$ 10,318. By
round 5 it is US\$ 34,329 and
0.7% are insured, the oldest in the poorest health. This
is a **death spiral**.

<figure id="fig-spiral">
<img src="figures/fig-spiral-1.svg" alt="Two panels. In the upper one the price rises round by round and then levels off, most steeply when people pay no more than their expected cost. In the lower one the share insured falls from 100% to about 1%, 12% and 49% for multiples of 1, 1.25 and 2." loading="lazy">
<figcaption>Figure 4: A simulated market built on MEPS 2022, when people pay up to 1, 1.25 or 2 times their expected cost.</figcaption>
</figure>

Let people pay more than they expect to cost, and the spiral slows but does not
stop: in <a href="#fig-spiral" class="quarto-xref">Figure 4</a>,
12% stay at 1.25 times their expected cost and
49% at twice. This is no forecast for a real market.
The mechanism is the lesson, not the numbers.

{{% lectures/deeper %}}
Who worked this out, and what our market leaves out
<!--slot-->

George Akerlof showed how a market can shrink when one side knows more, using
used cars, where it is the seller who does.[^2] Michael Rothschild and
Joseph Stiglitz worked it out for insurance.[^3]

Real insurers ask questions, charge the old more, or offer thinner cover at a
lower price to sort their buyers, which is what Rothschild and Stiglitz studied. A
health rating given during the year partly reflects what happened in it, so it
knows more than a buyer would know beforehand. The
292 records without an age or a health rating are
left out. From round 5 on, those still inside have the
highest expected cost of all, so the price equals that cost and nobody else
leaves.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
known <- meps[!is.na(meps$age) & !is.na(meps$health), ]
ages <- cut(known$age, c(-1, 17, 34, 49, 64, 120),
            labels = c("0-17", "18-34", "35-49", "50-64", "65+"))
health <- factor(known$health, labels = c("excellent",
  "very good", "good", "fair", "poor"))
cells <- list(health = health, age = ages)
people_in <- tapply(known$weight, cells, sum)
spent_by <- tapply(known$weight * known$spending, cells, sum)
cost <- spent_by / people_in # expected cost of each group
round(cost)
```

               age
    health       0-17 18-34 35-49 50-64   65+
      excellent  1780  2164  4017  4167  6445
      very good  2898  3769  4300  7142  9260
      good       3658  6586  6680  8509 14218
      fair       8961  6944  9866 15384 20025
      poor      22400 16744 22687 22453 34329

``` r
spiral <- function(multiple, rounds = 6) {
  inside <- people_in > 0 # at first, everybody
  run <- NULL
  for (i in 1:rounds) {
    price <- sum(spent_by[inside]) / sum(people_in[inside])
    insured <- sum(people_in[inside]) / sum(people_in)
    run <- rbind(run, data.frame(multiple, round = i, price,
                                 insured))
    inside <- inside & multiple * cost >= price
  }
  run
}
pure <- spiral(1)
data.frame(round = pure$round, price = round(pure$price),
           insured = round(pure$insured, 3))
```

      round price insured
    1     1  6554   1.000
    2     2 10318   0.466
    3     3 17477   0.124
    4     4 23200   0.041
    5     5 34329   0.007
    6     6 34329   0.007

``` r
runs <- rbind(spiral(1), spiral(1.25), spiral(2))
runs$pays <- factor(runs$multiple,
                    labels = paste0(c(1, 1.25, 2), "\u00d7"))
parts <- c("Price (US$ of 2022)", "Share insured (%)")
long <- data.frame(round = runs$round, pays = runs$pays,
  value = c(runs$price, 100 * runs$insured),
  part = factor(rep(parts, each = nrow(runs)), parts))
ggplot(long, aes(round, value, colour = pays, linetype = pays,
                 shape = pays)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  facet_wrap(~part, ncol = 1, scales = "free_y") +
  expand_limits(y = 0) +
  scale_x_continuous(breaks = 1:6) +
  scale_y_continuous(labels = comma) +
  scale_colour_manual(
    values = c("#8a4b00", "#0f7981", "#484d54")) +
  labs(x = "Round", y = NULL, colour = "Pays up to",
       linetype = "Pays up to", shape = "Pays up to")
```

{{% /lectures/code %}}

## Make everybody join

One answer is to close the door: cover is **compulsory**, so the healthy cannot
leave.

The price then stays at US\$ 6,554, and
53% pay more than they
expect to cost this year. Certainty is worth something to them, and many will be
old or ill one day, but the healthy are helping to pay for the sick. A premium set by
income also asks the better off to help the poorer. Arithmetic cannot make that
choice.

Indonesia's national insurance, JKN, is compulsory, and the state pays for the
poor and near-poor. Some 30 million others without a salaried job should pay for
themselves, and many do not, a 2021 study reports.[^4]
A rule to join is only as strong as the way the money is collected.

{{% lectures/code %}}

``` r
everyone <- sum(spent_by) / sum(people_in)
round(everyone)
```

    [1] 6554

``` r
sum(people_in[cost < everyone]) / sum(people_in)
```

    [1] 0.5336156

{{% /lectures/code %}}

## Once insured, we use more care

"Everybody is in," says the director. "Will they use the same amount of care as
before?" MEPS, people under 65:

{{% lectures/table %}}
<div class="table-scroll">

| Cover   | Spending (US\$) | Office visits |
|:--------|----------------:|--------------:|
| None    |           1,316 |           1.5 |
| Private |           5,674 |           5.8 |
| Public  |           5,209 |           5.1 |

</div>
<!--slot-->
Averages for a year, people under 65. The table cannot say why they differ.
{{% /lectures/table %}}

The insured have far more spent on them. We cannot call that the effect of insurance:
the groups differ in age, income and health, and people who expect to need care
have a reason to get covered. An association is not a cause.

A lottery settles more, because chance makes winners and losers alike on average.
In 2008 Oregon drew names to decide which uninsured low-income adults might apply
for Medicaid, a public insurance. After about a year, gaining cover had raised the
chance of a hospital admission by 2.1 points, about 30%, and of an outpatient
visit by 35%. Fewer paid anything out of pocket, and they reported better
health.[^5]

That extra care is **moral hazard**, which sounds like an accusation and need not
be one. Some of it people needed and could not afford. Some may be of little
value, taken because somebody else pays. The number alone does not say which.

The usual remedy is **cost sharing**: the patient pays part of the bill, often up
to a cap. In our
patient's sum, with the bill unchanged, paying a fifth takes away little
protection, and having no insurance takes away a lot. But for somebody with less money the same fifth is a bigger bite, and
cost sharing may keep away needed care too.

{{% lectures/deeper %}}
How much protection does a share of the bill take away?
<!--slot-->

The RAND experiment, which you met with [the price of
care](/lectures/health-economics/demand/), found that people who paid a larger share
spent less.[^6] Cost sharing saves the pool money and takes away some
protection. A **deductible** means that you pay the first so much of a bill yourself. With a
**co-insurance** you pay a share of it. A **co-payment** is a fixed fee per visit.

Here is a co-insurance for our patient, with an insurer that has no office costs
and a bill that stays the same whatever they pay.

{{% lectures/table %}}
<div class="table-scroll">

| Patient pays   | Premium | Left in bad year | Worth |
|:---------------|--------:|-----------------:|------:|
| Nothing        |     840 |            9,160 | 9,160 |
| A fifth        |     672 |            7,648 | 9,152 |
| Half           |     420 |            5,380 | 9,106 |
| All (no cover) |       0 |            1,600 | 8,836 |

</div>
<!--slot-->
US\$ a year. Worth is the sure sum that is as good to them as that way of paying.
{{% /lectures/table %}}

Paying a fifth of the bill lowers the worth by only US\$
8: the US\$
168 saved on the premium nearly makes up for
the larger bill in a bad year. Going without insurance lowers it by US\$
324. Small risks hardly matter to a curve like
this, and large ones matter a lot. So a modest share with a cap has a case. The
sum leaves the bill unchanged, which is not why cost sharing is used: when it does
reduce care, it may reduce the needed kind, as the last chapter showed.

{{% lectures/code %}}

``` r
cover <- function(share) {
  premium <- chance * (1 - share) * bill
  good <- wealth - premium       # a year without the night
  bad <- good - share * bill     # a year with it
  u <- (1 - chance) * sqrt(good) + chance * sqrt(bad)
  data.frame(share, premium, bad_year = bad, worth = round(u^2))
}
do.call(rbind, lapply(c(0, 0.2, 0.5, 1), cover))
```

      share premium bad_year worth
    1   0.0     840     9160  9160
    2   0.2     672     7648  9152
    3   0.5     420     5380  9106
    4   1.0       0     1600  8836

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
under65 <- meps[which(meps$age < 65), ]
round(sapply(split(under65, under65$insurance), function(g) c(
  spending = weighted.mean(g$spending, g$weight),
  office_visits = weighted.mean(g$visits, g$weight))), 1)
```

                    none private public
    spending      1316.0  5674.3 5208.8
    office_visits    1.5     5.8    5.1

{{% lectures/then %}}
How much protection does a share of the bill take away?
{{% /lectures/then %}}
{{% /lectures/code %}}

## How the clinic is paid changes what it does

Insurance changes the price for the patient. The pool must also pay those who
treat them, and there the incentives run the other way.

{{% lectures/table %}}
<div class="table-scroll">

| Way of paying | It rewards | The worry |
|:-----------------------|:-----------------------|:-----------------------|
| **Fee for service:** each visit or test | doing more | care that is not needed |
| **Capitation:** a fixed sum per person registered | registering people, spending little | too little care, sending patients on |
| **Case-based:** a sum per admission, by type of case | more cases, each cheaper | early discharge, cases recorded as more severe |

</div>
<!--slot-->
Three ways of paying.
{{% /lectures/table %}}

These are pulls, not what every clinician does. In our programme, paid per
session, a clinic gains by offering more; paid per patient, by offering
fewer.

{{% lectures/deeper %}}
Who carries the risk, and what gets written down
<!--slot-->

Under capitation the clinic carries the risk of an expensive year, under fee for
service the pool does, and many systems mix the methods.

According to the study of JKN above, it pays primary care mostly by capitation,
and hospitals by the diagnosis codes recorded for each case. The hospital groups
are called INA-CBG, and each group for inpatients came in three levels of
severity, the more severe at a higher price.[^7]

Between 2015 and 2017 the gaps between those prices were on average narrowed. In
national claims, the share of admissions recorded at the most severe level fell
from 6.05% to 5.46%, and the authors attribute part of that fall to the new
prices. They had no comparison group, and the effect was small.

{{% /lectures/deeper %}}

## What we tell the director

Who pays when somebody falls ill? With insurance, everybody who pays into the
pool, and the patient for any share of their own. Where the state pays premiums,
taxpayers pay too.

{{% lectures/takeaway %}}

The bill for one bad night is paid mostly by the many who did not have one.

{{% /lectures/takeaway %}}

A voluntary pool at one price can lose its healthy members, and compulsion stops
that by making some pay more than they expect to cost. Cover changes how much care
is used, and the way of paying changes what clinics are rewarded for.

We cannot say how risk averse real people are, or what a real market would do: our
spiral rests on assumptions we chose. MEPS describes one country in one year. Nor
can we say that extra care is waste, or that less care is harmless.

"Good," says the director. "Insurance spreads the risk. Now tell me about the
people it does not cover, or covers badly. Two households get the same bill. Do
they feel the same thing?"

They do not, and measuring the difference is the work of
[Who Pays?](/lectures/health-economics/equity/)

[^1]: Agency for Healthcare Research and Quality. *Medical Expenditure Panel
    Survey, HC-243: 2022 Full Year Consolidated Data File*.
    <https://meps.ahrq.gov/data_stats/download_data_files_detail.jsp?cboPufNumber=HC-243>.
    The columns we use are in [meps.csv](/lectures/data/meps.csv). The data are for
    statistics only.

[^2]: Akerlof, G. A. (1970). The market for "lemons": quality uncertainty and
    the market mechanism. *The Quarterly Journal of Economics*, 84(3), 488--500.
    <https://doi.org/10.2307/1879431>

[^3]: Rothschild, M., & Stiglitz, J. (1976). Equilibrium in competitive
    insurance markets: an essay on the economics of imperfect information. *The
    Quarterly Journal of Economics*, 90(4), 629--649.
    <https://doi.org/10.2307/1885326>

[^4]: Pratiwi, A. B., Setiyaningsih, H., Kok, M. O., Hoekstra, T., Mukti, A. G.,
    & Pisani, E. (2021). Is Indonesia achieving universal health coverage? Secondary
    analysis of national data on insurance coverage, health spending and service
    availability. *BMJ Open*, 11(10), e050565.
    <https://doi.org/10.1136/bmjopen-2021-050565>

[^5]: Finkelstein, A., Taubman, S., Wright, B., Bernstein, M., Gruber, J.,
    Newhouse, J. P., Allen, H., Baicker, K., & Oregon Health Study Group (2012). The
    Oregon health insurance experiment: evidence from the first year. *The Quarterly
    Journal of Economics*, 127(3), 1057--1106. <https://doi.org/10.1093/qje/qjs020>

[^6]: Aron-Dine, A., Einav, L., & Finkelstein, A. (2013). The RAND health
    insurance experiment, three decades later. *Journal of Economic Perspectives*,
    27(1), 197--222. <https://doi.org/10.1257/jep.27.1.197>

[^7]: Chalkley, M., Hidayat, B., Ramadani, R. V., & Aragón, M. J. (2022). The
    sensitivity of hospital coding to prices: evidence from Indonesia.
    *International Journal of Health Economics and Management*, 22(2), 147--162.
    <https://doi.org/10.1007/s10754-021-09312-7>
