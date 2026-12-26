---
title: Paying for Bad Luck
description: >-
  One bad night can cost more than a year's wages. We find out why a group can
  carry what a person cannot, why a voluntary pool can empty itself, and how
  insurance changes what patients and clinics do.
date: 2026-12-26T00:00:00.000Z
weight: 30
tags:
  - health-economics
  - r
math: true
params:
  kind: lecture
---


The last chapter ended badly for the small fee: [a price keeps patients
away](/lectures/health-econ/demand/), also those who need care. The director, who
holds the budget, has a question ready. "Then who pays when somebody falls ill?"

Think of a patient we will invent for the purpose. No name and no record in any
folder. They earn a wage, have some savings, and one night their chest hurts. By
morning they are alive, on a ward and in debt. All the amounts are in US dollars
of 2022 and all are made up.

The bill is US\$ 8,400, which is
1.4 years of wages. The patient pays it out of the wage and
the savings, and has US\$ 1,600 left to
live on.

The obvious advice is to save for such a night. How large can it be?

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

For this we need many real people and what was spent on their care. The Medical
Expenditure Panel Survey, MEPS, follows households in the United States. Its file
for 2022 records, for each person, what was paid for their care during the year by
everyone who paid: insurer, government and family.[^1] People living in
institutions, such as nursing homes, are not in it.

MEPS is a sample, so each record carries a **weight**: the number of people it
stands for. We use the weights throughout.

The 21,747 records stand for
333 million people. On average, US\$
6,765 was spent on each. To see how that is
shared out, we line everybody up from the most expensive to the least and add up
the money as we walk down the line.

The most expensive 1% of people account for 22% of all
spending. The top 5% account for 50%, and the top 10% for
66%. The less expensive half of the population accounts for
3%. The median person cost US\$
1,361, far below the average, and
15% cost nothing at all.

<figure id="fig-unequal">
<img src="figures/fig-unequal-1.svg" alt="A curve that shoots upward and then flattens. The most expensive 1% of people account for 22% of spending, 5% for 50% and 10% for 66%. It lies far above the diagonal line of equal spending." loading="lazy">
<figcaption>Figure 1: Share of all health spending accounted for by the most expensive people, United States, 2022 (MEPS, weighted). The dashed line is what equal spending would look like.</figcaption>
</figure>

The level of these amounts belongs to the United States and its prices. What
matters here is the shape in <a href="#fig-unequal" class="quarto-xref">Figure 1</a>.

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

The top 1% begins at US\$ 80,990 in one year. Someone
who puts aside the whole average, US\$ 6,765,
every year would need 12 years to collect it. The bad
year does not wait for the account to fill. It may be this one, and it may never
come.

We can say fairly well how often expensive years happen, and hardly at all whose
they will be.

## A group can carry what one person cannot

So let people put their money together. Each pays the same contribution, called a
**premium**, into a **pool**, and the pool pays the bills. This spreading of risk
is what insurance does.

How large a premium is needed? We try it on MEPS. Draw a group at random, with each
record's chance of being drawn set by its weight, and compute the cost per member.
Do this 2,000 times for groups of 1, 10, 100 and 1,000 people. The results are
simulated draws from real spending.

<figure id="fig-pool">
<img src="figures/fig-pool-1.svg" alt="Four horizontal lines, one for each group size. For one person the line runs from 0 to about 55,000 dollars. For ten it ends near 23,000, for a hundred near 12,000, and for a thousand it is short, from about 5,600 to 8,300, around the average." loading="lazy">
<figcaption>Figure 2: Cost per member in 2,000 groups of each size drawn from MEPS 2022: the line holds the middle 95% of groups, the dot is the middle group. Dashed: the average of the whole population.</figcaption>
</figure>

For one person, 95 draws in 100 lie between nothing and US\$
55,000, and some go far higher. A
group of ten still
has a 9% chance of costing more than
twice the average. With a thousand members, 95 groups in 100 cost between US\$
5,600 and
8,300 a head.

This is the **law of large numbers**: the average of many independent draws
settles near the average of the population they come from. You may have met its
relative when [averages behaved better than single
patients](/lectures/biostatistics/data/#averages-behave).

Pooling does not make care cheaper. The average bill is the same. Pooling turns a small chance of a large loss into a
sure, modest one. It also leans on the word *independent*: an epidemic makes many people ill at once,
and then a large pool is not much safer.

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
  labs(x = "Cost per member (US$ of 2022)",
       y = "People in the group")
```

{{% /lectures/code %}}

## Why pay more than you expect to lose?

Go back to our invented patient, before the night. Suppose such a night comes to one
person in ten in a year. The **expected loss** is the chance times the loss, US\$
840. An insurer that pays the bill must charge at
least that, and in practice more, to run its office. Why would anybody buy something
that costs more than it pays back on average?

Because a dollar is not worth the same to us in every situation. The dollar that
buys this month's rice matters more than the dollar that buys a second pair of
shoes. Economists call what money is worth to a person its **utility**, and assume
that each extra dollar adds less than the one before. Drawn against money, utility
is a curve that rises and bends over. Such a curve is **concave**.

We need some curve to calculate with. The square root does the bending, and is
easy to check by hand. It is a choice for the example, not a measurement of anybody.

Expected utility is computed like the expected loss: weigh the utility in each
possible year by its chance. In words, nine times in ten the utility of having
everything, one time in ten the utility of what is left after the bill. With \(p\)
for the chance, \(W\) for what the person has, \(L\) for the loss and \(u\) for
utility:

$$EU = (1 - p)\, u(W) + p\, u(W - L)$$

Without insurance the person has, in effect, a ticket in a bad lottery. Its
expected utility is 94. A sure US\$ 8,836 has
exactly the same utility. So paying up to US\$
1,164 for full cover leaves this person no worse
off, although they expect to lose only US\$
840.

<figure id="fig-utility">
<img src="figures/fig-utility-1.svg" alt="A rising curve that bends over, with a straight dashed line beneath it from the bad year at 1,600 dollars to the good year at 10,000. At utility 94 a short orange bar joins a circle on the curve at 8,836 dollars to a triangle on the straight line at 9,160." loading="lazy">
<figcaption>Figure 3: An invented patient whose utility is the square root of money. The dashed line joins the good and the bad year; the orange bar is what the person would give up, beyond the expected loss, to be certain.</figcaption>
</figure>

A person who prefers a sure amount to a gamble with the same average is **risk
averse**. In <a href="#fig-utility" class="quarto-xref">Figure 3</a> that is the gap between the straight line and the curve.
The person will trade some expected money for certainty, and an insurer can live on
part of that trade. A premium above US\$
840 plus its costs, and below US\$
1,164, suits both sides.

This is a model of how to choose, and real people do not always follow it. Many
cannot pay any premium at all.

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

``` r
shape <- data.frame(money = seq(0, 11000, 50))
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
  geom_point(data = both, size = 2.5, shape = c(16, 17),
             colour = "#8a4b00") +
  annotate("text", x = 1900, y = 37, hjust = 0,
           label = "bad year: 1,600 left") +
  annotate("text", x = 9800, y = 108, hjust = 1,
           label = "good year: 10,000") +
  annotate("segment", x = 9000, xend = 9000, y = 90, yend = 70) +
  annotate("text", x = 11000, y = 56, hjust = 1,
           label = paste("circle: 8,836 for sure",
                         "triangle: gamble, 9,160 on average",
                         "both have utility 94", sep = "\n")) +
  scale_x_continuous(labels = comma) +
  coord_cartesian(ylim = c(0, 112)) +
  labs(x = "Money to live on (US$ of 2022)", y = "Utility")
```

{{% /lectures/code %}}

## The healthy walk out

So everybody should want to join. Let us sell the insurance. We are an insurer that cannot, or may not, ask about health. We charge everybody one
price, the average cost of those who buy. Each person, though, has a fair idea of
their own risk. A buyer who knows more than the seller is the root of **adverse
selection**: the people most likely to buy are the ones most expensive to insure.
George Akerlof showed how a market can shrink for this reason, using used cars,
where it is the seller who knows more.[^2] Michael Rothschild and Joseph
Stiglitz worked it out for insurance.[^3]

We can watch it happen in MEPS. First we need to know what different people can
expect to cost. We sort them by age and by how they rate their own health, and
average the spending in each group.

The 292 records without an age or a
health rating are left out. The groups differ widely, from US\$
1,780 for a child in excellent health to US\$
34,329 for a person of 65 or more in poor
health.

Now the simulation. These are its assumptions, and it is only as good as they are.

- Each person expects to cost the average of their group.
- Everybody is offered the same price, the average expected cost of those who bought.
  The insurer has no office costs and makes no profit.
- A person buys if the price is no more than a chosen multiple of their expected
  cost. A multiple of 1 means they will not pay a cent above it.
- Being insured does not change what anybody spends.

We start with a multiple of 1. Everybody buys, the insurer sets the price, those who
find it too high leave, and the insurer works out a new price for the rest.

The first price is US\$ 6,554. Those who
expect to cost less leave, and only 47% remain. The
price rises to US\$ 10,318, more leave, and
it rises again. By round 5 the price is US\$
34,329 and
0.7% are insured: the oldest people in the poorest
health. This is called a **death spiral**.

We have just said that people pay more than they expect to lose. So we let them,
up to 1.25 times their expected cost, then up to twice.

<figure id="fig-spiral">
<img src="figures/fig-spiral-1.svg" alt="Two panels. In the upper one the price rises round by round and then levels off, most steeply when people pay no more than their expected cost. In the lower one the share insured falls from 100% to about 1%, 12% and 49% for multiples of 1, 1.25 and 2." loading="lazy">
<figcaption>Figure 4: A simulated voluntary market built on MEPS 2022: the price and the share of people insured over six rounds, when people pay at most 1, 1.25 or 2 times their expected cost.</figcaption>
</figure>

A greater willingness to pay slows the spiral and halts it with more people
inside. It does not prevent it. In <a href="#fig-spiral" class="quarto-xref">Figure 4</a>, 12% stay
insured at 1.25 times and 49% at twice.

This is no forecast for a real market. Real insurers ask questions, charge the old
more, or offer thinner cover at a lower price to sort their buyers, which is what
Rothschild and Stiglitz studied. And a health rating given during the year partly
reflects what happened in it. The mechanism is the lesson, not the numbers.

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
                    labels = paste(c(1, 1.25, 2), "x own cost"))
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
  labs(x = "Round", y = NULL, colour = "Pay at most",
       linetype = "Pay at most", shape = "Pay at most")
```

{{% /lectures/code %}}

## Make everybody join

One answer is to close the door: cover is **compulsory**, so the healthy cannot
leave.

With everybody in, the price stays at US\$
6,554. It is not free of trouble:
53% of people now
pay more than they expect to cost this year. A concave curve gives them a reason
to pay something for certainty, though not always this much, and many will be old
or ill one day. Still, the healthy are helping to pay for the sick. A premium set
by income, not risk, also
asks the better off to help the poorer. Arithmetic cannot make that choice.

Indonesia's national health insurance, JKN, is compulsory. The state pays the
premiums of the poor and near-poor. Non-poor people without a salaried job, some 30
million of them, are meant to pay their own, and a study published in 2021 reports
that many do not.[^4] A rule that everyone must join is only as strong as
the way it is collected.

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

"Fine," says the director. "Everybody is in. Will they use the same amount of care
as before?"

A first look at MEPS, among people under 65:

The insured have far more spent on them than the uninsured. But we may not read
this as the effect of insurance. The two groups differ in age, income and health,
and people who expect to need care have a reason to get covered. An association is
not a cause, and adverse selection is one reason why.

A lottery settles more. In 2008 Oregon drew names to decide which of its uninsured
low-income adults might apply for Medicaid, a public insurance. After about a year,
gaining cover had raised the chance of a hospital admission by 2.1 points, about
30%, and of an outpatient visit by 35%. Fewer paid anything out of pocket, and they
reported better health.[^5] The RAND experiment, which you met with [the price
of care](/lectures/health-econ/demand/), found from the other side that people with
a larger share to pay spent less.[^6]

That people use more care because they are insured is called **moral hazard**. The name sounds like
an accusation. It need not be one. Some of the extra
care is what people needed and could not afford. Some may be care of little value
that looks attractive when somebody else pays. The number alone does not say which.

The usual remedy is **cost sharing**: the patient pays part of the bill. It comes as
a deductible (you pay the first so much), a co-insurance (you pay a share) or a
co-payment (a fee per visit), often with a yearly cap. It saves the pool money and
takes away some protection. How much protection? Our invented patient, with a bill
that stays the same whatever they pay:

`worth` is the sure amount with the same utility. Paying a fifth of the bill lowers
it by only US\$ 8: the US\$ 168 saved on the premium nearly makes up for the larger
bill in a bad year. Going without insurance, a share of 1, lowers it by US\$
324. Small risks hardly matter to a curve like this, and large ones matter a
lot.

So a modest share with a cap has a case, and limits. For somebody
with less money the same fifth is a bigger bite. And the calculation leaves the bill
unchanged, which is not why cost sharing is used. When it does reduce care, it may
reduce the needed kind too, as the last chapter showed.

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

## How the clinic is paid changes what it does

Insurance changes the price for the patient. The pool must also decide how to pay
those who treat them, and here the incentives run the other way.

<div class="table-scroll">

| Way of paying | The provider is paid | It rewards | The worry |
|:-----------------|:-----------------|:-----------------|:-----------------|
| Fee for service | for each visit, test or procedure | doing more | care that is not needed |
| Capitation | a fixed sum for each person registered, per period | registering people, spending little on each | too little care, sending patients on |
| Case-based | a fixed sum for each admission, by type of case | treating more cases, each more cheaply | early discharge, recording cases as more severe |

</div>

These are what each method rewards, not what every clinician does. Under
capitation the clinic carries the risk of an expensive year, under fee for service
the pool does. Many systems mix the methods.

Our own programme would not escape: paid per session, a clinic gains by offering
more sessions; paid per registered patient, by offering fewer.

According to the Indonesian study above, JKN pays primary care mostly by capitation, and
hospitals by the diagnosis codes recorded for each case. The hospital groups are
called INA-CBG, and each group for inpatients came in three levels of severity, the
more severe at a higher price.[^7] Between 2015 and 2017 the gaps between those
prices were on average narrowed. In national claims, the share of admissions recorded at the most severe level fell
from 6.05% to 5.46%, and the authors attribute part of that fall to the new
prices. They had no comparison group, and the effect was small. It does
suggest that what gets written down can follow what gets paid.

## What we tell the director

We can now say this. In these data spending is so concentrated that no ordinary
saving protects a person, while a large pool knows roughly what it will have to pay. A risk-averse person gains
from that even at a premium somewhat above their expected loss. A voluntary pool at one price
can lose its healthy members, and compulsion stops that by making some pay more than
they expect to get back. Cover changes how much care is used, and the way of paying
changes what providers are rewarded for.

We cannot say how risk averse real people are, or what a real market would do: our
spiral rests on assumptions we chose. MEPS describes one country in one year. Nor can we say that more care under insurance is waste, or that less care
under cost sharing is harmless.

"Good," says the director. "Insurance spreads the risk. Now tell me about the
people it does not cover, or covers badly. Two households get the same bill. Do they
feel the same thing?"

They do not, and measuring the difference is the work of
[Who Pays?](/lectures/health-econ/equity/)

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
