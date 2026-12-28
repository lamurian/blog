---
title: Who Pays?
description: >-
  Two households get the same bill. One shrugs, the other sells a goat. We count
  health payments that were too heavy in a Kenyan survey, ask whether the poor
  carry more of the bill, and find that the answer turns on who we call poor.
date: 2024-07-27T00:00:00.000Z
weight: 40
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/equity/
  - /lectures/health-econ/equity/slide/
params:
  kind: lecture
---


The director, who holds the budget, has read about
[insurance](/lectures/health-economics/insurance/) and is still not satisfied. "Suppose
some of our patients pay part of their care themselves. Two households get the same
bill. One shrugs. The other sells the goat. Have they paid the same?"

Money paid at the moment of care, and not paid back by anybody, is called paid
**out of pocket**. We invent two households and hand each a health bill of US\$ 200.
Their amounts are made up, in US dollars of 2013.

{{% lectures/walkthrough id="1" %}}
How heavy is the same bill?
<!--slot-->

1.  In a year A spends US\$ 8,000 and B, the one
    with the goat, US\$ 900, health bill included. Set the bill against
    that.

    A: 200 / 8,000 = 2.5%

    B: 200 / 900 = 22%

2.  A family has to eat, so take food away.

    A: 8,000 − 3,000 = 5,000

    B: 900 − 600 = 300

3.  Set the bill against what is left.

    A: 200 / 5,000 = 4%

    B: 200 / 300 = 67%

{{% lectures/result %}}

The same bill takes 4% of what A has left after
food, and 67% of what B has left.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
homes <- data.frame(home = c("A", "B (the goat)"),
                    total = c(8000, 900), food = c(3000, 600),
                    bill = c(200, 200))
homes$of_all <- homes$bill / homes$total
homes$of_non_food <- homes$bill / (homes$total - homes$food)
print(homes, digits = 2, row.names = FALSE)
```

             home total food bill of_all of_non_food
                A  8000 3000  200  0.025        0.04
     B (the goat)   900  600  200  0.222        0.67

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The goat is not coming back. A payment means something only when we set it against
what the household has.

## Indonesia pays less out of its pocket than it did

Across whole countries, what share of all health spending do patients pay
themselves?[^1]

<figure id="fig-countries">
<img src="figures/fig-countries-1.svg" alt="Three lines. Indonesia, solid, falls from about 61% in 2010 to about 31% in 2023. Kenya, dashed, moves between about 23% and 32%. The median country, dotted, stays near 30%." loading="lazy">
<figcaption>Figure 1: In Indonesia, the part of health spending that patients pay themselves fell by about half from 2010 to 2023. World Bank, World Development Indicators.</figcaption>
</figure>

In Indonesia the share fell from 61% in 2010 to
31% in 2023 (<a href="#fig-countries" class="quarto-xref">Figure 1</a>). The middle country of
the world stood at 28%. Indonesia's national health insurance,
JKN, began in 2014, but the share was already down to
51% in 2013. The figure cannot say what JKN did.

A national total cannot say who pays. For that we need households.

{{% lectures/code %}}

``` r
spending <- read.csv("../../data/spending.csv")
two <- subset(spending, code %in% c("IDN", "KEN"),
              c(country, year, oop))
middle <- aggregate(oop ~ year, spending, median)
middle$country <- "Median country"
shares <- rbind(two, middle[c("country", "year", "oop")])
idn <- subset(two, country == "Indonesia")
idn[idn$year %in% c(2010, 2013, 2023), c("year", "oop")]
```

         year     oop
    1062 2010 60.5839
    1065 2013 50.8999
    1075 2023 31.0837

``` r
library(ggplot2)
ggplot(shares, aes(year, oop, colour = country,
                   linetype = country)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00",
                                 "grey45")) +
  scale_linetype_manual(values = c("solid", "42", "12")) +
  scale_y_continuous(limits = c(0, 65)) +
  scale_x_continuous(breaks = seq(2011, 2023, 3)) +
  labs(x = NULL, y = "Paid out of pocket (%)",
       colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## Look before you divide

Our households come from a real survey in Kenya in 2013, in a file prepared by Njagi
and colleagues.[^2] Its amounts are per year, in US dollars of 2013. The file is not a picture of
all of Kenya: it holds households that sought care when somebody was ill, or needed a
hospital bed.

First, how large are the payments? Half of the households in the file show
less than US\$ 97 paid out of pocket. Yet
19 appear to have paid more than a million dollars. In
Kenyan shillings, each of these amounts holds 99,999,999 twelve times over, once or
more, plus a modest sum. A string of nines is a common code for "no answer", and here
it seems to have been added up as money. That is our
reading, and we cannot check it.

We leave out those 19 of
16,526 households. The average payment falls from
US\$ 32,681 to US\$
396: a handful of impossible values had ruled it.

{{% lectures/deeper %}}
The survey, its weights and a string of nines
<!--slot-->

The file is from the Kenya Household Health Expenditure and Utilisation Survey of
2013. Amounts are for a year, turned into US dollars of 2013. All that a household
spent includes what it paid for health, and health payments include transport to
care. Each row stands for many households, its **weight** says for how many, and we
use the weights in every average and share. Outpatient costs were asked for the last
four weeks and multiplied by 13 to make a year, so one visit in those weeks counts
thirteen times. The article says that its sample is the households that sought care;
the data file also has those in which somebody needed a hospital bed.

A count of households above a line is hardly touched by the impossible rows, because
it does not care how far above they are. The file has 16,526 rows, and
16,507 after cleaning. The largest amount that we
keep is US\$ 104,703.
Other large amounts remain, and we have no rule that calls them wrong.

Turned back into shillings, each impossible amount is one, two or three times
99,999,999 twelve times over, plus an ordinary sum of a few thousand to about 130,000
shillings. A string of nines is a common code for "no answer". We do not have the
answers as they were given, so we cannot prove that this is what happened.

{{% lectures/code %}}

``` r
rate <- spending$rate[spending$code == "KEN" &
                      spending$year == 2013]
big <- kenya$health[kenya$health > 1e6] * rate
format(round(head(sort(big), 3)), big.mark = ",")
```

    [1] "1,200,006,397" "1,200,007,043" "1,200,012,546"

``` r
code <- 12 * 99999999
table(floor(big / code))
```

     1  2  3 
    16  2  1 

``` r
range(round(big %% code))
```

    [1]   6409 130831

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
kenya <- read.csv("../../data/kenya.csv")
nrow(kenya)
```

    [1] 16526

``` r
head(kenya[c("adults", "food", "total", "health", "weight")], 4)
```

      adults  food  total health weight
    1   2.97 984.2 1607.7   50.6  164.8
    2   3.20 772.8 1525.4   55.9  151.0
    3   2.17 410.6  499.9   22.6  538.2
    4   2.97 646.1 1167.6   95.2  294.1

``` r
quantile(kenya$health, c(0, 0.5, 0.99, 1))
```

              0%          50%          99%         100% 
           0.000       96.600     4751.875 41801870.400 

``` r
sum(kenya$health > 1e6)
```

    [1] 19

``` r
max(kenya$health[kenya$health <= 1e6])
```

    [1] 104703

``` r
burden <- function(d) {
  w <- d$weight
  c(mean_paid = weighted.mean(d$health, w),
    above_10 = weighted.mean(d$health > 0.10 * d$total, w),
    above_40 = weighted.mean(d$health >
                             0.40 * (d$total - d$food), w))
}
clean <- subset(kenya, health < 1e6)
both <- rbind(as_given = burden(kenya), cleaned = burden(clean))
round(both, 3)
```

             mean_paid above_10 above_40
    as_given 32681.492    0.203    0.071
    cleaned    395.895    0.202    0.069

{{% lectures/then %}}
The survey, its weights and a string of nines
{{% /lectures/then %}}
{{% /lectures/code %}}

## How much is too much?

A health payment is called **catastrophic** when it is larger than a chosen share of
what the household has. The word is about the household, not the disease: a small
bill can be catastrophic for a poor family.[^3] One common line is a tenth of all that the household spends.

{{% lectures/keynumber %}}
20%
<!--slot-->

of the surveyed households paid more than a tenth of all they spent that year on care, out
of their own pocket.

{{% /lectures/keynumber %}}

That took two choices. The first is what "has" means: all spending, or only what is
left after basic needs, called the **capacity to pay**. Xu and colleagues at the
World Health Organization proposed a line of 40% of that.[^4] Our simple version
counts all food as the basic need. Then 7% of households
are above 40%. The second choice is the line itself. No law of nature says 10 or 40, so we draw the answer for every
line.

<figure id="fig-threshold">
<img src="figures/fig-threshold-1.svg" alt="Two falling curves. For payments as a share of all spending, about 39% of households are above 5%, 20% above 10% and almost none above 50%. The curve for spending other than food lies higher everywhere, with about 7% above 40%." loading="lazy">
<figcaption>Figure 2: Move the line and the count moves with it. Points: the two common lines. Kenya, 2013, cleaned file, weighted.</figcaption>
</figure>

On all spending, the share of households above the line in <a href="#fig-threshold" class="quarto-xref">Figure 2</a> slides from
39% at a line of 5% to almost nothing at 60%. There is
no step or dip where catastrophe begins.

{{% lectures/takeaway %}}

"Catastrophic" means little until you know the line, and what it is a share of.

{{% /lectures/takeaway %}}

Those two choices can also change who appears to be hit. To see that, we must say
who is poor.

{{% lectures/deeper %}}
Other rules, other answers
<!--slot-->

When a director reads that catastrophic spending fell, the first question is whether
the line, and what it is a share of, stayed the same.

A related idea is **impoverishment**: the household was above the poverty line before
paying, and is below it after. The goat household may be both.

The authors of our file take off less than all food, only an estimate of the food
needed to get by. Their article reports 6.5% above 40%. The flag in the data file
they published gives 6.1% with their household weights, and we do not know why the
two differ. Our rows as given, with our simple rule, gave
7.1%, and the cleaned rows
6.9%. The gap to 6.1% comes partly from
the definition and partly from their weights.

In 14 European countries, a line on all spending found catastrophe largely among
richer households in many of them. A method that first takes off food, rent and
utilities found the poorest fifth hit hardest in all of them.[^5]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
lines <- seq(0.05, 0.60, 0.01)
above <- function(share) {
  sapply(lines, function(t)
    weighted.mean(share > t, clean$weight))
}
of_all <- clean$health / clean$total
of_rest <- clean$health / (clean$total - clean$food)
curves <- data.frame(
  line = rep(lines, 2),
  households = c(above(of_all), above(of_rest)),
  of = rep(c("all spending", "spending other than food"),
           each = length(lines)))
```

``` r
marks <- subset(curves,
  (of == "all spending" & abs(line - 0.10) < 0.001) |
  (of != "all spending" & abs(line - 0.40) < 0.001))
ggplot(curves, aes(line, households, colour = of,
                   linetype = of)) +
  geom_line(linewidth = 1) +
  geom_point(data = marks, size = 3) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(labels = function(x) paste0(100 * x, "%")) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%"),
                     limits = c(0, NA)) +
  labs(x = "Where the line is drawn",
       y = "Households above it", colour = "A share of",
       linetype = "A share of")
```

{{% /lectures/code %}}

## Line them up from poor to rich

The file has no income or wealth, so we use spending in their place. A household of
five does not need five times what one person needs, so the file counts it as a
smaller number of **equivalent adults**. We divide each household's spending by that number,
line the households up from lowest to highest, and cut the line into fifths. We call
this line the ladder.

{{% lectures/table id="tbl-fifths" %}}

<div class="table-scroll">

| Fifth   | Average paid (US\$) | Over 10% of all | Over 40% after food |
|:--------|--------------------:|----------------:|--------------------:|
| Poorest |                  98 |             25% |                 11% |
| 2nd     |                 146 |             20% |                  5% |
| 3rd     |                 214 |             18% |                  5% |
| 4th     |                 390 |             20% |                  7% |
| Richest |               1,132 |             19% |                  6% |

</div>

<!--slot-->
Table 1: The poorest fifth paid the least money, yet was over either line most often.
{{% /lectures/table %}}

Look inside the poorest fifth in <a href="#tbl-fifths" class="quarto-xref">Table 1</a>. About
25 in 100 of its households paid more than a
tenth of all they spent, and the others did not. They stand close together on the
ladder, and their bills are far apart. Economists call fairness between people in
the same position **horizontal equity**, and between rich and poor **vertical
equity**.

{{% lectures/code %}}

``` r
clean$spend <- clean$total / clean$adults
clean$paid <- clean$health / clean$adults
# place on a ladder: the share of households below
place <- function(ladder, w) {
  o <- order(ladder)
  r <- numeric(length(w))
  r[o] <- cumsum(w[o]) - w[o] / 2
  r / sum(w)
}
fifth <- function(ladder) {
  cut(place(ladder, clean$weight), seq(0, 1, 0.2),
      labels = c("poorest", "2nd", "3rd", "4th", "richest"))
}
by_fifth <- sapply(split(clean, fifth(clean$spend)), burden)
round(by_fifth, 3)
```

              poorest     2nd     3rd     4th  richest
    mean_paid  97.570 145.688 213.657 390.170 1132.288
    above_10    0.247   0.195   0.177   0.204    0.186
    above_40    0.107   0.054   0.052   0.073    0.058

{{% /lectures/code %}}

## A curve for rich and poor

For vertical equity we ask how much of all the money paid for care came from the
poorer households. Picture everybody queuing up the ladder, poorest first, each
household dropping what it paid into one jar, counted per equivalent adult. After
each fifth of the queue we check the jar.

{{% lectures/walkthrough id="2" %}}
How much of the money came from the poorer households?
<!--slot-->

1.  Take each fifth's share of all the money, poorest first.

    4%, 7%, 10%, 20%, 59%

2.  Keep a running total, adding one fifth at a time.

    4%, 11%, 21%, 41%, 100%

{{% lectures/result %}}

The poorer 60% of households paid 21% of the
money. The richest fifth alone paid 59%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
total_of <- function(column) {
  sapply(split(clean, fifth(clean$spend)),
         function(d) sum(d$weight * d[[column]]))
}
money_share <- total_of("paid") / sum(total_of("paid"))
spend_share <- total_of("spend") / sum(total_of("spend"))
round(100 * cumsum(money_share))
```

    poorest     2nd     3rd     4th richest 
          4      11      21      41     100 

``` r
round(100 * cumsum(spend_share))
```

    poorest     2nd     3rd     4th richest 
          5      13      25      45     100 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Plot those running totals against the share of households, fill in every household in
between, and you have the **concentration curve**.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Two curves that sag far below the diagonal and run close together. The curve for money paid for care lies slightly below the curve for all spending over most of the range. Four dots on it mark 4, 11, 21, 41% of the money." loading="lazy">
<figcaption>Figure 3: Most of the money, paid and spent, comes from the better-off. Dots: the running totals worked out above. Kenya, 2013, weighted.</figcaption>
</figure>

Had every fifth paid an equal share, the curve would follow the straight diagonal.
Ours sags far below, and so does the curve for spending itself.

A payment is **progressive** if it takes a larger
share of what the better-off have than of what the poor have, and **regressive** if
it is the other way round. The poorer 60% made
25% of all spending and paid only
21% of the money for care, so on this ladder payments are
slightly progressive.

One score compares the two curves along their whole length, the **Kakwani index**:
above zero is progressive, below zero regressive. Here it is
+0.04.

{{% lectures/code %}}

``` r
curve_of <- function(y, ladder, w) {
  o <- order(ladder)
  data.frame(households = c(0, cumsum(w[o])) / sum(w),
             share = c(0, cumsum((w * y)[o])) / sum(w * y))
}
paid <- curve_of(clean$paid, clean$spend, clean$weight)
spent <- curve_of(clean$spend, clean$spend, clean$weight)
paid$what <- "Out-of-pocket payments"
spent$what <- "All spending (Lorenz)"
```

``` r
conc <- function(y, ladder, w) {
  r <- place(ladder, w)
  mu <- weighted.mean(y, w)
  cov_w <- weighted.mean((y - mu) * (r - weighted.mean(r, w)), w)
  2 * cov_w / mu
}
area_index <- function(k) {
  mid <- (head(k$share, -1) + tail(k$share, -1)) / 2
  1 - 2 * sum(diff(k$households) * mid)
}
c_paid <- conc(clean$paid, clean$spend, clean$weight)
g_spent <- conc(clean$spend, clean$spend, clean$weight)
c(formula = c_paid, area = area_index(paid))
```

     formula     area 
    0.541842 0.541842 

``` r
c(spending = g_spent, kakwani = c_paid - g_spent)
```

      spending    kakwani 
    0.49736161 0.04448042 

``` r
# every 25th household is enough to draw a smooth line
thin <- function(k) {
  k[unique(c(seq(1, nrow(k), 25), nrow(k))), ]
}
dots <- data.frame(households = (1:4) / 5,
                   share = cumsum(money_share)[1:4],
                   what = "Out-of-pocket payments")
percent <- function(x) paste0(100 * x, "%")
named <- c("All spending", "Paid for care")
ggplot(rbind(thin(paid), thin(spent)),
       aes(households, share, colour = what, linetype = what)) +
  geom_abline(slope = 1, intercept = 0, linewidth = 0.3) +
  annotate("text", x = 0.47, y = 0.55, angle = 45,
           label = "equal shares") +
  geom_line(linewidth = 0.9) +
  geom_point(data = dots, size = 3) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981"),
                      labels = named) +
  scale_linetype_manual(values = c("42", "solid"),
                        labels = named) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  coord_equal() +
  labs(x = "Households, poorest first",
       y = "Share of the money", colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## Move the ladder and the answer turns

Now a doubt. Our ladder is built from all spending, and the health bill is part of
it. A household that pays a large
bill by borrowing, or by selling a goat, spends more that year, and so climbs the
ladder. It looks richer because it was ill. Flores and colleagues showed with Indian
data how such money inflates spending and hides poverty.[^6]

So we build a second ladder, from spending on everything except health. On each
ladder, we set what a fifth paid against the spending that ranks it.

<figure id="fig-ladders">
<img src="figures/fig-ladders-1.svg" alt="Two lines over five fifths. Ranked by all spending, the share stays between about 6% and 8% and rises a little at the top. Ranked by spending except health, it falls steadily from about 18% in the poorest fifth to about 6% in the richest." loading="lazy">
<figcaption>Figure 4: Rank households by all they spend, and each fifth pays a similar share. Rank them without health spending, and the poorest pay the largest share. Kenya, 2013, weighted.</figcaption>
</figure>

The verdict has turned. On the first ladder the shares stay between
6% and
8%. On the second, the poorest fifth paid an
amount equal to 18% of its other spending, and the
richest 6%. The Kakwani index is
-0.17: regressive.

Neither ladder is clean. The first lifts a household that borrowed to pay. The second
drops a household that paid by giving up other things, so that it looks poorer
because it was ill. Our file is likely to hold both kinds, and nothing in it tells
them apart.

{{% lectures/takeaway %}}

Here the ranking decides the answer: the same bills look progressive on one ladder
and regressive on the other.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
clean$other <- clean$spend - clean$paid
c_other <- conc(clean$paid, clean$other, clean$weight)
g_other <- conc(clean$other, clean$other, clean$weight)
c(paid = c_other, spending = g_other, kakwani = c_other - g_other)
```

          paid   spending    kakwani 
     0.3256320  0.4989417 -0.1733097 

``` r
share_paid <- function(d, base) {
  sum(d$weight * d$paid) / sum(d$weight * d[[base]])
}
by_all <- split(clean, fifth(clean$spend))
by_other <- split(clean, fifth(clean$other))
ladders <- data.frame(
  fifth = factor(rep(colnames(by_fifth), 2), colnames(by_fifth)),
  ladder = rep(c("All spending", "Spending except health"),
               each = 5),
  share = c(
    sapply(by_all, share_paid, "spend"),
    sapply(by_other, share_paid, "other")))
```

``` r
ggplot(ladders, aes(fifth, share, colour = ladder,
                    shape = ladder, group = ladder)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
    labels = c("all spending", "spending except health")) +
  scale_shape_discrete(
    labels = c("all spending", "spending except health")) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%"),
                     limits = c(0, NA)) +
  labs(x = "Fifth of households, poorest first",
       y = "Paid, as a share",
       colour = "Ranked by", shape = "Ranked by")
```

{{% /lectures/code %}}

## How sure?

These households are a sample, so each score is uncertain. To see how much it could
move, we draw new samples from our own file, again and again, and work out the scores
each time. This is the [**bootstrap**](/lectures/statistics/bootstrap/).

Plausible values of the Kakwani index, its 95% confidence interval, run from
+0.01 to +0.08 on the first ladder, and from
-0.21 to -0.13 on the second. Neither includes zero,
though the first only just misses it.

Both ranges are too narrow. The survey chose clusters of neighbours, who resemble
each other, and the clusters are not in our file. With them counted, the range for
the first ladder might well include zero.

{{% lectures/deeper %}}
The score, its uncertainty and borrowed money
<!--slot-->

The sag of a curve can be put in one number, the **concentration
index**.[^7] It is twice the area between the diagonal and the curve. It
is zero if the money is spread evenly over the ladder, positive if it gathers among
the better-off, and negative if it gathers among the poor. The area counts as
positive where the curve lies below the diagonal. The index can also be computed
without drawing anything, from how payments \(y\) move together with the place on the
ladder <span class="lc-nowrap">\(r\),</span> where \(\mu\) is the mean payment:

$$C = \frac{2 \, \mathrm{cov}_w(y, r)}{\mu}$$

The small \(w\) says that households count by their weights. Both ways give
0.54 for payments. The curve of spending itself is called the
**Lorenz curve**, the usual picture of inequality, and its index is the **Gini
coefficient**, here 0.50. The Kakwani index is the first
index minus the second. A payment that takes the same share from everybody is **proportional**. One number
also hides the shape: as a share of all spending,
payments dip in the middle of the ladder. The 95% confidence interval of the index of
payments runs from 0.51 to
0.57. The bootstrap made a thousand samples, each with as
many households as the file, and put each household back after drawing it, so one can
turn up twice.

In the Indian data of Flores and colleagues, borrowing and other such ways of coping
paid for as much as three quarters of the cost of hospital care.

With the impossible households left in, the index of payments would have been
0.99,
as if the richest households paid nearly everything.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
kakwani <- function(d, ladder) {
  conc(d$paid, d[[ladder]], d$weight) -
    conc(d[[ladder]], d[[ladder]], d$weight)
}
set.seed(2013)
boot <- replicate(1000, {
  d <- clean[sample(nrow(clean), replace = TRUE), ]
  c(index = conc(d$paid, d$spend, d$weight),
    all_spending = kakwani(d, "spend"),
    except_health = kakwani(d, "other"))
})
limits <- apply(boot, 1, quantile, c(0.025, 0.975))
round(limits, 2)
```

          index all_spending except_health
    2.5%   0.51         0.01         -0.21
    97.5%  0.57         0.08         -0.13

{{% /lectures/code %}}

## Zero is not protection

A household that paid nothing counts as perfectly protected. There are
250 of them in the file,
1.3% when weighted, more often
poor ones. Some may have had free care.

The larger problem is who is not in the file. A household that is ill and stays at
home pays nothing, and here it was mostly left out before we began. The same authors
studied this in the whole 2013 survey. Of the people who needed care, 8.3% did not seek it, and
3.2% did not because of cost. Of those kept away by cost, 38% lived in the poorest
fifth of households and 5% in the richest.[^8]

So few catastrophic payments can mean good protection, or that people never reached
the counter, since [a price keeps some patients
away](/lectures/health-economics/demand/). To judge a health system we need both what
people paid and what they went without.

{{% lectures/code %}}

``` r
sum(clean$health == 0)
```

    [1] 250

``` r
zero <- sapply(split(clean, fifth(clean$spend)), function(d)
  weighted.mean(d$health == 0, d$weight))
round(100 * zero, 1)
```

    poorest     2nd     3rd     4th richest 
        2.0     1.4     1.2     1.0     0.8 

{{% /lectures/code %}}

## The insured pay more. Now what?

The director looks for the bright side. "At least the insured are protected."

Not by this count: 31% of insured households
were over the 10% line, against 17% of the
others, and the gap stays when we compare rich with rich and poor with poor. This is
an association, not the effect of insurance, since people who expect large bills are
more likely to buy cover.

{{% lectures/deeper %}}
The insured and the rest, fifth by fifth
<!--slot-->

The insured also spend more in all and live in towns more often, while a long
illness is about as common in both groups. So we compare like with like, fifth by
fifth.

<figure id="fig-insured">
<img src="figures/fig-insured-1.svg" alt="Two lines over five fifths. The insured, triangles, are above the uninsured, circles, in every fifth. The gap is widest in the poorest fifth, where only 126 households are insured, and narrows towards the richest." loading="lazy">
<figcaption>Figure 5: In every fifth, insured households were over the line more often: an association, not an effect of insurance. Over the line means more than 10% of all spending. The numbers count households in the file. Kenya, 2013, weighted.</figcaption>
</figure>

The gap stays in every fifth (<a href="#fig-insured" class="quarto-xref">Figure 5</a>). Does insurance then ruin people? The
data cannot say so, partly because of who buys cover, a problem that
[the insurance chapter](/lectures/health-economics/insurance/) takes up.
The insured may also use more care, and dearer care. The authors of the file note
that in 2013 the national insurance fund did not cover outpatient care, so a card did
not spare those bills. And our ladder has the flaw we just met. This is an
association, and nothing here is the effect of insurance.

{{% lectures/code %}}

``` r
ggplot(within, aes(fifth, above_10, colour = status,
                   shape = status, group = status)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 3) +
  geom_text(aes(label = format(n, big.mark = ",", trim = TRUE),
                vjust = ifelse(status == "insured", -0.9, 1.9)),
            show.legend = FALSE) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%"),
                     limits = c(0, 0.85)) +
  labs(x = "Fifth of households, poorest first",
       y = "Households over the line",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
status <- factor(clean$insured, 0:1, c("not insured", "insured"))
groups <- split(clean, status)
insured <- sapply(groups, function(d) c(
  burden(d),
  spending = weighted.mean(d$total / d$adults, d$weight),
  urban = weighted.mean(d$urban, d$weight),
  chronic = weighted.mean(d$chronic, d$weight)))
round(insured, 3)
```

              not insured  insured
    mean_paid     220.362  961.113
    above_10        0.168    0.310
    above_40        0.065    0.081
    spending     1481.559 3553.728
    urban           0.323    0.542
    chronic         0.340    0.326

``` r
clean$status <- status
clean$fifth <- fifth(clean$spend)
cells <- split(clean, clean[c("fifth", "status")])
within <- expand.grid(fifth = levels(clean$fifth),
                      status = levels(status))
within$n <- sapply(cells, nrow)
within$above_10 <- sapply(cells, function(d)
  burden(d)[["above_10"]])
within$fifth <- factor(within$fifth, levels(clean$fifth))
```

{{% lectures/then %}}
The insured and the rest, fifth by fifth
{{% /lectures/then %}}
{{% /lectures/code %}}

## Fair is not a number

"So what is fair?" asks the director. "Tell me, and I will pay for it."

The data can say who paid, not who should. One common view asks for **equal treatment
for equal need**: two patients with the same illness get the same care, whatever they
earn: horizontal equity in care. Many add that payment should follow ability
to pay, others that people pay for what they use. No index chooses between these values.

The director wonders about a small flat fee for the exercise programme. It is equal
in money, but takes a larger share from the household that has less, so it is
regressive. It may also keep that household away, and our figures would then show it
paying nothing.

## What we can now say

Among these Kenyan households that reached care, about
20% paid more than a tenth of all they spent
out of pocket, and about 7% more than 40% of
what was left after food. The count depends on the line, and on what it is a share of. Most of the money came from the better-off, but whether
the payments are progressive depends on how the ladder is built. The insured paid
more, and that is an association. We cannot say what these households went without,
what insurance did for them, or what would be fair.

The director writes "who pays" on the board and ticks it. Then they stop at the empty
space beside it. "We know who pays. Nobody has yet told me what the programme costs."
That is the question of [What Does It Cost?](/lectures/health-economics/costs/).

[^1]: World Bank. *World Development Indicators*. CC BY 4.0. The columns we use
    are in [spending.csv](/lectures/data/spending.csv).

[^2]: Njagi, P., Arsenijevic, J., & Groot, W. (2020). Decomposition of changes
    in socioeconomic inequalities in catastrophic health expenditure in Kenya.
    *PLOS ONE*, 15(12), e0244428. <https://doi.org/10.1371/journal.pone.0244428>.
    Their data: Njagi, P. *Household Health Expenditure and Utilisation data
    (Kenya)* &#91;Dataset&#93;. DataverseNL. <https://doi.org/10.34894/XSS05Q>, CC0. We
    use the 2013 rows, in [kenya.csv](/lectures/data/kenya.csv).

[^3]: Wagstaff, A., & van Doorslaer, E. (2003). Catastrophe and
    impoverishment in paying for health care: with applications to Vietnam
    1993--1998. *Health Economics*, 12(11), 921--933.
    <https://doi.org/10.1002/hec.776>

[^4]: Xu, K., Evans, D. B., Kawabata, K., Zeramdini, R., Klavus, J., & Murray,
    C. J. L. (2003). Household catastrophic health expenditure: a multicountry
    analysis. *The Lancet*, 362(9378), 111--117.
    <https://doi.org/10.1016/S0140-6736(03)13861-5>

[^5]: Cylus, J., Thomson, S., & Evetovits, T. (2018). Catastrophic health
    spending in Europe: equity and policy implications of different calculation
    methods. *Bulletin of the World Health Organization*, 96(9), 599--609.
    <https://doi.org/10.2471/BLT.18.209031>

[^6]: Flores, G., Krishnakumar, J., O'Donnell, O., & van Doorslaer, E.
    (2008). Coping with health-care costs: implications for the measurement of
    catastrophic expenditures and poverty. *Health Economics*, 17(12),
    1393--1412. <https://doi.org/10.1002/hec.1338>

[^7]: Wagstaff, A., Paci, P., & van Doorslaer, E. (1991). On the
    measurement of inequalities in health. *Social Science & Medicine*, 33(5),
    545--557. <https://doi.org/10.1016/0277-9536(91)90212-u>

[^8]: Njagi, P., Arsenijevic, J., & Groot, W. (2020). Cost--related unmet need
    for healthcare services in Kenya. *BMC Health Services Research*, 20, 322.
    <https://doi.org/10.1186/s12913-020-05189-3>
