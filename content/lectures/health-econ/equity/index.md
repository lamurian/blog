---
title: Who Pays?
description: >-
  Two households get the same bill. One shrugs, the other sells a goat. We count
  catastrophic payments in a survey of Kenyan households, draw a concentration
  curve, and find that the verdict on fairness turns on how we rank the poor.
date: 2026-12-26T00:00:00.000Z
weight: 40
tags:
  - health-economics
  - r
math: true
params:
  kind: lecture
---


The director, who holds the budget, has read about
[insurance](/lectures/health-econ/insurance/) and is still not satisfied. "Suppose some of our patients pay part of their care
themselves. Two households get the same bill. One shrugs. The other sells the
goat. Have they paid the same?"

Money paid at the moment of care, and not paid back by anybody, is called paid
**out of pocket**. To see why equal bills can be unequal burdens, we invent two
households. Their amounts are made up, in US\$ of 2013 to match the data that come
later. Each spends a certain sum in a year, the bill included, and part of it
goes on food.

For household A the bill is 2.5% of everything it spends in
the year. For household B it is 22%, and
67% of what is left after food. The bill is
the same. The goat is not coming back.

So we set each payment against what the household has. First, a wider view.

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

## Indonesia pays less out of its pocket than it did

The World Bank records, for each country and year, what share of all health
spending patients pay out of pocket.[^1] We take Indonesia, Kenya, and the
middle country of the world (the median).

<figure id="fig-countries">
<img src="figures/fig-countries-1.svg" alt="Three lines. Indonesia, solid, falls from about 61% in 2010 to about 31% in 2023. Kenya, dashed, moves between about 23% and 32%. The median country, dotted, stays near 30%." loading="lazy">
<figcaption>Figure 1: Share of all health spending paid out of pocket, 2010 to 2023. World Bank, World Development Indicators.</figcaption>
</figure>

In Indonesia the share was 61% in 2010 and
31% in 2023 (<a href="#fig-countries" class="quarto-xref">Figure 1</a>), near the
28% of the middle country. The national
health insurance, JKN, began in 2014. It is tempting to give it the whole fall,
but the share was already down to 51% in 2013.
This figure cannot say how much of the change is due to the insurance.

Nor can it answer the director. It adds up all the money in a country, so large
bills weigh more than small ones, whoever pays them. To know who pays, and how
much it hurts, we need households.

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

Our households come from the Kenya Household Health Expenditure and Utilisation
Survey of 2013, a real survey, in a file prepared by Njagi and colleagues.[^2]
Its amounts are for a year, turned into US\$ of 2013. `health` is what the
household paid out of pocket, transport to care included. `total` is all it
spent, health included, and `food` is its food.

The file does not hold every Kenyan household. The article says that its sample
is the households that sought care when somebody was ill. The data file also has
households in which somebody needed a hospital bed. Read every number below as
being about such households, not about all of Kenya. Outpatient costs were asked for the last four weeks and multiplied by
13 to make a year, so one visit in those weeks counts thirteen times.

Each row stands for many households, and `weight` says for how many. We use it in
every average and share.

Before any division, we look at the largest and smallest values.

Half of the rows show less than US\$ 97. Yet
19 of them appear to have paid more than a million
dollars in a year. The next largest amount is US\$
104,703. Nobody
believes that. Turned back into shillings, the amounts tell us what happened.

Each is one, two or three times 99,999,999 twelve times over, plus an ordinary
sum of a few thousand to about 130,000 shillings. A string of nines is a common code for "no answer", and here it seems to
have been added up as money. That is our reading. We cannot check it, because we
do not have the answers as they were given.

We leave these households out, and check how much that changes.

The mean payment falls from US\$
32,681 to US\$
396. A mean gives every dollar the same say,
so a handful of impossible values ruled it. The other two columns, which only
count households above a line, barely move. We continue with the
16,507 cleaned rows. Other large amounts remain.
We have no rule that calls them wrong.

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

{{% /lectures/code %}}

## How much is too much?

A health payment is called **catastrophic** when it is larger than a chosen share
of what the household has. The word is about the household, not the disease:
a small bill can be catastrophic for a poor family.[^3] A related idea
is **impoverishment**: the household was above the poverty line before paying,
and is below it after. The goat household may be both.

Two choices hide in that definition. The first is what "has" means. It can be all
spending. It can also be what is left after basic needs, because money for food
is not free to spend on a clinic. We call that the **capacity to pay**. Xu and
colleagues at the World Health Organization proposed counting a payment above 40%
of it.[^4]

Our simple rule takes off all food. It gives
6.9% of households above 40%. The
rule of 10% of all spending gives 20.2%.
The authors of the file take off less, only an estimate of the food needed to get
by. Their article reports 6.5%. The flag in the data file they published gives 6.1%
with their household weights, and we do not know why the two differ. Our rows as
given, with our simple rule, gave
7.1%. The gap to 6.1% comes partly
from the definition and partly from their weights.

The second choice is the line itself. Why 40, and why 10? No law of nature says
so. We draw the answer for every line.

<figure id="fig-threshold">
<img src="figures/fig-threshold-1.svg" alt="Two falling curves. For payments as a share of all spending, about 39% of households are above 5%, 20% above 10% and almost none above 50%. The curve for spending other than food lies higher everywhere, with about 7% above 40%." loading="lazy">
<figcaption>Figure 2: Share of households whose out-of-pocket payments are above a line, for every line from 5% to 60%. Points: the two common lines. Kenya, 2013, households in the cleaned file, weighted.</figcaption>
</figure>

On all spending, the answer in <a href="#fig-threshold" class="quarto-xref">Figure 2</a> slides smoothly from
39% at a line of 5% to almost nothing at 60%. There is no dip or step
where catastrophe begins. So a report of "catastrophic spending" means little
until it says both the line and the share of what. When a director reads that
catastrophic spending fell, the first question is whether these two stayed the
same.

The choice also changes who is hit. In 14 European countries, a line on all
spending found catastrophe largely among richer households in many of them. A
method that first takes off food, rent and utilities found the poorest fifth hit
hardest in all of them.[^5] To see who is hit here, we must say who is poor.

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
  labs(x = "The line, as a share of the spending named above",
       y = "Households above", colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## Line them up from poor to rich

The file has no wealth and no income. As a stand-in we use spending per
**equivalent adult**. A household of five does not need five times what a person
alone needs, so `adults` counts its members as a smaller number of adults. We
line the households up by this, from poorest to richest, and cut the line into
fifths.

The poorest fifth paid US\$ 98 on average, and the
richest US\$ 1,132. The share
above 10% of all spending is 25% among the
poorest and 19% among the richest. Above
40% of spending other than food it is 11%
against 6%.

Look inside the poorest fifth. About 25 in
100 of its households paid more than a tenth of all they spent, and the others
did not. They stand close together on the ladder, and their bills are far
apart. Economists call fairness
between people in the same position **horizontal equity**. Fairness between
people in different positions, such as rich and poor, is **vertical equity**.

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

## A curve and one number

For vertical equity, we add up payments from the bottom of the ladder. On the
horizontal axis goes the share of households, poorest first. On the vertical
axis goes the share of all out-of-pocket money that they paid. This is the
**concentration curve**. Do the same for spending itself and we get the
**Lorenz curve**, the usual picture of inequality.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Two curves that sag far below the diagonal and run close together. The curve for out-of-pocket payments lies slightly below the curve for spending over most of the range." loading="lazy">
<figcaption>Figure 3: Concentration curve of out-of-pocket payments and Lorenz curve of spending, households ranked by spending per equivalent adult. The thin diagonal is equality. Kenya, 2013, weighted.</figcaption>
</figure>

A curve on the diagonal would mean that every part of the ladder paid its equal
share. Both curves in <a href="#fig-curve" class="quarto-xref">Figure 3</a> sag far below it: most of the money, paid and
spent, comes from the better-off.

The **concentration index** puts such a sag in one number.[^6] It is
twice the area between the diagonal and the curve. It is zero if payments are
spread evenly over the ladder, positive if they gather among the better-off, and
negative if they gather among the poor. The area counts as positive where the
curve lies below the diagonal. The index can also be computed without drawing
anything, from how payments \(y\) move together with the place on the ladder
<span class="lc-nowrap">\(r\),</span> where \(\mu\) is the mean payment:

$$C = \frac{2 \, \mathrm{cov}_w(y, r)}{\mu}$$

The small \(w\) says that households count by their weights. Here are both ways.

The two ways agree. The index of the Lorenz curve, 0.50,
is called the Gini coefficient. The index of payments is
0.54.

Is that fair? A payment is **progressive** if it takes a larger share from the
better-off, **regressive** if it takes a larger share from the poor, and
proportional if the shares are equal. So we compare payments not with the
diagonal but with spending. The difference of the two indices is called the
Kakwani index. Here it is +0.04, slightly
progressive: the payments gather among the better-off a little more than
spending does. The fifths do not climb in a straight line, though. As a share of
all spending, payments dip in the middle of the ladder.

With the impossible households left in, the index of payments would have been
0.99,
as if the richest households paid nearly everything.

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
ggplot(rbind(paid, spent),
       aes(households, share, colour = what, linetype = what)) +
  geom_abline(slope = 1, intercept = 0, linewidth = 0.3) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  coord_equal() +
  labs(x = "Share of households, poorest first",
       y = "Share of the money", colour = NULL, linetype = NULL)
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

{{% /lectures/code %}}

## Move the ladder and the answer turns

Now a doubt. Our ladder is built from all spending, which includes the health
bill. A household that pays a large bill by borrowing, or by selling a
goat, spends more that year, and so climbs the ladder. It looks richer because it
was ill. Flores and colleagues used Indian data to show what goes wrong. Money
found outside the usual budget inflates total spending, and poverty stays
hidden. There, such ways of coping paid for as much as three quarters of the
cost of hospital care.[^7]

We can build a second ladder from spending on everything except health.

<figure id="fig-ladders">
<img src="figures/fig-ladders-1.svg" alt="Two lines over five fifths. Ranked by all spending, the share stays between about 6% and 8% and rises a little at the top. Ranked by spending except health, it falls steadily from about 18% in the poorest fifth to about 6% in the richest." loading="lazy">
<figcaption>Figure 4: Out-of-pocket payments of each fifth as a share of the spending that ranks it: all spending, or spending except health. Same households, Kenya, 2013, weighted.</figcaption>
</figure>

The verdict has turned. On the second ladder, the poorest fifth paid out of
pocket an amount equal to 18% of its other
spending, and the richest 6%. The Kakwani index
is -0.17: regressive.

Which ladder is right? Neither is clean. The first lifts a household that
borrowed to pay. The second drops a household that paid by giving up other
things, which made it look poorer because it was ill. A file like this is likely
to hold both kinds, and we cannot tell them apart. So here **the ranking decides
the answer**, and the file has no income or wealth that could decide the
ranking.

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
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%"),
                     limits = c(0, NA)) +
  labs(x = "Fifth of households", y = "Paid out of pocket",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## How sure?

The households are a sample, so each index carries uncertainty. We draw the rows
again with replacement, a thousand times, and compute everything each time. This
is the **bootstrap**.

The 95% interval of the concentration index of payments runs from
0.51 to 0.57. That of
the Kakwani index on the first ladder runs from
+0.01 to +0.08, so it
leaves out zero, but not by much. On the second it runs from -0.21 to
-0.13.

These intervals are too narrow. The survey chose clusters of neighbouring
households, and neighbours resemble each other. The clusters are not in our file,
so we drew single households, as if each had been chosen on its own. With the
clusters counted, the interval for the first ladder might well include zero.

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

Some households in the file paid nothing at all.

That is 250 households,
1.3% when
weighted, and more often poor ones. On our measures they are perfectly
protected. Some may have had free care. The file does not say.

The larger problem is who is not in the file. A household that is ill and stays
at home pays nothing, and here it was mostly left out before we began. The same
authors used the whole 2013 survey to study this. Of the people who needed
outpatient or hospital care, 8.3% did not seek it, and 3.2% did not because of
cost. Of those kept away by cost, 38% lived in the poorest fifth of households
and 5% in the richest.[^8]

So a low share of catastrophic payments can mean good protection, or that people
never reached the counter. To judge a health system we need both what people
paid and what they went without. A price [keeps some patients
away](/lectures/health-econ/demand/).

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

Insured households paid more, and more of them were above the line:
31% against
17% for 10% of all spending. They also spend
more in all and live in towns more often, while a long illness is about as
common in both groups. So we compare within fifths.

<figure id="fig-insured">
<img src="figures/fig-insured-1.svg" alt="Two lines over five fifths. The insured, triangles, are above the uninsured, circles, in every fifth. The gap is widest in the poorest fifth, where only 126 households are insured, and narrows towards the richest." loading="lazy">
<figcaption>Figure 5: Share of households with out-of-pocket payments above 10% of all spending, by fifth and insurance. The numbers are households in the file. An association, not an effect of insurance. Kenya, 2013, weighted.</figcaption>
</figure>

The gap stays in every fifth (<a href="#fig-insured" class="quarto-xref">Figure 5</a>). Does insurance then ruin people?
The data cannot say so. People who expect large bills have the most reason to
buy cover, a problem that
[the insurance chapter](/lectures/health-econ/insurance/) takes up. The insured
may also use more care, and dearer care. The authors of the file note that in
2013 the national insurance fund did not cover outpatient care, so a card did
not spare those bills. And our ladder has the flaw we just met. This is an association, and nothing here is the
effect of insurance.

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

``` r
ggplot(within, aes(fifth, above_10, colour = status,
                   shape = status, group = status)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 3) +
  geom_text(aes(label = n,
                vjust = ifelse(status == "insured", -1.1, 2)),
            size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%"),
                     limits = c(0, 0.85)) +
  labs(x = "Fifth of households (all spending)",
       y = "Above the 10% line", colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Fair is not a number

"So what is fair?" asks the director. "Tell me, and I will pay for it."

The data can say who paid, not who should. One common view asks for
**equal treatment for equal need**: two patients with the same illness get the
same care, whatever they earn. That is horizontal equity in care. Many add that
payment should follow ability to pay, not need. Others would say that people
pay for what they use, as with other goods. These are different values, and no
index chooses between them.

The director wonders about a small flat fee for the exercise programme. It is
equal in money. It is not equal in burden, as the two invented households
showed: it takes a larger share from the one that has less, so it is regressive.
It may also keep that household away, and then our figures would show it paying
nothing.

## What we can now say

In this Kenyan survey of households that reached care, cleaned of
19 impossible rows, about
20% paid more than a tenth of all they
spent out of pocket, and about 7% paid
more than 40% of what was left after food. The number depends on the line and on
what it is a share of. Payments sit among the better-off on the ladder. Whether
they are progressive or regressive depends on how the ladder is built. The
insured paid more, and that is an association.

We cannot say what these households went without, what insurance did for them,
or what would be fair. The first needs other data, the second a fairer
comparison, and the third a choice.

The director writes "who pays" on the board and ticks it. Then they stop at the
empty space beside it. "We know who pays. Nobody has yet told me what the
programme costs." That is the question of
[What Does It Cost?](/lectures/health-econ/costs/).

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

[^6]: Wagstaff, A., Paci, P., & van Doorslaer, E. (1991). On the
    measurement of inequalities in health. *Social Science & Medicine*, 33(5),
    545--557. <https://doi.org/10.1016/0277-9536(91)90212-u>

[^7]: Flores, G., Krishnakumar, J., O'Donnell, O., & van Doorslaer, E.
    (2008). Coping with health-care costs: implications for the measurement of
    catastrophic expenditures and poverty. *Health Economics*, 17(12),
    1393--1412. <https://doi.org/10.1002/hec.1338>

[^8]: Njagi, P., Arsenijevic, J., & Groot, W. (2020). Cost--related unmet need
    for healthcare services in Kenya. *BMC Health Services Research*, 20, 322.
    <https://doi.org/10.1186/s12913-020-05189-3>
