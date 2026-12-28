---
title: Weigh It in the Open
description: >-
  Three people read one table about four ways to fight high blood pressure, and
  each picks a different winner. We lay out the table, drop what can fairly be
  dropped, add up scores and weights by hand, and use the sum to find where the
  three really differ.
date: 2024-10-26T00:00:00.000Z
weight: 120
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/tradeoffs/
  - /lectures/health-system/tradeoffs/slide/
params:
  kind: lecture
math: true
---


The adviser has pinned one sheet to the wall. It holds the facts about four ways
to spend the
[money the ministry offered](/lectures/health-systems/whole/) against high blood
pressure, US\$ 60,000 a year. The sum and the prices are invented. Nobody at the
table disputes a number on the sheet.

"Good," says the adviser. "Then which?"

"Visits," says the health officer. "Salt," says the director. "Free tablets,"
says the doctor.

The sheet describes a district of 96 villages, 8 health centres and
20,399 adults, all **simulated**, made by computer. The four
options are to carry on as now, to give free tablets, to send nurses and
volunteers who visit people at home, or to get less salt into food together with
the food makers. Each is best at something.

{{% lectures/code %}}

``` r
# loads the simulated district and the course's model
source("../files/policy.R", chdir = TRUE)
opt <- c("none", "tablets", "visits", "salt")
r <- sapply(opt, reach_of, simplify = FALSE)
```

``` r
helped <- sapply(r, function(x) sum(x$helped))
mmhg <- sapply(r, function(x) sum(x$drop)) # people times mm Hg
cost <- sapply(r, function(x) x$cost)      # US$ a year
# share of those helped who are in the poorest fifth
share <- sapply(r, function(x)
  if (any(x$helped)) mean(people$wealth[x$helped] == 1) else 0)
# people who stop paying for tablets
spared <- c(none = 0, tablets = sum(people$treated),
            visits = 0, salt = 0)
# can it be done? from 0 to 10, our invented judgement
doable <- c(none = 10, tablets = 8, visits = 4, salt = 3)
out <- nrow(places) -
  length(unique(people$village[r$visits$helped]))
never <- sum(r$visits$helped & people$told == 0)
round(rbind(helped, mmhg, cost, share = 100 * share,
            spared, doable))
```

           none tablets visits  salt
    helped    0     179   4211 20399
    mmhg      0    1611  21897 19719
    cost      0   38352  58954 20399
    share     0      13     25    20
    spared    0    1419      0     0
    doable   10       8      4     3

{{% /lectures/code %}}

## One sheet, four columns

The first try is one number. If we count the people each option newly helps, less
salt wins, since it reaches all 20,399 adults.

"Less salt gives each person very little," says the health officer. So we count
how much each gains as well, in millimetres of mercury (mm Hg), the unit of
blood pressure. We assume that free tablets lower it by 9 mm Hg in those who
start. In a trial in South Asia, home visits, with trained doctors and linked
care, lowered the upper number by 5.2 mm Hg more than usual care.[^1] For
salt we take 5.8 mm Hg for 6 grams less a day, from a review of trials, and
assume that people eat one gram less.[^2]

Multiplying the people by the drop, tablets give
179 × 9 = 1,611, visits
4,211 × 5.2 = 21,897, and salt
20,399 × 5.8 / 6 = 19,719.

The director also wants the bill. So for each option we write down what happens on
everything we care about if we choose it. Options are the columns. What we care
about, the **criteria**, are the rows. The grid is an **options table**.

<figure id="fig-table">
<img src="figures/fig-table-1.svg" alt="A grid of four options by eight criteria. People newly helped: 0 as now, 179 tablets, 4,211 visits, 20,399 salt. Sum of pressure lowering in mm Hg: 0, 1,611, 21,897, 19,719. Share in the poorest fifth: nobody, 13%, 25%, 20%. People who stop paying: 0, 1,419, 0, 0. Cost a year in US dollars: 0, 38,352, 58,954, 20,399. Can it be done, of 10: 10, 8, 4, 3. Then who gains and who is left out or pays." loading="lazy">
<figcaption>Figure 1: The options table. Shaded and bold: best in its row. Simulated people, invented prices, sourced or assumed effects. The marks for doing it and the food makers are invented.</figcaption>
</figure>

In <a href="#fig-table" class="quarto-xref">Figure 1</a> every column is shaded somewhere. Carrying on is cheapest and
easiest. Only free tablets take a bill off households, since the
1,419 people already on them stop paying. Visits lower the
most millimetres and lean most to the poor. Less salt helps the most people.

Visits look so good partly because the sum charges nothing for finding the
3,170 people they reach who were never told their pressure is high.
Somebody would have to measure in every house. The sum is also rough. A
millimetre counts the same whoever has it, although in the salt review the fall
was smaller in people with normal pressure. Nothing here follows anybody over
the years.

Visits and salt, 21,897 against 19,719, look
alike on paper. Within the 95% confidence intervals of the two effects, visits
run from 13,475 to 29,898 and salt, still at
one gram, from 8,568 to 31,210.

{{% lectures/code %}}

``` r
library(ggplot2)
rows <- c("People newly\nhelped", "mm Hg lower,\nall added up",
  "Of the helped,\npoorest fifth", "Stop paying\nfor tablets",
  "Cost a year,\nUS$", "Can it be\ndone? 0 to 10",
  "Who gains", "Left out,\nor pays")
cells <- rbind(
  num(helped), num(mmhg),
  c("nobody", pct(share[-1])), num(spared), num(cost), doable,
  c("nobody\nnew", paste0(num(spared[[2]] + helped[[2]]),
    "\non tablets"), paste(nrow(places) - out, "\nvillages"),
    "all\nadults"),
  c("the\nuntreated", "the never\ntold",
    paste(out, "\nvillages"), "food\nmakers"))
best <- rbind(helped == max(helped), mmhg == max(mmhg),
  share == max(share), spared == max(spared),
  cost == min(cost), doable == max(doable), FALSE, FALSE)
columns <- c("Carry on\nas now", "Free\ntablets", "Visits",
             "Less\nsalt")
grid <- data.frame(
  option = factor(rep(columns, each = 8), columns),
  row = factor(rep(rows, 4), rev(rows)),
  text = as.vector(cells), best = as.vector(best))
ggplot(grid, aes(option, row)) +
  geom_tile(aes(fill = best), colour = "white", linewidth = 1.5) +
  geom_text(aes(label = text,
    fontface = ifelse(best, "bold", "plain")), lineheight = 0.9) +
  scale_fill_manual(values = c("#eeeeec", "#a9d3d6"),
                    guide = "none") +
  scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank())
```

``` r
effects <- subset(options_file, option != "none")
spread <- data.frame(option = effects$option,
  low = effects$low * helped[effects$option],
  high = effects$high * helped[effects$option])
spread
```

             option      low     high
    tablets tablets  1253.00  1969.00
    visits   visits 13475.20 29898.10
    salt       salt  8567.58 31210.47

{{% /lectures/code %}}

## What can go without an argument

"Cross one out," says the director, who likes short lists.

One kind of crossing out needs no argument about values. If one option is at
least as good as another on every row, and better on at least one, you would
take it whatever you care about. The other is then **dominated**, and can go.

Take only four rows, for people, millimetres, the poorest fifth and cost. On
those,
free tablets lose to less salt on every line, and the director reaches for a
pen. A manual written for the British government advises a pause: ask whether
the loser has some advantage that the rows do not show.[^3] The doctor has
one. "1,419 people stop paying." The health officer has
another, that the centres already hand out tablets and nobody has to persuade a
food maker. So two rows join the sheet, and tablets stay. Adding rows after seeing
who loses is a habit to watch. Write down that you did it, and why.

With all the rows, none of our four is dominated. A newcomer is. The tablet
supplier offers the same tablets in a smarter box, at US\$ 30 a year instead of
24 (invented). It goes without a meeting.

{{% lectures/code %}}

``` r
# every column turned so that more is better
good <- cbind(helped, mmhg, share, cheap = -cost, spared, doable)
beats <- function(a, b, rows = colnames(good))
  all(good[a, rows] >= good[b, rows]) &&
  any(good[a, rows] > good[b, rows])
four <- c("helped", "mmhg", "share", "cheap")
beats("salt", "tablets", four)
```

    [1] TRUE

``` r
any(outer(opt, opt, Vectorize(beats))) # with all six
```

    [1] FALSE

{{% /lectures/code %}}

## Twelve questions before any number

Guideline writers face the same wall of rows. A group called
GRADE published **evidence to decision** frameworks in 2016: questions for a
panel to answer, with the evidence beside each.[^4] For a decision about a
health system or public health there are twelve, here folded into six.

{{% lectures/table %}}
<div class="table-scroll">

| The framework asks | Our sheet |
|:-----------------------------------|:-----------------------------------|
| Is the problem a priority? | Taken as settled |
| How large are good and bad effects, and the balance? | Millimetres. Nothing on harm |
| How sure are we of the effects? | One trial elsewhere, a review, assumptions |
| Do people value the outcomes differently? | It seems they do |
| What does it cost, how surely, and is it worth it? | Invented prices |
| Is it fair, acceptable and feasible? | Poorest fifth, who pays, can it be done |

</div>
<!--slot-->
Twelve questions in six lines, answered for our invented sheet.
{{% /lectures/table %}}

We wrote nothing about harm, and should admit it. The framework asks for
judgements and a conclusion with reasons, not for a sum. Its authors think a
weighted sum might sometimes help beside it, though much about such sums is
uncertain.

## The adviser wants one number

"Upstairs will not read a grid," says the adviser. "Give me a score."

A school report turns several marks into one total. For choices with several
goals that pull apart, the name is **multi-criteria analysis**, a family of
methods.[^5] The plainest one scores every option on every criterion,
weights each criterion, multiplies and adds.

First the marks. Each row becomes 0 to 100 points. For millimetres, the
poorest fifth and money spared, the best option gets 100 and the others their
share of it. "Can it be done" is the mark times ten. For cost, it is the share
of the US\$ 60,000 left unspent. People helped stays out, for a reason we come
to. Then come the weights, which add to 100.

{{% lectures/walkthrough id="1" %}}
What do visits and salt score for the health officer?
<!--slot-->

1.  The health officer's weights are 40 for millimetres, 30 for the poorest
    fifth, and 10 each for money spared, can it be done, and cost.

2.  Multiply the points of visits by the weights and add.

    40 × 100 + 30 × 100 +
    10 × 0 + 10 × 40 +
    10 × 2 = 7,420

3.  Do the same for less salt.

    40 × 90 + 30 × 80 +
    10 × 0 + 10 × 30 +
    10 × 66 = 6,960

4.  Divide both by 100, because the weights add to 100.

    74.2 and 69.6

{{% lectures/result %}}

For the health officer visits score 74 and
less salt 70. Visits lead.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$V = \frac{1}{100} \sum_{j} w_j \, s_j$$

\(s_j\) is the option's points on criterion <span class="lc-nowrap">\(j\),</span> and \(w_j\) the weight of
that criterion.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
two <- points[c("visits", "salt"), ]
parts <- sweep(two, 2, w[, "officer"], "*")
parts
```

           mmhg poorest paying doable cost
    visits 4000    3000      0    400   20
    salt   3600    2400      0    300  660

``` r
rowSums(parts) / 100
```

    visits   salt 
      74.2   69.6 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A weight of 10 on cost does not say that cost matters a little. A weight
belongs to the distance between the two ends of its scale. The health officer's
10 and 40 say that saving the whole US\$ 60,000 is worth a quarter as much to
them as going from no millimetres to 21,897.

These are called **swing weights**, because we ask how much it is worth to swing
this row from worst to best, compared with swinging that one. As the same manual
puts it, a weight reflects "both the range of difference of the options, and how
much that difference matters".

{{% lectures/deeper %}}
All the points
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Option          | mm Hg | Poorest | Spared | Doable | Cost |
|:----------------|------:|--------:|-------:|-------:|-----:|
| Carry on as now |     0 |       0 |      0 |    100 |  100 |
| Free tablets    |     7 |      53 |    100 |     80 |   36 |
| Visits          |   100 |     100 |      0 |     40 |    2 |
| Less salt       |    90 |      80 |      0 |     30 |   66 |

</div>
<!--slot-->
Points from 0 to 100.
{{% /lectures/table %}}

The adding takes something for granted: that what a criterion is worth does not
depend on how an option does on the others. The name for this is preference
independence. It fails if, say, lower cost matters only once an option is known
to work. Then a plain weighted sum is the wrong tool.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
points <- round(cbind(
  mmhg = 100 * mmhg / max(mmhg),
  poorest = 100 * share / max(share),
  paying = 100 * spared / max(spared),
  doable = 10 * doable,
  cost = 100 * (settings$budget - cost) / settings$budget))
points
```

            mmhg poorest paying doable cost
    none       0       0      0    100  100
    tablets    7      53    100     80   36
    visits   100     100      0     40    2
    salt      90      80      0     30   66

``` r
w <- cbind(officer = c(40, 30, 10, 10, 10),
           director = c(30, 10, 0, 20, 40),
           doctor = c(15, 10, 40, 30, 5))
rownames(w) <- colnames(points)
w
```

            officer director doctor
    mmhg         40       30     15
    poorest      30       10     10
    paying       10        0     40
    doable       10       20     30
    cost         10       40      5

{{% lectures/then %}}
What do visits and salt score for the health officer?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Three people, three winners

The director and the doctor give their weights, each unseen by the others
(<a href="#fig-weights" class="quarto-xref">Figure 2</a>).

<figure id="fig-weights">
<img src="figures/fig-weights-1.svg" alt="Dot plot of weights for three people on five criteria. Health officer: 40, 30, 10, 10, 10. Director: 30, 10, 0, 20, 40. Doctor: 15, 10, 40, 30, 5. The order is mm Hg, poorest fifth, money spared, can it be done, cost." loading="lazy">
<figcaption>Figure 2: Where the three differ. Weights out of 100 given by three people to five criteria; invented.</figcaption>
</figure>
{{% lectures/table %}}
<div class="table-scroll">

| Option          | Health officer | Director | Doctor |
|:----------------|---------------:|---------:|-------:|
| Carry on as now |             20 |       60 |     35 |
| Free tablets    |             40 |       38 |     72 |
| Visits          |             74 |       49 |     37 |
| Less salt       |             70 |       67 |     34 |

</div>
<!--slot-->
Same points, three sets of weights, three winners.
{{% /lectures/table %}}

The health officer's sum chooses visits. The director's chooses less salt,
many millimetres at a low price. The doctor's chooses free tablets, mostly because households
stop paying. Nobody cheated or misread a number. A weight says what a person
thinks is worth more, and the district cannot supply it.

{{% lectures/code %}}

``` r
crit <- c("mm Hg lower", "Poorest fifth", "Stop paying",
          "Can it be done", "Cost")
who <- c("Health officer", "Director", "Doctor")
marks <- data.frame(
  who = factor(rep(who, each = 5), who),
  y = rep(5:1, 3) + rep(c(0.22, 0, -0.22), each = 5),
  weight = as.vector(w))
ggplot(marks, aes(weight, y, colour = who, shape = who)) +
  geom_segment(aes(x = 0, xend = weight, yend = y),
               linewidth = 0.5) +
  geom_point(size = 3.5) +
  scale_y_continuous(breaks = 5:1, labels = crit) +
  scale_colour_manual(
    values = c("#0f7981", "#8a4b00", "#555a63")) +
  labs(x = "Weight", y = NULL, colour = NULL, shape = NULL) +
  theme(legend.location = "plot",
        panel.grid.major.y = element_blank())
```

``` r
sums <- points %*% w / 100
round(sums)
```

            officer director doctor
    none         20       60     35
    tablets      40       38     72
    visits       74       49     37
    salt         70       67     34

``` r
winner <- opt[apply(sums, 2, which.max)]
winner
```

    [1] "visits"  "salt"    "tablets"

{{% /lectures/code %}}

## Move one weight and watch

"Then I will find the right weights," says the adviser. There are no right ones
to find, but we can move one and see when the winner changes. We slide the health officer's
weight on cost from 0 to 100, and the other four share what is left in the same
proportions.

<figure id="fig-cost">
<img src="figures/fig-cost-1.svg" alt="Four straight lines of total score against the weight on cost from 0 to 100. Visits start highest and fall steeply. Less salt stays near 70 and leads from a weight of 17. Carry on as now rises and leads from 64. Free tablets stay near 40 and never lead." loading="lazy">
<figcaption>Figure 3: As cost weighs more, the winner goes from visits to less salt to carry on as now. Health officer’s other weights; simulated district, invented prices and judgements.</figcaption>
</figure>

Once cost weighs 17, less salt takes the lead from visits. From
64 the winner is to carry on as now, because doing nothing new costs
nothing. So a sum with cost inside can tell us, very politely, to buy nothing.
The health officer sits at 10, not far from voting for
salt.

{{% lectures/deeper %}}
Every weight at once
<!--slot-->

Sliding one weight looks along one line only. We can also draw all five weights
by lot, many times, with every mix equally likely, and count the winners.

Of 100 such mixes, carrying on wins about 16, free
tablets 39, visits
23 and less salt
22. These are not chances of being right, and no
people stand behind the mixes. They show only that each option can win.

{{% lectures/code %}}

``` r
set.seed(1026)
draws <- 10000
x <- matrix(rexp(5 * draws), 5)
x <- sweep(x, 2, colSums(x), "/") # five weights adding to 1
lots <- factor(opt[apply(points %*% x, 2, which.max)], opt)
odds <- table(lots) / draws
round(100 * odds)
```

    lots
       none tablets  visits    salt 
         16      39      23      22 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
k <- 0:100
line <- t(sapply(k, function(cost_w) {
  v <- w[, "officer"]
  v[1:4] <- v[1:4] / sum(v[1:4]) * (100 - cost_w)
  v["cost"] <- cost_w
  drop(points %*% v) / 100
}))
top <- opt[apply(line, 1, which.max)]
turns <- k[which(top[-1] != top[-length(top)]) + 1]
turns
```

    [1] 17 64

``` r
long <- data.frame(k = rep(k, 4), score = as.vector(line),
                   option = rep(opt, each = length(k)))
tags <- data.frame(
  k = c(2, 100, 100, 88),
  score = c(90, 73, 29, 99),
  h = c(0, 1, 1, 1),
  option = c("visits", "salt", "tablets", "none"),
  text = c("Visits", "Less salt", "Free tablets", "Carry on"))
shade <- c(none = "#555a63", tablets = "#8a4b00",
           visits = "#0f7981", salt = "#161c26")
ggplot(long, aes(k, score, colour = option)) +
  geom_vline(xintercept = turns, colour = "#9aa0a6",
             linetype = "dotted") +
  geom_line(aes(linetype = option), linewidth = 1) +
  geom_text(data = tags, aes(label = text, hjust = h)) +
  scale_colour_manual(values = shade, guide = "none") +
  scale_linetype_manual(values = c(none = "dotdash",
    tablets = "dashed", visits = "solid", salt = "longdash"),
    guide = "none") +
  scale_x_continuous(breaks = c(0, turns, 100)) +
  labs(x = "Weight on cost", y = "Total score")
```

{{% lectures/then %}}
Every weight at once
{{% /lectures/then %}}
{{% /lectures/code %}}

## Three ways the sum misleads

A statistician looks in. "Where is your row of people helped? Put it back."

It looks harmless. But the millimetres were made from the people, so the row
counts them a second time.

With a weight of 20 for it, the health officer's salt scores
75 and visits 65, so the winner
has changed although no fact has. This is **double counting**.

The second trap is the scale. Suppose cost is marked pass or fail: within the
budget gets 100, over it gets 0. All four fit inside US\$ 60,000.

Now the director's own weights give visits 88 and
salt 81. Cost still carries a weight of 40 and no
longer separates anything. So the person who chose the scale has, in effect, cast
a vote.

The third trap is a price that nobody said aloud.

{{% lectures/walkthrough id="2" %}}
What price did the director put on a millimetre?
<!--slot-->

1.  The director's 40 points on cost stand for the whole US\$ 60,000. One point
    stands for

    60,000 / 40 = 1,500 US\$

2.  The 30 points on millimetres stand for 21,897 mm Hg. One point
    stands for

    21,897 / 30 =
    730 mm Hg

3.  So those two amounts are worth the same.

    1,500 /
    730 = about
    2 US\$ for each mm Hg

{{% lectures/result %}}

The director's sheet pays about US\$ 2 for one
person's pressure to be 1 mm Hg lower for a year. The health officer's pays
about US\$ 11.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{price} = \frac{w_m / M}{w_c / B}$$

\(w_m\) and \(w_c\) are the weights on millimetres and cost, \(M\) the most
millimetres any option gives, and \(B\) the budget.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
price <- (w["mmhg", ] / max(mmhg)) /
  (w["cost", ] / settings$budget)
round(price, 1)
```

     officer director   doctor 
        11.0      2.1      8.2 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Every weighted sum with cost in it holds such a price, and one way out is to lay
cost beside the total.

{{% lectures/deeper %}}
Where these prices are taken up
<!--slot-->

What a year of healthy life may cost is asked in
[Is It Worth It?](/lectures/health-economics/comparison/) Scoring a district's
problems is shown in
[The District on One Page](/lectures/community-epidemiology/report/).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
many <- round(100 * helped / max(helped))
twice <- (drop(points %*% w[, "officer"]) + 20 * many) / 120
round(twice)
```

       none tablets  visits    salt 
         17      34      65      75 

``` r
afford <- points
afford[, "cost"] <- 100 * (cost <= settings$budget)
passed <- drop(afford %*% w[, "director"]) / 100
round(passed)
```

       none tablets  visits    salt 
         60      63      88      81 

{{% lectures/then %}}
What price did the director put on a millimetre?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the sum is for

The adviser would like to write "visits, 74" and go upstairs. That is the last
trap, because a tidy total ends the talk before the disagreement has come out.
We go back to <a href="#fig-weights" class="quarto-xref">Figure 2</a> instead. The doctor stands apart on money taken off
households, the director on cost, the health officer on the poorest fifth. So the
meeting can leave 74 against 70 alone and ask what it is worth that
1,419 people stop paying, and who has the right to say.

{{% lectures/takeaway %}}

The same sheet gives three winners under three sets of weights, visits for the
health officer, less salt for the director and free tablets for the doctor. The
sum shows where they differ, and people still have to decide.

{{% /lectures/takeaway %}}

In practice, show the table before any total, with who gains and who pays. Let
people give weights on their own first and have those far from the rest explain
why, as the manual suggests for groups. Report where the winner changes. Then a
named person or body decides and writes down the reasons. The GRADE authors add
that panels "should not fail to make a recommendation simply because different
people would make different choices".

Nobody from the villages gave a weight, and no weighting will tell us what visits
or salt would really do.

"So visits or salt?" says the director.

On this sheet we cannot tell. Visits come to 21,897
millimetres and salt to 19,719, and the whole range that the trials
leave for visits lies inside the range for salt.

[^1]: Jafar TH, Gandhi M, de Silva HA and others. A community-based
    intervention for managing hypertension in rural South Asia. *New England
    Journal of Medicine*. 2020;382:717-726.
    <https://doi.org/10.1056/NEJMoa1911965>

[^2]: He FJ, Li J, MacGregor GA. Effect of longer term modest salt reduction on
    blood pressure: Cochrane systematic review and meta-analysis of randomised
    trials. *BMJ*. 2013;346:f1325. <https://doi.org/10.1136/bmj.f1325>

[^3]: Dodgson J, Spackman M, Pearman A, Phillips L. *Multi-criteria
    analysis: a manual*. London: Department for Communities and Local
    Government; 2009. <https://researchonline.lse.ac.uk/id/eprint/12761/>

[^4]: Alonso-Coello P, Schünemann HJ, Moberg J and others. GRADE Evidence to
    Decision (EtD) frameworks: a systematic and transparent approach to making
    well informed healthcare choices. 1: Introduction. *BMJ*. 2016;353:i2016.
    <https://doi.org/10.1136/bmj.i2016>

[^5]: Thokala P, Devlin N, Marsh K and others. Multiple criteria decision
    analysis for health care decision making: an introduction. Report 1 of the
    ISPOR MCDA Emerging Good Practices Task Force. *Value in Health*.
    2016;19:1-13. <https://doi.org/10.1016/j.jval.2015.12.003>
