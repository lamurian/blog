---
title: Good, Compared to What?
description: >-
  A newspaper puts Indonesia half way down a league table of health systems. We
  build a small table of our own, by hand and then for 77 countries, watch them
  change places when the rule changes, and set child deaths against money.
date: 2024-05-11T00:00:00.000Z
weight: 20
tags:
  - health-policy
  - r
math: true
aliases:
  - /lectures/health-system/performance/
  - /lectures/health-system/performance/slide/
params:
  kind: lecture
---


The adviser drops a newspaper on the table. Across two columns runs a league table
of health systems. France is on top. The adviser's finger is half way down, on
Indonesia, ninety-second of 191.

"Upstairs they have read this," says the adviser. "They want to know whether
ninety-second is bad."

"Compared with what?" asks the director.

"With the other countries. It is a table."

The newspaper is our invention. The table is real: the World Health Organization
(WHO) printed it in 2000, and league tables have long lives.[^1] Under it lies
the question of this chapter: which country has the best health system?

[The last chapter](/lectures/health-systems/whole/) asked what a system is for,
and found more goals than health. To rank systems, somebody has to measure them
all and add them up.

{{% lectures/code %}}

``` r
systems <- read.csv("../files/systems.csv")    # real, World Bank
spending <- read.csv("../../data/spending.csv") # real, World Bank

y2019 <- subset(systems, year == 2019)
services <- c("vaccinated", "births", "tuberculosis", "sanitation")
full <- complete.cases(y2019[services])
league <- y2019[full, ]   # countries with all four numbers
gone <- y2019[!full, ]    # countries with a gap

geometric <- function(x) exp(mean(log(x)))  # fourth root of the product
place <- function(x) rank(-x, ties.method = "min")  # 1 is highest
league$geo <- apply(league[services], 1, geometric)
league$plain <- rowMeans(league[services])
league$worst <- apply(league[services], 1, min)
league$r_geo <- place(league$geo)
league$r_plain <- place(league$plain)
league$r_worst <- place(league$worst)
ranks <- league[c("r_geo", "r_plain", "r_worst")]
league$move <- apply(ranks, 1, max) - apply(ranks, 1, min)

of <- function(code) league[league$code == code, ]
idn <- of("IDN"); tha <- of("THA"); jpn <- of("JPN")
rou <- of("ROU"); fra <- of("FRA")
biggest <- league[which.max(league$move), ]
```

{{% /lectures/code %}}

## A table that was made once

WHO scored 191 countries on health, on how evenly health is spread, on
**responsiveness** (how decently people are treated), on how evenly that is
spread, and on how fairly the bill is shared. Weighted and added, these said what
a country had achieved. A second score, **performance**, asked how much that is
for a country that spends so much and whose adults went to school for so many
years. The newspaper printed the second.

{{% lectures/table %}}
<div class="table-scroll">

| Place among 191 | Spending | Achieved | For what it had |
|:----------------|---------:|---------:|----------------:|
| France          |        4 |        6 |               1 |
| Japan           |       13 |        1 |              10 |
| United States   |        1 |       15 |              37 |
| Indonesia       |      154 |      106 |              92 |

</div>
<!--slot-->
One report, two orders. WHO's estimates for 1997.
{{% /lectures/table %}}

Japan is first in what it achieves and tenth in performance. Both can be right,
since they answer different questions. WHO also printed how sure it was:
Indonesia's 92nd place could plausibly be anything from 85th to 107th.

Critics arrived quickly. Where little had been measured, models estimated. The
weights came from a survey of 1,006 people, half of them WHO's own
staff. One paper noted how much the order resembled the world ranking of
national football teams. The table was made once.[^2] Yet a scholar
looking back after ten years judged that the report had put the performance of
health systems on the political agenda.[^3]

{{% lectures/deeper %}}
How the second score was built
<!--slot-->

The five scores weighed a quarter, a quarter, an eighth, an eighth and a
quarter, in the order above. Responsiveness was scored from a survey of 1,791
informed people in 35 countries.

For each country WHO estimated a ceiling, the most that could be reached with its
spending and its adults' years of schooling, and a floor, what it would reach
without a working health system. Performance says how far up from the floor
towards the ceiling the country had come. A country far down the ladder of
achievement could stand high here, if little more could have been expected of it.
The framework behind the goals is set out by Murray and Frenk.[^4]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# typed from The World Health Report 2000, annex tables 1, 9 and 10
whr <- data.frame(
  country = c("France", "Japan", "United States", "Indonesia"),
  spends = c(4, 13, 1, 154), achieves = c(6, 1, 15, 106),
  performance = c(1, 10, 37, 92))
```

{{% /lectures/code %}}

## Five words that are not one

The doctor wants to count what happens to patients, the director what was bought.
Take the trouble that brought the adviser here, high blood pressure.

<div class="table-scroll">

| Word        | For high blood pressure                                       |
|:-----------------------------------|:-----------------------------------|
| **Input**   | nurses, cuffs, tablets, money                                 |
| **Process** | what is done: a nurse takes the pressure and explains         |
| **Output**  | what comes out: people measured, tablets handed over          |
| **Outcome** | what changes in people: pressure under control, fewer strokes |
| **Goal**    | what it was all for: health, fairly shared, without ruin      |

</div>

A health centre can have the input and no process (the cuff stays in a drawer),
or the process and no outcome (measured, and sent home without tablets). A classic
paper on the quality of care speaks of structure, process and outcome, and others
draw their lines a little differently.[^5]

A number that stands in for something we care about is an **indicator**. Tablets
handed over can stand in for treatment, though nobody has seen them swallowed.
Before trusting an indicator, ask:

- Which question does it answer?
- What is divided by what?
- Is it there, and counted the same way, in every place compared?
- Could it get better while the thing itself does not?

{{% lectures/takeaway %}}

An indicator is useful for a question. Name the question before you read the
number.

{{% /lectures/takeaway %}}

## Build a table of your own

We make a small league table with nothing hidden: four services, from the World
Bank's figures for 2019, the last year before the pandemic.[^6] In each, more
is better.

<div class="table-scroll">

| Indicator | Out of every 100 | Kind |
|:-----------------------|:-----------------------|:-----------------------|
| Vaccinated | children of one: three doses against diphtheria, tetanus, whooping cough | output |
| Skilled birth | births with a trained health worker there | process |
| Tuberculosis | new patients recorded as treated with success | outcome of care |
| Sanitation | people with at least a basic toilet, not shared between households | much of it built outside health care |

</div>

Several indicators pressed into one number make a **composite index**. The
Organisation for Economic Co-operation and Development (OECD) has a handbook on
building them.[^7] An index needs a rule. The first rule anybody thinks of is the **plain mean**: add, then
divide.

Take two invented countries with two services each, one with 100 and 20, the
other with 60 and 60. Both average 60, though in the first, eight in ten go
without the second service.

The **geometric mean** covers up less: multiply the two numbers and take the
square root. The first country drops to 44.7, the second stays
at 60. A third rule is harsher still, and scores each
country by its **worst service** alone.

{{% lectures/walkthrough id="1" %}}
What is Indonesia's score?
<!--slot-->

1.  Take the four numbers: vaccinated, skilled birth, tuberculosis, sanitation.

    85, 94.7, 83 and 80.2

2.  Plain mean: add them and divide by four.

    342.9 / 4 = 85.7

3.  Geometric mean: multiply all four.

    About 53.6 million

4.  Take the square root of that, then the square root again.

    7,319, then 85.6

5.  Worst service: pick the smallest of the four.

    80.2, sanitation

{{% lectures/result %}}

One country, four numbers, three scores: 85.6 by the geometric mean,
85.7 by the plain mean and 80.2 by the worst service.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$G = \sqrt[4]{v \times b \times t \times s}$$

\(v\) vaccinated, \(b\) skilled birth, \(t\) tuberculosis, \(s\) sanitation, each
out of 100.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
four <- unlist(idn[services])
four
```

      vaccinated       births tuberculosis   sanitation 
          85.000       94.700       83.000       80.177 

``` r
c(plain = mean(four), geometric = geometric(four), worst = min(four))
```

        plain geometric     worst 
     85.71925  85.55082  80.17700 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Is 85.6 good? To make a rank we need the other countries.

## Who has all four numbers?

Our file has 193 countries. For 2019, only 77 of them
have all four numbers, and those are our table. The other 116 are not
at zero. A number is missing, and 107 of them lack the
one for births. Viet Nam has it for 2014 and for 2021, not for 2019. Sri Lanka,
India, China and the United Kingdom are missing too.

The gaps did not fall by lot.

Of the high-income countries, 55 in 100 are in, of the
low-income ones 29. In the middle country of those we
kept, 11 of 1,000 children die before the age of five. Among those
we lost, 21.

So our 77 are on the whole better off than the rest, and a rank
among them is not a rank in the world. We left the gaps out. WHO filled gaps with estimates in
2000, which is a choice as well. Or we could accept, for each number, the latest
one from 2015 to 2019. Then 154 countries enter, and Indonesia is
79th.

{{% lectures/code %}}

``` r
income <- table(y2019$income, ifelse(full, "in", "out"))
income
```

                         
                          in out
      High income         35  29
      Low income           7  17
      Lower middle income 12  35
      Upper middle income 23  35

``` r
tapply(y2019$child, ifelse(full, "in", "out"), median, na.rm = TRUE)
```

      in  out 
    11.3 21.2 

``` r
# accept the latest figure from 2015 to 2019 instead
recent <- subset(systems, year %in% 2015:2019)
recent <- recent[order(recent$code, recent$year), ]
last <- function(x) if (all(is.na(x))) NA else tail(x[!is.na(x)], 1)
recent <- aggregate(recent[services], list(code = recent$code), last)
recent <- recent[complete.cases(recent), ]
recent$r_geo <- place(apply(recent[services], 1, geometric))
```

{{% /lectures/code %}}

## Change the rule, and they change places

Now rank the 77. By the geometric mean Indonesia is
49th. By the plain mean it is 51st, and by
its worst service 25th.

<figure id="fig-ranks">
<img src="figures/fig-ranks-1.svg" alt="A chart of ranks under three rules: geometric mean, plain mean, worst service. Most grey lines run nearly level between the first two rules and cross towards the third. Indonesia goes from 49th to 51st to 25th, Romania from 43rd to 46th to 16th, Japan from 32nd and 32nd down to 54th, and Thailand stays near the top at 13th, 12th and 12th." loading="lazy">
<figcaption>Figure 1: Real figures for 2019, World Bank. The rank of the 77 countries under three rules, 1 at the top. Grey lines are the countries not named.</figcaption>
</figure>

In <a href="#fig-ranks" class="quarto-xref">Figure 1</a> the two means tell much the same story: no country moves more than
7 places between them. The worst service
asks something else, where the biggest hole is, and the lines cross.

{{% lectures/keynumber %}}
30
<!--slot-->

places is the largest move: Romania is 46th by
the plain mean and 16th by its worst service. Not one
number about the country changed.

{{% /lectures/keynumber %}}

Ranks also stretch small gaps. From 8th to 11th place the geometric scores differ
by 0.2 of a point, and two of
the four figures come only in whole numbers. And we gave the four services equal
weight, which nobody voted for.

{{% lectures/deeper %}}
Draw the weights by lot
<!--slot-->

Keep the 77 countries and the geometric mean, and let the four services weigh
differently. We draw 1,000 mixes of weights at random, every mix as likely as any
other.

Indonesia lands anywhere from 28th to 68th. In
9 mixes of 10 it is between 35th and
60th. The OECD handbook advises this kind of check,
called **sensitivity analysis**: change the choices and see what holds.

{{% lectures/code %}}

``` r
set.seed(2019)
w <- matrix(rexp(4000), ncol = 4)
w <- w / rowSums(w)   # each row adds up to 1
logs <- log(as.matrix(league[services]))
drawn <- apply(w, 1, function(wi) place(as.vector(logs %*% wi)))
ours <- drawn[league$code == "IDN", ]
quantile(ours, c(0, 0.05, 0.5, 0.95, 1))
```

      0%   5%  50%  95% 100% 
      28   35   53   60   68 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
picked <- c(IDN = "#8a4b00", JPN = "#0f7981",
            ROU = "#7a3b8f", THA = "#161c26")
long <- data.frame(
  code = rep(league$code, 3), country = rep(league$country, 3),
  rule = rep(1:3, each = nrow(league)),
  rank = c(league$r_geo, league$r_plain, league$r_worst))
shown <- subset(long, code %in% names(picked))
left <- subset(shown, rule == 1)
right <- subset(shown, rule == 3)
ggplot(long, aes(rule, rank, group = code)) +
  geom_line(colour = "#c9cbcd", linewidth = 0.3) +
  geom_line(data = shown, aes(colour = code), linewidth = 1.3) +
  geom_point(data = shown, aes(colour = code), size = 2.5) +
  geom_text(data = left, aes(x = 0.92, colour = code,
            label = paste(country, rank)), hjust = 1) +
  geom_text(data = right, aes(x = 3.08, colour = code,
            label = paste(rank, country)), hjust = 0) +
  scale_colour_manual(values = picked) +
  scale_x_continuous(limits = c(0.1, 3.9), breaks = 1:3,
    labels = c("geometric\nmean", "plain\nmean", "worst\nservice")) +
  scale_y_reverse(breaks = c(1, 20, 40, 60, 77)) +
  labs(x = NULL, y = "Rank") +
  theme(legend.position = "none", panel.grid.major.x = element_blank())
```

{{% lectures/then %}}
Draw the weights by lot
{{% /lectures/then %}}
{{% /lectures/code %}}

## Twelve in a hundred

One service decides much of our table. Tuberculosis is the lowest of the four
numbers in 52 of the
77 countries. France has 95, 97.6 and
98.6 for the other three, and 12 for this one.
That puts it 72nd of 77.

What is a 12? WHO's tuberculosis programme publishes the counts behind it.[^8]

{{% lectures/walkthrough id="2" %}}
What lies behind France's 12?
<!--slot-->

1.  Patients registered in 2019.

    4,814

2.  Recorded as treated with success.

    581, or 12 in 100

3.  Recorded as died, lost to follow-up, or treatment failed.

    70 + 38 + 0 = 108

4.  What is left has no result at all.

    4,814 − 581 − 108 = 4,125

{{% lectures/result %}}

86 in 100 patients have no result recorded.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# typed from WHO's file of treatment outcomes, patients of 2019
total <- 4814; success <- 581; died <- 70; lost <- 38; failed <- 0
unknown <- total - success - died - lost - failed
c(success = success / total, unknown = unknown / total)
```

      success   unknown 
    0.1206897 0.8568758 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

WHO calls a patient without a result "not evaluated". The rate divides by
everybody registered, so such a patient counts as not a success.[^9] Here the
indicator answers "for how many was success written down?" It does not say how
many were cured, and nothing in it shows that French care is poor, or good.

Japan has 66. There the file records 3,327 of 14,422 patients as
died, and a death from any cause counts. Who falls ill matters to
such a number, as well as how they are treated. Leave tuberculosis out of our
index, and France moves from 72nd to
27th.

## What did it cost?

"Never mind services," says the director. "What did they pay, and what did they
get?" Take one outcome, how many of 1,000 children born die before their fifth
birthday. Set it against health spending per person in 2019, in **international
dollars**, which buy about the same everywhere.[^10]

<figure id="fig-money">
<img src="figures/fig-money-1.svg" alt="Scatter plot on two log scales. A broad band of countries falls from the upper left, where little is spent and often more than 50 children in 1,000 die, to the lower right, where much is spent and fewer than 5 die. Sri Lanka, Thailand, Viet Nam and Indonesia lie in the lower half of the band, Sri Lanka lowest. The United States is at the far right, about level with Sri Lanka." loading="lazy">
<figcaption>Figure 2: Real figures for 2019, World Bank: child deaths against health spending per person in international dollars. One dot per country. On both axes, equal steps are equal multiples.</figcaption>
</figure>
{{% lectures/table %}}
<div class="table-scroll">

| Country       | Int\$ a person | Deaths per 1,000 |
|:--------------|---------------:|-----------------:|
| Sri Lanka     |            508 |              7.2 |
| Thailand      |            757 |             10.4 |
| Viet Nam      |            549 |             20.0 |
| Indonesia     |            345 |             21.8 |
| United States |         10,550 |              6.5 |

</div>
<!--slot-->
Spending and child deaths, 2019.
{{% /lectures/table %}}

The band in <a href="#fig-money" class="quarto-xref">Figure 2</a> falls: where more is spent, fewer children die. Why such
bands bend, and how to read this kind of ruler, is in
[Nothing Is Free](/lectures/health-economics/scarcity/).

Inside the band there is room. Sri Lanka spent less per person than Thailand and
lost fewer children. The United States spent about
21 times as much as Sri Lanka, and
their two death figures are close. Neither Sri Lanka nor Viet Nam is even in our
77.

A dot is not a verdict on anybody's doctors. Children also live or die by food,
water, toilets, their mothers' schooling, income and peace. The conditions of
daily life shape health,[^11] so health is not made by care alone, and results
are not bought by money alone. The chart cannot
say what the next dollar would buy.

{{% lectures/code %}}

``` r
money <- merge(y2019[c("code", "country", "child")],
  subset(spending, year == 2019)[c("code", "health_ppp")])
money <- money[complete.cases(money), ]
five <- money[match(c("LKA", "THA", "VNM", "IDN", "USA"), money$code), ]
five
```

        code       country child health_ppp
    102  LKA     Sri Lanka   7.2    508.187
    170  THA      Thailand  10.4    756.757
    187  VNM      Viet Nam  20.0    548.604
    77   IDN     Indonesia  21.8    345.046
    183  USA United States   6.5  10550.200

``` r
five$x <- c(75, 2200, 2400, 70, 6500)
five$y <- c(3.4, 2.1, 40, 9, 22)
ggplot(money, aes(health_ppp, child)) +
  geom_point(alpha = 0.35) +
  geom_segment(data = five, aes(x = x, y = y, xend = health_ppp,
               yend = child), colour = "#484d54", linewidth = 0.4) +
  geom_point(data = five, colour = "#8a4b00", size = 3) +
  geom_label(data = five, aes(x, y, label = country), border.colour = NA,
             fill = "white", label.padding = unit(0.1, "lines")) +
  scale_x_log10(breaks = c(100, 500, 2000, 10000),
    labels = c("100", "500", "2,000", "10,000")) +
  scale_y_log10(breaks = c(2, 5, 10, 20, 50, 100, 200)) +
  labs(x = "Spending per person (Int$, 2019)",
       y = "Child deaths per 1,000 births")
```

{{% /lectures/code %}}

## What is used now

For the United Nations goal of care for everybody without hardship, WHO keeps an
index of **service coverage**: 14 measures, from care in pregnancy to beds and
health workers, joined by a geometric mean on a scale of 0 to 100. Vaccination,
sanitation and tuberculosis treatment are among them. For the world
it rose from 45 in 2000 to 68 in 2021. It fills gaps with values from other years
or from a country's region.[^12]

Good practice says what an index is for, shows its parts, counts who is missing
and reports what moves when the rule changes. The OECD handbook warns that
a poorly built or poorly read index can mislead.

## What we tell the adviser

"So which is best?" Best at what, for how much, among which countries, and added
up how? Indonesia was 92nd of 191 in WHO's table of performance for 1997, and is
49th of 77 in ours for 2019. Neither is *the*
place of its health system.

{{% lectures/takeaway %}}

A rank is a pile of choices: who is counted, what is counted and how it is added.
Ask for them before you react to the number.

{{% /lectures/takeaway %}}

We can say which of our four numbers is lowest for Indonesia, sanitation at
80.2, and ask why. We cannot say from this that its care is
good or bad.

"I cannot put all that in a headline," says the adviser.

"The newspaper did not," says the director.

The health officer has been waiting. "Every number here is for a whole country.
Eighty in a hundred with a toilet can be a town where nearly everyone has one and
a village where few do. A country's average is fair to nobody in it." With blood
pressure the question becomes practical. Among a hundred people who have it, how
many end up with it under control, and where do the others drop out? That is
[The Leaking Pipe](/lectures/health-systems/coverage/).

[^1]: World Health Organization (2000). *The World Health Report 2000. Health
    Systems: Improving Performance*. <https://iris.who.int/handle/10665/42281>.
    The places are from annex tables 1, 9 and 10; the weights, the surveys and the
    method from chapter 2 and the notes to the annex.

[^2]: Schütte S, Acevedo PNM, Flahault A (2018). Health systems around the
    world: a comparison of existing health system rankings. *Journal of Global
    Health*, 8(1), 010407. <https://doi.org/10.7189/jogh.08.010407>

[^3]: McKee M (2010). The World Health Report 2000: 10 years on. *Health
    Policy and Planning*, 25(5), 346--348.
    <https://doi.org/10.1093/heapol/czq032>. Also for the estimates by models and
    the comparison with football.

[^4]: Murray CJL, Frenk J (2000). A framework for assessing the performance
    of health systems. *Bulletin of the World Health Organization*, 78(6), 717--731.
    <https://www.ncbi.nlm.nih.gov/pmc/articles/PMC2560787/>

[^5]: Donabedian A (1988). The quality of care. How can it be assessed?
    *JAMA*, 260(12), 1743--1748. <https://doi.org/10.1001/jama.1988.03410120089033>

[^6]: World Bank. *World Development Indicators*. <https://data.worldbank.org>,
    CC BY 4.0. Indicators SH.IMM.IDPT, SH.STA.BRTC.ZS, SH.TBS.CURE.ZS,
    SH.STA.BASS.ZS and SH.DYN.MORT. Our extract is
    [systems.csv](/lectures/health-systems/files/systems.csv).

[^7]: OECD and European Commission Joint Research Centre (2008). *Handbook on
    Constructing Composite Indicators: Methodology and User Guide*.
    <https://doi.org/10.1787/9789264043466-en>

[^8]: World Health Organization, Global Tuberculosis Programme. Treatment
    outcomes by country and year. Our counts for France and Japan are of the
    patients registered in 2019.
    <https://www.who.int/teams/global-tuberculosis-programme/data>

[^9]: World Health Organization (2013, updated 2020). *Definitions and
    reporting framework for tuberculosis: 2013 revision*.
    <https://www.who.int/publications/i/item/9789241505345>

[^10]: World Bank, *World Development Indicators*, current health
    expenditure per person in current international dollars, SH.XPD.CHEX.PP.CD,
    CC BY 4.0. Our extract is [spending.csv](/lectures/data/spending.csv).

[^11]: Commission on Social Determinants of Health (2008). *Closing the gap in
    a generation: health equity through action on the social determinants of
    health*. World Health Organization. <https://iris.who.int/handle/10665/43943>

[^12]: World Health Organization and World Bank (2023). *Tracking universal
    health coverage: 2023 global monitoring report*.
    <https://www.who.int/publications/i/item/9789240080379>. How the index was
    first built: Hogan DR, Stevens GA, Hosseinpoor AR, Boerma T (2018),
    *Lancet Global Health*, 6(2), e152--e168.
    <https://doi.org/10.1016/S2214-109X(17)30472-2>
