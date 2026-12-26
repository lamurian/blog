---
title: Nothing Is Free
description: >-
  The doctor wants the exercise programme for every patient, and the director
  asks whom to send home. A small invented budget shows what a choice really
  costs and what economics cannot settle. Then we look at how countries choose.
date: 2026-12-26T00:00:00.000Z
weight: 10
tags:
  - health-economics
  - r
params:
  kind: lecture
---


"Put everybody on the programme," says the doctor.

You have been at this heart clinic for a while. A senior doctor keeps asking
questions about one folder of patients, and now has a plan for them: supervised
exercise classes, offered to every one.

The director holds the clinic's budget. The director reads the plan to the end and
asks one thing. "And whom do I send home?"

The doctor proposed to help people, and the director has nothing against that.
But every no from that office protects somebody who is not in the room, and the
plan did not mention them.

Health economics starts with that question. You can begin here, even if you have
never met the folder.

## It is good, so do it

First, the folder. It holds the records of real heart patients, collected in the
1980s.[^1]

There are 303 rows, but one patient appears twice. So
302 people could join the classes.

Nobody at the clinic knows yet whether the programme works. Let us be generous and
assume that it does. We also need a budget. **We invented the one that follows**,
with its prices, hours and health gains, so that you can check every step by hand.
None of it is real. The amounts are in US\$ of 2022.

We count health in **healthy years**: one healthy year is one year of life lived
in full health. It is a rough ruler for now, and
[How Much Is a Better Year?](/lectures/health-econ/outcomes/) builds a proper one.

Each year the clinic can direct US\$ 60,000 and
2,000 nurse hours as it likes. The first three rows are what it does now: checks and pills for blood
pressure, help to stop smoking, and visits to patients too frail to travel. The
`patients` column says how many could use each service. The last row is the
newcomer. Now we add up what a set of services needs and what it gives.

Today's three services use every dollar, US\$ 60,000, and
1,920 of the 2,000 hours. In return they give
20.4 healthy years. Now the doctor's plan.

Classes for everybody cost US\$ 60,400, which is **more than the
whole budget**. Even if the director closed every other service, the money would
not be enough. With all of it, 300 patients could
join, and they would gain
9 healthy years. Today the clinic
gives 20.4. It would be busy with good work, and its
patients would be less healthy.

The naive argument was short: the programme helps, so do it. "It helps" is a
statement about the programme alone. The decision is about everything else as
well.

"Then find more money," says the doctor. Suppose the director found exactly enough
to run all four services. There is still the clock. Together they need
3,430 nurse hours, and there are 2,000. Nurses are not
hired by Monday. Money is one limit and staff time is another, and the second can
stop you when the first does not.

This is **scarcity**: there are more good uses for our resources than there are
resources. A rich clinic has it too. Its list of good uses is just longer.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
c(rows = nrow(heart), patients = nrow(unique(heart)))
```

        rows patients 
         303      302 

``` r
# invented numbers, US$ of 2022
clinic <- data.frame(
  service = c("Blood pressure", "Stop smoking",
              "Home visits", "Exercise"),
  patients = c(400, 100, 60, nrow(unique(heart))),
  cost = c(60, 90, 450, 200),       # per patient, a year
  hours = c(2, 4, 12, 5),           # nurse hours per patient
  gain = c(0.03, 0.06, 0.04, 0.03)) # healthy years per patient
budget <- 60000                     # US$ a year
nurse_hours <- 2000                 # a year
clinic
```

             service patients cost hours gain
    1 Blood pressure      400   60     2 0.03
    2   Stop smoking      100   90     4 0.06
    3    Home visits       60  450    12 0.04
    4       Exercise      302  200     5 0.03

``` r
need <- function(rows)
  with(clinic[rows, ], c(cost = sum(patients * cost),
                         hours = sum(patients * hours),
                         healthy_years = sum(patients * gain)))
need(1:3)
```

             cost         hours healthy_years 
          60000.0        1920.0          20.4 

``` r
need(4)
```

             cost         hours healthy_years 
         60400.00       1510.00          9.06 

{{% /lectures/code %}}

## The price is what you give up

"Fine," says the director. "Show me what you would stop." A fair way to look is to
ask what each service gives for the same money, here US\$ 1,000.

Help to stop smoking gives the most, 0.67 healthy years
for each US\$ 1,000. Blood pressure care comes next with
0.50. The classes give
0.15, and the home visits
0.089.

The home visits are the weakest. Their money could pay for classes instead.

US\$ 27,000 buys classes for 135 patients, who would gain
4.05 healthy years. To pay for them, the clinic would give up
2.4.

Those 2.4 healthy years are the **opportunity
cost** of the classes: what we lose by not using the same resources for the next
best thing.[^2] The price of the classes is not really
US\$ 27,000. Money is only how the loss travels. The price is what the money
no longer does.

So never ask whether something is worth doing without asking "instead of what?".
And a free thing can still have a price. A
donated exercise bike costs the budget nothing, but the nurse who watches the rider
is not watching anybody else.

In 1963 the economist Kenneth Arrow quoted a writer who foresaw a day when medical
ethics would have to face economics. To expect that day, Arrow replied in a
footnote, is to overlook that medical resources are already scarce.[^3]

{{% lectures/code %}}

``` r
clinic$per_1000 <- round(1000 * clinic$gain / clinic$cost, 3)
clinic[order(-clinic$per_1000), c("service", "per_1000")]
```

             service per_1000
    2   Stop smoking    0.667
    1 Blood pressure    0.500
    4       Exercise    0.150
    3    Home visits    0.089

``` r
freed <- clinic$patients[3] * clinic$cost[3]
join <- floor(freed / clinic$cost[4])
c(money = freed, join_classes = join,
  gained = join * clinic$gain[4],
  given_up = clinic$patients[3] * clinic$gain[3])
```

           money join_classes       gained     given_up 
        27000.00       135.00         4.05         2.40 

{{% /lectures/code %}}

## One budget, three questions

Before the director decides, a nurse has an idea. Teach the classes in groups of
eight instead of four. Let us suppose, and again we invent it, that patients gain
just as much.

Each patient then costs US\$ 160 and 3 nurse hours, instead of
US\$ 200 and 5.

We now have four ways to spend the same budget. Blood pressure care and help to
stop smoking stay in all of them. They differ in the number of home visits, and of
patients in small or large classes.

All four fit. None costs more than US\$ 60,000 or takes more than
1,920 nurse hours. Here `years` counts the healthy years of
all patients, and `frail` the part that goes to those who cannot travel. A picture
puts the two side by side.

<figure id="fig-choices">
<img src="figures/fig-choices-1.svg" alt="Two panels of horizontal bars on one scale. For all patients: as today 20.4 healthy years, groups of four 22.1, groups of eight 23.0, shared 21.7. For those who cannot travel: as today 2.4, groups of four and of eight 0, shared 1.2." loading="lazy">
<figcaption>Figure 1: Four ways to spend one budget. Left: healthy years gained by all patients. Right: the part of them that goes to patients who cannot travel. All numbers are invented.</figcaption>
</figure>

<a href="#fig-choices" class="quarto-xref">Figure 1</a> answers three different questions, and it helps to keep them apart.

**Are we doing the thing right?** Compare the two group sizes. The purpose is the
same and so is the budget, but groups of eight reach 168 patients
instead of 135, and give 23.04 healthy years instead
of 22.05. This is **technical efficiency**: getting the most from
what you use, with nothing wasted. It is hard to argue against, if the large group
really does as much good. In a real clinic that would need checking.

**Are we doing the right thing?** Compare today with groups of four. The question
is no longer how to run a service but which services to buy. Moving the money from
home visits to classes gives 22.05 healthy years against
20.4. This is **allocative efficiency**: dividing resources among
different uses so that together they give the most.[^4] A clinic can run
every service without waste and still run the wrong services.

**Who gets it?** Now look at the right panel. Groups of eight give the most health,
and none of it to the 60 patients who cannot travel. The shared
plan keeps half of the visits. It gives 21.72 healthy years, of which
1.2 go to the frail.

This third question is about **equity**, which means what is fair. Efficiency counts
how much health there is. Equity asks whose it is. Fairness has an opportunity cost
of its own, and here we can name it. Sharing instead of groups of eight gives up
1.32 healthy years in total, to keep
1.2 for people who cannot come to a class.

Even "fair" needs a definition. Culyer and Wagstaff compared four: equal use of
care, care according to need, equal access, and equal health. They argued that in
general these cannot all be met at once.[^5]

{{% lectures/code %}}

``` r
big_cost <- 160 # US$ per patient in a group of eight, invented
big_hours <- 3  # nurse hours per patient, invented
```

``` r
choice <- data.frame(
  name = c("As today", "Groups of 4", "Groups of 8", "Shared"),
  home = c(60, 0, 0, 30),   # patients visited at home
  four = c(0, 135, 0, 0),   # in classes of four
  eight = c(0, 0, 168, 84)) # in classes of eight
base <- need(1:2) # blood pressure and smoking
choice <- within(choice, {
  cost <- base[["cost"]] + 450 * home + 200 * four +
    big_cost * eight
  hours <- base[["hours"]] + 12 * home + 5 * four +
    big_hours * eight
  frail <- 0.04 * home      # years for those who cannot travel
  years <- base[["healthy_years"]] + frail +
    0.03 * (four + eight)   # years for all patients
})
choice[c("name", "cost", "hours", "years", "frail")]
```

             name  cost hours years frail
    1    As today 60000  1920 20.40   2.4
    2 Groups of 4 60000  1875 22.05   0.0
    3 Groups of 8 59880  1704 23.04   0.0
    4      Shared 59940  1812 21.72   1.2

``` r
library(ggplot2)
who <- c("All patients", "Cannot travel")
bars <- data.frame(
  name = factor(choice$name, rev(choice$name)),
  years = c(choice$years, choice$frail),
  who = factor(rep(who, each = 4), who))
ggplot(bars, aes(years, name, fill = who)) +
  geom_col(width = 0.7, colour = NA) +
  geom_text(aes(label = sprintf("%.1f", years)), hjust = -0.2) +
  facet_wrap(~who) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(limits = c(0, 28)) +
  labs(x = "Healthy years gained", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## What happens if, and what we ought to want

"So which plan is correct?" asks the doctor.

"I can tell you what each one does," says the director. "You are asking which one we
ought to want."

These are two kinds of question. A **positive** statement says what is, or what
will happen if we do something. Evidence can show it wrong. A **normative**
statement says what ought to be. It rests on values.

<div class="table-scroll">

| The sentence                                              | Its kind  |
|:----------------------------------------------------------|:----------|
| Larger groups reach more patients for the same money      | positive  |
| Moving the home visit money to classes adds healthy years | positive  |
| The frailest patients should come first                   | normative |
| A healthy year counts the same, whoever gets it           | normative |

</div>

Positive does not mean true. The first two rows hold in our invented clinic because
we wrote it that way. In a real one they need data, and the data may say no.
Normative does not mean that anything goes. People can argue well or badly about
what is fair. But no spreadsheet ends the argument.

Look again at the last row. When we added healthy years into one total, we gave a
year for a frail patient the same weight as a year for anybody else. That was
already a value judgement, slipped in with a plus sign. Much of this course makes
the same one, and we should remember that it was a choice.

So economics does not say whom to send home. It says what follows from each answer.

## Care is not bread

Why does a clinic need a director at all? A bakery needs nobody to decide which
customers may have a loaf.

Arrow asked how medical care differs from the market in a textbook. In short:

- **You cannot plan to be ill.** The need for care comes irregularly and
  unpredictably, and so does the bill.
- **Illness is costly by itself.** It can take away the ability to earn, on top of
  what the care costs.
- **You cannot try it first.** An operation is made while you receive it, so you
  have to trust the person who makes it.
- **The seller knows more than the buyer.** The doctor knows far more about what a
  treatment is likely to do, and both of them know that.
- **Sellers are not free to do as they like.** Doctors are expected to put the
  patient first, and not everybody may practise.

Arrow's argument was that much of what is peculiar about medicine can be read as a
way of living with uncertainty: about who will fall ill, and about whether
treatment will work. [Paying for Bad Luck](/lectures/health-econ/insurance/) takes
this up in depth.

## Countries choose too

A country has the clinic's problem with more zeros. The World Bank publishes what
each one spends on health, per person, along with its life expectancy at
birth.[^6] We take the latest year in our file.

We have 191 countries for 2023. Each counts once, whether it
has a hundred thousand people or a billion. Here are Indonesia and a few others.

In 2023, Indonesia spent US\$ 132 on health for each
person, or Int\$ 417 (PPP), which was
2.7% of its gross domestic product (GDP), the value of
everything the country produced in the year. The middle country spent
6.3%. Households in Indonesia paid
31% of the health spending directly, out of pocket. What that does
to a family is the subject of [Who Pays?](/lectures/health-econ/equity/).

A country chooses how its share is used as well. In 2014 Indonesia started a
national health insurance that aims to cover everybody.[^7]

Why two amounts for one thing? The market rate, Rp 15,237 for a US
dollar in 2023, says what Indonesian money is worth abroad, but many things,
above all other people's time, are cheaper in Indonesia than in the United States.
The international dollar uses **purchasing power parity** (PPP), here Rp
4,816 in 2023, the rate at which money buys about the same
amount of things in both countries, so it is the better guide to how much care the
spending can get. [What Does It Cost?](/lectures/health-econ/costs/) shows how to
use it.

{{% lectures/code %}}

``` r
spending <- read.csv("../../data/spending.csv")
latest <- subset(spending, year == 2023 & !is.na(life))
nrow(latest)
```

    [1] 191

``` r
some <- c("IDN", "VNM", "THA", "MYS", "JPN", "USA")
side <- latest[match(some, latest$code), c("country",
  "health_usd", "health_ppp", "health_gdp", "life")]
side$health_usd <- round(side$health_usd)
side$health_ppp <- round(side$health_ppp)
side$health_gdp <- round(side$health_gdp, 1)
side$life <- round(side$life, 1)
names(side) <- c("country", "US$", "Int$ (PPP)", "% GDP", "life")
print(side, row.names = FALSE)
```

           country   US$ Int$ (PPP) % GDP life
         Indonesia   132        417   2.7 71.1
          Viet Nam   197        690   4.6 74.6
          Thailand   327       1067   4.5 76.4
          Malaysia   450       1441   4.0 76.7
             Japan  3638       5365  10.7 84.0
     United States 13473      13473  16.7 78.4

{{% /lectures/code %}}

## The curve that flattens

Do people live longer where more is spent? We draw every country.

<figure id="fig-linear">
<img src="figures/fig-linear-1.svg" alt="Scatter plot of 191 countries. Most are crowded at the left edge, below 1,000 dollars, where life expectancy rises steeply from about 55 to 75 years. Further right the dots are few and the rise is slow. The United States stands alone at the far right, near 13,500 dollars and 78 years. Indonesia is at the far left, near 71 years." loading="lazy">
<figcaption>Figure 2: Life expectancy at birth against health spending per person in US$ of 2023. One dot per country. The orange diamond is Indonesia.</figcaption>
</figure>

<a href="#fig-linear" class="quarto-xref">Figure 2</a> rises steeply and then bends over. It is also hard to read: most
countries are squeezed against the left edge, to make room for a few that spend a
great deal.

So we change the ruler. On a **logarithmic scale**, or log scale, equal steps mean
equal *multiples* and not equal amounts. The step from 50 to 100 dollars is as wide
as the step from 5,000 to 10,000, because both double the money.

<figure id="fig-log">
<img src="figures/fig-log-1.svg" alt="Scatter plot with spending from about 20 to 13,500 dollars on a log scale. The countries now spread out in a rising band along a straight line. Countries with similar spending differ by ten years or more. Indonesia lies a little above the line near 71 years. Japan is above the line near 84 years and the United States well below it near 78 years." loading="lazy">
<figcaption>Figure 3: The same countries with spending on a log scale. The straight line is fitted to the dots. Indonesia is the orange diamond; Japan and the United States are named for comparison.</figcaption>
</figure>

On this ruler the cloud in <a href="#fig-log" class="quarto-xref">Figure 3</a> is roughly straight. That is the same flattening
seen another way: a doubling goes with about as many extra years near the bottom as
near the top, but a doubling at the top costs far more dollars. To see it in
numbers, we group the countries by what they spend and take the middle of each
group.

From the first group to the second, the middle country spends
US\$ 151 more and lives 5.8 years longer. From the
fourth to the fifth, it spends US\$ 4,397 more for
4.9 years. At the top, each extra dollar goes with far less.

{{% lectures/code %}}

``` r
indonesia <- latest[latest$code == "IDN", ]
ggplot(latest, aes(health_usd, life)) +
  geom_point(colour = "#0f7981", alpha = 0.6) +
  geom_point(data = indonesia, colour = "#8a4b00", shape = 18,
             size = 5) +
  scale_x_continuous(labels = \(x) format(x, big.mark = ",")) +
  labs(x = "Health spending per person (US$, 2023)",
       y = "Life expectancy (years)")
```

``` r
named <- latest[latest$code %in% c("IDN", "JPN", "USA"), ]
ggplot(latest, aes(health_usd, life)) +
  geom_point(colour = "#0f7981", alpha = 0.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#161c26", linewidth = 0.7) +
  geom_point(data = indonesia, colour = "#8a4b00", shape = 18,
             size = 5) +
  geom_point(data = named[named$code != "IDN", ], shape = 1,
             size = 4.5, stroke = 1, colour = "#161c26") +
  annotate("segment", x = c(1300, 9500), y = c(86, 74.3),
           xend = c(3300, 12800), yend = c(84.2, 77.6)) +
  annotate("text", x = c(160, 1200, 9500), y = c(69.6, 86, 73),
           label = c("Indonesia", "Japan", "United States"),
           hjust = c(0, 1, 0.8), size = 4) +
  scale_x_log10(breaks = c(20, 100, 500, 2000, 10000),
    labels = \(x) format(x, big.mark = ",", trim = TRUE,
                         scientific = FALSE)) +
  labs(x = "Health spending per person (US$, 2023, log scale)",
       y = "Life expectancy (years)")
```

``` r
latest$band <- cut(latest$health_usd,
  c(0, 100, 300, 1000, 3000, Inf),
  c("to 100", "to 300", "to 1,000", "to 3,000", "over 3,000"))
middle <- aggregate(cbind(health_usd, life) ~ band,
                    data = latest, FUN = median)
middle$health_usd <- round(middle$health_usd)
middle$life <- round(middle$life, 1)
middle
```

            band health_usd life
    1     to 100         54 65.8
    2     to 300        205 71.6
    3   to 1,000        515 74.0
    4   to 3,000       1662 78.1
    5 over 3,000       6059 83.0

{{% /lectures/code %}}

## Money does not come alone

"There you are," says the doctor. "Money buys years. Spend more."

The figure does not say that. It compares different countries. It does not show what
happens to one country when it spends more. Countries that spend more on health are
richer in general, and riches bring much else with them: better food, cleaner water,
more years at school. In our file, spending and GDP per person move almost as one.

A correlation of
0.96
leaves this picture almost no way to tell spending on health apart from income. The
arrow may also point the other way, since healthier people can work and earn more.

The shape is older than our data. Samuel Preston drew life expectancy against
national income, found that it rose steeply and then flattened, and showed that the
whole curve had moved upwards between the 1930s and the 1960s. By his rough estimate, rising income
accounted for only a small part of the years gained.[^8] Arrow had made a
related point: health has many causes, and at low incomes food, shelter and
sanitation may matter much more than medical care.

Our own figure hints at it too. Among countries that spend between US\$ 100 and 300,
life expectancy runs from 57 to 78 years. The United
States spends the most, US\$ 13,473, and 46 countries that
spend less have a longer life expectancy. None of this shows that money is useless.
It shows that a chart of countries cannot tell us what the next dollar will buy.

For that we have to study particular care for particular people, against what would
be done instead. The rest of this course does that, with our exercise classes.

{{% lectures/code %}}

``` r
cor(log(latest$health_usd), log(latest$gdp_usd),
    use = "complete.obs")
```

    [1] 0.9602043

{{% /lectures/code %}}

## What we can tell the director

We can say:

- Every yes is paid for by a no. The price of a choice is what its resources would
  otherwise have done.
- In the invented clinic, classes for everybody do not fit. Larger groups waste
  less, and moving money from home visits adds health but takes it from the frail.
- People tend to live longer in countries that spend more on health, and each extra
  dollar goes with less as spending rises.

We cannot say:

- Whether the exercise programme works. We assumed it.
- What it costs or what it gains. We invented both.
- Whom the clinic ought to serve first. That takes a value, not a calculation.
- That spending more would by itself make people live longer.

The doctor is not pleased. "So we cannot have everything."

"We never could," says the director. "Now we can choose on purpose."

Then the director goes back to the table of countries and stops at the money that
households pay themselves. Countries
choose too. But what do patients do when care has a price? That is the question of
[What a Price Does to a Patient](/lectures/health-econ/demand/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The file is
    [heart.csv](/lectures/data/heart.csv).

[^2]: Palmer, S., & Raftery, J. (1999). Economics notes: opportunity cost.
    *BMJ*, 318(7197), 1551--1552. <https://doi.org/10.1136/bmj.318.7197.1551>

[^3]: Arrow, K. J. (1963). Uncertainty and the welfare economics of medical
    care. *The American Economic Review*, 53(5), 941--973. Reprinted in *Journal of
    Health Politics, Policy and Law* (2001), 26(5), 851--883.
    <https://doi.org/10.1215/03616878-26-5-851>

[^4]: Palmer, S., & Torgerson, D. J. (1999). Economics notes: definitions
    of efficiency. *BMJ*, 318(7191), 1136. <https://doi.org/10.1136/bmj.318.7191.1136>.
    They also name a step in between, *productive* efficiency: choosing among
    different mixes of inputs.

[^5]: Culyer, A. J., & Wagstaff, A. (1993). Equity and equality in health and
    health care. *Journal of Health Economics*, 12(4), 431--457.
    <https://doi.org/10.1016/0167-6296(93)90004-X>

[^6]: World Bank. *World Development Indicators*.
    <https://data.worldbank.org>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). Our extract is
    [spending.csv](/lectures/data/spending.csv).

[^7]: Agustina, R., Dartanto, T., Sitompul, R., and others (2019). Universal
    health coverage in Indonesia: concept, progress, and challenges. *The Lancet*,
    393(10166), 75--102. <https://doi.org/10.1016/S0140-6736(18)31647-7>

[^8]: Preston, S. H. (1975). The changing relation between mortality and level
    of economic development. *Population Studies*, 29(2), 231--248.
    <https://doi.org/10.1080/00324728.1975.10410201>. Reprinted in the
    *International Journal of Epidemiology* (2007), 36(3), 484--490.
    <https://doi.org/10.1093/ije/dym075>
