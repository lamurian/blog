---
title: Nothing Is Free
description: >-
  The doctor wants the exercise programme for every patient, and the director
  asks whom to send home. A small invented budget shows what a choice really
  costs and what economics cannot settle. Then we look at how countries choose.
date: 2024-07-06T00:00:00.000Z
weight: 10
tags:
  - health-economics
  - r
aliases:
  - /lectures/health-econ/scarcity/
  - /lectures/health-econ/scarcity/slide/
params:
  kind: lecture
---


"Put everybody on the programme," says the doctor.

You have been at this heart clinic for a while. A senior doctor keeps asking
questions about one folder of patients, and now wants supervised exercise classes
for every one of them.

The director holds the budget, reads the plan to the end and asks one thing. "And
whom do I send home?" Every no from that office protects somebody who is not in
the room, and the plan did not mention them. Health economics starts there.

## It is good, so do it

The folder holds the records of real heart patients, collected in the
1980s.[^1] It has 303 rows, but one patient appears twice, so
302 people could join the classes.

Nobody knows yet whether the programme works. Let us be generous and
assume that it does. **We invented the budget that follows**, with its prices,
hours and health gains, so that you can check every step by hand. Money is in US
dollars of 2022.

We count health in **healthy years**, years of life lived in full health. A gain of 0.03 healthy years is worth about
11 such days for one patient. It is a rough ruler; [How Much Is a Better Year?](/lectures/health-economics/outcomes/) builds a better
one.

The clinic can direct US\$ 60,000 and 2,000 nurse hours a
year. Today that buys blood pressure checks and pills, help to stop smoking, and
visits to patients too frail to travel. Remember them.

{{% lectures/table %}}
<div class="table-scroll">

| Service today                      | US\$ a year | Nurse hours | Healthy years |
|:---------------------------------|-----------:|------------:|--------------:|
| Blood pressure care, 400 patients  |      24,000 |         800 |          12.0 |
| Help to stop smoking, 100 patients |       9,000 |         400 |           6.0 |
| Home visits, 60 patients           |      27,000 |         720 |           2.4 |
| All three                          |      60,000 |       1,920 |          20.4 |

</div>
<!--slot-->
Today, in the invented clinic: every dollar is spent.
{{% /lectures/table %}}

A place in the classes costs US\$ 200 and
5 nurse hours a year, and gains
0.03 healthy years.

{{% lectures/walkthrough id="1" %}}
Can the clinic put everybody on the programme?
<!--slot-->

1.  Price the classes for all 302 patients.

    302 × 200 =
    US\$ 60,400

2.  Compare with the budget of US\$ 60,000.

    short by US\$ 400

3.  So give the classes every dollar.

    60,000 / 200 =
    300 patients

4.  Add up the health they gain.

    300 × 0.03 =
    9 healthy years

{{% lectures/result %}}

No. Even with every dollar, 2
heart patients miss out, all the other services stop, and the clinic gives
9 healthy years instead of
20.4.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
need(4)
```

             cost         hours healthy_years 
         60400.00       1510.00          9.06 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The clinic would be busy with good work, and its patients would be less healthy.
"It helps" is a statement about the programme alone.

"Then find more money," says the doctor. Suppose the director did. Money is one
limit and nurse time another. All four services need 3,430 nurse hours, there are
2,000, and nurses are not hired by Monday.

This is **scarcity**: there is never enough money, time and people for all the good
they could do. A rich clinic has it too, with a longer list of good uses.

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

{{% lectures/then %}}
Can the clinic put everybody on the programme?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The price is what you give up

"Fine," says the director. "Show me what you would stop." We ask what each
service gives for the same money, here US\$ 1,000.

{{% lectures/table %}}
<div class="table-scroll">

| Service              | Healthy years per US\$ 1,000 |
|:---------------------|-----------------------------:|
| Help to stop smoking |                         0.67 |
| Blood pressure care  |                         0.50 |
| Exercise classes     |                         0.15 |
| Home visits          |                         0.09 |

</div>
<!--slot-->
Home visits give the least for the money. All invented.
{{% /lectures/table %}}

The home visits are the weakest, so try moving their money.

{{% lectures/walkthrough id="2" %}}
What do classes cost, if home visits pay for them?
<!--slot-->

1.  Stop the visits to 60 patients.

    60 × 450 = US\$ 27,000

2.  Buy classes with their money.

    27,000 / 200 = 135 patients

3.  Count what those patients gain.

    135 × 0.03 =
    4.05 healthy years

4.  Count what the patients at home lose.

    60 × 0.04 =
    2.4 healthy years

{{% lectures/result %}}

The classes cost 2.4 healthy years of home
visits. In total the clinic gains
1.65, and those who lose
are the frail.

{{% /lectures/result %}}
{{% lectures/code %}}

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
{{% /lectures/walkthrough %}}

Spend Saturday painting the fence, and the price is not only the paint. It is also
the day at the sea that you did not have. Those
2.4 healthy years are the **opportunity cost**
of the classes: what we lose by not using the same resources for the next best
thing.[^2] The US\$ 27,000 is only how the loss travels. Even a donated exercise bike has an opportunity cost,
because the nurse who watches the rider is not watching anybody else.

{{% lectures/takeaway %}}

Before you say yes to anything, ask: instead of what?

{{% /lectures/takeaway %}}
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

{{% lectures/then %}}
What do classes cost, if home visits pay for them?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Do it well, and do the right thing

A nurse has an idea: teach the classes in groups of eight instead of four.
Suppose, and again we invent it, that patients gain just as much.

A place then costs US\$ 160 and 3 nurse hours, not US\$
200 and 5. That gives four plans, all keeping
blood pressure care and help to stop smoking, and all within the money and the
hours.

{{% lectures/table %}}
<div class="table-scroll">

| Plan        | Patients visited at home | Patients in classes |
|:------------|-------------------------:|--------------------:|
| As today    |                       60 |                none |
| Groups of 4 |                        0 |       135, in fours |
| Groups of 8 |                        0 |      168, in eights |
| Shared      |                       30 |       84, in eights |

</div>
<!--slot-->
Four plans for one budget, all invented.
{{% /lectures/table %}}
<figure id="fig-choices">
<img src="figures/fig-choices-1.svg" alt="Two panels of horizontal bars on one scale. For all patients: as today 20.4 healthy years, groups of four 22.1, groups of eight 23.0, shared 21.7. For those who cannot travel: as today 2.4, groups of four and of eight 0, shared 1.2." loading="lazy">
<figcaption>Figure 1: Left: healthy years for all patients. Right: the part that goes to those who cannot travel. All invented.</figcaption>
</figure>

<a href="#fig-choices" class="quarto-xref">Figure 1</a> answers three questions. Think of a cook. Is food being wasted? Is
this the dish people needed? And who gets to eat?

**Are we doing the thing right?** Compare the group sizes. Groups of eight reach
168 patients instead of 135, and give
23.04 healthy years instead of 22.05. This is
**technical efficiency**: getting the most from what you use, with nothing wasted.
It holds only if the large group really does as much good, which a real clinic
would need to check.

**Are we doing the right thing?** Compare today with groups of four. Moving the
money from home visits to classes gives 22.05 healthy years against
20.4. This is **allocative efficiency**: dividing resources among
different uses so that together they give the most.[^3] A clinic can run
every service without waste and still run the wrong services.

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

## Who gets it?

Now look at the right side of <a href="#fig-choices" class="quarto-xref">Figure 1</a>. Groups of eight give the most health,
and none of it to the 60 patients who cannot travel. The shared
plan keeps half of the visits. It gives 21.72 healthy years, of which
1.2 go to the frail.

This third question is about **equity**, or fairness. Efficiency
counts how much health there is. Equity asks whose it is. Fairness has an
opportunity cost too.

{{% lectures/keynumber %}}
1.32
<!--slot-->

healthy years is what the shared plan gives up in total, compared with groups of
eight, so that patients who cannot travel keep 1.2.

{{% /lectures/keynumber %}}

Even "fair" has more than one meaning.

{{% lectures/deeper %}}
Four meanings of fair
<!--slot-->

Culyer and Wagstaff compared four: equal use of care, care according to need,
equal access, and equal health. They argued that in general these cannot all be
met at once.[^4]

{{% /lectures/deeper %}}

## What happens if, and what we ought to want

"So which plan is correct?" asks the doctor.

"I can tell you what each one does," says the director. "You are asking which one
we ought to want."

A **positive** statement says what is, or what will happen if we do something, and
evidence can show it wrong. A **normative** statement says what ought to be, and
rests on values.

<div class="table-scroll">

| The sentence                                              | Its kind  |
|:----------------------------------------------------------|:----------|
| Larger groups reach more patients for the same money      | positive  |
| Moving the home visit money to classes adds healthy years | positive  |
| The frailest patients should come first                   | normative |
| A healthy year counts the same, whoever gets it           | normative |

</div>

Positive does not mean true: the first two hold here only because we invented the
clinic that way. And the last one has already slipped past us. When we added
healthy years into one total, a frail patient's year weighed as much as anybody
else's. That was a value judgement, made with a plus sign.

{{% lectures/takeaway %}}

Economics does not say whom to send home. It says what follows from each answer.

{{% /lectures/takeaway %}}

## Care is not bread

A bakery needs nobody to decide which customers may have a loaf. Why does a clinic
need a director? In 1963 the economist Kenneth Arrow asked how medical care differs
from the market in a textbook.[^5]

- **You cannot plan to be ill.** The need, and the bill, come unpredictably.
- **Illness is costly by itself.** It can also take away your ability to earn.
- **You cannot try it first.** An operation is made as you receive it, so you must
  trust its maker.
- **The seller knows more than the buyer,** and both of them know it.
- **Sellers are not free to do as they like.** Doctors are expected to put the patient first,
  and not everybody may practise.

Much of this, Arrow argued, is a way of living with uncertainty about who will fall
ill and whether treatment will work, the subject of
[Paying for Bad Luck](/lectures/health-economics/insurance/).

{{% lectures/deeper %}}
Were medical resources ever free?
<!--slot-->

In the same paper Arrow quoted a writer who foresaw a day when medical ethics would
have to face economics. To expect that day, Arrow replied in a footnote, is to
overlook that medical resources are already scarce.

{{% /lectures/deeper %}}

## Countries choose too

A country has the clinic's problem with more zeros. The World Bank publishes what
each one spends on health for each person, and its life expectancy at birth: the
years a newborn would live, on average, if today's death rates stayed as they
are.[^6]

In 2023, Indonesia spent US\$ 132 on health for each
person, which was 2.7% of everything the country produced.
The middle country of the 191 in our file spent
6.3%. Households in Indonesia paid
31% of the health spending directly, out of pocket. What that does
to a family is the subject of [Who Pays?](/lectures/health-economics/equity/).

{{% lectures/deeper %}}
Indonesia among others, in two kinds of dollar
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Country       | US dollars | Int\$ (PPP) | Life, years |
|:--------------|-----------:|------------:|------------:|
| Indonesia     |        132 |         417 |        71.1 |
| Viet Nam      |        197 |         690 |        74.6 |
| Thailand      |        327 |       1,067 |        76.4 |
| Malaysia      |        450 |       1,441 |        76.7 |
| Japan         |      3,638 |       5,365 |        84.0 |
| United States |     13,473 |      13,473 |        78.4 |

</div>
<!--slot-->
Health spending per person in 2023.
{{% /lectures/table %}}

The market rate, Rp 15,237 for a US dollar in 2023, says what
Indonesian money is worth abroad. But many things, above all other people's time,
are cheaper in Indonesia than in the United States. The **international dollar**,
written Int\$ (PPP) for *purchasing power parity*, buys about the same amount of
things everywhere, so it is the better guide to how much care the money can get. In
2023 it was worth Rp 4,816.
[What Does It Cost?](/lectures/health-economics/costs/) shows how to use it.

A country chooses how to use its share as well. In 2014 Indonesia started a
national health insurance that aims to cover everybody.[^7]

{{% lectures/code %}}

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
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
spending <- read.csv("../../data/spending.csv")
latest <- subset(spending, year == 2023 & !is.na(life))
nrow(latest)
```

    [1] 191

{{% lectures/then %}}
Indonesia among others, in two kinds of dollar
{{% /lectures/then %}}
{{% /lectures/code %}}

## The curve that flattens

Do people live longer where more is spent? We draw each country once,
large or small.

<figure id="fig-linear">
<img src="figures/fig-linear-1.svg" alt="Scatter plot of 191 countries. Most are crowded at the left edge, below 1,000 dollars, where life expectancy rises steeply from about 55 to 75 years. Further right the dots are few and the rise is slow. The United States stands alone at the far right, near 13,500 dollars and 78 years. Indonesia is at the far left, near 71 years." loading="lazy">
<figcaption>Figure 2: Life expectancy at birth against health spending per person in US$ of 2023. One dot per country. The orange diamond is Indonesia.</figcaption>
</figure>

<a href="#fig-linear" class="quarto-xref">Figure 2</a> rises steeply and then bends over. We sort the
countries into five groups by spending and take the middle value, the **median**,
of each.

From the first group to the second, spending is US\$ 151 higher and
life expectancy 5.8 years longer. From the fourth to the fifth,
spending is US\$ 4,397 higher and life expectancy
4.9 years longer. At the top, each
extra dollar goes with far less.

{{% lectures/deeper %}}
The curve up close: five groups, another ruler, older work
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Group (US\$ a person) | Middle spending | Middle life, years |
|:----------------------|----------------:|-------------------:|
| Up to 100             |              54 |               65.8 |
| 100 to 300            |             205 |               71.6 |
| 300 to 1,000          |             515 |               74.0 |
| 1,000 to 3,000        |           1,662 |               78.1 |
| Over 3,000            |           6,059 |               83.0 |

</div>
<!--slot-->
At the top, far more dollars go with each extra year.
{{% /lectures/table %}}

The first figure is crowded at the left edge, so we change the ruler. On a
**logarithmic scale**, or log scale, equal steps mean equal *multiples* and not
equal amounts. The step from 50 to 100 dollars is as wide as the step from 5,000 to
10,000, because both double the money.

<figure id="fig-log">
<img src="figures/fig-log-1.svg" alt="Scatter plot with spending from about 20 to 13,500 dollars on a log scale. The countries now spread out in a rising band along a straight line. Countries with similar spending differ by ten years or more. Indonesia lies a little above the line near 71 years. Japan is above the line near 84 years and the United States well below it near 78 years." loading="lazy">
<figcaption>Figure 3: The same countries with spending on a log scale. The straight line is fitted to the dots. Indonesia is the orange diamond; Japan and the United States are named for comparison.</figcaption>
</figure>

On this ruler the cloud in <a href="#fig-log" class="quarto-xref">Figure 3</a> is roughly straight. That is the same
flattening seen another way: a doubling goes with about as many extra years near
the bottom as near the top, but a doubling at the top costs far more dollars.

Spending alone leaves much open. Among countries that spend between US\$ 100 and
300, life expectancy runs from 57 to 78 years. The
United States spends the most, US\$ 13,473 a person, and
46 countries that spend less have a longer life expectancy.

The shape is older than our data. Samuel Preston drew life expectancy against
national income, found that it rose steeply and then flattened, and showed that the
whole curve had moved upwards between the 1930s and the 1960s. By his rough
estimate, rising income accounted for only a small part of the years
gained.[^8]

Arrow had made a related point: health has many causes, and at low incomes food,
shelter and sanitation may matter much more than medical care.

The correlation above is computed on the doubling scale, between health spending
and gross domestic product (GDP, the value of all a country produces) per person.
On plain dollars it is 0.86.

{{% lectures/code %}}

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
  annotate("segment", x = c(1300, 9500, 900), y = c(86, 74.3, 61.5),
           xend = c(3300, 12800, 150), yend = c(84.2, 77.6, 70.4)) +
  annotate("text", x = c(1000, 1200, 9500), y = c(60, 86, 73),
           label = c("Indonesia", "Japan", "United States"),
           hjust = c(0, 1, 0.8)) +
  scale_x_log10(breaks = c(20, 100, 500, 2000, 10000),
    labels = \(x) format(x, big.mark = ",", trim = TRUE,
                         scientific = FALSE)) +
  labs(x = "Health spending per person (US$, 2023, log scale)",
       y = "Life expectancy (years)")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
indonesia <- latest[latest$code == "IDN", ]
ggplot(latest, aes(health_usd, life)) +
  geom_point(colour = "#0f7981", alpha = 0.6) +
  geom_point(data = indonesia, colour = "#8a4b00", shape = 18,
             size = 5) +
  annotate("segment", x = 1900, y = 61.5, xend = 350, yend = 70) +
  annotate("text", x = 1900, y = 59.5, hjust = 0.1,
           label = "Indonesia") +
  annotate("text", x = 13473, y = 74.5, hjust = 1,
           label = "United\nStates") +
  scale_x_continuous(labels = \(x) format(x, big.mark = ",")) +
  labs(x = "Health spending per person (US$, 2023)",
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

{{% lectures/then %}}
The curve up close: five groups, another ruler, older work
{{% /lectures/then %}}
{{% /lectures/code %}}

## Money does not come alone

"There you are," says the doctor. "Money buys years. Spend more."

The figure does not say that. It compares countries, and does not show what happens
when one country spends more. A family that earns more may see the doctor more often, and it also eats better and
lives in a drier house. So do countries: the big spenders are richer, with better
food, cleaner water and more schooling.

In our file, health spending and income per person move almost in step. Counted
in multiples, not dollars, their **correlation**, where 1 means perfectly in step, is
0.96,
so a picture like ours can hardly tell the two apart. The arrow may also point the
other way, since healthier people can work and earn more.

Nor do people live longest in the country that spends the most. None of this shows
that money is useless, only that a chart of countries cannot tell what the next
dollar buys. That needs a study of particular care against what would be done
instead. The rest of this course does that, with our exercise classes.

{{% lectures/code %}}

``` r
cor(log(latest$health_usd), log(latest$gdp_usd),
    use = "complete.obs")
```

    [1] 0.9602043

{{% /lectures/code %}}

## What we can tell the director

So if we offer the new programme to everybody, who goes without? Whoever would
have had the money and the nurse hours it takes: in our invented clinic, the
patients of the other services. Every yes is paid for by a no, and the plan with
the most health need not be the fairest. People in countries that spend more on
health tend to live longer, by less with each extra dollar. We cannot say:

- whether the exercise programme works, or what it costs or gains, because we
  assumed and invented those;
- whom to serve first, because that takes a value;
- that spending more would by itself make people live longer.

The doctor is not pleased. "So we cannot have everything."

"We never could," says the director. "Now we can choose on purpose."

Countries choose too. But what do patients do when care
has a price? That is the question of
[What a Price Does to a Patient](/lectures/health-economics/demand/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The file is
    [heart.csv](/lectures/data/heart.csv).

[^2]: Palmer, S., & Raftery, J. (1999). Economics notes: opportunity cost.
    *BMJ*, 318(7197), 1551--1552. <https://doi.org/10.1136/bmj.318.7197.1551>

[^3]: Palmer, S., & Torgerson, D. J. (1999). Economics notes: definitions
    of efficiency. *BMJ*, 318(7191), 1136. <https://doi.org/10.1136/bmj.318.7191.1136>.
    They also name a step in between, *productive* efficiency: choosing among
    different mixes of inputs.

[^4]: Culyer, A. J., & Wagstaff, A. (1993). Equity and equality in health and
    health care. *Journal of Health Economics*, 12(4), 431--457.
    <https://doi.org/10.1016/0167-6296(93)90004-X>

[^5]: Arrow, K. J. (1963). Uncertainty and the welfare economics of medical
    care. *The American Economic Review*, 53(5), 941--973. Reprinted in *Journal of
    Health Politics, Policy and Law* (2001), 26(5), 851--883.
    <https://doi.org/10.1215/03616878-26-5-851>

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
