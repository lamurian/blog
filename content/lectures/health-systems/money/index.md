---
title: Follow the Money
description: >-
  The budget is signed in January and the cotton wool arrives in November. We
  follow the money through three desks, share it among ten invented districts by
  beds, by heads and by need, and see what paying late and paying blindly cost.
date: 2024-06-01T00:00:00.000Z
weight: 50
tags:
  - health-policy
  - r
math: true
aliases:
  - /lectures/health-system/money/
  - /lectures/health-system/money/slide/
params:
  kind: lecture
---


The budget was signed in January. In November a van stops at a health centre at
the far end of the province and unloads the cotton wool. The nurse signs for it
and asks the driver, "For which year?"

The question reaches the adviser, who is still preparing a reply to the
ministry's offer of US\$ 60,000 a year for one thing against high blood pressure.
You are doing the analysis
([Nobody Runs It](/lectures/health-systems/whole/) tells how it began). Whatever
that money buys will travel the same road as the cotton wool, so you set out to
learn where a health budget goes before it reaches a patient.

The province around our district has 120 places of care in
10 districts. Its places, staff and distances
are **simulated**. Its budgets, beds and the people of each district are
**invented**, except that district 1 keeps its simulated population.

{{% lectures/code %}}

``` r
places <- read.csv("../../digital-health/files/facilities.csv")
spending <- read.csv("../../data/spending.csv")     # real
villages <- read.csv("../../data/villages.csv")     # simulated
```

{{% /lectures/code %}}

## The money passes three desks

The adviser draws it as a river on the back of an agenda. At the top the
money is collected. People pay taxes, and workers and employers pay insurance
contributions. Some people buy private insurance, and donors may help. Some money
never joins the rest, because a patient pays it at the counter, **out of
pocket**.

For a real country, take Indonesia in 2022. Health spending from all sources was
US\$ 127 a person, in US dollars of 2022 at that year's exchange
rate. Households paid 33% of it themselves, out of
pocket.[^1] What such a payment does to a family is the subject of
[Who Pays?](/lectures/health-economics/equity/).

In the middle of the river the money is held together before anybody falls ill, so
that it can be spent on whoever does. At the bottom somebody pays the clinics and
hospitals. The three steps have names: **revenue raising**, **pooling** and
**purchasing**. Together they are **health financing**, as the World Health
Report of 2000, from the World Health Organization (WHO), set it out.[^2]

<figure id="fig-flow">
<img src="figures/fig-flow-1.svg" alt="A flow from top to bottom. Taxes and insurance contributions flow into one box, the pool. From the pool money flows to the purchaser, who pays clinics and hospitals, and on to care for a patient. A third source, paid at the counter, has one long arrow straight down to the patient's care and passes neither the pool nor the purchaser." loading="lazy">
<figcaption>Figure 1: Money is raised, pooled and used to buy care. What is paid at the counter is never pooled.</figcaption>
</figure>

At every step of <a href="#fig-flow" class="quarto-xref">Figure 1</a> somebody decides. A parliament or a ministry sets taxes
and contributions. Somebody drew the borders of each pool. Somebody chooses what
to buy, and somebody in a finance office chooses when the money leaves. Few of
them ever meet the patient.

{{% lectures/code %}}

``` r
library(ggplot2)
boxes <- data.frame(
  xmin = c(0, 3.45, 6.9, 0, 0, 0),
  xmax = c(3.25, 6.7, 10, 6.7, 6.7, 10),
  y = c(8, 8, 8, 5.4, 2.8, 0.4),
  text = c("Taxes", "Insurance\ncontributions", "Paid at the\ncounter",
           "money held for many", "paying clinics and hospitals",
           "Care for a patient"),
  shift = c(0, 0, 0, -0.28, -0.28, 0))
arrows <- data.frame(
  x = c(1.62, 5.07, 3.35, 3.35, 8.45),
  y = c(7.3, 7.3, 4.65, 2.05, 7.3),
  yend = c(6.2, 6.2, 3.6, 1.15, 1.15))
heads <- data.frame(
  x = c(0, 3.35, 3.35), y = c(9.1, 5.7, 3.1), across = c(0, 0.5, 0.5),
  text = c("Raise: who pays?", "Pool: shared by whom?",
           "Buy: what, from whom?"))
ggplot(boxes) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - 0.7,
                ymax = y + 0.7), fill = "#e4f0f1",
            colour = "#0f7981") +
  geom_rect(data = boxes[3, ], aes(xmin = xmin, xmax = xmax,
            ymin = y - 0.7, ymax = y + 0.7), fill = "#f6ece0",
            colour = "#8a4b00", linetype = "dashed") +
  geom_text(aes((xmin + xmax) / 2, y + shift, label = text),
            lineheight = 0.95) +
  geom_segment(data = arrows, aes(x, y, xend = x, yend = yend),
    colour = "#484d54", linewidth = 0.8,
    arrow = arrow(length = unit(0.22, "cm"), type = "closed")) +
  geom_text(data = heads, aes(x, y, label = text,
            hjust = across), fontface = "bold") +
  coord_cartesian(xlim = c(0, 10), ylim = c(-0.4, 9.4),
                  expand = FALSE) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank(),
        plot.margin = margin(6, 6, 6, 6))
```

{{% /lectures/code %}}

## Ten pots or one

The director likes things simple. "Ten districts, ten pots. Each looks after its
own."

We try the idea on one costly kind of care, an invented long stay in hospital that
1 person in 1,000 needs in a year, at US\$ 5,000 a time. Each pot holds what its
district expects to need, and a tenth more for bad luck.

District 1 has 29 thousand people, so it expects
29 stays and holds money for 31. The chance that
more arrive, and the pot is empty before the year ends, is 31%. Put all
370 thousand people into one pot, with the same tenth to
spare, and the chance is 3%.

{{% lectures/keynumber %}}
95%
<!--slot-->

is the chance that at least one of the ten small pots runs dry in a year. One large
pot with the same money runs dry with a chance of 3%.

{{% /lectures/keynumber %}}

Both plans cover the same people against the same illness with the same money.
What differs is the walls between the pots.

<figure id="fig-pots">
<img src="figures/fig-pots-1.svg" alt="Horizontal bars of the chance that a pot runs out in a year. The ten district pots have chances between about a fifth and a third. One pot for the whole province has a chance of only a few in a hundred." loading="lazy">
<figcaption>Figure 2: Every small pot is far more likely to run dry than the one large pot. Invented illness and people.</figcaption>
</figure>

Money split into pools that cannot help each other is called
**fragmentation**.[^3] To be as safe as the large pot in <a href="#fig-pots" class="quarto-xref">Figure 2</a>,
district 1 alone would need 38% to spare instead of a tenth, and that
money would buy nothing else. Why large groups swing less is told in
[Paying for Bad Luck](/lectures/health-economics/insurance/).

Walls also stop money moving. A pool of well paid workers beside a pool of poor
farmers cannot share with it, unless a rule says so. Merging pools, or moving money
between them, is a political act, since somebody's pot gets smaller.

{{% lectures/deeper %}}
What the sum assumes
<!--slot-->

We counted the chance of more stays than the pot can pay, with each person falling
ill on their own, by the binomial distribution. An epidemic breaks that: many fall
ill together, and even a large pool can run dry. Then a reserve, or a promise from
the ministry to step in, has to carry what size cannot.

Real pools also differ in who is in them, which we left out: here every person has
the same chance.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# people, people aged 60 or over, poor people (thousands), beds
district <- data.frame(
  district = 1:10,
  people = c(29, 40, 38, 42, 34, 30, 36, 34, 31, 56),
  old  = c(3, 4, 4, 4, 3, 3, 4, 4, 4, 6),
  poor = c(4, 6, 8, 10, 9, 10, 13, 14, 14, 30),
  beds = c(70, 90, 100, 140, 60, 50, 50, 35, 45, 70))
# district 1 is the simulated district of the other courses
district$people[1] <- round(sum(villages$people) / 1000)
```

``` r
p <- 1 / 1000   # chance that a person needs the stay, invented
cost <- 5000    # US$ a stay, invented
runs_out <- function(people, spare = 0.1) {
  can_pay <- floor(people * p * (1 + spare)) # stays in the pot
  1 - pbinom(can_pay, people, p)             # chance of more
}
own <- runs_out(1000 * district$people)
one <- runs_out(1000 * sum(district$people))
round(c(highest = max(own), lowest = min(own), one_pot = one,
        some_district = 1 - prod(1 - own)), 2)
```

          highest        lowest       one_pot some_district 
             0.31          0.23          0.03          0.95 

``` r
pots <- data.frame(
  name = factor(c(paste("District", 1:10), "One pot"),
                rev(c(paste("District", 1:10), "One pot"))),
  chance = 100 * c(own, one),
  kind = rep(c("small", "large"), c(10, 1)))
ggplot(pots, aes(chance, name, fill = kind)) +
  geom_col(width = 0.7, colour = NA) +
  geom_text(aes(label = sprintf("%.0f%%", chance)), hjust = -0.2) +
  scale_fill_manual(values = c(large = "#8a4b00",
                               small = "#0f7981")) +
  scale_x_continuous(limits = c(0, 40)) +
  labs(x = "Chance of running dry (%)", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## The money follows the beds

One pot, then. How much of it goes to each district? Suppose the province has US\$
11.1 million a year to share. Last year, and for as long as anybody can remember,
it was shared by the number of **beds**.

Beds cost money to run, so this sounds fair. District 4, with
140 beds for 42 thousand people, gets US\$
52 a person. District 10, far from the capital, with
70 beds for 56 thousand, gets US\$
20.

The beds are where earlier money put them. Paying by beds sends new money after
old, and a district with few beds cannot earn more. A WHO working paper notes that
budgets often follow inputs such as beds and staff, which "reinforce historical patterns favoring large hospitals in wealthier
urban areas".[^4]

"Then share by **heads**," says the director. "Everybody gets US\$
30." That is better, but the health
officer has been to district 10, where more people are poor and reaching them
costs more. A district with greater need would get no more for each person than
the others.

{{% lectures/code %}}

``` r
budget <- 11.1e6   # US$ a year, invented
by_beds <- budget * district$beds / sum(district$beds)
by_heads <- budget * district$people / sum(district$people)
a_head <- by_beds / (1000 * district$people)
```

{{% /lectures/code %}}

## A formula with its weights on the table

So we count need. Each person counts as one **point**. Some count for more.

{{% lectures/table %}}
<div class="table-scroll">

| Person                             | Extra points |
|:-----------------------------------|-------------:|
| aged 60 or over                    |            1 |
| poor                               |         half |
| in a district far from the capital |    a quarter |

</div>
<!--slot-->
**Our choice** of weights. "Far" means its places lie more than 60 km out, on average.
{{% /lectures/table %}}

The budget is shared by points. This is a **needs-based formula**. Try it on three
districts, by hand.

{{% lectures/walkthrough id="1" %}}
Share US\$ 3.52 million among three districts, twice
<!--slot-->

1.  **By beds.** The districts have 70, 140 and
    70 beds, 280 in all. So district 1 gets a quarter, district 4 a half,
    district 10 a quarter.

    US\$ 0.88, 1.76 and
    0.88 million

2.  **Count points**, in thousands: people, plus those aged 60 or over, plus half
    the poor. District 10 is far, so add a quarter of its people.

    District 1: 29 + 3 + 2
    = 34

    District 4: 42 + 4 + 5
    = 51

    District 10: 56 + 6 + 15 + 14 = 91

3.  Find what one point is worth.

    US\$ 3,520,000 / 176,000 points =
    US\$ 20

4.  **By need.** Multiply each district's points by that.

    US\$ 0.68, 1.02 and
    1.82 million

{{% lectures/result %}}

The total is the same. District 10 rises from US\$ 0.88 to
1.82 million, and district 4 falls from
1.76 to 1.02 million.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{points} = \text{people}$$
$$+\ w_1 \times \text{aged 60 or over}$$
$$+\ w_2 \times \text{poor}$$
$$+\ w_3 \times \text{people, if far}$$

Our weights: <span class="lc-nowrap">\(w_1 = 1\),</span> <span class="lc-nowrap">\(w_2 = 0.5\),</span> <span class="lc-nowrap">\(w_3 = 0.25\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
three <- district[c(1, 4, 10), ]
money <- 3.52e6
beds_rule <- money * three$beds / sum(three$beds)
pt <- points(three)          # thousands of points
need_rule <- money * pt / sum(pt)
data.frame(district = three$district, points = pt,
           beds_rule, need_rule)
```

      district points beds_rule need_rule
    1        1     34    880000    680000
    2        4     51   1760000   1020000
    3       10     91    880000   1820000

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Now change a weight in your head. Let a poor person count one extra point instead
of half. District 10, with 30 thousand poor, gains
15 thousand points, more than the other two together. Its share
of the three rises from 52% to
54%.

Here are all ten districts under the three rules.

<figure id="fig-shares">
<img src="figures/fig-shares-1.svg" alt="Dot chart of each district's share of one budget under three rules: by beds, by people and by need. By beds, district 4 gets about 20 percent and district 8 about 5. By need both get about 10 percent. District 10 gets about 10 percent by beds, 15 by people and 18 by need. Districts 7 to 10 get the most under need; districts 1 to 6 get less by need than by people." loading="lazy">
<figcaption>Figure 3: The far districts, 7 to 10, do better by need than by either other rule. Invented people and beds, simulated distances, our weights.</figcaption>
</figure>

In <a href="#fig-shares" class="quarto-xref">Figure 3</a>, moving from beds to need takes district 8 from
5% to 11% of the money, and
district 4 from 20% to
10%.

Because a formula produced these shares, it is tempting to call them objective.
Each weight is a judgement about who should count for more, and ours could be
wrong. A review found formulas using age, sex, poverty, death rates, place of
residence and more, and advised that the choice be simple, open and in keeping
with the society's moral norms.[^5] England has long shared health money by
formula.[^6] People will still argue, but about weights that everybody can
read.

{{% lectures/takeaway %}}

Moving from beds to our needs-based formula takes district 10 from
10% of the budget to 18%, and
the weights behind that figure are our own choice.

{{% /lectures/takeaway %}}

A formula should not measure need by last year's visits, because a far district
may visit less for the very reason that it is far. It should also move money in
steps, with a limit on what any district loses in a year. A district that lost
almost half overnight would struggle to run its hospital, and one that doubled
might have nobody to spend the money.

{{% lectures/deeper %}}
All ten districts, and other weights
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| District | People (thousands) | Beds | By need (US\$ million) |
|:---------|-------------------:|-----:|-----------------------:|
| 1        |                 29 |   70 |                   0.74 |
| 2        |                 40 |   90 |                   1.03 |
| 3        |                 38 |  100 |                   1.01 |
| 4        |                 42 |  140 |                   1.12 |
| 5        |                 34 |   60 |                   0.91 |
| 6        |                 30 |   50 |                   0.83 |
| 7        |                 36 |   50 |                   1.21 |
| 8        |                 34 |   35 |                   1.17 |
| 9        |                 31 |   45 |                   1.09 |
| 10       |                 56 |   70 |                   1.99 |

</div>
<!--slot-->
Invented people and beds, our weights.
{{% /lectures/table %}}
{{% lectures/table %}}
<div class="table-scroll">

| Weights                     | District 4 (%) | District 10 (%) |
|:----------------------------|---------------:|----------------:|
| Ours                        |           10.1 |            17.9 |
| No extra for distance       |           10.9 |            16.5 |
| A poor person counts double |            9.9 |            18.7 |
| Heads only                  |           11.4 |            15.1 |

</div>
<!--slot-->
Each set of weights is another answer.
{{% /lectures/table %}}
{{% lectures/code %}}

``` r
ten <- function(old, poor, far) {
  x <- points(district, c(old = old, poor = poor, far = far))
  round(100 * x[c(4, 10)] / sum(x), 1) # districts 4 and 10
}
others <- rbind(ours = ten(1, 0.5, 0.25), no_far = ten(1, 0.5, 0),
                poor_twice = ten(1, 1, 0.25), heads = ten(0, 0, 0))
colnames(others) <- c("district4", "district10")
others
```

               district4 district10
    ours            10.1       17.9
    no_far          10.9       16.5
    poor_twice       9.9       18.7
    heads           11.4       15.1

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
district$km <- as.vector(tapply(places$km, places$district, mean))
district$far <- district$km > 60      # from the simulated places
weight <- c(old = 1, poor = 0.5, far = 0.25)   # our choice
points <- function(d, w = weight)
  d$people + w[["old"]] * d$old + w[["poor"]] * d$poor +
    w[["far"]] * d$far * d$people
```

{{% lectures/then %}}
Share US\$ 3.52 million among three districts, twice
{{% /lectures/then %}}

``` r
rules <- c("By beds", "By people", "By need")
shares <- data.frame(
  district = factor(rep(1:10, 3), 10:1),
  rule = factor(rep(rules, each = 10), rules),
  share = c(share(by_beds), share(by_heads), share(need)))
ggplot(shares, aes(share, district)) +
  geom_line(aes(group = district), colour = "#dadbdb",
            linewidth = 2.5) +
  geom_point(aes(colour = rule, shape = rule), size = 3.4,
             stroke = 1.3) +
  scale_colour_manual(values = c("#8a4b00", "#161c26",
                                 "#0f7981")) +
  scale_shape_manual(values = c(17, 1, 16)) +
  scale_x_continuous(limits = c(0, 21)) +
  labs(x = "Share of the budget (%)", y = "District",
       colour = NULL, shape = NULL)
```

{{% lectures/then %}}
All ten districts, and other weights
{{% /lectures/then %}}
{{% /lectures/code %}}

## Money in November

Back to the cotton wool. Say the health centre has US\$ 1,200 a year for dressings,
invented, and uses US\$ 100 a month. The money comes on 1 November. Two months are
left, worth US\$ 200. The other US\$ 1,000 cannot buy back ten months in which the
patients brought their own, or went without.

A World Bank report says that if most funds arrive late in the year, "daily
operational costs in earlier months cannot be met".[^7] Money released in
the last months also leaves little time to spend it. In some systems what is left
goes back to the treasury, which can give the wrong impression that health did not
need it. Where nothing may be carried over, it can also be spent in a rush.

Somebody decides when money is released, just as somebody decides how much. A good
budget therefore names dates as well as sums, and lets a centre keep a small stock
or carry money over the new year.

## Paying the bill, or buying something

"I pay," says the director, "and every bill that comes is paid."

The report of 2000 calls this **passive purchasing**, which it describes as
"following a predetermined budget or simply paying bills when presented".
**Strategic purchasing** is a continuing search for better results by deciding
what to buy, how, and from whom. A passive buyer does the household shopping with
last year's list. A strategic one first asks what the household needs, then
compares shops and checks what came home.

In our simulated province the 10 hospitals hold
47% of the staff and see
33% of the visits. A hospital visit differs from a
health centre visit, so this gap finds no fault with anybody. But a buyer who only
pays the bills pays for whatever staff are there and never asks what it wanted to
buy. For high blood pressure it might want regular checks and medicines near home,
agree on them with health centres, and count who was reached. Paying by the head
or by the service pushes a clinic in different directions, as
[Paying for Bad Luck](/lectures/health-economics/insurance/) explains.

Some money arrives with a name on it, such as a tax on tobacco promised to health.
This is an **earmark**. It can protect a purpose, but the same WHO working paper
warns that it makes budgets stiff, and that the finance office may simply give
health less from elsewhere.

It is hard to find in practice. A review of ten European countries found little
evidence that purchasing was strategic in any of the usual senses.[^8] It
needs a buyer with the right to choose and figures on what was delivered, and in a
far district there may be only one seller.

{{% lectures/code %}}

``` r
hospital <- places$kind == "hospital"
of_hospitals <- c(
  places = sum(hospital),
  staff = sum(places$staff[hospital]) / sum(places$staff),
  visits = sum(places$visits[hospital]) / sum(places$visits))
round(of_hospitals, 2)
```

    places  staff visits 
     10.00   0.47   0.33 

{{% /lectures/code %}}

## What to ask for upstairs

The nurse's question has shown the adviser what could happen to the US\$ 60,000.
Signing a sum does not bring it to a patient. It has to be raised,
pooled and spent, and somebody decides at each of those desks. Ten small pots would
protect the people of this province less than one large one, and a budget shared
by beds would keep following the beds.

We cannot say that our weights are right, that district 8 could spend twice the
money well, or that anybody would be healthier. The note for upstairs says only
what we can stand behind. Any formula should print its weights beside its shares,
because they are somebody's choice about who counts for more. And every sum in the
budget should carry a release date, which a minister can ask for without asking
for any more money.

[^1]: World Bank. *World Development Indicators*.
    <https://data.worldbank.org>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). Our extract is
    [spending.csv](/lectures/data/spending.csv): current health expenditure per
    person and out-of-pocket share, Indonesia, 2022.

[^2]: World Health Organization (2000). *The World Health Report 2000. Health
    Systems: Improving Performance*, chapter 5, pp. 95--97.
    <https://iris.who.int/handle/10665/42281>

[^3]: Mathauer, I., Vinyals Torres, L., Kutzin, J., Jakab, M., & Hanson, K.
    (2020). Pooling financial resources for universal health coverage: options for
    reform. *Bulletin of the World Health Organization*, 98(2), 132--139.
    <https://doi.org/10.2471/BLT.19.234153>

[^4]: Cashin, C., Bloom, D., Sparkes, S., Barroy, H., Kutzin, J., &
    O'Dougherty, S. (2017). *Aligning Public Financial Management and Health
    Financing*. World Health Organization, Health Financing Working Paper 17.4.
    <https://iris.who.int/handle/10665/254680>

[^5]: Radinmanesh, M., Ebadifard Azar, F., Aghaei Hashjin, A., Najafi, B., &
    Majdzadeh, R. (2021). A review of appropriate indicators for need-based
    financial resource allocation in health systems. *BMC Health Services
    Research*, 21, 674. <https://doi.org/10.1186/s12913-021-06522-0>

[^6]: Smith, P. C. (2008). Resource allocation and purchasing in the health
    sector: the English experience. *Bulletin of the World Health Organization*,
    86(11), 884--888. <https://doi.org/10.2471/BLT.07.049528>

[^7]: Piatti-Fünfkirchen, M., Barroy, H., Pivodic, F., & Margini, F.
    (2021). *Budget Execution in Health: Concepts, Trends and Policy Issues*.
    World Bank.
    <https://documents1.worldbank.org/curated/en/702061636042313798/pdf/Budget-Execution-in-Health-Concepts-Trends-and-Policy-Issues.pdf>

[^8]: Klasa, K., Greer, S. L., & van Ginneken, E. (2018). Strategic purchasing
    in practice: comparing ten European countries. *Health Policy*, 122(5),
    457--472. <https://doi.org/10.1016/j.healthpol.2018.01.014>
