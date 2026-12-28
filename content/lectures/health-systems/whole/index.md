---
title: Nobody Runs It
description: >-
  A ministry has money for one thing against high blood pressure, and the
  adviser first asks who runs the health system. We follow one invented patient
  for a week, count who touches the case, and find what the system does, what it
  is for and why nobody can simply order it about.
date: 2024-05-04T00:00:00.000Z
weight: 10
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/whole/
  - /lectures/health-system/whole/slide/
params:
  kind: lecture
---


The telephone rings, and it is the ministry. "We have money for one thing," says
the voice, "and high blood pressure is killing people. What do we do?"

The call reaches you through the adviser, who has to put an answer on a desk
upstairs and already knows who will be angry. Somebody up there wants one
choice, and the adviser would like it to fit on one line. The analysis behind
that line is your job. You will have the doctor, who sees the patients, and the
health officer, who asks whom a plan misses. The director holds the budget and
likes a thing that can be bought and seen.

The sum is US\$ 60,000 a year, invented, as are the prices of what it could buy.
There are four options.

{{% lectures/table %}}
<div class="table-scroll">

| Option | Who it is for |
|:----------------------------|:------------------------------------------|
| Carry on as now | nobody new |
| Free tablets | those told of high blood pressure, not treated |
| Nurses and volunteers who visit | adults with high blood pressure, at home |
| Less salt in food | everybody |

</div>
<!--slot-->
Invented. The four options for the money.
{{% /lectures/table %}}

Before anybody pays, we will try them on a district that a computer has made for
us from rules we chose. It has 96 villages,
8 health centres and 20,399
adults, all simulated, and it sits in a simulated province with
120 places of care. One real policy runs beside it, Scotland's
minimum price for a unit of alcohol.[^1]

"Before anybody chooses," says the adviser, "who runs the health system?
Somebody will have to do what we choose." The director points upwards, at the
ministry. The doctor points at the director. The health officer points out of the
window, towards the villages.

{{% lectures/code %}}

``` r
options4 <- read.csv("../files/options.csv")   # invented prices
district <- read.csv("../../data/district.csv")   # simulated
villages <- read.csv("../../data/villages.csv")   # simulated
# 120 places of care, simulated
places <- read.csv("../../digital-health/files/facilities.csv")
```

{{% /lectures/code %}}

## The chart with one box at the top

The director fetches a chart with the minister at the top and, below, the
province, the districts, the hospitals and the health centres. "Orders go down
the lines. There is your system."

The chart shows the people who work for one employer, and shows them well. "Where
on it," asks the doctor, "is the corner shop? My patients buy tablets there." A
chart of orders cannot tell us who affects the blood pressure of one person, so
we follow one.

## One patient, one week

The patient is invented, and so is the week. The patient was told last year
that their blood pressure is high.

**Monday.** The box of tablets is empty. A grown child of the patient goes to the
corner shop, which sells five loose tablets and asks for no paper.

**Tuesday.** A neighbour drops in. "I stopped mine when I felt well." The doctor
would like this neighbour's address.

**Wednesday.** A village volunteer calls, writes something in a notebook and says
to go to the health centre.

**Thursday.** A motorbike driver takes the patient there. A records clerk finds
last year's card, a nurse measures the pressure and a doctor writes a
prescription. The dispenser's shelf is empty, because the delivery has not come.
The patient pays for the tablets at a private pharmacy across the road.

**Friday.** Lunch at a food stall, where the cook is generous with salty sauce.

**Saturday.** The grown child insists on a private evening clinic. Its doctor has
never seen the health centre's card and writes a second prescription.

**Sunday.** Two kinds of tablets lie on the table.

Other people shaped that week without meeting the patient. A district store
officer should have sent the tablets. An officer of the public insurer pays the
health centre a fixed sum for each member it looks after. A planner at the ministry
decides how many nurses the centre gets. A distributor supplies the shop and the
pharmacy.

<figure id="fig-week">
<img src="figures/fig-week-1.svg" alt="Sixteen people in a list, placed in three columns: family and neighbours, private, and public. A line joins the first twelve in order of the week and zigzags across all three columns. Four more, drawn as open circles, stand apart at the bottom: district store officer, insurance officer and ministry planner as public, distributor as private." loading="lazy">
<figcaption>Figure 1: One invented week, read from top to bottom. The line joins the people the patient met, in order, and the four open circles never met the patient.</figcaption>
</figure>

In <a href="#fig-week" class="quarto-xref">Figure 1</a> the line wanders. **Public** means run or paid by the state, like
the health centre. **Private** means run by a business or a person on their own
account, like the pharmacy and the evening clinic. Family and neighbours work
unpaid. A provider who sells or treats without the licence or training that the
rules ask for is called **informal**, and our shop has no licence for medicines.
In a review of studies from poorer countries, estimates of their share of all
contacts for care ran from 9% to 90%, depending on the country, the illness and
the way of counting.[^2]

{{% lectures/code %}}

``` r
kinds <- c("family, neighbours", "private", "public")
week <- data.frame(   # one invented week
  day = c("Mon", "Mon", "Tue", "Wed", rep("Thu", 6), "Fri", "Sat",
          rep("unseen", 4)),
  who = c("grown child", "shopkeeper", "neighbour", "volunteer",
    "motorbike driver", "records clerk", "nurse", "doctor",
    "dispenser", "private pharmacist", "food stall cook",
    "private doctor", "district store officer", "insurance officer",
    "ministry planner", "distributor"),
  kind = kinds[c(1, 2, 1, 1, 2, 3, 3, 3, 3, 2, 2, 2, 3, 3, 3, 2)],
  meets = rep(c(TRUE, FALSE), c(12, 4)))
# was what they did meant for health?
week$health <- !week$who %in% c("motorbike driver", "food stall cook")
table(week$meets, week$kind)
```

           
            family, neighbours private public
      FALSE                  0       1      3
      TRUE                   3       5      4

``` r
library(ggplot2)
week$label <- paste0(week$day, ": ", week$who)
week$label <- factor(week$label, rev(week$label))
week$column <- factor(week$kind, kinds)
ggplot(week, aes(column, label)) +
  geom_path(data = subset(week, meets), aes(group = 1),
            colour = "#9aa0a6") +
  geom_point(aes(colour = column, shape = meets), size = 3.2,
             stroke = 1.3) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981", "#484d54")) +
  scale_shape_manual(values = c("FALSE" = 1, "TRUE" = 16)) +
  scale_y_discrete(limits = levels(week$label)) +
  scale_x_discrete(position = "top",
    labels = c("family,\nneighbours", "private", "public")) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## Where does it stop?

The statistician has counted the names. "Sixteen people." The director would drop
some of them, because a motorbike is not health care. "No ride, no visit," says
the health officer.

The World Health Organization has a definition. A **health system** "consists of
all organizations, people and actions whose primary intent is to promote, restore
or maintain health."[^3] Primary intent means the main reason for doing it. The
same text names "a mother caring for a sick child at home" as part of the system,
and private providers too.

A road is built to move people, so it stays outside, even if an ambulance needs
it. The cook's purpose is to sell lunch. The shopkeeper is harder to place,
because the shop is there to make a living and yet what it sold on Monday was a
medicine.

{{% lectures/walkthrough id="1" %}}
How many of the sixteen are in the health system?
<!--slot-->

1.  Draw the edge round the public staff alone.

    7 people

2.  Add the others who acted for somebody's health: the grown child, the
    neighbour, the volunteer, the shopkeeper, the private pharmacist, the private
    doctor and the distributor.

    7 + 7 = 14

3.  Add those who changed the week while doing something else: the driver and the
    cook.

    14 + 2 = 16

{{% lectures/result %}}

The same week has 7, 14 or 16 people in the health
system, according to where we draw the edge.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
narrow <- sum(week$kind == "public")
by_intent <- sum(week$health)
wide <- nrow(week)
c(public_only = narrow, meant_for_health = by_intent,
  everyone = wide)
```

         public_only meant_for_health         everyone 
                   7               14               16 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This edge is the **boundary** of the system, and somebody has to choose it,
because a health system is something people have built.[^4] A WHO book of
2022 on judging health systems notes that the boundary decides who is held to
account.[^5] Leave the shop out, and nobody has to answer for what it sells.

Salt shows how odd the edge can look. The cook who salts the lunch is outside the
system. A programme that asks food makers to use less salt is inside it, because
its purpose is health.

{{% lectures/deeper %}}
Narrow edge or wide edge?
<!--slot-->

The World Health Report of 2000 drew the line at actions whose primary intent is
to improve or maintain health, and the book of 2022 keeps that line in its
framework. Schooling, work and housing shape health and stay outside, though the
framework draws their effect. The authors note the trade. A wide boundary shows more of what makes people ill. A narrow one
makes it easier to say who should improve what.

{{% /lectures/deeper %}}

## Who can give the orders?

Suppose the minister signs an order that every patient is to get a month of
tablets. The health centre's staff must obey, if the shelf lets them. The shopkeeper, the
grown child and the neighbour do not work for the minister.

{{% lectures/keynumber %}}
9 of 16
<!--slot-->

people in the invented week are on no public payroll. No minister can give them
an order as their employer.

{{% /lectures/keynumber %}}

The state can still inform, pay, tax, license or forbid them. Each of these is
slower than an order and works only if somebody checks.

Nor does the money come from one purse. When a household pays at the counter, as
ours did on Thursday, it pays **out of pocket**.

These figures are real. In 2022, taking 191 countries in order, the
middle one had households paying 28 of every 100 spent on health
directly. In 31 of the countries it was more than half.[^6] It is
spent household by household, and no minister decides how.

{{% lectures/deeper %}}
Out of pocket, by income of the country
<!--slot-->

The middle share is 42 in 100 in low income countries,
34 and 31 in the two middle groups,
and 17 in high income countries. These are shares of all
health spending. They do not say what any one family paid, or who went without
care to avoid paying. How money is raised and spent is the subject of
[Follow the Money](/lectures/health-systems/money/).

{{% lectures/code %}}

``` r
groups <- c("Low income", "Lower middle income",
            "Upper middle income", "High income")
by_income <- tapply(y22$oop, factor(y22$income, groups), median)
round(by_income)
```

             Low income Lower middle income Upper middle income         High income 
                     42                  34                  31                  17 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So the adviser cannot write that the minister runs it, since an order does not
reach the shop or the kitchen. The adviser cannot write that nobody is
responsible either. The World Health Organization gives government the job of
guiding the whole system, "private as well as public", including the parts it
cannot command.

{{% lectures/code %}}

``` r
outside <- sum(week$kind != "public")
```

``` r
money <- read.csv("../../data/spending.csv")   # real, World Bank
y22 <- subset(money, year == 2022 & !is.na(oop))
middle <- median(y22$oop)
over_half <- sum(y22$oop > 50)
c(countries = nrow(y22), middle = middle, over_half = over_half)
```

    countries    middle over_half 
     191.0000   27.8937   31.0000 

{{% lectures/then %}}
Out of pocket, by income of the country
{{% /lectures/then %}}
{{% /lectures/code %}}

## What it does, and what it is for

"Very well," says the adviser. "There is a crowd. What does it do?"

It does four jobs, called the **functions** of a health system. We take them, and
the goals below, from the book of 2022.

{{% lectures/table %}}
<div class="table-scroll">

| Function            | The job          | In our week           |
|---------------------|------------------|-----------------------|
| Governance          | set rules, steer | who checks the shop?  |
| Financing           | raise money, pay | the fee and the cash  |
| Resource generation | train, supply    | the empty shelf       |
| Service delivery    | care             | the nurse, the doctor |

</div>
<!--slot-->
Four jobs that every health system does in some way.
{{% /lectures/table %}}

Each job is done for a reason, and the reasons are the system's **goals**.

- **Health.** Is the pressure lower, and life longer?
- **Fairness**, or equity. Would a poorer patient farther off get the same?
- **Financial protection.** Does being ill empty the purse?
- **Responsiveness**, or people-centredness. Was the patient treated with
  respect, and at an hour that works?

The book adds efficiency, which means getting the most from what is spent, and
like fairness it cuts across the others. No job belongs to a single goal. The one
empty shelf can hurt a patient's health and purse at the same time.

## Six boxes and no arrows

The director wants something to count. In 2007 the World Health Organization cut
the functions into six **building blocks**, a list of the parts a system is made
of.

{{% lectures/table %}}
<div class="table-scroll">

| Building block            | In our week                        |
|---------------------------|------------------------------------|
| Service delivery          | the visit                          |
| Health workforce          | nurse, doctor, clerk               |
| Information               | a card the second doctor never saw |
| Medical products          | the missing tablets                |
| Financing                 | the fee and the cash               |
| Leadership and governance | the rules for the shop             |

</div>
<!--slot-->
The six building blocks, found in one week.
{{% /lectures/table %}}

The list gives everybody the same words. The card that stayed at the health
centre belongs to the information block, and to
[Under the Screen](/lectures/digital-health/system/).

"Which box," asks the doctor, "made the patient buy two kinds of tablet?" No
single box did. The shelf was empty, so the patient paid elsewhere, and the card
did not travel, so the second doctor started afresh. To draw those links we would
need arrows from one box to another, and the list has none.

The text of 2007 says that the blocks interact, but its list cannot show how. A
report that WHO published two years later is blunt: "The building blocks alone do
not constitute a system, any more than a pile of bricks constitutes a
functioning building."[^7] Researchers who used the list on vaccine work
found that it behaved like a checklist.[^8] Others argue that it deals only
indirectly with health work in communities, where our volunteer is.[^9]

The arrows, including those that run in circles, are drawn in
[The Cure That Filled the Queue](/lectures/health-systems/feedback/).

{{% lectures/deeper %}}
From four functions to six blocks
<!--slot-->

Service delivery and financing keep their names, and governance becomes
leadership and governance. Resource generation is split, mainly into health
workforce and medical products. Information gets a box of its own, though it
runs through all the functions. The blocks are things to plan and count,
the functions are things being done. A warehouse full of tablets is a resource.
It serves nobody until somebody delivers them.

{{% /lectures/deeper %}}

## One block, counted

The director asks again for something to count, so we count the workforce. The
simulated province has a list of its places of care.

<figure id="fig-places">
<img src="figures/fig-places-1.svg" alt="Three rows of dots on a stretched scale of staff per place. Clinics, 38 dots, lie between 5 and 15. Health centres, 72 dots, between 12 and 57. Hospitals, 10 dots, far to the right between 125 and 328, yet their row has almost as many staff in all as the other two rows together." loading="lazy">
<figcaption>Figure 2: Simulated. The province’s places of care, one dot each, by staff. The scale is stretched, so that equal steps to the right multiply the staff.</figcaption>
</figure>
{{% lectures/walkthrough id="2" %}}
Where do the province's staff work?
<!--slot-->

1.  Add the staff of all 120 places.

    4,132

2.  Add the staff of the 10 hospitals.

    1,945

3.  Divide.

    1,945 / 4,132 = 47%

{{% lectures/result %}}

47% of the staff work in the 10 hospitals, which are
8% of the places.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
hosp <- places$kind == "hospital"
all_staff <- sum(places$staff)
share <- sum(places$staff[hosp]) / all_staff
c(staff = all_staff, in_hospitals = sum(places$staff[hosp]))
```

           staff in_hospitals 
            4132         1945 

``` r
round(c(share = share, of_places = mean(hosp),
  of_visits = sum(places$visits[hosp]) / sum(places$visits)), 3)
```

        share of_places of_visits 
        0.471     0.083     0.335 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-places" class="quarto-xref">Figure 2</a> does not show that hospitals have too many people. They do things
that small places cannot, and in this file they take
33% of the daily visits.
The list also leaves out the shop, the volunteer and the grown child, and it does
not say who owns a place.

{{% lectures/code %}}

``` r
by_kind <- aggregate(cbind(n = 1, staff, visits) ~ kind, places, sum)
by_kind <- by_kind[order(by_kind$n), ]
by_kind
```

               kind  n staff visits
    3      hospital 10  1945   3131
    1        clinic 38   344    908
    2 health centre 72  1843   5310

``` r
kind_label <- setNames(sprintf("%s\n%d places\n%s staff",
  c("hospital" = "Hospitals", "clinic" = "Clinics",
    "health centre" = "Health\ncentres")[by_kind$kind],
  by_kind$n, num(by_kind$staff)), by_kind$kind)
ggplot(places, aes(staff, factor(kind, by_kind$kind),
                   colour = kind, shape = kind)) +
  geom_point(size = 2.6, position = position_jitter(
    width = 0, height = 0.22, seed = 1)) +
  scale_colour_manual(values = c("clinic" = "#8a4b00",
    "health centre" = "#484d54", "hospital" = "#0f7981")) +
  scale_shape_manual(values = c("clinic" = 17,
    "health centre" = 16, "hospital" = 15)) +
  scale_x_log10(breaks = c(5, 10, 25, 50, 100, 300)) +
  scale_y_discrete(labels = kind_label) +
  labs(x = "Staff at the place", y = NULL) +
  theme(legend.position = "none")
```

{{% lectures/then %}}
Where do the province's staff work?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Somebody has to carry it out

Nobody commands all of a health system, and government has to steer even those it
cannot order about. All this rests on one week that we made up. To know a real
one, somebody has to follow real people, with their consent.

{{% lectures/takeaway %}}

In one invented week 16 people had a hand in one patient's blood
pressure, and 9 of them were on no public payroll.

{{% /lectures/takeaway %}}

Whichever of the four options goes on that line, people will have to carry it
out, and the minister cannot simply order all of them to.

[^1]: Scottish Parliament Information Centre (12 April 2024). *Alcohol
    (Minimum Pricing) (Scotland) Act 2012*, briefing SB 24-17.
    <https://www.parliament.scot/chamber-and-committees/research-prepared-for-parliament/research-briefings/2024/4/12/2417>

[^2]: Sudhinaraset M, Ingram M, Lofthouse HK, Montagu D (2013). What is
    the role of informal healthcare providers in developing countries? A
    systematic review. *PLoS ONE*. <https://doi.org/10.1371/journal.pone.0054978>

[^3]: World Health Organization (2007). *Everybody's business: strengthening
    health systems to improve health outcomes*. The definition, the words on
    leadership and governance and the six building blocks are all from here.
    <https://iris.who.int/handle/10665/43918>

[^4]: Sheikh K, Gilson L, Agyepong IA, Hanson K, Ssengooba F, Bennett S
    (2011). Building the field of health policy and systems research: framing the
    questions. *PLoS Medicine*. <https://doi.org/10.1371/journal.pmed.1001073>

[^5]: Papanicolas I, Rajan D, Karanikolos M, Soucat A, Figueras J, editors
    (2022). *Health system performance assessment: a framework for policy
    analysis*. WHO. Chapter 2 for the boundary and the building blocks, chapter 3
    for the four functions, taken from the World Health Report 2000, and the
    goals.
    <https://eurohealthobservatory.who.int/publications/i/health-system-performance-assessment-a-framework-for-policy-analysis>

[^6]: World Bank, World Development Indicators, out-of-pocket expenditure as a
    share of current health expenditure, from the WHO Global Health Expenditure
    Database. <https://data.worldbank.org/indicator/SH.XPD.OOPC.CH.ZS>

[^7]: de Savigny D, Adam T, editors (2009). *Systems thinking for health
    systems strengthening*, page 31. WHO.
    <https://ahpsr.who.int/publications/i/item/2009-11-13-systems-thinking-for-health-systems-strengthening>

[^8]: Mounier-Jack S, Griffiths UK, Closser S, Burchett H, Marchal B
    (2014). Measuring the health systems impact of disease control programmes: a
    critical reflection on the WHO building blocks framework. *BMC Public
    Health*. <https://doi.org/10.1186/1471-2458-14-278>

[^9]: Sacks E, Morrow M, Story WT, and others (2018). Beyond the building
    blocks: integrating community roles into health systems frameworks to achieve
    health for all. *BMJ Global Health*. <https://doi.org/10.1136/bmjgh-2018-001384>
