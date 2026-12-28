---
title: Enough Nurses, Wrong Places
description: >-
  All 72 health centres of a simulated province ask for more nurses. A sum of
  their work says the province has enough in total and too few in many centres,
  mostly far from the capital. Why posts stay empty, and what can be done
  besides hiring.
date: 2024-05-25T00:00:00.000Z
weight: 40
tags:
  - health-policy
  - r
math: true
aliases:
  - /lectures/health-system/workforce/
  - /lectures/health-system/workforce/slide/
params:
  kind: lecture
---


"We need more nurses," write the health centres. All 72 of them.

The health officer puts the letters on the table in one pile. The director does
not touch it. "If everybody is short, the word means nothing." The adviser has a
narrower worry. "Upstairs they want a number. How many?"

The [last chapter](/lectures/health-systems/coverage/) followed care for high
blood pressure down a leaking pipe, and gave one leak a likely name: nobody was
there. Before anybody hires, we had better know how many nurses the work needs.

The province is invented. Its staff file, one line for each health centre at the
end of 2023, is **simulated**: made by a computer from rules we chose. It counts
498 nurses.

{{% lectures/code %}}

``` r
staff <- read.csv("../files/staff.csv")        # simulated
tasks <- read.csv("../files/tasks.csv")        # invented
systems <- read.csv("../files/systems.csv")    # real
here <- sum(staff$filled)
```

{{% /lectures/code %}}

## One number for a whole country

The adviser starts with a quick number, nurses for each 1,000 people, a measure
called **density**. These figures are real.[^1] In 2019, counting midwives and
assistant nurses too, it was:

Sri Lanka 2.2, Thailand 3.1, Indonesia 3.8, the United States 13.0.
The middle one of the 128 countries with a figure had 4.2.

There are yardsticks too. A World Health Organization strategy of 2016 worked
out a threshold of 4.45 doctors, nurses and midwives per 1,000. The same pages
warn that "this figure does not represent a planning target for
countries".[^2]

A density says nothing about **where** the nurses are or **what** they have to
do. Centre 1, one kilometre from the capital, has 8 nurses and 27 visits a day.
Centre 68, 146 km out, has 1 nurse and
70 visits. Together 9 nurses share
97 visits, which sounds comfortable. It is no comfort
at centre 68.

{{% lectures/code %}}

``` r
year <- subset(systems, year == 2019 & !is.na(nurses))
four <- year[match(c("LKA", "THA", "IDN", "USA"), year$code), ]
four[c("country", "nurses")]
```

               country nurses
    2444     Sri Lanka  2.151
    4076      Thailand  3.069
    1844     Indonesia  3.781
    4388 United States 13.020

``` r
middle <- median(year$nurses)
```

{{% /lectures/code %}}

## Count the work, then the nurses

To know how many cooks a kitchen needs, nobody counts the people in the town.
They count the meals, the minutes each one takes, and the hours a cook works.

Nursing can be counted the same way. The World Health Organization has a method
for it, **Workload Indicators of Staffing Need**, shortened to
**WISN**.[^3] We use a stripped version. First, what does a nurse do for one
visit? Our list is **invented**.

{{% lectures/table %}}
<div class="table-scroll">

| Task                       | Visits | Minutes | Per visit |
|:---------------------------|-------:|--------:|----------:|
| Greeting and measuring     |   100% |       4 |       4.0 |
| Seeing a patient alone     |    60% |      11 |       6.6 |
| Helping the doctor         |    40% |       7 |       2.8 |
| Giving medicine and advice |    80% |       4 |       3.2 |
| Writing it down            |   100% |       5 |       5.0 |
| All together               |        |         |      21.6 |

</div>
<!--slot-->
Invented: the share of visits that need a task, its minutes, and the minutes for an average visit.
{{% /lectures/table %}}

An average visit takes 21.6 minutes of a nurse. Three more numbers
are **our own assumptions**. A centre is open 300 days a year. Meetings, reports, supplies and
training add a quarter to the time spent on patients. A nurse, after leave,
holidays and sickness, works 220 days of 7 hours.

{{% lectures/walkthrough id="1" %}}
How many nurses does centre 68 need?
<!--slot-->

1.  Time with patients on one day.

    70 visits × 21.6 minutes = 1,512
    minutes

2.  Over a year, in hours.

    1,512 × 300 days / 60 = 7,560 hours

3.  Add a quarter for the other work.

    7,560 × 1.25 = 9,450 hours

4.  The hours one nurse has in a year.

    220 days × 7 hours = 1,540 hours

5.  Divide the hours of work by the hours of a nurse.

    9,450 / 1,540 = 6.1 nurses

{{% lectures/result %}}

The work at centre 68 needs about 6.1 nurses. It has
1.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{need} = \frac{v \times m \times d \times e}{60 \times h}$$

\(v\) is visits a day, \(m\) minutes a visit, \(d\) days open, \(e\) the factor
for other work, \(h\) the hours of one nurse in a year.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
days_open <- 300   # our assumption
extra <- 1.25      # our assumption: a quarter more for other work
a_nurse <- 220 * 7 # our assumption: hours in a year
c68 <- staff[staff$facility == 68, ]
minutes_day <- c68$visits * per_visit
hours_patients <- minutes_day * days_open / 60
hours_all <- hours_patients * extra
c68_need <- hours_all / a_nurse
c(minutes_day, hours_patients, hours_all, c68_need)
```

    [1] 1512.000000 7560.000000 9450.000000    6.136364

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

What a centre has, divided by what it needs, is its **ratio**, here
0.16. Below 1 means too few. It does not say what
gives way, a task cut short or a patient told to come tomorrow.

{{% lectures/code %}}

``` r
tasks$each <- tasks$share * tasks$minutes
tasks
```

                            task share minutes each
    1     Greeting and measuring   1.0       4  4.0
    2     Seeing a patient alone   0.6      11  6.6
    3         Helping the doctor   0.4       7  2.8
    4 Giving medicine and advice   0.8       4  3.2
    5            Writing it down   1.0       5  5.0

``` r
per_visit <- sum(tasks$each)
```

{{% lectures/then %}}
How many nurses does centre 68 need?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The province has enough, and is short

Now the same sum for every centre.

{{% lectures/walkthrough id="2" %}}
Does the province have enough nurses?
<!--slot-->

1.  Visits a day, all 72 centres together.

    5,310

2.  Hours of work in a year, with the quarter added.

    5,310 × 21.6 × 300 / 60 × 1.25 =
    716,850 hours

3.  Nurses needed.

    716,850 / 1,540 = 465 nurses

{{% lectures/result %}}

The centres need about 465 nurses and have 498. In total there are
33 to spare.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

"So nobody gets a nurse," says the director, reaching for the pile. The
statistician asks for one picture first.

<figure id="fig-post">
<img src="figures/fig-post-1.svg" alt="Scatter of nurses in post against nurses needed for 72 health centres, with a dashed line where the two are equal. Centres up to 40 km from the capital lie mostly above the line. Centres over 80 km lie mostly far below it, several with one to three nurses against a need of 6 to 11." loading="lazy">
<figcaption>Figure 1: Simulated nurses, needs from invented task times and our assumptions. Each point is a health centre. Below the dashed line it has fewer nurses than its work needs.</figcaption>
</figure>

In <a href="#fig-post" class="quarto-xref">Figure 1</a> some centres sit well above the line and others far below, and the
extra nurses of the one do nothing for the other.

{{% lectures/keynumber %}}
26 of 72
<!--slot-->

health centres have fewer nurses than their work needs, in a province with more
nurses than the work needs.

{{% /lectures/keynumber %}}

The director had read the total and the health officer the letters. By this sum
46 centres have at least what their work asks. Their nurses
are not therefore idle, since the sum holds only five tasks.

{{% lectures/takeaway %}}

A total can be large enough while more than one centre in three is short.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
staff$need <- staff$visits * per_visit * days_open * extra /
  (60 * a_nurse)
staff$ratio <- staff$filled / staff$need
staff$band <- cut(staff$km, c(0, 40, 80, Inf),
  labels = c("up to 40 km", "41 to 80 km", "over 80 km"))
need <- sum(staff$need)
short <- sum(staff$filled < staff$need)
c(visits = sum(staff$visits), need = need, here = here,
  short = short)
```

      visits     need     here    short 
    5310.000  465.487  498.000   26.000 

``` r
library(ggplot2)
looks <- c("#0f7981", "#8b9098", "#8a4b00")
ggplot(staff, aes(need, filled, colour = band, shape = band)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              colour = "#484d54") +
  geom_point(size = 3, alpha = 0.85) +
  annotate("text", x = 0, y = 16, hjust = 0, lineheight = 0.9,
           label = "more nurses\nthan needed") +
  annotate("text", x = 17, y = 1.2, hjust = 1, lineheight = 0.9,
           label = "fewer nurses\nthan needed") +
  scale_colour_manual(values = looks) +
  scale_shape_manual(values = c(16, 15, 17)) +
  coord_cartesian(xlim = c(0, 17), ylim = c(0, 17)) +
  labs(x = "Nurses the work needs", y = "Nurses in post",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## The further out, the fewer

<figure id="fig-distance">
<img src="figures/fig-distance-1.svg" alt="Scatter of the ratio of nurses in post to nurses needed against kilometres from the capital, 1 to 155. Near the capital most points lie above 1, a few above 3. The thick line for the middle centre falls from about 1.4 up to 40 km, to 1.1 from 41 to 80 km, and to 0.5 over 80 km." loading="lazy">
<figcaption>Figure 2: Simulated nurses, needs from invented task times and our assumptions. Nurses in post as a share of need, by distance from the capital. At 1 a centre has just enough; the thick lines mark the middle centre of each distance group.</figcaption>
</figure>

In each distance group of <a href="#fig-distance" class="quarto-xref">Figure 2</a>, line the centres up by their ratio and
take the one in the middle, the **median**. Up to 40 km it has 1.43 times what its work needs. Over
80 km it has 0.52 times, about half. There 14 of
18 centres are short, against 3 of 25 near
the capital.

The work is no smaller out there. On average a centre over 80 km sees
79 visits a day and has 3.6 nurses. One
up to 40 km sees 78 and has 10.1.

The doctor adds a caution. We counted the people who came. Where nobody was there,
some have stopped coming, and their visits are in no register. The far centres
may be worse off than they look.

{{% lectures/code %}}

``` r
mid <- tapply(staff$ratio, staff$band, median)
n_band <- table(staff$band)
short_band <- tapply(staff$filled < staff$need, staff$band, sum)
visits_band <- tapply(staff$visits, staff$band, mean)
nurses_band <- tapply(staff$filled, staff$band, mean)
round(rbind(mid, short_band, n_band, visits_band, nurses_band), 2)
```

                up to 40 km 41 to 80 km over 80 km
    mid                1.43        1.11       0.52
    short_band         3.00        9.00      14.00
    n_band            25.00       29.00      18.00
    visits_band       78.40       66.31      79.28
    nurses_band       10.08        6.28       3.56

``` r
middles <- data.frame(x = c(0, 40, 80), xend = c(40, 80, 156),
                      y = as.vector(mid))
staff$state <- ifelse(staff$filled < staff$need, "too few",
                      "enough")
ggplot(staff, aes(km, ratio)) +
  geom_hline(yintercept = 1, linetype = "dashed",
             colour = "#484d54") +
  geom_point(aes(colour = state, shape = state), size = 2.8) +
  geom_segment(data = middles, linewidth = 1.4,
               aes(x = x, xend = xend, y = y, yend = y)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_y_continuous(limits = c(0, 4), breaks = 0:4) +
  scale_x_continuous(breaks = c(0, 40, 80, 120, 160)) +
  labs(x = "Kilometres from the capital", y = "Has / needs",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## A post is not a nurse

"But the far centres have their posts," says the records officer. A **post** is a
job on the payroll, filled or empty. Here the ministry gives a centre 6, 8 or 10
posts by the size of its whole staff, without counting patients.

{{% lectures/table %}}
<div class="table-scroll">

| Distance    | Posts | Nurses | Needed |
|:------------|------:|-------:|-------:|
| up to 40 km |   208 |    252 |    172 |
| 41 to 80 km |   230 |    182 |    169 |
| over 80 km  |   142 |     64 |    125 |

</div>
<!--slot-->
Simulated: posts, nurses in post and nurses needed.
{{% /lectures/table %}}

Over 80 km there are 142 posts for a need of
125, so a plan that counts posts sees nothing wrong. Yet
78 of those posts are empty. Near the capital there are more nurses
than posts, some lent and some added. And work does not come in three sizes: at
13 centres even a full set of posts would be too few.

In 2023, 41 nurses left these centres and 35
were hired. For every 100 in post at the end of the year, 6 had
left during it near the capital and 11 over 80 km, small numbers from one
year. How they add up over many years is for
[Water in the Bath](/lectures/health-systems/stocks/).

Why leave, or never go? Our file does not say. A World Health Organization
guideline on rural health workers names among the things that push people away
"poor living or working conditions, or lack of schooling for
children".[^4]

{{% lectures/code %}}

``` r
by_band <- aggregate(cbind(posts, filled, need) ~ band, staff, sum)
by_band
```

             band posts filled     need
    1 up to 40 km   208    252 171.8182
    2 41 to 80 km   230    182 168.5747
    3  over 80 km   142     64 125.0942

``` r
empty <- with(by_band, posts - filled)
too_small <- sum(staff$posts < staff$need)
```

``` r
gone <- tapply(staff$left, staff$band, sum)
came <- tapply(staff$hired, staff$band, sum)
per_100 <- 100 * gone / tapply(staff$filled, staff$band, sum)
rbind(gone, came, per_100 = round(per_100, 1))
```

            up to 40 km 41 to 80 km over 80 km
    gone           16.0        18.0        7.0
    came           20.0         9.0        6.0
    per_100         6.3         9.9       10.9

{{% /lectures/code %}}

## "Then move them"

The director has done a subtraction. "498 minus 465. Move them
about."

{{% lectures/walkthrough id="3" %}}
Can moving nurses close every gap?
<!--slot-->

1.  Add up what is missing in the centres with too few.

    90.9 nurses

2.  Add up what is spare in the others.

    123.4 nurses

3.  Take one from the other. This is the surplus we had before.

    123.4 − 90.9 = 32.5 to spare

4.  Nurses come whole. Round each centre's need up, then add.

    503 needed, 498 in post

{{% lectures/result %}}

On paper, moving 91 nurses would fill every gap if a nurse could be
shared out in slices. With whole nurses and every need rounded up, the province
is 5 short.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
missing <- sum(pmax(staff$need - staff$filled, 0))
spare <- sum(pmax(staff$filled - staff$need, 0))
need_whole <- sum(ceiling(staff$need))
c(missing = missing, spare = spare, need_whole = need_whole)
```

       missing      spare need_whole 
      90.87662  123.38961  503.00000 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Rounding every need up is generous. The larger trouble is that
91 nurses is almost one in five.

Each of them has a home, perhaps with children in a school and a partner with a
job. The manual says that transfers "may not be easy to achieve", and names
contracts, housing and reluctance to move. A nurse ordered across the province
may leave instead. The manual's other way is to post **new** nurses to the short
centres, which disrupts nobody's home. Then one hopes that they stay.

## What brings a nurse out, and keeps one there

That guideline makes 17 recommendations. Recruit students from rural places and
train them there. Set fair rules for those obliged to serve. Pay a package of
money and other rewards. Make life bearable for the family, and work safe, with a
way up. It asks for several together, fitted to the place.

WHO rates the certainty of the evidence as moderate for one of them, admitting
students with a rural background, and low or very low for the other sixteen. An
earlier review that accepted only stronger kinds of study found just one that
qualified.[^5] That does not show that these things fail. Whoever tries
them should watch what happens.

The health officer thinks of one of the four options this course weighs against
high blood pressure, **nurses and volunteers who visit** people at home. It
needs hours, and they are scarcest where the villages are furthest.

## Or give part of the work to somebody else

The doctor reads the task list again. "Does it take a nurse to greet somebody
and measure them?"

Moving some tasks to other trained people, within a team that supports them, is
called **task sharing**. Suppose trained assistants take over the greeting and measuring.

A nurse's share of a visit falls from 21.6 to 17.6
minutes. The need falls from 465 to 379, and the short
centres from 26 to 19. Centre 68 would need
5.0 nurses, and still has 1.

This flatters the idea. We gave the nurses no time to train or supervise the
assistants, who must be found, paid and kept in the same far places.

Is care as good? A review of studies in low and middle income countries found
that sharing blood pressure care with people who are not doctors lowered the
upper pressure by 4.9 mm Hg more than usual care (plausibly 3.6 to 6.1), and
with community health workers by 3.7 (2.8 to 4.6).[^6] It did not ask whether anybody's day got
shorter, and it calls for longer studies.

{{% lectures/code %}}

``` r
less <- per_visit - tasks$each[1]
need_shared <- need * less / per_visit
short_shared <- sum(staff$filled < staff$need * less / per_visit)
c68_shared <- c68_need * less / per_visit
c(less, need_shared, short_shared, c68_shared)
```

    [1]  17.6000 379.2857  19.0000   5.0000

{{% /lectures/code %}}

## How sure is 465?

Not very. Change one assumption and it moves.

If a nurse works 200 days rather than 220, the need is 512,
and the province is short even in total. Across our changes the need runs from 372 to 559
and the short centres from 18 to 38. One
thing holds in all of them. The middle centre near the capital has more than it
needs, and the middle centre over 80 km has less than
0.7 of what it needs.

The real method does more. Those who do the work agree on the time for each
activity, and working time is counted from real absences. Support work that all
nurses do gets a **category allowance**, our quarter, worked out instead of
guessed. Duties that only some have, such as teaching students, get an
**individual allowance** on top.

{{% lectures/deeper %}}
The same sum, as WISN writes it
<!--slot-->

The manual first finds the **available working time**: the working days in a
year less public holidays, annual leave, sick leave and training.

Each activity then has a **standard workload**, the number of times one person
could do it in a year doing nothing else. The yearly count of that activity,
divided by its standard workload, gives a number of staff. These are added up.

Support work that takes a share \(s\) of everybody's time gives the category
allowance factor:

$$\text{CAF} = \frac{1}{1 - s}$$

Our factor of 1.25 is what comes out when \(s\) is one fifth of working time.
Duties of only some staff give an individual allowance factor, their yearly
hours divided by the available working time. It is added at the end:

$$\text{need} = \text{activities} \times \text{CAF} + \text{IAF}$$

The method treats one kind of worker at a time. When tasks move to another kind,
the manual advises a calculation for that kind too.

{{% /lectures/deeper %}}
{{% lectures/deeper %}}
Change our assumptions
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Assumption               | Needed | Short | Far ratio |
|:-------------------------|-------:|------:|----------:|
| As above                 |    465 |    26 |      0.52 |
| 200 days a nurse         |    512 |    32 |      0.47 |
| 240 days a nurse         |    427 |    24 |      0.57 |
| No time for other work   |    372 |    18 |      0.65 |
| Half more for other work |    559 |    38 |      0.43 |

</div>
<!--slot-->
Simulated: nurses needed, centres with too few, and the middle ratio over 80 km.
{{% /lectures/table %}}

Visit times a fifth longer give the same result as half more for other work,
since the two are multiplied. A real study can test the times by watching the
work. The manual also warns that when the method is first used, poor records
almost always show too little work.

{{% /lectures/deeper %}}
{{% lectures/deeper %}}
What we had built into the province
<!--slot-->

We wrote this province, so we can open the file that made it. The further a
centre is from the capital, the lower we set the chance that a post is filled or
gets a new hire, and the higher the chance that a nurse leaves. Centres less than
40 km out may also get lent or extra nurses. Posts follow the size of the
staff. Nothing about schools, pay or roads is in it. The sum finds the pattern
we planted and can say nothing about its cause.

{{% /lectures/deeper %}}

The adviser writes down an answer for upstairs. "By a rough sum of the work,
about 465. We have 498, and they are in the wrong places."

"Then put the posts where the work is," says the health officer.

"A post is a salary," says the director. "Show me its line in the budget."

The nurses follow the posts, and the posts follow the money. So where does the
money go? That is [Follow the Money](/lectures/health-systems/money/).

{{% lectures/code %}}

``` r
try_with <- function(extra = 1.25, days = 220) {
  n <- staff$visits * per_visit * 300 * extra / (60 * 7 * days)
  r <- tapply(staff$filled / n, staff$band, median)
  data.frame(need = sum(n), short = sum(staff$filled < n),
             near = r[[1]], far = r[[3]])
}
cases <- rbind(try_with(), try_with(days = 200),
  try_with(days = 240), try_with(extra = 1),
  try_with(extra = 1.5))
round(cases, 2)
```

        need short near  far
    1 465.49    26 1.43 0.52
    2 512.04    32 1.30 0.47
    3 426.70    24 1.56 0.57
    4 372.39    18 1.78 0.65
    5 558.58    38 1.19 0.43

{{% /lectures/code %}}

[^1]: World Bank, World Development Indicators: nurses and midwives per 1,000
    people, CC BY 4.0. <https://data.worldbank.org/indicator/SH.MED.NUMW.P3>

[^2]: World Health Organization (2016). *Global Strategy on Human
    Resources for Health: Workforce 2030*.
    <https://www.who.int/publications/i/item/9789241511131>

[^3]: World Health Organization (2023). *Workload Indicators of Staffing
    Need: User's Manual*, second edition.
    <https://www.who.int/publications/i/item/9789240070066>

[^4]: World Health Organization (2021). *WHO Guideline on Health Workforce
    Development, Attraction, Recruitment and Retention in Rural and Remote
    Areas*. <https://www.who.int/publications/i/item/9789240024229>

[^5]: Grobler L, Marais BJ, Mabunda S (2015). Interventions for increasing
    the proportion of health professionals practising in rural and other
    underserved areas. *Cochrane Database of Systematic Reviews*.
    <https://doi.org/10.1002/14651858.CD005314.pub3>

[^6]: Anand TN, Joseph LM, Geetha AV, Prabhakaran D, Jeemon P (2019). Task
    sharing with non-physician health-care workers for management of blood
    pressure in low-income and middle-income countries: a systematic review and
    meta-analysis. *Lancet Global Health*.
    <https://doi.org/10.1016/S2214-109X(19)30077-4>
