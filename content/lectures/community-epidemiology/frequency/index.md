---
title: Count, Then Divide
description: >-
  A count of the sick says little until we know who could have been counted and
  for how long. Prevalence, risk, rate and odds, each by hand.
date: 2025-01-11T00:00:00.000Z
weight: 20
tags:
  - epidemiology
  - incidence
  - r
math: true
aliases:
  - /lectures/comm-epid/frequency/
  - /lectures/comm-epid/frequency/slide/
params:
  kind: lecture
---


You have been lent to the district health office. The district is a small one
in Indonesia, with 96 villages around 8 health
centres. Each is a **puskesmas**, the public health centre that serves a
subdistrict. The district does not exist. It was made up for this course, with
its people and its patients, so every number about it is **simulated**:
produced by a computer, and no evidence about any real place.

The health officer, who answers for everybody living there, puts a slip of
paper on your desk. "Watery diarrhoea, September to November 2022. Health
centre 2 saw 62 patients. Health centre 4 saw 61. Which one
is worse?"

"About the same" is the quick answer, and it comes too soon. First we have to
say how common an illness is and how fast it arrives. We picked these centres
and months because their counts come out nearly equal and their sizes do not.

{{% lectures/code %}}

``` r
cases <- read.csv("../../data/cases.csv")       # simulated
villages <- read.csv("../../data/villages.csv") # simulated
autumn <- subset(cases,
  visit >= "2022-09-01" & visit <= "2022-11-30")
seen <- tabulate(autumn$centre, 8)
served <- as.vector(tapply(villages$people,
                           villages$centre, sum))
seen[c(2, 4)]
```

    [1] 62 61

``` r
served[c(2, 4)]
```

    [1] 4523 3230

{{% /lectures/code %}}

## Say what counts before you count

Two people count vehicles on one road, and only one includes motorbikes. Their
totals differ, and the road has nothing to do with it. So a count of patients
starts with a rule for who is in. It is called a **case definition**, and it
names a person, a place, a time and the symptoms.

<div class="table-scroll">

| A case needs | For this count                                     |
|:-------------|:---------------------------------------------------|
| Person       | any age                                            |
| Place        | lives in that centre's villages and was seen there |
| Time         | 1 September to 30 November 2022                    |
| Symptoms     | three or more watery stools in 24 hours            |

</div>

The symptom rule is our own choice for this course, and we take it that both
centres applied it. Asking for only two stools would let more people in, with
nobody any sicker.

The number of cases is the **numerator**, the top of a division. Ours counts
visits, so somebody who came twice counts twice. People who stayed at home or
went elsewhere are missing, as in
[The People Who Never Came](/lectures/community-epidemiology/population/).

## The same count, a different place

Sixty people coughing in one classroom is an emergency. Sixty people coughing
in a football stadium is an ordinary afternoon.

What changes is the **denominator**, the number below the line. It should hold
everybody who could have turned up on top, and nobody else. Here that is
everybody living in a centre's villages, children included.

{{% lectures/walkthrough id="1" %}}
Which centre saw more for its size?
<!--slot-->

1.  Divide each centre's patients by the people it serves.

    62 / 4,523 = 0.0137

    61 / 3,230 = 0.0189

2.  Those are awkward numbers, so say them for every 1,000 people.

    0.0137 × 1,000 = 13.7

    0.0189 × 1,000 = 18.9

{{% lectures/result %}}

In three months, centre 2 saw 14 patients for every 1,000
people and centre 4 saw 19.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
per_1000 <- 1000 * seen / served
round(per_1000[c(2, 4)], 1)
```

    [1] 13.7 18.9

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Here are all 8 centres, before and after dividing.

<figure id="fig-centres">
<img src="figures/fig-centres-1.svg" alt="Two bar charts of the eight health centres. In patients seen, centre 2 has 62 and centre 4 has 61, bars of nearly equal length. In patients for every 1,000 people, centre 4 reaches 18.9 and centre 2 only 13.7." loading="lazy">
<figcaption>Figure 1: Centres 2 and 4 saw 62 and 61 patients, yet centre 4 saw more for every 1,000 people. September to November 2022, simulated data.</figcaption>
</figure>

In <a href="#fig-centres" class="quarto-xref">Figure 1</a>, centre 4 saw about 1.4 times as many
patients as centre 2 for its size. Counts this small jump about by luck, though.
Plausible values for that "times" run from 0.95 to
1.99 (a 95% confidence interval). If the two places
truly had the same frequency, a gap at least this large, either way, would turn
up in about 8 studies in 100. So we cannot rule out
that they are alike. This sum also takes for granted that one case does not
bring another, which is doubtful for diarrhoea, so the real doubt is wider
still.

"Worse" needs care too. We compared visits, and the road from being ill to
being seen may differ: centre 2 serves mostly town villages, centre 4 mostly
rural ones.

{{% lectures/deeper %}}
How the interval for two counts is found
<!--slot-->

Treat each count as a **Poisson** count: events that happen one at a time, each
independently of the others, at a steady pace. Then, given that there were
123 patients altogether, the number who fall to centre 4 is a
binomial count. With equal frequencies, centre 4's expected share is its share of
the people. `poisson.test()` does this sum and turns the interval into one for
the ratio of the two frequencies. We also went looking for a pair like this one,
so the p-value makes the gap look more surprising than it is.

Each centre alone also has an interval, per 1,000 people in the three months:
10.5 to 17.6 for centre 2, and
14.4 to 24.3 for centre 4. Two intervals that overlap do not by themselves show that there is no
difference, which is why we compare the two centres directly. Diarrhoea spreads,
and several people in a house can catch it. Counts then vary more than the
Poisson rule allows, and both intervals are too narrow.

{{% lectures/code %}}

``` r
two <- poisson.test(seen[2], served[2] / 1000)$conf.int
four <- poisson.test(seen[4], served[4] / 1000)$conf.int
round(c(two, four), 1)
```

    [1] 10.5 17.6 14.4 24.3

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Luck or not, sixty patients are more from a small place than from a large one.

{{% lectures/takeaway %}}

A count does not say how common something is until you say out of whom, and
over how long.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
library(ggplot2)
panels <- c("Patients seen", "Patients per 1,000 people")
both <- data.frame(
  centre = factor(paste("Centre", 1:8), paste("Centre", 8:1)),
  panel = factor(rep(panels, each = 8), panels),
  value = c(seen, per_1000),
  label = c(seen, sprintf("%.1f", per_1000)),
  group = ifelse(1:8 == 2, "two",
                 ifelse(1:8 == 4, "four", "other")))
ggplot(both, aes(value, centre, fill = group)) +
  geom_col() +
  geom_text(aes(label = label), hjust = -0.15) +
  facet_wrap(~panel, ncol = 1, scales = "free_x") +
  scale_fill_manual(values = c(two = "#0f7981",
    four = "#8a4b00", other = "#b9bdc2"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.15))) +
  labs(x = NULL, y = NULL) +
  theme(axis.text.x = element_blank(),
        panel.grid.major = element_blank())
```

``` r
gap <- poisson.test(seen[c(4, 2)], served[c(4, 2)])
round(c(times = unname(gap$estimate), gap$conf.int), 2)
```

    times             
     1.38  0.95  1.99 

``` r
round(gap$p.value, 3)
```

    [1] 0.082

{{% lectures/then %}}
How the interval for two counts is found
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ill today, or ill this year?

"How common is it?" holds two questions. Picture ten neighbours, each one's year
a line that turns thick during an illness. These ten are invented for the
drawing.

<figure id="fig-lines">
<img src="figures/fig-lines-1.svg" alt="Ten horizontal lines, one for each person, from January to December. Person 1 is ill all year. Person 2 is ill from January to March. Persons 3, 4 and 5 fall ill during the year. Persons 6 to 10 are never ill. A dashed line at 1 July crosses the illness of persons 1 and 3 only." loading="lazy">
<figcaption>Figure 2: Ten invented people through one year. A thick line is an illness, and the dashed line is 1 July.</figcaption>
</figure>

One question looks at who is ill. The share of people who have a condition is
its **prevalence**: **point prevalence** on one day, **period prevalence** at any
time in a stretch. The other question looks at who *becomes* ill. New cases are
called **incidence**. Only people who do not already have the illness can fall
ill with it, and the share of them who do so within a stated time is the
**risk**, or **cumulative incidence**.

{{% lectures/walkthrough id="2" %}}
How common was the illness among the ten?
<!--slot-->

1.  Only persons 1 and 3 are ill on 1 July.

    Point prevalence: 2 / 10 = 20%

2.  Count everybody who was ill at any time in the year.

    Period prevalence: 5 / 10 = 50%

3.  For new cases, set aside the 2 already ill on 1 January.

    Able to fall ill: 10 − 2 = 8

4.  Of the rest, persons 3, 4 and 5 fell ill.

    Risk in one year: 3 / 8 = 38%

{{% lectures/result %}}

The same ten people give 20%, 50% and
38%, each to a different question.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The easiest mistake is to read a prevalence as a risk. That 20%
were ill on 1 July does not give a healthy neighbour a 20% chance
of falling ill.

Now the district. **Hypertension**, or high blood pressure, means one thing in
this course: a mean pressure of 140/90 mm Hg or higher, or ever told of high
blood pressure, or on treatment for it. Suppose a census reached every adult on
one day, which no real census can.

{{% lectures/keynumber %}}
32.8%
<!--slot-->

of the district's adults have hypertension: 6,699 of
20,399. A point prevalence, from simulated data.

{{% /lectures/keynumber %}}

This tells the health office how much care is needed now, month after month.
Counting every adult removes the luck of sampling, not errors of measurement.

{{% lectures/code %}}

``` r
# invented: start and end of each illness, months from 1 January
ill <- data.frame(person = 1:5,
                  from = c(0, 0, 4, 2, 8),
                  to   = c(12, 3, 9, 3, 12))
today <- 6 # 1 July
now <- sum(ill$from <= today & ill$to > today)
ever <- nrow(ill)
free <- 10 - sum(ill$from == 0)
new <- sum(ill$from > 0)
c(now = now, ever = ever, free = free, new = new)
```

     now ever free  new 
       2    5    8    3 

``` r
ggplot(ill) +
  geom_segment(data = data.frame(person = 1:10),
               aes(x = 0, xend = 12, y = person, yend = person),
               colour = "#b9bdc2", linewidth = 0.7) +
  geom_segment(aes(x = from, xend = to,
                   y = person, yend = person),
               colour = "#8a4b00", linewidth = 4) +
  geom_vline(xintercept = today, linetype = "dashed") +
  scale_x_continuous(breaks = c(0, 3, 6, 9, 12),
    labels = c("1 Jan", "1 Apr", "1 Jul", "1 Oct", "31 Dec")) +
  scale_y_reverse(breaks = 1:10) +
  labs(x = NULL, y = "Person") +
  theme(panel.grid.major.y = element_blank())
```

``` r
district <- read.csv("../../data/district.csv") # simulated
district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
table(district$high)
```

    FALSE  TRUE 
    13700  6699 

``` r
round(mean(district$high), 3)
```

    [1] 0.328

{{% /lectures/code %}}

## A risk needs a deadline

The district has not followed anybody over the years, so we borrow. These people
are real, but they are US adults, not our district. A US health survey, NHANES,
examined adults of 40 to 79 between 2005 and 2010, and public records show who
had died by the end of 2019.

Of 9,218 people with blood pressure and treatment on record,
1,221 died within 9 years of their examination. The 9-year
risk of death was 13.2%, about
13 in every 100. A further 25 were alive
when last seen, a little short of 9 years, and we count them as alive.

"Within 9 years" is part of the number. Over a hundred years, the risk of death
for these adults is 100%.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
short <- sum(cohort$died == 0 & cohort$months < 108)
c(people = nrow(cohort), dead = sum(cohort$dead))
```

    people   dead 
      9218   1221 

``` r
round(mean(cohort$dead), 3)
```

    [1] 0.132

{{% /lectures/code %}}

## When the watching is uneven

Those people were not all watched equally long. Some were examined in 2005 and
others in 2010, and watching also ends at death. Here are five, from
neighbouring rows of the file, picked because two of them died.

<figure id="fig-followup">
<img src="figures/fig-followup-1.svg" alt="Five horizontal lines from the examination, one for each person. They end after 14.5, 4.7, 13.8, 13.3, 9.7 years. The second and the fifth end in a cross, meaning death. The others end in a circle. A dashed line marks 9 years, and only the second person died before it." loading="lazy">
<figcaption>Figure 3: Five US adults from the health survey, each watched for a different time. A cross is a death, a circle means alive when last seen.</figcaption>
</figure>

Person B in <a href="#fig-followup" class="quarto-xref">Figure 3</a> was watched for under 5 years, person A for more than
14, so we add up time instead of heads. One person watched for one year is one
**person-year**, and so are two people watched for six months each. All such
time together is **person-time**. New cases divided by it give the
**incidence rate**, or **rate**.

{{% lectures/walkthrough id="3" %}}
How fast did deaths come among the five?
<!--slot-->

1.  Add up the months watched.

    174 + 56 + 166 + 160 + 116 = 672 months

2.  Turn months into years.

    672 / 12 = 56 person-years

3.  Divide the 2 deaths by the person-years.

    2 / 56 = 0.0357

4.  Say it for every 1,000 person-years.

    0.0357 × 1,000 = 35.7

{{% lectures/result %}}

These five died at a rate of 36 per 1,000
person-years. Five people show the method and nothing more.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
sum(five$months)
```

    [1] 672

``` r
years <- sum(five$months) / 12
deaths <- sum(five$died)
c(years = years, deaths = deaths,
  per_1000 = round(1000 * deaths / years, 1))
```

       years   deaths per_1000 
        56.0      2.0     35.7 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A rate is a speed, like kilometres in an hour. The 9-year risk of these five is
one in five: only person B, since person E died later. The rate uses both deaths
and every month watched. Here it is for everybody in the survey.

{{% lectures/keynumber %}}
17.3
<!--slot-->

deaths for every 1,000 person-years: 1,712 deaths in
99,161 years of watching US adults who started aged 40 to 79.

{{% /lectures/keynumber %}}

Now look back at the two centres. A village is no fixed list: babies are born,
people move in and out. So we take the number living there, times the length of
the period, as the person-time.[^1] Centre 2 had
4,523 people for a quarter of a year, about
1,127 person-years. That makes its autumn pace
55 visits per 1,000
person-years, against 76 for
centre 4, a pace that holds for that season only.

{{% lectures/deeper %}}
The formulas, what they assume, and how to report them
<!--slot-->

With \(c\) people who have the condition, \(a\) new cases, \(N\) people in all,
\(N_0\) people free of the condition at the start and \(T\) person-time:

$$\text{prevalence} = \frac{c}{N}$$

$$\text{risk} = \frac{a}{N_0}$$

$$\text{rate} = \frac{a}{T}$$

$$\text{odds} = \frac{c}{N - c}$$

A **risk** assumes that everybody was free of the outcome at the start and was
followed for the whole period, or until the outcome. People lost on the way break
this. So do deaths from other causes, when the outcome is not death. Life tables
and survival curves deal with it, as in
[Eleven Years Later](/lectures/community-epidemiology/cohort/).

A **rate** treats every person-year as alike. Ten people watched for a hundred
years and a thousand watched for one year give the same person-time and very
different deaths, so state the window, and split by age or period if the pace
changes. A rate has no upper limit of 1: it depends on the unit of time.
When the rate \(r\) is constant and nothing else removes people, the risk over a
time \(t\) is

$$1 - e^{-r t}$$

For death within 9 years, this rule, fed with the death rate over those 9
years, gives 13.1%. We counted
13.2%.

In a paper, give the count, the denominator, the time and an interval: "Within 9
years 1,221 of 9,218 adults died (risk
13.2%, 95% confidence interval
12.6% to 14.0%). Over all
follow-up the death rate was 17.3 per 1,000 person-years (95%
confidence interval 16.5 to 18.1)."
Name the case definition too.

These figures describe the people in the file. They are not weighted to stand
for the US population, and a few deaths in the public records are altered to
protect people.

{{% lectures/code %}}

``` r
r <- sum(cohort$dead) / (sum(pmin(cohort$months, 108)) / 12)
round(c(from_rate = 1 - exp(-9 * r),
        counted = mean(cohort$dead)), 3)
```

    from_rate   counted 
        0.131     0.132 

``` r
risk_ci <- binom.test(sum(cohort$dead), nrow(cohort))$conf.int
rate_ci <- poisson.test(sum(cohort$died),
                        years_all / 1000)$conf.int
round(100 * risk_ci, 1)
```

    [1] 12.6 14.0
    attr(,"conf.level")
    [1] 0.95

``` r
round(rate_ci, 1)
```

    [1] 16.5 18.1
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So we have a share for what people have and a speed for what arrives, and the two
can move apart.

{{% lectures/code %}}

``` r
five <- cohort[3:7, c("months", "died")]
five
```

      months died
    3    174    0
    4     56    1
    5    166    0
    6    160    0
    7    116    1

``` r
five$who <- factor(LETTERS[1:5], LETTERS[5:1])
five$end <- ifelse(five$died == 1, "Died", "Alive")
ggplot(five, aes(months / 12, who)) +
  geom_segment(aes(x = 0, xend = months / 12, yend = who),
               linewidth = 1.2, colour = "#0f7981") +
  geom_vline(xintercept = 9, linetype = "dashed") +
  geom_point(aes(shape = end), size = 4, stroke = 1.4,
             colour = "#161c26") +
  scale_shape_manual(values = c(Alive = 1, Died = 4),
                     name = NULL) +
  scale_x_continuous(breaks = c(0, 3, 6, 9, 12, 15)) +
  labs(x = "Years since the examination", y = "Person") +
  theme(panel.grid.major.y = element_blank())
```

{{% lectures/then %}}
How fast did deaths come among the five?
{{% /lectures/then %}}

``` r
years_all <- sum(cohort$months) / 12
rate <- 1000 * sum(cohort$died) / years_all
round(c(deaths = sum(cohort$died), person_years = years_all,
        per_1000 = rate), 1)
```

          deaths person_years     per_1000 
          1712.0      99161.4         17.3 

{{% lectures/then %}}
The formulas, what they assume, and how to report them
{{% /lectures/then %}}
{{% /lectures/code %}}

## A slow drain fills the tub

Picture a bathtub. The tap is new cases, the water is everybody ill now, and the
drain is the two ways out, recovery and death. Water stands high when the tap
runs hard, or when the drain is slow.

Here are two invented illnesses. Each brings one new patient a month. One lasts
a month, the other six.

<figure id="fig-duration">
<img src="figures/fig-duration-1.svg" alt="Two panels of horizontal lines, one line for each patient, set out by the month the illness begins. In the upper panel the lines are one month long, and a line marking 1 July crosses one of them. In the lower panel the lines are six months long, and the same mark crosses six." loading="lazy">
<figcaption>Figure 4: Both illnesses bring one new patient a month. On 1 July one person has the short illness and six have the long one. Invented example.</figcaption>
</figure>

<a href="#fig-duration" class="quarto-xref">Figure 4</a> has the same tap twice. When new cases and their length hold
steady, the number ill at one time is the new cases each month times the months
each lasts.

Our lists do not say when anybody got better. Suppose a bout of watery diarrhoea
lasts 5 days, a figure we assume. Then of centre 2's 62 patients in 91
days, only about 3 were ill on an average day, and a
one-day survey would hardly meet them. Hypertension lasts for years, so it
piles up.

Here is the trap. A treatment that keeps patients alive without curing them
raises the prevalence, although no more people fall ill. A disease that kills
within days can stay rare while many catch it. A rising prevalence alone does
not show that more people are falling ill.

{{% lectures/deeper %}}
Prevalence from incidence and duration
<!--slot-->

In a **steady state**, as many people enter the ill group as leave it: the rate
of new cases, the average length of the illness and the population all stay the
same. With \(P\) the prevalence, \(I\) the incidence rate among those not ill
and \(D\) the average duration:

$$\frac{P}{1 - P} = I \times D$$

The left side is the odds of being ill. When the condition is rare,
\(1 - P\) is close to 1, and then

$$P \approx I \times D$$

Use the same unit of time in \(I\) and <span class="lc-nowrap">\(D\).</span> The rule fails when things are
changing, quickly as in an outbreak or after a new treatment, or slowly as a
population ages.

{{% /lectures/deeper %}}

So ask of any figure in a report which of the two it is.

{{% lectures/takeaway %}}

Prevalence is how much water is in the tub. Incidence is how fast the tap runs.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
kinds <- c("Lasts 1 month: 1 ill on 1 July",
           "Lasts 6 months: 6 ill on 1 July")
starts <- seq(-5.5, 11.5) # one new patient a month
tub <- data.frame(
  start = rep(starts, 2),
  months = rep(c(1, 6), each = length(starts)),
  kind = factor(rep(kinds, each = length(starts)), kinds))
tub$end <- tub$start + tub$months
tub <- tub[tub$end > 0, ]
tub$patient <- ave(tub$start, tub$kind, FUN = rank)
tub$on <- tub$start <= 6 & tub$end > 6
ggplot(tub, aes(y = patient, colour = on)) +
  geom_segment(aes(x = pmax(start, 0), xend = pmin(end, 12),
                   yend = patient, linewidth = on)) +
  geom_vline(xintercept = 6, linetype = "dashed") +
  facet_wrap(~kind, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("#8b9097", "#8a4b00"),
                      guide = "none") +
  scale_linewidth_manual(values = c(1, 2.6), guide = "none") +
  scale_x_continuous(breaks = c(0, 3, 6, 9, 12),
    labels = c("1 Jan", "1 Apr", "1 Jul", "1 Oct", "31 Dec")) +
  labs(x = NULL, y = "Patients") +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## Odds, the same fact as a bet

Instead of dividing those with a condition by everybody, we can divide them by
those without it.

In the district, 6,699 adults have hypertension and 13,700
do not. The **odds** are 6,699 / 13,700 =
0.49, about one adult with it for every two without.
A share of one in three and odds of one to two describe the same people.

For rare things the two nearly agree, since "everybody" and "everybody without
it" are almost the same crowd. Had centre 2's 62 visits been that many
different people, the share would be 0.0137 and the odds
0.0139.
[Twice the Risk of What?](/lectures/community-epidemiology/association/) compares odds
between groups.

{{% lectures/code %}}

``` r
with_it <- sum(district$high)
without <- sum(!district$high)
c(with = with_it, without = without)
```

       with without 
       6699   13700 

``` r
round(with_it / without, 2)
```

    [1] 0.49

{{% /lectures/code %}}

## What to write on the slip

Each measure is one count divided by something.

{{% lectures/table %}}
<div class="table-scroll">

| Measure    | Divide                  | By                             |
|:-----------|:------------------------|:-------------------------------|
| Prevalence | people who have it      | all the people                 |
| Risk       | new cases in a set time | people free of it at the start |
| Rate       | new cases               | person-time watched            |
| Odds       | people with it          | people without it              |

</div>
<!--slot-->
Four ways to divide a count.
{{% /lectures/table %}}

So the health officer gets this back. From September to November 2022, centre 4
saw 19 patients with watery diarrhoea per 1,000 people and
centre 2 saw 14, about 1.4 times as many.
With counts this small they may not truly differ. These are visits, not all
illness, and the data are simulated.

The health officer frowns. "You divide by people as if they were all alike. What
if one place simply has older people than another?" Age changes who falls ill
and who dies. How to compare fairly is the next chapter,
[Old Is Not Sick](/lectures/community-epidemiology/standardisation/).

[^1]: Vandenbroucke, J. P., & Pearce, N. (2012). Incidence rates in dynamic
    populations. *International Journal of Epidemiology*, 41(5), 1472-1479.
    <https://doi.org/10.1093/ije/dys142>
