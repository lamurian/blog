---
title: The Pilot That Never Grew Up
description: >-
  A simulated province takes a program from five pilot places to 115 of its 120,
  and what reaches the shared computers drops from the pilot's figure. Counting
  from the day each place joined, and comparing places alike, shows why, and
  what to settle before the next group starts.
date: 2024-04-20T00:00:00.000Z
weight: 160
tags:
  - digital-health
  - implementation
  - simulation
  - r
params:
  kind: lecture
---


It worked beautifully in five places. The director has the figure to prove it:
over two years, 86% of the visits in the pilot places
reached the **platform**, the computers and services that all the province's
programs share. "Now the same," says the director, "in the other
115."

The [last chapter](/lectures/digital-health/ownership/) could pay for five
places. Suppose the money for all 120 has been found. The engineer
asks who answers the telephone when twenty-three places switch on in one morning.
The doctor asks whether a patient at the hundredth place gets what one at the
first got.

The province is invented, and every figure about it here is **simulated**: made
by a computer from rules we chose.

{{% lectures/code %}}

``` r
rollout <- read.csv("../files/rollout.csv")    # simulated
places <- read.csv("../files/facilities.csv")  # simulated
rollout$month <- as.Date(rollout$month)
rollout$m <- match(rollout$month, sort(unique(rollout$month)))
places$wave <- rollout$wave[!duplicated(rollout$facility)]

# Connected months only. since = 1 is the month of joining.
on <- subset(rollout, connected == 1)
joined <- tapply(on$m, on$facility, min)
on$since <- on$m - joined[as.character(on$facility)] + 1

# Shares of visits sent in connected places, wave by wave
of_wave <- function(d) with(d,
  tapply(sent, wave, sum) / tapply(visits, wave, sum))
whole <- of_wave(on)
```

{{% /lectures/code %}}

## Five places, then a wave every three months

Five places join in January 2022. This is the **pilot**, a small first trial. The
other 115 follow from July 2022 in five groups of 23, one group
every three months. The groups are called **waves**, and we count the pilot as the
first. A project team stays beside each new place for its first three months and
then moves on.

Each month the province counts a place's visits, the visits **sent** (their record
reached the platform) and the calls for help. A place that is on the platform is
**connected**. Before that, the count of visits sent is left empty. Empty is not
zero: a zero would be a connected place that sent nothing. The patients were seen
either way.

By July 2023, 115 places have joined. The remaining
5 have no network at all and never do.

<figure id="fig-calendar">
<img src="figures/fig-calendar-1.svg" alt="Two panels over 24 months. Above, a solid line for the share of visits sent in connected places starts near 95 per cent and falls in steps to about 62. A dashed line for the share of all visits starts near 3 per cent, climbs with each wave, peaks near 66 and ends near 60. Below, bars of calls for help jump at each new wave and fall in the months after, reaching about 300." loading="lazy">
<figcaption>Figure 1: Simulated. Above, the share of visits that reached the platform, counted two ways. Below, calls for help, with a dotted line where each of waves 2 to 6 starts.</figcaption>
</figure>

<a href="#fig-calendar" class="quarto-xref">Figure 1</a> has two lines for two questions. How well do the connected places
send, and how much of the province's care can the platform see? At the end of
2022 the answers were 76% and
34%.

{{% lectures/walkthrough id="1" %}}
What share of visits reached the platform in December 2023?
<!--slot-->

1.  Count the visits in all 120 places that month, and then in the
    connected ones alone.

    205,497 and 198,222

2.  Count the visits that reached the platform.

    123,466

3.  Divide by the visits in connected places.

    123,466 / 198,222 = 62%

4.  Divide by all visits.

    123,466 / 205,497 = 60%

{{% lectures/result %}}

The connected places sent 62% of their visits, and the
platform saw 60% of all visits in the province.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
dec <- subset(rollout, month == as.Date("2023-12-01"))
made <- sum(dec$visits)
there <- sum(dec$visits[dec$connected == 1])
sent <- sum(dec$sent, na.rm = TRUE)
c(sent = sent, of_connected = sent / there, of_all = sent / made)
```

            sent of_connected       of_all 
    1.234660e+05 6.228673e-01 6.008166e-01 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The two are close by now, since few visits happen in the missing places. Still, say aloud
what each share is divided by.

{{% lectures/keynumber %}}
60%
<!--slot-->

of all visits in the invented province reached the platform in December 2023,
with every place that could join connected.

{{% /lectures/keynumber %}}

What kind of places made the pilot's promise?

{{% lectures/code %}}

``` r
monthly <- aggregate(cbind(sent, visits, calls) ~ month, on, sum)
monthly$everywhere <- as.vector(tapply(rollout$visits,
                                       rollout$month, sum))
monthly$connected <- monthly$sent / monthly$visits
monthly$all <- monthly$sent / monthly$everywhere
year_one <- monthly[12, ]
```

``` r
library(ggplot2)
top <- "Visits sent (%)"
low <- "Calls for help a month"
panel <- function(x) factor(x, c(top, low))
lines <- rbind(
  data.frame(month = monthly$month, y = 100 * monthly$connected,
             of = "connected", panel = panel(top)),
  data.frame(month = monthly$month, y = 100 * monthly$all,
             of = "all", panel = panel(top)))
bars <- data.frame(month = monthly$month, y = monthly$calls,
                   panel = panel(low))
starts <- as.Date(c("2022-07-01", "2022-10-01", "2023-01-01",
                    "2023-04-01", "2023-07-01"))
waves <- data.frame(x = starts - 15, panel = panel(low))
words <- data.frame(
  month = as.Date(c("2022-01-01", "2023-01-01")), y = c(116, 14),
  of = c("connected", "all"), panel = panel(top),
  label = c("of visits in connected places", "of all visits"))
ggplot(lines, aes(month, y)) +
  geom_vline(data = waves, aes(xintercept = x),
             linetype = "dotted", colour = "#484d54") +
  geom_col(data = bars, width = 24) +
  geom_line(aes(colour = of, linetype = of), linewidth = 1.1) +
  geom_text(data = words, aes(label = label, colour = of),
            hjust = 0, lineheight = 0.9) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c(connected = "#0f7981",
                                 all = "#8a4b00")) +
  scale_linetype_manual(values = c(connected = "solid",
                                   all = "longdash")) +
  scale_x_date(breaks = as.Date(c("2022-01-01", "2022-07-01",
                                  "2023-01-01", "2023-07-01")),
               date_labels = "%b\n%Y") +
  scale_y_continuous(limits = c(0, NA), breaks = function(l)
    if (l[2] > 200) 0:3 * 100 else 0:4 * 25) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none")
```

{{% lectures/then %}}
What share of visits reached the platform in December 2023?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The first five were chosen well

Asked to pick five places for a trial, most people pick five where it can work.
Nobody finds faults in a program while waiting for the power to come back. The
choice is sensible, and it makes the pilot a poor forecast.

{{% lectures/table %}}
<div class="table-scroll">

| Wave     | Places | Fixed line | 20+ hours of power |
|:---------|-------:|-----------:|-------------------:|
| 1, pilot |      5 |          5 |                  5 |
| 2        |     23 |         14 |                 21 |
| 3        |     23 |         12 |                 18 |
| 4        |     23 |         14 |                 14 |
| 5        |     23 |         11 |                  7 |
| 6        |     23 |         12 |                  2 |

</div>
<!--slot-->
Simulated: the ground under each wave, power in hours a day.
{{% /lectures/table %}}

All five pilot places have the line and the hours. In the last wave only 2 places
have the hours. In the pilot 52% of
the staff were trained, in the last wave 31%. How to tell
whether a place is ready is the subject of
[No Power, No Record](/lectures/digital-health/ground/).

A review of how new ways of working travel puts it in one line: what works smoothly in one setting "will operate
awkwardly (or not at all)" in another.[^1]

{{% lectures/code %}}

``` r
places$good <- places$network == "fixed" & places$power >= 20
ground <- aggregate(cbind(n = 1, fixed = network == "fixed",
  long = power >= 20) ~ wave, places, sum)
ground
```

      wave  n fixed long
    1    1  5     5    5
    2    2 23    14   21
    3    3 23    12   18
    4    4 23    14   14
    5    5 23    11    7
    6    6 23    12    2

``` r
trained <- with(places,
  tapply(trained, wave, sum) / tapply(staff, wave, sum))
```

{{% /lectures/code %}}

## Count from the day each place joined

The director compares the waves. Over all their connected months the pilot
places sent 86% of their visits, and waves 2 to 6 between
65% and 74%. "The later ones did
not try as hard."

The comparison is unfair twice over. The places differ, and so does their time on
the platform: 24 months for the pilot, six for the last wave.

Parents compare children's heights at the same age, not on the same date. We can
do the same and count each place's months from the day it joined.

<figure id="fig-since">
<img src="figures/fig-since-1.svg" alt="Six lines of the share of visits sent against months since joining. All are flat and high for three months, drop sharply in the fourth, then sink slowly. The pilot runs highest, from about 95 down to 80 per cent over 24 months. Waves 2 to 6 run lower and each stops sooner: wave 6 after six months, near 53 per cent." loading="lazy">
<figcaption>Figure 2: Simulated. The share of visits sent in connected places, by months since joining. The team leaves after the third month.</figcaption>
</figure>

In <a href="#fig-since" class="quarto-xref">Figure 2</a> every line has the same shape. With the team beside them, places
send 84% of their visits. In the fourth month, alone, they send
68%. Then the share sinks slowly. Waves 2 to 4, which all have a
year behind them, go from 71% in the fourth month to
66% in the twelfth. The pilot goes from
88% to 80% in the twenty-fourth.

Each line stops where the calendar ran out, which sets a trap. Lump all
connected places together and month 18 shows 66%,
month 19 shows 82%, because only the five pilot places
have been in that long. Compare groups only over months
that all of them have had.

{{% lectures/code %}}

``` r
since <- aggregate(cbind(sent, visits) ~ since + wave, on, sum)
since$share <- since$sent / since$visits
together <- with(on, tapply(sent, since, sum) /
                     tapply(visits, since, sum))
early <- with(subset(on, since <= 3), sum(sent) / sum(visits))
fourth <- with(subset(on, since == 4), sum(sent) / sum(visits))
# Waves 2 to 4 all have a full year behind them.
year <- with(subset(on, wave %in% 2:4),
  tapply(sent, since, sum) / tapply(visits, since, sum))
pilot <- since$share[since$wave == 1]
```

``` r
since$group <- ifelse(since$wave == 1, "pilot", "later")
ends <- since[!duplicated(since$wave, fromLast = TRUE), ]
ends$label <- ifelse(ends$wave == 1, "pilot", ends$wave)
ggplot(since, aes(since, 100 * share, group = wave,
                  colour = group)) +
  geom_vline(xintercept = 3.5, linetype = "dotted",
             colour = "#484d54") +
  geom_line(linewidth = 0.9) +
  geom_point(data = ends, size = 2.5) +
  geom_text(data = ends, aes(label = label),
            vjust = ifelse(ends$wave == 1, -1.3, -0.7)) +
  annotate("text", x = 4, y = 100, hjust = 0,
           label = "team gone", colour = "#484d54") +
  scale_colour_manual(values = c(pilot = "#0f7981",
                                 later = "#8a4b00")) +
  scale_x_continuous(breaks = c(1, 4, 6, 12, 18, 24),
                     expand = expansion(add = c(0.5, 1.5))) +
  scale_y_continuous(limits = c(50, 101)) +
  labs(x = "Months since joining", y = "Visits sent (%)") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## Alike, the waves look much the same

All six waves have had months 4 to 6, without the team. Over those months the
waves still differ, and wave 6 looks worst. Before anyone visits it with a stern
face, we compare places with places like them. We call a place well supplied if it has a fixed line and 20 or more hours of
mains power.

{{% lectures/walkthrough id="2" %}}
How much of wave 6's poor showing is its ground?
<!--slot-->

1.  All places, months 4 to 6. Wave 2 and wave 6 sent these shares.

    71% and 54%

2.  Count the well supplied places in each.

    13 of 23, and
    2 of 21

3.  Among the other places, compare wave 2 with wave 6.

    59% and 53%

4.  Among the well supplied places, compare them again.

    75% and 82%

{{% lectures/result %}}

The gap of 17 points shrinks to
6 among the other places, and turns
round among the well supplied, where wave 6 has only two. Most of it was the
ground.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
later <- subset(on, since %in% 4:6)
later$good <- places$good[later$facility]
alike <- aggregate(cbind(sent, visits) ~ wave + good, later, sum)
alike$share <- alike$sent / alike$visits
alike$n <- aggregate(facility ~ wave + good, later,
  function(x) length(unique(x)))$facility
alike[c("wave", "good", "n", "share")]
```

       wave  good  n     share
    1     2 FALSE 10 0.5943242
    2     3 FALSE 12 0.5453122
    3     4 FALSE 14 0.6558543
    4     5 FALSE 16 0.6464286
    5     6 FALSE 19 0.5328539
    6     1  TRUE  5 0.8787662
    7     2  TRUE 13 0.7517786
    8     3  TRUE 11 0.7502002
    9     4  TRUE  9 0.7620688
    10    5  TRUE  4 0.7116532
    11    6  TRUE  2 0.8201794

``` r
both <- of_wave(later)
```

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Two places are too few to praise anybody. <a href="#fig-alike" class="quarto-xref">Figure 3</a> shows every wave.

<figure id="fig-alike">
<img src="figures/fig-alike-1.svg" alt="Points for six waves. Well supplied places: the pilot near 88 per cent with 5 places, waves 2 to 4 near 75 or 76, wave 5 near 71 with 4 places, wave 6 near 82 with 2 places. The other places in waves 2 to 6 lie much lower, between about 53 and 66 per cent." loading="lazy">
<figcaption>Figure 3: Simulated. Share of visits sent in months 4 to 6 after joining, well supplied places apart from the rest. The number at a point counts its places.</figcaption>
</figure>

What did the later waves do worse, then? Not much that these counts can show.
Among well supplied places, waves 2 to 4 are nearly level. The others vary more,
in no steady order, and "the rest" is a wide group: its typical place in wave 6
has far fewer hours of power than in wave 2. Each later wave reached further from
the capital.

The pilot is another matter. Its places stand 13 points above the well supplied places of wave 2, on the same kind
of ground. The counts cannot say why. Do not expect the next wave to get those
points free.

{{% lectures/takeaway %}}

Before saying a later group did worse, compare places alike, at the same number
of months after joining.

{{% /lectures/takeaway %}}

A low share is also no verdict on the people in a place. A nurse at the end of a
bad line can do everything right.

{{% lectures/deeper %}}
What we had built into the province
<!--slot-->

We wrote this province, so we can look up what a real one never tells. What a
place sends depends on its hours online, its share of trained staff, whether it
has a technician, and some luck of its own. The team lifts it for three months.
After that it sinks a little every month. The pilot places get an extra lift
beyond their ground. Waves 2 to 6 have no rule of their own.

The well supplied split is a rough stand-in for these: it uses the line and the
power, which act through the hours online, and leaves out training and the
technician. It was still enough to remove most of the gap.

{{% /lectures/deeper %}}
{{% lectures/deeper %}}
One big share, or the middle place?
<!--slot-->

All our shares add up visits first and divide afterwards, so a busy hospital
counts for more than a small clinic.

In December 2023 the middle connected place, the **median**, sent
59%. A quarter sent less than
48%, a quarter more than
71%. Hospitals sent 73%
and the others 57%. A share of visits answers how much
care the platform sees. For how a typical place is doing, take the median.

{{% lectures/code %}}

``` r
here <- subset(dec, connected == 1)
rate <- here$sent / here$visits
round(quantile(rate, c(0.25, 0.5, 0.75)), 2)
```

     25%  50%  75% 
    0.48 0.59 0.71 

``` r
big <- places$kind[here$facility] == "hospital"
of <- function(d) sum(d$sent) / sum(d$visits)
round(c(hospitals = of(here[big, ]), others = of(here[!big, ])), 2)
```

    hospitals    others 
         0.73      0.57 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
alike$ground <- factor(ifelse(alike$good, "well supplied",
  "the rest"), c("well supplied", "the rest"))
alike$x <- factor(ifelse(alike$wave == 1, "pilot", alike$wave),
                  c("pilot", 2:6))
ggplot(alike, aes(x, 100 * share, colour = ground,
                  shape = ground)) +
  geom_point(size = 4) +
  geom_text(aes(label = n, vjust = ifelse(good, -1, 2)),
            show.legend = FALSE) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_y_continuous(limits = c(45, 95)) +
  labs(x = "Wave", y = "Visits sent (%)", colour = NULL,
       shape = NULL)
```

{{% lectures/then %}}
One big share, or the middle place?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The telephone sets the speed

The bars in <a href="#fig-calendar" class="quarto-xref">Figure 1</a> jump with every wave. There were
34 calls in the first month and 312 in
July 2023, when the last wave joined. A new place calls about
9 times in its first month and about once
a month by its sixth.

{{% lectures/walkthrough id="3" %}}
What if every place had joined on the same day?
<!--slot-->

1.  A new place calls about 9 times in its first month.

2.  A wave of 23 new places brings about

    23 × 9 = 207

3.  All 115 places at once would bring about

    115 × 9 = 1,035

{{% lectures/result %}}

That is more than three times our busiest month, 312 calls,
and it assumes that nobody who gets no answer rings twice.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
round(tapply(on$calls, on$since, mean)[1:6], 1)
```

      1   2   3   4   5   6 
    8.9 5.4 3.2 2.0 1.4 1.0 

``` r
first <- round(mean(on$calls[on$since == 1]))
joining <- length(unique(on$facility))
c(wave = 23 * first, everyone = joining * first,
  busiest = max(monthly$calls))
```

        wave everyone  busiest 
         207     1035      312 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So the size of a wave is set by how many new places the help desk and the team can
carry on top of the old ones, whatever date the plan says. How many people that takes is worked out in
[The Engineer Goes on Holiday](/lectures/digital-health/team/).

A quiet telephone is not proof that all is well, since the share sent sinks as
the calls fall. People may have learnt, or given up and gone back to paper.
Somebody has to go and look. What one desk does with a new system, and why, is in
[The System Nobody Used](/lectures/interoperability/adoption/).

## Others have been here

The complaint has a name, **pilotitis**: one small project after another shows
that it works, and none becomes part of the service. A study of reporting systems
in China and Uganda finds the frustration clearest in Uganda's government, which
in 2012 halted new projects of this kind and demanded that later ones work with
other systems, keep going and follow the ministry's rules.[^2]

One system that did grow in Uganda, mTrac, let health workers send weekly reports by
text message. By March 2013 it was in every government health facility in all 112
districts. Yet the reporting rate of one weekly form was around 50% in the first
week of 2015, and 68% by December 2015. "National" can describe where a system is
installed or how much comes out of it. Ask which was counted.

Advice on growing, gathered from cases presented at a meeting in Ghana, sounds
familiar: meet a real need, train and support people, keep it simple, find
lasting money, check for network and electricity.[^3] It is experience,
not a test of what works. The World Health Organization's MAPS toolkit lets a
project that uses mobile phones score its own readiness to grow.[^4]

{{% lectures/deeper %}}
Spread, scale-up, and three ways of thinking about them
<!--slot-->

Greenhalgh and Papoutsi call copying something to a new place **spread**, and
dealing with what full size demands of the whole system **scale-up**, while adding
that one blurs into the other. Our waves needed both.

They describe three ways of thinking. One defines the change, tries it small and
repeats it step by step. A second treats the health system as something whose
parts keep adjusting to each other, so that surprises are expected and the plan
changes. A third asks what people do and why. Their rule of thumb is that the
larger, more ambitious and more contested the challenge, the more the last two
are needed beside the first, or instead of it.

{{% /lectures/deeper %}}

## Before the next wave

The engineer would settle three things before anything is switched on.

First, a short readiness list for every place in the wave.

- Power and line measured on site.
- Staff trained shortly before the start.
- Somebody to ring, and enough of them for the whole wave.
- [Paper forms](/lectures/digital-health/reliability/) for the day it stops.
- Money for its [fifth year](/lectures/digital-health/ownership/).

Second, a **stop rule**: a sentence, written before the wave starts, that says
what would hold the next one back, who decides, and what happens then. An invented
example: the next wave waits unless the last one, in its first month without the
team, sends at least 70 of every 100 visits.

In that month wave 2 sent 72% and wave 3
66%, so the rule would have held wave 4 back. In fact the
timetable left no room for it. From the third wave on, each started before the
one before it had spent a single month alone, because the team's stay was as long
as the gap between waves.

We chose 70 after seeing the figures, which is the one thing a stop rule forbids.
One line for all places would also stop the waves that reach poorer ones. Set it
by kind of place, and let "stop" mean repair, not leaving them out.

Third, three numbers to watch for each wave, weekly, though our file only counts
by the month.

{{% lectures/table %}}
<div class="table-scroll">

| Number               | Divided by                 | Dec 2023 |
|:---------------------|:---------------------------|---------:|
| Places connected     | all places                 |      96% |
| Visits sent          | visits in connected places |      62% |
| Sent visits complete | visits sent                |      74% |

</div>
<!--slot-->
Simulated: what to watch, and what each share is divided by.
{{% /lectures/table %}}

**Complete** means that every field of a sent visit is filled in, since a visit
can arrive half empty. Reports that never arrive are followed in
[Typed Again Every Monday](/lectures/interoperability/aggregate/).

Why not in 120? The five stood on better ground and had something more. The share
sank when the team left, and the waves came faster than anyone could learn from
them.

The director remarks that surely others have done this for a whole country. They
have. What did they learn? That is
[Six Roads to One Record](/lectures/digital-health/countries/).

{{% lectures/code %}}

``` r
alone <- of_wave(subset(on, since == 4))
round(alone, 2)
```

       1    2    3    4    5    6 
    0.88 0.72 0.66 0.73 0.66 0.55 

``` r
complete <- sum(dec$complete, na.rm = TRUE) / sent
round(c(connected = mean(dec$connected), sent = sent / there,
        complete = complete), 2)
```

    connected      sent  complete 
         0.96      0.62      0.74 

{{% /lectures/code %}}

[^1]: Greenhalgh T, Papoutsi C (2019). Spreading and scaling up
    innovation and improvement. *BMJ*. <https://doi.org/10.1136/bmj.l2068>

[^2]: Huang F, Blaschke S, Lucas H (2017). Beyond pilotitis: taking digital
    health interventions to the national level in China and Uganda.
    *Globalization and Health*. <https://doi.org/10.1186/s12992-017-0275-z>

[^3]: Labrique AB, Wadhwani C, Williams KA, et al. (2018). Best practices
    in scaling digital health in low and middle income countries. *Globalization
    and Health*. <https://doi.org/10.1186/s12992-018-0424-z>

[^4]: World Health Organization (2015). *The MAPS toolkit: mHealth assessment
    and planning for scale*. <https://www.who.int/publications/i/item/9789241509510>
