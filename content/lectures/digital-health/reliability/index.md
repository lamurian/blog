---
title: Ninety-Nine Per Cent
description: >-
  A promise of 99% sounds high until it is turned into hours. A simulated year
  of stops shows why the hour of a stop, the way of counting and the plan for
  paper matter as much as the number.
date: 2024-02-17T00:00:00.000Z
weight: 70
tags:
  - digital-health
  - reliability
  - simulation
  - r
math: true
params:
  kind: lecture
---


A draft agreement for running the province's platform lies on the table, and the
director has found the line about reliability. The platform will be available 99%
of the time. The director reads the figure twice with pleasure, since 99 out of
100 was a very good mark at school.

The engineer is already reaching for a calculator. "Ninety-nine per cent of
what?" The doctor, thinking of the waiting room, asks when the other one in a
hundred would fall.

Checking figures of this kind is your work at the heart clinic in the capital.
The **platform** in question is the set of shared computers and services behind
every program of this invented province, and
[the ministry's daily records](/lectures/digital-health/landscape/) would pass through it. Our list of every time it stopped in 2023 is
**simulated**, made by rules that we chose. For each stop it gives the day and
hour, the minutes it lasted, the cause, and how long the team took to hear of it.

## Turn the per cent into hours

"99% up" sounds like nearly always. It allows one part in a hundred to be
missing, which would hardly matter on a bus ride. Over a whole year the missing
part needs a plan.

{{% lectures/walkthrough id="1" %}}
What does 99% allow in a year, and did the platform stay inside it?
<!--slot-->

1.  The hours in a year:

    365 × 24 = 8,760

2.  A promise of 99% leaves 1 in 100 for stops.

    8,760 / 100 = 87.6 hours

3.  That is, in days,

    87.6 / 24 = 3.65

4.  Our 44 stops add up to 4,422 minutes.

    4,422 / 60 = 73.7 hours

5.  Take their share away from 100.

    100 - 100 × 73.7 / 8,760 = 99.16%

{{% lectures/result %}}

The platform was up 99.16% of 2023. The promise of 99% was kept, with
13.9 hours to spare.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The share of the time that a service works is called its **availability**.

{{% lectures/keynumber %}}
3.65 days
<!--slot-->

a year is what a promise of 99% allows a service to be down.

{{% /lectures/keynumber %}}

People who run large services count the nines, and each extra nine cuts the time
allowed to a tenth.

{{% lectures/table %}}
<div class="table-scroll">

| Promise | Down in a year | Down in 30 days |
|:--------|---------------:|----------------:|
| 99%     |      3.65 days |       7.2 hours |
| 99.9%   |      8.8 hours |      43 minutes |
| 99.99%  |     53 minutes |       4 minutes |

</div>
<!--slot-->
Time that each promise allows a service to be down.
{{% /lectures/table %}}

Nines are bought with spare machines and people awake at night.
Engineers at Google write that one more step in reliability may cost a hundred
times more than the step before, and that 100% is probably never the right
target.[^1] At the desk the nurse needs power, line and platform at once, and
chances multiply.
Three independent parts at 99% give about 97%
([why they multiply](/lectures/interoperability/exchange/)).

{{% lectures/code %}}

``` r
stops <- read.csv("../files/outages.csv")
year <- 365 * 24                      # hours
allowed <- year * (100 - 99) / 100    # hours a promise of 99% allows
down <- sum(stops$minutes) / 60       # hours the platform was down
up <- 100 * (1 - down / year)         # % of the year it was up
round(c(allowed = allowed, down = down, up = up), 2)
```

    allowed    down      up 
      87.60   73.70   99.16 

``` r
promise <- c(99, 99.9, 99.99)
hours_year <- year * (100 - promise) / 100
round(rbind(year = hours_year, month = hours_year * 30 / 365), 2)
```

          [,1] [,2] [,3]
    year  87.6 8.76 0.88
    month  7.2 0.72 0.07

{{% /lectures/code %}}

## One long stop or forty short ones

Our platform passed. Yet the same 99.16% can be cut into very different
shapes. It could be one stop of just
over 3 days. It could be 44 stops of about
100 minutes each. It could be a stop of
12 minutes every single day.

At the desk these are three different years. A short daily stop lengthens the
queue and teaches the staff to keep private notes, just in case. After three
days in one piece, results have piled up and yesterday's patients cannot be
looked up. <a href="#fig-year" class="quarto-xref">Figure 1</a> shows the shape that our invented year took.

<figure id="fig-year">
<img src="figures/fig-year-1.svg" alt="A scatter of 44 marks, one for each stop, with the date along the bottom and the hour of the day up the side. Marks lie all over the year, more of them between eight in the morning and five in the afternoon. The largest is at eight in the evening in April, an expired certificate. Three triangles near nine and ten in the morning, in August, October and December, are stops from too many requests." loading="lazy">
<figcaption>Figure 1: Every stop of the simulated year, by date and by the hour it began. Larger marks are longer stops, and the shaded hours are from eight to five.</figcaption>
</figure>

Half the stops were over within 66 minutes.
The ten longest made 58% of all the
stopped time. The longest of all, 640 minutes, came from an
**expired certificate**: the electronic pass by which two computers trust each
other ran past its last valid day.

{{% lectures/code %}}

``` r
library(ggplot2)
stops$day <- as.Date(stops$date)
stops$full <- ifelse(stops$cause == "too many requests",
                     "too many requests", "any other cause")
ggplot(stops, aes(day, hour)) +
  annotate("rect", xmin = as.Date("2023-01-01"),
           xmax = as.Date("2023-12-31"), ymin = 8, ymax = 17,
           fill = "#161c26", alpha = 0.07) +
  geom_point(aes(size = minutes, colour = full, shape = full),
             alpha = 0.85) +
  annotate("text", x = as.Date("2023-01-01"), y = 24.6, hjust = 0,
           label = "expired certificate") +
  annotate("segment", x = as.Date("2023-04-01"), y = 23.4,
           xend = as.Date("2023-04-15"), yend = 21) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_size_area(max_size = 9, breaks = c(10, 100, 600)) +
  scale_x_date(breaks = as.Date(paste0("2023-", c("01", "04",
               "07", "10"), "-01")), date_labels = "%b") +
  scale_y_continuous(breaks = 0:4 * 6, limits = c(0, 25),
                     labels = paste0(0:4 * 6, ":00")) +
  labs(x = NULL, y = "Hour the stop began", colour = NULL,
       shape = NULL, size = "Minutes") +
  guides(colour = guide_legend(order = 1),
         shape = guide_legend(order = 1)) +
  theme(legend.box = "vertical", legend.margin = margin(0, 0, 0, 0))
```

``` r
longest <- sort(stops$minutes, decreasing = TRUE)
c(median = median(stops$minutes), longest = longest[1],
  share_of_ten = round(100 * sum(longest[1:10]) / sum(longest)))
```

          median      longest share_of_ten 
            65.5        640.0         58.0 

{{% /lectures/code %}}

## Three at night and ten in the morning

The doctor's question was about the hour. Stops that began between eight in the morning
and five in the afternoon hold
2,441 of the
4,422 minutes, and a minute lost then meets a full waiting
room.

To weigh the stops we borrow a second simulated file: the **requests** that the
platform receives in each hour of 2023. A request is one thing asked of it, such
as opening a record or saving a visit. We read the file as the requests that
would have come, stop or no stop.

An average day of that file has 3,293 requests in the hour
from ten in the morning, and 36 in the hour from three at
night. Now take two stops of our year.

{{% lectures/walkthrough id="2" %}}
Which stop hurt more, the long one or the morning one?
<!--slot-->

1.  The certificate stopped the platform at eight in the evening, for
    640 minutes. On 2 October at nine in the morning, too many
    requests stopped it for 115.

    640 / 115 = 5.6

2.  The night stop covered ten whole hours, with 648
    requests between them, and 40 minutes of an hour with 152
    requests.

    648 + 152 × 40 / 60 = 749

3.  The morning stop covered the hour from nine, with 15,047 requests,
    and 55 minutes of one with 11,032.

    15,047 + 11,032 × 55 / 60 = 25,160

4.  Compare the two.

    25,160 / 749 = 34

{{% lectures/result %}}

The night stop was 5.6 times as long. The
morning stop met 34 times as many
requests.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
night <- stops[stops$cause == "expired certificate", ]
morning <- stops[stops$date == "2023-10-02", ]
rbind(night, morning)[, c("date", "hour", "minutes", "requests")]
```

             date hour minutes   requests
    17 2023-04-19   20     640   749.3333
    33 2023-10-02    9     115 25159.6667

``` r
# The hours of requests that each stop touched
at <- function(stop) which(load$from == stop$from)
evening <- load$requests[at(night) + 0:10]
rush <- load$requests[at(morning) + 0:1]
evening
```

     [1] 142 192  58  40  35  37  30  24  50  40 152

``` r
rush
```

    [1] 15047 11032

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Do the same for all 44 stops and add up. By the clock the platform
was up 99.16% of the year. Counted in requests, it was there for only
98.6% of them. The promise of 99% is kept by one count and broken
by the other. Google, for its worldwide services, counts the second way.

A share of time tells how long the platform was down and leaves out how many
people were waiting for it.

The count also changes which cause looks worst (<a href="#fig-cause" class="quarto-xref">Figure 2</a>). Server stands for a
central computer failing, network for the lines between places.

<figure id="fig-cause">
<img src="figures/fig-cause-1.svg" alt="For six causes, two shares of the total. Updates have the most stopped minutes, about 34 per cent, but 18 per cent of the requests. Too many requests has only 7 per cent of the minutes and 41 per cent of the requests, the most of any cause. The expired certificate has 14 per cent of the minutes and under 1 per cent of the requests. Network, server and power lie between." loading="lazy">
<figcaption>Figure 2: Simulated. Each cause’s share of the stopped minutes, and its share of the requests that met a stopped platform.</figcaption>
</figure>

By minutes the worst cause is updates to the programs, 1,495
minutes in 13 stops, and
[A Small Update on Tuesday](/lectures/digital-health/safety/) asks why. By
requests it is overload, too many at once, with only 3 stops.

{{% lectures/deeper %}}
What the weighing takes for granted
<!--slot-->

We know only the hour in which each stop began, so each starts on the hour.
Within an hour, requests are spread evenly. The file is read as what would have
come, although a real log goes quiet while the platform is down, and somebody
has to estimate the gap, for example from the same hour in other weeks.

A request that met a stop counts as failed, even if it was sent again an hour
later and succeeded. And every request weighs the same, though a saved visit and
a refreshed list are not equally dear. Each of these choices can be argued about,
so an agreement should say which was made.

"Began between eight and five" counts a stop by its first hour, even if it ran on
into the evening.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
load <- read.csv("../files/load.csv")
load$from <- 60 * (seq_len(nrow(load)) - 1) # minutes into 2023
day <- as.integer(as.Date(stops$date) - as.Date("2023-01-01"))
stops$from <- 1440 * day + 60 * stops$hour

# Requests that would have come while the platform was stopped
met <- function(from, minutes) {
  inside <- pmin(load$from + 60, from + minutes) -
    pmax(load$from, from)
  sum(load$requests * pmax(inside, 0) / 60)
}
stops$requests <- mapply(met, stops$from, stops$minutes)
served <- 100 * (1 - sum(stops$requests) / sum(load$requests))
round(served, 2)
```

    [1] 98.61

{{% lectures/then %}}
Which stop hurt more, the long one or the morning one?
{{% /lectures/then %}}

``` r
total <- rowsum(stops[, c("minutes", "requests")], stops$cause)
share <- 100 * prop.table(as.matrix(total), 2)
causes <- data.frame(cause = rownames(share), share)
causes$cause <- factor(causes$cause,
                       causes$cause[order(causes$requests)])
long <- data.frame(
  cause = rep(causes$cause, 2),
  share = c(causes$minutes, causes$requests),
  what = rep(c("stopped minutes", "requests that met a stop"),
             each = 6))
ggplot(long, aes(share, cause)) +
  geom_segment(data = causes, aes(x = minutes, xend = requests,
               yend = cause), colour = "#dadbdb", linewidth = 1.5) +
  geom_point(aes(colour = what, shape = what), size = 3.5) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_y_discrete(labels = function(x) sub(" (cert|req)",
                                            "\n\\1", x)) +
  scale_x_continuous(limits = c(0, NA)) +
  labs(x = "Share of the year's total (%)", y = NULL,
       colour = NULL, shape = NULL) +
  guides(colour = guide_legend(nrow = 2),
         shape = guide_legend(nrow = 2))
```

{{% /lectures/code %}}

## Somebody has to find out first

A stop has two parts: from its start until the team knows of it, and from then
until the platform works again. During the first part nothing is being repaired.

In our invented year, 1,491 of the 4,422 stopped
minutes passed before the team knew. And 26 times out of
44 the news came from a caller, and only 18
times from an alarm, a program that keeps watch. By the time a caller rings, a
queue has already formed. Our alarms were hardly quicker, so they need testing
too.

With the certificate, the alarm told the team 4 hours
late, although its date could have been put in a calendar long before. Somebody
has to be named who watches the platform, who is woken at night, and who can then
get in and repair it.

{{% lectures/deeper %}}
Between failures and repair, as one formula
<!--slot-->

Call the average stretch of working time between two stops <span class="lc-nowrap">\(B\),</span> and the average
length of a stop <span class="lc-nowrap">\(R\).</span> Then the availability, as a share, is

$$A = \frac{B}{B + R}$$

For our year \(B\) is about 8.2 days and \(R\) about
100 minutes, which gives 99.16%
again. These are usually called the mean time between failures and the mean time
to repair. There are two ways up: fail less often, or be back sooner. The second
starts with noticing sooner, which may cost less than a spare machine.

{{% lectures/code %}}

``` r
n <- nrow(stops)
repair <- mean(stops$minutes)                  # minutes down a stop
between <- (year * 60 - sum(stops$minutes)) / n  # minutes up a stop
c(repair = repair, between = between,
  availability = 100 * between / (between + repair))
```

          repair      between availability 
       100.50000  11844.95455     99.15868 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
told <- table(stops$told_by)
told
```

    a caller an alarm 
          26       18 

``` r
known <- sum(stops$noticed)
c(until_known = known, median = median(stops$noticed),
  share = round(100 * known / sum(stops$minutes)))
```

    until_known      median       share 
           1491          19          34 

``` r
tapply(stops$noticed, stops$told_by, median)  # minutes, typical
```

    a caller an alarm 
        20.0     18.5 

{{% lectures/then %}}
Between failures and repair, as one formula
{{% /lectures/then %}}
{{% /lectures/code %}}

## How long without, and how much lost

The screens come back at three, and the nurse asks whether this morning's work
is still there. That is a second question beside how long the screens were off.
The engineer asks **how long we can do without it** and **how much of what we
typed we can afford to lose**. <a href="#fig-recover" class="quarto-xref">Figure 3</a> puts both on one invented day.

<figure id="fig-recover">
<img src="figures/fig-recover-1.svg" alt="A time line of one day. A copy is made at one in the night. From then until the stop at eleven, ten hours of typed work are not in the copy. From the stop at eleven until the platform is back at three in the afternoon, four hours pass without a record." loading="lazy">
<figcaption>Figure 3: An invented day. The last copy sets how much is lost, and the repair sets how long the desk goes without.</figcaption>
</figure>

The answers have names. The longest you are prepared to be without the service is
the **recovery time objective**. The furthest back you are prepared to fall, to
the last copy that can be restored, is the **recovery point objective**. Contracts
often shorten them to RTO and RPO.

A copy every night means that up to a day of work can vanish. Copies every few
minutes lose less and cost more. Either figure is only a wish until a restore
has been tried and timed.

{{% lectures/code %}}

``` r
ggplot() +
  annotate("segment", x = 0, xend = 18, y = 0, yend = 0) +
  annotate("rect", xmin = 1, xmax = 11, ymin = 0, ymax = 0.35,
           fill = "#8a4b00", alpha = 0.25) +
  annotate("rect", xmin = 11, xmax = 15, ymin = 0, ymax = 0.35,
           fill = "#0f7981", alpha = 0.45) +
  annotate("segment", x = c(1, 11, 15), xend = c(1, 11, 15),
           y = 0, yend = 0.55) +
  annotate("text", x = c(1, 11, 15), y = 0.72,
           label = c("copy", "stop", "back")) +
  annotate("text", x = c(6, 13), y = -0.4, lineheight = 0.9,
           label = c("How much\nis lost?", "How long\nwithout?")) +
  scale_x_continuous(breaks = c(1, 6, 11, 15),
                     labels = c("01:00", "06:00", "11:00", "15:00"),
                     limits = c(0, 18)) +
  scale_y_continuous(limits = c(-0.75, 0.9)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## What to write into the agreement

The written promise between those who run a service and those who use it is a
**service agreement**. Its other lines decide what the "99%" is worth. One line
in this draft says that after a failure the platform will be back within 8 hours.
Nobody has yet tried to do it.

Take the period. Month by month, our platform missed 99% in March, April and August, and in
April it was up only 97.3%. Over the year, all is
forgiven.

{{% lectures/table %}}
<div class="table-scroll">

| Ask | Because |
|:-----------------------------------|:-----------------------------------|
| What counts as down? | Slow, half working, planned work |
| For whom, and who measures? | The machine room is fine, the clinic sees nothing |
| Over a month or a year? | A good year hides a bad month |
| Of time or of requests? | Ten is not three at night |
| How soon answered, and back? | Nights and holidays too |
| How much may be lost? | When was a restore last tried? |

</div>
<!--slot-->
Questions to put before anybody signs a figure.
{{% /lectures/table %}}

Ask too what happens when the promise is missed. A refunded fee does nothing for
the patient at the desk.

{{% lectures/deeper %}}
Spending the allowance
<!--slot-->

Google's engineers turn a target round into an **error budget**: the failure that
the target allows. As long as some budget is left, the developers may release new
changes. When it is nearly spent, they slow down and test more, as the same
chapter describes.

For our invented year the budget was 87.6 hours and
84% of it was spent. The idea gives both sides one
figure to argue over, if somebody has the authority to stop a release.

{{% lectures/code %}}

``` r
c(allowed = allowed, spent = round(down, 1),
  percent_spent = round(100 * down / allowed))
```

          allowed         spent percent_spent 
             87.6          73.7          84.0 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
month <- factor(substr(stops$date, 6, 7), sprintf("%02d", 1:12))
lost <- tapply(stops$minutes, month, sum, default = 0)
days <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
by_month <- setNames(100 * (1 - lost / (days * 1440)), month.name)
round(by_month, 1)
```

      January  February     March     April       May      June      July    August 
         99.6      99.3      98.4      97.3      99.4     100.0      99.1      98.6 
    September   October  November  December 
         99.6      99.4      99.5      99.5 

{{% lectures/then %}}
Spending the allowance
{{% /lectures/then %}}
{{% /lectures/code %}}

## A drawer, and a drill

Time without the system is called **downtime**. A survey of 50 large American health organisations found that 96%
had had at least one unplanned downtime in the last three years, and 70% at least
one longer than eight hours. Three said that patients had been injured by a
planned or unplanned one. Few recommended preparations were followed by
all.[^2]

To see what goes wrong then, Larsen and colleagues searched 80,381 reports of patient safety
events, from three years of a large American health system, and found 76 that
plainly described one during downtime. Laboratory orders and results came up
most, in 37, and medicines next, in 11. Again and again the trouble was knowing
which patient was which, and getting information across. In 35 reports the
downtime procedure was not followed or did not exist.[^3] These are reports that somebody
chose to write, so they show where to look and cannot say how often harm happens.

The cure is unglamorous. It is the drawer of blank forms that serves as the
second tool at the desk. Ours would hold

- blank forms for registration, prescriptions and laboratory requests;
- labels with temporary patient numbers, so that a tube of blood and its result
  find each other;
- telephone numbers, and who says "we are on paper now";
- who types everything back in afterwards, and by when.

A drawer that nobody opens may hold last year's forms, or old batteries, so the
plan has to be practised. Choose a quiet hour and warn everybody. One desk works without the
screen and takes three invented patients from registration to a laboratory
result. Then type them in, time it, and fix what was missing. Put the next drill
in the calendar, beside the certificate.

{{% lectures/deeper %}}
When load and need arrive together
<!--slot-->

The three stops from too many requests began at nine or ten in the morning, on
the first working days of a month, when reports are due. They make only 7% of the stopped
minutes and
41% of the requests that met
a stop. We built the year that way, so this proves nothing about real platforms. Still,
a stop caused by load arrives when most people are waiting.

An outbreak is such a time: more patients, more laboratory requests, more offices
wanting figures, and some of the staff ill. A platform sized for the average hour
is tested when it is needed most.

A disaster can take the drawer too, because it is in the building. After Hurricane
Katrina in 2005, records of the United States Department of Veterans Affairs
could be read from elsewhere. By the end of September, clinical data had been
opened electronically for at least 38% of the 39,910 patients whom its
facilities around New Orleans had cared for before the storm.[^4] Paper
covers the hours without a screen. A copy far away covers the loss of the place.

{{% /lectures/deeper %}}

## Before the director signs

The engineer has put the calculator away.

{{% lectures/takeaway %}}

Our simulated platform was up 99.16% of 2023 by the clock and
98.6% by requests, and it fell below 99% in March, April and August.

{{% /lectures/takeaway %}}

Whether the platform kept its 99% depends on how the promise is read. The director's
draft should therefore state the hours that count, the period, whether it counts
time or requests, both recovery figures and a drill with a date. Its return
within 8 hours stays untested until somebody has restored the data and timed it.

[^1]: Alvidrez M, Roth M. Embracing risk. In: Beyer B, Jones C, Petoff J,
    Murphy NR (eds.), *Site Reliability Engineering*. O'Reilly, 2016.
    <https://sre.google/sre-book/embracing-risk/>

[^2]: Sittig DF, Gonzalez D, Singh H (2014). Contingency planning for
    electronic health record-based care continuity: a survey of recommended
    practices. *International Journal of Medical Informatics*.
    <https://doi.org/10.1016/j.ijmedinf.2014.07.007>

[^3]: Larsen E, Fong A, Wernz C, Ratwani RM (2017). Implications of
    electronic health record downtime: an analysis of patient safety event
    reports. *Journal of the American Medical Informatics Association*.
    <https://doi.org/10.1093/jamia/ocx057>

[^4]: Brown SH, Fischetti LF, Graham G, et al. (2007). Use of electronic
    health records in disaster response: the experience of Department of Veterans
    Affairs after Hurricane Katrina. *American Journal of Public Health*.
    <https://doi.org/10.2105/AJPH.2006.104943>
