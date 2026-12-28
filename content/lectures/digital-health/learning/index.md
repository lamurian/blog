---
title: What Changed Because of It?
description: >-
  A province collects data every night and its monthly report goes unread. We
  time one round of learning from practice, ask what showing people their own
  figures can do, and see when a bad month cures itself.
date: 2025-07-05T00:00:00.000Z
weight: 220
tags:
  - digital-health
  - implementation
  - simulation
  - r
math: true
params:
  kind: lecture
---


The thirtieth monthly report lands in the shared folder on time, forty pages
with a coloured table for every district. The twenty-ninth is still marked
unread. So is the twenty-eighth.

Records from all 120 places of care in
[our invented province](/lectures/digital-health/landscape/) arrive every night on the
platform that its programs share, and the numbers are your job, at the heart
clinic. They are simulated, made by a program that we wrote.

"We have never had so much data," says the director.

"And what changed because of them?" asks the doctor.

The engineer checks the night's transfer, which worked perfectly.

## Round and round

A cook tastes the soup, adds salt and tastes again. A second cook writes "needs
salt" in a book every evening, neatly, and files the book. Both collect data,
and only the first one's soup gets better.

A health system that works like the first cook is called a **learning health
system**. Care produces data. Somebody turns the data into knowledge, something
we did not know before. The knowledge changes the care, which produces new data. Foley and Vale name the three stretches practice to data, data
to knowledge and knowledge to practice, and warn that such a system "is not a
technical project".[^1]

They report that the Institute of Medicine of the United States brought the idea
into health care in 2007. Its later definition wants new knowledge captured as a
by-product of looking after patients. Our province collects that by-product, and
the circle breaks at the
unread report.

## How long is once round?

Suppose we mend it, so that somebody reads the report at the quarterly meeting
and the meeting decides something. We want to know how long it takes from a visit
at a desk until the change that it prompted arrives back at that desk.

We can time it like a journey with changes of train. For the first leg we have
dates. The epidemiology course keeps a simulated list of patients with diarrhoea
in district 1, which says when each line reached the district office. The other
legs we invent.

{{% lectures/walkthrough id="1" %}}
How many days does one round take?
<!--slot-->

1.  The record reaches the office in 4 days, the middle value of
    the list. Then it waits for the month to end, on average half of 30.

    4 + 15 = 19

2.  Somebody makes the report. It then waits for a meeting that comes every 90
    days, on average half of that.

    19 + 10 + 45 =
    74

3.  The meeting decides. A changed form or a changed habit needs a month to reach
    the desk.

    74 + 30 = 104

4.  Now make every computer and the report instant. Steps one and three lose their
    14 days.

    104 - 14 = 90

5.  Or leave the computers alone and meet every month.

    104 - 45 + 15 = 74

{{% lectures/result %}}

Once round takes 104 days. Free, instant computers save 14 of them,
a monthly meeting saves 30.

{{% /lectures/result %}}
{{% lectures/formula %}}

If something happens at a random moment and then waits for an event that comes
every \(T\) days, it waits on average

$$\text{wait} = \frac{T}{2}$$

The time once round is the sum of the steps.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
cases <- read.csv("../../data/cases.csv")
days <- as.numeric(as.Date(cases$reported) - as.Date(cases$visit))
loop <- data.frame(
  step = c("record reaches the office", "month has to end",
           "report is made", "meeting has to come",
           "decision reaches the desk"),
  kind = c("moving and counting", "waiting for a date",
           "moving and counting", "waiting for a date",
           "carrying it out"),
  days = c(median(days), 30 / 2, 10, 90 / 2, 30))
loop
```

                           step                kind days
    1 record reaches the office moving and counting    4
    2          month has to end  waiting for a date   15
    3            report is made moving and counting   10
    4       meeting has to come  waiting for a date   45
    5 decision reaches the desk     carrying it out   30

``` r
total <- sum(loop$days)
moving <- sum(loop$days[loop$kind == "moving and counting"])
waiting <- sum(loop$days[loop$kind == "waiting for a date"])
monthly <- total - 90 / 2 + 30 / 2
c(total = total, computers_free = total - moving,
  monthly_meeting = monthly)
```

              total  computers_free monthly_meeting 
                104              90              74 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

In <a href="#fig-loop" class="quarto-xref">Figure 1</a> the largest block is waiting for a date to arrive: 60 of the
104 days.

<figure id="fig-loop">
<img src="figures/fig-loop-1.svg" alt="Three horizontal bars made of blocks. As things are, 60 days waiting for a date, 14 days moving and counting, 30 days carrying out, 104 in all. With instant computers, 90 in all. With a monthly meeting, 74 in all." loading="lazy">
<figcaption>Figure 1: One round of learning, in days. The first leg comes from a simulated case list, the others are invented.</figcaption>
</figure>

A faster server is easier to buy than a monthly meeting is to hold, so we time
the whole loop before anybody speeds up a part of it. The slowest step here is a
date in somebody's diary.

Not every round has to go through the province. A nurse who sees at closing time
that three visits have not been sent can put that right the same afternoon. Keep
the long loop for what only a meeting can change, such as forms, money and staff.

{{% lectures/code %}}

``` r
library(ggplot2)
kinds <- c("waiting for a date", "moving and counting",
           "carrying it out")
now <- tapply(loop$days, loop$kind, sum)[kinds]
rounds <- rbind("As now" = now,
                "Computers\ninstant" = now * c(1, 0, 1),
                "Meeting\nmonthly" = now - c(30, 0, 0))
bars <- data.frame(
  round = factor(rep(rownames(rounds), 3), rev(rownames(rounds))),
  kind = factor(rep(kinds, each = 3), kinds),
  days = c(rounds))
bars <- bars[bars$days > 0, ]
ggplot(bars, aes(days, round)) +
  geom_col(aes(fill = kind), width = 0.65,
           position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = days, colour = kind == kinds[3]),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            show.legend = FALSE) +
  annotate("text", x = rowSums(rounds) + 3, y = 3:1,
           label = rowSums(rounds), hjust = 0, fontface = "bold") +
  scale_colour_manual(values = c("white", "black")) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981", "grey80")) +
  scale_x_continuous(limits = c(0, 118)) +
  guides(fill = guide_legend(ncol = 1)) +
  labs(x = "Days from a visit to the change", y = NULL, fill = NULL)
```

{{% /lectures/code %}}

## A line with a name on it

"Then we need a dashboard," says the director. A **dashboard** is a screen that
shows a few numbers, refreshed by themselves. A car has one. Its fuel lamp works
because the driver knows what to do about it, and can.

A review found only 11 studies of dashboards for clinical care or quality that
met its bar, in work published up to 2012. Where clinicians could see the
dashboard easily, for instance as a screen saver, its use went with better care
and better results for patients. The authors called this some evidence and asked
for better studies.[^2]

So for each line we ask who does what if it turns red on Monday. Here are three
lines for our province, from its simulated records.

{{% lectures/table %}}
<div class="table-scroll">

| On the screen | Who | On Monday |
|:-----------------------|:-----------------------|:-----------------------|
| Place 108 sent 21% of its visits in March | District officer | Telephones: what stops the sending? |
| A new group of places drops in month four | Head of the project | Names who takes over from the team |
| Fewer records with every field filled | Trainer | Opens ten and sees which box stays empty |

</div>
<!--slot-->
Three invented duties. A line that no name fits comes off the screen.
{{% /lectures/table %}}

To see many places at once, one [small chart for each](/lectures/data-visualization/change/)
works better than forty pages of table.

## Show people how they did

An older cure is to measure what people did over a while and show them. It is
called **audit and feedback**, and it has been tried in trials, where chance
decides who is shown their figures.

A Cochrane review, a careful summary of the trials on one question, gathered 292
of them in 2025.[^3] The measure was how often the wanted thing was done,
such as the right prescription or test.

{{% lectures/keynumber %}}
6 in 100
<!--slot-->

is how many more of those chances were taken, on average. Plausible values run from 4 to 8 (a 95% confidence interval),
and the authors rate this as moderately certain.

{{% /lectures/keynumber %}}

Half of the measured results gained fewer than 3 in
100, and a quarter gained nothing or lost. Most of those studied were doctors,
and few of the trials came from poorer countries, so a nurse at one of our health
centres is some way from the evidence.

Larger effects went with feedback that

- showed each person their own figures rather than the team's;
- compared them with the best of their colleagues, or a set standard;
- was backed by a local champion whom they already knew;
- was talked through as well as written;
- came with a plan that said what to do differently.

These come mostly from comparing different trials with one another, so treat
them as good hints rather than proof. One hint surprised the authors. Feedback
given again and again went with *smaller* effects than feedback given once.

{{% lectures/deeper %}}
What the earlier edition said
<!--slot-->

The edition of 2012 had 140 studies.[^4] Its headline number was a median
gain of 4.3 in 100, from 49 of them. It found that feedback might work better
when it was given more than once, by a supervisor or colleague, both spoken and
written, with clear targets and a plan of action, and where performance had been
low to begin with.

The edition of 2025 agrees about a known person, a comparison and a plan. About
repetition it points the other way. Its median is 2.7 and its weighted mean 6.2,
computed with methods that differ from those of 2012, so the two medians do not
show that feedback has grown weaker. Its main search ran to June 2020.

Knowledge changes too, and advice from an old edition can outlive it.

{{% /lectures/deeper %}}

## The worst five

"Each month we send a supervisor to the five worst places," says the director,
"and next month we show how they improved."

The statistician, who has an office upstairs and wants like compared with like,
has one thing to ask before anybody pays for fuel. "What would those five look
like next month if nobody went?"

Pick the people who did worst on one day, and many of them were unusually unlucky
that day. The next day is ordinary again and they seem to recover. This is
[**regression to the mean**](/lectures/statistics/error/), and we check whether
it happens here.

Places joined the platform [in groups called
waves](/lectures/digital-health/scale/). We take the third, and the share of each
place's visits that reached the platform. In the simulation no supervisor visits
anybody, so whatever changes, changes by itself.

{{% lectures/walkthrough id="2" %}}
Where do the worst five stand a month later?
<!--slot-->

1.  In March 2023 the 23 places sent between 21%
    and 91% of their visits. Average the five lowest.

    21, 42, 43, 43, 46 give 39%

2.  The same five places in April:

    31, 45, 42, 40, 44 give 40%

3.  All 23 places together went from 63% to
    64%. So the gap between the five and the rest was, in
    March and in April:

    63 - 39 = 24

    64 - 40 = 24

{{% lectures/result %}}

The five stayed where they were. Hardly any of their bad March was luck.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
rollout <- read.csv("../files/rollout.csv")
rollout$share <- rollout$sent / rollout$visits
wave <- rollout[rollout$wave == 3, ]
march <- wave[wave$month == "2023-03-01", ]
april <- wave[wave$month == "2023-04-01", ]
worst <- order(march$share)[1:5]
five <- data.frame(place = march$facility[worst],
                   march = march$share[worst],
                   april = april$share[worst])
round(five, 3)
```

      place march april
    1   108 0.213 0.314
    2    52 0.419 0.453
    3    37 0.430 0.419
    4    95 0.430 0.400
    5    49 0.456 0.437

``` r
both <- c(march = mean(march$share), april = mean(april$share))
round(both, 3)
```

    march april 
    0.631 0.636 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

In our full monthly count, then, the statistician's answer is that these five
would look much the same without a visit. A month holds hundreds or thousands of visits at each place, too
many for luck to move the share far. The places differ for lasting reasons, such
as their power, their line and their trained staff.

A supervisor seldom has the whole month, though. Suppose the ranking comes from a
spot check: 20 visits drawn by lot at each place, and a count of how many were
sent. We let the computer do that for March, pick the worst five, and draw 20
fresh records in April. Then we repeat the whole exercise 5,000 times.

Now the chosen five score 35% in March and
44% in April, on average, with nobody lifting a finger. Their
gap to the rest shrinks from 28 points to 20. About 8 of the
28 points were luck, and the remainder is real. <a href="#fig-five" class="quarto-xref">Figure 2</a> shows one such
spot check beside the full count.

<figure id="fig-five">
<img src="figures/fig-five-1.svg" alt="Two panels, each with five places and an arrow from the March value to the April value. With every visit counted the arrows are short and the places stay far to the left of the average. With 20 records drawn, the arrows mostly point right, towards the average, and several are long." loading="lazy">
<figcaption>Figure 2: The five lowest in March and where they stood in April, with nobody visiting. Simulated places; the spot check is one draw of many.</figcaption>
</figure>

Time plays a trick too. In every wave the share sent drops in the fourth month,
when the project team moves on, so a visit just before would seem to do harm. A
fairer plan takes the ten lowest places, draws lots for which five get the
supervisor, and then compares the two fives. One round proves little, and several
begin to say something. [Before and After the Rule](/lectures/community-epidemiology/evaluation/) has more
on such comparisons.

{{% lectures/deeper %}}
How much of a share is chance?
<!--slot-->

If each of \(n\) visits were sent with the same probability <span class="lc-nowrap">\(p\),</span> independently,
the share would still vary from month to month, with a standard deviation of

$$\sqrt{\frac{p (1 - p)}{n}}$$

With 20 records that is about 11 points. With the
887 visits of a middling place it is about
1.6. The yearly averages of the 23
places differ from one another by about 17 points (a standard
deviation). Chance is small beside that in the full count and large beside it in
the spot check. The shares of March and April have a correlation of
0.98.

Our simulated visits are sent or not one at a time. Real ones fail in bunches, a
whole day without a line, so real chance is larger than this formula says. Small
places have the most of it, and fill both ends of a league table.

{{% lectures/code %}}

``` r
p <- mean(march$share)
n <- c(spot_check = 20, a_month = median(march$visits))
round(100 * sqrt(p * (1 - p) / n), 1)
```

    spot_check    a_month 
          10.8        1.6 

``` r
year <- wave[substr(wave$month, 1, 4) == "2023", ]
round(100 * sd(tapply(year$share, year$facility, mean)), 1)
```

    [1] 17

``` r
round(cor(march$share, april$share), 2)
```

    [1] 0.98

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/takeaway %}}

In our sum a change takes 104 days to come back to the desk. In a spot check
of 20 visits, about 8 of the 28 points between the worst five places
and the rest were luck.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The fourth month, wave by wave
<!--slot-->
<figure id="fig-fourth">
<img src="figures/fig-fourth-1.svg" alt="Six falling lines. Five solid lines are flat for three months between 75 and 85 per cent, drop sharply in the fourth month to between 54 and 68, and then sink slowly. A dashed line for the pilot starts near 95 per cent, drops far less and stays above 80." loading="lazy">
<figcaption>Figure 3: Average share sent by months since joining. Solid: waves 2 to 6. Dashed: the five pilot places. All simulated.</figcaption>
</figure>

In <a href="#fig-fourth" class="quarto-xref">Figure 3</a> the step down comes in the same month for every wave.

{{% lectures/code %}}

``` r
on <- rollout[rollout$connected == 1, ]
first <- tapply(seq_len(nrow(on)), on$facility, min)
start <- on$month[first][match(on$facility,
                               on$facility[first])]
month_no <- function(x) 12 * as.numeric(substr(x, 1, 4)) +
  as.numeric(substr(x, 6, 7))
on$since <- month_no(on$month) - month_no(start) + 1
lines <- aggregate(share ~ wave + since, data = on, FUN = mean)
lines$group <- ifelse(lines$wave == 1, "pilot", "later")
ggplot(lines, aes(since, 100 * share, group = wave,
                  linetype = group, colour = group)) +
  geom_line(linewidth = 0.8, show.legend = FALSE) +
  geom_vline(xintercept = 3.5, colour = "grey50") +
  scale_linetype_manual(values = c("solid", "dashed")) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = c(1, 4, 12, 24)) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Month since joining", y = "Visits sent (%)")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
spot <- function(records = 20) {
  # how many of the drawn visits had been sent, as a share
  draw <- function(m) {
    rhyper(nrow(m), m$sent, m$visits - m$sent, records) / records
  }
  s1 <- draw(march)
  s2 <- draw(april)
  pick <- order(s1, runif(length(s1)))[1:5]  # ties by lot
  c(march = mean(s1[pick]), april = mean(s2[pick]),
    truly = sum(pick %in% worst))
}
set.seed(22)
many <- rowMeans(replicate(5000, spot()))
round(many, 3)
```

    march april truly 
    0.355 0.442 3.605 

``` r
set.seed(24)
s1 <- rhyper(23, march$sent, march$visits - march$sent, 20) / 20
s2 <- rhyper(23, april$sent, april$visits - april$sent, 20) / 20
pick <- order(s1, runif(23))[1:5]
panels <- c("Every visit counted", "20 records drawn")
shown <- data.frame(
  panel = factor(rep(panels, each = 5), panels),
  place = factor(c(five$place, march$facility[pick]),
                 rev(unique(c(five$place, march$facility[pick])))),
  march = 100 * c(five$march, s1[pick]),
  april = 100 * c(five$april, s2[pick]))
average <- data.frame(panel = factor(panels, panels),
                      x = 100 * c(mean(march$share), mean(s1)))
ggplot(shown, aes(y = place)) +
  geom_vline(data = average, aes(xintercept = x),
             linetype = "dashed") +
  geom_segment(aes(x = march, xend = april, yend = place),
               colour = "#8a4b00", linewidth = 0.8,
               arrow = arrow(length = unit(2, "mm"))) +
  geom_point(aes(x = march), shape = 21, size = 3,
             fill = "white", colour = "#8a4b00", stroke = 1.2) +
  geom_point(aes(x = april), size = 2, colour = "#8a4b00") +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_x_continuous(limits = c(10, 85)) +
  labs(x = "Visits sent (%): circle March, dot April\n(dashed: all 23 in March)",
       y = "Place")
```

{{% lectures/then %}}
How much of a share is chance?
{{% /lectures/then %}}
{{% lectures/then %}}
The fourth month, wave by wave
{{% /lectures/then %}}
{{% /lectures/code %}}

## Numbers that are bent or wrong

Make the share sent a target, and a place can raise it by writing fewer visits
into the book it is counted against. [A number that people are judged
by](/lectures/interoperability/aggregate/) changes what gets done and what gets
written down.

Even an honest number may be poor. A review of 60 studies on routine health data
in poorer countries found that the obstacles to using them that were reported
most often lay in organisations and their surroundings, while the remedies most often
went after technical ones.[^5] Before acting on a number, visit one place and
look at the book that it came from.

## Give something back

The loop starts with somebody typing, who is usually the last to hear. In the
simulated weekly reports of district 1, seven health centres sent theirs in at
least 145 of 156 weeks. Centre 7 managed 114.

A scolding would get more reports, perhaps with invented numbers in them. We
give something back instead. The centre gets its own curve with the gaps shown
as gaps, one line on what was done because of what it sent, and something it can
use tomorrow. Then we ask what gets in the way. Feedback on named people can
teach or shame, so we agree with the staff who sees whose figures.

Looking at your own figures to mend your own service is commonly treated as part
of running it. Trying two ways by lot and publishing the result looks like
research, which needs an ethics committee and perhaps consent. Countries draw the
line differently, so ask before the lots are drawn. Staff and patients should
know what is done with what they give. Other uses of the records have their own
rules, which belong to [May We Ask Your Data?](/lectures/digital-health/reuse/)

{{% lectures/code %}}

``` r
reports <- read.csv("../../data/reports.csv")
table(reports$centre[reports$sent == 1])
```

      1   2   3   4   5   6   7   8 
    149 153 146 145 152 148 114 149 

{{% /lectures/code %}}

## One number for Monday

A number changes care when somebody sees it in time, knows what to do, is able to
do it, and looks again. So we take one line from the dashboard, place 108 and its
21%, and write beside it the district officer, a telephone call and Monday. We
send place 108 its own curve, month by month, with a line saying what we did
about it. You can do the same with a report from your own workplace, after asking what was
done differently because of the last one.

[^1]: Foley T, Vale L (2023). A framework for understanding, designing,
    developing and evaluating learning health systems. *Learning Health
    Systems*, 7(1), e10315. <https://doi.org/10.1002/lrh2.10315>

[^2]: Dowding D, Randell R, Gardner P, et al. (2015). Dashboards for
    improving patient care: review of the literature. *International Journal of
    Medical Informatics*, 84(2), 87-100.
    <https://doi.org/10.1016/j.ijmedinf.2014.10.001>

[^3]: Ivers N, Yogasingam S, Lacroix M, et al. (2025). Audit and feedback:
    effects on professional practice. *Cochrane Database of Systematic Reviews*,
    3, CD000259. <https://doi.org/10.1002/14651858.CD000259.pub4>

[^4]: Ivers N, Jamtvedt G, Flottorp S, et al. (2012). Audit and
    feedback: effects on professional practice and healthcare outcomes.
    *Cochrane Database of Systematic Reviews*, 6, CD000259.
    <https://doi.org/10.1002/14651858.CD000259.pub3>

[^5]: Hoxha K, Hung YW, Irwin BR, Grépin KA (2022). Understanding the
    challenges associated with the use of data from routine health information
    systems in low- and middle-income countries: a systematic review. *Health
    Information Management Journal*, 51(3), 135-148.
    <https://doi.org/10.1177/1833358320928729>
