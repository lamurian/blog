---
title: No Power, No Record
description: >-
  Five plain checks show how few of 120 invented places of care can carry a
  record system. A simulated day then shows what working without a line saves,
  and what it leaves at risk.
date: 2024-01-20T00:00:00.000Z
weight: 30
tags:
  - digital-health
  - infrastructure
  - simulation
  - r
math: true
params:
  kind: lecture
---


At noon the fan over the desk slows and stops, and the screen goes with it. The
nurse, who has seen this before, pushes the keyboard aside and reaches for a
pencil.

You are watching from the other side of the desk, on a visit from the capital, where you look after a heart clinic's numbers. The province is invented,
and its ministry wants [a record from every place of care](/lectures/digital-health/landscape/),
every day.
The engineer, who carries a laptop and a torch everywhere, asks how often this
happens. "Most weeks," says the nurse. The doctor wants to know whether anybody
can still see which medicine once made the next patient in the queue ill. So we
ask whether a health centre can be digital when the power goes off at noon.

## The weakest part decides

Give the engineer's torch new batteries, a fine bulb and a broken switch, and it
gives no light at all. A record system on a desk is like that. It needs power, a
line to the outside, a device that works, people who know how to use it, and
somebody who can mend it when it stops. Plenty of one of these does not make up
for having none of another.

To try this on many places at once we use the province, with its ten districts
and 120 places of care, all **simulated**. For each of the five
needs we set a bar. The bars are our own. No law or standard fixes them, and a
ministry could argue for others.

{{% lectures/table %}}
<div class="table-scroll">

| Need    | A place passes if it has                                |
|:--------|:--------------------------------------------------------|
| Power   | 20 hours of mains a day, or a generator or solar panels |
| Network | a line for half of its opening hours                    |
| Devices | two computers that work, so that one may break          |
| People  | a third of its staff trained on computers               |
| Repair  | a technician on site                                    |

</div>
<!--slot-->
Five checks, with bars that we chose.
{{% /lectures/table %}}

One of these places is a health centre in district 10, far from the capital. It
already runs a record program.

{{% lectures/walkthrough id="1" %}}
Is this invented health centre ready?
<!--slot-->

1.  Power. It has mains for 10 hours a day and nothing else. The bar is
    20 hours or a backup.

    Fails.

2.  Network. It has a line for 66% of its opening hours, over a bar of
    50%.

    Passes.

3.  Devices. Of its 4 computers, 4 work. It needs 2.

    Passes.

4.  People. 12 of 28 staff are trained. A third of the
    staff is about 9.

    Passes.

5.  Repair. It has no technician.

    Fails.

{{% lectures/result %}}

It passes 3 checks of 5 and is not ready. With mains for
only 10 hours and no backup, nobody can promise power while the
patients are there, however well the staff were taught.

{{% /lectures/result %}}
{{% lectures/formula %}}

Write 1 for a passed check and 0 for a failed one. A place is ready only if the
smallest of the five is 1:

$$r = \min(x_1, x_2, x_3, x_4, x_5)$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
one <- places[61, ]
one[c("district", "km", "power", "backup", "online", "working",
      "staff", "trained", "technician", "visits")]
```

       district  km power backup online working staff trained technician visits
    61       10 136    10   none     66       4    28      12          0    101

``` r
passed[61, ]
```

       power network devices people repair
    61 FALSE    TRUE    TRUE   TRUE  FALSE

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A score sheet would call this place 60% ready. That sounds like a pass mark, and
it hides which part to mend. Now we run the same five checks on all 120
places.

<figure id="fig-checks">
<img src="figures/fig-checks-1.svg" alt="Horizontal bars of the number of places, of 120, that pass each check. Power 93, network 110, devices 87, people 73, repair 18. A last bar, for passing all five, reaches only 12." loading="lazy">
<figcaption>Figure 1: Each check alone is passed by more places than all five together. Simulated places, our own bars.</figcaption>
</figure>

The bars in <a href="#fig-checks" class="quarto-xref">Figure 1</a> count what is missing too.
27 places have fewer than 20 hours of mains and no backup.
5 have no network at all, and
10 have a line for less than half of the opening hours. Of
1,316 computers, 1,025 work.
Of 4,132 staff, 1,675 are
trained.

{{% lectures/keynumber %}}
12 of 120
<!--slot-->

invented places pass all five checks. They are
9 of the 10 hospitals,
2 of the 72 health centres and
1 of the 38 clinics.

{{% /lectures/keynumber %}}

The strictest bar is the last. Only 18 places have a
technician, and 34 pass everything else and fail on that alone.
Drop the demand and 46 places are ready. A technician who arrives the
next morning might do nearly as well, but our data do not say who has one.

Nor does a failed check mean that a program never runs. Of the
51 places that already use one,
40 fail at least one check. It means
that something can stop it, and that the place is not prepared for that.

A place is as ready as its weakest part, so we look for that part before we
average anything. The bars themselves are open to argument.

{{% lectures/deeper %}}
What if we had drawn the bars elsewhere?
<!--slot-->

Each row moves one bar and leaves the other four as they were.

{{% lectures/table %}}
<div class="table-scroll">

| The bar                           | Places ready |
|:----------------------------------|-------------:|
| As above                          |           12 |
| 18 hours of mains                 |           12 |
| A line three quarters of the time |           11 |
| One working computer              |           12 |
| Three working computers           |           11 |
| A quarter of staff trained        |           15 |
| Half of staff trained             |            3 |
| No technician asked               |           46 |

</div>
<!--slot-->
Simulated places ready, one bar moved.
{{% /lectures/table %}}

Small moves in power, network or devices change little here. Asking for half the
staff trained, or dropping the technician, changes the answer a great deal. Show
a count like this next to any readiness figure, so that the meeting argues
about the bar in the open.

{{% lectures/code %}}

``` r
count <- function(...) sum(rowSums(checks(places, ...)) == 5)
moved <- c(
  "As above" = count(),
  "18 hours of mains" = count(hours = 18),
  "A line three quarters of the time" = count(line = 75),
  "One working computer" = count(devices = 1),
  "Three working computers" = count(devices = 3),
  "A quarter of staff trained" = count(share = 0.25),
  "Half of staff trained" = count(share = 0.5),
  "No technician asked" = count(repair = FALSE))
cbind(ready = moved)
```

                                      ready
    As above                             12
    18 hours of mains                    12
    A line three quarters of the time    11
    One working computer                 12
    Three working computers              11
    A quarter of staff trained           15
    Half of staff trained                 3
    No technician asked                  46

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
places <- read.csv("../files/facilities.csv")   # simulated
# TRUE where a place passes a check. The bars are our choice.
checks <- function(d, hours = 20, line = 50, devices = 2,
                   share = 1 / 3, repair = TRUE) {
  data.frame(
    power = d$power >= hours | d$backup != "none",
    network = d$online >= line,
    devices = d$working >= devices,
    people = d$trained >= share * d$staff,
    repair = d$technician == 1 | !repair)
}
passed <- checks(places)
ready <- rowSums(passed) == 5
```

{{% lectures/then %}}
Is this invented health centre ready?
{{% /lectures/then %}}

``` r
library(ggplot2)
counts <- data.frame(
  check = c("Power", "Network", "Devices", "People", "Repair",
            "All five"),
  places = c(colSums(passed), sum(ready)))
counts$check <- factor(counts$check, rev(counts$check))
ggplot(counts, aes(places, check)) +
  geom_col(aes(fill = check == "All five"), width = 0.7) +
  geom_text(aes(label = places), hjust = -0.3) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 128), breaks = 0:3 * 40) +
  labs(x = "Places that pass, of 120", y = NULL)
```

{{% lectures/then %}}
What if we had drawn the bars elsewhere?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Work first, send later

Some needs, such as a better line to a far district, cannot be met by Monday.
What we can change sooner is how much the program depends on them.

Many programs keep the records on a distant computer and need the line at every
step. Another design keeps what the nurse needs on the device in front of them,
saves there first, and sends copies on whenever there is a line. This is called
**offline first**. The sending has its own name, **store and forward**, which
means holding each record and passing it on when you can, as letters wait in a
tray for the post van.

A study of cases from low and middle income countries names unreliable networks
and power for charging devices among the main limits on growth, and advises
planning for work offline at the design stage.[^1] Offline first deals
with the line. It makes no electricity, so the device needs its own battery.

To watch the tray fill, we simulate one invented day, from eight to four. A visit
is typed about every 8 minutes. While there is a line, a record leaves every 2
minutes. The line drops twice, and from noon until half past one the power is
cut, taking the line with it. We suppose that the nurse's tablet lasts on its
battery.

<figure id="fig-queue">
<img src="figures/fig-queue-1.svg" alt="A stepped line of the number of records waiting, from eight to four. It stays near zero, rises a little during a short drop after nine, climbs steadily to 16 during the power cut from noon to half past one, and falls back to zero soon after two." loading="lazy">
<figcaption>Figure 2: Records waiting to be sent on one simulated day. Shaded times have no line.</figcaption>
</figure>

In <a href="#fig-queue" class="quarto-xref">Figure 2</a> the queue grows whenever the line is gone and drains when it
returns. Of 67 records, 24 were typed with no line.
The nurse could finish every one. The longest queue was 16, the
longest wait to be sent 93 minutes, and by four o'clock
nothing was left. A program that needed the
line would have sent those visits to paper, and somebody would have typed them in
later.

A queue empties only if records leave faster than new ones arrive.

{{% lectures/walkthrough id="2" %}}
When is the tray empty after the power cut?
<!--slot-->

1.  The line returns at half past one. Records waiting:

    16

2.  In 8 minutes, 4 records leave and, on average, 1 new one is typed. The queue
    gets shorter by:

    4 - 1 = 3

3.  Count how many such spells of 8 minutes are needed.

    16 / 3 = 5.3

4.  Turn them into minutes.

    5.3 × 8 = 43

{{% lectures/result %}}

About 43 minutes, so near
14:13. The simulated tray was empty at
14:14.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$T = \frac{Q}{s - a}$$

\(Q\) is the number waiting, \(s\) the records sent each minute (here 1/2) and
\(a\) the records typed each minute (here 1/8). If \(s\) is no larger than
<span class="lc-nowrap">\(a\),</span> the queue never empties.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Offline first does not make a record safe. Until a record has been sent, the only
copy may be the one on that tablet, and a tablet dropped in a bucket takes the
morning with it. The hospital down the road cannot see the record either, and a
patient sent there may arrive before it does. So the screen should show how many
records are waiting, the device should be locked, and somebody should be named to
act when the tray is still full at closing time.

There is one more trap. If two people change one record while both are offline,
there are now two versions, and the program must not let the later one erase the
earlier without a word. How that happens is shown where
[two people save one record](/lectures/interoperability/requests/).

{{% lectures/takeaway %}}

Only 12 of our 120 invented places pass all five checks, and on the
simulated day offline working let the nurse finish all 67 records,
24 of them typed with no line, although each one existed on a
single device until it was sent.

{{% /lectures/takeaway %}}

Sending later is harder to build than it sounds.

{{% lectures/deeper %}}
What the program must get right when it sends
<!--slot-->

- **Keep it until there is a receipt.** A record leaves the tray only when the
  other end says that it has arrived.
- **Expect to send twice.** The line may fail after the record arrives and
  before the receipt returns. Each record needs a label of its own, so that the
  second copy is recognised and
  [not filed again](/lectures/interoperability/requests/).
- **Keep the order.** A correction that arrives before the thing it corrects
  needs somewhere to wait.
- **Say what is old.** A list of allergies fetched last week looks like
  today's unless the screen gives its date.
- **Protect the device.** Records that stay on a tablet travel with whoever
  picks it up.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(30)
at <- function(h, m = 0) (h - 8) * 60 + m   # minutes after eight
typed <- rbinom(at(16), 1, 1 / 8)     # 1 when a visit is typed
down <- c(at(9, 10):at(9, 35), at(12):at(13, 30),
          at(14, 40):at(14, 55))      # minutes without a line
line <- !(seq_along(typed) %in% down)
queue <- numeric(length(typed))
waiting <- 0
for (t in seq_along(typed)) {
  waiting <- waiting + typed[t]
  # With a line, one record leaves every second minute.
  if (line[t] && t %% 2 == 0) waiting <- max(waiting - 1, 0)
  queue[t] <- waiting
}
c(typed = sum(typed), without_line = sum(typed[!line]),
  longest_queue = max(queue), left_at_four = waiting)
```

            typed  without_line longest_queue  left_at_four 
               67            24            16             0 

``` r
cuts <- data.frame(from = c(at(9, 10), at(12), at(14, 40)),
                   to = c(at(9, 35), at(13, 30), at(14, 55)))
ggplot() +
  geom_rect(data = cuts, fill = "#f0d6b0",
            aes(xmin = from, xmax = to, ymin = 0, ymax = Inf)) +
  geom_step(aes(seq_along(queue), queue), colour = "#0f7981",
            linewidth = 0.9) +
  annotate("text", x = at(12, 45), y = max(queue) + 2,
           label = "power cut") +
  annotate("text", x = at(9, 22), y = 8, label = "line\ndrops",
           lineheight = 1) +
  scale_x_continuous(breaks = at(4:8 * 2),
                     labels = paste0(4:8 * 2, ":00")) +
  scale_y_continuous(limits = c(0, max(queue) + 3)) +
  labs(x = "Time of day", y = "Records waiting")
```

{{% /lectures/code %}}

## What surveys found

Our province proves nothing about any real place. For that, somebody has to go
and look, and somebody has.

A review published in 2013 gathered 13 national surveys of health facilities from
11 countries in sub-Saharan Africa, made between 2001 and 2012.[^2] Averaged
over the countries, 26% of facilities had no electricity at all. The share ran
from none of
the 12 surveyed in The Gambia in 2004 to 58% in Uganda in 2007.

Having electricity was not the same as having it when needed. In the eight
countries that asked, on average only 28 in 100 facilities with electricity had a
reliable supply. Reliable meant power in all regular service hours, with no cut
longer than 2 hours on any day of the week before. That is a different bar from
our 20 hours. A generator did not settle it. In six countries whose surveys
looked, only 10% to 29% of the facilities that owned one had it working, with
fuel, on the day.

Those surveys are old. A report by the World Health Organization and partners, in
January 2023, put the number of people in low and lower-middle income countries
served by facilities with unreliable electricity, or none, at close to 1
billion.[^3]

## A covered country, a dark room

A director in a hurry may prefer to look up the country. Here are the World
Bank's figures for Indonesia, a real one.[^4]

{{% lectures/table %}}
<div class="table-scroll">

| Share of people in Indonesia |  2015 |  2022 |
|:-----------------------------|------:|------:|
| Have access to electricity   | 97.5% |  100% |
| Use the internet             | 22.1% | 66.5% |

</div>
<!--slot-->
Real figures for a whole country, from the World Bank.
{{% /lectures/table %}}

The right-hand column seems to solve the power problem, but these are shares of
people and no building is counted in them. Access to electricity says nothing
about how many hours it lasts. Using the internet
means having used it, from anywhere, in the last three months. A nurse who reads
the news on a bus counts. The health centre's desk does not come into it.

The same file has 122.9 mobile subscriptions for every 100 people,
which is no comfort to a desk behind a high hill. The national figures can tell a
ministry where to look first, and somebody then has to go into the room and see
what is there.

{{% lectures/code %}}

``` r
connect <- read.csv("../files/connect.csv")   # real, World Bank
indonesia <- connect[connect$code == "IDN" &
                       connect$year %in% c(2015, 2022),
                     c("year", "electricity", "internet", "mobile")]
indonesia
```

        year electricity internet mobile
    609 2015        97.5     22.1  129.5
    616 2022       100.0     66.5  122.9

{{% /lectures/code %}}

## A panel, a spare and a phone number

Where the mains fail, the usual answers are a generator, solar panels with a
battery, or a battery alone. A generator needs fuel and a solar system needs a
battery that somebody will one day replace. In Liberia in 2012, power was there
on the day of the survey in 81% of public clinics that relied mainly on solar,
and in 52% of those that relied on generators. The review's authors read this
as a hint that solar may be more reliable far from town. They also note that much else
could differ between the two groups.

Things on the desk need the same care. In our simulated province
8 places have not one computer that works. A spare
charger in the cupboard is cheap next to a week of paper. So is a name and a
telephone number taped to the wall, with an agreed number of days for a repair,
and choosing [who that is](/lectures/digital-health/team/) takes some care.

{{% lectures/deeper %}}
How big a battery does a desk need?
<!--slot-->

The energy needed is the power drawn times the hours without mains. If we plan to
use only a part \(u\) of the battery, to spare it, its size must be

$$C = \frac{P \times h}{u}$$

with \(P\) in watts, \(h\) in hours and \(C\) in watt-hours. The wattages here are
invented round numbers, and losses are left out.

A tablet with its router needs about 160 watt-hours, a desktop computer
with its screen and router about 1,280. The choice of device is also
a choice of battery. Read the real wattage off the labels before buying.

{{% lectures/code %}}

``` r
watts <- c(tablet_and_router = 20, desktop_and_router = 160)
hours <- 4    # the longest cut we plan for
used <- 0.5   # the part of the battery that we allow ourselves
watts * hours / used
```

     tablet_and_router desktop_and_router 
                   160               1280 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Until half past one

Anybody can take these to one real place.

- Write down every power cut for a week.
- Count the computers that switch on, and the people who can use them.
- Ask how long the last repair took.
- Pull out the network cable, with permission, and see what the program still
  does.
- Ask which records exist on one device only.
- Keep [paper forms](/lectures/digital-health/reliability/) in the drawer anyway.

At half past one the fan over our desk starts again. On our simulated day the
power comes back at the same hour, and the queue on the tablet is empty at
14:14. So a health centre can stay digital through an afternoon
without power, if the device has a battery of its own and the program works
without the line. To stay digital for a year it also needs trained people and
somebody who can mend things, and most places in our invented province are short
of at least one of the five.

[^1]: Labrique AB, Wadhwani C, Williams KA, et al. (2018). Best practices
    in scaling digital health in low and middle income countries. *Globalization
    and Health*. <https://doi.org/10.1186/s12992-018-0424-z>

[^2]: Adair-Rohani H, Zukor K, Bonjour S, et al. (2013). Limited electricity
    access in health facilities of sub-Saharan Africa: a systematic review of
    data on electricity access, sources, and reliability. *Global Health: Science
    and Practice*. <https://doi.org/10.9745/ghsp-d-13-00037>

[^3]: World Health Organization (14 January 2023). Close to one billion people
    globally are served by health-care facilities with no electricity access or
    with unreliable electricity.
    <https://www.who.int/news/item/14-01-2023-close-to-one-billion-people-globally-are-served-by-health-care-facilities-with-no-electricity-access-or-with-unreliable-electricity>

[^4]: World Bank, World Development Indicators, CC BY 4.0: access to
    electricity, use of the internet and mobile subscriptions.
    <https://data.worldbank.org/indicator/EG.ELC.ACCS.ZS>,
    <https://data.worldbank.org/indicator/IT.NET.USER.ZS>,
    <https://data.worldbank.org/indicator/IT.CEL.SETS.P2>
