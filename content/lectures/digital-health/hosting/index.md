---
title: Somebody Else's Computer
description: >-
  A simulated year of requests shows how big a shared computer must be and how
  much of it then stands idle. Then own room, data centre or cloud, where the
  records may lie, and what makes a copy a backup.
date: 2024-02-10T00:00:00.000Z
weight: 60
tags:
  - digital-health
  - infrastructure
  - cloud
  - r
math: true
params:
  kind: lecture
---


The director has a quotation for a bigger computer and is ready to sign it. The
machine it would replace hums under a desk in the province's health office,
between the wastepaper basket and the kettle. The engineer shines a torch on it
and asks what happens when somebody boils water.

You have come across from the heart clinic, where you look after the numbers,
because [the ministry's daily records](/lectures/digital-health/landscape/) would all
arrive in this box. It runs the **platform**, the computers and services that all
the programs in this invented province share. A computer whose job is to answer other computers
is called a **server**. When a nurse opens a record, the screen asks and a server
answers.

## A week has a shape

First we count the work. Each thing a screen asks of the
platform, such as opening a record or saving a visit, is one **request**. We have
the requests for every hour of 2023. The file is **simulated**: the province does
not exist, and we chose how its year would go.

<figure id="fig-week">
<img src="figures/fig-week-1.svg" alt="A line of requests per hour from Monday to Sunday. Five humps on the working days, the highest on Monday morning, a much lower one on Saturday, hardly any on Sunday and nearly nothing at night. A dashed line marks the average hour of the year, far below the tops of the working days." loading="lazy">
<figcaption>Figure 1: One ordinary week in November, hour by hour, simulated. Work comes in a hump each working day and almost stops at night.</figcaption>
</figure>

Work comes in humps, as <a href="#fig-week" class="quarto-xref">Figure 1</a> shows. Half of all the hours in the year had
223 requests or fewer.

{{% lectures/code %}}

``` r
traffic <- read.csv("../files/load.csv")
traffic$date <- as.Date(traffic$date)
head(traffic[traffic$hour == 9, ], 3)
```

             date hour requests
    10 2023-01-01    9      173
    34 2023-01-02    9     6942
    58 2023-01-03    9     5298

``` r
mean(traffic$requests)
```

    [1] 1004.402

``` r
traffic[which.max(traffic$requests), ]
```

               date hour requests
    8099 2023-12-04   10    15179

``` r
library(ggplot2)
week <- traffic[traffic$date %in% (as.Date("2023-11-13") + 0:6), ]
week$time <- as.numeric(week$date - week$date[1]) + week$hour / 24
ggplot(week, aes(time, requests)) +
  geom_hline(yintercept = mean(traffic$requests),
             colour = "#8a4b00", linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 0.8) +
  annotate("text", x = 6.3, y = 2900, colour = "#8a4b00",
           label = "average\nof the year", lineheight = 0.9) +
  scale_x_continuous(breaks = 0:6 + 0.5,
    labels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")) +
  scale_y_continuous(labels = \(x) format(x, big.mark = ",")) +
  labs(x = NULL, y = "Requests in the hour")
```

{{% /lectures/code %}}

## Reports are due, and it is Monday

In our province the monthly reports are due on the first two working days of each
month. Every place then sends its numbers, on top of its ordinary day.

<figure id="fig-year">
<img src="figures/fig-year-1.svg" alt="A scatter of requests per day over the year. Saturdays and Sundays form two low bands, ordinary working days a middle band and the two days a month with reports due, drawn as brown triangles, stand well above them. All of them rise from January to December." loading="lazy">
<figcaption>Figure 2: Every day of 2023, simulated. The days with reports due stand above the rest, and the whole scatter climbs.</figcaption>
</figure>

<a href="#fig-year" class="quarto-xref">Figure 2</a> shows three rhythms at once. A working day with reports due brought
56,529 requests on average, against 28,878 on other working
days, 2.0 times as many. Weekends lie low. And the
whole year climbs: the average hour went from 633 requests in
January to 1,325 in December, 2.1 times as many.

The fullest hour of the year, 10 o'clock on
4 December, had 15,179 requests. It was a
Monday with reports due, late in a year of growth.

{{% lectures/code %}}

``` r
days <- aggregate(requests ~ date, data = traffic, FUN = sum)
days$working <- !format(days$date, "%u") %in% c("6", "7")
days$nth <- ave(days$working, format(days$date, "%m"),
                FUN = cumsum)  # which working day of the month
days$due <- days$working & days$nth <= 2
tapply(days$requests[days$working], days$due[days$working], mean)
```

       FALSE     TRUE 
    28878.17 56529.21 

``` r
days$kind <- ifelse(days$due, "Reports due", "Other days")
ggplot(days, aes(date, requests / 1000,
                 colour = kind, shape = kind)) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_x_date(date_labels = "%b", date_breaks = "3 months") +
  labs(x = NULL, y = "Requests a day (thousands)",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Sizing for the busiest hour

The director's first idea sounds thrifty, which is to buy a machine that can do
the average hour of 1,004 requests.

Such a machine is too small in 30% of all hours. Those are the
hours when people work, and they carry 87% of all requests. At least
57% of the year's requests could not be served in the hour they
came. They would wait, and screens would hang at the desk, where
[a small delay becomes a long line](/lectures/interoperability/adoption/).

Deciding how big to build is called **sizing**, and we size for the busiest time
we must serve, the **peak**. Then we add room on top. An hourly count hides busier
minutes: the fullest hour works out at 4.2 requests a
second, and some seconds will have far more.

A platform has to be sized for the fullest hour that it must serve. Before paying
for a bigger box, though, look at that hour itself. On days without reports
due, the fullest hour had 7,847 requests, against
15,179. Letting districts send their reports on different days might lower
the peak for the price of a meeting.

{{% lectures/code %}}

``` r
full <- traffic$requests > mean(traffic$requests)
mean(full)                          # share of hours too full
```

    [1] 0.2989726

``` r
sum(traffic$requests[full]) / sum(traffic$requests)
```

    [1] 0.8687957

``` r
left_over <- pmax(traffic$requests - mean(traffic$requests), 0)
sum(left_over) / sum(traffic$requests)
```

    [1] 0.5698231

``` r
due <- traffic$date %in% days$date[days$due]  # reports due
max(traffic$requests[!due])    # fullest hour of the other days
```

    [1] 7847

{{% /lectures/code %}}

## The price of being ready

A machine that can manage 4 December can manage any other hour of 2023, and for
most of them it has far more room than it needs.

{{% lectures/walkthrough id="1" %}}
How much of a machine bought for the peak is used?
<!--slot-->

1.  Add up the requests of every hour in 2023.

    8,798,564 requests

2.  Share them evenly over the hours of the year.

    8,798,564 / 8,760 = 1,004 an hour

3.  Buy a machine that can just manage the fullest hour.

    15,179 an hour

4.  Compare what it does on average with what it could do.

    1,004 / 15,179 = 6.6%

{{% lectures/result %}}

Averaged over the year, the machine uses 7% of what it
can do.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$u = \frac{T / H}{P}$$

\(u\) is the share used, \(T\) the requests of the year, \(H\) its hours and
\(P\) the requests in the fullest hour.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

This treats every request as the same amount of work, which is a
simplification.

{{% lectures/keynumber %}}
93%
<!--slot-->

of a machine bought to just manage the fullest hour goes unused, averaged over
this simulated year.

{{% /lectures/keynumber %}}
<figure id="fig-sorted">
<img src="figures/fig-sorted-1.svg" alt="A curve of requests per hour with the hours sorted from fullest to emptiest. It starts near 15,000, drops very steeply and then runs close to zero for most of the year. A line at the top marks the fullest hour, and a dashed line near the bottom marks the average. The area between the curve and the top line is nearly all of the picture." loading="lazy">
<figcaption>Figure 3: All the hours of 2023, simulated, from fullest to emptiest. The white space under the top line is capacity paid for and not used.</figcaption>
</figure>

<a href="#fig-sorted" class="quarto-xref">Figure 3</a> is mostly air, and it is easy to take that for waste. An ambulance
also stands still for much of the day. When we own the whole machine, the idle
share is what we pay to be ready. Renting might let us have the big machine only
in the hours that need it.

{{% lectures/deeper %}}
Renting machines by the hour
<!--slot-->

Invent machines that can each do 2,000 requests an hour. Owning for the peak
means keeping enough for the fullest hour switched on all year. Renting by the
hour means having just enough in each hour, and never fewer than one.

Owning takes 8 machines, or 70,080 machine-hours in the year.
Renting takes 11,220, which is
16% of that. So renting comes out cheaper as
long as a rented hour costs less than 6.2 times
an owned one.

This flatters renting. It assumes that the programs can be spread over more
machines, that an extra one is ready the moment it is wanted, and that nobody is
paid to watch the meter. Real prices, with staff and network, belong in the sum.

{{% lectures/code %}}

``` r
one <- 2000              # requests an hour, invented
own <- ceiling(max(traffic$requests) / one)
need <- pmax(ceiling(traffic$requests / one), 1)
# machine-hours in the year
c(own = own * nrow(traffic), rent = sum(need))
```

      own  rent 
    70080 11220 

``` r
own * nrow(traffic) / sum(need)
```

    [1] 6.245989

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
total <- sum(traffic$requests)
hours <- nrow(traffic)
c(total = total, hours = hours, average = total / hours)
```

          total       hours     average 
    8798564.000    8760.000    1004.402 

``` r
(total / hours) / max(traffic$requests)   # share used
```

    [1] 0.06617052

``` r
ranked <- data.frame(rank = seq_len(nrow(traffic)),
  requests = sort(traffic$requests, decreasing = TRUE))
ggplot(ranked, aes(rank, requests)) +
  geom_area(fill = "#0f7981") +
  geom_hline(yintercept = max(traffic$requests)) +
  geom_hline(yintercept = mean(traffic$requests),
             colour = "#8a4b00", linetype = "dashed") +
  annotate("text", x = 4400, y = 14200, label = "fullest hour") +
  annotate("text", x = 4400, y = 8500, label = "not used") +
  annotate("text", x = 6000, y = 2100, label = "average hour",
           colour = "#8a4b00") +
  scale_x_continuous(labels = \(x) format(x, big.mark = ",")) +
  scale_y_continuous(labels = \(x) format(x, big.mark = ",")) +
  labs(x = "Hours of the year, fullest first",
       y = "Requests in the hour")
```

{{% lectures/then %}}
Renting machines by the hour
{{% /lectures/then %}}
{{% /lectures/code %}}

## Next December is a guess

The director wants to buy once, so the machine must still be big enough next
December. We cannot know how full that hour will be. We can say what follows if
growth goes on, and there are two plain ways for it to go on.

{{% lectures/walkthrough id="2" %}}
If growth goes on, what is next year's fullest hour?
<!--slot-->

1.  The average hour in January and in December 2023.

    633 and 1,325 requests

2.  Say the next year multiplies by as much again.

    1,325 / 633 = 2.09 times

    15,179 × 2.09 = about 31,700

3.  Or say it adds as many requests again.

    1,325 + 692 = 2,017,
    which is 1.52 times

    15,179 × 1.52 = about 23,100

{{% lectures/result %}}

Our guess is somewhere around 23,000 to
32,000 requests in the fullest hour.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

On either guess, a machine that just fits this year is too small by the next.
The truth can also fall outside the range: a new program may arrive, or one may
be switched off. So write the guess down with its date, watch the peak each
month, and decide beforehand how full is too full.

{{% lectures/deeper %}}
Why this guess is rough
<!--slot-->

January to December is eleven months, and we have treated it as a full year. One
noisy hour stands for the peak. Because we wrote the simulation, we know that its
growth added equal steps, so the lower figure is the better one here. A real
planner does not get to look. Methods for series over time do better than two
averages, and they also need more than one year.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
month_mean <- tapply(traffic$requests,
                     format(traffic$date, "%m"), mean)
first <- month_mean[["01"]]
last <- month_mean[["12"]]
c(times = last / first, added = last - first)
```

         times      added 
      2.094176 692.547043 

``` r
max(traffic$requests) * c(last / first,
                          (last + last - first) / last)
```

    [1] 31787.49 23109.80

{{% /lectures/code %}}

## Somebody else's computer

A **data centre** is a building, or a large room, made for keeping many servers
running. It has power with something to take over when the mains fail, cooling,
locked doors, good network lines and somebody on duty. Our office has a kettle.

The other choice is the **cloud**. Somebody keeps computers in bulk. You take what you need over the network, more
or less of it at short notice, and the use is metered, often for money. That ability to grow and shrink is what
could give us a big machine on 4 December and a small one on Sunday, if our
programs are built to use it.

People say that the cloud is just somebody else's computer. That is true, and
somebody else may keep it better than we do. A review of cloud computing in health care
notes that large providers can spend more on security than many customers
can.[^1] Guidance from NIST allows that their backups may be better than
ours.[^2] A provider may also change its terms, perform unevenly or refuse
to let us inspect it.

{{% lectures/table %}}
<div class="table-scroll">

| Home | Who tends the machines | How we pay | Ask |
|:-----------------|:-----------------|:-----------------|:-----------------|
| Own room | Our staff | Much at the start, then upkeep | Who comes at night? |
| Space in a data centre | Our staff, in their building | Machines, then rent | Who can get there? |
| Cloud | The provider | As we use it | Where is it, and can we leave? |
| A mix | Both | Both | Who minds the join? |

</div>
<!--slot-->
Four homes for the platform.
{{% /lectures/table %}}

Distance counts too. A signal in a glass fibre covers about 200,000 kilometres a
second, so a server 10,000 kilometres away adds at least a tenth of a second to
each question and answer, and one screen may ask many times. And a far machine is
no use when the line is down, which is why a clinic must be able to
[work without it](/lectures/digital-health/ground/).

## Who does what

Renting does not hand over the whole job. <a href="#fig-layers" class="quarto-xref">Figure 4</a> is our own simple drawing
of the division, and a real contract may draw it differently.

<figure id="fig-layers">
<img src="figures/fig-layers-1.svg" alt="A grid of five tasks against four arrangements: own room, rented space, rented machines and rented program. Cells marked us or them. In the own room all five are us. In rented space the building is them. With rented machines the building and machines are them. With a rented program the building, machines, system software and program are them. Data and accounts are us in all four." loading="lazy">
<figcaption>Figure 4: Who looks after what, in a simplified picture. Renting moves work to the provider from the bottom up, and the data stay ours to answer for.</figcaption>
</figure>

This is often called **shared responsibility**. The provider may guard the door,
while the account of a nurse who left last spring is still ours to close. The
same NIST guidance says that the organisation that rents stays accountable for
the security and privacy of what it has handed over. So before signing, write
down who does each task, and who is telephoned at three in the morning.

{{% lectures/deeper %}}
NIST's words for the cloud
<!--slot-->

The United States standards institute NIST
defines cloud computing as "a model for enabling ubiquitous, convenient,
on-demand network access to a shared pool of configurable computing resources
(e.g., networks, servers, storage, applications, and services) that can be
rapidly provisioned and released with minimal management effort or service
provider interaction".[^3]

The same document names three services. With **software as a service** you
use the provider's program. With **platform as a service** you put your own
programs on the provider's tools. With **infrastructure as a service** you rent
processing, storage and networks, and run what you like on them, the system
software included.

It also names four ways to set a cloud up. A **private** cloud serves one
organisation, a **community** cloud several with shared concerns, a **public**
cloud anyone, and a **hybrid** cloud joins two or more. A private cloud need not
stand on your own premises, so the word says who uses it, and nothing about the
address.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
tasks <- c("Building,\npower", "Machines", "System\nsoftware",
           "The\nprogram", "Data and\naccounts")
homes <- c("Own\nroom", "Rented\nspace", "Rented\nmachines",
           "Rented\nprogram")
grid <- expand.grid(task = 1:5, home = 1:4)
theirs <- c(0, 1, 2, 4)[grid$home]    # how many tasks, from below
grid$who <- ifelse(grid$task <= theirs, "them", "us")
ggplot(grid, aes(home, task, fill = who)) +
  geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = who), colour = "white") +
  scale_fill_manual(values = c(them = "#8a4b00", us = "#0f7981"),
                    guide = "none") +
  scale_x_continuous(breaks = 1:4, labels = homes,
                     position = "top") +
  scale_y_continuous(breaks = 1:5, labels = tasks) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Where may the records lie?

The records officer has a pencilled list of questions ready, because rented
machines stand in some
country, their copies perhaps in another, and each place has its law. The review
warns that data in the cloud can be in more than one legal location at once, and
that a provider may move them without telling its user.

Rules on where data may be kept and handled, often called **data residency**,
differ between countries and change. We will not guess yours. Put these questions
to someone who knows the law, and get the answers into the contract.

1.  In which countries will the records, their copies and their backups lie?
2.  Whose authorities can demand them?
3.  May the provider move them, or let others handle them, without asking us?
4.  How do we get everything out, in what form, how soon and at what price?
5.  What is deleted afterwards, and how do we know?

The fourth is easy to postpone. A provider can close a service: the review
mentions a large company that was ending its service for people's own health
records, and gave users a year to download their data. Being unable to move
without great pain is called
**lock-in**, and it has
[a price](/lectures/digital-health/ownership/).

## A copy that has come back

Suppose the box under the desk meets the kettle. A second machine that keeps in step with the first is a **spare**. It takes over
when the first one breaks. It also copies a wrong deletion, faithfully, in the
same second. Last week's copy, on a disk beside the box, survives the deletion
and then shares the fire, the flood or the thief.

A **backup** is a copy of the data from an earlier moment, kept apart from the
original, that has been brought back at least once. Bringing it back is called
**restoring**. Until somebody has done it, we have only a file with a hopeful
name.

The engineer asks when anybody last brought back the copy of this platform.
Nobody in the office can say. A cloud provider may copy our data to several
places, but we would still have to ask whether any copy is from last week and who
can restore it. A contract should also say
[how long we can be without the data and how much we can lose](/lectures/digital-health/reliability/).

{{% lectures/deeper %}}
Power and carbon
<!--slot-->

A server draws power when it is busy and also when it waits. One estimate puts all
the world's data centres at around 1% of the world's electricity use.[^4] For scale
within health care, the National Health Service in England reckoned its carbon
footprint for 2019 at 25 million tonnes of carbon dioxide equivalent: 62% from
the things it bought, 24% from delivering care, and the rest from travel and from
services bought from private providers.[^5] Those headline shares do not
single out computers, so we cannot say from them what moving a server would save.
Ask a provider where its power comes from, and count the machines we would no
longer buy.

{{% /lectures/deeper %}}

## No order yet

Nobody wants the machine to stay beside the kettle. Past that, sensible people
differ. The engineer leans towards renting, because somebody there is awake at
night. The records officer wants the records where our own law reaches them. To
say which is cheaper takes real prices over several years.

Our answer for the province is a place with backed-up power and a person on duty,
rented or owned according to what the law allows, what we can pay every year and
who can do the work. That could well be a cloud, but we would not choose one
before the five questions have answers.

{{% lectures/takeaway %}}

A machine that only just managed the fullest hour of our simulated year,
15,179 requests, would use 7% of what it could
do. We place no order until the five questions about law and exit have answers,
and whatever home we choose needs backed-up power and a person on duty.

{{% /lectures/takeaway %}}

The director puts the cap back on the pen. Three things can be found out this
week without spending anything: how full the machine was in its busiest hour last
year, who is telephoned when it stops at night, and when somebody last restored a
backup.

[^1]: Kuo AMH (2011). Opportunities and challenges of cloud computing to
    improve health care services. *Journal of Medical Internet Research*.
    <https://doi.org/10.2196/jmir.1867>

[^2]: Jansen W, Grance T (2011). *Guidelines on Security and Privacy in
    Public Cloud Computing*. National Institute of Standards and Technology,
    Special Publication 800-144. <https://doi.org/10.6028/NIST.SP.800-144>

[^3]: Mell P, Grance T (2011). *The NIST Definition of Cloud Computing*.
    National Institute of Standards and Technology, Special Publication 800-145.
    <https://doi.org/10.6028/NIST.SP.800-145>

[^4]: Masanet E, Shehabi A, Lei N, Smith S, Koomey J (2020).
    Recalibrating global data center energy-use estimates. *Science*.
    <https://doi.org/10.1126/science.aba3758>

[^5]: Tennison I, Roschnik S, Ashby B, et al. (2021). Health care's
    response to climate change: a carbon footprint assessment of the NHS in
    England. *The Lancet Planetary Health*.
    <https://doi.org/10.1016/S2542-5196(20)30271-0>
