---
title: The Eight O'Clock Queue
description: >-
  Two nurses have nearly enough minutes for everybody who comes, yet in a
  simulated health centre people wait an hour. We replay the morning event by
  event, add a third nurse, then give people times to come instead, and ask who
  could keep one.
date: 2024-11-16T00:00:00.000Z
weight: 150
tags:
  - health-policy
  - r
math: true
aliases:
  - /lectures/health-system/queues/
  - /lectures/health-system/queues/slide/
params:
  kind: lecture
---


The door of the health centre opens at eight. On the second morning in the file,
31 people are standing at it before then, and it is raining.

"We have two nurses," says the director. "Give me a third and the queue goes."

"A third nurse is a salary," says the adviser. "Every month, for years. Will one
more nurse shorten the wait?"

[Water in the Bath](/lectures/health-systems/stocks/) followed nurses over years.
Now we follow them through one morning. The records officer brings a file of
20 of them. It is **simulated**: the centre and its patients are made by
computer. It holds when each patient came, when a nurse called them, and how many
minutes they had.

{{% lectures/code %}}

``` r
m <- read.csv("../files/mornings.csv")   # simulated
m$wait <- m$began - pmax(m$arrived, 0)   # from 8, or from arrival
days <- length(unique(m$morning))
door <- tapply(m$arrived < 0, m$morning, sum) # there before 8
c(mornings = days, patients = nrow(m), mean_wait = mean(m$wait),
  over_an_hour = mean(m$wait > 60))
```

        mornings     patients    mean_wait over_an_hour 
      20.0000000 1114.0000000   58.5028725    0.5008977 

{{% /lectures/code %}}

## On paper, two nurses will do

The 1,114 patients were taken in the order in which they came.
Waiting is counted from eight o'clock, or from arrival for those who come later.
The mean wait is 59 minutes, and
50 patients in 100 wait more than an hour.

The statistician does a sum first.

About 56 people come on a morning, and each needs
8.3 minutes with a nurse. That is 460 minutes of
work. Two nurses from eight to twelve have 480. On average there is time enough,
only just.

"Then why is my waiting room full?" asks the director.

{{% lectures/code %}}

``` r
per_day <- nrow(m) / days
each <- mean(m$minutes)
work <- per_day * each
c(patients = per_day, minutes_each = each, work = work,
  at_the_door = mean(door))
```

        patients minutes_each         work  at_the_door 
       55.700000     8.261759   460.180000    23.350000 

{{% /lectures/code %}}

## Everybody comes at eight

The sum spreads the work over four hours. The patients do not. On an ordinary
morning about 23 of them are at the door before it opens. Two
nurses need about 95 minutes to work
through that crowd, and whoever walks in at a quarter past eight joins the back.

<figure id="fig-arrival">
<img src="figures/fig-arrival-1.svg" alt="Waiting time in minutes against time of arrival, 1,114 dots. The mean rises from a few minutes for those who came before half past seven to about 100 just after eight, then falls steadily to about 35 after eleven." loading="lazy">
<figcaption>Figure 1: Those who come just after the door opens wait longest. Each dot is a simulated patient; the line joins the mean of each half hour.</figcaption>
</figure>

In <a href="#fig-arrival" class="quarto-xref">Figure 1</a>, those who arrive in the half hour after opening wait
96 minutes on average, and after eleven 33. Counted
from arrival, rain and all, everybody's mean wait is 65
minutes: our count forgives the closed door.

{{% lectures/code %}}

``` r
library(ggplot2)
cuts <- c(-90, -30, 0, 30, 60, 90, 120, 150, 180, 210)
slot <- cut(m$arrived, cuts)
line <- data.frame(x = tapply(m$arrived, slot, mean),
                   y = tapply(m$wait, slot, mean))
ggplot(m, aes(arrived, wait)) +
  geom_vline(xintercept = 0, linetype = "dashed",
             colour = "#484d54") +
  geom_point(alpha = 0.25, size = 1) +
  geom_line(data = line, aes(x, y), linewidth = 1.3,
            colour = "#8a4b00") +
  annotate("text", x = 4, y = 185, hjust = 0,
           label = "door opens", colour = "#484d54") +
  scale_x_continuous(breaks = seq(-60, 180, 60),
                     labels = clock(seq(-60, 180, 60))) +
  labs(x = "Arrived", y = "Waited (minutes)")
```

``` r
early_after <- mean(m$wait[m$arrived >= 0 & m$arrived < 30])
late <- mean(m$wait[m$arrived >= 180])
from_arrival <- mean(m$began - m$arrived)
c(first_half_hour = early_after, after_11 = late,
  counted_from_arrival = from_arrival)
```

         first_half_hour             after_11 counted_from_arrival 
                96.34839             33.17111             65.39282 

{{% /lectures/code %}}

## A clock that jumps

To ask "what if" we need a copy of the morning that we may change. It need not
tick minute by minute. Only two things change anything: somebody arrives, or
a nurse finishes. So we keep a list of what is coming, jump to the nearest item,
deal with it, and add whatever it causes.

{{% lectures/walkthrough id="1" %}}
Five patients and one nurse: who waits, and how long?
<!--slot-->

1.  Take five invented patients: when each comes, and the minutes each needs.

    A: 7:50, 10 min

    B: 7:55, 6 min

    C: 8:05, 12 min

    D: 8:30, 5 min

    E: 8:32, 8 min

2.  The door opens. The nurse takes A, and we add an event to the list: A is done
    at 8:10. B waits.

    8:00 A starts

3.  C arrives and queues. Then the clock jumps to each end of a visit, and the
    nurse takes the next in line.

    8:10 B starts, done 8:16

    8:16 C starts, done 8:28

4.  At 8:28 nobody is there. The next event is D.

    8:30 D starts, done 8:35

5.  E arrives while D is inside.

    8:35 E starts, done 8:43

6.  Add the waits and share them out.

    0 + 10 + 11 + 0 + 3 = 24 minutes

    24 / 5 = 4.8 minutes

{{% lectures/result %}}

The mean wait is 4.8 minutes, and the nurse still sat idle from
8:28 to 8:30.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
five <- data.frame(who = c("A", "B", "C", "D", "E"),
  arrived = c(-10, -5, 5, 30, 32), minutes = c(10, 6, 12, 5, 8))
five$began <- morning(five$arrived, five$minutes, nurses = 1)
five$done <- five$began + five$minutes
five$wait <- five$began - pmax(five$arrived, 0)
five
```

      who arrived minutes began done wait
    1   A     -10      10     0   10    0
    2   B      -5       6    10   16   10
    3   C       5      12    16   28   11
    4   D      30       5    30   35    0
    5   E      32       8    35   43    3

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is **discrete-event simulation**: a list of events, a clock that jumps from
one to the next, people who queue, and something there is too little of. A task
force of two societies, for health economics and for medical decisions, advises
it "when the problem under study involves constrained or limited
resources".[^1] Our program does what you just did, with two nurses.

{{% lectures/code %}}

``` r
morning <- function(arrive, minutes, nurses = 2) {
  line <- order(arrive)          # first come, first served
  at <- pmax(arrive[line], 0)    # the door opens at minute 0
  done <- rep(Inf, nurses)       # Inf: this nurse is free
  began <- numeric(length(at))
  came <- 0
  called <- 0
  while (called < length(at)) {
    # jump to the next event: an arrival, or a nurse finishing
    coming <- if (came < length(at)) at[came + 1] else Inf
    now <- min(coming, done)
    if (coming == now) came <- came + 1
    done[done == now] <- Inf
    while (called < came && any(done == Inf)) {
      called <- called + 1
      free <- which(done == Inf)[1]
      began[line[called]] <- now
      done[free] <- now + minutes[line[called]]
    }
  }
  began                          # when each was called
}
```

{{% lectures/then %}}
Five patients and one nurse: who waits, and how long?
{{% /lectures/then %}}
{{% /lectures/code %}}

## First, the mornings we know

Before changing anything, we give the program the arrivals and minutes of the
20 mornings and ask it who was called when.

It returns all 1,114 starting times. Do not applaud. The file was made
by the same rule that the program follows. A real morning would not come back so
neatly: a nurse is called away, somebody is let in first. Still, a model that
cannot give back the mornings we know has no business with mornings nobody has
seen.

Twenty mornings are few, so we make new ones. Put all 1,114
patients in a box, as cards. For each new morning, take the head count of one of
the 20 at random, and draw that many cards, putting each back.

A thousand such mornings give a mean wait of 59 minutes, so the
cards behave like the file. Single mornings are all over the place: nine in ten
lie between 25 and 90 minutes. Judge a change by
one Monday and you have mostly measured Monday.

{{% lectures/code %}}

``` r
again <- unlist(lapply(split(m, m$morning),
  function(d) morning(d$arrived, d$minutes)))
round(c(mean_wait = mean(again - pmax(m$arrived, 0)),
  largest_miss = max(abs(again - m$began))), 2)
```

       mean_wait largest_miss 
            58.5          0.0 

``` r
set.seed(1116)
size <- as.vector(table(m$morning))
draw <- function() {
  n <- sample(size, 1)
  d <- m[sample(nrow(m), n, replace = TRUE),
         c("arrived", "minutes", "kind")]
  d$u <- runif(n)  # kept for a later question
  d
}
new <- replicate(1000, draw(), simplify = FALSE)
# one morning under one plan: the waits, and when work ends
try_on <- function(d, nurses = 2, arrive = d$arrived,
                   minutes = d$minutes) {
  began <- morning(arrive, minutes, nurses)
  list(wait = began - pmax(arrive, 0), end = max(began + minutes))
}
# all 1,000 mornings under one plan
run <- function(plan) {
  r <- lapply(new, plan)
  data.frame(total = sapply(r, function(x) sum(x$wait)),
             n = sapply(r, function(x) length(x$wait)),
             end = sapply(r, function(x) x$end))
}
pooled <- function(r) sum(r$total) / sum(r$n)
two <- run(function(d) try_on(d))
range90 <- quantile(two$total / two$n, c(0.05, 0.95))
c(mean_wait = pooled(two), range90)
```

    mean_wait        5%       95% 
     58.68514  25.18660  90.11478 

{{% /lectures/code %}}

## Luck makes a queue too

One more test. For one tidy kind of queue, mathematicians have a formula. People
come by chance, at a steady rate, all day. Visits are mostly short and now and
then very long. There are two nurses and no closing time.

Say somebody comes every 5 minutes on average and a visit takes 8. Our program
should land on the formula.

The nurses are then busy 80 minutes in 100. The formula says
14.2 minutes of waiting. Four runs of the
program, each of 100,000 patients, find between 13.3
and 14.7.

Now take the luck out. Somebody comes exactly every 5 minutes, and every visit
takes exactly 8. The averages are unchanged, and nobody ever waits. What builds
the queue is **variation**. A nurse left idle at ten past nine cannot save those
minutes for the two who walk in together at twenty past.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Mean wait against the share of time the nurses are busy. A curve stays low, about 3 minutes at 50 per cent and 13 at 80, then shoots up to about 73 at 95 per cent. The dots from the program lie on or near the line." loading="lazy">
<figcaption>Figure 2: The busier the nurses, the faster the wait grows. A simulated textbook queue: dots are our program, the line is the formula.</figcaption>
</figure>

So our morning has two troubles at once, a crowd and luck. The formula cannot
describe it, since it starts with a crowd and ends around noon. That is why we
simulate.

{{% lectures/takeaway %}}

Enough nurses on average does not mean a free nurse when somebody arrives.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The formula for a simple queue, and what it assumes
<!--slot-->

Queueing texts call this queue M/M/c. The two letters M say that arrivals come at
random at a steady rate (a Poisson process) and that visit times are exponential.
The c is the number of nurses. It further assumes first come first served, nobody
giving up, and a queue that has run long enough to forget how it began. The load
must be below the number of nurses, or the queue grows for ever.

With \(\lambda\) arrivals a minute, \(\mu\) visits a nurse can finish a minute,
\(a = \lambda / \mu\) and \(c\) nurses, the chance that an arrival must wait is

$$C = \frac{\frac{a^c}{c!}\,\frac{c}{c-a}}
{\sum_{k=0}^{c-1} \frac{a^k}{k!} + \frac{a^c}{c!}\,\frac{c}{c-a}}$$

and the mean wait is

$$W = \frac{C}{c\mu - \lambda}$$

The four runs gave
13.3, 13.7, 14.7, 14.3 minutes, around the formula's
14.2. At 95 in 100 busy, runs stray much
further, because long queues take very long to average out. Agreement here
checks the program's bookkeeping. It says nothing about whether our morning is
described well.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# the formula for this queue (see "Going deeper")
formula_wait <- function(gap, each = 8, nurses = 2) {
  a <- each / gap                  # nurses' worth of work
  k <- 0:(nurses - 1)
  top <- a^nurses / factorial(nurses) * nurses / (nurses - a)
  must_wait <- top / (sum(a^k / factorial(k)) + top)
  must_wait / (nurses / each - 1 / gap)
}
# our program on the same queue, the first 5% left out
tidy <- function(gap, people = 1e5) {
  arrive <- cumsum(rexp(people, 1 / gap))
  minutes <- rexp(people, 1 / 8)
  wait <- morning(arrive, minutes) - arrive
  mean(wait[-seq_len(people / 20)])
}
busy <- c(0.5, 0.6, 0.7, 0.8, 0.9, 0.95)
gaps <- 8 / (2 * busy)
set.seed(8)
found <- sapply(gaps, tidy)
# three more runs at 80 in 100 busy, to see the chance in it
runs <- sapply(1:3, function(s) {
  set.seed(s)
  tidy(5)
})
at80 <- c(found[4], runs)
# the same averages with no luck in them
even <- morning(seq(0, by = 5, length.out = 1000), rep(8, 1000))
regular <- mean(even - seq(0, by = 5, length.out = 1000))
rbind(busy, formula = sapply(gaps, formula_wait), found)
```

                [,1]     [,2]     [,3]     [,4]     [,5]     [,6]
    busy    0.500000 0.600000 0.700000  0.80000  0.90000  0.95000
    formula 2.666667 4.500000 7.686275 14.22222 34.10526 74.05128
    found   2.774493 4.470116 7.666131 13.26109 33.44034 72.68476

``` r
round(at80, 1)
```

    [1] 13.3 13.7 14.7 14.3

``` r
grid <- seq(0.45, 0.955, 0.005)
smooth <- data.frame(busy = 100 * grid,
  wait = sapply(8 / (2 * grid), formula_wait))
dots <- data.frame(busy = 100 * busy, wait = found)
ggplot(smooth, aes(busy, wait)) +
  geom_line(colour = "#8a4b00", linewidth = 1) +
  geom_point(data = dots, size = 3.5) +
  annotate("text", x = 50, y = 45, hjust = 0, colour = "#8a4b00",
           label = "line: formula") +
  annotate("text", x = 50, y = 58, hjust = 0, colour = "#0f7981",
           label = "dots: program") +
  labs(x = "Time the nurses are busy (%)",
       y = "Mean wait (minutes)")
```

{{% /lectures/code %}}

## A third nurse, or a sheet of times

Now change one thing: a third nurse, with the same people arriving at the same
times. Then try something cheaper instead. Keep two nurses and give each patient
a time to come, spread evenly from 8:00 to 11:30, in the order in which they used
to arrive.

{{% lectures/table %}}
<div class="table-scroll">

| Plan                      | Mean wait (min) | Last one done |
|:--------------------------|----------------:|--------------:|
| Two nurses, as now        |              59 |         12:01 |
| A third nurse             |              27 |         11:36 |
| A fourth nurse            |              16 |         11:35 |
| Two nurses, times to come |              15 |         12:08 |

</div>
<!--slot-->
Simulated: averages of the 20 known mornings, replayed.
{{% /lectures/table %}}

The director is right about the third nurse.
The sheet of times does better with no new nurse, about as well as a fourth. On the thousand new
mornings, the same ones for every plan, it beats the third nurse on
92 in 100.

{{% lectures/keynumber %}}
15 minutes
<!--slot-->

mean wait with two nurses and times spread over the morning, on the 20 simulated
mornings, if everybody comes when asked.

{{% /lectures/keynumber %}}

"Print the sheet," says the adviser. Look at the last column first. With the
sheet the nurses finish at 12:08 instead of
12:01, because early on one of them sometimes has nobody to
see.

{{% lectures/code %}}

``` r
sheet <- function(arrive) {
  time <- numeric(length(arrive))
  time[order(arrive)] <- seq(0, 210, length.out = length(arrive))
  time
}
known <- split(m, m$morning)
on_known <- function(plan) {
  r <- lapply(known, plan)
  c(wait = mean(unlist(lapply(r, function(x) x$wait))),
    end = mean(sapply(r, function(x) x$end)))
}
plans <- list(
  "Two nurses, as now" = function(d) try_on(d),
  "A third nurse" = function(d) try_on(d, 3),
  "A fourth nurse" = function(d) try_on(d, 4),
  "Two nurses, times to come" = function(d)
    try_on(d, arrive = sheet(d$arrived)))
on20 <- sapply(plans, on_known)
all4 <- lapply(plans, run)
round(on20)
```

         Two nurses, as now A third nurse A fourth nurse Two nurses, times to come
    wait                 59            27             16                        15
    end                 241           216            215                       248

``` r
round(sapply(all4, pooled))
```

           Two nurses, as now             A third nurse            A fourth nurse 
                           59                        27                        16 
    Two nurses, times to come 
                           15 

``` r
rate <- function(r) r$total / r$n
beats <- mean(rate(all4[[4]]) < rate(all4[[2]]))
beats
```

    [1] 0.921

{{% /lectures/code %}}

## Who can keep an appointment?

The sheet's number rests on two assumptions: people come when asked, and nobody
is hurt by being asked.

"They come on the morning bus," says the health officer. "There is one."

So we let only some keep their time. The rest arrive as before.

<figure id="fig-keep">
<img src="figures/fig-keep-1.svg" alt="Mean wait against the share who keep their time. It falls from 59 minutes when nobody does to 15 when everybody does, and crosses the dashed line for a third nurse, 27 minutes, at about 65 per cent." loading="lazy">
<figcaption>Figure 3: The sheet matches a third nurse only if about 65 in 100 keep their time. Mean wait over 1,000 simulated mornings with two nurses.</figcaption>
</figure>

With half keeping their time the wait is 34 minutes (<a href="#fig-keep" class="quarto-xref">Figure 3</a>),
better than now and worse than a third nurse. The sheet needs about
65 in 100.

And who can be given a time? Somebody with high blood pressure who is due next
month, yes. A child who woke up with a fever, no. Blood pressure is only
31 visits in 100 in our file. Suppose
they alone get times, late in the morning, after the crowd.

The best of three late time slots we tried gives 30 minutes.
It helps, and still falls short of a third nurse.

Being asked can also hurt. A person told at eight to return at eleven may have no
bus home and back. Waiting moved from the bench to the kitchen leaves our count
and stays in the day. And somebody very ill must be seen first, whatever the
sheet says. Our program knows no such rule.

It has been tried. Three antenatal clinics in Mozambique let women choose an hour
for their next visit.[^2] Those arriving before opening fell from 62 in
100 to 22, and waits of about three hours fell by about 100 minutes, though about
half still came before their hour. This was a before and after pilot with one
clinic for comparison, so take the size with care.

{{% lectures/code %}}

``` r
share <- seq(0, 1, 0.1)
kept <- sapply(share, function(p) pooled(run(function(d)
  try_on(d, arrive = ifelse(d$u < p, sheet(d$arrived),
                            d$arrived)))))
third <- pooled(all4[[2]])
need <- approx(kept, share, third)$y
rbind(share, wait = round(kept))
```

          [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8] [,9] [,10] [,11]
    share    0  0.1  0.2  0.3  0.4  0.5  0.6  0.7  0.8   0.9     1
    wait    59 54.0 49.0 44.0 39.0 34.0 29.0 25.0 20.0  17.0    15

``` r
need
```

    [1] 0.64746

``` r
ggplot(data.frame(share = 100 * share, wait = kept),
       aes(share, wait)) +
  geom_hline(yintercept = third, linetype = "dashed",
             colour = "#8a4b00") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(size = 2.5) +
  annotate("text", x = 0, y = third - 4, hjust = 0,
           label = "a third nurse", colour = "#8a4b00") +
  scale_y_continuous(limits = c(0, 62)) +
  labs(x = "Keep their time (%)", y = "Mean wait (minutes)")
```

``` r
window <- function(from, to) pooled(run(function(d) {
  a <- d$arrived
  bp <- d$kind == "blood pressure"
  a[bp] <- seq(from, to, length.out = sum(bp))
  try_on(d, arrive = a)
}))
booked <- c("9:30 to 11:30" = window(90, 210),
            "10:00 to 12:00" = window(120, 240),
            "10:30 to 12:00" = window(150, 240))
round(booked)
```

     9:30 to 11:30 10:00 to 12:00 10:30 to 12:00 
                37             32             30 

{{% /lectures/code %}}

## Two more ideas

"Give blood pressure its own afternoon," says the doctor. Suppose they all move
to the afternoon of the same day, with the same habits as before.

"Put a volunteer at the door," says the engineer, "to take a first look: measure,
write it down." Suppose that saves the nurse 2 minutes a patient, a figure we
made up. The volunteer is one more person to queue for.

<figure id="fig-options">
<img src="figures/fig-options-1.svg" alt="Seven plans with a dot and a wide line each. Mean waits: two nurses as now 59 minutes, a third nurse 27, a fourth 16, times for everybody 15, blood pressure in the afternoon 26, volunteer taking 2 minutes 37, taking 4 minutes 61. The lines overlap widely." loading="lazy">
<figcaption>Figure 4: Mean waits over 1,000 simulated mornings (dots). Nine single mornings in 10 fall within the line.</figcaption>
</figure>

The afternoon gives 26 minutes, much like a third nurse.
It is free only if the nurses had nothing to do after lunch, which the model
cannot know. A volunteer who takes 2 minutes brings the wait to
37. One who takes 4 gives 61, worse than
now. The queue has moved to the volunteer.

One more change shortens the queue wonderfully. People go home.

Suppose anybody not called within 90 minutes gives up. Those who are seen have
waited 44 minutes on average, with no new nurse, and about
5 people a morning leave unseen. Before praising a short queue, ask
who left it.

{{% lectures/code %}}

``` r
afternoon <- run(function(d) {
  bp <- d$kind == "blood pressure"
  am <- try_on(d[!bp, ])
  pm <- try_on(d[bp, ])
  list(wait = c(am$wait, pm$wait), end = am$end)
})
volunteer <- function(d, takes, saves = 2) {
  seen <- morning(d$arrived, rep(takes, nrow(d)), 1)
  short <- pmax(d$minutes - saves, 1)
  called <- morning(seen + takes, short)
  # waiting is all the time with nobody looking after you
  list(wait = called - takes - pmax(d$arrived, 0),
       end = max(called + short))
}
quick <- run(function(d) volunteer(d, 2))
slow <- run(function(d) volunteer(d, 4))
round(c(afternoon = pooled(afternoon), quick = pooled(quick),
        slow = pooled(slow)))
```

    afternoon     quick      slow 
           26        37        61 

``` r
ties <- mean(rate(afternoon) < rate(all4[[2]]))
ties
```

    [1] 0.599

``` r
results <- c(all4, list(afternoon, quick, slow))
name <- c("Two nurses,\nas now", "A third nurse",
  "A fourth nurse", "Times for\neverybody",
  "Blood pressure\nafter lunch", "Volunteer,\n2 minutes",
  "Volunteer,\n4 minutes")
shown <- data.frame(plan = factor(name, rev(name)),
  mean = sapply(results, pooled),
  low = sapply(results, function(r) quantile(rate(r), 0.05)),
  high = sapply(results, function(r) quantile(rate(r), 0.95)))
ggplot(shown, aes(mean, plan)) +
  geom_linerange(aes(xmin = low, xmax = high), linewidth = 1,
                 colour = "#0f7981") +
  geom_point(size = 3.5) +
  geom_text(aes(label = round(mean)), vjust = -0.8) +
  scale_x_continuous(limits = c(0, NA)) +
  labs(x = "Mean wait (minutes)", y = NULL)
```

``` r
go_home <- function(d, limit = 90) {
  line <- order(d$arrived)
  at <- pmax(d$arrived[line], 0)
  free <- c(0, 0)
  wait <- rep(NA, length(at))    # NA: went home
  for (i in seq_along(at)) {
    k <- which.min(free)
    start <- max(free[k], at[i])
    if (start - at[i] <= limit) {
      wait[i] <- start - at[i]
      free[k] <- start + d$minutes[line[i]]
    }
  }
  wait
}
left <- lapply(new, go_home)
stayed <- mean(unlist(left), na.rm = TRUE)
gone <- mean(sapply(left, function(w) sum(is.na(w))))
c(wait_of_those_seen = stayed, gone_each_morning = gone)
```

    wait_of_those_seen  gone_each_morning 
              44.17798            4.62700 

{{% /lectures/code %}}

## A short queue does not stay short

"And when word gets round?" asks the adviser. We do not know how many more would
come, so we try.

With a third nurse the wait is back to 58 minutes once half as
many people again come. The sheet, still ending at 11:30, goes from
15 to 24 minutes with only a tenth more. A
shorter wait is an invitation, and
[The Cure That Filled the Queue](/lectures/health-systems/feedback/) shows where
that leads. More people seen may be just what we want. In Mozambique the share of
women with four or more antenatal visits rose by about 16 points. The authors
could not rule out other causes, and saw no rise in patient numbers during the
study.

{{% lectures/code %}}

``` r
more <- function(times, plan) {
  set.seed(60)
  r <- replicate(1000, {
    n <- round(times * sample(size, 1))
    d <- m[sample(nrow(m), n, replace = TRUE), ]
    w <- plan(d)$wait
    c(sum(w), n)
  })
  sum(r[1, ]) / sum(r[2, ])
}
third_more <- sapply(c(1, 1.25, 1.5), more, plan = plans[[2]])
sheet_more <- sapply(c(1, 1.1, 1.25), more, plan = plans[[4]])
round(third_more)
```

    [1] 27 41 58

``` r
round(sheet_more)
```

    [1] 15 24 38

{{% /lectures/code %}}

## What to tell the director

For upstairs, our line is this: before paying a salary, try times
with those who can be booked, let them choose the hour, and count over many
mornings who keeps it. If too few do, the nurse is back on the table. The model
cannot say whether they will. It knows nothing of a nurse's break, or of a
patient who sees the queue and turns round.

And write the model down so that somebody else can build it again. There is a
checklist for that, **STRESS** (Strengthening The Reporting of Empirical
Simulation Studies), with 20 items for discrete-event simulation.[^3]

{{% lectures/deeper %}}
Our model, under the headings of the STRESS list
<!--slot-->

The authors group the items into six parts.[^4]

<div class="table-scroll">

| Part            | Here                                           |
|:----------------|:-----------------------------------------------|
| Objectives      | Mean wait at one centre under a few plans      |
| Logic           | Two nurses, first come first served, door at 8 |
| Data            | 20 simulated mornings, drawn again as cards    |
| Experimentation | 1,000 mornings, the same for every plan        |
| Implementation  | Base R, an event list, fixed seeds             |
| Code access     | Folded on this page                            |

</div>

Drawing cards assumes that one patient's arrival tells nothing about the next.
A family that comes together, or a market day, would break that. The sheet
spreads each morning's own number of people, which a clerk cannot know in
advance. So we also try a printed one: four people every quarter hour.

It gives 16 minutes. With 1,000 mornings the chance error of a
mean (its standard error) is about 0.6 minutes, far smaller
than the spread between single mornings. It includes no doubt about whether the
20 mornings are typical.

We made the file ourselves, so we know what is in it. About half of the patients
come around eight, the rest evenly until half past eleven, and visits are longest
for a new complaint.

{{% lectures/code %}}

``` r
block <- run(function(d) {
  place <- rank(d$arrived, ties.method = "first") - 1
  try_on(d, arrive = 15 * (place %/% 4))
})
se <- sd(rate(two)) / sqrt(1000)
round(c(printed_sheet = pooled(block), now = pooled(two),
        standard_error = se), 2)
```

     printed_sheet            now standard_error 
             16.24          58.69           0.62 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

"One last thing," says the doctor. "In your computer a patient is some minutes
and a time of arrival. All alike, but for that."

Lives are not. To ask whom a policy helps over twenty years, we have to follow
people one at a time, each with their own age, pressure and luck. That is
[Twenty Thousand Lives, One at a Time](/lectures/health-systems/microsimulation/).

[^1]: Karnon J, Stahl J, Brennan A, Caro JJ, Mar J, Möller J. Modeling using
    discrete event simulation: a report of the ISPOR-SMDM Modeling Good Research
    Practices Task Force-4. *Value in Health*. 2012;15(6):821-827.
    <https://doi.org/10.1016/j.jval.2012.04.013>

[^2]: Steenland M, Dula J, de Albuquerque A and others. Effects of
    appointment scheduling on waiting time and utilisation of antenatal care in
    Mozambique. *BMJ Global Health*. 2019;4(6):e001788.
    <https://doi.org/10.1136/bmjgh-2019-001788>

[^3]: Monks T, Currie CSM, Onggo BS, Robinson S, Kunc M, Taylor SJE.
    Strengthening the reporting of empirical simulation studies: introducing the
    STRESS guidelines. *Journal of Simulation*. 2019;13(1):55-67.
    <https://doi.org/10.1080/17477778.2018.1442155>

[^4]: Taylor SJE, Anagnostou A, Currie C, Monks T, Onggo BS, Kunc M,
    Robinson S. Applying the STRESS guidelines for reproducibility in modeling
    and simulation: application to a disease modeling case study. *Winter
    Simulation Conference*. 2018. <https://doi.org/10.1109/WSC.2018.8632405>
