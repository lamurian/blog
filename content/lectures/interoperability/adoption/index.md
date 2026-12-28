---
title: The System Nobody Used
description: >-
  A record system that passed every test is soon covered in paper notes. A small
  simulated front desk shows how two more minutes a patient can double the
  waiting, and what to watch, ask and plan before buying.
date: 2023-11-18T00:00:00.000Z
weight: 230
tags:
  - interoperability
  - implementation
  - simulation
  - r
math: true
params:
  kind: lecture
---


The screen at the front desk of our
[heart clinic](/lectures/interoperability/information/) wears a fringe of yellow
paper notes. The old paper book lies open under the desk, and the queue reaches
the door. The new system behind those notes, a program for writing patients down,
went in a month ago. It passed every test, and it even warns about blood pressure
with [alerts](/lectures/interoperability/decision-support/) that have been thinned
out. The director, who runs the clinic, paid for it.

"It is a very good system," says the director. "People resist change."

The explanation comes with a cure, which is more training and a memo saying that
the notes must go. By Friday the memo is on the wall and a new note is on the
screen. The records officer, who keeps the clinic's files, asks something
more useful than who is resisting. "Why does a good system fail in a good
hospital?"

## What two minutes cost

The seller did mention one cost. Writing a patient down takes about two minutes
longer. "Who cannot spare two minutes?" says the director.

To find out, we invent a desk, numbers and all, and let the computer play through
its mornings, which is called a **simulation**. One nurse sits there from eight
o'clock. A patient used to take 8 minutes and now takes 10. Six patients are
enough to test the director's idea that each is held up by 2 minutes.

{{% lectures/walkthrough id="1" %}}
How long do six invented patients wait?
<!--slot-->

1.  They arrive this many minutes after eight.

    0, 7, 15, 25, 32, 40

2.  At 8 minutes each, the desk is seldom taken for long. Their waits, in
    minutes:

    0, 1, 1, 0, 1, 1

3.  At 10 minutes each, the second arrives at minute 7 and finds the
    desk taken until minute 10.

    10 - 7 = 3

4.  Carry on down the line. The waits are now:

    0, 3, 5, 5, 8, 10

5.  Share each total among the six.

    4 / 6 = 0.7

    31 / 6 = 5.2

{{% lectures/result %}}

Each patient takes 2 minutes longer at the desk, but the average wait grows by
4.5 minutes, and the last of the six
now waits 10.

{{% /lectures/result %}}
{{% lectures/formula %}}

Patient \(i\) is seen as soon as both the patient and the desk are ready:

$$s_i = \max(a_i, e_{i-1})$$

$$w_i = s_i - a_i$$

\(a_i\) is the arrival, \(s_i\) the start, \(w_i\) the wait, and \(e_{i-1}\)
the moment the desk finished with the patient before (zero for the first).

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# When does the desk start and finish with each patient?
queue <- function(arrive, minutes) {
  start <- end <- numeric(length(arrive))
  free <- 0  # when the desk is next free
  for (i in seq_along(arrive)) {
    start[i] <- max(arrive[i], free)
    free <- end[i] <- start[i] + minutes[i]
  }
  data.frame(arrive, start, end, wait = start - arrive)
}

arrive <- c(0, 7, 15, 25, 32, 40)  # minutes after eight
old <- queue(arrive, rep(8, 6))
new <- queue(arrive, rep(10, 6))
rbind(old = old$wait, new = new$wait)
```

        [,1] [,2] [,3] [,4] [,5] [,6]
    old    0    1    1    0    1    1
    new    0    3    5    5    8   10

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The extra minutes are handed down the line, and pile up until a pause in the
arrivals lets the desk catch up. In <a href="#fig-six" class="quarto-xref">Figure 1</a> the pauses fill up.

<figure id="fig-six">
<img src="figures/fig-six-1.svg" alt="Two panels of six rows, one row for each invented patient. With 8 minutes each, the thick bars follow each other with hardly any thin waiting line. With 10 minutes each, the waiting lines grow from one patient to the next, up to 10 minutes for the sixth." loading="lazy">
<figcaption>Figure 1: Six invented patients. A dot marks an arrival, a thin line is waiting and a thick bar is time at the desk.</figcaption>
</figure>

Six patients are an anecdote. So we play 5,000 invented mornings, each with 24
patients arriving at random before noon, who need 8 minutes on average. Then the
same patients come again, and each takes exactly 2 minutes longer.

<figure id="fig-morning">
<img src="figures/fig-morning-1.svg" alt="Two lines of average waiting time against the time of arrival, from eight to noon. The line for 8 minutes each rises gently and levels off. The line for 10 minutes each starts near it and climbs all morning, ending far higher." loading="lazy">
<figcaption>Figure 2: 5,000 simulated mornings at an invented desk. The later a patient arrives, the further the two ways drift apart.</figcaption>
</figure>

In <a href="#fig-morning" class="quarto-xref">Figure 2</a> only the old way settles down.

{{% lectures/table %}}
<div class="table-scroll">

| Invented desk               | 8 min each | 10 min each |
|:----------------------------|-----------:|------------:|
| Average wait                |     10 min |      20 min |
| Wait more than half an hour |         7% |         26% |
| Desk finishes, on average   |      12:12 |       12:32 |

</div>
<!--slot-->
Simulated: what the seller counted as two minutes.
{{% /lectures/table %}}
{{% lectures/keynumber %}}
10 minutes
<!--slot-->

of extra waiting for the average patient, from 2 extra minutes of typing at this
invented desk.

{{% /lectures/keynumber %}}

Counting the minutes shows why. The old way filled, on average, 24 × 8 =
192 minutes of a morning of 240. The new way fills 24 × 10 = 240. The
spare minutes had let the desk recover when three people
came at once.

{{% lectures/takeaway %}}

At our invented desk, 2 extra minutes a patient took the average wait from
10 to 20 minutes. At a desk with no minutes to spare,
a small delay becomes a long line.

{{% /lectures/takeaway %}}

At a desk with half as many patients, 12 a morning, the same change adds only
1.5 minutes of waiting. So what a
system costs depends on how full the place already was.

The simulation only prices the change, and a better record may be worth it. Its
patients never give up, and its nurse never hurries. The two minutes are invented
too: a review of 23 studies found that terminals by the bed or at a central
station cut nurses' documenting time by about a quarter, while bedside systems
added to that of doctors.[^1]

{{% lectures/deeper %}}
Quieter desks, and appointments
<!--slot-->

The same invented desk with other loads, 2,000 mornings each, and once with 24
patients given appointments ten minutes apart, who all come on time.

{{% lectures/table %}}
<div class="table-scroll">

| Patients   | 8 min each | 10 min each |
|:-----------|-----------:|------------:|
| 12         |        2.6 |         4.1 |
| 18         |        5.2 |         9.2 |
| 24         |       10.1 |        20.2 |
| 24, booked |        2.2 |         8.3 |

</div>
<!--slot-->
Average wait in minutes, all simulated.
{{% /lectures/table %}}

Appointments spread the arrivals, so the old way hardly queues at all. The extra
two minutes still pile up, since the desk has no slack left, but from a lower
start. Real patients come early and late, which puts some of the randomness back.

{{% lectures/code %}}

``` r
set.seed(232)
booked <- rowMeans(replicate(2000, {
  usual <- rgamma(24, shape = 4, scale = 2)
  times <- seq(0, 230, by = 10)
  c(old = mean(queue(times, usual)$wait),
    new = mean(queue(times, usual + 2)$wait))
}))
round(booked, 1)
```

    old new 
    2.2 8.3 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

A formula can do some of this without a computer, under stricter rules.

{{% lectures/deeper %}}
The queueing formula, and why a morning differs from forever
<!--slot-->

Let patients arrive at random at a steady rate of \(\lambda\) a minute, with one
desk that needs \(S\) minutes for a patient, each time independent of the others.
The share of time the desk is busy
is <span class="lc-nowrap">\(\rho\),</span> the rate times the average of <span class="lc-nowrap">\(S\).</span> If the desk runs for ever and
\(\rho\) is below 1, the average wait settles at

$$W = \frac{\lambda \, E[S^2]}{2 (1 - \rho)}$$

where \(E[S^2]\) is the average of the squared time at the desk. This is the
Pollaczek-Khinchine formula.

For 8 minutes each it gives
20 minutes, about twice
our simulated 10: our mornings start with an empty room and end
before the queue has grown to its full length. For 10 minutes each, \(\rho\) is
1 and the formula divides by zero. A desk like that, open for ever, would see its
queue grow without end. Noon is what saves it.

The bottom of the fraction is the lesson. As \(\rho\) nears 1 it nears zero, and
the wait shoots up. Uneven times at the desk raise the top, so steadiness helps
as well as speed.

{{% lectures/code %}}

``` r
rate <- 24 / 240                # arrivals a minute
minutes <- 4 * 2                # mean of our gamma times
spread <- 4 * 2^2               # their variance
busy <- rate * minutes
rate * (spread + minutes^2) / (2 * (1 - busy))
```

    [1] 20

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
both <- rbind(cbind(old, patient = 1:6, desk = "8 minutes each"),
              cbind(new, patient = 1:6, desk = "10 minutes each"))
both$desk <- factor(both$desk, unique(both$desk))
ggplot(both, aes(y = patient)) +
  geom_segment(aes(x = arrive, xend = start, yend = patient),
               colour = "#8a4b00", linewidth = 1.2) +
  geom_segment(aes(x = start, xend = end, yend = patient),
               colour = "#0f7981", linewidth = 5) +
  geom_point(aes(x = arrive), colour = "#161c26", size = 2.5) +
  facet_wrap(~desk, ncol = 1) +
  scale_y_reverse(breaks = 1:6) +
  labs(x = "Minutes after eight o'clock", y = "Patient")
```

``` r
one_morning <- function(patients, extra = 2) {
  arrive <- sort(runif(patients, 0, 240))  # eight until noon
  usual <- rgamma(patients, shape = 4, scale = 2)  # mean 8
  old <- queue(arrive, usual)
  new <- queue(arrive, usual + extra)
  data.frame(arrive, old = old$wait, new = new$wait,
             old_end = max(old$end), new_end = max(new$end))
}

set.seed(230)
mornings <- do.call(rbind,
  replicate(5000, one_morning(24), simplify = FALSE))
round(colMeans(mornings[, c("old", "new")]), 1)
```

     old  new 
    10.1 20.2 

``` r
mornings$half <- floor(mornings$arrive / 30) * 30 + 15
by_half <- aggregate(cbind(old, new) ~ half, data = mornings,
                     FUN = mean)
ggplot(by_half, aes(half)) +
  geom_line(aes(y = new), colour = "#8a4b00", linewidth = 1) +
  geom_point(aes(y = new), colour = "#8a4b00", size = 2.5) +
  geom_line(aes(y = old), colour = "#0f7981", linewidth = 1,
            linetype = "dashed") +
  geom_point(aes(y = old), colour = "#0f7981", shape = 15,
             size = 2.5) +
  annotate("text", x = 70, y = max(by_half$new) * 0.93,
           label = "10 minutes each", colour = "#8a4b00") +
  annotate("text", x = 190, y = min(by_half$old),
           label = "8 minutes each", colour = "#0f7981") +
  scale_x_continuous(breaks = 0:4 * 60, limits = c(0, 240),
                     labels = paste0(8:12, ":00")) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Time of arrival", y = "Average wait (minutes)")
```

``` r
set.seed(231)
waits <- function(patients, extra) {
  m <- replicate(2000, colMeans(
    one_morning(patients, extra)[, c("old", "new")]))
  rowMeans(m)
}
quiet <- waits(12, 2)
middle <- waits(18, 2)
round(rbind(patients_12 = quiet, patients_18 = middle), 1)
```

                old new
    patients_12 2.6 4.1
    patients_18 5.2 9.2

{{% lectures/then %}}
Quieter desks, and appointments
{{% /lectures/then %}}
{{% lectures/then %}}
The queueing formula, and why a morning differs from forever
{{% /lectures/then %}}
{{% /lectures/code %}}

## Read the notes before removing them

At a real desk something gives, and the notes say
what. Here are four, invented like the desk.

{{% lectures/table %}}
<div class="table-scroll">

| The note on the screen | What it tells the designer |
|:-----------------------------------|:-----------------------------------|
| No telephone? Type 0000 | A box insists on what some patients lack |
| Save before printing, or it empties | An ordinary step destroys work |
| Blood pressure: on paper first | The screen is not where the measuring is done |
| Complaint not listed? Pick "cough" | The list is short, and coughs are now miscounted |

</div>
<!--slot-->
Every note is a fault report from somebody who knows.
{{% /lectures/table %}}

Each is a **workaround**, a private repair that gets the work done when the
system will not. Leave the last one unread, and somebody will one day
[count](/lectures/interoperability/classification/) those coughs.

One study looked at such repairs in five hospitals, where nurses scan a barcode
on the patient and on the medicine before giving it. It found 15 kinds of
workaround and 31 kinds of cause, such as torn barcodes and flat batteries. Some
nurses fixed copies of patients' barcodes to carts or door frames and scanned
those.[^2] That removes the very check the system exists to make. Yet the
authors found nothing malicious, and many causes lay in the design.

The director wants the notes gone first, and has a point, since a repair can skip a safety check. The records officer wants
to read them first, because a note torn off while its cause remains will be back.
Our own order would be to read, repair, then remove, and where the repair must
wait, to say openly which workaround is allowed.

Before buying, somebody should watch the desk for a morning,
and again a month after the start.

## A fine stove in the wrong kitchen

Put an excellent stove in a kitchen where the gas pipe ends on the other wall, the
pans are too wide and the cook has never seen such a thing. Nothing is wrong with
the stove. Supper is late.

A record system is in the same position. It is used by people, for tasks, with tools, inside a house
with its own rules and money. Studying all of that together is called the
**socio-technical** view. A much used version by Sittig and Singh has eight
parts.[^3] Four will do for our desk.

{{% lectures/table %}}
<div class="table-scroll">

| Part | A fault at our invented desk | Where it shows up |
|:-----------------------|:-----------------------|:-----------------------|
| People | Nobody was shown how to correct a mistake | Wrong entries stay |
| Tasks | Pressure is taken in one room, typed in another | Scraps of paper |
| Tools | One patient needs five screens | A longer queue |
| The house | Changing the form needs a committee | The same note all year |

</div>
<!--slot-->
A fault in one part shows up in another.
{{% /lectures/table %}}

The authors give an example of their own: notices about abnormal test results
were more likely to go unread when they went to two doctors, and no rule said
which of the two had to act. What looks like careless reading was a missing rule.

## Nobody meant any harm

Hospitals brought in systems in which
doctors type their prescriptions, partly to prevent mistakes. A team studied one
widely used system at a teaching hospital and found that it helped along 22
kinds of risk of a mistake with a medicine. A patient's medicines were split over
screens so that nobody saw them together. A list of what the pharmacy stocked was
read as advice on the dose. Three quarters of the junior doctors reported seeing
each of these risks, which the authors took to mean weekly or more often.[^4]

This is easy to misread. Kinds of risk are not a count of errors, and the study's
summary does not say whether errors rose or fell overall. Nor does it show that
paper is safer. It shows that a system bought to stop one sort of mistake can open
the door to another.

A later paper sorted such **unintended consequences** by how they come
about.[^5] People may talk less, and take an order typed for an order seen.
Paper stays because two programs do not connect. And where paper has gone
altogether, a breakdown leaves nothing. Everybody involved may mean well, and the authors advise watching how a system is really used, and learning from
what one sees instead of calling it resistance.

## Who pays the two minutes

The office that counts diseases gets its figures
[without retyping](/lectures/interoperability/aggregate/), and the director gets
tidy reports. At our invented desk the bill is 24 × 2 = 48 extra
minutes of typing a morning, paid by somebody who gets back a longer queue.

Where work and benefit land on different people, expect the work to be done
thinly, with whatever the box will accept. So give something back, such as
tomorrow's list ready printed or a referral letter half written. And for every box
the nurse must fill, ask who reads it.

## Ask before you buy

Some of this trouble can be seen coming. Greenhalgh and colleagues drew on earlier
work and on six technology programmes in British health and social care. They
named seven places to look for trouble, in a framework called NASSS, whose
letters stand for the ways such programmes fade: never taken up, dropped, or
failing to grow, to travel or to last.[^6]

Each place is judged **simple** (few parts, predictable), **complicated** (many
parts, but they behave) or **complex** (the parts change one another and surprise
you). Put as questions, they are these.

1.  **The illness.** Do our patients fit a standard form?
2.  **The technology.** Who helps when it stops, or the seller disappears?
3.  **The value.** Who is better off, and who pays every year?
4.  **The users.** What must staff and patients now do that they did not before?
5.  **The organisation.** Have we spare time and money?
6.  **The world outside.** Do law and funders allow it?
7.  **Time.** Can we still change it next year?

In their cases, programmes that were complicated proved hard but possible. Those
that were complex in several places rarely, if ever, became everyday practice.
This says where to look, and is no score sheet.

## Start small, and plan for the day it is down

If we buy again, ask for these.

- **Measure first.** Time the waits before anything changes, though a
  [before and after](/lectures/community-epidemiology/evaluation/) comparison has its traps.
- **Start small**, at one desk, and say when old and new stop running side by
  side.
- **Train at the desk**, on the real screen, shortly before use.
- **Be there** in the first weeks, with somebody who can get things changed.
- **Make room for the queue**, with a second pair of hands or fewer appointments.
- **Plan for the day it is down**, with paper forms and a named person who types
  them in afterwards.
- **Say what would make you stop**, and be willing to switch it off.

Suppose one morning is lost and each paper form takes 4 minutes to type. Somebody
then owes 24 × 4 = 96 minutes of typing.

## What we agree at the desk

Our system failed because it was judged by itself,
then put among busy people, at a desk with no minutes to spare, under rules nobody
changed, for somebody else's benefit. None of that shows in a demonstration, and
all of it can be looked for.

The director agrees to three things. The yellow
notes come off the screen one at a time and go onto a list of faults, each with
somebody to mend it. A second pair of hands joins the desk. And we write down now
what would make us stop. If the queue still reaches the door once the faults are
mended and the help has arrived, the paper book comes out from under the desk
again. The director signs.

[^1]: Poissant L, Pereira J, Tamblyn R, Kawasumi Y (2005). The impact of
    electronic health records on time efficiency of physicians and nurses: a
    systematic review. *Journal of the American Medical Informatics
    Association*. <https://doi.org/10.1197/jamia.M1700>

[^2]: Koppel R, Wetterneck T, Telles JL, Karsh BT (2008). Workarounds to
    barcode medication administration systems: their occurrences, causes, and
    threats to patient safety. *Journal of the American Medical Informatics
    Association*. <https://doi.org/10.1197/jamia.M2616>

[^3]: Sittig DF, Singh H (2010). A new sociotechnical model for studying
    health information technology in complex adaptive healthcare systems.
    *Quality and Safety in Health Care*.
    <https://doi.org/10.1136/qshc.2010.042085>

[^4]: Koppel R, Metlay JP, Cohen A, et al. (2005). Role of computerized
    physician order entry systems in facilitating medication errors. *JAMA*.
    <https://doi.org/10.1001/jama.293.10.1197>

[^5]: Harrison MI, Koppel R, Bar-Lev S (2007). Unintended consequences of
    information technologies in health care: an interactive sociotechnical
    analysis. *Journal of the American Medical Informatics Association*.
    <https://doi.org/10.1197/jamia.M2384>

[^6]: Greenhalgh T, Wherton J, Papoutsi C, et al. (2017). Beyond adoption: a
    new framework for theorizing and evaluating nonadoption, abandonment, and
    challenges to the scale-up, spread, and sustainability of health and care
    technologies. *Journal of Medical Internet Research*.
    <https://doi.org/10.2196/jmir.8775>
