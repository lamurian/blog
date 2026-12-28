---
title: When Does the Clock Start?
description: >-
  Two hospitals report survival times two years apart for the same patients and
  the same deaths. Before anybody can say how long, we must say from when, until
  what, and who is no longer being watched.
date: 2021-09-04T00:00:00.000Z
weight: 10
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/time-zero/
  - /lectures/survival/time-zero/slide/
params:
  kind: lecture
---


You are new at a heart clinic, where you look after the numbers. The clinic has a
folder of 303 heart patients, each described on the day of one examination, with
nothing about what came after. A senior doctor is keen on a new drug that the
clinic has not yet started, and wants to be able to say that our patients live
longer with it. The doctor's plan is to prescribe it, write down who gets it, and
in two years compare them with those who do not. A statistician, who asks short
questions, has doubts. Since the folder follows nobody, we learn from other
people's studies.

Today the doctor comes back from a meeting, pleased. "Our patients live two years
longer than theirs." Nobody has shown the records behind that figure.

The statistician does not look up. "From when?"

"From diagnosis, to death. What else?"

The study of times until something happens is called **survival analysis**, and
[Most Are Still Alive](/lectures/statistics/survival/) is its short version.

## Same patients, same deaths

To see how two years could arise, we need to know everything that happened to every
patient. So both hospitals here are invented, and a computer makes up their
patients.

Take 1,000 simulated people with a slow disease of the heart. Each
one sooner or later feels ill, and dies of it some years after that. "Their"
hospital gives the diagnosis when the patient comes in feeling ill. "Ours" also
tests people who feel well, and so finds the disease earlier.

In this invented world the test does nothing else. No treatment starts sooner,
and every patient dies on the same day in both hospitals. <a href="#fig-five" class="quarto-xref">Figure 1</a> shows five of
them.

<figure id="fig-five">
<img src="figures/fig-five-1.svg" alt="Five horizontal lines on an axis of age, one for each simulated patient. Each starts at an open circle, where the test would find the disease, passes a triangle at the first symptoms, and ends in a cross at death. The circles lie between half a year and three and a half years before the triangles." loading="lazy">
<figcaption>Figure 1: Five simulated patients. The test moves the diagnosis to the left. The death stays where it was.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
How long did the first patient live after diagnosis?
<!--slot-->

1.  The test would find the disease at 53.2 years of age.
    Symptoms come at 55.3, and death at
    56.7.

2.  Our hospital starts the clock at the test.

    56.7 − 53.2 =
    3.5 years

3.  Theirs starts it at the symptoms.

    56.7 − 55.3 =
    1.4 years

{{% lectures/result %}}

Our hospital records 2.1 years more. It is the
same life, ending on the same day.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$T_{\text{ours}} = T_{\text{theirs}} + L$$

\(T\) is the time from diagnosis to death, and \(L\) is how far the test is
ahead of the symptoms.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
one <- sim[1, c("found", "symptoms", "death")]
one
```

      found symptoms death
    1  53.2     55.3  56.7

``` r
c(ours = one$death - one$found,
  theirs = one$death - one$symptoms)
```

      ours theirs 
       3.5    1.4 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-curves" class="quarto-xref">Figure 2</a> does this for everybody, as each hospital would report it.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Two falling curves of the share still alive against years since diagnosis. The curve of our hospital lies above theirs throughout. At five years it is at 64 percent, theirs at 39 percent. Half are dead after 6.2 years in ours and 4.2 in theirs." loading="lazy">
<figcaption>Figure 2: The same 1,000 simulated patients. Counted from the test they seem to live longer. Counted from symptoms, both hospitals would draw the lower curve.</figcaption>
</figure>

In their hospital half the patients have died within
4.2 years of diagnosis, and in ours within
6.2 years. That middle time is the **median
survival**. Five years on,
64 in 100 of ours are alive against
39 of theirs.

{{% lectures/keynumber %}}
2.0 years
<!--slot-->

longer median survival in our hospital, although not one simulated patient lived
a day longer.

{{% /lectures/keynumber %}}

The head start has a name, **lead time**. [Test
Everybody?](/lectures/community-epidemiology/screening/) shows what it does to claims for
screening. It does not follow that testing is useless, since a real test may lead
to treatment that delays death. Survival counted from diagnosis cannot tell that
apart from an earlier start, so no patient should be promised extra years on its
strength.

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
set.seed(1) # both hospitals and all their patients are invented
n <- 1000
sim <- data.frame(symptoms = round(runif(n, 50, 70), 1)) # age
lead <- round(runif(n, 0.5, 3.5), 1) # years the test is ahead
after <- pmax(0.1, round(rweibull(n, 1.5, 5.1), 1)) # then left
sim$found <- sim$symptoms - lead
sim$death <- sim$symptoms + after
sim$theirs <- sim$death - sim$symptoms # from symptoms to death
sim$ours <- sim$death - sim$found      # from the test to death
head(sim, 5)
```

      symptoms found death theirs ours
    1     55.3  53.2  56.7    1.4  3.5
    2     57.4  54.8  57.9    0.5  3.1
    3     61.5  59.9  62.9    1.4  3.0
    4     68.2  64.8  72.7    4.5  7.9
    5     54.0  53.1  61.1    7.1  8.0

``` r
marks <- c("Found by the test", "First symptoms", "Death")
five <- sim[1:5, ]
five$name <- factor(paste("Patient", 1:5),
                    levels = paste("Patient", 5:1))
points <- data.frame(name = rep(five$name, 3),
  age = c(five$found, five$symptoms, five$death),
  mark = factor(rep(marks, each = 5), levels = marks))
ggplot(five, aes(y = name)) +
  geom_segment(aes(x = found, xend = death, yend = name),
               colour = "grey60", linewidth = 1.2) +
  geom_point(data = points,
             aes(age, shape = mark, colour = mark),
             size = 3.5, stroke = 1.4) +
  scale_shape_manual(values = c(1, 17, 4)) +
  scale_colour_manual(
    values = c("#0f7981", "#8a4b00", "#161c26")) +
  guides(colour = guide_legend(nrow = 2),
         shape = guide_legend(nrow = 2)) +
  labs(x = "Age (years)", y = NULL, shape = NULL, colour = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
How long did the first patient live after diagnosis?
{{% /lectures/then %}}

``` r
both <- data.frame(
  time = c(sim$ours, sim$theirs),
  died = 1, # we follow every simulated patient to the end
  hospital = rep(c("ours", "theirs"), each = n))
fit <- survfit(Surv(time, died) ~ hospital, data = both)
fit
```

    Call: survfit(formula = Surv(time, died) ~ hospital, data = both)

                       n events median 0.95LCL 0.95UCL
    hospital=ours   1000   1000    6.2     6.0     6.4
    hospital=theirs 1000   1000    4.2     3.8     4.4

``` r
half <- summary(fit)$table[, "median"]
five_year <- summary(fit, times = 5)$surv
round(100 * five_year)
```

    [1] 64 39

``` r
c(difference_in_means = mean(sim$ours) - mean(sim$theirs),
  mean_lead = mean(lead))
```

    difference_in_means           mean_lead 
                 1.9698              1.9698 

``` r
steps <- summary(fit, times = seq(0, 15, 0.1), extend = TRUE)
drawn <- data.frame(years = steps$time, share = 100 * steps$surv,
  hospital = ifelse(steps$strata == "hospital=ours",
                    "Ours", "Theirs"))
ggplot(drawn, aes(years, share, colour = hospital)) +
  geom_hline(yintercept = 50, colour = "grey60",
             linetype = "dotted") +
  geom_line(aes(linetype = hospital), linewidth = 0.9) +
  annotate("text", x = 7.6, y = 52, hjust = 0, label = "ours",
           colour = "#0f7981") +
  annotate("text", x = 1.9, y = 36, hjust = 1, label = "theirs",
           colour = "#8a4b00") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  labs(x = "Years since diagnosis", y = "Still alive (%)") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## What a survival time is made of

"Then what is a survival time?" asks the doctor. Think of a stopwatch. Somebody
decides when to press start, what will make them press stop, and what the dial
counts.

The start is the **time origin**. What stops the watch is the **event**. What
the dial counts is the **time scale**, which might be years since the start or
years of age.

To show what the choice does, the statistician brings records of
9,670 adults in the United States,
aged 40 to 79, examined in a national health survey from 2005 to 2010. Public
death records say who had died by the end of 2019, with a few details altered to
protect people. We keep the 9,218 whose blood pressure and
treatment are on record, and count each of them once. The figures therefore
describe these people in those years. They say nothing about all US adults, or
about our patients today.

Start at the examination, stop at death from any cause, and count years. Ten years
on, 85 in 100 were still alive (plausible values
84 to 86, a 95% confidence interval). The
records end before half had died, so this clock gives no median.

Now count the same people and deaths from birth. Half of those
alive at 40 would be dead by about age 83
(82 to 84). To get that age
we piece one life together from people born in different decades, which is a
large assumption. Still, the choice of start decides which questions the data can
answer.

### Who is in the room

It also decides who gets compared with whom. <a href="#fig-room" class="quarto-xref">Figure 3</a> takes six of the people,
picked by hand, and draws them on both clocks.

<figure id="fig-room">
<img src="figures/fig-room-1.svg" alt="Two panels of six horizontal lines, people A to F. In the upper panel every line starts at year zero, the examination, and a dashed line at 6.9 years crosses five of them, all but F. In the lower panel the lines start at each person's age, from 45 to 77, and a dashed line at age 72.9 crosses only two, D and E." loading="lazy">
<figcaption>Figure 3: Six people on two clocks. The dashed line is the moment D dies. Coloured lines belong to those being watched at that moment.</figcaption>
</figure>
{{% lectures/walkthrough id="2" %}}
Who was there when person D died?
<!--slot-->

1.  D was examined at 66 and died 6.9 years later, at
    about 72.9.

2.  Count from the examination. Who was still watched
    6.9 years after theirs?

    A, B, C, D, E: 5 people

3.  Count by age. Who was being watched at 72.9? A, B and C
    were last seen at younger ages, and F, examined at
    77, had not yet joined.

    D and E: 2 people

{{% lectures/result %}}

The same death is one among 5 on one clock and one among
2 on the other.

{{% /lectures/result %}}
{{% lectures/formula %}}

The **risk set** at time \(t\) holds everybody who has been entered before
\(t\) and has neither died nor left before it:

$$R(t) = \{\, j : a_j < t \le b_j \,\}$$

Person \(j\) is watched from \(a_j\) to <span class="lc-nowrap">\(b_j\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
six[, c("who", "age", "years", "end_age", "died")]
```

         who age     years  end_age died
    150    A  45 14.666667 59.66667    0
    4178   B  52 11.250000 63.25000    1
    6058   C  58 10.000000 68.00000    0
    9605   D  66  6.916667 72.91667    1
    9      E  71 13.000000 84.00000    0
    1425   F  77  2.833333 79.83333    1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Those still watched at a given moment, who could have the event just then, are
the room, also called the **risk set**. The statistician keeps asking who is in
it, because most methods of this course compare the person who has the event with
the others there. In the whole file, D's room holds
8,363 people on the first clock and
2,230 on the second. Joining a clock late, as F did, is
the subject of [The People We Never Met](/lectures/survival-analysis/truncation/).

{{% lectures/deeper %}}
Two clocks in R, and which to use
<!--slot-->

`Surv(time, event)` says how long somebody was watched and whether it ended in
the event. A clock that people join late needs three things:
`Surv(entry, exit, event)`. R counts a person in the risk set just after
`entry` up to and including `exit`.

The age in this file is in whole years, so ages at death are good to about a
year.

Neither clock is right for every question. "What happens in the years after this
check-up?" needs time since the examination. "How does death depend on age?"
needs age. For following up a health survey to compare risk factors, Korn and
colleagues recommend age as the scale.[^1] A third scale, the calendar, matters
when care or the world changes while we watch.

{{% lectures/code %}}

``` r
head(with(cohort, Surv(years, died)))
```

    [1] 13.166667+ 13.916667+ 14.500000+  4.666667  13.833333+ 13.333333+

``` r
head(with(cohort, Surv(age, age + years, died)))
```

    [1] (44,57.16667+] (70,83.91667+] (73,87.50000+] (79,83.66667]  (59,72.83333+]
    [6] (44,57.33333+]

``` r
at <- summary(by_age, times = c(60, 70, 80))
data.frame(age = at$time, at_risk = at$n.risk,
           alive = round(at$surv, 3))
```

      age at_risk alive
    1  60    2577 0.915
    2  70    2409 0.799
    3  80    1632 0.591

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
cohort$years <- cohort$months / 12 # time watched
c(people = nrow(cohort), died = sum(cohort$died))
```

    people   died 
      9218   1712 

``` r
since <- survfit(Surv(years, died) ~ 1, data = cohort)
ten <- summary(since, times = 10)
c(ten$surv, ten$lower, ten$upper)
```

    [1] 0.8491785 0.8418516 0.8565692

``` r
by_age <- survfit(Surv(age, age + years, died) ~ 1,
                  data = cohort)
middle <- unlist(quantile(by_age, 0.5))
middle
```

    quantile.50    lower.50    upper.50 
       83.08333    82.41667    83.66667 

``` r
ids <- c(150, 4178, 6058, 9605, 9, 1425) # picked by hand
six <- cohort[match(ids, cohort$person), ]
six$who <- LETTERS[1:6]
six$end_age <- six$age + six$years
d <- six[six$who == "D", ]
in_years <- six$who[six$years >= d$years]
in_age <- six$who[six$age < d$end_age & six$end_age >= d$end_age]
list(clock_from_examination = in_years, clock_of_age = in_age)
```

    $clock_from_examination
    [1] "A" "B" "C" "D" "E"

    $clock_of_age
    [1] "D" "E"

``` r
everyone <- c(
  from_examination = sum(cohort$months >= d$months),
  by_age = sum(cohort$age < d$end_age &
                 cohort$age + cohort$years >= d$end_age))
everyone
```

    from_examination           by_age 
                8363             2230 

``` r
clocks <- c("Years since the examination", "Age in years")
room <- rbind(
  data.frame(who = six$who, clock = clocks[1], from = 0,
             to = six$years, died = six$died,
             in_room = six$who %in% in_years),
  data.frame(who = six$who, clock = clocks[2], from = six$age,
             to = six$end_age, died = six$died,
             in_room = six$who %in% in_age))
room$clock <- factor(room$clock, clocks)
room$name <- factor(paste("Person", room$who),
                    levels = paste("Person", rev(six$who)))
now <- data.frame(clock = factor(clocks, clocks),
                  at = c(d$years, d$end_age))
ends <- c("Died", "Alive when last seen")
room$end <- factor(ends[2 - room$died], levels = ends)
ggplot(room, aes(y = name, colour = in_room)) +
  geom_vline(data = now, aes(xintercept = at),
             linetype = "dashed") +
  geom_segment(aes(x = from, xend = to, yend = name),
               linewidth = 1.2) +
  geom_point(aes(to, shape = end), size = 3.5, stroke = 1.4) +
  scale_colour_manual(values = c("grey65", "#0f7981"),
                      guide = "none") +
  scale_shape_manual(values = c(4, 1)) +
  facet_wrap(~clock, ncol = 1, scales = "free_x") +
  labs(x = NULL, y = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Who was there when person D died?
{{% /lectures/then %}}
{{% lectures/then %}}
Two clocks in R, and which to use
{{% /lectures/then %}}
{{% /lectures/code %}}

## Choose the start before comparing

"Fine. Which start do I use?" asks the doctor.

"The one that is the same kind of moment for everybody you compare," says the
statistician, "and fixed without knowing what happens later."

{{% lectures/table %}}
<div class="table-scroll">

| Start the clock at | Suits                     | The trap                    |
|------------------------|------------------------|------------------------|
| birth              | what comes with age       | people join late            |
| diagnosis          | the course of an illness  | the date moves with testing |
| random allocation  | comparing treatments      | only in a trial             |
| first visit        | what a clinic can promise | people arrive at all stages |

</div>
<!--slot-->
Four common origins. None is right for every question.
{{% /lectures/table %}}

Random allocation, or **randomisation**, is the moment in a trial when chance
decides a patient's treatment. It gives neither group a head start, and that is
why trials usually count from it.

The US file has the trouble of the last row. 752 of its
people said at the examination that they had already been told of coronary heart
disease or a heart attack. For them the examination is a day somewhere in the middle of an illness. Those who
died of it before the survey came are not in the file at all.

{{% lectures/code %}}

``` r
table(had_heart_disease = cohort$heart, died = cohort$died)
```

                     died
    had_heart_disease    0    1
                    0 7089 1377
                    1  417  335

{{% /lectures/code %}}

## Not everybody reaches the event

Often we never see the watch stop. Of the 9,218 people in the US
file, 7,506 were still alive at the end of 2019. We had
watched them for between
8.8 and
15.0 years.

For each of them we know that the time to death is longer than what we saw, and
nothing more. Such a time is **right censored**, the view of it cut off. Time can
also be hidden on the other side, or in the middle, as
<a href="#fig-censor" class="quarto-xref">Figure 4</a> shows with three invented people.

<figure id="fig-censor">
<img src="figures/fig-censor-1.svg" alt="Three timelines from left to right. Right censored: watched from the start to a last visit with no event, so the event lies somewhere after. Left censored: the event had already happened at the first visit, so it lies somewhere before. Interval censored: absent at one visit and present at the next, so it lies between the two." loading="lazy">
<figcaption>Figure 4: Three invented people. The thick dashed stretch is where the event may be, and we cannot say where.</figcaption>
</figure>

The US file holds the second kind too. Ask at what age heart disease began, and
for those 752 people the file says only that it was before
the examination. That is **left censoring**. The third kind, **interval censoring**, comes with
check-ups: diabetes found this year and absent last year began somewhere
between.[^2]

The right censored are not thrown away. The **Kaplan-Meier curve** estimates, at
each time, the share who have not yet had the event, and counts each person for
as long as they were watched. [Most Are Still
Alive](/lectures/statistics/survival/) works it through by hand. The other two
kinds need the tools of [The People We Never
Met](/lectures/survival-analysis/truncation/).

{{% lectures/deeper %}}
What each kind of censoring tells us
<!--slot-->

Call the true time to the event <span class="lc-nowrap">\(T\),</span> and write \(S(t) = P(T > t)\) for the
share who have not had it by <span class="lc-nowrap">\(t\),</span> and \(f\) for the density of <span class="lc-nowrap">\(T\).</span> Each
record says where \(T\) lies, and its share of the likelihood is the chance of
exactly that:

<div class="table-scroll">

| What we saw             | What it says    | Contributes     |
|-------------------------|-----------------|-----------------|
| event at \(t\)          | \(T = t\)       | \(f(t)\)        |
| right censored at \(c\) | \(T > c\)       | \(S(c)\)        |
| left censored at \(l\)  | \(T \le l\)     | \(1 - S(l)\)    |
| between \(l\) and \(r\) | \(l < T \le r\) | \(S(l) - S(r)\) |

</div>

Multiply these over people and choose the curve that makes the product largest:
[Which World Fits?](/lectures/statistics/likelihood/) does this for censored
times. In R all of them go into one form, with a missing end for "no limit":

`survfit` and `survreg` accept it. Using the visit that found the disease as the
date of the event is a shortcut that makes it later than it was.

{{% lectures/code %}}

``` r
# invented ages: exact, right, left and interval censored
low  <- c(62, 70, NA, 55)
high <- c(62, NA, 48, 58)
Surv(low, high, type = "interval2")
```

    [1] 62       70+      48-      [55, 58]

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
range(cohort$years[cohort$died == 0]) # the living
```

    [1]  8.75 15.00

``` r
c(alive = sum(cohort$died == 0), share = mean(cohort$died == 0))
```

           alive        share 
    7506.0000000    0.8142764 

``` r
kinds <- c("Right censored: not yet at the last visit",
           "Left censored: already there at the first",
           "Interval censored: came between two visits")
kind <- function(k) factor(kinds[k], kinds)
unsure <- data.frame(kind = kind(1:3), from = c(6, 0, 4),
                     to = c(10, 3, 7))
seen <- data.frame(kind = kind(c(1, 1, 2, 3, 3)),
  at = c(0, 6, 3, 4, 7),
  found = c("not yet", "not yet", "there", "not yet", "there"))
ggplot() +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_segment(data = unsure,
               aes(x = from, xend = to, y = 0, yend = 0),
               colour = "#8a4b00", linewidth = 4,
               linetype = "22") +
  geom_point(data = seen, aes(at, 0, shape = found), size = 4,
             stroke = 1.4, fill = "white") +
  scale_shape_manual(values = c("not yet" = 21, "there" = 16),
    labels = c("Visit: not yet", "Visit: there")) +
  facet_wrap(~kind, ncol = 1) +
  scale_x_continuous(breaks = NULL, limits = c(0, 10)) +
  scale_y_continuous(breaks = NULL, limits = c(-1, 1)) +
  labs(x = "Time", y = NULL, shape = NULL) +
  theme(legend.position = "top",
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
What each kind of censoring tells us
{{% /lectures/then %}}
{{% /lectures/code %}}

## Those who leave the room

Counting each person for as long as they are watched rests on one condition.
Somebody who is censored leaves the room. The curve carries on with those who
stay and takes for granted that those who left will fare like them. A school
that judged its teaching by the pupils who turned up to the exam would be
assuming the same.

In the US file nobody had to keep coming back, because death records did the
watching. A clinic is different, since patients stop coming. To see when that
matters, we need to know the truth, so we simulate again.

Take 2,000 invented patients, half with a mild form of a disease and half
with a severe one. We watch them for five years. First nobody leaves. Then the
same patients, with the same deaths, leave by lot. Then they leave more often
when the disease is severe.

<figure id="fig-leave">
<img src="figures/fig-leave-1.svg" alt="Three falling survival curves over five years. The curve with everybody watched and the curve where patients left by lot lie almost on top of each other, ending near 48 percent. The curve where the severely ill left more often lies above them and ends near 57 percent." loading="lazy">
<figcaption>Figure 5: The same 2,000 simulated patients and the same deaths. Only who stopped coming differs.</figcaption>
</figure>
{{% lectures/takeaway %}}

With everybody watched, 48 in 100 are alive at five
years. When 667 patients leave by lot, the curve still says about
the same, 47. When 551 leave
and they are mostly the sick, it says 57 (plausible values
54 to 59).

{{% /lectures/takeaway %}}

The interval does
not even reach the truth. It measures chance, and knows nothing about who walked
out.

It can go the other way. If those who feel well stop coming, the same curve says
only 37. Leaving that says something about what would have
happened next is called **informative censoring**. The times and deaths on file
cannot show whether it happened.[^3]

The doctor's comparison will meet this.
So a clinic writes down why each patient stopped, and tries to find out what
became of them. A report says how many were lost before the end.[^4] And a
curve from a clinic that loses its sickest patients is too hopeful to quote to
the next patient.

{{% lectures/deeper %}}
The assumption, a repair, and the worst case
<!--slot-->

Each patient has a time to the event and a time at which watching would stop,
<span class="lc-nowrap">\(C\).</span> We see the smaller, <span class="lc-nowrap">\(\min(T, C)\),</span> and which of the two it was. The
usual methods need censoring to be **non-informative**: among those still watched
at <span class="lc-nowrap">\(t\),</span> the ones censored then have the same danger afterwards as the ones who
stay. With a model, it is enough that this holds among patients alike in
everything the model knows.

That gives a repair when the reason is on file. Here severity drives both death
and leaving. Within each severity, leaving is by lot. So we draw one curve for
each and average them in their shares at the start, one half and one half.

The average is 46.7, against a truth of
48.2. The small gap that is left is chance. The
repair works only for reasons somebody wrote down.

When nothing is on file, ask how far the answer could move. Suppose first that
everybody who left died at once, then that all of them lived to five years.

The truth lies between 37 and
64. That is wide, and it assumes nothing at all.

{{% lectures/code %}}

``` r
parts <- survfit(Surv(time, died) ~ severe, data = seen$sick)
each <- summary(parts, times = 5, extend = TRUE)$surv
round(100 * c(mild = each[1], severe = each[2],
              together = mean(each),
              truth = at5[["alive", "nobody"]]), 1)
```

        mild   severe together    truth 
        79.3     14.0     46.7     48.2 

``` r
d <- seen$sick
lost <- !d$died & d$time < 5
bounds <- c(all_died = mean(!d$died & !lost),
            all_lived = mean(!d$died))
round(100 * bounds, 1)
```

     all_died all_lived 
         36.9      64.4 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1) # invented patients again
m <- 2000
severe <- rep(c(FALSE, TRUE), m / 2)
death <- rexp(m, ifelse(severe, 0.35, 0.05)) # years to death
u <- rexp(m) # how soon each would tire of coming
goes <- list(
  nobody = rep(Inf, m),
  by_lot = u / 0.12,
  sick = u / ifelse(severe, 0.30, 0.02),
  well = u / ifelse(severe, 0.02, 0.30))
watch <- function(leave) {
  data.frame(time = pmin(death, leave, 5),
             died = death <= pmin(leave, 5), severe)
}
seen <- lapply(goes, watch)
fits <- lapply(seen, function(d) {
  survfit(Surv(time, died) ~ 1, data = d)
})
at5 <- sapply(fits, function(f) {
  s <- summary(f, times = 5, extend = TRUE)
  c(alive = s$surv, low = s$lower, high = s$upper)
})
left <- sapply(seen, function(d) sum(!d$died & d$time < 5))
round(100 * at5, 1)
```

          nobody by_lot sick well
    alive   48.2   47.3 56.8 37.1
    low     46.0   44.8 54.4 34.5
    high    50.4   50.0 59.3 39.9

``` r
left
```

    nobody by_lot   sick   well 
         0    667    551    760 

``` r
ways <- c("Everybody watched", "Left by lot",
          "The sick left more")
lines <- do.call(rbind, lapply(1:3, function(i) {
  s <- summary(fits[[i]], times = seq(0, 5, 0.05), extend = TRUE)
  data.frame(years = s$time, share = 100 * s$surv,
             way = ways[i])
}))
lines$way <- factor(lines$way, ways)
ggplot(lines, aes(years, share, colour = way)) +
  geom_line(aes(linetype = way, linewidth = way)) +
  scale_colour_manual(
    values = c("grey65", "#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "22", "solid")) +
  scale_linewidth_manual(values = c(2.6, 1, 1)) +
  guides(colour = guide_legend(ncol = 1)) +
  labs(x = "Years watched", y = "Still alive (%)",
       colour = NULL, linetype = NULL, linewidth = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
The assumption, a repair, and the worst case
{{% /lectures/then %}}
{{% /lectures/code %}}

## One sentence before any curve

"So what do I write down?" asks the doctor. One sentence, before looking at any
result, with five things in it.

1.  **The event** is what stops the clock.
2.  **The origin** is what starts it.
3.  **The scale** is what it counts.
4.  **Competing events** are whatever else can happen first and rule the event out.
5.  **The end of watching** is when and why we stop looking.

For the US file it reads as follows. *The event is death from any cause, timed in
years from the examination. No other event can rule it out, and people still
alive are censored at the end of 2019.*

Change the event to death from heart disease, and death from anything else can
now get there first. That is a **competing event**, and
[Most Are Still Alive](/lectures/statistics/survival/) shows why censoring it
needs care.

{{% lectures/deeper %}}
From dates to a time and a status
<!--slot-->

A clinic's records hold dates. A survival analysis needs, for each patient, a
time and a yes or no. Three invented patients, counted from their first visit to
death, with watching closed on 31 December 2019:

The plus marks a censored time. Q was lost: we stop Q's clock on the last day Q
was seen, not on the closing date, since a death after that day could have gone
unnoticed. With a death register that covers everybody, the closing date would be
right for Q too.

Check before analysing: no time below zero, no event before the origin, and the
same closing rule for every group compared. For a paper, report the five things
above, the dates of entry and of closing, how long people were watched, and how
many were lost, by group.

{{% lectures/code %}}

``` r
visits <- data.frame(
  patient = c("P", "Q", "R"), # invented
  first = as.Date(c("2015-03-10", "2016-07-01", "2018-11-20")),
  died = as.Date(c("2018-05-02", NA, NA)),
  last_seen = as.Date(c("2018-05-02", "2017-02-14",
                        "2019-12-31")))
end <- as.Date("2019-12-31")
visits$event <- !is.na(visits$died) & visits$died <= end
stop_at <- pmin(visits$last_seen, end)
stop_at[visits$event] <- visits$died[visits$event]
visits$years <- as.numeric(stop_at - visits$first) / 365.25
visits$years <- round(visits$years, 2)
visits[, c("patient", "event", "years")]
```

      patient event years
    1       P  TRUE  3.15
    2       Q FALSE  0.62
    3       R FALSE  1.11

``` r
Surv(visits$years, visits$event)
```

    [1] 3.15  0.62+ 1.11+

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## The sentence for the new drug

"And your two years?" asks the statistician. The doctor, who had noted them on a
sheet of paper, has already crossed them out, since nobody can say from when
they were counted. Below, the doctor starts on the sentence for the new drug, to
have it written before the first prescription.

The event is death from any cause, counted in years, and nothing else rules it
out. Watching ends on the day of the comparison, two years from now. With the
drug, the clock starts on the day of the first prescription. Without it there is
no such day, so the doctor leaves a blank and writes beside it, "for later".

[^1]: Korn, E. L., Graubard, B. I., & Midthune, D. (1997). Time-to-event
    analysis of longitudinal follow-up of a survey: choice of the time-scale.
    *American Journal of Epidemiology*, 145(1), 72-80.
    <https://doi.org/10.1093/oxfordjournals.aje.a009034>

[^2]: Clark, T. G., Bradburn, M. J., Love, S. B., & Altman, D. G. (2003).
    Survival analysis part I: basic concepts and first analyses. *British Journal
    of Cancer*, 89(2), 232-238. <https://doi.org/10.1038/sj.bjc.6601118>

[^3]: Tsiatis, A. (1975). A nonidentifiability aspect of the problem of
    competing risks. *Proceedings of the National Academy of Sciences*, 72(1),
    20-22. Read leaving as a second risk beside death: without assuming that
    risks act independently, such data do not fix each one's survival curve.
    <https://doi.org/10.1073/pnas.72.1.20>

[^4]: Clark, T. G., Bradburn, M. J., Love, S. B., & Altman, D. G. (2003).
    Survival analysis part IV: further concepts and methods in survival analysis.
    *British Journal of Cancer*, 89(5), 781-786.
    <https://doi.org/10.1038/sj.bjc.6601117>
