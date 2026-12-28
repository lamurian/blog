---
title: The People We Never Met
description: >-
  A study of adults of 40 to 79 holds nobody who died before 40, and a clinic
  that sees people once a year misses the day a sign appears. How to count what
  we never saw.
date: 2021-11-06T00:00:00.000Z
weight: 100
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/truncation/
  - /lectures/survival/truncation/slide/
params:
  kind: lecture
---


The doctor reaches for a bigger file, where surely everybody is accounted for.

"Thousands of adults," says the doctor, "and nobody in our study died before 40."

"Of course not," says the statistician. "To join, you had to be examined between
40 and 79, and for that you had to be alive."

[Some people we counted too early](/lectures/survival-analysis/time-dependent/). Others
we never met. What can we do about what we never saw?

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
# the cohort, as every chapter that uses it starts
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# age when last known of, alive or dead
cohort$exit <- cohort$age + cohort$months / 12
c(people = nrow(cohort), died = sum(cohort$died))
```

    people   died 
      9218   1712 

``` r
range(cohort$age) # age at the examination
```

    [1] 40 79

{{% /lectures/code %}}

## Nobody at the reunion died young

Think of a school reunion at fifty. Ask around the room who died at thirty.
Nobody did. That says nothing about the class, since whoever died at thirty sent
no reply to the invitation.

A health survey invites in the same way. Ours are the US adults of
[When Does the Clock Start?](/lectures/survival-analysis/time-zero/):
9,218 people examined by a national health survey from 2005 to
2010. Public death records say who had died by the end of 2019, with a few
details altered to protect people. Our figures, unweighted,
speak for these people, not for all US adults.

To ask how death depends on age, we start the clock at birth. Each person is
watched from the age of the examination to the age at which we last know of them.
Joining the watch after the clock has started is **late entry**. Somebody born in
the same year who died before the survey came round is nowhere in the file. Data
that lack people for this reason are **left truncated**.

This is easy to confuse with censoring. <a href="#tbl-kinds" class="quarto-xref">Table 1</a> tells them apart.

{{% lectures/table id="tbl-kinds" %}}
<div class="table-scroll">

| Kind | In the file? | What we know |
|------------------------|------------------------|------------------------|
| Right censored | Yes | No event yet when we stopped looking |
| Left censored | Yes | The event came before we first looked |
| Left truncated | Not if the event came first | Those we meet got this far without it |

</div>
<!--slot-->
Table 1: Three ways of not seeing.
{{% /lectures/table %}}

Censoring blurs a person's time. Truncation removes the person.

## Count only those in the room

We cannot invite the dead. A death at 63 should be compared only with people whose death at 63 we would also have heard
about. They are the **risk set**, the people in the room at that moment.

<a href="#fig-six" class="quarto-xref">Figure 1</a> shows six of our US adults, picked by hand, whom you have met before.

<figure id="fig-six">
<img src="figures/fig-six-1.svg" alt="Six horizontal lines, people A to F, on an axis of age. They start at ages 45, 52, 58, 66, 71, 77. Dashed vertical lines stand at the three deaths, at ages 63.2, 72.9 and 79.8. Each dashed line crosses only two of the six lines." loading="lazy">
<figcaption>Figure 1: Six people by age. Each line starts where the person joined; dashed lines mark the deaths.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
Who was in the room at each death?
<!--slot-->

1.  Three of the six died: B at 63.2, D at
    72.9 and F at 79.8.

2.  At each death, count those who had joined and not yet left. When B died,
    D, E and F had not joined, and A was last seen at 59.7.

    B and C; D and E; E and F

3.  Each death takes one of two, so half get through each.

    1/2 × 1/2 × 1/2 = 1/8

4.  Now forget when people joined, as if all had been watched from birth.

    4/5 × 2/3 × 1/2 = 4/15

{{% lectures/result %}}

Of those alive at 45, 12.5 in 100 are alive past
79.8. Counting people before we met them makes it
26.7.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat S(t) = \prod_{t_i \le t} \left(1 - \frac{d_i}{n_i}\right)$$

\(n_i\) counts the people with entry age <span class="lc-nowrap">\(a_j < t_i \le b_j\),</span> their last age.
\(d_i\) counts the deaths at age <span class="lc-nowrap">\(t_i\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# in the room at age t: joined before t, not yet gone
in_room <- function(t) six$who[six$age < t & six$exit >= t]
# the same, forgetting when people joined
as_if <- function(t) six$who[six$exit >= t]
for (t in deaths) print(list(age = t, met = in_room(t),
                             forgot = as_if(t)))
```

    $age
    [1] 63.25

    $met
    [1] "B" "C"

    $forgot
    [1] "B" "C" "D" "E" "F"

    $age
    [1] 72.91667

    $met
    [1] "D" "E"

    $forgot
    [1] "D" "E" "F"

    $age
    [1] 79.83333

    $met
    [1] "E" "F"

    $forgot
    [1] "E" "F"

``` r
met <- survfit(Surv(age, exit, died) ~ 1, data = six)
forgot <- survfit(Surv(exit, died) ~ 1, data = six)
c(met = min(met$surv), forgot = min(forgot$surv))
```

          met    forgot 
    0.1250000 0.2666667 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Multiplying those shares is the Kaplan-Meier method of [Most Are Still
Alive](/lectures/statistics/survival/), with only the counting changed.[^1]
Six people are far too few to say anything about death.

{{% lectures/code %}}

``` r
ids <- c(150, 4178, 6058, 9605, 9, 1425) # picked by hand
six <- cohort[match(ids, cohort$person), ]
six$who <- LETTERS[1:6]
six[, c("who", "age", "exit", "died")]
```

         who age     exit died
    150    A  45 59.66667    0
    4178   B  52 63.25000    1
    6058   C  58 68.00000    0
    9605   D  66 72.91667    1
    9      E  71 84.00000    0
    1425   F  77 79.83333    1

``` r
deaths <- six$exit[six$died == 1] # ages at death
```

``` r
six$name <- factor(paste("Person", six$who),
                   levels = paste("Person", rev(six$who)))
six$end <- factor(ifelse(six$died == 1, "Died", "Alive"),
                  c("Died", "Alive"))
ggplot(six, aes(y = name)) +
  geom_vline(xintercept = deaths, linetype = "dashed",
             colour = "grey40") +
  geom_segment(aes(x = age, xend = exit, yend = name),
               colour = "#0f7981", linewidth = 1.2) +
  geom_point(aes(x = age), shape = 124, size = 5,
             colour = "#0f7981") +
  geom_point(aes(x = exit, shape = end), size = 3.5,
             stroke = 1.4) +
  scale_shape_manual(values = c(4, 1)) +
  labs(x = "Age (years)", y = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Who was in the room at each death?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What forgetting the door costs

Now take all 9,218 people and count them both ways, as in
<a href="#fig-late" class="quarto-xref">Figure 2</a>.

<figure id="fig-late">
<img src="figures/fig-late-1.svg" alt="Two falling curves of the share alive against age, from 40 to 90. The curve that counts people from the age they joined falls faster, at 70 standing at 80 percent, against 91 for the curve that forgets the joining ages. It reaches one half at age 83.1, the other at 85.5." loading="lazy">
<figcaption>Figure 2: The same 9,218 US adults counted two ways. Forgetting when they joined makes death look later than it was.</figcaption>
</figure>

Take those alive at 40. Counted properly, 20 in 100
are dead by 70 (a 95% confidence interval of 19 to
22). With the joining ages forgotten, the figure is
9. Somebody examined at 75 has been put in the
room at 45, where they help to make death look rare. Yet had they died at 45, we
would never have heard of them.

{{% lectures/keynumber %}}
2.4 years
<!--slot-->

is added to the age by which half have died when people are counted before we
met them: from 83.1 (plausible values
82.4 to 83.7) to
85.5.

{{% /lectures/keynumber %}}

The rule behind the repair is short.

{{% lectures/takeaway %}}

Count a person only from the moment at which you could have seen the event happen
to them.

{{% /lectures/takeaway %}}

The honest curve speaks only of those alive at 40. It also takes for granted that somebody who joins at 70 fares from then on
like those already watched at 70. And it pieces one life together from people
born decades apart, so age, year of birth and calendar year are tangled here.

{{% lectures/deeper %}}
Late entry in R, a Cox model on age, and the condition checked
<!--slot-->

A record with late entry is `Surv(entry, exit, event)`. These are the three
columns of the rows in [He Had to Live to Get the
Heart](/lectures/survival-analysis/time-dependent/), used for another job. A person is in
the risk set when entry \(< t \le\) exit.

The same form goes into a [Cox model](/lectures/survival-analysis/cox/). Then every death
is compared with people of the same age, so age is allowed for without a term
for it.

{{% lectures/table %}}
<div class="table-scroll">

|      | Clock                                        | Hazard ratio | 95% interval |
|:-----|:----------------------------------------|------------:|------------:|
| age  | Age, joining ages given                      |         1.42 | 1.27 to 1.57 |
| lost | Age, joining ages lost                       |         1.11 | 1.00 to 1.23 |
| time | Time since the examination, age in the model |         1.40 | 1.26 to 1.56 |

</div>
<!--slot-->
High blood pressure or its treatment, against neither, sex allowed for.
{{% /lectures/table %}}

Forgetting the joining ages pulls the ratio most of the way to 1. The other two
clocks agree closely. Korn and colleagues recommend age as the scale for this
kind of follow-up, stratified by year of birth when the times have
changed.[^2]

**The condition.** It can be partly tested. At the same age, do those who joined
older die at another rate? Put the age at joining into the model. And were the
newly examined a specially healthy lot? Compare the first two years after the
examination with later ones, at the same age.

For each 10 years older at joining, the hazard ratio at the same age is
1.00 (0.87 to 1.16).
After two years against before, it is 1.03
(0.88 to 1.19). Neither shows a sign of
trouble, though differences of 15 to 20 in 100 could hide in those intervals. No
test can speak for the people who never came.

The ages here are whole years, so an age at death is good to about a year.

{{% lectures/code %}}

``` r
on_age <- coxph(Surv(age, exit, died) ~ high + sex, cohort)
forgot_in <- coxph(Surv(exit, died) ~ high + sex, cohort)
on_time <- coxph(Surv(months, died) ~ high + sex + age, cohort)
fits <- list(age = on_age, lost = forgot_in, time = on_time)
ratios <- sapply(fits, function(f) {
  c(exp(coef(f))[["highTRUE"]], exp(confint(f))["highTRUE", ])
})
round(ratios, 2)
```

            age lost time
           1.42 1.11 1.40
    2.5 %  1.27 1.00 1.26
    97.5 % 1.57 1.23 1.56

``` r
joined <- coxph(Surv(age, exit, died) ~ I(age / 10) + sex,
                data = cohort)
parts <- survSplit(Surv(months, died) ~ ., data = cohort,
                   cut = 24, episode = "period")
parts$from <- parts$age + parts$tstart / 12
parts$to <- parts$age + parts$months / 12
after <- coxph(Surv(from, to, died) ~ factor(period) + sex,
               data = parts)
checks <- rbind(
  older_at_joining = c(exp(coef(joined))[1],
                       exp(confint(joined))[1, ]),
  after_two_years = c(exp(coef(after))[1],
                      exp(confint(after))[1, ]))
colnames(checks) <- c("ratio", "low", "high")
round(checks, 2)
```

                     ratio  low high
    older_at_joining  1.00 0.87 1.16
    after_two_years   1.03 0.88 1.19

{{% /lectures/code %}}
{{% /lectures/deeper %}}

On simulated people, whose truth we set ourselves, counting from the joining age
lands close to that truth.

{{% lectures/deeper %}}
A test on simulated people, where the truth is known
<!--slot-->

We **simulate** people whose ages at death we draw ourselves. Each is invited at
a random age from 40 to 79, only the living join, and each is watched for 12
years. Nobody in this box exists.

Of those alive at 40, 81.1 in 100 are in truth alive at
70. Counting from the joining age gives 81.9, and
forgetting it gives 91.0.

A model with a shape can use the joining ages too. Each person's share of the
likelihood is divided by the chance of having lived to join:

$$L = \prod_j \frac{h(b_j)^{d_j}\, S(b_j)}{S(a_j)}$$

Here \(a_j\) is the age at joining, \(b_j\) the last age, \(d_j\) is 1 for a
death, \(h\) is the hazard and \(S\) the share alive. `survreg` does not take
joining ages, so we write the likelihood ourselves and let `optim` search.

With the joining ages the search finds shape 8.0
and scale 84.9, against a truth of 8 and 85. Without
them it finds 10.7 and
86.7, as `survreg` does, which confirms our code and
shows its error.

{{% lectures/code %}}

``` r
set.seed(11) # every person here is invented
born <- 12000
dies_at <- rweibull(born, shape = 8, scale = 85)
invited <- runif(born, 40, 79)
came <- dies_at > invited # the dead cannot come
made <- data.frame(entry = invited[came],
  exit = pmin(dies_at, invited + 12)[came],
  died = as.numeric(dies_at <= invited + 12)[came])
truth <- exp((40 / 85)^8 - (70 / 85)^8) # alive at 70, from 40
alive70 <- function(f) summary(f, times = 70)$surv
est <- c(truth = truth,
  late = alive70(survfit(Surv(entry, exit, died) ~ 1, made)),
  naive = alive70(survfit(Surv(exit, died) ~ 1, made)))
c(joined = nrow(made), never_met = born - nrow(made))
```

       joined never_met 
        10680      1320 

``` r
round(100 * est, 1)
```

    truth  late naive 
     81.1  81.9  91.0 

``` r
# minus the log likelihood of a Weibull curve
minus_log <- function(p, entry, d = made) {
  shape <- exp(p[1]); scale <- exp(p[2])
  h <- log(shape / scale) + (shape - 1) * log(d$exit / scale)
  -sum(d$died * h - (d$exit / scale)^shape +
         (entry / scale)^shape)
}
search <- function(entry) {
  o <- optim(c(log(5), log(80)), minus_log, entry = entry,
             method = "BFGS", control = list(reltol = 1e-12))
  setNames(exp(o$par), c("shape", "scale"))
}
with_entry <- search(made$entry)
without <- search(0)
package <- survreg(Surv(exit, died) ~ 1, data = made)
rbind(truth = c(8, 85), with_entry, without,
  survreg_without = c(1 / package$scale, exp(coef(package))))
```

                        shape    scale
    truth            8.000000 85.00000
    with_entry       8.037959 84.88187
    without         10.740282 86.68822
    survreg_without 10.740307 86.68814

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Late entry has a second price, paid at the young end of the curve.

{{% lectures/code %}}

``` r
late <- survfit(Surv(age, exit, died) ~ 1, data = cohort)
naive <- survfit(Surv(exit, died) ~ 1, data = cohort)
at70 <- sapply(list(late = late, naive = naive), function(f) {
  s <- summary(f, times = 70)
  c(dead = 1 - s$surv, low = 1 - s$upper, high = 1 - s$lower)
})
round(100 * at70, 1)
```

         late naive
    dead 20.1   9.4
    low  18.6   8.6
    high 21.7  10.1

``` r
half <- rbind(late = unlist(quantile(late, 0.5)),
              naive = unlist(quantile(naive, 0.5)))
round(half, 1)
```

          quantile.50 lower.50 upper.50
    late         83.1     82.4     83.7
    naive        85.5     85.1     85.9

``` r
ways <- c("From the age of joining", "Joining age forgotten")
curve <- function(f, label) {
  s <- summary(f, times = seq(40, 90, 0.25), extend = TRUE)
  data.frame(age = s$time, alive = 100 * s$surv, way = label)
}
two <- rbind(curve(late, ways[1]), curve(naive, ways[2]))
two$way <- factor(two$way, ways)
ggplot(two, aes(age, alive, colour = way, linetype = way)) +
  geom_hline(yintercept = 50, colour = "grey60",
             linetype = "dotted") +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  guides(colour = guide_legend(ncol = 1),
         linetype = guide_legend(ncol = 1)) +
  labs(x = "Age (years)", y = "Still alive (%)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Late entry in R, a Cox model on age, and the condition checked
{{% /lectures/then %}}
{{% lectures/then %}}
A test on simulated people, where the truth is known
{{% /lectures/then %}}
{{% /lectures/code %}}

## A room with seven people

Only people examined young can be in the room at young ages. In the whole file
that is still hundreds. In a smaller group it is not.
752 people said at the examination that they had been told
of coronary heart disease or a heart attack. <a href="#fig-heart" class="quarto-xref">Figure 3</a> draws their survival by
age, and under it the number being watched.

<figure id="fig-heart">
<img src="figures/fig-heart-1.svg" alt="In the upper panel, two falling step curves of the share alive against age. The curve from 40 drops at once, at age 40.6, and then stays flat until age 51.1. The curve from 50 starts at 100 percent and stays above it. In the lower panel the number watched is 7 just after 40 and climbs to over a hundred only in the fifties." loading="lazy">
<figcaption>Figure 3: Above, 752 people told of heart disease, counted from 40 and from 50. Below, how many of them were being watched at each age.</figcaption>
</figure>

The first death in this group comes at age 40.6, when
7 people are being watched. One of 7 is
14 in 100, and the curve drops by that much in one step.
Then it lies flat until 51.1. That is no safe decade: few were
watched, and none of them happened to die.

Every later point carries that step. Counted from 40,
48 in 100 are alive at 70. Counted from 50,
56 are. The questions differ, and the bridge between
them rests on one death among 7 people.

So start the curve where the room holds a fair number of people, say so, and
print the numbers in the room. Choose that age beforehand. We chose
50 with the curve in front of us, which is the weaker way. Of those in this group
alive at 50, half had died by age 71.8
(plausible values 69.5 to
74.9), against
83.4 for everyone in the file alive at 50. This describes
people grouped by what they had been told, and measures no effect of the disease.

{{% lectures/code %}}

``` r
ill <- cohort[cohort$heart == 1, ]
watched <- function(t) sum(ill$age < t & ill$exit >= t)
from40 <- survfit(Surv(age, exit, died) ~ 1, data = ill)
# the same, for those alive at 50
from50 <- survfit(Surv(age, exit, died) ~ 1, data = ill,
                  start.time = 50)
first <- data.frame(age = from40$time, room = from40$n.risk,
                    died = from40$n.event, alive = from40$surv)
head(first[first$died > 0, ], 4)
```

           age room died     alive
    1 40.58333    7    1 0.8571429
    5 51.08333   77    1 0.8460111
    6 51.83333   76    1 0.8348794
    7 52.00000   75    1 0.8237477

``` r
sapply(c(45, 50, 60), watched)
```

    [1]  17  55 123

``` r
alive70 <- function(f) summary(f, times = 70)$surv
c(from_40 = alive70(from40), from_50 = alive70(from50))
```

      from_40   from_50 
    0.4765692 0.5559974 

``` r
middle <- rbind(from_40 = unlist(quantile(from40, 0.5)),
                from_50 = unlist(quantile(from50, 0.5)))
all50 <- survfit(Surv(age, exit, died) ~ 1, data = cohort,
                 start.time = 50)
round(rbind(middle, everyone = unlist(quantile(all50, 0.5))), 1)
```

             quantile.50 lower.50 upper.50
    from_40         68.9     56.5     75.5
    from_50         71.8     69.5     74.9
    everyone        83.4     82.8     84.0

``` r
panels <- c("Still alive (%)", "People being watched")
steps <- function(f, ages, label) {
  s <- summary(f, times = ages, extend = TRUE)
  data.frame(age = s$time, y = 100 * s$surv, curve = label)
}
top <- rbind(
  steps(from40, seq(40, 90, 0.1), "Counted from 40"),
  steps(from50, seq(50, 90, 0.1), "Counted from 50"))
top$panel <- panels[1]
ages <- seq(40.1, 90, 0.1)
under <- data.frame(age = ages, y = sapply(ages, watched),
                    panel = panels[2])
top$panel <- factor(top$panel, panels)
under$panel <- factor(under$panel, panels)
ggplot(top, aes(age, y)) +
  geom_line(aes(colour = curve, linetype = curve),
            linewidth = 0.9) +
  geom_line(data = under, linewidth = 0.9) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  labs(x = "Age (years)", y = NULL, colour = NULL,
       linetype = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## Between two visits

People we do meet have unseen moments. The milk was fine on Monday and sour on
Thursday, and nobody saw it turn.

The liver patients of [The Baseline Nobody Needs](/lectures/survival-analysis/cox/) were
in a trial at the Mayo Clinic from 1974 to 1984. Their disease slowly destroys
the small bile ducts of the liver. They were due back after six months, after a
year and then yearly, with extra visits in between, often because they were doing
worse. At the visits it was noted whether fluid had collected in the belly, called
**ascites**. How long until it does?

Of 312 patients, 24 had it at the first visit:
left censored. Of the 288 who started without it, 79 were found
with it later. It came after the last visit without it, and no later than the
first visit with it. That is **interval censoring**, and
<a href="#fig-stretches" class="quarto-xref">Figure 4</a> shows six patients.

<figure id="fig-stretches">
<img src="figures/fig-stretches-1.svg" alt="Six horizontal lines of visits against years since the first visit. Patients K, L, N and O have open circles for visits without fluid, then a thick dashed stretch ending in a filled circle for the first visit with it. N's stretch is the longest, about 3.7 years. M has only open circles. P has open circles and then a cross for death." loading="lazy">
<figcaption>Figure 4: The thick dashed stretch is where the fluid came. M and P were never seen with it.</figcaption>
</figure>

Half of the stretches are shorter than 1.0 years, and the
longest is 3.7. We need not guess a day inside it. We can ask how often a
given curve would produce "between these two visits".

{{% lectures/walkthrough id="2" %}}
Which of two guesses fits three records better?
<!--slot-->

1.  Three records, rounded to half years. K had no fluid at 0.5 years and had it
    at 1. L had none at 2 and had it at 3. M still had none at 5.

2.  Two guesses. Each year, of those still without fluid, 5 in 100 get it (slow),
    or 20 in 100 (fast). The share still without it after some years is 0.95 or
    0.80 raised to that number.

3.  A record "between two visits" has the chance of being without fluid at the
    first, minus that chance at the second. For K and L:

    slow: 0.025 and 0.045

    fast: 0.094 and 0.128

4.  For M it is the chance of still being without it at 5 years.

    slow: 0.774; fast: 0.328

5.  Multiply the three.

    slow: 0.0009; fast: 0.0040

{{% lectures/result %}}

The fast guess makes these three records about
5 times as probable. No date was needed.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$L = \prod_j \big( S(l_j) - S(r_j) \big)$$

\(l_j\) is the last visit without the event and \(r_j\) the first with it.
For a person never seen with it, \(S(r_j)\) is 0.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
free <- function(t, gets) (1 - gets)^t # share still without it
slow <- c(free(0.5, 0.05) - free(1, 0.05),
          free(2, 0.05) - free(3, 0.05), free(5, 0.05))
fast <- c(free(0.5, 0.20) - free(1, 0.20),
          free(2, 0.20) - free(3, 0.20), free(5, 0.20))
round(rbind(slow, fast), 3)
```

          [,1]  [,2]  [,3]
    slow 0.025 0.045 0.774
    fast 0.094 0.128 0.328

``` r
c(slow = prod(slow), fast = prod(fast))
```

            slow         fast 
    0.0008617285 0.0039605634 

``` r
prod(fast) / prod(slow)
```

    [1] 4.596069

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The computer takes every record and searches for the curve that makes them most probable, as in
[Which World Fits?](/lectures/statistics/likelihood/). The curve may be given a
smooth shape, or left free to step wherever the records allow.[^3]

{{% lectures/code %}}

``` r
# visits of the trial's patients where ascites was noted
v <- pbcseq[!is.na(pbcseq$ascites), ]
start <- v[!duplicated(v$id), ]
c(patients = nrow(start), had_it_at_once = sum(start$ascites))
```

          patients had_it_at_once 
               312             24 

``` r
v <- v[v$id %in% start$id[start$ascites == 0], ]
# for each: last visit without it, first visit with it (years)
one <- function(d) {
  k <- which(d$ascites == 1)[1] # first visit with it
  none <- is.na(k)
  data.frame(id = d$id[1], status = d$status[1],
    last = if (none) max(d$day) else d$day[k - 1],
    found = if (none) NA else d$day[k],
    later = !none && k < nrow(d),
    gone = !none && any(d$ascites[-seq_len(k)] == 0))
}
a <- do.call(rbind, lapply(split(v, v$id), one))
a$last <- a$last / 365.25
a$found <- a$found / 365.25
ev <- !is.na(a$found)
c(free_at_start = nrow(a), found = sum(ev))
```

    free_at_start         found 
              288            79 

``` r
gap <- (a$found - a$last)[ev]
round(c(middle_gap = median(gap), longest = max(gap)), 2)
```

    middle_gap    longest 
          0.98       3.70 

``` r
# not found: 0 alive, 1 new liver, 2 died
table(a$status[!ev])
```

      0   1   2 
    124  20  65 

``` r
c(later_record = sum(a$later), found_none_again = sum(a$gone))
```

        later_record found_none_again 
                  41               26 

``` r
who <- c(K = 100, L = 111, M = 280, N = 89, O = 9, P = 5)
six_ids <- data.frame(id = who, name = factor(
  paste("Patient", names(who)),
  paste("Patient", rev(names(who)))))
a[match(who, a$id), c("id", "last", "found", "status")]
```

         id      last     found status
    100 100 0.4681725 0.9801506      2
    111 111 2.0068446 3.0061602      1
    280 280 5.0321697        NA      0
    89   89 0.4928131 4.1943874      2
    9     9 3.8220397 6.2368241      2
    5     5 3.9835729        NA      1

``` r
seen <- merge(v[v$id %in% who, ], six_ids)
seen$years <- seen$day / 365.25
hit <- merge(a[a$id %in% who, ], six_ids)
seen <- seen[seen$years <=
  ifelse(is.na(hit$found), hit$last, hit$found)[
    match(seen$id, hit$id)] + 0.001, ]
seen$what <- factor(ifelse(seen$ascites == 1, "Fluid", "No fluid"),
                    c("No fluid", "Fluid"))
dead <- merge(start[start$id %in% who[["P"]], ], six_ids)
dead$years <- dead$futime / 365.25
ggplot(seen, aes(years, name)) +
  geom_line(colour = "grey60") +
  geom_segment(data = hit[!is.na(hit$found), ],
               aes(x = last, xend = found, yend = name),
               colour = "#8a4b00", linewidth = 3,
               linetype = "22") +
  geom_point(aes(shape = what), size = 3, stroke = 1.2,
             fill = "white") +
  geom_point(data = dead, shape = 4, size = 3.5,
             stroke = 1.4) +
  scale_shape_manual(values = c(21, 16),
    labels = c("Visit: no fluid", "Visit: fluid")) +
  labs(x = "Years since the first visit", y = NULL,
       shape = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Which of two guesses fits three records better?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The date of the visit is not the date

One shortcut enters the date of the visit as the date of the event. Another takes
the day halfway between the two visits. <a href="#fig-three" class="quarto-xref">Figure 5</a> tries all three ways.

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Three rising step curves of the share with fluid against years since the first visit, over the first five years. The curve from both visits and the curve from the halfway day lie close together. The curve from the visit date lies below them in the early years, at three years standing at 16 percent, against 20 and 19." loading="lazy">
<figcaption>Figure 5: Fluid found, three ways. The visit date puts it late.</figcaption>
</figure>

With both visits kept, the curve puts the share with fluid by three years at
about 20 in 100. A smooth curve through the same records says
19, with plausible values from 15 to
24 (a 95% confidence interval). The visit date says
16: that date is never early and nearly always late, so
patients look better off than they were. The halfway day says
19, close here.

Is the halfway day always so kind? To know, we need a truth, so **we simulate**.
We invent two groups of 2,000 patients in whom the fluid comes in exactly the
same way, half of them having it within two years. One group is seen every six
months, the other every two years.

{{% lectures/table id="tbl-sim" %}}

<div class="table-scroll">

| Method           | Seen every 6 months | Seen every 2 years |
|:-----------------|--------------------:|-------------------:|
| Visit date       |                 2.5 |                3.5 |
| Halfway day      |                 2.1 |                2.4 |
| Both visits kept |                 2.0 |                2.0 |

</div>

<!--slot-->
Table 2: Simulated patients: years by which half have the fluid, read from smooth curves. The truth is 2 years in both groups.
{{% /lectures/table %}}

In the first row of <a href="#tbl-sim" class="quarto-xref">Table 2</a>, the visit date invents a difference of about
a year between two
groups that do not differ at all. The halfway day invents a smaller one. Only the
method that keeps both visits finds the two groups alike, and close to the truth.

So the halfway day does little harm when the gaps are short next to the times you
are measuring, and alike in the groups you compare. Cancer trials meet this when
growth of a tumour is seen only on scans: the scan date puts it too late, and
wider gaps make it later still.[^4] A tutorial on such data warns that
shortcuts can mislead and tend to make the answer look surer than it is.[^5]

Our liver curve has soft spots. It takes for granted that the timing of visits
has nothing to do with the fluid, yet extra visits were often made because a
patient was worse. Of those never seen with it, 65 died. We
stop their clocks at the last visit, so the curve is no forecast of how many will
ever have it: death is a [competing event](/lectures/statistics/survival/). And
fluid can go again, so our event is the first time it was found.

{{% lectures/deeper %}}
The likelihood of what was never seen, written out
<!--slot-->

Let \(S\) be the share without the event, \(f\) the density, and \(a\) the time
at which a person joined. Each record contributes the chance of what was seen,
given that the person was there to be seen:

<div class="table-scroll">

| What we saw                   | Contributes              |
|-------------------------------|--------------------------|
| event at \(t\)                | \(f(t) / S(a)\)          |
| no event up to \(c\)          | \(S(c) / S(a)\)          |
| event before \(l\)            | \((S(a) - S(l)) / S(a)\) |
| event between \(l\) and \(r\) | \((S(l) - S(r)) / S(a)\) |

</div>

With everybody followed from the start, <span class="lc-nowrap">\(S(a) = 1\).</span> Truncation is the
denominator; the three kinds of censoring change the numerator.

Here is the interval likelihood for a Weibull curve written by hand, searched
with `optim`, and set beside `survreg`.

The two agree: shape 0.91 and scale
16.6 years. A shape below 1 means a hazard that falls with
time, above 1 one that rises. Entering the visit date as exact gives another
picture:

The shape moves from 0.91 (0.75
to 1.12) to 1.15
(0.96 to 1.38). Both
intervals hold 1, so these data do not fix the direction. Still, the shortcut
leans it the other way, because no event can be dated before a first return
visit.

{{% lectures/code %}}

``` r
l <- ifelse(is.na(use$lower), 0, use$lower)
r <- ifelse(is.na(use$upper), Inf, use$upper)
minus_log <- function(p) {
  S <- function(t) exp(-(t / exp(p[2]))^exp(p[1]))
  -sum(log(S(l) - S(r)))
}
o <- optim(c(0, log(5)), minus_log, method = "BFGS",
           control = list(reltol = 1e-12))
mine <- c(shape = exp(o$par[1]), scale = exp(o$par[2]),
          loglik = -o$value)
theirs <- c(1 / smooth$scale, exp(coef(smooth)),
            smooth$loglik[2])
rbind(mine, theirs)
```

               shape    scale   loglik
    mine   0.9146116 16.55029 -301.381
    theirs 0.9146120 16.55028 -301.381

``` r
exact <- survreg(Surv(pmax(visit, 1 / 365), ev2) ~ 1, data = use)
# shape and its 95% interval
shape_of <- function(f) {
  se <- sqrt(vcov(f)["Log(scale)", "Log(scale)"])
  c(shape = 1, low = exp(-1.96 * se), high = exp(1.96 * se)) /
    f$scale
}
shapes <- rbind(kept = shape_of(smooth), visit = shape_of(exact))
round(shapes, 2)
```

          shape  low high
    kept   0.91 0.75 1.12
    visit  1.15 0.96 1.38

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The free curve has a recipe too.

{{% lectures/deeper %}}
Intervals in R, the free curve by hand, and what to report
<!--slot-->

`Surv(lower, upper, type = "interval2")` takes the two ends. A missing lower end
means left censored, a missing upper end right censored. `survfit` draws the free
curve, `survreg` fits shapes and explanatory variables. A Cox model in
`survival` does not take intervals.

Turnbull's recipe for the free curve shares each record's one unit out over the
pieces of time it allows, in proportion to the current curve. The shares give a
new curve. Repeat until nothing moves.

By hand 19.8 in 100 by three years, from `survfit`
19.8.

**The files.** Fluid comes and goes. Of 41 patients found with it
who have a later record, 26 had a later visit without it.
60 visits have no entry for fluid and
are skipped. 18 patients have no second visit with an
entry, so their records say nothing. The help page of this record of visits notes
that some values taken at the start differ from the day-one file, where errors in age
and in a clotting test were found after the first analysis. We use neither.

**For a paper.** "Time to first recorded ascites was treated as interval censored
between visits and estimated by non-parametric maximum likelihood. Death and
liver transplant before it were censored at the last visit." Give the planned
and actual visit times, by group.

{{% lectures/code %}}

``` r
cuts <- sort(unique(c(l, r)))
pieces <- length(cuts) - 1
allows <- sapply(seq_len(pieces), function(k) {
  l <= cuts[k] & r >= cuts[k + 1]
})
p <- rep(1 / pieces, pieces)
repeat {
  share <- sweep(allows, 2, p, "*")
  new <- colMeans(share / rowSums(share))
  done <- max(abs(new - p)) < 1e-9
  p <- new
  if (done) break
}
own3 <- sum(p[cuts[-1] <= 3])
round(100 * c(by_hand = own3, survfit = by3[["kept"]]), 2)
```

    by_hand survfit 
      19.77   19.77 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# a single visit says nothing, so it is left out
use <- a[ev | a$last > 0, ]
ev2 <- !is.na(use$found)
use$lower <- ifelse(use$last == 0, NA, use$last)
use$upper <- use$found
use$visit <- ifelse(ev2, use$found, use$last)
use$mid <- ifelse(ev2, (use$last + use$found) / 2, use$last)
kept <- survfit(Surv(lower, upper, type = "interval2") ~ 1,
                data = use)
dated <- survfit(Surv(visit, ev2) ~ 1, data = use)
halfway <- survfit(Surv(mid, ev2) ~ 1, data = use)
by3 <- sapply(list(kept = kept, visit = dated, mid = halfway),
  function(f) 1 - summary(f, times = 3, extend = TRUE)$surv)
round(100 * by3, 1)
```

     kept visit   mid 
     19.8  15.6  19.2 

``` r
# a smooth (Weibull) curve through the same intervals
smooth <- survreg(Surv(lower, upper, type = "interval2") ~ 1,
                  data = use)
```

``` r
ways <- c("Both visits kept", "Halfway day", "Visit date")
rising <- function(f, label) {
  s <- summary(f, times = seq(0, 5, 0.02), extend = TRUE)
  data.frame(years = s$time, share = 100 * (1 - s$surv),
             way = label)
}
three <- rbind(rising(kept, ways[1]), rising(halfway, ways[2]),
               rising(dated, ways[3]))
three$way <- factor(three$way, ways)
ggplot(three, aes(years, share, colour = way,
                  linetype = way)) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(
    values = c("#161c26", "#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "22", "longdash")) +
  scale_x_continuous(breaks = 0:5) +
  guides(colour = guide_legend(nrow = 2),
         linetype = guide_legend(nrow = 2)) +
  labs(x = "Years since the first visit", y = "Fluid found (%)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

``` r
set.seed(10) # both groups and all patients are invented
group <- function(gap, n = 2000) {
  came <- rexp(n, log(2) / 2) # half within 2 years, both groups
  seen <- came <= 8           # we watch for 8 years
  data.frame(gap, seen,
    last = pmin(floor(came / gap) * gap, 8),
    found = ifelse(seen, ceiling(came / gap) * gap, NA))
}
middle_of <- function(f) {
  unname(predict(f, data.frame(x = 1), "quantile", p = 0.5))
}
medians <- function(d) {
  visit <- ifelse(d$seen, d$found, d$last)
  mid <- ifelse(d$seen, (d$last + d$found) / 2, d$last)
  lower <- ifelse(d$last == 0, NA, d$last)
  c(visit = middle_of(survreg(Surv(visit, seen) ~ 1, d)),
    halfway = middle_of(survreg(Surv(mid, seen) ~ 1, d)),
    both = middle_of(survreg(
      Surv(lower, d$found, type = "interval2") ~ 1, d)))
}
sim <- cbind(often = medians(group(0.5)),
             rarely = medians(group(2)))
round(sim, 2)
```

            often rarely
    visit    2.46   3.53
    halfway  2.08   2.35
    both     2.00   1.99

{{% lectures/then %}}
The likelihood of what was never seen, written out
{{% /lectures/then %}}
{{% lectures/then %}}
Intervals in R, the free curve by hand, and what to report
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

"So what do I do?" asks the doctor. Say which kind of unseen it is. For people
who could not join, record when the others joined, claim nothing about earlier
times, and watch the size of the room. For moments between visits, keep both
visits and invent no date.

The doctor leafs through the liver file. "So the fluid comes, and later they
die."

"Some do," says the statistician. "Some die without it, and some get a new liver
first."

We followed one clock to one end. But fluid in the belly is one station on the
way, and there are others. That is [From Well to Ill to
Dead](/lectures/survival-analysis/multi-state/).

[^1]: Tsai, W.-Y., Jewell, N. P., & Wang, M.-C. (1987). A note on the
    product-limit estimator under right censoring and left truncation.
    *Biometrika*, 74(4), 883-886. <https://doi.org/10.1093/biomet/74.4.883>

[^2]: Korn, E. L., Graubard, B. I., & Midthune, D. (1997). Time-to-event
    analysis of longitudinal follow-up of a survey: choice of the time-scale.
    *American Journal of Epidemiology*, 145(1), 72-80.
    <https://doi.org/10.1093/oxfordjournals.aje.a009034>

[^3]: Turnbull, B. W. (1976). The empirical distribution function with
    arbitrarily grouped, censored and truncated data. *Journal of the Royal
    Statistical Society Series B*, 38(3), 290-295.
    <https://doi.org/10.1111/j.2517-6161.1976.tb01597.x>

[^4]: Panageas, K. S., Ben-Porat, L., Dickler, M. N., Chapman, P. B., &
    Schrag, D. (2007). When you look matters: the effect of assessment schedule
    on progression-free survival. *Journal of the National Cancer Institute*,
    99(6), 428-432. <https://doi.org/10.1093/jnci/djk091>

[^5]: Lindsey, J. C., & Ryan, L. M. (1998). Methods for interval-censored
    data. *Statistics in Medicine*, 17(2), 219-238.
    [doi:10.1002/(sici)1097-0258(19980130)17:2\<219::aid-sim735\>3.0.co;2-o](https://doi.org/10.1002/%28sici%291097-0258%2819980130%2917:2%3C219::aid-sim735%3E3.0.co;2-o)
