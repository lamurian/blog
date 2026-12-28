---
title: Test Everybody?
description: >-
  A good test, used on people who feel well, can be wrong more often than right.
  When looking for disease helps, and where patients are lost on the way to
  care.
date: 2025-03-01T00:00:00.000Z
weight: 90
tags:
  - epidemiology
  - screening
  - r
math: true
aliases:
  - /lectures/comm-epid/screening/
  - /lectures/comm-epid/screening/slide/
params:
  kind: lecture
---


The health officer is still thinking about one visit. A volunteer asked an adult
of 42 whether anybody had ever said that the pressure was high. The answer was
no, and the cuff said 170. Asking people [misses most high blood
pressure](/lectures/community-epidemiology/measurement/).

"Then we stop asking," the officer says to you across the desk. "We test. A
machine on every market square, and anybody can walk up to it."

The doctor, who [sent you here from the heart
clinic](/lectures/community-epidemiology/population/) to look after the numbers,
does not look up. "And who sits beside it?"

Testing people who have not come with a complaint, to find a disease they do not
know they have, is called **screening**. The officer wants it for everybody, and
soon.

Our district in Indonesia has 8 health centres, each a *puskesmas*, the
public health centre that serves a subdistrict. Because we made the district up,
we can see who in it has high blood pressure, which no real health office can.

High blood pressure here means an upper reading of 140 mm Hg or more or a lower
one of 90 or more (written 140/90), or having been told of it, or taking drugs
for it. Of the 20,399 adults,
6,699 have it, and 4,918 of those,
73 in 100, have never been told.
They are the people a machine could find.

{{% lectures/code %}}

``` r
district <- read.csv("../../data/district.csv") # simulated
district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
# never told and on no drugs: the people a screen is meant for
unknown <- district[district$told == 0 & district$treated == 0, ]
unknown$raised <- unknown$sbp >= 140 | unknown$dbp >= 90
c(adults = nrow(district), high = sum(district$high),
  not_told = nrow(unknown), hidden = sum(unknown$raised))
```

      adults     high not_told   hidden 
       20399     6699    18618     4918 

{{% /lectures/code %}}

## An alarm is not a diagnosis

We invent a machine to try the idea. It measures you once and either sounds an
alarm or stays quiet. Of 100 people whose pressure is truly high, it sounds for
90, and that share is its **sensitivity**. Of 100 people whose pressure is not
high, it stays quiet for 85, which is its **specificity**. [Nobody Told
Me](/lectures/community-epidemiology/measurement/) explains both.

To judge it we need a truth: the pressure in the simulated file, which we take
to be what a careful check would find.

Those sound like good figures. Now a young man walks up, the machine beeps, and
he asks, "So do I have it?" Sensitivity cannot answer him, because it starts
from people already known to have high pressure, and he starts from an alarm.
So we follow 1,000 adults like him, under 30 and never told.

{{% lectures/walkthrough id="1" %}}
The machine beeps for somebody under 30. Is it right?
<!--slot-->

1.  Split the 1,000 by their true pressure.

    109 high, 891 not high

2.  The machine sounds for 90 in 100 of those with high pressure.

    98 right alarms, 11 missed

3.  It also sounds for 15 in 100 of those without.

    134 false alarms, 757 left in peace

4.  He is one of those it sounded for. Count all the alarms.

    98 + 134 = 232 alarms

5.  See how many of those alarms are right.

    98 / 232 = 42 in 100

{{% lectures/result %}}

About 42 alarms in 100 are right and
58 are false. For somebody like him, the alarm is
more often wrong than right.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{share of alarms that are right} = \frac{\text{right alarms}}{\text{all alarms}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
sens <- 0.90  # an invented machine
spec <- 0.85
young <- unknown[unknown$age < 30, ]
sick <- round(1000 * mean(young$raised)) # of 1,000 like him
well <- 1000 - sick
right <- round(sens * sick)          # alarms that are right
wrongly <- round((1 - spec) * well)  # false alarms
c(sick = sick, right = right, false = wrongly,
  percent_right = round(100 * right / (right + wrongly)))
```

             sick         right         false percent_right 
              109            98           134            42 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This share is the **positive predictive value**: of those with a positive test,
the proportion who have the condition.[^1] In machine learning it is called
[precision](/lectures/artificial-intelligence/evaluation/).

The machine is working as designed. At that age there are far more people
without high pressure than with it, and a small share of a large group
outnumbers a large share of a small one.

## The same machine, a different crowd

{{% lectures/table %}}
<div class="table-scroll">

| Age         | High, in 100 | Alarms right | Quiet right |
|:------------|-------------:|-------------:|------------:|
| 18 to 29    |           11 |           42 |          99 |
| 30 to 39    |           19 |           58 |          97 |
| 40 to 49    |           28 |           70 |          96 |
| 50 to 59    |           39 |           79 |          93 |
| 60 and over |           58 |           89 |          86 |

</div>
<!--slot-->
Never-told adults of the simulated district. The last two columns are out of 100 alarms and 100 quiet results.
{{% /lectures/table %}}

We gave the machine the same sensitivity and specificity at every age. What
changes from row to row is how many in the crowd have high pressure before
anybody is tested, the **prevalence**. Where it is higher, an alarm deserves
more belief.

The last column is the other side, the **negative predictive value**: how often
quiet means not high. At 60 and over, about 14 in 100 of
those the machine passes do have high pressure, and walk home reassured.
<a href="#fig-thousand" class="quarto-xref">Figure 1</a> compares the youngest crowd with the oldest.

<figure id="fig-thousand">
<img src="figures/fig-thousand-1.svg" alt="Two blocks of 1,000 marks. Under 30: 98 right alarms, 11 missed, 134 false alarms and the rest quiet and not high. At 60 and over: about 58 in 100 are high, and right alarms far outnumber false ones." loading="lazy">
<figcaption>Figure 1: Simulated district, 1,000 people per panel. Most alarms in the young are false.</figcaption>
</figure>
{{% lectures/takeaway %}}

The same invented machine is right in 42 alarms of 100 for adults
under 30 who have never been told, and in 89 of 100 at 60 and over,
so what an alarm is worth depends on who walks up.

{{% /lectures/takeaway %}}

Now switch on every market square. Suppose all 18,618 never-told
adults walk up.

We should expect about 6,481 alarms: 4,426 right,
2,055 false. About 492 people with high pressure get a quiet
machine. Every alarm is somebody to see again, on average about
810 for each health centre.

We could test only those of 40 or older. That means
48 in 100 of the tests, and it reaches
72 in 100 of the hidden
cases. The others are younger and would not be asked.

**An alarm is a reason for a careful second check, never a diagnosis.** Nobody
should be told they have high blood pressure, or handed a drug, because a
machine in a market beeped. A US panel of experts, the Preventive Services Task
Force, wants readings from outside the clinic before treatment
starts.[^2] A real first reading also misses far more than our invented
machine does. Studies checked a first clinic reading against a cuff that people then wore
through their day. Pooled, the first reading caught about 54 in 100 of those
with high pressure (plausible values 37 to 70) and passed 90 in 100 of those
without (84 to 95). The studies differed a lot.[^3]

{{% lectures/deeper %}}
For a report: the formula, what it assumes, what to write
<!--slot-->

Call the sensitivity <span class="lc-nowrap">\(a\),</span> the specificity \(b\) and the prevalence in the
crowd <span class="lc-nowrap">\(p\).</span> The positive predictive value is

$$\text{PPV} = \frac{a p}{a p + (1 - b)(1 - p)}$$

and the negative predictive value is

$$\text{NPV} = \frac{b (1 - p)}{b (1 - p) + (1 - a) p}$$

A shortcut uses the **likelihood ratio** of an alarm, how much more often it
sounds with the condition than without: <span class="lc-nowrap">\(a / (1 - b)\),</span> here
6. Multiply the odds before the test by it to get the
odds after. Under 30 the odds before are 109 to 891, and
after an alarm 6 times that.

The formulas assume that:

- sensitivity and specificity are the same in every crowd. For blood pressure
  this is doubtful: a crowd with many pressures close to 140 is harder to sort.
- the truth we judge against has no error. A real second check has some.
- the counts are what we expect on average. A real day at the market would
  differ by chance.

With the review's values instead of ours, 54 and 90 in 100, the alarms that are
right under 30 would be about
40 in 100.

Report the test, the truth it was judged against, who was tested, the
prevalence, and the counts in all four cells. In a real study the sensitivity and
specificity come with confidence intervals, and so do the predictive values. For
our invented machine: "Among never-told adults under 30 (prevalence
11%), an invented test with sensitivity 90% and specificity 85%
would have a positive predictive value of 42% and a negative
predictive value of 99%."

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
unknown$band <- cut(unknown$age, c(17, 29, 39, 49, 59, Inf),
  c("18 to 29", "30 to 39", "40 to 49", "50 to 59",
    "60 and over"))
hidden <- tapply(unknown$raised, unknown$band, mean)
# predictive values from sensitivity, specificity and prevalence
ppv <- sens * hidden / (sens * hidden + (1 - spec) * (1 - hidden))
npv <- spec * (1 - hidden) /
  (spec * (1 - hidden) + (1 - sens) * hidden)
round(100 * cbind(hidden, ppv, npv))
```

                hidden ppv npv
    18 to 29        11  42  99
    30 to 39        19  58  97
    40 to 49        28  70  96
    50 to 59        39  79  93
    60 and over     58  89  86

``` r
library(ggplot2)
kinds <- c("Right alarm", "Missed", "False alarm",
           "Rightly quiet")
crowd <- function(share, title) {
  ill <- round(1000 * share)
  found <- round(sens * ill)
  wrong <- round((1 - spec) * (1000 - ill))
  how_many <- c(found, ill - found, wrong, 1000 - ill - wrong)
  data.frame(title, kind = factor(rep(kinds, how_many), kinds),
             x = rep(1:40, 25), y = rep(25:1, each = 40))
}
two <- rbind(crowd(hidden[1], "Under 30"),
             crowd(hidden[5], "60 and over"))
two$title <- factor(two$title, c("Under 30", "60 and over"))
ggplot(two, aes(x, y, colour = kind, shape = kind)) +
  geom_point(size = 1.6, stroke = 0.7) +
  facet_wrap(~title, ncol = 1) +
  scale_colour_manual(values = c("#8a4b00", "#8a4b00",
                                 "#0f7981", "#b9bdc1")) +
  scale_shape_manual(values = c(15, 0, 16, 20)) +
  guides(colour = guide_legend(ncol = 2)) +
  labs(x = NULL, y = NULL, colour = NULL, shape = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
found <- round(sens * sum(unknown$raised))
wrong <- round((1 - spec) * sum(!unknown$raised))
missed <- sum(unknown$raised) - found
c(alarms = found + wrong, right = found, false = wrong,
  missed = missed, per_centre = round((found + wrong) / 8))
```

        alarms      right      false     missed per_centre 
          6481       4426       2055        492        810 

``` r
older <- unknown$age >= 40
round(100 * c(tested = mean(older),
  of_hidden = sum(unknown$raised[older]) / sum(unknown$raised)))
```

       tested of_hidden 
           48        72 

{{% /lectures/code %}}

## Looking early can look like living longer

After a year of testing, somebody may report that the people found by screening
lived longer after diagnosis than people who came feeling ill. That can be true
when screening has done nothing at all.

Take one invented person with a slow disease, who dies at 68 whatever happens.

<figure id="fig-lead">
<img src="figures/fig-lead-1.svg" alt="Two timelines from age 50 to 68. Without screening the diagnosis comes with symptoms at 62, so the person lives 6 years with the diagnosis. With screening it comes at 55, so the person lives 13 years with it. Both timelines end at death at 68." loading="lazy">
<figcaption>Figure 2: A drawing of one invented person. The screen moves the diagnosis earlier and leaves the death where it was.</figcaption>
</figure>

In <a href="#fig-lead" class="quarto-xref">Figure 2</a> the screened person has
7 more years of *knowing* and dies on the same day.
This head start is **lead time**.

There is a second trap, because a disease does not run at one speed. A screen on
one day finds whoever is silently ill on that day, and a slow disease stays
silent for longer, so it is more likely to be there to be found.

<figure id="fig-length">
<img src="figures/fig-length-1.svg" alt="Eight short lines, one year long, and eight long lines, five years long, starting at even intervals. A vertical line marks the screening day. It crosses one of the eight short lines and five of the eight long ones." loading="lazy">
<figcaption>Figure 3: A drawing with invented cases. Each line is the silent time of one person, and the screen on one day catches the long lines far more often.</figcaption>
</figure>

In <a href="#fig-length" class="quarto-xref">Figure 3</a> the two kinds are equally common, yet the screen catches
5 of the 8
slow cases and 1 of the
8 fast ones. Slow cases tend to do better
anyway. This is **length bias**. Its far end is **overdiagnosis**: finding
something real that would never have caused trouble before the person died of
something else.[^4] That person gets the label, and maybe the treatment,
for nothing.

How big can the illusion be? We simulate a world of invented cases where
screening changes nobody's date of death. With no screen at all, of those
diagnosed because of symptoms, 22 in 100 are alive five years later. Of
those found by one screen, counting from the screen,
56 in 100 are. And 21 in 100 of the screen's
finds would never have had symptoms. The sizes depend on what we put in.

{{% lectures/deeper %}}
The simulation, and how a real programme is judged
<!--slot-->

Half the invented cases are fast and half slow. Slow ones stay silent for
6 years on average and fast ones for 1, and after symptoms they die of the
disease after 8 and 2 years on average. Everybody can also die of something
else, on average 20 years after the disease begins. The screen is perfect and
happens once.

The screen's finds look better for two reasons at once. They are a slower
selection: among those of them who live to have symptoms,
34 in 100 live five years *from
the symptoms*, against 22 in 100 of all who have
symptoms. And their clock starts early, on average
3.7 years before the symptoms.

So survival after diagnosis cannot judge a programme. Compare deaths, or
strokes and heart attacks, among **everybody invited** and everybody not
invited, whether they came or not. Best is when chance decides who is invited,
for instance [village by village](/lectures/community-epidemiology/trial/). Comparing those
who walk up with those who do not is weak: they may differ in health and habits
before any test.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ways <- c("Waits for symptoms", "Is screened")
one <- data.frame(way = factor(ways, ways), told = c(62, 55))
one$years <- paste(68 - one$told, "years \"after diagnosis\"")
ggplot(one) +
  geom_segment(aes(x = 50, xend = told, y = 0, yend = 0),
               linetype = "dotted", linewidth = 0.8) +
  geom_segment(aes(x = told, xend = 68, y = 0, yend = 0),
               colour = "#0f7981", linewidth = 4) +
  geom_point(aes(told, 0), size = 4, colour = "#8a4b00") +
  geom_point(aes(68, 0), shape = 4, size = 4, stroke = 1.5,
             colour = "#161c26") +
  geom_text(aes((told + 68) / 2, 0.55, label = years)) +
  geom_text(aes(told, -0.55, label = paste("told at", told))) +
  annotate("text", x = 68, y = -0.55, label = "dies",
           hjust = 0.8) +
  facet_wrap(~way, ncol = 1) +
  scale_x_continuous(limits = c(49, 70)) +
  scale_y_continuous(limits = c(-0.9, 0.9)) +
  labs(x = "Age", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
screen_day <- 7
silent <- data.frame(
  speed = rep(c("Fast: silent for 1 year",
                "Slow: silent for 5 years"), each = 8),
  start = rep(0:7 + 0.5, 2), length = rep(c(1, 5), each = 8),
  case = rep(8:1, 2))
silent$caught <- with(silent,
  start < screen_day & screen_day < start + length)
ggplot(silent, aes(y = case, colour = caught,
                   linewidth = caught)) +
  geom_segment(aes(x = start, xend = start + length,
                   yend = case)) +
  geom_vline(xintercept = screen_day, linetype = "dashed") +
  facet_wrap(~speed, ncol = 1) +
  scale_colour_manual(values = c("#b9bdc1", "#8a4b00"),
                      labels = c("missed", "found")) +
  scale_linewidth_manual(values = c(1, 2.4),
                         labels = c("missed", "found")) +
  labs(x = "Years (screening day dashed)", y = NULL,
       colour = NULL, linewidth = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
set.seed(9)
n <- 200000
slow <- runif(n) < 0.5
onset <- runif(n, 0, 100)                 # silent disease begins
quiet <- rexp(n, 1 / ifelse(slow, 6, 1))  # years until symptoms
later <- rexp(n, 1 / ifelse(slow, 8, 2))  # symptoms to its death
other <- onset + rexp(n, 1 / 20)          # dies of other things
symptom <- onset + quiet
death <- pmin(symptom + later, other)     # no screen changes this
felt <- symptom < other                   # lives to have symptoms
day <- 70                                 # one screen, on one day
found <- onset < day & day < pmin(symptom, death)
five <- c(by_symptoms = mean((death - symptom)[felt] > 5),
          by_screen = mean((death - day)[found] > 5))
never <- mean(!felt[found])
round(100 * c(five, never_symptoms = never))
```

       by_symptoms      by_screen never_symptoms 
                22             56             21 

{{% /lectures/code %}}

## Where the people are lost

A screen only finds people. After that they have to be told, then treated, then
**controlled**, which here means on drugs and now below 140/90. These steps are
called the **care cascade**. A national survey of Indonesia in 2023 found high
blood pressure in 31.6 of every 100 adults of 18 and over.[^5]

{{% lectures/walkthrough id="2" %}}
Of 100 Indonesians with high blood pressure, where are they lost?
<!--slot-->

1.  Start with 100 who have it. Few have been told.

    100 − 26.9 = 73.1
    lost before diagnosis

2.  Some who were told take no drugs.

    26.9 − 22.4 =
    4.5 lost before treatment

3.  Most who take drugs are still at 140/90 or higher.

    22.4 −
    4.2 =
    18.2 lost before
    control

{{% lectures/result %}}

The biggest loss is before diagnosis. The next is between taking drugs and
having the pressure down.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# Indonesia 2023: of 100 with high blood pressure, typed from
# the paper by Muharram and others (2025)
indonesia <- c(has = 100, told = 26.9, treated = 22.4,
               controlled = 4.2)
-diff(indonesia) # lost at each step
```

          told    treated controlled 
          73.1        4.5       18.2 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Finding new people narrows the first loss and leaves the others. Suppose every case were found tomorrow and
then fared as those already diagnosed did. About
83 in 100 would be treated
and 16 in 100 controlled.
People found in a market might fare otherwise.

We compute the same steps for US adults examined in 2017 and 2018, and for our
simulated district.

<figure id="fig-cascade">
<img src="figures/fig-cascade-1.svg" alt="Three sets of bars falling from 100. Indonesia: told 27, treated 22, controlled 4. United States: told 81, treated 58, controlled 37. Simulated district: told 27, treated 21, controlled 9." loading="lazy">
<figcaption>Figure 4: Of 100 adults with high blood pressure, how many reach each step. The district is simulated, and the US figures say nothing about Indonesia.</figcaption>
</figure>

In the US, 81 in 100 had been told (plausible values
78 to 84),
58 were treated
(55 to 62) and
37 controlled
(34 to 41). These
are 95% confidence intervals. The surveys differ in years, ages and routines,
so the gap is large but its exact size is uncertain. Even in the US, most did
not have it controlled.

The district was built to resemble Indonesia, and is no evidence about it.

{{% lectures/deeper %}}
The US figures: how they were counted
<!--slot-->

We took adults of 18 and over with both pressures on file, weighted each by the
number of people that person stands for, and used the paper's definitions.
[Nobody Told Me](/lectures/community-epidemiology/measurement/) finds that 77 in
100 had been told. It counts only people measured high or on drugs, which leaves
out those once told whose pressure is now normal without drugs, and they are
counted here. The
intervals allow for the sampling of areas in the survey, as [Thirty
Villages](/lectures/community-epidemiology/survey/) explains. The pressure is a mean of up to
four readings in the US and of two or three in Indonesia. The paper left out
pregnant women, whom our file does not mark. By this definition somebody once
told, whose pressure is now normal without drugs, counts as not controlled.

Americans are older than Indonesians, and older people are more often told and
treated. So we give the US sample the age mix of the Indonesian one and count
again.

With Indonesia's ages the US figures are 80
told, 53 treated and
35 controlled in 100. Age explains only a
small part of the gap.

The paper's discussion prints slightly different percentages from its summary
and results. We use the latter.

Being measured is not the same as being told. A pooled study of 44 low and
middle income countries, with a somewhat different definition, found that about
74 in 100 of those with high blood pressure had had it measured at some time,
but only 39 had been diagnosed.[^6] An old measurement may of course
date from before the pressure rose.

{{% lectures/code %}}

``` r
band <- cut(bp$age, c(17, 29, 39, 49, 59, 69, 79, Inf))
# the paper's weighted age mix in 2023, %
target <- c(24.0, 22.2, 20.5, 16.4, 10.8, 4.8, 1.4)
target <- target / sum(target)
mine <- tapply(bp$weight[full], band[full], sum)
w <- bp$weight * as.vector(target / (mine / sum(mine)))[band]
young_us <- sapply(steps, share, among = has, w = w)
round(young_us, 1)
```

          told treated controlled
    share 80.4    52.5       34.9
    low   77.1    48.6       31.2
    high  83.7    56.5       38.7

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
bp <- read.csv("../../data/bp.csv")
# both pressures on file, as in the paper
full <- !is.na(bp$sbp) & !is.na(bp$dbp)
has <- full & (bp$sbp >= 140 | bp$dbp >= 90 |
                 bp$told %in% 1 | bp$treated %in% 1)
steps <- list(
  told = bp$told %in% 1 | bp$treated %in% 1,
  treated = bp$treated %in% 1,
  controlled = bp$treated %in% 1 & full &
    bp$sbp < 140 & bp$dbp < 90)
# weighted share, with an interval that respects the survey design
share <- function(yes, among, w) {
  p <- sum(w[among & yes]) / sum(w[among])
  u <- ifelse(among, w * (yes - p), 0) / sum(w[among])
  u <- rowsum(u, paste(bp$stratum, bp$psu))
  h <- sub(" .*", "", rownames(u))
  se <- sqrt(sum(tapply(u, h, function(z) length(z) * var(z))))
  half <- qt(0.975, length(h) - length(unique(h))) * se
  100 * c(share = p, low = p - half, high = p + half)
}
us <- sapply(steps, share, among = has, w = bp$weight)
round(us, 1)
```

          told treated controlled
    share 80.8    58.4       37.2
    low   77.7    54.9       33.5
    high  83.9    62.0       40.9

``` r
ours <- district$high
village <- 100 * c(
  told = mean((district$told | district$treated)[ours]),
  treated = mean(district$treated[ours]),
  controlled = mean((district$treated == 1 & district$sbp < 140 &
                       district$dbp < 90)[ours]))
places <- c("Indonesia, 2023", "US, 2017 and 2018",
            "Our district (simulated)")
stages <- c("Has it", "Told", "Treated", "Controlled")
cascade <- data.frame(
  place = factor(rep(places, each = 4), places),
  stage = factor(rep(stages, 3), rev(stages)),
  of_100 = c(indonesia, 100, us["share", ], 100, village))
```

``` r
ggplot(cascade, aes(of_100, stage, fill = place)) +
  geom_col() +
  geom_text(aes(label = round(of_100)), hjust = -0.2) +
  facet_wrap(~place, ncol = 1) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00", "#6b7178"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 115),
                     breaks = c(0, 50, 100)) +
  labs(x = "Of 100 with high blood pressure", y = NULL)
```

{{% lectures/then %}}
The US figures: how they were counted
{{% /lectures/then %}}
{{% /lectures/code %}}

## Before the first machine is switched on

In 1968 Wilson and Jungner set out, for the World Health Organization, what
should be true before people are screened. Their list is still the usual
starting point.[^7] Here is the heart of it, with ideas added since,
turned into questions.

{{% lectures/table %}}
<div class="table-scroll">

| The programme needs | Ask before starting |
|:-----------------------------------|:-----------------------------------|
| A problem that matters | How many have it and do not know? |
| A test people accept, and a second check | Who confirms an alarm, and how soon? |
| An agreed rule on whom to treat | At what pressure, after how many readings? |
| Treatment within reach, for years | Are there staff and drugs for the newly found? |
| More good than harm, at a fair cost | What does a false alarm cost a person? |
| Fair reach and informed choice | Who never comes, and who sees the results? |

</div>
<!--slot-->
Six things to settle first, in our own words.
{{% /lectures/table %}}

For blood pressure, the US task force judges with high
certainty that screening adults has a substantial net benefit, and advises it
from age 18 for people not known to have high pressure. That is advice
about US adults. The direct test is thinner: the review cited above reports one
large randomised trial, of a package that included screening, which reported
about 9 in 100 fewer hospital admissions for heart and blood vessel disease
(plausible values 3 to 14). Nothing in this chapter shows that machines
in our markets would save a life.

{{% lectures/deeper %}}
The criteria in full
<!--slot-->

Wilson and Jungner's ten, in short: an important health problem; an
accepted treatment; facilities to diagnose and treat; a stage that can be
recognised early; a suitable test; a test people accept; a disease whose course
is understood; an agreed policy on whom to treat; costs in balance with other
spending on care; and case finding as a continuing process, not a single
campaign.

Andermann and colleagues gathered criteria proposed since. A programme should
answer a recognised need, state its aims and its target group, rest on evidence
that it works, join education, testing, care and management, assure quality,
protect informed choice and confidentiality, give the whole target group fair
access, plan its evaluation from the start, and do more good than harm.

{{% /lectures/deeper %}}

The health officer goes down the six questions. We can answer the first,
with 4,918 adults in our district. The second is open,
since nobody has said who would check about
810 alarms at each health centre, and so is the third, since
140/90 is our line for high and no one has agreed how many readings it takes
before somebody is treated. The other three, on staff and drugs, on the harm and
cost of a false alarm, and on who never comes, are blank.

The officer gives up the machines on the market squares. What takes their place
is smaller. Adults are offered a blood pressure check, and a high reading is
taken again before anybody is told that they have a disease. Treatment places
and drugs are counted before the first check is offered, people are taken in no
faster than the health centres can manage, and somebody is named to answer for
each person found. The officer writes the three blank questions under the new plan.

[^1]: Altman, D. G., & Bland, J. M. (1994). Statistics Notes: Diagnostic
    tests 2: predictive values. *BMJ*, 309(6947), 102.
    <https://doi.org/10.1136/bmj.309.6947.102>

[^2]: US Preventive Services Task Force (2021). Screening for hypertension
    in adults: reaffirmation recommendation statement. *JAMA*, 325(16), 1650.
    <https://doi.org/10.1001/jama.2021.4987>

[^3]: Guirguis-Blake, J. M., Evans, C. V., Webber, E. M., Coppola, E. L.,
    Perdue, L. A., & Weyrich, M. S. (2021). Screening for hypertension in adults:
    updated evidence report and systematic review for the US Preventive Services
    Task Force. *JAMA*, 325(16), 1657. <https://doi.org/10.1001/jama.2020.21669>

[^4]: Welch, H. G., & Black, W. C. (2010). Overdiagnosis in cancer.
    *Journal of the National Cancer Institute*, 102(9), 605-613.
    <https://doi.org/10.1093/jnci/djq099>

[^5]: Muharram, F. R., Widyahening, I. S., & Danaei, G. (2025).
    Hypertension care performance in Indonesia: evidence from three waves of
    nationally representative cross-sectional surveys. *BMJ Open*, 15(12),
    e109588. <https://doi.org/10.1136/bmjopen-2025-109588>

[^6]: Geldsetzer, P., Manne-Goehler, J., Marcus, M. E., and others
    (2019). The state of hypertension care in 44 low-income and middle-income
    countries. *The Lancet*, 394(10199), 652-662.
    <https://doi.org/10.1016/s0140-6736(19)30955-9>

[^7]: Andermann, A., Blancquaert, I., Beauchamp, S., & Déry, V. (2008).
    Revisiting Wilson and Jungner in the genomic age: a review of screening
    criteria over the past 40 years. *Bulletin of the World Health
    Organization*, 86(4), 317-319. <https://doi.org/10.2471/blt.07.050112>
