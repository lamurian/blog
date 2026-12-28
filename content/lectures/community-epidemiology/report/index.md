---
title: The District on One Page
description: >-
  Everything we learnt has to fit on one page for people who must decide on
  Thursday. Choosing priorities, sitting down with the villages, and the work
  that comes back every week.
date: 2025-05-24T00:00:00.000Z
weight: 210
tags:
  - epidemiology
  - public-health
  - r
math: true
aliases:
  - /lectures/comm-epid/report/
  - /lectures/comm-epid/report/slide/
params:
  kind: lecture
---


"One page," says the health officer. "Ten minutes on Thursday. The people round
that table have roads and school roofs to think about too."

The doctor has written down everything we have found, and it runs to four pages.
The meeting wants to hear one thing, which is **what the district
should do first**.

The district is our
[invented one](/lectures/community-epidemiology/population/), with 96 villages
around 8 health centres, and nothing here is evidence about Indonesia.

{{% lectures/code %}}

``` r
district <- read.csv("../../data/district.csv") # simulated
villages <- read.csv("../../data/villages.csv") # simulated
children <- read.csv("../../data/children.csv") # simulated
cases <- read.csv("../../data/cases.csv")       # simulated

district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
district$raised <- district$sbp >= 140 | district$dbp >= 90
```

``` r
high <- district[district$high, ]
told <- district[district$told == 1, ]
high$never <- high$told == 0 & high$treated == 0

n <- c(never = sum(high$never),
       still = sum(told$raised),
       smoke = sum(district$smoker),
       vacc = sum(children$vaccinated == 0),
       diar = round(nrow(cases) / 3)) # visits a year, 3 years
share <- c(never = mean(high$never), still = mean(told$raised),
           smoke = mean(district$smoker),
           vacc = mean(children$vaccinated == 0))
men <- mean(district$smoker[district$sex == "male"])
n
```

    never still smoke  vacc  diar 
     4918  1138  7174   486  1796 

``` r
round(100 * share)
```

    never still smoke  vacc 
       73    64    35    37 

``` r
# the poorest and the richest fifth of households
ends <- function(x, fifth) tapply(x, fifth, mean)[c(1, 5)]
fifths <- rbind(
  never = ends(high$never, high$wealth),
  still = ends(told$raised, told$wealth),
  smoke = ends(district$smoker, district$wealth),
  vacc = ends(children$vaccinated == 0, children$wealth))
gap <- 100 * (fifths[, "1"] - fifths[, "5"])
round(100 * fifths)
```

           1  5
    never 82 63
    still 60 64
    smoke 39 32
    vacc  56 17

{{% /lectures/code %}}

## Three ways to count, three winners

Five problems have followed us here. Blood pressure appears twice, because
finding people and bringing their pressure down are different jobs. **High blood
pressure** means, [as before](/lectures/community-epidemiology/survey/), 140/90 mm Hg or
more, or ever told of it or treated for it.

{{% lectures/table id="tbl-problems" %}}

<div class="table-scroll">

| Problem                   | In the district     | Share                        |
|:------------------------|:-------------------|:---------------------------|
| High pressure, never told | 4,918 adults        | 73 in 100 with high pressure |
| Told, pressure still high | 1,138 adults        | 64 in 100 of those told      |
| Smoking                   | 7,174 adults        | 35 in 100 adults             |
| Missed vaccines           | 486 children        | 37 in 100 children           |
| Watery diarrhoea          | 1,796 visits a year | visits, not people           |

</div>

<!--slot-->
Table 1: Simulated district. Each share has its own group.
{{% /lectures/table %}}

"Still high" means told, and still 140/90 or more. "Missed vaccines" are children of 1 to 4
without all the basic ones.

The obvious rule is to start with the biggest number. By heads, smoking wins,
with 7,174 adults. By share of its own group, hidden pressure
wins with 73 in 100, though among all adults it is only
24 in 100. Or ask
[who is left behind](/lectures/community-epidemiology/inequality/). In the poorest fifth of
households 56 in 100 children miss a vaccine and in the
richest 17, a wider gap than for any other problem we
can split this way. Each of the three questions picks a different problem.

## Say what counts, then score it

Think of choosing a house. One is cheap, one is near work, one stays dry in the
rains. None wins on everything, so you decide what matters and how much. For a
district this is **priority setting**.

A review in public health gathered more than 300 criteria for it from 40 studies,
and asked that the choosing be formal, open and shared.[^1] What follows is **our
own scoring** and no standard method. It has four questions, each worth 1 to 3
points.

- **How many?** 1 point below 1,000, 2 below 4,000, 3 from 4,000.
- **How unfair?** How much worse off is the poorest fifth than the richest? 1
  point below 10 percentage points, 3 from 30, 2 between or if not recorded.
- **How bad if left?** Our judgement.
- **Can we act?** Our judgement. Is there a known step within reach?

Our judgement leans on a little evidence. In the US adults we
[followed for years](/lectures/community-epidemiology/cohort/), an observational study (nobody assigned anything),
those with high pressure died 1.40 times as fast as others of the
same age and sex (plausibly 1.26 to 1.56, a
95% confidence interval), and current smokers 2.69 times as
fast as people who never smoked (2.37 to
3.05). The first rests
[mostly on people already treated](/lectures/community-epidemiology/burden/). With a high
reading and no treatment it was 1.19
(1.01 to 1.39), again at the same
age and sex. Score the harm of
hidden pressure 2, and the missed children lead alone.

A vaccine is a known step, and the hard part is reaching the child. Hidden
pressure needs a check, a second check and then care. Smoking gets 1 because we
have not studied how to help people stop, which is no sign that nothing works. At 3 it
would tie at 10. Diarrhoea gets 2 for both, since we can
trace an outbreak, but have not studied the everyday cases.

{{% lectures/table id="tbl-scores" %}}

<div class="table-scroll">

| Problem    |     Points | Total |
|:-----------|-----------:|------:|
| Never told | 3, 2, 3, 2 |    10 |
| Still high | 2, 1, 3, 3 |     9 |
| Smoking    | 3, 1, 3, 1 |     8 |
| Vaccines   | 1, 3, 3, 3 |    10 |
| Diarrhoea  | 2, 2, 2, 2 |     8 |

</div>

<!--slot-->
Table 2: Our scores, with points in the order many, unfair, bad, act.
{{% /lectures/table %}}
{{% lectures/walkthrough id="1" %}}
How does a problem with few people reach the top?
<!--slot-->

1.  Missed vaccines are 486 children, under 1,000.

    1 point for how many

2.  Take the richest fifth's share from the poorest's.

    56 − 17 =
    39 points

    3 points for how unfair

3.  Add our two judgements, how bad and can we act.

    1 + 3 + 3 + 3 = 10

{{% lectures/result %}}

The missed children score 10, level with hidden pressure
(3 + 2 + 3 + 2).

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The two tie at the top, and the sum will not make the choice for us.

{{% lectures/code %}}

``` r
# 1 to 3 points. The first two follow a rule, from the data.
many <- 1 + (n >= 1000) + (n >= 4000)
unfair <- c(1 + (gap >= 10) + (gap >= 30),
            diar = 2) # not recorded: the middle
# The last two are our judgement.
harm <- c(never = 3, still = 3, smoke = 3, vacc = 3, diar = 2)
act <- c(never = 2, still = 3, smoke = 1, vacc = 3, diar = 2)
score <- cbind(many, unfair, harm, act)
total <- rowSums(score)
cbind(score, total)
```

          many unfair harm act total
    never    3      2    3   2    10
    still    2      1    3   3     9
    smoke    3      1    3   1     8
    vacc     1      3    3   3    10
    diar     2      2    2   2     8

``` r
library(survival)
cohort <- read.csv("../../data/cohort.csv") # US adults
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
cohort$smoking <- factor(cohort$smoking,
  c("never", "former", "current"))
# how fast people died, at the same age and sex
ratio <- function(model, term) {
  exp(c(coef(model)[[term]], confint(model)[term, ]))
}
by_pressure <- coxph(Surv(months, died) ~ high + age + sex,
                     cohort)
by_smoking <- coxph(Surv(months, died) ~ smoking + age + sex,
                    cohort)
hr_high <- ratio(by_pressure, "highTRUE")
hr_smoke <- ratio(by_smoking, "smokingcurrent")
# the same for pressure, with the treated set apart
status <- ifelse(cohort$high, "untreated", "no")
status[cohort$treated == 1] <- "treated"
cohort$pressure <- factor(status, c("no", "untreated", "treated"))
apart <- coxph(Surv(months, died) ~ pressure + age + sex,
               cohort)
hr_untreated <- ratio(apart, "pressureuntreated")
round(rbind(hr_high, hr_smoke, hr_untreated), 2)
```

                      2.5 % 97.5 %
    hr_high      1.40  1.26   1.56
    hr_smoke     2.69  2.37   3.05
    hr_untreated 1.19  1.01   1.39

{{% /lectures/code %}}

## Change what matters and the order changes

So far each question counted the same, although nothing says that it should. How much one
counts is its **weight**.

<figure id="fig-places">
<img src="figures/fig-places-1.svg" alt="A grid of five problems by five ways of weighting, each cell holding a place from 1 to 5. Never told is first when all count the same, when how many counts three times and when how bad does. Vaccines are first when all count the same, and when how unfair, how bad or can we act counts three times." loading="lazy">
<figcaption>Figure 1: Place of each problem under five weightings. First place changes hands (simulated district, our scores).</figcaption>
</figure>

In <a href="#fig-places" class="quarto-xref">Figure 1</a> one question at a time counts three times as much as each other
one.

{{% lectures/walkthrough id="2" %}}
When does hidden pressure come ahead of the missed children?
<!--slot-->

1.  Set their points side by side, in the order many, unfair, bad, act.

    never told 3, 2, 3, 2

    vaccines 1, 3, 3, 3

2.  Count "how many" three times. Never told comes first.

    never told 16, vaccines 12

3.  Count "how unfair" three times instead. Vaccines come first.

    never told 14, vaccines
    16

{{% lectures/result %}}

Hidden pressure is 2 points ahead on "how many" and 1 behind on both "how unfair"
and "can we act". It leads only if "how many" weighs more than the average of
those two.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

We can also try every weight from 0 to 3 on each question, leaving out all
zeros.

{{% lectures/keynumber %}}
135 of 255
<!--slot-->

sets of weights put the missed children first, alone or shared. Just as many,
135, do so for hidden high pressure.

{{% /lectures/keynumber %}}

Smoking is never first on its own, and diarrhoea never at all. The count is of
sets of weights and says nothing about which of them is right. Even adding is a
choice. Multiply the four scores instead, and hidden pressure wins outright,
36 to 27.

{{% lectures/takeaway %}}

On our four questions the missed children and hidden high pressure tie at
10 of 12 points. The weights decide which comes first, so the
page has to say that the order is a choice.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The formal version: formula, assumptions, reporting
<!--slot-->

The total of problem \(p\) is a **weighted sum** over the criteria <span class="lc-nowrap">\(c\),</span> with
weight \(w_c\) and score <span class="lc-nowrap">\(s_{pc}\):</span>

$$T_p = \sum_c w_c \, s_{pc}$$

This is a plain form of what is called multi-criteria decision analysis. It
assumes that the step from 1 to 2 points is worth as much as the step from 2 to
3, that a weakness on one question can be bought back by strength on another,
and that no two questions count the same thing twice. The cut-offs between
points are ours and arbitrary. It measures no health gained and no money.

Our judged scores are the soft part. Let each of the ten be one point lower,
unchanged or one higher, in every combination that stays within 1 to 3, with
equal weights. Hidden pressure is then first, alone or shared, in
74 in 100 of them, the missed children in
45, diarrhoea, which no weights put first, in
18, smoking in 9 and pressure still
high in 9.

Scoring "how many" in proportion to the count leaves vaccines at
9.20 and hidden pressure at
9.06: still level for any practical purpose. Splitting
by distance from the health centre in place of wealth gives each problem the
same "unfair" points.

**To report it:** "Five problems were scored from 1 to 3 on number affected,
gap between the poorest and richest fifth of households, severity and
feasibility, the first two by stated cut-offs from district data and the last
two by the authors' judgement. In the unweighted sum, undiagnosed hypertension
and missed vaccination tied (10 of 12 points); the order
depended on the weights." Name who gave the judged scores and the weights.

{{% lectures/code %}}

``` r
# every judged score: one lower, the same or one higher
judged <- c(harm, act)
moved <- as.matrix(expand.grid(lapply(judged,
  function(x) unique(pmin(3, pmax(1, x + -1:1))))))
top_moved <- apply(moved, 1, function(m) {
  t2 <- many + unfair + m[1:5] + m[6:10]
  t2 == max(t2)
})
held <- rowMeans(top_moved)
round(100 * held)
```

    never still smoke  vacc  diar 
       74     9     9    45    18 

``` r
# "how many" in proportion to the count, not in three steps
smooth <- 3 * n / max(n) + unfair + harm + act
round(smooth, 2)
```

    never still smoke  vacc  diar 
     9.06  7.48  8.00  9.20  6.75 

``` r
# unfairness by distance: 7 km or more against under 3 km
far <- cut(villages$distance, c(0, 3, 7, Inf), right = FALSE)
apart <- function(x, village) {
  m <- tapply(x, far[village], mean)
  100 * (m[[3]] - m[[1]])
}
gap_far <- c(never = apart(high$never, high$village),
  still = apart(told$raised, told$village),
  smoke = apart(district$smoker, district$village),
  vacc = apart(children$vaccinated == 0, children$village))
round(gap_far)
```

    never still smoke  vacc 
       13    -6     3    36 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# one column for each way of weighting: many, unfair, harm, act
ways <- cbind(equal = c(1, 1, 1, 1), many = c(3, 1, 1, 1),
  unfair = c(1, 3, 1, 1), harm = c(1, 1, 3, 1),
  act = c(1, 1, 1, 3))
totals <- score %*% ways
places <- apply(-totals, 2, rank, ties.method = "min")
totals
```

          equal many unfair harm act
    never    10   16     14   16  14
    still     9   13     11   15  15
    smoke     8   14     10   14  10
    vacc     10   12     16   16  16
    diar      8   12     12   12  12

``` r
places
```

          equal many unfair harm act
    never     1    1      2    1   3
    still     3    3      4    3   2
    smoke     4    2      5    4   5
    vacc      1    4      1    1   1
    diar      4    4      3    5   4

``` r
library(ggplot2)
way <- c("all\nsame", "many\n\u00d73", "unfair\n\u00d73",
         "bad\n\u00d73", "act\n\u00d73")
short <- c("Never told", "Still high", "Smoking", "Vaccines",
           "Diarrhoea")
grid <- data.frame(
  problem = factor(rep(short, 5), rev(short)),
  way = factor(rep(way, each = 5), way),
  place = as.vector(places))
grid$first <- grid$place == 1
ggplot(grid, aes(way, problem)) +
  geom_tile(aes(fill = first), width = 0.92, height = 0.9) +
  geom_text(aes(label = place, colour = first)) +
  scale_fill_manual(values = c("#e4e6e8", "#0f7981"),
                    guide = "none") +
  scale_colour_manual(values = c("#161c26", "white"),
                      guide = "none") +
  scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank())
```

``` r
every <- as.matrix(expand.grid(0:3, 0:3, 0:3, 0:3))
every <- every[rowSums(every) > 0, ]
top <- apply(score %*% t(every), 2, function(x) x == max(x))
first <- rowSums(top)
alone <- rowSums(top[, colSums(top) == 1])
nrow(every)
```

    [1] 255

``` r
first
```

    never still smoke  vacc  diar 
      135    43    15   135     0 

``` r
alone
```

    never still smoke  vacc  diar 
       84    12     0    96     0 

``` r
times <- apply(score, 1, prod) # multiply instead of adding
times
```

    never still smoke  vacc  diar 
       36    18     9    27    16 

{{% lectures/then %}}
The formal version: formula, assumptions, reporting
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ask the villages why

The table counts the children who were missed and is silent on why. It could be
the walk, a lost day of work or worry about side effects, and each calls for a
different answer.

How much unfairness should count against numbers is a question of what people
value. So before the page is final, sit down with the kader (village health
volunteers) and with parents, including those who seldom come to meetings.

Principles for research with communities ask for people to take part all the way
through, which is more than hearing the result at the end.[^2] On whether it
helps, a review pooled 131 controlled studies of programmes that involved disadvantaged communities, in
mostly rich countries, 113 of them in the United States. On average they did
better than their comparisons on behaviour and health.[^3] The comparisons mostly
differed in more than the involvement, so it cannot say what did the work.

## The page

> **For the district meeting. All figures are simulated.**
>
> **First, the missed children.** 486 children of 1 to 4 lack
> some basic vaccine. That is 56 in 100 in the poorest fifth of
> households, against 17 in the richest. Find them and
> ask why.
>
> **With them, pressure still high.** Follow up the 1,138 adults
> told of it and still high. Try
> [nurse-led care](/lectures/community-epidemiology/generalizability/) in a few centres, to
> see if it can be done.
>
> **As fast as care allows, hidden pressure.** 4,918 adults read
> high and were never told. One reading is not a diagnosis, so check again.
>
> **Keep the Monday report** of diarrhoea.
>
> **Decide together on smoking.** 7,174 adults smoke, mostly men.
> We have not studied what would reduce it, so find out.
>
> **The order is our choice.** On our scores, hidden pressure ties with the
> missed children.
>
> **Not known** are heart disease, causes of death, costs, and whether these
> steps work here.
>
> **In a year,** count again with the same definitions, average and gap side by
> side.

<figure id="fig-page">
<img src="figures/fig-page-1.svg" alt="Dot chart of the poorest against the richest fifth, in percent. Never told 82 against 63. Still high 60 against 64. Smoking 39 against 32. Missed vaccines 56 against 17, by far the widest gap." loading="lazy">
<figcaption>Figure 2: Poorest and richest fifth of households, each share of its own group (simulated district). Diarrhoea is not recorded by wealth.</figcaption>
</figure>

The children come first because their gap is by far the widest in <a href="#fig-page" class="quarto-xref">Figure 2</a>, the
step is known and the job has an end, with on average
61 children for each health centre. A count of healthy
years saved might well put pressure first. We have not made one.

The doctor argues for taking those already found ahead of those not yet found,
although they score less. "Finding more people helps little while the ones we
know about are still high."
The doctor also wants to know who will sit beside
each new patient, which is why the search goes no faster than the care. The
adult of 42 whose cuff read
[170 over 96](/lectures/community-epidemiology/measurement/) is one of the
4,918.

A real office would not have such full counts. It would have a
[survey](/lectures/community-epidemiology/survey/), with a range around each figure, and
registers with gaps.

{{% lectures/code %}}

``` r
label <- c("Never told", "Still high", "Smoking", "Vaccines")
who <- c("Poorest fifth", "Richest fifth")
dots <- data.frame(
  problem = factor(rep(label, 2), rev(label)),
  fifth = factor(rep(who, each = 4), who),
  share = 100 * c(fifths[, "1"], fifths[, "5"]))
dots$side <- ifelse(dots$fifth == who[1], -0.9, 1.9)
ggplot(dots, aes(share, problem)) +
  geom_line(aes(group = problem), colour = "grey70",
            linewidth = 1.2) +
  geom_point(aes(colour = fifth, shape = fifth), size = 4) +
  geom_text(aes(label = round(share), colour = fifth,
                vjust = side), show.legend = FALSE) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_x_continuous(limits = c(0, 90)) +
  labs(x = "Share with the problem (%)", y = NULL,
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## A table can give a family away

A village table looks harmless, since it holds no names. But villages are small.
Ours have from 5 to
30 children of this age. Tell a meeting
that 4 of 5 in one village are unvaccinated, and a neighbour can guess who.

{{% lectures/keynumber %}}
43 of 96
<!--slot-->

villages have from 1 to 4 children without all their vaccines.

{{% /lectures/keynumber %}}

So our page prints no count from 1 to 4, a rule we chose ourselves. It goes no
finer than the district. Counts by health centre would pass our rule too, since
the lowest there is 26. And hiding one number is not
always enough.

{{% lectures/walkthrough id="3" %}}
Can a hidden count be found again? (invented numbers)
<!--slot-->

1.  A health centre reports 30 missed children in four villages, one of them
    hidden.

    12, 9, 7, "fewer than 5"

2.  Add the numbers shown.

    12 + 9 + 7 = 28

3.  Take that from the total.

    30 − 28 = 2

4.  Now hide the 7 as well. The two hidden counts together make 9.

    1 + 8, 2 + 7, 3 + 6 or 4 + 5

{{% lectures/result %}}

Hiding one count is useless beside its total. Hide a second one, or leave out the
total.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Somebody will need names to visit. That list stays off the page. It goes only to
those who visit, and is kept safe. The World Health Organization has
published ethical guidelines for public health surveillance.[^4]

{{% lectures/deeper %}}
Small counts, more carefully
<!--slot-->

There are several ways to give somebody away.

- A **small count** can point to a person.
- A group where **all or none** have something tells it about each member. We
  have 1 village where every child lacks a vaccine.
- **Subtraction** across a total, or between two tables with overlapping areas
  or years, can bring back a hidden number.
- A **map** with fine detail can point to a house.

The remedies are to merge villages or years, to leave out cells and then check
every total that could restore them, or to show rounded shares without counts.
Each loses information. Organisations set different thresholds, so ask which
applies before publishing.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
none <- tabulate(children$village[children$vaccinated == 0], 96)
few <- sum(none >= 1 & none <= 4)
every_child <- sum(none == tabulate(children$village, 96))
by_centre <- tapply(children$vaccinated == 0,
  villages$centre[children$village], sum)
c(few = few, every_child = every_child)
```

            few every_child 
             43           1 

``` r
by_centre
```

     1  2  3  4  5  6  7  8 
    59 44 26 74 56 77 79 71 

{{% /lectures/code %}}

## The work that returns

{{% lectures/table %}}
<div class="table-scroll">

| How often | Typical work |
|:------------------|:----------------------------------------------------|
| Every week | Collect the reports, chase the blanks, check alarms |
| Every month | See who missed a vaccine or a visit; count drugs |
| Every year | New population figures; redo this page; report back to villages |
| Every few years | Survey the district again |

</div>
<!--slot-->
Typical work of a district health office, not a rule of any country.
{{% /lectures/table %}}

Keep the definitions fixed from year to year. A number that gets better
[does not by itself show](/lectures/community-epidemiology/evaluation/) that the
plan did it.

{{% lectures/deeper %}}
Writing it down, and what we left out
<!--slot-->

If the page grows into a report, checklists say what to include. STROBE is for
observational studies, RECORD for those using routine records, and GATHER for
estimates of a population's health.

<div class="table-scroll">

| Checklist | For                                              | Items |
|:----------|:-------------------------------------------------|------:|
| STROBE    | Cohort, case-control and cross-sectional studies |    22 |
| RECORD    | Added to STROBE for routinely collected data     |    13 |
| GATHER    | Estimates of health in populations               |    18 |

</div>

They ask what was done, to whom, from which data and with what limits. GATHER
also asks for the uncertainty of each estimate.[^5] STROBE's authors stress that
it is a guide to reporting, not a score of quality.[^6] RECORD extends it.[^7]

The course left out laboratory methods, genomic epidemiology (tracing spread
through germs' genes), models of epidemics, spatial regression (statistics on
maps) and qualitative methods (the careful study of what people say). Nor do we
know what people here die of. Interviews with families can help to find out, as a
study in one part of Indonesia did.[^8]

{{% /lectures/deeper %}}

## The folder again

The page is mostly about people who did not
[arrive](/lectures/community-epidemiology/population/). The folder's
303 patients all did, and 46 in 100 of them have heart
disease. They were examined at the Cleveland Clinic in the 1980s, and in our
story they are the clinic's. Of heart disease in the district we still have no
figure.

Our answer to the meeting is to find the missed children first, to follow up
those who know their pressure is high, and to look for the rest no faster than
the district can care for them. Hidden pressure ties with the children at
10 points, so that order is a choice, and the page says so.

The health officer takes the page. The folder is still on the doctor's desk. On
Monday eight numbers will arrive, one of them perhaps missing, and somebody will
pick up the phone.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
patients <- nrow(heart)
disease <- mean(heart$target == 0) # the label is reversed
c(patients = patients, disease = disease)
```

       patients     disease 
    303.0000000   0.4554455 

{{% /lectures/code %}}

[^1]: Atwal, S., Schmider, J., Buchberger, B., and others (2023).
    Prioritisation processes for programme implementation and evaluation in
    public health: a scoping review. *Frontiers in Public Health*, 11, 1106163.
    <https://doi.org/10.3389/fpubh.2023.1106163>

[^2]: Israel, B. A., Schulz, A. J., Parker, E. A., & Becker, A. B. (1998).
    Review of community-based research: assessing partnership approaches to
    improve public health. *Annual Review of Public Health*, 19, 173-202.
    <https://doi.org/10.1146/annurev.publhealth.19.1.173>

[^3]: O'Mara-Eves, A., Brunton, G., Oliver, S., and others (2015). The
    effectiveness of community engagement in public health interventions for
    disadvantaged groups: a meta-analysis. *BMC Public Health*, 15, 129.
    <https://doi.org/10.1186/s12889-015-1352-y>

[^4]: Fairchild, A. L., Haghdoost, A. A., Bayer, R., and others (2017).
    Ethics of public health surveillance: new guidelines. *The Lancet Public
    Health*, 2(8), e348-e349.
    <https://doi.org/10.1016/s2468-2667(17)30136-6>

[^5]: Stevens, G. A., Alkema, L., Black, R. E., and others (2016).
    Guidelines for accurate and transparent health estimates reporting: the
    GATHER statement. *PLOS Medicine*, 13(6), e1002056.
    <https://doi.org/10.1371/journal.pmed.1002056>

[^6]: von Elm, E., Altman, D. G., Egger, M., and others (2007). The
    Strengthening the Reporting of Observational Studies in Epidemiology
    (STROBE) statement. *PLoS Medicine*, 4(10), e296.
    <https://doi.org/10.1371/journal.pmed.0040296>

[^7]: Benchimol, E. I., Smeeth, L., Guttmann, A., and others (2015). The
    REporting of studies Conducted using Observational Routinely-collected
    health Data (RECORD) statement. *PLOS Medicine*, 12(10), e1001885.
    <https://doi.org/10.1371/journal.pmed.1001885>

[^8]: Wahab, A., Choiriyyah, I., & Wilopo, S. A. (2017). Determining the
    cause of death: mortality surveillance using verbal autopsy in Indonesia.
    *The American Journal of Tropical Medicine and Hygiene*, 97(5), 1461-1468.
    <https://doi.org/10.4269/ajtmh.16-0815>
