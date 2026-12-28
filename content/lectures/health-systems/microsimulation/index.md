---
title: Twenty Thousand Lives, One at a Time
description: >-
  Two policies can avoid the same number of deaths and help quite different
  people. We build a microsimulation of a simulated district, one person and one
  year at a time, and ask what an average cannot say: who gains?
date: 2024-11-23T00:00:00.000Z
weight: 160
tags:
  - health-policy
  - r
math: true
aliases:
  - /lectures/health-system/microsimulation/
  - /lectures/health-system/microsimulation/slide/
params:
  kind: lecture
---


The adviser comes back from upstairs with an order. "One number for each option,"
says the adviser. "Deaths avoided. They will not read two."

"Whose deaths?" asks the health officer.

"Deaths."

"Somebody poor in a far village? Or somebody across the road from the health
centre, who was doing well anyway?"

Since
[the ministry's call](/lectures/health-systems/whole/) offered US\$ 60,000 a year
against high blood pressure, the options have been **carry on as now**,
**free tablets**, **nurses and volunteers who visit** people at home and
**less salt in food**. We cannot wait twenty years to see, or try all four on one
district, so we make the people.

Our district of 96 villages, 8 health centres and 20,399 adults does not exist.
The adults are **simulated**, made by computer, and the prices and budget are
invented. The death rates are real, and so are some effects.

## One line for each person

We have no file that follows these people for twenty years. The years have not
happened.

{{% lectures/table %}}
<div class="table-scroll">

| Person | Age | Pressure | Household |
|-------:|----:|---------:|:----------|
|      1 |  51 |      165 | fourth    |
|      2 |  67 |      168 | middle    |
|      3 |  55 |      142 | poorest   |
|      4 |  56 |      137 | second    |

</div>
<!--slot-->
Four of the simulated adults. Pressure is the upper number, in mm Hg.
{{% /lectures/table %}}

A set of made-up people like this is a **synthetic population**. For each of the
20,399 we also know the village, and whether they have been told their
pressure is high and take treatment. As in
[The Leaking Pipe](/lectures/health-systems/coverage/),
6,699 have high blood pressure.

{{% lectures/code %}}

``` r
people <- read.csv("../../data/district.csv")  # simulated adults
people$high <- with(people,        # high blood pressure
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
rates <- read.csv("../../data/lifetable.csv")  # real death rates
rates <- subset(rates, sex == "both")
n <- nrow(people)
```

``` r
some <- c(2, 1070, 9144, 18352)   # four of the adults
people[some, c("age", "sbp", "wealth", "high")]
```

          age sbp wealth high
    2      51 165      4 TRUE
    1070   67 168      3 TRUE
    9144   55 142      1 TRUE
    18352  56 137      2 TRUE

{{% /lectures/code %}}

## One life, one year at a time

Each person needs a risk of dying. We start from the death rate at their age in
Indonesia in 2019,[^1] and move it up or down by how their pressure compares
with others of that age. In trials of treatment, 10 mm Hg less went with 13%
fewer deaths.[^2]

"So a risk of 34 in 1,000," says the director, "leaves this person 3 per cent
dead."

Nobody is. At the end of a year a person is alive or not. The computer settles
it like a raffle, by drawing a number between 0 and 1,000. Below the risk, the
person dies that year. Above it, the person goes on to the next year.

{{% lectures/walkthrough id="1" %}}
Does this person live to see year six?
<!--slot-->

1.  The second person in the table is 67, with a pressure of
    168, high for that age. Take the usual rate and multiply.

    24.2 × 1.42 =
    34.4 in 1,000

2.  As a chance for one year that comes to 33.8, a shade smaller.

    In year 1 the draw was 462, far above. Alive.

3.  Draw three more times. At 70 the chance rises to 53.

    Drew 458, 985, 921, so alive

4.  The fifth draw is low.

    Drew 51.2, below 52.7, so dies

5.  Now visit the same person at home. A trial found pressure 5.2 mm Hg lower,
    which shrinks the chance a little.

    Drew 51.2, above 49.1, so alive

{{% lectures/result %}}

With the same numbers drawn, this person dies in year 5 without visits, and with
visits is still alive after year 20.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{chance} = 1 - e^{-\,\text{usual rate} \times \text{times}}$$

"Times" is what the pressure multiplies the usual rate by.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
who <- 1070                        # one of the simulated adults
set.seed(1)
luck <- matrix(runif(n * 20), n)   # a number a person a year
nudge <- exp(-per_mm * 5.2)        # visits: 5.2 mm Hg lower
age <- people$age[who] + 0:4
one <- data.frame(year = 1:5, age,
  lot = 1000 * luck[who, 1:5],
  now = 1000 * chance(age, times[who]),
  visits = 1000 * chance(age, times[who] * nudge))
round(one, 1)
```

      year age   lot  now visits
    1    1  67 462.4 33.8   31.5
    2    2  68 457.8 33.8   31.5
    3    3  69 985.1 33.8   31.5
    4    4  70 920.9 52.7   49.1
    5    5  71  51.2 52.7   49.1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Do not read that as a forecast. One draw happened to fall in a narrow gap, and
one made-up life says nothing by itself, so we count over many.

{{% lectures/code %}}

``` r
per_mm <- -log(0.87) / 10  # 13% fewer deaths, 10 mm Hg less
band <- findInterval(people$age, seq(20, 80, 10)) # age group
times <- exp(per_mm * (people$sbp - ave(people$sbp, band)))
times <- times / ave(times, band)   # 1 on average in a group
usual <- function(age) rates$m[findInterval(age, rates$age)]
chance <- function(age, times) 1 - exp(-usual(age) * times)
```

{{% lectures/then %}}
Does this person live to see year six?
{{% /lectures/then %}}

``` r
live <- function(drop = 0, seed = 1) {
  set.seed(seed)
  luck <- matrix(runif(n * 20), n)
  risk <- times * exp(-per_mm * drop)
  died <- rep(NA_integer_, n)   # NA: alive after 20 years
  for (t in 1:20) {
    dies <- is.na(died) &
      luck[, t] < chance(people$age + t - 1, risk)
    died[dies] <- t
  }
  died
}
now <- live()                   # carry on as now
sum(!is.na(now))
```

    [1] 4785

``` r
villages <- read.csv("../../data/villages.csv")
wealth <- tapply(people$wealth, people$village, mean)
line <- order(wealth)          # poorest village first
set.seed(1301)
reached <- people$high & runif(n) < 0.8    # 8 in 10
bill <- cumsum(tabulate(people$village[reached], 96)[line]) * 14
seen <- reached & people$village %in% line[bill <= 60000]
drop <- ifelse(seen, 5.2, 0)   # mm Hg lower
c(visited = sum(seen), cost = 14 * sum(seen))
```

    visited    cost 
       4211   58954 

``` r
with_visits <- live(drop)      # the same numbers drawn
c(sum(!is.na(now)), sum(!is.na(with_visits)))
```

    [1] 4785 4724

``` r
source("../files/policy.R", chdir = TRUE) # the whole, as kept
stopifnot(                  # our steps give the same
  identical(drop, reach_of("visits")$drop),
  identical(now, follow(0, seed = 1)),
  identical(with_visits, follow(drop, seed = 1)))
```

{{% /lectures/code %}}

## Everybody, twice

Now the same for all 20,399, in two worlds. In one we carry on. In the other
there is a policy, which to this model only means that some people's pressure goes
down. Visits go to the poorest villages first, at US\$ 14 a
person until US\$ 60,000 a year runs out, and reach 8 in 10 adults with high blood pressure there:
4,211 people.

In this one run, after 20 years 4,785 have died in the first world and
4,724 in the second. The difference,
61, is the **deaths avoided**.

Following made-up people one by one, year by year, with chance, under each
policy, is called **microsimulation**. <a href="#fig-lives" class="quarto-xref">Figure 1</a> shows six who were visited.
Person A is the one from the raffle.

<figure id="fig-lives">
<img src="figures/fig-lives-1.svg" alt="Six people, two lines each: as now and with visits, over 20 years. Person A dies in year 5 as now and lives with visits. Person B dies in year 3 as now and in year 10 with visits. C and D die in the same year either way. E and F live either way." loading="lazy">
<figcaption>Figure 1: Six visited people, simulated and picked to show what can happen, each followed twice. A cross is a death, a dot alive at year 20.</figcaption>
</figure>

Person A counts as a death avoided, which means a death put off beyond the twenty
years. Person B dies all the same, in year 10 instead of year 3. No death
is avoided, but seven years are gained. So we also count **years of life**, those
lived within the twenty.

{{% lectures/code %}}

``` r
library(ggplot2)
six <- c(1070, 4040, 89, 114, 6, 32)

who6 <- sprintf("%s: age %d,\n%d mm Hg", LETTERS[1:6],
                people$age[six], people$sbp[six])
two <- c("As now", "With visits")
lives <- data.frame(
  who = rep(6:1, 2),
  world = factor(rep(two, each = 6), two),
  died = c(now[six], with_visits[six]))
lives$end <- ifelse(is.na(lives$died), 20, lives$died)
lives$mark <- ifelse(is.na(lives$died), "alive", "dies")
lives$at <- lives$who + ifelse(lives$world == "As now", .17, -.17)
ggplot(lives, aes(y = at, colour = world)) +
  geom_segment(aes(x = 0, xend = end, yend = at,
                   linetype = world), linewidth = 1) +
  geom_point(aes(x = end, shape = mark), size = 3, stroke = 1.3) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981"), name = NULL) +
  scale_linetype_manual(values = c("22", "solid"), name = NULL) +
  scale_shape_manual(values = c(alive = 16, dies = 4),
                     guide = "none") +
  scale_y_continuous(breaks = 6:1, labels = who6) +
  labs(x = "Years from today", y = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## The same luck

"You gave both worlds the same numbers," says the statistician. "Why?"

So that only the policy differs. With new numbers in the second world, even two
worlds with no policy would differ. Sharing also means that here a policy can
delay a death and never bring one forward.

One run is one set of draws, so we make 40 (<a href="#fig-runs" class="quarto-xref">Figure 2</a>), and then we stop
sharing.

<figure id="fig-runs">
<img src="figures/fig-runs-1.svg" alt="Dots for 40 runs. With the same numbers, tablets avoid 1 to 10 deaths, salt 29 to 54, visits 36 to 74. With new numbers all three spread from far below zero to far above, visits from -137 to 237." loading="lazy">
<figcaption>Figure 2: Each dot is one of 40 runs, simulated. Above, both worlds draw the same numbers. Below, the policy world draws new ones, and the policy drowns in luck.</figcaption>
</figure>

With shared numbers, visits avoid between 36 and
74 deaths, on average 59, give or
take 9. Without, the "difference" runs from
-137 to 237, about
9 times as wide a scatter, and in
9 runs of 40 the visits seem to kill people. The trick is
called **common random numbers**, and a tutorial for building such models in R
recommends it.[^3]

{{% lectures/code %}}

``` r
nearest <- modifyList(settings, list(first = "nearest"))
plans <- list(tablets = reach_of("tablets"),
  visits = reach_of("visits"), salt = reach_of("salt"),
  near = reach_of("visits", nearest))
dead <- function(died) sum(!is.na(died))
runs <- do.call(rbind, lapply(1:40, function(seed) {
  now <- follow(0, seed = seed)        # once for all plans
  do.call(rbind, lapply(names(plans), function(k) {
    new <- follow(plans[[k]]$drop, seed = seed)
    other <- follow(plans[[k]]$drop, seed = seed + 1000)
    gain <- years_lived(new) - years_lived(now)
    data.frame(seed, plan = k, base = dead(now),
      early = sum(now == 1, na.rm = TRUE),
      deaths = dead(now) - dead(new),
      fresh = dead(now) - dead(other),   # new numbers
      years = sum(gain), t(tapply(gain, people$wealth, sum)))
  }))
}))
stopifnot(runs$deaths[2] == try_option("visits", seed = 1)$deaths)
```

``` r
mean_of <- function(x) tapply(x, factor(runs$plan, names(plans)), mean)
deaths <- mean_of(runs$deaths)
years <- mean_of(runs$years)
low <- tapply(runs$deaths, runs$plan, min)
high <- tapply(runs$deaths, runs$plan, max)
v <- runs[runs$plan == "visits", ]
round(cbind(deaths, years,
            spread = tapply(runs$deaths, runs$plan, sd)[names(plans)]), 1)
```

            deaths years spread
    tablets    4.3  59.1    2.1
    visits    58.7 719.9    8.9
    salt      38.0 394.2    6.0
    near      58.9 730.5    8.0

``` r
c(same = sd(v$deaths), new = sd(v$fresh))
```

         same       new 
     8.901743 82.654610 

``` r
range(v$fresh); sum(v$fresh < 0)
```

    [1] -137  237

    [1] 9

``` r
three <- c(tablets = "Free tablets", visits = "Visits",
           salt = "Less salt")
luck_of <- c("Same numbers in both worlds",
             "New numbers in the policy world")
d <- subset(runs, plan != "near")
dots <- data.frame(
  plan = factor(three[d$plan], rev(three)),
  luck = factor(rep(luck_of, each = nrow(d)), luck_of),
  deaths = c(d$deaths, d$fresh))
ggplot(dots, aes(deaths, plan)) +
  geom_vline(xintercept = 0, colour = "#484d54") +
  geom_point(alpha = 0.45, size = 2.2, position =
    position_jitter(width = 0, height = 0.22, seed = 1)) +
  facet_wrap(~luck, ncol = 1) +
  labs(x = "Deaths avoided in 20 years", y = NULL)
```

{{% /lectures/code %}}

## Today, and twenty years later

The director has a shorter method. "Count who gets it. Done by lunch."

Who would get each option today, with no time passing, is a **static**
microsimulation, and worth doing. A model of the taxes
and benefits of the European Union works so, and nobody in it ages.[^4] A **dynamic** one lets time run, and asks what
becomes of the people.

{{% lectures/table %}}
<div class="table-scroll">

| Option       | Get it today | Deaths avoided | Years of life |
|:-------------|-------------:|---------------:|--------------:|
| Free tablets |          179 |              4 |            59 |
| Visits       |        4,211 |             59 |           720 |
| Less salt    |       20,399 |             38 |           394 |

</div>
<!--slot-->
Today, and after 20 years (means of 40 runs). Carry on as now gains nothing. Simulated people.
{{% /lectures/table %}}

In [Weigh It in the Open](/lectures/health-systems/tradeoffs/) we multiplied
people by millimetres, and visits and salt looked alike with
21,897 and 19,719. Over twenty years,
visits avoid half as many deaths again. Their millimetres go to people with high
pressure, many of them older, and a millimetre saves more lives where death is
nearer.

Nor do they cost the same. A year of visits costs US\$ 58,954,
tablets 38,352 and salt 20,399. The visits
also come out best with a bill missing.
3,170 of those visited were never
told their pressure was high. To find them somebody measures in every house, and
**the sum charges nothing for finding them**.

The dots in <a href="#fig-runs" class="quarto-xref">Figure 2</a> are not all our doubt. They
are the chance inside the model. Even if every rule were exactly right, luck would
still choose which dot twenty real years turned out to be. The trial behind
visits found 5.2 mm Hg, with plausible values from 3.2 to 7.1 (a 95% confidence
interval).[^5] At those ends our 40 runs average 36 and 81 deaths avoided, and no
number of runs narrows that.

{{% lectures/code %}}

``` r
low_high <- sapply(c(3.2, 7.1), function(mm) {
  r <- reach_of("visits", modifyList(settings, list(visit = mm)))
  mean(sapply(1:40, function(seed)
    v$base[seed] - dead(follow(r$drop, seed = seed))))
})
round(low_high)
```

    [1] 36 81

{{% /lectures/code %}}

## The average cannot see this

"You have not answered me," says the health officer. "Whose?"

Each year gained belongs to somebody, and we know their household. So we add up
the years by fifth of wealth.

<figure id="fig-fifths">
<img src="figures/fig-fifths-1.svg" alt="Three panels of bars, poorest to richest fifth. Free tablets: 14, 12, 18, 26, 31 per cent. Visits: 25, 25, 20, 19, 11 per cent. Less salt: 22, 19, 17, 21, 20 per cent." loading="lazy">
<figcaption>Figure 3: Share of the years gained by each fifth of households. The dashed line is an even share. All 40 runs, simulated.</figcaption>
</figure>

Free tablets lean to the better off, since the poorest fifth gets
14 of 100 years, the richest
31. Tablets reach only those already told, and the
poor are told less. Visits start in the poorest villages and give the
poorest 25. Salt is close to even.

Now the director has an idea. "Start the visits with the nearest villages. It is
only an order in a list."

With the near villages first 59 deaths are avoided, and
with the poorest first 59. On the adviser's one number
there is nothing to choose.

<figure id="fig-near">
<img src="figures/fig-near-1.svg" alt="Two panels of bars by fifth of wealth. Poorest villages first: 181, 177, 146, 136, 80 years, from poorest to richest fifth. Nearest villages first: 108, 139, 140, 173, 172 years." loading="lazy">
<figcaption>Figure 4: Visits in two orders: about as many years, given to different people. Years per run, mean of 40, simulated.</figcaption>
</figure>
{{% lectures/walkthrough id="2" %}}
What share do the poorest get, in each order?
<!--slot-->

1.  Poorest villages first. Divide the poorest fifth's years by all years.

    181 of 720, which is
    25 in 100

2.  Nearest villages first.

    108 of 731, which is
    15 in 100

{{% lectures/result %}}

About the same deaths and years. The poorest fifth's part falls from
25 to 15 in 100.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The total of deaths shows nothing of who moved. Here the households near a health
centre are the better off. Our sum charges the same for a visit near or far; in life, near
might be cheaper.

{{% lectures/keynumber %}}
15%
<!--slot-->

of the years gained go to the poorest fifth if the nearest villages are visited
first. Poorest first, it is 25%.

{{% /lectures/keynumber %}}
{{% lectures/code %}}

``` r
q <- c("X1", "X2", "X3", "X4", "X5")
by_fifth <- rowsum(as.matrix(runs[q]), runs$plan)[names(plans), ]
share <- by_fifth / rowSums(by_fifth)
round(100 * share)
```

            X1 X2 X3 X4 X5
    tablets 14 12 18 26 31
    visits  25 25 20 19 11
    salt    22 19 17 21 20
    near    15 19 19 24 23

``` r
fifths <- c("Poorest", "Second", "Middle", "Fourth", "Richest")
title <- sprintf("%s: %s years a run", three,
                 sapply(years[names(three)], num))
bars <- data.frame(
  plan = factor(rep(title, each = 5), title),
  fifth = factor(rep(fifths, 3), rev(fifths)),
  share = 100 * as.vector(t(share[names(three), ])))
ggplot(bars, aes(share, fifth)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 20, linetype = "22") +
  geom_text(aes(x = 37, label = round(share)), hjust = 1) +
  facet_wrap(~plan, ncol = 1) +
  scale_x_continuous(limits = c(0, 37),
                     breaks = c(0, 10, 20, 30)) +
  labs(x = "Of 100 years gained", y = NULL)
```

``` r
order_of <- c("Poorest villages first", "Nearest villages first")
both <- data.frame(
  order = factor(rep(order_of, each = 5), order_of),
  fifth = factor(rep(fifths, 2), rev(fifths)),
  years = c(by_fifth["visits", ], by_fifth["near", ]) / 40)
ggplot(both, aes(years, fifth, fill = order)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = round(years)), hjust = -0.25) +
  facet_wrap(~order, ncol = 1) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 215)) +
  labs(x = "Years of life gained", y = NULL)
```

{{% /lectures/code %}}

## One average person

The adviser tries once more. "Why twenty thousand? Take one average person and
multiply."

That is how a small [cohort model](/lectures/health-economics/model/) works. It
follows the shares of a group of identical people, with no draws.

{{% lectures/walkthrough id="3" %}}
What would one average person tell the adviser?
<!--slot-->

1.  The average adult here is 42. At that age, with
    the usual pressure, the chance of dying within 20 years is

    139 in 1,000

2.  Times 20,399 adults.

    2,842 deaths with no policy

3.  Visits lower 4,211 people by 5.2 mm Hg. An
    average person gets their share of that.

    4,211 × 5.2 / 20,399 =
    1.07 mm Hg

4.  Work out the chance again, and subtract.

    39 deaths avoided

{{% lectures/result %}}

One average person says 39 deaths avoided by visits.
The people one by one say 59.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Before asking which is wrong, we check the machine. Make 20,399 copies of that one
person and run the microsimulation. With everybody alike, the two must agree.

They do, with 2,851 deaths against
2,842, and 41 avoided against
39, apart only by luck.

So the gap comes from people differing. With no policy the district loses
4,770 people on average over 40 runs, while the average person
predicts 2,842, because deaths crowd among the old and an
average age hides them. Visits also pick out people at higher risk. Salt touches
everybody, and there the average person comes closer, with
35 against 38.

{{% lectures/deeper %}}
The same answer without drawing numbers
<!--slot-->

A cohort model need not be so crude, since it can follow many groups.
Microsimulation earns its trouble when the kinds of people are too many to list,
or when what happened to somebody changes what happens next. A review of such
models in health finds doubt in chance, in the estimates that go in and in the
shape of the model itself.[^6] Outside health, dynamic models forecast
pensions.[^7]

Here everybody lives alone and nothing remembers its past. So we can go all the
way: one tiny cohort for each person, and add them up.

With no policy, 4,763 deaths are expected. Visits avoid
61, salt
39, tablets
4. The 40 runs gave
59, 38 and
4: forty runs are a sample too.

The poorest fifth's expected share of the years is
24 in 100 with visits,
20 with salt,
14 with tablets and
15 with the nearest villages first. So salt's
22 above was partly luck: read it as a fifth.

One trap on the way. Work out the poorest fifth's share in each run, average
those shares over 40 runs, and tablets show
17. The share of all
their years together is 14. A run of tablets gains so
few years that its share jumps wildly. Add up the years first, then divide.

{{% lectures/code %}}

``` r
expect <- function(drop) {
  risk <- times * exp(-per_mm * drop)
  alive <- 1
  years <- 0
  for (t in 1:20) {
    p <- chance(people$age + t - 1, risk)
    years <- years + alive * (1 - p / 2)
    alive <- alive * (1 - p)
  }
  list(dead = 1 - alive, years = years)
}
before <- expect(0)
exact <- sapply(plans, function(r) {
  after <- expect(r$drop)
  gain <- after$years - before$years
  c(deaths = sum(before$dead - after$dead),
    poorest = 100 * sum(gain[people$wealth == 1]) / sum(gain))
})
round(exact)
```

            tablets visits salt near
    deaths        4     61   39   60
    poorest      14     24   20   15

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
average <- function(drop = 0, age = 42) { # share dead by year 20
  p <- chance(age + 0:19, exp(-per_mm * drop))
  1 - prod(1 - p)
}
mm <- mean(plans$visits$drop)         # mm Hg, spread over all
salt_mm <- mean(plans$salt$drop)
cohort <- n * c(base = average(),
  visits = average() - average(mm),
  salt = average() - average(salt_mm))
round(cohort)
```

      base visits   salt 
      2842     39     35 

``` r
same <- people
same$age <- 42
same$sbp <- 130                     # everybody alike
alike <- sapply(1:40, function(seed) {
  a <- dead(follow(0, d = same, seed = seed))
  c(base = a, visits = a - dead(follow(mm, d = same, seed = seed)))
})
round(rowMeans(alike))
```

      base visits 
      2851     41 

{{% lectures/then %}}
The same answer without drawing numbers
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the twenty thousand cannot tell

The doctor wants the rules written down.

{{% lectures/table %}}
<div class="table-scroll">

| What goes in | How we know it |
|:-----------------------------------|:-----------------------------------|
| Death rates by age | Real: Indonesia, 2019 |
| 13% fewer deaths for 10 mm Hg | Trials of treatment |
| Visits: 5.2 mm Hg lower | One trial |
| Salt: 1 g less a day, about 1 mm Hg | Amount assumed; effect from trials[^8] |
| Reach, starting tablets, 9 mm Hg on tablets | Assumed |
| People, prices, budget | Simulated or invented |

</div>
<!--slot-->
The rules of our model.
{{% /lectures/table %}}

Then what is missing. Nobody is born, moves away or takes up tablets later.
Nobody's pressure rises, and nobody can catch anything from anybody, not even an
idea. The 13% from treatment is applied to everybody. The trial watched home visits for two years, with health workers and doctors
both trained for it; we let the effect last twenty.

Good practice needs such a page, open data and code, and checks. We had two. Everybody alike gives the cohort's answer. In year one, with no policy, the
runs average 178 deaths where the life table expects
180. Neither shows that the model is right about
the world. That is work for
[The Forecast and the Facts](/lectures/health-systems/trust/).

{{% lectures/takeaway %}}

Over 20 years in this simulated district, visits put off
59 deaths, salt 38 and free
tablets 4. Only the people one by one can say who
gains them.

{{% /lectures/takeaway %}}

## Two numbers and a line

The page for upstairs has two numbers for each option after all, the deaths put
off and the years of life, and a line on who gains them. Next to the figure for
visits it says that the price of finding people never told about their pressure
is not counted.

[^1]: World Health Organization. Global Health Observatory: life tables,
    Indonesia, 2019.
    <https://www.who.int/data/gho/data/themes/mortality-and-global-health-estimates>

[^2]: Ettehad D, Emdin CA, Kiran A and others. Blood pressure lowering for
    prevention of cardiovascular disease and death: a systematic review and
    meta-analysis. *Lancet*. 2016;387:957-967.
    <https://doi.org/10.1016/S0140-6736(15)01225-8>

[^3]: Krijkamp EM, Alarid-Escudero F, Enns EA, Jalal HJ, Hunink MGM,
    Pechlivanoglou P. Microsimulation modeling for health decision sciences
    using R: a tutorial. *Medical Decision Making*. 2018;38(3):400-422.
    <https://doi.org/10.1177/0272989X18754513>

[^4]: Sutherland H, Figari F. EUROMOD: the European Union tax-benefit
    microsimulation model. *International Journal of Microsimulation*.
    2013;6(1):4-26. <https://microsimulation.pub/articles/00075/>

[^5]: Jafar TH, Gandhi M, de Silva HA and others. A community-based
    intervention for managing hypertension in rural South Asia. *New England
    Journal of Medicine*. 2020;382:717-726.
    <https://doi.org/10.1056/NEJMoa1911965>

[^6]: Rutter CM, Zaslavsky AM, Feuer EJ. Dynamic microsimulation models for
    health outcomes: a review. *Medical Decision Making*. 2011;31(1):10-18.
    <https://doi.org/10.1177/0272989X10369005>

[^7]: Li J, O'Donoghue C. A survey of dynamic microsimulation models: uses,
    model structure and methodology. *International Journal of Microsimulation*.
    2013;6(2):3-55. <https://microsimulation.pub/articles/00082/>

[^8]: He FJ, Li J, MacGregor GA. Effect of longer term modest salt reduction on
    blood pressure: Cochrane systematic review and meta-analysis of randomised
    trials. *BMJ*. 2013;346:f1325. <https://doi.org/10.1136/bmj.f1325>
