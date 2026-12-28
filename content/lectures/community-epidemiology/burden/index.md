---
title: Small Risks, Many People
description: >-
  Many deaths come from people whose own risk is not high, because there are so
  many of them. How many deaths go with a cause, and how to count the years
  lost.
date: 2025-04-19T00:00:00.000Z
weight: 160
tags:
  - epidemiology
  - burden-of-disease
  - r
math: true
aliases:
  - /lectures/comm-epid/burden/
  - /lectures/comm-epid/burden/slide/
params:
  kind: lecture
---


The health officer has crossed out "not so bad", and now asks for more than a
line about smoking. "We trust the causes. But we cannot do everything. Where
would prevention save the most lives?"

The doctor does not hesitate. "Treat the worst hundred," meaning the hundred
with the highest blood pressure.

"And the other thousand deaths?" asks the health officer.

Our district, an invented one in Indonesia with simulated data, has no record of
who died. So we borrow again the 9,218 US adults of
[Twice the Risk of What?](/lectures/community-epidemiology/association/), aged 40 to 79,
examined from 2005 to 2010 and followed to the end of 2019. They can show us how
to count, not what will happen in our villages.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
```

{{% /lectures/code %}}

## The worst hundred hold few of the deaths

Within nine years of their examination, 1,221 of these people died.
Line everybody up by the upper of the two blood pressure numbers, in mm Hg
(millimetres of mercury), and take the hundred at the top. Several share a
reading, so we get 104 people, all at 185 or more.

The doctor is right about their danger: 38 of them died,
more than one in three. But that is 38 of
1,221 deaths. Had treatment saved every one of them, which no
treatment does, 1,183 would remain.

Now sort everybody into four groups by that reading.

<figure id="fig-bands">
<img src="figures/fig-bands-1.svg" alt="Two sets of bars for four groups of upper blood pressure: under 120, 120 to 139, 140 to 159, 160 and over. The share of each group that died rises: 10, 12, 17 and 26 in 100. The number of deaths is 371, 444, 258 and 148, fewest in the top group." loading="lazy">
<figcaption>Figure 1: US adults, nine years after one examination, by upper blood pressure in mm Hg. The danger to each person is highest at the top. Most deaths are not there.</figcaption>
</figure>

A person at 160 or more was in far more danger than a person under 120:
26 in 100 died, against 10. Yet the top group in
<a href="#fig-bands" class="quarto-xref">Figure 1</a> gave only 148 deaths. The group from 120 to 139 gave
444, because it holds 3,603 people.

{{% lectures/keynumber %}}
815
<!--slot-->

of the 1,221 deaths were among people whose upper reading was below
140, the usual line for a high one.

{{% /lectures/keynumber %}}

Some readings are low because of treatment. Still, a plan that stops at the very
top misses most of those who will die.

{{% lectures/code %}}

``` r
deaths <- sum(cohort$dead) # within 9 years
# the upper pressure of the hundredth highest person
line <- sort(cohort$sbp, decreasing = TRUE)[100]
top <- cohort$sbp >= line
c(people = sum(top), dead = sum(cohort$dead[top]), all = deaths)
```

    people   dead    all 
       104     38   1221 

``` r
groups <- c("Under 120", "120 to 139", "140 to 159",
            "160 and over")
cohort$band <- cut(cohort$sbp, c(0, 120, 140, 160, Inf),
                   labels = groups, right = FALSE)
size <- table(cohort$band)
died9 <- tapply(cohort$dead, cohort$band, sum)
risk <- died9 / size
rbind(people = size, dead = died9, per_100 = round(100 * risk, 1))
```

            Under 120 120 to 139 140 to 159 160 and over
    people     3540.0     3603.0       1516        559.0
    dead        371.0      444.0        258        148.0
    per_100      10.5       12.3         17         26.5

``` r
below <- sum(cohort$dead[cohort$sbp < 140])
```

``` r
library(ggplot2)
ask <- c("How many in 100 of the group died",
         "How many deaths the group gave")
both <- data.frame(
  band = factor(rep(groups, 2), rev(groups)),
  ask = factor(rep(ask, each = 4), ask),
  value = c(100 * as.vector(risk), as.vector(died9)))
both$label <- round(both$value)
ggplot(both, aes(value, band, fill = ask)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = label), hjust = -0.2) +
  facet_wrap(~ask, ncol = 1, scales = "free_x") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.18))) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981"),
                    guide = "none") +
  labs(x = NULL, y = NULL) +
  theme(axis.text.x = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## A little extra risk, many times over

A loose step on a busy staircase can trip more people than a deep hole on a path
that hardly anybody takes. Risk can be like that, as invented numbers show. Of
1,000 people, 900 have a slightly raised pressure that brings 2 extra deaths in
every 100 of them: 18 deaths. The other 100 have a very high pressure that
brings 10 extra deaths in 100: 10 deaths. Each person at the top has five times
the extra danger, and still the larger group gives more extra deaths.

Yet each of the 900 gains little. Geoffrey Rose called this the **prevention
paradox**: a measure that does much for a community may do little that any one
person can notice.[^1] We met his answer, shifting everybody, in
[The People Who Never Came](/lectures/community-epidemiology/population/).

{{% lectures/takeaway %}}

Many people with a little extra risk can give more extra deaths than a few with
a lot.

{{% /lectures/takeaway %}}

Does our cohort show it? For all deaths, counted as they fell, yes. For extra
deaths that could be pressure's doing, no. The groups differ in age, and older
people die sooner whatever their pressure. Compare people of the same age and
sex, over all the years they were followed, and readings of 120 to 159 carry no more risk of
death than readings under 120. Only 160 and over stands above.

Our data may be too weak to see it. Pooled results for a million adults with no
earlier disease of heart or blood vessels found that death, above all from
stroke and heart disease, climbed steadily with the pressure a person usually
has, from about 115 upwards.[^2] If that holds here, the many in the middle carry many of
pressure's deaths. One reading on one day, in people some of whom were already
ill or treated, cannot show it.

{{% lectures/deeper %}}
The middle and the top, compared fairly
<!--slot-->

Set each group against the one under 120. With nothing else considered, the
extra deaths are those above what the group's size would give at the lowest
group's risk:

The two middle groups give 165 extra deaths and the top
group 89, the pattern that Rose described. But age sits in these
figures. A Cox model compares people of the same age and sex:

Against under 120, the hazard ratios are 0.87 for 120 to
139 (95% confidence interval 0.78 to 0.98),
1.03 for 140 to 159 (0.90 to 1.18) and
1.31 for 160 and over (1.10 to 1.55). A ratio
below 1 in the second group does not say that a higher pressure protects.
Illness can lower blood pressure, and so does treatment, so the lowest group
holds some people in poor health.

The nine-year counts take 25 people
who were alive, but followed for less than nine years, as alive.

{{% lectures/code %}}

``` r
extra <- died9 - size * risk[1]
round(extra[-1])
```

      120 to 139   140 to 159 160 and over 
              66           99           89 

``` r
library(survival)
by_band <- coxph(Surv(months, died) ~ band + age + sex,
                 data = cohort)
ratios4 <- summary(by_band)$conf.int[1:3, c(1, 3, 4)]
round(ratios4, 2)
```

                     exp(coef) lower .95 upper .95
    band120 to 139        0.87      0.78      0.98
    band140 to 159        1.03      0.90      1.18
    band160 and over      1.31      1.10      1.55

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## How many deaths go with the cause

So we need to know how many deaths came on top of those that would have come
anyway.

Start with the people who have the cause, called the **exposed**. Here they
have high blood pressure: 140/90 mm Hg or more, or treatment for it. They were
dying 1.28 times as fast as people without it who were alike in age, sex,
smoking, body weight, diabetes and income. That is the adjusted **hazard ratio**
of [The Smokers Looked Fine](/lectures/community-epidemiology/confounding/). Read it this
way. In a short stretch of time in which 128 of them die, about 100 would have
died anyway, and 28 go with the pressure. The share, 28 out of 128, is the
**attributable fraction in the exposed**.

For all the deaths we need one more fact: how many of those who died had the
cause. The share of *all* deaths that goes with it is the **population
attributable fraction**.

{{% lectures/walkthrough id="1" %}}
How many of all the deaths go with high blood pressure?
<!--slot-->

1.  Take all the deaths up to the end of 2019, among people with every answer
    the model needs. Of 1,525 who died, 1,033 had high blood
    pressure.

    1,033 / 1,525 = 0.677

2.  Find the part of such a death that goes with the pressure: the ratio less 1,
    divided by the ratio.

    (1.282 − 1) / 1.282 =
    0.220

3.  Multiply the two shares.

    0.677 × 0.220 =
    0.149

4.  Turn the share back into deaths.

    0.149 × 1,525 =
    227

{{% lectures/result %}}

About 15 in every 100 deaths go with high blood
pressure: some 230 of them.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$PAF = p_c \times \frac{HR - 1}{HR}$$

\(p_c\) is the share of those who died (the cases) who were exposed. \(HR\) is
the adjusted hazard ratio. The form is Miettinen's.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
library(survival)
cohort$smoking <- factor(cohort$smoking,
                         c("never", "former", "current"))
# people with an answer to everything that a model asks for
pick <- function(data, vars) data[complete.cases(data[, vars]), ]
vars_high <- c("smoking", "bmi", "diabetes", "income")
vars_smoke <- c("smoking", "income")
# the two adjusted models of the chapter before
models <- function(data) {
  list(
    high = coxph(Surv(months, died) ~ high + age + sex + smoking +
      bmi + diabetes + income, data = pick(data, vars_high)),
    smoke = coxph(Surv(months, died) ~ smoking + age + sex +
      income, data = pick(data, vars_smoke)))
}
ratios <- function(m) {
  c(high = exp(coef(m$high)[["highTRUE"]]),
    smoke = exp(coef(m$smoke)[["smokingcurrent"]]))
}
adjusted <- models(cohort)
hr <- ratios(adjusted)
round(hr, 2)
```

     high smoke 
     1.28  2.31 

``` r
dead_h <- pick(cohort, vars_high)
dead_h <- dead_h[dead_h$died == 1, ] # all of the follow-up
had <- sum(dead_h$high)
in_cases <- had / nrow(dead_h)       # exposed among the dead
in_exposed <- (hr[["high"]] - 1) / hr[["high"]]
round(c(deaths = nrow(dead_h), had = had, share_had = in_cases,
  exposed = in_exposed, paf = in_cases * in_exposed), 3)
```

       deaths       had share_had   exposed       paf 
     1525.000  1033.000     0.677     0.220     0.149 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Current smokers were dying 2.31 times as fast as people of
the same age, sex and income who had never smoked, a far larger ratio. But they
are fewer. The same sum gives smoking its share.

<figure id="fig-tiles">
<img src="figures/fig-tiles-1.svg" alt="Two squares of 100 tiles, each tile one death in 100. High blood pressure: 68 people who died had it, and 15 of the deaths go with it. Current smoking: 27 who died were smokers, and 15 of the deaths go with it." loading="lazy">
<figcaption>Figure 2: US adults: of 100 who died, many more had high blood pressure than smoked, yet about as many deaths go with each cause.</figcaption>
</figure>

Each square in <a href="#fig-tiles" class="quarto-xref">Figure 2</a> is one death in 100, and the dark squares come to
about the same. For high blood pressure,
plausible values run from 8 to 21 deaths in 100, and for
smoking from 13 to 19 (95% confidence intervals). A
common cause with a small ratio and a rarer one with a large ratio took about
the same share.

The two are not equally firm. Of the 15 for pressure,
about 14 come from people already on treatment. Perhaps
years of high pressure harmed them before it was treated. Perhaps the illness
that led to treatment killed them. We cannot tell. People with high readings and
no treatment were dying 1.10 times as fast as those with
neither (95% confidence interval 0.93 to
1.30).

Both numbers also take much for granted. They take the ratio to be the work of
the cause, while ours only compare people alike in a few things. They imagine people who never had the cause, and a pill or a last cigarette at 60
need not give that back. A death that "goes" is a death put off, because
everybody dies one day. And nobody can say which of the deaths the cause
brought.[^3]

{{% lectures/deeper %}}
The formula that goes wrong
<!--slot-->

Many sources give an older formula, due to Levin. It uses the share of exposed
people among **everybody**, <span class="lc-nowrap">\(p_e\),</span> not among those who died:

$$PAF = \frac{p_e (RR - 1)}{1 + p_e (RR - 1)}$$

It is right only when there is no confounding, and then the crude ratio is the
one to use. With confounding, putting an adjusted ratio into it gives a wrong
answer. Rockhill and colleagues called this probably the
most common error. Here is what it does to our figures.

{{% lectures/table %}}
<div class="table-scroll">

| Recipe                    | High pressure | Smoking |
|:--------------------------|--------------:|--------:|
| Levin, crude ratio        |            41 |      17 |
| Levin, adjusted ratio     |            12 |      22 |
| Miettinen, adjusted ratio |            15 |      15 |

</div>
<!--slot-->
Deaths in 100 that go with each cause.
{{% /lectures/table %}}

For pressure the adjusted ratio in Levin's formula gives too few deaths, and for
smoking too many. The formula rebuilds the share of exposed among the dead from
the share among everybody, as if nothing but the cause raised their deaths.
With confounding that rebuilding fails, so count the share among the dead.

{{% lectures/code %}}

``` r
levin <- function(p, ratio) {
  p * (ratio - 1) / (1 + p * (ratio - 1))
}
h_all <- pick(cohort, vars_high)
s_all <- pick(cohort, vars_smoke)
p_e <- c(high = mean(h_all$high),
         smoke = mean(s_all$smoking == "current"))
crude <- c(
  high = exp(coef(coxph(Surv(months, died) ~ high,
    data = h_all)))[[1]],
  smoke = exp(coef(coxph(Surv(months, died) ~ smoking,
    data = s_all)))[["smokingcurrent"]])
wrong <- rbind(crude_in_levin = levin(p_e, crude),
  adjusted_in_levin = levin(p_e, hr),
  adjusted_miettinen = paf)
round(100 * wrong, 1)
```

                       high smoke
    crude_in_levin     41.0  16.9
    adjusted_in_levin  12.1  21.8
    adjusted_miettinen 14.9  15.4

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# the share of what the dead carry (a death, or their lost years)
# that goes with each cause
fraction <- function(data, ratio, amount) {
  h <- pick(data, vars_high)
  h <- h[h$died == 1, ]
  s <- pick(data, vars_smoke)
  s <- s[s$died == 1, ]
  in_h <- sum(amount(h)[h$high]) / sum(amount(h))
  in_s <- sum(amount(s)[s$smoking == "current"]) / sum(amount(s))
  exposed <- c(high = in_h, smoke = in_s)
  list(exposed = exposed, paf = exposed * (ratio - 1) / ratio)
}
one_each <- function(d) rep(1, nrow(d)) # count every death once
by_death <- fraction(cohort, hr, one_each)
sapply(by_death, round, 3)
```

          exposed   paf
    high    0.677 0.149
    smoke   0.272 0.154

``` r
paf <- by_death$paf
```

``` r
causes <- c("High pressure", "Current smoking")
had100 <- round(100 * by_death$exposed)
with100 <- round(100 * paf)
kinds <- c("Goes with the cause",
           "Had it, would have died anyway", "Did not have it")
tile <- function(i) {
  data.frame(x = rep(1:10, 10), y = rep(10:1, each = 10),
    cause = causes[i], kind = rep(kinds,
      c(with100[[i]], had100[[i]] - with100[[i]],
        100 - had100[[i]])))
}
tiles <- rbind(tile(1), tile(2))
tiles$cause <- factor(tiles$cause, causes)
tiles$kind <- factor(tiles$kind, kinds)
ggplot(tiles, aes(x, y, fill = kind)) +
  geom_tile(width = 0.85, height = 0.85) +
  facet_wrap(~cause) +
  coord_equal() +
  scale_fill_manual(values = c("#8a4b00", "#e3b577", "#dadbdb")) +
  guides(fill = guide_legend(ncol = 1)) +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
# draw the people again 200 times, and do the whole sum each time
set.seed(1)
again <- replicate(200, sample(nrow(cohort), replace = TRUE))
hr_again <- apply(again, 2, function(i) {
  ratios(models(cohort[i, ]))
})
paf_again <- sapply(1:200, function(k) {
  fraction(cohort[again[, k], ], hr_again[, k], one_each)$paf
})
ci_paf <- apply(paf_again, 1, quantile, c(0.025, 0.975))
round(100 * ci_paf, 1)
```

          high smoke
    2.5%   8.1  13.0
    97.5% 21.3  18.7

``` r
# high pressure split in two: on treatment, and high but untreated
full <- pick(cohort, vars_high)
full$group <- factor(with(full, ifelse(treated == 1, "treated",
  ifelse(high, "untreated", "neither"))),
  c("neither", "untreated", "treated"))
split_model <- coxph(Surv(months, died) ~ group + age + sex +
  smoking + bmi + diabetes + income, data = full)
two <- summary(split_model)$conf.int[1:2, c(1, 3, 4)]
round(two, 2)
```

                   exp(coef) lower .95 upper .95
    groupuntreated      1.10      0.93      1.30
    grouptreated        1.35      1.20      1.52

``` r
dead_two <- full$group[full$died == 1]
share_two <- c(mean(dead_two == "untreated"),
               mean(dead_two == "treated"))
paf_two <- share_two * (two[, 1] - 1) / two[, 1]
round(100 * paf_two, 1)
```

    groupuntreated   grouptreated 
               1.2           14.2 

{{% lectures/then %}}
The formula that goes wrong
{{% /lectures/then %}}
{{% /lectures/code %}}

## Add the shares and you can pass 100

The two shares invite a sum: 15 and 15 make 30. Be careful. A fire needs fuel
and a spark, and taking away either one stops it. A death that needed two causes
is claimed by both. Invented numbers show how far this can go.

{{% lectures/walkthrough id="2" %}}
Can two causes account for 120 of every 100 deaths?
<!--slot-->

1.  Take four groups of 100 people: with neither cause, smoking only, high
    pressure only, and both. In one year their deaths are these.

    1 + 2 + 2 + 10 = 15 deaths

2.  Take smoking away. Smokers now die like non-smokers with the same
    pressure.

    1 + 1 + 2 + 2 = 6, so
    9 of 15 go: 60%

3.  Take high pressure away instead. The sum is the same.

    9 of 15 go:
    60%

4.  Now take both away.

    11 of 15 go: 73%

{{% lectures/result %}}

The two shares add to 120%, but removing both
causes saves only 73%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# invented: deaths in four groups of 100 people each
dies <- c(neither = 1, smoke = 2, pressure = 2, both = 10)
no_smoke <- c(1, 1, 2, 2)    # as if nobody smoked
no_pressure <- c(1, 2, 1, 2) # as if nobody had high pressure
neither <- c(1, 1, 1, 1)
left <- c(now = sum(dies), no_smoke = sum(no_smoke),
  no_pressure = sum(no_pressure), neither = sum(neither))
rbind(deaths = left, share_gone = 1 - left / sum(dies))
```

               now no_smoke no_pressure   neither
    deaths      15      6.0         6.0 4.0000000
    share_gone   0      0.6         0.6 0.7333333

``` r
gone <- 1 - left / sum(dies)
```

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

No sum was wrong. The two answers count many of the same deaths.

{{% lectures/takeaway %}}

Shares for different causes are not slices of one pie. Do not add them.

{{% /lectures/takeaway %}}

In our cohort the overlap is small.

{{% lectures/deeper %}}
For the formal version: assumptions, checks, reporting
<!--slot-->

**What is estimated.** The population attributable fraction is the share of
deaths in a stated time that would not occur without the exposure, everything
else staying as it is.[^4] \(p_c (HR-1)/HR\) stays right under
confounding if the adjusted ratio is causal and the same for all who are
exposed. A hazard ratio compares speeds of dying, so read the result as a share
of the deaths as they arrive. By a fixed date the share is smaller, since some
deaths are only put off until later in the same period.

**Assumptions.** No confounding left, a removable exposure, the risk of the
unexposed reached at once, and nothing else changed by removing it (Rockhill and colleagues set
these out).
None is sure here. "Never had high pressure" is not what treatment does, and
people already treated count as exposed. "Current smoking" leaves former
smokers as they are. A check in the chapter on confounding found the hazard
ratio for smoking less than steady over the follow-up.

**The interval** is a [**bootstrap**](/lectures/statistics/bootstrap/): draw the people again 200 times and repeat
both the model and the multiplication, since both are uncertain. It treats people
as independent. The analysis uses no survey weights, and the public death records
have a few details altered to protect people.

**By a fixed date.** The same models can predict who is dead by nine years, as
things are and with the cause removed from everybody:

That gives 13 in 100 for pressure and
14 for smoking.

**Ratios that differ by age.** The ratio for high pressure is large for the
young and near 1 for the old, so one ratio for all is a simplification. Fitting
each ten years of age on its own, then adding up the deaths:

The shares become 12 and
15.

**Fewer adjustments.** With age and sex only, the ratios are
1.40 and 2.69, and the
shares are larger: 20 and
17 in 100.

**Both together.** Within one model, the deaths that go with either cause:

Removing both would take 29 in 100, a little less than
14.9 plus 16.6. This model
adjusts smoking for body weight and diabetes too, so its share for smoking is
not quite the one above.

**For a report**: "Among adults aged 40 to 79, the population attributable
fraction of all-cause mortality was 15% (95% bootstrap
interval 8 to 21%) for high blood pressure (hazard ratio
1.28, adjusted for age, sex, smoking, body mass index,
diabetes and income) and 15%
(13 to 19%) for current against never smoking (hazard
ratio 2.31, adjusted for age, sex and income), by
Miettinen's formula." Add the follow-up, the numbers of people and deaths, and
how the exposures were defined.

{{% lectures/code %}}

``` r
by_date <- function(m, data, without, months = 108) {
  base <- basehaz(m, centered = FALSE)
  h <- max(base$hazard[base$time <= months])
  dead <- function(d) {
    lp <- predict(m, d, type = "lp", reference = "zero")
    mean(1 - exp(-h * exp(lp)))
  }
  1 - dead(without(data)) / dead(data)
}
no_high <- function(d) {
  d$high <- FALSE
  d
}
no_smoking <- function(d) {
  d$smoking[d$smoking == "current"] <- "never"
  d
}
nine <- c(
  high = by_date(adjusted$high, pick(cohort, vars_high), no_high),
  smoke = by_date(adjusted$smoke, pick(cohort, vars_smoke),
                  no_smoking))
round(100 * nine, 1)
```

     high smoke 
     12.8  13.9 

``` r
decade <- split(cohort, cut(cohort$age, c(39, 49, 59, 69, 79)))
total <- function(data, vars, amount) {
  d <- pick(data, vars)
  sum(amount(d[d$died == 1, ]))
}
both_totals <- function(data, amount) {
  c(total(data, vars_high, amount),
    total(data, vars_smoke, amount))
}
pooled <- function(amount) {
  top <- sapply(decade, function(part) {
    found <- fraction(part, ratios(models(part)), amount)
    found$paf * both_totals(part, amount)
  })
  rowSums(top) / both_totals(cohort, amount)
}
round(sapply(decade, function(part) ratios(models(part))), 2)
```

          (39,49] (49,59] (59,69] (69,79]
    high     2.67    1.54    1.29    1.05
    smoke    2.49    2.81    2.25    1.85

``` r
age_deaths <- pooled(one_each)
round(100 * age_deaths, 1)
```

     high smoke 
     11.9  15.4 

``` r
simple <- list(
  high = coxph(Surv(months, died) ~ high + age + sex, cohort),
  smoke = coxph(Surv(months, died) ~ smoking + age + sex,
                data = pick(cohort, "smoking")))
hr_simple <- ratios(simple)
dead_all <- cohort[cohort$died == 1, ]
p_simple <- c(mean(dead_all$high),
  mean(dead_all$smoking == "current", na.rm = TRUE))
paf_simple <- p_simple * (hr_simple - 1) / hr_simple
round(rbind(ratio = hr_simple, percent = 100 * paf_simple), 2)
```

             high smoke
    ratio    1.40  2.69
    percent 19.52 17.40

``` r
dead_j <- pick(cohort, vars_high)
dead_j <- dead_j[dead_j$died == 1, ]
b <- exp(coef(adjusted$high))
r_high <- ifelse(dead_j$high, b[["highTRUE"]], 1)
r_smoke <- ifelse(dead_j$smoking == "current",
                  b[["smokingcurrent"]], 1)
joint <- c(high = 1 - mean(1 / r_high),
  smoke = 1 - mean(1 / r_smoke),
  both = 1 - mean(1 / (r_high * r_smoke)))
round(100 * joint, 1)
```

     high smoke  both 
     14.9  16.6  29.3 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## A death at 45 takes more than a death at 75

So far every death counted as one. A **life table** says how many more years
people of each age can expect, at the death rates of one time and place. Ours is
the World Health Organization's table for Indonesia in 2019. It was not made for
these US adults. We use it as one ruler for every death.

By this ruler a death at 45 takes about 31 years, and a
death at 75 about 9. These are **years of life lost**. The
1,712 deaths of the whole follow-up come to about
18,900 years, around
11 for each death.

Smokers' deaths came early. Half of the current smokers who died did so before
69, against 76 for people
who never smoked, partly because current smokers were younger to begin with. So
we do the sum again, weighting each death by its years.

<figure id="fig-share">
<img src="figures/fig-share-1.svg" alt="Dot chart of the share that goes with each cause, with intervals. High blood pressure: 15 percent of deaths, 14 percent of years of life lost. Current smoking: 15 percent of deaths, 20 percent of years lost. The intervals for high pressure are much wider than those for smoking." loading="lazy">
<figcaption>Figure 3: US adults: counted as deaths, the two causes come out level. Counted as years of life lost, smoking moves ahead. Lines are 95% confidence intervals.</figcaption>
</figure>

In <a href="#fig-share" class="quarto-xref">Figure 3</a> smoking takes about 20 in 100 of the
lost years, and high blood pressure 14. That gap is
less firm than it looks. Plausible values run from pressure ahead by
1 point to smoking ahead by
13 (95% confidence interval).

{{% lectures/code %}}

``` r
life <- read.csv("../../data/lifetable.csv") # Indonesia, 2019
life <- life[life$sex == "both", ]
k <- nrow(life)
width <- diff(life$age) # years in each age group
alive <- 1              # share still alive as each group starts
lived <- numeric(k)     # years lived in each group, per person
for (i in seq_len(k - 1)) {
  die <- width[i] * life$m[i] / (1 + width[i] / 2 * life$m[i])
  alive[i + 1] <- alive[i] * (1 - die)
  lived[i] <- width[i] * (alive[i] + alive[i + 1]) / 2
}
lived[k] <- alive[k] / life$m[k] # the last group is open
expect <- rev(cumsum(rev(lived))) / alive
years_left <- function(age) {
  approx(life$age, expect, age, rule = 2)$y
}
round(years_left(c(45, 75)), 1)
```

    [1] 31.4  9.0

``` r
lost <- function(d) years_left(d$age + d$months / 12)
gone_cohort <- cohort[cohort$died == 1, ]
c(deaths = nrow(gone_cohort), years = sum(lost(gone_cohort)),
  per_death = mean(lost(gone_cohort)))
```

         deaths       years   per_death 
     1712.00000 18941.68840    11.06407 

``` r
at_death <- with(gone_cohort, tapply(age + months / 12,
                                     smoking, median))
round(at_death, 1)
```

      never  former current 
       76.2    77.8    68.8 

``` r
by_year <- fraction(cohort, hr, lost)$paf
yll_again <- sapply(1:200, function(k) {
  fraction(cohort[again[, k], ], hr_again[, k], lost)$paf
})
ci_yll <- apply(yll_again, 1, quantile, c(0.025, 0.975))
gap <- by_year[["smoke"]] - by_year[["high"]]
ci_gap <- quantile(yll_again["smoke", ] - yll_again["high", ],
                   c(0.025, 0.975))
round(100 * rbind(share = by_year, ci_yll), 1)
```

          high smoke
    share 14.1  20.1
    2.5%   7.7  17.1
    97.5% 20.2  24.4

``` r
round(100 * c(gap = gap, ci_gap), 1)
```

      gap  2.5% 97.5% 
      6.1  -1.3  12.9 

``` r
counted <- c("Deaths", "Years of life lost")
dots <- data.frame(
  cause = factor(rep(c("High blood\npressure",
    "Current\nsmoking"), 2),
    c("Current\nsmoking", "High blood\npressure")),
  counted = factor(rep(counted, each = 2), counted),
  value = 100 * c(paf, by_year),
  low = 100 * c(ci_paf[1, ], ci_yll[1, ]),
  up = 100 * c(ci_paf[2, ], ci_yll[2, ]))
side <- position_dodge(width = -0.8)
ggplot(dots, aes(value, cause, colour = counted,
                 shape = counted)) +
  geom_linerange(aes(xmin = low, xmax = up), position = side,
                 linewidth = 0.9) +
  geom_point(size = 3.5, position = side) +
  geom_text(aes(label = round(value)), position = side,
            vjust = -0.6, show.legend = FALSE) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_x_continuous(limits = c(0, 28)) +
  labs(x = "Share that goes with the cause (%)", y = NULL,
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Alive, but not well

A stroke can leave a weak arm for years. An aching back kills nobody. To count
such things beside deaths, a year lived with a trouble counts as part of a
year lost. The part is a **disability weight**: 0 is full
health, and 1 is as bad as death. These are **years lived with disability**. Add
the years of life lost, and you have the **disability-adjusted life year**, or
**DALY**: one year of healthy life lost.

{{% lectures/walkthrough id="3" %}}
Which takes more healthy life, strokes or aching backs?
<!--slot-->

1.  In an invented town, strokes kill 5 people this year.
    Each loses 20 years.

    5 × 20 =
    100 years of life lost

2.  Another 40 live the year with the harm of a stroke, at a
    weight of 0.3.

    40 × 0.3 = 12 years
    lived with disability

3.  Add the two for strokes.

    100 + 12 = 112 DALYs

4.  Back pain kills nobody. 600 people live the year with it,
    at a weight of 0.2.

    600 × 0.2 = 120 DALYs

{{% lectures/result %}}

In this town aching backs take more healthy life than strokes:
120 DALYs against 112.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# invented: one year in one town
troubles <- data.frame(
  trouble = c("Stroke", "Back pain"),
  deaths = c(5, 0), years_each = c(20, 0), # lost by each death
  living = c(40, 600), weight = c(0.3, 0.2))
troubles$yll <- troubles$deaths * troubles$years_each
troubles$yld <- troubles$living * troubles$weight
troubles$daly <- troubles$yll + troubles$yld
troubles
```

        trouble deaths years_each living weight yll yld daly
    1    Stroke      5         20     40    0.3 100  12  112
    2 Back pain      0          0    600    0.2   0 120  120

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A weight is a judgement: 0.18 for back pain in place of 0.2 would put strokes
first. [How Much Is a Better Year?](/lectures/health-economics/outcomes/) counts
healthy life gained instead of lost.

{{% lectures/deeper %}}
How lost years are counted, and what can be chosen
<!--slot-->

For deaths at ages <span class="lc-nowrap">\(x\),</span> with \(d_x\) deaths and \(e_x\) years still expected:

$$YLL = \sum_x d_x \, e_x$$

For a condition, counted over one year, with \(N\) people living with it and
weight <span class="lc-nowrap">\(w\):</span>

$$YLD = N \times w$$

$$DALY = YLL + YLD$$

The other way to count YLD takes the new cases of the year and multiplies by the
weight and by how long each case lasts. State which was used. Devleesschauwer
and colleagues set out how to compute a DALY.[^5]

**The life table** is a choice. We read \(e_x\) from the death rates of
Indonesia in 2019, both sexes together, and drew straight lines between the
five-year ages. A ruler with longer lives, such as the ideal table that the
World Health Organization uses
(see [How Much Is a Better Year?](/lectures/health-economics/outcomes/)), makes
every death count for more. Never compare totals made with different rulers.

**The share of years** uses the same formula as for deaths, with \(p_c\) now the
share of the lost *years* that fell to exposed people. With a separate ratio for
each ten years of age, the shares of lost years would be:

That is 16 in 100 for pressure and
21 for smoking: smoking stays ahead, pressure moves
up. A death put off would also not surely be followed by an average life, so
read lost years as a yardstick, not a forecast.

{{% lectures/code %}}

``` r
age_years <- pooled(lost)
round(100 * age_years, 1)
```

     high smoke 
     16.4  20.9 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Back to the health officer

So where would prevention save the most lives? Not among the worst hundred
alone. On paper, high blood pressure and current smoking each go with about
15 deaths in 100. We trust the figure for smoking more, and it
seems to take more of the years. The figure for pressure is shakier, resting
mostly on people already treated.

Still, the worst hundred are in great danger today and must not be neglected.
Nor is a share of deaths a promise: we have tested no way of removing either
cause.

In our simulated district, only 76 of
20,399 adults had an upper reading of 180 or more, while
35 in 100 smoke. Its adults are younger than ours and its deaths are not counted. It gets the
way of counting from us, not the numbers.

The health officer nods. "Then we know what to prevent. In whom?" A figure for a
whole district can look fine while some people are far behind. That is
[The Average Village](/lectures/community-epidemiology/inequality/).

{{% lectures/code %}}

``` r
district <- read.csv("../../data/district.csv") # simulated
district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
c(adults = nrow(district), upper_180 = sum(district$sbp >= 180),
  smoke = mean(district$smoker), high = mean(district$high))
```

          adults    upper_180        smoke         high 
    2.039900e+04 7.600000e+01 3.516839e-01 3.283985e-01 

{{% /lectures/code %}}

[^1]: Rose, G. (1985). Sick individuals and sick populations. *International
    Journal of Epidemiology*, 14(1), 32-38. <https://doi.org/10.1093/ije/14.1.32>

[^2]: Prospective Studies Collaboration (2002). Age-specific relevance of usual
    blood pressure to vascular mortality. *The Lancet*, 360(9349), 1903-1913.
    <https://doi.org/10.1016/S0140-6736(02)11911-8>

[^3]: Rockhill, B., Newman, B., & Weinberg, C. (1998). Use and misuse of
    population attributable fractions. *American Journal of Public Health*,
    88(1), 15-19. <https://doi.org/10.2105/ajph.88.1.15>

[^4]: Mansournia, M. A., & Altman, D. G. (2018). Population
    attributable fraction. *BMJ*, 360, k757.
    <https://doi.org/10.1136/bmj.k757>

[^5]: Devleesschauwer, B., Havelaar, A. H., Maertens de Noordhout, C., and
    others (2014). Calculating disability-adjusted life years to quantify burden
    of disease. *International Journal of Public Health*, 59(3), 565-569.
    <https://doi.org/10.1007/s00038-014-0552-z>
