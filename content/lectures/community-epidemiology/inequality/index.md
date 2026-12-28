---
title: The Average Village
description: >-
  Six children in ten have their vaccines. That is an average of very different
  villages and families. And what is true of villages may be false for the
  people in them.
date: 2025-04-26T00:00:00.000Z
weight: 170
tags:
  - epidemiology
  - health-equity
  - r
math: true
aliases:
  - /lectures/comm-epid/inequality/
  - /lectures/comm-epid/inequality/slide/
params:
  kind: lecture
---


The top line of your page reads
"63 in 100 children
have their vaccines", and you are rather pleased with it. It is short, and
every child is in the count.

"Which children?" says the health officer.

The officer answers for everybody in our invented district in Indonesia. You,
[on loan](/lectures/community-epidemiology/population/) from a heart clinic, are
filling one page for the district meeting, where a group that the page leaves
out is likely to get nothing.

The district has 1,304 children of 1 to 4 years, and we know
which of them have had all the basic vaccines. A real health office seldom
knows this for every child. Because we do, no district figure here depends on
who happened to be sampled. None of them says anything about Indonesia.

{{% lectures/code %}}

``` r
children <- read.csv("../../data/children.csv") # simulated
villages <- read.csv("../../data/villages.csv") # simulated
district <- read.csv("../../data/district.csv") # simulated
nrow(children)
```

    [1] 1304

``` r
mean(children$vaccinated)
```

    [1] 0.6273006

{{% /lectures/code %}}

## Line the households up

Picture every household in one line, from the poorest to the richest. Cut the
line into five parts with equally many households. These are the **wealth
fifths**. A real survey has to build such a line from questions, for example
about the house and what the family owns.

<figure id="fig-fifths">
<img src="figures/fig-fifths-1.svg" alt="Five bars, one for each wealth fifth. The share of children with all basic vaccines rises steadily: 44, 51, 63, 73, 83 per cent. A dashed line marks all children together at 63 per cent." loading="lazy">
<figcaption>Figure 1: Each step up in wealth, more children have their vaccines. The district average (dashed line) describes the middle fifth and hides both ends (simulated district).</figcaption>
</figure>

The dashed line in <a href="#fig-fifths" class="quarto-xref">Figure 1</a> is the number you were pleased with. The two
ends of the chart lie far to either side of it.

{{% lectures/walkthrough id="1" %}}
How big is the gap between the poorest and the richest?
<!--slot-->

1.  In the poorest fifth, count the vaccinated among its children.

    109 / 249 = 44%

2.  Do the same in the richest fifth.

    211 / 255 = 83%

3.  Take one share away from the other. This is the **gap**, a difference
    counted in percentage points.

    83 − 44 = 39 points

4.  Or divide one by the other. This is the **ratio**.

    82.7 / 43.8 = 1.9

{{% lectures/result %}}

A child in the richest fifth is 1.9 times as likely to be fully
vaccinated as a child in the poorest. That is 39 more children in
every 100.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

These are the difference and the ratio that compare
[any two groups](/lectures/community-epidemiology/association/). Give both, and the two
shares they come from.

Missed vaccines now look like a problem of the poorest
fifth. Counting the children who lack them shows otherwise.

{{% lectures/keynumber %}}
71 in 100
<!--slot-->

children without their vaccines live **outside** the poorest fifth.

{{% /lectures/keynumber %}}

The poorest fifth is worst off: it has 19
in 100 of the children, and 29 in 100 of those
who lack vaccines. Yet a plan for that fifth alone would walk past most of
them. Had every fifth done as well as the richest, about 261 more
children would have their vaccines. This measures how large the gap is. It does
not promise what a programme would achieve.

{{% lectures/code %}}

``` r
names5 <- c("Poorest fifth", "Second", "Middle", "Fourth",
            "Richest fifth")
by_fifth <- data.frame(
  fifth = factor(names5, levels = rev(names5)),
  children = tabulate(children$wealth),
  vaccinated = as.vector(rowsum(children$vaccinated,
                                children$wealth)))
by_fifth$share <- by_fifth$vaccinated / by_fifth$children
print(by_fifth, digits = 3, row.names = FALSE)
```

             fifth children vaccinated share
     Poorest fifth      249        109 0.438
            Second      281        143 0.509
            Middle      247        156 0.632
            Fourth      272        199 0.732
     Richest fifth      255        211 0.827

``` r
library(ggplot2)
all_share <- mean(children$vaccinated)
ggplot(by_fifth, aes(100 * share, fifth)) +
  geom_col(width = 0.65) +
  geom_vline(xintercept = 100 * all_share, linetype = "dashed") +
  geom_text(aes(x = 1.5, label = paste0(round(100 * share), "%")),
            hjust = 0, colour = "white") +
  scale_x_continuous(limits = c(0, 100)) +
  labs(x = "Children with all basic vaccines (%)", y = NULL)
```

``` r
# gap and ratio, richest against poorest fifth
c(gap = by_fifth$share[5] - by_fifth$share[1],
  ratio = by_fifth$share[5] / by_fifth$share[1])
```

         gap    ratio 
    0.389700 1.890232 

``` r
without <- by_fifth$children - by_fifth$vaccinated
without
```

    [1] 140 138  91  73  44

``` r
sum(without[-1]) / sum(without) # outside the poorest fifth
```

    [1] 0.7119342

``` r
# more children if every fifth did as well as the richest
sum(by_fifth$children) * by_fifth$share[5] -
  sum(by_fifth$vaccinated)
```

    [1] 260.9961

{{% /lectures/code %}}

## A line from the bottom to the top

The gap uses two fifths and throws away the three between them. One number can
use all five.

Give every child a place on a ladder from 0, the bottom, to 1, the top. All
children of one fifth share the place in the middle of their group. Draw the
straight line that passes closest to the data. Its rise from bottom to top is
the **slope index of inequality**.

{{% lectures/walkthrough id="2" %}}
What does the line say from bottom to top?
<!--slot-->

1.  Find the middle place of each fifth, poorest first.

    0.10, 0.30, 0.50, 0.70, 0.90

2.  The computer fits the line. At the very bottom it stands at
    38%, and over the whole ladder it climbs 50 points.

3.  So at the very top it stands at

    38 + 50 = 88%

{{% lectures/result %}}

The slope index is 50 points, with the line running from 38 in
100 at the bottom of the ladder to 88 in 100 at the top.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

It is bigger than the gap of 39 points, as it should be. The gap
compares the *middles* of the end fifths, and the line goes on to the very
ends (<a href="#fig-slope" class="quarto-xref">Figure 2</a>).

<figure id="fig-slope">
<img src="figures/fig-slope-1.svg" alt="Five dots rise almost in a straight line across a ladder from 0 to 1. The line through them starts at 38 per cent at the bottom and ends at 88 per cent at the top." loading="lazy">
<figcaption>Figure 2: One dot for each wealth fifth and one straight line through all the children. The slope index is how far the line climbs from one end to the other (simulated district).</figcaption>
</figure>

A straight line is a summary, and it is fair only when the steps are roughly
even, as ours are. If only the poorest fifth lagged, a line would hide just
that. So look at the five shares first.

{{% lectures/deeper %}}
The formal version, and how to report it
<!--slot-->

For child <span class="lc-nowrap">\(i\),</span> let \(y_i\) be 1 if vaccinated and 0 if not, and \(r_i\) the
place on the ladder: the share of all children ranked below the child's group,
plus half the share in the group. The linear model is

$$E(y_i) = \alpha + \beta\, r_i$$

The **slope index of inequality** is <span class="lc-nowrap">\(\beta\).</span> A **relative index of
inequality** is the ratio of the top to the bottom. Moreno-Betancur and
colleagues define it as the best log-linear summary,[^1] so that

$$\log E(y_i) = \gamma + \delta\, r_i$$

and the index is <span class="lc-nowrap">\(e^{\delta}\).</span> We fit that with a Poisson model. Children of
one village resemble each other, so both get standard errors that treat the
96 villages, not the children, as independent.

What it takes for granted: the groups have a real order; the relation is close
to a straight line (on the raw or the log scale); and villages are independent
of each other. A logistic curve through the same data, which bends a little,
climbs 48 points from end to end, so the
straight line is not leading us far astray.

These are all the children, so the interval is not about who got sampled. It
says how far the figures might move by chance if the same district could be run
again.

In a report: "Among 1,304 children aged 1 to 4 years,
62.7% had all basic vaccines, 43.8%
(109 of 249) in the poorest and
82.7% (211 of 255) in the richest
fifth of households, a difference of 39 percentage points and a ratio
of 1.89. The slope index of inequality was
50 points (95% confidence interval
40 to 60, allowing for
villages) and the relative index 2.2
(1.9 to 2.7)."

A cousin of these is the **concentration index**, which asks how much of all
the vaccination sits among the better-off.
[Who Pays?](/lectures/health-economics/equity/) builds it. Here it is
0.13:
above zero, so tilted towards the richer. For a yes-or-no outcome its possible
range depends on how common the outcome is, so compare it between places with
care.

{{% lectures/code %}}

``` r
# standard errors that allow for children sharing a village
cluster_se <- function(fit, group) {
  x <- model.matrix(fit)
  score <- rowsum(x * residuals(fit, "response"), group)
  bread <- summary(fit)$cov.unscaled
  g <- nrow(score)
  scale <- g / (g - 1) * (nrow(x) - 1) / (nrow(x) - ncol(x))
  sqrt(scale * diag(bread %*% crossprod(score) %*% bread))
}
log_fit <- glm(vaccinated ~ place, data = children,
               family = poisson)
both <- rbind(
  slope = c(coef(fit)[2],
            cluster_se(fit, children$village)[2]),
  log_ratio = c(coef(log_fit)[2],
                cluster_se(log_fit, children$village)[2]))
t_value <- qt(0.975, nrow(villages) - 1)
limits <- cbind(estimate = both[, 1],
                low = both[, 1] - t_value * both[, 2],
                high = both[, 1] + t_value * both[, 2])
limits["log_ratio", ] <- exp(limits["log_ratio", ])
round(limits, 3)
```

              estimate   low  high
    slope        0.499 0.396 0.601
    log_ratio    2.234 1.857 2.687

``` r
# the same slope from a logistic curve, end to end
logistic <- glm(vaccinated ~ place, binomial, data = children)
bent <- diff(predict(logistic, data.frame(place = 0:1),
                     type = "response"))
# concentration index
all_share <- mean(children$vaccinated)
conc <- 2 * mean((children$vaccinated - all_share) *
  (children$place - mean(children$place))) / all_share
c(logistic = unname(bent), concentration = conc)
```

         logistic concentration 
        0.4814371     0.1271384 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# place on the ladder: middle rank of the group, from 0 to 1
children$place <- (rank(children$wealth) - 0.5) / nrow(children)
fit <- lm(vaccinated ~ place, data = children)
coef(fit)
```

    (Intercept)       place 
      0.3779865   0.4986282 

``` r
dots <- data.frame(place = tapply(children$place,
                                  children$wealth, mean),
                   share = by_fifth$share)
ends <- data.frame(place = c(0, 1),
  share = predict(fit, data.frame(place = c(0, 1))))
ggplot(dots, aes(place, 100 * share)) +
  geom_line(data = ends) +
  geom_point(size = 3) +
  geom_text(data = ends, vjust = c(1.8, -0.9), hjust = c(0, 1),
            aes(label = paste0(round(100 * share), "%"))) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Place on the wealth ladder (0 bottom, 1 top)",
       y = "Fully vaccinated (%)")
```

{{% lectures/then %}}
The formal version, and how to report it
{{% /lectures/then %}}
{{% /lectures/code %}}

## Poverty is not the only way to be left behind

A child can also be behind because of where the home is, or what the mother
had the chance to learn. The ways of splitting a population to look for unfair
differences are called **equity stratifiers**.

{{% lectures/table %}}
<div class="table-scroll">

| Children split by                           | Worse off | Better off | Gap |
|:--------------------------------------------|----------:|-----------:|----:|
| Wealth: poorest, richest fifth              |       44% |        83% |  39 |
| Mother's school: up to 6 years, over 9      |       50% |        78% |  28 |
| Village to puskesmas: 7 km or more, under 3 |       44% |        80% |  36 |
| Village: countryside, town                  |       54% |        77% |  23 |

</div>
<!--slot-->
Share fully vaccinated in the worse-off and the better-off group, and the gap in points (simulated district).
{{% /lectures/table %}}

A **puskesmas** is the public health centre that serves a subdistrict. These
are not four separate gaps to be added up: in our district the poorer families
also live further out, and their mothers went to school for fewer years.

The villages far from their health centre have come up before, when they
[recorded fewer visits](/lectures/community-epidemiology/description/) and a
list of visits could not say why. Their children fare worse as well, with
44 in 100 fully vaccinated against
80 near the centre. Health centres differ too, from
48 to 82 in 100. 16 villages have fewer than
40 in 100 vaccinated and 20 have more than 80, though a
village of 5 to
30 children
[swings a lot by chance](/lectures/community-epidemiology/description/). Our file does not
say whether a child is a girl or a boy, or has a disability. A gap that nobody
records stays unseen.

{{% lectures/code %}}

``` r
kids <- merge(children, villages, by = "village")
share <- function(who) mean(kids$vaccinated[who])
splits <- data.frame(
  split = c("Wealth: poorest, richest fifth",
            "Mother's school: up to 6 years, over 9",
            "Village to puskesmas: 7 km or more, under 3",
            "Village: countryside, town"),
  behind = c(share(kids$wealth == 1), share(kids$school <= 6),
             share(kids$distance >= 7), share(kids$urban == 0)),
  ahead = c(share(kids$wealth == 5), share(kids$school > 9),
            share(kids$distance < 3), share(kids$urban == 1)))
splits$gap <- splits$ahead - splits$behind
print(splits, digits = 2, row.names = FALSE)
```

                                           split behind ahead  gap
                  Wealth: poorest, richest fifth   0.44  0.83 0.39
          Mother's school: up to 6 years, over 9   0.50  0.78 0.28
     Village to puskesmas: 7 km or more, under 3   0.44  0.80 0.36
                      Village: countryside, town   0.54  0.77 0.23

``` r
by_village <- tapply(children$vaccinated, children$village, mean)
by_centre <- tapply(kids$vaccinated, kids$centre, mean)
round(100 * by_centre)
```

     1  2  3  4  5  6  7  8 
    68 77 82 48 60 52 54 59 

``` r
range(table(children$village))
```

    [1]  5 30

``` r
c(under_40 = sum(by_village < 0.4),
  over_80 = sum(by_village > 0.8))
```

    under_40  over_80 
          16       20 

{{% /lectures/code %}}

## The average can rise while the gap grows

A later count with a higher average would sound like good news. It need not be,
as some **invented** numbers show for five fifths of equal size, before and
after a new programme.

{{% lectures/walkthrough id="3" %}}
Can everybody gain and the gap still grow? (invented numbers)
<!--slot-->

1.  Before, the shares vaccinated, poorest first, and their average:

    40, 45, 50, 55, 60 → 50%

2.  After the programme:

    43, 50, 60, 72, 80 → 61%

3.  The gap between richest and poorest, before and after:

    60 − 40 = 20 points

    80 − 43 = 37 points

{{% lectures/result %}}

Every fifth gained, the average rose by 11 points,
and the gap grew from 20 to 37.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
before <- c(40, 45, 50, 55, 60) # invented, poorest first
after <- c(43, 50, 60, 72, 80)  # invented
c(mean(before), mean(after))
```

    [1] 50 61

``` r
c(before[5] - before[1], after[5] - after[1])
```

    [1] 20 37

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This can happen when a new service reaches the better-off first and the others
later. Victora and colleagues called that the **inverse equity hypothesis** and
found time trends in child health in Brazil that fitted it.[^2] It does
not always happen, but it is worth watching for. A rising average can hide a
widening gap, so the two have to be reported together. Whether a gap has grown
can also depend on how you measure it.

{{% lectures/deeper %}}
When the gap and the ratio disagree
<!--slot-->

Invented numbers again. Coverage goes from 20% and 40% in the poorest and
richest fifth to 50% and 75%.

<div class="table-scroll">

|        |   Coverage | Gap | Ratio |
|:-------|-----------:|----:|------:|
| Before | 20 and 40% |  20 |   2.0 |
| After  | 50 and 75% |  25 |   1.5 |

</div>

The gap grew and the ratio shrank. Neither is wrong: one subtracts and the
other divides.

It also matters whether you count the vaccinated or the unvaccinated. In our
district the ratio of richest to poorest is 1.9 for children *with*
their vaccines. For children *without*, poorest to richest, it is
56 / 17 =
3.3. The gap is 39 points
either way. So say which outcome you counted, give the two shares, and choose
your measures before you see the trend.

{{% /lectures/deeper %}}

## Richer villages, more high blood pressure

"Now blood pressure," says the officer. It counts as high here, as
[before](/lectures/community-epidemiology/survey/), at 140/90 mm Hg or more, or
if the person was ever told that it is high or is treated for it.

The officer sees that villages with richer people have more of it. "A disease
of the better-off, then. We should look for it among them."

Sort the 96 villages into a poorer, a middle and a richer third
by their average wealth. High blood pressure is found in
28,
33 and
36 in 100 of their adults.
The officer has read the villages correctly. To speak about people, though,
we must compare households that share the same surroundings.

<figure id="fig-places">
<img src="figures/fig-places-1.svg" alt="Two panels with wealth from 1, poorest, to 5, richest, along the bottom. Above, 96 dots for villages and a line that rises with their average wealth. Below, three lines for poorer, middle and richer villages; each falls overall, with small wobbles, from the poorest to the richest households, and the richer villages' line lies highest." loading="lazy">
<figcaption>Figure 3: In the upper panel, villages with richer people have more high blood pressure. In the lower one, within each group of villages, the poorer households have more (simulated district).</figcaption>
</figure>

In <a href="#fig-places" class="quarto-xref">Figure 3</a> the arrow turns round. In poorer villages,
31 in 100 adults
of the poorest households have high blood pressure and
24 of the
richest. In richer villages it is
44 against
34. Age does not
explain it, since the fifths have nearly the same average age.

Both pictures are true, and they answer different questions. We wrote the
district that way. Richer, more urban villages give everybody higher pressure
(think of salty bought food and long hours sitting), and within a village the
poorer households get more. A real district's data would not come with that
explanation.

Reading a result about places as if it were about the people in them is the
**ecological fallacy**. Robinson's classic paper warned that what holds for
places need not hold for people.[^3] The upper picture can help to
choose villages, but it points the wrong way when you choose doors inside one.
The officer had read villages as if they were people, on the same morning that
you read an average as if it described every child.

Taking all adults together and ignoring their villages hides the pattern in
another way. High blood pressure is then found in
34 in 100 of the poorest fifth
and 33 of the richest. The two
patterns cancel, although "no difference by wealth" would be wrong in every
group of villages. Village is a
[confounder](/lectures/community-epidemiology/confounding/) here, because it
goes with both wealth and blood pressure, and it hid the link between them.

{{% lectures/deeper %}}
The two levels in models
<!--slot-->

Three straight-line models of the chance of high blood pressure, each telling
how much it changes for one step in wealth.

- **Village against village**, given their average age: one step up in a
  village's average wealth goes with 4.0 points more high blood pressure (95% confidence
  interval 2.1 to 5.8).
- **All adults, villages ignored**, given age: −0.1 points
  per fifth (−0.8 to 0.7).
- **Within villages**, one indicator for each village, given age:
  −2.7 points per fifth (−3.2 to
  −2.2).

A straight line for a yes-or-no outcome is a rough tool, chosen here so that
all three read in points; [logistic regression](/lectures/biostatistics/glm/)
is the usual one. A model that holds both levels at once, with the village as a
random effect and its average wealth as a variable, is a
[mixed model](/lectures/psychological-statistics/mixed/). It can show a person's wealth
and a village's wealth acting in opposite directions.

The mistake also runs the other way. Concluding about villages from how
persons differ within them is the **atomistic fallacy**: here it would say
that enriching a village lowers its blood pressure. None of these models
proves a cause. All come from one look at one moment.

Some points in the lower panel of <a href="#fig-places" class="quarto-xref">Figure 3</a> rest on few people: only
162 adults of the
richest fifth live in the poorer villages.

{{% lectures/code %}}

``` r
between <- lm(high ~ wealth + age, data = village)
alone <- lm(high ~ wealth + age, data = district)
same_place <- lm(high ~ wealth + age + factor(village),
             data = district)
step_of <- function(fit, se) {
  est <- unname(coef(fit)["wealth"])
  t_value <- qt(0.975, nrow(village) - 1)
  100 * c(est, est - t_value * se, est + t_value * se)
}
# the cluster-robust standard error, villages as clusters
robust <- function(fit) {
  x <- model.matrix(fit)
  score <- rowsum(x * residuals(fit), district$village)
  bread <- summary(fit)$cov.unscaled
  g <- nrow(score)
  scale <- g / (g - 1) * (nrow(x) - 1) / (nrow(x) - ncol(x))
  sqrt(scale * diag(bread %*% crossprod(score) %*% bread))
}
steps <- rbind(
  villages = step_of(between,
                     summary(between)$coef["wealth", 2]),
  adults = step_of(alone, robust(alone)["wealth"]),
  within_village = step_of(same_place,
                           robust(same_place)["wealth"]))
colnames(steps) <- c("points", "low", "high")
round(steps, 2)
```

                   points   low  high
    villages         3.95  2.14  5.76
    adults          -0.05 -0.84  0.73
    within_village  -2.67 -3.17 -2.17

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
village <- aggregate(cbind(high, wealth, age) ~ village,
                     data = district, FUN = mean)
village$group <- cut(rank(village$wealth, ties.method = "first"),
  3, labels = c("poorer", "middle", "richer"))
district$group <- village$group[match(district$village,
                                      village$village)]
round(100 * tapply(district$high, district$group, mean), 1)
```

    poorer middle richer 
      28.1   33.3   36.2 

``` r
inside <- aggregate(high ~ wealth + group, data = district,
                    FUN = mean)
round(100 * with(district,
  tapply(high, list(fifth = wealth, village = group), mean)), 1)
```

         village
    fifth poorer middle richer
        1   30.9   37.3   44.3
        2   26.9   36.1   38.5
        3   24.7   32.1   39.1
        4   26.6   29.2   35.8
        5   24.1   29.2   34.1

``` r
panel <- c("Village against village",
           "Households, in three village groups")
dots <- data.frame(panel = factor(panel[1], panel),
                   village[c("wealth", "high", "group")])
curves <- data.frame(panel = factor(panel[2], panel), inside)
tags <- curves[curves$wealth == 5, ]
ggplot(mapping = aes(wealth, 100 * high)) +
  geom_point(data = dots, alpha = 0.6, size = 2) +
  geom_smooth(data = dots, method = "lm", formula = y ~ x,
              se = FALSE, colour = "#161c26") +
  geom_line(data = curves, aes(linetype = group),
            linewidth = 0.8) +
  geom_point(data = curves, aes(shape = group), size = 2.5,
             colour = "#161c26") +
  geom_text(data = tags, aes(label = group), hjust = 0,
            nudge_x = 0.12) +
  facet_wrap(~panel, ncol = 1) +
  scale_x_continuous(limits = c(1, 5.8), breaks = 1:5) +
  scale_y_continuous(limits = c(10, 60)) +
  guides(linetype = "none", shape = "none") +
  labs(x = "Wealth (1 poorest fifth, 5 richest)",
       y = "Adults with high blood pressure (%)")
```

{{% lectures/then %}}
The two levels in models
{{% /lectures/then %}}
{{% /lectures/code %}}

## Most need, least care

"Who of those with high pressure has ever been told?" asks the officer.

Of the adults who have high blood pressure, 37 in 100 in the
richest fifth have been told, and only 18 in the poorest. Near a
puskesmas it is 31 in 100, and 7 km or more away
18. The need is at least as great among the poorest, and they
are told about half as often.

Tudor Hart named this the **inverse care law**: good medical care tends to be
scarcest where it is needed most.[^4] Our district was programmed to behave
this way, so it proves nothing about the real world. It does show what to look
for, which is a measure of need set beside a measure of care, group by group.

{{% lectures/deeper %}}
Do real households line up like this?
<!--slot-->

A household survey in Kenya in 2013, in a
file prepared by Njagi,[^5] asked about health insurance. It holds
households that had sought care, not all households, and says nothing about
Indonesia.

Lined up by what they spend for each adult, 4 in 100 of the
poorest fifth of these households had insurance, and 52 of the
richest. So the protection meant for a bad day was rarest where money was
shortest. What a bill then does to a household is the subject of
[Who Pays?](/lectures/health-economics/equity/)

{{% lectures/code %}}

``` r
kenya <- read.csv("../../data/kenya.csv")
kenya <- kenya[kenya$health < 1e6, ] # impossible amounts
kenya <- kenya[order(kenya$total / kenya$adults), ]
up_to <- cumsum(kenya$weight) / sum(kenya$weight)
kenya$fifth <- cut(up_to, c(0, 0.2, 0.4, 0.6, 0.8, 1.01),
                   labels = 1:5)
insured <- sapply(split(kenya, kenya$fifth),
  function(d) weighted.mean(d$insured, d$weight))
round(100 * insured)
```

     1  2  3  4  5 
     4 10 18 34 52 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ill <- merge(district[district$high, ], villages, by = "village")
far <- cut(ill$distance, c(0, 3, 7, 100), right = FALSE,
           labels = c("under 3 km", "3 to 7 km", "7 km or more"))
round(100 * tapply(ill$told, ill$wealth, mean))
```

     1  2  3  4  5 
    18 22 27 29 37 

``` r
round(100 * tapply(ill$told, far, mean))
```

      under 3 km    3 to 7 km 7 km or more 
              31           27           18 

{{% lectures/then %}}
Do real households line up like this?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What goes on the page now

"I have one team and a month," says the officer. "What do I do with all this?"

1.  Send no average out alone. Beside it put the worst-off and best-off groups,
    with their counts.
2.  Look for every child who was missed, in every fifth. The kader, the village
    health volunteers, can help. Such a list is private, and it should shame no
    family or village.
3.  Ask why before deciding what to do. Distance, lost work, cost and worry
    about side effects could all play a part, and our data cannot tell them
    apart. A low share is no verdict on the parents.
4.  Look for high blood pressure where people do not come, with care ready for
    those found.
5.  When the counts are taken again, report the average and the gap together,
    measured the same way.

A real district would seldom have every child, only a survey. We let the
computer run the
[thirty-village survey](/lectures/community-epidemiology/survey/) on our
district 2,000 times and measure the vaccine gap in each.

The truth is 39 points. In 95 surveys of 100, the measured gap fell
between 22 and 57. Such a
survey would nearly always find the poorest behind. It could hardly tell
whether the gap had narrowed by 10 points from one count to the next.

You strike out the top line of the page and write the two ends and the number
of missed children in its place.

{{% lectures/takeaway %}}

Of the district's children aged 1 to 4, 44 in 100 in the poorest
fifth of households have all their vaccines and 83 in the
richest, and 486 children are without them.

{{% /lectures/takeaway %}}

We know who is left behind, in poorer households, in far villages and where
mothers had little schooling. Nothing here says what would help them.

{{% lectures/code %}}

``` r
# 30 villages by size, up to 10 children each, weighted
doors <- split(seq_len(nrow(children)), children$village)
one_survey <- function() {
  total <- sum(villages$households)
  listing <- sample(96)
  ends <- cumsum(villages$households[listing])
  points <- (runif(1) + 0:29) * total / 30
  chosen <- listing[findInterval(points, c(0, ends))]
  found <- lapply(doors[chosen],
    function(x) x[sample.int(length(x), min(10, length(x)))])
  n <- lengths(found)
  w <- rep(lengths(doors[chosen]) / n /
             villages$households[chosen], n)
  x <- children[unlist(found), ]
  p <- function(f) weighted.mean(x$vaccinated[x$wealth == f],
                                 w[x$wealth == f])
  p(5) - p(1)
}
set.seed(17)
seen <- replicate(2000, one_survey())
quantile(seen, c(0.025, 0.5, 0.975))
```

         2.5%       50%     97.5% 
    0.2159456 0.3891515 0.5711050 

{{% /lectures/code %}}

[^1]: Moreno-Betancur, M., Latouche, A., Menvielle, G., and others (2015).
    Relative index of inequality and slope index of inequality: a structured
    regression framework for estimation. *Epidemiology*, 26(4), 518-527.
    <https://doi.org/10.1097/ede.0000000000000311>

[^2]: Victora, C. G., Vaughan, J. P., Barros, F. C., and others (2000).
    Explaining trends in inequities: evidence from Brazilian child health
    studies. *The Lancet*, 356(9235), 1093-1098.
    <https://doi.org/10.1016/S0140-6736(00)02741-0>

[^3]: Robinson, W. S. (2009). Ecological correlations and the behavior
    of individuals. *International Journal of Epidemiology*, 38(2), 337-341.
    <https://doi.org/10.1093/ije/dyn357>. A reprint of the paper of 1950.

[^4]: Hart, J. T. (1971). The inverse care law. *The Lancet*, 297(7696),
    405-412. <https://doi.org/10.1016/S0140-6736(71)92410-X>

[^5]: Njagi, P. (2021). *Household health expenditure and utilisation data
    (Kenya)* &#91;Dataset&#93;. <https://doi.org/10.34894/XSS05Q> (CC0).
