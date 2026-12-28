---
title: Who Can Say No?
description: >-
  Twenty invented actors, one sheet of paper and a pencil: how to list who can
  help or stop a health plan, note what each wants and how much power each has,
  and draw the map. A tidy sum says which option has most support, and hides the
  one refusal that would sink it.
date: 2024-06-29T00:00:00.000Z
weight: 90
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/actors/
  - /lectures/health-system/actors/slide/
params:
  kind: lecture
---


The adviser lays a sheet of paper on the table, and a pencil beside it. On the
sheet are 20 names.

"Last week [a window opened](/lectures/health-systems/agenda/)," says the
adviser. "Who is standing in front of it?"

"Nobody," says the director. "Whatever we choose will be a good plan."

"Good plans are stopped by somebody. Who?"

The district has US\$ 60,000 a year and four options: **carry on as now**, **free
tablets**, **nurses and volunteers who visit** people at home, and **less salt in
food**, agreed with the food makers. The sheet and every score on it are
**invented**. Carry on as now has no scores, since it needs nobody's yes. That is
its great political strength.

{{% lectures/code %}}

``` r
a <- read.csv("../files/actors.csv") # invented
opts <- c("tablets", "visits", "salt")
half <- sum(a$power) / 2
```

{{% /lectures/code %}}

## Start with a list

The first job is dull. Write down everyone who could help or hinder the
decision, or is touched by it, and ask each who else belongs there. Such a
person or group is a **stakeholder**, or **actor**, and working through them is
a **stakeholder analysis**.[^1]

Beside each name go four notes.

- **Interest**: what they want, as they would put it.
- **Position**: on each option, from strongly against (−2) to strongly for
  (+2).
- **Power**: how much they can affect what happens, from 1 to 5.
- **Knowledge**: have they heard of the plan at all?

You ask people, and you read what they have said and done. A guide from Harvard
is frank that who counts, which side they are on and how strong they are all
need judgement.[^2]

{{% lectures/table %}}
<div class="table-scroll">

| Who | Wants | Power | Tablets, visits, salt |
|:------------------|:-----------------------------|-----:|-----------------:|
| Governor | to be seen to act before the election | 5 | +2, +1, 0 |
| Finance office | no bill that grows | 5 | -1, -1, +1 |
| Noodle and snack makers | recipes left alone | 4 | 0, 0, -2 |
| Tablet supplier | a large contract | 2 | +2, 0, -1 |
| People in far villages | care that comes to them | 1 | 0, +2, 0 |

</div>
<!--slot-->
Five of the twenty rows. All invented.
{{% /lectures/table %}}
{{% lectures/keynumber %}}
5 of 20
<!--slot-->

actors on the invented sheet have not heard of the plan.

{{% /lectures/keynumber %}}

They include the village volunteers, who would do much of the visiting.

{{% lectures/code %}}

``` r
show <- c("Governor", "Finance office", "Noodle and snack makers",
          "Tablet supplier", "People in far villages")
five <- a[match(show, a$actor), ]
five[c("actor", "interest", "power", opts)]
```

                         actor                              interest power tablets
    1                 Governor to be seen to act before the election     5       2
    3           Finance office                    no bill that grows     5      -1
    12 Noodle and snack makers                    recipes left alone     4       0
    11         Tablet supplier                      a large contract     2       2
    16  People in far villages               care that comes to them     1       0
       visits salt
    1       1    0
    3      -1    1
    12      0   -2
    11      0   -1
    16      2    0

{{% /lectures/code %}}

## Add them up

The director counts hands. For visits, 12 names are for,
2 against and the rest neither. "A landslide."

"Which two are against?" asks the doctor.

The doctors' association, and the finance office, with power 5. Hands do not all
weigh the same. The obvious repair is to multiply each position by the power
behind it, and add.

{{% lectures/walkthrough id="1" %}}
What does less salt score among four actors?
<!--slot-->

1.  The ministry of health is strongly for, with power 4.

    2 × 4 = +8

2.  The university is strongly for, with power 2, and the patients' group for,
    with power 2.

    2 × 2 = +4 and 1 × 2 = +2

3.  The noodle and snack makers are strongly against, with power 4.

    −2 × 4 = −8

4.  Add the four.

    8 + 4 + 2 − 8 = 6

{{% lectures/result %}}

Less salt scores +6. Three friends outweigh one
opponent, or so it seems.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
four <- c("Ministry of health", "University",
          "Patients' group", "Noodle and snack makers")
few <- a[match(four, a$actor), c("actor", "salt", "power")]
few$points <- few$salt * few$power
few
```

                         actor salt power points
    4       Ministry of health    2     4      8
    19              University    2     2      4
    14         Patients' group    1     2      2
    12 Noodle and snack makers   -2     4     -8

``` r
sum(few$points)
```

    [1] 6

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Over all 20 rows, free tablets score +33,
visits +36 and less salt +23.
This is a **weighted sum**, and it looks wonderfully exact.

"Visits," says the director.

"By 3," says the adviser. "3 of what?"

{{% lectures/code %}}

``` r
heads <- sapply(a[opts], function(p)
  c(For = sum(p > 0), Neither = sum(p == 0),
    Against = sum(p < 0)))
heads
```

            tablets visits salt
    For          10     12   10
    Neither       8      6    6
    Against       2      2    4

{{% lectures/then %}}
What does less salt score among four actors?
{{% /lectures/then %}}

``` r
score <- sapply(opts, function(x) sum(a$power * a[[x]]))
score
```

    tablets  visits    salt 
         33      36      23 

{{% /lectures/code %}}

## One no is enough

Look again at less salt. 10 actors are for it,
4 against, and the sum is well above zero. But this
option is an agreement, with no law behind it. If the noodle and snack makers
refuse, their recipes stay, and no goodwill at the health centres takes the salt
out of a packet.

A refusal that stops a plan whatever the others say is a **veto**.

{{% lectures/takeaway %}}

One veto beats ten smiles.

{{% /lectures/takeaway %}}

The power score does not say who holds one. Ask it separately, option by option:
can this happen if they say no? Our answers are judgements, not on the sheet.

{{% lectures/table %}}
<div class="table-scroll">

| Option       | Who could stop it       | How               |
|:-------------|:------------------------|:------------------|
| Free tablets | Finance office          | No money released |
| Visits       | Finance office          | No money released |
| Less salt    | Noodle and snack makers | Recipes unchanged |

</div>
<!--slot-->
Who holds a veto, as we judge it. Invented.
{{% /lectures/table %}}

The best scoring option has the
[keeper of the money](/lectures/health-systems/money/) against it. And a no can
come after a yes. Scotland's parliament passed a law for
a [minimum price of alcohol](/lectures/health-systems/policy/) on 24 May 2012.
The Scotch Whisky Association challenged it in court and lost, in November 2017.
The price came into force on 1 May 2018.[^3] An actor who loses in the end
can still make you wait.

The lead of visits is also thinner than it looks.

{{% lectures/walkthrough id="2" %}}
What if the finance office is one step colder?
<!--slot-->

1.  Visits score 36 and free tablets 33.

2.  Suppose we misjudged the finance office on visits: it is at −2, not −1. One
    step, times its power.

    1 × 5 = 5 points lost

3.  Take them off.

    36 − 5 = 31

{{% lectures/result %}}

Visits drop to 31, behind free tablets at 33. One
guess, moved by one step, changes the winner.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
colder <- a
office <- colder$actor == "Finance office"
colder$visits[office] <- colder$visits[office] - 1
new_score <- sum(colder$power * colder$visits)
new_score
```

    [1] 31

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The scores are softer still. Nobody ever said that power 4 is twice power 2.

{{% lectures/deeper %}}
What if power doubled at each step?
<!--slot-->

Suppose the steps of power are worth 1, 2, 4, 8 and 16 instead of 1 to 5. The
order of the actors is the same, and nothing on the sheet rules this out.

Now free tablets score 56, visits 52 and
less salt 41. The winner changed without anybody changing
their mind. Positions have the same weakness: we assume that the step from
neither to for is as long as the step from for to strongly for.

{{% lectures/code %}}

``` r
double <- sapply(opts, function(x)
  sum(2^(a$power - 1) * a[[x]]))
double
```

    tablets  visits    salt 
         56      52      41 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Draw the map

A list of twenty is hard to see. Draw each actor, position across and power
upwards, one picture for each option. This is a **political map**.

<figure id="fig-map">
<img src="figures/fig-map-1.svg" alt="A map of 20 dots for less salt in food. High on the far left: the noodle makers, strongly against with power 4. Top centre: the governor, with power 5, at neither for nor against. To the right, many actors for it, among them the finance office with power 5 and the ministry of health strongly for with power 4. At the bottom, street food sellers against and people in far villages at neither, both with power 1 and not having heard of the plan." loading="lazy">
<figcaption>Figure 1: Less salt in food: position against power for all 20 invented actors, one dot each. A hollow dot has not heard of the plan.</figcaption>
</figure>

Read <a href="#fig-map" class="quarto-xref">Figure 1</a> from the top. High on the left, where the danger is, the noodle
makers stand alone. High on the right are powerful friends. High in the middle is
the governor, who would sign and has not taken a side.

{{% lectures/code %}}

``` r
m <- data.frame(actor = a$actor, x = a$salt, y = a$power,
  knows = factor(a$knows, c("yes", "no"),
                 c("Has heard", "Has not")))
# side by side where several actors share a spot
k <- ave(seq_along(m$x), m$x, m$y, FUN = seq_along)
of <- ave(seq_along(m$x), m$x, m$y, FUN = length)
m$px <- m$x + 0.17 * (k - (of + 1) / 2)
label <- c(
  "Noodle and snack makers" = "noodle\nmakers",
  "Governor" = "governor",
  "Finance office" = "finance\noffice",
  "Ministry of health" = "ministry\nof health",
  "Street food sellers" = "street\nsellers",
  "People in far villages" = "far villages")
named <- m[match(names(label), m$actor), ]
named$label <- label
# names go above their dot, three beside it (-1 left, 1 right)
side <- c(0, -1, 0, 0, -1, 1) # in the order of the names
named$lx <- named$x + 0.22 * side
named$h <- (1 - side) / 2
named$v <- ifelse(side == 0, -0.6, 0.5)
ggplot(m, aes(px, y)) +
  geom_vline(xintercept = 0, colour = "#484d54",
             linetype = "dotted") +
  geom_point(aes(shape = knows, colour = x < 0), size = 3.5,
             stroke = 1.2) +
  geom_text(data = named,
            aes(lx, y, label = label, hjust = h, vjust = v),
            lineheight = 0.9) +
  scale_shape_manual(values = c(16, 1)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_x_continuous(limits = c(-2.5, 2.5), breaks = -2:2,
    labels = c("-2\nagainst", "-1", "0", "1", "2\nfor")) +
  scale_y_continuous(limits = c(0.8, 6), breaks = 1:5) +
  labs(x = "Position on less salt", y = "Power", shape = NULL)
```

{{% /lectures/code %}}

## Three faces of power

"You have given everybody a number for power," says the doctor. "Power to do
what?"

Steven Lukes described three ways in which power is
exercised.[^4]

**Deciding.** The governor signs, or the finance office withholds. This face we
can see, and our numbers mostly measure it.

**Keeping a matter off the table.** Suppose the trade and industry office lets it
be known that salt is no subject for an election year. Nobody votes no, and there
is nothing to score.

**Shaping what people wish for.** Nobody in a far village may ask for a nurse at
the door, never having seen one. A lifetime of salty packets can teach a tongue
what soup should taste like. People who want nothing different put up no fight.

The last two examples are guesses, and hard to prove anywhere. A quiet table is no proof
that all agree.

## The smallest numbers

People in far villages have power 1. Though strongly for visits, they add only
2 to the score of
36. Strike them off and visits still lead.

We can ask the course's
[model of the district](/lectures/health-systems/microsimulation/) whom each
option would reach. Its people are **simulated**, its prices and budget invented,
death rates and some effects real,
and the rest assumed.

Of 100 adults with high blood pressure more than 10 km from a health centre,
visits reach 80; within 2 km,
39. Free tablets reach only
1 of the far and
4 of the near, since they help only people who
have [been told](/lectures/health-systems/coverage/).

The far do well partly because we chose to visit the poorest villages first. The
model also charges nothing for finding people never told, which means measuring
in every house. Even so, those with the least say may have the most to gain, and
a sum weighted by power is built to overlook them.

{{% lectures/code %}}

``` r
# the simulated district and the course's model
source("../files/policy.R", chdir = TRUE)
km <- places$distance[people$village[people$high]]
reach <- sapply(c("tablets", "visits"), function(o) {
  helped <- reach_of(o)$helped[people$high]
  c(near = mean(helped[km <= 2]), far = mean(helped[km > 10]))
})
round(100 * reach)
```

         tablets visits
    near       4     39
    far        1     80

{{% /lectures/code %}}

## Shake the guesses

"How sure are you of these positions?" asks the health officer.

"Not very."

So we let chance move them. An option has a **majority** here when those for it
hold more than half of all 56 power points, and on the sheet all
three do. In each run of a computer, every position may slip one step:

- for an actor who has heard of the plan, one step down with 1 chance in 6, one
  step up with 1 in 6, and otherwise not at all;
- for one who has not, down, not at all and up with 1 chance in 3 each.

Nothing goes beyond −2 or +2 and power stays put. We do 10,000 runs, seeded at
2024 so that anyone can repeat them.

<figure id="fig-shake">
<img src="figures/fig-shake-1.svg" alt="Three histograms of the power points behind an option. All three spread from about 20 to about 40 around the dashed line at half. A majority survives in 63 of 100 runs for free tablets, 77 for visits and 62 for less salt." loading="lazy">
<figcaption>Figure 2: How much power stands behind each option when the guesses are shaken, in 10,000 runs. Right of the dashed line is a majority, more than 28 of 56 points. Invented actors.</figcaption>
</figure>

In <a href="#fig-shake" class="quarto-xref">Figure 2</a> the majority survives in 77 runs of 100
for visits, 63 for free tablets and
62 for less salt. Visits are alone at the top of the
weighted sum in only 50 runs of 100, and free tablets in
38.

This shows what our own doubt can do. It gives no chance that a plan will pass. The noodle makers are
against less salt in every single run,
since one step cannot carry them from strongly against to for.

{{% lectures/deeper %}}
Does the rule for shaking matter?
<!--slot-->

Our rule is our invention. Here everybody moves with the smaller chance, then
everybody with the larger.

With the smaller chance, a majority survives in 67,
80 and 59 runs of 100 for
tablets, visits and salt. With the larger:
59, 67 and
44. Each actor also moves alone here. Real actors talk,
and may move together.

{{% lectures/code %}}

``` r
other <- sapply(c(small = 1 / 6, large = 1 / 3), function(q) {
  set.seed(2024)
  sapply(opts, function(x) {
    u <- matrix(runif(nrow(a) * 10000), nrow(a))
    p <- pmax(pmin(a[[x]] + (u > 1 - q) - (u < q), 2), -2)
    mean(colSums(a$power * (p > 0)) > half)
  })
})
round(100 * other)
```

            small large
    tablets    67    59
    visits     80    67
    salt       59    44

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
shake <- function(x, n = 10000) {
  step <- ifelse(a$knows == "yes", 1 / 6, 1 / 3)
  u <- matrix(runif(nrow(a) * n), nrow(a)) # a row an actor
  moved <- a[[x]] + (u > 1 - step) - (u < step)
  pmax(pmin(moved, 2), -2)
}
set.seed(2024)
runs <- sapply(opts, shake, simplify = FALSE)
behind <- sapply(runs, function(p) colSums(a$power * (p > 0)))
total <- sapply(runs, function(p) colSums(a$power * p))
majority <- colMeans(behind > half)
first <- sapply(opts, function(x) # alone at the top of the sum
  mean(total[, x] > apply(total[, opts != x], 1, max)))
makers <- a$actor == "Noodle and snack makers"
never <- all(runs$salt[makers, ] < 0)
round(100 * majority)
```

    tablets  visits    salt 
         63      77      62 

``` r
round(100 * first)
```

    tablets  visits    salt 
         38      50       8 

``` r
title <- sprintf("%s: majority in %d of 100",
  c("Free tablets", "Visits", "Less salt"), pct(majority))
h <- do.call(rbind, lapply(1:3, function(j) {
  share <- table(behind[, j]) / nrow(behind)
  data.frame(option = factor(title[j], title),
             points = as.numeric(names(share)),
             share = 100 * as.vector(share))
}))
ggplot(h, aes(points, share, fill = points > half)) +
  geom_col(width = 0.9, colour = NA) +
  geom_vline(xintercept = half + 0.5, linetype = "dashed") +
  facet_wrap(~option, ncol = 1) +
  scale_fill_manual(values = c("#9aa0a6", "#0f7981"),
                    guide = "none") +
  labs(x = "Power points for the option", y = "Runs in 100")
```

{{% lectures/then %}}
Does the rule for shaking matter?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What could move

A map is a photograph of people who can walk. The same guide, by Reich and
Campos, names four things a strategy can try to change: actors' positions, their
power, their number on each side, and how the problem or solution is seen. In
short, **position, power, players and perception**.

{{% lectures/table %}}
<div class="table-scroll">

| Change     | At our table, it might be                                      |
|:-----------------------------------|:-----------------------------------|
| Position   | Offer the finance office a one-year trial with a fixed ceiling |
| Power      | Hold a meeting on the plan in the far villages                 |
| Players    | Tell the volunteers and village heads, who have not heard      |
| Perception | Present visits as finding the people already missed            |

</div>
<!--slot-->
Four kinds of move, with invented examples.
{{% /lectures/table %}}

Actors who agree to push together form a **coalition**: the nurses, the patients'
group and the village heads might ask for visits in one voice.

The same knowledge can be used to push people around. The guide's examples of
weakening opponents include "questioning the motives of opponents, reducing
their public visibility, or denying them material resources". It also says
that political analysis is not ethical analysis. Our limit: say nothing false,
pay nobody quietly, and make no move you could not describe to the person it is
aimed at.

## Who holds the pencil

The tablet supplier strongly wants free tablets and a large contract. That is no
sin. Trouble starts when somebody who should judge for others has a
stake of their own: a committee member whose travel the supplier
pays, or an analyst who hopes for a job there next year.

A report of the United States Institute of Medicine defines a **conflict of
interest** as circumstances that create a risk that judgement about a primary
interest is unduly influenced by a secondary one.[^5] It is a risk, to be
declared and managed, and no proof that anybody has done wrong.

You are not above the map either. You may already like visits. Add a
twenty-first row with what you want, and ask a colleague to score the other
twenty without seeing your scores.

Then lock it up. It says who is weak and what somebody might be offered, and the
guide notes that a client may keep such a report within a small team. In one
district, "the noodle makers" are people with names.

## Then do it again

The advice is to go round more than once: draw, ask again, correct.[^6]
A map shows one moment, so its use for telling the future runs out.[^7] An
election or a new finance officer can move several dots at once. Researchers who
used the method on health financing reforms in South Africa and Tanzania found
that another setting, or another proposal, changes who stands where and how strong
they are.[^8] It helps you prepare and cannot say what will happen.

The health officer has been looking at one hollow dot. "The people in the far
villages have not heard of the plan."

"No."

"Then who told us they are for visits?"

"The village heads," says the adviser. "I think."

The map is made of what people told us. How far may we believe it? After the
summer, [What the Paper Says](/lectures/health-systems/documents/).

[^1]: Varvasovszky Z, Brugha R. A stakeholder analysis. *Health Policy
    and Planning*. 2000;15(3):338-345.
    <https://doi.org/10.1093/heapol/15.3.338>

[^2]: Reich MR, Campos PA. *A Guide to Applied Political Analysis for Health
    Reform*. India Health Systems Project, Report 10, Harvard T.H. Chan School of
    Public Health, revised August 2020.
    <https://hsph.harvard.edu/wp-content/uploads/2024/12/Report-10-Guide-Applied-Political-Analysis-final-2020.08.25-FINAL.pdf>

[^3]: Scottish Parliament Information Centre. Research briefing SB 24-17, on
    minimum unit pricing for alcohol, 12 April 2024.
    <https://www.parliament.scot/chamber-and-committees/research-prepared-for-parliament/research-briefings/2024/4/12/2417>

[^4]: Topp SM, Schaaf M, Sriram V and others. Power analysis in health policy
    and systems research: a guide to research conceptualisation. *BMJ Global
    Health*. 2021;6:e007268. <https://doi.org/10.1136/bmjgh-2021-007268>

[^5]: Lo B, Field MJ, editors. *Conflict of Interest in Medical Research,
    Education, and Practice*. Institute of Medicine, National Academies Press,
    2009. <https://doi.org/10.17226/12598>

[^6]: Varvasovszky and Brugha, as above, who call the process
    iterative and ask for caution because of biases and uncertainties.

[^7]: Brugha R, Varvasovszky Z. Stakeholder analysis: a review. *Health
    Policy and Planning*. 2000;15(3):239-246.
    <https://doi.org/10.1093/heapol/15.3.239>

[^8]: Gilson L, Erasmus E, Borghi J, Macha J, Kamuzora P, Mtei G. Using
    stakeholder analysis to support moves towards universal coverage: lessons
    from the SHIELD project. *Health Policy and Planning*. 2012;27(Suppl 1).
    <https://doi.org/10.1093/heapol/czs007>
