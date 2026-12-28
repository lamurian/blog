---
title: The Right Problem
description: >-
  A letter says that the problem is a lack of vans. We repair that sentence
  until it says what is wrong, for whom and how many, and names no solution,
  then follow the causes, shorten a long list to four options and work out on an
  envelope whom each would reach and what it would cost.
date: 2024-10-19T00:00:00.000Z
weight: 110
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/problem/
  - /lectures/health-system/problem/slide/
params:
  kind: lecture
---


"The problem is that we have no vans." So begins a letter from the head of one of
the eight health centres, and the director is delighted, because a van has a
price and can be painted, and somebody can cut a ribbon beside it.

The adviser is less pleased. The ministry
[telephoned with money for one thing](/lectures/health-systems/whole/),
US\$ 60,000 a year, invented, as are the prices, because high blood pressure is
killing people. Upstairs they will ask what exactly we are doing something
about, and the answer should fit in one sentence.

The district is our **simulated** one, 20,399 adults made by
computer. The letter, the people round the
table and the papers they quote are invented. We have
[read the documents and heard the interviews](/lectures/health-systems/documents/).

{{% lectures/code %}}

``` r
# loads the simulated district, the invented options and the course's model
source("../files/policy.R", chdir = TRUE)
ill <- people[people$high, ]
ill$controlled <- ill$treated == 1 & ill$sbp < 140 & ill$dbp < 90
n <- c(adults = nrow(people), high = nrow(ill), told = sum(ill$told),
       treated = sum(ill$treated), controlled = sum(ill$controlled))
share <- n[c("told", "treated", "controlled")] / n[["high"]]
told_fifth <- tapply(ill$told, ill$wealth, mean)
controlled_fifth <- tapply(ill$controlled, ill$wealth, mean)
```

{{% /lectures/code %}}

## An answer dressed as a problem

The adviser tries the sentence on the table. If the problem is that we have no
vans, only vans would solve it, so the cure is already inside the sentence. The
vans could arrive on Monday and leave blood pressure where it was.

An early edition of Bardach's guide to policy analysis lists this among the
common pitfalls: "Defining the solution into the
'problem'".[^1] "We need more nurses" has the same fault. When we [counted them](/lectures/health-systems/workforce/), the province had
enough nurses, in the wrong places.

We want a **problem statement**. It says what is wrong, for whom, how
many, since when and compared with what. It names no solution.

## Three repairs

The health officer strikes out the vans and writes:

> Too many people in our district have high blood pressure that nobody is
> treating.

The records officer objects. 1,419 adults are being treated, so
"nobody" is false, and "too many" gives no number.

The second repair counts. Somebody has **high blood pressure** here if one
measurement shows 140 over 90 millimetres of mercury (mm Hg) or more, or if they
have ever been told so, or are on treatment. That will do for counting a
district, and it is no diagnosis. It is **under control** if they are treated and
now measure below 140 over 90.

> Of the 20,399 adults in our district,
> 6,699 have high blood pressure. Of these,
> 26.6% have been told and 9.3% have
> it under control.

"Compared with what?" asks the doctor. Our own district offers a yardstick. In
the richest fifth of households 37 in 100 of those with
high pressure have been told, in the poorest fifth 18.
Under control are 13 in 100
against 7. Even the better numbers are poor, but the gap is
there to see.

"Since when?" asks the statistician. We have counted once. The provincial plan of
2021 already called high blood pressure a priority. Whether anything has moved
since, we cannot say, and the sentence had better admit it.

{{% lectures/takeaway %}}

In our district 6,699 of 20,399 adults have high
blood pressure. Only 26.6% of them have been told and
9.3% have it under control, the poorest less often than
the richest. It has been a priority on paper since 2021, and our single count
cannot say whether it is getting better.

{{% /lectures/takeaway %}}

That is the third repair. Each part of it can be checked.

{{% lectures/keynumber %}}
4,918
<!--slot-->

adults in the simulated district have high blood pressure and have never been
told.

{{% /lectures/keynumber %}}

## Ask why until somebody can act

"People do not care" would end the questions, and unkindly. We keep asking why
until we reach something that a particular person could change.

High blood pressure often gives no sign,[^2] so somebody who feels well has
little reason to come and be measured. Why does nobody go to them? A nurse has
answered: "I have a plan on the wall and nobody to send." And why is that? The
budget law has no line for home visits. <a href="#fig-causes" class="quarto-xref">Figure 1</a> puts it together.

<figure id="fig-causes">
<img src="figures/fig-causes-1.svg" alt="Five boxes in a column, each joined to the next by an arrow marked why. Only 9 in 100 are under control. 73 in 100 were never told. Nobody measured their pressure, our guess. The nurses rarely get out, said in an interview. No money is set aside for visits, the budget law. Below: here somebody can act, whoever writes the budget." loading="lazy">
<figcaption>Figure 1: One chain of causes, from the top down. Only the two top boxes are counted, in the simulated district. The third is our guess, and the last two come from invented interviews and documents.</figcaption>
</figure>

The third link is a guess, and the chain is a single thread. The price of tablets
and the care given afterwards need their own.

{{% lectures/deeper %}}
Asking why five times
<!--slot-->

Asking why again and again is often taught as the **five whys**, one of the
simpler tools of what is called **root cause analysis**, the search for what lies
under a failure. Card, writing about its use in health care, grants its value for
teaching and warns that it tends to make complex problems look simple.[^3]

Five is not a magic number. Stop when somebody can act, and go back to draw the
other threads. A problem in which the causes feed one another needs
[loops rather than a chain](/lectures/health-systems/feedback/).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
left <- of100(share)
chain <- data.frame(y = 5:1, what = c(
  sprintf("Only %d in 100 are under control", left[["controlled"]]),
  sprintf("%d in 100 were never told", 100 - left[["told"]]),
  "Nobody measured their pressure",
  "The nurses rarely get out",
  "No money is set aside for visits"), how = c(
  "counted",
  sprintf("counted; %d more are lost later",
          left[["told"]] - left[["controlled"]]),
  "our guess: we counted only who was told",
  "a nurse: the queue wins",
  "the budget law"),
  kind = c("counted", "counted", "guess", "said", "said"))
ggplot(chain) +
  geom_rect(aes(xmin = 0, xmax = 10, ymin = y - 0.34,
                ymax = y + 0.34, fill = kind, linetype = kind),
            colour = "#484d54") +
  geom_text(aes(5, y + 0.12, label = what), fontface = "bold") +
  geom_text(aes(5, y - 0.16, label = how), colour = "#484d54") +
  annotate("segment", x = 5, xend = 5, y = 5:2 - 0.36,
           yend = 5:2 - 0.64, colour = "#484d54",
           arrow = arrow(length = unit(6, "pt"))) +
  annotate("text", x = 5.3, y = 5:2 - 0.5, hjust = 0,
           label = "why?") +
  annotate("text", x = 5, y = 0.35, fontface = "bold",
           colour = "#0f7981",
           label = "Somebody can act: whoever writes the budget") +
  scale_fill_manual(values = c(counted = "#d6ecee", guess = "white",
                               said = "#f6ead9")) +
  scale_linetype_manual(values = c(counted = "solid",
                                   guess = "dashed", said = "solid")) +
  scale_y_continuous(limits = c(0.2, 5.4)) +
  theme_void(base_size = 14) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## A route you walk to and fro

The adviser pins a route above the desk, the eight steps of the same guide in an
edition written with Patashnik.[^4]

1.  Define the problem. *Today.*
2.  Assemble some evidence. *Counts and interviews.*
3.  Construct the alternatives. *Today.*
4.  Select the criteria. *Today.*
5.  Project the outcomes. *Later, by computer.*
6.  Confront the trade-offs. *Next.*
7.  Decide.
8.  Tell your story.

The list looks like a corridor, but the guide itself says to iterate. A count at
step 2 has already sent us back to step 1.

## Turn every knob

"I suppose there are options," says the director. There will be four, but a
longer list comes first.

Roberts and colleagues give a way to jog the mind. A government has five
**control knobs** to turn: **financing** (where the money comes from),
**payment** (how those who give care are paid), **organisation** (who does what,
and where), **regulation** (what the rules demand) and **behaviour** (what people
are moved to do).[^5] We write down anything at all.

That gives free tablets, a tax on salty food, pay for each patient under control,
visits by nurses and volunteers, an evening clinic, a new hospital wing, vans, a
salt law, posters, and less salt agreed with the food makers. And carry on as
now.

A short list needs reasons that someone else can dispute. Does the idea act on
something in our sentence? Can the province do it? Could it fit the money? Can we
say what it would do? The judgements are ours.

{{% lectures/table %}}
<div class="table-scroll">

| Set aside                       | Why                                    |
|:--------------------------------|:---------------------------------------|
| Posters                         | A poster measures nobody               |
| Evening clinic                  | Waits for people to come               |
| Pay for each patient controlled | Invites good numbers on forms          |
| Salt tax or salt law            | Not the province's to make             |
| New hospital wing               | Acts late, and costs far too much      |
| Vans alone                      | Transport, which belongs inside visits |

</div>
<!--slot-->
What leaves the list, each time with a stated reason.
{{% /lectures/table %}}

The vans come back inside the visits, as a way of getting there. What stays is **free tablets**,
**nurses and volunteers who visit**, **less salt in food**, and **carry on as
now**.

## Carry on as now is a choice

"And if we simply leave it?" says the director. That is a choice too, with
consequences.

A model that this course
[builds later](/lectures/health-systems/microsimulation/) follows each simulated
adult for 20 years, with Indonesia's death rates of 2019 and more
risk for higher pressure. With nothing changed, in one run, 4,785 of the
20,399 die.

Do not take that upstairs as the toll of high blood pressure. It counts deaths
from every cause, and 2,516 of those people are 70 or older when they die.
Even for the whole world, an estimate for 2019 puts only about one death in five
down to raised blood pressure.[^6] Most of our 4,785 are of old age
and other things. The number is rough besides: the model keeps everybody's
pressure the same for 20 years.

{{% lectures/deeper %}}
How rough is one run?
<!--slot-->

Chance decides in the model who dies in which year. A run is one throw of that
chance for everybody. In 40 runs with other throws the total ran from
4,633 to 4,879.

That spread is the smallest of the doubts. Nobody is born or moves, nobody's
pressure rises or falls, no new treatment starts, and the death rates of 2019
stay for 20 years. The model counts deaths only, not strokes,
disability or money lost. It is a sketch of a base to compare with, and no
forecast for any place.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
died <- follow(0) # nobody's pressure is changed
deaths <- sum(!is.na(died))
late <- sum(people$age + died - 1 >= 70, na.rm = TRUE)
runs <- sapply(1:40, function(s) sum(!is.na(follow(0, seed = s))))
```

{{% /lectures/code %}}

## Write down what counts before you look

Before any option gets a figure, the adviser asks what would make one good. The
answers are the **criteria**.

- Does it add health?
- Does it reach the poor and the far?
- Does it fit in US\$ 60,000 a year, every year?
- Are there the people and supplies to do it?
- Will those concerned accept it?
- How much do we know, and how much do we assume?

"Show me the options first," says the director. "No," says the adviser. Once the
figures are out, people tend to find that the criterion their favourite wins is
the important one. So the page gets a date.

## A sum on the back of an envelope

Now we take the four options one by one. Prices and budget are invented. A drop in pressure
is either borrowed from research or assumed.

{{% lectures/table %}}
<div class="table-scroll">

| Option | Whom it touches | Price a year | Lowers pressure by |
|:-----------------|:-----------------|:-----------------|:-----------------|
| Carry on as now | nobody new | nothing | nothing |
| Free tablets | told, not treated | US\$ 24 a person on tablets | 9 mm Hg, assumed |
| Visits | high pressure, at home | US\$ 14 a person visited | 5.2 mm Hg, from a trial |
| Less salt | every adult | US\$ 1 an adult | about 1 mm Hg for each gram less, from trials |

</div>
<!--slot-->
Four options. Prices invented, effects partly from trials.
{{% /lectures/table %}}

The visits' figure comes from a trial in Bangladesh, Pakistan and Sri Lanka.
Where community health workers came to the door, pressure fell
5.2 mm Hg more than with usual care. That package also
trained doctors and coordinated care.[^7] The salt figure comes from trials
in which people ate less salt.[^8] That a deal with food makers gets everybody
to eat 1 gram less a day is our assumption.

The course's model also says whom each option would reach and at what yearly
cost.

{{% lectures/walkthrough id="1" %}}
Whom does each option reach, and what does it cost?
<!--slot-->

1.  Free tablets are for those told and not treated. The sketch assumes that about
    half of them start.

    1,781 − 1,419 =
    362, of whom 179 start

2.  Free means free for all on tablets, also those who paid until now.

    (1,419 + 179) × 24 =
    US\$ 38,352

3.  Visits go village by village, poorest first, until the next one no longer
    fits the budget: 82 of the 96 villages. In each,
    they are assumed to reach 8 in 10 of those with
    high pressure.

    4,211 × 14 = US\$ 58,954

4.  Less salt is for every adult.

    20,399 × 1 = US\$ 20,399

{{% lectures/result %}}

All fit under US\$ 60,000 a year. Tablets add
179 people to those treated, visits reach 4,211, less
salt 20,399.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}
<figure id="fig-reach">
<img src="figures/fig-reach-1.svg" alt="Four points and a dashed line at the budget of 60,000 US dollars a year. Carry on as now: nobody, no cost. Free tablets: 179 people, 38,352 dollars. Visits: 4,211 people, 58,954 dollars, just inside the budget. Less salt: 20,399 people, 20,399 dollars, far the highest point." loading="lazy">
<figcaption>Figure 2: People each option would reach, against its cost in a year. The district is simulated, the prices and the budget are invented.</figcaption>
</figure>

It is tempting to read <a href="#fig-reach" class="quarto-xref">Figure 2</a> as saying that less salt helps most, since it
reaches 20,399. A gram less salt lowers a person's pressure by about
1 mm Hg, a visit by
5.2 and a tablet, we assume, by
9. So the count of people reached leaves out how much
each of them gains.

Of the tablet money,
US\$ 34,056 goes to people already on
tablets. It spares their households a bill and adds nobody to the treated. And of
those visited, 3,170 were never told, but the sum charges nothing
for finding them. Somebody would have to measure in every house.

Tablets and salt together would fit under the line. The ministry offered money
for one thing, so mixtures are set aside, for that written reason.

{{% lectures/code %}}

``` r
o <- options_file
rownames(o) <- o$option
```

``` r
tablets <- reach_of("tablets")
visits <- reach_of("visits")
salt <- reach_of("salt")
helped <- c(sum(tablets$helped), sum(visits$helped), sum(salt$helped))
cost <- c(tablets$cost, visits$cost, salt$cost)
villages_seen <- length(unique(people$village[visits$helped]))
untold_seen <- sum(visits$helped & people$told == 0)
```

``` r
dots <- data.frame(
  cost = c(0, cost) / 1000, helped = c(0, helped),
  name = c("Carry on", "Free tablets", "Visits", "Less salt"),
  side = c(0, 0.5, 1.1, -0.1), up = c(-0.4, -0.4, -0.3, 0.5))
dots$label <- paste0(dots$name, "\n", num(dots$helped))
ggplot(dots, aes(cost, helped)) +
  geom_vline(xintercept = settings$budget / 1000,
             linetype = "dashed", colour = "#8a4b00") +
  annotate("text", x = settings$budget / 1000 + 1.5, y = 21000,
           hjust = 0, vjust = 1, label = "budget",
           colour = "#8a4b00") +
  geom_point(size = 4) +
  geom_text(aes(label = label, hjust = side, vjust = up),
            lineheight = 0.9) +
  scale_x_continuous(limits = c(0, 74), breaks = 0:3 * 20) +
  scale_y_continuous(limits = c(0, 23000),
                     labels = function(x) num(x)) +
  labs(x = "Cost in a year (US$ thousand)", y = "People reached")
```

{{% /lectures/code %}}

## Who was not asked

The health officer reads the sentence, the list and the criteria once more. "Who
wrote these?" A few people round one table.

The health committee's minutes for 2023 say that "the village heads were not
invited". The 4,918 never told cannot speak as
patients, since they do not know that they are patients. A villager might say
that the trouble is a lost day's pay, and back we would go to step 1.

Good practice is to write the statement with the people it is about. A statement
makes no choice, yet it can lean towards one. Ours speaks of being told and
under control, which visits and tablets touch directly. Had it spoken of the
salt in the district's pots, another option would look like the natural one. So
a sentence with no solution in it may still favour one.

"Fine," says the director. "Which one?"

"None yet," says the adviser. Carry on as now is cheapest. Tablets, as we
assume, lower pressure most for each person. Visits find the never told, if
finding them is free, and less salt reaches everybody for a dollar a head.

At the foot of the dated page, under the sentence, the criteria and the four
options, you write that no village head and none of those never told had a hand
in it.

[^1]: The words are a heading in the contents of Bardach E, *A Practical
    Guide for Policy Analysis: The Eightfold Path to More Effective Problem
    Solving*, Chatham House and Seven Bridges Press.
    Only the contents were seen.

[^2]: World Health Organization. Hypertension (fact sheet).
    <https://www.who.int/news-room/fact-sheets/detail/hypertension>

[^3]: Card AJ. The problem with "5 whys". *BMJ Quality & Safety*.
    2017;26(8):671-677. <https://doi.org/10.1136/bmjqs-2016-005849>. Seen: the
    summary at <https://psnet.ahrq.gov/issue/problem-5-whys>.

[^4]: Bardach E, Patashnik EM. *A Practical Guide for Policy Analysis: The
    Eightfold Path to More Effective Problem Solving*. 7th ed. CQ Press; 2023.
    Seen: the detailed contents, with the eight steps and the heading "Iterate",
    <https://www6g.senado.gov.br/institucional/biblioteca/arquivo-sumario-publicacao/A/20700>.

[^5]: Roberts MJ, Hsiao W, Berman P, Reich MR. *Getting Health Reform
    Right: A Guide to Improving Performance and Equity*. Oxford University Press;
    2008. <https://doi.org/10.1093/acprof:oso/9780195371505.001.0001>. Read: the
    publisher's summary. The name "control knobs" is also in Hsiao WC (2003),
    *What is a health system? Why should we care?*,
    <https://www.fpzg.unizg.hr/_download/repository/Hsiao2003.pdf>.

[^6]: GBD 2019 Risk Factors Collaborators. Global burden of 87 risk factors in
    204 countries and territories, 1990-2019: a systematic analysis for the
    Global Burden of Disease Study 2019. *Lancet*. 2020;396:1223-1249.
    <https://doi.org/10.1016/S0140-6736(20)30752-2>. The estimate is for high
    systolic pressure, the upper number: 19.2% of all deaths.

[^7]: Jafar TH, Gandhi M, de Silva HA and others. A community-based
    intervention for managing hypertension in rural South Asia. *New England
    Journal of Medicine*. 2020;382:717-726.
    <https://doi.org/10.1056/NEJMoa1911965>

[^8]: He FJ, Li J, MacGregor GA. Effect of longer term modest salt reduction on
    blood pressure: Cochrane systematic review and meta-analysis of randomised
    trials. *BMJ*. 2013;346:f1325. <https://doi.org/10.1136/bmj.f1325>
