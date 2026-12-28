---
title: The Law on the Shelf
description: >-
  A plan for blood pressure turns up, still in its wrapper. Is it a policy? We
  ask what is written, paid for and done, what a government can do to take salt
  out of food, and follow Scotland's minimum price for alcohol through two
  bills, the courts and a second vote.
date: 2024-06-15T00:00:00.000Z
weight: 70
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/policy/
  - /lectures/health-system/policy/slide/
params:
  kind: lecture
---


"Good news," says the adviser, and puts a parcel on the table. It is the
province's *Plan for High Blood Pressure*, from last time, still in its wrapper.
"We already have a policy."

The director is pleased: a policy that exists needs no new money. The
health officer turns the parcel over. "Have the health centres seen it?" Nobody
at the table can say.

Before you say what to buy with the ministry's money, you have to know what the
province does now. [The last chapter](/lectures/health-systems/feedback/) showed
how a system pushes back. Somebody still has to push it, and a parcel pushes
nothing.

The province, its plan and everything in the plan are **invented**.

## Written, paid for, done

The adviser unwraps the parcel. It makes six promises, all with firm verbs. The
health officer asks two more questions of each. Is there money for it in this
year's budget? Does anybody do it on an ordinary Monday?

{{% lectures/table %}}
<div class="table-scroll">

| Promise in the plan         | Money |  Done   |
|:----------------------------|:-----:|:-------:|
| Tablets at every centre     |  yes  |   yes   |
| Measure every adult         |  no   | in part |
| Posters about salt          |  yes  |   no    |
| Visits to people at home    |  no   |   no    |
| Less salt, with food makers |  no   |   no    |
| Yearly progress report      |  no   |   no    |

</div>
<!--slot-->
Invented: the province's plan against its budget and its desks.
{{% /lectures/table %}}
{{% lectures/walkthrough id="1" %}}
How much of the plan is happening?
<!--slot-->

1.  Count the promises on paper.

    6

2.  Count those with money in the budget: tablets and posters.

    2

3.  Count those done at the desk, even in part: tablets and measuring.

    2

4.  Count those with money that are also done in full.

    1

{{% lectures/result %}}

1 promise out of 6 is written, paid for and done.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Two rows are odd. The posters were paid for, printed and left in their boxes. Blood pressure does get measured, though no money says so
and not for every adult: a nurse takes it when somebody comes in with something
else and there is time.

What happens at the desk is the policy that patients meet, and
[The Nurse Decides](/lectures/health-systems/implementation/) is about that.

Now the salt. Nobody telephoned the food makers, so the bakers decide how much
goes into the bread, and the government lets that stand. Among the four options
this course will weigh, that is called **carry on as now**.

One definition of health **policy** takes all this in: "courses of action
(and inaction)" that affect the institutions, services and money of a health
system.[^1] Whether an inaction was chosen or forgotten is worth finding
out. The salt in the bread is the same either way.

{{% lectures/takeaway %}}

To find a policy, read the paper, then the budget, then watch the desk. Note what
nobody is doing.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
plan <- data.frame(   # invented, like the plan
  promise = c("Tablets at every centre", "Measure every adult",
              "Posters about salt", "Visits to people at home",
              "Less salt, with food makers", "Yearly progress report"),
  paid = c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE),
  done = c("yes", "in part", "no", "no", "no", "no"))
written <- nrow(plan)
paid <- sum(plan$paid)
done <- sum(plan$done != "no")
both <- sum(plan$paid & plan$done == "yes")
```

{{% /lectures/code %}}

## Six ways to take salt out of bread

"Make a law," says the director. "Unpack the posters," says the doctor. The
adviser says each has grabbed the first tool in the box.

A government's tools are called **policy instruments**. It can inform people,
provide something itself, pay, tax or forbid. It can **nudge**, which means
changing what happens when nobody chooses anything. Or it can do nothing and
keep watch.

<a href="#fig-ladder" class="quarto-xref">Figure 1</a> puts them to work on one goal, less salt, in the order of the
**intervention ladder** of the Nuffield Council on Bioethics, a British body. It
sorts measures by how much they leave people free.[^2]

<figure id="fig-ladder">
<img src="figures/fig-ladder-1.svg" alt="Seven boxes stacked like a ladder. From the bottom: do nothing, only measure the salt in bread; inform, a label on the loaf; provide, cooking classes that use little salt; nudge, the usual loaf has less salt; pay, help bakers change recipes; tax, a tax on very salty food; forbid, a legal limit on salt in bread. Higher boxes leave people less free." loading="lazy">
<figcaption>Figure 1: Seven things a government can do about salt, on a ladder by the freedom they leave. The examples are invented and their placing is ours. The ladder’s top rung, ending all choice, is left off.</figcaption>
</figure>

The higher the rung, the stronger the reason has to be, says the council. The
bottom rung needs one too, since deciding to do nothing "is itself a value
judgement".

It is easy to read the ladder as a scale of strength. It sorts by the choice
that people keep and nothing else. It does not say how much salt comes out, what
that costs or who pays. A legal limit that no inspector checks may remove less
than a new recipe that every baker follows. The course's salt option, agreed
with the food makers, sits mostly on the nudge rung: the same loaf, with less in
it.

{{% lectures/code %}}

``` r
library(ggplot2)
ladder <- data.frame(
  rung = 1:7,
  tool = c("Do nothing", "Inform", "Provide", "Nudge",
           "Pay", "Tax", "Forbid"),
  example = c("only measure the salt in bread",
              "a label on every loaf",
              "cooking classes with less salt",
              "the usual loaf has less salt",
              "help bakers to change recipes",
              "a tax on very salty food",
              "a legal limit on salt in bread"))
ggplot(ladder, aes(0, rung)) +
  geom_tile(width = 1, height = 0.86, fill = "#0f7981",
            alpha = 0.12, colour = "#0f7981") +
  geom_text(aes(x = -0.46, label = tool), hjust = 0,
            fontface = "bold") +
  geom_text(aes(x = -0.17, label = example), hjust = 0) +
  scale_x_continuous(limits = c(-0.5, 0.5), expand = c(0, 0)) +
  labs(x = NULL, y = "Higher rung, less free") +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## A law on a real shelf

The adviser would rather look at a real law that did get out of its wrapper.

Scotland is part of the United Kingdom and has its own parliament, which makes
health law. In 2007 deaths caused only by alcohol ran at
25.5 for each 100,000 people in Scotland and 10.6 in England,
after allowing for age.[^3] That year a new government, of the Scottish
National Party, announced a **minimum price** for alcohol.[^4]

A shop or bar may not sell a drink below a set sum for each **unit** of alcohol in it,
and a unit is 10 millilitres of pure alcohol.[^5]

{{% lectures/walkthrough id="2" %}}
What is the lowest price of a bottle of wine?
<!--slot-->

1.  A bottle holds 0.75 litres at 12.5%. Its units are the strength in per cent
    times the litres.

    12.5 × 0.75 = 9.375 units

2.  Multiply by 50 pence a unit. A till works in whole pennies, so round up.

    9.375 × £0.50 = £4.69

3.  Do the same with 65 pence.

    9.375 × £0.65 = £6.10

{{% lectures/result %}}

The floor under this bottle is £4.69 at 50 pence a
unit, and £6.10 at 65.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
units <- function(percent, litres) percent * litres
# Round up: the price may not be below the sum.
floor_price <- function(u, per_unit)
  ceiling(round(u * per_unit * 100, 6)) / 100
wine <- units(12.5, 0.75)
cider <- units(6, 2)
spirits <- units(37.5, 0.7)
floor_price(c(wine, cider, spirits), 0.50)
```

    [1]  4.69  6.00 13.13

``` r
floor_price(c(wine, cider, spirits), 0.65)
```

    [1]  6.10  7.80 17.07

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

For two litres of strong cider at 6% the floor goes from
£6.00 to £7.80.
A bottle already dearer than its floor is not touched. What a buyer now pays
extra is not a tax: it goes to the seller.

Announcing all this was the easy part. A bill came to parliament in November
2009. It passed a year later with other measures, and without the
price.[^6] A second try passed with it on 24 May 2012. Then the Scotch
Whisky Association and two European trade bodies went to court, and the
ministers promised to set no price until the case was over.[^7]

<figure id="fig-time">
<img src="figures/fig-time-1.svg" alt="A time line running downwards from 2007 to 2024 with nine numbered events. 1, 2007, announced. 2, November 2009, first bill. 3, November 2010, passed without the price. 4, May 2012, passed with the price. 5, November 2017, last court says yes. 6, May 2018, in force at 50 pence. 7, June 2023, evaluation published. 8, April 2024, voted to keep it and raise it. 9, September 2024, 65 pence due, not yet in force. The years from 2012 to 2018 are shaded." loading="lazy">
<figcaption>Figure 2: Scotland’s minimum price, to 15 June 2024. In the shaded years the law had passed and no bottle was priced by it. The open point is decided and still to come.</figcaption>
</figure>
{{% lectures/walkthrough id="3" %}}
How long did the law lie on the shelf?
<!--slot-->

1.  Count the days from the parliament's yes, 24 May 2012, to 1 May 2018.

    2,168 days

2.  Divide by the days in a year.

    2,168 / 365.25 = 5.9

3.  Count from the last court, 15 November 2017, to 1 May 2018.

    167

{{% lectures/result %}}

The law waited 5.9 years, and 167 days of
that came after the courts had finished.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
passed <- as.Date("2012-05-24")    # second Act passed
court <- as.Date("2017-11-15")     # Supreme Court rules
force <- as.Date("2018-05-01")     # first day at 50p
shelf_days <- as.numeric(force - passed)
after_days <- as.numeric(force - court)
c(days = shelf_days, years = round(shelf_days / 365.25, 1),
  after_court = after_days)
```

           days       years after_court 
         2168.0         5.9       167.0 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

In between, was it a policy? It was decided, in all due form, and no bottle cost a
penny more. It was on paper and not at the till.

The 65 pence are in that state today. In April 2024 the parliament voted for
them, 88 to 28,[^8] and they are due on 30 September.[^9] On 15 June 2024
the shelf in the shop still works from 50.

{{% lectures/code %}}

``` r
deaths <- read.csv("../files/scotland.csv")  # real
rate07 <- function(p) deaths$rate[deaths$place == p &
                                  deaths$year == 2007]
scot <- rate07("Scotland")
engl <- rate07("England")
```

{{% lectures/then %}}
What is the lowest price of a bottle of wine?
{{% /lectures/then %}}

``` r
when <- as.Date(c("2007-07-01", "2009-11-25", "2010-11-10",
                  "2012-05-24", "2017-11-15", "2018-05-01",
                  "2023-06-27", "2024-04-17", "2024-09-30"))
year <- function(d) 1970 + as.numeric(d) / 365.25
events <- data.frame(
  step = 1:9, at = year(when),
  text = c("2007: announced", "Nov 2009: first bill",
           "Nov 2010: passed without it",
           "May 2012: passed with it",
           "Nov 2017: last court says yes",
           "May 2018: in force, 50p",
           "Jun 2023: evaluation",
           "Apr 2024: keep it, raise it",
           "Sep 2024: 65p (not yet)"),
  # Labels pushed apart where events crowd.
  lab = c(2007.3, 2009.1, 2010.8, 2012.5, 2016.5, 2018.3,
          2022.1, 2023.8, 2025.5),
  done = c(rep(TRUE, 8), FALSE))
shelf <- year(as.Date(c("2012-05-24", "2018-05-01")))
ggplot(events) +
  annotate("rect", xmin = 0, xmax = 1, ymin = shelf[1],
           ymax = shelf[2], fill = "#8a4b00", alpha = 0.12) +
  annotate("text", x = 0.55, y = 2014.7, label = "on the shelf",
           colour = "#8a4b00", fontface = "bold") +
  annotate("segment", x = 0.08, xend = 0.08, y = 2007.5,
           yend = 2024.75, colour = "#484d54") +
  geom_segment(aes(x = 0.08, y = at, xend = 0.17, yend = lab),
               colour = "#484d54") +
  geom_point(aes(0.08, at, shape = done), size = 3) +
  geom_text(aes(0.19, lab, label = paste0(step, ".  ", text)),
            hjust = 0) +
  scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 1)) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_y_reverse(breaks = seq(2008, 2024, 4)) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none", axis.text.x = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
How long did the law lie on the shelf?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The circle Scotland did not follow

The director draws a circle: a problem gets attention, a policy is written and
decided, carried out, evaluated, and round we go. This is the **policy cycle**.

<a href="#fig-path" class="quarto-xref">Figure 3</a> follows Scotland through those four jobs, with the numbers of
<a href="#fig-time" class="quarto-xref">Figure 2</a>. A textbook case would climb one step at a time, from the second line
to the top.

<figure id="fig-path">
<img src="figures/fig-path-1.svg" alt="A line joining nine numbered events across five levels: in court, getting attention, writing and deciding, carrying out, evaluating. It starts at attention, stays at writing and deciding for three events, drops to court, climbs to carrying out and evaluating, falls back to deciding, and ends at carrying out, which is still to come." loading="lazy">
<figcaption>Figure 3: Scotland’s path through the four jobs of the policy cycle, plus one the drawing lacks. Where we put each event is our own reading.</figcaption>
</figure>

The line stays long at the drafting table and leaves the drawing for years in
court. After the evaluation it goes back to a vote, because the law was written
to end unless somebody voted for it.

The circle has been criticised for supposing a straight road that does not exist,
for sharp borders between stages that blur in practice, and for explaining
nothing.[^10] It remains a fair list of jobs. Few real cases do them in
that order.

{{% lectures/deeper %}}
The road through the courts
<!--slot-->

A first Scottish court rejected the challenge in 2013. On appeal, the judges put
questions to the Court of Justice of the European Union, which answered in
December 2015. The Scottish appeal court then dismissed the appeal in October
2016, and the United Kingdom's Supreme Court did the same on 15 November
2017.

The main quarrel was whether a tax could do the same job while disturbing trade
between countries less. The Supreme Court held that a tax would also raise the
price of dearer drink, and so burden people the measure was not aimed at.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
jobs <- c("in court", "attention", "writing and\ndeciding",
          "carrying\nout", "evaluating")
path <- data.frame(step = 1:9,
  job = c(2, 3, 3, 3, 1, 4, 5, 3, 4),
  done = c(rep(TRUE, 8), FALSE))
ggplot(path, aes(step, job)) +
  geom_hline(yintercept = 1.5, linetype = "dashed",
             colour = "#8a4b00") +
  geom_line(colour = "#0f7981", linewidth = 0.9) +
  geom_point(size = 7) +
  geom_point(data = subset(path, !done), size = 7, shape = 21,
             fill = "white", colour = "#0f7981") +
  geom_text(aes(label = step, colour = done),
            fontface = "bold") +
  annotate("text", x = 9.3, y = 1.2, hjust = 1,
           label = "not in the circle", colour = "#8a4b00") +
  scale_colour_manual(values = c("TRUE" = "white",
                                 "FALSE" = "#0f7981")) +
  scale_x_continuous(breaks = 1:9) +
  scale_y_continuous(breaks = 1:5, labels = jobs,
                     limits = c(0.8, 5.3)) +
  labs(x = "Event", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## Four questions instead of a circle

To explain what happened we need something that does not care about order. Walt
and Gilson complained in 1994 that work on health reform attended to what a
reform said, and neglected who, how and in what setting.[^11] Their answer
is the **policy triangle** of <a href="#fig-triangle" class="quarto-xref">Figure 4</a>.

<figure id="fig-triangle">
<img src="figures/fig-triangle-1.svg" alt="A triangle. At the top corner, content: what it says. At the lower left, context: the setting. At the lower right, process: how it moved. In the middle, actors: who." loading="lazy">
<figcaption>Figure 4: The policy triangle, after Walt and Gilson (1994). The people stand in the middle, because they act on all three corners.</figcaption>
</figure>

**Content** is what the policy says. Here it is a floor under the price of each
unit, set by ministers with the parliament's approval, a report after five years,
and an end after six unless the parliament voted to go on.[^12] Such an end
date is called a **sunset clause**.

**Context** is the setting nobody chose for the occasion. The death rates were
one part. The Scottish parliament had no power to tax alcohol,[^13] though it
could set the terms of a licence to sell it. European trade law applied. The
government lacked a majority of seats until 2011, and then won one.[^14] By
2024 people were arguing about the cost of living.

**Process** is how it moved: a plan to change licence rules, objections, a bill,
a second bill, courts, shops, evaluation, a public consultation and two votes.
Along the way researchers in Sheffield modelled the price on computers. Their
forecast of 2016, made while the courts were still busy, gave 3.5% less alcohol
drunk at 50 pence and 58 fewer deaths in the first year.[^15]

**Actors** are the people and bodies with a hand in it: government and opposition
parties, the drinks trade, judges, researchers, health campaigners, shops and
drinkers. In the vote on the price all 28 against were from one party, the
Conservatives.

The critics deserve their point in their own terms. They call the floor a blunt
tool, which costs moderate drinkers and people with little money, and does little
for the heaviest drinkers. After the evaluation they added that its claim about
deaths leaned on one uncertain study.[^16]

That evaluation, by Public Health Scotland, which the Scottish government funds,
concluded that overall the price had done health good. It also found little sign
that people dependent on alcohol drank less, and some of them spent less on
food.[^17] How far a forecast and an evaluation can be trusted is the business
of [The Forecast and the Facts](/lectures/health-systems/trust/).

{{% lectures/deeper %}}
What the evaluation could compare
<!--slot-->

Nobody can watch Scotland both with and without the price. The studies looked for
the next best thing, a place without the policy to set beside it, such as England
or a part of it. The parliament's briefing counts 40 studies in the final report,
of which 8 looked at health. Some were done for Public Health Scotland and some
by others, and the report says that members of the evaluation team had written a
number of them.

{{% /lectures/deeper %}}

Four filled corners are still only a list. An explanation says how one pushed
another. In our reading, a price floor (content) touched trade between countries,
so a trade body (actor) could challenge it under European law (context), and the
case took years (process). Another reader may draw other arrows, and has to show
the evidence for them.

{{% lectures/code %}}

``` r
corner <- data.frame(x = c(0, -1, 1), y = c(1.5, 0, 0))
words <- data.frame(
  x = c(0, -1, 1, 0), y = c(1.82, -0.3, -0.3, 0.55),
  label = c("Content\nwhat it says", "Context\nthe setting",
            "Process\nhow it moved", "Actors\nwho"))
ggplot(words, aes(x, y)) +
  geom_polygon(data = corner, fill = "#0f7981", alpha = 0.12,
               colour = "#0f7981") +
  geom_text(aes(label = label), lineheight = 0.95,
            fontface = "bold") +
  scale_x_continuous(limits = c(-1.5, 1.5)) +
  scale_y_continuous(limits = c(-0.55, 2.05)) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Looking back and looking ahead

"So we know how Scotland did it," says the director. "Do the same with salt."

You have been doing **analysis of policy**, which asks why it happened like this.
The adviser is paid for **analysis for policy**, which asks what we should do.
One review of studies from poorer and middle income countries found most to be of
the first kind.[^18]

<div class="table-scroll">

|       | Analysis of policy | Analysis for policy         |
|-------|--------------------|-----------------------------|
| Asks  | Why did it happen? | What should we do?          |
| Looks | back               | ahead                       |
| Here  | Scotland's price   | our salt and blood pressure |

</div>

The rest of this course has both, starting with the reasons:
[why a problem gets attention](/lectures/health-systems/agenda/) and
[who can stop a good plan](/lectures/health-systems/actors/). Advice follows, from
[the right problem](/lectures/health-systems/problem/) to
[two pages for the minister](/lectures/health-systems/brief/).

The triangle also works facing forward, as a list of things to find out. Pointed
at the salt promise it asks what exactly, in what setting, by what steps and with
whom. Today you cannot fill one corner with confidence.

The doctor has been reading the parcel. "This is not a bad plan," says the
doctor. "It has lain here for years. What makes somebody pick one up?" That is
[Why Now?](/lectures/health-systems/agenda/)

[^1]: The definition is by Buse, Mays and Walt (2005), quoted in Walt G,
    Shiffman J, Schneider H, et al. (2008). 'Doing' health policy analysis.
    *Health Policy and Planning*. <https://doi.org/10.1093/heapol/czn024>

[^2]: Nuffield Council on Bioethics (2007). *Public health: ethical
    issues*, paragraphs 3.37 and 3.38.
    <https://cdn.nuffieldbioethics.org/wp-content/uploads/Public-health-ethical-issues.pdf>

[^3]: Office for National Statistics. Alcohol-specific deaths in the United
    Kingdom, registrations to 2021. Open Government Licence v3.0.
    <https://www.ons.gov.uk/peoplepopulationandcommunity/healthandsocialcare/causesofdeath/datasets/alcoholspecificdeathsintheukmaindataset>

[^4]: Robson K, Scottish Parliament Information Centre (12 April 2024). *The
    Alcohol (Minimum Pricing) (Scotland) Act 2012 (Continuation) Order 2024*, SB
    24-17: background.
    <https://www.parliament.scot/chamber-and-committees/research-prepared-for-parliament/research-briefings/2024/4/12/2417>

[^5]: Explanatory notes to the Alcohol (Minimum Pricing) (Scotland) Act 2012,
    which give the sum and worked examples.
    <https://www.legislation.gov.uk/asp/2012/4/notes>

[^6]: Alcohol etc. (Scotland) Act 2010, passed on 10 November 2010.
    <https://www.legislation.gov.uk/asp/2010/18/introduction>

[^7]: *Scotch Whisky Association and others v The Lord Advocate and another*
    &#91;2017&#93; UKSC 76, paragraphs 1, 2 and 63.
    <https://caselaw.nationalarchives.gov.uk/uksc/2017/76>

[^8]: Scottish Parliament, motion S6M-12872, 17 April 2024.
    <https://www.parliament.scot/chamber-and-committees/votes-and-motions/S6M-12872>

[^9]: The Alcohol (Minimum Price per Unit) (Scotland) Amendment Order 2024.
    <https://www.legislation.gov.uk/ssi/2024/128/made>

[^10]: Walt and others (2008), on the "stages heuristic", citing Sabatier
    (2007).

[^11]: Walt G, Gilson L (1994). Reforming the health sector in developing
    countries: the central role of policy analysis. *Health Policy and Planning*.
    <https://doi.org/10.1093/heapol/9.4.353> We read the abstract.

[^12]: Alcohol (Minimum Pricing) (Scotland) Act 2012.
    <https://www.legislation.gov.uk/asp/2012/4>

[^13]: The same judgment, paragraph 41.

[^14]: McHarg A (9 May 2011). SNP wins overall majority in Holyrood. *UK
    Constitutional Law Association*.
    <https://ukconstitutionallaw.org/2011/05/09/snp_wins_majorit/>

[^15]: Angus C, Holmes J, Pryce R, Meier P, Brennan A (April 2016).
    *Model-based appraisal of the comparative impact of Minimum Unit Pricing and
    taxation policies in Scotland*. University of Sheffield.
    <https://www.sheffield.ac.uk/media/10380/download>

[^16]: The briefing above, its summary of the responses to the evaluation and
    of the debate.

[^17]: Public Health Scotland (June 2023). *Evaluating the impact of minimum
    unit pricing for alcohol in Scotland: Final report*.
    <https://publichealthscotland.scot/media/20366/evaluating-the-impact-of-minimum-unit-pricing-for-alcohol-in-scotland-final-report.pdf>

[^18]: Gilson L, Raphaely N (2008). The terrain of health policy analysis in
    low and middle income countries. *Health Policy and Planning*.
    <https://doi.org/10.1093/heapol/czn019>
