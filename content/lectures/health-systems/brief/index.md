---
title: Two Pages for the Minister
description: >-
  A minister has ten minutes, and has spent one on a first page that gave no
  answer. We repair nine pages into two, write our whole brief for a simulated
  district, and say how sure we are, what we do not know and who would gain.
date: 2024-12-28T00:00:00.000Z
weight: 210
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/brief/
  - /lectures/health-system/brief/slide/
params:
  kind: lecture
---


"I read the first page in the lift," says the minister.

The adviser waits, and so do you.

"It says you followed 20,399 people, one at a time, and gave each
of them a fixed lot. Very thorough. What do you want me to do?"

Our answer was there, on page eight.

The ministry had telephoned with money for one thing against high blood
pressure, US\$ 60,000 a year, and
[four options](/lectures/health-systems/whole/) to choose among. They are to carry
on as now, free tablets, nurses and volunteers who visit, and less salt in food.
We tried them on a district of 96 villages, 8 health centres and
20,399 adults, all simulated. The budget and the prices are
invented. The minister has nine minutes left.

{{% lectures/code %}}

``` r
# loads the simulated district and the course's model
source("../files/policy.R", chdir = TRUE)
```

``` r
# As try_option() does it, for seeds 1 to 40, but the run without
# a policy is made only once for each seed.
seeds <- 1:40
now <- lapply(seeds, function(k) follow(0, seed = k))
dead <- function(d, who = TRUE, by = 20) sum(d[who] <= by, na.rm = TRUE)
run <- function(option, s = settings) {
  r <- reach_of(option, s)
  each <- sapply(seeds, function(k) {
    new <- follow(r$drop, s, seed = k)
    gain <- years_lived(new) - years_lived(now[[k]])
    c(deaths = dead(now[[k]]) - dead(new),
      early = dead(now[[k]], by = 10) - dead(new, by = 10),
      years = sum(gain),
      poorest = sum(gain[people$wealth == 1]),
      without = dead(now[[k]], r$helped),
      with = dead(new, r$helped))
  })
  list(cost = r$cost, who = r$helped, helped = sum(r$helped),
       mean = rowMeans(each), each = each["deaths", ])
}
```

``` r
tablets <- run("tablets")
visits <- run("visits")
salt <- run("salt")
without <- mean(sapply(now, dead))
round(c(without = without, tablets = tablets$mean[["deaths"]],
        visits = visits$mean[["deaths"]],
        salt = salt$mean[["deaths"]]))
```

    without tablets  visits    salt 
       4770       4      59      38 

``` r
change <- function(...) modifyList(settings, list(...))
leave <- run("visits", change(reach = 0.4))  # nurses leave
weak <- run("visits", change(visit = 3.2))   # visits work less well
refuse <- run("salt", change(grams = 0.3))   # food makers cut little
double <- run("salt", change(grams = 2))     # they cut twice as much
m <- function(x) x$mean[["deaths"]]
grid <- rbind(
  "As we hope" = c(m(tablets), m(visits), m(salt)),
  "Nurses leave" = c(m(tablets), m(leave), m(salt)),
  "Visits work\nless well" = c(m(tablets), m(weak), m(salt)),
  "Food makers\ncut little" = c(m(tablets), m(visits), m(refuse)),
  "Food makers\ncut twice as much" = c(m(tablets), m(visits), m(double)))
colnames(grid) <- c("Free tablets", "Visits", "Less salt")
round(grid)
```

                                   Free tablets Visits Less salt
    As we hope                                4     59        38
    Nurses leave                              4     37        38
    Visits work\nless well                    4     36        38
    Food makers\ncut little                   4     59        11
    Food makers\ncut twice as much            4     59        76

``` r
strong <- run("visits", change(visit = 7.1))
salt_strong <- run("salt", change(per_gram = 1.53))
nearest <- run("visits", change(first = "nearest"))
served <- unique(people$village[visits$who])
adults <- sum(people$village %in% served)
left_out <- sum(people$high & !people$village %in% served)
unserved <- places[!places$village %in% served, ]
chance <- quantile(visits$each, c(0.1, 0.9))
per1000 <- round(1000 * visits$mean[c("without", "with")] /
                 visits$helped)
# all years of all runs together: single runs of tablets jump about
share <- function(x)
  round(100 * x$mean[["poorest"]] / x$mean[["years"]])
```

{{% /lectures/code %}}

## Nine pages and no answer

Here is how our first version began.

> **1. Introduction.** High blood pressure is a major and growing public health
> challenge worldwide, with far-reaching implications for health systems.
>
> **2. Methods.** We built a dynamic microsimulation of individuals, run with
> forty seeds over a horizon of twenty years.

Nine pages went on like this. The only figure was on page seven.

<figure id="fig-bad">
<img src="figures/fig-bad-1.svg" alt="A cluttered chart titled Figure 7, Results of scenario analysis. Fifteen thin upright bars in red, yellow and green, in five groups called S1 to S5, each with a number to three decimals written up its side. The options are called only Alternative A, B and C." loading="lazy">
<figcaption>Figure 1: The only figure of our first version, with deaths put off by three options in five futures. Simulated district.</figcaption>
</figure>

Nothing in it is wrong. We wrote it in the order in which we worked, and a
minister needs to read that order backwards.

{{% lectures/code %}}

``` r
library(ggplot2)
bad <- data.frame(s = rep(paste0("S", 1:5), 3),
  alt = rep(paste("Alternative", c("A", "B", "C")), each = 5),
  value = as.vector(grid))
ggplot(bad, aes(s, value, fill = alt)) +
  geom_col(position = "dodge", colour = "black") +
  geom_text(aes(label = sprintf("%.3f", value)), angle = 90,
            position = position_dodge(width = 0.9), hjust = -0.1) +
  scale_fill_manual(values = c("#e41a1c", "#ffe119", "#3cb44b")) +
  scale_y_continuous(limits = c(0, 115)) +
  labs(title = "Figure 7. Results of scenario analysis",
       x = "Scenario", y = "Value", fill = NULL)
```

{{% /lectures/code %}}

## What somebody with ten minutes asks

The health officer's table, [twelve columns wide](/lectures/health-systems/agenda/),
was never answered. Since then the officer has watched ministers read. "They ask six things," says the
officer, "and they stop when they have to go."

{{% lectures/table %}}
<div class="table-scroll">

| The minister asks              | So the brief gives   |
|:-------------------------------|:---------------------|
| What is the problem?           | A few numbers        |
| What can I do?                 | The options          |
| What will each bring and cost? | One line for each    |
| How sure are you?              | What could change it |
| Who will be angry?             | Names of groups      |
| What happens on Monday?        | First steps          |

</div>
<!--slot-->
Six questions, in the order of our brief. The advice itself goes on top.
{{% /lectures/table %}}

Such a paper is a **policy brief**. Lavis and
colleagues describe one that gives a pressing problem, the options, what is
known and not known about each, and what it would take to carry them
out.[^1] A reader can stop after one page and still have the message. One
series of briefs, at McMaster University, deliberately recommends nothing. Ours
recommends, because we were asked to.

## Three repairs

**The first repair puts the answer first.** The old title, "A scenario analysis
of options for hypertension", names our work. The new one, "Visit the
poorest villages first, and keep the way to less salt open", is a sentence that
somebody can disagree with. The methods go to the back.

**The second repair turns a number into something a person can picture.** Our
best result is 59 deaths avoided in 20 years, the mean of 40
runs of the model. "Avoided" means
put off beyond the 20 years. A minister cannot tell from that number whether it
is a lot.

{{% lectures/walkthrough id="1" %}}
What are these deaths, seen from a village?
<!--slot-->

1.  Share them over the years. The district has 96 villages.

    59 / 20 = about 3 a year

2.  That is an average. In the first ten years there are more.

    39 in years 1 to 10,
    20 in years 11 to 20

3.  Set them against all deaths, if we carry on as now.

    4,770 / 59 = about 1 death in
    81

4.  Or follow 1,000 of the people who are visited, for 20 years.

    408 die without visits, 394 with them

{{% lectures/result %}}

About 3 a year in 96 villages. No village
will see it by looking.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Nor will the district, which has no twin to compare itself with. Without any
policy, its deaths in 20 years ran from
4,633 to 4,879 in our forty
runs, by chance alone.

The same result can be made to sound larger.

{{% lectures/table %}}
<div class="table-scroll">

| Said as                                     | What it leaves out |
|:--------------------------------------------|:-------------------|
| Visits avoid 55% more deaths than less salt | How many deaths    |
| 59 deaths put off against 38, of 4,770      | Nothing we have    |

</div>
<!--slot-->
Two true ways to say one thing. Simulated district.
{{% /lectures/table %}}

A review of 35 studies found that a relative change, like the first line, is
seen as larger and persuades more than the difference itself. None of the
studies was with people who make policy.[^2] We use the second line, with
whole people out of a stated whole, as in [A Figure for the
Patient](/lectures/data-visualization/audience/).

**The third repair says what we do not know, without hiding behind it.** The
last line of the first version was "Findings are subject to considerable
uncertainty", which fits every study ever written. The repair says how far each
doubt could move the answer, and what would change our advice.

{{% lectures/takeaway %}}

Nine pages with the answer on page eight became two with the answer on top, six
questions taken in the minister's order, and beside each doubt what it would
change.

{{% /lectures/takeaway %}}

## The two pages

------------------------------------------------------------------------

### Visit the poorest villages first, and keep the way to less salt open

*To the minister, from the adviser's office, 28 December 2024. All figures come
from a simulated district with invented prices. The people and their views are
invented too.*

**The problem.** 6,699 of our 20,399 adults
have high blood pressure, which raises the risk of dying. Only about 9 in 100 of
them [have it treated and brought down](/lectures/health-systems/coverage/). Most
have never been told. If we carry on as now, about 4,770 adults die
in the next 20 years, of all causes.

**The options.** There is money for one.

{{% lectures/table %}}
<div class="table-scroll">

| Option                          | US\$ a year | Deaths put off in 20 years |
|:--------------------------------|------------:|---------------------------:|
| Carry on as now                 |           0 |                       none |
| Free tablets, for those told    |      38,352 |                          4 |
| Nurses and volunteers who visit |      58,954 |                         59 |
| Less salt in food               |      20,399 |                         38 |

</div>
<!--slot-->
What each option costs and brings, in the simulated district. Means of 40 runs.
{{% /lectures/table %}}

Counted in years of life gained, visits give 720,
less salt 394 and free tablets
59.

**We recommend** nurses and volunteers who visit, poorest villages first, with
a review after a year. Visits do not win every sum. Less salt costs about a
third as much, and for each dollar it puts off nearly twice as many deaths. But
it leaves most of the money unspent, and how far it goes depends on the food
makers. We advise visits because they held up best in the futures we tried, and
because they reach the poor. The poorest fifth gets 25 of every
100 years of life gained by visits, 22 by less salt and
14 by free tablets. Visit the nearest villages first instead,
and it gets 15.

<figure id="fig-futures">
<img src="figures/fig-futures-1.svg" alt="A dot chart of five futures. Free tablets put off 4 deaths in all five. Visits and less salt: as we hope 59 and 38; nurses leave 37 and 38; visits work less well 36 and 38; food makers cut little 59 and 11; food makers cut twice as much 59 and 76." loading="lazy">
<figcaption>Figure 2: Deaths put off in 20 years. Visits are ahead of less salt, or about level, in four futures of five. Simulated district, average of 40 runs.</figcaption>
</figure>

**How sure we are.** Fairly sure that free tablets alone would do little. Much
less sure that visits beat less salt. The effect of visits comes from a trial in
South Asia that lasted two years;[^3] we assume that it lasts twenty. Across
the trial's plausible range, visits put off 36 to
81 deaths. On the most hopeful reading of the salt trials,
less salt puts off 60, as many as visits. Chance alone
puts visits between 48 and 69 in 8 runs
of 10.

**What it takes.** US\$ 58,954 of the 60,000, every year, and
[on time](/lectures/health-systems/money/). Visitors in
82 villages, to reach 4,211 people with high
blood pressure. **One large cost is missing from the price**, which is finding
those people. 3,170 of them have never been
told, so somebody must measure in every house, among up to 16,809
adults. Our sum charges nothing for this. [If it adds more than about US\$ 5 a
year](/lectures/health-systems/robust/) for each person visited, less salt holds
up best across the futures. A rule that looks only at each option's poorest
result would still pick visits.

**Who will object.** The 14 richest villages, all within
5 km of a health centre, get no visits.
1,401 adults with high blood pressure live there. The finance office
dislikes a bill that returns every year. Doctors may want care led by doctors.
The tablet supplier loses a contract. Food makers will object if we later turn
to salt.

**We do not know** whether enough nurses and volunteers can be found, whether
people will open the door, how long the effect lasts, or what finding people
costs. We counted only deaths and years of life, not strokes survived, people's
own time or harm from treatment.

**We change our advice if**, a year after the first visit:

- finding and visiting one person costs more than about US\$ 19 a year (we
  counted US\$ 14, with nothing for finding);
- visitors reach fewer than half of those with high blood pressure in their
  villages (we assumed 8 in 10; at 4 in 10, visits and salt draw level);
- blood pressure falls by less than about 3 mm Hg more among the visited than
  in villages still waiting;
- food makers agree to a cut, and measurement shows that people eat more than
  about 1.6 g less salt a day.

In the first case we stop widening and plan the next money for salt. In the next
two we look again. In the last we move the money to salt.

**On Monday.** The provincial health office lists the villages, poorest first,
and asks who can visit. We write the four rules above into the decision. Visits
start in waves; before the first, pressure is measured in a sample of villages,
including some that must wait. Somebody tells the
14 villages why. Somebody telephones the food makers.

**Who wrote this, who paid, who gains.** The adviser's office, in its ordinary
working time. Nobody who sells tablets, salt or visits paid for it. The
provincial health office, which would run the visits and prefers them, checked
the figures. If you accept, the poorest villages gain, and so do those paid to
visit.

------------------------------------------------------------------------

Back pages hold the model, the sources and the runs.

{{% lectures/deeper %}}
Why 59 here and 61 elsewhere
<!--slot-->

The [chapter on futures](/lectures/health-systems/robust/) ran each future 10
times; this brief runs each 40 times, so that its figure and its table agree.
The difference is chance. What we lose in a future by not having chosen its best
option is the **regret**. Its largest value over the five futures, in deaths:

Free tablets 72, visits 17, less salt
48. "Held up best" means this and no more: the smallest worst
regret, among five futures that we chose.

{{% lectures/code %}}

``` r
# best in each future, less what each option gives there
worst <- apply(apply(grid, 1, max) - grid, 2, max)
round(worst)
```

    Free tablets       Visits    Less salt 
              72           17           48 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

One more sum is there for the finance office.

{{% lectures/deeper %}}
The sum for each dollar
<!--slot-->

For each US\$ 1,000 spent in a year, visits put off
1.0 deaths over 20 years and less salt
1.9. A year of life costs about
US\$ 1,638 by visits and US\$ 1,035 by less
salt, with invented prices, the same every year and not discounted. If the
question were "what buys most for a dollar", the answer would be salt. The
question was what to do with this money. The salt sum cannot use the rest of it,
because in our model the cut in salt is set by what the food makers do, not by
what we pay.

{{% lectures/code %}}

``` r
per <- function(x) c(
  deaths_per_1000_dollars = m(x) / (x$cost / 1000),
  dollars_per_year_of_life = 20 * x$cost / x$mean[["years"]])
round(rbind(visits = per(visits), salt = per(salt)), 1)
```

           deaths_per_1000_dollars dollars_per_year_of_life
    visits                     1.0                   1637.9
    salt                       1.9                   1034.8

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
opts <- colnames(grid)
dots <- data.frame(
  future = rep(rownames(grid), 3),
  option = factor(rep(opts, each = 5), opts),
  deaths = as.vector(grid))
# visits a little above the line, salt a little below, so both show
dots$y <- 6 - rep(1:5, 3) + rep(c(0, 0.17, -0.17), each = 5)
ggplot(dots, aes(deaths, y, colour = option, shape = option)) +
  geom_point(size = 3.5) +
  geom_text(aes(label = round(deaths)), hjust = -0.6,
            show.legend = FALSE) +
  scale_colour_manual(values = c("#484d54", "#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(15, 16, 17)) +
  scale_y_continuous(breaks = 5:1, labels = rownames(grid),
                     limits = c(0.6, 5.4)) +
  scale_x_continuous(limits = c(0, 90)) +
  labs(x = "Deaths put off in 20 years", y = NULL,
       colour = NULL, shape = NULL)
```

{{% lectures/then %}}
Why 59 here and 61 elsewhere
{{% /lectures/then %}}
{{% lectures/then %}}
The sum for each dollar
{{% /lectures/then %}}
{{% /lectures/code %}}

## Five sentences for the villages

The people who will open their doors get five sentences.

> There is money here for one new thing against high blood pressure, which can
> do harm without being felt. We advise sending nurses and volunteers to
> homes to measure it, starting in the poorest villages. We expect this to delay
> a few deaths each year in the whole district, so do not expect to see it in
> one village. Some villages near the health centres will not be visited, and we
> are not certain that visits will work here as they did elsewhere. We will look
> again after a year, and you can tell your health centre what you have seen.

None of them needs a table, and "a few" means 3.

## Then people talk

Lavis and colleagues suggest a **policy dialogue**. The brief goes out
beforehand, those who would do the work or feel it talk it over, nobody is
quoted by name outside the room, and nobody has to agree.[^4]

Ours is short. "Every year?" asks the finance office. "Every year." The health
officer asks who will measure the people in the far villages, since nobody from
there is in the room. "Not me," says a nurse from a far centre, "unless somebody
takes something off my day." The nurse's condition goes into Monday's list.

"Are you telling me," asks the minister, "or selling me?" Pielke separates the
**issue advocate**, who works to narrow the choice, from the **honest broker**,
who works to widen it or at least to make it clear.[^5] Our table tries to
be the broker. Our advice narrows. So we print beside it what speaks against
it, salt's better price first, and the choice stays with those who answer for
it.

{{% lectures/deeper %}}
What a brief cannot do
<!--slot-->

In a room like ours evidence is one voice among several. Cairney and Oliver argue that nobody who makes
policy can weigh everything, so people lean on shortcuts, beliefs and feelings
among them, and evidence stands beside other knowledge and values.[^6]

A short brief can still mislead by what it drops or how it rounds. Ours says
what it did not count and rounds nothing towards its advice. A brief cannot make
anybody act either. A review found that summaries of
research are probably easier to understand than full reviews, and that it is
unclear whether they get more of the evidence used in decisions.[^7]

{{% /lectures/deeper %}}

The adviser cuts one adjective and sends the two pages upstairs. The minister
reads them and turns back to the line about the villages left out. "The council
votes next week."

[^1]: Lavis JN, Permanand G, Oxman AD, Lewin S, Fretheim A. SUPPORT Tools for
    evidence-informed health Policymaking (STP) 13: preparing and using policy
    briefs to support evidence-informed policymaking. *Health Research Policy and
    Systems*. 2009;7(Suppl 1):S13. <https://doi.org/10.1186/1478-4505-7-S1-S13>

[^2]: Akl EA, Oxman AD, Herrin J and others. Using alternative statistical
    formats for presenting risks and risk reductions. *Cochrane Database of
    Systematic Reviews*. 2011;CD006776.
    <https://doi.org/10.1002/14651858.CD006776.pub2>

[^3]: Jafar TH, Gandhi M, de Silva HA and others. A community-based
    intervention for managing hypertension in rural South Asia. *New England
    Journal of Medicine*. 2020;382:717-726.
    <https://doi.org/10.1056/NEJMoa1911965>

[^4]: Lavis JN, Boyko JA, Oxman AD, Lewin S, Fretheim A. SUPPORT Tools for
    evidence-informed health Policymaking (STP) 14: organising and using policy
    dialogues to support evidence-informed policymaking. *Health Research Policy
    and Systems*. 2009;7(Suppl 1):S14.
    <https://doi.org/10.1186/1478-4505-7-S1-S14>

[^5]: Pielke R Jr. Honest broker, part I. *Prometheus*, 12 April 2005.
    <https://sciencepolicy.colorado.edu/pro_archive/prometheus/index5916.html?p=3453>.
    The idea is developed in *The Honest Broker*, Cambridge University Press,
    2007. <https://doi.org/10.1017/CBO9780511818110>

[^6]: Cairney P, Oliver K. Evidence-based policymaking is not like
    evidence-based medicine, so how far should you go to bridge the divide
    between evidence and policy? *Health Research Policy and Systems*.
    2017;15:35. <https://doi.org/10.1186/s12961-017-0192-x>

[^7]: Petkovic J, Welch V, Jacob MH and others. The effectiveness of
    evidence summaries on health policymakers and health system managers use of
    evidence from systematic reviews: a systematic review. *Implementation
    Science*. 2016;11:162. <https://doi.org/10.1186/s13012-016-0530-3>
