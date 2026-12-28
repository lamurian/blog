---
title: Good Enough in Every Future
description: >-
  Nobody can say whether the nurses will stay or the food makers will help, and
  the people at the table do not agree on the odds. We open five futures of a
  simulated district, ask which choice is never a disaster, and write down what
  would make us change it.
date: 2024-12-14T00:00:00.000Z
weight: 190
tags:
  - health-policy
  - r
math: true
aliases:
  - /lectures/health-system/robust/
  - /lectures/health-system/robust/slide/
params:
  kind: lecture
---


The adviser comes in with five envelopes and lays them in a row.

"What is in them?" asks the director.

"Five futures. We will live in one."

"Which one?"

"It does not say on the envelope."

We are still [answering the ministry's call](/lectures/health-systems/whole/)
about high blood pressure in our simulated district of 20,399 adults. The
US\$ 60,000 a year and the prices are invented. The options are **carry on as
now**, **free tablets**, **nurses and volunteers who visit** people at home and
**less salt in food**, worked out with the makers. No model can say whether nurses will stay in far villages, or what
the food makers will be willing to do in three years.

{{% lectures/code %}}

``` r
# loads the simulated district and the course's model
source("../files/policy.R", chdir = TRUE)

# deaths avoided in ten runs of one option under one set of settings
runs <- function(option, s = settings)
  sapply(1:10, function(seed) try_option(option, s, seed)$deaths)
# the usual settings with something changed
change <- function(...) modifyList(settings, list(...))
```

``` r
# run again only what a future changes
tab <- runs("tablets")
vis <- runs("visits")
vis_leave <- runs("visits", change(reach = 0.4))
vis_weak <- runs("visits", change(visit = 3.2))
salt <- runs("salt")
salt_refuse <- runs("salt", change(grams = 0.3))
salt_double <- runs("salt", change(grams = 2))

futures <- c("As hoped", "Nurses leave", "Makers refuse",
             "Makers do twice as much", "Visits work less well")
by_run <- list(
  "Free tablets" = cbind(tab, tab, tab, tab, tab),
  "Visits" = cbind(vis, vis_leave, vis, vis, vis_weak),
  "Less salt" = cbind(salt, salt, salt_refuse, salt_double, salt))
deaths <- sapply(by_run, colMeans) # means of the ten runs
rownames(deaths) <- futures
round(deaths, 1)
```

                            Free tablets Visits Less salt
    As hoped                         4.2   61.3      37.9
    Nurses leave                     4.2   39.0      37.9
    Makers refuse                    4.2   61.3      10.6
    Makers do twice as much          4.2   61.3      76.7
    Visits work less well            4.2   37.8      37.9

{{% /lectures/code %}}

## A die and a food maker

Throw a die. Nobody knows what will come up, yet all agree that each face has one
chance in six. With odds like these we can weigh each result by its chance, and
this is **risk**.

Now ask the table for the chance that the makers put much less salt in their
food. The director says they will. The health officer doubts it and says one
chance in ten. The doctor will not give a number. Nobody is being careless, since
the makers have not made up their own minds. When the experts do not know, or the
parties to a decision cannot agree, writers speak of **deep
uncertainty**.[^1]

The director has a quick way out. "Take the likeliest future and buy what is best
in it."

"Whose likeliest?" asks the health officer.

So we turn the question round. We ask which option is not a disaster in any
future we can think of.

## Open all five

A **scenario** is a story about the future, with its numbers written down and no
odds attached. Each of ours after the first changes one thing from the first.

{{% lectures/table %}}
<div class="table-scroll">

| Envelope | What is inside |
|:-----------------------------------|:-----------------------------------|
| As hoped | Visitors reach 8 in 10 with high pressure in the villages served. Visits take 5.2 mm Hg off. People eat 1 g less salt a day |
| Nurses leave | Visitors reach only 4 in 10 |
| Makers refuse | People eat only 0.3 g less salt |
| Makers do twice as much | People eat 2 g less |
| Visits work less well | Visits take only 3.2 mm Hg off, the low end of the trial's range |

</div>
<!--slot-->
Five futures, written by us.
{{% /lectures/table %}}

To see what each envelope does, we use the course's
[model](/lectures/health-systems/microsimulation/). It follows 20,399 **simulated** adults for 20 years. Their death rates
are real and so are the trial effects of visits and salt. The prices and budget
are invented, and the rest, such as the effect of free tablets, is assumed. We run
each case ten times with different luck and take the average. A death avoided
means a death put off beyond the 20 years.

<figure id="fig-futures">
<img src="figures/fig-futures-1.svg" alt="Dot plot of deaths avoided in five futures. Free tablets stay at 4 in every future. Visits: 61, 39, 61, 61, 38. Less salt: 38, 38, 11, 77, 38. Order of futures: as hoped, nurses leave, makers refuse, makers do twice as much, visits work less well." loading="lazy">
<figcaption>Figure 1: Deaths avoided over 20 years: average of ten runs, with a line from the lowest to the highest. Simulated district.</figcaption>
</figure>

Free tablets avoid about 4 deaths whatever we open, since
none of our stories touches them. Visits run from
38 to 61 and salt from
11 to 77.

In two envelopes visits and salt are a **tie**. When nurses leave they avoid
39 and 38 deaths, and when visits work
less well 38 and 38. Visits come out
ahead in only 5 and 4 runs of ten.

In every envelope the sum also lets the visitors find people never told that
their pressure is high, and charges nothing for finding them.

{{% lectures/code %}}

``` r
library(ggplot2)
short <- c("As hoped", "Nurses\nleave", "Makers\nrefuse",
           "Makers do\ntwice as much", "Visits work\nless well")
opt <- colnames(deaths)
dots <- do.call(rbind, lapply(opt, function(o) data.frame(
  option = factor(o, opt), row = 5:1, mean = deaths[, o],
  low = apply(by_run[[o]], 2, min),
  high = apply(by_run[[o]], 2, max))))
dots$y <- dots$row + c(0.24, 0, -0.24)[dots$option]
ggplot(dots, aes(mean, y, colour = option, shape = option)) +
  geom_hline(yintercept = 1:4 + 0.5, colour = "#dadbdb") +
  geom_segment(aes(x = low, xend = high, yend = y),
               linewidth = 0.7) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("#6b7078", "#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(17, 16, 15)) +
  scale_y_continuous(breaks = 5:1, labels = short) +
  labs(x = "Deaths avoided in 20 years", y = NULL,
       colour = NULL, shape = NULL) +
  theme(panel.grid.major.y = element_blank())
```

``` r
# in how many of the ten runs do visits beat salt?
ahead <- c(leave = sum(vis_leave > salt), weak = sum(vis_weak > salt))
ahead
```

    leave  weak 
        5     4 

{{% /lectures/code %}}

## What we would wish we had done

One day an envelope opens for real. The gap between what the best option would
have done in it and what ours did is our **regret**, and we find it by
subtraction.

{{% lectures/walkthrough id="1" %}}
What is the worst we could come to regret?
<!--slot-->

1.  In each envelope, take the best of the three. In the order of the table above,
    as averages of ten runs:

    61.3, 39.0, 61.3, 76.7, 37.9

2.  Subtract what visits avoid there. Only two envelopes leave a gap, the largest
    when the makers do twice as much.

    76.7 − 61.3 = 15.4

3.  Do the same for salt. Its largest gap comes when the makers refuse.

    61.3 − 10.6 = 50.7

4.  And for tablets, again when the makers do twice as much.

    76.7 − 4.2 = 72.5

{{% lectures/result %}}

Over ten runs, the worst regret is about 15 deaths for visits,
51 for salt and 73 for tablets. Visits have the
smallest.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{regret}_{of} = \max_{k} d_{kf} - d_{of}$$

\(d_{of}\) is the deaths avoided by option \(o\) in future <span class="lc-nowrap">\(f\).</span> We choose the
option whose largest regret is smallest.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
best <- apply(deaths, 1, max)  # best option in each future
regret <- best - deaths
worst <- apply(regret, 2, max) # the worst regret of each option
round(regret, 1)
```

                            Free tablets Visits Less salt
    As hoped                        57.1    0.0      23.4
    Nurses leave                    34.8    0.0       1.1
    Makers refuse                   57.1    0.0      50.7
    Makers do twice as much         72.5   15.4       0.0
    Visits work less well           33.7    0.1       0.0

``` r
round(worst, 1)
```

    Free tablets       Visits    Less salt 
            72.5         15.4         50.7 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-regret" class="quarto-xref">Figure 2</a> shows the whole grid. Carry on as now avoids none, so its regret is
everything the best could have done, up to 77.

<figure id="fig-regret">
<img src="figures/fig-regret-1.svg" alt="A grid of five futures by three options. The last row is the worst regret of each option: free tablets 73, visits 15, less salt 51." loading="lazy">
<figcaption>Figure 2: Regret: the deaths we could have avoided, had we known which envelope was ours. Smaller is better. Simulated district.</figcaption>
</figure>
{{% lectures/keynumber %}}
15
<!--slot-->

deaths is the most by which visits fall short of the best choice in any of the
five envelopes, as long as finding people costs nothing.

{{% /lectures/keynumber %}}

A choice that does well compared with the others in many futures is
called **robust**.[^2] Salt still beats visits clearly when the makers do
twice as much, and five stories of our own choosing do not make visits safe.

{{% lectures/code %}}

``` r
rows <- c(short, "Worst of\nthe five")
cells <- data.frame(
  future = factor(rep(rows, 3), rev(rows)),
  option = factor(rep(opt, each = 6), opt),
  lost = c(rbind(regret, worst)))
ggplot(cells, aes(option, future)) +
  geom_tile(aes(fill = lost), colour = "white", linewidth = 1.5) +
  geom_text(aes(label = half(lost),
                colour = ifelse(lost > 40, "light", "dark"))) +
  geom_hline(yintercept = 1.5, colour = "#161c26") +
  scale_fill_gradient(low = "#f1ece6", high = "#8a4b00",
                      guide = "none") +
  scale_colour_manual(values = c(dark = "#161c26", light = "white"),
                      guide = "none") +
  scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Somebody wrote those envelopes

"Why five?" asks the statistician. "Why these?"

So we try other lists. First we tear up the envelope in which the makers refuse.
Then we put it back and accept a sixth from a believer in salt: people eat 3 g
less a day.

{{% lectures/table %}}
<div class="table-scroll">

| Envelopes on the table  | Visits | Less salt |
|:------------------------|-------:|----------:|
| Our five                |     15 |        51 |
| Without "makers refuse" |     15 |        23 |
| With a sixth: 3 g less  |     54 |        51 |

</div>
<!--slot-->
The worst regret depends on the list. Simulated district.
{{% /lectures/table %}}

Without the refusal, visits still win, by less. With the sixth envelope the rule
turns to salt, only just, with a worst regret of 51 against
54 for visits. That gap is within the luck of the runs. This rule looks at
nothing but the worst case, so one envelope at the edge can decide. Whoever may
add an envelope, or keep one off the table, has
[some power](/lectures/health-systems/actors/).

The rule is a judgement too. We could take the option whose worst case is best,
or call all five equally likely and average. On our five, all three rules say
visits. Without the refusal, the worst cases of visits and salt are level. No
rule is best in all circumstances.[^3]

{{% lectures/deeper %}}
Three rules, and one oddity of regret
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Rule                           | Tablets | Visits | Salt |
|:-------------------------------|--------:|-------:|-----:|
| Average (higher is better)     |       4 |     52 |   40 |
| Worst case (higher is better)  |       4 |     38 |   11 |
| Worst regret (lower is better) |      73 |     15 |   51 |

</div>
<!--slot-->
Our five envelopes under three rules. Simulated district.
{{% /lectures/table %}}

They carry the names of Laplace, Wald and Savage. The first puts odds
back in by calling all futures equal, which is itself a claim. The second looks
only at how bad things can get. The third compares with what could have been.

Regret has an oddity. Because it is measured against the best option on the list,
a new option can change the order of two old ones. Invented numbers: in two
futures, plan A gains 10 and 0, plan B gains 4 and 5. The worst regrets are 5 and
6, so we take A. Now add plan C, which gains 0 and 12. The worst regrets of A and
B become 12 and 7, so B beats A, though neither of them changed.

Weighing by odds, and what it is worth to learn more, belong to
[From Belief to Action](/lectures/bayesian-statistics/decisions/) and
[How Wrong Could We Be?](/lectures/health-economics/uncertainty/).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# worst regret of each option, for a list of futures
worst_of <- function(d) apply(apply(d, 1, max) - d, 2, max)
salt3 <- runs("salt", change(grams = 3))
without <- deaths[rownames(deaths) != "Makers refuse", ]
six <- rbind(deaths, "3 g less salt" =
               c(mean(tab), mean(vis), mean(salt3)))
lists <- rbind("Our five" = worst_of(deaths),
               "Makers never refuse" = worst_of(without),
               "A sixth: 3 g less" = worst_of(six))
round(lists, 1)
```

                        Free tablets Visits Less salt
    Our five                    72.5   15.4      50.7
    Makers never refuse         72.5   15.4      23.4
    A sixth: 3 g less          111.4   54.3      50.7

``` r
rules <- rbind(
  "Average, all equally likely" = colMeans(deaths),
  "Worst case" = apply(deaths, 2, min),
  "Worst regret" = worst)
round(rules, 1)
```

                                Free tablets Visits Less salt
    Average, all equally likely          4.2   52.1      40.2
    Worst case                           4.2   37.8      10.6
    Worst regret                        72.5   15.4      50.7

{{% /lectures/code %}}

## How much salt would it take?

We can ask how much the makers would have to do before salt overtakes visits.

<figure id="fig-salt">
<img src="figures/fig-salt-1.svg" alt="Deaths avoided against grams of salt less a day, from 0 to 3. The salt line rises steadily from 0 to 116. It crosses the level of visits working less well at about 1.0 g and the level of visits as hoped at about 1.6 g." loading="lazy">
<figcaption>Figure 3: Salt needs more grams to overtake visits that work as hoped. Averages of ten runs, bands from lowest to highest. Simulated district.</figcaption>
</figure>
{{% lectures/walkthrough id="2" %}}
Where do the lines cross?
<!--slot-->

1.  Visits, as hoped, avoid 61.3 deaths. Salt avoids
    57.7 at 1.5 g and 67.2 at 1.75 g.

2.  So the crossing is this far into a step of 0.25 g.

    3.6 out of
    9.5

3.  Add that share of the step to 1.5 g.

    1.5 + 0.25 × 3.6 /
    9.5 = 1.59

{{% lectures/result %}}

Salt overtakes visits at about 1.6 g less a day. Run by run, the
answer lies between 1.3 and 1.9 g.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

If visits work less well, the bar is lower: about 1.0 g, in single
runs from 0.8 to 1.3. With the nurses gone it
is much the same. One gram is just what we assumed for salt, hence the ties. A
value at which the choice changes is a **threshold**.

"So will they take out 1.6 grams?" asks the director.

"I don't know," says the adviser. "Now you know what to ask them."

"Then the choice holds," says the doctor.
"Visits have the smallest worst regret, and we have a number to put to the
makers."

{{% lectures/code %}}

``` r
grams <- seq(0, 3, 0.25) # grams of salt less a day
by_grams <- sapply(grams, function(g) switch(as.character(g),
  "1" = salt, "2" = salt_double, "3" = salt3,
  runs("salt", change(grams = g))))
colnames(by_grams) <- grams
mid <- colMeans(by_grams)
round(mid, 1)
```

        0  0.25   0.5  0.75     1  1.25   1.5  1.75     2  2.25   2.5  2.75     3 
      0.0   8.7  19.9  27.9  37.9  47.2  57.7  67.2  76.7  86.7  96.0 105.3 115.6 

``` r
# grams at which salt catches up with visits
cross <- function(v) approx(mid, grams, mean(v))$y
# the same in each run on its own
cross_run <- function(v) sapply(1:10, function(i)
  approx(by_grams[i, ], grams, v[i], ties = "ordered")$y)
hoped_at <- cross(vis)
weak_at <- cross(vis_weak)
hoped_range <- range(cross_run(vis))
weak_range <- range(cross_run(vis_weak))
round(c(hoped_at, hoped_range), 2)
```

    [1] 1.59 1.31 1.86

``` r
round(c(weak_at, weak_range), 2)
```

    [1] 1.00 0.81 1.32

``` r
curve <- data.frame(g = grams, mid = mid,
  low = apply(by_grams, 2, min), high = apply(by_grams, 2, max))
band <- function(v, a) annotate("rect", xmin = 0, xmax = 3,
  ymin = min(v), ymax = max(v), fill = "#0f7981", alpha = a)
ggplot(curve, aes(g, mid)) +
  band(vis, 0.18) + band(vis_weak, 0.12) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#8a4b00",
              alpha = 0.25) +
  geom_line(colour = "#8a4b00", linewidth = 1) +
  geom_hline(yintercept = mean(vis), colour = "#0f7981",
             linewidth = 1) +
  geom_hline(yintercept = mean(vis_weak), colour = "#0f7981",
             linewidth = 1, linetype = "longdash") +
  geom_vline(xintercept = c(weak_at, hoped_at),
             linetype = "dotted") +
  annotate("text", x = c(weak_at, hoped_at), y = 2, hjust = -0.15,
           vjust = 0, label = paste(f1(c(weak_at, hoped_at)), "g")) +
  annotate("text", x = 0, y = max(vis) + 3, hjust = 0, vjust = 0,
           label = "Visits, as hoped") +
  annotate("text", x = 0, y = max(vis_weak) + 1.5, hjust = 0,
           vjust = 0, label = "Visits, less well") +
  annotate("text", x = 2.15, y = 108, hjust = 1,
           colour = "#8a4b00", label = "Less salt") +
  labs(x = "Grams of salt less a day", y = "Deaths avoided")
```

{{% /lectures/code %}}

## The bill nobody wrote

"Your visitors find people who never knew," says the health officer. "Who finds
these people for nothing?"

So we test a price, US\$ 10 a year more for each person visited (invented), to
pay for measuring in every house.

The budget then pays for 2,438 people instead of
4,211, and in the first envelope visits avoid
34 deaths, where they avoided 61
before.

As a sixth envelope this changes little. But the cost of finding people is not a
separate future. Whatever it is, it holds in all of them. With it in all
five, the worst regret is 42 for visits and
24 for salt, so regret now says salt.

The average says salt too. The worst case rule still says visits, which avoid at
least 21 deaths against
11 for salt. For regret, the turn comes between
US\$ 5 and US\$ 6 more a person.

{{% lectures/takeaway %}}

Visits have the smallest worst regret, 15 deaths, only while
finding people is free. At US\$ 10 more a person it is salt, in ten-run means at
24, and nobody yet knows the price.

{{% /lectures/takeaway %}}

Nobody at the table knows what a door costs, but we can go and find out.

{{% lectures/code %}}

``` r
dear <- change(c_visit = settings$c_visit + 10)
find <- colMeans(cbind(
  hoped = runs("visits", dear),
  leave = runs("visits", modifyList(dear, list(reach = 0.4))),
  weak = runs("visits", modifyList(dear, list(visit = 3.2)))))
people_now <- sum(reach_of("visits")$helped)
people_dear <- sum(reach_of("visits", dear)$helped)
# the same five futures, every one with the dearer visit
deaths_dear <- deaths
deaths_dear[, "Visits"] <-
  find[c("hoped", "leave", "hoped", "hoped", "weak")]
round(deaths_dear, 1)
```

                            Free tablets Visits Less salt
    As hoped                         4.2   34.3      37.9
    Nurses leave                     4.2   36.3      37.9
    Makers refuse                    4.2   34.3      10.6
    Makers do twice as much          4.2   34.3      76.7
    Visits work less well            4.2   20.9      37.9

``` r
round(worst_of(deaths_dear), 1)
```

    Free tablets       Visits    Less salt 
            72.5         42.4         23.7 

``` r
round(apply(deaths_dear, 2, min), 1)
```

    Free tablets       Visits    Less salt 
             4.2         20.9         10.6 

``` r
round(colMeans(deaths_dear), 1)
```

    Free tablets       Visits    Less salt 
             4.2         32.0         40.2 

``` r
# where between 0 and 10 US$ does worst regret turn?
extra <- c(5, 6)
near <- sapply(extra, function(x)
  mean(runs("visits", change(c_visit = settings$c_visit + x))))
rbind(extra, visits = mean(salt_double) - near,
      salt = near - mean(salt_refuse))
```

           [,1] [,2]
    extra   5.0  6.0
    visits 31.6 34.3
    salt   34.5 31.8

{{% /lectures/code %}}

## A plan that can change its mind

We need not choose once and never look again. We can start visits and write
down today what will make us switch. What we watch are **signposts**. The values
at which we act, agreed in advance, are **triggers**.[^4] Drawn as routes
that branch, such a plan is called an **adaptive pathway**.

{{% lectures/table %}}
<div class="table-scroll">

| Watch | Trigger | Then do |
|:-----------------------|:-----------------------|:-----------------------|
| Cost of finding and visiting one person for a year | Over US\$ 19 | Stop widening. Plan next year's money for salt |
| Share reached, of those with high pressure in villages served | Under half | Find out why nurses are missing. Mend it, or review |
| Fall in pressure, villages visited against villages still waiting | 3.2 mm Hg or less | Review. If the share reached is low too, switch to salt |
| What the makers sign, and the salt measured in their food | Enough for 1.6 g less a day | Move the money to salt |

</div>
<!--slot-->
Our plan for the province. Prices and district invented or simulated.
{{% /lectures/table %}}

On its own, the third line only draws visits level with salt. With the share
reached also at 4 in 10, visits avoid 24 deaths against
38, before any charge for finding people.

We also keep doors open. Visits start in a first group of villages, poorest
first, and the others follow, which gives us villages to compare with. We buy no
vans, sign no five-year contract and keep talking to the makers. Some doors are
hard to reopen, because a nurse who has been taken on and a village that has been
promised visits will mind if they stop. So we say at the start that the first
year is a trial.

That year is a **pilot** that buys knowledge. It can tell us the cost and the
share reached quite well, the fall in pressure only roughly, deaths not at all,
and nothing about the makers. Look at the signposts before the next budget is
written, for money
[signed in January can arrive in November](/lectures/health-systems/money/).

{{% lectures/code %}}

``` r
# two bad signs at once: visits, against salt
both <- mean(runs("visits", change(reach = 0.4, visit = 3.2)))
round(c(visits = both, salt = mean(salt)))
```

    visits   salt 
        24     38 

{{% /lectures/code %}}

## What the envelopes do not hold

We counted only deaths put off. We left out money not spent (salt costs far less
than the budget) and [who gains](/lectures/health-systems/microsimulation/), and
nobody wrote an envelope about a cut budget or an epidemic. Every envelope was
opened inside a model of invented people. Robust Decision Making runs models very
many times and works through the failures with the people who have a
stake.[^5] We did five, one change at a time.

## A page for the minister

The adviser drafts a page that proposes visits for a year, with the table of
triggers stapled behind. The adviser's line about deaths reads "Over 20 years visits put off 61 deaths
in the first envelope if finding people costs nothing, and
34 if it costs US\$ 10 more a person. Both are means of ten
runs. We do not know which price is right."

The director, who wanted something to build, reads the line twice. "Then somebody
had better find out what a door costs," says the director.

So the page goes upstairs asking for a year of visits, with four triggers, and
the first of them is a price that a year of visiting can find out.

[^1]: Marchau VAWJ, Walker WE, Bloemen PJTM, Popper SW. Introduction. In:
    *Decision Making under Deep Uncertainty: From Theory to Practice*. Springer;
    2019. Open access. <https://doi.org/10.1007/978-3-030-05252-2_1>

[^2]: Lempert RJ. Robust Decision Making (RDM). In the same book, pages 23
    to 51. <https://doi.org/10.1007/978-3-030-05252-2_2>

[^3]: The same chapter, box 2.2, "What is a robust strategy?". It names
    these rules after Laplace, Wald and Savage, and notes that rules can rank
    plans differently.

[^4]: Haasnoot M, Kwakkel JH, Walker WE, ter Maat J. Dynamic adaptive
    policy pathways: a method for crafting robust decisions for a deeply
    uncertain world. *Global Environmental Change*. 2013;23:485-498. The paper
    plans water management for the Rhine delta.
    <https://doi.org/10.1016/j.gloenvcha.2012.12.006>

[^5]: Described in Lempert's chapter, cited above.
