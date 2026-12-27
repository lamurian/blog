---
title: Where Should the Records Live?
description: >-
  Joining every two hospitals takes far too many wires, and a hub helps most
  when everybody writes the same way. This chapter weighs where shared records
  can be kept, and what studies of record exchange have found.
date: 2023-02-25T00:00:00.000Z
weight: 40
tags:
  - health-information-exchange
  - interoperability
  - r
math: true
params:
  kind: lecture
---


The doctor has had an idea on the stairs. "Our patients have left pieces of
their story all over the district. Just connect everybody to everybody."

The records officer says nothing, turns over an envelope and draws three dots.

The doctor has a point. In our invented district, the clinic, the health centre
and the laboratory each keep a register of patients. The registers are
**simulated**, so nobody in them exists. Of the 573 people in
them, 400 are written down in more than one place
([One Patient, Five Folders](/lectures/interoperability/records/)).

To bring the pieces together, computers must be able to reach each other, with
passwords, rules and somebody who answers when it stops. Call that arrangement a
wire. Sharing patients' records between organisations is called
**health information exchange**. How can many hospitals do it without a wire
between every two?

{{% lectures/code %}}

``` r
# simulated: three registers of one invented district
registers <- read.csv("../files/registers.csv",
                      colClasses = c(number = "character"))
held <- rowSums(table(registers$person, registers$register) > 0)
length(held)   # people
```

    [1] 573

``` r
table(held)    # in how many registers each one is
```

    held
      1   2   3 
    173 267 133 

{{% /lectures/code %}}

## Count the wires

Three dots, joined two by two, make three lines. "Done," says the doctor, and for
three places the doctor is right.

Then the pharmacy hears of it. Count wires as you count handshakes: each one
uses up two people.

{{% lectures/walkthrough id="1" %}}
How many wires do four places need?
<!--slot-->

1.  Each of the four places needs a wire to each of the other three.

    4 × 3 = 12

2.  That counted every wire twice, once from each end.

    12 / 2 = 6

3.  Do the same for ten places, and for a hundred.

    10 × 9 / 2 = 45

    100 × 99 / 2 = 4,950

{{% lectures/result %}}

Four places need 6 wires, ten need 45, and a hundred need
4,950.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
links <- function(places) places * (places - 1) / 2
links(c(3, 4, 10, 100))
```

    [1]    3    6   45 4950

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Ten times the places need 110 times the wires.

The records officer draws a second picture: one dot in the middle, and every
place tied only to that. The middle is called a **hub**, as in a wheel.

<figure id="fig-wires">
<img src="figures/fig-wires-1.svg" alt="Two drawings of ten dots on a circle. In the first, every dot is joined to every other, and the lines fill the circle. In the second, each dot has one line to a square in the middle, like the spokes of a wheel." loading="lazy">
<figcaption>Figure 1: Ten places, drawn as dots. Joining every two takes 45 wires; joining each to a hub takes 10.</figcaption>
</figure>
{{% lectures/keynumber %}}
4,950
<!--slot-->

wires join a hundred places two by two. Through a hub they need a hundred.

{{% /lectures/keynumber %}}

The doctor wants a hub. The records officer asks what comes out at the other
end.

{{% lectures/deeper %}}
The count for any number of places
<!--slot-->

With \(n\) places, each has \(n - 1\) others to reach, and every wire has two
ends, so the number of wires is

$$\frac{n(n-1)}{2}$$

It grows roughly with the square of <span class="lc-nowrap">\(n\):</span> twice as many places, about four times
as many wires. A hub needs <span class="lc-nowrap">\(n\).</span> The two are equal at <span class="lc-nowrap">\(n = 3\),</span> which is why a
small project that joins places one by one feels fine for a while. Real networks
are often a mixture: a hub for most places, and an older direct link that nobody
dares to remove.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
angle <- 2 * pi * (1:10) / 10
ten <- data.frame(x = cos(angle), y = sin(angle))
pair <- combn(10, 2) # every two of ten
all_ways <- "Every two: 45"
hub_way <- "With a hub: 10"
ways <- c(all_ways, hub_way)
wire <- rbind(
  data.frame(ten[pair[1, ], ], xend = ten$x[pair[2, ]],
             yend = ten$y[pair[2, ]], way = all_ways),
  data.frame(ten, xend = 0, yend = 0, way = hub_way))
dot <- rbind(data.frame(ten, way = all_ways),
             data.frame(ten, way = hub_way))
wire$way <- factor(wire$way, ways)
dot$way <- factor(dot$way, ways)
middle <- data.frame(x = 0, y = 0, way = factor(hub_way, ways))
ggplot(dot, aes(x, y)) +
  geom_segment(data = wire, aes(xend = xend, yend = yend),
               colour = "#0f7981", linewidth = 0.4) +
  geom_point(colour = "#161c26", size = 3) +
  geom_point(data = middle, colour = "#8a4b00", shape = 15,
             size = 7) +
  facet_wrap(~way) +
  coord_equal() +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Every wire is also an interpreter

Suppose each place writes in its own way: one notes a kind of chest pain as "2",
another writes "atypical". We met this in
[the last chapter](/lectures/interoperability/levels/). Joined two by two,
each place needs a translator into every other place's way of writing. A hub that
translates only collects the same pile of translators in one room.

The cure is an **agreed language** that everybody translates into and out of.
Then each place needs two translators, one out and one in, however many others
there are.

{{% lectures/table id="tbl-work" %}}

<div class="table-scroll">

| What must be built           | 10 places | 100 places |
|:-----------------------------|----------:|-----------:|
| Wires, two by two            |        45 |      4,950 |
| Wires, with a hub            |        10 |        100 |
| Translators, two by two      |        90 |      9,900 |
| Translators, agreed language |        20 |        200 |

</div>

<!--slot-->
Table 1: A hub cuts the wires. An agreed language cuts the translators.
{{% /lectures/table %}}

<a href="#tbl-work" class="quarto-xref">Table 1</a> has a catch for small groups. Our three places need
6 translators either way. An agreed language pays when the group grows,
which groups tend to do.

{{% lectures/takeaway %}}

A hub saves wires. An agreed language saves translators.

{{% /lectures/takeaway %}}

The records officer is now tapping the dot in the middle. "What is *in* there?"

{{% lectures/code %}}

``` r
work <- function(n) {
  c(wires_two_by_two = links(n), wires_hub = n,
    translators_two_by_two = n * (n - 1),
    translators_agreed = 2 * n)
}
counts <- sapply(c(ten = 10, hundred = 100), work)
counts
```

                           ten hundred
    wires_two_by_two        45    4950
    wires_hub               10     100
    translators_two_by_two  90    9900
    translators_agreed      20     200

{{% /lectures/code %}}

## Three homes for a record

Does the middle keep the records, or only know where they are? Think of the books
in a town. They can all be carried into one library. Or each house keeps its own,
and a card index says who has what. Or everybody walks about with their own.

Records have the same three homes. In **one central store**, every place sends a
copy of what it writes. In the second design, records stay where they were made,
and an **index** knows which places hold something about whom. This is called a
**federated** design. In the third, **the patient carries the record**, on paper, on a card or
on a telephone.

{{% lectures/table id="tbl-homes" %}}
<div class="table-scroll">

| Trouble | One store | Index | Patient |
|:-----------------|:-----------------|:-----------------|:-----------------|
| Network down | Places cut off from the store | Each reads its own | Copy in hand still opens |
| A place closes | Its copies stay | Its records may vanish | Keeps what was copied |
| A thief | One break, all records | One place, or the index | One person's record |
| Patient says no | One door to shut | Every door must obey | Does not show it |
| A correction | At the source, then the copy | Once, at the source | Old copies live on |

</div>
<!--slot-->
Table 2: What tends to happen. Careful design can soften any weak cell.
{{% /lectures/table %}}

The index is not harmless. An entry saying that somebody attends a clinic for one
particular disease gives a secret away. Who
may look, and how a patient says no, belong to
[Who Looked?](/lectures/interoperability/access/)

A record carried by the patient does not end every quarrel, since places must
still agree to write into it and to rely on it. With no common
collection anywhere, outbreaks are also harder to notice.

"The store, then," says the doctor. "One thing to keep running instead of many.
Much more reliable."

## How often does the whole story arrive?

We can try that in a **simulation**, a make-believe run by rules we chose, which
measures no real system. We invent that each
system, whether a place, the store or the index, answers
95 times in 100, and
fails on its own, whatever the others do.

Suppose a patient of our district turns up in a hospital in another town. He has
pieces in three places, as 133 of our invented people do.

{{% lectures/walkthrough id="2" %}}
How often does the whole story arrive?
<!--slot-->

1.  The store holds copies of all three pieces, so only the store has to answer.

    95 in 100

2.  With an index, the index has to answer, and all three places. Chances of
    separate things that must all happen are multiplied.

    0.95 × 0.95 × 0.95 × 0.95 = 0.81

{{% lectures/result %}}

The store delivers the whole story 95 times in 100, and the
design with an index 81 times.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
one_store <- p
with_index <- p^(1 + 3) # the index and three places
c(one_store = one_store, with_index = with_index)
```

     one_store with_index 
     0.9500000  0.8145062 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

One point to the doctor. Playing 100,000 invented visits one at a time
agrees: 95.0 and 81.3
in 100.

The failures differ, though. When the store is down, nobody gets anything. The
index is a single thing too, and without it the doctor gets nothing, about
5 times in 100. But about
14 times only a part of the story comes. A part that
looks like the whole is dangerous, because a missing allergy looks like no
allergy. The screen should say who did not answer.

The store's figure also assumed that every copy had arrived. Suppose each of the
three has reached the store, when somebody asks, only 95 times in
100. Then the store too needs four lucky things in a row, and falls to
81. And a store run by one tired person, answering
80 times in 100, loses to the index.

<figure id="fig-reach">
<img src="figures/fig-reach-1.svg" alt="The share of visits with the whole story, out of 100, against the number of places holding a piece, one to six. A line for records left in place with an index falls from 90 to 70. A flat solid line marks one store that answers 95 times in 100, above it throughout. A flat dashed line marks one store that answers 80 times in 100, which the falling line crosses between three and four places." loading="lazy">
<figcaption>Figure 2: Simulation with invented numbers. The more places hold a piece, the less often an index delivers all of it. Whether that beats one store depends on how well the store is run.</figcaption>
</figure>

So one store is not more reliable by nature. It has to be run well, and the
copies have to get there.

{{% lectures/deeper %}}
What the simulation takes for granted
<!--slot-->

Every number in it is invented, and three assumptions matter.

Failures are independent. Real ones often are not: one power cut can silence the
clinic, the laboratory and the line between them, and one faulty update can stop
every system of the same make. The line at the asking hospital matters too. If it
is down, no design helps, and we left it out.

There is one try. A real system can ask again a minute later, or keep a recent
copy nearby, and both raise every figure.

The patient has pieces in three places. In our simulated registers most people
have fewer.

Taking each person's own number of places, an index delivers the whole story
86 times in 100, against 81 for
those with three.

{{% lectures/code %}}

``` r
table(held)
```

    held
      1   2   3 
    173 267 133 

``` r
mean(p^(1 + held))
```

    [1] 0.8610488

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
p <- 0.95    # invented: a system answers 95 times in 100
weak <- 0.80 # invented: a store that is poorly run
```

{{% lectures/then %}}
How often does the whole story arrive?
{{% /lectures/then %}}

``` r
set.seed(40)
visits <- 100000
up <- function() runif(visits) < p # does it answer this time?
store <- up()
index <- up()
places <- cbind(clinic = up(), centre = up(), laboratory = up())
pieces <- rowSums(places) * index # nothing without the index
outcome <- c(whole = mean(pieces == 3),
             part = mean(pieces > 0 & pieces < 3),
             nothing = mean(pieces == 0))
mean(store)
```

    [1] 0.95007

``` r
round(100 * outcome, 1)
```

      whole    part nothing 
       81.3    13.6     5.1 

``` r
reach <- data.frame(places = 1:6)
reach$share <- 100 * p^(1 + reach$places)
ggplot(reach, aes(places, share)) +
  geom_hline(yintercept = 100 * p, colour = "#8a4b00",
             linewidth = 0.9) +
  geom_hline(yintercept = 100 * weak, colour = "#8a4b00",
             linetype = "dashed", linewidth = 0.9) +
  geom_line(colour = "#0f7981", linewidth = 0.9) +
  geom_point(size = 3) +
  annotate("text", x = 6.2, y = 97.3, hjust = 1,
           colour = "#8a4b00",
           label = paste("store that answers", 100 * p)) +
  annotate("text", x = 0.8, y = 77.7, hjust = 0,
           colour = "#8a4b00",
           label = paste("store that answers", 100 * weak)) +
  annotate("text", x = 3.1, y = 85.5, hjust = 0,
           colour = "#0f7981",
           label = "left in place,\nwith an index") +
  scale_x_continuous(breaks = 1:6) +
  scale_y_continuous(limits = c(68, 98)) +
  labs(x = "Places that hold a piece",
       y = "Whole story, per 100 visits")
```

{{% lectures/then %}}
What the simulation takes for granted
{{% /lectures/then %}}
{{% /lectures/code %}}

## A letter sent, a question asked

Records can travel in two ways. In a **push**, the sender decides: a hospital
sends the discharge letter to the family doctor. In a **pull**, the receiver
asks: an emergency doctor has a stranger on the trolley and wants whatever
exists.

Push needs the sender to know who will need the record. Nobody could have sent
that patient's history to the other town, since nobody knew he would fall ill
there. Most districts want both, push for the next step that is known and pull
for the surprise.

## Lists that everybody has to share

"Ask the index for the patient's records." Which patient? Our three simulated registers hold
1,106 records about 573 people. An index that
took every record for a person would have nearly twice as many patients as exist.
Finding who is who has its own chapter,
[Is This the Same Person?](/lectures/interoperability/identity/)

Places, staff and words need the same care, so exchange needs agreed lists,
called **registries**. OpenHIE (for open health information exchange), a community
that publishes a blueprint for sharing health data across a country, names them in
version 5.2 of its architecture specification (2024): registries of patients,
health facilities and health workers, and a service that keeps the agreed codes
for diseases, tests and the rest.[^1] The same blueprint has a hub and a
central store for selected patient data. So one published plan mixes the homes.

For documents such as letters and reports, the group Integrating the Healthcare
Enterprise (IHE), which writes down how to use existing standards together, has a
recipe called **Cross-Enterprise Document Sharing (XDS)**. A **repository** keeps
documents. A **registry** keeps a description of each one and where it is, and
can serve many repositories.[^2] That is our index.

<figure id="fig-federated">
<img src="figures/fig-federated-1.svg" alt="A drawn scheme. On the left, a clinic, a health centre and a laboratory, each keeping its own records. At the top right, an index of who has what. At the bottom right, a hospital in another town. A dashed arrow runs from the top place to the index, marked tells. A double arrow joins the hospital and the index, marked 1, ask. Three arrows run from the three places to the hospital, marked 2, fetch." loading="lazy">
<figcaption>Figure 3: The federated design. Records stay on the left. Each place tells the index what it holds (dashed, drawn once). The index is asked (1), and the documents are fetched from where they are (2).</figcaption>
</figure>

The specification leaves to the organisations that share how patients are
identified, how they consent and who gets access. The drawing in <a href="#fig-federated" class="quarto-xref">Figure 3</a>
takes an afternoon. The agreement takes longer.

{{% lectures/deeper %}}
The numbered steps inside the recipe
<!--slot-->

The specification calls each kind of message a transaction and numbers it. A
document source hands a document and its description to a repository (ITI-41).
The repository passes the description on to the registry (ITI-42). Somebody who
needs a record asks the registry (ITI-18) and fetches the documents from the
repositories (ITI-43). ITI stands for IT infrastructure, the part of IHE's work
that these belong to.

The first two are a push and the last two a pull, so one recipe holds both.
OpenHIE's list also has a catalogue of products, such as medicines, and a
service for finance and insurance, which we left out.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
box <- data.frame(
  x = c(1.7, 1.7, 1.7, 7.8, 7.8),
  y = c(8.2, 5, 1.8, 8.2, 1.8),
  name = c("Clinic", "Health\ncentre", "Labora-\ntory",
           "Index:\nwho has\nwhat", "Hospital\nin another\ntown"),
  kind = c("keeps", "keeps", "keeps", "index", "asks"))
arrows <- data.frame( # from (x, y) to (xend, yend)
  x = c(3.3, 3.3, 3.3), y = c(7.4, 4.5, 1.5),
  xend = c(5.9, 5.9, 5.9), yend = c(2.7, 2, 1.3))
tip <- arrow(length = unit(8, "pt"), type = "closed")
ggplot(box) +
  geom_segment(data = arrows, aes(x, y, xend = xend, yend = yend),
               arrow = tip, colour = "#0f7981", linewidth = 0.9) +
  annotate("segment", x = 3.3, y = 8.4, xend = 5.9, yend = 8.4,
           arrow = tip, linetype = "dashed", linewidth = 0.7) +
  annotate("segment", x = 7.8, y = 3.3, xend = 7.8, yend = 6.7,
           arrow = arrow(length = unit(8, "pt"), type = "closed",
                         ends = "both"),
           colour = "#8a4b00", linewidth = 0.9) +
  geom_rect(aes(xmin = x - 1.55, xmax = x + 1.55, ymin = y - 1.35,
                ymax = y + 1.35, colour = kind),
            fill = NA, linewidth = 0.9) +
  geom_text(aes(x, y, label = name), lineheight = 0.95) +
  annotate("text", x = 4.6, y = 9.1, label = "tells") +
  annotate("text", x = 8.2, y = 5, hjust = 0, label = "1. ask",
           colour = "#8a4b00") +
  annotate("text", x = 5, y = 5.6, hjust = 0, label = "2. fetch",
           colour = "#0f7981") +
  scale_colour_manual(guide = "none", values = c(
    keeps = "#0f7981", index = "#8a4b00", asks = "#161c26")) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.3, 9.7)) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Does it help?

Does any of this make patients better? Two free papers help.

Vest and Gamm in 2010 told the history of three waves of attempts in the United
States from the early 1990s, first with a central database, then with records
left at the providers, then with mixtures. It is an account, not a count of
studies. They conclude that competition and distrust between providers hampered
exchange whatever the design, and that grants could not keep a system alive. From
the first wave they also draw the need for a clear purpose.[^3]

Menachemi and colleagues in 2018 searched for studies of the effects of exchange
published from May 2014 to June 2017.[^4] They found
24, with 63 separate results. Of these,
43 reported a benefit, 5 a harm and
15 no effect. Only
7 studies were designed well enough to say something
about cause, by drawing lots or coming close to it. Each of those found at least
one benefit and none a harm.

Before you take that to the director, three cautions. First, place:
48 of the 63 results came from the United States, and
25 from New York State alone. The authors themselves doubt
how far that carries. Second, what was measured: the review reports a hospital
trial in which exchange turned up more mismatches in lists of medicines, with no
change in the number of harms from medicines. Third, the most studied question,
whether care is used less, for example in repeated scans or returns to hospital,
found a benefit in only 12 of 25
results.

So there is fair evidence of some benefit, mostly from one country. The review
did not compare our three homes.

{{% lectures/deeper %}}
What else the review compared
<!--slot-->

The authors also sorted by kind of exchange. Joining their studies with those of
an earlier review, 51 in all, they found that exchanges
open to many providers of one area reported a benefit more often, in
70.3% of results, than those of one health system or one
software maker, 54.2%. They warn that the second kinds are newer,
which could explain the gap.

In the newer 24 studies, the share with a benefit was much
the same for pull, 67.7%, and for push, 66.7%. A
comparison of this sort across studies cannot show that one way is as good as the
other. The studies differ in much besides.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# counts as printed by Menachemi and others (2018)
review <- c(studies = 24, results = 63, benefit = 43, harm = 5,
            us = 48, new_york = 25, strong_studies = 7,
            strong_results = 13, strong_benefit = 10,
            use = 25, use_benefit = 12)
# per cent of results with a benefit, by kind of exchange
kinds <- c(all_studies = 51, community = 70.3, other = 54.2,
           pull = 67.7, push = 66.7)
# neither benefit nor harm
review[["results"]] - review[["benefit"]] - review[["harm"]]
```

    [1] 15

{{% /lectures/code %}}

## What to ask for on Monday

The argument about one store or many is not settled, and no design is best
everywhere. Ask first who trusts whom. Places with one owner may be content with a
store. Places that compete may agree only to keep their records at home and share
an index. No wiring will make them trust each other.

Then begin small, with one use that somebody is already waiting for, such as
laboratory results reaching the clinic that ordered them. And ask:

- Who keeps the middle running, and what happens on the day it stops?
- Does the screen say which places did not answer?
- Who corrects a mistake, and how far does the correction travel?
- How does a patient say no?

{{% lectures/takeaway %}}

Choose the design by who trusts whom, and begin with one thing somebody is
waiting for.

{{% /lectures/takeaway %}}

So many hospitals need a hub or a shared index, an agreed language and shared
lists. We have a road. The doctor is already looking for something to send down
it. What does a parcel look like? That is the next chapter,
[A Place for Everything](/lectures/interoperability/structure/).

[^1]: OpenHIE (2024). *OpenHIE Architecture Specification*, version 5.2.
    <https://guides.ohie.org/arch-spec>

[^2]: IHE (2025). *IT Infrastructure Technical Framework*, volume 1, revision
    20.2, chapter 10: Cross-Enterprise Document Sharing (XDS.b).
    <https://profiles.ihe.net/ITI/TF/Volume1/ch-10.html>

[^3]: Vest JR, Gamm LD (2010). Health information exchange: persistent
    challenges and new strategies. *Journal of the American Medical Informatics
    Association*. <https://doi.org/10.1136/jamia.2010.003673>

[^4]: Menachemi N, Rahurkar S, Harle CA, Vest JR (2018). The benefits of
    health information exchange: an updated systematic review. *Journal of the
    American Medical Informatics Association*.
    <https://doi.org/10.1093/jamia/ocy035>
