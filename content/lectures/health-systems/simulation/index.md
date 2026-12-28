---
title: A Province in a Box
description: >-
  A model is a set of assumptions that a computer follows to the end. Three
  questions choose the kind, and the same hundred simulated people, followed
  three ways, show what each can and cannot tell you.
date: 2024-11-02T00:00:00.000Z
weight: 130
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/simulation/
  - /lectures/health-system/simulation/slide/
params:
  kind: lecture
---


"Try it on somebody else first," says the doctor.

"On whom?" asks the adviser. "We have one province and money for one thing."

When we [weighed the options](/lectures/health-systems/tradeoffs/), two of
them looked alike on paper. In our trial district, visits by nurses and
volunteers would reach 4,211 people and lower their
blood pressure by 5.2 mm Hg. Less salt in food would
reach all 20,399 adults and lower theirs by
0.97. People times mm Hg gives
21,897 for visits and
19,719 for salt.

The district is invented and its people are **simulated**. The prices and the
budget are made up, and the effects are partly from trials and partly assumed.
The visits include people who were never told, and our sums charge nothing for
finding them, which means measuring in every house.

"That sum," says the health officer, "does not say who gains, or when, or
whether anybody lives longer."

"So try them," says the doctor. "Before we pay."

{{% lectures/code %}}

``` r
# loads the simulated district and the course's model
source("../files/policy.R", chdir = TRUE)
envelope <- sapply(c("visits", "salt"), function(option) {
  r <- reach_of(option)
  c(people = sum(r$helped), mm = mean(r$drop[r$helped]),
    together = sum(r$drop))
})
round(envelope, 2)
```

              visits     salt
    people    4211.0 20399.00
    mm           5.2     0.97
    together 21897.2 19719.03

{{% /lectures/code %}}

## A flight simulator for a policy

An airline pilot meets an engine fire for the first time in a box on the ground.
Whoever crashes there goes home for supper. We would like such a box for the
province.

The pilot's box can be held against aircraft that fly. Ours holds only what we
put in it.

Such a box is a **model**: a set of assumptions, written so exactly that a
computer can follow them to the end. It does what a tired adviser cannot, and
applies them to thousands of people, year after year, without losing count.

People build models for four jobs:

- to **predict**, as in how many nurses we shall have in five years;
- to **explain**, as in why the queue came back;
- to **compare**, as in what if we visit, and what if we cut salt;
- to **talk**, so that two who disagree can point at the same arrow.

A task force of two research societies calls models "essentially communication
tools".[^1] Our job is mostly the third: run the same made-up world twice and
change one thing. A mistake shared by both runs often does less harm to the
difference than to either total. A mistake in the thing we changed goes straight
through.

## Draw it with a nurse first

The adviser opens a laptop. "Not yet," says the health officer. "Show your
drawing to somebody who works there."

The drawing is a column, from a visit down to fewer deaths. A nurse from the
farthest health centre reads it twice and says four things.

<figure id="fig-draw">
<img src="figures/fig-draw-1.svg" alt="A column of five boxes joined by arrows: a nurse visits, pressure is measured, care and tablets follow, pressure comes down, fewer die. Four dashed notes beside them: which nurses next year; at harvest nobody is home; all come on Monday morning; one stops and the neighbour hears." loading="lazy">
<figcaption>Figure 1: The adviser’s drawing on the left, and what a nurse said about it, dashed. An invented conversation.</figcaption>
</figure>

This drawing is a **conceptual model**: what is in, what is out and what pushes
what, settled before any code. The task force asks modellers to consult experts
and those with a stake, to write down the decision to be made, and to let that
decision, not the data at hand, settle what goes in.[^2] Otherwise a part
with no number quietly disappears.

Each of the nurse's sentences now forces a choice: put it in, or write down
that it is left out.

{{% lectures/code %}}

``` r
library(ggplot2)
chain <- data.frame(y = 5:1, label = c(
  "A nurse\nvisits", "Pressure is\nmeasured",
  "Care and\ntablets follow", "Pressure\ncomes down",
  "Fewer die"))
says <- data.frame(y = 5:2, label = c(
  "\"Which nurses,\nnext year?\"",
  "\"At harvest,\nnobody is home.\"",
  "\"They all come\non Monday.\"",
  "\"One stops, the\nneighbour hears.\""))
ggplot() +
  geom_segment(data = chain[-5, ], aes(x = 2.2, xend = 2.2,
    y = y - 0.36, yend = y - 0.64),
    arrow = arrow(length = unit(2, "mm"), type = "closed")) +
  geom_segment(data = says, aes(x = 4.3, xend = 5, y = y,
    yend = y), linetype = "22", colour = "#8a4b00") +
  geom_rect(data = chain, aes(xmin = 0.1, xmax = 4.3,
    ymin = y - 0.36, ymax = y + 0.36), fill = "#e3f0f1",
    colour = "#0f7981") +
  geom_rect(data = says, aes(xmin = 5, xmax = 10,
    ymin = y - 0.4, ymax = y + 0.4), fill = NA,
    linetype = "22", colour = "#8a4b00") +
  geom_text(data = chain, aes(2.2, y, label = label),
    lineheight = 0.9) +
  geom_text(data = says, aes(7.5, y, label = label),
    lineheight = 0.9) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.6, 5.45),
    expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Three questions choose the kind

"I hear there are several kinds of model," says the director. "Which do we buy?"

The statistician asks three questions of the drawing.

1.  **Do people differ in ways that matter?** Everybody differs. The point is
    whether the difference changes what happens, or who gains.
2.  **Do they affect each other?** Does what one person does change another's
    chances?
3.  **Does waiting for something scarce matter, or does something feed back over
    years?** A queue at a door is one trouble. Nurses leaving because the others
    left is another.

<a href="#fig-guide" class="quarto-xref">Figure 2</a> asks them from the last to the first, because a model of queues or of
contact can keep people different too.

<figure id="fig-guide">
<img src="figures/fig-guide-1.svg" alt="A chain of four questions, each with a yes to the right and a no going down. Do people wait for something scarce? Yes: discrete-event simulation. Do amounts push back over years? Yes: system dynamics. Do people change each other? Yes: agent-based model. Do they differ in ways that matter? Yes: microsimulation. No: decision tree or cohort model." loading="lazy">
<figcaption>Figure 2: Start at the top. The first yes names a kind to try first. A rough guide, not a law.</figcaption>
</figure>

Here is each kind in one sentence.

- A **decision tree** follows forks of chance to a result, for one group over a
  short time.
- A **cohort model** moves one group between a few conditions, such as well, ill
  and dead, and treats all in one condition alike.
- **Microsimulation** follows people one at a time, each with their own traits
  and their own luck, and they never meet.
- **System dynamics** follows amounts that fill and drain, such as nurses in
  post, and the loops that push back on them.
- **Discrete-event simulation** follows people who wait their turn for something
  scarce, jumping from one happening to the next.
- An **agent-based model** gives each person rules for acting on others, and
  watches what the crowd does.

{{% lectures/table %}}
<div class="table-scroll">

| The yes | Kind of model | Built in |
|:-----------------------|:-----------------------|:-----------------------|
| None | Tree, cohort | [A Thousand Patients](/lectures/health-economics/model/) |
| Differ | Micro­simulation | [Twenty Thousand Lives](/lectures/health-systems/microsimulation/) |
| Change each other | Agent-based | [They Talk](/lectures/health-systems/agents/) |
| Waiting | Discrete-event | [The Eight O'Clock Queue](/lectures/health-systems/queues/) |
| Feedback over years | System dynamics | [Water in the Bath](/lectures/health-systems/stocks/) |

</div>
<!--slot-->
Question, kind of model, chapter.
{{% /lectures/table %}}

The choice can change the results. In 2006 Brennan and colleagues wrote that
published studies rarely discussed it.[^3] Two yeses may call for two models, or a mixed one.

"And ours?" asks the health officer. Pressure, age, distance and wealth differ,
so the options are compared person by person. Waiting and leaving get small
models of their own. How neighbours change each other's salt, nobody here has
measured. We leave it out and say so.

{{% lectures/code %}}

``` r
ask <- data.frame(y = 5:2, q = c(
  "Do people wait\nfor something\nscarce?",
  "Do amounts push\nback over\nyears?",
  "Do people\nchange each\nother?",
  "Do they differ\nin ways that\nmatter?"),
  kind = c("Discrete-event\nsimulation", "System\ndynamics",
           "Agent-based\nmodel", "Micro-\nsimulation"))
ggplot(ask) +
  geom_segment(aes(x = 2.5, xend = 2.5, y = y - 0.4,
    yend = y - 0.6),
    arrow = arrow(length = unit(2, "mm"), type = "closed")) +
  geom_segment(aes(x = 4.8, xend = 6, y = y, yend = y),
    arrow = arrow(length = unit(2, "mm"), type = "closed")) +
  geom_rect(aes(xmin = 0.2, xmax = 4.8, ymin = y - 0.4,
    ymax = y + 0.4), fill = NA, colour = "#161c26") +
  geom_rect(aes(xmin = 6, xmax = 10, ymin = y - 0.34,
    ymax = y + 0.34), fill = "#e3f0f1", colour = "#0f7981") +
  annotate("rect", xmin = 0.2, xmax = 4.8, ymin = 0.66,
    ymax = 1.4, fill = "#e3f0f1", colour = "#0f7981") +
  geom_text(aes(2.5, y, label = q), lineheight = 0.9) +
  geom_text(aes(8, y, label = kind), lineheight = 0.9) +
  geom_text(aes(5.35, y, label = "yes"), vjust = -0.4) +
  geom_text(aes(2.75, y - 0.5, label = "no"), hjust = 0) +
  annotate("text", x = 2.5, y = 1.03, lineheight = 0.9,
    label = "Decision tree or\ncohort model") +
  coord_cartesian(xlim = c(0, 10.1), ylim = c(0.6, 5.45),
    expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## A hundred people, three ways

"Show me," says the director, "that the kind makes any difference."

The statistician takes a tiny problem. A hundred people start on free tablets.
Each quarter of a year, each of them has one chance in six of stopping. Every
number here is **invented**, and none describes a real tablet. Ten people come
first, by hand, living round a circle, each with two neighbours.

{{% lectures/walkthrough id="1" %}}
Ten people and one die: who still takes tablets after a year?
<!--slot-->

1.  **The average.** Each quarter keeps five in six of those still taking.

    10, then 8.3, 6.9, 5.8, 4.8

2.  **By lot.** Roll once a quarter for each person still taking. On a six they
    stop. Here are the rolls for persons 1 to 10, in order.

    Quarter 1: 2 6 1 6 1 3 6 1 3 2

    Quarter 2: 4 6 5 1 4 4 6 2 3 5

    Quarter 3: 3 4 5 5 6 1 2 5 6 2

    Quarter 4: 4 1 5 1 6 2 4 1 2 6

    Still taking after each quarter: 7, 7, 5, 4.

3.  **By lot, with neighbours.** Use the same rolls. Each neighbour who has
    already stopped adds a losing number: 5 and 6 with one, 4, 5 and 6 with two.
    In quarter 2 person 3 rolls a 5. Alone that is safe,
    but both neighbours have stopped, so this person stops too.

    Still taking: 7, 6, 3, 2.

{{% lectures/result %}}

After a year the average says 4.8 people, the die
says 4, and the die with neighbours says 2.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
set.seed(1102)
roll <- matrix(sample(1:6, 40, replace = TRUE), nrow = 10)
# round a circle: person 1 sits between persons 10 and 2
beside <- function(x) {
  n <- length(x)
  x[c(n, 1:(n - 1))] + x[c(2:n, 1)]
}
# who has stopped by the end of each quarter. A person stops
# when their luck is below the chance, which grows with each
# neighbour who had stopped before
quit_by <- function(luck, chance, contact) {
  stopped <- matrix(FALSE, nrow(luck), ncol(luck))
  now <- rep(FALSE, nrow(luck))
  for (q in seq_len(ncol(luck))) {
    k <- if (contact) beside(now) else 0
    now <- now | luck[, q] < chance * (1 + k)
    stopped[, q] <- now
  }
  stopped
}
die <- (6.5 - roll) / 6 # a six is the smallest luck
alone <- quit_by(die, 1 / 6, FALSE)
copy <- quit_by(die, 1 / 6, TRUE)
ten_average <- 10 * (5 / 6)^(1:4)
rbind(average = round(ten_average, 1),
      lot = colSums(!alone), contact = colSums(!copy))
```

            [,1] [,2] [,3] [,4]
    average  8.3  6.9  5.8  4.8
    lot      7.0  7.0  5.0  4.0
    contact  7.0  6.0  3.0  2.0

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

These are a cohort model, a microsimulation and an agent-based model, each in its
smallest form. Now a computer does the same for a hundred people, a thousand
times over.

<figure id="fig-who">
<img src="figures/fig-who-1.svg" alt="Three blocks of 100 squares. In the first, every square is filled to 48 percent. In the second, 44 whole squares are filled, scattered. In the third, where neighbours copy, 28 are filled and the empty ones lie in longer runs." loading="lazy">
<figcaption>Figure 3: One year, one run of the invented tablet problem: 100 people, read like lines of text, neighbours side by side. A filled square still takes tablets. In the average every square is 48% filled.</figcaption>
</figure>

In the average no single person ever stops. Everybody is
48% still taking, which no human being has managed.

By lot, whole people stop. Over a thousand runs, 48 of the hundred
still take tablets on average, and in 95 runs of 100 the number lies between
39 and 58. That spread is luck alone.

With neighbours copying, only 33 are left on average, between
21 and 45.

{{% lectures/table %}}
<div class="table-scroll">

| Way          | It can show                       | It cannot show              |
|:-----------------------|:-----------------------|:-----------------------|
| Average      | How many, roughly                 | Luck, or who                |
| By lot       | The spread; who, if people differ | What neighbours do          |
| With contact | Knock-on effects, clusters        | Whether the contact is real |

</div>
<!--slot-->
What each of the three small models can tell you.
{{% /lectures/table %}}

Remember the last cell. Nothing in the die said that neighbours matter. We
wrote it in.

Now use the models for their proper job. What if a nurse called each quarter,
and the calls halved every chance of stopping? Again invented: it is a die with
twelve sides.

{{% lectures/table id="tbl-calls" %}}
<div class="table-scroll">

| Way          | No calls | Calls | Gained |
|:-------------|---------:|------:|-------:|
| Average      |       48 |    71 |     23 |
| By lot       |       48 |    71 |     23 |
| With contact |       33 |    65 |     32 |

</div>
<!--slot-->
Table 1: The same what-if, three answers. Invented chances, simulated people: how many of 100 still take tablets after a year.
{{% /lectures/table %}}

With contact, each person kept on tablets also no longer pulls the neighbours
away, so the calls gain more (<a href="#tbl-calls" class="quarto-xref">Table 1</a>). If people do copy, the average sells
the nurse short by 9 people in a hundred. If they do not,
the contact model oversells by as much.

{{% lectures/takeaway %}}

A model follows your assumptions to the end. It cannot tell you whether they are
true.

{{% /lectures/takeaway %}}

The first two ways agree, and not by accident.

{{% lectures/deeper %}}
When an average is enough
<!--slot-->

When everybody has the same chance and nobody meets, the lots scatter around the
average: 48.0 in our runs against
48.2 by multiplication.

Contact does not force us to follow persons. An average can hold it too, if we
suppose that everybody meets everybody evenly: the chance then rises with the
share who have stopped.

That gives 30, against 33 round the circle.
There the stopped bunch together, so those still taking meet fewer of them than
an even mix would bring. Models of
this even kind, with people moving between groups, open
[They Talk to Each Other](/lectures/health-systems/agents/).

{{% lectures/code %}}

``` r
still <- 1
for (q in 1:4) still <- still * (1 - (1 + 2 * (1 - still)) / 6)
round(100 * still)
```

    [1] 30

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
year <- function(seed) {
  set.seed(seed)
  luck <- matrix(runif(400), nrow = 100)
  left <- function(chance, contact)
    sum(!quit_by(luck, chance, contact)[, 4])
  c(lot = left(1 / 6, FALSE), copy = left(1 / 6, TRUE),
    lot_calls = left(1 / 12, FALSE),
    copy_calls = left(1 / 12, TRUE))
}
runs <- sapply(1:1000, year)
usual <- 100 * (5 / 6)^4
calls <- 100 * (11 / 12)^4
mid <- round(rowMeans(runs))
span <- round(apply(runs, 1, quantile, c(0.025, 0.975)))
round(c(average = usual, mid[c("lot", "copy")]))
```

    average     lot    copy 
         48      48      33 

``` r
span
```

          lot copy lot_calls copy_calls
    2.5%   39   21        61         53
    97.5%  58   45        80         75

``` r
set.seed(1102)
luck <- matrix(runif(400), nrow = 100)
one_lot <- !quit_by(luck, 1 / 6, FALSE)[, 4]
one_copy <- !quit_by(luck, 1 / 6, TRUE)[, 4]
c(lot = sum(one_lot), copy = sum(one_copy))
```

     lot copy 
      44   28 

``` r
ways <- c(sprintf("Average: %d still taking", round(usual)),
          sprintf("By lot: %d", sum(one_lot)),
          sprintf("By lot, neighbours copy: %d", sum(one_copy)))
square <- data.frame(
  way = factor(rep(ways, each = 100), ways),
  x = rep((0:99) %% 20, 3),
  y = rep(-((0:99) %/% 20), 3),
  taking = c(rep(usual / 100, 100), one_lot, one_copy))
ggplot(square) +
  geom_rect(aes(xmin = x, xmax = x + 0.8, ymin = y,
    ymax = y + 0.8 * taking), fill = "#0f7981") +
  geom_rect(aes(xmin = x, xmax = x + 0.8, ymin = y,
    ymax = y + 0.8), fill = NA, colour = "#0f7981",
    linewidth = 0.3) +
  facet_wrap(~way, ncol = 1) +
  coord_equal() +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
without <- round(c(usual, mid[c("lot", "copy")]))
with_calls <- round(c(calls, mid[c("lot_calls", "copy_calls")]))
gain <- with_calls - without
knitr::kable(
  data.frame(c("Average", "By lot", "With contact"),
             without, with_calls, gain),
  col.names = c("Way", "No calls", "Calls", "Gained"),
  row.names = FALSE)
```

{{% lectures/then %}}
When an average is enough
{{% /lectures/then %}}
{{% /lectures/code %}}

## The most lifelike is not the best

"Obviously the third," says the director. "But with all
20,399 adults, their houses, the bus, the market."

This is the most common mistake: picking the most detailed kind because it looks
real. The average wanted one number. Contact also wanted to know who lives
beside whom, and how much a neighbour sways. For the district, nobody has
measured either. Each detail is one more guess, and a map with little houses
makes guesses look like facts.

The task force puts it so: "The art of building models rests on the principle of
parsimony, or Occam's razor."[^4] Parsimony is taking no more than you
need. A model too simple for the question is no bargain either. Our working rule
is the smallest model that could tell the options apart.

## Sometimes, none

The adviser asks the question that modellers seldom volunteer. "When do we not
bother?"

{{% lectures/table %}}
<div class="table-scroll">

| Do not build when | For instance | Do instead |
|:-----------------------|:-----------------------|:-----------------------|
| The answer is known | One option is worse on everything | Drop it |
| No decision hangs on it | The money is already spent | Count what happens |
| All turns on a number nobody trusts | How many open the door | Go and measure |
| A trial run is cheap, quick and can be undone | A new visiting route | Try it |

</div>
<!--slot-->
Four reasons to leave the laptop shut. The examples are invented.
{{% /lectures/table %}}

The third needs care: a model can still show which number the choice turns on,
and so what to measure. The fourth has a limit: no pilot waits 20 years to
count deaths. Our question passes on all four.

## What the report owes its reader

The minister will never read the code. The task force asks for a description in
plain words, open to anyone.[^5] <a href="#tbl-report" class="quarto-xref">Table 2</a> is what it should hold at
least, with our first notes.

{{% lectures/table id="tbl-report" %}}
<div class="table-scroll">

| The report says            | Our first note                       |
|:---------------------------|:-------------------------------------|
| Kind of model, and its use | Person by person, to compare options |
| Who paid and who built     | An invented ministry; us             |
| How it is built            | The drawing, and what is left out    |
| Where each number is from  | Trial, invented or assumed           |
| How it was checked         | Not yet                              |
| What it cannot do          | No copying between neighbours        |

</div>
<!--slot-->
Table 2: The least a model's report should hold.
{{% /lectures/table %}}

The task force also wants the question and options written down, and the
uncertainty shown. Its advice, it says, is not meant "as a checklist to be followed
unthinkingly".

So the work runs: question, drawing, kind, numbers, building, checking, what-ifs,
report. Expect to go back. Checking is the subject of
[The Forecast and the Facts](/lectures/health-systems/trust/).

{{% lectures/deeper %}}
Eight words from a second task force
<!--slot-->

A task force of one of the two societies, on simulating health care delivery,
offers a checklist called SIMULATE.[^6] It asks whether a problem needs what
it calls a dynamic model (system dynamics, discrete events or agents) rather
than a tree or a cohort. The more of these it needs, the likelier the answer is
yes. The glosses are ours.

{{% lectures/table %}}
<div class="table-scroll">

| Word          | Does the problem involve                              |
|:--------------|:------------------------------------------------------|
| System        | many events, ties and people in care?                 |
| Interactions  | ties that are not straight lines, or depend on place? |
| Multilevel    | plans at the top, in the middle and day by day?       |
| Understanding | too much tangle to solve on paper?                    |
| Loops         | effects that come back?                               |
| Agents        | people who act on one another?                        |
| Time          | things that change over time?                         |
| Emergence     | side effects nobody meant, or pushback?               |

</div>
<!--slot-->
The eight words, explained in ours.
{{% /lectures/table %}}

It is a guide to whether, not a list of what to write in the report.

{{% /lectures/deeper %}}

The director looks at the drawing again. "Fine. Which do we build first?"

"Whether there will be nurses to do the visiting," says the health officer. "We
have 498, simulated like the rest.
The school says more are coming. When?"

"Start with the simplest thing that moves," says the statistician. "A bath."

Turn on the tap: [Water in the Bath](/lectures/health-systems/stocks/).

[^1]: Caro JJ, Briggs AH, Siebert U, Kuntz KM. Modeling good research
    practices: overview. A report of the ISPOR-SMDM Modeling Good Research
    Practices Task Force-1. *Medical Decision Making*. 2012;32:667-677.
    <https://doi.org/10.1177/0272989X12454577>

[^2]: Roberts M, Russell LB, Paltiel AD and others. Conceptualizing a
    model: a report of the ISPOR-SMDM Modeling Good Research Practices Task
    Force-2. *Value in Health*. 2012;15:804-811.
    <https://doi.org/10.1016/j.jval.2012.06.016>

[^3]: Brennan A, Chick SE, Davies R. A taxonomy of model structures for
    economic evaluation of health technologies. *Health Economics*.
    2006;15:1295-1310. <https://doi.org/10.1002/hec.1148>

[^4]: From the discussion of open questions at the end of the same
    overview, *Medical Decision Making* page 675.

[^5]: The same overview as printed in *Value in Health*,
    2012;15:796-803, <https://doi.org/10.1016/j.jval.2012.06.012>.
    Recommendation VII-1 lists what a plain description holds and II-5 who is to
    be named; II-2 asks for the written question and options, VI-1 for the
    uncertainty.

[^6]: Marshall DA, Burgos-Liz L, IJzerman MJ and others. Applying dynamic
    simulation modeling methods in health care delivery research: the SIMULATE
    checklist. *Value in Health*. 2015;18:5-16.
    <https://doi.org/10.1016/j.jval.2014.12.001>
