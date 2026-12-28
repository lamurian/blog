---
title: Under the Screen
description: >-
  One typed visit at an invented health centre is traced down through ten things
  that had to work, in three layers. It shows what a fault takes with it, and
  why a place that writes on paper has an information system too.
date: 2024-01-13T00:00:00.000Z
weight: 20
tags:
  - digital-health
  - information-systems
  - infrastructure
  - r
params:
  kind: lecture
---


The health centre has one desk. The nurse listens to a patient, examines, types
a few lines and presses save. Four seconds later the screen says "saved". Nurse and patient
are invented, and so is the province they live in. All its numbers are
simulated.

"Four seconds," says the director, who likes a short number. "Easy."

"What had to work for that?" asks the doctor.

The engineer, who arrived lately with a laptop and a torch, sits down and starts
counting on fingers. We need all of them.

In [An App for Everything](/lectures/digital-health/landscape/) we sorted a list
of programs by who uses them. Now we take one visit and look underneath.

## Four seconds, ten things

Turn a tap and water comes. Behind the handle are pipes, a pump, a treatment
works and somebody who reads meters. A save button is that sort of handle.

Start where the nurse starts, above the screen. A nurse has to know what to ask and
what to look for. The person in the chair has to be the one on the screen, and
not a namesake. And the clinic must have agreed what goes into a visit, so that
"BP" and the box for blood pressure mean one thing to everybody who reads them.

Go down to the tools. The record program has to be running, and today's version
of it has to be free of the kind of fault that stops a save. It has to let the nurse
in, with a name and a password that still work. It has to hold a list of patients
that it can search.

Go down again to things you can touch. The computer at the desk has to start.
There has to be electricity. A line has to carry the visit across the room and
out of town. At the far end a computer has to be running, with room to store one
more visit. In our province that far computer belongs to the **platform**, the
shared computers and services that all the programs use.

<figure id="fig-ten">
<img src="figures/fig-ten-1.svg" alt="Ten numbered bars stacked in three groups. What people do: a nurse who knows what to ask, the right person identified, agreement on what to write. Tools and their rules: a record program without a fault, a sign-in that still works, a patient list to search. Machines and lines: a computer at the desk, electricity, a line out of the building, a far computer with room." loading="lazy">
<figcaption>Figure 1: Ten things behind one invented visit. Read downwards to see what the visit needs, and upwards to see what a fault can take with it.</figcaption>
</figure>

The visit needs all ten, so if each fails now and then on its own, the whole
works less often than any one part, a sum that
[Where Should the Records Live?](/lectures/interoperability/exchange/) does for
a related question.

{{% lectures/code %}}

``` r
library(ggplot2)
layers <- c("What people do", "Tools and their rules",
            "Machines and lines")
ten <- data.frame(
  layer = factor(rep(layers, c(3, 3, 4)), layers),
  thing = c("A nurse who knows what to ask",
            "The right person identified",
            "Agreement on what to write",
            "A record program without a fault",
            "A sign-in that still works",
            "A patient list to search",
            "A computer at the desk",
            "Electricity",
            "A line out of the building",
            "A far computer with room"))
# one row for each thing, and one for each layer's name
ten$row <- 1:10 + as.integer(ten$layer)
names_at <- data.frame(layer = layers, row = c(1, 5, 9))
ggplot(ten, aes(y = row)) +
  geom_rect(aes(xmin = 0, xmax = 10, ymin = row - 0.43,
                ymax = row + 0.43, fill = layer)) +
  geom_text(aes(x = 0.5, label = 1:10)) +
  geom_text(aes(x = 1.2, label = thing), hjust = 0) +
  geom_text(data = names_at, aes(x = 0, label = layer),
            hjust = 0, fontface = "bold") +
  scale_fill_manual(values = c("#f4e7da", "#d9ecee", "#e6e7e9"),
                    breaks = layers, guide = "none") +
  scale_x_continuous(limits = c(0, 10), expand = c(0, 0)) +
  scale_y_reverse(expand = c(0.01, 0)) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Three layers

Can we draw any visit this way?

Think of sending a letter. There is the job: tell somebody something. There is
the way it is done: an address, a stamp, rules for sorting. And there are the
things it is done with: paper, a van, a sorting hall.

A textbook on health information systems by Winter and colleagues splits an
information system in the same way, into three **layers**.[^1] The top one,
the **domain layer**, says what has to be done and what gets written about: admit
a patient, record a visit, the patient, the result. It says nothing about tools.

In the middle, the **logical tool layer** holds the tools seen as sets of rules.
A program that has been installed and set up for this clinic is one. So is the
agreed way of filling and filing a paper register. You cannot drop either on your
foot.

At the bottom, the **physical tool layer** holds what can receive, keep, pass on or
change data: computers and cables, but also paper, cabinets, telephones, and a person
who walks an envelope to the laboratory.

So paper has layers too. The blank form is a thing at the bottom. The agreement
about who fills it, when, and where it goes afterwards is a tool in the middle.

<figure id="fig-paper">
<img src="figures/fig-paper-1.svg" alt="One box across the top says record today's visit. Below it are two columns. On paper: rules for the register and folders, resting on book, pen, cabinet and a person who carries. On a program: a record program, resting on computer, power, line and a far computer. Arrows point upwards from each box to the one it supports." loading="lazy">
<figcaption>Figure 2: The same job at two invented places. The top layer does not change; the two below it do.</figcaption>
</figure>

A new nurse finds the book in a minute. The rules for it, one layer up in
<a href="#fig-paper" class="quarto-xref">Figure 2</a>, take longer, since they are often only spoken, or simply assumed.

{{% lectures/takeaway %}}

The job sits at the top. Paper and programs are two ways of doing it, and both
rest on things you can touch.

{{% /lectures/takeaway %}}

The book has a word for everything in these layers.

{{% lectures/deeper %}}
The book's own words
<!--slot-->

Its model is called the three-layer graph-based metamodel. A metamodel is a set
of rules for drawing models, here of information systems.

- The **domain layer** has **functions**, such as patient admission, and **entity
  types**, the kinds of thing that data are about, such as "patient" or
  "discharge letter". A function says what is to be done, not how.
- The **logical tool layer** has **application components**. The computer ones
  are **application systems**: a piece of software installed and set up on a
  computer system. The book notes that one cannot be bought in a shop. You buy the
  software, and the system is made on the spot.
- The **physical tool layer** has **physical data processing systems**. The book
  counts people among them when they carry or handle data.

The model also records which tool supports which job, and on which machine each
tool is installed or keeps its data. When two tools can do one job, the book
notes that this can be a sign of a tool too many, and can also be wanted, as when
one system has to be shut for an update. Our two figures are a much simpler
drawing of our own.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
box <- data.frame(
  xmin = c(0, 0, 5.2, 0, 5.2), xmax = c(10, 4.8, 10, 4.8, 10),
  ymin = c(8, 4.5, 4.5, 0, 0), ymax = c(9.4, 6.4, 6.4, 1.9, 1.9),
  layer = c("job", "tool", "tool", "thing", "thing"),
  text = c("Record today's visit",
           "Rules for the\nregister and folders",
           "A record\nprogram",
           "Book, pen, cabinet,\na person who carries",
           "Computer, power,\nline, far computer"))
heading <- data.frame(
  y = c(10, 7, 2.5),
  text = c("What has to be done", "Tools and their rules",
           "Things you can touch"))
side <- data.frame(x = c(2.4, 7.6), y = 11.1,
                   text = c("On paper", "On a program"))
up <- data.frame(x = c(2.4, 7.6, 2.4, 7.6),
                 y = c(2.1, 2.1, 6.6, 6.6),
                 yend = c(4.3, 4.3, 7.8, 7.8))
ggplot(box) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin,
                ymax = ymax, fill = layer)) +
  geom_text(aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2,
                label = text), lineheight = 1) +
  geom_text(data = heading, aes(x = 5, y = y, label = text),
            fontface = "bold") +
  geom_text(data = side, aes(x, y, label = text),
            fontface = "bold", colour = c("#8a4b00", "#0f7981")) +
  geom_segment(data = up, aes(x = x, xend = x, y = y, yend = yend),
               arrow = arrow(length = unit(2.5, "mm"))) +
  scale_fill_manual(values = c(job = "#f4e7da", tool = "#d9ecee",
                               thing = "#e6e7e9"), guide = "none") +
  scale_x_continuous(limits = c(0, 10), expand = c(0, 0)) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## A fault climbs

What happens to the layers above when one below gives way? Picture a shelf
bracket: whatever stood on it comes down too.

{{% lectures/table %}}
<div class="table-scroll">

| What fails | What stops above it | At the desk |
|:-----------------------|:-----------------------|:-----------------------|
| The line out of town (bottom) | The program cannot reach its store | Nothing saves, last month is unseen |
| An update carries a fault (middle) | Saving, though every machine works | An error after all the typing |
| The cabinet key goes home (bottom, paper) | The filing rules cannot be followed | A new sheet with no history |
| No agreement on who takes blood pressure (top) | Nothing: all tools work | An empty box |

</div>
<!--slot-->
Four invented faults. A good machine cannot make up for a missing agreement.
{{% /lectures/table %}}

A fault at the top needs no help from below:
the screen glows, the line is fast, and the box stays empty because each of two
people thought the other one filled it.

There is one way out. If the job can also be done with a second tool, a fault in
the first need not stop it. The book calls this **functional redundancy**. A
drawer of blank paper forms is the cheap version, provided somebody knows the
rules for using them. [Ninety-Nine Per Cent](/lectures/digital-health/reliability/)
returns to the drawer.

So when the telephone rings and a voice says "the system is down", we have been
told that a job cannot be done. We have not been told where the fault is.

{{% lectures/walkthrough id="1" %}}
"The system is down." Where is the fault?
<!--slot-->

An invented call from the nurse. We start at the bottom and work up, and each
answer rules something out.

1.  Is there light, and does the computer start? Yes. So there is power, and the
    computer at the desk works.
2.  Can that computer reach anything outside the building? A page from elsewhere
    opens. So the line works.
3.  Can a colleague at the next desk save a visit? Yes. So the program, the far
    computer and the patient list are all doing their work.
4.  What differs between the two desks? The person signing in. Our nurse's account
    ran out yesterday.

{{% lectures/result %}}

One thing in ten had failed, in the middle layer. "The system is down" meant one
nurse could not get in.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Ask what still works, and go up or down from there.

{{% lectures/takeaway %}}

A fault shows at the top and may start in any layer under it.

{{% /lectures/takeaway %}}

## There was a system before the computer

The director has a question. "So our places without a program have no information
system?"

First the larger thing. The World Health Organization calls a **health system**
all the organisations, people and actions whose primary intent is to promote,
restore or maintain health.[^2] A mother nursing a sick child at home is in it.

Inside it, and inside every clinic, is the **information system**: all the
processing of data and information there, together with the people who do it.
Winter and colleagues add what follows. A place of care has a health
information system from the first day it exists. The question is never whether to
give it one, only how to make it work better.

Offices also use "health information system" for the reporting that counts
diseases. We take the book's wider meaning, register at the door included.

Our simulated list of the province's places, made at the end of 2023, says for
each one whether visits are recorded on paper or on a program.

{{% lectures/keynumber %}}
69 of 120
<!--slot-->

places of care in our invented province still write their visits on paper. The
other 51 use a program.

{{% /lectures/keynumber %}}

Every one of those 69 has an information system with three layers. It may
also be a good one. A tidy register and a nurse who knows the shelves can beat a
program that loses its line twice a day.

It is tempting to say next that most patients here are recorded on paper. Count
before saying it.

{{% lectures/walkthrough id="2" %}}
How much of the province's work is on paper?
<!--slot-->

1.  Count the places. On paper:

    69 / 120 = 58%

2.  Now count visits on an ordinary day. The places on paper see
    3,587, the places on a program
    5,762.

    3,587 + 5,762 = 9,349

3.  Take the share of visits that is written on paper.

    3,587 / 9,349 = 38%

{{% lectures/result %}}

Paper holds 58% of the places but only
38% of the visits.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The two answers differ because places differ in size. The biggest, all
10 hospitals, use a program, since we made them so when we invented
the province (<a href="#fig-places" class="quarto-xref">Figure 3</a>).

<figure id="fig-places">
<img src="figures/fig-places-1.svg" alt="Two horizontal bars split into paper and program. Of the places, 58% are on paper. Of the daily visits, 38% are on paper." loading="lazy">
<figcaption>Figure 3: Simulated province: more than half of the places are on paper, but fewer than half of the visits.</figcaption>
</figure>

"On paper" says where the visit is written. There may well be a computer in the
room, since 62 of the 69 paper places have at least one
that works. And one place is listed as using a program while the
same list shows no working computer there. The middle layer says program, the bottom layer
says nothing to run it on. Somebody should telephone.

{{% lectures/code %}}

``` r
province <- read.csv("../files/facilities.csv")
places <- table(province$record)
visits <- tapply(province$visits, province$record, sum)
places
```

      paper program 
         69      51 

``` r
visits
```

      paper program 
       3587    5762 

``` r
split <- data.frame(
  what = rep(c("Places", "Visits\nin a day"), each = 2),
  record = c("paper", "program"),
  n = c(places[c("paper", "program")], visits[c("paper", "program")]))
split$share <- 100 * split$n / ave(split$n, split$what, FUN = sum)
split$label <- sprintf("%s\n%.0f%%", split$record, split$share)
ggplot(split, aes(share, what, fill = record)) +
  geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = label), colour = "white", lineheight = 1,
            position = position_stack(vjust = 0.5, reverse = TRUE)) +
  scale_fill_manual(values = c(paper = "#8a4b00", program = "#0f7981"),
                    guide = "none") +
  scale_y_discrete(limits = rev) +
  labs(x = NULL, y = NULL) +
  theme(axis.text.x = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Parts, not products

A hospital's middle layer has many tools, and it
helps to sort them by what they look after. The book lists many, and five will
do here.

{{% lectures/table %}}
<div class="table-scroll">

| Part | Looks after | On paper |
|:-----------------------|:-----------------------|:-----------------------|
| Patient administration | who the patient is, appointments | register at the door |
| Record | complaints, findings, plans | the folder |
| Laboratory | samples and results | request slips, result book |
| Pharmacy | orders and stock of medicines | stock card |
| Pictures | X-ray and other images | film in an envelope |

</div>
<!--slot-->
Five kinds of part that an information system may have.
{{% /lectures/table %}}

Each row is a job for a tool, whatever the box is called. A seller's product may
cover two rows, or half of one, and a hospital may own two products for the same
row. All
of them have to agree on who the patient is, which is harder than it sounds, as
[Is This the Same Person?](/lectures/interoperability/identity/) shows. If somebody
offers you a "complete system", ask which parts it covers and which jobs
stay on paper.

## Seen when it fails

"Nobody here has thanked the line this week," says the engineer.

Susan Leigh Star and Karen Ruhleder studied a computer system built for
geneticists who worked in many places. Its users were highly satisfied with the
system and its screen, yet many had trouble signing on and using it.[^3]

The authors write about **infrastructure**, in a sense wider than roads and
cables. It is whatever a piece of work rests on without anybody having to think
about it: built into other arrangements, learnt by joining the group, set on top
of what was already there, and noticed when it breaks.[^4] It depends on
where you stand.[^5] For our nurse the line is infrastructure. For the
engineer it is the morning's work.

Paper is infrastructure as well. The numbering of the folders and the habit of
filing before lunch are invisible while they hold. They show themselves in the
week when the one person who knows them is on leave.

{{% lectures/deeper %}}
The longer list, and a narrower meaning
<!--slot-->

As later writers report them, Star and Ruhleder gave eight marks of an
infrastructure. It is embedded in other structures; it can be used without taking attention from the
task; it reaches beyond one task or one place; it is learnt as part of belonging;
it shapes habits and is shaped by them; it rests on standards; it is built on
what is already installed; and it becomes visible on breakdown.

Winter and colleagues use the same word more narrowly, for the parts of an
information system that are run centrally and offered to everybody: servers in a
data centre, shared programs, and also the service desk that answers the
telephone.
Ask which meaning a speaker has in mind, especially if money for
"infrastructure" is being discussed.

{{% /lectures/deeper %}}

## The bottom row

What had to work for four seconds? People who knew what to do, tools that let
them, and machines under the tools. Around all of them somebody has to repair and
somebody has to pay, and later chapters take those up.

On Monday, take one visit where you work. List what had to work, from the job
down to the plug. Beside each thing write who notices when it fails, and what is
done meanwhile. A blank in either column is worth raising at the next meeting.

Everything in the drawing rests on something. A health centre at noon is about to
show us, when the fan stops. What is at the very bottom? That is
[No Power, No Record](/lectures/digital-health/ground/).

[^1]: Winter A, Ammenwerth E, Haux R, Marschollek M, Steiner B, Jahn F
    (2023). *Health Information Systems: Technological and Management
    Perspectives*, 3rd edition. Springer, open access.
    <https://doi.org/10.1007/978-3-031-12310-8>

[^2]: World Health Organization (2007). *Everybody's business: strengthening
    health systems to improve health outcomes. WHO's framework for action*.
    <https://iris.who.int/handle/10665/43918>

[^3]: Star SL, Ruhleder K (1996). Steps toward an ecology of infrastructure:
    design and access for large information spaces. *Information Systems
    Research*. <https://doi.org/10.1287/isre.7.1.111>

[^4]: The marks as listed by Wentzer H, Bygholm A (2007). Attending
    unintended transformations of health care infrastructure. *International
    Journal of Integrated Care*. <https://doi.org/10.5334/ijic.218>

[^5]: As read by Harris MR, Ferguson LA, Luo A (2021). Infrastructuring an
    organizational node for a federated research and data network. *Journal of
    Clinical and Translational Science*. <https://doi.org/10.1017/cts.2021.846>
