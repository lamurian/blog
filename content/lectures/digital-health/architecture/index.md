---
title: A City Without a Plan
description: >-
  In an invented province, 24 of 40 programs keep a patient list of their own,
  and a nurse types one name seven times. This chapter draws the mess and a
  plan, asks which parts should be built once, and shows how to get there in
  steps.
date: 2024-01-27T00:00:00.000Z
weight: 40
tags:
  - digital-health
  - architecture
  - interoperability
  - r
params:
  kind: lecture
---


It is ten o'clock at a health centre in an invented province. A woman who is
expecting a child sits by the desk. The nurse types her name into the centre's record, then into the
booking program, the pregnancy follow-up, the laboratory order, the vaccination
register, the referral letter and the insurer's claim.

Seven programs, one woman, one name, typed seven times. By the fifth it is spelt
differently.

The doctor has a cure ready: "One program that does everything." The engineer
asks who decided that there should be seven. There was no such meeting.
[We have checked](/lectures/digital-health/ground/) what each place can carry.
So why does one nurse type the same name seven times, and what would a plan look
like?

We have two lists: 40 programs found in the province, invented by
hand, and its 120 places of care, simulated.

{{% lectures/code %}}

``` r
# both files are made up: apps by hand, facilities simulated
apps <- read.csv("../files/apps.csv")
places <- read.csv("../files/facilities.csv")
```

{{% /lectures/code %}}

## One place, many masters

The second list says how many separate programmes want numbers from each place:
vaccination, tuberculosis, the insurer and so on, each with its own report. Such a
programme may arrive with its own piece of software.

The number runs from 1 to 9. The
place in the middle answers to 5, and
21 of the 120 answer to seven or more. All
told there are 591 pairs of a place and a programme, each
with its own form and deadline.

Picture a street where every house has dug its own well and hired its own
postman. Each house works. The street is a sight.

A program that keeps its own data and its own machinery, and shares neither, is
called a **silo**, after the farm tower that keeps its grain to itself. A
handbook from the World Health Organization (WHO) and the International
Telecommunication Union (ITU) describes how silos arise: projects run
independently, often paid to solve one problem in one health area.[^1]
Each made sense to somebody.

The cost falls at the desk, in double typing, many log-ins and the errors that
come with them. So what exactly is our province paying for twice?

{{% lectures/code %}}

``` r
table(places$reports)     # places by number of programs
```

     1  2  3  4  5  6  7  8  9 
     4  8 19 11 29 28 13  6  2 

``` r
median(places$reports)
```

    [1] 5

``` r
sum(places$reports >= 7)  # seven or more
```

    [1] 21

``` r
sum(places$reports)       # pairs of one place and one program
```

    [1] 591

{{% /lectures/code %}}

## Count what is built twice

Our list of programs records one thing that helps: whether each keeps a list of
patients of its own.

{{% lectures/keynumber %}}
24
<!--slot-->

of the 40 invented programs keep a patient list of their own.

{{% /lectures/keynumber %}}

A province needs one answer to the question "who is this?" It has been building
that answer over and over. A woman who marries, moves or corrects a birth date
now has to be corrected in every list that knows her, and
[the copies drift apart](/lectures/interoperability/records/).

All seven programs at our desk are among them. Each most likely has its own
clinic list, codes, rules on who may look and password too. Our list does not
record those, so <a href="#fig-mess" class="quarto-xref">Figure 1</a> draws them dashed.

<figure id="fig-mess">
<img src="figures/fig-mess-1.svg" alt="A grid. Seven rows name programs: health centre record, booking, pregnancy follow-up, laboratory orders, vaccinations, referral letters and insurer claims. Five columns name parts: patient list, clinic list, code list, permission and sign-in. Every one of the thirty-five cells is filled: each program has its own copy of each part." loading="lazy">
<figcaption>Figure 1: Seven invented programs at one desk, each with its own of everything. Solid: the invented list says it keeps its own patient list. Dashed: we assume it.</figcaption>
</figure>

The doctor points at the grid. "There. Thirty-five boxes. My program has five."

{{% lectures/code %}}

``` r
sum(apps$own_list)               # programs with their own patient list
```

    [1] 24

``` r
table(apps$user, apps$own_list)  # by who uses the program
```

                    
                      0  1
      data services   4  2
      health workers  3 12
      managers        6  2
      people          3  8

``` r
library(ggplot2)
# the seven programs of the desk, by their number on the list
desk <- c(13, 6, 17, 24, 19, 26, 32)
stopifnot(apps$own_list[desk] == 1)
short <- c("Health centre\nrecord", "Booking", "Pregnancy\nfollow-up",
           "Laboratory\norders", "Vaccinations", "Referral\nletters",
           "Insurer\nclaims")
part <- c("patient\nlist", "clinic\nlist", "code\nlist",
          "permis-\nsion", "sign-\nin")
mess <- expand.grid(program = 1:7, part = 1:5)
mess$known <- mess$part == 1
ggplot(mess, aes(part, program)) +
  geom_tile(data = mess[mess$known, ], width = 0.84,
            height = 0.74, fill = "#8a4b00") +
  geom_tile(data = mess[!mess$known, ], width = 0.84,
            height = 0.74, fill = "#f1e6d8", colour = "#8a4b00",
            linetype = "dashed", linewidth = 0.6) +
  scale_x_continuous(breaks = 1:5, labels = part, position = "top",
                     expand = expansion(add = 0.1)) +
  scale_y_reverse(breaks = 1:7, labels = short,
                  expand = expansion(add = 0.1)) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank(),
        axis.ticks = element_blank())
```

{{% /lectures/code %}}

## One enormous program

The doctor's program is a house poured from a single block of concrete. It has
one front door, one patient list and one password, which is a real gain. Now try
to move the kitchen.

A program in which everything is built into one piece is called a **monolith**.
Its pieces cannot be changed one at a time. Researchers who wanted to open up
electronic record systems complained of exactly this: one size has to fit most
users, changes are hard and dear, and only the few established sellers can invent
anything new.[^2]

A monolith can suit one hospital with one owner. In a province the midwife gets
whatever suited the accountant, and leaving means replacing everything at once.
We want the single patient list without the single block. Where does the cut
go?

## Build the pipes once

A city plan does not say what colour your kitchen is. It says where the roads and
water pipes run, who keeps them, and how a house connects. Then people build very
different houses.

In software, the shared part underneath is called a **digital health platform**.
The handbook defines it as common, reusable parts on which many different
programs are built. It is hidden from the user, like the staff behind the stage
of a theatre.[^3] Each shared part is a **building block**, or shared
service. Six come up again and again.

{{% lectures/table %}}
<div class="table-scroll">

| The question every program asks             | The shared service       |
|:--------------------------------------------|:-------------------------|
| Who is this patient, or this health worker? | Lists of people          |
| Which place is this?                        | A list of places of care |
| What does this code or word mean?           | A list of agreed codes   |
| May this be seen or sent?                   | A record of permission   |
| Who is at the keyboard?                     | One sign-in              |
| How does a message get there?               | An exchange layer        |

</div>
<!--slot-->
The building blocks. A program asks, and does not keep its own answer.
{{% /lectures/table %}}

A shared list should hold little. The handbook's registries, its word for these
lists, keep only what is needed to tell one person or place from another.
Findings and diagnoses belong elsewhere. A list that every program can consult
must not give away why somebody is on it.

Which parts belong underneath? The handbook's test is plain: a part that only one
program uses is not general, and stays where it is. Try it on three programs.

{{% lectures/walkthrough id="1" %}}
Which parts should be built once?
<!--slot-->

1.  Write down what the pregnancy follow-up, the laboratory and the claims program
    each need. All three want a patient list, a clinic list, codes and a sign-in.
    Each also has one thing of its own: a week-by-week chart, sample tracking, a
    price list.

2.  Built as silos, that is five parts, three times.

    3 × 5 = 15

3.  Count the parts that more than one program uses. These go underneath, once.

    4

4.  The rest stay with their program.

    3

{{% lectures/result %}}

The three programs need 15 parts as silos and 7 with
sharing. The chart, the samples and the prices stay with their owners.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# what three programs need: our own, invented shopping lists
common <- c("patient list", "clinic list", "codes", "sign-in")
needs <- list(pregnancy  = c(common, "week-by-week chart"),
              laboratory = c(common, "sample tracking"),
              claims     = c(common, "price list"))
used <- table(unlist(needs))
used
```

           clinic list              codes       patient list         price list 
                     3                  3                  3                  1 
       sample tracking            sign-in week-by-week chart 
                     1                  3                  1 

``` r
shared <- sum(used > 1)
alone <- sum(used == 1)
c(as_silos = sum(used), with_sharing = shared + alone)
```

        as_silos with_sharing 
              15            7 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The saving grows with each program that joins, since it brings only what is its
own. In <a href="#fig-plan" class="quarto-xref">Figure 2</a> the programs stand above and the shared services below. The
empty dashed box is the next program, which arrives with less to build.

<figure id="fig-plan">
<img src="figures/fig-plan-1.svg" alt="A drawn scheme in three layers. Top: seven programs as separate boxes, health centre record, booking, pregnancy, laboratory, vaccinations, referrals and claims, and an eighth dashed box for the next one. Middle: one long bar, the exchange layer. Bottom: six shared services, patients, health workers, places, codes, permission and sign-in." loading="lazy">
<figcaption>Figure 2: A plan for the invented desk. Programs above may differ and be replaced. The exchange layer and the shared services below are built once.</figcaption>
</figure>
{{% lectures/takeaway %}}

Build once what every program needs. Leave free what only one program needs.

{{% /lectures/takeaway %}}

Such a plan, saying which parts are shared, who owns each and how programs
connect, is called a **national blueprint**, even when, like ours, it serves a
province. A community called OpenHIE (open health information exchange)
publishes one that countries can adapt.[^4]

{{% lectures/deeper %}}
What the OpenHIE blueprint draws
<!--slot-->

Version 5.2 of the specification sorts the parts into four groups.

At the edge are the point-of-service programs, used by clinicians and community
health workers. All their messages go through an **interoperability layer**, the
single entry to the shared part, which routes them, checks which system is
calling and keeps a log. Behind it are registry services: for patients (called
the client registry), places, health workers, products and clinical terms. A
further group serves whole fields of work: a shared health record, supplies,
routine statistics, and finance and insurance.

Among its principles is that parts should be swappable, with clear standard
interfaces so that a country can choose different software for each. Why a middle
point helps and what it costs is in
[Where Should the Records Live?](/lectures/interoperability/exchange/)

{{% /lectures/deeper %}}

Shared does not mean safe. A shared service that stops can take every program
above it along ([more on that](/lectures/digital-health/reliability/)). And one
patient list is handier for the curious as well as for the nurse, so it needs
[rules and logs](/lectures/interoperability/access/).

{{% lectures/code %}}

``` r
name <- c("Health centre", "Booking", "Pregnancy", "Laboratory",
          "Vaccinations", "Referrals", "Claims", "the next one")
above <- data.frame(x = rep(c(2.5, 7.5), 4),
                    y = rep(c(12.1, 10.7, 9.3, 7.9), each = 2),
                    name)
below <- data.frame(x = rep(c(2.5, 7.5), 3),
                    y = rep(c(3.9, 2.5, 1.1), each = 2),
                    name = c("Patients", "Health workers", "Places",
                             "Codes", "Permission", "Sign-in"))
box <- function(data, ...) {
  geom_rect(data = data, aes(xmin = x - 2.35, xmax = x + 2.35,
            ymin = y - 0.55, ymax = y + 0.55), ...)
}
ggplot(mapping = aes(x, y)) +
  box(above[1:7, ], fill = NA, colour = "#8a4b00",
      linewidth = 0.8) +
  box(above[8, ], fill = NA, colour = "#8a4b00",
      linetype = "dashed", linewidth = 0.8) +
  box(below, fill = "#0f7981", colour = NA) +
  geom_text(data = above, aes(label = name)) +
  geom_text(data = below, aes(label = name), colour = "white") +
  annotate("rect", xmin = 0.15, xmax = 9.85, ymin = 5.75,
           ymax = 6.85, fill = "#161c26") +
  annotate("text", x = 5, y = 6.3, label = "Exchange layer",
           colour = "white") +
  annotate("text", x = 5, y = 13.2, fontface = "bold",
           label = "Programs: free to differ") +
  annotate("text", x = 5, y = 5.1, fontface = "bold",
           label = "Shared: built once") +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.4, 13.6),
                  expand = FALSE) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## A road with rules

"So we pour everything into one big store," says the director, who has just
arrived. Sharing a service does not require that.

**X-Road** is free software for exchanging data between organisations, best known
from Estonia, Finland and Iceland. Think of a road that only registered vehicles
may use, with a logbook at both ends. Each organisation joins after its identity
has been checked. Messages are encrypted, signed and logged. The organisation
that holds the data decides who may ask for what.[^5]

What X-Road leaves alone is as telling. It keeps no central copy of the data and
has no middleman: data go straight from the holder to the asker. It does not convert
data from one form to another. It checks which organisation is calling, and
leaves it to that organisation to check which person is at its
keyboard.[^6]

A road does not make the parcel readable. If one program writes a diagnosis
as a number and the other expects a word, they still need
[agreed codes](/lectures/interoperability/terminology/). So two programs can be
joined by X-Road and understand nothing of each other.

## Parts you can change

The wall socket is a modest wonder. You can replace the lamp without rewiring the
house, because the shape of the plug is published and everybody keeps to it.

For programs the plug is an **interface**: the agreed way in which one asks
another for something. It is an **open interface** when its description is
published, so that any maker may build to it. Mandl and Kohane argued in 2009
that health care needed a flexible base on which others can innovate. Their team
later described the idea as a platform with **substitutable** apps: install one,
dislike it, put in another, and keep the data.[^7]

The team also warned that this is a high bar, since every app must understand the
data in the same way. A socket that fits a plug carrying the wrong voltage is no
gift.

{{% lectures/deeper %}}
A standard on paper, then software
<!--slot-->

A published standard is a start. Kapitan and colleagues argue that open standards
are necessary and not enough: one also needs working open software that others can
run and extend, and parts that fit around it. They observe that health
information exchange in low and middle income countries is converging on FHIR, a
standard we [met earlier](/lectures/interoperability/resources/), and expect the
open software built for it to matter there.[^8]

When buying, then, ask to see the interface in use by somebody else's program. A
document that promises one is easy to write.

{{% /lectures/deeper %}}

A health platform may stand on something wider, **digital public
infrastructure**. In 2023 the leaders of the G20, a group of large economies,
described it as a set of shared digital systems, used by public
and private bodies, which can be built on open standards and open
software.[^9] The handbook advises a health platform to borrow what government
already runs, such as identity numbers for citizens. Borrow them, then, and still
treat the person who has none.

## From here to there, on a working day

The director asks on which day the seven programs will be switched off. On none.
Every day has patients.

The handbook notes that most countries already have systems running, and that
building from them is then likely the practical way.[^10] We put it in five
steps.

1.  **List what runs.** For each program: who uses it, how much, what it keeps,
    who pays and until when.
2.  **Sort it.** Keep it as it is, change it, or retire it. A program hardly
    anybody uses is a candidate for the third.
3.  **Pick one shared service**, small, needed by many, with an owner. A list of
    places is often the first to be standardised.
4.  **Connect one program.** Its screen stays. Behind the screen it now asks the
    shared service. Run old and new side by side until they agree, then close the
    old list.
5.  **Change the buying rules.** A new program must be able to use the shared
    services, and hand its data out.

Then repeat, in rounds small enough to undo.

Step one turns up something urgent. Of the 24 programs with
their own patient list, 8 have money that ends in 2024 or has ended
already, the pregnancy follow-up at our desk among them. Somebody must get those
lists out in a form that another program can read, or the plan will be tidier
than intended.

The first shared list, of places, will not save the nurse a single name. It shows
whether the province can run a service that many rely on, before it tries the
list of people, where a mistake
[joins two patients into one](/lectures/interoperability/identity/).

{{% lectures/deeper %}}
Two ways to build a platform
<!--slot-->

The handbook describes two. In the **ground-up** way you design and build the
shared parts, fill the lists with data, and only then connect programs. In the
**hub** way you start from programs already in use, let one share a part, such as
its list of health workers, with its neighbours, and later join these small
platforms into one.

Our own reading: the first is tidier and asks for money and patience before
anybody benefits, while the second shows results sooner and can leave several
half-platforms that disagree. The handbook ranks no area of health work above
another. Where to begin depends on which problem hurts most.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# own patient list, and money that ends in 2024 or before
ending <- apps$own_list == 1 & !is.na(apps$until) &
  apps$until <= 2024
sum(ending)
```

    [1] 8

``` r
desk[ending[desk]]  # which of the seven at the desk
```

    [1] 17

{{% /lectures/code %}}

## On Monday

Why does the nurse type one name seven times? Seven programs were each built to
stand alone, and no plan said which parts they should share. A plan can leave the
houses to their owners. It has to choose the roads and pipes, and say who keeps
them.

Questions to take to a meeting:

- Which parts are we building for the second time?
- Who owns each shared service, and who answers when it stops?
- Can we get our data out, and swap this program for another?
- What is the first step that helps somebody, and how would we undo it?

So one shared list comes first. Of what, and whose? Start with something simple:
the clinics themselves. Three offices in our province can already tell you how
many there are, which is two offices too many. That is the next chapter,
[Three Lists of the Same Clinics](/lectures/digital-health/registries/).

[^1]: World Health Organization and International Telecommunication Union
    (2020). *Digital Health Platform Handbook: Building a Digital Information
    Infrastructure (Infostructure) for Health*. Section 2.
    <https://www.itu.int/dms_pub/itu-d/opb/str/D-STR-E_HEALTH.10-2020-PDF-E.pdf>

[^2]: Mandl KD, Mandel JC, Murphy SN, et al. (2012). The SMART Platform:
    early experience enabling substitutable applications for electronic health
    records. *Journal of the American Medical Informatics Association*.
    <https://doi.org/10.1136/amiajnl-2011-000622>

[^3]: WHO and ITU, *Digital Health Platform Handbook*, sections 2,
    3 and 5: the definition, the test for what to share, what a registry stores,
    and borrowing from government.

[^4]: OpenHIE (2024). *OpenHIE Architecture Specification*, version 5.2.
    <https://guides.ohie.org/arch-spec>

[^5]: Nordic Institute for Interoperability Solutions. *X-Road*: data
    exchange, technology overview and implementation models.
    <https://x-road.global/data-exchange>

[^6]: Nordic Institute for Interoperability Solutions (2023). *X-Road
    Architecture*, version 1.13, design goals.
    <https://github.com/nordic-institute/X-Road/blob/7.4.0/doc/Architecture/arc-g_x-road_arhitecture.md>

[^7]: Mandl KD, Kohane IS (2009). No small change for the health information
    economy. *New England Journal of Medicine*.
    <https://doi.org/10.1056/NEJMp0900411>. Only its opening was open to us.
    That it proposed substitutable apps is as its authors recall in the paper on
    SMART cited above.

[^8]: Kapitan D, Heddema F, Dekker A, et al. (2025). Data interoperability
    in context: the importance of open-source implementations when choosing open
    standards. *Journal of Medical Internet Research*.
    <https://doi.org/10.2196/66616>

[^9]: G20 (2023). *New Delhi Leaders' Declaration*, section on digital public
    infrastructure. <https://g20.utoronto.ca/2023/230909-declaration.html>

[^10]: WHO and ITU, *Digital Health Platform Handbook*, sections 4 and 6:
    sorting the existing programs, the two ways of building, and the order of
    work.
