---
title: An App for Everything
description: >-
  Forty health programs are in use in one invented province, and somebody wants
  a forty-first. We sort them by who uses them and by the problem each is for,
  and count the patient lists, downloads and end dates on the way.
date: 2024-01-06T00:00:00.000Z
weight: 10
tags:
  - digital-health
  - health-informatics
  - r
params:
  kind: lecture
---


The ministry telephones the clinic on a morning in January. "We want a record
from every place of care in the province, every day," says the voice, "and we
want to hear on one page how you would do it."

You look after the numbers at this heart clinic, in the capital of an invented
province of ten districts with 120 places of care. Most of your time goes on a
folder of 303 patients examined at the Cleveland Clinic in the 1980s, which a
senior doctor keeps asking about. The folder has nothing to say about a
province. A letter follows the call, and with it an envelope that holds a list
of the health programs already in use there.

The director of the clinic thinks the job is nearly done. The province already
has a **platform**, the computers and services that all its programs share. A
pilot in a few places went well, and its chart hangs framed on the director's
wall. "Nearly every place is on it by now," says the director, pointing at the
frame. "What we need is one app that does everything."

The doctor wants to know what a patient would get from that. The engineer, who
arrived this week with a laptop and a torch, wants to know what happens when it
breaks. Before anybody adds to the list we want to know what is on it. It is
invented, like the province, and it has 40 lines. A program that
runs on a telephone is often called an app.

{{% lectures/code %}}

``` r
apps <- read.csv("../files/apps.csv")  # invented, one line a program
users <- table(factor(apps$user, levels = c("people",
  "health workers", "managers", "data services")))
users
```

            people health workers       managers  data services 
                11             15              8              6 

{{% /lectures/code %}}

## Several words for nearly one thing

A parent gets a text message about a child's vaccination. A nurse sends a
photograph of a rash to a specialist in the city. A manager at a desk reads the
temperature of a vaccine fridge far away. These have little in common beyond
health and a machine that handles information.

All of them count as **digital health**, which means information and
communication technology used for health. That long phrase covers computers,
telephones, networks and what runs on them. You will also meet older words, each
stressing something different.

{{% lectures/table %}}
<div class="table-scroll">

| Word | What it stresses |
|:-----------------------------------|:-----------------------------------|
| eHealth | Computers and networks in support of health |
| mHealth | Mobile telephones and other wireless devices |
| Telehealth or telemedicine | The distance between the two ends |
| Digital health | All of these, and newer things such as artificial intelligence |

</div>
<!--slot-->
Older words, and the one that now covers them.
{{% /lectures/table %}}

The World Health Organization (WHO) uses digital health as the umbrella word. It
takes in eHealth, which in turn takes in mHealth.[^1] A meeting can
spend an hour on the borders and get nowhere. A review that went looking for
definitions of eHealth found 51 different ones. Health and technology ran
through them, and there was no clear agreement on what the word meant.[^2] So
when somebody offers us a "digital health solution", we ask what it does and for
whom.

{{% lectures/deeper %}}
Where 51 definitions came from
<!--slot-->

The authors searched research databases and the web for definitions in English,
up to June 2004. The databases gave 10 and the web another 41. The shortest had 3
words and the longest 74.

Besides health and technology, some definitions brought in buying and selling,
activities, the people concerned, results, place or a new way of thinking about
care.
eHealth was a young word and was being pulled in several directions. The review
describes how people used it. It cannot settle how they should.

Telemedicine has a definition of its own in WHO's global strategy: care delivered
"where distance is a critical factor". It can join a patient to a health worker,
or one health worker to another.

{{% /lectures/deeper %}}

## Sort by who holds it

A ring of forty keys can be sorted by size or by colour, but the useful way is
by the door that each one opens. For a program, a good first question is who
uses it.

To sort things so that two people put the same one in the same place, we need an
agreed set of labelled shelves, called a **classification**. WHO published a second edition of its
classification for digital health in 2023.[^3] It groups what technology can
do by the main user.

{{% lectures/table %}}
<div class="table-scroll">

| WHO's words | Ours | Think of |
|:-----------------------|:-----------------------|:-----------------------|
| Persons | People | A patient, a parent |
| Healthcare providers | Health workers | The nurse at the desk |
| Health management and support personnel | Managers | Whoever orders the medicines |
| Data services | Data services | The pipes behind the others |

</div>
<!--slot-->
The four groups.
{{% /lectures/table %}}

The last is not a group of people. It holds work on the data themselves, such as
storing, moving and protecting them, which the other three lean on.

{{% lectures/walkthrough id="1" %}}
Where do five of the forty belong?
<!--slot-->

1.  **Number 1**, a text message that reminds parents of a vaccination. The clinic
    sends it, but it is meant for the parent: people.

    WHO's shelf 1.1.3, reminders to persons.

2.  **Number 9**, a program for reporting that a medicine has run out. The
    missing medicine is a manager's job, but a member of the public holds the
    telephone: people.

    Shelf 1.5.1, feedback from persons.

3.  **Number 22**, video visits. There is a patient at one end. WHO still files
    a consultation between a distant patient and a health worker under health
    workers.

    Shelf 2.4.1.

4.  **Number 28**, the stock of vaccines and their temperature. A fridge has no
    symptoms. Watching it is part of running the system: managers.

    Shelf 3.2.3.

5.  **Number 38**, passing records between hospitals. It moves data from one
    program to another: data services.

    Shelf 4.4.

{{% lectures/result %}}

People get 2 of the five, and health workers, managers and
data services 1 each. The shelf follows the main user,
whatever the subject.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
five <- apps[apps$app %in% c(1, 9, 22, 28, 38), ]
five[, c("app", "what", "user")]
```

       app                                                what           user
    1    1 reminders by text message to come for a vaccination         people
    9    9               reporting that a medicine has run out         people
    22  22                                        video visits health workers
    28  28             stock of vaccines and their temperature       managers
    38  38                   passing records between hospitals  data services

``` r
table(factor(five$user, levels = names(users)))
```

            people health workers       managers  data services 
                 2              1              1              1 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We chose the shelves ourselves, and a colleague might argue about one. <a href="#fig-forty" class="quarto-xref">Figure 1</a>
shows all 40 sorted the same way.

<figure id="fig-forty">
<img src="figures/fig-forty-1.svg" alt="Forty numbered squares in four blocks: 11 programs for people, 15 for health workers, 8 for managers and 6 data services. Most squares for people and health workers are filled, which means that the program keeps its own patient list; few for managers and data services are. Three squares have a thick brown frame, meaning that no problem is named: numbers 4, 10 and 37." loading="lazy">
<figcaption>Figure 1: The 40 invented programs by their main user. Each square is one program, with its number.</figcaption>
</figure>

Health workers have the most programs. A count of programs says nothing of how
much each one carries, though. One store of medical pictures may matter more than
several step counters.

{{% lectures/deeper %}}
The rest of WHO's classification
<!--slot-->

The classification looks at a tool in three ways. First, the problem it
addresses, in nine families: information, availability, quality, acceptability,
utilisation, efficiency, cost, accountability and equity. Second, what the
technology does, numbered as for the five programs above: 1.1.3 sits inside 1.1,
messages aimed at persons, and that inside 1, persons. Third, the kind of software or
service that delivers it, in five families, from those used at the point of care
to registries and surveillance.

It is a shared language for describing tools, useful for listing what a country
has and finding gaps and copies. It does not say whether any tool works.

{{% /lectures/deeper %}}
{{% lectures/deeper %}}
The forty programs, one by one
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| No. | What it does | The problem it names |
|----:|:----------------------------------------|:--------------------------|
| 1 | reminders by text message to come for a vaccination | missed vaccinations |
| 2 | reminders to take tablets | tablets forgotten |
| 3 | reading about pregnancy week by week | questions between visits |
| 4 | counting steps | (none named) |
| 5 | diary of blood pressure at home | pressure seen too seldom |
| 6 | booking a visit | long queue at the desk |
| 7 | asking a nurse by chat | far from a health centre |
| 8 | finding the nearest open clinic | people travel to closed doors |
| 9 | reporting that a medicine has run out | medicines missing |
| 10 | breathing exercises for stress | (none named) |
| 11 | looking at one's own laboratory results | results not collected |
| 12 | electronic record of a hospital | paper records lost |
| 13 | electronic record of a health centre | paper records lost |
| 14 | electronic record of a private clinic | paper records lost |
| 15 | follow-up of tuberculosis | treatment broken off |
| 16 | follow-up of HIV | treatment broken off |
| 17 | follow-up of pregnancies | danger signs missed |
| 18 | growth of children | poor growth seen late |
| 19 | vaccinations given | missed vaccinations |
| 20 | checklist for a sick child | steps left out |
| 21 | asking a specialist about a photograph | no specialist nearby |
| 22 | video visits | far from a health centre |
| 23 | dose calculator | wrong dose |
| 24 | laboratory orders and results | results late |
| 25 | training videos for nurses | no time to travel to training |
| 26 | referral letters | patients arrive without a letter |
| 27 | stock of medicines | medicines missing |
| 28 | stock of vaccines and their temperature | vaccines spoilt |
| 29 | staff lists and holidays | shifts not filled |
| 30 | salaries | late pay |
| 31 | repair of equipment | broken machines forgotten |
| 32 | claims to the insurer | late payment |
| 33 | deaths and births | deaths not counted |
| 34 | ambulances | ambulance too late |
| 35 | monthly counts of diseases | outbreaks seen late |
| 36 | map of health centres | nobody knows what is where |
| 37 | dashboard for the governor | (none named) |
| 38 | passing records between hospitals | story of the patient in pieces |
| 39 | store of medical pictures | pictures lost |
| 40 | one sign-in for staff | twelve passwords |

</div>
<!--slot-->
All invented.
{{% /lectures/table %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
apps$group <- factor(apps$user, levels = names(users))
place <- ave(apps$app, apps$group, FUN = seq_along) - 1
top <- c(0, 3.2, 6.4, 8.6)  # where each block starts
apps$x <- place %% 8 + 1
apps$y <- top[apps$group] + place %/% 8 + 1
apps$list <- ifelse(apps$own_list == 1, "Own patient list",
                    "No list")
apps$named <- ifelse(apps$problem == "", "No problem named",
                     "Problem named")
heads <- data.frame(y = top + 0.2,
  label = paste0(c("People", "Health workers", "Managers",
                   "Data services"), ": ", users))
ggplot(apps, aes(x, y)) +
  geom_tile(aes(fill = list, colour = named, linewidth = named),
            width = 0.84, height = 0.82) +
  geom_text(aes(label = app),
            colour = ifelse(apps$own_list == 1, "white", "#161c26")) +
  geom_text(data = heads, aes(x = 0.55, label = label), hjust = 0,
            fontface = "bold") +
  scale_fill_manual(values = c("No list" = "white",
    "Own patient list" = "#0f7981"), name = NULL) +
  scale_colour_manual(values = c("Problem named" = "#0f7981",
    "No problem named" = "#8a4b00"), name = NULL) +
  scale_linewidth_manual(values = c("Problem named" = 0.5,
    "No problem named" = 2), name = NULL) +
  scale_x_continuous(limits = c(0.5, 8.5), expand = c(0, 0.05)) +
  scale_y_reverse() +
  guides(fill = guide_legend(order = 1,
           override.aes = list(colour = "#0f7981", linewidth = 0.5)),
         colour = guide_legend(override.aes = list(fill = "white")),
         linewidth = guide_legend(override.aes = list(fill = "white"))) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank(),
        legend.box = "vertical",
        legend.spacing.y = grid::unit(0, "pt"))
```

{{% /lectures/code %}}

## One program, several jobs

A thermometer measures a temperature. A ward that takes every temperature at six
in the morning, and calls a doctor about a high one, runs a service with the same
thermometer.

Three words keep these apart. A **function** is one thing that technology can do,
such as sending a reminder. WHO calls it a digital health intervention, and it is
what the numbered shelves hold. A **program** is the software that somebody opens,
and it may do one function or a dozen. A **service**, as we use the word, is the
program together with the people and the routine behind it, so that somebody ends
up helped. In number 7 of our list, asking a nurse by chat, the program would
still open without the nurse, but the patient would get no answer.

The list counts programs, and 37 of them name a problem. Between
them they name only 31 different ones. The electronic
records of the hospital, the health centre and the private clinic, for instance,
all exist because paper records get lost. That is one job in three programs, and
they might well share parts.

{{% lectures/code %}}

``` r
named <- apps$problem[apps$problem != ""]
length(named)
```

    [1] 37

``` r
length(unique(named))
```

    [1] 31

``` r
table(named)[table(named) > 1]
```

    named
    far from a health centre        medicines missing      missed vaccinations 
                           2                        2                        2 
          paper records lost     treatment broken off 
                           3                        2 

{{% /lectures/code %}}

## Start from the problem

A doctor hears the complaint before writing a prescription. A program can run
for years without anybody asking what complaint it answers.

WHO's classification calls the complaint a **health system challenge**, meaning
a need or gap that gets in the way of health services. One of its examples is
"loss to follow-up", which at a desk sounds like "the person did not come back
for their appointment". We will say **health problem**.

In our list 3 of the 40 programs name none.
They count steps, teach breathing exercises for stress and put summary numbers on
a screen for the governor, known as a dashboard. They have the thick frames in
<a href="#fig-forty" class="quarto-xref">Figure 1</a>. That does not make them useless, since walking does people good. But
until a problem is written down, nobody can say what success would look like or
what would be lost if the program stopped.

"What do we lose if it goes?" asks the engineer, about the dashboard. "What does
a patient get from it?" asks the doctor. Neither gets an answer.

The director's one app faces the same test. Somebody has to say which problem it
would ease first, and for whom. It should also say which of the 40 it
would replace, because if it replaces none, the province has one more thing to
look after.

## Twenty-four lists of patients

A family's new telephone number is often saved in six places and corrected in
only one.

{{% lectures/keynumber %}}
24
<!--slot-->

of the 40 programs in our invented list keep a patient list of their
own.

{{% /lectures/keynumber %}}

They are the filled squares. They make up 8 of the
11 programs for people and 12 of the
15 for health workers, but only 2
of the 8 for managers and 2 of the
6 data services.

For a patient, this could mean being typed in to book a visit, again to be
followed through a pregnancy and again for the child's growth, perhaps spelt
differently each time. Our list cannot say how often that happens, and telling
that two entries are [one person](/lectures/interoperability/identity/) is a
craft of its own. Each list is also one more place from which names and illnesses
can leak, and one more for somebody to guard.

{{% lectures/code %}}

``` r
sum(apps$own_list)
```

    [1] 24

``` r
rbind(with_list = tapply(apps$own_list, apps$group, sum),
      programs = users)
```

              people health workers managers data services
    with_list      8             12        2             2
    programs      11             15        8             6

{{% /lectures/code %}}

## Downloaded, and then

A gym has many names on its list of members and fewer people coming through the
door. Programs have two numbers like that. One counts **downloads**, the times a
program was fetched on to a telephone. The other counts **active users**, here
the people who used it last month.

Of our programs, 12 can be downloaded. Together they have
713,100 downloads and 61,990 active users,
about 9 for every 100
downloads. Somebody who used two of them is counted twice.

<figure id="fig-used">
<img src="figures/fig-used-1.svg" alt="Horizontal bars for 12 downloadable programs, each a pale bar of 100 with a dark part at its start. The dark part is largest for looking at one's own laboratory results, about a third, and for booking a visit, about a quarter. For most programs it is under a tenth, and for video visits it can hardly be seen." loading="lazy">
<figcaption>Figure 2: For every 100 downloads, the people who used the program last month. Number of downloads on the right. All invented.</figcaption>
</figure>

A download is counted once and stays counted, and
somebody who read about pregnancy week by week is meant to stop after the birth.
So a short bar in <a href="#fig-used" class="quarto-xref">Figure 2</a> is a reason to ask why. When somebody quotes
downloads, the number to ask for is how many used the program last month. Even
that says nothing about whether anybody was
[helped by it](/lectures/digital-health/evidence/).

{{% lectures/code %}}

``` r
dl <- apps[apps$downloads > 0, ]
nrow(dl)
```

    [1] 12

``` r
sum(dl$downloads)
```

    [1] 713100

``` r
sum(dl$active)
```

    [1] 61990

``` r
short <- c("2" = "Tablet reminders", "3" = "Pregnancy reading",
  "4" = "Counting steps", "5" = "Pressure diary",
  "6" = "Booking a visit", "7" = "Nurse by chat",
  "8" = "Nearest clinic", "9" = "Medicine run out",
  "10" = "Breathing", "11" = "Own lab results",
  "22" = "Video visits", "23" = "Dose calculator")
dl$name <- short[as.character(dl$app)]
dl$used <- 100 * dl$active / dl$downloads
dl$name <- reorder(dl$name, dl$used)
ggplot(dl, aes(y = name)) +
  geom_col(aes(x = 100), fill = "#e4f0f1", width = 0.7) +
  geom_col(aes(x = used), width = 0.7) +
  geom_text(aes(x = 98, label = format(downloads, big.mark = ",",
                                       trim = TRUE)), hjust = 1) +
  scale_x_continuous(breaks = 0:4 * 25, expand = c(0, 0),
                     limits = c(0, 101)) +
  labs(x = "Used last month, per 100 downloads", y = NULL) +
  theme(panel.grid.major.y = element_blank(),
        plot.title.position = "plot")
```

{{% /lectures/code %}}

## Money with a date on it

A program needs money every year, and some have it only until a set date. Where
that year is known, the list notes it.

{{% lectures/table %}}
<div class="table-scroll">

| Money ends   | Programs |
|:-------------|---------:|
| 2023         |        6 |
| 2024         |       11 |
| 2025         |        7 |
| 2026         |        3 |
| No end named |       13 |

</div>
<!--slot-->
The invented list, read in January 2024.
{{% /lectures/table %}}

For 17 of the 40, the money ends in 2024 or has ended
already. Number 17, the follow-up of pregnancies, had money only until 2023, yet
380 people used it last month, and the women it follows are still
pregnant in January. A program with no end year named may also run out of money
one day. [Who pays after the start](/lectures/digital-health/ownership/) is a
large question of its own.

{{% lectures/code %}}

``` r
ends <- table(apps$until, useNA = "always")
ends
```

    2023 2024 2025 2026 <NA> 
       6   11    7    3   13 

``` r
by_2024 <- !is.na(apps$until) & apps$until <= 2024
sum(by_2024)
```

    [1] 17

{{% /lectures/code %}}

## What WHO had already said

In 2019 WHO issued a
guideline on a handful of things that a mobile telephone can do for a health
system. It recommended most of them only under stated conditions, and warned that
none can stand in for health workers, money, leadership or essential medicines.
Its global strategy for 2020 to 2025 asks countries to learn
from each other, to have a national plan, to settle who is in charge and to put
people at the centre.[^4]

{{% lectures/deeper %}}
What the 2019 guideline said yes to
<!--slot-->

The guideline has ten recommendations. Eight hold only in certain conditions, one
also only within careful research, and one has no such limit but says to add to
what is there.

{{% lectures/table %}}
<div class="table-scroll">

| Use of a mobile telephone | The condition, in short |
|:-----------------------------------|:-----------------------------------|
| Notifying births | Somebody can act on the notice |
| Notifying deaths | As for births, and only within careful research |
| Reporting stock levels | The supply system can respond |
| Patient to health worker at a distance | Adds to care; safety and privacy are watched |
| Health worker to health worker | Safety and privacy are watched |
| Messages on sexual, maternal and child health | Sensitive content and privacy are dealt with |
| Advice to health workers on decisions | For tasks they may already do |
| Tracking patients, with that advice | The system can support both |
| The same, with messages to patients | As above, and privacy is dealt with |
| Training health workers | Recommended, to add to other teaching |

</div>
<!--slot-->
Our summary. The wording and the exact conditions are in the guideline.
{{% /lectures/table %}}

The list covers chosen uses only. Silence about something else is not a no.

{{% /lectures/deeper %}}

## Five questions for Monday

We can now tell the ministry what the envelope holds. Of the forty,
11 are mainly for people, 15 for
health workers, 8 for managers and
6 work on the data behind them. Most name a problem,
though we cannot yet tell whether they ease it.

{{% lectures/takeaway %}}

The 40 programs name 31 different health
problems and 3 name none, 24 keep a
patient list of their own, and for 17 the money ends in 2024 or has
ended.

{{% /lectures/takeaway %}}

Before any program joins them or stays, we want five answers.

1.  Which health problem is it for, and whose?
2.  Who is the main user, and which function does that user need?
3.  Which of the programs we have does this already?
4.  Does it keep its own list of patients?
5.  Who used it last month, and who pays next year?

The director writes "everything" beside the first question, looks at it, and
crosses it out.

[^1]: World Health Organization (2019). *WHO guideline: recommendations on
    digital interventions for health system strengthening*. Executive summary:
    background, recommendations and their conditions.
    <https://www.who.int/publications/i/item/9789241550505>

[^2]: Oh H, Rizo C, Enkin M, Jadad A (2005). What is eHealth (3): a systematic
    review of published definitions. *Journal of Medical Internet Research*.
    <https://doi.org/10.2196/jmir.7.1.e1>

[^3]: World Health Organization (2023). *Classification of digital
    interventions, services and applications in health*, 2nd edition.
    <https://www.who.int/publications/i/item/9789240081949>. The numbered list is
    also a code system:
    <https://smart.who.int/base/CodeSystem-CDHIv2.html>

[^4]: World Health Organization (2021). *Global strategy on digital health
    2020-2025*, strategic objectives and glossary.
    <https://www.who.int/publications/i/item/9789240020924>
