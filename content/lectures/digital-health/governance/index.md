---
title: Who Decides?
description: >-
  Six people at one table have each brought a standard of their own. We give
  every decision exactly one name, and compare what is decided where when a
  country builds its system from the top, the bottom or the middle.
date: 2024-04-06T00:00:00.000Z
weight: 140
tags:
  - digital-health
  - governance
  - standards
  - r
params:
  kind: lecture
---


We can now [tell a good program from a popular
one](/lectures/digital-health/evidence/). Somebody still has to decide which
ones the province gets.

So six people sit down at one table: the doctor, the engineer, the records
officer, the director, the health officer and the statistician. Province and meeting
are invented. You have a chair and no vote.

The health officer opens. "What we need is a standard." Everybody agrees at
once. It is the last time for a while.

Each has brought one. The doctor unfolds the referral letter that the hospital
has used for years. The records officer puts down the patient register. The
health officer has the ministry's monthly form, and the statistician a list of
codes for diseases. The director holds up a brochure: the system bought last
spring "is already a standard". The engineer has brought an international one,
and adds that most of its boxes may be left empty.

"So which is the standard?" asks the engineer. "And who would tell us if it
changed?"

## Six good answers to six questions

None of the six is bad, and each answers its owner's question. The letter
helps the next doctor to treat. The register finds a patient who comes back. The
monthly form counts, and the codes make two counts comparable. The new system
serves the hospital that bought it.

A **standard** is an agreed way of writing something down, so that somebody who
never met the writer can still read it. The engineer's is FHIR (Fast Healthcare
Interoperability Resources), for passing health records between programs.
[Optional Means Missing](/lectures/interoperability/profiles/) shows how such a
wide form is narrowed to a list of promises, and how a program is tested against
it.

The province first needs something small: a list of what must travel with a
patient from one program to another. Name, date of birth, a number, allergies,
medicines taken now. We shall call it the **patient card**, though it need never
be printed.

Why choose one at all? In our invented list of 40 programs, 24 keep a
patient list of their own. If every two of them agreed their own way of handing a
patient over, there would be 24 × 23 / 2 = 276
agreements to keep alive. With one card each program agrees once, which makes
24. Before asking whose card, the table has to settle who may answer that.

{{% lectures/code %}}

``` r
apps <- read.csv("../files/apps.csv")  # invented: 40 programs
own <- sum(apps$own_list)  # keep a patient list of their own
c(programs = own, pairwise = choose(own, 2), with_one_card = own)
```

         programs      pairwise with_one_card 
               24           276            24 

{{% /lectures/code %}}

## One name on each line

A meeting can agree on everything and decide nothing, when each person leaves
believing that somebody else has it. The remedy fits on one sheet: each decision,
and beside it one name. We call the sheet a **decision table**. It is the
plainest part of **governance**, which settles who may decide what, who must be
asked first, and how everybody else finds out.

To forget nothing, we borrow a checklist. In 2012 the World Health Organization
(WHO) and the International Telecommunication Union (ITU), the United Nations
agency for telecommunications, published a toolkit for national plans. It names
seven parts: leadership and governance; strategy and investment; services and
applications; infrastructure; standards and interoperability (one program can
pass information on and another can use it); legislation, policy and compliance;
and workforce.[^1] That makes seven lines to fill.

{{% lectures/walkthrough id="1" %}}
Who decides what, among six people?
<!--slot-->

1.  Write one decision for each of the seven parts, as a question that can be
    answered. "Standards" is a heading. "What goes on the patient card?" can be
    decided.

2.  Go round the table and let each say "that is mine". Count the claims, line by
    line, from leadership to workforce.

    2, 2, 3, 1, 6, 0, 0

3.  Add them up.

    14 claims on 7 decisions

4.  Where there are several, keep one: the person who will live with the result
    and can be found on Monday. The others become people to ask. The card, claimed
    by all 6, goes to the records officer, who meets every patient
    it gets wrong.

5.  Where there is none, somebody must take it. Testing programs goes to the
    statistician. Training goes to a nurse, and at this point somebody notices
    that there is no nurse in the room.

{{% lectures/result %}}

14 claims have become 7 decisions with one name
each, and the table needs another chair.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
decision <- c("Who settles a quarrel",
  "What gets money next year", "Which programs clinics may use",
  "Where the shared computers stand",
  "What goes on the patient card",
  "Whether a program passes the rules",
  "Who is trained, and when")
claimed <- list(
  c("director", "health officer"),
  c("director", "health officer"),
  c("director", "doctor", "health officer"),
  "engineer",
  c("doctor", "engineer", "records officer", "director",
    "health officer", "statistician"),
  character(0),
  character(0))
claims <- lengths(claimed)
data.frame(decision, claims)
```

                                decision claims
    1              Who settles a quarrel      2
    2          What gets money next year      2
    3     Which programs clinics may use      3
    4   Where the shared computers stand      1
    5      What goes on the patient card      6
    6 Whether a program passes the rules      0
    7           Who is trained, and when      0

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/table %}}
<div class="table-scroll">

| Part           | Decision                           | One name        |
|:---------------|:-----------------------------------|:----------------|
| Leadership     | Who settles a quarrel              | Health officer  |
| Money          | What gets money next year          | Director        |
| Programs       | Which programs clinics may use     | Doctor          |
| Machines       | Where the shared computers stand   | Engineer        |
| Standards      | What goes on the patient card      | Records officer |
| Law and checks | Whether a program passes the rules | Statistician    |
| People         | Who is trained, and when           | A nurse         |

</div>
<!--slot-->
The decision table of an invented province.
{{% /lectures/table %}}

One line each is luck. A person may hold three lines, but no line may hold two
people, since two owners wait for each other. A line with no owner gets decided
all the same, by whoever happens to be at the keyboard. The law itself is made
elsewhere: the statistician only checks that a program keeps it.

{{% lectures/takeaway %}}

Give each decision one name, and write beside it who is asked first.

{{% /lectures/takeaway %}}

Two chairs were missing. A nurse types what the card asks for, so one box more is
some seconds more at every visit. A patient may know that the address on the card
is three years old. Both are asked before the decision, since telling them
afterwards is called training. One cannot speak for all, so each is given time to
ask others, and is paid for it.

{{% lectures/deeper %}}
The seven parts in the toolkit's own order
<!--slot-->

The toolkit puts its parts in two groups. Infrastructure, and services and
applications, make up what it calls the environment of information and
communication technology. The other five let those work, and are called the
enabling environment.

{{% lectures/table %}}
<div class="table-scroll">

| Part                               | A question for your meeting       |
|:-----------------------------------|:----------------------------------|
| Leadership and governance          | Who can end an argument?          |
| Strategy and investment            | Is there money after this year?   |
| Services and applications          | What will somebody be able to do? |
| Infrastructure                     | What does it run on?              |
| Standards and interoperability     | Can the next program read it?     |
| Legislation, policy and compliance | Is it allowed, and who checks?    |
| Workforce                          | Who will do the work?             |

</div>
<!--slot-->
The questions are ours, the names the toolkit's.
{{% /lectures/table %}}

It is a guide for planning. Filling in all seven does not show that a plan is
good, only that nothing large was forgotten.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
name <- c("Health officer", "Director", "Doctor", "Engineer",
  "Records officer", "Statistician", "A nurse")
part <- c("Leadership", "Money", "Programs", "Machines",
  "Standards", "Law and checks", "People")
sheet <- data.frame(part, decision, name)
sheet[, c("part", "name")]
```

                part            name
    1     Leadership  Health officer
    2          Money        Director
    3       Programs          Doctor
    4       Machines        Engineer
    5      Standards Records officer
    6 Law and checks    Statistician
    7         People         A nurse

{{% /lectures/code %}}

## A standard needs a keeper

The records officer finds that choosing the card's boxes was the short part. The insurer will want a new box in autumn. So a standard has an
owner, a **version** (a numbered, dated edition), a way to change it, a check,
and an answer for those who do not follow.

{{% lectures/table %}}
<div class="table-scroll">

| The card needs       | In our province                               |
|:---------------------|:----------------------------------------------|
| An owner             | The records officer                           |
| A version and a date | Version 1, from July 2024                     |
| A way to change it   | Anyone asks in writing, answered twice a year |
| Warning of a change  | Six months                                    |
| A check              | 20 made-up patients through each program      |
| An answer to failure | A date to repair, then no new money           |

</div>
<!--slot-->
Invented rules for an invented card.
{{% /lectures/table %}}

Versions matter because "we follow the standard" is half a sentence. Which
edition? And people who cannot ask for a rule to be changed learn to walk round
it.

For the check, each program receives the same made-up patients and passes them
on, and the statistician looks at what arrives. A program that passes may say so,
in writing. This is **certification**, and the toolkit counts the criteria for it
among its examples of standards.

{{% lectures/deeper %}}
What a certificate does not say
<!--slot-->

A certificate reports a test, on one day, of one version of a program against one
version of a standard. It says that the listed things worked with the listed
patients. It says nothing about the things not listed, about the program after
its next update, or about whether anybody can use it at a busy desk.

So write both versions and the date on the certificate, and test again when
either changes. [Testing against a
profile](/lectures/interoperability/profiles/) shows what such a test can and
cannot see.

{{% /lectures/deeper %}}

What happens to a program that fails? Decide it before the first test, when
nobody's favourite is at stake. Ours gets a date, some help, and after the date no
new money. It is never switched off in the middle of somebody's care, and when it
goes, its records stay with the province.

Then there is what the cards carry. Somebody has to keep it right, say who may
use it, and answer a patient who asks. This is the **stewardship** of data: the
steward looks after records on behalf of the people they describe, and does not
own them. Here it is the records officer again, within the rules on [who may read
what](/lectures/interoperability/access/).

## From the top, the bottom or the middle

Our table is small. A country has thousands of clinics, and in 2009 Enrico
Coiera described three ways to build for all of them.[^2]

In the **top-down** way a government sets the standards, procures (buys) the
systems and puts them in. Existing systems that do not comply are typically
replaced. In the **bottom-up** way clinics and regions join up what they already
have, and following standards is largely voluntary. **Middle-out** puts a shared
set of technical goals and standards between the two. The government helps to pay
for writing the standards and does not demand that everybody meets them at once.
Old systems are connected as they are.

<figure id="fig-ways">
<img src="figures/fig-ways-1.svg" alt="A grid of three ways by three decisions. Top-down: the centre chooses the programs, the shared rules and the date. Middle-out: each clinic chooses its programs, the shared rules are agreed together, and they are met step by step. Bottom-up: each clinic chooses its programs, the shared rules are kept by whoever joins, and there is no date." loading="lazy">
<figcaption>Figure 1: What is decided where, in three ways of building a national system. Our own simplification of Coiera (2009).</figcaption>
</figure>

In the middle column of <a href="#fig-ways" class="quarto-xref">Figure 1</a> the work is split: clinics choose programs, and
the rules they share are agreed together. Coiera's advice to
governments was that they "should avoid doing what it is not good at, like
designing, buying, or running IT".

England tried from the top, and was studied closely. Its National Programme for
IT began in 2002, and 377 sites, hospitals and other services, were due to have new
electronic record systems by December 2010. By then 78 had begun, which is 21%.
A team followed 12 early sites for two and a half years. It found that hospitals
lacked control of the budget, were limited by contract in how they could adapt
the software, and had no effective direct line to the firms that wrote it. The
authors concluded that the top-down design had brought needed leadership and
support, and had also left organisations and users out of decisions.[^3] A
hospital was the customer in name.

A second study looked at the programme's summary record, a short central extract
of each patient's record. At the out-of-hours and walk-in centres studied, a
record that was there to open was opened in 21% of visits. Some clinicians never
opened one.[^4]

Does that prove the middle right? A later comparison of England, the United
States and Australia suggested that middle-out may be the best way to begin,
while accepting that the evidence is still lacking.[^5] The English team, for
its part, warned that leaving decisions to each place has a price, such as
programs that cannot talk to each other. [Six Roads to One
Record](/lectures/digital-health/countries/) visits six countries.

{{% lectures/deeper %}}
What the English study can and cannot tell us
<!--slot-->

The 12 sites were among the first to try. Everybody met each problem for the first
time, so later hospitals might have had an easier ride, though the authors doubt it. The authors also point
out that these sites had been chosen for their strength and often got extra
help, which cuts the other way. The work was interviews and observation in one
country, with no comparison group. It shows how a central design met the hospitals,
and cannot say how another design would have fared.

{{% /lectures/deeper %}}

For our province the middle way means that the table settles the card and the
conditions for accepting a program, and each clinic chooses among those accepted.
The director's brochure now has a test to pass.

{{% lectures/code %}}

``` r
library(ggplot2)
ways <- data.frame(
  way = rep(c("Top-down", "Middle-out", "Bottom-up"), each = 3),
  decides = rep(c("Which\nprogram", "Shared\nrules", "By when"), 3),
  who = c("the\ncentre", "the\ncentre", "the\ncentre",
          "each\nclinic", "agreed\ntogether", "step by\nstep",
          "each\nclinic", "whoever\njoins", "no\ndate"),
  where = c("centre", "centre", "centre",
            "local", "shared", "shared",
            "local", "local", "local"))
ways$way <- factor(ways$way, unique(ways$way))
ways$decides <- factor(ways$decides, rev(unique(ways$decides)))
ggplot(ways, aes(way, decides)) +
  geom_tile(aes(fill = where), colour = "white", linewidth = 2) +
  geom_text(aes(label = who, colour = where == "shared"),
            lineheight = 0.9) +
  scale_fill_manual(values = c(centre = "#0f7981",
    shared = "#f0e2c8", local = "#8a4b00"), guide = "none") +
  scale_colour_manual(values = c("white", "#161c26"),
                      guide = "none") +
  scale_x_discrete(position = "top", expand = c(0, 0)) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## The money runs out before the argument does

It is April 2024. Some programs will not wait for the table to finish.

<figure id="fig-money">
<img src="figures/fig-money-1.svg" alt="Stacks of squares, one square for each program, by the year its money ends: 6 in 2023, 11 in 2024, 7 in 2025, 3 in 2026 and 13 with no end named. Filled squares mark programs with a patient list of their own, and there are several in every stack." loading="lazy">
<figcaption>Figure 2: The year in which the money of each program ends, in the invented list of 40.</figcaption>
</figure>

<a href="#fig-money" class="quarto-xref">Figure 2</a> counts them.

{{% lectures/keynumber %}}
17 of 40
<!--slot-->

invented programs have money named only to the end of 2024 or earlier.

{{% /lectures/keynumber %}}

Among them is the follow-up of tuberculosis, and the follow-up of pregnancies was
named only to 2023. In all, 8 of the
17 keep a patient list of their own. Who gets those lists, and in what
form? That is work for the steward, and it cannot wait for Version 2.

{{% lectures/code %}}

``` r
gone <- !is.na(apps$until) & apps$until <= 2024
listed <- sum(gone & apps$own_list == 1)
c(by_2024 = sum(gone), with_list = listed,
  no_end = sum(is.na(apps$until)))
```

      by_2024 with_list    no_end 
           17         8        13 

``` r
dots <- apps[order(-apps$own_list), ]  # lists at the bottom
dots$year <- factor(ifelse(is.na(dots$until), "none\nnamed",
                           dots$until))
dots$place <- ave(dots$own_list, dots$year, FUN = seq_along)
dots$list <- ifelse(dots$own_list == 1, "own patient list",
                    "no list")
ggplot(dots, aes(year, place, shape = list, colour = list)) +
  geom_point(size = 4.5) +
  geom_vline(xintercept = 2.5, linetype = "dashed") +
  annotate("text", x = 1.5, y = 13, label = "by 2024") +
  scale_shape_manual(
    values = c("own patient list" = 15, "no list" = 0)) +
  scale_colour_manual(
    values = c("own patient list" = "#8a4b00",
               "no list" = "#0f7981")) +
  scale_y_continuous(breaks = c(1, 5, 10, 13)) +
  labs(x = "Money ends", y = "Programs", shape = NULL,
       colour = NULL)
```

{{% /lectures/code %}}

## Saying no, in writing

The doctor's line includes turning down program number 41, so agree the
conditions before anybody is selling anything:

- it names the health problem it works on (3 of our 40
  name none);
- it can send and receive the patient card, and has passed the test;
- there is a plan for paying for it after the first grant;
- it says how the records come out when it stops.

Then publish the decision where clinics can read it. One of ours, invented:

> **Decision 7, 5 April 2024.** A second booking program is not accepted. We have
> one, and the new one has not shown that it can send the patient card. Decided by the doctor, after
> asking two nurses and the records officer. It may apply again once it passes
> the test. We look at booking again in April 2025.

The seller knows what to repair, and next year's table can change the decision
for a reason.

On Monday, take one matter that has been discussed three times. Write it as a
question, then ask for one name, who is asked first and when we look again.

The director reads the sheet to the end and folds it. "Good," says the director.
"It is decided."

"And who pays for it in year five?" asks the engineer. That is the next chapter,
[Who Pays for Year Five?](/lectures/digital-health/ownership/)

[^1]: World Health Organization, International Telecommunication Union
    (2012). *National eHealth Strategy Toolkit*. Geneva.
    <https://www.who.int/publications/i/item/national-ehealth-strategy-toolkit>

[^2]: Coiera E (2009). Building a national health IT system from the middle
    out. *Journal of the American Medical Informatics Association*, 16(3),
    271-273. <https://doi.org/10.1197/jamia.M3183>

[^3]: Sheikh A, Cornford T, Barber N, et al. (2011). Implementation and
    adoption of nationwide electronic health records in secondary care in
    England: final qualitative results from prospective national evaluation in
    "early adopter" hospitals. *BMJ*, 343, d6054.
    <https://doi.org/10.1136/bmj.d6054>

[^4]: Greenhalgh T, Stramer K, Bratan T, et al. (2010). Adoption and
    non-adoption of a shared electronic summary record in England: a mixed-method
    case study. *BMJ*, 340, c3111. <https://doi.org/10.1136/bmj.c3111>

[^5]: Morrison Z, Robertson A, Cresswell K, Crowe S, Sheikh A (2011).
    Understanding contrasting approaches to nationwide implementations of
    electronic health record systems: England, the USA and Australia. *Journal of
    Healthcare Engineering*, 2(1), 25-41.
    <https://doi.org/10.1260/2040-2295.2.1.25>
