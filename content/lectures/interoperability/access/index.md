---
title: Who Looked?
description: >-
  A well-known patient's record has been opened by 41 accounts, and only eight
  of them had a part in the care. We try rules on who may open a record, read
  the log of who did, and give a program a key that opens one room.
date: 2023-10-21T00:00:00.000Z
weight: 210
tags:
  - access-control
  - fhir
  - interoperability
  - r
params:
  kind: lecture
---


The records officer puts a sheet of paper on the doctor's desk. A well-known
patient has been coming to the clinic. "Forty-one accounts have opened their
record," says the records officer. "We are popular," says the doctor. "How many
of them had any part in the treatment?" The records officer looks again. "Eight."

The clinic's computer keeps a **log**, a diary with one line each time a record
is opened. Ours is **simulated**: nobody in it exists, and it holds
3,903 openings in the 90 days from
3 July to
30 September 2023. Each line also says whether that
account belongs to the patient's **care team**, the few people looking after
them.

{{% lectures/table id="tbl-lines" %}}

<div class="table-scroll">

| When             | Account        | Care team? |
|:-----------------|:---------------|:-----------|
| 7 July, 10:10    | doctor u07     | yes        |
| 7 July, 15:35    | laboratory u56 | yes        |
| 12 August, 12:43 | nurse u31      | no         |
| 12 August, 17:48 | clerk u47      | no         |

</div>

<!--slot-->
Table 1: Four lines of the simulated log, all on the well-known patient's record.
{{% /lectures/table %}}

[Nobody's Name Is in It](/lectures/interoperability/privacy/) worried about
people outside the clinic. These are our own. So who may open a record, and how
would we know that they did?

{{% lectures/code %}}

``` r
opened <- read.csv("../files/access.csv")   # simulated
nrow(opened)
```

    [1] 3903

``` r
range(as.Date(opened$time))
```

    [1] "2023-07-03" "2023-09-30"

``` r
famous <- subset(opened, record == 77)      # the well-known patient
length(unique(famous$user))
```

    [1] 41

``` r
length(unique(famous$user[famous$treating == 1]))
```

    [1] 8

{{% /lectures/code %}}

## The safest record is one nobody can open

The first idea is a better lock: passwords, more passwords, and permission from
the director. Then, at three in the morning, somebody lies on the table who
cannot speak, and the list of medicines that must not be given is behind all of
it.

A record has to keep three promises. Only those with a reason may read it.
Nobody may change or destroy it without the right to. And it is there when it is
needed. The usual names are **confidentiality**, **integrity** and
**availability**.[^1] Pull hard at one and another gives way.

The third promise is not a theory. In our 90 days, 18 times someone
outside a patient's care team opened a record between nine at night and six in
the morning and typed a reason, such as a fall or a chest pain. A lock that knew
only the care team would have kept every one of them out.

The second promise covers the log too. A diary that its subject can edit is a
work of fiction.

{{% lectures/code %}}

``` r
hour <- as.integer(substr(opened$time, 12, 13))
night <- subset(opened, treating == 0 & reason != "")
nrow(night)
```

    [1] 18

``` r
at <- as.integer(substr(night$time, 12, 13))
sum(at >= 21 | at < 6)     # between 9 at night and 6
```

    [1] 18

``` r
table(night$reason)
```

     emergency: chest pain        emergency: fall emergency: unconscious 
                         2                      9                      6 
                         x 
                         1 

{{% /lectures/code %}}

## A white coat, or your own patients

So who gets a key? The quickest answer goes by job. Say that doctors, nurses,
pharmacists, laboratory staff and front-desk clerks may open any record, and
administrators may not. This is **role-based access**: the rule asks what you
are. The other answer asks what you are doing. Only the care team may open this
record.

We cannot rewind the 90 days, but we can ask, line by line, whether a rule would
have let each opening through.

{{% lectures/walkthrough id="1" %}}
What would the care-team rule have stopped?
<!--slot-->

1.  Take away the openings made by the care team.

    3,903 - 3,667 =
    236 stopped

2.  Sort those. First the onlookers, staff with no part in the well-known
    patient's care, then one nurse who appears again below.

    33 and 25

3.  Then a front desk account that several people share, and the night openings
    with a reason.

    160 and 18

{{% lectures/result %}}

The rule would have stopped 236 openings, and 18 of
them had to get through.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
outside <- subset(opened, treating == 0)
who <- with(outside, ifelse(reason != "", "night, with a reason",
         ifelse(user == "u45", "shared account",
         ifelse(record == 77, "well-known patient",
         ifelse(user == "u20", "one nurse", "other")))))
c(nrow(opened), sum(opened$treating), nrow(outside))
```

    [1] 3903 3667  236

``` r
parts <- table(factor(who, c("well-known patient", "one nurse",
  "shared account", "night, with a reason")))
parts
```

      well-known patient            one nurse       shared account 
                      33                   25                  160 
    night, with a reason 
                      18 

``` r
sum(outside$reason == "x")
```

    [1] 1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Could a narrower job rule do better, say doctors and nurses only? <a href="#tbl-rules" class="quarto-xref">Table 2</a>
says what each rule costs.

{{% lectures/table id="tbl-rules" %}}

<div class="table-scroll">

| Who opens     | Stopped | Team's own | Onlookers |
|:--------------|--------:|-----------:|----------:|
| All but admin |       2 |          0 |         2 |
| Doctor, nurse |   1,185 |      1,015 |        10 |
| Care team     |     236 |          0 |        33 |

</div>

<!--slot-->
Table 2: Openings each rule would stop in the simulated log, how many of those by the care team, and how many of the 33 onlookers.
{{% /lectures/table %}}

The narrow job rule turns away 1,015 openings by the
patient's own team, and still lets
23 onlookers in. A job title does
not know whose patient this is. Real systems mix the two: the job decides what
you may see, and the care team decides whose.

{{% lectures/deeper %}}
What our simulation made too easy
<!--slot-->

The care team in our log is always right, because the script that made it says
so. A real team list is often behind: a shift is swapped, a colleague covers, a
patient moves ward at noon and the list moves on Friday. Every such gap turns an
honest opening into a stopped one. Before a team rule goes live, replay it on
your own log, as we did, and count the people it would have stopped at work.

The night openings are also the only ones outside the team that carry a reason.
Our invented system let everybody through and asked nothing of the rest.

{{% /lectures/deeper %}}

A team rule then needs a second door for emergencies. It opens for any
clinician, asks for a reason and rings a bell. The usual name is **breaking the
glass**, after the little window over a fire alarm. The bell matters, because of
what people type. One night reason in our log is just "x". It may have been the
most urgent of the lot.

A study of a real hospital system's log found such exceptions too frequent and
widespread to be called exceptions, with reasons that were ready-made or said
nothing.[^2] A glass that everybody breaks every day is
an open door with extra typing.

{{% lectures/takeaway %}}

Give a strict rule a door for emergencies, and have somebody read what went
through it.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
onlooker <- opened$record == 77 & opened$treating == 0
cost <- function(allowed) {
  c(stopped = sum(!allowed),
    team = sum(!allowed & opened$treating == 1),
    onlookers = sum(!allowed & onlooker))
}
rules <- rbind(
  job = cost(opened$role != "administrator"),
  narrow = cost(opened$role %in% c("doctor", "nurse")),
  care_team = cost(opened$treating == 1))
rules
```

              stopped team onlookers
    job             2    0         2
    narrow       1185 1015        10
    care_team     236    0        33

{{% /lectures/code %}}

## Forty-one readers where five is usual

In our invented clinic the door is open to all staff, so the log is all we have.
The first idea is to count who opens the most.

The nurse we met above has 106 openings. So does
one of the doctors, with just 1
of them outside the care team. Busy people open many records. Count instead how
many accounts read each record.

<figure id="fig-readers">
<img src="figures/fig-readers-1.svg" alt="A dot for each record. Nearly all lie in a low band between 2 and 7 readers. One triangle, the well-known patient, is at 41." loading="lazy">
<figcaption>Figure 1: Accounts that read each of 337 records in the simulated log. One record stands far above the rest.</figcaption>
</figure>

A usual record has 5 readers, and only one has more than
7. Then turn the question round. How many records did each account
open without being in the care team?

The shared account leads with 125 records. Next comes the nurse
with 25, and no other account has more than
3. The hours tell more (<a href="#fig-hours" class="quarto-xref">Figure 2</a>).

<figure id="fig-hours">
<img src="figures/fig-hours-1.svg" alt="Three bar charts by hour from 0 to 23. Openings by personal accounts inside the care team rise from 6 in the morning, peak late in the morning and fade after 4 in the afternoon. The one nurse opens records outside the care team only between 6 and 10 in the evening, 25 in all. The shared account is used in every one of the 24 hours." loading="lazy">
<figcaption>Figure 2: Openings by hour of the day in the simulated log. Care teams work mostly by day; the other two patterns look different.</figcaption>
</figure>

The nurse works days like everybody else, and 25 times, in the
evening, opened the record of somebody else's patient. That deserves a question,
not yet a verdict. The log says that somebody signed in as that nurse. It cannot
say who sat at the keyboard, or why. A nurse covering for a colleague, without
the team list knowing, would look exactly like this. The script that made our data
calls this nurse curious. A real log arrives without a script.

The shared account is worse, because there is nobody to ask. It is also one of
the eight that "had a part in the treatment". So the eight are seven people and
a login.

{{% lectures/takeaway %}}

A log shows which account opened a record, not who sat there or why: ask before
you accuse.

{{% /lectures/takeaway %}}

Could a bell simply ring at every opening from outside the care team? It would
have rung 236 times, 18 of them for night work with a
reason.

{{% lectures/keynumber %}}
73
<!--slot-->

openings a year by people doing their job at night would land on that bell's
list of suspects, if our simulated 90 days are typical.

{{% /lectures/keynumber %}}

With team lists as perfect as ours, that is the low end. A front desk may also
have honest reasons to open records, such as checking people in. Whoever reads
the list has to know how the clinic works.

{{% lectures/code %}}

``` r
sort(table(opened$user), decreasing = TRUE)[1:4]
```

    u45 u10 u20 u25 
    200 106 106 102 

``` r
readers <- tapply(opened$user, opened$record,
                  function(u) length(unique(u)))
per <- data.frame(record = as.integer(names(readers)),
                  readers = as.vector(readers))
usual <- per$readers[per$record != 77]
c(records = nrow(per), median = median(usual),
  lowest = min(usual), highest = max(usual))
```

    records  median  lowest highest 
        337       5       2       7 

``` r
library(ggplot2)
per$known <- per$record == 77
ggplot(per, aes(record, readers)) +
  geom_point(aes(colour = known, shape = known, size = known)) +
  geom_text(data = subset(per, known), hjust = 0, nudge_x = 8,
            label = "well-known patient") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_size_manual(values = c(1.2, 4)) +
  scale_y_continuous(limits = c(0, 45)) +
  labs(x = "Record number", y = "Accounts that read it") +
  theme(legend.position = "none")
```

``` r
away <- tapply(outside$record, outside$user,
               function(r) length(unique(r)))
sort(away, decreasing = TRUE)[1:4]
```

    u45 u20 u03 u17 
    125  25   3   3 

``` r
u20 <- subset(opened, user == "u20" & treating == 0)
range(as.integer(substr(u20$time, 12, 13)))
```

    [1] 18 21

``` r
u45 <- subset(opened, user == "u45")
length(unique(substr(u45$time, 12, 13)))
```

    [1] 24

``` r
panels <- c("Care team, personal accounts",
            "One nurse, outside the care team",
            "The shared account, everything")
pick <- list(opened$treating == 1 & opened$user != "u45",
             opened$user == "u20" & opened$treating == 0,
             opened$user == "u45")
by_hour <- do.call(rbind, lapply(1:3, function(i) {
  data.frame(panel = factor(panels[i], panels), hour = hour[pick[[i]]])
}))
ggplot(by_hour, aes(hour, fill = panel)) +
  geom_bar() +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c("#0f7981", "#8a4b00", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(breaks = c(0, 6, 12, 18, 23)) +
  scale_y_continuous(breaks = function(x) pretty(x, 3)) +
  labs(x = "Hour of the day", y = "Openings")
```

{{% /lectures/code %}}

## The patient has a say

So far the clinic has decided everything. A patient may wish to add a line: not
the nurse next door, or yes to research until December and not after. Such a
recorded choice is a **consent**. A useful one says who may or may not do what,
for which purpose and for how long, and it can be taken back.

Taking it back stops the next reading, not the last one. What was read is known,
a copy sent elsewhere is still there, and the lines stay in the log, where they
should.

FHIR (Fast Healthcare Interoperability Resources), the standard that cuts
records into small pieces, has a shape for both in release 4 (2019), each marked
for trial use. A **Consent** holds the choice: in force or
ended, permit or deny, who, why, from when to when.[^3] An **AuditEvent**
holds one line of a log.[^4] A Consent on file is only a sentence, though.
Some system has to read it and hold the door. What counts as consent, and
whether an emergency may override a "no", differs by country.

May the patient see who looked? FHIR's authors name a report made from the log,
for the patient, as one use of it. Sensible people disagree about the names on
that report. A patient may recognise the neighbour faster than any program. A
member of staff may not wish to be named to a stranger.

{{% lectures/deeper %}}
A line of the log, as FHIR writes it
<!--slot-->

Here is one onlooker's opening, cut down. A real AuditEvent must also say what
kind of event it was and which system recorded it.

    {
     "resourceType": "AuditEvent",
     "action": "R",
     "recorded":
        "2023-08-12T12:43:00Z",
     "agent": [
      {
       "who": {
        "display": "u31"
       },
       "requestor": true
      }
     ],
     "entity": [
      {
       "what": {
        "reference": "Patient/77"
       }
      }
     ]
    }

The action is one of five letters: create, read, update, delete or execute.
There is room for the reason, as `purposeOfEvent`, and HL7's list of reasons has
one for breaking the glass. The specification expects that a server which keeps
these resources would generally refuse to change or delete them.

{{% lectures/code %}}

``` r
line <- famous[famous$user == "u31", ]
event <- list(
  resourceType = "AuditEvent",
  action = "R",                       # read
  recorded = paste0(sub(" ", "T", line$time), ":00Z"),
  agent = list(list(who = list(display = line$user),
                    requestor = TRUE)),
  entity = list(list(what = list(reference = "Patient/77"))))
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## A key card, not the master key

Machines ask too. The doctor wants the little program from
[Ask Politely](/lectures/interoperability/requests/), the one that draws
pressures. The first idea is to type the doctor's password into it. The program
then holds everything the doctor can open, and the only way to shut it out is to
change the password.

A hotel does better. You get a card, not the master key. It opens one room, and
on Sunday it stops.

The web has a standard way to cut such cards, **OAuth 2.0** (RFC 6749,
2012).[^5] The program sends the doctor to the record system's own sign-in
page. Afterwards it gets back a **token**, a long string that stands for a
limited permission. It never sees the password.
**SMART App Launch** (version 2.2.0, 2024) says how this works for health
records, and how to write down the limits.[^6] Each limit is a **scope**.

Here is what the program receives, for a simulated patient number 7. The last
line is the card's life in seconds.

    {
      "access_token": "(long string)",
      "token_type": "Bearer",
      "scope":
        "patient/Observation.rs",
      "patient": "7",
      "expires_in": 3600
    }

{{% lectures/walkthrough id="2" %}}
What does this one scope open?
<!--slot-->

1.  Before the slash, whose data: one patient, named in the card.

    `patient`

2.  Before the dot, which kind of piece: measurements and the like.

    `Observation`

3.  After the dot, what may be done: `r` to read one, `s` to search.

    `rs`

4.  Not there: `c` to create, `u` to update, `d` to delete.

{{% lectures/result %}}

The program may find and read one patient's observations, and change nothing.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
part <- strsplit(pass$scope, "[/.]")[[1]]
part
```

    [1] "patient"     "Observation" "rs"         

``` r
strsplit(part[3], "")[[1]]
```

    [1] "r" "s"

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We can play the lock at the door in a few lines and let the program try its
luck.

{{% lectures/table id="tbl-card" %}}

<div class="table-scroll">

| The program tries to            | In? | Why                 |
|:--------------------------------|:----|:--------------------|
| Search patient 7's observations | Yes | All in order        |
| The same, 61 minutes on         | No  | Card ran out        |
| Search patient 8's              | No  | Wrong room          |
| Add a reading for 7             | No  | No c in the scope   |
| Search 7's diagnoses            | No  | Wrong kind of piece |

</div>

<!--slot-->
Table 3: Our toy lock and one pass for simulated patient 7. Only the first try gets in.
{{% /lectures/table %}}

SMART's authors put the point this way: a program working on one patient gets a
token good for that patient only.[^7] A card also never opens more than its
owner could. And a token should live no longer than an hour, so a lost one is
soon just a long string.

{{% lectures/deeper %}}
How the card is handed over, and what else a scope can say
<!--slot-->

The sign-in page does not hand over the token at once. It first gives a one-time
code, which the program then swaps for the token. SMART requires a further
check, PKCE (Proof Key for Code Exchange), so that a stolen code is no use to
the thief.

A scope may start with `user/`, meaning whatever the signed-in person may see,
or `system/`, for a program with nobody at the keyboard. `patient/*.rs` means
every kind of piece, including kinds the server adds later, so think twice.
`launch/patient` asks which patient is meant, and `offline_access` asks for a
second, longer-lived token that fetches new ones. Version 1 wrote `.read` where
version 2 writes `.rs`. A server may grant less than was asked, and a program
should check what it got.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
pass <- list(access_token = "(long string)", token_type = "Bearer",
             scope = "patient/Observation.rs", patient = "7",
             expires_in = 3600)
```

{{% lectures/then %}}
What does this one scope open?
{{% /lectures/then %}}

``` r
allows <- function(action, type, patient, minutes) {
  part <- strsplit(pass$scope, "[/.]")[[1]]
  minutes * 60 < pass$expires_in && patient == pass$patient &&
    type == part[2] && grepl(action, part[3])
}
tries <- c(
  allows("s", "Observation", "7", minutes = 5),
  allows("s", "Observation", "7", minutes = 61),
  allows("s", "Observation", "8", minutes = 5),
  allows("c", "Observation", "7", minutes = 5),
  allows("s", "Condition", "7", minutes = 5))
tries
```

    [1]  TRUE FALSE FALSE FALSE FALSE

{{% /lectures/code %}}

## What to ask for on Monday

None of this needs a new building.

- Everybody signs in as themselves. Shared accounts live where signing in is
  slow, so make it quick before forbidding them.
- Each account gets the least the work needs, with an emergency door.
- A named person reads the log soon after, and starts with a question.
- Patients can ask who looked.
- A program gets a pass, never a password.

A log records openings, not who read over a shoulder or what was said at lunch.
Ours was written by a script, so it says nothing about how often real staff look
where they should not.

"So now the right people can read," says the doctor. "Read, yes," says the
records officer. "Pages of results at three in the morning, and nothing says
which line matters." Can the computer read along and help? That is the next
chapter, [The Alarm That Cried Wolf](/lectures/interoperability/decision-support/).

[^1]: National Institute of Standards and Technology (2004). Standards for
    Security Categorization of Federal Information and Information Systems.
    *FIPS PUB 199*. <https://doi.org/10.6028/NIST.FIPS.199>

[^2]: Røstad L, Edsberg O (2006). A study of access control requirements
    for healthcare systems based on audit trails from access logs. *22nd Annual
    Computer Security Applications Conference (ACSAC'06)*, 175-186.
    <https://doi.org/10.1109/ACSAC.2006.8>

[^3]: Health Level Seven International (2019). FHIR Release 4 (version
    4.0.1), Consent. <https://hl7.org/fhir/R4/consent.html>

[^4]: Health Level Seven International (2019). FHIR Release 4 (version
    4.0.1), AuditEvent. <https://hl7.org/fhir/R4/auditevent.html>

[^5]: Hardt D, editor (2012). The OAuth 2.0 Authorization Framework. *RFC
    6749*. <https://doi.org/10.17487/RFC6749>

[^6]: Health Level Seven International (2024). SMART App Launch
    Implementation Guide, version 2.2.0.
    <https://hl7.org/fhir/smart-app-launch/STU2.2/>

[^7]: Mandel JC, Kreda DA, Mandl KD, Kohane IS, Ramoni RB (2016). SMART on
    FHIR: a standards-based, interoperable apps platform for electronic health
    records. *Journal of the American Medical Informatics Association*, 23(5),
    899-908. <https://doi.org/10.1093/jamia/ocv189>
