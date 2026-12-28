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


The records officer, who has charge of the clinic's files, puts a sheet of paper
on the doctor's desk. A well-known patient has been coming to our
[heart clinic](/lectures/interoperability/information/). "Forty-one accounts
have opened their record," says the records officer. "We are popular," says the
doctor. "How many of them had any part in the treatment?" The records officer
looks again. "Eight."

The clinic's computer keeps a **log**, a diary with one line each time a record
is opened. Ours is **simulated**. Nobody in it exists, and it holds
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

These accounts are our own. We have to decide who may open a record, and find a
way to know who did.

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

## Three promises and a night shift

The doctor's first answer is a better lock. At three in the morning, though,
somebody may lie on the table unable to speak, with the list of medicines they
must not be given behind that lock.

A record has to keep three promises. Only those with a reason may read it,
nobody may change or destroy it without the right to, and it is there when
somebody needs it. These are called **confidentiality**, **integrity** and
**availability**.[^1] Tightening one can cost another, as the lock would.

In our 90 days, 18 times someone outside a patient's care team opened a record between nine at night and
six in the morning and typed a reason, such as a fall or a chest pain. A lock
that knew only the care team would have kept every one of them out. The second
promise covers the log too, since a log that its subject can edit proves nothing.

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

## By job or by patient

There are two usual ways to hand out keys. One goes by job. Say that doctors,
nurses, pharmacists, laboratory staff and front-desk clerks may open any record,
and administrators may not. This is **role-based access**, because the rule asks
what you are. The other goes by the patient and lets only the care team open the
record.

We cannot rewind the 90 days, but we can take the log line by line and ask
whether a rule would have let each opening through.

{{% lectures/walkthrough id="1" %}}
What would the care-team rule have stopped?
<!--slot-->

1.  Take away the openings made by the care team.

    3,903 - 3,667 =
    236 stopped

2.  Sort those. First the onlookers, staff with no part in the well-known
    patient's care, then one nurse, about whom more below.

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

The records officer tries a narrower job rule on the desk, for doctors and
nurses only. <a href="#tbl-rules" class="quarto-xref">Table 2</a> says what each of the three rules costs.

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
23 onlookers in, because a job
title does not know whose patient this is. Real systems mix the two, with the job
deciding what you may see and the care team deciding whose.

{{% lectures/deeper %}}
What our simulation made too easy
<!--slot-->

The care team in our log is always right, because the script that made it says
so. A real team list is often behind, as when a shift is swapped, a colleague
covers, or a patient moves ward at noon and the list moves on Friday. Every such gap turns an
honest opening into a stopped one. Before a team rule goes live, replay it on
your own log, as we did, and count the people it would have stopped at work.

The night openings are also the only ones outside the team that carry a reason.
Our invented system let everybody through and asked nothing of the rest.

{{% /lectures/deeper %}}

A team rule then needs a second door for emergencies, which opens for any
clinician, asks for a reason and rings a bell. This is called **breaking the
glass**, after the little window over a fire alarm. Somebody has to hear the bell
and read the reason, because of what people type. One night reason in our log is
just "x", and it may have been the most urgent of them all.

A study of a real hospital system's log found such exceptions too frequent and
widespread to be called exceptions, with reasons that were ready-made or said
nothing.[^2] If staff break the glass every day, the rule stops nobody and
only adds some typing.

{{% lectures/takeaway %}}

Of the 41 accounts on one record,
8 were in its care team. A
team rule would have stopped 236 openings, 18 of them
night work with a reason, so it needs an emergency door that somebody reads.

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
The doctor starts by counting who opens the most.

The nurse from the second step has 106 openings.
So does one of the doctors, with just
1 of them outside the care
team, since busy people open many records. So we count how many accounts read
each record instead.

<figure id="fig-readers">
<img src="figures/fig-readers-1.svg" alt="A dot for each record. Nearly all lie in a low band between 2 and 7 readers. One triangle, the well-known patient, is at 41." loading="lazy">
<figcaption>Figure 1: Accounts that read each of 337 records in the simulated log. One record stands far above the rest.</figcaption>
</figure>

A usual record has 5 readers, and only one has more than
7. We can also go account by account and count the records each one
opened without being in the care team.

The shared account leads with 125 records. Next comes the nurse
with 25, and no other account has more than
3. The hours tell more (<a href="#fig-hours" class="quarto-xref">Figure 2</a>).

<figure id="fig-hours">
<img src="figures/fig-hours-1.svg" alt="Three bar charts by hour from 0 to 23. Openings by personal accounts inside the care team rise from 6 in the morning, peak late in the morning and fade after 4 in the afternoon. The one nurse opens records outside the care team only between 6 and 10 in the evening, 25 in all. The shared account is used in every one of the 24 hours." loading="lazy">
<figcaption>Figure 2: Openings by hour of the day in the simulated log. Care teams work mostly by day; the other two patterns look different.</figcaption>
</figure>

The nurse works days like everybody else, and 25 times, in the
evening, opened the record of somebody else's patient. That deserves a question
before anybody reaches a verdict. "Who was it?" asks the doctor. The log says
that somebody signed in as that nurse, and we cannot tell who sat at the keyboard
or why. A nurse covering for a colleague, without the team list knowing, would
look exactly like this. The script that made our data calls this nurse curious,
but a real log comes with no script, so we ask the nurse before we accuse
anybody.

The shared account is worse, because there is nobody to ask. It is also one of
the eight that "had a part in the treatment". So the eight are seven people and
a login.

The doctor proposes a bell at every opening from outside the care team. It would
have rung 236 times, 18 of them for night work with a
reason.

{{% lectures/keynumber %}}
73
<!--slot-->

openings a year by people doing their job at night would land on that bell's
list of suspects, if our simulated 90 days are typical.

{{% /lectures/keynumber %}}

With team lists as perfect as ours, that is the low end. Whoever reads the list
has to know how the clinic works, where a front desk may open records just to
check people in.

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

So far the clinic has decided everything. A patient may wish to add a line of
their own, saying that the nurse next door may not look, or that research may use
the record until December and no later. Such a recorded choice is a **consent**.
A useful one says who may or may not do what, for which purpose and for how long,
and it can be taken back.

Taking it back stops later readings and leaves the earlier ones as they were.
A copy sent elsewhere is still there, and the lines stay in the log, where they
should.

FHIR (Fast Healthcare Interoperability Resources), the standard for records in
[small pieces](/lectures/interoperability/resources/), has a shape for both
a choice and a log line in release 4 (2019), each marked for trial use. A
**Consent** holds whether the choice is in force or ended, whether it permits or
denies, who, why, and from when to when.[^3] An **AuditEvent**
holds one line of a log.[^4] A Consent on file is only a sentence, though.
Some system has to read it and hold the door. What counts as consent, and
whether an emergency may override a "no", differs by country.

FHIR's authors also name, as one use of the log, a report that tells the patient
who looked. Whether that report should carry names is less clear. A patient may
recognise the neighbour faster than any program, while a member of staff may not
wish to be named to a stranger.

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

## A pass for a program

Machines ask too. The doctor wants to type a password into the little program
from [Ask Politely](/lectures/interoperability/requests/), the one that draws
pressures. The program would then hold everything the doctor can open, and the
only way to shut it out would be to change the password.

A hotel does better, with a card that opens one room until Sunday.

The web has a standard way to cut such cards, **OAuth 2.0** (RFC 6749,
2012).[^5] The program sends the doctor to the record system's own sign-in
page. Afterwards it gets back a **token**, a long string that stands for a
limited permission, and it never sees the password.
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

1.  Before the slash comes whose data, here one patient named in the card.

    `patient`

2.  Before the dot comes the kind of piece, measurements and the like.

    `Observation`

3.  After the dot comes what may be done, where `r` reads one and `s` searches.

    `rs`

4.  Missing are `c` to create, `u` to update and `d` to delete.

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

We can play the lock at the door and let the program try its luck.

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

SMART's authors write that a program working on one patient gets a token good for
that patient only.[^7] A token also never opens more than its owner could,
and should live no longer than an hour.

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

## What we do about the sheet of paper

The sheet of paper leaves us with four decisions.

- Ask the nurse about those evenings before anybody accuses.
- End the shared login. Shared accounts live where signing in is slow, so make it
  quick first, and then everybody signs in as themselves.
- Name one person who reads the log soon after, and who starts with a question.
- Keep the emergency door, and give each account only what the work needs.

Patients can also ask who looked, and programs get passes instead of passwords.

A log records openings and misses whoever read over a shoulder or talked at
lunch. Ours was written by a script, so it says nothing about how often real
staff look where they should not.

"Couldn't we just lock it to the care team?" asks the doctor. The records officer
would have liked that too. "Then at three in the morning somebody lies on that
table, and the list of medicines is behind my lock. Leave the door, and give me a
name to read what comes through it."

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
