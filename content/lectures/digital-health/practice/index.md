---
title: The Plan on One Page
description: >-
  A plan for an invented province on one page: the health problem, the order in
  which 120 simulated places join, an invented bill and a rule for stopping. The
  last chapter of this course, with ten mistakes, twelve questions and a map
  back through it.
date: 2026-12-28T00:00:00.000Z
weight: 240
tags:
  - digital-health
  - implementation
  - planning
  - r
params:
  kind: lecture
---


A woman is at the desk of a health centre with a small child who is due a second
dose of a vaccine. While the child was still expected, a nurse typed the woman's
name seven times and spelt it two ways. Today one program holds the list for
vaccination reminders, another holds the list of doses given, and the nurse cannot
tell whether the two mean the same child.

"One page," says the ministry, asking what will be done about it and about the
rest. The page is yours to write, since you look after the numbers at a heart clinic
and know the 120 places of [this invented province](/lectures/digital-health/landscape/)
from their data. The engineer drafts
forty pages, mostly about servers. The director drafts one line, promising digital
records everywhere by June. The doctor asks what a patient gets from that, and the
engineer asks with what electricity. A page that somebody can act on also has to
let them tell later whether it worked.

The places, and the two years in which they joined the platform (the computers
and services that all the programs share), are **simulated** data. The programs
and prices are **invented**. That joining is over. For the page we set it aside
and plan as though nothing had joined, so that those two years can serve as a
rehearsal.

## A child who does not come back

The page starts with a health problem small enough to count. A child has had the
first dose of a vaccine, does not come for the second, and nobody notices. Nobody
knows how often that happens, so we first count it from the paper books.

The World Health Organization (WHO) has a long form of this page, the Digital
Implementation Investment Guide of 2020.[^1] It has eight steps, which run
from forming the team and finding the health system's problems, through the
enterprise architecture (the shared parts that other programs use) and a budget,
to monitoring and a statement of what the whole is worth.

On Monday, then, the nurse gets a list of children who are due and have not
come, somebody rings or visits, and the health officer sees the count.

We build on what is there. Of our forty invented programs, one sends vaccination
reminders and one records the doses, each with its own patient list. The list in
the envelope paid for one until 2024, a date long gone, and for the other until
2026, which ends this week. It does not say whether anybody renewed them. So the
page asks for one list of patients and one of places, and adds no forty-first
program.

{{% lectures/deeper %}}
Where each of the Guide's steps lands on our page
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Step in the Guide                 | On our page                  |
|:----------------------------------|:-----------------------------|
| Form the team and establish goals | Who decides                  |
| Challenges and needs              | The problem                  |
| Digital health interventions      | Who uses it, and for what    |
| Plan the implementation           | The order of the waves       |
| Enterprise architecture           | On what we build             |
| Develop a budget                  | The money                    |
| Monitor and use data              | Three numbers, when we stop  |
| Value proposition and next steps  | The whole page, for a funder |

</div>
<!--slot-->
One page is only the cover of a plan.
{{% /lectures/table %}}

The Guide's result is a costed implementation plan, with workflows drawn,
requirements written and a budget by year. It says that a country may change the
order of the steps, and go back to earlier ones. A page like ours is what
the people who sign can hold in one hand, with the long version behind it.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
apps <- read.csv("../files/apps.csv")   # invented by hand
apps[apps$problem == "missed vaccinations",
     c("app", "own_list", "until")]
```

       app own_list until
    1    1        1  2024
    19  19        1  2026

{{% /lectures/code %}}

## A province of three places

A place joins when it passes two tests. **Power** means mains for 20 hours a day or
more, or a generator or solar panels. **Line** means connected for at least half its
opening hours. Try three places in far district 10.

{{% lectures/walkthrough id="1" %}}
Which of three places joins first, and what does it cost?
<!--slot-->

1.  Power. The first and third have 15 and 16
    hours of mains and solar panels. The second has 11 hours and
    no backup.

    So the first and third pass on power, and the second fails.

2.  Line. The share of opening hours connected is

    99%, 39%, 0%

3.  So the first joins, the second is repaired, and the third, with no
    network at all, uses paper.

4.  In the first year a place costs, in US dollars, its start and one year of
    running.

    3 × 8,810 = 26,430

5.  The shared parts cost the same for three places as for 120.

    607,000 + 26,430 = 633,430

{{% lectures/result %}}

A plan for three places costs 633,430 dollars in its first
year, 96% of it for things that 120 places
could share.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
places <- read.csv("../files/facilities.csv")   # simulated
costs <- read.csv("../files/costs.csv")   # invented, US dollars
places$power_ok <- places$power >= 20 | places$backup != "none"
places$line_ok <- places$online >= 50
places$ready <- places$power_ok & places$line_ok
three <- places[c(63, 62, 103), ]
three[c("facility", "kind", "power", "backup", "online", "ready")]
```

        facility          kind power backup online ready
    63        63 health centre    15  solar     99  TRUE
    62        62 health centre    11   none     39 FALSE
    103      103        clinic    16  solar      0 FALSE

``` r
bill <- xtabs(amount ~ when + per, data = costs)
shared <- sum(bill[, "platform"])   # start and one year, shared
each <- sum(bill[, "facility"])     # start and one year, a place
c(shared = shared, place = each, three = shared + 3 * each)
```

    shared  place  three 
    607000   8810 633430 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Because the shared parts cost the same, we plan for the province and try the plan
in a few places.

## Thirty places are not ready

Now all 120, as listed at the end of 2023.

{{% lectures/keynumber %}}
30 of 120
<!--slot-->

places in our simulated province fail at least one of the two tests.

{{% /lectures/keynumber %}}

The page sorts them by readiness into **waves**, groups that join together (<a href="#fig-waves" class="quarto-xref">Figure 1</a>).

- **Wave 1** takes 10 ready health centres, one a district, each
  middling there for time connected, because a pilot in the best places would tell
  us little about the rest.
- **Waves 2 to 4** take the other 80 ready places,
  near districts first. The far ones wait, and whoever signs should know it.
- **Wave 5** takes 25 places that fail a test but have a network.
  They are repaired and then join.
- **On paper** stay 5 places with no network, counted from the first
  month.

<figure id="fig-waves">
<img src="figures/fig-waves-1.svg" alt="Ten rows, one for each district, each a line of small squares, one square for each place. Every district has one square marked 1. Districts 1 to 3 are mostly 2, districts 4 to 6 mostly 3, districts 7 to 10 mostly 4. Squares marked R, to be repaired first, and P, paper, gather in the far districts 7, 8 and 10." loading="lazy">
<figcaption>Figure 1: The simulated province, each place with its wave. R: repair first. P: paper.</figcaption>
</figure>

Wave 1 starts in month 1, and waves 2 to 5 in months 7, 12, 17 and 22.

{{% lectures/table %}}
<div class="table-scroll">

| Year           | Places paid to join | US dollars |
|:---------------|--------------------:|-----------:|
| First          |                  62 |  1,153,220 |
| Second         |                  58 |  1,002,600 |
| Each later one |                   0 |    608,200 |

</div>
<!--slot-->
What the invented price list makes of the waves.
{{% /lectures/table %}}

The Guide asks for a budget over the investment's expected life, typically
about five years. For all 120 places over five years ours comes to
4.0 million dollars. Somebody must find the last row
[every year](/lectures/digital-health/ownership/). The sum leaves out messages,
the nurse's time, double writing at first and rising prices.

{{% lectures/deeper %}}
What is in the sum, and ten years of it
<!--slot-->
<div class="table-scroll">

| Item (invented)               | When, per what  | US dollars |
|:------------------------------|:----------------|-----------:|
| Computers and tablets         | start, facility |      2,600 |
| Backup power                  | start, facility |      1,500 |
| First training                | start, facility |      1,100 |
| Moving the old records        | start, facility |        900 |
| Network connection            | start, facility |        700 |
| Setting it up and adapting it | start, platform |    240,000 |
| Repairs and replacements      | year, facility  |        780 |
| Training of new staff         | year, facility  |        450 |
| Internet subscription         | year, facility  |        420 |
| Help desk                     | year, facility  |        360 |
| Team that keeps it running    | year, platform  |    210,000 |
| Machines or cloud             | year, platform  |     65,000 |
| Changes and new rules         | year, platform  |     54,000 |
| Security and outside checks   | year, platform  |     38,000 |

</div>

Every line is invented, and the licence, which costs nothing, is left out of the
table. A place that joins during a year is charged a full year of running, which
errs upwards. The five places on paper have their start money set aside in the
second year, though they may not spend it then. Over ten years the plan comes to
about 7.0 million dollars. Nothing is added for
inflation and nothing discounted; [health economics](/lectures/health-economics/)
shows how to do that.

{{% lectures/code %}}

``` r
items <- costs[costs$amount > 0, ]
items <- items[order(items$when, items$per, -items$amount), ]
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
table(ready = places$ready, network = places$network)
```

           network
    ready   fixed mobile none
      FALSE    14     11    5
      TRUE     54     36    0

``` r
# Wave 1: in each district the ready health centre that stands in
# the middle of its district by the share of hours online.
middle <- function(d) {
  x <- places[places$district == d & places$ready &
                places$kind == "health centre", ]
  x <- x[order(x$online, x$facility), ]
  x$facility[ceiling(nrow(x) / 2)]
}
first <- sapply(1:10, middle)
places$wave <- ifelse(places$district <= 3, "2",
                      ifelse(places$district <= 6, "3", "4"))
places$wave[places$facility %in% first] <- "1"
places$wave[!places$ready] <- "R"            # repair first
places$wave[places$network == "none"] <- "P" # paper
waves <- table(places$wave)
waves
```

     1  2  3  4  P  R 
    10 27 25 28  5 25 

``` r
library(ggplot2)
turn <- c("1", "2", "3", "4", "R", "P")
map <- places[order(places$district, match(places$wave, turn)), ]
map$spot <- ave(map$district, map$district, FUN = seq_along)
fills <- c("1" = "#08464b", "2" = "#0f7981", "3" = "#7fb8bd",
           "4" = "#cfe6e8", "R" = "#8a4b00", "P" = "#ffffff")
ink <- c("1" = "white", "2" = "white", "3" = "#161c26",
         "4" = "#161c26", "R" = "white", "P" = "#161c26")
ggplot(map, aes(spot, district)) +
  geom_tile(aes(fill = wave), width = 0.92, height = 0.82,
            colour = "#484d54", linewidth = 0.2) +
  geom_text(aes(label = wave, colour = wave), size = 4.6) +
  scale_fill_manual(values = fills, guide = "none") +
  scale_colour_manual(values = ink, guide = "none") +
  scale_y_reverse(breaks = 1:10) +
  labs(x = NULL, y = "District (1 is near the capital)") +
  theme(axis.text.x = element_blank(),
        panel.grid.major = element_blank())
```

``` r
start <- bill["start", "platform"]
join <- bill["start", "facility"]
run <- bill["year", "platform"]
keep <- bill["year", "facility"]
in_one <- sum(waves[c("1", "2", "3")])   # join in months 1 to 12
in_two <- nrow(places) - in_one   # the rest, paper ones too
year1 <- start + run + in_one * (join + keep)
year2 <- run + in_two * join + nrow(places) * keep
later <- run + nrow(places) * keep
c(year1 = year1, year2 = year2, later = later)
```

      year1   year2   later 
    1153220 1002600  608200 

``` r
c(five = year1 + year2 + 3 * later,
  ten = year1 + year2 + 8 * later)
```

       five     ten 
    3980420 7021420 

{{% lectures/then %}}
What is in the sum, and ten years of it
{{% /lectures/then %}}
{{% /lectures/code %}}

## Who can say stop

Each decision gets [one name](/lectures/digital-health/governance/). The health
officer answers for the aim and for pausing, the director for money, the records
officer for the lists and the engineer for the system. The nurse from the desk
sits at the same table, and so does a parent.

Every month we count three things.

1.  How many of the children due have had the second dose, in all 120 places,
    joined or not?
2.  How many visits reach the shared system?
3.  How many calls for help? In the simulated joining a place rang about nine
    times in its first month, so a wave of 28 means some 250 calls.

In the rehearsal each wave had helpers for its first three months
(<a href="#fig-after" class="quarto-xref">Figure 2</a>).

<figure id="fig-after">
<img src="figures/fig-after-1.svg" alt="Six lines, one for each wave of the simulated rollout, over the first six months after joining. The dashed pilot line stays high, near nine visits in ten. The five other lines start between about three quarters and nine tenths and all drop by about fifteen to twenty points between the third and fourth month, ending below a horizontal line at three in four." loading="lazy">
<figcaption>Figure 2: Simulated rehearsal: fewer visits arrive once the helpers leave. Dashed: the pilot.</figcaption>
</figure>

So our rule waits until they have left. **No new wave starts
until the one before has had a month on its own and still sends at least three
visits in four.**

The second wave sent 87% of its visits
with helpers and 72% in its first month without. The
rule would have held back the third wave. We chose it after seeing this, and the
simulated data were built to sag, so they cannot prove it right. The director, who
once framed the pilot's chart, puts a name to the rule.

Stopping needs a sentence of its own. If, a year after wave 1, joined places do
no better for children than waiting ones, the health officer and the director
change the plan or drop it. That comparison is
[no trial](/lectures/community-epidemiology/evaluation/), but it is still better
than a feeling.

{{% lectures/takeaway %}}

On our simulated places 30 of 120 are not ready, and the
first year costs 1,153,220 invented US dollars. No new wave starts until the
one before has sent three visits in four on its own.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
What the rehearsal says about readiness
<!--slot-->

Over the two simulated years, places that pass our two tests sent
73% of their visits, and places that fail them
58%. This does not prove the tests. The simulation of
[that joining](/lectures/digital-health/scale/) was written so that time online,
trained staff and a technician all count, and a real province would show its own mixture. The two
tests are a floor, chosen because somebody can check them on a visit in an hour.

Our line for a pause, three visits in four, is stricter than the example of 70 in
100 in [The Pilot That Never Grew Up](/lectures/digital-health/scale/). That one
would have let the third wave start and held back the fourth. Neither number comes
from evidence, and each has to be written down before the figures it judges are
seen.

{{% lectures/code %}}

``` r
on$ready <- places$ready[on$facility]
test <- aggregate(cbind(sent, visits) ~ ready, on, sum)
test$share <- test$sent / test$visits
test
```

      ready    sent  visits     share
    1 FALSE  184788  319035 0.5792092
    2  TRUE 1648325 2252118 0.7318999

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
roll <- read.csv("../files/rollout.csv")   # simulated
on <- roll[roll$connected == 1, ]
on$month <- match(on$month, sort(unique(roll$month)))
began <- tapply(on$month, on$facility, min)
on$since <- on$month - began[as.character(on$facility)] + 1
by <- aggregate(cbind(sent, visits, calls) ~ wave + since,
                data = on[on$since <= 6, ], FUN = sum)
by$share <- by$sent / by$visits
round(100 * xtabs(share ~ since + wave, by))
```

         wave
    since  1  2  3  4  5  6
        1 95 87 83 87 83 76
        2 95 87 83 87 83 76
        3 96 87 83 87 84 76
        4 88 72 66 73 66 55
        5 88 72 65 72 66 54
        6 87 71 64 71 65 53

``` r
round(sum(on$calls[on$since == 1]) / sum(on$since == 1), 1)
```

    [1] 8.9

``` r
by$group <- ifelse(by$wave == 1, "pilot", "later")
ggplot(by, aes(since, 100 * share, group = wave)) +
  geom_vline(xintercept = 3.5, colour = "#484d54",
             linetype = "dotted") +
  geom_hline(yintercept = 75, colour = "#8a4b00") +
  geom_line(aes(linetype = group, colour = group),
            linewidth = 0.8) +
  geom_point(aes(colour = group)) +
  annotate("text", x = 3.6, y = 97, hjust = 0,
           label = "helpers gone") +
  annotate("text", x = 1, y = 72, hjust = 0, colour = "#8a4b00",
           label = "3 in 4") +
  scale_colour_manual(guide = "none",
    values = c(later = "#0f7981", pilot = "#161c26")) +
  scale_linetype_manual(guide = "none",
    values = c(later = "solid", pilot = "dashed")) +
  scale_x_continuous(breaks = 1:6) +
  scale_y_continuous(limits = c(50, 100)) +
  labs(x = "Month since joining", y = "Visits that arrived (%)")
```

``` r
two <- by[by$wave == 2 & by$since <= 4, ]
two$helpers <- ifelse(two$since <= 3, "there", "gone")
second <- aggregate(cbind(sent, visits) ~ helpers, two, sum)
second$share <- second$sent / second$visits
second
```

      helpers   sent visits     share
    1    gone  39941  55389 0.7210999
    2   there 143827 165350 0.8698337

{{% lectures/then %}}
What the rehearsal says about readiness
{{% /lectures/then %}}
{{% /lectures/code %}}

## The page

{{% lectures/table id="tbl-page" %}}

<div class="table-scroll">

|  | Our answer |
|:---------|:-------------------------------------------------------------|
| The problem | Second vaccinations are missed. Unknown how many: count first. |
| Who uses it | A nurse, with a weekly list of who has not come. The health officer, with the count. |
| On what | One patient list, one place list. Paper where there is no line. |
| In what order | 10 places, then 80 in three waves, then 25 after repairs. 5 on paper. |
| Money (invented) | 1.15 million dollars, then 1.00 million, then 0.61 million every year. |
| Who decides | Health officer: aim and pause. Director: money. Records officer: lists. Engineer: system. A nurse and a parent at the table. |
| Watch and stop | Second doses, visits sent, calls. Pause below 3 in 4. Review a year after wave 1. |

</div>

<!--slot-->
Table 1: The plan on one page, for an invented province.
{{% /lectures/table %}}

The doctor reads <a href="#tbl-page" class="quarto-xref">Table 1</a> from the top, the engineer from the bottom. Neither
finds anything on purchasing, pharmacies, laboratories, medical pictures, worn
devices or most of the world's law, which the page leaves out.

{{% lectures/code %}}

``` r
page <- rbind(
  c("The problem",
    paste("Second vaccinations are missed. Unknown how many:",
          "count first.")),
  c("Who uses it",
    paste("A nurse, with a weekly list of who has not come. The",
          "health officer, with the count.")),
  c("On what",
    paste("One patient list, one place list. Paper where there",
          "is no line.")),
  c("In what order",
    paste0(waves[["1"]], " places, then ",
           sum(waves[c("2", "3", "4")]), " in three waves, then ",
           waves[["R"]], " after repairs. ", waves[["P"]],
           " on paper.")),
  c("Money (invented)",
    paste0(million(year1), " dollars, then ", million(year2),
           ", then ", million(later), " every year.")),
  c("Who decides",
    paste("Health officer: aim and pause. Director: money.",
          "Records officer: lists. Engineer: system. A nurse and",
          "a parent at the table.")),
  c("Watch and stop",
    paste("Second doses, visits sent, calls. Pause below 3 in 4.",
          "Review a year after wave 1.")))
```

{{% /lectures/code %}}

## A good page can still fail

In 2009 Kaplan and Harris-Salamone, from the research on failed health computer projects
and a workshop, reported a growing consensus that the trouble is social, cultural
and financial, more managerial than technical. Or, as one person there put it,
"failure is in the eye of the stakeholder".[^2]

Somebody will offer a **maturity model**, a ladder of stages from paper to
something splendid. A review found 68 such models in health care up to 2017. Of
its 101 sources, 62 described benefits in words and two in numbers.[^3]
Others add that many measure the technology rather than what it
achieves.[^4]

In our province 12 places with records on a computer fail a test, and
51 on paper pass both. So a place's rung does not tell the nurse there
what to do on Monday.

{{% lectures/code %}}

``` r
table(record = places$record, ready = places$ready)
```

             ready
    record    FALSE TRUE
      paper      18   51
      program    12   39

{{% /lectures/code %}}

## The law, three months from now

The European Health Data Space, Regulation (EU) 2025/327, applies in general
from 26 March 2027, with large parts following in 2029 and 2031 (Article
105).[^5] It covers [care abroad](/lectures/digital-health/borders/) and the
[further use of records](/lectures/digital-health/reuse/). In September 2026 the
Commission added three implementing regulations:

- 2026/2083 covers security, interoperability, running and compliance checks for
  MyHealth@EU, the network between countries (Article 1), from 26 March
  2027.[^6]
- 2026/2098 sets the least that a holder of data must say to describe a data set
  for further use (Article 1), from 26 March 2029.[^7]
- 2026/2099 is about identifying patients, professionals and providers across
  borders (Article 1), from 26 March 2027, with the digital wallet parts from 2029
  (Article 9).[^8]

## Twelve questions for Monday

The doctor wants them on the back of the page.

1.  Where does the [nurse's day](/lectures/digital-health/needs/) stick?
2.  What [has to work](/lectures/digital-health/system/) to type one name?
3.  Will this place have [power and a line](/lectures/digital-health/ground/) on
    the day?
4.  Who keeps the [list of places](/lectures/digital-health/registries/) true?
5.  When did we last [restore a backup](/lectures/digital-health/security/)?
6.  How do we [take a change back](/lectures/digital-health/safety/)?
7.  Whose [name stands against](/lectures/digital-health/governance/) this
    decision?
8.  Who pays in [year five](/lectures/digital-health/ownership/)?
9.  Who is [left outside](/lectures/digital-health/divide/), and which other
    door stays open?
10. Who answers when the [engineer is away](/lectures/digital-health/team/)?
11. What [went wrong elsewhere](/lectures/digital-health/countries/)?
12. Who may use the records
    [besides for care](/lectures/digital-health/reuse/)?

The engineer also has a list of ten mistakes, and the records officer has one of
where to find each chapter.

{{% lectures/deeper %}}
Ten mistakes, and where to find each chapter
<!--slot-->

**Ten mistakes.** The engineer earned these one scar at a time.

1.  Buying the [app before naming the problem](/lectures/digital-health/landscape/).
2.  Letting each program keep its
    [own list of patients](/lectures/digital-health/architecture/).
3.  Calling a copy in the same room a
    [backup](/lectures/digital-health/hosting/).
4.  Hearing "99%" without
    [turning it into hours](/lectures/digital-health/reliability/).
5.  Moving online a
    [visit that needs hands](/lectures/digital-health/telehealth/).
6.  Opening the record to patients with no thought for
    [bad news at night](/lectures/digital-health/portal/).
7.  Counting [downloads as benefit](/lectures/digital-health/evidence/).
8.  Piloting only where [it cannot fail](/lectures/digital-health/scale/).
9.  Sending a [report that names nobody](/lectures/digital-health/learning/) to
    act on it.
10. Switching on a model without a
    [check on our own patients](/lectures/digital-health/models/).

**When the telephone rings.** The records officer pins this inside the cupboard door, sorted by what people
shout down the line.

**What is it all?**

- "Forty apps?" [An App for Everything](/lectures/digital-health/landscape/)
- "Only four seconds?"
  [Under the Screen](/lectures/digital-health/system/)
- "The fan stopped."
  [No Power, No Record](/lectures/digital-health/ground/)

**Building it**

- "The same name, seven times."
  [A City Without a Plan](/lectures/digital-health/architecture/)
- "How many clinics?"
  [Three Lists of the Same Clinics](/lectures/digital-health/registries/)
- "Next to the kettle."
  [Somebody Else's Computer](/lectures/digital-health/hosting/)
- "But 99%!"
  [Ninety-Nine Per Cent](/lectures/digital-health/reliability/)
- "It wants money."
  [The Day the Screens Went Black](/lectures/digital-health/security/)
- "The allergies vanished."
  [A Small Update on Tuesday](/lectures/digital-health/safety/)

**Reaching people**

- "Four hours by bus."
  [The Doctor on the Telephone](/lectures/digital-health/telehealth/)
- "May I see?" [My Own Folder](/lectures/digital-health/portal/)
- "No queue, and no patient."
  [Who Is Left Outside?](/lectures/digital-health/divide/)
- "Everyone downloaded it."
  [Does the App Work?](/lectures/digital-health/evidence/)

**Running it**

- "Whose standard?" [Who Decides?](/lectures/digital-health/governance/)
- "It was free."
  [Who Pays for Year Five?](/lectures/digital-health/ownership/)
- "It worked in five."
  [The Pilot That Never Grew Up](/lectures/digital-health/scale/)
- "And abroad?"
  [Six Roads to One Record](/lectures/digital-health/countries/)
- "My tablets are at home."
  [A Prescription Abroad](/lectures/digital-health/borders/)
- "We want your records."
  [May We Ask Your Data?](/lectures/digital-health/reuse/)

**Making it work**

- "Who drew this screen?"
  [Ask the Nurse First](/lectures/digital-health/needs/)
- "Back on the 15th."
  [The Engineer Goes on Holiday](/lectures/digital-health/team/)
- "Thirty unopened reports."
  [What Changed Because of It?](/lectures/digital-health/learning/)
- "It promises 95%."
  [Can We Plug In an AI?](/lectures/digital-health/models/)

{{% /lectures/deeper %}}

## Monday, and the power is out

On Monday at eight the doctor arrives with the page. The fan is still, the screen
black, and the engineer is already under the table with the torch.

The folder of 303 patients[^9] lies on the desk, and the blank paper forms
are in the drawer. The first patient in the folder is a man of
63. Neither the folder nor the forms need a socket.

"So much for your system," says the doctor.

"Ask it something," says the engineer, and opens a laptop charged on Friday, with
this week's list of children who are due on it and a printout in case the laptop
fails too.

The statistician, down from upstairs for once, asks how anybody knows that the
list is complete. The records officer takes out a pencil and starts counting it
against the book, while the nurse rings the first name.

The ministry wanted to know how the records would arrive every day. There was also
the question of whether anybody can read them on a Monday morning when the power
is out. Today somebody can.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
nrow(heart)
```

    [1] 303

``` r
heart$age[1]
```

    [1] 63

{{% /lectures/code %}}

[^1]: World Health Organization (2020). *Digital implementation investment
    guide (DIIG): integrating digital interventions into health programmes*.
    <https://www.who.int/publications/i/item/9789240010567>

[^2]: Kaplan B, Harris-Salamone KD (2009). Health IT success and failure:
    recommendations from literature and an AMIA workshop. *Journal of the
    American Medical Informatics Association*, 16(3), 291-299.
    <https://doi.org/10.1197/jamia.m2997>

[^3]: Kolukısa Tarhan A, Garousi V, Turetken O, Söylemez M, Garossi S
    (2020). Maturity assessment and maturity models in health care: a
    multivocal literature review. *Digital Health*, 6.
    <https://doi.org/10.1177/2055207620914772>

[^4]: Woods L, Eden R, Duncan R, Kodiyattu Z, Macklin S, Sullivan C (2022).
    Which one? A suggested approach for evaluating digital health maturity
    models. *Frontiers in Digital Health*, 4, 1045685.
    <https://doi.org/10.3389/fdgth.2022.1045685>

[^5]: Regulation (EU) 2025/327 of 11 February 2025 on the European Health Data
    Space. <https://eur-lex.europa.eu/eli/reg/2025/327/oj/eng>

[^6]: Commission Implementing Regulation (EU) 2026/2083 of 18 September 2026.
    <https://eur-lex.europa.eu/eli/reg_impl/2026/2083/oj/eng>

[^7]: Commission Implementing Regulation (EU) 2026/2098 of 18 September 2026.
    <https://eur-lex.europa.eu/eli/reg_impl/2026/2098/oj/eng>

[^8]: Commission Implementing Regulation (EU) 2026/2099 of 21 September 2026.
    <https://eur-lex.europa.eu/eli/reg_impl/2026/2099/oj/eng>

[^9]: Janosi A, Steinbrunn W, Pfisterer M, Detrano R (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.
