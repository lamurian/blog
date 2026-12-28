---
title: Three Lists of the Same Clinics
description: >-
  Three offices count the places of care in an invented province and get three
  numbers. We match their simulated lists by hand and by rule, and see what it
  takes to keep one list true.
date: 2024-02-03T00:00:00.000Z
weight: 50
tags:
  - digital-health
  - data-quality
  - record-linkage
  - r
params:
  kind: lecture
---


Three printouts lie on your desk at the heart clinic. The ministry's list of
places of care has 125 rows, the insurer's has
101 and the vaccine office's has 80. The
doctor suggests adding them up, hears the sum of 306 and withdraws
the idea. The director would like one number to send upstairs.

[The ministry's call](/lectures/digital-health/landscape/) has made these lists your
business, since you look after the numbers here and this invented province of ten
districts now owes a record from every place of care, every day. Each record must say
which place it came from, so somebody has to know which places there are.

The three lists are **simulated**, which means that we made them, faults
included. Their place names are made up from Indonesian words, although the
province is on no map. *Puskesmas* means a health centre, *Klinik* a clinic, and
*RS*, short for *rumah sakit*, a hospital. Ours appear as *RSUD*, a regional
public hospital. A **row** is one line of a list. It gives the office's own code
for a place, a name, a kind, a district and the year in which somebody last
checked it.

{{% lectures/code %}}

``` r
lists <- read.csv("../files/lists.csv",
                  colClasses = c(code = "character"))
table(lists$list)
```

     insurer ministry vaccines 
         101      125       80 

{{% /lectures/code %}}

## Three offices, three answers

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Three horizontal bars. The ministry's has 125 rows and the insurer's 101, each with health centres, clinics and hospitals. The vaccine office's has 80 rows and no clinics." loading="lazy">
<figcaption>Figure 1: The rows of the three simulated lists, by kind of place. The vaccine office lists no clinic.</figcaption>
</figure>

The insurer lists places it has a contract with. The vaccine office lists where
it delivers, which in our province means health centres and hospitals
(<a href="#fig-three" class="quarto-xref">Figure 1</a>). Part of the gap between the three counts is therefore nobody's
fault.

For the rest we must know which rows stand for the same place. The quickest try
is to have a computer look for each name from the other two offices in the
ministry's list, spelled exactly the same.

{{% lectures/keynumber %}}
28%
<!--slot-->

of the vaccine office's rows find their name in the ministry's list, if the
spelling must be identical. For the insurer it is
57%.

{{% /lectures/keynumber %}}

To a computer,
*PKM Dahlia 2* and *Puskesmas Dahlia II* are two different things.

{{% lectures/code %}}

``` r
library(ggplot2)
by_kind <- as.data.frame(table(list = lists$list, kind = lists$kind))
by_kind$office <- factor(offices[as.character(by_kind$list)],
                         rev(offices))
by_kind$Kind <- factor(kinds[as.character(by_kind$kind)], kinds)
ggplot(by_kind[by_kind$Freq > 0, ], aes(Freq, office, fill = Kind)) +
  geom_col(width = 0.7, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = Freq), colour = "white",
            position = position_stack(vjust = 0.5, reverse = TRUE)) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00", "#4d5560")) +
  labs(x = "Rows in the list", y = NULL, fill = NULL)
```

``` r
ministry <- lists[lists$list == "ministry", ]
others <- lists[lists$list != "ministry", ]
same_name <- others$name %in% ministry$name
round(100 * tapply(same_name, others$list, mean))
```

     insurer vaccines 
          57       28 

{{% /lectures/code %}}

## Seven rows and a pencil

"Give me a pencil," says the records officer, who is paid to keep records true,
and copies out seven rows, all of them health centres. *PKM* and *Pusk.* are short for Puskesmas. *Barat* means
west, and *II* is the second of that name.

{{% lectures/table id="tbl-seven" %}}
<div class="table-scroll">

| List           | Name                    | District |
|:---------------|:------------------------|---------:|
| Ministry       | Puskesmas Bougenvil     |        1 |
| Insurer        | Pusk. Bougenvil         |        1 |
| Vaccine office | Pusk. Bougenvil         |        2 |
| Ministry       | Puskesmas Bougenvil II  |        2 |
| Vaccine office | Pusk. Bougenvil II      |        2 |
| Ministry       | Puskesmas Teratai Barat |        1 |
| Vaccine office | PKM Tertaai Barat       |        1 |

</div>
<!--slot-->
Table 1: Seven rows of the simulated lists, as typed.
{{% /lectures/table %}}
{{% lectures/walkthrough id="1" %}}
How many places are in these seven rows?
<!--slot-->

1.  As typed, there are 6 different names.

2.  Write the short forms out. 4 names are
    left.

    Bougenvil, Bougenvil II, Teratai Barat, Tertaai Barat

3.  *Tertaai* is *Teratai* with two letters swapped, and everything else agrees.
    We take it for a slip of the finger.

4.  One *Bougenvil* sits in district 2, the home of *Bougenvil II*. Either the
    row has lost its *II* or its district is wrong. The same office already has
    *II* on a row of its own, so we take the district to be the mistake, although
    the lists alone cannot prove it.

{{% lectures/result %}}

Seven rows, three places. Two of the steps needed a person to make up their
mind.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# Capitals do not count, short forms are written out, II is 2.
clean <- function(name) {
  name <- toupper(name)
  name <- sub("^(PKM|PUSK\\.)", "PUSKESMAS", name)
  sub(" II$", " 2", name)
}
length(unique(rows$name))
```

    [1] 6

``` r
length(unique(clean(rows$name)))
```

    [1] 4

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That was seven rows of 306.

{{% lectures/code %}}

``` r
codes <- c("M1030", "225944", "V-006", "M1439", "V-055",
           "M1010", "V-003")
rows <- lists[match(codes, lists$code),
              c("list", "name", "district")]
print(rows, row.names = FALSE)
```

         list                    name district
     ministry     Puskesmas Bougenvil        1
      insurer         Pusk. Bougenvil        1
     vaccines         Pusk. Bougenvil        2
     ministry  Puskesmas Bougenvil II        2
     vaccines      Pusk. Bougenvil II        2
     ministry Puskesmas Teratai Barat        1
     vaccines       PKM Tertaai Barat        1

``` r
knitr::kable(
  data.frame(offices[rows$list], rows$name, rows$district),
  col.names = c("List", "Name", "District"), row.names = FALSE,
  align = "llr")
```

{{% lectures/then %}}
How many places are in these seven rows?
{{% /lectures/then %}}
{{% /lectures/code %}}

## A rule for the other rows

The records officer's steps can be written as a rule that a computer follows.
It cleans the spelling and then calls two rows the same place if name, district
and kind all agree. This is **record matching**. Patients are matched with points
for each clue, which
[the interoperability course explains](/lectures/interoperability/identity/).

We also try a forgiving rule. It still wants the same district and kind, but it
lets the cleaned names differ by up to two letters.

Our simulated lists also carry a column that no real list has: the place each
row truly stands for. We open it only for marking.

{{% lectures/table id="tbl-marks" %}}

<div class="table-scroll">

| Rule           | Joined rightly | Joined wrongly | Missed |
|:---------------|---------------:|---------------:|-------:|
| Same spelling  |             80 |              0 |     95 |
| Our rule       |            145 |              0 |     30 |
| Forgiving rule |            170 |              2 |      3 |

</div>

<!--slot-->
Table 2: Marking three rules on the 175 simulated rows that have a partner in the ministry's list.
{{% /lectures/table %}}

<a href="#tbl-marks" class="quarto-xref">Table 2</a> makes the forgiving rule look like a bargain, until we read its
2 mistakes. Both times the row had the wrong
district, and the rule joined it to a namesake with *II* at the end. To a
computer *II* is just two letters.

A missed row stays on a pile where somebody can see it. A wrong join disappears
from view, because two health centres now share one line, and perhaps one
delivery of vaccine, while nothing looks odd. So we would let a rule join only
what agrees, let it suggest what nearly agrees, and leave the suggestions to a
person.

A score of no wrong joins flatters our rule, since in our invented province no
two places of one kind share a name. A team that assembled lists of health
facilities across Africa reports that real place names repeat within a country
and are spelled differently by different writers.[^1] There the district
check earns its keep.

{{% lectures/deeper %}}
What the district check costs here
<!--slot-->

Cleaned names alone, without district or kind, find
149 rows rightly, against
145 for our rule. The check on the district throws away
4 true pairs, rows
typed with a wrong district, and prevents no wrong one. Where names repeat, it
is what keeps two places apart.

The forgiving rule counts the fewest single letters to add, drop or change that
turn one name into the other, so two swapped letters count as two. Run on the
ministry's list alone, our rule finds 3 of the
4 places entered twice.

Our invented closed places all have *Lama*, "old", in their names. No real list
is so obliging, and no rule here uses it.

{{% lectures/code %}}

``` r
by_clean <- match(clean(others$name), clean(ministry$name))
mark(by_clean)
```

    rightly wrongly  missed 
        149       0      26 

``` r
sum(duplicated(key(ministry)))  # found within one list
```

    [1] 3

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
key <- function(d) paste(clean(d$name), d$district, d$kind)
partner <- match(key(others), key(ministry))  # NA: none found
sum(!is.na(partner))
```

    [1] 145

``` r
forgiving <- function(i) {
  near <- which(ministry$district == others$district[i] &
                  ministry$kind == others$kind[i])
  apart <- adist(clean(others$name[i]),
                 clean(ministry$name[near]))
  if (min(apart) > 2) NA else near[which.min(apart)]
}
partner2 <- sapply(seq_len(nrow(others)), forgiving)
sum(!is.na(partner2))
```

    [1] 172

``` r
inside <- others$facility %in% ministry$facility  # the truth
mark <- function(partner) {
  joined <- !is.na(partner)
  same <- ministry$facility[partner] == others$facility
  c(rightly = sum(joined & same, na.rm = TRUE),
    wrongly = sum(joined & !same, na.rm = TRUE),
    missed = sum(!joined & inside))
}
marks <- rbind(exact = mark(match(others$name, ministry$name)),
               rule = mark(partner), forgiving = mark(partner2))
marks
```

              rightly wrongly missed
    exact          80       0     95
    rule          145       0     30
    forgiving     170       2      3

{{% lectures/then %}}
What the district check costs here
{{% /lectures/then %}}
{{% /lectures/code %}}

## Counting the open places

Poured into one by our rule, the 306 rows become
153 entries, which is a fourth number. Some places are
still there twice, and the rule cannot know which have closed. The column of
truth can tell.

{{% lectures/table id="tbl-held" %}}

<div class="table-scroll">

| List           | Open places | Second entries | Closed places |
|:---------------|------------:|---------------:|--------------:|
| Ministry       |         115 |              4 |             6 |
| Insurer        |          97 |              0 |             4 |
| Vaccine office |          80 |              0 |             0 |

</div>

<!--slot-->
Table 3: What the rows of each simulated list really are.
{{% /lectures/table %}}

Together the lists hold 119 different open places. The province, also
simulated, has 120. One clinic in district
7 is on no list at all, and no matching finds a place that nobody
wrote down. Somebody has to go and look.

Money and vaccine go where a list points. The insurer's list of contracts still
has 4 closed places on it. If deliveries follow the
vaccine office's list, 2 open health centres or hospitals get none.

The list also supplies the **denominator**, the number under the line in a share.
Suppose
all 115 open places on the ministry's list send their
monthly report. The ministry reads 115 of
125, or
92%, and chases
10 rows that cannot answer.

{{% lectures/code %}}

``` r
open <- lists$facility < 900  # 901 and up: a place that closed
second <- duplicated(lists[c("list", "facility")])
held <- cbind(
  open = tapply(open & !second, lists$list, sum),
  twice = tapply(open & second, lists$list, sum),
  closed = tapply(!open, lists$list, sum))[names(offices), ]
held
```

             open twice closed
    ministry  115     4      6
    insurer    97     0      4
    vaccines   80     0      0

``` r
length(unique(lists$facility[open]))
```

    [1] 119

``` r
province <- read.csv("../files/facilities.csv")
nrow(province)
```

    [1] 120

``` r
lost <- province[!province$facility %in% lists$facility, ]
lost[, c("kind", "district")]
```

         kind district
    88 clinic        7

{{% /lectures/code %}}

## What counts as one place

"A clinic opens a second door across town," says the engineer. "Is that one
place or two?"

"Depends who is asking," says the doctor, who has just described how we got three
lists.

The World Health Organization (WHO) and its partners have a guide to such
lists. It advises settling first what counts as a facility and which kinds go
in.[^2] The rest needs settling too. <a href="#tbl-life" class="quarto-xref">Table 4</a> is our suggestion. Another
province may answer differently, provided it writes the answer down.

{{% lectures/table id="tbl-life" %}}
<div class="table-scroll">

| What happens | Its number | In the list |
|:---|:---|:---|
| A place opens | A new one | Added as open |
| It moves | The same | New address, old one kept |
| New name or owner | The same | New value, old one kept |
| A branch with its own staff opens | Its own | A second entry |
| It closes | The same, for ever | Marked closed, kept |
| It was entered twice | One survives | The other points to it |

</div>
<!--slot-->
Table 4: Our suggestion for the life of an entry.
{{% /lectures/table %}}

## One list, one owner, one number

Such a list is called a **master facility list**. The guide's words are
"the complete, up-to-date, authoritative listing of the health facilities in a
particular country", and ours is for a province. *Authoritative* means that when
two lists disagree, this one holds until it is corrected. The program that stores
and shares it is a **facility registry**.

It needs an owner. The guide asks for a home that is accountable and able to keep
it up for years, often a part of the ministry of health. We would add one person's
name on the door. Copying should run one way only, says the guide: other offices
take names and numbers from this list into theirs.

It needs a number. Today our first Bougenvil is M1030 to the ministry, 225944 to
the insurer and V-006 to the vaccine office. The guide wants a number that says
nothing about the place, since names and borders change, and that stays once
given. We would add that it is never given out again, even after a closure,
because old reports still point at it.

And it needs few columns. The guide's minimum is roughly number, official name,
kind, owner, address and district, contact, a point on the map, whether it is
open, and the date of the information. Every further column is one more thing to
keep true.

{{% lectures/deeper %}}
Why the number should mean nothing
<!--slot-->

A code such as "district 3, health centre 7" reads nicely until district 3 is cut
in two. The guide reports that the Philippines tried codes built from
administrative units and found them too hard to maintain, because the units
changed often. It also advises against codes that begin with a zero, which some
programs silently drop, and against numbers made up by hand. Our
codes are read as text for the same reason: V-006 is a label, and nobody will
ever add two of them.

{{% /lectures/deeper %}}

## Who may change what

Somebody who works at a centre, or near it, hears first that it has moved, long
before the keeper of the list does. So many people may **propose** a change, and
few may **approve** it.

In our province the head of a place could propose a new telephone number, and
the district office an opening or a closure, after seeing it. The list's office
approves. A log keeps old value, new value, date, proposer and approver.

The guide's log also says which of two things happened. A **correction** means
the old value was never true, like our vaccine office's wrong district. A **real
change** means it was true until last Tuesday. Whoever recounts last year needs to
know which.

Nothing is deleted. A closed centre saw patients, and their records still name
it.

## How it stays true next year

Entries go out of date from the day they are typed. One of the guide's tests of
a list that works is that its entries were verified within the past two years.

<figure id="fig-checked">
<img src="figures/fig-checked-1.svg" alt="Three panels of bars by year from 2016 to 2023. Most rows of the insurer and the vaccine office were checked in 2022 or 2023. The ministry's rows are spread back to 2016, and only 37% were checked in 2022 or 2023." loading="lazy">
<figcaption>Figure 2: When each row of the simulated lists was last checked. The ministry’s list is mostly old.</figcaption>
</figure>

In the ministry's list 37% of the rows pass
(<a href="#fig-checked" class="quarto-xref">Figure 2</a>). Proposals alone will not fix this, because a place that sends no
news may have nothing to report, or may be shut. Somebody must also go and ask,
all year round.

{{% lectures/walkthrough id="2" %}}
How much checking does a year need?
<!--slot-->

1.  We check every open place once a year.

    120 / 12 = 10 places a month

2.  Share them among the districts.

    10 / 10 = 1 per district a month, on average

3.  The ministry also has 79 rows last checked before 2022. At the same
    pace they take

    79 / 10 = 8 months

{{% lectures/result %}}

Ten checks a month, about one in each district, keep a yearly round going, if
checking is somebody's job.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
a_month <- nrow(province) / 12
a_month / length(unique(province$district))
```

    [1] 1

``` r
old_rows <- sum(lists$list == "ministry" & !recent)
old_rows / a_month
```

    [1] 7.9

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A supervision round that already happens can carry the check. The guide warns that such rounds may happen less often than the rules say, and
may skip private places altogether.

{{% lectures/code %}}

``` r
recent <- lists$checked >= 2022  # two years up to the end of 2023
tapply(recent, lists$list, sum)[names(offices)]
```

    ministry  insurer vaccines 
          46       83       67 

``` r
seen <- as.data.frame(table(list = lists$list, year = lists$checked))
seen$year <- as.integer(as.character(seen$year))
seen$office <- factor(offices[as.character(seen$list)], offices)
seen$age <- ifelse(seen$year >= 2022, "2022 or 2023", "earlier")
ggplot(seen, aes(year, Freq, fill = age)) +
  geom_col() +
  facet_wrap(~office, ncol = 1) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = 2016:2023) +
  scale_y_continuous(breaks = c(0, 20, 40)) +
  labs(x = "Year last checked", y = "Rows", fill = "Checked")
```

{{% lectures/then %}}
How much checking does a year need?
{{% /lectures/then %}}
{{% /lectures/code %}}

## People have numbers too

The ministry's next question will be how many health workers there are. The same
idea applies. WHO has proposed a minimum set of data for a **health workforce
registry**, a single authoritative source that counts those who work or have
worked, in public and private service. It records each licence, the permission to
practise, with the date it was issued and the date it runs out.[^3]

The same rules serve: one number for life, a lapsed licence marked rather than
removed, and licences confirmed by the body that grants them. One thing differs.
A list of nurses is about people, so who
[may read it](/lectures/interoperability/access/) has to be decided first.

{{% lectures/deeper %}}
What larger lists have shown
<!--slot-->

The team that remarked on repeated names gathered 98,745 public health facilities
in 50 countries and islands of sub-Saharan Africa, from government and other
sources. Every source database had duplicates. Another team later looked for
official national lists that anybody could download and analyse, and found them
for seven of 52 African countries. They may have missed some, as they say
themselves. Their verdict is that such lists are unlikely ever to be entirely
complete or accurate, and that opening them to others helps to update them.[^4]

{{% /lectures/deeper %}}

## The number for the director

Now the director can have a number.

{{% lectures/takeaway %}}

The province has 120 places of care. Between them, its three lists, of
125, 101 and 80 rows,
hold 119 of those places, and no office had the right number.

{{% /lectures/takeaway %}}

We can give 120 only because the province and its column of truth
are simulated. A real office would have to go and look for the missing clinic.
We propose a master list at the ministry with one named keeper and
10 checks a month, and until those checks have begun the director's
number should carry the date on which it was counted.

[^1]: Maina J, Ouma PO, Macharia PM, et al. (2019). A spatial database of
    health facilities managed by the public health sector in sub Saharan Africa.
    *Scientific Data*. <https://doi.org/10.1038/s41597-019-0142-2>

[^2]: World Health Organization (2018). *Master Facility List Resource
    Package: guidance for countries wanting to strengthen their Master Facility
    List*. <https://www.who.int/publications/i/item/-9789241513302>

[^3]: World Health Organization (2015). *Human resources for health
    information system: minimum data set for health workforce registry*.
    <https://www.who.int/publications/i/item/9789241549226>

[^4]: South A, Dicko A, Herringer M, et al. (2021). A reproducible picture of
    open access health facility data in Africa and R tools to support
    improvement. *Wellcome Open Research*.
    <https://doi.org/10.12688/wellcomeopenres.16075.2>
