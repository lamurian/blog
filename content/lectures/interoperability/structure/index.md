---
title: A Place for Everything
description: >-
  A form says 03/04/50, and a computer reads it without complaint, in the wrong
  century. We give each value a place of its own kind, write down why a place is
  empty, keep each fact once, and check 617 patients against a list of promises.
date: 2023-03-11T00:00:00.000Z
weight: 50
tags:
  - data-modelling
  - interoperability
  - r
params:
  kind: lecture
---


One patient's record has to reach another town from the heart clinic where you
are new. The patient is in our folder of 303 patients examined at the Cleveland
Clinic in the 1980s, names removed, and has [fallen ill there](/lectures/interoperability/information/).
Meanwhile a referral form, invented for this chapter, arrives from another
hospital. Beside "date of birth" somebody has
written **03/04/50**.

"Third of April, 1950," says the doctor, who is in a hurry.

"Or fourth of March," says the records officer, who does the clinic's
filing. "Which hospital filled it in?"

## Ask the computer, and it answers

The records officer tries it on the desk computer first. Told that the day comes
first, it answers 3 April 2050.

So the person on the form will not be born for years, because the software we use
reads a year from 00 to 68 as 2000 and something. The computer has not said that
anything was unclear. It picked a meaning and carried on.

{{% lectures/walkthrough id="1" %}}
How many dates can 03/04/50 be?
<!--slot-->

1.  There is no month 50 and no day 50, so 50 is the year.

2.  The year has lost its century, so it is 1950 or 2050.

3.  Of 03 and 04, one is the day and the other the month, which makes two ways.

    2 centuries × 2 ways = 4

{{% lectures/result %}}

The readings are 4 March 1950; 3 April 1950; 4 March 2050; 3 April 2050. Common sense
removes those in 2050. Nothing on the paper chooses between the other two.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
parts <- c(3, 4, 50) # as written: 03/04/50
orders <- expand.grid(day = 1:3, month = 1:3, year = 1:3)
orders <- subset(orders, day != month & day != year &
                   month != year)
tries <- merge(orders, data.frame(century = c(1900, 2000)))
written <- sprintf("%d-%02d-%02d",
                   tries$century + parts[tries$year],
                   parts[tries$month], parts[tries$day])
dates <- as.Date(written, format = "%Y-%m-%d")
readings <- sort(dates[!is.na(dates)])
readings
```

    [1] "1950-03-04" "1950-04-03" "2050-03-04" "2050-04-03"

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The cure is old and dull. A date gets four digits for the year, then two for the
month and two for the day, as in **1950-04-03**. The international standard is **ISO 8601**. A
free internet document, RFC 3339 (2002), takes a strict slice of its 1988
edition, and calls 10/11/1996 unfit for exchange between countries.[^1] Written the new way,
our date has one reading, provided both sides have agreed to the rule.

{{% lectures/deeper %}}
What else the date standard settles
<!--slot-->

RFC 3339 tells internet programs to write years with four digits. It also points
out a free gift: with the largest part first, dates written this way fall into
time order when a program sorts them as ordinary text.

The second list is in order of the day of the month, which interests nobody. A
moment in the day needs more than a date: the standard adds the hour, minute and
second, and how far that clock stands from world time (UTC). Without the last
part, "03:00" in two towns may be two different moments.

{{% lectures/code %}}

``` r
sort(c("2023-03-11", "1950-04-03", "2001-12-31"))
```

    [1] "1950-04-03" "2001-12-31" "2023-03-11"

``` r
sort(c("11/03/2023", "03/04/1950", "31/12/2001"))
```

    [1] "03/04/1950" "11/03/2023" "31/12/2001"

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
as.Date("03/04/50", format = "%d/%m/%y")  # day first
```

    [1] "2050-04-03"

``` r
as.Date("03/04/50", format = "%m/%d/%y")  # month first
```

    [1] "2050-03-04"

{{% lectures/then %}}
How many dates can 03/04/50 be?
{{% /lectures/then %}}
{{% lectures/then %}}
What else the date standard settles
{{% /lectures/then %}}
{{% /lectures/code %}}

## Most of the year keeps quiet

The muddle survives because most dates can be read only one way and pass
without a quarrel. In 25/04, for instance, 25 can only be the day. <a href="#fig-year" class="quarto-xref">Figure 1</a>
colours every day of a year by what happens when day and month change places.

<figure id="fig-year">
<img src="figures/fig-year-1.svg" alt="A grid of 12 months by up to 31 days. The first twelve days of every month are dark brown, except one teal square in each month where day and month have the same number, forming a diagonal. All days from the 13th on are pale grey." loading="lazy">
<figcaption>Figure 1: Every day of 2023. The dark brown days can be read as a different day.</figcaption>
</figure>
{{% lectures/keynumber %}}
132
<!--slot-->

days of every year can be read as another day, if nobody says which part comes
first. That is 36 days in every hundred.

{{% /lectures/keynumber %}}

Nothing in such a date says which habit wrote it, and guessing is no repair.
Somebody has to ask the sender.

A birth date is worth this trouble because it stays the same, while an age goes
out of date. Our folder holds only ages. Its first row is the patient who fell
ill in the other town. His row is real, whatever we have made up around it. He is recorded as
63, on a day that the file does not
give, so no program can work out when he was born. Where the birth date is
known, record it, and let the computer work out the age.

{{% lectures/code %}}

``` r
library(ggplot2)
days <- seq(as.Date("2023-01-01"), as.Date("2023-12-31"), "day")
year <- data.frame(day = as.integer(format(days, "%d")),
                   month = as.integer(format(days, "%m")))
year$kind <- ifelse(year$day > 12, "only one reading",
  ifelse(year$day == year$month, "same either way",
         "two readings"))
year$kind <- factor(year$kind, levels = c(
  "two readings", "same either way", "only one reading"))
ggplot(year, aes(day, factor(month.abb[month],
                             levels = rev(month.abb)))) +
  geom_tile(aes(fill = kind), colour = "white") +
  scale_fill_manual(values = c("#8a4b00", "#0f7981", "#dadbdb")) +
  scale_x_continuous(breaks = c(1, 12, 31),
                     expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = "Day of the month", y = NULL, fill = NULL) +
  theme(panel.grid.major = element_blank())
```

``` r
table(year$kind)
```

        two readings  same either way only one reading 
                 132               12              221 

``` r
mean(year$kind == "two readings")
```

    [1] 0.3616438

{{% /lectures/code %}}

## A place for each kind of thing

A record needs at least five kinds of place, and each goes wrong in its own way
when filled like another.

{{% lectures/table %}}
<div class="table-scroll">

| Kind | Example | Filed wrongly |
|:---------|:---------------------------|:----------------------------------|
| Number | Cholesterol 233 mg/dL | As text, 85 sorts above 603 |
| Date | Birth, 1950-04-03 | As 03/04/50, four readings |
| Code | Chest pain: typical angina | As a number, the average pain is 0.97 |
| Yes or no | Pain on exercise: no | Left blank, looks like "never asked" |
| Text | An identity number (invented) | As a number, its last digit changes |

</div>
<!--slot-->
Five kinds of place, and what a wrong one does.
{{% /lectures/table %}}

A **code** is a short sign for one answer from a fixed list, such as typical
*angina*, the pain of a heart that gets too little blood. A computer will
average codes if asked, and the result means as much as an average postcode.

A number also needs its **unit**, the measure that it
[counts in](/lectures/interoperability/information/). A
cholesterol of 233 mg/dL (milligrams in a tenth of a litre) is
6.0 in mmol/L, which many laboratories use. A
study of 1999 found the unit codes of the time incomplete and
ambiguous.[^2] So put a unit beside every number, or fix it once in the
description of its place, spelled as on
[an agreed list](/lectures/interoperability/laboratory/).

{{% lectures/deeper %}}
Why the last digit changed
<!--slot-->

The software we use stores an ordinary number in 64 bits, which holds whole
numbers exactly only up to 9,007,199,254,740,992. Our invented identity number
is larger, so the nearest number that can be stored takes its place, and the
record now belongs to nobody, or to somebody else. A number with a leading zero
loses the zero as well. When reading a file, say that such a column is text
before the program guesses.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
other <- read.csv("../../data/hospitals.csv")
measured <- other$chol[which(other$chol > 0)]
max(as.character(measured))     # highest, if read as text
```

    [1] "85"

``` r
max(measured)                   # highest, as numbers
```

    [1] 603

``` r
mean(heart$cp)                  # an average of codes
```

    [1] 0.9669967

``` r
id <- "9912345678901235"        # an invented identity number
format(as.numeric(id), scientific = FALSE)
```

    [1] "9912345678901236"

{{% /lectures/code %}}

## Nothing comes in six kinds

Some places hold nothing. Besides the Cleveland patients, the Heart Disease data
hold 617 more, from Budapest, Switzerland and Long Beach, California.[^3]

<figure id="fig-nothing">
<img src="figures/fig-nothing-1.svg" alt="Two sets of three horizontal bars. Cholesterol: Budapest is mostly values with 23 left empty; Switzerland is all zeros, 123 patients; Long Beach has values, 49 zeros and a few empty. Vessels: nearly every patient in all three hospitals is left empty, 291 of 294 in Budapest." loading="lazy">
<figcaption>Figure 2: What stands in two places of the record, in three hospitals. A count of 0 vessels is a real finding; a cholesterol of 0 is not.</figcaption>
</figure>

In <a href="#fig-nothing" class="quarto-xref">Figure 2</a>, cholesterol is 0 for all 123 patients in
Switzerland and 49 of 200 in Long Beach, and the
vessels are blank for 291 of 294 in Budapest.
Counted as values, the zeros pull the Long Beach average cholesterol from
240 down to
179 mg/dL
([more on missing values](/lectures/statistics/missing/)).

A zero and a blank can both mean that there is no number, and neither says why.
The reasons differ.

{{% lectures/table %}}
<div class="table-scroll">

| What happened | An invented case          | What to record |
|:--------------|:--------------------------|:---------------|
| Not asked     | The question was skipped  | "not asked"    |
| Not known     | The patient cannot tell   | "not known"    |
| Not done      | No blood was drawn        | "not done"     |
| Refused       | The patient said no       | "refused"      |
| Zero          | Measured: it came to 0    | the value 0    |
| None          | Asked: takes no medicines | "none"         |

</div>
<!--slot-->
Six kinds of nothing. Only the last two are answers.
{{% /lectures/table %}}

For the first four, best practice is to leave the value out and write the reason
beside it. For the three hospitals we can honestly write only what we saw, a
zero or a blank. The file does not say whether a test was skipped or a result
lost.

How finely to cut the reasons is open to argument. Six
reasons say more than one, and they ask more of a nurse with a queue.
[Standards have their own lists](/lectures/interoperability/profiles/). No list
should fill an empty place with a number.

{{% lectures/code %}}

``` r
places <- c(budapest = "Budapest", switzerland = "Switzerland",
            longbeach = "Long Beach")
states <- c("a value", "a zero", "left empty")
holds <- function(x, zero_is_nothing) {
  ifelse(is.na(x), "left empty",
         ifelse(x == 0 & zero_is_nothing, "a zero", "a value"))
}
inside <- rbind(
  data.frame(item = "Cholesterol", at = other$hospital,
             state = holds(other$chol, TRUE)),
  data.frame(item = "Vessel count", at = other$hospital,
             state = holds(other$ca, FALSE)))
count <- as.data.frame(table(inside), responseName = "n")
count$state <- factor(count$state, levels = states)
count$at <- factor(places[as.character(count$at)],
                   levels = rev(places))
ggplot(count, aes(n, at, fill = state)) +
  geom_col(width = 0.7,
           position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(n >= 40, n, ""), colour = state),
            position = position_stack(vjust = 0.5,
                                      reverse = TRUE)) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00", "#dadbdb")) +
  scale_colour_manual(values = c("white", "white", "#161c26"),
                      guide = "none", drop = FALSE) +
  facet_wrap(~item, ncol = 1) +
  labs(x = "Patients", y = NULL, fill = NULL) +
  theme(panel.grid.major.y = element_blank())
```

``` r
why <- ifelse(is.na(other$chol), "empty in the source",
              ifelse(other$chol == 0, "zero in the source", ""))
clean <- other
clean$chol[which(other$chol == 0)] <- NA # the value leaves
clean$chol_why <- why                    # the reason stays
table(clean$hospital, why)
```

                 why
                      empty in the source zero in the source
      budapest    271                  23                  0
      longbeach   144                   7                 49
      switzerland   0                   0                123

{{% /lectures/code %}}

## One fact, one place

To see what else a layout can get wrong, we take 60 of the folder's patients and
follow them for six months in **simulated** visits, which never happened.

The sheet has one row a patient and a new column each visit, so the month hides
in the column names. The obvious repair, one row a visit, writes age and sex
three times. Correct the age in one row, and the file says two things at once.

The better repair is two tables. What is true of the person goes in a **patient
table**, what is true of a day in a **visit table**. The patient number stands in
both and ties them together. It is called the **key**.

<figure id="fig-key">
<img src="figures/fig-key-1.svg" alt="Two drawn tables. The patient table has one row each for patient 2, aged 37, male, and patient 7, aged 56, female. The visit table has three rows for each, at months 0, 3 and 6, with cholesterol and chest pain; at month 3 chest pain reads not asked. Rows of one patient share a tint in both tables." loading="lazy">
<figcaption>Figure 3: Two simulated patients in two tables. Follow the patient number, the key, from one table to the other.</figcaption>
</figure>

In <a href="#fig-key" class="quarto-xref">Figure 3</a> the age stands once, and chest pain, not asked at month 3, can say
so. A paper on tidying data gives the reason. Unless each fact is in one place
only, inconsistencies can occur.[^4]

{{% lectures/code %}}

``` r
follow <- read.csv("../../data/followup.csv") # SIMULATED
two <- follow[follow$patient %in% c(2, 7), ]
two[, c("patient", "age", "chol_0", "chol_3", "chol_6")]
```

      patient age chol_0 chol_3 chol_6
    1       2  37    250    241    285
    2       7  56    294    288    250

``` r
patient <- data.frame(patient = two$patient, age_start = two$age,
                      sex = c("female", "male")[two$sex + 1],
                      sessions = two$sessions)
visit <- do.call(rbind, lapply(c(0, 3, 6), function(m) {
  pain <- if (m == 3) NA else two[[paste0("angina_", m)]]
  data.frame(patient = two$patient, month = m,
             chol = two[[paste0("chol_", m)]], pain = pain)
}))
visit <- visit[order(visit$patient, visit$month), ]
sheet <- merge(patient, visit, by = "patient") # one long sheet
sheet$age_start[2] <- 38   # an invented correction, in one row
unique(sheet[sheet$patient == 2, c("patient", "age_start")])
```

      patient age_start
    1       2        37
    2       2        38

``` r
cells <- function(d, top) {
  body <- as.matrix(format(d, trim = TRUE))
  data.frame(
    x = rep(seq_len(ncol(d)), each = nrow(d) + 1),
    y = top - rep(0:nrow(d), ncol(d)),
    text = c(rbind(names(d), body)),
    fill = rep(c("head", paste("p", d$Patient)), ncol(d)))
}
yes <- function(x) ifelse(is.na(x), "not asked",
                          ifelse(x == 1, "yes", "no"))
grid <- rbind(
  cells(data.frame(Patient = patient$patient,
                   Age = patient$age_start, Sex = patient$sex,
                   Sessions = patient$sessions), 10),
  cells(data.frame(Patient = visit$patient, Month = visit$month,
                   Cholesterol = visit$chol,
                   "Chest pain" = yes(visit$pain),
                   check.names = FALSE), 5))
ggplot(grid, aes(x, y)) +
  geom_tile(aes(fill = fill), colour = "white", linewidth = 1) +
  geom_text(aes(label = text,
                fontface = ifelse(fill == "head", 2, 1))) +
  annotate("text", x = 0.5, y = c(11, 6), hjust = 0,
           fontface = "bold",
           label = c("Patient table: one row a person",
                     "Visit table: one row a visit")) +
  scale_fill_manual(values = c(head = "#dadbdb",
    "p 2" = "#cfe6e8", "p 7" = "#f4e3cc"), guide = "none") +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## The patient as a row and as a tree

In a table, the patient who fell ill is one row, with 63, male,
145 and 233 side by side, and the column
headings say what each is. In another shape, every value carries its own name.
Here he is in **JSON** (JavaScript Object Notation).[^5]

    {
      "age_years": 63,
      "sex": "male",
      "blood_pressure": {
        "value": 145,
        "unit": "mm[Hg]"
      },
      "cholesterol": {
        "value": 233,
        "unit": "mg/dL"
      }
    }

Curly brackets hold pairs of name and value that belong together. Blood pressure
has a number and a unit (millimetres of mercury).
The shape is called a **tree**, because it branches and the values sit at the
tips. JSON has no kind for dates, so a date travels as text, year first.

The same tree in **XML** (Extensible Markup Language) puts each value between an
opening and a closing tag.[^6] Our own code writes it.

    <patient>
      <age_years>63</age_years>
      <sex>male</sex>
      <blood_pressure>
        <value>145</value>
        <unit>mm[Hg]</unit>
      </blood_pressure>
      <cholesterol>
        <value>233</value>
        <unit>mg/dL</unit>
      </cholesterol>
    </patient>

A tree keeps one person's things together, lets a part repeat or be left out,
and can be sent on its own. A table is easier to count. Both give our
303 patients an average cholesterol of 246
mg/dL, but the trees must be opened one by one. Systems often send trees and
count in tables.

{{% lectures/deeper %}}
Nothing, inside a tree
<!--slot-->

A tree has several ways to hold nothing, and they are easy to confuse. In JSON a
name can be missing altogether, can carry the word `null`, or can carry an empty
text `""`. XML can likewise drop a tag or leave it empty. None of these says why.
The partners have to agree what each one means, or better, send the reason as a
value with its own name, as we did beside the empty cholesterol places.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
as_tree <- function(row) {
  list(age_years = row$age,
       sex = c("female", "male")[row$sex + 1],
       blood_pressure = list(value = row$trestbps,
                             unit = "mm[Hg]"),
       cholesterol = list(value = row$chol, unit = "mg/dL"))
}
first <- as_tree(heart[1, ])
```

``` r
to_xml <- function(x, name, pad = "") {
  if (!is.list(x)) {
    x <- gsub("&", "&amp;", x, fixed = TRUE) # & and < must be
    x <- gsub("<", "&lt;", x, fixed = TRUE)  # written this way
    return(sprintf("%s<%s>%s</%s>", pad, name, x, name))
  }
  inner <- Map(to_xml, x, names(x), paste0(pad, "  "))
  c(sprintf("%s<%s>", pad, name), unname(unlist(inner)),
    sprintf("%s</%s>", pad, name))
}
```

``` r
trees <- lapply(seq_len(nrow(heart)),
                function(i) as_tree(heart[i, ]))
mean(heart$chol)                                   # the table
```

    [1] 246.264

``` r
mean(sapply(trees, function(t) t$cholesterol$value)) # trees
```

    [1] 246.264

{{% /lectures/code %}}

## Make the file promise

The records officer wants every file checked before it is let in. For that we
write a **schema**, a list of promises that a file must keep. It says which
places exist, what may stand in each, and whether it may be empty.

We write promises for the 617 patients from what we know about our
own folder, where chest pain is a code from 0 to 3. At once
352 patients break that promise.

Nothing is wrong with them. Their files use 1 to 4, with 4 for no chest pain.
Worse, the others passed, although
[the same digits mean different things](/lectures/interoperability/levels/)
there. A schema must come from the code book of the file it checks. We start
again.

The limits are ours. They are there to catch the impossible and say nothing
about what is healthy.

{{% lectures/walkthrough id="2" %}}
Does one patient from Long Beach keep the promises?
<!--slot-->

1.  Chest pain is coded 3, which is on the list. One kept.

2.  Blood pressure is 120. It is filled in and within 50 to 300.
    Two more kept.

3.  Cholesterol is 0. It is filled in, so that promise is kept, but it
    is below 50, so that one is broken.

4.  The vessel count is blank, so that promise is broken.

{{% lectures/result %}}

4 promises kept and 2 broken. The
zero got past "filled in" and was stopped by the range.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
who <- which(other$hospital == "longbeach" & other$chol == 0 &
               !is.na(other$trestbps) & is.na(other$ca))[1]
one <- other[who, ]
one[, c("cp", "trestbps", "chol", "ca")]
```

        cp trestbps chol ca
    423  3      120    0 NA

``` r
check(one)
```

     Chest pain is 1, 2, 3 or 4 Blood pressure is filled in 
                              0                           0 
    Blood pressure is 50 to 300    Cholesterol is filled in 
                              0                           0 
       Cholesterol is 50 to 700   Vessel count is filled in 
                              1                           1 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Run all 617 through the same list.

{{% lectures/table %}}
<div class="table-scroll">

| Promise                     | Patients who break it |
|:----------------------------|----------------------:|
| Chest pain is 1, 2, 3 or 4  |                     0 |
| Blood pressure is filled in |                    59 |
| Blood pressure is 50 to 300 |                     1 |
| Cholesterol is filled in    |                    30 |
| Cholesterol is 50 to 700    |                   172 |
| Vessel count is filled in   |                   607 |

</div>
<!--slot-->
Six promises and the 617 patients of the three other hospitals.
{{% /lectures/table %}}

The last row warns in the other direction. Insisting on a vessel count turns
away almost everybody, although an empty place may be in order. What a schema
insists on depends on what the file is for.

Some mistakes get through every list. Suppose a typist swaps the cholesterol of the
first two patients, 132 and 243 (our invention).

Both values are possible, every count stays the same, and two people now carry
each other's result. Catching that takes the source the number came from, for
instance by
[typing it twice and checking](/lectures/community-epidemiology/fieldwork/).

{{% lectures/takeaway %}}

Six promises run on 617 patients caught blank and impossible places,
among them 172 cholesterol values outside 50 to 700. Two patients with
swapped results passed all six, so a check can say that a value is possible and
never that it is true.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Schemas that a computer can read
<!--slot-->

Our promises are functions written in R, which a partner using another program
cannot run. Schemas meant for exchange are files of their own. For JSON there is
JSON Schema, whose 2020-12 version describes what a document must look
like.[^7] XML separates two things: a document is *well formed* when its
tags are properly written and nested, so that it can be opened, and *valid*
when it also keeps the rules declared for it. A file can be the first without
being the second.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
sum(!other$cp %in% 0:3)  # our own folder's codes
```

    [1] 352

``` r
table(other$cp)
```

      1   2   3   4 
     23 124 118 352 

``` r
between <- function(x, low, high) {
  is.na(x) | (x >= low & x <= high)
}
promises <- list(
  "Chest pain is 1, 2, 3 or 4" = function(d) d$cp %in% 1:4,
  "Blood pressure is filled in" = function(d) !is.na(d$trestbps),
  "Blood pressure is 50 to 300" =
    function(d) between(d$trestbps, 50, 300),
  "Cholesterol is filled in" = function(d) !is.na(d$chol),
  "Cholesterol is 50 to 700" =
    function(d) between(d$chol, 50, 700),
  "Vessel count is filled in" = function(d) !is.na(d$ca)
)
check <- function(d) sapply(promises, function(p) sum(!p(d)))
cbind(broken = check(other))
```

                                broken
    Chest pain is 1, 2, 3 or 4       0
    Blood pressure is filled in     59
    Blood pressure is 50 to 300      1
    Cholesterol is filled in        30
    Cholesterol is 50 to 700       172
    Vessel count is filled in      607

{{% lectures/then %}}
Does one patient from Long Beach keep the promises?
{{% /lectures/then %}}

``` r
slip <- other
rows <- which(other$chol > 0)[1:2]
slip$chol[rows] <- other$chol[rev(rows)]  # an invented slip
slip$chol[rows]
```

    [1] 243 132

``` r
identical(check(slip), check(other))
```

    [1] TRUE

{{% /lectures/code %}}

## The form goes back to its sender

No clinic can stop every misreading, but it can leave a machine fewer choices.
We can ask five things of the hospitals that send us forms, and of our own record
before it leaves.

- Dates as year, month and day.
- One kind of thing in each place, and a unit beside every number.
- A reason, and no made-up number, where a value is missing.
- Each fact once, with a key to find it.
- Written promises, run on every file, and somebody to read what fails.

These requests are too late for the form on the desk. Its date has two readings that
are both possible, 3 April 1950 and 4 March 1950, and a check would let either
through. Only the people who wrote it know which is true. The records officer
finds the name of their hospital at the top of the page and telephones them.

[^1]: Klyne, G., & Newman, C. (2002). *Date and Time on the Internet:
    Timestamps* (RFC 3339). <https://www.rfc-editor.org/rfc/rfc3339>

[^2]: Schadow, G., McDonald, C. J., Suico, J. G., Föhring, U., &
    Tolxdorff, T. (1999). Units of measure in clinical information systems.
    *Journal of the American Medical Informatics Association*, 6(2), 151-162.
    <https://doi.org/10.1136/jamia.1999.0060151>. We read the abstract. The
    specification of the Unified Code for Units of Measure (UCUM),
    <https://ucum.org/ucum>, sends its reader to this article for how its units
    work.

[^3]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. CC BY 4.0. Our 303 patients are its
    Cleveland records, in a widely shared copy with codes of its own.

[^4]: Wickham, H. (2014). Tidy data. *Journal of Statistical Software*,
    59(10). <https://doi.org/10.18637/jss.v059.i10>

[^5]: Bray, T. (Ed.) (2017). *The JavaScript Object Notation (JSON) Data
    Interchange Format* (RFC 8259). <https://www.rfc-editor.org/rfc/rfc8259>

[^6]: Bray, T., Paoli, J., Sperberg-McQueen, C. M., Maler, E., & Yergeau, F.
    (Eds.) (2008). *Extensible Markup Language (XML) 1.0* (Fifth Edition). W3C
    Recommendation. <https://www.w3.org/TR/xml/>

[^7]: Wright, A., Andrews, H., Hutton, B., & Dennis, G. (2022). *JSON
    Schema: A Media Type for Describing JSON Documents* (draft 2020-12).
    <https://json-schema.org/draft/2020-12/json-schema-core>
