---
title: Typed Again Every Monday
description: >-
  A nurse counts patients by hand and types the total into one computer while
  another already lists them. A machine can do the counting, once somebody has
  written down exactly what is counted. The result then has to find its way back
  to the people who typed it.
date: 2023-09-09T00:00:00.000Z
weight: 180
tags:
  - indicators
  - r
  - interoperability
params:
  kind: lecture
---


It is Monday 10 April 2023, and a nurse at a health centre is counting. On the
tally sheet is one stroke for each patient who came last week with watery
diarrhoea: seven. The nurse walks to a computer and types a 7. The computer in
the next room already holds a line for each of those patients, typed when they
came.

[Four Hospitals, One
Question](/lectures/interoperability/common-model/) answered a research question
once. A number like this is wanted every week, for years. So why count by hand
what the computer already knows?

We have been lent to the district health office. The district, its
8 health centres and all its patients are invented. Every
record and count on this page is **simulated**: produced by a computer, and no
evidence about any real place. We have 2022 to 2024: the number that each centre
was to send every week, and a list with one line per patient.

The health officer, who answers for the health of everybody there, asks an easy
question. "How much watery diarrhoea did we have in those three years?" We add
up every weekly number that arrived:
5,011. The records officer counts the lines
on the patient list: 5,387. Before we choose one, we have to say
what we meant.

{{% lectures/code %}}

``` r
cases <- read.csv("../../data/cases.csv")       # simulated
reports <- read.csv("../../data/reports.csv")   # simulated
villages <- read.csv("../../data/villages.csv") # simulated
for (d in c("onset", "visit", "reported")) {
  cases[[d]] <- as.Date(cases[[d]])
}
reports$monday <- as.Date(reports$monday)
people <- as.vector(tapply(villages$people, villages$centre, sum))
```

``` r
sum(reports$cases, na.rm = TRUE) # weekly numbers that were sent
```

    [1] 5011

``` r
nrow(cases)                      # lines on the patient list
```

    [1] 5387

{{% /lectures/code %}}

## A count is a sentence with six gaps

Ask somebody to buy milk and you may get anything. How much, which kind, by
when? "Cases of diarrhoea" is an order of the same sort. If nobody writes down
how to fill the gaps, each person fills them their own way.

A count or a share whose gaps are filled in writing is called an **indicator**.
The writing lets two people get the same number from the same records. Ours has
six gaps.

{{% lectures/table %}}
<div class="table-scroll">

| Gap               | Our sentence                   |
|:------------------|:-------------------------------|
| Who               | patients of any age            |
| What              | with watery diarrhoea          |
| When              | who came from Monday to Sunday |
| Where             | to one health centre           |
| From which record | the patient list               |
| Out of how many   | nothing yet: a plain count     |

</div>
<!--slot-->
The rule behind one weekly number in the simulated district.
{{% /lectures/table %}}

The "what" needs a rule of its own, a **case definition**, which says who counts
as ill. Ours is three or more watery stools in 24 hours, as in [Count, Then
Divide](/lectures/community-epidemiology/frequency/), and every line of our invented list
already meets it. A real record system can pick out such lines only if the
illness was written in a way that a machine can find.

A filled sentence can be written as a **function**, a few lines of code that
take a centre and a week and give back the number. Anybody can run it.

Here are the patients behind the nurse's seven strokes, at centre 2.

{{% lectures/table %}}
<div class="table-scroll">

| Fell ill |  Came | On district list | Age |
|---------:|------:|-----------------:|----:|
|    3 Apr | 3 Apr |            4 Apr |  40 |
|    1 Apr | 3 Apr |           10 Apr |   3 |
|    1 Apr | 4 Apr |            9 Apr |  15 |
|    5 Apr | 5 Apr |            8 Apr |  39 |
|    5 Apr | 5 Apr |           11 Apr |   5 |
|    6 Apr | 7 Apr |           17 Apr |  13 |
|    6 Apr | 8 Apr |            9 Apr |   1 |

</div>
<!--slot-->
Seven simulated patients of one week in 2023, each with three dates.
{{% /lectures/table %}}
{{% lectures/walkthrough id="1" %}}
What number should centre 2 send for the week of 3 April?
<!--slot-->

1.  From the patient list, keep the lines of centre 2, three years of them.

    859 lines

2.  Keep the patients who came from Monday 3 to Sunday 9 April.

    7 patients

3.  Set that beside the report that the centre sent.

    7 patients

{{% lectures/result %}}

The list and the tally sheet agree: 7 patients.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
sum(cases$centre == 2)
```

    [1] 859

``` r
count_cases(cases, centre = 2, week = that_week)
```

    [1] 7

``` r
sent <- subset(reports, centre == 2 & monday == that_week)$cases
sent
```

    [1] 7

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Now change one gap. The same list says that
10 patients of centre 2 *fell
ill* in that week, some of whom came only later. It says that
8 lines from the centre
reached the district in that week. And
2 of the seven visitors were
under five. Each number is right for its own sentence.

{{% lectures/code %}}

``` r
# the Monday that begins the week of a date
monday_of <- function(d) d - (as.integer(d) + 3) %% 7

# a count is a sentence: its gaps are the arguments
count_cases <- function(list, centre = 1:8, week = NULL,
                        day = "visit", ages = c(0, Inf)) {
  keep <- list$centre %in% centre &        # where
    list$age >= ages[1] &                  # who
    list$age <= ages[2]
  if (!is.null(week)) {                    # when
    keep <- keep & monday_of(list[[day]]) %in% week
  }
  sum(keep)                                # how many
}
```

``` r
that_week <- as.Date("2023-04-03")
seven <- subset(cases,
  centre == 2 & monday_of(visit) == that_week,
  select = c(onset, visit, reported, age))
seven
```

              onset      visit   reported age
    2424 2023-04-03 2023-04-03 2023-04-04  40
    2425 2023-04-01 2023-04-03 2023-04-10   3
    2435 2023-04-01 2023-04-04 2023-04-09  15
    2444 2023-04-05 2023-04-05 2023-04-08  39
    2445 2023-04-05 2023-04-05 2023-04-11   5
    2464 2023-04-06 2023-04-07 2023-04-17  13
    2471 2023-04-06 2023-04-08 2023-04-09   1

{{% lectures/then %}}
What number should centre 2 send for the week of 3 April?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Some Mondays nothing came

Back to the two totals. The list holds
376 patients more than the
reports. Perhaps some reports were never sent, perhaps some carried a wrong
number. A machine can check both, for every centre and week, without getting
bored.

{{% lectures/walkthrough id="2" %}}
Where do the missing patients come from?
<!--slot-->

1.  Count the lines on the patient list.

    5,387

2.  Add up the reports that arrived, 1,156 of the
    1,248 that were due.

    5,011

3.  Take the second from the first.

    5,387 − 5,011 =
    376

4.  Look inside. Count the listed patients behind the 92 missing
    reports, then the reports whose number differs from the list.

    376 patients,
    0 wrong numbers

{{% lectures/result %}}

Every one of the missing patients came in a week whose report was never sent.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
reports$listed <- sapply(seq_len(nrow(reports)), function(i) {
  count_cases(cases, reports$centre[i], reports$monday[i])
})
silent <- reports$sent == 0
c(never_sent = sum(silent),
  patients_then = sum(reports$listed[silent]),
  wrong_numbers = sum(reports$cases != reports$listed, na.rm = TRUE))
```

       never_sent patients_then wrong_numbers 
               92           376             0 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A blank is no zero, as [The Monday
Report](/lectures/community-epidemiology/surveillance/) shows. Centre 7 is the quiet one,
with 42 of the unsent reports.

{{% lectures/keynumber %}}
376
<!--slot-->

simulated patients are on the list and in no weekly report. All belong to
92 reports that were never sent.

{{% /lectures/keynumber %}}

So the officer gets 5,387, with its sentence: patients who came
to a health centre and are on the list. It is not all the diarrhoea there was.
Nor does this show that hand counts are exact, since our simulation never typed
71 for 17. And the list could fill the silence only because the patients' lines
arrived when the totals did not.

{{% lectures/deeper %}}
How the silence was made
<!--slot-->

The script that builds this district first decides how many patients each centre
sees in each week. It writes one line of the list for each of them. Only then
does it decide, by chance, whether the weekly report is sent, less often for
centre 7, though never missing from the two outbreaks it planted. So the
agreement in every sent week is built in, and tells us nothing
about how well people count.

The check itself would work on real records, with one assumption: that the list
is the more complete of the two. If visits are missing from the list as well,
the two can agree and both be short. And real silence need not be chance. A
centre may fall silent just when it is busiest.

{{% /lectures/deeper %}}

## One outbreak, three curves

Each patient has three dates: the day they **fell ill**, the day of the
**visit**, and the day their line **reached the district's list**. Weeks run
from Monday. 26
in 100 patients fell ill in an earlier week than they came, and
51 in 100
reached the district in a later one. The simulation planted an outbreak at
centre 5, five weeks long, from the week of 20 February 2023.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Three bar charts of ten weeks, one above the other. By the week of the visit the counts jump from 0 to 13 at the week of 20 February and peak at 28. By the week of falling ill they look much the same. By the week the line reached the district the rise comes later, from 4 in the week of 20 February, and stays high longer." loading="lazy">
<figcaption>Figure 1: The same simulated patients of centre 5, counted by three different dates. The shaded weeks hold the planted outbreak.</figcaption>
</figure>

Look at the third week in <a href="#fig-curves" class="quarto-xref">Figure 1</a>. That week 13 patients
came to the centre, and only 4 lines from it reached the
district. By the
week of 13 March the order has turned: 15
patients came, down from 28 the week before, while
22 lines arrived. An office watching arrivals
would think the outbreak was still near its height.

No curve is wrong. The day of falling ill helps to find when people caught
something. The day of the visit says how busy the centre was, and our weekly
reports count it. The day of arrival says what the office could know, and its
newest weeks are [never complete](/lectures/community-epidemiology/surveillance/). The
sentence has to name one, and a graph has to keep to it.

{{% lectures/deeper %}}
What is a week?
<!--slot-->

The international standard for writing dates, ISO 8601, starts a week on Monday
and gives week 1 of a year to the week that holds its first Thursday. So Monday
30 December 2024 already belongs to week 1 of 2025. Other calendars begin on
Saturday or Sunday, and DHIS2, which we meet below, offers weekly periods with
several first days. It gives a week that straddles two months to the month that
holds four or more of its days.

The function in this chapter names a week by its Monday, which avoids week
numbers. A count by the day of falling ill also reaches back further than a
count by visit: the earliest of our patients fell ill on
23 December 2021, before the first report.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
weeks <- as.Date("2023-02-06") + 7 * 0:9
by <- c(onset = "Week they fell ill", visit = "Week they came",
        reported = "Week their line reached the district")
curves <- do.call(rbind, lapply(names(by), function(d) {
  patients <- sapply(seq_along(weeks), function(i) {
    count_cases(cases, centre = 5, week = weeks[i], day = d)
  })
  data.frame(week = weeks, which = d, patients)
}))
curve <- split(curves$patients, curves$which)
peak <- as.Date("2023-03-06") # most visits
after <- peak + 7             # one week later
do.call(rbind, curve)
```

             [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8] [,9] [,10]
    onset       4    3   14   23   27   13   10    5    8     8
    reported    7    2    4   18   24   22   14    9    6     8
    visit       7    0   13   22   28   15    8    8    6     9

``` r
library(ggplot2)
curves$panel <- factor(by[curves$which], levels = by)
ggplot(curves, aes(week, patients)) +
  annotate("rect", xmin = as.Date("2023-02-20") - 3.5,
           xmax = as.Date("2023-03-20") + 3.5,
           ymin = 0, ymax = Inf, fill = "grey88") +
  geom_col(fill = "#0f7981", width = 5.5) +
  geom_text(aes(label = patients), vjust = -0.3) +
  facet_wrap(~panel, ncol = 1) +
  scale_x_date(breaks = weeks[c(1, 3, 5, 7, 9)],
               date_labels = "%d %b") +
  scale_y_continuous(limits = c(0, 36), breaks = NULL) +
  labs(x = "Week beginning", y = NULL) +
  theme(panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Five, or not yet six

"And how many were children under five?" the health officer asks. The tally
sheet cannot say, since a stroke has no age. The patient list can.

Suppose one centre reads its instructions as "under 5" and another as "5 and
under". With age in completed years, the first means 0 to 4, and the second
takes in everybody up to the sixth birthday.

Across the district and all three years, the first rule finds
2,391 patients and the second 2,463. The 72 extra
children, all five years old, change 69 of the weekly numbers. Neither
rule is silly. Adding a centre that uses one to a centre that uses the other is.
So write "0 to 4 completed years" into the name of the number, and keep each age
on the list. Ages can be grouped again. A group cannot be taken apart.

{{% lectures/code %}}

``` r
under_five <- count_cases(cases, ages = c(0, 4))
five_and_under <- count_cases(cases, ages = c(0, 5))
c(under_five, five_and_under, five_and_under - under_five)
```

    [1] 2391 2463   72

``` r
fives <- subset(cases, age == 5)
cells <- nrow(unique(data.frame(fives$centre,
                                monday_of(fives$visit))))
cells # weekly numbers that the choice changes
```

    [1] 69

{{% /lectures/code %}}

## Sixty cases, how many people?

The last gap asks what we divide by. Suppose two centres each report 60 cases.
Centre 4 serves 3,230 people and centre 2 serves
4,523, so that is 18.6 cases for every
1,000 people at the first and 13.3 at the second. The
rule for an indicator has to say which people go underneath, and where their
number comes from.

{{% lectures/deeper %}}
An under-five rate with the wrong children underneath
<!--slot-->

For the under-fives we have a count and no honest rate. The village file of this
district counts adults, and people of all ages together. The one file that lists
children holds those of 1 to 4 years.

Dividing by these 1,304 children would put
476 visits by babies above the line and no baby below
it. Whoever is counted on top must be among those counted underneath.

{{% lectures/code %}}

``` r
children <- read.csv("../../data/children.csv") # simulated
nrow(children)
```

    [1] 1304

``` r
sum(cases$age == 0) # patients younger than 1
```

    [1] 476

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Send the number with its address

The district office needs a number that lands in the right place. A bare 7 is a
letter without an envelope.

Numbers already added up from people are **aggregate data**. **DHIS2** (District
Health Information Software 2) is free software that, among other things,
collects such numbers, and several countries use it for national reporting. It
files each number under
at least three labels: a **data element** (what was counted), an **organisation
unit** (where) and a **period** (when).[^1] This is how its version 2.40, of
May 2023, would take our seven, with short codes that we made up.

    {
      "dataElement": "DIARRHOEA",
      "orgUnit": "CENTRE_2",
      "period": "2023W14",
      "value": "7"
    }

The period reads as week 14 of 2023. A number can also be split, by age for
example, and DHIS2's documentation advises groups that do not overlap. "Under 5"
beside "5 and under" would fail at once.

Should a centre send counts, then, or the list? Each has its friends. Counts
are small and carry no names, but cannot be counted again under a new
definition. A list can answer next year's question, and each of its lines is a
person, who may be recognised from village, age and sex even [without a
name](/lectures/interoperability/privacy/).

{{% lectures/code %}}

``` r
value <- list(
  dataElement = "DIARRHOEA",
  orgUnit = "CENTRE_2",
  period = sub("W0", "W", format(that_week, "%GW%V")),
  value = as.character(count_cases(cases, 2, that_week)))
```

{{% /lectures/code %}}

## Typed once, used often

Once a visit is typed, the weekly count, the under-fives and the count by
village can all be had from it, as a by-product of looking after the patient.

<figure id="fig-once">
<img src="figures/fig-once-1.svg" alt="Four boxes one below the other, joined by arrows downwards: the visit typed once, a line on the patient list, counts made by written rules, and the district office. A second arrow leads from the district office back up to the top box, labelled results come back." loading="lazy">
<figcaption>Figure 2: A drawn scheme: one visit is typed once, counted by written rules, and the result comes back.</figcaption>
</figure>

The chain in <a href="#fig-once" class="quarto-xref">Figure 2</a> still has blind spots. It knows nothing of people who
[never came](/lectures/community-epidemiology/population/), or of the patient seen on paper
on a day without power and never typed in. And its rule may miss what a person
would find. At one health centre in the United States, the computer said that 27
in 100 of the patients due a vaccine against pneumonia had had it. People
reading the records found 48 in 100.[^2] So let the machine count, and check
it now and then by reading a handful of records.

{{% lectures/code %}}

``` r
boxes <- data.frame(
  y = c(4, 3, 2, 1),
  text = c("The visit, typed once", "A line on the patient list",
           "Counts by written rules", "The district office"))
ggplot(boxes) +
  geom_rect(aes(xmin = 0, xmax = 7, ymin = y - 0.27,
                ymax = y + 0.27), fill = "grey92",
            colour = "#0f7981") +
  geom_text(aes(x = 3.5, y = y, label = text)) +
  annotate("segment", x = 3.5, xend = 3.5, y = c(3.73, 2.73, 1.73),
           yend = c(3.27, 2.27, 1.27),
           arrow = arrow(length = unit(2.5, "mm"))) +
  annotate("path", x = c(7, 8, 8, 7.05), y = c(1, 1, 4, 4),
           colour = "#8a4b00", linetype = "dashed",
           arrow = arrow(length = unit(2.5, "mm"))) +
  annotate("text", x = 8.6, y = 2.5, label = "results come back",
           angle = 90, colour = "#8a4b00") +
  xlim(0, 9) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## A number that people are judged by

A count that somebody is judged by can change what gets done and what gets
written. English emergency departments were once given a limit of four hours
from a patient's arrival to leaving. A study of 83 of them found that about one
in eight of the patients who were then admitted left in the last 20 minutes
before the limit.[^3] Times alone cannot tell a patient moved in a hurry
from a clock read kindly. Ask of any indicator what somebody gains by making it
look good.

And the nurse? So far the 7 goes up and is never seen again. Send each centre
its own curve and its missing weeks, and the people who type can spot a wrong
number and have a reason to care. That is easier said than done. Authors who had worked on DHIS2 in the Indian state of Odisha, where it
had run since 2008, reported that it had lasted, and that use of the data was
still weak beside the work on their quality.[^4] A review of countries of
the eastern Mediterranean found limited evidence that health data guided
action.[^5]

{{% lectures/takeaway %}}

Write the rule down once, count from the record of care, and send the result
back to those who made the record.

{{% /lectures/takeaway %}}

On Monday, take one number that your workplace sends. Ask for its sentence, gap
by gap. Ask whether it could be counted from what is already typed, whether a
report that never came shows as missing or as zero, and who sees the result
again.

So why count by hand what the computer already knows? Arithmetic is no reason.
Somebody has to write the sentence down, and the two computers have to be
allowed to talk.

The numbers are out. A year later somebody asks which file they came from: [A
File Nobody Can Find](/lectures/interoperability/metadata/).

[^1]: DHIS2 (2023). *About data dimensions*, DHIS core version 2.40
    documentation.
    <https://docs.dhis2.org/en/use/user-guides/dhis-core-version-240/understanding-the-data-model/about-data-dimensions.html>.
    The names in our example follow the data value sets of its
    [Web API](https://docs.dhis2.org/en/develop/using-the-api/dhis-core-version-240/data.html),
    which by default expects the system's own identifiers.

[^2]: Kern LM, Malhotra S, Barrón Y, Quaresimo J, Dhopeshwarkar R, Pichardo
    M, Edwards AM, Kaushal R (2013). Accuracy of electronically reported
    "meaningful use" clinical quality measures: a cross-sectional study. *Annals
    of Internal Medicine*, 158(2), 77-83.
    <https://doi.org/10.7326/0003-4819-158-2-201301150-00001>

[^3]: Locker TE, Mason SM (2005). Analysis of the distribution of time that
    patients spend in emergency departments. *BMJ*, 330(7501), 1188-1189.
    <https://doi.org/10.1136/bmj.38440.588449.AE>

[^4]: Sahay J, Sahay S, Mukherjee A (2020). Sustainability qualifiers of
    health management information systems implementation: case study of DHIS2 in
    India. *IFIP Advances in Information and Communication Technology*, 194-206.
    <https://doi.org/10.1007/978-3-030-64697-4_15>

[^5]: Sahay S, Rashidian A, Doctor HV (2019). Challenges and opportunities
    of using DHIS2 to strengthen health information systems in the Eastern
    Mediterranean Region: a regional approach. *The Electronic Journal of
    Information Systems in Developing Countries*, 86(1), e12108.
    <https://doi.org/10.1002/isd2.12108>
