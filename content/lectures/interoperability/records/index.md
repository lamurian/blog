---
title: One Patient, Five Folders
description: >-
  A doctor in another town asks for the rest of a patient's story, and our
  folder turns out to hold one visit. We count how many places know somebody,
  watch their copies disagree, and sort out what the different kinds of health
  record are for.
date: 2023-01-28T00:00:00.000Z
weight: 20
tags:
  - health-records
  - interoperability
  - r
params:
  kind: lecture
---


We spent a whole telephone call on what one number needs before anybody else can
use it ([the last chapter](/lectures/interoperability/information/)).

"Good," says the voice on the telephone. "Now send me the rest of his story.
What does he take? What has happened since you saw him?"

"We have his folder," says the doctor, and opens it with some pride.

## Our folder holds one visit

Our heart patients live in one table: 303 lines, one for each, with
14 things written on each.[^1] His is the first line, a man of
63, and it records one visit: age, sex, the kind of chest pain,
blood pressure, cholesterol and some heart tests.

It has no list of medicines, no earlier visit, no later one, not even a date. As
a story, it is one page torn from the middle.

Then a new colleague comes up from the basement. The records officer takes a
sheet of paper and draws five folders.

<figure id="fig-five">
<img src="figures/fig-five-1.svg" alt="A drawing of five folders stacked one under another. Clinic: tests of the heart. Health centre: ordinary visits and vaccines. Laboratory: results of blood tests. Pharmacy, drawn with a dashed line: medicines handed over. His own telephone, also dashed: steps, pulse, photos of papers." loading="lazy">
<figcaption>Figure 1: Five places that may each hold a piece of one person’s record. A drawing of what such places keep, not a look into his. Only the three with solid lines appear in our simulated files below.</figcaption>
</figure>

Each place in <a href="#fig-five" class="quarto-xref">Figure 1</a> writes down what it needs for its own work, and keeps it.
A pharmacy knows what was carried home, though not what was swallowed. A
telephone may hold a photograph of a prescription, slightly crooked.

So "his record is in our folder" is wrong. It is in pieces. But a drawing is
cheap. Do people really spread like this?

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
nrow(heart)
```

    [1] 303

``` r
names(heart)
```

     [1] "age"      "sex"      "cp"       "trestbps" "chol"     "fbs"     
     [7] "restecg"  "thalach"  "exang"    "oldpeak"  "slope"    "ca"      
    [13] "thal"     "target"  

``` r
library(ggplot2)
five <- data.frame(
  place = c("Clinic", "Health centre", "Laboratory", "Pharmacy",
            "His own telephone"),
  holds = c("tests of his heart", "ordinary visits, vaccines",
            "results of blood tests", "medicines handed over",
            "steps, pulse, photos of papers"),
  base = 4:0,
  data = c("yes", "yes", "yes", "no", "no"))
# A folder is a rectangle with a tab at the top left.
folder <- do.call(rbind, lapply(seq_len(nrow(five)), function(i) {
  data.frame(x = c(0, 10, 10, 3.6, 3.3, 0),
             y = five$base[i] + c(0, 0, 0.76, 0.76, 0.9, 0.9),
             place = five$place[i], data = five$data[i])
}))
ggplot(five) +
  geom_polygon(data = folder,
               aes(x, y, group = place, linetype = data, fill = data),
               colour = "#161c26", linewidth = 0.5) +
  geom_text(aes(0.3, base + 0.58, label = place), hjust = 0,
            fontface = "bold") +
  geom_text(aes(0.3, base + 0.22, label = holds), hjust = 0) +
  scale_linetype_manual(values = c(yes = "solid", no = "dashed")) +
  scale_fill_manual(values = c(yes = "#d5e8ea", no = "#ffffff00")) +
  guides(linetype = "none", fill = "none") +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Nobody knows everybody

We cannot open his five folders. To see the pattern, we borrow three lists from a
district that does not exist. The data are **simulated**, with names put together
by lot. Each list, or **register**, is what one place keeps about the people it
has seen: the clinic, the health centre and the laboratory. We made none for the
pharmacy or for anybody's telephone.

The clinic has 337 records, the health centre
447, the laboratory 322. Adding them up does
not count people.

{{% lectures/walkthrough id="1" %}}
How many places know each person?
<!--slot-->

1.  Add up the records in the three registers.

    337 + 447 + 322 =
    1,106 records

2.  Count each person once. The simulation tells us who is who.

    573 people

3.  Sort the people by the number of registers that hold them.

    173 in one, 267 in two, 133 in all three

4.  Check that no record was lost.

    173 + 2 × 267 + 3 × 133 = 1,106

{{% lectures/result %}}

The 1,106 records belong to 573 people.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Step two cheats. The simulation gives every record a **true person number**,
which says that two lines are the same human being. Real registers have no such
column. Finding out who is who has a chapter of its own,
[Is This the Same Person?](/lectures/interoperability/identity/) Here we take the
answer for free.

<figure id="fig-places">
<img src="figures/fig-places-1.svg" alt="A chart with one row for each combination of clinic, health centre and laboratory. In all three: 133 people. In two: 121 in clinic and centre, 106 in centre and laboratory, 40 in clinic and laboratory. In one only: 87 in the centre, 43 in the clinic, 43 in the laboratory." loading="lazy">
<figcaption>Figure 2: Simulated registers of 573 people. A filled dot means the person is in that list, a ring that they are not. Grouped by the number of places: three, two, one.</figcaption>
</figure>

<a href="#fig-places" class="quarto-xref">Figure 2</a> shows who is where. The health centre has the longest list, and it
has still never heard of 126 of these people.

{{% lectures/keynumber %}}
23%
<!--slot-->

of the 573 simulated people are in all three registers. For each of the
others, at least one of the three places has nothing at all.

{{% /lectures/keynumber %}}

Those people in all three have a catch of their own. Being in three lists does
not mean that any one place can see what the other two wrote.

{{% lectures/takeaway %}}

No place knows everybody, and no place holds everything.

{{% /lectures/takeaway %}}

The lists also cannot show who never came. The simulation started with
600 adults, and
27 of them are in none of the three. A real
district would have to count its people some other way to know that. And the
people who are in all three: do the three at least agree?

{{% lectures/code %}}

``` r
registers <- read.csv("../files/registers.csv",
                      colClasses = c(number = "character"))
table(registers$register)
```

        centre     clinic laboratory 
           447        337        322 

``` r
nrow(registers)
```

    [1] 1106

``` r
length(unique(registers$person))
```

    [1] 573

``` r
seen <- table(registers$person, registers$register) > 0
places <- rowSums(seen)
table(places)
```

    places
      1   2   3 
    173 267 133 

``` r
lists <- c("clinic", "centre", "laboratory")
combo <- aggregate(list(people = rep(1, nrow(seen))),
                   as.data.frame.matrix(seen)[lists], sum)
combo <- combo[order(rowSums(combo[lists]), combo$people), ]
combo$row <- seq_len(nrow(combo))
dots <- data.frame(
  row = rep(combo$row, 3),
  x = rep(c(-125, -80, -35), each = nrow(combo)),
  known = ifelse(unlist(combo[lists]), "yes", "no"))
ggplot(combo) +
  geom_hline(yintercept = c(3.5, 6.5), colour = "#9aa0a6") +
  geom_point(data = dots, aes(x, row, shape = known), size = 4.5) +
  geom_rect(aes(xmin = 0, xmax = people, ymin = row - 0.33,
                ymax = row + 0.33), fill = "#0f7981") +
  geom_text(aes(people + 4, row, label = people), hjust = 0) +
  annotate("text", x = c(-125, -80, -35), y = 8.1,
           label = c("Clinic", "Centre", "Lab"), fontface = "bold") +
  annotate("text", x = 0, y = 8.1, label = "People", hjust = 0,
           fontface = "bold") +
  scale_shape_manual(values = c(yes = 19, no = 1), guide = "none") +
  scale_x_continuous(limits = c(-145, 165)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
# The invented district, drawn again as the simulation drew it.
district <- read.csv("../../data/district.csv")
RNGversion("4.3.0")
set.seed(2301)
drawn <- district$person[sort(sample(nrow(district), 600))]
sum(!drawn %in% registers$person)
```

    [1] 27

{{% /lectures/code %}}

## Three folders, three versions

We cannot see our patient's copies, so we take somebody else: a woman in the
simulated lists. She is the only person in all three places whose village and
birth date both disagree. Here is what each place wrote.

{{% lectures/table %}}
<div class="table-scroll">

| Place         | Name      | Born          | Village |
|:--------------|:----------|:--------------|:--------|
| Clinic        | Nur Utami | 28 March 1989 | 18      |
| Health centre | Nur Utami | 28 March 1990 | 18      |
| Laboratory    | Nur Utami | 28 March 1989 | 78      |

</div>
<!--slot-->
A simulated woman, not our patient, as three places wrote her down. Villages here have numbers.
{{% /lectures/table %}}

A birth date cannot change, so at least one of those years is wrong. A village
can. She may have moved and told only the place she visited next. Then two lists
are old, and the odd one out is the newest. It may also be a slip at a desk.
Counting votes will not tell, and nothing here says when each village was
written.

Of the 400 people in two or three places,
31 have villages that differ and
64 have birth dates that differ.

A fact written down twice goes out of date in a particular way. **Copies grow
old.** Each stays as it was typed while the world moves on. To see how fast,
suppose that everybody moved house once and told just one of their places.

{{% lectures/walkthrough id="2" %}}
Everybody moves once and tells one place. How many records are out of date?
<!--slot-->

1.  A person known to one place tells it, and nothing is left behind.

    173 people × 0 = 0

2.  A person known to two places leaves one old copy.

    267 people × 1 = 267

3.  A person known to three leaves two.

    133 people × 2 = 266

4.  Add the old copies.

    0 + 267 + 266 = 533

{{% lectures/result %}}

533 of the 1,106 records would still give the
old village.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

In that story every clerk typed correctly. The fault is that a fact lives in
several places and a change arrives at one.

{{% lectures/code %}}

``` r
wrote <- aggregate(cbind(village, born) ~ person, data = registers,
                   FUN = function(x) length(unique(x)))
several <- wrote[wrote$person %in% names(places)[places > 1], ]
sum(several$village > 1)
```

    [1] 31

``` r
sum(several$born > 1)
```

    [1] 64

``` r
# In all three places, with village and birth date both disagreeing
all3 <- wrote[wrote$person %in% names(places)[places == 3], ]
who <- all3$person[all3$village > 1 & all3$born > 1]
hers <- registers[registers$person == who, ]
hers[, c("register", "name", "born", "village")]
```

          register      name       born village
    208     clinic Nur Utami 1989-03-28      18
    495     centre Nur Utami 1990-03-28      18
    967 laboratory Nur Utami 1989-03-28      78

``` r
sum(places)          # records
```

    [1] 1106

``` r
sum(places - 1)      # copies that nobody told
```

    [1] 533

{{% /lectures/code %}}

## Decide who may change what

A family with one paper calendar has few quarrels about dates. With a calendar in
every pocket, somebody has to say which one counts. For records, that is the
**source of truth**: the place whose version wins, and where a correction is made
first.

One source for everything would mean one office that knows where the patient
lives, the latest cholesterol and this morning's tablets. The better practice is to decide
**fact by fact**, and write down who may change it and who must be told. Here is
one possible answer.

{{% lectures/table %}}
<div class="table-scroll">

| Fact | Who may change it | Who is told |
|------------------------|------------------------|------------------------|
| Village | the desk the patient tells | every place with a copy |
| Birth date | registration, on seeing a document | every place with a copy |
| A laboratory result | the laboratory that measured it | whoever ordered the test |
| Medicine handed over | the pharmacy | the one who prescribed it |
| Medicine taken at home | the patient, with a doctor | the next to prescribe |

</div>
<!--slot-->
One proposal, not a standard. A clinic may decide otherwise, but it should decide.
{{% /lectures/table %}}

The last two rows are two facts. A box handed over is not a tablet swallowed.

{{% lectures/takeaway %}}

For each fact, decide where it is changed and who is told.

{{% /lectures/takeaway %}}

You can start on Monday with one fact, say the village. Ask three colleagues
where they would correct it and who would then find out. Three different answers
are worth writing down. And "Is this still your village?" costs a few seconds at
the desk.

Keeping copies in step is harder when the places hold different kinds of record.

## Five kinds of record

A diary, a class register and a shop receipt may all mention you on the same day.
They differ in who writes, for whom, and what they leave out. So do health
records.

{{% lectures/table %}}
<div class="table-scroll">

| Record          | Written by        | Mainly for    | Leaves out          |
|-----------------|-------------------|---------------|---------------------|
| Medical record  | one practice      | care there    | care elsewhere      |
| Health record   | all who give care | care anywhere | places not joined   |
| Personal record | the patient       | the patient   | what was not added  |
| Registry        | staff or patients | one question  | other questions     |
| Claims          | whoever bills     | payment       | what was not billed |

</div>
<!--slot-->
Five common kinds, each in the simplest form.
{{% /lectures/table %}}

An **electronic medical record** (EMR) is, roughly, one practice's paper chart
moved into a computer. An **electronic health record** (EHR) is built to be
shared, so that it can hold what everybody caring for the patient wrote. That is
how the United States office for health information technology drew the line in
2011.[^2] Others do not: many use the two names for one thing. When somebody
says they have an EHR, ask what arrives in it from outside.

A **personal health record** (PHR) is managed by the person it is about. It may
hold what that person types in, what a device measures, or a view into the
clinic's record.[^3]

A **registry** collects the same items about everybody with a particular disease,
condition or exposure, for a stated purpose.[^4] It knows its question well and
little else. (Our "registers" are humbler: plain lists of who has been seen.)

**Claims** are what a provider sends to an insurer or a public fund to be paid.
They can follow visits, procedures and costs across many places, but carry less
of the clinical story: a second diagnosis may simply not be coded.

{{% lectures/deeper %}}
Why two of these names are used as one
<!--slot-->

That office explains that the medical record came first and served mostly
diagnosis and treatment, while "health" covers a wider territory. It quotes a
National Alliance for Health Information Technology wording, that data in a
health record "can be created, managed, and consulted by authorized clinicians
and staff across more than one healthcare organization".

A symposium of the American College of Medical Informatics, reported in 2006,
used the names differently. It set the personal record against the clinician's
record, and called the latter "a paper chart or EHR, also known as an electronic
medical record". Both usages are in print. A contract or a policy should
therefore say what the system must do, and not trust the name.

{{% /lectures/deeper %}}

A registry and a bill may describe one heart attack differently, without either
lying.

{{% lectures/deeper %}}
What a registry is, in full
<!--slot-->

The guide of the United States Agency for Healthcare Research and Quality defines
a patient registry as "an organized system that uses observational study methods
to collect uniform data (clinical and other) to evaluate specified outcomes for
a population defined by a particular disease, condition, or exposure, and that
serves one or more stated scientific, clinical, or policy purposes".
"Observational" means that the registry watches what happens and does not decide
who gets which treatment. The same guide counts insurance claims among the
sources that a registry may borrow from, with the warning to learn how and why
they were collected.

{{% /lectures/deeper %}}

## Written for one reader, read by four

A record is a by-product of work. Somebody was treating, billing or counting, and
wrote what that job needed.

Take one line from a visit: the date, "chest pain", a blood pressure. The doctor
reads a person who may or may not be safe to send home. The payer reads a visit
that may or may not be paid for. The health officer reads one more case in a
district and a week. The researcher reads one row among thousands, and wonders
how the pressure was measured.

Using data to care for the person, by those who collected it while doing so, is
**primary use**. Everything else is **secondary use**: research, quality checks,
public health, business. A panel of the American Medical Informatics Association
put payment there too.[^5] A record that is good enough for its first reader
may be useless to the fourth
([Good Enough for What?](/lectures/interoperability/quality/)). Who may read it
at all is another question ([Who Looked?](/lectures/interoperability/access/)).

The records officer would also like a word for paper. It never needs charging. It
opens in a power cut. It shows who wrote in a hurry. A doubt fits in the margin,
with an arrow. What paper cannot do is be in two places at once.

{{% lectures/deeper %}}
Paper that stayed
<!--slot-->

A study at a large hospital of the United States Department of Veterans Affairs,
which already had a full electronic record, asked twenty people why staff still
used paper. It found eleven kinds of reason, among them efficiency, memory, habits
of hand and eye, awareness and trust. Some paper was a useful tool. Some went
around the system, left gaps in the record and opened possible paths to
error.[^6] A scrap of paper on a screen is worth reading: it usually says
what the screen is bad at.

{{% /lectures/deeper %}}

## We send ours

Where does his record live? Wherever somebody wrote something down about him: in
pieces, with copies that age, and with no place that knows it has them all.

So be careful on the telephone. "There is no allergy in our folder" does not mean
that he has none. Read a missing entry as "not written here", and ask.

We cannot send five folders. We send ours, with a note that says what it is: one
visit, one clinic, no list of medicines. It arrives. It opens at once.

"There," says the doctor. The records officer is still looking at the telephone.
A file that opens has crossed the distance. Whether anybody at the other end
understands it is the next chapter,
[Connected Is Not Understood](/lectures/interoperability/levels/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: Garrett, P., Seidman, J. (2011). EMR vs EHR: what is the difference?
    Office of the National Coordinator for Health Information Technology.
    <https://healthit.gov/blog/electronic-health-and-medical-records/emr-vs-ehr-difference/>

[^3]: Tang, P. C., Ash, J. S., Bates, D. W., Overhage, J. M., Sands, D. Z.
    (2006). Personal health records: definitions, benefits, and strategies for
    overcoming barriers to adoption. *Journal of the American Medical
    Informatics Association*. <https://doi.org/10.1197/jamia.M2025>

[^4]: Gliklich, R. E., Leavy, M. B., Dreyer, N. A. (editors) (2020).
    Registries for Evaluating Patient Outcomes: A User's Guide, 4th edition.
    *Agency for Healthcare Research and Quality*.
    <https://doi.org/10.23970/AHRQEPCREGISTRIES4> Chapters 1 and 6, on
    registries and on claims.

[^5]: Safran, C., Bloomrosen, M., Hammond, W. E., et al. (2007). Toward a
    national framework for the secondary use of health data: an American Medical
    Informatics Association white paper. *Journal of the American Medical
    Informatics Association*. <https://doi.org/10.1197/jamia.M2273>

[^6]: Saleem, J. J., Russ, A. L., Justice, C. F., et al. (2009). Exploring
    the persistence of paper with the electronic health record. *International
    Journal of Medical Informatics*.
    <https://doi.org/10.1016/j.ijmedinf.2009.04.001> We read the abstract.
