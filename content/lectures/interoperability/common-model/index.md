---
title: Four Hospitals, One Question
description: >-
  Four hospitals may not hand over their patients, so the question travels to
  them instead. We put four files into one shape, run the same instructions on
  each, bring home only counts, and find that the answers still differ.
date: 2023-08-26T00:00:00.000Z
weight: 170
tags:
  - common-data-model
  - omop
  - interoperability
  - r
math: true
params:
  kind: lecture
---


"Nobody may send us their patients." The records officer, whose work is the
clinic's files, has put down the telephone for the third time. The calls went to
hospitals in Budapest, in Switzerland (Zurich and Basel) and in Long Beach,
California.

Our heart clinic ([where the course begins](/lectures/interoperability/information/)),
where you are new, has a folder of 303 patients from the
Cleveland Clinic of the 1980s, published without names.[^1] The doctor
wants to know how common heart disease is, which the data
[can now answer](/lectures/interoperability/quality/). "Three hundred patients is
a small clinic's worth," the doctor had said, and asked for theirs to make
920.

All four sets of records are public, so we can play all four hospitals on one
computer, and in our story each file stays where it was made. Cleveland's is the
original of our folder, and its first line is the patient who
travelled, coded male, 63 years old, with a cholesterol of
233 mg/dL (milligrams in a tenth of a litre). This line is a
real patient's.

{{% lectures/code %}}

``` r
# Real patients, examined in the 1980s (UCI Heart Disease)
cleveland <- read.csv("../../data/cleveland.csv")
others <- read.csv("../../data/hospitals.csv")
place <- factor(others$hospital,
                c("budapest", "switzerland", "longbeach"),
                c("Budapest", "Switzerland", "Long Beach"))
files <- c(list(Cleveland = cleveland), split(others[, -1], place))
sapply(files, nrow)
```

      Cleveland    Budapest Switzerland  Long Beach 
            303         294         123         200 

{{% /lectures/code %}}

## Send the question instead

The patients cannot come to us, so we send the question to them. We write a
**script**, a list of instructions that a computer follows, and ask each hospital
to run it and send back the result.

Ask first for the average cholesterol. Suppose, as we invent here, that Budapest
writes it in mmol/L, another common unit.

The same script now reports 6.5 where it reported
251, and raises no alarm. A script takes whatever
stands where it was told to look. Our four real files share one layout only
because the people who collected them arranged it.

<figure id="fig-travel">
<img src="figures/fig-travel-1.svg" alt="A scheme. One box on the left, the script, sends a solid arrow labelled question to each of four hospitals on the right: Cleveland with 303 patients, Budapest with 294, Switzerland with 123 and Long Beach with 200. A dashed arrow labelled counts comes back from each. The patients stay in the hospital boxes." loading="lazy">
<figcaption>Figure 1: What travels in our plan. The question goes out, counts come back, and every patient’s row stays at home.</figcaption>
</figure>

The plan in <a href="#fig-travel" class="quarto-xref">Figure 1</a> needs the same data in the same places, under the same
names.

{{% lectures/code %}}

``` r
mean_chol <- function(d) mean(d$chol, na.rm = TRUE)
moved <- files$Budapest
moved$chol <- round(moved$chol / 38.67, 1)  # INVENTED habit
c(as_filed = mean_chol(files$Budapest), in_mmol = mean_chol(moved))
```

      as_filed    in_mmol 
    250.848708   6.486347 

``` r
nodes <- data.frame(
  y = 4:1,
  text = sprintf("%s\n%d patients stay", names(patients),
                 patients))
ggplot(nodes) +
  geom_segment(aes(x = 2.6, xend = 6.2, y = y + 0.14,
                   yend = y + 0.14), colour = "#0f7981",
               arrow = arrow(length = unit(2.5, "mm"))) +
  geom_segment(aes(x = 6.2, xend = 2.6, y = y - 0.14,
                   yend = y - 0.14), colour = "#8a4b00",
               linetype = "dashed",
               arrow = arrow(length = unit(2.5, "mm"))) +
  annotate("rect", xmin = 0.2, xmax = 2.6, ymin = 0.6,
           ymax = 4.4, fill = "#e3f0f1", colour = "#0f7981") +
  annotate("text", x = 1.4, y = 2.5, label = "our\nscript") +
  geom_label(aes(8.1, y, label = text), lineheight = 0.95,
             label.padding = unit(2, "mm")) +
  annotate("text", x = 4.4, y = 4.55, colour = "#0f7981",
           label = "question") +
  annotate("text", x = 4.4, y = 3.57, colour = "#8a4b00",
           label = "counts") +
  coord_cartesian(xlim = c(0, 10.2), ylim = c(0.5, 4.7),
                  expand = FALSE) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Same boxes, different kitchens

A canteen buys lunch from four kitchens. Each cooks in its own way, and all
deliver in the same box, with rice in the large space and vegetables in the small
one.

For data such a box is a **common data model**, with agreed tables, columns and
codes. A widely used one is the **OMOP** Common Data Model, from the
Observational Medical Outcomes Partnership. We follow version 5.4, of 2021.[^2]

We borrow three of its tables. PERSON has one row for each patient.
CONDITION_OCCURRENCE has one row for each recorded disease or complaint.
MEASUREMENT has one row for each measured value. The patient's one long line
becomes several short ones with the same patient number.

Each row carries a **standard concept**, a code that all share, and beside it the
**source value**, what the hospital had written. We take the codes from SNOMED CT
(Systematized Nomenclature of Medicine Clinical Terms) and LOINC (Logical
Observation Identifiers Names and Codes).[^3] OMOP also gives each concept a
number of its own, which we leave out. Turning a file into these tables is called
**ETL**, short for extract, transform and load.

{{% lectures/table id="tbl-rows" %}}

<div class="table-scroll">

| Table       | Says            | Code      |
|:------------|:----------------|:----------|
| Person      | male, 63        | male      |
| Condition   | typical angina  | 429559004 |
| Measurement | cholesterol 233 | 2093-3    |
| Measurement | pressure 145    | 8480-6    |
| Measurement | heart rate 150  | 8867-4    |

</div>

<!--slot-->
Table 1: Our patient in three tables. His values are in years, mg/dL, millimetres of mercury and beats a minute.
{{% /lectures/table %}}

*Angina*, in <a href="#tbl-rows" class="quarto-xref">Table 1</a>, is the pain of a heart short of blood. He has no row for
heart disease, because the study found none. His line held 7 other
facts, which stayed behind because our model has no place for them.

A model also decides whom it accepts. OMOP says that a person without a year of
birth should be dropped, and our files give only an age. A strict load would
turn all 920 away, so what we built follows the shape of OMOP without
meeting all its rules.

{{% lectures/deeper %}}
What our small version leaves out
<!--slot-->

The specification asks for more than we can give. PERSON requires a year of
birth. A condition and a measurement each need a date. Each person needs at
least one OBSERVATION_PERIOD, a stretch of time during which what happens to
them is taken to be recorded. Our files have none of these.

Codes are another shortcut. A real table stores OMOP's own concept number, found
through the SNOMED CT or LOINC code. The vocabulary also decides which table a
concept belongs to. We chose the tables ourselves, so a real load might file "no
chest pain" (our code for *asymptomatic*) elsewhere.

A measurement row with no result has a meaning too: the test was done and the
result was not captured. For a cholesterol of 0 we keep such a row, with the 0
beside it. The file does not say that a test was done, so a careful person could
leave the row out. Either way, write the choice down.

The model has moved on as well: a version 5.5 has since followed.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
etl <- function(d, zero_is_value = FALSE) {
  id <- seq_len(nrow(d))
  person <- data.frame(person_id = id,
    gender = c("female", "male")[d$sex + 1], age = d$age,
    gender_source_value = d$sex)
  # chest pain, in the order of the source's 1, 2, 3, 4
  pain <- c("429559004", "371807002", "29857009", "84387000")
  sick <- d$num > 0                          # above 0: disease
  condition <- rbind(
    data.frame(person_id = id, concept_code = pain[d$cp],
               source_value = d$cp),
    data.frame(person_id = id[sick], concept_code = "53741008",
               source_value = d$num[sick]))
  rows <- function(code, x, unit) {
    kept <- !is.na(x)
    value <- x[kept]
    if (!zero_is_value) value[value == 0] <- NA
    data.frame(person_id = id[kept], concept_code = code,
               value = value, unit = unit, source_value = x[kept])
  }
  measurement <- rbind(
    rows("2093-3", d$chol, "mg/dL"),       # cholesterol
    rows("8480-6", d$trestbps, "mm[Hg]"),  # blood pressure
    rows("8867-4", d$thalach, "/min"))     # heart rate
  list(person = person, condition_occurrence = condition,
       measurement = measurement)
}
cdm <- lapply(files, etl)          # four small databases
sapply(cdm, function(db) sapply(db, nrow))
```

                         Cleveland Budapest Switzerland Long Beach
    person                     303      294         123        200
    condition_occurrence       442      400         238        349
    measurement                909      857         366        484

``` r
lapply(cdm$Cleveland, function(t) t[t$person_id == 1, ])
```

    $person
      person_id gender age gender_source_value
    1         1   male  63                   1

    $condition_occurrence
      person_id concept_code source_value
    1         1    429559004            1

    $measurement
        person_id concept_code value   unit source_value
    1           1       2093-3   233  mg/dL          233
    304         1       8480-6   145 mm[Hg]          145
    607         1       8867-4   150   /min          150

{{% /lectures/code %}}

## One script, four runs

At each hospital the script counts the patients and
those with a disease row. It also adds up the highest heart rates reached in an
exercise test, in beats a minute.

Everything that leaves Budapest is written as
[names and values](/lectures/interoperability/structure/) in curly brackets.

    {
      "hospital": "Budapest",
      "patients": 294,
      "with_disease": 106,
      "sick_rates": 106,
      "sick_total": 13649,
      "sick_squares": 1811191,
      "well_rates": 187,
      "well_total": 27116,
      "well_squares": 4022922
    }

For patients with disease ("sick") and without ("well") it holds how many had a
heart rate, the total of those rates and the total of their squares, which shows
how widely they scatter. None of these numbers is about one person.

{{% lectures/keynumber %}}
0
<!--slot-->

patients are sent. The answer for 920 people travels as
32 numbers.

{{% /lectures/keynumber %}}

Two figures show what came home. Each dot carries a line, its **95% confidence
interval**, which covers the values that fit reasonably well given the
[luck of which patients came](/lectures/community-epidemiology/survey/). It takes
each hospital's patients to be like a random draw from those it might see.

<figure id="fig-share">
<img src="figures/fig-share-1.svg" alt="Four dots with short horizontal intervals on a scale from 0 to 100 percent. Budapest is lowest at 36%, then Cleveland at 46%, Long Beach at 74% and Switzerland at 93%. Switzerland does not overlap any other." loading="lazy">
<figcaption>Figure 2: Share of patients with heart disease in each hospital, with 95% confidence intervals.</figcaption>
</figure>

The shares in <a href="#fig-share" class="quarto-xref">Figure 2</a> run from 36% to
93%. Then the heart rates.

<figure id="fig-rate">
<img src="figures/fig-rate-1.svg" alt="For each of four hospitals, two dots with intervals: without disease (teal circle) and with disease (brown triangle). Without is higher by 19 beats in Cleveland, 16 in Budapest, 16 in Switzerland and 3 in Long Beach. The intervals are far apart in Cleveland and Budapest and overlap widely in Switzerland and Long Beach." loading="lazy">
<figcaption>Figure 3: Average highest heart rate, without and with disease, with 95% confidence intervals.</figcaption>
</figure>

In <a href="#fig-rate" class="quarto-xref">Figure 3</a> those with disease reach a lower rate on average everywhere. The
gap is
19 beats in Cleveland and
3 in Long Beach, where the lines overlap widely.
Switzerland has only 8 patients without disease,
so its line is long. Long Beach also lacks the heart rate of
53 patients, which no interval shows.

Four answers can also become one, by adding what was sent.

{{% lectures/walkthrough id="1" %}}
What share of all the patients has heart disease?
<!--slot-->

1.  Add up the patients with disease at the four hospitals.

    139 + 106 + 115 + 149 = 509

2.  Add up all their patients.

    303 + 294 + 123 + 200 = 920

3.  Divide the one by the other.

    509 / 920 = 55%

{{% lectures/result %}}

55%, exactly what we would get with all
920 lines on one desk. The average of the four percentages is
62%, because it lets the 123
Swiss patients weigh as much as the 303 of Cleveland.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$p = \frac{d_1 + d_2 + d_3 + d_4}{n_1 + n_2 + n_3 + n_4}$$

\(d\) is a hospital's number with disease and \(n\) its number of patients.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
all4 <- rowSums(answers)                  # add what was sent
all4[c("patients", "with_disease")]
```

        patients with_disease 
             920          509 

``` r
rows <- rbind(cbind(hospital = "cleveland", cleveland), others)
c(patients = nrow(rows), with_disease = sum(rows$num > 0))
```

        patients with_disease 
             920          509 

``` r
mean(shares$share)                        # average of percentages
```

    [1] 0.6248124

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/takeaway %}}

The four hospitals found heart disease in 36% to
93% of their patients. Their counts add to
509 of 920, and no patient's row was sent.

{{% /lectures/takeaway %}}

This is why the script sends counts. Had each hospital sent only a percentage,
we could not have added them properly.

{{% lectures/deeper %}}
An average and its interval from three numbers
<!--slot-->

A hospital that sends the number of values <span class="lc-nowrap">\(n\),</span> their total \(T\) and the total
of their squares \(Q\) has sent enough for the average and the standard
deviation <span class="lc-nowrap">\(s\),</span> the usual distance of a value from the average:

$$\bar{x} = \frac{T}{n}$$

$$s = \sqrt{\frac{Q - T^2 / n}{n - 1}}$$

The interval for the average is then \(\bar{x}\) plus and minus a little more
than two times \(s / \sqrt{n}\) (the exact multiplier comes from the t
distribution). It takes for granted that patients are independent, and that the
average of this many is close to bell-shaped. For the shares we used the exact
binomial interval.

Intervals describe luck and nothing else. A wrong code, a wrong unit or an odd
way of choosing patients does not widen them.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
answer <- function(db) {
  found <- db$condition_occurrence
  sick <- db$person$person_id %in%
    found$person_id[found$concept_code == "53741008"]
  m <- db$measurement
  rate <- m[m$concept_code == "8867-4" & !is.na(m$value), ]
  ill <- sick[rate$person_id]
  sums <- function(x, who) {
    setNames(c(length(x), sum(x), sum(x^2)),
             paste0(who, c("_rates", "_total", "_squares")))
  }
  c(patients = nrow(db$person), with_disease = sum(sick),
    sums(rate$value[ill], "sick"), sums(rate$value[!ill], "well"))
}
answers <- sapply(cdm, answer)   # each hospital runs it at home
answers
```

                 Cleveland Budapest Switzerland Long Beach
    patients           303      294         123        200
    with_disease       139      106         115        149
    sick_rates         139      106         114        115
    sick_total       19357    13649       13737      14053
    sick_squares   2766079  1811191     1730363    1763157
    well_rates         164      187           8         32
    well_total       25974    27116        1093       3998
    well_squares   4173794  4022922      153987     524034

``` r
parcel <- c(list(hospital = "Budapest"),
            as.list(answers[, "Budapest"]))
```

``` r
shares <- do.call(rbind, lapply(colnames(answers), function(h) {
  d <- answers["with_disease", h]
  n <- answers["patients", h]
  ci <- binom.test(d, n)$conf.int
  data.frame(hospital = h, sick = d, n = n, share = d / n,
             low = ci[1], high = ci[2])
}))
shares$hospital <- factor(shares$hospital, rev(colnames(answers)))
shares
```

         hospital sick   n     share       low      high
    1   Cleveland  139 303 0.4587459 0.4016348 0.5166714
    2    Budapest  106 294 0.3605442 0.3056110 0.4183199
    3 Switzerland  115 123 0.9349593 0.8758642 0.9715042
    4  Long Beach  149 200 0.7450000 0.6787246 0.8038592

``` r
ggplot(shares, aes(share, hospital)) +
  geom_pointrange(aes(xmin = low, xmax = high), linewidth = 0.9) +
  geom_text(aes(label = paste(sick, "of", n)), vjust = -0.9) +
  scale_x_continuous(limits = c(0, 1), breaks = 0:4 / 4,
                     labels = paste0(0:4 * 25, "%")) +
  scale_y_discrete(expand = expansion(add = c(0.4, 0.8))) +
  labs(x = "Patients with heart disease", y = NULL)
```

``` r
rates <- do.call(rbind, lapply(colnames(answers), function(h) {
  do.call(rbind, lapply(c("well", "sick"), function(g) {
    x <- answers[paste0(g, c("_rates", "_total", "_squares")), h]
    n <- x[[1]]
    mean <- x[[2]] / n
    sd <- sqrt((x[[3]] - x[[2]]^2 / n) / (n - 1))
    half <- qt(0.975, n - 1) * sd / sqrt(n)
    data.frame(hospital = h, group = g, n = n, mean = mean,
               low = mean - half, high = mean + half)
  }))
}))
rates[, -(1:2)] <- round(rates[, -(1:2)], 1)
rates
```

         hospital group   n  mean   low  high
    1   Cleveland  well 164 158.4 155.4 161.3
    2   Cleveland  sick 139 139.3 135.5 143.0
    3    Budapest  well 187 145.0 141.8 148.2
    4    Budapest  sick 106 128.8 124.4 133.1
    5 Switzerland  well   8 136.6 115.1 158.2
    6 Switzerland  sick 114 120.5 115.7 125.3
    7  Long Beach  well  32 124.9 114.8 135.1
    8  Long Beach  sick 115 122.2 118.5 125.9

``` r
rates$who <- factor(rates$group, c("well", "sick"),
                    c("without disease", "with disease"))
rates$at <- factor(rates$hospital, rev(colnames(answers)))
move <- position_dodge(width = -0.6)
ggplot(rates, aes(mean, at, colour = who, shape = who)) +
  geom_pointrange(aes(xmin = low, xmax = high),
                  position = move, linewidth = 0.9) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Highest heart rate (beats a minute)", y = NULL,
       colour = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
What share of all the patients has heart disease?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The doors differ

"Look at Switzerland," says the doctor. "93%. A country of
sick hearts."

The file cannot say that. All these patients had been sent for an angiography,
an X-ray of the heart's arteries with dye.[^4] Who gets sent may depend on
the doctors, the money, the distance and the worry at each place. Most likely
the four doors were not equally wide, though files holding only those who got
through cannot settle it. Long Beach's hospital serves former soldiers, and
194 of its 200
patients are men.

The heart rates have the same difficulty. Added up, those without disease average
149 beats and those with
128, a wider gap than in any one
hospital. Most of those without disease come from Cleveland and Budapest, where
rates ran higher, so the combined gap mixes disease with address. We can add
counts to say how many of these 920 people had disease. Comparing two
added averages is risky, because the two groups come mostly from different
places.

A common model can make four files write things the same way, and the people in
them stay as different as they were. A study of 2013 put 10 large databases into one model and ran the same
designs on each. With one design, for 11 of 53 pairs of a medicine and a possible
harm, the answer ran from a clearly lower risk in one database to a clearly
higher risk in another.[^5]

People argue about whether four answers should become one number at all. Some
say a decision needs one, and others that an average of unlike places describes
none of them. There are
[ways to weigh them](/lectures/psychological-statistics/meta/) that also measure
the disagreement, and another course asks whether a finding from one place
[holds at another](/lectures/statistics/selection/).

The public files are also not quite the groups that their collectors described.

{{% lectures/deeper %}}
The file has a door too
<!--slot-->

The collectors' own paper on these four groups reports
425 patients in Budapest, 143 in Switzerland and 200 in Long Beach, with
disease in 38%, 84% and 75%. The public files hold
294, 123 and
200, with 36%,
93% and 74%. Long Beach agrees. The
other two do not, and the files we have do not say which patients are absent or
why. Ask that of every data set before quoting a share from it.

{{% /lectures/deeper %}}

## A zero goes travelling

Now the doctor wants the average cholesterol, and a choice made on the way in
decides it. Cholesterol is written as 0 for all
123 Swiss patients and for
49 in Long Beach. Nobody
alive has a cholesterol of 0. Whoever writes the ETL has to choose between
loading the 0 as a value and leaving the value empty with the 0 kept beside it.

{{% lectures/table id="tbl-zero" %}}

<div class="table-scroll">

| Hospital    | 0 as a value | 0 left empty |
|:------------|-------------:|-------------:|
| Cleveland   |          247 |          247 |
| Budapest    |          251 |          251 |
| Switzerland |            0 |     no value |
| Long Beach  |          179 |          240 |
| All four    |          199 |          247 |

</div>

<!--slot-->
Table 2: Average cholesterol in mg/dL under the two decisions.
{{% /lectures/table %}}

Zeros add nothing to a total, so the total cholesterol is the same either way.
What changes is the number of values it is divided by, 890
or 718. The network's average is then
199 or 247 mg/dL, as <a href="#tbl-zero" class="quarto-xref">Table 2</a> shows.

The second is right, since a 0 is
[no measurement here](/lectures/interoperability/structure/). Switzerland's
average of 0 at least shouts. The Long Beach figure with zeros,
179, looks
possible.

Codes carry such decisions too. Our standard code says only "heart rate", which
is [wider](/lectures/interoperability/mapping/) than the highest rate in an
exercise test. A fifth hospital could load resting pulses under it, and the
script would add them in without a murmur.

So the choices made while loading belong to the study itself. Ours should be
written down with a version number, and all four hospitals should load by the
same ones.

Real databases are a larger chore. A study published in 2012 loaded 10 into
OMOP. For the five commercial ones, 93% to nearly 100% of condition records found a standard
code, and 89% to 98% of medicine records. A conversion needed, on average, four
people for six months. The authors judged the result acceptable and warned that
some detail may be lost.[^6]

{{% lectures/deeper %}}
Many hospitals, and what FHIR is for
<!--slot-->

**OHDSI**, Observational Health Data Sciences and Informatics (said "Odyssey"),
is an open group that shares this model and software for it. A paper of 2015
states its rule, which is that data stay with their owner, the same analysis runs
at each site and only summaries travel. In a survey of 2014, it says, 58
databases converted to OMOP held 682 million patient records, some people counted
more than once.[^7]

A common model arranges many patients for questions asked later. This is a
different job from that of [FHIR](/lectures/interoperability/resources/), Fast
Healthcare Interoperability Resources, which moves one patient's record to
whoever is caring for that patient now.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
chol_sums <- function(db) {
  m <- db$measurement
  x <- m$value[m$concept_code == "2093-3" & !is.na(m$value)]
  c(total = sum(x), values = length(x))
}
empty <- sapply(cdm, chol_sums)                    # 0 left empty
kept <- sapply(lapply(files, etl, zero_is_value = TRUE),
               chol_sums)                          # 0 as a value
rbind(total_kept = kept["total", ], total_empty = empty["total", ],
      values_kept = kept["values", ],
      values_empty = empty["values", ])
```

                 Cleveland Budapest Switzerland Long Beach
    total_kept       74748    67980           0      34498
    total_empty      74748    67980           0      34498
    values_kept        303      271         123        193
    values_empty       303      271           0        144

{{% /lectures/code %}}

## A count can point at a person

"You say only counts leave," says the records officer. "Some counts are very
small." The doctor, warming to the method, has just asked for those with disease
by age group and sex.

{{% lectures/table id="tbl-small" %}}

<div class="table-scroll">

| Age         |        Women |          Men |
|:------------|-------------:|-------------:|
| Under 40    | fewer than 5 |            7 |
| 40 to 49    |            0 |           14 |
| 50 to 59    | fewer than 5 |           46 |
| 60 to 69    |            5 |           35 |
| 70 and over | fewer than 5 | fewer than 5 |

</div>

<!--slot-->
Table 3: Swiss patients with disease, as they would leave the hospital.
{{% /lectures/table %}}

The four hospitals make 40 such counts, and 11 lie
between 1 and 4. A small number sits close to a person. Somebody who knows that a
neighbour, a woman under 40, went there for the test can start guessing whether
she is among those few.

So the script hides small counts before anything leaves, as in <a href="#tbl-small" class="quarto-xref">Table 3</a>. Where
the line lies is for local rules; one OHDSI tool for looking through source files
leaves out values seen fewer than 5 times unless told otherwise. Somebody should
still read what leaves, since
[subtraction can bring a hidden cell back](/lectures/community-epidemiology/report/), and
[removing names](/lectures/interoperability/privacy/) does not make data
anonymous.

{{% lectures/code %}}

``` r
bands <- c("Under 40", "40 to 49", "50 to 59", "60 to 69",
           "70 and over")
by_group <- function(db) {
  p <- db$person
  found <- db$condition_occurrence
  sick <- p$person_id %in%
    found$person_id[found$concept_code == "53741008"]
  band <- cut(p$age, c(0, 39, 49, 59, 69, Inf), bands)
  table(band[sick], factor(p$gender[sick], c("female", "male")))
}
cells <- sapply(cdm, by_group)     # 10 counts from each hospital
few <- cells > 0 & cells < 5
c(counts = length(cells), small = sum(few),
  people_in_them = sum(cells[few]))
```

            counts          small people_in_them 
                40             11             22 

``` r
hide <- function(x) ifelse(x > 0 & x < 5, "fewer than 5", x)
swiss <- by_group(cdm$Switzerland)
shown <- matrix(hide(swiss), nrow = 5,
                dimnames = list(bands, c("women", "men")))
noquote(shown)
```

                women        men         
    Under 40    fewer than 5 7           
    40 to 49    0            14          
    50 to 59    fewer than 5 46          
    60 to 69    5            35          
    70 and over fewer than 5 fewer than 5

{{% /lectures/code %}}

## The page the doctor gets

The doctor wanted one number. The page you hand over starts with four, each with
who got through that hospital's door. All of these people had been sent there for
an angiography.

{{% lectures/table %}}
<div class="table-scroll">

| Hospital                    | Patients | With disease | Men |
|-----------------------------|---------:|-------------:|----:|
| Budapest                    |      294 |          36% | 213 |
| Cleveland                   |      303 |          46% | 206 |
| Long Beach, former soldiers |      200 |          74% | 194 |
| Zurich and Basel            |      123 |          93% | 113 |

</div>
<!--slot-->
Who was counted, and what share of them had heart disease.
{{% /lectures/table %}}

Below the four rows you write their sum, 509 of 920
or 55%, and beside it that it describes these
four lists put together and no town. The doctor reads the page. "Then what share of patients like ours have
heart disease?"

It depends on who is sent for the test, you say, and the four files do not tell us
how each hospital chose.

[^1]: Janosi A, Steinbrunn W, Pfisterer M, Detrano R (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. CC BY 4.0.

[^2]: OHDSI. *OMOP Common Data Model, version 5.4*.
    <https://ohdsi.github.io/CommonDataModel/cdm54.html>, and *The Book of
    OHDSI*, chapters on the common data model, the vocabularies, loading data
    and network research. <https://ohdsi.github.io/TheBookOfOhdsi/>. Read in
    December 2026.

[^3]: This material contains content from LOINC (<https://loinc.org>). LOINC
    is copyright Regenstrief Institute, Inc. and the Logical Observation
    Identifiers Names and Codes (LOINC) Committee and is available at no cost
    under the license at <https://loinc.org/license>. LOINC is a registered
    United States trademark of Regenstrief Institute, Inc. SNOMED CT codes and
    terms are copyright SNOMED International, quoted from the International
    Edition of 1 July 2026. Using them in a system needs a licence, free in
    member countries. <https://www.snomed.org/>

[^4]: Detrano R, Janosi A, Steinbrunn W, and others (1989). International
    application of a new probability algorithm for the diagnosis of coronary
    artery disease. *The American Journal of Cardiology*.
    <https://doi.org/10.1016/0002-9149(89)90524-9>. We read the abstract.

[^5]: Madigan D, Ryan PB, Schuemie M, and others (2013). Evaluating the
    impact of database heterogeneity on observational study results. *American
    Journal of Epidemiology*. <https://doi.org/10.1093/aje/kwt010>

[^6]: Overhage JM, Ryan PB, Reich CG, Hartzema AG, Stang PE (2012).
    Validation of a common data model for active safety surveillance research.
    *Journal of the American Medical Informatics Association*.
    <https://doi.org/10.1136/amiajnl-2011-000376>

[^7]: Hripcsak G, Duke JD, Shah NH, and others (2015). Observational
    Health Data Sciences and Informatics (OHDSI): opportunities for observational
    researchers. *Studies in Health Technology and Informatics*.
    <https://doi.org/10.3233/978-1-61499-564-7-574>
