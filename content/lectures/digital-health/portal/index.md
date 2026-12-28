---
title: My Own Folder
description: >-
  Real survey figures show how differently people in Europe use their health
  record online. Then what happened when patients read their doctors' notes, and
  what to settle about mistakes, night-time results, family logins and numbers
  sent from home.
date: 2024-03-16T00:00:00.000Z
weight: 110
tags:
  - digital-health
  - patient-portal
  - ethics
  - r
math: true
params:
  kind: lecture
---


In [the last chapter](/lectures/digital-health/telehealth/) a telephone carried
the patient's voice to the clinic. Today the patient has come in person. "May I
see that?" says the patient, and turns the screen round.

A **patient portal** is a website or an app where patients read parts of their
own record: results, medicines, appointments, sometimes the notes written after
a visit. The engineer can put one online. What happens when patients read their
own record?

## Some countries look, others hardly do

First, who uses the doors that exist? Statistics offices in Europe ask
samples of people whether, in the last three months, they looked at their health
record online. These are real answers from 2022, by people aged 16 to 74,
published by Eurostat, the European Union's statistics office.[^1]

<figure id="fig-countries">
<img src="figures/fig-countries-1.svg" alt="A dot for each of 31 countries and one triangle for the European Union, sorted. Finland is at the top with 79 in 100 and Norway close behind. The Union is at 24. Germany, at 2, and Serbia are at the bottom." loading="lazy">
<figcaption>Figure 1: Who looked at their health record online in the last three months, 2022. Real survey answers; the triangle is the European Union.</figcaption>
</figure>

In Finland 79 in 100 had looked, in Denmark
66, in Romania 8 and in Germany
2 (<a href="#fig-countries" class="quarto-xref">Figure 1</a>).

{{% lectures/keynumber %}}
24 in 100
<!--slot-->

people aged 16 to 74 in the European Union said in 2022 that they had looked at
their health record online in the previous three months.

{{% /lectures/keynumber %}}

It counts a look in three months. Somebody with no visit had little to look at. Somebody whose clinic puts nothing
online could not look, however keen.

{{% lectures/takeaway %}}

A count of who looked is not a count of who could. Ask who was offered a way in,
and who had a reason to use it.

{{% /lectures/takeaway %}}

"Some countries are just more online," says the director. The same survey asked
who had looked up health information on the internet.

<figure id="fig-information">
<img src="figures/fig-information-1.svg" alt="A scatter of countries: share who looked up health information against share who looked at their record. The two rise together only loosely. The Netherlands and Norway look up information about equally often, but Norway reads the record about twice as often. Germany, with 37 in 100 looking up information, is almost at zero for the record." loading="lazy">
<figcaption>Figure 2: The same countries in 2022. Looking things up and reading one’s record are different habits. Real survey answers.</figcaption>
</figure>

The Netherlands and Norway had nearly the same share looking up health matters,
78 and
76 in 100 (<a href="#fig-information" class="quarto-xref">Figure 2</a>). For the record
the figures were 39 and 78. These numbers
do not show what else differs: whether there is a portal, what is in it, how one signs in. Who looks
also differs by age and schooling, which is for the
[next chapter](/lectures/digital-health/divide/).

{{% lectures/deeper %}}
What the survey can and cannot bear
<!--slot-->

Each figure comes from a sample, asked face to face, by telephone or online,
usually in the first months of the year. The share is of everybody aged 16 to
74, including people who do not use the internet. The answers are what people
say they did.

The same question was asked in 2020. Some rises are very large.

{{% lectures/table %}}
<div class="table-scroll">

| Country   | 2020 | 2022 |
|:----------|-----:|-----:|
| Turkiye   |   20 |   58 |
| Lithuania |   12 |   48 |
| Norway    |   42 |   78 |
| Greece    |    6 |   38 |
| Denmark   |   34 |   66 |
| Albania   |    2 |   30 |

</div>
<!--slot-->
The largest rises in the share who looked, per 100.
{{% /lectures/table %}}

These were pandemic years, and some of the growth may well be true. But in the
same two years the share in Germany who looked up health information fell from
70 to
37 in 100. A change that large asks
first how the counting was done, and our file does not say. So this chapter
compares countries in one year and draws no trend.

{{% lectures/code %}}

``` r
all20 <- subset(online, group == "everybody" & year == 2020)
m <- merge(all20, all22, by = c("code", "country"),
           suffixes = c("_2020", "_2022"))
m$change <- m$record_2022 - m$record_2020
jumps <- head(m[order(-m$change), ], 6)
jumps[c("country", "record_2020", "record_2022")]
```

         country record_2020 record_2022
    31   Turkiye       19.50       57.90
    17 Lithuania       12.08       48.18
    23    Norway       41.82       77.71
    9     Greece        5.86       38.14
    7    Denmark       33.93       65.51
    1    Albania        1.74       30.42

``` r
de <- subset(online, code == "DE" & group == "everybody")
de[c("year", "information", "record")]
```

        year information record
    105 2020       70.13   2.66
    113 2022       36.56   2.06

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
online <- read.csv("../files/online.csv")   # real, Eurostat
all22 <- subset(online, group == "everybody" & year == 2022 &
                        !is.na(record))
countries <- subset(all22, code != "EU")
nrow(countries)
```

    [1] 31

``` r
median(countries$record)
```

    [1] 31.06

``` r
share <- function(id, what = "record")
  all22[[what]][all22$code == id]
sapply(c("FI", "DK", "EU", "RO", "DE"), share)
```

       FI    DK    EU    RO    DE 
    78.68 65.51 24.35  8.37  2.06 

``` r
library(ggplot2)
all22$union <- all22$code == "EU"
ggplot(all22, aes(record, reorder(country, record))) +
  geom_segment(aes(x = 0, xend = record, yend = country),
               colour = "#dadbdb") +
  geom_point(aes(colour = union, shape = union), size = 2.6) +
  geom_text(aes(label = sprintf("%.0f", record)), hjust = -0.45) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_x_continuous(limits = c(0, 90), breaks = 0:4 * 20) +
  labs(x = "Looked at their record (in 100)", y = NULL) +
  theme(legend.position = "none",
        panel.grid.major.y = element_blank())
```

``` r
few <- c("FI", "NO", "DK", "NL", "DE", "RO")
named <- all22[all22$code %in% few, ]
named$x <- named$information +
  c(DE = 0, DK = 2, FI = 1, NL = 2, "NO" = -2, RO = 0)[named$code]
named$y <- named$record +
  c(DE = 5, DK = 0, FI = 5, NL = -8, "NO" = 3, RO = 5)[named$code]
named$side <- c(DE = 0.5, DK = 0, FI = 0.5, NL = 0.5, "NO" = 1,
                RO = 0.5)[named$code]
ggplot(all22, aes(information, record)) +
  geom_point(colour = "#0f7981", size = 2.4) +
  geom_text(data = named,
            aes(x, y, label = country, hjust = side)) +
  scale_x_continuous(limits = c(20, 90), breaks = 1:4 * 20) +
  scale_y_continuous(limits = c(0, 90), breaks = 0:4 * 20) +
  labs(x = "Looked up health information (in 100)",
       y = "Looked at their record (in 100)")
```

{{% lectures/then %}}
What the survey can and cannot bear
{{% /lectures/then %}}
{{% /lectures/code %}}

## The doctors feared a flood

Now for something more personal than a result: what the doctor wrote. In the
United States, 105 primary care doctors at three places volunteered for **OpenNotes**:
their patients could read online the notes written after a visit. It ran for
about a year, and 13,564 patients had a note to read.[^2]

Beforehand, some doctors expected longer visits and frightened patients. Those
who declined to join expected worse.

{{% lectures/table %}}
<div class="table-scroll">

| Doctors answering yes         |  Expected | Reported |
|:------------------------------|----------:|---------:|
| Longer visits                 | 21 to 32% |  0 to 5% |
| More questions between visits | 34 to 49% |  0 to 8% |
| More time writing notes       | 34 to 46% | 0 to 21% |

</div>
<!--slot-->
The volunteer doctors before and after, lowest and highest of the three places.
{{% /lectures/table %}}

E-mail from patients did not increase at the two places that could count it, and
no doctor chose to stop.

And the patients? 87% of them opened at least one note,
though only 47% at a city hospital whose patients were new to portals. Of those who opened a
note and answered afterwards, 77% to 87% said it helped them feel more in
control of their care. Between 1% and 8% said the notes confused, worried or
offended them, and 26% to 36% had worries about privacy. Some 99% wanted to
carry on.

In the authors' own small print, the doctors were volunteers and most patients
already used portals. Only 41% answered the survey afterwards, and people who
answer tend to be pleased. "Feeling in control" is a report, not a measurement.
Some doctors, 3% to 36%, said they changed what they wrote, and the study did
not read the notes to see how.

## Then the patients found mistakes

"Left knee," reads the patient. "It was the right one."

In 2017 the same three health organisations asked patients who read notes whether
they had ever found something they thought was a mistake, not counting
spelling.[^3]

{{% lectures/walkthrough id="1" %}}
How many readers had found a mistake they thought serious?
<!--slot-->

1.  Of those invited, few answered.

    29,656 / 136,815 = 22%

2.  Of those who had read a note in the past year, some had found a mistake.

    4,830 / 22,889 = 21%

3.  Of these, many called the worst one somewhat or very serious.

    2,043 / 4,830 = 42%

4.  So, out of all the readers:

    2,043 / 22,889 = 9%

{{% lectures/result %}}

About 1 reader in 5 reported a mistake, and about 1 in
11 one they thought serious.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
invited <- 136815
answered <- 29656
readers <- 22889   # had read a note and answered
found <- 4830      # thought they had found a mistake
serious <- 2043    # called it somewhat or very serious
round(100 * c(answered / invited, found / readers,
              serious / found, serious / readers))
```

    [1] 22 21 42  9

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Those who called a mistake very serious described wrong diagnoses, wrong
medicines or allergies, notes about another patient, a left taken for a right.
Nobody checked these against the record, and the authors say that some may be
disagreements. Only 22% of those invited answered,
mostly white and well educated. So this is no error rate for records. It is still 2,043 people who say
that they have found something serious in theirs.

## Who may change a note?

"It says I smoke," says the patient. "I stopped six years ago." The doctor
scrolls back. "You told me you had one at your cousin's wedding."

Delete the line, and nobody can tell what a decision rested on. Ignore the
patient, and the next doctor reads the line as fact.
Some patients in the 2017 survey had reported a mistake and never heard back. A better
routine fits on a card.

- A button, "I think this is wrong", with room to say why.
- One named person who reads these, and a date by which the patient hears.
- If the doctor agrees, a correction, with the old line kept and marked.
- If not, the line stays, with the patient's statement beside it.
- A note about the wrong person is urgent.

In OpenNotes, about one patient in three thought patients should approve what is
written, and 85% to 96% of doctors disagreed. "A comment box takes an
afternoon," says the engineer. "Who empties it?"

## A result at eleven at night

Friday, eleven o'clock. A telephone lights up: new result, with a warning flag.
The doctor who ordered the test will not see it until Monday.

"Hold results until I have seen them," says the doctor. "And when you are on
holiday?" says the engineer.

{{% lectures/table %}}
<div class="table-scroll">

| Release              | In its favour          | The price                  |
|:---------------------|:-----------------------|:---------------------------|
| At once              | No waiting             | Bad news may arrive alone  |
| After a doctor looks | Someone can explain    | Unread results stay hidden |
| After a set delay    | Nothing hides for ever | The delay may end at night |

</div>
<!--slot-->
Three release rules, each with a price.
{{% /lectures/table %}}

What do patients want? In 2022 four university medical centres in the United
States asked people who had opened test results in their portals. Some 96% of
those answering preferred to see results at once, even before a clinician had
looked. Still, about one in six of those who took their result to be abnormal
said they were more worried after seeing it, against one in twenty with a normal
one.[^4] Only 19% of those asked answered, all of them people who already
opened results.

So add what software cannot. At the visit, say when the result may appear, what a
flag means, when you will ring and whom to call at night. Write down the few results for which a person rings before the
screen does. What a clinic may hold back differs by country, so ask. What European law gives
patients is in [A Prescription Abroad](/lectures/digital-health/borders/).

{{% lectures/deeper %}}
Does explaining beforehand prevent worry?
<!--slot-->

The same survey asked whether the reason for the test had been explained before
it was done. Pooled over the four centres, those who had an explanation had 0.70
times the odds of more worry, with a 99% confidence interval from 0.31 to 1.59.
Odds are the number worried for each one who is not. The interval runs from less
than a third to more than one and a half times, so the study cannot say whether
explaining helps, although at two of the four centres, taken alone, those with an
explanation worried less. It remains a courteous thing to do.

{{% /lectures/deeper %}}

## A mother, a son, a daughter

In OpenNotes, 20% to 42% of patients said they had shared notes, mostly with
family. **Proxy access** is a login of your own that opens somebody else's
record, as far as was agreed.

A mother of a child of three speaks for the child. When her son is fifteen, he
may want to ask about contraception, drugs or his mood without her reading along.
What each may see differs by country. Many clinics give a teenager
an account of their own. A study at three children's hospitals in the United
States read, by computer, the messages sent from such accounts. It estimated that
64% to 76% of accounts that had sent any message had been used by a parent or
guardian.[^5] It could not tell whether the login had been shared, taken or set
up wrongly.

A daughter who looks after her father is the third case. Without proxy access
she borrows his password, and the clinic believes it is talking to him. With it,
he says what she may see and until when. The portal can also show him who has
looked: [Who Looked?](/lectures/interoperability/access/) says what such a log
can tell.

## The cuff sends a number

Traffic runs the other way too. A blood pressure measured at the kitchen table
travels to the clinic. The engineer calls it connected care.
The doctor asks who reads it. Take a clinic in our invented province, where all
the numbers are made up.

{{% lectures/walkthrough id="2" %}}
How long does it take to read the pressures of 200 patients?
<!--slot-->

1.  Each patient sends 2 readings a day.

    200 × 2 = 400

2.  Half a minute for each, just to look:

    400 × 0.5 = 200 minutes

3.  So a rule picks the readings a person must see, say one in 20.

    400 / 20 = 20

4.  Each of those takes 6 minutes.

    20 × 6 = 120 minutes

{{% lectures/result %}}

Even with a rule, the work is 2 hours a day,
Sundays included.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$T = n \times r \times f \times m$$

\(T\) is minutes a day, \(n\) patients, \(r\) readings each, \(f\) the share
flagged and \(m\) minutes for each flagged one.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
patients <- 200
per_day <- 2          # readings each
glance <- 0.5         # minutes to look at one reading
flagged <- 1 / 20     # share a rule passes to a person
handle <- 6           # minutes to open the record and ring
readings <- patients * per_day
c(all = readings * glance, flagged = readings * flagged * handle)
```

        all flagged 
        200     120 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A rule that keeps 19 readings in 20 from human eyes is a decision about
patients. A clinician owns it and sets its numbers.

Does sending help? A trial in Washington State took 778 people with high
blood pressure that was not under control.[^6] After a year
it was under control in 31% of those with usual care. With a home device,
training on the patient website and advice to send numbers to their doctor it
was 36%, a difference that could easily be chance. When a pharmacist also
followed them through the website and worked on a plan with them, it was 56%.
That group got more attention in general.

{{% lectures/takeaway %}}

Before a device sends its first number, write down who reads it, by when, and
what happens if nobody does.

{{% /lectures/takeaway %}}

And tell the patient on the screen: nobody reads this at night, and if you feel
ill, ring this number.

## Is anybody better for it?

A review in 2020 gathered 20 trials with 17,387 people, in which chance decided
who was given access to their records.[^7] In the diabetes trials, HbA1c, a
blood test that sums up recent sugar levels, fell by 0.3 percentage points more,
with plausible values from 0.1 to 0.5 (a 95% confidence interval). Blood
pressure hardly moved. The few studies of safety with medicines pointed the right
way. No trial measured whether care reached people more fairly.

The authors conclude that access can help, and ask for better studies. Only half
of the trials were at low risk of bias, and in every one access came with
extras such as messages, reminders or teaching. Promise the ministry something modest.

{{% lectures/deeper %}}
Why the sugar result may look better than it is
<!--slot-->

The HbA1c figure pools six trials with 950 people. Small trials with
disappointing results are often never published. When they are missing, a plot of
effect against precision leans to one side, and the authors saw such a lean. The
gain stayed when they kept only the better trials. The small gain in the upper
blood pressure number, 1.4 mm Hg, lost its statistical support in that same
step.

{{% /lectures/deeper %}}

## Before the door opens

With a portal for each hospital, a patient seen at two gets two passwords and two
lists of medicines that disagree. One door needs a shared way
to say [who is who](/lectures/digital-health/architecture/). It also
gives a thief one door to work on, so it must be
[guarded as such](/lectures/digital-health/security/).

On Monday, settle these on one page.

- What appears in the portal, and when.
- Who answers "this is wrong", and by which date.
- Who may act for whom, and how that ends.
- Who reads numbers from home, and what patients are told about nights.
- How somebody with no telephone gets the same record.

The doctor looks again at the countries. "In Finland eight in ten had
looked. And the other two?" Some had nothing new to read. Some, perhaps, could not get
in, and no list of portal users will show them. They are the subject of
[Who Is Left Outside?](/lectures/digital-health/divide/).

[^1]: Eurostat. Individuals: internet activities (isoc_ci_ac_i),
    accessing personal health records online, 2020 and 2022, fetched December
    2026. <https://ec.europa.eu/eurostat/databrowser/view/isoc_ci_ac_i/>. The
    survey is described at
    <https://ec.europa.eu/eurostat/cache/metadata/en/isoc_i_esms.htm>

[^2]: Delbanco T, Walker J, Bell SK, et al. (2012). Inviting patients to
    read their doctors' notes: a quasi-experimental study and a look ahead.
    *Annals of Internal Medicine*.
    <https://doi.org/10.7326/0003-4819-157-7-201210020-00002>

[^3]: Bell SK, Delbanco T, Elmore JG, et al. (2020). Frequency and types of
    patient-reported errors in electronic health record ambulatory care notes.
    *JAMA Network Open*.
    <https://doi.org/10.1001/jamanetworkopen.2020.5867>

[^4]: Steitz BD, Turer RW, Lin CT, et al. (2023). Perspectives of patients
    about immediate access to test results through an online patient portal.
    *JAMA Network Open*. <https://doi.org/10.1001/jamanetworkopen.2023.3572>

[^5]: Ip W, Yang S, Parker J, et al. (2021). Assessment of prevalence of
    adolescent patient portal account access by guardians. *JAMA Network Open*.
    <https://doi.org/10.1001/jamanetworkopen.2021.24733>

[^6]: Green BB, Cook AJ, Ralston JD, et al. (2008). Effectiveness of home
    blood pressure monitoring, Web communication, and pharmacist care on
    hypertension control: a randomized controlled trial. *JAMA*.
    <https://doi.org/10.1001/jama.299.24.2857>

[^7]: Neves AL, Freise L, Laranjo L, et al. (2020). Impact of providing
    patients access to electronic health records on quality and safety of care: a
    systematic review and meta-analysis. *BMJ Quality & Safety*.
    <https://doi.org/10.1136/bmjqs-2019-010581>
