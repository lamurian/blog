---
title: The Drawer Called Other
description: >-
  A form has one box for a diagnosis and a patient has three illnesses. A
  classification such as ICD-10 puts every case in exactly one drawer so that
  cases can be counted, and which drawer depends on who counts, why, and when.
date: 2023-05-20T00:00:00.000Z
weight: 100
tags:
  - classification
  - icd
  - interoperability
  - r
params:
  kind: lecture
---


The other town has sent a form with one empty box, **main diagnosis, ICD-10
code**.

You look after the numbers at a heart clinic, and the form is about [the patient
who fell ill over there](/lectures/interoperability/information/), the first row
of our folder of 303 real patients seen in Cleveland in the 1980s. The form and
the telephone call belong to our story, and his row is a real one.

"Which code?" says the doctor. The director, who runs the clinic and watches its
money, is passing with a budget in one hand. "Which one pays?" The records
officer, who is in charge of our
files, says that those two questions may
not have the same answer.

For our patient the sheet holds one complaint, typical angina.[^1] Most
people are less tidy than that. So the records officer lays on the desk a chart
made up for the purpose. A woman comes to the clinic because she is always
thirsty. She has diabetes, high blood pressure and angina, which is chest pain
from a heart muscle that gets too little blood. There are three illnesses and
one box, and somebody has to decide which of them goes in it.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# chest pain: 0 none, 1 atypical, 2 non-anginal, 3 typical angina
kinds <- c("no chest pain", "atypical angina",
           "non-anginal pain", "typical angina")
first_pain <- kinds[heart$cp[1] + 1]
first_pain
```

    [1] "typical angina"

{{% /lectures/code %}}

## Writing everything down does not add up

A first idea is to refuse the choice, write all three and count every illness.
We let the computer make up 200 visits to a clinic, so nobody in them exists.
Each chart has a reason for the visit, and sometimes other illnesses too.

This count is useful. High blood pressure is on 119 charts and
diabetes on 85. It cannot say what part of the clinic's work
goes to each illness: there are 320 ticks and only 200 visits.
To compare parts with a whole, every case has to be counted once.

{{% lectures/code %}}

``` r
set.seed(2023) # simulated charts: nobody in them exists
n <- 200
illness <- c("Angina", "Type 2 diabetes",
             "High blood pressure", "Depression")
reason <- sample(1:4, n, replace = TRUE,
                 prob = c(0.15, 0.30, 0.40, 0.15))
others <- c(0.20, 0.20, 0.35, 0.10)
chart <- sapply(others, function(p) runif(n) < p)
chart[cbind(1:n, reason)] <- TRUE # the reason is on the chart
colnames(chart) <- illness
```

``` r
colSums(chart)
```

                 Angina     Type 2 diabetes High blood pressure          Depression 
                     63                  85                 119                  53 

``` r
sum(chart)
```

    [1] 320

{{% /lectures/code %}}

## A chest where everything has one place

Picture a chest of drawers. Each visit is a card. Every card goes into a drawer,
and no card goes into two, so the counts add up to the number of visits. Such a
chest is called a **classification**.

The two rules have a price. A drawer for everything that can go wrong with a
person would make a chest as long as a street, so rare things share a drawer
marked **other**. Some cards do not say enough, so there is a drawer marked
**unspecified**. Both look lazy. Without them a card is left on the table.

The chest that much of the world shares is the International Classification of
Diseases (ICD), kept by the World Health Organization (WHO). In its tenth
revision, **ICD-10**, a code is the address of a drawer inside drawers. Its
manual says that leftover drawers must exist, and that as few conditions as
possible should end up in them.[^2]

{{% lectures/walkthrough id="1" %}}
Which drawer takes a card that says only typical angina?
<!--slot-->

1.  Start wide. Chapter IX is for diseases of the heart and blood vessels. Its
    codes run from I00 to I99.

2.  Inside it, the block from I20 to I25 holds the diseases in which the heart
    muscle gets too little blood.

3.  Inside that, the three characters **I20** mean angina.

4.  The digit after the point picks the last drawer. Its neighbours are for
    angina that is getting worse, angina from a cramp of an artery, and other
    named forms. Our card says none of these, so it goes to **.9**, unspecified.

{{% lectures/result %}}

The code is I20.9, "angina pectoris, unspecified". Angina pectoris is the Latin
name for this chest pain.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
terms <- read.csv("../files/terms.csv", colClasses = "character")
icd <- terms[terms$system == "icd10", c("code", "display")]
icd$display[icd$code == "I20.9"]
```

    [1] "Angina pectoris, unspecified"

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Read from left to right, the code goes from wide to narrow (<a href="#fig-address" class="quarto-xref">Figure 1</a>). To count the angina drawers together, take every code that begins
with I20.

<figure id="fig-address">
<img src="figures/fig-address-1.svg" alt="Four boxes, each set a little further to the right than the one above. Chapter IX, I00 to I99, diseases of the circulatory system. Block I20 to I25, ischaemic heart diseases. Category I20, angina pectoris. Subcategory I20.9, angina pectoris, unspecified." loading="lazy">
<figcaption>Figure 1: An ICD-10 code works like an address, each step a smaller drawer inside the one before.</figcaption>
</figure>
{{% lectures/deeper %}}
Rules written on the drawers, and our list of codes
<!--slot-->

A drawer's title is not its whole rule. ICD-10 writes notes on many of them: what
belongs here, and what must go elsewhere. A heart attack counts as acute for four
weeks (28 days) from its start. After that the same damaged heart is filed under
chronic disease, so the calendar can move a card with nothing new on it. The
manual also keeps the codes from U00 to U49 empty, for new diseases that nobody
has met yet.

These are the ICD-10 codes on the list that this course uses. One of them, Z82.4,
is a drawer for a disease that somebody *else* in the family had, which matters
in [Not Her, Her Mother](/lectures/interoperability/context/).

{{% lectures/table %}}
<div class="table-scroll">

| Code | Title |
|:-----|:-----------------------------------------------------------------|
| I20.9 | Angina pectoris, unspecified |
| I21 | Acute myocardial infarction |
| I21.9 | Acute myocardial infarction, unspecified |
| I25.1 | Atherosclerotic heart disease |
| I25.9 | Chronic ischaemic heart disease, unspecified |
| I10 | Essential (primary) hypertension |
| I51.9 | Heart disease, unspecified |
| R07.4 | Chest pain, unspecified |
| Z82.4 | Family history of ischaemic heart disease and other diseases of the circulatory system |
| A09 | Other gastroenteritis and colitis of infectious and unspecified origin |
| A97 | Dengue |
| B05 | Measles |
| E11 | Type 2 diabetes mellitus |
| F32 | Depressive episode |

</div>
<!--slot-->
ICD-10 codes on our list, version of 2019.
{{% /lectures/table %}}
{{% lectures/code %}}

``` r
nrow(icd)
```

    [1] 14

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
address <- data.frame(
  row = 4:1, left = c(0, 0.6, 1.2, 1.8),
  label = c(
    "Chapter IX: I00 to I99\nDiseases of the circulatory system",
    "Block: I20 to I25\nIschaemic heart diseases",
    "Category: I20\nAngina pectoris",
    "Subcategory: I20.9\nAngina pectoris, unspecified"))
ggplot(address) +
  geom_rect(aes(xmin = left, xmax = 10,
                ymin = row - 0.44, ymax = row + 0.44),
            fill = "#0f7981", alpha = 0.12, colour = "#0f7981") +
  geom_text(aes(x = left + 0.25, y = row, label = label),
            hjust = 0, lineheight = 0.95) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
Rules written on the drawers, and our list of codes
{{% /lectures/then %}}
{{% /lectures/code %}}

## The drawers somebody already counted

In the United States each death certificate is turned into ICD-10 codes. A death
often has several conditions behind it. To be counted once, it is given one
**underlying cause**: broadly, the illness or injury that started the chain of
events leading to death.

Our file has the deaths of each week from 2014, published by the Centers for
Disease Control and Prevention (CDC).[^3] Counts from 2020 on are
**provisional** (they may still be corrected), and the last weeks were still
arriving, so we stop at the end of 2022. Behind every number are people who
died. The file has only a few columns, and each is a sum over many drawers.

{{% lectures/table %}}
<div class="table-scroll">

| Column                  | ICD-10 codes                        |
|:------------------------|:------------------------------------|
| Heart disease           | I00 to I09, I11, I13, I20 to I51    |
| Stroke                  | I60 to I69                          |
| Cancer                  | C00 to C97                          |
| Influenza and pneumonia | J09 to J18 (J10 to J18 before 2020) |
| COVID-19                | U07.1                               |

</div>
<!--slot-->
What each column of the file holds, as the CDC labels it.
{{% /lectures/table %}}

Somebody decided these borders. "Influenza" includes pneumonia, which has many
other causes. "Heart disease" leaves out high blood pressure when no heart
disease is named with it (code I10).

{{% lectures/keynumber %}}
49%
<!--slot-->

of the deaths of 2019 are in none of the named columns.

{{% /lectures/keynumber %}}

We made that drawer ourselves, by subtraction. The CDC's full table shows some
of it, such as diabetes, in columns of its own. Our file left those out, so our
largest drawer is "other", by somebody's choice.

{{% lectures/code %}}

``` r
w <- read.csv("../../data/weekly-deaths.csv")
w <- w[w$year <= 2022, ] # later weeks were still arriving
named <- w$heart + w$stroke + w$cancer + w$influenza + w$covid
w$rest <- w$all - named
before <- w[w$year == 2019, ]
sum(before$rest) / sum(before$all)
```

    [1] 0.4890794

{{% /lectures/code %}}

## A new drawer in 2020

In 2020 a disease arrived that had no drawer. ICD-10 had kept some empty ones
under the letter U, and COVID-19 was given U07.1. <a href="#fig-weeks" class="quarto-xref">Figure 2</a> shows what followed.

<figure id="fig-weeks">
<img src="figures/fig-weeks-1.svg" alt="Six small line charts of weekly deaths. Heart disease stays near 13,000 with winter rises and runs somewhat higher from 2020. Stroke creeps up from about 2,900 to 3,200. Cancer is flat near 11,500. Influenza and pneumonia rises each winter, to about 3,000 in early 2018. COVID-19 is zero until spring 2020, then comes in waves, the highest about 24,000 at the start of 2021. All other causes, the largest, lies near 27,000 before 2020 and higher after." loading="lazy">
<figcaption>Figure 2: Deaths in the United States by week, 2018 to 2022, one panel for each drawer of the file and one for the rest. Each panel has its own scale, from zero. A dashed line marks the start of 2020; counts from then on are provisional.</figcaption>
</figure>

The new drawer fills fast, and some old ones run higher than before. Since 2020
had 53 weeks in this calendar and 2019 had 52, we compare the average week.

{{% lectures/table %}}
<div class="table-scroll">

| Deaths in an average week |   2019 |   2020 |
|:--------------------------|-------:|-------:|
| All deaths                | 54,730 | 64,921 |
| COVID-19                  |      0 |  6,761 |
| Heart disease             | 12,633 | 13,374 |
| Stroke                    |  2,876 |  3,071 |
| Cancer                    | 11,502 | 11,534 |
| Influenza and pneumonia   |    952 |  1,029 |
| All other                 | 26,767 | 29,152 |

</div>
<!--slot-->
The old drawers moved too, not only the new one.
{{% /lectures/table %}}
{{% lectures/walkthrough id="2" %}}
How much of the rise in 2020 is in the new drawer?
<!--slot-->

1.  Take the rise of all deaths in an average week.

    64,921 - 54,730 = 10,191

2.  The new drawer held nothing in 2019, so all of it is rise.

    6,761 in an average week of 2020

3.  Set the one against the other.

    6,761 / 10,191 =
    0.66

{{% lectures/result %}}

About 66 in 100 of the added deaths in an
average week are in the COVID-19 drawer. The other
34 in 100 are in drawers that existed
before.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

This compares two years. It does not show what caused the difference. A growing,
ageing population has more deaths anyway, though from 2018 to 2019 the average
week rose by only 268 deaths. The
file cannot say why the heart drawer grew. How many deaths were more than
expected is the subject of [Deaths Nobody Expected](/lectures/time-series/excess/).

{{% lectures/deeper %}}
How one cause is picked from a certificate
<!--slot-->

Why did the heart drawer grow? One can think of care that came too late, or of
infections that nobody recognised. Counts by drawer cannot choose between them.

The doctor who certifies a death writes a chain: what led to what. ICD-10 has
step by step rules for choosing the underlying cause from it, so that two
countries pick the same one. Usually it is the condition that started the chain.
Some rules choose otherwise, for instance when a vague condition was written and
a sharper one stands beside it.

The CDC's table for these years has a second COVID-19 column, which we did not
keep. It counts every certificate that *mentions* the disease, underlying cause
or not. Both counts are right. The second is the larger, and a death can be in it while
its underlying cause sits in the heart drawer or another. Adding it to the other
drawers would count some people twice.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
panels <- c(heart = "Heart disease", stroke = "Stroke",
            cancer = "Cancer", influenza = "Flu, pneumonia",
            covid = "COVID-19", rest = "All other causes")
recent <- w[w$year >= 2018, ]
long <- do.call(rbind, lapply(names(panels), function(k) {
  data.frame(ending = as.Date(recent$ending),
             deaths = recent[[k]], drawer = panels[[k]])
}))
long$drawer <- factor(long$drawer, levels = panels)
ggplot(long, aes(ending, deaths / 1000)) +
  geom_vline(xintercept = as.Date("2020-01-01"),
             linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 0.6) +
  facet_wrap(~drawer, ncol = 2, scales = "free_y") +
  expand_limits(y = 0) +
  scale_x_date(breaks = as.Date(c("2019-01-01", "2021-01-01")),
               date_labels = "%Y") +
  labs(x = NULL, y = "Deaths a week (thousands)")
```

``` r
drawers <- c("all", "covid", "heart", "stroke",
             "cancer", "influenza", "rest")
week19 <- colMeans(before[, drawers])
week20 <- colMeans(w[w$year == 2020, drawers])
change <- week20 - week19
round(cbind(week19, week20, change))
```

              week19 week20 change
    all        54730  64921  10191
    covid          0   6761   6761
    heart      12633  13374    741
    stroke      2876   3071    195
    cancer     11502  11534     33
    influenza    952   1029     77
    rest       26767  29152   2385

{{% /lectures/code %}}

## The same charts, two coders

In a clinic a code is also used for the bill, which brings back the director's
question. ICD-10's manual has a rule for a visit with one box. Write the
condition mainly responsible for the patient's need for care, and if there is
more than one, take the one that used the most resources. A rule with the word
"resources" in it will sooner or later meet a price list.

So we set two coders to work on the same 200 charts. One codes for treatment and
writes the reason for the visit. The other codes for payment, by a rule that we
made up for the exercise, which is to write whichever condition on the chart has
the highest fee. Our fees put angina first, then diabetes, depression and high
blood pressure.

{{% lectures/walkthrough id="3" %}}
Which drawer is the thirsty woman in?
<!--slot-->

1.  Her chart is one of the 200. It names three conditions:
    angina, type 2 diabetes, high blood pressure.

2.  She came because of thirst. The first coder writes diabetes, code E11.

3.  The second coder looks for the highest fee on the chart. That is angina.

{{% lectures/result %}}

The same woman on the same day is one case of diabetes in the first count and
one case of angina, I20.9, in the second.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
her <- which(reason == 2 & chart[, 1] & chart[, 3] &
               !chart[, 4])[1]
illness[chart[her, ]]
```

    [1] "Angina"              "Type 2 diabetes"     "High blood pressure"

``` r
illness[c(care[her], pay[her])]
```

    [1] "Type 2 diabetes" "Angina"         

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Now do this for every chart, and add up the drawers.

<figure id="fig-coders">
<img src="figures/fig-coders-1.svg" alt="Dot chart of four drawers, two dots each. Visits coded for treatment and for payment: Angina 31 and 63; Type 2 diabetes 57 and 63; High blood pressure 81 and 51; Depression 31 and 23." loading="lazy">
<figcaption>Figure 3: Simulated charts and an invented fee rule: 200 visits coded for treatment and for payment. The drawers change and the patients do not.</figcaption>
</figure>

Angina goes from 31 visits to 63, and high
blood pressure from 81 to 51, while the
total stays at 200. The coders chose the same drawer for
74 in 100 charts
([Ask Again Tomorrow](/lectures/psychological-statistics/reliability/) tells how agreement is
measured).

Neither coder wrote anything that was not on the chart, which would be
falsification. Honest work by both can give two different counts. The risk is a
reader who takes the payment count for a count of why people came.

{{% lectures/takeaway %}}

The same 200 visits give 31 cases of angina when coded for
treatment and 63 when coded for payment, so a count by drawer
answers only the question that the drawers were filled for.

{{% /lectures/takeaway %}}

Plain error is another trouble. A review of hospital coding found places for it
all along the way: what the patient manages to say, what the clinician writes,
what the coder can read, and the order in which codes are put.[^4] Studies
from the 1990s reported error rates from 0 to 70 in 100, largely because they
measured different things.

{{% lectures/deeper %}}
Keeping the other illnesses, and when codes are best
<!--slot-->

ICD-10's manual warns that a single condition loses information and recommends,
where it can be done, coding the others too and analysing them as well. So the
ticks at the start of this chapter were no mistake. They answer "who has
diabetes?", and the single box answers "what was this visit mainly for?". Keep
both, and say which one a number came from.

In the simulation each chart got its reason by lot, then each other illness by
its own lot. Real illnesses travel together far more than that, and real fee
rules are longer than one line. The sizes of the shifts above mean nothing
outside this page.

The authors of the review expect codes to be most accurate when the disease is
clearly defined, the doctor is well qualified, the coder is experienced with all
the information, and the code is not new. The manual, for its part, asks the clinician for as
much detail as is known, and for a symptom rather than a "suspected" disease when
nothing was settled.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
price <- c(100, 60, 30, 50) # invented fees, in no currency
care <- reason
pay <- apply(chart, 1, function(has) which.max(price * has))
counts <- data.frame(illness,
                     treatment = tabulate(care, 4),
                     payment = tabulate(pay, 4))
counts
```

                  illness treatment payment
    1              Angina        31      63
    2     Type 2 diabetes        57      63
    3 High blood pressure        81      51
    4          Depression        31      23

``` r
mean(care == pay)
```

    [1] 0.735

{{% lectures/then %}}
Which drawer is the thirsty woman in?
{{% /lectures/then %}}

``` r
counts$drawer <- factor(c("Angina", "Type 2\ndiabetes",
                          "High blood\npressure", "Depression"))
counts$drawer <- factor(counts$drawer,
                        levels = rev(counts$drawer))
two <- data.frame(
  drawer = rep(counts$drawer, 2),
  visits = c(counts$treatment, counts$payment),
  coder = factor(rep(c("For treatment", "For payment"), each = 4),
                 levels = c("For treatment", "For payment")))
two$nudge <- ifelse(two$coder == "For treatment", -1, 2)
ggplot(two, aes(visits, drawer, colour = coder, shape = coder)) +
  geom_segment(data = counts, inherit.aes = FALSE,
               aes(x = treatment, xend = payment,
                   y = drawer, yend = drawer), colour = "#dadbdb",
               linewidth = 2) +
  geom_point(size = 4) +
  geom_text(aes(label = visits, vjust = nudge),
            show.legend = FALSE) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(limits = c(0, 100)) +
  labs(x = "Visits", y = NULL, colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## When the drawers are rebuilt

A count also depends on when the drawers were filled. Sorting the dead into
drawers is old. In late sixteenth century London, parish
clerks with no medical training collected the Bills of Mortality, under about
sixty headings.[^5]

The chest has been rebuilt many times since, because medicine learns, and a line
drawn across the years can break. The United States moved its death statistics
from ICD-9 to ICD-10 in 1999. Researchers coded a large sample of 1996
certificates both ways. For some leading causes, influenza and pneumonia among
them, the jump was substantial.[^6]

The next revision, **ICD-11**, came into effect in January 2022.[^7] It is
built for computers, lets codes be joined to say more, and moves some furniture:
stroke, which ICD-10 keeps with the heart and blood vessels, now lives with the
diseases of the nervous system. Countries move at their own pace. Indonesia's
Ministry of Health, in a circular of May 2023, names ICD-10.

{{% lectures/deeper %}}
What ICD-11 does differently
<!--slot-->

ICD-11 was adopted in 2019. Behind it lies a large network of entries with their
names and synonyms, called the Foundation, where one disease may have several
parents. The list used for statistics is cut from it, and there every case has
one place again, with "other" and "unspecified" drawers to keep the totals whole.
Stroke keeps a pointer in the circulatory chapter for those who look there.

Codes can be clustered: a main code, plus others for such things as how severe it
is or which side of the body. A single code is still enough for a basic count,
and the designers set out to keep ICD-11 data comparable with ICD-10
data.

{{% /lectures/deeper %}}

Our own file has a small break of this kind. The CDC labels the influenza column
J10 to J18 up to 2019 and J09 to J18 from 2020, and we glued the halves
together. Of any two counts, a reader should ask whether the drawers and the rule for
filling them were the same.

## Back to the empty box

The makers of a classification draw the drawers, and a coder fills them by a
rule that depends on what the count is for. So we ask what codes were written for before we count with them. We keep the clinician's words
beside each code, because a bare I20.9 cannot be opened up and coded again under
other rules. We watch how big "other" and "unspecified" are, and we mark changed rules on
the graph.

The unspecified drawer has its enemies. Some would lock it on the screen, so
that nobody takes the lazy way out. Others answer that a person forced to be
precise will pick something precise and wrong. We would leave it open and watch
how full it gets.

The form goes back with I20.9 in its box and the words "typical angina" beside
it. "Fine for counting," says the doctor. "But everybody whose angina was not
described further is in that drawer with him. I asked what the man has."

This code is fit for counting him and too coarse to say what he has, so the
words go along beside it.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. CC BY 4.0. These 303 patients are real;
    we use a widely shared copy with its own column codes.

[^2]: World Health Organization. *International Statistical Classification of
    Diseases and Related Health Problems*, 10th revision, version of 2019:
    [the list of codes](https://icd.who.int/browse10/2019/en) and
    [Volume 2, the instruction manual](https://icd.who.int/browse10/Content/statichtml/ICD10Volume2_en_2019.pdf)
    (sections 2.3 and 2.4 on the drawers, 4.1 on the underlying cause and 4.5 on
    the main condition). Copyright WHO.

[^3]: National Center for Health Statistics. Weekly counts of deaths by state
    and select causes, [2014 to 2019](https://data.cdc.gov/d/3yf8-kanr) and
    [2020 to 2023, provisional](https://data.cdc.gov/d/muzy-jte6). Public domain.
    Our file has the national totals as they stood on 27 September 2023.

[^4]: O'Malley KJ, Cook KF, Price MD, Wildes KR, Hurdle JF, Ashton CM (2005).
    Measuring diagnoses: ICD code accuracy. *Health Services Research*.
    <https://doi.org/10.1111/j.1475-6773.2005.00444.x>

[^5]: Chute CG (2000). Clinical classification and terminology: some history
    and current observations. *Journal of the American Medical Informatics
    Association*. <https://doi.org/10.1136/jamia.2000.0070298>

[^6]: Anderson RN, Rosenberg HM (2003). Disease classification: measuring the
    effect of the Tenth Revision of the International Classification of Diseases
    on cause-of-death data in the United States. *Statistics in Medicine*.
    <https://doi.org/10.1002/sim.1511>

[^7]: Harrison JE, Weber S, Jakob R, Chute CG (2021). ICD-11: an
    international classification of diseases for the twenty-first century. *BMC
    Medical Informatics and Decision Making*.
    <https://doi.org/10.1186/s12911-021-01534-6>. The date it came into effect is
    from [WHO's page on the ICD](https://www.who.int/standards/classifications/classification-of-diseases).
