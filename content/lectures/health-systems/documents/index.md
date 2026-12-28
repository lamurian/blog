---
title: What the Paper Says
description: >-
  A report says that nine in ten health centres visit people at home, and a
  nurse laughs. With thirty invented extracts we choose whom to hear, label
  their sentences by hand, let a second reader disagree, and ask what words can
  show and what they cannot.
date: 2024-10-12T00:00:00.000Z
weight: 100
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/documents/
  - /lectures/health-system/documents/slide/
params:
  kind: lecture
---


"Nine in ten health centres carry out home visits." So says the report to the ministry.
A nurse at one of the far health centres reads it and laughs. "On Tuesdays I go. The other days the queue wins."

It is after the summer's break. The ministry has
[telephoned about high blood pressure](/lectures/health-systems/whole/) with
US\$ 60,000 a year, invented, as are the prices. One of the four ways to spend it
is nurses and volunteers who visit people at home, in our simulated district of
96 villages. On the adviser's wall is
[the map of who wants what](/lectures/health-systems/actors/), made of what
people told us.

"One nurse laughing is not a finding," says the adviser. "Neither is one line in
a report," says the health officer, and asks whether reading and listening can
be done so that a stranger could check the work.

We have 30 **invented** extracts from its papers and people, typed by
hand and evidence about nothing.

{{% lectures/code %}}

``` r
d <- read.csv("../files/documents.csv") # invented extracts
said <- function(i) d$text[i]
same <- d$reader_a == d$reader_b
```

{{% /lectures/code %}}

## What a form would miss

The director would send each health centre a form. "Do you carry out home
visits, yes or no?" An official in our pile sees the trouble. "If the numbers are bad we are asked why. So the numbers are good."

The form does not say whether "yes" means a visit a week or one last spring. To
learn what people mean, and why, we need their words. Research that takes words
as its data is called **qualitative**. It turns up what we did not know to ask,
and it is poor at saying how often something happens across a district.

## Draw a line, then choose who speaks

Our subject is home visits for high blood pressure in this district, 2021 to
2023. One thing studied closely where it happens, through several sources and
inside a boundary set in advance, is a **case study**.[^1]

Then choose whom to read and hear. A draw by lot from the whole district would
hand us hardly a nurse and no official. So we pick on purpose, to get people who
see the visits from different places. This is **purposive sampling**.

{{% lectures/table %}}
<div class="table-scroll">

| Source                               | Extracts |
|:-------------------------------------|---------:|
| Plan, law, letter, minutes           |        9 |
| Report, newspaper, food makers       |        6 |
| Nurses, volunteers, heads of centres |        9 |
| Officials, patients                  |        6 |

</div>
<!--slot-->
Whom we chose. Invented extracts.
{{% /lectures/table %}}

We also ask who is missing. We spoke to no village head, and a real study would
go back for one.

{{% lectures/code %}}

``` r
group <- cut(match(d$kind, c("plan", "law", "letter", "minutes",
  "report", "article", "statement", "interview")),
  c(0, 4, 7, 8), c("papers", "public", "interview"))
workers <- grepl("nurse|volunteer|head of", d$source)
who <- c(
  "Plan, law, letter, minutes" = sum(group == "papers"),
  "Report, newspaper, food makers" = sum(group == "public"),
  "Nurses, volunteers, heads of centres" = sum(workers),
  "Officials, patients" = sum(group == "interview" & !workers))
cbind(extracts = who)
```

                                         extracts
    Plan, law, letter, minutes                  9
    Report, newspaper, food makers              6
    Nurses, volunteers, heads of centres        9
    Officials, patients                         6

{{% /lectures/code %}}

## Ask each paper the same questions

Every paper was made by somebody for somebody. Dalglish
and colleagues offer a routine called **READ**: ready your materials, extract
data, analyse the data, distil your findings.[^2] It is a way of doing
**document analysis**. Documents, they write, are "not mere records of social
life, but integral parts of it".

So we ask of each one what it is for, who will read it and under what
circumstances it was made. The report goes to the ministry from a province that
is judged by what it says. That does not make "nine in ten" false, but we read it
knowing that.

## Give every sentence a label

We remember the vivid sentences. To give the dull ones the same hearing, we put
a short label on each. The label is a **code**, and the list of labels with
their meanings is the **code book**. Ours came from our questions and a first
reading.

{{% lectures/table %}}
<div class="table-scroll">

| Code     | The extract is about                      |
|:---------|:------------------------------------------|
| Promise  | what will be done, or is said to be done  |
| Money    | what things cost and who pays             |
| Staff    | who does the work, and their time         |
| Power    | who decides, and who can stop it          |
| Trust    | whether people or figures can be believed |
| Fairness | who gets less, or is left out             |
| Blame    | whose fault it is                         |

</div>
<!--slot-->
The first code book. One extract gets one code.
{{% /lectures/table %}}
{{% lectures/walkthrough id="1" %}}
What code does each of four sentences get?
<!--slot-->

1.  The law says, "No line is included for home visits."

    money

2.  A nurse says, "I have a plan on the wall and nobody to send."

    staff

3.  The newspaper says, "Province to visit every patient at home."

    promise

4.  The committee's minutes say, "The village heads were not invited."

    power, or fairness?

{{% lectures/result %}}

Three were easy. The fourth can be read two ways, and our code book does not say
which.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

One reader alone would simply choose, and never notice.

## Hand the pile to somebody else

The adviser labels all 30. Then the health officer does the same,
without looking.

{{% lectures/walkthrough id="2" %}}
How often did the two readers agree?
<!--slot-->

1.  Of 30 extracts, count those with two different labels.

    8

2.  The rest got the same label.

    30 − 8 = 22

3.  Divide by all of them.

    22 / 30 = 73 in 100

{{% lectures/result %}}

They agree on 22 of 30 extracts.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
table(same)
```

    same
    FALSE  TRUE 
        8    22 

``` r
round(100 * mean(same))
```

    [1] 73

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

**Kappa**, which allows for agreement by luck, is explained in
[Ask Again Tomorrow](/lectures/psychological-statistics/reliability/). More useful here is
where the two readers part.

<figure id="fig-parts">
<img src="figures/fig-parts-1.svg" alt="Horizontal bars for seven codes. Extracts given the code by both readers, then by only one: promise 5 and 1; money 5 and 3; staff 4 and 0; power 3 and 4; trust 3 and 2; fairness 1 and 4; blame 1 and 2." loading="lazy">
<figcaption>Figure 1: Where two readers part. For each code, the extracts that both gave it and those that only one of them did. Invented extracts.</figcaption>
</figure>

<a href="#fig-parts" class="quarto-xref">Figure 1</a> shows that staff never caused trouble. The two readers agreed on
fairness only once, and on blame only once. So they sit down together.

A patient had said, "The visit is free. The bus is not." The adviser wrote
fairness and the health officer money. "It is both," says the doctor. So the
first new rule lets a sentence that says two things have two codes.

A head of centre had said, "I report that visits are done. Some are." The adviser wrote trust. The health
officer wrote promise, because the sentence says visits are done. "Read to the
end," says the adviser. We agree to code what the speaker says about a claim,
whatever the claim quoted inside it.

A patient again: "They tell me to eat less salt. I buy what there is." The adviser wrote blame and the health officer
fairness. "The words speak of what is in the shop," says the health officer.
"Who is blamed?" The adviser gives way, and blame is kept for words that say who
is at fault.

Each quarrel showed a hole in the code book, which is why we wanted a second
reader. The new rules should be tried on fresh extracts.
Labelling the same ones again, after the talk, would only flatter us.

The tempting mistake now is to read agreement as truth. Both readers coded the
report's "nine in ten" as a promise. Neither knows whether it is right.

{{% lectures/deeper %}}
Kappa for our two readers
<!--slot-->

If each reader had handed out the codes blindly, in the same numbers, they would
still agree on about 16 extracts in 100. Kappa is
0.68. One figure for the whole code book can hide a poor
code among good ones, which is why <a href="#fig-parts" class="quarto-xref">Figure 1</a> goes code by code. With so few
extracts in each, none of these counts is precise.

O'Connor and Joffe note that the talk between readers is often worth more than
the final score.[^3]

Our first rule, one code for each extract, is also a choice. It is tidy to
count and it forces readers to throw meaning away.

{{% lectures/code %}}

``` r
luck <- sum(by_code$first * by_code$second) / nrow(d)^2
kappa <- (mean(same) - luck) / (1 - luck)
round(c(agree = mean(same), luck = luck, kappa = kappa), 2)
```

    agree  luck kappa 
     0.73  0.16  0.68 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
by_code <- data.frame(code = codes,
  first = as.vector(table(factor(d$reader_a, codes))),
  second = as.vector(table(factor(d$reader_b, codes))),
  both = as.vector(table(factor(d$reader_a[same], codes))))
by_code$one <- by_code$first + by_code$second - 2 * by_code$both
by_code
```

          code first second both one
    1  promise     5      6    5   1
    2    money     6      7    5   3
    3    staff     4      4    4   0
    4    power     5      5    3   4
    5    trust     4      4    3   2
    6 fairness     3      3    1   4
    7    blame     3      1    1   2

``` r
library(ggplot2)
bars <- data.frame(
  code = factor(rep(codes, 2), rev(codes)),
  who = factor(rep(c("Both readers", "Only one"), each = 7),
               c("Both readers", "Only one")),
  n = c(by_code$both, by_code$one))
ggplot(bars, aes(n, code, fill = who)) +
  geom_col(width = 0.7, position = position_stack(reverse = TRUE)) +
  scale_fill_manual(values = c("#0f7981", "#d08a3c")) +
  labs(x = "Extracts", y = NULL, fill = NULL)
```

{{% lectures/then %}}
Kappa for our two readers
{{% /lectures/then %}}
{{% /lectures/code %}}

## A label is not yet a finding

Many reports stop at a count. Look inside the code for money. The plan says
"Costs will be met from existing budgets." A volunteer says "I pay for my own petrol." Both get the label money. The plan
says that nothing new is needed, and the volunteer's words show who pays.

So we lay extracts side by side. The plan says "Every health centre will visit patients at home." The law has no line
for that, the nurse has nobody to send, and the volunteer buys the petrol.
Together they say that **visits are promised, and nobody is given the means to
make them**. An idea that runs across the codes and says something a person
could dispute is a **theme**. Counting codes helps us find our way about. The
analysis lies in saying what the sentences mean together, and what would show
that we are wrong.

## Set the sources side by side

"Who says what?" asks the adviser. <a href="#fig-sources" class="quarto-xref">Figure 2</a> splits the papers into those
written to be announced and those written to be filed.

<figure id="fig-sources">
<img src="figures/fig-sources-1.svg" alt="Three panels of dots, one row for each code. Announced: promise 5, money 1, staff 0, power 1, trust 0, fairness 0, blame 2. On file: promise 0, money 3, staff 1, power 2, trust 0, fairness 0, blame 0. Spoken: promise 0, money 2, staff 3, power 2, trust 4, fairness 3, blame 1." loading="lazy">
<figcaption>Figure 2: One dot, one invented extract, with the adviser’s code. Announced: plan, newspaper, report, food makers. On file: law, letter, minutes.</figcaption>
</figure>

Of the 9 announced extracts,
5 are promises. In the 15 from
interviews there is
none. On
file, 3 of 6 are about money:
the law has no line for visits, and the finance office will not commit.

We expected the people who do the work to speak of staff and money. Among the
9 extracts from nurses, volunteers and heads of centres, staff
comes 3 times, money 1 and trust
3. So staff come up often, and money hardly at all.

We chose these sentences and split the papers after seeing the codes, so treat
the pattern as an idea to test.

{{% lectures/deeper %}}
With the second reader's codes
<!--slot-->

The second reader changes the picture a little. With the health officer's codes,
1 promise turns up in the interviews, and money on
file drops to 2 of 6.

{{% /lectures/deeper %}}

Now put side by side what bears on "nine in ten".

{{% lectures/table %}}
<div class="table-scroll">

| Source         | In short                      |
|:---------------|:------------------------------|
| Report         | Nine in ten centres visit     |
| Law            | No line for visits            |
| Nurse          | Visits on Tuesdays only       |
| Head of centre | Some reported visits are done |
| Official       | The numbers come out good     |

</div>
<!--slot-->
Five invented sources on one question.
{{% /lectures/table %}}

Setting sources against each other is **triangulation**, and it is no vote. The report and the nurse could both
be right, if one visit in a year is enough for a centre to count. We cannot say
that nine in ten is false. We can say that nobody
has told us what it counts, and that there is pressure to make it look good. To
settle it, we would check some visit books and ask at the doors.

{{% lectures/code %}}

``` r
public <- c("plan", "article", "report", "statement")
d$place <- factor(ifelse(d$kind %in% public, "Announced",
  ifelse(d$kind == "interview", "Spoken", "On file")),
  c("Announced", "On file", "Spoken"))
of <- table(factor(d$reader_a, codes), d$place)
of
```

              
               Announced On file Spoken
      promise          5       0      0
      money            1       3      2
      staff            0       1      3
      power            1       2      2
      trust            0       0      4
      fairness         0       0      3
      blame            2       0      1

``` r
of_b <- table(factor(d$reader_b, codes), d$place)
of_w <- table(factor(d$reader_a[workers], codes))
cbind(workers = of_w)
```

             workers
    promise        0
    money          1
    staff          3
    power          1
    trust          3
    fairness       1
    blame          0

``` r
dots <- data.frame(code = factor(d$reader_a, rev(codes)),
                   place = d$place)
dots$nth <- ave(seq_len(nrow(dots)), dots$code, dots$place,
                FUN = seq_along)
ggplot(dots, aes(nth, code)) +
  geom_point(size = 3.5) +
  facet_wrap(~place) +
  scale_x_continuous(limits = c(0.6, 5.4), breaks = NULL) +
  labs(x = NULL, y = NULL) +
  theme(panel.spacing = grid::unit(8, "pt"),
        panel.background = element_rect(fill = NA,
                                        colour = "#dadbdb"))
```

{{% /lectures/code %}}

## Look for the sentence that spoils it

We look for trouble. An official says,
"The money came in October and had to be spent by December." So money does come.
[It comes late](/lectures/health-systems/money/) and must be gone by December,
which is no way to pay a salary. The theme shrinks to say that nobody is given
means **that last the year**.

A volunteer says, "People open the door for me because they know my mother." Here something works that no budget bought, and
it stays in the report. Hunting for what does not fit, and then changing the
idea or saying what it fails to cover, is **negative case analysis**.

{{% lectures/takeaway %}}

Two readers agreed on 22 of 30 invented extracts. Visits are
promised, and nobody is given means that last the year.

{{% /lectures/takeaway %}}

## Say who is reading

Our two readers are officials, and officials wrote the plan and the report. Both
readers also like the idea of visits. A head of centre who tells them "some are"
may trust them. Another may have told them what the office likes to hear.

So the write-up says who collected and coded the words, what they are to the
people they heard, and what they hoped to find. This is **reflexivity**. The
tilt stays, but a reader who knows of it can allow for it.

## When have we heard enough?

"Can we stop at 30?" asks the director. A common rule is to stop when
new material brings nothing new, called **saturation**. Read our file from the
top and all seven codes have appeared by extract
17. Read it from the bottom and they have all
appeared after 12. The stopping point moves
with the order.

No rule about labels speaks for people never asked, and we have asked no village
head. Saunders and colleagues call saturation essentially "a predictive statement
about the unobserved based on the observed".[^4] So we say where we
stopped, and why.

{{% lectures/deeper %}}
Which saturation?
<!--slot-->

Saunders and colleagues find that the one word covers at least four ideas. In
**theoretical** saturation, the categories of a theory being built are
developed enough. In **inductive thematic** saturation, no new codes or themes
are emerging. In **a priori thematic** saturation, codes or themes fixed
beforehand have enough examples. In **data** saturation, new material repeats
what earlier material said.

Our count of first appearances is closest to the second, and a weak form of it:
the seven codes were settled after a first reading, so no eighth had much chance.

{{% /lectures/deeper %}}

## A small place knows who spoke

A head of centre says "Two of my nurses left and one post is still empty." A
head of centre says "I report that visits are done. Some are." Suppose it is the same one of the eight. No name is
printed, yet whoever knows which centre lost two nurses now knows who admits
that some reported visits were not made. In a small place, taking out names is
only a start.[^5]

Before people talk, we tell them who will read it and that they may refuse or
stop. That is **consent**. Before printing, we ask of each quotation whom it
could give away. These two can stand side by side here only because nobody ever
said them.

{{% lectures/deeper %}}
Checking the quality of the work
<!--slot-->

Mays and Pope suggest seeing triangulation mainly as a way of covering more
ground, and less as a test of truth.[^6]

Lists of what a report should tell help a reader check the method. COREQ has 32
items for interviews and group discussions,[^7] and SRQR has 21 items for
qualitative research more widely.[^8] A study can have every item and still
be poor.

{{% /lectures/deeper %}}

The director reads the draft. "So what did we find? One sentence."

"Visits to people at home are promised," says the adviser, "and nobody is given
means that last the year to make them."

"Says who?" asks the health officer, and turns over the 30 extracts. "Not one
village head."

[^1]: Crowe S, Cresswell K, Robertson A, Huby G, Avery A, Sheikh A. The case
    study approach. *BMC Medical Research Methodology*. 2011;11:100.
    <https://doi.org/10.1186/1471-2288-11-100>

[^2]: Dalglish SL, Khalid H, McMahon SA. Document analysis in health
    policy research: the READ approach. *Health Policy and Planning*.
    2020;35(10):1424-1431. <https://doi.org/10.1093/heapol/czaa064>

[^3]: O'Connor C, Joffe H. Intercoder reliability in qualitative research:
    debates and practical guidelines. *International Journal of Qualitative
    Methods*. 2020;19. <https://doi.org/10.1177/1609406919899220>

[^4]: Saunders B, Sim J, Kingstone T and others. Saturation in
    qualitative research: exploring its conceptualization and
    operationalization. *Quality & Quantity*. 2018;52:1893-1907.
    <https://doi.org/10.1007/s11135-017-0574-8>

[^5]: Saunders B, Kitzinger J, Kitzinger C. Anonymising interview data:
    challenges and compromise in practice. *Qualitative Research*.
    2015;15(5):616-632. <https://doi.org/10.1177/1468794114550439>

[^6]: Mays N, Pope C. Assessing quality in qualitative research. *BMJ*.
    2000;320:50-52. <https://doi.org/10.1136/bmj.320.7226.50>

[^7]: Tong A, Sainsbury P, Craig J. Consolidated criteria for reporting
    qualitative research (COREQ): a 32-item checklist for interviews and focus
    groups. *International Journal for Quality in Health Care*.
    2007;19(6):349-357. <https://doi.org/10.1093/intqhc/mzm042>

[^8]: O'Brien BC, Harris IB, Beckman TJ, Reed DA, Cook DA. Standards for
    reporting qualitative research: a synthesis of recommendations. *Academic
    Medicine*. 2014;89(9):1245-1251.
    <https://doi.org/10.1097/ACM.0000000000000388>
