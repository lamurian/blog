---
title: May We Ask Your Data?
description: >-
  A university asks for the records of a province, and European law says who may
  say yes, to what, and who may say no. A simulated data office and district
  show how long a yes takes and how a number moves when some people stay out.
date: 2025-06-14T00:00:00.000Z
weight: 190
tags:
  - digital-health
  - privacy
  - r
params:
  kind: lecture
---


A university has written to the ministry, and the ministry has sent the letter
on to the heart clinic where you
[look after the numbers](/lectures/digital-health/landscape/). "We would like
your records, for a study of high blood pressure." The doctor asks what the
patients get from it, and the engineer asks where the file goes next.

When a pharmacist abroad asks for one
[traveller's prescription](/lectures/digital-health/borders/), the record is used
for that person's own care, which is **primary use**. This letter wants many
people's records for another purpose, which is **secondary use**.

A European law on both, Regulation (EU) 2025/327, set up the **European Health
Data Space**.[^1] Its chapter on secondary use will apply from 26 March 2029,
with some parts earlier and some later. We read it as published in March 2025,
and this is teaching, not legal advice. Our province is invented and lies in no
country, so the law does not bind it, but we answer the letter as if we followed
it. We also invent its data office, to have something to count.

{{% lectures/code %}}

``` r
permits <- read.csv("../files/permits.csv", na.strings = "")
for (v in c("received", "complete", "decided", "opened"))
  permits[[v]] <- as.Date(permits[[v]])
table(permits$decision)
```

      granted   refused withdrawn 
          193        29        18 

``` r
granted <- subset(permits, decision == "granted")
got <- subset(granted, !is.na(opened))     # data in hand
got$total <- as.numeric(got$opened - got$received)
got$completing <- as.numeric(got$complete - got$received)
got$deciding <- as.numeric(got$decided - got$complete)
got$fetching <- as.numeric(got$opened - got$decided)
sapply(got[c("total", "completing", "deciding", "fetching")],
       median)
```

         total completing   deciding   fetching 
         184.5       45.0       49.0       76.0 

``` r
waiting <- subset(granted, is.na(opened))  # still no data
waited <- as.numeric(as.Date("2024-12-31") - waiting$received)
range(waited)
```

    [1] 187 537

``` r
median(c(got$total, waited))               # at least this
```

    [1] 189

{{% /lectures/code %}}

## The letter goes to the wrong desk

Think of a library with a rare manuscript. It has an owner and a reader, and
between them a librarian who checks why the reader has come and watches the
reading room. The law has the same three. A **health data holder** has the
records, and may be a hospital, an insurer, a register or a maker of health apps.
A **health data user** wants to work with them, and is only an applicant until
the yes arrives. In the middle stands the **health data access body**, an office
that each country must set up or name (Article 55). It decides, gets the data
from holders and runs the reading room (Article 57). Holders must hand over what
an approved request needs (Article 60).

So the letter belongs with the access body, and from there it travels like
this (<a href="#fig-road" class="quarto-xref">Figure 1</a>).

<figure id="fig-road">
<img src="figures/fig-road-1.svg" alt="Five boxes from top to bottom, joined by arrows. One, the user applies to the access body. Two, the body checks and issues a permit. Three, holders hand over the data. Four, the user works in a closed computer room. Five, only results without personal data come out." loading="lazy">
<figcaption>Figure 1: The road of a request under the European law. Our drawing.</figcaption>
</figure>
{{% lectures/code %}}

``` r
library(ggplot2)
road <- data.frame(step = 1:5, label = c(
  "1. The user applies\nto the access body",
  "2. The body checks\nand issues a permit",
  "3. Holders hand over\nthe data",
  "4. The user works in a\nclosed computer room",
  "5. Only results without\npersonal data come out"))
ggplot(road, aes(y = step)) +
  geom_rect(aes(xmin = 0, xmax = 1, ymin = step - 0.36,
                ymax = step + 0.36),
            fill = "#e4f0f1", colour = "#0f7981") +
  geom_text(aes(x = 0.5, label = label), lineheight = 0.95) +
  annotate("segment", x = 0.5, xend = 0.5, y = 1:4 + 0.38,
           yend = 1:4 + 0.62, colour = "#161c26",
           arrow = arrow(length = unit(5, "pt"),
                         type = "closed")) +
  scale_y_reverse() +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Some letters get a no

The use must be **necessary** for one of six purposes (Article 53). Three are
public health, policy and rules, and official statistics, and these are kept for
public bodies and those working for them. The others are teaching, improving care
and scientific research that aims to benefit people and serves public health, the
assessment of treatments and technologies, or safety and quality. Research
includes developing products and training programs.

Article 54 bans some uses outright. Nobody may use the data for decisions that
harm a person or a group, for decisions on job offers, or to give somebody worse
terms for insurance, credit or other services. Advertising, marketing, harmful
products such as tobacco or weapons and anything that breaks a country's ethical
rules are banned too. Five invented letters would fare like this.

{{% lectures/table %}}
<div class="table-scroll">

| Who asks, and for what                          | A permit? |
|:------------------------------------------------|:----------|
| A university: what raises blood pressure?       | Possible  |
| The ministry: how many beds next year?          | Possible  |
| A company: train a program to read eye pictures | Possible  |
| An insurer: who should pay more?                | No        |
| A company: who should get our drink adverts?    | No        |

</div>
<!--slot-->
Five invented requests. "Possible" still has conditions to meet.
{{% /lectures/table %}}

## The data stay in the room

A yes is called a **data permit** (Article 68). The body first checks the
purpose, the need for each item, the lawfulness, the applicant's skill and the
safeguards.

Then nothing is posted to anybody. The user works in a **secure processing
environment**, a closed computer room reached over a network (Article 73). Only
people named in the permit get in, every visit is logged, and only results
without personal data come out.

Inside, the data are **anonymous**, with nobody traceable, where that serves the
purpose. Otherwise they are **pseudonymised**, which means that names are swapped
for codes and the user never gets the key (Article 66). Swapping a name for a
code hides less than it seems to, as
[Nobody's Name Is in It](/lectures/interoperability/privacy/) shows.

A common checklist is the **Five Safes**, which began as four at the British
statistics office in 2003.[^2] The law does not use the name; the matching is
ours.

{{% lectures/table %}}
<div class="table-scroll">

| Safe     | The question                   | Articles |
|:---------|:-------------------------------|:---------|
| Projects | Is this a proper use?          | 53, 54   |
| People   | Can we trust the users?        | 68, 73   |
| Settings | Where are the data handled?    | 73       |
| Data     | Any more detail than needed?   | 66       |
| Outputs  | Could a result expose someone? | 61, 73   |

</div>
<!--slot-->
Five questions for any request.
{{% /lectures/table %}}
{{% lectures/deeper %}}
Who is excused, which data, what users owe, and the exception
<!--slot-->

The data to be made available run from health records and insurance claims to
registers of deaths and data from health apps (Article 51).
Single persons and very small businesses are excused from the holder's duties,
unless their country says otherwise (Article 50). A two-room clinic may be one.
Genetic data, data from trials and data on the social, environmental and
behavioural side of health join only on 26 March 2031 (Articles 51 and 105).

Users may not try to find out who anybody is, and must publish what they found,
normally within 18 months of finishing their work (Article 61). Somebody who
needs only figures can send a data request and get anonymous statistics without
entering the room (Article 69). Trying to identify people can bring a fine of up
to 20 million euros, or for a business 4% of worldwide yearly turnover if that
is more (Article 64).

A country **may** also, by its own law, let the records of people who opted out be used after all.
The asker must be a public body with a public health task, or
another body given such tasks or working for a public authority. The purpose must
be public health, policy, statistics, or research for important reasons of public
interest, with no other timely and effective way to get the data, and the law
must carry safeguards (Article 71).

{{% /lectures/deeper %}}

## How long a yes takes

Our **simulated** office granted 193 of the 240
requests it received in 2023 and 2024. By the end of 2024, 15 of
those were still waiting for their data.

{{% lectures/walkthrough id="1" %}}
Where did the days go?
<!--slot-->

For the 178 requests that reached their data we take the **median** of
each stage, the number of days that half took longer than and half less.

1.  Completing the application.

    45 days

2.  Deciding.

    49 days

3.  Getting the data, from the permit to first use.

    76 days

4.  The whole wait, from request to first use. Medians do not add up.

    184.5 days

{{% lectures/result %}}

Deciding, the part that everybody watches, is about a quarter of the wait.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The last number is smaller than the truth.

{{% lectures/keynumber %}}
185 days
<!--slot-->

or more: the wait of half the successful requests at our invented office, of
which deciding took about 49.

{{% /lectures/keynumber %}}

It leaves out the 15 still waiting, and so it leaves out slow ones.
All have already waited longer than that. Count them in, with only the
days so far, and the median of all 193 is at least
189 days. The course on
[survival analysis](/lectures/survival-analysis/) has better tools for waits that have not
ended.

<figure id="fig-wait">
<img src="figures/fig-wait-1.svg" alt="Four horizontal bars, for requests that needed one, two, three, and four or more registers. Each is split into completing the application, deciding and getting the data. The bars grow from about 140 days for one register to about 270 for four or more. Getting the data grows most." loading="lazy">
<figcaption>Figure 2: Simulated office: average days by stage, for requests that reached their data.</figcaption>
</figure>

In <a href="#fig-wait" class="quarto-xref">Figure 2</a>, more registers meant a longer wait. From 2029 the law allows three
months to decide on a complete application, three for holders to deliver and two
for the body to open the data, and some of these can be extended (Articles 60 and
68).

{{% lectures/deeper %}}
More clocks, and fees
<!--slot-->

An applicant told that the application is incomplete has four weeks to complete
it, or no permit is issued. The decision may take three months more when needed,
and so may the holders' delivery. The body may also set a longer time for opening
the data. Public health bodies asking for public health, policy or statistics get
a faster lane: two months to decide, plus one if needed. A permit lasts at most
ten years, extendable once by at most ten, and the data in the room are deleted
within six months of its end (Articles 60 and 68).

The body may charge fees. They must be in proportion to the cost of making the
data available, may include the holder's costs, and may be lower for some users, such as university
researchers. The applicant gets an estimate first, and one who withdraws pays
only costs already run up (Article 62).

In our office 7 of
222 decisions took more than three months, and the
median fee for a permit was 2,760 euros. All simulated.

The law applies in general from 26 March 2027, by which date countries must have
named their access bodies. Most of the chapter on secondary use follows on 26 March
2029, some kinds of data in 2031, and one rule on letting in other countries in
2035 (Article 105).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
stages <- c("completing", "deciding", "fetching")
got$group <- factor(pmin(got$sources, 4), 1:4,
                    c("1", "2", "3", "4+"))
means <- aggregate(got[stages], list(group = got$group), mean)
long <- data.frame(group = means$group,
  stage = factor(rep(stages, each = 4), stages,
                 c("Completing", "Deciding", "Getting data")),
  days = unlist(means[stages]))
ggplot(long, aes(days, group, fill = stage)) +
  geom_col(position = position_stack(reverse = TRUE),
           colour = "white", width = 0.7) +
  geom_text(aes(label = round(days)), colour = "white",
            position = position_stack(vjust = 0.5,
                                      reverse = TRUE)) +
  scale_fill_manual(values = c("#8a4b00", "#161c26", "#0f7981")) +
  scale_y_discrete(limits = rev) +
  labs(x = "Average days", y = "Registers needed", fill = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## What happened in Finland

Finland has had a law of this kind since 2019, with a national permit office,
Findata, so it is the nearest thing to a trial run. Brück and colleagues counted
the permits approved for research on registers.[^3]

{{% lectures/walkthrough id="2" %}}
How far short of the old trend was 2023?
<!--slot-->

1.  They drew the rise of the years before the law forward. For 2023 it gave this
    many new permits.

    586.8

2.  Four university hospitals approved 234. Findata approved 99 more,
    and the authors counted 78.3% of them, as the share belonging to those four.

    234 + 77.5 = 311.5

3.  The shortfall, as a share of what was expected.

    586.8 - 311.5 = 275.3

    275.3 / 586.8 = 46.9%

{{% lectures/result %}}

About 47% fewer permits than the old trend promised.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
expected <- 586.8        # permits, had the old trend gone on
hospitals <- 234         # approved by four university hospitals
national <- 99 * 0.783   # Findata's, the share of those four
short <- expected - hospitals - national
c(short = short, share = short / expected)
```

          short       share 
    275.2830000   0.4691258 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The count is **observational**, since nobody can run Finland twice, and a
pandemic fell in the same years. Finland's law is also a different law from the
European one.

{{% lectures/deeper %}}
The Finnish count, a little closer
<!--slot-->

Researchers complained early. An open link sent round in May 2021 drew 430
answers from clinicians doing research: 64% said costs had risen, and 55% that
their timetables had slowed.[^4] In a second survey, for the ministry, 260
answered that the law had made neither applying nor combining registers simpler,
as Brück and colleagues report.

The expected number is a line drawn forward. Permits are not studies, and people
may have asked for fewer, larger ones. Five of the seven authors also ran the
first survey, and some declare fees from drug companies.

From 2020 to 2023, the university hospitals by themselves approved a median of
5.5% fewer permits each year. Findata's own approvals fell from 141 to 99 in 2023, which
the authors suggest may partly reflect a backlog being cleared. They found no
clear drop after the European data protection law of 2018, and no matching break
in permits for other medical research. From this they conclude that the Finnish
law caused the shortfall. A comparison of this kind makes that plausible and
cannot prove it.

{{% /lectures/deeper %}}

## Patients may say no

Anybody may **opt out** of secondary use at any time, without giving a reason,
and may change their mind (Article 71). Each country must offer an easy way to do
it. The law therefore does not wait for people to agree, and its explanatory part
says that countries should not add a demand for consent, apart from the stricter
safeguards allowed for sensitive data such as genetic data (recital 52).

The opt-out has limits. It covers permits and requests approved after it, so
those approved before carry on, and it works only where the person's records can
be picked out of the data.

A country may also, by its own law, set the opt-out aside for some requests
made for public purposes. The opt-out for care is a different thing. Where a country offers it, it limits
who sees a record through the services used for care (Article 10).

## Those who leave move the numbers

Suppose some adults opt out, and a researcher then estimates from those left how
common high blood pressure is: 140/90 or higher, ever told so, or on treatment.
The **simulated** district of 20,399 adults helps, because we
know the truth about all of them. We chose the rule for who leaves. A person is
three times as likely to go if under 30, and three times as likely in the poorest
fifth as in the richest, with steps between. We found no measurement of this bias for the European Health Data Space.

{{% lectures/walkthrough id="3" %}}
What does the researcher find if one adult in five opts out?
<!--slot-->

1.  The truth, in the whole district.

    6,699 / 20,399 = 32.8%

2.  4,080 adults leave, many of them young or poor. Of these,
    1,063 have high pressure, or 26.1%.

3.  The researcher sees only the rest.

    5,636 / 16,319 = 34.5%

{{% lectures/result %}}

High blood pressure looks 1.7 points more common
than it is, on average over the chance of who leaves.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Had they left by lot, the share would have stayed close to 32.8%.
<a href="#fig-optout" class="quarto-xref">Figure 3</a> shows three sizes of opting out.

<figure id="fig-optout">
<img src="figures/fig-optout-1.svg" alt="Two lines starting at zero when nobody opts out. The line for high blood pressure rises to about 0.4 points too high at 5% opting out, 0.8 at 10% and 1.7 at 20%. The line for smoking falls slightly below zero, by about a quarter of a point at 20%." loading="lazy">
<figcaption>Figure 3: Simulated district, invented rule: how far the share among those who stay is from the truth.</figcaption>
</figure>

Young adults seldom have high pressure, so those who remain look sicker. Poor and
rich have high pressure about equally often here. They do not smoke equally
often, so the same people leaving pull the share of smokers slightly the other
way. A bigger district would not help.

Opting out bends a number only as far as those who left differ in that number.

A review by de Man and colleagues found only two studies that asked people to opt
out.[^5] Fewer than 5 in 100 refused. One saw no clear difference by
education or income, and the other found the refusers older, against our rule. More
is known about asking people to opt **in**: where studies found differences,
those who said yes were more often men, better educated and better off. More on
the missing is in [The Missing Rows](/lectures/causal-inference/selection/).

{{% lectures/deeper %}}
Repairing the number, or at least fencing it in
<!--slot-->

Suppose the office can say what share of **all** adults is under 30. The
researcher can then work out each age group apart among those who stayed, and put
them together in the true proportions.

For blood pressure this gives 32.8%, close to
the true 32.8%. For smoking it gives
35.0% against 35.2%, since
age was never what mattered there. A repair needs the thing that drove people
away, measured for everybody. If illness itself drives them away, age and wealth
will not put it right.

With nothing known about who left, only limits remain. If 20% left and those who
stayed show 34.5%, the truth lies between
27.6%, when nobody who left has high pressure, and
47.6%, when all of them have it.

{{% lectures/code %}}

``` r
young <- district$age < 30
reweighted <- function(y, rate) {
  mean(young) * stayers(y[young], rate, weight[young]) +
    mean(!young) * stayers(y[!young], rate, weight[!young])
}
# (within a group the rule still depends on wealth)
round(100 * c(high = reweighted(district$high, 0.2),
              smoke = reweighted(district$smoker, 0.2)), 1)
```

     high smoke 
     32.8  35.0 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
district <- read.csv("../../data/district.csv")   # simulated
district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
# our rule: how much more likely some are to opt out
weight <- c(3, 2.5, 2, 1.5, 1)[district$wealth] *
  ifelse(district$age < 30, 3, 1)
```

``` r
# share of y among those who stay, on average
stayers <- function(y, rate, w = weight) {
  p <- rate * w / mean(weight)        # chance to opt out
  sum((1 - p) * y) / sum(1 - p)
}
rates <- c(0, 0.05, 0.1, 0.2)
high <- sapply(rates, stayers, y = district$high)
smoke <- sapply(rates, stayers, y = district$smoker)
shares <- rbind(high, smoke)
colnames(shares) <- paste0(100 * rates, "%")
round(100 * shares, 1)
```

            0%   5%  10%  20%
    high  32.8 33.2 33.6 34.5
    smoke 35.2 35.1 35.1 34.9

``` r
bias <- data.frame(out = 100 * rates,
  error = 100 * c(high - high[1], smoke - smoke[1]),
  what = rep(c("High blood pressure", "Smoking"), each = 4))
ggplot(bias, aes(out, error, colour = what, shape = what)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  annotate("text", x = 13, y = 1.55, colour = "#8a4b00",
           label = "High blood pressure") +
  annotate("text", x = 16, y = -0.45, colour = "#0f7981",
           label = "Smoking") +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_x_continuous(breaks = rates * 100,
                     labels = paste0(rates * 100, "%")) +
  scale_y_continuous(limits = c(-0.6, 1.8)) +
  labs(x = "Adults who opt out",
       y = "Error of the share (points)") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
Repairing the number, or at least fencing it in
{{% /lectures/then %}}
{{% /lectures/code %}}

## What a law cannot settle

In early 2014 England was about to start copying records from family doctors into
a central store, for planning and research, under the name care.data. Patients
could opt out. The leaflet went to households, could pass for junk mail, held no
form for opting out and did not explain the risks. Concern grew so fast that the
plan was put on hold for six months, lawful as it was.[^6]

Carter and colleagues call what was missing a **social licence**: what people
will accept from those who handle their records, which can ask more than the law.
Its conditions include something given back, starting with talk in both
directions; no exploitation; and service of the public good.

The European law helps, since the public can see who got which data and why
(Article 58), and refusals are published too (Article 57). A published page is still less than talking with people.

## The reply we draft

So may they ask? You and the doctor draft a reply for the director to sign.

> Yes, from 26 March 2029, through the access body. You would apply for one of
> the listed purposes, ask for no more than you need, work in the closed room and
> publish what you find. People who have said no will be left out unless national
> law makes the exception. Before any of this, we will write a notice that
> patients can read, saying what may be asked of their records and how to say no.

We still have to find out which of our records the law covers, whether the
country will use the exception and, when a result arrives, who had opted out.

{{% lectures/takeaway %}}

A university can ask from 2029, through an access body and a closed room. At our
simulated office half the successful requests waited 185
days or more, and when 1 adult in 5 left by our rule, high blood pressure looked
1.7 points more common than it is.

{{% /lectures/takeaway %}}

The director adds one line under the draft, that the notice goes out before the
reply is sent.

[^1]: Regulation (EU) 2025/327 of the European Parliament and of the Council
    of 11 February 2025 on the European Health Data Space, *Official Journal*,
    5 March 2025. <https://eur-lex.europa.eu/eli/reg/2025/327/oj/eng>

[^2]: Green E, Ritchie F (2023). The present and future of the Five Safes
    framework. *Journal of Privacy and Confidentiality*, 13(2).
    <https://doi.org/10.29012/jpc.831>

[^3]: Brück O, Sanmark E, Ponkilainen V, et al. (2024). European health
    regulations reduce registry-based research. *Health Research Policy and
    Systems*, 22, 135. <https://doi.org/10.1186/s12961-024-01228-1>

[^4]: Reito A, Sanmark E, Tuovinen T, et al. (2022). Toisiolaki:
    lääketieteellisen tutkimuksen mahdollistaja vai tukahduttaja? (In Finnish,
    with an English summary.) *Suomen Lääkärilehti*, 77, e30589.
    <https://www.laakarilehti.fi/e30589>

[^5]: de Man Y, Wieland-Jorna Y, Torensma B, et al. (2023). Opt-in and
    opt-out consent procedures for the reuse of routinely recorded health data in
    scientific research and their consequences for consent rate and consent bias:
    systematic review. *Journal of Medical Internet Research*, 25, e42131.
    <https://doi.org/10.2196/42131>

[^6]: Carter P, Laurie GT, Dixon-Woods M (2015). The social licence for
    research: why care.data ran into trouble. *Journal of Medical Ethics*, 41(5),
    404-409. <https://doi.org/10.1136/medethics-2014-102374>
