---
title: The Leaking Pipe
description: >-
  In a simulated district a visit to a nurse costs nothing, yet of a hundred
  adults with high blood pressure only about nine have it treated and brought
  down. We count the people lost at each step, see who they are, and ask which
  plan would reach which of them.
date: 2024-05-18T00:00:00.000Z
weight: 30
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/coverage/
  - /lectures/health-system/coverage/slide/
params:
  kind: lecture
---


"Care is free," says the director. "Nobody pays to see a nurse at any of our
eight health centres. I signed it myself." The adviser has drawn a pipe on the
back of an envelope, with a hundred people with high blood pressure going in at
one end and only 9 coming out with their pressure treated
and brought down. "Then where are the other 91?"

The ministry has telephoned with money for one thing against high blood pressure,
and the analysis behind the adviser's choice is yours
([Nobody Runs It](/lectures/health-systems/whole/)). The district on the
envelope is the one where the four options will be tried. It has
96 villages, 8 health centres and 20,399
adults, all simulated. In our story a visit and a measurement cost nothing there,
and tablets must be paid for.

{{% lectures/code %}}

``` r
# loads the simulated district and the course's model
source("../files/policy.R", chdir = TRUE)
ill <- people[people$high, ]
ill$controlled <- ill$treated == 1 & ill$sbp < 140 & ill$dbp < 90
```

``` r
n <- c(has = nrow(ill), told = sum(ill$told),
       treated = sum(ill$treated), controlled = sum(ill$controlled))
n
```

           has       told    treated controlled 
          6699       1781       1419        620 

``` r
left <- round(100 * n / n[["has"]]) # of a hundred
left
```

           has       told    treated controlled 
           100         27         21          9 

{{% /lectures/code %}}

## Free is one door

The director has an answer ready. Every village belongs to a health centre,
and the centres charge nothing. So everybody is covered.

The health officer asks about somebody in the village
28 km from its centre. The free visit is there.
Several other things must go right before it does any good.

{{% lectures/table %}}
<div class="table-scroll">

| The door | What somebody might say |
|:---|:---|
| Is it there? | "The nurse who measures was away." |
| Is it near? | "It takes me the whole morning." |
| Can I pay? | "The visit is free. The ride and the lost day are not." |
| Will I accept it? | "Last time I was scolded." |
| Is it good enough? | "I got tablets, and nobody looked again." |

</div>
<!--slot-->
Five doors between a person and care. The sentences are invented.
{{% /lectures/table %}}

Getting through all of these is what people mean by **access**, though writers
name the doors differently.[^1] Free care takes the fee off one door and
leaves the others where they were.

## A hundred go in

To count who gets through, we first say whom we are counting. Somebody has
**high blood pressure** here if a measurement shows 140 over 90 mm Hg or more
(either number is enough), or if they have ever been told it is high, or they
are on treatment for it. One measurement is not a diagnosis, because pressure
jumps about. For counting a district we accept it, and 6,699 of the 20,399 adults
qualify.

For each of them we know three more things. Have they been told? Do they take
treatment? And is the pressure of those treated now below 140 over 90? We call
that last group **controlled**.

{{% lectures/walkthrough id="1" %}}
Of a hundred people, where are they lost?
<!--slot-->

1.  Start with 100 who have high blood pressure. Only
    27 have been told.

    100 − 27 =
    73 never told

2.  Of those told, 21 take treatment.

    27 − 21 =
    6 told, not treated

3.  Of those treated, 9 are controlled.

    21 − 9 =
    12 treated, still high

{{% lectures/result %}}

Only 9 in 100 reach the end. By far the biggest loss comes
first, before anybody has told them.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

<a href="#fig-pipe" class="quarto-xref">Figure 1</a> is the envelope again, drawn to scale.

<figure id="fig-pipe">
<img src="figures/fig-pipe-1.svg" alt="Four horizontal bars. Have high blood pressure: 100. Have been told: 27. Take treatment: 21. Treated and below 140 over 90: 9." loading="lazy">
<figcaption>Figure 1: Of 100 adults with high blood pressure, those left at each step. The grey part of a bar is those lost by then. Simulated district.</figcaption>
</figure>

Such a chain is often called a **care cascade**. For one measured in real
people, across a whole country, see
[Test Everybody?](/lectures/community-epidemiology/screening/)

It is tempting to say that 73 in 100 did not
bother, and the pipe says nothing of the kind. It shows where people were lost
and leaves open whose doing that was.

{{% lectures/keynumber %}}
9 in 100
<!--slot-->

adults with high blood pressure in the simulated district have it treated and
below 140 over 90.

{{% /lectures/keynumber %}}
{{% lectures/code %}}

``` r
library(ggplot2)
step <- c("Have high\nblood pressure", "Have been\ntold",
          "Take\ntreatment", "Treated and\nbelow 140/90")
pipe <- data.frame(step = factor(step, rev(step)), left = left)
ggplot(pipe, aes(y = step)) +
  geom_col(aes(x = 100), fill = "#d5d8dc", width = 0.6) +
  geom_col(aes(x = left), fill = "#0f7981", width = 0.6) +
  geom_text(aes(x = left, label = left), hjust = -0.25) +
  scale_x_continuous(limits = c(0, 112),
                     breaks = c(0, 50, 100)) +
  labs(x = "Of 100 with high blood pressure", y = NULL)
```

{{% /lectures/code %}}

## Five places to get lost

"Your pipe has three joints," says the health officer. "Mine has five." They come
from a paper by Tanahashi in the bulletin of the World Health Organization,
1978.[^2] Each step is a share of everybody who needs the service,
whether or not they came to the door, so the numbers can only fall.

{{% lectures/table %}}
<div class="table-scroll">

| Step       | The question                     | Do our data show it? |
|:-----------|:---------------------------------|:---------------------|
| Available  | Are there staff, rooms, tablets? | No                   |
| Accessible | Can people reach it?             | Distance only        |
| Acceptable | Are they willing to use it?      | No                   |
| Contact    | Did they meet the service?       | Roughly: told        |
| Effective  | Did it do them good?             | Roughly: controlled  |

</div>
<!--slot-->
Tanahashi's five steps, and what we can see of them.
{{% /lectures/table %}}

A large drop between one step and the next is a **bottleneck**. The paper is
frank that a bottleneck "shows where the difficulty in service provision lies,
but it does not pinpoint the factor responsible". Our two "roughly" are very
rough, since somebody may visit a centre many times and never be told.

The share of those in need who actually get the benefit, the last step, is now
called **effective coverage**.[^3] The director's count, all who
belong to a centre, gives 100. Effective coverage, as near as we can measure it,
is 9.

{{% lectures/deeper %}}
Is it nine in a hundred, or forty-four?
<!--slot-->

It depends on whom you divide by. Among the 1,419 treated,
620 are controlled, which is
44 in 100. That describes the people
the service already holds. Tanahashi calls such a share, taken within those who
passed an earlier step, a specific coverage.

The shares between neighbouring steps multiply to the share at the end:

0.266 × 0.797 ×
0.437 = 0.093.

{{% lectures/code %}}

``` r
share <- unname(n[-1] / n[-4]) # of those left, who passes
round(share, 3)
```

    [1] 0.266 0.797 0.437

``` r
round(prod(share), 3)
```

    [1] 0.093

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## The far village and the poor house

"Lost, fine," says the adviser. "Is it the same people everywhere?" We split the
pipe by the two things we know about where people start: how far their village
is from its health centre, and which fifth of households they belong to, from
poorest to richest.

<figure id="fig-who">
<img src="figures/fig-who-1.svg" alt="Two panels of horizontal bars. Told, by distance, from within 2 km to over 10 km: 31, 29, 24, 14 in 100. Treated, by wealth, from the poorest fifth to the richest: 15, 18, 21, 23, 29 in 100." loading="lazy">
<figcaption>Figure 2: Fewer are told far from the centre, and fewer of the poor are treated. Out of 100 with high blood pressure in each group, simulated district.</figcaption>
</figure>

Within 2 km, 31 in 100 have been told. Beyond 10 km it is
14. Treatment reaches 15 in 100 of
the poorest fifth and 29 of the richest. How to sum up
such a gap in a number or two is the subject of
[The Average Hides](/lectures/community-epidemiology/inequality/).

Far villages are also the poorer ones, so do not add the panels up as two
separate causes. We can still work out by hand at which joint the poor lose
out.

{{% lectures/walkthrough id="2" %}}
Where does the gap between poorest and richest open?
<!--slot-->

1.  Count the poorest fifth with high blood pressure, and those told.

    253 of 1,383:
    18 in 100

2.  Do the same for the richest fifth.

    494 of 1,334:
    37 in 100

3.  Now ask, of those told, how many are treated. Poorest first.

    203 of 253:
    80 in 100

4.  Then the richest.

    388 of 494:
    79 in 100

{{% lectures/result %}}

Once told, poor and rich are treated about equally often. The gap has already
opened at being told.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
ends <- ill[ill$wealth %in% c(1, 5), ]
ends_n <- rbind(has = table(ends$wealth),
  told = tapply(ends$told, ends$wealth, sum),
  treated = tapply(ends$treated, ends$wealth, sum))
ends_n
```

               1    5
    has     1383 1334
    told     253  494
    treated  203  388

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Distance behaves the same way. It is this tidy because we built it so: about 8
in 10 of those told were given treatment, whoever they were. A real district may
lose its poor at both joints.

{{% lectures/deeper %}}
Distance or money?
<!--slot-->

We can hold one still and look at the other. Here are the shares told, in 100,
for the poorest and the richest fifth at each distance.

{{% lectures/table %}}
<div class="table-scroll">

| Distance    | Poorest | Richest |
|:------------|--------:|--------:|
| Within 2 km |      20 |      37 |
| 2 to 5 km   |      23 |      41 |
| 5 to 10 km  |      19 |      26 |
| Over 10 km  |      12 |      20 |

</div>
<!--slot-->
Both matter. Told, of 100, simulated district.
{{% /lectures/table %}}

Among the poorest and among the richest, the far villages hear less than the
near ones. At each distance the richest hear more. Some cells are small, so the
steps between neighbours wobble. We made being told depend on age, sex, wealth
and distance when we built the district.

{{% lectures/code %}}

``` r
both <- round(100 * tapply(ill$told,
  list(ill$fifth, ill$far), mean))
both[c(1, 5), ]
```

                  Within 2 km 2 to 5 km 5 to 10 km Over 10 km
    Poorest fifth          20        23         19         12
    Richest fifth          37        41         26         20

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
km <- places$distance[ill$village]
ill$far <- cut(km, c(0, 2, 5, 10, Inf), labels = c(
  "Within 2 km", "2 to 5 km", "5 to 10 km", "Over 10 km"))
ill$fifth <- factor(ill$wealth, labels = c(
  "Poorest fifth", "Second", "Middle", "Fourth", "Richest fifth"))
told_far <- tapply(ill$told, ill$far, mean)
treated_fifth <- tapply(ill$treated, ill$fifth, mean)
round(100 * told_far)
```

    Within 2 km   2 to 5 km  5 to 10 km  Over 10 km 
             31          29          24          14 

``` r
round(100 * treated_fifth)
```

    Poorest fifth        Second        Middle        Fourth Richest fifth 
               15            18            21            23            29 

``` r
what <- c("Told, by distance", "Treated, by wealth")
group <- c(names(told_far), names(treated_fifth))
who <- data.frame(
  what = factor(rep(what, c(4, 5)), what),
  group = factor(group, rev(group)),
  share = 100 * c(told_far, treated_fifth))
ggplot(who, aes(share, group, fill = what)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = round(share)), hjust = -0.25) +
  facet_wrap(~what, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c("#0f7981", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 36)) +
  labs(x = "Of 100 with high blood pressure", y = NULL)
```

{{% lectures/then %}}
Where does the gap between poorest and richest open?
{{% /lectures/then %}}
{{% lectures/then %}}
Distance or money?
{{% /lectures/then %}}
{{% /lectures/code %}}

## They came, and still

The doctor is looking at the last joint. Of 1,419 people on
treatment, 620 are controlled. "They came. They were told.
They got tablets. What happened?"

Perhaps the dose is too low, the shelf ran empty, somebody stopped on feeling
well, or the reading caught a bad day. Our data cannot choose.

Price does not leave at this joint either. A trial in Canada took people who
said they could not afford their medicines, and gave half of them the
medicines free for a year. With free medicines, 38 in 100 took all of theirs as prescribed, against
27 without. Among those on blood pressure medicines,
the upper number ended 7 mm Hg lower than in the other half.[^4] Free helped, and most still did
not take everything.

Then there is what happens in the room. Kruk and colleagues estimated
deaths in 2016 from 61 conditions in 137 low and middle income
countries.[^5] They put the extra deaths that health care could have
prevented at 8.6 million. Of these, 5.0 million were people who used care that
was not good enough, and 3.6 million people who did not use it. In their
estimate, for these treatable causes, more die of poor care than of no care.

Read these figures for their size. They are modelled and count no death
certificates, and "extra" means more than in 23 high income countries.
Extra deaths among people who had used care were put down to its quality, those
lost along the way included. Missing figures on who used care were filled
in.

## Each leak has its own repair

The adviser turns the envelope over. "I cannot buy 'access'. What can I buy?"
The options are **carry on as now**, **free tablets**, **nurses and volunteers
who visit** people at home, and **less salt in food**. Beside each leak we write
which [part of the system](/lectures/health-systems/whole/) to look at, and which
option reaches it.

{{% lectures/table %}}
<div class="table-scroll">

| Lost, of 100  | Look first at             | Who reaches them           |
|:--------------|:--------------------------|:---------------------------|
| 73 never told | Staff, outreach, records  | Visits                     |
| 6 not treated | Price, supply of tablets  | Free tablets               |
| 12 still high | Quality, price, follow-up | Visits or tablets, in part |

</div>
<!--slot-->
The parts of the system named here are suspects that still need checking.
{{% /lectures/table %}}

Carry on as now leaves every leak open. Less salt is not in the table. It aims
to lower everybody's pressure a little, told or not, so it goes round the
pipe.

Free tablets sound like the obvious answer. We can count whom they would meet,
with the model this course
[builds later](/lectures/health-systems/microsimulation/). Its people are
simulated, its prices and budget invented, its death rates and some effects
real, and the rest assumed.

{{% lectures/walkthrough id="3" %}}
How many people can free tablets help?
<!--slot-->

1.  They are for people told of high blood pressure and not treated.

    1,781 − 1,419 =
    362 people

2.  The model assumes that about half of them start once it is free.

    179 of them start

3.  Set that against everybody with high blood pressure.

    179 of 6,699:
    about 3 in 100

{{% lectures/result %}}

Free tablets add about 3 people in 100
to those treated. They cannot reach anybody who has not been told.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Most of the money goes to the 1,419 already on tablets. That
matters to their households, and may help some to keep taking them, which this
model does not count.

Visits go to the door. In the model they reach 4,211
people with high blood pressure, poorest villages first, until the US\$ 60,000
a year runs out. Of these, 3,170 were
never told. The model takes for granted that visitors know which doors to knock
on. Finding them means measuring in every house, and the sum charges nothing for
that. The effect it borrows comes from a trial in South Asia, where home visits
came with trained doctors and coordinated care.[^6]

Closing only the biggest leak would not be enough either. Suppose everybody were
told tomorrow and then fared like those told now. Then
80 in 100 would be treated and
35 controlled. Most would still not be
there.

{{% lectures/takeaway %}}

Of 100 adults with high blood pressure, 73 have
never been told. Free tablets cannot reach them and add only about
3 in 100 to those treated.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
tablets <- reach_of("tablets")
visits <- reach_of("visits")
count <- c(
  "Told, not treated" = sum(ill$told == 1 & ill$treated == 0),
  "Reached by free tablets" = sum(tablets$helped),
  "Reached by visits" = sum(visits$helped),
  "of them never told" = sum(visits$helped & people$told == 0))
cbind(people = count)
```

                            people
    Told, not treated          362
    Reached by free tablets    179
    Reached by visits         4211
    of them never told        3170

{{% /lectures/code %}}

## What the pipe cannot say

Good practice starts as we did, with a count at each step, split by place and
wealth. Then somebody has to go and ask why. In Kenya, McCollum and colleagues
took Tanahashi's steps into interviews and group discussions.[^7]

Our pipe has large blanks. It does not show whether a nurse or a tablet was
there, whether people were willing or why anybody stopped. It is also one
snapshot and follows nobody over time, so the adviser should not send it upstairs
as an explanation.

The health officer has a suspect for the first joint all the same. "Ask the
nurses at the far centres. Some mornings nobody has time to take a pressure."
The adviser asks whether we know that. "No," says the health officer. "It is what
they say."

For the line upstairs, then, free tablets cannot reach anybody who was never
told. Visits could, if the visitors knew which doors to knock on. That nobody had
time to take a pressure is, so far, only something we have heard.

[^1]: Levesque JF, Harris MF, Russell G. Patient-centred access to health
    care: conceptualising access at the interface of health systems and
    populations. *International Journal for Equity in Health*. 2013;12:18.
    <https://doi.org/10.1186/1475-9276-12-18>

[^2]: Tanahashi T. Health service coverage and its evaluation. *Bulletin
    of the World Health Organization*. 1978;56(2):295-303.
    <https://iris.who.int/handle/10665/261736>

[^3]: Ng M, Fullman N, Dieleman JL, Flaxman AD, Murray CJ, Lim SS. Effective
    coverage: a metric for monitoring universal health coverage. *PLoS
    Medicine*. 2014;11:e1001730. <https://doi.org/10.1371/journal.pmed.1001730>

[^4]: Persaud N, Bedard M, Boozary AS and others. Effect on treatment
    adherence of distributing essential medicines at no charge: the CLEAN Meds
    randomized clinical trial. *JAMA Internal Medicine*. 2020;180(1):27-34.
    <https://doi.org/10.1001/jamainternmed.2019.4472>

[^5]: Kruk ME, Gage AD, Joseph NT, Danaei G, García-Saisó S, Salomon JA.
    Mortality due to low-quality health systems in the universal health coverage
    era: a systematic analysis of amenable deaths in 137 countries. *Lancet*.
    2018;392:2203-2212. <https://doi.org/10.1016/S0140-6736(18)31668-4>

[^6]: Jafar TH, Gandhi M, de Silva HA and others. A community-based
    intervention for managing hypertension in rural South Asia. *New England
    Journal of Medicine*. 2020;382:717-726.
    <https://doi.org/10.1056/NEJMoa1911965>

[^7]: McCollum R, Taegtmeyer M, Otiso L and others. Healthcare equity
    analysis: applying the Tanahashi model of health service coverage to
    community health systems following devolution in Kenya. *International
    Journal for Equity in Health*. 2019;18:65.
    <https://doi.org/10.1186/s12939-019-0967-5>
