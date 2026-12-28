---
title: The Doctor on the Telephone
description: >-
  A patient travels four hours for four minutes with the doctor. A small sum
  shows when a telephone call saves the doctor time and when it costs time, what
  studies of remote care found, and what to say before hanging up.
date: 2024-03-09T00:00:00.000Z
weight: 100
tags:
  - digital-health
  - telehealth
  - r
math: true
params:
  kind: lecture
---


A patient has come to the capital from a village 60 kilometres away. The patient
left at seven, waited, spent four minutes with the doctor, heard that the test
result was fine and set off for home.

The four minutes were the doctor's, at the heart clinic where you look after the
numbers. It stands in the capital of
[an invented province](/lectures/digital-health/landscape/) of ten districts,
whose places of care lie near to it and very far from it.

"Four hours on the road," says the engineer, "for something a telephone could
have carried."

"And if the patient had looked grey?" says the doctor. "A telephone does not tell
me that."

## Which visits need hands

Health care given at a distance, with the help of telephones, computers and the
like, is called **telehealth**. Much of it is older than the word sounds. A
telephone call to a nurse counts.

The doctor takes ten reasons for which people had booked a visit, all invented,
and asks one question of each. What has to reach me, so that I can do my part?

{{% lectures/walkthrough id="1" %}}
Where do ten invented visits belong?
<!--slot-->

1.  Words are enough, so these can be done **from home**.

    Hear a test result; Talk about giving up smoking; Ask for a letter for work.

2.  Somebody must touch, prick or listen, so these are **in person**.

    Get a vaccination; Have blood taken; Have the heart listened to.

3.  A picture might do, if it is sharp and true in colour. It **depends**.

    Show a rash; Show a healing wound.

4.  A number might do, if the patient has a working device and knows how to use
    it. It **depends**.

    Review blood pressure; Review a week of sugar readings.

{{% lectures/result %}}

3 from home, 3 in person
and 4 that depend.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
reason <- c("Hear a test result", "Talk about giving up smoking",
  "Ask for a letter for work", "Get a vaccination",
  "Have blood taken", "Have the heart listened to",
  "Show a rash", "Show a healing wound",
  "Review blood pressure", "Review a week of sugar readings")
needs <- rep(c("words", "hands", "a picture", "a number"),
             c(3, 3, 2, 2))
place <- ifelse(needs == "words", "from home",
  ifelse(needs == "hands", "in person", "depends"))
table(place)
```

    place
      depends from home in person 
            4         3         3 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is one invented doctor sorting one invented list, and it is no rule for any
clinic. It sorts by what has to travel and says nothing about how ill somebody
is. A person who books for a letter may have something else to say. A clinic that
wants its own answer can sort ten real visits with the people who do them.

The ten also show the three common kinds of telehealth. In a **live** contact
both are there at the same moment, by telephone or video. In **store and
forward**, something is sent and read later, such as a photograph of the rash.
In **remote monitoring**, readings come in from home over weeks, such as the
sugar readings, and somebody has to be watching.

## What the road costs

The province's list of places gives each one's distance to the capital. To turn
kilometres into hours we also have to invent a speed, and we take 30 kilometres
an hour from door to door, waiting for the bus included. The patient from the
village then has 60 km each way, which is 4 hours in all. <a href="#fig-road" class="quarto-xref">Figure 1</a> shows the
same sum for every place.

<figure id="fig-road">
<img src="figures/fig-road-1.svg" alt="Dots for 120 simulated places, in ten rows, one row for each district. District 1 has round trips of under an hour. The trips grow with the district number, and in district 10 most take more than eight hours. A dashed line marks four hours." loading="lazy">
<figcaption>Figure 1: Simulated places, invented speed. Each dot is one place of care, and shows the hours to the capital and back.</figcaption>
</figure>

For half of the places the round trip takes 3.7
hours or more, and the longest takes nearly 11. In
district 1 a call saves a short walk, and in district 10 it saves a whole day.

To add up the province, we suppose that 2 of every 100 visits at these places
send somebody on to the capital, that 3 in 10 of those journeys could be a call,
and that 2 calls in 10 end in a journey all the same. All three shares are
invented. That makes about 56 calls a day, and it spares
patients about 5,700 kilometres
and 190 hours of travel, every
day.

{{% lectures/deeper %}}
How the travel was counted, and what a wrong speed does
<!--slot-->

For each place we take its simulated number of visits a day, the 2 in 100 that
lead to the capital, the 3 in 10 of those that become calls and the 8 in 10 of
calls that need no journey. What is left is multiplied by twice the distance.

The kilometres do not depend on the speed, but the hours do. At 15 kilometres an
hour the hours double, and at 60 they halve. The sum leaves out the fare, the
day's pay, the child to be minded and whoever has to come along. It also leaves
out what the call costs the patient, in phone credit and in finding a signal.

{{% /lectures/deeper %}}

The patients gain, and the engineer would like to stop here. The doctor asks who
is going to make the calls.

{{% lectures/code %}}

``` r
places <- read.csv("../files/facilities.csv")
speed <- 30                      # km an hour, door to door
places$hours <- 2 * places$km / speed
c(median = median(places$hours), longest = max(places$hours))
```

      median  longest 
     3.70000 10.73333 

``` r
sum(places$hours >= 4)
```

    [1] 56

``` r
ggplot(places, aes(hours, factor(district, levels = 10:1))) +
  geom_vline(xintercept = 4, linetype = "dashed") +
  geom_point(position = position_jitter(height = 0.2, width = 0,
                                        seed = 100),
             colour = "#0f7981", size = 2, alpha = 0.7) +
  scale_x_continuous(breaks = seq(0, 10, 2), limits = c(0, NA)) +
  labs(x = "Hours to the capital and back", y = "District")
```

``` r
# All three shares are invented.
trips <- 0.02 * places$visits    # visits a day that lead there
calls <- 0.3 * trips             # that could be a call instead
home <- calls * (1 - 0.2)        # calls that need no journey
c(calls = sum(calls), km = sum(home * 2 * places$km),
  hours = sum(home * places$hours))
```

        calls        km     hours 
      56.0940 5677.0176  189.2339 

{{% /lectures/code %}}

## When the telephone costs time

Picture a shop assistant who answers a question at the door before letting anyone
in. It saves time when the answer sends the person home. When they come in after
all, the assistant has now served them twice. A telephone call that ends with
"you had better come in" is that second case.

{{% lectures/walkthrough id="2" %}}
When does calling first save the doctor time?
<!--slot-->

1.  Ten people come in, at 10 minutes each.

    10 × 10 = 100 minutes

2.  Or each is telephoned first, for 6 minutes.

    10 × 6 = 60 minutes

3.  If 2 of the 10 must come in as well, add their visits.

    60 + 2 × 10 = 80 minutes

4.  If 6 of the 10 must come in, add those.

    60 + 6 × 10 = 120 minutes

5.  The two ways are level when 4 come in.

    60 + 4 × 10 = 100 minutes

{{% lectures/result %}}

With these invented minutes, calling first saves the doctor time only while fewer
than 4 calls in 10 end in a visit.

{{% /lectures/result %}}
{{% lectures/formula %}}

The level share is

$$p^* = 1 - \frac{c}{v}$$

\(c\) is the length of a call and \(v\) the length of a visit, in minutes.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
visit <- 10                      # minutes, invented
call <- 6                        # minutes, invented
# Doctor's minutes for what used to be ten visits.
minutes <- function(p, extra = 0) {
  10 * (1 + extra) * (call + p * visit)
}
minutes(c(0.2, 0.4, 0.6))
```

    [1]  80 100 120

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

With 6 in 10 coming in, the doctor loses 20 minutes
on these ten. The other 4 still stay at home, and if each lives where the patient
from the village does, they are spared 16 hours on the road. The loss and the gain land on
different people.

The sum so far assumes that the same people call as used to come. But a call is
easy. Somebody who would never have spent a day on a bus may well telephone. In
<a href="#fig-workload" class="quarto-xref">Figure 2</a> the dashed line adds 2 new calls for every 10 old visits, again an
invented number. The new callers end in a visit as often as the others.

<figure id="fig-workload">
<img src="figures/fig-workload-1.svg" alt="The doctor's minutes for ten old visits against the share of calls that end in a visit. A solid rising line, for no new callers, crosses the grey level of 100 minutes at 40 per cent. A dashed line, for two new callers in ten, lies above it and crosses at about 23 per cent." loading="lazy">
<figcaption>Figure 2: Invented minutes. Above the grey line the telephone costs the doctor time, and new callers bring that point closer.</figcaption>
</figure>
{{% lectures/keynumber %}}
23%
<!--slot-->

of calls may end in a visit before this invented doctor loses time, once 2 new
callers arrive for every 10 old visits. Without them it was
40%.

{{% /lectures/keynumber %}}

Chris Salisbury and colleagues built such a model for British general practice
and filled it with figures from published studies.[^1] A call took 5 minutes and a visit 9, and 52 calls
in 100 needed no further consultation. Calling first then gave the doctors 3%
*more* work than the usual way. It could give less if at least 55 calls in 100
ended there and the telephone brought no new demand. Video came out at 31%
more.

{{% lectures/deeper %}}
Salisbury's minutes in our sum
<!--slot-->

With a call of 5 minutes and a visit of 9, our line gives a level share of

$$1 - \frac{5}{9} = 0.44$$

So 44% of calls may end in a visit, and 56%
must end on the telephone. The paper says at least 55%. The small difference is
no surprise, since theirs is a fuller model: in the usual way of working that it
compares with, 14% of consultations are already by telephone. It was built for
the United Kingdom, with studies from richer countries published from 2000 to
2019.

{{% /lectures/deeper %}}

On that last condition they found little solid evidence. Their advice was to
justify telephone and video by what patients gain, and to stop promising that
doctors will save time. New callers may be people who needed care and could not
get it. That is work worth doing, and somebody still has to do it. A clinic that
starts calling can count how many calls end in a visit anyway, and how many of
the callers are new.

{{% lectures/deeper %}}
New callers in the sum, and what the sum leaves out
<!--slot-->

If every old visit brings \(e\) extra callers, there are \(1 + e\) calls for
each, and the level share becomes

$$p^* = \frac{1}{1 + e} - \frac{c}{v}$$

The longer the call, the lower the share that can be afforded (<a href="#fig-length" class="quarto-xref">Figure 3</a>).

<figure id="fig-length">
<img src="figures/fig-length-1.svg" alt="Two falling straight lines against the length of a call from 2 to 10 minutes. Without new callers the level share falls from 80 per cent to zero. With two new callers in ten it lies lower, and reaches zero before the call is nine minutes long." loading="lazy">
<figcaption>Figure 3: Invented. The share of calls that may end in a visit, by the length of a call, when a visit takes 10 minutes.</figcaption>
</figure>

The sum takes every call to be equally long, and the visit after a call to be as
long as any other. A shorter visit after a good call would raise the share. It
also counts no missed calls, no time spent ringing again, no nurse, and no
return visit a week later. Each of these can be counted in a real clinic.

{{% lectures/code %}}

``` r
length_of_call <- expand.grid(c = seq(2, 10, 0.1), e = c(0, 0.2))
length_of_call$share <- 1 / (1 + length_of_call$e) -
  length_of_call$c / visit
ggplot(subset(length_of_call, share >= 0),
       aes(c, share, linetype = factor(e))) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  scale_linetype_manual(values = c("solid", "22"),
    labels = c("no new callers", "2 new in 10")) +
  scale_y_continuous(labels = percent) +
  labs(x = "Minutes for a call", y = "Level share",
       linetype = NULL) +
  theme(legend.position = "bottom")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
curve <- expand.grid(p = seq(0, 1, 0.01), extra = c(0, 0.2))
curve$minutes <- minutes(curve$p, curve$extra)
curve$who <- ifelse(curve$extra == 0, "same people", "new callers")
breakeven <- function(extra) 1 / (1 + extra) - call / visit
level <- data.frame(p = breakeven(c(0, 0.2)), minutes = 100)
ggplot(curve, aes(p, minutes)) +
  geom_hline(yintercept = 10 * visit, colour = "grey55",
             linewidth = 1) +
  geom_line(aes(colour = who, linetype = who), linewidth = 1) +
  geom_point(data = level, size = 3) +
  annotate("text", x = 0.68, y = 176, hjust = 1,
           label = "2 new in 10", colour = "#8a4b00") +
  annotate("text", x = 0.99, y = 121, hjust = 1,
           label = "no new callers", colour = "#0f7981") +
  annotate("text", x = 0.98, y = 90, hjust = 1,
           label = "everybody visits") +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("22", "solid")) +
  scale_x_continuous(labels = percent) +
  labs(x = "Calls that end in a visit",
       y = "Doctor's minutes") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
New callers in the sum, and what the sum leaves out
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the trials found, and what they did not

A **Cochrane review** gathers the trials on one question by a fixed method, and
says how far the result can be trusted. The one on telemedicine, by Flodgren and
colleagues, found 93 randomised trials with 22,047 people, searched up to June
2013.[^2] It studied video and home monitoring, and left out care by
telephone alone. So it cannot tell us about the call offered to our patient.

Most trials were about diseases of the heart and vessels (36) or diabetes (21).

- **Heart failure.** No clear difference in deaths: for every 100 deaths with
  usual care there were about 89 with telemedicine, after about six months, and
  plausible values run from 76 to 103 (a 95% confidence interval). The reviewers
  rated their certainty moderate to high.
- **Diabetes.** A blood measure of sugar over the past months, given in per cent,
  ended 0.31 points lower (95% confidence interval 0.24 to 0.37). Certainty was
  high, and the gain modest.
- **Cost and acceptability.** Unclear, because few trials reported enough.

About a third of the trials added telemedicine on top of usual care. Those say
nothing about what happens when a visit is taken away.

Greenhalgh and colleagues watched video at work in three clinics of a London
hospital trust.[^3] Where clinical, technical and practical
conditions were met, it appeared safe and some patients and staff liked it. It
seemed to work better when the two already knew and trusted each other. Yet by
the end, the clinicians taking part held only between 2% and 22% of their
consultations at a distance. This was close observation without a trial, so it
says more about how video was used than about how large its effect is.

{{% lectures/deeper %}}
Reading the review's numbers
<!--slot-->

The figure for deaths is a **risk ratio**: the share who died in the
telemedicine groups divided by the share in the usual care groups. It was 0.89
(95% confidence interval 0.76 to 1.03), from 16 trials with 5,239 people. A
ratio of 1 means no difference. The interval includes 1, so these trials do not
settle whether telemedicine lowers deaths, and they do not show that it makes no
difference either.

For diabetes, 16 trials with 2,768 people compared the average of the sugar
measure, called HbA1c. "Certainty" is the reviewers' own grade of how much the
true effect might differ from the one they found.

{{% /lectures/deeper %}}

## What the telephone missed

An average from trials says little about the single call that goes wrong.
Rebecca Payne and colleagues went looking for such calls in British general
practice.[^4] They studied 95 safety incidents involving remote contact,
from complaints, claims for compensation and reports, and spent two years
following 12 practices. Deaths and serious harm were extremely rare, and they
had happened.

The same troubles came back. A call was used where a visit was needed. It was
too short to ask enough. No one could examine. The patient was not told what to
do next, or nobody followed up. In one case, retold with details changed, a
patient who should have been rung back never got onto the list, and died that
afternoon.

Almost all the incidents involved the telephone, which was also how most remote
consultations were done. A collection of incidents cannot say how often they
happen, or whether a visit would have prevented each. The authors' lesson is
modest and useful: treat what was decided at a distance as **provisional**, and
look again.

## Before you hang up

A net under a trapeze is there for the day the catch fails. In health care the
**safety net** is what the patient is told to do if things do not go as expected.
Our doctor's version, invented and with no illness in it:

{{% lectures/table %}}
<div class="table-scroll">

| The patient needs to know | The doctor says |
|:-----------------------------------|:-----------------------------------|
| What happens next | "I will ring you on Friday, between two and four." |
| What to do if it gets worse | "Do not wait for Friday. Go to the clinic, or at night to the hospital." |
| What if nobody rings | "By five, ring us on this number." |
| That it was understood | "Tell me what you will do." |

</div>
<!--slot-->
Four things to settle before the call ends.
{{% /lectures/table %}}

Payne and colleagues recommend much the same, and add that the advice should be
noted in the record, and sent by text or e-mail where that helps.

The other half of the net is at the clinic. It is a **call-back list** with a name
and a time against every line, a rule for what to do when nobody answers, and
somebody who reads it before going home.

Before the first call, ask whether the patient can talk, since home has thin
walls and borrowed telephones. Mind your own end too. Find out who may treat by
telephone and who pays for it, because rules differ by country. The World Health
Organization recommends that telemedicine add to face to face care without
replacing it, and be used where safety, privacy and responsibility can be
watched.[^5] People with no signal or no telephone cannot use it at all, and
[Who Is Left Outside?](/lectures/digital-health/divide/) is about them.

## Next time, a call

{{% lectures/takeaway %}}

Calling first saves this invented doctor time only while fewer than
40% of calls end in a visit, or
23% once new callers join. The patients can go on saving
journeys after the doctor has stopped saving time.

{{% /lectures/takeaway %}}

Before the patient from the village leaves, the doctor offers a telephone call
for the next result. The patient thinks of the four hours and asks when. "Friday,
between two and four," says the doctor. "If nobody has rung by five, ring this
number. If you feel worse before then, do not wait for me." The patient puts the
number in a pocket and agrees to the call.

The engineer was right about this journey, and the doctor about the patient who
looks grey.

[^1]: Salisbury C, Murphy M, Duncan P (2020). The impact of digital-first
    consultations on workload in general practice: modeling study. *Journal of
    Medical Internet Research*. <https://doi.org/10.2196/18203>

[^2]: Flodgren G, Rachas A, Farmer AJ, Inzitari M, Shepperd S (2015).
    Interactive telemedicine: effects on professional practice and health care
    outcomes. *Cochrane Database of Systematic Reviews*.
    <https://doi.org/10.1002/14651858.CD002098.pub2>

[^3]: Greenhalgh T, Shaw S, Wherton J, et al. (2018). Real-world
    implementation of video outpatient consultations at macro, meso, and micro
    levels: mixed-method study. *Journal of Medical Internet Research*.
    <https://doi.org/10.2196/jmir.9897>

[^4]: Payne R, Clarke A, Swann N, et al. (2023). Patient safety in remote
    primary care encounters: multimethod qualitative study combining Safety I and
    Safety II analysis. *BMJ Quality & Safety*.
    <https://doi.org/10.1136/bmjqs-2023-016674>

[^5]: World Health Organization (2019). *WHO guideline: recommendations on
    digital interventions for health system strengthening*.
    <https://iris.who.int/handle/10665/311941>
