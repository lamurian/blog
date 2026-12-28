---
title: The Alarm That Cried Wolf
description: >-
  A clinic asks its computer to beep when blood pressure is high and nothing is
  being taken for it, and by lunch everybody wants it switched off. Counting the
  alerts of a simulated clinic shows what each way of quietening them costs, and
  what a rule needs before anybody should listen to it.
date: 2023-11-04T00:00:00.000Z
weight: 220
tags:
  - interoperability
  - clinical-decision-support
  - alert-fatigue
  - r
params:
  kind: lecture
---


"It beeps at everybody," says the doctor at lunch, standing in the office of
the records officer, who has charge of the files at our
[heart clinic](/lectures/interoperability/information/).

The doctor had asked for the beep. "We miss people whose blood pressure is high
and who take nothing for it. Let the computer speak up."
The records officer wrote the rule in a few minutes. If the pressure at a visit
is 140 mm Hg (millimetres of mercury) or higher, and the patient takes no
medicine for it, beep. The limit belongs to our story and is no advice about
whom to treat.

A program that puts knowledge about this patient in front of somebody at the
moment of a decision is called **clinical decision support**. Our beep, which
the trade calls an **alert**, is about the smallest specimen there is.

We tried it on the practice clinic, 2,500 simulated patients with high blood
pressure, seen every three months for up to three years. A computer made up every
patient and visit, so nothing here says anything about a real medicine.

## Counting the beeps

We count before we argue. The rule fires 10,819 times in
26,090 visits, for
2,069 of the
2,500 patients.

{{% lectures/walkthrough id="1" %}}
How many alerts in a morning with 20 patients?
<!--slot-->

1.  Divide the alerts by the visits to get the alerts for each visit.

    10,819 / 26,090 = 0.415

2.  Multiply by the morning's patients.

    0.415 × 20 = 8.3

3.  Suppose, without having timed it, that each takes half a minute.

    8.3 × 0.5 = 4 minutes

{{% lectures/result %}}

About 8 of the 20 patients set it off.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
per_visit <- mean(beep)
c(per_visit = per_visit, per_morning = 20 * per_visit)
```

      per_visit per_morning 
       0.414680    8.293599 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Of every 100 alerts, 81
are about a patient it had already beeped about.

The file also notes whether a heart attack or a stroke came before the next
visit, so we can count how often one followed an alert.

{{% lectures/keynumber %}}
1.3%
<!--slot-->

of the alerts were followed by a heart attack or a stroke before the next visit.
That is
139 of 10,819.

{{% /lectures/keynumber %}}

It is tempting to call the other 99 in 100
wrong. That nothing followed does not make them so. An alert speaks about risk,
like a forecast of a small chance of rain, which a dry day does not disprove.
Among patients on no medicine, a heart attack or
stroke followed 0.3 in 100 visits below the limit,
and 1.3 in 100 alerts. All quiet visits, treated
patients included, come to 0.8.

These shares say whom the rule picked. They cannot say what a medicine would
have changed, which is [a different question](/lectures/causal-inference/question/), nor
what to do for any patient. Also, 356 patients stopped coming,
and the file knows nothing of them afterwards. Their silence is no good news,
and a missed visit is no reason to blame anybody.

{{% lectures/code %}}

``` r
clinic <- read.csv("../../data/clinic.csv") # simulated
beep <- clinic$pressure >= 140 & clinic$medicine == 0
c(alerts = sum(beep), visits = nrow(clinic),
  patients = length(unique(clinic$patient[beep])))
```

      alerts   visits patients 
       10819    26090     2069 

{{% lectures/then %}}
How many alerts in a morning with 20 patients?
{{% /lectures/then %}}

``` r
low <- clinic$pressure < 140 & clinic$medicine == 0
followed <- c(alert = mean(clinic$event[beep]),
              quiet = mean(clinic$event[!beep]),
              untreated_below = mean(clinic$event[low]))
round(100 * followed, 2)
```

              alert           quiet untreated_below 
               1.28            0.79            0.33 

{{% /lectures/code %}}

## Every repair costs something

Four ideas arrive before the coffee is cold. The doctor would raise the limit to
160, and the records officer would wait until two visits in a row agree. The
statistician, who wants to know what every count rests on, would beep once and
then stay silent until a visit has passed with no reason to beep. You would send
it only to somebody who can act.

The first three change which visits beep, so we can count what they save and
what they miss. The rule as written had an alert at the visit just before
139 of the file's 260 heart attacks and
strokes, which we now call events.

{{% lectures/walkthrough id="2" %}}
What does raising the limit to 160 buy, and what does it cost?
<!--slot-->

1.  Count the alerts that disappear.

    10,819 − 1,815 =
    9,004

2.  Count the events that lose their alert just before.

    139 − 47 =
    92

3.  Divide the first by the second.

    9,004 /
    92 =
    98

{{% lectures/result %}}

Each warning given up silences about
98
alerts. Whether that is a good price, arithmetic cannot say.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

<a href="#tbl-repairs" class="quarto-xref">Table 1</a> counts each repair.

{{% lectures/table id="tbl-repairs" %}}

<div class="table-scroll">

| Rule             | Alerts | Just before | Ever before |
|:-----------------|-------:|------------:|------------:|
| 140 or higher    | 10,819 |         139 |         219 |
| 160 or higher    |  1,815 |          47 |          99 |
| Two visits agree |  7,727 |         108 |         162 |
| Once, then quiet |  3,092 |          31 |         219 |

</div>

<!--slot-->
Table 1: Simulated clinic. How many of its 260 heart attacks and strokes had had an alert, at the visit just before or at any visit up to then.
{{% /lectures/table %}}

With the higher limit an event follows 2.6
alerts in 100 instead of 1.3, and most of
what the first rule caught is missed. Waiting for two visits saves less and loses
less. Beeping once is the odd one. Just before the event it had warned of only
31, yet at some visit up to then it had warned of
all 219 that the first rule ever did.

The doctor says that a warning from a year ago no longer counts. "I forget." The statistician answers that hearing it twelve times is how people learn
to forget. Sensible people differ, and our file cannot settle it, because it
records nobody's memory.

Your own idea changes who is interrupted, since one box shown to clerk, nurse and
doctor is three interruptions.

{{% lectures/takeaway %}}

On the practice clinic the rule fired 10,819 times and had warned, at
the visit just before, of 139 of
260 events. A limit of 160 leaves
1,815 alerts and warns of
47. Every way of beeping less misses something,
so choose on purpose what to miss and write it down.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Two names from screening, and every limit at once
<!--slot-->

The share of events that had an alert at the visit before is the rule's
**sensitivity**: 53%
as written, and
18% at 160. The share
of alerts that were followed by an event is its
**positive predictive value**. Both are explained in
[Nobody Told Me](/lectures/community-epidemiology/measurement/) and
[Test Everybody?](/lectures/community-epidemiology/screening/). Here the unit counted is a
visit, the outcome has a horizon of one visit, and one patient gives many
visits, so these are not the usual figures of a test.

The limit need not be 140 or 160. <a href="#fig-limits" class="quarto-xref">Figure 1</a> tries five.

<figure id="fig-limits">
<img src="figures/fig-limits-1.svg" alt="A line with five points, for limits of 140 to 180. From 140, at 10,819 alerts and 139 events, it falls through 150 and 160 to 170 and 180, with hardly any alerts and almost no events." loading="lazy">
<figcaption>Figure 1: Simulated clinic. Each point is one limit. Fewer alerts come with fewer events that had an alert at the visit just before.</figcaption>
</figure>
{{% lectures/code %}}

``` r
library(ggplot2)
limits <- seq(140, 180, 10)
sweep <- data.frame(limit = limits, t(sapply(limits, function(l) {
  score(clinic$pressure >= l & clinic$medicine == 0)
})))
ggplot(sweep, aes(alerts, at_visit)) +
  geom_line() +
  geom_point(size = 3) +
  geom_text(aes(label = limit,
                hjust = ifelse(limit < 180, 1.2, -0.3),
                vjust = ifelse(limit < 180, -0.5, 1.1))) +
  scale_x_continuous(limits = c(-1200, 11500)) +
  scale_y_continuous(limits = c(-10, 155)) +
  labs(x = "Alerts", y = "Events warned just before")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# the value one visit earlier, for the same patient
before <- function(x, none) {
  same <- c(FALSE, diff(clinic$patient) == 0)
  ifelse(same, c(none, head(x, -1)), none)
}
high160 <- clinic$pressure >= 160 & clinic$medicine == 0
two <- beep & before(clinic$pressure, 0) >= 140
once <- beep & !before(beep, FALSE)
```

``` r
score <- function(a) {
  so_far <- ave(as.integer(a), clinic$patient, FUN = cummax)
  c(alerts = sum(a), followed = mean(clinic$event[a]),
    at_visit = sum(clinic$event[a]),
    ever = sum(clinic$event[so_far == 1]))
}
rules <- rbind(as_written = score(beep), limit_160 = score(high160),
               two_visits = score(two), once = score(once))
round(rules, 3)
```

               alerts followed at_visit ever
    as_written  10819    0.013      139  219
    limit_160    1815    0.026       47   99
    two_visits   7727    0.014      108  162
    once         3092    0.010       31  219

{{% lectures/then %}}
Two names from screening, and every limit at once
{{% /lectures/then %}}
{{% /lectures/code %}}

## People stop hearing

A rule can also go quiet when nobody changes it at all. The village stopped
answering the shepherd boy who cried wolf, and people who hear a computer too
often do the same. This is **alert fatigue**. <a href="#fig-repeat" class="quarto-xref">Figure 2</a> shows how often our
rule cried about one person.

<figure id="fig-repeat">
<img src="figures/fig-repeat-1.svg" alt="Bar chart of the number of patients by how many alerts they had, from 1 to 12. The bar is highest at one alert, about 340, falls to about 110 at eight to ten, and rises a little to 142 at twelve." loading="lazy">
<figcaption>Figure 2: Simulated clinic. Of the patients with at least one alert, 142 had one at each of their 12 visits.</figcaption>
</figure>

To **override** an alert is to carry on despite it. A review of studies of drug safety
warnings found them overridden in 49 to 96 of 100 cases, apart from serious
warnings about overdose, overridden about 1 time in 4.[^1] An override may well be right, say when the patient has taken
the drug before without harm. In one study gathered there, reviewers agreed with
the doctor in 96 of 100 overrides of valid warnings. A high override rate is a
reason to look at the rule, and no charge against the doctor.

A study of 112 clinicians in primary care found that a quarter to a third of
alerts and reminders were repeats for the same patient within a year. Each
extra reminder at a visit went with a 30% lower chance of accepting one, and
each five points more in the share of repeats with a 10% lower chance.[^2] It was no
experiment, so other things may lie behind some of this.

{{% lectures/code %}}

``` r
library(ggplot2)
times <- as.vector(table(clinic$patient[beep]))
ggplot(data.frame(times), aes(times)) +
  geom_bar() +
  scale_x_continuous(breaks = 1:12) +
  labs(x = "Alerts about one patient", y = "Patients")
```

{{% /lectures/code %}}

## What the helpful ones had in common

A review gathered 70 trials, up to 2003, in which chance decided who got
decision support.[^3] About two in three of the comparisons improved what
clinicians did. Four features marked those out. The help came by itself as part
of the usual work, it came at the time and place of the decision, it recommended
something instead of only describing, and a computer produced it. With all four,
30 of 32 systems improved practice, against 18 of 39 with one or more missing. That is
what clinicians did, a step short of patients doing better.

A common checklist asks for **five rights**: the right information, person,
form, channel and moment.[^4] Our beep gives thin information, one number. It
should reach somebody who can decide about a medicine, while the patient is
there. The form is a trade-off. In a small laboratory study of 12 prescribers, a
box that stopped the work was noticed and resented, while a quiet note at the
side of the screen annoyed less and was often missed.

One hospital's advice says that changing direction is easier than
stopping.[^5] When its ordering screen began to suggest three doses a day of
a drug instead of four, the share of orders for three went from 6 to 75 in 100,
without a single beep.

So support is more than alarms. A ready set of orders, a reminder on a list, a
calculator and a good picture all count. <a href="#fig-display" class="quarto-xref">Figure 3</a> pictures the patient
whose pressure crosses our limit most often.

<figure id="fig-display">
<img src="figures/fig-display-1.svg" alt="Blood pressure over 12 visits, moving between 131 and 149 mm Hg around a dashed line at 140. Visits at or above the line are marked as alerts, six of them, separated by quiet visits below it." loading="lazy">
<figcaption>Figure 3: Simulated. One patient who took no medicine. The pressure hovers about the limit, so the rule beeps, falls silent and beeps again.</figcaption>
</figure>
{{% lectures/deeper %}}
How much weight the four features can bear
<!--slot-->

The trials gave decision support by chance, but they did not give its features
by chance. A feature that goes with success may travel with something else, such
as a keener clinic. The review's statistical model cannot rule that out, and
some of its groups were small: none of the systems that clinicians had to go and
ask succeeded, but there were few of them. A few trials did compare one system
with and without an added part, and found gains from feedback on performance,
from sharing the advice with patients, and from asking for a reason when advice
was not followed.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
crossings <- sapply(split(clinic, clinic$patient), function(d) {
  if (any(d$medicine == 1)) 0 else sum(diff(d$pressure >= 140) != 0)
})
one <- subset(clinic, patient == names(which.max(crossings)))
one$rule <- ifelse(one$pressure >= 140, "alert", "quiet")
ggplot(one, aes(visit + 1, pressure)) +
  geom_hline(yintercept = 140, linetype = "dashed") +
  geom_line(colour = "grey60") +
  geom_point(aes(colour = rule, shape = rule), size = 3.5) +
  scale_colour_manual(values = c(alert = "#8a4b00",
                                 quiet = "#0f7981")) +
  scale_shape_manual(values = c(alert = 17, quiet = 16)) +
  scale_x_continuous(breaks = 1:12) +
  labs(x = "Visit", y = "Blood pressure (mm Hg)",
       colour = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## The rule believes what it is told

To see what happens when the rule cannot read what it is given, we break the file ourselves in two ways. A tenth of the visits send
the pressure in kilopascals, another unit, and lose the unit, so that 160
arrives as 21. Or, separately, the pharmacy sends the medicine
under a name the rule does not know.

{{% lectures/table %}}
<div class="table-scroll">

| What reaches the rule                   | Alerts |
|:----------------------------------------|-------:|
| The file as it is                       | 10,819 |
| A tenth of pressures without their unit |  9,758 |
| Medicine under an unknown name          | 18,333 |

</div>
<!--slot-->
Simulated clinic, broken on purpose, with the same rule throughout.
{{% /lectures/table %}}

With units lost, 1,061 alerts vanish, and the
silence looks just like a healthy patient. With the medicine unrecognised, it
invents 7,514 alerts about people who already take
one. See
[Two Hundred of What?](/lectures/interoperability/laboratory/) on units and
[Lost in Translation](/lectures/interoperability/mapping/) on names that do not
match.

The cure is to carry the unit, to match the names, and to let the rule give
three answers, so that "cannot tell" joins "alert" and "quiet".

In the first experiment 1,444 visits become
"cannot tell", and 1,061 of them would have beeped.

A rule with only two answers would have passed every one of them as quiet.

Nor should a good rule be typed again in every program. **Clinical Quality
Language** (CQL), from the standards body HL7, writes rules as text that
different systems can run.[^6] In release 1.5, current in 2023, ours reads:

    define "Beep":
      "Pressure" >= 140 'mm[Hg]'
      and not exists "Medicines"

The unit is inside the rule. The quoted names are defined elsewhere, where the
clinic's own codes come in. A pressure without a unit makes the comparison
unknown, and a program that beeps only on "yes" stays quiet unless somebody
writes what to do then.

**CDS Hooks** (version 2.0, 2022, also HL7; CDS is clinical decision support)
settles when to ask.[^7] At a set moment, such as when a record is opened, a
record system calls a rule service, which answers with **cards**. Here is one,
as named values (a format called JSON).

    {
      "cards": [
        {
          "summary": "Pressure high",
          "indicator": "info",
          "source": {
            "label": "Clinic rule"
          }
        }
      ]
    }

It gives a summary, its urgency and who is speaking. The record system can
report back that a card was overridden, and why.

{{% lectures/deeper %}}
What the two specifications say
<!--slot-->

In CQL, two quantities can be compared if they measure the same kind of thing,
even in different units. So a pressure that arrives in kilopascals **with** its
unit is converted and judged correctly. A number without a unit is treated as a
plain number, which cannot be compared with a pressure, and the result is
"null", CQL's word for unknown. "Unknown and no" is no, so a patient on a
medicine is still quiet; "unknown and yes" stays unknown.

In CDS Hooks the named moments are called hooks, for instance `patient-view` and
`order-sign`. A card's summary has fewer than 140 characters. Its urgency is one
of `info`, `warning` or `critical`. Both are standards for how to ask and
answer. Neither says whether a rule is any good.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(2023)
tenth <- sample(nrow(clinic), round(nrow(clinic) / 10))
lost <- seq_len(nrow(clinic)) %in% tenth
bare <- clinic$pressure
bare[lost] <- bare[lost] / 7.50062 # kilopascals, unit lost
unit_lost <- bare >= 140 & clinic$medicine == 0
unmapped <- clinic$pressure >= 140 # no medicine is recognised
c(as_it_was = sum(beep), unit_lost = sum(unit_lost),
  unmapped = sum(unmapped))
```

    as_it_was unit_lost  unmapped 
        10819      9758     18333 

``` r
answer <- ifelse(beep, "alert", "quiet")
answer[lost & clinic$medicine == 0] <- "cannot tell"
table(answer)
```

    answer
          alert cannot tell       quiet 
           9758        1444       14888 

``` r
rule <- c('define "Beep":',
          "  \"Pressure\" >= 140 'mm[Hg]'",
          '  and not exists "Medicines"')
```

``` r
card <- list(summary = "Pressure high", indicator = "info",
             source = list(label = "Clinic rule"))
reply <- list(cards = list(card))
```

{{% /lectures/code %}}

## A name beside the rule

One day the rule will be wrong, because a list changes, a device sends something
new, or the advice behind it moves on. Somebody then has to answer for it. For
models that learn,
[Who Answers for It?](/lectures/artificial-intelligence/practice/) takes up the
same matter.

The same hospital advises that each area of decision support have a named person
who reviews it, and that responses be counted. For suggestions that call for
action it aimed at more than about 60 in 100 followed, a figure it says was
reached "empirically and somewhat arbitrarily".

{{% lectures/table %}}
<div class="table-scroll">

| Question                 | For our alert                                |
|:-------------------------|:---------------------------------------------|
| Who owns it?             | A named doctor                               |
| What may it miss?        | The events its repair gives up, written down |
| When is it reviewed?     | On a date set now                            |
| What is counted?         | Alerts, overrides and reasons, cannot tell   |
| When is it switched off? | When nobody heeds it and nobody can fix it   |

</div>
<!--slot-->
What to write beside every rule, before it is switched on.
{{% /lectures/table %}}

The doctor reads down the sheet and stops at what the rule may miss. "So it will still
miss some," says the doctor. "Every way of beeping less does," says the records
officer, "and now it is written where you can read it. The rule also says when it
cannot tell." The doctor thinks about that for a while, and writes a name beside
the first question. It is the doctor's own.

[^1]: van der Sijs H, Aarts J, Vulto A, Berg M (2006). Overriding of drug
    safety alerts in computerized physician order entry. *Journal of the American
    Medical Informatics Association*, 13(2), 138-147.
    <https://doi.org/10.1197/jamia.M1809>

[^2]: Ancker JS, Edwards A, Nosal S, Hauser D, Mauer E, Kaushal R (2017).
    Effects of workload, work complexity, and repeated alerts on alert fatigue in
    a clinical decision support system. *BMC Medical Informatics and Decision
    Making*, 17, 36. <https://doi.org/10.1186/s12911-017-0430-8>

[^3]: Kawamoto K, Houlihan CA, Balas EA, Lobach DF (2005). Improving
    clinical practice using clinical decision support systems: a systematic
    review of trials to identify features critical to success. *BMJ*, 330, 765.
    <https://doi.org/10.1136/bmj.38398.500764.8F>

[^4]: Blecker S, Pandya R, Stork S, Mann D, Kuperman G, Shelley D, Austrian JS
    (2019). Interruptive versus noninterruptive clinical decision support:
    usability study. *JMIR Human Factors*, 6(2), e12469.
    <https://doi.org/10.2196/12469>. It is also the source of the small study in
    the next paragraph, and it credits the five rights to a guidebook by
    J. Osheroff.

[^5]: Bates DW, Kuperman GJ, Wang S, et al. (2003). Ten commandments for
    effective clinical decision support: making the practice of evidence-based
    medicine a reality. *Journal of the American Medical Informatics
    Association*, 10(6), 523-530. <https://doi.org/10.1197/jamia.M1370>

[^6]: HL7 International. *Clinical Quality Language (CQL)*, release 1.5,
    Appendix B, reference (ballot text of 2020).
    <https://cql.hl7.org/2020May/09-b-cqlreference.html>

[^7]: HL7 International and Boston Children's Hospital. *CDS Hooks*,
    version 2.0. <https://cds-hooks.hl7.org/2.0/>
