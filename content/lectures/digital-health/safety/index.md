---
title: A Small Update on Tuesday
description: >-
  One changed line makes a list of allergies that never arrived look like no
  allergies at all. Sixty simulated changes and a hazard log worked by hand show
  how to try a change, take it back and write down what could hurt.
date: 2024-03-02T00:00:00.000Z
weight: 90
tags:
  - digital-health
  - safety
  - software
  - r
math: true
params:
  kind: lecture
---


At a quarter past eight on a Tuesday the engineer has good news. An **update**,
a new version of part of a program put in place of the old one, went in
overnight. The engineer changed one line of it, so that a patient's record opens
a little faster.

It does. At nine the doctor opens one, and under *Allergies* there is a blank
box. The doctor starts on a prescription. The patient mentions that penicillin
once put them in hospital.

This is the heart clinic where you look after the numbers, in the invented
province whose ministry wants
[a record from every place of care](/lectures/digital-health/landscape/). The province's programs share computers and services,
which we call the platform. One program keeps the list of allergies, and the new
line told the screen not to wait long for it. That morning the list did not
arrive in time, so a patient with no allergies and a patient whose list was
missing got the same empty box.

By ten the old version is back and so is the list. "That change was mine," says
the engineer. The doctor wants to know how a small update that did what it
promised could nearly give somebody penicillin.

## Try it on a copy first

The engineer's first answer is that a change should be tried on a **copy**, a
second set of the programs with made-up patients, where it can go wrong without
hurting anybody, as in a dress rehearsal. To see how much it helps, we
let the computer make up a year of changes to the platform, 2023. For each
change it records how large it was, whether it was urgent, whether it was tried
on a copy first and whether it failed, meaning that it stopped the platform.

Of the 60 changes, 40 were tried on a copy first, and
5 of those failed, or 12%. Of the 20 that
went straight in, 8 failed, or 40%.

{{% lectures/keynumber %}}
8 of 20
<!--slot-->

changes that went in untried failed in our simulated year, against
5 of 40 tried on a copy first.

{{% /lectures/keynumber %}}

With so few changes, the gap between the two shares could plausibly be anything from 5 to
50 percentage points (a 95% confidence interval, taking it
that one failure tells us nothing about the next change).

People also chose which changes to try, so the two piles may differ in other
ways too.

Urgency is one. Only 3 of the 12
urgent changes were tried, against 37 of the other
48, and urgent ones failed more often. So the untried pile holds
more of the hurried work. Size might matter too, since large changes failed
4 times in 11 and the rest
9 times in 49. <a href="#tbl-like" class="quarto-xref">Table 1</a> therefore
compares like with like.

{{% lectures/table id="tbl-like" %}}

<div class="table-scroll">

| Changes    | Tried on a copy | Not tried |
|:-----------|----------------:|----------:|
| Small      |         3 of 21 |    2 of 5 |
| Medium     |         1 of 12 |   3 of 11 |
| Large      |          1 of 7 |    3 of 4 |
| Not urgent |         5 of 37 |   4 of 11 |
| Urgent     |          0 of 3 |    4 of 9 |

</div>

<!--slot-->
Table 1: Simulated changes: how many failed, out of how many. In each row the tried ones failed less often.
{{% /lectures/table %}}

In every row the untried changes did worse. Among the changes that were not
urgent, 14% of the tried failed and
36% of the untried, a narrower gap than before. But the
rows are very thin: one large change counted the other way moves a share by 14
to 25 points.

It is no proof. We cannot see who made each change or what it touched,
and people who stop to try one may take care in other ways. A trial costs some
hours, and our advice is to spend them, urgent or not.

{{% lectures/deeper %}}
The interval, and the truth behind the sixty changes
<!--slot-->

The interval is Newcombe's: it takes the uncertainty of each share (Wilson's
interval) and combines the two, which behaves better than the textbook formula
when counts are this small. A test of the same table asks a narrower question.

If trying made no difference and nothing else set the two piles apart, a gap
this large or larger, in either direction, would turn up in about
2 years in 100 (p = 0.02).

The script that made the data is in the course's files. It gives a larger change
a higher chance of failing, then halves that chance for a change that was tried
and raises it by a quarter for one that was not. So untried changes fail 2.5
times as often. Urgency has no effect of its own: it only makes a trial less
likely, so the narrower gap among calm changes was luck. Our year shows
3.2 times. To see how far one year can stray, we
ran 10,000 more with the same changes and chances.

In 98 years of 100 the untried changes come out worse.
In the others the year's counts would hide an effect that we know is there.

{{% lectures/code %}}

``` r
test <- fisher.test(with(releases, table(tried, failed)))
test$p.value
```

    [1] 0.02172186

``` r
set.seed(90)
base <- c(small = 0.10, medium = 0.26, large = 0.52)
chance <- base[releases$size] *
  ifelse(releases$tried == 1, 0.5, 1.25)
worse <- replicate(10000, {
  failed <- runif(nrow(releases)) < chance
  mean(failed[releases$tried == 0]) >
    mean(failed[releases$tried == 1])
})
mean(worse)
```

    [1] 0.9819

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
releases <- read.csv("../files/releases.csv")
with(releases, table(tried, failed))
```

         failed
    tried  0  1
        0 12  8
        1 35  5

``` r
n <- tapply(releases$failed, releases$tried, length)  # 0, then 1
k <- tapply(releases$failed, releases$tried, sum)
p <- k / n                        # share that failed
gap <- unname(p["0"] - p["1"])    # not tried minus tried

# Newcombe's interval: join the Wilson intervals of the two shares
wilson <- function(k, n, z = 1.96) {
  mid <- (k + z^2 / 2) / (n + z^2)
  half <- z * sqrt(k * (n - k) / n + z^2 / 4) / (n + z^2)
  c(low = mid - half, high = mid + half)
}
a <- wilson(k[["0"]], n[["0"]])
b <- wilson(k[["1"]], n[["1"]])
ci <- unname(c(
  gap - sqrt((p["0"] - a["low"])^2 + (b["high"] - p["1"])^2),
  gap + sqrt((a["high"] - p["0"])^2 + (p["1"] - b["low"])^2)))
round(100 * c(gap = gap, low = ci[1], high = ci[2]))
```

     gap  low high 
      28    5   50 

``` r
urgent <- releases$urgent == 1
large <- releases$size == "large"
table(urgent, tried = releases$tried)
```

           tried
    urgent   0  1
      FALSE 11 37
      TRUE   9  3

``` r
table(size = releases$size, tried = releases$tried)
```

            tried
    size      0  1
      large   4  7
      medium 11 12
      small   5 21

``` r
tapply(releases$failed, releases$urgent, mean)
```

            0         1 
    0.1875000 0.3333333 

``` r
tapply(releases$failed, large, mean)
```

        FALSE      TRUE 
    0.1836735 0.3636364 

``` r
# among the changes that were not urgent, by tried
calm <- tapply(releases$failed[!urgent],
               releases$tried[!urgent], mean)
calm
```

            0         1 
    0.3636364 0.1351351 

``` r
count <- function(rows, tried) {
  f <- releases$failed[rows & releases$tried == tried]
  paste(sum(f), "of", length(f))
}
groups <- list(Small = releases$size == "small",
               Medium = releases$size == "medium",
               Large = large, `Not urgent` = !urgent,
               Urgent = urgent)
like <- data.frame(
  changes = names(groups),
  tried = sapply(groups, count, tried = 1),
  untried = sapply(groups, count, tried = 0))
like
```

                  changes   tried untried
    Small           Small 3 of 21  2 of 5
    Medium         Medium 1 of 12 3 of 11
    Large           Large  1 of 7  3 of 4
    Not urgent Not urgent 5 of 37 4 of 11
    Urgent         Urgent  0 of 3  4 of 9

{{% lectures/then %}}
The interval, and the truth behind the sixty changes
{{% /lectures/then %}}
{{% /lectures/code %}}

## A way back

Tried changes failed too, 5 of them, so it matters how long a bad
change stays in place.

Updates caused 13 of the 44 stops in the simulated
year, counted in [Ninety-Nine Per Cent](/lectures/digital-health/reliability/).
They cost 1,495 of the 4,422 lost
minutes, more than any other cause.

Some ended when the old version was put back, as the engineer did on Tuesday.
This is a **rollback**, like keeping the old lock in a drawer and fitting it
again when the new one jams. The others were mended with the new version in
place.

<figure id="fig-back">
<img src="figures/fig-back-1.svg" alt="Two panels of horizontal bars, one bar for each stop. The seven stops ended by taking the update back are mostly under an hour, the longest 110 minutes. The six mended with the update in place run from about 100 to 260 minutes." loading="lazy">
<figcaption>Figure 1: Simulated: every stop that an update caused in 2023. The dashed line is the median of each group.</figcaption>
</figure>

In the middle case (the median) the 7 changes taken back stopped
the platform for 34 minutes, the 6 mended
as they stood for about 210 (<a href="#fig-back" class="quarto-xref">Figure 1</a>). The rollback
may not deserve all the credit, since the faults that could be taken back may
have been simpler.

A way back has to be built beforehand. A change to how records are stored may
not go back without losing what was typed since. Find that out on the copy.

Changes should be small and go in one at a time, so that there is one suspect.
Each goes to a few places first and to the rest after somebody has watched it. Google's operations engineers
report that roughly 70% of outages come from changes to a running system, and
answer by rolling changes out gradually, noticing problems quickly and rolling
back safely.[^1]

{{% lectures/code %}}

``` r
outages <- read.csv("../files/outages.csv")
stops <- merge(outages, releases[c("release", "undone")],
               by = "release")   # the stops an update caused
c(stops = nrow(stops), minutes = sum(stops$minutes),
  of = sum(outages$minutes))
```

      stops minutes      of 
         13    1495    4422 

``` r
tapply(outages$minutes, outages$cause, sum)
```

    expired certificate             network               power              server 
                    640                 725                 558                 716 
      too many requests              update 
                    288                1495 

``` r
taken <- table(stops$undone)    # 1: taken back
middle <- tapply(stops$minutes, stops$undone, median)
rbind(stops = taken, median = middle)
```

               0  1
    stops    6.0  7
    median 209.5 34

``` r
library(ggplot2)
stops <- stops[order(stops$minutes), ]
ways <- c("Old version put back", "Mended with the new one in")
stops$way <- factor(ways[2 - stops$undone], ways)
# place of each stop within its group, shortest first
stops$rank <- ave(stops$minutes, stops$way, FUN = seq_along)
mid <- aggregate(minutes ~ way, data = stops, FUN = median)
ggplot(stops, aes(minutes, rank)) +
  geom_segment(aes(x = 0, xend = minutes, yend = rank),
               colour = "#0f7981", linewidth = 3.5) +
  geom_vline(aes(xintercept = minutes), data = mid,
             linetype = "dashed", colour = "#161c26") +
  facet_wrap(~way, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = 0:4 * 60) +
  labs(x = "Minutes until the platform was back", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## Some faults stop nothing

The Tuesday fault appears in neither count. The platform stayed up, so a year
of changes like ours would have scored that update as a success.

For the others there are **incident reports**, the forms people fill in when
something goes wrong or nearly does. One study sorted 436 events involving
health information technology, reported to the United States regulator of
medical devices from 2008 to mid 2010. Of these, 46 were linked to harm to a
patient, four of them to a death. In one, allergy information typed in by hand
was overwritten during an automatic update, and a patient was given the wrong
medicine and had an allergic reaction.[^2]

Another study took 850 events from England's national programme for health
computing, 2005 to 2011. Of these, 22 were linked to harm, including three
deaths.[^3] A review of 34 studies found actual or possible harm
reported in 18. Such evidence, its authors found, shows the kinds of problem far
better than how often they happen.[^4]

Could testing have found our fault? On the copy, the program that keeps the
allergies is always awake and answers at once. The engineer switches it off on
purpose and gets the blank box again, which proves the fault. Even so, as the
computer scientist Edsger Dijkstra put it, testing can show that faults are there
but can never show that none are left.[^5]

{{% lectures/deeper %}}
How many trials before a rare fault shows itself?
<!--slot-->

Suppose a fault appears once in 200 openings of a record, at random. The number
is invented. The chance that \(n\) openings on a copy all go well is

$$(1 - p)^n$$

with \(p\) the chance of the fault at one opening, here 1 in 200.

A test of 10 openings misses the fault
95% of the time, and one of 100 still misses it
61% of the time. With 600 it slips through about
5 times in 100. A clean test of \(n\) openings speaks
only about faults much more common than 1 in <span class="lc-nowrap">\(n\).</span> And if the fault needs
something that the copy never does, such as a slow answer, then no number of
openings will find it.

{{% lectures/code %}}

``` r
openings <- c(10, 100, 600)
missed <- (1 - 1 / 200)^openings
round(100 * missed)
```

    [1] 95 61  5

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Write it down before it happens

A list of what could go wrong, what will be done about it and who has agreed is
a **hazard log**. A **hazard** is a possible source of harm to a patient.

England has a standard for those who put health software to use.[^6] It asks
for such a log, for a **clinical safety officer** (a registered clinician who
sees that the process is followed) and for top management to accept the risk
that remains. It covers updates too.[^7] These are English rules; elsewhere,
ask.

Its guidance gives an example of two scales. One says how bad the harm would be,
from minor through significant, considerable and major to catastrophic. The other
says how likely it is, from very low to very high. A table turns each pair into a
risk from 1, acceptable, to 5, unacceptable.

{{% lectures/walkthrough id="1" %}}
What goes into the log for the blank box?
<!--slot-->

1.  **What can go wrong.** The list does not arrive, and the screen shows the
    empty box of a patient with no allergies.

2.  **What could follow.** A patient gets a medicine they are allergic to.

3.  **How bad.** One patient could die of it. On this scale that is major.

4.  **How likely, as built.** We judge it medium, meaning possible. Medium and
    major give 3, which the table calls "undesirable", to be removed or
    reduced.

5.  **What we do.** The screen says "Allergies not loaded. Ask the patient", in a
    form nobody could take for "No known allergies". Before every change we switch
    the list off on the copy and look. Staff learn what the message means. The
    engineer owns this, with a date.

6.  **Rate it again.** How bad stays major. With the message built in, we judge
    harm very unlikely. That gives 2.

7.  **Who signs.** The clinical safety officer approves the log. The director
    accepts the risk that remains.

{{% lectures/result %}}

The risk goes from 3 to 2 on a scale of 5.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
severity <- c("Minor", "Significant", "Considerable", "Major",
              "Catastrophic")
likelihood <- c("Very low", "Low", "Medium", "High", "Very high")
risk <- matrix(c(1, 1, 2, 2, 3,
                 1, 2, 2, 3, 4,
                 2, 2, 3, 3, 4,
                 2, 3, 3, 4, 5,
                 3, 4, 4, 5, 5), nrow = 5, byrow = TRUE,
               dimnames = list(likelihood, severity))
risk
```

              Minor Significant Considerable Major Catastrophic
    Very low      1           1            2     2            3
    Low           1           2            2     3            4
    Medium        2           2            3     3            4
    High          2           3            3     4            5
    Very high     3           4            4     5            5

``` r
now <- risk["Medium", "Major"]
after <- risk["Very low", "Major"]
```

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

In <a href="#fig-matrix" class="quarto-xref">Figure 2</a> the hazard moves sideways only, because a message cannot make an
allergic reaction milder. Had we merely told staff to be careful, we might have
claimed "low", and the risk would have stayed at 3.

<figure id="fig-matrix">
<img src="figures/fig-matrix-1.svg" alt="A grid of five likelihoods across and five severities up, each square holding a risk from 1 to 5. In the row for major harm, an arrow runs from the square for medium likelihood, risk 3, left to the square for very low likelihood, risk 2." loading="lazy">
<figcaption>Figure 2: The guidance’s example table, with our judgement of the blank box before and after the remedy.</figcaption>
</figure>

These are judgements written as digits, meant to start the argument early. The
guidance says that the chance of a software fault cannot be counted and asks for
a reasonably pessimistic judgement. Ask, too, what the
remedy might break, since a message that appears all day gets clicked past, like many
[alerts](/lectures/interoperability/decision-support/).

The same screen can mislead in other ways, and a real log lists each of them.

{{% lectures/deeper %}}
Three more lines for the same feature
<!--slot-->

Our judgements again, before any new remedy. Another team could rate them
differently and should say why.

{{% lectures/table %}}
<div class="table-scroll">

| What can go wrong                     | How likely | Risk |
|:--------------------------------------|:-----------|-----:|
| Part of the list looks like all of it | Low        |    3 |
| Yesterday's list is shown as today's  | Low        |    3 |
| Another patient's list is shown       | Very low   |    2 |

</div>
<!--slot-->
All three rated major for how bad.
{{% /lectures/table %}}

A remedy goes through the same table. Keeping yesterday's copy to show when the
other program is down would cure the blank box and feed the second line, so its
label needs a date on it.

{{% lectures/code %}}

``` r
more <- data.frame(
  hazard = c("Part of the list looks like all of it",
             "Yesterday's list is shown as today's",
             "Another patient's list is shown"),
  likely = c("Low", "Low", "Very low"))
more$risk <- risk[cbind(more$likely, "Major")]
more
```

                                     hazard   likely risk
    1 Part of the list looks like all of it      Low    3
    2  Yesterday's list is shown as today's      Low    3
    3       Another patient's list is shown Very low    2

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cells <- as.data.frame(as.table(risk))
names(cells) <- c("likely", "bad", "risk")
marked <- cells$bad == "Major" &
  cells$likely %in% c("Very low", "Medium")
ggplot(cells, aes(likely, bad)) +
  geom_tile(aes(fill = risk), colour = "white", linewidth = 1) +
  geom_tile(data = cells[marked, ], fill = NA,
            colour = "#161c26", linewidth = 1.2) +
  geom_text(aes(label = risk)) +
  annotate("segment", x = 2.75, xend = 1.3, y = 4.28, yend = 4.28,
           linewidth = 0.9,
           arrow = arrow(length = unit(7, "pt"),
                         type = "closed")) +
  annotate("text", x = c(3, 1), y = 3.74,
           label = c("now", "after")) +
  scale_fill_gradient(low = "#eef4f4", high = "#d9a066",
                      guide = "none") +
  scale_x_discrete(labels = function(x) sub(" ", "\n", x)) +
  labs(x = "How likely", y = NULL, subtitle = "How bad") +
  theme(panel.grid.major = element_blank(),
        plot.title.position = "plot")
```

{{% lectures/then %}}
Three more lines for the same feature
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ask how, not who

Had the patient said nothing, a wrong prescription would have been followed by
an **incident review**. We hold one anyway. "Who changed
the line?" has a quick answer, and asking only that gets fewer reports next
time. "How did that line reach every screen without anybody seeing an empty box?"
turns up work to do. The copy's list always answered, the box looked the same
when it knew nothing, and the change went everywhere at once.

Engineers at Google call such a review **blameless**, meaning that it looks for
causes and accuses no person or team of behaving badly.[^8] Write down what people
could see at the time, what will change, who does it and by when. Tell the maker
of the software.

## Is the screen a medical device?

The director asks whether our record is now a **medical
device**, with the legal duties that follow. In the European Union the answer turns on purpose. Under
Regulation (EU) 2017/745 software can be one, when "intended by the manufacturer
to be used" for people for "specific medical purposes", such as "diagnosis,
prevention, monitoring, prediction, prognosis, treatment or alleviation of
disease".[^9] Guidance from a group of the member states' authorities adds
that an electronic record which simply replaces the paper file is not one,
though a module in it, for medicines say, might be.[^10]

{{% lectures/deeper %}}
Which class of device would it be?
<!--slot-->

Devices are sorted into classes by risk. Rule 11, in the regulation's Annex
VIII, puts "software intended to provide information which is used to take
decisions with diagnosis or therapeutic purposes" in class IIa, or higher where
a decision could do grave harm. Higher classes get more outside checking.

{{% /lectures/deeper %}}

So a screen that only shows what was typed is likely to be outside, and a
program that checks each prescription against the allergies is much nearer to
being inside. Somebody who knows the law must say, other countries have other
rules, and the hazard log is written either way.

## What the box says now

By Friday the screen has a new message. When the list fails to arrive, the box
reads "Allergies not loaded. Ask the patient." The engineer has switched the list
off on the copy and read the message aloud to the doctor. Next week they will do
the same for every other screen that a clinical decision leans on.

So a small update can harm somebody by stopping the screens, which everybody
notices, or by changing what a screen means while everything seems to work.

{{% lectures/takeaway %}}

In the simulated year 8 of 20 untried changes failed
against 5 of 40 tried on a copy. Our blank box stopped nothing. The message that says the list did not load takes its risk from
3 to 2 on a scale of 5.

{{% /lectures/takeaway %}}

In the hazard log, against that line, the engineer has written their own name and
a date.

[^1]: Treynor Sloss B (2016). Introduction. In: Beyer B, Jones C, Petoff J,
    Murphy NR (Eds.), *Site Reliability Engineering*. O'Reilly.
    <https://sre.google/sre-book/introduction/>

[^2]: Magrabi F, Ong MS, Runciman W, Coiera E (2012). Using FDA reports to
    inform a classification for health information technology safety problems.
    *Journal of the American Medical Informatics Association*.
    <https://doi.org/10.1136/amiajnl-2011-000369>

[^3]: Magrabi F, Baker M, Sinha I, et al. (2015). Clinical safety of
    England's national programme for IT: a retrospective analysis of all reported
    safety events 2005 to 2011. *International Journal of Medical Informatics*.
    <https://doi.org/10.1016/j.ijmedinf.2014.12.003>

[^4]: Kim MO, Coiera E, Magrabi F (2017). Problems with health information
    technology and their effects on care delivery and patient outcomes: a
    systematic review. *Journal of the American Medical Informatics Association*.
    <https://doi.org/10.1093/jamia/ocw154>

[^5]: Dijkstra EW (1970). *Notes on Structured Programming* (EWD249).
    Technological University Eindhoven.
    <https://www.cs.utexas.edu/~EWD/transcriptions/EWD02xx/EWD249/EWD249.html>

[^6]: NHS England (2023). Digital clinical safety assurance, version 1.1.
    <https://www.england.nhs.uk/long-read/digital-clinical-safety-assurance/>

[^7]: NHS Digital (2018). DCB0160, Clinical risk management: its application in
    the deployment and use of health IT systems. Specification, version 3.2, and
    implementation guidance, version 4.2.
    <https://digital.nhs.uk/data-and-information/information-standards/information-standards-and-data-collections-including-extractions/publications-and-notifications/standards-and-collections/dcb0160-clinical-risk-management-its-application-in-the-deployment-and-use-of-health-it-systems>

[^8]: Lunney J, Lueder S (2016). Postmortem culture: learning from
    failure. In: Beyer B, Jones C, Petoff J, Murphy NR (Eds.), *Site Reliability
    Engineering*. O'Reilly.
    <https://sre.google/sre-book/postmortem-culture/>

[^9]: Regulation (EU) 2017/745 of the European Parliament and of the Council on
    medical devices, recital 19, Article 2(1), Article 52 and Annex VIII, rule 11.
    Under rule 11 the class is III where a decision may cause death or an
    irreversible deterioration, IIb for a serious deterioration or an operation;
    all other software but monitoring software is class I.
    <https://eur-lex.europa.eu/eli/reg/2017/745/oj/eng>

[^10]: Medical Device Coordination Group (2019). Guidance on qualification and
    classification of software, MDCG 2019-11. It says of itself that it is not
    legally binding.
    <https://health.ec.europa.eu/system/files/2020-09/md_mdcg_2019_11_guidance_en_0.pdf>
