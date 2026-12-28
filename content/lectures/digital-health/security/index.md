---
title: The Day the Screens Went Black
description: >-
  Attacks on the health services of England and Ireland show what patients lose
  when hospital computers are locked. We count reported breaches, time a restore
  in an invented province and write a list of five risks.
date: 2024-02-24T00:00:00.000Z
weight: 80
tags:
  - digital-health
  - security
  - r
params:
  kind: lecture
---


The engineer wants to know what would happen if somebody stopped the platform on
purpose, and the doctor asks what that would cost a patient.

The **platform** of [our invented province](/lectures/digital-health/landscape/),
the computers and services that all its programs share, has
[stopped many times](/lectures/digital-health/reliability/) in our simulated 2023,
always by accident. The heart clinic where you look after the numbers depends on
it.

## A Friday in May

On 12 May 2017 a program that locks the files on a computer, and asks for money
to open them again, spread around the world. Such a program is called
**ransomware**. England's National Health Service was not its particular target,
and was hit all the same.[^1]

English hospitals are run by organisations called trusts. At least 80 of the 236
were disrupted: 34 had computers locked, and 46 had trouble without being
infected, some because they switched systems off to be safe. Scanners and
laboratory machines were locked or unplugged. Five trusts sent ambulances
elsewhere. People wrote on paper.

All the infected organisations had Windows that was either not **patched**,
meaning that a repair sent out by its maker had not been put in, or so old that
repairs had stopped. The repair that would have protected most machines had
been out since March. A better managed **firewall**, the gatekeeper between a
network and the internet, would also have kept the program out.

## What the patients lost

"And the patients?" asks the doctor. NHS England counted 6,912 cancelled appointments. The count was incomplete, and
the estimate for all of them was more than 19,000. At least 139 patients had an
urgent referral for possible cancer cancelled. No harm to
patients was reported.

Researchers compared infected trusts with the rest.[^2] During that
week infected hospitals admitted about 6% fewer patients a day, and the lost
activity was worth about £5.9 million. They found no rise in deaths in emergency
departments, and state the limits themselves. Deaths are a crude measure of
harm, family doctors were not covered, and staff whose computers are down may be
unable to report what goes wrong.

{{% lectures/deeper %}}
How was the loss estimated?
<!--slot-->

A quiet week can be quiet for many reasons. So the authors compared the change
at infected trusts, from their usual level between April and June 2017, with the
change over the same days at trusts that were not infected. This is a
[difference in differences](/lectures/causal-inference/differences/).

For admissions the gap was 12.8 fewer per infected hospital per day, with
plausible values from 3.5 to 22.1 fewer (a 95% confidence interval). For the
value of the lost activity the interval ran from £3.6 million to £8.2 million.
Taking all trusts together, total activity showed no clear change. A loss that
is plain in one group of hospitals can vanish in a national total.

Whether attacks cost lives is not settled. In November 2023 three
American researchers reported, in a working paper not yet through a journal's
review, that of hospital patients in a public insurance scheme, mostly older
people, about 4 in 100 died in hospital during a ransomware attack, against 3 in
100 in normal times.[^3]

The sum counts hospital work not done, priced at the usual rates. It leaves out
the hours spent repairing computers.

{{% /lectures/deeper %}}

Whether attacks cost lives is not settled, and a study that finds no rise in
deaths cannot show that nobody was harmed.

Having records there when needed is called **availability**, one of the
[three promises a system makes about records](/lectures/interoperability/access/).

## Eight weeks before the screens went dark

In the early hours of 14 May 2021, hospitals began telling Ireland's Health
Service Executive (HSE), which runs the public health services, that their
systems were locked. An independent review later traced what had happened.[^4] It began with **phishing**, a message dressed up to make
somebody open or type something they should not. On 18 March a member of staff
opened a file attached to one. From then on an intruder was inside, and there
were warnings, including from antivirus software, which looks for harmful
programs (<a href="#fig-eight" class="quarto-xref">Figure 1</a>).

<figure id="fig-eight">
<img src="figures/fig-eight-1.svg" alt="A time line with nine dated steps. In March a deceptive email arrives, an attached file is opened, and the antivirus program sees attack tools but only watches. In May the intruder reaches the servers, one hospital sees warnings, more warnings reach the head office, and on 14 May the files are locked. A key to unlock them is published on 20 May, and by 21 September nearly all programs are back." loading="lazy">
<figcaption>Figure 1: Ireland, 2021: warnings came before the lock. Drawn by us from the review.</figcaption>
</figure>
{{% lectures/keynumber %}}
57 days
<!--slot-->

passed between the opening of one attached file in Ireland and the locking of
the screens.

{{% /lectures/keynumber %}}

In the review's words, "opportunities to prevent the successful detonation of
the ransomware were missed". Ireland's Department of Health, a separate body,
was warned on 13 May, put new watching software on most of its computers that
day, and largely blocked the locking.

The HSE switched everything off. That morning 31 of the 54 acute hospitals
cancelled some services. Laboratory requests went on handwritten forms, and
radiation treatment for cancer stopped at the HSE's five centres. One hospital
could not see its appointment list, so unless people brought their letter, staff
did not know how to handle them. Email and networked telephones were gone.

The review had no solid data yet on the effect on patients. On 20 May the attacker published a key to unlock the files,
and recovery took more than four months.

{{% lectures/code %}}

``` r
library(ggplot2)
steps <- data.frame(
  date = c("16 Mar", "18 Mar", "31 Mar", "7 May", "10 May",
           "13 May", "14 May", "20 May", "21 Sep"),
  what = c("A deceptive email arrives",
           "A file attached to it is opened",
           "Antivirus sees it, only watches",
           "The intruder reaches the servers",
           "One hospital sees warnings",
           "More warnings reach head office",
           "Files locked, about 1 a.m.",
           "The attacker publishes a key",
           "Nearly all programs are back"),
  sort = c("attack", "attack", "warning", "attack", "warning",
           "warning", "attack", "recovery", "recovery"))
kinds_of_step <- c("attack", "warning", "recovery")
steps$sort <- factor(steps$sort, kinds_of_step)
steps$row <- rev(seq_len(nrow(steps)))
ggplot(steps, aes(y = row)) +
  geom_point(aes(x = 0, colour = sort, shape = sort),
             size = 3.5) +
  geom_text(aes(x = 0.05, label = what), hjust = 0) +
  scale_y_continuous(breaks = steps$row, labels = steps$date) +
  scale_x_continuous(limits = c(-0.02, 1)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00",
                                 "#484d54")) +
  scale_shape_manual(values = c(16, 17, 15)) +
  labs(x = NULL, y = NULL, colour = NULL, shape = NULL) +
  theme(axis.text.x = element_blank(),
        panel.grid.major.x = element_blank())
```

``` r
opened <- as.Date("2021-03-18")
locked <- as.Date("2021-05-14")
as.numeric(locked - opened)
```

    [1] 57

{{% /lectures/code %}}

## From lost laptops to hacking

A **data breach** is information reaching people who have no right to it, and
it may leave every screen working. Of 374 ransomware attacks on American health care organisations
from 2016 to 2021, 44% disrupted care.[^5]

The United States government lists reported breaches of health records that
affect 500 people or more.[^6] Our 5,884 reports, dated 2010
to 2023, are real, with the organisations' names left out.

{{% lectures/walkthrough id="1" %}}
How much of the rise is hacking?
<!--slot-->

1.  Count the reports of 2010 and of 2023, and take the difference.

    745 - 199 = 546 more

2.  Do the same for those marked as **hacking**, meaning that somebody broke into
    computers.

    607 - 8 = 599 more

3.  What is left is every other kind, in 2010 and in 2023.

    199 - 8 = 191

    745 - 607 = 138

{{% lectures/result %}}

Hacking grew by 599 reports, more than the whole rise of
546. All other kinds fell by
53.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
per_year <- table(breaches$year)
hacked <- table(breaches$year[breaches$kind == "hacking"])
all10 <- per_year[["2010"]]
all23 <- per_year[["2023"]]
hack10 <- hacked[["2010"]]
hack23 <- hacked[["2023"]]
data.frame(year = c(2010, 2023), all = c(all10, all23),
           hacking = c(hack10, hack23))
```

      year all hacking
    1 2010 199       8
    2 2023 745     607

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

In 2010 most reports were about theft or loss, such as a missing laptop
(<a href="#fig-kinds" class="quarto-xref">Figure 2</a>).

<figure id="fig-kinds">
<img src="figures/fig-kinds-1.svg" alt="Three lines of the number of reports each year from 2010 to 2023. Theft or loss starts highest, near 150, and falls to under 20. Reports of information seen or shared without right rise to about 140 and stay there. Hacking starts near 10 and climbs steeply to about 600." loading="lazy">
<figcaption>Figure 2: Real United States reports. A few of other kinds are not drawn.</figcaption>
</figure>

Records moved too, from laptops and paper to email and servers (computers
serving many others). In 2010, 105
of 199 reports named a computer or portable device; in 2023, 533 of
745 named a server and 137 email.

Breaches differ enormously in size, so <a href="#fig-size" class="quarto-xref">Figure 3</a> uses a **log scale**: each step
to the right means ten times as many people.

<figure id="fig-size">
<img src="figures/fig-size-1.svg" alt="A histogram of the number of people in each reported breach, on a log scale from 500 to nearly 100 million. The bars are tallest at the left, between 500 and a few thousand, and shrink to single reports far to the right. A dashed line marks the middle report, near 3,700 people." loading="lazy">
<figcaption>Figure 3: All 5,884 real reports, on a log scale. Half are left of the dashed line.</figcaption>
</figure>

Half of all reports concern 3,700 people or fewer, while one
concerns 78.8 million. The list holds only
what was reported, and only from 500 people up. A longer list may mean more
attacks or better noticing and reporting, and it cannot say how much of each.

{{% lectures/deeper %}}
Groups, averages and a few giants
<!--slot-->

The mean is 99,800 people and the median, the
middle report, 3,700. A few giants pull the mean up: the
ten largest reports hold 30% of
all the people counted. The middle report has grown as well, from about
2,000 people in 2010
to 7,700 in 2023.

The groups are ours. A report that names hacking counts as hacking even if it
names something else too, and "seen or shared without right" is the list's
unauthorised access or disclosure. A report that names a server among other
places counts as a server. The list is revised as cases are looked into, so
another copy can differ.

{{% lectures/code %}}

``` r
mean(breaches$people)
```

    [1] 99802.24

``` r
median(breaches$people)
```

    [1] 3694.5

``` r
top <- head(sort(breaches$people, decreasing = TRUE), 10)
sum(top) / sum(breaches$people)
```

    [1] 0.2964271

``` r
tapply(breaches$people, breaches$year, median)[c("2010", "2023")]
```

    2010 2023 
    2027 7664 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
kinds <- subset(breaches, kind != "other")
yearly <- as.data.frame(table(year = kinds$year,
                              kind = kinds$kind))
yearly$year <- as.integer(as.character(yearly$year))
ggplot(yearly, aes(year, Freq, colour = kind, linetype = kind)) +
  geom_line(linewidth = 1.1) +
  scale_colour_manual(values = c("#0f7981", "#484d54",
                                 "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "dotted", "dashed")) +
  annotate("text", x = 2018.6, y = 470, hjust = 1,
           label = "hacking", colour = "#0f7981") +
  annotate("text", x = 2010, y = 205, hjust = 0,
           label = "theft or loss", colour = "#484d54") +
  annotate("text", x = 2023, y = 205, hjust = 1,
           label = "seen or shared\nwithout right",
           colour = "#8a4b00", lineheight = 0.95) +
  scale_x_continuous(breaks = c(2010, 2014, 2018, 2023)) +
  labs(x = "Year of the report", y = "Reports") +
  theme(legend.position = "none")
```

``` r
ends <- breaches[breaches$year %in% c(2010, 2023), ]
place <- table(ends$place, ends$year)
place
```

                        
                         2010 2023
      computer or device  105   15
      email                 5  137
      other                20   21
      paper                48   39
      server               21  533

``` r
middle <- median(breaches$people)
ggplot(breaches, aes(people)) +
  geom_histogram(boundary = log10(500), binwidth = 0.25,
                 fill = "#0f7981", colour = "white") +
  geom_vline(xintercept = middle, linetype = "dashed",
             linewidth = 0.8) +
  annotate("text", x = middle * 1.4, y = Inf, vjust = 1.5,
           hjust = 0,
           label = paste("middle:", num(round(middle, -2)))) +
  scale_x_log10(breaks = 10^(3:7),
                labels = c("1,000", "10,000", "100,000",
                           "1 million", "10 million")) +
  scale_y_continuous(labels = num) +
  labs(x = "People in one reported breach", y = "Reports")
```

{{% lectures/then %}}
Groups, averages and a few giants
{{% /lectures/then %}}
{{% /lectures/code %}}

## Locks one behind another

A house is better guarded by a locked door and a watchful neighbour than by
either alone, since each may catch what slips past the other. Security works the
same way and is called **defence in layers**.

<div class="table-scroll">

| Layer | What it means | Ask on Monday |
|:-----------------------|:-----------------------|:-----------------------|
| Updates | The maker's repairs are put in | Which machines cannot be updated? |
| A second proof | A password and also, say, a code on a phone | Who gets in from outside with a password alone? |
| Least rights | An account opens only what its job needs | Who holds the master keys? |
| Separate networks | Trouble in one room stays there | Can an office computer reach a scanner? |
| Watching | Somebody reads the alarms and may act | Who reads them at 2 a.m.? |
| No blame | A wrong click is reported at once | How was the last reporter treated? |

</div>

With a **second factor**, a stolen password alone opens nothing. A working
group on hospital security advises it, along with plans for an attack that are
rehearsed and stored offline.[^7]

The Irish review found the network largely "flat", like one open floor that is
easy for staff to cross and just as easy for an intruder. It also found no proper
watch over security alarms, poor patching and nobody solely responsible for cyber
security.

Training will not catch every deceptive message, so speed of reporting matters. A
clinic that punishes the click will be the last to hear of it.

Suppliers matter too, because
172 of the 745
reports of 2023 came from firms that handle records for others. Ask each supplier how it gets into your systems, whether that door is shut when
unused, and how soon it will tell you of trouble.

{{% lectures/deeper %}}
Five verbs for a security plan
<!--slot-->

The National Institute of Standards and Technology of the United States
publishes a Cybersecurity Framework. Version 1.1, of 2018, sorts the work into
five verbs: identify what you have and what could go wrong, protect it, detect
trouble, respond to it, and recover.[^8] The Irish review built its yardstick for
the HSE's readiness partly on this framework. Most of our table of layers is about protecting. A plan
that stops there has nothing to say about the morning after.

{{% /lectures/deeper %}}

## The engineer tries the restore

A **backup** is a copy kept so that things can be put back. An attack adds a
condition to the [copy that has been brought back](/lectures/digital-health/hosting/),
which is that the attacker must not be able to reach it. The director's draft
agreement promises that the platform will be back within 8 hours, and nobody has
brought back the copy. The engineer asks to try it.

{{% lectures/walkthrough id="2" %}}
How long does a restore really take?
<!--slot-->

1.  The nightly copy sits on the same network, so suppose it is locked too.
    What is left is Sunday's copy, kept unplugged in another building.

2.  An invented drill times each step: fetch the copy, set up clean computers,
    copy the data back, check it, let a nurse find a patient.

    3 + 8 + 6 + 4 + 1 = 22 hours

3.  Suppose the files are locked early on Thursday, so that Monday to Wednesday
    are missing. In our simulated province 51 places use a
    program, with 5,762 visits a day.

    3 × 5,762 = 17,286 visits

{{% lectures/result %}}

22 hours instead of 8, and the records of about
17,000 visits missing.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# An invented drill: hours taken by each step.
drill <- c(fetch = 3, computers = 8, copy = 6, check = 4,
           nurse = 1)
sum(drill)
```

    [1] 22

``` r
program <- subset(facilities, record == "program")
day_visits <- sum(program$visits)
c(places = nrow(program), visits_a_day = day_visits)
```

          places visits_a_day 
              51         5762 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The 22 hours are the **recovery time**, how long you are without the
platform. The three missing days are the **recovery point**, how far back you
fall. Until somebody has restored from a copy, timed it and written down what was
missing, nobody knows what the backup is worth.

{{% lectures/deeper %}}
What went wrong with Ireland's copies
<!--slot-->

In Ireland, online backups were encrypted (scrambled, so that only a key opens them) in places,
copies to tape were made only now and then, and the system was built to restore
one program at a time. Nor was there a list, made in advance, of which clinical
systems to bring back first.

{{% /lectures/deeper %}}

## A week on paper

The forms in the drawer and the drill must now stretch much further, since
Ireland's plans had not imagined losing all computers for weeks. In our simulated
province, one week of
five working days makes
28,810 paper forms. At an invented 3 minutes each, typing
them in afterwards takes about 28 hours at each of
the 51 places, on top of the usual work.

Plan the way back: number the forms, give patients temporary numbers as
some Irish services did, and type in allergies and medicines
first.

{{% lectures/code %}}

``` r
minutes_each <- 3           # invented: typing one form in
forms <- 5 * day_visits
hours <- forms * minutes_each / 60
hours
```

    [1] 1440.5

``` r
hours / nrow(program)
```

    [1] 28.2451

{{% /lectures/code %}}

## Five lines on one page

A **risk register** is a list of what could go wrong, how likely and how bad it
would be, who owns it and what happens next. The HSE had one, with cyber
security scored 16: 4 for "likely" times 4 for "major". The review found that
the actions done before the attack had not materially changed the risk.

Ours has five lines. The scores, from 1 to 5 for how likely and how harmful, are
our judgement, and multiplying them only gives a rough order.

{{% lectures/table %}}
<div class="table-scroll">

| Risk | Score | Owner | Next step |
|:-----------------|:-----------------|:-----------------|:-----------------|
| The platform is locked | 15 (3×5) | Platform lead | Unplugged copy nightly; restore drill by June |
| A password is stolen | 12 (4×3) | Security officer | Second factor from outside by April |
| A supplier's door is misused | 10 (2×5) | Director | Shut when unused; hours to report in contract |
| An old computer cannot be patched | 9 (3×3) | Technician | List them, wall them off, by May |
| A laptop goes missing | 8 (4×2) | Health officer | Encrypt every laptop |

</div>
<!--slot-->
Invented. Each line has an owner and a next step.
{{% /lectures/table %}}

Much trouble does not come from strangers at all. Of the 4,422 minutes lost in our
simulated 2023, 1,495 came from
[our own updates](/lectures/digital-health/safety/), more than from any other
cause.

{{% lectures/code %}}

``` r
lost <- tapply(stops$minutes, stops$cause, sum)
sort(lost, decreasing = TRUE)
```

                 update             network              server expired certificate 
                   1495                 725                 716                 640 
                  power   too many requests 
                    558                 288 

{{% /lectures/code %}}

## The list on the wall

The engineer prints whom to call, because the screen that holds the list may be
dark.

<div class="table-scroll">

| Call | For |
|:-----------------------------------|:-----------------------------------|
| The platform's person on duty | Deciding what to switch off |
| The director | Running the emergency, telling staff and public |
| The national cyber security centre and the police | Help, and the evidence |
| The data protection authority | The report the law asks for |
| Each supplier | Their part, and what they see |

</div>

In the European Union, the authority must hear of a breach of personal data
without undue delay, where feasible within 72 hours, unless it is unlikely to
put people at risk.[^9] England's health service paid no ransom, and Ireland's
government said it would not pay. If something looks wrong at your keyboard, tell
the person on duty at once, even if you think you caused it.

{{% lectures/takeaway %}}

In our drill the restore took 22 hours against a promise of 8, and an
attack on a Thursday would have left about
17,000 visits missing from the records.

{{% /lectures/takeaway %}}

The page goes up on the wall beside the kettle, with a name and a telephone
number on every line.

[^1]: National Audit Office (2017, reprinted 2018). *Investigation: WannaCry
    cyber attack and the NHS*.
    <https://www.nao.org.uk/wp-content/uploads/2017/10/Investigation-WannaCry-cyber-attack-and-the-NHS.pdf>

[^2]: Ghafur S, Kristensen S, Honeyford K, Martin G, Darzi A, Aylin P
    (2019). A retrospective impact analysis of the WannaCry cyberattack on the
    NHS. *npj Digital Medicine*, 2, 98.
    <https://doi.org/10.1038/s41746-019-0161-6>

[^3]: Neprash H, McGlave C, Nikpay S (2023). We tried to quantify how harmful
    hospital ransomware attacks are for patients. Here's what we found. *STAT*,
    17 November.
    <https://www.statnews.com/2023/11/17/hospital-ransomware-attack-patient-deaths-study/>

[^4]: PricewaterhouseCoopers (2021). *Conti cyber attack on the HSE:
    independent post incident review*. Health Service Executive.
    <https://about.hse.ie/publications/conti-cyber-attack-on-the-hse-independent-post-incident-review/>

[^5]: Neprash HT, McGlave CC, Cross DA, et al. (2022). Trends in
    ransomware attacks on US hospitals, clinics, and other health care delivery
    organizations, 2016-2021. *JAMA Health Forum*, 3(12), e224873.
    <https://doi.org/10.1001/jamahealthforum.2022.4873>

[^6]: US Department of Health and Human Services, Office for Civil Rights.
    Reported breaches of health information affecting 500 or more people,
    through <https://datahub.io/core/us-health-data-breaches>.

[^7]: Argaw ST, Troncoso-Pastoriza JR, Lacey D, et al. (2020).
    Cybersecurity of hospitals: discussing the challenges and working towards
    mitigating the risks. *BMC Medical Informatics and Decision Making*, 20,
    146. <https://doi.org/10.1186/s12911-020-01161-7>

[^8]: National Institute of Standards and Technology (2018). *Framework for
    improving critical infrastructure cybersecurity*, version 1.1.
    <https://doi.org/10.6028/NIST.CSWP.04162018>

[^9]: Regulation (EU) 2016/679 (General Data Protection Regulation), Article
    33(1). <https://eur-lex.europa.eu/eli/reg/2016/679/oj>
