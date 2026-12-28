---
title: Does the App Work?
description: >-
  Forty-eight thousand downloads of an invented reminder app say little about
  who uses it or who is better off. A real trial of a computer program for
  depression shows how to read an effect when half the patients stop answering.
date: 2024-03-30T00:00:00.000Z
weight: 130
tags:
  - digital-health
  - evaluation
  - missing-data
  - r
math: true
params:
  kind: lecture
---


"48,000 downloads!" The director is holding a leaflet from
the maker of an app that reminds people to take their tablets. It is one of the
forty programs in our invented province, and the director would like to pay for
it everywhere. The list and its numbers are invented too.[^1]

The engineer reads one column further along: 1,900 people used
it last month. The doctor has a different question. Is anybody taking more of
their tablets? Nothing on the list can say.

[Last time](/lectures/digital-health/divide/) we asked who is left outside the
digital door. Now we ask what those inside get. Does the app work?

{{% lectures/code %}}

``` r
apps <- read.csv("../files/apps.csv")  # invented by hand
downloadable <- apps[apps$downloads > 0, ]
downloadable$per100 <- 100 * downloadable$active /
  downloadable$downloads
tablets <- apps[apps$app == 2, ]       # reminders to take tablets
texts <- apps[apps$app == 1, ]         # vaccination reminders
colSums(downloadable[c("downloads", "active")])
```

    downloads    active 
       713100     61990 

{{% /lectures/code %}}

## Four things with one name

A gym can count cards sold, visitors last month, what they did there, and whether
anybody got fitter. Only the last is why people join. An app has the same four.

{{% lectures/table %}}
<div class="table-scroll">

| Word          | What it counts                       | Tablet reminder |
|:--------------|:-------------------------------------|----------------:|
| **Downloads** | times it was put on a telephone      |          48,000 |
| **Users**     | people who used it last month        |           1,900 |
| **Use**       | what they did with it, and how often |         unknown |
| **Benefit**   | health better than without it        |         unknown |

</div>
<!--slot-->
Four counts that one word, success, can hide. Invented figures.
{{% /lectures/table %}}

Downloads pile up from the first day and nothing takes one away, so
1,900 out of 48,000 is not the share who
stayed for a month. It does show that the large number is a poor guide to the
small one.

<figure id="fig-apps">
<img src="figures/fig-apps-1.svg" alt="Horizontal bars, one for each downloadable app, showing people who used it last month for every 100 downloads. Looking at laboratory results and booking a visit lead with about 30. Most apps are below 10, the tablet reminder about 4, and video visits under 1." loading="lazy">
<figcaption>Figure 1: Invented figures for the 12 downloadable apps of our list. Downloads count since the start, users only last month.</figcaption>
</figure>

The twelve apps in <a href="#fig-apps" class="quarto-xref">Figure 1</a> add up to
713,100 downloads and
61,990 users. The text-message reminder for
vaccination has 0 downloads and 5,200
users, because there is nothing to download. The right amount of use depends on
the job: a booking app may be opened twice a year and do well.

Real apps look no better. A study took 93 popular apps for anxiety, depression
and wellbeing and measured their use independently of the makers. In the middle
app of the 59 with figures on staying, about 3 of every 100 people who installed
and opened it still opened it on the thirtieth day.[^2]

{{% lectures/takeaway %}}

Downloads count who came to the door. They say nothing about who stayed, or who
got better.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
library(ggplot2)
short <- c("tablet reminders", "pregnancy weekly",
  "counting steps", "pressure diary", "booking a visit",
  "chat with a nurse", "nearest clinic", "missing medicine",
  "breathing exercises", "laboratory results", "video visits",
  "dose calculator")
d <- downloadable
d$label <- paste0(short, "\n",
  format(d$active, big.mark = ",", trim = TRUE), " of ",
  format(d$downloads, big.mark = ",", trim = TRUE))
d$label <- factor(d$label, d$label[order(d$per100)])
ggplot(d, aes(per100, label)) +
  geom_col(aes(fill = app == 2), width = 0.7) +
  geom_text(aes(label = round(per100)), hjust = -0.25) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 38)) +
  labs(x = "Users last month per 100 downloads", y = NULL)
```

{{% /lectures/code %}}

## People leave

In 2005 Gunther Eysenbach gave this a name, the **law of attrition**: in trials
of health programs on computers, many people drop out or stop using the
program.[^3] Attrition means wearing away. People may stop using the
thing, or stop answering the researchers. In one of his examples, a website
against depression was completed by about 1 in 200 casual visitors, and by more
than 1 in 5 people in a trial. Trials chase their people.

Now a trial we can open, with real patients. **Beating the Blues** is a program
that teaches cognitive behavioural therapy, a talking therapy that works on
thoughts and habits. It is no telephone app: patients of family doctors sat down
to it at a computer. A lottery decided who got the program and who got usual
care, with or without medicine in both. The published report describes 167
adults.[^4] Our file holds 100 of them.[^5]

Mood was scored on the Beck Depression Inventory, a questionnaire from 0 to 63,
higher being worse: at the start, at two months, when the program was over, and
at three, five and eight months.

{{% lectures/table %}}
<div class="table-scroll">

| Month | Program | Usual care |
|:------|--------:|-----------:|
| Start |      52 |         48 |
| 2     |      52 |         45 |
| 3     |      37 |         36 |
| 5     |      29 |         29 |
| 8     |      27 |         25 |

</div>
<!--slot-->
Real trial: patients who have a score, by month.
{{% /lectures/table %}}
{{% lectures/keynumber %}}
48 in 100
<!--slot-->

patients in our file have no score at eight months.

{{% /lectures/keynumber %}}

The groups thinned at much the same rate: 25 of
52 are missing with the program and 23 of
48 with usual care. That sounds reassuring. The
file does not say how much anybody used the program. A blank score is a
questionnaire not filled in, and no proof that somebody gave up.

{{% lectures/code %}}

``` r
blues <- read.csv("../../data/beatblues.csv")  # real patients
blues$treatment <- factor(blues$treatment, c("usual", "program"))
months <- c(0, 2, 3, 5, 8)
answered <- sapply(months, function(m) {
  has <- !is.na(blues[[paste0("bdi_", m)]])
  tapply(has, blues$treatment, sum)
})
colnames(answered) <- paste("month", months)
n <- table(blues$treatment)            # patients in each group
gone <- n - answered[, "month 8"]      # no score at month 8
answered
```

            month 0 month 2 month 3 month 5 month 8
    usual        48      45      36      29      25
    program      52      52      37      29      27

{{% /lectures/code %}}

## What two months can say

At two months almost everybody is still there, so we judge the program there.

{{% lectures/walkthrough id="1" %}}
Did the program lower the score in two months?
<!--slot-->

1.  Keep those with a score both at the start and at two months:
    52 with the program and 45 with usual care.

2.  With the program, the average score fell from 22.5
    to 14.7.

    22.5 − 14.7 = 7.8

3.  With usual care it fell too, from 23.9 to
    19.5.

    23.9 − 19.5 = 4.4

4.  Take the second fall from the first.

    7.8 − 4.4 = 3.4

{{% lectures/result %}}

The score fell 3.4 points more with the program. Plausible values
run from −0.4 to 7.2 points (a 95% confidence
interval), so this sum alone cannot rule out no difference.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$d = \bar f_1 - \bar f_0$$

$$d \pm t^{*} \sqrt{\frac{s_1^2}{n_1} + \frac{s_0^2}{n_0}}$$

\(\bar f\) is the average fall, \(s\) its standard deviation and \(n\) the number
of patients, with 1 for the program and 0 for usual care. \(t^{*}\) is close
to 2.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
two <- blues[!is.na(blues$bdi_2), ]
two$fall <- two$bdi_0 - two$bdi_2      # positive: better
start <- tapply(two$bdi_0, two$treatment, mean)
after <- tapply(two$bdi_2, two$treatment, mean)
fall <- tapply(two$fall, two$treatment, mean)
simple <- t.test(two$fall[two$treatment == "program"],
                 two$fall[two$treatment == "usual"])
round(rbind(start, after, fall), 1)
```

          usual program
    start  23.9    22.5
    after  19.5    14.7
    fall    4.4     7.8

``` r
round(simple$conf.int, 1)
```

    [1] -0.4  7.2
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Usual care is the reason for the last step. Its patients got better by
4.4 points without any program. A leaflet that reports
only 7.8 claims all of that for itself.

The groups did not quite start level, and those who start higher have further to
fall. A model can compare patients who started with the same score. It can also
allow for antidepressants and for how long the depression had lasted.

{{% lectures/table %}}
<div class="table-scroll">

| Comparison                      | Gain | 95% interval |
|:--------------------------------|-----:|-------------:|
| Falls as they are               |  3.4 |  -0.4 to 7.2 |
| Same score at the start         |  4.0 |   0.6 to 7.3 |
| Also same medicine and duration |  3.0 |  -0.6 to 6.6 |

</div>
<!--slot-->
Real trial, two months: points by which the program did better, three ways.
{{% /lectures/table %}}

So the program comes out about 3 to
4 points ahead, on a scale of 63, and anything from
about nothing to about 7 is believable. A leaflet
would print the one interval that leaves out zero. The report on all 167 found
the program better. Patients also knew what they had got, and scored themselves,
so hope may play a part.

The 3 patients without a two-month score, all in usual
care, matter little. Had each of them improved by 20 points, the first gap would
be
2.5
instead of 3.4.

{{% lectures/deeper %}}
The models, what they assume, and a sentence for a paper
<!--slot-->

The second row is a straight-line model of the score at two months, with the
starting score and the group as predictors. It is called analysis of covariance:

$$y_i = a + b\,x_i + g\,T_i + e_i$$

\(x_i\) is the starting score, \(T_i\) is 1 with the program and 0 without, and
\(e_i\) is what the model misses. The gain is <span class="lc-nowrap">\(-g\).</span> The third row adds two
more terms.

All three intervals take for granted that patients do not depend on one another.
The patients came from several practices, and the report found some evidence, on
its anxiety score only, that the effect differed between practices. Our file does
not say who came from where, so we cannot allow for it.

*For a paper:* "Among 97 patients with a score at two months, the
program group scored 4.0 points lower than usual
care (95% CI 0.6 to
7.3), adjusted for the starting score. With
antidepressant use and duration of the episode added, the difference was
3.0 points
(−0.6 to 6.6)."

Two other chapters use these patients over all the months at once, with a
[mixed model](/lectures/psychological-statistics/mixed/), and find the same thing: the
verdict hangs on [what is allowed for](/lectures/psychological-statistics/replication/).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
level <- lm(bdi_2 ~ bdi_0 + treatment, data = two)
full <- lm(bdi_2 ~ bdi_0 + treatment + drug + episode,
           data = two)
gain <- function(m) {  # points better with the program
  -c(coef(m)[["treatmentprogram"]],
     rev(confint(m)["treatmentprogram", ]))
}
ways <- rbind(simple = c(-diff(simple$estimate),
                         simple$conf.int),
              level = gain(level), full = gain(full))
colnames(ways) <- c("gain", "low", "high")
round(ways, 1)
```

           gain  low high
    simple  3.4 -0.4  7.2
    level   4.0  0.6  7.3
    full    3.0 -0.6  6.6

{{% /lectures/code %}}

## Who stayed is not who started

The groups lost much the same number of people. Did they lose the same kind? We
cannot see their scores at eight months. We can see how they were doing at two.

<figure id="fig-who">
<img src="figures/fig-who-1.svg" alt="Two panels of mean depression score over months. With the program, those who stayed fall steeply from about 22 to 11 at month two and 9 at month eight, while those who left fall only from 23 to 19. With usual care the two lines from start to month two lie close together, and those who stayed drift down to about 14." loading="lazy">
<figcaption>Figure 2: Real trial. In the program group, those with no score at eight months had improved far less by month two.</figcaption>
</figure>

In <a href="#fig-who" class="quarto-xref">Figure 2</a>, program patients who later went missing had improved by only
4.2 points at two months, about as much as
usual care. Those who stayed had improved by
11.1. In usual care the two kinds look much
alike, 4.8 and
4.0.

We made this split after seeing the data, the groups are small, and nobody
recorded why anybody left. Still, it is easy to picture a person who gets little
from a program and stops turning up.

At eight months a leaflet could say: program 8.9,
usual care 13.6,
and the benefit lasts. Part of that gap was there at the start. How much could
the missing change the rest?

{{% lectures/walkthrough id="2" %}}
What if those who left had done worse?
<!--slot-->

1.  Among those with a score at eight months, the fall since the start was
    13.1 points with the program (27
    patients) and 10.5 with usual care
    (25). The program leads by 2.6.

2.  Now suppose the 25 missing program patients fell
    6.9 points less than the stayers, as they had by two months.

    13.1 − 6.9 = 6.2

3.  Average over all 52 in the program group.

    (27 × 13.1 + 25 × 6.2) / 52 = 9.8

4.  Suppose the missing of usual care did just as its stayers did, and compare.

    9.8 − 10.5 = −0.7

{{% lectures/result %}}

Under this supposition the program's lead at eight months is gone. We supposed
it and did not observe it, yet it is hardly a wild one.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$g_{\text{all}} = g - \delta \, \frac{m}{n}$$

\(g\) is the lead among stayers, \(\delta\) how much worse the missing did,
\(m\) the number missing and \(n\) the number in the program group. It takes the
missing of the other group to be like their stayers.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
blues$late <- blues$bdi_0 - blues$bdi_8    # fall by month 8
late <- with(blues, tapply(late, treatment, mean, na.rm = TRUE))
stay_gap <- late[["program"]] - late[["usual"]]
behind <- early["program", "stayed"] - early["program", "left"]
everybody <- (answered["program", "month 8"] * late[["program"]] +
  gone[["program"]] * (late[["program"]] - behind)) /
  n[["program"]]
round(c(stayers = stay_gap,
        behind = behind,
        what_if = everybody - late[["usual"]]), 1)
```

    stayers  behind what_if 
        2.6     6.9    -0.7 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Some people stop because they feel well, and then the true lead could be larger.
The trial cannot choose between these stories, so at eight months it says far
less than the two averages suggest.

{{% lectures/takeaway %}}

Before you believe an average, ask who is missing from it.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Other suppositions, and two tempting repairs
<!--slot-->

The lead at eight months under several values of <span class="lc-nowrap">\(\delta\).</span> A negative value
means that the missing program patients did *better* than the stayers.

{{% lectures/table %}}
<div class="table-scroll">

| The missing did  | Points worse | Lead |
|:-----------------|-------------:|-----:|
| Better           |         -6.9 |  5.9 |
| No different     |          0.0 |  2.6 |
| Somewhat worse   |          3.5 |  1.0 |
| As at two months |          6.9 | -0.7 |

</div>
<!--slot-->
Real data, supposed values for the missing.
{{% /lectures/table %}}

One tempting repair carries each person's last score forward to month eight. It
assumes that nothing ever changes after somebody stops answering, and there is no
reason to believe that. Another guesses the blanks from what is known about each
person. It is better, and usually rests on the assumption that the missing are
like others who look the same on paper. [What the Blanks
Know](/lectures/statistics/missing/) shows both, and how to move the guesses up
and down as we did here.

{{% lectures/code %}}

``` r
delta <- c(-behind, 0, behind / 2, behind)
lead <- stay_gap - delta * gone[["program"]] / n[["program"]]
round(data.frame(delta, lead), 1)
```

      delta lead
    1  -6.9  5.9
    2   0.0  2.6
    3   3.5  1.0
    4   6.9 -0.7

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
blues$stayed <- !is.na(blues$bdi_8)
blues$early <- blues$bdi_0 - blues$bdi_2   # fall by month 2
early <- with(blues, tapply(early, list(treatment, stayed),
                            mean, na.rm = TRUE))
colnames(early) <- c("left", "stayed")
round(early, 1)
```

            left stayed
    usual    4.8    4.0
    program  4.2   11.1

``` r
path <- do.call(rbind, lapply(c(TRUE, FALSE), function(s) {
  use <- if (s) months else c(0, 2)
  do.call(rbind, lapply(use, function(m) {
    mean_score <- tapply(blues[[paste0("bdi_", m)]][blues$stayed == s],
      blues$treatment[blues$stayed == s], mean, na.rm = TRUE)
    data.frame(month = m, score = as.numeric(mean_score),
               treatment = names(mean_score), stayed = s)
  }))
}))
path$arm <- factor(path$treatment, c("program", "usual"),
                   c("Program", "Usual care"))
path$who <- factor(path$stayed, c(TRUE, FALSE),
                   c("score at month 8", "none at month 8"))
at2 <- path[path$month == 2, ]   # label the scores at month 2
at2$above <- at2$score == ave(at2$score, at2$arm, FUN = max)
ggplot(path, aes(month, score, colour = who, linetype = who,
                 shape = who)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_text(data = at2, aes(label = round(score),
    vjust = ifelse(above, -0.8, 1.8)), show.legend = FALSE) +
  facet_wrap(~arm, ncol = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(values = c(16, 17)) +
  scale_x_continuous(breaks = months) +
  scale_y_continuous(limits = c(0, 28)) +
  labs(x = "Months since the start", y = "Average score",
       colour = NULL, linetype = NULL, shape = NULL)
```

{{% lectures/then %}}
What if those who left had done worse?
{{% /lectures/then %}}
{{% lectures/then %}}
Other suppositions, and two tempting repairs
{{% /lectures/then %}}
{{% /lectures/code %}}

## Four questions, in order

A guide of 2016 from the World Health Organization (WHO) separates two
jobs.[^6] **Monitoring** asks whether the thing works as intended, from data
gathered while it runs: were the reminders sent, did they arrive, who opened
them? **Evaluation** asks what changed because of it, which needs something to
compare with. Counting messages never shows that one more tablet was
swallowed.

{{% lectures/table %}}
<div class="table-scroll">

| Question              | For the tablet reminder                 | Job        |
|:-----------------------|:-----------------------|:-----------------------|
| Does it work as made? | Do messages arrive at the right hour?   | monitoring |
| Do people use it?     | Are they still opened after a month?    | monitoring |
| Does it help?         | Are more tablets taken than without it? | evaluation |
| Does it help here?    | With our patients and our telephones?   | evaluation |

</div>
<!--slot-->
Each "no" makes the questions below it pointless. Our wording.
{{% /lectures/table %}}

For the third, comparing before and after has
[traps of its own](/lectures/community-epidemiology/evaluation/), and a
[lottery](/lectures/community-epidemiology/trial/) does better. Then ask
[whether it would happen again](/lectures/psychological-statistics/replication/).

Apps add a problem. The tablet in a drug trial is the tablet in the shop. An app
may have been rebuilt several times before its trial is published. So write down
which version was tested, keep monitoring, and agree who says when something
important changes.

An app store is no regulator. A place on its shelf means that the store let the
app in under its own rules. Software meant to diagnose or treat may count in law
as a [medical device](/lectures/digital-health/safety/).

## How much proof, for how much harm

Nobody demands the same proof of a telephone directory and a heart drug.
England's National Institute for Health and Care Excellence (NICE) sorts digital
tools by what they do, and asks more where more can go wrong.[^7] Its tiers
are called A, B and C. The table is our short version, with our own examples.

{{% lectures/table %}}
<div class="table-scroll">

| The tool | For example | Ask for at least |
|:-----------------------|:-----------------------|:-----------------------|
| saves time or money (A) | booking a visit | proof that it does, in a place like ours |
| informs or keeps a diary (B) | pregnancy week by week | who checks the advice; who still uses it |
| guides care (C) | dose calculator | a sound study that its answers are right and help |
| treats (C) | a program against depression | a comparison with usual care, best by lottery |

</div>
<!--slot-->
More possible harm, more proof. Roughly after NICE.
{{% /lectures/table %}}

Under a German law of 2019, doctors can prescribe
certain apps and statutory health insurance pays. As the rules stood in 2020, an
app had to be a medical device of lower risk. One that met the other demands but
had no proof yet of helping could be listed for 12 months on trial, extendable once, while its maker ran a comparative
study.[^8] The route leaves room for data from everyday use as
evidence.[^9] It is a wager: the app now, the proof later.

{{% lectures/deeper %}}
NICE and the German list, a little closer
<!--slot-->

NICE's framework was last updated in August 2022. It is written for health and
social care in the United Kingdom, and it is not compulsory.[^10] It asks
every tier for evidence that the claimed benefits appear in practice, and for an
agreed plan to measure use and performance over time. Proof of effect is a
separate demand, made of tier C only. For a tool that treats a condition it wants
at least one good study that intervenes and compares, preferably a randomised
trial. For a tool that only informs care, studies from everyday use or of
accuracy can be enough.

In Germany the thing to be shown is a "positive care effect": either a medical
benefit, such as better quality of life, or a better way of running care, such as
better coordination. An app listed on trial had to bring a plausible case and a
plan for its evaluation drawn up by an independent body.

{{% /lectures/deeper %}}

## Five questions for the seller

The maker is coming on Monday. We hand the director a short form.

1.  **What should change, and for whom?** A good answer names a health problem and
    a group of people. "Engagement" is not a health problem.
2.  **Of 100 who started, how many still use it after a month?** Ask for the date,
    and how "use" was counted.
3.  **Compared with what was it better, by how much, and within what range?** An
    average after using the app compares with nothing.
4.  **Who was missing from that result, and how did they differ from the rest?**
5.  **Was it this version, in places like ours, and who tells us when it
    changes?**

Then we ask ourselves what is the worst that happens if the app is wrong, and set
the demand for proof by the answer.

For our tablet reminder, 48,000 downloads answer none of the
five. We do not know whether it works, which is different from knowing that it
does not. The director could try it in a few clinics, with a comparison and a
date to decide, both chosen beforehand.

We can now tell good from popular, or say what it would take. Who decides what
the province gets? Next: [Who Decides?](/lectures/digital-health/governance/)

[^1]: The list of forty programs, with what each does and its numbers of
    downloads and users, was written by hand for this course. None of them
    exists.

[^2]: Baumel A, Muench F, Edan S, Kane JM (2019). Objective user engagement
    with mental health apps: systematic search and panel-based usage analysis.
    *Journal of Medical Internet Research*, 21(9), e14567.
    <https://doi.org/10.2196/14567>

[^3]: Eysenbach G (2005). The law of attrition. *Journal of Medical
    Internet Research*, 7(1), e11. <https://doi.org/10.2196/jmir.7.1.e11>

[^4]: Proudfoot J, Goldberg D, Mann A, Everitt B, Marks I, Gray JA
    (2003). Computerized, interactive, multimedia cognitive-behavioural program
    for anxiety and depression in general practice. *Psychological Medicine*,
    33(2), 217-227. <https://doi.org/10.1017/S0033291702007225>

[^5]: The data are `BtheB` from the R package HSAUR3, licensed GPL-2;
    [download the file](/lectures/data/beatblues.csv). We do not know how these
    100 were chosen from the 167.

[^6]: World Health Organization (2016). *Monitoring and evaluating digital
    health interventions: a practical guide to conducting research and
    assessment*. <https://www.who.int/publications/i/item/9789241511766>

[^7]: National Institute for Health and Care Excellence (2018, updated 2022).
    *Evidence standards framework for digital health technologies* (ECD7).
    <https://www.nice.org.uk/corporate/ecd7>

[^8]: Gerke S, Stern AD, Minssen T (2020). Germany's digital health reforms
    in the COVID-19 era: lessons and opportunities for other countries. *npj
    Digital Medicine*, 3, 94. <https://doi.org/10.1038/s41746-020-0306-7>

[^9]: Stern AD, Brönneke J, Debatin JF, et al. (2022). Advancing digital
    health applications: priorities for innovation in real-world evidence
    generation. *The Lancet Digital Health*, 4(3), e200-e206.
    <https://doi.org/10.1016/S2589-7500(21)00292-2>

[^10]: The same framework, the sections on how to meet standards 14 to 16:
    <https://www.nice.org.uk/corporate/ecd7/chapter/how-to-meet-the-standards>
