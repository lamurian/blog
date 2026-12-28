---
title: Something at the Supper
description: >-
  A church supper in 1940: 46 of the 75 guests questioned were ill by the next
  morning. We follow the investigation step by step, from a list of names to one
  dish on the table.
date: 2025-03-15T00:00:00.000Z
weight: 110
tags:
  - epidemiology
  - outbreak
  - r
math: true
aliases:
  - /lectures/comm-epid/outbreak/
  - /lectures/comm-epid/outbreak/slide/
params:
  kind: lecture
---


Your phone rings before it is light. It is the health officer, from the
[invented district](/lectures/community-epidemiology/population/) in Indonesia
where you are on loan from the heart clinic.

"A church supper last evening. Many of the guests have been ill all night. What
do you do first?" Before you can answer, the officer adds, "Relax. It is a
drill, but the supper is real. Our Monday counts say how many came in ill and
nothing about what they ate, so we practise on somebody who wrote that down."

The supper was held on 18 April 1940 in the basement of a village church in
Lycoming, Oswego County, New York. The next day the local health officer
reported an outbreak of stomach illness, and a doctor training in epidemiology
went to find the cause. The United States Centers for Disease Control and
Prevention has long used that file to train investigators.[^1]

About 80 people were known to have attended. The investigator questioned
75 of them, and 46 had been ill, mainly with
nausea, vomiting, diarrhoea and belly pain. None of them reported a raised
temperature, and all recovered within 24 to 30 hours. Nobody in this file is a
name to us, but each was somebody's neighbour and had a wretched night. Your job
in the drill is to say what made them ill.

{{% lectures/code %}}

``` r
supper <- read.csv("../../data/oswego.csv")
nrow(supper)
```

    [1] 75

``` r
sum(supper$ill)
```

    [1] 46

{{% /lectures/code %}}

## Ten steps before you accuse a pudding

"Easy," says the doctor. "Ask the sick what they ate." We will, and it will
mislead us. An investigation has an order, which the same agency sets out in
these ten steps.[^2]

1.  Prepare for the field work.
2.  Confirm the diagnosis.
3.  Make sure that there is an outbreak.
4.  Decide who counts, then find and count them.
5.  Describe them by time, place and person.
6.  Consider what can be done to protect people now.
7.  Form a suspicion, and test it.
8.  Plan further studies if needed.
9.  Put measures in place, and check that they work.
10. Tell people what you found.

The steps may overlap or change places. Here the second rests on the
complaints, which point to something swallowed. The third is quick, because a group does
not usually spend one night vomiting together, and family members who stayed at
home did not fall ill.

## Decide who counts

"Count everybody who felt unwell," says the doctor. We first have to settle
unwell how, and since when. A written rule that says who is a case is a
**case definition**. Ours is a guest with nausea, vomiting, diarrhoea or belly pain that began on 18 or 19
April, after eating food made for the supper. It names no dish, or it would
decide the answer in advance. Our file records only "ill" or "not ill", so we
take the investigator's word for the complaints.

Each person then gets one row in a **line list**, which records who they are,
what happened to them and when. Here are five of the 75 rows.

{{% lectures/table %}}
<div class="table-scroll">

| Guest           | Ate at       | Ill from        | Vanilla ice cream |
|:----------------|:-------------|:----------------|:------------------|
| No. 3, aged 65  | 18:30        | 00:30, 19 April | yes               |
| No. 9, aged 15  | 22:00        | 01:00, 19 April | no                |
| No. 16, aged 32 | not recorded | 10:30, 19 April | yes               |
| No. 52, aged 8  | 11:00        | 15:00, 18 April | yes               |
| No. 1, aged 11  | not recorded | not ill         | no                |

</div>
<!--slot-->
Five guests, by their number in the file.
{{% /lectures/table %}}

Look at the fourth row. An 8-year-old was ill
from 15:00 on 18 April. The supper did not begin until 18:00.

{{% lectures/code %}}

``` r
minute <- "%Y-%m-%d %H:%M" # an empty cell becomes "not known"
read_time <- function(x) {
  as.POSIXct(x, format = minute, tz = "UTC")
}
supper$meal <- read_time(supper$meal)
supper$onset <- read_time(supper$onset)
cols <- c("person", "age", "meal", "onset", "vanilla_ice_cream")
supper[match(c(3, 9, 16, 52, 1), supper$person), cols]
```

       person age                meal               onset vanilla_ice_cream
    2       3  65 1940-04-18 18:30:00 1940-04-19 00:30:00                 1
    7       9  15 1940-04-18 22:00:00 1940-04-19 01:00:00                 0
    10     16  32                <NA> 1940-04-19 10:30:00                 1
    33     52   8 1940-04-18 11:00:00 1940-04-18 15:00:00                 1
    47      1  11                <NA>                <NA>                 0

{{% /lectures/code %}}

## One night in one picture

Stack the cases by the hour at which they fell ill,
and you have an **epidemic curve**.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Bar chart of 46 cases by hour of onset, 18 to 19 April 1940. A single case at 15:00, before the supper, which runs from 18:00 to 23:00. Then a steep hill from 21:00 to 02:00, with its top of 10 cases in one hour after 01:00, and one last case at 10:00 the next morning." loading="lazy">
<figcaption>Figure 1: The cases by the hour in which they fell ill. They pile up in one night. One stands alone, before the supper.</figcaption>
</figure>

<a href="#fig-curve" class="quarto-xref">Figure 1</a> rises steeply and falls within a few hours, the shape we expect when
many people take in the same thing at about the same time. A disease that passes
from person to person tends to come in waves, [generation after
generation](/lectures/community-epidemiology/transmission/).

One case stands before the supper. An impossible time looks like a slip of the pen, but we look it up before
crossing anything out. The row says that he
ate at 11:00, and a note
in the file explains it. While watching the ice cream being frozen, he was given
a dish of the vanilla.

So he counts, because our rule asks for food made for the supper and says
nothing about sitting down to it. Had it said "ill after 18:00", we would have
thrown away a clue. The final answer does not hang on him.

{{% lectures/code %}}

``` r
cases <- supper[supper$ill == 1, ]
cases$child <- cases$person == 52
table(substr(format(cases$onset), 9, 13))
```

    18 15 18 21 18 22 18 23 19 00 19 01 19 02 19 10 
        1     6     6     7     9    10     6     1 

``` r
library(ggplot2)
cases$hour <- as.POSIXct(trunc(cases$onset, "hours"))
at <- function(x) as.POSIXct(x, tz = "UTC")
ggplot(cases) +
  annotate("rect", xmin = at("1940-04-18 18:00"),
           xmax = at("1940-04-18 23:00"), ymin = 0, ymax = Inf,
           fill = "#8a4b00", alpha = 0.12) +
  geom_bar(aes(hour + 1800, fill = child), width = 3300) +
  annotate("text", x = at("1940-04-18 20:30"), y = 11,
           label = "supper") +
  annotate("text", x = at("1940-04-18 15:30"), y = 2.6,
           label = "a child", colour = "#8a4b00") +
  scale_fill_manual(values = c("#0f7981", "#8a4b00"),
                    guide = "none") +
  scale_x_datetime(
    limits = at(c("1940-04-18 11:00", "1940-04-19 12:00")),
    breaks = at(c("1940-04-18 12:00", "1940-04-18 18:00",
                  "1940-04-19 00:00", "1940-04-19 06:00")),
    labels = c("12:00\n18 April", "18:00", "00:00\n19 April",
               "06:00")
  ) +
  labs(x = "Fell ill", y = "Cases")
```

{{% /lectures/code %}}

## Four hours

The time from taking something in to falling ill is the **incubation period**.
We can work it out only where somebody wrote down when the guest ate, which is so for
22 of the 46 cases.

<figure id="fig-times">
<img src="figures/fig-times-1.svg" alt="One horizontal line for each of 22 guests, from eating to the first symptoms, each 3 to 7 hours long. Most ate between 18:30 and 22:00. One line stands far to the left: the child, who ate at 11:00 and was ill at 15:00." loading="lazy">
<figcaption>Figure 2: The 22 cases with a recorded meal. Each line runs from eating (open circle) to falling ill (dot).</figcaption>
</figure>

In <a href="#fig-times" class="quarto-xref">Figure 2</a> the waits are far more alike than the meal times.

{{% lectures/keynumber %}}
4 hours
<!--slot-->

was the typical wait between eating and falling ill. Half of these cases waited
no longer, and all of them between 3 and
7 hours.

{{% /lectures/keynumber %}}

The child's wait was 4 hours, well inside that range. A
wait this short points away from a germ that first has to multiply inside the
body, and towards a poison already sitting in the food. A poison made by a germ
is called a **toxin**. The timing cannot say which toxin it was, or which food
held it.

{{% lectures/code %}}

``` r
known <- cases[!is.na(cases$meal), ]
known$hours <- as.numeric(
  difftime(known$onset, known$meal, units = "hours"))
summary(known$hours)
```

       Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
      3.000   3.000   4.000   4.295   5.875   7.000 

``` r
known <- known[order(known$meal, known$onset), ]
known$row <- rev(seq_len(nrow(known)))
ggplot(known, aes(y = row, colour = child)) +
  geom_segment(aes(x = meal, xend = onset, yend = row),
               linewidth = 0.8) +
  geom_point(aes(meal), shape = 21, fill = "white", size = 2.5) +
  geom_point(aes(onset), size = 2.8) +
  annotate("text", x = at("1940-04-18 13:00"),
           y = max(known$row) - 1.6,
           label = "the child", colour = "#8a4b00") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_x_datetime(
    limits = at(c("1940-04-18 10:30", "1940-04-19 03:30")),
    breaks = at(c("1940-04-18 12:00", "1940-04-18 18:00",
                  "1940-04-19 00:00")),
    labels = c("12:00", "18:00", "00:00")
  ) +
  labs(x = NULL, y = "Guests") +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## Do not ask only the sick

The doctor's plan turns up a suspect at once, since
29 of the 46 cases had eaten baked ham. That
cannot convict the ham, because plenty of people who stayed well ate it too. We need, for each dish,
the share of eaters who fell ill, beside the share among those who left it alone.
In an outbreak this share is the **attack rate**, the
[risk](/lectures/community-epidemiology/frequency/) of falling ill during this one episode.
Despite its name, it is not a rate per unit of time.

{{% lectures/walkthrough id="1" %}}
Was it the ham, or the vanilla ice cream?
<!--slot-->

1.  Count the share ill among those who ate ham and among those who did not. (That
    46 ate ham and 46 were ill is a coincidence.)

    ate it: 29 / 46 = 63%

    did not: 17 / 29 = 59%

2.  Do the same for vanilla ice cream.

    ate it: 43 / 54 = 80%

    did not: 3 / 21 = 14%

3.  Divide the share among eaters by the share among the others.

    Ham: 1.1

    Vanilla ice cream: 5.6

{{% lectures/result %}}

Ham shows next to no difference. Those who ate vanilla ice cream fell ill
5.6 times as often as those who did not.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{risk ratio} = \frac{a / m}{b / n}$$

\(a\) of \(m\) people who ate the dish fell ill, and \(b\) of \(n\) people who
did not.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
with(supper, table(baked_ham, ill))
```

             ill
    baked_ham  0  1
            0 12 17
            1 17 29

``` r
with(supper, table(vanilla_ice_cream, ill))
```

                     ill
    vanilla_ice_cream  0  1
                    0 18  3
                    1 11 43

``` r
compare <- function(dish, data = supper) {
  ate <- data[[dish]]
  a <- sum(data$ill[which(ate == 1)]) # ill, ate it
  m <- sum(ate == 1, na.rm = TRUE)    # all who ate it
  b <- sum(data$ill[which(ate == 0)]) # ill, did not
  n <- sum(ate == 0, na.rm = TRUE)    # all who did not
  ratio <- (a / m) / (b / n)
  se <- sqrt(1 / a - 1 / m + 1 / b - 1 / n) # of log(ratio)
  data.frame(dish, a, m, b, n, ratio,
             low = ratio * exp(-1.96 * se),
             high = ratio * exp(1.96 * se))
}
dishes <- do.call(rbind, lapply(names(supper)[7:20], compare))
dish <- function(name) dishes[dishes$dish == name, ]
ham <- dish("baked_ham")
van <- dish("vanilla_ice_cream")
dishes[order(-dishes$ratio), -1]
```

        a  m  b  n     ratio       low      high
    12 43 54  3 21 5.5740741 1.9383022 16.029648
    11 27 40 19 35 1.2434211 0.8568272  1.804443
    5  16 23 30 52 1.2057971 0.8440186  1.722648
    7  18 27 28 48 1.1428571 0.7987807  1.635145
    14  4  6 42 69 1.0952381 0.6031301  1.988869
    4  18 28 28 47 1.0790816 0.7506803  1.551149
    1  29 46 17 29 1.0754476 0.7373399  1.568595
    3  23 37 23 37 1.0000000 0.7008053  1.426930
    9  19 31 27 44 0.9988053 0.6933537  1.438821
    2  26 43 20 32 0.9674419 0.6741715  1.388287
    6  21 37 25 38 0.8627027 0.6001615  1.240093
    10 13 24 33 51 0.8371212 0.5499443  1.274260
    8   2  4 44 71 0.8068182 0.2977644  2.186143
    13 25 47 20 27 0.7180851 0.5065865  1.017884

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Step three gives a [risk ratio](/lectures/community-epidemiology/association/), and a
value of 1 means that eaters and the others fared alike. Had we been unable to
reach most guests, we could have compared the sick with a sample of the well, in
a [case-control study](/lectures/community-epidemiology/case-control/).

{{% lectures/takeaway %}}

Baked ham made next to no difference, although 29 of the 46
sick had eaten it. Guests who ate vanilla ice cream fell ill
5.6 times as often as those who did not
(43 of 54 against 3 of 21).

{{% /lectures/takeaway %}}
<figure id="fig-dishes">
<img src="figures/fig-dishes-1.svg" alt="Risk ratios of 14 dishes with their intervals on a stretched scale. Vanilla ice cream is at 5.6, with an interval from 1.9 to 16, wholly to the right of 1. The intervals of all other dishes include 1. Chocolate ice cream is lowest, at 0.72." loading="lazy">
<figcaption>Figure 3: All 14 dishes. A point is the risk ratio, the line its 95% confidence interval. Only vanilla ice cream stands clear of 1.</figcaption>
</figure>

Plausible values of the vanilla ratio run from 1.9 to
16 (a 95% confidence interval). That is wide, because only
21 people passed up the vanilla, but it stays well above 1. The interval
takes for granted that one guest's illness did not cause another's, and that
people remembered rightly what they ate.

With 14 dishes, chance had 14 tries at fooling us.
That hardly matters here, because if vanilla ice cream had
nothing to do with the illness, a split this lopsided would turn up about once in
4 million suppers.

{{% lectures/deeper %}}
Fourteen dishes, fourteen chances to be fooled
<!--slot-->

A 95% interval is built to miss the truth about one time in 20. With
14 dishes that make no difference, and unrelated to one another,
the chance that at least one interval misses 1 would be
<span class="lc-nowrap">\(1 - 0.95^{14}\),</span> or
51%. The dishes are related, so take that as
a rough guide. A lone dish that only just clears 1 is weak evidence.

The blunt remedy, Bonferroni's, asks each comparison to pass 0.05 divided by the
number of comparisons, here 0.0036. The p-values below
come from Fisher's exact test, which asks how often a split at least this
lopsided would arise if the dish made no difference. Vanilla ice cream
passes easily. The next smallest, chocolate ice cream at
0.09, does not even pass 0.05.

Nobody had named vanilla ice cream beforehand, so the same guests suggested the
suspect and tested it. So evidence from outside the table, such as a laboratory
result, carries real weight.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
dishes$label <- gsub("_", " ", dishes$dish)
substr(dishes$label, 1, 1) <- toupper(substr(dishes$label, 1, 1))
dishes$label <- reorder(dishes$label, dishes$ratio)
dishes$main <- dishes$dish == "vanilla_ice_cream"
ggplot(dishes, aes(ratio, label, colour = main)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = label),
               linewidth = 0.9) +
  geom_point(aes(shape = main), size = 3) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_shape_manual(values = c(16, 18), guide = "none") +
  scale_x_log10(breaks = c(0.5, 1, 2, 4, 8, 16)) +
  labs(x = "Risk ratio (1 is no difference)", y = NULL)
```

``` r
p_value <- sapply(names(supper)[7:20], function(d) {
  fisher.test(table(supper[[d]], supper$ill))$p.value
})
signif(sort(p_value), 2)
```

      vanilla_ice_cream chocolate_ice_cream               cakes               jello 
                2.6e-07             8.9e-02             3.4e-01             4.4e-01 
                  water               rolls         brown_bread                milk 
                4.5e-01             4.8e-01             6.2e-01             6.4e-01 
          cabbage_salad           baked_ham              coffee             spinach 
                8.1e-01             8.1e-01             1.0e+00             1.0e+00 
          mashed_potato         fruit_salad 
                1.0e+00             1.0e+00 

``` r
p_van <- p_value[["vanilla_ice_cream"]]
```

{{% /lectures/code %}}

## The ice cream that seemed to protect

One dot in <a href="#fig-dishes" class="quarto-xref">Figure 3</a> leans the other way, because guests who took chocolate
ice cream fell ill *less* often than the others. Its interval includes 1, so it
may be chance, or chocolate may be keeping company with something else.

Many guests who skipped the vanilla took chocolate instead, so the chocolate
eaters included many who had avoided the dangerous dish. To untangle the two,
keep vanilla fixed.

{{% lectures/walkthrough id="2" %}}
Did chocolate ice cream protect anyone?
<!--slot-->

1.  Compare all guests with and without chocolate. Chocolate looks safer.

    ate it: 25 / 47 = 53%

    did not: 20 / 27 = 74%

2.  Only those who ate vanilla.

    ate it: 22 / 28 =
    79%

    did not: 20 / 25 =
    80%

3.  Only those who did not eat vanilla.

    ate it: 3 / 19 = 16%

    did not: 0 / 2 = 0%

{{% lectures/result %}}

Among vanilla eaters, chocolate shows next to no difference. Its apparent protection came
from the company it kept.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
with(supper, ftable(vanilla = vanilla_ice_cream,
                    chocolate = chocolate_ice_cream, ill = ill))
```

                      ill  0  1
    vanilla chocolate          
    0       0              2  0
            1             16  3
    1       0              5 20
            1              6 22

``` r
choc <- dish("chocolate_ice_cream")
with_van <- compare("chocolate_ice_cream",
                    subset(supper, vanilla_ice_cream == 1))
no_van <- compare("chocolate_ice_cream",
                  subset(supper, vanilla_ice_cream == 0))
```

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Something that goes with the food in question, and itself changes the risk of
illness, bends the comparison. It is a **confounder**, and it has
[a chapter of its own](/lectures/community-epidemiology/confounding/).

The third step also shows 3 guests who ate no vanilla and still fell
ill. All had taken chocolate. The investigator noted that one scoop had served
both kinds, and thought this the most plausible explanation. They had also all
eaten cake, so the scoop is likely but unproven.

{{% lectures/deeper %}}
The formal version: what to compute and how to report it
<!--slot-->

This is a **retrospective cohort study**: the people at one event form the
[cohort](/lectures/community-epidemiology/cohort/), and both what they ate and whether they
fell ill are collected afterwards.

With \(a\) ill among \(m\) who ate a food and \(b\) ill among \(n\) who did not,
the attack rates are \(a/m\) and <span class="lc-nowrap">\(b/n\),</span> and

$$RR = \frac{a/m}{b/n}$$

The interval is built on the logarithm, with standard error

$$s = \sqrt{\tfrac{1}{a} - \tfrac{1}{m} + \tfrac{1}{b} - \tfrac{1}{n}}$$

$$95\% \text{ interval} = RR \times e^{\pm 1.96 s}$$

It assumes independent outcomes, the same risk for everyone within a group apart
from chance, and counts large enough for a normal curve on the log scale. With
only 3 ill among those without vanilla, that last one is rough. It also
takes exposure and illness to be recorded without error, and the guests who were
not questioned to be much like those who were. The incubation figures rest on
rough meal times from half the cases, who need not be typical of the rest.

The **odds ratio** compares ill with well instead of ill with everybody.

Here it is 23.5, far from the risk ratio of 5.6,
because illness was common. It must not be read as "times as likely"
([why](/lectures/community-epidemiology/association/)). An exact method for the odds ratio
gives an interval from 5.2 to
139, also clear of 1.

A sentence for a report: "Of 75 persons interviewed,
46 (61%) were ill. The attack
rate was 80% (43 of 54) among those who ate
vanilla ice cream and 14% (3 of 21) among those
who did not (risk ratio 5.6, 95% CI 1.9 to
16.0)." Add the case definition, how many were not interviewed
and how many dishes were compared.

{{% lectures/code %}}

``` r
odds_ratio <- with(van, (a / (m - a)) / (b / (n - b)))
odds_ratio
```

    [1] 23.45455

``` r
exact <- fisher.test(table(supper$vanilla_ice_cream == 0,
                           supper$ill == 0))
exact$conf.int
```

    [1]   5.216064 138.865034
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Act first, then finish proving

Step six asks what can protect people today. A health officer with a strong
suspicion does not wait for the laboratory, because nobody is harmed by an
uneaten dessert, so act and go on testing. The
file says that all the remaining ice cream was condemned, but dates this 19 May,
a month after the supper. Either that is a slip of the pen, or it was late.

In 1940 both ice creams also went to the state laboratory. It found large
numbers of staphylococci, a family of round bacteria, in the vanilla, among them
*Staphylococcus aureus*, and only a few in the chocolate.

Some strains of *Staphylococcus aureus* leave toxins in food. The illness starts
fast, about 2 to 8 hours after eating, with nausea, violent vomiting and cramps,
with or without diarrhoea, and mostly passes within a day or two.[^3] Our
guests fit well. Still, no toxin was tested for and no stool samples were
examined. The table of dishes alone could never have named a germ.

We do not know how the germs got in. The milk was boiled on 17 April, and the mix stood overnight,
covered, in the church basement before it was frozen. The report reasoned that
the germs arrived between that evening and the next morning, and could not say
how. A child ill from an 11:00 dish fits that. Staphylococci also grew from the
noses or throats of the two people who had made the ice cream. Many healthy
people carry them, and the report calls any link a matter of conjecture. Nothing
here says that anybody was careless.

{{% lectures/deeper %}}
Does the answer hang on how we counted?
<!--slot-->

A case definition is a choice, so try the other choices and see what moves.

{{% lectures/table %}}
<div class="table-scroll">

| Counted                | Ate vanilla | Did not | Ratio |
|:-----------------------|------------:|--------:|------:|
| All cases              |    43 of 54 | 3 of 21 |   5.6 |
| No child               |    42 of 53 | 3 of 21 |   5.5 |
| No child, no late case |    41 of 52 | 3 of 21 |   5.5 |

</div>
<!--slot-->
How many were ill, with and without vanilla ice cream, under three ways of counting.
{{% /lectures/table %}}

The "late case" is the one guest who fell ill at 10:30 the next morning. Her
meal time was not recorded, so we cannot say why she was so late.

The result also holds for women and men separately.

Among women 87% of vanilla eaters and 23%
of the others fell ill. Among men the figures are 70% and
0%. The groups are small, so read the direction and not the
exact share.

{{% lectures/code %}}

``` r
late <- supper$onset > at("1940-04-19 03:00") & supper$ill == 1
kids <- supper$person == 52
trials <- list(
  "All cases" = supper,
  "No child" = supper[!kids, ],
  "No child, no late case" = supper[!(kids | late), ]
)
tried <- do.call(rbind, lapply(trials, function(d) {
  compare("vanilla_ice_cream", d)
}))
tried[, c("a", "m", "b", "n", "ratio")]
```

                            a  m b  n    ratio
    All cases              43 54 3 21 5.574074
    No child               42 53 3 21 5.547170
    No child, no late case 41 52 3 21 5.519231

``` r
by_sex <- aggregate(ill ~ vanilla_ice_cream + sex,
                    data = supper, FUN = mean)
by_sex
```

      vanilla_ice_cream    sex       ill
    1                 0 female 0.2307692
    2                 1 female 0.8709677
    3                 0   male 0.0000000
    4                 1   male 0.6956522

``` r
rate <- function(s, v) {
  num(100 * by_sex$ill[by_sex$sex == s &
                       by_sex$vanilla_ice_cream == v])
}
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Tell the people

Step ten is to tell people, so the drill ends with an answer. Most likely it was the vanilla ice cream, with staphylococci
in it and probably their toxin. Nobody was handed a dessert by lot, so the
dishes alone show only what went with illness, but the laboratory and the
child's early taste point the same way. The letter below is our own draft and is
not part of the 1940 file.

> **To everyone who came to the supper on 18 April**
>
> Many of you were ill that night, and we are sorry. Our evidence points to the
> vanilla ice cream, which held large numbers of a germ, staphylococcus. We do
> not know how it got in, and we blame nobody. If any ice cream is left, do not
> eat it.
>
> Next time, wash hands before handling food, and keep milk mixtures cold until
> they are served. Cooking again does not reliably destroy the toxin.
>
> If you are still unwell, please see a doctor.

[^1]: Centers for Disease Control and Prevention (2003). *Oswego: an outbreak
    of gastrointestinal illness following a church supper*. Case Studies in
    Applied Epidemiology 401-303, student's guide, which quotes the
    investigator's report of 1940.
    <https://www.cdc.gov/eis/downloads/xoswego-401-303-student.pdf>. The rows we
    use come from the R package epitools.

[^2]: King, M. E., Bensyl, D. M., Goodman, R. A., & Rasmussen, S. A.
    Conducting a field investigation. In *The CDC Field Epidemiology Manual*.
    Centers for Disease Control and Prevention.
    <https://www.cdc.gov/field-epi-manual/php/chapters/field-investigation.html>

[^3]: Argudín, M. Á., Mendoza, M. C., & Rodicio, M. R. (2010). Food
    poisoning and *Staphylococcus aureus* enterotoxins. *Toxins*, 2(7),
    1751-1773. <https://doi.org/10.3390/toxins2071751>
