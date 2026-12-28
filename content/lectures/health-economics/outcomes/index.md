---
title: How Much Is a Better Year?
description: >-
  The doctor says the patients feel better, and the director asks how much
  better. We turn five questions into a number between dead and healthy, count
  years with it, and look at what the number leaves out.
date: 2024-08-17T00:00:00.000Z
weight: 70
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/outcomes/
  - /lectures/health-econ/outcomes/slide/
params:
  kind: lecture
---


"They feel better," says the doctor. The director, who holds the budget, waits
for more, and then asks. "How much better?"

"Much better. Ask them."

"I also pay for the eye ward, the kidney ward and the vaccines. They all tell me
that their patients are better. By how much?"

Both of them look at you.

## Every ward counts in its own units

We have a trial that compares the exercise programme with usual care. It is
**simulated**. The age, sex and diagnosis of its 302 patients are real
records,[^1] but nobody was ever put into a group by lot, and we invented
everything that happens to them afterwards. It can teach the method. It cannot
say whether exercise works.

The obvious answer to the director is to report what a ward already counts:
sessions attended, attacks of chest pain avoided, millimetres of blood pressure.
These are **natural units**. Sessions are what we put in, not what patients get
out. And the eye ward counts letters read on a chart. No director can add a
letter to a millimetre of mercury, or say which is worth more.

A unit for every ward needs the two things that all of them produce: time alive,
and how good that time is. Time we can count. For "how good" we need a number,
which economists call a **utility**, as they do
[the worth of money](/lectures/health-economics/insurance/). Full health is 1 and dead is 0. It says how
much a state of health is preferred, not merely what it is like. Nobody has a
meter for that. So we ask.

## Would you give up some years?

Imagine ten years with chest pain whenever you climb stairs, and then death. Now
you are offered fewer years in full health instead. How few would you accept? We
change the offer until you cannot choose between the two. This is the **time
trade-off**.

Suppose you stop at seven. Ten years like this are worth seven healthy ones to
you, so each is worth 0.7 of a healthy year. That is its utility.

<figure id="fig-tto">
<img src="figures/fig-tto-1.svg" alt="Two shaded rectangles. The left one is ten years long and 0.7 high, the right one seven years long and 1 high. Each is labelled with an area of 7 healthy years." loading="lazy">
<figcaption>Figure 1: A time trade-off. Both rectangles hold seven healthy years.</figcaption>
</figure>

In <a href="#fig-tto" class="quarto-xref">Figure 1</a>, length is years, height is utility, and area is what those years
are worth. The two areas are equal. Keep that picture.

A second way asks how big a risk of sudden death you would accept for a
treatment that would otherwise restore your health. Neither way is a
thermometer. Some
states are judged so bad that people would rather die than spend years in them.
Their utility is below zero, which means **worse than dead**.

{{% lectures/deeper %}}
The gamble, worse than dead, and the formula
<!--slot-->

**The time trade-off.** With \(x\) years in full health judged as good as \(t\)
years in the state, the utility is

$$u = \frac{x}{t}$$

**The standard gamble.** You can stay in your state for the rest of your life,
for certain. Or you can take a treatment. With probability \(p\) it gives you
full health for the same time, and with probability \(1 - p\) it kills you at
once. We change \(p\) until you cannot choose. Suppose you stop at
<span class="lc-nowrap">\(p = 0.85\).</span> You would accept up to 15 chances in 100 of
dying to be rid of the chest pain, and no more. The utility of the state is \(p\)
itself, 0.85.

The two ways need not give the same number. A time trade-off also reflects how
much you care about later years compared with early ones. A gamble also reflects
how you feel about risk. Both take an interviewer and patience.

**Worse than dead.** For a state that somebody would rather die than spend ten
years in, the question changes. One life is \(x\) years in full health. The other
is ten years in full health followed by ten years in the state. Suppose you
cannot choose when \(x\) is 4. The second life, with its ten good years and ten
bad ones, is worth only 4 good years. So the bad ten are worth \(4 - 10 = -6\)
good years, and each of them is worth -0.6.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
same <- data.frame(
  offer = factor(c("10 years with chest pain",
                   "7 years in full health"),
                 c("10 years with chest pain",
                   "7 years in full health")),
  years = c(10, 7), u = c(0.7, 1))
ggplot(same) +
  geom_rect(aes(xmin = 0, xmax = years, ymin = 0, ymax = u),
            fill = "#0f7981", alpha = 0.35) +
  geom_text(aes(years / 2, u / 2,
                label = paste(years * u, "healthy years"))) +
  facet_wrap(~offer) +
  scale_x_continuous(breaks = c(0, 7, 10), limits = c(0, 10)) +
  labs(x = "Years", y = "Utility")
```

{{% /lectures/code %}}

## Five questions, 3,125 answers

We cannot interview every patient in a trial like this. So the job is split in
two. Patients only **describe** their health. How much each description
is worth has been asked before, of other people.

One of the most used descriptions is a short questionnaire, the **EQ-5D-5L**. It
asks about today, under five headings: mobility, self-care (washing and
dressing), usual activities, pain or discomfort, and anxiety or depression. Each
has five levels, from 1, no problems, to 5, extreme problems or unable.

So an answer is five digits, from 11111 to 55555, and there are 3,125
possible answers. In our simulated trial, patients answered at the start, at six
months and at twelve.

{{% lectures/code %}}

``` r
trial <- read.csv("../../data/trial.csv", na.strings = "",
  colClasses = c(eq_0 = "character", eq_6 = "character",
                 eq_12 = "character")) # simulated
values <- read.csv("../../data/eq5d.csv")
head(trial[c("patient", "arm", "eq_0", "eq_6", "eq_12")], 4)
```

      patient       arm  eq_0  eq_6 eq_12
    1       1 programme 21222 21233 11112
    2       2 programme 22222 22223 11221
    3       3     usual 11111 11111 11111
    4       4     usual 21121 11131 11112

{{% /lectures/code %}}

## What each answer takes off

To turn five digits into a utility we need a **value set**: a number for every
possible answer. Purba and colleagues made one for Indonesia.[^2] They
interviewed 1,054 members of the public aged 17 or over, chosen to resemble the
country, who made time trade-offs and judged which of two states of health was
better. A statistical model joined both kinds of answer and filled in the states
that nobody had judged.

<figure id="fig-values">
<img src="figures/fig-values-1.svg" alt="Five small bar charts in two rows, one for each question, with levels 1 to 5. All bars rise with the level. Mobility rises furthest, to about 0.6 at level 5. Activities reaches nearly 0.4, self-care and anxiety about 0.3, and pain about 0.25." loading="lazy">
<figcaption>Figure 2: What each level of each question takes off full health, in Indonesia.</figcaption>
</figure>

In <a href="#fig-values" class="quarto-xref">Figure 2</a>, mobility weighs most. Being unable to walk takes off
0.613, extreme pain only
0.246. The steps are uneven too: going
from moderate to severe trouble with walking costs far more than going from
slight to moderate.

To score an answer by hand, take 21232: slight problems in walking, none
in washing, slight ones in usual activities, moderate pain and slight anxiety.

{{% lectures/walkthrough id="1" %}}
What is the answer 21232 worth?
<!--slot-->

1.  Look up what each of the five digits takes off, and add them up.

    0.119 + 0.000 + 0.090 + 0.095 + 0.079 = 0.383

2.  Start at full health, which is 1, and take the total off.

    1 - 0.383 = 0.617

{{% lectures/result %}}

This state of health is worth 0.617.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
took <- c(0.119, 0, 0.090, 0.095, 0.079) # 2, 1, 2, 3, 2
1 - sum(took)
```

    [1] 0.617

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
{{% lectures/code %}}

``` r
dimensions <- unique(values$dimension)
matrix(values$loss, 5,
       dimnames = list(level = 1:5, dimensions))
```

         
    level mobility self_care activities  pain anxiety
        1    0.000     0.000      0.000 0.000   0.000
        2    0.119     0.101      0.090 0.086   0.079
        3    0.192     0.140      0.156 0.095   0.134
        4    0.410     0.248      0.301 0.198   0.227
        5    0.613     0.316      0.385 0.246   0.305

``` r
headings <- factor(values$dimension, dimensions,
  c("Mobility", "Self-care", "Activities", "Pain", "Anxiety"))
ggplot(cbind(values, headings), aes(level, loss)) +
  geom_col(fill = "#0f7981") +
  facet_wrap(~headings, ncol = 3) +
  labs(x = "Level (1 no problem, 5 extreme)",
       y = "Taken off full health")
```

{{% lectures/then %}}
What is the answer 21232 worth?
{{% /lectures/then %}}

``` r
utility <- function(answers) {
  loss <- sapply(1:5, function(d) {
    level <- as.integer(substr(answers, d, d))
    values$loss[5 * (d - 1) + level]
  })
  1 - rowSums(loss)
}
utility(c("21232", "11111"))
```

    [1] 0.617 1.000

{{% /lectures/code %}}

## Why not simply add the digits?

It is tempting to skip the value set and add the five digits. Here are three
answers with the same sum.

{{% lectures/table %}}
<div class="table-scroll">

| Answer | Trouble                                     | Sum | Utility |
|:-------|:--------------------------------------------|----:|--------:|
| 51111  | Cannot walk, nothing else                   |   9 |   0.387 |
| 11115  | Extreme anxiety or depression, nothing else |   9 |   0.695 |
| 22221  | A little of nearly everything               |   9 |   0.604 |

</div>
<!--slot-->
Three answers with the same sum and unequal utilities.
{{% /lectures/table %}}

A sum treats every question and every step as equal, and has no place for dead.

The worst answer, 55555, is worth -0.865. In all,
1,108 of the 3,125 possible answers, or
35%, lie below zero. Read that with care. It is a
judgement by the public about states that they imagined. It is not a verdict on
any patient, and nobody was asked whether their own life was worth living.

{{% lectures/code %}}

``` r
three <- c("51111", "11115", "22221")
digits <- strsplit(three, "")
data.frame(answers = three,
  sum = sapply(digits, function(x) sum(as.numeric(x))),
  utility = utility(three))
```

      answers sum utility
    1   51111   9   0.387
    2   11115   9   0.695
    3   22221   9   0.604

``` r
states <- do.call(paste0, expand.grid(1:5, 1:5, 1:5, 1:5, 1:5))
every <- round(utility(states), 3)
c(states = length(every), below_zero = sum(every < 0))
```

        states below_zero 
          3125       1108 

``` r
range(every)
```

    [1] -0.865  1.000

{{% /lectures/code %}}

## A year has length and depth

A **quality-adjusted life year**, or **QALY**, is one year lived in full health.
Utility times years gives QALYs, so two years at a utility of 0.5 make one QALY.
When health changes over time, the QALYs are the **area** under the line of
utility. It is the rectangle again, with an uneven top.

The trial gives only three snapshots of a year, so we must say what happened in
between. <a href="#fig-patient" class="quarto-xref">Figure 3</a> shows the first patient in two ways: with straight lines
between the answers, or with each answer held until the next.

<figure id="fig-patient">
<img src="figures/fig-patient-1.svg" alt="Two panels with the same three dots, at months 0, 6 and 12, at about 0.63, 0.56 and 0.92. Left, straight lines join the dots. Right, each value is held flat until the next, so the last dot sits far above the shaded area." loading="lazy">
<figcaption>Figure 3: The first patient’s year, drawn two ways. The shaded area is the QALYs. Simulated data.</figcaption>
</figure>

Nobody asked at month 3, so neither picture is the truth. Yet they differ by
0.074 QALYs, more than the gain between the groups that we
are about to find. Straight lines are the usual convention.

{{% lectures/walkthrough id="2" %}}
How many QALYs did the first patient have in the year?
<!--slot-->

1.  Take the first half year. Its utility is the average of its two ends, and it
    lasts 0.5 of a year.

    (0.626 + 0.562) / 2 × 0.5 = 0.297

2.  Do the same for the second half year.

    (0.562 + 0.921) / 2 × 0.5 = 0.371

3.  Add the two halves.

    0.297 + 0.371 = 0.668

{{% lectures/result %}}

The first patient had 0.668 QALYs: a year as good as about
8 months in full health.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{QALYs} = \frac{u_0 + 2\,u_6 + u_{12}}{4}$$

<span class="lc-nowrap">\(u_0\),</span> \(u_6\) and \(u_{12}\) are the utilities at the start, at month 6 and at
month 12.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Somebody who dies counts as 0 from then on. The dead are counted, not dropped.

{{% lectures/code %}}

``` r
trial$u_0 <- utility(trial$eq_0)
trial$u_6 <- utility(trial$eq_6)
trial$u_12 <- utility(trial$eq_12)
# from death on, the utility is 0
trial$u_6[trial$died == 1 & trial$death_month < 6] <- 0
trial$u_12[trial$died == 1 & trial$death_month < 12] <- 0
```

``` r
first <- unlist(trial[1, c("u_0", "u_6", "u_12")])
dots <- data.frame(month = c(0, 6, 12), u = first)
by_lines <- (first[[1]] + 2 * first[[2]] + first[[3]]) / 4
by_steps <- (first[[1]] + first[[2]]) / 2
areas <- format(c(by_lines, by_steps), digits = 2)
titles <- paste0(c("Straight lines: ", "Steps: "), areas, " QALYs")
paths <- rbind(
  data.frame(dots, how = titles[1]),
  data.frame(month = c(0, 6, 6, 12), u = first[c(1, 1, 2, 2)],
             how = titles[2]))
ggplot(paths, aes(month, u)) +
  geom_ribbon(aes(ymin = 0, ymax = u), fill = "#0f7981",
              alpha = 0.3) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = dots, size = 3) +
  facet_wrap(~factor(how, titles)) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  ylim(0, 1) +
  labs(x = "Month", y = "Utility")
```

``` r
trial$qaly <- with(trial, (u_0 + 2 * u_6 + u_12) / 4)
trial$cost <- with(trial, 4 * sessions + 15 * visits + 60 * nights)
trial[c(1, 10), c("patient", "u_0", "u_6", "u_12",
                  "death_month", "qaly")]
```

       patient   u_0   u_6  u_12 death_month    qaly
    1        1 0.626 0.562 0.921        33.7 0.66775
    10      10 1.000 0.000 0.000         3.5 0.25000

{{% /lectures/code %}}

## Then everybody

A QALY needs all three utilities, and people skip questionnaires. In the
programme group
33 patients have no QALY, and in
usual care 32. Here we use only the
237 with complete answers. That is safe only if those who stayed
silent are like those who answered, which is doubtful.
[The Trial with a Price Tag](/lectures/health-economics/trial/) deals with it.

<figure id="fig-all">
<img src="figures/fig-all-1.svg" alt="Two panels, usual care and programme. In each, a dense web of thin lines, many of them at 1, a few falling to 0. The thick mean line lies near 0.8. It drifts down slightly in usual care and rises slightly, then levels off, in the programme." loading="lazy">
<figcaption>Figure 4: Patients with complete answers (thin lines) and their mean (thick). Simulated data.</figcaption>
</figure>

In <a href="#fig-all" class="quarto-xref">Figure 4</a>, people differ far more than the groups do. On average the programme
group had 0.037 QALYs more. Plausible values run from a loss of
0.012 to a gain of 0.087 (a 95% confidence
interval). These data fit a small loss as well as a sizeable gain.

{{% lectures/code %}}

``` r
trial$arm <- factor(trial$arm, c("usual", "programme"))
table(trial$arm, missing = is.na(trial$qaly))
```

               missing
                FALSE TRUE
      usual       119   32
      programme   118   33

``` r
known <- trial[!is.na(trial$qaly), ]
```

``` r
long <- data.frame(patient = known$patient, arm = known$arm,
  month = rep(c(0, 6, 12), each = nrow(known)),
  u = c(known$u_0, known$u_6, known$u_12))
ggplot(long, aes(month, u)) +
  geom_line(aes(group = patient), colour = "#0f7981",
            alpha = 0.25) +
  stat_summary(fun = mean, geom = "line", linewidth = 2) +
  facet_wrap(~arm, labeller = as_labeller(
    c(usual = "Usual care", programme = "Programme"))) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  labs(x = "Month", y = "Utility")
```

``` r
gain <- function(model)
  round(c(gain = coef(model)[["armprogramme"]],
          confint(model)["armprogramme", ]), 3)
plain <- lm(qaly ~ arm, known)
gain(plain)
```

      gain  2.5 % 97.5 % 
     0.037 -0.012  0.087 

{{% /lectures/code %}}

## They did not start in the same place

{{% lectures/table %}}
<div class="table-scroll">

| Group      | Utility at the start | QALYs in the year |
|:-----------|---------------------:|------------------:|
| Usual care |                0.816 |             0.787 |
| Programme  |                0.800 |             0.825 |

</div>
<!--slot-->
The programme group started lower and still had more QALYs. Simulated data.
{{% /lectures/table %}}

Chance does that, even when patients are put into groups by lot. But the start is
part of the QALY, and people who start higher tend to stay higher. So usual care
had a head start that owes nothing to the programme.

The cure is to compare patients who started alike. In <a href="#fig-adjust" class="quarto-xref">Figure 5</a>, further right
means a better start and higher means a better year. We draw a straight line
through each group, both with the same slope. The upright gap between the lines
is the gain for patients who started at the same point. This is a
**regression**.

<figure id="fig-adjust">
<img src="figures/fig-adjust-1.svg" alt="Scatter plot of starting utility against QALYs, circles for usual care and triangles for the programme. Both rise together. Two parallel fitted lines run through the cloud, the one for the programme slightly higher. A few points lie far below both." loading="lazy">
<figcaption>Figure 5: Utility at the start and QALYs in the year. The gap between the lines is the gain. Simulated data.</figcaption>
</figure>

The programme's line lies a little higher. We can rebuild that gap by hand.

{{% lectures/walkthrough id="3" %}}
How much of the gain did the head start hide?
<!--slot-->

1.  Take the gain as we first saw it, worked out before rounding.

    0.037 QALYs

2.  Measure the head start of usual care, in utility at the start.

    0.816 - 0.800 = 0.016

3.  Ask what that head start is worth. Along the lines, one whole unit of utility
    at the start goes with 0.79 more QALYs.

    0.79 × 0.016 = 0.013

4.  Hand that back to the programme group.

    0.037 + 0.013 = 0.050

{{% lectures/result %}}

Between patients who started alike, the programme group had
0.050 more QALYs.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\begin{aligned}
\text{QALYs} = {} & \beta_0 + \beta_1 P \\
                 & + \beta_2 u_0 + \text{error}
\end{aligned}$$

\(P\) is 1 in the programme and 0 in usual care, \(u_0\) is the utility at the
start, and \(\beta_1\) is the gain we want.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Days are easier to picture than thousandths of a year.

{{% lectures/keynumber %}}
18 days
<!--slot-->

more in full health in the year, averaged over the patients of our simulated
trial. It is not 18 days for each of them.

{{% /lectures/keynumber %}}

Plausible values for the gain run from 0.017 to
0.083 QALYs (a 95% confidence interval). The method takes
for granted that a head start counts the same in both groups (letting it differ
leaves the gain unchanged) and that patients scatter evenly about the lines. The
second is not quite so here, so treat the ends of that range as approximate.

{{% lectures/deeper %}}
A death, and the two lines checked
<!--slot-->

**A death.** Patient 10 of the simulated trial started in full health and died at
month 3.5. We put 0 at month 6 and draw a straight line
down to it, which gives 0.25 QALYs. Holding full health until the
death itself would give 0.29. That is a
convention again.

**The head start.** People who start higher tend to stay higher: the correlation between the utility
at the start and the year's QALYs, among patients with complete answers, is
0.74. Manca and colleagues showed why the
start should be allowed for whether or not the difference between the groups at
the start is "significant".[^3]

Allowing for the start also narrows the interval, because the start explains much
of why patients differ.

The regression assumes one slope for both groups. We check by letting each have
its own, with the start measured from its average.

The slopes do differ, 0.91 in usual care and
0.69 in the programme. The gain at
the average start is still 0.050.

The interval also assumes that the scatter about the lines is even and roughly
bell-shaped. It is not: <a href="#fig-adjust" class="quarto-xref">Figure 5</a> has a long tail downwards, much of it from
deaths.

{{% lectures/code %}}

``` r
apart <- lm(qaly ~ arm * I(u_0 - mean(u_0)), known)
round(unname(coef(apart)), 3)
```

    [1]  0.780  0.050  0.908 -0.215

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
arms <- aggregate(cbind(u_0, u_6, u_12, qaly) ~ arm, known, mean)
print(arms, digits = 3)
```

            arm   u_0   u_6  u_12  qaly
    1     usual 0.816 0.780 0.773 0.787
    2 programme 0.800 0.836 0.826 0.825

``` r
adjusted <- lm(qaly ~ arm + u_0, known)
gain(adjusted)
```

      gain  2.5 % 97.5 % 
     0.050  0.017  0.083 

``` r
slope <- coef(adjusted)[["u_0"]]
```

``` r
known$group <- factor(known$arm,
  labels = c("Usual care", "Programme"))
ggplot(known, aes(u_0, qaly, colour = group, shape = group)) +
  geom_point(size = 2, alpha = 0.6) +
  geom_line(aes(y = fitted(adjusted), linetype = group),
            linewidth = 1) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  labs(x = "Utility at the start", y = "QALYs in the year",
       colour = NULL, shape = NULL, linetype = NULL)
```

{{% lectures/then %}}
A death, and the two lines checked
{{% /lectures/then %}}
{{% /lectures/code %}}

## The same idea, upside down

The World Health Organization counts in another unit, the **disability-adjusted
life year**, or **DALY**: a year of healthy life **lost**, to an early death or to
illness. A good programme prevents DALYs. A DALY cannot simply be swapped for a
QALY.

{{% lectures/deeper %}}
How a DALY is counted
<!--slot-->

A DALY adds two parts:[^4]

$$\text{DALY} = \text{YLL} + \text{YLD}$$

YLL are the years of life lost by dying early, and YLD the years lived with
disability. The first part compares the age at death with a standard table of how
much longer one could hope to live at that age under the best conditions
foreseen, the same table for every country. The second multiplies the years of
illness by a **disability weight**, which runs the other way from a utility: 0 is
full health and 1 is dead. The weights come from surveys that show two imaginary
people and ask who is healthier.[^5]

Take an invented man. He has moderate angina, chest pain on walking uphill, from
age 55, and dies at 65. The organisation's weight for that angina is 0.080, and
its table says that a death between 65 and 69 loses 26.21 years.

<figure id="fig-daly">
<img src="figures/fig-daly-1.svg" alt="Health plotted against age from 55 to about 91. From 55 to 65 a grey block reaches almost to 1, with a thin orange strip on top. From 65 onwards a tall teal block fills the whole height: the years of life lost, far larger than the strip." loading="lazy">
<figcaption>Figure 6: The DALYs of an invented man: a thin slice for ten years with angina, and a large block for the years lost by dying at 65.</figcaption>
</figure>

He counts for 27.01 DALYs, nearly all of them from dying (see
<a href="#fig-daly" class="quarto-xref">Figure 6</a>). Two cautions. A disability weight is not one minus an EQ-5D utility,
since other people were asked another question, so do not swap the units. And the
first DALY of the 1990s gave less weight to the young and the old and counted
later years for less. The organisation has since dropped both.

{{% lectures/code %}}

``` r
weight <- 0.080 # moderate angina
ill <- 10       # years lived with it, age 55 to 65
left <- 26.21   # years lost by a death at 65 to 69
c(with_disability = weight * ill, life_lost = left,
  DALYs = weight * ill + left)
```

    with_disability       life_lost           DALYs 
               0.80           26.21           27.01 

``` r
ggplot() +
  annotate("rect", xmin = 55, xmax = 65, ymin = 0,
           ymax = 1 - weight, fill = "grey80") +
  annotate("rect", xmin = 55, xmax = 65, ymin = 1 - weight,
           ymax = 1, fill = "#8a4b00") +
  annotate("rect", xmin = 65, xmax = 65 + left, ymin = 0,
           ymax = 1, fill = "#0f7981", alpha = 0.6) +
  annotate("text", x = 60, y = 0.46, label = "lived") +
  annotate("text", x = 60, y = 1.08,
           label = paste("lost to illness:", weight * ill)) +
  annotate("text", x = 65 + left / 2, y = 0.5,
           label = paste("lost by death:", left, "years")) +
  scale_y_continuous(breaks = c(0, 0.5, 1)) +
  labs(x = "Age", y = "Health (1 = full)")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## What the number leaves out

A QALY is a QALY, whoever gets it. That is its strength, and the complaint
against it.

- **Severity.** Lifting somebody from 0.3 to 0.5 for a year, or from 0.7 to 0.9,
  gives the same 0.2 QALYs. Many people would help the first one first.
- **Disability.** Ten more years at a utility of 0.6 count as 6 QALYs,
  at 0.9 as 9. The arithmetic rates saving the first life lower.
- **Age.** Saving the young usually gains more years, so the sum favours them.
  Whether it should is argued both ways.
- **Whose values.** The public imagines states that patients live in, and the
  public of another country values them differently.
- **Everything not asked.** Sight, hearing, a family's money and the people a
  patient looks after are not among the five questions.

{{% lectures/takeaway %}}

A QALY counts how much health is gained, not who gains it.

{{% /lectures/takeaway %}}

Still, the director must choose between the eye ward and the heart ward, with or
without a common unit. Without one the weights are hidden. With one you can
dispute them and change them. Experts have also drawn up a checklist to read
beside the cost per QALY.

{{% lectures/deeper %}}
Whose values, and a checklist beside the QALY
<!--slot-->

**Whose values.** Of the Indonesians asked, only 1.9% had any trouble washing or
dressing themselves. Pain weighs least in the Indonesian set, and Purba and
colleagues note that it was among the two heaviest in the sets then published for
England and the Netherlands.

**A checklist.** An expert group, among them Erik Nord and Norman Daniels, who
have written on the challenges to the QALY, turned concerns like those above into
a checklist to be read beside the cost per QALY.[^6] It asks about severity,
about people who cannot be restored to full health, about health already lost,
about fairness between groups such as rich and poor, and about money, work and
care for others. It does not propose age as a reason of its own. It reports that
studies of what the public prefers find a special wish to help the severely ill.
It offers no formula, and it reminds its readers that extra weight for one group
is health taken from another.

Two papers printed side by side in 2009 are called "QALYs: the
basics"[^7] and "QALYs: some challenges".[^8]

{{% /lectures/deeper %}}

## What we can say

In a simulated trial, among patients with complete answers, the programme group
had 0.050 more QALYs in the first year
(0.017 to 0.083), after allowing for
where they started and using Indonesian values.

We cannot say that exercise works, because nobody exercised. Nor can we say what
happened to those who did not answer, what happens after the year, or whether the
five questions caught what patients care about.

"So, 18 days," says the director. "And what do
I pay for them?"

The programme costs about US\$ 250 more per patient in
the first year, among patients whose costs are known, in US dollars of 2022 and
at prices that we invented for sessions, visits and nights in hospital. So the
director has two numbers, about
US\$ 250 against
0.050 QALYs. Is that a good exchange? That is the question of
[Is It Worth It?](/lectures/health-economics/comparison/)

{{% lectures/code %}}

``` r
money <- aggregate(cost ~ arm, trial, mean)
print(money, digits = 3)
```

            arm cost
    1     usual  177
    2 programme  430

{{% /lectures/code %}}

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The trial in
    [trial.csv](/lectures/data/trial.csv) is simulated by us from these records.
    The value set is in [eq5d.csv](/lectures/data/eq5d.csv).

[^2]: Purba, F. D., Hunfeld, J. A. M., Iskandarsyah, A., Fitriana, T. S.,
    Sadarjoen, S. S., Ramos-Goñi, J. M., Passchier, J., & Busschbach, J. J. V.
    (2017). The Indonesian EQ-5D-5L value set. *PharmacoEconomics*, 35(11),
    1153--1165. <https://doi.org/10.1007/s40273-017-0538-9>. Open access,
    CC BY-NC 4.0, as is our table of its values.

[^3]: Manca, A., Hawkins, N., & Sculpher, M. J. (2005). Estimating mean QALYs
    in trial-based cost-effectiveness analysis: the importance of controlling for
    baseline utility. *Health Economics*, 14(5), 487--496.
    <https://doi.org/10.1002/hec.944>

[^4]: World Health Organization (2026). *WHO methods and data sources for global
    burden of disease estimates 2000--2023*. Global Health Estimates Technical Paper
    WHO/DSA/DDA/GHE/2026.3.
    [Full text](https://cdn.who.int/media/docs/default-source/gho-documents/global-health-estimates/ghe2023_daly_methods.pdf).
    The life table is Table 2.1, the weights Annex Table C.

[^5]: Salomon, J. A., Haagsma, J. A., Davis, A., et al. (2015). Disability
    weights for the Global Burden of Disease 2013 study. *The Lancet Global Health*,
    3(11), e712--e723. <https://doi.org/10.1016/S2214-109X(15)00069-8>

[^6]: Norheim, O. F., Baltussen, R., Johri, M., et al. (2014). Guidance on
    priority setting in health care (GPS-Health): the inclusion of equity criteria
    not captured by cost-effectiveness analysis. *Cost Effectiveness and Resource
    Allocation*, 12, 18. <https://doi.org/10.1186/1478-7547-12-18>. Advice by
    experts, not a test of whether the advice helps.

[^7]: Weinstein, M. C., Torrance, G., & McGuire, A. (2009). QALYs: the
    basics. *Value in Health*, 12(Suppl 1), S5--S9.
    <https://doi.org/10.1111/j.1524-4733.2009.00515.x>. We could not read its text,
    so nothing here rests on it.

[^8]: Nord, E., Daniels, N., & Kamlet, M. (2009). QALYs: some challenges.
    *Value in Health*, 12(Suppl 1), S10--S15.
    <https://doi.org/10.1111/j.1524-4733.2009.00516.x>. We could not read its text,
    so nothing here rests on it.
