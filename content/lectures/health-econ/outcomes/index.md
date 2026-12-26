---
title: How Much Is a Better Year?
description: >-
  The doctor says the patients feel better, and the director asks how much
  better. We turn five questions into a number between dead and healthy, count
  years with it, and look at what the number leaves out.
date: 2026-12-26T00:00:00.000Z
weight: 70
tags:
  - health-economics
  - r
math: true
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

We have a trial of the programme against usual care. It is **simulated**. The 302
patients' age, sex and diagnosis are real records,[^1] but nobody was ever
randomised, and we invented everything that happens to them afterwards. It can
teach the method. It cannot say whether exercise works.

The obvious answer to the director is to report what a ward counts: sessions
attended, attacks of chest pain avoided, millimetres of blood pressure. These are
**natural units**, each thing measured in its own terms. Sessions are what we put
in, not what patients get out. And the eye ward counts letters read on a chart. No
director can add a letter to a millimetre of mercury, or say which is worth more.

A unit for every ward needs the two things that all of them produce: time alive,
and how good that time is. Time we can count. For "how good" we need a number,
which economists call a **utility**. Full health is 1 and dead is 0. It says how
much a state of health is preferred, not merely what it is like.

Nobody has a meter for that. So we ask.

## Would you give up some years?

The first way of asking is the **time trade-off**. Imagine ten years with chest
pain whenever you climb stairs, and then death. Now you are offered fewer years in
full health instead. How few would you accept? We change the offer until you cannot
choose between the two.

Suppose you stop at seven. Ten years like this are worth seven healthy ones to you,
so one such year is worth 0.7 of a healthy year. With \(x\) years in full
health judged as good as \(t\) years in the state, the utility is

$$u = \frac{x}{t}$$

<figure id="fig-tto">
<img src="figures/fig-tto-1.svg" alt="Two shaded rectangles. The left one is ten years long and 0.7 high, the right one seven years long and 1 high. Each is labelled with an area of 7 healthy years." loading="lazy">
<figcaption>Figure 1: A time trade-off. Ten years at a utility of 0.7 and seven years in full health cover the same area.</figcaption>
</figure>

The two shapes in <a href="#fig-tto" class="quarto-xref">Figure 1</a> have the same area. Keep that picture.

Some states are so bad that a person would rather die than spend ten years in
them. Then the question changes. One life is \(x\) years in full health. The other
is ten years in full health followed by ten years in the state. Suppose you cannot
choose when \(x\) is 4. The second life, with its ten good years and ten bad ones,
is worth only 4 good years. So the bad ten are worth \(4 - 10 = -6\) good years, and
each of them is worth -0.6. A utility below zero means **worse than dead**.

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

## Or would you take a gamble?

The second way is the **standard gamble**. You can stay in your state for the rest
of your life, for certain. Or you can take a treatment. With probability \(p\) it
gives you full health for the same time, and with probability \(1 - p\) it kills
you at once. We change \(p\) until you cannot choose.

Suppose you stop at <span class="lc-nowrap">\(p = 0.85\).</span> You would accept up to 15
chances in 100 of dying to be rid of the chest pain, and no more. The utility of
the state is \(p\) itself, 0.85.

The two ways need not give the same number. A time trade-off also reflects how much
you care about later years compared with early ones. A gamble also reflects how you
feel about risk. Neither is a thermometer, and both take an interviewer and
patience.

We cannot put every patient in a trial through this. So the job is split in two.
Patients only **describe** their health. How much each description is worth has
been asked before, of other people.

## Five questions, 3,125 answers

One of the most used descriptions is the **EQ-5D-5L**. It asks about today, under five
headings: mobility, self-care (washing and dressing), usual activities, pain or
discomfort, and anxiety or depression. Each has five levels, from 1, no problems,
to 5, extreme problems or unable. An answer is five digits. The best is 11111, the
worst 55555, and there are \(5^5 =\) 3,125 in all.

In our simulated trial, patients answered at the start, at six months and at twelve.
We read the file.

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

To turn digits into a utility we need a **value set**: a number for every one of
the states. Purba and colleagues made one for Indonesia.[^2] They interviewed
1,054 members of the public aged 17 or over, chosen to resemble the country. People did time
trade-offs on some of the states, and said which of two states was better on
others. A statistical model joined both kinds of answer and filled in the rest.

The result is short enough to print. Each row is a level, each column a question,
and each entry is what that answer takes off full health.

<figure id="fig-values">
<img src="figures/fig-values-1.svg" alt="Five small bar charts, one for each question, with levels 1 to 5. All bars rise with the level. Mobility rises furthest, to about 0.6 at level 5. Activities reaches nearly 0.4, self-care and anxiety about 0.3, and pain about 0.25." loading="lazy">
<figcaption>Figure 2: What each level of each of the five questions takes off full health, Indonesian value set.</figcaption>
</figure>

Mobility weighs most. Being unable to walk takes off
0.613, extreme pain only
0.246. The steps are uneven too. In
<a href="#fig-values" class="quarto-xref">Figure 2</a>, going from moderate to severe trouble with walking costs far more than
going from slight to moderate.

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
  facet_wrap(~headings, ncol = 5) +
  labs(x = "Level (1 no problem, 5 extreme)",
       y = "Taken off full health")
```

{{% /lectures/code %}}

## Score one answer by hand

Take the answer 21232: slight problems in walking, none in washing, slight ones in
usual activities, moderate pain and slight anxiety. Start at 1 and take off the five
entries from the table.

This state is worth 0.617. The chapters of this course that need a
utility let one function do the looking up.

{{% lectures/code %}}

``` r
took <- c(0.119, 0, 0.090, 0.095, 0.079) # 2, 1, 2, 3, 2
1 - sum(took)
```

    [1] 0.617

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

It is tempting to skip the value set. Add the five digits, and 5 is best, 25 is
worst. Here are three answers with the same sum.

The sum calls them equal. The first person cannot walk and has no other problem,
the second has no trouble except extreme anxiety or depression, and the third has a
little of nearly everything. The Indonesian values put them far apart, from
0.387 to 0.695. A sum treats every question and
every step as equal, and it has no place for dead.

Now score every possible answer.

The worst state, 55555, is worth -0.865, and 1108 states, or
35%, lie below zero. Read that with care. It is a
judgement by the people asked, about states that they imagined: rather no more life
than ten years like that. It is not a verdict on any patient, and nobody was asked
whether their own life was worth living.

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

Now we can join the two halves. A **quality-adjusted life year**, or **QALY**, is
one year lived in full health. Utility times years gives QALYs. Two years at a
utility of 0.5 make one QALY, and so does one year in full health. When health
changes over time, QALYs are the **area** under the curve of utility.

We turn every answer in the trial into a utility. Death counts as 0 from then on.

We have three snapshots of a year, so we must say what happened in between. Here is
the first patient in the file, drawn in two ways: with straight lines between the
answers, or with each answer held until the next one.

<figure id="fig-patient">
<img src="figures/fig-patient-1.svg" alt="Two panels with the same three dots, at months 0, 6 and 12, at about 0.63, 0.56 and 0.92. Left, straight lines join the dots. Right, each value is held flat until the next, so the last dot sits far above the shaded area." loading="lazy">
<figcaption>Figure 3: Utility of the first patient over one year, and the area under it, under two assumptions about the months between the answers. Simulated data.</figcaption>
</figure>

The same answers give 0.668 or 0.594 QALYs. Keep the
gap of 0.074 in mind for what comes below. Nobody asked at
month 3, so neither is the truth. Straight lines are the usual convention. Each half
year then counts the average of its two ends, and the year comes to

$$\text{QALYs} = \frac{u_0 + 2\,u_6 + u_{12}}{4}$$

The next lines apply this to everybody. They also add up what each patient used, at
prices in US\$ of 2022 which we **invented** for sessions, visits and nights in
hospital. We need that at the end.

Patient 10 of the simulated trial started in full health and died at month
3.5. The code puts 0 at month 6 and draws a straight line down
to it, which gives 0.25 QALYs. Holding full health until the death
itself would give 0.29. That is a convention
again. What matters is that the dead are counted, with zero, and not dropped.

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

A QALY needs all three utilities, and people skip questionnaires.

In the programme group 33 patients
have no QALY, and in usual care
32. Here we use only the 237 with complete
answers. That is safe only if those who stayed silent are like those who answered,
which is doubtful. [The Trial with a Price Tag](/lectures/health-econ/trial/) deals
with it.

<figure id="fig-all">
<img src="figures/fig-all-1.svg" alt="Two panels, usual care and programme. In each, a dense web of thin lines, many of them at 1, a few falling to 0. The thick mean line lies near 0.8. It drifts down slightly in usual care and rises slightly, then levels off, in the programme." loading="lazy">
<figcaption>Figure 4: Utility of every patient with complete answers, by arm, and the mean of each arm (thick line). Simulated data.</figcaption>
</figure>

People differ far more than the arms do. We compare the mean QALYs, with a 95%
confidence interval.

The programme group had 0.037 QALYs more. The
interval runs from -0.012 to
0.087, so these data fit a small loss as well as a
sizeable gain.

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
  facet_wrap(~arm) +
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

Look at where each arm began, and where it went.

The programme group started at 0.800 and usual care at
0.816. Chance does that, even with random allocation.
But the start is part of the QALY, and people who start higher tend to stay higher.
The correlation between the starting utility and the year's QALYs is
0.74. So usual care had a head start that has
nothing to do with the programme.

The cure is to compare patients who started alike. A regression does that. It
explains each patient's QALYs by the arm and by the starting utility:

$$\text{QALYs} = \beta_0 + \beta_1 \times \text{programme} + \beta_2 \times u_0 + \text{error}$$

Here \(u_0\) is the utility at the start, and \(\beta_1\) is the gain we want. Manca
and colleagues showed why this should be done whether or not the difference at the
start is "significant".[^3]

<figure id="fig-adjust">
<img src="figures/fig-adjust-1.svg" alt="Scatter plot of starting utility against QALYs, circles for usual care and triangles for the programme. Both rise together. Two parallel fitted lines run through the cloud, the one for the programme slightly higher. A few points lie far below both." loading="lazy">
<figcaption>Figure 5: QALYs in the year against utility at the start, with the fitted lines. The vertical gap between the lines is the adjusted gain. Simulated data.</figcaption>
</figure>

The adjusted gain is **0.050 QALYs**, with a 95%
confidence interval from 0.017 to
0.083. You can rebuild it by hand. Usual care
began 0.016 higher in utility. A whole unit of utility at the start goes
with 0.79 more QALYs, so that head start flatters usual care. Hand it back:
<span class="lc-nowrap">\(0.037 + 0.79 \times 0.016 = 0.050\).</span>
The interval is also narrower, because the start explains much of why patients
differ.

The regression assumes one slope for both arms. We check by letting each arm have
its own, with the start measured from its average.

The slopes do differ, 0.91 in usual care and
0.69 in the programme. The gain at the
average start, the second number, is still 0.050.
The interval also assumes that patients scatter about the lines evenly and in
roughly a bell shape. They do not: <a href="#fig-adjust" class="quarto-xref">Figure 5</a> has a long tail downwards, much of
it from deaths. Treat the ends of the interval as approximate.

What is 0.050 of a QALY? As much as
18 more days in full health in the year, averaged
over patients. It is not 18 days for each of them.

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
ggplot(known, aes(u_0, qaly, colour = arm, shape = arm)) +
  geom_point(size = 2, alpha = 0.6) +
  geom_line(aes(y = fitted(adjusted), linetype = arm),
            linewidth = 1) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  labs(x = "Utility at the start", y = "QALYs in the year",
       colour = NULL, shape = NULL, linetype = NULL)
```

``` r
apart <- lm(qaly ~ arm * I(u_0 - mean(u_0)), known)
round(unname(coef(apart)), 3)
```

    [1]  0.780  0.050  0.908 -0.215

{{% /lectures/code %}}

## The same idea, upside down

The World Health Organization counts in another unit: the **disability-adjusted
life year**, or **DALY**.[^4] A QALY is a year of health gained or lived. A DALY
is a year of healthy life **lost**, so a good programme averts DALYs. It adds two
parts:

$$\text{DALYs} = \text{years of life lost} + \text{years lived with disability}$$

The first part compares the age at death with a standard table of how much longer
one could hope to live at that age under the best conditions foreseen, the same
table for every country. The second multiplies the years of
illness by a **disability weight**, which runs the other way from a utility: 0 is
full health and 1 is dead. The weights come from surveys that show two imaginary
people and ask who is healthier.[^5]

Take an invented man. He has moderate angina, chest pain on walking uphill, from
age 55, and dies at 65. The organisation's weight for that angina is 0.080, and its
table says that a death between 65 and 69 loses 26.21 years.

<figure id="fig-daly">
<img src="figures/fig-daly-1.svg" alt="Health plotted against age from 55 to about 91. From 55 to 65 a grey block reaches almost to 1, with a thin orange strip on top. From 65 onwards a tall teal block fills the whole height: the years of life lost, far larger than the strip." loading="lazy">
<figcaption>Figure 6: The DALYs of an invented man: a thin slice for ten years with angina, and a large block for the years lost by dying at 65.</figcaption>
</figure>

He counts for 27.01 DALYs, nearly all of them from dying. Two
cautions. A disability weight is not one minus an EQ-5D utility, since other people
were asked another question, so do not swap the units. And the first DALY of the
1990s gave less weight to the young and the old and counted later years for less.
The organisation has since dropped both.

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

## What the number leaves out

A QALY is a QALY, whoever gets it. That is its strength, and the complaint against
it.

- **Severity.** Lifting somebody from 0.3 to 0.5 for a year, and somebody from 0.7
  to 0.9, both give 0.2 QALYs. Many people would want the first helped first.
- **Disability.** Ten more years for a person whose utility stays at 0.6 count as
  6 QALYs, for a person at 0.9 as 9. The arithmetic rates
  saving the first life lower.
- **Age.** Saving the young usually gains more years, so the sum favours them.
  Whether it should is argued both ways.
- **Whose values.** The public imagines states that patients live in. Of the
  Indonesians asked, only 1.9% had any trouble washing or dressing themselves.
  Values differ between countries too: pain weighs least in the Indonesian set,
  and Purba and colleagues note that it was among the two heaviest in the sets
  then published for England and the Netherlands.
- **Everything not asked.** Sight and hearing are not among the five questions.
  Nor is a family's money, or the people a patient looks after.

An expert group, among them Erik Nord and Norman Daniels, who have written on the
challenges to the QALY, turned such concerns into a checklist to be read beside the
cost per QALY.[^6] It asks about severity, about people who cannot be restored to
full health, about health already lost, about fairness between groups such as rich
and poor, and about money, work and care for others. It does not propose age as a
reason of its own. It reports that studies of what the public prefers find a
special wish to help the severely ill. It offers no formula, and it reminds its
readers that extra weight for one group is health taken from another.

The case for the QALY starts from the same fact. The director will choose between
the eye ward and the heart ward with or without a common unit. Without one, the
weights are still there, only hidden. With one, they are on the table, where you
can dispute them and change them. Two papers printed side by side in 2009 are
called "QALYs: the basics"[^7] and "QALYs: some challenges".[^8]

## What we can say

In a simulated trial, among patients with complete answers, the programme group had
0.050 more QALYs in the first year
(0.017 to
0.083), after allowing for where they started and
using Indonesian values.

We cannot say that exercise works, because nobody exercised. We cannot say what
happened to those who did not answer, what happens after the year, or whether the
five questions caught what patients care about.

"So, 18 days," says the director. "And what do I
pay for them?" The mean cost of each arm, among patients with known costs, is one line
away.

The programme costs about US\$ 250 more per patient in
the first year (US\$ of 2022, at our invented prices). So one side of the director's
napkin now reads about US\$ 250, and the other
0.050 QALYs. Is that a good exchange? That is the
question of [Is It Worth It?](/lectures/health-econ/comparison/).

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
