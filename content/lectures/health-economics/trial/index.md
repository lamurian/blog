---
title: The Trial with a Price Tag
description: >-
  One ratio from one trial, and the director asks how sure we are. Costs are
  lopsided, answers are missing, and money and health move together. We rerun a
  simulated trial in the computer and fill its gaps many times over.
date: 2024-08-31T00:00:00.000Z
weight: 90
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/trial/
  - /lectures/health-econ/trial/slide/
params:
  kind: lecture
---


The director, who decides what our heart clinic pays for, has kept the napkin
from lunch. Under the doctor's two numbers there is now a third, and the director
reads it out. "About US\$ 5,050 for one more year in full health.
One trial, 302 people. How sure are you?"

"It is a randomised trial," says the doctor. "We subtracted two averages and
divided."

"Then tell me what happens if you run it again," says the director.

You look after the clinic's numbers, and the one trial is all you have. Its
patients come from our folder of 303 rows and 302 patients, heart
patients examined at the Cleveland Clinic in the 1980s, which
[the first chapter](/lectures/health-economics/scarcity/) introduces.[^1]
Running it again is out of reach. We can look much harder at the costs and
health of the patients it has, which is called a **within-trial analysis**.

{{% lectures/code %}}

``` r
trial <- read.csv("../../data/trial.csv", na.strings = "",
  colClasses = c(eq_0 = "character", eq_6 = "character",
                 eq_12 = "character")) # simulated
values <- read.csv("../../data/eq5d.csv")
utility <- function(answers) {
  loss <- sapply(1:5, function(d) {
    level <- as.integer(substr(answers, d, d))
    values$loss[5 * (d - 1) + level]
  })
  1 - rowSums(loss)
}
trial$u_0 <- utility(trial$eq_0)
trial$u_6 <- utility(trial$eq_6)
trial$u_12 <- utility(trial$eq_12)
# from death on, the utility is 0
trial$u_6[trial$died == 1 & trial$death_month < 6] <- 0
trial$u_12[trial$died == 1 & trial$death_month < 12] <- 0
trial$qaly <- with(trial, (u_0 + 2 * u_6 + u_12) / 4)
trial$cost <- with(trial, 4 * sessions + 15 * visits + 60 * nights)
```

{{% /lectures/code %}}

## A tidy file with three problems

In the simulated trial, half the patients are in the exercise programme and half
in usual care, its two **arms**. Nothing here says whether exercise works,
because nobody exercised.

Patients answered questions about their health at the start, at six months and
at twelve. The answers become a **utility**, a score on which 1 is full health
and 0 is as good as dead, as in
[How Much Is a Better Year?](/lectures/health-economics/outcomes/) Adding these
scores over a year gives quality-adjusted life years, or **QALYs**, and one QALY
is one year lived in full health. What patients used becomes a cost, at invented
prices of US\$ 4 an exercise session, 15 a clinic visit and 60 a night in
hospital. We count only what falls on whoever pays for the care, in US dollars of
2022, and leave out lost working days.

<figure id="fig-costs">
<img src="figures/fig-costs-1.svg" alt="Two histograms of first-year cost, one above the other. In usual care most patients cost under US$ 100, with a long thin tail of single patients beyond 3,000. In the programme arm the bulk lies between 200 and 500, with a similar tail. In both arms the average lies well to the right of the middle patient." loading="lazy">
<figcaption>Figure 1: Most patients are cheap and a few are very expensive. Solid line: the average. Dashed line: the middle patient. Simulated trial, illustrative unit costs, US$ of 2022.</figcaption>
</figure>

<a href="#fig-costs" class="quarto-xref">Figure 1</a> shows the first problem. Costs are **skewed**, or lopsided, with a
long tail of patients who spent many nights in hospital. The middle patient cost
US\$ 232, the most expensive one
US\$ 3,232.

The second problem is empty cells. Cost is unknown for
23 patients
(15%) in the programme and
27
(18%) in usual care, and QALYs
for 33 and
32. The third problem does not
show yet. Each patient's cost and health belong together.

{{% lectures/code %}}

``` r
trial$arm <- factor(trial$arm, levels = c("usual", "programme"))
c(median = median(trial$cost, na.rm = TRUE),
  mean = mean(trial$cost, na.rm = TRUE),
  max = max(trial$cost, na.rm = TRUE))
```

       median      mean       max 
     232.0000  305.4722 3232.0000 

``` r
sapply(split(trial[c("cost", "qaly")], trial$arm),
       function(d) colSums(is.na(d)))
```

         usual programme
    cost    27        23
    qaly    32        33

``` r
library(ggplot2)
known <- trial[!is.na(trial$cost), ]
arms <- levels(known$arm)
centre <- data.frame(arm = factor(arms, arms),
  mean = tapply(known$cost, known$arm, mean),
  median = tapply(known$cost, known$arm, median))
words <- centre[2, ]
ggplot(known, aes(cost, fill = arm)) +
  geom_histogram(binwidth = 100, boundary = 0, colour = NA) +
  geom_rug(alpha = 0.4) +
  geom_vline(data = centre, aes(xintercept = mean)) +
  geom_vline(data = centre, aes(xintercept = median),
             linetype = "dashed") +
  geom_text(data = words, aes(x = mean, y = Inf), hjust = -0.1,
            vjust = 1.4, label = "average") +
  geom_text(data = words, aes(x = median, y = Inf), hjust = 1.1,
            vjust = 1.4, label = "middle") +
  facet_wrap(~arm, ncol = 1, labeller = as_labeller(
    c(usual = "Usual care", programme = "Exercise programme"))) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981")) +
  scale_x_continuous(labels = function(x) format(x, big.mark = ",",
                                                 trim = TRUE)) +
  labs(x = "Cost in the first year (US$)", y = "Patients") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## The budget is paid in means

One number has to stand for a lopsided cost. A statistics course might offer the
**median**, the cost of the patient in the middle. The director, though, pays
every bill, the large ones too.

{{% lectures/table %}}
<div class="table-scroll">

| Cost per patient, US\$      | Usual care | Programme |
|:----------------------------|-----------:|----------:|
| Mean (the average)          |        177 |       430 |
| Median (the middle patient) |         45 |       338 |

</div>
<!--slot-->
The middle patient costs less than the average one.
{{% /lectures/table %}}

Treat 1,000 patients in the programme. The bill is the **mean** cost, the
average, times 1,000. Use the median instead and you fall short by about
US\$ 92,000. In 2000
Thompson and Barber wrote that a decision about money needs the
mean.[^2]

So we keep the mean, tail and all. The programme cost US\$ 253
more per patient than usual care. Plausible values for the true difference run
from US\$ 148 to 357 (a 95% **confidence interval**).
The range takes for granted that the *average* of each arm behaves like a bell
curve, and a later check without that assumption agrees. It also leaves out every
patient with an unknown cost, for now.

{{% lectures/deeper %}}
Logarithms, and what the interval assumes
<!--slot-->

A second cure for a long tail is to take logarithms, which pull the large values
in. The logarithm of a zero cost does not exist, so people add a dollar first,
average the logs and turn the result back.

{{% lectures/table %}}
<div class="table-scroll">

| Cost per patient, US\$ | Usual care | Programme |
|:-----------------------|-----------:|----------:|
| Mean                   |        177 |       430 |
| Median                 |         45 |       338 |
| From logarithms        |         31 |       355 |

</div>
<!--slot-->
Three summaries of the same costs. Simulated trial.
{{% /lectures/table %}}

The number from logs answers no budget question, and it changes if we add 10
dollars instead of 1. Tests on logged costs, and rank tests, do not compare mean
costs.

The extra cost comes from a linear model with one predictor, the arm, which gives
the difference of the two means. Its **standard error** is
US\$ 53: how much such a difference typically wobbles from one
sample to the next. The interval assumes that the *mean* of each arm behaves like
a bell curve, not that the patients do. With over a hundred in each arm that is
usually near enough. Thompson and Barber advise a check that assumes no shape,
the bootstrap further down. Note also that `lm()` silently drops every patient
whose cost is missing.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
by_arm <- function(f) tapply(known$cost, known$arm, f)
round(rbind(
  mean = by_arm(mean),
  median = by_arm(median),
  from_logs = by_arm(function(x) exp(mean(log(x + 1))) - 1)))
```

              usual programme
    mean        177       430
    median       45       338
    from_logs    31       355

``` r
cost_model <- lm(cost ~ arm, trial)
extra <- coef(summary(cost_model))["armprogramme", 1:2]
round(extra, 1)
```

      Estimate Std. Error 
         252.5       53.0 

``` r
ci <- confint(cost_model)["armprogramme", ]
round(ci)
```

     2.5 % 97.5 % 
       148    357 

{{% /lectures/code %}}

## They did not start level

A patient who *begins* in better health collects more QALYs, whatever the
programme does, and chance need not hand out equal starts. In a race where one
runner starts a step behind, judging by the finish alone blames the runner for the
start.

Taking everybody who answered at the start, the programme patients began behind,
by
0.017 of utility. So the plain
difference, 0.037 QALYs, is unfair to the programme.

{{% lectures/walkthrough id="1" %}}
How much health did the unequal start hide?
<!--slot-->

1.  Among the 237 patients with a full year of answers, subtract
    the average QALYs of usual care from those of the programme.

    0.8247 − 0.7875 =
    0.0373

2.  Among the same patients, see how far behind the programme group started.

    0.8162 − 0.8001 =
    0.0161

3.  In these data, each full point of utility at the start goes with
    0.789 of a QALY over the year. The head start is usual care's lead, and this gives its worth.

    0.789 × 0.0161 =
    0.0127

4.  Give it back to the programme.

    0.0373 + 0.0127 =
    0.0500

{{% lectures/result %}}

At an equal start the programme patients have 0.050 more QALYs
each, about 18 days of life in full health.

{{% /lectures/result %}}
{{% lectures/formula %}}

A regression compares patients who started at the same utility:

$$\text{QALY}_i = \beta_0 + \beta_1 P_i + \beta_2 u_i + \varepsilon_i$$

\(P_i\) is 1 in the programme and 0 in usual care, \(u_i\) is the utility at
the start, and \(\varepsilon_i\) is what is left over. \(\beta_1\) is the extra
QALYs at an equal start, 0.050, with a standard error of
0.017. \(\beta_2\) is 0.79, the figure of step
three.

Subtracting each patient's start from their QALYs is not the same thing. That
assumes each point of utility at the start carries over fully to the year, while
the regression estimates how much does.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
kept <- trial[!is.na(trial$qaly), ]
round(tapply(kept$qaly, kept$arm, mean), 4)
```

        usual programme 
       0.7875    0.8247 

``` r
round(tapply(kept$u_0, kept$arm, mean), 4)
```

        usual programme 
       0.8162    0.8001 

``` r
round(coef(adjusted)[["u_0"]], 3)
```

    [1] 0.789

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Manca, Hawkins and Sculpher showed that ignoring an unequal start gives wrong
QALY differences, whether or not the gap at the start is "statistically
significant".[^3]

{{% lectures/takeaway %}}

Allowing for the unequal start raises the programme's gain in the first year from
0.037 to 0.050 QALYs a patient, among those with
every answer.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
round(tapply(trial$u_0, trial$arm, mean), 3)
```

        usual programme 
        0.800     0.783 

``` r
raw <- lm(qaly ~ arm, trial)
adjusted <- lm(qaly ~ arm + u_0, trial)
round(c(unadjusted = coef(raw)[["armprogramme"]],
        adjusted = coef(adjusted)[["armprogramme"]]), 3)
```

    unadjusted   adjusted 
         0.037      0.050 

``` r
effect <- coef(summary(adjusted))["armprogramme", 1:2]
round(effect, 3)
```

      Estimate Std. Error 
         0.050      0.017 

{{% lectures/then %}}
How much health did the unequal start hide?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Keep the pairs together

The ratio itself is 252.50 divided by
0.050, about
US\$ 5,050 a QALY. One patient supplies both
the cost on top and the QALYs underneath, so they cannot be treated as separate
facts.

Patients who cost more tended to have somewhat fewer QALYs, since a bad year
brings both nights in hospital and poor health.

So to run the trial again, imagine each patient written on a card, with their
cost *and* their QALYs on it. Here are five from the programme.

{{% lectures/table %}}
<div class="table-scroll">

| Card | Cost, US\$ | QALYs |
|:-----|-----------:|------:|
| A    |        320 | 0.668 |
| B    |        208 | 0.572 |
| C    |        172 | 0.854 |
| D    |        305 | 0.560 |
| E    |        306 | 0.919 |

</div>
<!--slot-->
Five patients of the simulated trial as cards.
{{% /lectures/table %}}
{{% lectures/walkthrough id="2" %}}
How do you run a trial again without new patients?
<!--slot-->

1.  Put the five cards in a hat. Draw one, note it, and **put it back**. Draw
    five times. One card may come out twice and another not at all.

    A, D, A, B, E

2.  Average the cards you drew.

    cost US\$ 292,
    QALYs 0.677

3.  Compare with the five cards as they were.

    cost US\$ 262,
    QALYs 0.715

{{% lectures/result %}}

Same patients, another draw, another answer. How far the answers move shows the
luck in one trial.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

For the whole trial we draw from each arm as many cards as it holds, and write
down the differences in cost and in QALYs. Then we do it all again, 2,000
times. This is the [**bootstrap**](/lectures/statistics/bootstrap/).

<figure id="fig-cloud">
<img src="figures/fig-cloud-1.svg" alt="A cloud of dots centred near 0.05 extra QALYs and 250 extra dollars, almost wholly right of zero QALYs. The lines for 662 and 2,413 pass below nearly all of it, the line for 4,731 cuts through its middle, and the line for 14,192 passes above nearly all of it." loading="lazy">
<figcaption>Figure 2: Each dot is one redrawn trial, the cross is our own. Dashed: thresholds in US$ per QALY. Simulated trial, illustrative unit costs, US$ of 2022.</figcaption>
</figure>

<a href="#fig-cloud" class="quarto-xref">Figure 2</a> is the **cost-effectiveness plane**, with extra QALYs across and extra
cost up. A **threshold**, the most we would pay for a
QALY, is a straight line through the zero point. A dot below the line is worth it
at that price. The four lines come from
[Is It Worth It?](/lectures/health-economics/comparison/) They are 14%, 51%, one
and three times Indonesia's GDP per person, the country's yearly output shared
among its people. The two lower ones estimate what its health system gives up to pay for
something new.

Count the dots below each line, with the gaps still left out. At the two lowest
thresholds there are hardly any, or none. At US\$ 4,731 it is
44% of the dots, which is close to a coin toss. At
US\$ 14,192 it is 97%.

{{% lectures/deeper %}}
The ratio, two equations and the curve
<!--slot-->

**When the ratio falls off the edge.** The ratio itself behaves like a price per kilogram. For a full bag it is modest;
pay the same for a few grains and it is enormous. Here extra health is what is
in the bag, and when there may be almost none, the ratio goes wild. The middle
95% of our redrawn ratios runs from about
US\$ 2,200 to
15,600 a QALY, wide and
lopsided.

That range allows for the start.
Forget the start and 7% of the
draws show no health gain at all, and the range runs from about
−53,000 to
74,000, which is
nonsense. A negative ratio can even mean opposite things: costs more and does
less, or saves money and does more. When the cloud touches the line of zero extra
health, do not put an interval around the ratio.

**Net benefit** turns the extra health into money at the threshold
\(\lambda\) and takes off the extra cost:

$$\text{NB} = \lambda \, \Delta E - \Delta C$$

Here \(\Delta E\) is the extra QALYs and \(\Delta C\) the extra cost. Above zero,
the programme is worth it at that price. At US\$ 4,731 the
estimate gives 4,731 × 0.050 −
252.50, a little below zero. That is how far the
cross in <a href="#fig-cloud" class="quarto-xref">Figure 2</a> sits above the line, in dollars.

**Two differences, tied together.** Among the 237 patients with both
a cost and QALYs, the two correlate at
−0.23, on a scale
from −1 to 1 where 0 means no straight-line link. The extra costs of the redraws spread by
about US\$ 55 (their standard deviation), much as the
linear model said (US\$ 53), so the skew had not spoilt its
interval. Across the redraws, the two differences correlate at
−0.14.
Had we redrawn costs and QALYs separately, we would have forced that to about
zero. Here the link is weak. In another trial it can matter a lot.

We fitted two separate equations, and the shared draws kept them tied.
**Seemingly unrelated regression** instead fits both at once. With the same
predictors in both it gives the same answers as fitting them apart. Ours differ
only by the utility at the start. A tutorial by Ben and others combines it with
the bootstrap.[^4]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
both <- trial[complete.cases(trial[c("cost", "qaly")]), ]
nrow(both)
```

    [1] 237

``` r
round(cor(both$cost, both$qaly), 2)
```

    [1] -0.23

``` r
five <- both[both$arm == "programme", c("cost", "qaly")][1:5, ]
rownames(five) <- c("A", "B", "C", "D", "E")
set.seed(1)
drawn <- sample(5, replace = TRUE)
rownames(five)[drawn]
```

    [1] "A" "D" "A" "B" "E"

``` r
colMeans(five)
```

         cost      qaly 
    262.20000   0.71465 

``` r
colMeans(five[drawn, ])
```

        cost     qaly 
    291.8000   0.6775 

``` r
redraw <- function(d) {
  rows <- split(seq_len(nrow(d)), d$arm)
  d[unlist(lapply(rows, sample, replace = TRUE)), ]
}
differences <- function(d) {
  c(cost = coef(lm(cost ~ arm, d))[[2]],
    qaly = coef(lm(qaly ~ arm + u_0, d))[[2]],
    raw = coef(lm(qaly ~ arm, d))[[2]])
}
set.seed(90)
boot <- t(replicate(2000, differences(redraw(trial))))
round(apply(boot, 2, sd), 3)
```

      cost   qaly    raw 
    55.177  0.016  0.025 

``` r
round(cor(boot[, "cost"], boot[, "qaly"]), 2)
```

    [1] -0.14

``` r
spending <- read.csv("../../data/spending.csv")
gdp <- spending$gdp_usd[spending$code == "IDN" &
                          spending$year == 2022]
threshold <- round(gdp * c(0.14, 0.51, 1, 3))
names(threshold) <- threshold
round(gdp)
```

    [1] 4731

``` r
unname(threshold)
```

    [1]   662  2413  4731 14192

``` r
middle <- function(x) round(quantile(x, c(0.025, 0.975)))
ratio_ci <- middle(boot[, "cost"] / boot[, "qaly"])
ratio_ci
```

     2.5% 97.5% 
     2206 15603 

``` r
mean(boot[, "raw"] <= 0)
```

    [1] 0.0675

``` r
middle(boot[, "cost"] / boot[, "raw"])
```

      2.5%  97.5% 
    -52837  74156 

``` r
chance <- function(draws, lambda) {
  sapply(lambda, function(l)
    mean(l * draws[, "qaly"] - draws[, "cost"] > 0))
}
round(chance(boot, threshold), 2)
```

      662  2413  4731 14192 
     0.00  0.04  0.44  0.97 

``` r
labels <- data.frame(value = threshold,
  qaly = pmin(0.105, 470 / threshold),
  text = format(threshold, big.mark = ",", trim = TRUE))
labels$cost <- labels$qaly * labels$value
ggplot(as.data.frame(boot), aes(qaly, cost)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_point(alpha = 0.15) +
  geom_abline(data = labels, aes(slope = value, intercept = 0),
              linetype = "dashed") +
  geom_label(data = labels, aes(label = text)) +
  annotate("point", x = effect[[1]], y = extra[[1]], shape = 4,
           size = 4, stroke = 2, colour = "#161c26") +
  coord_cartesian(xlim = c(-0.01, 0.12), ylim = c(0, 500)) +
  labs(x = "Extra QALYs", y = "Extra cost (US$)")
```

{{% /lectures/code %}}

## The patients with empty cells

Pages spoilt by a clerk's spilled coffee would lose patients like all the others.
Forms that stop arriving because a patient feels worst would not.

In both arms those with a gap had felt worse at the start. In the programme their
utility then was 0.721, against
0.800 for the others. So the gaps did not
fall like spilled coffee. Statisticians would say they are not **missing
completely at random**. The most we can hope for is that they are **missing at
random**, meaning that among patients who look alike in what we *did* record,
those with gaps are like those without. No test can show this, because the
evidence would be in the empty cells.[^5] In our simulated file we made it so.
With real patients, nobody knows.

The simplest repair is to delete everybody with a gap, a **complete case
analysis**. It keeps 237 of 302 patients. It throws away
real answers, and it speaks only for people who returned every form.

{{% lectures/code %}}

``` r
trial$gap <- is.na(trial$qaly) | is.na(trial$cost)
table(trial$arm, trial$gap)
```

               
                FALSE TRUE
      usual       119   32
      programme   118   33

``` r
round(tapply(trial$u_0, list(trial$arm, trial$gap), mean), 3)
```

              FALSE  TRUE
    usual     0.816 0.739
    programme 0.800 0.721

``` r
gaps <- glm(gap ~ arm + I(10 * u_0) + age + sex + disease,
            family = binomial, data = trial)
round(exp(cbind(odds_ratio = coef(gaps),
                confint.default(gaps)))[-1, ], 2)
```

                 odds_ratio 2.5 % 97.5 %
    armprogramme       1.01  0.58   1.78
    I(10 * u_0)        0.83  0.72   0.96
    age                0.97  0.94   1.01
    sex                0.47  0.25   0.88
    disease            1.68  0.89   3.19

``` r
round(differences(both), 3)
```

       cost    qaly     raw 
    245.974   0.050   0.037 

{{% /lectures/code %}}

## Fill the gaps many times

Writing the average into each empty cell is no better, since it pretends we know
what we do not. Instead, for a patient with a missing answer, we find a few
patients much like them who did answer, and borrow one of their answers at
random. Doing this for every gap gives one complete file. We do it 25 times over.

<figure id="fig-guesses">
<img src="figures/fig-guesses-1.svg" alt="Six rows, three patients of usual care and three of the programme. In each row the 25 filled-in utilities spread out, in most rows from about 0.5 or 0.8 up to 1, so no single value is certain." loading="lazy">
<figcaption>Figure 3: Six patients with no answers at twelve months. Dots: 25 values filled in. Cross: utility at the start. Simulated trial.</figcaption>
</figure>

This is [**multiple imputation**](/lectures/statistics/missing/). For each gap we get a spread of answers that
could have been, as <a href="#fig-guesses" class="quarto-xref">Figure 3</a> shows for six patients. Each
arm is filled from its own patients. The dead keep a utility of 0, and never lend
a value to the living.

We analyse each file, average the 25 answers, and widen the interval by how much
the files disagree (**Rubin's rules**). The programme now costs
US\$ 250 more (95% confidence interval
152 to 348) and gives 0.048 more QALYs
(0.020 to 0.076). Everybody is counted in the arm
they were assigned to, as experts on trials advise.[^6]

Filling a gap many times keeps our doubt about its value. It cannot say why the
cell was empty, and its sums are right only *if* missing at random holds.

{{% lectures/deeper %}}
The empty cells: odds, borrowing and Rubin's rules
<!--slot-->

**Who has a gap.** A **logistic regression** for the chance of having a gap
works with odds, the chance of a gap divided by the chance of none. An odds
ratio below 1 means lower odds as the value goes up.

<div class="table-scroll">

|                           | Odds ratio | 95% interval |
|:--------------------------|-----------:|-------------:|
| Programme arm             |       1.01 | 0.58 to 1.78 |
| Each extra 0.1 of utility |       0.83 | 0.72 to 0.96 |
| Each year of age          |       0.97 | 0.94 to 1.01 |
| Man                       |       0.47 | 0.25 to 0.88 |
| Heart disease             |       1.68 | 0.89 to 3.19 |

</div>

Each extra 0.1 of starting utility goes with odds of a gap multiplied by
0.83. Men also have fewer
gaps. We wrote the file without any such rule, so that is chance: a useful
reminder. In the simulated file, answers went missing according to the arm, the
starting utility and chance.

**How a value is borrowed.** Sessions are known for everybody, so of the costs
only visits and nights need filling. For a patient lacking a value, a regression on what
we know about people in their arm predicts it. We find the five patients with
the closest predictions and borrow the observed value of one of them. This is
**predictive mean matching**, and it cannot invent a utility above 1 or a
negative bill. To allow for doubt about the regression itself, each one is
fitted to patients redrawn with replacement. The three gappy columns (utility at
six months, at twelve, and the cost of visits and nights) are filled in turn,
ten times over, each helping to predict the others.

**How many files.** A rule of thumb that Faria and others quote asks for at
least as many files as the percentage of patients with gaps, here
22.

**Rubin's rules.** The estimate is the average of the \(M = 25\) estimates. Its
variance adds the average of the squared standard errors inside the files,
<span class="lc-nowrap">\(\bar{W}\),</span> and the variance of the estimates between files, <span class="lc-nowrap">\(B\):</span>

$$T = \bar{W} + \left(1 + \frac{1}{M}\right) B$$

The square root of \(T\) is the standard error, US\$
50 for cost and 0.014 for QALYs. The factor with
\(M\) pays for using a finite number of files.

For the dots and the probabilities, we bootstrap each file 200 times and pool
the 5,000 draws.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
trial$other <- with(trial, 15 * visits + 60 * nights)
holes <- c("u_6", "u_12", "other")
borrow <- function(d, v, gap, donors) {
  again <- sample(donors, replace = TRUE) # the model's own doubt
  model <- reformulate(c("u_0", "age", "sex", "disease",
                         setdiff(holes, v)), v)
  guess <- predict(lm(model, d[again, ]), d)
  for (i in which(gap)) {
    near <- order(abs(guess[donors] - guess[i]))[1:5]
    d[i, v] <- d[donors[sample(near, 1)], v]
  }
  d
}
impute <- function(d) {
  gap <- is.na(d[holes])
  d$unseen_6 <- gap[, "u_6"]
  d$unseen_12 <- gap[, "u_12"]
  alive <- function(month) !(d$died == 1 & d$death_month < month)
  may_lend <- list(u_6 = alive(6), u_12 = alive(12),
                   other = alive(12))
  donors <- sapply(holes, simplify = FALSE, function(v)
    which(!gap[, v] & may_lend[[v]]))
  for (v in holes) # a first, rough filling
    d[gap[, v], v] <-
      sample(d[donors[[v]], v], sum(gap[, v]), replace = TRUE)
  for (turn in 1:10)
    for (v in holes) d <- borrow(d, v, gap[, v], donors[[v]])
  d$qaly <- with(d, (u_0 + 2 * u_6 + u_12) / 4)
  d$cost <- 4 * d$sessions + d$other
  d
}
set.seed(91)
filled <- replicate(25, simplify = FALSE,
  do.call(rbind, lapply(split(trial, trial$arm), impute)))
```

``` r
ids <- unlist(lapply(levels(trial$arm), function(a)
  head(trial$patient[trial$arm == a & is.na(trial$u_12)], 3)))
who <- paste(rep(c("Usual", "Programme"), each = 3), 1:3)
who <- factor(who, rev(who))
guesses <- do.call(rbind, lapply(filled, function(d)
  data.frame(who, value = d$u_12[match(ids, d$patient)])))
begin <- data.frame(who, value = trial$u_0[match(ids, trial$patient)])
set.seed(1) # scatter the dots the same way every time
ggplot(guesses, aes(value, who)) +
  geom_jitter(height = 0.2, width = 0, alpha = 0.45, size = 2,
              colour = "#0f7981") +
  geom_point(data = begin, shape = 4, size = 3.5, stroke = 1.5,
             colour = "#161c26") +
  labs(x = "Utility at 12 months, filled in", y = NULL)
```

``` r
rubin <- function(formula, files = filled) {
  fits <- sapply(files, function(d)
    coef(summary(lm(formula, d)))["armprogramme", 1:2])
  estimate <- mean(fits[1, ])
  se <- sqrt(mean(fits[2, ]^2) + (1 + 1 / 25) * var(fits[1, ]))
  c(estimate = estimate, se = se,
    low = estimate - 1.96 * se, high = estimate + 1.96 * se)
}
pooled <- rbind(cost = rubin(cost ~ arm),
                qaly = rubin(qaly ~ arm + u_0))
round(pooled, 3)
```

         estimate     se     low    high
    cost  250.172 50.025 152.122 348.222
    qaly    0.048  0.014   0.020   0.076

``` r
set.seed(92)
boot_mi <- do.call(rbind, lapply(filled, function(d)
  t(replicate(200, differences(redraw(d))))))
round(chance(boot_mi, threshold), 2)
```

      662  2413  4731 14192 
     0.00  0.02  0.39  0.98 

``` r
arm_mean <- function(v) {
  rowMeans(sapply(filled, function(d)
    tapply(d[[v]], d$arm, mean)))
}
mc <- arm_mean("cost")
mq <- arm_mean("qaly")
p_mi <- chance(boot_mi, threshold)
dc <- pooled["cost", ]
dq <- pooled["qaly", ]
icer <- dc[["estimate"]] / dq[["estimate"]]
cc <- differences(both)
usd <- function(x) format(round(x), big.mark = ",")
f3 <- function(x) sprintf("%.3f", x)
```

{{% /lectures/code %}}

## What if the missing were worse off?

A new bridge is loaded more heavily than anyone expects it to carry. In the same
spirit, suppose the patients with missing answers in the programme were worse off than
those who look like them. We take some utility off their filled-in values and
analyse again. This is a **sensitivity analysis**.

<figure id="fig-shift">
<img src="figures/fig-shift-1.svg" alt="A gently falling line with a shaded band. It starts just below the dashed line for the gain needed at 4,731 dollars a QALY, stays above the dashed line for the gain needed at 14,192 dollars, and its band reaches zero when 0.2 is taken off." loading="lazy">
<figcaption>Figure 4: The worse we make the filled-in values, the smaller the gain. Shading: 95% confidence interval. Dashed: the gain needed at two thresholds. Simulated trial, illustrative unit costs.</figcaption>
</figure>

In <a href="#fig-shift" class="quarto-xref">Figure 4</a> each step to the right makes the programme look poorer. Taking 0.05
off lifts the ratio to about
US\$ 5,900 a QALY. Even
with 0.2 taken off, the estimate is still enough at
US\$ 14,192, though its interval then reaches zero. At
US\$ 4,731 the question was never settled.

{{% lectures/code %}}

``` r
worse <- function(delta) {
  files <- lapply(filled, function(d) {
    unseen <- (2 * d$unseen_6 + d$unseen_12) / 4
    d$qaly <- d$qaly - delta * unseen * (d$arm == "programme")
    d
  })
  rubin(qaly ~ arm + u_0, files)
}
delta <- c(0, 0.02, 0.05, 0.1, 0.2)
shifted <- data.frame(delta, t(sapply(delta, worse)))
shifted$ratio <- round(pooled["cost", "estimate"] /
                         shifted$estimate)
round(shifted[c("delta", "estimate", "low", "ratio")], 3)
```

      delta estimate    low ratio
    1  0.00    0.048  0.020  5227
    2  0.02    0.046  0.018  5470
    3  0.05    0.043  0.015  5881
    4  0.10    0.037  0.009  6723
    5  0.20    0.027 -0.002  9421

``` r
steps <- seq(0, 0.2, 0.01)
line <- data.frame(delta = steps, t(sapply(steps, worse)))
need <- data.frame(
  qaly = pooled["cost", "estimate"] / threshold[3:4],
  text = paste("needed at US$",
               format(threshold[3:4], big.mark = ",",
                      trim = TRUE)))
ggplot(line, aes(delta, estimate)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.2) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_hline(yintercept = 0) +
  geom_hline(data = need, aes(yintercept = qaly),
             linetype = "dashed") +
  geom_text(data = need, aes(x = 0.2, y = qaly, label = text),
            hjust = 1, vjust = -0.5) +
  labs(x = "Utility taken off filled-in values", y = "Extra QALYs")
```

{{% /lectures/code %}}

## What one year can tell

{{% lectures/keynumber %}}
39%
<!--slot-->

of the redrawn trials, after filling the gaps, find the programme worth it at
US\$ 4,731 a QALY, one GDP a head.

{{% /lectures/keynumber %}}

So at that price we cannot tell. At the two lower thresholds it is very unlikely
to be worth it, and at three times GDP very likely.

{{% lectures/table %}}
<div class="table-scroll">

| Threshold, US\$ per QALY | Redraws worth it |
|:-------------------------|-----------------:|
| 662 (14% of GDP)         |               0% |
| 2,413 (51% of GDP)       |               2% |
| 4,731 (1 x GDP)          |              39% |
| 14,192 (3 x GDP)         |              98% |

</div>
<!--slot-->
After filling the gaps. Simulated trial.
{{% /lectures/table %}}

In this simulated trial, over one year, the programme cost about
US\$ 250 more per patient and gave about
0.048 more QALYs. Leaving gaps out or filling them keeps the
ratio between about US\$ 4,900 and
5,200 here. In another trial the choice could matter more.

{{% lectures/deeper %}}
For a paper: the curve and the tables
<!--slot-->

Drawn for every threshold at once, the share of redraws above zero is the
**cost-effectiveness acceptability curve**.[^7] It is often read as the
probability that the programme is cost-effective. Strictly, it is the share of
redrawn trials in which the net benefit came out positive. It cannot say which
threshold is right.
[How Wrong Could We Be?](/lectures/health-economics/uncertainty/) takes it further.

<figure id="fig-ceac">
<img src="figures/fig-ceac-1.svg" alt="A curve of the share of redrawn trials that find the programme worth it, against the threshold. It stays at zero up to about 2,000 dollars a QALY, rises steeply, passes 44 per cent at 4,731, and levels off close to 100 per cent by 15,000." loading="lazy">
<figcaption>Figure 5: The higher the price we accept for a QALY, the more redrawn trials find the programme worth it. Dashed lines: the four thresholds. Each outcome is taken where known. Simulated trial, illustrative unit costs, US$ of 2022.</figcaption>
</figure>

Guidance from the ISPOR task force on trials asks for analysis by **intention to
treat**, with everybody counted in the arm they were randomised to, and for the
uncertainty to be shown. Multiple imputation keeps all 302, so it is
our main analysis.

Main analysis of the **simulated** trial, first year, 25 imputations. Costs are
sessions, unplanned visits and hospital nights at **illustrative** (invented)
unit costs, as seen by whoever pays for the care; paid work lost is not counted.
One year, so nothing is discounted. Differences are computed before rounding.

<div class="table-scroll">

| Per patient, first year       | Usual care | Programme |
|:------------------------------|-----------:|----------:|
| Patients randomised           |        151 |       151 |
| With a gap in cost or QALYs   |         32 |        33 |
| Mean cost, US dollars of 2022 |        182 |       433 |
| Mean QALYs                    |      0.780 |     0.815 |

</div>
<div class="table-scroll">

| Programme minus usual care | Difference |   95% interval |
|:---------------------------|-----------:|---------------:|
| Cost, US dollars           |        250 |     152 to 348 |
| QALYs, adjusted            |      0.048 | 0.020 to 0.076 |
| Cost per QALY              |      5,230 |                |

</div>

The probabilities above are the share of the
5,000 pooled bootstrap draws with a positive
net benefit.

{{% lectures/table %}}
<div class="table-scroll">

| Gaps handled             | Extra cost, US\$ | Extra QALYs | Ratio per QALY |
|:-------------------------|-----------------:|------------:|---------------:|
| Each outcome where known |              253 |       0.050 |          5,050 |
| Complete cases only      |              246 |       0.050 |          4,920 |
| Multiple imputation      |              250 |       0.048 |          5,230 |
| Imputed, then 0.05 worse |              250 |       0.043 |          5,880 |

</div>
<!--slot-->
Four ways with the empty cells. Simulated trial, illustrative unit costs, US\$ of 2022.
{{% /lectures/table %}}

The first three rows agree closely. A trial with many gaps, or with gaps tied to
how patients fared, can change its answer with its method.

No real trial lets us check against the truth, but we made this one from a
process with a known average effect, about 0.051 QALYs and US\$ 245 a patient in
the first year. We even picked a draw that lands near it, so that the chapter is about
method. All our estimates are close, which proves none of the methods right.
One sample cannot.

{{% lectures/code %}}

``` r
lambda <- seq(0, 20000, 250)
curve <- data.frame(lambda, share = chance(boot, lambda))
marks <- data.frame(lambda = threshold,
                    share = chance(boot, threshold))
ggplot(curve, aes(lambda, share)) +
  geom_vline(xintercept = threshold, linetype = "dashed",
             colour = "grey50") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = marks, size = 3, colour = "#0f7981") +
  geom_text(data = marks, hjust = c(-0.2, -0.35, -0.2, -0.2),
            vjust = c(-0.8, -0.8, 1, 1.8),
            aes(label = paste0(round(100 * share), "%"))) +
  scale_x_continuous(breaks = seq(0, 20000, 5000),
    labels = function(x) format(x, big.mark = ",", trim = TRUE,
                                scientific = FALSE)) +
  scale_y_continuous(limits = c(0, 1.05),
                     labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Threshold (US$ per QALY)", y = "Redraws worth it")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The sessions in this trial never took place, so the answer is practice. With a
real trial we
also could not say why the gaps are there, and nothing past month 12 has been
counted. A good ratio would not tell the director whether the money is there.

The director gets a short answer. At one GDP a head, 39% of the redrawn
trials found the programme worth it, so at that price we cannot tell from one
year.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The trial in
    [trial.csv](/lectures/data/trial.csv) is simulated by us from these records.

[^2]: Thompson, S. G., & Barber, J. A. (2000). How should cost data in
    pragmatic randomised trials be analysed? *BMJ*, 320(7243), 1197--1200.
    <https://doi.org/10.1136/bmj.320.7243.1197>

[^3]: Manca, A., Hawkins, N., & Sculpher, M. J. (2005). Estimating mean QALYs
    in trial-based cost-effectiveness analysis: the importance of controlling for
    baseline utility. *Health Economics*, 14(5), 487--496.
    <https://doi.org/10.1002/hec.944>

[^4]: Ben, Â. J., van Dongen, J. M., El Alili, M., Esser, J. L., Broulíková,
    H. M., & Bosmans, J. E. (2023). Conducting trial-based economic evaluations
    using R: a tutorial. *PharmacoEconomics*, 41(11), 1403--1413.
    <https://doi.org/10.1007/s40273-023-01301-7>

[^5]: Faria, R., Gomes, M., Epstein, D., & White, I. R. (2014). A guide to
    handling missing data in cost-effectiveness analysis conducted within
    randomised controlled trials. *PharmacoEconomics*, 32(12), 1157--1170.
    <https://doi.org/10.1007/s40273-014-0193-3>

[^6]: Ramsey, S. D., Willke, R. J., Glick, H., Reed, S. D., Augustovski, F.,
    Jonsson, B., Briggs, A., & Sullivan, S. D. (2015). Cost-effectiveness analysis
    alongside clinical trials II: an ISPOR Good Research Practices Task Force
    report. *Value in Health*, 18(2), 161--172.
    <https://doi.org/10.1016/j.jval.2015.02.001>. Guidance by experts.

[^7]: Fenwick, E., Claxton, K., & Sculpher, M. (2001). Representing
    uncertainty: the role of cost-effectiveness acceptability curves. *Health
    Economics*, 10(8), 779--787. <https://doi.org/10.1002/hec.635>
