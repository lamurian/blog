---
title: Would You Fund It?
description: >-
  Two reports land on the desk, a published one about statins and our own about
  the exercise programme. We ask both the same ten questions, try to rebuild the
  published model, and write down a decision.
date: 2024-10-05T00:00:00.000Z
weight: 140
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/appraisal/
  - /lectures/health-econ/appraisal/slide/
params:
  kind: lecture
---


The director, who holds the budget, puts two reports on your desk. One is a paper from a journal, on a
higher against a lower dose of a statin, a drug that lowers cholesterol, after a
heart emergency in Indonesia. The other is ours, on the exercise programme, and
it rests on a **simulated** trial.

"The doctor wants me to sign the second," the director says. "The first says that
its treatment is good value. Which of these may I believe, and is either a reason
to spend money?"

The doctor has followed you in. "Ours comes with a probability. Surely that
settles it." It settles less than it seems. To **appraise** a study is to read it
as somebody who has to act on it, as we did in
[Would You Believe This Study?](/lectures/biostatistics/appraisal/)

## Two reports, one number

Both are **economic evaluations**: they compare what choices cost with what they
do for health. A **QALY** is one year lived in full health. Each report ends on a
**cost per QALY**, the extra money for each extra one.

<figure id="fig-headline">
<img src="figures/fig-headline-1.svg" alt="Two dots on a scale of US dollars per QALY. The published report sits at 2,144 and ours at 2,128. Both are inside a shaded band from 662 to 2,413, near its upper end, and well left of a dashed line at 4,731." loading="lazy">
<figcaption>Figure 1: Almost the same claim. Ours rests on a simulated trial.</figcaption>
</figure>

The paper's Rp 31,843,492 is about US\$ 2,144 by our
conversion, at the 2022 rate. Ours is US\$ 2,128.
The two are twins (<a href="#fig-headline" class="quarto-xref">Figure 1</a>).

Is that good value? It depends on the **threshold**, the most we are prepared to
pay for one QALY. Indonesia's guideline calls a cost up to one GDP per head (the
economy's output per person, US\$ 4,731 in 2022) very
cost-effective.[^1] A stricter estimate asks what health the system gives up
to pay for something new, and puts a QALY at US\$ 662 to
2,413 ([Is It Worth It?](/lectures/health-economics/comparison/)).
Both claims pass the guideline and would fail at the bottom of the
stricter range.

{{% lectures/code %}}

``` r
spending <- read.csv("../../data/spending.csv")
idn <- subset(spending, code == "IDN" & year == 2022)
ratio_printed <- 31843492 # rupiah per QALY, from the paper
c(US_2022 = ratio_printed / idn$rate,
  Int_PPP_2022 = ratio_printed / idn$ppp)
```

         US_2022 Int_PPP_2022 
        2144.357     6473.965 

``` r
source("../../data/model.R", chdir = TRUE) # simulated trial
d <- compare()
d
```

           cost        qaly 
    601.9953571   0.2828405 

``` r
d[["cost"]] / d[["qaly"]]
```

    [1] 2128.392

``` r
table(inputs$source)
```

    assumed  tariff   trial 
          6       1       5 

``` r
library(ggplot2)
claims <- data.frame(
  report = factor(c("Published", "Ours"), c("Ours", "Published")),
  ratio = c(ratio_printed / idn$rate, d[["cost"]] / d[["qaly"]]))
marks <- c(0.14, 0.51, 1) * idn$gdp_usd
ggplot(claims, aes(ratio, report)) +
  annotate("rect", xmin = marks[1], xmax = marks[2], ymin = -Inf,
           ymax = Inf, alpha = 0.15, fill = "#0f7981") +
  geom_vline(xintercept = marks[3], linetype = "dashed") +
  geom_point(size = 4) +
  geom_text(aes(label = num(ratio)), vjust = -1) +
  annotate("text", x = mean(marks[1:2]), y = 2.75,
           label = "stricter range") +
  annotate("text", x = marks[3] - 100, y = 2.75, hjust = 1,
           label = "one GDP") +
  scale_x_continuous(limits = c(0, 5200), breaks = 0:5 * 1000,
                     labels = num) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1))) +
  labs(x = "US$ per QALY (2022)", y = NULL)
```

{{% /lectures/code %}}

## Ten questions for any report

A pilot checks the same list before every flight. Ours follows the course.

1.  What is the choice, and against what?
2.  Will a price or a journey keep patients away?
3.  Whose costs are counted?
4.  Who gains and who misses out?
5.  Which costs, averaged how, in money of which year?
6.  What counts as better health, and who valued it?
7.  Worth it at which threshold?
8.  Can the trial behind it carry the weight?
9.  Could you rebuild what happens later?
10. How wrong could it be, and can we pay?

A report can answer every question and still be wrong.

{{% lectures/deeper %}}
The ten questions: chapters and the CHEERS list
<!--slot-->

CHEERS 2022 is a list of 28 things that a report of an economic evaluation should
tell its reader.[^2] The last column gives the numbers of its items.

<div class="table-scroll">

| Question | Chapter | CHEERS |
|:-----------------------|:-----------------------|:-----------------------|
| 1\. The choice | [Nothing Is Free](/lectures/health-economics/scarcity/) | 3, 7 |
| 2\. Kept away | [What a Price Does to a Patient](/lectures/health-economics/demand/) | 5, 6 |
| 3\. Whose costs | [What Does It Cost?](/lectures/health-economics/costs/), [Paying for Bad Luck](/lectures/health-economics/insurance/) | 8 |
| 4\. Who gains | [Who Pays?](/lectures/health-economics/equity/) | 19 |
| 5\. Which costs | [What Does It Cost?](/lectures/health-economics/costs/), [Most Patients Cost Nothing](/lectures/health-economics/expenditure/) | 10, 14, 15 |
| 6\. Better health | [How Much Is a Better Year?](/lectures/health-economics/outcomes/) | 11 to 13 |
| 7\. Threshold | [Is It Worth It?](/lectures/health-economics/comparison/) | 23, 26 |
| 8\. The trial | [The Trial with a Price Tag](/lectures/health-economics/trial/) | 17 |
| 9\. Later years | [A Thousand Patients Who Do Not Exist](/lectures/health-economics/model/), [After the Trial Ends](/lectures/health-economics/survival/) | 9, 16, 22 |
| 10\. Doubt and money | [How Wrong Could We Be?](/lectures/health-economics/uncertainty/), [Worth It, but Can We Pay?](/lectures/health-economics/budget/) | 20, 24 |

</div>

CHEERS is a list for **reporting**. Its authors say that it is not a score and
does not judge the methods. For models, Philips and colleagues built another list
from earlier guidelines, and found it helpful but too general to catch what is
peculiar to each.[^3]

Measured against CHEERS, our own report names no analysis plan (item 4), and asked
no patient what to study or what the results mean (items 21 and 25).

{{% /lectures/deeper %}}

## The row that lets nobody die

To check a bill, add it up again. The paper uses a **Markov model**: it sorts
patients into states such as "recovered" or "dead", and once a year moves them
between states with fixed chances. Take one row of them.

{{% lectures/walkthrough id="1" %}}
Where can a recovered patient be a year later?
<!--slot-->

1.  Of 1,000 recovered patients on the lower dose, the table sends some to a
    second heart attack, a cardiac arrest (the heart stops) or a
    **revascularisation** (a blocked artery is opened).

    12 attacks, 1 arrest,
    35 openings

2.  The paper prints a chance of 0.952 for staying recovered.

    952 patients

3.  Add the four groups.

    952 + 12 +
    1 + 35 = 1,000

{{% lectures/result %}}

All 1,000 are accounted for. In this table a recovered patient cannot die.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
paper <- read.csv("../../data/statin-model.csv")
v <- setNames(paper$value, paper$name)
events <- v[c("RA_MI", "RA_CA", "RA_RV")]
c(events, stays = 1 - sum(events))
```

    RA_MI RA_CA RA_RV stays 
    0.012 0.001 0.035 0.952 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The paper's drawing has no arrow from recovery to death either. Its text does name
population death rates, so perhaps only the table leaves them out. We built the
model from the table.

<figure id="fig-alive">
<img src="figures/fig-alive-1.svg" alt="Three falling curves from age 30 to 85. The curve for the printed table stays highest and ends near 70%. The curve for Indonesians in general ends far lower, and the curve with population death rates added to the printed table ends lowest." loading="lazy">
<figcaption>Figure 2: By the printed table, heart patients outlive Indonesians in general (our rebuild, lower dose).</figcaption>
</figure>

By the printed table, 70% of patients
aged 30 are still alive at 85, against 25% of
Indonesians in general (<a href="#fig-alive" class="quarto-xref">Figure 2</a>). A reader can find the cause with no
software, by adding up one row.

{{% lectures/code %}}

``` r
states <- c("RA", "MI", "CA", "RV", "dead")
life <- subset(read.csv("../../data/lifetable.csv"),
               sex == "both")

moves <- function(age, hr, again = TRUE, population = FALSE) {
  P <- matrix(0, 5, 5, dimnames = list(states, states))
  later <- if (again) hr else c(1, 1, 1)
  P["RA", c("MI", "CA", "RV")] <- events * hr
  P["MI", c("MI", "RV")] <- v[c("MI_MI", "MI_RV")] * later[-2]
  P["RV", c("MI", "RV")] <- v[c("RV_MI", "RV_RV")] * later[-2]
  band <- min(findInterval(age, seq(30, 80, 5)), 11)
  for (s in c("MI", "CA", "RV")) {
    deaths <- paper$value[paper$name == paste0(s, "_D")]
    P[s, "dead"] <- deaths[band]
  }
  if (population) { # recovered people die like anybody else
    m <- life$m[findInterval(age, life$age)]
    P["RA", "dead"] <- 1 - exp(-m)
  }
  P[1:4, "RA"] <- 1 - rowSums(P[1:4, ]) # the rest is recovered
  P["dead", "dead"] <- 1
  P
}
```

``` r
statin <- function(high, start = 30, end = 85, ...) {
  hr <- c(1, 1, 1)
  if (high) hr <- v[c("hr_MI", "hr_CA", "hr_RV")]
  drug <- v[[if (high) "drug_high" else "drug_low"]]
  cost <- v[c("cost_RA", "cost_MI", "cost_CA", "cost_RV")] + drug
  u <- v[c("u_RA", "u_MI", "u_CA", "u_RV")] # quality of life
  now <- c(1, 0, 0, 0, 0) # everybody starts recovered
  total <- c(cost = 0, qaly = 0)
  alive <- numeric(0)
  for (age in start:(end - 1)) {
    this_year <- c(sum(now[1:4] * cost), sum(now[1:4] * u))
    total <- total + this_year / 1.03^(age - start)
    now <- drop(now %*% moves(age, hr, ...))
    alive <- c(alive, sum(now[1:4]))
  }
  list(total = total, alive = alive)
}

as_printed <- statin(high = FALSE)
tail(as_printed$alive, 1)
```

    [1] 0.7044336

``` r
library(ggplot2)
added <- statin(high = FALSE, population = TRUE)
everyone <- exp(-cumsum(life$m[findInterval(30:84, life$age)]))
who <- c("Printed table", "Indonesians in general",
         "Printed table, with ordinary deaths added")
curves <- data.frame(age = 31:85,
  alive = c(as_printed$alive, everyone, added$alive),
  who = factor(rep(who, each = 55), who))
ggplot(curves, aes(age, alive, colour = who, linetype = who)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(
    values = c("#0f7981", "grey45", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "dotted", "dashed")) +
  scale_y_continuous(limits = c(0, 1),
                     labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Age (years)", y = "Still alive", colour = NULL,
       linetype = NULL) +
  guides(colour = guide_legend(ncol = 1),
         linetype = guide_legend(ncol = 1))
```

{{% /lectures/code %}}

## Every reading, and the one in print

A recipe without an oven temperature can be cooked in several ways, and a model
has such gaps. At what age do patients start and stop? Does the high dose act on
later attacks? Do recovered people die like others?

Our plainest rebuild gives Rp 265 million per QALY, not
the 31.8 million in print. So we tried every
combination.

<figure id="fig-readings">
<img src="figures/fig-readings-1.svg" alt="Scatter plot of extra cost against extra QALYs for the high dose. All 24 circles lie above both lines, most of them with few extra QALYs. The triangle, the paper's result, sits far from all of them, with much more health for little cost." loading="lazy">
<figcaption>Figure 3: Our 24 readings (circles) and the printed result (triangle). Above a line, a QALY costs more than the line says.</figcaption>
</figure>

The 24 readings run from Rp 81 million
to Rp 585 million per QALY. Even the lowest is
2.5 times the printed figure,
and above one GDP per head, Rp 70 million. Under the authors' own,
higher bar of Rp 193 million, 11 of them would still pass.

{{% lectures/deeper %}}
The published report: its money, its strengths and our rebuild
<!--slot-->

Dewi, Thavorncharoensap and Rahajeng ask a question that matters.[^4] In
Indonesia the national insurance pays for the high dose in hospital and for three
weeks afterwards. Should it pay for life?

Both conversions here are our own. At the 2022 market rate of Rp
14,850 for a dollar, the cost per QALY is US\$
2,144. Adjusted for what money buys in Indonesia, at
Rp 4,919 for an international dollar in 2022, it is Int\$ (PPP)
6,474. The paper's own figure of results converts at
Rp 16,401.5, dated 31 March 2020, and gets US\$ 1,942, while its methods name 31
March 2022 (CHEERS item 15).

The authors note that their result is below one GDP per head, and draw their
probability curve against higher bars: Rp 193 million, from a survey of
willingness to pay, and Rp 206 million, three times GDP per head. The guideline
calls a ratio up to three times GDP per head cost-effective.

The paper does much that we ask. It says who decides and whose money is spent,
draws its model, prints each input with an error and a source, and **discounts**
(counts later money and health for less) at 3% a year. It takes the view of who
pays for care, though, where the guideline asks for that of society. It varies
inputs one at a time and all together, and reports cost, life years and QALYs for
each group. Of 84 economic evaluations for Indonesia in one review, only 26 had
varied all inputs together.[^5]

**How we rebuilt it.** In the code, `RA` is the recovered state, `MI` a heart
attack, `CA` a cardiac arrest and `RV` a revascularisation. The probabilities after an event do not add up to 1, so we
send the rest back to recovery. We start at age 30, as the text of the paper does, and first stop at
85, because its death figures stop at ages 80 to 84. A **hazard ratio** says by
how much the high dose multiplies the risk of an event, and we apply it to first
and later events. Cost and QALYs are added up year by year, and both discounted
at 3%.

{{% lectures/table %}}
<div class="table-scroll">

| Reading | Extra cost (Rp million) | Extra QALYs | Rp million per QALY |
|:---------------------------|------------------:|---------:|---------------:|
| As printed in the paper | 27.4 | 0.86 | 31.8 |
| Printed table, to age 85 | 67.8 | 0.26 | 265.5 |
| High dose acts on first events only | 66.1 | 0.19 | 351.1 |
| Followed to age 100 | 77.6 | 0.47 | 166.5 |
| Starting at age 60 | 47.6 | 0.32 | 146.5 |
| Ordinary deaths added | 57.9 | 0.14 | 427.2 |
| Start at 65, follow to 100 | 67.5 | 0.83 | 80.9 |

</div>
<!--slot-->
High dose against low dose, one change at a time.
{{% /lectures/table %}}

None of our rows comes near the printed one. In <a href="#fig-readings" class="quarto-xref">Figure 3</a> some of the 24
readings come near the printed extra cost and some near the printed extra health,
but none near both. To settle the matter we would need
the model itself, or at least:

- the death rate applied to recovered patients (CHEERS items 16 and 22);
- the ages at which the model starts and stops (items 5 and 9);
- where the survivors of each event go, and how many patients sit in each state
  in each year (items 16 and 17).

We would also ask why its text says that every simulated result gains QALYs,
while its scatter plot, as we see it, shows many losses.

{{% /lectures/deeper %}}

**This is not proof of a mistake.** The authors may have used inputs that the
paper does not show, or we misread it. Their model would settle it, and we have
not yet asked for it.

{{% lectures/takeaway %}}

A result that we cannot rebuild is not proven wrong. It is unchecked.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
one <- function(...) {
  d <- statin(TRUE, ...)$total - statin(FALSE, ...)$total
  c(cost_m = d[["cost"]] / 1e6, qaly = d[["qaly"]],
    m_per_qaly = d[["cost"]] / d[["qaly"]] / 1e6)
}
# the paper's results figure, without the uncertainty
printed <- c(cost_m = (384716500 - 357340570) / 1e6,
             qaly = 14.01 - 13.15,
             m_per_qaly = ratio_printed / 1e6)
readings <- rbind(
  "as printed in the paper" = printed,
  "printed table, to age 85" = one(),
  "hazard ratios, first event only" = one(again = FALSE),
  "followed to age 100" = one(end = 100),
  "starting at age 60" = one(start = 60),
  "plus population deaths" = one(population = TRUE),
  "start at 65, followed to 100" = one(start = 65, end = 100))
round(readings, 2)
```

                                    cost_m qaly m_per_qaly
    as printed in the paper          27.38 0.86      31.84
    printed table, to age 85         67.84 0.26     265.47
    hazard ratios, first event only  66.11 0.19     351.12
    followed to age 100              77.57 0.47     166.51
    starting at age 60               47.55 0.32     146.49
    plus population deaths           57.89 0.14     427.15
    start at 65, followed to 100     67.47 0.83      80.85

``` r
choices <- expand.grid(start = c(30, 60, 65), end = c(85, 100),
                       again = c(TRUE, FALSE),
                       population = c(FALSE, TRUE))
every <- as.data.frame(t(mapply(one,
  start = choices$start, end = choices$end,
  again = choices$again, population = choices$population)))
nrow(every)
```

    [1] 24

``` r
round(range(every$m_per_qaly))
```

    [1]  81 585

``` r
gdp_m <- idn$gdp_usd * idn$rate / 1e6
bars <- data.frame(line = c("Printed cost per QALY",
                            "One GDP per head, 2022"),
                   slope = c(ratio_printed / 1e6, gdp_m))
ggplot(every, aes(qaly, cost_m)) +
  geom_abline(data = bars, linewidth = 0.6,
              aes(slope = slope, intercept = 0, linetype = line)) +
  geom_point(size = 2.5) +
  annotate("point", x = printed[["qaly"]],
           y = printed[["cost_m"]], shape = 17, size = 4,
           colour = "#8a4b00") +
  annotate("text", x = 0.86, y = 20, label = "printed result") +
  scale_linetype_manual(values = c("dotted", "dashed")) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 80)) +
  labs(x = "Extra QALYs per patient",
       y = "Extra cost (million rupiah)", linetype = NULL) +
  guides(linetype = guide_legend(ncol = 1))
```

{{% /lectures/code %}}

## The same questions, put to us

"Now ours," says the director.

**The trial behind our report is simulated.** Only the patients' ages, sexes and
diagnoses are real. It says nothing about whether exercise works. For a real
decision the appraisal would end here. We practise the rest as if the numbers had
been measured.

In [our own model](/lectures/health-economics/model/) the programme costs, over a
lifetime, US\$ 602 more a patient and adds
0.283 QALYs.

{{% lectures/table %}}
<div class="table-scroll">

| What                                      |                Our figure |
|:------------------------------------------|--------------------------:|
| In the trial's first year alone           |            5,050 per QALY |
| Heart attack or death, against usual care | 0.72 times (0.45 to 1.14) |
| Model inputs that we assumed              |                   6 of 12 |
| Prices of sessions, visits and nights     |                  invented |

</div>
<!--slot-->
Behind our headline. US dollars of 2022.
{{% /lectures/table %}}

The second row is a **hazard ratio**: below 1 means fewer attacks and deaths with the
programme. Its
95% confidence interval runs from 0.45 to
1.14, so the data fit a large benefit, none at all, and
even some harm.

Elsewhere we do badly too. We compare with usual care only (question 1),
never asked who would turn up (2), left out patients' travel and time (3), and
report nothing by income or distance (4). We counted no harms of exercise, and our model
allows no second heart attack.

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

``` r
library(survival)
trial$exercise <- trial$arm == "programme"
fit <- lm(qaly ~ exercise + u_0, trial)
gain <- coef(fit)[["exerciseTRUE"]] # allows for the start
extra <- diff(tapply(trial$cost, trial$exercise, mean,
                     na.rm = TRUE))[[1]]
c(cost = extra, qaly = gain, per_qaly = extra / gain)
```

            cost         qaly     per_qaly 
    2.525010e+02 4.996619e-02 5.053437e+03 

``` r
cox <- summary(coxph(Surv(event_month, event) ~ exercise, trial))
hazard <- cox$conf.int[1, c(1, 3, 4)]
round(hazard, 2)
```

    exp(coef) lower .95 upper .95 
         0.72      0.45      1.14 

{{% /lectures/code %}}

## Our model misses our own trial

A weather forecast is checked against the weather. So is a model.

<figure id="fig-check">
<img src="figures/fig-check-1.svg" alt="Two points on a scale of percent dead. The simulated trial is at 13.5, with a line from 7.8 to 18.9. Our model is at 6.7, to the left of that line." loading="lazy">
<figcaption>Figure 4: Dead after three years of usual care. Our model is below the simulated trial’s whole 95% interval.</figcaption>
</figure>

After three years of usual care 6.7% have died in the model and
13.5% in the simulated trial (<a href="#fig-check" class="quarto-xref">Figure 4</a>). Ours fails this check,
which does not prove its conclusion wrong. It is a reason to fit its death rates
to the trial and run it again, and we have not. A
[quick test](/lectures/health-economics/model/) with higher rates moved the cost per
QALY both ways, in two of three tries past the top of the stricter range.

{{% lectures/code %}}

``` r
km <- survfit(Surv(death_month, died) ~ 1,
              data = subset(trial, arm == "usual"))
# follow-up ends just short of 36 months
at3 <- summary(km, times = 36, extend = TRUE)
dead <- c(model = run_model()$trace[[4, "dead"]],
          trial = 1 - at3$surv,
          lower = 1 - at3$upper, upper = 1 - at3$lower)
round(100 * dead, 1)
```

    model trial lower upper 
      6.7  13.5   7.8  18.9 

``` r
tries <- list(
  after_doubled = replace(base, "smr_after", 2 * base$smr_after),
  stable_tripled = replace(base, "smr_stable",
                           3 * base$smr_stable))
tries$both <- replace(tries$stable_tripled, "smr_after",
                      2 * base$smr_after)
tried <- sapply(tries, function(p) {
  x <- compare(p)
  x[["cost"]] / x[["qaly"]]
})
round(tried)
```

     after_doubled stable_tripled           both 
              1928           3049           2467 

``` r
seen <- data.frame(
  who = factor(c("Our model", "Simulated\ntrial"),
               c("Simulated\ntrial", "Our model")),
  dead = 100 * dead[c("model", "trial")])
ggplot(seen, aes(dead, who)) +
  annotate("segment", x = 100 * dead[["lower"]],
           xend = 100 * dead[["upper"]], y = 1, yend = 1,
           linewidth = 1) +
  geom_point(size = 4) +
  geom_text(aes(label = sprintf("%.1f%%", dead)), vjust = -1) +
  scale_x_continuous(limits = c(0, 22),
                     labels = function(x) paste0(x, "%")) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.8))) +
  labs(x = "Dead after three years", y = NULL)
```

{{% /lectures/code %}}

## Who can come to every session?

"Everybody," says the doctor, "should have it."

In our simulated trial, those offered the programme attended on average
70 supervised sessions in the year,
each a journey. Somebody paid by the day, or caring for a parent, may not manage
it. We have no data on income or distance to say who.

Should a QALY count for more when it goes to somebody worse off? No data can say.
It is a choice about fairness, and it moves the answer either way.

{{% lectures/deeper %}}
A weight for the worse off, worked out
<!--slot-->

Whoever makes this choice has to ask who gains, and who bears what is given up to
pay ([Who Pays?](/lectures/health-economics/equity/)).[^6] Suppose we count
health for the worse off one and a half times, a weight that we invented for this
sum.

If those who gain are the worse off, the programme behaves as if it cost US\$
1,419 per QALY. If they are the better off, and the worse off
give up the care that the money would have bought, it behaves like US\$
3,193. Same programme, same data.

{{% lectures/code %}}

``` r
weight <- 1.5 # a value judgement, not a measurement
ratio <- d[["cost"]] / d[["qaly"]]
round(c(gainers_worse_off = ratio / weight,
        losers_worse_off = ratio * weight))
```

    gainers_worse_off  losers_worse_off 
                 1419              3193 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## The decision

Now the doctor's probability. We ran the model 2,000 times, each time drawing every
input afresh ([How Wrong Could We Be?](/lectures/health-economics/uncertainty/)).

{{% lectures/keynumber %}}
55%
<!--slot-->

of the runs found the programme worth its cost at US\$
2,413 per QALY, the top of the stricter range.

{{% /lectures/keynumber %}}

At US\$ 662 hardly any run did, and at one GDP per head
88% did. All of this holds only inside our
model, the one that has just failed a check.

{{% lectures/takeaway %}}

A model's probability counts the doubt about its numbers, not the doubt about
the model.

{{% /lectures/takeaway %}}

The director turns the threshold round. If a QALY can be had elsewhere for that
sum, money spent here is health not bought there. Take 100 patients, our
example.

{{% lectures/walkthrough id="2" %}}
Does a place for 100 patients give more health than it takes away?
<!--slot-->

1.  Count the health they gain.

    100 × 0.283 = 28 QALYs

2.  Count the extra money, over their lifetimes.

    100 × US\$ 602 = US\$
    60,200

3.  See what it buys elsewhere, at US\$ 2,413 a QALY.

    60,200 / 2,413 =
    25 QALYs

4.  Take one from the other.

    28 − 25 =
    3 QALYs

{{% lectures/result %}}

At the top of the stricter range, just: about
3 QALYs more than it takes. At US\$
662 it would take 91 QALYs from
others and give 28.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{net} = n\,\Delta E - \frac{n\,\Delta C}{k}$$

\(n\) is the number of patients, \(\Delta E\) the extra QALYs and \(\Delta C\)
the extra cost of each, and \(k\) the threshold. At one GDP per head, 100
patients would gain 28 QALYs and take 13
from others.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
patients <- 100
gained <- patients * d[["qaly"]]
given_up <- patients * d[["cost"]] / threshold
round(rbind(gained, given_up, net = gained - given_up), 1)
```

               low high one_gdp
    gained    28.3 28.3    28.3
    given_up  90.9 25.0    12.7
    net      -62.6  3.3    15.6

``` r
with_it <- run_model(programme = TRUE)$yearly_cost
without <- run_model()$yearly_cost
by_year <- patients * (with_it - without)[1:3]
round(by_year)
```

    [1] 22497 21701 21000

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

"Ours is below one GDP per head," says the doctor. "The national guideline would
call it very cost-effective."

"That guideline asks for society's view, which we have not taken," says the
director. "And at the bottom of your range the programme takes more health from
other patients than it gives to ours." The doctor answers that at the top it gives
a little more than it takes, and that in a year we could know whether people come.

They agree, by judgement and not by formula.

- **Not for everybody yet.** At the top of the stricter range the odds are close
  to even, the first year alone is poor value, and our model misses the trial's
  deaths.
- **A first group.** Places for 100 are drawn by lot among those who qualify and
  want one. The rest get theirs a year later: even-handed, and a fair comparison
  for that year.
- **A sum that can be named.** About US\$ 22,500 extra in
  the first year, after savings, and nearly as much in each of the next two if it
  goes on.
- **Counting from day one.** Who comes and stops, and why; travel and time;
  quality of life at 0, 6 and 12 months; visits, nights, heart attacks, deaths,
  injuries and real costs. The model's death rates get checked before reuse.

{{% lectures/code %}}

``` r
threshold <- c(low = 0.14, high = 0.51, one_gdp = 1) * idn$gdp_usd
set.seed(1)
draws <- t(replicate(2000, compare(draw_inputs())))
chance <- sapply(threshold, function(k)
  mean(k * draws[, "qaly"] > draws[, "cost"]))
round(threshold)
```

        low    high one_gdp 
        662    2413    4731 

``` r
round(chance, 2)
```

        low    high one_gdp 
       0.01    0.55    0.88 

{{% lectures/then %}}
Does a place for 100 patients give more health than it takes away?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What would change their minds

The model can say what would turn the answer at US\$
2,413 per QALY: a year of the programme at more than US\$
281 extra, where we have
252, or a gain in quality of life under
0.038, where the trial found
0.050 (full health is 1). With no effect on heart attacks, a QALY would
cost US\$ 5,040, above even one GDP per head.

A hundred patients cannot settle that last point, which takes well over a
thousand followed for three years. They can tell us about attendance, cost and
quality of life, only roughly. So the doctor and the director will look again
after a year, and stop if the cost or the gain is on the wrong side. A director
who reads the threshold at its lower end could reasonably say no today.

{{% lectures/deeper %}}
The average of the runs, and what 100 patients can show
<!--slot-->

The 2,000 runs average US\$
2,259 per QALY, a little above
the 2,128 that the model gives with every input at its
best guess.

First, heart attacks. We want an 80% chance of detecting a true hazard ratio of
0.72, with a two-sided test at 5% and two groups of equal size. The usual formula,
from [How Sure, How Many?](/lectures/biostatistics/power/), gives the number of
heart attacks or deaths that this takes:

$$d = \frac{4\,(1.96 + 0.84)^2}{(\ln 0.72)^2}$$

That is 291 heart attacks or deaths. At about
9 for every 100 patients a year, it takes about
1,300 patients for three years.

Quality of life is easier, but not easy. Suppose 100 get places, as many wait,
and the answers scatter as they did in our simulated trial.

The 95% confidence interval for the gain would reach about
0.036 to either side. The distance from our estimate to the turning
point is only 0.012. A group of this
size would often leave the question open, and the rule to stop should say what
happens then.

{{% lectures/code %}}

``` r
needed <- 4 * (qnorm(0.975) + qnorm(0.8))^2 / log(0.72)^2
per_year <- 0.1 * (1 + 0.72) / 2 # attacks per patient-year
c(events = needed,
  patients_for_3_years = needed / (1 - exp(-3 * per_year)))
```

                  events patients_for_3_years 
                290.9284            1279.3418 

``` r
half <- 1.96 * sigma(fit) * sqrt(1 / 100 + 1 / 100)
round(half, 3)
```

    [1] 0.036

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ratio_with <- function(name, value) {
  p <- base
  p[[name]] <- value
  x <- compare(p)
  x[["cost"]] / x[["qaly"]]
}
limit <- function(name, range) uniroot(function(x)
  ratio_with(name, x) - threshold[["high"]], range)$root
c(highest_cost_a_year = limit("c_programme", c(100, 600)),
  lowest_gain = limit("u_gain", c(0.01, 0.1)))
```

    highest_cost_a_year         lowest_gain 
           280.86020141          0.03802241 

``` r
ratio_with("hr_event", 1) # no effect on heart attacks
```

    [1] 5040

{{% lectures/then %}}
The average of the runs, and what 100 patients can show
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we can now say, and what we cannot

We can say that a published cost per QALY did not follow from its printed inputs
in our hands, and that our own model does not match our own trial. We cannot say
that exercise works: our trial is simulated, so no real clinic should fund
anything on our numbers. Nor can we say whether the high dose is good value in Indonesia,
which threshold is right, or who would be left out. The method does not make the
decision. It shows what the decision rests on.

So which report would you trust enough to spend money on? Neither as it stands:
one cannot yet be checked, and the other is practice. Had our numbers been
measured, they would support a small step that can be taken back.

## The folder on the desk

The folder still holds 303 rows and 302 patients. We began by asking
[what a typical one looks like](/lectures/biostatistics/intro/), then
[whether a machine could tell them apart](/lectures/artificial-intelligence/introduction/),
[how to draw them honestly](/lectures/data-visualization/purpose/), and
[who goes without](/lectures/health-economics/scarcity/).

"So do we fund it?" the doctor asks. The director signs for one year and a hundred
places, and puts the date of the next meeting on the page.

This course ends here, and all its chapters are on
[the course page](/lectures/health-economics/).

[^1]: Suryawati, S., Nadjib, M., Hidayat, B., et al. (2022). *Pedoman Umum
    Penilaian Teknologi Kesehatan di Indonesia* &#91;General guideline for health
    technology assessment in Indonesia&#93;. Komite Penilaian Teknologi Kesehatan.
    Jakarta: Badan Kebijakan Pembangunan Kesehatan.
    [Full text](https://repository.badankebijakan.kemkes.go.id/id/eprint/5670/1/PEDOMAN%20UMUM%20PENILAIAN%20TEKNOLOGI%20KESEHATAN%20DI%20INDONESIA.pdf).
    In Indonesian, without a DOI. Guidance; we read its summary and parts of the
    chapter on economic evaluation.

[^2]: Husereau, D., Drummond, M., Augustovski, F., de Bekker-Grob, E., Briggs,
    A. H., Carswell, C., et al. (2022). Consolidated Health Economic Evaluation
    Reporting Standards 2022 (CHEERS 2022) statement: updated reporting guidance
    for health economic evaluations. *Value in Health*, 25(1), 3--9.
    <https://doi.org/10.1016/j.jval.2021.11.1351>. We read the open copy in
    *BMC Medicine*, <https://doi.org/10.1186/s12916-021-02204-0>. Guidance.

[^3]: Philips, Z., Ginnelly, L., Sculpher, M., Claxton, K., Golder, S.,
    Riemsma, R., Woolacoot, N., & Glanville, J. (2004). Review of guidelines for
    good practice in decision-analytic modelling in health technology assessment.
    *Health Technology Assessment*, 8(36).
    <https://doi.org/10.3310/hta8360>. We read the abstract.

[^4]: Dewi, P. E. N., Thavorncharoensap, M., & Rahajeng, B. (2024).
    Cost--utility analysis of using high-intensity statin among post-hospitalized
    acute coronary syndrome patients. *The Egyptian Heart Journal*, 76(1), 47.
    <https://doi.org/10.1186/s43044-024-00478-2>. The inputs and results used here
    are from its tables and figures, licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The rebuilding and
    any error in it are ours.

[^5]: Chavarina, K. K., Faradiba, D., Sari, E. N., Wang, Y., &
    Teerawattananon, Y. (2023). Health economic evaluations for Indonesia: a
    systematic review assessing evidence quality and adherence to the Indonesian
    Health Technology Assessment (HTA) Guideline. *The Lancet Regional Health -
    Southeast Asia*, 13, 100184. <https://doi.org/10.1016/j.lansea.2023.100184>

[^6]: Cookson, R., Griffin, S., Norheim, O. F., Culyer, A. J., & Chalkidou,
    K. (2021). Distributional cost-effectiveness analysis comes of age.
    *Value in Health*, 24(1), 118--120.
    <https://doi.org/10.1016/j.jval.2020.10.001>. A commentary.
