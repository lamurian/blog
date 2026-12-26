---
title: Would You Fund It?
description: >-
  Two reports land on the desk, a published one about statins and our own about
  the exercise programme. We ask both the same ten questions, try to rebuild the
  published model, and write down a decision.
date: 2026-12-26T00:00:00.000Z
weight: 140
tags:
  - health-economics
  - r
params:
  kind: lecture
---


The director puts two reports on your desk. One is a paper from a journal, on a
higher against a lower dose of a statin, a drug that lowers cholesterol, after a
heart emergency in Indonesia. The other is ours, on the exercise programme.

"The doctor wants me to sign the second," the director says. "The first says that
its treatment is good value. Which of these may I believe, and is either a reason
to spend money?"

The doctor has followed you in. "Ours comes with a probability. Surely that
settles it." It settles less than it seems. To **appraise** a study is to read it
as somebody who has to act on it, as we did in
[Would You Believe This Study?](/lectures/biostatistics/appraisal/).

## Ten questions for any report

An **economic evaluation** compares what two or more choices cost with what they
do for health. The usual unit of health is the **QALY**, one year lived in full
health. The usual result is the extra cost for each extra QALY. A **threshold**
is the most we are prepared to pay for one.

The questions below follow the course. The numbers point to items of CHEERS 2022,
a list of 28 things that such a report should tell its reader.[^1]

<div class="table-scroll">

| Question | Chapter | CHEERS |
|:-----------------------|:-----------------------|:-----------------------|
| 1\. What is the choice, and against what? | [Nothing Is Free](/lectures/health-econ/scarcity/) | 3, 7 |
| 2\. Will a price or a journey keep patients away? | [What a Price Does to a Patient](/lectures/health-econ/demand/) | 5, 6 |
| 3\. Whose costs are counted? | [Paying for Bad Luck](/lectures/health-econ/insurance/) | 8 |
| 4\. Who gains and who misses out? | [Who Pays?](/lectures/health-econ/equity/) | 19 |
| 5\. Which costs, averaged how, in money of which year? | [What Does It Cost?](/lectures/health-econ/costs/), [Most Patients Cost Nothing](/lectures/health-econ/expenditure/) | 10, 14, 15 |
| 6\. What counts as better health, and who valued it? | [How Much Is a Better Year?](/lectures/health-econ/outcomes/) | 11 to 13 |
| 7\. Worth it at which threshold? | [Is It Worth It?](/lectures/health-econ/comparison/) | 23, 26 |
| 8\. Can the trial behind it carry the weight? | [The Trial with a Price Tag](/lectures/health-econ/trial/) | 17 |
| 9\. Could you rebuild what happens later? | [A Thousand Patients Who Do Not Exist](/lectures/health-econ/model/), [After the Trial Ends](/lectures/health-econ/survival/) | 9, 16, 22 |
| 10\. How wrong could it be, and can we pay? | [How Wrong Could We Be?](/lectures/health-econ/uncertainty/), [Worth It, but Can We Pay?](/lectures/health-econ/budget/) | 20, 24 |

</div>

CHEERS is a list for **reporting**. Its authors say that it is not a score and
does not judge the methods. For models, Philips and colleagues built another list
from earlier guidelines, and found it helpful but too general to catch what is
peculiar to each.[^2]

## The published report

Dewi, Thavorncharoensap and Rahajeng ask a question that matters.[^3] In
Indonesia the national insurance pays for the high dose in hospital and for three
weeks afterwards. Should it pay for life? In their Markov model a patient who has
recovered may have another heart attack, a cardiac arrest, or a revascularisation
(a blocked artery is opened again), or may die. Their answer is Rp 31,843,492 for
each extra QALY.

Both conversions below are our own.

At the 2022 market rate of Rp 14,850 for a
dollar, the ratio is US\$ 2,144.
Adjusted for what money buys in Indonesia, at Rp
4,919 for an international dollar in 2022, it
is Int\$ (PPP) 6,474. The
paper's own figure of results converts at Rp 16,401.5, dated 31 March 2020, and
gets US\$ 1,942, while its methods name 31 March 2022 (item 15).

Is it good value? That depends on the threshold. Indonesia's guideline for health
technology assessment calls a ratio up to one GDP per head (the output of the
economy per head) very cost-effective, and one up to three times that
cost-effective.[^4] The authors note that theirs is below one, and draw their
probability curve against higher bars: Rp 193 million, from a survey of
willingness to pay, and Rp 206 million, three times GDP per head. This course also
takes a
stricter estimate, of what a health system gives up to pay for something new: 14%
to 51% of GDP per head. At US\$ 4,731 a
head in 2022, that is US\$ 662
to 2,413
([Is It Worth It?](/lectures/health-econ/comparison/)). The reported ratio is near
the top of that range and would fail at the bottom.

The paper does much that we ask. It says who decides and whose money is spent,
draws its model, prints each input with an error and a source, and discounts
(counts later money and health for less) at 3% a year. It takes the payer's view,
though, where the guideline asks for that of society. It varies inputs one at a
time and all together, and reports cost, life years and QALYs for each group. Of
84 economic evaluations for Indonesia in one review, only 26 had varied all inputs
together.[^5]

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

{{% /lectures/code %}}

## The row that lets nobody die

The strongest test of a model is to build it again, here from
`statin-model.csv`, in rupiah. What can happen in a year to a recovered patient?

`RA` is the recovered state, and `MI`, `CA` and `RV` are the heart attack, the
cardiac arrest and the revascularisation. The paper prints a probability of 0.952
for staying recovered. With the three events that makes exactly 1. Nothing is left
for death. The paper's drawing of the model has no arrow from recovery to death
either. Yet its text names population mortality among the parameters, so perhaps
it was in the model and not in the table.

We have other choices to make. The probabilities after an event do not add up to
1, so we send the rest back to recovery. We start at age 30, as the text does, and
first stop at 85, because the death figures stop at ages 80 to 84.
A **hazard ratio** says by how much the high
dose multiplies the risk of an event, and we apply it to first and later events.
The function builds one year's table of moves.

The second function follows a group year by year and adds up cost and QALYs, both
discounted at 3%.

Set the printed table's survival beside that of Indonesians in general.

<figure id="fig-alive">
<img src="figures/fig-alive-1.svg" alt="Three falling curves from age 30 to 85. The curve for the printed table stays highest and ends near 70%. The curve for Indonesians in general ends far lower, and the curve with population death rates added to the printed table ends lowest." loading="lazy">
<figcaption>Figure 1: Share still alive at each age, from age 30, on the lower dose. Built from the paper’s printed inputs, our readings of them, and Indonesia’s life table of 2019.</figcaption>
</figure>

By the printed table a larger share of heart patients reaches 85 than of
Indonesians in general, 70% against
25%. A reader can find the cause with no software,
by adding up one row of the table.

{{% lectures/code %}}

``` r
paper <- read.csv("../../data/statin-model.csv")
v <- setNames(paper$value, paper$name)
events <- v[c("RA_MI", "RA_CA", "RA_RV")]
c(events, stays = 1 - sum(events))
```

    RA_MI RA_CA RA_RV stays 
    0.012 0.001 0.035 0.952 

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
who <- c("printed table", "Indonesians in general",
         "printed table, plus population deaths")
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
  labs(x = "Age", y = "Still alive", colour = NULL,
       linetype = NULL) +
  guides(colour = guide_legend(nrow = 2))
```

{{% /lectures/code %}}

## Six readings, and the one in print

Now we subtract lower dose from high dose, once for each way of reading the paper.

`cost_m` is in millions of rupiah, and the last column in millions per QALY. No
row of ours is near the first. Now in combination.

<figure id="fig-readings">
<img src="figures/fig-readings-1.svg" alt="Scatter plot of extra cost against extra QALYs. The 24 circles lie above and to the left of both lines, most with few extra QALYs. The triangle, the paper's result, sits far from all of them, with much more health for little cost." loading="lazy">
<figcaption>Figure 2: Extra QALYs and extra cost of the high dose: our readings of the paper’s inputs (circles) and the result it prints (triangle). The lines are the printed ratio and one GDP per head of 2022.</figcaption>
</figure>

The 24 readings run from Rp 81 million to
Rp 585 million per QALY. Even the lowest is
2.5 times the printed figure,
and above one GDP per head, Rp 70 million. Under the authors' own,
higher bar of Rp 193 million, 11 of them would still
pass. In <a href="#fig-readings" class="quarto-xref">Figure 2</a>, some readings come near the printed extra cost and some
near the printed extra health, but none near both.

**This is not proof of a mistake.** We could not rebuild the result from what is
printed. The authors may have used inputs that the paper does not show, or we may
have read it in a way they did not intend. What would settle it is the model
itself, or at least these:

- the death rate applied to recovered patients (items 16 and 22);
- the ages at which the model starts and stops (items 5 and 9);
- where the survivors of each event go, and how many patients sit in each state in
  each year (items 16 and 17).

The paper offers its data on reasonable request. We have not asked, and that is
the next step. We would also ask why its text says that every simulated result
gains QALYs, while its scatter plot, as we see it, shows many losses.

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
ggplot(every, aes(qaly, cost_m)) +
  geom_abline(slope = ratio_printed / 1e6, intercept = 0,
              linetype = "dashed") +
  geom_abline(slope = gdp_m, intercept = 0, linetype = "dotted") +
  geom_point(size = 2.5) +
  annotate("point", x = printed[["qaly"]],
           y = printed[["cost_m"]], shape = 17, size = 4,
           colour = "#8a4b00") +
  annotate("text", x = 0.86, y = 21, label = "printed result") +
  annotate("text", x = 0.98, y = 37, label = "printed ratio",
           hjust = 1) +
  annotate("text", x = 1, y = 49, label = "one GDP a head",
           hjust = 1) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 80)) +
  labs(x = "Extra QALYs per patient",
       y = "Extra cost (Rp million)")
```

{{% /lectures/code %}}

## The same questions, put to us

"Now ours," says the director.

**The trial behind our report is simulated.** Only the patients' ages, sexes and
diagnoses are real. It says nothing about whether exercise works. For a real
decision the appraisal would end here. We practise the rest as if the numbers had
been measured.

Over a lifetime the programme costs US\$ 602 more for each
patient and adds 0.283 QALYs, US\$
2,128 per QALY (US\$ of
2022). Of the model's 12 inputs,
6 are our own assumptions
([how it is built](/lectures/health-econ/model/)). For question 8, here is the
trial's first year.

The unit costs of a session, a visit and a night are invented (marked
`illustrative`). In the first year alone the ratio is US\$
5,053 per QALY, above one GDP per head.
The hazard ratio for a heart attack or death is 0.72,
with a 95% confidence interval from 0.45 to
1.14, so the data fit a large benefit, none at all, and
even some harm.

We come off badly on other questions too. We compare one programme with usual
care, not with a shorter one or one done at home. We did not study who would turn
up (2). We take the payer's view and leave out patients' travel and time, against
the national guideline (3). We report nothing by income or distance (4). We count
no harms of exercise. Our model has one state after a heart attack, so nobody has
a second one. We name no analysis plan and asked no patient (CHEERS items 4, 21
and 25).

Question 9 asks more than code on the page. Our own model does not reproduce our
own trial. We compare deaths under usual care after three years.

In the model 6.7% have died, and in the
simulated trial 13.5% (95% confidence
interval 7.8% to
18.9%). Item 17 asks how a model was
checked, and ours fails this check. As with the paper, that does not prove the
conclusion wrong. It is a reason to fit the death rates to the trial and run the
model again. We have not. A [quick test](/lectures/health-econ/model/) with higher
death rates moved the ratio both ways, in one case past the top of the stricter range.

{{% lectures/code %}}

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

{{% /lectures/code %}}

## Who can come to every session?

"Everybody," says the doctor, "should have it."

In our simulated trial the patients offered the programme attended
70 supervised sessions on average in
a year. Each is a journey. Somebody paid by the day, with no transport, or caring
for a parent may come less or not at all. Our file has no column for income, work
or distance, so it cannot tell us who.

Should a QALY count for more when it goes to somebody worse off? That is a choice
about fairness, not something data can find
([Who Pays?](/lectures/health-econ/equity/)). Whoever makes it has to ask who
gains, and who bears what is given up to pay.[^6] Suppose we count health
for the worse off one and a half times, a weight that we invented for this sum.

If those who gain are the worse off, the ratio behaves like US\$
1,419 per QALY. If mostly the better
off can come, and the worse off lose the care that the money would have bought, it
behaves like US\$ 3,193, with the same
programme and the same data.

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

## The decision

First, how likely is the programme to be worth
its cost, at each threshold?

At US\$ 662 the chance is close
to none, at 2,413 it is
55% and at
4,731 it is
88%. These hold only inside our model. The draws
also give a mean of US\$
2,259
per QALY, a little above the
2,128 of the base case.

The director turns the threshold round. If a QALY can be had elsewhere for that
sum, then money spent here is health not bought there. Take 100 patients, a number we choose for the example.

The last line is the extra cost in years one to three, in US\$ of 2022, after
savings.

"Ours is below one GDP per head," says the doctor. "The national guideline would
call it very cost-effective."

"That guideline asks for society's view, which we have not taken," says the
director. "And at the bottom of your range the programme takes more health from
other patients than it gives to ours." The doctor answers that at the top it gives
a little more than it takes, and that in a year we could know whether people come.

They agree, by judgement and not by formula.

- **Not for everybody yet.** At US\$
  2,413 the odds are close to even,
  the first year alone is poor value, and our model misses the trial's deaths.
- **A first group.** Places for 100 are drawn by lot among those who qualify and
  want one. The others get theirs a year later. A lottery is even-handed, and
  gives a fair comparison for that year.
- **A sum that can be named.** About US\$
  22,500 extra in the first year, after
  savings, and as much again in each of the next two if it goes on.
- **Counting from day one.** Who came and who stopped, and why; travel and time;
  quality of life at the start, six and twelve months; visits, nights, heart
  attacks, deaths and injuries; and what a session really costs. The model's death
  rates are checked before it is used again.

What would change their minds? We can ask the model before the first session.

At US\$ 2,413 per QALY the answer
turns if a year of the programme adds more than US\$
281 in cost, against 252
now. It also turns if it adds less than
0.038 to quality of life. The trial
says 0.050, with a 95% confidence interval from
0.017 to
0.083. With no effect on heart attacks the ratio
is US\$ 5,040, above even
one GDP per head.

A hundred patients can tell us about attendance, cost and quality of life, not
about heart attacks. To find a hazard ratio of 0.72 takes many of those, by the
usual formula from
[How Sure, How Many?](/lectures/biostatistics/power/).

That is well over a thousand patients for three years, so the doctor and the
director will look again after a year, and stop if the cost or the gain is on the wrong side of those lines. A director who reads the threshold at
its lower end could say no today and be reasonable.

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

``` r
needed <- 4 * (qnorm(0.975) + qnorm(0.8))^2 / log(0.72)^2
per_year <- 0.1 * (1 + 0.72) / 2 # attacks per patient-year
c(events = needed,
  patients_for_3_years = needed / (1 - exp(-3 * per_year)))
```

                  events patients_for_3_years 
                290.9284            1279.3418 

{{% /lectures/code %}}

## What we can now say, and what we cannot

We can question a report and try to rebuild it. We can say that a published ratio
did not follow from its printed inputs in our hands, and that our own model does
not match our own trial. We can set our own result beside a threshold, a chance and a sum of money.

We cannot say that exercise works: our trial is simulated, so no real clinic
should fund anything on our numbers. Nor can we say whether the high dose is good
value in Indonesia, which threshold is right, or who would be left out. The method
does not make the decision. It shows what the decision rests on.

## The folder on the desk

The folder still holds 303 rows and 302 patients. We began
by asking what a typical one looks like
([Meet the Patients](/lectures/biostatistics/intro/)). We asked whether a machine
could learn to tell them apart
([Could a Machine Do That?](/lectures/artificial-intelligence/introduction/)), and
how to draw them so that a reader is not misled
([What Is This Figure For?](/lectures/dataviz/purpose/)). Then somebody asked who
pays ([Nothing Is Free](/lectures/health-econ/scarcity/)).

"So do we fund it?" the doctor asks. The director signs for one year and a hundred
places, and puts the date of the next meeting on the page.

The courses end here. Every chapter of this one is on
[the course page](/lectures/health-econ/).

[^1]: Husereau, D., Drummond, M., Augustovski, F., de Bekker-Grob, E., Briggs,
    A. H., Carswell, C., et al. (2022). Consolidated Health Economic Evaluation
    Reporting Standards 2022 (CHEERS 2022) statement: updated reporting guidance
    for health economic evaluations. *Value in Health*, 25(1), 3--9.
    <https://doi.org/10.1016/j.jval.2021.11.1351>. We read the open copy in
    *BMC Medicine*, <https://doi.org/10.1186/s12916-021-02204-0>. Guidance.

[^2]: Philips, Z., Ginnelly, L., Sculpher, M., Claxton, K., Golder, S.,
    Riemsma, R., Woolacoot, N., & Glanville, J. (2004). Review of guidelines for
    good practice in decision-analytic modelling in health technology assessment.
    *Health Technology Assessment*, 8(36).
    <https://doi.org/10.3310/hta8360>. We read the abstract.

[^3]: Dewi, P. E. N., Thavorncharoensap, M., & Rahajeng, B. (2024).
    Cost--utility analysis of using high-intensity statin among post-hospitalized
    acute coronary syndrome patients. *The Egyptian Heart Journal*, 76(1), 47.
    <https://doi.org/10.1186/s43044-024-00478-2>. The inputs and results used here
    are from its tables and figures, licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The rebuilding and
    any error in it are ours.

[^4]: Suryawati, S., Nadjib, M., Hidayat, B., et al. (2022). *Pedoman Umum
    Penilaian Teknologi Kesehatan di Indonesia* &#91;General guideline for health
    technology assessment in Indonesia&#93;. Komite Penilaian Teknologi Kesehatan.
    Jakarta: Badan Kebijakan Pembangunan Kesehatan.
    [Full text](https://repository.badankebijakan.kemkes.go.id/id/eprint/5670/1/PEDOMAN%20UMUM%20PENILAIAN%20TEKNOLOGI%20KESEHATAN%20DI%20INDONESIA.pdf).
    In Indonesian, without a DOI. Guidance; we read its summary and parts of the
    chapter on economic evaluation.

[^5]: Chavarina, K. K., Faradiba, D., Sari, E. N., Wang, Y., &
    Teerawattananon, Y. (2023). Health economic evaluations for Indonesia: a
    systematic review assessing evidence quality and adherence to the Indonesian
    Health Technology Assessment (HTA) Guideline. *The Lancet Regional Health -
    Southeast Asia*, 13, 100184. <https://doi.org/10.1016/j.lansea.2023.100184>

[^6]: Cookson, R., Griffin, S., Norheim, O. F., Culyer, A. J., & Chalkidou,
    K. (2021). Distributional cost-effectiveness analysis comes of age.
    *Value in Health*, 24(1), 118--120.
    <https://doi.org/10.1016/j.jval.2020.10.001>. A commentary.
