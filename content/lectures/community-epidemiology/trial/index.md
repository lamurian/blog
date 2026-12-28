---
title: Randomise the Village
description: >-
  In Ghana, chance decided which of 32 health centres let nurses take over the
  care of high blood pressure. The coin was tossed for the centre, not for the
  patient, and that changes the sums.
date: 2025-05-03T00:00:00.000Z
weight: 180
tags:
  - epidemiology
  - cluster-trial
  - r
math: true
aliases:
  - /lectures/comm-epid/trial/
  - /lectures/comm-epid/trial/slide/
params:
  kind: lecture
---


The health officer has an order half written, for a kader (a village health
volunteer) to visit every far village once a month. "Before I send anybody out
like that," says the officer, "I want to know that it helps."

The villages belong to our invented
[district](/lectures/community-epidemiology/population/) in Indonesia. The
doctor from the heart clinic that lent you has an answer ready.

"Toss a coin for each patient. Heads, the new care. Tails, the old. Then
compare."

"They share one nurse," says the health officer.

We have no trial of kader visits. The real trial on the table trained
nurses to treat high blood pressure without waiting for a doctor, and the same
change could be made at each
**puskesmas**, the public health centre that serves a subdistrict.

The doctor's coin makes two groups that differ only by luck, so a difference
too large for luck is the doing of the care. That is a **randomised trial**.
With nurses at a health centre, though, a coin for each patient breaks down.

## One nurse cannot be two nurses

Picture the nurse on a Monday morning. The first patient drew heads, so the
nurse checks the pressure, talks about salt and raises the dose. The second
drew tails and should get the old care. A nurse cannot forget a new skill for
twenty minutes, and the two patients sit on one bench and compare tablets.

When the new care leaks into the group that should not get it, that is
**contamination**. The groups grow alike, and the trial finds less difference
than there is.

The cure is to toss the coin for the whole health centre. Everybody at one
centre gets the same care, and centres differ.[^1] A group that shares
one toss is a **cluster**, and the design is a **cluster randomised
trial**. It can also be a village, a school or a ward.

## Chance decided for 32 centres

Somebody has tried this in Kumasi, a city in Ghana. These are real patients,
757 adults of 40 and older with high blood pressure that was
not under control.[^2] Chance put their 32
health centres into two groups of 16.

- **Insurance.** Health insurance for a year, and a nurse who took the pressure
  every three months and sent high readings towards a doctor.
- **Insurance and nurses.** The same insurance, and nurses trained to treat.
  They gave advice, tablets they could start and adjust, a visit every month, and the
  blood pressure medicines free.

The question was how far the upper number of the blood pressure, the
**systolic** pressure, fell in a year, in millimetres of mercury (mm Hg). For
115 patients there is no reading at 12 months. Our
sums use the 641 with both a first and a last one.

{{% lectures/code %}}

``` r
ghana <- read.csv("../../data/ghana.csv") # a real trial
# fall in upper blood pressure over 12 months, mm Hg
ghana$fall <- ghana$sbp_0 - ghana$sbp_12
done <- ghana[!is.na(ghana$fall), ]
c(enrolled = nrow(ghana), with_both_readings = nrow(done))
```

              enrolled with_both_readings 
                   757                641 

``` r
table(ghana$arm[!duplicated(ghana$centre)]) # centres
```

    insurance    nurses 
           16        16 

``` r
table(ghana$arm)                            # patients
```

    insurance    nurses 
          389       368 

``` r
mean(ghana$sbp_0, na.rm = TRUE)
```

    [1] 155.8709

{{% /lectures/code %}}

## One number for each centre

The coin was tossed for centres, so begin with centres. Take the average fall
of each one.

<figure id="fig-centres">
<img src="figures/fig-centres-1.svg" alt="Two rows of 16 dots, the average fall in systolic pressure of each health centre. With insurance only the dots run from about 7 to 27 mm Hg, with a mean line near 17. With insurance and nurses they run from about 13 to 28, with a mean line near 20." loading="lazy">
<figcaption>Figure 1: Each dot is a real health centre in Ghana. Centres with the same care differ a lot, and the two groups overlap.</figcaption>
</figure>

The upright lines in <a href="#fig-centres" class="quarto-xref">Figure 1</a> are the group averages, and the nurse centres
sit a little further right.

{{% lectures/walkthrough id="1" %}}
How much more did the pressure fall with nurses?
<!--slot-->

1.  Give each centre one number, the average fall of its patients. For the first
    centre in the file, with 19 patients, that is

    16.9 mm Hg

2.  Average the 16 numbers in each group, and subtract.

    19.52 − 16.66 ≈ 2.9

3.  Work out how far this difference might wander in another run of the trial.
    This is its **standard error**, built from how much the centres of one group
    differ.

    1.9 mm Hg

4.  Reach about two standard errors to each side.

    2.9 ± 2.05 × 1.90

{{% lectures/result %}}

Pressure fell 2.9 mm Hg more in the nurse centres. Plausible values
run from −1.0 to 6.8 mm Hg.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(\bar{y}_1, \bar{y}_0\) the averages of the centre numbers, \(s_1, s_0\)
their standard deviations and \(k\) centres in each group:

$$SE = \sqrt{\frac{s_1^2}{k} + \frac{s_0^2}{k}}$$

$$(\bar{y}_1 - \bar{y}_0) \pm t \times SE$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# difference, its 95% interval and p, from a t test
result <- function(test) {
  e <- unname(test$estimate)
  round(c(more = e[1] - e[2], low = test$conf.int[1],
          high = test$conf.int[2], p = test$p.value), 2)
}
```

``` r
by_centre <- t.test(nurses, usual)
result(by_centre)
```

     more   low  high     p 
     2.87 -1.03  6.77  0.14 

``` r
round(c(sd_nurses = sd(nurses), sd_insurance = sd(usual),
        standard_error = by_centre$stderr), 2)
```

         sd_nurses   sd_insurance standard_error 
              4.27           6.28           1.90 

``` r
qt(0.975, unname(by_centre$parameter)) # the "about two"
```

    [1] 2.053926

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That range is a **95% confidence interval**. If the nurse care made no
difference at all, a gap this large, either way, would turn up in about
14 trials in 100
(p = 0.14). That does not show that nurses do nothing,
since these centres cannot settle it. The sum assumes that one centre tells nothing
about another, and that centre averages are roughly bell-shaped.

{{% lectures/code %}}

``` r
centre <- aggregate(fall ~ centre + arm, data = done, FUN = mean)
size <- table(done$centre)[as.character(centre$centre)]
centre$patients <- as.vector(size)
usual <- centre$fall[centre$arm == "insurance"]
nurses <- centre$fall[centre$arm == "nurses"]
round(c(insurance = mean(usual), nurses = mean(nurses)), 2)
```

    insurance    nurses 
        16.66     19.52 

``` r
library(ggplot2)
kinds <- c("Insurance\nonly", "Insurance\nand nurses")
centre$care <- factor(centre$arm, labels = kinds)
middle <- aggregate(fall ~ care, data = centre, FUN = mean)
set.seed(4) # scatter the dots the same way every time
ggplot(centre, aes(fall, care)) +
  geom_point(aes(shape = care, colour = care), size = 2.6,
    position = position_jitter(height = 0.16, width = 0)) +
  geom_errorbar(data = middle, aes(xmin = fall, xmax = fall),
                width = 0.6, linewidth = 1) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_x_continuous(limits = c(0, 30)) +
  labs(x = "Average fall in pressure (mm Hg)", y = NULL) +
  theme(legend.position = "none")
```

{{% lectures/then %}}
How much more did the pressure fall with nurses?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Count patients, and you grow too sure

"Why only 32 numbers?" says the doctor. "We have 641
patients." So compare the patients directly, as if each had been given a coin
of their own.

<figure id="fig-counting">
<img src="figures/fig-counting-1.svg" alt="Two estimates with intervals, for the extra fall in pressure with nurses. One number per centre: 2.9, from -1.0 to 6.8, crossing zero. Patients one by one: 3.0, from 0.1 to 5.9, just clear of zero." loading="lazy">
<figcaption>Figure 2: The same patients, two sums. Counting them one by one gives a narrower interval, which no longer reaches zero.</figcaption>
</figure>

The difference hardly moves. The interval shrinks to
0.1 to 5.9, and p
drops to 0.04 (<a href="#fig-counting" class="quarto-xref">Figure 2</a>). Somebody could now
announce a success, having learnt nothing new.

The pretence is that patients are strangers. Those of one centre share nurses,
a queue and a neighbourhood. How alike that makes them is the **intracluster
correlation**, as in [Thirty Villages](/lectures/community-epidemiology/survey/). It
is 0 if neighbours are no more alike than others given the same care, and 1 if
they are copies.

{{% lectures/walkthrough id="2" %}}
What are these patients worth?
<!--slot-->

1.  Share the patients out over the centres.

    641 / 32 = 20.0 a centre

2.  The intracluster correlation of the fall is 0.035. Each further
    patient of a centre partly repeats the others. The factor this costs is the
    **design effect**.

    1 + 19.0 × 0.035 = 1.67

3.  Divide the patients by it.

    641 / 1.67 ≈ 380

{{% lectures/result %}}

Our 641 patients tell us about as much as
380 patients each given their own coin.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{design effect} = 1 + (m - 1)\,\rho$$

\(m\) is the number of patients in a centre, \(\rho\) (rho) the intracluster
correlation.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
fit <- anova(lm(fall ~ arm + factor(centre), data = done))
between <- fit[2, "Mean Sq"] # centres with the same care
within <- fit[3, "Mean Sq"]  # patients of the same centre
in_arm <- tapply(centre$patients, centre$arm, sum)
squares <- tapply(centre$patients^2, centre$arm, sum)
m0 <- (nrow(done) - sum(squares / in_arm)) / (32 - 2)
icc <- (between - within) / (between + (m0 - 1) * within)
m <- nrow(done) / 32          # patients per centre
deff <- 1 + (m - 1) * icc     # design effect
c(icc = icc, per_centre = m, design_effect = deff,
  worth = nrow(done) / deff)
```

              icc    per_centre design_effect         worth 
       0.03542655   20.03125000    1.67421144  382.86681436 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A correlation of 0.035 looks close to nothing, but each extra patient
in a centre adds to its cost. When the coin was tossed for centres, the sum has
to start from centres.

{{% lectures/deeper %}}
The formal version, and how to report it
<!--slot-->

The intracluster correlation here comes from an analysis of variance of each
patient's fall, with the group and the centre. \(B\) is the mean square between
centres of the same group, \(W\) the mean square within centres, and \(m_0\) an
average centre size corrected for unequal sizes:

$$\hat\rho = \frac{B - W}{B + (m_0 - 1)\,W}$$

For systolic pressure the authors report a correlation of 0.04. Ours, for the
fall, is itself uncertain: roughly 0.005 to
0.10 (95% confidence interval). Within each group the 16
averages show no clear departure from a bell shape, and a test that uses only
their order gives much the same answer
(p = 0.16).

The centre summary weighs every centre alike, which is reasonable when the
centres enrol similar numbers, here 14 to
26 patients with both readings. Its assumptions are
random allocation of whole centres, independent centres, and centre averages
close enough to normal. Welch's version of the t test, used here, does not ask
the two groups to spread alike. The planners in Ghana assumed a standard
deviation of 15 mm Hg and an intracluster correlation of 0.06, and arrived at
16 centres a group. The plan further down takes the spread of the falls in
their data, which is larger, and so asks for more. There is a reporting
guideline for trials of this kind.[^3] A sentence for our sum:

> In a cluster randomised trial (16 health centres per arm;
> 757 patients, 641 with both readings), the
> mean fall in systolic pressure, analysed as one mean per centre, was
> 19.5 mm Hg with nurse-led care plus insurance and
> 16.7 mm Hg with insurance alone (difference
> 2.9, 95% CI −1.0 to 6.8;
> intracluster correlation of the fall 0.035).

{{% lectures/code %}}

``` r
ratio <- between / within
low <- ratio / qf(0.975, 30, fit[3, "Df"])
high <- ratio * qf(0.975, fit[3, "Df"], 30)
icc_range <- (c(low, high) - 1) / (c(low, high) + m0 - 1)
round(icc_range, 3)
```

    [1] 0.005 0.096

``` r
# is each group of centre averages roughly bell-shaped?
round(c(shapiro.test(usual)$p.value,
        shapiro.test(nurses)$p.value), 2)
```

    [1] 0.59 0.21

``` r
# a test that uses only the order of the centres
round(wilcox.test(nurses, usual)$p.value, 2)
```

    [1] 0.16

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
by_patient <- t.test(
  done$fall[done$arm == "nurses"],
  done$fall[done$arm == "insurance"])
result(by_patient)
```

    more  low high    p 
    3.01 0.11 5.91 0.04 

``` r
rows <- c("Patients,\none by one", "One number\nper centre")
two <- rbind(result(by_patient), result(by_centre))
two <- data.frame(how = factor(rows, levels = rows), two)
ggplot(two, aes(more, how)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.25,
                linewidth = 0.9, colour = "#0f7981") +
  geom_point(size = 3) +
  scale_x_continuous(limits = c(-2, 8), breaks = seq(-2, 8, 2)) +
  labs(x = "Extra fall with nurses (mm Hg)", y = NULL)
```

{{% lectures/then %}}
What are these patients worth?
{{% /lectures/then %}}
{{% lectures/then %}}
The formal version, and how to report it
{{% /lectures/then %}}
{{% /lectures/code %}}

## The authors found a little more

The researchers who ran the trial report 3.6 mm Hg in favour of the nurses,
with a 95% confidence interval from 0.5 to 6.1, clear of zero.

{{% lectures/table %}}
<div class="table-scroll">

| Analysis                            | Extra fall | 95% interval |
|:------------------------------------|-----------:|-------------:|
| Ours, patient by patient (too sure) |        3.0 |   0.1 to 5.9 |
| Ours, one number a centre           |        2.9 |  -1.0 to 6.8 |
| Authors, plain averages             |        2.9 |  -1.0 to 6.9 |
| Authors, planned model              |        3.6 |   0.5 to 6.1 |

</div>
<!--slot-->
Extra fall in systolic pressure with nurses, mm Hg.
{{% /lectures/table %}}

Their plain comparison of averages matches ours. The 3.6 comes from the
analysis they had planned, a
[mixed model](/lectures/psychological-statistics/mixed/) that uses all three visits
(start, 6 and 12 months), keeps patients who missed one, and lets centres
stand higher or lower. The two sums assume different things. Theirs was chosen
beforehand, they report, so it is the trial's answer, although its distance
from zero depends on choices inside the model.

Two other findings of theirs temper the news. Pressure was under control at 12
months in 55 in 100 patients with nurses and 50 without, a gap that could well
be chance (95% confidence interval from 2 points worse to 12 better). And at
24 months the groups were about level, with 139.6 mm Hg under nurses and 137.9
without.

{{% lectures/deeper %}}
What a model lets centres differ in
<!--slot-->

We refitted the question in four ways. The last two use every reading of every
patient.

{{% lectures/table %}}
<div class="table-scroll">

| Model                               | Extra fall | 95% interval |
|:------------------------------------|-----------:|-------------:|
| Falls; centres differ               |        2.9 |  -1.0 to 6.9 |
| Also same starting pressure         |        2.2 |  -1.8 to 6.1 |
| All visits; centres differ in level |        3.1 |   0.2 to 5.9 |
| All visits; in level and in change  |        3.1 |  -0.6 to 6.8 |

</div>
<!--slot-->
Our mixed models, mm Hg.
{{% /lectures/table %}}

The third model is the nearest to what the paper describes, and its standard
error, 1.46, is close to the printed 1.47. The fourth
also lets each centre have its own course over the year. The estimate stays,
the standard error grows to 1.84, and the interval takes
in zero. Their software and settings differ from ours, so we cannot say what
their model would do with such a term. In general, a trial with repeated
visits should let the centres differ in their change, not only in their level.

Their estimated values also differ from their measured ones. The estimated fall
at 6 months is exactly half of that at 12, as a straight line through time
would give, although the measured pressures fell mostly in the first half year.

{{% lectures/code %}}

``` r
library(lme4)
effect <- function(model, term) {
  x <- coef(summary(model))[term, ]
  reach <- qt(0.975, x[["df"]]) * x[["Std. Error"]]
  c(more = x[["Estimate"]], low = x[["Estimate"]] - reach,
    high = x[["Estimate"]] + reach, se = x[["Std. Error"]])
}
change <- lmerTest::lmer(fall ~ arm + (1 | centre), data = done)
# the same question, allowing for where each patient started
start <- lmerTest::lmer(sbp_12 ~ sbp_0 + arm + (1 | centre),
                        data = done)
long <- reshape(
  ghana[c("person", "centre", "arm", "sbp_0", "sbp_6", "sbp_12")],
  direction = "long", varying = c("sbp_0", "sbp_6", "sbp_12"),
  v.names = "sbp", timevar = "month", times = c("0", "6", "12"),
  idvar = "person")
long$month <- factor(long$month, levels = c("0", "6", "12"))
level <- lmerTest::lmer(
  sbp ~ month * arm + (1 | centre) + (1 | person), data = long)
drift <- lmerTest::lmer(
  sbp ~ month * arm + (1 | centre) + (1 | centre:month) +
    (1 | person), data = long)
models <- rbind(
  effect(change, "armnurses"),
  -effect(start, "armnurses")[c(1, 3, 2, 4)],
  -effect(level, "month12:armnurses")[c(1, 3, 2, 4)],
  -effect(drift, "month12:armnurses")[c(1, 3, 2, 4)])
models[, "se"] <- abs(models[, "se"])
round(models, 2)
```

         more   low high   se
    [1,] 2.95 -0.97 6.87 1.92
    [2,] 2.15 -1.79 6.10 1.93
    [3,] 3.07  0.20 5.93 1.46
    [4,] 3.07 -0.61 6.76 1.84

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# typed from the paper of the trial, which did these sums
authors_plain <- c(more = 2.9, low = -1.0, high = 6.9)
authors_model <- c(more = 3.6, low = 0.5, high = 6.1)
```

{{% lectures/then %}}
What a model lets centres differ in
{{% /lectures/then %}}
{{% /lectures/code %}}

## Some did not come back

The last reading is missing for 12
in 100 patients of the nurse group and
18 in 100 of the
other. If those who vanished differ from those who came, every sum above can be
off. So suppose, harshly, that the missing patients of the nurse centres did
not improve at all, and the other missing ones improved like their group. The
difference shrinks from 2.9 to 0.6 mm Hg. The authors
tried a similarly severe supposition, and their interval then included zero.

{{% lectures/code %}}

``` r
lost <- tapply(is.na(ghana$sbp_12), ghana$arm, sum)
enrolled <- table(ghana$arm)
rbind(lost = lost, enrolled = enrolled,
      percent = round(100 * lost / enrolled))
```

             insurance nurses
    lost            70     45
    enrolled       389    368
    percent         18     12

``` r
# a harsh guess: the missing in nurse centres did not fall at all,
# the missing elsewhere fell like their neighbours
harsh <- ghana[!is.na(ghana$sbp_0), ]
gone <- is.na(harsh$sbp_12)
harsh$fall[gone & harsh$arm == "nurses"] <- 0
harsh$fall[gone & harsh$arm == "insurance"] <-
  mean(done$fall[done$arm == "insurance"])
again <- aggregate(fall ~ centre + arm, data = harsh, FUN = mean)
left <- -diff(rev(tapply(again$fall, again$arm, mean)))
left <- unname(left)
left
```

    [1] 0.606029

{{% /lectures/code %}}

## What the coin cannot tell us

Pressure fell 16.7 mm Hg with insurance alone and
19.5 with nurses too. Some of both would probably have
happened anyway. People joined because their pressure was high, and an
unusually high reading tends to be lower next time, which is
[regression to the mean](/lectures/community-epidemiology/evaluation/). Insurance and the
visits may have added to it. With no group that got nothing, the trial cannot
tell these apart. Nor can it split the package into nurse, monthly visit and
free medicine.

The coin also does not choose who joins, and staff and patients knew what kind
of centre they were in. The nurse group started with a higher pressure
(157 against
155 mm Hg), by
chance or by who was invited, and so had more room to fall. Allow for that, and
our difference is 2.2 mm Hg (95% confidence interval
−1.8 to 6.1).

These are also centres in one Ghanaian city, where nurses did not yet have the
general right to prescribe these medicines. Whether the result would hold in
our district is
[a separate question](/lectures/community-epidemiology/generalizability/).

{{% lectures/deeper %}}
Small print from a real trial
<!--slot-->

The authors paired centres by town or countryside, drew lots within each pair,
and started 8 centres at a time. The public file does not give the pairs, so
our sums ignore them.

The file does mark each centre as town or countryside. It puts
9 of the 16 insurance centres and
5 of the 16 nurse centres in town, although the paper
reports half and half in both groups. We cannot settle this from outside.
Allowing for town or countryside changes our difference only a little, to
3.2 mm Hg.

Two more things a careful reader may notice. The printed interval of the main
result, 0.5 to 6.1, does not have 3.6 in its middle; we quote it as printed.
And the trial was entered in a public register after the first patients had
joined, though before any analysis, as the authors say themselves.

{{% lectures/code %}}

``` r
one <- ghana[!duplicated(ghana$centre), ]
towns <- table(one$arm, town = one$urban)
towns
```

               town
                 0  1
      insurance  7  9
      nurses    11  5

``` r
town <- lmerTest::lmer(fall ~ arm + urban + (1 | centre),
                       data = done)
round(effect(town, "armnurses"), 1)
```

    more  low high   se 
     3.2 -0.8  7.3  2.0 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
round(tapply(ghana$age, ghana$arm, mean, na.rm = TRUE), 1)
```

    insurance    nurses 
         56.9      59.2 

``` r
round(tapply(ghana$sbp_0, ghana$arm, mean, na.rm = TRUE), 1)
```

    insurance    nurses 
        154.9     156.9 

``` r
model <- lmerTest::lmer(sbp_12 ~ sbp_0 + arm + (1 | centre),
                        data = done)
adjusted <- coef(summary(model))["armnurses", ]
allow <- -adjusted[["Estimate"]]
reach <- qt(0.975, adjusted[["df"]]) * adjusted[["Std. Error"]]
round(c(more = allow, low = allow - reach,
        high = allow + reach), 1)
```

    more  low high 
     2.2 -1.8  6.1 

{{% lectures/then %}}
Small print from a real trial
{{% /lectures/then %}}
{{% /lectures/code %}}

## Whose yes do you need?

A patient cannot draw their own lot here, because the centre already has one.
The Ottawa Statement, a guide to the ethics of such trials, says that the head
of a centre may agree for the centre to take part, but that this is not the
patient's consent.[^4] Where consent is needed, ask before the lots are
drawn if possible, otherwise as soon as can be. Consult the community, and do
not take from the comparison centres any care they would otherwise have had. In
Ghana all patients gave informed consent.

## Eight centres are not many

"We have eight puskesmas," says the health officer. "Can we run it with four in
each group?" Nobody has measured the spread or the intracluster correlation in
our district, so we take both from Ghana, which is a guess.

{{% lectures/walkthrough id="3" %}}
How many centres would our trial need?
<!--slot-->

1.  Say what is worth finding, which is a fall 5 mm Hg larger, with an 80 in 100
    chance of getting p below 0.05. With a coin for each patient, and Ghana's
    spread of 18.7 mm Hg, this takes

    219 patients in each group

2.  Multiply by the design effect for 20 patients a centre.

    219 × 1.67 = 366

3.  Turn patients into centres, round up, and add one because few centres are
    rough to work with.

    366 / 20 = 18.3, so
    20 centres

{{% lectures/result %}}

We would need about 20 centres in each group,
40 in all. The district has 8.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$n = \frac{2\,(1.96 + 0.84)^2\, s^2}{d^2}$$

$$k = \frac{n \times (1 + (m - 1)\,\rho)}{m} + 1$$

\(n\) patients per group without clusters, \(s\) the spread, \(d\) the
difference worth finding, \(m\) patients a centre, \(k\) centres per group.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# how much falls differ within one group
spread_fall <- sqrt(sum(fit[2:3, "Sum Sq"]) / sum(fit[2:3, "Df"]))
z <- qnorm(0.975) + qnorm(0.80)
# patients per group if each had a coin of their own
alone <- 2 * (z * spread_fall / 5)^2
planned <- 1 + (20 - 1) * icc
c(spread = spread_fall, alone = alone, design_effect = planned,
  clustered = alone * planned, centres = alone * planned / 20)
```

           spread         alone design_effect     clustered       centres 
        18.666923    218.797882      1.673104    366.071690     18.303584 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The obvious way out is to have each nurse enrol more patients, and <a href="#fig-size" class="quarto-xref">Figure 3</a>
shows how little that buys.

<figure id="fig-size">
<img src="figures/fig-size-1.svg" alt="Three curves of the chance of finding the difference against patients per centre, from 5 to 200. With 4 centres in each group the curve flattens below 45 in 100. With 10 it levels off at about 80 to 85. With 20 it passes 80 near 20 patients and nears 100." loading="lazy">
<figcaption>Figure 3: The chance of finding a true difference of 5 mm Hg. More patients a centre soon stop helping; more centres help.</figcaption>
</figure>
{{% lectures/keynumber %}}
40 in 100
<!--slot-->

is about the best chance that 4 centres against 4 have of finding a true
difference of 5 mm Hg, even with endless patients, if our centres are like
Ghana's.

{{% /lectures/keynumber %}}

The correlation is a rough estimate, and
across its plausible values the answer runs from 13 to
32 centres a group. All are far more than 4. The district would need
neighbours to join, a bigger difference to look for, or another design. Since
some patients will not return, it would also have to enrol more than the sum
says.

{{% lectures/code %}}

``` r
power <- function(k, m, d = 5) {
  se <- sqrt(2 * spread_fall^2 * (1 + (m - 1) * icc) / (k * m))
  edge <- qt(0.975, 2 * k - 2)
  pt(edge, 2 * k - 2, ncp = d / se, lower.tail = FALSE) +
    pt(-edge, 2 * k - 2, ncp = d / se)
}
sizes <- expand.grid(m = 5:200, k = c(20, 10, 4))
sizes$chance <- 100 * mapply(power, sizes$k, sizes$m)
sizes$trial <- factor(paste(sizes$k, "+", sizes$k, "centres"))
names_at <- data.frame(
  m = 200, chance = 100 * mapply(power, c(20, 10, 4), 200) - 8,
  label = paste(c(20, 10, 4), "+", c(20, 10, 4), "centres"))
ggplot(sizes, aes(m, chance)) +
  geom_hline(yintercept = 80, linetype = "dotted") +
  geom_line(aes(group = trial), linewidth = 0.9,
            colour = "#0f7981") +
  geom_text(data = names_at, aes(label = label), hjust = 1) +
  scale_y_continuous(limits = c(0, 100),
                     breaks = seq(0, 100, 20)) +
  labs(x = "Patients per centre", y = "Chance of finding it (%)")
```

``` r
# centres per group at the two ends of the correlation's interval
range_k <- ceiling(alone * (1 + 19 * icc_range) / 20) + 1
range_k
```

    [1] 13 32

{{% /lectures/code %}}

## Everybody gets it, in turns

If the office can train only a few nurses at a time, start with every
centre on the usual care, switch two more every few months, in an order drawn
by chance, and measure every centre in every period. This is a **stepped
wedge**, named for the shape in <a href="#fig-wedge" class="quarto-xref">Figure 4</a>.[^5]

<figure id="fig-wedge">
<img src="figures/fig-wedge-1.svg" alt="A grid of 8 health centres by 5 periods. In period 1 all have usual care. In each later period two more centres switch to new care, so that the new tiles form a staircase, and in period 5 all 8 have new care." loading="lazy">
<figcaption>Figure 4: A plan for the 8 puskesmas of our simulated district, with no data in it. Chance sets the order in which they switch.</figcaption>
</figure>

Nobody is left out, which makes it easier to accept, but it takes much longer.
Anything else that changes as the months pass, such as a new supply of
medicines, travels with the new care, and the analysis has to pull the two
apart. It also still has only 8 centres.

{{% lectures/takeaway %}}

In Ghana, nurse-led care lowered the upper pressure by 2.9 mm Hg
more on our simple sum (95% interval −1.0 to 6.8) and
by 3.6 on the authors' planned analysis. To find a fall 5 mm Hg larger in our
district we would need about 40 centres, and we have 8.

{{% /lectures/takeaway %}}

Nothing in that trial tested kader visits, and the officer's order for them
stays unsigned.

{{% lectures/code %}}

``` r
set.seed(2025) # the lot that sets the order
switch_in <- sample(rep(2:5, each = 2))
plan <- expand.grid(centre = 1:8, period = 1:5)
plan$care <- ifelse(plan$period >= switch_in[plan$centre],
                    "new", "usual")
first_to_switch <- order(switch_in)
ggplot(plan, aes(period,
                 factor(centre, levels = rev(first_to_switch)))) +
  geom_tile(aes(fill = care), colour = "white", linewidth = 1.5) +
  geom_text(data = subset(plan, care == "new"), aes(label = care),
            colour = "white") +
  scale_fill_manual(
    values = c(new = "#0f7981", usual = "#dadbdb")) +
  labs(x = "Period (grey: usual care)", y = "Puskesmas") +
  theme(legend.position = "none",
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

[^1]: Killip, S., Mahfoud, Z., & Pearce, K. (2004). What is an
    intracluster correlation coefficient? Crucial concepts for primary care
    researchers. *Annals of Family Medicine*, 2(3), 204-208.
    <https://doi.org/10.1370/afm.141>

[^2]: Ogedegbe, G., Plange-Rhule, J., Gyamfi, J., and others (2018). Health
    insurance coverage with or without a nurse-led task shifting strategy for
    hypertension control: A pragmatic cluster randomized trial in Ghana. *PLOS
    Medicine*, 15(5), e1002561. <https://doi.org/10.1371/journal.pmed.1002561>.
    The authors' data are free to use (CC0):
    <https://zenodo.org/records/4949370>.

[^3]: Campbell, M. K., Piaggio, G., Elbourne, D. R., & Altman, D. G.
    (2012). Consort 2010 statement: extension to cluster randomised trials.
    *BMJ*, 345, e5661. <https://doi.org/10.1136/bmj.e5661>

[^4]: Weijer, C., Grimshaw, J. M., Eccles, M. P., and others (2012). The
    Ottawa Statement on the ethical design and conduct of cluster randomized
    trials. *PLoS Medicine*, 9(11), e1001346.
    <https://doi.org/10.1371/journal.pmed.1001346>

[^5]: Hemming, K., Haines, T. P., Chilton, P. J., Girling, A. J., &
    Lilford, R. J. (2015). The stepped wedge cluster randomised trial:
    rationale, design, analysis, and reporting. *BMJ*, 350, h391.
    <https://doi.org/10.1136/bmj.h391>
