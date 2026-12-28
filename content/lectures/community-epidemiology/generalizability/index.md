---
title: Will It Work Here?
description: >-
  One number from the United States fits Indonesia quite well once we allow for
  age. Another, from the same survey, is hopelessly wrong. How to tell which
  will travel.
date: 2025-05-17T00:00:00.000Z
weight: 200
tags:
  - epidemiology
  - generalizability
  - r
math: true
aliases:
  - /lectures/comm-epid/generalizability/
  - /lectures/comm-epid/generalizability/slide/
params:
  kind: lecture
---


The health officer puts a printed page on your desk. "The district meeting is
on Thursday," says the officer, "and our one page needs a figure for high blood
pressure. This has one." The figures on it are from the United States.

"For Americans," says the doctor. "It was true over there. Is it true in our
district?"

The district is our
[invented one](/lectures/community-epidemiology/population/) in Indonesia. The officer also remembers a capital's
[smoke-free rule](/lectures/community-epidemiology/evaluation/) and a trial of
[nurses in Ghana](/lectures/community-epidemiology/trial/). Our district cannot
settle what carries over, so the evidence here comes from real people elsewhere.

## Right for them, and right for us

The figure comes from a large health examination survey of US adults in 2017
and 2018.[^1] A person counts as having **hypertension**, the medical name
for high blood pressure, with a measured pressure of 140/90 mm Hg or higher
(millimetres of mercury), or if they were ever told that they have it, or take
drugs for it. Of adults of 20 and over, 40.6%
had it.

Whether this is right for the people the study drew from, US adults of those
years, is a matter of **internal validity**. Whether it also holds for other
people is **external validity**. The people we want to speak about, our
[target population](/lectures/community-epidemiology/population/), are not Americans.

A figure can do well on the first question and badly on the second. Copying this one into the plan would ignore that hypertension rises with age, and the two
countries are not equally old.

<figure id="fig-ages">
<img src="figures/fig-ages-1.svg" alt="Two panels by age from the 20s to 80 and over. Above, the share of adults at each age: Indonesia has more people in their 20s to 40s, the US more from 50 upwards. Below, the share of US adults with hypertension rises steadily from about one in ten in the 20s to about eight in ten at 80 and over." loading="lazy">
<figcaption>Figure 1: Indonesia has more young adults than the US, and in the US hypertension climbs steeply with age.</figcaption>
</figure>

<a href="#fig-ages" class="quarto-xref">Figure 1</a> shows both. Hypertension is common in old age, and Indonesia has fewer
old people.

{{% lectures/code %}}

``` r
# US adults examined in 2017 and 2018 (NHANES)
bp <- read.csv("../../data/bp.csv")
bp <- bp[bp$age >= 20 & !is.na(bp$sbp), ]
bp$measured <- with(bp, sbp >= 140 | (!is.na(dbp) & dbp >= 90))
bp$high <- with(bp, measured | told %in% 1 | treated %in% 1)
# told by a health worker, or taking drugs for it
bp$diagnosed <- bp$told %in% 1 | bp$treated %in% 1
weighted.mean(bp$high, bp$weight)
```

    [1] 0.4061538

``` r
# people of Indonesia in 2023, World Bank
pop <- read.csv("../../data/population.csv")
idn <- pop[pop$country == "IDN" & pop$age >= 20, ]
decade <- function(age) {
  cut(age, c(seq(20, 80, 10), Inf), right = FALSE,
      labels = c(paste0(seq(20, 70, 10), "s"), "80+"))
}
mix_us10 <- tapply(bp$weight, decade(bp$age), sum)
mix_us10 <- 100 * mix_us10 / sum(mix_us10)
mix_idn10 <- tapply(idn$people, decade(idn$age), sum)
mix_idn10 <- 100 * mix_idn10 / sum(mix_idn10)
rate10 <- 100 * tapply(bp$weight * bp$high, decade(bp$age), sum) /
  tapply(bp$weight, decade(bp$age), sum)
round(rbind(mix_us10, mix_idn10, rate10))
```

              20s 30s 40s 50s 60s 70s 80+
    mix_us10   18  17  16  19  16   9   4
    mix_idn10  23  22  21  17  11   5   2
    rate10     10  23  31  51  62  75  79

``` r
library(ggplot2)
panels <- c("Of 100 adults, how many are this age",
            "Of 100 US adults this age, with hypertension")
ages <- factor(names(mix_us10), names(mix_us10))
both <- data.frame(
  age = ages,
  value = c(mix_us10, mix_idn10, rate10),
  who = rep(c("US", "Indonesia", "US"), each = 7),
  panel = factor(rep(panels[c(1, 1, 2)], each = 7), panels))
ggplot(both, aes(age, value, colour = who, group = who)) +
  geom_line(aes(linetype = who), linewidth = 1) +
  geom_point(aes(shape = who), size = 2.5) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c(Indonesia = "#8a4b00",
                                 US = "#0f7981")) +
  expand_limits(y = 0) +
  labs(x = "Age", y = NULL, colour = NULL, shape = NULL,
       linetype = NULL)
```

{{% /lectures/code %}}

## Give the Americans Indonesia's ages

Suppose US adults had Indonesia's ages and kept their own risk at each age. As
in
[Old Is Not Sick](/lectures/community-epidemiology/standardisation/), we lend one country the
other's people.

{{% lectures/walkthrough id="1" %}}
What would US adults show with Indonesia's ages?
<!--slot-->

1.  US adults aged 20 to 39, 40 to 59, and 60 or more: of 100 in each group,
    this many have hypertension.

    16.7, 41.8, 68.4

2.  Of 100 US adults, this many are in each group. Multiply by the figures
    above, divide by 100, add up.

    35.8, 34.8, 29.3

    6.0 + 14.5 + 20.1 = 40.6

3.  Of 100 Indonesian adults, fewer are old.

    45.6, 37.7, 16.7

4.  Keep the US figures and use these people.

    7.6 + 15.8 + 11.4 = 34.8

{{% lectures/result %}}

With Indonesia's ages, the US figure falls from 40.6%
to 34.8%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
three <- function(age) {
  cut(age, c(20, 40, 60, Inf), right = FALSE,
      labels = c("20 to 39", "40 to 59", "60 and over"))
}
rate <- 100 * tapply(bp$weight * bp$high, three(bp$age), sum) /
  tapply(bp$weight, three(bp$age), sum)
mix_us <- 100 * tapply(bp$weight, three(bp$age), sum) /
  sum(bp$weight)
mix_idn <- 100 * tapply(idn$people, three(idn$age), sum) /
  sum(idn$people)
round(rbind(rate, mix_us, mix_idn), 1)
```

            20 to 39 40 to 59 60 and over
    rate        16.7     41.8        68.4
    mix_us      35.8     34.8        29.3
    mix_idn     45.6     37.7        16.7

``` r
c(us = sum(mix_us * rate) / 100, lent = sum(mix_idn * rate) / 100)
```

          us     lent 
    40.61538 34.77864 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Wide groups still hide age inside them. So we use groups of five years, men and
women apart, and let each American count for more or less until the sample has
Indonesia's mix. This is **reweighting**.

It gives 33.6%, with plausible values from
30.3 to 36.9% (a 95%
confidence interval, which covers only the chance of who was examined).

Indonesia's own national survey of 2023 found 31.6% among
adults of 18 and over.[^2] A gap of
9 points has shrunk to
2.

The officer looks pleased. "Allow for age, and American figures work here." One
success is too few to show that.

{{% lectures/deeper %}}
The reweighting, checked
<!--slot-->

Other fair choices give nearly the same answer. Matching age alone gives
33.6%. Taking adults from 18, as the
Indonesian survey does, gives 32.4%.

Of 5,265 adults of 20 and over in the file,
266 had no blood pressure reading and are left out. If
they differ from the others, no reweighting by age and sex will tell.

For diagnosis, no choice of ages would have helped. In every five-year age group
of US adults with hypertension, at least 65 in 100 had
been diagnosed.

The intervals allow for the sampling of areas in the US survey, by the method
of [Thirty Villages](/lectures/community-epidemiology/survey/) (linearisation). They treat
Indonesia's mix of ages as exact, and they say nothing about how Indonesia
differs from the US. The interval printed with the Indonesian figure itself is
narrow, 31.4 to 31.8%, because that survey was very large.

{{% lectures/code %}}

``` r
# age only, not sex
ages_only <- tapply(idn$people, idn$age, sum) / sum(idn$people)
group <- sub(".* ", "", bp$cell)
now <- tapply(bp$weight, group, sum) / sum(bp$weight)
w_age <- bp$weight * as.vector(ages_only[group] / now[group])
# adults of 18 and over: 18 and 19 are two fifths of 15 to 19
all18 <- read.csv("../../data/bp.csv")
all18 <- all18[!is.na(all18$sbp), ]
all18$high <- with(all18, sbp >= 140 |
  (!is.na(dbp) & dbp >= 90) | told %in% 1 | treated %in% 1)
starts18 <- c(18, seq(20, 80, 5))
all18$cell <- paste(all18$sex, cut(all18$age, c(starts18, Inf),
  right = FALSE, labels = starts18))
idn18 <- pop[pop$country == "IDN" & pop$age >= 15, ]
idn18$people[idn18$age == 15] <-
  idn18$people[idn18$age == 15] * 2 / 5
idn18$age[idn18$age == 15] <- 18
target18 <- idn18$people / sum(idn18$people)
names(target18) <- paste(idn18$sex, idn18$age)
mine18 <- tapply(all18$weight, all18$cell, sum) /
  sum(all18$weight)
w18 <- all18$weight *
  as.vector(target18[all18$cell] / mine18[all18$cell])
adults <- read.csv("../../data/bp.csv")
adults <- adults[adults$age >= 20, ]
# share diagnosed in each five-year age group of US adults
five <- cut(bp$age, c(seq(20, 80, 5), Inf), right = FALSE)
by_age <- tapply(bp$weight * (bp$high & bp$diagnosed), five,
                 sum) / tapply(bp$weight * bp$high, five, sum)
round(100 * range(by_age))
```

    [1] 65 93

``` r
c(age_only = weighted.mean(bp$high, w_age),
  from_18 = weighted.mean(all18$high, w18),
  no_reading = sum(is.na(adults$sbp)), adults = nrow(adults))
```

        age_only      from_18   no_reading       adults 
       0.3357515    0.3236407  266.0000000 5265.0000000 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
starts <- seq(20, 80, 5)
bp$cell <- paste(bp$sex, cut(bp$age, c(starts, Inf),
                             right = FALSE, labels = starts))
# the share of each sex and age among Indonesian adults
target <- idn$people / sum(idn$people)
names(target) <- paste(idn$sex, idn$age)
mine <- tapply(bp$weight, bp$cell, sum) / sum(bp$weight)
bp$weight_idn <- bp$weight *
  as.vector(target[bp$cell] / mine[bp$cell])
weighted.mean(bp$high, bp$weight_idn)
```

    [1] 0.336421

``` r
# a share with its 95% interval, respecting how the survey was
# drawn; with reweight = TRUE, for Indonesia's ages and sexes
share <- function(yes, among = TRUE, reweight = FALSE) {
  w <- if (reweight) bp$weight_idn else bp$weight
  among <- rep_len(among, nrow(bp))
  p <- sum(w[yes & among]) / sum(w[among])
  e <- (yes & among) - p * among
  if (reweight) {
    e <- e - ave(w * e, bp$cell, FUN = sum) /
      ave(w, bp$cell, FUN = sum)
  }
  u <- rowsum(w * e / sum(w[among]), paste(bp$stratum, bp$psu))
  h <- sub(" .*", "", rownames(u))
  se <- sqrt(sum(tapply(u, h, function(z) length(z) * var(z))))
  half <- qt(0.975, length(h) - length(unique(h))) * se
  100 * c(share = p, low = p - half, high = p + half)
}
has <- rbind(us = share(bp$high),
             lent = share(bp$high, reweight = TRUE))
round(has, 1)
```

         share  low high
    us    40.6 36.9 44.3
    lent  33.6 30.3 36.9

``` r
# Indonesia 2023, typed from Muharram and others (2025).
# hypertension: % of adults. The rest: of 100 who have it.
idn_high <- 31.6
cascade <- c(diagnosed = 26.9, treated = 22.4, controlled = 4.2)
```

{{% lectures/then %}}
The reweighting, checked
{{% /lectures/then %}}
{{% /lectures/code %}}

## The same trick, and it fails

The same survey gives a second figure, the share of US adults with hypertension
who had been **diagnosed**, meaning told so or given drugs for it. We count adults of
20 and over and let being told count as hypertension, which is why the share is
higher than in
[Nobody Told Me](/lectures/community-epidemiology/measurement/). We reweight it too.

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Two sets of three bars. Share of adults with hypertension: United States 41, United States with Indonesia ages 34, Indonesia 32. Share of those who have it that are diagnosed: United States 81, with Indonesia ages 80, Indonesia 27." loading="lazy">
<figcaption>Figure 2: Indonesia’s ages bring one US figure close to Indonesia’s and leave the other far away. Lines on the US bars are 95% confidence intervals.</figcaption>
</figure>

In the US, 81 in 100 had been diagnosed. With
Indonesia's ages it is 80 (plausible values
77 to 84). In Indonesia it
is 27, as
[Test Everybody?](/lectures/community-epidemiology/screening/) showed. <a href="#fig-three" class="quarto-xref">Figure 2</a> sets the two
tests side by side.

No mix of ages can close that gap. A diagnosis depends on somebody taking your
pressure and telling you, so it is made by a health service and the people who
use it. Reweighting changes *who* is counted and leaves what happened to them as
it was. A figure that a health service makes has to be measured where that
service is.

"So the first figure travels and the second does not," says the officer. That is
still too kind to the first.

{{% lectures/code %}}

``` r
told <- rbind(
  us = share(bp$diagnosed, among = bp$high),
  lent = share(bp$diagnosed, among = bp$high, reweight = TRUE))
round(told, 1)
```

         share  low high
    us    80.7 77.6 83.8
    lent  80.4 77.0 83.7

``` r
who <- c("United States", "US with\nIndonesia's ages",
         "Indonesia")
what <- c("Of 100 adults, with hypertension",
          "Of 100 with hypertension, diagnosed")
three_bars <- data.frame(
  who = factor(rep(who, 2), rev(who)),
  what = factor(rep(what, each = 3), what),
  value = c(has[, "share"], idn_high,
            told[, "share"], cascade[["diagnosed"]]),
  low = c(has[, "low"], NA, told[, "low"], NA),
  high = c(has[, "high"], NA, told[, "high"], NA))
ggplot(three_bars, aes(value, who, fill = who)) +
  geom_col() +
  geom_errorbarh(aes(xmin = low, xmax = high), height = 0.3,
                 na.rm = TRUE) +
  geom_text(aes(x = pmax(value, high, na.rm = TRUE),
                label = round(value)), hjust = -0.3) +
  facet_wrap(~what, ncol = 1) +
  scale_fill_manual(values = c("Indonesia" = "#8a4b00",
    "US with\nIndonesia's ages" = "#7fb5ba",
    "United States" = "#0f7981"), guide = "none") +
  scale_x_continuous(limits = c(0, 100)) +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## Same height, different insides

Our definition counts everybody who was told or takes drugs, even if the
pressure measured is normal. So the first figure has diagnosis hidden inside it.
Count only those whose pressure was high when measured.

For US adults that leaves 19%, and with Indonesia's
ages 15%
(13 to 17%). The
Indonesian paper does not print this figure, but what it prints pins it down.

{{% lectures/walkthrough id="2" %}}
How many Indonesian adults had high pressure when measured?
<!--slot-->

1.  Of 100 Indonesians with hypertension, 73.1 had never been
    diagnosed. Only a high reading can have put them in the count.

2.  18.2 take drugs and were still at 140/90 or higher. The
    other 4.2 on drugs were below it.

3.  4.5 were told and take no drugs. Their readings are not
    given.

4.  So, of the 100, this many had a high reading, at least and at most.

    73.1 + 18.2 = 91.3

    91.3 + 4.5 = 95.8

5.  Turn these into shares of all adults, of whom 31.6 in 100
    have hypertension.

    31.6 × 91.3 / 100 = 28.9

    31.6 × 95.8 / 100 = 30.3

{{% lectures/result %}}

Between 29 and 30
of every 100 Indonesian adults had high pressure when measured.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
never <- 100 - cascade[["diagnosed"]]
uncontrolled <- cascade[["treated"]] - cascade[["controlled"]]
unsure <- cascade[["diagnosed"]] - cascade[["treated"]]
least <- never + uncontrolled
c(at_least = least, at_most = least + unsure) * idn_high / 100
```

    at_least  at_most 
     28.8508  30.2728 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That is our own arithmetic on the paper's rounded figures.

{{% lectures/keynumber %}}
15 in 100
<!--slot-->

US adults, given Indonesia's ages, had high pressure when measured. In
Indonesia about twice as many did, at least
29 in 100.

{{% /lectures/keynumber %}}
<figure id="fig-inside">
<img src="figures/fig-inside-1.svg" alt="Three stacked bars of adults with hypertension per 100. United States: 19 high when measured and 21 not high but told or on drugs. United States with Indonesia ages: 15 and 18. Indonesia: 29 high when measured, 1 not high but on drugs, and 1 not known." loading="lazy">
<figcaption>Figure 3: Two bars of nearly the same length, with very different insides. Among Americans, much of the count is people whose pressure was not high that day.</figcaption>
</figure>

<a href="#fig-inside" class="quarto-xref">Figure 3</a> shows how the match came about, from two differences that pull
opposite ways. More Indonesians have high readings. More Americans are counted
for a diagnosis, with a pressure below the line.

One likely reason is that, even with Indonesia's ages, 53 in 100
Americans with hypertension take drugs, against
22 in 100 Indonesians, and drugs bring readings down.

Much else differs that we did not weight. The US survey is five or six years
older, and Indonesia's own figure was 34.2% in 2018. The US took up to four
readings, Indonesia two or three. Devices, body weight, salt and smoking may
differ too. The closeness of 33.6 and
31.6 is at least partly luck.

{{% lectures/takeaway %}}

Given Indonesia's ages, the US figure for hypertension falls to
33.6%, close to Indonesia's 31.6%.
High readings and diagnosis show that the two countries differ all the same,
with 15 against at least
29 in 100 measured high, and
80 against 27 in 100
diagnosed.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
For a student: the formula, what it assumes, how to report
<!--slot-->

Call \(k\) a group of one sex and age band, \(p_k\) the share with hypertension
in that group of the study, and \(t_k\) the share of the target population that
belongs to the group. The reweighted figure is

$$\hat{p}_{\text{target}} = \sum_k t_k \, p_k$$

The same answer comes from giving person \(i\) in group \(k\) a new weight,
where \(s_k\) is the group's share of the weighted study sample:

$$w_i^* = w_i \times \frac{t_k}{s_k}$$

It is right for the target only if all of these hold:

- **Alike within groups.** In each group, the share would be the same in the
  target as in the study, had it been measured alike. This is the large
  assumption, and our data cannot test it. It is often called
  *exchangeability*.
- **No empty groups.** Every kind of person in the target also appears in the
  study. A study of people aged 40 or more says nothing direct about younger
  ones. This is *positivity*.
- **The same thing measured.** The same definition, device and routine.

With many characteristics, the groups become too many and too small. Then a
model of who is in the study gives each person a weight from the odds of being
in the target rather than the study.[^3]

Some authors say **generalisability** when the study was drawn from the target,
and **transportability** when the target lies outside it, as
here.[^4] To report either, name the study, the target, what was matched,
and what was not:
"Among US adults of 20 and over in 2017 and 2018, reweighted to the ages and
sexes of Indonesian adults of 2023, the prevalence of hypertension was
33.6% (95% confidence interval
30.3 to 36.9%). The
estimate assumes that within each sex and five-year age group the two
populations are alike, which is doubtful for care and treatment."

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
only <- rbind(us = share(bp$measured),
              lent = share(bp$measured, reweight = TRUE))
round(only, 1)
```

         share  low high
    us    19.4 17.3 21.5
    lent  15.3 13.2 17.4

{{% lectures/then %}}
How many Indonesian adults had high pressure when measured?
{{% /lectures/then %}}

``` r
low_idn <- idn_high * least / 100
parts <- c("High when measured", "Not high, but told or on drugs",
           "Not known")
inside <- function(w) {
  100 * c(weighted.mean(bp$measured, w),
          weighted.mean(bp$high & !bp$measured, w), 0)
}
stack <- rbind(
  inside(bp$weight), inside(bp$weight_idn),
  c(low_idn, idn_high * cascade[["controlled"]] / 100,
    idn_high * unsure / 100))
dimnames(stack) <- list(
  c("US", "US, Indonesia's ages", "Indonesia"), parts)
round(stack, 1)
```

                         High when measured Not high, but told or on drugs
    US                                 19.4                           21.2
    US, Indonesia's ages               15.3                           18.4
    Indonesia                          28.9                            1.3
                         Not known
    US                         0.0
    US, Indonesia's ages       0.0
    Indonesia                  1.4

``` r
bars <- factor(rep(rownames(stack), 3), rev(rownames(stack)))
levels(bars) <- sub(", ", ",\n", levels(bars))
bars <- factor(rep(sub(", ", ",\n", rownames(stack)), 3),
               levels(bars))
piece <- data.frame(
  who = bars, value = as.vector(stack),
  part = factor(rep(parts, each = 3), parts))
ggplot(piece, aes(value, who, fill = part)) +
  geom_col(position = position_stack(reverse = TRUE)) +
  geom_text(data = piece[piece$value > 5, ],
            aes(label = round(value), colour = part),
            position = position_stack(vjust = 0.5,
                                      reverse = TRUE),
            show.legend = FALSE) +
  annotate("text", x = rowSums(stack) + 1,
           y = c(3, 2, 1), label = round(rowSums(stack)),
           hjust = 0) +
  scale_fill_manual(values = c("#0f7981", "#b9d8db", "#c9cacc")) +
  scale_colour_manual(values = c("white", "#161c26", "#161c26")) +
  scale_x_continuous(limits = c(0, 46)) +
  guides(fill = guide_legend(ncol = 1)) +
  labs(x = "Of 100 adults, with hypertension", y = NULL,
       fill = NULL)
```

``` r
drugs <- share(bp$treated %in% 1, among = bp$high,
               reweight = TRUE)
round(drugs, 1)
```

    share   low  high 
     52.7  49.1  56.3 

{{% /lectures/code %}}

## What travels and what does not

How common something is, or how many are treated, belongs to its time and
place. What a drug does inside a body we expect to travel better, but even that
can change. If nurse visits help more where patients otherwise see nobody, then
the usual care changes what the visits do. Such a thing is an **effect
modifier**.

Reweighting helps here too, but only for modifiers measured in both places. A
US trial of HIV drugs was weighted to the age, sex and race or ethnicity of
people infected ten years later, and the benefit became somewhat smaller.[^5]

{{% lectures/deeper %}}
Moving the result of a trial
<!--slot-->

In the trial that Cole and Stuart reweighted, the **hazard ratio**, the rate of
AIDS or death on the new combination of drugs divided by the rate on the old,
was 0.51. Weighted to the age, sex and race or ethnicity of people infected with
HIV in the US in 2006, it was 0.57: still a benefit, a smaller one. Age alone
would have taken it to 0.68. The method assumes that everything that both differs between
the two groups and changes the effect has been measured.

Whether something is a modifier also depends on how the effect is measured.
Suppose, with invented numbers, that a drug removes a quarter of the risk of
stroke everywhere. Where 20 in 100 would have one, it prevents 5. Where 8 in
100 would, it prevents 2. The
[risk ratio](/lectures/community-epidemiology/association/) travelled and the risk
difference did not.

{{% /lectures/deeper %}}

## Would the Ghana trial work here?

In [Randomise the Village](/lectures/community-epidemiology/trial/), chance picked 16 of 32
health centres in Kumasi, Ghana, where nurses also saw patients monthly and
started and adjusted their drugs, on top of the insurance and nurse visits that
everybody got. After a year the authors found that the
upper pressure had fallen by 3.6 mm Hg more there (95% confidence interval 0.5
to 6.1).[^6] A simpler sum, one average for each centre, gives
2.9 mm Hg, with an interval that includes zero. If the extra is real,
chance gives good reason to credit the added care *in those centres*.
Pressure fell by about 17 to 20 mm Hg in **both** halves. Do not promise the
officer 20. No group was left as before, and people picked for a high reading
tend to read lower [the next time](/lectures/community-epidemiology/evaluation/) anyway.

External validity needs a list of what must be true here. A useful checklist is
**RE-AIM**, which stands for reach, effectiveness, adoption, implementation and
maintenance.[^7]

{{% lectures/table %}}
<div class="table-scroll">

| What must be true here | In the Ghana trial |
|:-----------------------------------|:-----------------------------------|
| **Reach.** Those who need it are found, and come. | 757 joined: aged 40 or more, pressure uncontrolled, moderately raised, no diabetes or heart disease. |
| **Effectiveness.** It adds to what we do now. | "Now" meant insurance and a nurse check every three months. |
| **Adoption.** Centres take it on; nurses may prescribe. | The authors name the lack of a policy for nurse prescribing as a major barrier, even in Ghana. |
| **Implementation.** Staff, time and drugs are there. | Centres had 76 nurses on average. In that half, drugs were free for a year. |
| **Maintenance.** It goes on, and its effect lasts. | A year after the added care ended, no clear difference. |

</div>
<!--slot-->
Five things to check, after RE-AIM.
{{% /lectures/table %}}

Two years after the start, the gap was 1.7 mm Hg the other way (plausible values from 1.4 in
favour of the nurses to 4.8 against), with both halves keeping most of their
fall. And the trial began with people already found, which in Indonesia most
are not. Look hardest at features like these, which the programme depends on and
which are common.[^8]

The parts also multiply. Suppose, with invented numbers, that we reach half of
those who fit, and 6 of our 8 health centres take it on. If
those reached gain what Ghana's did, and the others nothing, the gain averaged
over everybody who fits is 1.4 mm Hg, not
3.6.

{{% lectures/code %}}

``` r
ghana <- read.csv("../../data/ghana.csv") # the real trial
ghana$fall <- ghana$sbp_0 - ghana$sbp_12
centres <- aggregate(fall ~ centre + arm + nurses + doctors,
                     data = ghana, FUN = mean)
simple <- t.test(fall ~ arm, data = centres)
# nurse-led care minus insurance alone, and its interval
extra <- unname(simple$estimate[2] - simple$estimate[1])
limits <- -rev(simple$conf.int)
c(extra = extra, low = limits[1], high = limits[2],
  nurses = mean(centres$nurses),
  no_doctor = sum(centres$doctors == 0))
```

        extra       low      high    nurses no_doctor 
     2.868255 -1.029022  6.765531 75.656250 14.000000 

``` r
effect <- 3.6                    # mm Hg, from the trial
reach <- 0.5                     # invented
adoption <- 6 / 8                # invented
effect * reach * adoption
```

    [1] 1.35

{{% /lectures/code %}}

## When a small pilot is worth it

"Then we try it in a few centres first," says the officer. It is easy to ask
such a small first run, a **pilot**, the wrong question.

{{% lectures/walkthrough id="3" %}}
Could a pilot in four centres show that it works here?
<!--slot-->

1.  In Ghana, a centre's average fall typically lay this many mm Hg from the
    average of its half, with about 20 people measured a centre.

    5.4

2.  A pilot sets 2 centres with nurse-led care against 2 without. The
    difference will typically miss by chance (its standard error) by

    5.4 × √(1/2 + 1/2) = 5.4

3.  With many centres a 95% interval reaches about 2 standard errors either
    side. With only 4 centres it must reach 4.3.

    4.3 × 5.4 = 23

{{% lectures/result %}}

If our centres differ as Ghana's did, the difference is known only to within
about 23 mm Hg either way. That cannot tell an extra 3.6 from
nothing.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{half-width} = t \times s \sqrt{\frac{1}{m} + \frac{1}{m}}$$

\(s\) is the spread between centres, \(m\) the centres in each half, and \(t\)
comes from the t distribution with \(2m - 2\) degrees of freedom.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# typical distance of one centre from the mean of its half
spread <- sqrt(mean(tapply(centres$fall, centres$arm, var)))
people <- median(table(ghana$centre[!is.na(ghana$fall)]))
half4 <- qt(0.975, df = 2) * spread * sqrt(1 / 2 + 1 / 2)
half32 <- qt(0.975, df = 30) * spread * sqrt(1 / 16 + 1 / 16)
c(spread = spread, people = people,
  half4 = half4, half32 = half32)
```

       spread    people     half4    half32 
     5.366873 19.500000 23.091791  3.875163 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

With the trial's 16 centres a half, the same sum gives about
4 mm Hg. A pilot cannot redo that.

It can find out whether the thing can be *done*, such as whether people come
back, whether the drugs are on the shelf in month six and who signs the
prescription. So a pilot is worth it when the doubt is about delivery, the answer could change the
decision, and there is time to act on it. Include a centre far from town, not
only the best. Write down beforehand what would make us stop or change.

## Four lines for the page

You write down what the district can use.

- **Quote** Indonesia's figure for how common hypertension is, as the nearest
  there is until the district has
  [its own survey](/lectures/community-epidemiology/survey/). Say that it
  describes a whole country, and do not convert an American one.
- **Measure** here how many are diagnosed, because a health service makes that
  figure.
- **Try** nurse-led care, with a pilot of the delivery in a few centres first.
  Promise no size of effect, and
  [keep counting](/lectures/community-epidemiology/surveillance/).
- **Check** the five things of RE-AIM before starting. A real smoke-free rule
  would face the same five, whatever an invented capital showed.

No American figure goes on the page.

[^1]: NHANES, National Center for Health Statistics. Its
    [analytic guidelines](https://wwwn.cdc.gov/nchs/nhanes/analyticguidelines.aspx)
    say how to use the survey weights.

[^2]: Muharram, F. R., Widyahening, I. S., & Danaei, G. (2025).
    Hypertension care performance in Indonesia: evidence from three waves of
    nationally representative cross-sectional surveys. *BMJ Open*, 15(12),
    e109588. <https://doi.org/10.1136/bmjopen-2025-109588>

[^3]: Westreich, D., Edwards, J. K., Lesko, C. R., Stuart, E. A., &
    Cole, S. R. (2017). Transportability of trial results using inverse odds of
    sampling weights. *American Journal of Epidemiology*, 186(8), 1010-1014.
    <https://doi.org/10.1093/aje/kwx164>

[^4]: Degtiar, I., & Rose, S. (2023). A review of generalizability and
    transportability. *Annual Review of Statistics and Its Application*, 10(1),
    501-524. <https://doi.org/10.1146/annurev-statistics-042522-103837>

[^5]: Cole, S. R., & Stuart, E. A. (2010). Generalizing evidence from
    randomized clinical trials to target populations: the ACTG 320 trial.
    *American Journal of Epidemiology*, 172(1), 107-115.
    <https://doi.org/10.1093/aje/kwq084>

[^6]: Ogedegbe, G., Plange-Rhule, J., Gyamfi, J., and others (2018). Health
    insurance coverage with or without a nurse-led task shifting strategy for
    hypertension control: a pragmatic cluster randomized trial in Ghana. *PLOS
    Medicine*, 15(5), e1002561.
    <https://doi.org/10.1371/journal.pmed.1002561>

[^7]: Glasgow, R. E., Vogt, T. M., & Boles, S. M. (1999). Evaluating the
    public health impact of health promotion interventions: the RE-AIM
    framework. *American Journal of Public Health*, 89(9), 1322-1327.
    <https://doi.org/10.2105/AJPH.89.9.1322>. The paper's E stands for efficacy;
    it is now usually read as effectiveness.

[^8]: Leviton, L. C. (2017). Generalizing about public health
    interventions: a mixed-methods approach to external validity. *Annual Review
    of Public Health*, 38(1), 371-391.
    <https://doi.org/10.1146/annurev-publhealth-031816-044509>
