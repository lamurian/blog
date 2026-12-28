---
title: Start with the Sick
description: >-
  Waiting for thousands of people to fall ill takes years. Starting from those
  who already did is far quicker, if we choose the healthy ones well.
date: 2025-04-05T00:00:00.000Z
weight: 140
tags:
  - epidemiology
  - case-control
  - r
math: true
aliases:
  - /lectures/comm-epid/case-control/
  - /lectures/comm-epid/case-control/slide/
params:
  kind: lecture
---


At the district health office we have just learned what it costs to
[follow people for eleven years](/lectures/community-epidemiology/cohort/).

"I have the sick here already," says the doctor. "Why wait?"

"And compare them with whom?" asks the health officer.

So, can we find a cause by starting from the sick? We try the shortcut where we
already know the answer: the 9,218 US adults of
[Twice the Risk of What?](/lectures/community-epidemiology/association/), aged 40 to 79 when
examined between 2005 and 2010, with death records to the end of 2019. Our
"sick" are the 1,221 who died within nine years. What might have
harmed them, here high blood pressure (140/90 mm Hg or more, or treatment for
it), is the **exposure**. These are US adults, so no number here is a risk for
our district.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108

odds <- function(x) sum(x) / sum(!x)
cases <- which(cohort$dead)
exposed <- cohort$high[cases]
a <- sum(exposed)        # cases with high pressure
c0 <- sum(!exposed)      # cases without
```

{{% /lectures/code %}}

## Seven in ten of the dead

Begin with the files of the dead. 846 of the 1,221 had
high blood pressure: 69 in every 100. It sounds damning.

It is not yet anything. If 69 in 100 of *everybody* that age
had high pressure, this would be as useful as noticing that most of the dead had
owned shoes. We need to know what is usual. So we call the sick the **cases**,
add people without the sickness as **controls**, and have a **case-control
study**. A [cohort study](/lectures/community-epidemiology/cohort/) watches the film from the
first scene. A case-control study walks in at the end and asks what each person
had at the start.

## A study in one afternoon

Pretend that nobody was followed. We take all the
deaths, and for each one we draw by lot one person who did not die within nine
years. Then we look up their blood pressure.

{{% lectures/table id="tbl-study" %}}

<div class="table-scroll">

| Blood pressure | Cases (died) | Controls |
|:---------------|-------------:|---------:|
| High           |          846 |      523 |
| Not high       |          375 |      698 |
| All            |        1,221 |    1,221 |

</div>

<!--slot-->
Table 1: One case-control study: all the deaths, and as many survivors drawn by lot.
{{% /lectures/table %}}

The first temptation is to read <a href="#tbl-study" class="quarto-xref">Table 1</a> across: of those with high pressure,
62 in 100 died. That is nonsense. *We* took one control for
each death, so half the table is dead whatever blood pressure does. By itself, a
study like this gives no risk and no difference in risk.

Read it downwards instead. Among the cases, 846 had high pressure and
375 did not: **odds** of 2.26 to 1. Among the controls the
odds were 0.75 to 1. Divide the first by the second and you have the
[odds ratio](/lectures/community-epidemiology/association/): 3.01, with plausible
values from 2.55 to 3.56 (a 95% confidence interval).

The whole cohort gave 2.70. Our draw came out high, as a draw can,
though its interval still holds that answer. We looked up
2,442 people instead of 9,218, at the price
of a somewhat wider interval than the cohort's, 2.38 to
3.08. The rarer the disease, the more people the shortcut saves.

{{% lectures/deeper %}}
How many controls for each case?
<!--slot-->

More controls make the interval narrower, but the cases set a floor. With
\(m\) controls for each case, the standard error of the logarithm of the odds
ratio is roughly

$$SE = \sqrt{\frac{1}{a} + \frac{1}{c} + \frac{V}{m}}$$

$$V = \frac{1}{(a+c)\,p\,(1-p)}$$

Here \(a\) and \(c\) are the cases with and without high pressure, and \(p\) the
share of controls who have it.

The standard error is 0.085 with one control for each case,
0.074 with two, 0.068 with four, and
0.066 with every survivor. Past about four controls for each case,
little is gained. The formula is for controls drawn from survivors.

{{% lectures/code %}}

``` r
p0 <- mean(cohort$high[survivors])
m <- c(1, 2, 4, length(survivors) / length(cases))
se_m <- sqrt(1 / a + 1 / c0 +
             1 / (m * length(cases) * p0 * (1 - p0)))
round(data.frame(controls_per_case = m, se = se_m), 3)
```

      controls_per_case    se
    1              1.00 0.085
    2              2.00 0.074
    3              4.00 0.068
    4              6.55 0.066

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
survivors <- which(!cohort$dead)
set.seed(14)
drawn <- sample(survivors, length(cases))
b <- sum(cohort$high[drawn])     # controls with high pressure
d <- sum(!cohort$high[drawn])    # controls without
matrix(c(a, c0, b, d), 2,
       dimnames = list(pressure = c("high", "not high"),
                       group = c("cases", "controls")))
```

              group
    pressure   cases controls
      high       846      523
      not high   375      698

``` r
or1 <- (a / c0) / (b / d)
se1 <- sqrt(1 / a + 1 / b + 1 / c0 + 1 / d)
ci1 <- exp(log(or1) + c(-1.96, 1.96) * se1)
c(odds_ratio = or1, low = ci1[1], high = ci1[2])
```

    odds_ratio        low       high 
      3.010876   2.549751   3.555396 

{{% lectures/then %}}
How many controls for each case?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Which healthy people?

Without the sickness, but *when*? Somebody who dies in year seven was alive at
the start. <a href="#fig-moments" class="quarto-xref">Figure 1</a> shows three honest answers.

<figure id="fig-moments">
<img src="figures/fig-moments-1.svg" alt="Three panels, each with eight horizontal lines for eight people over nine years. Three lines end early in a cross, a death. In the first panel, controls from survivors, large dots sit at the end of the five lines that reach year nine. In the second, controls from everybody at the start, all eight lines have a dot at year zero. In the third, controls at the moment of a death in year five, a dashed line marks year five and the six people still alive then have dots." loading="lazy">
<figcaption>Figure 1: A drawing, not data: eight people watched for nine years, and three ways to choose who may be a control (large dots).</figcaption>
</figure>

In the third way we pick, at the moment of each death, somebody still alive and
still being watched: a control **matched on time**, who may die later. To see
which number each way gives, use the whole cohort as controls.

{{% lectures/walkthrough id="1" %}}
The same deaths, three kinds of healthy: which ratio comes out?
<!--slot-->

1.  The cases are the same every time. Their odds of high pressure:

    846 / 375 = 2.256

2.  **Survivors as controls.** Their odds, then the ratio:

    3,638 / 4,359 = 0.835

    2.256 / 0.835 = 2.70

3.  **Everybody at the start as controls.**

    4,484 / 4,734 = 0.947

    2.256 / 0.947 = 2.38

4.  **Matched on time.** Count years of watching, not people: each year alive was a chance to be picked.

    36,965 / 41,136 = 0.899

    2.256 / 0.899 = 2.51

{{% lectures/result %}}

The same deaths give 2.70, 2.38 or
2.51, depending only on who stands for the healthy.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
watched <- pmin(cohort$months, 108) / 12        # years, at most 9
py <- tapply(watched, cohort$high, sum)         # years watched
odds_cases <- a / c0
odds_ctrl <- c(survivors = odds(cohort$high[survivors]),
               start = odds(cohort$high),
               time = py[["TRUE"]] / py[["FALSE"]])
target <- odds_cases / odds_ctrl
round(target, 2)
```

    survivors     start      time 
         2.70      2.38      2.51 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

All three are old friends: the whole cohort's odds ratio, its
[risk ratio](/lectures/community-epidemiology/association/) (one risk divided by the other,
exactly) and its **rate ratio** of deaths per year of watching. Close to the last
is the [hazard ratio](/lectures/community-epidemiology/cohort/) over the same nine years,
2.53, which compares how fast deaths come. Controls matched on time aim
at exactly that.[^1]

{{% lectures/takeaway %}}

Who may be a control decides which ratio a case-control study gives. Say which
you used.

{{% /lectures/takeaway %}}

How much this matters depends on how common the sickness is.

{{% lectures/deeper %}}
For the formal version: formulas, assumptions, reporting
<!--slot-->
<div class="table-scroll">

|             | Cases | Controls |
|-------------|:-----:|:--------:|
| Exposed     | \(a\) |  \(b\)   |
| Not exposed | \(c\) |  \(d\)   |

</div>

$$OR = \frac{a/c}{b/d} = \frac{a \times d}{b \times c}$$

$$SE_{\ln OR} = \sqrt{\frac{1}{a} + \frac{1}{b} + \frac{1}{c} + \frac{1}{d}}$$

The interval is <span class="lc-nowrap">\(\exp(\ln OR \pm 1.96\, SE)\),</span> a large-sample one. This
standard error is for unmatched controls drawn from survivors. When a person can
be both case and control it needs another formula, and matched pairs have their
own.

<div class="table-scroll">

| Controls drawn from | Name | The odds ratio estimates |
|------------------------|------------------------|------------------------|
| survivors | exclusive or cumulative sampling | the odds ratio |
| everybody at the start | case-cohort sampling | the risk ratio |
| those at risk at each death | density or risk-set sampling | the rate ratio |

</div>

The first is close to a risk ratio only when the disease is rare. The other two
need no such condition.

**When the sickness is common, the choice matters.** At
[the church supper](/lectures/community-epidemiology/outbreak/), 46 of
75 guests fell ill. With the well guests as controls, the odds
ratio of the vanilla ice cream is 23.5. With all guests as
controls it is 5.6, the risk ratio. For a rare disease,
survivors and everybody are nearly the same people.

**Assumptions.** Controls come from the same population as the cases and are
chosen without regard to the exposure. The exposure is measured in the same way
in both, and dates from before the disease. Cases are best taken as they
arise: those who have lived long with a disease mix what causes it with what
helps people survive it. An interval covers the luck of the draw, not a bad
choice, a poor memory or confounding.

**Our data.** We use no survey weights, so the numbers describe these people and
not the United States. 25 people
alive at the end were watched for less than nine years; they count as survivors.
[Eleven Years Later](/lectures/community-epidemiology/cohort/) uses the whole follow-up, a
longer stretch of time, so its hazard ratio is 2.45, not
2.53; comparing people of the same age and sex, 1.40.

**For a report**, say how the controls were chosen: "We compared all
1,221 deaths with 1,221 controls drawn at
random from nine-year survivors. High blood pressure was more common among the
cases (odds ratio 3.01, 95% confidence interval 2.55 to
3.56). Because controls were survivors and death was common, this is
not a risk ratio."

{{% lectures/code %}}

``` r
supper <- read.csv("../../data/oswego.csv")
tab <- table(ate = supper$vanilla_ice_cream, ill = supper$ill)
tab
```

       ill
    ate  0  1
      0 18  3
      1 11 43

``` r
ill_odds <- tab["1", "1"] / tab["0", "1"]
or_well <- ill_odds / (tab["1", "0"] / tab["0", "0"])
or_all <- ill_odds / (sum(tab["1", ]) / sum(tab["0", ]))
c(controls_well = or_well, controls_everybody = or_all)
```

         controls_well controls_everybody 
             23.454545           5.574074 

``` r
all_time <- Surv(months, died) ~ high
hr_all <- exp(coef(coxph(all_time, data = cohort)))[[1]]
adjusted <- update(all_time, . ~ . + age + sex)
hr_adj <- exp(coef(coxph(adjusted, data = cohort)))[[1]]
round(c(whole_follow_up = hr_all, same_age_and_sex = hr_adj), 2)
```

     whole_follow_up same_age_and_sex 
                2.45             1.40 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
toy <- data.frame(who = 1:8, end = c(9, 9, 2, 9, 5, 9, 7, 9))
toy$died <- toy$end < 9
ways <- c("1. From those alive at the end",
          "2. From everybody at the start",
          "3. From those alive at a death")
lines <- do.call(rbind, lapply(ways, function(w) cbind(toy, w)))
dots <- rbind(
  data.frame(x = 9, who = toy$who[!toy$died], w = ways[1]),
  data.frame(x = 0, who = toy$who, w = ways[2]),
  data.frame(x = 5, who = toy$who[toy$end > 5], w = ways[3]))
ggplot(lines) +
  geom_segment(aes(x = 0, xend = end, y = who, yend = who),
               linewidth = 0.7, colour = "#8a8f96") +
  geom_vline(data = data.frame(w = ways[3]), aes(xintercept = 5),
             linetype = "dashed") +
  geom_point(data = dots, aes(x, who), size = 3.5,
             colour = "#0f7981") +
  geom_point(data = lines[lines$died, ], aes(end, who), shape = 4,
             size = 3, stroke = 1.3, colour = "#8a4b00") +
  facet_wrap(~w, ncol = 1) +
  scale_x_continuous(breaks = c(0, 3, 6, 9)) +
  labs(x = "Years since examination (cross: death)", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% lectures/then %}}
The same deaths, three kinds of healthy: which ratio comes out?
{{% /lectures/then %}}
{{% lectures/then %}}
For the formal version: formulas, assumptions, reporting
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two thousand studies before lunch

A control drawn by lot could have been somebody else, so one study cannot show
that a recipe works. We repeat each recipe 2,000 times, with the same
1,221 deaths and a fresh draw of as many controls every time.

<figure id="fig-repeat">
<img src="figures/fig-repeat-1.svg" alt="Three histograms of odds ratios, one above the other. Studies with controls from survivors centre on 2.70. Studies with controls from everybody at the start centre lower, on 2.38. Studies matched on time centre in between, on 2.53. Each pile is wide, about 0.3 to each side, so the three overlap." loading="lazy">
<figcaption>Figure 2: 2,000 case-control studies of each kind from the same cohort: each pile centres on its own target (solid line), but single studies overlap.</figcaption>
</figure>

Each recipe finds its own target (<a href="#fig-repeat" class="quarto-xref">Figure 2</a>). The typical studies give
2.71, 2.39 and 2.53, against
2.70, 2.38 and 2.53 from the whole cohort.

One study is less sharp. With survivors, 95 studies in 100 fell between
2.45 and 3.00. Our first one, 3.01, was just
outside. With everybody they fell between 2.15 and
2.66. Only the controls change here, so these spreads are
narrower than a study's own interval, which also counts the luck of who fell
ill. A result alone does not say which ratio it is after.

{{% lectures/code %}}

``` r
# people ordered by how long they were watched
by_time <- order(-cohort$months)
place <- order(by_time)
at_risk <- sapply(cohort$months[cases],
                  function(t) sum(cohort$months >= t))
# at each death, one other person still watched
at_death <- function() {
  j <- ceiling(runif(length(cases)) * (at_risk - 1))
  by_time[j + (j >= place[cases])]
}
one_study <- function() {
  end <- cohort$high[sample(survivors, length(cases))]
  start <- cohort$high[sample(nrow(cohort), length(cases))]
  pair <- cohort$high[at_death()]
  c(survivors = odds_cases / odds(end),
    start = odds_cases / odds(start),
    # pairs: only those that differ count
    time = sum(exposed & !pair) / sum(!exposed & pair))
}
set.seed(14)
many <- replicate(2000, one_study())
typical <- exp(rowMeans(log(many)))
range95 <- apply(many, 1, quantile, c(0.025, 0.975))
round(rbind(target = c(target[1:2], time = hr9),
            typical, range95), 2)
```

            survivors start time
    target       2.70  2.38 2.53
    typical      2.71  2.39 2.53
    2.5%         2.45  2.15 2.25
    97.5%        3.00  2.66 2.88

``` r
aims <- c(target[1:2], time = hr9)
titles <- paste0(c("Controls: survivors", "Controls: everybody",
                   "Controls: matched on time"),
                 ", aim ", two(aims))
piles <- data.frame(value = c(t(many)),
                    kind = factor(rep(titles, each = ncol(many)),
                                  levels = titles))
ggplot(piles, aes(value)) +
  geom_histogram(binwidth = 0.04) +
  geom_vline(data = data.frame(aims,
               kind = factor(titles, titles)),
             aes(xintercept = aims), linewidth = 1,
             colour = "#8a4b00") +
  facet_wrap(~kind, ncol = 1) +
  labs(x = "Odds ratio from one study", y = "Studies")
```

{{% /lectures/code %}}

## Controls from the wrong door

"Why draw lots?" says the doctor. "My heart clinic is full of people who did not
die."

So we take as controls the survivors who already had heart disease when they
were examined, the kind of people a heart clinic has to hand. The deaths stay as
before.

{{% lectures/keynumber %}}
0.93
<!--slot-->

is the odds ratio with controls from the heart clinic, with plausible values from
0.74 to 1.16. The link can no longer be seen.

{{% /lectures/keynumber %}}

Nothing happened to the sick. Only the idea of what is usual changed
(<a href="#fig-usual" class="quarto-xref">Figure 3</a>).

<figure id="fig-usual">
<img src="figures/fig-usual-1.svg" alt="Bar chart of the share with high blood pressure. Cases who died: 69 percent. Everybody at the start: 49 percent. Survivors: 45 percent. Survivors with heart disease: 71 percent." loading="lazy">
<figcaption>Figure 3: US adults: high blood pressure is as common among heart patients as among the dead, so next to them the dead look ordinary.</figcaption>
</figure>

High blood pressure damages hearts, so a heart clinic collects people who have
it. Its patients are older too. Two questions test any choice of control. Had
this person fallen ill, would they have been among your cases? And did the
exposure affect their chance of being picked?[^2] Clinic controls fail when what
brought them in is tied to the exposure, a cousin of
[Berkson's bias](/lectures/community-epidemiology/population/), which comes from seeing only
those who reach a hospital.

{{% lectures/takeaway %}}

Controls are not there to be healthy. They are there to show what is usual where
the cases came from.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
clinic <- which(!cohort$dead & cohort$heart == 1)
bc <- sum(cohort$high[clinic])
dc <- sum(!cohort$high[clinic])
or_clinic <- (a / c0) / (bc / dc)
ci_clinic <- exp(log(or_clinic) + c(-1.96, 1.96) *
                   sqrt(1 / a + 1 / bc + 1 / c0 + 1 / dc))
c(controls = length(clinic), with_high_pressure = bc / (bc + dc),
  odds_ratio = or_clinic, low = ci_clinic[1], high = ci_clinic[2])
```

              controls with_high_pressure         odds_ratio                low 
           495.0000000          0.7090909          0.9255385          0.7361607 
                  high 
             1.1636337 

``` r
groups <- c("Cases\n(died)", "Everybody\nat the start",
            "Survivors", "Survivors with\nheart disease")
share <- data.frame(
  group = factor(groups, rev(groups)),
  role = c("case", "control", "control", "control"),
  pct = 100 * c(mean(exposed), mean(cohort$high),
                mean(cohort$high[survivors]),
                mean(cohort$high[clinic])))
ggplot(share, aes(pct, group, fill = role)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = paste0(round(pct), "%")), hjust = -0.15) +
  scale_fill_manual(values = c(case = "#8a4b00",
                               control = "#0f7981"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 86),
                     breaks = c(0, 25, 50, 75)) +
  labs(x = "With high blood pressure (%)", y = NULL)
```

{{% /lectures/code %}}

## A classic from London wards

In 1950 Richard Doll and Austin Bradford Hill had patients with lung cancer in
London hospitals interviewed about smoking. For each, a patient without cancer
was interviewed too: same sex, same five-year age group, same hospital, about
the same time.

Of 649 men with lung cancer, 2 had never smoked
regularly. Of 649 other men, 27 had not. From these
counts, without the pairs, we make an odds ratio of about 14, with a very wide interval,
3 to 59, because so few cases had never
smoked.[^3] Following healthy people until that many had lung cancer would have
taken years.

Their controls were patients too. If smoking also caused some of *those*
illnesses, the controls would have smoked more than other people, and the true
ratio would be larger: the wrong door again, in a milder form. The authors compared groups of
other diseases and found no clear difference in smoking.

{{% lectures/code %}}

``` r
# men, Doll and Hill (1950), Table IV
lung <- c(smoker = 647, never = 2)
other <- c(smoker = 622, never = 27)
or_dh <- (lung[["smoker"]] / lung[["never"]]) /
  (other[["smoker"]] / other[["never"]])
ci_dh <- exp(log(or_dh) + c(-1.96, 1.96) *
               sqrt(sum(1 / lung) + sum(1 / other)))
c(odds_ratio = or_dh, low = ci_dh[1], high = ci_dh[2])
```

    odds_ratio        low       high 
     14.042605   3.325241  59.302395 

{{% /lectures/code %}}

## Ask the sick, and they remember

Our blood pressures were measured before anybody died. Doll and Hill had to
*ask*, after the illness had arrived. The sick may search their past harder for a
reason than others do. When memory differs between cases and controls, it is
**recall bias**.

Let us invent it. Suppose the study in <a href="#tbl-study" class="quarto-xref">Table 1</a> had asked, the families of the
cases remembered every high reading, and one control in five who had high
pressure forgot it.

{{% lectures/table id="tbl-recall" %}}

<div class="table-scroll">

| Who forgets high pressure | Odds ratio |
|:--------------------------|-----------:|
| Nobody                    |       3.01 |
| 1 control in 5            |       4.33 |
| 1 in 5 in both groups     |       2.39 |

</div>

<!--slot-->
Table 2: Invented forgetting, applied to the study above: who forgets decides which way the ratio moves.
{{% /lectures/table %}}

Memory that differed between the groups made the link look stronger than it is.
Forgetting that was the same in both pulled it towards 1, the subject of
[Nobody Told Me](/lectures/community-epidemiology/measurement/). Records made before the
illness are the best defence.

Doll and Hill had a neat check. Some patients were thought to have lung cancer
when interviewed and turned out not to have it. Had the interviewers' belief
inflated the answers, these people would have sounded like true cases. They
sounded like the other patients.

{{% lectures/code %}}

``` r
ratio <- function(keep_cases, keep_controls) {
  e <- keep_cases * a     # cases who still say yes
  f <- keep_controls * b  # controls who still say yes
  (e / (a + c0 - e)) / (f / (b + d - f))
}
recall <- c(nobody = ratio(1, 1), controls_only = ratio(1, 0.8),
            both = ratio(0.8, 0.8))
round(recall, 2)
```

           nobody controls_only          both 
             3.01          4.33          2.39 

{{% /lectures/code %}}

## A healthy partner for each case

"Your dead are older than your survivors," says the doctor.

So for each death we draw one control of the same sex and the same age in years,
still alive and watched at that moment. This is **matching**, and each case with
its control is a matched pair.

{{% lectures/walkthrough id="2" %}}
What is the odds ratio in matched pairs?
<!--slot-->

1.  Sort the 1,221 pairs. In 520 both had high pressure and in 162 neither did. These cannot tell the two apart, so set them aside.

2.  In 326 pairs only the case had it. In 213 only the control did.

3.  Divide.

    326 / 213 = 1.53

{{% lectures/result %}}

Between a case and a control of the same age and sex, the odds ratio is
1.53, with plausible values from 1.29 to
1.82.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$OR = \frac{n_{10}}{n_{01}}$$

$$SE_{\ln OR} = \sqrt{\frac{1}{n_{10}} + \frac{1}{n_{01}}}$$

\(n_{10}\) counts the pairs where only the case is exposed, \(n_{01}\) those
where only the control is.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
only_case <- pairs["TRUE", "FALSE"]
only_control <- pairs["FALSE", "TRUE"]
or_pair <- only_case / only_control
se_pair <- sqrt(1 / only_case + 1 / only_control)
ci_pair <- exp(log(or_pair) + c(-1.96, 1.96) * se_pair)
c(odds_ratio = or_pair, low = ci_pair[1], high = ci_pair[2])
```

    odds_ratio        low       high 
      1.530516   1.287782   1.819004 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Over 1,000 such draws the typical answer is 1.47. The whole
cohort, comparing people of the same age and sex, gives 1.49. Before
matching we had 2.53. Much of the gap came with age, a story for
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/).

Matching has a price. Pairs share their age and sex, so this study can no longer
say what age or sex does. And the pairs must be kept together in the analysis.

{{% lectures/deeper %}}
Why the pairs must stay paired
<!--slot-->

The test for matched pairs is **McNemar's test**, built step by step in
[The Label That Lied](/lectures/biostatistics/independence/). It asks whether
the two kinds of disagreeing pair are equally common. It takes the pairs to be
independent of each other.

If high pressure made no difference within pairs, a split as lopsided as
326 against 213 would turn up in fewer than 1
study in 1,000 (p \< 0.001).

Forgetting the pairs and computing the odds ratio from two separate columns
usually pulls the answer towards 1, because matching has made the controls like
the cases. Here the loss is small: 1.44 on average against
1.47. With a stronger tie between the matched traits and the
exposure it is larger. With several controls for each case, or a few cases in
each matched group, the same idea is fitted by *conditional* logistic
regression. Matching on something that the exposure causes, or that lies
between it and the disease, does harm that no analysis of the pairs repairs.

Doll and Hill chose their controls in pairs, but the paper does not list the
pairs, so our ratio from their counts had to ignore them.

{{% lectures/code %}}

``` r
mc <- mcnemar.test(pairs, correct = FALSE)
mc
```

        McNemar's Chi-squared test

    data:  pairs
    McNemar's chi-squared = 23.69, df = 1, p-value = 1.132e-06

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# for each death: the same age and sex, still watched
pools <- lapply(cases, function(i) {
  like <- which(cohort$age == cohort$age[i] &
                cohort$sex == cohort$sex[i] &
                cohort$months >= cohort$months[i])
  like[like != i]
})
pick <- function(x) x[sample.int(length(x), 1)]
set.seed(14)
partner <- cohort$high[sapply(pools, pick)]
pairs <- table(case = exposed, control = partner)
pairs
```

           control
    case    FALSE TRUE
      FALSE   162  213
      TRUE    326  520

{{% lectures/then %}}
What is the odds ratio in matched pairs?
{{% /lectures/then %}}

``` r
set.seed(14)
again <- replicate(1000, {
  p <- cohort$high[vapply(pools, pick, 1L)]
  c(paired = sum(exposed & !p) / sum(!exposed & p),
    unpaired = odds_cases / odds(p))
})
typical_pair <- exp(rowMeans(log(again)))
cox <- coxph(Surv(watched, dead) ~ high + strata(age, sex),
             data = cohort)
hr_like <- exp(coef(cox))[[1]]
round(c(typical_pair, whole_cohort = hr_like), 2)
```

          paired     unpaired whole_cohort 
            1.47         1.44         1.49 

{{% lectures/then %}}
Why the pairs must stay paired
{{% /lectures/then %}}
{{% /lectures/code %}}

## A vaccine, judged at the clinic door

"Does the flu vaccine work here?" asks the health officer. These numbers are
**invented**.

In the flu season, everybody who comes to the **puskesmas** (the public health
centre of a subdistrict) with fever and cough is swabbed. Those with flu are the
cases, those without it the controls. Both groups chose to come, so they share the
habit of seeking care. This is the **test-negative design**. It takes for
granted that the vaccine does not change the chance of the *other* illnesses.

**Vaccine effectiveness** is the share of the risk that is gone in the
vaccinated: a risk ratio of 0.6 is an effectiveness of 40%. Here an odds ratio
stands in for that ratio.

{{% lectures/walkthrough id="3" %}}
How effective was the invented vaccine?
<!--slot-->

1.  Of 100 people with flu, 20 were vaccinated. Their odds:

    20 / 80 = 0.25

2.  Of 300 with something else, 100 were vaccinated:

    100 / 200 = 0.50

3.  Divide one by the other, and take the result from 1.

    0.25 / 0.50 = 0.50

    1 − 0.50 = 0.50

{{% lectures/result %}}

Against flu that brings people in, the invented vaccine is 50%
effective, with plausible values from 14% to
71%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
flu <- c(vaccinated = 20, not = 80)       # invented
other_ill <- c(vaccinated = 100, not = 200) # invented
or_v <- (flu[["vaccinated"]] / flu[["not"]]) /
  (other_ill[["vaccinated"]] / other_ill[["not"]])
ci_v <- exp(log(or_v) + c(-1.96, 1.96) *
              sqrt(sum(1 / flu) + sum(1 / other_ill)))
ve <- 1 - or_v
c(odds_ratio = or_v, effectiveness = ve,
  low = 1 - ci_v[2], high = 1 - ci_v[1])
```

       odds_ratio effectiveness           low          high 
        0.5000000     0.5000000     0.1371430     0.7102649 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That is not half of the vaccinated protected and half not. It compares two
groups, and nobody drew lots for the vaccine, so those who took it may differ in
age or health.

{{% lectures/deeper %}}
What the test-negative design takes for granted
<!--slot-->

Two assumptions carry it.[^4] The vaccine does not change the chance of the
other illnesses that bring people in. And it works as well in people who come to
a clinic as in those who stay at home; otherwise the result speaks only for
those who come.

The analysis should also allow for the calendar: people swabbed when no flu is
about add controls but could never have been cases, and vaccination rises during
a season. A test that misses flu puts cases among the controls. The formula is

$$VE = 1 - OR$$

{{% /lectures/deeper %}}

## Ratios, not yet causes

So, can we find a cause by starting from the sick? We can find the **link**,
from far fewer people, if the controls are well chosen. In our replay somebody
else had done the waiting; a real study saves it because the cases are already
there.

With controls from the wrong door the link vanished. With a partner of the same
age and sex it shrank. Something besides blood pressure may differ between those
compared.

We have ratios. Are they causes? Next, smokers who seem to fare better than they
should: [The Smokers Looked Fine](/lectures/community-epidemiology/confounding/).

[^1]: Vandenbroucke, J. P., & Pearce, N. (2012). Case-control studies: basic
    concepts. *International Journal of Epidemiology*, 41(5), 1480-1489.
    <https://doi.org/10.1093/ije/dys147>

[^2]: Wacholder, S., McLaughlin, J. K., Silverman, D. T., & Mandel, J. S.
    (1992). Selection of controls in case-control studies. I. Principles.
    *American Journal of Epidemiology*, 135(9), 1019-1028.
    <https://doi.org/10.1093/oxfordjournals.aje.a116396>

[^3]: Doll, R., & Hill, A. B. (1950). Smoking and carcinoma of the lung. *BMJ*,
    2(4682), 739-748. <https://doi.org/10.1136/bmj.2.4682.739>

[^4]: Jackson, M. L., & Nelson, J. C. (2013). The test-negative design for
    estimating influenza vaccine effectiveness. *Vaccine*, 31(17), 2165-2168.
    <https://doi.org/10.1016/j.vaccine.2013.02.053>
