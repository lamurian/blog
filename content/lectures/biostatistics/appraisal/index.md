---
title: Would You Believe This Study?
description: >-
  The doctor wants to publish what we found, under a tempting headline. Before
  anyone else reads it, you review it as a stranger would: who the patients
  were, what was measured, how often we tried, how big the effect is, and what
  else could explain it.
date: 2020-12-14T00:00:00.000Z
weight: 100
tags:
  - study-design
  - hypothesis
  - r
math: true
aliases:
  - /lectures/biostat-ukrida/13-appraisal/
  - /lectures/biostat-ukrida/13-appraisal/slide/
  - /note/biostat-ukrida/13-appraisal/
  - /lectures/biostat-ukrida/14-presenting/
  - /lectures/biostat-ukrida/14-presenting/slide/
  - /note/biostat-ukrida/14-presenting/
  - /note/biostat-ukrida/14-presenting/slide/
params:
  kind: lecture
---


The doctor puts two printed pages on your desk. "The draft. Read it as if a
stranger had sent it to you."

The first page has a headline. **Chest pain in exercise means far higher odds of
heart disease.** Under it stand a large effect and a very small p-value, a
measure of surprise. It rests on [the folder](/lectures/biostatistics/intro/),
the 303 rows of patients examined at the Cleveland Clinic in the 1980s.

The second page is a plan. From next year, patients with high cholesterol join
the exercise programme and are measured again after six months, and a
fall will show that the programme works. In
[the rehearsal](/lectures/biostatistics/independence/#a-rehearsal), the made-up
year of such a programme for 60 of the folder's patients, there is such a fall.

## The quick read says yes

A reviewer in a hurry checks only the sums, like adding up a restaurant bill
without asking who ordered what. Ours add up, once the diagnosis column is
repaired as in
[The Label That Lied](/lectures/biostatistics/independence/).

The **odds** of a disease are the number of patients with it for each one
without. With chest pain in exercise, the odds of disease are
7.6 times as high as without it, which is the **odds ratio**. In
the rehearsal, cholesterol is 21 mg/dL lower after six months.
Both come with small p-values, and the reviewer in a hurry accepts.

That review would be worthless, because nobody doubted the arithmetic. A small
p-value says that data like these would be surprising if there were no
difference. It is *not* the chance that the finding is a fluke, and it does not
say who was studied, what was measured or what else could explain the result.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
pain <- table(exang = heart$exang, disease = heart$disease)
odds <- pain[, "TRUE"] / pain[, "FALSE"]
odds[["1"]] / odds[["0"]]      # odds ratio
```

    [1] 7.568022

``` r
chisq.test(pain)$p.value
```

    [1] 7.454409e-14

``` r
followup <- read.csv("../../data/followup.csv") # simulated
fall <- followup$chol_0 - followup$chol_6
mean(fall)
```

    [1] 21.33333

``` r
t.test(followup$chol_0, followup$chol_6, paired = TRUE)$p.value
```

    [1] 2.338806e-09

{{% /lectures/code %}}

## Who are these people?

The pain goes with disease among patients who were already being examined at
one hospital because somebody suspected a problem.[^1] So
46% of them have the disease.

In the street that share would surely be far lower, and then the same pain means
something else, much as a cough means one thing on a chest ward and another on a
bus. In our folder, a patient with the pain has the disease
77 times in 100. In a crowd where
only 5 in 100 are ill, a share made up for the sum, it would be about
17 times in 100.

{{% lectures/deeper %}}
The sum for the invented crowd
<!--slot-->

Among all with disease in our folder, the share who reported the pain is the
**sensitivity**, 55%. Among all without, the share who reported
none is the **specificity**, 86%. With them we can count a
crowd of 10,000 people, of whom 500 are ill.

- Of the 500 ill, 55% have the pain:
  275 people.
- Of the 9,500 well, 14% have it too:
  1,324 people.
- So 275 of the 1,599 with the pain are
  ill: 17%.

The sum supposes that the pain is as common among the ill, and among the well,
out there as in the folder. It may not be, if doctors sent people for examination
partly *because* of this pain.

This is **Bayes' theorem**. Write \(s\) for the share who are ill, \(a\) for
the sensitivity and \(b\) for the specificity:

$$P(\text{ill} \mid \text{pain}) = \frac{a s}{a s + (1 - b)(1 - s)}$$

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
sensitivity <- pain["1", "TRUE"] / sum(pain[, "TRUE"])
specificity <- pain["0", "FALSE"] / sum(pain[, "FALSE"])
given_pain <- function(share) {
  hit <- sensitivity * share
  false_alarm <- (1 - specificity) * (1 - share)
  hit / (hit + false_alarm)
}
c(here = given_pain(mean(heart$disease)),
  rarer = given_pain(0.05))
```

         here     rarer 
    0.7676768 0.1721440 

{{% /lectures/code %}}

## Was it recorded right?

A column heading is only something that somebody typed.
[The Label That Lied](/lectures/biostatistics/independence/) found one that was
wrong, and a stranger would repeat the check, matching patients with the original
file on six measurements. In all 303 matched rows, a 1 in the folder's
diagnosis column means *no* disease.

Had we trusted the column, we would have published an odds ratio of
0.13. Below 1 means lower odds, so the pain would seem to
*protect* against heart disease, with the same tiny p-value. This copy is widely
shared, and nothing in it would have warned us.

The copy has smaller faults too, namely hidden blanks, one patient twice and one
missing. From here on we count 302 people.

{{% lectures/code %}}

``` r
original <- read.csv("../../data/cleveland.csv")
key <- c("age", "sex", "trestbps", "chol", "thalach", "oldpeak")
both <- merge(heart, original, by = key)
table(target = both$target, disease = both$num > 0)
```

          disease
    target FALSE TRUE
         0     0  138
         1   165    0

``` r
wrong <- table(heart$exang, heart$target == 1)
(wrong[2, 2] / wrong[2, 1]) / (wrong[1, 2] / wrong[1, 1])
```

    [1] 0.1321349

``` r
c(ca_is_4 = sum(heart$ca == 4), thal_is_0 = sum(heart$thal == 0))
```

      ca_is_4 thal_is_0 
            5         2 

``` r
# Are these exactly the values that the original leaves empty?
all((both$ca.x == 4) == is.na(both$ca.y))
```

    [1] TRUE

``` r
all((both$thal.x == 0) == is.na(both$thal.y))
```

    [1] TRUE

``` r
sum(duplicated(heart))
```

    [1] 1

``` r
in_copy <- do.call(paste, heart[key])
original[!do.call(paste, original[key]) %in% in_copy,
         c("age", "sex", "chol", "num")]
```

        age sex chol num
    185  60   0  305   1

``` r
patients <- unique(heart)
patients$ca[patients$ca == 4] <- NA
patients$thal[patients$thal == 0] <- NA
nrow(patients)
```

    [1] 302

{{% /lectures/code %}}

## Nobody planned the size

A study is a fishing net, and its size sets the mesh. Small fish mostly slip
through, and an empty haul does not mean an empty pond. A good study chooses its
mesh beforehand. We took the 302 patients we had, which is allowed
if we say so.

It is tempting to write that cholesterol, which the doctor first blamed for the
pain, "does not differ" between the ill and the well. With at least
138 patients in each group, we had an 80% chance of
detecting a true difference of about 18 mg/dL. That chance is the
study's **power** ([How Sure, How Many?](/lectures/biostatistics/power/)).

The 95% confidence interval for the difference in average cholesterol runs from
3 mg/dL lower in the ill to 20 higher. That is
not a finding of "no difference", since none and 15 both fit.

{{% lectures/code %}}

``` r
spread <- sd(patients$chol)
power.t.test(n = 138, sd = spread, power = 0.8)$delta
```

    [1] 17.51644

``` r
power.t.test(delta = 10, sd = spread, power = 0.8)$n
```

    [1] 421.415

``` r
ill <- patients$chol[patients$disease]
well <- patients$chol[!patients$disease]
t.test(ill, well)$conf.int
```

    [1] -3.220465 20.113891
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}

## How often did we try?

The draft reports one comparison, out of 13 columns we could have compared with
disease. A p-value below 0.05 is usually called "significant". Testing at that
line is like rolling a 20-sided die for each column, which comes up "significant"
one time in 20 even with nothing going on. So we make up 20 columns of random
numbers, test each against disease, and do the whole thing 2,000 times.

{{% lectures/keynumber %}}
64%
<!--slot-->

of those rounds had at least one column of pure noise that was "significant".

{{% /lectures/keynumber %}}

Try enough things and something will be fit to publish. Of the 13 real columns,
11 pass that line. The
[**Bonferroni** correction](/lectures/statistics/multiplicity/) is stricter and
divides 0.05 by the number of tests, and
9 still pass, chest pain in exercise
among them. The main comparison and the correction should have been named
*before* anybody looked. They were not, so this study is **exploratory**, and its
findings are leads to test.

{{% lectures/code %}}

``` r
set.seed(13)
findings <- replicate(2000, {
  p <- replicate(20, {
    noise <- rnorm(nrow(patients)) # pure chance
    t.test(noise ~ patients$disease)$p.value
  })
  sum(p < 0.05)
})
mean(findings >= 1)
```

    [1] 0.641

``` r
table(findings)
```

    findings
      0   1   2   3   4   5 
    718 752 390 110  25   5 

``` r
numbers <- c("age", "trestbps", "chol", "thalach", "oldpeak")
codes <- c("sex", "cp", "fbs", "restecg", "exang", "slope",
           "ca", "thal")
p_values <- c(
  sapply(patients[numbers], function(x)
    t.test(x ~ patients$disease)$p.value),
  sapply(patients[codes], function(x)
    fisher.test(table(x, patients$disease))$p.value))
c(below_0.05 = sum(p_values < 0.05),
  bonferroni = sum(p_values < 0.05 / length(p_values)),
  holm = sum(p.adjust(p_values, "holm") < 0.05))
```

    below_0.05 bonferroni       holm 
            11          9         11 

{{% /lectures/code %}}

## Is it big enough to matter?

An odds ratio of 7.6 sounds like "more than seven times as
likely", which it does not mean. Counting patients shows why.

<figure id="fig-icons">
<img src="figures/fig-icons-1.svg" alt="Two square grids of 100 dots. In the grid for patients with exercise pain, 77 dots are filled, for disease. In the grid for patients without it, 31 dots are filled." loading="lazy">
<figcaption>Figure 1: Heart disease in about 77 of 100 patients with the pain, and in 31 of 100 without it.</figcaption>
</figure>

There are two ways to squeeze <a href="#fig-icons" class="quarto-xref">Figure 1</a> into one number, and they disagree.

{{% lectures/walkthrough id="1" %}}
How can one finding be both 2.5 times and 7.5 times?
<!--slot-->

1.  Take the share with disease, with the pain and without it.

    76 of 99 = 77%

    62 of 203 = 31%

2.  Divide them. This is the **risk ratio**.

    77% / 31% =
    2.5

3.  Now take the odds, ill for each one well.

    76 / 23 = 3.30

    62 / 141 = 0.44

4.  Divide those. This is the odds ratio.

    3.30 / 0.44 =
    7.5

{{% lectures/result %}}

With the pain, disease is 2.5 times as
common. Its odds are 7.5 times as high
(7.6 while the repeated row was in). Only the first means "times
as likely".

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(p_1\) the share with disease among those with pain and \(p_0\) among those
without:

$$\text{risk ratio} = \frac{p_1}{p_0}$$

$$\text{odds ratio} = \frac{p_1 / (1 - p_1)}{p_0 / (1 - p_0)}$$

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

The two drift apart when the disease is common, as it is here. The difference in
shares is 46 percentage points (95%
confidence interval 35 to 57). The
effect is large and still no diagnosis, since 45% of the
patients with disease had no such pain.[^2]

{{% lectures/code %}}

``` r
pain <- table(exang = patients$exang, disease = patients$disease)
ill_n <- pain[c("1", "0"), "TRUE"]
total <- rowSums(pain)[c("1", "0")]
share <- ill_n / total
share                             # with pain, without
```

            1         0 
    0.7676768 0.3054187 

``` r
share[["1"]] / share[["0"]]       # risk ratio
```

    [1] 2.513522

``` r
prop.test(ill_n, total)$conf.int  # difference in shares
```

    [1] 0.3501749 0.5743412
    attr(,"conf.level")
    [1] 0.95

``` r
min(chisq.test(pain)$expected)    # all counts well above 5
```

    [1] 45.23841

``` r
library(ggplot2)
per_100 <- round(100 * share[c("1", "0")])
icons <- expand.grid(x = 1:10, y = 10:1, group = 1:2)
icons$state <- ifelse(rep(1:100, 2) <= rep(per_100, each = 100),
                      "disease", "no disease")
icons$group <- factor(icons$group, labels =
  c("With exercise pain", "Without it"))
ggplot(icons, aes(x, y, colour = state, shape = state)) +
  geom_point(size = 2.2, stroke = 0.8) +
  facet_wrap(~group) +
  coord_equal() +
  scale_colour_manual(
    values = c("disease" = "#8a4b00", "no disease" = "#0f7981")) +
  scale_shape_manual(values = c("disease" = 16, "no disease" = 1)) +
  labs(x = NULL, y = NULL, colour = NULL, shape = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Something walks in with the pain

Perhaps the patients with pain are simply older, or more often men. Something
that comes before both the pain and the disease, and links them, is a
[confounder](/lectures/biostatistics/hypothesis/). The remedy is to compare like
with like, which the logistic regression of
[Predicting Yes or No](/lectures/biostatistics/glm/), a model of the chance of
disease, does by calculation.

The kind of chest pain is another matter. It did not come first. It is a name for
the patient's own complaint, and it overlaps with what we are testing.

<figure id="fig-adjust">
<img src="figures/fig-adjust-1.svg" alt="Three points with horizontal intervals. For exercise pain alone the odds ratio is 7.5. Among patients of the same age and sex it is 7.3. With the same kind of chest pain as well it drops to 3.4. All three intervals lie to the right of 1." loading="lazy">
<figcaption>Figure 2: Holding the kind of chest pain fixed lowers the odds ratio a lot, not to 1 (no link). Lines are 95% confidence intervals.</figcaption>
</figure>

In <a href="#fig-adjust" class="quarto-xref">Figure 2</a>, holding age and sex fixed changes little. With the kind of pain
held fixed too, the odds ratio falls to 3.4 (95% confidence
interval 1.8 to 6.7), so pain in
exercise and the kind of pain tell partly the same story. But
3.4 also answers a new question, which is what pain in
exercise adds once the complaint has its name. Neither number is the true one,
and the draft must say which it reports. Both are associations, and we can only
hold fixed what is in the folder.

{{% lectures/deeper %}}
Behind the numbers: size, tests and model
<!--slot-->

**The size.** To have an 80% chance of finding a difference in cholesterol of
10 mg/dL, we would need about 422 patients in each group.

**The 13 comparisons.** The measurements are compared with a t-test, and the
groups are large enough to bear a skewed column. The coded columns are compared
with Fisher's exact test. Holm's method, which is less strict than Bonferroni's,
keeps all 11 results. With 20 independent
tests of pure noise, theory expects at least one finding with probability
<span class="lc-nowrap">\(1 - 0.95^{20}\),</span> which is 64%. The age and heart rate pair that
we found by poking about in
[Predicting Yes or No](/lectures/biostatistics/glm/) belongs on the same list: it
was the best of six tries.

**The three odds ratios.** The model needs one row per patient, which we now
have, and enough patients with disease for its six estimated effects:
138 are plenty. It draws age as a straight line on the
scale of the log of the odds. Adding a curve did not improve it detectably
(<span class="lc-nowrap">\(p = 0.36\)),</span> which is
no proof that the line is exactly straight. The kind of pain enters as three yes
or no columns, each compared with the patients without symptoms.

**Repeating it.** To get our numbers, a stranger needs the source of the file,
the code from the first line to the last, the starting points for the random
numbers (the seeds) and the version of R, here 4.3.3.

**Why the kind of pain overlaps.** "Typical angina", for one, is by definition
pain that exertion brings on. Yet the names mislead:
80 of the
99 patients with pain in exercise are filed as having
no symptoms ("asymptomatic"), and that group has the largest share of disease.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
crude <- glm(disease ~ exang, binomial, patients)
age_sex <- update(crude, . ~ . + age + sex)
full <- update(age_sex, . ~ . + factor(cp))
ratios <- sapply(list(crude, age_sex, full), function(m)
  exp(c(coef(m)[["exang"]], confint(m)["exang", ])))
dimnames(ratios) <- list(c("odds_ratio", "low", "high"),
                         c("alone", "age_sex", "and_cp"))
round(ratios, 1)
```

               alone age_sex and_cp
    odds_ratio   7.5     7.3    3.4
    low          4.4     4.1    1.8
    high        13.3    13.5    6.7

``` r
# Does age need a curve?
curved <- update(full, . ~ . + I(age^2))
anova(full, curved, test = "LRT")[2, "Pr(>Chi)"]
```

    [1] 0.3616813

``` r
library(ggplot2)
kinds <- c("Exercise pain\nalone", "Same age\nand sex",
           "Same kind of\nchest pain too")
shown <- data.frame(t(ratios),
                    model = factor(kinds, levels = rev(kinds)))
ggplot(shown, aes(odds_ratio, model)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.2,
                orientation = "y") +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.1f", odds_ratio)), vjust = -0.8) +
  scale_x_log10(breaks = c(1, 2, 4, 8, 16), limits = c(0.9, 16)) +
  labs(x = "Odds ratio", y = NULL)
```

{{% /lectures/code %}}

## Would they have fallen anyway?

That leaves the second page. "I know," says the doctor. "You told me it needs
patients who do not take part. That doubles the work. Show me what it buys."

The plan takes patients because their cholesterol is 240 mg/dL or higher.

A reading is a usual level plus the day's luck. In a class that sits two
tests, the top scorers on the first mostly do a little worse on the second,
though nobody forgot anything. Choose patients *because* they read high, and you
collect many whose luck was high. On average the luck does not repeat. This is
[**regression to the mean**](/lectures/statistics/error/).

To see it, we make up 100,000 people whose readings spread like our patients',
treat nobody, and measure each twice. We do not know how much a reading
**wobbles** from day to day, so we try 10, 20 and 30 mg/dL.

<figure id="fig-rtm">
<img src="figures/fig-rtm-1.svg" alt="Three falling lines of average change against first reading, one for each size of day-to-day wobble. All cross zero near 246 mg/dL. To the right of the line at 240, changes turn negative further on. The wobble of 30 falls furthest, to nearly minus 30 at the far right, and the wobble of 10 stays near zero." loading="lazy">
<figcaption>Figure 3: Artificial people, never treated: high first readings tend to fall, more so when readings wobble more.</figcaption>
</figure>

In <a href="#fig-rtm" class="quarto-xref">Figure 3</a>, everybody right of the line at 240 would have been chosen. On
average they "improve" by about 6 mg/dL if the wobble is 20, and
13 if it is 30.

{{% lectures/takeaway %}}

People chosen for a high first reading read 6 to 13
mg/dL lower the second time, with no treatment at all.

{{% /lectures/takeaway %}}

That is what the comparison group buys. In a real study nobody could tell how
much of a fall is the choosing, the season, diet, a new pill or the programme. A
second group, chosen the same way and preferably by lot, falls by all of these
except the last. The rehearsal's own fall was written into it by the program that made it up, and says nothing about exercise.

{{% lectures/deeper %}}
The invented people, and the paired test
<!--slot-->

Each invented person has a usual level, and each reading adds a fresh dose of
luck to it. The wobble is the standard deviation of that luck. The usual levels
get just enough spread that single readings have the average and spread of our
patients'. The average first and second reading of those who first read 240 or
more are in the code of this section.

The script that made up the rehearsal takes each starting value, luck and all,
subtracts an average fall and adds noise. So this particular fall holds no
regression to the mean. A real study has no script to read.

The paired t-test compares each patient with themselves. It gives a fall of
21 mg/dL, with a 95% confidence interval of 15
to 27. It assumes independent patients and differences roughly
shaped like a bell, and nothing here speaks against either.

{{% lectures/code %}}

``` r
t.test(followup$chol_0, followup$chol_6, paired = TRUE)$conf.int
```

    [1] 15.26743 27.39924
    attr(,"conf.level")
    [1] 0.95

``` r
shapiro.test(fall)$p.value # no sign against normality
```

    [1] 0.6801742

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
usual_mean <- mean(patients$chol)
again <- function(wobble) {
  set.seed(7)
  usual <- rnorm(1e5, usual_mean, sqrt(spread^2 - wobble^2))
  first <- usual + rnorm(1e5, 0, wobble)
  second <- usual + rnorm(1e5, 0, wobble)
  chosen <- first >= 240
  c(first = mean(first[chosen]), second = mean(second[chosen]))
}
sapply(c(wobble_10 = 10, wobble_20 = 20, wobble_30 = 30), again)
```

           wobble_10 wobble_20 wobble_30
    first   283.6670  283.6989  283.7250
    second  282.2406  278.0874  271.2005

``` r
change_by_first <- function(wobble) {
  set.seed(7)
  usual <- rnorm(1e5, usual_mean, sqrt(spread^2 - wobble^2))
  first <- usual + rnorm(1e5, 0, wobble)
  second <- usual + rnorm(1e5, 0, wobble)
  middle <- seq(170, 330, 20)
  band <- cut(first, seq(160, 340, 20), labels = middle)
  data.frame(first = middle, wobble = factor(wobble),
             change = c(tapply(second - first, band, mean)))
}
bands <- do.call(rbind, lapply(c(10, 20, 30), change_by_first))
ggplot(bands, aes(first, change, colour = wobble, shape = wobble,
                  linetype = wobble)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_vline(xintercept = 240, linewidth = 0.3) +
  geom_line() +
  geom_point(size = 2.5) +
  annotate("text", x = 244, y = 17, hjust = 0, label = "240") +
  scale_colour_manual(
    values = c("#484d54", "#0f7981", "#8a4b00")) +
  labs(x = "First reading (mg/dL)",
       y = "Average change (mg/dL)", colour = "Wobble (mg/dL)",
       shape = "Wobble (mg/dL)", linetype = "Wobble (mg/dL)")
```

{{% lectures/then %}}
The invented people, and the paired test
{{% /lectures/then %}}
{{% /lectures/code %}}

## Would it happen again?

Everything comes from one hospital, decades ago, and even the risk model of
[Predicting Yes or No](/lectures/biostatistics/glm/) was judged only on patients
it learnt from. Whether any of it holds elsewhere or today, only new patients can
tell.

We can at least hand a stranger our data and code, so that they get *our*
numbers. Repeating a calculation does not make it true, but it lets the stranger
find a mistake.

## The honest version

The doctor crosses out the headline and writes a title above it. *Chest pain in
exercise and heart disease in the records of one hospital, an exploratory look.*

<div class="table-scroll">

| Tempting | Honest |
|:-----------------------------------|:-----------------------------------|
| 303 patients | 302 different people, sent for examination |
| Column taken on trust | Reversed diagnosis column corrected |
| Odds ratio 7.6, p \< 0.001 | Disease in 77% with the pain, 31% without |
| Far higher odds | Same age, sex, kind of pain: odds ratio 3.4 (95% interval 1.8 to 6.7) |
| A fall shows that the programme works | Judged against a comparison group chosen by lot |
| The pain means disease | The pain goes with disease in these patients. To be tested in new ones |

</div>

The right-hand column is duller, and it is the one that the clinic can defend.
The doctor signs it.

## A page to keep

1.  **Question.** Asked before looking?
2.  **Patients.** Who got in, who is missing, are they like yours?
3.  **Measurement.** Do columns mean what they say? Blanks, repeats, codes?
4.  **Size.** Planned? What could it not see?
5.  **Tries.** How many, and all reported?
6.  **Test.** Fits the design? Assumptions checked?
7.  **Effect.** How big, with what interval? Odds or risk?
8.  **Other causes.** Confounding, chance, the way patients were chosen.
9.  **Comparison.** Without one, no credit.
10. **Again.** Data and code open? Seen in new patients?

{{% lectures/deeper %}}
Five questions for revision
<!--slot-->

**1.** A study reports <span class="lc-nowrap">\(p = 0.03\).</span> Which is right?

- Option (a): there is a 3% chance that the null hypothesis is true.
- Option (b): there is a 97% chance that we are right to reject it.
- Option (c): if the null hypothesis were true, a result at least this extreme
  would turn up in 3% of studies like this one.

Only (c). The p-value is computed *assuming* the null hypothesis, so it can give
neither the probability of that hypothesis, as (a) claims, nor the chance that
rejecting it is right, as (b) claims. It rests on the assumptions of the test,
and says nothing about the size of an effect.

**2.** What are <span class="lc-nowrap">\(\alpha\),</span> \(\beta\) and power, and how are they
tied?

\(\alpha\) is the chance of rejecting the null hypothesis when it is true (a
type I error, the false alarm). \(\beta\) is the chance of failing to reject it
when a difference of a given size is real (a type II error, the missed case).
Power is <span class="lc-nowrap">\(1 - \beta\),</span> the chance of catching that difference. The false alarm
rate is <span class="lc-nowrap">\(\alpha\),</span> not <span class="lc-nowrap">\(1 - \alpha\).</span> We choose <span class="lc-nowrap">\(\alpha\);</span> \(\beta\) follows
from it, the sample size, the size of the difference and the spread. With the
same patients, a smaller \(\alpha\) means a larger <span class="lc-nowrap">\(\beta\).</span>

**3.** Ten students are 170 cm tall on average. Two of them, each exactly 170 cm,
leave the room. What is the average of the rest?

Still 170 cm. The total was 1,700, so eight students share
<span class="lc-nowrap">\(1700 - 340 = 1360\),</span> and <span class="lc-nowrap">\(1360 / 8 = 170\).</span> Removing values equal to the mean
never moves it. The standard deviation does change: the same sum of squared
distances is now divided by 7 instead of 9, so it grows, unless everybody was
170 cm. Our repeated row is not at the mean. Its cholesterol is
175, so removing it moves the mean from
246.26 to 246.50.

**4.** You have two yes-or-no variables. Which test do you use when each patient
appears once, and which when the same patients are asked twice?

For different patients in each group (**unpaired**), use the chi-squared test of
independence on the two by two table, or Fisher's exact test when expected counts
are small (a common rule: below 5). Each patient must count once, which is one
more reason to drop a repeated row.

For the same patients twice (**paired**), use **McNemar's test**. It looks only
at the patients who changed. When few did, compare the two directions of change
with an exact binomial test, as here with chest pain in exercise at the start and
after six months in the rehearsal.

Of the 15 patients of the rehearsal who changed,
13 lost the pain and 2 gained it. A
binomial test compares one proportion with a fixed value, here the 0.5 expected
if both directions were equally likely.

**5.** Which tests compare means or groups, with and without the assumption of a
bell curve?

<div class="table-scroll">

| Design                | Bell curve assumed      | Rank based              |
|:----------------------|:------------------------|:------------------------|
| One sample, or pairs  | t-test                  | Wilcoxon signed-rank    |
| Two separate groups   | Welch t-test            | Mann-Whitney (rank-sum) |
| Three or more groups  | ANOVA                   | Kruskal-Wallis          |
| Three or more repeats | Repeated-measures ANOVA | Friedman                |

</div>

All need independent patients (or pairs). The left column also wants roughly
normal values, differences or residuals. Classical ANOVA wants similar spreads,
and its repeated form similar spreads of the changes between any two times. The
right column drops the bell curve but compares ranks, *not means*. The
signed-rank test also assumes differences spread evenly around their centre, and
Mann-Whitney speaks of medians only if both groups have the same shape. See
[Do the Sick Differ?](/lectures/biostatistics/par-meandiff/) and
[When the Bell Curve Breaks](/lectures/biostatistics/nonpar-meandiff/).

{{% lectures/code %}}

``` r
changed <- table(start = followup$angina_0,
                 end = followup$angina_6)
changed
```

         end
    start  0  1
        0 38  2
        1 13  7

``` r
binom.test(changed["0", "1"],
           changed["0", "1"] + changed["1", "0"])$p.value
```

    [1] 0.007385254

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## What does a typical patient look like?

The doctor takes [the plan for the clinic's own study](/lectures/biostatistics/power/)
out of the drawer, puts the second page with it, and opens the folder once more.
"On your first morning I asked you what a typical patient looks like. What would
you say now?"

{{% lectures/table %}}
<div class="table-scroll">

| Typical patient           | No disease |     Disease |
|:--------------------------|-----------:|------------:|
| Age                       |         52 |          58 |
| Men                       |        56% |         83% |
| Usual chest pain          | not angina | no symptoms |
| Highest heart rate        |        161 |         142 |
| Cholesterol (mg/dL)       |      234.5 |         249 |
| Dip in heart tracing (mm) |        0.2 |         1.4 |

</div>
<!--slot-->
Medians, and the commonest kind of chest pain. Cholesterol barely differs.
{{% /lectures/table %}}

That morning you [answered](/lectures/biostatistics/intro/) with one description
for everybody. Now you would say that there is no single typical patient, and
give two. You would add that these people were sent for examination in one
place, that one row was a copy, some values were blanks, and the
diagnosis was upside down. No average knew that. And the least typical of them
all, the woman of 67 with a cholesterol of
564, was copied correctly and had no heart disease.

The doctor puts the folder on the shelf. Next year's records will
be the clinic's own.

{{% lectures/code %}}

``` r
aggregate(cbind(age, chol, thalach, oldpeak) ~ disease,
          data = patients, FUN = median)
```

      disease age  chol thalach oldpeak
    1   FALSE  52 234.5     161     0.2
    2    TRUE  58 249.0     142     1.4

``` r
round(100 * prop.table(table(patients$disease, patients$cp), 1))
```

           
             0  1  2  3
      FALSE 24 25 41 10
      TRUE  75  7 13  5

``` r
aggregate(cbind(sex, exang) ~ disease, patients, mean)
```

      disease       sex     exang
    1   FALSE 0.5609756 0.1402439
    2    TRUE 0.8260870 0.5507246

{{% /lectures/code %}}

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^2]: [Predicting Yes or No](/lectures/biostatistics/glm/) had 30%
    with disease among those without the pain, and an odds ratio of 7.6. It
    counted the repeated row. Without it they are 31% and 7.5.
