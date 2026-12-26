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


The doctor drops a few printed pages on your desk. "We are going to publish.
Read it first, and read it as if a stranger had sent it to you."

The pages carry a headline: **Chest pain in exercise means far higher odds of
heart disease, and our exercise programme lowers cholesterol.** Under it are two
large effects and two very small p-values.

The first result comes from the 303 rows of our folder. The second comes from a
follow-up of 60 of those patients that is **simulated**: those six months never
happened.

## The quick read says yes

A reviewer in a hurry only checks that the numbers come out. The label stays
repaired, as we left it in
[chapter 5](/lectures/biostatistics/independence/).

The odds of disease are 7.6 times as high
with exercise chest pain, and cholesterol fell by 21 mg/dL in
the simulated follow-up. Small p, big effect, accept.

That review would be worthless, because nobody doubted the arithmetic. A small
p-value says that data like these would be surprising if
there were no difference. It does not say who the patients were, whether they
were measured correctly, how many other things were tried, or what else could
have produced the difference.

**Checkpoint.** A study reports <span class="lc-nowrap">\(p = 0.03\).</span> Which is right?  
(a) There is a 3% chance that the null hypothesis is true.  
(b) There is a 97% chance that we are right to reject it.  
(c) If the null hypothesis were true, a result at least this extreme would turn
up in 3% of studies like this one.

<details>
<summary>
Answer
</summary>

Only (c). The p-value is computed *assuming* the null hypothesis, so it can
give neither the probability of that hypothesis, as (a) claims, nor the chance
that rejecting it is right, as (b) claims. It rests on the assumptions of the
test, and says nothing about the size of an effect.

</details>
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

"Does exercise chest pain go with heart disease?" is a fair question. But among
whom? These patients were
already being examined at one hospital, the Cleveland Clinic, in the 1980s,
because somebody suspected a problem.[^1] So
46% of them have the disease.

That share does not describe people in the street, where it would surely be far
lower, and the meaning of a positive answer changes with it. Among all with disease, the share who reported pain is
the **sensitivity**. Among all without, the share who reported none is the
**specificity**. Bayes' theorem turns the two into the chance of disease given
pain, at any starting share. We try the share here and an invented 5%.

Here, a patient with exercise pain has the disease
77 times in 100. In a crowd where
5 in 100 are ill, it would be 17, and even that
assumes that sensitivity and specificity carry over. They may not. If doctors
sent people for examination partly *because* of exercise pain, then pain looks
commoner here than outside, among the ill and the well alike.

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

Do the columns mean what they claim?
[Chapter 5](/lectures/biostatistics/independence/) found one that does not,
and a reviewer repeats the check. We have the original file from the same
source, and match patients on six measurements.

In every row, `target` 1 means *no* disease. Had we believed the name of the
column, this is the odds ratio we would have published.

Chest pain in exercise would *protect* against heart disease, with the same tiny
p-value. This copy is widely shared, and no code would complain to anyone who
used it.

The codes 4 and 0 are really holes. One patient is in the copy twice, and one
of the original file is not in it at all. From here on we count each patient
once, mark the holes as missing, and report the absent one.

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

A good study says beforehand how small a difference it wants to catch, and
takes enough patients for that. We took the 302 we had. That is allowed, if we
say so and ask what such a number can see.

The doctor's first idea was about cholesterol. It is tempting to add to the
draft that cholesterol "does not differ" between patients with and without
disease. Suppose we want an 80% chance of finding a true difference, testing at
0.05. The smaller of our two groups has 138 patients. What difference could 138
per group find, and how many would we need for one of 10 mg/dL?

With this many patients we had an 80% chance of catching a difference of about
18 mg/dL. For
10 mg/dL we would need about
422 patients in
each group. The 95% interval for the difference in means runs from
-3 to
20 mg/dL. "No difference" is not what we
found. We found that we cannot tell: none, or one of 15, would both fit.

**Checkpoint.** What are <span class="lc-nowrap">\(\alpha\),</span> \(\beta\) and power, and how are they tied?

<details>
<summary>
Answer
</summary>

\(\alpha\) is the chance of rejecting the null hypothesis when it is true (a
type I error, the false alarm). \(\beta\) is the chance of failing to reject it
when a difference of a given size is real (a type II error, the missed case).
Power is <span class="lc-nowrap">\(1 - \beta\),</span> the chance of catching that difference. The false alarm
rate is <span class="lc-nowrap">\(\alpha\),</span> not <span class="lc-nowrap">\(1 - \alpha\).</span> We choose <span class="lc-nowrap">\(\alpha\);</span> \(\beta\) follows
from it, the sample size, the size of the difference and the spread. With the
same patients, a smaller \(\alpha\) means a larger <span class="lc-nowrap">\(\beta\).</span> See
[How Sure, How Many?](/lectures/biostatistics/power/).

</details>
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

The draft reports one comparison with disease, out of 13 columns we could have
compared. To see why that matters, we make up 20 columns of random numbers, test
each against disease, count the "findings", and do it all 2,000 times.

In 64% of the rounds, at least one column of
pure noise was "significant". Theory expects <span class="lc-nowrap">\(1 - 0.95^{20}\),</span> which is
64%. Try enough things and you will have something
to publish. The age and heart rate pair of the
[last chapter](/lectures/biostatistics/glm/), the best of six, belongs on
the same list. Now the real columns, with a t-test for measurements (the groups are
large enough to bear a skewed column) and Fisher's exact test for codes.

The **Bonferroni** correction divides 0.05 by the number of tests, and
9 of the
11 results survive it. Holm's method, which is less
strict, keeps all of them. Exercise pain survives either. The lesson is to name
the main comparison, and the correction, *before* looking. We did not, so the
honest word for this study is **exploratory**.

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
likely". It does not mean that. Compare the shares themselves.

With pain, 77% have the disease; without it,
31%. That is
2.5 times as likely, and a difference of
46 points (95% interval
35 to
57). Odds and risk drift apart
when the outcome is common, as it is here. (The last chapter had 30% without
pain and an odds ratio of 7.6. Those counted the repeated row, and without it
they are 31% and 7.5.) The effect is large, and still
far from a diagnosis:
45% of the patients with disease had no such
pain.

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

{{% /lectures/code %}}

## Something walks in with the pain

The headline says the pain "means" higher odds. Perhaps the patients with pain
simply differ in other ways. They may be older, or more often men. Age and sex
come before both the pain and the disease, so they could be
[confounders](/lectures/biostatistics/hypothesis/).

The kind of chest pain, `cp`, is something else. It is not a separate thing that
came first. It is a name for the patient's own complaint, and the names overlap
with what we are testing: typical angina, for one, is by definition pain that
exertion brings on. We add it too, but holding it fixed asks a new question. The
tool is the logistic regression of the
[last chapter](/lectures/biostatistics/glm/).

The model needs one row per patient, which we now have, and enough patients with
disease for its six estimated effects, and 138 are plenty.
It draws age as a straight line on the log-odds, and adding a curve did not
improve it detectably.

<figure id="fig-adjust">
<img src="figures/fig-adjust-1.svg" alt="Three points with horizontal intervals on a logarithmic axis. Alone, the odds ratio is about 7.5. With age and sex held fixed it is about 7.3. With kind of chest pain added it drops to about 3.4. All three intervals lie to the right of 1." loading="lazy">
<figcaption>Figure 1: Odds ratio of disease for exercise chest pain, with 95% intervals, before and after holding other things fixed. A value of 1 would mean no association.</figcaption>
</figure>

Age and sex change little: the odds ratio goes from
7.5 to 7.3. With kind of chest
pain held fixed as well, it falls to 3.4 (95% interval
1.8 to 6.7). The two columns tell
partly the same story, though not as the names might suggest. Of the
99 patients with exercise pain,
80 are listed under `cp` as
asymptomatic (code 0), the group with the most disease.

So the two odds ratios answer two questions. The first compares patients with and
without exercise pain when we know nothing else about their complaint. The last
compares patients whose pain was already given the same name, and asks what
exercise pain adds. Neither is the true one, and the draft must say which it
reports. Both are associations, and we can only hold fixed what is in the folder.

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
shown <- data.frame(t(ratios), model = factor(
  c("Alone", "+ age, sex", "+ kind of pain"),
  levels = c("+ kind of pain", "+ age, sex", "Alone")))
ggplot(shown, aes(odds_ratio, model)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.2,
                orientation = "y") +
  geom_point(size = 3) +
  scale_x_log10(breaks = c(1, 2, 4, 8, 16), limits = c(0.9, 16)) +
  labs(x = "Odds ratio (log scale)", y = NULL)
```

{{% /lectures/code %}}

## Would they have fallen anyway?

Now the second claim, from the **simulated** follow-up. Its 60 patients were
chosen because their cholesterol was 240 or higher, and there is no group
without the programme. Both facts matter.

A measurement is a usual level plus the luck of the day. Choose people *because*
they read high, and you collect many whose luck was high that day. Measure again
and the luck does not repeat. This is **regression to the mean**, and no
programme is needed for it. To see it, invent 100,000 people, give nobody any
treatment, and measure each twice. Their readings have the mean and spread of
ours. Part of that spread is real difference between people, and part is the
**wobble**: the standard deviation of one person's readings from one day to
another. We do not know it for cholesterol here, so we try three values.

The chosen people "improve" without having done anything: by about
6 mg/dL if the wobble is 20, and 13 if it is
30.

Who falls depends on what the first measurement read. We cut the same invented
people into bands by their first value and average the change in each.

<figure id="fig-rtm">
<img src="figures/fig-rtm-1.svg" alt="Three falling lines of average change against first reading, one for each wobble. All cross zero near 246 mg/dL. To the right of the line at 240, changes turn negative; the wobble of 30 falls furthest, to nearly minus 30 at the far right, and the wobble of 10 stays near zero." loading="lazy">
<figcaption>Figure 2: Simulated people with no treatment, measured twice. High first readings are followed on average by a fall and low ones by a rise, more so when a reading wobbles more.</figcaption>
</figure>

Our follow-up fell by 21 mg/dL, more than the chosen people did
above. That does not rescue the headline. We cannot tell how much of a fall like this is
the choosing, the season, a change of diet, a new pill, or the programme. (The
script that invented the follow-up takes each starting value, luck and all,
subtracts an average fall and adds noise. So this fall holds no regression to the
mean, but a real study has no script to read.) Only a comparison group, chosen the same way and preferably by lot, can
separate the programme from the rest.

The paired test itself was sound. It assumes independent patients and
differences roughly shaped like a bell, and nothing here speaks against
either.

A correct test on a design that cannot answer.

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
  scale_colour_manual(
    values = c("#484d54", "#0f7981", "#8a4b00")) +
  labs(x = "First measurement (mg/dL)",
       y = "Average change (mg/dL)", colour = "Wobble",
       shape = "Wobble", linetype = "Wobble")
```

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

## Would it happen again?

Everything here comes from one hospital, decades ago. Whether it holds
elsewhere, today, or in people nobody sent for examination, only new patients
can tell, and we have not studied any. The risk model of the last chapter was
likewise judged only on the patients it learnt from.

What we can offer is that someone else gets *our* numbers from our data: the
source of the file, the code from the first line to the last, the random seeds,
and the version of R (4.3.3 here). Repeating a calculation does not
make it true. It does let a stranger find the mistake.

## The honest version

<div class="table-scroll">

|  | The tempting one | The honest one |
|:-----------------------|:-----------------------|:-----------------------|
| Title | Exercise chest pain means far higher odds of heart disease | Exercise chest pain and heart disease: an exploratory look at one hospital's records |
| Patients | 303 patients | 302 different patients examined for suspected disease, Cleveland, 1980s |
| Data | (not mentioned) | Public copy with a reversed diagnosis column, corrected against the original |
| Finding | Odds ratio 7.6, p \< 0.001 | Disease in 77% with pain and 31% without. Odds ratio between patients of the same age, sex and kind of pain: 3.4 (95% interval 1.8 to 6.7) |
| Programme | Lowers cholesterol, p \< 0.001 | Simulated data: a fall of 21 mg/dL with no comparison group. No effect of the programme can be claimed |
| Conclusion | The pain means disease, and the programme works | The pain goes with disease in these patients. To be tested in new ones |

</div>

The second is duller. It is also the one you can defend.

## A page to keep

1.  **Question.** What was asked, and was it asked before looking?
2.  **Patients.** Who got in, and how? Who is missing? Do they resemble yours?
3.  **Measurement.** Do the columns mean what they say? Holes, repeats, codes?
4.  **Size.** Was it planned? What could a study this size not see?
5.  **Tries.** How many comparisons were made, and were they all reported?
6.  **Test.** Does it fit the design, and were its assumptions checked?
7.  **Effect.** How big, in plain units, with what interval? Odds or risk?
8.  **Other causes.** Confounding, chance, the way patients were chosen.
9.  **Comparison.** Compared with what? Without a control, no credit.
10. **Again.** Are data and code available? Has anyone seen it in new patients?

## What does a typical patient look like?

The doctor reads the honest version and opens the folder. "When you
started here, I asked you what a typical patient looks like. What would you say
now?"

On your first morning you [answered](/lectures/biostatistics/intro/) with
one description for everybody: 303 patients, two in three of them men, a median
cholesterol of 240.
Now you would say there is no single typical patient. Without disease, the typical patient
is about 52, more often than not a man, most often with pain that is not angina
(code 2), reaching 161 beats a minute. With disease: about 58, usually a man,
usually listed as having no chest pain to report (code 0), reaching 142, with
more ST depression. Cholesterol, where the doctor started, barely separates them.

You would add what took longest to learn: these people were sent for
examination in one place, one row was a copy, some values were holes, and the
diagnosis was upside down. No single average knew any of that.

The doctor closes the folder. "Your tests took one column at a time, and your
models a few. When I see a new patient, I think of the earlier one most like
them. Could a machine do that?"

Here this course ends. You can describe these patients, compare them, predict
something about them, and say how far to believe yourself. The doctor's question
opens the next one:
[Could a Machine Do That?](/lectures/artificial-intelligence/introduction/)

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

## Three questions for revision

The review does not need these, but an examiner may ask them.

**Checkpoint.** Ten students are 170 cm tall on average. Two of them, each
exactly 170 cm, leave the room. What is the average of the rest?

<details>
<summary>
Answer
</summary>

Still 170 cm. The total was 1,700, so eight students share
<span class="lc-nowrap">\(1700 - 340 = 1360\),</span> and <span class="lc-nowrap">\(1360 / 8 = 170\).</span> Removing values equal to the mean
never moves it. The standard deviation does change: the same sum of squared
distances is now divided by 7 instead of 9, so it grows, unless everybody was
170 cm.

Our repeated row is not at the mean. Its cholesterol is 175, so removing it
moves the mean from 246.26 to
246.5.

</details>

**Checkpoint.** You have two yes-or-no variables. Which test do you use when each
patient appears once, and which when the same patients are asked twice?

<details>
<summary>
Answer
</summary>

For different patients in each group (**unpaired**), use the chi-squared test of
independence on the two by two table, or Fisher's exact test when expected
counts are small (a common rule: below 5). Each patient must count once, which
is one more reason to drop a repeated row.

For the same patients twice (**paired**), use **McNemar's test**. It looks only
at the patients who changed. When few did, compare the two directions of change
with an exact binomial test, as here with chest pain at the start and after six
months in the *simulated* follow-up.

Of the 15 simulated patients who changed,
13 lost the pain and 2 gained it. A
binomial test compares one proportion with a fixed value, here the 0.5 expected
if both directions were equally likely.

</details>

**Checkpoint.** Which tests compare means or groups, with and without the
assumption of a bell curve?

<details>
<summary>
Answer
</summary>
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
and its repeated form similar spreads of the changes between any two times. The right column drops the bell curve but compares ranks, *not means*.
The signed-rank test also assumes differences spread evenly around their centre,
and Mann-Whitney speaks of medians only if both groups have the same shape. See
[Do the Sick Differ?](/lectures/biostatistics/par-meandiff/) and
[When the Bell Curve Breaks](/lectures/biostatistics/nonpar-meandiff/).

</details>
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

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
