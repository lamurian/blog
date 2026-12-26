---
title: The Same Question, Another Person
description: >-
  People told of a heart condition score higher on a depression questionnaire.
  Before we compare the scores, we check that the questions work as the same
  ruler in both groups, and find one question that does not quite: being tired.
date: 2026-12-26T00:00:00.000Z
weight: 90
tags:
  - psychology
  - measurement
  - factor-analysis
  - r
math: true
params:
  kind: lecture
---


The doctor has two numbers. Adults who have been told of a heart condition score
higher on a depression questionnaire than adults who have not. "So they are more
depressed," says the doctor.

"Or it is another ruler," says the psychologist.

Think of two kitchen scales. One of them shows 200 grams when nothing is on it.
The other is marked in pounds, although you believe that it shows kilograms. Put
a bag of flour on each and the numbers differ. The flour may differ too, but you
cannot tell until you have checked the scales.

A questionnaire can be a scale of this kind. "I feel tired" may mean a poor week
to one person, and a body that cannot climb stairs to another. Today we ask
whether the nine questions of the **PHQ-9** work in the same way for people with
and without a heart condition. The PHQ-9 asks how often something bothered you
in the last two weeks, from 0 (not at all) to 3 (nearly every day), and its sum
runs from 0 to 27.

We use one tool from [Now Commit to It](/lectures/stats-in-psych/cfa/): a
**factor model**. In it a hidden quantity, here called depression, drives the
answers. A **loading** says how strongly a question follows the hidden quantity,
and CFI, RMSEA and SRMR say how well the model fits.

The people are adults in the United States, who answered an interviewer in a
national health survey.[^1] They are not our patients. The file holds every
adult of 20 or older who had ever been told of coronary heart disease or a heart
attack and answered all nine questions, and as many others **matched** on sex and
age. Matching makes the groups alike in these two things. It also means that no
share in this chapter is the share in any population.

## The doctor runs a t-test

The quick way is to add the nine answers and compare the two means with a
[t-test](/lectures/biostatistics/par-meandiff/).

The mean total is 4.38 with a heart condition and
2.71 without, a difference of
1.67 points (95% CI 1.41 to
1.92). If the two true means were equal, a difference
this large would almost never turn up. The doctor stops here.

The test compares the numbers on two dials. It takes for granted that a point
means the same on both, and nothing in its output can say whether that is so.
The survey also sampled people in clusters and with unequal chances. We ignore
this all through the chapter, so the true uncertainty is probably larger than
shown.

{{% lectures/code %}}

``` r
nhanes <- read.csv("../../data/nhanes.csv")
nhanes$group <- factor(nhanes$heart,
  labels = c("no heart condition", "heart condition"))
questions <- paste0("phq", 1:9)
nhanes$total <- rowSums(nhanes[questions])
table(nhanes$group)
```

    no heart condition    heart condition 
                  2527               2527 

``` r
naive <- t.test(total ~ group, data = nhanes)
naive
```

        Welch Two Sample t-test

    data:  total by group
    t = -12.708, df = 4704.9, p-value < 2.2e-16
    alternative hypothesis: true difference in means between group no heart condition and group heart condition is not equal to 0
    95 percent confidence interval:
     -1.923936 -1.409662
    sample estimates:
    mean in group no heart condition    mean in group heart condition 
                            2.714681                         4.381480 

{{% /lectures/code %}}

## Three ways for a ruler to differ

A factor model lets us say what "the same ruler" means. Three things can differ
between groups, and each is a step of a test.

1.  **Which questions belong together.** In both groups the nine answers should
    follow one hidden quantity. This step is called **configural** invariance.
2.  **The marks on the ruler.** A step of one unit in the hidden quantity should
    raise an answer by the same amount in both groups. These are the loadings,
    and the step is called **metric** invariance.
3.  **The zero of the ruler.** Two people at the same hidden level should give,
    on average, the same answer. In the model this is the **intercept** of each
    question, and the step is called **scalar** invariance.

<a href="#fig-lines" class="quarto-xref">Figure 1</a> draws one question for two groups.

<figure id="fig-lines">
<img src="figures/fig-lines-1.svg" alt="Three panels with a solid and a dashed line rising from left to right. In the first the lines lie on each other. In the second the dashed line is steeper. In the third the lines are parallel and the dashed line lies higher." loading="lazy">
<figcaption>Figure 1: A drawing, not data. The expected answer to one question against the hidden level, for two groups, in three cases.</figcaption>
</figure>

Each step that passes allows one more kind of comparison.

<div class="table-scroll">

| Held equal across groups | What you may then compare |
|------------------------------------|------------------------------------|
| nothing but the pattern (configural) | no numbers yet; only that both groups have one such factor |
| loadings (metric) | relations: slopes and covariances of the hidden quantity |
| loadings and intercepts (scalar) | also the means of the hidden quantity |

</div>

The doctor wants to compare means, so we need the third row.

{{% lectures/code %}}

``` r
library(ggplot2)
cases <- c("same ruler", "other marks (slope)",
           "other zero (start)")
drawing <- expand.grid(hidden = c(-2, 2), group = c("A", "B"),
                       case = factor(cases, cases))
b <- drawing$group == "B"
slope <- 0.5 + 0.25 * (b & drawing$case == cases[2])
start <- 1.2 + 0.6 * (b & drawing$case == cases[3])
drawing$answer <- start + slope * drawing$hidden
ggplot(drawing, aes(hidden, answer, colour = group,
                    linetype = group)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~case) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Hidden level", y = "Expected answer")
```

{{% /lectures/code %}}

## Fit the same model three times

`lavaan` fits one model to several groups at once, and `group.equal` says what
must be the same in each. `MLR` is maximum likelihood with standard errors and
tests that allow for answers that are far from bell-shaped. It assumes that
people answer independently.

`std.lv = TRUE` sets the unit of the hidden quantity: in the group without a
heart condition it has mean 0 and standard deviation (SD) 1. Once loadings and
intercepts are held equal, the other group gets a mean and a spread of its own,
in that unit.

First look at the model with nothing held equal. Are the loadings alike?

Every question follows the hidden quantity in both groups, and the two columns
look much alike. The last one is item 9, which asks about thoughts of being
better off dead or of self-harm. In a real clinic, a person follows up any answer
to it above "not at all" the same day.

Now the fit of the three models, and how much it changes from step to step.

Read the first row before the others. With everything free, CFI is
0.943 and RMSEA 0.076. A
single factor describes these answers reasonably, and no better than that. The
later steps are judged against this starting point.

Holding the loadings equal costs almost nothing. Holding the intercepts equal
too lowers CFI by 0.0039. RMSEA even improves
a little. It counts misfit for each degree of freedom, so constraints that add
little misfit can lower it.

{{% lectures/code %}}

``` r
library(lavaan)
model <- paste("depression =~",
               paste(questions, collapse = " + "))
model
```

    [1] "depression =~ phq1 + phq2 + phq3 + phq4 + phq5 + phq6 + phq7 + phq8 + phq9"

``` r
fit <- function(..., spec = model)
  cfa(spec, data = nhanes, group = "group",
      estimator = "MLR", std.lv = TRUE, ...)
configural <- fit()
metric <- fit(group.equal = "loadings")
scalar <- fit(group.equal = c("loadings", "intercepts"))
```

``` r
items <- c("little interest", "feeling down", "sleep", "tired",
  "appetite", "feeling a failure", "concentration",
  "slow or restless", "death or self-harm")
std <- standardizedSolution(configural)
loadings <- matrix(std$est.std[std$op == "=~"], nrow = 9,
  dimnames = list(items, levels(nhanes$group)))
round(loadings, 2)
```

                       no heart condition heart condition
    little interest                  0.64            0.69
    feeling down                     0.74            0.79
    sleep                            0.51            0.59
    tired                            0.65            0.63
    appetite                         0.53            0.61
    feeling a failure                0.65            0.71
    concentration                    0.63            0.63
    slow or restless                 0.53            0.59
    death or self-harm               0.49            0.48

``` r
what <- c("cfi.robust", "rmsea.robust", "srmr",
          "chisq.scaled", "df.scaled")
fits <- list(configural = configural, metric = metric,
             scalar = scalar)
shown <- t(sapply(fits, fitMeasures, what))
round(shown, 3)
```

               cfi.robust rmsea.robust  srmr chisq.scaled df.scaled
    configural      0.943        0.076 0.037      390.264        54
    metric          0.942        0.071 0.041      386.907        62
    scalar          0.938        0.069 0.043      440.894        70

``` r
round(diff(shown[, 1:3]), 4) # change from the step before
```

           cfi.robust rmsea.robust   srmr
    metric    -0.0002       -0.005 0.0035
    scalar    -0.0039       -0.002 0.0017

{{% /lectures/code %}}

## Two tests, two answers

There is also a formal test. `lavTestLRT()` asks whether each set of constraints
makes the fit worse than chance would.

Each row compares a model with the one above. `Df diff` counts the constraints
added, `Chisq diff` is the **scaled** difference, corrected as `MLR` requires,
and `Pr(>Chisq)` is its p-value. The note warns that the column `Chisq` itself is
the uncorrected statistic. Do not subtract it by hand.

The metric step gives \(p\) = 0.35: we have no evidence
that the loadings differ. The scalar step gives \(p\) below 0.001. So the test
says that the intercepts are not all equal, and the change in CFI,
0.0039, looks small. Which is right?

Both, because they answer different questions. The chi-squared test asks whether
the constraints are **exactly** true. With 5,054
people it can see a very small departure, and almost no ruler is exact. The
change in CFI asks how much **worse the description** gets, and in simulations
it depended little on the number of people.[^2]

The habit in psychology is to accept a step if CFI falls by no more than 0.01.
Cheung and Rensvold proposed changes in CFI and two related measures for this
purpose, and Chen studied such limits further.[^3] A review reports that Chen
suggested as a companion a rise in RMSEA of no more than 0.015.[^4] These
are habits with some evidence, not laws. The same review finds no agreement on
the best limits, and notes that others have proposed 0.002 for CFI. By that
stricter rule, our scalar step fails. So we do not stop at the summary.

{{% lectures/code %}}

``` r
lrt <- lavTestLRT(configural, metric, scalar)
lrt
```

    Scaled Chi-Squared Difference Test (method = "satorra.bentler.2001")

    lavaan NOTE:
        The "Chisq" column contains standard test statistics, not the
        robust test that should be reported per model. A robust difference
        test is a function of two standard (not robust) statistics.
     
               Df   AIC   BIC   Chisq Chisq diff Df diff Pr(>Chisq)    
    configural 54 86603 86955  922.60                                  
    metric     62 86614 86915  950.06      8.936       8     0.3477    
    scalar     70 86661 86909 1012.55     58.688       8  8.426e-10 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

{{% /lectures/code %}}

## Which question is off?

`lavTestScore()` takes every equality in the scalar model and asks how much the
chi-squared would drop if that one were freed.

One line stands out. The intercept of `phq4`, "feeling tired or having little
energy", has a statistic of 41.8. The next largest is
8.4. Treat the small p-values further down with
care: we ran 18 tests on many people, and `lavaan` computes this one without the
`MLR` correction, as a warning says when you run it. You will also meet **modification indices**
(`modindices()`). They ignore equality constraints, so for this question the
score test is the tool.

A picture shows the same thing. For each question, how far apart are the two
groups, and how far apart would the scalar model put them?

<figure id="fig-items">
<img src="figures/fig-items-1.svg" alt="Nine rows of questions. In most rows the observed circle and the model's cross lie close together. In the row tired the circle lies far to the right of the cross, and in the row sleep somewhat to the right." loading="lazy">
<figcaption>Figure 2: US adults: difference in the mean answer to each question, heart condition minus none, as observed and as the scalar model expects it.</figcaption>
</figure>

The scalar model lets the two groups' means differ only through the hidden
quantity. In <a href="#fig-items" class="quarto-xref">Figure 2</a> most crosses lie near their circles. For tiredness the
observed gap is clearly larger than the model can give. Sleep is further out
too, by less, and some questions about mood fall short of their crosses.

{{% lectures/code %}}

``` r
off <- function(m) {
  pars <- parTable(m)
  test <- lavTestScore(m)$uni
  row <- match(test$lhs, pars$plabel)
  intercept <- pars$op[row] == "~1"
  data.frame(
    item = ifelse(intercept, pars$lhs[row], pars$rhs[row]),
    held = ifelse(intercept, "intercept", "loading"),
    X2 = round(test$X2, 1),
    p = round(test$p.value, 3))[order(-test$X2), ]
}
head(off(scalar), 5)
```

       item      held   X2     p
    13 phq4 intercept 41.8 0.000
    12 phq3 intercept  8.4 0.004
    4  phq4   loading  8.4 0.004
    5  phq5   loading  6.5 0.011
    11 phq2 intercept  6.5 0.011

``` r
apart <- function(x) unname(diff(tapply(x, nhanes$group, mean)))
expected <- fitted(scalar)
dots <- data.frame(
  item = factor(items, rev(items)),
  gap = c(sapply(nhanes[questions], apart),
          expected[[2]]$mean - expected[[1]]$mean),
  what = rep(c("observed", "scalar model"), each = 9))
ggplot(dots, aes(gap, item, shape = what, colour = what)) +
  geom_point(size = 3, stroke = 1.2) +
  scale_shape_manual(values = c(16, 4)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Difference in mean answer (points)", y = NULL,
       shape = NULL, colour = NULL)
```

{{% /lectures/code %}}

## Free one intercept

A model in which some, but not all, constraints hold is called **partial**
invariance. `group.partial` names the ones to set free.

Partial invariance brings CFI to 0.941, within
0.001 of the metric
model. The chi-squared test still objects (\(p\) =
0.007), so some of the other constraints are probably not
exactly true either.

The two intercepts of `phq4` are 0.63 and
0.78. At the same hidden level, people with a heart
condition answer the tiredness question
0.15 points higher, on its scale of 0 to 3. Eight
questions out of nine still anchor the comparison. One rule of thumb asks that
more than half of them do.[^5]

{{% lectures/code %}}

``` r
partial <- fit(group.equal = c("loadings", "intercepts"),
               group.partial = "phq4 ~ 1")
fits$partial <- partial
round(t(sapply(fits, fitMeasures, what[1:3])), 4)
```

               cfi.robust rmsea.robust   srmr
    configural     0.9425       0.0763 0.0374
    metric         0.9423       0.0714 0.0409
    scalar         0.9384       0.0694 0.0426
    partial        0.9413       0.0682 0.0414

``` r
lavTestLRT(metric, partial)
```

    Scaled Chi-Squared Difference Test (method = "satorra.bentler.2001")

    lavaan NOTE:
        The "Chisq" column contains standard test statistics, not the
        robust test that should be reported per model. A robust difference
        test is a function of two standard (not robust) statistics.
     
            Df   AIC   BIC  Chisq Chisq diff Df diff Pr(>Chisq)   
    metric  62 86614 86915 950.06                                 
    partial 69 86621 86876 970.70     19.453       7   0.006881 **
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
subset(parameterEstimates(partial),
       lhs == "phq4" & op == "~1", c(group, est, se))
```

       group   est    se
    23     1 0.630 0.018
    52     2 0.782 0.022

{{% /lectures/code %}}

## What it does to the score

A practitioner needs to know how much the odd question moves the answer. The line `~1` is the mean of the hidden quantity in the heart
group, and `~~` its variance.

With all intercepts equal, the heart group stands
0.43 SD higher on the hidden quantity. With tiredness set
free, it stands 0.40 SD higher (95% CI
0.31 to 0.49). The SD is that
of the group without a heart condition.

The same can be put in points of the total score. A part of the gap comes through
the hidden quantity: its mean times the sum of the loadings. Another part is the
extra of the freed intercept.

In the partial model, 1.45 points come through the
hidden quantity and 0.15 from tiredness itself. The
second is about 9% of the observed
1.67. The model totals stay a little below the observed gap,
because a model with constraints does not reproduce every mean.

So the doctor's t-test was not far wrong. In SDs of the group without a heart
condition, the gap in sums is 0.42, and in the
hidden quantity 0.40. Without the check, we could not have
known that.

The variance in the heart group is 1.82 against 1. Its
members differ more among themselves, at least on this linear ruler.

{{% lectures/code %}}

``` r
hidden <- function(m) {
  p <- parameterEstimates(m)
  p[p$lhs == "depression" & p$group == 2 & p$op != "=~",
    c("op", "est", "ci.lower", "ci.upper")]
}
hidden(scalar)
```

       op   est ci.lower ci.upper
    48 ~~ 1.823    1.519    2.127
    58 ~1 0.435    0.345    0.524

``` r
hidden(partial)
```

       op   est ci.lower ci.upper
    48 ~~ 1.824    1.519    2.130
    58 ~1 0.403    0.314    0.491

``` r
points <- function(m) {
  e <- lavInspect(m, "est")
  c(through_hidden = sum(e[[1]]$lambda) * e[[2]]$alpha[1],
    extra_of_tired = sum(e[[2]]$nu - e[[1]]$nu))
}
parts <- rbind(scalar = points(scalar),
               partial = points(partial))
round(cbind(parts, model_total = rowSums(parts),
            observed = diff(naive$estimate)), 2)
```

            through_hidden extra_of_tired model_total observed
    scalar            1.57           0.00        1.57     1.67
    partial           1.45           0.15        1.61     1.67

{{% /lectures/code %}}

## Why would tiredness be different?

A likely story is easy to tell. A weak heart makes people tired, and so can some
of the medicines given for it. Such a person may tick "nearly every day" with no
change in mood. The story fits the result, but the data do not show it. The file
has no record of drugs or of how well the heart pumps, and the survey was taken
once. An extra in one intercept tells us *that* the question behaves differently,
not *why*.

It also depends on the model. In the same survey, Patel and colleagues preferred
two factors: a bodily one (sleep, tiredness, appetite) and one for the other six
questions.[^6] We can try theirs.

Two factors fit better than one (metric CFI
0.965 against
0.942). With them the scalar step costs CFI
0.0002, and the statistic for the intercept of
`phq4` shrinks to 6.9. The loading of `phq4` now tops the
list. The heart group is higher by 0.53 SD on the
bodily factor and 0.37 SD on the other. Part of what
looked like one odd question may be a bodily side that is raised more than mood.

{{% lectures/code %}}

``` r
two <- "somatic =~ phq3 + phq4 + phq5
  mood =~ phq1 + phq2 + phq6 + phq7 + phq8 + phq9"
two_metric <- fit(spec = two, group.equal = "loadings")
two_scalar <- fit(spec = two,
                  group.equal = c("loadings", "intercepts"))
two_cfi <- sapply(list(metric = two_metric,
                       scalar = two_scalar),
                  function(f) fitMeasures(f, "cfi.robust")[[1]])
round(two_cfi, 4)
```

    metric scalar 
    0.9651 0.9649 

``` r
head(off(two_scalar), 3)
```

       item      held   X2     p
    2  phq4   loading 12.8 0.000
    3  phq5   loading  7.7 0.006
    11 phq4 intercept  6.9 0.008

``` r
subset(parameterEstimates(two_scalar),
       group == 2 & op == "~1" & lhs %in% c("somatic", "mood"),
       c(lhs, est, ci.lower, ci.upper))
```

           lhs   est ci.lower ci.upper
    63 somatic 0.528    0.435    0.621
    64    mood 0.372    0.281    0.462

{{% /lectures/code %}}

## Treating the answers as ordered

Answers from 0 to 3 are [ordered steps](/lectures/stats-in-psych/ordinal/), and
we have treated them as numbers. With `ordered =`, `lavaan` supposes a smooth
quantity behind each answer, cut at three **thresholds**. These take the place
of intercepts. The thresholds are held equal first, then the loadings as well.
With `parameterization = "theta"`, the noise of each item is fixed at 1 in the
first group and, once thresholds are equal, free in the second. With both held
equal, the hidden quantity again carries the whole difference in level between
the groups, which is the counterpart of the scalar step.

Neither step is rejected at 0.05, though the second comes close. CFI does not get
worse from the first model to the last. This CFI is computed another way, so do
not compare it with the values above, and we do not carry the 0.01 habit over
without thought.

Now give tiredness its own thresholds and loading in the heart group. Its noise
must then be fixed in both groups, or the model cannot be estimated.

Freeing tiredness helps here too, but faintly (\(p\) = 0.04),
and we chose that item after the first analysis.
The heart group's mean goes from 0.47 to
0.43 SD when it is set free. That is nearly the same
move as before, from 0.43 to
0.40. The spread is another matter: the variance in the
heart group is 1.00, against
1.82 in the linear model. The wider spread there may well
come from the floor, where many people answer 0 and the group with fewer zeros
looks more varied.

{{% lectures/code %}}

``` r
ordinal <- function(..., spec = model)
  cfa(spec, data = nhanes, group = "group", std.lv = TRUE,
      ordered = questions, parameterization = "theta", ...)
o_free <- ordinal()
o_thr <- ordinal(group.equal = "thresholds")
o_both <- ordinal(group.equal = c("thresholds", "loadings"))
lavTestLRT(o_free, o_thr, o_both)
```

    Scaled Chi-Squared Difference Test (method = "satorra.2000")

    lavaan NOTE:
        The "Chisq" column contains standard test statistics, not the
        robust test that should be reported per model. A robust difference
        test is a function of two standard (not robust) statistics.
     
           Df AIC BIC  Chisq Chisq diff Df diff Pr(>Chisq)  
    o_free 54         282.93                                
    o_thr  71         292.56     24.067      17    0.11762  
    o_both 79         320.39     15.105       8    0.05714 .
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
steps <- list(free = o_free, thresholds = o_thr, both = o_both)
round(sapply(steps,
  function(f) fitMeasures(f, "cfi.scaled")[[1]]), 3)
```

          free thresholds       both 
         0.983      0.982      0.987 

``` r
own <- paste(model, "\n phq4 ~~ c(1, 1) * phq4")
o_part <- ordinal(spec = own,
  group.equal = c("thresholds", "loadings"),
  group.partial = c("depression =~ phq4",
                    paste0("phq4 | t", 1:3)))
lavTestLRT(o_part, o_both)
```

    Scaled Chi-Squared Difference Test (method = "satorra.2000")

    lavaan NOTE:
        The "Chisq" column contains standard test statistics, not the
        robust test that should be reported per model. A robust difference
        test is a function of two standard (not robust) statistics.
     
           Df AIC BIC  Chisq Chisq diff Df diff Pr(>Chisq)  
    o_part 76         313.56                                
    o_both 79         320.39     8.2223       3    0.04163 *
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
hidden(o_both)
```

        op   est ci.lower ci.upper
    111 ~~ 0.998    0.851    1.145
    130 ~1 0.466    0.390    0.542

``` r
hidden(o_part)
```

        op   est ci.lower ci.upper
    111 ~~ 1.035    0.863    1.207
    130 ~1 0.426    0.336    0.516

{{% /lectures/code %}}

## Where else the ruler is checked

The same three steps are routine wherever scores are compared. Between men and
women. Between countries and languages, where a translated phrase may be stronger
or weaker than the original. And in the **same people over time**, for example
before and after therapy. Therapy teaches people new words for what they feel, so
the ruler may move while the patient does.

Patel and colleagues checked the PHQ-9 in 31,366 adults of the same survey, up to
2016, across sex, race and ethnicity, and level of education. With ordered
answers and their two factors, they concluded that invariance held, down to equal
noise in the items (**strict** invariance, which latent means do not
need[^7]). They did not compare people with and without heart disease.

## The sentence for a paper

> In a multi-group confirmatory factor analysis (`MLR`) of the PHQ-9 in
> 5,054 US adults matched on sex and age, one
> factor showed configural fit of CFI 0.943 and RMSEA
> 0.076. Constraining loadings and then intercepts
> changed CFI by -0.0002 and
> -0.0039. The intercept of the tiredness item was higher
> in adults told of a heart condition; with it freed (partial scalar invariance),
> their latent mean was 0.40 SD higher (95% CI
> 0.31 to 0.49).

Report which constraints you freed and how you chose them. We chose after
looking, so the partial model is a finding to repeat in new data.

The **common misreading** is "invariance holds, so the groups do not differ".
Invariance is about the ruler. Our ruler held well enough, and the groups differ
by 0.40 SD. The reverse is as wrong: a large difference in
scores does not show that the ruler is bent. Nor does invariance show that the
questionnaire measures depression, or why anyone scores higher.

## What we tell the doctor

"More depressed, or another ruler?" Mostly the same ruler. One factor holds in
both groups, the marks are alike, and with one intercept freed the comparison of
means stands. In this survey, people told of a heart condition do report more of
what these questions measure. These are screening answers, and none of them is a
diagnosis.

One question looks odd: being tired. It adds a little to the heart group's score
beyond what the other questions lead us to expect.

"Of course they are tired," says the doctor. "Their hearts are sick." Perhaps.
How much does that one question tell us about mood, in a person with a sick heart?
We take the question apart, answer by answer, in
[Is a Tired Heart a Sad Heart?](/lectures/stats-in-psych/irt/)

[^1]: National Center for Health Statistics. *National Health and
    Nutrition Examination Survey*, 2005 to 2018 and 2021 to 2023.
    <https://wwwn.cdc.gov/nchs/nhanes/>. US government public use files, without
    a DOI, to be used for statistics only. We use
    [an extract of 5,054 adults](/lectures/data/nhanes.csv).

[^2]: Cheung, G. W., & Rensvold, R. B. (2002). Evaluating goodness-of-fit
    indexes for testing measurement invariance. *Structural Equation Modeling*,
    9(2), 233-255. <https://doi.org/10.1207/S15328007SEM0902_5>

[^3]: Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of
    measurement invariance. *Structural Equation Modeling*, 14(3), 464-504.
    <https://doi.org/10.1080/10705510701301834>

[^4]: Putnick, D. L., & Bornstein, M. H. (2016). Measurement invariance
    conventions and reporting: the state of the art and future directions for
    psychological research. *Developmental Review*, 41, 71-90.
    <https://doi.org/10.1016/j.dr.2016.06.004>

[^5]: The rule is by Steenkamp and Baumgartner (1998), as reported in the
    review by Putnick and Bornstein.

[^6]: Patel, J. S., Oh, Y., Rand, K. L., Wu, W., Cyders, M. A., Kroenke, K.,
    & Stewart, J. C. (2019). Measurement invariance of the Patient Health
    Questionnaire-9 (PHQ-9) depression screener in U.S. adults across sex,
    race/ethnicity, and education level: NHANES 2005-2016. *Depression and
    Anxiety*, 36(9), 813-823. <https://doi.org/10.1002/da.22940>

[^7]: Again the review by Putnick and Bornstein.
