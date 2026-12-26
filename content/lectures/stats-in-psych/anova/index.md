---
title: Two Groups, Many Visits
description: >-
  Counselled patients and called patients both feel better, so did counselling
  do more? A mixed ANOVA, a planned contrast and an analysis of covariance
  answer that, on a simulated trial with three visits.
date: 2026-12-26T00:00:00.000Z
weight: 30
tags:
  - psychology
  - r
  - hypothesis
math: true
params:
  kind: lecture
---


The doctor has the headline ready: the counselled patients end the trial lower
on the PHQ-9, a depression score from 0 to 27 on which more is worse. The
psychologist is not satisfied. "Both groups seem to feel better. Did the
counselled patients improve *more* than the others?"

The trial is **simulated**.[^1] In it, our patients were drawn by lot into
counselling or friendly phone calls, and filled in the PHQ-9 every week. It says
nothing about whether counselling works. It lets us practise an analysis that
fills psychology journals: two groups, the same people at several visits.

If you start here, you need to know what a t-test and an analysis of variance
do. [Do the Sick Differ?](/lectures/biostatistics/par-meandiff/) teaches both.
What a point on this score is worth, we asked in
[How Big Is a Point?](/lectures/stats-in-psych/effect/).

## One row for each patient

We take weeks 0, 6 and 12. With `calls` as the first level of `arm`, every
difference reads as counselling minus calls. Then we put the three scores of a
patient side by side.

Not everybody stayed to the end. For now we work with the
232 patients who have all three scores. The other
70 get their turn later.

{{% lectures/code %}}

``` r
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
therapy$arm <- factor(therapy$arm,
                      levels = c("calls", "counselling"))
three <- therapy[therapy$week %in% c(0, 6, 12),
                 c("patient", "arm", "week", "phq")]
wide <- reshape(three, idvar = c("patient", "arm"),
                timevar = "week", direction = "wide")
done <- wide[complete.cases(wide), ]
c(randomised = nrow(wide), complete = nrow(done))
```

    randomised   complete 
           302        232 

``` r
table(done$arm)
```

          calls counselling 
            110         122 

{{% /lectures/code %}}

## Two stars and no answer

Here is an analysis that you will meet in published papers. Test each arm
against itself, week 12 against week 0, with a paired t-test.

Both arms fell, the calls arm by 2.1 points
and the counselling arm by 5.0. Both p-values are
tiny. The tempting sentences are "both treatments work" or "counselling works
better, look at its p-value".

Neither follows. Each test asks whether the scores in one arm changed. Scores
can fall for many reasons, time being one, and no group of patients went without
any contact. Neither test ever compares the two arms.

The same habit has a second form: one arm is "significant", the other is not,
so the treatments differ. Let us try it where we know the answer. We draw two
small groups of 15 from the calls patients only. Both got exactly the same
treatment.

In 49% of the tries, exactly one of the two
identical groups is "significant". A careless report would say that the phone
calls worked in one group and failed in the other. Bland and Altman showed the
same with simulated trials, where this happened in up to half of them although
the treatments did not differ.[^2] It is not a rare slip. Among 513
neuroscience articles, 78 compared two effects properly and 79 did it by
comparing their significance.[^3]

To know whether two changes differ, we have to test the difference between them.

{{% lectures/code %}}

``` r
done$change <- done$phq.12 - done$phq.0
each_arm <- sapply(split(done$change, done$arm), function(x) {
  test <- t.test(x) # the same as a paired t-test
  c(mean = mean(x), low = test$conf.int[1],
    high = test$conf.int[2], p = test$p.value)
})
signif(t(each_arm), 3)
```

                 mean   low  high        p
    calls       -2.06 -2.78 -1.35 8.69e-08
    counselling -4.99 -5.62 -4.36 8.49e-31

``` r
calls <- done$change[done$arm == "calls"]
set.seed(1)
stars <- replicate(2000, {
  a <- t.test(sample(calls, 15, replace = TRUE))$p.value
  b <- t.test(sample(calls, 15, replace = TRUE))$p.value
  (a < 0.05) + (b < 0.05) # how many of the two are "significant"
})
table(stars) / 2000
```

    stars
         0      1      2 
    0.2515 0.4870 0.2615 

{{% /lectures/code %}}

## Look for parallel lines

First we look. Each thin line is one patient, and the thick line is the mean of
the arm.

<figure id="fig-patients">
<img src="figures/fig-patients-1.svg" alt="Two panels, calls and counselling, each full of thin grey lines that cross in all directions between 0 and about 22 points. In both panels the thick mean line falls, more steeply in the counselling panel." loading="lazy">
<figcaption>Figure 1: SIMULATED trial: PHQ-9 of every complete patient at three visits, and the mean of each arm (thick line).</figcaption>
</figure>

People differ enormously, and plenty of lines go up in both arms. Our question
is about the two thick lines. To compare their slopes, we put them on one
picture. We add a third, dotted line: the path of the counselled patients if
they had changed exactly as the called patients did.

<figure id="fig-parallel">
<img src="figures/fig-parallel-1.svg" alt="Two mean lines that start close together near 12 points. The calls line, with round points, falls to about 9.5. The counselling line, with triangles, falls to 7. A dotted line parallel to the calls line ends near 10, about three points above the counselling line." loading="lazy">
<figcaption>Figure 2: SIMULATED trial: mean PHQ-9 of each arm. The dotted line starts where counselling started and runs parallel to the calls.</figcaption>
</figure>

If counselling added nothing, its line would follow the dotted one, apart from
chance. It does not. At week 0 the counselled patients were
0.5 points higher than the called ones. At week 6
they were 1.5 points lower, and at week 12
2.5 points lower.

This departure from parallel lines is called an **interaction**: the change over
the weeks depends on the arm. The method that tests it is the **mixed factorial
ANOVA**. "Mixed" because it mixes two kinds of factor. The arm lies *between*
patients, since each patient is in one arm only. The week lies *within*
patients, since each is seen at every visit. The mixed *model* of
[a later chapter](/lectures/stats-in-psych/mixed/) is a different tool with a
similar name.

{{% lectures/code %}}

``` r
library(ggplot2)
colours <- c(calls = "#8a4b00", counselling = "#0f7981")
long <- three[three$patient %in% done$patient, ]
ggplot(long, aes(week, phq)) +
  geom_line(aes(group = patient), colour = "grey55",
            alpha = 0.3) +
  stat_summary(aes(colour = arm), fun = mean, geom = "line",
               linewidth = 1.8, show.legend = FALSE) +
  scale_colour_manual(values = colours) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  facet_wrap(~arm) +
  theme(panel.spacing = unit(2, "lines")) +
  labs(x = "Week", y = "PHQ-9 score")
```

``` r
means <- aggregate(phq ~ arm + week, data = long, FUN = mean)
start_gap <- diff(means$phq[means$week == 0])
parallel <- data.frame(week = c(0, 6, 12),
  phq = means$phq[means$arm == "calls"] + start_gap)
ggplot(means, aes(week, phq)) +
  geom_line(aes(colour = arm, linetype = arm), linewidth = 1) +
  geom_point(aes(colour = arm, shape = arm), size = 3) +
  geom_line(data = parallel, linetype = "dotted") +
  annotate("text", x = 9, y = 10.8, label = "if parallel") +
  scale_colour_manual(values = colours) +
  scale_x_continuous(breaks = c(0, 6, 12)) +
  labs(x = "Week", y = "Mean PHQ-9 score",
       colour = NULL, linetype = NULL, shape = NULL)
```

``` r
by_visit <- with(long, tapply(phq, list(arm, week), mean))
gap <- by_visit["counselling", ] - by_visit["calls", ]
round(gap, 2)
```

        0     6    12 
     0.47 -1.50 -2.45 

{{% /lectures/code %}}

## One command, two tables

R must be told what is a category. If `week` stays a number, `aov` fits one
straight slope instead of three separate visits. If `patient` stays a number, it
treats the identity number as a quantity, and the result is nonsense.

The formula `arm * week` asks for the arm, the week and their interaction.
`Error(patient / week)` says that the visits belong to patients.

There are two tables, called **strata**. Think of two sorting trays.

The first, `Error: patient`, holds the differences *between* patients, as if
each patient had been boiled down to one average score. Its `arm` line asks
whether that average differs between the arms. It is **not** our answer: the
average includes week 0, before anybody had been counselled. You get the same F
by squaring a t-test on the three-visit averages.

The second table, `Error: patient:week`, holds the changes *within* a patient.
Its `week` line asks whether the mean score changed over the visits, both arms
together. It did, and that says nothing about counselling.

The line `arm:week` is the answer: did the two arms change differently? `Df` is
2, for two steps between three visits. `Mean Sq` of this line divided by
`Mean Sq` of `Residuals` gives the `F value`. If the lines were truly parallel,
an F this large would be very rare, which is what `Pr(>F)` says. We reject the
hypothesis of parallel lines.

The lower `Residuals` row has a far smaller `Mean Sq` than the upper one,
because each patient's own level has been taken out. That is the gain from
measuring the same people again. Read the output from the bottom: with an
interaction, the lines above it are averages over things that differ, and should
not be sold as "the effect".

{{% lectures/code %}}

``` r
long$patient <- factor(long$patient)
long$week <- factor(long$week)
str(long)
```

    'data.frame':   696 obs. of  4 variables:
     $ patient: Factor w/ 232 levels "1","2","4","5",..: 1 1 1 2 2 2 3 3 3 4 ...
     $ arm    : Factor w/ 2 levels "calls","counselling": 1 1 1 2 2 2 2 2 2 1 ...
     $ week   : Factor w/ 3 levels "0","6","12": 1 2 3 1 2 3 1 2 3 1 ...
     $ phq    : int  6 6 4 7 3 4 7 4 4 15 ...

``` r
fit <- aov(phq ~ arm * week + Error(patient / week),
           data = long)
summary(fit)
```

    Error: patient
               Df Sum Sq Mean Sq F value Pr(>F)  
    arm         1    234   233.9   5.543 0.0194 *
    Residuals 230   9706    42.2                 
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Error: patient:week
               Df Sum Sq Mean Sq F value   Pr(>F)    
    week        2 1631.8   815.9  157.90  < 2e-16 ***
    arm:week    2  258.1   129.0   24.97 5.05e-11 ***
    Residuals 460 2376.8     5.2                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
average <- rowMeans(done[c("phq.0", "phq.6", "phq.12")])
t.test(average ~ done$arm, var.equal = TRUE)$statistic^2
```

           t 
    5.542703 

{{% /lectures/code %}}

## Look before you believe

The test assumes that patients do not influence each other, that the leftover
scatter is roughly normal, and that it is alike in the two arms. We check the
last two on the changes. The PHQ-9 also has a floor at zero, so we count who
stands on it.

The two spreads are alike, and there is no sign against normal changes. A few
patients, mostly counselled ones, ended at zero and could not improve further.
If anything, that trims the advantage of counselling a little. Independence is
shakier: the patients share 16 therapists, and this analysis ignores that. We
return to it in
[Patients Belong to Therapists](/lectures/stats-in-psych/mixed/).

One more worry. `aov` gives each term only what the terms *before* it have not
explained, and in [the two-way ANOVA](/lectures/biostatistics/par-meandiff/)
the order mattered. Here every patient has all three visits, so arm and week do
not overlap and the order should not matter. We check.

The same numbers as before.

{{% lectures/code %}}

``` r
tapply(done$change, done$arm, sd)
```

          calls counselling 
        3.77164     3.52909 

``` r
tapply(done$change, done$arm,
       function(x) shapiro.test(x)$p.value)
```

          calls counselling 
      0.2031520   0.3568732 

``` r
table(done$arm, at_zero_at_12 = done$phq.12 == 0)
```

                 at_zero_at_12
                  FALSE TRUE
      calls         107    3
      counselling   112   10

``` r
swapped <- aov(phq ~ week * arm + Error(patient / week),
               data = long)
summary(swapped)[["Error: patient:week"]]
```

               Df Sum Sq Mean Sq F value   Pr(>F)    
    week        2 1631.8   815.9  157.90  < 2e-16 ***
    week:arm    2  258.1   129.0   24.97 5.05e-11 ***
    Residuals 460 2376.8     5.2                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

{{% /lectures/code %}}

## The assumption with the odd name

With three or more visits there is one more assumption, **sphericity**: the
change between any two visits should vary equally from patient to patient. We
met it with
[repeated measures](/lectures/biostatistics/par-meandiff/#three-visits). In
base R, the tools for it want the wide table, one column for each visit.

The three spreads are not equal, and Mauchly's test agrees. The last six weeks
vary least, the whole twelve weeks most.

Now the table, which has a trap. `X = ~1` means "set each patient's overall
level aside and look at the differences between visits". The rows are then
named after the other factors. The row `(Intercept)` is the effect of **week**,
and the row `arm` is **arm by week**. Its F is the one we had from `aov`.

`Pr(>F)` assumes sphericity. `G-G Pr` is the Greenhouse-Geisser correction,
which shrinks both degrees of freedom by the factor "epsilon" printed above the
table (`H-F Pr` is a milder version). It makes the p-value larger. Here the
conclusion stays.

{{% lectures/code %}}

``` r
several <- lm(cbind(phq.0, phq.6, phq.12) ~ arm, data = done)
left <- resid(several) # score minus the arm's mean that week
c("0 to 6" = sd(left[, 2] - left[, 1]),
  "6 to 12" = sd(left[, 3] - left[, 2]),
  "0 to 12" = sd(left[, 3] - left[, 1]))
```

      0 to 6  6 to 12  0 to 12 
    3.280987 2.620469 3.638149 

``` r
mauchly.test(several, X = ~1)
```

        Mauchly's test of sphericity
        Contrasts orthogonal to
        ~1


    data:  SSD matrix from lm(formula = cbind(phq.0, phq.6, phq.12) ~ arm, data = done)
    W = 0.87014, p-value = 1.21e-07

``` r
spher <- anova(several, X = ~1, test = "Spherical")
spher
```

    Analysis of Variance Table


    Contrasts orthogonal to
    ~1

    Greenhouse-Geisser epsilon: 0.8851
    Huynh-Feldt epsilon:        0.8914

                 Df       F num Df den Df     Pr(>F)     G-G Pr     H-F Pr
    (Intercept)   1 157.902      2    460 0.0000e+00 0.0000e+00 0.0000e+00
    arm           1  24.974      2    460 5.0516e-11 5.0285e-10 4.4275e-10
    Residuals   230                                                       

``` r
printed <- grep("Greenhouse", attr(spher, "heading"),
                value = TRUE)
eps <- as.numeric(sub(".*: ", "", printed))
eps * c(spher[["num Df"]][2], spher[["den Df"]][2])
```

    [1]   1.7702 407.1460

{{% /lectures/code %}}

## Ask the question you planned

With 2 degrees of freedom, the interaction says that the changes differ
*somewhere* between the three visits. The trial asked something sharper, and the
psychologist wrote it down before the data came: does the change from week 0 to
week 12 differ between the arms? A single comparison chosen in advance is a
**planned contrast**. It needs one number per patient, the change.

`(Intercept)` is the mean change with calls. `armcounselling` is how much more
the counselled patients changed: they fell
2.9 points further, 95% confidence interval
2.0 to
3.9. This is nothing
more than a two-sample t-test on the changes, the version with equal variances.
An ANOVA of weeks 0 and 12 alone would give an interaction F of exactly its
square, 37.3. For two arms and two visits, the t-test
is all you need.

The other way to take an interaction apart is to compare the arms at each visit.
These comparisons are called **simple effects**.

Count the looks. Three here, and if we also compare every pair of visits inside
each arm, six more: nine tests for one trial. Each is another chance of a
[false alarm](/lectures/biostatistics/hypothesis/). The last line raises the
p-values with Holm's method to pay for three looks. Weeks 6 and 12 survive it.

The test at week 0 deserves a remark. The arms were drawn by lot, so any gap
before the start is chance. Testing it asks a question whose answer we already
know. Report the two starting means, without a p-value.

{{% lectures/code %}}

``` r
contrast <- lm(change ~ arm, data = done)
round(cbind(estimate = coef(contrast), confint(contrast)), 2)
```

                   estimate 2.5 % 97.5 %
    (Intercept)       -2.06 -2.75  -1.38
    armcounselling    -2.93 -3.87  -1.98

``` r
visits <- c("phq.0", "phq.6", "phq.12")
looks <- sapply(visits, function(v) {
  test <- t.test(done[[v]][done$arm == "counselling"],
                 done[[v]][done$arm == "calls"])
  c(gap = -diff(test$estimate)[[1]], low = test$conf.int[1],
    high = test$conf.int[2], p = test$p.value)
})
signif(t(looks), 2)
```

             gap   low high       p
    phq.0   0.47 -0.58  1.5 3.8e-01
    phq.6  -1.50 -2.60 -0.4 7.8e-03
    phq.12 -2.50 -3.50 -1.4 1.3e-05

``` r
signif(p.adjust(looks["p", ], "holm"), 2)
```

      phq.0   phq.6  phq.12 
    3.8e-01 1.6e-02 3.8e-05 

{{% /lectures/code %}}

## Give everybody the same starting line

By chance, the counselled patients started
0.5 points higher. There are three common ways
to deal with week 0: ignore it and compare week 12; subtract it and compare
changes; or compare week 12 between patients who *started at the same score*.
The third is the **analysis of covariance**, ANCOVA. It is a regression with the
start score and the arm in it.

<figure id="fig-ancova">
<img src="figures/fig-ancova-1.svg" alt="Scatter plot of score at week 12 against score at week 0. Two parallel rising lines run through the cloud, the counselling line, dashed, lower than the calls line, solid, by a little under three points everywhere." loading="lazy">
<figcaption>Figure 3: SIMULATED trial: PHQ-9 at week 12 against week 0, with the two parallel lines of the ANCOVA. Dots are moved slightly, to be seen.</figcaption>
</figure>

The answer is the vertical distance between the two lines of <a href="#fig-ancova" class="quarto-xref">Figure 3</a>.

Read `phq.0` first: of two patients in the same arm who started one point apart,
we expect them to end 0.63 points apart. Then
`armcounselling`: at the same starting score, counselled patients end
2.75 points lower. Here is
that answer beside the other two.

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Three horizontal intervals, all well left of zero. The estimate from week 12 only is closest to zero with the widest interval, the change score is furthest from zero, and ANCOVA lies between them with the narrowest interval." loading="lazy">
<figcaption>Figure 4: SIMULATED trial: counselling minus calls at week 12, three ways, with 95% confidence intervals.</figcaption>
</figure>

The three differ for a simple reason. Each starts from the gap at week 12 and
takes away some share of the gap that was there at week 0.

Week 12 alone takes away none of it, the change score all of it, and ANCOVA as
much as the start score really predicts the end. In a randomised trial the gap
at the start is luck, so all three aim at the same truth. ANCOVA gets there with
the narrowest interval: widths of
1.73 points, against
1.89 for the change score and
2.17 for week 12 alone. Our
counselled patients started worse by chance, the very case that Vickers and
Altman describe: week 12 alone then understates the benefit, the change score
overstates it, and ANCOVA is not misled.[^4] Choose it before you see the
results, not after.

ANCOVA assumes a straight-line relation, the same slope in both arms, and
residuals that are normal and alike.

The slopes differ by 0.07, interval
-0.14 to
0.28. That is no sign of a difference, not
proof that there is none. If the slopes did differ, the gap would depend on
where a patient started, and one number would not describe it. Nothing speaks against the other assumptions.

{{% lectures/code %}}

``` r
ancova <- lm(phq.12 ~ phq.0 + arm, data = done)
set.seed(1) # move the dots the same way every time
ggplot(done, aes(phq.0, phq.12, colour = arm)) +
  geom_jitter(aes(shape = arm), width = 0.25, height = 0.25,
              alpha = 0.6) +
  geom_line(aes(y = fitted(ancova), linetype = arm),
            linewidth = 1) +
  scale_colour_manual(values = colours) +
  labs(x = "PHQ-9 at week 0", y = "PHQ-9 at week 12",
       colour = NULL, shape = NULL, linetype = NULL)
```

``` r
round(cbind(estimate = coef(ancova), confint(ancova)), 2)
```

                   estimate 2.5 % 97.5 %
    (Intercept)        2.21  0.84   3.58
    phq.0              0.63  0.52   0.73
    armcounselling    -2.75 -3.61  -1.89

``` r
models <- list("week 12 only" = lm(phq.12 ~ arm, data = done),
               "change from week 0" = contrast,
               "ANCOVA" = ancova)
ways <- do.call(rbind, lapply(models, function(m) {
  ci <- confint(m)["armcounselling", ]
  data.frame(estimate = coef(m)[["armcounselling"]],
             low = ci[[1]], high = ci[[2]])
}))
round(ways, 2)
```

                       estimate   low  high
    week 12 only          -2.45 -3.54 -1.37
    change from week 0    -2.93 -3.87 -1.98
    ANCOVA                -2.75 -3.61 -1.89

``` r
ways$method <- factor(rownames(ways), rev(names(models)))
ggplot(ways, aes(estimate, method, xmin = low, xmax = high)) +
  geom_pointrange() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(x = "Counselling minus calls (PHQ-9 points)", y = NULL)
```

``` r
start_gap <- gap[["0"]] # counselling minus calls at week 0
raw <- ways["week 12 only", "estimate"]
share <- c(raw = 0, change = 1, ancova = coef(ancova)[["phq.0"]])
round(raw - share * start_gap, 2)
```

       raw change ancova 
     -2.45  -2.93  -2.75 

``` r
slopes <- lm(phq.12 ~ phq.0 * arm, data = done)
round(c(difference = coef(slopes)[[4]],
        confint(slopes)[4, ]), 2)
```

    difference      2.5 %     97.5 % 
          0.07      -0.14       0.28 

``` r
shapiro.test(resid(ancova))$p.value
```

    [1] 0.4382023

``` r
tapply(resid(ancova), done$arm, sd)
```

          calls counselling 
       3.422092    3.218217 

{{% /lectures/code %}}

## When the arms are not drawn by lot

Without randomisation, the change score and ANCOVA can disagree badly, a puzzle
often called Lord's paradox. Two invented examples, separate from our trial,
show it. In both, **nothing works**:
every person has a lasting level, and each score is that level plus noise.

In the first, the groups already differed, like the patients of two clinics.

The change score says, rightly, that nothing happened. ANCOVA reports a
difference of 1.4 points. In the second, all come
from one population, and whoever scores above 12 gets counselling.

Now it is the other way round. ANCOVA is about right, and the change score
reports an improvement of 1.7 points that did not
happen. People picked for a high score tend to score lower next time, which is
regression to the mean.

Neither method wins everywhere. Ask how people got into their groups. Lüdtke and
Robitzsch sum it up: ANCOVA assumes that everything which confounds the
comparison has been measured, while the change score can remove unmeasured
confounders only under strong assumptions, among them that the first score did
not steer who got treated.[^5] Randomisation spares us the argument.

{{% lectures/code %}}

``` r
both_ways <- function(before, after, group) {
  c(change = coef(lm(after - before ~ group))[[2]],
    ancova = coef(lm(after ~ before + group))[[3]])
}
set.seed(1)
group <- rep(0:1, each = 1000)
level <- rnorm(2000, mean = 10 + 4 * group, sd = 3)
before <- level + rnorm(2000, sd = 2)
after <- level + rnorm(2000, sd = 2)
clinics <- both_ways(before, after, group)
round(clinics, 2)
```

    change ancova 
      0.01   1.36 

``` r
level <- rnorm(2000, mean = 12, sd = 3)
before <- level + rnorm(2000, sd = 2)
after <- level + rnorm(2000, sd = 2)
chosen <- both_ways(before, after, as.numeric(before > 12))
round(chosen, 2)
```

    change ancova 
     -1.69  -0.13 

{{% /lectures/code %}}

## How much is that?

The most useful size is in points: 2.9 points more
improvement. Papers usually add **eta squared**, a share of variation. There are
two that you should know.

**Partial** eta squared is the interaction's share of the interaction plus the
leftover *changes*. The differences between patients are not in the bottom of
the fraction. **Generalised** eta squared puts them back.[^6] It leaves out
only what the design itself made, here the arm and the week on their own. So the
first is 10% and the second
2%, for the same effect in the same patients.

Had our 696 scores come from 696 different people,
partial eta squared would equal the generalised value. It also moves when we
change only the analysis of the one effect.

So do not compare a partial eta squared from a within-patient design with one
from separate groups.[^7] And say which of the two you report.

{{% lectures/code %}}

``` r
between <- summary(fit)[["Error: patient"]][[1]][["Sum Sq"]]
within <- summary(fit)[["Error: patient:week"]][[1]][["Sum Sq"]]
interaction <- within[2]
patients <- between[2] # left over between patients
error <- within[3]     # left over within patients
partial <- interaction / (interaction + error)
general <- interaction / (interaction + patients + error)
c(partial = partial, generalised = general)
```

        partial generalised 
     0.09794650  0.02091183 

``` r
partial_of <- function(m) {
  t <- summary(m)$coefficients["armcounselling", "t value"]
  t^2 / (t^2 + df.residual(m))
}
round(sapply(models, partial_of), 3)
```

          week 12 only change from week 0             ANCOVA 
                 0.079              0.140              0.147 

{{% /lectures/code %}}

## Those who left

The ANOVA used only complete patients. Who are the others?

70 patients have no score at week 12, a similar number in each
arm. They live farther from the clinic (`travel`, in minutes) and scored higher
before the trial. Among the 33 of them who
were still there at week 6, the leavers in the calls arm were
2.9 points worse than those who stayed,
in the counselling arm only
0.4. So the patients who stayed are not
a fair draw of those randomised, and every number above is about them.

Does `aov` sort this out if it gets all the rows?

It does not stop, and it does not remove the patients who left. It drops only
their empty rows and keeps their other scores. Now `week` and `arm:week` turn up
in *both* tables, and R warns that the `Error()` model is singular. There is no
single line left to report. The wide-table ANOVA above simply removes everybody
with a gap. A
[mixed model](/lectures/stats-in-psych/mixed/) uses every score that exists,
under a stated assumption about why patients left.

{{% lectures/code %}}

``` r
wide$left <- is.na(wide$phq.12)
table(wide$arm, left = wide$left)
```

                 left
                  FALSE TRUE
      calls         110   34
      counselling   122   36

``` r
start <- therapy[therapy$week == 0, ]
start$left <- wide$left[match(start$patient, wide$patient)]
aggregate(cbind(travel, phq_screen, phq) ~ left, data = start,
          FUN = mean)
```

       left   travel phq_screen      phq
    1 FALSE 34.26724   11.79741 11.76724
    2  TRUE 42.54286   13.44286 12.85714

``` r
week_6 <- aggregate(phq.6 ~ left + arm, data = wide, FUN = mean)
week_6
```

       left         arm     phq.6
    1 FALSE       calls  9.854545
    2  TRUE       calls 12.750000
    3 FALSE counselling  8.352459
    4  TRUE counselling  8.705882

``` r
all_rows <- three
all_rows$patient <- factor(all_rows$patient)
all_rows$week <- factor(all_rows$week)
everyone <- aov(phq ~ arm * week + Error(patient / week),
                data = all_rows)
summary(everyone)
```

    Error: patient
               Df Sum Sq Mean Sq F value   Pr(>F)    
    arm         1    280  280.04   7.807 0.005543 ** 
    week        2    582  290.81   8.108 0.000373 ***
    arm:week    2     47   23.41   0.653 0.521466    
    Residuals 296  10617   35.87                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Error: patient:week
               Df Sum Sq Mean Sq F value   Pr(>F)    
    week        2 1703.8   851.9  160.20  < 2e-16 ***
    arm:week    2  301.8   150.9   28.38 2.16e-12 ***
    Residuals 493 2621.6     5.3                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

{{% /lectures/code %}}

## What goes in the paper

> Of 302 randomised patients, 232 had PHQ-9 scores at
> weeks 0, 6 and 12 and were analysed (simulated data). The change over the
> visits differed between the arms, arm by week interaction
> *F*(1.77, 407.1)
> = 24.97, *p* \< .001 (Greenhouse-Geisser corrected),
> partial η² = .10, generalised η² =
> .02. At week 12, adjusted for the score at week 0, the
> counselling arm scored
> 2.75 points lower than the
> calls arm (95% CI 1.89 to
> 3.61).

The common misreading is "the interaction is significant, so counselling works
and the calls do not". The interaction says only that the arms did not change
alike. It does not say that one arm stood still, at which visit they parted, or
by how much. That the *counselling* made the difference rests on the lot, and on
the patients who left not spoiling it.

"On average, yes," you tell the doctor. The psychologist repeats the first two
words. In the counselling arm,
7 patients ended higher than
they started. The doctor has a theory: "Stress makes people depressed." Does the
same stress weigh the same on everyone? That is
[It Depends on Whom You Ask](/lectures/stats-in-psych/regression/).

[^1]: `therapy.csv`, simulated for this course by the script `therapy.R`;
    [download the file](/lectures/data/therapy.csv). Only the patient number,
    age, sex and disease come from Janosi, A., Steinbrunn, W., Pfisterer, M., &
    Detrano, R. (1989). *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning
    Repository. <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^2]: Bland, J. M., & Altman, D. G. (2011). Comparisons against baseline
    within randomised groups are often used and can be highly misleading.
    *Trials*, 12, 264. <https://doi.org/10.1186/1745-6215-12-264>.

[^3]: Nieuwenhuis, S., Forstmann, B. U., & Wagenmakers, E.-J. (2011).
    Erroneous analyses of interactions in neuroscience: a problem of
    significance. *Nature Neuroscience*, 14(9), 1105--1107.
    <https://doi.org/10.1038/nn.2886>.

[^4]: Vickers, A. J., & Altman, D. G. (2001). Analysing controlled trials
    with baseline and follow up measurements. *BMJ*, 323(7321), 1123--1124.
    <https://doi.org/10.1136/bmj.323.7321.1123>.

[^5]: Lüdtke, O., & Robitzsch, A. (2025). ANCOVA versus change score for the
    analysis of two-wave data. *The Journal of Experimental Education*, 93(2),
    363--395. <https://doi.org/10.1080/00220973.2023.2246187>.

[^6]: Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
    statistics: Measures of effect size for some common research designs.
    *Psychological Methods*, 8(4), 434--447.
    <https://doi.org/10.1037/1082-989X.8.4.434>.

[^7]: Lakens, D. (2013). Calculating and reporting effect sizes to
    facilitate cumulative science: a practical primer for t-tests and ANOVAs.
    *Frontiers in Psychology*, 4, 863. <https://doi.org/10.3389/fpsyg.2013.00863>.
