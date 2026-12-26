---
title: How Big Is a Point?
description: >-
  Counselled patients end a few points lower on a depression score, and the
  director asks whether that is a lot. We measure the size of an effect in
  points and in standard deviations, ask what a patient notices, and learn when
  we may say that two groups are alike.
date: 2026-12-26T00:00:00.000Z
weight: 20
tags:
  - psychology
  - effect-size
  - equivalence-testing
  - r
math: true
params:
  kind: lecture
---


The psychologist puts one page on the table. It reports a trial of counselling
for the heart patients, and the headline says that the counselled patients end
*about three points better*.

The director has a pencil out. "Three points better. Is that a lot?"

"The p-value is tiny," says the doctor. "So yes."

The points are on the PHQ-9, nine questions about the last two weeks, added to a
score from 0 to 27, where higher means more symptoms of depression. It is a
screening score and not a diagnosis. [You Cannot Weigh
Sadness](/lectures/stats-in-psych/constructs/) shows how such a score is built.
Here we ask how to say how big a difference in it is.

## The trial behind the page

The trial is **simulated**. Nobody was randomised and nobody answered these
questions. The file, `therapy.csv`, takes the age, sex and disease label of 302
different patients of our [folder](/lectures/biostatistics/intro/) and invents
the rest, so it says nothing about whether counselling works.[^1] You can
[download it](/lectures/data/therapy.csv).

In the story of the file, each patient was allotted at random to counselling or
to friendly phone calls, and 16 therapists did both. There is one row per patient
and week, from 0 (before the start) to 12. We need only the first and the last,
side by side.

The first table counts patients. The column `TRUE` holds those with no score at
week 12, 70 of 302, because they left the
trial. The second table gives average scores for the 232 who stayed.
Both arms fell, and the counselled arm fell further.

{{% lectures/code %}}

``` r
th <- read.csv("../../data/therapy.csv") # SIMULATED
start <- th[th$week == 0, c("patient", "arm", "phq")]
end <- th[th$week == 12, c("patient", "phq")]
trial <- merge(start, end, by = "patient",
               suffixes = c("_0", "_12"))
table(trial$arm, missing_12 = is.na(trial$phq_12))
```

                 missing_12
                  FALSE TRUE
      calls         110   34
      counselling   122   36

``` r
done <- subset(trial, !is.na(phq_12))
aggregate(cbind(phq_0, phq_12) ~ arm, data = done, FUN = mean)
```

              arm    phq_0   phq_12
    1       calls 11.51818 9.454545
    2 counselling 11.99180 7.000000

{{% /lectures/code %}}

## Ask the p-value how big

The doctor's way first. Compare the two arms at week 12.

The p-value is 0.00001. It says
that a gap at least this large would be very rare if the arms did not differ.
Does it say the gap is large? Keep the two averages and spreads exactly as they
are, and change only the number of patients.

With 12 patients in each arm the very same gap has a p-value of
0.17, and we would have written "not significant". The
gap did not shrink. We only became less sure of it.

It also works the other way. In a public health survey of adults in the United
States (NHANES), people who had been told of a heart condition score higher on
the PHQ-9 than people who had not.[^2]

This gap is *smaller* than the gap in our trial, 1.7
points against 2.5, and its p-value is smaller by
some 31 powers of ten. There are simply
5,054 people in it. A p-value mixes the size
of a difference with the number of people who were asked, which is what
[How Sure, How Many?](/lectures/biostatistics/power/) is about. To learn the size,
we have to look at the size.

{{% lectures/code %}}

``` r
t12 <- t.test(phq_12 ~ arm, data = done)
t12
```

        Welch Two Sample t-test

    data:  phq_12 by arm
    t = 4.4603, df = 229.02, p-value = 1.283e-05
    alternative hypothesis: true difference in means between group calls and group counselling is not equal to 0
    95 percent confidence interval:
     1.370233 3.538858
    sample estimates:
          mean in group calls mean in group counselling 
                     9.454545                  7.000000 

``` r
p_same_gap <- function(n) {
  m <- tapply(done$phq_12, done$arm, mean)
  s <- tapply(done$phq_12, done$arm, sd)
  t <- (m[[1]] - m[[2]]) / sqrt(sum(s^2) / n)
  2 * pt(-abs(t), df = 2 * n - 2)
}
# the same gap with 12, 120 or 1,200 patients in each arm
signif(sapply(c(12, 120, 1200), p_same_gap), 2)
```

    [1] 1.7e-01 9.0e-06 7.2e-45

``` r
nhanes <- read.csv("../../data/nhanes.csv")
nhanes$phq <- rowSums(nhanes[paste0("phq", 1:9)])
ill <- nhanes$phq[nhanes$heart == 1]
well <- nhanes$phq[nhanes$heart == 0]
big <- t.test(ill, well)
c(gap = mean(ill) - mean(well), p = big$p.value,
  people = nrow(nhanes))
```

             gap            p       people 
    1.666799e+00 2.103409e-36 5.054000e+03 

{{% /lectures/code %}}

## Points first

The plainest answer is the difference between the two averages, with its
interval. It is already in the output above.

At week 12 the counselled patients score 2.5 points lower, 95%
confidence interval 1.4 to
3.5. A clinician who uses the PHQ-9 can read this: the
averages are 7.0 and
9.5, on a scale where 10 is the usual line between
mild and moderate. When a scale is well known, report points first.

This is not the psychologist's "about three". By chance, the counselled arm
started higher, 12.0
against 11.5, so comparing only
the last week undersells the gap in change. A comparison that allows for where each
patient started is better, and [Two Groups, Many
Visits](/lectures/stats-in-psych/anova/) makes it. We stay with the plain week 12
scores, where every step can be seen. Welch's test assumes that patients are
unrelated and that the two averages vary like a bell curve. With more than 100
patients an arm the second is safe for scores like these. The first is doubtful,
because patients share therapists. [Patients Belong to
Therapists](/lectures/stats-in-psych/mixed/) returns to that.

{{% lectures/code %}}

``` r
gap <- -diff(t12$estimate)[[1]] # calls minus counselling
round(c(gap = gap, low = t12$conf.int[1],
        high = t12$conf.int[2]), 2)
```

     gap  low high 
    2.45 1.37 3.54 

{{% /lectures/code %}}

## A ruler made of spread

The director does not use the PHQ-9. "A point of what?" And another trial may
use another scale, with other points. We need a ruler that travels, and the
usual one is the standard deviation: how far a typical patient sits from the
average. A gap divided by it is **Cohen's d**, which [Do the Sick
Differ?](/lectures/biostatistics/par-meandiff/) builds from the start.

Two details matter in practice. The first is *which* standard deviation. We
could take the spread before the trial, which no treatment has touched, or the
spread at week 12, within the arms.[^3] The second: in small samples d is a
little too large on average. Multiplying by a correction gives **Hedges' g**.

The same 2.5 points are 0.63
standard deviations by the first ruler and
0.58 by the second. Scores were more spread out
at week 12, so the later ruler is longer and the number smaller. The two are not
even taken from the same people: the first uses all 302 patients, the
second only those who stayed. Neither is wrong. Say which one you used. Dividing by the spread of each patient's
*change* gives yet another number, and it should not be mixed with these.

The correction J is 0.997 here, which changes nothing that we
would report. With 12 patients in each arm it would be
0.966.

Like any estimate, g needs an interval. We draw new arms from our own patients,
with replacement, many times, and compute g each time.

So g is 0.58, 95% interval
0.32 to
0.87. The data allow anything from a modest
effect to a large one.

{{% lectures/code %}}

``` r
pooled_sd <- function(x, y) {
  sqrt(((length(x) - 1) * var(x) + (length(y) - 1) * var(y)) /
         (length(x) + length(y) - 2))
}
calls <- done$phq_12[done$arm == "calls"]
talk <- done$phq_12[done$arm == "counselling"]
start_sd <- pooled_sd(trial$phq_0[trial$arm == "calls"],
                      trial$phq_0[trial$arm == "counselling"])
end_sd <- pooled_sd(calls, talk)
J <- 1 - 3 / (4 * nrow(done) - 9) # Hedges' correction
c(start_sd = start_sd, end_sd = end_sd, J = J)
```

     start_sd    end_sd         J 
    3.8951155 4.1938219 0.9967356 

``` r
c(g_start = J * gap / start_sd, g_end = J * gap / end_sd)
```

      g_start     g_end 
    0.6281028 0.5833659 

``` r
set.seed(2026)
boot <- replicate(4000, {
  x <- sample(calls, replace = TRUE)
  y <- sample(talk, replace = TRUE)
  J * (mean(x) - mean(y)) / pooled_sd(x, y)
})
quantile(boot, c(0.025, 0.975))
```

         2.5%     97.5% 
    0.3248467 0.8706632 

{{% /lectures/code %}}

## Picture the overlap

"0.58 of a standard deviation" helps nobody at a meeting. Look at the
two arms instead.

<figure id="fig-overlap">
<img src="figures/fig-overlap-1.svg" alt="Two histograms, one above the other, of depression scores from 0 to 21. The counselling arm sits further left, with its average near 7, and the calls arm has its average near 9.5. The two histograms cover mostly the same scores." loading="lazy">
<figcaption>Figure 1: PHQ-9 at week 12 in the two arms of the SIMULATED trial. Each vertical line is the average of its arm.</figcaption>
</figure>

<a href="#fig-overlap" class="quarto-xref">Figure 1</a> shows what an effect of this size looks like: a shift, and a great
deal of common ground. Many counselled patients score worse than many patients
who only got calls.

We can turn this into a game. Pick one counselled patient and one from the calls
arm, both at random. How often does the counselled one have the lower score?
Trying every possible pair answers it, with a tie counted as half.

67 times in 100. With no difference it would be
50. This number is called the **probability of superiority**, or the common
language effect size. The second line says that two bell curves this far
apart would share 77% of their area.
Our scores are not quite bell shaped, so take that one as a sketch.

{{% lectures/code %}}

``` r
library(ggplot2)
means <- aggregate(phq_12 ~ arm, data = done, FUN = mean)
ggplot(done, aes(phq_12, fill = arm)) +
  geom_histogram(binwidth = 1) +
  geom_vline(data = means, aes(xintercept = phq_12),
             linewidth = 0.8) +
  facet_wrap(~arm, ncol = 1) +
  scale_fill_manual(values = c(calls = "#8a4b00",
                               counselling = "#0f7981")) +
  labs(x = "PHQ-9 at week 12", y = "Patients") +
  theme(legend.position = "none")
```

``` r
lower <- mean(outer(talk, calls, "<"))
tied <- mean(outer(talk, calls, "=="))
lower + tied / 2
```

    [1] 0.66807

``` r
# shared area of two bell curves this far apart
2 * pnorm(-(gap / end_sd) / 2)
```

    [1] 0.7697987

{{% /lectures/code %}}

## The same size in another coat

Psychology also speaks in correlations. Code the arm as 0 or 1, and
[correlate](/lectures/biostatistics/cor/) it with the score. The result, **r**,
says the same thing as d on another dial.

With arms of similar size, d and r can be turned into each other, as the second
number shows. The third is a trap. "Counselling explains
8% of the variance" sounds like nothing, and Funder and Ozer
call squaring r misleading.[^4]

And "a lot"? Cohen's old labels call a d of 0.2 small, 0.5 medium and 0.8 large,
so ours is "medium". Funder and Ozer propose a scale for r, on which .20 is
medium and .30 is large,
which puts our 0.28 near large. One result, two adjectives.
The labels are habits, not laws. Funder and Ozer advise comparing an effect with
findings that are already well understood. So we set ours beside two gaps from
the survey.

The gap in our invented trial is larger than the one between adults with and without a heart
condition in this survey, and larger than the one between its women and men. Take
this as a rough yardstick only. These are other people, asked by an interviewer,
in a sample chosen to hold many heart patients.

One more yardstick sits inside the trial. The calls arm itself fell by
2.1 points in
twelve weeks. People change anyway, which is why we compare arm with arm and not
a patient's end with the same patient's beginning.

{{% lectures/code %}}

``` r
r <- cor(done$phq_12, done$arm == "calls")
d <- gap / end_sd
c(r = r, from_d = d / sqrt(d^2 + 4), r_squared = r^2)
```

             r     from_d  r_squared 
    0.28163355 0.28085926 0.07931746 

``` r
g <- function(x, y) {
  J <- 1 - 3 / (4 * (length(x) + length(y)) - 9)
  J * (mean(x) - mean(y)) / pooled_sd(x, y)
}
female <- nhanes$phq[nhanes$sex == "female"]
male <- nhanes$phq[nhanes$sex == "male"]
data.frame(
  comparison = c("heart condition or not", "women or men",
                 "calls or counselling (trial)"),
  points = round(c(mean(ill) - mean(well),
                   mean(female) - mean(male), gap), 1),
  g = round(c(g(ill, well), g(female, male),
              g(calls, talk)), 2))
```

                        comparison points    g
    1       heart condition or not    1.7 0.36
    2                 women or men    1.5 0.33
    3 calls or counselling (trial)    2.5 0.58

{{% /lectures/code %}}

## Does the patient notice?

A size in standard deviations says nothing about how anybody feels. For that,
researchers ask patients. Bauer-Staeb and colleagues pooled two depression trials
with 1,122 patients, who were asked at later visits whether they felt better than
the time before, and looked at how far the PHQ-9 had moved.[^5] Three of
their findings matter here.

- Averaged over patients, a fall of 3.7 points gave an even chance that a patient
  said "I feel better".
- The number depended on the start. It was 3 points from a score of 10, 4 from 12
  and 8 from 20.
- In one of the two trials, those who felt slightly better had moved about 2
  points more (1.9 to 2.6) than those who felt the same.

Löwe and colleagues studied older patients treated for depression. From the
measurement error of the scale, they proposed 5 points as the smallest change
that counts **for one patient**.[^6]

Now comes the tempting mistake: "Our gap is 2.5, less than 5, so
no patient notices." The 5 is a change within one person. Our
2.5 is a difference between two averages, made of patients who
improved a lot, a little and not at all. So count the patients.

At 5 points,
52% of the
counselled patients had improved and
30% of the calls arm.
The last line is the 95% interval for the difference between the two shares, from
9 to
36
percentage points. It comes from the same two-by-two table as the tests in [The
Label That Lied](/lectures/biostatistics/independence/). The shares move with the threshold,
so choose it before looking, or show several, as <a href="#fig-share" class="quarto-xref">Figure 2</a> does.

<figure id="fig-share">
<img src="figures/fig-share-1.svg" alt="Two falling step lines. From 0 to 12 points of improvement, the line of the counselling arm, solid, stays above the line of the calls arm, dashed. At 5 points they stand near 52% and 30%." loading="lazy">
<figcaption>Figure 2: Share of patients in the SIMULATED trial who improved by at least a given number of PHQ-9 points from week 0 to week 12. The dotted line marks 5 points.</figcaption>
</figure>

Do not call these patients "responders" to counselling. Many in the calls arm
improved by as much, and no single row says what a patient would have done in the
other arm. A single patient's change also holds measurement noise, the subject of
[Ask Again Tomorrow](/lectures/stats-in-psych/reliability/).

Then there are the empty chairs.

Those who left had started higher. If we count all who were randomised, and treat
a missing score as "not improved", the shares drop to
41% and
23%. That rule is severe, and
counting only those who stayed is hopeful. Report how many are missing and which
you did. [Patients Belong to Therapists](/lectures/stats-in-psych/mixed/) treats
dropout properly.

{{% lectures/code %}}

``` r
trial$better <- trial$phq_0 - trial$phq_12 # positive is good
done <- subset(trial, !is.na(better))
thresholds <- setNames(3:6, paste0(3:6, "+ points"))
round(sapply(thresholds, function(k) {
  tapply(done$better >= k, done$arm, mean)
}), 2)
```

                3+ points 4+ points 5+ points 6+ points
    calls            0.42      0.35      0.30      0.22
    counselling      0.77      0.65      0.52      0.44

``` r
hits <- tapply(done$better >= 5, done$arm, sum)
prop.test(rev(hits), rev(table(done$arm)))$conf.int
```

    [1] 0.09271285 0.35646748
    attr(,"conf.level")
    [1] 0.95

``` r
share <- do.call(rbind, lapply(0:12, function(k) {
  p <- tapply(done$better >= k, done$arm, mean)
  data.frame(points = k, arm = names(p), share = as.numeric(p))
}))
ggplot(share, aes(points, share, colour = arm, linetype = arm)) +
  geom_vline(xintercept = 5, linetype = "dotted") +
  geom_step(linewidth = 1) +
  scale_colour_manual(values = c(calls = "#8a4b00",
                                 counselling = "#0f7981")) +
  scale_linetype_manual(values = c(calls = "dashed",
                                   counselling = "solid")) +
  scale_x_continuous(breaks = seq(0, 12, 2)) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Improved by at least (points)",
       y = "Share of patients", colour = NULL, linetype = NULL)
```

``` r
tapply(trial$phq_0, is.na(trial$phq_12), mean) # TRUE: left
```

       FALSE     TRUE 
    11.76724 12.85714 

``` r
yes <- !is.na(trial$better) & trial$better >= 5
round(tapply(yes, trial$arm, mean), 2)
```

          calls counselling 
           0.23        0.41 

{{% /lectures/code %}}

## "No difference" has to be shown

The doctor tries another claim. "Heart patients scored no higher in 2021 to 2023
than in 2017 to 2018, pandemic or not." The survey can be asked. We take
everybody in it with a heart condition from those two rounds. They are different
people each time, US adults and not our patients.

The p-value is 0.91. The doctor
says "no difference". But a large p-value also appears when a study is too small
to see anything, as 12 patients an arm showed above. Not finding a difference is
not the same as showing that there is none.

To show that two groups are alike, say first how large a difference would
matter. Then test whether the truth is smaller than that. These are **two
one-sided tests**: one against "the difference is at or below minus the bound",
one against "it is at or above plus the bound". If we can reject both, the
difference lies inside the bounds, and we call the groups **equivalent**.[^7]

The bound is a judgement, and it must be written down before looking. The
psychologist chooses 2 points, about what separated patients who felt slightly
better from those who felt the same, in the study above. In the psychologist's
judgement, a smaller gap between two groups of heart patients would change
nothing at the clinic. In base R each test is one `t.test()` with a `mu` and a
direction.

Both p-values are far below 0.05, so we reject both: a change of 2 points or
more, up or down, does not fit these data. The last line is a
shortcut to the same answer. Two one-sided tests at 5% pass exactly when the
**90%** interval lies wholly inside the bounds. It does here, from
-0.60 to
0.69, and it would
even fit inside bounds of 1 point. The answer is for heart patients only. Adults
without a heart condition in the same two rounds scored
0.65
points higher in the later one.

So two questions are on the table. Is it different from zero? And is it smaller
than what matters? Each has a yes and a no, which makes four verdicts. We draw
a comparison we have met for three of them, and a thought experiment for the
fourth: the two arms of the trial *before* it started, as if it had only 12
patients each.

<figure id="fig-verdicts">
<img src="figures/fig-verdicts-1.svg" alt="Four horizontal intervals. The trial gap at week 12 lies right of zero and crosses the upper bound: different. The change in heart patients between survey rounds covers zero and lies inside the bounds: equivalent. The gap between adults with and without a heart condition lies inside the bounds but right of zero: both. A wide interval for 12 patients per arm covers zero and both bounds: undecided." loading="lazy">
<figcaption>Figure 3: Differences in PHQ-9 points against bounds of 2 points (dashed). Thick bar: 90% interval, for equivalence. Thin bar: 95% interval, for a difference from zero (solid line). The trial is SIMULATED; the survey rows are US adults; the last row is a thought experiment.</figcaption>
</figure>

Read <a href="#fig-verdicts" class="quarto-xref">Figure 3</a> from the top.

- **Different.** The gap at week 12 differs from zero, but its interval crosses 2, so
  we cannot say whether it is below or above the bound.
- **Equivalent.** The change between survey rounds cannot be told from zero, and
  we can say that it is under 2 points.
- **Both.** The gap for a heart condition differs from zero and is smaller than 2
  points. This sounds odd only if "significant" is heard as "important".
- **Undecided.** With 12 an arm, zero is possible and so is a gap beyond either
  bound. Report that the study cannot tell.

The bound can decide the verdict. With all 302 patients, the gap at
week 0, counselling minus calls, has a 90% interval from
-0.37
to
1.11.
It is equivalent with a bound of 2 and undecided with a bound of 1. That is why
the bound is written down, with its reason, before anybody sees the data. (In a
randomised trial any gap at the start is chance. The question is only whether
chance gave us a gap large enough to matter.)

{{% lectures/code %}}

``` r
sick <- subset(nhanes, heart == 1)
before <- sick$phq[sick$cycle == 2017] # 2017 to 2018
after <- sick$phq[sick$cycle == 2021]  # 2021 to 2023
t.test(after, before)
```

        Welch Two Sample t-test

    data:  after and before
    t = 0.11609, df = 688.72, p-value = 0.9076
    alternative hypothesis: true difference in means is not equal to 0
    95 percent confidence interval:
     -0.7228452  0.8136941
    sample estimates:
    mean of x mean of y 
     4.527132  4.481707 

``` r
bound <- 2
low <- t.test(after, before, mu = -bound,
              alternative = "greater")
high <- t.test(after, before, mu = bound, alternative = "less")
signif(c(above_minus_2 = low$p.value,
         below_plus_2 = high$p.value), 2)
```

    above_minus_2  below_plus_2 
          1.1e-07       3.7e-07 

``` r
round(t.test(after, before, conf.level = 0.90)$conf.int, 2)
```

    [1] -0.60  0.69
    attr(,"conf.level")
    [1] 0.9

``` r
at_start <- split(trial$phq_0, trial$arm)
few_gap <- mean(at_start$counselling) - mean(at_start$calls)
few_se <- sqrt((var(at_start$calls) +
                var(at_start$counselling)) / 12)
two <- function(x, y, label) {
  narrow <- t.test(x, y, conf.level = 0.90)$conf.int
  wide <- t.test(x, y)$conf.int
  data.frame(label, gap = mean(x) - mean(y), low90 = narrow[1],
             high90 = narrow[2], low95 = wide[1],
             high95 = wide[2])
}
few <- data.frame(label = "Trial at start, 12 an arm (what if)",
  gap = few_gap,
  low90 = few_gap - qt(0.95, 22) * few_se,
  high90 = few_gap + qt(0.95, 22) * few_se,
  low95 = few_gap - qt(0.975, 22) * few_se,
  high95 = few_gap + qt(0.975, 22) * few_se)
four <- rbind(
  two(calls, talk, "Trial, week 12: calls minus counselling"),
  two(after, before, "Heart patients: later minus earlier"),
  two(ill, well, "Survey: heart condition minus none"),
  few)
differs <- four$low95 > 0 | four$high95 < 0
alike <- four$low90 > -bound & four$high90 < bound
four$verdict <- ifelse(differs & alike, "both",
  ifelse(differs, "different",
         ifelse(alike, "equivalent", "undecided")))
four$row <- factor(paste0(four$label, "\n", four$verdict),
  levels = rev(paste0(four$label, "\n", four$verdict)))
ggplot(four, aes(gap, row)) +
  geom_vline(xintercept = 0) +
  geom_vline(xintercept = c(-bound, bound),
             linetype = "dashed") +
  geom_linerange(aes(xmin = low95, xmax = high95)) +
  geom_linerange(aes(xmin = low90, xmax = high90),
                 linewidth = 2.5, colour = "#0f7981") +
  geom_point(size = 3, colour = "black") +
  labs(x = "Difference in PHQ-9 points", y = NULL)
```

{{% /lectures/code %}}

## What goes into the paper

The director wants one paragraph. It gives points, a standardised size with its
ruler named, what patients did, and how many are missing.

> In a simulated trial, patients offered counselling scored
> 2.5 points lower on the PHQ-9 at week 12 than patients offered
> phone calls (95% CI 1.4 to
> 3.5; Hedges' g = 0.58,
> 95% CI 0.32 to
> 0.87, pooled standard deviation at week
> 12). Of those with a score at week 12,
> 52% of the
> counselled patients and
> 30% of the others had
> improved by 5 points or more. Scores at week 12 were missing for
> 70 of 302 patients.

The most common misreading to guard against:
"67% of patients benefit from counselling." The
probability of superiority compares two *different* patients, one from each arm.
It does not say what share of patients are helped. A close second is to read "not
significant" as "the same".

## Next

We can now say how big: in points, in standard deviations, in patients, and
against a bound. But the trial asked its patients far more than once. There is a
score for every week, in two arms, and a gap at the start that we have so far
ignored. The next chapter is [Two Groups, Many
Visits](/lectures/stats-in-psych/anova/).

[^1]: Simulated by the script
    [`therapy.R`](/lectures/data/therapy.R) from `heart.csv`: Janosi, A.,
    Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>,
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The
    [simulated file](/lectures/data/therapy.csv).

[^2]: National Center for Health Statistics. *National Health and Nutrition
    Examination Survey*, 2005 to 2018 and 2021 to 2023.
    <https://www.cdc.gov/nchs/nhanes/>. US government data, public domain; no
    DOI. Our [extract](/lectures/data/nhanes.csv) holds all adults with a heart
    condition and as many others matched on sex and age. It is unweighted, so it
    gives no figure for the whole country.

[^3]: Lakens, D. (2013). Calculating and reporting effect sizes to
    facilitate cumulative science: a practical primer for t-tests and ANOVAs.
    *Frontiers in Psychology*, 4, 863.
    <https://doi.org/10.3389/fpsyg.2013.00863>

[^4]: Funder, D. C., & Ozer, D. J. (2019). Evaluating effect size in
    psychological research: Sense and nonsense. *Advances in Methods and
    Practices in Psychological Science*, 2(2), 156--168.
    <https://doi.org/10.1177/2515245919847202>

[^5]: Bauer-Staeb, C., and others (2021). Effective dose 50 method as the
    minimal clinically important difference: Evidence from depression trials.
    *Journal of Clinical Epidemiology*, 137, 200--208.
    <https://doi.org/10.1016/j.jclinepi.2021.04.002>

[^6]: Löwe, B., Unützer, J., Callahan, C. M., Perkins, A. J., & Kroenke, K.
    (2004). Monitoring depression treatment outcomes with the Patient Health
    Questionnaire-9. *Medical Care*, 42(12), 1194--1201.
    <https://doi.org/10.1097/00005650-200412000-00006>

[^7]: Lakens, D., Scheel, A. M., & Isager, P. M. (2018). Equivalence testing
    for psychological research: A tutorial. *Advances in Methods and Practices in
    Psychological Science*, 1(2), 259--269.
    <https://doi.org/10.1177/2515245918770963>
