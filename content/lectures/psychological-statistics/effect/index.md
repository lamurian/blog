---
title: How Big Is a Point?
description: >-
  Counselled patients end a few points lower on a depression score, and the
  director asks whether that is a lot. We measure the size of an effect in
  points and in standard deviations, ask what a patient notices, and learn when
  we may say that two groups are alike.
date: 2023-07-08T00:00:00.000Z
weight: 20
tags:
  - psychology
  - effect-size
  - equivalence-testing
  - r
math: true
aliases:
  - /lectures/stats-in-psych/effect/
  - /lectures/stats-in-psych/effect/slide/
params:
  kind: lecture
---


The director has one afternoon for this and a pencil. The director holds the
budget of our heart clinic and will pay for counselling only if it helps by
enough. On the desk lies the psychologist's line, "about three points better".

"Three points," says the director. "Is that a lot?"

"The p-value is tiny," says the doctor, a senior physician who likes a clear
finding. "So yes."

You look after the numbers there, and a psychologist has joined to ask patients
how they feel. The points are on the PHQ-9, a depression score from 0
to 27 made of nine questions about the last two weeks, on which higher means
more symptoms. It is for screening and makes no diagnosis ([You Cannot Weigh
Sadness](/lectures/psychological-statistics/constructs/)).

## Two averages behind one line

The line comes from [the practice
trial](/lectures/psychological-statistics/constructs/#is-three-points-a-lot) of
counselling against friendly phone calls.[^1] Each of its made-up patients
was drawn by lot into one of two **arms**, and 16 therapists took both
kinds. We need the scores at weeks 0 and 12.

{{% lectures/table %}}
<div class="table-scroll">

| Arm         | Patients | Week 0 | Week 12 |
|:------------|---------:|-------:|--------:|
| Phone calls |      110 |   11.5 |     9.5 |
| Counselling |      122 |   12.0 |     7.0 |

</div>
<!--slot-->
Practice trial (simulated): average depression scores of those who stayed.
{{% /lectures/table %}}

The counselled arm fell further. The 70
patients who left early are not in these averages, and we come back to them.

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

The doctor's way is to test the two averages with a t-test, which gives a
**p-value** of 0.00001. If the
arms did not really differ, a gap at least as large as ours would turn up in
about 13 studies in a million. With a p-value below
0.05, by habit, a result is called **statistically significant**. The test takes
for granted that patients' scores do not depend on one another, which a shared
therapist may break.

Does that make the gap large? Keep the two averages and the scatter of the scores
exactly as they are, and change only the number of patients.

{{% lectures/table %}}
<div class="table-scroll">

| Patients in each arm |           p-value |
|---------------------:|------------------:|
|                   12 |              0.17 |
|                  120 |          0.000009 |
|                1,200 | below 0.000000001 |

</div>
<!--slot-->
Practice trial (simulated): the same gap between the averages in three sizes of study.
{{% /lectures/table %}}

With 12 patients in each arm we would have written "not significant". The gap did
not shrink. We only became less sure of it.

In NHANES, a health survey of US adults, people told of a heart condition score
1.7 points higher than people not told
so.[^2] That is a *smaller* gap than in the trial, yet its p-value has
35 zeros after the decimal point, where the
trial's has 4. The survey simply asked
5,054 people, and [that number weighs
heavily](/lectures/biostatistics/power/) in a p-value.

A p-value mixes the size of a difference with the number of people asked, so it
cannot answer the director. For the size we have to look at the gap itself.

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

The plainest size is the difference between the two averages at week 12.

{{% lectures/keynumber %}}
2.5
<!--slot-->

points lower on the PHQ-9 is where counselled patients end at week 12, compared
with called patients, in the practice trial. Gaps from
1.4 to
3.5 points are plausible (a 95% confidence
interval).

{{% /lectures/keynumber %}}

Week 12 alone misses that the counselled arm happened to start higher. Since
week 0 it fell 5.0 points, and the calls arm
2.1. The psychologist's "about three" is a rounding of the gap
between patients who started at the same score, which allows for that head
start ([Two Groups, Many Visits](/lectures/psychological-statistics/anova/)).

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

The director does not use the PHQ-9. "A point of what?"

Ten minutes late is a lot for a punctual train and nothing for a bus that comes
when it likes. A gap is big or small compared with how much things differ
anyway. The measure is the **standard deviation**, roughly how far a
typical patient sits from [the average](/lectures/biostatistics/intro/).

{{% lectures/walkthrough id="1" %}}
How many standard deviations is the gap?
<!--slot-->

1.  Take the gap between the averages at week 12, in points.

    9.455 − 7.000 =
    2.455

2.  See how much patients differ inside each arm, and blend the two standard
    deviations into one.

    4.108 and 4.270 give
    4.194

3.  Divide the gap by it. This is **Cohen's d**, built from the start in [Do the
    Sick Differ?](/lectures/biostatistics/par-meandiff/).

    2.455 / 4.194 =
    0.585

4.  Small studies make d a little too large on average, so shrink it
    slightly.

    0.585 × 0.997 =
    0.583

{{% lectures/result %}}

The counselled patients end 0.58 standard
deviations lower. This corrected number is called **Hedges' g**.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$d = \frac{\bar{x}_1 - \bar{x}_2}{s}$$

$$s = \sqrt{\frac{(n_1 - 1) s_1^2 + (n_2 - 1) s_2^2}{n_1 + n_2 - 2}}$$

$$g = \left(1 - \frac{3}{4 (n_1 + n_2) - 9}\right) d$$

<span class="lc-nowrap">\(\bar{x}\),</span> \(s_1\) or <span class="lc-nowrap">\(s_2\),</span> and \(n\) are the average, standard deviation and
number of patients of an arm, and \(s\) is the blend, called the pooled standard
deviation.

{{% /lectures/formula %}}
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

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Other patients would have given another number. So the computer builds new arms by
drawing from the patients of each arm, the same one perhaps more than once. It
does this 4,000 times and works out g each time,
a trick called the [**bootstrap**](/lectures/statistics/bootstrap/). The 95% confidence interval for g runs from
0.32 to
0.87, from a modest effect to a large one.

{{% lectures/deeper %}}
Which size to report, and what the test assumes
<!--slot-->

When a scale is well known, report points first: a clinician who uses the PHQ-9
can read them at once, with 10 as the usual line between mild and moderate
symptoms. For a standardised size, two details matter. The first is *which* standard deviation. We could
take the spread before the trial, which no treatment has touched, or the spread
at week 12, within the arms.[^3] The same 2.5 points
are 0.63 standard deviations by the first
ruler and 0.58 by the second. Scores were more
spread out at week 12 (4.19 against
3.90), so the later ruler is longer and the number
smaller.

The two are not even taken from the same people: the first uses all
302 patients, the second only those who stayed. Neither is wrong. Say
which one you used. Dividing by the spread of each patient's *change* gives yet
another number, and it should not be mixed with these.

The second detail is the correction for small studies. Here it is
0.997, which changes nothing that we would report. With 12
patients in each arm it would be 0.966.

The t-test of this chapter is Welch's, which does not need the two spreads to be
equal. It assumes that patients are unrelated and that the two averages vary like
a bell curve. With more than 100 patients an arm the second is safe for scores
like these. The first is doubtful, because patients share therapists, which [Patients Belong
to Therapists](/lectures/psychological-statistics/mixed/) takes up.

{{% /lectures/deeper %}}
{{% lectures/code %}}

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

## Two crowds that overlap

"0.58 of a standard deviation" helps nobody at a
meeting.

<figure id="fig-overlap">
<img src="figures/fig-overlap-1.svg" alt="Two histograms, one above the other, of depression scores from 0 to 21. The counselling arm sits further left, with its average near 7, and the phone calls arm has its average near 9.5. The two histograms cover mostly the same scores." loading="lazy">
<figcaption>Figure 1: Practice trial (simulated): depression scores at week 12. Each upright line is the average of its arm.</figcaption>
</figure>

In <a href="#fig-overlap" class="quarto-xref">Figure 1</a> the counselled patients have moved towards lower scores, yet the
two arms cover much the same ground. Many counselled patients are doing worse
than many who only got calls.

Now a game. Pick one counselled patient and one from the calls arm at random.
Over every possible pair, a tie counting as half, the counselled one has the
lower score 67 times in 100. No difference would
give about 50. This **probability of superiority** compares two *different*
people. It does not say that counselling helps
67 patients in 100.

{{% lectures/code %}}

``` r
library(ggplot2)
means <- aggregate(phq_12 ~ arm, data = done, FUN = mean)
ggplot(done, aes(phq_12, fill = arm)) +
  geom_histogram(binwidth = 1) +
  geom_vline(data = means, aes(xintercept = phq_12),
             linewidth = 0.8) +
  facet_wrap(~arm, ncol = 1, labeller = as_labeller(
    c(calls = "Phone calls", counselling = "Counselling"))) +
  scale_fill_manual(values = c(calls = "#8a4b00",
                               counselling = "#0f7981")) +
  labs(x = "Depression score at week 12", y = "Patients") +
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

## Beside gaps we know

Jacob Cohen's old labels call 0.2 small, 0.5 medium and 0.8 large, so ours is
"medium". The labels are only habits, and the director learns more from seeing
our gap beside gaps we know.

{{% lectures/table %}}
<div class="table-scroll">

| Gap between                      | Points |    g |
|:---------------------------------|-------:|-----:|
| Calls or counselling (simulated) |    2.5 | 0.58 |
| Heart condition or not (survey)  |    1.7 | 0.36 |
| Women or men (survey)            |    1.5 | 0.33 |

</div>
<!--slot-->
Practice trial (simulated) beside two gaps among US adults.
{{% /lectures/table %}}

The made-up gap is the largest of the three. The yardstick is rough,
because the survey asked other people, many of them heart patients, through an
interviewer.

{{% lectures/deeper %}}
Other ways to write the same size
<!--slot-->

The probability of superiority is also called the common language effect size.

Psychology also speaks in correlations. Code the arm as 0 or 1, and
[correlate](/lectures/biostatistics/cor/) it with the score. The result, **r**,
says the same thing as d on another dial.

Here r is 0.28. With arms of similar size, d and r can be turned
into each other:

$$r \approx \frac{d}{\sqrt{d^2 + 4}}$$

which gives 0.28 from d. Squaring r is a trap.
"Counselling explains 8% of the variance" sounds like nothing,
and Funder and Ozer call squaring r misleading.[^4]

They propose a scale for r, on which .20 is medium and .30 is large. That puts our
r near large, where Cohen's labels for d say medium. One result, two adjectives.
Funder and Ozer advise comparing an effect with findings that are already well
understood.

One more way to see the size: two bell curves as far apart as our arms would
share 77% of their area. Our scores
are not quite bell shaped, so take that as a sketch.

{{% lectures/code %}}

``` r
r <- cor(done$phq_12, done$arm == "calls")
d <- gap / end_sd
c(r = r, from_d = d / sqrt(d^2 + 4), r_squared = r^2)
```

             r     from_d  r_squared 
    0.28163355 0.28085926 0.07931746 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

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

{{% lectures/then %}}
Other ways to write the same size
{{% /lectures/then %}}
{{% /lectures/code %}}

## Does the patient notice?

A standard deviation says nothing about how anybody feels, so researchers ask
patients. Bauer-Staeb and colleagues pooled two depression trials with 1,122
people, asked at later visits whether they felt better than the time
before.[^5] Löwe and colleagues worked from the measurement error of the
scale, in older patients treated for depression.[^6]

{{% lectures/table %}}
<div class="table-scroll">

| Question                                        |   PHQ-9 points |
|:------------------------------------------------|---------------:|
| Even chance of "I feel better", on average      |            3.7 |
| The same, starting from 10, 12 or 20 points     |      3, 4 or 8 |
| Extra fall, "slightly better" over "the same"   | 2 (1.9 to 2.6) |
| Smallest change that counts for **one patient** |              5 |

</div>
<!--slot-->
What patients notice, taken from published studies of depression.
{{% /lectures/table %}}

It is tempting to say that a gap of 2.5 points is less than
5, so no patient notices it. The 5 is a change within one person, while our gap
lies between two averages, each made of patients who improved a lot, a little
or not at all. So we count the patients.[^7]

{{% lectures/walkthrough id="2" %}}
How many patients improved by 5 points or more?
<!--slot-->

1.  Count each patient's improvement: going from 12 points to 7 is 5.

2.  In each arm, count those who improved by at least 5.

    That is 33 of 110 after calls and
    64 of 122 after counselling.

3.  Turn the counts into shares.

    30% and
    52%

4.  Take one share from the other.

    52 −
    30 =
    22 percentage points

{{% lectures/result %}}

Of those who stayed, 52 in 100 counselled patients improved by 5
points or more, against 30 in 100 of those who got
calls. The difference has a 95% confidence interval of
9 to 36 percentage points.

{{% /lectures/result %}}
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

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The shares depend on the threshold, so choose it before looking, or show several,
as <a href="#fig-share" class="quarto-xref">Figure 2</a> does.

<figure id="fig-share">
<img src="figures/fig-share-1.svg" alt="Two falling step lines. From 0 to 12 points of improvement, the line of the counselling arm, solid, stays above the line of the phone calls arm, dashed. At 5 points they stand near 52% and 30%." loading="lazy">
<figcaption>Figure 2: Practice trial (simulated): patients who improved by at least so many points from week 0 to week 12. The dotted line marks 5.</figcaption>
</figure>

Do not call these patients "responders" to counselling. Many improved as much after calls only, and one
patient's change also holds [measurement
noise](/lectures/psychological-statistics/reliability/).

Patients who left had started higher,
12.9 points against
11.8. Counted as "not
improved", they bring the shares down to
41% and
23%. Report how many are missing
and which rule you used.

{{% lectures/code %}}

``` r
steps <- do.call(rbind, lapply(0:12, function(k) {
  p <- tapply(done$better >= k, done$arm, mean)
  data.frame(points = k, arm = names(p), share = as.numeric(p))
}))
names_of <- c(calls = "Phone calls", counselling = "Counselling")
ggplot(steps, aes(points, share, colour = arm, linetype = arm)) +
  geom_vline(xintercept = 5, linetype = "dotted") +
  geom_step(linewidth = 1) +
  scale_colour_manual(labels = names_of,
    values = c(calls = "#8a4b00", counselling = "#0f7981")) +
  scale_linetype_manual(labels = names_of,
    values = c(calls = "dashed", counselling = "solid")) +
  scale_x_continuous(breaks = seq(0, 12, 2)) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Points improved, at least",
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
than in 2017 to 2018, pandemic or not." The survey has everybody with a heart
condition in those two rounds, different people each time.

A t-test gives p = 0.91, so with
no change at all a difference at least this large would turn up about
91 times in 100. The doctor
concludes that there is no difference. A large p-value also appears when a study
is too small to see anything, as 12 patients an arm showed. Finding no key in a
dark drawer does not show that it is empty, unless the light is good and you
know what size of key you mean.

So we say first how large a difference would matter. The psychologist writes
down a **bound** of 2 points before looking, which is about what separated
patients who felt slightly better from those who felt the same. A smaller gap
between two groups of heart patients, in the psychologist's judgement, would
change nothing at the clinic. The bound is meant for this survey and for the
practice trial alike. Then we ask whether the data rule out a change that large.

{{% lectures/walkthrough id="3" %}}
Did the score stay the same, within 2 points?
<!--slot-->

1.  Fix the bound at 2 points, up or down, before looking.

2.  Take the earlier average away from the later one.

    4.53 − 4.48 =
    0.05

3.  Give the difference its range, a **90%** confidence interval.

    −0.60 to
    0.69

4.  Check that the whole range lies between −2 and +2.

{{% lectures/result %}}

Yes. A change of 2 points or more, up or down, does not fit these data, so the
two rounds are **equivalent** within our bound.

{{% /lectures/result %}}
{{% lectures/formula %}}

The shortcut stands for **two one-sided tests**, each at 5%:

$$H_0: \text{difference} \le -2$$

$$H_0: \text{difference} \ge 2$$

Both are rejected exactly when the 90% interval lies inside −2 to 2.

{{% /lectures/formula %}}
{{% lectures/code %}}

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

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is **equivalence testing**.[^8] Its answer is for heart patients only,
since adults without a heart condition scored
0.65
points higher in the later round.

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

{{% lectures/then %}}
Did the score stay the same, within 2 points?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Four verdicts

A gap can be asked whether it differs from zero and whether it is smaller than
what matters, which makes four verdicts. For the fourth we imagine the arms
*before* the trial started, with only 12 patients each.

<figure id="fig-verdicts">
<img src="figures/fig-verdicts-1.svg" alt="Four horizontal intervals. The trial gap at week 12 lies right of zero and crosses the upper bound: different. The change in heart patients between survey rounds covers zero and lies inside the bounds: equivalent. The gap between adults with and without a heart condition lies inside the bounds but right of zero: both. A wide interval for 12 patients per arm covers zero and both bounds: undecided." loading="lazy">
<figcaption>Figure 3: Gaps in points against a bound of 2 (dashed), with 90% intervals (thick), 95% intervals (thin) and zero (solid line). Trial rows are the practice trial (simulated), the others US adults.</figcaption>
</figure>

<a href="#fig-verdicts" class="quarto-xref">Figure 3</a> shows them from the top down.

- **Different.** The gap at week 12 differs from zero, but its interval crosses 2,
  so we cannot say whether it is below or above the bound.
- **Equivalent.** The change between survey rounds cannot be told from zero, and
  it is under 2 points.
- **Both.** The gap for a heart condition differs from zero and is also smaller
  than 2 points. This sounds odd only if "significant" is heard as "important".
- **Undecided.** With 12 an arm, zero is possible and so is a gap beyond either
  bound. Report that the study cannot tell.

The bound can decide a verdict, so it is written down, with its reason, before
anybody sees the data.

{{% lectures/deeper %}}
The two tests, and why the bound decides
<!--slot-->

A test asks whether the data fit a claim badly enough to reject it. Here there
are two claims to reject. The first says that the difference is at or below minus
the bound, the second that it is at or above plus the bound. If both fall, the
difference lies between them.

For the survey rounds both p-values are far below 0.05
(0.0000001 and
0.0000004), so both are rejected.
Two one-sided tests at 5% pass exactly when the 90% interval lies wholly inside
the bounds, which is why the walkthrough could look at the interval. It would even
fit inside bounds of 1 point. Like the t-test, these tests take the people for
unrelated to one another, and the averages for roughly bell shaped. In base R each
test is one t-test with a bound and a direction.

The bound can decide the verdict. At week 0, with all 302 patients,
counselling minus calls has a 90% interval from
−0.37
to
1.11
points. That is equivalent with a bound of 2 and undecided with a bound of 1. In a
trial drawn by lot any gap at the start is chance, and the question is only
whether it is large enough to matter.

{{% /lectures/deeper %}}

For a journal the psychologist wants more detail.

{{% lectures/deeper %}}
The sentence for a paper
<!--slot-->

It gives points, a standardised size with its ruler named, what patients did, and
how many are missing.

> In a simulated trial, patients offered counselling scored
> 2.5 points lower on the PHQ-9 at week 12 than patients
> offered phone calls (95% CI 1.4 to
> 3.5; Hedges' g =
> 0.58, 95% CI
> 0.32 to
> 0.87, pooled standard deviation at week
> 12). Of those with a score at week 12,
> 52% of the counselled patients and
> 30% of the others had improved by 5 points or
> more. Scores at week 12 were missing for 70 of
> 302 patients.

{{% /lectures/deeper %}}
{{% lectures/code %}}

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
few <- data.frame(label = "Trial start,\n12 an arm",
  gap = few_gap,
  low90 = few_gap - qt(0.95, 22) * few_se,
  high90 = few_gap + qt(0.95, 22) * few_se,
  low95 = few_gap - qt(0.975, 22) * few_se,
  high95 = few_gap + qt(0.975, 22) * few_se)
four <- rbind(
  two(calls, talk, "Trial,\nweek 12"),
  two(after, before, "Heart patients,\ntwo rounds"),
  two(ill, well, "Heart condition\nor not"),
  few)
differs <- four$low95 > 0 | four$high95 < 0
alike <- four$low90 > -bound & four$high90 < bound
four$verdict <- ifelse(differs & alike, "both",
  ifelse(differs, "different",
         ifelse(alike, "equivalent", "undecided")))
rows <- paste0(four$label, "\n", toupper(four$verdict))
four$row <- factor(rows, levels = rev(rows))
ggplot(four, aes(gap, row)) +
  geom_vline(xintercept = 0) +
  geom_vline(xintercept = c(-bound, bound),
             linetype = "dashed") +
  geom_linerange(aes(xmin = low95, xmax = high95)) +
  geom_linerange(aes(xmin = low90, xmax = high90),
                 linewidth = 2.5, colour = "#0f7981") +
  geom_point(size = 3, colour = "black") +
  labs(x = "Difference in points", y = NULL)
```

{{% /lectures/code %}}

## Where the afternoon ends

The director wants one line.

{{% lectures/takeaway %}}

At week 12 the practice trial's arms are 2.5 points apart
(95% interval 1.4 to
3.5, Hedges' g
0.58). The gap differs from zero, and we cannot
yet say whether it is above or below the 2 points that would matter.

{{% /lectures/takeaway %}}

"So there is something there," says the director, "and you cannot tell me
whether it is enough." You agree. Under "about three points better" the director
writes "2.5, could be under 2" and puts the pencil down.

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

[^7]: Improved or not, arm by arm, is a two-by-two table. The interval for
    the difference between the two shares comes from the same kind of table as the
    tests in [The Label That Lied](/lectures/biostatistics/independence/).

[^8]: Lakens, D., Scheel, A. M., & Isager, P. M. (2018). Equivalence testing
    for psychological research: A tutorial. *Advances in Methods and Practices in
    Psychological Science*, 1(2), 259--269.
    <https://doi.org/10.1177/2515245918770963>
