---
title: Before the First Patient
description: >-
  The doctor plans a trial that no sample size calculator has a box for. We play
  it on the computer before running it, and see what lost patients, uneven
  groups and health centres cost, and what a study that is too small does to its
  winners.
date: 2020-12-12T00:00:00.000Z
weight: 70
tags:
  - power
  - study-design
  - uncertainty
  - r
math: true
params:
  kind: lecture
---


[The bootstrap](/lectures/statistics/bootstrap/) says how sure we are after a
study. The doctor wants to know that before one, and lays a page on the
statistician's desk.

"A walking programme, run by health centres. We measure the highest heart rate
on an exercise test, with the programme and without. How many patients?"

A walking group belongs to its centre, so whole centres are drawn by lot, two
to get the programme for each one that does not. About a fifth of the patients,
the doctor expects, will not come back for the test.

This trial is **invented**, and nothing here says whether walking helps anybody.
The patients we borrow to plan it are real: the 303 in our folder.

## The calculator has no box for that

The doctor has already tried the sample size calculator of [How Sure, How
Many?](/lectures/biostatistics/power/). It wants the difference worth finding,
10 beats a minute; the **standard deviation**, a patient's typical distance from
the average, about 23 beats in our folder; and the **power**, the chance of
finding that difference if it is there, by custom 80 in 100.

It answers 85 patients in each group. "That makes 170," says
the doctor. "Nine centres of 19. Done."

"Which of your groups has 85?" asks the statistician.

The calculator takes for granted two equal groups, that everybody returns, and
that patients are strangers to one another. The plan breaks all three. Pretend
that it fits, and we get a number with no hint of how wrong it is. And where did the 10 come from?

{{% lectures/code %}}

``` r
y <- heart$thalach # highest heart rate in the exercise test
c(mean = mean(y), sd = sd(y))
```

         mean        sd 
    149.64686  22.90516 

``` r
calc <- power.t.test(delta = 10, sd = 23, power = 0.8)
calc$n
```

    [1] 84.01238

{{% /lectures/code %}}

## Ten beats, says who?

"Let us not guess," says the doctor. "A small trial run first, a **pilot**, with
10 patients a group. Whatever difference it shows, we plan for that."

We can test this. In our **simulated** world the
programme adds exactly 10 beats to everybody. Each pilot draws patients at
random from our folder, adds the 10 to one group, and reports what it sees.

<figure id="fig-pilot">
<img src="figures/fig-pilot-1.svg" alt="Two histograms. Above, the differences that the pilots report: a wide bell centred on 10 beats, reaching from below minus 10 to above 30. Below, the standard deviations they report: centred near 23 beats and reaching from about 12 to 33." loading="lazy">
<figcaption>Figure 1: 5,000 simulated pilots with 10 patients a group, drawn from our folder. Lines: the truth we built in (top) and the spread in the folder (bottom).</figcaption>
</figure>

The truth is 10, yet the middle 95 pilots in 100 report anything from
−10 to 30 beats (<a href="#fig-pilot" class="quarto-xref">Figure 1</a>). In
17 pilots of 100 the programme
seems to add nothing, or to lower the heart rate.

The spread behaves better, and still poorly: from 15 to
30 beats. Planning for the same 10 beats, one pilot would ask
for 36 patients a group and another for 140. Our
whole folder is a much steadier guide.

So the difference to plan for comes from people: what a patient would notice,
or what would change what the doctor does. British guidance for trials asks for
a difference that matters to a group such as patients or clinicians, and warns
that pilots are typically too small to say what difference is realistic.[^1]
The doctor stays with 10 beats. It is a judgement, and it is written down as
one.

{{% lectures/code %}}

``` r
pilot <- function() {
  with_it <- sample(y, 10, replace = TRUE) + 10
  without <- sample(y, 10, replace = TRUE)
  c(difference = mean(with_it) - mean(without),
    spread = sqrt((var(with_it) + var(without)) / 2))
}
set.seed(1)
pilots <- replicate(5000, pilot())
apply(pilots, 1, quantile, c(0.025, 0.5, 0.975))
```

          difference   spread
    2.5%        -9.9 15.12428
    50%          9.9 22.50025
    97.5%       30.3 29.76239

``` r
library(ggplot2)
what <- c("Difference between the groups (beats)",
          "Standard deviation (beats)")
what <- factor(what, levels = what)
shown <- data.frame(
  value = c(pilots["difference", ], pilots["spread", ]),
  what = rep(what, each = 5000))
truth <- data.frame(value = c(10, sd(y)), what = what)
ggplot(shown, aes(value)) +
  geom_histogram(binwidth = 1.5) +
  geom_vline(data = truth, aes(xintercept = value),
             linewidth = 0.9) +
  facet_wrap(~what, ncol = 1, scales = "free") +
  labs(x = NULL, y = "Pilots")
```

{{% /lectures/code %}}

## One number is not enough

A test is a rule, fixed before any data: declare a difference if the p-value
falls below 0.05, that is, if a gap this large would turn up less than 5 times
in 100 were there no difference at all.

Power is the chance that the rule declares a difference. It depends on what is
true, which nobody knows. So a study has no single power. It has a curve.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Three valley-shaped curves of the chance of declaring a difference against the true difference, from minus 20 to plus 20 beats. All three touch 5 in 100 at zero. The curve for 200 a group is narrow and reaches 100 near plus and minus 12. The curve for 85 passes 80 at 10 beats. The curve for 20 is shallow and is still below 80 at 20 beats." loading="lazy">
<figcaption>Figure 2: Power of the t-test with 20, 85 and 200 patients in each group (standard deviation 23 beats). Dotted line: 80 in 100.</figcaption>
</figure>

At a true difference of zero, all three curves in <a href="#fig-curves" class="quarto-xref">Figure 2</a> sit at 5: the
false alarms that the rule allows, however many patients there are. A true difference of 10 beats is found
27 times in 100 with 20 patients a group,
80 times with 85, and
99 times with 200. To plan is to pick a curve that
is high where it matters. That is easy with a formula, and the doctor's plan has none.

{{% lectures/deeper %}}
Is there a better rule? Neyman, Pearson and the curve
<!--slot-->

In the 1930s Jerzy Neyman and Egon Pearson asked which rule, among all with the
same false alarm risk, finds most. Take the simplest case: the data \(x\) come
either from a distribution \(f_0\) (nothing there) or from one fully given other,
<span class="lc-nowrap">\(f_1\).</span>

**The lemma.** Pick a number \(k \ge 0\) and reject when
<span class="lc-nowrap">\(f_1(x) > k f_0(x)\).</span> Say this rule has false alarm
risk <span class="lc-nowrap">\(\alpha\).</span> No other rule with a risk of \(\alpha\) or less has more power.

**Proof.** Write a rule as <span class="lc-nowrap">\(\phi(x)\),</span> 1 for reject and 0 for keep. Let
\(\phi\) be the rule above and \(\phi^*\) any other. Where
<span class="lc-nowrap">\(f_1 > k f_0\),</span> \(\phi = 1\) and so <span class="lc-nowrap">\(\phi - \phi^* \ge 0\).</span> Elsewhere
\(\phi = 0\) and <span class="lc-nowrap">\(\phi - \phi^* \le 0\).</span> Either way

$$(\phi - \phi^*)(f_1 - k f_0) \ge 0$$

Add this over all possible data (a sum, or an integral). The total of
\(\phi f_1\) is the power, <span class="lc-nowrap">\(1-\beta\),</span> and that of \(\phi f_0\) the false
alarm risk. So

$$(1-\beta) - (1-\beta^*) \ge k (\alpha - \alpha^*)$$

The right side is zero or more, because \(k \ge 0\) and
<span class="lc-nowrap">\(\alpha^* \le \alpha\).</span> That is the proof.

**A coin.** Ten tosses; fair, or heads 7 times in 10? The ratio \(f_1/f_0\)
rises with every head, so the best rule rejects for many heads. "8 or more" has a
false alarm risk of 56 in 1,024. There are \(2^{11}\) rules that reject on some set of counts. We can try them
all, and the best with that risk or less is indeed to
reject at 8, 9, 10 heads, with a power
of 38 in 100.

**A mean.** With normal data of known spread, \(f_1/f_0\) rises with the sample
mean, whatever positive difference \(\delta\) stands behind <span class="lc-nowrap">\(f_1\).</span> So one rule,
"reject if the mean is large", is best against all of them at once. With both
directions open, no rule wins everywhere. The usual two-sided one is the best
among rules that are never less likely to reject when there is a difference
than when there is none.

**The curve.** If the estimate is normal with standard error \(\mathrm{SE}\) and
<span class="lc-nowrap">\(z = 1.96\),</span> the power of the two-sided rule is

$$\Phi\left(\frac{\delta}{\mathrm{SE}} - z\right) +
\Phi\left(-\frac{\delta}{\mathrm{SE}} - z\right)$$

**When the spread is estimated too.** Two groups, \(n_1\) and <span class="lc-nowrap">\(n_2\),</span> normal
with the same <span class="lc-nowrap">\(\sigma\).</span> Let \(c = \sqrt{1/n_1 + 1/n_2}\) and \(s\) the pooled
standard deviation on \(\nu = n_1 + n_2 - 2\) degrees of freedom. Then

$$T = \frac{\bar{x}_1 - \bar{x}_2}{s c}
= \frac{Z + \lambda}{\sqrt{V / \nu}}$$

Here \(Z\) is standard normal, \(V = \nu s^2 / \sigma^2\) is chi-squared with
\(\nu\) degrees of freedom, the two are independent, and

$$\lambda = \frac{\delta}{\sigma c}$$

That ratio has the **noncentral t distribution**, with \(\nu\) degrees of
freedom and noncentrality <span class="lc-nowrap">\(\lambda\).</span> Power is the area of it beyond the two
critical values. We check our function against `R`'s own, and against 10,000
simulated studies.

`strict = TRUE` counts both tails, as we do. It matters only when the power is
low.

{{% lectures/code %}}

``` r
sets <- expand.grid(rep(list(0:1), 11)) # every possible rule
risk <- as.matrix(sets) %*% dbinom(0:10, 10, 0.5)
found <- as.matrix(sets) %*% dbinom(0:10, 10, 0.7)
allowed <- risk <= 56 / 1024 + 1e-12
best <- unlist(sets[allowed, ][which.max(found[allowed]), ])
c(rules = nrow(sets), power = max(found[allowed]))
```

           rules        power 
    2048.0000000    0.3827828 

``` r
unname(which(best == 1)) - 1 # where the best rule rejects
```

    [1]  8  9 10

``` r
set.seed(2)
runs <- replicate(10000, t.test(rnorm(85, 10, 23),
  rnorm(85, 0, 23), var.equal = TRUE)$p.value < 0.05)
c(ours = power_at(10, 85),
  R = power.t.test(n = 85, delta = 10, sd = 23,
                   strict = TRUE)$power,
  simulated = mean(runs))
```

         ours         R simulated 
    0.8046191 0.8046191 0.8061000 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# chance of p < 0.05, two groups of n, true difference delta
power_at <- function(delta, n, sd = 23) {
  df <- 2 * n - 2
  cut <- qt(0.975, df)
  shift <- delta / (sd * sqrt(2 / n))
  pt(cut, df, ncp = shift, lower.tail = FALSE) +
    pt(-cut, df, ncp = shift)
}
sapply(c(20, 85, 200), function(n) power_at(c(0, 5, 10), n))
```

              [,1]      [,2]      [,3]
    [1,] 0.0500000 0.0500000 0.0500000
    [2,] 0.1028364 0.2912477 0.5826776
    [3,] 0.2682104 0.8046191 0.9912812

``` r
sizes <- c(20, 85, 200)
curves <- expand.grid(delta = seq(-20, 20, 0.25), n = sizes)
curves$power <- 100 * mapply(power_at, curves$delta, curves$n)
curves$size <- factor(curves$n, levels = sizes)
tags <- data.frame(delta = c(12.3, 9, 7.8),
                   power = c(33, 60, 90),
                   label = c("20", "85", "200"))
ggplot(curves, aes(delta, power)) +
  geom_hline(yintercept = 80, linetype = "dotted") +
  geom_hline(yintercept = 5, colour = "#8a4b00",
             linewidth = 0.4) +
  geom_line(aes(linetype = size), linewidth = 0.9,
            colour = "#0f7981") +
  geom_text(data = tags, aes(label = label), hjust = 0) +
  annotate("text", x = -20, y = 10, label = "5 in 100",
           hjust = 0, vjust = 0) +
  scale_linetype_manual(values = c("dashed", "solid", "longdash"),
                        guide = "none") +
  scale_y_continuous(breaks = c(0, 20, 40, 60, 80, 100),
                     limits = c(0, 100)) +
  labs(x = "True difference (beats a minute)",
       y = "Found, in 100 studies")
```

{{% lectures/then %}}
Is there a better rule? Neyman, Pearson and the curve
{{% /lectures/then %}}
{{% /lectures/code %}}

## Play the study before you run it

A computer can run the trial first: invent the patients, analyse them
exactly as we plan to analyse the real ones, note whether the difference was
found, and repeat thousands of times. The share of runs that find it is the
power. This is **power by simulation**.[^2] First try it where the
calculator does work: two groups of 85, nobody lost.

{{% lectures/walkthrough id="1" %}}
What do ten rehearsals of the study find?
<!--slot-->

1.  Run ten invented trials, adding 10 beats to one group of each. The
    differences they see, in beats:

    11.3, 12.0, 14.8, 12.8, 6.3, 11.4, 8.7, 10.8, 9.0, 9.4

2.  Give each a 1 if its p-value is below 0.05, and a 0 if not.

    1, 1, 1, 1, 0, 1, 1, 1, 1, 1

3.  Add them up and divide by ten.

    9 / 10 = 0.9

{{% lectures/result %}}

The difference is found in 9 rehearsals of 10. Ten are too few to
tell a power of 70 in 100 from one of 90.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
set.seed(3)
ten <- replicate(10, {
  with_it <- sample(y, 85, replace = TRUE) + 10
  without <- sample(y, 85, replace = TRUE)
  c(difference = mean(with_it) - mean(without),
    p = t.test(with_it, without)$p.value)
})
round(t(ten), 3)
```

          difference     p
     [1,]     11.294 0.001
     [2,]     12.047 0.000
     [3,]     14.835 0.000
     [4,]     12.812 0.001
     [5,]      6.341 0.105
     [6,]     11.365 0.001
     [7,]      8.671 0.016
     [8,]     10.800 0.003
     [9,]      9.035 0.007
    [10,]      9.435 0.009

``` r
found <- as.integer(ten["p", ] < 0.05)
found
```

     [1] 1 1 1 1 0 1 1 1 1 1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Ten thousand rehearsals say 81 in 100, and the calculator said
80. Other random numbers would give a slightly different share: with 1,000 runs,
about 2.5 points either way near 80; with 10,000, less than 1.[^3]

Now add what the calculator could not take, one thing at a time.

**Two in the programme for one without.** The same 170 patients, and
one more so that they split in three: 114 and 57. Power 76.

**A fifth do not come back.** We assume that who stays away has nothing to do
with their heart, which is hopeful. [Missing
values](/lectures/statistics/missing/) are a chapter of their own. Power
66.

**Health centres.** Patients of one centre share a neighbourhood, a nurse and a
walking path, so they resemble one another a little. The measure of that is the
**intracluster correlation**: 0 if centre makes no difference, 1 if its patients
are copies.

Nobody has measured it for our heart rate. For blood pressure in 32 health
centres of a real trial in Ghana we find 0.049, so we assume
0.05. The analysis compares one average per centre, as in
[Randomise the Village](/lectures/community-epidemiology/trial/).

<a href="#fig-steps" class="quarto-xref">Figure 3</a> puts it all together.

<figure id="fig-steps">
<img src="figures/fig-steps-1.svg" alt="A dot plot of power in 100. Calculator, two equal groups: 80. Patients drawn from our folder: 81. Two to one: 76. A fifth lost: 66. Whole health centres: 35, far below a dotted line at 80." loading="lazy">
<figcaption>Figure 3: The same 10 beats and about 170 patients, simulated. Each line adds one feature of the doctor’s plan to those above it.</figcaption>
</figure>

The lopsided shape of real heart rates hardly matters. The centres take half of what is left.

{{% lectures/keynumber %}}
35 in 100
<!--slot-->

is the chance that the doctor's plan, with its 6 centres against 3, finds a true difference of 10 beats. The calculator had promised 80.

{{% /lectures/keynumber %}}

Such a study would more likely than not miss what it was built to find, after
asking its patients for their time.

{{% lectures/takeaway %}}

If you can say how the data will arise and how you will analyse them, you can
find the power: play the study many times and count.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
# a plan is a function: invent one trial, give its p-value
power_of <- function(plan, runs = 10000) {
  mean(replicate(runs, plan()) < 0.05)
}
# two groups of patients, some of whom do not come back
two_groups <- function(n1, n0, delta = 10, drop = 0) {
  with_it <- sample(y, n1, replace = TRUE) + delta
  without <- sample(y, n0, replace = TRUE)
  t.test(with_it[runif(n1) >= drop],
         without[runif(n0) >= drop])$p.value
}
set.seed(4)
same <- power_of(function() two_groups(85, 85))
same
```

    [1] 0.8103

``` r
set.seed(5)
uneven <- power_of(function() two_groups(114, 57))
lost <- power_of(function() two_groups(114, 57, drop = 0.2))
c(two_to_one = uneven, fifth_lost = lost)
```

    two_to_one fifth_lost 
        0.7640     0.6646 

``` r
ghana <- read.csv("../../data/ghana.csv")
done <- ghana[!is.na(ghana$sbp_12), ]
fit <- anova(lm(sbp_12 ~ arm + factor(centre), data = done))
between <- fit[2, "Mean Sq"]
within <- fit[3, "Mean Sq"]
m <- mean(table(done$centre))
icc_ghana <- (between - within) / (between + (m - 1) * within)
icc_ghana
```

    [1] 0.04930694

``` r
# k1 centres with the programme, k0 without, m patients in each
in_centres <- function(k1, k0, m = 19, icc = 0.05,
                       delta = 10, drop = 0.2) {
  k <- k1 + k0
  centre <- rep(seq_len(k), each = m)
  own <- sample(y, k * m, replace = TRUE) - mean(y)
  value <- mean(y) + sqrt(1 - icc) * own +
    rnorm(k, 0, sqrt(icc) * sd(y))[centre] +
    delta * (centre <= k1)
  stays <- runif(k * m) >= drop
  means <- rowsum(value[stays], centre[stays])[, 1] /
    tabulate(centre[stays], k)
  t.test(means[1:k1], means[-(1:k1)], var.equal = TRUE)$p.value
}
thirds <- 3:10 # centres without the programme
set.seed(6)
by_centres <- sapply(thirds, function(h) {
  power_of(function() in_centres(2 * h, h), 5000)
})
rbind(centres = 3 * thirds, power = round(by_centres, 3))
```

             [,1]   [,2]   [,3]   [,4]   [,5]  [,6]   [,7]   [,8]
    centres 9.000 12.000 15.000 18.000 21.000 24.00 27.000 30.000
    power   0.352  0.472  0.594  0.673  0.763  0.82  0.872  0.888

``` r
step_names <- c("Calculator", "Our patients", "Two to one",
                "A fifth lost", "Health centres")
steps <- data.frame(
  step = factor(step_names, levels = rev(step_names)),
  power = c(100 * power_at(10, 85), 100 * same, 100 * uneven,
            100 * lost, 100 * final))
ggplot(steps, aes(power, step)) +
  geom_vline(xintercept = 80, linetype = "dotted") +
  geom_segment(aes(x = 0, xend = power, yend = step),
               colour = "#0f7981", linewidth = 1.2) +
  geom_point(size = 4) +
  geom_text(aes(x = 93, label = round(power)), hjust = 1) +
  scale_x_continuous(limits = c(0, 93),
                     breaks = seq(0, 80, 20)) +
  labs(x = "Found, in 100 trials", y = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## How many, then?

Add centres, two with the programme for each one without, until
the difference is found 80 times in 100.

<figure id="fig-centres">
<img src="figures/fig-centres-1.svg" alt="A rising curve of power against the number of health centres, from 35 in 100 with 9 centres to 89 with 30. It crosses the dotted line at 80 with 24 centres." loading="lazy">
<figcaption>Figure 4: Power of the doctor’s whole plan, simulated, 5,000 trials a point. A fifth of patients lost, intracluster correlation 0.05, true difference 10 beats.</figcaption>
</figure>

The curve in <a href="#fig-centres" class="quarto-xref">Figure 4</a> gets past 80 at **24 centres**,
16 with the programme and 8 without. That is
456 patients, about
2.7 times what the calculator said.

Could nine centres simply take more patients? With 50 each the power is
50 in 100, with 1,000 each still only
66. Only more centres iron out the differences
between centres.

"And if your 0.05 is wrong?" says the statistician. With 0.02 the plan needs
about 18 centres, with 0.10 about 33. An honest plan gives its
number and says how far it moves when the guesses do.

{{% lectures/deeper %}}
The rehearsal function: checks, a formula, other plans
<!--slot-->

`power_of()` takes a plan: any function that invents one study, analyses it and
returns a p-value. To study another design, write another such function. For
planning a simulation, running it and reporting it, see Morris and others.

**The Monte Carlo error** of a share \(\hat{p}\) from \(R\) runs is

$$\sqrt{\frac{\hat{p}(1-\hat{p})}{R}}$$

At 0.8 and \(R = 1000\) it is 0.013, and 1.96 times
that is the 2.5 points of the text.

**Check the false alarms.** Set the difference to zero. An honest rule should
declare one about 5 times in 100. We also try the wrong analysis, a t-test on
patients as if the centres did not exist.

Both lines are false alarm rates. The planned analysis raises
5 in 100, the wrong one
13. A rehearsal with the wrong analysis would
have reported a high power, falsely.

**A formula to compare with.** A centre with \(m\) patients has an average whose
variance is

$$\sigma^2 \left( \rho + \frac{1-\rho}{m} \right)
= \frac{\sigma^2}{m} \left( 1 + (m-1)\rho \right)$$

where \(\rho\) is the intracluster correlation and \(1 + (m-1)\rho\) the
**design effect**. With \(k_1\) and \(k_0\) centres, the variance of the
difference is that times <span class="lc-nowrap">\(1/k_1 + 1/k_0\).</span> As \(m\) grows it does not vanish:
it stops at <span class="lc-nowrap">\(\sigma^2 \rho\, (1/k_1 + 1/k_0)\).</span> That is why centres count.

So here a formula exists after all, close to the simulation. It was written for
this plan. Change the analysis, let centres differ in size, or let dropout depend
on the patient, and the simulation needs a changed line where the algebra may
need a new paper. [Randomise the Village](/lectures/community-epidemiology/trial/) uses the design effect to turn patients
into centres, and [Seven Thousand
Answers](/lectures/statistics/dependence/) goes further into readings that hang
together.

**A skewed outcome.** ST depression on the exercise ECG is far from a bell:
many zeros and a long tail. Suppose a programme cuts everybody's value by 40%.
Which test should the plan name?

With 85 a group the t-test finds it 83 times in 100,
the rank test 45. The many zeros stay zeros, and
ranks see little in them. A guess that the rank test must win with skewed data
would have been wrong here. The two also ask slightly different questions, so
choose by the question first.

{{% lectures/code %}}

``` r
# the wrong analysis: every patient counted on their own
naive <- function(k1, k0, m = 19, icc = 0.05, drop = 0.2) {
  centre <- rep(seq_len(k1 + k0), each = m)
  value <- sqrt(1 - icc) * (sample(y, length(centre), TRUE) -
    mean(y)) + rnorm(k1 + k0, 0, sqrt(icc) * sd(y))[centre]
  stays <- runif(length(centre)) >= drop
  t.test(value[stays & centre <= k1],
         value[stays & centre > k1])$p.value
}
set.seed(9)
alarms <- c(
  per_centre = power_of(function() in_centres(6, 3, delta = 0)),
  per_patient = power_of(function() naive(6, 3)))
alarms
```

     per_centre per_patient 
         0.0503      0.1326 

``` r
by_formula <- function(k1, k0, m = 19, icc = 0.05, drop = 0.2) {
  n <- m * (1 - drop) # patients analysed in a centre, on average
  se <- sd(y) * sqrt((icc + (1 - icc) / n) * (1 / k1 + 1 / k0))
  df <- k1 + k0 - 2
  pt(qt(0.975, df), df, ncp = 10 / se, lower.tail = FALSE)
}
rbind(formula = c(by_formula(6, 3), by_formula(16, 8)),
      simulated = by_centres[c(1, 6)])
```

                   [,1]      [,2]
    formula   0.3561561 0.8192752
    simulated 0.3522000 0.8198000

``` r
st <- heart$oldpeak
skewed <- function(test) {
  with_it <- 0.6 * sample(st, 85, replace = TRUE)
  without <- sample(st, 85, replace = TRUE)
  test(with_it, without)$p.value
}
rank_test <- function(a, b) wilcox.test(a, b, exact = FALSE)
set.seed(10)
by_test <- c(t = power_of(function() skewed(t.test), 4000),
             rank = power_of(function() skewed(rank_test), 4000))
by_test
```

          t    rank 
    0.82675 0.44700 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The doctor finds a cheaper answer.

{{% lectures/code %}}

``` r
grown <- data.frame(centres = 3 * thirds,
                    power = 100 * by_centres)
ggplot(grown, aes(centres, power)) +
  geom_hline(yintercept = 80, linetype = "dotted") +
  geom_line(linewidth = 0.9, colour = "#0f7981") +
  geom_point(size = 3) +
  geom_point(data = grown[grown$centres == centres_need, ],
             shape = 21, size = 7, stroke = 1.2) +
  scale_x_continuous(breaks = 3 * thirds) +
  scale_y_continuous(limits = c(0, 100),
                     breaks = seq(0, 100, 20)) +
  labs(x = "Health centres (19 patients each)",
       y = "Found, in 100 trials")
```

``` r
set.seed(7)
fuller <- c(
  m50 = power_of(function() in_centres(6, 3, 50), 5000),
  m1000 = power_of(function() in_centres(6, 3, 1000), 2000))
fuller
```

       m50  m1000 
    0.4982 0.6565 

``` r
# fewest centres that reach 80, for another correlation
fewest <- function(icc) {
  for (h in 3:20) {
    share <- power_of(
      function() in_centres(2 * h, h, icc = icc), 4000)
    if (share >= 0.8) return(3 * h)
  }
}
set.seed(8)
k_low <- fewest(0.02)
k_high <- fewest(0.10)
c(icc_0.02 = k_low, icc_0.10 = k_high)
```

    icc_0.02 icc_0.10 
          18       33 

{{% lectures/then %}}
The rehearsal function: checks, a formula, other plans
{{% /lectures/then %}}
{{% /lectures/code %}}

## What a small study does to its winners

"Or forty patients," says the doctor. "We can always try. If it comes out
significant, we have our answer."

Say the programme truly adds a modest 5 beats. We simulate 20,000 studies with
two groups of 20 from our folder.

<figure id="fig-small">
<img src="figures/fig-small-1.svg" alt="Two histograms of the differences found. Above, all studies: a wide bell centred near 5 beats, reaching from about minus 20 to 30, dark only in its far tails. Below, only the studies with p below 0.05: a large lump above about 11 beats and a very small one below about minus 11, with nothing near the true value of 5." loading="lazy">
<figcaption>Figure 5: 20,000 simulated studies of 20 patients a group. The true difference is 5 beats (line). Dark: studies with p below 0.05.</figcaption>
</figure>

Only 10 studies in 100 find anything. Look at what those
few report (<a href="#fig-small" class="quarto-xref">Figure 5</a>). Whatever their direction, their differences average
17 beats, about 3.5 times the truth. And
4 in 100 of them say that the programme *lowers*
the heart rate.

With so few patients, it typically takes a gap of about
15 beats to get below 0.05. A
study this small can hardly be significant and report 5.
Gelman and Carlin call the two faults the error of magnitude and the error of
sign, and advise working them out before a study is run.[^4] The same
overstatement, the winner's curse, appears in [Would It Happen
Again?](/lectures/psychological-statistics/replication/).

{{% lectures/takeaway %}}

When a study that is too small does find something, it finds too much, and
sometimes the opposite.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
set.seed(11)
small <- replicate(20000, {
  with_it <- sample(y, 20, replace = TRUE) + 5
  without <- sample(y, 20, replace = TRUE)
  c(difference = mean(with_it) - mean(without),
    p = t.test(with_it, without)$p.value)
})
sig <- small["p", ] < 0.05
winners <- small["difference", sig]
c(power = mean(sig), size = mean(abs(winners)),
  times_truth = mean(abs(winners)) / 5,
  wrong_way = mean(winners < 0))
```

          power        size times_truth   wrong_way 
     0.10060000 17.37363320  3.47472664  0.03628231 

``` r
panels <- c("All studies", "Only those with p below 0.05")
panels <- factor(panels, levels = panels)
tried <- data.frame(difference = small["difference", ], sig,
                    panel = panels[1])
kept <- tried[tried$sig, ]
kept$panel <- panels[2]
words <- data.frame(difference = c(-24, 31), panel = panels[2],
                    label = c("wrong\nway", "too\nbig"))
ggplot(rbind(tried, kept), aes(difference)) +
  geom_histogram(aes(fill = sig), binwidth = 1, boundary = 0) +
  geom_vline(xintercept = 5, linewidth = 0.9) +
  geom_text(data = words, aes(y = Inf, label = label),
            hjust = c(0, 1), vjust = 1.3, lineheight = 0.9) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c("#b4b7ba", "#8a4b00"),
                    guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Difference found (beats a minute)", y = "Studies")
```

{{% /lectures/code %}}

## When the question is how much

"Suppose," says the statistician, "you want not a yes or a no, but the number:
how many beats does it add?"

Then plan for the width of the **confidence interval**, the range of plausible
values. For two equal groups with nobody lost, an interval that reaches about 5
beats to each side needs 163 patients in each group. With
85, it reaches about 7. So a study big
enough to declare 10 beats can still leave the doctor unsure whether the gain is
3 or 17.

{{% lectures/code %}}

``` r
# half-width of a 95% interval: 1.96 standard errors
n_width <- 2 * (23 / (5 / 1.96))^2
c(n_for_5 = n_width, half_width_85 = 1.96 * 23 * sqrt(2 / 85))
```

          n_for_5 half_width_85 
       162.576512      6.914956 

{{% /lectures/code %}}

## Who gains more? That costs four times as much

"And I want to know," says the doctor, "whether it works better in women than in
men."

That is an **interaction**: a difference between two differences. Take 160
patients, and suppose for the sum that half are women.

{{% lectures/walkthrough id="2" %}}
How much less sure is a difference between differences?
<!--slot-->

1.  The programme's effect compares two averages of 80 patients. Its
    **standard error**, how far an estimate typically misses:

    23 × √(1/80 + 1/80) = 3.64 beats

2.  The interaction compares four averages of 40: the effect in women minus the
    effect in men. All four bring their own error.

    23 × √(4/40) = 7.27 beats

3.  It is twice as large. A standard error halves only with four times the
    patients.

    4 × 160 = 640

{{% lectures/result %}}

To find an interaction as large as the main effect, with the same power, takes
about four times the patients.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
se_main <- 23 * sqrt(1 / 80 + 1 / 80)
se_inter <- 23 * sqrt(4 / 40)
c(main = se_main, interaction = se_inter,
  ratio = se_inter / se_main)
```

           main interaction       ratio 
       3.636619    7.273239    2.000000 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

And an interaction may well be smaller than the effect itself. If it is half as
large, the price is **sixteen** times the patients. A trial with 80 in 100 power
for its effect has only about 29 for an
interaction of the same size.[^5] So finding no difference between women
and men would not mean that there is none. [Looking Too
Often](/lectures/statistics/multiplicity/) returns to subgroups.

{{% lectures/deeper %}}
Interactions, widths and guesses that are uncertain
<!--slot-->

**The interaction.** With \(N\) patients, half in each arm and half of each sex,
each of the four cells holds <span class="lc-nowrap">\(N/4\),</span> and each cell average has variance
<span class="lc-nowrap">\(4\sigma^2/N\).</span> A sum or difference of independent averages adds their
variances. The effect of the programme is a difference of two arm averages of
<span class="lc-nowrap">\(N/2\),</span> and the interaction a difference of differences of four:

$$\operatorname{Var}(\text{effect}) = \frac{4 \sigma^2}{N}$$

$$\operatorname{Var}(\text{interaction}) = \frac{16 \sigma^2}{N}$$

If a share \(q\) are men in both arms, the second becomes
<span class="lc-nowrap">\(4\sigma^2 / (N q (1-q))\),</span> and the factor four becomes <span class="lc-nowrap">\(1 / (q(1-q))\):</span> more
than four for any uneven split. A check by simulation, in a bell-shaped world:

**Planning a width.** A 95% interval for a difference of two means reaches
about \(w = 1.96 \, \sigma \sqrt{2/n}\) to each side. Turned around:

$$n = \frac{2 \times 1.96^2 \sigma^2}{w^2}$$

With \(\sigma = 23\) and \(w = 5\) that is 162.6. For one mean or one proportion the formulas are in
[How Sure, How Many?](/lectures/biostatistics/power/). For a difference of two
proportions, with half-width \(w\) and \(n\) in each group:

$$n = \frac{1.96^2 \left(p_1(1-p_1) + p_2(1-p_2)\right)}{w^2}$$

**A width is only expected.** The study will estimate its own <span class="lc-nowrap">\(\sigma\),</span> so its
interval comes out wider than planned about half the time. To be 80 in 100 sure
of 5 beats, use <span class="lc-nowrap">\(\nu s^2/\sigma^2 \sim \chi^2_\nu\):</span>

That takes 175 patients in each group.

**An uncertain spread.** A pilot with 10 a group that reports 23 beats cannot
rule out more. A cautious plan uses an upper confidence limit, here the one that
the true spread stays below 80 times in 100:

That is 27 beats instead of 23, and 118 patients a
group instead of 85.

**An uncertain difference.** Power assumes the true difference. One may instead
describe the doubt about it by a distribution and average the power over it.
This average is called **assurance**.[^6] Say the doctor's belief is a bell
around 10 beats with a standard deviation of 5:

The assurance, which counts only findings that favour the programme, is well
below 80. The small differences that the belief allows lose more than the large
ones gain.

{{% lectures/code %}}

``` r
inter <- function(total, size) {
  woman <- rep(0:1, total / 2)
  arm <- rep(0:1, each = total / 2)
  value <- rnorm(total, size * arm * woman, 23)
  coef(summary(lm(value ~ arm * woman)))["arm:woman", 4]
}
set.seed(12)
c(effect_160 = power_at(10, 80),
  inter_160 = power_of(function() inter(160, 10), 2000),
  inter_640 = power_of(function() inter(640, 10), 2000),
  half_2560 = power_of(function() inter(2560, 5), 1000))
```

    effect_160  inter_160  inter_640  half_2560 
     0.7802676  0.2840000  0.7780000  0.7770000 

``` r
sure <- function(n) { # chance that the half-width is 5 or less
  df <- 2 * n - 2
  pchisq(df * (5 / (qt(0.975, df) * 23 * sqrt(2 / n)))^2, df)
}
n_sure <- min(which(sure(1:400 + 1) >= 0.8)) + 1
c(at_163 = sure(163), n_for_80 = n_sure)
```

         at_163    n_for_80 
      0.4858666 175.0000000 

``` r
high_sd <- 23 * sqrt(18 / qchisq(0.2, 18))
n_high <- power.t.test(delta = 10, sd = high_sd, power = 0.8)$n
c(upper_sd = high_sd, n = n_high)
```

     upper_sd         n 
     27.21417 117.22746 

``` r
set.seed(13)
guess <- rnorm(10000, 10, 5)
rightly <- power_at(guess, 85) *
  pnorm(guess / (23 * sqrt(2 / 85))) # found, in favour
c(power_at_10 = power_at(10, 85), assurance = mean(rightly))
```

    power_at_10   assurance 
      0.8046191   0.6817452 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

One plan turns the question round.

{{% lectures/deeper %}}
Showing that two things are alike, and power after the fact
<!--slot-->

"Not significant" is not "no difference". To show that a cheaper programme, say
one without a supervisor, is **equivalent**, decide beforehand how large a
difference \(\Delta\) would still not matter. Then test two null hypotheses: the
difference is \(-\Delta\) or less, and it is \(+\Delta\) or more. Reject both,
each one-sided at 5%, to claim equivalence. This is **TOST**, two one-sided
tests. It is the same as asking that the 90% confidence interval lie wholly
between \(-\Delta\) and <span class="lc-nowrap">\(+\Delta\).</span>

For **non-inferiority** only one side matters: the new way is not worse by
\(\Delta\) or more. Usually one asks that the lower limit of a 95% interval lie
above <span class="lc-nowrap">\(-\Delta\).</span>

With a true difference of zero and equal groups, the size for 80% power of an
equivalence study is about

$$n = \frac{2 \sigma^2 (1.645 + 1.282)^2}{\Delta^2}$$

The second number is for power 90% on each side, since both tests must succeed.
With \(\Delta = 5\) beats it is 363 patients a group, which we try:

The last number is the false alarm: at a true difference of exactly the margin,
"equivalent" is claimed about 5 times in 100.

**Power after the fact** adds nothing. Computed from the difference that a study
happened to see, it is the p-value written another way, as
[How Sure, How Many?](/lectures/biostatistics/power/) shows. After a study,
report the estimate and its interval. What one may still ask is what the design
could have done for a difference chosen from outside the data, which is what
<a href="#fig-curves" class="quarto-xref">Figure 2</a> and <a href="#fig-small" class="quarto-xref">Figure 5</a> show.

{{% lectures/code %}}

``` r
n_eq <- ceiling(2 * 23^2 * (qnorm(0.95) + qnorm(0.9))^2 / 5^2)
tost <- function(true) {
  a <- rnorm(n_eq, true, 23)
  b <- rnorm(n_eq, 0, 23)
  max(t.test(a, b, mu = -5, alternative = "greater")$p.value,
      t.test(a, b, mu = 5, alternative = "less")$p.value)
}
set.seed(14)
c(n = n_eq, alike = power_of(function() tost(0), 4000),
  at_margin = power_of(function() tost(5), 4000))
```

            n     alike at_margin 
     363.0000    0.8045    0.0510 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## A sheet for the doctor

The same guidance lists what a report should say about its sample size. For our
invented trial:

> The primary outcome is the highest heart rate on an exercise test. We aim to
> detect a difference of 10 beats a minute, chosen by judgement, with a standard
> deviation of 23 taken from 303 earlier patients. Whole health
> centres are allocated by lot, 2 to the programme for 1 without, and compared by
> one average per centre (two-sided t-test, 5%). We assume an intracluster
> correlation of 0.05, 19 patients a centre and a fifth lost at random. In
> simulation, 24 centres (456 patients) reach
> 80% power. With a correlation of 0.02 or 0.10, about 18 or 33
> centres are needed.

The code goes with it, so that anybody can rehearse the rehearsal. Its power
holds only as far as its guesses do.

The doctor reads it again. 24 centres. The clinic knows nowhere
near that many walking groups.

"Then we go bigger," says the doctor, and does not sound sure.

"Bigger is one way," says the statistician. "Is there a cleverer one?" That is
the subject of [Two Questions, One Trial](/lectures/statistics/design/).

[^1]: Cook, J. A., Julious, S. A., Sones, W., and others (2018). DELTA2
    guidance on choosing the target difference and undertaking and reporting the
    sample size calculation for a randomised controlled trial. *BMJ*, 363, k3750.
    <https://doi.org/10.1136/bmj.k3750>

[^2]: Arnold, B. F., Hogan, D. R., Colford, J. M., & Hubbard, A. E. (2011).
    Simulation methods to estimate design power: an overview for applied
    research. *BMC Medical Research Methodology*, 11, 94.
    <https://doi.org/10.1186/1471-2288-11-94>

[^3]: Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using
    simulation studies to evaluate statistical methods. *Statistics in
    Medicine*, 38(11), 2074-2102. It asks for this error to be reported.
    <https://doi.org/10.1002/sim.8086>

[^4]: Gelman, A., & Carlin, J. (2014). Beyond power calculations: assessing
    Type S (sign) and Type M (magnitude) errors. *Perspectives on Psychological
    Science*, 9(6), 641-651. <https://doi.org/10.1177/1745691614551642>

[^5]: Brookes, S. T., Whitely, E., Egger, M., Davey Smith, G., Mulheran,
    P. A., & Peters, T. J. (2004). Subgroup analyses in randomized trials: risks
    of subgroup-specific analyses; power and sample size for the interaction
    test. *Journal of Clinical Epidemiology*, 57(3), 229-236.
    <https://doi.org/10.1016/j.jclinepi.2003.08.009>

[^6]: O'Hagan, A., Stevens, J. W., & Campbell, M. J. (2005). Assurance in
    clinical trial design. *Pharmaceutical Statistics*, 4(3), 187-201.
    <https://doi.org/10.1002/pst.175>
