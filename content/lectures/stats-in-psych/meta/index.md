---
title: One Study Is an Anecdote
description: >-
  The director has 167 trials of one sleep therapy and one afternoon. We pool
  real published results, ask how far they differ and why, and look for the
  small and missing studies that can make a literature look better than it is.
date: 2026-12-26T00:00:00.000Z
weight: 150
tags:
  - psychology
  - meta-analysis
  - r
math: true
params:
  kind: lecture
---


We have [a model](/lectures/stats-in-psych/sem/) that fits our own data.
"Good," says the director. "What did everyone else find?"

The psychologist has an answer, and it is heavy: a pile of trials of
**cognitive behavioural therapy for insomnia**, CBT-I for short, a programme
that works on sleep habits and on thoughts about sleep. Poor sleep matters in a
heart clinic. Insomnia is common among adults with chronic heart failure, for
one.[^1]

"How many trials?" asks the director, who has one afternoon.

A **meta-analysis** combines the results of many studies into one analysis. To
follow it, you need one idea: **Hedges' g**, the gap between two group averages
counted in standard deviations. [How Big Is a
Point?](/lectures/stats-in-psych/effect/) builds it.

## A pile of real trials

This time nothing is simulated. The file `insomnia.csv` holds results of real,
published, randomised trials, collected by the Metapsy project from a review
that is updated over time.[^2] You can [download
it](/lectures/data/insomnia.csv).

One row compares one therapy group with one control group, at the end of
treatment, on the severity of insomnia.

`g` is Hedges' g and `se` its standard error: how far this g could easily be off
by chance. `therapy` is CBT-I (`cbt`), behavioural therapy (`bt`), cognitive or
third wave therapy (`ct`) or relaxation (`re`). `control` says what the other
group got: a waiting list (`wl`), nothing (`nt`), a placebo or attention
(`plb`), or education, mostly about sleep (`pe`). `rob` is the reviewers' rating
of the **risk of bias**.

**A positive g favours the therapy**: that group ended with less severe
insomnia. This holds also for questionnaires where a higher score means better
sleep, which the source has turned round. We compared the sign of g with the two
group averages in the source file to be sure.

These are mostly **not heart patients**. The trials recruited all sorts of
adults with insomnia, and only a handful chose people with heart disease.

{{% lectures/code %}}

``` r
library(metafor)
insomnia <- read.csv("../../data/insomnia.csv") # real trials
c(rows = nrow(insomnia),
  studies = length(unique(insomnia$study)))
```

       rows studies 
        278     234 

``` r
table(insomnia$therapy)
```

     bt cbt  ct  re 
     59 187  20  12 

``` r
insomnia[insomnia$study == "Redeker, 2022",
         c("study", "therapy", "control", "rob", "g", "se")]
```

                study therapy control rob    g     se
    213 Redeker, 2022     cbt      pe low 0.57 0.1544

{{% /lectures/code %}}

## One row for each trial

Some trials have several rows, for instance two ways of giving CBT-I against
one control group. We keep CBT-I only, and from each trial the row with the most
patients. The rule uses size, never the result.

So 167 trials, published from 1993 to
2025. Their g runs from -0.40 to
3.10.

{{% lectures/code %}}

``` r
cbt <- subset(insomnia, therapy == "cbt")
cbt$n <- cbt$n_therapy + cbt$n_control
cbt <- cbt[order(cbt$study, -cbt$n), ] # largest row first
one <- cbt[!duplicated(cbt$study), ]
c(rows = nrow(cbt), trials = nrow(one),
  size_unknown = sum(is.na(one$n)))
```

            rows       trials size_unknown 
             187          167            6 

{{% /lectures/code %}}

## Counting winners

The quickest summary counts the trials with a clear result: those whose 95%
interval lies above zero. This is **vote counting**.

"127 for, 40 against," says the doctor.

Not against. 31 of those
40 still have a g above zero. The second table shows the
deeper fault. The average g is much the same in small and large trials. The
share of "clear" results climbs from 64% to
92%. A vote count mixes the size of an effect with
[the size of the studies](/lectures/biostatistics/power/), and it never says how
large the effect is.

{{% lectures/code %}}

``` r
one$clear <- one$g - 1.96 * one$se > 0
table(one$clear)
```

    FALSE  TRUE 
       40   127 

``` r
one$size <- cut(one$n, c(0, 40, 60, 110, Inf),
                labels = c("up to 40", "41 to 60",
                           "61 to 110", "over 110"))
aggregate(cbind(share_clear = clear, mean_g = g) ~ size,
          data = one, FUN = mean)
```

           size share_clear    mean_g
    1  up to 40   0.6363636 0.9246000
    2  41 to 60   0.7500000 0.9541500
    3 61 to 110   0.7317073 0.8587098
    4  over 110   0.9250000 0.8838025

{{% /lectures/code %}}

## A plain average

Better to average the g's.

The plain mean is 0.91. It lets a trial of
10 people count as much as a trial of
1,875, although the standard error
of the small one is 15
times as large.

{{% lectures/code %}}

``` r
mean(one$g)
```

    [1] 0.9060437

``` r
one[which(one$n %in% range(one$n, na.rm = TRUE)),
    c("study", "n", "g", "se")]
```

               study    n      g     se
    8   Arnedt, 2011   10 1.4370 0.7370
    86 Freeman, 2017 1875 0.7103 0.0487

{{% /lectures/code %}}

## A precise study speaks louder

The repair is a **weighted** average: each trial counts according to how precise
it is. Which weights are right depends on what we think the trials are
measuring.

Picture many archers. In the first story, all aim at **one** target, and their
arrows differ only because hands shake. A steady hand, a large study, tells us
more about where the target is. This is the **common effect** model, with weight
<span class="lc-nowrap">\(1 / se^2\).</span>

In the second story, each archer aims at a target of their own, and the targets
are scattered around a centre. Trials differ in their patients, their version of
CBT-I, their controls and their questionnaires, so this story is more
believable. It is the **random effects** model. Now we want the centre of the
targets and also their scatter. The scatter is called **tau**, and the weight
becomes

$$\text{weight} = \frac{1}{se^2 + \tau^2}$$

A meta-analysis of this kind is a [mixed
model](/lectures/stats-in-psych/mixed/) of studies. Each study has its own true
effect, a random intercept, and its chance error is known from `se`.

## Fitting the family

`rma()` from the package `metafor` fits it. `REML` estimates tau, and
`test = "knha"` (Knapp and Hartung) makes the interval allow for the fact that
tau is only estimated. A comparison by simulation recommends both.[^3]

Read it from the bottom.

- `estimate` is the centre of the targets: g = 0.87, with a 95%
  interval from `ci.lb` 0.79 to `ci.ub` 0.96. `tval`,
  `df` and `pval` test it against zero.
- `Test for Heterogeneity` asks whether all trials could share one target. If
  so, `Q` would be near its degrees of freedom, 166. It is far above,
  at 731, so they do not.
- `tau` is 0.45, in units of g. True effects typically lie
  about this far from the centre, roughly half the average effect.
- `I^2` is 84.6%. Of the spread we see among the g's, about this
  **share** reflects real differences between trials, and the rest is chance.

I² is a share, not an amount.[^4] Suppose every trial had four times as
many patients. Chance error would shrink, tau would stay, and I² would rise to
about 96% without any trial
differing more. For the amount, read tau.

Or better, read the **prediction interval**.

`ci` says how well we know the **average**. `pi` says where the **true effect of
one more trial**, in a setting like these, would plausibly lie: from
-0.03 to 1.78. That runs from about
no effect to a very large one. For a clinic that wants to know what may happen at
home, this is the most useful number in the output.[^5] It leans on the
assumption that the true effects form something like a bell curve.

What did the weights do?

<figure id="fig-weights">
<img src="figures/fig-weights-1.svg" alt="Dots and crosses against the number of patients on a logarithmic scale. The common effect weights, crosses, climb steeply from near zero to above 9 percent for the largest trial. The random effects weights, dots, rise from about 0.2 percent and level off near 0.8 percent." loading="lazy">
<figcaption>Figure 1: The share of the total weight that each CBT-I trial gets, against its number of patients (real published trials; trials of unknown size left out). The dashed line is the equal share of a plain mean.</figcaption>
</figure>

In <a href="#fig-weights" class="quarto-xref">Figure 1</a>, the common effect model lets the largest trial have
9.3% of the whole vote. With random effects no trial
has more than 0.8%. However many patients one trial has,
it shows only one target. So the random effects average lies close to the plain
mean here. The common effect model answers
0.82 (0.79 to 0.85), with a
narrow interval that rests on a story the `Q` test has just rejected.

{{% lectures/code %}}

``` r
fit <- rma(g, sei = se, data = one, method = "REML",
           test = "knha")
fit
```

    Random-Effects Model (k = 167; tau^2 estimator: REML)

    tau^2 (estimated amount of total heterogeneity): 0.2067 (SE = 0.0307)
    tau (square root of estimated tau^2 value):      0.4546
    I^2 (total heterogeneity / total variability):   84.56%
    H^2 (total variability / sampling variability):  6.48

    Test for Heterogeneity:
    Q(df = 166) = 731.1354, p-val < .0001

    Model Results:

    estimate      se     tval   df    pval   ci.lb   ci.ub      
      0.8740  0.0425  20.5681  166  <.0001  0.7901  0.9579  *** 

    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
predict(fit)
```

       pred     se  ci.lb  ci.ub   pi.lb  pi.ub 
     0.8740 0.0425 0.7901 0.9579 -0.0275 1.7755 

``` r
library(ggplot2)
common <- rma(g, sei = se, data = one, method = "EE")
shares <- rbind(
  data.frame(n = one$n, weight = weights(common),
             model = "common effect"),
  data.frame(n = one$n, weight = weights(fit),
             model = "random effects"))
ggplot(subset(shares, !is.na(n)),
       aes(n, weight, colour = model, shape = model)) +
  geom_hline(yintercept = 100 / nrow(one), linetype = "dashed") +
  geom_point() +
  scale_x_log10(breaks = c(10, 30, 100, 300, 1000)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(4, 16)) +
  labs(x = "Patients in the trial", y = "Weight (%)",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Twenty trials and two lines at the bottom

A **forest plot** shows each trial's result with its interval, and the summary
below. [Predicting Yes or No](/lectures/biostatistics/glm/) drew one for odds
ratios. With 167 rows nobody can read it, so we draw 20 trials at random,
with a fixed seed, and keep the summary of all of them.

<figure id="fig-forest">
<img src="figures/fig-forest-1.svg" alt="A forest plot. Twenty trials, shown as squares with lines, mostly lie between 0 and 2, several with intervals that cross zero, and two, Farsani 2021 and Desai 2024, lie near 3. The average, a diamond at 0.87, has a very short interval. The prediction interval below it is a long line from about zero to 1.8." loading="lazy">
<figcaption>Figure 2: Hedges’ g with 95% intervals for 20 of the CBT-I trials, drawn at random (real published trials), then the average of all 167 and its prediction interval. Positive values favour CBT-I.</figcaption>
</figure>

The squares scatter far more than their own intervals allow. The short interval
of the average and the long one below it answer two different questions.

{{% lectures/code %}}

``` r
set.seed(2026)
some <- one[sample(nrow(one), 20), ]
some <- some[order(some$g), ]
p <- predict(fit)
rows <- rbind(
  data.frame(study = some$study, g = some$g,
             low = some$g - 1.96 * some$se,
             high = some$g + 1.96 * some$se, what = "one trial"),
  data.frame(study = "Average of all", g = p$pred,
             low = p$ci.lb, high = p$ci.ub, what = "average"),
  data.frame(study = "Prediction interval", g = p$pred,
             low = p$pi.lb, high = p$pi.ub, what = "new trial"))
rows$study <- factor(rows$study, levels = rev(rows$study))
ggplot(rows, aes(g, study, colour = what, shape = what)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_linerange(aes(xmin = low, xmax = high)) +
  geom_point(size = 3) +
  scale_colour_manual(values = c(average = "#8a4b00",
    "new trial" = "#8a4b00", "one trial" = "#0f7981")) +
  scale_shape_manual(values = c(average = 18,
    "new trial" = 1, "one trial" = 15)) +
  labs(x = "Hedges' g (positive favours CBT-I)", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## The odd ones

Before trusting a summary, look at its strangest members. Here is the whole
file.

Garcia 2018 and Luyan 2024 are not CBT-I trials, so they are not in our average.
Desai 2024 and Farsani 2021 are.

A g of 3 is startling. If scores are bell shaped, the average treated patient
then does better than 99.9% of the control group. Therapies
rarely separate two groups so completely. A reader should suspect the usual
accidents: a standard error copied as a standard deviation (with 25 patients a
group, that alone makes g 5 times too large), a wrong unit, a turned
sign, or a row that measures something else. Desai 2024, for one, reports
minutes awake at night (`waso`), not a severity questionnaire. **We have not
checked these papers**, and nothing here says that any author erred. An odd
value is a reason to open the paper.

The mixed model already doubts such a value. Its best guess for the true effect
of Farsani 2021 is 1.87, not
2.71: the
[shrinkage](/lectures/stats-in-psych/mixed/) we met with patients.

Does the summary hang on a few trials? `leave1out()` refits the model
167 times, each time without one trial. Then we drop every g of 2 or more,
a line that we drew after looking.

No single trial moves the average by more than
0.02. Dropping the 7
largest together lowers it to 0.81. The prediction interval
changes more: its lower end moves from -0.03 to
0.10. So the average is sturdy. The claim that CBT-I may
do nothing in some new setting rests partly on a handful of very high values that
stretch tau. Report both.

{{% lectures/code %}}

``` r
range(insomnia$g)
```

    [1] -1.5820  4.8062

``` r
insomnia[insomnia$g < -1 | insomnia$g > 2.7,
         c("study", "therapy", "instrument", "g")]
```

                study therapy instrument       g
    48    Desai, 2024     cbt       waso  3.1023
    78  Farsani, 2021     cbt        isi  2.7050
    88   Garcia, 2018      ct        isi  4.8062
    153   Luyan, 2024      re        isi -1.0629
    154   Luyan, 2024      re        isi -1.5820

``` r
loo <- leave1out(fit)
round(range(loo$estimate), 2)
```

    [1] 0.86 0.88

``` r
below <- rma(g, sei = se, data = one, subset = g < 2,
             test = "knha")
short <- function(m) {
  p <- predict(m)
  values <- c(m$k, p$pred, p$pi.lb, p$pi.ub, sqrt(m$tau2))
  names(values) <- c("k", "g", "pi_low", "pi_high", "tau")
  round(values, 2)
}
rbind(all = short(fit), g_below_2 = short(below))
```

                k    g pi_low pi_high  tau
    all       167 0.87  -0.03    1.78 0.45
    g_below_2 160 0.81   0.10    1.53 0.36

{{% /lectures/code %}}

## Why do they differ?

A study-level variable that may explain the spread is a **moderator**. The
obvious one here is what the control group got. `mods` adds it, as a regression
on trials.

The `intrcpt` line is the waiting list, g = 1.04. The other
lines are **differences** from it. Against education the gain is
0.37 smaller, and against placebo
0.27 smaller. `Test of Moderators` asks whether the four
kinds differ at all (p = 0.0016). `R^2` says
that the control group accounts for about 10% of the
variance of the true effects. Most of the spread stays.

So CBT-I looks better beside a waiting list. That makes sense: people
who are told to wait have little reason to report sleeping better. But the
trials were not randomised to their controls. **This comparison between studies
is observational**, however well each study was done. Kinds of control differ in
other ways too.

Of 73 waiting list trials,
1 was rated at low risk
of bias, against 11 of the
47 with education. One small trial, Edinger
2005, did both: its g was 1.07 against a waiting list and
-0.39 against education. Our one-row rule kept the second.

{{% lectures/code %}}

``` r
one$control <- factor(one$control,
  levels = c("wl", "nt", "plb", "pe"),
  labels = c("waiting list", "nothing", "placebo", "education"))
by_control <- rma(g, sei = se, mods = ~ control, data = one,
                  test = "knha")
by_control
```

    Mixed-Effects Model (k = 167; tau^2 estimator: REML)

    tau^2 (estimated amount of residual heterogeneity):     0.1862 (SE = 0.0286)
    tau (square root of estimated tau^2 value):             0.4315
    I^2 (residual heterogeneity / unaccounted variability): 81.87%
    H^2 (unaccounted variability / sampling variability):   5.51
    R^2 (amount of heterogeneity accounted for):            9.90%

    Test for Residual Heterogeneity:
    QE(df = 163) = 680.9109, p-val < .0001

    Test of Moderators (coefficients 2:4):
    F(df1 = 3, df2 = 163) = 5.3119, p-val = 0.0016

    Model Results:

                      estimate      se     tval   df    pval    ci.lb    ci.ub      
    intrcpt             1.0383  0.0616  16.8444  163  <.0001   0.9166   1.1601  *** 
    controlnothing     -0.1090  0.1449  -0.7518  163  0.4533  -0.3952   0.1772      
    controlplacebo     -0.2744  0.1158  -2.3694  163  0.0190  -0.5030  -0.0457    * 
    controleducation   -0.3692  0.0974  -3.7924  163  0.0002  -0.5615  -0.1770  *** 

    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
table(one$control, one$rob)
```

                  
                   high low some concerns
      waiting list   27   1            45
      nothing         4   0            11
      placebo         5   8            19
      education      21  11            15

{{% /lectures/code %}}

## Small trials and missing trials

Trials that find nothing may never be published, and a small trial needs a large
effect to find anything. If such trials are missing, the small ones we see will
report larger effects than the large ones. A **funnel plot** looks for this: g
across, and precision downwards. Without bias, small studies scatter widely but
evenly to both sides.

The catch is in the standard error of g. It grows with g itself:

$$se^2 = \frac{1}{n_1} + \frac{1}{n_2} + \frac{g^2}{2(n_1 + n_2)}$$

The ratios are all close to 1, so this file builds `se` that way. A large g
brings a large `se` with it, at any size of trial. So we draw the funnel twice,
the second time with a standard error from the group sizes alone.

<figure id="fig-funnel">
<img src="figures/fig-funnel-1.svg" alt="Two funnel plots side by side, with standard error growing downwards. In both, many dots fall outside the dashed funnel. In the left panel, with the reported standard error, the solid line tilts, so that less precise trials have larger g. In the right panel, with a standard error from group sizes, the line is nearly upright." loading="lazy">
<figcaption>Figure 3: Funnel plots of the CBT-I trials of known size (real published trials). Dashed lines: the average plus and minus 1.96 standard errors. Solid line: the slope of g on the standard error.</figcaption>
</figure>

35% of trials fall outside the dashed funnel, where chance
alone would put 5%. That is tau again.

**Egger's test** asks whether g rises with the standard error. It comes in more
than one form.

The first says p = 0.004, and many papers would stop
there. But the usual tests raise false alarms too often with
standardised mean differences, because of the link we have just seen. A
standard error from the group sizes mends that.[^6] With it,
p = 0.53. The classic form sits between, at
0.12. In this pile the evidence that small trials report more is
weak, as the table under vote counting already hinted. We have not shown that
nothing is missing: these tests can miss a real bias too.

A tilted funnel would not prove publication bias either. Weak methods in small
trials, true differences (small trials may give more intensive therapy),
selective reporting and chance can all tilt it.[^7]

Several methods try to **correct** for missing trials. Each invents the missing
part in its own way.

Trim and fill found 0 trials to add. The next two follow the regression to
a perfect trial, with a standard error of zero, using the standard error or its
square. They are often called PET and PEESE, and both inherit the fault above.
The selection model supposes that results without a clear positive p-value had a
lower chance to appear; it puts that chance at 0.59 of the
others (p = 0.06 for a test of any such selection). The last
regresses on group sizes.

The answers run from 0.58 to 0.87. The lowest comes
from the standard error that is tied to g. **Report the range as a sensitivity
analysis.** No one of them is the truth, because none can
see the trials that are not there.

{{% lectures/code %}}

``` r
one$se_n <- sqrt(1 / one$n_therapy + 1 / one$n_control)
sizes <- subset(one, !is.na(se_n))
rebuilt <- with(sizes, sqrt(se_n^2 + g^2 / (2 * n)))
range(sizes$se / rebuilt)
```

    [1] 0.9994179 1.0285568

``` r
reported <- rma(g, sei = se, mods = ~ se, data = sizes,
                test = "knha")
sized <- rma(g, sei = se, mods = ~ se_n, data = sizes,
             test = "knha")
rulers <- c("reported se", "se from group sizes")
points_of <- function(se, ruler) {
  data.frame(g = sizes$g, se = se, ruler = ruler)
}
line_of <- function(m, se, ruler) {
  data.frame(g = coef(m)[[1]] + coef(m)[[2]] * range(se),
             se = range(se), ruler = ruler)
}
both <- rbind(points_of(sizes$se, rulers[1]),
              points_of(sizes$se_n, rulers[2]))
slopes <- rbind(line_of(reported, sizes$se, rulers[1]),
                line_of(sized, sizes$se_n, rulers[2]))
edge <- expand.grid(se = c(0, max(both$se)),
                    side = c(-1.96, 1.96))
edge$g <- coef(fit) + edge$side * edge$se
ggplot(both, aes(g, se)) +
  geom_point(alpha = 0.6) +
  geom_line(aes(group = side), data = edge, linetype = "dashed") +
  geom_line(data = slopes, colour = "#8a4b00", linewidth = 1) +
  facet_wrap(~ruler) +
  scale_y_reverse() +
  labs(x = "Hedges' g", y = "Standard error")
```

``` r
egger <- regtest(fit)                  # random effects version
classic <- regtest(fit, model = "lm")  # weighted regression
c(random = egger$pval, classic = classic$pval,
  group_sizes = sized$pval[2]) |> round(3)
```

         random     classic group_sizes 
          0.004       0.115       0.532 

``` r
filled <- trimfill(fit)            # mirror the lonely side
peese <- regtest(fit, predictor = "vi")
chosen <- selmodel(fit, type = "stepfun", steps = 0.025)
c(as_is = coef(fit)[[1]], trim_fill = coef(filled)[[1]],
  to_se_zero = egger$est[[1]], to_var_zero = peese$est[[1]],
  selection = chosen$b[[1]],
  group_sizes = coef(sized)[[1]]) |> round(2)
```

          as_is   trim_fill  to_se_zero to_var_zero   selection group_sizes 
           0.87        0.87        0.58        0.72        0.79        0.80 

{{% /lectures/code %}}

## Several rows from one trial

Why not use all 187 CBT-I rows? `rma()` would treat a trial with four
rows as four trials. `rma.mv()` can be told which rows belong together, with a
random effect for the study and one for each row inside it.

The answer barely moves, to 0.89, partly because only
18 trials have more than one row. The variance within
a study comes out near zero. Rows that share one control group also share its
chance errors, which this short model ignores; `vcalc()` in `metafor` can
describe that.

{{% lectures/code %}}

``` r
cbt$row <- seq_len(nrow(cbt))
several <- rma.mv(g, se^2, random = ~ 1 | study/row,
                  data = cbt, test = "t", dfs = "contain")
round(several$sigma2, 3) # between studies, within a study
```

    [1] 0.213 0.000

``` r
predict(several)
```

       pred     se  ci.lb  ci.ub   pi.lb  pi.ub 
     0.8855 0.0415 0.8035 0.9674 -0.0292 1.8001 

{{% /lectures/code %}}

## What it means for our clinic

"0.87 of what?" asks the director. We translate g as [How Big Is a
Point?](/lectures/stats-in-psych/effect/) did. Most trials used the Insomnia
Severity Index, 0 to 28. The spread within a group is typically near 5 points
in the source file; we assume 5.

In these trials, on average, the typical person after CBT-I reported milder
insomnia than about 81% of the control group,
and the gap is some 4 points on the index. For one more
setting the prediction interval allows a gap from about zero to
9 points. The last row is the chance, out of 100,
that a treated person does better than a control. All of this takes scores to be
bell shaped.

Three cautions for our clinic.

- **These are other people.** One trial in the pile, cited at the start,
  studied heart failure. In its 175 patients, insomnia improved more with CBT-I
  than with a programme on managing heart failure. Its g here is
  0.57. That is one trial, not a
  meta-analysis of heart patients.
- **Pooling does not remove bias.** 20 of the
  167 trials were rated at low risk. They give
  0.80, close to the whole, which is some comfort. But
  people rated their own sleep, and those on a waiting list knew they were
  waiting. A bias that the trials share does not average out. It ends up in a
  very precise wrong number.
- **The pile was built by somebody.** A review should say what it searched,
  what it left out, and whether its plan was registered beforehand. The PRISMA
  2020 checklist asks for all of this.[^8] It is a list for reporting, not a
  seal of quality. The review behind our file gives a public registration.

{{% lectures/code %}}

``` r
gs <- c(p$pi.lb, p$pred, p$pi.ub)
names(gs) <- c("pi_low", "average", "pi_high")
sd_isi <- 5 # assumed spread on the index, in points
rbind(points = gs * sd_isi,
      better_than = 100 * pnorm(gs),
      superiority = 100 * pnorm(gs / sqrt(2))) |> round(1)
```

                pi_low average pi_high
    points        -0.1     4.4     8.9
    better_than   48.9    80.9    96.2
    superiority   49.2    73.2    89.5

{{% /lectures/code %}}

## In the paper

> In 167 randomised trials (one comparison each), self-reported insomnia
> at the end of treatment was less severe after CBT for insomnia than in
> control groups (random effects, REML with Knapp-Hartung adjustment: Hedges'
> g = 0.87, 95% CI 0.79 to 0.96; 95%
> prediction interval -0.03 to
> 1.78; tau = 0.45, I² =
> 84.6%). Effects were larger against waiting lists. Evidence of
> small-study effects depended on the method; corrected estimates ranged from
> 0.58 to 0.87.

Two misreadings are common. "**I² of 85% means the effect varies
a lot.**" It means that most of the visible spread is not chance; how much the
effect varies is tau, or the prediction interval. "**The diamond is the effect
for our patients.**" It is the average over the trials' settings. Ours is one
more setting, and each patient in it varies further.

## Next

In these trials the average is well above zero. How far above differs widely,
the choice of control matters, and there is a hint, weaker than the first test
made it, that small trials report more. And ours? We have one result from one
clinic. The next chapter asks the question that every result has
to face: [Would It Happen Again?](/lectures/stats-in-psych/replication/)

[^1]: Redeker, N. S., and others (2022). Cognitive behavioral therapy for
    insomnia has sustained effects on insomnia, fatigue, and function among
    people with chronic heart failure and insomnia: the HeartSleep Study.
    *Sleep*, 45(1), zsab252. <https://doi.org/10.1093/sleep/zsab252>

[^2]: Metapsy project (2026). *insomnia-psyctr*, version 26.0.0: trials of
    psychological treatments for chronic insomnia in adults, from the living
    review *Psychotherapies for chronic insomnia*, data by Furukawa and others,
    searched to March 2025 &#91;Dataset&#93;. Zenodo.
    <https://doi.org/10.5281/zenodo.23977512>,
    [Open Data Commons Attribution License](https://opendatacommons.org/licenses/by/1.0/)
    (Zenodo lists CC BY 4.0). Registration: <https://osf.io/c82xu/>. Our
    [extract](/lectures/data/insomnia.csv) keeps insomnia severity at the end of
    treatment.

[^3]: Langan, D., and others (2019). A comparison of heterogeneity variance
    estimators in simulated random-effects meta-analyses. *Research Synthesis
    Methods*, 10(1), 83--98. <https://doi.org/10.1002/jrsm.1316>

[^4]: Borenstein, M., Higgins, J. P. T., Hedges, L. V., & Rothstein,
    H. R. (2017). Basics of meta-analysis: I² is not an absolute measure of
    heterogeneity. *Research Synthesis Methods*, 8(1), 5--18.
    <https://doi.org/10.1002/jrsm.1230>

[^5]: IntHout, J., Ioannidis, J. P. A., Rovers, M. M., & Goeman, J. J.
    (2016). Plea for routinely presenting prediction intervals in
    meta-analysis. *BMJ Open*, 6(7), e010247.
    <https://doi.org/10.1136/bmjopen-2015-010247>

[^6]: Pustejovsky, J. E., & Rodgers, M. A. (2019). Testing for funnel
    plot asymmetry of standardized mean differences. *Research Synthesis
    Methods*, 10(1), 57--71. <https://doi.org/10.1002/jrsm.1332>

[^7]: Sterne, J. A. C., and others (2011). Recommendations for examining
    and interpreting funnel plot asymmetry in meta-analyses of randomised
    controlled trials. *BMJ*, 343, d4002. <https://doi.org/10.1136/bmj.d4002>

[^8]: Page, M. J., and others (2021). The PRISMA 2020 statement: an updated
    guideline for reporting systematic reviews. *BMJ*, 372, n71.
    <https://doi.org/10.1136/bmj.n71>
