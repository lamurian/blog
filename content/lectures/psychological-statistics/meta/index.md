---
title: One Study Is an Anecdote
description: >-
  The director has 167 trials of one sleep therapy and one afternoon. We pool
  real published results, ask how far they differ and why, and look for the
  small and missing studies that can make a literature look better than it is.
date: 2023-10-07T00:00:00.000Z
weight: 150
tags:
  - psychology
  - meta-analysis
  - r
math: true
aliases:
  - /lectures/stats-in-psych/meta/
  - /lectures/stats-in-psych/meta/slide/
params:
  kind: lecture
---


We have [a model](/lectures/psychological-statistics/sem/) that fits our students.
"Good," says the director. "What did everyone else find?"

The psychologist has an answer, and it is heavy: a pile of trials of
**cognitive behavioural therapy for insomnia**, CBT-I for short, a programme
that works on sleep habits and on thoughts about sleep. Poor sleep matters in a
heart clinic: insomnia is common with chronic heart failure, for one.[^1]

"How many trials?" asks the director, who has one afternoon.

A **meta-analysis** combines many studies into one analysis. Its raw material
is one number from each trial: the gap between the two group
averages, counted in **standard deviations**, the typical amount by which people
in a group differ from their average. This number is called **Hedges' g**, and
[How Big Is a Point?](/lectures/psychological-statistics/effect/) builds it. A g of 1
means a gap as large as that typical difference.

## A pile of real trials

This time nothing is simulated. These are results of real, published,
randomised trials, in which chance decided who got which treatment. The Metapsy
project collected them from a review that is updated over time.[^2] You can
[download the file](/lectures/data/insomnia.csv).

Each row sets one therapy group against one control group, a comparison group,
at the end of treatment. A **positive g favours the therapy**: that group ended with less
severe insomnia.

Some trials have several rows, such as two ways of giving CBT-I.
We keep CBT-I only, and from each trial the row with the most
patients: a rule that uses size, never the result. That leaves 167
trials, published from 1993 to 2025. They are mostly
**not trials of heart patients**.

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

The quickest summary is a show of hands. A trial votes "yes" when its whole
**95% interval**, the gaps that fit its data reasonably well, lies above zero.
This is **vote counting**.

"127 for, 40 against," says the doctor.

Not against: 31 of those 40 still
have a g above zero. The smallest trial, of 10 people, found a g of
1.44 and votes no. The largest, of
1,875, found 0.71 and votes yes.

{{% lectures/table id="tbl-vote" %}}

<div class="table-scroll">

| Patients in the trial | Voting yes | Average g |
|:----------------------|-----------:|----------:|
| Up to 40              |        64% |      0.92 |
| 41 to 60              |        75% |      0.95 |
| 61 to 110             |        73% |      0.86 |
| Over 110              |        92% |      0.88 |

</div>

<!--slot-->
Table 1: Small trials vote yes less often (real trials of known size).
{{% /lectures/table %}}

In <a href="#tbl-vote" class="quarto-xref">Table 1</a> the average g hardly changes with size, yet the share voting yes
climbs. A vote count mixes how large an effect is with
[how large the study is](/lectures/biostatistics/power/).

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

## A precise trial should count for more

Better to average the g's. The plain average is 0.91, and it lets
those two trials count the same. Yet the small one's **standard error**, how far
its g could easily be off by luck, is 15 times as
large.

The repair is a **weighted average**: a more precise trial gets a larger share.
How much larger? Picture many archers.

In the first story, all aim at **one** target, and their arrows differ only
because hands shake. A steady hand, a large trial, shows best where the target
is. This is the **common effect** model.

In the second story, each archer aims at a target of their own, and the targets
are scattered around a centre. Trials differ in patients, therapy, control group
and questionnaire, so this story is more believable. It is the **random
effects** model. We want the centre of the targets and also their scatter,
called **tau**.

{{% lectures/walkthrough id="1" %}}
How much more does the largest trial count than the smallest?
<!--slot-->

1.  Square each standard error, the small trial first.

    0.737 × 0.737 =
    0.543

    0.0487 × 0.0487 =
    0.00237

2.  With one target for all, a trial's weight is 1 divided by that square.

    1 / 0.543 = 1.84

    1 / 0.00237 = 422

3.  With a target each, first add the square of tau. All 167 trials
    together put it at 0.207.

    0.543 + 0.207 =
    0.750

    0.00237 + 0.207 =
    0.209

4.  Divide 1 by each sum.

    1 / 0.750 = 1.33

    1 / 0.209 = 4.78

{{% lectures/result %}}

With one shared target, the largest trial counts 229
times as much as the smallest. With a target each, only
3.6 times.

{{% /lectures/result %}}
{{% lectures/formula %}}

The weight of a trial with standard error <span class="lc-nowrap">\(se\),</span> when the targets have a
scatter \(\tau\) (tau):

$$\text{weight} = \frac{1}{se^2 + \tau^2}$$

The common effect model leaves \(\tau^2\) out. Either way, the average is the
sum of weight times <span class="lc-nowrap">\(g\),</span> divided by the sum of the weights.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

However many patients a trial has, it shows only one target, so no large trial
can take over (<a href="#fig-weights" class="quarto-xref">Figure 1</a>).

<figure id="fig-weights">
<img src="figures/fig-weights-1.svg" alt="Dots and crosses against the number of patients on a logarithmic scale. The common effect weights, crosses, climb steeply from near zero to above 9 percent for the largest trial. The random effects weights, dots, rise from about 0.2 percent and level off near 0.8 percent." loading="lazy">
<figcaption>Figure 1: With a target each (random effects), no trial takes over. Real trials; dashed line: an equal share.</figcaption>
</figure>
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
  geom_point(size = 2) +
  scale_x_log10(breaks = c(10, 30, 100, 300, 1000)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(4, 16)) +
  labs(x = "Patients in the trial", y = "Share of the weight (%)",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## The centre and the scatter

{{% lectures/keynumber %}}
0.87
<!--slot-->

is the centre of the targets: the average gap over 167 trials, in standard
deviations. Plausible values run from 0.79 to 0.96 (a
95% confidence interval).

{{% /lectures/keynumber %}}

The trials scatter far more than shaking hands alone would produce, so they do
not share one target. Their scatter, tau, is 0.45 in units of
g: true effects typically lie about this far from the centre, roughly half the
average effect.

Papers also report **I²**, said "I squared": here 85%. It is the
share of the spread among the g's that comes from real differences between
trials, not chance. Do not read it as "the effect varies a lot". A share is not
an amount.[^3] For the amount, read tau.

{{% lectures/deeper %}}
The model behind the average
<!--slot-->

A positive g favours the therapy for every questionnaire, also where a high
score means better sleep: the source turned those round, and we checked the sign
of g against the two group averages in the source file.

This is a [mixed model](/lectures/psychological-statistics/mixed/) of studies: each study
has its own true effect, a random intercept, and its chance error is known from its standard error. The fit uses
REML to estimate tau, and the Knapp-Hartung adjustment makes the interval allow
for the fact that tau is only estimated. A comparison by simulation recommends
both.[^4] The average is tested against zero with a t statistic of
20.6 on 166 degrees of freedom (p \< 0.001).

The test for heterogeneity asks whether all trials could share one target. If
so, its statistic \(Q\) would be near its degrees of freedom, 166. It
is 731. If all shared one target, a value this large would turn up
in fewer than 1 study in 1,000 (p \< 0.001).

To see that I² is a share, give every trial four times as many patients. Chance
error would shrink, tau would stay, and I² would rise to about
96% without any trial
differing more.

The common effect model lets the largest trial hold
9.3% of all the weight, against at most
0.8% for any trial under random effects. It answers
0.82 (0.79 to 0.85), with a
narrow interval that rests on a story this test has just rejected. Random
effects weights are nearly equal, so their average, 0.87, lies
close to the plain mean, 0.91.

A moderator, met further down, enters this model as a regression on the trials:
a meta-regression.

{{% /lectures/deeper %}}

## Where would one more trial land?

A clinic that starts CBT-I is like one more archer. The **prediction interval**
says where the true effect of one more trial, in a setting like these, would
plausibly lie.

It runs from −0.03 to 1.78: from
about no effect to a very large one. For a clinic, this is the most useful
number here.[^5] It leans on the
assumption that the true effects form something like a bell curve.

A **forest plot**, as in [Predicting Yes or No](/lectures/biostatistics/glm/),
draws each trial as a square with its 95% interval as a line.
<a href="#fig-forest" class="quarto-xref">Figure 2</a> shows 20 trials drawn at random, since nobody can read 167
lines.

<figure id="fig-forest">
<img src="figures/fig-forest-1.svg" alt="A forest plot. Twenty trials, shown as squares with lines, mostly lie between 0 and 2, several with intervals that cross zero, and two, Farsani 2021 and Desai 2024, lie near 3. The average, a diamond at 0.87, has a very short interval. The prediction interval below it is a long line from about zero to 1.8." loading="lazy">
<figcaption>Figure 2: 20 real trials drawn at random, then the average of all 167 (diamond) and its prediction interval. Right of the dashed line favours CBT-I.</figcaption>
</figure>
{{% lectures/takeaway %}}

The average says what CBT-I does across trials. The prediction interval says
what it may do in one more place.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
predict(fit)
```

       pred     se  ci.lb  ci.ub   pi.lb  pi.ub 
     0.8740 0.0425 0.7901 0.9579 -0.0275 1.7755 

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
  data.frame(study = "One more trial", g = p$pred,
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
  labs(x = "Hedges' g", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## The odd ones

Before trusting a summary, look at its strangest members. Two trials,
Desai 2024 and Farsani 2021, have a g near 3. That is startling: if scores are
bell shaped, the average treated patient then does better than
99.9% of the control group. Therapies rarely do that.

Ordinary accidents come to mind first, such as a number copied into the wrong
place. **We have not checked these
papers**, and nothing here says that any author erred. An odd value is a reason
to open the paper.

{{% lectures/deeper %}}
One trial at a time, and every row at once
<!--slot-->

The file holds behavioural therapy, cognitive or third wave therapy and
relaxation too. Among the CBT-I trials we use, g runs from −0.40 to
3.10.

The usual accidents are a standard error copied as a
standard deviation (with 25 patients a group, that alone makes g
5 times too large), a wrong unit, a turned sign, and a row that
measures something else. Desai 2024, for one, reports minutes awake at night,
not a severity questionnaire.

In the whole file the strangest values are Garcia 2018, with a g of
4.81, and Luyan 2024, down to −1.58.
Neither is a CBT-I trial, so neither is in our average.

The mixed model already doubts an extreme value. Its best guess for the true
effect of Farsani 2021 is
1.87, not
2.71: the
[shrinkage](/lectures/psychological-statistics/mixed/) we met with patients.

Refitting the model 167 times, each time without one trial, moves the
average by no more than 0.02. Without the
large values tau falls from 0.45 to 0.36.

And why not use all 187 CBT-I rows? The simple model would treat a
trial with four rows as four trials. A three-level model is told which rows
belong together, with a random effect for the study and one for each row inside
it.

One small trial shows what our rule drops. Edinger 2005 set CBT-I against two
controls: its g was 1.07 against a waiting list and
−0.39 against education. We kept the second.

The answer barely moves, to 0.89, partly because only
18 trials have more than one row. The variance within
a study comes out near zero. Rows that share one control group also share its
chance errors, which this short model ignores; `vcalc()` in `metafor` can
describe that.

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
{{% /lectures/deeper %}}

Does the answer hang on such values? Drop the 7 trials with a
g of 2 or more, a line that we drew after looking. The average falls from
0.87 to 0.81, and the lower end of the prediction
interval moves from −0.03 to
0.10. So the average is sturdy. The doubt whether CBT-I does
anything in a new setting rests partly on a few very high values that stretch tau. Report both.

{{% lectures/code %}}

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

{{% lectures/then %}}
One trial at a time, and every row at once
{{% /lectures/then %}}
{{% /lectures/code %}}

## Why do they differ?

A feature of a study that may explain the scatter is called a **moderator**. The
obvious one here is what the control group got (education was mostly about
sleep).

{{% lectures/table id="tbl-control" %}}

<div class="table-scroll">

| Control group got    | Trials | Average g |
|:---------------------|-------:|----------:|
| Waiting list         |     73 |      1.04 |
| Nothing              |     15 |      0.93 |
| Placebo or attention |     32 |      0.76 |
| Education            |     47 |      0.67 |

</div>

<!--slot-->
Table 2: CBT-I looks best beside a waiting list (real trials).
{{% /lectures/table %}}

That makes sense: people told to wait have little reason to report sleeping
better. If the kind of control made no difference at all, differences as large as in
<a href="#tbl-control" class="quarto-xref">Table 2</a> would turn up about 2 times in 1,000
(p = 0.0016). Yet it accounts for only about
10% of the scatter, measured as tau squared.

But the trials were not randomised to their controls, so **this comparison
between studies is observational**, however well each study was done. Kinds of control differ in other ways too.
Reviewers rate each trial's **risk of bias**, how far its methods could have
tilted the result. Of the
73 waiting list trials,
1 was rated at low risk,
against 11 of the
47 with education.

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

## The trials nobody saw

Trials that find nothing may never be published, and a small trial needs a large
effect to find anything. If such trials are missing, the small ones we see report
larger effects than the large ones do. A **funnel plot** looks for this: each trial is a dot, its g
across and its standard error downwards. Without bias, small trials spread wide
at the bottom, evenly to both sides.

The catch: the usual standard error of g contains g itself, so the plot can tilt
by its own arithmetic. <a href="#fig-funnel" class="quarto-xref">Figure 3</a> shows it with that error and with one from the
group sizes alone.

<figure id="fig-funnel">
<img src="figures/fig-funnel-1.svg" alt="Two funnel plots side by side, with standard error growing downwards. In both, many dots fall outside the dashed funnel. In the left panel, with the reported standard error, the solid line tilts, so that less precise trials have larger g. In the right panel, with a standard error from group sizes, the line is nearly upright." loading="lazy">
<figcaption>Figure 3: The same real trials twice. The trend line (solid) tilts on the left and hardly on the right.</figcaption>
</figure>

**Egger's test** asks whether g rises with the error. With the reported one, if
small and large trials truly reported the same, a tilt this large would turn up
in about 4 of 1,000 piles like ours
(p = 0.004). Many papers would stop there. But the usual tests raise false alarms
too often with g, because of that link. With the error from group sizes the tilt
is smaller, and one that large would turn up in about
53 of 100 (p = 0.53).[^6]

So the evidence is weak, as <a href="#tbl-vote" class="quarto-xref">Table 1</a> hinted, though these tests can miss a real
bias too. Nor would a tilt prove
publication bias: weak methods, more intensive therapy in small
trials, selective reporting and chance can all cause one.[^7]

{{% lectures/deeper %}}
The arithmetic of the funnel, and filling it in
<!--slot-->

The usual standard error of g, with \(n_1\) and \(n_2\) patients in the two
groups:

$$se^2 = \frac{1}{n_1} + \frac{1}{n_2} + \frac{g^2}{2(n_1 + n_2)}$$

Rebuilt from the group sizes and g, the errors agree with the reported ones,
with ratios from 1.00 to
1.03, so this file builds them that way. The error
from group sizes leaves out the last term.

Egger's test comes in more than one form. The random effects version gives
p = 0.004, the classic weighted regression
p = 0.12, and the group sizes p = 0.53.

In the funnel drawn with the reported errors, 35% of
trials fall outside the dashed lines, where chance alone would put 5%. That is
tau again.

Several methods try to **correct** for missing trials, and each invents the
missing part in its own way.

Trim and fill mirrors the lonely side of the funnel, and here found
0 trials to add. PET and PEESE follow the regression to a perfect
trial, with a standard error of zero, using the standard error
(0.58) or its square (0.72); both inherit the fault
above. The selection model (0.79) supposes that results without a
clear positive p-value had a lower chance to appear. It puts that chance at
0.59 of the others (p = 0.06 for a test of any
such selection). The regression on group sizes gives 0.80.

Small trials once promised much for a cheap drug, until a large one found no
gain: [The Magnesium Affair](/lectures/bayesian-statistics/evidence/).

{{% lectures/code %}}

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
{{% /lectures/deeper %}}

Methods that try to correct for missing trials answer from 0.58 to
0.87. Report the range as a **sensitivity analysis**, a check of
how much the answer rests on assumptions. None of them can see the trials that
are not there.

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
rulers <- c("reported error", "from group sizes")
points_of <- function(se, ruler) {
  data.frame(g = sizes$g, se = se, ruler = ruler)
}
line_of <- function(m, se, ruler) {
  data.frame(g = coef(m)[[1]] + coef(m)[[2]] * range(se),
             se = range(se), ruler = ruler)
}
both <- rbind(points_of(sizes$se, rulers[1]),
              points_of(sizes$se_n, rulers[2]))
both$ruler <- factor(both$ruler, levels = rulers)
slopes <- rbind(line_of(reported, sizes$se, rulers[1]),
                line_of(sized, sizes$se_n, rulers[2]))
slopes$ruler <- factor(slopes$ruler, levels = rulers)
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

{{% lectures/then %}}
The arithmetic of the funnel, and filling it in
{{% /lectures/then %}}
{{% /lectures/code %}}

## What it means for our clinic

"0.87 of what?" asks the director.

{{% lectures/walkthrough id="2" %}}
What is the gap in points on a sleep questionnaire?
<!--slot-->

1.  Most trials used the Insomnia Severity Index, 0 to 28. We assume a standard
    deviation of 5 points, typical in the source file.

2.  Multiply the average gap by it.

    0.87 × 5 = 4.4 points

3.  Do the same for both ends of the prediction interval.

    −0.03 × 5 =
    −0.1

    1.78 × 5 = 8.9

{{% lectures/result %}}

On average, the CBT-I groups ended about 4.4 points better
than their controls. In one more setting, the true gap could plausibly be
anything from about zero to 9 points.

{{% /lectures/result %}}
{{% lectures/formula %}}

With bell shaped scores, the typical person after CBT-I reported milder insomnia
than about 81% of the control group.
\(\Phi(g)\) is the share of the control group that the
average treated person beats, and \(\Phi(g/\sqrt{2})\) the chance that a treated
person picked at random does better than a control picked at random: about
73 times in 100.

{{% /lectures/formula %}}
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
{{% /lectures/walkthrough %}}

Three cautions before anyone orders leaflets.

- **These are other people.** Only a handful of the trials chose people with
  heart disease. One studied heart failure: in its 175 patients, insomnia improved more with CBT-I than with a programme on
  managing heart failure, with a g of
  0.57. That is one trial, not a
  meta-analysis of heart patients.
- **Pooling does not remove bias.** Only 20 of the
  167 trials were rated at low risk. They give 0.80,
  close to the whole, which is some comfort. But people nearly always rated
  their own sleep, and those on a waiting list knew they were waiting. A bias that the trials
  share does not average out. It ends up in a very precise wrong number.
- **The pile was built by somebody.** A review should say what it searched,
  what it left out and whether it registered its plan, as the PRISMA 2020 reporting checklist asks.[^8] It is a
  list for reporting, not a seal of quality. The review behind our file has a public
  registration.

{{% lectures/deeper %}}
The sentence for the paper
<!--slot-->

> In 167 randomised trials (one comparison each), insomnia, nearly always
> self-reported, at the end of treatment was less severe after CBT for
> insomnia than in control groups (random effects, REML with Knapp-Hartung adjustment: Hedges'
> g = 0.87, 95% CI 0.79 to 0.96; 95%
> prediction interval −0.03 to
> 1.78; tau = 0.45, I² =
> 84.6%). Effects were larger against waiting lists. Evidence of
> small-study effects depended on the method; corrected estimates ranged from
> 0.58 to 0.87.

{{% /lectures/deeper %}}

A last misreading: "**the diamond in the forest plot is the effect for our
patients**". It is the average over the trials' settings. Ours is one more, and each patient in it
varies further.

## And ours?

In these trials the average is well above zero, but how far differs widely.
The choice of control matters, and there is a weak hint that small trials report
more. Our own result comes from one trial, a simulated one at that. Every result
has to face the next question: [Would It Happen Again?](/lectures/psychological-statistics/replication/)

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

[^3]: Borenstein, M., Higgins, J. P. T., Hedges, L. V., & Rothstein,
    H. R. (2017). Basics of meta-analysis: I² is not an absolute measure of
    heterogeneity. *Research Synthesis Methods*, 8(1), 5--18.
    <https://doi.org/10.1002/jrsm.1230>

[^4]: Langan, D., and others (2019). A comparison of heterogeneity variance
    estimators in simulated random-effects meta-analyses. *Research Synthesis
    Methods*, 10(1), 83--98. <https://doi.org/10.1002/jrsm.1316>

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
