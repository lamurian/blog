---
title: Two Curves, One Question
description: >-
  Two survival curves lie apart and then cross, and the doctor wants to know
  whether they differ. The log-rank test counts deaths against the number to be
  expected, and can report nothing where much has happened.
date: 2021-09-18T00:00:00.000Z
weight: 30
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/logrank/
  - /lectures/survival/logrank/slide/
params:
  kind: lecture
---


The statistician has taken a trial of two treatments for lung cancer, thrown away
who got which, and dealt the two labels out again by lot,
2,000 times. After such a deal the groups cannot truly differ. Yet
somebody who looks at every tenth day of the first year and keeps the widest gap
would call them different 35 times in 100.

"That is what you were about to do," says the statistician.

The doctor, who had just put the trial's two survival curves on the desk, takes
a finger off the widest gap. The doctor hopes one day to draw two such curves at
your heart clinic, one for patients on a new drug, not yet started, and one for
patients without it ([how that began](/lectures/survival-analysis/time-zero/)).
The curves come from 137 men in a lung cancer trial of the US Veterans'
Administration, 128 of whom died. Chance gave each of them
either a standard treatment or a new one on test.

<figure id="fig-veteran">
<img src="figures/fig-veteran-1.svg" alt="Two falling survival curves over 540 days. For about the first five months the curve of the standard treatment lies above that of the test treatment, by up to 18 points near day 100. Later the test curve lies slightly above. Few patients remain after one year." loading="lazy">
<figcaption>Figure 1: 137 patients with lung cancer. The curves lie apart for months, then change places. The numbers below count those still watched.</figcaption>
</figure>

Each line in <a href="#fig-veteran" class="quarto-xref">Figure 1</a> is a
[Kaplan-Meier curve](/lectures/survival-analysis/curves/) of the share still
alive.

At day 90, 55 in 100 on the standard treatment are alive and
38 on the test one. At day 180 it is 21
against 23, and after a year 7 against
11, the other way round.

With one day named beforehand, say day 90, luck passes for a real difference
about 4 times in 100, near the 5 that the usual
rule allows. Choosing the day after looking raises that to
35. We need one question about the whole of
both curves, settled before we look, and we learn it on a pair that does not
cross.

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
lung <- veteran # trt 1 is the standard treatment, 2 the test
lung_km <- survfit(Surv(time, status) ~ trt, data = lung)
lung_km
```

    Call: survfit(formula = Surv(time, status) ~ trt, data = lung)

           n events median 0.95LCL 0.95UCL
    trt=1 69     64  103.0      59     132
    trt=2 68     64   52.5      44      95

``` r
# the gap between the curves, in standard errors, every ten days
moments <- seq(10, 360, 10)
gaps <- function(arm) {
  fit <- survfit(Surv(time, status) ~ arm, data = lung)
  s <- summary(fit, times = moments, extend = TRUE)
  alive <- matrix(s$surv, length(moments))
  se <- matrix(s$std.err, length(moments))
  (alive[, 1] - alive[, 2]) / sqrt(se[, 1]^2 + se[, 2]^2)
}
set.seed(30) # the labels are dealt out again by lot
widest <- replicate(2000, {
  z <- gaps(sample(lung$trt))
  c(day_90 = abs(z[9]) > 1.96, best_day = any(abs(z) > 1.96))
})
rowMeans(widest)
```

      day_90 best_day 
      0.0410   0.3485 

``` r
# a survival curve as points to draw, starting at 100 percent
steps <- function(fit, names, unit = 1) {
  d <- data.frame(time = fit$time / unit, alive = 100 * fit$surv,
    group = rep(names, fit$strata))
  rbind(data.frame(time = 0, alive = 100, group = names), d)
}
# how many are still watched at chosen moments
watched <- function(fit, names, at, unit = 1) {
  s <- summary(fit, times = at * unit, extend = TRUE)
  data.frame(time = s$time / unit, n = s$n.risk,
    group = rep(names, each = length(at)))
}
```

``` r
arms <- c("Standard", "Test")
ticks <- c(0, 90, 180, 360, 540)
under <- watched(lung_km, arms, ticks)
under$y <- ifelse(under$group == "Test", -24, -12)
ggplot(steps(lung_km, arms), aes(time, alive, colour = group)) +
  annotate("segment", x = c(90, 180), xend = c(90, 180), y = 0,
           yend = 100, colour = "grey60", linetype = "dotted") +
  geom_step(aes(linetype = group), linewidth = 0.9) +
  geom_text(data = under, aes(time, y, label = n),
            show.legend = FALSE) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("22", "solid")) +
  scale_x_continuous(breaks = ticks) +
  scale_y_continuous(breaks = seq(0, 100, 25)) +
  coord_cartesian(xlim = c(-20, 560), ylim = c(-28, 100)) +
  labs(x = "Days since treatment was drawn",
       y = "Still alive (%)", colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

``` r
peek <- summary(lung_km, times = c(90, 180, 360))
alive <- matrix(peek$surv, 3, dimnames = list(
  day = c(90, 180, 360), arm = c("standard", "test")))
round(100 * alive)
```

         arm
    day   standard test
      90        55   38
      180       21   23
      360        7   11

{{% /lectures/code %}}

## Count the deaths you would expect

The statistician fetches a trial of 929 patients, run in
the 1980s after surgery for colon cancer that had reached nearby lymph nodes,
and takes two of its three groups. Chance decided who was only watched and who
got two drugs, levamisole and fluorouracil.[^1]

<figure id="fig-colon">
<img src="figures/fig-colon-1.svg" alt="Two falling survival curves over eight years. After the first year the curve with both drugs lies above the curve of those only watched. At five years they are at 63 and 53 percent." loading="lazy">
<figcaption>Figure 2: 619 patients after surgery for colon cancer. The curves part and stay apart.</figcaption>
</figure>

Now take a day on which somebody dies. Those still watched who could die just
then are the [room](/lectures/survival-analysis/time-zero/), also called the
**risk set**. Some in it got the drugs and some did not.

Suppose the drugs do nothing. Then death is as likely to fall on any person in
the room, like a name drawn from a hat. The chance that it is
a treated patient equals the share of treated patients in the room. With half the
room treated and one death, we **expect** half a death among the treated.

{{% lectures/walkthrough id="1" %}}
How many deaths should the treated have had?
<!--slot-->

1.  Day 23, the first death. In the room are 619 people,
    304 of them treated. The one who dies is treated.

    expected 304 / 619 = 0.49

2.  Day 259. Two die among 594, with 293 treated.
    Neither is treated.

    expected 2 × 293 / 594 = 0.99

3.  Day 887. Three die among 458, with 235 treated.
    Two are treated.

    expected 3 × 235 / 458 = 1.54

{{% lectures/result %}}

Over these three days 3 treated patients died and
3.02 were expected to. Three days show no difference.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$E_1 = \sum_i d_i \, \frac{n_{1i}}{n_i}$$

On day <span class="lc-nowrap">\(i\),</span> \(d_i\) die among the \(n_i\) in the room, of whom \(n_{1i}\) are
treated.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
few <- colon_rooms[match(c(23, 259, 887), colon_rooms$day), ]
few[, c("day", "n", "n1", "d", "d1", "e1")]
```

        day   n  n1 d d1        e1
    1    23 619 304 1  1 0.4911147
    26  259 594 293 2  0 0.9865320
    151 887 458 235 3  2 1.5393013

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

There are 276 days with a death. We do this on every one and
add. Among the treated, 123
people died where 149.9 were expected. Among those watched,
168 died where 141.1 were expected. Every
death falls in one group or the other, so a shortfall in one is an excess of the
same size in the other.

People who drop out of view are handled fairly, since they sit in the room until
the last day they were seen. This takes for granted that, from then on, they fare
like those of their group who stayed.

{{% lectures/code %}}

``` r
# one row per patient: death (etype 2), two of the three groups
trial <- subset(colon, etype == 2 & rx != "Lev")
trial$drugs <- trial$rx == "Lev+5FU"
colon_km <- survfit(Surv(time, status) ~ drugs, data = trial)
five <- summary(colon_km, times = 5 * 365.25)
table(trial$rx, died = trial$status, exclude = "Lev")
```

             died
                0   1
      Obs     147 168
      Lev+5FU 181 123

``` r
round(100 * five$surv)
```

    [1] 53 63

``` r
arms <- c("Watched only", "Two drugs")
ticks <- c(0, 2, 4, 6, 8)
under <- watched(colon_km, arms, ticks, 365.25)
under$y <- ifelse(under$group == "Two drugs", -24, -12)
ggplot(steps(colon_km, arms, 365.25),
       aes(time, alive,
           colour = factor(group, arms))) +
  geom_step(aes(linetype = factor(group, arms)),
            linewidth = 0.9) +
  geom_text(data = under, aes(time, y, label = n),
            show.legend = FALSE) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("22", "solid")) +
  scale_x_continuous(breaks = ticks) +
  scale_y_continuous(breaks = seq(0, 100, 25)) +
  coord_cartesian(xlim = c(-0.3, 8.3), ylim = c(-28, 100)) +
  labs(x = "Years since treatment was drawn",
       y = "Still alive (%)", colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

``` r
# for each day with a death: who was in the room, who died
rooms <- function(time, died, g) {
  t <- sort(unique(time[died]))
  there <- function(x) {
    length(x) - findInterval(t, sort(x), left.open = TRUE)
  }
  deaths <- function(x) tabulate(match(x, t), length(t))
  r <- data.frame(day = t, n = there(time), n1 = there(time[g]),
    d = deaths(time[died]), d1 = deaths(time[died & g]))
  r$e1 <- r$d * r$n1 / r$n # expected in group g
  r$v <- r$e1 * (1 - r$n1 / r$n) * (r$n - r$d) / pmax(r$n - 1, 1)
  r
}
colon_rooms <- rooms(trial$time, trial$status == 1, trial$drugs)
head(colon_rooms)
```

      day   n  n1 d d1        e1         v
    1  23 619 304 1  1 0.4911147 0.2499211
    2  34 618 303 1  1 0.4902913 0.2499057
    3  45 617 302 1  1 0.4894652 0.2498890
    4  52 616 301 1  1 0.4886364 0.2498709
    5  79 615 300 1  1 0.4878049 0.2498513
    6 113 614 299 1  0 0.4869707 0.2498302

{{% lectures/then %}}
How many deaths should the treated have had?
{{% /lectures/then %}}

``` r
O <- c(watched = sum(colon_rooms$d - colon_rooms$d1),
       drugs = sum(colon_rooms$d1))
E <- c(watched = sum(colon_rooms$d - colon_rooms$e1),
       drugs = sum(colon_rooms$e1))
rbind(observed = O, expected = E)
```

              watched    drugs
    observed 168.0000 123.0000
    expected 141.1168 149.8832

``` r
nrow(colon_rooms)
```

    [1] 276

{{% /lectures/code %}}

## Twenty-seven fewer, and what luck can do

The treated had about 27 deaths fewer than
expected. A useless drug would not give exactly none, since names come out of a
hat unevenly. Each day's draw has a known spread, and adding the spreads of all
days tells us how unevenly.

{{% lectures/walkthrough id="2" %}}
Is that more than luck would do?
<!--slot-->

1.  Take the difference between observed and expected among the treated.

    123 − 149.9 = −26.9

2.  Add the spread of every day, and take the square root. This is the usual size
    of a difference made by luck alone.

    √72.5 = 8.5

3.  Count how many usual sizes our difference is.

    26.9 / 8.5 = 3.16

4.  By custom the result is squared.

    3.16² = 10.0

{{% lectures/result %}}

The difference is more than three times what luck usually makes.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\chi^2 = \frac{(O_1 - E_1)^2}{V}$$

\(O_1\) and \(E_1\) are the observed and expected deaths, \(V\) the summed
spread (variance).

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
gap <- O[["drugs"]] - E[["drugs"]]
V <- sum(colon_rooms$v)
c(gap = gap, V = V, usual = sqrt(V), z = gap / sqrt(V),
  chisq = gap^2 / V)
```

           gap          V      usual          z      chisq 
    -26.883216  72.519722   8.515851  -3.156844   9.965666 

``` r
logrank <- survdiff(Surv(time, status) ~ drugs, data = trial)
logrank
```

    Call:
    survdiff(formula = Surv(time, status) ~ drugs, data = trial)

                  N Observed Expected (O-E)^2/E (O-E)^2/V
    drugs=FALSE 315      168      141      5.12      9.97
    drugs=TRUE  304      123      150      4.82      9.97

     Chisq= 10  on 1 degrees of freedom, p= 0.002 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is the **log-rank test**. It starts from the null hypothesis that both groups
face the same danger at every moment. If that were so, a difference at least this
large, in either direction, would turn up in about
2 trials in 1,000 (p = 0.002). We
reject it. Chance decided who got the drugs, so the drugs are the likely reason.

"Then our own records will do as well," says the doctor. "I write down who gets
the new drug, and we run this test."

"Here chance chose," says the statistician. "In your comparison, who does?"

"I do. I would start with the patients who can bear it."

"Then the groups differ before anybody takes anything, and the test cannot tell
that difference from the drug's."

{{% lectures/deeper %}}
The test written out, and what it assumes
<!--slot-->

On day <span class="lc-nowrap">\(i\),</span> with the totals of the room fixed, the number of deaths among the
treated follows the hypergeometric distribution if both groups face the same
danger. That gives the expected number above and the variance

$$v_i = d_i \, \frac{n_{1i}}{n_i} \, \frac{n_{0i}}{n_i} \,
  \frac{n_i - d_i}{n_i - 1}$$

with <span class="lc-nowrap">\(n_{0i} = n_i - n_{1i}\).</span> The days are not independent, but the sum of
\(d_{1i} - e_{1i}\) still behaves, in large samples, like a normal variable with
variance <span class="lc-nowrap">\(V = \sum v_i\).</span> So \((O_1 - E_1)^2 / V\) has a chi-squared
distribution with 1 degree of freedom. `survdiff` prints it in the column
`(O-E)^2/V`, and gets 9.97 as we do. The other column,
\((O - E)^2 / E\) for each group, gives a rougher version when summed.

**What it assumes.** Censoring says nothing about the danger that follows, within
each group. The data cannot prove that. We can at least check that both groups
were watched about equally long, with a Kaplan-Meier curve in which leaving the
watch is the event.

Median follow-up was 6.3 and 6.5 years. The
test does **not** need the ratio of the dangers to stay the same to be valid. It
has most power when the ratio stays put, and little when it moves from one side
of 1 to the other.

**For a paper.** "Overall survival was compared by the log-rank test
(chi-squared 10.0, 1 degree of freedom,
p = 0.002)", followed by the size of the difference and its
interval.

{{% lectures/code %}}

``` r
watch_km <- survfit(Surv(time, 1 - status) ~ drugs, data = trial)
watch_km
```

    Call: survfit(formula = Surv(time, 1 - status) ~ drugs, data = trial)

                  n events median 0.95LCL 0.95UCL
    drugs=FALSE 315    147   2299    2232    2396
    drugs=TRUE  304    181   2360    2309    2460

``` r
watch <- summary(watch_km)$table[, "median"] / 365.25
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## How large the difference is

"So how much good do the drugs do?" The test cannot say.[^2] Its result mixes
the size of a difference with the number of deaths behind it, so many deaths can
make a trifle convincing and few can leave a large effect unproven.

{{% lectures/keynumber %}}
11 in 100
<!--slot-->

more were alive after five years with the two drugs than without (plausible values 3 to
19, a 95% confidence interval).

{{% /lectures/keynumber %}}

For a size over the whole follow-up we use the **hazard ratio**. The hazard is
the danger of dying at this moment, for those still alive. With the drugs it was
0.69 times what it was without (0.55 to
0.87). It comes from the [Cox model](/lectures/survival-analysis/cox/). The
trial's own final report put the fall in the death rate at a third, close to
ours.

These figures speak for the patients of that trial and promise nothing to a
patient today.

{{% lectures/deeper %}}
From observed and expected to a ratio
<!--slot-->

Two shortcuts use only what we have summed. One divides observed by expected in
each group and then compares, <span class="lc-nowrap">\((O_1 / E_1) / (O_0 / E_0)\).</span> Peto's one-step
estimate is <span class="lc-nowrap">\(\exp\{(O_1 - E_1)/V\}\).</span>

Here they give 0.69 and
0.69, against 0.69 from the Cox model.
The shortcuts drift when the ratio is far from 1.

The same formula shows why a test is not a size. \(V\) grows with the number of
deaths, each adding about a quarter when the room is half and half. A trial with a
quarter of the deaths and the same ratio would have p near 0.11.

{{% lectures/code %}}

``` r
ratios <- c(
  counts = (O[["drugs"]] / E[["drugs"]]) /
    (O[["watched"]] / E[["watched"]]),
  one_step = exp(gap / V), cox = hr[1])
round(ratios, 3)
```

      counts one_step      cox 
       0.689    0.690    0.689 

``` r
# the same ratio with a quarter of the deaths
quarter <- pchisq(log(hr[1])^2 * V / 4, 1, lower.tail = FALSE)
quarter
```

              
    0.1124233 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cox <- coxph(Surv(time, status) ~ drugs, data = trial)
hr <- c(exp(coef(cox))[[1]], exp(confint(cox))[1, ])
round(hr, 2)
```

            2.5 % 97.5 % 
      0.69   0.55   0.87 

``` r
more <- diff(five$surv)
se <- sqrt(sum(five$std.err^2))
round(100 * c(more, more - 1.96 * se, more + 1.96 * se), 1)
```

    [1] 10.8  3.1 18.6

{{% lectures/then %}}
From observed and expected to a ratio
{{% /lectures/then %}}
{{% /lectures/code %}}

## The test that sees nothing

In the lung trial 64 people on the test treatment died, and
63.5 were expected to. If the treatments made no difference, a gap at least this large
would turn up in about 93 trials in 100
(p = 0.93). The hazard ratio is 1.02
(0.71 to 1.45).

"So they are the same," says the doctor. <a href="#fig-running" class="quarto-xref">Figure 3</a> keeps the score day by day,
as deaths so far in the group with the newer treatment, minus those expected.

<figure id="fig-running">
<img src="figures/fig-running-1.svg" alt="Two panels. For colon cancer the running score falls steadily to about -27 and stays there. For lung cancer it climbs to about 8 around day 112, then comes back to near zero." loading="lazy">
<figcaption>Figure 3: Observed minus expected deaths, added up over time. Below zero means fewer deaths than expected on the newer treatment.</figcaption>
</figure>

The colon score ends far below zero and stays there. The lung score climbs to
8 deaths too many by day 112, and then
walks all the way back.

{{% lectures/walkthrough id="3" %}}
Where did the difference go?
<!--slot-->

1.  In the first 120 days, on the test treatment.

    48 died, 40.8 expected

    difference +7.2

2.  After day 120:

    16 died, 22.7 expected

    difference −6.7

3.  The test adds the two, signs and all.

    +7.2 and
    −6.7 make
    0.5

{{% lectures/result %}}

Too many deaths early and too few later cancel out almost completely.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# cut at day 120, chosen after seeing the picture
late <- lung_rooms$day > 120
halves <- rowsum(lung_rooms[, c("d1", "e1")], late)
halves
```

          d1       e1
    FALSE 48 40.76527
    TRUE  16 22.73453

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A test that adds excess to shortfall is weak when the dangers cross.[^3] So
p = 0.93 does not show that the treatments are alike. One
hazard ratio near 1 is just as poor a summary, since it averages a time of more
danger with a time of less.

Those alive after day 120 are survivors, too. The
two groups have lost different people, and are no longer the pair that chance
made.[^4]

"Or is it just the last few patients?" asks the doctor. On the far right of <a href="#fig-veteran" class="quarto-xref">Figure 1</a> very few
are left, and one death moves a curve a long way. This test does not look at
the height of a gap. It counts that death once, like any other, and only
10 of the 128 deaths
come after day 360.

{{% lectures/code %}}

``` r
lung_rooms <- rooms(lung$time, lung$status == 1, lung$trt == 2)
lung_O <- sum(lung_rooms$d1)
lung_E <- sum(lung_rooms$e1)
c(observed = lung_O, expected = lung_E)
```

    observed expected 
     64.0000  63.4998 

``` r
lung_test <- survdiff(Surv(time, status) ~ trt, data = lung)
lung_test
```

    Call:
    survdiff(formula = Surv(time, status) ~ trt, data = lung)

           N Observed Expected (O-E)^2/E (O-E)^2/V
    trt=1 69       64     64.5   0.00388   0.00823
    trt=2 68       64     63.5   0.00394   0.00823

     Chisq= 0  on 1 degrees of freedom, p= 0.9 

``` r
lung_cox <- coxph(Surv(time, status) ~ trt, data = lung)
lung_hr <- c(exp(coef(lung_cox))[[1]],
             exp(confint(lung_cox))[1, ])
round(lung_hr, 2)
```

            2.5 % 97.5 % 
      1.02   0.71   1.45 

``` r
score_path <- function(r, unit, label) {
  data.frame(time = c(0, r$day / unit),
    score = c(0, cumsum(r$d1 - r$e1)), trial = label)
}
panels <- c("Colon cancer (years)", "Lung cancer (days)")
path <- rbind(score_path(colon_rooms, 365.25, panels[1]),
              score_path(lung_rooms, 1, panels[2]))
top <- which.max(cumsum(lung_rooms$d1 - lung_rooms$e1))
peak <- c(day = lung_rooms$day[top],
  above = cumsum(lung_rooms$d1 - lung_rooms$e1)[top])
peak
```

           day      above 
    112.000000   8.360222 

``` r
ggplot(path, aes(time, score)) +
  geom_hline(yintercept = 0, colour = "grey50",
             linetype = "dashed") +
  geom_step(colour = "#0f7981", linewidth = 0.9) +
  facet_wrap(~trial, ncol = 1, scales = "free_x") +
  labs(x = "Time since treatment was drawn",
       y = "Deaths above expected")
```

{{% lectures/then %}}
Where did the difference go?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Give some days more say

If early and late cancel, we can give each day a weight before adding, as a
school mark may count the final exam double. An **early-weighted** test weighs a day by the share still alive,
so the first months speak loudest. A **late-weighted** test weighs it by the
share already dead.

{{% lectures/table %}}
<div class="table-scroll">

| Weighting       | Colon p | Lung p | Lung leans to |
|:----------------|--------:|-------:|:--------------|
| All days alike  |   0.002 |   0.93 | neither       |
| Early days more |   0.004 |   0.35 | standard      |
| Late days more  |   0.001 |   0.37 | test          |

</div>
<!--slot-->
Three ways of adding up the same days.
{{% /lectures/table %}}

In the colon trial all three agree, as they tend to when one curve stays on top.
In the lung trial they pull opposite ways. The early test leans to the standard
treatment and the late test to the new one, and luck alone would often do as much
as either. The early gap may be real. These 137 men cannot
settle it.

{{% lectures/deeper %}}
The weights in formulas, and a test of the widest score
<!--slot-->

A weighted test uses weights \(w_i\) in

$$Z = \frac{\sum_i w_i (d_{1i} - e_{1i})}{\sqrt{\sum_i w_i^2 v_i}}$$

With \(S_i\) the pooled Kaplan-Meier share alive just before day <span class="lc-nowrap">\(i\),</span> a
common choice is <span class="lc-nowrap">\(w_i = S_i^{\rho} (1 - S_i)^{\gamma}\).</span> With \(\gamma = 0\)
this is the **G-rho** family of Harrington and Fleming.[^5] The second
power moves weight to late days. The log-rank test is <span class="lc-nowrap">\(\rho = \gamma = 0\),</span> early weighting is \(\rho = 1\) and
late weighting <span class="lc-nowrap">\(\gamma = 1\).</span> `survdiff` offers only <span class="lc-nowrap">\(\rho\),</span> and for the
early-weighted lung test it gets the same value as we do.

Gehan's version of the Wilcoxon test weighs by the number in the room, so it
also leans early, but censoring changes its weights.

Another idea keeps all weights equal and looks at the largest distance the
running score ever reaches, not at where it ends.[^6] If there is no
difference, the score wanders like a random walk, and the largest distance of
such a walk has a known distribution.

It gives p = 0.003 for the colon trial and
0.26 for the lungs: the early excess of deaths is not large
for such a walk either. Other methods compare the areas between the curves
themselves, as Pepe and Fleming proposed, or try the data in two stages.[^7]

{{% lectures/code %}}

``` r
peto <- survdiff(Surv(time, status) ~ trt, data = lung, rho = 1)
c(ours = z[["lung", "early"]]^2, survdiff = peto$chisq)
```

         ours  survdiff 
    0.8712095 0.8712095 

``` r
reach <- function(r) {
  max(abs(cumsum(r$d1 - r$e1))) / sqrt(sum(r$v))
}
p_reach <- function(x) {
  k <- 0:50
  1 - 4 / pi * sum((-1)^k / (2 * k + 1) *
    exp(-pi^2 * (2 * k + 1)^2 / (8 * x^2)))
}
p_sup <- c(colon = p_reach(reach(colon_rooms)),
           lung = p_reach(reach(lung_rooms)))
signif(p_sup, 2)
```

     colon   lung 
    0.0032 0.2600 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Whoever runs all three and reports the smallest p has given luck three tries, so
the weighting is named before seeing the data, from what the treatment is
expected to do.

To see how much the choice matters we need to know the truth, so **we
simulate** invented patients, 100 in each group. In one invented world the new
treatment truly helps at first and harms later, so the curves cross.

In 2,000 simulated trials of that world, the ordinary log-rank test
cried "difference" in only 7 out of
100. With no difference at
all it did so in 4. The late-weighted
test found it in 66.

{{% lectures/deeper %}}
Which weighting finds what: a simulation
<!--slot-->

All patients here are simulated. The old arm has a constant danger of one death
per person-year. The new arm's danger is a multiple of it, one value before 0.7
years and another after. Watching stops between one and four years. Each cell says in how many of 100 trials the test had
p below 0.05.

{{% lectures/table %}}
<div class="table-scroll">

| Simulated truth   | All alike | Early | Late |
|:------------------|----------:|------:|-----:|
| No difference     |         4 |     5 |    6 |
| Helps all along   |        90 |    86 |   80 |
| Helps early       |        75 |    92 |   17 |
| Helps late        |        56 |    20 |   86 |
| Helps, then harms |         7 |    26 |   66 |

</div>
<!--slot-->
Simulated trials in which each test rang, of 100.
{{% /lectures/table %}}

The first row checks the method: with no difference, about 5 in 100 is what a
test should ring. When the ratio is the same all along, the ordinary log-rank
test is the best of the three. When the effect comes early or late, the test
weighted that way wins. Running all three and taking any that rings finds much,
but rings in 11 of 100 trials with no
difference. An honest combination has to raise the bar to make up for that.

{{% /lectures/deeper %}}

When curves cross, show them, and give the share alive at times named in advance.
[When the Ratio Changes](/lectures/survival-analysis/non-proportional/) adds an answer in
months of life.

{{% lectures/code %}}

``` r
before <- function(r) { # share alive just before each day
  head(c(1, cumprod(1 - r$d / r$n)), -1)
}
score <- function(r, w = 1) { # weighted difference, in spreads
  sum(w * (r$d1 - r$e1)) / sqrt(sum(w^2 * r$v))
}
three <- function(r) {
  c(every = score(r), early = score(r, before(r)),
    late = score(r, 1 - before(r)))
}
z <- rbind(colon = three(colon_rooms), lung = three(lung_rooms))
p <- 2 * pnorm(-abs(z))
round(z, 2)
```

          every early  late
    colon -3.16 -2.91 -3.28
    lung   0.09  0.93 -0.90

``` r
signif(p, 2)
```

           every  early  late
    colon 0.0016 0.0036 0.001
    lung  0.9300 0.3500 0.370

{{% lectures/then %}}
The weights in formulas, and a test of the widest score
{{% /lectures/then %}}

``` r
# SIMULATED patients. h: danger in the new arm, as a multiple of
# the old arm's, before and after 0.7 years
worlds <- list("No difference" = c(1, 1),
  "Helps all along" = c(0.6, 0.6), "Helps early" = c(0.4, 1),
  "Helps late" = c(1, 0.4), "Helps, then harms" = c(0.5, 2))
one_trial <- function(h) {
  new <- rep(c(TRUE, FALSE), each = 100)
  time <- rexp(200) # old arm: danger 1 a year
  u <- time[new]
  time[new] <- ifelse(u < 0.7 * h[1], u / h[1],
                      0.7 + (u - 0.7 * h[1]) / h[2])
  end <- runif(200, 1, 4) # watching stops after 1 to 4 years
  r <- rooms(pmin(time, end), time <= end, new)
  rings <- abs(three(r)) > 1.96
  c(rings, best = any(rings))
}
set.seed(30)
found <- t(sapply(worlds, function(h) {
  rowMeans(replicate(2000, one_trial(h)))
}))
round(100 * found)
```

                      every early late best
    No difference         4     5    6   11
    Helps all along      90    86   80   93
    Helps early          75    92   17   93
    Helps late           56    20   86   87
    Helps, then harms     7    26   66   83

{{% /lectures/code %}}

## Compare like with like

Chance balances groups on average, and a single trial can still be lopsided.
Lung cancers come in types that differ greatly here, and half the patients with
the small-cell type had died within two months. The standard group happened to get more of them.

So we can insist that each comparison is made in a room of one kind, small-cell
with small-cell, and so for each type. We add observed,
expected and spread over the rooms of all types. This is the **stratified**
log-rank test.

In the lungs, 64 deaths on the test treatment now meet
59.8 expected
(p = 0.40). Within types the
new treatment looks a little worse, still within what luck does. In the colon
trial we compare within those with more than four cancerous nodes and within the
rest. The result hardly moves, from 10.0 to
10.1, so chance had balanced that well.

{{% lectures/code %}}

``` r
table(lung$celltype, arm = lung$trt)
```

               arm
                 1  2
      squamous  15 20
      smallcell 30 18
      adeno      9 18
      large     15 12

``` r
survfit(Surv(time, status) ~ celltype, data = lung)
```

    Call: survfit(formula = Surv(time, status) ~ celltype, data = lung)

                        n events median 0.95LCL 0.95UCL
    celltype=squamous  35     31    118      82     314
    celltype=smallcell 48     45     51      25      63
    celltype=adeno     27     26     51      35      92
    celltype=large     27     26    156     105     231

``` r
stratified <- function(time, died, g, kind) {
  r <- do.call(rbind, lapply(split(seq_along(time), kind),
    function(i) rooms(time[i], died[i], g[i])))
  c(observed = sum(r$d1), expected = sum(r$e1),
    chisq = score(r)^2)
}
lung_s <- stratified(lung$time, lung$status == 1, lung$trt == 2,
                     lung$celltype)
colon_s <- stratified(trial$time, trial$status == 1,
                      trial$drugs, trial$node4)
rbind(lung = lung_s, colon = colon_s)
```

          observed  expected      chisq
    lung        64  59.79245  0.7017433
    colon      123 150.03833 10.1080306

``` r
survdiff(Surv(time, status) ~ trt + strata(celltype), data = lung)
```

    Call:
    survdiff(formula = Surv(time, status) ~ trt + strata(celltype), 
        data = lung)

           N Observed Expected (O-E)^2/E (O-E)^2/V
    trt=1 69       64     68.2     0.260     0.702
    trt=2 68       64     59.8     0.296     0.702

     Chisq= 0.7  on 1 degrees of freedom, p= 0.4 

``` r
survdiff(Surv(time, status) ~ drugs + strata(node4), data = trial)
```

    Call:
    survdiff(formula = Surv(time, status) ~ drugs + strata(node4), 
        data = trial)

                  N Observed Expected (O-E)^2/E (O-E)^2/V
    drugs=FALSE 315      168      141      5.19      10.1
    drugs=TRUE  304      123      150      4.87      10.1

     Chisq= 10.1  on 1 degrees of freedom, p= 0.001 

{{% /lectures/code %}}

## Three treatments at once

The colon trial had a third group, which got levamisole alone. The counting works
for three groups as for two.

If all three were alike, differences at least this large would turn up in about
3 trials in 1,000
(p = 0.003). It says that they are not all alike, and leaves
open which one stands out.

Pair by pair, levamisole alone against watching gives p = 0.81, with
a hazard ratio of 0.97 (0.78 to
1.21). Both drugs differ from watching
(p = 0.002) and from levamisole alone (p = 0.004). Three
looks are three chances for luck, which [Looking Too
Often](/lectures/statistics/multiplicity/) deals with.

{{% lectures/code %}}

``` r
arms3 <- subset(colon, etype == 2)
all_three <- survdiff(Surv(time, status) ~ rx, data = arms3)
all_three
```

    Call:
    survdiff(formula = Surv(time, status) ~ rx, data = arms3)

                 N Observed Expected (O-E)^2/E (O-E)^2/V
    rx=Obs     315      168      148      2.58      3.85
    rx=Lev     310      161      146      1.52      2.25
    rx=Lev+5FU 304      123      157      7.55     11.62

     Chisq= 11.7  on 2 degrees of freedom, p= 0.003 

``` r
pairs <- list(c("Obs", "Lev"), c("Obs", "Lev+5FU"),
              c("Lev", "Lev+5FU"))
pair_p <- sapply(pairs, function(k) {
  survdiff(Surv(time, status) ~ rx,
           data = subset(arms3, rx %in% k))$pvalue
})
signif(pair_p, 2)
```

    [1] 0.8100 0.0016 0.0042

``` r
lev <- coxph(Surv(time, status) ~ rx,
             data = subset(arms3, rx != "Lev+5FU"))
lev_hr <- c(exp(coef(lev))[[1]], exp(confint(lev))[1, ])
round(lev_hr, 2)
```

            2.5 % 97.5 % 
      0.97   0.78   1.21 

{{% /lectures/code %}}

## Two verdicts

{{% lectures/takeaway %}}

In the colon trial the treated had 27 deaths fewer than expected,
22 of them in the first four years, so
the ragged ends have little to do with it. Because chance made the groups, the
drugs are the likely reason. In the lung trial a hazard ratio of
1.02 (0.71 to 1.45) hides an early
gap that later turns round. These men cannot prove that gap, and the two
treatments cannot be called the same.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
four <- colon_rooms$day <= 4 * 365.25
c(by_four_years = sum((colon_rooms$d1 - colon_rooms$e1)[four]),
  in_all = gap)
```

    by_four_years        in_all 
        -21.74150     -26.88322 

{{% /lectures/code %}}

[^1]: Moertel, C. G., et al. (1995). Fluorouracil plus levamisole as
    effective adjuvant therapy after resection of stage III colon carcinoma: a
    final report. *Annals of Internal Medicine*, 122(5), 321-326.
    <https://doi.org/10.7326/0003-4819-122-5-199503010-00001>

[^2]: Bland, J. M., & Altman, D. G. (2004). The logrank test. *BMJ*,
    328(7447), 1073. <https://doi.org/10.1136/bmj.328.7447.1073>

[^3]: Pepe, M. S., & Fleming, T. R. (1989). Weighted Kaplan-Meier statistics:
    a class of distance tests for censored survival data. *Biometrics*, 45(2),
    497. <https://doi.org/10.2307/2531492>

[^4]: Hernán, M. A. (2010). The hazards of hazard ratios. *Epidemiology*,
    21(1), 13-15. <https://doi.org/10.1097/EDE.0b013e3181c1ea43>

[^5]: Harrington, D. P., & Fleming, T. R. (1982). A class of rank test
    procedures for censored survival data. *Biometrika*, 69(3), 553-566.
    <https://doi.org/10.1093/biomet/69.3.553>

[^6]: Fleming, T. R., Harrington, D. P., & O'Sullivan, M. (1987). Supremum
    versions of the log-rank and generalized Wilcoxon statistics. *Journal of
    the American Statistical Association*, 82(397), 312-320.
    <https://doi.org/10.1080/01621459.1987.10478435>

[^7]: Li, H., Han, D., Hou, Y., Chen, H., & Chen, Z. (2015). Statistical
    inference methods for two crossing survival curves: a comparison of methods.
    *PLoS ONE*, 10(1), e0116774. <https://doi.org/10.1371/journal.pone.0116774>
