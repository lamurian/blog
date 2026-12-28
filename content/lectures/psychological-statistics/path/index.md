---
title: What Carries the Effect?
description: >-
  Counselled patients end a simulated trial with lower depression scores, but
  through what? We follow the effect through a step in between, ask how sure we
  can be of that route, and what a hidden cause could do to it.
date: 2023-09-23T00:00:00.000Z
weight: 130
tags:
  - psychology
  - mediation
  - lavaan
  - r
math: true
aliases:
  - /lectures/stats-in-psych/path/
  - /lectures/stats-in-psych/path/slide/
params:
  kind: lecture
---


"It works," says the doctor, who sees the patients at our heart clinic and likes
a finding to act on. In the
[practice trial](/lectures/psychological-statistics/constructs/#is-three-points-a-lot)
of counselling against friendly phone calls,[^1] the counselled patients end
with a lower depression score (PHQ-9, 0 to 27). More points mean more symptoms,
and the score screens for depression without diagnosing it.

"Through what?" asks the psychologist, who wants to hear from patients why they
improve. The question lands on your desk, since you look after the numbers
([first chapter](/lectures/psychological-statistics/constructs/)).

The psychologist has an idea. A patient who fears for the heart may stop
climbing stairs and going out, and so narrow a life may keep the mood low.
Counselling may loosen that avoidance, and the mood may then follow. A survey of
patients in heart and lung rehabilitation found fear and avoidance of exercise
common. Among its 69 heart patients, though, avoidance did not go with
depression scores.[^2]

The practice trial gives each patient a second, made-up score, from 0 to 40, for avoiding
activity for fear of the heart. Whatever we find with it is a finding about how
to analyse a trial, and says nothing about whether counselling helps real
people. We lean on **regression**, which predicts one number from several others
at once ([It Depends on Whom You Ask](/lectures/psychological-statistics/regression/)).

## First this, then that

A cause has to come before what it causes. The lot was drawn at week 0. We take
avoidance at week 6 and the depression score at week 12, so the step in between
is measured in between.

{{% lectures/table %}}
<div class="table-scroll">

| Average score     | Counselling | Phone calls |
|:------------------|------------:|------------:|
| Avoidance, week 0 |        22.2 |        21.6 |
| Avoidance, week 6 |        15.5 |        20.3 |
| PHQ-9, week 12    |         7.0 |         9.5 |

</div>
<!--slot-->
Practice trial (simulated), the 232 patients with all four scores.
{{% /lectures/table %}}

Of the 302 patients, 232 have all four scores. In them,
avoidance fell by
6.7 points with
counselling and by 1.3 with
calls, and the counselled patients end with the lower depression score.

{{% lectures/code %}}

``` r
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
keep <- therapy$week %in% c(0, 6, 12)
wide <- reshape(therapy[keep, c("patient", "arm", "week",
                                "phq", "avoid")],
  idvar = c("patient", "arm"), timevar = "week",
  direction = "wide")
wide$counselling <- as.numeric(wide$arm == "counselling")
needed <- c("phq.0", "avoid.0", "avoid.6", "phq.12")
done <- wide[complete.cases(wide[needed]), ]
c(randomised = nrow(wide), complete = nrow(done))
```

    randomised   complete 
           302        232 

``` r
means <- aggregate(cbind(avoid.0, avoid.6, phq.0, phq.12) ~ arm,
                   data = done, FUN = mean)
means
```

              arm  avoid.0  avoid.6    phq.0   phq.12
    1       calls 21.60000 20.31818 11.51818 9.454545
    2 counselling 22.20492 15.45902 11.99180 7.000000

{{% /lectures/code %}}

## A smaller gap proves little

The quick test watches the gap at week 12. Among patients who started with the
same scores, counselled patients end 2.77 points lower
than called ones, close to the 2.75 that
[Two Groups, Many Visits](/lectures/psychological-statistics/anova/) found. Now
compare only patients who also had the same avoidance at week 6, and the gap
drops to 1.30. It is tempting to say that avoidance
explains what disappeared.

The depression score at week 6 shrinks the gap too, to
1.43, and that score only shows that a patient is
already on the way. A gap shrinks whenever we hold still something that
counselling changed and that goes with the outcome. The shrinking does not say
which way the arrows point, or whether something else moves both.

A popular recipe runs a few statistical tests and then declares that the step
in between explains all of the effect ("full") or some of it ("partial"). From
these patients we drew 1,000 smaller studies of 80 each. The recipe said "full"
in
64% of them and "partial" in
31%, and it showed no route in
5%, although every study drew on
the same patients.

{{% lectures/deeper %}}
The old recipe: deciding step by step
<!--slot-->

Baron and Kenny's paper made the recipe popular.[^3] It asks in turn. Does
counselling predict the outcome? Does it predict avoidance? Does avoidance
predict the outcome, with counselling in the model? If all three p-values are
small, look at counselling again. Still "significant" means *partial* mediation,
not significant means *full* mediation. A **mediator** is the step in between.

With all 232 patients the verdict is "partial". The studies of
80 show how much it hangs on the size of a study.

"Full" mostly means that the last test had too little data to pass. A direct
effect that is not significant is not zero. And the steps never say how large
the part through avoidance is, or how sure we are of it. Preacher and Hayes
wrote in 2008 that this was by far the most used method and, citing simulations
by others, that it cannot be recommended except in large samples.[^4]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
alone <- lm(phq.12 ~ counselling + phq.0 + avoid.0, data = done)
with_avoid <- update(alone, . ~ . + avoid.6)
with_mood <- update(alone, . ~ . + phq.6)
models <- list(alone = alone, with_avoid = with_avoid,
               with_mood = with_mood)
shrunk <- sapply(models, function(m) coef(m)[["counselling"]])
round(shrunk, 2)
```

         alone with_avoid  with_mood 
         -2.77      -1.30      -1.43 

``` r
steps <- function(d) {
  p <- function(formula, term) {
    summary(lm(formula, d))$coefficients[term, "Pr(>|t|)"]
  }
  both <- phq.12 ~ counselling + avoid.6 + phq.0 + avoid.0
  first <- c(
    p(phq.12 ~ counselling + phq.0 + avoid.0, "counselling"),
    p(avoid.6 ~ counselling + phq.0 + avoid.0, "counselling"),
    p(both, "avoid.6"))
  if (any(first >= 0.05)) return("none shown")
  if (p(both, "counselling") < 0.05) "partial" else "full"
}
steps(done)
```

    [1] "partial"

``` r
set.seed(2020)
verdicts <- replicate(1000,
                      steps(done[sample(nrow(done), 80), ]))
table(verdicts) / 1000
```

    verdicts
          full none shown    partial 
         0.644      0.047      0.309 

{{% /lectures/code %}}

## Two pipes

Water can run from one tank to another through a straight pipe and through a
second pipe with a tank in the middle. Counselling opens the tap, and what
arrives at the far end is the sum of the two.

The pipe through the middle has two stretches, from counselling to avoidance and
from avoidance to depression. A regression gives a **slope** for each, which
says how much of one goes with how much of the other.

Draw the pipes as arrows and we have a **path diagram**, with a box for each
measured thing, an arrow for each claim that one thing moves another, and a
slope on each arrow.

<figure id="fig-arrows">
<img src="figures/fig-arrows-1.svg" alt="Three boxes. Counselling at week 0 on the left, avoidance at week 6 at the top, PHQ-9 at week 12 on the right. The arrow from counselling up to avoidance says 5.4 points less avoidance. The arrow from avoidance down to PHQ-9 says 0.27 PHQ-9 points for each point. The straight arrow from counselling to PHQ-9 says 1.30 points lower, directly." loading="lazy">
<figcaption>Figure 1: Practice trial (simulated), the three arrows with their slopes. Each compares patients who scored alike at week 0.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
How many points go through avoidance?
<!--slot-->

1.  First stretch: counselled patients have this many points less avoidance at
    week 6 than called patients who started alike.

    5.37

2.  Second stretch: among patients in the same group who started alike, each
    point of avoidance goes with this many PHQ-9 points at week 12.

    0.273

3.  Multiply, because each of those points of avoidance is worth that much.

    5.37 × 0.273 = 1.47

4.  Add the straight pipe, the gap left when avoidance is held the same.

    1.47 + 1.30 = 2.77

{{% lectures/result %}}

Of the 2.77 points between the groups,
1.47 go through avoidance and 1.30 do not.

{{% /lectures/result %}}
{{% lectures/formula %}}

Call the first slope <span class="lc-nowrap">\(a\),</span> the second \(b\) and the straight one <span class="lc-nowrap">\(c'\).</span>

$$\text{indirect effect} = a \times b$$

$$\text{total effect} = c' + a \times b$$

Counselling lowers the scores, so <span class="lc-nowrap">\(a\),</span> <span class="lc-nowrap">\(c'\),</span> the indirect and the total effect
are negative, while \(b\) is positive. The steps count points taken off. With straight-line
regressions on the same patients, the two routes add up to the total exactly.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

The route through the middle is the **indirect effect**. The straight pipe is
the **direct effect**, which holds everything that does not go through this
avoidance score, known or unknown. Together they give the **total effect**, the
gap we began with.

The diagram even fits the data perfectly, which is no praise. It has as many
numbers to set as there are relations to explain, so it would fit whatever the
truth is, as a plaster cast fits the arm it was made on.

{{% lectures/deeper %}}
Both regressions at once, and a model that can fail
<!--slot-->

Running the two regressions by hand works. The package `lavaan` fits them
together and does the arithmetic.[^5] In its language `~` means "is
predicted by", `a *` gives an arrow a name, and `:=` defines a new quantity from
names.

The printout is under "R code" at the foot of this box. In it,
`Number of observations` is the 232 complete
patients. Under `Regressions` stands one block for each equation: `Estimate` is
the slope, `Std.Err` its standard error, `z-value` the first divided by the
second, and `P(>|z|)` the p-value. The names in brackets are ours, and `lavaan`
shortens long words to fit. `cnsllng (a)` is the first stretch of the pipe,
`avoid.6 (b)` the second, and `cnsllng (c_pr)` the straight pipe. `Variances`
holds what the arrows leave unexplained, and the dot before a name says so.
`Defined Parameters` is what we came for.

The slope of `avoid.0` in the second block is below zero, which looks odd. Of
two patients with the same avoidance at week 6, the one who started higher has
come down further, and ends a little less depressed.

The total here is 2.77. The
[ANCOVA](/lectures/psychological-statistics/anova/) of the same patients found
2.75. The
small difference comes from holding avoidance at week 0 as well.

The 70 patients left out need not be dropped.
`missing = "fiml"` (full information maximum likelihood) uses whatever each
patient has.

The method assumes that those who left were like those who stayed, among
patients alike in everything the model holds. In this simulation that is only
roughly true, because leaving depends on travel time and on the last weekly
score, and the model holds neither.

**A model that cannot fail.** The printout reports 0 degrees of freedom: nothing
is left over to test the diagram with. A model can fail only where it forbids
something. Suppose the psychologist claims that *everything* goes through
avoidance. Then there is no straight arrow.

The missing arrow is tested on 1 degree of freedom. If there were no
straight pipe, a misfit of 8.05 or more would turn up with
probability 0.005. We reject the claim. The usual
[cut-offs](/lectures/psychological-statistics/cfa/) disagree about this model: the CFI of
0.98 and the SRMR of 0.029 would pass,
the RMSEA of 0.17 would not. And the test says nothing about
the arrows that we did draw.

{{% lectures/code %}}

``` r
library(lavaan)
model <- '
  avoid.6 ~ a * counselling + avoid.0 + phq.0
  phq.12  ~ c_prime * counselling + b * avoid.6 + phq.0 + avoid.0
  indirect := a * b
  total    := c_prime + a * b
'
fit <- sem(model, data = done)
```

``` r
summary(fit)
```

    lavaan 0.6.17 ended normally after 1 iteration

      Estimator                                         ML
      Optimization method                           NLMINB
      Number of model parameters                         9

      Number of observations                           232

    Model Test User Model:
                                                          
      Test statistic                                 0.000
      Degrees of freedom                                 0

    Parameter Estimates:

      Standard errors                             Standard
      Information                                 Expected
      Information saturated (h1) model          Structured

    Regressions:
                       Estimate  Std.Err  z-value  P(>|z|)
      avoid.6 ~                                           
        cnsllng    (a)   -5.374    0.629   -8.539    0.000
        avoid.0           0.777    0.056   13.867    0.000
        phq.0             0.096    0.088    1.091    0.275
      phq.12 ~                                            
        cnsllng (c_pr)   -1.302    0.455   -2.862    0.004
        avoid.6    (b)    0.273    0.041    6.591    0.000
        phq.0             0.555    0.055   10.012    0.000
        avoid.0          -0.148    0.048   -3.094    0.002

    Variances:
                       Estimate  Std.Err  z-value  P(>|z|)
       .avoid.6          22.825    2.119   10.770    0.000
       .phq.12            9.075    0.843   10.770    0.000

    Defined Parameters:
                       Estimate  Std.Err  z-value  P(>|z|)
        indirect         -1.466    0.281   -5.218    0.000
        total            -2.769    0.432   -6.402    0.000

``` r
everyone <- sem(model, data = wide, missing = "fiml")
lavInspect(everyone, "nobs")
```

    [1] 302

``` r
est <- parameterEstimates(everyone)
all_in <- est[est$label %in% c("a", "b", "c_prime",
                               "indirect", "total"), ]
print(format(all_in[c("label", "est", "ci.lower", "ci.upper")],
             digits = 3), row.names = FALSE)
```

        label    est ci.lower ci.upper
            a -5.406   -6.571   -4.240
      c_prime -1.302   -2.194   -0.410
            b  0.273    0.192    0.354
     indirect -1.475   -2.017   -0.933
        total -2.777   -3.618   -1.937

``` r
all_through <- '
  avoid.6 ~ a * counselling + avoid.0 + phq.0
  phq.12  ~ b * avoid.6 + phq.0 + avoid.0
'
closed <- sem(all_through, data = done)
m <- fitMeasures(closed, c("chisq", "df", "pvalue",
                           "cfi", "rmsea", "srmr"))
round(m, 3)
```

     chisq     df pvalue    cfi  rmsea   srmr 
     8.050  1.000  0.005  0.981  0.174  0.029 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
first <- lm(avoid.6 ~ counselling + avoid.0 + phq.0, data = done)
second <- lm(phq.12 ~ counselling + avoid.6 + phq.0 + avoid.0,
             data = done)
a <- coef(first)[["counselling"]]
b <- coef(second)[["avoid.6"]]
direct <- coef(second)[["counselling"]]
round(c(a = a, b = b, through = a * b, direct = direct,
        total = a * b + direct), 2)
```

          a       b through  direct   total 
      -5.37    0.27   -1.47   -1.30   -2.77 

``` r
library(ggplot2)
draw_paths <- function(a, b, direct, b_at = c(5.65, 1.3)) {
  boxes <- data.frame(x = c(0, 3, 6), y = c(0, 2, 0),
    name = c("Counselling\n(week 0)", "Avoidance\n(week 6)",
             "PHQ-9\n(week 12)"))
  arrows <- data.frame(x = c(0.3, 3.8, 1),
    y = c(0.42, 1.68, 0), xend = c(2.2, 5.7, 5.25),
    yend = c(1.68, 0.42, 0))
  ggplot(boxes, aes(x, y)) +
    geom_segment(data = arrows, aes(xend = xend, yend = yend),
      arrow = arrow(length = unit(8, "pt")), colour = "#484d54") +
    geom_label(aes(label = name), label.r = unit(0, "pt"),
               label.padding = unit(7, "pt")) +
    annotate("text", x = c(0.35, b_at[1], 3.1),
             y = c(1.3, b_at[2], -0.35), label = c(a, b, direct),
             lineheight = 1) +
    coord_cartesian(xlim = c(-0.8, 6.8), ylim = c(-0.55, 2.35)) +
    theme(axis.text = element_blank(), axis.title = element_blank(),
          panel.grid.major = element_blank())
}
draw_paths(sprintf("%.1f points\nless avoidance", -a),
           sprintf("%.2f PHQ-9\nfor each point", b),
           sprintf("%.2f points lower, directly", -direct))
```

{{% lectures/then %}}
Both regressions at once, and a model that can fail
{{% /lectures/then %}}
{{% /lectures/code %}}

## A product has a lopsided shape

Another 232 patients would not give exactly 1.47. The usual error bar
assumes that the doubt is shaped like a bell, the same to both sides. The doubt
about a product of two uncertain numbers leans to one side.

The [**bootstrap**](/lectures/statistics/bootstrap/) does without the bell. Picture our 232 patients as
tickets in a hat. Draw one, note it, put it back, and draw until you have
232 again. Some patients now appear twice, others not at all. Work
out both slopes and multiply. Do this 5,000 times, and the spread of the answers
stands for the spread between studies.

<figure id="fig-boot">
<img src="figures/fig-boot-1.svg" alt="A histogram centred near -1.45, running from about -2.5 to -0.7, with a somewhat longer tail to the left. A dashed bell curve follows it closely but not exactly. Two vertical lines stand near -2.07 and -0.98, both well left of zero." loading="lazy">
<figcaption>Figure 2: Practice trial (simulated), the route through avoidance in 5,000 redrawn samples; below zero means a lower depression score. Solid lines hold the middle 95%. The dashed curve is the bell of the usual error bar.</figcaption>
</figure>
{{% lectures/keynumber %}}
1.47
<!--slot-->

points on the PHQ-9 go through avoidance, if the arrows are right. Plausible
values run from 0.98 to 2.07 (a
95% confidence interval).

{{% /lectures/keynumber %}}

Papers also like to say what share of the effect goes through the middle. Here
it is
53%, and "about half" sounds firm. Yet the
interval runs from 34% to
81%.
Report both effects in points, and treat the percentage as decoration.

One more doubt is the 70 patients with a missing score. Bring them
back, using whatever each of them has, and the route hardly changes:
1.48 points. That is no proof that
leaving did no harm.

{{% lectures/code %}}

``` r
one_draw <- function(d) {
  m <- lm(avoid.6 ~ counselling + avoid.0 + phq.0, d)
  y <- lm(phq.12 ~ counselling + avoid.6 + phq.0 + avoid.0, d)
  no_m <- lm(phq.12 ~ counselling + avoid.0 + phq.0, d)
  c(a = coef(m)[["counselling"]], b = coef(y)[["avoid.6"]],
    direct = coef(y)[["counselling"]],
    r = cor(resid(m), resid(no_m)),
    ratio = sd(resid(no_m)) / sd(resid(m)))
}
set.seed(2020)
boot <- replicate(5000,
  one_draw(done[sample(nrow(done), replace = TRUE), ]))
draws <- as.data.frame(t(boot))
draws$indirect <- draws$a * draws$b
ci <- sapply(draws[c("indirect", "direct")], quantile,
             c(0.025, 0.975))
round(ci, 2)
```

          indirect direct
    2.5%     -2.07  -2.21
    97.5%    -0.98  -0.42

``` r
est <- parameterEstimates(fit)
ind <- est[est$label == "indirect", ]
bell <- function(x) dnorm(x, ind$est, ind$se) * nrow(draws) * 0.05
ggplot(draws, aes(indirect)) +
  geom_histogram(binwidth = 0.05) +
  stat_function(fun = bell, linetype = "dashed") +
  geom_vline(xintercept = ci[, "indirect"]) +
  labs(x = "Through avoidance (PHQ-9 points)", y = "Samples")
```

``` r
share <- draws$indirect / (draws$indirect + draws$direct)
round(c(estimate = a * b / (a * b + direct),
        quantile(share, c(0.025, 0.975))), 2)
```

    estimate     2.5%    97.5% 
        0.53     0.34     0.81 

{{% /lectures/code %}}

## A page for the director

The psychologist reads that half as good news. "If about half of the gain goes
through avoidance, a programme that works on avoidance alone should give a good
part of it for less." By the afternoon the psychologist has written a page for
the director, who pays only for what helps by enough. It proposes such a
programme, cheaper than counselling, with the 1.47 points as its
reason. The doctor likes it, and you ask for one more look before it goes.

## The lot did not choose who avoided

The lot made counselled and called patients alike at the start, apart from
chance. So the first stretch of pipe and the total effect can be traced to
counselling, if those who left did not spoil it.

Avoidance was not drawn by lot. Patients who avoid less may differ in other
ways. Call one such way **hope**. A hopeful patient climbs the stairs again, and
a hopeful patient also has a lower depression score. We did not measure it. This
is a **hidden cause**.

<figure id="fig-hidden">
<img src="figures/fig-hidden-1.svg" alt="The same three boxes and arrows. A dashed oval labelled hope sits at the top right, with one dashed arrow to the avoidance box and one dashed arrow down to the PHQ-9 box. The arrow from avoidance to PHQ-9 is marked too large, and the straight arrow from counselling to PHQ-9 is marked too small." loading="lazy">
<figcaption>Figure 3: Practice trial (simulated), a hidden cause of both the step in between and the outcome, drawn dashed, and what it does to two of our numbers.</figcaption>
</figure>

The second stretch cannot tell hope from avoidance. Avoidance gets the credit
for what hope did, and that slope comes out too large. The straight pipe suffers
too. Take a called patient and a counselled patient with the same low avoidance.
The called one got there without counselling, so probably had more hope. Compare
the groups "at the same avoidance" and they are no longer alike, and the direct
effect comes out too small. Statisticians call avoidance here a
[collider](/lectures/psychological-statistics/regression/), a thing with two
causes, so that holding it still misleads. And the diagram still fits perfectly.

{{% lectures/code %}}

``` r
angle <- seq(0, 2 * pi, length.out = 60)
draw_paths("", "comes out\ntoo large", "comes out too small",
           b_at = c(4.25, 0.65)) +
  annotate("path", x = 6 + 0.65 * cos(angle),
           y = 2 + 0.3 * sin(angle), linetype = "dashed") +
  annotate("text", x = 6, y = 2, label = "hope") +
  annotate("segment", x = c(5.3, 6), xend = c(4, 6),
           y = c(2, 1.67), yend = c(2, 0.45), linetype = "dashed") +
  annotate("segment", x = c(4.05, 6), xend = c(4, 6),
           y = c(2, 0.5), yend = c(2, 0.45),
           arrow = arrow(length = unit(8, "pt")))
```

{{% /lectures/code %}}

## How strong would hope have to be?

Each regression misses every patient by something, its **leftovers**. A hidden
cause of avoidance and depression sits in both sets of leftovers and ties them
together. Such a tie is measured by a **correlation**, from -1 to 1, where 0 is
no tie.

Our analysis took the tie to be 0. The data cannot check that, because the two
fitted regressions leave their leftovers untied by construction. We can still
ask: *if* the tie were 0.1, or 0.3, what would be left of the route through
avoidance? This is a **sensitivity analysis**.[^6]

<figure id="fig-sensitivity">
<img src="figures/fig-sensitivity-1.svg" alt="A line that rises from about -2.1 at a correlation of -0.2 to about +1.1 at 0.6, inside a grey band. It crosses zero at a correlation of about 0.40. The upper edge of the band reaches zero earlier, near 0.29. A dotted vertical line marks correlation zero, where the line is at -1.47." loading="lazy">
<figcaption>Figure 4: Practice trial (simulated), the route through avoidance for each assumed tie between the leftovers, with a 95% bootstrap band. Our analysis (dotted line) assumes no tie.</figcaption>
</figure>

The route vanishes when the tie reaches 0.40, and the grey band of
doubt touches zero already at 0.29. No threshold says whether such
a hidden cause is strong. You have to argue whether something could push
avoidance and depression together that hard, beyond what the start scores
explain.

{{% lectures/code %}}

``` r
indirect_if <- function(rho, x) {
  x$a * x$ratio *
    (x$r - rho * sqrt((1 - x$r^2) / (1 - rho^2)))
}
ours <- as.data.frame(t(one_draw(done)))
round(indirect_if(c(0, 0.1, 0.2, 0.3), ours), 2)
```

    [1] -1.47 -1.13 -0.77 -0.40

``` r
limit <- function(rho, p) quantile(indirect_if(rho, draws), p)
gone_at <- ours$r # the estimate is 0 here
unsure_at <- uniroot(limit, c(0, 0.6), p = 0.975)$root
round(c(gone_at = gone_at, unsure_at = unsure_at), 2)
```

      gone_at unsure_at 
         0.40      0.29 

``` r
rho <- seq(-0.2, 0.6, by = 0.02)
curve <- data.frame(rho, indirect = indirect_if(rho, ours),
  low = sapply(rho, limit, p = 0.025),
  high = sapply(rho, limit, p = 0.975))
ggplot(curve, aes(rho, indirect)) +
  geom_ribbon(aes(ymin = low, ymax = high), alpha = 0.2) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_vline(xintercept = gone_at, linetype = "dashed") +
  annotate("text", x = 0.015, y = 1.4, label = "our\nanalysis",
           hjust = 0, lineheight = 1) +
  annotate("text", x = gone_at - 0.015, y = 1.4,
           label = "route\ngone", hjust = 1, lineheight = 1) +
  labs(x = "Assumed tie (correlation)",
       y = "Through avoidance (points)")
```

{{% /lectures/code %}}

## Opening the program

Unlike with a real trial, we can open the program that made this one and read
what was put in. It sends 1.5 points through avoidance and 1.2
directly, with a hidden hope among its ingredients. We estimated
1.47 and 1.30. The method looks proven, and the
psychologist reaches for the page.

Yet hope should have made the first number too large. One sample of this size can
easily land half a point from what its method aims at. To see the aim itself, we
made 100,000 patients from the program's recipe and analysed them four ways. In
these patients we can see hope, and we can see avoidance without error.

{{% lectures/table %}}
<div class="table-scroll">

| Analysis                | Through avoidance | Directly |
|:------------------------|------------------:|---------:|
| As we did it            |              1.42 |     1.12 |
| Hope measured           |              0.96 |     1.60 |
| Avoidance without error |              2.00 |     0.55 |
| Both: nothing wrong     |              1.43 |     1.13 |

</div>
<!--slot-->
Points taken off the PHQ-9 in 100,000 simulated patients, analysed four ways.
{{% /lectures/table %}}

Measuring hope shrinks the route, so hope had been feeding it. Measuring
avoidance without error enlarges it, because
[error in a predictor](/lectures/psychological-statistics/reliability/) had been
flattening its slope. With both put right it is a little under 1.5, because the
PHQ-9 cannot go below zero.

{{% lectures/takeaway %}}

Our estimate of 1.47 points matched the program only because two
mistakes nearly cancel. The same method gives
0.96 with hope measured and
2.00 with avoidance free of error.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The script, the sensitivity line and what it misses
<!--slot-->

The script [`therapy.R`](/lectures/data/therapy.R) says it in its own comments.
"hope" is seen by nobody, and it lowers avoidance and the PHQ-9. Of the 2.7
points that counselling takes off by week 12, 1.5 go through avoidance and 1.2
do not.

Our 100,000 patients follow the script's recipe, in shortened form and with
nobody leaving. The analysis with nothing wrong sits a little under 1.5 because the floor of the
PHQ-9 at zero trims the effect.

For straight-line models the sensitivity analysis is a single line. It
takes two regressions, one for avoidance and one for the outcome *without*
avoidance. Call \(r\) the correlation of their leftovers, \(k\) the spread of
the second set divided by the spread of the first, and \(\rho\) (rho) the tie
that a hidden cause adds.

$$a\,k \left( r - \rho \sqrt{\frac{1 - r^2}{1 - \rho^2}} \right)$$

At \(\rho = 0\) this is <span class="lc-nowrap">\(a \times b\).</span> It is zero when <span class="lc-nowrap">\(\rho = r\).</span>

The recipe also tells us how strongly hope ties the leftovers.

It is 0.14, well short of the 0.40 that would erase the
effect. Yet correcting our estimate for it gives
0.99, further from 1.5 than where we began. The
sensitivity analysis answers one question, about hidden causes. It takes every
score as measured without error.

{{% lectures/code %}}

``` r
script <- readLines("../../data/therapy.R")
found <- grep("hope|TRUTH|go through", script, value = TRUE)
writeLines(strwrap(found, width = 66, exdent = 4))
```

    # 0 to 40. "hope" is seen by nobody. It lowers avoidance AND the
        PHQ-9, so the
    hope <- rnorm(n)
    drop <- -1 - 5 * arm - 2 * hope + rnorm(n, 0, 3.5) # change by
        week 6
    # The PHQ-9 in week w. TRUTH: of the 2.7 points that counselling
        takes off by
    # week 12, 1.5 go through avoidance (0.3 x 5) and 1.2 do not (0.1
        a week).
    0.3 * drop * pmin(w, 6) / 6 - 1.0 * hope * w / 12

``` r
e_m <- resid(lm(avoid_6 ~ arm + avoid_0 + phq_0))
full <- lm(phq_12 ~ arm + avoid_6 + avoid_0 + phq_0 + hope)
e_y <- resid(full) + coef(full)[["hope"]] * hope
true_rho <- cor(e_m, e_y)
round(c(rho = true_rho,
        ours = indirect_if(true_rho, ours)), 2)
```

      rho  ours 
     0.14 -0.99 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

In a real trial nobody can open the program. Many studies also have less to go on
than we did, with every score taken on one day.

{{% lectures/deeper %}}
All on one day: the same arrows, turned round
<!--slot-->

Most tests of mediation use data from a single moment.[^7] Suppose we had
only week 12, with no start scores and no order in time. We can draw the arrows
as before, or turn the last one round.

{{% lectures/table %}}
<div class="table-scroll">

| Arrows as drawn                              | Carried by the middle step |
|:--------------------------------------------|--------------------------:|
| Counselling, then avoidance, then depression |          1.50 PHQ-9 points |
| Counselling, then depression, then avoidance |      2.05 avoidance points |

</div>
<!--slot-->
Practice trial (simulated), week 12 only. Both models fit perfectly.
{{% /lectures/table %}}

The second model says that *depression* carries the effect on avoidance, with an
interval well away from zero. Yet the script has no such arrow. In the first
model, the straight arrow's interval includes zero, so the recipe would announce
"full". Maxwell and Cole showed that when a process unfolds over time, analyses
of one moment typically give substantially biased direct and indirect effects,
even if the step in between truly carries everything.

{{% lectures/code %}}

``` r
forward <- '
  avoid.12 ~ a * counselling
  phq.12   ~ c_prime * counselling + b * avoid.12
  indirect := a * b
'
backward <- '
  phq.12   ~ a * counselling
  avoid.12 ~ c_prime * counselling + b * phq.12
  indirect := a * b
'
routes <- function(model) {
  est <- parameterEstimates(sem(model, data = wide))
  out <- est[est$label != "",
             c("label", "est", "ci.lower", "ci.upper")]
  print(format(out, digits = 2), row.names = FALSE)
  invisible(out)
}
ahead <- routes(forward)
```

        label   est ci.lower ci.upper
            a -5.00    -6.80   -3.207
      c_prime -0.96    -1.95    0.032
            b  0.30     0.23    0.366
     indirect -1.50    -2.13   -0.864

``` r
back <- routes(backward)
```

        label   est ci.lower ci.upper
            a -2.45    -3.53     -1.4
      c_prime -2.96    -4.58     -1.3
            b  0.83     0.65      1.0
     indirect -2.05    -3.05     -1.0

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
n <- 100000
arm <- rbinom(n, 1, 0.5)
distress <- rnorm(n)
hope <- rnorm(n)
usual <- 11.5 + 3.4 * distress
avoid_true <- 22 + 3 * distress + rnorm(n, 0, 5)
change <- -1 - 5 * arm - 2 * hope + rnorm(n, 0, 3.5)
pace <- -0.18 + rnorm(n, 0, 0.12) +
  arm * (-0.10 + rnorm(n, 0, 0.09))
score <- function(x, top) pmin(pmax(round(x), 0), top)
phq_0 <- score(usual + rnorm(n, 0, 1.9), 27)
phq_12 <- score(usual + rnorm(n, 0, 1) + 12 * pace +
  0.3 * change - hope + rnorm(n, 0, 1.9), 27)
avoid_0 <- score(avoid_true + rnorm(n, 0, 2), 40)
avoid_6 <- score(avoid_true + change + rnorm(n, 0, 2), 40)
```

``` r
path_of <- function(m, m0, seen = NULL) {
  held <- cbind(m0, phq_0, seen)
  a <- coef(lm(m ~ arm + held))[["arm"]]
  y <- coef(lm(phq_12 ~ arm + m + held))
  c(through = a * y[["m"]], direct = y[["arm"]])
}
exact <- avoid_true + change # avoidance without error
aims <- rbind(
  "as we did it" = path_of(avoid_6, avoid_0),
  "hope measured" = path_of(avoid_6, avoid_0, hope),
  "exact avoidance" = path_of(exact, avoid_true),
  "both" = path_of(exact, avoid_true, hope))
round(aims, 2)
```

                    through direct
    as we did it      -1.42  -1.12
    hope measured     -0.96  -1.60
    exact avoidance   -2.00  -0.55
    both              -1.43  -1.13

{{% lectures/then %}}
The script, the sensitivity line and what it misses
{{% /lectures/then %}}
{{% lectures/then %}}
All on one day: the same arrows, turned round
{{% /lectures/then %}}
{{% /lectures/code %}}

## The page comes back

The psychologist takes the page off your desk before it reaches the director.
"So does it work through avoidance?" asks the doctor. "Probably in part," you
say, "and here is what that rests on." It rests on arrows that we drew, on a
hidden cause that we could not see and on a score with error in it.

The misreading to avoid is "avoidance is the mechanism". The data are compatible
with a route through avoidance *if* we accept the arrows, and they cannot show
that the arrows are right. Nor does a direct effect that fails to reach
significance prove "full mediation".

What the psychologist writes instead is a proposal to try the programme by lot.
Some patients would get a programme on avoidance alone and others not, and we
would see whether the depression score follows. Weekly records of avoidance and
mood would show which moves first. Likely hidden causes would be measured before
the start, and avoidance with more than one good questionnaire. Until then the
cheaper programme is an idea to test, and no finding that anyone should pay for.

{{% lectures/deeper %}}
For a paper: the sentence, and choices about the bootstrap
<!--slot-->

> Of 302 randomised patients, 232 had all four scores
> (simulated data). In a path model (lavaan 0.6-17)
> adjusted for PHQ-9 and avoidance at week 0, counselling lowered avoidance at
> week 6 by 5.4 points, and each point of avoidance went with
> 0.27 PHQ-9 points at week 12. The indirect effect was
> -1.47 PHQ-9 points (95% percentile bootstrap CI
> -2.07 to -0.98, 5,000 samples), the
> direct effect -1.30 (-2.21 to
> -0.42). Avoidance was not randomised. A causal reading
> assumes no unmeasured common cause of avoidance and depression; the estimated
> indirect effect would be zero at a residual correlation of 0.40.

The bell of the standard error gave -2.02 to
-0.92 for the indirect effect, the bootstrap
-2.07 to -0.98. The left tail is
longer, so both ends lie a little further left. Here the difference is small,
because we have many patients and two clear slopes. In a small study it can be
larger.

Preacher and Hayes recommend the bootstrap, with at least 5,000 samples for a
final report. They prefer a bias-corrected version; ours is the plain percentile
interval. We wrote the loop with two regressions, which takes less than a
minute; `lavaan` does it too, more slowly, with `se = "bootstrap"`.

The **proportion mediated** is indirect over total, a ratio of two uncertain
numbers. It goes wild when the total is near zero, and when the two routes pull
in opposite directions it can exceed 100% or drop below zero.

{{% /lectures/deeper %}}

[^1]: `therapy.csv`, simulated for this course by the script `therapy.R`;
    [download the file](/lectures/data/therapy.csv). Only the patient number,
    age, sex and disease come from Janosi, A., Steinbrunn, W., Pfisterer, M., &
    Detrano, R. (1989). *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning
    Repository. <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^2]: Farris, S. G., Abrantes, A. M., Bond, D. S., Stabile, L. M., & Wu,
    W.-C. (2019). Anxiety and fear of exercise in cardiopulmonary
    rehabilitation: patient and practitioner perspectives. *Journal of
    Cardiopulmonary Rehabilitation and Prevention*, 39(2), E9--E13.
    <https://doi.org/10.1097/hcr.0000000000000401>.

[^3]: Baron, R. M., & Kenny, D. A. (1986). The moderator-mediator variable
    distinction in social psychological research. *Journal of Personality and
    Social Psychology*, 51(6), 1173--1182.
    <https://doi.org/10.1037/0022-3514.51.6.1173>.

[^4]: Preacher, K. J., & Hayes, A. F. (2008). Asymptotic and resampling
    strategies for assessing and comparing indirect effects in multiple mediator
    models. *Behavior Research Methods*, 40(3), 879--891.
    <https://doi.org/10.3758/BRM.40.3.879>.

[^5]: Rosseel, Y. (2012). lavaan: An R package for structural equation
    modeling. *Journal of Statistical Software*, 48(2).
    <https://doi.org/10.18637/jss.v048.i02>.

[^6]: Imai, K., Keele, L., & Tingley, D. (2010). A general approach to causal
    mediation analysis. *Psychological Methods*, 15(4), 309--334.
    <https://doi.org/10.1037/a0020761>.

[^7]: Maxwell, S. E., & Cole, D. A. (2007). Bias in cross-sectional
    analyses of longitudinal mediation. *Psychological Methods*, 12(1), 23--44.
    <https://doi.org/10.1037/1082-989X.12.1.23>.
