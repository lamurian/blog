---
title: What Carries the Effect?
description: >-
  Counselled patients end a simulated trial less depressed, but through what? We
  follow the effect through a step in between with two regressions and lavaan,
  bootstrap the product, and ask what a hidden cause could do to it.
date: 2026-12-26T00:00:00.000Z
weight: 130
tags:
  - psychology
  - mediation
  - lavaan
  - r
math: true
params:
  kind: lecture
---


"It works," says the doctor. The counselled patients end the trial lower on the
PHQ-9, a depression score from 0 to 27 on which more is worse.

"Through what?" asks the psychologist.

The psychologist has an idea. A patient who fears for the heart may avoid
stairs, walks and people, and such a narrow life may keep the mood low.
Counselling may loosen the avoidance, and the mood may then follow. It is an
idea, and no more yet. A survey of patients in heart and lung rehabilitation
found fear and avoidance of exercise common. Among its 69 heart patients,
though, avoidance did not go with depression scores.[^1]

The trial is **simulated**.[^2] Our patients were drawn by lot into
counselling or friendly phone calls, and nothing here says whether counselling
works. Besides the PHQ-9 they have a score called `avoid`, from 0 to 40:
avoiding activity for fear of the heart. **We invented this scale.**

If you start here, you need regression with more than one predictor, which
[It Depends on Whom You Ask](/lectures/stats-in-psych/regression/) teaches.
The trial itself is analysed in
[Two Groups, Many Visits](/lectures/stats-in-psych/anova/).

## First this, then that

A cause has to come before what it causes. The lot was drawn at week 0. We take
avoidance at week 6 and the PHQ-9 at week 12, so the step in between is measured
in between. The scores at week 0 tell us where each patient started.

`counselling` is 1 for counselled patients and 0 for called ones. By week 6
avoidance fell from 22.2 to
15.5 points with counselling, and from
21.6 to 20.3
with calls. So the psychologist's story has a chance.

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

## The effect shrank. So what?

The quick test is to put avoidance into the regression and watch the effect of
counselling. We add the PHQ-9 of week 6 instead, for comparison.

Counselled patients end 2.77 points lower.
With avoidance held still, the gap is 1.30.
It is tempting to say that avoidance explains what disappeared.

But the gap also shrinks, to 1.43, when we
hold the depression score itself at week 6. That score shows that a patient is
already on the way, and says nothing about *how*. A gap shrinks when we add
something that counselling changed and that goes with the outcome. Shrinking
does not say which way the arrows point, or whether something else moves both.

The classic recipe goes further and decides by steps. Baron and Kenny's paper
made it popular.[^3] Does counselling predict the outcome? Does it predict
avoidance? Does avoidance predict the outcome, with counselling in the model? If
all three p-values are small, look at counselling again: still "significant" means
*partial* mediation, not significant means *full* mediation. (A **mediator** is
the step in between.)

With all 232 patients the verdict is "partial". Then we
pretend that we could afford only 80 of them, and draw such a study 1,000 times.
In 64% of them the verdict is "full", in
31% "partial", and in
5% no mediation is shown. The
patients and the truth are the same each time.

"Full" mostly means that the last test had too little data to pass. A direct
effect that is not significant is not zero. And the steps never say how large
the part through avoidance is, or how sure we are of it. Preacher and Hayes
wrote in 2008 that this was by far the most used method and, citing simulations
by others, that it cannot be recommended except in large samples.[^4]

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

Think of water that runs from one tank to another through two pipes. One pipe
goes straight. The other passes through a tank in the middle. Counselling opens
the tap, and what arrives at the far end is the sum of the two pipes.

The second pipe has two stretches. The first says how much counselling moves
avoidance. The second says how much depression moves for each point of
avoidance. Each is the slope of a regression.

Now draw it. This is a **path diagram**: a box for each measured thing, an arrow
for each claim that one thing moves another, and a slope on each arrow.

<figure id="fig-arrows">
<img src="figures/fig-arrows-1.svg" alt="Three boxes. Counselling at week 0 on the left, avoidance at week 6 at the top, PHQ-9 at week 12 on the right. An arrow marked a = -5.37 runs from counselling up to avoidance, an arrow marked b = 0.27 from avoidance down to PHQ-9, and a straight arrow marked c' = -1.30 from counselling to PHQ-9." loading="lazy">
<figcaption>Figure 1: SIMULATED trial: the three arrows with their slopes. The regressions behind a, b and c’ also hold avoidance and PHQ-9 at week 0.</figcaption>
</figure>

Why multiply? Counselled patients have 5.4 points less
avoidance at week 6 than called patients who started alike. Among patients in
the same arm who started alike, each point of avoidance goes with
0.27 points of PHQ-9 at week 12. So
5.4 points less, each worth 0.27, make
1.47 points. That is the **indirect effect**, <span class="lc-nowrap">\(a \times b\).</span>

The straight pipe, <span class="lc-nowrap">\(c'\),</span> is the **direct effect**: everything that does not go
through this avoidance score, known or unknown. Together they give the **total
effect**, \(c' + a \times b\) = -2.77, exactly the
coefficient we had before avoidance came in. With straight-line regressions on
the same patients, nothing gets lost.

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
draw_paths <- function(a, b, direct) {
  boxes <- data.frame(x = c(0, 3, 6), y = c(0, 2, 0),
    name = c("Counselling\n(week 0)", "Avoidance\n(week 6)",
             "PHQ-9\n(week 12)"))
  arrows <- data.frame(x = c(0.3, 3.8, 1),
    y = c(0.42, 1.68, 0), xend = c(2.2, 5.7, 5.25),
    yend = c(1.68, 0.42, 0))
  ggplot(boxes, aes(x, y)) +
    geom_segment(data = arrows, aes(xend = xend, yend = yend),
      arrow = arrow(length = unit(8, "pt")), colour = "#484d54") +
    geom_label(aes(label = name), size = 5,
      label.r = unit(0, "pt"), label.padding = unit(8, "pt")) +
    annotate("text", x = c(1.8, 4.2, 3), y = c(0.75, 0.75, -0.3),
             label = c(a, b, direct), size = 5) +
    coord_cartesian(xlim = c(-0.8, 7), ylim = c(-0.5, 2.4)) +
    theme_void()
}
slopes <- sprintf(c("a = %.2f", "b = %.2f", "c' = %.2f"),
                  c(a, b, direct))
draw_paths(slopes[1], slopes[2], slopes[3])
```

{{% /lectures/code %}}

## Tell lavaan both regressions

Running the two regressions by hand works. The package `lavaan` fits them
together and does the arithmetic.[^5] In its language `~` means "is
predicted by", `a *` gives an arrow a name, and `:=` defines a new quantity from
names.

From the top. `Number of observations` is the 232 complete patients.
The `Model Test` block has 0 degrees of freedom, and we will come back to it.

Under `Regressions` stands one block for each equation. `Estimate` is the slope,
`Std.Err` its standard error, `z-value` the first divided by the second, and
`P(>|z|)` the p-value. The names in brackets are ours, and `lavaan` shortens
long words to fit. `cnsllng (a)` is the first stretch of the pipe, `avoid.6 (b)`
the second, and `cnsllng (c_pr)` the straight pipe. The slope of `avoid.0` in the second block is below zero,
which looks odd. Of two patients with the same avoidance at week 6, the one who
started higher has come down further, and ends a little less depressed.

`Variances` holds what the arrows leave unexplained; the dot before a name says
so. `Defined Parameters` is what we came for.

So of 2.77 points,
1.47 go through avoidance and
1.30 do not. The
[ANCOVA](/lectures/stats-in-psych/anova/) of the same patients found a total of
2.75.
The small difference comes from holding avoidance at week 0 as well.

And the 70 patients left out? `missing = "fiml"` (full
information maximum likelihood) uses whatever each patient has.

With all 302 patients the answers hardly move. This
is not proof that leaving did no harm. The method assumes that, among patients
alike in everything the model holds, those who left would have answered like
those who stayed. In this simulation, leaving depends on travel time and on the
last weekly score, and the model holds neither. The assumption is only roughly
true.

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

{{% /lectures/code %}}

## A product has a lopsided shape

In the output, `indirect` has a standard error and a z-value like any slope.
That treats it as bell-shaped. A product of two uncertain numbers is skewed, and
close to a bell only in large samples.

The **bootstrap** does without the bell. We draw 232 patients from our
232, with replacement, fit both regressions again, keep the numbers,
and repeat 5,000 times. The spread of the results stands for the spread between
studies. By hand with `lm` it takes less than a minute. The last two numbers that we
keep will be used later.

<figure id="fig-boot">
<img src="figures/fig-boot-1.svg" alt="A histogram centred near -1.45, running from about -2.5 to -0.7, with a somewhat longer tail to the left. A dashed bell curve follows it closely but not exactly. Two vertical lines stand near -2.07 and -0.98, both well left of zero." loading="lazy">
<figcaption>Figure 2: SIMULATED trial: the indirect effect in 5,000 bootstrap samples. Solid lines bound the middle 95%. The dashed curve is the bell that the standard error assumes.</figcaption>
</figure>

The bootstrap interval for the indirect effect runs from
-2.07 to -0.98.
The bell gave -2.02 to
-0.92. The left tail is longer, so both ends lie a
little further left. Here the difference is small, because we have many
patients and two clear slopes. In a small study it can be larger. Preacher and
Hayes recommend the bootstrap, with at least 5,000 samples for a final report.
They prefer a bias-corrected version; ours is the plain percentile interval.
`lavaan` will do it too, more slowly, with `se = "bootstrap"`.

Papers often add the **proportion mediated**, indirect over total.

"About half" sounds firm. The interval runs from
34% to
81%. It is a ratio of two uncertain
numbers. It goes wild when the total is near zero, and when the two pipes pull in
opposite directions it can exceed 100% or drop below zero. Report both effects
in points, and treat the percentage as decoration.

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
ggplot(draws, aes(indirect)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 0.05) +
  stat_function(fun = dnorm, linetype = "dashed",
    args = list(mean = ind$est, sd = ind$se)) +
  geom_vline(xintercept = ci[, "indirect"]) +
  labs(x = "Indirect effect (PHQ-9 points)", y = "Density")
```

``` r
share <- draws$indirect / (draws$indirect + draws$direct)
round(c(estimate = a * b / (a * b + direct),
        quantile(share, c(0.025, 0.975))), 2)
```

    estimate     2.5%    97.5% 
        0.53     0.34     0.81 

{{% /lectures/code %}}

## A model that cannot fail

Look again at `Degrees of freedom 0`. Our model has as many arrows and leftovers
to estimate as there are relations to explain. It rebuilds them exactly,
whatever the truth is. A perfect fit here is like a suit cut around the person
wearing it: of course it fits.

A model can fail only where it forbids something. Suppose the psychologist
claims that *everything* goes through avoidance. Then there is no straight arrow.

The missing arrow is tested on 1 degree of freedom. If there were no
straight pipe, a misfit of 8.05 or more would turn
up with probability 0.005. We reject the claim.
The usual [cut-offs](/lectures/stats-in-psych/cfa/) disagree about this model:
the CFI of 0.98 and the SRMR of
0.029 would pass, the RMSEA of
0.17 would not. And the test says nothing about the
arrows that we did draw.

{{% lectures/code %}}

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

## The lot chose the arm, and nothing else

The arm was drawn by lot. So counselled and called patients were alike at the
start, apart from chance, and what differs later can be traced to the arm, if
those who left did not spoil it. That covers \(a\) and the total effect.

Nobody drew avoidance by lot. Patients who avoid less may differ in other ways.
Call one such way **hope**. A hopeful patient climbs the stairs again, and a
hopeful patient also scores lower on the PHQ-9. We did not measure it.

<figure id="fig-hidden">
<img src="figures/fig-hidden-1.svg" alt="The same three boxes and arrows as before, now without numbers but with letters a, b and c'. A dashed oval labelled hope sits at the top right, with one dashed arrow to the avoidance box and one dashed arrow down to the PHQ-9 box." loading="lazy">
<figcaption>Figure 3: SIMULATED trial: a hidden cause, drawn dashed, of both the step in between and the outcome.</figcaption>
</figure>

The second regression cannot see hope, so avoidance gets the credit for it, and
\(b\) comes out too large. The direct effect suffers too. Avoidance now has two
causes, counselling and hope, and we hold it still: it is a
[collider](/lectures/stats-in-psych/regression/). Take a called patient and a
counselled patient with the same low avoidance. The called one got there without
counselling, so probably had more hope. Holding avoidance still makes the arms
unlike again, and \(c'\) comes out too small.

No output warns of this. The fit was perfect.

{{% lectures/code %}}

``` r
angle <- seq(0, 2 * pi, length.out = 60)
draw_paths("a", "b?", "c'?") +
  annotate("path", x = 6 + 0.7 * cos(angle),
           y = 2 + 0.3 * sin(angle), linetype = "dashed") +
  annotate("text", x = 6, y = 2, label = "hope", size = 5) +
  annotate("segment", x = c(5.25, 6), xend = c(3.85, 6),
           y = c(2, 1.67), yend = c(2, 0.45), linetype = "dashed",
           arrow = arrow(length = unit(8, "pt")))
```

{{% /lectures/code %}}

## How strong would hope have to be?

Each regression has leftovers. A hidden cause of both sits in both, so it ties
the two sets of leftovers together with some correlation, \(\rho\) (rho). Our
analysis assumed <span class="lc-nowrap">\(\rho = 0\).</span> We cannot check that: the leftovers of the two
fitted regressions are uncorrelated by construction.

We can ask a different question. *If* \(\rho\) were 0.1, or 0.3, what would the
indirect effect be? Imai and others describe this **sensitivity analysis**, and
for straight-line models it is a single line.[^6] It uses `r` and `ratio`:
the correlation and the relative spread of the leftovers of two regressions, the
one for avoidance and the one for the outcome *without* avoidance.

<figure id="fig-sensitivity">
<img src="figures/fig-sensitivity-1.svg" alt="A line that rises from about -2.1 at a correlation of -0.2 to about +1.1 at 0.6, inside a grey band. It crosses zero at a correlation of about 0.40. The upper edge of the band reaches zero earlier, near 0.29. A dotted vertical line marks correlation zero, where the line is at -1.47." loading="lazy">
<figcaption>Figure 4: SIMULATED trial: the indirect effect for each assumed correlation between the leftovers, with a 95% bootstrap band. The dotted line is our analysis, which assumes zero.</figcaption>
</figure>

The indirect effect vanishes at \(\rho\) = 0.40, and the
band already touches zero at 0.29. Is that a strong
hidden cause? No threshold answers this. You have to argue whether something
could push avoidance and depression together that hard, after the start scores
are taken into account.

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
  labs(x = "Assumed correlation between the leftovers (rho)",
       y = "Indirect effect (PHQ-9 points)")
```

{{% /lectures/code %}}

## Open the script

The trial is simulated, so for once we can look. Here are the lines of
[`therapy.R`](/lectures/data/therapy.R) about hope and the truth.

Hope is really in there. The true effects are 1.5 points through avoidance and
1.2 directly. We estimated 1.47 points taken off (interval
0.98 to
2.07) and 1.30
(0.42 to
2.21). That is nearly a bull's eye, with a
hidden cause that should have made the first number too large.

One sample of this size can easily land half a point from what its method aims
at. To see the aim itself, we follow the script's recipe for 100,000 patients,
in shortened form and with nobody leaving. We then analyse them four ways. Here
we may use hope, and avoidance free of measurement error.

The last row is what the analysis would give with nothing wrong. It sits a
little under 1.5, because the floor of the PHQ-9 at zero trims the effect. With
exact avoidance and hope hidden, the indirect effect is
2.00: too large, as feared.
With hope measured but avoidance measured with error, it is
0.96: too small, because
[error in a predictor](/lectures/stats-in-psych/reliability/) flattens its
slope. Our analysis made both mistakes, and in this recipe they nearly cancel.
We were right for the wrong reasons. A real study gives no way to know.

The recipe also tells us how strongly hope ties the leftovers.

It is 0.14, well short of the
0.40 that would erase the effect. Yet correcting our
estimate for it gives 0.99,
further from 1.5 than where we began. The sensitivity analysis answers one
question, about hidden causes. It takes every score as measured without error.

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

## All on one day

Most tests of mediation use data from a single moment.[^7] Suppose we had
only week 12: arm, avoidance and depression, no start scores, no order in time. We
can draw the arrows as before, or turn the last one round.

The first says that avoidance carries 1.50 points
of the effect on depression. The straight arrow has an interval that includes
zero, so the old steps would announce full mediation. Its first number happens
to be close to the script's. Nothing in the data could tell us that.

The second says that *depression* carries the effect on avoidance:
2.05 points on the avoidance scale, with an interval
well away from zero. Yet the script has no arrow from the PHQ-9 to avoidance. Both models
fit perfectly.

Maxwell and Cole showed more: when the process unfolds over time, analyses of
one moment typically give substantially biased direct and indirect effects, even
if the mediator truly carries everything.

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

## What would convince

- A trial that changes the mediator: draw by lot a programme that works on
  avoidance alone, and see whether the PHQ-9 follows.
- Repeated measures: record avoidance and mood every week, and see which moves
  first.
- Better measurement: measure the likely hidden causes before the trial, and
  avoidance with more than one good instrument.

## What goes in the paper

> Of 302 randomised patients, 232 had all four scores
> (simulated data). In a path model (lavaan 0.6-17)
> adjusted for PHQ-9 and avoidance at week 0, counselling lowered avoidance at
> week 6 by 5.4 points, and each point of avoidance went with
> 0.27 PHQ-9 points at week 12. The indirect effect was
> -1.47 PHQ-9 points (95% percentile bootstrap CI
> -2.07 to
> -0.98, 5,000 samples), the direct effect
> -1.30 (-2.21 to
> -0.42). Avoidance was not randomised. A causal
> reading assumes no unmeasured common cause of avoidance and depression; the
> estimated indirect effect would be zero at a residual correlation of
> 0.40.

The common misreading is "avoidance is the mechanism". The analysis shows that
the data are compatible with a route through avoidance, *if* we accept the
arrows that we drew. It cannot show that the arrows are right. Nor does a direct
effect that fails to reach significance prove "full mediation".

"So does it work through avoidance?" asks the doctor. "Probably in part," you
say, "and here is what that rests on." That is as far as this trial goes: one
arrow at a time, and every arrow carries measurement error. The psychologist is
already drawing stress, sleep, anxiety and mood on a napkin, each as a thing
that we cannot see and measure only with error. That is
[Arrows Between Things Unseen](/lectures/stats-in-psych/sem/).

[^1]: Farris, S. G., Abrantes, A. M., Bond, D. S., Stabile, L. M., & Wu,
    W.-C. (2019). Anxiety and fear of exercise in cardiopulmonary
    rehabilitation: patient and practitioner perspectives. *Journal of
    Cardiopulmonary Rehabilitation and Prevention*, 39(2), E9--E13.
    <https://doi.org/10.1097/hcr.0000000000000401>.

[^2]: `therapy.csv`, simulated for this course by the script `therapy.R`;
    [download the file](/lectures/data/therapy.csv). Only the patient number,
    age, sex and disease come from Janosi, A., Steinbrunn, W., Pfisterer, M., &
    Detrano, R. (1989). *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning
    Repository. <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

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
