---
title: The Last Step of the Curve
description: >-
  A survival curve drops sharply at its very end, and one patient did it. We
  learn how far to the right a curve may be believed: its band, its median, how
  long people were watched, and where to stop drawing.
date: 2021-09-11T00:00:00.000Z
weight: 20
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/curves/
  - /lectures/survival/curves/slide/
params:
  kind: lecture
---


The doctor has borrowed a survival curve from the cancer ward and is staring at
its right-hand end. "About eight years go by," says the doctor, "and then the
floor gives way, the biggest step on the whole curve. What happens to these
people in their eighth year?"

You look after the numbers at a heart clinic, and the doctor means to draw a
curve like this one for a new drug, two years from now. The clinic has not
started the drug, and its folder of 303 heart patients follows nobody. The
statistician, who has come to look too, wants to know who is still watched.
[When Does the Clock Start?](/lectures/survival-analysis/time-zero/) tells the
rest.

The curve comes from 929 patients of a trial after surgery for colon cancer, in
the 1980s. The cancer had reached nearby lymph nodes. Chance gave each patient
no further treatment, a drug called levamisole, or levamisole with a
chemotherapy drug, fluorouracil.[^1] By the end of the file
452 had died.

We take the 310 patients on levamisole alone, whose curve has the
alarming end.

<figure id="fig-cliff">
<img src="figures/fig-cliff-1.svg" alt="A step curve of the share alive against years. It falls from 100 percent to about 54 percent at five years, then runs almost flat, and at 8.0 years drops from 44 to 39 percent. Below it, the numbers still watched at 0, 2, 4, 6 and 8 years are 310, 235, 173, 108, 7." loading="lazy">
<figcaption>Figure 1: The 310 patients on levamisole alone. Small ticks mark patients last seen alive. The heavy step at the right is the doctor’s cliff.</figcaption>
</figure>

This is a **Kaplan-Meier curve**, the estimated share still alive at each time,
counting each patient for as long as they were watched. [Most Are Still
Alive](/lectures/statistics/survival/) builds one by hand. A small tick is a
patient who was alive when last seen.

The statistician looks at the same step. "That is not these people. That is one
of them."

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
colon2 <- subset(colon, etype == 2) # one row a patient: death
colon2$years <- colon2$time / 365.25
lev <- subset(colon2, rx == "Lev") # levamisole alone
c(all = nrow(colon2), died = sum(colon2$status))
```

     all died 
     929  452 

``` r
c(levamisole = nrow(lev), died = sum(lev$status))
```

    levamisole       died 
           310        161 

``` r
fit <- survfit(Surv(years, status) ~ 1, data = lev,
               conf.type = "log-log")
last <- max(fit$time[fit$n.event > 0]) # the last death
step <- summary(fit, times = c(last - 0.001, last))
data.frame(years = step$time, watched = step$n.risk,
           alive = round(step$surv, 3))
```

         years watched alive
    1 7.966146       9 0.442
    2 7.967146       9 0.392

``` r
# corners of a step curve, and of the band around it
stairs <- function(t, s, lo = s, hi = s) {
  i <- rep(seq_along(t), each = 2)
  data.frame(t = t[i][-1], s = s[i][-length(i)],
             lo = lo[i][-length(i)], hi = hi[i][-length(i)])
}
whole <- stairs(c(0, fit$time), c(1, fit$surv),
                c(1, fit$lower), c(1, fit$upper))
whole[, 2:4] <- 100 * whole[, 2:4]
seen <- data.frame(t = fit$time, s = 100 * fit$surv)
seen <- seen[fit$n.censor > 0, ] # last seen alive
watched <- function(at) {
  data.frame(t = at,
             n = summary(fit, times = at, extend = TRUE)$n.risk)
}
```

``` r
drop <- data.frame(t = last, top = 100 * step$surv[1],
                   bottom = 100 * step$surv[2])
ggplot(whole, aes(t, s)) +
  geom_line(colour = "#0f7981", linewidth = 0.9) +
  geom_point(data = seen, shape = 3, size = 1.6,
             colour = "#0f7981") +
  geom_segment(data = drop,
               aes(x = t, xend = t, y = top, yend = bottom),
               colour = "#8a4b00", linewidth = 2.5) +
  geom_text(data = watched(seq(0, 8, 2)), aes(t, -5, label = n)) +
  annotate("text", x = 0, y = 7, hjust = 0,
           label = "Still watched:") +
  scale_x_continuous(breaks = seq(0, 8, 2)) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     limits = c(-8, 101)) +
  labs(x = "Years since joining the trial", y = "Still alive (%)")
```

{{% /lectures/code %}}

## One patient makes the cliff

A step's height depends on who is left. In a class of three hundred, one
absent pupil hardly moves the attendance. In a class of nine, everybody
notices.

The class here is the room, also called the
[**risk set**](/lectures/survival-analysis/time-zero/), which holds those still
watched who could die just then. Papers call its size the **number at risk** and
print it under the curve, as in <a href="#fig-cliff" class="quarto-xref">Figure 1</a>. When the last death came,
8.0 years after that patient joined, the risk set held
9 people. One death among 9 takes
a ninth of whatever share was left, so the curve fell from
44 to 39 in 100.

{{% lectures/keynumber %}}
9
<!--slot-->

of 310 patients were still being watched when the curve made its
last step.

{{% /lectures/keynumber %}}
{{% lectures/table %}}
<div class="table-scroll">

| Moment    | Still watched | One death costs (points) |
|:----------|--------------:|-------------------------:|
| Start     |           310 |                      0.3 |
| 4 years   |           173 |                      0.3 |
| 6 years   |           108 |                      0.5 |
| Last step |             9 |                      4.9 |

</div>
<!--slot-->
How far one death moves the curve, in points of 100.
{{% /lectures/table %}}

For four years nobody alive had dropped out of sight, and each death cost the
same. Then the room began to empty and each death grew heavier.

Suppose that one record had said "still alive". The cliff would be gone, and the
curve would end flat at 44. In a curve of all
929 patients, the same death is a step of only
1.5 points, because 31 patients
are watched there.

The room empties most likely because of the calendar. People joined over years,
so when counting stopped, late joiners had been watched for less long. The final
report says that every patient could have been followed for five years or more, and in the whole file only
14 of those alive were last seen
sooner.

So the cliff is one death among very few. It does not show that the eighth year
is dangerous. "Then is the end of the curve wrong?" asks the doctor. It is
uncertain, and the uncertainty can be drawn.

{{% lectures/code %}}

``` r
when <- c(0.001, 4, 6, last - 0.001)
now <- summary(fit, times = when)
data.frame(years = round(when, 1), watched = now$n.risk,
           points = round(100 * now$surv / now$n.risk, 2))
```

      years watched points
    1     0     310   0.32
    2     4     173   0.32
    3     6     108   0.46
    4     8       9   4.91

``` r
other <- lev
other$status[other$years == last] <- 0 # as if seen alive
again <- survfit(Surv(years, status) ~ 1, data = other)
min(again$surv)
```

    [1] 0.441551

``` r
both <- survfit(Surv(years, status) ~ 1, data = colon2)
same <- summary(both, times = c(last - 0.001, last))
same$n.risk
```

    [1] 31 31

``` r
round(100 * same$surv, 1)
```

    [1] 47.0 45.5

``` r
sum(colon2$status == 0 & colon2$years < 5) # alive, seen < 5 y
```

    [1] 14

{{% /lectures/code %}}

## A band around the curve

A forecast of ten degrees, give or take two, tells you more than a forecast of
ten. A curve can show its own margin in the same way.

Every point has a **standard error**, the typical size of
the wobble that chance gives it ([One Sample, a Thousand
Times](/lectures/statistics/bootstrap/) shows how).
From it we get, at each time, a range of plausible values for the true share
alive, a **95% confidence interval**. Drawn along the curve, these make the band
of <a href="#fig-band" class="quarto-xref">Figure 2</a>, which widens as the room empties.

<figure id="fig-band">
<img src="figures/fig-band-1.svg" alt="The survival curve with a shaded band that widens from left to right. A dotted horizontal line at 50 percent meets the lower edge of the band at 4.1 years and the curve at 5.9 years. The upper edge stays above the line to the end." loading="lazy">
<figcaption>Figure 2: The same 310 patients with a 95% band. The dotted line marks half. It meets the lower edge of the band and then the curve, but never the upper edge.</figcaption>
</figure>

At five years, 54 in 100 are estimated to be alive, with
plausible values from 48 to 59. At the far
right the range is 22 points wide,
against 11 at five years.

The obvious way to make a band is the curve plus and minus about two standard
errors. It works in the middle of a curve and fails near the top.

{{% lectures/walkthrough id="1" %}}
What range is plausible at the end of the curve?
<!--slot-->

1.  After its last step the curve stands at 39.25 in 100, with a
    standard error of 5.63 points.

2.  Plus and minus 1.96 standard errors gives the simple range.

    39.25 ± 1.96 × 5.63

    28.2 to 50.3

3.  Try it just after the first death, where the curve is at
    99.7 and the standard error is 0.32.

    99.7 + 1.96 × 0.32 =
    100.3

4.  More than 100 in 100 cannot be alive. The repair uses powers. From the curve
    and its standard error comes a number above 1, here
    \(f\) = 1.35 at the end. Raise the share to the power <span class="lc-nowrap">\(f\),</span> and
    to the power 1 divided by <span class="lc-nowrap">\(f\).</span>

    0.392 to the power 1.35 = 0.28

    0.392 to the power 1/1.35 =
    0.50

5.  After the first death \(f\) is 7.1, and the same two powers give
    97.7 to 99.95.

{{% lectures/result %}}

At the end, plausible values run from 28 to
50 in 100 alive.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$f = \exp\left(\frac{1.96 \times SE}{S \times |\ln S|}\right)$$

\(S\) is the height of the curve as a share, \(SE\) its standard error, and
\(\ln\) the natural logarithm.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
ends <- summary(fit, times = c(fit$time[1], last))
S <- ends$surv      # first death, last death
se <- ends$std.err
plain <- cbind(S - 1.96 * se, S + 1.96 * se)
f <- exp(1.96 * se / (S * abs(log(S))))
stretched <- cbind(S^f, S^(1 / f))
round(100 * cbind(S, se, plain, stretched), 2)
```

             S   se                         
    [1,] 99.68 0.32 99.05 100.31 97.73 99.95
    [2,] 39.25 5.63 28.21  50.28 28.27 50.04

``` r
round(f, 2)
```

    [1] 7.10 1.35

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A share raised to a power stays between 0 and 1, so this band cannot leave the
page. Either way, the band measures chance alone. It takes for granted that those
who left our sight fare like those who stayed.

{{% lectures/deeper %}}
Three ways to make the band
<!--slot-->

The standard error comes from Greenwood's formula. At each death time <span class="lc-nowrap">\(t_i\),</span>
with \(d_i\) deaths among \(n_i\) at risk, it adds a piece:

$$v(t) = \sum_{t_i \le t} \frac{d_i}{n_i (n_i - d_i)}$$

The standard error of the curve is then <span class="lc-nowrap">\(S \sqrt{v}\).</span> Three bands follow from
it, each symmetrical on its own scale, named in the middle column.

<div class="table-scroll">

| Name    | Scale           | Limits                      |
|---------|-----------------|-----------------------------|
| plain   | \(S\)           | \(S (1 \pm 1.96 \sqrt{v})\) |
| log     | \(\ln S\)       | \(S e^{\pm 1.96 \sqrt{v}}\) |
| log-log | \(\ln(-\ln S)\) | \(S^{f}\) and \(S^{1/f}\)   |

</div>

In the last row <span class="lc-nowrap">\(f = \exp(1.96 \sqrt{v} / |\ln S|)\),</span> as in the walkthrough.

R gives the log band unless told otherwise. It never goes below 0, but it can
pass 1, and R then cuts it off at 1, as it does for the plain band. That is why
the upper limits after the first death read exactly 100. We ask for
`conf.type = "log-log"`. Report which band you drew: here the upper limit at the
end is 50.3,
52.0 or
50.0, depending on the choice.

{{% lectures/code %}}

``` r
kinds <- c("plain", "log", "log-log")
upper <- sapply(kinds, function(k) {
  one <- survfit(Surv(years, status) ~ 1, data = lev,
                 conf.type = k)
  x <- summary(one, times = c(one$time[1], last))
  c(x$lower, x$upper)
})
rownames(upper) <- c("low, start", "low, end",
                     "high, start", "high, end")
round(100 * upper, 2)
```

                 plain    log log-log
    low, start   99.05  99.05   97.73
    low, end     28.21  29.63   28.27
    high, start 100.00 100.00   99.95
    high, end    50.28  51.99   50.04

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
middle <- quantile(fit, 0.5)
unlist(middle)
```

    quantile.50    lower.50    upper.50 
       5.891855    4.131417          NA 

``` r
five <- summary(fit, times = 5)
c(five$surv, five$lower, five$upper)
```

    [1] 0.5353707 0.4782463 0.5890629

``` r
c(last_upper = min(fit$upper, na.rm = TRUE))
```

    last_upper 
     0.5003685 

``` r
half <- data.frame(t = c(middle$lower, middle$quantile), s = 50)
ggplot(whole, aes(t, s)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#0f7981",
              alpha = 0.22) +
  geom_hline(yintercept = 50, linetype = "dotted") +
  geom_line(colour = "#0f7981", linewidth = 0.9) +
  geom_point(data = half, size = 3, colour = "#8a4b00") +
  scale_x_continuous(breaks = seq(0, 8, 2)) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     limits = c(0, 101)) +
  labs(x = "Years since joining the trial", y = "Still alive (%)")
```

{{% lectures/then %}}
What range is plausible at the end of the curve?
{{% /lectures/then %}}
{{% lectures/then %}}
Three ways to make the band
{{% /lectures/then %}}
{{% /lectures/code %}}

## The band speaks of one time

"So the whole true curve runs inside the shading?" Not with 95% confidence. The
band was built one moment at a time, like a promise to be punctual on any given
day. That is weaker than a promise never to be late all year.

To count how often it strays we need to know the true curve, so we simulate.
We choose a curve that looks like this one, invent 2,000 trials of
310 patients each, and check every band against it.

At five years the band held the simulated truth in
95 trials of 100, as promised. It held the truth
all the way, from three months to 7.4 years, in only
56.

A band for the whole curve has to be wider, here
1.5 times as wide. It held the whole curve in
93 trials of 100, close to what was asked of it.
<a href="#fig-whole" class="quarto-xref">Figure 3</a> draws both for the levamisole group.

<figure id="fig-whole">
<img src="figures/fig-whole-1.svg" alt="The survival curve from 3 months to 7.4 years, with a shaded band around it and two dashed lines outside the shade. The dashed lines are about 1.5 times as far from the curve as the edges of the shade." loading="lazy">
<figcaption>Figure 3: Shaded, the band for one time. Dashed, the wider band for the whole curve. The scale is enlarged.</figcaption>
</figure>

A statement about five years needs the band for one time, chosen before you look.
"The true curve stays above this line throughout" needs the wider one.

{{% lectures/deeper %}}
A band for the whole curve
<!--slot-->

A band that holds the whole curve, over a chosen stretch, with 95% confidence is a **simultaneous
band**; the band for one time is **pointwise**. Ours keeps the shape of the
pointwise band and replaces 1.96 by a larger number <span class="lc-nowrap">\(c\).</span> Nair's "equal
precision" band does this,[^2] and Hall and Wellner's band is the other common
choice, shaped differently.[^3]

We found \(c\) by simulation. In a large sample the error of \(\ln S\) behaves
like a random walk whose variance at time \(t\) is <span class="lc-nowrap">\(v(t)\).</span> We drew
2,000 such walks, took for each the largest number of standard errors it
strayed from zero, and kept the value that 95 walks in 100 stayed under:
\(c\) = 2.93.

\(c\) depends on the stretch of time. It must be chosen in advance, and it
should not include the first moments or the thin tail, where the approximation is
poor. Ours runs from three months to 7.40 years. The simulation of
trials is a check with a known truth: coverage of
95.0 at one time,
55.5 for the pointwise band along the stretch
and 92.7 for the simultaneous one. The last is a
little short of 95, as a large-sample method can be.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# how many standard errors make a band for the whole curve?
multiplier <- function(fit, from, to, paths = 2000) {
  keep <- fit$n.event > 0 & fit$time <= to
  v <- fit$std.err[keep]^2
  inside <- fit$time[keep] >= from
  top <- replicate(paths, {
    walk <- cumsum(rnorm(length(v), 0, sqrt(diff(c(0, v)))))
    max(abs(walk / sqrt(v))[inside])
  })
  unname(quantile(top, 0.95))
}
stop_at <- min(fit$time[fit$n.risk < 0.1 * nrow(lev)])
set.seed(1)
wide <- multiplier(fit, 0.25, stop_at)
c(one_time = 1.96, whole_curve = wide)
```

       one_time whole_curve 
       1.960000    2.928131 

``` r
truth <- function(t) 0.42 + 0.58 * exp(-(t / 2.6)^1.4)
invent <- function(n) { # simulated patients
  u <- runif(n)
  death <- rep(Inf, n) # 42 in 100 never die of this
  k <- u > 0.42
  death[k] <- 2.6 * (-log((u[k] - 0.42) / 0.58))^(1 / 1.4)
  gone <- runif(n, 4.5, 9) # when the counting stops
  data.frame(years = pmin(death, gone), died = death <= gone)
}
# is the truth inside the band from one time to another?
holds <- function(f, k, from, to) {
  i <- max(1, sum(f$time <= from)):sum(f$time <= to)
  p <- exp(k * f$std.err[i] / abs(log(f$surv[i])))
  start <- pmax(f$time[i], from)
  end <- c(f$time[i][-1], to)
  all(truth(start) <= f$surv[i]^(1 / p) &
      truth(end) >= f$surv[i]^p)
}
set.seed(2)
hits <- replicate(2000, {
  f <- survfit(Surv(years, died) ~ 1, data = invent(nrow(lev)))
  c(at_five = holds(f, 1.96, 5, 5),
    all_along = holds(f, 1.96, 0.25, stop_at),
    wider = holds(f, wide, 0.25, stop_at))
})
rowMeans(hits)
```

      at_five all_along     wider 
       0.9495    0.5550    0.9265 

``` r
f <- exp(wide * fit$std.err / abs(log(fit$surv)))
both_bands <- stairs(fit$time, fit$surv,
                     fit$surv^f, fit$surv^(1 / f))
both_bands$low1 <- stairs(fit$time, fit$lower)$s
both_bands$high1 <- stairs(fit$time, fit$upper)$s
both_bands <- both_bands[both_bands$t >= 0.25 &
                           both_bands$t <= stop_at, ]
ggplot(both_bands, aes(t, 100 * s)) +
  geom_ribbon(aes(ymin = 100 * low1, ymax = 100 * high1),
              fill = "#0f7981", alpha = 0.22) +
  geom_line(colour = "#0f7981", linewidth = 0.9) +
  geom_line(aes(y = 100 * lo), linetype = "dashed",
            colour = "#8a4b00") +
  geom_line(aes(y = 100 * hi), linetype = "dashed",
            colour = "#8a4b00") +
  scale_x_continuous(breaks = seq(0, 7)) +
  labs(x = "Years since joining the trial", y = "Still alive (%)")
```

{{% /lectures/code %}}

## Half of them

The average survival needs the date of the last death, and many patients are
still alive. The middle does not. The **median survival** is the time at which
the curve crosses one half.

We read it off <a href="#fig-band" class="quarto-xref">Figure 2</a>. The dotted line meets the curve at
5.9 years. It meets the lower edge of the band at
4.1 years, the lower limit of the median. The upper limit
would be where it meets the upper edge. It never does, though it ends only a
hair above, at 50.04 in 100. So the report reads:
median survival 5.9 years, 95% confidence interval from
4.1 years to **not reached**.

"Not reached" means that the data cannot say how late halfway might be. It does
not mean that half will live for ever.

Nor is the median a forecast for the person in front of you. Half of this group
died sooner, and many were still alive years later. No patient today should hear
this number as theirs. It belongs to people in a trial of the 1980s.

## How long did we watch?

"How long did you follow these people, anyway?" asks the doctor. A report should
say. A first idea is to take the middle of all the times on file. We try it on
five real patients from the group.

{{% lectures/walkthrough id="2" %}}
How long did we watch five patients?
<!--slot-->

1.  A, B and C died, after 0.9,
    1.5 and 2.6 years. D and E were
    alive when last seen, after 6.3 and
    7.1 years.

2.  The middle of the five times is 2.6 years. That is
    the day C died. It tells how long C lived, and little about how long we were
    prepared to watch.

3.  Ask instead how long we would have watched each, had nobody died. For D and E
    we know it, since their watching ended by itself. For A, B and C we know only that it
    would have lasted longer than their lives.

4.  All three died before D's watching ended, so D and E alone show where it
    ends. Their middle is halfway between them.

    (6.3 + 7.1) / 2 =
    6.7 years

{{% lectures/result %}}

We watched for about 6.7 years. The
middle of the five times, 2.6, is far too short.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
few <- lev[match(c(756, 40, 359, 722, 241), lev$id),
           c("years", "status")]
few$patient <- LETTERS[1:5]
few
```

             years status patient
    1511 0.8596851      1       A
    79   1.5140315      1       B
    717  2.6064339      1       C
    1443 6.3052704      0       D
    481  7.1184120      0       E

``` r
median(few$years)
```

    [1] 2.606434

``` r
median(few$years[few$status == 0])
```

    [1] 6.711841

``` r
turned <- survfit(Surv(years, 1 - status) ~ 1, data = few)
quantile(turned, 0.5)$quantile
```

          50 
    6.711841 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A time known only to be longer than something is
censored, and we have a curve for that. We swap the roles. The end of watching
becomes the event we wait for, and death is what hides it. This is the **reverse
Kaplan-Meier** method.[^4]

<figure id="fig-follow">
<img src="figures/fig-follow-1.svg" alt="A curve that stays at 100 percent for about four years and then falls steeply between five and eight years. It crosses the dotted line at 50 percent at 6.5 years." loading="lazy">
<figcaption>Figure 4: The curve turned round: the share we would still be watching if nobody had died. It crosses half at the median follow-up.</figcaption>
</figure>

For the levamisole group the **median follow-up** is
6.5 years (95% confidence interval
6.4 to
6.8). For all 929 it is
6.4, close to the 6.5 years of the final
report. The middle of all the times in the group, deaths included, is
only 5.2.

{{% lectures/deeper %}}
Saying what "follow-up" means
<!--slot-->

"Median follow-up" is used for several different sums. For the levamisole group:

<div class="table-scroll">

| The middle of                  | Years |
|--------------------------------|-------|
| all times, died or not         | 5.2   |
| times of those who died        | 2.1   |
| times of those still alive     | 6.4   |
| the reverse Kaplan-Meier curve | 6.5   |

</div>

The first two depend on how deadly the disease is: a worse disease would look
like a shorter study. The third and fourth are close here, which is what one
expects when watching mostly ends because the study does, whatever the patient's
health. Where people drop out early, the two can part.

In R the reverse curve needs one change, the status turned round:
`Surv(years, 1 - status)`. Say which definition you used. A median follow-up
does not show whether follow-up was complete, so also report how many were lost
before the planned end, in each group.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
follow <- survfit(Surv(years, 1 - status) ~ 1, data = lev)
quantile(follow, 0.5)
```

    $quantile
          50 
    6.529774 

    $lower
          50 
    6.360027 

    $upper
          50 
    6.767967 

``` r
everyone <- survfit(Surv(years, 1 - status) ~ 1, data = colon2)
quantile(everyone, 0.5)
```

    $quantile
          50 
    6.439425 

    $lower
          50 
    6.332649 

    $upper
         50 
    6.55989 

``` r
c(all_times = median(lev$years),
  the_living = median(lev$years[lev$status == 0]),
  the_dead = median(lev$years[lev$status == 1]))
```

     all_times the_living   the_dead 
      5.152635   6.439425   2.091718 

``` r
back <- stairs(c(0, follow$time), c(1, follow$surv))
ggplot(back, aes(t, 100 * s)) +
  geom_hline(yintercept = 50, linetype = "dotted") +
  geom_line(colour = "#8a4b00", linewidth = 0.9) +
  annotate("point", x = quantile(follow, 0.5)$quantile, y = 50,
           size = 3, colour = "#8a4b00") +
  scale_x_continuous(breaks = seq(0, 8, 2)) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     limits = c(0, 101)) +
  labs(x = "Years since joining the trial",
       y = "Would be watched (%)")
```

{{% /lectures/code %}}

## Where the curve should stop

"Where do I cut it off, then?" asks the doctor. No law fixes the place, though
Pocock and colleagues discuss it in their advice on survival plots.[^5]

We state a rule before looking, so that nobody can choose the cut by eye. Ours
is to stop when fewer than one patient in ten of the group is still watched. Here
that is at 7.4 years. The part cut off holds
2 deaths, which take the curve from
46 to
39. They stay in the counts and in the text. Only the line
is not drawn that far.

A stricter rule, or the whole curve with its band, can also be defended. A bare
tail without numbers at risk cannot.

{{% lectures/takeaway %}}

The doctor's cliff was one death among 9 patients still being
watched, and just after it the plausible values run from
28 to 50 in 100 alive.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
at_stop <- summary(fit, times = stop_at)
c(years = stop_at, watched = at_stop$n.risk,
  alive = at_stop$surv)
```

         years    watched      alive 
     7.4004107 30.0000000  0.4592131 

``` r
sum(lev$status == 1 & lev$years > stop_at)
```

    [1] 2

{{% /lectures/code %}}

## Draw it so that others can read it

<a href="#fig-paper" class="quarto-xref">Figure 5</a> gives the reader of a paper what is needed, which is the
curve with its band and ticks, a time axis that stops where we decided, a
vertical axis from zero, and the numbers at risk.

<figure id="fig-paper">
<img src="figures/fig-paper-1.svg" alt="The finished figure, with the survival curve with its band from 0 to 7.4 years, ticks for patients last seen alive, and below the axis the numbers still watched at each year, 310, 281, 235, 195, 173, 164, 108, 47." loading="lazy">
<figcaption>Figure 5: Survival of 310 patients on levamisole alone after surgery for colon cancer, with a 95% band. Ticks mark patients last seen alive. Drawn until one in ten was still watched.</figcaption>
</figure>
{{% lectures/deeper %}}
For your own paper
<!--slot-->

One sentence to go with the figure:

> Of 310 patients, 161 died. Median survival
> was 5.9 years (95% confidence interval
> 4.1 to not reached), and 54% were alive
> at five years (48 to 59). Median
> follow-up (reverse Kaplan-Meier) was
> 6.5 years.

Add to the methods how the band was made (log-log) and where the plot was cut and
why.

The figure above needs no package beyond `ggplot2`: the fitted object holds the
times, the heights, the limits and the numbers at risk, and `summary(fit, times = 0:7)` gives the row under the axis. `plot(fit, mark.time = TRUE)` is the
quick look.

Check before it leaves your desk:

- The numbers at risk are there, at evenly spaced times.
- Each group can be told apart without colour.
- The axis is not stretched to make a gap look large. Pocock and colleagues
  recommend curves that go up, showing the share with the event. We draw
  survival, going down, and keep the whole scale from 0 to 100.
- Nothing is read into the wiggles of the tail.

{{% /lectures/deeper %}}

The doctor holds the finished figure, with the cliff past its right edge, and
asks once more about the eighth year.

The figure stops at 7.4 years because fewer than one patient in
ten was still watched there, you say. The 2
later deaths are reported in the text, and they took the estimate from
46 to 39 in 100.
Nothing in these data lies beyond the last step, and [After the Trial
Ends](/lectures/health-economics/survival/) shows what it takes to go further. As
for the eighth year, one patient of 9 died near the end of it,
and we cannot tell from that whether it is a dangerous year.

{{% lectures/code %}}

``` r
ggplot(whole[whole$t <= stop_at, ], aes(t, s)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#0f7981",
              alpha = 0.22) +
  geom_line(colour = "#0f7981", linewidth = 0.9) +
  geom_point(data = seen[seen$t <= stop_at, ], shape = 3,
             size = 1.6, colour = "#0f7981") +
  geom_text(data = watched(0:7), aes(t, -6, label = n)) +
  annotate("text", x = 0, y = 7, hjust = 0,
           label = "Number at risk:") +
  scale_x_continuous(breaks = 0:7) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     limits = c(-9, 101)) +
  labs(x = "Years since joining the trial", y = "Still alive (%)")
```

{{% /lectures/code %}}

[^1]: Moertel, C. G., Fleming, T. R., Macdonald, J. S., and others (1995).
    Fluorouracil plus levamisole as effective adjuvant therapy after resection of
    stage III colon carcinoma: a final report. *Annals of Internal Medicine*,
    122(5), 321-326. <https://doi.org/10.7326/0003-4819-122-5-199503010-00001>

[^2]: Nair, V. N. (1984). Confidence bands for survival functions with censored
    data: a comparative study. *Technometrics*, 26(3), 265-275.
    <https://doi.org/10.1080/00401706.1984.10487964>

[^3]: Hall, W. J., & Wellner, J. A. (1980). Confidence bands for a survival
    curve from censored data. *Biometrika*, 67(1), 133-143.
    <https://doi.org/10.1093/biomet/67.1.133>

[^4]: Schemper, M., & Smith, T. L. (1996). A note on quantifying follow-up
    in studies of failure time. *Controlled Clinical Trials*, 17(4), 343-346.
    <https://doi.org/10.1016/0197-2456(96)00075-x>

[^5]: Pocock, S. J., Clayton, T. C., & Altman, D. G. (2002). Survival plots
    of time-to-event outcomes in clinical trials: good practice and pitfalls.
    *The Lancet*, 359(9318), 1686-1689.
    <https://doi.org/10.1016/s0140-6736(02)08594-x>
