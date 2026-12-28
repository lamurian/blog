---
title: Counting Events, Not Patients
description: >-
  How big must a trial of survival be? We count the deaths it needs, turn them
  into patients and years, rehearse it on the computer, and see what is lost
  when a drug takes a year to work.
date: 2021-12-04T00:00:00.000Z
weight: 140
tags:
  - survival-analysis
  - study-design
  - r
math: true
aliases:
  - /lectures/survival/planning/
  - /lectures/survival/planning/slide/
params:
  kind: lecture
---


"Five hundred patients would be enough, surely," says the doctor, who wants to
run a trial of our own: a new drug against the usual care.

The statistician asks, "And how many of them will die while we watch?"

A cold question, and much hangs on it. A trial that is too small asks
people to take an untried drug and learns little from it. One that runs too long
may keep patients on the worse treatment.

## Three deaths among five hundred

Suppose 250 patients get the new drug and 250 the usual care. When we look,
three have died: one on the drug and two without it. The rest are alive. These
counts are invented.

"Half as many deaths," says the doctor. "Splendid."

The **hazard ratio** is the danger of dying at any moment on the drug, divided
by the danger without it. Here it is about 0.5, with plausible
values from 0.05 to 5.5
(a 95% confidence interval). The drug may remove almost all the danger, or
multiply it by five.

With 25 patients a group and the same three deaths, the answer would hardly
change. A comparison of two curves moves when somebody dies, as
[Two Curves, One Question](/lectures/survival-analysis/logrank/) counted. So a trial of
survival has two sizes, patients and deaths, and the second is the one that
answers. Where we wait for something else, such as a heart attack, we count
those: **events**.

{{% lectures/code %}}

``` r
deaths3 <- c(drug = 1, usual = 2) # invented, 250 patients each
ratio <- deaths3[["drug"]] / deaths3[["usual"]]
se <- sqrt(sum(1 / deaths3)) # of the log of the ratio
three <- ratio * exp(c(low = -1.96, high = 1.96) * se)
round(c(ratio = ratio, three), 2)
```

    ratio   low  high 
     0.50  0.05  5.51 

{{% /lectures/code %}}

## How many deaths narrow it enough?

<a href="#fig-narrow" class="quarto-xref">Figure 1</a> shows what more deaths buy. Say a trial finds a hazard ratio of
0.75, a quarter less danger on the drug.

<figure id="fig-narrow">
<img src="figures/fig-narrow-1.svg" alt="Five horizontal intervals around 0.75 on a log scale. With 3 deaths the interval runs from 0.08 to 7.2, with 30 from 0.37 to 1.5, with 190 from 0.56 to just about 1, and with 380 from 0.61 to 0.92, clear of 1." loading="lazy">
<figcaption>Figure 1: The same observed hazard ratio, 0.75, with more and more deaths behind it. Bars are approximate 95% confidence intervals; 1 means no difference.</figcaption>
</figure>

With 190 deaths the interval just clears 1. Is that enough? No. About half the
time luck makes a drug that truly gives 0.75 look weaker, and then the interval
covers 1.

The chance that a trial finds an effect that is really there is its
**power**. [How Sure, How Many?](/lectures/biostatistics/power/) builds that
idea. We ask, as is usual, for 80 in 100, and that means more
deaths.

{{% lectures/code %}}

``` r
library(ggplot2)
d <- c(3, 30, 100, 190, 380) # deaths, half in each group
bars <- data.frame(deaths = factor(d, rev(d)),
  low = 0.75 * exp(-1.96 * 2 / sqrt(d)),
  high = 0.75 * exp(1.96 * 2 / sqrt(d)))
ggplot(bars, aes(y = deaths)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = deaths),
               linewidth = 1.4, colour = "#0f7981") +
  geom_point(aes(x = 0.75), size = 3) +
  scale_x_log10(breaks = c(0.1, 0.3, 1, 3),
                labels = c("0.1", "0.3", "1", "3")) +
  labs(x = "Hazard ratio", y = "Deaths")
```

{{% /lectures/code %}}

## Count the deaths you need

Before the first patient, we settle three numbers.

- The effect worth finding: a hazard ratio of 0.75. This is a judgement about
  medicine.
- The risk of a false alarm, if the drug does nothing: 5 in 100.
- The power, if the drug does what we hope: 80 in 100.

David Schoenfeld showed how to get from these to a number of deaths.[^1]

{{% lectures/walkthrough id="1" %}}
How many deaths for a hazard ratio of 0.75?
<!--slot-->

1.  The false alarm risk and the power each have a number from the bell curve.
    Add them.

    1.960 + 0.842 = 2.802

2.  Square the sum and multiply by 4.

    4 × 2.802² = 31.40

3.  Take the natural logarithm of the ratio, which treats halving and doubling
    alike, and square it.

    ln 0.75 = −0.2877

    0.2877² = 0.08276

4.  Divide.

    31.40 / 0.08276 = 379.4

{{% lectures/result %}}

We need 380 deaths, both groups together.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$d = \frac{4\,(z_{\alpha/2} + z_{\beta})^2}{(\ln \mathrm{HR})^2}$$

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

The sum asks nothing about patients or years.

{{% lectures/keynumber %}}
380
<!--slot-->

deaths are needed to find a hazard ratio of 0.75 with a power of 80 in 100.

{{% /lectures/keynumber %}}

Halving the danger would need only 66 deaths, and a
hazard ratio of 0.85 needs 1,189. A trial built on a big hope may well
miss a drug that does less.

{{% lectures/deeper %}}
Where the formula comes from
<!--slot-->

With \(d\) events, a share \(p\) of patients on the drug and proportional
hazards, the log-rank statistic is roughly normal with variance 1 and mean

$$\ln \mathrm{HR} \, \sqrt{d \, p\,(1-p)}$$

The trial finds the effect when the statistic passes <span class="lc-nowrap">\(z_{\alpha/2} = 1.96\).</span>
To do so with power <span class="lc-nowrap">\(1 - \beta\),</span> the mean must lie \(z_\beta = 0.84\) further
out. Solving for \(d\) gives

$$d = \frac{(z_{\alpha/2} + z_{\beta})^2}{p\,(1-p)\,(\ln \mathrm{HR})^2}$$

and \(p = 1/2\) gives the 4. The same idea explains the three deaths: the log of
an observed hazard ratio has a standard error of roughly
<span class="lc-nowrap">\(\sqrt{1/d_1 + 1/d_0}\),</span> with \(d_1\) and \(d_0\) events in the two groups.
That is \(2/\sqrt{d}\) when they split evenly. A Cox model agrees, for 500
invented patients and for 50:

Giving the drug to two patients of every three costs
12.5% more
events. Freedman published tables of patient numbers for the log-rank
test.[^2] The approximation that goes by that name,
\((z_{\alpha/2}+z_\beta)^2 (1+\mathrm{HR})^2/(1-\mathrm{HR})^2\), gives
385 here, close to Schoenfeld's. A power of 90
in 100 takes about a third more deaths than 80. The formula assumes one hazard
ratio at all times, not too far from 1, and censoring that says nothing about
the outlook. Schoenfeld's paper also covers a model that holds other traits of
the patients.

{{% lectures/code %}}

``` r
library(survival)
# usual care dies at times 1 and 3, the drug group at time 2
three_deaths <- function(n) { # n patients in each group
  d <- data.frame(time = rep(4, 2 * n), died = 0,
                  drug = rep(c(0, 1), each = n))
  d$time[c(1, 2, n + 1)] <- c(1, 3, 2)
  d$died[c(1, 2, n + 1)] <- 1
  fit <- coxph(Surv(time, died) ~ drug, data = d)
  c(ratio = exp(coef(fit))[[1]], exp(confint(fit))[1, ])
}
round(rbind(`500 patients` = three_deaths(250),
            `50 patients` = three_deaths(25)), 2)
```

                 ratio 2.5 % 97.5 %
    500 patients  0.50  0.05   5.51
    50 patients   0.49  0.04   5.44

``` r
z <- qnorm(0.975) + qnorm(0.8)
other <- c(half_and_half = z^2 / (1/4 * log(0.75)^2),
           two_to_one = z^2 / (2/9 * log(0.75)^2),
           freedman = z^2 * (1.75 / 0.25)^2,
           power_90 = needed(0.75, power = 0.9))
round(other, 1)
```

    half_and_half    two_to_one      freedman      power_90 
            379.4         426.8         384.6         507.8 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

"Deaths, then," says the doctor. "I cannot order deaths from the pharmacy."

{{% lectures/code %}}

``` r
needed <- function(hr, power = 0.8, alpha = 0.05) {
  z <- qnorm(1 - alpha / 2) + qnorm(power)
  4 * z^2 / log(hr)^2 # half of the patients in each group
}
deaths <- ceiling(needed(0.75))
c(exact = needed(0.75), rounded_up = deaths)
```

         exact rounded_up 
      379.3517   380.0000 

``` r
sapply(c(half = 0.5, two_thirds = 2 / 3, ours = 0.75,
         small = 0.85), function(h) ceiling(needed(h)))
```

          half two_thirds       ours      small 
            66        191        380       1189 

{{% lectures/then %}}
Where the formula comes from
{{% /lectures/then %}}
{{% /lectures/code %}}

## From deaths to patients and years

We can say how many deaths to expect, given a guess of the danger without the
drug. We borrow it from real patients, those only watched after surgery in a
colon cancer trial of the 1980s:[^3] each year about 13 of every 100
still alive died.

We recruit over three years, then watch for three more.

{{% lectures/walkthrough id="2" %}}
How many patients give those deaths?
<!--slot-->

1.  Everybody is watched for the last three years. On average they also have half
    of the three years of recruiting.

    3 + 3 / 2 = 4.5 years

2.  With a danger of 0.13 a year, the share who have died by then is

    usual care: 0.44

3.  The drug would lower the danger to 0.0975 a year.

    drug: 0.36

4.  Half are in each group, so take the middle of the two shares.

    0.40

5.  Divide the deaths we need by the share who die.

    380 / 0.399 = 952

{{% lectures/result %}}

We need about 950 patients, before allowing for any lost to view.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{share dead by } t = 1 - e^{-\lambda t}$$

\(\lambda\) is the danger per year.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Say also that 1 in 100 drops out of view each year, and do the sum for each day
of joining: we get about 980. Call it 1,000, twice the doctor's number.

Would 500 not do, if we waited? <a href="#fig-deaths" class="quarto-xref">Figure 2</a> shows how the expected deaths pile
up.

<figure id="fig-deaths">
<img src="figures/fig-deaths-1.svg" alt="Three rising curves of expected deaths over 18 years, for trials of 500, 1,000 and 2,000 patients. The line at 380 deaths is reached after about 3.4 years with 2,000 patients, 5.9 years with 1,000 and 16 years with 500." loading="lazy">
<figcaption>Figure 2: Expected deaths in three sizes of trial. The dotted line is the 380 deaths needed. Computed from the planned dangers.</figcaption>
</figure>

With 1,000 patients the deaths arrive after about 6 years.
With 500 it takes about 16, by which time the usual care
may well have changed. More patients cost money. More years cost patience, and
lose people from the room.

{{% lectures/takeaway %}}

A trial of survival is sized in events. Patients and years are how you get
them.

{{% /lectures/takeaway %}}

The sums lean on guesses.

{{% lectures/deeper %}}
The share who die, with staggered entry and losses
<!--slot-->

Let patients join evenly over \(a\) years, be watched \(f\) years after the last
one joins, die at a constant rate \(\lambda\) and be lost at a constant rate
<span class="lc-nowrap">\(\eta\).</span> With <span class="lc-nowrap">\(s = \lambda + \eta\),</span> the chance that a patient is seen to die
is

$$\frac{\lambda}{s} \left[ 1 -
  \frac{e^{-s f} - e^{-s (a + f)}}{s\,a} \right]$$

Lachin and Foulkes extend such sums to uneven entry, to patients who stop their
treatment and to strata.[^4]

**The guesses.** In the colon trial only 6 of the
315 patients watched without treatment were lost before five
years; we planned for more. Its danger was not constant either. In the first
year 8 in 100
died, where a constant 0.13 a year says 12. A plan should
try several dangers, shapes and loss rates, and say which it used.
[The Shape of Danger](/lectures/survival-analysis/hazard/) shows how to look at a shape.

{{% lectures/code %}}

``` r
exact <- function(rate, a = 3, f = 3) {
  s <- rate + lost
  rate / s * (1 - (exp(-s * f) - exp(-s * (a + f))) / (s * a))
}
both <- (exact(usual) + exact(drug)) / 2
c(share = both, patients = deaths / both)
```

         share   patients 
      0.387904 979.623800 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(survival)
watched <- subset(colon, etype == 2 & rx == "Obs") # real
five <- summary(survfit(Surv(time / 365.25, status) ~ 1,
                        data = watched), times = 5)
danger <- -log(five$surv) / 5 # deaths per person-year
lost_early <- sum(watched$status == 0 &
                    watched$time < 5 * 365.25)
round(c(patients = nrow(watched), alive_at_5 = five$surv,
        danger = danger, lost_before_5 = lost_early), 3)
```

         patients    alive_at_5        danger lost_before_5 
          315.000         0.526         0.129         6.000 

``` r
usual <- 0.13          # planned danger per year, from colon
drug <- 0.75 * usual   # if the drug works as hoped
watch <- 3 + 3 / 2     # years watched, on average
share <- 1 - exp(-c(usual = usual, drug = drug) * watch)
round(c(share, both = mean(share)), 3)
```

    usual  drug  both 
    0.443 0.355 0.399 

``` r
deaths / mean(share)
```

    [1] 952.3187

``` r
lost <- 0.01 # planned: lost to view, per person-year
# chance of being seen to die within t years of joining
dies <- function(t, rate) {
  rate / (rate + lost) * (1 - exp(-(rate + lost) * t))
}
# deaths expected by year T, recruiting over three years
expected <- function(T, patients) sapply(T, function(now) {
  open <- min(now, 3)
  joined <- open * (seq_len(600) - 0.5) / 600
  p <- (dies(now - joined, usual) + dies(now - joined, drug)) / 2
  patients * open / 3 * mean(p)
})
sizes <- c(500, 1000, 2000)
years_for <- sapply(sizes, function(n) {
  uniroot(function(T) expected(T, n) - deaths, c(1, 40))$root
})
names(years_for) <- sizes
round(years_for, 1)
```

     500 1000 2000 
    16.0  5.9  3.4 

``` r
years <- seq(0.05, 18, 0.15)
labels <- c("2,000 patients", "1,000 patients", "500 patients")
piles <- data.frame(year = rep(years, 3),
  dead = c(expected(years, 2000), expected(years, 1000),
           expected(years, 500)),
  size = factor(rep(labels, each = length(years)), labels))
ggplot(piles, aes(year, dead, colour = size, linetype = size)) +
  geom_hline(yintercept = deaths, linetype = "dotted") +
  geom_line(linewidth = 1) +
  scale_colour_manual(
    values = c("#8a4b00", "#0f7981", "#161c26")) +
  scale_linetype_manual(values = c("solid", "longdash", "22")) +
  scale_x_continuous(breaks = seq(0, 18, 3)) +
  coord_cartesian(ylim = c(0, 800)) +
  labs(x = "Years since the trial opened", y = "Deaths so far",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top") +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE),
         linetype = guide_legend(nrow = 2, byrow = TRUE))
```

{{% lectures/then %}}
The share who die, with staggered entry and losses
{{% /lectures/then %}}
{{% /lectures/code %}}

## Rehearse it before you run it

A formula is an approximation. So we rehearse, as in
[Before the First Patient](/lectures/statistics/power/). The computer runs the
whole trial thousands of times. **These trials are simulated**: we set the
truth, and they say nothing about any real drug.

Each has 1,000 patients and is analysed at the 380th death with the
[log-rank test](/lectures/survival-analysis/logrank/).

If the drug works as hoped, the test finds it in 81
trials of 100, the 80 we asked for, give or take a point of luck. When the drug
does nothing, the test still raises an alarm, one way or the other, in
5 of 100, about the 5 we allowed.

The result is ready after about 5.9 years. In 95 trials
of 100 it comes between year 5.4 and year
6.3.

The doctor's 500 patients, analysed in year six, collect about
194 deaths and find the drug in only
52 trials of 100. A coin would do about as well.

{{% lectures/deeper %}}
Is the homemade test right, and how sure is a rehearsal?
<!--slot-->

The test above is written out so that thousands of runs take seconds. On one
simulated trial it must agree with the package, whose chi-squared is the square
of our <span class="lc-nowrap">\(z\).</span>

A rehearsal of \(R\) runs estimates a power \(P\) with a standard error of
<span class="lc-nowrap">\(\sqrt{P(1-P)/R}\).</span> With 4,000 runs and \(P\) near 0.8 that is
0.6 points in 100, so the 95% margin is
about 1.2 points. Quote no more decimals
than that.

To plan your own trial, change the lines of `trial()` that describe it: the
entry, the danger and its shape, the losses, the effect and the analysis.

{{% lectures/code %}}

``` r
set.seed(141)
one <- trial(keep = TRUE)
ours <- logrank(one$time, one$died, one$new)[["plain"]]
package <- survdiff(Surv(time, died) ~ new, data = one)$chisq
c(ours_squared = ours^2, survdiff = package)
```

    ours_squared     survdiff 
        3.670837     3.670837 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# log-rank z, below 0 when the drug group has fewer deaths;
# "late" weighs each death by the share already dead
logrank <- function(time, died, new) {
  o <- order(time) # no two times are equal
  died <- died[o]; new <- new[o]
  n <- length(time):1
  p <- (rev(cumsum(rev(new))) / n)[died] # share of room on drug
  x <- new[died] - p                     # seen minus expected
  w <- 1 - c(1, cumprod(1 - 1 / n[died]))[seq_along(p)]
  c(plain = sum(x) / sqrt(sum(p * (1 - p))),
    late = sum(w * x) / sqrt(sum(w^2 * p * (1 - p))))
}
# ONE SIMULATED TRIAL. hr: ratio in year one, and afterwards
trial <- function(hr = c(0.75, 0.75), patients = 1000,
                  at_deaths = 380, at_year = NULL,
                  danger = 0.13, keep = FALSE) {
  new <- rep(c(TRUE, FALSE), length.out = patients) # by lot
  entry <- runif(patients, 0, 3) # recruited over three years
  first <- danger * ifelse(new, hr[1], 1)
  after <- danger * ifelse(new, hr[2], 1)
  built <- rexp(patients) # built-up hazard at death
  death <- ifelse(built < first, built / first,
                  1 + (built - first) / after)
  gone <- rexp(patients, 0.01) # lost to view
  if (is.null(at_year)) {      # the date of the last death needed
    at_year <- sort((entry + death)[death < gone])[at_deaths]
  }
  i <- entry < at_year
  end <- pmin(gone, at_year - entry)[i]
  time <- pmin(death[i], end)
  died <- death[i] <= end
  if (keep) return(data.frame(time, died, new = new[i]))
  c(logrank(time, died, new[i]), deaths = sum(died),
    year = at_year, first_year = mean(time[died] < 1))
}
many <- function(runs, ...) {
  r <- sapply(seq_len(runs), function(i) trial(...))
  c(found = mean(r["plain", ] < -1.96),
    either = mean(abs(r["plain", ]) > 1.96),
    late = mean(r["late", ] < -1.96),
    deaths = mean(r["deaths", ]), year = median(r["year", ]),
    early = unname(quantile(r["year", ], 0.025)),
    last = unname(quantile(r["year", ], 0.975)),
    first_year = mean(r["first_year", ]))
}
```

``` r
set.seed(140)
runs <- 4000
plan <- many(runs) # the drug works as hoped
none <- many(runs, hr = c(1, 1)) # the drug does nothing
small <- many(runs, patients = 500, at_year = 6)
round(rbind(plan, none, small)[, c(1, 2, 4, 5)], 3)
```

          found either  deaths  year
    plan  0.807  0.807 379.907 5.879
    none  0.024  0.049 379.895 5.302
    small 0.523  0.523 193.873 6.000

{{% lectures/then %}}
Is the homemade test right, and how sure is a rehearsal?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The drug that needs a year

"And if the drug takes time to work?" asks the statistician. A delay of this
kind is a known worry with cancer drugs that act through the immune
system.[^5]

In a second invented truth the drug does **nothing for the first year** of each
patient's treatment, and then gives the hoped ratio of 0.75. <a href="#fig-late" class="quarto-xref">Figure 3</a> sets
both truths against usual care.

<figure id="fig-late">
<img src="figures/fig-late-1.svg" alt="Three survival curves over six years. Usual care ends at 46 percent. The drug that works from day one leaves it at once and ends at 56 percent. The drug that needs a year follows usual care for one year, then parts from it and ends at 54 percent." loading="lazy">
<figcaption>Figure 3: The share alive in our invented worlds. The drug that needs a year never catches up with the one that works at once.</figcaption>
</figure>

The trial still ends with 380 deaths, but its power has fallen to
46 in 100. To see why, sort the deaths by when they came
in each patient's follow-up.

{{% lectures/walkthrough id="3" %}}
What does a year of nothing cost?
<!--slot-->

1.  In the rehearsals, 32 of every 100 deaths came within a patient's
    first year. Then the drug did nothing: a log ratio of 0.

2.  The other 68 came later, with the full effect,
    ln 0.75 = −0.2877.

3.  The test adds all deaths together, so it sees roughly the average.

    0.68 × −0.2877 = −0.196

    a hazard ratio of about 0.82

4.  With 380 deaths, the test statistic then comes out around

    √380 / 2 × 0.196 = 1.91

{{% lectures/result %}}

That is just short of the 1.96 needed, so the trial succeeds about half the
time.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$z \approx \tfrac{1}{2}\sqrt{d}\;(1 - q)\,|\ln \mathrm{HR}|$$

\(q\) is the share of deaths that fall before the drug starts to work.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

What helps? We rehearse some repairs. One is a **late-weighted test**, which lets later
deaths count for more, as in
[Two Curves, One Question](/lectures/survival-analysis/logrank/).

{{% lectures/table %}}
<div class="table-scroll">

| Plan                          | Deaths | Years | Found, in 100 |
|:------------------------------|-------:|------:|--------------:|
| As planned                    |    380 |   5.7 |            46 |
| Late-weighted test            |    380 |   5.7 |            57 |
| Wait for 600 deaths           |    600 |  10.0 |            80 |
| 2,000 patients, to year 6     |    797 |   6.0 |            80 |
| 2,000 patients, to 380 deaths |    380 |   3.3 |            22 |

</div>
<!--slot-->
Simulated trials of a drug that needs a year, with 1,000 patients unless stated.
{{% /lectures/table %}}

The late-weighted test helps, if named before anyone sees the data. Had the
drug worked from day one, it would have done worse than the ordinary test. And
it gives early deaths so little say that it can pass a drug that causes more
deaths in the first year.

More deaths help most. Waiting for 600 restores the power, at
10 years. So does doubling the patients and watching to
year six.

The last row is a trap. With twice the patients and the same 380 deaths,
the deaths arrive sooner. More of them, 59 in 100,
fall in a patient's first year, when the drug does nothing, and the power
collapses.

{{% lectures/takeaway %}}

When an effect comes late, it matters when the deaths happen, not only how many
there are.

{{% /lectures/takeaway %}}

The rough sum holds up against the rehearsals.

{{% lectures/deeper %}}
The weights, the rough sum, and other ways a drug can behave
<!--slot-->

The late weight of a death at time \(t_i\) is <span class="lc-nowrap">\(1 - \hat S(t_i-)\),</span> the share of
all patients already dead just before. It is one member of the Harrington and
Fleming family, written out in
[Two Curves, One Question](/lectures/survival-analysis/logrank/). Zucker and Lakatos
studied weights for a lag that cannot be named exactly, which give up
comparatively little when there is none.[^6]

{{% lectures/table %}}
<div class="table-scroll">

| Invented truth                 | Ordinary | Late-weighted |
|:-------------------------------|---------:|--------------:|
| Does nothing                   |        2 |             2 |
| Works from day one             |       81 |            67 |
| Works after a year             |       46 |            57 |
| Works in year one only         |       24 |             4 |
| Harms in year one, helps later |       43 |            89 |

</div>
<!--slot-->
Simulated trials that found a benefit, of 100.
{{% /lectures/table %}}

With no effect, both tests find a "benefit" about 2 or 3 times in 100, half of
the 5, so a weight fixed beforehand raises no extra false alarms here. An effect
that fades is the reverse case, and the late weight nearly always misses it.

The last row warns of more. That drug raises the danger by 40% for a year and
lowers it by 40% afterwards. After one year 83 in 100
are alive on it, against 88 with usual care, and the
late-weighted test calls it a benefit 89 times in 100.
Weigh that before choosing such a test.

The share \(q\) is not a property of the drug. It depends on how fast patients
join and on when the analysis falls. So a plan that expects a delay should fix
both a number of events and a shortest follow-up. When hazards are not
proportional, report the curves and the months alive within a stated time, as in
[When the Ratio Changes](/lectures/survival-analysis/non-proportional/).

{{% lectures/code %}}

``` r
set.seed(144)
early <- many(2000, hr = c(0.6, 1)) # works in year one only
harm <- many(2000, hr = c(1.4, 0.6)) # harms first, helps later
alarm <- rbind(none, plan, late, early, harm)
round(100 * alarm[, c("found", "late")])
```

          found late
    none      2    2
    plan     81   67
    late     46   57
    early    24    4
    harm     43   89

``` r
# the rough sum against three rehearsals
guess <- function(d, q) {
  pnorm(sqrt(d) / 2 * (1 - q) * abs(log(0.75)) - 1.96)
}
both <- rbind(late, more, crowd)
round(100 * cbind(rough = guess(both[, "deaths"],
                                both[, "first_year"]),
                  rehearsed = both[, "found"]))
```

          rough rehearsed
    late     48        46
    more     80        80
    crowd    21        22

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
t <- seq(0, 6, 0.05)
late_drug <- usual * pmin(t, 1) + drug * pmax(t - 1, 0)
kinds <- c("Usual care", "Drug, from day one",
           "Drug, after one year")
curves <- data.frame(year = rep(t, 3),
  alive = 100 * exp(-c(usual * t, drug * t, late_drug)),
  kind = factor(rep(kinds, each = length(t)), kinds))
ggplot(curves, aes(year, alive, colour = kind,
                   linetype = kind)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(
    values = c("#8a4b00", "#0f7981", "#161c26")) +
  scale_linetype_manual(values = c("longdash", "solid", "22")) +
  scale_x_continuous(breaks = 0:6) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Years since joining", y = "Still alive (%)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top") +
  guides(colour = guide_legend(ncol = 1),
         linetype = guide_legend(ncol = 1))
```

``` r
set.seed(142)
late <- many(runs, hr = c(1, 0.75)) # nothing in year one
round(late[c("found", "deaths", "year", "first_year")], 3)
```

         found     deaths       year first_year 
         0.464    379.899      5.718      0.319 

``` r
set.seed(143)
more <- many(2000, hr = c(1, 0.75), at_deaths = 600)
crowd <- many(2000, hr = c(1, 0.75), patients = 2000)
crowd6 <- many(2000, hr = c(1, 0.75), patients = 2000,
               at_year = 6)
round(rbind(late, more, crowd, crowd6)[, c(1, 3, 4, 5, 8)], 3)
```

           found  late  deaths  year first_year
    late   0.464 0.567 379.899 5.718      0.319
    more   0.799 0.828 599.908 9.966      0.202
    crowd  0.222 0.382 379.824 3.285      0.586
    crowd6 0.803 0.891 796.912 6.000      0.305

{{% lectures/then %}}
The weights, the rough sum, and other ways a drug can behave
{{% /lectures/then %}}
{{% /lectures/code %}}

## Stop on a date, or on a count?

Patients in a new trial may live longer than those in old ones. Suppose only 9
in 100 die each year without the drug, not 13, and the drug works as hoped.
These trials are **simulated** too.

Stop in year six, come what may, and we hold about
289 deaths, with a power of
69 in 100. Stop at the 380th death, and the
power stays at 79, but the answer takes about
7.9 years. So a plan should say beforehand what
happens if the deaths come too slowly.

"Can we at least peek halfway?" asks the doctor. Each extra look is another
chance for a false alarm, so the bars are set in advance, as in [Looking Too
Often](/lectures/statistics/multiplicity/). Halfway can mean death
190. [May We Stop Now?](/lectures/bayesian-statistics/trials/) asks the same from
the Bayesian side.

{{% lectures/code %}}

``` r
set.seed(145)
by_date <- many(2000, danger = 0.09, at_year = 6)
by_count <- many(2000, danger = 0.09)
round(rbind(by_date, by_count)[, c(1, 4, 5, 6, 7)], 2)
```

             found deaths year early last
    by_date   0.69 289.36 6.00   6.0 6.00
    by_count  0.79 379.91 7.87   7.2 8.54

{{% /lectures/code %}}

## What the report owes the reader

An honest report answers six questions, each from this course.

1.  **From when, until what?** The event, the start of the clock and the end of
    watching ([When Does the Clock Start?](/lectures/survival-analysis/time-zero/)), and
    whether anybody entered late or was seen only at visits
    ([The People We Never Met](/lectures/survival-analysis/truncation/)).
2.  **How many, and how long?** Patients, events and those lost, by group, with
    curves and the numbers still in the room
    ([The Last Step of the Curve](/lectures/survival-analysis/curves/)).
3.  **How large?** The test named beforehand, then a size with its interval: a
    [hazard ratio](/lectures/survival-analysis/cox/),
    [months within a horizon](/lectures/survival-analysis/non-proportional/) or a
    [stretch of time](/lectures/survival-analysis/aft/).
4.  **Does the summary hold?** How the danger ran over time
    ([The Shape of Danger](/lectures/survival-analysis/hazard/)) and what the checks found
    ([What the Residuals Say](/lectures/survival-analysis/checks/)).
5.  **What else happened?** Treatment that
    [changed on the way](/lectures/survival-analysis/time-dependent/), other events that
    [got there first](/lectures/survival-analysis/multi-state/), events that
    [came back](/lectures/survival-analysis/recurrent/), counted beside who was still
    alive. A forecast for one patient needs
    [its own test](/lectures/survival-analysis/prediction/).
6.  **Was it run as planned?** The effect hoped for, the events needed, the
    assumptions behind them, any looks, and why the trial stopped. The CONSORT
    guideline for reporting trials asks for these.[^7]

Say also which ideas came after seeing the data.

## The plan on one page

The doctor wants it in writing:

> Chance assigns half the patients to the new drug and half to usual care. The
> clock starts at the draw and stops at death from any cause. To find a hazard
> ratio of 0.75, with a false alarm risk of 5% and a power of 80%, we need
> 380 deaths.
>
> We assume that without the drug 13 in 100 die each year, and that 1 in 100 is
> lost to view. We recruit 1,000 patients over three years and analyse at death
> 380, expected in year six, with the log-rank test. We report the hazard
> ratio and the months alive within five years.
>
> If the drug needs a year to work, this plan finds it only about half the time.

"So," says the doctor, "we can say who lives longer."

In this trial, yes, because chance makes the groups. Much of what a clinic knows
comes without a lottery. Those who took a medicine lived longer. Would
they have done so anyway? That is where the course on causal inference begins,
with [What If We Did?](/lectures/causal-inference/question/)

[^1]: Schoenfeld, D. A. (1983). Sample-size formula for the
    proportional-hazards regression model. *Biometrics*, 39(2), 499-503.
    <https://doi.org/10.2307/2531021>

[^2]: Freedman, L. S. (1982). Tables of the number of patients required
    in clinical trials using the logrank test. *Statistics in Medicine*, 1(2),
    121-129. <https://doi.org/10.1002/sim.4780010204>

[^3]: Moertel, C. G., et al. (1995). Fluorouracil plus levamisole as
    effective adjuvant therapy after resection of stage III colon carcinoma: a
    final report. *Annals of Internal Medicine*, 122(5), 321-326.
    <https://doi.org/10.7326/0003-4819-122-5-199503010-00001>

[^4]: Lachin, J. M., & Foulkes, M. A. (1986). Evaluation of sample size and
    power for analyses of survival with allowance for nonuniform patient entry,
    losses to follow-up, noncompliance, and stratification. *Biometrics*, 42(3),
    507-519. <https://doi.org/10.2307/2531201>

[^5]: Chen, T. T. (2013). Statistical issues and challenges in
    immuno-oncology. *Journal for ImmunoTherapy of Cancer*, 1, 18.
    <https://doi.org/10.1186/2051-1426-1-18>

[^6]: Zucker, D. M., & Lakatos, E. (1990). Weighted log rank type
    statistics for comparing survival curves when there is a time lag in the
    effectiveness of treatment. *Biometrika*, 77(4), 853-864.
    <https://doi.org/10.1093/biomet/77.4.853>

[^7]: Hopewell, S., et al. (2025). CONSORT 2025 statement: updated
    guideline for reporting randomised trials. *BMJ*, 389, e081123.
    <https://doi.org/10.1136/bmj-2024-081123>
