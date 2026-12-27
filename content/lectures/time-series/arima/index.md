---
title: Two Kinds of Memory
description: >-
  A bad month of dengue is followed by a bad month. For how long? How a series
  can remember as a fading echo or as a ripple that stops, how to tell the two
  apart, and how to build and check an ARIMA model.
date: 2021-04-24T00:00:00.000Z
weight: 40
tags:
  - time-series
  - arima
  - autocorrelation
  - dengue
  - simulation
  - r
math: true
params:
  kind: lecture
---


[The Drunkard's Walk](/lectures/time-series/stationarity/) ended on carbon
dioxide in the air. Differenced twice, it no longer wandered, and still it was
not pure noise. Its autocorrelation was −0.30 one month apart
and −0.42 twelve months apart.

Downstairs, the district health officer has a plainer version of the puzzle. "A
bad month of dengue is followed by a bad month," says the officer. "For how
long?"

[Autocorrelation](/lectures/time-series/order/), the correlation of a series
with its own earlier values, tells us *that* a series remembers. The officer
needs to know **how a series remembers**.

{{% lectures/code %}}

``` r
# the series the last chapter ended on
left_co2 <- diff(diff(co2, lag = 12))
r_co2 <- acf(left_co2, lag.max = 26, plot = FALSE)$acf[-1]
round(r_co2[c(1, 12)], 2)
```

    [1] -0.30 -0.42

{{% /lectures/code %}}

## An echo or a ripple

Shout in a stairwell. The sound comes back weaker, then weaker again, each echo
made from the one before. Now close a clinic for one stormy afternoon. Some
patients come the next day instead, and the day after that nothing of the storm
is left. One surprise, two ways of being remembered.

A monthly series can do either. Each month brings something that the past could
not foresee, a **surprise**. In an **echo**, this month keeps a share of how far
last month stood from its usual level, whatever put it there. In a **ripple**,
this month feels a share of last month's surprise, and of nothing else.

{{% lectures/walkthrough id="1" %}}
What is left of one surprise?
<!--slot-->

1.  A made-up clinic has 10 visits more than expected in one month, and
    no surprise after that. Both memories use a share of 0.8.

2.  The echo keeps 0.8 of last month's excess, month after month.

    10.0, 8.0, 6.4, 5.1, 4.1

3.  The ripple passes on 0.8 of last month's surprise, and after one
    month there is none.

    10, 8, 0, 0, 0

{{% lectures/result %}}

Four months later the echo still holds 4.1 extra visits.
The ripple holds none.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
push <- 10
share <- 0.8
echo_left <- push * share^(0:4) # a share of what was there
ripple_left <- c(push, share * push, 0, 0, 0) # of the surprise
rbind(echo = round(echo_left, 1), ripple = ripple_left)
```

           [,1] [,2] [,3] [,4] [,5]
    echo     10    8  6.4  5.1  4.1
    ripple   10    8  0.0  0.0  0.0

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Statisticians call the echo **autoregressive** memory (AR), because the series
is predicted from its own past, and the ripple **moving average** memory (MA), a
poor name for a sum of recent surprises. Either may reach back more than one
month. How can we tell
which memory a real series has?

## Each memory leaves a fingerprint

We practise where the answer is known. A computer makes two **simulated** series
of 200 months from the same surprises, one with an echo of 0.8 and one with a
ripple of 0.8 that lasts one month.

The echo's autocorrelations fade: 0.80 one month apart,
0.65 two months apart, then 0.53. The ripple's
stop: 0.48, then 0.01 and
0.00. Months two apart share no surprise.

In the echo, is there a direct link across two months, or only one handed on by
the month between? You may resemble your grandmother mostly because your mother
does. The link between months some distance apart, once the months between are
allowed for, is the **partial autocorrelation**.

{{% lectures/walkthrough id="2" %}}
Does the month before last add anything?
<!--slot-->

1.  A link handed on twice is multiplied by itself. One month apart the echo
    series has 0.7990, so the month between hands on this much.

    0.7990 × 0.7990 = 0.6384

2.  Two months apart it has 0.6547. Divide what is left over by
    the share still open.

    (0.6547 − 0.6384) /
    (1 − 0.6384) = 0.045

3.  Do the same for the ripple, with 0.482 and
    0.006.

    (0.006 − 0.232) /
    (1 − 0.232) = −0.29

{{% lectures/result %}}

In the echo the month before last adds almost nothing. In the ripple it has a
partial link of −0.29.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\phi_{22} = \frac{r_2 - r_1^2}{1 - r_1^2}$$

\(r_1\) and \(r_2\) are the autocorrelations one and two steps apart, and
\(\phi_{22}\) is the partial autocorrelation two steps apart.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
partial_two <- function(x) {
  r <- ac(x, 2)
  (r[2] - r[1]^2) / (1 - r[1]^2)
}
round(c(echo = partial_two(echo),
        ripple = partial_two(ripple)), 3)
```

      echo ripple 
     0.045 -0.295 

``` r
round(c(pc(echo, 2)[2], pc(ripple, 2)[2]), 3) # ready made
```

    [1]  0.045 -0.295

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-prints" class="quarto-xref">Figure 1</a> sets the fingerprints side by side.

<figure id="fig-prints">
<img src="figures/fig-prints-1.svg" alt="Four small bar charts over 1 to 8 months apart. Echo, autocorrelation: bars fading steadily from 0.80. Echo, partial: one tall bar, the rest near zero. Ripple, autocorrelation: one bar at 0.48, the rest near zero. Ripple, partial: bars that alternate above and below zero and shrink." loading="lazy">
<figcaption>Figure 1: Simulated. The echo fades in one and stops in the other. The ripple does the reverse. Dashed lines: how far chance usually goes.</figcaption>
</figure>
{{% lectures/table %}}
<div class="table-scroll">

| Memory           | Autocorrelation | Partial       |
|------------------|-----------------|---------------|
| Echo, 2 months   | fades           | stops after 2 |
| Ripple, 2 months | stops after 2   | fades         |
| Both at once     | fades           | fades         |

</div>
<!--slot-->
What to look for. The same holds for 1 month or 3.
{{% /lectures/table %}}
{{% lectures/takeaway %}}

An echo passes on where the series stood. A ripple passes on only the surprise,
and then it stops.

{{% /lectures/takeaway %}}

Pure noise, too, sends about one bar in twenty past the dashed lines.

{{% lectures/deeper %}}
Echo and ripple written out, and the truth recovered
<!--slot-->

Write \(y_t\) for the value in month <span class="lc-nowrap">\(t\),</span> measured from its usual level, and
\(e_t\) for the surprise: **white noise**, with mean 0 and no memory. An
autoregression of order \(p\) and a moving average of order \(q\) are

$$y_t = \phi_1 y_{t-1} + \dots + \phi_p y_{t-p} + e_t$$

$$y_t = e_t + \theta_1 e_{t-1} + \dots + \theta_q e_{t-q}$$

With one step, the echo has autocorrelation <span class="lc-nowrap">\(\rho_k = \phi^k\).</span> The ripple has

$$\rho_1 = \frac{\theta}{1 + \theta^2}$$

and nothing beyond. So a ripple of one month can never reach more than 0.5,
however strong it is. Here \(0.8 / 1.64\) is 0.49.

An echo must fade to be **stationary** (level, spread and memory that do not
change with time): with one step, <span class="lc-nowrap">\(|\phi| < 1\).</span> A ripple is always
stationary. We also ask that <span class="lc-nowrap">\(|\theta| < 1\),</span> so that each surprise can be
worked out from the past (**invertibility**). Without it two values of
<span class="lc-nowrap">\(\theta\),</span> here 0.8 and 1.25, give the same fingerprint.

The partial autocorrelation \(k\) steps apart is the last coefficient of an
autoregression of order <span class="lc-nowrap">\(k\).</span> Software computes all of them from the
autocorrelations in one recursion.

A method should find a truth that we built in. We ask `arima` for the model that
made each series.

It estimates 0.80 for the echo (95% confidence
interval 0.71 to
0.88) and
0.81 for the ripple
(0.70 to
0.93). Both intervals hold 0.8.

A series can echo and ripple at once, an ARMA model. Then neither fingerprint
stops, and reading the order off a picture becomes guesswork. That is one reason
for the score further down.[^1]

{{% lectures/code %}}

``` r
found_echo <- arima(echo, order = c(1, 0, 0))
found_ripple <- arima(ripple, order = c(0, 0, 1))
rbind(echo = confint(found_echo)["ar1", ],
      ripple = confint(found_ripple)["ma1", ])
```

               2.5 %    97.5 %
    echo   0.7134562 0.8781450
    ripple 0.6999795 0.9255631

``` r
c(coef(found_echo)["ar1"], coef(found_ripple)["ma1"])
```

          ar1       ma1 
    0.7958006 0.8127713 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
n <- 200
e <- rnorm(n + 1) # the surprises
echo <- as.vector(stats::filter(e, 0.8, "recursive"))[-1]
ripple <- e[-1] + 0.8 * e[-(n + 1)]
ac <- function(x, k = 8) acf(x, k, plot = FALSE)$acf[-1]
pc <- function(x, k = 8) as.vector(pacf(x, k, plot = FALSE)$acf)
round(rbind(echo = ac(echo, 4), ripple = ac(ripple, 4)), 2)
```

           [,1] [,2] [,3] [,4]
    echo   0.80 0.65 0.53 0.44
    ripple 0.48 0.01 0.00 0.00

{{% lectures/then %}}
Does the month before last add anything?
{{% /lectures/then %}}

``` r
library(ggplot2)
panels <- c("Echo: plain", "Echo: partial",
            "Ripple: plain", "Ripple: partial")
prints <- data.frame(
  apart = rep(1:8, 4),
  r = c(ac(echo), pc(echo), ac(ripple), pc(ripple)),
  panel = factor(rep(panels, each = 8), levels = panels))
ggplot(prints, aes(apart, r)) +
  geom_col(width = 0.6, fill = "#0f7981", colour = NA) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_hline(yintercept = c(-2, 2) / sqrt(n),
             linetype = "dashed", linewidth = 0.4) +
  facet_wrap(~panel, ncol = 2) +
  scale_x_continuous(breaks = c(1, 4, 8)) +
  labs(x = "Months apart", y = NULL)
```

{{% lectures/then %}}
Echo and ripple written out, and the truth recovered
{{% /lectures/then %}}
{{% /lectures/code %}}

## The air remembers a month and a year

<a href="#fig-air" class="quarto-xref">Figure 2</a> shows both fingerprints of the carbon dioxide left over.[^2]

<figure id="fig-air">
<img src="figures/fig-air-1.svg" alt="Two bar charts over 1 to 26 months apart. In the autocorrelation, a clear bar below zero at 1 month and a taller one at 12, small bars above zero at 9 and 11, and little else. In the partial autocorrelation, bars below zero at 1, 3, 12 and 24 months, shrinking from year to year." loading="lazy">
<figcaption>Figure 2: Carbon dioxide, differenced twice. The autocorrelation has two clear bars, 1 and 12 months apart (−0.30 and −0.42).</figcaption>
</figure>

Apart from a few small bars, the upper panel stops and the lower one fades,
month by month and again year by year. That is a ripple, or rather two: one
lasting a month and one lasting a year.

A model with just these two ripples takes back 0.35 of last month's
surprise and 0.85 of the one a year earlier. It predicts bars of
−0.31 at one month, −0.49 at twelve and,
where the two ripples cross at eleven, 0.15. The data show
−0.30, −0.42 and 0.15.

So what is left of the carbon dioxide remembers for one month, and again one
year later, as a ripple. The level itself wanders like the drunkard and never
forgets a step. Does dengue remember the same way?

{{% lectures/code %}}

``` r
kinds <- c("Autocorrelation", "Partial autocorrelation")
air <- data.frame(apart = rep(1:26, 2),
  r = c(r_co2, pc(left_co2, 26)),
  panel = factor(rep(kinds, each = 26), levels = kinds))
air$year <- ifelse(air$apart %in% c(1, 12, 24), "at", "other")
ggplot(air, aes(apart, r, fill = year)) +
  geom_col(width = 0.7, colour = NA) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_hline(yintercept = c(-2, 2) / sqrt(length(left_co2)),
             linetype = "dashed", linewidth = 0.4) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981"),
                    guide = "none") +
  facet_wrap(~panel, ncol = 1) +
  scale_x_continuous(breaks = c(1, 6, 12, 18, 24)) +
  labs(x = "Months apart", y = NULL)
```

``` r
air_fit <- arima(co2, order = c(0, 1, 1),
  seasonal = list(order = c(0, 1, 1), period = 12))
round(coef(air_fit), 2)
```

      ma1  sma1 
    -0.35 -0.85 

``` r
# the fingerprint that two such ripples should leave
th <- coef(air_fit)[["ma1"]]
big <- coef(air_fit)[["sma1"]]
two_ripples <- ARMAacf(ma = c(th, rep(0, 10), big, th * big),
  lag.max = 13)[-1]
round(two_ripples[c(1, 11, 12, 13)], 2)
```

        1    11    12    13 
    -0.31  0.15 -0.49  0.15 

{{% /lectures/code %}}

## Dengue echoes for two months

These are real reports of dengue in Indonesia, each month from 2015 to 2024,
all provinces added up.[^3] As in
[Same as Last Year?](/lectures/statistics/time/), we take logarithms, so that
equal ratios count as equal steps.

February 2016 and September 2020 are blank in the file. For the pictures we fill
each halfway between its neighbours, and one month apart the autocorrelation is
then 0.87. ([Shuffle the Months](/lectures/time-series/order/) found
0.77, on the counts
themselves.) The models will get the blanks as blanks.

Much of that memory is the season. So, as with the air, we compare each month
with the same month a year earlier (<a href="#fig-yearly" class="quarto-xref">Figure 3</a>).

<figure id="fig-yearly">
<img src="figures/fig-yearly-1.svg" alt="A line from 2016 to 2024 around a dashed line at one. It makes long smooth swings, from a low of 0.23 times in 2017 to a high of 4.7 times in 2024, and keeps coming back." loading="lazy">
<figcaption>Figure 3: Each month’s cases, as a multiple of the same month a year earlier. Log scale.</figcaption>
</figure>

The line swings widely and keeps coming back to 1. <a href="#fig-finger" class="quarto-xref">Figure 4</a> has its
fingerprints, with dots from a model not yet chosen.

<figure id="fig-finger">
<img src="figures/fig-finger-1.svg" alt="Two bar charts over 1 to 26 months apart. Autocorrelation: fading smoothly from 0.93 to zero at eight months, then below zero for over a year. Partial autocorrelation: a bar near 0.93, one near 0.51 below zero, then small bars, with one at 14 months below zero. Dots follow the bars closely up to about a year, and less well just after." loading="lazy">
<figcaption>Figure 4: Year-on-year change in dengue. Bars: the data. Dots: what the chosen model would leave.</figcaption>
</figure>

The autocorrelation fades smoothly. The partial one has two large bars,
0.93 and −0.51, and then mostly small ones.
By the table, that is an echo looking back two months. The long dip after a year
hints at a ripple of a year as well. Reading pictures takes practice. Can a
score decide?

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
monthly <- as.vector(tapply(dengue$cases,
  list(dengue$month, dengue$year), sum))
y <- log(monthly)
gap <- which(is.na(y))
filled <- y # for the pictures only
filled[gap] <- (y[gap - 1] + y[gap + 1]) / 2
yearly <- diff(filled, lag = 12)
round(acf(filled, plot = FALSE)$acf[2], 2)
```

    [1] 0.87

``` r
round(exp(range(yearly)), 2)
```

    [1] 0.23 4.75

``` r
change <- data.frame(year = 2016 + (seq_along(yearly) - 1) / 12,
                     times = exp(yearly))
ggplot(change, aes(year, times)) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 0.8) +
  scale_y_log10(breaks = c(0.25, 0.5, 1, 2, 4),
                labels = c("0.25", "0.5", "1", "2", "4")) +
  scale_x_continuous(breaks = seq(2016, 2024, 2)) +
  labs(x = NULL, y = "Times a year before")
```

``` r
shape <- function(p, q, P = 0) {
  # where the search begins (see "Going deeper")
  start <- c(if (p > 0) c(0.5, rep(0, p - 1)),
             rep(0, q + P), -0.5)
  arima(y, order = c(p, 0, q), init = start,
    seasonal = list(order = c(P, 1, 1), period = 12),
    optim.control = list(maxit = 1000))
}
fit <- shape(2, 0) # an echo of two months, a yearly ripple
round(coef(fit), 3)
```

       ar1    ar2   sma1 
     1.365 -0.455 -0.771 

``` r
ar <- coef(fit)[c("ar1", "ar2")]
ma <- c(rep(0, 11), coef(fit)[["sma1"]]) # a ripple at 12
finger <- data.frame(apart = rep(1:26, 2),
  r = c(ac(yearly, 26), pc(yearly, 26)),
  model = c(ARMAacf(ar, ma, 26)[-1],
            ARMAacf(ar, ma, 26, pacf = TRUE)),
  panel = factor(rep(kinds, each = 26), levels = kinds))
ggplot(finger, aes(apart, r)) +
  geom_col(width = 0.7, fill = "#0f7981", colour = NA) +
  geom_point(aes(y = model), colour = "#8a4b00", size = 1.8) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_hline(yintercept = c(-2, 2) / sqrt(length(yearly)),
             linetype = "dashed", linewidth = 0.4) +
  facet_wrap(~panel, ncol = 1) +
  scale_x_continuous(breaks = c(1, 6, 12, 18, 24)) +
  labs(x = "Months apart", y = NULL)
```

{{% /lectures/code %}}

## Six numbers, and a score to choose them

Models built from echoes, ripples and differences are called **ARIMA**:
autoregressive, integrated, moving average. "Integrated" means that the model
works on differences and adds them up again. Three numbers describe steps of a
month and three steps of a year.

{{% lectures/table %}}
<div class="table-scroll">

| Letter | Counts              | Dengue |
|--------|---------------------|--------|
| p      | echo, months back   | 2      |
| d      | monthly differences | 0      |
| q      | ripple, months      | 0      |
| P      | echo, years back    | 0      |
| D      | yearly differences  | 1      |
| Q      | ripple, years       | 1      |

</div>
<!--slot-->
Our model, written ARIMA(2,0,0)(0,1,1) with a period of 12.
{{% /lectures/table %}}

More memory always fits the past a little better, so a score must charge for
each extra number. **AICc** measures how badly a model fits and adds that
charge.[^4] Lower is better. It can only compare models that take the same
differences. All those below compare each month with a year before.

{{% lectures/table id="tbl-aicc" %}}

<div class="table-scroll">

| Memory              | Numbers fitted | Points behind |
|:--------------------|---------------:|--------------:|
| Echo 2              |              3 |           0.0 |
| Echo 2, yearly echo |              4 |           0.8 |
| Echo 3              |              4 |           2.2 |
| Echo 1, ripple 1    |              3 |           4.2 |
| Echo 1              |              2 |          19.8 |
| Ripple 3            |              4 |          42.2 |

</div>

<!--slot-->
Table 1: Six candidates. Each also has a ripple at one year.
{{% /lectures/table %}}

The score agrees with the eye: an echo of two months and a ripple of a year
come first (<a href="#tbl-aicc" class="quarto-xref">Table 1</a>). The runner-up is only
0.8 points behind, too close to call, so
we keep the smaller. The model of Same as Last Year?, an echo of one month, is
20 points behind. A score on the past is not a test on
months the model has never seen. That race
[is run there](/lectures/statistics/time/).

{{% lectures/deeper %}}
The score, the differences, and two traps with blank months
<!--slot-->

With \(L\) the likelihood (how probable the model makes the data), \(k\) the
number of fitted quantities including the noise variance, and \(n\) the number
of months used,

$$\text{AIC} = -2 \log L + 2k$$

$$\text{AICc} = \text{AIC} + \frac{2k(k+1)}{n - k - 1}$$

The second term matters when \(n\) is small for the size of the model. Here
\(n\) is 106: 120 months, less 12 used up by the yearly difference and
2 blanks.

**Choosing d and D** comes first, by plot and fingerprint, with as few as will
do. We took \(D = 1\) for the season and \(d = 0\) because the year-on-year
change keeps coming back. That is a judgement. Ten years cannot settle
[walk or slow return](/lectures/time-series/stationarity/), and the section on
forecasts shows what the other choice would do.

**Blank months.** `arima` accepts them. It carries its expectation across the
gap, with more doubt, and lets the next month correct it. No value is made up.
Differencing by hand first would be worse: each blank would spoil two
year-on-year changes.

Here filling would have changed little.

**A search that stops in the wrong place.** With blanks, `arima` finds its
numbers by a search that starts from zero. For our model that search goes
astray.

No warning appears, and the report says that the search finished. Yet the fit
is far worse than the one found from a better start, and on its score the model
would have been thrown out, 38 points behind.
Its two echo numbers, 1.88 and
−1.00, describe an echo that hardly fades, a sign of
trouble. So start the search in more than one place, and keep the fit with the
highest likelihood.

{{% lectures/code %}}

``` r
sum(is.na(y))            # blank months
```

    [1] 2

``` r
sum(is.na(diff(y, 12)))  # blank yearly changes
```

    [1] 4

``` r
round(rbind(blank = coef(fit), filled = coef(arima(filled,
  c(2, 0, 0), list(order = c(0, 1, 1), period = 12)))), 2)
```

            ar1   ar2  sma1
    blank  1.37 -0.45 -0.77
    filled 1.35 -0.44 -0.78

``` r
plain <- arima(y, order = c(2, 0, 0),
  seasonal = list(order = c(0, 1, 1), period = 12),
  optim.control = list(maxit = 1000))
round(rbind(plain = coef(plain), started = coef(fit)), 2)
```

             ar1   ar2  sma1
    plain   1.88 -1.00 -0.69
    started 1.37 -0.45 -0.77

``` r
round(c(plain = plain$loglik, started = fit$loglik), 1)
```

      plain started 
        1.6    20.7 

``` r
plain$code # 0: it believes it has finished
```

    [1] 0

``` r
round(aicc(plain) - min(scores), 1)
```

    [1] 38.1

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
aicc <- function(f) {
  k <- length(coef(f)) + 1 # the coefficients and the noise
  AIC(f) + 2 * k * (k + 1) / (f$nobs - k - 1)
}
cands <- list("Echo 2" = shape(2, 0),
  "Echo 2, yearly echo" = shape(2, 0, P = 1),
  "Echo 3" = shape(3, 0),
  "Echo 1, ripple 1" = shape(1, 1),
  "Echo 1" = shape(1, 0),
  "Ripple 3" = shape(0, 3))
scores <- sapply(cands, aicc)
behind <- scores - min(scores)
round(behind, 1)
```

                 Echo 2 Echo 2, yearly echo              Echo 3    Echo 1, ripple 1 
                    0.0                 0.8                 2.2                 4.2 
                 Echo 1            Ripple 3 
                   19.8                42.2 

{{% lectures/then %}}
The score, the differences, and two traps with blank months
{{% /lectures/then %}}
{{% /lectures/code %}}

## What is left should be noise

A model that has caught the memory leaves only surprises behind, the
**residuals**.

In our model, leftovers one month apart have an autocorrelation of
0.02. The **Ljung-Box test** adds up their squared
autocorrelations over two years, taking for granted that the surprises keep the
same spread (here they do so only roughly).[^5] If they were pure noise, a total at least this large would
turn up about 86 times in 100
(p = 0.86). So we see no memory left, which does not prove
that there is none.

The echo of one month fails. Its leftovers still correlate at
0.39 one month apart, and noise
would give such a total only about
6 times in 1,000.

{{% lectures/deeper %}}
The leftover test, and what it takes for granted
<!--slot-->

With \(n\) residuals and \(r_k\) their autocorrelation \(k\) months apart,

$$Q = n (n + 2) \sum_{k=1}^{h} \frac{r_k^2}{n - k}$$

If the residuals are noise, \(Q\) behaves about like a chi-square with \(h\)
degrees of freedom, less one for each echo or ripple number fitted. We took
<span class="lc-nowrap">\(h = 24\),</span> two seasons.

<figure id="fig-resid">
<img src="figures/fig-resid-1.svg" alt="Two bar charts over 1 to 24 months apart. Echo of two months: all bars small, scattered around zero. Echo of one month: a tall bar above zero at one month, the rest small." loading="lazy">
<figcaption>Figure 5: Autocorrelation of the leftovers of two models.</figcaption>
</figure>

The test takes for granted that the spread of the surprises stays the same. It
does not quite.

The leftovers scatter 3 times as widely in
2021 as in 2024. A forecast
range built on one spread for all years will be too narrow in restless years
and too wide in calm ones. Also look at the residuals against time, and at
their largest values, before you trust a passed test.

{{% lectures/code %}}

``` r
u <- sapply(cands[c("Echo 2", "Echo 1")], function(f) {
  acf(residuals(f)[-(1:12)], 24, na.action = na.pass,
      plot = FALSE)$acf[-1]
})
two_fits <- c("Echo of 2 months", "Echo of 1 month")
left <- data.frame(apart = rep(1:24, 2), r = c(u),
  model = factor(rep(two_fits, each = 24), levels = two_fits))
ggplot(left, aes(apart, r)) +
  geom_col(width = 0.7, fill = "#0f7981", colour = NA) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_hline(yintercept = c(-2, 2) / sqrt(108),
             linetype = "dashed", linewidth = 0.4) +
  facet_wrap(~model, ncol = 1) +
  scale_x_continuous(breaks = c(1, 6, 12, 18, 24)) +
  labs(x = "Months apart", y = "Autocorrelation")
```

``` r
year <- rep(2015:2024, each = 12)
spread <- tapply(residuals(fit)[-(1:12)], year[-(1:12)], sd,
  na.rm = TRUE)
round(spread, 2)
```

    2016 2017 2018 2019 2020 2021 2022 2023 2024 
    0.12 0.17 0.19 0.22 0.17 0.28 0.22 0.16 0.09 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
check <- function(f) {
  u <- residuals(f)[-(1:12)] # the first year only starts it off
  test <- Box.test(u, lag = 24, type = "Ljung-Box",
    fitdf = length(coef(f)))
  c(one_month = acf(u, na.action = na.pass, plot = FALSE)$acf[2],
    p = test$p.value)
}
round(sapply(cands[c("Echo 2", "Echo 1")], check), 3)
```

              Echo 2 Echo 1
    one_month  0.020  0.388
    p          0.856  0.006

{{% lectures/then %}}
The leftover test, and what it takes for granted
{{% /lectures/then %}}
{{% /lectures/code %}}

## So, for how long?

Suppose one month comes in higher than the model expected, and nothing
surprising follows. How much higher are the forecasts of later months?

{{% lectures/walkthrough id="3" %}}
What becomes of one bad month of dengue?
<!--slot-->

1.  Call the surprise 100, on the scale of ratios. The model takes
    1.365 of last month's excess and −0.455 of the month before.

2.  One month later only the surprise itself lies behind.

    1.365 × 100 = 136.5

3.  Two months later the last two months both count.

    1.365 × 136.5 − 0.455 × 100 =
    141

4.  And three months later.

    1.365 × 141 − 0.455 × 136.5 =
    130

{{% lectures/result %}}

The excess grows before it fades. If the surprise was 1.5 times the expected
cases, the forecast two months on is 1.8 times what it
would have been.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{times} = 1.5^{\,\text{excess} / 100}$$

The model works on logarithms, so an excess of 141 means
\(1.5^{1.41}\) times.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

It is as if the model kept most of the gap to last year and added part of its
latest change, so a new gap opens a little further. <a href="#fig-bad" class="quarto-xref">Figure 6</a> follows it.

<figure id="fig-bad">
<img src="figures/fig-bad-1.svg" alt="A line that starts at 100, rises to 141 two months later, falls to half by about 9 months and to 27 at eleven months, then shows a small second hump after a year and ever smaller ones after two and three." loading="lazy">
<figcaption>Figure 6: What one surprise of 100 adds to the forecasts of later months, according to the model.</figcaption>
</figure>
{{% lectures/keynumber %}}
9
<!--slot-->

months after a surprise, less than half of it is left in the forecast. Plausible
values run from about 6 to 33 months (an
approximate 90% interval), and a few reach several years.

{{% /lectures/keynumber %}}

Ten years of data leave that range wide. The second hump, a year on, is the yearly
ripple. About 29 of the 100 is still there two years later, because
the model takes part of any surprise into what it calls usual for that time of
year.

For the officer: after a bad month, plan for several months above what you would
otherwise expect. This describes how past reports hang together. It does not show
that one month's cases cause the next, and the model knows nothing of rain,
mosquitoes or control work. Where does its forecast go in the end?

{{% lectures/code %}}

``` r
after <- function(co, months = 36) {
  w <- ARMAtoMA(ar = co[1:2], ma = c(rep(0, 11), co[3]), months)
  x <- c(1, w) # effect on the change over a year
  for (h in 13:length(x)) x[h] <- x[h] + x[h - 12]
  x # effect on the level itself, month 0 onwards
}
lasting <- after(coef(fit))
round(100 * lasting[1:13])
```

     [1] 100 137 141 130 114  96  80  65  52  42  34  27  44

``` r
wake <- data.frame(later = 0:36, size = 100 * lasting)
ggplot(wake, aes(later, size)) +
  geom_hline(yintercept = c(0, 50), linewidth = 0.4,
             linetype = c("solid", "dashed")) +
  geom_line(colour = "#0f7981", linewidth = 0.9) +
  geom_point(data = wake[c(1, 3, 13, 25, 37), ], size = 2.4) +
  scale_x_continuous(breaks = seq(0, 36, 6)) +
  labs(x = "Months after the surprise", y = "Added excess")
```

``` r
set.seed(5) # coefficients as uncertain as the fit says
draws <- MASS::mvrnorm(10000, coef(fit), fit$var.coef)
fades <- apply(draws, 1, function(v) {
  all(Mod(polyroot(c(1, -v[1:2]))) > 1) && abs(v[3]) <= 1
})
halves <- apply(draws[fades, ], 1, function(v) {
  x <- after(v, 240)
  which(x < 0.5 & seq_along(x) > 3)[1] - 1
})
halves[is.na(halves)] <- Inf # not halved in twenty years
range90 <- quantile(halves, c(0.05, 0.95))
range90
```

     5% 95% 
      6  33 

{{% /lectures/code %}}

## Some forecasts come home, others do not

In **simulation** again, three series get the same surprises, the last one large.
Each is then forecast with no further surprises.

<figure id="fig-home">
<img src="figures/fig-home-1.svg" alt="Three line charts of 40 past months and 12 forecast months. Echo: after the last high point the forecast glides back down towards the usual level. Ripple: the forecast stays up for one month and then lies on the usual level. Random walk: the forecast is a flat line at the height of the last value." loading="lazy">
<figcaption>Figure 7: Simulated. Solid: the past. Dashed: the forecast. The dotted line is the usual level.</figcaption>
</figure>

In <a href="#fig-home" class="quarto-xref">Figure 7</a> the echo returns to its usual level by degrees, the ripple is home
after one month, and the walk stays where it last stood.

For dengue there is a choice. Our model expects the gap to last year to close.
The best model with a month-to-month difference keeps it. <a href="#fig-ahead" class="quarto-xref">Figure 8</a> asks both
for three years.

<figure id="fig-ahead">
<img src="figures/fig-ahead-1.svg" alt="Two panels from 2021 to 2027. In the upper one, the chosen model, the forecast falls back from the high of 2024 and then repeats a yearly shape, with a band that soon stops widening much. In the lower one, with one more difference, the forecast stays high and drifts upwards, to about 38,500 in January 2027, with a band that keeps widening." loading="lazy">
<figcaption>Figure 8: Reported dengue and two forecasts for 2025 to 2027, with 80% ranges. Log scale.</figcaption>
</figure>

For January 2025 they nearly agree: 27,700 and
29,700 reported cases. For January 2027 they say
18,200 and 38,500.
The score cannot rank them, since they take different differences. We choose the first
because the year-on-year change has so far kept coming back, and we say that we
chose. Whether such ranges hold what they promise is a matter for
[Seventy Per Cent Sure](/lectures/time-series/scoring/).

{{% lectures/deeper %}}
The model in full, and what to report
<!--slot-->

Write <span class="lc-nowrap">\(w_t = y_t - y_{t-12}\),</span> the year-on-year change of the log of the cases.
The model is

$$w_t = \phi_1 w_{t-1} + \phi_2 w_{t-2} + e_t + \Theta e_{t-12}$$

The estimates, with 95% confidence intervals, are
\(\phi_1\) 1.37 (1.20 to
1.53), \(\phi_2\) −0.45
(−0.63 to −0.28) and \(\Theta\)
−0.77 (−1.00 to
−0.54; values below −1 are not allowed). There is no
constant, so no drift is built in.

The effect of one surprise follows the same rule as the series. For the first
eleven months <span class="lc-nowrap">\(\psi_0 = 1\),</span> \(\psi_1 = \phi_1\) and

$$\psi_h = \phi_1 \psi_{h-1} + \phi_2 \psi_{h-2}$$

At \(h = 12\) the ripple adds <span class="lc-nowrap">\(\Theta\),</span> and undoing the yearly difference adds
the effect from 12 months before. The range for the half-way point comes from
10,000 sets of coefficients drawn from their estimated
uncertainty. It leaves out the choice of model, so it is too narrow. In
2% of the usable sets the effect had not
halved in ten years.

For a paper, say: the series and the transform; the differences; the orders and
how they were chosen; the estimates with intervals; how blanks were treated;
the check of the residuals; and the software. The same kind of model can
estimate the effect of a new rule; Schaffer and colleagues give a guide, and
[The Seat Belt Law](/lectures/time-series/intervention/) takes up such
questions.[^6]

{{% lectures/code %}}

``` r
round(cbind(estimate = coef(fit), confint(fit)), 2)
```

         estimate 2.5 % 97.5 %
    ar1      1.37  1.20   1.53
    ar2     -0.45 -0.63  -0.28
    sma1    -0.77 -1.00  -0.54

``` r
round(sqrt(fit$sigma2), 3) # spread of the surprises
```

    [1] 0.185

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
shocks <- c(rnorm(59), 3) # the last month is a bad one
now <- 60
kept <- as.vector(stats::filter(shocks, 0.8, "recursive"))
brief <- shocks + 0.8 * c(0, head(shocks, -1))
walk <- cumsum(shocks)
ahead <- 1:12
paths <- list(kept[now] * 0.8^ahead,
              c(0.8 * shocks[now], rep(0, 11)),
              rep(walk[now], 12))
sapply(paths, function(p) round(p[c(1, 2, 12)], 2))
```

         [,1] [,2] [,3]
    [1,] 3.00  2.4 9.59
    [2,] 2.40  0.0 9.59
    [3,] 0.26  0.0 9.59

``` r
names3 <- c("Echo", "Ripple", "Random walk")
history <- data.frame(t = rep(21:60, 3),
  value = c(kept[21:60], brief[21:60], walk[21:60]),
  panel = factor(rep(names3, each = 40), levels = names3))
future <- data.frame(t = rep(60:72, 3),
  value = c(kept[now], paths[[1]], brief[now], paths[[2]],
            walk[now], paths[[3]]),
  panel = factor(rep(names3, each = 13), levels = names3))
ggplot(history, aes(t, value)) +
  geom_hline(yintercept = 0, linetype = "dotted") +
  geom_line(linewidth = 0.6) +
  geom_line(data = future, colour = "#0f7981",
            linetype = "dashed", linewidth = 1) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  labs(x = "Month", y = NULL)
```

``` r
other <- arima(y, order = c(1, 1, 0),
  seasonal = list(order = c(0, 1, 1), period = 12))
p_fit <- predict(fit, n.ahead = 36)
p_other <- predict(other, n.ahead = 36)
januaries <- c(1, 25) # January 2025 and January 2027
round(exp(rbind(chosen = p_fit$pred[januaries],
                other = p_other$pred[januaries])))
```

            [,1]  [,2]
    chosen 27653 18221
    other  29721 38454

``` r
round(rbind(chosen = p_fit$se[c(1, 36)],
            other = p_other$se[c(1, 36)]), 2)
```

           [,1] [,2]
    chosen 0.19 0.65
    other  0.19 2.29

``` r
pick <- c("Chosen model", "One more difference")
seen <- data.frame(when = 2021 + (0:47) / 12,
                   cases = monthly[73:120] / 1000)
fan <- function(p, name) {
  data.frame(when = 2025 + (0:35) / 12, panel = name,
    mid = exp(as.vector(p$pred)) / 1000,
    wide = exp(qnorm(0.9) * as.vector(p$se)))
}
fans <- rbind(fan(p_fit, pick[1]), fan(p_other, pick[2]))
fans$panel <- factor(fans$panel, levels = pick)
ggplot(fans, aes(when)) +
  geom_ribbon(aes(ymin = mid / wide, ymax = mid * wide),
              fill = "#0f7981", alpha = 0.25) +
  geom_line(data = seen, aes(y = cases), linewidth = 0.6,
            na.rm = TRUE) +
  geom_line(aes(y = mid), colour = "#0f7981",
            linetype = "dashed", linewidth = 0.9) +
  facet_wrap(~panel, ncol = 1) +
  scale_y_log10(breaks = c(3, 10, 30, 100)) +
  scale_x_continuous(breaks = c(2021, 2023, 2025, 2027)) +
  labs(x = NULL, y = "Cases (thousands)")
```

{{% lectures/then %}}
The model in full, and what to report
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the officer can be told

A series can echo or ripple, and its two autocorrelations usually show which. A
bad month of dengue is followed by more: in our model the excess grows for 2 months, and less than half of the surprise is left after
9, though ten years cannot pin that down well.

"So you take 1.37 of last month," says the doctor, "take
away 0.45 of the month before, and correct for last year. Nobody thinks
like that. The nurse just remembers mostly last week, and a little of the week
before." Can we simply forget slowly? That is
[Forgetting Slowly](/lectures/time-series/smoothing/).

[^1]: Hyndman, R. J., & Athanasopoulos, G. (2021). *Forecasting: Principles
    and Practice* (3rd ed.). OTexts. Chapter 9 treats ARIMA models and the
    reading of the two autocorrelations: <https://otexts.com/fpp3/>.

[^2]: The carbon dioxide data that come with R: monthly concentrations at
    Mauna Loa, 1959 to 1997, from C. D. Keeling and T. P. Whorf, Scripps
    Institution of Oceanography.
    <https://scrippsco2.ucsd.edu/data/atmospheric_co2/>

[^3]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0).

[^4]: Hurvich, C. M., & Tsai, C.-L. (1989). Regression and time series model
    selection in small samples. *Biometrika*, 76(2), 297-307.
    <https://doi.org/10.1093/biomet/76.2.297>

[^5]: Ljung, G. M., & Box, G. E. P. (1978). On a measure of lack of fit in
    time series models. *Biometrika*, 65(2), 297-303.
    <https://doi.org/10.1093/biomet/65.2.297>

[^6]: Schaffer, A. L., Dobbins, T. A., & Pearson, S. A. (2021).
    Interrupted time series analysis using autoregressive integrated moving
    average (ARIMA) models: a guide for evaluating large-scale health
    interventions. *BMC Medical Research Methodology*, 21, 58.
    <https://doi.org/10.1186/s12874-021-01235-8>
