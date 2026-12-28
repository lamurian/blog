---
title: After the Trial Ends
description: >-
  The trial stops at three years with most patients alive, and the model runs
  until they are a hundred. We learn to read an unfinished curve, to measure the
  area under it, and to see how much of the rest is our own choice.
date: 2024-09-14T00:00:00.000Z
weight: 110
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/survival/
  - /lectures/health-econ/survival/slide/
params:
  kind: lecture
---


The director lays two sheets side by side. On the first is a **survival curve**
from the simulated trial: month by month, the share of patients to whom nothing
bad has happened yet. It stops at three years, far above zero. On the second, your model runs until they are a hundred. "Where," asks the director,
"did the other forty years come from?"

[The model](/lectures/health-economics/model/) follows invented patients year by year
from age 55. From the trial it took, among other things, a rate of
0.100 heart attacks a year for each patient, and used it year after year.
What can a trial tell us about time, and what takes over when it stops telling?

## Most of them are still there

The trial is **simulated**. Only the patients' age, sex and diagnosis come from our
folder. Nobody was randomised, a script made up every month of follow-up, and it
says nothing about whether exercise works.

For each patient it records the months until a first heart attack or death, and
separately the months until death. Each time comes with a note: it happened, or
we stopped watching first.

{{% lectures/table %}}
<div class="table-scroll">

| Group              | Patients | Attack or death | Died |
|:-------------------|---------:|----------------:|-----:|
| Exercise programme |      151 |              32 |   15 |
| Usual care         |      151 |              42 |   20 |

</div>
<!--slot-->
Simulated trial: what happened in three years.
{{% /lectures/table %}}

Most had no heart attack and did not die: good news for them, a nuisance for us.

{{% lectures/code %}}

``` r
trial <- read.csv("../../data/trial.csv", na.strings = "",
  colClasses = c(eq_0 = "character", eq_6 = "character",
                 eq_12 = "character")) # simulated
table(trial$arm, trial$event)
```

               
                  0   1
      programme 119  32
      usual     109  42

``` r
table(trial$arm, trial$died)
```

               
                  0   1
      programme 136  15
      usual     131  20

{{% /lectures/code %}}

## Two averages, both wrong

"How long until something happens?" asks the doctor. "Take the average." A heart
attack or death we call an **event**. We try two obvious averages on usual care.

Average only those who had an event, and you get
11.1 months, after throwing away the
109 with nothing to report, exactly the ones doing well.
Average everybody, as if the last day of watching were an event, and you get
26.4 months, after stopping the clocks of people who
were still well. Both are too short.

Think of a film stopped before the end: we know the hero was still alive, and
nothing about what came next. A patient's time that stops like this is
[**censored**](/lectures/statistics/survival/). The record is not missing. It is half an answer, and we must use the half we have.

One condition: the patients we lose sight of must be like those we still watch. Here the watching stops only because the study did. A patient who
stops coming because of feeling worse would break the method, and no formula
repairs that.

{{% lectures/code %}}

``` r
usual <- subset(trial, arm == "usual")
# only those who had an attack or died
mean(usual$event_month[usual$event == 1])
```

    [1] 11.1119

``` r
# everybody, as if follow-up's end were an event
mean(usual$event_month)
```

    [1] 26.43642

{{% /lectures/code %}}

## Count only those you can still see

Think of two exams in a row. If 5 students in 6 pass the first, and 4
in 5 of those pass the second, we multiply the shares to find who passed both. Here every
event is an exam, sat by those *still watched*, and the curve we get is named
after Kaplan and Meier.[^1] We try it on six patients of usual care, some of each kind.

<figure id="fig-six">
<img src="figures/fig-six-1.svg" alt="Six horizontal lines from month 0, one for each patient. Three end in a cross, at months 0.6, 10.2 and 30.9. Three end in an open circle, at months 29.6, 32.1 and 33.6." loading="lazy">
<figcaption>Figure 1: Six patients of usual care, each line the time we watched. Simulated trial.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
What share of the six gets through without a heart attack or death?
<!--slot-->

1.  At month 0.6 six are watched, and one has an event.

    share through: 5/6

2.  At month 10.2 five are watched, and one more has an event.

    share through: 4/5

3.  At month 29.6 we stop seeing one patient, who was fine. The
    share stays put, but one patient fewer is there to be counted.

4.  So at month 30.9 the event is one in three, not one in four.

    share through: 2/3

5.  Multiply the shares.

    5/6 × 4/5 × 2/3 = 0.44

{{% lectures/result %}}

We estimate that 44% are alive without a heart attack at month 33.

{{% /lectures/result %}}
{{% lectures/formula %}}

The **survival curve** \(S(t)\) is the share still free of the event at time
<span class="lc-nowrap">\(t\):</span>

$$S(t) = \prod_{t_i \le t} \left(1 - \frac{d_i}{n_i}\right)$$

The big \(\prod\) means "multiply together". At each event time <span class="lc-nowrap">\(t_i\),</span> \(d_i\)
is the number of events and \(n_i\) the **number at risk**: those still watched
just before it.

Followed until nobody is left, the area under \(S(t)\) is the ordinary average of
the times.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Counting the censored as safe for good would give 3 of
6 free of an event, and dropping them would give none of
3. The curve counts each patient for as long as we could see
them, and no longer.

{{% lectures/code %}}

``` r
few <- usual[usual$patient %in% c(90, 33, 4, 82, 28, 5),
             c("patient", "event_month", "event")]
few <- few[order(few$event_month), ]
few$at_risk <- 6:1
few$got_through <- 1 - few$event / few$at_risk
few$curve <- cumprod(few$got_through)
print(few, digits = 3, row.names = FALSE)
```

     patient event_month event at_risk got_through curve
          90         0.6     1       6       0.833 0.833
          33        10.2     1       5       0.800 0.667
           4        29.6     0       4       1.000 0.667
          82        30.9     1       3       0.667 0.444
          28        32.1     0       2       1.000 0.444
           5        33.6     0       1       1.000 0.444

{{% /lectures/code %}}

## Everybody, with the numbers underneath

A computer does the same for all 302 patients, group by group. Under
the curves stand the numbers **at risk**, those still watched and still free. A
curve looks just as firm when it rests on a handful.

<figure id="fig-km">
<img src="figures/fig-km-1.svg" alt="Two falling step curves over 36 months. Both start at 100 percent. The usual care line, dashed, drops faster in the first six months, to about 89 percent against 95. Afterwards the two run roughly side by side and end near 72 and 78 percent. The numbers still watched fall from 151 in each arm to about 100 at month 30 and about 50 at month 33." loading="lazy">
<figcaption>Figure 2: Share alive without a heart attack; below, how many are still watched. Simulated trial.</figcaption>
</figure>

At month 33 the programme's curve stands higher,
78% against
72%. The gap in <a href="#fig-km" class="quarto-xref">Figure 2</a> is already there at month 6,
95% against
89%. After that the curves travel side by
side.

{{% lectures/code %}}

``` r
library(survival)
fit <- survfit(Surv(event_month, event) ~ arm, data = trial)
summary(fit, times = c(6, 33))
```

    Call: survfit(formula = Surv(event_month, event) ~ arm, data = trial)

                    arm=programme 
     time n.risk n.event survival std.err lower 95% CI upper 95% CI
        6    144       7    0.954  0.0171        0.921        0.988
       33     50      25    0.781  0.0346        0.717        0.852

                    arm=usual 
     time n.risk n.event survival std.err lower 95% CI upper 95% CI
        6    134      17    0.887  0.0257        0.838        0.939
       33     45      25    0.719  0.0369        0.650        0.795

``` r
library(ggplot2)
arms <- c("programme", "usual")
steps <- data.frame(month = c(0, 0, fit$time),
  free = c(1, 1, fit$surv), arm = c(arms, rep(arms, fit$strata)))
left <- summary(fit, times = c(0, 6, 12, 18, 24, 30, 33))
left <- data.frame(month = left$time, n = left$n.risk,
  arm = rep(arms, each = 7))
left$row <- ifelse(left$arm == "programme", 0.13, 0.04)
ggplot(steps, aes(month, free, colour = arm)) +
  geom_step(aes(linetype = arm), linewidth = 1) +
  geom_text(aes(y = row, label = n), data = left,
            show.legend = FALSE) +
  annotate("text", x = 0, y = 0.23, label = "Still watched",
           hjust = 0.1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
    labels = c("Exercise programme", "Usual care")) +
  scale_linetype_discrete(
    labels = c("Exercise programme", "Usual care")) +
  scale_x_continuous(breaks = c(0, 6, 12, 18, 24, 30, 33)) +
  scale_y_continuous(limits = c(0, 1),
    breaks = seq(0.4, 1, 0.2),
    labels = paste0(seq(40, 100, 20), "%")) +
  labs(x = "Month", y = "Alive, no heart attack", colour = NULL,
       linetype = NULL)
```

{{% /lectures/code %}}

## One ratio for the whole gap

"Give me one number for the gap," says the director. The usual one starts from
the **hazard**: the speed at which events happen now, among those still free of one, like a
speedometer for bad news. Cox's model takes the hazard with the programme to be
the hazard with usual care times one fixed number, the **hazard ratio**.[^2]

For attack or death it is 0.72: events come
28% more slowly with the programme. But plausible values
run from 0.45 to 1.14 (a 95% confidence
interval), from 55% slower to 14%
faster. The range holds 1, which would mean no difference. We cannot reject "no effect", and that is not the same as showing there is
none. For death alone, with fewer events, it is 0.74, from
0.38 to 1.44.

"Then why does your model use 0.72?" asks the director. A decision has to be
taken either way, and 0.72 is our best estimate. Putting 1 in its place would
claim a certainty we do not have either. So the model also draws values at random
from a range around it. In about
9 draws of
100 the programme then raises the risk of a heart attack.

One ratio also takes for granted that the programme helps as much in month 2 as in
month 32.

{{% lectures/deeper %}}
Does one ratio fit all three years?
<!--slot-->

Cox's model does not ask what shape the hazard itself has. It does assume
**proportional hazards**: the ratio is the same in every month. There
is a way to look. Take the share still free, <span class="lc-nowrap">\(S(t)\),</span> and plot
<span class="lc-nowrap">\(\log(-\log S(t))\),</span> the logarithm of all the hazard built up so far. That odd
transform turns a fixed ratio of hazards into a fixed vertical gap, which the eye
can check.

<figure id="fig-ph">
<img src="figures/fig-ph-1.svg" alt="Two rising step lines against month on a log scale. Usual care, dashed, lies well above the programme in the first six months. From about month 12 the lines are closer together and run almost in parallel." loading="lazy">
<figcaption>Figure 3: The same two curves on the scale on which proportional hazards look parallel. Month is on a log scale. Simulated trial.</figcaption>
</figure>

The distance in <a href="#fig-ph" class="quarto-xref">Figure 3</a> is not constant: wide in the first months, narrow later.
A test asks whether such a drift is more than chance. If the ratio were truly
fixed, a drift at least this large would turn up in about
19 studies in 100
(p = 0.19), so it does not reject.
With 74 events it would also miss a good deal. Cut at month 6, a
cut we chose after looking, the ratio is 0.39 before and
0.93 after. In a real trial that could be an effect that
fades. Here we happen to know better: the script gave the programme the same ratio
on attacks in every month, so the early burst is luck. Real trials do not come
with their script.

{{% lectures/code %}}

``` r
ggplot(subset(steps, month > 0 & free < 1),
       aes(month, log(-log(free)), colour = arm,
           linetype = arm)) +
  geom_step(linewidth = 1) +
  scale_x_log10(breaks = c(1, 3, 6, 12, 24, 36)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
    labels = c("Exercise programme", "Usual care")) +
  scale_linetype_discrete(
    labels = c("Exercise programme", "Usual care")) +
  labs(x = "Month (log scale)", y = "Total hazard (log)", colour = NULL,
       linetype = NULL)
```

``` r
cox.zph(cox$attack_or_death)
```

                          chisq df    p
    I(arm == "programme")  1.69  1 0.19
    GLOBAL                 1.69  1 0.19

``` r
early <- coxph(Surv(pmin(event_month, 6),
  event * (event_month <= 6)) ~ I(arm == "programme"), trial)
later <- coxph(Surv(event_month, event) ~ I(arm == "programme"),
  subset(trial, event_month > 6))
round(exp(c(months_0_to_6 = unname(coef(early)),
            after_month_6 = unname(coef(later)))), 2)
```

    months_0_to_6 after_month_6 
             0.39          0.93 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cox <- list(
  attack_or_death = coxph(Surv(event_month, event) ~
    I(arm == "programme"), data = trial),
  death = coxph(Surv(death_month, died) ~
    I(arm == "programme"), data = trial))
ratios <- sapply(cox, function(f) summary(f)$conf.int[c(1, 3, 4)])
rownames(ratios) <- c("hazard ratio", "lower 95%", "upper 95%")
round(ratios, 2)
```

                 attack_or_death death
    hazard ratio            0.72  0.74
    lower 95%               0.45  0.38
    upper 95%               1.14  1.44

{{% lectures/then %}}
Does one ratio fit all three years?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The average life is an area

"And how much longer are they well?" A ratio of speeds cannot say. The area under
the curve can. Each month, the height of the curve is the share of patients who
have that month, alive and without an attack. Add up the shares and you have the
average months per patient.
Our curve stops at three years, so we add only that far: the
**restricted mean**.[^3]

Out of 36 months, patients had on average 31.1 alive and free of
attack with the programme and 29.1 with usual care. The gain is
2.1 months, and plausible values run from a loss of
0.4 to a gain of
4.6 (a 95% confidence interval).
Nothing here assumes anything about month 37.

Here is life itself, for usual care.

<figure id="fig-area">
<img src="figures/fig-area-1.svg" alt="A step curve that falls from 100 to about 86 percent over 36 months, with the area under it shaded. The axis continues to month 120, and everything after month 36 is empty apart from a large question mark." loading="lazy">
<figcaption>Figure 4: Usual care, share alive. Shaded: the average months lived, of 36. Simulated trial.</figcaption>
</figure>

The shaded area is 33.2 months.
A whole life, on average, is the area under the *whole* curve. For people in their fifties, nearly all of it lies where the
question mark is.

{{% lectures/code %}}

``` r
columns <- c("rmean", "se(rmean)")
area36 <- summary(fit, rmean = 36)$table[, columns]
area36
```

                     rmean se(rmean)
    arm=programme 31.12577 0.8174099
    arm=usual     29.06277 0.9859901

``` r
gain <- area36[1, 1] - area36[2, 1]
gain + c(estimate = 0, lower = -1.96, upper = 1.96) *
  sqrt(sum(area36[, 2]^2))
```

      estimate      lower      upper 
     2.0630055 -0.4472758  4.5732869 

``` r
alive <- survfit(Surv(death_month, died) ~ 1, data = usual)
month <- seq(0, 36, 0.1)
height <- stepfun(alive$time, c(1, alive$surv))(month)
ggplot(data.frame(month, height), aes(month, height)) +
  geom_area(fill = "#0f7981", alpha = 0.3, colour = "#0f7981") +
  annotate("text", x = 78, y = 0.5, label = "?", size = 16) +
  scale_x_continuous(limits = c(0, 120),
                     breaks = seq(0, 120, 12)) +
  scale_y_continuous(limits = c(0, 1),
    labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Month", y = "Alive")
```

{{% /lectures/code %}}

## Give the curve a formula

To cross the empty part we need a curve that goes on. We pick
the shape of its hazard, and the data set its size. Such curves are called
**parametric**. From here we follow death alone, in usual care,
because death is something we can compare with a whole population. We try five common shapes. The
exponential keeps the hazard flat, and the other four let it rise or fall. Their
names matter less than where each one goes after year three.

<figure id="fig-within">
<img src="figures/fig-within-1.svg" alt="Five smooth curves that lie almost on top of each other, falling from 100 to about 86 percent over three years, close to the grey step curve of the data." loading="lazy">
<figcaption>Figure 5: Five curves for death in usual care, over the data (grey). In three years they barely differ. Simulated trial.</figcaption>
</figure>
{{% lectures/deeper %}}
The five shapes, and how they are scored
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Curve                    | Its hazard as years pass                        |
|--------------------------|-------------------------------------------------|
| Exponential              | stays the same                                  |
| Weibull                  | only rises, or only falls                       |
| Log-normal, log-logistic | can rise and then fall                          |
| Gompertz                 | rises or falls by the same percentage each year |

</div>
<!--slot-->
Five common shapes.
{{% /lectures/table %}}

In R, the `survival` package does the sums of this chapter. `Surv()` ties each
time to what happened at it, `survfit()` draws the Kaplan-Meier curves, `coxph()`
fits Cox's model and `survreg()` the curves with a formula. `survreg()` offers the
first four shapes. For the Gompertz we write down its [**likelihood**](/lectures/statistics/likelihood/), a score for
how well two numbers explain the data, and let `optim()` find the best pair.

A review of 45 cancer assessments for the English health service found that none
had justified its curve in a systematic way, and that whether the long tail was
believable was very rarely considered.[^4] Canadian guidance asks analysts
to report how much of a benefit lies beyond the observed data.

The usual score of fit is the **AIC**. A Canadian report calls it of
questionable value for extrapolation. It measures lack of fit, with a penalty for
each number estimated. Smaller is better, and differences of one or two mean little. All five curves lie
between 159.5 and 161.3.

The Gompertz is the strangest. Its second number, <span class="lc-nowrap">\(b\),</span> says how the hazard
changes with time. It came out negative, -0.12, though with
20 deaths it is very uncertain. A negative \(b\) means a hazard
that shrinks year after year, so fast that most patients never die.

How such shapes stretch time from one group to the other is in
[Time That Stretches](/lectures/survival-analysis/aft/).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
usual$years <- usual$death_month / 12
shapes <- c("exponential", "weibull", "lognormal", "loglogistic")
fits <- lapply(setNames(shapes, shapes), function(d)
  survreg(Surv(years, died) ~ 1, data = usual, dist = d))
round(sapply(fits, AIC), 1)
```

    exponential     weibull   lognormal loglogistic 
          159.5       160.5       160.5       160.6 

``` r
# hazard a * exp(b * t); returns minus the log likelihood
score <- function(par) {
  a <- exp(par[1]); b <- par[2]
  cumulative <- a * (exp(b * usual$years) - 1) / b
  -sum(usual$died * (par[1] + b * usual$years) - cumulative)
}
gompertz <- optim(c(-3, 0.01), score)
a <- exp(gompertz$par[1]); b <- gompertz$par[2]
round(c(a = a, b = b, AIC = 2 * gompertz$value + 4), 3)
```

          a       b     AIC 
      0.062  -0.124 161.312 

``` r
co <- sapply(fits, coef); s <- sapply(fits, `[[`, "scale")
S <- list(
  exponential = function(t) exp(-t / exp(co[[1]])),
  weibull = function(t) exp(-(t / exp(co[[2]]))^(1 / s[[2]])),
  lognormal = function(t)
    plnorm(t, co[[3]], s[[3]], lower.tail = FALSE),
  loglogistic = function(t)
    1 / (1 + (t / exp(co[[4]]))^(1 / s[[4]])),
  gompertz = function(t) exp(-a / b * (exp(b * t) - 1)))
ink <- c("#0f7981", "#8a4b00", "#6b3fa0", "#b0305c", "#161c26")
dash <- c("solid", "42", "13", "1343", "73")
names(ink) <- names(dash) <- names(S)
shown <- c(exponential = "Exponential", weibull = "Weibull",
  lognormal = "Log-normal", loglogistic = "Log-logistic",
  gompertz = "Gompertz")
paint <- list(
  scale_colour_manual(values = ink, breaks = names(S),
                      labels = shown),
  scale_linetype_manual(values = dash, breaks = names(S),
                        labels = shown),
  guides(colour = guide_legend(nrow = 2),
         linetype = guide_legend(nrow = 2)))
look <- list(paint,
  scale_y_continuous(limits = c(0, 1),
    labels = function(x) paste0(100 * x, "%")),
  labs(y = "Alive", colour = NULL, linetype = NULL))
curves <- function(t, value) data.frame(years = rep(t, 5),
  alive = c(value), curve = rep(names(S), each = length(t)))
t3 <- seq(0, 3, 0.05)
ggplot(curves(t3, sapply(S, function(f) f(t3))),
       aes(years, alive)) +
  geom_step(data = data.frame(years = c(0, alive$time / 12),
    alive = c(1, alive$surv)), colour = "grey65", linewidth = 2) +
  geom_line(aes(colour = curve, linetype = curve),
            linewidth = 0.8) +
  look + labs(x = "Years")
```

{{% /lectures/code %}}

## Past the last patient they part company

Now let the same five run for 45 years, from age 55 to 100.

<figure id="fig-long">
<img src="figures/fig-long-1.svg" alt="The five curves, together for the first few years, then fan out widely. After 45 years the Gompertz curve still has about 61 percent alive, the log-normal 51, the log-logistic 39, the Weibull 25 and the exponential 9 percent." loading="lazy">
<figcaption>Figure 6: The same five curves for 45 years. Fitted to the simulated trial.</figcaption>
</figure>

The area under each is the average number of years lived in that stretch: from
17.1 to 30.1, for the same 151 patients.

{{% lectures/keynumber %}}
12.9
<!--slot-->

years of average life hang on a choice that the data could not make for us.

{{% /lectures/keynumber %}}

The most hopeful, the Gompertz, still has 61% of the
patients alive at 100. A formula does not know that people are mortal.

{{% lectures/code %}}

``` r
grid <- seq(0, 45, by = 0.1)
fitted <- curves(grid, sapply(S, function(f) f(grid)))
ends <- subset(fitted, years == 45)
ggplot(fitted, aes(years, alive, colour = curve,
                   linetype = curve)) +
  geom_line(linewidth = 0.9) +
  geom_text(aes(x = 46, label = shown[curve]), data = ends,
            hjust = 0) +
  look + scale_x_continuous(limits = c(0, 60),
    breaks = seq(0, 45, 15)) +
  labs(x = "Years after age 55") +
  theme(legend.position = "none")
```

``` r
area <- function(y) sum(head(y, -1) + tail(y, -1)) * 0.1 / 2
plain <- sapply(S, function(f) area(f(grid)))
round(rbind(years_lived = plain,
  percent_alive_at_100 = 100 * sapply(S, function(f) f(45))), 1)
```

                         exponential weibull lognormal loglogistic gompertz
    years_lived                 17.1    22.5      29.2        25.7     30.1
    percent_alive_at_100         9.2    25.0      51.3        38.6     60.8

{{% /lectures/code %}}

## Nobody outlives the life table

How do we choose? A score of how closely a curve follows the data cannot tell,
because it looks only where there are data.[^5] So we ask what each curve *claims*, and set its hazard beside a
country's **life table**: the death rate at each age in Indonesia in 2019, from
the World Health Organization.

<figure id="fig-hazard">
<img src="figures/fig-hazard-1.svg" alt="The population's deaths climb steadily from about 1 in 100 a year at age 55 to 24 in 100 from age 85. The exponential is flat near 5 in 100. The other four curves fall with age, the Gompertz most steeply, to far below the population." loading="lazy">
<figcaption>Figure 7: Yearly deaths per 100: five curves (simulated trial) and Indonesians by age (grey). Equal steps up multiply.</figcaption>
</figure>

Older people die faster. None of the five knows it. At 55 the curves have our
heart patients dying several times as fast as others of their age. By 80 every
curve has them dying more slowly than everybody else. That cannot be. So we set a
floor: at every age the hazard is the curve's or the population's, whichever is
**larger**.

<figure id="fig-floor">
<img src="figures/fig-floor-1.svg" alt="All five curves now come down to nearly zero by 45 years, below the grey curve of the general population. Between 10 and 25 years they still differ, with the exponential lowest." loading="lazy">
<figcaption>Figure 8: No curve may now be safer than the population (grey). Simulated trial.</figcaption>
</figure>

Now the answers run from 15.4 to 19.4 years, against
22.8 for the general population. The gap between curves has shrunk from
12.9 years to 4.0, but it has not gone. And the floor is
generous: heart patients should die faster than average, not merely as fast.

We take the **exponential**. It scores best on fit, though hardly. It is the
simplest, and with the floor it promises the fewest years. Its flat hazard also
suits the trial: 5.5, 5.0 and
5.4 deaths a year in every 100 patients, in years one to
three. Somebody else could defend the Weibull. Say which you took, why, and what
the others give.

{{% lectures/code %}}

``` r
source("../../data/model.R", chdir = TRUE) # see the model chapter
age <- 55 + head(grid, -1)
pop <- lifetable$m[findInterval(age, lifetable$age)]
hazard <- curves(grid[-1],
  sapply(S, function(f) diff(-log(f(grid))) / 0.1))
ggplot(hazard, aes(years, alive)) +
  geom_line(aes(y = rate),
            data.frame(years = grid[-1], rate = pop),
            colour = "grey65", linewidth = 2) +
  geom_line(aes(colour = curve, linetype = curve),
            linewidth = 0.8) +
  annotate("text", x = 37, y = 0.4, label = "population") +
  paint +
  scale_y_log10(breaks = c(0.001, 0.01, 0.05, 0.2),
    labels = c("0.1", "1", "5", "20")) +
  labs(x = "Years after age 55", y = "Deaths per 100 a year",
       colour = NULL, linetype = NULL)
```

``` r
floored <- function(f) {
  added <- pmax(diff(-log(f(grid))), pop * 0.1)
  c(1, exp(-cumsum(added)))
}
safe <- sapply(S, floored)
kept <- apply(safe, 2, area)
people <- area(c(1, exp(-cumsum(pop * 0.1))))
round(c(kept, population = people), 1)
```

    exponential     weibull   lognormal loglogistic    gompertz  population 
           15.4        17.8        19.4        18.6        18.8        22.8 

``` r
ggplot(curves(grid, safe), aes(years, alive)) +
  geom_line(data = data.frame(years = grid,
    alive = c(1, exp(-cumsum(pop * 0.1)))),
    colour = "grey65", linewidth = 2) +
  geom_line(aes(colour = curve, linetype = curve),
            linewidth = 0.8) +
  annotate("text", x = 22, y = 0.67, label = "population",
           hjust = 0) +
  look + labs(x = "Years after age 55")
```

``` r
rates <- sapply(0:2, function(k)
  sum(usual$died[ceiling(usual$years) == k + 1]) /
    sum(pmin(pmax(usual$years - k, 0), 1)))
round(rates, 3)
```

    [1] 0.055 0.050 0.054

{{% /lectures/code %}}

## Most of the gain lies in the empty part

The director pays for the *difference* between the groups. So we give each group
its own flat death rate, keep the floor, and ask again how long they live.

If the programme's lower death rate lasts for life, it adds 2.6
years. The trial itself saw a gain of
0.6
of a month. Our model adds
0.2 years,
because it works through heart attacks only and lets the effect stop when the
programme does.

No data chose between lasting for life and stopping. Think of a new walking
habit: kept for life, or gone the day the sessions end.
Whether an effect lasts, fades or stops after the data end is called **treatment
waning**, and it can move an answer more than anything else does. Of those
2.6 years nearly all lie beyond the data, and the hazard ratio for
death might not even be below 1.

{{% lectures/takeaway %}}

What happens after the last patient is seen is chosen, not measured.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
both <- survreg(Surv(death_month / 12, died) ~
  I(arm == "programme"), data = trial, dist = "exponential")
rate <- exp(-c(coef(both)[[1]], sum(coef(both))))
lived <- sapply(rate, function(r)
  area(floored(function(t) exp(-r * t))))
round(c(if_it_lasts_for_life = diff(lived),
  model = run_model(programme = TRUE)$life_years -
    run_model()$life_years), 1)
```

    if_it_lasts_for_life                model 
                     2.6                  0.2 

{{% /lectures/code %}}

## Check the model where you still can

The trial cannot test year 20. It can test year 3. By then 13.5% of the usual-care patients had died (95%
confidence interval 7.8 to 18.9%).
The model says 6.7%, below the interval. Its death
rates were assumed, not taken from the trial, and they are kinder than these
simulated patients turned out. That is a failed check, and we should say so.

{{% lectures/deeper %}}
Partitioned survival: two curves make three states
<!--slot-->

Survival curves can also do the model's work, a method called **partitioned
survival**.

The model sorts patients into three states: no attack yet, alive after one, and
dead. Survival curves can fill the same three with no rates of moving between
them. Draw one curve for being alive **and** free of an attack, and one for being
alive. Under the first are the patients without an attack. Between the two are
those alive after one. Above the second are the dead. Here both curves are
exponential, with the floor.

<figure id="fig-states">
<img src="figures/fig-states-1.svg" alt="Two stacked area charts over 45 years. In both, the share without attack shrinks and the share dead grows to nearly everybody. The Markov model has a wider band of patients alive after an attack and fewer dead in the first ten years." loading="lazy">
<figcaption>Figure 9: Where usual-care patients are, year by year: from two exponential curves (left) and from the Markov model (right). Both rest on the simulated trial.</figcaption>
</figure>

The years come out almost the same. Without an attack, patients have
7.8 years by this method and 8.0 by the
model. After one, they have 7.6 and
7.7. <a href="#fig-states" class="quarto-xref">Figure 9</a> shows different lives behind them: the
model has fewer deaths early and more of them later. At three years partitioned
survival has 14.7% dead, but it was fitted to those
very deaths, so that is no test of it.

It has a trap of its own. The two curves are fitted separately, and nothing stops
the first from climbing above the second. Had we taken a log-normal curve for
attacks and left the exponential one for death, with no floor, they would cross after 15.7 years, and at 100 the
share "alive after an attack" would be -18%. A
negative number of patients is a hard thing to cost. Use the same family for both,
and check. Nor does this method link attacks to deaths: preventing an attack does
not by itself move the survival curve. A state transition model writes that link
down, where it can be seen and argued with.[^6]

One more admission. For the attack-free curve the exponential is *not* the best
fit (AIC 259.8, against 252.5 for the log-normal),
because events bunched in the first months. We used it because the model assumes
it.

{{% lectures/code %}}

``` r
year <- seq(1, length(grid), by = 10)
states <- c("Dead", "Alive after attack", "Without attack")
shares <- data.frame(year = 0:45,
  share = c(1 - whole[year], whole[year] - free[year], free[year],
            trace[, 3], trace[, 2], trace[, 1]),
  state = factor(rep(states, each = 46), levels = states),
  how = rep(c("Partitioned survival", "Markov model"),
            each = 138))
shares$how <- factor(shares$how, unique(shares$how))
ggplot(shares, aes(year, share, fill = state)) +
  geom_area() +
  facet_wrap(~how) +
  scale_fill_manual(values = c("#d5d7d9", "#e3a857", "#0f7981")) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Years after age 55", y = "Patients", fill = NULL)
```

``` r
other <- update(first, dist = "lognormal")
after <- S$exponential(grid) -
  plnorm(grid, coef(other), other$scale, lower.tail = FALSE)
c(curves_cross_after_years = grid[which(after < 0)[1]],
  percent_after_attack_at_100 = round(100 * tail(after, 1)))
```

       curves_cross_after_years percent_after_attack_at_100 
                           15.7                       -18.0 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The 0.100 we started with can be rebuilt from the trial's records. Using
it for 45 years means choosing a flat rate, the exponential curve again.

{{% lectures/deeper %}}
Rebuilding the rate from the trial
<!--slot-->

1.  All 42 events in usual care would give
    0.126 a year. But for
    12 patients the first event was death, and the model already
    counts deaths from the life table. Set them aside, which leaves 30
    attacks.
2.  Divide by the years these patients were watched while free of an event. One
    patient watched for one year is a **patient-year**. That gives 30 /
    332.7 = 0.090.
3.  An attack that kills at once looks like any other death in this file. The model
    assumes that 10% of attacks do, so scale up:
    0.090 / 0.90 =
    0.100.

The list of inputs says only "trial", so this is our reconstruction, and it lands
on the number. Note what it took: a definition of the event, an assumed share of
fatal attacks, and the flat rate. The model also applies the ratio for attack *or
death*, 0.72, to attacks alone.

{{% lectures/code %}}

``` r
death_first <- with(usual,
  event == 1 & died == 1 & event_month == death_month)
attacks <- sum(usual$event) - sum(death_first)
person_years <- sum(usual$event_month) / 12
round(c(attacks_and_deaths = sum(usual$event) / person_years,
  attacks_survived = attacks / person_years,
  all_attacks = attacks / person_years / (1 - base$p_fatal)), 3)
```

    attacks_and_deaths   attacks_survived        all_attacks 
                 0.126              0.090              0.100 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
first <- survreg(Surv(event_month / 12, event) ~ 1,
  data = usual, dist = "exponential")
free <- floored(function(t) exp(-t / exp(coef(first))))
whole <- safe[, "exponential"]
trace <- run_model()$trace
yearly <- function(y) sum(head(y, -1) + tail(y, -1)) / 2
round(rbind(
  partitioned = c(without = area(free),
                  after = area(whole) - area(free)),
  markov = c(yearly(trace[, 1]), yearly(trace[, 2]))), 1)
```

                without after
    partitioned     7.8   7.6
    markov          8.0   7.7

``` r
seen <- summary(alive, times = 36, extend = TRUE)
round(100 * c(trial = 1 - seen$surv, low = 1 - seen$upper,
  high = 1 - seen$lower, markov = trace[[4, "dead"]],
  partitioned = 1 - S$exponential(3)), 1)
```

          trial         low        high      markov partitioned 
           13.5         7.8        18.9         6.7        14.7 

{{% lectures/then %}}
Partitioned survival: two curves make three states
{{% /lectures/then %}}
{{% lectures/then %}}
Rebuilding the rate from the trial
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we can say, and what we cannot

In this simulated trial 78% with the programme and
72% without were alive and free of attack at month 33, and the
gain within three years was 2.1 months. The hazard ratio,
0.72, has an interval that contains 1.

We cannot say how long these patients will live, or that the programme lengthens
their lives. Everything after month 36 comes from a formula, a floor and a view
about waning. Each can be defended. None was measured.

"So the curve was a choice," says the director. "And the floor. And how long it
works. And your 0.72 might be 1." The director closes the
laptop. "How wrong could we be?"

That is the next chapter,
[How Wrong Could We Be?](/lectures/health-economics/uncertainty/)

[^1]: Kaplan, E. L., & Meier, P. (1958). Nonparametric estimation from
    incomplete observations. *Journal of the American Statistical Association*,
    53(282), 457-481. <https://doi.org/10.1080/01621459.1958.10501452>

[^2]: Cox, D. R. (1972). Regression models and life-tables. *Journal of the Royal
    Statistical Society: Series B*, 34(2), 187-202.
    <https://doi.org/10.1111/j.2517-6161.1972.tb00899.x>

[^3]: Royston, P., & Parmar, M. K. B. (2013). Restricted mean survival time:
    an alternative to the hazard ratio for the design and analysis of randomized
    trials with a time-to-event outcome. *BMC Medical Research Methodology*, 13,
    152. <https://doi.org/10.1186/1471-2288-13-152>

[^4]: Latimer, N. R. (2013). Survival analysis for economic evaluations
    alongside clinical trials: extrapolation with patient-level data.
    *Medical Decision Making*, 33(6), 743-754.
    <https://doi.org/10.1177/0272989x12472398>

[^5]: Coyle, D., Haines, A., & Lee, K. (2023). Extrapolating clinical evidence
    within economic evaluations. *Canadian Journal of Health Technologies*, 3(5).
    <https://doi.org/10.51731/cjht.2023.649>

[^6]: Woods, B. S., Sideris, E., Palmer, S., Latimer, N., & Soares, M. (2020).
    Partitioned survival and state transition models for healthcare decision making
    in oncology: where are we now? *Value in Health*, 23(12), 1613-1621.
    <https://doi.org/10.1016/j.jval.2020.08.2094>
