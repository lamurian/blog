---
title: The Seat Belt Law
description: >-
  Great Britain made seat belts compulsory in the front of cars in January 1983.
  We forecast what would have happened without the law, set it beside what did
  happen, and test how far to trust the difference.
date: 2021-06-05T00:00:00.000Z
weight: 100
tags:
  - time-series
  - interrupted-time-series
  - causal-inference
  - road-safety
  - r
math: true
params:
  kind: lecture
---


[The Heat and the Day After](/lectures/time-series/exposure/) ended on the
doctor's next question. "Heat comes and goes by itself. Nobody chooses the
day. What about a change that somebody made, on a date we know?"

The health officer has one. From Monday 31 January 1983, people in Great
Britain had to wear a seat belt in the front of a car, with a few
exceptions.[^1] "Fewer drivers were badly hurt afterwards," says the officer.
"So the law worked."

The statistician is not so quick. **Did the law do it, or was it coming
anyway?**

The figures are real. They are monthly counts, from January 1969 to December
1984, of car drivers who were killed or seriously injured, and of passengers
in the front and back seats.[^2] Everyone counted is a person. In this
chapter "hurt" means killed or seriously injured.

{{% lectures/code %}}

``` r
data(Seatbelts) # comes with R: Great Britain, 1969 to 1984
belts <- as.data.frame(Seatbelts)
month <- seq(as.Date("1969-01-01"), by = "month",
  length.out = nrow(belts))
y <- log(belts$drivers) # car drivers killed or seriously hurt
before <- which(month < as.Date("1983-02-01"))
after <- which(month >= as.Date("1983-02-01"))
c(before = length(before), after = length(after))
```

    before  after 
       169     23 

{{% /lectures/code %}}

## After is lower, and that proves little

The first attempt is the officer's. In 1982, 19,460 car
drivers were hurt. In 1983 the number was 15,472, which is
20% fewer. (The law came at the end of January, so
nearly the whole year had it.)

<figure id="fig-series">
<img src="figures/fig-series-1.svg" alt="A jagged line from 1969 to 1984 with a peak every winter. It runs high in the early 1970s, at times above 2,500, falls around 1974 and 1975, stays fairly level to 1982, and drops again where a dashed line marks the law in early 1983." loading="lazy">
<figcaption>Figure 1: Car drivers killed or seriously hurt each month. The dashed line marks the law.</figcaption>
</figure>

<a href="#fig-series" class="quarto-xref">Figure 1</a> shows the trouble. The number also fell by
10% in 1974 and by
10% in 1975, years before the law. A count that
can do that without a belt law could have done some of it again in 1983.

What we want to know is how 1983 differs from the 1983 that would have
happened without the law.

{{% lectures/code %}}

``` r
yearly <- tapply(belts$drivers, format(month, "%Y"), sum)
yearly[c("1973", "1974", "1975", "1981", "1982", "1983")]
```

     1973  1974  1975  1981  1982  1983 
    23850 21460 19213 19149 19460 15472 

``` r
change <- function(a, b) 100 * (yearly[[b]] / yearly[[a]] - 1)
round(c(law = change("1982", "1983"),
  in_1974 = change("1973", "1974"),
  in_1975 = change("1974", "1975")))
```

        law in_1974 in_1975 
        -20     -10     -10 

``` r
law_line <- as.Date("1983-01-16")
ggplot(data.frame(month, hurt = belts$drivers),
       aes(month, hurt)) +
  geom_vline(xintercept = law_line, linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 0.6) +
  labs(x = NULL, y = "Drivers hurt a month")
```

{{% /lectures/code %}}

## A forecast stands in for the missing world

A child has followed one line on a growth chart for years. After an illness the
points fall below it. Nobody can see how tall a healthy child would be today,
but the old line is a fair guess.

What would have happened without the law is the
[**counterfactual**](/lectures/causal-inference/question/): the world that did not
happen. Other chapters borrow it from places that changed nothing, by
[subtracting their change](/lectures/causal-inference/differences/) or by
[mixing them into a stand-in](/lectures/causal-inference/synthetic/). We have one country,
so we borrow it from the past.

We take the kind of model met in
[Two Kinds of Memory](/lectures/time-series/arima/). It starts from the same
month a year before, adds an echo of the last two months, and takes back part
of last year's surprise. We let it learn from January 1969 to January 1983 and
nothing later. Then we ask it for the next 23 months. It has
never heard of the law.

{{% lectures/walkthrough id="1" %}}
How did the first three months compare?
<!--slot-->

1.  Write down the forecast for February, March and April 1983.

    1,426, 1,473, 1,382

2.  Write down what happened.

    1,057, 1,218, 1,168

3.  Subtract, month by month.

    369, 255, 214

4.  Add the three gaps, and set them against the three forecasts.

    838 / 4,281 =
    0.196

{{% lectures/result %}}

In three months, 838 fewer drivers were hurt than
forecast: about 1 in 5.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
first <- data.frame(month = c("Feb", "Mar", "Apr"),
  forecast = forecast[1:3], happened = hurt[1:3])
first$fewer <- first$forecast - first$happened
first
```

      month forecast happened fewer
    1   Feb     1426     1057   369
    2   Mar     1473     1218   255
    3   Apr     1382     1168   214

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
<figure id="fig-forecast">
<img src="figures/fig-forecast-1.svg" alt="Two lines from 1981 to 1984. Until the law they are one, the count of drivers hurt. After it the dashed forecast repeats the yearly pattern, and the solid line runs below it in all 23 months, typically by about a fifth. A shaded band around the forecast widens a little; many months lie inside it, near its lower edge." loading="lazy">
<figcaption>Figure 2: What happened (solid) and the forecast made before the law (dashed), with its 95% range for each month.</figcaption>
</figure>

Now all 23 months, to the end of 1984. The forecast adds up to
37,757 drivers hurt. The count was
30,399. That is 7,358 fewer, or
19%, and every single month in <a href="#fig-forecast" class="quarto-xref">Figure 2</a> lies below its
forecast.

{{% lectures/code %}}

``` r
# echo of two months, yearly difference, yearly ripple
usual_model <- function(x) {
  arima(x, order = c(2, 0, 0),
    seasonal = list(order = c(0, 1, 1), period = 12),
    method = "ML", optim.control = list(maxit = 1000))
}
old <- usual_model(y[before])
ahead <- predict(old, n.ahead = length(after))
forecast <- round(exp(as.vector(ahead$pred)))
hurt <- belts$drivers[after]
round(coef(old), 2)
```

      ar1   ar2  sma1 
     0.40  0.35 -0.85 

{{% lectures/then %}}
How did the first three months compare?
{{% /lectures/then %}}

``` r
total <- c(happened = sum(hurt), forecast = sum(forecast))
total
```

    happened forecast 
       30399    37757 

``` r
gap <- total[["happened"]] - total[["forecast"]]
gap_pct <- 100 * gap / total[["forecast"]]
round(c(drivers = gap, percent = gap_pct), 1)
```

    drivers percent 
    -7358.0   -19.5 

``` r
monthly_low <- exp(as.vector(ahead$pred - 1.96 * ahead$se))
monthly_high <- exp(as.vector(ahead$pred + 1.96 * ahead$se))
c(months_below_forecast = sum(hurt < forecast),
  below_their_range = sum(hurt < monthly_low))
```

    months_below_forecast     below_their_range 
                       23                    13 

``` r
shown <- month >= as.Date("1981-01-01")
fc <- data.frame(month = month[after], hurt = forecast,
  low = monthly_low, high = monthly_high)
ggplot(data.frame(month, hurt = belts$drivers)[shown, ],
       aes(month, hurt)) +
  geom_ribbon(data = fc, aes(ymin = low, ymax = high),
              fill = "#8a4b00", alpha = 0.18) +
  geom_line(data = fc, colour = "#8a4b00", linewidth = 0.9,
            linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 0.8) +
  geom_vline(xintercept = law_line, linewidth = 0.4) +
  labs(x = NULL, y = "Drivers hurt a month")
```

{{% /lectures/code %}}

## Say how sure you are about the total

Month by month the evidence is uneven. Of the 23 months,
13 fall below their range and the others lie inside
it.
What can we say about all of them together?

We may not simply add up the lows and the highs, or treat each month as a fresh
throw of the dice. A month that runs high tends to be followed by another. So a
computer draws 20,000 possible versions of the 23 months without the law, each
with its months hanging together as the model says, and adds up each one.

{{% lectures/keynumber %}}
7,400
<!--slot-->

fewer car drivers killed or seriously hurt than forecast, February 1983 to
December 1984. Plausible values run from about 3,400 to
12,100 (a 95% interval).

{{% /lectures/keynumber %}}

In percentages, that is from 10% to 28% fewer. Of
the 20,000 versions, only 1 came out as
low as what really happened. The interval allows for the surprises that months bring. It takes the model itself
as right, so the real doubt is wider.

{{% lectures/deeper %}}
The forecast by hand, and the range of a total
<!--slot-->

Write \(y_t\) for the logarithm of the drivers hurt in month <span class="lc-nowrap">\(t\),</span> and
\(w_t = y_t - y_{t-12}\) for its change over a year. The model is

$$\begin{aligned}
w_t = {} & \phi_1 w_{t-1} + \phi_2 w_{t-2} \\
 & {} + e_t + \Theta e_{t-12}
\end{aligned}$$

To forecast February 1983, set the unknown surprise \(e_t\) to zero and add
\(w_t\) to February 1982.

February 1982 gives 7.276, the two echoes 0.010 and
0.065, and the ripple −0.089. Their sum, taken back
from the logarithm, is 1,426, as the software says.

Is the choice of model driving the answer? Two other forms of the short memory
give totals of 37,787 and 37,690, close to our
37,757.

The leftovers of our model pass the
[Ljung-Box test](/lectures/time-series/arima/) (p =
0.12): pure noise would give autocorrelations this large
about 12 times in 100.

**The range of a total.** Each surprise \(e_j\) reaches later months with
weights <span class="lc-nowrap">\(\psi_0 = 1, \psi_1, \psi_2, \dots\),</span> so the forecast errors of two
months share surprises. The computer draws the surprises, carries them forward
with those weights, takes exponentials and only then adds.

Treating the months as separate would make the range for the total far too
narrow. The draws leave out the doubt about the three fitted numbers. Note also
that the sum of the monthly forecasts, 37,757, is a middle
value. The middle of the simulated totals is 37,876.

{{% lectures/code %}}

``` r
w <- c(rep(NA, 12), diff(y[before], 12))
e <- as.vector(residuals(old))
t0 <- after[1]
parts <- c(a_year_ago = y[t0 - 12],
  echo_1 = coef(old)[["ar1"]] * w[t0 - 1],
  echo_2 = coef(old)[["ar2"]] * w[t0 - 2],
  ripple = coef(old)[["sma1"]] * e[t0 - 12])
round(parts, 4)
```

    a_year_ago     echo_1     echo_2     ripple 
        7.2759     0.0102     0.0653    -0.0889 

``` r
c(by_hand = exp(sum(parts)),
  predict = exp(ahead$pred[1]))
```

     by_hand  predict 
    1425.674 1425.935 

``` r
other_order <- function(order) {
  f <- arima(y[before], order = order,
    seasonal = list(order = c(0, 1, 1), period = 12),
    method = "ML", optim.control = list(maxit = 1000))
  sum(exp(predict(f, n.ahead = length(after))$pred))
}
totals <- c(echo_2 = total[["forecast"]],
  echo_3 = other_order(c(3, 0, 0)),
  echo_1_ripple_1 = other_order(c(1, 0, 1)))
round(totals)
```

             echo_2          echo_3 echo_1_ripple_1 
              37757           37787           37690 

``` r
check <- Box.test(residuals(old)[-(1:13)], lag = 24,
  type = "Ljung-Box", fitdf = 3)
round(check$p.value, 2)
```

    [1] 0.12

``` r
set.seed(2)
alone <- colSums(exp(matrix(rnorm(23 * 20000,
  as.vector(ahead$pred), as.vector(ahead$se)), 23)))
round(rbind(hanging_together = quantile(without,
  c(0.025, 0.975)),
  as_if_separate = quantile(alone, c(0.025, 0.975))))
```

                      2.5% 97.5%
    hanging_together 33823 42469
    as_if_separate   36366 39608

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# many possible courses of the months after a fitted series
futures <- function(f, ahead = 23, draws = 20000) {
  p <- predict(f, n.ahead = ahead)
  a <- coef(f)[1:2]
  echo <- c(a, rep(0, 9), 1, -a) # with the yearly difference
  ripple <- c(rep(0, 11), coef(f)[3])
  w <- c(1, ARMAtoMA(echo, ripple, ahead - 1))
  # what each month's surprise adds to the months after it
  carry <- sapply(1:ahead, function(j) {
    c(rep(0, j - 1), w[1:(ahead - j + 1)])
  })
  set.seed(1)
  e <- matrix(rnorm(ahead * draws, 0, sqrt(f$sigma2)), ahead)
  exp(as.vector(p$pred) + carry %*% e)
}
paths <- futures(old)
without <- colSums(paths)
fewer <- quantile(without - total[["happened"]],
  c(0.025, 0.975))
round(fewer)
```

     2.5% 97.5% 
     3424 12070 

``` r
sum(without <= total[["happened"]])
```

    [1] 1

{{% lectures/then %}}
The forecast by hand, and the range of a total
{{% /lectures/then %}}
{{% /lectures/code %}}

## A flash, a switch or a dimmer

What shape would a law's effect take? Think of three lamps. A
camera **flash** gives one burst and is gone. A **switch** turns something on,
and it stays. A **dimmer** is turned up slowly. In the trade they are a
**pulse**, a **step** and a **ramp**.

It is wise to say which you expect before you look.[^3] A belt works from the
first journey on which it is worn, and the law stayed. So we expect a switch.

<figure id="fig-shapes">
<img src="figures/fig-shapes-1.svg" alt="Three panels with the same 23 downward bars, one a month, between 12% and 28% below forecast, with no clear growth or fading. In the first panel a line dips in the first month only. In the second a flat line at −20% runs through the bars. In the third a line slopes from zero downwards and misses the early months." loading="lazy">
<figcaption>Figure 3: Bars: how far each month after the law lay from its forecast. Line: the best fit of each shape.</figcaption>
</figure>

The bars in <a href="#fig-shapes" class="quarto-xref">Figure 3</a> drop at once and stay down. The switch fits them.

We can also put the law **inside** the model: give it all 192 months,
say which came after the law, and let it estimate the size of the switch.
This gives 20% fewer drivers hurt each month (95% confidence
interval 12% to 27%), close to what the
forecast said.

Other things move on a road. When petrol grows dear, people may drive less. The data
hold the price of petrol and the distance driven. With both in the model, the
law is credited with 18%
(11% to 24%). Using the real prices of 1983 and
1984 is allowed here, unlike in a
[true forecast](/lectures/time-series/regression/), as long as the law did not
set them.

{{% lectures/deeper %}}
The three shapes written out, and which fits best
<!--slot-->

Let the law begin in month <span class="lc-nowrap">\(T\).</span> The three shapes are

$$\text{pulse}_t = 1 \text{ if } t = T, \text{ else } 0$$

$$\text{step}_t = 1 \text{ if } t \ge T, \text{ else } 0$$

$$\text{ramp}_t = \max(0, \; t - T + 1)$$

The model with a switch is <span class="lc-nowrap">\(y_t = b \, \text{step}_t + \eta_t\),</span> where
\(\eta_t\) follows the model above. The logarithm makes \(b\) a ratio: the
percentage is <span class="lc-nowrap">\(100 (e^b - 1)\).</span>

On **AICc**, where lower is better, the switch is
8.0 points ahead of the flash,
14.6 ahead of the dimmer and
15.4 ahead of no change at all.
Adding a flash or a dimmer to the switch changes the score by less than
2 points.

One warning. With the law inside, the leftovers do not pass the Ljung-Box test
well (p = 0.03): some memory is probably left, and the interval
may be a little off.

For a report, say: the shape and why it was chosen; the months before and
after; the model for season and memory; the effect with its interval; what
other predictors were in it; and the checks. Schaffer and colleagues give a
guide to this kind of model.

{{% lectures/code %}}

``` r
aicc <- function(f) {
  k <- length(coef(f)) + 1
  AIC(f) + 2 * k * (k + 1) / (f$nobs - k - 1)
}
more <- list(
  none = arima(y, order = c(2, 0, 0),
    seasonal = list(order = c(0, 1, 1), period = 12),
    method = "ML"),
  step_and_flash = with_law(cbind(shape$Switch, shape$Flash)),
  step_and_ramp = with_law(cbind(shape$Switch,
    ramp = pmax(0, k - after[1]))))
score <- sapply(c(fits, more), aicc)
round(score - min(score), 1)
```

             Flash         Switch         Dimmer           none step_and_flash 
               8.2            0.1           14.7           15.5            0.0 
     step_and_ramp 
               1.2 

``` r
left <- Box.test(residuals(fits$Switch)[-(1:13)], lag = 24,
  type = "Ljung-Box", fitdf = 3)
round(left$p.value, 3)
```

    [1] 0.032

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
k <- seq_along(y)
law <- as.numeric(k %in% after)
with_law <- function(x, series = y) {
  arima(series, order = c(2, 0, 0),
    seasonal = list(order = c(0, 1, 1), period = 12),
    xreg = x, method = "ML",
    optim.control = list(maxit = 1000))
}
shape <- list(
  Flash = cbind(pulse = as.numeric(k == after[1])),
  Switch = cbind(step = law),
  Dimmer = cbind(ramp = pmax(0, k - after[1] + 1)))
fits <- lapply(shape, with_law)
# percent change for one unit of each, and its 95% interval
effect <- function(f, name) {
  b <- coef(f)[[name]]
  se <- sqrt(f$var.coef[name, name])
  100 * (exp(b + c(0, -1.96, 1.96) * se) - 1)
}
switched <- effect(fits$Switch, "step")
round(switched, 1)
```

    [1] -20.3 -27.4 -12.5

``` r
later <- seq_along(after)
lines <- c(
  ifelse(later == 1, effect(fits$Flash, "pulse")[1], 0),
  rep(switched[1], length(after)),
  100 * (exp(coef(fits$Dimmer)[["ramp"]] * later) - 1))
kinds <- c("Flash (pulse)", "Switch (step)", "Dimmer (ramp)")
panel <- factor(rep(kinds, each = length(after)), levels = kinds)
lamps <- data.frame(month = rep(month[after], 3), panel,
  seen = rep(100 * (hurt / forecast - 1), 3), line = lines)
ggplot(lamps, aes(month)) +
  geom_col(aes(y = seen), fill = "#b0b4b8", colour = NA,
           width = 24) +
  geom_line(aes(y = line), colour = "#8a4b00", linewidth = 1.2) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  facet_wrap(~panel, ncol = 1) +
  labs(x = NULL, y = "Against forecast (%)")
```

``` r
road <- cbind(step = law, distance = log(belts$kms),
  petrol = log(belts$PetrolPrice))
with_road <- with_law(road)
round(cbind(estimate = coef(with_road),
  se = sqrt(diag(with_road$var.coef))), 2)
```

             estimate   se
    ar1          0.32 0.07
    ar2          0.27 0.07
    sma1        -0.81 0.08
    step        -0.19 0.04
    distance    -0.01 0.10
    petrol      -0.36 0.10

``` r
roaded <- effect(with_road, "step")
round(roaded, 1)
```

    [1] -17.6 -23.9 -10.8

{{% lectures/then %}}
The three shapes written out, and which fits best
{{% /lectures/then %}}
{{% /lectures/code %}}

## Pretend the law came early

How do we know that this method does not find "effects" wherever we point it?
Give it a date on which nothing happened.

Pretend the law began at the end of January 1981. Let the model learn up to
then, forecast 23 months, all before the real law, and compare. The forecast
adds up to 37,130 drivers hurt and the count was
37,135. No effect, as it should be. That looks splendid.

It is also one try. So do the same from every month, starting with January
1974, that leaves 23 months before the law.

<figure id="fig-false">
<img src="figures/fig-false-1.svg" alt="Dots for false dates from 1974 to 1981 wander between −15% and +2%, mostly below zero. Far to the right and lower than all of them, a single triangle for the true date sits at −19%." loading="lazy">
<figcaption>Figure 4: How far the count lay from the forecast over 23 months, from 87 false dates and from the true one.</figcaption>
</figure>

<a href="#fig-false" class="quarto-xref">Figure 4</a> is humbling. With no law at all, the count came out on average
5.5% *below* the forecast, and once
14.8% below. Forecasts made this way have tended to
run high over two years. The 95% ranges held the truth
78 times in 87, a little short, though
these tries overlap so much that they are worth only a handful. As
[Seventy Per Cent Sure](/lectures/time-series/scoring/) found, a range has to be
checked.

The true date still stands apart: none of the false ones reaches
19%. But if the forecast ran high by its usual amount in 1983
and 1984 too, the law's share is nearer 15%.

{{% lectures/takeaway %}}

A gap between forecast and count is an effect of the law plus the error of the
forecast. False dates show how large that error tends to be.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
# gap after month k: what happened against the forecast from k
gap_after <- function(k, series = y) {
  f <- usual_model(series[1:k])
  p <- predict(f, n.ahead = 23)
  100 * (sum(exp(series[k + 1:23])) / sum(exp(p$pred)) - 1)
}
jan81 <- which(month == as.Date("1981-01-01"))
two_early <- gap_after(jan81)
f81 <- usual_model(y[1:jan81])
at81 <- c(forecast = sum(exp(predict(f81, n.ahead = 23)$pred)),
  happened = sum(belts$drivers[jan81 + 1:23]))
round(c(at81, percent = two_early), 1)
```

    forecast happened  percent 
     37130.5  37135.0      0.0 

``` r
starts <- 60:(before[length(before)] - 23)
false <- t(sapply(starts, function(k) {
  f <- usual_model(y[1:k])
  p <- predict(f, n.ahead = 23)
  seen <- sum(exp(y[k + 1:23]))
  range <- quantile(colSums(futures(f, draws = 4000)),
    c(0.025, 0.975))
  c(gap = 100 * (seen / sum(exp(p$pred)) - 1),
    held = seen >= range[[1]] && seen <= range[[2]])
}))
round(c(tries = length(starts), mean = mean(false[, "gap"]),
  lowest = min(false[, "gap"]), highest = max(false[, "gap"]),
  ranges_held = sum(false[, "held"])), 1)
```

          tries        mean      lowest     highest ranges_held 
           87.0        -5.5       -14.8         2.2        78.0 

``` r
# the fall, once the forecast's usual miss is taken out
usual_miss <- mean(false[, "gap"])
corrected <- -100 * ((1 + gap_pct / 100) / (1 + usual_miss / 100) - 1)
round(corrected, 1)
```

    [1] 14.8

``` r
dots <- data.frame(start = month[c(starts + 1, after[1])],
  gap = c(false[, "gap"], gap_pct),
  date = rep(c("False date", "The law"), c(length(starts), 1)))
ggplot(dots, aes(start, gap, colour = date, shape = date)) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_point(aes(size = date)) +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(NULL, values = c(16, 17)) +
  scale_size_manual(NULL, values = c(1.6, 4)) +
  labs(x = "First month forecast", y = "Count against forecast (%)")
```

{{% /lectures/code %}}

## Ask people who wore no belt

A forecast knows nothing of 1983, not even whether the winter was mild.
Other people in the same traffic would feel it.

The law named the driver and the front seat. People in the back did
not have to wear anything. A series like that, which shares the roads and the
weather and is not touched by the change, is a **control series**.[^4]

{{% lectures/walkthrough id="2" %}}
How many drivers, for each passenger hurt in the back?
<!--slot-->

1.  Before the law, February 1981 to December 1982: 37,135 drivers and
    9,026 rear passengers were hurt.

    37,135 / 9,026 = 4.114 drivers for each

2.  In the same months two years later, with the law.

    30,399 / 9,378 = 3.242 drivers for each

3.  Had drivers kept pace with the back seat, there would have been this many,
    keeping all the decimals.

    9,378 × 4.114 = 38,583

4.  Set the count against it.

    30,399 / 38,583 = 0.79

{{% lectures/result %}}

Set against the back seat, drivers hurt fell by
21%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
past <- which(month >= as.Date("1981-02-01") &
  month <= as.Date("1982-12-01")) # the same 23 months
d <- c(sum(belts$drivers[past]), sum(belts$drivers[after]))
r <- c(sum(belts$rear[past]), sum(belts$rear[after]))
expected <- r[2] * d[1] / r[1]
c(drivers = d, rear = r)
```

    drivers1 drivers2    rear1    rear2 
       37135    30399     9026     9378 

``` r
round(c(per_rear = d / r, expected = expected,
  percent = 100 * (d[2] / expected - 1)), 2)
```

    per_rear1 per_rear2  expected   percent 
         4.11      3.24  38583.21    -21.21 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The same idea works over the whole record. <a href="#fig-ratio" class="quarto-xref">Figure 5</a> shows the number of
drivers for each rear passenger, year by year. Both counts went up and down,
yet the ratio kept near the same level until the law.

<figure id="fig-ratio">
<img src="figures/fig-ratio-1.svg" alt="A dot for each year from 1969 to 1984. From 1969 to 1982 the dots stay between 4.1 and 4.5. In 1983 and 1984 they drop to 3.4 and 3.2." loading="lazy">
<figcaption>Figure 5: Drivers hurt for each rear passenger hurt, year by year. The law covers all of 1983 but January.</figcaption>
</figure>

With the law inside a model for this ratio, drivers come out
24% lower (21% to
27%). And false dates no longer lean to one side: their
average is +0.2%, between
−5% and +7%. The control took
away the forecast's bad habit. <a href="#tbl-answers" class="quarto-xref">Table 1</a> sets the answers side by side.

{{% lectures/table id="tbl-answers" %}}

<div class="table-scroll">

| Stand-in                  | Fewer | 95% interval |
|:--------------------------|------:|-------------:|
| Forecast from before      |   19% |     10 to 28 |
| Law inside the model      |   20% |     12 to 27 |
| ... with petrol, distance |   18% |     11 to 24 |
| Rear seat as control      |   24% |     21 to 27 |

</div>

<!--slot-->
Table 1: Car drivers killed or seriously hurt: percent fewer with the law, by what stands in for the missing world.
{{% /lectures/table %}}
{{% lectures/deeper %}}
What a control takes for granted, and other people hurt
<!--slot-->

With \(D_t\) drivers and \(R_t\) rear passengers, the model is fitted to

$$\log \frac{D_t}{R_t} = b \, \text{step}_t + \eta_t$$

The step \(b\) is the change in drivers beyond the change in rear passengers.
It is the law's effect only if the law left rear passengers alone, and if
everything else moves both counts in the same proportion. The two series
follow each other only loosely (correlation of their monthly logarithms before
the law 0.43). Lopez Bernal and
colleagues advise choosing controls by asking which other events each one could
rule out.

The same tools for the front seat passengers and for drivers who died:

Front seat passengers hurt fell by 28%
(19% to 36%). Drivers killed numbered
2,306 against a forecast of 2,772 (95%
interval for the difference: 197 to
821 fewer). For deaths too, forecasts from false dates ran high. The model for deaths leaves a little
memory behind.

The data also count van drivers who died. They are a poor control, because the
rules applied to vans too, except for example on local delivery rounds.

Another common way, **segmented regression**, fits straight lines before and
after. [Before and After the Rule](/lectures/community-epidemiology/evaluation/) works it
through.

{{% lectures/code %}}

``` r
front <- effect(with_law(cbind(step = law), log(belts$front)),
  "step")
round(front, 1)
```

    [1] -28.1 -36.2 -18.9

``` r
killed <- log(belts$DriversKilled)
old_killed <- usual_model(killed[before])
killed_without <- colSums(futures(old_killed))
killed_forecast <- sum(exp(predict(old_killed, 23)$pred))
killed_seen <- sum(belts$DriversKilled[after])
killed_fewer <- quantile(killed_without - killed_seen,
  c(0.025, 0.975))
round(c(seen = killed_seen, forecast = killed_forecast,
  killed_fewer))
```

        seen forecast     2.5%    97.5% 
        2306     2772      197      821 

``` r
round(mean(sapply(starts, gap_after, series = killed)), 1)
```

    [1] -5.1

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ratio <- log(belts$drivers / belts$rear)
ratio_step <- effect(with_law(cbind(step = law), ratio), "step")
round(ratio_step, 1)
```

    [1] -24.0 -27.3 -20.6

``` r
false_ratio <- sapply(starts, gap_after, series = ratio)
# (here a gap compares sums of monthly ratios)
round(c(mean = mean(false_ratio), lowest = min(false_ratio),
  highest = max(false_ratio)), 1)
```

       mean  lowest highest 
        0.2    -5.0     6.7 

``` r
in_year <- format(month, "%Y")
per_year <- as.vector(tapply(belts$drivers, in_year, sum) /
  tapply(belts$rear, in_year, sum))
years <- data.frame(year = 1969:1984, per_year)
ggplot(years, aes(year, per_year)) +
  geom_vline(xintercept = 1982.5, linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 0.6) +
  geom_point(colour = "#0f7981", size = 2.2) +
  scale_y_continuous(limits = c(0, 5)) +
  labs(x = NULL, y = "Drivers per rear\npassenger")
```

{{% lectures/then %}}
What a control takes for granted, and other people hurt
{{% /lectures/then %}}
{{% /lectures/code %}}

## Something else changed that day

The method needs one thing above all: that **nothing else changed at that
moment**. The law books say otherwise.

On the same 31 January, another rule began. A child under 14 could no longer
ride in the front without a belt or a child seat, with a few
exceptions.[^5] A child who had neither now belonged in the back. And on
6 May, three months later, new drink-driving rules came into force.[^6]

The drink rules cannot explain February to April, when the gap was already
there. They may well share in what came after.

The children matter for our control. Look at the back seat on its own.

Rear passengers hurt were +4.6% against their forecast
(−6% to +15%, a 95% interval). That
sounds like nothing. But false dates for the back seat gave
−7% on average, and never more than
+3%. So the back seat did worse than we had reason to
expect. (The model for the back seat leaves some memory behind, so
read these ranges as rough.)

Moved children could do that. So could drivers who felt safe in a belt and took
more risks, an idea called **risk compensation**. Or it was something else.
These counts cannot choose. If the new rules raised the back seat numbers, the
control makes the belt law look better for drivers than it was.

{{% lectures/code %}}

``` r
back <- log(belts$rear)
old_back <- usual_model(back[before])
back_without <- colSums(futures(old_back))
back_seen <- sum(belts$rear[after])
back_gap <- 100 * (back_seen /
  sum(exp(predict(old_back, 23)$pred)) - 1)
back_range <- 100 * (back_seen /
  quantile(back_without, c(0.975, 0.025)) - 1)
false_back <- sapply(starts, gap_after, series = back)
round(c(gap = back_gap, back_range, false_mean = mean(false_back),
  false_highest = max(false_back)), 1)
```

              gap         97.5%          2.5%    false_mean false_highest 
              4.6          -5.6          14.5          -7.1           3.0 

``` r
left_back <- Box.test(residuals(old_back)[-(1:13)], lag = 24,
  type = "Ljung-Box", fitdf = 3)
round(left_back$p.value, 3)
```

    [1] 0.007

{{% /lectures/code %}}

## What the officer can be told

"So, did it work?"

For car drivers, yes, as far as such data can say. Up to the end of 1984, our
estimates of the fall in deaths and serious injuries run from about
15 to 24 in every 100, and their intervals
from 10 to 28. No single figure deserves to be
quoted alone. About 470 fewer
drivers died than forecast (plausibly 200 to
820). Fewer passengers beside the driver were
hurt too, though children who moved back may be part of that.

Others at the time did not agree with each other. One researcher reported that
belt wearing rose to about 90%, and that deaths and serious injuries in the
front fell by a quarter in the first year.[^7] Another looked at deaths
from 1976 to 1987, saw a downward trend and little effect of the law, and
offered risk compensation as one explanation.[^8]

Who may not have been helped? Passengers in the back had no new protection, and
their numbers give some cause for worry. Pedestrians and cyclists are not in
our figures at all.

For the forecast to stand in, the past pattern had to carry on, nothing else
could change, and people had to be counted as before. The first was only
roughly true, the second was false, and the third we took on trust.

A law has a date and a purpose. What about a blow that nobody planned? That is
[Deaths Nobody Expected](/lectures/time-series/excess/).

[^1]: The Motor Vehicles (Wearing of Seat Belts) Regulations 1982, S.I.
    1982/1203, in operation from 31 January 1983:
    <https://www.legislation.gov.uk/uksi/1982/1203/made>. Regulation 4 covers
    the driver and the seats beside the driver, and no others.

[^2]: The data set *Seatbelts* that comes with R. They were studied, with
    other road users, by Harvey, A. C., & Durbin, J. (1986). The effects of
    seat belt legislation on British road casualties: a case study in
    structural time series modelling. *Journal of the Royal Statistical
    Society. Series A*, 149(3), 187. <https://doi.org/10.2307/2981553>

[^3]: Lopez Bernal, J., Cummins, S., & Gasparrini, A. (2017). Interrupted
    time series regression for the evaluation of public health interventions:
    a tutorial. *International Journal of Epidemiology*, 46(1), 348-355.
    <https://doi.org/10.1093/ije/dyw098>. With ARIMA models: Schaffer, A. L.,
    Dobbins, T. A., & Pearson, S. A. (2021). *BMC Medical Research
    Methodology*, 21, 58. <https://doi.org/10.1186/s12874-021-01235-8>

[^4]: Lopez Bernal, J., Cummins, S., & Gasparrini, A. (2018). The use of
    controls in interrupted time series studies of public health interventions.
    *International Journal of Epidemiology*, 47(6), 2082-2093.
    <https://doi.org/10.1093/ije/dyy135>

[^5]: The Motor Vehicles (Wearing of Seat Belts by Children)
    Regulations 1982, S.I. 1982/1342:
    <https://www.legislation.gov.uk/uksi/1982/1342>. The rule itself is section
    28 of the Transport Act 1981.

[^6]: The Transport Act 1981 (Commencement No. 9) Order 1983, S.I.
    1983/576: <https://www.legislation.gov.uk/uksi/1983/576>.

[^7]: MacKay, M. (1987). Seat belt legislation in Britain. *The Journal of
    Trauma*, 27(7), 759-762.
    <https://doi.org/10.1097/00005373-198707000-00012>

[^8]: McCarthy, M. (1989). The benefit of seat belt legislation in the
    United Kingdom. *Journal of Epidemiology and Community Health*, 43(3),
    218-222. <https://doi.org/10.1136/jech.43.3.218>. A study of injuries to
    cyclists and pedestrians found little if any sign that they paid for it:
    Shannon, H. S., & Szatmari, P. (1994). *Accident Analysis & Prevention*,
    26(6), 803-805. <https://doi.org/10.1016/0001-4575(94)90056-6>
