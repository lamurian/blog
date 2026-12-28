---
title: Seventy Per Cent Sure
description: >-
  A wide forecast range looks like a shrug. We count how often ranges for dengue
  in Indonesia held the truth, charge each one for its width and its misses, and
  see why a fair score rewards honesty.
date: 2021-05-08T00:00:00.000Z
weight: 60
tags:
  - time-series
  - forecasting
  - uncertainty
  - dengue
  - r
math: true
params:
  kind: lecture
---


"Between 5,000 and 18,000," the doctor reads.
"That is not a forecast. That is a shrug."

The doctor is holding [the hospital's form](/lectures/time-series/order/), which
asks how many beds to keep free. Beside December 2025 you have pencilled a range
of cases, because you cannot yet speak of beds. The doctor would like the range
narrower, which is reasonable. Before touching it we ask
**how sure a forecast is, and who checks**.

The range counts reported cases of dengue, a virus that mosquitoes carry, in all
of Indonesia. You worked it out from the district health officer's sheet of
monthly reports, 2015 to 2024, which has no figure for February 2016 or
September 2020.[^1]

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
monthly <- as.vector(tapply(dengue$cases,
  list(dengue$month, dengue$year), sum))
month <- seq(as.Date("2015-01-01"), by = "month",
  length.out = length(monthly))
y <- log(monthly)
gap <- which(is.na(y))
# the model of "Two Kinds of Memory", on logarithms
model <- function(x) {
  # blank months can lead the search astray: start in three places
  starts <- list(c(0, 0, 0), c(0.5, 0, -0.5), c(1, -0.3, -0.5))
  fits <- lapply(starts, function(s) {
    tryCatch(suppressWarnings(
      arima(x, order = c(2, 0, 0), init = s,
            seasonal = list(order = c(0, 1, 1), period = 12),
            optim.control = list(maxit = 1000))),
      error = function(e) NULL) # a search that broke down
  })
  fits <- Filter(Negate(is.null), fits)
  fits[[which.max(sapply(fits, function(f) f$loglik))]]
}
ahead <- predict(model(y), n.ahead = 12)
# the middle 70% for December 2025
shrug <- exp(ahead$pred[12] + qnorm(c(0.15, 0.85)) * ahead$se[12])
round(shrug)
```

    [1]  5249 18155

{{% /lectures/code %}}

## Seventy per cent sure means something

A weather report says "a 70% chance of rain". It does not say whether it will
rain, yet it can be checked, because about seven in ten of the days with that
label should be wet.

Cases can be forecast the same way. Instead of one number, we share our
belief among all the counts that could happen. This is a **forecast
distribution**.

Stand at the end of February 2021 and ask about March. We use the model chosen
in [Two Kinds of Memory](/lectures/time-series/arima/). It compares each month
with the same month a year before, lets the last two months echo, and lets the
surprise of a year ago ripple back. <a href="#fig-one" class="quarto-xref">Figure 1</a> shows what it believes.

<figure id="fig-one">
<img src="figures/fig-one-1.svg" alt="A hill-shaped curve over possible case counts for March 2021, highest near 4,400. Three nested shaded bands cover the middle of the hill, the widest from 3,208 to 5,976. A vertical dashed line at 5,712, what happened, stands far down the right slope, outside the middle band but inside the widest one." loading="lazy">
<figcaption>Figure 1: The forecast for March 2021, made at the end of February. Higher means more believable. The bands hold the middle 50, 70 and 90 in 100, and the dashed line is what happened.</figcaption>
</figure>

The middle of the forecast is 4,379, and the truth is as likely
to fall above it as below. The band that holds 70 in 100 runs from
3,599 to 5,327. That is a **70% range**, one
with seven chances in ten.

Each end is a **quantile**: a number that the truth should stay below with a
stated chance, here 15 and 85 in 100.

March brought 5,712 cases, above the range. That alone does not
make the forecast wrong, since a 70% range promises to miss 3 times in 10.

{{% lectures/code %}}

``` r
probs <- c(0.05, 0.1, 0.15, 0.25, 0.5, 0.75, 0.85, 0.9, 0.95)
now <- 74 # the end of February 2021
p <- predict(model(y[1:now]), n.ahead = 1)
mid <- p$pred[1] # forecast and its spread, on the log scale
se <- p$se[1]
march <- round(exp(mid + qnorm(probs) * se))
names(march) <- probs
march
```

    0.05  0.1 0.15 0.25  0.5 0.75 0.85  0.9 0.95 
    3208 3436 3599 3854 4379 4974 5327 5580 5976 

``` r
truth_march <- monthly[now + 1]
truth_march
```

    [1] 5712

``` r
x <- seq(1800, 9000, by = 10)
belief <- data.frame(cases = x, height = dlnorm(x, mid, se))
band <- function(lo, hi) {
  belief[x >= march[[lo]] & x <= march[[hi]], ]
}
ggplot(belief, aes(cases, height)) +
  geom_area(data = band("0.05", "0.95"), fill = "#0f7981",
            alpha = 0.2) +
  geom_area(data = band("0.15", "0.85"), fill = "#0f7981",
            alpha = 0.3) +
  geom_area(data = band("0.25", "0.75"), fill = "#0f7981",
            alpha = 0.4) +
  geom_line(linewidth = 0.8) +
  geom_vline(xintercept = truth_march, linetype = "dashed",
             linewidth = 0.9) +
  annotate("text", x = truth_march + 200, y = max(belief$height),
           label = "what\nhappened", hjust = 0, vjust = 1,
           lineheight = 0.9) +
  labs(x = "Reported cases in March 2021", y = "Belief") +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## Count the promises kept

So we check it many times. Stand at the end of each month from December 2019 to
November 2024, fit the model to what had happened by then, forecast the next
month, and only then look at the answer. This is the **rolling origin** of
[Same as Last Year?](/lectures/statistics/time/).

{{% lectures/deeper %}}
How each range was built
<!--slot-->

Four forecasters run from the same starting points. Each gives nine quantiles,
for one to twelve months ahead. The model is fitted afresh every time, and with
blank months its search can stop in the wrong place without a word, as
[Two Kinds of Memory](/lectures/time-series/arima/) shows. So we start it in
three places and keep the likeliest fit.

The two simple guesses have no formula for a range, so they borrow one from
their record. "Same as last month" asks how much the count has changed over \(h\)
months in the past, and lays those changes around the latest count. "Same month
a year earlier" does the same with changes over twelve months. At \(h = 12\) the
two are one forecaster.

ARIMA and [exponential smoothing](/lectures/time-series/smoothing/), here with a
season and no trend, use their own formulas: a normal curve for the logarithm of
the count. Quantiles survive the way back from logarithms, so we simply take the
exponential. An average would not survive it.

The blanks are never scored. ARIMA is given them as blanks, and the others fill
them from months already known.

{{% lectures/code %}}

``` r
carried <- y # the simple guesses copy over a blank
for (i in gap) carried[i] <- carried[i - 1]
fill <- function(x) { # for smoothing: use only months known
  for (i in which(is.na(x))) {
    x[i] <- if (i < length(x)) mean(x[i + c(-1, 1)]) else x[i - 1]
  }
  x
}
forecast_from <- function(now) {
  x <- y[1:now] # all that is known
  h <- 1:12
  bell <- function(mid, se) { # quantiles of a normal forecast
    exp(outer(as.vector(se), qnorm(probs)) + as.vector(mid))
  }
  record <- function(base, apart) { # quantiles of past changes
    t(sapply(h, function(k) base[k] +
      quantile(diff(x, lag = apart(k)), probs, na.rm = TRUE)))
  }
  last <- exp(record(rep(carried[now], 12), function(k) k))
  year <- exp(record(carried[now + h - 12], function(k) 12))
  p <- predict(model(x), n.ahead = 12)
  s <- HoltWinters(ts(fill(x), frequency = 12), beta = FALSE)
  w <- predict(s, n.ahead = 12, prediction.interval = TRUE)
  smooth <- bell(w[, "fit"],
    (w[, "upr"] - w[, "fit"]) / qnorm(0.975))
  all4 <- list(last = last, year = year,
    arima = bell(p$pred, p$se), smooth = smooth)
  lapply(all4, function(q) {
    colnames(q) <- probs
    q
  })
}
stand <- 49:119 # at least four years known
made <- lapply(stand, forecast_from)
# the months from 2020 on that have a count
targets <- which(!is.na(monthly) & seq_along(monthly) > 60)
truth <- monthly[targets]
# one method, h months ahead: a row for each target month
get <- function(method, h) {
  t(sapply(targets, function(at) {
    made[[at - h - stand[1] + 1]][[method]][h, ]
  }))
}
methods <- c(last = "last", year = "year", arima = "arima",
             smooth = "smooth")
q1 <- lapply(methods, get, h = 1)
q1$average <- Reduce("+", q1) / 4
length(truth)
```

    [1] 59

{{% /lectures/code %}}
{{% /lectures/deeper %}}

That gives 59 forecasts one month ahead, since the blank month
cannot be marked. <a href="#fig-record" class="quarto-xref">Figure 2</a> shows every 70% range with its answer.

<figure id="fig-record">
<img src="figures/fig-record-1.svg" alt="Short vertical lines, one for each month from 2020 to 2024, with a mark for the true count, on a scale from about 2,000 to 40,000 cases. Most marks are dots on their lines. 19 are triangles above or below their line, several of them in runs, such as early 2021, late 2021 and early 2022." loading="lazy">
<figcaption>Figure 2: ARIMA, one month ahead. Each line is a 70% range and each mark the count that came. The 19 triangles fell outside.</figcaption>
</figure>
{{% lectures/keynumber %}}
68%
<!--slot-->

of the "seventy per cent" ranges held the truth: 40 of
59.

{{% /lectures/keynumber %}}

The share of ranges that hold the truth is the **coverage**. We promised 70 and
delivered 68. Neighbouring months hang together, so
luck has much room: plausible values run from 44% to
85% (a rough 95% interval).

Two things flatter us. Our sheet is the final one, while in real life the latest
months [arrive late and incomplete](/lectures/community-epidemiology/surveillance/). And the
shape of the model was chosen by people who had seen all ten years.

"Still, close to seventy," says the doctor. "Your ranges are honest, so tighten
the one on the form." The 68 comes from forecasts one
month ahead, though, and December 2025 lies a year beyond the end of the sheet.

Coverage is also easy to cheat. A rogue forecaster says "between 0 and a
million" seven months in ten, and "between 0 and 1" in the other three. That is
70% coverage from somebody who knows nothing. A score must charge for width too.

{{% lectures/code %}}

``` r
ar <- q1$arima
inside <- truth >= ar[, "0.15"] & truth <= ar[, "0.85"]
c(held = sum(inside), of = length(inside))
```

    held   of 
      40   59 

``` r
# months hang together: draw blocks of 12 months, many times
set.seed(1)
blocks <- replicate(5000, {
  first <- sample(length(truth) - 11, 5, replace = TRUE)
  (rep(first, each = 12) + 0:11)[seq_along(truth)]
})
range95 <- function(v) {
  means <- apply(blocks, 2, function(i) mean(v[i]))
  quantile(means, c(0.025, 0.975))
}
held_range <- range95(inside)
round(held_range, 2)
```

     2.5% 97.5% 
     0.44  0.85 

``` r
record <- data.frame(month = month[targets], truth = truth,
  low = ar[, "0.15"], high = ar[, "0.85"],
  verdict = factor(ifelse(inside, "Inside", "Outside"),
                   levels = c("Inside", "Outside")))
ggplot(record, aes(month)) +
  geom_linerange(aes(ymin = low / 1000, ymax = high / 1000),
                 colour = "#80868d", linewidth = 1.2) +
  geom_point(aes(y = truth / 1000, colour = verdict,
                 shape = verdict), size = 2) +
  scale_colour_manual(NULL, values = c("#0f7981", "#8a4b00")) +
  scale_shape_manual(NULL, values = c(16, 17)) +
  scale_y_log10(breaks = c(2, 5, 10, 20, 40)) +
  labs(x = NULL, y = "Cases (thousands)")
```

{{% /lectures/code %}}

## A miss has a price

Suppose the hospital's form asked for one number that the count should stay below
85 times in 100. To keep you careful, there is a fine afterwards. You pay 0.85
points for every case above your number, and 0.15 points for every case below
it.

On average the cheapest number to name is exactly the one that the truth stays
below 85 times in 100. For the 15 in 100 point, swap the two prices.

This fine is the **pinball loss**, named for the kink in its graph.

{{% lectures/walkthrough id="1" %}}
What does March 2021 charge our forecast?
<!--slot-->

1.  The 15% point was 3,599. The truth, 5,712, came
    above it, where this end pays 0.15 a case.

    0.15 × 2,113 = 316.95

2.  The middle was 4,379. It pays 0.5 a case either way.

    0.5 × 1,333 = 666.50

3.  The 85% point was 5,327, and a truth above it is expensive.

    0.85 × 385 = 327.25

{{% lectures/result %}}

The three fines average 436.9 points. The smaller this
average, the better the three numbers were placed.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
pinball <- function(q, y, p) {
  ifelse(y >= q, p * (y - q), (1 - p) * (q - y))
}
three <- march[c("0.15", "0.5", "0.85")]
loss <- pinball(three, truth_march, c(0.15, 0.5, 0.85))
loss
```

      0.15    0.5   0.85 
    316.95 666.50 327.25 

``` r
mean(loss)
```

    [1] 436.9

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A range can also be charged as a whole. First comes its width, so that a shrug
costs something. If the truth lands outside, the miss is added about 6.7 times
over, for a 70% range. This is the **interval score**.

{{% lectures/walkthrough id="2" %}}
What is the whole score of that forecast?
<!--slot-->

1.  The width of the 70% range.

    5,327 − 3,599 = 1,728

2.  The truth missed it by 385. Multiply by 2 / 0.3, which is about
    6.7, and add the width.

    1,728 + 2,567 = 4,295

3.  Blend this with the miss of the middle number. The middle weighs 0.5, the
    range 0.15 (half of 0.3), and we divide by 1.5 (one range and a half).

    0.5 × 1,333 = 666.5

    0.15 × 4,295 = 644.2

    (666.5 + 644.2) / 1.5 = 874

{{% lectures/result %}}

The score is 874, exactly twice the average fine of
436.9.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
interval_score <- function(low, high, y, level) {
  alpha <- 1 - level
  (high - low) +
    2 / alpha * (pmax(low - y, 0) + pmax(y - high, 0))
}
width <- three[[3]] - three[[1]]
miss <- truth_march - three[[3]]
score <- interval_score(three[[1]], three[[3]], truth_march, 0.7)
both <- (0.5 * abs(truth_march - three[[2]]) + 0.15 * score) / 1.5
c(width = width, miss = miss, interval = score, weighted = both)
```

       width     miss interval weighted 
    1728.000  385.000 4294.667  873.800 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This blend is the **weighted interval score**.[^2] Read it as a miss in
cases with a charge for width, so that it counts both where you aimed and how
unsure you said you were. Lower is better. From here on we use four ranges, 50, 70, 80 and 90%,
in the same recipe.

{{% lectures/deeper %}}
The scores written out, and a check
<!--slot-->

For a quantile \(q\) at level \(p\) and a truth <span class="lc-nowrap">\(y\),</span> the pinball loss is

$$\begin{aligned}
L_p &= p \, (y - q) && (y \ge q) \\
L_p &= (1 - p)(q - y) && (y < q)
\end{aligned}$$

Some books double it.[^3] For a range from \(l\) to \(u\) that should hold the
truth with chance <span class="lc-nowrap">\(1 - \alpha\),</span>

$$\begin{aligned}
\text{IS}_\alpha = {} & (u - l) \\
 & {} + \tfrac{2}{\alpha} \, \max(l - y, \, 0) \\
 & {} + \tfrac{2}{\alpha} \, \max(y - u, \, 0)
\end{aligned}$$

With a median \(m\) and \(K\) ranges, Bracher and colleagues propose

$$\text{WIS} = \frac{\tfrac12 |y - m| + \sum_{k=1}^{K}
\tfrac{\alpha_k}{2} \text{IS}_{\alpha_k}}{K + \tfrac12}$$

Since \(\tfrac{\alpha}{2} \text{IS}_\alpha\) equals the two pinball losses of
the ends added together, WIS is twice the average pinball loss of all
\(2K + 1\) quantiles. Both routes for March, now with four ranges:

The two routes agree at 625.2, and the race, which does not
round the quantiles to whole cases, finds the same to within a case.

**Why the fine finds the quantile.** Call \(F(q)\) the chance that the truth is
at or below <span class="lc-nowrap">\(q\).</span> Raise \(q\) by one case. With chance \(F(q)\) you now pay
\(1 - p\) more, and with chance \(1 - F(q)\) you pay \(p\) less. The expected
change is

$$\begin{aligned}
& (1 - p) \, F(q) - p \, (1 - F(q)) \\
& \quad = F(q) - p
\end{aligned}$$

It is negative while \(F(q) < p\) and positive after, so the average fine is
lowest where <span class="lc-nowrap">\(F(q) = p\).</span>

{{% lectures/code %}}

``` r
wis <- function(q, y) { # q: a row of nine quantiles each time
  q <- rbind(q)
  total <- 0
  for (j in seq_along(probs)) {
    total <- total + pinball(q[, j], y, probs[j])
  }
  2 * total / length(probs)
}
ends <- function(low, high, level) {
  interval_score(march[[low]], march[[high]], truth_march, level)
}
alpha <- c(0.5, 0.3, 0.2, 0.1)
is <- c(ends("0.25", "0.75", 0.5), ends("0.15", "0.85", 0.7),
        ends("0.1", "0.9", 0.8), ends("0.05", "0.95", 0.9))
by_ranges <- (0.5 * abs(truth_march - march[["0.5"]]) +
  sum(alpha / 2 * is)) / 4.5
c(by_ranges = by_ranges, by_pinball = wis(march, truth_march),
  in_race = wis(q1$arima[targets == now + 1, ], truth_march))
```

     by_ranges by_pinball    in_race 
      625.2222   625.2222   625.3270 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Honesty gets the best score

A good score should reward the truth more than it rewards sounding sure. Real
months never show what the right range was, so we **simulate** a world where each month's count is
drawn from a bell curve of our choosing, on the log scale, with middle 10,000.

Every forecaster there knows the middle. The honest one states the true spread.
The boaster states a spread half as wide, and the timid one twice as wide.

<figure id="fig-honest">
<img src="figures/fig-honest-1.svg" alt="A U-shaped curve of average score against the stated spread, from a quarter to three times the true one. It is lowest, near 1,184, at the true spread. It rises to about 1,363 at half the spread, 1,542 at double, and higher further out." loading="lazy">
<figcaption>Figure 3: Simulated months. The average score of a forecaster who states a narrower or a wider spread than the true one. The honest spread scores lowest, which is best.</figcaption>
</figure>

The boaster's "70%" ranges held only 40% of the months, and
<a href="#fig-honest" class="quarto-xref">Figure 3</a> shows the price: an average score
15% worse than the honest one. Yet
the boaster scored better in 51% of single months. A forecaster
who sounds sure often looks good on the day and loses over many months. The rogue
fares far worse. Its coverage is 70%, and its interval score
is 722,000, against 8,000 for
the honest range.

A score with this property is a **proper score**,[^4] which means that on
average nothing scores better than reporting what you really believe. So we judge
it over many forecasts and never over one. Other proper scores look at the whole
curve.

{{% lectures/deeper %}}
Two more proper scores: CRPS and the logarithmic score
<!--slot-->

The **continuous ranked probability score** (CRPS) compares the whole forecast
with what happened. Draw the chance \(F(x)\) that the count is at most <span class="lc-nowrap">\(x\).</span> A
perfect forecast would be a step, jumping from 0 to 1 at the truth <span class="lc-nowrap">\(y\).</span> CRPS
collects the squared gap between the two. With \(s(x)\) for the step,

$$\text{CRPS} = \int (F(x) - s(x))^2 \, dx$$

<figure id="fig-crps">
<img src="figures/fig-crps-1.svg" alt="Two panels over case counts from 2,000 to 8,000. In the upper one a smooth S-shaped curve rises from 0 to 1, and a sharp step jumps at 5,712. In the lower one the squared gap grows from 0 to a peak just left of the step and falls away quickly to the right. It is shaded." loading="lazy">
<figcaption>Figure 4: March 2021. Top: the forecast as a rising curve and the truth as a step. Bottom: the gap between them, squared. The shaded area is the CRPS.</figcaption>
</figure>

The area is 864 cases. It equals twice the pinball loss averaged over
all levels. With many evenly spaced ranges, WIS closes in on it. Our four,
crowded towards the tails, give only 625 here.

The **logarithmic score** asks only how much belief sat on the very count that
came, and takes minus its logarithm. Lower is better. It punishes a surprise
far out in the tail much harder than CRPS does, and it needs the whole curve,
not a few quantiles.

In the simulated world it too puts the honest forecaster first. About the other
two the scores disagree: the logarithmic score ranks the boaster last, the
weighted interval score ranks the timid one last. Choose the score before you
see the results.

{{% lectures/code %}}

``` r
grid <- seq(500, 15000, by = 1)
Fx <- plnorm(grid, mid, se)
step <- as.numeric(grid >= truth_march)
crps <- sum((Fx - step)^2) # one case wide each
# twice the average pinball loss over 999 quantiles
many <- (1:999) / 1000
dense <- 2 * mean(pinball(qlnorm(many, mid, se),
                          truth_march, many))
c(crps = crps, dense = dense, three_ranges = by_ranges)
```

            crps        dense three_ranges 
        864.3633     865.6472     625.2222 

``` r
show <- grid >= 2000 & grid <= 8000
parts <- c("Forecast and what happened", "Gap, squared")
top_panel <- data.frame(x = grid[show], value = Fx[show],
  part = factor(parts[1], parts))
stair <- data.frame(x = grid[show], value = step[show],
  part = factor(parts[1], parts))
gap_panel <- data.frame(x = grid[show],
  value = ((Fx - step)^2)[show], part = factor(parts[2], parts))
ggplot(mapping = aes(x, value)) +
  geom_line(data = top_panel, colour = "#0f7981",
            linewidth = 1) +
  geom_line(data = stair, linetype = "dashed", linewidth = 0.8) +
  geom_area(data = gap_panel, fill = "#8a4b00", alpha = 0.45) +
  facet_wrap(~part, ncol = 1, scales = "free_y") +
  labs(x = "Reported cases in March 2021", y = NULL)
```

``` r
logs <- function(k) {
  -mean(dlnorm(world, log(10000), 0.25 * k, log = TRUE))
}
c(march = -dlnorm(truth_march, mid, se, log = TRUE))
```

       march 
    8.891801 

``` r
round(sapply(three_k, logs), 2)
```

    boaster  honest   timid 
      10.06    9.25    9.56 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(70)
# simulated: median 10,000, spread 0.25 on the log scale
world <- rlnorm(100000, log(10000), 0.25)
claim <- function(k) {
  setNames(qlnorm(probs, log(10000), 0.25 * k), probs)
}
scores <- function(k) wis(claim(k), world)
true_low <- claim(1)[["0.15"]]
true_high <- claim(1)[["0.85"]]
held_by <- function(k) {
  q <- claim(k)
  mean(world >= q[["0.15"]] & world <= q[["0.85"]])
}
widths <- c(0.25, 0.4, 0.5, 0.65, 0.8, 1, 1.25, 1.6, 2, 2.5, 3)
average <- sapply(widths, function(k) mean(scores(k)))
three_k <- c(boaster = 0.5, honest = 1, timid = 2)
seen <- sapply(three_k, function(k) {
  c(score = mean(scores(k)), held = held_by(k))
})
round(seen, 2)
```

          boaster  honest   timid
    score 1363.32 1183.59 1541.93
    held     0.40    0.70    0.96

``` r
boaster_wins <- mean(scores(0.5) < scores(1))
boaster_wins
```

    [1] 0.50909

``` r
# the rogue: 70% of the time 0 to a million, else 0 to 1
wide <- runif(length(world)) < 0.7
top <- ifelse(wide, 1e6, 1)
rogue <- c(held = mean(world <= top),
  score = mean(interval_score(0, top, world, 0.7)),
  honest = mean(interval_score(true_low, true_high, world, 0.7)))
round(rogue, 2)
```

         held     score    honest 
         0.70 722472.56   8056.17 

``` r
curve <- data.frame(width = widths, score = average)
ggplot(curve, aes(width, score)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = curve[curve$width %in% three_k, ], size = 3) +
  annotate("text", x = c(0.5, 1, 2), y = c(1650, 1500, 1750),
           label = c("boaster", "honest", "timid")) +
  scale_x_log10(breaks = c(0.25, 0.5, 1, 2, 3),
                labels = c("\u00bc", "\u00bd", "true", "2", "3")) +
  labs(x = "Stated spread (times the true one)",
       y = "Average score")
```

{{% lectures/then %}}
Two more proper scores: CRPS and the logarithmic score
{{% /lectures/then %}}
{{% /lectures/code %}}

## The race, this time with ranges

Now four forecasters run over the same 59 months. "Same as last
month" and "same month a year earlier" take their ranges from how counts changed
in the past. ARIMA and exponential smoothing take theirs from their formulas. A
fifth entry is the **average**: for each quantile, the mean of the four
numbers.

{{% lectures/table id="tbl-race" %}}

<div class="table-scroll">

| Forecaster         | Score | Held | Width |
|:-------------------|------:|-----:|------:|
| ARIMA              | 1,052 |   40 |   1.5 |
| Average of four    | 1,385 |   48 |   2.0 |
| Same as last month | 1,509 |   40 |   1.6 |
| Smoothing          | 1,716 |   40 |   1.7 |
| A year earlier     | 3,800 |   41 |   4.6 |

</div>

<!--slot-->
Table 1: One month ahead, 59 months. A lower score is better. A 70% range should hold about 41 of them. Width is the upper end divided by the lower, in a typical month.
{{% /lectures/table %}}

In <a href="#tbl-race" class="quarto-xref">Table 1</a> ARIMA comes first. It beats smoothing clearly, by
664 cases, with plausible values from
404 to 1,113. Its lead over "same
as last month" could be luck.

The average comes second, ahead of three of its members, and nobody had to guess
beforehand which member would win.[^5] Its ranges seem too wide,
though, since they held 48 of 59,
partly because one member is very unsure and drags the ends apart.

{{% lectures/deeper %}}
Is the difference real, and other ways to mark
<!--slot-->

The interval for each gap redraws blocks of 12 months, as for the coverage.
With five years there are only about five separate blocks, so read it as rough.

A score in cases is ruled by the big months: an outbreak year counts for far
more than a quiet one. Scoring the logarithms instead marks relative misses,
and Bosse and colleagues argue for it in epidemics.[^6] Here ARIMA still
beats each of the other three members.

Leave out "same month a year earlier" and the average of the rest scores
1,078, close to ARIMA's
1,052. We dropped that member only after looking at
all the answers, so this has had no fair test. To choose members or weights
honestly, choose them at each starting point from the scores known by then.

For a report: say the horizon, the starting points, what was known at each, how
each range was made, the score and the scale it was on, the coverage, and the
number of forecasts behind it.

{{% lectures/code %}}

``` r
# score the logarithms of the counts: a relative miss
on_logs <- sapply(q1, function(q) mean(wis(log(q), log(truth))))
round(sort(on_logs), 3)
```

      arima average  smooth    last    year 
      0.091   0.125   0.133   0.134   0.344 

``` r
year_of <- 2015 + (targets - 1) %/% 12
round(t(sapply(split(seq_along(truth), year_of),
  function(i) colMeans(s1[i, ]))))
```

         last year arima smooth average
    2020 1865 2597   863    911    1087
    2021  904 3663   741    932    1237
    2022 1418 3826  1506   2843    1281
    2023  815 2860   841   1850    1260
    2024 2575 5956  1292   1976    2033

``` r
three <- (q1$last + q1$arima + q1$smooth) / 3
summary1(three)
```

          score        held       width 
    1077.515347   43.000000    1.599186 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
summary1 <- function(q) {
  c(score = mean(wis(q, truth)),
    held = sum(truth >= q[, "0.15"] & truth <= q[, "0.85"]),
    width = median(q[, "0.85"] / q[, "0.15"]))
}
results <- t(sapply(q1, summary1))
results <- results[order(results[, "score"]), ]
round(results, 2)
```

              score held width
    arima   1051.72   40  1.48
    average 1384.72   48  2.04
    last    1509.44   40  1.61
    smooth  1715.64   40  1.72
    year    3800.38   41  4.55

``` r
s1 <- sapply(q1, wis, y = truth)
edges <- sapply(colnames(s1), function(m) {
  d <- s1[, m] - s1[, "arima"]
  c(behind = mean(d), range95(d))
})
round(t(edges))
```

            behind 2.5% 97.5%
    last       458  -21   785
    year      2749 2124  3668
    arima        0    0     0
    smooth     664  404  1113
    average    333   10   567

{{% lectures/then %}}
Is the difference real, and other ways to mark
{{% /lectures/then %}}
{{% /lectures/code %}}

## Further ahead, the promise slips

The range on the form is a year ahead. So we forecast the same months again, from
up to twelve months before.

<figure id="fig-horizon">
<img src="figures/fig-horizon-1.svg" alt="Three lines over 1 to 12 months ahead. Same as last month stays close to the 70% line all the way. ARIMA starts at 68%, drops to 58% at three months and ends at 58%. Smoothing starts near 68%, drops to about 53% at three months and climbs back above 70% near the end." loading="lazy">
<figcaption>Figure 5: The share of 70% ranges that held the truth, by how far ahead. On the horizontal dashed line a range keeps its promise.</figcaption>
</figure>

Three months ahead, smoothing's 70% ranges held only
53% (plausibly 27% to
63%). That is a broken promise, hard to blame on luck.
ARIMA's held 58%, short too, though luck could
explain that. "Same as last month", whose range comes from its own past at
that distance, held 68% (<a href="#fig-horizon" class="quarto-xref">Figure 5</a>).

[Two Kinds of Memory](/lectures/time-series/arima/) drew 80% ranges and did not
check that they hold. One month ahead, 81 in
100 did. Three and twelve months ahead, only
69 and
68 did, short of the promise, though
luck is not ruled out.

Keeping a promise has a price. A year ahead, the upper end of the range for
"same as last month" is 4.6 times the lower. The
pencilled range came from ARIMA. A year ahead its ranges are narrower, typically
3.2 times, and held
58% (plausibly 37% to
75%). The plausible values reach past 70, so we cannot be
sure, but if anything the shrug was too small.

{{% lectures/takeaway %}}

ARIMA's seven-in-ten ranges held 68 times in 100 one
month ahead and 58 a year ahead, which is no
ground for narrowing December 2025.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
shown <- c("arima", "smooth", "last")
# was the truth inside the range from one quantile to another?
within <- function(q, low = "0.15", high = "0.85") {
  truth >= q[, low] & truth <= q[, high]
}
ahead_held <- sapply(shown, function(m) {
  sapply(1:12, function(h) mean(within(get(m, h))))
})
ahead_width <- sapply(shown, function(m) {
  sapply(c(1, 3, 12), function(h) {
    q <- get(m, h)
    median(q[, "0.85"] / q[, "0.15"])
  })
})
round(ahead_held[c(1, 3, 12), ], 2)
```

         arima smooth last
    [1,]  0.68   0.68 0.68
    [2,]  0.58   0.53 0.68
    [3,]  0.58   0.73 0.68

``` r
round(ahead_width, 1)
```

         arima smooth last
    [1,]   1.5    1.7  1.6
    [2,]   2.3    2.5  3.3
    [3,]   3.2    5.8  4.6

``` r
three_months <- range95(within(get("arima", 3)))
smooth_three <- range95(within(get("smooth", 3)))
year_held <- range95(within(get("arima", 12)))
round(rbind(three_months, smooth_three, year_held), 2)
```

                 2.5% 97.5%
    three_months 0.39  0.71
    smooth_three 0.27  0.63
    year_held    0.37  0.75

``` r
# the 80% ranges of "Two Kinds of Memory", 1, 3 and 12 months
held80 <- sapply(c(1, 3, 12), function(h) {
  sum(within(get("arima", h), "0.1", "0.9"))
})
held80
```

    [1] 48 41 40

``` r
who <- c("ARIMA", "Smoothing", "Same as last month")
lines <- data.frame(ahead = rep(1:12, 3),
  held = as.vector(ahead_held),
  who = factor(rep(who, each = 12), levels = who))
ggplot(lines, aes(ahead, held, colour = who, linetype = who)) +
  geom_hline(yintercept = 0.7, linetype = "22") +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  scale_colour_manual(NULL,
    values = c("#0f7981", "#8a4b00", "#161c26")) +
  scale_linetype_manual(NULL,
    values = c("solid", "longdash", "dotdash")) +
  scale_x_continuous(breaks = c(1, 3, 6, 9, 12)) +
  scale_y_continuous(limits = c(0.3, 0.85),
                     labels = function(v) paste0(100 * v, "%")) +
  labs(x = "Months ahead", y = "Ranges that held") +
  guides(colour = guide_legend(nrow = 2),
         linetype = guide_legend(nrow = 2))
```

{{% /lectures/code %}}

## Where did the truth fall?

To judge the whole forecast, cut it into five slices of equal belief and note
which slice the truth fell into. An honest forecaster's slices catch it equally
often.

<figure id="fig-slices">
<img src="figures/fig-slices-1.svg" alt="Three bar charts of five bars each, from the lowest slice to the highest. One month ahead the bars are 8, 7, 14, 12, 18. Three months ahead 12, 6, 12, 10, 19. Twelve months ahead 8, 6, 13, 11, 21. In each the highest slice has the tallest bar." loading="lazy">
<figcaption>Figure 6: Which fifth of ARIMA’s forecast the truth fell into. An honest forecaster would give bars near the dashed line.</figcaption>
</figure>

Each slice should catch about 12 months. Chance alone
easily gives 6 to 18, and more, since neighbouring months
hang together. In <a href="#fig-slices" class="quarto-xref">Figure 6</a> the tallest bar is always the top one, with
18, 19 and 21 months. Cases came in
very high more often than the forecast allowed. One month ahead that is at the
edge of luck. Three months ahead, 17 truths lay above the
70% range and 8 below, so the forecast leans low.

This is **calibration**, which
[the statistics course](/lectures/statistics/selection/) asks of patients' risks.

{{% lectures/code %}}

``` r
fifth <- function(h) {
  q <- get("arima", h)
  mid <- log(q[, "0.5"])
  se <- (log(q[, "0.85"]) - mid) / qnorm(0.85)
  u <- pnorm((log(truth) - mid) / se) # share of belief below
  table(cut(u, seq(0, 1, 0.2)))
}
counts <- sapply(c(1, 3, 12), fifth)
t(counts)
```

         (0,0.2] (0.2,0.4] (0.4,0.6] (0.6,0.8] (0.8,1]
    [1,]       8         7        14        12      18
    [2,]      12         6        12        10      19
    [3,]       8         6        13        11      21

``` r
chance <- qbinom(c(0.025, 0.975), length(truth), 0.2)
chance
```

    [1]  6 18

``` r
# on which side did the 70% ranges miss, 3 and 12 months ahead?
sides <- sapply(c(3, 12), function(h) {
  q <- get("arima", h)
  c(above = sum(truth > q[, "0.85"]),
    below = sum(truth < q[, "0.15"]))
})
sides
```

          [,1] [,2]
    above   17   17
    below    8    8

``` r
panels <- c("1 month ahead", "3 months ahead", "12 months ahead")
slices <- data.frame(slice = rep(1:5, 3),
  months = as.vector(counts),
  panel = factor(rep(panels, each = 5), levels = panels))
ggplot(slices, aes(slice, months)) +
  geom_col(width = 0.75, colour = NA) +
  geom_hline(yintercept = length(truth) / 5, linetype = "22") +
  facet_wrap(~panel, ncol = 1) +
  scale_x_continuous(breaks = 1:5,
    labels = c("very low", "low", "middle", "high",
               "very high")) +
  labs(x = "Slice of the forecast", y = "Months")
```

{{% /lectures/code %}}

## A calmer series keeps its word

[Forgetting Slowly](/lectures/time-series/smoothing/) gave ranges for the weekly
cancer deaths of 2019 in the United States without checking them.[^7] We
check them now, one week ahead and for the whole year from the end of 2018.

{{% lectures/table id="tbl-cancer" %}}

<div class="table-scroll">

| Promise | Should hold | One week ahead | Whole year |
|--------:|------------:|---------------:|-----------:|
|     50% |          26 |             31 |         38 |
|     70% |          36 |             37 |         46 |
|     95% |          49 |             52 |         52 |

</div>

<!--slot-->
Table 2: Weeks of 2019, out of 52, in which the range held the count of cancer deaths.
{{% /lectures/table %}}

One week ahead the 70% ranges held 37 of 52 weeks, which is
71%, as promised. The
95% ranges held every week (<a href="#tbl-cancer" class="quarto-xref">Table 2</a>).

Over the whole year the 50% and 70% ranges held more than promised, but those 52 forecasts start on
one day and share one level, which is close to a single trial.

{{% lectures/code %}}

``` r
weekly <- read.csv("../../data/weekly-deaths.csv")
weekly <- subset(weekly, year <= 2019)
known <- weekly$cancer[weekly$year <= 2018]
hidden <- weekly$cancer[weekly$year == 2019]
smooth <- function(y, a) { # as in "Forgetting Slowly"
  f <- y[1]
  for (t in seq_along(y)[-1]) {
    f[t] <- f[t - 1] + a * (y[t] - f[t - 1])
  }
  c(NA, f)
}
best <- HoltWinters(ts(known), beta = FALSE, gamma = FALSE)$alpha
level <- tail(smooth(known, best), 1)
spread <- sqrt(mean((known - head(smooth(known, best), -1))^2,
                    na.rm = TRUE))
one <- tail(head(smooth(weekly$cancer, best), -1), 52)
grown <- spread * sqrt(1 + (0:51) * best^2)
held <- sapply(c(0.5, 0.7, 0.95), function(promise) {
  z <- qnorm(0.5 + promise / 2)
  c(promise = promise,
    week = sum(abs(hidden - one) <= z * spread),
    year = sum(abs(hidden - level) <= z * grown))
})
held
```

            [,1] [,2]  [,3]
    promise  0.5  0.7  0.95
    week    31.0 37.0 52.00
    year    38.0 46.0 52.00

{{% /lectures/code %}}

## Beside the range

For January 2025 you can write about 27,700 reported cases, with
seven chances in ten for 22,800 to 33,500.
Ranges made this way one month ahead have held 68 times
in 100, but that record does not cover December 2025. So say the chance with the
range, check it from many starting points and report how often it has held.

The doctor, who wanted the range tighter, takes the pencil, writes "held
58 times in 100" beside December 2025 and
leaves it as wide as it was.

{{% lectures/code %}}

``` r
january <- exp(ahead$pred[1] +
  qnorm(c(0.5, 0.15, 0.85)) * ahead$se[1])
round(january)
```

    [1] 27653 22823 33507

{{% /lectures/code %}}

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0).

[^2]: Bracher, J., Ray, E. L., Gneiting, T., & Reich, N. G. (2021).
    Evaluating epidemic forecasts in an interval format. *PLOS Computational
    Biology*, 17(2), e1008618. <https://doi.org/10.1371/journal.pcbi.1008618>

[^3]: Further reading: Hyndman, R. J., & Athanasopoulos, G. (2021).
    *Forecasting: Principles and Practice* (3rd ed.). OTexts. Section 5.9 scores
    forecast distributions: <https://otexts.com/fpp3/distaccuracy.html>.

[^4]: Gneiting, T., & Raftery, A. E. (2007). Strictly proper scoring
    rules, prediction, and estimation. *Journal of the American Statistical
    Association*, 102(477), 359-378.
    <https://doi.org/10.1198/016214506000001437>

[^5]: Wang, X., Hyndman, R. J., Li, F., & Kang, Y. (2023). Forecast
    combinations: an over 50-year review. *International Journal of
    Forecasting*, 39(4), 1518-1547.
    <https://doi.org/10.1016/j.ijforecast.2022.11.005>

[^6]: Bosse, N. I., Abbott, S., Cori, A., van Leeuwen, E., Bracher, J., &
    Funk, S. (2023). Scoring epidemiological forecasts on transformed scales.
    *PLOS Computational Biology*, 19(8), e1011393.
    <https://doi.org/10.1371/journal.pcbi.1011393>

[^7]: National Center for Health Statistics. Weekly counts of deaths by
    state and select causes, 2014-2019, final counts by the week in which the
    deaths occurred. Public domain, <https://data.cdc.gov/d/3yf8-kanr>.
