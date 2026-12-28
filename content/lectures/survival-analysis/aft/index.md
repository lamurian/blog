---
title: Time That Stretches
description: >-
  The doctor wants to hear how much longer, without any hazards. We read
  survival curves sideways, fit a model in which one group's clock runs faster,
  and say what a ratio of times can and cannot promise.
date: 2021-10-23T00:00:00.000Z
weight: 80
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/aft/
  - /lectures/survival/aft/slide/
params:
  kind: lecture
---


"Months within five years stop at five years," says the doctor. "Do not tell me
about hazards. How much longer?"

"Longer than whom?" asks the statistician.

[When the Ratio Changes](/lectures/survival-analysis/non-proportional/) gave a
difference as months lived up to a chosen day. This time we look for the answer
in time itself: how many times sooner, or how many years later.

We borrow 2,982 patients with breast cancer from the Rotterdam
tumour bank, operated on between 1978 and
1993.[^1] They are real people, and this was no
trial. Treatment was not drawn by lot, so a gap between treated and untreated
patients would not show what a treatment does.

We compare something known from the operation instead: the number of lymph nodes
in which cancer was found. Doctors call these **positive nodes**.
1,436 patients had none,
782 had four or more, and the rest had one to
three.

Our event is death from any cause, counted in years from the operation. The file
also says when the cancer came back, but its help page asks for care. For
43 patients a death is on file from after the day on which the watch
for a return had stopped. Whether the cancer was back by then, nobody can say.
Death needs no such guess.

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
# breast cancer, Rotterdam tumour bank: real patients, no trial
tumour <- rotterdam
tumour$years <- tumour$dtime / 365.25 # to death or last contact
tumour$group <- cut(tumour$nodes, c(-1, 0, 3, Inf),
                    labels = c("none", "1 to 3", "4 or more"))
table(tumour$group, tumour$death, dnn = c("nodes", "died"))
```

               died
    nodes          0    1
      none      1041  395
      1 to 3     423  341
      4 or more  246  536

``` r
range(tumour$year) # year of the operation
```

    [1] 1978 1993

``` r
# deaths on file after the watch for a return had stopped
late <- with(tumour, recur == 0 & death == 1 & rtime < dtime)
sum(late)
```

    [1] 43

{{% /lectures/code %}}

## The average of those who died

The doctor has a quick way: take those who died, and average their times. With no
positive node that gives 5.6 years, with four or
more 4.1. A gap of
1.5
years does not sound like much.

It is the trap that [When Does the Clock Start?](/lectures/survival-analysis/time-zero/)
warned of. Those still alive have no time of death, only a time they have
lasted at least. We call such a time **censored**. When last seen,
72 in 100 of the patients with no positive node
were alive, against 31 in 100 with four or
more. We averaged those who died while we were still looking, and threw the others
away.

{{% lectures/code %}}

``` r
dead <- tumour[tumour$death == 1, ]
mean_dead <- tapply(dead$years, dead$group, mean)
round(mean_dead, 1)
```

         none    1 to 3 4 or more 
          5.6       5.3       4.1 

``` r
round(100 * tapply(tumour$death == 0, tumour$group, mean))
```

         none    1 to 3 4 or more 
           72        55        31 

{{% /lectures/code %}}

## A clock that runs faster

How could two sets of times differ? Think of a film played at three times its speed. Every scene still comes, in the
same order, only three times as soon.

Suppose one group's course is like that. What the other group reaches after nine
years, this one reaches after three. Every waiting time is multiplied by the same
number, here a third. That number is the **time ratio**. Turned over, the clock
"runs three times as fast", and the 3 is called the **acceleration factor**.
Books do not all say which way round they divide, so always say which group is
sooner.

With nobody censored, this number is easy to find. Take ten patients who died.

{{% lectures/walkthrough id="1" %}}
By how much are ten survival times stretched?
<!--slot-->

1.  Take five of each group by rule, at even steps from the early deaths to the
    late ones. Here are their months from operation to death, first with no
    positive node, then with four or more.

    24, 41, 62, 85, 124

    14, 28, 40, 60, 96

2.  Divide each time in the second line by the one above it.

    0.58, 0.68, 0.65, 0.71, 0.77

3.  Ratios are averaged through their logarithms, so that "half as long" and
    "twice as long" cancel.

    −0.54, −0.38, −0.44, −0.35, −0.26

    average: −0.39

4.  Turn the average back into a ratio.

    e to the power −0.39 = 0.68

{{% lectures/result %}}

Among these ten, the times with four or more nodes are about
0.68 of the times with none.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{time ratio} = \exp\left(\frac{1}{n}
  \sum_{i=1}^{n} \log\frac{b_i}{a_i}\right)$$

\(a_i\) is the \(i\)-th shortest time with no positive node, \(b_i\) with four
or more.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# five deaths from each group, picked by rule: the 10th, 30th,
# 50th, 70th and 90th of every 100, in order of time
pick <- function(g) {
  months <- sort(dead$dtime[dead$group == g]) * 12 / 365.25
  round(months[round(c(0.1, 0.3, 0.5, 0.7, 0.9) *
                       length(months))])
}
none <- pick("none")
four <- pick("4 or more")
rbind(none, four)
```

         [,1] [,2] [,3] [,4] [,5]
    none   24   41   62   85  124
    four   14   28   40   60   96

``` r
ratios <- four / none
round(ratios, 2)
```

    [1] 0.58 0.68 0.65 0.71 0.77

``` r
hand <- exp(mean(log(ratios)))
ten <- data.frame(months = c(none, four),
                  four = rep(0:1, each = 5))
model_ten <- survreg(Surv(months) ~ four, data = ten,
                     dist = "lognormal")
c(by_hand = hand, survreg = exp(coef(model_ten))[["four"]])
```

      by_hand   survreg 
    0.6753178 0.6753178 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The arithmetic is right. The patients are the wrong ones. All ten died, and in
the group with no positive node the deaths we can see are mostly early ones,
while most of the group is still waiting. So 0.68 makes the two
groups look more alike than they are.

## Read the curve sideways

The living must count. The [survival curve](/lectures/survival-analysis/curves/) does
that: each patient stays in it for as long as we saw them. Usually we read it
upwards, from a time to the share still alive. Now turn it round. Pick a share,
and read across to the time at which the curve has fallen to it.

<figure id="fig-across">
<img src="figures/fig-across-1.svg" alt="Two falling survival curves over 15 years, no positive node above and four or more below. Level lines at 90, 80, 70 and 60 percent alive join them. The ratios of the joined times are 0.38, 0.32, 0.27, 0.31." loading="lazy">
<figcaption>Figure 1: Share alive by years since the operation. Each level line joins the times at which the two groups reached the same share; the number is the shorter time divided by the longer.</figcaption>
</figure>
{{% lectures/table id="tbl-across" %}}

<div class="table-scroll">

| Alive     | No node | 4 or more | Ratio |
|:----------|--------:|----------:|------:|
| 90 in 100 |     3.9 |       1.5 |  0.38 |
| 80 in 100 |     7.0 |       2.3 |  0.32 |
| 70 in 100 |    10.3 |       2.8 |  0.27 |
| 60 in 100 |    12.8 |       4.0 |  0.31 |

</div>

<!--slot-->
Table 1: Years until the share still alive had fallen this far.
{{% /lectures/table %}}

With four or more positive nodes, one patient in ten had died by
1.5 years. With none, that took 3.9. The ratio
of the two times is 0.38, and lower down the curves it is
0.32, 0.27 and 0.31.

The four are not equal. Yet they stay near a third while the times grow more
than twofold, roughly as a faster clock would have it.

{{% lectures/code %}}

``` r
curves <- survfit(Surv(years, death) ~ group, data = tumour)
shares <- c(0.9, 0.8, 0.7, 0.6)
reached <- quantile(curves, probs = 1 - shares)
at <- reached$quantile # one row for each group
colnames(at) <- paste(100 * shares, "alive")
round(at, 1)
```

                    90 alive 80 alive 70 alive 60 alive
    group=none           3.9      7.0     10.3     12.8
    group=1 to 3         2.5      4.2      6.0      8.7
    group=4 or more      1.5      2.3      2.8      4.0

``` r
sideways <- at[3, ] / at[1, ]
round(sideways, 2)
```

    90 alive 80 alive 70 alive 60 alive 
        0.38     0.32     0.27     0.31 

``` r
steps_of <- function(g, label) {
  km <- survfit(Surv(years, death) ~ 1,
                data = tumour[tumour$group == g, ])
  data.frame(years = c(0, km$time), alive = 100 * c(1, km$surv),
             nodes = label)
}
two <- rbind(steps_of("none", "No positive node"),
             steps_of("4 or more", "Four or more"))
two$nodes <- factor(two$nodes,
                    levels = c("No positive node", "Four or more"))
joins <- data.frame(share = 100 * shares, from = at[3, ],
                    to = at[1, ], ratio = num(sideways, 2))
ggplot(two, aes(years, alive)) +
  geom_segment(data = joins, inherit.aes = FALSE,
    aes(x = from, xend = to, y = share, yend = share),
    colour = "grey50") +
  geom_step(aes(colour = nodes, linetype = nodes),
            linewidth = 0.9) +
  geom_point(data = joins, inherit.aes = FALSE,
             aes(to, share), size = 2) +
  geom_point(data = joins, inherit.aes = FALSE,
             aes(from, share), size = 2) +
  geom_text(data = joins, inherit.aes = FALSE,
            aes(to, share, label = ratio),
            hjust = -0.2, vjust = -0.3) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  coord_cartesian(xlim = c(0, 15), ylim = c(0, 100)) +
  scale_x_continuous(breaks = seq(0, 15, 3)) +
  labs(x = "Years", y = "Still alive (%)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## One number for the whole curve

Why stop at four heights? An
**accelerated failure time** model takes the faster clock as given and finds the
time ratio that fits all patients best.[^2] The "failure" is the event, here a
death.

It is a regression on the logarithm of the survival time, because there "a third
as long" becomes "the same step down" for everybody. A patient who died gives
their time. A patient still alive gives what we know: longer than this. It takes
for granted that those we stopped watching fare like those we still watch.

{{% lectures/table id="tbl-ratio" %}}

<div class="table-scroll">

| Positive nodes | Time ratio | 95% interval |
|:---------------|-----------:|-------------:|
| 1 to 3         |       0.61 | 0.55 to 0.69 |
| 4 or more      |       0.31 | 0.28 to 0.34 |

</div>

<!--slot-->
Table 2: Time ratios against no positive node, with 95% confidence intervals.
{{% /lectures/table %}}
{{% lectures/keynumber %}}
0.31
<!--slot-->

is the time ratio for four or more positive nodes against none. The group
reached each share of deaths in about 31% of the time
(95% confidence interval 0.28 to 0.34).

{{% /lectures/keynumber %}}

To see the stretch, slow the faster clock down: multiply every time in the group
with four or more nodes by 3.2.

<figure id="fig-stretch">
<img src="figures/fig-stretch-1.svg" alt="Three survival curves over 15 years. The dotted curve for four or more nodes falls steeply. Stretched by 3.2 in time, it becomes a dashed curve that runs close to the solid curve for no positive node." loading="lazy">
<figcaption>Figure 2: The dotted line shows four or more nodes as observed, the dashed line the same curve with every time multiplied by 3.2. It lands close to the curve for no positive node.</figcaption>
</figure>

Now the doctor can have years. By the model, one in five of the patients with
four or more nodes had died by 2.1
years, and one in five of those with none by
6.9.
Read straight off the curves, without a model, the times are
2.3 years (95% confidence interval
2.1 to 2.5) and
7.0 (6.2 to
7.9). The same share was reached about
57 months later.

That is a statement about two groups. It does not tell a patient with four nodes
that they will live a third as long as they would have without them. Ten years
after
the operation, 28 in 100 of those
with four or more nodes were still alive.

{{% lectures/takeaway %}}

A time ratio compares when two groups reach the same share. It does not say what
one patient gains or loses.

{{% /lectures/takeaway %}}

Nor may we call it the effect of the nodes. The groups differ in other ways:
none of the patients without a positive
node had chemotherapy or hormone treatment, while
58
in 100 of the others had one or both.

The ratio describes these patients as they were treated then. Allowing for age,
the tumour and the treatments moves it to
0.34
(0.30 to 0.38). Nothing can allow for what was not
written down.

Does this method find a ratio that we put in ourselves? We **simulated**
patients, invented ones, with a true time ratio of 0.33, and stopped watching
many of them early. On average, taking only those who died gave
0.64. Treating the living as if they had died at last
contact gave 0.60. The model gave
0.33.

{{% lectures/deeper %}}
The likelihood, by our own hand
<!--slot-->

The model is a line for the logarithm of the time, with noise of a chosen shape:

$$\log T = \mu + \beta x + \sigma W$$

\(x\) marks the group, \(\beta\) moves it, \(\sigma\) sets the spread, and
\(e^{\beta}\) is the time ratio. With \(W\) standard normal this is the
**log-normal** model. A death at \(t_i\) contributes the density \(f(t_i)\) to
the [likelihood](/lectures/statistics/likelihood/), a censored time the share
still alive <span class="lc-nowrap">\(S(t_i)\):</span>

$$L = \prod_i f(t_i)^{\delta_i} \, S(t_i)^{1 - \delta_i}$$

where \(\delta_i = 1\) for a death. We write its logarithm down and let `optim`
climb it from three starting points.

Both give the same ratios, intervals and likelihood. The simulation above drew
1,000 studies of 1,000 patients each. The model's 95% intervals
held the true ratio in 96 studies of 100. It was told
the right shape, which in real life nobody is.

{{% lectures/code %}}

``` r
design <- model.matrix(~ group, data = tumour)
minus_log_lik <- function(p) {
  z <- (log(tumour$years) - drop(design %*% p[1:3])) / exp(p[4])
  -sum(ifelse(tumour$death == 1,
    dnorm(z, log = TRUE) - p[4] - log(tumour$years),
    pnorm(z, lower.tail = FALSE, log.p = TRUE)))
}
starts <- list(c(2, 0, 0, 0), c(1, -1, -1, 1), c(3, 0, -2, -1))
runs <- lapply(starts, optim, fn = minus_log_lik,
  method = "BFGS", control = list(maxit = 1000, reltol = 1e-12))
best <- runs[[which.min(sapply(runs, `[[`, "value"))]]
se <- sqrt(diag(solve(optimHess(best$par, minus_log_lik))))
own <- exp(cbind(best$par, best$par - 1.96 * se,
                 best$par + 1.96 * se))[2:3, ]
round(own, 3)
```

          [,1]  [,2]  [,3]
    [1,] 0.613 0.547 0.688
    [2,] 0.308 0.276 0.345

``` r
round(cbind(exp(coef(aft)), exp(confint(aft)))[-1, ], 3)
```

                         2.5 % 97.5 %
    group1 to 3    0.613 0.547  0.688
    group4 or more 0.308 0.276  0.345

``` r
c(ours = -best$value, survreg = aft$loglik[2])
```

         ours   survreg 
    -4561.656 -4561.656 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
aft <- survreg(Surv(years, death) ~ group, data = tumour,
               dist = "lognormal")
ratio <- cbind(exp(coef(aft)), exp(confint(aft)))[-1, ]
rownames(ratio) <- c("1 to 3 nodes", "4 or more nodes")
round(ratio, 2)
```

                         2.5 % 97.5 %
    1 to 3 nodes    0.61  0.55   0.69
    4 or more nodes 0.31  0.28   0.34

``` r
slowed <- steps_of("4 or more", "Four or more, slowed")
slowed$years <- slowed$years / ratio[2, 1]
three <- rbind(steps_of("none", "No node"),
  steps_of("4 or more", "Four or more"), slowed)
names3 <- c("No node", "Four or more", "Four or more, slowed")
three$nodes <- factor(three$nodes, levels = names3)
ggplot(three, aes(years, alive, colour = nodes,
                  linetype = nodes)) +
  geom_step(linewidth = 0.9) +
  scale_colour_manual(
    values = c("#0f7981", "#8a4b00", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "13", "longdash")) +
  coord_cartesian(xlim = c(0, 15), ylim = c(0, 100)) +
  scale_x_continuous(breaks = seq(0, 15, 3)) +
  guides(colour = guide_legend(nrow = 2),
         linetype = guide_legend(nrow = 2)) +
  labs(x = "Years", y = "Still alive (%)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top", legend.key.width = unit(2, "lines"))
```

``` r
table(tumour$group, tumour$chemo, dnn = c("nodes", "chemo"))
```

               chemo
    nodes          0    1
      none      1436    0
      1 to 3     390  374
      4 or more  576  206

``` r
table(tumour$group, tumour$hormon, dnn = c("nodes", "hormones"))
```

               hormones
    nodes          0    1
      none      1436    0
      1 to 3     625  139
      4 or more  582  200

``` r
full <- update(aft, . ~ . + age + size + factor(grade) +
                 log(er + 1) + log(pgr + 1) + hormon + chemo)
adjusted <- cbind(exp(coef(full)), exp(confint(full)))
round(adjusted[-1, ], 2)
```

                        2.5 % 97.5 %
    group1 to 3    0.54  0.47   0.62
    group4 or more 0.34  0.30   0.38
    age            0.99  0.99   1.00
    size20-50      0.78  0.70   0.86
    size>50        0.60  0.52   0.70
    factor(grade)3 0.78  0.70   0.86
    log(er + 1)    1.03  1.00   1.05
    log(pgr + 1)   1.08  1.05   1.10
    hormon         1.46  1.25   1.69
    chemo          1.33  1.15   1.53

``` r
# SIMULATED patients. The true time ratio is one third, and the
# watch stops for each after 4 to 14 years.
set.seed(80)
one_study <- function(n = 500) {
  g <- rep(0:1, each = n)
  death <- exp(log(16) + log(1 / 3) * g + 1.1 * rnorm(2 * n))
  stop_at <- runif(2 * n, 4, 14)
  time <- pmin(death, stop_at)
  died <- death <= stop_at
  logs <- function(x, keep) exp(diff(tapply(log(x[keep]),
                                            g[keep], mean)))
  fit <- survreg(Surv(time, died) ~ g, dist = "lognormal")
  limits <- exp(confint(fit)["g", ])
  c(only_dead = logs(time, died)[[1]],
    all_as_dead = logs(time, TRUE)[[1]],
    model = exp(coef(fit))[["g"]],
    covers = limits[[1]] < 1 / 3 && limits[[2]] > 1 / 3)
}
sims <- rowMeans(replicate(1000, one_study()))
round(sims, 3)
```

      only_dead all_as_dead       model      covers 
          0.638       0.595       0.335       0.956 

{{% lectures/then %}}
The likelihood, by our own hand
{{% /lectures/then %}}
{{% /lectures/code %}}

## Which clock?

A faster clock needs something to speed up. The model takes a shape for the
curve of one group, and stretches it for the others. [The Shape of
Danger](/lectures/survival-analysis/hazard/) met two shapes: the exponential, with a
danger that never changes, and the Weibull, where it only rises or only falls.
The **log-normal** and the **log-logistic** let it rise and then fall.

{{% lectures/table id="tbl-shapes" %}}

<div class="table-scroll">

| Shape        |   AIC | Ratio, 4 or more |
|:-------------|------:|-----------------:|
| Exponential  | 9,323 |             0.27 |
| Weibull      | 9,204 |             0.35 |
| Log-logistic | 9,149 |             0.32 |
| Log-normal   | 9,131 |             0.31 |

</div>

<!--slot-->
Table 3: Four shapes. A smaller score is better.
{{% /lectures/table %}}

The score, called AIC, measures how badly a model misses the data, with a
penalty for each number it has to estimate. The log-normal does best, which is
why we used it. Best of four does not mean right.

The Weibull has a special property. With it, running the clock faster and
multiplying the danger by a fixed number are the same thing. That fixed number
is the **hazard ratio** of the [Cox model](/lectures/survival-analysis/cox/), and these
data do not keep it fixed.

In the first three years, the danger of death with four or more nodes was
5.7 times that with none (95% confidence interval
4.5 to 7.2). After ten years it was 2.4 times
(1.5 to 4.0). If the ratio were truly the same all along, data
straying from that this far would turn up in fewer than one study in a thousand
(p \< 0.001).

<figure id="fig-ratios">
<img src="figures/fig-ratios-1.svg" alt="Hazard ratio against years on a logarithmic scale. Four measured pieces fall from 5.7 in the first three years to 2.4 after ten. A smooth log-normal curve falls through or near them. The dashed Weibull line stays flat near 4." loading="lazy">
<figcaption>Figure 3: Hazard ratio, four or more nodes against none. Level pieces with bars: Cox’s model, one ratio for each stretch of years. Curve: what one log-normal time ratio implies. Dashed line: what a Weibull implies.</figcaption>
</figure>

In <a href="#fig-ratios" class="quarto-xref">Figure 3</a>, one steady time ratio with a log-normal shape makes a ratio of dangers that falls on its own, much as the measured one
does. So a drifting hazard ratio need not mean that something new happens in
later years. Sorting among survivors can do it too, and these data cannot say
why it happens here. They do say that one ratio of times describes them better
than one ratio of dangers.

{{% lectures/deeper %}}
Four shapes, and whether the stretch holds
<!--slot-->

In \(\log T = \mu + \beta x + \sigma W\) the law of \(W\) names the model. A
**Weibull** has an extreme-value <span class="lc-nowrap">\(W\),</span> with \(\sigma\) one divided by the shape
(the number `survreg` calls the scale).
The exponential is the Weibull with <span class="lc-nowrap">\(\sigma = 1\).</span> A normal \(W\) gives the
log-normal, a logistic one the log-logistic.

In the Weibull alone, the stretch is also a proportional hazards model:

$$\text{hazard ratio} = (\text{time ratio})^{-1/\sigma}$$

Here that is 0.35 to the power
−1.33, or 4.1. In the log-logistic, the stretch
instead multiplies the *odds* of having died by a fixed number at every time. In
the log-normal nothing is fixed but the time ratio.

<figure id="fig-shapes">
<img src="figures/fig-shapes-1.svg" alt="Two grey step curves over 15 years. For each, a smooth log-normal curve follows the steps closely, and a Weibull curve strays a little more, most for the group with four or more nodes in later years." loading="lazy">
<figcaption>Figure 4: The curves as observed (grey), with the Weibull and the log-normal fits. Upper pair: no positive node. Lower pair: four or more.</figcaption>
</figure>

**Is it one stretch?** A pure stretch leaves the spread \(\sigma\) the same in
every group. We let each group have its own.

The spreads are close, and the extra two numbers lower the score by only
1.4. Differences of one or two mean little.

**Residuals.** For each patient take \((\log t - \hat\mu - \hat\beta x) /
\hat\sigma\), censored if the time was. If the model fits, these follow one
standard normal curve in every group. In <a href="#fig-resid" class="quarto-xref">Figure 5</a> they stay close to it,
except far to the right, where few patients are left.

<figure id="fig-resid">
<img src="figures/fig-resid-1.svg" alt="Three step curves, one for each node group, lying close to one smooth black curve that falls from 100 to 0 percent. They stray from it mostly at the right-hand end, where few patients are left." loading="lazy">
<figcaption>Figure 5: Residuals of the log-normal model for each group (steps), against the standard normal curve they should follow (black).</figcaption>
</figure>
{{% lectures/code %}}

``` r
time <- seq(0.05, 15, 0.05)
fitted_at <- function(f, g) {
  new <- data.frame(group = factor(g, levels(tumour$group)))
  p <- seq(0.001, 0.95, 0.001)
  t <- predict(f, newdata = new, type = "quantile", p = p)
  data.frame(years = c(t), alive = 100 * (1 - p), nodes = g)
}
lines_fit <- do.call(rbind, lapply(c("none", "4 or more"),
  function(g) rbind(
    cbind(fitted_at(fits$weibull, g), shape = "Weibull"),
    cbind(fitted_at(fits$lognormal, g), shape = "Log-normal"))))
ggplot(lines_fit, aes(years, alive)) +
  geom_step(data = two, aes(group = nodes), colour = "grey65",
            linewidth = 1.8) +
  geom_line(aes(colour = shape, linetype = shape,
                group = interaction(shape, nodes)),
            linewidth = 0.8) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  coord_cartesian(xlim = c(0, 15), ylim = c(0, 100)) +
  scale_x_continuous(breaks = seq(0, 15, 3)) +
  labs(x = "Years", y = "Still alive (%)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

``` r
own_spread <- survreg(Surv(years, death) ~ group + strata(group),
                      data = tumour, dist = "lognormal")
round(own_spread$scale, 2)
```

         none    1 to 3 4 or more 
         1.15      1.13      1.03 

``` r
round(c(shared = AIC(aft), own = AIC(own_spread)), 1)
```

    shared    own 
    9131.3 9129.9 

``` r
residual <- (log(tumour$years) - predict(aft, type = "lp")) /
  aft$scale
km <- survfit(Surv(residual, tumour$death) ~ tumour$group)
drawn_resid <- data.frame(z = km$time, alive = 100 * km$surv,
  nodes = factor(rep(levels(tumour$group), km$strata),
                 levels(tumour$group)))
normal <- data.frame(z = seq(-3.5, 2, 0.05))
normal$alive <- 100 * pnorm(normal$z, lower.tail = FALSE)
ggplot(drawn_resid, aes(z, alive)) +
  geom_step(aes(colour = nodes, linetype = nodes),
            linewidth = 0.8) +
  geom_line(data = normal, linewidth = 0.6) +
  scale_colour_manual(
    values = c("#0f7981", "#6b3fa0", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "13", "longdash")) +
  coord_cartesian(xlim = c(-3.5, 2)) +
  labs(x = "Residual", y = "Still alive (%)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Must we choose among four ready-made shapes at all? We can let the data draw it.

{{% lectures/deeper %}}
A shape that bends: splines
<!--slot-->

Royston and Parmar model the logarithm of the cumulative hazard, the danger
built up so far, as a smooth curve in <span class="lc-nowrap">\(\log t\):</span> a **natural cubic
spline**.[^3] It is made of cubic pieces joined at **knots**, and it
is a straight line beyond the outer ones. A straight line all the way is the
Weibull. Each inner knot lets it bend once more.

We can put the groups in two places. To multiply the danger, as they do in their
proportional hazards version, we add \(x\beta\) to the curve. To stretch time,
we move the curve along the time axis:

$$\log H(t \mid x) = s(\log t - x\beta)$$

{{% lectures/table %}}
<div class="table-scroll">

| Knots | AIC, time | Time ratio | AIC, danger | Hazard ratio |
|:------|----------:|-----------:|------------:|-------------:|
| 0     |     9,204 |       0.35 |       9,204 |         4.06 |
| 1     |     9,134 |       0.31 |       9,144 |         3.97 |
| 2     |     9,134 |       0.31 |       9,139 |         3.96 |
| 3     |     9,133 |       0.30 |       9,138 |         3.96 |

</div>
<!--slot-->
Splines with 0 to 3 inner knots. Ratios are for four or more nodes against none.
{{% /lectures/table %}}

With no inner knot both are exactly the Weibull, a check on the code. With
two, the hazard ratio is 3.96, beside Cox's
3.96. At every number of knots from one up, stretching
time scores better than multiplying the danger, and the time ratio stays between
0.30 and 0.31. None
beats the log-normal's 9,131, which uses fewer numbers. Royston and
Parmar also let the effect of a group change with time, which frees the hazard
ratio altogether.

{{% lectures/code %}}

``` r
logt <- log(tumour$years)
x <- design[, -1]
basis <- function(z, k) { # spline columns and their slopes
  lo <- min(k)
  hi <- max(k)
  value <- cbind(1, z)
  slope <- cbind(0, rep(1, length(z)))
  cube <- function(a) pmax(z - a, 0)^3
  square <- function(a) 3 * pmax(z - a, 0)^2
  for (j in k[-c(1, length(k))]) {
    w <- (hi - j) / (hi - lo)
    value <- cbind(value,
      cube(j) - w * cube(lo) - (1 - w) * cube(hi))
    slope <- cbind(slope,
      square(j) - w * square(lo) - (1 - w) * square(hi))
  }
  list(value = value, slope = slope)
}
spline_fit <- function(stretch, inner) {
  from <- if (stretch) drop(x %*% coef(aft)[-1]) else 0
  # knots spread evenly over the times of the deaths
  k <- quantile((logt - from)[tumour$death == 1],
                seq(0, 1, length.out = inner + 2))
  nb <- inner + 2
  minus <- function(p) {
    b <- p[-(1:nb)]
    z <- if (stretch) logt - drop(x %*% b) else logt
    s <- basis(z, k)
    eta <- drop(s$value %*% p[1:nb])
    if (!stretch) eta <- eta + drop(x %*% b)
    rise <- drop(s$slope %*% p[1:nb])
    if (any(rise <= 0)) return(1e10) # hazard must be positive
    -sum(tumour$death * (eta + log(rise) - logt) - exp(eta))
  }
  w <- fits$weibull
  start <- c(-coef(w)[[1]] / w$scale, 1 / w$scale, rep(0, inner),
    if (stretch) coef(w)[-1] else -coef(w)[-1] / w$scale)
  go <- function(p, ...) optim(p, minus, method = "BFGS",
    control = list(maxit = 2000, reltol = 1e-12), ...)
  o <- go(go(start)$par, hessian = TRUE)
  se <- sqrt(diag(solve(o$hessian)))
  b <- o$par[-(1:nb)][2]
  s <- se[-(1:nb)][2]
  c(inner = inner, AIC = 2 * o$value + 2 * length(start),
    ratio = exp(b), low = exp(b - 1.96 * s),
    high = exp(b + 1.96 * s))
}
stretched <- sapply(0:3, spline_fit, stretch = TRUE)
danger <- sapply(0:3, spline_fit, stretch = FALSE)
round(stretched, 3)
```

                             [,1]     [,2]     [,3]     [,4]
    inner                   0.000    1.000    2.000    3.000
    AIC                  9204.367 9134.238 9134.292 9132.553
    ratio.group4 or more    0.347    0.312    0.315    0.304
    low.group4 or more      0.313    0.279    0.281    0.270
    high.group4 or more     0.386    0.348    0.353    0.342

``` r
round(danger, 3)
```

                             [,1]     [,2]     [,3]     [,4]
    inner                   0.000    1.000    2.000    3.000
    AIC                  9204.367 9144.242 9138.873 9138.436
    ratio.group4 or more    4.062    3.970    3.960    3.961
    low.group4 or more      3.564    3.483    3.474    3.475
    high.group4 or more     4.629    4.525    4.514    4.515

``` r
cox <- coxph(Surv(years, death) ~ group, data = tumour)
round(exp(coef(cox)), 3)
```

       group1 to 3 group4 or more 
             1.818          3.958 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

With the shape left free, the time ratio for four or more nodes came out near
0.31. The third does not hang on the log-normal.

The log-normal would also name the time by which half of the node-free patients
die: 17 years. Only
26 of them were still watched after 15
years, so we would not lean on it. [After the Trial
Ends](/lectures/health-economics/survival/) shows what a shape can do where the data
run out.

{{% lectures/code %}}

``` r
kinds <- c("exponential", "weibull", "loglogistic", "lognormal")
fits <- lapply(setNames(kinds, kinds), function(k)
  survreg(Surv(years, death) ~ group, data = tumour, dist = k))
scores <- sapply(fits, AIC)
four_of <- sapply(fits, function(f) exp(coef(f))[[3]])
round(rbind(AIC = scores, ratio = four_of), 2)
```

          exponential weibull loglogistic lognormal
    AIC       9322.98 9204.37     9149.27   9131.31
    ratio        0.27    0.35        0.32      0.31

``` r
ends <- tumour[tumour$group != "1 to 3", ]
ends$four <- as.numeric(ends$group == "4 or more")
overall <- coxph(Surv(years, death) ~ four, data = ends)
steady <- cox.zph(overall)
steady
```

           chisq df       p
    four    15.4  1 8.5e-05
    GLOBAL  15.4  1 8.5e-05

``` r
pieces <- survSplit(Surv(years, death) ~ ., data = ends,
                    cut = c(3, 6, 10), episode = "piece")
by_piece <- coxph(Surv(tstart, years, death) ~ four:strata(piece),
                  data = pieces)
period <- cbind(exp(coef(by_piece)), exp(confint(by_piece)))
rownames(period) <- c("years 0-3", "3-6", "6-10", "after 10")
round(period, 1)
```

                  2.5 % 97.5 %
    years 0-3 5.7   4.5    7.2
    3-6       3.5   2.8    4.3
    6-10      3.3   2.5    4.3
    after 10  2.4   1.5    4.0

``` r
sigma <- aft$scale
mu <- coef(aft)[[1]]
shift <- coef(aft)[[3]]
hazard_at <- function(t, m) {
  dlnorm(t, m, sigma) / plnorm(t, m, sigma, lower.tail = FALSE)
}
year <- seq(0.8, 15, 0.05)
implied <- data.frame(year,
  ratio = hazard_at(year, mu + shift) / hazard_at(year, mu))
w <- fits$weibull
flat <- exp(-coef(w)[[3]] / w$scale)
pieces_drawn <- data.frame(from = c(0, 3, 6, 10),
  to = c(3, 6, 10, 15), ratio = period[, 1],
  low = period[, 2], high = period[, 3])
ggplot(pieces_drawn) +
  geom_segment(aes(x = from, xend = to, y = ratio, yend = ratio),
               linewidth = 1.1) +
  geom_linerange(aes(x = (from + to) / 2, ymin = low,
                     ymax = high)) +
  geom_line(data = implied, aes(year, ratio), colour = "#0f7981",
            linewidth = 1) +
  geom_hline(yintercept = flat, colour = "#8a4b00",
             linetype = "longdash", linewidth = 0.8) +
  annotate("text", x = 2.2, y = 9.5, label = "log-normal",
           hjust = 0, colour = "#0f7981") +
  annotate("text", x = 14.8, y = flat * 1.13, label = "Weibull",
           hjust = 1, colour = "#8a4b00") +
  scale_y_log10(breaks = c(2, 3, 4, 6, 10)) +
  scale_x_continuous(breaks = seq(0, 15, 3)) +
  coord_cartesian(ylim = c(1.5, 11)) +
  labs(x = "Years", y = "Hazard ratio")
```

{{% lectures/then %}}
Four shapes, and whether the stretch holds
{{% /lectures/then %}}
{{% lectures/then %}}
A shape that bends: splines
{{% /lectures/then %}}
{{% /lectures/code %}}

## Some may never see it return

Everybody dies in the end, so a model of death from any cause has no room for
cure. The return
of a cancer is different: some patients never see it. A **cure model** says that
a share of patients never has the event, and runs a clock only for the
rest.[^4]

To tell the cured from the merely slow, patients must be watched until the curve
has clearly levelled off. Among those without a positive node, the share with no
return on record was 58 in 100 after ten years and
43 after fifteen, with only 16 patients
still watched. We see no level stretch that we could trust, so we fit no cure
model.

{{% lectures/deeper %}}
The other event, cure, and a sentence for a paper
<!--slot-->

**The other event.** "Alive without return" counts the first of two things: the
cancer comes back, or the patient dies. The help page shows two ways to treat
the 43 late deaths: count them, or stop at the last day the return
was watched for.

For return or death the time ratio is 0.27 one way
and 0.26 the other, against
0.31 for death alone. The choice of late deaths hardly
matters here. The choice of event does, so name it. The help page's worry can
touch death too: if deaths found later are added, while the living are not
followed to the same date, the curves lie a little low. The file cannot show
whether that happened.

**Cure.** Our curve for return treats a death without one as the end of
watching, so read it with care. With \(\pi\) the share who never have the event and \(S_u\) the curve
of the others, a mixture cure model is

$$S(t) = \pi + (1 - \pi)\, S_u(t)$$

The formula will return a \(\pi\) even when follow-up is too short to support
one. It then rests on the shape chosen for <span class="lc-nowrap">\(S_u\).</span>

**For a paper.** "Overall survival from surgery was modelled with a log-normal
accelerated failure time model, chosen by AIC among four distributions. Against
no positive node, the time ratio for four or more was
0.31 (95% confidence interval 0.28 to 0.34), and
0.34
(0.30 to 0.38) after adjustment for age, tumour size,
grade, hormone receptors and treatment." State the event, the time origin, the
distribution and how it was chosen.

{{% lectures/code %}}

``` r
tumour$gone <- pmax(tumour$recur, tumour$death)
tumour$gone_t <- with(tumour,
  ifelse(recur == 1, rtime, dtime)) / 365.25
tumour$strict <- with(tumour,
  ifelse(recur == 1 | late, recur, death))
tumour$strict_t <- with(tumour,
  ifelse(recur == 1 | late, rtime, dtime)) / 365.25
ratio_for <- function(f) exp(coef(survreg(f, data = tumour,
  dist = "lognormal")))[[3]]
other <- c(
  death = ratio_for(Surv(years, death) ~ group),
  count_late = ratio_for(Surv(gone_t, gone) ~ group),
  stop_late = ratio_for(Surv(strict_t, strict) ~ group))
round(other, 3)
```

         death count_late  stop_late 
         0.308      0.271      0.265 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
tumour$ryears <- tumour$rtime / 365.25
free <- survfit(Surv(ryears, recur) ~ 1,
                data = tumour[tumour$group == "none", ])
later <- summary(free, times = c(10, 15))
round(100 * cbind(later$surv, later$lower, later$upper))
```

         [,1] [,2] [,3]
    [1,]   58   55   61
    [2,]   43   36   52

``` r
later$n.risk
```

    [1] 307  16

{{% lectures/then %}}
The other event, cure, and a sentence for a paper
{{% /lectures/then %}}
{{% /lectures/code %}}

## So how much longer?

"Give me the sentence," says the doctor.

"Among patients operated on in Rotterdam in those years, one in five of those
with four or more positive nodes had died within
2.3 years. Among those with none, that took
7.0."

That answers in years, about groups treated long ago. What one person in the clinic may
expect is a harder question, for [What Do We Tell This
Patient?](/lectures/survival-analysis/prediction/).

We treated every trait as known from the start. A cancer may come
back in the third year, or a new treatment may begin after months of waiting,
and only those still alive can have either. How to handle things that happen on
the way is [He Had to Live to Get the
Heart](/lectures/survival-analysis/time-dependent/).

[^1]: Royston, P., & Altman, D. G. (2013). External validation of a
    Cox prognostic model: principles and methods. *BMC Medical Research
    Methodology*, 13, 33. <https://doi.org/10.1186/1471-2288-13-33>

[^2]: Wei, L. J. (1992). The accelerated failure time model: a useful
    alternative to the Cox regression model in survival analysis. *Statistics in
    Medicine*, 11(14-15), 1871-1879. <https://doi.org/10.1002/sim.4780111409>

[^3]: Royston, P., & Parmar, M. K. B. (2002). Flexible parametric
    proportional-hazards and proportional-odds models for censored survival
    data, with application to prognostic modelling and estimation of treatment
    effects. *Statistics in Medicine*, 21(15), 2175-2197.
    <https://doi.org/10.1002/sim.1203>

[^4]: Farewell, V. T. (1982). The use of mixture models for the analysis
    of survival data with long-term survivors. *Biometrics*, 38(4), 1041-1046.
    <https://doi.org/10.2307/2529885>
