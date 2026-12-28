---
title: From Belief to Action
description: >-
  We know what we believe and how unsure we are. Writing down what each mistake
  costs turns that into a choice, and shows when more data are worth their
  price. The last chapter of the course.
date: 2022-12-17T00:00:00.000Z
weight: 140
tags:
  - probability-theory
  - uncertainty
  - study-design
  - r
math: true
aliases:
  - /lectures/bayes/decisions/
  - /lectures/bayes/decisions/slide/
params:
  kind: lecture
---


The doctor has [the practice
trial](/lectures/bayesian-statistics/trials/#seven-against-seventeen) on the
desk again. "Even the sceptic said 82 in 100 that the
programme helps," says the doctor. "That is more likely than not. Why are we
still not offering it?"

The director, who is that sceptic and would pay for the classes, answers with a
question. "What does a wrong yes cost me?"

The [numbers are yours](/lectures/bayesian-statistics/updating/), so you have to
put a price on both mistakes, and say when more
data are worth paying for.

{{% lectures/code %}}

``` r
trial <- read.csv("../../data/trial.csv") # a SIMULATED trial
tab <- table(trial$arm, trial$event)
yes <- tab[, "1"]; no <- tab[, "0"]
# log odds ratio and its variance, programme against usual care
lor <- log(yes[["programme"]] * no[["usual"]] /
           (no[["programme"]] * yes[["usual"]]))
v <- sum(1 / tab)
s0 <- log(0.6) / qnorm(0.025) # spread of both priors
# the belief after the trial, from a prior centred at m0
after <- function(m0) {
  w <- 1 / c(s0^2, v)
  c(m = sum(w * c(m0, lor)) / sum(w), v = 1 / sum(w))
}
who <- list(sceptic = after(0), enthusiast = after(log(0.6)))
helps <- sapply(who, function(q)
  pnorm(0, q[["m"]], sqrt(q[["v"]])))
round(helps, 2)
```

       sceptic enthusiast 
          0.82       0.99 

{{% /lectures/code %}}

## Likely is the wrong test

A woman arrives with atypical angina, chest pain that is not
quite typical of the heart. The clinic can send her for a further examination or
send her home. Our folder holds 303 records of patients examined at the
Cleveland Clinic in the 1980s.[^1] One is in it twice, which leaves
302 patients. All had an X-ray of the arteries of the heart, and
"heart disease" means at least one artery narrowed by more than half. Our copy
had the diagnosis backwards, and we use the repaired one.

Of the 18 women with this pain, 2 had heart disease. The rule "act
if it is more likely than not" sends her home at once. But that rule weighs both
mistakes alike. So we write down what each one costs, in points that we
**invent**, as we will every price in this chapter.

{{% lectures/table %}}
<div class="table-scroll">

| What we do                   | She is ill | She is not |
|:-----------------------------|-----------:|-----------:|
| Send her for the examination |          0 |          1 |
| Send her home                |          9 |          0 |

</div>
<!--slot-->
Points lost, invented by us. Such a table is called a **loss table**.
{{% /lectures/table %}}
{{% lectures/walkthrough id="1" %}}
Should we send her for the examination?
<!--slot-->

1.  Her chance of disease. As in
    [One Patient at a Time](/lectures/bayesian-statistics/updating/), add one imagined ill
    patient and one healthy one to the 2 in 18.

    3 / 20 = 15 in 100

2.  Send her. We lose 1 point only if she is not ill.

    0.85 × 1 = 0.85

3.  Send her home. We lose 9 points only if she is ill.

    0.15 × 9 = 1.35

4.  Take the smaller loss.

{{% lectures/result %}}

Send her, although in 85 cases of 100 she is not ill.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
missed <- 9    # points lost: an ill patient sent home (invented)
needless <- 1  # points lost: a healthy one examined (invented)
a <- 1 + ill            # one imagined ill patient added
b <- 1 + women - ill    # and one imagined healthy one
p <- a / (a + b)        # chance that she is ill
loss <- c(send = (1 - p) * needless, home = p * missed)
round(c(chance = p, loss), 2)
```

    chance   send   home 
      0.15   0.85   1.35 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Each of the two numbers is an average called the **expected loss**, and we act
to make it small. Nobody has to believe that she is ill. It is enough that
missing her disease would be bad.

All these women had already been chosen for examination, so their share cannot
say whom to send. This is arithmetic practice, and no rule for any patient.

{{% lectures/code %}}

``` r
records <- nrow(read.csv("../../data/heart.csv"))
heart <- unique(read.csv("../../data/heart.csv"))
heart$disease <- heart$target == 0 # the label is reversed
like <- heart[heart$sex == 0 & heart$cp == 1, ] # women, atypical
ill <- sum(like$disease)
women <- nrow(like)
c(women = women, with_disease = ill)
```

           women with_disease 
              18            2 

{{% lectures/then %}}
Should we send her for the examination?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The line to act on

Picture a seesaw with a mistake on
each end, where the heavier one needs only a small chance to balance the
lighter. The choice flips where they balance.

{{% lectures/walkthrough id="2" %}}
From what chance on should we send?
<!--slot-->

1.  At 5 in 100, sending loses
    0.95 and home
    0.45. Home wins.

2.  At 20, sending loses
    0.80 and home
    1.80. Sending wins.

3.  The two acts tie here.

    1 / (1 + 9) = 0.10

{{% lectures/result %}}

Send from a chance of 10 in 100 upwards.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$p^{*} = \frac{c}{c + m}$$

\(c\) is the loss from a needless examination, \(m\) the loss from a missed
disease.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
line <- needless / (needless + missed)
try_at <- c(0.05, 0.20)
rbind(chance = try_at, send = (1 - try_at) * needless,
      home = try_at * missed)
```

           [,1] [,2]
    chance 0.05  0.2
    send   0.95  0.8
    home   0.45  1.8

``` r
gentle <- needless / (needless + 4) # if missing costs only 4
c(line = line, with_4_points = gentle)
```

             line with_4_points 
              0.1           0.2 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The chance where the two acts tie is the **threshold**.

{{% lectures/keynumber %}}
10 in 100
<!--slot-->

is a high enough chance to act, when missing a disease is nine times as bad as a
needless examination.

{{% /lectures/keynumber %}}

If a miss costs only 4, the threshold is 20 in 100, and our woman at
15 goes home. So the people who bear the mistakes should have a say in
the points. Pauker and Kassirer set out
such thresholds for doctors in 1980.[^2]

{{% lectures/deeper %}}
Four cells, and when the spread does count
<!--slot-->

Right decisions need not be free. Write \(L\) for the loss of each cell: sent
and ill (TP), sent and healthy (FP), home and ill (FN), home and healthy (TN).
What matters is what a mistake loses beyond the right act for the same truth:

$$c = L_{FP} - L_{TN}$$

$$m = L_{FN} - L_{TP}$$

Sending is better when \(p\) is above <span class="lc-nowrap">\(c / (c + m)\),</span> the walkthrough's line.

For one patient the expected loss of each act is a straight line in <span class="lc-nowrap">\(p\).</span>
The average of a straight line over a belief is the line at the average, so only
the mean of the belief enters. Dread of a bad outcome belongs in the losses
themselves. The spread starts to count when the loss is not a straight line in
the unknown: when one choice covers many patients and a ward overflows past a
certain number, say. Then average the loss over the whole curve, by drawing.
The sum also leaves out whether a choice can be undone.

With a test in hand there are two thresholds: below the lower do nothing, above
the upper treat, and test only in between. A forecasting model
[has a threshold too](/lectures/artificial-intelligence/evaluation/), and a
decision curve [asks whether using it helps](/lectures/survival-analysis/prediction/).

**A check for the next section.** For two losses \(c\) and <span class="lc-nowrap">\(m\),</span> knowing
the share before choosing saves on average
<span class="lc-nowrap">\((c + m) E[\max(p^{*} - p, 0)]\),</span> which a beta curve gives exactly.

The draws of the next section give the same.

{{% lectures/code %}}

``` r
c((needless + missed) *
  (line * pbeta(line, a, b) - a / (a + b) * pbeta(line, a + 1, b)))
```

    [1] 0.09512523

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## The doubt stays, the act does not move

But 15 in 100 is a guess from 18 women. The share could well be
3 in 100, or 33 (a 95%
credible interval, which holds it with 95 chances in 100 if the model is right).
The interval sits across the threshold (<a href="#fig-line" class="quarto-xref">Figure 1</a>), so one might want to wait
until we know more.

<figure id="fig-line">
<img src="figures/fig-line-1.svg" alt="Two panels over the share with disease from 0 to 40 in 100. Above, a line for sending home climbs steeply and a line for sending falls gently, crossing at 10. Below, a lopsided hill of belief with its top near 11, part of it left of 10." loading="lazy">
<figcaption>Figure 1: Above, the expected loss of each act by the share who are ill. They cross at 10 in 100. Below, our belief about that share after 2 ill among 18 women.</figcaption>
</figure>

Draw 100,000 possible shares from the belief, work out the loss of both acts for
each, and average.

The averages are 0.85 and
1.35, as before. In 29 draws of 100
the share is below the threshold, and there home would have been better. An
interval across the line is still no reason to stand still, because waiting is
an act too, with its own loss. In a yes-or-no choice like this one, the average
of the belief says what to do today, and its spread says whether it pays to
learn more. Karl Claxton argued the same for health care.[^3]

{{% lectures/code %}}

``` r
library(ggplot2)
x <- seq(0, 0.4, 0.002)
top <- "Expected loss, points"
low <- "Belief about the share"
panels <- function(y, kind, panel) {
  data.frame(x = 100 * x, y = y, kind = kind,
             panel = factor(panel, c(top, low)))
}
curves <- rbind(panels((1 - x) * needless, "Send", top),
                panels(x * missed, "Send home", top),
                panels(dbeta(x, a, b), "Belief", low))
ggplot(curves, aes(x, y, colour = kind, linetype = kind)) +
  geom_vline(xintercept = 100 * line, linewidth = 0.4) +
  geom_line(linewidth = 1) +
  facet_wrap(~ panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(breaks = c("Send", "Send home"), values = c(
    Send = "#8a4b00", "Send home" = "#0f7981", Belief = "#161c26")) +
  scale_linetype_manual(breaks = c("Send", "Send home"), values = c(
    Send = "longdash", "Send home" = "solid", Belief = "solid")) +
  labs(x = "Share with disease, in 100", y = NULL,
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

``` r
set.seed(1)
share <- rbeta(1e5, a, b)
lose <- cbind(send = (1 - share) * needless,
              home = share * missed)
round(colMeans(lose), 2)
```

    send home 
    0.85 1.35 

``` r
wrong <- mean(share < line) # draws in which home was better
# the average saved by knowing each share before choosing
known <- mean(lose[, "send"]) - mean(pmin(lose[, 1], lose[, 2]))
round(c(wrong = wrong, knowing_saves = known), 3)
```

            wrong knowing_saves 
            0.295         0.095 

{{% /lectures/code %}}

## One belief, three best guesses

The same weighing also picks a single number. Suppose the ward wants to book
beds for those of the next 20 such women who will be found ill.

The belief expects 3.0 ill among the 20, with plenty of
room around it. What to book depends on which mistake costs more
(<a href="#tbl-beds" class="quarto-xref">Table 1</a>).

{{% lectures/table id="tbl-beds" %}}

<div class="table-scroll">

| Which costs more                         | Beds |
|:-----------------------------------------|-----:|
| An empty bed, 4 times as much            |    1 |
| Both the same                            |    3 |
| A patient without a bed, 4 times as much |    5 |

</div>

<!--slot-->
Table 1: The same belief, three bookings. Points are invented.
{{% /lectures/table %}}

Whoever books has to say which miss is worse before the belief can give a
number.

{{% lectures/deeper %}}
Why the loss picks the number
<!--slot-->

Let \(\theta\) be unknown and \(g\) our single guess. The guess with the
smallest expected loss depends on the loss:

<div class="table-scroll">

| Loss | Best guess |
|:-----------------------------------|:-----------------------------------|
| \((g - \theta)^2\) | the mean |
| \(\lvert g - \theta \rvert\) | the median |
| \(u\) per unit too low, \(o\) per unit too high | the \(u / (u + o)\) quantile |

</div>

A **quantile** is the value with that share of the belief below it. With \(u\)
four times \(o\) it is the 80% point: book so that the beds run out at most one
time in five. The threshold is the same sum, with two choices in place of many.

The counts of ill women ahead follow a **beta-binomial** distribution: a
binomial count whose share is itself drawn from the belief. That makes it wider
than a binomial at the average share.

{{% lectures/code %}}

``` r
guess <- seq(0.05, 0.30, 0.001)
squared <- sapply(guess, function(g) mean((g - share)^2))
apart <- sapply(guess, function(g) mean(abs(g - share)))
c(squared = guess[which.min(squared)], mean = mean(share),
  absolute = guess[which.min(apart)], median = median(share))
```

      squared      mean  absolute    median 
    0.1500000 0.1504111 0.1390000 0.1386992 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ahead <- 0:20 # how many of the next 20 are ill
chance <- choose(20, ahead) *
  beta(a + ahead, b + 20 - ahead) / beta(a, b)
# expected loss of booking 0, 1, ..., 20 beds
book <- function(empty, short) {
  losses <- sapply(ahead, function(k) sum(chance *
    (empty * pmax(k - ahead, 0) + short * pmax(ahead - k, 0))))
  ahead[which.min(losses)]
}
beds <- c(book(4, 1), book(1, 1), book(1, 4))
beds
```

    [1] 1 3 5

{{% lectures/then %}}
Why the loss picks the number
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two beliefs, one price

By the end of the practice trial,
32 of 151 patients in the programme
had a first heart attack or had died, against 42 of
151 with usual care.

The director is not paying for a programme that helps a little. A wrong yes pays
for places that prevent too few events, and a wrong no lets through events that a
place would have prevented. Say one event avoided is worth 100
points and a place in the programme costs 4 (both invented). Then we
offer it if, on average, it prevents more than 4 events in every 100
patients. The sceptic and the enthusiast read the trial with the two priors they
used in [May We Stop
Now?](/lectures/bayesian-statistics/trials/#put-the-doubt-on-the-scales). The
director's is centred on no effect and the doctor's on the hoped-for gain
(<a href="#fig-two" class="quarto-xref">Figure 2</a>).

<figure id="fig-two">
<img src="figures/fig-two-1.svg" alt="Two overlapping hills over events prevented per 100, from about minus 8 to 17. The sceptic's hill has its average at 3.2, left of a dashed line at 4. The enthusiast's hill has its average at 7.7, right of it." loading="lazy">
<figcaption>Figure 2: Simulated trial. Events prevented per 100 patients, as two people believe afterwards. Dots mark their averages. The dashed line is the price, 4.</figcaption>
</figure>

The director expects 3.2 events prevented in 100 (95%
credible interval −4.0 to 9.7), short of 4,
and says no. The doctor expects 7.7
(1.4 to 13.7) and says yes. The 82 in 100 was the sceptic's chance of
any gain at all, and the chance of a gain above 4 in 100 is only
42. Even that does not settle it, because the choice goes
by the average. These patients are made up, so this shows how to reach a
decision and says nothing about whether exercise works.

At a price of 2 both would offer, and at 10
both would refuse. They part only when the price falls between their averages.
For real money, see [Is It Worth It?](/lectures/health-economics/comparison/).

{{% lectures/code %}}

``` r
# events prevented per 100 patients: draws from a belief
prevented <- function(q, n = 1e6) {
  usual <- rbeta(n, yes[["usual"]] + 1, no[["usual"]] + 1)
  odds <- rnorm(n, q[["m"]], sqrt(q[["v"]]))
  100 * (usual - plogis(qlogis(usual) + odds))
}
set.seed(2)
gain <- lapply(who, prevented)
round(sapply(gain, function(g)
  c(mean = mean(g), quantile(g, c(0.025, 0.975)))), 1)
```

          sceptic enthusiast
    mean      3.2        7.7
    2.5%     -4.0        1.4
    97.5%     9.7       13.7

``` r
event_points <- 100 # what one event avoided is worth (invented)
price <- 4          # what a place in the programme costs (invented)
other_prices <- c(2, 10)
```

``` r
names2 <- c("Sceptic", "Enthusiast")
dens <- do.call(rbind, lapply(1:2, function(i) {
  d <- density(gain[[i]], from = -9, to = 18, n = 300)
  data.frame(x = d$x, y = d$y, who = names2[i])
}))
dens$who <- factor(dens$who, names2)
dots <- data.frame(x = avg, y = 0, who = factor(names2, names2))
ggplot(dens, aes(x, y, colour = who, linetype = who)) +
  geom_vline(xintercept = price, linetype = "dashed") +
  geom_line(linewidth = 1) +
  geom_point(data = dots, aes(x, y, shape = who), size = 4) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Events prevented per 100 patients", y = "Belief",
       colour = NULL, linetype = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## What would knowing be worth?

Somebody who knew the truth about the programme could end the director's doubt.

{{% lectures/walkthrough id="3" %}}
What is perfect knowledge worth to the sceptic?
<!--slot-->

1.  Stand for the sceptic's doubt with five equally likely worlds. In them the
    programme prevents, per 100 patients:

    −1.3, 1.5, 3.3, 5.1, 7.6

2.  Take off the price of 4. The net gain in each world, in points per
    patient:

    −5.3, −2.5, −0.7, 1.1, 3.6

3.  Choose today, once for all five. The average is −0.8, so we
    refuse and gain 0.

4.  Choose after being told: offer only where the gain is above zero.

    (1.1 + 3.6) / 5 = 0.94

{{% lectures/result %}}

Knowing would be worth about 0.9 points per patient.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

With all the draws it is 1.0, the
**expected value of perfect information**, which
[How Wrong Could We Be?](/lectures/health-economics/uncertainty/) works out for money.
If the choice applies to 5,000 patients (invented), an oracle who
knows the truth is worth about 5,100
points to the director, and only
970 to the surer doctor.

A new trial cannot tell us the truth outright, so we act it out first. We draw a
world from today's belief, run a trial of a chosen size in it, update and
decide, and we repeat this tens of thousands of times.

This is the **expected value of sample information**.[^4] Say the trial costs
500 points to set up and 1 point for each patient in it
(invented).

<figure id="fig-trial">
<img src="figures/fig-trial-1.svg" alt="Three lines over patients per group from 50 to 1,600. The sceptic's value rises steeply and then flattens towards a thin line near 5,100, the value of knowing everything. The enthusiast's value stays low, at most about 750. The cost rises straight, from 600 to 3,700, between the two curves." loading="lazy">
<figcaption>Figure 3: Simulated trial. What a further trial is worth to each of the two, and what it costs, all in invented points.</figcaption>
</figure>

For the director, value less cost is greatest at about 500
patients a group (<a href="#fig-trial" class="quarto-xref">Figure 3</a>), some
2,300 points, and within a tenth of
that from 300 to 800. For the doctor no size pays,
because a yes that a further trial is unlikely to change is not worth checking
at this price.

{{% lectures/takeaway %}}

At a price of 4 events per 100, the director expects
3.2 prevented and says no, while the doctor expects
7.7 and says yes. A further trial of about
500 patients a group is worth most to the director, who
doubts, and nothing net of its cost to the doctor.

{{% /lectures/takeaway %}}

The disagreement matters for ethics too. Benjamin Freedman argued that a trial
requires experts who are honestly divided about which way is better.[^5]

{{% lectures/deeper %}}
The value of information, and its checks
<!--slot-->

Let \(d\) be a choice, \(G_d\) its net gain, which depends on the unknown
<span class="lc-nowrap">\(\theta\),</span> and \(y\) new data. Compare three values: choosing today, choosing
when told <span class="lc-nowrap">\(\theta\),</span> and choosing after seeing <span class="lc-nowrap">\(y\).</span>

$$V_0 = \max_d E(G_d)$$

$$V_\theta = E\left(\max_d G_d\right)$$

$$V_y = E_y \max_d E(G_d \mid y)$$

The expected value of perfect information, EVPI, is <span class="lc-nowrap">\(V_\theta - V_0\).</span> That of
sample information, EVSI, is <span class="lc-nowrap">\(V_y - V_0\).</span>

The code draws <span class="lc-nowrap">\(\theta\),</span> then \(y\) given <span class="lc-nowrap">\(\theta\),</span> and works out
\(E(G \mid y)\) from the normal approximation of
[May We Stop Now?](/lectures/bayesian-statistics/trials/) for the log odds ratio and a beta
curve for the risk under usual care.

**Check 1.** A huge trial should be worth as much as the oracle, and the
average of the new averages should be today's average.

The two values agree within simulation noise of a few hundredths.

**Check 2.** We treated the usual-care risk and the odds ratio as independent. A
grid over both, with the exact binomial likelihood, needs no such step.

The averages are 3.4 and 8.2 instead of
3.2 and 7.7. The decisions at prices of
2, 4 and 10 are the same.

**The truth we built in.** We made the trial, so we can peek. These are the
rules that made it, run on many copies of the patients.

The programme prevents about 5 in 100, so at our price offering it
was right. No clinic gets to look.

**What the sum leaves out.** It gives the trial's own patients no value or loss,
ignores the years until the answer arrives, and assumes that the choice, the
price and the kind of patient stay the same for all 5,000. Each can change the
best size.

{{% lectures/code %}}

``` r
huge <- sapply(who, sample_worth, n = 1e5)
round(rbind(huge, oracle = worth, today = avg), 2)
```

            sceptic enthusiast
    worth      1.02       0.19
    mean       3.21       7.76
    changed    0.42       0.11
    oracle     1.01       0.19
    today      3.20       7.75

``` r
g <- expand.grid(usual = seq(0.1, 0.5, 0.002),
                 lor = seq(-1.4, 1, 0.01))
g$new <- plogis(qlogis(g$usual) + g$lor)
like_g <- dbinom(yes[["usual"]], sum(tab["usual", ]), g$usual) *
  dbinom(yes[["programme"]], sum(tab["programme", ]), g$new)
on_grid <- sapply(c(sceptic = 0, enthusiast = log(0.6)),
  function(m0) {
    w <- like_g * dnorm(g$lor, m0, s0)
    100 * sum(w * (g$usual - g$new)) / sum(w)
  })
round(on_grid, 1)
```

       sceptic enthusiast 
           3.4        8.2 

``` r
age <- rep(heart$age, 2000)
sick <- rep(as.integer(heart$disease), 2000)
risk_of <- function(ratio) { # share with an event by the end
  rate <- ratio * 0.075 *
    exp(0.035 * (age - 54) + 0.4 * (sick - 0.46))
  attack <- rexp(length(age), rate)
  death <- rexp(length(age), 0.016 * exp(0.08 * (age - 54)))
  mean(pmin(attack, death) <= runif(length(age), 2.4, 3)) # years
}
set.seed(8)
with_it <- risk_of(0.70)
truth <- 100 * (risk_of(1) - with_it)
round(truth, 1)
```

    [1] 5

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# five equally likely worlds: the middle of each fifth
worlds <- round(quantile(gain$sceptic, c(.1, .3, .5, .7, .9)), 1)
net <- unname(worlds) - price
net
```

    [1] -5.3 -2.5 -0.7  1.1  3.6

``` r
future <- 5000 # patients the choice will apply to (invented)
today <- max(mean(net), 0)
told <- mean(pmax(net, 0))
round(c(today = today, told = told, worth = told - today), 2)
```

    today  told worth 
     0.00  0.94  0.94 

``` r
# the same with all the draws, for both
worth <- sapply(gain, function(g)
  mean(pmax(g - price, 0)) - max(mean(g) - price, 0))
round(worth, 2)
```

       sceptic enthusiast 
          1.01       0.19 

``` r
z <- qnorm(ppoints(15)); u <- ppoints(9) # points for averages
# mean events prevented per 100, one value for each trial
expected <- function(m, v, ya, na) {
  usual <- sapply(u, qbeta, shape1 = ya, shape2 = na)
  usual <- matrix(usual, ncol = length(u))
  tot <- 0
  for (j in z) tot <- tot +
    rowMeans(usual - plogis(qlogis(usual) + m + j * sqrt(v)))
  100 * tot / length(z)
}
# value of a further trial with n patients a group, to one person
# (changed: in how many trials the choice differs from today's)
sample_worth <- function(q, n, sims = 4e4, seed = 1) {
  set.seed(seed)
  ya <- yes[["usual"]] + 1; na <- no[["usual"]] + 1
  p0 <- rbeta(sims, ya, na) # the world's risks
  p1 <- plogis(qlogis(p0) + rnorm(sims, q[["m"]], sqrt(q[["v"]])))
  e0 <- rbinom(sims, n, p0); e1 <- rbinom(sims, n, p1)
  h <- 0.5 * (e0 == 0 | e1 == 0 | e0 == n | e1 == n)
  d <- log((e1 + h) * (n - e0 + h) / ((n - e1 + h) * (e0 + h)))
  dv <- 1/(e1+h) + 1/(n-e1+h) + 1/(e0+h) + 1/(n-e0+h)
  vn <- 1 / (1 / q[["v"]] + 1 / dv)       # the belief after it
  mn <- vn * (q[["m"]] / q[["v"]] + d / dv)
  new <- expected(mn, vn, ya + e0, na + n - e0)
  c(worth = mean(pmax(new - price, 0)) - max(mean(new) - price, 0),
    mean = mean(new), changed =
      mean((new > price) !=
           (expected(q[["m"]], q[["v"]], ya, na) > price)))
}
sizes <- c(50, 100, 200, 300, 400, 500, 600, 800, 1200, 1600)
runs <- lapply(who, function(q)
  sapply(sizes, sample_worth, q = q))
set_up <- 500                  # points to start a trial (invented)
a_patient <- 1                 # points for each patient (invented)
cost <- set_up + a_patient * 2 * sizes
value <- sapply(runs, function(r) future * r["worth", ])
net_value <- value - cost
rownames(net_value) <- sizes
round(net_value)
```

         sceptic enthusiast
    50       552       -599
    100     1288       -664
    200     1942       -730
    300     2193       -830
    400     2278       -937
    500     2314      -1078
    600     2249      -1215
    800     2103      -1520
    1200    1554      -2239
    1600     918      -2953

``` r
best <- which.max(net_value[, "sceptic"])
# sizes within a tenth of the best
near <- range(sizes[net_value[, "sceptic"] >
                    0.9 * max(net_value[, "sceptic"])])
```

``` r
kinds <- c("Worth, sceptic", "Worth, enthusiast", "Cost")
lines3 <- data.frame(
  n = rep(sizes, 3),
  points = c(value[, "sceptic"], value[, "enthusiast"], cost),
  kind = factor(rep(kinds, each = length(sizes)), kinds))
ggplot(lines3, aes(n, points, colour = kind, linetype = kind)) +
  geom_hline(yintercept = future * worth[["sceptic"]],
             linewidth = 0.4) +
  geom_line(linewidth = 1) +
  annotate("text", x = 50, y = future * worth[["sceptic"]] + 450,
           hjust = 0, label = "Perfect knowledge, sceptic") +
  scale_colour_manual(values = c("#8a4b00", "#0f7981", "#161c26")) +
  scale_linetype_manual(values = c("solid", "longdash", "dotted")) +
  scale_x_continuous(breaks = c(100, 500, 1000, 1500)) +
  scale_y_continuous(labels = function(y) format(y,
    big.mark = ",", trim = TRUE), limits = c(0, 6000)) +
  labs(x = "New patients in each group", y = "Points",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top") +
  guides(colour = guide_legend(nrow = 2))
```

{{% lectures/then %}}
The value of information, and its checks
{{% /lectures/then %}}
{{% /lectures/code %}}

## The whole way on one page

A decision like this one uses the steps of the whole course (<a href="#tbl-way" class="quarto-xref">Table 2</a>).

{{% lectures/table id="tbl-way" %}}
<div class="table-scroll">

| Step | Where we learnt it |
|:-----------------------------------|:-----------------------------------|
| Say what you will do with the answer | [May We Stop Now?](/lectures/bayesian-statistics/trials/) |
| Write a model that could make such data | [Yes, No, How Many](/lectures/bayesian-statistics/outcomes/) |
| Choose priors, try them on invented data | [Where Beliefs Come From](/lectures/bayesian-statistics/priors/) |
| Fit, and check the engine | [From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/) |
| Ask the model to fake the data | [Can the Model Fake Our Data?](/lectures/bayesian-statistics/checking/) |
| Compare with another model | [Which Model Deserves the Vote?](/lectures/bayesian-statistics/comparison/) |
| Decide, with the losses written down | this chapter |
| Report all of it | the guidelines below |

</div>
<!--slot-->
Table 2: From a question to an act.
{{% /lectures/table %}}

A failed check sends you back.[^6] For the report, John Kruschke's Bayesian
Analysis Reporting Guidelines, or BARG, ask for the reasons, the model and
priors, the computing checks, the posterior, any decision, what other priors
would change, and the means to run it again.[^7]

{{% lectures/deeper %}}
A paragraph for a report, and a chapter for each problem
<!--slot-->

> We asked whether to offer an exercise programme, using a **simulated** trial
> of 302 patients, 151 to each group; the outcome was a first heart attack or
> death. A Bayesian analysis was used because a choice had to be made under
> doubt. The log odds ratio was taken as normal with the variance from the four
> counts. Its priors were normal with standard deviation 0.26, centred on
> an odds ratio of 1 (sceptical) or 0.6 (enthusiastic); before the data, the
> sceptic held 95 in 100 odds ratios to lie between
> 0.60 and 1.67. The risk under
> usual care had a flat prior. The priors rest on no effect and on the planners' hope, but they were written
> down after the first results had been seen.
> No Markov chains were used, so there are no chain diagnostics; an exact grid
> gave the same decisions. No check of invented data against the four counts was
> made. The odds ratio was 0.84 (95% credible
> interval
> 0.58 to
> 1.21) for the
> sceptic and 0.65 for the enthusiast. The
> programme was to be offered if the expected number of events prevented per 100
> exceeded 4, from points invented by the authors and not agreed with
> patients. It was 3.2 under the sceptical prior (do not offer),
> 7.7 under the enthusiastic one and 6.3 under a
> flat one (offer both). The choice therefore depends on the prior. Code and
> data are with this page, with fixed random seeds.

It states what was not done. A reader who prefers other points or another prior
can redo the decision from the posterior.

**Which chapter for which problem.**

- For a share or a rate, see
  [One Patient at a Time](/lectures/bayesian-statistics/updating/),
  [Curves That Stay in the Family](/lectures/bayesian-statistics/families/),
  [Where Beliefs Come From](/lectures/bayesian-statistics/priors/)
- For many unknowns, see
  [From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/),
  [A Line with a Doubt](/lectures/bayesian-statistics/regression/),
  [Yes, No, How Many](/lectures/bayesian-statistics/outcomes/),
  [Borrowing, Done Properly](/lectures/bayesian-statistics/hierarchies/)
- For doubts about the model, see
  [Can the Model Fake Our Data?](/lectures/bayesian-statistics/checking/),
  [Which Model Deserves the Vote?](/lectures/bayesian-statistics/comparison/)
- For trials, see
  [May We Stop Now?](/lectures/bayesian-statistics/trials/),
  [The Magnesium Affair](/lectures/bayesian-statistics/evidence/)
- For blanks and places, see
  [Everything Unknown Is a Parameter](/lectures/bayesian-statistics/unknowns/),
  [Neighbours Know Something](/lectures/bayesian-statistics/maps/)

{{% lectures/code %}}

``` r
set.seed(3)
flat_avg <- mean(prevented(c(m = lor, v = v)))
round(flat_avg, 1)
```

    [1] 6.3

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## When not to bother

If every belief that anybody holds leads to the same act, there is nothing to
work out. If knowing the truth would be worth less than the work of finding it,
we stop. With many patients and mild priors, a
[simpler analysis gives nearly the same numbers](/lectures/bayesian-statistics/regression/).

## The page for Monday

"And on Monday?" says the doctor. You write one page. The losses go down first,
to be agreed with the people who will bear them, since ours were invented. Then
comes what each of us believes and how surely, and the act that loses least on
average. The dengue team goes where staying away would cost most, which one red
square cannot show.

The director agrees to pay for a further trial of about 500
patients a group. On your first morning the director would not believe that
more than 40 patients in 100 were ill, and no record could move a belief with no
room above 40, though the folder said 46. This time the director is paying for the study that could change the director's mind.

On that first morning the statistician also wrote "How do you know?" beside the
doctor's four in five. The page answers with what was counted, which is the
302 patients in the folder and the 151 in each
group of the practice trial. It states what was assumed, namely the two priors
and the invented points. It gives each result with its interval, and it says
what further data could change.

The doctor reads it to the end, takes a pen, writes "How do you know?" in the
margin and turns the page towards you. The statistician pulls up a chair.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. CC BY 4.0.

[^2]: Pauker, S. G., & Kassirer, J. P. (1980). The threshold approach to
    clinical decision making. *New England Journal of Medicine*, 302(20),
    1109-1117. <https://doi.org/10.1056/NEJM198005153022003>

[^3]: Claxton, K. (1999). The irrelevance of inference: a decision-making
    approach to the stochastic evaluation of health care technologies. *Journal
    of Health Economics*, 18(3), 341-364.
    <https://doi.org/10.1016/s0167-6296(98)00039-3>

[^4]: How to work it out by simulation for models of medical decisions:
    Ades, A. E., Lu, G., & Claxton, K. (2004). Expected value of sample
    information calculations in medical decision modeling. *Medical Decision
    Making*, 24(2), 207-227. <https://doi.org/10.1177/0272989X04263162>

[^5]: Freedman, B. (1987). Equipoise and the ethics of clinical research.
    *New England Journal of Medicine*, 317(3), 141-145.
    <https://doi.org/10.1056/NEJM198707163170304>

[^6]: Gelman, A., Vehtari, A., Simpson, D., and others (2020). *Bayesian
    workflow*. <https://arxiv.org/abs/2011.01808>

[^7]: Kruschke, J. K. (2021). Bayesian analysis reporting guidelines. *Nature
    Human Behaviour*, 5(10), 1282-1291.
    <https://doi.org/10.1038/s41562-021-01177-7>
