---
title: May We Stop Now?
description: >-
  Six months into a trial the treatment seems to work. Weighing the result
  against a doubt says how far to believe it, and thousands of invented trials
  show what stopping early costs.
date: 2022-11-19T00:00:00.000Z
weight: 100
tags:
  - study-design
  - uncertainty
  - r
math: true
aliases:
  - /lectures/bayes/trials/
  - /lectures/bayes/trials/slide/
params:
  kind: lecture
---


We can [compare models](/lectures/bayesian-statistics/comparison/) now. "Good," says the
doctor. "Now judge a treatment, while the trial is still running."

The clinic's trial is **simulated**: we made it up on a computer from our
302 patients, and nobody was ever randomised.[^1] In it, a lottery gave
151 of them an exercise programme and
151 usual care. We count who has a first heart attack or dies.
All joined on one day.

After six months the count is 7 in the programme and
17 with usual care.

"It is working," says the doctor. "Why go on tossing coins?"

If it is, waiting keeps the programme from half of the patients. If it is not,
stopping now teaches the clinic something false. May we stop, and what does a
stop do to our conclusions and to our errors?

{{% lectures/code %}}

``` r
trial <- read.csv("../../data/trial.csv") # a SIMULATED trial
# a first heart attack or death within so many months of joining
seen <- function(months) {
  hit <- trial$event == 1 & trial$event_month <= months
  table(arm = trial$arm, event = factor(hit, c(TRUE, FALSE)))
}
six <- seen(6)
six
```

               event
    arm         TRUE FALSE
      programme    7   144
      usual       17   134

``` r
arms <- table(trial$arm)
hoped <- log(0.6)  # odds ratio the planners hoped for
bar <- 0.975       # success: the chance of help passes this
band <- 0.9        # no practical difference: band to 1 / band
tail <- 0.025      # each colleague's belief beyond the other's middle
modest <- 0.75     # a true odds ratio close to our trial's
strict <- 0.992    # a stricter bar for five looks
keen_low <- 0.05   # give up: the enthusiast's chance of enough
plain_low <- 0.10  # give up: the trial's own chance of enough
```

{{% /lectures/code %}}

## Seven against seventeen

To weigh this result we need it as one number with a doubt. The **odds** of an
event are those who had it divided by those who did not. The **odds ratio**
divides the odds with the programme by the odds with usual care. At 1 there is
no difference, and below 1 the programme does better.

Its **logarithm**, the "ln" key of a calculator, puts no difference at 0. On
that scale the doubt is close to a bell, which needs only a middle and a width.

{{% lectures/walkthrough id="1" %}}
What did the trial see in six months?
<!--slot-->

1.  With the programme 7 had an event and 144 did not. With
    usual care, 17 and 134.

2.  Divide one pair of odds by the other.

    (7 / 144) / (17 / 134) = 0.383

3.  Take the logarithm.

    ln 0.383 = −0.96

4.  Its **variance**, the doubt squared, is one over each of the four counts,
    added up.

    1/7 + 1/144 + 1/17 + 1/134 = 0.216

{{% lectures/result %}}

The trial alone says −0.96 on the log scale, with a variance
of 0.216.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
result <- function(tab) { # programme against usual care
  a <- tab["programme", 1]; b <- tab["programme", 2]
  e <- tab["usual", 1];     f <- tab["usual", 2]
  c(lor = log(a * f / (b * e)), var = 1/a + 1/b + 1/e + 1/f)
}
early <- result(six)
round(c(early, odds_ratio = exp(early[["lor"]])), 3)
```

           lor        var odds_ratio 
        -0.959      0.216      0.383 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The first idea is to read this as it stands. That is what a **flat prior** does:
it takes every log odds ratio as equally believable beforehand. Then the best
guess is an odds ratio of 0.38, and the chance that the
programme helps at all, meaning an odds ratio below 1, is
98 in 100.

**The statistician** asks: "A week ago,
would you have believed that exercise cuts the odds to a tenth? Your flat prior
did, as readily as a small gain."

## Put the doubt on the scales

The repair is to write down what we believed before, the **prior**, and give it
a weight like any other evidence.
[Where Beliefs Come From](/lectures/bayesian-statistics/priors/) built two kinds for this: a
**sceptical prior**, centred on no difference, and an **enthusiastic** one,
centred on the hoped-for gain.

Say the trial's planners hoped for an odds ratio of 0.6 (we invented
that too). The director, our sceptic, starts at 1 and gives only 2.5 chances in
100 to a gain that large or larger. The doctor starts at 0.6 and
gives only 2.5 in 100 to no gain or worse. Both are equally sure.

{{% lectures/walkthrough id="2" %}}
What does the sceptic believe after six months?
<!--slot-->

1.  The sceptic's middle is 0 (an odds ratio of 1). The standard deviation is
    0.26, so the variance is 0.068.

2.  The weight of a side is one over its variance.

    sceptic: 1 / 0.068 = 14.7

    trial: 1 / 0.216 = 4.6

3.  Take the weighted average of 0 and −0.96.

    4.6 × (−0.96) / 19.3 = −0.23

4.  The new variance is one over the total weight.

    1 / 19.3 = 0.052

5.  Undo the logarithm with the "exp" key.

    exp(−0.23) = 0.79

{{% lectures/result %}}

The sceptic now believes in an odds ratio of 0.79, with a 95%
credible interval from 0.51 to 1.24. The
chance that the programme helps is 84 in 100.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{mean after} = \frac{w_0 m_0 + w_1 d}{w_0 + w_1}$$

\(m_0\) is the prior's middle, \(d\) the log odds ratio of the trial, and each
\(w\) is one over a variance.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

The sceptic's prior weighs as much as a trial with about 59
events. Ours has 24, so the answer stays nearer to the sceptic
(<a href="#fig-scales" class="quarto-xref">Figure 1</a>).

<figure id="fig-scales">
<img src="figures/fig-scales-1.svg" alt="Three bell curves over the odds ratio on a log scale from 0.15 to 2. A dashed bell is centred at 1. A wider dotted bell is centred near 0.4. The solid bell lies between them, near 0.8, much closer to the dashed one, and is the tallest." loading="lazy">
<figcaption>Figure 1: After six months of the simulated trial: the sceptic’s belief before (dashed), what the trial alone says (dotted), and the belief after (solid).</figcaption>
</figure>

The doctor's enthusiasm, put through the same sum, gives an odds ratio of
0.54 and a chance of more than 99 in 100 that the
programme helps.

{{% lectures/deeper %}}
The bell, the weight in events, and a check
<!--slot-->

With counts \(a, b\) (event, no event) under the programme and \(c, d\) under
usual care, the estimate and its approximate variance are

$$\hat{\theta} = \ln \frac{ad}{bc}$$

$$v = \frac{1}{a} + \frac{1}{b} + \frac{1}{c} + \frac{1}{d}$$

Treating \(\hat{\theta}\) as normal around the true log odds ratio \(\theta\)
with known variance <span class="lc-nowrap">\(v\),</span> a normal prior \(N(m_0, s_0^2)\) gives a normal
posterior, by the rule of
[Curves That Stay in the Family](/lectures/bayesian-statistics/families/). Spiegelhalter,
Freedman and Parmar set out how priors serve the design, monitoring and
analysis of trials.[^2]

**Weight in events.** With equal arms and few events, \(v\) is about \(4/m\)
for \(m\) events in all. So a prior with standard deviation \(s_0\) weighs like
\(4 / s_0^2\) events. Here <span class="lc-nowrap">\(s_0 = \ln 0.6 / {-1.96}\),</span> and that is
59.

**Is the bell good enough with 24 events?** Under a flat prior there
is a second route: give each arm's risk a flat beta curve, draw both risks many
times, and count.

They give 98.2 and
98.0 in 100. With counts
near zero the bell gets poor. Then draw the risks, or fit a logistic model as in
[Yes, No, How Many](/lectures/bayesian-statistics/outcomes/).

A prior on the log odds ratio says nothing about the risk under usual care.
Here that risk is left to the data.

**The truth of our trial.** The code that made it lowers the yearly rate of a
first heart attack to 0.70 of its value, and leaves other deaths alone. Running
its rules on many copies of the patients gives the odds ratio of either event.

It is 0.74.

{{% lectures/code %}}

``` r
set.seed(1)
draw <- function(row) {
  rbeta(1e6, six[row, 1] + 1, six[row, 2] + 1)
}
p1 <- draw("programme"); p0 <- draw("usual")
exact <- mean(p1 < p0)
c(two_risks = exact,
  bell = pnorm(0, early[["lor"]], sqrt(early[["var"]])))
```

    two_risks      bell 
    0.9823520 0.9804729 

``` r
heart <- unique(read.csv("../../data/heart.csv"))
age <- rep(heart$age, 2000)
ill <- rep(as.integer(heart$target == 0), 2000) # repaired label
risk_of <- function(ratio) { # share with an event by the end
  rate <- ratio * 0.075 *
    exp(0.035 * (age - 54) + 0.4 * (ill - 0.46))
  attack <- rexp(length(age), rate)
  death <- rexp(length(age), 0.016 * exp(0.08 * (age - 54)))
  mean(pmin(attack, death) <= runif(length(age), 2.4, 3)) # years
}
set.seed(8)
p <- c(programme = risk_of(0.70), usual = risk_of(1))
truth <- unname(p[1] / (1 - p[1]) / (p[2] / (1 - p[2])))
truth
```

    [1] 0.7406315

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Which of the two decides?

{{% lectures/code %}}

``` r
s0 <- hoped / qnorm(tail)   # so much belief lies beyond
priors <- list(sceptic = c(m = 0, var = s0^2),
               enthusiast = c(m = hoped, var = s0^2))
# a weighted average: each side weighs 1 / its variance
combine <- function(prior, data) {
  w <- 1 / c(prior[["var"]], data[["var"]])
  m <- c(prior[["m"]], data[["lor"]])
  c(m = sum(w * m) / sum(w), var = 1 / sum(w))
}
# chance that the odds ratio is below 'ratio'
below <- function(post, ratio = 1) {
  pnorm(log(ratio), post[["m"]], sqrt(post[["var"]]))
}
sceptic <- combine(priors$sceptic, early)
keen <- combine(priors$enthusiast, early)
round(rbind(sceptic, enthusiast = keen), 3)
```

                    m   var
    sceptic    -0.229 0.052
    enthusiast -0.618 0.052

``` r
w0 <- 1 / s0^2
w1 <- 1 / early[["var"]]
```

``` r
library(ggplot2)
x <- seq(log(0.12), log(2.2), length.out = 400)
kinds <- c("Sceptic before", "Trial alone", "Sceptic after")
bell <- function(m, var) dnorm(x, m, sqrt(var))
curves <- data.frame(
  x = x,
  height = c(bell(0, s0^2),
             bell(early[["lor"]], early[["var"]]),
             bell(sceptic[["m"]], sceptic[["var"]])),
  kind = factor(rep(kinds, each = length(x)), kinds))
ticks <- c(0.2, 0.4, 0.6, 1, 1.5, 2)
ggplot(curves, aes(x, height, linetype = kind, colour = kind)) +
  geom_line(linewidth = 1) +
  scale_linetype_manual(values = c("dashed", "dotted", "solid")) +
  scale_colour_manual(values =
    c("#8a4b00", "#161c26", "#0f7981")) +
  scale_x_continuous(breaks = log(ticks), labels = ticks) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Odds ratio", y = "Belief",
       linetype = NULL, colour = NULL)
```

{{% lectures/then %}}
The bell, the weight in events, and a check
{{% /lectures/then %}}
{{% /lectures/code %}}

## Convince the one who doubts

To stop because the programme works, convince the sceptic. To
give up because it does not, convince the enthusiast.

Two real trials of radiotherapy for cancer were watched this way. Neither side
was ever persuaded enough to stop, though a rule based on p-values would
probably have stopped one of them.[^3]

The statistician writes down a bar: success when the chance that the programme
helps passes 97.5 in 100. Then we look every six months (<a href="#fig-looks" class="quarto-xref">Figure 2</a>).

<figure id="fig-looks">
<img src="figures/fig-looks-1.svg" alt="Three lines over five looks from 6 months to the end. The enthusiast stays near the top, above the bar at 97.5. The trial alone starts just above the bar at 98 and then falls to between 87 and 93. The sceptic stays between 78 and 84, always below the bar." loading="lazy">
<figcaption>Figure 2: The chance that the programme helps, at five looks into the simulated trial. The thin line is the bar at 97.5.</figcaption>
</figure>

With a flat prior, the trial would have stopped at six months and reported an
odds ratio of 0.38. By the end it says
0.70, from 32 events against
42. We made the trial, so we know the truth: about
0.74. The six months were luck.

The sceptic never reaches the bar, and ends at 82 in
100. This trial is too small to persuade a doubter: see
[Counting Events, Not Patients](/lectures/survival-analysis/planning/), where the doctor
asks to peek halfway.

"Helps" is a low hurdle. Would a tiny gain be worth a year of exercise classes?

{{% lectures/code %}}

``` r
months <- c(6, 12, 18, 24, Inf)  # the last look: the end
when <- c("6", "12", "18", "24", "End")
data_at <- lapply(months, function(m) result(seen(m)))
flat <- function(d) c(m = d[["lor"]], var = d[["var"]])
after <- list(
  "Trial alone" = lapply(data_at, flat),
  "Sceptic" = lapply(data_at, combine, prior = priors$sceptic),
  "Enthusiast" = lapply(data_at, combine,
                        prior = priors$enthusiast))
chance <- sapply(after, function(a) 100 * sapply(a, below))
rownames(chance) <- when
round(chance, 1)
```

        Trial alone Sceptic Enthusiast
    6          98.0    84.4       99.7
    12         92.6    81.5       99.3
    18         90.6    80.8       99.0
    24         87.0    77.7       98.6
    End        90.9    82.3       99.0

``` r
end <- data_at[[5]]
end_n <- seen(Inf)
```

``` r
long <- data.frame(
  look = factor(rep(when, 3), when),
  chance = as.vector(chance),
  who = factor(rep(colnames(chance), each = 5), colnames(chance)))
ggplot(long, aes(look, chance, group = who, colour = who,
                 linetype = who, shape = who)) +
  geom_hline(yintercept = 100 * bar, linewidth = 0.4) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_colour_manual(values =
    c("#161c26", "#0f7981", "#8a4b00")) +
  scale_linetype_manual(values =
    c("dotted", "solid", "dashed")) +
  coord_cartesian(ylim = c(70, 100)) +
  labs(x = "Months followed", y = "Chance it helps, in 100",
       colour = NULL, linetype = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Help at all, or help enough

Draw a band of odds ratios that the clinic would treat as no difference. Ours
runs from 0.9 to 1.11, a
**region of practical equivalence**. With 28 events in 100 under usual
care, 0.9 means about 2
fewer in 100. A real trial writes its band, its priors and its bar before the
first patient. Ours came late, for practice.

The chance that the programme helps **enough** is the belief below the band. At
the end the sceptic has 64 in 100 there,
29
inside the band and 7 on the side
of harm.

A simple rule reads the 95% interval against the band.[^4] Wholly below it,
the gain is large enough to matter. Wholly inside, the two treatments are as
good as equal. Anything else is undecided.

Now a **real** trial. ISIS-2 reported in
1988 on 17,187 patients with a suspected heart attack.
Within five weeks, 804 of 8,587 given
aspirin had died of heart or vessel disease, against
1,016 of 8,600 given dummy tablets.[^5]

<figure id="fig-band">
<img src="figures/fig-band-1.svg" alt="Five horizontal intervals on a log odds ratio scale with a grey band from 0.9 to 1.11. The four from the simulated trial, at six months and at the end, for sceptic and enthusiast, are wide, and the sceptic's cross the band. The aspirin interval, from 0.71 to 0.86, is narrow and lies wholly left of the band." loading="lazy">
<figcaption>Figure 3: 95% intervals against the band of no practical difference (grey). Above the gap, our simulated trial; below it, the real trial of aspirin.</figcaption>
</figure>

Even the director is convinced: 0.78
(0.71 to 0.86), against
0.77 from the trial alone (<a href="#fig-band" class="quarto-xref">Figure 3</a>). Imagined events
hardly count beside 1,820 real deaths. An old trial is
no advice on who should take aspirin today.

{{% lectures/code %}}

``` r
isis <- read.csv("../../data/isis2.csv") # a real trial
asp <- aggregate(cbind(deaths, patients) ~ aspirin, isis, sum)
asp <- asp[2:1, ] # aspirin first
tab <- cbind(asp$deaths, asp$patients - asp$deaths)
# same layout as the trial: aspirin first, dummy tablets second
dimnames(tab) <- list(c("programme", "usual"), c("hit", "not"))
real <- result(tab)
real_post <- combine(priors$sceptic, real)
aspirin <- c(alone = real[["lor"]], sceptic = real_post[["m"]])
round(exp(aspirin), 3)
```

      alone sceptic 
      0.771   0.778 

``` r
ci(real_post)
```

    [1] 0.7069652 0.8566582

``` r
rows <- list(
  "6 months, sceptic" = sceptic,
  "6 months, enthusiast" = keen,
  "End, sceptic" = after$Sceptic[[5]],
  "End, enthusiast" = after$Enthusiast[[5]],
  "Aspirin, sceptic" = real_post)
bars <- data.frame(
  what = factor(names(rows), rev(names(rows))),
  m = sapply(rows, function(p) p[["m"]]),
  half = 1.96 * sqrt(sapply(rows, function(p) p[["var"]])),
  set = c(rep("Simulated trial", 4), "Real trial"))
bars$set <- factor(bars$set, c("Simulated trial", "Real trial"))
ticks <- c(0.3, 0.5, 0.7, 1, 1.4)
ggplot(bars, aes(m, what, colour = set)) +
  annotate("rect", xmin = log(0.9), xmax = -log(0.9),
           ymin = -Inf, ymax = Inf, fill = "#dadbdb") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_segment(aes(x = m - half, xend = m + half, yend = what),
               linewidth = 1) +
  geom_point(size = 3) +
  facet_grid(set ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_x_continuous(breaks = log(ticks), labels = ticks) +
  labs(x = "Odds ratio", y = NULL) +
  theme(strip.text = element_blank())
```

{{% /lectures/code %}}

## Does looking cost anything?

"I looked at six months," says the doctor. "Does that spoil it?"

The statistician gives two answers, and both are right. The first: the sceptic's
84 in 100 comes from the prior and the patients seen. Our
plans to look, or not, appear nowhere in the sum.

The second: a rule that may stop at any look gets many tries to be fooled. We
**simulate** 100,000 trials of a
programme that does nothing, with up to 800 patients each, 28 events
in 100 in both groups, and every outcome known at once. Each stops as soon as
the chance of help passes 97.5 in 100.

<figure id="fig-alarms">
<img src="figures/fig-alarms-1.svg" alt="Two rising lines over 1 to 20 looks. With a flat prior the false alarms climb from 2.5 to 12 in 100. With the sceptical prior they stay low, from 1.1 to 2.5." loading="lazy">
<figcaption>Figure 4: Useless programmes declared a success, in 100 simulated trials. Each point is uncertain by at most 0.2.</figcaption>
</figure>
{{% lectures/keynumber %}}
12 in 100
<!--slot-->

simulated trials of a useless programme claim success when the flat prior is
asked 20 times. Asked once, it is 2.5.

{{% /lectures/keynumber %}}

The sceptical prior raises fewer false alarms, yet they rise too (<a href="#fig-alarms" class="quarto-xref">Figure 4</a>).

So what is the first answer worth? Draw each trial's true effect from the
sceptic's own belief, so that most programmes do little. Stop by the same rule,
and count how many of the stopped programmes truly help.

{{% lectures/table %}}
<div class="table-scroll">

| Prior used | Chance claimed | Truly helped |
|:-----------|---------------:|-------------:|
| Sceptical  |             98 |           98 |
| Flat       |             98 |           91 |

</div>
<!--slot-->
Simulated trials stopped for success, with 20 looks: the chance claimed and the share that helped, in 100.
{{% /lectures/table %}}

The sceptic's claims come true as often as they say, looks or no looks. The
flat prior's do not.

{{% lectures/takeaway %}}

A posterior keeps its meaning however often you look, if you mean the prior.
The false alarms of the rule rise all the same.

{{% /lectures/takeaway %}}

Regulators ask about that second number, also for Bayesian trials.[^6] How
to set bars for planned looks is in
[Looking Too Often](/lectures/statistics/multiplicity/).

{{% lectures/deeper %}}
Why the plan is not in the posterior
<!--slot-->

The posterior is proportional to likelihood times prior. Suppose the trial stops
by a rule that looks only at data already seen. The chance of the whole record,
including the decision to stop, is then the chance of the data times a factor
that does not contain <span class="lc-nowrap">\(\theta\).</span> It cancels when the curve is scaled.

Now let \(q\) be the posterior probability that \(\theta < 0\) at the stop. If
effects and data really are drawn from prior and model, then for every stopping
rule of this kind

$$E(q \mid \text{stop}) = P(\theta < 0 \mid \text{stop})$$

The average claim equals the share that is true, as in the simulation. The
false alarm rate asks something else: the chance of stopping **given**
<span class="lc-nowrap">\(\theta = 0\),</span> one value, over all the data that might have come. That does
depend on every look.

The argument needs the prior to describe the world, and the model too. A flat
prior on a log odds ratio describes no world: it says that almost all treatments
have enormous effects. It also needs the rule to use only what has been seen.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
risk <- 0.28    # an event under usual care
block <- 20     # patients added to each arm at a time
steps <- 20     # so up to 400 patients an arm
trials <- 1e5
# one row a trial, one column each time patients are added
simulate <- function(or, seed) {
  set.seed(seed)
  odds <- or * risk / (1 - risk)
  events <- function(p) {
    m <- matrix(rbinom(trials * steps, block, p), trials)
    for (k in 2:steps) m[, k] <- m[, k - 1] + m[, k]
    m
  }
  a <- events(odds / (1 + odds)); e <- events(risk)
  n <- matrix(block * 1:steps, trials, steps, byrow = TRUE)
  b <- n - a; f <- n - e
  h <- 0.5 * (a == 0 | b == 0 | e == 0 | f == 0) # empty cells
  list(lor = log((a + h) * (f + h) / ((b + h) * (e + h))),
       var = 1/(a+h) + 1/(b+h) + 1/(e+h) + 1/(f+h))
}
# chance of help in every trial at every look; var0 = Inf is flat
helps <- function(s, var0 = Inf) {
  w <- 1 / var0 + 1 / s$var
  pnorm(-(s$lor / s$var) / sqrt(w))
}
# which look stops each trial, with so many equal looks
run <- function(s, var0 = Inf, looks = 5, bar = 0.975,
                give = NULL) {
  cols <- seq(steps / looks, steps, steps / looks)
  win <- helps(s, var0)[, cols, drop = FALSE] > bar
  out <- win
  if (!is.null(give)) out <- win | give[, cols]
  stop <- ifelse(rowSums(out) > 0,
                 max.col(out, ties.method = "first"), looks)
  at <- cbind(seq_along(stop), stop)
  list(win = win[at], stop = stop, col = cols[stop],
       patients = 2 * block * cols[stop])
}
null <- simulate(1, seed = 2)
how_many <- c(1, 2, 5, 10, 20)
alarms <- sapply(c(Flat = Inf, Sceptic = s0^2), function(v)
  sapply(how_many, function(k) mean(run(null, v, k)$win)))
rownames(alarms) <- how_many
round(100 * alarms, 1)
```

       Flat Sceptic
    1   2.5     1.1
    2   4.1     1.4
    5   7.0     1.9
    10  9.5     2.2
    20 12.0     2.5

``` r
noise <- 1.96 * sqrt(alarms * (1 - alarms) / trials)
```

``` r
points <- data.frame(
  looks = rep(how_many, 2), rate = 100 * as.vector(alarms),
  noise = 100 * as.vector(noise),
  prior = rep(c("Flat prior", "Sceptical prior"), each = 5))
ggplot(points, aes(looks, rate, colour = prior,
                   linetype = prior, shape = prior)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = rate - noise, ymax = rate + noise),
                width = 0.6, linetype = "solid") +
  scale_colour_manual(values = c("#161c26", "#0f7981")) +
  scale_linetype_manual(values = c("dotted", "solid")) +
  scale_x_continuous(breaks = how_many) +
  ylim(0, 13) +
  labs(x = "Number of looks", y = "False alarms in 100",
       colour = NULL, linetype = NULL, shape = NULL)
```

``` r
set.seed(3)
truths <- exp(rnorm(trials, 0, s0)) # drawn from the sceptic
world <- simulate(truths, seed = 4)
kept <- function(var0, looks = 20) {
  r <- run(world, var0, looks)
  claimed <- helps(world, var0)[cbind(1:trials, r$col)]
  c(stopped = mean(r$win), claimed = mean(claimed[r$win]),
    true = mean(truths[r$win] < 1))
}
meant <- rbind("Sceptical" = kept(s0^2), "Flat" = kept(Inf))
round(100 * meant, 1)
```

              stopped claimed true
    Sceptical    13.4    98.1 98.2
    Flat         23.9    98.4 90.8

{{% /lectures/code %}}

## The winner looks too good

Take programmes with a true odds ratio of 0.75, close to ours. Look five
times, with a flat prior, and keep the trials that stop for success.

<figure id="fig-early">
<img src="figures/fig-early-1.svg" alt="Two lines over the five looks. Reported with a flat prior, the odds ratio climbs from 0.39 at the first look to 0.69 at the fifth, staying below the true 0.75. Reported with the sceptical prior it stays close to 0.75 at every look." loading="lazy">
<figcaption>Figure 5: The average odds ratio reported by simulated trials that stopped for success at each look. The truth is 0.75. Lower means a bigger claimed effect.</figcaption>
</figure>

Trials that stop at the first look report 0.39 on average,
much as our six months did (<a href="#fig-early" class="quarto-xref">Figure 5</a>). With few patients, only a lucky, large
difference clears the bar.

The sceptical prior pulls an early winner back towards 1, hardest when patients
are few. Here it lands near the truth, partly by our choice of truth. When the
true odds ratio is 0.6, early winners read about
0.49 with a flat prior and
0.73 with the sceptical one, which now pulls too far.

Real trials stopped early for benefit reported
larger effects than trials of the same questions that were not stopped, most of
all when they had counted few events.[^7]

{{% lectures/code %}}

``` r
middling <- simulate(modest, seed = 5)
r <- run(middling)
at <- cbind(1:trials, r$col)
raw <- middling$lor[at]
shrunk <- (middling$lor / middling$var)[at] /
  (1 / s0^2 + 1 / middling$var[at])
by_look <- function(x) {
  exp(tapply(x[r$win], r$stop[r$win], mean))
}
said <- rbind(flat = by_look(raw), sceptic = by_look(shrunk))
round(said, 2)
```

               1    2    3    4    5
    flat    0.39 0.53 0.61 0.66 0.69
    sceptic 0.75 0.73 0.74 0.76 0.77

``` r
share_first <- mean(r$win & r$stop == 1) / mean(r$win)
# the same, when the programme is as good as hoped
strong <- simulate(0.6, seed = 6)
r6 <- run(strong)
i6 <- cbind(1:trials, r6$col)
s6 <- (strong$lor / strong$var)[i6] /
  (1 / s0^2 + 1 / strong$var[i6])
early6 <- r6$win & r6$stop < 5
hoped_said <- exp(c(flat = mean(strong$lor[i6][early6]),
                    sceptic = mean(s6[early6])))
round(hoped_said, 2)
```

       flat sceptic 
       0.49    0.73 

``` r
wins <- data.frame(
  look = rep(1:5, 2), or = c(said["flat", ], said["sceptic", ]),
  prior = rep(c("Flat prior", "Sceptical prior"), each = 5))
ggplot(wins, aes(look, or, colour = prior, linetype = prior,
                 shape = prior)) +
  geom_hline(yintercept = modest, linewidth = 0.4) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  annotate("text", x = 5, y = 0.84, hjust = 1,
           label = paste("Truth,", modest)) +
  scale_colour_manual(values = c("#161c26", "#0f7981")) +
  scale_linetype_manual(values = c("dotted", "solid")) +
  ylim(0.3, 0.9) +
  labs(x = "Look at which the trial stopped",
       y = "Reported odds ratio",
       colour = NULL, linetype = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Write the rule before the first patient

A rule chosen after a peek can be bent to give the wanted answer. So it is
fixed first and tried on invented trials. Its false alarms, its chance of
finding a real effect and the patients it uses are its
**operating characteristics**.

The clinic plans a larger trial: up to 800 patients, a look
after every 160, and
the same hope of an odds ratio of 0.6.

{{% lectures/table %}}
<div class="table-scroll">

| Rule                     | False alarms | Found | Patients |
|:-------------------------|-------------:|------:|---------:|
| One look, flat prior     |          2.5 |    86 |      800 |
| Five looks, flat prior   |          7.0 |    89 |      431 |
| Five looks, sceptic      |          1.9 |    78 |      602 |
| Five looks, stricter bar |          2.5 |    78 |      536 |

</div>
<!--slot-->
Four designs, simulated. False alarms in 100 when the programme does nothing. Found in 100, and average patients, when its odds ratio is 0.6.
{{% /lectures/table %}}

No rule wins on everything. Five looks at the same bar find the most and save
many patients, at 7 false alarms in 100. The sceptic
and a stricter bar of 99.2 buy the alarms back, and find the effect less often.
The clinic takes the sceptic, whose yes should persuade a doubter. The
stricter bar would be a fair choice too, with fewer patients.

A trial should also be able to give up.

Our first idea was to give up when the enthusiast's chance of helping enough
falls below 5 in 100. In simulated useless trials that almost never happened:
0.8 in 100. A plainer rule asks the trial alone, and gives up below 10 in 100.
It ends 39 useless trials in 100 early, and still
finds a working programme in 78 in 100.

The statistician writes down both rules, the five looks and these numbers. The
looking is done by people who treat nobody in the trial, usually a **data monitoring committee**. Harm to
patients can stop a trial on weaker evidence than benefit.

None of these rules weighs what the programme costs against what it saves. That
is [From Belief to Action](/lectures/bayesian-statistics/decisions/).

{{% lectures/deeper %}}
For the protocol and the report
<!--slot-->

**Say before the first patient:** the outcome and the model; each prior and why;
the band; the dates or numbers of the looks; the bars for success and for giving
up; who sees the results; and the operating characteristics, for more than one
true effect.

**The simulation's own doubt.** A rate \(p\) from \(B\) simulated trials has a
standard error of <span class="lc-nowrap">\(\sqrt{p(1-p)/B}\).</span> With 100,000 trials it is below
0.16 in 100. Its larger doubts are the guesses
it rests on: the risk under usual care, patients who arrive in equal numbers,
outcomes known at once. Vary them.

**The sceptic as a bar.** A sceptical prior acts like a higher bar, highest at
the first looks. Write \(z\) for the estimated gain, <span class="lc-nowrap">\(-\hat{\theta}\),</span> over its
standard error, and \(v\) for the variance. The sceptic's chance passes 0.975 when

$$z > 1.96 \sqrt{1 + v / s_0^2}$$

In the planned trial, with the hoped-for effect, that is about
3.46 at the first look and 2.34 at the
last, against 1.96 for a flat prior.

**A check.** With one look the flat-prior rule should raise 2.5 false alarms
in 100, and the simulation gives 2.5.

**One more truth.** Designs are often judged at the hoped-for effect. At a
smaller one they do much worse.

With a true odds ratio of 0.75 the chosen design succeeds in
33 trials in 100.

**After an early stop** report the posterior under the planned prior and under
others, say at which look and by which rule it stopped, and follow the patients
on.

**A sentence for a report**, for a stop at the third look: "The trial stopped at the third of five planned
looks, when the posterior probability of an odds ratio below 1, under the
pre-specified sceptical prior (normal on the log odds ratio, mean 0, standard
deviation 0.26), exceeded 0.975. In simulations this rule declared
success for a useless treatment in 1.8 of 100
trials."

{{% lectures/code %}}

``` r
arm_n <- block * steps / 5 * 1:5 # patients an arm at each look
p1 <- plogis(qlogis(risk) + hoped)
v <- (1 / (p1 * (1 - p1)) + 1 / (risk * (1 - risk))) / arm_n
sceptic_bar <- qnorm(bar) * sqrt(1 + v / s0^2)
round(sceptic_bar, 2)
```

    [1] 3.46 2.81 2.56 2.42 2.34

``` r
chosen <- function(s) {
  run(s, s0^2, 5, give = low(s, Inf, 0, plain_low))
}
small_found <- mean(chosen(middling)$win)
full <- list(none = chosen(null), works = chosen(strong))
c(found_at_modest = small_found,
  sapply(full, function(r) mean(r$patients)))
```

    found_at_modest            none           works 
            0.32608       610.72960       595.68160 

``` r
chosen_alarm <- mean(full$none$win)
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So may we stop now? Not on the six months. The sceptic is not convinced, and a
rule that stops there raises more false alarms and reports winners that are too
good. The trial is invented, and says nothing about whether exercise works.

The director puts another pile on the desk: twenty-two trials of one cheap drug
after a heart attack. One trial at a time, we can manage. What do we do with
twenty-two?

Next: [The Magnesium Affair](/lectures/bayesian-statistics/evidence/).

{{% lectures/code %}}

``` r
plans <- list(
  "One look, flat prior" = list(Inf, 1, 0.975),
  "Five looks, flat prior" = list(Inf, 5, 0.975),
  "Five looks, sceptic" = list(s0^2, 5, 0.975),
  "Five looks, stricter bar" = list(Inf, 5, strict))
oc <- t(sapply(plans, function(p) {
  none <- run(null, p[[1]], p[[2]], p[[3]])
  works <- run(strong, p[[1]], p[[2]], p[[3]])
  c(alarm = mean(none$win), found = mean(works$win),
    size = mean(works$patients))
}))
round(cbind(100 * oc[, 1:2], size = oc[, 3]), 1)
```

                             alarm found  size
    One look, flat prior       2.5  85.8 800.0
    Five looks, flat prior     7.0  89.3 430.9
    Five looks, sceptic        1.9  78.0 602.2
    Five looks, stricter bar   2.5  77.8 535.6

``` r
# TRUE when the chance of helping enough has fallen below 'lim'
low <- function(s, var0, m0, lim) {
  w <- 1 / var0 + 1 / s$var
  m <- (m0 / var0 + s$lor / s$var) / w
  pnorm(log(0.9), m, sqrt(1 / w)) < lim
}
stopping <- function(s, ...) {
  r <- run(s, s0^2, 5, give = low(s, ...))
  c(alarm_or_found = mean(r$win),
    gave_up = mean(!r$win & r$col < steps),
    patients = mean(r$patients))
}
keen_none <- stopping(null, s0^2, hoped, keen_low)
plain_none <- stopping(null, Inf, 0, plain_low)
plain_works <- stopping(strong, Inf, 0, plain_low)
rbind(keen_none, plain_none, plain_works)
```

                alarm_or_found gave_up patients
    keen_none          0.01857 0.00751 794.5712
    plain_none         0.01845 0.39072 610.7296
    plain_works        0.77696 0.01115 595.6816

{{% lectures/then %}}
For the protocol and the report
{{% /lectures/then %}}
{{% /lectures/code %}}

[^1]: The trial is simulated, by us; only the patients' age, sex and
    diagnosis are real: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano,
    R. (1989). *Heart Disease* &#91;dataset&#93;. <https://doi.org/10.24432/C52P4X>,
    CC BY 4.0.

[^2]: Spiegelhalter, D. J., Freedman, L. S., & Parmar, M. K. B. (1994).
    Bayesian approaches to randomized trials. *Journal of the Royal Statistical
    Society. Series A*, 157(3), 357. <https://doi.org/10.2307/2983527>

[^3]: Parmar, M. K. B., Griffiths, G. O., Spiegelhalter, D. J., Souhami,
    R. L., Altman, D. G., & van der Scheuren, E. (2001). Monitoring of large
    randomised clinical trials: a new approach with Bayesian methods. *The
    Lancet*, 358(9279), 375-381.
    <https://doi.org/10.1016/S0140-6736(01)05558-1>

[^4]: Kruschke, J. K. (2018). Rejecting or accepting parameter values in
    Bayesian estimation. *Advances in Methods and Practices in Psychological
    Science*, 1(2), 270-280. <https://doi.org/10.1177/2515245918771304>

[^5]: ISIS-2 Collaborative Group (1988). Randomised trial of intravenous
    streptokinase, oral aspirin, both, or neither among 17,187 cases of
    suspected acute myocardial infarction: ISIS-2. *The Lancet*, 332(8607),
    349-360. <https://doi.org/10.1016/S0140-6736(88)92833-4>

[^6]: Ryan, E. G., Brock, K., Gates, S., & Slade, D. (2020). Do we need to
    adjust for interim analyses in a Bayesian adaptive trial design? *BMC
    Medical Research Methodology*, 20, 150.
    <https://doi.org/10.1186/s12874-020-01042-7>

[^7]: Bassler, D., Briel, M., Montori, V. M., and others (2010). Stopping
    randomized trials early for benefit and estimation of treatment effects.
    *JAMA*, 303(12), 1180-1187. <https://doi.org/10.1001/jama.2010.310>
