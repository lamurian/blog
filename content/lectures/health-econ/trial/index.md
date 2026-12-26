---
title: The Trial with a Price Tag
description: >-
  One ratio from one trial, and the director asks how sure we are. Costs are
  skewed, answers are missing, and money and health move together. We analyse a
  simulated trial with its price tag attached, gaps and all.
date: 2026-12-26T00:00:00.000Z
weight: 90
tags:
  - health-economics
  - r
math: true
params:
  kind: lecture
---


The director has the napkin from [the last chapter](/lectures/health-econ/comparison/):
about US\$ 5,050 for each extra quality-adjusted life year, or QALY: a year of life
in full health. "One trial, 302 people," says the director. "How sure are you?"

The doctor answers first. "It is a randomised trial. We subtracted two means and
divided."

"Then tell me," says the director, "what happens if you run it again."

We cannot run it again. We can look much harder at the run we have, in a
**within-trial analysis**: costs and health effects estimated from the patients of one trial,
while it watched them.

## A tidy file with three problems

The trial is **simulated**. Age, sex and diagnosis come from the 302 different
patients of our folder,[^1] but nobody was ever randomised to anything, and
nothing here says whether exercise works. Half of them are in the exercise
programme and half in usual care, the two **arms** of the trial. The code turns
their questionnaire answers into **utilities**, a score on which 1 is full health
and 0 is as good as dead, as in
[How Much Is a Better Year?](/lectures/health-econ/outcomes/). It turns what they
used into costs. The unit costs (US\$ 4 a session, 15 a visit, 60 a night in hospital)
are **illustrative**: we invented them. All money is in US\$ of 2022.

First we look. What does a patient cost, and how much of the file is empty?

<figure id="fig-costs">
<img src="figures/fig-costs-1.svg" alt="Two histograms, one above the other. In usual care most patients cost under US$ 100, with a long thin tail of single patients beyond 3,000. In the programme arm the bulk lies between 200 and 500, with a similar tail. In both arms the mean lies well away from the median, towards the tail." loading="lazy">
<figcaption>Figure 1: First-year cost per patient in each arm, patients with known costs. Solid line: mean. Dashed line: median. Short marks under the bars: one per patient. Simulated trial, illustrative unit costs, US$ of 2022.</figcaption>
</figure>

The costs are **skewed**: most patients are cheap and a few, with many nights in
hospital, are very expensive. The median is
US\$ 232 and the largest bill
US\$ 3,232. That is the first
problem. The second is the empty cells: cost is unknown for
23 patients
(15%) in the
programme and 27
(18%) in usual care, and QALYs for
33 and
32. The third cannot be seen yet:
the two outcomes belong to the same people.

{{% lectures/code %}}

``` r
trial <- read.csv("../../data/trial.csv", na.strings = "",
  colClasses = c(eq_0 = "character", eq_6 = "character",
                 eq_12 = "character")) # simulated
values <- read.csv("../../data/eq5d.csv")
utility <- function(answers) {
  loss <- sapply(1:5, function(d) {
    level <- as.integer(substr(answers, d, d))
    values$loss[5 * (d - 1) + level]
  })
  1 - rowSums(loss)
}
trial$u_0 <- utility(trial$eq_0)
trial$u_6 <- utility(trial$eq_6)
trial$u_12 <- utility(trial$eq_12)
# from death on, the utility is 0
trial$u_6[trial$died == 1 & trial$death_month < 6] <- 0
trial$u_12[trial$died == 1 & trial$death_month < 12] <- 0
trial$qaly <- with(trial, (u_0 + 2 * u_6 + u_12) / 4)
trial$cost <- with(trial, 4 * sessions + 15 * visits + 60 * nights)
```

``` r
trial$arm <- factor(trial$arm, levels = c("usual", "programme"))
c(median = median(trial$cost, na.rm = TRUE),
  mean = mean(trial$cost, na.rm = TRUE),
  max = max(trial$cost, na.rm = TRUE))
```

       median      mean       max 
     232.0000  305.4722 3232.0000 

``` r
sapply(split(trial[c("cost", "qaly")], trial$arm),
       function(d) colSums(is.na(d)))
```

         usual programme
    cost    27        23
    qaly    32        33

``` r
library(ggplot2)
known <- trial[!is.na(trial$cost), ]
arms <- levels(known$arm)
centre <- data.frame(arm = factor(arms, arms),
  mean = tapply(known$cost, known$arm, mean),
  median = tapply(known$cost, known$arm, median))
ggplot(known, aes(cost, fill = arm)) +
  geom_histogram(binwidth = 100, boundary = 0, colour = NA) +
  geom_rug(alpha = 0.4) +
  geom_vline(data = centre, aes(xintercept = mean)) +
  geom_vline(data = centre, aes(xintercept = median),
             linetype = "dashed") +
  facet_wrap(~arm, ncol = 1) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981")) +
  labs(x = "Cost in the first year (US$, 2022)", y = "Patients") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## The budget is paid in means

With a tail like that, a statistics course suggests two cures: report the median,
or take logarithms to pull the tail in. The logarithm of a zero cost does not
exist, so people add a dollar first. Let us try all three summaries.

Now suppose the director treats 1,000 patients. The bill is the **mean** cost
times 1,000, because the mean is by definition the total shared out evenly. The
median patient in the programme costs
US\$ 338, and 1,000 times that falls short of the bill by
about US\$ 92,000.
The number made from logs answers no budget question at all, and changes if we add
10 dollars instead of 1. Thompson and Barber put the point plainly in 2000: tests
on logged costs and rank tests do not compare mean costs, and the mean is what a
decision about money needs.[^2]

So we keep the mean, tail and all. A linear model with one predictor, the arm,
gives the difference of the two means and its uncertainty.

The programme costs US\$ 253 more per patient. The **standard error**, US\$ 53, says how much such a
difference typically wobbles from one sample to the next. The 95% **confidence
interval** runs from US\$ 148 to 357.

Does skew spoil that interval? It assumes that the *mean* of each arm behaves like
a bell curve, not that the patients do, and with over a hundred in each arm that is
usually near enough. Thompson and Barber advise a check that assumes no shape,
which we do below. Note also what `lm()` did without telling us: it dropped every
patient with an unknown cost. We will come back for them.

{{% lectures/code %}}

``` r
by_arm <- function(f) tapply(known$cost, known$arm, f)
round(rbind(
  mean = by_arm(mean),
  median = by_arm(median),
  from_logs = by_arm(function(x) exp(mean(log(x + 1))) - 1)))
```

              usual programme
    mean        177       430
    median       45       338
    from_logs    31       355

``` r
cost_model <- lm(cost ~ arm, trial)
extra <- coef(summary(cost_model))["armprogramme", 1:2]
round(extra, 1)
```

      Estimate Std. Error 
         252.5       53.0 

``` r
ci <- confint(cost_model)["armprogramme", ]
round(ci)
```

     2.5 % 97.5 % 
       148    357 

{{% /lectures/code %}}

## They did not start level

A patient's QALYs for the year are the area under their utility, and
that area includes the utility they **started** with. Chance need not hand out
equal starts.

The programme arm began
0.017 lower than usual care.
The plain difference of 0.037 QALYs carries that handicap,
and the programme had nothing to do with it.

The fix is a regression that compares patients who started at the same utility:

$$\text{QALY}_i = \beta_0 + \beta_1\,\text{programme}_i + \beta_2\,u_{0i} + \varepsilon_i$$

Here \(\text{programme}_i\) is 1 in the programme and 0 in usual care,
\(u_{0i}\) is the utility at the start, \(\varepsilon_i\) is what is left over, and
\(\beta_1\) is what we want: the extra QALYs at an equal start. It is
0.050, with a standard error of 0.017.
Manca, Hawkins and Sculpher showed that widely used ways of ignoring the start
give wrong QALY differences when the arms begin unequal, whether or not the
imbalance is "statistically significant".[^3]
Subtracting each patient's start from their QALYs is not the same thing. That
assumes each point of utility at the start carries over fully to the year, while
the regression estimates how much does:
\(\beta_2\) is 0.79.

{{% lectures/code %}}

``` r
round(tapply(trial$u_0, trial$arm, mean), 3)
```

        usual programme 
        0.800     0.783 

``` r
raw <- lm(qaly ~ arm, trial)
adjusted <- lm(qaly ~ arm + u_0, trial)
round(c(unadjusted = coef(raw)[["armprogramme"]],
        adjusted = coef(adjusted)[["armprogramme"]]), 3)
```

    unadjusted   adjusted 
         0.037      0.050 

``` r
effect <- coef(summary(adjusted))["armprogramme", 1:2]
round(effect, 3)
```

      Estimate Std. Error 
         0.050      0.017 

{{% /lectures/code %}}

## Keep the pairs together

We have extra cost and extra QALYs, so the ratio is
252.50 divided by
0.050, or about
US\$ 5,050 a QALY. How
sure is it? We cannot treat the top and the bottom as two separate facts, since
one person supplies both.

A **correlation** of -0.23 means that patients
who cost more tended to have fewer QALYs. A bad year brings both nights in
hospital and poor health.

The **bootstrap** imitates running the trial again. Within each arm we draw as
many patients as the arm holds, at random and **with replacement**, so that one
patient may be drawn twice and another not at all. Each drawn patient brings their
cost *and* their QALYs. We recompute both differences, and repeat 2,000 times.

The spread of the 2,000 cost differences, US\$ 55, is
close to the standard error of the model, so the interval above was fine. The two
differences correlate at -0.14. Had we
redrawn costs and QALYs separately, we would have forced that to about zero. Here
the link is weak and matters little. In another trial it can matter a lot.

We fitted two separate equations, and the shared draws kept them tied. **Seemingly
unrelated regression** instead fits both at once. With the same predictors in both
it gives the same answers as fitting them apart. Ours differ only by the baseline. A tutorial by Ben
and others combines it with the bootstrap.[^4]

Now we draw every pair on the **cost-effectiveness plane**: extra QALYs across,
extra cost up. A **threshold**, the most we would pay for a QALY, is a straight
line through zero. A point below the line is worth it at that price. The four
thresholds are those of [Is It Worth It?](/lectures/health-econ/comparison/):
14% and 51% of Indonesia's GDP per person, from an estimate of what its health
system gives up to pay for something new, and one and three times that GDP.

<figure id="fig-cloud">
<img src="figures/fig-cloud-1.svg" alt="A cloud of dots centred near 0.05 extra QALYs and 250 extra dollars, almost wholly right of zero QALYs. The lines for 662 and 2,413 pass below nearly all of it, the line for 4,731 cuts through its middle, and the line for 14,192 passes above nearly all of it." loading="lazy">
<figcaption>Figure 2: Extra cost and extra QALYs, adjusted for the start, in 2,000 bootstrap draws. Lines: thresholds in US$ per QALY. Cross: the trial’s own estimate. Simulated trial, illustrative unit costs, US$ of 2022.</figcaption>
</figure>
{{% lectures/code %}}

``` r
both <- trial[complete.cases(trial[c("cost", "qaly")]), ]
nrow(both)
```

    [1] 237

``` r
round(cor(both$cost, both$qaly), 2)
```

    [1] -0.23

``` r
redraw <- function(d) {
  rows <- split(seq_len(nrow(d)), d$arm)
  d[unlist(lapply(rows, sample, replace = TRUE)), ]
}
differences <- function(d) {
  c(cost = coef(lm(cost ~ arm, d))[[2]],
    qaly = coef(lm(qaly ~ arm + u_0, d))[[2]],
    raw = coef(lm(qaly ~ arm, d))[[2]])
}
set.seed(90)
boot <- t(replicate(2000, differences(redraw(trial))))
round(apply(boot, 2, sd), 3)
```

      cost   qaly    raw 
    55.177  0.016  0.025 

``` r
round(cor(boot[, "cost"], boot[, "qaly"]), 2)
```

    [1] -0.14

``` r
spending <- read.csv("../../data/spending.csv")
gdp <- spending$gdp_usd[spending$code == "IDN" &
                          spending$year == 2022]
threshold <- round(gdp * c(0.14, 0.51, 1, 3))
names(threshold) <- threshold
round(gdp)
```

    [1] 4731

``` r
unname(threshold)
```

    [1]   662  2413  4731 14192

``` r
labels <- data.frame(value = threshold,
  qaly = pmin(0.107, 470 / threshold),
  text = paste("US$", format(threshold, big.mark = ",",
                             trim = TRUE)))
labels$cost <- labels$qaly * labels$value
ggplot(as.data.frame(boot), aes(qaly, cost)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_point(alpha = 0.15) +
  geom_abline(data = labels, aes(slope = value, intercept = 0),
              linetype = "dashed") +
  geom_label(data = labels, aes(label = text), size = 3.5) +
  annotate("point", x = effect[[1]], y = extra[[1]], shape = 4,
           size = 4, stroke = 2, colour = "#161c26") +
  coord_cartesian(xlim = c(-0.01, 0.12), ylim = c(0, 500)) +
  labs(x = "Extra QALYs", y = "Extra cost (US$, 2022)")
```

{{% /lectures/code %}}

## A ratio that falls off the edge

It is tempting to report the middle 95% of the 2,000 ratios. We try it with the
adjusted effect and, to see what can go wrong, with the unadjusted one.

With the adjusted effect that range of ratios runs from about
US\$ 2,200 to
15,600, a wide and lopsided range.
With the unadjusted one, 7% of the draws
have no health gain at all, and the "interval" runs from a large negative number
to a larger positive one. It is nonsense. As extra QALYs shrink towards zero the
ratio shoots towards infinity, and past zero it returns from minus infinity. A
negative ratio may even mean opposite things: costs more and does less, or saves
money and does more. When the cloud touches the vertical axis, do not put an
interval around the ratio.

Ask instead about each threshold, written <span class="lc-nowrap">\(\lambda\).</span> The **net benefit** is the
extra QALYs turned into money, less the extra cost:
<span class="lc-nowrap">\(\lambda\,\Delta E - \Delta C\).</span> Above zero, the programme is worth it at that
price. We count the share of draws above zero.

Loosely, this is the **probability that the programme is cost-effective** at that
threshold. Strictly, it is the share of redrawn trials in which the net benefit
came out positive. Drawn for every threshold at once, it is the **cost-effectiveness
acceptability curve**.[^5]

<figure id="fig-ceac">
<img src="figures/fig-ceac-1.svg" alt="A curve that stays at zero up to about 2,000 dollars a QALY, rises steeply, passes near 0.45 at 4,731, and levels off close to 1 by 15,000." loading="lazy">
<figcaption>Figure 3: Share of bootstrap draws with a positive net benefit at each threshold. Dashed lines: the four thresholds. Simulated trial, illustrative unit costs, US$ of 2022, each outcome taken where known.</figcaption>
</figure>

At US\$ 662 and 2,413 the answer is a clear no or nearly so. At 4,731 it is close
to a coin toss, and at 14,192 almost certainly yes. The curve cannot say which
threshold is right. [How Wrong Could We Be?](/lectures/health-econ/uncertainty/)
takes it further.

{{% lectures/code %}}

``` r
middle <- function(x) round(quantile(x, c(0.025, 0.975)))
ratio_ci <- middle(boot[, "cost"] / boot[, "qaly"])
ratio_ci
```

     2.5% 97.5% 
     2206 15603 

``` r
mean(boot[, "raw"] <= 0)
```

    [1] 0.0675

``` r
middle(boot[, "cost"] / boot[, "raw"])
```

      2.5%  97.5% 
    -52837  74156 

``` r
chance <- function(draws, lambda) {
  sapply(lambda, function(l)
    mean(l * draws[, "qaly"] - draws[, "cost"] > 0))
}
round(chance(boot, threshold), 2)
```

      662  2413  4731 14192 
     0.00  0.04  0.44  0.97 

``` r
lambda <- seq(0, 20000, 250)
curve <- data.frame(lambda, share = chance(boot, lambda))
ggplot(curve, aes(lambda, share)) +
  geom_vline(xintercept = threshold, linetype = "dashed",
             colour = "grey50") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Threshold (US$ per QALY, 2022)",
       y = "Share of draws worth it")
```

{{% /lectures/code %}}

## Who is missing?

Before repairing the gaps, we ask who has them.

In both arms the patients with a gap had felt worse at the start. The last table
is a **logistic regression** for the chance of having a gap. It works with odds,
the chance of a gap divided by the chance of none. An odds ratio below 1 means
gaps get rarer as the value goes up. Each extra 0.1 of starting utility goes
with odds of a gap multiplied by 0.83.
Men (sex 1) also have fewer gaps. We wrote the file without any such rule, so that
is chance: a useful reminder.

The gaps are therefore not **missing completely at random**, as if a clerk had
spilled coffee on some pages. The most we can hope for is **missing at random**:
among patients who look alike in what we *did* record, those with gaps are like
those without. No test can show this, because the evidence would be in the empty
cells.[^6] In this simulated file we made answers go missing according to the arm, the
starting utility and chance, so it holds. With real patients, nobody knows.

The naive repair is to delete everybody with a gap.

This **complete case analysis** keeps 237 of 302 patients and gives US\$
246 and
0.050 QALYs. It throws away real answers, and
it speaks only for people who returned every form.

{{% lectures/code %}}

``` r
trial$gap <- is.na(trial$qaly) | is.na(trial$cost)
table(trial$arm, trial$gap)
```

               
                FALSE TRUE
      usual       119   32
      programme   118   33

``` r
round(tapply(trial$u_0, list(trial$arm, trial$gap), mean), 3)
```

              FALSE  TRUE
    usual     0.816 0.739
    programme 0.800 0.721

``` r
gaps <- glm(gap ~ arm + I(10 * u_0) + age + sex + disease,
            family = binomial, data = trial)
round(exp(cbind(odds_ratio = coef(gaps),
                confint.default(gaps)))[-1, ], 2)
```

                 odds_ratio 2.5 % 97.5 %
    armprogramme       1.01  0.58   1.78
    I(10 * u_0)        0.83  0.72   0.96
    age                0.97  0.94   1.01
    sex                0.47  0.25   0.88
    disease            1.68  0.89   3.19

``` r
round(differences(both), 3)
```

       cost    qaly     raw 
    245.974   0.050   0.037 

{{% /lectures/code %}}

## Fill the gaps many times

Writing the average into each empty cell is no better, since it pretends we know
what we do not. **Multiple imputation** fills each gap several times with
plausible values, so that the doubt survives.

Ours works like this. For a patient lacking a value, a regression on what we know
about people in their arm predicts it. We then find five patients with the closest
predictions and borrow the observed value of one of them, picked at random. This
is **predictive mean matching**, and it cannot invent a utility above 1 or a
negative bill. The three gappy columns are filled in turn, ten times over, each
helping to predict the others.

Three rules come with it. Arms are filled separately. Sessions are known for
everybody, so we impute only the cost of visits and nights. And the dead keep
their utility of 0, and never lend a value to the living.

We now have 25 complete files. A rule of thumb that Faria and others quote asks
for at least as many files as the percentage of patients with gaps, here
22. We analyse each one and combine the
answers by **Rubin's rules**. The estimate is the average of the 25. Its variance
adds two parts: the usual uncertainty inside a file, <span class="lc-nowrap">\(\bar{W}\),</span> the average of
the squared standard errors, and the disagreement between files, <span class="lc-nowrap">\(B\),</span> the
variance of the 25 estimates:

$$T = \bar{W} + \left(1 + \frac{1}{M}\right) B, \qquad M = 25$$

The square root of \(T\) is the standard error. The factor with \(M\) pays for
using a finite number of files.

For the cloud and the probabilities, we bootstrap each file 200 times and pool the
draws.

Imputation is not a way of finding the truth. It is the right arithmetic *if*
missing at random holds. So we ask what happens if it does not. Suppose the
patients who sent nothing back in the programme arm were worse off than their
look-alikes, by some amount of utility. We subtract it from their imputed values
and analyse again. This is a **sensitivity analysis**.

<figure id="fig-shift">
<img src="figures/fig-shift-1.svg" alt="A gently falling line with a shaded band. It starts just below the dashed line of the 0.053 QALYs needed at 4,731 dollars, stays far above the line of the 0.018 QALYs needed at 14,192 dollars, and its band reaches zero near a lowering of 0.2." loading="lazy">
<figcaption>Figure 4: Extra QALYs after multiple imputation, with 95% confidence interval, when imputed utilities in the programme arm are lowered by a set amount. Dashed: the extra QALYs needed to be worth it at two thresholds. Simulated trial, illustrative unit costs.</figcaption>
</figure>

With nothing taken off we are under missing at random. Each further step makes
the programme look poorer. A shortfall of 0.05 in utility lifts the ratio to about
US\$ 5,900.
At US\$ 14,192 the estimate stays on the right
side even with 0.2 taken off, though its interval then reaches zero. At
4,731 the question was never settled.

{{% lectures/code %}}

``` r
trial$other <- with(trial, 15 * visits + 60 * nights)
holes <- c("u_6", "u_12", "other")
borrow <- function(d, v, gap, donors) {
  again <- sample(donors, replace = TRUE) # the model's own doubt
  model <- reformulate(c("u_0", "age", "sex", "disease",
                         setdiff(holes, v)), v)
  guess <- predict(lm(model, d[again, ]), d)
  for (i in which(gap)) {
    near <- order(abs(guess[donors] - guess[i]))[1:5]
    d[i, v] <- d[donors[sample(near, 1)], v]
  }
  d
}
impute <- function(d) {
  gap <- is.na(d[holes])
  d$unseen_6 <- gap[, "u_6"]
  d$unseen_12 <- gap[, "u_12"]
  alive <- function(month) !(d$died == 1 & d$death_month < month)
  may_lend <- list(u_6 = alive(6), u_12 = alive(12),
                   other = alive(12))
  donors <- sapply(holes, simplify = FALSE, function(v)
    which(!gap[, v] & may_lend[[v]]))
  for (v in holes) # a first, rough filling
    d[gap[, v], v] <-
      sample(d[donors[[v]], v], sum(gap[, v]), replace = TRUE)
  for (turn in 1:10)
    for (v in holes) d <- borrow(d, v, gap[, v], donors[[v]])
  d$qaly <- with(d, (u_0 + 2 * u_6 + u_12) / 4)
  d$cost <- 4 * d$sessions + d$other
  d
}
set.seed(91)
filled <- replicate(25, simplify = FALSE,
  do.call(rbind, lapply(split(trial, trial$arm), impute)))
```

``` r
rubin <- function(formula, files = filled) {
  fits <- sapply(files, function(d)
    coef(summary(lm(formula, d)))["armprogramme", 1:2])
  estimate <- mean(fits[1, ])
  se <- sqrt(mean(fits[2, ]^2) + (1 + 1 / 25) * var(fits[1, ]))
  c(estimate = estimate, se = se,
    low = estimate - 1.96 * se, high = estimate + 1.96 * se)
}
pooled <- rbind(cost = rubin(cost ~ arm),
                qaly = rubin(qaly ~ arm + u_0))
round(pooled, 3)
```

         estimate     se     low    high
    cost  250.172 50.025 152.122 348.222
    qaly    0.048  0.014   0.020   0.076

``` r
set.seed(92)
boot_mi <- do.call(rbind, lapply(filled, function(d)
  t(replicate(200, differences(redraw(d))))))
round(chance(boot_mi, threshold), 2)
```

      662  2413  4731 14192 
     0.00  0.02  0.39  0.98 

``` r
worse <- function(delta) {
  files <- lapply(filled, function(d) {
    unseen <- (2 * d$unseen_6 + d$unseen_12) / 4
    d$qaly <- d$qaly - delta * unseen * (d$arm == "programme")
    d
  })
  rubin(qaly ~ arm + u_0, files)
}
delta <- c(0, 0.02, 0.05, 0.1, 0.2)
shifted <- data.frame(delta, t(sapply(delta, worse)))
shifted$ratio <- round(pooled["cost", "estimate"] /
                         shifted$estimate)
round(shifted[c("delta", "estimate", "low", "ratio")], 3)
```

      delta estimate    low ratio
    1  0.00    0.048  0.020  5227
    2  0.02    0.046  0.018  5470
    3  0.05    0.043  0.015  5881
    4  0.10    0.037  0.009  6723
    5  0.20    0.027 -0.002  9421

``` r
steps <- seq(0, 0.2, 0.01)
line <- data.frame(delta = steps, t(sapply(steps, worse)))
need <- data.frame(
  qaly = pooled["cost", "estimate"] / threshold[3:4],
  text = paste("needed at US$",
               format(threshold[3:4], big.mark = ",",
                      trim = TRUE)))
ggplot(line, aes(delta, estimate)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.2) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_hline(yintercept = 0) +
  geom_hline(data = need, aes(yintercept = qaly),
             linetype = "dashed") +
  geom_text(data = need, aes(x = 0.2, y = qaly, label = text),
            hjust = 1, vjust = -0.5, size = 3.5) +
  labs(x = "Utility taken off imputed values, programme arm",
       y = "Extra QALYs")
```

{{% /lectures/code %}}

## A table fit for a paper

Guidance from the ISPOR task force on trials asks for analysis by **intention to
treat**, with everybody counted in the arm they were randomised to, and for the
uncertainty to be shown.[^7] Multiple imputation is our main analysis,
because it keeps all 302. First we gather its numbers.

**Table 1.** Main analysis of the **simulated** trial, first year, 25
imputations. Costs are sessions, unplanned visits and hospital nights at
**illustrative** (invented) unit costs, as seen by whoever pays for the care; paid
work lost is not counted. One year, so nothing is discounted. Differences are
computed before rounding.

<div class="table-scroll">

| Per patient, first year | Usual care | Programme | Difference (95% CI) |
|:-----------------|-----------------:|-----------------:|-----------------:|
| Patients randomised | 151 | 151 |  |
| With a gap in cost or QALYs | 32 | 33 |  |
| Mean cost, US\$ 2022 | 182 | 433 | 250 (152 to 348) |
| Mean QALYs | 0.780 | 0.815 | 0.048 (0.020 to 0.076), adjusted |
| Cost per QALY, US\$ 2022 |  |  | 5,230 |

</div>

**Table 2.** Share of 5,000 pooled bootstrap draws with a positive net benefit,
**simulated** trial.

<div class="table-scroll">

| Threshold, US\$ per QALY (2022) |  662 | 2,413 | 4,731 | 14,192 |
|:--------------------------------|-----:|------:|------:|-------:|
| Probability worth it            | 0.00 |  0.02 |  0.39 |   0.98 |

</div>

**Table 3.** The same **simulated** trial with its empty cells treated in four
ways, illustrative unit costs. QALY differences are adjusted for the start.

<div class="table-scroll">

| How the gaps were handled | Extra cost, US\$ 2022 | Extra QALYs | US\$ per QALY |
|:-----------------|-----------------:|-----------------:|-----------------:|
| Each outcome where known (the napkin) | 253 | 0.050 | 5,050 |
| Complete cases only | 246 | 0.050 | 4,920 |
| Multiple imputation | 250 | 0.048 | 5,230 |
| Imputed, programme gaps 0.05 worse | 250 | 0.043 | 5,880 |

</div>

The first three rows of Table 3 agree closely, and nobody should expect that
in general. A trial with many gaps, or with gaps tied to how patients fared, can
change its answer with its method.

Now a luxury that no real trial has. We made this one from a process whose average
effect we know: about 0.051 QALYs and US\$ 245 a patient in the first year. We even
picked a draw that lands near it, so that the chapter is about method. All our
estimates are close, which proves none of the methods right. One sample cannot.

{{% lectures/code %}}

``` r
arm_mean <- function(v) {
  rowMeans(sapply(filled, function(d)
    tapply(d[[v]], d$arm, mean)))
}
mc <- arm_mean("cost")
mq <- arm_mean("qaly")
p_mi <- chance(boot_mi, threshold)
dc <- pooled["cost", ]
dq <- pooled["qaly", ]
icer <- dc[["estimate"]] / dq[["estimate"]]
cc <- differences(both)
usd <- function(x) format(round(x), big.mark = ",")
f3 <- function(x) sprintf("%.3f", x)
```

{{% /lectures/code %}}

## What we can say

In this simulated trial, over one year, the programme cost about
US\$ 250 more per patient and gave about
0.048 more QALYs. At a threshold of one GDP per person,
US\$ 4,731, we cannot tell whether that is worth paying: the
probability is 0.39. At the lower estimates of
US\$ 662 to 2,413 it is very unlikely to be, and
at three times GDP, US\$ 14,192, very likely.

We cannot say that exercise works, because nobody exercised. With a real trial we
could not say why the gaps are there, only show what different reasons would do.
We have nothing on what happens after month 12. And a good ratio would still not
tell the director whether the money is there.

The director turns the table over, as if there might be more on the back. "A year.
Your patients are about 56. What happens to them in month
thirteen?"

The trial counted costs for a year, and the patients will live longer than that.
To follow them further we need a model, and that is
[A Thousand Patients Who Do Not Exist](/lectures/health-econ/model/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The trial in
    [trial.csv](/lectures/data/trial.csv) is simulated by us from these records.

[^2]: Thompson, S. G., & Barber, J. A. (2000). How should cost data in
    pragmatic randomised trials be analysed? *BMJ*, 320(7243), 1197--1200.
    <https://doi.org/10.1136/bmj.320.7243.1197>

[^3]: Manca, A., Hawkins, N., & Sculpher, M. J. (2005). Estimating mean QALYs
    in trial-based cost-effectiveness analysis: the importance of controlling for
    baseline utility. *Health Economics*, 14(5), 487--496.
    <https://doi.org/10.1002/hec.944>

[^4]: Ben, Â. J., van Dongen, J. M., El Alili, M., Esser, J. L., Broulíková,
    H. M., & Bosmans, J. E. (2023). Conducting trial-based economic evaluations
    using R: a tutorial. *PharmacoEconomics*, 41(11), 1403--1413.
    <https://doi.org/10.1007/s40273-023-01301-7>

[^5]: Fenwick, E., Claxton, K., & Sculpher, M. (2001). Representing
    uncertainty: the role of cost-effectiveness acceptability curves. *Health
    Economics*, 10(8), 779--787. <https://doi.org/10.1002/hec.635>

[^6]: Faria, R., Gomes, M., Epstein, D., & White, I. R. (2014). A guide to
    handling missing data in cost-effectiveness analysis conducted within
    randomised controlled trials. *PharmacoEconomics*, 32(12), 1157--1170.
    <https://doi.org/10.1007/s40273-014-0193-3>

[^7]: Ramsey, S. D., Willke, R. J., Glick, H., Reed, S. D., Augustovski, F.,
    Jonsson, B., Briggs, A., & Sullivan, S. D. (2015). Cost-effectiveness analysis
    alongside clinical trials II: an ISPOR Good Research Practices Task Force
    report. *Value in Health*, 18(2), 161--172.
    <https://doi.org/10.1016/j.jval.2015.02.001>. Guidance by experts.
