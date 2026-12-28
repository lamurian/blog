---
title: The Ruler That Wobbles
description: >-
  A blood pressure read twice gives two numbers, and noise like that can hide an
  effect or invent one. We add noise to real data ourselves, watch what it does,
  and repair it by reading a few people twice.
date: 2021-02-13T00:00:00.000Z
weight: 160
tags:
  - measurement-error
  - regression
  - r
math: true
params:
  kind: lecture
---


The doctor has a note about one patient with high blood pressure. At one visit
the systolic pressure, the upper number, was 133 mm Hg. Six
months later it was 123.

"Ten points apart," says the doctor. "Which one is the pressure?"

"Neither one, by itself," says the statistician. "Your ruler wobbles."

This patient is from a real trial in 757 people with high blood
pressure at 32 health centres in Ghana.[^1] There, ten points was nothing
special. Of the 552 patients measured at both visits, half
differed by 12 mm Hg or more. Some of that is real change over
six months. The rest is the day: the stairs, the talk, the cuff. That part we
call **noise**, or wobble.

The doctor is not worried. "For one patient, maybe. We study thousands. Surely
the wobbles cancel."

{{% lectures/code %}}

``` r
ghana <- read.csv("../../data/ghana.csv")
visits <- ghana[complete.cases(ghana[c("sbp_6", "sbp_12")]), ]
gap <- abs(visits$sbp_12 - visits$sbp_6)
c(patients = nrow(visits), typical = median(gap),
  ten_or_more = mean(gap >= 10))
```

       patients     typical ten_or_more 
    552.0000000  12.3000000   0.5833333 

``` r
one <- ghana[ghana$person == 6, c("sbp_6", "sbp_12")]
one
```

      sbp_6 sbp_12
    6 132.7  122.7

{{% /lectures/code %}}

## Noise in the result only blurs

Sometimes they do. It depends on where the noisy number sits.

For this we need more people than our clinic has: 9,218 real US adults,
aged 40 to 79, examined from 2005 to 2010 in a national health survey and then
followed up. Draw a line of their systolic pressure against age, as in
[One Model Underneath](/lectures/statistics/linear-model/).

Now spoil the pressures. **This noise is our own invention**: to every recorded
pressure we add a random number, up or down, with a standard deviation of
10 mm Hg. We do it 200 times over and average.

As recorded, pressure rises by 5.2 mm Hg for every ten
years of age. With our noise it rises by 5.2. The line
has not moved. It is only less sure of itself. Its margin of error grows, and to
win that back you would need about 30% more people.

Noise in the result blurs, and more people cure a blur. Now move the noise to
the other side.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
n <- nrow(cohort)
c(people = n, deaths = sum(cohort$dead))
```

    people deaths 
      9218   1221 

``` r
line <- lm(sbp ~ I(age / 10), data = cohort)
coef(summary(line))
```

                 Estimate Std. Error  t value      Pr(>|t|)
    (Intercept) 97.057134  1.0104847 96.05008  0.000000e+00
    I(age/10)    5.245006  0.1721258 30.47193 2.146277e-194

``` r
set.seed(1) # the noise is ours
noisy <- replicate(200, {
  cohort$loose <- cohort$sbp + rnorm(n, 0, 10)
  coef(summary(lm(loose ~ I(age / 10), data = cohort)))[2, 1:2]
})
rowMeans(noisy)
```

      Estimate Std. Error 
     5.2365416  0.1960355 

{{% /lectures/code %}}

## Noise in the cause flattens the line

The doctor's real question: do people with higher pressure die sooner? Within
nine years of the examination 1,221 of the
9,218 had died. (A few who were alive were followed for less than nine
years, and count as alive.)

A [logistic regression](/lectures/biostatistics/glm/) turns this into one
number: how much higher the odds of death are for each 10 mm Hg more. (Odds are
the chance of dying divided by the chance of not dying.)

It is 16% higher odds for each 10 mm Hg. Here the recorded pressure
plays the truth, though it wobbles too.

Now loosen the cuff. With our noise of 10 mm Hg, two readings of one person
typically differ by about 10, no wilder than in Ghana. The answer drops to
13%.

"More people cured the last one," says the doctor. So we hand the loose cuff to
studies of 200, 2,000 and 9,218 people, drawn from
these adults.

<figure id="fig-people">
<img src="figures/fig-people-1.svg" alt="Three panels for studies of 200, 2,000 and 9,218 people. In each, the middle answer for higher odds of death per 10 mm Hg falls from about 16% with no added noise to about 8% with noise of 20 mm Hg. The vertical ranges are very wide with 200 people and narrow with 9,218, where they end up far below the dashed line at 16%." loading="lazy">
<figcaption>Figure 1: More people narrow the range around the wrong answer. 200 studies per point, US adults, noise added by us.</figcaption>
</figure>

Each dot in <a href="#fig-people" class="quarto-xref">Figure 1</a> is the middle answer of 200 studies, and the bar holds
nine in ten of them. The dashed line is the answer without added noise. Large
studies agree closely, and agree on too little. The first attempt fails.

A noisy cause drags its slope towards nothing. This is **regression
dilution**.[^2] MacMahon and colleagues pooled nine
studies with 420,000 people and corrected for it: the links of diastolic
pressure with stroke and heart disease came out about 60% stronger than in
earlier, uncorrected analyses.[^3]

Why? Yes or no makes a poor picture, so take a line that can be seen:
the lower (diastolic) pressure against the upper one. Then shake the upper
number with a very loose cuff.

<figure id="fig-stretch">
<img src="figures/fig-stretch-1.svg" alt="Two scatter plots of diastolic against systolic pressure. The upper shows the readings as recorded, a rising cloud with a rising line. In the lower, noise has been added to the systolic pressure: the cloud is clearly wider from left to right and its line is much flatter." loading="lazy">
<figcaption>Figure 2: Noise stretches the dots sideways, and the line lies flatter. 600 US adults; the noise, 20 mm Hg, is ours.</figcaption>
</figure>

Many dots at the far right of the lower panel of <a href="#fig-stretch" class="quarto-xref">Figure 2</a> are people who
caught a high wobble. Their lower number is nothing special. The same happens at
the left. How much flatter the line lies depends on
how big the noise is beside the real differences between people.

{{% lectures/walkthrough id="1" %}}
How much of the slope survives a noise of 10 mm Hg?
<!--slot-->

1.  The standard deviation of people's pressures is
    19.2 mm Hg. Its square, the variance, is what adds up.

    19.2² = 370

2.  Our noise has a variance of 10². A noisy reading varies by both together.

    370 + 100 = 470

3.  Take the part that belongs to the person.

    370 / 470 = 0.79

4.  The slope shrinks to this share. For an odds ratio, the share goes in the
    power.

    1.163 to the power 0.79 =
    1.126

{{% lectures/result %}}

The rule says 13% higher odds per 10 mm Hg. The 200 noisy
runs gave 13%.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\lambda = \frac{\sigma_X^2}{\sigma_X^2 + \sigma_U^2}$$

\(\sigma_X^2\) is the variance between people and \(\sigma_U^2\) that of the
noise.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
real <- var(cohort$sbp) # between people, as recorded
ours <- 10^2            # of the noise we add
lambda <- real / (real + ours)
c(real = real, noise = ours, ratio = lambda)
```

           real       noise       ratio 
    370.0591680 100.0000000   0.7872608 

``` r
exp(alone)^lambda
```

    [1] 1.126422

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That share, between 0 and 1, is the **reliability ratio**, the same idea as the
[reliability of a questionnaire](/lectures/psychological-statistics/reliability/). It
belongs to a cuff *and* a group. Among people much alike, the same cuff does
more harm.

{{% lectures/takeaway %}}

Noise in the result blurs. Noise in the cause shrinks the effect, and more
people do not bring it back.

{{% /lectures/takeaway %}}

The rule has limits.

{{% lectures/deeper %}}
Why the slope shrinks, and when it does not
<!--slot-->

**The classical model.** The recorded value is <span class="lc-nowrap">\(W = X + U\):</span> the truth plus
noise <span class="lc-nowrap">\(U\),</span> with average 0, unrelated to \(X\) and to the outcome <span class="lc-nowrap">\(Y\).</span> The
least squares slope of \(Y\) on \(W\) is

$$\frac{\text{Cov}(Y, W)}{\text{Var}(W)}
= \frac{\text{Cov}(Y, X)}{\sigma_X^2 + \sigma_U^2}$$

The noise adds nothing to the covariance and something to the variance. The true
slope is <span class="lc-nowrap">\(\beta = \text{Cov}(Y,X) / \sigma_X^2\),</span> so the new one is
<span class="lc-nowrap">\(\lambda\beta\).</span> This is exact for a straight line in large samples. For a
logistic curve it is an approximation.

A straight line through the deaths (0 or 1) keeps
0.786 of its slope, where the rule says
0.787. The logistic slope keeps a little more,
0.82: pressures are skewed, and the death rate does not
climb along a perfect curve. (The lowest pressures carry no lower risk than
those just above them.) A correlation is multiplied by <span class="lc-nowrap">\(\sqrt{\lambda}\),</span> and
by \(\sqrt{\lambda_x \lambda_y}\) if both sides are noisy, which is the classic
correction in [Ask Again Tomorrow](/lectures/psychological-statistics/reliability/).

**Noise in a measured result**, <span class="lc-nowrap">\(Y^* = Y + V\),</span> leaves
\(\text{Cov}(Y^*, X) = \text{Cov}(Y, X)\): no bias, more scatter. This does not
hold for a yes or no result recorded wrongly, which can bias a comparison.

**Berkson error** runs the other way: <span class="lc-nowrap">\(X = W + U\),</span> where \(U\) is unrelated to
the recorded <span class="lc-nowrap">\(W\).</span> Think of everyone on a ward being given the ward's average
exposure. Then \(E(Y \mid W) = a + b\,E(X \mid W) = a + bW\). A straight line is
not biased, only noisier.

In an invented example with a true slope of 0.5, the line on the written-down
values finds 0.50.

**A yes or no cause** has no noise to add, only mistakes. Let the record catch a
share \(Se\) of the true yeses (**sensitivity**) and clear a share \(Sp\) of the
true noes (**specificity**). Let PPV be the share of recorded yeses that are
true, and NPV the share of recorded noes that are true. If among the true yeses,
and among the true noes, the mistakes are unrelated to the outcome, each recorded group is a mixture of the two true
groups, and a difference in risk becomes

$$\Delta_{\text{recorded}} = (\text{PPV} + \text{NPV} - 1)\,\Delta$$

We **pretend** that the diabetes record catches 8 in 10 and wrongly flags 5 in
100.

The true difference in the risk of death, 12.9
in 100, shrinks to 9.3. The rule says
9.3.

Beware of cutting a noisy measurement into two groups, here at 140 mm Hg. Who
lands on the wrong side depends on how near to 140 they are, and so on their
risk. With our noise the rule says 5.6 in 100 for
the difference in risk, and 6.7 is what is found.

**Differential error** depends on the outcome, and then no direction is
promised. Suppose, by invention, that those who were to die had also been read
5 mm Hg higher, or lower.

The truth is 16%. With noise and a tilt it reads
24% one way and 2% the other.

{{% lectures/code %}}

``` r
set.seed(11)
straight <- replicate(200, {
  x <- cohort$sbp + rnorm(n, 0, 10)
  cov(x, dead) / var(x)
})
kept <- c(rule = lambda,
  straight = mean(straight) / (cov(cohort$sbp, dead) / real),
  logistic = avg[["alone"]] / alone)
kept
```

         rule  straight  logistic 
    0.7872608 0.7864508 0.8171286 

``` r
set.seed(12)
given <- round(cohort$sbp, -1)     # what is written down
taken <- given + rnorm(n, 0, 10)   # what each really had
result <- 2 + 0.5 * taken + rnorm(n, 0, 5)
found <- coef(lm(result ~ given))[["given"]]
found
```

    [1] 0.5023415

``` r
known <- !is.na(cohort$diabetes)
x <- cohort$diabetes[known]; y <- dead[known]
risk_gap <- function(x, y) mean(y[x == 1]) - mean(y[x == 0])
se <- 0.8; sp <- 0.95; p <- mean(x)
ppv <- se * p / (se * p + (1 - sp) * (1 - p))
npv <- sp * (1 - p) / (sp * (1 - p) + (1 - se) * p)
set.seed(13)
seen <- replicate(500, risk_gap(
  rbinom(length(x), 1, ifelse(x == 1, se, 1 - sp)), y))
gaps <- c(true = risk_gap(x, y),
          rule = (ppv + npv - 1) * risk_gap(x, y),
          simulated = mean(seen))
gaps
```

          true       rule  simulated 
    0.12931171 0.09300165 0.09334298 

``` r
high <- cohort$sbp >= 140
set.seed(19)
cuts <- rowMeans(replicate(200, {
  seen_high <- cohort$sbp + rnorm(n, 0, 10) >= 140
  ppv <- mean(high[seen_high]); npv <- mean(!high[!seen_high])
  c(rule = (ppv + npv - 1) * risk_gap(high, dead),
    found = risk_gap(seen_high, dead))
}))
cuts
```

          rule      found 
    0.05551768 0.06746154 

``` r
set.seed(14)
tilt <- sapply(c(higher = 5, lower = -5), function(d) mean(
  replicate(50, slope(cohort$sbp + rnorm(n, 0, 10) + d * dead))))
exp(c(truth = alone, tilt))
```

       truth   higher    lower 
    1.163247 1.239310 1.023124 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Back to the dots at the far right. They have a second trick.

{{% lectures/code %}}

``` r
male <- as.numeric(cohort$sex == "male")
dead <- as.numeric(cohort$dead)
# slope of death (log odds) per 10 mm Hg; ... are other columns
slope <- function(x, ..., y = dead) {
  glm.fit(cbind(1, x / 10, ...), y,
          family = binomial())$coefficients[[2]]
}
alone <- slope(cohort$sbp)
exp(alone) # odds ratio per 10 mm Hg
```

    [1] 1.163247

``` r
set.seed(4) # the noise is ours
loose <- replicate(200, {
  x <- cohort$sbp + rnorm(n, 0, 10)
  c(alone = slope(x), equal = slope(x, cohort$age, male))
})
avg <- rowMeans(loose)
exp(avg)
```

       alone    equal 
    1.131520 1.030924 

``` r
sizes <- c(200, 2000, 9218)
noises <- c(0, 5, 10, 15, 20)
many <- expand.grid(noise = noises, size = sizes)
study <- function(size, noise) {
  who <- sample(n, size, replace = TRUE)
  x <- cohort$sbp[who] + rnorm(size, 0, noise)
  slope(x, y = dead[who])
}
set.seed(3)
q <- mapply(function(size, noise) {
  quantile(replicate(200, study(size, noise)), c(0.05, 0.5, 0.95))
}, many$size, many$noise)
```

``` r
library(ggplot2)
many$low <- 100 * (exp(q[1, ]) - 1)
many$mid <- 100 * (exp(q[2, ]) - 1)
many$high <- 100 * (exp(q[3, ]) - 1)
panel <- paste("Studies of", num(sizes), "people")
many$panel <- factor(rep(panel, each = 5), levels = panel)
ggplot(many, aes(noise, mid)) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_hline(yintercept = 100 * (exp(alone) - 1),
             linetype = "dashed") +
  geom_linerange(aes(ymin = low, ymax = high), linewidth = 1.3,
                 colour = "#0f7981", alpha = 0.55) +
  geom_point(size = 2.8) +
  facet_wrap(~panel, ncol = 1) +
  labs(x = "Noise added to the pressure (mm Hg)",
       y = "Higher odds of death per 10 mm Hg (%)")
```

``` r
set.seed(5) # the noise is ours
few <- cohort[sample(n, 600), ]
ways <- c("As recorded", "With our noise on the upper number")
both <- data.frame(
  upper = c(few$sbp, few$sbp + rnorm(600, 0, 20)),
  lower = rep(few$dbp, 2),
  way = factor(rep(ways, each = 600), levels = ways))
ggplot(both, aes(upper, lower)) +
  geom_point(alpha = 0.3, size = 1.2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#8a4b00", linewidth = 1.2) +
  facet_wrap(~way, ncol = 1) +
  labs(x = "Systolic pressure (mm Hg)",
       y = "Diastolic pressure (mm Hg)")
```

{{% lectures/then %}}
How much of the slope survives a noise of 10 mm Hg?
{{% /lectures/then %}}
{{% lectures/then %}}
Why the slope shrinks, and when it does not
{{% /lectures/then %}}
{{% /lectures/code %}}

## The highest readings come back down

In the Ghana trial, pick the patients who read 150 mm Hg or more at month 6, and
those under 120. Then look at them six months later, and six months earlier.

<figure id="fig-back">
<img src="figures/fig-back-1.svg" alt="Average systolic pressure at months 0, 6 and 12 in three groups. Those high at month 6 average 162, 162 and 147. Everyone averages 156, 139 and 137. Those low at month 6 average 153, 111 and 125. The three lines are far apart only at month 6." loading="lazy">
<figcaption>Figure 3: Picked by their reading at month 6, the groups stand closer before and after. A real trial in Ghana.</figcaption>
</figure>

From month 6 to 12 the high group in <a href="#fig-back" class="quarto-xref">Figure 3</a> falls by
14 mm Hg, everyone by
2, and the low group rises.
They stood close at month 0 too, which no later treatment can explain. (The trial
took only people with high pressure, which squeezes month 0 by itself.)

A group chosen for high readings holds many who were merely unlucky that day,
and the luck does not repeat. This is **regression to the mean**.[^4] It
makes a programme for people with high readings look good before it has done
anything, as [Would You Believe This Study?](/lectures/biostatistics/appraisal/) shows.

{{% lectures/code %}}

``` r
all3 <- ghana[complete.cases(ghana[c("sbp_0", "sbp_6",
                                     "sbp_12")]), ]
months <- c("sbp_0", "sbp_6", "sbp_12")
picked <- list(High = all3[all3$sbp_6 >= 150, ],
               Everyone = all3,
               Low = all3[all3$sbp_6 < 120, ])
means <- sapply(picked, function(g) colMeans(g[months]))
sapply(picked, nrow)
```

        High Everyone      Low 
         157      552       80 

``` r
round(means, 1)
```

            High Everyone   Low
    sbp_0  161.6    156.0 152.6
    sbp_6  161.8    139.1 111.0
    sbp_12 147.4    137.1 125.2

``` r
groups <- c("High at month 6", "Everyone", "Low at month 6")
paths <- data.frame(
  month = rep(c(0, 6, 12), 3),
  pressure = c(means),
  group = factor(rep(groups, each = 3), levels = groups))
ends <- paths[paths$month == 12, ]
ggplot(paths, aes(month, pressure, linetype = group,
                  colour = group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_text(data = ends, aes(label = round(pressure)),
            hjust = -0.35, show.legend = FALSE) +
  scale_colour_manual(values = c("#8a4b00", "#484d54", "#0f7981")) +
  scale_x_continuous(breaks = c(0, 6, 12), limits = c(0, 13.2)) +
  guides(linetype = guide_legend(nrow = 2),
         colour = guide_legend(nrow = 2)) +
  labs(x = "Month of the trial",
       y = "Systolic pressure (mm Hg)",
       colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## A wobbly yardstick holds only part equal

Older people have higher pressure and die more often. To compare pressures
fairly, the model must hold age and sex equal, as in
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/).

At equal age and sex, each 10 mm Hg goes with 3.8% higher odds of
death (95% confidence interval 0.5% to
7.2%). Most of the 16% was age. Loosen the
cuff as before and 3.8% becomes 3.1%.

Now leave the cuff alone and spoil the age. The survey knows how old people are.
**Pretend** that it did not, and had to guess, typically missing by 10 years.

<figure id="fig-age">
<img src="figures/fig-age-1.svg" alt="A rising curve. The higher odds of death per 10 mm Hg are 3.8% when age is exact, 9.5% when age is off by typically 10 years, and about 12% when off by 15, approaching a dashed line at 16% marked age ignored. A second dashed line at 3.8% is marked age exact." loading="lazy">
<figcaption>Figure 4: The worse we know age, the more of age’s effect is handed back to pressure. US adults; the noise in age is our pretence.</figcaption>
</figure>

In <a href="#fig-age" class="quarto-xref">Figure 4</a> the number for pressure climbs from 3.8% to
9.5%, though not one pressure changed. Two people with the same
guessed age can be years apart, and the older one tends to have both the higher
pressure and the higher risk. The model credits pressure.

{{% lectures/keynumber %}}
46%
<!--slot-->

of the confounding by age comes back when age is typically wrong by 10 years. A
rough yardstick holds only part equal.

{{% /lectures/keynumber %}}

So noise does not always shrink an effect. Here it swells one. It can even
create one from nothing.

In a world we invented, where only age and sex kill, a model with the true age
rightly finds nothing for pressure. With the guessed age it finds
6% higher odds per 10 mm Hg.

Age is usually recorded well. Smoking, income, diet and exercise often are not,
and they are just what studies "adjust for".

{{% lectures/takeaway %}}

A noisy confounder is only partly held equal. Noise can hide an effect, and it
can make one.

{{% /lectures/takeaway %}}

There is a formula for how much gets through.

{{% lectures/deeper %}}
A second column: what the noise leaves behind
<!--slot-->

Let \(W = X + U\) be the noisy pressure and \(Z\) a column measured exactly, such
as age. Holding \(Z\) equal means comparing people with the same <span class="lc-nowrap">\(Z\).</span> Among
them the pressures differ less than in the whole group, but the noise is as big
as ever. So the share that survives is smaller than <span class="lc-nowrap">\(\lambda\).</span>

Let \(R^2\) be the share of the variance of \(W\) that \(Z\) explains. Among
equal <span class="lc-nowrap">\(Z\),</span> \(W\) has variance <span class="lc-nowrap">\(\text{Var}(W)(1 - R^2)\),</span> and the noise in it
is still <span class="lc-nowrap">\((1 - \lambda)\text{Var}(W)\).</span> One minus the share of noise is

$$\lambda^* = 1 - \frac{1 - \lambda}{1 - R^2}
= \frac{\lambda - R^2}{1 - R^2}$$

Write the truth as <span class="lc-nowrap">\(E(Y) = \alpha + \beta X + \gamma Z\),</span> and let \(\delta\) be
the slope of \(X\) on <span class="lc-nowrap">\(Z\).</span> The noisy model then finds \(\beta\lambda^*\) for
pressure and \(\gamma + \beta(1 - \lambda^*)\delta\) for age. Age picks up what
pressure drops.

With straight lines through the deaths, 200 runs of noise land on the two values
that these formulas give. For noise of 10 mm Hg, \(\lambda\) is 0.79 and
\(\lambda^*\) is 0.77. The logistic slope lost a little less than
that, keeping 0.82 of itself: again an
approximation. One run of noise can differ far more. The adjusted slope moved
with a standard deviation of 0.0068 between runs,
beside an average loss of 0.0066, which is why we
average 200.

**A noisy confounder.** [Arrows Between Things
Unseen](/lectures/psychological-statistics/sem/) shows the same leak with scores from a
questionnaire. Here the pressure \(X\) is exact and age is recorded as
<span class="lc-nowrap">\(V = Z + e\).</span> Let \(\lambda_Z^*\) be the share of real differences in \(V\)
among people with equal pressure and sex, and \(\delta_{ZX}\) the slope of age on
pressure. By the same steps the model finds, for pressure,

$$\beta + (1 - \lambda_Z^*)\,\gamma\,\delta_{ZX}$$

With age exact, \(\lambda_Z^* = 1\) and the answer is <span class="lc-nowrap">\(\beta\).</span> With age pure
noise it is <span class="lc-nowrap">\(\beta + \gamma\delta_{ZX}\),</span> the value with age ignored. In
between, a share \(1 - \lambda_Z^*\) of the confounding stays.

Here the rule says 0.48 of the confounding stays. The logistic
model kept 0.46.

**Curves** suffer too. If \(X\) has a bell shape, a squared term is multiplied
by <span class="lc-nowrap">\(\lambda^2\),</span> so curves look straighter. In an invented example with
<span class="lc-nowrap">\(\lambda = 0.8\),</span> a true curve of strength 1 is found with
0.64.

**Interactions** can be faked. Each group's slope shrinks by its own
<span class="lc-nowrap">\(\lambda\).</span> Pressures differ more among the old than the young, so the same
cuff does unequal damage.

With noise of 10 mm Hg, a slope keeps 0.70 of itself in the
forties and 0.81 in the seventies. Such a difference can pass
for an interaction with age, or hide one.

{{% lectures/code %}}

``` r
r2 <- function(x) summary(lm(x ~ cohort$age + male))$r.squared
fit <- function(x) coef(lm(dead ~ x + cohort$age + male))
true <- fit(cohort$sbp)
delta <- coef(lm(cohort$sbp ~ cohort$age + male))[[2]]
set.seed(15)
runs <- replicate(200, {
  w <- cohort$sbp + rnorm(n, 0, 10)
  c(fit(w)[2:3], r2 = r2(w), lambda = real / var(w))
})
m <- rowMeans(runs)
star <- (m[["lambda"]] - m[["r2"]]) / (1 - m[["r2"]])
rbind(rule = c(star * true[[2]],
               true[[3]] + true[[2]] * (1 - star) * delta),
      simulated = m[1:2])
```

                         x  cohort$age
    rule      0.0002021135 0.009129296
    simulated 0.0001994238 0.009130751

``` r
c(lambda = m[["lambda"]], lambda_star = star,
  logistic = avg[["equal"]] / equal)
```

         lambda lambda_star    logistic 
      0.7873976   0.7707787   0.8209538 

``` r
set.seed(16)
v <- cohort$age + rnorm(n, 0, 10)
leftover <- 100 / var(resid(lm(v ~ cohort$sbp + male)))
c(rule = leftover, logistic = returned)
```

         rule  logistic 
    0.4770173 0.4645386 

``` r
set.seed(18)
x <- rnorm(1e5)                 # variance 1
w <- x + rnorm(1e5, 0, 0.5)     # lambda = 1 / 1.25
y <- x^2 + rnorm(1e5)
square <- coef(lm(y ~ w + I(w^2)))[[3]]
c(rule = 0.8^2, found = square)
```

         rule     found 
    0.6400000 0.6380897 

``` r
band <- cut(cohort$age, c(39, 49, 59, 69, 79))
by_band <- tapply(cohort$sbp, band, function(x) var(x) /
                    (var(x) + 100))
round(by_band, 2)
```

    (39,49] (49,59] (59,69] (69,79] 
       0.70    0.77    0.80    0.81 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Can a wobbly ruler be repaired after the fact?

{{% lectures/code %}}

``` r
equal <- slope(cohort$sbp, cohort$age, male)
no_age <- slope(cohort$sbp, male) # sex held equal, age ignored
se <- summary(glm(dead ~ I(sbp / 10) + age + sex,
                  binomial, cohort))$coefficients[2, 2]
exp(c(equal, equal - 1.96 * se, equal + 1.96 * se))
```

    [1] 1.037795 1.004809 1.071864

``` r
spread <- c(0, 2.5, 5, 7.5, 10, 12.5, 15)
set.seed(6) # the noise in age is ours
by_age <- sapply(spread, function(s) mean(replicate(50,
  slope(cohort$sbp, cohort$age + rnorm(n, 0, s), male))))
round(100 * (exp(by_age) - 1), 1)
```

    [1]  3.8  4.4  5.9  7.8  9.5 10.9 12.0

``` r
returned <- (by_age[5] - equal) / (no_age - equal)
```

``` r
rough <- data.frame(spread, odds = 100 * (exp(by_age) - 1))
marks <- data.frame(odds = 100 * (exp(c(no_age, equal)) - 1),
                    text = c("Age ignored", "Age known exactly"))
ggplot(rough, aes(spread, odds)) +
  geom_hline(data = marks, aes(yintercept = odds),
             linetype = "dashed") +
  geom_text(data = marks, aes(x = c(0, 15), label = text),
            hjust = c(0, 1), vjust = c(-0.6, 1.6)) +
  geom_line(linewidth = 1, colour = "#0f7981") +
  geom_point(size = 3) +
  scale_y_continuous(limits = c(0, 19)) +
  labs(x = "Typical error in age (years)",
       y = "Higher odds per 10 mm Hg (%)")
```

``` r
# an invented world: death depends on age and sex alone
risk <- fitted(glm(dead ~ age + sex, binomial, cohort))
set.seed(7)
world <- replicate(100, {
  died <- rbinom(n, 1, risk)
  guess <- cohort$age + rnorm(n, 0, 10)
  c(exact = slope(cohort$sbp, cohort$age, male, y = died),
    rough = slope(cohort$sbp, guess, male, y = died))
})
exp(rowMeans(world))
```

        exact     rough 
    0.9983259 1.0567327 

{{% lectures/then %}}
A second column: what the noise leaves behind
{{% /lectures/then %}}
{{% /lectures/code %}}

## Measure a few people twice

Picture a clinic that owns only the loose cuff: one noisy reading for each of the
9,218 adults, and no truth to compare with. It can draw 500 of them by lot
and read them a second time.

{{% lectures/walkthrough id="2" %}}
Can second readings repair the slope?
<!--slot-->

1.  In a pair of readings the person cancels out, leaving noise twice over.
    Half the average squared difference gives the noise variance. Its square
    root, in mm Hg, is

    10.4

2.  All the single readings together have a variance of 466.
    The share that belongs to the person is

    1 - 108 / 466 = 0.77

3.  Unrepaired, the odds are 13% higher per 10 mm Hg. Undo the
    shrinking by dividing the power by that share.

    1.133 to the power 1 / 0.77 =
    1.176

{{% lectures/result %}}

The repaired figure is 18% higher odds per 10 mm Hg. The truth that
we hid is 16%.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat\beta_{\text{repaired}} = \frac{\hat\beta_{\text{noisy}}}{\hat\lambda}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
set.seed(2026) # both readings carry our noise
recorded <- cohort$sbp + rnorm(n, 0, 10)
again <- sample(n, 500)
second <- cohort$sbp[again] + rnorm(500, 0, 10)
noise <- mean((recorded[again] - second)^2) / 2
share <- 1 - noise / var(recorded)
naive <- slope(recorded)
fixed <- naive / share
c(noise_sd = sqrt(noise), ratio = share)
```

      noise_sd      ratio 
    10.3780986  0.7689025 

``` r
exp(c(naive = naive, repaired = fixed))
```

       naive repaired 
    1.132624 1.175822 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is **regression calibration**: put in place of each reading the best guess
of the true value behind it, then fit as usual. For one noisy column that comes
to the division above.[^5] The size of the noise is itself a guess, so we
redraw the people many times and redo every step
([the bootstrap](/lectures/statistics/bootstrap/)).

{{% lectures/table %}}
<div class="table-scroll">

| Analysis                      | Higher odds | 95% interval |
|:------------------------------|------------:|-------------:|
| Recorded pressure (our truth) |         16% |   13% to 20% |
| Loose cuff, as it is          |         13% |   10% to 16% |
| Loose cuff, repaired          |         18% |   13% to 22% |

</div>
<!--slot-->
Per 10 mm Hg, age and sex not held equal. The repair moves the answer back and widens it.
{{% /lectures/table %}}

The repaired interval is wider than the unrepaired one. That is honest. The
repair removes the lean, not the lost information.

And the reliability ratio cannot be borrowed from just anywhere. It belongs to
one cuff and one group of people.

{{% lectures/deeper %}}
The repair by hand: more columns, and how many repeats
<!--slot-->

The model behind it: the noise is classical, the two readings have independent
noise, and the noise is as large at high pressures as at low. Then
<span class="lc-nowrap">\(E(W_1 - W_2)^2 = 2\sigma_U^2\),</span> and the best straight-line guess of \(X\) is

$$\hat X = \bar W + \hat\lambda\,(W - \bar W)$$

Fitting on \(\hat X\) gives the same slope as dividing. With age and sex in the
model, guess \(X\) from <span class="lc-nowrap">\(W\),</span> age and sex, which divides by <span class="lc-nowrap">\(\lambda^*\):</span>

This one clinic finds 4.1% after repair (95% interval
0.1% to 8.5%),
beside a truth of 3.8%. The adjusted effect is small and its
interval wide, noise or no noise.

**How many people to read twice?** With \(m\) pairs and bell-shaped noise, the
estimate of \(\sigma_U^2\) is off by a relative standard deviation of about
<span class="lc-nowrap">\(\sqrt{2/m}\).</span>

That is a typical error of 21% with 50 pairs,
6% with 500 and 2% with
5,000.

**How many readings each?** Averaging \(k\) readings divides the noise variance
by <span class="lc-nowrap">\(k\).</span>

With our noise, the reliability ratio is 0.79 for one reading,
0.88 for two, 0.94 for four and
0.97 for eight.

This helps only against wobble that changes from reading to reading. A bad day is
shared by all the readings of a visit, and only another day averages it out. The
second reading should therefore be taken as far apart as the question's "usual
pressure" demands.

**Borrowing the ratio.** In Ghana, readings of one patient six months apart
correlate at only
0.32 to
0.40. That
is no reliability for our cuff. Those months hold real change, and those patients
were all picked for high pressure, which narrows the differences between them.

We counted death within nine years as yes or no. A model that also uses when
each person died is in [Most Are Still Alive](/lectures/statistics/survival/);
noise in a cause troubles it too.

{{% lectures/code %}}

``` r
within <- var(resid(lm(recorded ~ cohort$age + male)))
star2 <- 1 - noise / within
rough2 <- slope(recorded, cohort$age, male)
set.seed(9)
boot2 <- replicate(400, {
  i <- sample(n, replace = TRUE)
  s2 <- mean((recorded[i] - pair[i])^2, na.rm = TRUE) / 2
  w <- var(resid(lm(recorded[i] ~ cohort$age[i] + male[i])))
  slope(recorded[i], cohort$age[i], male[i], y = dead[i]) /
    (1 - s2 / w)
})
exp(c(truth = equal, noisy = rough2, repaired = rough2 / star2,
      quantile(boot2, c(0.025, 0.975))))
```

       truth    noisy repaired     2.5%    97.5% 
    1.037795 1.030596 1.040966 1.000621 1.084816 

``` r
m <- c(50, 500, 5000)
set.seed(17)
sim <- sapply(m, function(k)
  sd(replicate(2000, mean(rnorm(k, 0, sqrt(200))^2) / 200)))
data.frame(pairs = m, rule = sqrt(2 / m), simulated = sim)
```

      pairs       rule  simulated
    1    50 0.20000000 0.20569021
    2   500 0.06324555 0.06399511
    3  5000 0.02000000 0.02023694

``` r
k <- c(1, 2, 4, 8)
ratio_k <- real / (real + 100 / k)
round(setNames(ratio_k, k), 2)
```

       1    2    4    8 
    0.79 0.88 0.94 0.97 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

A second method uses the same guess in a stranger way. If noise is the trouble,
add more of it.

<figure id="fig-simex">
<img src="figures/fig-simex-1.svg" alt="A falling curve of higher odds of death against the amount of noise, where 1 is the loose cuff and 0 is none. Measured points run from 13% at 1 down to 9% at 3. A dashed extension runs back to 17% at 0, close to the hidden truth, marked with a cross, at 16%." loading="lazy">
<figcaption>Figure 5: Add noise, watch the slope fall, and run the curve backwards to none. One loose cuff (our noise), US adults.</figcaption>
</figure>

This is **simulation extrapolation**, or SIMEX.[^6] We cannot take noise out
of a reading, but we can put more in. Each helping flattens the slope further,
and the points draw a curve. In <a href="#fig-simex" class="quarto-xref">Figure 5</a> we follow it back to where the noise
would be nothing. It lands at 17%, beside 18% from
calibration and a truth of 16%.

{{% lectures/deeper %}}
SIMEX step by step
<!--slot-->

Write \(s^2\) for the noise variance that the repeats gave.

1.  For each \(\zeta\) in 0.5, 1, 1.5 and 2, add fresh noise of variance
    \(\zeta s^2\) to the recorded readings, and fit. The total noise is now
    <span class="lc-nowrap">\((1 + \zeta) s^2\).</span>
2.  Do that 100 times for each \(\zeta\) and average, to calm the added chance.
3.  Fit a curve through the averages against <span class="lc-nowrap">\(\zeta\).</span>
4.  Read the curve at <span class="lc-nowrap">\(\zeta = -1\),</span> where the total noise is zero.

Step 4 is a guess about the shape of the curve. We used a parabola, a common
choice. For a straight-line model the true curve is
\(\beta\sigma_X^2 / (\sigma_X^2 + (1+\zeta)\sigma_U^2)\), so one over the slope
climbs in a straight line with <span class="lc-nowrap">\(\zeta\),</span> and a line can be run back safely.

Here the parabola gives 16.6%, the straight line through one over
the slope 17.1%, and calibration 17.6%.

SIMEX needs no formula for the bias, which helps when the model is complicated.
It does need the size of the noise, and its interval, again by bootstrap, takes
many more runs.

{{% lectures/code %}}

``` r
upright <- lm(I(1 / trail) ~ extra)
one_over <- 1 / predict(upright, data.frame(extra = -1))[[1]]
exp(c(parabola = simex, one_over = one_over, calibration = fixed))
```

       parabola    one_over calibration 
       1.165695    1.170727    1.175822 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The doctor is delighted. "Correct everything."

{{% lectures/code %}}

``` r
pair <- rep(NA, n)
pair[again] <- second
set.seed(8)
boot <- replicate(400, {
  i <- sample(n, replace = TRUE)
  s2 <- mean((recorded[i] - pair[i])^2, na.rm = TRUE) / 2
  b <- slope(recorded[i], y = dead[i])
  c(truth = slope(cohort$sbp[i], y = dead[i]), naive = b,
    repaired = b / (1 - s2 / var(recorded[i])))
})
limits <- apply(boot, 1, quantile, c(0.025, 0.975))
round(100 * (exp(limits) - 1), 1)
```

          truth naive repaired
    2.5%   12.7  10.0     13.1
    97.5%  20.0  16.1     21.7

{{% lectures/then %}}
The repair by hand: more columns, and how many repeats
{{% /lectures/then %}}

``` r
extra <- c(0, 0.5, 1, 1.5, 2) # noise added, in cuff-loads
set.seed(10)
trail <- sapply(extra, function(z) mean(replicate(100,
  slope(recorded + rnorm(n, 0, sqrt(z * noise))))))
curve <- lm(trail ~ extra + I(extra^2))
simex <- predict(curve, data.frame(extra = -1))[[1]]
exp(c(simex = simex, repaired = fixed, truth = alone))
```

       simex repaired    truth 
    1.165695 1.175822 1.163247 

``` r
line_at <- function(z) 100 * (exp(predict(curve,
  data.frame(extra = z))) - 1)
dots <- data.frame(noise = 1 + extra,
                   odds = 100 * (exp(trail) - 1))
ends <- data.frame(noise = c(0, 0),
                   odds = 100 * (exp(c(simex, alone)) - 1))
ggplot(dots, aes(noise, odds)) +
  annotate("line", x = seq(1, 3, 0.05),
           y = line_at(seq(0, 2, 0.05)), linewidth = 1,
           colour = "#0f7981") +
  annotate("line", x = seq(0, 1, 0.05),
           y = line_at(seq(-1, 0, 0.05)), linewidth = 1,
           colour = "#8a4b00", linetype = "dashed") +
  geom_point(size = 3) +
  geom_point(data = ends[1, ], size = 3.5, shape = 21,
             fill = "white", stroke = 1.3, colour = "#8a4b00") +
  geom_point(data = ends[2, ], size = 4, shape = 4, stroke = 1.3,
             colour = "#161c26") +
  annotate("text", x = 0, y = 19, hjust = 0,
           label = "SIMEX (circle)") +
  annotate("text", x = 0, y = 13.3, hjust = 0,
           label = "Truth (cross)") +
  scale_x_continuous(breaks = 0:3, limits = c(0, 3),
                     labels = c("none", "our\ncuff", "twice",
                                "three\ntimes")) +
  scale_y_continuous(limits = c(0, 20)) +
  labs(x = "Amount of noise (its variance)",
       y = "Higher odds per 10 mm Hg (%)")
```

{{% lectures/then %}}
SIMEX step by step
{{% /lectures/then %}}
{{% /lectures/code %}}

## When to leave the wobble in

Not so fast. Suppose the clinic only wants to **predict** who, among people read
with this cuff, is at higher risk. Then the loose cuff is part of the question.
Across new readings from the same cuff, the odds climb by
13% per 10 mm Hg, the unrepaired figure. The repaired
line is steeper than the one those readings follow. So use the model on the kind
of reading it was built from.

Repair when the question is about the pressure itself. Even then the answer
describes who died. It does not show that lowering a pressure saves anyone, and
some of these people were already being treated. And our "truth" was one day's
average. The link with a person's usual pressure is probably steeper still, by
an amount this file cannot tell.

## What we tell the doctor

> A ruler that wobbles does different harm in different places. In the result, it
> costs precision. In the cause, it shrinks the effect. In something we hold
> equal, it lets the confounding back in, and can make an effect look bigger or
> appear from nothing. Read some people twice, learn the size of the wobble, and
> repair, with a wider interval. To predict from the same ruler, leave it be.

And the patient with two readings, ten points apart? Neither is the pressure.
Both are evidence about it. If nothing changed in between, their average is a
better guess than either, and one high reading is
[no diagnosis yet](/lectures/community-epidemiology/measurement/).

The statistician picks up the two numbers. "Two readings of one person. Do they
count as two?" That is the trouble with
[seven thousand answers from twenty-five people](/lectures/statistics/dependence/).

[^1]: Ogedegbe, G., Plange-Rhule, J., Gyamfi, J., and others (2018). Health
    insurance coverage with or without a nurse-led task shifting strategy for
    hypertension control: a pragmatic cluster randomized trial in Ghana. *PLOS
    Medicine*, 15(5), e1002561. <https://doi.org/10.1371/journal.pmed.1002561>

[^2]: Hutcheon, J. A., Chiolero, A., & Hanley, J. A. (2010). Random
    measurement error and regression dilution bias. *BMJ*, 340, c2289. When,
    why and how random error biases an association.
    <https://doi.org/10.1136/bmj.c2289>

[^3]: MacMahon, S., Peto, R., Cutler, J., and others (1990). Blood
    pressure, stroke, and coronary heart disease. Part 1. *The Lancet*,
    335(8692), 765-774. <https://doi.org/10.1016/0140-6736(90)90878-9>

[^4]: Barnett, A. G., van der Pols, J. C., & Dobson, A. J. (2005).
    Regression to the mean: what it is and how to deal with it. *International
    Journal of Epidemiology*, 34(1), 215-220.
    <https://doi.org/10.1093/ije/dyh299>

[^5]: Keogh, R. H., Shaw, P. A., Gustafson, P., and others (2020). STRATOS
    guidance document on measurement error and misclassification of variables in
    observational epidemiology: Part 1, basic theory and simple methods of
    adjustment. *Statistics in Medicine*, 39(16), 2197-2231. Open, and the place
    to read next. <https://doi.org/10.1002/sim.8532>

[^6]: Cook, J. R., & Stefanski, L. A. (1994). Simulation-extrapolation
    estimation in parametric measurement error models. *Journal of the American
    Statistical Association*, 89(428), 1314-1328.
    <https://doi.org/10.1080/01621459.1994.10476871>
