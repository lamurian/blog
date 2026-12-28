---
title: If They Had Not Quit
description: >-
  Smokers who stopped gained more weight than smokers who carried on, but they
  were different people to begin with. We write down the trial we wish we had,
  weight the smokers to imitate it, and ask what could still be hidden.
date: 2021-03-13T00:00:00.000Z
weight: 200
tags:
  - confounding
  - study-design
  - epidemiology
  - r
math: true
params:
  kind: lecture
---


"If I stop smoking, will I put on weight?" The doctor hears it often, has found
some numbers, and carries them upstairs. "Smokers who stopped gained two and a
half kilos more than smokers who did not. Because they stopped?"

"You mean, what if the same people had not stopped?" says the statistician.

"That nobody can know."

"Not for any one of them. For all of them together, perhaps."

The numbers come from US smokers aged 25 to 74, examined between 1971 and 1975
and again in 1982, in the follow-up of a national health survey. The example is
borrowed from Hernán and Robins, whose free book *Causal Inference: What If*
works through it.[^1]

Of their 1,629 smokers, 63 have no weight for 1982, and we
set them aside for now. Of the other 1,566, 403 had stopped
smoking by 1982. This chapter is only a short introduction to asking about
causes when no lot decided who did what. And to be clear from the start:
stopping smoking is worth far more than some kilos.

{{% lectures/code %}}

``` r
nhefs <- read.csv("../../data/nhefs.csv")
nrow(nhefs)
```

    [1] 1629

``` r
# quit: stopped smoking by 1982; gain: weight change in kg
table(quit = nhefs$quit, no_weight = is.na(nhefs$gain))
```

        no_weight
    quit FALSE TRUE
       0  1163   38
       1   403   25

``` r
smokers <- nhefs[!is.na(nhefs$gain), ]
n <- nrow(smokers)
q <- smokers$quit # 1 stopped, 0 did not
means <- tapply(smokers$gain, q, mean)
means
```

           0        1 
    1.984359 4.524913 

``` r
crude <- means[["1"]] - means[["0"]]
crude_ci <- t.test(gain ~ I(quit == 0), data = smokers)$conf.int
crude_ci
```

    [1] 1.583260 3.497847
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}

## One person, two futures

Picture one smoker at the first examination. Two roads lead from there, one
where they stop and one where they carry on. Each ends in 1982 on the scales.
What stopping does to this person's weight is the difference between the two.

{{% lectures/table id="tbl-futures" %}}
<div class="table-scroll">

| Smoker | Weight change if they stop | If they carry on |
|:-------|---------------------------:|-----------------:|
| A      |                   +15.9 kg |                ? |
| B      |                   -18.9 kg |                ? |
| C      |                          ? |         -10.1 kg |
| D      |                          ? |          +2.6 kg |

</div>
<!--slot-->
Table 1: Four of the smokers. Each question mark is a future that did not happen.
{{% /lectures/table %}}

Each person in <a href="#tbl-futures" class="quarto-xref">Table 1</a> shows us one road. The two are called **potential
outcomes**, and the one that did not happen is the **counterfactual**. No test
and no larger study fills in a question mark.[^2]

We can hope for an average: the mean change if all these smokers had stopped,
minus the mean change if none had. This is the **average causal effect**.

{{% lectures/code %}}

``` r
four <- smokers[c(which(smokers$quit == 1)[1:2],
                  which(smokers$quit == 0)[1:2]), ]
four[, c("quit", "age", "gain")]
```

       quit age   gain
    11    1  43  15.87
    15    1  71 -18.94
    1     0  42 -10.09
    2     0  36   2.60

``` r
kg <- function(x) sprintf("%+.1f kg", x)
knitr::kable(
  data.frame(
    c("A", "B", "C", "D"),
    ifelse(four$quit == 1, kg(four$gain), "?"),
    ifelse(four$quit == 0, kg(four$gain), "?")),
  col.names = c("Smoker", "Weight change if they stop",
                "If they carry on"),
  align = "lrr")
```

{{% /lectures/code %}}

## Those who stopped were other people

The doctor's first attempt is to subtract what we do see. Those who stopped
gained 4.5 kg on average, the others
2.0 kg. The difference is 2.5 kg (95%
confidence interval 1.6 to 3.5). The
interval allows for the play of chance and knows nothing about who chose to
stop.

Chance did not choose. At the first examination, when all still smoked, the
future quitters were older (46 years against
43), smoked fewer cigarettes a day
(19 against
21) and were a little heavier.

<figure id="fig-age">
<img src="figures/fig-age-1.svg" alt="Two panels over five age groups from 25 to 74 years. Top: the share who stopped rises from 21 in 100 in the youngest group to about 36 in the two oldest. Bottom: mean weight change falls with age in both groups, from a gain to a loss of about 4 kg in the oldest. Quitters lie above the others in the four younger groups and level with them in the oldest." loading="lazy">
<figcaption>Figure 1: US smokers, 1971 to 1982. Older smokers more often stopped, and older people gained less weight, or lost some, whether they stopped or not.</figcaption>
</figure>

So in <a href="#fig-age" class="quarto-xref">Figure 1</a> the quitters included many people who would have gained little
anyway. Something that goes with the habit we study, and also
with the outcome, is a **confounder**.
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/) shows one hiding a
harm. Here one hides part of a gain. The cure is to compare like with like.

{{% lectures/walkthrough id="1" %}}
What is the gap when ages are compared like with like?
<!--slot-->

1.  Under 50, those who stopped gained 6.29 kg and the others
    3.06.

    gap: 3.23 kg

2.  From 50 on: 2.18 against -0.49, a loss.

    gap: 2.68 kg

3.  Of 1,566 smokers, 1,041 are under 50. Mix the gaps in the
    shares of the two ages.

    3.23 × 0.665 +
    2.68 × 0.335 =
    3.04 kg

{{% lectures/result %}}

With like ages compared, the gap is 3.0 kg and not
2.5.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\sum_{s} (\bar{y}_{1s} - \bar{y}_{0s}) \, \frac{n_s}{n}$$

In slice <span class="lc-nowrap">\(s\),</span> \(\bar{y}_{1s}\) and \(\bar{y}_{0s}\) are the mean changes of
those who stopped and those who did not, and \(n_s\) of the \(n\) people are in
it.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
older <- factor(smokers$age >= 50, c(FALSE, TRUE),
                c("under 50", "50 and over"))
size <- table(older)
slice <- tapply(smokers$gain, list(older, quit = q), mean)
size
```

    older
       under 50 50 and over 
           1041         525 

``` r
slice
```

                 quit
                           0        1
      under 50     3.0599753 6.286043
      50 and over -0.4938352 2.183526

``` r
within <- slice[, "1"] - slice[, "0"]
sum(within * size / n)
```

    [1] 3.042115

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That mixing by shares is called
[standardisation](/lectures/community-epidemiology/standardisation/). But the file also has
sex, race as the survey recorded it, schooling, cigarettes a day, years of
smoking, exercise, daily activity and weight at the start. Slice by all nine and
there are more slices than people.

{{% lectures/code %}}

``` r
start <- c("age", "cigarettes", "years", "weight_71")
aggregate(smokers[start], list(quit = q), mean)
```

      quit      age cigarettes    years weight_71
    1    0 42.78848   21.19175 24.08770  70.30284
    2    1 46.17370   18.60298 26.03226  72.35489

``` r
tapply(smokers$sex == "male", q, mean)
```

            0         1 
    0.4660361 0.5459057 

``` r
library(ggplot2)
brown <- "#8a4b00" # those who stopped, in every figure
teal <- "#0f7981"  # those who did not
ages <- cut(smokers$age, c(24, 34, 44, 54, 64, 74),
  labels = c("25-34", "35-44", "45-54", "55-64", "65-74"))
panel <- c("Share who stopped (in 100)",
           "Mean weight change (kg)")
panel <- factor(panel, panel)
share <- data.frame(age = factor(levels(ages)), panel = panel[1],
  y = 100 * as.vector(tapply(q, ages, mean)))
who <- c("Did not stop", "Stopped")
gains <- as.data.frame(as.table(
  tapply(smokers$gain, list(age = ages, who = who[q + 1]), mean)),
  responseName = "y")
gains$panel <- panel[2]
ggplot(gains, aes(age, y)) +
  geom_col(data = share, fill = "#b4b7ba", width = 0.7) +
  geom_hline(data = gains, yintercept = 0, linewidth = 0.3) +
  geom_line(aes(group = who, colour = who)) +
  geom_point(aes(colour = who, shape = who), size = 3.2) +
  scale_colour_manual(values = c(teal, brown)) +
  scale_shape_manual(values = c(16, 17)) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  labs(x = "Age at first examination", y = NULL,
       colour = NULL, shape = NULL)
```

{{% lectures/then %}}
What is the gap when ages are compared like with like?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The trial we would have liked

With no limit on money or manners, we would take smokers, draw lots, tell half
to stop and half to carry on, and weigh everybody ten years later. The lots make
the groups alike in everything, measured or not
([Two Questions, One Trial](/lectures/statistics/design/)). Nobody would allow
it. Writing it down still shows where our data fall short. It is called the
**target trial**.[^3]

{{% lectures/table %}}
<div class="table-scroll">

|  | The trial | Our data |
|:-----------|:------------------------|:----------------------------------|
| Who | smokers aged 25 to 74 | those still found in 1982 |
| Groups | stop now, or carry on | had stopped by 1982, or not |
| Who decides | a lot | each smoker |
| Start | the day of the lot | first examination; quit date not used |
| Outcome | weight change ten years on | weight change by 1982 |

</div>
<!--slot-->
The trial we would run, and what we have instead.
{{% /lectures/table %}}

To read our data as if they came from that trial, three things must hold.

First, among people alike in what we measured, who stopped must be as good as
drawn by lot: whatever else made one of them stop has nothing to do with how
their weight would have gone. This is **exchangeability**, the large
assumption, and the data cannot show it.

Second, everybody must have had some chance of going either way, or we cannot
learn what the other way would do for people like them. This is **positivity**.

Third, "stopping" must mean one thing. This is **consistency**, and ours is
shaky: stopping in 1972 and stopping last week both count.

{{% lectures/deeper %}}
The same in symbols, and why weighting works
<!--slot-->

For each person there are two potential outcomes: <span class="lc-nowrap">\(Y^1\),</span> the weight change
if they stop, and <span class="lc-nowrap">\(Y^0\),</span> if they carry on. \(A\) is 1 for those who stopped
and 0 for the others, \(Y\) is the change we see, and \(L\) stands for the nine
measured things. The effect we want is <span class="lc-nowrap">\(E[Y^1] - E[Y^0]\).</span>

The three conditions are:

- consistency: \(Y = Y^a\) for those with <span class="lc-nowrap">\(A = a\);</span>
- exchangeability: \(Y^a\) is independent of \(A\) given <span class="lc-nowrap">\(L\);</span>
- positivity: <span class="lc-nowrap">\(0 < e(L) < 1\),</span> where <span class="lc-nowrap">\(e(L) = \Pr(A = 1 \mid L)\).</span>

**Claim.** Weighting those who stopped by \(1/e(L)\) recovers <span class="lc-nowrap">\(E[Y^1]\).</span> By
consistency, <span class="lc-nowrap">\(AY = AY^1\).</span> Average first among people with the same <span class="lc-nowrap">\(L\),</span> where
exchangeability lets the average of a product split into two averages:

$$E[A Y^1 \mid L] = E[A \mid L] \; E[Y^1 \mid L]$$

Divide by <span class="lc-nowrap">\(e(L)\),</span> which is fixed once \(L\) is known:

$$\frac{E[AY \mid L]}{e(L)}
  = \frac{E[A \mid L]}{e(L)} \, E[Y^1 \mid L]$$

Since <span class="lc-nowrap">\(E[A \mid L] = e(L)\),</span> the right side is <span class="lc-nowrap">\(E[Y^1 \mid L]\).</span> Positivity
keeps the division legal. Averaging over everybody's \(L\) gives <span class="lc-nowrap">\(E[Y^1]\).</span> The
others, weighted by <span class="lc-nowrap">\(1/(1 - e(L))\),</span> give \(E[Y^0]\) in the same way.

Real data never show both outcomes. A simulation can. Here 100,000 **simulated**
people have one confounder \(L\) that makes stopping likelier and gain smaller,
and the effect of stopping differs from person to person.

The true effect is 3.00. Simple subtraction gives
2.04, weighting 2.95.

Add a confounder that nobody records, and the same weighting gives
1.55. The proof needed exchangeability, and no amount of data
replaces it.

{{% lectures/code %}}

``` r
set.seed(3)
m <- 1e5 # simulated people
l <- rnorm(m)
e <- plogis(-1 + 0.8 * l)
a <- rbinom(m, 1, e)
y0 <- 2 - 2 * l + rnorm(m, sd = 3)
y1 <- y0 + 3 + l          # both futures, for everybody
y <- ifelse(a == 1, y1, y0) # the one that we get to see
e_hat <- fitted(glm(a ~ l, binomial))
w <- ifelse(a == 1, 1 / e_hat, 1 / (1 - e_hat))
diff_w <- function(w) {
  weighted.mean(y[a == 1], w[a == 1]) -
    weighted.mean(y[a == 0], w[a == 0])
}
sim <- c(truth = mean(y1 - y0),
  simple = mean(y[a == 1]) - mean(y[a == 0]),
  weighted = diff_w(w))
round(sim, 2)
```

       truth   simple weighted 
        3.00     2.04     2.95 

``` r
u <- rnorm(m) # a second confounder that nobody records
a <- rbinom(m, 1, plogis(-1 + 0.8 * l + 0.8 * u))
y <- ifelse(a == 1, y1, y0) - 2 * u
e_hat <- fitted(glm(a ~ l, binomial))
w <- ifelse(a == 1, 1 / e_hat, 1 / (1 - e_hat))
hidden <- diff_w(w)
hidden
```

    [1] 1.550715

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Grant the three for now. How do we compare like with like on nine things?

## One number for each smoker

Ask one question about all nine together: for a smoker like this, how likely was
stopping? A [logistic regression](/lectures/biostatistics/glm/) gives a chance
for every smoker, the **propensity score**. People with the same score who did
and did not stop are, on average, alike in all that went into it.[^4]

<figure id="fig-piles">
<img src="figures/fig-piles-1.svg" alt="Two histograms of the chance of stopping, one above and one below a common line. Both run from about 5 to about 78 in 100 with most people between 10 and 40. The upper pile, those who stopped, is smaller and leans a little further to the right. Above 60 in 100 there are few people in either." loading="lazy">
<figcaption>Figure 2: Each smoker’s estimated chance of stopping. Upwards those who did, downwards those who did not. The two piles cover much the same ground.</figcaption>
</figure>

In <a href="#fig-piles" class="quarto-xref">Figure 2</a> the scores run from about 5 to
78 in 100. Almost everywhere there are smokers of both kinds,
which is positivity as far as it can be seen.

Take a smoker who stopped, though the chance of it was only 10 in
100. For each such person there are about nine alike who carried on. In the
world where everybody stops, this one has to speak for all ten. So we count them
ten times.

{{% lectures/walkthrough id="2" %}}
How much does each smoker count?
<!--slot-->

1.  A smoker who stopped, 37 years old, 20 cigarettes a day, chance 10.2 in 100. Divide
    one by the chance.

    100 / 10.2 = 9.8

2.  Another who stopped, chance 50.0 in 100.

    100 / 50.0 = 2.0

3.  A smoker who carried on, chance of stopping 10.0 in 100. Divide by the
    chance of what they did, carrying on.

    100 / 90.0 = 1.1

4.  Another who carried on, chance of stopping 50.2 in 100.

    100 / 49.8 = 2.0

{{% lectures/result %}}

The surprising cases count most. The first smoker stands for about
10 people, the third for hardly more than themselves.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$w = \frac{1}{e} \quad \text{if they stopped}$$

$$w = \frac{1}{1 - e} \quad \text{if not}$$

\(e\) is the estimated chance of stopping.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
weight <- ifelse(q == 1, 1 / score, 1 / (1 - score))
# for each group, the smoker nearest a chance of 10 and of 50
near <- function(who, p) {
  rows <- which(q == who)
  rows[which.min(abs(score[rows] - p))]
}
ex <- c(near(1, 0.1), near(1, 0.5), near(0, 0.1), near(0, 0.5))
data.frame(smokers[ex, c("quit", "age", "cigarettes")],
           chance = score[ex], weight = weight[ex])
```

         quit age cigarettes    chance   weight
    1551    1  37         20 0.1021875 9.785935
    320     1  51         20 0.5002050 1.999181
    1121    0  50         18 0.1000472 1.111169
    546     0  64          2 0.5017789 2.007141

``` r
range(weight)
```

    [1]  1.053742 16.700094

``` r
tapply(weight, q, sum)
```

           0        1 
    1565.357 1560.824 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Do this for all 1,566, and the weights of each group add up to about
1,566, the size of everybody. Each group now stands for everybody and, if the model is
right, looks like everybody. On paper we have built the two worlds. This is
**inverse probability weighting**. Did it work, at least for what we measured?

<figure id="fig-balance">
<img src="figures/fig-balance-1.svg" alt="Dot chart of twelve characteristics. Before weighting several gaps lie outside the dashed lines at plus and minus 0.1, the largest for age at 0.28 and for cigarettes a day at -0.22. After weighting all twelve dots sit close to zero, none further than 0.03." loading="lazy">
<figcaption>Figure 3: How far those who stopped differed from the others, before weighting (open circles) and after (dots).</figcaption>
</figure>

<a href="#fig-balance" class="quarto-xref">Figure 3</a> measures each gap in standard deviations, so that years and kilos
fit on one axis. After weighting the largest is 0.03,
and a common rule of thumb calls less than 0.1 negligible.[^5]

{{% lectures/deeper %}}
The weights in practice: stabilised, trimmed, and their error
<!--slot-->

**Stabilised weights** put the overall share on top: \(\Pr(A = 1)/e\) for those
who stopped, \(\Pr(A = 0)/(1 - e)\) for the others. Within a group every weight
is multiplied by the same number, so the two weighted means do not move. The
weights now average about 1.[^6] Weights of this kind also serve for
[people who drop out of a study](/lectures/statistics/missing/).

The stabilised weights run from 0.33 to 4.30 and leave the
answer at 3.44 kg. **Trimming**, or truncating, the largest
and smallest weights to the 1st and 99th percentile gives
3.45 kg, to the 5th and 95th 3.33 kg. It
lowers the variance and lets some confounding back in. Unequal weights cost
information: the 403 who stopped are worth about
326 equally weighted people, the 1,163 others about
1,129.

**Positivity** is checked by looking, as in <a href="#fig-piles" class="quarto-xref">Figure 2</a>: the scores in each
group, their extremes (0.05 and 0.78), and large
weights. An average stabilised weight far from 1 is a warning too.

**The error.** A robust, or **sandwich**, error treats the weights as known.
For a difference of two weighted means it is

$$\sqrt{\sum_{g} \frac{\sum_{i \in g} w_i^2 (y_i - \bar{y}_g)^2}
  {\left(\sum_{i \in g} w_i\right)^2}}$$

where \(g\) runs over the two groups.

It gives 0.53 kg, and an interval from
2.4 to
4.5. It tends to be a little wide, since it
ignores what is gained by estimating the weights. The bootstrap that refits the
score model each time takes that into account.

**Whose effect?** We asked for the **average treatment effect**, over
everybody (ATE). The effect **in those who stopped** (ATT) is another question.
Those who stopped then keep weight 1, and the others get
<span class="lc-nowrap">\(e/(1 - e)\).</span>

It is 3.34 kg, close to the other. They differ when the effect varies
between people and those who stopped are a special lot.

**For a report**: "Among 1,566 smokers, stopping was associated with
2.5 kg more weight gain. After inverse probability weighting for
nine baseline variables (largest standardised difference
0.03) the estimated average effect was
3.4 kg (95% confidence interval
2.4 to
4.5, robust error), assuming no unmeasured
confounding."

{{% lectures/code %}}

``` r
share <- mean(q)
stable <- weight * ifelse(q == 1, share, 1 - share)
c(range(stable), mean = mean(stable))
```

                             mean 
    0.3312489 4.2976616 0.9988443 

``` r
gap <- function(w, y = smokers$gain, quit = q) {
  weighted.mean(y[quit == 1], w[quit == 1]) -
    weighted.mean(y[quit == 0], w[quit == 0])
}
c(plain = gap(weight), stabilised = gap(stable))
```

         plain stabilised 
      3.440603   3.440603 

``` r
# cut the most extreme weights back to a percentile
trim <- function(k) {
  lim <- quantile(stable, c(k, 1 - k))
  gap(pmin(pmax(stable, lim[1]), lim[2]))
}
trimmed <- c(trim(0.01), trim(0.05))
trimmed
```

    [1] 3.448681 3.331064

``` r
# effective size of each group
tapply(stable, q, function(w) sum(w)^2 / sum(w^2))
```

            0         1 
    1128.6099  325.9747 

``` r
part <- sapply(0:1, function(k) {
  w <- weight[q == k]
  y <- smokers$gain[q == k]
  sum(w^2 * (y - weighted.mean(y, w))^2) / sum(w)^2
})
robust <- sqrt(sum(part))
c(se = robust, low = gap(weight) - 1.96 * robust,
  high = gap(weight) + 1.96 * robust)
```

           se       low      high 
    0.5255023 2.4106189 4.4705879 

``` r
att <- gap(ifelse(q == 1, 1, score / (1 - score)))
att
```

    [1] 3.336237

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
model_quit <- quit ~ sex + race + age + I(age^2) +
  factor(education) + cigarettes + I(cigarettes^2) +
  years + I(years^2) + exercise + active +
  weight_71 + I(weight_71^2)
score <- fitted(glm(model_quit, binomial, smokers))
tapply(score, q, range)
```

    $`0`
    [1] 0.05100076 0.68149552

    $`1`
    [1] 0.0598799 0.7768887

``` r
tapply(score, q, mean)
```

            0         1 
    0.2392928 0.3094353 

``` r
piles <- data.frame(p = 100 * score, quit = q)
bars <- function(who, sign, colour) {
  geom_histogram(data = piles[piles$quit == who, ],
    aes(y = sign * after_stat(count)), fill = colour,
    binwidth = 2.5, boundary = 0)
}
ggplot(piles, aes(p)) +
  bars(1, 1, brown) + bars(0, -1, teal) +
  geom_hline(yintercept = 0) +
  annotate("text", x = 80, y = c(50, -80), hjust = 1,
           label = c("Stopped", "Did not stop")) +
  scale_y_continuous(labels = abs) +
  labs(x = "Chance of stopping (in 100)", y = "Smokers")
```

{{% lectures/then %}}
How much does each smoker count?
{{% /lectures/then %}}

``` r
x <- with(smokers, cbind(
  "Age" = age, "Cigarettes a day" = cigarettes,
  "Years of smoking" = years, "Weight at start" = weight_71,
  "Men" = sex == "male", "White" = race == "white",
  "Least schooling" = education == 1,
  "Most schooling" = education == 5,
  "Little exercise" = exercise == "little",
  "Much exercise" = exercise == "much",
  "Inactive days" = active == "inactive",
  "Very active days" = active == "very"))
# difference of weighted means, in standard deviations
gap_sd <- function(v, w) {
  part <- sapply(0:1, function(k) {
    v <- v[q == k]
    w <- w[q == k]
    centre <- weighted.mean(v, w)
    spread <- sum(w) / (sum(w)^2 - sum(w^2)) *
      sum(w * (v - centre)^2)
    c(centre, spread)
  })
  (part[1, 2] - part[1, 1]) / sqrt(mean(part[2, ]))
}
before <- apply(x, 2, gap_sd, w = rep(1, n))
after <- apply(x, 2, gap_sd, w = weight)
round(cbind(before, after), 3)
```

                     before  after
    Age               0.282  0.006
    Cigarettes a day -0.217 -0.025
    Years of smoking  0.159 -0.004
    Weight at start   0.133 -0.009
    Men               0.160  0.003
    White             0.177 -0.007
    Least schooling   0.052 -0.027
    Most schooling    0.166  0.001
    Little exercise   0.057 -0.028
    Much exercise    -0.124 -0.012
    Inactive days     0.074 -0.018
    Very active days -0.072 -0.018

``` r
love <- data.frame(
  what = factor(colnames(x), rev(colnames(x))),
  gap = c(before, after),
  when = factor(rep(c("Before", "After"), each = ncol(x)),
                c("Before", "After")))
ggplot(love, aes(gap, what, shape = when)) +
  geom_vline(xintercept = 0, linewidth = 0.3) +
  geom_vline(xintercept = c(-0.1, 0.1), linetype = "dashed") +
  geom_point(size = 3) +
  scale_shape_manual(values = c(1, 16)) +
  labs(x = "Gap, in standard deviations", y = NULL,
       shape = NULL)
```

{{% lectures/then %}}
The weights in practice: stabilised, trimmed, and their error
{{% /lectures/then %}}
{{% /lectures/code %}}

## The answer, by two roads

In the weighted crowd, the mean gain had everybody stopped is
5.2 kg, and had nobody stopped 1.8 kg. The
difference is 3.4 kg. For its uncertainty we
[redraw our smokers](/lectures/statistics/bootstrap/) 2,000 times, and each
time fit, weigh and subtract afresh.

There is a second road. Weighting models **who stops**. We can model **what
happens to weight** instead, and ask that model about every person twice, once
as if they stopped and once as if not. This is standardisation again, with a
model doing the slicing.

{{% lectures/keynumber %}}
3.4 kg
<!--slot-->

more weight gained, on average, if all of these smokers had stopped than if none
had (95% confidence interval 2.5 to 4.4),
provided the nine things account for who stopped.

{{% /lectures/keynumber %}}

The second road arrives at 3.5 kg
(2.6 to 4.5).

<figure id="fig-answer">
<img src="figures/fig-answer-1.svg" alt="Three estimates with intervals. As the groups come: 2.5 kg. After weighting: 3.4 kg. After standardising: 3.5 kg. The intervals of the last two are alike and overlap the first only in part." loading="lazy">
<figcaption>Figure 4: Extra weight gain with stopping, three ways, with 95% confidence intervals. The two corrected answers agree.</figcaption>
</figure>

The two roads lean on different models and end close together
(<a href="#fig-answer" class="quarto-xref">Figure 4</a>). That is some comfort about the models, and none about what both
left out.

Why was the simple figure too small? Those who stopped were older and heavier at
the start, and in these data older and heavier people gained less.

Read 3.4 kg as an average. It says little about one person: among
those who stopped, the changes ran from a loss of
22 kg to a gain of
48 kg. It is also small beside what stopping
buys. In a 50-year study of male British doctors, those who stopped at about 40
lived some 9 years longer than those who carried on, and those who stopped at
about 60 some 3.[^7]

"So stopping causes 3.4 kilos," says the doctor.

"If nothing is missing from our list," says the statistician.

{{% lectures/takeaway %}}

Adjusting can make two groups alike in what was measured. About the rest it
promises nothing.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
both <- sapply(0:1, function(k) {
  weighted.mean(smokers$gain[q == k], weight[q == k])
})
effect <- both[2] - both[1]
c(none_stop = both[1], all_stop = both[2], effect = effect)
```

    none_stop  all_stop    effect 
     1.779838  5.220442  3.440603 

``` r
model_gain <- update(model_quit, gain ~ quit +
                       quit:cigarettes + .)
standardise <- function(data) {
  fit <- lm(model_gain, data)
  c(all = mean(predict(fit, transform(data, quit = 1))),
    none = mean(predict(fit, transform(data, quit = 0))))
}
worlds <- standardise(smokers)
worlds
```

         all     none 
    5.273491 1.756057 

``` r
std <- worlds[["all"]] - worlds[["none"]]
std
```

    [1] 3.517434

``` r
redraw <- function(i) {
  b <- smokers[sample(n, replace = TRUE), ]
  p <- fitted(glm(model_quit, binomial, b))
  w <- ifelse(b$quit == 1, 1 / p, 1 / (1 - p))
  mean_w <- function(y, k) {
    weighted.mean(y[b$quit == k], w[b$quit == k])
  }
  s <- standardise(b)
  big <- b$gain > 10 # used further down
  c(weighted = mean_w(b$gain, 1) - mean_w(b$gain, 0),
    standardised = s[["all"]] - s[["none"]],
    ratio = mean_w(big, 1) / mean_w(big, 0))
}
set.seed(1)
redrawn <- sapply(1:2000, redraw)
limits <- apply(redrawn, 1, quantile, c(0.025, 0.975))
round(limits, 2)
```

          weighted standardised ratio
    2.5%      2.50         2.57  2.20
    97.5%     4.41         4.50  3.68

``` r
lim_w <- limits[, "weighted"]
lim_s <- limits[, "standardised"]
```

``` r
rows <- c("As they come", "Weighted", "Standardised")
ways <- data.frame(way = factor(rows, rev(rows)),
  kg = c(crude, effect, std),
  low = c(crude_ci[1], lim_w[1], lim_s[1]),
  high = c(crude_ci[2], lim_w[2], lim_s[2]))
ggplot(ways, aes(kg, way)) +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.25,
                colour = teal, orientation = "y") +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.1f", kg)), vjust = -0.8) +
  scale_x_continuous(limits = c(0, 5)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.8))) +
  labs(x = "Extra gain with stopping (kg)", y = NULL)
```

``` r
cor(smokers[c("age", "weight_71")], smokers$gain)
```

                    [,1]
    age       -0.2272884
    weight_71 -0.1473233

``` r
range(smokers$gain[q == 1])
```

    [1] -22.23  47.51

{{% /lectures/code %}}

## What no method repairs

Suppose an illness, which nobody wrote down, led some to give up smoking and
took weight off them too. Weighting cannot balance what it has never seen. We
can only ask how strong such a thing would have to be. Take a yes-or-no version of the question: did a person gain
more than 10 kg?

Weighted, 27 in 100 would have gained that much had all
stopped, and 9 in 100 had none, a risk ratio of
2.9. For something hidden to produce all of that, with stopping
doing nothing, it would have to be tied both to stopping and to a large gain,
over and above the nine. If the two ties are equally strong, each needs a risk
ratio of at least 5.2: say, a trait 5.2 times as common
among those who stopped, which makes a large gain 5.2 times as
likely.

This number is the **E-value**.[^8] Nothing we measured is tied to stopping
that strongly, which does not show that no such thing exists. And it belongs to
the yes-or-no question. A rough conversion for the kilos gives a smaller one.

{{% lectures/deeper %}}
The E-value derived, converted for kilos, and criticised
<!--slot-->

Let \(U\) be what was not measured. Write \(R_{AU}\) for how many times as
common a level of \(U\) is among those who stopped, at most, and \(R_{UY}\) for
how many times the risk of the outcome \(U\) can multiply, both given the
measured things. Ding and VanderWeele showed that \(U\) can then explain no
more of a risk ratio than the **bounding factor**

$$B = \frac{R_{AU} \, R_{UY}}{R_{AU} + R_{UY} - 1}$$

with no assumption about what \(U\) is.[^9] To explain an observed ratio
\(RR > 1\) away we need <span class="lc-nowrap">\(B \ge RR\).</span> Set both ties to the same value <span class="lc-nowrap">\(E\):</span>

$$\frac{E^2}{2E - 1} = RR$$

That is <span class="lc-nowrap">\(E^2 - 2 \, RR \, E + RR = 0\),</span> and the root above 1 is

$$E = RR + \sqrt{RR \, (RR - 1)}$$

For the lower end of the interval of the risk ratio, the same formula gives
3.8: what it would take to stretch the interval down to "no
difference".

For a measured outcome, VanderWeele and Ding suggest
<span class="lc-nowrap">\(RR \approx \exp(0.91 \, d)\),</span> where \(d\) is the effect divided by the
standard deviation of the outcome. It rests on further assumptions, so read it
as a rough guide.

Here \(d\) is 0.44, the risk ratio about 1.49 and the
E-value 2.3 (2.0 at the lower limit). The same
data give a smaller number than for the cut at 10 kg, so the E-value depends on
how the outcome is put.

How strong are the things that we did measure? Each dot below is one of them,
cut into yes or no.

<figure id="fig-evalue">
<img src="figures/fig-evalue-1.svg" alt="A curve falling from top left to bottom right: the pairs of ties that could explain the risk ratio away. A triangle on it marks equal ties of 5.2. All nine measured things sit in the lower left corner, their tie with stopping below 1.6." loading="lazy">
<figcaption>Figure 5: A hidden cause on or above the line could explain all of the risk ratio. The dots are things we measured, far below it.</figcaption>
</figure>

In <a href="#fig-evalue" class="quarto-xref">Figure 5</a> no measured thing comes near the line. These are one at a time and
not adjusted for one another, so they are a yardstick and no proof.

**What critics say.** Ioannidis and colleagues point out that the E-value rises
almost in step with the effect estimate, so it adds no information of its own.
No size is "large enough" in general. It says nothing about whether such a
hidden cause is likely, nor about other biases.[^10] It helps only next to
a serious list of what might be missing and how strong that could be.

{{% lectures/code %}}

``` r
b <- function(au, uy) au * uy / (au + uy - 1)
c(bound_at_evalue = b(ev, ev), observed = ratio)
```

    bound_at_evalue        observed 
           2.856473        2.856473 

``` r
d <- effect / sd(smokers$gain)
d_low <- lim_w[1] / sd(smokers$gain)
rr_kg <- exp(0.91 * c(d, d_low))
ev_kg <- evalue(rr_kg)
round(rbind(d = c(d, d_low), rr = rr_kg, evalue = ev_kg), 2)
```

                2.5%
    d      0.44 0.32
    rr     1.49 1.33
    evalue 2.34 2.00

``` r
yes <- with(smokers, cbind(
  old = age >= 50, light = cigarettes < 15,
  long = years >= 30, heavy = weight_71 >= 80,
  man = sex == "male", white = race == "white",
  school = education == 5, idle = active == "inactive",
  sport = exercise == "much"))
up <- function(x) pmax(x, 1 / x) # a ratio, turned above 1
ties <- data.frame(
  au = up(apply(yes, 2, function(u) mean(u[q == 1]) /
                  mean(u[q == 0]))),
  uy = up(apply(yes, 2, function(u) mean(big[u]) /
                  mean(big[!u]))))
round(ties, 2)
```

             au   uy
    old    1.42 2.08
    light  1.58 1.08
    long   1.27 1.55
    heavy  1.12 1.11
    man    1.17 1.02
    white  1.07 1.14
    school 1.56 1.09
    idle   1.25 1.46
    sport  1.30 1.07

``` r
au <- seq(ratio + 0.25, 12, length.out = 200)
curve <- data.frame(au,
  uy = ratio * (au - 1) / (au - ratio))
ggplot(curve, aes(au, uy)) +
  geom_line(linewidth = 0.8, colour = brown) +
  geom_point(data = ties) +
  annotate("point", x = ev, y = ev, shape = 17, size = 4) +
  annotate("text", x = ev + 0.3, y = ev + 0.5, hjust = 0,
           label = sprintf("Both %.1f", ev)) +
  coord_cartesian(xlim = c(1, 12), ylim = c(1, 12)) +
  labs(x = "Tie with stopping (risk ratio)",
       y = "Tie with a large gain (risk ratio)")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Two holes are of another kind. The 63 without a weight in 1982 had been
heavier at the start, and a weight was missing more often among those who
stopped. We can weigh for that too: those who were weighed speak for people like them who were not. The answer
is then 3.5 kg. And smokers who died before 1982 are not in the
file at all, since nobody could ask them whether they had stopped. If stopping
changes who survives, comparing survivors misleads, and no weighting of ours
mends it.

{{% lectures/deeper %}}
Two chances to be right: the doubly robust estimate
<!--slot-->

A model built for prediction is here asked about a cause, and that asks other
things of its columns than [forecasting
does](/lectures/statistics/selection/). The two roads can be joined. Start from the predictions of the outcome model,
\(m_1\) and <span class="lc-nowrap">\(m_0\),</span> and correct each with the weighted errors that it made:

$$d_1 = m_1 + \frac{A \, (Y - m_1)}{e}$$

$$d_0 = m_0 + \frac{(1 - A)(Y - m_0)}{1 - e}$$

The effect is the mean of \(d_1\) over everybody minus the mean of <span class="lc-nowrap">\(d_0\).</span> If the outcome model is right,
its errors average to nothing, whatever we divide them by. If the score model is
right, the weighted errors repair what the outcome model got wrong. It is enough
that one of the two is right, so this is called **doubly robust**. It does not protect
against a confounder that both lack.

For our smokers it gives 3.46 kg. To see the promise kept, take
simulated people again, and spoil one model at a time.

The truth is 3. With both models right, or either one, we get
3.01, 3.01 and 3.01. With both
wrong, 2.09.

{{% lectures/code %}}

``` r
aipw <- function(y, a, m1, m0, e) {
  mean(m1 + a * (y - m1) / e) -
    mean(m0 + (1 - a) * (y - m0) / (1 - e))
}
fit <- lm(model_gain, smokers)
m1 <- predict(fit, transform(smokers, quit = 1))
m0 <- predict(fit, transform(smokers, quit = 0))
robust2 <- aipw(smokers$gain, q, m1, m0, score)
robust2
```

    [1] 3.457357

``` r
set.seed(4)
l <- rnorm(1e5) # simulated, as before
a <- rbinom(1e5, 1, plogis(-1 + 0.8 * l))
y <- 2 - 2 * l + a * (3 + l) + rnorm(1e5, sd = 3)
right_e <- fitted(glm(a ~ l, binomial))
wrong_e <- rep(mean(a), 1e5) # ignores l
everyone <- data.frame(y, l)
model <- function(f, k) {
  predict(lm(f, everyone[a == k, ]), everyone)
}
r1 <- model(y ~ l, 1); r0 <- model(y ~ l, 0)
w1 <- model(y ~ 1, 1); w0 <- model(y ~ 1, 0) # ignores l
spoil <- c(
  both_right = aipw(y, a, r1, r0, right_e),
  score_wrong = aipw(y, a, r1, r0, wrong_e),
  outcome_wrong = aipw(y, a, w1, w0, right_e),
  both_wrong = aipw(y, a, w1, w0, wrong_e))
round(spoil, 2)
```

       both_right   score_wrong outcome_wrong    both_wrong 
             3.01          3.01          3.01          2.09 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
big <- smokers$gain > 10
risk <- sapply(0:1, function(k) {
  weighted.mean(big[q == k], weight[q == k])
})
ratio <- risk[2] / risk[1]
evalue <- function(rr) rr + sqrt(rr * (rr - 1))
c(none_stop = risk[1], all_stop = risk[2], ratio = ratio)
```

     none_stop   all_stop      ratio 
    0.09337279 0.26671683 2.85647274 

``` r
ev <- evalue(ratio)
ev_low <- evalue(limits[[1, "ratio"]])
c(estimate = ev, lower_limit = ev_low)
```

       estimate lower_limit 
       5.159289    3.823212 

{{% lectures/then %}}
The E-value derived, converted for kilos, and criticised
{{% /lectures/then %}}

``` r
tapply(is.na(nhefs$gain), nhefs$quit, mean)
```

             0          1 
    0.03164030 0.05841121 

``` r
tapply(nhefs$weight_71, is.na(nhefs$gain), mean)
```

       FALSE     TRUE 
    70.83092 76.55079 

``` r
p_quit <- fitted(glm(model_quit, binomial, nhefs))
nhefs$seen <- !is.na(nhefs$gain)
p_seen <- fitted(glm(update(model_quit, seen ~ quit + .),
                     binomial, nhefs))
w_all <- ifelse(nhefs$quit == 1, 1 / p_quit, 1 / (1 - p_quit))
w_all <- (w_all / p_seen)[nhefs$seen]
censor <- gap(w_all)
censor
```

    [1] 3.496549

{{% lectures/then %}}
Two chances to be right: the doubly robust estimate
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> Among these smokers, those who stopped gained 2.5 kg more than
> those who did not, but they were different people. Had all of them stopped,
> rather than none, we estimate 3.4 kg more on average by 1982
> (95% confidence interval 2.5 to 4.4). That
> holds if what we measured accounts for who stopped, and it speaks of people in
> the 1970s who lived to be asked. It is no reason to keep smoking.

We left out [mediation](/lectures/psychological-statistics/path/) (by what route an effect
travels). The course [Causal Inference](/lectures/causal-inference/) takes up
[instruments](/lectures/causal-inference/instruments/) (nudges towards a treatment that
touch the outcome in no other way),
[treatments that change over time](/lectures/causal-inference/time-varying/) and
[matching](/lectures/causal-inference/matching/).
[Hernán and Robins](https://miguelhernan.org/whatifbook) go much further.

The statistician looks once more at the list of nine. "Who chose those?" We did,
from what we already believed about who stops smoking and what moves weight.
Nothing in the file could have told us. We leaned on what we already believed.
May one do that openly, with numbers? That is
[What We Believed Before](/lectures/statistics/bayes/).

[^1]: Hernán, M. A., & Robins, J. M. (2020). *Causal Inference: What If*.
    Chapman & Hall/CRC. Free at <https://miguelhernan.org/whatifbook>. We read
    chapter 12 in the version of August 2026. The data are from the first
    National Health and Nutrition Examination Survey Epidemiologic Follow-up
    Study, of the US National Center for Health Statistics. For statistics only:
    nobody may try to find out who a person is.

[^2]: Rubin, D. B. (1974). Estimating causal effects of treatments in
    randomized and nonrandomized studies. *Journal of Educational Psychology*,
    66(5), 688-701. <https://doi.org/10.1037/h0037350>

[^3]: Hernán, M. A., & Robins, J. M. (2016). Using big data to emulate a
    target trial when a randomized trial is not available. *American Journal of
    Epidemiology*, 183(8), 758-764. <https://doi.org/10.1093/aje/kwv254>

[^4]: Rosenbaum, P. R., & Rubin, D. B. (1983). The central role of the
    propensity score in observational studies for causal effects. *Biometrika*,
    70(1), 41-55. <https://doi.org/10.1093/biomet/70.1.41>

[^5]: Austin, P. C. (2011). An introduction to propensity score methods
    for reducing the effects of confounding in observational studies.
    *Multivariate Behavioral Research*, 46(3), 399-424.
    <https://doi.org/10.1080/00273171.2011.568786>. For checks after weighting:
    Austin, P. C., & Stuart, E. A. (2015). *Statistics in Medicine*, 34(28),
    3661-3679. <https://doi.org/10.1002/sim.6607>

[^6]: Cole, S. R., & Hernán, M. A. (2008). Constructing inverse probability
    weights for marginal structural models. *American Journal of Epidemiology*,
    168(6), 656-664. <https://doi.org/10.1093/aje/kwn164>

[^7]: Doll, R., Peto, R., Boreham, J., & Sutherland, I. (2004). Mortality in
    relation to smoking: 50 years' observations on male British doctors. *BMJ*,
    328(7455), 1519. <https://doi.org/10.1136/bmj.38142.554479.AE>

[^8]: VanderWeele, T. J., & Ding, P. (2017). Sensitivity analysis in
    observational research: introducing the E-value. *Annals of Internal
    Medicine*, 167(4), 268-274. <https://doi.org/10.7326/M16-2607>

[^9]: Ding, P., & VanderWeele, T. J. (2016). Sensitivity analysis without
    assumptions. *Epidemiology*, 27(3), 368-377.
    <https://doi.org/10.1097/EDE.0000000000000457>

[^10]: Ioannidis, J. P. A., Tan, Y. J., & Blum, M. R. (2019). Limitations
    and misinterpretations of E-values for sensitivity analyses of observational
    studies. *Annals of Internal Medicine*, 170(2), 108-111.
    <https://doi.org/10.7326/M18-2159>
