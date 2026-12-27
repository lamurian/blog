---
title: How Sure, How Many?
description: >-
  Ten patient records seem to settle a question, until we ask what chance alone
  would do. Then come the two ways of being wrong, the number of patients a
  study needs, and the way to choose them.
date: 2020-10-01T00:00:00.000Z
weight: 40
tags:
  - power
  - r
  - sampling
  - hypothesis
math: true
aliases:
  - /lectures/biostat-ukrida/04-power/
  - /lectures/biostat-ukrida/04-power/slide/
  - /note/biostat-ukrida/04-power/
  - /note/biostat-ukrida/04-power/slide/
params:
  kind: lecture
---


We left the last chapter with [a fair question and a
design](/lectures/biostatistics/hypothesis/), and two things still open. How
sure must we be, and how many patients do we need?

The doctor answers with a question. "Think of a court. We take the accused to be
innocent until the evidence is too strong for that. What can go wrong?"

In statistics, "innocent" is the
claim that nothing is going on: the **null hypothesis**.

{{% lectures/table %}}
<div class="table-scroll">

| Verdict | Truly innocent | Truly guilty |
|:-----------------------|:-----------------------|:-----------------------|
| Convict: we claim an effect | **False alarm** (type I error) | Correct |
| Acquit: we claim nothing | Correct | **Miss** (type II error) |

</div>
<!--slot-->
Two ways for a court, or a study, to be wrong.
{{% /lectures/table %}}

A court says "not guilty", which is not "innocent". Likewise, we may fail to
reject the null hypothesis, but we never prove it.

A court that convicts nobody never jails an innocent, but frees every culprit.

{{% lectures/takeaway %}}

Fewer false alarms cost more misses. Only better evidence lowers both.

{{% /lectures/takeaway %}}

In a clinic, better evidence mostly means more patients.

## Six men out of ten

"I have the impression that we see more men than women here," says the doctor.
"Is that so?" You are in a hurry, so you draw ten records at random.

"You are right," you say. "I found 6 men in ten. That is
60%."

The doctor is not impressed. "If men and women came in equal numbers, could ten
records still show six men?" Six heads in ten
tosses of a fair coin would amaze nobody.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
set.seed(2)
ten <- sample(heart$sex, 10) # 1 is a man, 0 a woman
ten
```

     [1] 1 1 1 1 0 1 0 0 1 0

``` r
sum(ten)
```

    [1] 6

{{% /lectures/code %}}

## How surprising is six?

Assume nothing is going on: each record is a coin toss, man or woman with equal
chances. We take it that no record depends on the others, which is nearly true of
ten drawn at random from 303.

Exactly six men turns up about one time in five (21%).
But with many patients *every* exact count is rare. So we ask how often chance
lands at least as far from five as we did: six or more, or four or fewer.

{{% lectures/walkthrough id="1" %}}
How surprising are six men in ten?
<!--slot-->

1.  Each of ten records can be a man or a woman. Multiply ten twos to count the
    orders, all equally likely.

    2<sup>10</sup> = 1,024

2.  Only orders with exactly five men are more even than ours. Take them away.

    1,024 − 252 = 772

3.  Turn what is left into a share.

    772 / 1,024 =
    0.75

{{% lectures/result %}}

With equal numbers, ten records would look at least this lopsided about
75 times in 100.

{{% /lectures/result %}}
{{% lectures/formula %}}

The chance of \(k\) men among \(n\) patients, when the share of men is <span class="lc-nowrap">\(P\),</span> is
the **binomial** formula of the
chapter
[What Counts as Unusual?](/lectures/biostatistics/data/):

$$\Pr(X = k) = \binom{n}{k} P^k (1 - P)^{n - k}$$

\(X\) is the number of men. \(\binom{n}{k}\) counts the ways of picking which
\(k\) patients are men. The rest is the chance of each way.
`binom.test(6, 10)` does the same sum and adds the confidence interval.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
2^10          # all the ways ten records can fall
```

    [1] 1024

``` r
choose(10, 5) # those with exactly five men
```

    [1] 252

``` r
at_least_as_far <- c(0:4, 6:10)
sum(dbinom(at_least_as_far, 10, 0.5))
```

    [1] 0.7539063

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That share, 0.75, is a **p-value**: the chance of data at least this extreme *if the null
hypothesis is true* (<a href="#fig-ten" class="quarto-xref">Figure 1</a>).

<figure id="fig-ten">
<img src="figures/fig-ten-1.svg" alt="Bar chart of the chance of each number of men from 0 to 10, peaking at 5 men with about 25 percent. Every bar except the one at 5 is filled. The bar at 5 is drawn as an outline only, and the bar at 6 is marked as ours." loading="lazy">
<figcaption>Figure 1: Equal numbers assumed: the filled bars, at least as far from 5 as our 6, hold most of the chance.</figcaption>
</figure>

Plausible values for the share of
men run from 26% to
88% (a 95% confidence interval). We cannot
reject the null hypothesis. Nor have we shown the shares equal, since four men in
five would also fit.

{{% lectures/code %}}

``` r
dbinom(6, 10, 0.5)
```

    [1] 0.2050781

{{% lectures/then %}}
How surprising are six men in ten?
{{% /lectures/then %}}

``` r
library(ggplot2)
world <- data.frame(men = 0:10, prob = dbinom(0:10, 10, 0.5))
world$extreme <- abs(world$men - 5) >= abs(6 - 5)
percent <- function(x) paste0(round(100 * x), "%")
ggplot(world, aes(men, prob, fill = extreme)) +
  geom_col(colour = "#0f7981") +
  annotate("text", x = 6, y = dbinom(6, 10, 0.5), label = "ours",
           vjust = -0.5) +
  scale_fill_manual(values = c("white", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(breaks = 0:10) +
  scale_y_continuous(labels = percent) +
  labs(x = "Men among 10 patients", y = "Chance")
```

{{% /lectures/code %}}

## The same share, a different surprise

"And if you had read a hundred records," asks the doctor, "and found sixty men?"
A supposed result, not from the folder.

<figure id="fig-hundred">
<img src="figures/fig-hundred-1.svg" alt="Bar chart of the chance of each number of men among 100 patients, a narrow bell centred at 50. Only the small tails at 40 and below and at 60 and above are filled, and the bar at 60 is marked as ours." loading="lazy">
<figcaption>Figure 2: With 100 records, far less of the chance lies as far out as 60.</figcaption>
</figure>

The p-value falls from 0.75 to
0.057. A share of a hundred stays near the truth
far better than a share of ten, so the same 60% now sits out in the tail
(<a href="#fig-hundred" class="quarto-xref">Figure 2</a>).

And the whole folder? It holds 207 men among 303
patients (68%), and the p-value is below one in a billion.
The doctor's impression was sound. Ten records were too few: a guilty party walked free.

Where does surprise begin?

{{% lectures/code %}}

``` r
binom.test(60, 100)$p.value
```

    [1] 0.05688793

``` r
world <- data.frame(men = 30:70, prob = dbinom(30:70, 100, 0.5))
world$extreme <- abs(world$men - 50) >= abs(60 - 50)
ggplot(world, aes(men, prob, fill = extreme)) +
  geom_col(colour = "#0f7981") +
  annotate("text", x = 61, y = dbinom(60, 100, 0.5),
           label = "ours", hjust = 0, vjust = -0.5) +
  scale_fill_manual(values = c("white", "#8a4b00"),
                    guide = "none") +
  scale_y_continuous(labels = percent) +
  labs(x = "Men among 100 patients", y = "Chance")
```

``` r
binom.test(sum(heart$sex), nrow(heart))$p.value
```

    [1] 1.653929e-10

{{% /lectures/code %}}

## Where to draw the line

We choose a threshold before we look, the **significance level**, and reject the
null hypothesis when the p-value is at or below it. It is the risk of a false
alarm we are prepared to run. Most people choose 0.05, a habit that Ronald Fisher
suggested in the 1920s. Nothing in nature changes between 0.049 and 0.057.

Of a hundred records, we reject with 39 men or
fewer, or 61 or more. Sixty falls one short. The
real risk of a false alarm is 3.5
in 100, below the 5 allowed, because patients only come whole. If a false alarm
would mean a risky treatment, ask for stronger evidence, and accept more misses.

{{% lectures/code %}}

``` r
counts <- 0:100
p <- sapply(counts, function(k) binom.test(k, 100)$p.value)
rejected <- counts[p <= 0.05]
range(rejected[rejected < 50])
```

    [1]  0 39

``` r
range(rejected[rejected > 50])
```

    [1]  61 100

``` r
sum(dbinom(rejected, 100, 0.5))
```

    [1] 0.0352002

{{% /lectures/code %}}

## What the number is not

It is tempting to read the p-value of
0.057 as the chance that men and women come in
equal numbers. **It is not the chance that the null hypothesis is true.** We
computed it by *assuming* the hypothesis. The chance of this evidence if the
accused is innocent is one thing; the chance that the accused is innocent, given
the evidence, is another.

Invented numbers show the gap. Say researchers test 1,000 claims at the 0.05
line. In 900 nothing is going on. In 100 there is a real effect, and their
studies catch 80 of those.

{{% lectures/walkthrough id="2" %}}
How many of the "significant" results are false alarms?
<!--slot-->

1.  Of the 900 claims with nothing behind them, 5 in 100 still pass.

    0.05 × 900 = 45

2.  Of the 100 real effects, 80 in 100 pass.

    0.80 × 100 = 80

3.  Ask what share of all that passed was false.

    45 / (45 + 80) =
    0.36

{{% lectures/result %}}

36% of the "significant" results are
false alarms, not 5%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
false_alarms <- 0.05 * 900
found <- 0.80 * 100
false_alarms / (false_alarms + found)
```

    [1] 0.36

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The answer depends on how many of the claims were true to begin with, and no
p-value knows that. Nor does a p-value say how large an effect is.

## Two ways to be wrong, on one picture

To talk about misses, we need a world where something does happen. Suppose 68 in
100 patients are men, about what the folder shows, and we read 30 records.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Two bell curves stacked, of the share of men among 30 records. The top one, if half are men, is centred at 50 percent, and only its two small tails beyond the dotted lines at about 32 and 68 percent are filled and marked false alarm. The bottom one, if 68 in 100 are men, is centred at 68 percent and cut in two by the right line: the part before the line is marked missed, the part beyond it found." loading="lazy">
<figcaption>Figure 3: 30 records in two worlds. Beyond the dotted lines we reject.</figcaption>
</figure>

In <a href="#fig-curves" class="quarto-xref">Figure 3</a>, each curve shows the shares that chance would give. The dark tails
of the top one are false alarms. In the bottom one, the part between the lines is
a miss. The chance of finding an
effect that is really there is the [**power**](/lectures/statistics/power/) of a study.

Here it is 51 in 100. A real and sizeable effect, and we
would find it about one time in two: a coin toss with a budget. With our ten
records, only 12%. To shrink both
mistakes, the curves must overlap less.

{{% lectures/deeper %}}
The Greek letters, and where the numbers come from
<!--slot-->

The significance level is written <span class="lc-nowrap">\(\alpha\),</span> alpha. The null hypothesis is
\(H_0\) and the alternative <span class="lc-nowrap">\(H_1\).</span> The chance of a miss is <span class="lc-nowrap">\(\beta\),</span> beta, and
the power is <span class="lc-nowrap">\(1 - \beta\).</span>

<div class="table-scroll">

| In words                                  | Symbol        |
|:------------------------------------------|:--------------|
| Null hypothesis: the share of men is 0.50 | \(H_0\)       |
| Another world: the share is 0.68          | \(H_1\)       |
| Chance of a false alarm                   | \(\alpha\)    |
| Chance of a miss                          | \(\beta\)     |
| Power                                     | \(1 - \beta\) |

</div>

The picture uses a bell-curve approximation. In the R code of this section, `se0` and `se1` are
the typical distance by which a share of 30 records misses the truth in each
world, and `limit` marks the points 1.96 such distances from one half. The area
of the bottom curve between the limits is the chance of a miss, <span class="lc-nowrap">\(\beta\).</span> Exact
counting, with no bell curve, gives a power of
49% for 30 records.

{{% /lectures/deeper %}}

So what would pull the two curves apart?

{{% lectures/code %}}

``` r
se0 <- sqrt(0.50 * 0.50 / 30) # spread if the share is 0.50
se1 <- sqrt(0.68 * 0.32 / 30) # spread if the share is 0.68
limit <- 0.5 + c(-1, 1) * qnorm(0.975) * se0
share <- seq(0.2, 0.95, 0.001)
worlds <- c("If half are men", "If 68 in 100 are men")
two <- data.frame(
  share = share,
  world = factor(rep(worlds, each = length(share)), worlds),
  height = c(dnorm(share, 0.5, se0), dnorm(share, 0.68, se1)))
two$part <- cut(two$share, c(0, limit, 1),
                labels = c("low", "between", "high"))
two$fill <- ifelse(two$world == worlds[1],
                   ifelse(two$part == "between", "none", "alarm"),
                   ifelse(two$part == "between", "miss", "found"))
words <- data.frame(
  world = factor(worlds[c(1, 1, 2, 2)], worlds),
  share = c(0.26, 0.76, 0.61, 0.76),
  height = c(1.4, 1.4, 0.9, 0.9),
  label = c("false\nalarm", "false\nalarm", "missed", "found"),
  ink = c("black", "black", "black", "white"))
ggplot(two, aes(share, height)) +
  geom_area(aes(fill = fill, group = interaction(world, part))) +
  geom_line() +
  geom_vline(xintercept = limit, linetype = "dotted") +
  geom_text(data = words, aes(label = label, colour = ink),
            lineheight = 0.9) +
  scale_fill_manual(values = c(none = "white", alarm = "#0f7981",
                               miss = "#eadbcc", found = "#8a4b00"),
                    guide = "none") +
  scale_colour_identity() +
  scale_x_continuous(labels = percent) +
  facet_wrap(~world, ncol = 1) +
  labs(x = "Share of men in 30 records", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
beta <- diff(pnorm(limit, 0.68, se1))
c(upper_limit = limit[2], beta = beta, power = 1 - beta)
```

    upper_limit        beta       power 
      0.6789194   0.4949259   0.5050741 

{{% /lectures/code %}}

## What moves the power

Think of catching a friend's voice in a noisy room. It helps if the friend speaks
louder, the room is quieter, you guess on a fainter sound, or you listen longer.
A study has the same four dials: the size of the effect, the noise, the line, and
the number of patients.

Take the highest heart rate in two groups of 50. Say the true difference is 10
beats a minute, and the **standard deviation**, a patient's typical distance from
the average, is 23 beats, as in the folder. The sum takes for granted independent
patients and a roughly bell-shaped, similar spread in both groups.

{{% lectures/table %}}
<div class="table-scroll">

| What we change           | Power |
|:-------------------------|------:|
| Nothing (the start)      |   58% |
| Difference of 15, not 10 |   90% |
| Less noise: spread of 15 |   91% |
| Looser line: 0.10        |   70% |
| 100 patients a group     |   86% |

</div>
<!--slot-->
Turn one dial at a time, and the power rises.
{{% /lectures/table %}}

A looser line buys power with false alarms, so patients are usually the dial we
control.

<figure id="fig-power">
<img src="figures/fig-power-1.svg" alt="Three rising curves of power against patients per group, from 10 to 200. A difference of 15 beats passes 80 percent before 40 patients, a difference of 10 near 85, and a difference of 5 is still below 60 percent at 200." loading="lazy">
<figcaption>Figure 4: Power to find a difference in highest heart rate (spread 23 beats, line 0.05). Dotted: 80%.</figcaption>
</figure>

In <a href="#fig-power" class="quarto-xref">Figure 4</a>, halving the difference from 10 beats to 5 costs about four times
the patients. At 200 a group, a difference of 5 is found only
58% of the time.

The difference divided by the standard deviation is the **effect size**. Plan for
one from published studies or a pilot, or best of all for the smallest difference
that would change what the doctor does.

{{% lectures/deeper %}}
Effect size labels, and the test behind the numbers
<!--slot-->

The powers above come from the two-sample t-test, which compares the averages of
two groups. It assumes independent patients, and in each group a roughly
bell-shaped measurement with similar spread. The function is `power.t.test()`.
For a difference of 10 and a standard deviation of 23, the effect size is
0.43.

Cohen proposed 0.2, 0.5 and 0.8 as small, medium and large effect sizes. Use
those only when you have nothing better.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
power <- function(n = 50, delta = 10, sd = 23, alpha = 0.05) {
  power.t.test(n = n, delta = delta, sd = sd,
               sig.level = alpha)$power
}
round(c(start = power(), effect_15 = power(delta = 15),
        sd_15 = power(sd = 15), alpha_0.1 = power(alpha = 0.1),
        n_100 = power(n = 100)), 2)
```

        start effect_15     sd_15 alpha_0.1     n_100 
         0.58      0.90      0.91      0.70      0.86 

``` r
grid <- expand.grid(n = 10:200, delta = c(5, 10, 15))
grid$power <- mapply(power, grid$n, grid$delta)
words <- data.frame(n = c(100, 118, 128), power = c(1.08, 0.72, 0.28),
                    label = c("15 beats apart", "10 apart", "5 apart"))
ggplot(grid, aes(n, power)) +
  geom_hline(yintercept = 0.8, linetype = "dotted") +
  geom_line(aes(colour = factor(delta), linetype = factor(delta)),
            linewidth = 0.9) +
  geom_text(data = words, aes(label = label), hjust = 0) +
  scale_colour_manual(
    values = c("#8a4b00", "#0f7981", "#161c26"), guide = "none") +
  scale_linetype_discrete(guide = "none") +
  scale_y_continuous(labels = percent, limits = c(0, 1.14),
                     breaks = c(0, 0.25, 0.5, 0.75, 1)) +
  labs(x = "Patients in each group", y = "Power")
```

{{% /lectures/code %}}

## Rehearse the study before running it

"Try it on something real," says the doctor. "Next year I want to know whether
exercise brings on chest pain more often in our men than in our women." The
folder records that pain, so it can serve as a trial run, a **pilot**.

{{% lectures/table %}}
<div class="table-scroll">

| Sex   | Patients | Chest pain in exercise |
|:------|---------:|-----------------------:|
| Women |       96 |                    23% |
| Men   |      207 |                    37% |

</div>
<!--slot-->
The pilot: men report it more often.
{{% /lectures/table %}}

Men are ahead by 4 to
25 percentage points (a 95% confidence interval).
If there were no difference at all, a gap this large would turn up in about
1 study in 100 (p = 0.014). The
test takes for granted independent patients, and enough with and without pain in
each group: the rarest, women with pain, number
22. One record appears twice, too little to
matter. A difference is not proof of a cause.

Now pretend that 23% and
37% are the truth, and rehearse the new study on the
computer thousands of times.

With 100 patients of each sex, the rehearsal finds the difference
58% of the time, and misses it about four times in ten.

{{% lectures/code %}}

``` r
has_pain <- tapply(heart$exang, heart$sex, sum) # 0 women, 1 men
patients <- table(heart$sex)
has_pain / patients
```

            0         1 
    0.2291667 0.3719807 

``` r
pilot <- prop.test(has_pain, patients, correct = FALSE)
pilot$conf.int
```

    [1] -0.2496033 -0.0360247
    attr(,"conf.level")
    [1] 0.95

``` r
pilot$p.value
```

    [1] 0.01366591

``` r
study <- function(n, women, men) {
  pain <- c(rbinom(1, n, women), rbinom(1, n, men))
  prop.test(pain, c(n, n), correct = FALSE)$p.value < 0.05
}
set.seed(1)
rehearsal <- replicate(5000, study(100, 0.23, 0.37))
mean(rehearsal)
```

    [1] 0.58

{{% /lectures/code %}}

## How many patients, then?

By custom we ask for 80% power, another habit, and sometimes 90%. The computer
can run the sum backwards, from power to group size.

{{% lectures/keynumber %}}
168
<!--slot-->

patients of *each sex* are needed to find a gap of 14 points 80 times in 100.

{{% /lectures/keynumber %}}

The rehearsal agrees. But a surer study, or a smaller gap, costs more.

{{% lectures/table %}}
<div class="table-scroll">

| Gap, and power                   | Of each sex |
|:---------------------------------|------------:|
| 14 points, found 80 times in 100 |         168 |
| 14 points, found 90 times in 100 |         224 |
| 10 points, found 80 times in 100 |         316 |

</div>
<!--slot-->
Patients needed, of each sex.
{{% /lectures/table %}}

The pilot's range easily allows a true gap of 10 points. And plan for losses: if
one record in ten may be unusable, recruit
187 of each, not 168. Change the
design or the test, and the calculation must be redone.

{{% lectures/deeper %}}
Sample size formulas
<!--slot-->

The calculation above is for the test without a **continuity correction**, a small
adjustment for counts being whole numbers. With it, the default of `prop.test()`,
power is a little lower.
For the heart rate example, `power.t.test(delta = 10, sd = 23, power = 0.8)` asks
for 85 patients a
group.

One idea gives all the formulas. We reject when the estimate is \(z_{1-\alpha/2}\)
standard errors away from the null value. For power <span class="lc-nowrap">\(1 - \beta\),</span> the true effect
must lie a further \(z_{1-\beta}\) standard errors beyond that limit. A standard
error is how far an estimate typically misses. It shrinks with <span class="lc-nowrap">\(\sqrt{n}\),</span> so
we solve for \(n\) and round up.

Below, \(z_a = z_{1-\alpha/2}\) (1.96 for <span class="lc-nowrap">\(\alpha = 0.05\))</span> and
\(z_b = z_{1-\beta}\) (0.84 for 80% power, 1.28 for 90%). \(\delta\) is the
difference to detect and \(\sigma\) the standard deviation. All tests are
two-sided, and all formulas are large-sample approximations.

**Means, one sample or paired.** For pairs, \(n\) counts pairs, and \(\delta\)
and \(\sigma\) belong to the differences within pairs.

$$n = \frac{(z_a + z_b)^2 \sigma^2}{\delta^2}$$

**Means, two independent groups**, with \(r\) patients in the second group for
each one in the first. With equal groups, \(r = 1\) and each has
<span class="lc-nowrap">\(2 (z_a + z_b)^2 \sigma^2 / \delta^2\).</span>

$$n_1 = \left(1 + \frac{1}{r}\right) \frac{(z_a + z_b)^2 \sigma^2}{\delta^2}$$

$$n_2 = r n_1$$

`R` uses the t distribution, so it asks for a patient or two more.

**One proportion**, \(P_0\) under \(H_0\) and \(P_1\) to detect. Write
\(s_0 = \sqrt{P_0 (1 - P_0)}\) and <span class="lc-nowrap">\(s_1 = \sqrt{P_1 (1 - P_1)}\):</span>

$$n = \frac{(z_a s_0 + z_b s_1)^2}{(P_1 - P_0)^2}$$

For 0.50 against 0.68 this gives 59. Base `R` has no function for it, and the
exact binomial test on 59 patients has power
0.77,
a little under 0.80, again because patients come whole.

**Two proportions.** The standard errors differ under the two hypotheses. With
<span class="lc-nowrap">\(\bar{P} = (P_1 + r P_2) / (1 + r)\),</span> write

$$s_0 = \sqrt{\left(1 + \frac{1}{r}\right) \bar{P} (1 - \bar{P})}$$

$$s_1 = \sqrt{P_1 (1 - P_1) + \frac{P_2 (1 - P_2)}{r}}$$

$$n_1 = \frac{(z_a s_0 + z_b s_1)^2}{(P_1 - P_2)^2}$$

and <span class="lc-nowrap">\(n_2 = r n_1\).</span>

With equal groups it is what `power.prop.test()` computes. The clinic sees about
two men per woman, so we might rather recruit
128 women and
256 men.

**Paired proportions** (McNemar's test). Let \(p_{10}\) and \(p_{01}\) be the
shares of pairs that disagree in each direction, \(\psi = p_{10} + p_{01}\) and
<span class="lc-nowrap">\(\delta = p_{10} - p_{01}\).</span> The number of pairs is

$$n = \frac{\left(z_a \sqrt{\psi} + z_b \sqrt{\psi - \delta^2}\right)^2}
{\delta^2}$$

A simulation with shares of 0.20 and 0.08 checks it.

**Cross-sectional studies**, a snapshot of many people at one time, often
estimate rather than test. To get a 95% confidence interval of about \(\pm d\)
around a proportion \(P\) or a mean:

$$n = \frac{z_a^2 P (1 - P)}{d^2}$$

$$n = \frac{z_a^2 \sigma^2}{d^2}$$

With a guess of \(P = 0.33\) and <span class="lc-nowrap">\(d = 0.05\),</span> that is
340 patients.

**Case-control studies** compare people with an outcome (cases) with people
without it (controls). Use the two-group formulas above: \(n_1\) cases, \(r\)
controls per case, and <span class="lc-nowrap">\(P_1\),</span> \(P_2\) the shares *exposed* among cases and
controls. If each case is matched to one control, use the paired formulas. The
same two-group formulas serve a randomised trial.

{{% lectures/code %}}

``` r
z <- qnorm(0.975) + qnorm(0.80)
c(formula = (z * 23 / 10)^2,
  R = power.t.test(delta = 10, sd = 23, power = 0.8,
                   type = "paired")$n)
```

     formula        R 
    41.52057 43.48041 

``` r
c(formula = 2 * (z * 23 / 10)^2,
  R = power.t.test(delta = 10, sd = 23, power = 0.8)$n)
```

     formula        R 
    83.04115 84.01238 

``` r
n_first <- function(p1, p2, r = 1) {
  p <- (p1 + r * p2) / (1 + r)
  top <- qnorm(0.975) * sqrt((1 + 1 / r) * p * (1 - p)) +
    qnorm(0.80) * sqrt(p1 * (1 - p1) + p2 * (1 - p2) / r)
  (top / (p1 - p2))^2
}
c(formula = n_first(0.23, 0.37), R = need$n)
```

     formula        R 
    167.0065 167.0065 

``` r
n_first(0.23, 0.37, r = 2) # two men for every woman
```

    [1] 127.1869

``` r
psi <- 0.20 + 0.08
delta <- 0.20 - 0.08
top <- qnorm(0.975) * sqrt(psi) +
  qnorm(0.80) * sqrt(psi - delta^2)
n <- ceiling((top / delta)^2)
set.seed(1)
pairs <- rmultinom(10000, n, c(0.20, 0.08, 1 - psi))
chi <- (pairs[1, ] - pairs[2, ])^2 / (pairs[1, ] + pairs[2, ])
c(pairs = n, power = mean(chi > qchisq(0.95, 1)))
```

       pairs    power 
    151.0000   0.8141 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

One tempting sum comes too late, and tells us nothing.

{{% lectures/code %}}

``` r
need <- power.prop.test(p1 = 0.23, p2 = 0.37, power = 0.80)
ceiling(need$n)
```

    [1] 168

``` r
mean(replicate(5000, study(ceiling(need$n), 0.23, 0.37)))
```

    [1] 0.8074

{{% lectures/then %}}
Sample size formulas
{{% /lectures/then %}}
{{% /lectures/code %}}

## The power you cannot find afterwards

Imagine a finished study with a result that is not significant. Somebody asks,
"What was our power?" and feeds the *observed* difference into the formula. For a
simple two-sided test, this is what comes out.

{{% lectures/table %}}
<div class="table-scroll">

| p-value | "Observed power" |
|--------:|-----------------:|
|    0.01 |              73% |
|    0.05 |              50% |
|    0.20 |              25% |
|    0.50 |              10% |

</div>
<!--slot-->
Computed afterwards from the result.
{{% /lectures/table %}}

This "observed power" is the p-value written in another way: at exactly 0.05 it
is always about 50%, and a larger p-value always gives less. "Not significant, and
the power was low" says one thing twice.[^1]

{{% lectures/takeaway %}}

Compute power before the study. Afterwards, report the confidence interval.

{{% /lectures/takeaway %}}

Number is only half of a plan. Who the patients are matters too.

{{% lectures/code %}}

``` r
p <- c(0.01, 0.05, 0.2, 0.5)
z <- qnorm(1 - p / 2) # how far out the result was
power_after <- pnorm(z - 1.96) + pnorm(-z - 1.96)
data.frame(p_value = p, observed_power = round(power_after, 2))
```

      p_value observed_power
    1    0.01           0.73
    2    0.05           0.50
    3    0.20           0.25
    4    0.50           0.10

{{% /lectures/code %}}

## Which patients?

All the arithmetic above assumes that chance picked the patients. Pretend the
folder is the whole population, where 33% have chest pain
in exercise. The easiest sample is the top of the pile.

Only 16% of the first 100 have it. Bad luck? Draw
10,000 samples of 100 at random and see where luck can take us.

<figure id="fig-sampling">
<img src="figures/fig-sampling-1.svg" alt="Histogram of the shares in 10,000 samples, a bell centred near 33 percent and spreading from about 18 to 49 percent. A solid line marks all 303 patients at 33 percent. A dashed line marks the first 100 records at 16 percent, to the left of every bar." loading="lazy">
<figcaption>Figure 5: 10,000 random samples of 100 patients from the folder.</figcaption>
</figure>

The lowest of the 10,000 is 18% (<a href="#fig-sampling" class="quarto-xref">Figure 5</a>). Whatever put
the folder in this order, it was not chance. It is like tasting soup from the top
of an unstirred pot: a bigger ladle does not help, stirring does.

A **probability sample** lets chance choose, with known odds for everybody. It can
still miss, but it leans to neither side, and we can calculate how far it
typically misses.

{{% lectures/deeper %}}
Ways to draw a sample
<!--slot-->

A sample of 60 may be out by ten points or more. Here are three ways to take
about 60 patients by chance.

{{% lectures/table %}}
<div class="table-scroll">

| Sample        | How it picks                      | With pain |
|:--------------|:----------------------------------|----------:|
| Simple random | Draw from a list of everybody     |       27% |
| Systematic    | Every fifth, after a random start |       21% |
| Stratified    | Draw within each sex              |       23% |

</div>
<!--slot-->
Three random ways to take about 60 patients.
{{% /lectures/table %}}

All three fell short of 33% this time.

- **Simple** random sampling draws from a list of the whole population.
- **Systematic** sampling takes every \(k\)th patient after a random start. It
  fails if the list has a rhythm that matches <span class="lc-nowrap">\(k\).</span>
- **Stratified** sampling draws separately within groups, here the sexes, so that
  each is sure to appear in its proper share.
- **Cluster** sampling draws whole groups, such as clinic days or wards, and takes
  everybody in them. It is cheaper, but patients in one cluster resemble each
  other, so the same precision takes more patients.

Without chance we have a **non-probability sample**. A *convenience* sample takes
who is at hand. A *quota* sample does the same until set numbers of, say, men and
women are filled. It looks right on the quotas and may be wrong elsewhere.

{{% lectures/code %}}

``` r
set.seed(1)
simple <- sample(303, 60) # every patient has the same chance
systematic <- seq(sample(5, 1), 303, by = 5) # every fifth one
stratified <- c(sample(which(heart$sex == 0), 19),  # women
                sample(which(heart$sex == 1), 41))  # men
sapply(list(simple = simple, systematic = systematic,
            stratified = stratified),
       function(rows) mean(heart$exang[rows]))
```

        simple systematic stratified 
     0.2666667  0.2131148  0.2333333 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

And our folder? Patients who turned up at one hospital and had these tests: a
**convenience sample**, whoever was at hand. Whether its lessons hold for your
patients is a matter for judgement that no formula settles.

{{% lectures/code %}}

``` r
mean(heart$exang)
```

    [1] 0.3267327

``` r
mean(heart$exang[1:100])
```

    [1] 0.16

``` r
set.seed(5)
shares <- replicate(10000, mean(sample(heart$exang, 100)))
ggplot(data.frame(shares), aes(shares)) +
  geom_histogram(binwidth = 0.01) +
  geom_vline(xintercept = mean(heart$exang)) +
  geom_vline(xintercept = mean(heart$exang[1:100]),
             linetype = "dashed") +
  annotate("text", x = mean(heart$exang) + 0.01, y = Inf,
           label = "all 303", hjust = 0, vjust = 1.5) +
  annotate("text", x = mean(heart$exang[1:100]) + 0.01, y = Inf,
           label = "first 100", hjust = 0, vjust = 1.5) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(x = "Share with chest pain, in 100", y = "Samples")
```

{{% lectures/then %}}
Ways to draw a sample
{{% /lectures/then %}}
{{% /lectures/code %}}

## Enough planning

You hand the doctor one page: the question, a false alarm risk of 5%, power of
80%, a gap of 14 points, 168 men and 168 women,
chosen by chance.

"Good," says the doctor. "Enough planning. We have 303 patients
already. The folder has a column called `target`: the diagnosis. Do the sick and
the healthy differ?"

That is the next chapter, [The Label That
Lied](/lectures/biostatistics/independence/).

[^1]: Hoenig, J. M., & Heisey, D. M. (2001). The abuse of power: the pervasive
    fallacy of power calculations for data analysis. *The American
    Statistician*, 55(1), 19-24. <https://doi.org/10.1198/000313001300339897>
