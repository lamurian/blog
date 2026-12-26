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
sure must we be? How many patients do we need?

The doctor answers with a question about something else. "Think of a court.
Somebody is accused. We take them to be innocent until the evidence is too strong
for that. Tell me what can go wrong."

The court may convict somebody who is innocent, or free somebody who is guilty.
In statistics the presumption of innocence is the null hypothesis,
<span class="lc-nowrap">\(H_0\),</span> and the two mistakes have dull names.

<div class="table-scroll">

| Verdict | Truly innocent (\(H_0\) true) | Truly guilty (\(H_0\) false) |
|:-----------------------|:-----------------------|:-----------------------|
| Convict (reject <span class="lc-nowrap">\(H_0\))</span> | **Type I error**, a false alarm | Correct |
| Acquit (fail to reject) | Correct | **Type II error**, a miss |

</div>

A court says "not guilty", which is not the
same as "innocent". We fail to reject a null hypothesis, and we never prove it.

A court that convicts nobody never jails an innocent and frees every culprit.
Pushing one error down pushes the other up. Only better evidence
lowers both, and in a clinic, better evidence mostly means more patients.

## Six men out of ten

Back to the folder. "I have the impression that we see more men than women here,"
says the doctor. "Is that so?" You are in a hurry, so you draw ten records at
random.

"You are right," you say. "I found 6 men in ten. That is 60%."

The doctor is not impressed. "If men and women came in equal numbers, could ten
records still show six men?" Toss a fair coin ten times and you will not be
amazed to see six heads. The mistake was to read a share of ten records as the
truth about the clinic.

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

So let us assume that nothing is going on, and see what that world produces. The
null hypothesis says that the share of men among such patients, <span class="lc-nowrap">\(P\),</span> is one
half. The alternative says that it is not, in either direction.

We assume that every record has the same chance of being a man, whatever the
other records show. Ten drawn at random from 303 come close enough to that. The
number of men, <span class="lc-nowrap">\(X\),</span> then follows the binomial distribution of the
[second chapter](/lectures/biostatistics/data/). In words: count the ways of
picking which \(k\) of the \(n\) patients are men, and multiply by the chance of
each way.

$$\Pr(X = k) = \binom{n}{k} P^k (1 - P)^{n - k}$$

Exactly six men has a chance of 21%. That is the
wrong number to judge by, because with enough patients *every* exact count is
rare. We ask instead how often chance lands at least as far from five as we did:
six or more, or four or fewer, all added up.

<figure id="fig-ten">
<img src="figures/fig-ten-1.svg" alt="Bar chart of the binomial distribution for 10 patients, peaking at 5 men. Every bar except the one at 5 is filled. The bar at 5 is drawn as an outline only." loading="lazy">
<figcaption>Figure 1: Men among 10 patients, if men and women came in equal numbers. The filled bars are at least as far from 5 as the observed 6. Their total is the p-value.</figcaption>
</figure>

The total is a **p-value** again, as in the shuffling of the last chapter: the
probability of data at least this extreme *if the null hypothesis is true*. Here it is
0.75. In <a href="#fig-ten" class="quarto-xref">Figure 1</a> everything but
the single bar in the middle is at least as extreme as our result. Equal numbers
of men and women would produce something at least this lopsided three times in
four.

`binom.test(6, 10)` does the same sum and adds a 95% confidence interval for the
share of men: from
26% to
88%. We cannot reject the null
hypothesis. Nor have we shown that the shares are equal, since the interval also
allows four men in five.

{{% lectures/code %}}

``` r
dbinom(6, 10, 0.5)
```

    [1] 0.2050781

``` r
at_least_as_far <- c(0:4, 6:10)
sum(dbinom(at_least_as_far, 10, 0.5))
```

    [1] 0.7539063

``` r
library(ggplot2)
world <- data.frame(men = 0:10, prob = dbinom(0:10, 10, 0.5))
world$extreme <- abs(world$men - 5) >= abs(6 - 5)
ggplot(world, aes(men, prob, fill = extreme)) +
  geom_col(colour = "#0f7981") +
  scale_fill_manual(values = c("white", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(breaks = 0:10) +
  labs(x = "Men among 10 patients", y = "Probability")
```

{{% /lectures/code %}}

## The same share, a different surprise

"Suppose," says the doctor, "you had read a hundred records and found sixty men."
The share is the same. Is the surprise?

<figure id="fig-hundred">
<img src="figures/fig-hundred-1.svg" alt="Bar chart of the binomial distribution for 100 patients, a narrow bell centred at 50. Only the small tails at 40 and below and at 60 and above are filled." loading="lazy">
<figcaption>Figure 2: Men among 100 patients, if men and women came in equal numbers. The filled bars are at least as far from 50 as 60 is.</figcaption>
</figure>

The p-value falls from 0.75 to
0.057. A share based on ten patients jumps
around a lot. A share based on a hundred stays much closer to the truth, so the
same 60% now sits out in the tail (<a href="#fig-hundred" class="quarto-xref">Figure 2</a>).

And the whole folder?

It holds 207 men among 303 patients,
68%, with a p-value below one in a billion. The doctor's impression was sound. Ten records were too few to
show it: a guilty party walked free for lack of evidence.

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
  scale_fill_manual(values = c("white", "#8a4b00"),
                    guide = "none") +
  labs(x = "Men among 100 patients", y = "Probability")
```

``` r
binom.test(sum(heart$sex), nrow(heart))$p.value
```

    [1] 1.653929e-10

{{% /lectures/code %}}

## Where to draw the line

A p-value of 0.75 is no surprise, and one in a billion is. Where does surprise
begin? We choose a threshold before we look, the **significance level**
<span class="lc-nowrap">\(\alpha\),</span> and reject \(H_0\) when the p-value is at or below it. It is the risk
of convicting an innocent that we are prepared to run.

Most people choose 0.05. This is a habit. Ronald Fisher suggested it in the 1920s
as a convenient line, and it stuck. Nothing in nature changes between 0.049 and
0.057. For our hundred records, which counts would lead to rejection?

We reject with 39 men or fewer, or
61 or more. Sixty falls one patient short. The real
risk of a false alarm is 3.5%,
below the 5% we allowed, because patients only come whole.

A different question may deserve a different line. If a false alarm would put
patients on a risky treatment, ask for stronger evidence. The price is more
misses.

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

It is tempting to read the p-value of 0.057 as "a 5.7% chance that men and women
come in equal numbers". **It is not the chance that \(H_0\) is true.** We computed
it by *assuming* that \(H_0\) is true, so it cannot also tell us how likely that
assumption is. The chance of seeing this evidence if the accused is innocent is
one thing. The chance that the accused is innocent, given the evidence, is
another.

Invented numbers show the gap. Say researchers test 1,000
claims at the 0.05 line. In 900 nothing is going on, and in 100 there is a real
effect, of which their studies catch 80. How many of their "significant" results are false alarms?

Not 5% but 36%. The answer
depends on how many of the claims were true to begin with, and no p-value knows
that. Nor does a p-value say how large an effect is.

{{% lectures/code %}}

``` r
false_alarms <- 0.05 * 900
found <- 0.80 * 100
false_alarms / (false_alarms + found)
```

    [1] 0.36

{{% /lectures/code %}}

## Two ways to be wrong, on one picture

To talk about misses we must name a world where something does happen. Suppose the true share of men is 0.68,
about what the folder shows, and we plan to read 30 records.

With 30 patients, the observed share follows roughly a bell curve in both worlds.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Two overlapping bell curves, a solid one centred at 0.50 and a dashed one centred at 0.68. Vertical lines at about 0.32 and 0.68 mark the rejection limits. The solid curve's small tails outside the lines are labelled alpha over two. The dashed curve is cut in half by the right line: the left half is labelled beta, the right half power." loading="lazy">
<figcaption>Figure 3: The share of men in 30 patients under two worlds (bell-curve approximation). Outside the vertical lines we reject. Dark teal tails: type I error. Light brown: type II error. Dark brown: power.</figcaption>
</figure>

In <a href="#fig-curves" class="quarto-xref">Figure 3</a>, \(\alpha\) is the part of the solid curve beyond the lines: false
alarms. The part of the dashed curve *between* the lines is <span class="lc-nowrap">\(\beta\),</span> the chance
of a miss. The rest of the dashed curve, <span class="lc-nowrap">\(1 - \beta\),</span> is the **power**: the
chance that the study detects the effect, if the effect is there.

A real and sizeable effect, and our study would find it about
51 times in 100. That is a coin toss with a budget. With
the ten records we started with, the exact binomial power is only
12%.

Move the lines outwards and \(\alpha\) shrinks while \(\beta\) grows. To shrink
both, the curves must overlap less.

{{% lectures/code %}}

``` r
se0 <- sqrt(0.50 * 0.50 / 30) # spread if the share is 0.50
se1 <- sqrt(0.68 * 0.32 / 30) # spread if the share is 0.68
limit <- 0.5 + c(-1, 1) * qnorm(0.975) * se0
share <- seq(0.2, 0.95, 0.001)
two <- data.frame(share, h0 = dnorm(share, 0.5, se0),
                  h1 = dnorm(share, 0.68, se1))
out <- share < limit[1] | share > limit[2]
ggplot(two, aes(share)) +
  geom_area(aes(y = ifelse(out, 0, h1)), fill = "#eadbcc") +
  geom_area(aes(y = ifelse(share > limit[2], h1, 0)),
            fill = "#8a4b00") +
  geom_area(aes(y = ifelse(out, h0, 0)), fill = "#0f7981") +
  geom_line(aes(y = h0), colour = "#0f7981") +
  geom_line(aes(y = h1), colour = "#8a4b00",
            linetype = "dashed") +
  geom_vline(xintercept = limit, linetype = "dotted") +
  annotate("text", x = c(0.26, 0.61, 0.75), y = c(1.1, 0.6, 1.5),
           label = c("alpha/2", "beta", "power"),
           colour = c("black", "black", "white")) +
  annotate("text", x = c(0.40, 0.81), y = c(4.4, 4.4),
           label = c("H0: 0.50", "H1: 0.68")) +
  labs(x = "Share of men among 30 patients", y = "Density")
```

``` r
beta <- diff(pnorm(limit, 0.68, se1))
c(upper_limit = limit[2], beta = beta, power = 1 - beta)
```

    upper_limit        beta       power 
      0.6789194   0.4949259   0.5050741 

{{% /lectures/code %}}

## What moves the power

Four things decide the overlap: how large the effect is, how noisy the
measurement is, where we draw <span class="lc-nowrap">\(\alpha\),</span> and how many patients we have.

Take something measured, the highest heart rate in two groups of patients. Say
the true difference is 10 beats per minute, the standard deviation is 23, as in
the folder, and each group has 50 patients. The
two-sample t-test assumes independent patients, and in each group a roughly
bell-shaped measurement with similar spread. `power.t.test()` gives its power.
We change one thing at a time.

A looser \(\alpha\) buys power with false alarms. Patients are usually the one
thing we control.

<figure id="fig-power">
<img src="figures/fig-power-1.svg" alt="Three rising curves of power against patients per group, from 10 to 200. A difference of 15 passes 80 percent before 40 patients, a difference of 10 near 85, and a difference of 5 is still below 60 percent at 200." loading="lazy">
<figcaption>Figure 4: Power of the two-sample t-test (standard deviation 23, alpha 0.05) by group size, for three true differences in beats per minute. The dotted line is 80%.</figcaption>
</figure>

In <a href="#fig-power" class="quarto-xref">Figure 4</a>, halving the difference from 10 to 5 costs about four times the
patients. At 200 per group, a difference of 5 is still found only
58% of the time.

Divide the difference by the standard deviation and you have a unit-free
**effect size**. Cohen proposed 0.2, 0.5 and 0.8 as small, medium and large. Use
those only when you have nothing better. Better sources are published studies, a
pilot study, or best of all the smallest difference that would change what the
doctor does.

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
ggplot(grid, aes(n, power, colour = factor(delta),
                 linetype = factor(delta))) +
  geom_hline(yintercept = 0.8, linetype = "dotted") +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(
    values = c("#8a4b00", "#0f7981", "#161c26")) +
  labs(x = "Patients in each group", y = "Power",
       colour = "Difference", linetype = "Difference")
```

{{% /lectures/code %}}

## Rehearse the study before running it

"Try it on something real," says the doctor. "The cholesterol can wait. Next year I want to know whether
exercise brings on chest pain more often in our men than in our women." The column
`exang` records that. The folder can serve as a pilot.

In the folder, 23% of women and
37% of men had it. The 95%
interval puts men ahead by 4 to
25 percentage points, and the p-value is
0.014. The test assumes independent patients and enough of
them in each of the four cells; the smallest holds
22. (One record appears twice in the folder,
too little to matter here.) A difference between groups is not proof of a cause.

Now pretend that 23% and 37% are the truth. We can run the new study on the
computer thousands of times before we run it once on people.

With 100 patients of each sex, the study finds the difference
58% of the time. We would miss a real effect about
four times in ten.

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

By custom we ask for 80% power, another habit, and sometimes 90%. Leave `n` out of
`power.prop.test()` and it solves for it.

We need 168 patients *of each sex*, and the rehearsal agrees. For
90% power it takes
224. If the true
gap is only 10 points, not 14, even 80% takes
316 per group. The
pilot's interval allows that easily.

The calculation is for the test without
continuity correction. With it, `prop.test()`'s default, power is a little
lower. If one record in ten may be unusable, recruit
187 rather than 168. And a
calculation belongs to one design and one test. Change either, and redo it.

For the heart rate example, `power.t.test(delta = 10, sd = 23, power = 0.8)` asks
for 85 per group.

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

{{% /lectures/code %}}

## The power you cannot find afterwards

Imagine the study is done and the result is not significant. Somebody asks, "What
was our power?" and feeds the *observed* difference into the formula. It looks
like a new piece of information. For a two-sided z-test, here is what comes out.

The so-called observed power is the p-value written in another way. A result at
exactly 0.05 always has about 50%, and a larger p-value always gives less. "Not
significant, and the power was low" says one thing twice.[^1] After a study,
report the confidence interval: it shows which effects are still possible. Compute
power before, from the effect that would matter.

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

The plan says how many, not which. All the arithmetic above assumes that chance
picked the patients. Pretend the folder is the whole population, where
33% have chest pain in exercise. The easiest
sample is the top of the pile.

Only 16%. Bad luck? Draw 10,000 samples of
100 at random and see where luck can take us.

<figure id="fig-sampling">
<img src="figures/fig-sampling-1.svg" alt="Histogram of sample shares, a bell centred at 0.33 and spreading from about 0.2 to 0.45. A dashed line at 0.16 stands alone to the left of every bar." loading="lazy">
<figcaption>Figure 5: Share with chest pain in exercise in 10,000 random samples of 100 patients from the folder. Solid line: all 303. Dashed line: the first 100 records.</figcaption>
</figure>

The lowest of the 10,000 is 18% (<a href="#fig-sampling" class="quarto-xref">Figure 5</a>).
Whatever put the folder in this order, it was not chance. A larger
helping from the top of a sorted pile is no cure.

A **probability sample** lets chance choose, with known odds for everybody. Here
are three ways to take about 60 patients.

All three fell short of 33% this time. A sample of 60 can miss by ten points or
more. But chance leans to neither side, and we can calculate how far it typically
misses.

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

Which is our folder? Patients who turned up at one hospital and had these tests.
Nobody drew them from a list. It is a **convenience sample**, and
whether its lessons hold for your patients is a matter for judgement that no
formula settles.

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
  labs(x = "Share with chest pain in exercise", y = "Samples")
```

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

## Enough planning

You hand the doctor one page: the question, <span class="lc-nowrap">\(\alpha = 0.05\),</span> power 80%, a gap of
14 points, 168 men and 168 women, chosen by
chance.

"Good," says the doctor. "Enough planning. We have 303 patients already. The
folder has a column called `target`: the diagnosis. Do the sick and the healthy
differ?"

That is the [next chapter](/lectures/biostatistics/independence/).

## Sample size formulas

One idea gives them all. We reject when the estimate is \(z_{1-\alpha/2}\)
standard errors away from the null value. For power <span class="lc-nowrap">\(1 - \beta\),</span> the true effect
must lie a further \(z_{1-\beta}\) standard errors beyond that limit. Standard
errors shrink with <span class="lc-nowrap">\(\sqrt{n}\),</span> so we solve for \(n\) and round up.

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

$$n_1 = \left(1 + \frac{1}{r}\right) \frac{(z_a + z_b)^2 \sigma^2}{\delta^2},
\qquad n_2 = r n_1$$

`R` uses the t distribution, so it asks for a patient or two more.

**One proportion**, \(P_0\) under \(H_0\) and \(P_1\) to detect:

$$n = \frac{\left(z_a \sqrt{P_0 (1 - P_0)} + z_b \sqrt{P_1 (1 - P_1)}
\right)^2}{(P_1 - P_0)^2}$$

For 0.50 against 0.68 this gives 59. Base `R` has no function for it, and the
exact binomial test on 59 patients has power
0.77,
a little under 0.80, again because patients come whole.

**Two proportions.** The standard errors differ under the two hypotheses. With
<span class="lc-nowrap">\(\bar{P} = (P_1 + r P_2) / (1 + r)\),</span> write

$$s_0 = \sqrt{\left(1 + \frac{1}{r}\right) \bar{P} (1 - \bar{P})},
\quad
s_1 = \sqrt{P_1 (1 - P_1) + \frac{P_2 (1 - P_2)}{r}}$$

$$n_1 = \frac{(z_a s_0 + z_b s_1)^2}{(P_1 - P_2)^2},
\qquad n_2 = r n_1$$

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

**Cross-sectional studies** often estimate rather than test. To get a 95%
confidence interval of about \(\pm d\) around a proportion \(P\) or a mean:

$$n = \frac{z_a^2 P (1 - P)}{d^2} \qquad \text{or} \qquad
n = \frac{z_a^2 \sigma^2}{d^2}$$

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

[^1]: Hoenig, J. M., & Heisey, D. M. (2001). The abuse of power: the pervasive
    fallacy of power calculations for data analysis. *The American
    Statistician*, 55(1), 19-24. <https://doi.org/10.1198/000313001300339897>
