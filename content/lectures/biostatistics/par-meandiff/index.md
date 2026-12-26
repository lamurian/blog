---
title: Do the Sick Differ?
description: >-
  Patients with heart disease reach a lower heart rate in an exercise test, but
  two averages always differ. Telling a real gap from a lucky one takes a
  standard error, the t-test and, with more than two groups, analysis of
  variance.
date: 2020-10-15T00:00:00.000Z
weight: 60
tags:
  - r
  - hypothesis
math: true
aliases:
  - /lectures/biostat-ukrida/06-par-meandiff/
  - /lectures/biostat-ukrida/06-par-meandiff/slide/
  - /note/biostat-ukrida/06-par-meandiff/
  - /note/biostat-ukrida/06-par-meandiff/slide/
  - /lectures/biostat-ukrida/07-par-meandiff-2/
  - /lectures/biostat-ukrida/07-par-meandiff-2/slide/
  - /note/biostat-ukrida/07-par-meandiff-2/
  - /note/biostat-ukrida/07-par-meandiff-2/slide/
params:
  kind: lecture
---


The label is repaired, and the doctor has stopped frowning at it. "Now we know who
is sick," the doctor says. "Take the exercise test. Do the sick patients reach a
lower heart rate than the others?"

The column is `thalach`, the highest heart rate each patient reached. Unlike sex
or chest pain, it is a measurement and not a category, so we compare averages
instead of counting.

The 165 patients without disease averaged
158 beats a minute, and the
138 with disease
139. The naive answer is "yes, obviously".

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
heart$group <- factor(heart$disease,
                      labels = c("no disease", "disease"))
aggregate(thalach ~ group, data = heart, FUN = mean)
```

           group  thalach
    1 no disease 158.4667
    2    disease 139.1014

{{% /lectures/code %}}

## Two means always differ

The trouble is that the answer would have been "yes" for almost any split of the
folder. Let us split the patients by something that cannot matter, a coin.

Heads and tails have different averages too. Nobody would publish that coins
change heart rates. So the question is never whether two means differ, but whether
they differ by *more than a coin would manage*.

We can find out what a coin manages. Shuffle the disease labels over the
patients, so that the two groups keep their sizes but mean nothing, take the gap
between their means, and repeat.

Meaningless groups typically differ by around 2.7 beats, and
in these 5,000 tries never by more than 8.8. Our real gap is
19.4.

<figure id="fig-groups">
<img src="figures/fig-groups-1.svg" alt="Two histograms stacked. Patients without disease cluster around 160 beats a minute with a tail towards low values. Patients with disease spread more widely and centre near 140." loading="lazy">
<figcaption>Figure 1: Highest heart rate by diagnosis. The vertical line in each panel is the group mean.</figcaption>
</figure>

The two humps in <a href="#fig-groups" class="quarto-xref">Figure 1</a> overlap a great deal. Plenty of sick patients beat
plenty of healthy ones. The claim is about the averages, not about every person.

{{% lectures/code %}}

``` r
set.seed(1)
coin <- sample(c("heads", "tails"),
               nrow(heart), replace = TRUE)
tapply(heart$thalach, coin, mean)
```

       heads    tails 
    147.7047 151.5260 

``` r
set.seed(1)
gaps <- replicate(5000, {
  fake <- sample(heart$disease)
  diff(tapply(heart$thalach, fake, mean))
})
sd(gaps)
```

    [1] 2.651702

``` r
max(abs(gaps))
```

    [1] 8.805665

``` r
library(ggplot2)
centres <- aggregate(thalach ~ group, data = heart, FUN = mean)
ggplot(heart, aes(thalach, fill = group)) +
  geom_histogram(binwidth = 8, show.legend = FALSE) +
  geom_vline(aes(xintercept = thalach), data = centres) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  facet_wrap(~group, ncol = 1) +
  labs(x = "Highest heart rate (beats a minute)", y = "Patients")
```

{{% /lectures/code %}}

## A gap needs a ruler

Is 19 beats a lot? The number alone cannot say. What makes it large or small is
how much such a number wobbles from sample to sample. That wobble is the **standard error**. For one mean, you
met it in [chapter 2](/lectures/biostatistics/data/):

$$SE = \frac{\sigma}{\sqrt{n}}$$

Every test in this chapter is built the same way: a difference, divided by its
standard error. Start with the smallest case, one group against a fixed number.

The doctor has a working figure. "A patient who gives the test a fair go reaches
150." It is a round number, not a law of physiology. Do patients with disease fall
short of it, on average? Suppose we have time to look at only ten of them, picked
at random. Suppose too that the exercise laboratory knows, from years of testing,
that the standard deviation of such heart rates is <span class="lc-nowrap">\(\sigma = 23\).</span>

Our **null hypothesis** \(H_0\) says the true mean is <span class="lc-nowrap">\(\mu_0 = 150\).</span> The
alternative says it is not. The distance from <span class="lc-nowrap">\(\mu_0\),</span> counted in standard
errors, is

$$z = \frac{\bar{x} - \mu_0}{\sigma / \sqrt{n}}$$

The ten averaged 148.1, only 0.26 standard
errors below 150. If \(H_0\) were true, a gap at least this large, in either
direction, would turn up with probability 0.79. We
fail to reject <span class="lc-nowrap">\(H_0\).</span> That does not show the mean *is* 150. Ten patients are a
blunt instrument.

This **z-test** assumes independent patients, and a mean that follows a normal
curve. It also assumes something we had to invent: that we know <span class="lc-nowrap">\(\sigma\).</span>

{{% lectures/code %}}

``` r
sick <- heart$thalach[heart$disease]
set.seed(1)
ten <- sample(sick, 10)
mean(ten)
```

    [1] 148.1

``` r
z <- (mean(ten) - 150) / (23 / sqrt(10))
c(z = z, p = 2 * pnorm(-abs(z)))
```

             z          p 
    -0.2612316  0.7939139 

{{% /lectures/code %}}

## Not knowing the spread has a price

In real life nobody hands you <span class="lc-nowrap">\(\sigma\).</span> The obvious fix is to use the standard
deviation \(s\) of your own sample and carry on, rejecting whenever the result is
beyond 1.96, as before.

Try it where we know the truth. Draw five values from a normal curve whose mean
really is zero, so that every rejection is a false alarm, and repeat many times.

We wanted false alarms 5 times in 100. Cutting at 1.96 gives them
12 times. With five values, \(s\) is itself a
shaky guess, and now and then it comes out far too small. A small \(s\) at the
bottom of the fraction makes a huge result out of nothing.

So the statistic with \(s\) in it, called <span class="lc-nowrap">\(t\),</span> does not follow the normal curve.
It follows **Student's t-distribution**, which keeps more of its weight in the
tails. Using its cut-off instead (the second number) brings us back to about 5.

$$t = \frac{\bar{x} - \mu_0}{s / \sqrt{n}}$$

The curve has one setting, the **degrees of freedom**, <span class="lc-nowrap">\(\nu\),</span> here <span class="lc-nowrap">\(n - 1\).</span>
It counts the deviations that are free to vary: they always add to zero, so once you know
\(n - 1\) of them, the last is fixed, as we saw in
[chapter 1](/lectures/biostatistics/intro/).
The formula of the curve is [at the end](#the-curve-behind-t).

<figure id="fig-t">
<img src="figures/fig-t-1.svg" alt="Three bell curves centred at zero. The curve with 4 degrees of freedom is lowest in the middle and highest in the tails. With 19 degrees of freedom it almost lies on the normal curve." loading="lazy">
<figcaption>Figure 2: The normal curve (solid) and two t-distributions. Fewer degrees of freedom mean heavier tails.</figcaption>
</figure>

As \(n\) grows, \(s\) settles down and the t-curve in <a href="#fig-t" class="quarto-xref">Figure 2</a> melts into the normal
one. The price of not knowing \(\sigma\) is steep for small samples and nearly
free for large ones.

In `R`, the whole test is one line. We run it on the ten patients, and then on all
of those with disease.

With ten patients, \(p\) = 0.67. With all
138, the mean is 139.1, the 95% confidence interval
runs from 135.3 to
142.9, and 150 lies well outside it.
The values are close to a normal curve (we check below), so the test is on firm
ground.

{{% lectures/code %}}

``` r
set.seed(1)
alarm <- replicate(10000, {
  x <- rnorm(5)
  t <- mean(x) / (sd(x) / sqrt(5))
  c(cut_at_1.96 = abs(t) > 1.96,
    cut_from_t = abs(t) > qt(0.975, df = 4))
})
rowMeans(alarm)
```

    cut_at_1.96  cut_from_t 
         0.1199      0.0461 

``` r
x <- seq(-4, 4, 0.05)
curves <- data.frame(
  x = x,
  density = c(dnorm(x), dt(x, df = 4), dt(x, df = 19)),
  curve = rep(c("normal", "t, 4 df", "t, 19 df"),
              each = length(x))
)
ggplot(curves, aes(x, density, linetype = curve)) +
  geom_line() +
  labs(x = "Value", y = "Density", linetype = NULL)
```

``` r
t.test(ten, mu = 150)$p.value
```

    [1] 0.6689054

``` r
t.test(sick, mu = 150)
```

        One Sample t-test

    data:  sick
    t = -5.6653, df = 137, p-value = 8.307e-08
    alternative hypothesis: true mean is not equal to 150
    95 percent confidence interval:
     135.2974 142.9055
    sample estimates:
    mean of x 
     139.1014 

{{% /lectures/code %}}

## Two groups, two rulers

The doctor's real question has no fixed number in it. It compares two groups, and
both means wobble. The standard error of their *difference* combines both:

$$t = \frac{\bar{x}_1 - \bar{x}_2}{\sqrt{\dfrac{s_1^2}{n_1} + \dfrac{s_2^2}{n_2}}}$$

This is **Welch's t-test**. Its degrees of freedom come from a longer formula that
`R` handles. The older **Student's t-test** assumes that both populations have the
same variance, pools the two into one <span class="lc-nowrap">\(s_p\),</span> and uses \(n_1 + n_2 - 2\) degrees
of freedom.

$$s_p^2 = \frac{(n_1 - 1)s_1^2 + (n_2 - 1)s_2^2}{n_1 + n_2 - 2}$$

What happens when the variances are not the same? Again, make both groups have the
same true mean, so that every "significant" result is a false alarm. Draw 20
values with a standard deviation of 30 and 100 values with one of 10, all from
normal curves.

Student's test cries wolf 28 times in 100 instead
of 5. Welch's stays near 5. Put the wide spread
in the large group and Student errs the other way, far too timid. With two groups
of equal size Student would stay near 5: the harm comes from unequal spreads and
unequal sizes together. When the variances are equal, Welch loses very little. So use Welch unless you have a good
reason not to, and `t.test()` does so by default. There is no need to test the
variances first and choose afterwards.

{{% lectures/code %}}

``` r
set.seed(1)
alarm <- replicate(5000, {
  a <- rnorm(20, sd = 30)   # small group, wide spread
  b <- rnorm(100, sd = 10)  # large group, narrow spread
  c(student = t.test(a, b, var.equal = TRUE)$p.value < 0.05,
    welch = t.test(a, b)$p.value < 0.05)
})
rowMeans(alarm)
```

    student   welch 
      0.277   0.046 

{{% /lectures/code %}}

## Look before you believe

Both tests assume **independent** patients. Our folder holds one patient twice:

A serious analysis would drop the copy. Here that hardly moves the means, so we
keep all 303 rows and our numbers match the other chapters.

They also assume that the values come from a **normal distribution**, or that the
groups are large enough for the means to do so. A Q-Q plot puts the sorted values
against what a normal curve would give. Normal data lie on the line.

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Two panels of points against a straight line. The disease group follows its line closely. The group without disease bends away at both ends, with a longer tail of low values than a normal curve has." loading="lazy">
<figcaption>Figure 3: Normal Q-Q plots of highest heart rate in the two groups.</figcaption>
</figure>

The Shapiro-Wilk test asks how surprising such a sample would be from a normal
population. For the disease group there is no sign of trouble. The group without
disease is clearly *not* normal: a few healthy patients reach surprisingly low
rates, as <a href="#fig-qq" class="quarto-xref">Figure 3</a> shows. With 165 patients in that group, the
central limit theorem makes its *mean* close to normal all the same. We will
check that claim in a moment without any bell curve. And now, finally, the test:

If the two population means were equal, a \(t\) as far from zero as
8 would be next to impossible. We reject that
hypothesis.

{{% lectures/code %}}

``` r
sum(duplicated(heart))
```

    [1] 1

``` r
t.test(thalach ~ group, data = unique(heart))$estimate
```

    mean in group no disease    mean in group disease 
                    158.3780                 139.1014 

``` r
ggplot(heart, aes(sample = thalach, colour = group)) +
  geom_qq(show.legend = FALSE) +
  geom_qq_line(show.legend = FALSE) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  facet_wrap(~group) +
  theme(panel.spacing = unit(2, "lines")) +
  labs(x = "Normal quantiles", y = "Heart rate")
```

``` r
tapply(heart$thalach, heart$group,
       function(x) shapiro.test(x)$p.value)
```

      no disease      disease 
    0.0004197434 0.4253970290 

``` r
welch <- t.test(thalach ~ group, data = heart)
welch
```

        Welch Two Sample t-test

    data:  thalach by group
    t = 7.953, df = 269.9, p-value = 5.019e-14
    alternative hypothesis: true difference in means between group no disease and group disease is not equal to 0
    95 percent confidence interval:
     14.57132 24.15912
    sample estimates:
    mean in group no disease    mean in group disease 
                    158.4667                 139.1014 

{{% /lectures/code %}}

## How big is the gap?

A tiny p-value says the gap is hard to explain by chance. It does not say the gap
matters. For that, report its size and how sure we are of it: patients without
disease reached on average 19.4 beats more,
95% confidence interval 14.6 to
24.2.

To compare with gaps measured in other units, divide by the pooled standard
deviation. This is **Cohen's d**:

$$d = \frac{\bar{x}_1 - \bar{x}_2}{s_p}$$

For its confidence interval, and to check the t-test, we use the **bootstrap**:
draw new groups from our own patients, with replacement, many times, and see how
much the answers move. No normal curve is involved.

The gap is 0.93 standard deviations, interval
0.69 to
1.19. By Cohen's rough guide (0.2 small, 0.5
medium, 0.8 large) that is large. The bootstrap interval for the gap itself, from
14.6 to
24.1, all but repeats Welch's.

One warning for the doctor. The sick patients are also older, on average
56.6 years against
52.5, and heart rate falls with age. The
two groups differ. That does not prove that the disease alone made them differ.

{{% lectures/code %}}

``` r
cohen_d <- function(x, y) {
  sp2 <- ((length(x) - 1) * var(x) + (length(y) - 1) * var(y)) /
    (length(x) + length(y) - 2)
  (mean(x) - mean(y)) / sqrt(sp2)
}
well <- heart$thalach[!heart$disease]
cohen_d(well, sick)
```

    [1] 0.9308878

``` r
set.seed(1)
boot <- replicate(5000, {
  x <- sample(well, replace = TRUE)
  y <- sample(sick, replace = TRUE)
  c(gap = mean(x) - mean(y), d = cohen_d(x, y))
})
apply(boot, 1, quantile, c(0.025, 0.975))
```

               gap         d
    2.5%  14.58418 0.6945626
    97.5% 24.10113 1.1907075

{{% /lectures/code %}}

## The same people, twice

"We had a programme," the doctor says. "Did cholesterol go down?"

Here we need care. The folder has one visit per patient. The course therefore
includes a **simulated** follow-up of 60 patients with high cholesterol. These
later visits never happened. They let us practise on repeated measurements, and
they can prove nothing about any programme.

Each patient has a value at month 0 and at month 6, so each gives us one number:
the change. The **paired t-test** is nothing more than the one-sample test on
those changes, with <span class="lc-nowrap">\(\mu_0 = 0\):</span>

$$t = \frac{\bar{d}}{s_d / \sqrt{n}}$$

<figure id="fig-paired">
<img src="figures/fig-paired-1.svg" alt="Sixty lines joining each patient's two values. Patients differ widely in level, from about 170 to over 400, but most lines slope gently downwards." loading="lazy">
<figcaption>Figure 4: SIMULATED follow-up: cholesterol of 60 patients at month 0 and month 6, one line each. Solid lines fall, dashed lines rise.</figcaption>
</figure>

The test assumes that patients are independent of each other and that the
*changes* are roughly normal. The two values of one patient are anything but
independent, and that is fine.

No sign against normality, and in this simulated group cholesterol fell by
21.3 mg/dL on average, 95% interval
15.3 to
27.4. Now do it wrong, as if month 0 and
month 6 were 120 different people.

Same means, same difference, but now the interval for the fall runs from
6.3 to
36.4, far wider. People
differ a lot from one another, and a two-sample test counts all that as noise. But
a patient who starts high tends to stay high (correlation
0.85), and subtracting each patient
from themselves removes it. That is what pairing buys.

It does not buy a cause. With no comparison group, such a fall in real patients
could also come from diet, medicine, time, or from having picked people because their
cholesterol was high.

{{% lectures/code %}}

``` r
follow <- read.csv("../../data/followup.csv")
change <- follow$chol_6 - follow$chol_0
c(mean = mean(change), sd = sd(change), fell = sum(change < 0))
```

         mean        sd      fell 
    -21.33333  23.48145  51.00000 

``` r
before_after <- data.frame(
  patient = rep(follow$patient, 2),
  month = rep(c(0, 6), each = nrow(follow)),
  chol = c(follow$chol_0, follow$chol_6),
  direction = rep(ifelse(change < 0, "fell", "rose"), 2)
)
ggplot(before_after, aes(month, chol, group = patient)) +
  geom_line(aes(linetype = direction, colour = direction)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = c(0, 6)) +
  labs(x = "Month (simulated)", y = "Cholesterol (mg/dL)")
```

``` r
shapiro.test(change)$p.value
```

    [1] 0.6801742

``` r
t.test(follow$chol_6, follow$chol_0, paired = TRUE)
```

        Paired t-test

    data:  follow$chol_6 and follow$chol_0
    t = -7.0374, df = 59, p-value = 2.339e-09
    alternative hypothesis: true mean difference is not equal to 0
    95 percent confidence interval:
     -27.39924 -15.26743
    sample estimates:
    mean difference 
          -21.33333 

``` r
t.test(follow$chol_6, follow$chol_0)$conf.int
```

    [1] -36.402083  -6.264584
    attr(,"conf.level")
    [1] 0.95

``` r
cor(follow$chol_0, follow$chol_6)
```

    [1] 0.8496504

{{% /lectures/code %}}

## Four kinds of chest pain, six chances to be wrong

The doctor is warming up. "And chest pain? Do the four kinds differ in heart
rate?"

<figure id="fig-pain">
<img src="figures/fig-pain-1.svg" alt="Four horizontal box plots. The asymptomatic group sits clearly lower, around 140 beats a minute. The other three overlap heavily, around 155 to 165." loading="lazy">
<figcaption>Figure 5: Highest heart rate by kind of chest pain.</figcaption>
</figure>

The obvious move is a t-test for every pair. Four groups give
6 pairs. Each test raises a false alarm 5 times in 100, and here
are six of them. How often does at least one of the six go off when nothing is
there? Shuffle the chest-pain labels, so that nothing *is* there, and see.

About 20 times in 100, not 5. (Six *independent*
tests would give <span class="lc-nowrap">\(1 - 0.95^6\),</span> or 26 in 100. Ours share
groups, so they tend to misfire together.) With more groups it gets worse. Make
enough comparisons and a "discovery" is all but certain to turn up.

{{% lectures/code %}}

``` r
heart$pain <- factor(heart$cp, levels = 0:3, labels = c(
  "asymptomatic", "atypical angina",
  "non-anginal pain", "typical angina"))
aggregate(thalach ~ pain, data = heart, FUN = function(x)
  round(c(n = length(x), mean = mean(x), sd = sd(x)), 1))
```

                  pain thalach.n thalach.mean thalach.sd
    1     asymptomatic     143.0        140.5       23.0
    2  atypical angina      50.0        162.4       19.0
    3 non-anginal pain      87.0        155.6       19.3
    4   typical angina      23.0        156.0       20.9

``` r
ggplot(heart, aes(thalach, pain)) +
  geom_boxplot() +
  labs(x = "Highest heart rate (beats a minute)", y = NULL)
```

``` r
set.seed(1)
any_alarm <- replicate(5000, {
  fake <- sample(heart$pain)
  p <- pairwise.t.test(heart$thalach, fake,
    p.adjust.method = "none", pool.sd = FALSE)$p.value
  any(p < 0.05, na.rm = TRUE)
})
mean(any_alarm)
```

    [1] 0.1982

{{% /lectures/code %}}

## One question instead of six

So ask one question: *are all four population means equal?* The idea is to compare
two kinds of spread. How far are the group means from the overall mean? And how far
are patients from the mean of their own group? If the groups are all alike, their
means should scatter no more than ordinary patient noise would produce.

This is **analysis of variance**, ANOVA. With \(k\) groups and \(N\) patients:

$$F = \frac{\sum_{j} n_j (\bar{x}_j - \bar{x})^2 \,/\, (k-1)}{\sum_{j} \sum_{i} (x_{ij} - \bar{x}_j)^2 \,/\, (N-k)}$$

The top is the variance *between* groups, the bottom the variance *within* them.
We can compute it by hand:

An \(F\) near 1 is what noise gives. Ours is 17.8. `R`
does the same sum and looks up the F-distribution:

ANOVA assumes independent patients, residuals (each patient minus their group
mean) from a normal distribution, and one common variance. The group standard
deviations above run from 19
to 23, which is close enough.
For the residuals, plot:

<figure id="fig-residuals">
<img src="figures/fig-residuals-1.svg" alt="Points following a straight line through the middle and falling below it at both ends. The lowest residuals reach about 70 below zero, the highest only about 45 above." loading="lazy">
<figcaption>Figure 6: Normal Q-Q plot of the ANOVA residuals.</figcaption>
</figure>

The residuals in <a href="#fig-residuals" class="quarto-xref">Figure 6</a> lean to one side: they reach much further below
zero than above it. A Shapiro-Wilk test agrees
(\(p\) = 0.0014). The assumption does not
hold exactly. So we ask two other witnesses: Welch's version of ANOVA, which drops
the equal variances, and the shuffled labels, which need no bell curve.

Welch's \(F\) is much like ours, and these 2,000 shuffles never produced more than
7.9. All three say the same: the four means are not all
equal. How much of
the variation kind of pain accounts for is worked out
[at the end](#how-much-of-the-variation).

{{% lectures/code %}}

``` r
means <- tapply(heart$thalach, heart$pain, mean)
n <- table(heart$pain)
between <- sum(n * (means - mean(heart$thalach))^2) / (4 - 1)
within <- sum((heart$thalach - means[heart$pain])^2) / (303 - 4)
c(between = between, within = within, F = between / within)
```

       between     within          F 
    8009.94230  449.54310   17.81796 

``` r
fit <- aov(thalach ~ pain, data = heart)
summary(fit)
```

                 Df Sum Sq Mean Sq F value   Pr(>F)    
    pain          3  24030    8010   17.82 1.15e-10 ***
    Residuals   299 134413     450                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
ggplot(data.frame(residual = resid(fit)),
       aes(sample = residual)) +
  geom_qq() +
  geom_qq_line() +
  labs(x = "Normal quantiles", y = "Residual")
```

``` r
oneway.test(thalach ~ pain, data = heart)
```

        One-way analysis of means (not assuming equal variances)

    data:  thalach and pain
    F = 17.691, num df = 3.000, denom df = 83.798, p-value = 5.519e-09

``` r
set.seed(1)
shuffled <- replicate(2000, oneway.test(thalach ~ sample(pain),
  data = heart, var.equal = TRUE)$statistic)
max(shuffled)
```

    [1] 7.881763

{{% /lectures/code %}}

## Which ones, then?

"Not all equal" is a dull thing to report. **Tukey's honestly significant
difference** compares every pair while holding the chance of *any* false alarm in
the whole family at 5%. With unequal group sizes like ours, `R` uses an
adjustment (Tukey-Kramer) that keeps the chance at 5% or a little under. The
method shares ANOVA's assumptions.

<figure id="fig-tukey">
<img src="figures/fig-tukey-1.svg" alt="Six horizontal intervals. The three comparisons with the asymptomatic group lie entirely to the right of zero. The other three cross zero." loading="lazy">
<figcaption>Figure 7: Tukey’s 95% family-wise intervals for the six differences in mean heart rate. An interval that crosses the dashed line includes no difference.</figcaption>
</figure>

The patients without symptoms reach a lower rate than each of the other three, by
about 15 to 22
beats. Among the three with some chest pain we cannot tell the means apart. Their
intervals are wide enough to hold differences that would matter, so this is "not
shown", not "the same". In this folder
104 of the 143 asymptomatic
patients have heart disease, which surprises people who expect disease to hurt.

{{% lectures/code %}}

``` r
tukey <- as.data.frame(TukeyHSD(fit)$pain)
tukey$pair <- rownames(tukey)
ggplot(tukey, aes(diff, pair, xmin = lwr, xmax = upr)) +
  geom_pointrange() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(x = "Difference in mean heart rate", y = NULL)
```

{{% /lectures/code %}}

## Two questions at once

"Is the gap the same in women and men?" Now there are two factors, disease and
sex, and the question is about their **interaction**: does the effect of one
depend on the other?

<figure id="fig-interaction">
<img src="figures/fig-interaction-1.svg" alt="Two lines falling from no disease to disease. The line for men starts higher and ends lower than the line for women, so it is steeper." loading="lazy">
<figcaption>Figure 8: Mean highest heart rate, with 95% confidence intervals, by sex and diagnosis.</figcaption>
</figure>

The lines in <a href="#fig-interaction" class="quarto-xref">Figure 8</a> are not parallel. Is that more than noise?

Look at the two tables first. The rows for `group` and `gender` change when we
swap their order. The four cells have very unequal sizes, so sex and disease
overlap, and `aov` gives each term only what the terms *before* it have not
explained. With unbalanced data, say which order you used, and why.

The interaction row comes last in both, and stays put. The gap between sick and
healthy is larger in men, by 11.9 beats, but the
interval, 0.8 to
23, reaches almost to zero. With only
24 sick women, this is a lead to follow and
not a finding to announce. The assumptions are those of one-way ANOVA, and the
spreads in the four cells are similar
(18 to
23).

{{% lectures/code %}}

``` r
heart$gender <- factor(heart$sex, levels = 0:1,
                       labels = c("female", "male"))
ci <- function(y) {
  half <- qt(0.975, length(y) - 1) * sd(y) / sqrt(length(y))
  data.frame(y = mean(y), ymin = mean(y) - half,
             ymax = mean(y) + half)
}
ggplot(heart, aes(group, thalach, colour = gender,
                  linetype = gender, group = gender)) +
  stat_summary(fun.data = ci, position = position_dodge(0.15)) +
  stat_summary(fun = mean, geom = "line",
               position = position_dodge(0.15)) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = NULL, y = "Mean heart rate", colour = NULL,
       linetype = NULL)
```

``` r
table(heart$gender, heart$group)
```

            
             no disease disease
      female         72      24
      male           93     114

``` r
summary(aov(thalach ~ group * gender, data = heart))
```

                  Df Sum Sq Mean Sq F value   Pr(>F)    
    group          1  28182   28182  66.127 1.14e-14 ***
    gender         1    954     954   2.238   0.1357    
    group:gender   1   1883    1883   4.417   0.0364 *  
    Residuals    299 127425     426                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
summary(aov(thalach ~ gender * group, data = heart))
```

                  Df Sum Sq Mean Sq F value   Pr(>F)    
    gender         1    307     307   0.720   0.3967    
    group          1  28828   28828  67.645 6.06e-15 ***
    gender:group   1   1883    1883   4.417   0.0364 *  
    Residuals    299 127425     426                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
both <- lm(thalach ~ group * gender, data = heart)
confint(both)[4, ]
```

          2.5 %      97.5 % 
    -23.0203836  -0.7568283 

{{% /lectures/code %}}

## Three visits

The simulated follow-up also has a month 3. Three measurements of the same people
call for **repeated measures ANOVA**, the paired test grown up. We first stack the
data, one row per visit, then tell `aov` that visits belong to patients with
`Error(patient)`.

The differences between patients go into their own layer and no longer drown the
month. One new assumption appears, **sphericity**: the changes between every two
visits should vary equally. Mauchly's test checks it, and the Greenhouse-Geisser
correction (`G-G Pr` below) repairs the p-value when it fails.

Sphericity fails here, so we read the corrected value. It is larger than the
uncorrected one and still tiny. The residuals show no sign against normality. In
the simulated patients, mean cholesterol was not the same at all three visits.

{{% lectures/code %}}

``` r
long <- data.frame(
  patient = factor(rep(follow$patient, 3)),
  month = factor(rep(c(0, 3, 6), each = nrow(follow))),
  chol = c(follow$chol_0, follow$chol_3, follow$chol_6))
tapply(long$chol, long$month, mean)
```

           0        3        6 
    285.1333 275.3667 263.8000 

``` r
fit_rm <- aov(chol ~ month + Error(patient), data = long)
summary(fit_rm)
```

    Error: patient
              Df Sum Sq Mean Sq F value Pr(>F)
    Residuals 59 288605    4892               

    Error: Within
               Df Sum Sq Mean Sq F value   Pr(>F)    
    month       2  13686    6843   21.41 1.17e-08 ***
    Residuals 118  37712     320                     
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
wide <- lm(cbind(chol_0, chol_3, chol_6) ~ 1, data = follow)
mauchly.test(wide, X = ~1)$p.value
```

    [1] 0.0002613805

``` r
corrected <- anova(wide, X = ~1, test = "Spherical")
unlist(corrected[1, c("Pr(>F)", "G-G Pr")])
```

          Pr(>F)       G-G Pr 
    1.165542e-08 2.248276e-07 

``` r
additive <- lm(chol ~ patient + month, data = long)
shapiro.test(resid(additive))$p.value
```

    [1] 0.5604885

{{% /lectures/code %}}

## What we tell the doctor

> Patients with heart disease reached on average
> 19 beats a minute less than those without
> (95% interval 15 to 24), a
> large gap, though they were also older. Of the four kinds of chest pain, the
> patients without symptoms stand apart. The gap may be wider in men; we are not
> sure. In the *simulated* follow-up, cholesterol fell, which says nothing about
> any real programme.

The doctor seems pleased, and slides another column across the desk. "Good. Now do
the same with `oldpeak`."

<figure id="fig-oldpeak">
<img src="figures/fig-oldpeak-1.svg" alt="A histogram with a tall first bar at and near zero, well over a third of all patients, then falling away in a long tail that reaches beyond 6 mm." loading="lazy">
<figcaption>Figure 9: ST depression (oldpeak) in all 303 patients.</figcaption>
</figure>

Every test here leaned on a bell curve, and `oldpeak` does not look like one.
About a third of the patients, 99 of them, sit at exactly
zero, and the rest trail off to one side. A
mean and a standard deviation describe it poorly. What we do then is the subject
of [When the Bell Curve Breaks](/lectures/biostatistics/nonpar-meandiff/).

{{% lectures/code %}}

``` r
ggplot(heart, aes(oldpeak)) +
  geom_histogram(binwidth = 0.25, boundary = 0) +
  labs(x = "ST depression (mm)", y = "Patients")
```

{{% /lectures/code %}}

## The curve behind t

This section and the next are for the curious. The density of Student's t-distribution with
\(\nu\) degrees of freedom is

$$f(t) = \frac{\Gamma\left(\frac{\nu+1}{2}\right)}{\sqrt{\nu\pi}\;\Gamma\left(\frac{\nu}{2}\right)} \left(1 + \frac{t^2}{\nu}\right)^{-(\nu+1)/2}$$

## How much of the variation?

An F-test says *whether*, not *how much*. There is **eta squared**, the share of all
the variation that the factor accounts for:

$$\eta^2 = \frac{SS_{effect}}{SS_{total}}$$

Kind of chest pain accounts for about 15% of the
variation in heart rate, bootstrap interval 9%
to 24%. The rest is between patients who
report the same kind of pain. With repeated measures we use **partial** eta
squared, which leaves the differences between patients out of the total:

The month accounts for 27% of what is left
once each patient's own level is set aside. The two kinds of eta squared have
different bottoms, so do not rank one against the other.

{{% lectures/code %}}

``` r
ss <- anova(fit)[["Sum Sq"]]
ss[1] / sum(ss)
```

    [1] 0.1516621

``` r
set.seed(1)
eta <- replicate(2000, {
  i <- sample(nrow(heart), replace = TRUE)
  ss <- anova(lm(thalach ~ pain, data = heart[i, ]))[["Sum Sq"]]
  ss[1] / sum(ss)
})
quantile(eta, c(0.025, 0.975))
```

          2.5%      97.5% 
    0.08964702 0.23986239 

``` r
ss_month <- summary(fit_rm)[[2]][[1]][["Sum Sq"]]
ss_month[1] / sum(ss_month)
```

    [1] 0.2662732

{{% /lectures/code %}}
