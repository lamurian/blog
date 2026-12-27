---
title: Do the Sick Differ?
description: >-
  Patients with heart disease reach a lower heart rate in an exercise test, but
  two averages always differ. Telling a real gap from a lucky one means
  measuring it against how much averages wobble, with the t-test and, for more
  than two groups, analysis of variance.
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
is sick," the doctor says. "Do the sick patients reach a lower heart rate in the
exercise test?"

The highest heart rate each patient reached is a measurement, not a category, so we compare averages. The 165 patients without heart disease averaged
158 beats a minute, and the
138 with disease
139. The naive answer is "yes,
obviously".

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

## A coin splits patients too

Yet almost any split of the folder gives two different averages. Split the
patients by something that cannot matter, a coin toss.

Heads averaged 147.7 beats a minute,
tails 151.5. Coins do not change
hearts. The question is whether our gap is larger than *what a coin would
manage*.

So write each patient's heart rate on a card, shuffle, and deal two piles as
large as our two groups, 5,000 times over.

<figure id="fig-shuffle">
<img src="figures/fig-shuffle-1.svg" alt="Histogram of 5,000 gaps from shuffled groups, piled around zero and reaching no further than about 9 beats a minute either way. A dashed line marks the real gap of 19.4, far to the right of every bar." loading="lazy">
<figcaption>Figure 1: Shuffling alone never comes near our gap.</figcaption>
</figure>

In <a href="#fig-shuffle" class="quarto-xref">Figure 1</a>, a meaningless gap is typically about 2.7
beats, and none is wider than 8.8. Ours is
19.4.

{{% lectures/takeaway %}}

The question is not whether two averages differ, but whether they differ by more
than luck would make them.

{{% /lectures/takeaway %}}
<figure id="fig-groups">
<img src="figures/fig-groups-1.svg" alt="Two histograms, one above the other. Patients without heart disease cluster around 160 beats a minute with a tail towards low values. Patients with disease spread more widely and centre near 140." loading="lazy">
<figcaption>Figure 2: The groups overlap, but their averages (upright lines) differ.</figcaption>
</figure>

Yet <a href="#fig-groups" class="quarto-xref">Figure 2</a> shows plenty of sick patients above healthy ones. The claim is
about averages, not every person.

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
real <- -diff(tapply(heart$thalach, heart$group, mean))[[1]]
ggplot(data.frame(gap = -gaps), aes(gap)) +
  geom_histogram(binwidth = 1) +
  geom_vline(xintercept = real, linetype = "dashed",
             linewidth = 0.8) +
  annotate("text", x = real - 0.8, y = Inf, label = "our gap",
           hjust = 1, vjust = 1.5) +
  labs(x = "Gap in average heart rate (beats)", y = "Shuffles")
```

``` r
centres <- aggregate(thalach ~ group, data = heart, FUN = mean)
kinds <- as_labeller(c("no disease" = "No heart disease",
                       "disease" = "Heart disease"))
ggplot(heart, aes(thalach, fill = group)) +
  geom_histogram(binwidth = 8, show.legend = FALSE) +
  geom_vline(aes(xintercept = thalach), data = centres,
             linewidth = 0.8) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  facet_wrap(~group, ncol = 1, labeller = kinds) +
  labs(x = "Highest heart rate (beats a minute)", y = "Patients")
```

{{% /lectures/code %}}

## A gap needs a ruler

Is 19 beats a lot? A kitchen scale that jitters by one gram can show a
difference of 19 grams; one that jitters by 50 cannot. A gap is large or small
compared with how much it wobbles anyway.

That wobble is the **standard error**: how far an average moves from one sample
of patients to the next. It is the standard deviation, the typical distance of a
patient from the average, divided by the square root of the number of patients
([What Counts as Unusual?](/lectures/biostatistics/data/)). Every test here is a
difference divided by its standard error.

Start small. "A patient who gives the test a fair go reaches 150," says the
doctor: a round number, not a law of physiology. Do the sick fall short of it on
average? Suppose we have time for only ten of them, drawn at random, and that the
laboratory knows their standard deviation is 23 beats. We assume at first that
their true average is 150: the **null hypothesis**.

{{% lectures/walkthrough id="1" %}}
Do ten sick patients fall short of 150?
<!--slot-->

1.  Average their ten heart rates.

    1,481 / 10 = 148.1

2.  Find how much an average of ten wobbles.

    23 / √10 = 7.3

3.  Measure the distance from 150 in wobbles.

    (148.1 − 150) / 7.3 = −0.26

{{% lectures/result %}}

Only a quarter of a standard error below 150. If the true average were 150, a
result at least this far off, on either side, would turn up about
79 times in 100
(p = 0.79).

{{% /lectures/result %}}
{{% lectures/formula %}}

$$z = \frac{\bar{x} - \mu_0}{\sigma / \sqrt{n}}$$

\(\bar{x}\) is the average of the sample, \(n\) its size, \(\sigma\) the known
standard deviation, and \(\mu_0\) the value in the null hypothesis
<span class="lc-nowrap">\(H_0: \mu = \mu_0\),</span> here 150. The alternative says the true average is not
<span class="lc-nowrap">\(\mu_0\).</span> This is the **z-test**.

{{% /lectures/formula %}}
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
{{% /lectures/walkthrough %}}

That share, the **p-value**, is large, so we cannot reject the null
hypothesis, nor have we shown that the average *is* 150: ten patients are a blunt
instrument. The test assumes patients who do not influence one another, an average
that behaves like a bell curve, and a known 23.

## Guessing the spread has a price

In real life nobody hands you the 23. The obvious fix is to use your own sample's standard
deviation instead. By habit, a result counts as real
beyond 1.96 standard errors, a line that luck crosses 5 times in 100 on a bell
curve. Crossing it when nothing is going on is a
[false alarm](/lectures/biostatistics/power/).

So let the computer make up 10,000 little studies of five values each, with
nothing going on. The line at 1.96 raises 12 false alarms in 100,
not 5. Five values give a rough idea of the spread. Sometimes it comes out far
too small, and a small number at the bottom of a fraction makes a huge
result.

So a gap divided by a *guessed* standard error, now called **t**, follows
**Student's t-distribution**, in which extreme results are more common. Move the
line out to 2.78 standard errors, and false alarms drop back
to about 5 in 100.

<figure id="fig-t">
<img src="figures/fig-t-1.svg" alt="Three bell-shaped curves centred at zero. The curve for 5 values is lowest in the middle and highest in the tails. The curve for 20 values almost lies on the bell curve." loading="lazy">
<figcaption>Figure 3: Fewer values, heavier tails.</figcaption>
</figure>

The more patients, the closer the curve in <a href="#fig-t" class="quarto-xref">Figure 3</a> comes to the bell curve. Judging
a gap this way is the **t-test**. All 138 sick patients average
139.1, with plausible values from
135.3 to
142.9 (a 95% confidence interval): they
do fall short of 150.

{{% lectures/deeper %}}
The t-test written out, and the curve behind it
<!--slot-->

With our ten patients and their own spread, the p-value is
0.67: still no case. With all of them, a
sample this far from 150 would turn up less than once in a million times if the
true average were 150. The test asks for independent patients and values close to
a bell curve, which the sick group has.

With the sample's own standard deviation \(s\) in place of <span class="lc-nowrap">\(\sigma\),</span> the
distance from \(\mu_0\) is

$$t = \frac{\bar{x} - \mu_0}{s / \sqrt{n}}$$

The t-curve has one setting, the **degrees of freedom** <span class="lc-nowrap">\(\nu\),</span> here <span class="lc-nowrap">\(n - 1\).</span>
It counts the deviations that are free to vary. They always add to zero, so once
you know \(n - 1\) of them, the last is fixed, as we saw in
[Meet the Patients](/lectures/biostatistics/intro/).

The density of Student's t-distribution is

$$f(t) = C \left(1 + \frac{t^2}{\nu}\right)^{-(\nu+1)/2}$$

The constant \(C\) makes the area under the curve equal to one:

$$C = \frac{\Gamma\left(\frac{\nu+1}{2}\right)}{\sqrt{\nu\pi}\;\Gamma\left(\frac{\nu}{2}\right)}$$

{{% /lectures/deeper %}}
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
names3 <- c("Bell curve", "t, 5 values", "t, 20 values")
curves <- data.frame(
  x = x,
  density = c(dnorm(x), dt(x, df = 4), dt(x, df = 19)),
  curve = factor(rep(names3, each = length(x)), levels = names3)
)
ggplot(curves, aes(x, density, linetype = curve,
                   colour = curve)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c("#161c26", "#8a4b00",
                                 "#0f7981")) +
  labs(x = "Standard errors from zero", y = "How common",
       linetype = NULL, colour = NULL) +
  theme(axis.text.y = element_blank())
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

## Two averages, two wobbles

Two groups mean two wobbling averages, and the ruler for the gap must combine
both.

{{% lectures/walkthrough id="2" %}}
How many standard errors wide is the gap?
<!--slot-->

1.  Take the gap between the averages.

    158.5 − 139.1 = 19.4

2.  Find each average's wobble: standard deviation over the square root of the
    number of patients.

    Without: 19.2 / √165 = 1.49

    With: 22.6 / √138 = 1.92

3.  Combine them: square each, add, take the square root.

    √(1.49² + 1.92²) = 2.43

4.  Divide the gap by this ruler.

    19.4 / 2.43 = 8.0

{{% lectures/result %}}

The gap is about 8 standard errors wide. This recipe is
**Welch's t-test**.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$t = \frac{\bar{x}_1 - \bar{x}_2}{\sqrt{\dfrac{s_1^2}{n_1} + \dfrac{s_2^2}{n_2}}}$$

\(\bar{x}\) is an average, \(s\) a standard deviation and \(n\) a number of
patients, each with the number of its group. The degrees of freedom come from a
longer formula that the software handles. Here \(t\) =
7.95 with 269.9 degrees of
freedom.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
well <- heart$thalach[!heart$disease]
gap <- mean(well) - mean(sick)
se <- sqrt(var(well) / length(well) + var(sick) / length(sick))
c(gap = gap, se = se, ratio = gap / se)
```

          gap        se     ratio 
    19.365217  2.434946  7.953039 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

An older version, **Student's t-test**, can mislead badly when the two groups are
spread differently, so we use Welch's.

## How big is the gap?

With no real difference, a gap this wide would turn up less than once in a
billion times, so we reject "no difference". The test assumes independent
patients and averages that behave like bell curves; the box below checks. A tiny
p-value only says that luck is a poor explanation, not that the gap matters.

{{% lectures/keynumber %}}
19
<!--slot-->

beats a minute: how far the average highest heart rate of patients with disease
lies below that of patients without. Plausible values run from
15 to 24 (95% confidence
interval).

{{% /lectures/keynumber %}}

Counted against how much patients differ, that is
0.93
standard deviations: **Cohen's d**, large by his rough guide (0.2 small, 0.5
medium, 0.8 large).

One warning for the doctor. The sick patients are also older,
56.6 years on average against
52.5, and heart rate falls with age. The
groups differ, but that does not prove that the disease alone made them differ.

{{% lectures/deeper %}}
Checking the two-group test
<!--slot-->

**Independent patients.** Our folder holds one patient twice. A serious analysis
would drop the copy. Here that hardly moves the averages, so we keep all
303 rows and our numbers match the other chapters.

**Bell curves.** Both tests assume that the values come from a normal
distribution, or that the groups are large enough for their averages to. A Q-Q
plot puts the sorted values against what a normal curve would give. Normal data
lie on the line.

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Two panels of points against a straight line. The disease group follows its line closely. The group without disease bends away at both ends, with a longer tail of low values than a bell curve has." loading="lazy">
<figcaption>Figure 4: The sick group follows a bell curve closely; the other does not.</figcaption>
</figure>

The Shapiro-Wilk test asks how surprising such a sample would be from a normal
population. For the disease group there is no sign of trouble
(p = 0.43). The group without disease is
clearly *not* normal (p = 0.0004): a few
healthy patients reach surprisingly low rates, as <a href="#fig-qq" class="quarto-xref">Figure 4</a> shows. With
165 patients in that group, the central limit theorem makes its
*average* close to normal all the same, and resampling our own patients, below,
needs no bell curve.

**Welch or Student.** When spreads are equal, Welch's test loses very little.
Student's test pools the two variances into one, <span class="lc-nowrap">\(s_p^2\),</span>
and uses \(n_1 + n_2 - 2\) degrees of freedom:

$$s_p^2 = \frac{(n_1 - 1)s_1^2 + (n_2 - 1)s_2^2}{n_1 + n_2 - 2}$$

Software uses Welch's test unless told otherwise. A made-up example shows why.
Both groups have the same true average, so every "significant" result is a false
alarm. A group of 20 has a standard deviation of
30, and a group of 100 one of 10, all from normal curves.

Student's raises 28 false alarms in 100, Welch's
5. Put the wide spread in the large group and
Student errs the other way, far too timid. With two groups of equal size it would
stay near 5: the harm comes from unequal spreads and unequal sizes together. There
is no need to test the variances first and choose afterwards.

**Cohen's d and the bootstrap.** The pooled standard deviation \(s_p\) is the
yardstick:

$$d = \frac{\bar{x}_1 - \bar{x}_2}{s_p}$$

Its confidence interval comes from the **bootstrap**: draw new groups from our
own patients, with replacement, 5,000 times, and see how much the answers move.
The interval for d runs from 0.69 to
1.19. The bootstrap interval for the gap
itself, 14.6 to
24.1 beats, all but repeats Welch's.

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
  facet_wrap(~group, labeller = kinds) +
  theme(panel.spacing = unit(1.5, "lines")) +
  labs(x = "Where a bell curve puts them", y = "Heart rate")
```

``` r
tapply(heart$thalach, heart$group,
       function(x) shapiro.test(x)$p.value)
```

      no disease      disease 
    0.0004197434 0.4253970290 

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
{{% /lectures/deeper %}}
{{% lectures/code %}}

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

{{% lectures/then %}}
Checking the two-group test
{{% /lectures/then %}}
{{% /lectures/code %}}

## The same people, twice

"We had a programme," the doctor says. "Did cholesterol go down?"

The folder has one visit per patient, so the course adds a **simulated** follow-up
of 60 patients with high cholesterol. These visits never happened. They are for practice and prove
nothing about any programme. The trick is to compare every patient with themselves, as you weigh yourself before and after
a holiday, not against a stranger.

<figure id="fig-paired">
<img src="figures/fig-paired-1.svg" alt="Sixty lines joining each patient's cholesterol at month 0 and month 6. Patients differ widely in level, from about 170 to over 400, but most lines slope gently downwards. The few that rise are dashed." loading="lazy">
<figcaption>Figure 5: SIMULATED follow-up, one line a patient. Most fall.</figcaption>
</figure>

Each patient in <a href="#fig-paired" class="quarto-xref">Figure 5</a> gives one number, the change. Cholesterol fell by
21.3 mg/dL on average. Testing those changes against zero is
the **paired t-test**. It assumes independent patients and roughly bell-shaped changes. Now do it
wrong, as if month 0 and month 6 were 120
different people.

{{% lectures/table %}}
<div class="table-scroll">

| Comparison                   | Fall | 95% interval |
|:-----------------------------|-----:|-------------:|
| Each patient with themselves | 21.3 | 15.3 to 27.4 |
| As two groups (wrong)        | 21.3 |  6.3 to 36.4 |

</div>
<!--slot-->
Simulated data, fall in mg/dL. Forgetting who is who widens the interval.
{{% /lectures/table %}}

A patient who starts high tends to stay high. A two-group test counts such
differences between people as noise, and pairing subtracts them away.

It does not buy a cause. With no comparison group, such a fall in real patients
could also come from diet, medicine, time, or from having picked people because
their cholesterol was high.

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
  scale_x_continuous(breaks = c(0, 6),
                     labels = c("month 0", "month 6"),
                     expand = expansion(mult = 0.08)) +
  labs(x = "Simulated visits", y = "Cholesterol (mg/dL)",
       linetype = NULL, colour = NULL)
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

## Four kinds of chest pain

"And chest pain? Do the four kinds differ?" *Angina* is the pain of a heart that gets too little blood. It can be *typical*, or *atypical* and only partly like that. Other pain is *non-anginal*, not
from the heart by the sound of it, and some patients report no symptoms at all.

{{% lectures/table %}}
<div class="table-scroll">

| Chest pain       | Patients | Average | Standard deviation |
|:-----------------|---------:|--------:|-------------------:|
| No symptoms      |      143 |   140.5 |               23.0 |
| Atypical angina  |       50 |   162.4 |               19.0 |
| Non-anginal pain |       87 |   155.6 |               19.3 |
| Typical angina   |       23 |   156.0 |               20.9 |

</div>
<!--slot-->
Highest heart rate, in beats a minute.
{{% /lectures/table %}}

The obvious move is a t-test for every pair, 6 in all. But picture
six smoke alarms in a house, each going off by mistake 5 nights in 100. How often
does at least one wake you? Shuffle the chest-pain labels, so that nothing *is*
there.
At least one of the six then claims a difference about
20 times in 100, not 5.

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

So ask one question: are all four true averages the same? If they were, the group
averages would scatter no more than the differences between patients would
make them.

<figure id="fig-pain">
<img src="figures/fig-pain-1.svg" alt="Four rows of dots, one row for each kind of chest pain. The bar for patients without symptoms stands left of the dashed overall line, near 140 beats a minute. The other three bars stand to its right, between 155 and 163, and their dots overlap heavily." loading="lazy">
<figcaption>Figure 6: Dots are patients, bars group averages, the dashed line everybody’s.</figcaption>
</figure>

**Analysis of variance**, or **ANOVA**, divides the spread *between* the group
averages by the spread *within* the groups, and calls the result **F**. When
nothing is going on, F is typically about 1. Ours is 17.8. Were all four true averages equal,
differences this large would turn up less than once in a billion times. So they
are not all equal.

ANOVA assumes independent patients, similar spreads in the groups, and
bell-shaped leftovers after each group's average is taken away. The leftovers are
a little lopsided, but two methods that need less agree. The differences are
clear but modest: kind of pain accounts for about
15% of the
variation in heart rate.

{{% lectures/deeper %}}
The arithmetic of ANOVA, its checks, and how much it explains
<!--slot-->

With \(k\) groups and \(N\) patients, the top of F is the variance *between*
groups and the bottom the variance *within* them:

$$MS_{between} = \frac{\sum_{j} n_j (\bar{x}_j - \bar{x})^2}{k-1}$$

$$MS_{within} = \frac{\sum_{j} \sum_{i} (x_{ij} - \bar{x}_j)^2}{N-k}$$

$$F = \frac{MS_{between}}{MS_{within}}$$

{{% lectures/table %}}
<div class="table-scroll">

| Groups  | Sum of squares |  df | Variance |
|:--------|---------------:|----:|---------:|
| Between |         24,030 |   3 |    8,010 |
| Within  |        134,413 | 299 |      450 |

</div>
<!--slot-->
The ANOVA table, df meaning degrees of freedom. Dividing the variances gives F.
{{% /lectures/table %}}

Six *independent* tests at 5 in 100 each would raise at least one false alarm
26 times in 100. Ours share groups, so they tend to
misfire together.

The **residuals**, each patient minus their group's average, should follow a bell
curve.

<figure id="fig-residuals">
<img src="figures/fig-residuals-1.svg" alt="Points following a straight line through the middle and falling away from it at both ends. The lowest residuals reach about 70 below zero, the highest only about 45 above." loading="lazy">
<figcaption>Figure 7: The leftovers reach further below their group average than above it.</figcaption>
</figure>

The group standard deviations run from
19 to
23 beats, close enough. A
Shapiro-Wilk test agrees with the picture in <a href="#fig-residuals" class="quarto-xref">Figure 7</a>
(p = 0.0014), so the assumption does not
hold exactly. Welch's ANOVA drops the equal variances and gives
F = 17.7. The
shuffles need no bell curve, and none of the 2,000 reached more than
7.9.

**Eta squared** is the share of all the variation that the factor accounts for:

$$\eta^2 = \frac{SS_{effect}}{SS_{total}}$$

A [bootstrap](/lectures/statistics/bootstrap/) interval for it runs from 9% to
24%.

{{% lectures/code %}}

``` r
ggplot(data.frame(residual = resid(fit)),
       aes(sample = residual)) +
  geom_qq() +
  geom_qq_line() +
  labs(x = "Where a bell curve puts them",
       y = "Residual (beats a minute)")
```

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

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
who <- c("No\nsymptoms", "Atypical\nangina",
         "Non-anginal\npain", "Typical\nangina")
dots <- data.frame(
  rate = heart$thalach,
  pain = factor(heart$pain, labels = who)
)
dots$pain <- factor(dots$pain, levels = rev(who))
avg <- aggregate(rate ~ pain, data = dots, FUN = mean)
set.seed(1) # scatter the dots the same way every time
ggplot(dots, aes(rate, pain)) +
  geom_jitter(height = 0.22, width = 0, alpha = 0.35,
              colour = "#0f7981") +
  geom_vline(xintercept = mean(heart$thalach),
             linetype = "dashed") +
  geom_point(data = avg, shape = "|", size = 12,
             colour = "#8a4b00") +
  labs(x = "Highest heart rate (beats a minute)", y = NULL)
```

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

{{% lectures/then %}}
The arithmetic of ANOVA, its checks, and how much it explains
{{% /lectures/then %}}
{{% /lectures/code %}}

## Which ones, then?

"Not all equal" is a dull thing to report. **Tukey's honestly significant
difference** compares every pair and keeps the chance of *any* false alarm among
them at 5 in 100 or a little under. It assumes what ANOVA does.

<figure id="fig-tukey">
<img src="figures/fig-tukey-1.svg" alt="Six horizontal intervals for the differences between pairs of chest-pain groups. The three comparisons with the group without symptoms lie entirely to the right of zero. The other three cross zero." loading="lazy">
<figcaption>Figure 8: Only the comparisons with the no-symptom group stay clear of zero (no difference).</figcaption>
</figure>

In <a href="#fig-tukey" class="quarto-xref">Figure 8</a>, patients without symptoms reach a lower average than each other
group, by about 15 to
22 beats. The other three we cannot tell apart.
Oddly, if you expect disease to hurt, 104
of the 143 patients without symptoms have heart disease.

{{% lectures/takeaway %}}

A difference that was not shown is not a difference that was ruled out.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
tukey <- as.data.frame(TukeyHSD(fit)$pain)
pairs <- c("Atypical vs none", "Non-anginal vs none",
           "Typical vs none", "Non-anginal vs atypical",
           "Typical vs atypical", "Typical vs non-anginal")
tukey$pair <- factor(pairs, levels = rev(pairs))
ggplot(tukey, aes(diff, pair, xmin = lwr, xmax = upr)) +
  geom_pointrange(colour = "#0f7981") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(x = "Difference in average (beats)", y = NULL)
```

{{% /lectures/code %}}

## Is the gap the same in women and men?

"And is it the same in women and men?" The gap looks wider in men, but only
24 of the patients are sick women, so take that as a lead to follow and not as
a finding. The fine print further down shows how one tests it.

## Three visits

The simulated follow-up has a month 3 too. Comparing three visits at once is
the job of **repeated measures ANOVA**. The fine print shows it at work on these
invented patients.

{{% lectures/deeper %}}
Fine print: three visits, and women and men
<!--slot-->

**Women and men.** The doctor's question is about **interaction**: does the
effect of disease depend on sex?

<figure id="fig-interaction">
<img src="figures/fig-interaction-1.svg" alt="Two lines falling from no heart disease to heart disease. The line for men starts higher and ends lower than the line for women, so it is steeper." loading="lazy">
<figcaption>Figure 9: The fall is steeper in men (95% confidence intervals).</figcaption>
</figure>

In <a href="#fig-interaction" class="quarto-xref">Figure 9</a> the gap is 11.6 beats in
women and 23.5 in men, so it is
11.9 beats wider in men. Plausible values for that
difference run from 0.8 to 23.0, almost
down to zero. Were the two gaps truly equal, such a difference would turn up
about 4 times in 100 (p = 0.036). With only
24 sick women, this is a lead to follow, not
a finding to announce. The same assumptions as ANOVA apply.

The two-way analysis takes for granted what one-way ANOVA does.

**The six pairs.** With groups of unequal size, the software uses the
Tukey-Kramer adjustment of Tukey's method. The three groups with some chest pain
have intervals wide enough to hold differences that would matter, so this is "not
shown", not "the same".

**The order of the terms.** The four combinations of sex and disease have very
unequal numbers: 72 healthy women,
24 sick women,
93 healthy men and
114 sick men. Sex and disease therefore
overlap, and ANOVA gives each term only what the terms *before* it have not
explained.

{{% lectures/table %}}
<div class="table-scroll">

| Term        | Entered first | Entered second |
|:------------|--------------:|---------------:|
| Disease     |        28,182 |         28,828 |
| Sex         |           307 |            954 |
| Interaction |         1,883 |          1,883 |

</div>
<!--slot-->
Sum of squares each term gets, by its place in the model. The interaction comes last either way.
{{% /lectures/table %}}

With unbalanced data, say which order you used, and why. The standard deviations in the four groups run
from
18 to
23 beats.

**The paired test.** It is the one-group test on each patient's change <span class="lc-nowrap">\(d\),</span>
against <span class="lc-nowrap">\(\mu_0 = 0\):</span>

$$t = \frac{\bar{d}}{s_d / \sqrt{n}}$$

Here t = −7.0. The two values of one
patient are anything but independent, and that is fine. The changes must be independent between patients and roughly
normal. A check of their shape finds nothing against the second
(p = 0.68). The two visits have a correlation
of 0.85, where 1 would be perfect.

**Three visits.** **Repeated measures ANOVA** is the paired test grown up: it
sets each patient's own level aside before comparing months 0, 3 and 6.

In the simulated patients, cholesterol averaged
285, 275 and
264 mg/dL at months 0, 3 and 6. Equal true averages
would give such differences less than once in a million times. The test also
assumes that the changes between visits vary equally. They do not, and the result
holds after a correction.

Telling the model that visits belong to patients, with
`Error(patient)`, puts the differences between patients in their own layer, where
they no longer drown the month. The new assumption is **sphericity**. Mauchly's
test checks it, and the Greenhouse-Geisser correction repairs the p-value when it
fails.

Sphericity fails here (p = 0.0003), so we
read the corrected value. It is larger than the uncorrected one and still tiny.
The residuals show no sign against normality.

For the size of the effect we use **partial** eta squared, which leaves the
differences between patients out of the total.

The month accounts for 27% of what is left
once each patient's own level is set aside. This share has a different bottom
from the eta squared for chest pain, so do not rank one against the other.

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
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      labels = c("Women", "Men")) +
  scale_linetype_discrete(labels = c("Women", "Men")) +
  scale_x_discrete(labels = c("No heart disease",
                              "Heart disease")) +
  labs(x = NULL, y = "Average heart rate", colour = NULL,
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

``` r
ss_month <- summary(fit_rm)[[2]][[1]][["Sum Sq"]]
ss_month[1] / sum(ss_month)
```

    [1] 0.2662732

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## What we tell the doctor

> Patients with heart disease reached on average
> 19 beats a minute less than those without
> (95% interval 15 to 24), a
> large gap, though they were also older. Of the four kinds of chest pain, the
> patients without symptoms stand apart. The gap may be wider in men; we are not
> sure. In the *simulated* follow-up, cholesterol fell, which says nothing about
> any real programme.

The doctor, pleased, slides another column across the desk. "Good. Now
do the same with this one." It is how far a line on the heart tracing sinks during
exercise, called ST depression.

<figure id="fig-oldpeak">
<img src="figures/fig-oldpeak-1.svg" alt="A histogram with a tall first bar at and near zero, well over a third of all patients, then falling away in a long tail that reaches beyond 6 mm." loading="lazy">
<figcaption>Figure 10: ST depression in all 303 patients: a crowd at zero and a long tail.</figcaption>
</figure>

Every test here leaned on a bell curve, and <a href="#fig-oldpeak" class="quarto-xref">Figure 10</a> is not one.
99 patients, about a third, sit at exactly zero, and an average
describes that poorly. What we do then is the subject of
[When the Bell Curve Breaks](/lectures/biostatistics/nonpar-meandiff/).

{{% lectures/code %}}

``` r
ggplot(heart, aes(oldpeak)) +
  geom_histogram(binwidth = 0.25, boundary = 0) +
  labs(x = "ST depression (mm)", y = "Patients")
```

{{% /lectures/code %}}
