---
title: What Counts as Unusual?
description: >-
  One patient has a cholesterol of 564. Saying how surprised to be means
  learning what chance does on its own: probability, distributions, the bell
  curve, and why averages behave better than people.
date: 2020-09-15T00:00:00.000Z
weight: 20
tags:
  - descriptive-statistics
  - r
  - probability-theory
math: true
aliases:
  - /lectures/biostat-ukrida/02-data/
  - /lectures/biostat-ukrida/02-data/slide/
  - /note/biostat-ukrida/02-data/
  - /note/biostat-ukrida/02-data/slide/
params:
  kind: lecture
---


It is the afternoon of your first day at the heart clinic, where you look after
the numbers. At noon the doctor presented the folder to the rest of the clinic
and is now back at your desk.

"Somebody asked about the woman of 67 with a cholesterol of 564, the highest in
the folder," the doctor says. "Could it be a typing error? Is she unusual, or
does such a patient just turn up now and then?"

The folder holds 303 patients who were examined at the Cleveland Clinic in the
1980s, in a copy that has passed through many hands
([Meet the Patients](/lectures/biostatistics/intro/) has the rest). Cholesterol
is a fatty substance in the blood, counted in milligrams per tenth of a litre
(mg/dL).

The folder cannot say whether one of its numbers was mistyped. It can say how
surprised to be by a 564, once we know what chance does when nothing special is
going on.

## One of a kind is not enough

Half of the patients are below 240, and only one in
303 has 564, so the quick answer is that she is rare.
But being the only patient with a value is ordinary. Of the 152
different values in the folder, 62 belong to one patient alone.

A better question is how often chance produces a value *at least this high*, in a
folder where some patient has to be the highest. To answer it we need a
**model**, a description of how often each value turns up by chance alone, and
which model fits depends on the kind of value.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
counts <- table(heart$chol)
length(counts)
```

    [1] 152

``` r
sum(counts == 1)
```

    [1] 62

{{% /lectures/code %}}

## Some numbers are only names

The file stores even words as numbers. Take the chest pain that each patient
described. *Angina* is the pain of a heart that gets too little blood, and the
folder writes 0 for no symptoms, 1 for atypical angina (only partly like it), 2
for pain that is not angina and 3 for typical angina.

A computer will happily average these codes to 0.97, which
means nothing. They are names, like the numbers on football shirts. Swap them
round and the average changes while the patients stay the same. Counting does
make sense, and finds 143 patients without symptoms.

{{% lectures/table %}}
<div class="table-scroll">

| Kind                      | In our folder                | What makes sense    |
|:-----------------------|:-----------------------|:-----------------------|
| Names (nominal)           | sex, kind of chest pain      | counting            |
| Ordered names (ordinal)   | slope of the heart tracing   | also the middle one |
| Counts (discrete)         | blood vessels seen on X-ray  | also the average    |
| Measurements (continuous) | cholesterol, age, heart rate | also the average    |

</div>
<!--slot-->
The kind of value decides what you may do with it.
{{% /lectures/table %}}

The heart tracing records the heart's electrical activity. Cholesterol is a
measurement, and a model for a measurement is the harder one to build, so we
start with a yes or no.

{{% lectures/deeper %}}
Scales, and two traps in the folder
<!--slot-->

**Ordered names.** During exercise one stretch of the heart tracing slopes down,
runs flat or slopes up. The order is real, but "up minus flat" is not a quantity. A pain score from 0 to 10 is the same kind of thing: people
average it anyway, and so assume that all its steps are equal.

**Missing values in disguise.** The count of blood vessels seen on X-ray cannot
be 1.5. Mind the trap: five rows hold a 4, which means *missing*, and a computer
would average it as if it were four vessels.

**Ratio and interval scales.** Numbers split once more. A **ratio** scale has a
true zero, so "twice as much" means something: 400 mg/dL is twice 200. An
**interval** scale has equal steps but an arbitrary zero, like temperature in
Celsius. All the measurements in our folder are ratio scales. We can turn one
into an interval scale by moving its zero to the average:

After the move, 400 is apparently -3.3 times 200. The
ratio is nonsense. The difference of 200 has survived.

{{% lectures/code %}}

``` r
two <- c(200, 400)
two[2] / two[1]
```

    [1] 2

``` r
moved <- two - mean(heart$chol)
moved[2] / moved[1]
```

    [1] -3.323013

``` r
diff(moved)
```

    [1] 200

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
mean(heart$cp)
```

    [1] 0.9669967

``` r
table(heart$cp)
```

      0   1   2   3 
    143  50  87  23 

{{% lectures/then %}}
Scales, and two traps in the folder
{{% /lectures/then %}}
{{% /lectures/code %}}

## Chance is counting patients

Put every patient's record in a hat and draw one, each equally likely.
The **probability** of an event is then the share of records in which it happens.

One event the doctor cares about is chest pain during the exercise test, in which
the patient exercises while the heart is watched. In the folder,
99 of 303 patients had it, so the probability
is 0.327, about one in three.

Now suppose somebody whispers which kind of chest pain the drawn patient had
described at the start.

{{% lectures/walkthrough id="1" %}}
Does the kind of chest pain change the chance of pain in exercise?
<!--slot-->

1.  Take everybody. Count those with pain in exercise, and divide by all records.

    99 / 303 =
    33%

2.  Keep only those who had described no symptoms, and count again.

    80 / 143 =
    56%

3.  Now keep only the others, with any kind of chest pain.

    19 / 160 =
    12%

{{% lectures/result %}}

It does. Knowing the kind of chest pain moves the chance from
33% up to 56%,
or down to 12%.

{{% /lectures/result %}}
{{% lectures/formula %}}

The probability of \(A\) among the cases where \(B\) is true is written
<span class="lc-nowrap">\(P(A \mid B)\),</span> "A given B":

$$P(A \mid B) = \frac{P(A \text{ and } B)}{P(B)}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
mean(heart$exang == 1)
```

    [1] 0.3267327

``` r
mean(heart$exang[heart$cp == 0])
```

    [1] 0.5594406

``` r
mean(heart$exang[heart$cp != 0])
```

    [1] 0.11875

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The chance of one thing, given that we know another, is a **conditional
probability**. When knowing the other leaves the chance where it was, the two are
**independent**. These two clearly are not.

## Small samples are wild

Three heads in four tosses of a coin surprise nobody, and three thousand in four
thousand would. Shares of patients behave in the same way. Draw records from the
hat one at a time, put each back, and after every draw work out the share with
pain in exercise so far.

<figure id="fig-running">
<img src="figures/fig-running-1.svg" alt="A line that swings widely between 0 and 100 percent over the first few dozen draws, then settles closer and closer to a dashed horizontal line near 33 percent as thousands of patients are drawn." loading="lazy">
<figcaption>Figure 1: The share with chest pain in exercise swings widely at first and then settles near the share in the folder (dashed line). Along the bottom, each mark is ten times the one before.</figcaption>
</figure>

In <a href="#fig-running" class="quarto-xref">Figure 1</a> the share is 75% after four patients,
30% after ten and 32% after three
thousand, close to the folder's own. It settles slowly, and making the typical
error ten times smaller takes a hundred times as many patients.

{{% lectures/deeper %}}
The rules of probability, written out
<!--slot-->

**Both at once.** When two events are independent, the probability that both
happen is the product <span class="lc-nowrap">\(P(A)\,P(B)\).</span> In general it is <span class="lc-nowrap">\(P(A)\,P(B \mid A)\).</span>
Fasting blood sugar above 120 mg/dL is a good candidate for being independent of
pain in exercise:

The share with both is 0.053, and the product of the two
shares is 0.049: close. Real data rarely match
exactly, and judging when a gap is more than chance comes later.

**Several draws.** The product rule also handles several draws. How likely is it
that three different patients all have a cholesterol of 240 or more? After each
high one is taken, fewer remain.

**Counting by simulation.** If arithmetic is not to your taste, let the computer
draw three patients a hundred thousand times and count.

Both give about 0.13. Simulation is how we will check any
answer we are unsure of.

**How fast a share settles.** The typical error of a share \(p\) from \(n\)
independent draws shrinks with the *square root* of <span class="lc-nowrap">\(n\):</span>

$$\sqrt{\frac{p(1-p)}{n}}$$

{{% lectures/code %}}

``` r
sugar <- heart$fbs == 1
pain <- heart$exang == 1
mean(sugar & pain)
```

    [1] 0.05280528

``` r
mean(sugar) * mean(pain)
```

    [1] 0.04852465

``` r
n <- nrow(heart)
k <- sum(heart$chol >= 240)
k / n * (k - 1) / (n - 1) * (k - 2) / (n - 2)
```

    [1] 0.1325952

``` r
set.seed(1)
all_high <- replicate(100000,
  all(sample(heart$chol, 3) >= 240))
mean(all_high)
```

    [1] 0.13406

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
set.seed(3)
picked <- sample(heart$exang, 3000, replace = TRUE)
running <- data.frame(draws = 1:3000,
                      share = cumsum(picked) / 1:3000)
ggplot(running, aes(draws, share)) +
  geom_line() +
  geom_hline(yintercept = mean(heart$exang),
             linetype = "dashed") +
  scale_x_log10() +
  scale_y_continuous(labels = function(v) paste0(100 * v, "%")) +
  labs(x = "Patients drawn", y = "Share with pain")
```

{{% lectures/then %}}
The rules of probability, written out
{{% /lectures/then %}}
{{% /lectures/code %}}

## The next ten patients

Nobody knows how many of the next ten patients will have pain in exercise, but
we can list every answer, from none to ten, with its chance. A number that chance
decides is a **random variable**, and the list is its **distribution**.

Picture a weighted coin that lands on "pain" one time in three, tossed ten times.
This takes for granted that every patient has the same chance, the folder's
33%, and that one patient tells us nothing about the next.
A list built in this way is the **binomial** distribution.

<figure id="fig-binom">
<img src="figures/fig-binom-1.svg" alt="Bar chart over 0 to 10 patients. The tallest bar is at 3, about 26 percent, with 2 and 4 next. The bars from 6 to 10 are brown and small, together about 7 percent." loading="lazy">
<figcaption>Figure 2: The chance of each possible number of patients with chest pain in exercise among ten. Six or more (brown) is uncommon but far from impossible.</figcaption>
</figure>

The most likely answer in <a href="#fig-binom" class="quarto-xref">Figure 2</a> is three, and anything from one to five
would be unremarkable. If the doctor sees six on a Tuesday and announces an
epidemic, you have a number to offer.

{{% lectures/takeaway %}}

With nothing going on at all, six or more of ten patients have the pain about
7 times in 100.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
p <- mean(heart$exang)
ten <- data.frame(patients = 0:10,
                  probability = dbinom(0:10, 10, p))
ten$group <- ifelse(ten$patients >= 6, "six or more", "fewer")
ggplot(ten, aes(patients, probability, fill = group)) +
  geom_col() +
  annotate("text", x = 8, y = 0.09, colour = "#8a4b00",
           label = sprintf("six or more:\n%.0f in 100",
                           100 * sum(dbinom(6:10, 10, p)))) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(breaks = 0:10) +
  scale_y_continuous(labels = function(v) paste0(100 * v, "%")) +
  labs(x = "Patients with pain, out of ten", y = "Chance")
```

``` r
sum(dbinom(6:10, size = 10, prob = p))
```

    [1] 0.07000236

{{% /lectures/code %}}

## A curve for measurements

A measurement cannot be listed in this way. Between 240 and 241 there is room
for endless values, so the chance of hitting one exactly is as good as nothing.
We ask about stretches of values instead.

Picture a [histogram](/lectures/biostatistics/intro/) of cholesterol, a bar for
each narrow band, as tall as the number of patients in it. With ever more
patients and ever narrower bars, the tops trace a smooth line. The share of
patients between two values is then the area under the line between them, and the
height of the line is called [**density**](/lectures/statistics/distributions/).

The line used most is the bell-shaped **normal** curve. Its mean, the average,
says where it stands, and its standard deviation, roughly the typical distance
from the mean, says how wide it is. Every normal curve holds the same shares
within one, two and three standard deviations of its mean.

{{% lectures/table %}}
<div class="table-scroll">

| Within                | Bell curve | Our patients |
|:----------------------|-----------:|-------------:|
| 1 standard deviation  |      68.3% |        72.9% |
| 2 standard deviations |      95.4% |        96.4% |
| 3 standard deviations |      99.7% |        98.7% |

</div>
<!--slot-->
Mean 246 mg/dL, one standard deviation 52 mg/dL.
{{% /lectures/table %}}

Our patients come close. Still, more of them huddle near the mean than the bell
allows, and more stray beyond three standard deviations, where she stands.

{{% lectures/code %}}

``` r
m <- mean(heart$chol)
s <- sd(heart$chol)
sapply(1:3, function(k) mean(abs(heart$chol - m) < k * s))
```

    [1] 0.7293729 0.9636964 0.9867987

``` r
pnorm(1:3) - pnorm(-(1:3))
```

    [1] 0.6826895 0.9544997 0.9973002

{{% /lectures/code %}}

## Two curves against the folder

Over the histogram we lay a bell with our patients' mean and standard deviation,
and a rival, a lopsided bell stretched out to the right. The rival is
**log-normal**, which means that the *logarithm* of cholesterol follows a normal
curve. A logarithm squeezes large numbers together, and that pulls a long tail
in.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Histogram of cholesterol with two bell-shaped curves. The dashed curve peaks a little left of and above the solid one and follows the bars better. Far to the right, past 400, both curves are almost flat, and one small bar stands at 564." loading="lazy">
<figcaption>Figure 3: Cholesterol of 303 patients, with a normal curve (solid) and a log-normal curve (dashed) matched to them.</figcaption>
</figure>

Above 400 mg/dL, at the far right of <a href="#fig-curve" class="quarto-xref">Figure 3</a>, the folder has
4 patients. The normal curve expects
0.5 and the log-normal
about 2, so the
normal curve has too little room for the patients far out.

Closer checks of the fit, which take the patients one by one, say the same. They
reject the normal curve and do not reject the log-normal, which is no proof that
it is right.

{{% lectures/deeper %}}
Testing the fit where it matters
<!--slot-->

### A Q-Q plot: every patient against the curve

A histogram is a poor judge of tails, the thin far ends. So line the patients up
from lowest to highest, like children for a class photograph, and ask each curve
what value each place in the line should have. Plot that against the value our
patient there really has. If the curve is right, the dots fall on the straight
line. This is a **Q-Q plot**.

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Two panels of dots with a diagonal line, one for the normal curve and one for the log-normal. Against the normal curve the dots at the upper right bend above the line, one far above. Against the log-normal the dots follow the line much more closely, with small departures at both ends and the highest dot still above." loading="lazy">
<figcaption>Figure 4: Each dot is a patient. Where the dots leave the line, the curve is wrong.</figcaption>
</figure>

Against the normal curve the upper end of <a href="#fig-qq" class="quarto-xref">Figure 4</a> bends away. Against the
log-normal the dots follow much better, though the ends wander a little and the
woman at 564 stays well above.

### Shapiro-Wilk: the whole line

The **Shapiro-Wilk test** puts a number on how straight a Q-Q plot against the
normal curve is. It starts from a claim to be tested, the **null hypothesis**:
the values are independent draws from a normal distribution. Its **p-value** is
the probability of data at least this far from the claim, *if the claim is true*.

For cholesterol the p-value is far below 0.001, so we **reject** the claim. For
the logarithm it is 0.12, and we
fail to reject. That does not prove the log-normal right. It says these patients
give no clear reason to doubt it.

One patient appears twice in the file, against the independence assumption.
Dropping the copy changes none of the conclusions here.

### The binomial test: only the tail

A **goodness-of-fit** test asks whether data agree with a claimed distribution.
We care about the far right, so test the claim there. A normal curve puts
0.13% of patients more than three standard deviations
above the mean. Each patient is either beyond that line or not, which makes this
a job for the **binomial test**.

We expected 0.4 patients out there and found 4. If
the normal curve were right, a result this far from expectation would be very
rare (p = 0.0008). The 95%
confidence interval, the range of shares that fit what we saw, puts the true
share between 0.4% and
3.3%, well above the claimed
0.13%. We drew the line from the same patients, and chose
to look there after seeing them, so read the p-value as a guide rather than an
exact figure.

### Kolmogorov-Smirnov: the largest gap

The **Kolmogorov-Smirnov test** compares the whole curve. It finds the largest
gap between the share of patients below a value and the share the curve predicts.

A p-value of 0.31, right after Shapiro-Wilk rejected the same
curve. The trouble is that this test assumes the mean and standard deviation were
fixed *before* seeing the data. We fitted them to the data, so the curve hugs the
patients more closely than it should, and the p-value comes out too large. (It
also dislikes tied values, hence the warning we silenced.)

We can repair this by simulating folders that really are normal, fitting a curve
to each in the same way, and seeing how often the gap is as large as ours.

Only about 3% of
truly normal folders show a gap as large as ours. That is the honest p-value, and
the normal curve is in trouble again. The **Anderson-Darling test** is a relative
that gives more weight to the tails, where our problem lives.

One more warning about all of these. With thousands of patients they reject
curves that are good enough for any practical purpose. With twenty they can let
through curves that are badly wrong. Always look at the plot beside the p-value.

{{% lectures/code %}}

``` r
place <- ppoints(nrow(heart)) # where each patient stands, 0 to 1
kinds <- c("normal", "log-normal")
both <- rbind(
  data.frame(curve = kinds[1], says = qnorm(place, m, s),
             has = sort(heart$chol)),
  data.frame(curve = kinds[2], says = qlnorm(place, mlog, slog),
             has = sort(heart$chol)))
both$curve <- factor(both$curve, levels = kinds)
ggplot(both, aes(says, has)) +
  geom_abline(linewidth = 0.5) +
  geom_point() +
  facet_wrap(~curve) +
  scale_x_continuous(breaks = c(200, 400)) +
  labs(x = "What the curve says (mg/dL)",
       y = "Our patients (mg/dL)")
```

``` r
shapiro.test(heart$chol)$p.value
```

    [1] 5.364848e-09

``` r
shapiro.test(log(heart$chol))$p.value
```

    [1] 0.1197786

``` r
above <- sum(heart$chol > m + 3 * s)
c(observed = above, expected = n * pnorm(-3))
```

     observed  expected 
    4.0000000 0.4090191 

``` r
fit <- binom.test(above, n, p = pnorm(-3))
fit$p.value
```

    [1] 0.0008294428

``` r
c(fit$conf.int)
```

    [1] 0.003608315 0.033453846

``` r
ks <- suppressWarnings(ks.test(heart$chol, "pnorm", m, s))
ks$p.value
```

    [1] 0.3096507

``` r
gap <- function(x) {
  test <- ks.test(x, "pnorm", mean(x), sd(x))
  unname(test$statistic)
}
set.seed(1)
fake <- suppressWarnings(replicate(10000,
  gap(round(rnorm(n, m, s)))))
mean(fake >= suppressWarnings(gap(heart$chol)))
```

    [1] 0.033

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
mlog <- mean(log(heart$chol))
slog <- sd(log(heart$chol))
x <- 100:580
bar <- nrow(heart) * 15 # turns a density into patients a bar
curves <- rbind(
  data.frame(x, patients = bar * dnorm(x, m, s),
             curve = "normal"),
  data.frame(x, patients = bar * dlnorm(x, mlog, slog),
             curve = "log-normal"))
ggplot(heart, aes(chol)) +
  geom_histogram(binwidth = 15, fill = "grey80") +
  geom_line(aes(x, patients, linetype = curve, colour = curve),
            data = curves, linewidth = 0.8) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  labs(x = "Cholesterol (mg/dL)", y = "Patients",
       colour = NULL, linetype = NULL)
```

{{% lectures/then %}}
Testing the fit where it matters
{{% /lectures/then %}}
{{% /lectures/code %}}

## How rare she is

First we measure how far out she is, with the standard deviation as the ruler.

{{% lectures/walkthrough id="2" %}}
How far from the crowd is a cholesterol of 564?
<!--slot-->

1.  Take the mean away from her value, in mg/dL.

    564 − 246.3 = 317.7

2.  Count how many standard deviations fit into that distance.

    317.7 / 51.8 = 6.1

{{% lectures/result %}}

She is 6.1 standard deviations above the mean. Nearly
everybody is within three.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$z = \frac{x - \bar{x}}{s}$$

\(x\) is her value, \(\bar{x}\) the mean, \(s\) the standard deviation. For at
least one such value among \(n\) independent patients, when one has probability
<span class="lc-nowrap">\(p\):</span>

$$1 - (1 - p)^n$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
(564 - m) / s
```

    [1] 6.13026

``` r
tail <- c(
  normal = pnorm(564, m, s, lower.tail = FALSE),
  lognormal = plnorm(564, mlog, slog, lower.tail = FALSE))
1 / tail
```

          normal    lognormal 
    2.279575e+09 6.518159e+04 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Each curve turns that distance into a chance. Under the normal curve one patient
in 2.3 billion is that high, and under the
log-normal one in
65,000.
The answers differ by a factor of about
35,000,
and the normal curve, which failed our checks, is the one to distrust.

But we picked her *because* she is the highest, and it is no marvel that the
tallest person in a crowd is tall. The fair question is how often a crowd of this
size holds anybody so high.

{{% lectures/keynumber %}}
1 in 220
<!--slot-->

folders of 303 patients like these would hold somebody at
564 or higher, if the log-normal curve is right.

{{% /lectures/keynumber %}}

Under the normal curve it would be one folder in
7.5 million, almost never.

Both answers rest on a curve being right where we have hardly any patients. A
curve fitted to the crowd in the middle is guessing out there, and it says
nothing about *why* her value is so high.

{{% lectures/code %}}

``` r
1 - (1 - tail)^n
```

          normal    lognormal 
    1.329195e-07 4.637800e-03 

{{% /lectures/code %}}

## Averages behave

A single patient can land almost anywhere, as she shows. In an average of
thirty, though, even her 564 is only one share, and the others
mostly pull it back. To see what that does, draw 1, 5 or 30 patients at random,
putting each back, average their cholesterol, and repeat ten thousand times.

<figure id="fig-clt">
<img src="figures/fig-clt-1.svg" alt="Three histograms stacked. Single patients are widely spread with a long right tail. Averages of five are narrower and still slightly skewed. Averages of thirty form a narrow symmetric bell near 246." loading="lazy">
<figcaption>Figure 5: Cholesterol of single patients, and averages of 5 and of 30 patients, each drawn 10,000 times from the folder.</figcaption>
</figure>

The lopsided shape and the lonely 564, clear at the top of
<a href="#fig-clt" class="quarto-xref">Figure 5</a>, have all but vanished at the bottom. This is the **central limit
theorem**. The average of enough patients, drawn independently from the same
group, follows nearly a bell even when single values do not, as long as their
extremes are not too wild. Its width can be worked out in advance.

{{% lectures/walkthrough id="3" %}}
Where will the average of thirty patients land?
<!--slot-->

1.  Start with the spread of single patients, the standard deviation.

    51.8 mg/dL

2.  Divide it by the square root of thirty. This is the **standard error**, the
    spread of the averages.

    51.8 / 5.48 = 9.5

3.  A bell holds 95 values in 100 within about two of its spreads (1.96, to be
    exact). Go that far to each side of the mean, 246.

    1.96 × 9.5 = 19

{{% lectures/result %}}

Draw thirty of these patients again and again, and about 95 averages in 100 fall
between 228 and 265 mg/dL.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{standard error} = \frac{s}{\sqrt{n}}$$

The central limit theorem asks for independent draws from one distribution with a
finite variance. The more lopsided the single values, the more draws it takes.
The 10,000 simulated averages of thirty have a spread close to the formula's.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
sd(means$mean[means$size == "average of 30"])
```

    [1] 9.540851

``` r
s / sqrt(30)
```

    [1] 9.462957

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A list for counts and a curve for measurements were all that this afternoon
needed. Other questions, such as how long the wait for the next patient will be,
have models of their own.

{{% lectures/deeper %}}
Other shapes of chance, and all of them in one table
<!--slot-->

### How long until the first

A student wants to examine one patient with exercise pain. How many patients must
they see? Keep the binomial assumptions, but now count the wait. This is the
**geometric** distribution.

On average the student sees 3.1 patients, counting the one they
wanted. The chances of meeting 0, 1, 2 or 3 patients *without* pain before the first
with it are 33%, 22%, 15%, 10%. Still, there is a
14% chance that the first five patients all disappoint.

### How many walk in this hour

The folder has no arrival times, so here we suppose: walk-in patients arrive at an
average of 4 an hour, independently of one another, at a steady rate. The number
in one hour then follows the **Poisson** distribution.

An hour with nobody has probability 0.018. Eight or more
arrivals has 0.051, about one hour in
20, with nothing unusual happening.
Booked appointments would break the assumption of independent arrivals.

If exactly one patient came between nine and ten, at which minute? Under the same
assumptions no minute is favoured. That is the **uniform** distribution: every
value in a range equally likely. It is also what a computer draws from when it
randomises patients to groups.

### How long until the next one

Now turn the question round: how long until the next patient walks in? Waiting
time in this setting follows the **exponential** distribution. The wait for the
third patient, three exponential waits end to end, follows the **gamma**.

<figure id="fig-wait">
<img src="figures/fig-wait-1.svg" alt="Two curves over 0 to 90 minutes. The curve for the next patient starts high and falls steadily. The curve for the third patient starts at zero, peaks around 30 minutes and then falls." loading="lazy">
<figcaption>Figure 6: Waiting times at 4 arrivals an hour: for the next patient (exponential) and for the third (gamma).</figcaption>
</figure>

The curves in <a href="#fig-wait" class="quarto-xref">Figure 6</a> show density again.

The chance of waiting more than half an hour for the next patient is
0.135. The last two results agree at
0.238, and they should: "the third patient takes over an hour"
and "at most two arrive in that hour" are the same event.

### Squares of bells

One last distribution, for the chapters to come. Square \(k\) independent values
from the standard normal curve (mean 0, standard deviation 1) and add them up.
The total follows the **chi-squared** distribution with \(k\)
**degrees of freedom**.

The mean is close to 3, the variance close to 6, and about 5% of totals lie
beyond the point that `qchisq()` gives for 95%. Tests of counted data add up
squared, scaled gaps in much this way.

### The distributions in one place

In `R`, put `d` before the short name for probability or density, `p` for
cumulative probability, `q` for its reverse, and `r` for random draws.

<div class="table-scroll">

| Name | R | Probability or density |
|:-----------------------|:-----------------------|:-----------------------|
| Binomial | `binom` | \(\binom{n}{x} p^x (1-p)^{n-x}\) |
| Geometric | `geom` | \(p(1-p)^{x-1}\) |
| Poisson | `pois` | \(\frac{e^{-\lambda}\lambda^x}{x!}\) |
| Uniform | `unif` | \(\frac{1}{b-a}\) |
| Exponential | `exp` | \(\lambda e^{-\lambda x}\) |
| Gamma | `gamma` | \(\frac{\beta^\alpha x^{\alpha-1} e^{-\beta x}}{\Gamma(\alpha)}\) |
| Normal | `norm` | \(\frac{1}{\sigma\sqrt{2\pi}} e^{-\frac{(x-\mu)^2}{2\sigma^2}}\) |
| Chi-squared | `chisq` | gamma with <span class="lc-nowrap">\(\alpha = \frac{k}{2}\),</span> \(\beta = \frac{1}{2}\) |

</div>
<div class="table-scroll">

| Name               | Mean                     | Variance                   |
|:-------------------|:-------------------------|:---------------------------|
| Binomial           | \(np\)                   | \(np(1-p)\)                |
| Geometric (trials) | \(\frac{1}{p}\)          | \(\frac{1-p}{p^2}\)        |
| Poisson            | \(\lambda\)              | \(\lambda\)                |
| Uniform            | \(\frac{a+b}{2}\)        | \(\frac{(b-a)^2}{12}\)     |
| Exponential        | \(\frac{1}{\lambda}\)    | \(\frac{1}{\lambda^2}\)    |
| Gamma              | \(\frac{\alpha}{\beta}\) | \(\frac{\alpha}{\beta^2}\) |
| Normal             | \(\mu\)                  | \(\sigma^2\)               |
| Chi-squared        | \(k\)                    | \(2k\)                     |

</div>

The geometric row counts trials, including the successful one. `dgeom()` counts
the failures before the first success, one fewer.

{{% lectures/code %}}

``` r
1 / p
```

    [1] 3.060606

``` r
dgeom(0:3, prob = p)
```

    [1] 0.32673267 0.21997843 0.14810429 0.09971378

``` r
(1 - p)^5
```

    [1] 0.1383368

``` r
dpois(0, lambda = 4)
```

    [1] 0.01831564

``` r
ppois(7, lambda = 4, lower.tail = FALSE)
```

    [1] 0.05113362

``` r
rate <- 4 / 60 # arrivals a minute
minutes <- 0:90
waits <- rbind(
  data.frame(minutes, wait = "next patient",
             density = dexp(minutes, rate)),
  data.frame(minutes, wait = "third patient",
             density = dgamma(minutes, 3, rate)))
ggplot(waits, aes(minutes, density, colour = wait,
                  linetype = wait)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Minutes", y = "Density", colour = NULL,
       linetype = NULL)
```

``` r
pexp(30, rate, lower.tail = FALSE)
```

    [1] 0.1353353

``` r
pgamma(60, shape = 3, rate = rate, lower.tail = FALSE)
```

    [1] 0.2381033

``` r
ppois(2, lambda = 4)
```

    [1] 0.2381033

``` r
set.seed(1)
z <- matrix(rnorm(3 * 10000), ncol = 3)
total <- rowSums(z^2)
c(mean = mean(total), variance = var(total))
```

        mean variance 
    3.021785 5.868483 

``` r
mean(total > qchisq(0.95, df = 3))
```

    [1] 0.0491

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
sizes <- c("1 patient", "average of 5", "average of 30")
many <- function(size) {
  replicate(10000,
    mean(sample(heart$chol, size, replace = TRUE)))
}
means <- data.frame(
  size = factor(rep(sizes, each = 10000), levels = sizes),
  mean = c(many(1), many(5), many(30)))
ggplot(means, aes(mean)) +
  geom_histogram(binwidth = 6) +
  facet_wrap(~size, ncol = 1, scales = "free_y") +
  scale_y_continuous(n.breaks = 3) +
  labs(x = "Cholesterol (mg/dL)", y = "Times drawn")
```

{{% lectures/then %}}
Where will the average of thirty patients land?
{{% /lectures/then %}}
{{% lectures/then %}}
Other shapes of chance, and all of them in one table
{{% /lectures/then %}}
{{% /lectures/code %}}

## Rare, and of the kind that happens

"She is rare," you tell the doctor. "If the better of our two curves is right,
about one folder like ours in
220 holds somebody that
high. How rare exactly, our patients cannot pin down. But it is the kind of rare
that does happen in a folder of 303, so the 564 need
not be a typing error."

"Then we measure her again," the doctor says. That cannot be done. The woman was
examined about forty years ago, at another clinic. But the records that the Cleveland doctors published still exist, and one day her row can
be looked up there to see whether the 564 was copied correctly.

"There is a second half," you say, and this one the doctor writes down. "A single
patient cannot be predicted, and the average of a group can. Draw thirty patients
like these, and their average lands between 228 and
265 mg/dL about 95 times in 100."
