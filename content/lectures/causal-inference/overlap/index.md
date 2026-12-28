---
title: Nobody to Compare With
description: >-
  Some kinds of patients nearly always get a medicine, so a few untreated ones
  must speak for many. We look at what leaving people out, overlap weights and
  balancing weights can and cannot do about it.
date: 2022-05-28T00:00:00.000Z
weight: 50
tags:
  - causal-inference
  - study-design
  - r
math: true
aliases:
  - /lectures/causal/overlap/
  - /lectures/causal/overlap/slide/
params:
  kind: lecture
---


[Twins on Paper](/lectures/causal-inference/matching/) left some people without a
double. The statistician stops hunting for one and lets the patients we do have
stand for more than themselves. "This one
here," says the statistician, "counts for forty-four."

"Forty-four of whom?" asks the doctor.

The question this week is about blood pressure medicine. What if the people
in our American health records who take it did not?

These are real people, not our clinic's patients. A national health survey
examined them between 2005 and 2010. We take the 4,406 adults aged 40 to
79 with high blood pressure: 140/90 mm Hg or more at the examination, or
medicine for it. Of these, 3,324 take medicine and 1,082 do
not. We set aside 78 more whose records had a blank we needed. Nothing here is a reason for anybody to start or to stop one.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# people with high blood pressure and nothing else blank
d <- cohort[cohort$high & !is.na(cohort$bmi) &
              !is.na(cohort$diabetes) & cohort$smoking != "", ]
n <- nrow(d)
c(high_pressure = sum(cohort$high), used = n,
  takes = sum(d$treated), does_not = sum(1 - d$treated))
```

    high_pressure          used         takes      does_not 
             4484          4406          3324          1082 

{{% /lectures/code %}}

## Some kinds of people nearly all take it

To learn how soup tastes without salt where nearly every cook salts it, we
must taste the few unsalted bowls. Of a soup that is always salted, there is
no bowl to taste.

So we sort our people into kinds by sex, ten years of age, diabetes and heart
disease, and count who goes without the medicine.

{{% lectures/walkthrough id="1" %}}
How many people does one untreated patient speak for?
<!--slot-->

1.  Men in their forties with neither diabetes nor heart disease:
    280, of whom 130 take no medicine.

    280 / 130 = 2.2

2.  Men in their sixties with both: 58, and only
    3 without it.

    58 / 3 = 19.3

3.  Men in their fifties with both: 23, and
    0 without it.

    23 / 0: there is no answer

{{% lectures/result %}}

In the first kind each untreated man stands for about two, in the second for
about 19. For the third kind the records hold nobody
who goes without.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$w = \frac{\text{people of the kind}}{\text{of them, untreated}}$$

\(w\) is how many people one untreated patient of that kind stands for.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
d$ages <- cut(d$age, c(39, 49, 59, 69, 79),
              labels = c("40-49", "50-59", "60-69", "70-79"))
kinds <- aggregate(treated ~ sex + ages + diabetes + heart, d,
  function(x) c(people = length(x), without = sum(1 - x)))
kinds <- do.call(data.frame, kinds)
names(kinds)[5:6] <- c("people", "without")
kinds$speaks_for <- round(kinds$people / kinds$without, 1)
men <- kinds[kinds$sex == "male", ]
pick <- rbind(
  men[men$ages == "40-49" & men$diabetes + men$heart == 0, ],
  men[men$ages == "60-69" & men$diabetes + men$heart == 2, ],
  men[men$ages == "50-59" & men$diabetes + men$heart == 2, ])
pick
```

        sex  ages diabetes heart people without speaks_for
    2  male 40-49        0     0    280     130        2.2
    30 male 60-69        1     1     58       3       19.3
    28 male 50-59        1     1     23       0        Inf

``` r
nrow(kinds)
```

    [1] 32

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We need some of each kind on both roads. That is **positivity**: everybody we
ask about had some chance of the medicine and of going without
([What If We Did?](/lectures/causal-inference/question/)). How far the two groups cover
the same kinds of people is called their **overlap**.

It can fail in two ways. A kind may go without only rarely, so that a few
people carry much of the answer. Or nobody of a kind goes without, and then no
weight helps, since there is nobody to put it on. That may be because a rule
forbids it, or by chance in a small group.[^1] With our
23 men, the records cannot say which.

## One patient counts for forty-four

Cut finer, by each year of age and by body weight, and most kinds hold one
person. So a model does the sorting. From age, sex, diabetes, heart disease,
smoking and the **body mass index** (BMI: kilograms divided by height in
metres, twice), it estimates each person's chance of taking the medicine. This
is the **propensity score** of
[If They Had Not Quit](/lectures/statistics/causal/).

<figure id="fig-piles">
<img src="figures/fig-piles-1.svg" alt="Two histograms of the chance of taking the medicine, one above and one below a common line. Both run from about 26 to 99 in 100. The upper pile, those who take it, is tall between 60 and 95. The lower pile, those who do not, is much smaller and thins out towards the right: above 90 in 100 it holds 44 people against 615 above the line." loading="lazy">
<figcaption>Figure 1: Estimated chance of taking the medicine. Upwards those who take it, downwards those who do not. To the right of the dashed line, few go without.</figcaption>
</figure>

In the smoking records of [What If We Did?](/lectures/causal-inference/question/) no
estimated chance of stopping passed 78 in 100. Here the chances run up to
99 in 100 (<a href="#fig-piles" class="quarto-xref">Figure 1</a>). Above 90 there are 615
people who take the medicine and only 44 who do not.

Weighting turns each chance into a count. An untreated person whose chance was
50 in 100 stands for two, and at 90 in 100 for ten. The largest count belongs to a woman of
64 with diabetes and heart disease, who takes none. Her chance was
97.7 in 100.

{{% lectures/keynumber %}}
44
<!--slot-->

people that this one record stands for, in the world where nobody takes the
medicine.

{{% /lectures/keynumber %}}

Whatever her record holds, the answer counts it 44 times. Unequal
counts cost information: the
1,082 untreated people are worth about 595 counted
equally. This is the **effective sample size**.

{{% lectures/deeper %}}
Positivity in symbols, and what to check
<!--slot-->

Write \(A\) for taking the medicine (1) or not (0), and \(L\) for what was
measured. Positivity says that for every \(L\) among the people asked about,

$$0 < \Pr(A = 1 \mid L) < 1$$

A kind where the chance is exactly 0 or 1 by rule is a **structural** (or
deterministic) failure. A kind left empty by bad luck is a **random** one, which
a model can bridge by borrowing from neighbouring kinds, if its shape is right.
Either can bias an answer, with or without making it noisier.[^2]

Things to look at before trusting any weighted answer: the two piles of
chances, the largest weights, the effective sample size of each group,

$$n_{\text{eff}} = \frac{\left(\sum w_i\right)^2}{\sum w_i^2}$$

and whether the weights of each group add up to about everybody.

The 3,324 treated are worth 3,213 equally counted people. A
model with BMI as a straight line has a larger AIC than ours (a score for fit,
lower is better). It returns further down.

**A column to leave out.** Today's blood pressure is not in the model. It is
measured after the medicine started, so it is partly its result
([Reading the Arrows](/lectures/causal-inference/diagrams/)). It would also break
positivity by construction: everybody in our table who reads below 140/90
takes medicine.

{{% lectures/code %}}

``` r
rbind(sum = tapply(w, A, sum), effective = tapply(w, A, ess),
      largest = tapply(w, A, max))
```

                       0           1
    sum       4541.18682 4398.123953
    effective  594.96562 3213.120828
    largest     44.21832    2.992039

``` r
AIC(glm(model_takes, binomial, d),
    glm(update(model_takes, . ~ . - log(bmi) + bmi), binomial, d))
```

                                                                  df      AIC
    glm(model_takes, binomial, d)                                  8 4497.114
    glm(update(model_takes, . ~ . - log(bmi) + bmi), binomial, d)  8 4509.333

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Forty-four is a lot to ask of one person. Could we leave such cases out?

{{% lectures/code %}}

``` r
model_takes <- treated ~ age + sex + log(bmi) + diabetes +
  heart + smoking
e <- fitted(glm(model_takes, binomial, d))
A <- d$treated # 1 takes the medicine, 0 does not
w <- ifelse(A == 1, 1 / e, 1 / (1 - e))
tapply(e, A, range)
```

    $`0`
    [1] 0.2567398 0.9773849

    $`1`
    [1] 0.3342202 0.9880394

``` r
table(takes = A, chance = cut(e, c(0, 0.1, 0.5, 0.9, 1)))
```

         chance
    takes (0,0.1] (0.1,0.5] (0.5,0.9] (0.9,1]
        0       0        98       940      44
        1       0        64      2645     615

``` r
round(head(sort(w[A == 0], decreasing = TRUE)), 1)
```

    [1] 44.2 38.5 38.0 36.5 35.5 34.5

``` r
top <- which(A == 0)[which.max(w[A == 0])] # that largest one
# effective size: how many equally counted people
ess <- function(w) sum(w)^2 / sum(w^2)
# for comparison, the smokers and the model of What If We Did?
nhefs <- read.csv("../../data/nhefs.csv")
smokers <- nhefs[!is.na(nhefs$gain), ]
model_quit <- quit ~ sex + race + age + I(age^2) +
  factor(education) + cigarettes + I(cigarettes^2) +
  years + I(years^2) + exercise + active +
  weight_71 + I(weight_71^2)
highest <- max(fitted(glm(model_quit, binomial, smokers)))
highest
```

    [1] 0.7768887

``` r
library(ggplot2)
brown <- "#8a4b00" # those who take the medicine
teal <- "#0f7981"  # those who do not
piles <- data.frame(p = 100 * e, takes = A)
bars <- function(who, sign, colour) {
  geom_histogram(data = piles[piles$takes == who, ],
    aes(y = sign * after_stat(count)), fill = colour,
    binwidth = 2.5, boundary = 0)
}
ggplot(piles, aes(p)) +
  bars(1, 1, brown) + bars(0, -1, teal) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 90, linetype = "dashed") +
  annotate("text", x = 2, y = c(150, -90), hjust = 0,
           label = c("Take it", "Do not")) +
  scale_x_continuous(limits = c(0, 100),
                     breaks = c(0, 25, 50, 75, 90)) +
  scale_y_continuous(labels = abs) +
  labs(x = "Chance of taking it (in 100)", y = "People")
```

{{% lectures/then %}}
Positivity in symbols, and what to check
{{% /lectures/then %}}
{{% /lectures/code %}}

## Leaving people out changes the question

A photograph with glare in one corner looks better cropped, and shows less.
**Trimming** crops the records: we drop everybody whose chance is below
10 or above 90 in 100, a known rule of thumb.[^3]

Trimming removes 659 people, 44 of them untreated. The
largest weight falls to 10.

Look at who left. Of them, 84 in 100 have diabetes,
against 25 of everybody, and
43 in 100 have heart disease, against
12. The answer is steadier, and no longer about the
cases a doctor worries over most.

{{% lectures/takeaway %}}

Trimming does not repair the comparison for the people left out. It stops
asking about them.

{{% /lectures/takeaway %}}

Where to cut is a choice. Must the cut be so sharp?

{{% lectures/code %}}

``` r
keep <- e > 0.1 & e < 0.9
table(takes = A, kept = keep)
```

         kept
    takes FALSE TRUE
        0    44 1038
        1   615 2709

``` r
who <- function(h) {
  c(age = weighted.mean(d$age, h),
    diabetes = 100 * weighted.mean(d$diabetes, h),
    heart = 100 * weighted.mean(d$heart, h))
}
round(rbind(everybody = who(rep(1, n)), left_out = who(!keep),
            kept = who(keep)), 1)
```

               age diabetes heart
    everybody 61.8     24.9  12.1
    left_out  67.1     84.4  43.1
    kept      60.9     14.4   6.7

``` r
max(w[keep])
```

    [1] 9.970372

{{% /lectures/code %}}

## Count most those who could go either way

A dimmer does what a switch cannot. **Overlap weights** count a treated person
by their chance of going without, and an untreated person by their chance of
taking the medicine.[^4] We met them in
[What If We Did?](/lectures/causal-inference/question/) as the answer for those who could
go either way.

{{% lectures/walkthrough id="2" %}}
How much does each untreated person count now?
<!--slot-->

1.  Take three untreated people, with chances of 50,
    90 and 97.7 in 100. The old weights are one
    divided by the chance of going without.

    2, 10 and
    44

2.  The overlap weight of an untreated person is the chance itself.

    0.50, 0.90 and 0.977

3.  In the new crowd, how much each person of a kind counts is one chance
    times the other.

    0.50 × 0.50 = 0.25

    0.90 × 0.10 = 0.09

    0.977 × 0.023 = 0.022

{{% lectures/result %}}

No weight passes 1. Each person of the third kind counts
11 times less than one of a kind split half and half.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$w = 1 - e \quad \text{if treated}$$

$$w = e \quad \text{if not}$$

\(e\) is the estimated chance of taking the medicine.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
near <- function(p) which(A == 0)[which.min(abs(e[A == 0] - p))]
three <- c(near(0.5), near(0.9), top)
data.frame(chance = e[three], inverse = 1 / (1 - e[three]),
           overlap = e[three], kind = (e * (1 - e))[three])
```

            chance   inverse   overlap       kind
    8097 0.5000793  2.000317 0.5000793 0.24999999
    7299 0.8997028  9.970372 0.8997028 0.09023764
    1590 0.9773849 44.218323 0.9773849 0.02210362

``` r
overlap <- ifelse(A == 1, 1 - e, e)
```

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Nobody is thrown out and no cut has to be chosen. There is a bonus: in this weighted crowd the two groups have the same average
of everything in the model, age and diabetes included.[^5]

The price is that the crowd is new. It leans towards people whom a doctor might
treat or not. That suits a decision about them, and does not answer a question
about everybody.

## Ask for the balance you want

So far we built weights from a chance and hoped the groups would look alike. We can ask for likeness directly. Take diabetes alone.

{{% lectures/walkthrough id="3" %}}
What weights give the untreated as much diabetes?
<!--slot-->

1.  Among those who take the medicine 29.5 in 100 have diabetes,
    among the others 10.7.

2.  Count each untreated person with diabetes more than once.

    29.5 / 10.7 = 2.75

3.  Count each one without it less than once.

    70.5 / 89.3 = 0.79

{{% lectures/result %}}

With these two weights the untreated have diabetes exactly as often as the
treated, 29.5 in 100.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

With several columns at once, no sum by hand will do: countless sets of weights
would balance them. **Entropy balancing** picks the set that stays closest to
counting everybody equally.[^6] A computer searches for it. We ask that the
untreated match the treated in age, sex, BMI, diabetes, heart disease and
smoking. The answer is then about those who take the medicine, the doctor's
own question.

{{% lectures/table id="tbl-balance" %}}

<div class="table-scroll">

| Average           | Take it | Model weights | Balanced |
|:------------------|--------:|--------------:|---------:|
| Age (years)       |    62.7 |          63.5 |     62.7 |
| BMI               |    31.6 |          32.2 |     31.6 |
| Diabetes (%)      |    29.5 |          31.7 |     29.5 |
| Heart disease (%) |    14.4 |          17.7 |     14.4 |
| Men (%)           |    47.1 |          44.4 |     47.1 |
| Smoke now (%)     |    17.0 |          17.0 |     17.0 |

</div>

<!--slot-->
Table 1: Averages among those who take the medicine, and among those who do not under two sets of weights. Only the last matches.
{{% /lectures/table %}}

As they come, only 11 in 100 of the
untreated have diabetes. Weights from the model come close but miss. The
balancing weights hit every figure in <a href="#tbl-balance" class="quarto-xref">Table 1</a>, as asked. Their largest is
also smaller, 10.3 times the average against
13.5.

Exact balance is a promise about the averages listed, and no more. It does not
create a man in his fifties with diabetes and heart disease who goes
without. It fills that gap by assuming that neighbouring kinds add up in a
simple way.

{{% lectures/deeper %}}
Entropy balancing and overlap balance, checked
<!--slot-->

We want weights \(p_i\) for the \(n\) untreated that add to 1, give each column
the target average <span class="lc-nowrap">\(m\),</span> and have the largest **entropy**,
<span class="lc-nowrap">\(-\sum p_i \ln p_i\).</span> Equal weights have the most. The answer has the form

$$p_i \propto \exp(\lambda' (x_i - m))$$

with one number \(\lambda\) per column. So instead of \(n\) weights we search
for a few numbers, by minimising

$$\ln \sum_{i} \exp(\lambda' (x_i - m))$$

whose slope is the weighted average of <span class="lc-nowrap">\(x_i - m\).</span> At the bottom the slope is
zero, which is balance. Dividing each column by its standard deviation changes
no weight and helps `optim`.

No solution exists if the target lies outside what the untreated can mix to:
with nobody untreated who has diabetes, no weights give 29 in 100.

The overlap weights balance exactly too, when the chances come from a logistic
regression, for every column in it.

Their largest gap is 4e-14,
zero up to rounding. Check the search too: entropy balancing leaves a largest
gap between average and target of
9e-08. The balanced untreated are worth 578
people, the model-weighted ones 449.

{{% lectures/code %}}

``` r
cols <- cbind(X[, -3], log_bmi = log(d$bmi))
mean_in <- function(k) {
  colSums(cols[A == k, ] * overlap[A == k]) / sum(overlap[A == k])
}
signif(mean_in(1) - mean_in(0), 2)
```

         age      men diabetes    heart  current   former  log_bmi 
     4.3e-14  1.6e-15  4.1e-15  8.8e-15  4.2e-16  1.3e-15  4.4e-16 

``` r
c(effective = c(model = ess(odds), balanced = ess(exact)))
```

       effective.model effective.balanced 
              448.8179           578.0439 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Each remedy moves us to a slightly different crowd. Which crowd?

<figure id="fig-who">
<img src="figures/fig-who-1.svg" alt="Dot chart in two panels, share with diabetes and share with heart disease, for five crowds. Everybody: 25 and 12 in 100. Those who take the medicine: 29 and 14. Kept after trimming: 14 and 7. Overlap weights: 14 and 6. Left out by trimming: 84 and 43." loading="lazy">
<figcaption>Figure 2: Whom each answer is about. The people whom trimming leaves out, at the bottom, are unlike the rest.</figcaption>
</figure>

The first four crowds in <a href="#fig-who" class="quarto-xref">Figure 2</a> are all sensible to ask about, and they are
not the same. The list of who is in the crowd belongs beside every answer.

{{% lectures/code %}}

``` r
on <- mean(d$diabetes[A == 1])
off <- mean(d$diabetes[A == 0])
with_it <- on / off
without_it <- (1 - on) / (1 - off)
c(on = on, off = off, with_it = with_it, without_it = without_it,
  check = weighted.mean(d$diabetes[A == 0],
    ifelse(d$diabetes[A == 0] == 1, with_it, without_it)))
```

            on        off    with_it without_it      check 
     0.2945247  0.1072089  2.7472042  0.7901908  0.2945247 

``` r
X <- with(d, cbind(age = age, men = sex == "male", bmi = bmi,
  diabetes = diabetes, heart = heart,
  current = smoking == "current", former = smoking == "former"))
# weights as equal as possible whose averages hit the target
balance <- function(X, target) {
  Z <- scale(X, center = target, scale = apply(X, 2, sd))
  share <- function(l) {
    w <- exp(drop(Z %*% l))
    w / sum(w)
  }
  fit <- optim(numeric(ncol(Z)),
    fn = function(l) log(sum(exp(Z %*% l))),
    gr = function(l) drop(share(l) %*% Z),
    method = "BFGS", control = list(reltol = 1e-14, maxit = 500))
  stopifnot(fit$convergence == 0)
  share(fit$par) * nrow(X) # average weight 1
}
target <- colMeans(X[A == 1, ])
exact <- balance(X[A == 0, ], target)
odds <- (e / (1 - e))[A == 0] # from the model, same question
averages <- rbind(
  take_it = target,
  as_they_come = colMeans(X[A == 0, ]),
  model = colSums(X[A == 0, ] * odds) / sum(odds),
  balanced = colSums(X[A == 0, ] * exact) / sum(exact))
round(t(averages), 3)
```

             take_it as_they_come  model balanced
    age       62.678       59.278 63.503   62.678
    men        0.471        0.553  0.444    0.471
    bmi       31.559       29.107 32.187   31.559
    diabetes   0.295        0.107  0.317    0.295
    heart      0.144        0.052  0.177    0.144
    current    0.170        0.251  0.170    0.170
    former     0.347        0.275  0.341    0.347

``` r
max(abs(averages["balanced", ] - target))
```

    [1] 9.069101e-08

{{% lectures/then %}}
Entropy balancing and overlap balance, checked
{{% /lectures/then %}}

``` r
crowds <- list("Everybody" = rep(1, n), "Take it" = A,
  "Trimmed: kept" = as.numeric(keep),
  "Overlap weights" = e * (1 - e),
  "Trimmed: left out" = as.numeric(!keep))
shares <- sapply(crowds, who)[c("diabetes", "heart"), ]
panel <- c("With diabetes (in 100)",
           "With heart disease (in 100)")
crowd <- data.frame(
  crowd = factor(rep(names(crowds), each = 2), rev(names(crowds))),
  what = factor(rep(panel, length(crowds)), panel),
  share = as.vector(shares))
ggplot(crowd, aes(share, crowd)) +
  geom_segment(aes(x = 0, xend = share, yend = crowd),
               colour = "grey70") +
  geom_point(size = 3, colour = teal) +
  geom_text(aes(label = sprintf("%.0f", share)), hjust = -0.6) +
  facet_wrap(~what, ncol = 1) +
  scale_x_continuous(limits = c(0, 100)) +
  labs(x = NULL, y = NULL)
```

{{% /lectures/code %}}

## A world where we know the truth

Which remedy comes closest? Real records cannot say, since the right answer is
unknown. So we **simulate**: invented patients, one number for how ill each is,
and a medicine that the sicker ones are far likelier to get. It lowers blood
pressure by 8 mm Hg on average, and by more in the
sicker ones. We run a study of 1,000 such patients
2,000 times.

<figure id="fig-sim">
<img src="figures/fig-sim-1.svg" alt="Three estimates of the change in blood pressure. Inverse probability weights average -7.8, with a long bar from -12.3 to -4.9 around the truth for everybody, minus 8. Trimmed averages -6.7 and overlap weights -6.8, both with bars about half as long, centred on their own crosses to the right of minus 8." loading="lazy">
<figcaption>Figure 3: Simulated patients, 2,000 studies. Dots are averages, bars hold 95 of every 100 studies, and each cross is the truth for that method’s own crowd. The dashed line is the truth for everybody.</figcaption>
</figure>

Comparing the groups as they come gives a change of
0.1 mm Hg, as if the medicine did nothing. <a href="#fig-sim" class="quarto-xref">Figure 3</a> shows the three weighted answers.

**Inverse probability weights** come close on average,
−7.8. But half the studies hold somebody who counts
for 57 or more, and single studies scatter
from −12.3 to −4.9
(95 in 100 of them).

**Trimming** and **overlap weights** cut that range to about half. Their
averages, −6.7 and −6.8,
are not −8. They are right about their own
crowds, where the truth is −6.7 and
−6.8.

Less noise was bought with another question, a bargain only if somebody asks
it.

{{% lectures/deeper %}}
Capping, and a medicine that works alike in everybody
<!--slot-->

A third habit is to **cap** (or truncate) the weights: every weight above the
99th percentile is set to it. Nobody leaves, but a capped person no longer
stands for enough people, so some of the difference between the groups comes
back. Here it gives −6.0, which is not the truth for
any crowd that we can name.[^7]

If the medicine lowered everybody's pressure by exactly 8, all crowds would
share one truth.

Then trimming and overlap weights are right on average, with typical misses of
1.0 and 0.8 mm Hg
against 2.1 for the inverse weights. Where the
effect differs, as in the main run, their misses of the answer for everybody
are 1.6 and 1.5,
against 2.0. In this world they still come closer.
With a larger study the noise would shrink and their bias would stay.

The simulation gives the model its true shape. Real chances have a shape that
nobody knows.

{{% lectures/code %}}

``` r
set.seed(51)
alike <- replicate(2000,
  one_study(effect = function(ill) rep(-8, length(ill))))
ways4 <- c("inverse", "trimmed", "overlap", "capped")
# typical miss: root of the mean squared distance from -8
miss <- function(runs) sqrt(rowMeans((runs[ways4, ] + 8)^2))
round(rbind(mean = rowMeans(alike[ways4, ]),
            spread = apply(alike[ways4, ], 1, sd),
            miss_alike = miss(alike),
            miss_differs = miss(studies)), 2)
```

                 inverse trimmed overlap capped
    mean           -7.87   -8.03   -8.04  -5.86
    spread          2.10    0.99    0.85   1.01
    miss_alike      2.11    0.99    0.85   2.36
    miss_differs    2.03    1.64    1.46   2.24

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
one_study <- function(n = 1000, effect = function(ill) -8 - 4 * ill) {
  ill <- rnorm(n) # 0 is average
  drug <- rbinom(n, 1, plogis(1 + 2 * ill))
  bp <- 150 + 8 * ill + drug * effect(ill) + rnorm(n, sd = 10)
  p <- fitted(suppressWarnings(glm(drug ~ ill, binomial)))
  gap <- function(w) {
    weighted.mean(bp[drug == 1], w[drug == 1]) -
      weighted.mean(bp[drug == 0], w[drug == 0])
  }
  inverse <- ifelse(drug == 1, 1 / p, 1 / (1 - p))
  c(crude = gap(rep(1, n)), inverse = gap(inverse),
    trimmed = gap(inverse * (p > 0.1 & p < 0.9)),
    overlap = gap(ifelse(drug == 1, 1 - p, p)),
    capped = gap(pmin(inverse, quantile(inverse, 0.99))),
    largest = max(inverse), kept = mean(p > 0.1 & p < 0.9))
}
set.seed(50) # invented patients
studies <- replicate(2000, one_study())
# the truth for each crowd, from a very large invented one
ill <- rnorm(1e6)
p <- plogis(1 + 2 * ill)
effect <- -8 - 4 * ill
truth <- c(inverse = -8,
  trimmed = mean(effect[p > 0.1 & p < 0.9]),
  overlap = weighted.mean(effect, p * (1 - p)))
found <- rowMeans(studies)
middle <- apply(studies, 1, quantile, c(0.025, 0.975))
round(rbind(found, middle), 2)
```

          crude inverse trimmed overlap capped largest kept
    found  0.11   -7.85   -6.69   -6.82  -6.00   79.28 0.67
    2.5%  -1.36  -12.35   -8.69   -8.62  -8.16   24.80 0.60
    97.5%  1.52   -4.90   -4.82   -5.12  -4.13  287.44 0.73

``` r
round(truth, 2)
```

    inverse trimmed overlap 
      -8.00   -6.67   -6.80 

``` r
median(studies["largest", ])
```

    [1] 56.9901

``` r
ways <- c(inverse = "Inverse\nprobability", trimmed = "Trimmed",
          overlap = "Overlap\nweights")
k <- names(ways)
sim <- data.frame(way = factor(ways, rev(ways)),
  found = found[k], low = middle[1, k], high = middle[2, k],
  own = truth[k])
ggplot(sim, aes(found, way)) +
  geom_vline(xintercept = -8, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = way),
               linewidth = 1, colour = teal) +
  geom_point(size = 3.5, colour = teal) +
  geom_point(aes(x = own), shape = 4, size = 4, stroke = 1.2,
             colour = brown) +
  labs(x = "Change in blood pressure (mm Hg)", y = NULL)
```

{{% lectures/then %}}
Capping, and a medicine that works alike in everybody
{{% /lectures/then %}}
{{% /lectures/code %}}

## Who counts for forty depends on a line we drew

One choice in our model was quiet. The effect of BMI on the chance was let
flatten as BMI rises. A straight line is just as usual to write.

<figure id="fig-line">
<img src="figures/fig-line-1.svg" alt="Two scatterplots of weight against BMI for those who take no medicine, weight on a ratio scale. With the flattening curve the largest weight is 44 and no point stands alone. With a straight line one point at a BMI of 130 reaches 281, far above and to the right of all others." loading="lazy">
<figcaption>Figure 4: The untreated, two models. Each dot is a person. With a straight line for BMI, one record far to the right counts for hundreds.</figcaption>
</figure>

With the straight line, the chance keeps climbing with BMI. One untreated record
has a BMI of 130, where the next highest in the table is
85. The line gives this person a chance
of 99.6 in 100 and therefore a count of 281
(<a href="#fig-line" class="quarto-xref">Figure 4</a>). That is 6 in every 100 of the
untreated crowd, resting on a line where there is hardly anybody to check it.

Our curve fits the records better, which is why we used it. Still, somebody
chose it.

{{% lectures/code %}}

``` r
straight <- update(model_takes, . ~ . - log(bmi) + bmi)
e2 <- fitted(glm(straight, binomial, d))
w2 <- ifelse(A == 1, 1 / e2, 1 / (1 - e2))
round(head(sort(w2[A == 0], decreasing = TRUE), 4))
```

    [1] 281  48  44  37

``` r
far <- which.max(w2 * (A == 0))
c(bmi = d$bmi[far], chance = e2[far], weight = w2[far],
  share = w2[far] / sum(w2[A == 0]), next_bmi = sort(d$bmi,
  decreasing = TRUE)[2])
```

             bmi   chance.495       weight        share     next_bmi 
    130.21000000   0.99643583 280.56994534   0.05842413  84.87000000 

``` r
shapes <- c("A curve that flattens", "A straight line")
two <- data.frame(bmi = rep(d$bmi[A == 0], 2),
  weight = c(w[A == 0], w2[A == 0]),
  model = factor(rep(shapes, each = sum(A == 0)), shapes))
ggplot(two, aes(bmi, weight)) +
  geom_point(colour = teal, alpha = 0.4) +
  facet_wrap(~model, ncol = 1) +
  scale_y_log10(breaks = c(1, 3, 10, 30, 100, 300)) +
  scale_x_continuous(breaks = seq(25, 125, 25)) +
  labs(x = "BMI", y = "People stood for")
```

{{% /lectures/code %}}

## What we tell the doctor

What can we say about people who nearly always, or always, take the medicine?
The same answers hold for a kind that rarely or never gets one.

{{% lectures/table %}}
<div class="table-scroll">

| Where the records are | What we can say                 |
|-----------------------|---------------------------------|
| Both roads common     | compare, if nothing is missing  |
| One road rare         | a shaky answer from a few       |
| One road never seen   | nothing without a model's guess |
| Left out by trimming  | nothing: not asked              |

</div>
<!--slot-->
Four places a patient can be.
{{% /lectures/table %}}

The honest ways out are to say that an answer is a model's guess, to name the
people left out, or to ask what the records can answer. A trial that draws lots,
where that would be fair to the patients, puts people on both roads.

We also hold back a number. The file does not say what anybody's pressure was
before treatment, a main reason for starting. So a difference in
deaths between these two groups is no effect of the medicine, however it is
weighted.

"So for some kinds of patient," says the doctor, "you have nobody to show me."

"For some I have a few, who count for many. For some, none. I would rather say
which."

{{% lectures/deeper %}}
For the analyst: the whole recipe with intervals
<!--slot-->

The recipe is the same for any outcome. Here it is death within nine years, to
show how far the number moves with the crowd. **These are not effects of the
medicine**: pressure before treatment, and much else, is not in the file.

{{% lectures/table %}}
<div class="table-scroll">

| Weights                  | Gap (points) | 95% interval |
|:-------------------------|-------------:|-------------:|
| As they come             |          4.9 |   2.2 to 7.4 |
| Inverse probability      |          0.6 |  -3.7 to 4.1 |
| Trimmed                  |          1.4 |  -1.6 to 4.0 |
| Overlap weights          |          1.1 |  -1.6 to 3.5 |
| Balanced (those treated) |          1.0 |  -2.8 to 4.7 |

</div>
<!--slot-->
Deaths within 9 years per 100, treated minus untreated, with bootstrap intervals.
{{% /lectures/table %}}

Each redraw fits the model and the weights again, so the intervals carry their
uncertainty, and applies the trimming rule anew. The survey's own weights are
not used, so all this speaks of these people and not of all US adults.

**For a report**: "Among 4,406 adults with high blood pressure, estimated
chances of treatment ran from 0.26 to 0.99, and the
largest inverse probability weight was 44. With overlap weights,
which describe patients for whom either choice was common, death within nine
years differed by 1.1 per 100 (95%
interval −1.6 to
3.5). Blood pressure before treatment was
not recorded, so this is not read as an effect of treatment."

Five crowds are shown side by side to teach. In a study, fix the crowd and the
rule before looking at any outcome, since picking the pleasing one is a way to
[fool yourself](/lectures/statistics/multiplicity/).

{{% lectures/code %}}

``` r
d$dead <- d$died == 1 & d$months <= 108
gaps <- function(d) {
  A <- d$treated
  e <- fitted(glm(model_takes, binomial, d))
  X <- with(d, cbind(age, sex == "male", bmi, diabetes, heart,
    smoking == "current", smoking == "former"))
  b <- rep(1, nrow(d))
  b[A == 0] <- balance(X[A == 0, ], colMeans(X[A == 1, ]))
  gap <- function(w) {
    100 * (weighted.mean(d$dead[A == 1], w[A == 1]) -
      weighted.mean(d$dead[A == 0], w[A == 0]))
  }
  inverse <- ifelse(A == 1, 1 / e, 1 / (1 - e))
  c("As they come" = gap(rep(1, nrow(d))),
    "Inverse probability" = gap(inverse),
    "Trimmed" = gap(inverse * (e > 0.1 & e < 0.9)),
    "Overlap weights" = gap(ifelse(A == 1, 1 - e, e)),
    "Balanced (those treated)" = gap(b))
}
estimate <- gaps(d)
set.seed(5)
again <- replicate(1000, gaps(d[sample(n, replace = TRUE), ]))
ends <- apply(again, 1, quantile, c(0.025, 0.975))
round(t(rbind(estimate, ends)), 1)
```

                             estimate 2.5% 97.5%
    As they come                  4.9  2.2   7.4
    Inverse probability           0.6 -3.7   4.1
    Trimmed                       1.4 -1.6   4.0
    Overlap weights               1.1 -1.6   3.5
    Balanced (those treated)      1.0 -2.8   4.7

{{% /lectures/code %}}
{{% /lectures/deeper %}}

We chose the columns and the shapes of the lines, and one such choice moved one
person's count from 18 to 281. We wrote the models by
hand. Could a machine do the boring part? That is
[A Machine for the Boring Part](/lectures/causal-inference/robust/).[^8]

[^1]: Westreich, D., & Cole, S. R. (2010). Invited commentary:
    positivity in practice. *American Journal of Epidemiology*, 171(6), 674-677.
    <https://doi.org/10.1093/aje/kwp436>

[^2]: Petersen, M. L., Porter, K. E., Gruber, S., Wang, Y., & van der
    Laan, M. J. (2012). Diagnosing and responding to violations in the
    positivity assumption. *Statistical Methods in Medical Research*, 21(1),
    31-54. <https://doi.org/10.1177/0962280210386207>

[^3]: Crump, R. K., Hotz, V. J., Imbens, G. W., & Mitnik, O. A. (2009).
    Dealing with limited overlap in estimation of average treatment effects.
    *Biometrika*, 96(1), 187-199. <https://doi.org/10.1093/biomet/asn055>

[^4]: Li, F., Thomas, L. E., & Li, F. (2019). Addressing extreme propensity
    scores via the overlap weights. *American Journal of Epidemiology*, 188(1),
    250-257. <https://doi.org/10.1093/aje/kwy201>

[^5]: Li, F., Morgan, K. L., & Zaslavsky, A. M. (2018). Balancing
    covariates via propensity score weighting. *Journal of the American
    Statistical Association*, 113(521), 390-400.
    <https://doi.org/10.1080/01621459.2016.1260466>

[^6]: Hainmueller, J. (2012). Entropy balancing for causal effects: a
    multivariate reweighting method to produce balanced samples in
    observational studies. *Political Analysis*, 20(1), 25-46.
    <https://doi.org/10.1093/pan/mpr025>

[^7]: On building weights and capping them: Cole, S. R., & Hernán, M. A.
    (2008). Constructing inverse probability weights for marginal structural
    models. *American Journal of Epidemiology*, 168(6), 656-664.
    <https://doi.org/10.1093/aje/kwn164>

[^8]: For more on positivity, see Hernán, M. A., & Robins, J. M. *Causal
    Inference: What If*. <https://miguelhernan.org/whatifbook>
