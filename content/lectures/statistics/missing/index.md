---
title: What the Blanks Know
description: >-
  One hospital seems to have patients with no cholesterol at all, and a trial in
  Ghana loses track of one patient in seven. How to find the blanks, what to put
  in them, and how to say what you had to assume.
date: 2021-02-06T00:00:00.000Z
weight: 150
tags:
  - missing-data
  - uncertainty
  - r
math: true
params:
  kind: lecture
---


The doctor has added up the cholesterol of the Swiss patients, divided, and got
zero. "A whole country without cholesterol," says the doctor. "We should all move
there." Then the doctor looks at the column a little longer. "How do you know
that anybody measured it?"

For once the doctor has asked it before **the statistician** upstairs could. The
Swiss file reached your desk at the heart clinic when [our formula went to three
other hospitals](/lectures/statistics/selection/), and it is not part of [our
own folder](/lectures/statistics/variation/).

## A hospital with no cholesterol

Our 303 patients are one part of the Heart Disease collection. The rest are
[real patients from three other places](/lectures/data/hospitals.csv), examined
in the 1980s: in Budapest, in Zurich and Basel (filed as Switzerland) and in
Long Beach, California. <a href="#fig-zeros" class="quarto-xref">Figure 1</a> shows the cholesterol that was written down.

<figure id="fig-zeros">
<img src="figures/fig-zeros-1.svg" alt="Four histograms. Cleveland and Budapest form humps between about 150 and 400 mg/dL. Switzerland is a single bar at zero holding all 123 patients. Long Beach has a bar of 49 at zero beside a hump of ordinary values." loading="lazy">
<figcaption>Figure 1: Cholesterol as recorded. The bars at zero are not measurements.</figcaption>
</figure>

All 123 Swiss patients have a zero, and so do
49 in Long Beach. No living person has a cholesterol of 0.
It is a code for "not measured", and a computer adds it up as cheerfully as
anything else.

{{% lectures/walkthrough id="1" %}}
What is the average cholesterol in Long Beach?
<!--slot-->

1.  193 patients have a number (7 cells are empty). The
    numbers add up to this many mg/dL.

    34,498

2.  Share that among all of them, zeros included.

    34,498 / 193 = 179

3.  Now leave out the 49 zeros. They add nothing to the
    total, only to the head count.

    34,498 / 144 = 240

{{% lectures/result %}}

The patients who were measured average 240 mg/dL. Counting
the zeros pulls this down to 179.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
lb <- other$chol[other$hospital == "longbeach"]
c(patients = length(lb), empty = sum(is.na(lb)),
  zeros = sum(lb == 0, na.rm = TRUE), sum = sum(lb, na.rm = TRUE))
```

    patients    empty    zeros      sum 
         200        7       49    34498 

``` r
c(with_zeros = mean(lb, na.rm = TRUE),
  measured = mean(lb[lb > 0], na.rm = TRUE))
```

    with_zeros   measured 
      178.7461   239.5694 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

An average of zero gets noticed. The Long Beach figure of
179 could easily pass. Blanks also dress up as 9, 99 or -9,
and our own 303 carry such disguises in a
[widely shared copy](/lectures/artificial-intelligence/introduction/) of their
file.

So before any sum we look for values that no patient could have, and empty those
cells, which leaves holes.

{{% lectures/code %}}

``` r
# the three other hospitals, and ours (cleveland.csv)
other <- read.csv("../../data/hospitals.csv")
ours <- read.csv("../../data/cleveland.csv")
table(other$hospital)
```

       budapest   longbeach switzerland 
            294         200         123 

``` r
table(other$hospital, zero = other$chol == 0, useNA = "ifany")
```

                 zero
                  FALSE TRUE <NA>
      budapest      271    0   23
      longbeach     144   49    7
      switzerland     0  123    0

``` r
library(ggplot2)
places <- c(cleveland = "Cleveland (ours)", budapest = "Budapest",
            switzerland = "Switzerland", longbeach = "Long Beach")
piles <- data.frame(
  chol = c(ours$chol, other$chol),
  at = c(rep("cleveland", nrow(ours)), other$hospital))
piles$at <- factor(places[piles$at], levels = places)
none <- aggregate(chol ~ at, data = piles,
                  FUN = function(x) sum(x == 0))
none <- none[none$chol > 0, ]
ggplot(piles, aes(chol)) +
  geom_histogram(binwidth = 20, center = 0, na.rm = TRUE) +
  geom_text(data = none, hjust = 0, vjust = 1.2,
            aes(x = 20, y = Inf, label = paste(chol, "zeros"))) +
  facet_wrap(~at, ncol = 1, scales = "free_y") +
  scale_y_continuous(breaks = function(l) pretty(l, 2),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Recorded cholesterol (mg/dL)", y = "Patients")
```

{{% lectures/then %}}
What is the average cholesterol in Long Beach?
{{% /lectures/then %}}

``` r
other$chol[which(other$chol == 0)] <- NA
other$trestbps[which(other$trestbps == 0)] <- NA
colSums(is.na(other[c("trestbps", "chol")]))
```

    trestbps     chol 
          60      202 

{{% /lectures/code %}}

## Three repairs that break something

The doctor has three repairs. Drop every patient with a hole (a
**complete case analysis**). Put the average of the others into each hole. Or
copy the patient's previous reading forward (**last value carried forward**). Each
of them damages something.

Real holes cannot show how much, so we make holes of our own, in values that we know. A real trial in
Kumasi, Ghana, followed 757 patients with high blood pressure at 32 health
centres and measured the systolic pressure (the upper number) at the start, after
6 months and after 12.[^1]

We take the 552 patients with all three readings and pretend that
they are everybody. Then we hide about 3 in 10 of their 12-month readings
ourselves, more often after a high reading at 6 months. We do it 1,000 times.

{{% lectures/table id="tbl-repairs" %}}
<div class="table-scroll">

| Repair             | Average | Spread | Link |
|:-------------------|--------:|-------:|-----:|
| Nothing hidden     |   137.1 |   18.1 | 0.40 |
| Drop the row       |   135.2 |   17.7 | 0.37 |
| Average for all    |   135.2 |   14.8 | 0.29 |
| Copy month 6       |   139.6 |   18.9 | 0.62 |
| Guess with scatter |   137.0 |   17.9 | 0.40 |

</div>
<!--slot-->
Table 1: The 12-month readings after each repair. Averages of 1,000 hidings of our own.
{{% /lectures/table %}}

In <a href="#tbl-repairs" class="quarto-xref">Table 1</a> spread is the standard deviation, and link the
[correlation](/lectures/biostatistics/cor/) with month 6.

Dropping the rows gives an average about
2 mm Hg too low, since we hid people who tend to stay high. Filling in that same
average cannot improve it, and it stacks 3 patients in 10 on one spot, so spread
and link both shrink. Copying month 6 errs the other way. A high reading tends to
come part of the way down at the next visit, and a copy does not let it.

A fourth repair predicts the hidden reading from month 6 with a straight line,
then adds as much scatter as real patients show around that line.

<figure id="fig-repairs">
<img src="figures/fig-repairs-1.svg" alt="Three scatter plots of the 12-month against the 6-month pressure. With the average for all, the filled values form a flat row. With month 6 copied, they form a straight diagonal line. With guesses with scatter, they form a cloud much like the real readings." loading="lazy">
<figcaption>Figure 2: One of our hidings, with what each repair made up shown as triangles.</figcaption>
</figure>

In <a href="#fig-repairs" class="quarto-xref">Figure 2</a> the guesses with scatter look like people, and they bring back
all three numbers. But they had an unearned advantage: we let the hiding depend
on something they could see.

{{% lectures/code %}}

``` r
ghana <- read.csv("../../data/ghana.csv") # a real trial
all3 <- ghana[complete.cases(
  ghana[c("sbp_0", "sbp_6", "sbp_12")]), ]
c(enrolled = nrow(ghana), all_three_readings = nrow(all3))
```

              enrolled all_three_readings 
                   757                552 

``` r
m6 <- all3$sbp_6    # month 6: we keep all of these
m12 <- all3$sbp_12  # month 12: we hide some
# chances of hiding that rise with z, 3 in 10 on average
hide_by <- function(z, share = 0.3, slope = 0.05) {
  a <- uniroot(function(a)
    mean(plogis(a + slope * (z - mean(z)))) - share,
    c(-20, 20))$root
  plogis(a + slope * (z - mean(z)))
}
repair <- function(gone) {
  line <- lm(m12 ~ m6, subset = !gone)
  noise <- rnorm(sum(gone), 0, sigma(line))
  guess <- predict(line, data.frame(m6 = m6[gone])) + noise
  list(mean = replace(m12, gone, mean(m12[!gone])),
       carry = replace(m12, gone, m6[gone]),
       guess = replace(m12, gone, guess))
}
# average, spread, and link with month 6
three <- function(y, x) c(mean(y), sd(y), cor(x, y))
once <- function(chance) {
  gone <- runif(length(chance)) < chance
  rbind(drop = three(m12[!gone], m6[!gone]),
        t(sapply(repair(gone), three, x = m6)))
}
```

``` r
set.seed(1)
high6 <- hide_by(m6) # more often after a high month 6
runs <- replicate(1000, once(high6))
found <- rbind(truth = three(m12, m6), apply(runs, 1:2, mean))
round(found, 2)
```

            [,1]  [,2] [,3]
    truth 137.05 18.12 0.40
    drop  135.22 17.69 0.37
    mean  135.22 14.80 0.29
    carry 139.57 18.85 0.62
    guess 136.98 17.91 0.40

``` r
knitr::kable(
  data.frame(
    c("Nothing hidden", "Drop the row", "Average for all",
      "Copy month 6", "Guess with scatter"),
    num(found[, 1], 1), num(found[, 2], 1), num(found[, 3], 2)),
  col.names = c("Repair", "Average", "Spread", "Link"),
  align = "lrrr", row.names = FALSE)
```

``` r
set.seed(2)
gone <- runif(length(m6)) < high6
one <- repair(gone)
kinds <- c("Average for all", "Month 6 copied",
           "Guess with scatter")
shown <- data.frame(
  m6 = rep(m6, 3), m12 = unlist(one, use.names = FALSE),
  repair = factor(rep(kinds, each = length(m6)), levels = kinds),
  cell = ifelse(rep(gone, 3), "filled in", "kept"))
ggplot(shown, aes(m6, m12, shape = cell, colour = cell)) +
  geom_point(alpha = 0.6, size = 1.6) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(17, 16)) +
  facet_wrap(~repair, ncol = 1) +
  labs(x = "Month 6 (mm Hg)", y = "Month 12 (mm Hg)",
       shape = NULL, colour = NULL)
```

{{% /lectures/code %}}

## Why a value is blank

A page of the clinic's book falls into a bucket of water. Which readings are
lost has nothing to do with the patients. Such readings are **missing completely
at random**.

Older people skip visits more often, say, and age is written down. Among people
of the same age, who comes is then a matter of chance. This is **missing at
random**, and in our experiment a high reading at month 6 played the part of
age.

People whose pressure is high that day may feel unwell and stay at home. Then,
even among patients who look alike on paper, the holes depend on the number that
is missing. That is **missing not at random**.

The middle name is easy to misread. "At random" there means left to chance once
you know what is written down.

<figure id="fig-stories">
<img src="figures/fig-stories-1.svg" alt="Three panels. When a page is lost by chance, dropping, filling in the average and guessing all sit on the truth, and copying is slightly high. When hiding follows month 6, only guessing sits on the truth. When hiding follows the missing value itself, no repair does: dropping, averaging and guessing are too low, copying less low." loading="lazy">
<figcaption>Figure 3: What each repair finds in 1,000 hidings of our own. A dot is the average, its line holds 95 results in 100, and the upright line is the truth.</figcaption>
</figure>

<a href="#fig-stories" class="quarto-xref">Figure 3</a> runs the three stories. After the page in the
water, dropping the rows costs only some precision. When the holes follow month 6, dropping goes wrong
and guessing works. When they follow the missing value itself, every repair
misses.

A real table cannot tell the last two apart. To know whether the absent patients
are higher than others with the same reading at month 6, you would need the very
readings that you do not have. Whoever treats values as missing at random is
assuming it and has to say so.

{{% lectures/deeper %}}
The three stories in symbols, and when dropping rows is safe
<!--slot-->

Let \(Y\) be the whole table as it should have been, split into the part we see,
<span class="lc-nowrap">\(Y_{obs}\),</span> and the part we do not, <span class="lc-nowrap">\(Y_{mis}\).</span> Let \(R\) mark which cells are
filled: 1 for seen, 0 for missing. The three stories are statements about the
chance of <span class="lc-nowrap">\(R\).</span>[^2]

<div class="table-scroll">

| Missing              | The chance of \(R\) depends on |
|:---------------------|:-------------------------------|
| completely at random | nothing in \(Y\)               |
| at random            | \(Y_{obs}\) only               |
| not at random        | \(Y_{mis}\) too                |

</div>

Rubin asked when the process behind \(R\) may be left out of the model
altogether. For likelihood and Bayesian methods the answer is: when the data are
missing at random, and the parameters of that process are separate from those
that we want.

**Dropping rows in a regression.** Take an outcome \(y\) and predictors <span class="lc-nowrap">\(x\),</span>
with \(R = 1\) for a complete row. Suppose the chance of a complete row depends
on <span class="lc-nowrap">\(x\),</span> and given \(x\) not on <span class="lc-nowrap">\(y\).</span> By Bayes' rule,

$$f(y \mid x, R = 1) = \frac{P(R = 1 \mid y, x)\; f(y \mid x)}{P(R = 1 \mid x)}$$

The two chances are equal by assumption and cancel, leaving <span class="lc-nowrap">\(f(y \mid x)\).</span> The
complete rows follow the same regression as everybody, and a model of the right
form can be fitted to them.[^3] Note what was
not assumed: nothing about *which* variable has the holes. A predictor may be
missing because of its own value, and dropping rows stays unbiased, as long as
the outcome plays no part. Precision is lost, and the average of \(y\) may well
be wrong.

Our hidings let us check. Regress month 12 on month 6 in the rows that are left,
1,000 times:

With nothing hidden the slope is 0.39. When the holes follow
month 6, the predictor, it is 0.39: the right line, although
the average of month 12 was wrong. When they follow month 12, the outcome, the
slope is 0.34.

{{% lectures/code %}}

``` r
line_in <- function(chance) {
  rowMeans(replicate(1000, {
    seen <- runif(length(chance)) >= chance
    coef(lm(m12 ~ m6, subset = seen))
  }))
}
set.seed(4)
slopes <- rbind(everybody = coef(lm(m12 ~ m6)),
                follows_month_6 = line_in(high6),
                follows_month_12 = line_in(high12))
round(slopes, 3)
```

                     (Intercept)    m6
    everybody             82.451 0.393
    follows_month_6       82.693 0.390
    follows_month_12      85.981 0.341

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(3)
chance <- rep(0.3, length(m12)) # the bucket of water
water <- replicate(1000, once(chance))
high12 <- hide_by(m12)          # high on the day, stays away
unwell <- replicate(1000, once(high12))
sapply(list(water = water, seen = runs, unseen = unwell),
       function(r) rowMeans(r[, 1, ]))
```

             water     seen   unseen
    drop  137.0578 135.2179 132.7305
    mean  137.0578 135.2179 132.7305
    carry 137.6401 139.5718 135.9045
    guess 137.0402 136.9762 133.3554

``` r
stories <- c("Lost by chance", "Depends on month 6",
             "Depends on the missing value")
repairs <- c("Drop the row", "Average for all",
             "Copy month 6", "Guess with scatter")
spread_of <- function(r, story) data.frame(
  story = story, repair = repairs, mid = rowMeans(r[, 1, ]),
  low = apply(r[, 1, ], 1, quantile, 0.025),
  high = apply(r[, 1, ], 1, quantile, 0.975))
dots <- rbind(spread_of(water, stories[1]),
              spread_of(runs, stories[2]),
              spread_of(unwell, stories[3]))
dots$story <- factor(dots$story, levels = stories)
dots$repair <- factor(dots$repair, levels = rev(repairs))
ggplot(dots, aes(mid, repair)) +
  geom_vline(xintercept = mean(m12), linewidth = 0.8) +
  geom_linerange(aes(xmin = low, xmax = high), linewidth = 0.9,
                 colour = "#0f7981") +
  geom_point(size = 2.8) +
  facet_wrap(~story, ncol = 1) +
  labs(x = "Average at month 12 (mm Hg)", y = NULL)
```

{{% lectures/then %}}
The three stories in symbols, and when dropping rows is safe
{{% /lectures/then %}}
{{% /lectures/code %}}

## Who disappears in Ghana

The trial's 32 health centres were split by lot. In one group patients got health
insurance. In the other they also got nurses trained to treat their pressure.

At 12 months there is no reading for 70 of the
389 patients with insurance only, and for
45 of the 368 with nurses.

<figure id="fig-who">
<img src="figures/fig-who-1.svg" alt="Dot plot of the share with no 12-month reading. Insurance only 18 in 100, with nurses 12. Cannot read 17, can read 11. Men 17, women 14. Missed the 6-month visit 41, came at 6 months 9." loading="lazy">
<figcaption>Figure 4: A missed visit at month 6 says most about who will be missing.</figcaption>
</figure>

So these blanks are unlike the page in the water (<a href="#fig-who" class="quarto-xref">Figure 4</a>). Among those who did
come at month 6, the ones who later vanished had averaged
143.2 mm Hg there, the ones who stayed
139.1.

We want the gap at 12 months between the groups, for patients who started at the
same pressure ([a line with a switch](/lectures/statistics/linear-model/)). Among
the 641 complete cases the nurse group ends
2.2 mm Hg lower, with plausible values from
6.2 lower to 1.8 higher (a 95%
confidence interval). The interval respects that lots were drawn for centres;
treating patients as separate draws would make it
[too narrow](/lectures/statistics/dependence/).

This is our own reanalysis, while the trial's planned analysis
uses every visit and reported 3.6 mm Hg in favour of the nurses (0.5 to 6.1).
[Randomise the Village](/lectures/community-epidemiology/trial/) shows how the two differ.

{{% lectures/code %}}

``` r
ghana$gone <- is.na(ghana$sbp_12)
table(ghana$arm, ghana$gone)
```

               
                FALSE TRUE
      insurance   319   70
      nurses      323   45

``` r
missed6 <- is.na(ghana$sbp_6)
tapply(ghana$sbp_6, list(ghana$arm, ghana$gone), mean,
       na.rm = TRUE)
```

                 FALSE     TRUE
    insurance 140.5708 142.9125
    nurses    137.5993 143.6952

``` r
split_by <- function(v, names, about) {
  share <- tapply(ghana$gone, v, mean)
  data.frame(about = about, group = names,
             share = 100 * as.vector(share[c("1", "0")]))
}
who <- rbind(
  split_by(as.numeric(ghana$arm == "insurance"),
           c("Insurance only", "With nurses"), "Group"),
  split_by(1 - ghana$literate,
           c("Cannot read", "Can read"), "Reading"),
  split_by(as.numeric(ghana$sex == "male"),
           c("Men", "Women"), "Sex"),
  split_by(as.numeric(missed6),
           c("Missed", "Came"), "Visit at month 6"))
who$about <- factor(who$about, levels = unique(who$about))
ggplot(who, aes(share, group)) +
  geom_point(size = 3.5) +
  geom_text(aes(label = round(share)), hjust = 0,
            nudge_x = 1.2) +
  facet_wrap(~about, ncol = 1, scales = "free_y") +
  scale_x_continuous(limits = c(0, 48)) +
  labs(x = "Without a 12-month reading, in 100", y = NULL)
```

``` r
# standard error with the 32 centres as the units
robust_se <- function(fit, centre) {
  X <- model.matrix(fit)
  w <- weights(fit)
  if (is.null(w)) w <- 1
  score <- rowsum(X * resid(fit) * w, centre)
  bread <- solve(crossprod(X * sqrt(w)))
  g <- nrow(score)
  n <- nrow(X)
  v <- bread %*% crossprod(score) %*% bread *
    g / (g - 1) * (n - 1) / (n - ncol(X))
  sqrt(diag(v))
}
# nurses minus insurance at month 12, equal pressure at start
analyse <- function(d, w = rep(1, nrow(d))) {
  d$w <- w
  fit <- lm(sbp_12 ~ arm + sbp_0, data = d, weights = w)
  centre <- d[rownames(model.frame(fit)), "centre"]
  c(gap = coef(fit)[["armnurses"]],
    se = robust_se(fit, centre)[["armnurses"]])
}
cc <- analyse(ghana)
cc_range <- cc[["gap"]] + c(-1, 1) * qt(0.975, 30) * cc[["se"]]
c(cc, low = cc_range[1], high = cc_range[2])
```

          gap        se       low      high 
    -2.196842  1.956687 -6.192930  1.799246 

``` r
naive <- lm(sbp_12 ~ arm + sbp_0, data = ghana)
confint(naive)["armnurses", ]
```

         2.5 %     97.5 % 
    -4.9634516  0.5697678 

{{% /lectures/code %}}

## Guess many times

Our fourth repair guessed once and then treated the guess like a measurement.
The sums that follow cannot tell the two apart, so they grow too sure.[^4]

The remedy is to make 50 copies of the table. In each, fill every hole with a
different plausible value, built from what patients like this one showed, their
scatter and our doubt about the rule we guess with. Analyse all 50 and combine
the answers. This is **multiple imputation**.

<figure id="fig-guesses">
<img src="figures/fig-guesses-1.svg" alt="Eight rows of dots. Each row spreads over a wide range of pressures, roughly 100 to 180 mm Hg. Rows of patients with a higher reading at month 6 lie somewhat further right, but much less far than their own reading." loading="lazy">
<figcaption>Figure 5: Fifty guesses for each of eight real patients with no 12-month reading. The triangle is their own reading at month 6.</figcaption>
</figure>

In <a href="#fig-guesses" class="quarto-xref">Figure 5</a> a blank has become a spread.

{{% lectures/deeper %}}
What goes into the guessing, and what our version ignores
<!--slot-->

Our rule draws on age, sex, literacy, town or country and the three readings, in
each group separately. The holes at months 6 and 12 are filled in turn, each
helping the other (**chained equations**). Each guess is borrowed from a real
patient with a close prediction (**predictive mean matching**), as for
[the costs of a trial](/lectures/health-economics/trial/).

The guessing rule must hold **everything that the analysis uses**, the
outcome included, and may hold more. Leave out the group, and patients
of both groups are guessed alike, which tends to pull the gap towards nothing. Extra
columns that predict the missing value, or the missingness, make "at random"
easier to believe. Here the reading at month 6 is such a column.

**Proper guesses.** `pmm` draws its rows again with replacement before fitting
the rule used for the holes ([the bootstrap](/lectures/statistics/bootstrap/)).
So the 50 tables differ in the rule as well as in the dice. **Chained
equations** fill one column from all the others and go round until the filling
settles.[^5] For a column of 0 and 1, such as literacy, borrowing a real
value keeps it 0 or 1.

**Clusters.** Patients of one centre resemble each other, and our rule does not
know in which centre a patient is. One simple remedy adds a switch for each
centre. Here are four rules, each with 50 tables:

<div class="table-scroll">

| Rule for guessing    | Gap, mm Hg | Standard error |
|:---------------------|-----------:|---------------:|
| By group (ours)      |       -2.1 |           1.85 |
| Group ignored        |       -2.0 |           1.84 |
| Month 6 left out     |       -2.0 |           1.89 |
| With centre switches |       -2.0 |           2.12 |

</div>

Here the choices move the gap very little, and the centre switches widen the
standard error. In a study with more holes such choices could matter a great
deal. Better tools
for clusters guess from a
[mixed model](/lectures/psychological-statistics/mixed/); ours is deliberately plain.

In a prediction study there is one more rule: learn the filling from the training
patients only, like every step that
[learns from data](/lectures/artificial-intelligence/workflow/).

{{% lectures/code %}}

``` r
pooled_gap <- function(make) {
  rubin(t(sapply(replicate(50, make(), simplify = FALSE),
                 analyse)))[c("gap", "se", "low", "high")]
}
no_group <- function() { # both groups guessed together
  full <- ghana
  full[cols] <- chained(full[cols])
  full
}
no_month6 <- function() {
  full <- ghana
  x <- setdiff(cols, "sbp_6")
  for (a in c("insurance", "nurses"))
    full[full$arm == a, x] <- chained(full[full$arm == a, x])
  full
}
switches <- function() {
  full <- ghana
  for (a in c("insurance", "nurses")) {
    part <- full[full$arm == a, ]
    on <- model.matrix(~ factor(part$centre))[, -1]
    colnames(on) <- paste0("centre", seq_len(ncol(on)))
    x <- setdiff(cols, "urban") # fixed within a centre
    full[full$arm == a, x] <- chained(cbind(part[x], on))[x]
  }
  full
}
set.seed(5)
variants <- rbind(
  no_group = pooled_gap(no_group),
  no_month6 = pooled_gap(no_month6),
  centre_switches = pooled_gap(switches))
round(variants, 2)
```

                      gap   se   low high
    no_group        -1.98 1.84 -5.76 1.80
    no_month6       -1.98 1.89 -5.87 1.90
    centre_switches -2.03 2.12 -6.38 2.32

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The 50 answers then have to become one, and five of them are enough to show
how.

{{% lectures/walkthrough id="2" %}}
How do five tables become one answer?
<!--slot-->

1.  In each table the nurse group ends lower, by this many mm Hg.

    1.63, 3.13, 2.24,

    2.44, 1.47,
    average 2.18

2.  Their standard errors are 1.79, 1.75, 1.73, 1.83, 1.94.
    Square them and average, which gives the doubt that a full table would have.

    3.28

3.  The variance of the five gaps is the doubt that the holes add.

    0.448

4.  Add them, the second enlarged a little because five tables are few, and take
    the square root.

    3.28 + 1.2 × 0.448 = 3.82, root
    1.95

{{% lectures/result %}}

The nurse group ends 2.2 mm Hg lower, with a standard
error of 2.0 mm Hg.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$T = W + \left(1 + \frac{1}{M}\right) B$$

<span class="lc-nowrap">\(W\):</span> doubt within a table. <span class="lc-nowrap">\(B\):</span> variance between tables. <span class="lc-nowrap">\(M\):</span> number of
tables. The standard error is <span class="lc-nowrap">\(\sqrt{T}\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
few <- each[1:5, ]
W <- mean(few[, "se"]^2)  # doubt within a table
B <- var(few[, "gap"])    # disagreement between tables
total <- W + (1 + 1 / 5) * B
c(gap = mean(few[, "gap"]), W = W, B = B, se = sqrt(total))
```

           gap          W          B         se 
    -2.1803195  3.2819320  0.4477342  1.9542807 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

These are **Rubin's rules**. Now with all 50 tables.

{{% lectures/takeaway %}}

The nurse group ends 2.1 mm Hg lower, with plausible values
from 5.9 lower to 1.7 higher. Complete
cases said 2.2. The interval has hardly narrowed, because
guessing cannot create readings that nobody took.

{{% /lectures/takeaway %}}

Those who later vanished from the nurse
centres had stood at 143.7 mm Hg at month 6, against
137.6 for those who stayed. With insurance only the
difference was small (142.9 against
140.6). The guesses remember this, hence the
small move.

Complete cases are not always wrong. If only the outcome has holes, and the
analysis already holds all that drives them, dropping rows gives no bias.[^6]
Ours left out month 6. [**Weighting**](/lectures/statistics/causal/) invents no
values, and lets each patient who came count also for similar ones who did not.
It gives much the same answer.

{{% lectures/deeper %}}
Rubin's rules, degrees of freedom, and why the doubt about the rule matters
<!--slot-->

Let table \(m\) give an estimate \(\hat{\theta}_m\) with variance <span class="lc-nowrap">\(U_m\).</span> The
pooled estimate is \(\bar{\theta} = \sum \hat{\theta}_m / M\). Its variance
splits by the law of total variance, \(E(\text{variance}) +
\text{variance}(E)\), where both are taken over the possible fillings:

$$W = \frac{1}{M}\sum U_m, \qquad B = \frac{\sum (\hat{\theta}_m - \bar{\theta})^2}{M - 1}$$

With endlessly many tables the total would be <span class="lc-nowrap">\(W + B\).</span> With <span class="lc-nowrap">\(M\),</span> the average
itself still wobbles with variance <span class="lc-nowrap">\(B/M\),</span> hence
<span class="lc-nowrap">\(T = W + (1 + 1/M)B\).</span>

The share of the doubt that comes from the holes is
<span class="lc-nowrap">\(\lambda = (1 + 1/M)B/T\).</span> The interval uses a t distribution whose degrees of
freedom shrink as \(\lambda\) grows, <span class="lc-nowrap">\(\nu_{old} = (M-1)/\lambda^2\).</span> With few
clusters that is too generous, and Barnard and Rubin's correction[^7]
blends it with the degrees of freedom of a complete table, <span class="lc-nowrap">\(\nu_c\):</span>

$$\nu_{obs} = \frac{\nu_c + 1}{\nu_c + 3}\, \nu_c (1 - \lambda)$$

$$\nu = \frac{\nu_{old}\, \nu_{obs}}{\nu_{old} + \nu_{obs}}$$

We take <span class="lc-nowrap">\(\nu_c = 30\),</span> the 32 centres less two groups. A related number, the
**fraction of missing information**, is
\((r + 2/(\nu + 3))/(r + 1)\) with <span class="lc-nowrap">\(r = (1 + 1/M)B/W\).</span> Here:

It is 0.14, about the share of patients without a 12-month reading
(0.15) or a little less, since other columns tell us
something about them. How many tables? A common rule
of thumb asks for at least as many as the percentage of patients with any
gap, here 28 in 100.

**Does it keep its promise?** A simulation where the truth is known: 100 values
from a bell curve with mean 0, 60 of them lost by chance. Three ways to fill:
once; 20 times with the average and spread fixed at those seen; 20 times with
the average and spread themselves redrawn from a bootstrap sample.

In 2,000 such studies, a "95%" interval caught the truth 72 times in 100 after one
filling, 88 with 20 fillings from a fixed rule, and
94 with the rule redrawn each time. The standard error of the last,
0.156, is close to 0.158, how
much the average of the 40 seen values really scatters. Imputation can give back
no more than they hold.

{{% lectures/code %}}

``` r
r <- (1 + 1 / 50) * mi[["B"]] / mi[["W"]]
fmi <- (r + 2 / (mi[["df"]] + 3)) / (r + 1)
c(lambda = mi[["lambda"]], df = mi[["df"]], fmi = fmi)
```

         lambda          df         fmi 
     0.07304934 26.04904895  0.13686903 

``` r
one_study <- function() {
  seen <- rnorm(40) # 60 more were lost
  fill <- function(M, redraw) {
    t(replicate(M, {
      from <- if (redraw) sample(seen, replace = TRUE) else seen
      full <- c(seen, rnorm(60, mean(from), sd(from)))
      c(gap = mean(full), se = sd(full) / sqrt(100))
    }))
  }
  once <- fill(1, FALSE)
  hit <- function(f) {
    p <- rubin(f, dfcom = 99)
    c(se = p[["se"]], hit = p[["low"]] < 0 && p[["high"]] > 0)
  }
  one_hit <- abs(once[[1, "gap"]]) < 1.98 * once[[1, "se"]]
  c(once = c(se = once[[1, "se"]], hit = one_hit),
    fixed = hit(fill(20, FALSE)), proper = hit(fill(20, TRUE)),
    est_seen = mean(seen))
}
set.seed(6)
studies <- replicate(2000, one_study())
kept <- rowMeans(studies)
round(kept, 3)
```

       once.se   once.hit   fixed.se  fixed.hit  proper.se proper.hit   est_seen 
         0.099      0.720      0.126      0.881      0.156      0.945      0.001 

``` r
sd(studies["est_seen", ]) # how much the 40 seen really scatter
```

    [1] 0.157603

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ghana$male <- as.numeric(ghana$sex == "male")
cols <- c("age", "male", "literate", "urban",
          "sbp_0", "sbp_6", "sbp_12")
# guesses for the NA in y, borrowed from 5 close patients
pmm <- function(y, X, donors = 5) {
  seen <- which(!is.na(y))
  again <- sample(seen, replace = TRUE) # doubt about the rule
  b_seen <- lm.fit(X[seen, ], y[seen])$coefficients
  b_new <- lm.fit(X[again, ], y[again])$coefficients
  old <- drop(X[seen, ] %*% b_seen)
  new <- drop(X[is.na(y), , drop = FALSE] %*% b_new)
  vapply(new, function(p) {
    near <- seen[order(abs(old - p))[1:donors]]
    y[near[sample.int(donors, 1)]]
  }, numeric(1))
}
# one column after another, several rounds
chained <- function(d, rounds = 10) {
  gap <- is.na(d)
  gappy <- names(d)[colSums(gap) > 0]
  for (v in gappy) # a first, crude filling
    d[gap[, v], v] <- sample(d[!gap[, v], v], sum(gap[, v]), TRUE)
  for (round in 1:rounds) for (v in gappy) {
    y <- replace(d[[v]], gap[, v], NA)
    X <- cbind(1, as.matrix(d[names(d) != v]))
    d[gap[, v], v] <- pmm(y, X)
  }
  d
}
# one complete copy of the trial, each group on its own
one_table <- function() {
  full <- ghana
  for (a in c("insurance", "nurses")) {
    mine <- full$arm == a
    full[mine, cols] <- chained(full[mine, cols])
  }
  full
}
```

``` r
set.seed(1)
tables <- replicate(50, one_table(), simplify = FALSE)
each <- t(sapply(tables, analyse))
round(head(each, 5), 2)
```

           gap   se
    [1,] -1.63 1.79
    [2,] -3.13 1.75
    [3,] -2.24 1.73
    [4,] -2.44 1.83
    [5,] -1.47 1.94

``` r
absent <- which(ghana$gone)
had6 <- absent[!is.na(ghana$sbp_6[absent])]
had6 <- had6[order(ghana$sbp_6[had6])]
pick <- c(had6[round(seq(1, length(had6), length.out = 6))],
          setdiff(absent, had6)[1:2])
said <- ifelse(is.na(ghana$sbp_6[pick]), "missed",
               round(ghana$sbp_6[pick]))
label <- paste0(LETTERS[1:8], ": ", said)
label <- factor(label, levels = rev(label))
guesses <- data.frame(
  who = rep(label, 50),
  value = unlist(lapply(tables, function(t) t$sbp_12[pick])))
own <- data.frame(who = label, value = ghana$sbp_6[pick])
ggplot(guesses, aes(value, who)) +
  geom_point(alpha = 0.3, size = 1.6,
             position = position_jitter(0, 0.2, seed = 1)) +
  geom_point(data = own, shape = 17, size = 4,
             colour = "#8a4b00", na.rm = TRUE) +
  labs(x = "Pressure (mm Hg)", y = "Patient: month 6")
```

``` r
rubin <- function(each, dfcom = 30) {
  M <- nrow(each)
  gap <- mean(each[, "gap"])
  W <- mean(each[, "se"]^2)
  B <- var(each[, "gap"])
  total <- W + (1 + 1 / M) * B
  lambda <- (1 + 1 / M) * B / total
  old <- (M - 1) / lambda^2
  obs <- (dfcom + 1) / (dfcom + 3) * dfcom * (1 - lambda)
  df <- old * obs / (old + obs)
  half <- qt(0.975, df) * sqrt(total)
  c(gap = gap, low = gap - half, high = gap + half,
    se = sqrt(total), W = W, B = B, df = df, lambda = lambda)
}
```

{{% lectures/then %}}
What goes into the guessing, and what our version ignores
{{% /lectures/then %}}
{{% lectures/then %}}
How do five tables become one answer?
{{% /lectures/then %}}

``` r
mi <- rubin(each)
round(mi, 3)
```

       gap    low   high     se      W      B     df lambda 
    -2.053 -5.855  1.748  1.849  3.171  0.245 26.049  0.073 

{{% lectures/then %}}
Rubin's rules, degrees of freedom, and why the doubt about the rule matters
{{% /lectures/then %}}
{{% /lectures/code %}}

## If the missing were worse off

"A nice story," says the doctor. "The ones who stay away from me are doing
badly."

Nobody can check that in these data, but we can work out how much worse they
would need to be to matter. Add some mm Hg to every guessed reading at month 12 in the 50 tables, and
analyse again. This is a **sensitivity analysis**.

{{% lectures/walkthrough id="3" %}}
What do 10 extra points do?
<!--slot-->

1.  Make only the absent patients of the nurse centres 10 mm Hg worse than
    guessed. They are this share of their group:

    45 / 368 = 0.122

2.  So the group's average rises by that share of 10.

    0.122 × 10 = 1.22 mm Hg

3.  The lead of the nurse group over the insurance group shrinks by as much.

    2.05 − 1.22 =
    0.83 mm Hg

{{% lectures/result %}}

The estimated gain falls from 2.1 to
0.8 mm Hg.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{change in gap} \approx \delta \times \text{share missing}$$

\(\delta\) is the shift added to the guesses.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
shifted <- function(add, who) {
  moved <- t(sapply(tables, function(t) {
    hit <- ghana$gone & t$arm %in% who
    t$sbp_12[hit] <- t$sbp_12[hit] + add
    analyse(t)
  }))
  rubin(moved)[c("gap", "low", "high")]
}
share <- lost[["nurses"]] / size[["nurses"]]
ten <- shifted(10, "nurses")
c(share = share, ten, by_hand = mi[["gap"]] + 10 * share)
```

         share        gap        low       high    by_hand 
     0.1222826 -0.8392451 -4.6728418  2.9943516 -0.8306603 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-tipping" class="quarto-xref">Figure 6</a> does this for every shift up to 20 mm Hg, in one group or in both.

<figure id="fig-tipping">
<img src="figures/fig-tipping-1.svg" alt="Three panels. Shifting only the nurse group raises the line from about -2 towards zero, which it crosses near 17 mm Hg. Shifting only the insurance group lowers it, and the whole band drops below zero near 10. Shifting both groups moves it only slightly downwards." loading="lazy">
<figcaption>Figure 6: The gap as guesses are made worse, with its 95% confidence interval as a band. Below zero favours the nurses.</figcaption>
</figure>

Shifting both groups alike changes little, since the two shifts largely cancel.
What matters is a difference between the groups in *why* people stay away. The
[bands](/lectures/data-visualization/uncertainty/) include zero almost everywhere, as the
first interval did.

{{% lectures/keynumber %}}
17 mm Hg
<!--slot-->

is how much worse than their look-alikes the absent patients of the nurse
centres alone would have to be for the estimated gain to vanish.

{{% /lectures/keynumber %}}

That is about one standard deviation of the readings. In the other direction, if only the absent with insurance were
10 mm Hg worse, the interval would clear zero in favour of
the nurses. The shift at which a conclusion changes is its **tipping point**.
Whether it is believable is for people who know the clinics.

{{% lectures/deeper %}}
Other routes: the shift in symbols, weighting, a mixed model
<!--slot-->

**The shift.** Write the reading of a missing patient as the guess under "at
random" plus <span class="lc-nowrap">\(\delta\).</span> This is a **pattern-mixture** model: those seen and
those missing may follow different distributions, and \(\delta\) says how
different. The data hold no information on <span class="lc-nowrap">\(\delta\).</span>

**Weighting.** Model the chance of being seen at 12 months, and count each
patient seen by one over that chance. It needs the chance to be right, and no
patient to have almost none.

The weights run from 1.0 to
3.0, so nobody stands for a crowd. The standard error
here treats them as known.

**A mixed model** takes all three readings as outcomes. Whoever has at least one
stays in, and no value is guessed. It assumes "at random" given the readings and
the group. Ours gives both groups the same average at the start, which lots make
reasonable, and lets centres differ, visit by visit.

**A check on our standard error**, by drawing whole centres again within each
group:

The redrawn centres give 1.99 mm Hg and the formula
1.96.

{{% lectures/table %}}
<div class="table-scroll">

| Route                | Gap, mm Hg | 95% interval |
|:---------------------|-----------:|-------------:|
| Complete cases       |       -2.2 |  -6.2 to 1.8 |
| Weighting            |       -2.4 |  -6.5 to 1.6 |
| Multiple imputation  |       -2.1 |  -5.9 to 1.7 |
| With centre switches |       -2.0 |  -6.4 to 2.3 |
| Mixed model          |       -2.1 |  -5.3 to 1.2 |

</div>
<!--slot-->
Five routes through the same blanks.
{{% /lectures/table %}}

All five say much the same: a small gap in favour of the nurses, with no clear
answer about its size.

Another route treats every blank as an unknown inside the model:
[Everything Unknown Is a Parameter](/lectures/bayesian-statistics/unknowns/).

{{% lectures/code %}}

``` r
ghana$seen <- !ghana$gone
ghana$visit6 <- !is.na(ghana$sbp_6)
known <- ghana[complete.cases(
  ghana[c("age", "literate", "sbp_0")]), ]
stay <- glm(seen ~ arm * (visit6 + literate + male + age +
                            urban + sbp_0),
            family = binomial, data = known)
w <- 1 / fitted(stay)
range(w[known$seen])
```

    [1] 1.028936 2.951455

``` r
ipw <- analyse(known[known$seen, ], w[known$seen])
ipw
```

          gap        se 
    -2.425539  1.973486 

``` r
long <- reshape(
  ghana[c("person", "centre", "arm", "sbp_0", "sbp_6", "sbp_12")],
  direction = "long", idvar = "person", v.names = "sbp",
  varying = c("sbp_0", "sbp_6", "sbp_12"),
  timevar = "month", times = c(0, 6, 12))
in_nurses <- long$arm == "nurses"
long$nurses6 <- as.numeric(long$month == 6 & in_nurses)
long$nurses12 <- as.numeric(long$month == 12 & in_nurses)
long$month <- factor(long$month)
library(lme4)
mix <- lmer(sbp ~ month + nurses6 + nurses12 + (1 | centre) +
              (1 | centre:month) + (1 | person), data = long)
mixed_gap <- summary(mix)$coefficients["nurses12", 1:2]
mixed_gap
```

      Estimate Std. Error 
     -2.065409   1.595469 

``` r
both <- ghana[!ghana$gone & !is.na(ghana$sbp_0), ]
by_centre <- split(both, both$centre)
arm_of <- sapply(by_centre, function(d) d$arm[1])
set.seed(7)
redrawn <- replicate(2000, {
  take <- unlist(lapply(split(names(by_centre), arm_of),
                        sample, replace = TRUE))
  d <- do.call(rbind, by_centre[take])
  coef(lm(sbp_12 ~ arm + sbp_0, data = d))[["armnurses"]]
})
c(bootstrap = sd(redrawn), formula = cc[["se"]])
```

    bootstrap   formula 
     1.988016  1.956687 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
steps <- 0:20
groups <- list("nurses", "insurance", c("insurance", "nurses"))
names(groups) <- c("Only the nurse group",
                   "Only the insurance group", "Both groups")
moved <- do.call(rbind, lapply(names(groups), function(g)
  data.frame(who = g, add = steps,
             t(sapply(steps, shifted, who = groups[[g]])))))
# the gap moves in a straight line, so solve for zero
per_mm <- shifted(1, "nurses")[["gap"]] - mi[["gap"]]
tip <- -mi[["gap"]] / per_mm
clear <- uniroot(function(a) shifted(a, "insurance")[["high"]],
                 c(0, 30), tol = 0.01)$root
c(nurses_gain_gone = tip, insurance_interval_clear = clear)
```

            nurses_gain_gone insurance_interval_clear 
                   16.911683                 9.797852 

``` r
moved$who <- factor(moved$who, levels = names(groups))
ggplot(moved, aes(add, gap)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 1.1) +
  facet_wrap(~who, ncol = 1) +
  labs(x = "mm Hg added to the guesses", y = "Gap (mm Hg)")
```

{{% lectures/then %}}
Other routes: the shift in symbols, weighting, a mixed model
{{% /lectures/then %}}
{{% /lectures/code %}}

## A paragraph for the report

"So the blanks do know something," says the doctor. "Something about who they
are," says the statistician. "Very little about what they would have said."

The doctor wants a paragraph for the report. Guidance for
observational studies asks it to say how many are missing and why, what was done
and assumed, what follows if the assumption is wrong, and what complete cases
gave. The best repair comes earlier, by ringing the patient who did not come.

> At 12 months 115 of 757 patients have no reading,
> more of them with insurance only, and we do not know why they stayed away. We
> filled the gaps 50 times, assuming that patients who look alike on paper fared
> alike whether they came or not. The nurse group ends 2.1
> mm Hg lower (from 5.9 lower to 1.7
> higher), and complete cases alone give 2.2. We cannot show
> a gain, nor that there is none. The estimate would vanish if the absent patients
> of the nurse centres alone were about 17 mm Hg worse than they look.

[^1]: Ogedegbe, G., Plange-Rhule, J., Gyamfi, J., and others (2018). Health
    insurance coverage with or without a nurse-led task shifting strategy for
    hypertension control: a pragmatic cluster randomized trial in Ghana. *PLOS
    Medicine*, 15(5), e1002561. <https://doi.org/10.1371/journal.pmed.1002561>
    The authors' data are public under CC0:
    <https://zenodo.org/records/4949370>.

[^2]: Rubin, D. B. (1976). Inference and missing data. *Biometrika*, 63(3),
    581-592. <https://doi.org/10.1093/biomet/63.3.581>

[^3]: Carpenter, J. R., & Smuk, M. (2021). Missing data: a statistical
    framework for practice. *Biometrical Journal*, 63(5), 915-947.
    <https://doi.org/10.1002/bimj.202000196>

[^4]: Sterne, J. A. C., White, I. R., Carlin, J. B., and others (2009).
    Multiple imputation for missing data in epidemiological and clinical
    research: potential and pitfalls. *BMJ*, 338, b2393.
    <https://doi.org/10.1136/bmj.b2393>

[^5]: White, I. R., Royston, P., & Wood, A. M. (2011). Multiple imputation
    using chained equations: issues and guidance for practice. *Statistics in
    Medicine*, 30(4), 377-399. <https://doi.org/10.1002/sim.4067>

[^6]: Lee, K. J., Tilling, K. M., Cornish, R. P., and others (2021). Framework
    for the treatment and reporting of missing data in observational studies:
    the TARMOS framework. *Journal of Clinical Epidemiology*, 134, 79-88.
    <https://doi.org/10.1016/j.jclinepi.2021.01.008>

[^7]: Barnard, J., & Rubin, D. B. (1999). Small-sample degrees of freedom
    with multiple imputation. *Biometrika*, 86(4), 948-955.
    <https://doi.org/10.1093/biomet/86.4.948>
