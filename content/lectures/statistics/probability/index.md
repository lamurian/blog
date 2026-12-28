---
title: The Same Day
description: >-
  Two children of one family fall ill with measles on the same day, and the
  doctor says that cannot be chance. To find out, we count every pair of
  children, and learn what a probability is on the way.
date: 2020-11-07T00:00:00.000Z
weight: 20
tags:
  - probability-theory
  - infectious-disease
  - r
math: true
params:
  kind: lecture
---


The doctor has borrowed an old register and will not give it back. It comes from
Hagelloch, a German village where measles went from house to house at the end of
1861, and it lists 188 children in 69 families, with the day each
first felt ill.[^1] Of those children, 12 died. Every
line is somebody's child, and we will count with care.

The doctor sees the patients at the heart clinic where you look after the
numbers, and the statistician has an office upstairs ([the first
chapter](/lectures/statistics/variation/) introduces them both). Measles is not
their line of work.

Late one afternoon the doctor puts a finger on two lines. One family, two
children, first ill on the same day.

"That," says the doctor, "cannot be chance."

{{% lectures/code %}}

``` r
measles <- read.csv("../../data/measles.csv")
measles$day <- as.Date(measles$prodrome) # first symptoms
n <- nrow(measles)
# one child fell ill weeks after all the others
main <- measles$day[measles$day < as.Date("1862-01-01")]
span <- as.numeric(diff(range(main))) + 1
c(children = n, days = span, died = sum(measles$death != ""))
```

    children     days     died 
         188       47       12 

{{% /lectures/code %}}

## One chance in two thousand

The doctor has a sum to prove it. From the first child to fall ill, on
30 October, to the last, on 15 December, are
47 days. (One more child fell ill in January. We leave that one out when we
count days.) So the chance that one child falls ill on a given day is 1 in
47. For two children, multiply 1 in 47 by 1 in 47, which gives
1 in 2,209.

"Which day," asks the statistician, who has come downstairs for coffee, "did you
have in mind?"

The sum gives the chance that both children fall ill on one day named in
advance. The doctor named no day. Any of the 47 would have raised the same
eyebrow, so together they make 1 in 47.

That is 47 times less astonishing and still not right, for two reasons. The
sum treats every day as equally likely, which <a href="#fig-days" class="quarto-xref">Figure 1</a> denies. And nobody named
the family either.

<figure id="fig-days">
<img src="figures/fig-days-1.svg" alt="Bar chart of the number of children first ill on each day from late October to mid December 1861. A few children a day at first, a tall group around 21 November, a taller one around 1 December, then a tail." loading="lazy">
<figcaption>Figure 1: Some days were far busier than others. The busiest brought 20 children. The late case in January is left out.</figcaption>
</figure>
{{% lectures/code %}}

``` r
c(one_named_day = 1 / span^2, any_of_the_days = span * (1 / span^2))
```

      one_named_day any_of_the_days 
       0.0004526935    0.0212765957 

``` r
library(ggplot2)
ggplot(data.frame(day = main), aes(day)) +
  geom_bar() +
  scale_x_date(breaks = as.Date(c("1861-11-01", "1861-11-15",
                                  "1861-12-01", "1861-12-15")),
               labels = c("1 Nov", "15 Nov", "1 Dec", "15 Dec")) +
  labs(x = "Day of first symptoms", y = "Children")
```

{{% /lectures/code %}}

## Put every pair in a hat

To do sums with chance we must say what a chance is a chance *of*. Picture every
way things could have turned out, each as easy to draw as any other. The
**probability** of an event is the share of those ways in which it happens. A
course on biostatistics
[draws one patient from a hat](/lectures/biostatistics/data/#chance-is-counting-patients).
Here the hat holds every possible pair of children.

That full list is the **sample space**. An **event** is any part of it, such as
all the pairs who share a day.

{{% lectures/walkthrough id="1" %}}
How often do two children share their first day?
<!--slot-->

1.  Count the pairs. Each of 188 children can be paired with 187 others,
    which counts every pair twice.

    188 × 187 / 2 = 17,578

2.  Count the pairs who share a day. The busiest day alone, with
    20 children, holds this many.

    20 × 19 / 2 = 190

3.  Do the same for every day, add up, and divide by all the pairs.

    855 / 17,578 = 4.9%

{{% lectures/result %}}

About 5 pairs in 100 fell ill on the same day.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$P(\text{same day}) = \frac{\text{pairs on the same day}}{\text{all pairs}}$$

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

The number can be read in two ways. Draw a pair, put it back and draw again, many
thousands of times, and the share of same-day pairs settles near
4.9%. This is probability as what happens **in the long
run**. The other reading is a **degree of belief**, how sure you are of something that
happens only once, such as that one of the two children on the doctor's page
caught measles from the other.

That is far more than 1 in 47, and a drawing shows why. Line the children
up in the order they fell ill, along the bottom of a square and again up its side. Every point inside is
one way of drawing a child and then a child (<a href="#fig-square" class="quarto-xref">Figure 2</a>).

<figure id="fig-square">
<img src="figures/fig-square-1.svg" alt="Two squares, each with shaded blocks along the diagonal. In the left square the blocks differ in size, several of them large. In the right square the blocks are many, small and all alike, and cover much less area." loading="lazy">
<figcaption>Figure 2: Shaded, the draws where both children share a day. Left, the 47 days as they were; right, an invented village with equal days.</figcaption>
</figure>

Shade covers 5.4% of the left square and
2.1% of the right one. A day twice as busy makes a block with
four times the area, so unequal days make a match **more** likely, never less.
(These squares let one child be drawn twice. Without that, the left share is the
4.9% we counted.)

{{% lectures/deeper %}}
The rules, built from two
<!--slot-->

Take a sample space \(\Omega\) of equally likely outcomes. The probability of an
event \(A\) is the share of outcomes in it. Two facts follow at once, and they
are all we need:

1.  <span class="lc-nowrap">\(0 \le P(A) \le 1\),</span> and <span class="lc-nowrap">\(P(\Omega) = 1\).</span>
2.  If \(A\) and \(B\) cannot both happen, <span class="lc-nowrap">\(P(A \text{ or } B) = P(A) + P(B)\).</span>

(Kolmogorov's axioms take these as the starting point, so that they hold where
outcomes are not equally likely, and add a version of the second for endless
lists of events.)

**Not.** \(A\) and "not \(A\)" cannot both happen and fill <span class="lc-nowrap">\(\Omega\),</span> so
<span class="lc-nowrap">\(P(\text{not } A) = 1 - P(A)\).</span>

**Or.** "\(A\) or \(B\)" is \(A\) together with the part of \(B\) outside <span class="lc-nowrap">\(A\),</span>
and \(B\) is that part together with "\(A\) and \(B\)". Hence

$$\begin{aligned} P(A \text{ or } B) ={} & P(A) + P(B) \\
& - P(A \text{ and } B) \end{aligned}$$

**And.** The **conditional probability** of \(A\) given \(B\) is the share of
\(B\) that is also <span class="lc-nowrap">\(A\):</span>

$$P(A \mid B) = \frac{P(A \text{ and } B)}{P(B)}$$

Turned round, \(P(A \text{ and } B) = P(A \mid B)\,P(B)\). The two events are
**independent** when <span class="lc-nowrap">\(P(A \text{ and } B) = P(A)\,P(B)\),</span> which is the same as
\(P(A \mid B) = P(A)\) when <span class="lc-nowrap">\(P(B) > 0\).</span>

**In parts.** Splitting \(A\) by whether \(B\) happens gives the law of **total
probability**:

$$\begin{aligned} P(A) ={} & P(A \mid B)\,P(B) \\
& + P(A \mid \text{not } B)\,P(\text{not } B) \end{aligned}$$

Both rules can be checked on our pairs, with \(A\) for "same day" and \(B\) for
"one family". Counted directly, "\(A\) or \(B\)" is
6.13% of all pairs, and the rule gives
6.13%. In parts, \(P(A)\) comes to
4.86%, the
4.86% we counted.

**Two by two is not all together.** Take three children and \(c\) equally likely
days, and let \(A_{12}\) mean that children 1 and 2 share a day. Then
\(P(A_{12}) = 1/c\) and \(P(A_{12} \text{ and } A_{13}) = 1/c^2\): the two are
independent, and so is any other two of the three events. Yet if \(A_{12}\) and
\(A_{13}\) happen, \(A_{23}\) must:

$$P(A_{12} \text{ and } A_{13} \text{ and } A_{23}) = \frac{1}{c^2}$$

Full (**mutual**) independence would need <span class="lc-nowrap">\(1/c^3\).</span> With unequal days even two
events that share a child are no longer independent: with \(p_d\) the chance of
day <span class="lc-nowrap">\(d\),</span> the chance of both is <span class="lc-nowrap">\(\sum p_d^3\),</span> which is at least
<span class="lc-nowrap">\((\sum p_d^2)^2\).</span> For our days that is 0.0039 against
0.0029.

**Two readings.** The rules hold whether a probability means a long-run share or a
degree of belief. Statisticians differ on which meaning to use where, not on the
arithmetic.

{{% lectures/code %}}

``` r
a <- same_day
b <- measles$family[first] == measles$family[second]
c(or = mean(a | b), by_rule = mean(a) + mean(b) - mean(a & b))
```

            or    by_rule 
    0.06132666 0.06132666 

``` r
c(total = mean(a),
  in_parts = mean(a[b]) * mean(b) + mean(a[!b]) * mean(!b))
```

         total   in_parts 
    0.04864035 0.04864035 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
pairs <- combn(n, 2) # every pair of children, each once
first <- pairs[1, ]
second <- pairs[2, ]
same_day <- measles$day[first] == measles$day[second]
c(pairs = ncol(pairs), same_day = sum(same_day))
```

       pairs same_day 
       17578      855 

``` r
mean(same_day)
```

    [1] 0.04864035

``` r
share <- as.numeric(table(main)) / length(main) # a day's share
c(as_it_was = sum(share^2), equal_days = 1 / span)
```

     as_it_was equal_days 
    0.05424805 0.02127660 

``` r
ends <- cumsum(share)
equal <- (1:span) / span
blocks <- rbind(
  data.frame(world = "As it was", from = c(0, head(ends, -1)),
             to = ends),
  data.frame(world = "Equal days (invented)",
             from = c(0, head(equal, -1)), to = equal))
ggplot(blocks) +
  geom_rect(aes(xmin = from, xmax = to, ymin = from, ymax = to),
            fill = "#0f7981") +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
           fill = NA, colour = "grey55") +
  facet_wrap(~world) +
  coord_equal(expand = FALSE, clip = "off") +
  labs(x = "First child drawn", y = "Second child drawn") +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank(),
        panel.spacing = unit(1.4, "lines"))
```

{{% lectures/then %}}
The rules, built from two
{{% /lectures/then %}}
{{% /lectures/code %}}

## With enough children, a match is certain

With the register open, the doctor could have stopped at any two lines, so we ask
what the chance is that **at least two** of several children share a day.

Let the computer try it. Draw a handful of the 188 children at random, look for
a shared day, and repeat many times. Then do the same in the invented village.

<figure id="fig-birthday">
<img src="figures/fig-birthday-1.svg" alt="Two curves rising from near zero towards 100 per cent as the number of children drawn goes from 2 to 20. The solid curve for the real days rises faster than the dashed curve for equal days. It passes 50 per cent at about 6 children, the dashed one at about 9." loading="lazy">
<figcaption>Figure 3: A handful of children makes a match likely. Simulated, 20,000 draws a point. Dashed, an invented village with 47 equally likely days.</figcaption>
</figure>

With a handful of 6, a shared day is already more likely than not, at
53%. With equal days it would take 9. At 14 the
chance is 99%, and with all 188 children a match cannot fail,
because there are more children than days.

{{% lectures/takeaway %}}

That two named children fall ill on one named day has a chance of 1 in
2,209. Among 6 children drawn from the register, some two share
some day more often than not (53%).

{{% /lectures/takeaway %}}

Pairs pile up much faster than children, since 6 children make
15 pairs and 20 make
190. It is the old surprise that among 23 people two
probably share a birthday.[^2]

{{% lectures/deeper %}}
The birthday sum, with and without equal days
<!--slot-->

**Equal days.** With \(c\) days and \(k\) children, the second child must miss
one taken day, the third two, and so on:

$$P(\text{no match}) = \prod_{i=1}^{k-1} \left(1 - \frac{i}{c}\right)$$

For small <span class="lc-nowrap">\(x\),</span> <span class="lc-nowrap">\(\log(1 - x) \approx -x\).</span> Adding the logarithms gives

$$P(\text{no match}) \approx \exp\left(-\frac{k(k-1)}{2c}\right)$$

Setting this to one half gives \(k \approx 1.2\sqrt{c}\) children for an even
chance. R has the exact sum built in as `pbirthday()`.

**Unequal days.** If two children draw their days independently, and day \(d\)
has chance <span class="lc-nowrap">\(p_d\),</span> the chance of a match is <span class="lc-nowrap">\(\sum p_d^2\).</span> Write
<span class="lc-nowrap">\(p_d = 1/c + e_d\),</span> where the \(e_d\) add to 0:

$$\sum_d p_d^2 = \frac{1}{c} + \sum_d e_d^2 \ge \frac{1}{c}$$

It equals \(1/c\) only if every day is equally likely.

For our 47 days the rule of thumb says
8.2 children, and the exact sum first passes one half at
9.

**An exact check of the solid curve.** We draw \(k\) different children from the
\(n\) in the register. No match means \(k\) different days with one child from
each. With \(n_d\) children on day <span class="lc-nowrap">\(d\),</span>

$$P(\text{no match}) = \frac{e_k}{\binom{n}{k}}$$

where \(e_k\) adds up the product \(n_d\) over every set of \(k\) days. Taking in
one day at a time computes it in a few lines.

With 6 children the exact chance is
53.6%, and the simulation gave
53.1%.

{{% lectures/code %}}

``` r
e <- c(1, rep(0, 20)) # e_0 to e_20
for (m in table(onset)) e[-1] <- e[-1] + m * e[-21]
exact <- 1 - e[birthday$k + 1] / choose(n, birthday$k)
k <- birthday$k %in% c(2, half, big)
rbind(k = birthday$k[k], simulated = birthday$real[k],
      exact = exact[k])
```

                    [,1]      [,2]       [,3]
    k         2.00000000 6.0000000 14.0000000
    simulated 0.04470000 0.5313000  0.9934500
    exact     0.04864035 0.5359794  0.9926649

``` r
# equal days: the rule of thumb and the built-in sum
c(rule = 1.2 * sqrt(span), exact = qbirthday(0.5, span))
```

        rule    exact 
    8.226786 9.000000 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
onset <- as.integer(measles$day)
chance <- function(k, days) {
  mean(replicate(20000, anyDuplicated(days(k)) > 0))
}
set.seed(1861)
birthday <- data.frame(k = 2:20)
birthday$real <- sapply(birthday$k, chance,
                        days = function(k) sample(onset, k))
birthday$equal <- sapply(birthday$k, chance,
  days = function(k) sample(span, k, replace = TRUE))
long <- data.frame(k = birthday$k,
  share = c(birthday$real, birthday$equal),
  world = rep(c("As it was", "Equal days"), each = nrow(birthday)))
ggplot(long, aes(k, share, linetype = world, colour = world)) +
  geom_hline(yintercept = 0.5, colour = "grey70") +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(labels = function(v) paste0(100 * v, "%")) +
  labs(x = "Children drawn", y = "At least one shared day",
       colour = NULL, linetype = NULL)
```

{{% lectures/then %}}
The birthday sum, with and without equal days
{{% /lectures/then %}}
{{% /lectures/code %}}

## Does it matter that they are one family?

"Some pair somewhere, I grant you," says the doctor. "But these two live under
one roof."

Answering that needs the chance of one thing **given** that we know another, so
we sort all the pairs by family and by day (<a href="#tbl-family" class="quarto-xref">Table 1</a>).

{{% lectures/table id="tbl-family" %}}
<div class="table-scroll">

| Children from |  Pairs | Same day | Share |
|:--------------|-------:|---------:|------:|
| One family    |    234 |       11 |  4.7% |
| Two families  | 17,344 |      844 |  4.9% |
| All pairs     | 17,578 |      855 |  4.9% |

</div>
<!--slot-->
Table 1: Pairs from one family share the day about as often as other pairs.
{{% /lectures/table %}}

A share taken inside one row like this is a **conditional probability**, here the
chance of a shared day given one family. When knowing one thing leaves the
chance of another where it was, the two are **independent**. Multiplying gives a
second way to check that.

{{% lectures/walkthrough id="2" %}}
What would we count if family and day had nothing to do with each other?
<!--slot-->

1.  Find the share of pairs from one family.

    234 / 17,578 = 1.33%

2.  For independent events, the chance of both is one chance times the other.

    1.33% × 4.86% = 0.065%

3.  Turn that share back into pairs.

    0.065% of 17,578 = 11.4

{{% lectures/result %}}

We would expect about 11 pairs from one family
on the same day. The register holds 11.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$P(A \text{ and } B) = P(A)\,P(B)$$

This holds only when \(A\) and \(B\) are independent.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

For the *same day*, then, family makes next to no difference here, with two
cautions. There are only 11 such pairs, so a modest difference
could hide in them. And the pairs are built from 188 children, each used
187 times. They are not 17,578 separate observations, so we
put no p-value or interval on them as if they were.

{{% lectures/code %}}

``` r
same_family <- measles$family[first] == measles$family[second]
counts <- table(same_family, same_day)
counts
```

               same_day
    same_family FALSE  TRUE
          FALSE 16500   844
          TRUE    223    11

``` r
rows <- list(same_family, !same_family, TRUE | same_day)
knitr::kable(data.frame(
  c("One family", "Two families", "All pairs"),
  sapply(rows, function(r) num(sum(r))),
  sapply(rows, function(r) num(sum(same_day[r]))),
  sapply(rows, function(r) pct(mean(same_day[r]), 1))),
  col.names = c("Children from", "Pairs", "Same day", "Share"),
  align = "lrrr")
```

{{% /lectures/code %}}

## A fortnight tells another story

We would be surprised if measles did not care who shares a home, so we ask about
a fortnight instead of a day.

Of the pairs from one family, 98% fell ill within 14 days of each
other. Of the other pairs, 83%. Knowing the family moves this chance a
long way, so these two events are **not** independent. <a href="#fig-gap" class="quarto-xref">Figure 4</a> shows where the
difference sits.

<figure id="fig-gap">
<img src="figures/fig-gap-1.svg" alt="Two lines showing the share of pairs for each number of days between first symptoms, from 0 to 25. The line for one family has a hump at 1 to 3 days and another at 9 to 12 days, then drops to almost nothing after 15 days. The line for two families declines smoothly with a long tail." loading="lazy">
<figcaption>Figure 4: Children of one family bunch a few days apart, and again about ten days apart. The same day, at the far left, is nothing special.</figcaption>
</figure>

Measles needs time to get from one child to the next. A review of household
outbreaks puts the average, from first symptoms to first symptoms, near 12
days.[^3] So a child who catches it from a brother or sister usually falls ill
more than a week later, which fits the second hump. The first fits children who
caught it at about the same time from somebody else. Who gave it to whom is a
[story of its own](/lectures/community-epidemiology/transmission/).

Independence belongs to a pair of *events*, so the same two children can be in
events that are independent and in others that are not. The gap between
98% and 83% could in principle be luck, and that can be
checked without pretending that the pairs are separate.

{{% lectures/deeper %}}
Judging the difference by shuffling
<!--slot-->

If family had nothing to do with timing, the 188 days could as well have been
dealt to the children in any order. So deal them again, 10,000 times, keep the
families as they are, and each time work out the share among the
234 family pairs. No pair is assumed independent of another: a shuffle
keeps every overlap.

The share of dealings at least as close-knit as the register, counting the
register as one of them, is a one-sided **p-value**: the chance of a result at
least this extreme *if* family had nothing to do with the days.

- Within 14 days: no shuffle came near, which puts the p-value at about 1 in
  10,000. The highest share was 92%, against
  98% in the register.
- Within 3 days (36% against 29%): about
  2 shuffles in 100 reached it.
- Same day: 58 shuffles in 100 gave
  11 pairs or more. Nothing to remark on, which is not proof of no
  difference.

In <a href="#fig-gap" class="quarto-xref">Figure 4</a> both curves start low partly because a gap of 0 days can happen one
way and a gap of 1 day two ways, with either child first.

We chose these cut-offs after looking at the data, so take the middle one
lightly. And the shuffle assumes that without family ties any child could have
had any day. Siblings also share a house and are close in age, and the shuffle
cannot say which of these brings their days together.

{{% lectures/code %}}

``` r
a <- first[same_family]
b <- second[same_family]
set.seed(1889)
dealt <- replicate(10000, {
  d <- sample(onset)
  g <- abs(d[a] - d[b])
  c(day = sum(g == 0), d3 = mean(g <= 3), d14 = mean(g <= 14))
})
real <- c(day = both, d3 = fam3, d14 = fam14)
# shuffles at least as close as the register, plus the register
(rowSums(dealt >= real - 1e-9) + 1) / (ncol(dealt) + 1)
```

           day         d3        d14 
    0.57514249 0.01709829 0.00009999 

``` r
round(apply(dealt, 1, max), 2)
```

      day    d3   d14 
    26.00  0.44  0.92 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
tapply(within(14), same_family, mean)
```

        FALSE      TRUE 
    0.8275484 0.9786325 

``` r
tapply(within(3), same_family, mean)
```

        FALSE      TRUE 
    0.2943958 0.3632479 

``` r
apart <- abs(onset[first] - onset[second])
days_apart <- function(rows) {
  as.numeric(table(factor(apart[rows], 0:25))) / sum(rows)
}
gaps <- data.frame(days = 0:25,
  share = c(days_apart(same_family), days_apart(!same_family)),
  pair = rep(c("One family", "Two families"), each = 26))
ggplot(gaps, aes(days, share, colour = pair, linetype = pair)) +
  geom_line(linewidth = 0.9) +
  geom_point(aes(shape = pair), size = 2) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_y_continuous(labels = function(v) paste0(100 * v, "%")) +
  labs(x = "Days between first symptoms", y = "Share of pairs",
       colour = NULL, linetype = NULL, shape = NULL)
```

{{% lectures/then %}}
Judging the difference by shuffling
{{% /lectures/then %}}
{{% /lectures/code %}}

## Expect eleven

Deal the 188 days to the 188 children at random, keep the families, and count
the family pairs that land on the same day. These are invented epidemics,
simulated by us, and the counts make a pile, like the averages of many teams in
[Two Honest Teams](/lectures/statistics/variation/).

<figure id="fig-shuffle">
<img src="figures/fig-shuffle-1.svg" alt="A histogram of the number of family pairs sharing a day in 10,000 simulated shuffles. It is a single hump from about 2 to 24 with its top near 11, and a dashed line marks the 11 pairs found in the register." loading="lazy">
<figcaption>Figure 5: Days dealt to the children at random, 10,000 times (a simulation). The count found in the register, 11, sits in the middle.</figcaption>
</figure>

A number that depends on how chance falls, like this count, is a **random
variable**. Its long-run average is the **expected value**, here
11.4. No shuffling was needed to find it, because 234
family pairs, each matching with chance 4.9%, make
11.4.

{{% lectures/keynumber %}}
11
<!--slot-->

pairs from one family shared their first day. Dealing the days at random expects
about 11.

{{% /lectures/keynumber %}}

How wide is the pile? The usual measure is the **variance**, the average squared
distance from the expected value. Its square root is the **standard deviation**,
which for a pile like this one is also called a **standard error**.

{{% lectures/walkthrough id="3" %}}
How far from eleven would an ordinary count stray?
<!--slot-->

1.  One pair counts 1 with chance 0.049 and 0 otherwise. Its variance
    is the one chance times the other.

    0.049 × 0.951 = 0.046

2.  If the pairs did not lean on each other, the variances would add too.

    234 × 0.046 = 10.8

3.  Take the square root.

    \(\sqrt{10.8}\) = 3.3

{{% lectures/result %}}

About 11, give or take 3. The
shuffles give a standard deviation of 3.3.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{variance of one pair} = p\,(1-p)$$

\(p\) is the chance that the pair matches.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
one <- p_day * (1 - p_day)
c(one_pair = one, all = n_fam * one, sd = sqrt(n_fam * one))
```

       one_pair         all          sd 
     0.04627446 10.82822426  3.29062673 

``` r
quantile(matches, c(0.025, 0.975))
```

     2.5% 97.5% 
        6    18 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Expected values **always** add. Variances are only sure to add when the parts are
independent, and step 2 got away with it because family pairs overlap very
little. Count the matches among *all* pairs and it fails badly. In 10,000
simulated epidemics, where each child draws a day from the shape of <a href="#fig-days" class="quarto-xref">Figure 1</a>,
the count averaged 943, as adding predicts. Its standard
deviation was 84, where independent pairs would give
30. A child who lands on a busy day matches many others at once, so the pairs rise and
fall together.

{{% lectures/deeper %}}
Why expectations always add and variances do not
<!--slot-->

A random variable \(X\) gives a number to each outcome \(\omega\) in the sample
space. Its expected value is \(E X = \sum_\omega X(\omega)\,P(\omega)\).

**Adding.** A sum over outcomes can be split:

$$E(X+Y) = \sum_\omega (X + Y)\,P = E X + E Y$$

Nothing was assumed about how \(X\) and \(Y\) are related.

**Variance.** <span class="lc-nowrap">\(\mathrm{Var}\,X = E\,(X - E X)^2\).</span> Square
\((X - EX) + (Y - EY)\) and take the expected value:

$$\begin{aligned} \mathrm{Var}(X+Y) ={} & \mathrm{Var}\,X + \mathrm{Var}\,Y \\
& + 2\,\mathrm{Cov}(X,Y) \end{aligned}$$

where \(\mathrm{Cov}(X,Y) = E(XY) - E X\,E Y\) is the **covariance**.
Independence makes <span class="lc-nowrap">\(E(XY) = E X\,E Y\),</span> so the covariance is 0. The reverse need
not hold.

**Averages.** The step from here to the \(\sigma/\sqrt{n}\) of an average, with
and without putting people back, is worked out in
[Two Honest Teams](/lectures/statistics/variation/).

**The village.** Each pair is a 0 or 1 with chance <span class="lc-nowrap">\(s_2 = \sum p_d^2\).</span> Two
pairs without a common child are independent. Two pairs with one have
<span class="lc-nowrap">\(E(XY) = s_3 = \sum p_d^3\).</span> There are \(n\binom{n-1}{2}\) such couples of
pairs, so

$$\begin{aligned} \mathrm{Var} ={} & \tbinom{n}{2}\, s_2 (1 - s_2) \\
& + 2\,n\tbinom{n-1}{2}\,(s_3 - s_2^2) \end{aligned}$$

The formula gives a standard deviation of
83.8, and the simulation
83.8.

**The family pairs.** In the shuffles the variance of their count was
10.7, against 10.8 from step 2. Shared
children give positive covariances, and dealing days without putting them back
gives the other couples tiny negative ones. Both are small here and nearly
cancel.

{{% lectures/code %}}

``` r
s3 <- sum(day_share^3)
extra <- 2 * n * choose(n - 1, 2) * (s3 - s2^2)
c(formula = sqrt(choose(n, 2) * s2 * (1 - s2) + extra),
  simulated = sd(village))
```

      formula simulated 
     83.75339  83.80472 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Independence is also why averages calm down. Add 100 independent measurements of
one kind and the variance grows 100 times while the standard deviation grows only
10 times. So their average scatters a tenth as much as one of them, and four
times the people give half the scatter, as
[Two Honest Teams](/lectures/statistics/variation/) found by sending many teams.
The same arithmetic protects
[a large insurance pool](/lectures/health-economics/insurance/#a-group-can-carry-what-one-person-cannot),
as long as bad luck does not strike everybody at once, as an epidemic does.

{{% lectures/code %}}

``` r
i <- first[same_family]
j <- second[same_family]
set.seed(47)
matches <- replicate(10000, {
  d <- sample(onset)
  sum(d[i] == d[j])
})
c(mean = mean(matches), sd = sd(matches))
```

         mean        sd 
    11.380600  3.277197 

``` r
ggplot(data.frame(matches), aes(matches)) +
  geom_bar() +
  geom_vline(xintercept = sum(measles$day[i] == measles$day[j]),
             linetype = "dashed", linewidth = 0.9,
             colour = "#8a4b00") +
  labs(x = "Family pairs on the same day", y = "Shuffles")
```

{{% lectures/then %}}
How far from eleven would an ordinary count stray?
{{% /lectures/then %}}

``` r
day_share <- as.numeric(table(onset)) / n
set.seed(2)
village <- replicate(10000, {
  d <- sample(length(day_share), n, replace = TRUE, prob = day_share)
  sum(choose(tabulate(d), 2))
})
s2 <- sum(day_share^2)
c(mean = mean(village), expected = choose(n, 2) * s2)
```

        mean expected 
    943.0113 943.9521 

``` r
c(sd = sd(village), if_independent = sqrt(choose(n, 2) * s2 * (1 - s2)))
```

                sd if_independent 
          83.80472       29.88748 

{{% lectures/then %}}
Why expectations always add and variances do not
{{% /lectures/then %}}
{{% /lectures/code %}}

## Found after looking everywhere

The doctor found something after looking everywhere and then asked how rare
*that very thing* was. With enough people, days and ways to be surprised, rare
things turn up reliably. Diaconis and Mosteller, two statisticians who studied
coincidences, call this the law of truly large numbers.

We can work out the chance of a shared day
*if* family plays no part. The doctor wants the chance that family plays no part,
*given* a shared day, and these are different numbers. Getting from one to the
other takes [Bayes' theorem](/lectures/artificial-intelligence/mathematics/#believing-means-updating)
and a view of how likely a family link was before we looked. A
[screening alarm](/lectures/community-epidemiology/screening/) raises the same
difficulty.

## The two lines again

"Well," says the doctor. "Coincidence?"

For the shared day, yes, as far as this register can tell. With 234 family
pairs to look through, about 11 matches were to be expected,
and it would have been stranger to find none. Those two children did share
something, a village full of measles that made some days very busy. So the
shared day is no surprise there, while the family does show over a fortnight.
This describes one village in 1861, where 12 of these
children died.

[^1]: Pfeilsticker, A. (1863), and Oesterle, H. (1992), doctoral theses,
    University of Tübingen. The file is `measles_hagelloch_1861` from the R
    package `outbreaks` (GPL), and you can
    [download it](/lectures/data/measles.csv).

[^2]: Diaconis, P., & Mosteller, F. (1989). Methods for studying coincidences.
    *Journal of the American Statistical Association*, 84(408), 853-861.
    <https://doi.org/10.1080/01621459.1989.10478847>

[^3]: Vink, M. A., Bootsma, M. C. J., & Wallinga, J. (2014). Serial intervals of
    respiratory infectious diseases: a systematic review and analysis.
    *American Journal of Epidemiology*, 180(9), 865-875.
    <https://doi.org/10.1093/aje/kwu209>
