---
title: Most Patients Cost Nothing
description: >-
  The director proposes to budget on the middle patient, which would miss most
  of the money. Many people spend nothing or little, a few spend a fortune, and
  a model that asks two questions predicts what groups of people will cost.
date: 2024-08-10T00:00:00.000Z
weight: 60
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/expenditure/
  - /lectures/health-econ/expenditure/slide/
params:
  kind: lecture
---


The director has a proposal for next year's budget. "Build it on the middle
patient," says the director. "A few huge bills drag your average up. The one in the
middle sounds like my patients."

At our heart clinic the doctor still wants supervised exercise for every heart
patient, and the director would be the one paying for it
([Nothing Is Free](/lectures/health-economics/scarcity/)). You look after the
numbers. The clinic's folder of 303 rows and 302 heart patients, examined at the Cleveland Clinic
in the 1980s, records nothing about money. To learn which number a budget should use
we need many more people. The Medical Expenditure Panel Survey (MEPS) records what
people in US households spent on health care in 2022.[^1] The data are real, in
US dollars of 2022 at US prices, so only the shape of the spending carries over to
clinics elsewhere.

## The average that fits nobody

Nine friends pay US\$ 10 each for lunch, and a tenth pays US\$ 910. The average
lunch cost US\$ 100, which nobody paid. Health care bills behave the same way.

We take 17,181 adults. Spending means every payment for their
care, by family, insurer or public programme, without premiums or medicines
bought over the counter. Each person carries a **weight**, the number of people
in the country they stand for.

The **mean**, all the spending shared out equally, is US\$
7,694 a person. The **median**, what the person in the middle spent
in a queue ordered by spending, is US\$ 1,799. About
15 in 100 adults spent nothing at all. So the title of this chapter
exaggerates, because most people did spend something. What is true is nearly as
odd.

{{% lectures/keynumber %}}
77
<!--slot-->

in every 100 adults spent less than the mean. One person's care, at the other
end, came to US\$ 1,338,276.

{{% /lectures/keynumber %}}

<a href="#fig-tail" class="quarto-xref">Figure 1</a> shows why.

<figure id="fig-tail">
<img src="figures/fig-tail-1.svg" alt="Histogram with a very tall first stretch. A separate orange bar at zero holds about 15 percent of adults. The bars are highest just above zero and fall away into a long thin tail to 40,000 dollars. The median line stands near 1,800 and the mean line far to its right, near 7,700." loading="lazy">
<figcaption>Figure 1: A crowd near zero and a long tail: US adults by spending in 2022, up to US$ 40,000. MEPS, weighted.</figcaption>
</figure>

A shape like this is called **skewed**, because it piles up on one side and trails
off on the other. The picture leaves out the
4 in 100 adults
who spent more than US\$ 40,000.

Now line people up from the lowest spender to the highest and add up the money as
we walk along the line.

<figure id="fig-lorenz">
<img src="figures/fig-lorenz-1.svg" alt="A curve that stays almost flat along the bottom for the first half of adults, then bends upwards ever more steeply and shoots up at the right edge. It lies far below the diagonal line of equal spending." loading="lazy">
<figcaption>Figure 2: Most of the money is at the high end of the queue. MEPS 2022, weighted.</figcaption>
</figure>

The half who spent least account for 3% of the money, the 5
in 100 who spent most for 46%, and the top 1 in 100 for
19%. It is called a Lorenz curve, after Lorenz, who drew such curves
for wealth. A few very large bills pull the average far above what most people
spend, and so it describes almost nobody.

{{% lectures/code %}}

``` r
meps <- read.csv("../../data/meps.csv")
adults <- subset(meps, age >= 18 & !is.na(heart) & !is.na(health))
nrow(adults)
```

    [1] 17181

``` r
adults$w <- adults$weight / mean(adults$weight)
```

``` r
mean_spend <- weighted.mean(adults$spending, adults$w)
zero <- weighted.mean(adults$spending == 0, adults$w)
sorted <- adults[order(adults$spending), ]
sorted$people <- cumsum(sorted$w) / sum(sorted$w)
median_spend <- sorted$spending[which(sorted$people >= 0.5)[1]]
c(mean = mean_spend, median = median_spend,
  largest = max(adults$spending))
```

          mean     median    largest 
       7694.11    1799.00 1338276.00 

``` r
c(spent_nothing = zero,
  below_mean = weighted.mean(sorted$spending < mean_spend,
                             sorted$w))
```

    spent_nothing    below_mean 
        0.1502673     0.7734118 

``` r
library(ggplot2)
shown <- subset(adults, spending > 0 & spending <= 40000)
ggplot(shown, aes(spending, weight = 100 * w / sum(adults$w))) +
  geom_histogram(binwidth = 1000, boundary = 0) +
  annotate("rect", xmin = -1400, xmax = -200, ymin = 0,
           ymax = 100 * zero, fill = "#8a4b00") +
  geom_vline(xintercept = median_spend, linetype = "dashed") +
  geom_vline(xintercept = mean_spend) +
  annotate("text", x = 12000, y = 19, hjust = 0, label = paste(
    "orange bar: nothing", "dashed line: median",
    "solid line: mean", sep = "\n")) +
  scale_x_continuous(labels = function(x)
    format(x, big.mark = ",", scientific = FALSE, trim = TRUE)) +
  labs(x = "US$ spent in 2022", y = "Adults (%)")
```

``` r
sorted$money <- cumsum(sorted$w * sorted$spending) /
  sum(sorted$w * sorted$spending)
top <- function(p)
  1 - approx(sorted$people, sorted$money, 1 - p)$y
round(100 * c(top_1 = top(0.01), top_5 = top(0.05),
              top_10 = top(0.1), bottom_half = 1 - top(0.5)))
```

          top_1       top_5      top_10 bottom_half 
             19          46          63           3 

``` r
half <- paste0("half the adults,\n", round(100 * (1 - top(0.5))),
               "% of the money")
ggplot(sorted, aes(100 * people, 100 * money)) +
  geom_abline(linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 1.2) +
  annotate("point", x = 50, y = 100 * (1 - top(0.5)), size = 3) +
  annotate("segment", x = 50, xend = 53, y = 6, yend = 18) +
  annotate("text", x = 56, y = 26, label = half) +
  annotate("text", x = 52, y = 59, angle = 45,
           label = "if all spent the same") +
  coord_equal() +
  labs(x = "Adults, lowest spenders first (%)",
       y = "Share of all spending (%)")
```

{{% /lectures/code %}}

## The director buys totals

The director pays for all the patients together, so what counts is the total. A
budget built on the median would sink the department.

{{% lectures/walkthrough id="1" %}}
What would a budget built on the median cover?
<!--slot-->

1.  For 1,000 adults like these, the bill is 1,000 times the mean.

    1,000 × 7,694 = 7,694,000

2.  The director's budget is 1,000 times the median.

    1,000 × 1,799 = 1,799,000

3.  Set the budget against the bill.

    1,799,000 / 7,694,000 =
    23%

{{% lectures/result %}}

A budget built on the median would cover about
23% of the bill.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{total} = n \times \bar{x}$$

\(n\) is the number of people and \(\bar{x}\) their mean spending.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
c(mean_times_1000 = 1000 * mean_spend,
  median_times_1000 = 1000 * median_spend)
```

      mean_times_1000 median_times_1000 
              7694110           1799000 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Only the mean gives the total back. Thompson and Barber made this point for costs
in medical trials, where budget decisions need the mean however skewed the
data are.[^2]

{{% lectures/takeaway %}}

A budget needs the mean. In MEPS one built on the median of US\$ 1,799
a person would have covered only 23% of the bill,
against a mean of US\$ 7,694.

{{% /lectures/takeaway %}}

The mean is the right target and a hard one to hit. After weighting, a single one of
our adults accounts for
0.9%
of all the money. And the director wants to know what *this* kind of patient will
cost, such as an adult with heart disease.

## A straight line in dollars

The obvious tool works like a taxi fare: a starting amount, plus so much for
each extra. It is **linear regression**, from [Drawing the
Line](/lectures/biostatistics/cor/). We give it age, sex, insurance, self-rated
health, and whether a doctor ever told the person they had coronary heart
disease, "heart disease" for short.

It says that heart disease adds US\$ 8,532 a year. It
also hands 496 people a negative bill, the lowest of them
US\$ 4,678 below zero. No clinic has yet paid patients
back for being healthy.

There is a second weakness. We draw the line again without the 1% of people with
the largest bills.

The extra for heart disease drops to US\$
5,783. We may not delete these people, because their
money was spent. But 172 of them can move the answer
that far.

{{% lectures/code %}}

``` r
model <- spending ~ heart + age + sex + insurance + factor(health)
linear <- lm(model, data = adults, weights = w)
round(coef(linear))
```

         (Intercept)            heart              age              sex 
               -5118             8532              113            -1592 
    insuranceprivate  insurancepublic  factor(health)2  factor(health)3 
                5299             4559             1299             4098 
     factor(health)4  factor(health)5 
                8380            19653 

``` r
predicted <- predict(linear)
c(negative = sum(predicted < 0), lowest = round(min(predicted)))
```

    negative   lowest 
         496    -4678 

``` r
cutoff <- quantile(adults$spending, 0.99)
most <- subset(adults, spending <= cutoff)
nrow(adults) - nrow(most)
```

    [1] 172

``` r
without_top <- lm(model, data = most, weights = w)
round(coef(without_top)["heart"])
```

    heart 
     5783 

{{% /lectures/code %}}

## Take the logarithm, and regret it

Perhaps we can tame the tail first. A **logarithm** is a ruler marked in steps of
"ten times as much": from 100 to 1,000 is one step, and so is from 10,000 to
100,000. Zero has no place on it, so for now we keep those who spent something.

On this ruler the spending makes a handsome bell. It is tempting to find the mean
there and turn it back into dollars. That gives US\$
2,446, when these adults' mean is US\$
9,055. Three made-up bills show
why.

{{% lectures/walkthrough id="2" %}}
Why does the way back from the logarithm lose money?
<!--slot-->

1.  Take bills of US\$ 100, 1,000 and 10,000. Their mean is the total shared by
    three.

    (100 + 1,000 + 10,000) / 3 = 3,700

2.  On the ruler they stand at 2, 3 and 4, the number of tens multiplied
    together. Average those.

    (2 + 3 + 4) / 3 = 3

3.  Turn the average back into dollars: three tens multiplied together.

    10 × 10 × 10 = 1,000

{{% lectures/result %}}

The way back gives US\$ 1,000, not the mean of US\$
3,700. The ruler shrinks the pull of the big bill, and turning
back does not restore it.

{{% /lectures/result %}}
{{% lectures/formula %}}

The turned-back value is the geometric mean:

$$g = \exp\left( \frac{1}{n} \sum_{i=1}^{n} \log x_i \right)$$

\(x_i\) is one bill and \(n\) the number of bills.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
bills <- c(100, 1000, 10000)
mean(bills)
```

    [1] 3700

``` r
exp(mean(log(bills)))
```

    [1] 1000

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The turned-back number is the **geometric mean**, and a budget built on it would
miss most of the money. A repair called **smearing** scales it up by how far real
bills tend to lie from it.[^3] It needs care, because with one correction for
everybody, the forecast for adults with heart disease comes out far too high.

{{% lectures/deeper %}}
Smearing, and why one correction is not enough
<!--slot-->
<figure id="fig-log">
<img src="figures/fig-log-1.svg" alt="A nearly symmetric bell-shaped histogram on an axis running from 10 dollars to a million in steps of ten. A dashed line sits at the middle of the bell, about 2,400 dollars. A solid line, the mean, stands well to the right, about 9,000 dollars." loading="lazy">
<figcaption>Figure 3: On a ruler of tens the spending looks like a bell, but the middle of the bell is far below the mean. Adults who spent something, MEPS 2022, weighted.</figcaption>
</figure>

<a href="#fig-log" class="quarto-xref">Figure 3</a> shows the bell and, to the right of its middle, the mean in dollars.
Duan's smearing estimate asks for each person how many times larger or smaller
their bill is than the turned-back value, and multiplies that value by the average
of these factors.

The factor is 3.7, and it returns the mean to the dollar. With one
group it has to: the two steps together simply average the original bills. The
test comes when we add what we know about people and fit a straight line to the
logarithm.

{{% lectures/table %}}
<div class="table-scroll">

| US dollars        | No heart disease | Heart disease |
|:------------------|-----------------:|--------------:|
| Spent             |            8,379 |        20,947 |
| Model, one factor |            9,204 |        34,491 |
| Model, own factor |            9,374 |        23,286 |

</div>
<!--slot-->
Mean spending of adults who spent something.
{{% /lectures/table %}}

The one factor for everybody is 3.3, set mostly by the many
without heart disease. Those with it need only
2.2. With one factor, the model says that those with
heart disease cost US\$ 34,491 on average. They cost US\$
20,947.

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="Two bell-shaped curves over an axis of ratios from about a hundredth to a hundred. The dashed curve for heart disease is taller and narrower; the solid curve for people without it spreads more widely, with more weight far from one." loading="lazy">
<figcaption>Figure 4: Bills of people with heart disease stray less from the turned-back value. MEPS 2022, adults who spent something, weighted.</figcaption>
</figure>

<a href="#fig-spread" class="quarto-xref">Figure 4</a> shows the reason. On the log scale, bills of people with heart disease
vary less around their typical value. The mean in dollars depends on both the
centre and the spread of the logarithms, so two groups with different spread need
two factors.[^4] Statisticians call unequal spread
**heteroscedasticity**. A factor for each group brings the model much closer for
those with heart disease, though not for the others. The spread also differs with
age, and we cannot split for ever.

{{% lectures/code %}}

``` r
amounts <- 10^(1:6)
shown_as <- c("10", "100", "1,000", "10,000", "100,000", "1m")
back <- exp(weighted.mean(logs, spenders$w))
true_mean <- weighted.mean(spenders$spending, spenders$w)
ggplot(spenders, aes(spending, weight = 100 * w / sum(w))) +
  geom_histogram(bins = 45) +
  scale_x_log10(breaks = amounts, labels = shown_as) +
  geom_vline(xintercept = back, linetype = "dashed") +
  geom_vline(xintercept = true_mean) +
  annotate("text", x = back / 1.3, y = Inf, hjust = 1, vjust = 1.3,
           label = "turned\nback") +
  annotate("text", x = true_mean * 1.3, y = Inf, hjust = 0,
           vjust = 1.5, label = "mean") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(x = "US$ spent in 2022 (each step: ten times)",
       y = "Adults (%)")
```

``` r
ratio <- exp(logs - weighted.mean(logs, spenders$w))
smear <- weighted.mean(ratio, spenders$w)
c(factor = smear,
  smeared = smear * exp(weighted.mean(logs, spenders$w)))
```

         factor     smeared 
       3.701238 9054.741173 

``` r
logged <- lm(update(model, log(spending) ~ .), data = spenders,
             weights = w)
spenders$fit <- exp(predict(logged))
spenders$times <- spenders$spending / spenders$fit
smear <- weighted.mean(spenders$times, spenders$w)
check <- sapply(split(spenders, spenders$heart), function(g) c(
  factor = weighted.mean(g$times, g$w),
  observed = weighted.mean(g$spending, g$w),
  one_factor = weighted.mean(g$fit, g$w) * smear,
  own_factor = weighted.mean(g$fit * weighted.mean(g$times, g$w),
                             g$w)))
colnames(check) <- c("no heart disease", "heart disease")
round(check, 1)
```

               no heart disease heart disease
    factor                  3.3           2.2
    observed             8379.4       20946.8
    one_factor           9204.4       34490.9
    own_factor           9374.2       23286.4

``` r
spenders$group <- ifelse(spenders$heart == 1, "heart disease",
                         "no heart disease")
ggplot(spenders, aes(times, weight = w, colour = group,
                     linetype = group)) +
  geom_line(stat = "density", linewidth = 1) +
  scale_x_log10(breaks = c(0.01, 0.1, 1, 10, 100),
                labels = c("1/100", "1/10", "1", "10", "100")) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  labs(x = "Real bill, as times the model's value",
       y = "How common", colour = NULL, linetype = NULL) +
  theme(axis.text.y = element_blank())
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
spenders <- subset(adults, spending > 0)
logs <- log(spenders$spending)
c(mean_of_logs = weighted.mean(logs, spenders$w),
  back_in_dollars = exp(weighted.mean(logs, spenders$w)),
  true_mean = weighted.mean(spenders$spending, spenders$w))
```

       mean_of_logs back_in_dollars       true_mean 
           7.802376     2446.408517     9054.741173 

{{% lectures/then %}}
Why does the way back from the logarithm lose money?
{{% /lectures/then %}}
{{% lectures/then %}}
Smearing, and why one correction is not enough
{{% /lectures/then %}}
{{% /lectures/code %}}

## Model the mean itself

The trouble came from averaging logarithms and then wanting the average bill. So
we model the average bill directly, with a **gamma model**. Where the straight
line adds dollars, this one multiplies, as a tip adds a share of a restaurant
bill.

Nothing needs turning back, and no expected bill comes out below zero.
It takes for granted that each thing we know multiplies the bill by the same
factor for everybody, and that larger expected bills miss by more, in
proportion. Among adults who spent something, those with heart
disease spent 1.7 times as much as others of
the same age, sex, insurance and self-rated health.

{{% lectures/code %}}

``` r
amount <- glm(model, family = Gamma(link = "log"),
              data = spenders, weights = w)
round(exp(coef(amount)), 2)
```

         (Intercept)            heart              age              sex 
             1040.78             1.70             1.01             0.81 
    insuranceprivate  insurancepublic  factor(health)2  factor(health)3 
                2.97             2.87             1.30             1.96 
     factor(health)4  factor(health)5 
                2.66             4.72 

{{% /lectures/code %}}

## First whether, then how much

We still have the people who spent nothing, and a gamma model cannot take a zero.
So we ask two questions, whether this person spent anything and, if so, how much.
Try it first on what was actually spent.

{{% lectures/walkthrough id="3" %}}
What did adults with heart disease spend, in two steps?
<!--slot-->

1.  Of adults with heart disease, this share spent anything.

    98.2 in 100

2.  Those who did spent this much on average, in US dollars.

    20,947

3.  Multiply the two.

    0.982 × 20,947 ≈
    20,600

{{% lectures/result %}}

Adults with heart disease spent about US\$
20,600 on average, zeros included. Of adults
without it, 84 in 100 spent anything, and their
average was about US\$ 7,100.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\begin{aligned}
E(y \mid x) &= \Pr(y > 0 \mid x) \\
&\quad \times E(y \mid y > 0, x)
\end{aligned}$$

\(y\) is what a person spends and \(x\) what we know about them. \(E\) means "the
mean of", \(\Pr\) "the chance that", and the bar "for people with".

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
both <- sapply(split(adults, adults$heart), function(g) {
  spent <- g$spending > 0
  c(share = weighted.mean(spent, g$w),
    if_spent = weighted.mean(g$spending[spent], g$w[spent]),
    everybody = weighted.mean(g$spending, g$w))
})
colnames(both) <- c("no heart disease", "heart disease")
round(both, 3)
```

              no heart disease heart disease
    share                0.843         0.982
    if_spent          8379.384     20946.778
    everybody         7066.031     20578.997

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A **two-part model** fills in both numbers for any kind of person. The first
comes from a **logistic regression**, the yes-or-no model of [Predicting Yes or
No](/lectures/biostatistics/glm/). The second is the gamma model we already have.

{{% lectures/deeper %}}
The two parts, written out
<!--slot-->

A **generalised linear model** (GLM) describes the mean directly:

$$\begin{aligned}
\log E(y \mid x) &= \beta_0 + \beta_1 x_1 \\
&\quad + \beta_2 x_2 + \dots
\end{aligned}$$

The \(x\) are the things we know and each \(\beta\) is a number the model finds.
The logarithm is here called the **link**. It goes on the mean, not on each bill,
so there is nothing to smear. The **gamma** choice says how the noise behaves: the
standard deviation grows in proportion to the mean, so a miss of US\$ 1,000
matters more among small bills than among large ones.

After undoing the logarithm, each number is a **ratio of means** among adults who
spent something, with the other things alike.

{{% lectures/table %}}
<div class="table-scroll">

| Compared                            | Ratio of means |
|:------------------------------------|---------------:|
| Heart disease                       |           1.70 |
| Ten years older                     |           1.13 |
| Men, against women                  |           0.81 |
| Private insurance, against none     |           2.97 |
| Public insurance, against none      |           2.87 |
| Very good health, against excellent |           1.30 |
| Good, against excellent             |           1.96 |
| Fair, against excellent             |           2.66 |
| Poor, against excellent             |           4.72 |

</div>
<!--slot-->
Gamma model, adults who spent something.
{{% /lectures/table %}}

The model also has a starting value, for a person who does not exist, aged zero,
and we leave it alone. People with private or public insurance spent about three
times as much as people with none. That is an association, and we take it no
further: the insured and the uninsured differ in much more than a card.

The gamma guess about the noise can be wrong. The fitted means usually hold up
when it is, at some cost in precision. No estimator wins for all kinds of data, so
the choice has to be checked.[^5]

In the code, sex is 1 for men, self-rated health runs from 1 (excellent) to 5
(poor), and `factor()` gives each step its own number. In the logistic part, the
odds of spending anything are
3.6 times as high with heart disease as
without, other things alike. Odds are the chance that it happens divided by the
chance that it does not. The code asks for a "quasibinomial" family, which gives
the same coefficients as the usual one without complaining about weights that are
not whole numbers. Deb and Norton's review of two-part models for spending, and of
models for counts such as visits, is a good next step.[^6]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
adults$any <- as.numeric(adults$spending > 0)
whether <- glm(update(model, any ~ .), family = quasibinomial,
               data = adults, weights = w)
round(exp(coef(whether))["heart"], 2)
```

    heart 
     3.58 

{{% /lectures/code %}}

## Ask about everybody twice

A budget is in dollars, and a ratio is no help with it. So we ask the model about every adult
twice, once as if the person had heart disease and once as if not. Then we
average the differences, which is called the **average marginal effect**.

With the diagnosis given to everybody, the model expects US\$
13,339 a year each, and with it taken from
everybody US\$ 7,303.

{{% lectures/keynumber %}}
6,036
<!--slot-->

US dollars a year more go with a diagnosis of heart disease, among people alike in
age, sex, insurance and self-rated health.

{{% /lectures/keynumber %}}

Another sample would have given another number. So we draw new samples from our
own people and fit both parts again, 200 times, which is called the
[**bootstrap**](/lectures/statistics/bootstrap/). Plausible values for the difference run from US\$
4,429 to US\$ 7,828 (a 95%
confidence interval). For the ratio of
1.7 among spenders, they run from
1.49 to 1.93.

The size of the "difference" also depends on what we hold equal.

{{% lectures/table %}}
<div class="table-scroll">

| Held equal             | Extra US dollars a year |
|:-----------------------|------------------------:|
| Nothing                |                  13,513 |
| Age, sex, insurance    |                   7,598 |
| Also self-rated health |                   6,036 |

</div>
<!--slot-->
With heart disease against without: three answers.
{{% /lectures/table %}}

The first gap shrinks mostly because people with heart disease are older,
70
years on average against
47.
It shrinks again when we compare people who rate their health alike. But heart
disease makes people feel worse, so that last step may remove part of what we are
after. None of the three is "the cost of heart disease", since each answers its own
question.

{{% lectures/code %}}

``` r
expected <- function(part1, part2, people) {
  predict(part1, people, type = "response") *
    predict(part2, people, type = "response")
}
yes <- expected(whether, amount, transform(adults, heart = 1))
no <- expected(whether, amount, transform(adults, heart = 0))
c(with = weighted.mean(yes, adults$w),
  without = weighted.mean(no, adults$w),
  difference = weighted.mean(yes - no, adults$w))
```

          with    without difference 
     13339.205   7303.276   6035.929 

``` r
set.seed(2022)
again <- replicate(200, {
  people <- adults[sample(nrow(adults), replace = TRUE), ]
  part1 <- update(whether, data = people, start = coef(whether))
  part2 <- update(amount, data = subset(people, spending > 0),
                  start = coef(amount))
  gap <- expected(part1, part2, transform(people, heart = 1)) -
    expected(part1, part2, transform(people, heart = 0))
  c(ratio = unname(exp(coef(part2)["heart"])),
    dollars = weighted.mean(gap, people$w))
})
interval <- apply(again, 1, quantile, c(0.025, 0.975))
round(interval, 2)
```

          ratio dollars
    2.5%   1.49 4429.25
    97.5%  1.93 7828.04

``` r
raw <- sapply(split(adults, adults$heart),
              function(g) weighted.mean(g$spending, g$w))
shorter <- update(model, . ~ . - factor(health))
part1 <- update(whether, formula = update(shorter, any ~ .))
part2 <- update(amount, formula = shorter)
background <-
  expected(part1, part2, transform(adults, heart = 1)) -
  expected(part1, part2, transform(adults, heart = 0))
round(c(raw = unname(raw[2] - raw[1]),
        age_sex_insurance = weighted.mean(background, adults$w),
        and_health = weighted.mean(yes - no, adults$w)))
```

                  raw age_sex_insurance        and_health 
                13513              7598              6036 

{{% /lectures/code %}}

## Ask the model to prove it

A model that has already seen a person has an unfair start, like a student who has
seen the exam paper. So we fit each model on
nine tenths of the people, let it forecast the hidden tenth, and repeat until
everybody has been forecast once. This is **cross-validation**. The candidates
are the straight line, a two-part model on the logarithm with one correction for
all, and our two-part gamma model.

For single people all three fail, because their misses are almost as large as when
everybody gets the same average. A budget, though, needs groups to come out right. So we sort
people by each model's forecast, cut them into ten equal groups, and compare
forecast with spending in each.

<figure id="fig-tenths">
<img src="figures/fig-tenths-1.svg" alt="Three lines across ten groups, with 100 meaning a perfect forecast. The two-part gamma line stays close to 100 throughout. The straight line starts far below, at under 20 in the first group, then stays near 100. The logarithm line starts below 100 and climbs to about 150 in the last group." loading="lazy">
<figcaption>Figure 5: 100 is a perfect forecast, and the two-part gamma stays nearest. People the model had not seen, MEPS 2022, weighted.</figcaption>
</figure>

In <a href="#fig-tenths" class="quarto-xref">Figure 5</a> the straight line expects US\$ 236 a head
from its lowest group, who spent US\$ 1,383. The logarithm
expects US\$ 30,918 from its highest group, who spent
US\$ 20,872. The two-part gamma is never more than
16% off in any group.

The straight line is not hopeless. For adults with heart disease as a group it
lands close, and a review of methods for costs finds simple ones often good enough
for means in large samples.[^7] We choose the two-part gamma because it
expects no bill below zero and keeps every group close.

{{% lectures/deeper %}}
How the models were scored
<!--slot-->

Each bootstrap fit above starts from the answer already found, to save time, and
200 repeats are enough for a rough interval. In cross-validation, the **mean
error** says whether a model is too high or too low on the whole. The
logarithm with one factor forecasts US\$
1,276 too much per person. The **root mean
squared error** (RMSE) measures the size of the misses, and lets large ones count
most.

{{% lectures/table %}}
<div class="table-scroll">

| Model          | Mean error |   RMSE |
|:---------------|-----------:|-------:|
| Straight line  |         -3 | 21,357 |
| Logarithm      |      1,276 | 21,924 |
| Two-part gamma |         45 | 21,375 |

</div>
<!--slot-->
US dollars per person, forecast minus spent.
{{% /lectures/table %}}

One mean for everybody would have an RMSE of US\$
22,031. So no
model here can tell what one person will spend.

The logarithm and the gamma model share the first part, whether anything is
spent, and differ in how they estimate the amount. Adults with heart disease spent
US\$ 20,579 on average. The straight line forecasts US\$
20,578, the logarithm US\$ 33,938 and the two-part
gamma US\$ 21,758, which is
6% high. The line does well there for a
plain reason: it is built to match group means of the things it contains.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(2022)
fold <- sample(rep(1:10, length.out = nrow(adults)))
out <- matrix(NA, nrow(adults), 3, dimnames = list(NULL,
  c("straight line", "log and smear", "two-part gamma")))
for (k in 1:10) {
  learn <- adults[fold != k, ]
  new <- adults[fold == k, ]
  spent <- subset(learn, spending > 0)
  part1 <- update(whether, data = learn)
  on_log <- update(logged, data = spent)
  factor1 <- weighted.mean(spent$spending / exp(predict(on_log)),
                           spent$w)
  out[fold == k, 1] <- predict(update(linear, data = learn), new)
  out[fold == k, 2] <- predict(part1, new, type = "response") *
    exp(predict(on_log, new)) * factor1
  out[fold == k, 3] <- expected(part1,
                                update(amount, data = spent), new)
}
off <- out - adults$spending
round(rbind(
  mean_error = apply(off, 2, weighted.mean, adults$w),
  rmse = sqrt(apply(off^2, 2, weighted.mean, adults$w))))
```

               straight line log and smear two-part gamma
    mean_error            -3          1276             45
    rmse               21357         21924          21375

``` r
by_tenth <- function(p) {
  o <- order(p)
  tenth <- ceiling(10 * cumsum(adults$w[o]) / sum(adults$w))
  tenth <- pmin(10, tenth)
  both <- cbind(predicted = p[o], observed = adults$spending[o])
  data.frame(rowsum(adults$w[o] * both, tenth) /
               c(rowsum(adults$w[o], tenth)))
}
tenths <- do.call(rbind, lapply(colnames(out), function(m)
  data.frame(model = m, tenth = 1:10, by_tenth(out[, m]))))
tenths$model <- factor(tenths$model, colnames(out),
  c("straight line", "logarithm", "two-part gamma"))
ggplot(tenths, aes(tenth, 100 * predicted / observed,
                   colour = model, shape = model,
                   linetype = model)) +
  geom_hline(yintercept = 100, linewidth = 0.4) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("#8a4b00", "#6b7077", "#0f7981")) +
  scale_linetype_manual(values = c("dashed", "dotted", "solid")) +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(limits = c(0, 160),
                     breaks = seq(0, 150, 50)) +
  labs(x = "Group, from lowest forecast to highest",
       y = "Forecast, as % of spending",
       colour = NULL, shape = NULL, linetype = NULL) +
  guides(colour = guide_legend(nrow = 2))
```

{{% /lectures/code %}}

## What the model does not know

It does not know how the sample was drawn. MEPS picked areas, then households,
while our bootstrap treats each person as picked alone. So those intervals are
probably too narrow. It also leaves out nursing homes, where some of the most
expensive people live.

{{% lectures/deeper %}}
Weights, design and who is left out
<!--slot-->

We kept adults who answered the questions on heart disease and health. Another
206 adults did not, and
188 people in the file have no age. A survey like this picks
some kinds of people more often than their share of the country. The weights
correct for that. They are scaled to average 1 and used in every average and model
that describes the country; without them we would have described the sample.

<div class="table-scroll">

|                            | Unweighted | Weighted |
|:---------------------------|-----------:|---------:|
| Mean spending (US dollars) |      8,783 |    7,694 |
| Spent nothing (%)          |       13.5 |     15.0 |

</div>

The survey also sampled within layers of the country. Our file does not hold the
variables that describe this design, so we cannot allow for it here.

{{% lectures/code %}}

``` r
c(plain_mean = mean(adults$spending), weighted_mean = mean_spend)
```

       plain_mean weighted_mean 
         8783.412      7694.110 

``` r
c(plain_zero = mean(adults$spending == 0), weighted_zero = zero)
```

       plain_zero weighted_zero 
        0.1353821     0.1502673 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## What the director can budget on

Spending is mostly small and sometimes huge, and a budget needs the mean. A
two-part model forecasts groups well, even groups of people it has not seen, but it
cannot say what one person will spend. By our model, adults with heart disease spent
about US\$ 6,036 more a year than others alike
in age, sex, insurance and self-rated health.

Nothing here says that the diagnosis causes that difference. People with a diagnosis
differ from others in ways we did not record, and to be told you have heart disease
you must have seen a doctor, which costs money. So the figure is what goes with a
diagnosis. It is no measure of what preventing a case would save, and in another
country the bills would be different numbers.

[^1]: Agency for Healthcare Research and Quality. (2024). *MEPS HC-243: 2022
    Full Year Consolidated Data File*.
    <https://meps.ahrq.gov/data_stats/download_data_files_detail.jsp?cboPufNumber=HC-243>.
    We use a few of its columns, in [meps.csv](/lectures/data/meps.csv), for
    statistics only.

[^2]: Thompson, S. G., & Barber, J. A. (2000). How should cost data in
    pragmatic randomised trials be analysed? *BMJ*, 320(7243), 1197--1200.
    <https://doi.org/10.1136/bmj.320.7243.1197>

[^3]: Duan, N. (1983). Smearing estimate: a nonparametric retransformation
    method. *Journal of the American Statistical Association*, 78(383), 605--610.
    <https://doi.org/10.1080/01621459.1983.10478017>

[^4]: Manning, W. G. (1998). The logged dependent variable,
    heteroscedasticity, and the retransformation problem. *Journal of Health
    Economics*, 17(3), 283--295. <https://doi.org/10.1016/S0167-6296(98)00025-3>

[^5]: Manning, W. G., & Mullahy, J. (2001). Estimating log models: to
    transform or not to transform? *Journal of Health Economics*, 20(4), 461--494.
    <https://doi.org/10.1016/S0167-6296(01)00086-8>

[^6]: Deb, P., & Norton, E. C. (2018). Modeling health care expenditures and
    use. *Annual Review of Public Health*, 39, 489--505.
    <https://doi.org/10.1146/annurev-publhealth-040617-013517>

[^7]: Mihaylova, B., Briggs, A., O'Hagan, A., & Thompson, S. G. (2011).
    Review of statistical methods for analysing healthcare resources and costs.
    *Health Economics*, 20(8), 897--916. <https://doi.org/10.1002/hec.1653>
