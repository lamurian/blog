---
title: Most Patients Cost Nothing
description: >-
  The director asks what a patient costs, and the honest average describes
  hardly anybody. Zeros, a long tail, a logarithm that misleads and a model in
  two parts take us from one number to predictions that we can check.
date: 2026-12-26T00:00:00.000Z
weight: 60
tags:
  - health-economics
  - r
math: true
params:
  kind: lecture
---


The director has read our costing and stops at the word "average". "Good," says
the director. "So that is what a patient costs. I multiply by the number of
patients and I have my budget."

"Yes to the budget. No to the first sentence."

Behind that average, most patients [cost little and a few cost a
fortune](/lectures/health-econ/costs/). To see how, we need more people than a
clinic has. The Medical Expenditure Panel Survey (MEPS) records what a sample of
people in US households spent on health care in 2022.[^1] The data are real.
The amounts are US dollars of 2022, at US prices, so take the shapes and the
methods home, not the levels.

## The average that fits nobody

Spending here means every payment for care, by the family, an insurer or a public
programme. It leaves out premiums and medicines bought over the counter. We keep
the adults who answered two questions that we need later: whether a doctor ever
told them they had coronary heart disease, and how they rate their health.

That leaves 17,181 people. Another
206 adults gave no answer, and
188 people in the file have no age. The last line of code
needs a word. A survey like this asks some groups more often than their share of the
country. Each person's **weight** says how many people they stand for. We scale
it to average 1 and use it in every average and model that describes the country.

Now the director's number, and two companions. The **mean** is the total divided
by the number of people. The **median** is the amount of the person in the middle
when everybody stands in order.

The mean is US\$ 7,694 and the median US\$ 1,799.
About 15 in 100 adults spent nothing at all. So the title of this
chapter exaggerates, and we own up to it: most people did spend something. What is
true is nearly as odd. 77
in 100 spent less than the mean, and one record holds US\$
1,338,276.

<figure id="fig-tail">
<img src="figures/fig-tail-1.svg" alt="Histogram with a very tall first stretch. A separate orange bar at zero holds about 15 percent of adults. The bars are highest just above zero and fall away into a long thin tail to 40,000 dollars. The median line stands near 1,800 and the mean line far to its right, near 7,700." loading="lazy">
<figcaption>Figure 1: Spending on health care of US adults in 2022, weighted, up to US$ 40,000. The orange bar is those who spent nothing. Solid line: mean; dashed line: median. MEPS, US$ of 2022.</figcaption>
</figure>

The shape in <a href="#fig-tail" class="quarto-xref">Figure 1</a> is **skewed**: a crowd near zero and a long **tail** to the
right. It does not even show everybody.
4 in 100 adults
lie beyond its right edge.

Another way to see it is to line people up from the lowest spender to the highest,
and add up their money as we walk along the line.

<figure id="fig-lorenz">
<img src="figures/fig-lorenz-1.svg" alt="A curve that stays almost flat along the bottom for the first half of adults, then bends upwards ever more steeply and shoots up at the right edge. It lies far below the diagonal line of equal spending." loading="lazy">
<figcaption>Figure 2: Share of all spending against share of adults, from least to most spending. On the dashed line everybody would spend the same. MEPS 2022, weighted.</figcaption>
</figure>

The half who spent least account for 3% of the money. The top
5% account for 46%, and the top 1% for 19%. A curve
like <a href="#fig-lorenz" class="quarto-xref">Figure 2</a> is named after Lorenz, who drew such curves for wealth. The
further it sags below the diagonal, the more the total depends on a few.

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
    "orange: spent nothing", "solid line: mean",
    "dashed line: median", sep = "\n")) +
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
ggplot(sorted, aes(100 * people, 100 * money)) +
  geom_abline(linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 1.2) +
  coord_equal() +
  labs(x = "Adults, lowest spenders first (%)",
       y = "Share of all spending (%)")
```

{{% /lectures/code %}}

## The director buys totals

"Then give me the median," says the director. "It sounds like my patients."

It does, and it would sink the department. Take 1,000 adults like these.

The bill is the sum of all their bills, and only the mean times the number of
people gives the sum back. A budget from the median would cover about
23% of it. Thompson and Barber made this point for
costs in trials: decisions about budgets need the arithmetic mean, even when the
data are badly skewed.[^2]

So the mean is the right target. It is just hard to hit. The single largest record
holds
0.9%
of all the money in a sample of 17,181 people. And the director does
not want one mean. The director wants to know what *this* kind of patient will
cost, such as one with heart disease.

{{% lectures/code %}}

``` r
c(mean_times_1000 = 1000 * mean_spend,
  median_times_1000 = 1000 * median_spend)
```

      mean_times_1000 median_times_1000 
              7694110           1799000 

{{% /lectures/code %}}

## A straight line in dollars

The obvious tool is the one from [Drawing the
Line](/lectures/biostatistics/cor/): **linear regression**, which adds or subtracts
a fixed number of dollars for each thing we know about a person.

Here `sex` is 1 for men, `health` runs from 1 (excellent) to 5 (poor), and
`factor()` gives each step its own number. Heart disease adds US\$
8,532. It also gives 496 people a
negative bill, the lowest US\$ 4,678 below zero. No clinic
has yet paid patients back for being healthy.

There is a second weakness. We refit the line without the 1% of people in the
sample with the largest bills.

The figure for heart disease drops from US\$ 8,532 to US\$
5,783. We may not delete these people: their money
was spent. The point is that 172 records can move the
answer this far.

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

A classic remedy for a long tail is the **logarithm**, which turns "ten times as
much" into one step, whether from 100 to 1,000 or from 10,000 to 100,000. Zero has
no logarithm, so for now we keep only those who spent something.

<figure id="fig-log">
<img src="figures/fig-log-1.svg" alt="A nearly symmetric bell-shaped histogram on an axis running from 1 dollar to a million in steps of ten. The dashed line sits at the middle of the bell, about 2,400 dollars. The solid line stands well to the right, about 9,000 dollars." loading="lazy">
<figcaption>Figure 3: Spending of adults who spent something, on a logarithmic axis. Solid line: the mean in dollars. Dashed line: the mean of the logarithms, turned back into dollars. MEPS 2022, weighted.</figcaption>
</figure>

<a href="#fig-log" class="quarto-xref">Figure 3</a> is a handsome bell, and it is tempting to relax. But taking `exp()` of the
mean logarithm does not give the mean. It gives the **geometric mean**, US\$
2,446, when the spenders' mean is US\$
9,055. A budget built on it would
miss most of the money.

Duan's **smearing** estimate repairs this.[^3] For each person we ask how many
times larger or smaller their bill is than the back-transformed value, and
multiply that value by the average of those factors.

The factor is 3.7, and it returns the mean to the dollar. With one
group it has to: the two steps together simply average the original bills. The test comes when we add what we know
about people and regress the logarithm on it.

The one factor for everybody is 3.3. But people with heart disease
need only 2.2, and the others
3.3. With one factor, the model says that spenders
with heart disease cost US\$ 34,491 on average. They cost
US\$ 20,947.

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="Two bell-shaped curves over an axis of ratios from about a hundredth to a hundred. The dashed curve for heart disease is taller and narrower; the solid curve for people without it spreads more widely, with more weight far from one." loading="lazy">
<figcaption>Figure 4: What is left over on the log scale: each bill divided by the model’s back-transformed value. Solid: no heart disease; dashed: heart disease. MEPS 2022, adults who spent something, weighted.</figcaption>
</figure>

The reason is in <a href="#fig-spread" class="quarto-xref">Figure 4</a>. Bills of people with heart disease vary less around
their typical value on the log scale. The mean in dollars depends on both the
centre and the spread of the logarithms, so two groups with different spread need
two factors.[^4] Statisticians call unequal spread
**heteroscedasticity**. A factor per group helps here, but the spread also differs
with age, and we cannot split forever.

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

``` r
amounts <- 10^(1:6)
shown_as <- format(amounts, big.mark = ",", scientific = FALSE,
                   trim = TRUE)
ggplot(spenders, aes(spending, weight = w)) +
  geom_histogram(bins = 45) +
  scale_x_log10(breaks = amounts, labels = shown_as) +
  geom_vline(xintercept = exp(weighted.mean(logs, spenders$w)),
             linetype = "dashed") +
  geom_vline(xintercept = weighted.mean(spenders$spending,
                                        spenders$w)) +
  labs(x = "US$ spent in 2022 (logarithmic)",
       y = "Adults (weighted)")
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
  labs(x = "Bill divided by back-transformed value",
       y = "Density", colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## Model the mean itself

The trouble came from modelling the mean of the logarithm and wanting the
logarithm of the mean. A **generalised linear model** (GLM) lets us model the
second directly:

$$\log E(y \mid x) = \beta_0 + \beta_1 x_1 + \beta_2 x_2 + \dots$$

Read \(E(y \mid x)\) as "the mean spending of people with these characteristics".
The logarithm is here called the **link**. It goes on the mean, not on each bill,
so there is nothing to smear. We also tell the model how the noise behaves. The
**gamma** choice says that the standard deviation grows in proportion to the mean,
so a miss of US\$ 1,000 matters more among small bills than among large ones.

After `exp()`, each number is a **ratio of means**. Among adults who spent
something, those told of heart disease spent 1.7
times as much as others of the same age, sex, insurance and self-rated health.
Ten more years of age go with a ratio of
1.13, and poor health against excellent with
4.72. The intercept is the value for
a person who does not exist, aged zero, and we leave it alone.

People with private or public insurance spent about three times as much as people
with none. That is an association, and we take it no further: the insured and the
uninsured differ in much more than a card.

The gamma guess about the noise can be wrong. The fitted means usually hold up
when it is, at some cost in precision. No estimator wins for all kinds of data,
so the choice has to be checked.[^5]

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
So we split the question. Does this person spend anything? If so, how much? This
is the **two-part model**:

$$E(y \mid x) = \Pr(y > 0 \mid x) \times E(y \mid y > 0, x)$$

The first part is a **logistic regression**, the model for yes or no that
[Predicting Yes or No](/lectures/biostatistics/glm/) builds. The second is the
gamma model we already have.

(`quasibinomial` gives the same coefficients as `binomial`, without complaining
about weights that are not whole numbers.) The odds of spending anything are
3.6 times as high with heart disease. A
ratio of odds and a ratio of means are not an amount of money, and the director
wants money.

So we ask the model the same question about everybody, twice. What would it expect
if this person had been told of heart disease? And if not? Then we average the
differences. This is the **average marginal effect**.

The difference is US\$ 6,036 a year. To see how
far chance could have moved it, we use the **bootstrap**: draw as many people as
we have, with replacement, fit both parts again, and repeat. We do it 200 times,
which is enough for a rough interval. Each fit starts from the answer we already
have, to save time.

The 95% confidence interval for the difference runs from US\$
4,429 to US\$ 7,828, and for the
ratio of means among spenders from 1.49 to
1.93.

That "difference" depends on what we hold equal. We compare three versions: none,
the usual background, and also self-rated health.

The raw gap of US\$ 13,513 shrinks to US\$
7,598, mostly because people with heart
disease are older, 70
years on average against 47. It shrinks again to US\$ 6,036
when we compare people who rate their health alike. But heart disease makes people
feel worse, so that last step may remove part of what we are after. None of the
three is "the cost of heart disease". Each answers its own question.

{{% lectures/code %}}

``` r
adults$any <- as.numeric(adults$spending > 0)
whether <- glm(update(model, any ~ .), family = quasibinomial,
               data = adults, weights = w)
round(exp(coef(whether))["heart"], 2)
```

    heart 
     3.58 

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

A model should predict people it has not seen. In **cross-validation** we cut the
sample into ten parts, fit on nine, predict the tenth, and rotate until everybody
has been predicted once. The straight line stands alone. The other two are
two-part models with the same first part, and differ in how they estimate the
amount.

The **mean error** says whether a model is too high or too low on the whole. The
logarithm with one factor predicts US\$ 1,276
too much per person. The **root mean squared error** (RMSE) measures the size of
the misses, and lets large ones count most. It is US\$
21,375 for the two-part gamma. Giving
everybody the same mean would score US\$
22,031. So no
model here can tell what one person will spend, and the straight line is as close
as the rest.

A budget needs groups to come out right. We sort people by what each model
predicted, cut them into tenths, and set the mean prediction of each tenth beside
what those people did spend.

<figure id="fig-tenths">
<img src="figures/fig-tenths-1.svg" alt="Three panels of ten dots each with a diagonal line. The two-part gamma dots lie close to the line throughout. The straight-line dots are near it but the lowest tenth is above the line. In the log and smear panel the highest tenth falls far to the right of and below the line: about 31,000 predicted against 21,000 observed." loading="lazy">
<figcaption>Figure 5: Mean observed against mean predicted spending in tenths of each model’s predictions, ten-fold cross-validation, MEPS 2022, weighted. On the dashed line a model is right. Axes in thousands of US$.</figcaption>
</figure>

The averaged errors hid what <a href="#fig-tenths" class="quarto-xref">Figure 5</a> shows. The straight line expects US\$
236 from its lowest tenth, who spent US\$
1,383. The smeared logarithm expects US\$
30,918 from its highest tenth, who spent US\$
20,872. The two-part gamma model stays close to the diagonal
from end to end.

For people with heart disease, who spent US\$ 20,579 on average, the
straight line predicts US\$ 20,578, the logarithm US\$
33,938 and the two-part gamma US\$ 21,758, which is
6% high. The line
does well there for a plain reason: it is built to match group means of the
things it contains. A review of methods for costs also finds simple ones good
enough for means when samples are large.[^6] We choose the two-part gamma because it also avoids negative
bills and keeps its tenths honest.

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
  data.frame(model = m, by_tenth(out[, m]))))
tenths$model <- factor(tenths$model, colnames(out))
ggplot(tenths, aes(predicted / 1000, observed / 1000)) +
  geom_abline(linetype = "dashed") +
  geom_point(size = 2.5) +
  facet_wrap(~model) +
  coord_equal(xlim = c(0, 32), ylim = c(0, 32)) +
  labs(x = "Predicted (US$ thousands)",
       y = "Observed (US$ thousands)")
```

{{% /lectures/code %}}

## What the model does not know

First, the weights. Without them we would have described the sample, not the
country.

Second, the **survey design**. MEPS did not draw people one at a time. It sampled
areas, then households, within layers of the country. Our bootstrap draws persons
as if each had been picked alone, and our file does not hold the design variables.
The interval is probably too narrow.

Third, cause. People told of heart disease differ from others in ways we did not
record. To be told, you must also have seen a doctor, and seeing doctors costs
money. So US\$ 6,036 is what goes with a
diagnosis among people otherwise alike in four respects. It is not what we would
save by preventing a case. And the survey leaves out nursing homes, where some of
the most expensive people live.

If you go further, Deb and Norton's review of two-part models for spending, and of
models for counts such as visits, is a good next step.[^7]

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

## What we can say now

We can say that spending is mostly small and sometimes huge: about 15 in
100 US adults spent nothing in 2022, and 5 in 100 accounted for
46% of the money. We can say that a budget needs the mean, that the
mean of a logarithm is something else, and that a two-part model predicts groups
well and can be checked. We can say that adults with a diagnosis of heart disease
spent about US\$ 6,036 more a year than others
alike in age, sex, insurance and self-rated health.

We cannot say what one person will spend, or that heart disease caused the whole
difference. Nor can we carry these dollars to a clinic in another country.

The director takes this calmly. "Fine. You can tell me what people will cost. You
keep telling me what I pay." A pause. "What do I get for it?"

Money cannot answer that. We need a measure of what a year of life is like, and
that is [How Much Is a Better Year?](/lectures/health-econ/outcomes/)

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

[^6]: Mihaylova, B., Briggs, A., O'Hagan, A., & Thompson, S. G. (2011).
    Review of statistical methods for analysing healthcare resources and costs.
    *Health Economics*, 20(8), 897--916. <https://doi.org/10.1002/hec.1653>

[^7]: Deb, P., & Norton, E. C. (2018). Modeling health care expenditures and
    use. *Annual Review of Public Health*, 39, 489--505.
    <https://doi.org/10.1146/annurev-publhealth-040617-013517>
