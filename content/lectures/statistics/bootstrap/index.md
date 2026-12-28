---
title: One Sample, a Thousand Times
description: >-
  A median has no formula on the doctor's sheet, so we let the one sample we
  have play the whole population and draw from it thousands of times. The
  bootstrap shows how far an answer scatters, and simulation shows where its 95%
  does not keep its word.
date: 2020-12-05T00:00:00.000Z
weight: 60
tags:
  - sampling
  - uncertainty
  - r
math: true
params:
  kind: lecture
---


A manager has asked the doctor what a typical person spends on health care in a
year. Your folder of heart patients says nothing about money, so the doctor
takes figures for 200 other people and sends the middle one upstairs. It comes
back with a line underneath in the statistician's handwriting, "How sure are
you?"

The figure is your business too, since you look after the numbers at the heart
clinic ([Two Honest Teams](/lectures/statistics/variation/) tells how the
statistician came to question them). The doctor climbs the stairs. "Of a median?
There is no formula on my sheet."

The Medical Expenditure Panel Survey records what was spent on the care of
people in US households.[^1] Our file holds 21,747 of them,
for 2022. As with the town of blood pressures there, we **pretend** that they
are a town in which everybody has been asked, and that our 200 are a team drawn
from it by lot. The real survey gave each person a weight and picked households
in clusters. We ignore both, so nothing here is a figure for the United States.

<figure id="fig-team">
<img src="figures/fig-team-1.svg" alt="Histogram of what was spent on 200 people in a year. The bars are very tall near zero and fall away quickly to a few lone values as far as 48,525 dollars. The median line stands near 1,536 and the average line near 4,555." loading="lazy">
<figcaption>Figure 1: Our 200. Most spent little, a few a great deal.</figcaption>
</figure>

The **median** is the middle value. Half of our team cost less than
US\$ 1,536 and half cost more. <a href="#fig-team" class="quarto-xref">Figure 1</a> shows why the average,
US\$ 4,555, is a poor picture of anybody.

{{% lectures/code %}}

``` r
meps <- read.csv("../../data/meps.csv")
spend <- meps$spending # US dollars in 2022, one value a person
length(spend)
```

    [1] 21747

``` r
c(mean = mean(spend), median = median(spend), max = max(spend))
```

           mean      median         max 
       7780.255    1679.000 1338276.000 

``` r
set.seed(1)
team <- meps[sample(nrow(meps), 200), ]
x <- team$spending # our team's 200 values
c(median = median(x), mean = mean(x), max = max(x))
```

      median     mean      max 
     1536.00  4555.45 48525.00 

``` r
library(ggplot2)
ggplot(data.frame(x), aes(x / 1000)) +
  geom_histogram(binwidth = 2, boundary = 0) +
  geom_vline(xintercept = median(x) / 1000, linewidth = 0.8) +
  geom_vline(xintercept = mean(x) / 1000, linewidth = 0.8,
             linetype = "dashed") +
  annotate("text", x = 9, y = 90, hjust = 0,
           label = "Solid: median\nDashed: average") +
  labs(x = "Spending in a year (thousand US dollars)",
       y = "People")
```

{{% /lectures/code %}}

## The recipe is for something else

The doctor's sheet does have one recipe for doubt. Take how much the people
differ, divide by the square root of their number, and you have the **standard
error** of an *average*, which is how far it typically moves from one team to
the next. The doctor borrows it for the median.

That gives US\$ 551. Two of those either side of our median make a
range from US\$ 456 to US\$ 2,616. Because the town is a pretence, we can mark the work.
We send 5,000 teams of 200 and let each report its median. Those medians
typically stray by US\$ 334. The borrowed recipe is
1.7 times too wide.

The recipe measured the wrong thing. A few very large bills throw an average
about, and they hardly move the person in the middle.

{{% lectures/code %}}

``` r
se_mean <- sd(x) / sqrt(200) # the standard error of an average
se_mean
```

    [1] 551.0247

``` r
median(x) + c(-1.96, 1.96) * se_mean
```

    [1]  455.9917 2616.0083

``` r
set.seed(10)
real <- replicate(5000, median(sample(spend, 200)))
sd(real)
```

    [1] 333.7063

{{% /lectures/code %}}

## Let the sample play the town

In real life there is no town to go back to. The nearest thing we have is our 200
people, who are the best picture of the town that we own, so we let them play it.

Write each person's spending on a ticket. Draw one, note it, **put it back**, and
go on until the new team is as large as the old.

{{% lectures/walkthrough id="1" %}}
What does one redraw of ten people look like?
<!--slot-->

1.  Number ten of our people 1 to 10 and write down their spending in US dollars.

    6,454; 1,703; 729; 5,135; 301; 12,033; 10,241; 654; 4,509; 7,814

2.  Draw a number from 1 to 10, note it, put it back. Do this ten times.

    5, 6, 6, 8, 1, 1, 9, 2, 1, 3

3.  Count the seats and see that person 1 came three times and person 6 came twice. People 4, 7 and 10 stayed out.

4.  Take the median of this new team, halfway between its fifth and sixth
    amounts.

    US\$ 5,482

{{% lectures/result %}}

This redraw has a median of US\$ 5,482, where the ten people
themselves had US\$ 4,822.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
ten <- x[1:10] # the first ten people of our team
set.seed(2)
who <- sample(10, replace = TRUE)
who
```

     [1] 5 6 6 8 1 1 9 2 1 3

``` r
times <- table(factor(who, levels = 1:10))
c(median_ten = median(ten), median_redraw = median(ten[who]))
```

       median_ten median_redraw 
           4822.0        5481.5 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Now do it with all 200, 5,000 times, noting the median each time.

This is the **bootstrap**, introduced by Bradley Efron in 1979.[^2] The pile
of medians is the **bootstrap distribution**. A redraw of 200 is hardly ever our team again. On average about
37 people in 100 stay out of it, and others come
twice or three times to fill their seats.

{{% lectures/deeper %}}
The plug-in idea, and how many redraws are enough
<!--slot-->

Call \(F\) the distribution of spending in the town. A number about the town,
such as its median, is something computed from it: <span class="lc-nowrap">\(\theta = t(F)\).</span> We do not
have <span class="lc-nowrap">\(F\).</span> We have \(n\) values, and the **empirical CDF** gives each of them
the same weight:

$$\hat{F}(v) = \frac{\#\{x_i \le v\}}{n}$$

The **plug-in** estimate is the same computation on <span class="lc-nowrap">\(\hat{F}\),</span>
<span class="lc-nowrap">\(\hat{\theta} = t(\hat{F})\).</span> The bootstrap plugs in a second time. We want to
know how \(\hat{\theta}\) scatters in samples from <span class="lc-nowrap">\(F\),</span> and we look at how it
scatters in samples from <span class="lc-nowrap">\(\hat{F}\).</span> Drawing from \(\hat{F}\) is drawing from
our values with replacement.

**Who stays out.** One draw misses a given person with probability
<span class="lc-nowrap">\(1 - 1/n\),</span> and all \(n\) draws miss with

$$\left(1 - \frac{1}{n}\right)^n \rightarrow e^{-1} \approx 0.368$$

For ten people it is 0.349, and for 200 people it is
0.367.

**The ideal bootstrap** would use every possible redraw. There are \(n^n\)
ordered ones, far too many to list, so we take \(B\) at random. That adds
**Monte Carlo error**, noise from the computer's lot, which more redraws shrink.
For the average we need no computer at all. The ideal standard error is

$$\sqrt{\frac{n-1}{n}} \cdot \frac{s}{\sqrt{n}}$$

**How many redraws?** Run the whole bootstrap 20 times over, and see how much
the upper end of the median's range moves from run to run.

With 200 redraws the end moves by about US\$ 61 from run to run,
with 5,000 by about US\$ 9. For a standard error of a roughly
bell-shaped pile, the relative Monte Carlo error is near <span class="lc-nowrap">\(1/\sqrt{2B}\),</span> so a
few thousand are plenty. The ends of an interval sit in the tails and need more:
Hesterberg, whose review is cited below, recommends 10,000 for routine use. More redraws remove
only the computer's noise. The data stay the same.

{{% lectures/code %}}

``` r
set.seed(7)
averages <- replicate(10000, mean(sample(x, replace = TRUE)))
c(ideal = sqrt(199 / 200) * sd(x) / sqrt(200),
  redraws = sd(averages))
```

       ideal  redraws 
    549.6454 551.5801 

``` r
upper <- function(B) {
  medians <- replicate(B, median(sample(x, replace = TRUE)))
  quantile(medians, 0.975)
}
set.seed(8)
B <- c(200, 1000, 5000)
wobble <- sapply(B, function(b) sd(replicate(20, upper(b))))
data.frame(redraws = B, sd_of_upper_end = wobble)
```

      redraws sd_of_upper_end
    1     200       61.173430
    2    1000       16.762874
    3    5000        8.635393

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(2)
again <- replicate(5000, median(sample(x, replace = TRUE)))
sd(again)
```

    [1] 296.5465

{{% lectures/then %}}
The plug-in idea, and how many redraws are enough
{{% /lectures/then %}}
{{% /lectures/code %}}

## The redraws copy the scatter

<a href="#fig-piles" class="quarto-xref">Figure 2</a> puts the pile of 5,000 real teams above the pile of 5,000 redraws.
Below them is a third team, one that we picked because it landed low.

<figure id="fig-piles">
<img src="figures/fig-piles-1.svg" alt="Three histograms of medians, one above the other. The first, of real teams, spreads widely around the town's median of 1,679 dollars. The second, redraws of our team, has a similar width and sits a little lower, around 1,536. The third, redraws of a low team, sits clearly lower, around 1,112." loading="lazy">
<figcaption>Figure 2: Medians from teams of 200. The solid line is the town’s median and each dashed line the redrawn team’s own.</figcaption>
</figure>

Look at the widths first. The real medians scatter by US\$ 334, our
redraws by US\$ 297, the low team's by US\$ 374.
They are roughly the right size, and we needed no formula.

Now the centres. The real pile stands on the town's median,
US\$ 1,679. Each redraw pile stands on its own team's, ours on
US\$ 1,536, the low one on US\$ 1,112. Drawing five
million times instead of 5,000 would not add one person. Redrawing shows
scatter and cannot bring an answer closer to the truth.

{{% lectures/code %}}

``` r
set.seed(3)
low <- sample(spend, 200) # a team that happens to land low
set.seed(4)
again_low <- replicate(5000, median(sample(low, replace = TRUE)))
c(median = median(low), sd_of_redraws = sd(again_low))
```

           median sd_of_redraws 
        1112.0000      373.7467 

``` r
panels <- c("5,000 real teams", "Our team, redrawn",
            "A low team, redrawn")
panels <- factor(panels, levels = panels)
piles <- data.frame(value = c(real, again, again_low),
                    panel = rep(panels, each = 5000))
own <- data.frame(panel = panels[2:3],
                  at = c(median(x), median(low)))
ggplot(piles, aes(value)) +
  geom_histogram(binwidth = 100, boundary = 50) +
  geom_vline(xintercept = median(spend), linewidth = 0.9) +
  geom_vline(data = own, aes(xintercept = at),
             linetype = "dashed", linewidth = 0.9) +
  facet_wrap(~panel, ncol = 1) +
  scale_y_continuous(breaks = c(0, 500, 1000)) +
  coord_cartesian(xlim = c(400, 3000)) +
  labs(x = "A median (US dollars)", y = "Teams or redraws")
```

{{% /lectures/code %}}

## From a pile to a range

The simplest way to turn the pile into a range is to keep its middle.

{{% lectures/walkthrough id="2" %}}
What range can we give for the median?
<!--slot-->

1.  Line up the 5,000 redrawn medians from smallest to largest.

2.  We want the middle 95 in 100, so cross out 2.5 in 100 at each end.

    125 at the bottom, 125 at the top

3.  Read off the first and last that are left, in US dollars.

    1,046 and 2,371

{{% lectures/result %}}

Plausible values for the town's median run from US\$ 1,046 to
US\$ 2,371 (a 95% confidence interval).

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
sorted <- sort(again)
sorted[c(126, 4875)]
```

    [1] 1045.5 2371.0

``` r
quantile(again, c(0.025, 0.975))
```

        2.5%    97.5% 
    1045.500 2371.087 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is the **percentile interval**. Our US\$ 1,536 does not sit in
its middle, because the pile leans and the range leans with it. A **95%
confidence interval** comes from a recipe that promises to catch the truth 95
times in 100. The same method works on almost any number that we can compute
again, and <a href="#tbl-three" class="quarto-xref">Table 1</a> gives three.

{{% lectures/table id="tbl-three" %}}

<div class="table-scroll">

| Number | Ours | Range |
|:--------------------------------------------------|------:|--------------:|
| Median spending (dollars), our 200 | 1,536 | 1,046 to 2,371 |
| Correlation of age with highest heart rate, 303 patients | -0.40 | -0.49 to -0.30 |
| Average spending, women over men, our 200 | 1.42 | 0.89 to 2.34 |

</div>

<!--slot-->
Table 1: One method on three numbers. Ranges are 95% percentile intervals.
{{% /lectures/table %}}

The second row uses your folder and a number from
[Drawing the Line](/lectures/biostatistics/cor/). The third range includes 1,
which would mean equal spending, so our team cannot tell whether more is spent
on women or on men. <a href="#tbl-kinds" class="quarto-xref">Table 2</a> sets the percentile interval beside its relatives.

{{% lectures/table id="tbl-kinds" %}}
<div class="table-scroll">

| Kind | What it does | Worth knowing |
|:-----------------------|:-----------------------|:-----------------------|
| Percentile | keeps the middle of the pile | simple, can be too narrow |
| Basic | mirrors those ends around our value | leans the wrong way on skewed data |
| BCa | shifts the cuts for bias and skew | a common upgrade |
| Bootstrap t | redraws the number *divided by its error* | needs an error each time |

</div>
<!--slot-->
Table 2: Four ways from the pile to a range.
{{% /lectures/table %}}
{{% lectures/deeper %}}
The four intervals in formulas, checked against a package
<!--slot-->

Let \(\hat{\theta}\) be our number and \(q_p\) the value with a share \(p\) of
the redrawn numbers \(\hat{\theta}^*\) below it.

**Percentile:** from \(q_{0.025}\) to <span class="lc-nowrap">\(q_{0.975}\).</span> Several chapters use it,
for [a correlation](/lectures/biostatistics/cor/),
[a gap between averages](/lectures/biostatistics/par-meandiff/),
[a share of wins](/lectures/biostatistics/nonpar-meandiff/),
[a product of two slopes](/lectures/psychological-statistics/path/),
[a ranking of households](/lectures/health-economics/equity/) and
[nights in hospital](/lectures/health-economics/budget/).

**Basic** assumes that the error \(\hat{\theta} - \theta\) behaves like
<span class="lc-nowrap">\(\hat{\theta}^* - \hat{\theta}\),</span> and solves for <span class="lc-nowrap">\(\theta\):</span>

$$\left[ 2\hat{\theta} - q_{0.975}, \ 2\hat{\theta} - q_{0.025} \right]$$

**BCa**, bias-corrected and accelerated, moves the two shares.[^3] The
bias term asks what share of the redraws fell below our value:

$$z_0 = \Phi^{-1}\left( \frac{\#\{\hat{\theta}^* < \hat{\theta}\}}{B} \right)$$

The **acceleration** \(a\) measures how the standard error changes as the truth
changes. It can be estimated by leaving out one person at a time, giving
\(\hat{\theta}_{(i)}\) with average \(\hat{\theta}_{(\cdot)}\) and differences
\(d_i = \hat{\theta}_{(\cdot)} - \hat{\theta}_{(i)}\):

$$a = \frac{\sum d_i^3}{6 \left( \sum d_i^2 \right)^{3/2}}$$

With \(z_p\) the normal quantile, \(\Phi\) the normal CDF and
<span class="lc-nowrap">\(w = z_0 + z_p\),</span> the end that the percentile interval takes at \(p\) is taken
instead at

$$\Phi\left( z_0 + \frac{w}{1 - a w} \right)$$

If \(z_0\) and \(a\) are zero, this is the percentile interval again. For an
average, \(d_i\) is proportional to <span class="lc-nowrap">\(x_i - \bar{x}\).</span>

**Bootstrap t.** For each redraw, compute
\(t^* = (\hat{\theta}^* - \hat{\theta}) / \mathrm{SE}^*\), with the standard
error of that redraw. Its quantiles \(t^*_p\) replace the table of the t
distribution, and the ends swap places:

$$\left[ \hat{\theta} - t^*_{0.975} \mathrm{SE}, \ \hat{\theta} - t^*_{0.025} \mathrm{SE} \right]$$

All four by hand, for our team's average spending, and the same from the
`boot` package:

{{% lectures/table %}}
<div class="table-scroll">

| Kind        |        By hand |        Package |
|:------------|---------------:|---------------:|
| Percentile  | 3,536 to 5,700 | 3,536 to 5,700 |
| Basic       | 3,411 to 5,575 | 3,411 to 5,575 |
| BCa         | 3,642 to 5,830 | 3,642 to 5,830 |
| Bootstrap t | 3,610 to 5,882 | 3,610 to 5,882 |

</div>
<!--slot-->
Average spending of our 200, US dollars.
{{% /lectures/table %}}

They agree to the dollar.

**Which scale?** A percentile interval gives the same answer whether we work
with the average or its logarithm, and a BCa interval very nearly so: the ends
transform along. The bootstrap t does care, because \(t^*\) is closer to having one fixed distribution on some scales
than on others. For money the logarithm is a natural try. There
\(\mathrm{SE}\) is about <span class="lc-nowrap">\(s / (\bar{x} \sqrt{n})\).</span>

Here it gives 3,616 to 5,884, much the same as on the raw scale. That need not
be so with smaller samples.

{{% lectures/code %}}

``` r
library(boot)
stat <- function(d, i) c(mean(d[i]), var(d[i]) / length(i))
set.seed(4)
b <- boot(x, stat, R = 9999)
est <- mean(x)
m <- b$t[, 1]        # redrawn averages
se <- sqrt(b$t[, 2]) # and their standard errors
q <- function(v, p) quantile(v, p, type = 6, names = FALSE)
cut <- c(0.025, 0.975)
z0 <- qnorm(mean(m < est))
d <- x - est
a <- sum(d^3) / (6 * sum(d^2)^1.5)
w <- z0 + qnorm(cut)
hand <- rbind(
  percentile = q(m, cut),
  basic = 2 * est - q(m, rev(cut)),
  bca = q(m, pnorm(z0 + w / (1 - a * w))),
  boot_t = est - q((m - est) / se, rev(cut)) * sd(x) / sqrt(200))
ci <- boot.ci(b, type = c("perc", "basic", "bca", "stud"))
package <- rbind(ci$percent[4:5], ci$basic[4:5],
                 ci$bca[4:5], ci$student[4:5])
round(cbind(hand, package))
```

               [,1] [,2] [,3] [,4]
    percentile 3536 5700 3536 5700
    basic      3411 5575 3411 5575
    bca        3642 5830 3642 5830
    boot_t     3610 5882 3610 5882

``` r
c(a = a, z0 = z0)
```

             a         z0 
    0.03706993 0.03849009 

``` r
t_log <- (log(m) - log(est)) / (se / m)
log_t <- exp(log(est) - q(t_log, rev(cut)) *
               sd(x) / (est * sqrt(200)))
log_t
```

    [1] 3616.440 5884.456

{{% /lectures/code %}}
{{% /lectures/deeper %}}

All of them make the same promise of 95 in 100, and we have not yet seen any of
them keep it.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
set.seed(3)
cors <- replicate(10000, {
  i <- sample(nrow(heart), replace = TRUE)
  cor(heart$age[i], heart$thalach[i])
})
women <- team$sex == 0
ratios <- replicate(10000, {
  i <- sample(200, replace = TRUE)
  mean(x[i][women[i]]) / mean(x[i][!women[i]])
})
r <- cor(heart$age, heart$thalach)
ratio <- mean(x[women]) / mean(x[!women])
quantile(cors, c(0.025, 0.975))
```

          2.5%      97.5% 
    -0.4873983 -0.2999855 

``` r
quantile(ratios, c(0.025, 0.975))
```

         2.5%     97.5% 
    0.8882275 2.3449631 

{{% lectures/then %}}
The four intervals in formulas, checked against a package
{{% /lectures/then %}}
{{% /lectures/code %}}

## Counting how often a range is right

Try our own team on the average. The town's average is
US\$ 7,780, the team's US\$ 4,555.

The **usual recipe** (average plus or minus about two standard errors) says
3,469 to 5,642, the percentile interval
3,548 to 5,700. The most generous of all five ways stops at
US\$ 5,890. Every one misses.

One miss cannot tell bad luck from a bad recipe. We give the recipe to 2,000
teams of 30, the size of a small study, and count how often it catches the truth,
its **coverage**.

<figure id="fig-hundred">
<img src="figures/fig-hundred-1.svg" alt="A hundred horizontal lines, one above the other, each a team's range. Low teams at the bottom have short ranges that end before the town's average of 7,780 dollars, and these are the misses. Higher up the ranges grow longer and cross the line." loading="lazy">
<figcaption>Figure 3: 100 teams of 30, one range each. 25 of these miss the town’s average (upright line). Of all 2,000, 19 in 100 did. Long ranges run off the edge.</figcaption>
</figure>
{{% lectures/keynumber %}}
81 in 100
<!--slot-->

95% percentile intervals from teams of 30 contain the town's average spending.
The usual recipe does no better, with 81.

{{% /lectures/keynumber %}}

<a href="#fig-hundred" class="quarto-xref">Figure 3</a> shows how they fail. The misses are nearly all on one side, where a
team reports a low average and with it a short range.

The cause is the few very expensive people. The dearest 5 in 100 of the town each
cost more than US\$ 34,376. A team of 30 has none of them
22 times in 100, and then its range catches the truth
only 26 times in 100, against 96 for the
others.

A redraw can repeat what is in the sample but cannot invent what is not there, so
**nothing in the sample tells you what is missing from it**. More people help,
slowly, and some recipes cope better than others.

<figure id="fig-cover">
<img src="figures/fig-cover-1.svg" alt="A dot chart of five kinds of range at three team sizes. All dots lie left of the dashed line at 95. With 30 people the basic interval is lowest at about 75 and the bootstrap t highest at about 91. With 400 people all lie between about 89 and 93." loading="lazy">
<figcaption>Figure 4: How often a “95%” range catches the town’s average. The dashed line is the promise.</figcaption>
</figure>

With 400 people the percentile interval catches the truth
91 times in 100 and the usual recipe
90, which is better and still short. The bootstrap t
comes nearest, with 91 in 100 from 30 people, at the
price of ranges typically 1.6 times
as long. Each count is itself uncertain by about a point.

Percentile intervals are known to be too narrow in small samples.[^4]
For the clinic, a few dozen patients are a shaky base for a range around any
average in which rare large values count for much, such as cost.

{{% lectures/code %}}

``` r
ranges <- function(x, B) {
  n <- length(x)
  again <- matrix(x[sample.int(n, n * B, replace = TRUE)], n)
  means <- colMeans(again) # B redrawn averages
  ses <- sqrt((colSums(again^2) - n * means^2) / (n - 1) / n)
  est <- mean(x)
  se <- sd(x) / sqrt(n)
  cut <- c(0.025, 0.975)
  z0 <- qnorm(mean(means < est))                # BCa
  a <- sum((x - est)^3) / (6 * sum((x - est)^2)^1.5)
  w <- z0 + qnorm(cut)
  out <- rbind(
    usual = est + qt(cut, n - 1) * se,
    percentile = quantile(means, cut),
    basic = 2 * est - quantile(means, rev(cut)),
    bca = quantile(means, pnorm(z0 + w / (1 - a * w))),
    boot_t = est - quantile((means - est) / ses, rev(cut)) * se)
  colnames(out) <- c("low", "high")
  out
}
```

``` r
set.seed(5)
ours <- ranges(x, 9999)
round(ours)
```

                low high
    usual      3469 5642
    percentile 3548 5700
    basic      3411 5563
    bca        3648 5859
    boot_t     3604 5890

``` r
truth <- mean(spend)
study <- function(n) {
  set.seed(1)
  replicate(2000, {
    y <- sample(spend, n)
    c(ranges(y, 999), mean = mean(y), dearest = max(y))
  })
}
sizes <- c(30, 100, 400)
sims <- lapply(sizes, study)
# rows 1 to 5 are the low ends, rows 6 to 10 the high ends
caught <- lapply(sims, function(s) {
  hit <- s[1:5, ] <= truth & s[6:10, ] >= truth
  rownames(hit) <- rownames(ours)
  hit
})
cover <- sapply(caught, rowMeans) * 100
dimnames(cover) <- list(rownames(ours), paste("n =", sizes))
round(cover, 1)
```

               n = 30 n = 100 n = 400
    usual        80.7    87.0    90.3
    percentile   80.9    87.7    90.8
    basic        75.3    84.1    88.8
    bca          84.4    90.0    91.6
    boot_t       91.0    92.0    93.3

``` r
# typical length of a range from 30 people, in US dollars
long <- apply(sims[[1]][6:10, ] - sims[[1]][1:5, ], 1, median)
names(long) <- rownames(ours)
round(long)
```

         usual percentile      basic        bca     boot_t 
          9481       8793       8793       9964      14145 

``` r
ggplot(first, aes(y = rank, colour = caught,
                  linewidth = caught)) +
  geom_segment(aes(x = low / 1000, xend = high / 1000,
                   yend = rank)) +
  geom_vline(xintercept = truth / 1000) +
  scale_colour_manual(values = c(caught = "#0f7981",
                                 missed = "#8a4b00")) +
  scale_linewidth_manual(values = c(caught = 0.5, missed = 1.2)) +
  coord_cartesian(xlim = c(0, 30)) +
  labs(x = "Average spending (thousand US dollars)", y = NULL,
       colour = NULL, linewidth = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
dear <- quantile(spend, 0.95) # the dearest 5 in 100 start here
dear
```

        95% 
    34375.9 

``` r
none <- s30["dearest", ] <= dear
mean(none)                     # teams without any of them
```

    [1] 0.217

``` r
tapply(caught[[1]]["percentile", ], none, mean)
```

        FALSE      TRUE 
    0.9623244 0.2557604 

``` r
kinds <- c("Usual recipe", "Percentile", "Basic", "BCa",
           "Bootstrap t")
teams <- paste(sizes, "people")
dots <- data.frame(
  kind = factor(rep(kinds, 3), levels = rev(kinds)),
  size = factor(rep(teams, each = 5), levels = teams),
  cover = as.vector(cover))
ggplot(dots, aes(cover, kind, shape = size, colour = size)) +
  geom_vline(xintercept = 95, linetype = "dashed") +
  geom_point(size = 3.2) +
  scale_colour_manual(
    values = c("#8a4b00", "#0f7981", "#161c26")) +
  scale_x_continuous(limits = c(74, 96),
                     breaks = c(75, 80, 85, 90, 95)) +
  labs(x = "Ranges that catch the truth, in 100", y = NULL,
       shape = NULL, colour = NULL)
```

{{% /lectures/code %}}

## Draw the way the data were drawn

So far each redraw picked people one at a time, as our team was picked. Not
every study is built so.

In Kumasi, Ghana, chance gave 32 health centres one of two kinds of care for high
blood pressure, either health insurance or insurance and nurses trained to treat.
These are 757 real patients, and we use the
641 with a systolic (upper) pressure both at the start and after
12 months.[^5] [Randomise the Village](/lectures/community-epidemiology/trial/) tells the
story. A redraw could pick patients or it could pick centres, and we try both.

{{% lectures/walkthrough id="3" %}}
How much more did pressure fall with nurses, and how sure is that?
<!--slot-->

1.  Average the change in pressure over the year, without and with nurses, in
    mm Hg.

    -16.6 and -19.6

2.  Take the difference between the two changes.

    -19.6 minus -16.6 = -3.0

3.  Redraw **patients** within each group. The spread of the redrawn differences
    is the standard error.

    1.5 mm Hg

4.  Redraw **health centres** instead, 16 in each group, each with all its
    patients.

    1.9 mm Hg

{{% lectures/result %}}

The 95% confidence interval runs from -6.7 to
0.7 mm Hg with centres redrawn, and from
-6.0 to -0.2 with patients redrawn.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
ins <- done$change[done$arm == "insurance"]
nur <- done$change[done$arm == "nurses"]
gap <- mean(nur) - mean(ins)
c(insurance = mean(ins), nurses = mean(nur), gap = gap)
```

     insurance     nurses        gap 
    -16.554717 -19.562539  -3.007822 

``` r
# one row for each centre: its sum, its patients, its kind of care
total <- tapply(done$change, done$centre, sum)
many <- as.vector(table(done$centre))
arm <- tapply(done$arm, done$centre, function(a) a[1])
table(arm)
```

    arm
    insurance    nurses 
           16        16 

``` r
set.seed(1)
by_patient <- replicate(10000,
  mean(sample(nur, replace = TRUE)) -
    mean(sample(ins, replace = TRUE)))
centres <- function(kind) {
  i <- sample(which(arm == kind), replace = TRUE) # 16 centres
  sum(total[i]) / sum(many[i])
}
by_centre <- replicate(10000,
  centres("nurses") - centres("insurance"))
rbind(patients = c(se = sd(by_patient),
                   quantile(by_patient, c(0.025, 0.975))),
      centres = c(sd(by_centre),
                  quantile(by_centre, c(0.025, 0.975))))
```

                   se      2.5%      97.5%
    patients 1.472636 -5.964515 -0.1869218
    centres  1.886470 -6.683932  0.7210083

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Pressure fell 3.0 mm Hg more where nurses treated, and the two
ways of redrawing disagree about whether no difference is still plausible.

<figure id="fig-ghana">
<img src="figures/fig-ghana-1.svg" alt="Two histograms one above the other, both centred near -3.0 mm Hg. The pile from redrawn patients is narrower and ends close to zero. The pile from redrawn centres is wider and reaches past zero." loading="lazy">
<figcaption>Figure 5: Values below zero mean a larger fall with nurses. The solid line is what the trial saw and the dashed line is no difference.</figcaption>
</figure>

Of the two piles in <a href="#fig-ghana" class="quarto-xref">Figure 5</a>, the wider one is the one to report. Chance chose
centres, and patients of one centre tend to resemble each other because they
share staff and a neighbourhood. Redrawing patients pretends that each came
alone, and claims more than the trial knows. An
interval that reaches zero does not show that the nurses added nothing. Our
simple comparison just cannot rule that out. The authors' own analysis, which
also allows for the centres, found a somewhat larger gap, with an interval below
zero.

So we redraw what chance drew, whole centres, villages or families if that is
what it chose.

{{% lectures/deeper %}}
Redraws with a model: from a formula, rows or residuals, and shuffles
<!--slot-->

**Parametric bootstrap.** Instead of redrawing our values, fit a distribution by
[likelihood](/lectures/statistics/likelihood/) and draw from that. For spending
we try a share of zeros and a log-normal for the rest, fitted to our 200.

For the average it gives 3,713 to 8,397, which includes the town's
7,780. The model supplies the long tail that our team did not see. That
is help only if the tail it supplies is the right one. Fitted to everybody, the
same model puts the average at 9,505, well above the truth.

**Regression** can be redrawn in two ways. Redraw **rows**, whole patients, and
nothing is assumed about the scatter around the line. Or keep the ages, and add
redrawn **residuals** (distances from the fitted line) to the fitted values.
That assumes that the line is right and that the scatter is the same everywhere.

The standard error of the slope, in beats a minute for each year of age, is
0.133 by the usual formula,
0.126 from rows and 0.135 from residuals. With scatter that grows along the line, rows are the safer
choice.

**A shuffle is not a redraw.** A **permutation test** shuffles the group labels,
without replacement, to show what differences turn up if the labels mean
nothing. It asks "could chance alone do this?". The bootstrap redraws with
replacement and asks "how far would the answer move?". In a cluster trial the
shuffle moves whole centres too. [Two Questions, One Trial](/lectures/statistics/design/)
builds tests from the lottery.

**Few centres.** With 16 per group the redrawn centres give ranges that are, if
anything, a little short. With only a handful of centres they can be far too
short.
[Seven Thousand Answers](/lectures/statistics/dependence/) takes up data that
come in bunches.

{{% lectures/code %}}

``` r
zero <- mean(x == 0)
logs <- log(x[x > 0])
made <- function() {
  ifelse(runif(200) < zero, 0,
         rlnorm(200, mean(logs), sd(logs)))
}
set.seed(6)
model <- replicate(5000, {
  y <- made()
  c(median = median(y), mean = mean(y))
})
par_ci <- apply(model, 1, quantile, c(0.025, 0.975))
round(par_ci)
```

          median mean
    2.5%    1120 3713
    97.5%   2029 8397

``` r
# the same kind of model fitted to the whole town, its average
all_logs <- log(spend[spend > 0])
implied <- mean(spend > 0) *
  exp(mean(all_logs) + var(all_logs) / 2)
implied
```

    [1] 9504.798

``` r
fit <- lm(thalach ~ age, data = heart)
slope <- function(i, y) lm.fit(cbind(1, heart$age[i]), y)$coef[2]
n <- nrow(heart)
set.seed(9)
rows <- replicate(5000, {
  i <- sample(n, replace = TRUE)
  slope(i, heart$thalach[i])
})
res <- replicate(5000, slope(1:n,
  fitted(fit) + sample(resid(fit), replace = TRUE)))
round(c(formula = summary(fit)$coef[2, 2],
        rows = sd(rows), residuals = sd(res)), 3)
```

      formula      rows residuals 
        0.133     0.126     0.135 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ghana <- read.csv("../../data/ghana.csv")
ghana$change <- ghana$sbp_12 - ghana$sbp_0
done <- ghana[!is.na(ghana$change), ]
c(enrolled = nrow(ghana), both_readings = nrow(done))
```

         enrolled both_readings 
              757           641 

{{% lectures/then %}}
How much more did pressure fall with nurses, and how sure is that?
{{% /lectures/then %}}

``` r
ways <- c("Patients redrawn", "Health centres redrawn")
ways <- factor(ways, levels = ways)
drawn <- data.frame(gap = c(by_patient, by_centre),
                    way = rep(ways, each = 10000))
ggplot(drawn, aes(gap)) +
  geom_histogram(binwidth = 0.3) +
  geom_vline(xintercept = gap, linewidth = 0.9) +
  geom_vline(xintercept = 0, linetype = "dashed",
             linewidth = 0.9) +
  facet_wrap(~way, ncol = 1) +
  labs(x = "Difference in change (mm Hg)", y = "Redraws")
```

{{% lectures/then %}}
Redraws with a model: from a formula, rows or residuals, and shuffles
{{% /lectures/then %}}
{{% /lectures/code %}}

## What no redraw can reach

The manager has one more question, "What is the largest bill we might see?" Our team's
largest is US\$ 48,525. The town's is US\$ 1,338,276.

In 63 redraws of 100, the largest value is our
US\$ 48,525 again, and it is never higher. The redraws say nothing about
what lies above. The same goes for anything that hangs on a few extreme values.
Very small samples fail too, because they have too few values to stand in for
anybody.

{{% lectures/deeper %}}
Why the largest value fails, and what we pretended away
<!--slot-->

A redraw misses our largest value with probability <span class="lc-nowrap">\((1 - 1/n)^n\),</span> so it
contains it with probability

$$1 - \left( 1 - \frac{1}{n} \right)^n \rightarrow 0.632$$

For \(n = 200\) that is 0.633. A large sample does not
help: the redrawn maximum keeps sitting on one point with a fixed, large
probability, while the real maximum of new samples almost never repeats. The
bootstrap is at its best for numbers that move a little when the data move a
little, such as averages, correlations and, in large samples, medians. Even for
those it can fall short, as the average of spending showed.

**The survey.** The file is not a simple random sample. Each person has a weight,
the number of people they stand for, and the survey chose households in clusters.
A figure for the United States must use both.

The weighted median is US\$ 1,361, against 1,679
without weights. A proper bootstrap for such a survey redraws the survey's
clusters within its strata and keeps the weights, and our file does not say who
belongs to which. [Paying for Bad Luck](/lectures/health-economics/insurance/) works with the
weights.

{{% lectures/code %}}

``` r
o <- order(meps$spending)
share <- cumsum(as.numeric(meps$weight[o]))
weighted <- meps$spending[o][share >= max(share) / 2][1]
c(unweighted = median(spend), weighted = weighted)
```

    unweighted   weighted 
          1679       1361 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(11)
tops <- replicate(10000, max(sample(x, replace = TRUE)))
c(same = mean(tops == max(x)), higher = mean(tops > max(x)))
```

      same higher 
    0.6402 0.0000 

{{% lectures/then %}}
Why the largest value fails, and what we pretended away
{{% /lectures/then %}}
{{% /lectures/code %}}

## What goes back upstairs

The page goes back upstairs. The 200 have stood in for
their town, so redrawing them shows roughly how far other samples would scatter,
though not where the truth lies.

{{% lectures/takeaway %}}

The median of our 200 is US\$ 1,536, and plausible values for the
town run from US\$ 1,046 to 2,371 (a 95% confidence
interval).

{{% /lectures/takeaway %}}

Next to it the doctor warns against leaning on such a range for the average,
which from 30 people caught the truth only 81 times
in 100.

[^1]: Medical Expenditure Panel Survey, 2022 full year file (HC-243), Agency
    for Healthcare Research and Quality, <https://meps.ahrq.gov>.

[^2]: Efron, B. (1979). Bootstrap methods: another look at the jackknife.
    *The Annals of Statistics*, 7(1), 1-26. The variance of a median is one of
    its examples. <https://doi.org/10.1214/aos/1176344552>

[^3]: DiCiccio, T. J., & Efron, B. (1996). Bootstrap confidence
    intervals. *Statistical Science*, 11(3), 189-228.
    <https://doi.org/10.1214/ss/1032280214>

[^4]: Hesterberg, T. C. (2015). What teachers should know about the
    bootstrap: resampling in the undergraduate statistics curriculum. *The
    American Statistician*, 69(4), 371-386.
    <https://doi.org/10.1080/00031305.2015.1089789>

[^5]: Ogedegbe, G., Plange-Rhule, J., Gyamfi, J., and others (2018). Health
    insurance coverage with or without a nurse-led task shifting strategy for
    hypertension control: a pragmatic cluster randomized trial in Ghana. *PLOS
    Medicine*, 15(5), e1002561. They report 3.6 mm Hg more (95% confidence
    interval 0.5 to 6.1). <https://doi.org/10.1371/journal.pmed.1002561>
