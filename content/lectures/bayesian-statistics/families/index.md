---
title: Curves That Stay in the Family
description: >-
  The doctor does not want to start again every month. For counts of dengue and
  for blood pressures, two additions update a belief, until the data stop
  behaving as the sums assume.
date: 2022-09-24T00:00:00.000Z
weight: 20
tags:
  - probability-theory
  - uncertainty
  - r
math: true
aliases:
  - /lectures/bayes/families/
  - /lectures/bayes/families/slide/
params:
  kind: lecture
---


The doctor has a new folder, and nobody in it is a patient of ours. It holds the
dengue cases reported by each province of Indonesia, month by month.[^1]

"Yes or no, I follow," says the doctor. "But a province reports four cases, or
four thousand, and next month there is another number. Do I have to start again
every month?"

In [One Patient at a Time](/lectures/bayesian-statistics/updating/) our **prior**, what we
believed before the data, was a pocket of cards. Each patient added one, and the
**posterior**, what we believed afterwards, was read off the pocket. Why did that
work, and what goes into the pocket for counts and measurements?

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
year_of <- function(place, year) {
  dengue$cases[dengue$province == place & dengue$year == year]
}
cases <- year_of("North Maluku", 2017) # January to December
cases
```

     [1] 2 2 6 4 1 5 4 3 3 0 2 5

{{% /lectures/code %}}

## Put cases and months in the pocket

We start with North Maluku, a province of about 1.2 million
people, in 2017. From January to December it reported
2, 2, 6, 4, 1, 5, 4, 3, 3, 0, 2 and 5 cases.

We are after the **rate**: the number of cases a month that the province
sends on average while conditions stay as they are. Nobody can see it.

The doctor offers a memory. "In a place like that I would have expected about six
cases a month. I would not stake more than one month of experience on it." We
invented this memory. In the pocket it is two
numbers: **6 cases, 1 month**.

January brings 2 cases. We add them to the cases and add 1 to the
months: 8 cases in 2 months, so our best
guess is 4.0 a month. February brings
2, which gives 10 in 3, or
3.3.

{{% lectures/walkthrough id="1" %}}
What do we believe about North Maluku after the year?
<!--slot-->

1.  The doctor's memory holds 6 cases in
    1 month.

2.  The reports hold 37 cases in 12
    months.

3.  Add cases to cases and months to months.

    6 + 37 = 43 cases

    1 + 12 = 13 months

4.  Divide.

    43 / 13 = 3.3

{{% lectures/result %}}

Our best guess is 3.3 cases a month.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{guess} = \frac{\text{cases}}{\text{months}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
memory <- c(cases = 6, months = 1)
year <- c(cases = sum(cases), months = length(cases))
after <- memory + year
after
```

     cases months 
        43     13 

``` r
after[["cases"]] / after[["months"]]
```

    [1] 3.307692

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So the answer to the doctor is no. Keep two numbers, and each new month is two
additions.

{{% lectures/code %}}

``` r
pocket_cases <- 6 + cumsum(cases) # the memory, then each month
pocket_months <- 1 + seq_along(cases)
data.frame(month = 1:12, reported = cases,
           pocket_cases, pocket_months,
           rate = round(pocket_cases / pocket_months, 1))
```

       month reported pocket_cases pocket_months rate
    1      1        2            8             2  4.0
    2      2        2           10             3  3.3
    3      3        6           16             4  4.0
    4      4        4           20             5  4.0
    5      5        1           21             6  3.5
    6      6        5           26             7  3.7
    7      7        4           30             8  3.8
    8      8        3           33             9  3.7
    9      9        3           36            10  3.6
    10    10        0           36            11  3.3
    11    11        2           38            12  3.2
    12    12        5           43            13  3.3

{{% lectures/then %}}
What do we believe about North Maluku after the year?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The curve keeps its shape

As with the share of ill patients, a belief is a curve: above every possible
rate, a height that says how believable it is. Ours comes from a family called
**gamma**. Think of a shape with two knobs. One knob
is the number of cases in the pocket, the other the number of months. Turn up the
cases and the hill moves to higher rates. Turn up both and it grows narrow.

<figure id="fig-rate">
<img src="figures/fig-rate-1.svg" alt="Three curves over the rate in cases a month, from 0 to 14. The dashed curve is low and wide with its top near 5. The dotted curve after January is higher, with its top near 3.5. The solid curve after the year is a tall narrow hill with its top near 3." loading="lazy">
<figcaption>Figure 1: The rate in North Maluku: memory (dashed), after January (dotted), after the year (solid).</figcaption>
</figure>

Cut off 2.5% of the area at each end of the solid curve in <a href="#fig-rate" class="quarto-xref">Figure 1</a>, and we have
a **95% credible interval**. Given the memory and our assumptions, the rate lies
between 2.4 and 4.4 cases a month with a
probability of 95%.

Why does a month of data leave a curve of the same family? To update, we
multiply the curve by the **likelihood**: how often each rate would produce the
count we saw. For events that arrive one at a time,
independently and at a steady rate, the likelihood is the
[Poisson distribution](/lectures/biostatistics/data/). It is built from the same
pieces as a gamma curve. Multiply the two, and all that happens is that the knobs
move: up by the cases, up by one month.

A prior that keeps its family like this is called **conjugate** to the data. The
cards were a case of it. Their curve was the **beta**, and each patient turned
one of its two knobs. [What We Believed Before](/lectures/statistics/bayes/) does
that sum by hand.

So the data have to hand over only the total number of cases and
the number of months. Which month had 6 cases does not matter. These
two numbers are a **sufficient summary**, everything in the data that the curve
listens to. Even a year with all 37 cases in January and none
afterwards would leave exactly the same curve. Remember that. It comes back.

{{% lectures/deeper %}}
Counts: the sums, the forecast, and two checks
<!--slot-->

Call the rate \(\lambda\) and the counts of \(n\) months <span class="lc-nowrap">\(y_1, \dots, y_n\),</span>
with total <span class="lc-nowrap">\(S\).</span> A gamma prior with numbers \(a\) (cases) and \(b\) (months)
has a height proportional to

$$\lambda^{a-1} e^{-b\lambda}$$

and Poisson counts have a likelihood proportional to

$$\lambda^{S} e^{-n\lambda}$$

Multiplying adds the powers, which is the gamma curve again, with \(a+S\) and
<span class="lc-nowrap">\(b+n\).</span> Its mean is a weighted average of the prior mean \(a/b\) and the mean
count <span class="lc-nowrap">\(\bar{y} = S/n\):</span>

$$\frac{a+S}{b+n} = w\,\frac{a}{b} + (1-w)\,\bar{y}$$

where <span class="lc-nowrap">\(w = b/(b+n)\).</span> The variance of the curve is <span class="lc-nowrap">\((a+S)/(b+n)^2\).</span>
Writing \(a'\) and \(b'\) for any pocket, the chance of \(y\) cases in one further month, averaged over the curve, is the
**negative binomial**, with

$$\text{mean} = \frac{a'}{b'}$$

$$\text{variance} = \frac{a'}{b'}\left(1 + \frac{1}{b'}\right)$$

A Poisson has a variance equal to its mean, so the factor \(1 + 1/b'\) is the
price of not knowing the rate. In R it is `dnbinom(y, size = a, mu = a / b)`.

**A grid must agree.** Multiply the prior by twelve Poisson likelihoods, point by
point on a fine grid, and compare with the formula. Both the curve and the
forecast for one more month agree to many decimal places.

**A known truth.** All counts here are **simulated**. We draw 100,000 rates from
the prior, and twelve months for each rate. The 95% interval should hold the true
rate in 95 cases of 100. Then we keep the rates and make the months more spread
than a Poisson allows.

The interval holds the truth in 95 of 100 cases when the
model is right, and in only 70 when the months are
bursty.

**Provinces of different size.** For rates per person, give each month an
exposure <span class="lc-nowrap">\(e_i\),</span> such as the population in units of 100,000, and let the count
have mean <span class="lc-nowrap">\(\lambda e_i\).</span> The pocket then adds \(S\) to the cases and
\(\sum e_i\) to the exposure.

**For a report.** "With a gamma prior worth 6 cases in one month, the posterior
mean rate of reported dengue was 3.3
cases a month (95% credible interval 2.4 to
4.4), from 37 cases in 12 months, assuming
independent Poisson counts."

{{% lectures/code %}}

``` r
grid <- seq(0.001, 30, 0.001)
h <- dgamma(grid, 6, 1)
for (y in cases) h <- h * dpois(y, grid)
h <- h / sum(h * 0.001) # area 1 again
max(abs(h - dgamma(grid, after[["cases"]], after[["months"]])))
```

    [1] 4.32987e-15

``` r
# and the forecast for one more month
forecast_grid <- sapply(0:15, function(y) {
  sum(h * dpois(y, grid)) * 0.001
})
max(abs(forecast_grid - dnbinom(0:15, size = after[["cases"]],
        mu = after[["cases"]] / after[["months"]])))
```

    [1] 1.387779e-16

``` r
set.seed(1)
rates <- rgamma(1e5, 6, 1)
holds <- function(total) { # does the interval hold the rate?
  mean(qgamma(0.025, 6 + total, 13) < rates &
         rates < qgamma(0.975, 6 + total, 13))
}
steady <- rowSums(matrix(rpois(12e5, rates), ncol = 12))
bursty <- rowSums(matrix(rnbinom(12e5, mu = rates, size = 2),
                         ncol = 12))
covered <- c(steady = holds(steady), bursty = holds(bursty))
round(100 * covered, 1)
```

    steady bursty 
      95.1   69.8 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

How much of that answer is still the old memory?

{{% lectures/code %}}

``` r
library(ggplot2)
x <- seq(0, 14, 0.05)
kinds <- c("Memory", "After January", "After the year")
shape <- c(memory[["cases"]], pocket_cases[1], after[["cases"]])
months <- c(memory[["months"]], pocket_months[1],
            after[["months"]])
curves <- do.call(rbind, lapply(1:3, function(i) {
  data.frame(rate = x, height = dgamma(x, shape[i], months[i]),
             when = factor(kinds[i], levels = kinds))
}))
ggplot(curves, aes(rate, height, colour = when,
                   linetype = when)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values =
    c("#8a4b00", "#161c26", "#0f7981")) +
  scale_linetype_manual(values =
    c("dashed", "dotted", "solid")) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Rate, cases a month", y = "Belief",
       colour = NULL, linetype = NULL)
```

``` r
rate_ci <- qgamma(c(0.025, 0.975),
                  after[["cases"]], after[["months"]])
round(rate_ci, 1)
```

    [1] 2.4 4.4

{{% lectures/then %}}
Counts: the sums, the forecast, and two checks
{{% /lectures/then %}}
{{% /lectures/code %}}

## Between memory and reports

The reports alone average 3.1 cases a month, the memory said
6, and our answer lies between them. Of the
13 months in the pocket, the memory owns
1.

So the posterior average is 6 × 1/13 +
3.1 × 12/13. Had the doctor
claimed a whole year of experience, the two sides would weigh the same, and the
answer would be 4.5. How many months a memory
deserves is a question for the next chapter.

{{% lectures/takeaway %}}

The best guess is a weighted average of memory and data, and each weighs as much
as it has seen.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
w <- memory[["months"]] / after[["months"]]
c(weight_memory = w, weight_reports = 1 - w)
```

     weight_memory weight_reports 
        0.07692308     0.92307692 

``` r
w * 6 + (1 - w) * mean(cases)
```

    [1] 3.307692

``` r
# if the memory were worth a whole year
(12 * 6 + sum(cases)) / (12 + 12)
```

    [1] 4.541667

{{% /lectures/code %}}

## Next month is less certain than the rate

"So next month, 3.3 cases?" Even with
the rate known exactly, months would scatter around it by luck. And we do not
know it exactly. A forecast that includes both is a **predictive
distribution**: the Poisson forecast of every possible rate, mixed in proportion
to how much we believe that rate.

The same can be done before any month has arrived. This **prior predictive** says
what the doctor's memory expects a month to look like.[^2] <a href="#fig-next" class="quarto-xref">Figure 2</a> shows
both forecasts.

<figure id="fig-next">
<img src="figures/fig-next-1.svg" alt="Two bar charts of the number of cases in a month, from 0 to 15. Above, before any month, the bars are low and spread wide, while the rings form a taller, narrower hill around 6. Below, after the year, the bars form a hill around 3 and the rings sit almost on top of them." loading="lazy">
<figcaption>Figure 2: Cases in a month. Bars include our doubt about the rate, rings leave it out.</figcaption>
</figure>

Before any month the bars are much wider than the rings: their variance, the
measure of scatter from [Meet the Patients](/lectures/biostatistics/intro/), is
twice as large. January brought 2 cases. A rate of exactly 6 would give 2 or fewer
only 6 times in 100. The doctor's doubtful 6 does so
14 times in 100, so January was no great shock.
After the year little doubt remains, and what is left is mostly luck.

{{% lectures/keynumber %}}
0 to 7
<!--slot-->

cases is what we expect next month in North Maluku, with a probability of
98 in 100, if the province carries on as in 2017.

{{% /lectures/keynumber %}}

Next come numbers that nobody can count.

{{% lectures/code %}}

``` r
stages <- c("Before any month", "After the year")
forecast <- do.call(rbind, lapply(1:2, function(i) {
  p <- list(memory, after)[[i]]
  guess <- p[["cases"]] / p[["months"]]
  data.frame(
    y = 0:15,
    bar = 100 * dnbinom(0:15, size = p[["cases"]], mu = guess),
    ring = 100 * dpois(0:15, guess),
    stage = factor(stages[i], levels = stages))
}))
ggplot(forecast, aes(y)) +
  geom_col(aes(y = bar), fill = "#0f7981", width = 0.7) +
  geom_point(aes(y = ring), shape = 21, size = 2.6,
             colour = "#161c26", fill = "white") +
  facet_wrap(~stage, ncol = 1) +
  scale_x_continuous(breaks = seq(0, 15, 3)) +
  labs(x = "Cases in the month", y = "Chance, in 100")
```

``` r
# chance of 2 cases or fewer, before any month
quiet <- c(with_doubt = pnbinom(2, size = 6, mu = 6),
           rate_known = ppois(2, 6))
round(100 * quiet, 1)
```

    with_doubt rate_known 
          14.5        6.2 

``` r
rate <- after[["cases"]] / after[["months"]]
next_range <- qnbinom(c(0.025, 0.975),
                      size = after[["cases"]], mu = rate)
next_in <- diff(pnbinom(next_range - c(1, 0),
                        size = after[["cases"]], mu = rate))
next_range
```

    [1] 0 7

``` r
round(100 * next_in, 1)
```

    [1] 97.5

{{% /lectures/code %}}

## A memory measured in people

The second folder holds blood pressures of adults in the United States,
examined in a health survey in 2017 and 2018.[^3] The doctor asks for the
average **systolic** pressure, the upper number, of women in their forties.

Again there is a memory, again invented. "Around 130 mm Hg," says the doctor,
"give or take 5." Read "give or take" as a standard deviation: the doctor thinks
it about two chances in three that the average is within 5 of 130.

We also need to know how much one woman differs from another, and we take it as
known: a standard deviation of 20 mm Hg, about what all adults in the survey
show. So each woman is one rough look at the average, off by about 20. An average
of 4 women is off by about 10, and of 16 by about 5.

{{% lectures/keynumber %}}
16
<!--slot-->

women is what the doctor's memory is worth, because an average of 16 women is as
uncertain as "give or take 5".

{{% /lectures/keynumber %}}

So we can put it in the pocket as 16 imagined women who averaged 130. Real women
join them one by one.

{{% lectures/walkthrough id="2" %}}
What do nine women do to the doctor's 130?
<!--slot-->

1.  The first nine women of that age in the file average
    117.7 mm Hg.

2.  Weigh the two averages by the women behind them.

    16 × 130 = 2,080

    9 × 117.7 = 1,059.3

3.  Share the sum among all 25 women.

    (2,080 + 1,059.3) / 25 = 125.6

4.  The new "give or take" is that of an average of 25 women.

    20 / √25 = 4.0

{{% lectures/result %}}

The average is about 125.6 mm Hg, with a 95% credible interval from
117.7 to 133.4.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{new guess} = \frac{16 \times 130 + n \times \bar{y}}{16 + n}$$

\(n\) is the number of women measured and \(\bar{y}\) their average.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
worth <- (20 / 5)^2 # the memory, counted in women
n <- length(nine)
guess <- (worth * 130 + n * mean(nine)) / (worth + n)
give <- 20 / sqrt(worth + n)
mm_ci <- guess + c(-1.96, 1.96) * give
c(women = worth + n, guess = guess, give_or_take = give)
```

           women        guess give_or_take 
          25.000      125.572        4.000 

``` r
round(mm_ci, 1)
```

    [1] 117.7 133.4

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

It is the same weighted average. Nine real women count for less than 16
imagined ones, so the answer stays nearer to 130.

The curves here come from the **normal**, or bell, family. A bell for the belief
and a bell-shaped scatter of measurements give a bell again (<a href="#fig-pressure" class="quarto-xref">Figure 3</a>). The
data hand over only how many women there were and their average.

<figure id="fig-pressure">
<img src="figures/fig-pressure-1.svg" alt="Three bell curves over the average systolic pressure from 100 to 145 mm Hg. The dashed curve is centred at 130, the dotted one, lower and wider, near 118, and the solid one, the tallest and narrowest, near 126. An upright line stands near 121." loading="lazy">
<figcaption>Figure 3: Memory (dashed), nine women alone (dotted), both together (solid). The upright line averages all women in their forties.</figcaption>
</figure>

All 388 women of that age in the survey average
120.8 mm Hg, inside our interval from nine. Put them all in the pocket and the memory hardly
counts: the guess is 121.2, from 119.2 to
123.1.

Do not confuse the average with a woman. After nine women, the next single woman
has a 95% chance of lying between about 86 and
166 mm Hg, because women differ far more than we doubt their average. That range says
nothing about what pressure is healthy. And the survey picked some kinds of
people more often than others, which we have not corrected, so our figures speak
of those examined and not of all US women.

{{% lectures/deeper %}}
Pressures: the sums with a known spread, and checks
<!--slot-->

One over a variance is called a **precision**, and precisions add.
Call the average <span class="lc-nowrap">\(\mu\),</span> the known standard deviation between people
<span class="lc-nowrap">\(\sigma\),</span> and the prior a normal curve with mean \(m_0\) and standard deviation
<span class="lc-nowrap">\(s_0\).</span> With \(n\) measurements of mean <span class="lc-nowrap">\(\bar{y}\),</span> the posterior is normal
with

$$\frac{1}{s_n^2} = \frac{1}{s_0^2} + \frac{n}{\sigma^2}$$

$$m_n = s_n^2 \left(\frac{m_0}{s_0^2} + \frac{n\bar{y}}{\sigma^2}\right)$$

Put <span class="lc-nowrap">\(k_0 = \sigma^2 / s_0^2\),</span> the worth of the prior in people, and it becomes

$$m_n = \frac{k_0 m_0 + n\bar{y}}{k_0 + n}$$

$$s_n = \frac{\sigma}{\sqrt{k_0 + n}}$$

One new person is normal around \(m_n\) with variance <span class="lc-nowrap">\(\sigma^2 + s_n^2\).</span>

**A grid must agree.** Built point by point, the posterior has the same mean and
standard deviation as the formula gives.

**The borrowed spread.** The women in their forties turn out to have a standard
deviation of 17.1 mm Hg, not 20. With that figure the memory is
worth fewer people and the nine women move it further.

**The assumption of a bell.** Pressures lean to the right.

A bell with these women's own mean and standard deviation would leave about
10 of the 388 beyond each end of its 95% range. In fact
2 lie below and 17 above. For an average over
many people this matters little. For a forecast about one
person it matters more. The sums also take the women to be independent of one
another, which a survey that samples in several stages does not quite give.

**For a report.** "Taking the standard deviation between women as 20 mm Hg and a
normal prior with mean 130 and standard deviation 5, the posterior mean systolic
pressure after 9 women was 125.6 mm Hg (95% credible interval
117.7 to 133.4)."

{{% lectures/code %}}

``` r
mu <- seq(80, 180, 0.01)
logh <- dnorm(mu, 130, 5, log = TRUE)
for (y in nine) logh <- logh + dnorm(y, mu, 20, log = TRUE)
p <- exp(logh - max(logh))
p <- p / sum(p)
grid_answer <- c(mean = sum(p * mu),
                 sd = sqrt(sum(p * (mu - sum(p * mu))^2)))
rbind(grid = grid_answer, formula = c(guess, give))
```

               mean sd
    grid    125.572  4
    formula 125.572  4

``` r
s <- sd(forties)
k0 <- (s / 5)^2
c(worth = k0, guess = (k0 * 130 + sum(nine)) / (k0 + 9))
```

        worth     guess 
     11.63977 124.63657 

``` r
ends <- mean(forties) + c(-1.96, 1.96) * sd(forties)
tails <- c(below = sum(forties < ends[1]),
           above = sum(forties > ends[2]))
tails
```

    below above 
        2    17 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

A real study would often have to learn the spread too. Then the data must also
hand over how far the women lie from their own average, and the doubt grows a
little.

{{% lectures/deeper %}}
When the spread is unknown too
<!--slot-->

Now \(\sigma\) is unknown as well, so the prior covers both. A conjugate choice
says: given <span class="lc-nowrap">\(\sigma\),</span> the average \(\mu\) is normal around \(m_0\) with
standard deviation <span class="lc-nowrap">\(\sigma/\sqrt{k_0}\);</span> and \(\sigma^2\) is worth \(\nu_0\)
earlier observations with variance \(s_0^2\) (a scaled inverse chi-square). The
data hand over <span class="lc-nowrap">\(n\),</span> \(\bar{y}\) and their variance <span class="lc-nowrap">\(s^2\).</span> Then
<span class="lc-nowrap">\(k_n = k_0 + n\),</span> <span class="lc-nowrap">\(\nu_n = \nu_0 + n\),</span> \(m_n\) is as before, and

$$\nu_n s_n^2 = \nu_0 s_0^2 + (n-1) s^2 + D$$

$$D = \frac{k_0 n}{k_n} (\bar{y} - m_0)^2$$

The average, with \(\sigma\) averaged out, follows a **t distribution** with
\(\nu_n\) degrees of freedom, centre \(m_n\) and scale <span class="lc-nowrap">\(s_n/\sqrt{k_n}\).</span> The
term \(D\) says that a memory far from the data is a sign of a wide spread.

We keep <span class="lc-nowrap">\(m_0 = 130\),</span> \(k_0 = 16\) and <span class="lc-nowrap">\(s_0 = 20\),</span> and say (again invented)
that the 20 is worth \(\nu_0 = 8\) women.

The interval runs from 117.5 to 133.6 mm Hg, a little wider
than with the spread known. A grid over both unknowns gives the same.

With no prior information at all (flat on \(\mu\) and on <span class="lc-nowrap">\(\log\sigma\))</span> the t
distribution has \(n-1\) degrees of freedom, and the interval is the classical
one for a mean, here 105.3 to
130.1. The numbers match the confidence interval,
and the meaning does not.

{{% lectures/code %}}

``` r
k0 <- 16; nu0 <- 8; s0 <- 20
kn <- k0 + n
nun <- nu0 + n
s2n <- (nu0 * s0^2 + (n - 1) * var(nine) +
          k0 * n / kn * (mean(nine) - 130)^2) / nun
t_ci <- guess + qt(c(0.025, 0.975), nun) * sqrt(s2n / kn)
round(c(sd_data = sd(nine), sd_after = sqrt(s2n)), 1)
```

     sd_data sd_after 
        16.2     19.0 

``` r
round(t_ci, 1)
```

    [1] 117.5 133.6

``` r
g <- expand.grid(mu = seq(95, 155, 0.1), sigma = seq(8, 60, 0.1))
v <- g$sigma^2
logh <- dnorm(g$mu, 130, g$sigma / sqrt(k0), log = TRUE) -
  (nu0 / 2 + 1) * log(v) - nu0 * s0^2 / (2 * v) + log(g$sigma)
logh <- logh - n * log(g$sigma) -
  ((n - 1) * var(nine) + n * (mean(nine) - g$mu)^2) / (2 * v)
p <- exp(logh - max(logh))
p <- p / sum(p)
cdf <- cumsum(tapply(p, g$mu, sum))
at <- sort(unique(g$mu))
round(approx(cdf, at + 0.05, c(0.025, 0.975))$y, 1)
```

    [1] 117.5 133.6

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Other kinds of data have families too.

{{% lectures/deeper %}}
A table of families, and what each needs from the data
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Data, unknown         | Curve                      | Hand over              |
|:-----------------------|:-----------------------|:-----------------------|
| Yes or no, a share    | Beta                       | Yes, total             |
| Counts, a rate        | Gamma                      | Sum, periods           |
| Waiting times, a rate | Gamma                      | Events, time           |
| Kinds, their shares   | Dirichlet                  | Each count             |
| Bell, the mean        | Normal                     | Number, mean           |
| Bell, mean and spread | Normal, inverse chi-square | Number, mean, variance |

</div>
<!--slot-->
Common conjugate pairs.
{{% /lectures/table %}}

A **sufficient** summary loses nothing about the unknowns, as long as the model
is right. To question the model we must go back to what the summary threw away.

The weighted average is no coincidence. For the large class of models called
exponential families, which holds every row of the table, Diaconis and Ylvisaker
showed that conjugate priors are tied to exactly this: the posterior mean of the
expected data is a straight-line function of the data.[^4] Worked examples
of the gamma and normal pairs, with exercises, are in *Bayes Rules!*[^5]

A conjugate prior also has limits. It can only take the shapes of its family: a
single gamma or normal curve cannot have two humps. And most models, the
[logistic regression](/lectures/biostatistics/glm/) for one, have no handy family
of this kind.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
bp <- read.csv("../../data/bp.csv")
forties <- bp$sbp[bp$sex == "female" & bp$age %in% 40:49 &
                    !is.na(bp$sbp)]
nine <- head(forties, 9) # the first nine in the file
nine
```

    [1] 118.0 111.3 130.7 137.3 104.0 142.0 112.0  92.0 112.0

{{% lectures/then %}}
What do nine women do to the doctor's 130?
{{% /lectures/then %}}

``` r
x <- seq(98, 148, 0.1)
kinds <- c("Memory", "Nine women", "Together")
centre <- c(130, mean(nine), guess)
wide <- c(5, 20 / sqrt(n), give)
bells <- do.call(rbind, lapply(1:3, function(i) {
  data.frame(mm = x, height = dnorm(x, centre[i], wide[i]),
             what = factor(kinds[i], levels = kinds))
}))
ggplot(bells, aes(mm, height, colour = what, linetype = what)) +
  geom_vline(xintercept = mean(forties), linewidth = 0.5) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values =
    c("#8a4b00", "#161c26", "#0f7981")) +
  scale_linetype_manual(values =
    c("dashed", "dotted", "solid")) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Average systolic pressure (mm Hg)", y = "Belief",
       colour = NULL, linetype = NULL)
```

``` r
all_n <- length(forties)
all_guess <- (16 * 130 + sum(forties)) / (16 + all_n)
all_ci <- all_guess + c(-1.96, 1.96) * 20 / sqrt(16 + all_n)
c(women = all_n, average = mean(forties), sd = sd(forties))
```

        women   average        sd 
    388.00000 120.79768  17.05855 

``` r
round(c(guess = all_guess, all_ci), 1)
```

    guess             
    121.2 119.2 123.1 

``` r
one_more <- guess + c(-1.96, 1.96) * sqrt(20^2 + give^2)
round(one_more)
```

    [1]  86 166

{{% lectures/then %}}
Pressures: the sums with a known spread, and checks
{{% /lectures/then %}}
{{% lectures/then %}}
When the spread is unknown too
{{% /lectures/then %}}
{{% /lectures/code %}}

## When the easy family does not fit

West Java is the largest province in the folder. In 2021 it reported
23,959 cases. Take a memory of a thousand a
month, again worth one month and again invented. The same additions give
1,920 cases a month.

The interval is narrow, 1,896 to 1,944, and the model
expects a month to bring 1,831 to 2,010 cases.
The months of that very year ran from 902 to 4,568.

<figure id="fig-months">
<img src="figures/fig-months-1.svg" alt="Two panels over the twelve months. Above, North Maluku in 2017: all twelve dots, between 0 and 6, lie inside a band from 0 to 7. Below, West Java in 2021: a thin band near 1,900, with the dots starting near 900, crossing the band once and climbing to about 4,600." loading="lazy">
<figcaption>Figure 4: Reported cases (dots) and where the model expects 95 months in 100 (band). The scales differ.</figcaption>
</figure>

In <a href="#fig-months" class="quarto-xref">Figure 4</a> only 1 of West Java's twelve months falls inside the
band. The sums ran without complaint and the answer is wrong. A Poisson count has
a variance equal to its average. West Java's months have a variance
547 times their average, North Maluku's 1.03
times. Counts more spread than the Poisson allows are **overdispersed**.

We picked North Maluku in 2017 on purpose: it is the calmest of all the
province-years in the folder. Even there the calm did not last. In 2018 the
province reported up to 31 cases in a month,
far outside our forecast.

{{% lectures/keynumber %}}
324 of 330
<!--slot-->

province-years have months with a variance more than twice their average. Twelve
Poisson counts with one steady rate do that about 2 times in 100.

{{% /lectures/keynumber %}}

Here the sufficient summary turns against us. A total and a number of months
throw away the climb through the year, the very thing that shows the model is
wrong. More data would only narrow the interval around a rate that describes few
months. Look at the months themselves and ask whether the model could have
produced them.

The remedies cost something. A family of counts can have a second knob for the
scatter, as in [Yes, No, How Many](/lectures/bayesian-statistics/outcomes/), or the rate can be
allowed to move. Either way the simple pocket is gone.
[From a Grid to a Skateboard](/lectures/bayesian-statistics/computation/) shows what to do
when no family fits.

{{% lectures/takeaway %}}

A family makes the sums easy. It does not make the model right.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
big <- year_of("West Java", 2021)
a <- 1000 + sum(big)
b <- 1 + length(big)
big_ci <- qgamma(c(0.025, 0.975), a, b)
big_range <- qnbinom(c(0.025, 0.975), size = a, mu = a / b)
inside <- sum(big >= big_range[1] & big <= big_range[2])
round(c(rate = a / b, low = big_ci[1], high = big_ci[2]))
```

    rate  low high 
    1920 1896 1944 

``` r
big_range
```

    [1] 1831 2010

``` r
c(months_inside = inside, lowest = min(big), highest = max(big))
```

    months_inside        lowest       highest 
                1           902          4568 

``` r
places <- c("North Maluku, 2017", "West Java, 2021")
monthly <- data.frame(
  month = rep(1:12, 2), y = c(cases, big),
  low = rep(c(next_range[1], big_range[1]), each = 12),
  high = rep(c(next_range[2], big_range[2]), each = 12),
  place = factor(rep(places, each = 12), levels = places))
ggplot(monthly, aes(month, y)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.3) +
  geom_line(colour = "#161c26", linewidth = 0.4) +
  geom_point(size = 2.4) +
  facet_wrap(~place, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = c(1, 4, 7, 10),
                     labels = c("Jan", "Apr", "Jul", "Oct")) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL, y = "Reported cases")
```

``` r
ratio <- function(x) var(x, na.rm = TRUE) / mean(x, na.rm = TRUE)
c(maluku = ratio(cases), west_java = ratio(big))
```

        maluku  west_java 
      1.029484 547.040751 

``` r
# how often a true Poisson year would exceed twice (12 months)
chance_twice <- pchisq(2 * 11, df = 11, lower.tail = FALSE)
chance_twice
```

    [1] 0.02437324

``` r
# every province in every year
all_ratios <- aggregate(cases ~ province + year, dengue, ratio)
c(province_years = nrow(all_ratios),
  over_twice = sum(all_ratios$cases > 2),
  median = median(all_ratios$cases),
  smallest = min(all_ratios$cases))
```

    province_years     over_twice         median       smallest 
        330.000000     324.000000      49.399534       1.029484 

{{% /lectures/code %}}

## What we tell the doctor

No, you do not start again every month. For a count, keep cases and months. For a
measurement with a known spread, keep the number of people and their average.
That gives North Maluku
3.3 reported cases a month
(2.4 to 4.4), and the average pressure of
women in their forties, after nine of them, 125.6 mm Hg
(117.7 to 133.4). For West Java the same recipe gives a
precise answer that we would not use.

Reported cases are not all cases, and some zeros in the source may be reports
that were never sent. Nothing here says why dengue rises
or what anybody should do about a pressure.

"The sums are easy," says the doctor. "But six cases a month, and 130 give or
take 5: I made those up while you waited. Where is the first curve supposed to
come from?"

Next: [Where Beliefs Come From](/lectures/bayesian-statistics/priors/).

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0). Population of
    2016 from the World Bank (CC BY 4.0).

[^2]: van de Schoot, R., et al. (2021). Bayesian statistics and modelling.
    *Nature Reviews Methods Primers*, 1(1).
    <https://doi.org/10.1038/s43586-020-00001-2>. It describes checking a prior
    by looking at the data that it predicts.

[^3]: National Center for Health Statistics, Centers for Disease Control and
    Prevention. National Health and Nutrition Examination Survey (NHANES),
    2017 to 2018. US government data. Each pressure is a mean of up to four
    readings. On the sampling, which runs in several stages and takes more of
    some groups:
    <https://wwwn.cdc.gov/nchs/nhanes/analyticguidelines.aspx>.

[^4]: Diaconis, P., & Ylvisaker, D. (1979). Conjugate priors for
    exponential families. *The Annals of Statistics*, 7(2), 269-281.
    <https://doi.org/10.1214/aos/1176344611>

[^5]: Johnson, A. A., Ott, M. Q., & Dogucu, M. *Bayes Rules!*, chapter 5.
    <https://www.bayesrulesbook.com/chapter-5>
