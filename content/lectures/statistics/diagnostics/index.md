---
title: The Country That Bends the Line
description: >-
  Rich countries that spend more on health tend to have longer lives, and one
  country drags the line through them down. How to check what a line promised,
  find the points that bend it, and report them without sweeping anything away.
date: 2021-01-09T00:00:00.000Z
weight: 110
tags:
  - regression
  - uncertainty
  - health-economics
  - r
math: true
params:
  kind: lecture
---


The statistician has pinned a new plot to the wall. Each dot is a country that
the World Bank counts as high income today.[^1] Across is what it spent on
health for each person in 2019, in international dollars (Int\$), which buy about
the same everywhere. Up is its life expectancy at birth: the years a newborn
would live if the death rates of that year stayed as they were.

<figure id="fig-rich">
<img src="figures/fig-rich-1.svg" alt="Scatter plot of life expectancy against health spending per person. A straight line rises from about 75 years at the left to about 88 at the right. Most dots cluster near it between 1,000 and 8,500 international dollars. The United States stands alone at the far right, near 79 years, well below the line. Naoero is far below the line at the left." loading="lazy">
<figcaption>Figure 1: The 64 high-income countries in 2019, one dot each, with the straight line that fits them best.</figcaption>
</figure>

The line in <a href="#fig-rich" class="quarto-xref">Figure 1</a> climbs by 1.33 years for each extra 1,000 Int\$.
One dot sits far to the right of the others, well below the line: the United
States. The line describes how countries differ. It says nothing about any one
person, or about what spending more would do.

"My trouble is that dot," says the doctor. "Can one country spoil the line for
all the others?"

{{% lectures/code %}}

``` r
spending <- read.csv("../../data/spending.csv")
y2019 <- subset(spending, year == 2019 & !is.na(life) &
                  !is.na(health_ppp))
y2019$k <- y2019$health_ppp / 1000 # spending in 1,000 Int$
rich <- subset(y2019, income == "High income")
c(all = nrow(y2019), rich = nrow(rich))
```

     all rich 
     193   64 

``` r
us <- rich$code == "USA"
fit <- lm(life ~ k, data = rich)
coef(fit)
```

    (Intercept)           k 
      74.487301    1.328093 

``` r
usa <- rich[us, ]
nauru <- rich[rich$code == "NRU", ]
b0 <- coef(fit)[[1]] # intercept and slope with all rich countries
b1 <- coef(fit)[[2]]
without <- lm(life ~ k, data = rich[!us, ])
a0 <- coef(without)[[1]] # the same without the United States
a1 <- coef(without)[[2]]
c(a0, a1)
```

    [1] 73.663080  1.590155

``` r
library(ggplot2)
marked <- rich[rich$code %in% c("USA", "NRU"), ]
ggplot(rich, aes(k, life)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#161c26", linewidth = 0.8) +
  geom_point(alpha = 0.7, size = 2) +
  geom_point(data = marked, colour = "#8a4b00", shape = 18,
             size = 5) +
  annotate("text", x = usa$k, y = usa$life - 2.2, hjust = 0.9,
           label = "United States") +
  annotate("text", x = nauru$k + 0.35, y = nauru$life, hjust = 0,
           label = "Naoero (Nauru)") +
  scale_x_continuous(limits = c(0, 11), breaks = seq(0, 10, 2)) +
  labs(x = "Health spending a person (1,000 Int$)",
       y = "Life expectancy (years)")
```

{{% /lectures/code %}}

## Two quick answers, both poor

The doctor's first answer is to take the dot out. Without the United States the
line is steeper, 1.59 years, and the doctor likes it much better.

"By what rule did it leave?" asks the statistician.

"It did not fit."

By that rule you can remove dot after dot until what is left agrees with you.

The second answer, keeping the dot and saying nothing, is no better. A reader
would not know that one country in 64 has a large say in
1.33. So before we judge the dot, we judge the line.

## The line made four promises

A dot's **residual** is its height above or below the line: observed minus what
the line says. A straight line, as in
[One Model Underneath](/lectures/statistics/linear-model/), with its usual
margin of error, promises four things about them.

1.  **Straight.** The middle of the dots follows the line all the way.
2.  **Equal scatter.** Dots stray about as far at one end as at the other.
3.  **No strings.** One country's miss tells nothing about another's.
4.  **Roughly a bell.** Small misses are common, large ones rare, up as down.

The fourth matters least when there are many points and none dominates. To
test the promises, lay the line flat and plot the residuals. <a href="#fig-broken" class="quarto-xref">Figure 2</a> shows
each promise broken, in simulated data.

<figure id="fig-broken">
<img src="figures/fig-broken-1.svg" alt="Four small residual plots of simulated data. First, a bend: points below the line at both ends and above it in the middle. Second, a funnel: the scatter grows from left to right. Third, neighbours alike: small columns of points, each column sitting high or low together. Fourth, lopsided: many points a little above the line and a few far below." loading="lazy">
<figcaption>Figure 2: Simulated residuals, each breaking one promise. The horizontal line is the fitted line, laid flat.</figcaption>
</figure>

Eyes find patterns even in pure noise, so here is a fair test of the line
through all 193 countries, rich and poor. In <a href="#fig-lineup" class="quarto-xref">Figure 3</a>, eight panels are
simulated to keep every promise: that line plus random, bell-shaped misses. One
panel is real. Find it.

<figure id="fig-lineup">
<img src="figures/fig-lineup-1.svg" alt="Nine small residual plots, numbered. In eight of them the points form an even cloud around zero and the curve through them is nearly flat. In one the curve bends like an arch, and a few points hang far below all the others." loading="lazy">
<figcaption>Figure 3: Residuals of a straight line for 193 countries, spending across on a stretched scale, with a smooth curve through each panel. Eight panels are simulated, one is real.</figcaption>
</figure>

Ours is panel 4. Its curve arches: countries lie low where spending is
smallest, high further along, and low again at the far end. The line in dollars
has the wrong shape. This test is called a **line-up**, after the one at a
police station.[^2] Had you failed to pick out the real panel, the plot would
have given you little reason to doubt the line, which is not proof that the line
is right. The third promise is doubtful from the start, since neighbouring
countries share history and trade.

{{% lectures/deeper %}}
Checking the four promises more sharply
<!--slot-->

**Bell-shaped misses.** A **quantile plot** sets the residuals, smallest to
largest, against where a bell curve would put them. To see how far from the
diagonal they may wander by luck, simulate again: 2,000 sets of countries that
keep every promise, each refitted. The band holds the middle 95% at each place.
The residuals are **studentised**, scaled as in the next box.

<figure id="fig-qq">
<img src="figures/fig-qq-1.svg" alt="Quantile plot. Most points run along the diagonal inside a shaded band. The lowest points fall well below the band." loading="lazy">
<figcaption>Figure 4: Studentised residuals of the rich-country line against a bell curve, with a simulated band.</figcaption>
</figure>

The band is for one place at a time, so some strays are no surprise: 95 in 100
of the simulated sets have at most 12 points outside. We
have 26 of 64. The misses are lopsided, with a long tail downwards and a
short one upwards, so the fourth promise does not hold here either.

**Equal scatter.** The Breusch-Pagan test, in Koenker's form, asks whether the
*squared* residuals change with spending.

For the rich-country line, a relation this strong or stronger would turn up in
about 39 of 100 data sets with equal scatter. Yet
allowing for unequal scatter makes its margin of error half as wide again, as we
will see. A test answers one narrow question, sees little with
64 points and sees trifles with thousands. A plot shows what kind of
trouble there is and where. Long and Ervin advise against letting a screening
test decide which standard error to use. For the line in doublings through
all countries the same figure is about
2 in 100.
[Do the Sick Differ?](/lectures/biostatistics/par-meandiff/) checks such promises
for a t test.

**Neighbours.** If countries of one region miss in the same direction, the file
holds less news than its number of rows suggests, and the usual standard error
tends to be too small.

The Middle Eastern countries (the Bank's group also holds North Africa,
Afghanistan and Pakistan) lie above the line on average, those of East Asia and
of Latin America below. With groups this small it is a hint.
[Seven Thousand Answers](/lectures/statistics/dependence/) shows what to do with
strings between rows.

**Several columns.** When a model has more than one column, a residual plot
cannot say which column is bent. A **partial residual** plot can: to each
residual, add back the fitted share of one column. Here the model also holds the
percentage of health spending that patients pay themselves.

<figure id="fig-partial">
<img src="figures/fig-partial-1.svg" alt="Scatter plot of partial residuals against spending. A smooth curve rises steeply at low spending, then flattens and turns down, unlike the straight fitted line." loading="lazy">
<figcaption>Figure 5: Partial residuals for spending. The bend shows with the other column held in the model.</figcaption>
</figure>
{{% lectures/code %}}

``` r
set.seed(2)
sims <- replicate(2000, {
  made <- fitted(fit) + rnorm(nrow(rich), 0, sigma(fit))
  sort(rstudent(lm(made ~ rich$k)))
})
band <- data.frame(
  expected = qnorm(ppoints(nrow(rich))),
  seen = sort(rstudent(fit)),
  low = apply(sims, 1, quantile, 0.025),
  high = apply(sims, 1, quantile, 0.975))
outside <- with(band, sum(seen < low | seen > high))
# the same count in each simulated set, where all is well
by_luck <- colSums(sims < band$low | sims > band$high)
c(ours = outside, quantile(by_luck, c(0.5, 0.95)))
```

    ours  50%  95% 
      26    2   12 

``` r
ggplot(band, aes(expected)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#0f7981",
              alpha = 0.2) +
  geom_abline(colour = "#161c26") +
  geom_point(aes(y = seen), size = 1.6) +
  labs(x = "Expected from a bell curve", y = "Seen")
```

``` r
bp_test <- function(model) {
  square <- resid(model)^2
  column <- model.matrix(model)[, 2]
  stat <- length(square) * summary(lm(square ~ column))$r.squared
  c(statistic = stat, p = pchisq(stat, 1, lower.tail = FALSE))
}
bp_test(fit) # rich countries, spending in dollars
```

    statistic         p 
    0.7526983 0.3856233 

``` r
bp_test(lm(life ~ log2(health_ppp), data = y2019)) # doublings
```

     statistic          p 
    5.68265853 0.01713339 

``` r
by_region <- sapply(split(resid(fit), rich$region),
  function(e) c(countries = length(e), mean_miss = mean(e)))
t(round(by_region, 1))
```

                                                      countries mean_miss
    East Asia & Pacific                                       8      -1.3
    Europe & Central Asia                                    35       0.3
    Latin America & Caribbean                                10      -1.3
    Middle East, North Africa, Afghanistan & Pakistan         8       3.1
    North America                                             2      -4.7
    Sub-Saharan Africa                                        1      -2.0

``` r
both <- lm(life ~ k + oop, data = y2019)
part <- resid(both) + coef(both)[["k"]] * y2019$k
# R's own version differs only by a constant
r_own <- residuals(both, type = "partial")[, "k"]
range(part - r_own)
```

    [1] 4.445613 4.445613

``` r
ggplot(data.frame(k = y2019$k, part), aes(k, part)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = coef(both)[["k"]], intercept = 0) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
              colour = "#8a4b00") +
  coord_cartesian(ylim = c(-20, 35)) +
  labs(x = "Health spending a person (1,000 Int$)",
       y = "Partial residual (years)")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
x <- sort(runif(120, 0, 10))
group <- rep(1:12, each = 10)
kinds <- c("A bend", "A funnel", "Neighbours alike", "Lopsided")
broken <- data.frame(
  at = c(x, x, group + runif(120, -0.15, 0.15), x),
  miss = c(
    3 - 0.45 * (x - 5)^2 + rnorm(120, 0, 1.2),
    rnorm(120, 0, 0.3 + 0.45 * x),
    rep(rnorm(12, 0, 3), each = 10) + rnorm(120, 0, 0.7),
    4 * (1 - rexp(120))),
  kind = factor(rep(kinds, each = 120), levels = kinds))
ggplot(broken, aes(at, miss)) +
  geom_hline(yintercept = 0) +
  geom_point(alpha = 0.6, size = 1.3) +
  facet_wrap(~kind, ncol = 2, scales = "free") +
  labs(x = NULL, y = "Residual") +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
line_all <- lm(life ~ k, data = y2019)
set.seed(8)
real <- sample(9, 1) # where the real panel goes
panels <- lapply(1:9, function(i) {
  miss <- resid(line_all)
  if (i != real) { # invent a world that keeps the promises
    made <- fitted(line_all) +
      rnorm(nrow(y2019), 0, sigma(line_all))
    miss <- resid(lm(made ~ y2019$k))
  }
  data.frame(k = y2019$k, miss = miss, panel = i)
})
```

``` r
ggplot(do.call(rbind, panels), aes(k, miss)) +
  geom_hline(yintercept = 0, colour = "#b4b7ba") +
  geom_point(alpha = 0.5, size = 0.8) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
              colour = "#8a4b00", linewidth = 0.8) +
  facet_wrap(~panel, ncol = 3) +
  scale_x_sqrt() +
  labs(x = "Spending", y = "Residual") +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
Checking the four promises more sharply
{{% /lectures/then %}}
{{% /lectures/code %}}

## Far out, far off, and bending the line

Picture the line as a seesaw that turns about the middle of the dots, here
near 3,800 Int\$. A child sitting over that
point can be as heavy as you like and the plank will not tilt. At the far end,
a child tilts it.

**Leverage** is how far out a point is along the bottom: how much say it *can*
have. The **residual** is how far off the line it is. **Influence** is how much
the line changes when the point is left out: the say it does have. <a href="#fig-three" class="quarto-xref">Figure 6</a>
takes the other 63 countries and adds one dot at a time.

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Three panels with the same cloud of rich countries. In the first, an invented dot far to the right lies on the line, and the line with it covers the line without it. In the second, an invented dot far below the middle of the cloud barely shifts the line down. In the third, the United States, far to the right and far below, pulls the line flatter." loading="lazy">
<figcaption>Figure 6: Solid line: with the added dot. Dashed: without it. Only the dot that is both far out and far off tilts the line. The first two dots are invented; the third is the United States.</figcaption>
</figure>

The dot far out but on the line leaves the slope as it was. The dot far off in
the middle lowers the whole line a little, without tilting it. The United States
is both far out and far off.

{{% lectures/walkthrough id="1" %}}
How much does the United States move the line?
<!--slot-->

1.  With all 64 countries, the line says this many years at United
    States spending, 10,550 Int\$.

    74.49 + 1.328 × 10.55 = 88.5

2.  The observed value is 78.8. The residual is the miss.

    78.8 − 88.5 =
    −9.7 years

3.  Fit again without the United States and compare the slopes.

    1.59 − 1.33 = 0.26

{{% lectures/result %}}

One country in 64 lowers the slope from 1.59 to
1.33 years per 1,000 Int\$, a drop of 0.26.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$e_i = y_i - \hat{y}_i$$

\(y_i\) is the life expectancy of one country and \(\hat{y}_i\) what the line
says for its spending.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

One number for influence is **Cook's distance**:[^3] how far the whole line
moves when a point is left out, on a fixed scale. The United States scores
0.86. The next highest is 0.34, for Naoero, the
island better known as Nauru. The leverage of the United States is 0.17,
where the average country has 0.03.

{{% lectures/keynumber %}}
1.59
<!--slot-->

years of life expectancy for each extra 1,000 Int\$, among rich countries without
the United States. With it, 1.33.

{{% /lectures/keynumber %}}

So the answer to the doctor's question is yes. One country can.

{{% lectures/takeaway %}}

To tilt a line, a point must be far out and far off at once.

{{% /lectures/takeaway %}}

In a small study of patients, one patient can do the same.

{{% lectures/deeper %}}
Leverage, residual and Cook's distance in formulas
<!--slot-->

**Leverage.** Every fitted value is a weighted sum of all the observed ones,
\(\hat{y} = H y\) with <span class="lc-nowrap">\(H = X(X^{\top}X)^{-1}X^{\top}\).</span> The weight that
country \(i\) has on its own fitted value is its leverage, <span class="lc-nowrap">\(h_i\).</span> For one
straight line, with <span class="lc-nowrap">\(S_{xx} = \sum (x_j - \bar{x})^2\),</span>

$$h_i = \frac{1}{n} + \frac{(x_i - \bar{x})^2}{S_{xx}}$$

The leverages add up to the number of coefficients, <span class="lc-nowrap">\(p = 2\).</span> A leverage
depends on spending alone, not on life expectancy.

**Residuals on one scale.** A point with high leverage drags the line towards
itself, so its residual \(e_i\) is small for the wrong reason: its variance is
<span class="lc-nowrap">\(\sigma^2 (1 - h_i)\).</span> Dividing that out gives

$$r_i = \frac{e_i}{s \sqrt{1 - h_i}}$$

where \(s\) is the typical miss. The **externally studentised** residual
\(t_i\) uses <span class="lc-nowrap">\(s_{(i)}\),</span> worked out without country <span class="lc-nowrap">\(i\),</span> so that an odd point
cannot inflate its own yardstick.

**Cook's distance** compares the fitted values with and without country <span class="lc-nowrap">\(i\):</span>

$$D_i = \frac{\sum_j (\hat{y}_j - \hat{y}_{j(i)})^2}{p\,s^2}$$

This equals, with no refitting at all,

$$D_i = \frac{r_i^2}{p} \cdot \frac{h_i}{1 - h_i}$$

Large residual times large leverage. The change in the slope has its own short
form:

$$b_1 - b_{1(i)} = \frac{(x_i - \bar{x})\, e_i}{(1 - h_i)\, S_{xx}}$$

It is zero if the point is at the mean of \(x\) or on the line.

Books give cut-offs for <span class="lc-nowrap">\(D_i\),</span> such as 1, or 4 divided by the number of
points. They disagree about our 0.86. Fit again without the point
and see whether the answer changes in a way that matters.

**Masking: odd points hide each other.** Invent twins of the United States, at
exactly the same spot, and watch each one's Cook's distance.

With four dots on the spot (three of them invented), each scores only
0.19, and leaving one out moves the slope from
0.89 to 1.00. Leaving out
all four moves it to 1.59. A measure that removes one point at a time
can badly understate what a group does together. Look at the plot, and refit
without the whole group.

{{% lectures/code %}}

``` r
x <- rich$k
e <- resid(fit)
Sxx <- sum((x - mean(x))^2)
lev <- 1 / length(x) + (x - mean(x))^2 / Sxx
std <- e / (sigma(fit) * sqrt(1 - lev))
cook <- std^2 / 2 * lev / (1 - lev)
out <- sigma(without) # s without the United States
rbind(by_hand = c(leverage = lev[us], cook = cook[[which(us)]],
        student = e[[which(us)]] / (out * sqrt(1 - lev[us])),
        slope_change = (x[us] - mean(x)) * e[[which(us)]] /
          ((1 - lev[us]) * Sxx)),
      by_R = c(hatvalues(fit)[us], cooks.distance(fit)[us],
        rstudent(fit)[us], b1 - a1))
```

             leverage      cook   student slope_change
    by_hand 0.1665485 0.8621218 -3.140361   -0.2620612
    by_R    0.1665485 0.8621218 -3.140361   -0.2620612

``` r
i <- which(us)
twins <- t(sapply(1:4, function(copies) {
  data <- rich[c(seq_len(nrow(rich)), rep(i, copies - 1)), ]
  all_in <- lm(life ~ k, data)
  c(dots_there = copies,
    cook_each = cooks.distance(all_in)[[i]],
    slope = coef(all_in)[[2]],
    drop_one = coef(lm(life ~ k, data[-i, ]))[[2]],
    drop_all = a1)
}))
round(twins, 2)
```

         dots_there cook_each slope drop_one drop_all
    [1,]          1      0.86  1.33     1.59     1.59
    [2,]          2      0.47  1.14     1.33     1.59
    [3,]          3      0.29  1.00     1.14     1.59
    [4,]          4      0.19  0.89     1.00     1.59

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
base <- rich[!us, ]
middle <- mean(base$k)
gap <- usa$life - predict(without, usa) # how far off the US is
extra <- data.frame(
  k = c(usa$k, middle, usa$k),
  life = c(predict(without, usa),
           predict(without, data.frame(k = middle)) + gap,
           usa$life))
slopes <- sapply(1:3, function(i) {
  coef(lm(life ~ k, rbind(base[c("k", "life")], extra[i, ])))[[2]]
})
data.frame(added = c("far out", "far off", "both"),
           slope_without = round(a1, 2),
           slope_with = round(slopes, 2))
```

        added slope_without slope_with
    1 far out          1.59       1.59
    2 far off          1.59       1.59
    3    both          1.59       1.33

``` r
titles <- c("Far out, but on the line (invented)",
            "Far off, but in the middle (invented)",
            "Far out and far off: United States")
titles <- factor(titles, levels = titles)
added <- cbind(extra, panel = titles)
cloud <- do.call(rbind, lapply(titles, function(p) {
  cbind(base[c("k", "life")], panel = p)
}))
lines <- data.frame(panel = titles,
  slope = slopes,
  start = sapply(1:3, function(i) coef(lm(life ~ k,
    rbind(base[c("k", "life")], extra[i, ])))[[1]]),
  label = sprintf("slope %.2f, with dot %.2f", a1, slopes))
ggplot(cloud, aes(k, life)) +
  geom_point(colour = "#9aa0a6", size = 1.3) +
  geom_abline(data = lines, aes(slope = slope, intercept = start),
              linewidth = 0.9) +
  geom_abline(slope = a1, intercept = a0, linetype = "dashed",
              linewidth = 0.9, colour = "#8a4b00") +
  geom_point(data = added, colour = "#8a4b00", shape = 17,
             size = 4) +
  geom_text(data = lines, aes(x = 11, y = 66, label = label),
            hjust = 1) +
  facet_wrap(~panel, ncol = 1) +
  coord_cartesian(xlim = c(0, 11), ylim = c(59, 93)) +
  labs(x = "Health spending a person (1,000 Int$)",
       y = "Life expectancy (years)")
```

``` r
d <- cooks.distance(fit)
h <- hatvalues(fit)
sort(d, decreasing = TRUE)[1:2]
```

         2539      1837 
    0.8621218 0.3436696 

``` r
c(leverage = h[us], average = mean(h))
```

    leverage.2539       average 
        0.1665485     0.0312500 

{{% lectures/then %}}
Leverage, residual and Cook's distance in formulas
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ask before you delete

The statistician has three questions, in this order.

**Is it a mistake?** A slipped decimal can move a result as far as any country,
as the typist in [Drawing the Line](/lectures/biostatistics/cor/) showed. The
two United States values are what the World Bank publishes.

**Does it belong to the question?** The question was about rich countries, and
the United States is one.

**Does the answer depend on it?** It does, so show both answers, as in
<a href="#tbl-both" class="quarto-xref">Table 1</a>.

{{% lectures/table id="tbl-both" %}}

<div class="table-scroll">

| Line                   | Slope | 95% interval |
|:-----------------------|------:|-------------:|
| With the United States |  1.33 | 0.91 to 1.75 |
| Without it             |  1.59 | 1.16 to 2.02 |

</div>

<!--slot-->
Table 1: Report both lines. Years of life expectancy per extra 1,000 Int\$.
{{% /lectures/table %}}

These countries are not a random sample from anywhere. A 95% confidence
interval here says how firmly the line is held if each country's distance from
it is treated as chance.

Delete a point only when you can name what is wrong with its value, or when it
falls outside the question, and settle that rule before you see which way the
answer moves. "It does not fit" is neither.

{{% lectures/code %}}

``` r
rbind(with_US = c(b1, confint(fit)["k", ]),
      without_US = c(a1, confint(without)["k", ]))
```

                            2.5 %   97.5 %
    with_US    1.328093 0.9090084 1.747178
    without_US 1.590155 1.1639939 2.016315

{{% /lectures/code %}}

## Count in doublings

A straight line in dollars says that the step from 9,000 to 10,000 Int\$ goes
with as many years as the step from 100 to 1,100. The arch says otherwise. So
change the ruler and count **doublings**, on which 500, 1,000, 2,000 and 4,000
stand equally far apart. This is the **logarithm** of spending, and
[Nothing Is Free](/lectures/health-economics/scarcity/) tells the story of the
curve.

<figure id="fig-log">
<img src="figures/fig-log-1.svg" alt="Scatter plot of life expectancy against health spending on a logarithmic scale. The points rise in a band along a straight line, wide at low spending and narrow at high. The Central African Republic lies far below the line at the left, and the United States lies below it at the right." loading="lazy">
<figcaption>Figure 7: All 193 countries, with spending counted in doublings. Brown diamonds mark the United States and the Central African Republic.</figcaption>
</figure>

In <a href="#fig-log" class="quarto-xref">Figure 7</a> the cloud is close to straight. Each doubling of spending goes with
3.4 more years of life expectancy, and the line accounts for
69% of the differences between countries (of their variance),
against 49% for the line in dollars.

{{% lectures/walkthrough id="2" %}}
What goes with an extra 1,000 Int\$, low down and high up?
<!--slot-->

1.  From 1,000 to 2,000 Int\$ spending doubles once.

    3.38 × 1 = 3.4 years

2.  From 10,000 to 11,000 Int\$ it grows by a tenth, which is
    0.14 of a doubling.

    3.38 × 0.14 = 0.5 years

{{% lectures/result %}}

The same 1,000 Int\$ goes with 3.4 years low on the scale and
0.5 of a year high up. This compares countries at
different levels, and is not what a country would gain by spending it.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
c(low = log2(2000 / 1000), high = log2(11000 / 10000))
```

          low      high 
    1.0000000 0.1375035 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The Central African Republic stands at 31.5 years. A typing
error? Not one of ours: the World Bank publishes exactly that, between
52.3 for the year before and 50.6 for
the year after. A swing like that is a reason to ask the makers of the estimate
before building on it. We keep it, and note that without it a doubling goes
with 3.25 years instead of 3.38.

And does the United States still bend the rich-country line?

{{% lectures/table id="tbl-rulers" %}}

<div class="table-scroll">

| Years           | With US | Without | Cook's distance |
|:----------------|--------:|--------:|----------------:|
| Per 1,000 Int\$ |    1.33 |    1.59 |            0.86 |
| Per doubling    |    3.95 |    4.25 |            0.26 |

</div>

<!--slot-->
Table 2: Rich countries: the United States bends less on the ruler of doublings.
{{% /lectures/table %}}

It does, by less (<a href="#tbl-rulers" class="quarto-xref">Table 2</a>), and the largest Cook's distance now belongs to
Naoero, 0.53. Influence belongs to a point and a line
together. We chose the new ruler because of the arch. Choosing one because it
quietens an awkward dot would be deleting the dot politely.

{{% lectures/code %}}

``` r
line_log <- lm(life ~ log2(health_ppp), data = y2019)
coef(line_log)
```

         (Intercept) log2(health_ppp) 
           40.086572         3.377512 

``` r
c(dollars = summary(line_all)$r.squared,
  doublings = summary(line_log)$r.squared)
```

      dollars doublings 
    0.4905028 0.6949170 

``` r
car <- y2019[y2019$code == "CAF", ] # Central African Republic
years <- spending[spending$code == "CAF", c("year", "life")]
years[years$year %in% 2018:2020, ]
```

        year   life
    401 2018 52.297
    402 2019 31.530
    403 2020 50.596

``` r
no_car <- coef(lm(life ~ log2(health_ppp),
                  data = y2019[y2019$code != "CAF", ]))[[2]]
no_car
```

    [1] 3.24825

``` r
called <- y2019[y2019$code %in% c("USA", "CAF"), ]
ggplot(y2019, aes(health_ppp, life)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#161c26", linewidth = 0.8) +
  geom_point(data = called, colour = "#8a4b00", shape = 18,
             size = 5) +
  annotate("text", x = 10550, y = 72, hjust = 0.95,
           label = "United States") +
  annotate("text", x = 105, y = car$life + 3, hjust = 0,
           label = "Central African\nRepublic",
           lineheight = 0.95) +
  scale_x_log10(breaks = c(50, 200, 800, 3200, 12800),
    labels = c("50", "200", "800", "3,200", "12,800")) +
  labs(x = "Health spending a person (Int$, doublings)",
       y = "Life expectancy (years)")
```

{{% lectures/then %}}
What goes with an extra 1,000 Int\$, low down and high up?
{{% /lectures/then %}}

``` r
rich_log <- lm(life ~ log2(health_ppp), data = rich)
rich_log_no <- update(rich_log, data = rich[!us, ])
rbind(with_US = coef(rich_log), without_US = coef(rich_log_no))
```

               (Intercept) log2(health_ppp)
    with_US       33.48422         3.950518
    without_US    30.16637         4.245697

``` r
d_log <- cooks.distance(rich_log)
sort(d_log, decreasing = TRUE)[1:2]
```

         1837      2539 
    0.5284469 0.2582902 

``` r
rich[names(sort(d_log, decreasing = TRUE)[1:2]), "country"]
```

    [1] "Naoero"        "United States"

{{% /lectures/code %}}

## A right line with the wrong certainty

Look at <a href="#fig-log" class="quarto-xref">Figure 7</a> again. The second promise is broken: in the third of countries
that spend least, the typical miss is about twice that in the third that spend
most.

Unequal scatter does not push the slope up or down on average. It spoils the
margin of error. The usual **standard error**, how far a slope typically
strays by chance, assumes one scatter everywhere. A **robust** or **sandwich**
standard error lets each country's own miss speak for the scatter at its
place.[^4] The version for small and middling data sets is called
HC3.[^5]

The rich countries scatter unevenly too. For their line in dollars the usual
standard error is 0.21 and HC3 gives 0.32. The interval
becomes 0.68 to 1.98, and the slope does not move at all.
For the line in doublings through all countries the change is smaller, from
0.16 to 0.18.

{{% lectures/deeper %}}
HC0 to HC3, and how often they catch the truth
<!--slot-->

For any line the slopes are <span class="lc-nowrap">\(b = (X^{\top}X)^{-1}X^{\top}y\).</span> If country \(i\)
has its own error variance \(\sigma_i^2\) and errors are independent, then

$$\operatorname{Var}(b) = B\, X^{\top} \Omega X\, B$$

with \(B = (X^{\top}X)^{-1}\) and \(\Omega\) the diagonal table of the
<span class="lc-nowrap">\(\sigma_i^2\).</span> The \(B\)'s are the bread of the sandwich. If every
\(\sigma_i^2\) is the same <span class="lc-nowrap">\(\sigma^2\),</span> the whole thing shrinks to
<span class="lc-nowrap">\(\sigma^2 B\),</span> the usual formula. If not, stand in for \(\sigma_i^2\) with:

<div class="table-scroll">

| Kind | Stand-in                 |
|:-----|:-------------------------|
| HC0  | \(e_i^2\)                |
| HC1  | \(e_i^2 \, n / (n - p)\) |
| HC2  | \(e_i^2 / (1 - h_i)\)    |
| HC3  | \(e_i^2 / (1 - h_i)^2\)  |

</div>

White proposed HC0. The others make up for residuals being smaller than
errors, most of all where leverage is high. HC3 has a second reading: it adds up
the squared changes in the slope from leaving out one point at a time. That
gives an exact check.

For the straight line in dollars through all 193 countries, counted per
single Int\$, HC3 is 0.00029 against the
usual 0.00021. That line has
the wrong shape, which no standard error repairs.

**Does a 95% interval catch the truth 95 times in 100?** Simulate 20,000 data
sets with the spending of our rich countries, bell-shaped errors and a true slope
that we know (here 0: the coverage is the same for any slope). Once the scatter
is equal, once it grows in proportion to spending.

With equal scatter, nothing is lost: HC3 catches the truth
95 times in 100. With growing scatter the usual
interval catches it only 80 times in 100, HC0
91 and HC3 93.
Long and Ervin, simulating other designs, also found HC3 the one to use with up
to 250 observations. It does not repair a bent line or strings between
rows.

{{% lectures/code %}}

``` r
change <- sapply(seq_len(nrow(rich)), function(i) {
  coef(fit)[[2]] - coef(lm(life ~ k, data = rich[-i, ]))[[2]]
})
c(refitting = sqrt(sum(change^2)), formula = hc(fit)[["k"]])
```

    refitting   formula 
     0.324478  0.324478 

``` r
round(sapply(c("HC0", "HC1", "HC2", "HC3"),
             function(kind) hc(fit, kind)[["k"]]), 3)
```

      HC0   HC1   HC2   HC3 
    0.286 0.290 0.304 0.324 

``` r
X <- cbind(1, rich$k)
B <- solve(crossprod(X))
pick <- as.vector(B[2, ] %*% t(X)) # slope = sum of pick * y
lev <- rowSums((X %*% B) * X)
cover <- function(spread) {
  Y <- matrix(rnorm(64 * 20000) * spread, 64)
  b <- B %*% crossprod(X, Y)
  E <- Y - X %*% b
  variance <- list(
    usual = colSums(E^2) / 62 * B[2, 2],
    HC0 = colSums(pick^2 * E^2),
    HC3 = colSums(pick^2 * E^2 / (1 - lev)^2))
  sapply(variance, function(v)
    100 * mean(abs(b[2, ]) <= qt(0.975, 62) * sqrt(v)))
}
set.seed(1)
caught <- rbind(equal = cover(rep(1, 64)),
                growing = cover(rich$k))
round(caught, 1)
```

            usual  HC0  HC3
    equal    94.9 93.2 94.7
    growing  80.2 90.6 93.2

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Why not a line that is harder to push around?

{{% lectures/code %}}

``` r
third <- cut(y2019$health_ppp,
  quantile(y2019$health_ppp, 0:3 / 3), include.lowest = TRUE)
tapply(resid(line_log), third, sd)
```

             [36.1,413]      (413,1.66e+03] (1.66e+03,1.06e+04] 
               5.546552            4.747008            2.581773 

``` r
hc <- function(model, kind = "HC3") {
  X <- model.matrix(model)
  e <- resid(model)
  h <- hatvalues(model)
  weight <- switch(kind,
    HC0 = e^2,
    HC1 = e^2 * nrow(X) / (nrow(X) - ncol(X)),
    HC2 = e^2 / (1 - h),
    HC3 = e^2 / (1 - h)^2)
  bread <- solve(crossprod(X))
  meat <- crossprod(X * sqrt(weight))
  sqrt(diag(bread %*% meat %*% bread))
}
se_usual <- sqrt(vcov(fit)["k", "k"])
se_hc3 <- hc(fit)[["k"]]
c(usual = se_usual, HC3 = se_hc3)
```

        usual       HC3 
    0.2096502 0.3244780 

``` r
margin <- qt(0.975, nrow(rich) - 2) * se_hc3
hc_low <- b1 - margin # 95% interval with HC3
hc_high <- b1 + margin
c(hc_low, hc_high)
```

    [1] 0.679471 1.976716

{{% lectures/then %}}
HC0 to HC3, and how often they catch the truth
{{% /lectures/then %}}
{{% /lectures/code %}}

## A line that listens less

The usual line, **least squares**, makes the sum of squared misses as small as
it can, so a miss of 10 counts 100 times as much as a miss of 1. Huber proposed
counting large misses only in proportion, which gives far-off points a weight
below 1.[^6] This is **robust regression**.
[The Best Guess](/lectures/statistics/estimation/) listened less to wild values
when looking for a centre. Here it is done for a line.

{{% lectures/table id="tbl-robust" %}}

<div class="table-scroll">

| Recipe        | With US | Without US |
|:--------------|--------:|-----------:|
| Least squares |    1.33 |       1.59 |
| Huber         |    1.26 |       1.41 |
| MM            |    1.25 |       1.30 |

</div>

<!--slot-->
Table 3: Three recipes for the rich-country line. Years per extra 1,000 Int\$.
{{% /lectures/table %}}

The doctor expects Huber's line to land near the one without the United States.
In <a href="#tbl-robust" class="quarto-xref">Table 3</a> it goes the other way. It does turn the United States down, to a
weight of 0.41. It also turns down Naoero, to 0.26, and
Naoero, low and far to the left, had been making the line steeper.

Comparing the columns shows a limit: the United States still moves Huber's line.
The recipe judges a point by how far off it is, not how far out, and a far-out
point drags the line towards itself until it looks less far off. A later recipe,
MM, holds better. A robust line is a useful second opinion. It cannot tell you
whether the odd point belongs.

{{% lectures/deeper %}}
Huber's and Tukey's weights, and their limit
<!--slot-->

Let \(u\) be a residual divided by a robust measure of scatter, the median
absolute residual divided by 0.6745. Each recipe gives the point a weight
\(w(u)\) and fits weighted least squares, again and again until nothing moves.

$$w_{\text{Huber}}(u) = \min\left(1, \frac{1.345}{|u|}\right)$$

$$w_{\text{Tukey}}(u) = \left(1 - \frac{u^2}{4.685^2}\right)^2$$

Tukey's weight, the **bisquare**, is 0 once \(|u|\) passes 4.685. The two
constants are chosen so that on clean bell-shaped errors the slope is about 95%
as precise as with least squares.

<figure id="fig-weights">
<img src="figures/fig-weights-1.svg" alt="Two curves of weight against scaled residual. Huber's is flat at 1 near zero and then falls slowly. Tukey's falls from 1 in a bell shape and reaches 0 near plus and minus 4.7." loading="lazy">
<figcaption>Figure 8: How much say a point keeps, by its distance from the line. Huber turns it down, Tukey in the end switches it off.</figcaption>
</figure>

Written out by hand, this repeated fitting gives the same Huber line as `rlm()`.

**MM** first finds a fit that stays put even when many points are wild, takes
the scatter from that fit, and then applies Tukey's weights with the scatter
held fixed. To see the difference, invent one country very far out and far off:
20,000 Int\$ and 70 years.

The invented point drags least squares to 0.44 and
Huber to 0.97. MM stays at 1.25. No
recipe can know whether a far point is a blunder or the most informative one in
the file.

{{% lectures/code %}}

``` r
u <- seq(-7, 7, 0.05)
w <- data.frame(u = u,
  w = c(psi.huber(u), psi.bisquare(u)),
  who = rep(c("Huber", "Tukey"), each = length(u)))
ggplot(w, aes(u, w, linetype = who, colour = who)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Distance from the line, scaled", y = "Weight",
       linetype = NULL, colour = NULL)
```

``` r
w <- rep(1, nrow(rich))
for (step in 1:100) {
  now <- lm(life ~ k, data = rich, weights = w)
  s <- median(abs(resid(now))) / 0.6745
  w <- pmin(1, 1.345 / abs(resid(now) / s))
}
rbind(by_hand = coef(now), rlm = coef(huber))
```

            (Intercept)        k
    by_hand    75.21768 1.262275
    rlm        75.21765 1.262282

``` r
made <- rbind(rich[c("k", "life")], data.frame(k = 20, life = 70))
set.seed(1)
far <- c(
  least_squares = coef(lm(life ~ k, made))[[2]],
  Huber = coef(rlm(life ~ k, made, maxit = 100))[[2]],
  MM = coef(rlm(life ~ k, made, method = "MM", maxit = 100))[[2]])
round(far, 2)
```

    least_squares         Huber            MM 
             0.44          0.97          1.25 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(MASS)
huber <- rlm(life ~ k, data = rich, maxit = 100)
set.seed(1) # the MM recipe starts from random picks
mm <- rlm(life ~ k, data = rich, method = "MM", maxit = 100)
huber_no <- rlm(life ~ k, data = rich[!us, ], maxit = 100)
set.seed(1)
mm_no <- rlm(life ~ k, data = rich[!us, ], method = "MM",
             maxit = 100)
slopes3 <- rbind(
  least_squares = c(b1, a1),
  Huber = c(coef(huber)[[2]], coef(huber_no)[[2]]),
  MM = c(coef(mm)[[2]], coef(mm_no)[[2]]))
colnames(slopes3) <- c("with_US", "without_US")
round(slopes3, 2)
```

                  with_US without_US
    least_squares    1.33       1.59
    Huber            1.26       1.41
    MM               1.25       1.30

{{% lectures/then %}}
Huber's and Tukey's weights, and their limit
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> Yes, one country can bend the line. Among 64 high-income countries in
> 2019, each extra 1,000 Int\$ of health spending a person went with
> 1.33 more years of life expectancy (95% interval 0.68
> to 1.98, allowing for unequal scatter), and 1.59 without
> the United States. We report both. A line in doublings fits better and is bent less. This compares
> countries. It does not say what spending more would do, or anything about one
> person.

The statistician nods, and points at the arch in the line-up. Here a ruler of
doublings straightened the cloud. What if nature itself bends, up and then
down, and no change of ruler helps? That is
[The Line That Saw Nothing](/lectures/statistics/curves/).

[^1]: World Bank. *World Development Indicators*. Current health expenditure
    per person in international dollars, life expectancy at birth, and the
    Bank's present income groups. <https://data.worldbank.org>.
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). Our extract is
    [spending.csv](/lectures/data/spending.csv). The values named for the United
    States and the Central African Republic matched the Bank's online service
    in December 2026.

[^2]: Buja, A., Cook, D., Hofmann, H., Lawrence, M., Lee, E.-K., Swayne,
    D. F., & Wickham, H. (2009). Statistical inference for exploratory data
    analysis and model diagnostics. *Philosophical Transactions of the Royal
    Society A*, 367(1906), 4361-4383.
    <https://doi.org/10.1098/rsta.2009.0120>

[^3]: Cook, R. D. (1977). Detection of influential observation in linear
    regression. *Technometrics*, 19(1), 15-18.
    <https://doi.org/10.1080/00401706.1977.10489493>

[^4]: White, H. (1980). A heteroskedasticity-consistent covariance matrix
    estimator and a direct test for heteroskedasticity. *Econometrica*, 48(4),
    817. <https://doi.org/10.2307/1912934>

[^5]: Long, J. S., & Ervin, L. H. (2000). Using heteroscedasticity consistent
    standard errors in the linear regression model. *The American
    Statistician*, 54(3), 217-224.
    <https://doi.org/10.1080/00031305.2000.10474549>

[^6]: Huber, P. J. (1964). Robust estimation of a location parameter. *The
    Annals of Mathematical Statistics*, 35(1), 73-101. It treats a single
    centre; the same idea carries over to lines.
    <https://doi.org/10.1214/aoms/1177703732>
