---
title: Neighbours Know Something
description: >-
  One province turns deep red on the dengue map. We ask how much it may borrow
  from the whole country and from the provinces next door, and then hide a year
  to see which map guessed better.
date: 2022-12-10T00:00:00.000Z
weight: 130
tags:
  - probability-theory
  - uncertainty
  - dengue
  - simulation
  - r
math: true
aliases:
  - /lectures/bayes/maps/
  - /lectures/bayes/maps/slide/
params:
  kind: lecture
---


Your [heart clinic](/lectures/bayesian-statistics/updating/) has been helping to read
Indonesia's dengue reports, and now it is asked where one team should go to
help. The doctor, who sees the clinic's patients and likes a clear answer, has
been asked to name the province. The 303 heart records in our folder cannot
help, since none of them is about dengue.

"Central Kalimantan," says the doctor, tapping the reddest square on a map.
"Nearly four times the typical province, and the year before it was below typical. I
am not sending a team anywhere on one red square. What else do we know?"

<figure id="fig-map">
<img src="figures/fig-map-1.svg" alt="A map of 33 squares. Most lie between a half and twice the typical province. The reddest are Central Kalimantan with 3.9, West Kalimantan next to it with 3.8, and Bali with 3.2." loading="lazy">
<figcaption>Figure 1: Reported dengue in 2023, as times the typical province. One square is one province. Central Kalimantan has the black frame.</figcaption>
</figure>

These are real reports of dengue in Indonesia in 2023, for 33 provinces, on [a
map of squares that we drew](/lectures/community-epidemiology/description/).[^1] Each
number is the province's rate divided by a typical rate, here
50 cases per 100,000 people. That is the average of the
33 in which twice as high and half as high cancel. Central Kalimantan, with
2.5 million people, is one of the smaller
provinces.

The doctor's doubt has a general form. **A small place has a rate that jumps
from year to year, so it pays to lean on other places.** We want to know how far
it should lean on the whole country, and how far on the places next door.

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
# years with all twelve months (2016 and 2020 each lack one)
years <- c(2015, 2017:2019, 2021:2024)
cases <- sapply(years, function(y) {
  with(dengue[dengue$year == y, ], tapply(cases, province, sum))
})
colnames(cases) <- years
places <- unique(dengue[c("province", "population",
                          "island", "column", "row")])
places <- places[match(rownames(cases), places$province), ]
rate <- cases / places$population * 1e5   # per 100,000 people
typical <- exp(colMeans(log(rate)))       # the middle province
# each rate, in doublings above or below the typical province
level <- log2(sweep(rate, 2, typical, "/"))
ck <- match("Central Kalimantan", places$province)
round(rate[ck, ])
```

    2015 2017 2018 2019 2021 2022 2023 2024 
      61   36   91   65    8   36  196  160 

``` r
round(2^level[ck, ], 1)
```

    2015 2017 2018 2019 2021 2022 2023 2024 
     1.6  1.6  3.3  1.2  0.3  0.7  3.9  1.7 

``` r
now <- level[, "2023"]     # the year of our map
later <- level[, "2024"]   # the year that we keep hidden
# one square a province: the same drawing for every map
shade <- function(v) pmax(-2, pmin(2, v))
isles <- data.frame(
  column = c(3.6, 2.5, 7, 10.8, 13.4),
  row = c(1, 8, 1.6, 1.8, 6.4),
  name = c("Sumatra", "Java", "Kalimantan", "Sulawesi", "Papua"))
squares <- function(d) {
  d$ink <- ifelse(abs(d$v) > 1, "white", "#161c26")
  ggplot(d, aes(column, row)) +
    geom_tile(aes(fill = shade(v)), colour = "white") +
    geom_tile(data = d[d$province == "Central Kalimantan", ],
              fill = NA, colour = "#161c26", linewidth = 1.3) +
    geom_text(aes(label = sprintf("%.1f", 2^v), colour = ink)) +
    geom_text(data = isles, aes(label = name)) +
    scale_fill_gradient2(
      low = "#0f7981", mid = "#eeeeea", high = "#a5261c",
      limits = c(-2, 2), breaks = -2:2,
      labels = c("1/4", "1/2", "1", "2", "4"), name = NULL) +
    scale_colour_identity() +
    scale_y_reverse() +
    coord_fixed(clip = "off") +
    labs(x = NULL, y = NULL) +
    theme(axis.text = element_blank(),
          panel.grid.major = element_blank(),
          legend.key.width = grid::unit(2.4, "lines"),
          legend.key.height = grid::unit(0.6, "lines"))
}
```

``` r
squares(cbind(places, v = now))
```

{{% /lectures/code %}}

## Counting luck is the smallest doubt

One could simply believe the map. The figure for Central Kalimantan rests on
4,834 cases, and counts that large barely wobble by luck.

If that were the only doubt, its rate of 196 cases per
100,000 would be known to within 190 to 201. Yet two
years earlier it was 8.

<figure id="fig-jumps">
<img src="figures/fig-jumps-1.svg" alt="Eight provinces, from the fewest people to the most, each with eight dots on a scale from a quarter of the typical province to four times it. The dots of the four smaller provinces are spread widely. Those of the four largest sit much closer together." loading="lazy">
<figcaption>Figure 2: Each dot is one year of one province; the black diamond is 2023. Millions of people in brackets. Most years differ by more than counting luck allows.</figcaption>
</figure>

<a href="#fig-jumps" class="quarto-xref">Figure 2</a> shows that such swings are common. From one complete year to the
next, half of all changes in a province's standing are by a factor of more than
1.4. Only 12 in 100 are small
enough for counting luck. Smaller provinces jump somewhat more, but large ones
jump too. Outbreaks come and go, and reporting habits may change too, and the
figures cannot say which happened.

A one-year map therefore has a trap. With one figure for each province, a bad
year and a bad province look exactly alike, and only other years can pull them
apart. So we take 2015 to 2022, leaving out two years that lack a month. From
them we learn how far a province strays from its own usual level in a year, and
how far the usual levels of provinces differ.

{{% lectures/keynumber %}}
1.7 times
<!--slot-->

is how far a province typically strays, up or down, from its own usual level in
one year.

{{% /lectures/keynumber %}}

That is far more doubt than counting luck allows, and a model has to allow for
it.

{{% lectures/deeper %}}
Why not give the model the counts?
<!--slot-->

A Poisson model has one number for the doubt about a count: the count itself.
On the scale of doublings the variance of a figure is then close to
<span class="lc-nowrap">\(1 / (\text{cases} \times \ln^2 2)\).</span> Suppose we give every province its own
effect, so that the extra spread has somewhere to go, and fit 2023 alone. The
effects take all of it.

No province moves by more than 1%, and
Central Kalimantan gets a doubt of about
3% either way. That is a sound doubt about what
was reported in 2023, and no guide to next year. A negative binomial model, or
an extra effect for each province, cannot tell a jump from a lasting difference
with one count each. The size of the jumps has to come from somewhere else: here
from repeated years.

**The sizes.** With \(T = 6\) years, \(s^2\) is the average over provinces of
the variance between years. The variance of the six-year averages is
<span class="lc-nowrap">\(\tau^2 + s^2 / T\),</span> which gives the spread \(\tau\) between usual levels.
This takes a usual level that does not drift, and one jump size for all.

The second is not quite true. The smaller provinces jump more.

In doublings, \(s\) is 0.82 in the smaller half and
0.72 in the larger. Giving each half its own size
changes Central Kalimantan's answer in the next section only from
1.9 to
1.8, so we keep one size.

{{% lectures/code %}}

``` r
noise <- 1 / (cases[, "2023"] * log(2)^2)
B <- var(now) * diag(33)            # spread of this one map
pulled <- drop(B %*% solve(B + diag(noise), now))
width <- sqrt(diag(B - B %*% solve(B + diag(noise), B)))
c(largest_move = max(abs(2^(pulled - now) - 1)),
  ck_up_or_down = 2^(1.96 * width[ck]) - 1)
```

     largest_move ck_up_or_down 
       0.01036701    0.02858498 

``` r
small <- places$population < median(places$population)
each <- apply(past, 1, var)
v_size <- ifelse(small, mean(each[small]), mean(each[!small]))
keep <- spread2 / (spread2 + v_size)
c(small = sqrt(mean(each[small])),
  large = sqrt(mean(each[!small])))
```

        small     large 
    0.8182225 0.7191825 

``` r
c(keep_small = unique(keep[small]),
  keep_large = unique(keep[!small]))
```

    keep_small keep_large 
     0.4465768  0.5108799 

``` r
2^(keep[[ck]] * now[[ck]]) # Central Kalimantan
```

    [1] 1.83265

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
luck <- poisson.test(cases[ck, "2023"],
                     places$population[ck] / 1e5)$conf.int
round(luck)
```

    [1] 190 201
    attr(,"conf.level")
    [1] 0.95

``` r
# change from one complete year to the next, in doublings
change <- abs(t(diff(t(level))))
allowed <- 1.96 / log(2) *
  sqrt(1 / cases[, -1] + 1 / cases[, -ncol(cases)])
c(median_factor = 2^median(change),
  within_luck = mean(change < allowed))
```

    median_factor   within_luck 
        1.4289248     0.1212121 

``` r
shown <- c("West Papua", "North Maluku", "West Sulawesi",
           "Central Kalimantan", "North Sumatra",
           "Central Java", "East Java", "West Java")
people <- places$population[match(shown, places$province)]
label <- sprintf("%s (%.0f)", shown, people / 1e6)
dots <- data.frame(
  who = factor(rep(label, length(years)), levels = rev(label)),
  v = as.vector(level[shown, ]),
  map = rep(years == 2023, each = length(shown)))
ggplot(dots, aes(v, who)) +
  geom_vline(xintercept = 0, colour = "#484d54") +
  geom_point(data = dots[!dots$map, ], shape = 21, size = 3) +
  geom_point(data = dots[dots$map, ], shape = 18, size = 5,
             colour = "#161c26") +
  scale_x_continuous(breaks = -2:2,
                     labels = c("1/4", "1/2", "1", "2", "4")) +
  labs(x = "Times the typical province", y = NULL)
```

``` r
past <- level[, as.character(c(2015, 2017:2019, 2021, 2022))]
jump2 <- mean(apply(past, 1, var))  # within a province
usual <- rowMeans(past)             # six-year levels
spread2 <- var(usual) - jump2 / 6   # between provinces
jump <- sqrt(jump2)
spread <- sqrt(spread2)
round(c(jump = jump, spread = spread,
        as_factor = 2^c(jump, spread)), 2)
```

          jump     spread as_factor1 as_factor2 
          0.77       0.74       1.70       1.66 

{{% lectures/then %}}
Why not give the model the counts?
{{% /lectures/then %}}
{{% /lectures/code %}}

## First, borrow from the country

Like one reading of a blood pressure, one year's figure is a noisy look at a
province's usual level.

Rates grow by multiplying, so we count in **doublings**. Twice the typical
province is 1 doubling up, half of it is 1 doubling down, and the typical
province is 0.

{{% lectures/walkthrough id="1" %}}
How much of 3.9 should we keep?
<!--slot-->

1.  In 2023 Central Kalimantan stood at 3.9 times the typical
    province.

    1.96 doublings

2.  A year strays from the usual level by about 0.77 doublings. Usual
    levels stray from the typical province by about 0.74.

3.  Weigh them as in [Curves That Stay in the Family](/lectures/bayesian-statistics/families/):
    the smaller the doubt, the larger the weight. The share that we keep is

    0.74² / (0.74² + 0.77²) = 0.48

4.  Start from the typical province and move that share of the way.

    0.48 × 1.96 =
    0.94 doublings

{{% lectures/result %}}

Central Kalimantan's usual level is best guessed at 1.9
times the typical province, not 3.9.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat\theta = \frac{\tau^2}{\tau^2 + s^2} \, y$$

\(y\) is the reading in doublings, \(s\) the size of a year's jump and \(\tau\)
the spread of usual levels.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
reading <- now[[ck]]            # 2023, in doublings
own <- spread2 / (spread2 + jump2)
c(reading = reading, weight = own, doublings = own * reading,
  times = 2^(own * reading))
```

      reading    weight doublings     times 
    1.9569562 0.4775409 0.9345267 1.9112635 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This pull towards the middle is **shrinkage**. It is how
[32 health centres borrowed from each other](/lectures/statistics/bayes/), and
[Borrowing, Done Properly](/lectures/bayesian-statistics/hierarchies/) works through it. The country is
a blunt lender, though, because it knows nothing about where a province lies.

## Then ask next door

Somebody has to say who is next door, and we did. Two provinces are
**neighbours** if their squares touch, by a side or a corner. Then we added
three sea crossings of our own choosing, so that Sumatra and Java, Kalimantan,
and the east are joined up.

<figure id="fig-links">
<img src="figures/fig-links-1.svg" alt="The 33 squares of the map joined by lines. The western islands form one chain, Kalimantan is a small cluster of four, and Sulawesi and the far east form another. Three dashed lines join the three groups. Central Kalimantan has lines to West, South and East Kalimantan." loading="lazy">
<figcaption>Figure 3: Who is next door to whom. Lines join neighbours; the dashed ones are the sea crossings that we chose. Central Kalimantan is black, its neighbours orange.</figcaption>
</figure>

<a href="#fig-links" class="quarto-xref">Figure 3</a> is only our drawing, so it joins some squares across water and misses
some real land borders. Central Kalimantan's three neighbours do border it.

The idea is that a province's usual level lies near the average of its
neighbours' levels, and nearer the more neighbours it has. Statisticians call
this a **conditional autoregression**. How near is learnt from 2015 to 2022.

{{% lectures/walkthrough id="2" %}}
What do the three neighbours say?
<!--slot-->

1.  Their readings for 2023, West, East and South, in doublings.

    1.94, 1.54 and
    0.57

2.  Their average, 2.6 times the typical province.

    1.35 doublings

3.  Earlier years show that, with 3 neighbours, a usual level strays from
    their average by about 0.50 doublings. Its own year strays by
    0.77. So our own reading now gets the smaller weight.

    0.50² / (0.50² + 0.77²) = 0.30

4.  Mix own reading and neighbours.

    0.30 × 1.96 + 0.70 × 1.35 =
    1.53 doublings

{{% lectures/result %}}

After one step Central Kalimantan stands at
2.9 times the typical province,
because the neighbours had a high year too.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\hat\theta_i = w \, y_i + (1 - w) \, \bar\theta_{\text{next door}}$$

$$w = \frac{d_i^2}{d_i^2 + s^2}$$

\(d_i\) is the doubt about "the average of the neighbours".

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

That step took the neighbours' readings at face value, and they jump as much as
ours. So the model puts the same question to every province, again and again,
until nothing moves.

After 7 rounds, Central Kalimantan settles at
2.4 times the typical province. Borrowing from the country gave
1.9, so the two lenders disagree.

{{% lectures/code %}}

``` r
# squares that touch, by a side or a corner
gap <- pmax(abs(outer(places$column, places$column, "-")),
            abs(outer(places$row, places$row, "-")))
touch <- (gap == 1) * 1
dimnames(touch) <- list(places$province, places$province)
crossings <- rbind(
  c("West Kalimantan", "Riau Islands"),
  c("South Kalimantan", "East Java"),
  c("East Kalimantan", "Central Sulawesi"))
A <- touch
A[rbind(crossings, crossings[, 2:1])] <- 1
next_door <- colnames(A)[A[ck, ] == 1]
next_door
```

    [1] "East Kalimantan"  "South Kalimantan" "West Kalimantan" 

``` r
table(rowSums(A)) # how many neighbours a province has
```

     1  2  3  4  5  6 
     3 11  7  9  2  1 

``` r
pairs <- which(A == 1 & upper.tri(A), arr.ind = TRUE)
sea <- paste(colnames(A)[pairs[, 1]], colnames(A)[pairs[, 2]])
sea <- sea %in% c(paste(crossings[, 1], crossings[, 2]),
                  paste(crossings[, 2], crossings[, 1]))
lines <- data.frame(
  x = places$column[pairs[, 1]], y = places$row[pairs[, 1]],
  xend = places$column[pairs[, 2]], yend = places$row[pairs[, 2]],
  sea = sea)
paint <- rep("#cfdfe0", 33)
paint[places$province %in% next_door] <- "#c98a3d"
paint[ck] <- "#161c26"
ggplot(places, aes(column, row)) +
  geom_tile(fill = paint, width = 0.72, height = 0.72) +
  geom_segment(aes(x = x, y = y, xend = xend, yend = yend,
                   linetype = sea), lines,
               linewidth = 0.8, colour = "#161c26") +
  geom_text(data = isles, aes(label = name)) +
  scale_linetype_manual(values = c("solid", "22"),
                        guide = "none") +
  scale_y_reverse() +
  coord_fixed(clip = "off") +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
# covariance of the neighbour part, one connected block at a time
spatial_cov <- function(A) {
  n <- nrow(A)
  block <- seq_len(n)
  for (step in seq_len(n)) block <- sapply(seq_len(n), function(i)
    min(block[c(i, which(A[i, ] == 1))]))
  S <- diag(n) # a province alone in its block stays at 1
  for (b in unique(block)) {
    i <- which(block == b)
    if (length(i) == 1) next
    e <- eigen(diag(rowSums(A[i, i])) - A[i, i], symmetric = TRUE)
    r <- seq_len(length(i) - 1)
    V <- e$vectors[, r] %*% (t(e$vectors[, r]) / e$values[r])
    S[i, i] <- V / exp(mean(log(diag(V)))) # common scale
  }
  S
}
# the shape of our belief for one mixing share
shape <- function(A, share) {
  K <- share * spatial_cov(A) + (1 - share) * diag(nrow(A))
  e <- eigen(K, symmetric = TRUE)
  list(share = share, U = e$vectors, d = pmax(e$values, 0))
}
taus <- seq(0.02, 2, 0.02) # spreads of usual levels to try
# how believable is each spread and share, given readings z
weigh <- function(z, v, shapes) {
  logp <- sapply(shapes, function(s) {
    u2 <- drop(crossprod(s$U, z))^2
    total <- outer(s$d, taus^2) + v
    -0.5 * colSums(log(total) + u2 / total)
  }) + dnorm(taus, 0, 1, log = TRUE)
  p <- exp(logp - max(logp))
  p / sum(p) # one row a spread, one column a share
}
# posterior of each province's usual level, from one map z
read_map <- function(z, v, p, shapes, line = log2(1.5)) {
  mean <- square <- above <- 0
  for (j in seq_along(shapes)) {
    s <- shapes[[j]]
    keep <- outer(s$d, taus^2)
    keep <- keep / (keep + v)
    m <- s$U %*% (keep * drop(crossprod(s$U, z)))
    va <- s$U^2 %*% (keep * v)
    mean <- mean + m %*% p[, j]
    square <- square + (va + m^2) %*% p[, j]
    above <- above +
      pnorm((m - line) / sqrt(va + 1e-12)) %*% p[, j]
  }
  data.frame(mean = drop(mean), sd = drop(sqrt(square - mean^2)),
             above = drop(above))
}
```

``` r
only <- list(shape(A, 1)) # neighbours and nothing else
p_next <- weigh(usual, jump2 / 6, only)
tau_next <- sum(p_next * taus)
# the constant that puts the neighbour part on a common scale
e <- eigen(diag(rowSums(A)) - A, symmetric = TRUE)
V <- e$vectors[, 1:32] %*% (t(e$vectors[, 1:32]) / e$values[1:32])
common <- exp(mean(log(diag(V))))
m <- sum(A[ck, ])
near <- tau_next / sqrt(common * m) # doubt about "their average"
mine <- near^2 / (near^2 + jump2)
theirs <- mean(now[next_door])
c(doubt = near, weight_own = mine, their_average = theirs,
  one_step = 2^(mine * now[[ck]] + (1 - mine) * theirs))
```

            doubt    weight_own their_average      one_step 
        0.5034944     0.3001657     1.3527911     2.8961589 

``` r
guess <- now
for (turn in 1:100) {
  before <- guess
  for (i in 1:33) {
    d2 <- tau_next^2 / (common * sum(A[i, ]))
    w <- d2 / (d2 + jump2)
    guess[i] <- w * now[i] + (1 - w) * mean(guess[A[i, ] == 1])
  }
  if (max(abs(guess - before)) < 0.005) break
}
# the same in one stroke, by solving all 33 sums together
Q <- diag(rowSums(A)) - A
exact <- solve(common * Q / tau_next^2 + diag(33) / jump2,
               now / jump2)
c(rounds = turn, repeated = 2^guess[[ck]],
  solved = 2^exact[[ck]])
```

      rounds repeated   solved 
    7.000000 2.353680 2.352839 

{{% /lectures/code %}}

## Both lenders, one share

We need not choose. Split a province's usual level into a part shared with its
neighbours and a part of its own. The **mixing share** says how much of
the differences between provinces is of the first kind. At 0 we borrow only from
the country, at 1 only from next door.

This is the model of Besag, York and Mollié,[^2] in its later form with one
such share.[^3] We let 2015 to 2022 choose the share.

The share comes out at 0.71, with a 95% **credible interval** from
0.18 to 0.97. A credible interval holds the
unknown with that probability, given the model. This one covers most of the
dial: 33 provinces say little about the share.

<figure id="fig-two">
<img src="figures/fig-two-1.svg" alt="The map of 33 squares again, now much paler than the reported one. Central Kalimantan has fallen from 3.9 to 2.1 times the typical province and Bali from 3.2 to 1.6." loading="lazy">
<figcaption>Figure 4: The same year after borrowing from both lenders: our belief about each usual level, as times the typical province.</figcaption>
</figure>

For Central Kalimantan the borrowed map says 2.1 times the
typical province, with a 95% credible interval from 1.1 to
4.2. Beside <a href="#fig-map" class="quarto-xref">Figure 1</a>, the whole of <a href="#fig-two" class="quarto-xref">Figure 4</a> is paler. A paler map is
not more right for being paler, so it needs a test.

{{% lectures/deeper %}}
The model, and the sums behind the maps
<!--slot-->

For province <span class="lc-nowrap">\(i\),</span> with \(y_i\) the reading in doublings,

$$y_i = \theta_i + e_i$$

$$\theta_i = \tau \left( \sqrt{\rho} \, u_i + \sqrt{1 - \rho} \, v_i \right)$$

The jumps \(e_i\) are independent and normal with size <span class="lc-nowrap">\(s\).</span> The \(v_i\) are
independent standard normals. The \(u_i\) follow the **intrinsic conditional
autoregression**: given the others, \(u_i\) is normal around the average of its
\(m_i\) neighbours, with variance <span class="lc-nowrap">\(1 / (c \, m_i)\).</span> The constant
\(c = 1.50\) is chosen so that the geometric mean of the variances of
the \(u_i\) is 1. Then \(\tau\) and \(\rho\) mean nearly the same on any
map, as Riebler and others propose. The levels are measured from the typical province, so no
intercept is needed.

Priors: \(\tau\) half-normal with size 1 doubling, \(\rho\) flat between 0 and 1. The
jump size \(s\) is held fixed at its estimate, which leaves out its doubt.

For a given \(\tau\) and \(\rho\) the posterior is normal. With \(K\) the
covariance of the <span class="lc-nowrap">\(\theta_i\),</span>

$$H = K (K + s^2 I)^{-1}$$

$$\text{mean} = H y$$

$$\text{covariance} = K - H K$$

With only two unknowns left, a [grid](/lectures/bayesian-statistics/computation/) over them
is enough, and there is no sampling error. Six-year averages inform the grid,
with noise <span class="lc-nowrap">\(s^2 / 6\).</span> That posterior then serves as the prior for the map of
2023, as in [One Patient at a Time](/lectures/bayesian-statistics/updating/).

The repeated step of the walkthrough and the direct solution agree to within
0.004 doublings. Drawing each \(\theta_i\) from its
conditional curve instead of taking the middle gives the **Gibbs sampler**, the
method of the 1991 paper. That paper also suggests a middle-value version of the
neighbour rule where sharp borders are expected.

A map in separate pieces needs care: each block is scaled by itself, and a
province with no neighbour gets an ordinary effect of its own.[^4]

**The typical miss** in the tables is the square root of the average squared
miss in doublings, turned back into a factor. In the seven tries, each pair
takes its two sizes and the share from the other six years, some of them later
years.

**For a report.** "Provincial levels of reported dengue in 2023 were smoothed
with a Besag, York and Mollié model (scaled, one mixing share; neighbours:
touching tiles and three sea crossings), with the year-to-year standard
deviation and the priors for spread and share taken from 2015 to 2022. Central
Kalimantan: 2.1 times the typical (geometric mean) rate (95%
credible
interval 1.1 to 4.2)."

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
shares <- seq(0.025, 0.975, 0.05)
mixed <- lapply(shares, shape, A = A)
p <- weigh(usual, jump2 / 6, mixed)
share <- sum(colSums(p) * shares)
range95 <- function(prob, at) {
  total <- cumsum(prob)
  c(at[which(total >= 0.025)[1]], at[which(total >= 0.975)[1]])
}
share_ci <- range95(colSums(p), shares)
tau_hat <- sum(rowSums(p) * taus)
c(share = share, low = share_ci[1], high = share_ci[2],
  spread = tau_hat)
```

        share       low      high    spread 
    0.7080423 0.1750000 0.9750000 0.8674706 

``` r
map <- read_map(now, jump2, p, mixed)
ci <- 2^(map$mean[ck] + c(-1.96, 1.96) * map$sd[ck])
c(ck = 2^map$mean[ck], low = ci[1], high = ci[2])
```

          ck      low     high 
    2.099782 1.056685 4.172562 

``` r
squares(cbind(places, v = map$mean))
```

{{% /lectures/code %}}

## Hide a year and let them guess

A borrowed map of 2023 claims to know each province's usual level, so it should
be able to guess 2024, which we have not used. We add one rival, which is each
province's own average over 2015 to 2023, also shrunk.

{{% lectures/table id="tbl-test" %}}

<div class="table-scroll">

| Guess                   | For 2024 | Seven tries |
|:------------------------|---------:|------------:|
| No map: all typical     |     1.79 |        1.97 |
| The raw map             |     1.79 |        1.90 |
| Borrow from the country |     1.62 |        1.74 |
| Borrow from next door   |     1.71 |        1.79 |
| Borrow from both        |     1.67 |        1.77 |
| Own earlier years       |     1.46 |        1.73 |

</div>

<!--slot-->
Table 1: Typical miss, as a factor, too high or too low. Smaller is better.
{{% /lectures/table %}}

In <a href="#tbl-test" class="quarto-xref">Table 1</a> a miss of 1.62 means that a typical guess
was off by that factor. The last column repeats this with seven pairs of years.

The raw map did little better than no map. Borrowing helped, and next door added
nothing, since the mixed map beat the country alone in
3 tries of 7 and lost in the other
4. A province's own history won
clearly for 2024, though over seven tries its lead is small.

{{% lectures/takeaway %}}

Guessing 2024, borrowing from the whole country missed by a typical factor of
1.62 and from next door by
1.71. A province's own past did better than both,
at 1.46.

{{% /lectures/takeaway %}}

Stan can do all these sums in one go.

{{% lectures/deeper %}}
The same model in Stan
<!--slot-->

[Stan](/lectures/bayesian-statistics/computation/) can learn the jump size, the spread and
the share together, from all six years of 2015 to 2022 at once. The program
says what the formulas say, and draws the unknown levels through independent
standard normals.

Stan puts the jump at 0.77 doublings, where our
arithmetic said 0.77. The spread is 0.86
against 0.87 on the grid, and the share
0.67 against 0.71. The share's 95% interval,
0.13 to 0.98, is as wide
here. Morris and others set out this model in Stan.[^5] In `brms` it is a
`car()` term of type `"bym2"`.

{{% lectures/code %}}

``` r
suppressPackageStartupMessages(library(rstan))
program <- "
data {
  int n;                   // provinces
  int obs;                 // province-years
  array[obs] int place;
  vector[obs] y;           // readings in doublings
  matrix[n, n] U;          // eigenvectors and eigenvalues
  vector[n] d;             // of the neighbour part
}
parameters {
  real mu;
  real<lower=0> tau;
  real<lower=0, upper=1> rho;
  real<lower=0> s;
  vector[n] z;
}
transformed parameters {
  vector[n] theta = mu +
    tau * (U * (sqrt(rho * d + 1 - rho) .* z));
}
model {
  mu ~ normal(0, 1);
  tau ~ normal(0, 1);
  s ~ normal(0, 1);
  z ~ std_normal();
  y ~ normal(theta[place], s);
}
"
part <- eigen(spatial_cov(A), symmetric = TRUE)
model <- stan_model(model_code = program)
fit <- sampling(model, chains = 4, iter = 2000, cores = 1,
  seed = 13, refresh = 0, data = list(
    n = 33, obs = length(past), place = c(row(past)),
    y = c(past), U = part$vectors, d = pmax(part$values, 0)))
draws <- summary(fit, pars = c("tau", "rho", "s"))$summary
round(draws[, c("mean", "2.5%", "97.5%", "n_eff", "Rhat")], 2)
```

        mean 2.5% 97.5%   n_eff Rhat
    tau 0.86 0.59  1.24 1305.28    1
    rho 0.67 0.13  0.98 1295.49    1
    s   0.77 0.70  0.86 4343.24    1

``` r
get_num_divergent(fit)
```

    [1] 0

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
alone <- list(shape(A, 0)) # the country and nothing else
# typical miss, as a factor, of guesses for year t + 1
score <- function(t, A, mixed, only) {
  past <- level[, -c(t, t + 1)] # learn from the other years
  v <- mean(apply(past, 1, var))
  usual <- rowMeans(past)
  map_of <- function(shapes, z = level[, t], noise = v) {
    p <- weigh(usual, v / ncol(past), shapes)
    read_map(z, noise, p, shapes)$mean
  }
  own <- rowMeans(level[, 1:t, drop = FALSE])
  guesses <- list(
    typical = 0, raw = level[, t], country = map_of(alone),
    neighbours = map_of(only), both = map_of(mixed),
    history = map_of(alone, own, v / t))
  sapply(guesses, function(g) sqrt(mean((g - level[, t + 1])^2)))
}
tries <- sapply(1:7, score, A = A, mixed = mixed, only = only)
colnames(tries) <- paste(years[1:7], years[2:8], sep = "-")
round(2^tries, 2)
```

               2015-2017 2017-2018 2018-2019 2019-2021 2021-2022 2022-2023
    typical         2.22      2.06      1.72      2.26      1.90      1.94
    raw             1.89      2.20      1.87      1.86      1.71      2.04
    country         1.80      1.90      1.58      1.97      1.54      1.84
    neighbours      1.78      1.91      1.65      1.97      1.62      1.92
    both            1.77      1.90      1.62      1.97      1.59      1.91
    history         1.80      1.98      1.57      2.10      1.47      1.83
               2023-2024
    typical         1.79
    raw             1.79
    country         1.62
    neighbours      1.71
    both            1.67
    history         1.46

{{% lectures/then %}}
The same model in Stan
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the neighbours do know

The test does not make next door worthless. We can hide one province in a year
and guess it from the others of the **same** year.

The average of the neighbours came closer than the average of everybody in
7 years of 8, though not
by much: a typical miss of 1.99 against
2.06.

The reason is that neighbours jump together. When a province is above its own
average, its neighbours tend to be too (a correlation of
0.22, against
−0.04 for other pairs). So next door knows
about **this year's wave**, and little about other years. Our model assumes that
each province jumps by itself, and can take a shared wave for a property of the
place.

{{% lectures/deeper %}}
Would the method have found neighbours that mattered?
<!--slot-->

We also need to know whether the method would have found neighbourliness had it
been there, so we **simulate** two countries on our map. In the smooth one the
true levels rise steadily from west to east. In the patchwork one the same levels are dealt out at random. Each
gets one noisy year, 300 times over.

{{% lectures/table id="tbl-sim" %}}

<div class="table-scroll">

| Borrowing from | Smooth truth | Patchwork |
|:---------------|-------------:|----------:|
| The raw map    |         1.69 |      1.69 |
| Country        |         1.46 |      1.46 |
| Next door      |         1.23 |      1.54 |
| Both           |         1.25 |      1.48 |

</div>

<!--slot-->
Table 2: Typical miss from the true level, as a factor, in two simulated countries.
{{% /lectures/table %}}

In the smooth country, next door wins clearly; in the patchwork it does worse
(<a href="#tbl-sim" class="quarto-xref">Table 2</a>). The mixed model comes close to the better of the two both times,
without being told which country it is in.

{{% lectures/code %}}

``` r
set.seed(13)
slope <- places$column - mean(places$column)
slope <- slope / sd(slope) * spread # same spread as dengue
one_country <- function(truth) {
  z <- truth + rnorm(33, 0, jump)
  z <- z - mean(z)
  found <- sapply(list(country = alone, neighbours = only,
                       both = mixed), function(shapes) {
    read_map(z, jump2, weigh(z, jump2, shapes), shapes)$mean
  })
  colMeans((cbind(raw = z, found) - truth)^2)
}
smooth <- rowMeans(replicate(300, one_country(slope)))
patchy <- rowMeans(replicate(300, one_country(sample(slope))))
sim <- 2^sqrt(cbind(smooth, patchy))
round(sim, 2)
```

               smooth patchy
    raw          1.69   1.69
    country      1.46   1.46
    neighbours   1.23   1.54
    both         1.25   1.48

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
hidden <- sapply(seq_along(years), function(t) {
  z <- level[, t]
  c(everybody = sqrt(mean((sapply(1:33, function(i)
      mean(z[-i])) - z)^2)),
    neighbours = sqrt(mean((sapply(1:33, function(i)
      mean(z[A[i, ] == 1])) - z)^2)))
})
round(2^rowMeans(hidden), 2)
```

     everybody neighbours 
          2.06       1.99 

``` r
# do neighbours jump together? correlate departures over years
together <- cor(t(level - rowMeans(level)))
pair <- upper.tri(together)
c(neighbours = mean(together[pair & A == 1]),
  others = mean(together[pair & A == 0]))
```

     neighbours      others 
     0.21599079 -0.04227464 

{{% lectures/then %}}
Would the method have found neighbours that mattered?
{{% /lectures/then %}}
{{% /lectures/code %}}

## We drew the neighbourhood ourselves

Somebody else could have drawn it differently. So we try four other rules.

{{% lectures/table id="tbl-choices" %}}

<div class="table-scroll">

| Neighbours              | Central Kalimantan | Miss, 2024 |
|:------------------------|-------------------:|-----------:|
| Squares touch, plus sea |                2.1 |       1.67 |
| No sea crossings        |                1.6 |       1.61 |
| Sides only, plus sea    |                1.9 |       1.62 |
| Same island group       |                1.9 |       1.61 |
| Four nearest squares    |                2.3 |       1.69 |

</div>

<!--slot-->
Table 3: The borrowed map under five rules for who is next door.
{{% /lectures/table %}}

Central Kalimantan runs from 1.6 to
2.3 times the typical rate, and
South Kalimantan from 1.0 to
1.5. No rule does clearly better over seven tries than
borrowing from the country alone.

{{% lectures/code %}}

``` r
square_gap <- as.matrix(dist(places[c("column", "row")]))
four <- t(sapply(1:33, function(i) {
  as.numeric(1:33 %in% order(square_gap[i, ])[2:5])
}))
sides <- (square_gap == 1) * 1
dimnames(sides) <- dimnames(A)
sides[rbind(crossings, crossings[, 2:1])] <- 1
island <- outer(places$island, places$island, "==") - diag(33)
rules <- list(A, touch, sides, island, pmax(four, t(four)))
rules <- lapply(rules, `dimnames<-`, dimnames(A))
tried <- sapply(rules, function(R) {
  mixed_r <- lapply(shares, shape, A = R)
  p_r <- weigh(usual, jump2 / 6, mixed_r)
  est <- read_map(now, jump2, p_r, mixed_r)$mean
  miss <- sapply(1:7, function(t) {
    score(t, R, mixed_r, list(shape(R, 1)))["both"]
  })
  c(ck = 2^est[ck], miss = 2^sqrt(mean((est - later)^2)),
    seven = 2^mean(miss), move = max(abs(est - map$mean)),
    who = which.max(abs(est - map$mean)), est = 2^est)
})
rownames(tried)[1:2] <- c("ck", "miss")
round(tried[1:4, ], 2)
```

          [,1] [,2] [,3] [,4] [,5]
    ck    2.10 1.62 1.92 1.88 2.26
    miss  1.67 1.61 1.62 1.61 1.69
    seven 1.77 1.74 1.75 1.74 1.78
    move  0.00 0.40 0.48 0.32 0.20

{{% /lectures/code %}}

## A paler map can hide a fire

Now look at Bali. In 2023 it stood at 3.2. The borrowed map
said 1.6, and in 2024 it
reported 3.7. Bali had been above the typical province in
6 of the 7 complete years up to 2023, and
a one-year map cannot know that. West Kalimantan went the other way, from
3.8 to 0.6.

Ranking the squares would hide cases like these two. We ask instead how probable
it is that a province's usual level lies above a line that matters, and we draw
that line at 1.5 times the typical rate.

{{% lectures/table id="tbl-above" %}}

<div class="table-scroll">

| Province           | Borrowed | Chance above | 2024 |
|:-------------------|---------:|-------------:|-----:|
| Central Kalimantan |      2.1 |           83 |  1.7 |
| West Kalimantan    |      2.0 |           79 |  0.6 |
| Bali               |      1.6 |           57 |  3.7 |
| East Kalimantan    |      1.9 |           76 |  2.7 |
| North Sulawesi     |      1.5 |           50 |  2.1 |

</div>

<!--slot-->
Table 4: The five reddest squares of 2023: the chance, in 100, that the usual level is above 1.5 times the typical province.
{{% /lectures/table %}}

<a href="#tbl-above" class="quarto-xref">Table 4</a> keeps Bali in view, since its chance is
57 in 100 although its best
guess is pulled far down. A simulation study of disease maps found this kind of
model cautious. It seldom raises a false alarm, but it can miss or flatten a
real excess, and the study advised reading such probabilities too.[^6]

These are also **reported** cases, so a red square may have more dengue or may
only find and report more of it. Neighbours that look alike show no cause
either, since weather, travel or shared habits of reporting would draw the same
picture.

{{% lectures/code %}}

``` r
top <- order(now, decreasing = TRUE)[1:5]
data.frame(province = places$province[top],
           map_2023 = round(2^now[top], 1),
           borrowed = round(2^map$mean[top], 1),
           above = round(map$above[top], 2),
           in_2024 = round(2^later[top], 1), row.names = NULL)
```

                province map_2023 borrowed above in_2024
    1 Central Kalimantan      3.9      2.1  0.83     1.7
    2    West Kalimantan      3.8      2.0  0.79     0.6
    3               Bali      3.2      1.6  0.57     3.7
    4    East Kalimantan      2.9      1.9  0.76     2.7
    5     North Sulawesi      2.1      1.5  0.50     2.1

{{% /lectures/code %}}

## Back to the red square

For 2024, Central Kalimantan reported 1.7 times the typical
rate, which is one province in one year and settles little.

You tell the doctor that the figure for 2023 is real as a report. As a guide to
the province, keep a little over half of its distance from typical, counted in
doublings. That gives about 2.1 times the typical rate, and
anything from 1.1 to 4.2 is credible. The neighbours
suggest that part of the red was a wave across Kalimantan. Before the team goes
anywhere, look at the province's own past, and send nobody on the strength of
one red square.

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0), with province
    populations of 2016 from the World Bank (CC BY 4.0), the same for every
    year. Provinces split since then are added together again.

[^2]: Besag, J., York, J., & Mollié, A. (1991). Bayesian image restoration,
    with two applications in spatial statistics. *Annals of the Institute of
    Statistical Mathematics*, 43(1), 1-20.
    <https://doi.org/10.1007/BF00116466>

[^3]: Riebler, A., Sørbye, S. H., Simpson, D., & Rue, H. (2016). An
    intuitive Bayesian spatial model for disease mapping that accounts for
    scaling. *Statistical Methods in Medical Research*, 25(4), 1145-1165.
    <https://doi.org/10.1177/0962280216660421>

[^4]: Freni-Sterrantino, A., Ventrucci, M., & Rue, H. (2018). A note on
    intrinsic conditional autoregressive models for disconnected graphs.
    *Spatial and Spatio-temporal Epidemiology*, 26, 25-34.
    <https://doi.org/10.1016/j.sste.2018.04.002>

[^5]: Morris, M., Wheeler-Martin, K., Simpson, D., Mooney, S. J., Gelman,
    A., & DiMaggio, C. (2019). Bayesian hierarchical spatial models:
    Implementing the Besag York Mollié model in Stan. *Spatial and
    Spatio-temporal Epidemiology*, 31, 100301.
    <https://doi.org/10.1016/j.sste.2019.100301>

[^6]: Richardson, S., Thomson, A., Best, N., & Elliott, P. (2004).
    Interpreting posterior relative risk estimates in disease-mapping studies.
    *Environmental Health Perspectives*, 112(9), 1016-1025.
    <https://doi.org/10.1289/ehp.6740>
