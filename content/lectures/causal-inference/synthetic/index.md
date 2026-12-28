---
title: The California That Never Was
description: >-
  California taxed cigarettes and no other state is quite like it. We build a
  comparison out of several states, see what it says sales would have been, and
  test how much one treated state can show.
date: 2022-07-02T00:00:00.000Z
weight: 100
tags:
  - causal-inference
  - study-design
  - r
math: true
aliases:
  - /lectures/causal/synthetic/
  - /lectures/causal/synthetic/slide/
params:
  kind: lecture
---


The town is talking about a tax on tobacco, and somebody has asked the director
what the clinic thinks of it. The director runs [the heart clinic](/lectures/causal-inference/question/),
where you look after the numbers, and likes to know what a thing did before
speaking for it. The district's health officer brings a case from California.

In November 1988 California's voters passed Proposition 99. From January 1989 it
put another 25 cents of tax on a pack of cigarettes, and part of the money paid
for campaigns against smoking.[^1] "Did California's law cut the sale of
cigarettes?" asks the director.

We have real figures: the packs of cigarettes sold per head in each state and
year from 1970 to 2000, worked out from the tax collected.[^2] They count
what was **sold** in a state, which differs from what its people smoked, since
some buy across a border.

The director is asking about a world we cannot visit, which is what California
would have sold from 1989 without the law. This is the **counterfactual**
([What If We Did?](/lectures/causal-inference/question/)).

{{% lectures/code %}}

``` r
tobacco <- read.csv("../../data/tobacco.csv")
tobacco <- tobacco[tobacco$year <= 2000, ]
# one row a year, one column a state
by_state <- function(x) {
  tapply(x, list(tobacco$year, tobacco$state), mean)
}
sales <- by_state(tobacco$packs) # packs sold per head
tax <- by_state(tobacco$tax)     # state tax on a pack, US dollars
before <- as.character(1970:1988)
after <- as.character(1989:2000)
california <- sales[, "California"]
round(tax[c("1988", "1989", "1998", "1999"), "California"], 2)
```

    1988 1989 1998 1999 
    0.10 0.35 0.37 0.87 

``` r
round(california[c("1976", "1988", "2000")], 1)
```

     1976  1988  2000 
    128.0  90.1  41.6 

{{% /lectures/code %}}

## California was already on its way down

California sold 90 packs a head in 1988 and
42 in 2000. But it had sold
128 in 1976, so sales were falling long before anybody
voted, and before with after cannot answer the director.

We could also set California beside states that passed no such law. A state that
did something like California cannot show what happens without it, so some have
to go. Massachusetts, Arizona, Oregon and Florida began tobacco control
programmes of their own.[^3] Seven more raised their tax by 50 cents a pack
or more between 1988 and 2000.

Those seven are Alaska, Hawaii, Maryland, Michigan, New Jersey, New York and Washington. We also leave out the District of Columbia,
following Abadie and colleagues, who studied this law and give no reason for
it. Its tax rose by 48 cents,
just short of the line. That leaves 38 states, called the
**donor pool**.

<figure id="fig-states">
<img src="figures/fig-states-1.svg" alt="Lines of packs sold per head from 1970 to 2000, one grey line for each of 38 states. California, dark, starts near 123 in the middle of the crowd and falls to 42, at the very bottom. The dashed average of the states starts at 120 and ends near 92." loading="lazy">
<figcaption>Figure 1: California against the states of the donor pool. It started close to their average and drifted below it long before 1989. A few states run off the top.</figcaption>
</figure>

In <a href="#fig-states" class="quarto-xref">Figure 1</a> California slides away from their average: in 1970 it sold
3 packs a head more, in 1988
24 fewer. Difference-in-differences
needs the two to keep step without the law (**parallel trends**), and they were
not keeping step before it.

Nor does any one state fit. The nearest over 1970 to 1988 is
Montana, which misses California by
4.5 packs in a typical year. No single state will do, so we
make a California out of several.

{{% lectures/code %}}

``` r
programmes <- c("Massachusetts", "Arizona", "Oregon", "Florida")
rise <- tax["2000", ] - tax["1988", ]
# 50 cents or more; 0.499 guards against rounding in the computer
taxed <- setdiff(names(rise)[rise > 0.499],
                 c("California", programmes))
taxed
```

    [1] "Alaska"     "Hawaii"     "Maryland"   "Michigan"   "New Jersey"
    [6] "New York"   "Washington"

``` r
round(rise[["District of Columbia"]], 2)
```

    [1] 0.48

``` r
left_out <- c(programmes, taxed, "District of Columbia")
donors <- setdiff(colnames(sales), c("California", left_out))
length(donors)
```

    [1] 38

``` r
# the typical miss: square each year's gap, average, take the root
miss <- function(g) sqrt(mean(g^2))
average <- rowMeans(sales[, donors])
round((california - average)[c("1970", "1988", "2000")], 1)
```

     1970  1988  2000 
      2.9 -23.7 -50.5 

``` r
alone <- sapply(donors,
  function(s) miss(sales[before, s] - california[before]))
round(head(sort(alone), 3), 1)
```

          Montana         Idaho West Virginia 
              4.5           6.3           7.8 

``` r
# difference-in-differences against the average of the donors
did <- mean((california - average)[after]) -
  mean((california - average)[before])
did
```

    [1] -27.3739

``` r
library(ggplot2)
year <- as.numeric(rownames(sales))
crowd <- data.frame(year = rep(year, length(donors)),
  state = rep(donors, each = length(year)),
  packs = c(sales[, donors]))
two <- data.frame(year = year, california, average)
ggplot(two, aes(year)) +
  geom_line(data = crowd, aes(y = packs, group = state),
            colour = "grey78") +
  geom_vline(xintercept = 1988.5, colour = "grey40") +
  geom_line(aes(y = average), colour = teal, linewidth = 1.1,
            linetype = "42") +
  geom_line(aes(y = california), colour = brown, linewidth = 1.4) +
  annotate("text", x = 2000, y = c(215, 196), hjust = 1,
           colour = c(teal, brown),
           label = c("their average (dashed)",
                     "California (solid)")) +
  coord_cartesian(ylim = c(35, 220)) +
  labs(x = NULL, y = "Packs sold per head")
```

{{% /lectures/code %}}

## Mix a California

A painter asked to match a wall rarely finds that colour on the shelf, so mixes
some of one tin with more of another. Paint can be poured into the mix, but it
cannot be taken out again.

Our wall is California's sales up to 1988, and our tins are the donors. Each
donor gets a **share**, which is zero or more, and all the shares add to one. In
[Nobody to Compare With](/lectures/causal-inference/overlap/) we likewise chose weights
so that one group of patients looked like another.

Two tins are enough to try by hand. Utah sold far less than California, and
Nevada, next door, far more.

{{% lectures/walkthrough id="1" %}}
How much Utah and how much Nevada make a California?
<!--slot-->

1.  In 1988 California sold 90.1 packs a head, Utah
    55.0 and Nevada 141.9. The share of Utah that
    hits California is how far Nevada is above California, out of how far it
    is above Utah.

    (141.9 − 90.1) / (141.9 −
    55.0) = 0.60

2.  Try that mix in 1970, when California sold 123.0.

    0.60 × 65.5 + 0.40 ×
    189.5 = 115.1

3.  One share cannot be right in every year. The one that keeps the squares
    of the three misses smallest is 0.56 of Utah. It gives
    120.1, 120.1 and 93.2 in 1970, 1980 and 1988, where California
    sold 123.0, 120.2 and 90.1.

{{% lectures/result %}}

56 parts Utah to 44 parts Nevada comes
near, and still misses 1988 by 3.1 packs.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$s = \frac{\sum (N - C)(N - U)}{\sum (N - U)^2}$$

<span class="lc-nowrap">\(C\),</span> \(U\) and \(N\) are the packs sold in California, Utah and Nevada, and
the sum runs over the years used. \(s\) is Utah's share.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
three <- c("1970", "1980", "1988")
C <- california[three]
U <- sales[three, "Utah"]
N <- sales[three, "Nevada"]
rbind(C, U, N)
```

       1970  1980  1988
    C 123.0 120.2  90.1
    U  65.5  74.8  55.0
    N 189.5 177.7 141.9

``` r
# the share of Utah that is exactly right in 1988
exact <- (N[["1988"]] - C[["1988"]]) / (N[["1988"]] - U[["1988"]])
# one share for three years: smallest sum of squared misses
share <- sum((N - C) * (N - U)) / sum((N - U)^2)
c(exact_1988 = exact, three_years = share)
```

     exact_1988 three_years 
      0.5960875   0.5568731 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

More states can do better. With all 38 and all 19 years there
is no sum to do by hand, so a computer searches for the shares with the smallest squared misses from
1970 to 1988.

{{% lectures/table %}}
<div class="table-scroll">

| State         | Share | Packs, 1988 | Packs, 2000 |
|:--------------|------:|------------:|------------:|
| Utah          | 0.391 |        55.0 |        40.7 |
| Montana       | 0.227 |        87.1 |        75.5 |
| Nevada        | 0.207 |       141.9 |        93.2 |
| Connecticut   | 0.109 |       104.8 |        71.4 |
| New Hampshire | 0.043 |       180.4 |       147.3 |
| Colorado      | 0.024 |        94.6 |        73.0 |

</div>
<!--slot-->
The states that make up our California, with their shares and the packs sold per head.
{{% /lectures/table %}}

Only 6 of them get a share, and the other
32 get nothing. The mixture is called a
**synthetic control**. A mix always lies between its parts, so it cannot
invent sales beyond what its states really had. That guard is called **no
extrapolation**.

{{% lectures/deeper %}}
The shares in symbols, found two ways
<!--slot-->

Write \(Y_t\) for California's sales in year \(t\) and \(X_{jt}\) for those of
donor <span class="lc-nowrap">\(j\).</span> We choose shares \(w_j\) to make this as small as possible:

$$\sum_{t=1970}^{1988} \Big( Y_t - \sum_j w_j X_{jt} \Big)^2$$

with every \(w_j \ge 0\) and <span class="lc-nowrap">\(\sum_j w_j = 1\).</span> This is a **quadratic
programme**. With more states than years the solver needs a tiny nudge to the
diagonal, which changes nothing we report.

A second way needs no solver. Start with equal shares. Find the two states such
that moving share from one to the other helps most, move as much as lowers the
miss, and repeat until no move helps.

After 13,621 small moves the two sets of shares differ by less than
0.0001 anywhere.

**Our recipe is simpler than the published one.** Abadie and colleagues matched
price, income, the share of young people, beer drinking and sales in 1975, 1980
and 1988, and let the data decide how much each counts. We match the sales of
all 19 years. They give Utah 0.334, Nevada 0.234, Montana 0.199, Colorado 0.164
and Connecticut 0.069. Four of those are large in ours too.

**Why the shares may not be negative.** Without that rule, 38
states can hit 19 years exactly in countless ways. Here is the one with the
smallest shares.

It misses nothing before 1989, holds 17 negative shares, and
puts the gap afterwards at 16.3 packs a year. A
perfect fit proves nothing here, because this mix was free to take paint out.

{{% lectures/code %}}

``` r
X <- sales[before, donors]
y <- california[before]
v <- rep(1 / length(donors), length(donors))
left <- y - drop(X %*% v) # what the mix still misses
for (step in 1:100000) {
  slope <- -drop(crossprod(X, left))
  to <- which.min(slope)
  from <- which(v > 0)[which.max(slope[v > 0])]
  if (slope[from] - slope[to] < 1e-8) break
  d <- X[, to] - X[, from]
  move <- min(v[from], sum(left * d) / sum(d^2))
  v[to] <- v[to] + move
  v[from] <- v[from] - move
  left <- left - move * d
}
c(moves = step, largest_difference = max(abs(v - w)))
```

                 moves largest_difference 
          1.362100e+04       3.003689e-06 

``` r
A <- rbind(X, 1) # 19 years, and "the shares add to one"
s <- svd(A)
free <- drop(s$v %*% (crossprod(s$u, c(y, 1)) / s$d))
g_free <- california - drop(sales[, donors] %*% free)
c(miss_before = miss(g_free[before]),
  negative_shares = sum(free < 0),
  gap_after = mean(g_free[after]))
```

        miss_before negative_shares       gap_after 
       1.128084e-12    1.700000e+01   -1.631755e+01 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(quadprog)
mix <- function(pool, target = "California", years = before) {
  X <- sales[years, pool]
  y <- sales[years, target]
  D <- crossprod(X)
  D <- D + diag(1e-8 * mean(diag(D)), length(pool)) # solvable
  w <- solve.QP(D, drop(crossprod(X, y)),
                cbind(1, diag(length(pool))),
                c(1, rep(0, length(pool))), meq = 1)$solution
  w <- pmax(w, 0)
  setNames(w / sum(w), pool)
}
build <- function(w) drop(sales[, names(w)] %*% w)
w <- mix(donors)
used <- names(sort(w[w > 0.001], decreasing = TRUE))
round(w[used], 3)
```

             Utah       Montana        Nevada   Connecticut New Hampshire 
            0.391         0.227         0.207         0.109         0.043 
         Colorado 
            0.024 

``` r
built <- build(w)
gap <- california - built
```

{{% lectures/then %}}
The shares in symbols, found two ways
{{% /lectures/then %}}
{{% /lectures/code %}}

## Close before, far apart after

<figure id="fig-synth">
<img src="figures/fig-synth-1.svg" alt="Two lines of packs sold per head, 1970 to 2000. Until 1988 California, solid, and the mixture, dashed, lie almost on each other, falling from about 125 to about 90. After 1989 California drops steeply to 42 while the mixture declines gently to 68." loading="lazy">
<figcaption>Figure 2: California and the mixture built to match it up to 1988. The two part company from 1989.</figcaption>
</figure>

In <a href="#fig-synth" class="quarto-xref">Figure 2</a> the mixture stays close to California for 19 years. Its typical
miss, the size of a usual year's error, is 1.7 packs a year, and the worst, in
1970, is
5.6. Then the lines part. The mixture is our
stand-in for the California without the law.

{{% lectures/walkthrough id="2" %}}
How many packs would California have sold in 2000?
<!--slot-->

1.  Take each state's sales in 2000, times its share.

    0.391 × 40.7 = 15.9<br>0.227 × 75.5 = 17.1<br>0.207 × 93.2 = 19.3<br>0.109 × 71.4 = 7.8<br>0.043 × 147.3 = 6.3<br>0.024 × 73.0 = 1.8

2.  Add them up. This is the sales of the California that never was.

    15.9 + 17.1 + 19.3 + 7.8 + 6.3 + 1.8 = 68.2

3.  Set the real one beside it.

    41.6 − 68.2 =
    −26.6

{{% lectures/result %}}

In 2000 California sold about 26.5 packs a head fewer
than its mixture. (The shares above are rounded. Unrounded, the mixture is
68.1.)

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The gap opened at 8 packs in 1989 and widened through
the 1990s.

{{% lectures/keynumber %}}
19
<!--slot-->

fewer packs sold per head a year, on average over 1989 to 2000, than in the
built California, about 24% fewer.

{{% /lectures/keynumber %}}

Abadie and colleagues, with their own file and a richer recipe, report about 26
packs a head fewer in 2000 and almost 20 a year on average, and ours come
close. One thing in the last two years is not the 1989 law: in 1999
California's tax jumped again, from
37 to
87 cents.

To read the gap as the law's work, we take for granted that without it the
mixture would have gone on matching, that the law did not change sales in those
states, and that nothing else struck California alone. A state next door could
break the second of these. If Californians drive to Nevada to buy, Nevada's
sales rise, and our mixture rises with them.[^4]

{{% lectures/deeper %}}
Why a mixture may work, tried on made-up states
<!--slot-->

Abadie and colleagues justify the method with a model in which each state
\(i\) feels common forces more or less strongly:

$$Y_{it} = \delta_t + \lambda_t \mu_i + e_{it}$$

\(\delta_t\) hits all states alike in year <span class="lc-nowrap">\(t\),</span> \(\lambda_t\) is a force that
changes over time, \(\mu_i\) is how strongly state \(i\) feels it, and
\(e_{it}\) is luck. Difference-in-differences asks \(\lambda_t\) to stand
still. A mixture whose shares give \(\mu\) the same value as California's
follows it even when \(\lambda_t\) moves. Many years before the law are needed,
so that shares cannot match by luck alone.

We can try this where the truth is known. The states below are **simulated**:
39 of them over 31 years, each with its own level and its own speed of decline.
Over the whole span some fall hardly at all and some by 75 packs. One state gets
a law in year 20 that truly takes away 15 packs a year.

Over 200 simulated countries, with the treated state declining faster than most
but within the range of the others, the mixture finds
−15.7 on average, close to the true −15.
Difference-in-differences finds −26.5, because it counts
the faster decline as the law's work.

With the treated state declining faster than **any** other, no shares can copy
it. The mixture says −33.4, badly wrong. It also
warns us: its typical miss before the law is
6.6 packs, against
1.5 in the first case. Look at the fit before you
read the gap.

{{% lectures/code %}}

``` r
made_up <- function(seed, speed) { # SIMULATED states
  set.seed(seed)
  t1 <- 1:19 # years before the law
  t2 <- 20:31
  level <- c(115, runif(38, 80, 160)) # state 1 gets the law
  fall <- c(speed, runif(38, 0, 50))
  common <- cumsum(rnorm(31, 0, 2))
  force <- seq(0, 1.5, length.out = 31)
  Y <- common + outer(rep(1, 31), level) - outer(force, fall) +
    matrix(rnorm(31 * 39, 0, 2), 31)
  Y[t2, 1] <- Y[t2, 1] - 15 # the true effect
  D <- crossprod(Y[t1, -1])
  D <- D + diag(1e-8 * mean(diag(D)), 38)
  w <- solve.QP(D, drop(crossprod(Y[t1, -1], Y[t1, 1])),
                cbind(1, diag(38)), c(1, rep(0, 38)),
                meq = 1)$solution
  g <- Y[, 1] - drop(Y[, -1] %*% w)
  d <- Y[, 1] - rowMeans(Y[, -1])
  c(mixture = mean(g[t2]), did = mean(d[t2]) - mean(d[t1]),
    miss = miss(g[t1]))
}
inside <- rowMeans(sapply(1:200, made_up, speed = 40))
outside <- rowMeans(sapply(1:200, made_up, speed = 70))
round(rbind(inside, outside), 1)
```

            mixture   did miss
    inside    -15.7 -26.5  1.5
    outside   -33.4 -49.7  6.6

{{% /lectures/code %}}
{{% /lectures/deeper %}}

A gap of 19 packs looks large, but we have nothing yet
to measure it against.

{{% lectures/code %}}

``` r
both <- data.frame(year = rep(year, 2),
  packs = c(california, built),
  line = rep(c("California", "mix"), each = length(year)))
ggplot(both, aes(year, packs, colour = line, linetype = line)) +
  geom_vline(xintercept = 1988.5, colour = "grey40") +
  geom_line(linewidth = 1.1) +
  annotate("text", x = c(2000, 1970), y = c(98, 52),
           hjust = c(1, 0), colour = c(teal, brown),
           label = c("mix (dashed)", "California (solid)")) +
  scale_colour_manual(values = c(brown, teal), guide = "none") +
  scale_linetype_manual(values = c("solid", "42"),
                        guide = "none") +
  coord_cartesian(ylim = c(35, 135)) +
  labs(x = NULL, y = "Packs sold per head")
```

{{% lectures/then %}}
Why a mixture may work, tried on made-up states
{{% /lectures/then %}}
{{% /lectures/code %}}

## Would any state show such a gap?

As with [California's drivers](/lectures/causal-inference/differences/), we run
**placebos**. We treat each donor in turn as if it had passed the law, build it
from the other donors and note its gap.

Some states cannot be built. New Hampshire sold more than every other donor,
so no mixture reaches it: before 1989 its own mixture misses by
59 packs a year. So we measure each state's
miss after 1988 against its miss before.

{{% lectures/walkthrough id="3" %}}
How unusual is California's gap, given how well it was fitted?
<!--slot-->

1.  Before 1989, California's typical miss was
    1.66 packs.

2.  From 1989 it was 20.53 packs.

3.  Divide the second by the first.

    20.53 / 1.66 =
    12.4

4.  Do the same for every donor and line all
    39 ratios up. California comes number 3.

{{% lectures/result %}}

Suppose that the law was useless and that California was a state drawn by lot
from these 39. The chance of a ratio this large would then be 3
in 39 (p = 0.08).

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{ratio} = \frac{\text{typical miss after}}{\text{typical miss before}}$$

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

The states ahead are Missouri and Virginia, both copied almost perfectly before
1989, so a modest gap afterwards makes a big ratio. After 1988
Missouri rose above its mixture and Virginia fell below its own.
With their recipe Abadie and colleagues found California's ratio the largest of
all. With ours it is near the top. <a href="#fig-placebo" class="quarto-xref">Figure 3</a> shows every run.

<figure id="fig-placebo">
<img src="figures/fig-placebo-1.svg" alt="Gap lines from 1970 to 2000 around zero, one grey line for each of 38 donor states and a dark one for California. Before 1989 most lines stay near zero and some stray far. From 1989 the dark line falls to about minus 27, near the bottom of the crowd, while grey lines fan out both up and down." loading="lazy">
<figcaption>Figure 3: Gaps between each state and its own mixture. California (dark) ends lower than almost all. New Hampshire, the highest seller, is mostly off the picture, and Utah, the lowest, is the line near -25 in the early years.</figcaption>
</figure>
{{% lectures/code %}}

``` r
others <- sapply(donors, function(s) {
  sales[, s] - build(mix(setdiff(donors, s), target = s))
}) # one column of gaps for each donor
ratio <- function(g) miss(g[after]) / miss(g[before])
ratios <- apply(others, 2, ratio)
round(c(California = ratio(gap),
        head(sort(ratios, decreasing = TRUE), 3)), 1)
```

    California   Missouri   Virginia      Texas 
          12.4       26.1       16.9        8.2 

``` r
rank <- 1 + sum(ratios >= ratio(gap))
rank
```

    [1] 3

``` r
poor <- which.max(apply(others[before, ], 2, miss))
round(miss(others[before, poor]), 1)
```

    [1] 58.6

``` r
fan <- data.frame(year = rep(year, length(donors)),
  state = rep(donors, each = length(year)), gap = c(others))
ggplot(data.frame(year, gap), aes(year, gap)) +
  geom_hline(yintercept = 0, linetype = "dotted") +
  geom_line(data = fan, aes(group = state), colour = "grey75") +
  geom_vline(xintercept = 1988.5, colour = "grey40") +
  geom_line(colour = brown, linewidth = 1.4) +
  annotate("text", x = 1970, y = -34, hjust = 0, colour = brown,
           label = "California (dark)") +
  coord_cartesian(ylim = c(-45, 45)) +
  labs(x = NULL, y = "Gap in packs per head")
```

{{% /lectures/code %}}

## Try to break it

The first test uses a false date. We pretend the law came in 1980, build the
mixture from 1970 to 1979 only, and watch the years up to 1988, when no such law
existed. The two lines should stay together.

<figure id="fig-fake">
<img src="figures/fig-fake-1.svg" alt="California, solid, and a mixture fitted to 1970 to 1979, dashed, from 1970 to 1988. They stay close until 1984. By 1988 California is about 9 packs below the mixture." loading="lazy">
<figcaption>Figure 4: A mixture built on the 1970s only. It holds for five more years and then California falls below it, before any new tax.</figcaption>
</figure>

They do not quite stay together (<a href="#fig-fake" class="quarto-xref">Figure 4</a>). Until 1984 the gap is small. By
1988 California is 9 packs below its mixture, with
no new state tax to explain it. So part of what came after 1989 may be a slide that
had already begun. These figures cannot say how much, or why.

The second test drops one state of the mixture at a time and builds it again.

The average gap stays between 17.9 and
20.5 packs. Without Nevada, the neighbour
we worried about, it is 19.0.

{{% lectures/deeper %}}
Other yardsticks, states put back, other recipes
<!--slot-->

**The test.** With \(J\) donors, the p-value is California's place among the
\(J + 1\) ratios divided by <span class="lc-nowrap">\(J + 1\).</span> The typical miss is the root of the mean
squared gap. We kept California out of the donors' mixtures, so that the
yardstick is made of untreated states only. Letting it in, as Abadie and
colleagues do, puts California in place
3 of 39.

**Other readings** of the same runs, none of them planned before the ratio:

- Counting only states whose sales fell, California's ratio takes place
  2 rather than 3.
- Among the 19 donors fitted nearly as well as California (mean
  squared miss at most twice its own),
  none fell as far on average.
- By the size of the average gap alone, fit ignored, California takes place
  4 of 39.

Picking the kindest of these after seeing them would be cheating. We report the
ratio, which Abadie and colleagues also used.

**States put back, and recipes changed.**

With every state allowed in, 75% of the
shares go to states that were left out, and the average gap shrinks to
15.3 packs. That is the reason for leaving them out.

Matching only the sales of 1975, 1980 and 1988 gives
21.1, with a worse fit over all 19 years
(4.0 packs).

The third recipe allows California to lie a constant distance, here
23 packs, below its mixture, as difference-in-differences does.
Its fit before is better (1.0 packs) and its gap
much smaller, 11.1. Ferman and Pinto analyse this
version, and show that where the plain mixture fits badly it can still do better
than difference-in-differences.[^5] It gives up the guard against
extrapolation. Choose the recipe before you see the gap, and say
which others you tried.

**A sentence for a report.** "Against a synthetic control of
38 states matched on sales from 1970 to 1988, California sold
19.5 fewer packs per head a year in 1989 to 2000
(ratio of root mean squared errors 12.4, place 3 of
39 in placebo runs, p =
0.08)."

{{% lectures/code %}}

``` r
# 1. every other state allowed in, those left out too
all50 <- mix(setdiff(colnames(sales), "California"))
g_all <- california - build(all50)
round(head(sort(all50, decreasing = TRUE), 5), 2)
```

           Oregon          Utah Massachusetts        Hawaii       Arizona 
             0.28          0.17          0.14          0.13          0.10 

``` r
# 2. match three years only
lags <- mix(donors, years = c("1975", "1980", "1988"))
g_lags <- california - build(lags)
# 3. let California sit a fixed distance from the mixture
X0 <- sweep(sales[before, donors], 2,
            colMeans(sales[before, donors]))
D <- crossprod(X0)
D <- D + diag(1e-8 * mean(diag(D)), length(donors))
u <- solve.QP(D, drop(crossprod(X0, california[before])),
              cbind(1, diag(length(donors))),
              c(1, rep(0, length(donors))), meq = 1)$solution
level <- california - drop(sales[, donors] %*% u)
shift <- mean(level[before])
g_shift <- level - shift
rbind(all_states = c(miss(g_all[before]), mean(g_all[after])),
      three_years = c(miss(g_lags[before]), mean(g_lags[after])),
      shifted = c(miss(g_shift[before]), mean(g_shift[after])))
```

                     [,1]      [,2]
    all_states  0.7099388 -15.29094
    three_years 3.9928748 -21.14954
    shifted     0.9552993 -11.08364

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
early <- as.character(1970:1979)
pretend <- as.character(1980:1988)
gap_early <- california - build(mix(donors, years = early))
round(gap_early[pretend], 1)
```

    1980 1981 1982 1983 1984 1985 1986 1987 1988 
    -0.9 -1.1 -0.5 -1.5  0.6 -3.7 -4.3 -8.9 -9.2 

``` r
upto <- year <= 1988
ggplot(data.frame(year, california, mix = california - gap_early)[
  upto, ], aes(year)) +
  geom_vline(xintercept = 1979.5, colour = "grey40") +
  geom_line(aes(y = mix), colour = teal, linewidth = 1.1,
            linetype = "42") +
  geom_line(aes(y = california), colour = brown, linewidth = 1.1) +
  annotate("text", x = c(1988, 1970), y = c(116, 96),
           hjust = c(1, 0), colour = c(teal, brown),
           label = c("mix (dashed)", "California (solid)")) +
  coord_cartesian(ylim = c(85, 135)) +
  labs(x = NULL, y = "Packs sold per head")
```

``` r
without <- sapply(used, function(s) {
  g <- california - build(mix(setdiff(donors, s)))
  c(miss_before = miss(g[before]), gap_after = mean(g[after]),
    gap_2000 = g[["2000"]])
})
round(t(without), 1)
```

                  miss_before gap_after gap_2000
    Utah                  2.4     -19.1    -25.4
    Montana               1.8     -17.9    -24.9
    Nevada                2.2     -19.0    -26.8
    Connecticut           1.8     -20.5    -28.4
    New Hampshire         1.7     -19.7    -26.6
    Colorado              1.7     -19.6    -26.7

{{% lectures/then %}}
Other yardsticks, states put back, other recipes
{{% /lectures/then %}}
{{% /lectures/code %}}

## A forecast that watches the neighbours

Think of a forecast made in 1988 that is allowed one kind of later news: what
happened in other states. A model learns from 1970 to 1988 how
California moved with them, then carries on. Its forecast is the
counterfactual.

The time series course treats such models, under
[a level that can wander](/lectures/time-series/state-space/) and
[interventions](/lectures/time-series/intervention/). Brodersen and colleagues
built a tool on them, CausalImpact, which also weighs up which series to
watch.[^6] Its attraction is an interval for each year.

A model that watches the four states with the largest shares puts California in
2000 at 18 packs below its forecast, with a
95% interval (a range of plausible values) from 16 to
20. Drop Connecticut from the four and it says
33, from
23 to 43. The two
intervals do not even overlap. Each one covers the doubt inside its own model
and none of the doubt about which states the model should watch.

{{% lectures/deeper %}}
The model in base R, and how much the choice matters
<!--slot-->

The sales \(Y_t\) are a level of California's own, plus shares of the watched
series <span class="lc-nowrap">\(x_t\),</span> plus luck:

$$Y_t = \mu_t + \beta' x_t + \varepsilon_t$$

$$\mu_t = \mu_{t-1} + \eta_t$$

This is a **local level model with regressors**. Taking the change from one
year to the next turns it into an ARIMA model of order (0, 1, 1) with the same
regressors, whose moving-average number \(\theta\) lies between −1 and 0. At
−1 the level never moves and we have an ordinary regression. At 0 the level is
a random walk and the yearly luck \(\varepsilon_t\) is gone.

We try every \(\theta\) in steps of 0.01 and keep the likeliest, because the
default search can stop at a lesser peak. For the four states it stops at
−0.47.

{{% lectures/table %}}
<div class="table-scroll">

| Watched           |     θ | Gap a year |   Gap in 2000 |
|:------------------|------:|-----------:|--------------:|
| Four states       | -1.00 |       11.7 | 18 (16 to 20) |
| Three states      |  0.00 |       23.1 | 33 (23 to 43) |
| Average of donors |  0.00 |       20.8 | 32 (18 to 46) |
| Utah and Nevada   |  0.00 |       22.9 | 34 (21 to 47) |

</div>
<!--slot-->
Packs below the forecast, with 95% intervals.
{{% /lectures/table %}}

With 19 years the level is hard to pin down: \(\theta\) ends up at one edge or
the other. The intervals also treat the fitted shares
\(\beta\) as known, so they are too narrow. The four states were picked because
the mixture picked them, using the same years. A Bayesian version such as
CausalImpact averages over choices of series and carries the doubt about
\(\beta\) into its interval, given its priors. It still assumes
that the watched series were not touched by the law, and that their tie to
California would have lasted.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
watch <- list(
  four = sales[, c("Utah", "Montana", "Nevada", "Connecticut")],
  three = sales[, c("Utah", "Montana", "Nevada")],
  average = cbind(average),
  two = sales[, c("Utah", "Nevada")])
# local level plus regression: try each theta, keep the likeliest
local_level <- function(Z) {
  thetas <- seq(-1, 0, by = 0.01)
  fits <- lapply(thetas, function(theta) {
    arima(california[before], order = c(0, 1, 1),
          xreg = Z[before, , drop = FALSE], method = "ML",
          fixed = c(theta, rep(NA, ncol(Z))),
          transform.pars = FALSE)
  })
  best <- which.max(sapply(fits, logLik))
  ahead <- predict(fits[[best]], length(after),
                   newxreg = Z[after, , drop = FALSE])
  g <- california[after] - as.numeric(ahead$pred)
  se <- as.numeric(ahead$se)[length(after)]
  c(theta = thetas[best], mean_gap = mean(g),
    gap_2000 = g[["2000"]],
    low = g[["2000"]] - 1.96 * se,
    high = g[["2000"]] + 1.96 * se)
}
models <- sapply(watch, local_level)
round(t(models), 2)
```

            theta mean_gap gap_2000    low   high
    four       -1   -11.69   -17.77 -19.91 -15.62
    three       0   -23.06   -32.86 -42.59 -23.14
    average     0   -20.83   -32.05 -45.90 -18.20
    two         0   -22.85   -34.29 -47.47 -21.10

``` r
# the default search, for the four states
usual <- arima(california[before], order = c(0, 1, 1),
               xreg = watch$four[before, ], method = "ML")
round(coef(usual)[["ma1"]], 2)
```

    [1] -0.47

{{% /lectures/code %}}

## What the director can say

{{% lectures/table %}}
<div class="table-scroll">

| How we built it            | Packs fewer a year |
|:---------------------------|-------------------:|
| The mixture above          |                 19 |
| One of its states left out |           18 to 20 |
| Matching three years only  |                 21 |
| A fixed distance allowed   |                 11 |
| Forecast from other states |           12 to 23 |

</div>
<!--slot-->
The gap from 1989 to 2000 under the choices we tried. Every one gives fewer.
{{% /lectures/table %}}

Some of the fall would have happened without the law. Against the built
California, sales were lower by about 19 packs a head a
year, and by 26.5 in 2000. Other choices of ours put the
yearly figure anywhere from about 11 to
23 packs.

{{% lectures/takeaway %}}

California sold about 19 packs a head a year fewer than
its mixture, and when each state is judged by its own fit it comes
number 3 of 39.

{{% /lectures/takeaway %}}

So a gap like California's is rare among states where nothing happened, though
it is not the rarest, and luck is not ruled out. Part of the slide also began
before the law.

One treated state cannot split the tax from the campaigns and the local smoking
rules that came with it (a study of California's sales by quarter credited both
tax and campaign[^7]). Nor do sales tell us what people smoked. What it
does give the director is a comparison made in the open, which anyone can
rebuild another way. The director can say that cigarette sales in California
probably fell because of the law, and cannot promise that a tax here would do
the same.

[^1]: Hu, T. W., Bai, J., Keeler, T. E., Barnett, P. G., & Sung, H. Y. (1994).
    The impact of California Proposition 99, a major anti-smoking law, on
    cigarette consumption. *Journal of Public Health Policy*, 15(1), 26-36.
    <https://doi.org/10.2307/3342605>

[^2]: Orzechowski and Walker, *The Tax Burden on Tobacco*, published by the
    Centers for Disease Control and Prevention under the ODC-By licence.
    <https://data.cdc.gov/d/7nwe-3aj9>

[^3]: Abadie, A., Diamond, A., & Hainmueller, J. (2010). Synthetic control
    methods for comparative case studies: Estimating the effect of California's
    tobacco control program. *Journal of the American Statistical Association*,
    105(490), 493-505. <https://doi.org/10.1198/jasa.2009.ap08746>

[^4]: Lovenheim, M. F. (2008). How far to the border? The extent and
    impact of cross-border casual cigarette smuggling. *National Tax Journal*,
    61(1), 7-33. <https://doi.org/10.17310/ntj.2008.1.01> From national
    surveys it estimates that between 13 and 25 in 100 consumers buy their
    cigarettes in places across a border. Abadie and colleagues argue that distance keeps such buying low for
    California.

[^5]: Ferman, B., & Pinto, C. (2021). Synthetic controls with imperfect
    pretreatment fit. *Quantitative Economics*, 12(4), 1197-1221.
    <https://doi.org/10.3982/QE1596>

[^6]: Brodersen, K. H., Gallusser, F., Koehler, J., Remy, N., & Scott,
    S. L. (2015). Inferring causal impact using Bayesian structural time-series
    models. *The Annals of Applied Statistics*, 9(1), 247-274.
    <https://doi.org/10.1214/14-AOAS788>

[^7]: Hu, T. W., Sung, H. Y., & Keeler, T. E. (1995). Reducing cigarette
    consumption in California: Tobacco taxes vs an anti-smoking media campaign.
    *American Journal of Public Health*, 85(9), 1218-1222.
    <https://doi.org/10.2105/AJPH.85.9.1218>
