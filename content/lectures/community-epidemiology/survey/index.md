---
title: Thirty Villages
description: >-
  Nobody can measure everybody. How to choose villages and doors so that a few
  hundred people can stand for a district, and what it costs to ask neighbours.
date: 2025-02-08T00:00:00.000Z
weight: 60
tags:
  - epidemiology
  - sampling
  - r
math: true
aliases:
  - /lectures/comm-epid/survey/
  - /lectures/comm-epid/survey/slide/
params:
  kind: lecture
---


"Measure everybody," says the health officer. "Every adult's blood pressure, and
every small child's vaccines."

"With six people and a month?"

The district is invented: its villages and people are **simulated** by a
computer program. It has 20,399 adults in 96 villages,
around 8 **puskesmas**, the public health
centres of its subdistricts. In twenty working days, each of your six people
would have to measure 170 adults a day. There are no figures here
to [compare](/lectures/community-epidemiology/association/) yet. Somebody has to knock on
doors.

"Then visit thirty villages," says the officer. But can thirty villages speak
for a whole district?

Simulation lets us find out, because we hold the true answers. Of the adults,
32.8% have high blood pressure (140/90 mm Hg or
higher, ever told that it is high, or treated for it). Of the
1,304 children of 1 to 4 years,
62.7% have had all their basic vaccines. A real
survey never learns these numbers, so ours must not peek.

{{% lectures/code %}}

``` r
villages <- read.csv("../../data/villages.csv") # simulated
district <- read.csv("../../data/district.csv") # simulated
children <- read.csv("../../data/children.csv") # simulated

district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)

nrow(villages)
```

    [1] 96

``` r
nrow(district)
```

    [1] 20399

``` r
mean(district$high)       # the truth, adults
```

    [1] 0.3283985

``` r
mean(children$vaccinated) # the truth, children
```

    [1] 0.6273006

{{% /lectures/code %}}

## The easy villages give the wrong answer

The first idea is to go where it is easy: take the thirty villages closest to
their puskesmas and, generously, measure everybody there.

{{% lectures/table id="tbl-near" %}}

<div class="table-scroll">

| Who is counted      | Vaccinated | High pressure |
|:--------------------|-----------:|--------------:|
| 30 nearest villages |        81% |           36% |
| Whole district      |        63% |           33% |

</div>

<!--slot-->
Table 1: The nearest villages make the district look better vaccinated than it is (simulated district).
{{% /lectures/table %}}

We measured 7,191 adults and
457 children, and <a href="#tbl-near" class="quarto-xref">Table 1</a> shows vaccine coverage
18
points too high. Most of these villages are in town, and in this district town
and countryside differ.

Looking harder cannot help, since we already counted everyone there. An error
that comes from *who* gets chosen, and does not shrink when you choose more of
the same kind, is **bias**, as at the
[clinic door](/lectures/community-epidemiology/population/). The cure is to leave the choice
to chance.

{{% lectures/takeaway %}}

A large sample of the wrong people is still the wrong people.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
near <- villages$village[order(villages$distance)][1:30]
easy_adults <- district[district$village %in% near, ]
easy_children <- children[children$village %in% near, ]
c(nrow(easy_adults), mean(easy_adults$high))
```

    [1] 7191.0000000    0.3646224

``` r
c(nrow(easy_children), mean(easy_children$vaccinated))
```

    [1] 457.0000000   0.8052516

{{% /lectures/code %}}

## Let chance choose

Picture every adult's name in a hat. Stir, and draw 360 of them, 60 for each
of your six people. Nobody chose them, so near and far, rich and poor, all have
the same chance. This is a **simple random sample**. It can still miss by the
luck of the draw, but it does not lean to one side.

The hat needs a complete list of the people we might draw, the **sampling
frame**. And the names drawn would be scattered everywhere.

A typical draw of 360 adults lands in 93 of our
96 villages. Your team would spend the month on motorbikes.

So we draw in stages: 30 villages, then 12 households in each, then one adult
in each household. That is 360 again, a dozen at every stop.
This is a **cluster sample**, and each village is a cluster. But which 30?

{{% lectures/code %}}

``` r
set.seed(1)
visited <- replicate(200,
  length(unique(sample(district$village, 360))))
median(visited)
```

    [1] 93

{{% /lectures/code %}}

## A big village buys more lottery tickets

If every village had the same chance, a house in a small village would be
favoured, because its 12 are taken from fewer. So a village gets a chance in
proportion to its number of households: **probability proportional to size**.

Picture all 9,057 households laid end to end along a
line, village after village. Cut the line into 30 equal stretches, pick a place
at random in the first, then step forward one stretch at a time. Each village
you step into is in. A long village catches a step more easily than a short one,
and none is long enough to catch two. So our plan drew its 30.

Does every house now have a fair chance?

{{% lectures/walkthrough id="1" %}}
Does a house in a small village have the same chance as one in a big village?
<!--slot-->

1.  A village's chance is 30 times its share of the line. Our smallest has
    50 households, our biggest 196.

    Small: 30 × 50 / 9,057 =
    16.6%

    Big: 30 × 196 / 9,057 =
    64.9%

2.  In a village that is in, 12 households are drawn.

    Small: 12 / 50 = 24.0%

    Big: 12 / 196 = 6.1%

3.  A house needs both pieces of luck, so we multiply.

    Small: 16.6% × 24.0% =
    4.0%

    Big: 64.9% × 6.1% =
    4.0%

{{% lectures/result %}}

Yes. Every household in the district has the same chance,
4.0%.

{{% /lectures/result %}}
{{% lectures/formula %}}

\(H\) households in the district, \(h\) in one village:

$$\frac{30\,h}{H} \times \frac{12}{h} = \frac{360}{H}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
size <- range(villages$households) # smallest and biggest
village_in <- 30 * size / sum(villages$households)
house_in <- 12 / size
village_in
```

    [1] 0.1656178 0.6492216

``` r
house_in
```

    [1] 0.24000000 0.06122449

``` r
village_in * house_in
```

    [1] 0.03974826 0.03974826

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Households are now equal. Adults are not. Someone who lives alone is picked
whenever the house is, while in a house of four adults each has one chance in
four. So the answer from that house counts four times. The number that says how
much an answer counts is its **weight**.

{{% lectures/code %}}

``` r
draw_villages <- function(listing = sample(96)) {
  total <- sum(villages$households)
  ends <- cumsum(villages$households[listing])
  points <- (runif(1) + 0:29) * total / 30
  listing[findInterval(points, c(0, ends))]
}
set.seed(2047)
plan <- draw_villages(listing = 1:96) # in numbered order
plan
```

     [1]  2  5  8 11 14 17 19 21 24 27 31 34 37 41 44 48 51 55 59 62 65 68 71 75 79
    [26] 83 86 88 92 95

{{% lectures/then %}}
Does a house in a small village have the same chance as one in a big village?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Chance must reach the door

Convenience creeps back in at the door, so the team needs rules.

- List the households with the **kader**, the village health volunteers. A house
  not listed has no chance.
- Nobody home? Come back at least twice. Do not take the neighbour.
- Draw the adult by chance, not whoever opens the door.
- Anybody may refuse. Decide beforehand where to send an adult whose pressure is
  high.

An old shortcut skips the list: spin a bottle and walk the way it points. In
The Gambia it gave vaccine coverage close to that of a more careful method,
which the authors still preferred, because the walk is not a proper draw by
chance.[^1]

Children need their own list. Only one household in about
7 has a child of 1 to 4 years,
so 12 doors find about
2. Instead, list those
households first and draw 10 a village, or take all where there are fewer, as in
21 of our villages. A survey in Nigeria also
listed households first, then drew seven with an eligible child in each
area.[^2] Children's chances then differ, so they get weights too.

## Now run it thousands of times

No real health officer can run this test. The computer carries out the village
survey 4,000 times with new draws, and beside it 4,000 simple random samples of
the same size.

Each time the list of villages is shuffled first. Left in numbered order, this
particular list happens to give much steadier vaccine surveys. That is luck,
and nobody could count on it.

<figure id="fig-thousand">
<img src="figures/fig-thousand-1.svg" alt="Four histograms, one above the other, all centred on zero. Vaccine surveys of single children mostly stay within 5 points of the truth, while village surveys of vaccines spread much wider, to beyond 10 points on both sides. For blood pressure the two piles are both narrow, the village one a little wider." loading="lazy">
<figcaption>Figure 1: How far 4,000 surveys of each kind landed from the truth (simulated district). Darker bars missed by more than 5 points.</figcaption>
</figure>

All four piles in <a href="#fig-thousand" class="quarto-xref">Figure 1</a> centre on zero: chance does not lean. What
differs is the width.

{{% lectures/keynumber %}}
79 in 100
<!--slot-->

village surveys of vaccine coverage landed within 5 points of the truth. Samples
of children drawn one by one did so 96 times in 100.

{{% /lectures/keynumber %}}

For blood pressure, village surveys came that close
92 times in 100 and one-by-one samples
95. The same villages send a very different bill.

{{% lectures/deeper %}}
How the repeated surveys were drawn
<!--slot-->

The draw in steps along a list is called **systematic** sampling. It uses a
single random number, so with a fixed list there are only a few hundred
different sets of villages to get, and how much their results scatter depends on
the accident of who is listed next to whom. Shuffling the list first removes the
accident, and shows what clustering itself costs.

With the list in numbered order, the vaccine results scatter with a standard
deviation of 2.1 points, against
4.0 when shuffled. The list is numbered health
centre by health centre, but that explains little: keeping the centres in order
and shuffling within them gives 3.7.

Our plan was drawn from the numbered list. That is still a fair draw: every
household had the same chance. For vaccines it scatters less than the usual
formulas will claim, and nothing in one survey could tell us so.

{{% lectures/code %}}

``` r
set.seed(7)
fixed <- replicate(1000,
  survey_children(draw_villages(listing = 1:96))["p"])
by_centre <- replicate(1000, survey_children(
  draw_villages(order(villages$centre, runif(96))))["p"])
round(100 * c(numbered = sd(fixed),
  centre_by_centre = sd(by_centre),
  shuffled = sd(child_30["p", ])), 1)
```

            numbered centre_by_centre         shuffled 
                 2.1              3.7              4.0 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
adults <- tabulate(district$household) # adults per household
highs <- rowsum(+district$high, district$household)[, 1]
doors <- split(seq_along(adults),
  district$village[!duplicated(district$household)])
kids <- split(children$vaccinated, children$village)

# weighted share, and its standard error from the 30 villages
estimate <- function(y, w, village) {
  p <- sum(w * y) / sum(w)
  z <- rowsum(w * (y - p), village)[, 1] / sum(w)
  c(p = p, se = sqrt(30 / 29 * sum(z^2)))
}
```

``` r
survey_adults <- function(chosen = draw_villages()) {
  house <- unlist(lapply(doors[chosen], sample, size = 12))
  y <- rbinom(360, 1, highs[house] / adults[house]) # one adult
  estimate(y, adults[house], rep(1:30, each = 12))
}
survey_children <- function(chosen = draw_villages()) {
  found <- lapply(kids[chosen],
    function(x) x[sample.int(length(x), min(10, length(x)))])
  take <- lengths(found)
  w <- lengths(kids[chosen]) / take / villages$households[chosen]
  c(estimate(unlist(found), rep(w, take), rep(1:30, take)),
    n = sum(take))
}
```

``` r
R <- 4000
set.seed(6)
adult_30 <- replicate(R, survey_adults())
child_30 <- replicate(R, survey_children())
n_child <- round(mean(child_30["n", ]))
adult_1 <- replicate(R, mean(sample(district$high, 360)))
child_1 <- replicate(R,
  mean(sample(children$vaccinated, n_child)))

miss <- list(
  "Vaccines, children one by one" =
    child_1 - mean(children$vaccinated),
  "Vaccines, 30 villages" =
    child_30["p", ] - mean(children$vaccinated),
  "Blood pressure, adults one by one" =
    adult_1 - mean(district$high),
  "Blood pressure, 30 villages" =
    adult_30["p", ] - mean(district$high))
within5 <- sapply(miss, function(m) mean(abs(m) < 0.05))
within5
```

        Vaccines, children one by one             Vaccines, 30 villages 
                              0.95600                           0.79300 
    Blood pressure, adults one by one       Blood pressure, 30 villages 
                              0.95425                           0.92000 

``` r
library(ggplot2)
shots <- data.frame(
  kind = factor(rep(names(miss), each = R), names(miss)),
  miss = 100 * unlist(miss))
shots$far <- ifelse(abs(shots$miss) < 5, "near", "far")
ggplot(shots, aes(miss, fill = far)) +
  geom_histogram(binwidth = 5 / 3, boundary = 0, colour = "white",
                 linewidth = 0.2) +
  geom_vline(xintercept = c(-5, 5), linetype = "dashed") +
  facet_wrap(~kind, ncol = 1) +
  scale_fill_manual(values = c(near = "#0f7981", far = "#8a4b00"),
                    guide = "none") +
  labs(x = "Survey minus truth (percentage points)",
       y = "Surveys")
```

{{% lectures/then %}}
How the repeated surveys were drawn
{{% /lectures/then %}}
{{% /lectures/code %}}

## A neighbour is not a stranger

Why should vaccines pay more? Look at everybody in every village.

<figure id="fig-villages">
<img src="figures/fig-villages-1.svg" alt="Two strips of 96 dots on a scale from 0 to 100 per cent. The shares of adults with high blood pressure crowd between about 20 and 50 per cent. The shares of vaccinated children are spread over the whole scale." loading="lazy">
<figcaption>Figure 2: Villages differ far more in vaccine coverage than in blood pressure (simulated district, one dot a village). Some of the vaccine scatter is chance: a village has only 5 to 30 children.</figcaption>
</figure>

In <a href="#fig-villages" class="quarto-xref">Figure 2</a> blood pressure stays fairly close to the district's line.
Vaccine coverage does not: in this simulated world, some villages trust vaccines
and some do not.

So a second child from a village tells us less than the first, because we can
half guess the answer. How alike neighbours are is measured by the
[**intracluster correlation**](/lectures/statistics/dependence/): 0 when two neighbours are no more alike than two
strangers, 1 when everybody in a village is the same.

It is 0.18 for vaccines and 0.03 for blood pressure.
The first may look small, but it acts on every extra child in every village.

{{% lectures/takeaway %}}

A neighbour tells you less than a stranger.

{{% /lectures/takeaway %}}

How much less? Across the repeated surveys, the results scatter by chance. The
typical size of that scatter (their standard deviation) is the **standard
error**.

{{% lectures/walkthrough id="2" %}}
How many children is our village survey worth?
<!--slot-->

1.  Take the standard error of each kind of survey, in percentage points.

    One by one: 2.53

    30 villages: 3.99

2.  Divide the second by the first and square it, because halving a standard
    error takes four times as many people.

    (3.99 / 2.53)² ≈
    2.5

3.  Divide the children we visit by that number.

    287 / 2.5 ≈ 115

{{% lectures/result %}}

The 287 children of 30 villages tell us about as much as
115 children drawn one by one.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{design effect} = \frac{\text{SE}_{\text{villages}}^2}{\text{SE}_{\text{one by one}}^2}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
se_child <- c(one_by_one = sd(child_1),
              villages = sd(child_30["p", ]))
deff <- c(vaccines = unname((se_child[2] / se_child[1])^2),
          pressure = var(adult_30["p", ]) / var(adult_1))
se_child
```

    one_by_one   villages 
    0.02526626 0.03994817 

``` r
deff
```

    vaccines pressure 
    2.499838 1.382327 

``` r
n_child / deff["vaccines"]
```

    vaccines 
    114.8074 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That squared ratio is the **design effect**: how many times as many people a
design needs to match a simple random sample. It is
2.5 for vaccines and 1.4 for blood pressure, and
some of the second comes from the uneven weights.

{{% lectures/code %}}

``` r
what <- c("Children with all vaccines",
          "Adults with high blood pressure")
share <- data.frame(
  what = factor(rep(what, each = 96), what),
  share = 100 * c(
    tapply(children$vaccinated, children$village, mean),
    tapply(district$high, district$village, mean)))
overall <- data.frame(what = factor(what, what),
  share = 100 * c(mean(children$vaccinated), mean(district$high)))
set.seed(1) # scatter the dots the same way every time
ggplot(share, aes(share, 0)) +
  geom_jitter(height = 0.3, width = 0, alpha = 0.6, size = 2) +
  geom_vline(data = overall, aes(xintercept = share)) +
  facet_wrap(~what, ncol = 1) +
  labs(x = "Share in the village (%)", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
icc <- function(y, village) {
  size <- tabulate(village)
  n <- sum(size)
  k <- length(size)
  centre <- rowsum(+y, village)[, 1] / size
  between <- sum(size * (centre - mean(y))^2) / (k - 1)
  within <- sum((y - centre[village])^2) / (n - k)
  m0 <- (n - sum(size^2) / n) / (k - 1)
  (between - within) / (between + (m0 - 1) * within)
}
rho <- c(vaccines = icc(children$vaccinated, children$village),
         pressure = icc(district$high, district$village))
rho
```

      vaccines   pressure 
    0.18287716 0.02707185 

{{% lectures/then %}}
How many children is our village survey worth?
{{% /lectures/then %}}
{{% /lectures/code %}}

## One survey has to say how unsure it is

In real life you get one survey and no answer key. How far off it might be shows
in how much your own 30 villages differ. That gives a **95%
confidence interval**: a range made by a recipe that should catch the truth in
about 95 surveys of 100. The tempting mistake is to treat the children as drawn
one by one.

For vaccines, the recipe that forgets the villages caught the truth in only
84 surveys of 100, and the one that counts them in
97. Forget the villages and you claim to know more
than you do.

This survey also speaks only for the district. Ten children cannot tell you
whether their village is the one falling behind.

{{% lectures/code %}}

``` r
caught <- function(s, truth, n) {
  miss <- abs(s["p", ] - truth)
  c(villages_counted = mean(miss < qt(0.975, 29) * s["se", ]),
    villages_forgotten =
      mean(miss < 1.96 * sqrt(s["p", ] * (1 - s["p", ]) / n)))
}
held_child <- caught(child_30, mean(children$vaccinated),
                     child_30["n", ])
held_adult <- caught(adult_30, mean(district$high), 360)
held_child
```

      villages_counted villages_forgotten 
               0.97275            0.83675 

``` r
held_adult
```

      villages_counted villages_forgotten 
               0.95600            0.90925 

{{% /lectures/code %}}

## How many are enough?

"I need the vaccine coverage to within 10 points," says the officer.

{{% lectures/walkthrough id="3" %}}
How many children does that take?
<!--slot-->

1.  Drawn one by one, 96 children give a 95% margin of 10 points,
    even in the hardest case, a share of one half.

2.  We take 10 children a village and expect an intracluster correlation near
    0.18. The first child counts in full, and each of the nine others repeats
    part of it.

    design effect: 1 + 9 × 0.18 = 2.62

3.  So the villages need that many times more.

    96 × 2.62 ≈ 252

{{% lectures/result %}}

At least 252 children, which is
26 villages of 10.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$n = \frac{1.96^2\, p\,(1-p)}{d^2} \times \text{deff}$$

\(p\) is the guessed share, \(d\) the margin we accept, and deff the design
effect.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
alone <- 1.96^2 * 0.5 * 0.5 / 0.10^2
planned <- 1 + (10 - 1) * 0.18
alone
```

    [1] 96.04

``` r
planned
```

    [1] 2.62

``` r
alone * planned
```

    [1] 251.6248

``` r
ceiling(alone * planned / 10)
```

    [1] 26

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We take 30, which leaves room for closed doors and small villages. In our
repeats, 95 surveys in 100 then fell within about
8 points of the truth for vaccines, and
6 for blood pressure.

Planners borrow the correlation from earlier surveys. For years the World Health Organization's usual vaccine survey took 30 clusters of 7
children, planned on a design effect of 2.[^3] In each state of that Nigerian survey, 101
children drawn one by one would have done. The planners asked for 210
households, to make up for clusters and for people not reached. If you can pay
the travel, take more villages with fewer children in each.

{{% lectures/deeper %}}
The formal version, and how to report it
<!--slot-->

Each person \(i\) has a weight <span class="lc-nowrap">\(w_i\),</span> the inverse of the chance of being
drawn, and \(y_i\) is 1 for yes and 0 for no. The estimated share is

$$\hat{p} = \frac{\sum_i w_i y_i}{\sum_i w_i}$$

With \(\bar{m}\) people a cluster and intracluster correlation <span class="lc-nowrap">\(\rho\),</span> a rule
of thumb for the design effect is

$$\text{deff} \approx \left(1 + (\bar{m} - 1)\,\rho\right)\left(1 + CV_w^2\right)$$

\(CV_w\) is the standard deviation of the weights divided by their mean. Here is
the rule beside what the repeated surveys did.

The vaccine figure leaves out the weights of the children. The intracluster
correlation comes from an analysis of variance of the whole district.

The one-by-one samples put nobody back. With about a fifth of all children in
each sample, that makes them steadier than the textbook \(p(1-p)/n\) says, so
the design effect against them is larger. The sample size above also ignores
this, which errs on the generous side.

It all assumes that the lists are complete, that the people reached are like
those missed, and that the guessed \(\rho\) is near the truth. The standard
error of one survey also treats the 30 villages as drawn independently of each
other, which is close but not exact.

A report says who, how they were drawn, how many, and how unsure. From the first
of our simulated surveys:

> Of children aged 1 to 4 years, 62.1% had all basic
> vaccines (95% confidence interval
> 51.4% to
> 72.7%, allowing for
> clusters). We drew 30 villages with probability proportional to households,
> and up to 10 children a village from a household listing
> (285 children, weighted).

A real report adds how many were asked and did not take part. What their
silence does to an answer is a question for
[Nobody Told Me](/lectures/community-epidemiology/measurement/).

{{% lectures/code %}}

``` r
w <- adults[unlist(doors)] # one weight a household
cv2 <- mean((w - mean(w))^2) / mean(w)^2
rule <- c(vaccines = 1 + (n_child / 30 - 1) * unname(rho[1]),
          pressure = (1 + 11 * unname(rho[2])) * (1 + cv2))
round(rbind(rule = rule, repeated_surveys = deff), 2)
```

                     vaccines pressure
    rule                 2.57     1.48
    repeated_surveys     2.50     1.38

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## When somebody else drew the sample

Often somebody else designed the survey. **NHANES**, the health examination
survey of the United States, examined real adults in 2017 and 2018. They say
nothing about our district.

Simply counted, 45% of the 5,236 adults with a
reading have high blood pressure. With the survey's weights it is
39.4%. The people examined are older than the country:
37% are 60 or more, against
28% once weighted. The file also
names each person's group of areas (**stratum**) and cluster (**sampling
unit**), and an honest analysis uses all three.[^4]

{{% lectures/deeper %}}
The standard error by hand, from strata and sampling units
<!--slot-->

The method is called **linearisation**. Give each person a small score, how
much they pull the weighted share up or down:

$$z_i = \frac{w_i\,(y_i - \hat{p})}{\sum_i w_i}$$

Add the scores within sampling unit \(j\) of stratum \(h\) to a total
<span class="lc-nowrap">\(t_{hj}\).</span> Then see how much the totals of one stratum differ from their mean
<span class="lc-nowrap">\(\bar{t}_h\),</span> where \(n_h\) is the number of units in the stratum:

$$v_h = \frac{n_h}{n_h - 1} \sum_j (t_{hj} - \bar{t}_h)^2$$

The variance of the share is the sum over the strata, and its square root is
the standard error:

$$\text{Var}(\hat{p}) = \sum_h v_h$$

There are 15 strata of two units each, so the interval uses
a t value with 15 degrees of freedom, the units minus the strata. The method
treats the units of a stratum as drawn independently. It gives the standard
error of a share; for a subgroup, keep every unit in the calculation and set the
scores of the others to zero, so do not simply delete their rows first.

In a paper: "Among US adults in 2017 and 2018, 39.4% had hypertension
(95% confidence interval 35.7% to
43.1%), weighted, with standard errors by
linearisation."

{{% lectures/code %}}

``` r
bp$z <- bp$weight * (bp$high - us) / sum(bp$weight)
units <- aggregate(z ~ psu + stratum, data = bp, FUN = sum)
table(table(units$stratum)) # strata by number of units
```

     2 
    15 

``` r
in_stratum <- tapply(units$z, units$stratum,
  function(t) length(t) / (length(t) - 1) * sum((t - mean(t))^2))
se_us <- sqrt(sum(in_stratum))
df <- nrow(units) - length(in_stratum)
se_naive <- sqrt(us * (1 - us) / nrow(bp))
c(se = se_us, naive = se_naive, df = df,
  deff = (se_us / se_naive)^2)
```

              se        naive           df         deff 
     0.017380559  0.006752453 15.000000000  6.625282255 

``` r
us + c(-1, 1) * qt(0.975, df) * se_us
```

    [1] 0.3568347 0.4309263

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Done that way, plausible values for the US share run from
35.7% to
43.1% (a 95% confidence interval), and the
design effect is about
6.6, from clusters and very unequal weights. For
this one question, 5,236 examined adults are worth about
800 drawn one by one.

{{% lectures/code %}}

``` r
bp <- read.csv("../../data/bp.csv")
bp <- bp[!is.na(bp$sbp) & !is.na(bp$dbp), ] # with a reading
bp$high <- with(bp, sbp >= 140 | dbp >= 90 |
                      told %in% 1 | treated %in% 1)
us <- weighted.mean(bp$high, bp$weight)
c(n = nrow(bp), counted = mean(bp$high), weighted = us)
```

               n      counted     weighted 
    5236.0000000    0.4533995    0.3938805 

``` r
c(mean(bp$age >= 60), weighted.mean(bp$age >= 60, bp$weight))
```

    [1] 0.3653552 0.2827449

{{% lectures/then %}}
The standard error by hand, from strata and sampling units
{{% /lectures/then %}}
{{% /lectures/code %}}

## The plan

To the health officer:

> Thirty villages, drawn by chance in proportion to their households. In each, 12
> households from a list and one adult in each, and up to 10 small children from
> a list of their own. Expect the blood pressure figure within about
> 6 points and vaccine coverage within
> about 8. Do not rank villages with it.

So thirty villages can speak for a district, if chance picks them and their
doors, and if we admit that neighbours repeat each other.

Six weeks later a box lands on your desk: 360 adult forms, each typed in twice.
The plan was good. Whether what comes back is any good is the next chapter,
[Between the Doorstep and the Table](/lectures/community-epidemiology/fieldwork/).

[^1]: Milligan, P., Njie, A., & Bennett, S. (2004). Comparison of two
    cluster sampling methods for health surveys in developing countries.
    *International Journal of Epidemiology*, 33(3), 469-476.
    <https://doi.org/10.1093/ije/dyh096>

[^2]: Wagai, J. N., Rhoda, D. A., Prier, M. L., and others (2021).
    Implementing WHO guidance on conducting and analysing vaccination coverage
    cluster surveys: Two examples from Nigeria. *PLOS ONE*, 16(2), e0247415.
    <https://doi.org/10.1371/journal.pone.0247415>

[^3]: Danovaro-Holliday, M. C., Dansereau, E., Rhoda, D. A., and others (2018).
    Collecting and using reliable vaccination coverage survey estimates.
    *Vaccine*, 36(34), 5150-5159.
    <https://doi.org/10.1016/j.vaccine.2018.07.019>

[^4]: Centers for Disease Control and Prevention. *NHANES survey methods and
    analytic guidelines*.
    <https://wwwn.cdc.gov/nchs/nhanes/analyticguidelines.aspx>
