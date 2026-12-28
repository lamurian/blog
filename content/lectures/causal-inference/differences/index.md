---
title: The State That Asked Again
description: >-
  California began to ask drivers for a yes or a no to organ donation, and fewer
  signed up. States that changed nothing say what to expect without the
  question, and how little one changed state can show.
date: 2022-06-25T00:00:00.000Z
weight: 90
tags:
  - causal-inference
  - study-design
  - r
math: true
aliases:
  - /lectures/causal/differences/
  - /lectures/causal/differences/slide/
params:
  kind: lecture
---


[A birthday](/lectures/causal-inference/threshold/) drew a line through age. "A new law
draws one through time," says the health officer, and has an example. In most
US states, getting a driving licence includes a chance to sign up as an organ
donor. In California you could tick a box, or leave it. From July 2011 you were
asked to answer, yes or no.[^1] The first is called **opt-in**, the second
**active choice**.

"Nobody can slip past a direct question. More people will say yes, and I want
our licence office to do the same." The director, who would have to sign that,
asks one thing. "Did it work there?"

Whether to be a donor is each person's own decision, and nothing here argues for
either answer. We ask what a change of form did to the share who say yes.

## Two comparisons that both mislead

The statistician brings real figures: the share of people getting a licence who
signed up, over six quarters from late 2010 to early 2012, in California and
in 26 other places that did not change to such a question.[^2]
The 26 are 25 states and the District of Columbia. We
will call them all states.

{{% lectures/table id="tbl-cells" %}}

<div class="table-scroll">

| Where           | Before | After | Change |
|:----------------|-------:|------:|-------:|
| California      |   27.1 |  26.3 |   -0.9 |
| 26 other states |   44.5 |  45.9 |   +1.4 |

</div>

<!--slot-->
Table 1: Sign-ups per 100 people: averages of the three quarters before July 2011 and of the three from then on. Changes use unrounded figures.
{{% /lectures/table %}}

Read across California's row in <a href="#tbl-cells" class="quarto-xref">Table 1</a>: sign-ups went from
27.1 to 26.3 in every 100 people. That
comparison of **before with after** cannot say what else moved in those months,
and these shares drift in every state.

Read down the second column: afterwards California had 26.3
and the others 45.9. That compares **here with there**, and
California was far lower before anybody changed anything.

[Before and After the Rule](/lectures/community-epidemiology/evaluation/) judged a city's
smoking ban against one neighbour, and [The Seat Belt
Law](/lectures/time-series/intervention/) has no neighbour at all. We now have
26, and will ask what such a comparison takes for granted and how
sure one changed state can make us.

{{% lectures/code %}}

``` r
donors <- read.csv("../../data/donors.csv")
donors$points <- 100 * donors$rate    # sign-ups per 100 people
donors$after <- donors$period >= 4    # July 2011 and later
c(states = length(unique(donors$state)),
  quarters = max(donors$period))
```

      states quarters 
          27        6 

``` r
donors[donors$state == "California", c("quarter", "points")]
```

       quarter points
    13 2010 Q4  26.66
    14 2011 Q1  27.31
    15 2011 Q2  27.43
    16 2011 Q3  26.36
    17 2011 Q4  26.07
    18 2012 Q1  26.41

``` r
# one row a state, one column a quarter; each state counts once
state_q <- tapply(donors$points,
                  list(donors$state, donors$period), mean)
california <- state_q["California", ]
others <- state_q[rownames(state_q) != "California", ]
before <- 1:3
after <- 4:6
cells <- rbind(
  California = c(mean(california[before]), mean(california[after])),
  Others = c(mean(others[, before]), mean(others[, after])))
colnames(cells) <- c("before", "after")
round(cells, 2)
```

               before after
    California  27.13 26.28
    Others      44.49 45.89

{{% /lectures/code %}}

## Subtract twice

Picture two boats in a harbour, one riding high and one low. The tide comes in
and lifts both. If one boat rises less than the other, something has happened to
that boat. We need not care how high each one floats, nor how far the tide came.
We need only that it is the same tide.

California is the low boat. The other states show the tide.

{{% lectures/walkthrough id="1" %}}
What did the new question do to California's sign-ups?
<!--slot-->

1.  How much did California change, in sign-ups per 100 people?

    26.28 − 27.13 = −0.85

2.  How much did the tide change? Do the same for the others.

    45.89 − 44.49 = +1.40

3.  Take the tide out of California's change.

    −0.85 − 1.40 =
    −2.25

{{% lectures/result %}}

California had about 2.2 fewer sign-ups per 100 people than if it
had risen with the other states.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{effect} = (C_1 - C_0) - (O_1 - O_0)$$

\(C\) is California and \(O\) the average of the other states, with 0 before
July 2011 and 1 after it.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
change <- cells[, "after"] - cells[, "before"]
round(change, 2)
```

    California     Others 
         -0.85       1.39 

``` r
round(change[["California"]] - change[["Others"]], 2)
```

    [1] -2.25

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The name says what we did, **difference-in-differences**: a change over time in
each place, then the difference between the two changes.

It also tells the director what we think would have happened anyway. California
stood at 27.1. Rising with the others, it would have reached
about 28.5. It reached 26.3. The
28.5 is the **counterfactual**, the unseen world with the old
form ([What If We Did?](/lectures/causal-inference/question/)).

An analyst would usually fit a regression that gives every state its own height,
every quarter its own tide and the new question one number. It is called
**two-way fixed effects**, and here it says the same: 2.2 fewer.

{{% lectures/keynumber %}}
2.2
<!--slot-->

fewer sign-ups per 100 people than California would have had by keeping step
with the other states. How sure we can be of that is a separate matter.

{{% /lectures/keynumber %}}

Written out, the model also shows what it assumes.

{{% lectures/deeper %}}
The sum as a regression, and what it takes for granted
<!--slot-->

For state \(s\) in quarter <span class="lc-nowrap">\(t\),</span> with \(D_{st} = 1\) for California from July
2011 and 0 otherwise,

$$Y_{st} = \alpha_s + \gamma_t + \beta D_{st} + e_{st}$$

\(\alpha_s\) is the state's height, \(\gamma_t\) the quarter's tide and \(\beta\)
the effect. With every state seen in every quarter and one starting date,
least squares gives exactly the two subtractions.

In the language of potential outcomes, \(Y(1)\) is the share with the question
and \(Y(0)\) without it. The aim is the average of \(Y(1) - Y(0)\) **in
California, in these three quarters**, and not in any other state. \(Y(1)\) is
seen. \(Y(0)\) is filled in, and that needs assumptions, which Wing and colleagues set
out for health policy research.[^3] Here are four.

- **Parallel trends**: without the question, California's \(Y(0)\) would have
  changed by as much as the others' did, on average.
- **No anticipation**: nobody answered differently before July 2011 because the
  question was coming.
- **Nothing else**: no campaign or new counter routine started in California at
  the same time.
- **No spillover**: the question did not change sign-ups in the other states.

The states' heights \(\alpha_s\) may differ as much as they like.

{{% lectures/code %}}

``` r
donors$asked <- as.numeric(donors$state == "California" &
                             donors$after)
twfe <- lm(points ~ asked + factor(state) + factor(period), donors)
coef(twfe)["asked"]
```

        asked 
    -2.245897 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

"And how do you know California would have risen with the rest?" asks the
director.

## The part nobody can see

We do not know it. The assumption is that without the question, California's
distance from the others would have stayed as it was. This is **parallel
trends**, and it is about a California that never happened.

What we can see is the time before. If the distance held steady then, it is
easier to believe that it would have held a little longer.

<figure id="fig-kept">
<img src="figures/fig-kept-1.svg" alt="Two lines over six quarters, in sign-ups per 100 people. Before July 2011 California and the dashed line cross and stay close, between about 26.5 and 27.5. From July 2011 California lies near 26 while the dashed line is near 28.5." loading="lazy">
<figcaption>Figure 1: California kept its distance from the others before July 2011 and fell below it afterwards. The dashed line is the other states’ average, moved down by the usual gap.</figcaption>
</figure>

In <a href="#fig-kept" class="quarto-xref">Figure 1</a> the two lines before July 2011 are never more than
0.5 of a point apart. From then on California
lies 2.1 to 2.3 points
below, in every quarter. The fall came at once and stayed.

We can also lie to the method. Use only the quarters before July 2011, pretend
the question began earlier that year, and run the sum again. There should be
nothing to find. A false start in January gives
+0.6
points, one in April
−0.2.

That is reassuring, and thin. A check on three quarters that finds nothing may
simply be too weak to find anything.[^4] Nor can a graph rule out that
something else changed in California that July.

{{% lectures/deeper %}}
Quarter by quarter, and a fake date
<!--slot-->

The **event study** takes California's gap to the others in each quarter and
subtracts the gap in April to June 2011, the last quarter before the change:

$$d_t = (C_t - O_t) - (C_3 - O_3)$$

A regression with one term for California in each quarter but the third gives
the same numbers. The fake dates use only the quarters before the change:

The quarters after July 2011 are summer, autumn and winter; those before are
autumn, winter and spring. If California's seasons differ from the others',
that could pose as an effect. Comparing only October to March of one year with
the same months of the next gets round it:

It is −2.3, close to the answer from all six quarters.

{{% lectures/code %}}

``` r
gap <- california - colMeans(others)
round(gap - gap[3], 2)    # quarter 3 is the reference
```

        1     2     3     4     5     6 
    -0.29  0.63  0.00 -2.16 -2.03 -2.22 

``` r
c(january = mean(gap[2:3]) - gap[[1]],
  april = gap[[3]] - mean(gap[1:2]))
```

       january      april 
     0.6090385 -0.1676923 

``` r
season <- mean(gap[5:6]) - mean(gap[1:2])
season
```

    [1] -2.290577

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So far California looks as if it lost something. Now comes the doubt that
matters most.

{{% lectures/code %}}

``` r
library(ggplot2)
usual <- mean(california[before] - colMeans(others)[before])
paths <- data.frame(
  quarter = rep(1:6, 2),
  points = c(california, colMeans(others) + usual),
  line = rep(c("California", "keeping step"), each = 6))
ggplot(paths, aes(quarter, points, colour = line,
                  linetype = line, shape = line)) +
  geom_vline(xintercept = 3.5, colour = "grey50") +
  geom_line(linewidth = 0.9) + geom_point(size = 2.4) +
  annotate("text", x = c(1, 1), y = c(29.2, 25.5), hjust = 0,
           colour = c(teal, brown),
           label = c("others, moved down (dashed)",
                     "California (solid)")) +
  scale_colour_manual(values = c(brown, teal), guide = "none") +
  scale_linetype_manual(values = c("solid", "42"),
                        guide = "none") +
  scale_shape_manual(values = c(16, 1), guide = "none") +
  scale_x_continuous(breaks = 1:6, labels = quarters) +
  coord_cartesian(ylim = c(25.3, 29.5)) +
  labs(x = NULL, y = "Sign-ups per 100")
```

{{% lectures/then %}}
Quarter by quarter, and a fake date
{{% /lectures/then %}}
{{% /lectures/code %}}

## Only one state changed

How far does this sum move when nothing at all has happened?

A regression answers at once. With its usual repair for states measured again
and again, called **clustering by state**, it puts the plausible values of the
effect between 3.5 and 1.0 fewer. It
looks settled.

We can test that answer. Take California out, hand each of the 26 other states
an imaginary new question in July 2011, and ask the regression about it.

It announces an effect in 10 of the
26. A method that is right 95 times in 100 should do that
once or twice. With a single changed state it cannot learn how lucky or unlucky
such a state may be, so it claims far too much.

So we ask the other states directly. A heart rate that jumps twenty beats after
a pill means little if it often jumps that far without one. We give every
unchanged state the same sum, each against the rest of them. These are
**placebo** tests, named after the pill with nothing in it.

{{% lectures/walkthrough id="2" %}}
Is a gap of 2.2 points unusual?
<!--slot-->

1.  Count the states that changed nothing but moved at least as far from zero as
    California's 2.2 points. There are 4:

    Michigan +12.4, the District of Columbia +6.6, New Hampshire −4.8, South Carolina −2.7

2.  Put California among them, and count it too.

    5 / 27 = 0.19

{{% lectures/result %}}

If the question had done nothing, and California were just one of these
27 states picked by lot, a gap this large in either direction
would turn up 5 times in 27 (p = 0.19).

{{% /lectures/result %}}
{{% lectures/formula %}}

$$p = \frac{1 + \text{placebo gaps at least as large}}{1 + \text{placebo states}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
did <- function(one, rest) {
  gap <- state_q[one, ] - colMeans(state_q[rest, ])
  mean(gap[after]) - mean(gap[before])
}
untreated <- rownames(others)
placebo <- sapply(untreated, function(s) {
  did(s, setdiff(untreated, s))
})
real <- did("California", untreated)
round(placebo[abs(placebo) >= abs(real)], 1)
```

    District of Columbia             Michigan        New Hampshire 
                     6.6                 12.4                 -4.8 
          South Carolina 
                    -2.7 

``` r
far <- sum(abs(placebo) >= abs(real))
c(real = real, p = (far + 1) / (length(placebo) + 1))
```

          real          p 
    -2.2458974  0.1851852 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Counting only falls, it is 3 in 27. California's gap
is larger than most, and not beyond what happens by itself, as <a href="#fig-event" class="quarto-xref">Figure 2</a> shows.

<figure id="fig-event">
<img src="figures/fig-event-1.svg" alt="Lines for 27 states over six quarters, around zero. Before July 2011 California stays within one point of zero. From then on it lies near minus 2, below most states. A few grey lines go lower or far higher, and one leaves the top of the picture in the last quarter." loading="lazy">
<figcaption>Figure 2: Each state’s gap to the unchanged states, measured from April to June 2011. California (dark) lies below most grey lines after the change, but not below all. Michigan’s last point is off the top.</figcaption>
</figure>

This is **not** a finding that the question did nothing. The best single guess
is still 2.2 fewer. The data just cannot rule out luck.

Turned round, the same states give plausible values: the effects which, taken
back out of California, would leave it inside the crowd. They run from
15 points fewer to 2.6 more (a
93% interval). The far end of the fall comes from Michigan,
whose share suddenly jumped, for reasons these figures do not tell.

The other end matters more to the director. Had the question **added** more than
2.6 points, then without them California would have stood below all
26 other states. A large gain is hard to square with these figures.

{{% lectures/takeaway %}}

With one changed state, more arithmetic on that state cannot say how sure we
are. The unchanged states can, and they say: less sure than the regression.

{{% /lectures/takeaway %}}

This reading has its own assumption: that California's luck is of the same kind
as anybody's.[^5]

{{% lectures/deeper %}}
How unsure, and what other yardsticks say
<!--slot-->

**Ordinary errors** treat all 162 state-quarters as separate readings
with equal noise. In studies with long series they are often far too small,
because one state's quarters hang together.[^6] Here they give an interval from
−6.3 to
1.8, much wider than the clustered one. Their
width comes mostly from a few restless states, not from California.

**Clustered errors** add up how hard each state's leftovers pull on
<span class="lc-nowrap">\(\hat\beta\).</span> California has terms of its own, so its leftovers average to zero
after July 2011 and also before it, and its pull is exactly zero. Its own luck
is missing from the error.

**The placebo interval** holds every effect \(\tau\) for which
\(\hat\beta - \tau\) lies between the smallest and largest placebo gap:

$$\hat\beta - \max_j \hat\beta_j \le \tau \le \hat\beta - \min_j \hat\beta_j$$

It takes California's noise to be a draw from the same pool as the others'. A
share from a small state bounces more than one from a large state, and that can
spoil the reading in either direction. The file holds no counts of people, so we
cannot weigh the states or correct for it.

**Which states make the yardstick** also matters, and no error bar includes it.

<div class="table-scroll">

| Yardstick                       |       Effect |
|:--------------------------------|-------------:|
| All 26 states                   |         -2.2 |
| Any 25 of them                  | -2.4 to -1.8 |
| Without the 3 with sudden jumps |         -1.4 |
| The middle state's change       |         -1.6 |

</div>

Michigan, the District of Columbia and Virginia each moved by more than 9 points
in a single quarter. We drew that line after seeing the data, so read that row
as a warning, not as a better answer. The sign stays; the size does
not.

A sentence for a report: "Sign-ups in California fell by
2.2 per 100 relative to 26 comparison states after the change to
active choice; in placebo tests 4 of those states showed a gap at least as
large (p = 0.19; 93% placebo interval
−14.6 to 2.6)."

{{% lectures/code %}}

``` r
alone <- sapply(untreated,
  function(s) did("California", setdiff(untreated, s)))
jumpy <- untreated[apply(others, 1,
  function(y) max(abs(diff(y)))) > 9]
jumpy
```

    [1] "District of Columbia" "Michigan"             "Virginia"            

``` r
typical <- median(rowMeans(others[, after]) -
                    rowMeans(others[, before]))
yard <- c("All 26 states" = real,
  "Without the jumpy 3" = did("California",
                              setdiff(untreated, jumpy)),
  "The middle state" =
    change[["California"]] - typical)
round(range(alone), 2) # leaving out one state at a time
```

    [1] -2.43 -1.77

``` r
round(yard, 2)
```

          All 26 states Without the jumpy 3    The middle state 
                  -2.25               -1.37               -1.60 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

There is one more choice that we made without saying so.

{{% lectures/code %}}

``` r
state_error <- function(model, state) {
  X <- model.matrix(model)
  pull <- rowsum(X * residuals(model), state) # one row a state
  bread <- solve(crossprod(X))
  V <- bread %*% crossprod(pull) %*% bread
  G <- nrow(pull)
  n <- nrow(X) # 7 below: levels, not counting the states
  sqrt(V["asked", "asked"] * G / (G - 1) * (n - 1) / (n - 7))
}
se_state <- state_error(twfe, donors$state)
coef(twfe)[["asked"]] + qt(c(0.025, 0.975), 26) * se_state
```

    [1] -3.5061902 -0.9856046

``` r
# the same interval for states where nothing changed
unchanged <- donors[donors$state != "California", ]
excludes_zero <- sapply(rownames(others), function(s) {
  unchanged$asked <- as.numeric(unchanged$state == s &
                                  unchanged$after)
  fit <- lm(points ~ asked + factor(state) + factor(period),
            unchanged)
  abs(coef(fit)[["asked"]]) >
    qt(0.975, 25) * state_error(fit, unchanged$state)
})
sum(excludes_zero)
```

    [1] 10

{{% lectures/then %}}
Is a gap of 2.2 points unusual?
{{% /lectures/then %}}

``` r
relative <- function(one) {
  gap <- state_q[one, ] -
    colMeans(state_q[setdiff(untreated, one), ])
  gap - gap[3] # measured from April to June 2011
}
event <- t(sapply(rownames(state_q), relative))
round(event["California", ], 2)
```

        1     2     3     4     5     6 
    -0.29  0.63  0.00 -2.16 -2.03 -2.22 

``` r
long <- data.frame(state = rep(rownames(event), 6),
                   quarter = rep(1:6, each = nrow(event)),
                   points = c(event))
ca <- long[long$state == "California", ]
ggplot(long, aes(quarter, points, group = state)) +
  geom_hline(yintercept = 0, linetype = "dotted") +
  geom_vline(xintercept = 3.5, colour = "grey50") +
  geom_line(colour = "grey70") +
  geom_line(data = ca, colour = brown, linewidth = 1.4) +
  geom_point(data = ca, colour = brown, size = 2.4) +
  annotate("text", x = 6, y = -6.6, hjust = 1, colour = brown,
           label = "California (dark)") +
  scale_x_continuous(breaks = 1:6, labels = quarters) +
  coord_cartesian(ylim = c(-8, 11)) +
  labs(x = NULL, y = "Points, against April 2011")
```

{{% lectures/then %}}
How unsure, and what other yardsticks say
{{% /lectures/then %}}
{{% /lectures/code %}}

## Points or per cent?

The others rose by 1.4 points, which is also
3 per cent. Which of the two was
California going to follow?

Adding the same points, we expected 28.5. Growing in the same
proportion from its lower start, California would have reached
28.0, and the gap shrinks to 1.7 points, or
6% fewer. Both say fewer. They cannot both keep
step exactly.[^7] Say which you used, and choose before you see which answer
you like.

{{% lectures/code %}}

``` r
add <- cells[1, 1] + change[["Others"]]
times <- cells[1, 1] * cells[2, 2] / cells[2, 1]
seen <- cells[1, 2]
round(c(points = seen - add, ratio = seen - times,
        per_cent = 100 * (seen / times - 1)), 2)
```

      points    ratio per_cent 
       -2.25    -1.70    -6.08 

{{% /lectures/code %}}

## When states start one after another

"Other states will change too, in one year or another," says the officer. "Put
them all in the regression."

That can go badly wrong, and a made-up country shows how. It is **simulated**:
20 states and 12 quarters, with a new question that 10 states bring in at
quarter 3 and 10 at quarter 7. It works better the longer it is in place: 1 more
sign-up per 100 in its first quarter, 2 in its second, and so on. So it helps,
everywhere and always.

Over all the quarters in which a state had the question, the true gain averages
4.75 points. The two-way regression reports
−0.6. It has the **sign** wrong.

<figure id="fig-stagger">
<img src="figures/fig-stagger-1.svg" alt="Two simulated lines over twelve quarters. The early group bends upwards from quarter 3, the late group from quarter 7. Both keep rising, and the early group stays ahead." loading="lazy">
<figcaption>Figure 3: Simulated data. Average sign-ups in states that start early (solid) and late (dashed). Both climb once they start; the early ones are still climbing when the late ones begin.</figcaption>
</figure>

To fit one number, the regression quietly makes two comparisons of the kind we
did by hand, and mixes them.[^8]

{{% lectures/walkthrough id="3" %}}
Where does the wrong sign come from? (simulated data)
<!--slot-->

1.  The early states start. The late ones are still waiting and make the
    yardstick. From quarters 1 and 2 to quarters 3 to 6:

    3.2 − 0.6 =
    +2.6

2.  The late states start. Now the early ones, **already asking**, are the
    yardstick. From quarters 3 to 6 to quarters 7 to 12:

    4.4 − 6.0 =
    −1.6

3.  The regression gives the first a quarter of the weight and the second three
    quarters.

    0.25 × 2.62 + 0.75 × (−1.65) =
    −0.58

{{% lectures/result %}}

The second comparison subtracts the early states' own growing gain as if it were
tide, and it carries most of the weight.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
two <- function(new, yardstick, from, to) {
  rise <- function(g) mean(avg[g, to]) - mean(avg[g, from])
  c(new = rise(new), yardstick = rise(yardstick),
    gap = rise(new) - rise(yardstick))
}
good <- two("early", "late", 1:2, 3:6)
bad <- two("late", "early", 3:6, 7:12)
round(rbind(good, bad), 2)
```

          new yardstick   gap
    good 3.24      0.63  2.62
    bad  4.38      6.03 -1.65

``` r
0.25 * good[["gap"]] + 0.75 * bad[["gap"]]
```

    [1] -0.5805013

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We judged one boat against another that was still being loaded. One repair is
simple: compare each state that starts **only with states that have not started
yet**, from the last quarter before its own start.

For the early states in quarters 3 to 6 this finds
1.1, 1.9, 3.3 and 3.7
points, against true gains of 1, 2, 3 and 4. From quarter 7 everyone is asking
and nobody is left to compare with, so the honest answer stops there.

{{% lectures/deeper %}}
The weights, and the repair with states that never start
<!--slot-->

With two groups of equal size, all states ending up treated, the weights of the
two comparisons stand in proportion to the quarters the early group waited
(here 2) and the quarters the late group was asking (here 6). That is 1
to 3. The first comparison uses quarters 1 to 6, the second quarters 3 to 12.
The noise is not to blame for the sign: without it the two would be
2.5 and −1.5, and the mix
−0.5.

Now add 10 states that never start, again simulated. The two-way regression
improves and is still far off. The repair works through every starting group and
every later quarter, using all states not yet asking, then averages.

The truth is 4.75, the two-way regression says
2.32 and the repair 4.35, the rest
being noise. Callaway and Sant'Anna build on such group-by-quarter effects, with
error bars and ways to use state characteristics. No repair of this kind rescues
a design in which parallel trends is false.

{{% lectures/code %}}

``` r
set.seed(2) # ten more SIMULATED states that never ask
never <- expand.grid(quarter = 1:12, state = 21:30)
never$start <- Inf
never$asked <- never$gain <- 0
level30 <- rnorm(10, 40, 5)
never$points <- level30[never$state - 20] + tide[never$quarter] +
  rnorm(nrow(never), 0, 1)
all30 <- rbind(sim, never)
two_way30 <- coef(lm(points ~ asked + factor(state) +
                       factor(quarter), all30))[["asked"]]
a <- tapply(all30$points,
            list(all30$start, all30$quarter), mean)
starts <- as.numeric(rownames(a)) # 3, 7 and never
cell <- expand.grid(start = c(3, 7), quarter = 1:12)
cell <- cell[cell$quarter >= cell$start, ]
cell$found <- mapply(function(g, t) {
  since <- a[, t] - a[, g - 1]
  since[starts == g] - mean(since[starts > t])
}, cell$start, cell$quarter)
round(c(truth = truth, two_way = two_way30,
        repair = mean(cell$found)), 2)
```

      truth two_way  repair 
       4.75    2.32    4.35 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

California's case has one starting date, so this trap is not in it.

{{% lectures/code %}}

``` r
set.seed(1) # an imagined country: every number is SIMULATED
sim <- expand.grid(quarter = 1:12, state = 1:20)
sim$start <- ifelse(sim$state <= 10, 3, 7) # early or late
sim$asked <- as.numeric(sim$quarter >= sim$start)
sim$gain <- sim$asked * (sim$quarter - sim$start + 1) # truth
level <- rnorm(20, 40, 5)
tide <- cumsum(rnorm(12, 0.3, 0.3))
sim$points <- level[sim$state] + tide[sim$quarter] + sim$gain +
  rnorm(nrow(sim), 0, 1)
usual_fit <- lm(points ~ asked + factor(state) +
                  factor(quarter), sim)
c(truth = mean(sim$gain[sim$asked == 1]),
  two_way = coef(usual_fit)[["asked"]]) |> round(2)
```

      truth two_way 
       4.75   -0.58 

``` r
group <- ifelse(sim$start == 3, "early", "late")
avg <- tapply(sim$points, list(group, sim$quarter), mean)
waves <- data.frame(quarter = rep(1:12, each = 2),
                    group = rep(rownames(avg), 12),
                    points = c(avg))
ggplot(waves, aes(quarter, points, colour = group,
                  linetype = group)) +
  geom_vline(xintercept = c(2.5, 6.5), colour = "grey50") +
  geom_line(linewidth = 1) +
  annotate("text", x = c(2.7, 6.7), y = max(avg), hjust = 0,
           colour = c(brown, teal),
           label = c("early start", "late start")) +
  scale_colour_manual(values = c(brown, teal), guide = "none") +
  scale_linetype_manual(values = c("solid", "42"),
                        guide = "none") +
  scale_x_continuous(breaks = c(1, 3, 5, 7, 9, 11)) +
  labs(x = "Quarter", y = "Sign-ups per 100")
```

{{% lectures/then %}}
Where does the wrong sign come from? (simulated data)
{{% /lectures/then %}}

``` r
# each quarter from 3 to 6: early states against waiting ones
since2 <- avg[, 3:6] - avg[, 2]
found <- since2["early", ] - since2["late", ]
round(found, 1)
```

      3   4   5   6 
    1.1 1.9 3.3 3.7 

``` r
round(mean(found), 2)
```

    [1] 2.5

{{% lectures/then %}}
The weights, and the repair with states that never start
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the director

Would it have happened anyway? Going by the other states, California's sign-ups
should have risen. Instead they fell, ending 2.2 per 100 below
expectation. One changed state cannot show that this was more than luck, since
4 of 26 unchanged states moved as far on their own.

Nothing here suggests that the direct question brought more sign-ups, and a
large gain looks unlikely. Kessler and Roth conclude that the change lowered
registration, and report an experiment on real registration decisions in which a
forced yes or no brought no increase. Our check on the state figures alone is
more cautious about the fall.

A sign-up at a licence counter is not a donated organ, so none of this counts
lives. It also speaks for California in those months, not for our own licence
office.

"You had 26 states to compare with," says the director, "and you gave each the
same say. What if none of them is like the one that changed?" Then we would have
to build the comparison ourselves. That is
[The California That Never Was](/lectures/causal-inference/synthetic/).

[^1]: Huntington-Klein, N. *The Effect*, chapter on
    difference-in-differences, which works through these figures.
    <https://theeffectbook.net/ch-DifferenceinDifference.html>

[^2]: Kessler, J., & Roth, A. (2014). Don't take "no" for an answer: An
    experiment with actual organ donor registrations. National Bureau of
    Economic Research, working paper. <https://doi.org/10.3386/w20378> The
    figures come from the R package causaldata (MIT licence).

[^3]: Wing, C., Simon, K., & Bello-Gomez, R. A. (2018). Designing difference
    in difference studies: Best practices for public health policy research.
    *Annual Review of Public Health*, 39(1), 453-469.
    <https://doi.org/10.1146/annurev-publhealth-040617-013507>

[^4]: Roth, J. (2022). Pretest with caution: Event-study estimates after
    testing for parallel trends. *American Economic Review: Insights*, 4(3),
    305-322. <https://doi.org/10.1257/aeri.20210236>

[^5]: Conley, T. G., & Taber, C. R. (2011). Inference with "difference in
    differences" with a small number of policy changes. *Review of Economics and
    Statistics*, 93(1), 113-125. <https://doi.org/10.1162/rest_a_00049> On states
    of unequal size: Ferman, B., & Pinto, C. (2019). Inference in
    differences-in-differences with few treated groups and heteroskedasticity.
    *Review of Economics and Statistics*, 101(3), 452-467.
    <https://doi.org/10.1162/rest_a_00759>

[^6]: Bertrand, M., Duflo, E., & Mullainathan, S. (2004). How much should
    we trust differences-in-differences estimates? *Quarterly Journal of
    Economics*, 119(1), 249-275.
    <https://doi.org/10.1162/003355304772839588> With made-up laws on real wage
    data, the usual errors found an "effect" up to 45 times in 100.

[^7]: Roth, J., & Sant'Anna, P. H. C. (2023). When is parallel trends
    sensitive to functional form? *Econometrica*, 91(2), 737-747.
    <https://doi.org/10.3982/ecta19402>

[^8]: Goodman-Bacon, A. (2021). Difference-in-differences with variation
    in treatment timing. *Journal of Econometrics*, 225(2), 254-277.
    <https://doi.org/10.1016/j.jeconom.2021.03.014> For a repair: Callaway, B.,
    & Sant'Anna, P. H. C. (2021). Difference-in-differences with multiple time
    periods. *Journal of Econometrics*, 225(2), 200-230.
    <https://doi.org/10.1016/j.jeconom.2020.12.001>
