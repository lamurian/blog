---
title: From Well to Ill to Dead
description: >-
  A blood test shows a protein that sometimes turns into cancer, and most people
  who carry it die of something else. We follow them from box to box, and ask
  where they are ten and twenty years later.
date: 2021-11-13T00:00:00.000Z
weight: 110
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/multi-state/
  - /lectures/survival/multi-state/slide/
params:
  kind: lecture
---


"So the fluid comes, and later they die," the doctor had said over the liver file.
Only some do. Some die without it, and some get a new liver first. A life has
stations on the way.

Now a blood report lands on your desk. It shows one unusual protein, made
in quantity by a single family of plasma cells, the cells that make antibodies.
The person it belongs to feels well.

"Will it turn into cancer?" asks the doctor.

The statistician looks at the date of birth. "Something else may come
first."

The finding is called monoclonal gammopathy of undetermined significance, or
MGUS. Most people with it never get an illness from it, some get a cancer of
these cells or a related disease, and at the start nobody can say for certain
who.[^1] It is
found in about 3 of every 100 people aged 50 or more.[^2]

We borrow the records of 1,384 people from
southeastern Minnesota in whom the Mayo Clinic found it between 1960 and 1994.
They are real people, and half of them were 72 or older on that
day.

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
mg <- mgus2 # one row a person, times in months
c(people = nrow(mg), cancer = sum(mg$pstat), died = sum(mg$death),
  died_after_it = sum(mg$pstat == 1 & mg$death == 1))
```

           people        cancer          died died_after_it 
             1384           115           963           103 

``` r
summary(mg$age)
```

       Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
      24.00   63.00   72.00   70.42   79.00   96.00 

``` r
# cancer recorded in the month of death: put it half a month before
same <- mg$pstat == 1 & mg$ptime == mg$futime
mg$found <- mg$ptime - 0.5 * same
ill <- mg[mg$pstat == 1, ]
# one row for each stay in a box
rows <- rbind(
  data.frame(id = mg$id, from = "none", start = 0,
    stop = ifelse(mg$pstat == 1, mg$found, mg$futime),
    to = ifelse(mg$pstat == 1, "cancer",
         ifelse(mg$death == 1, "died", "censor"))),
  data.frame(id = ill$id, from = "cancer", start = ill$found,
    stop = ill$futime,
    to = ifelse(ill$death == 1, "died_after", "censor")))
rows$to <- factor(rows$to,
  c("censor", "cancer", "died", "died_after"))
table(from = rows$from, to = rows$to)
```

            to
    from     censor cancer died died_after
      cancer     12      0    0        103
      none      409    115  860          0

``` r
# (s0) is the first box: alive, no cancer
aj <- survfit(Surv(start, stop, to) ~ 1, data = rows, id = id)
boxes <- summary(aj, times = c(10, 20) * 12)
share <- boxes$pstate
colnames(share) <- aj$states
round(100 * share, 1)
```

         (s0) cancer died died_after
    [1,] 40.4    1.2 53.2        5.2
    [2,] 17.6    1.1 72.4        8.8

``` r
# the first thing that happens: cancer, or death without it
mg$etime <- ifelse(mg$pstat == 1, mg$ptime, mg$futime)
mg$first <- factor(ifelse(mg$pstat == 1, 1, 2 * mg$death), 0:2,
                   c("censor", "cancer", "died"))
either <- survfit(Surv(etime / 12, first) ~ 1, data = mg)
ever <- summary(either, times = c(10, 20))
rownames(ever$pstate) <- c("10 years", "20 years")
round(100 * cbind(had_it = ever$pstate[, 2],
  low = ever$lower[, 2], high = ever$upper[, 2]), 1)
```

             had_it low high
    10 years    6.4 5.2  7.9
    20 years   10.0 8.2 12.1

``` r
round(100 * cbind(died_without = ever$pstate[, 3],
  low = ever$lower[, 3], high = ever$upper[, 3]), 1)
```

             died_without  low high
    10 years         53.2 50.5 56.0
    20 years         72.4 69.4 75.5

{{% /lectures/code %}}

## Draw the boxes first

Somebody can stay well, get the cancer, die after getting it, or die without
ever having it. First draw the places a person can be and the ways
between them.

<figure id="fig-boxes">
<img src="figures/fig-boxes-1.svg" alt="Three boxes. Alive without cancer, where all 1,384 people start, has an arrow to Alive with cancer, taken by 115 people, and an arrow to Dead, taken by 860. Alive with cancer has an arrow to Dead, taken by 103." loading="lazy">
<figcaption>Figure 1: Three places and three ways between them. The numbers count who took each way while watched, out of 1,384 people.</figcaption>
</figure>

Each box in <a href="#fig-boxes" class="quarto-xref">Figure 1</a> is a **state**, and each arrow a **transition**. At every
moment a person is in exactly one box. Such a drawing, with a rate on each arrow,
is a **multi-state model**.[^3]

Two arrows out of one box, with nothing beyond, is called **competing risks**,
and [Most Are Still Alive](/lectures/statistics/survival/) worked it by hand.
Here one box has a further way out. So the doctor's question becomes: of people
like these, what share is in each box ten years later?

{{% lectures/code %}}

``` r
where <- data.frame(x = c(0.75, 3.25, 2), y = c(3, 3, 0.9),
  label = c("Alive,\nno cancer", "Alive with\ncancer", "Dead"))
ways <- data.frame(x = c(1.4, 0.8, 3.2), y = c(3, 2.55, 2.55),
  xend = c(2.6, 1.75, 2.25), yend = c(3, 1.2, 1.2))
counts <- data.frame(x = c(2, 1.27, 2.73), y = c(3, 1.87, 1.87),
  label = c(sum(mg$pstat), sum(mg$death == 1 & mg$pstat == 0),
            sum(mg$death == 1 & mg$pstat == 1)))
ggplot(where, aes(x, y)) +
  geom_segment(data = ways, aes(xend = xend, yend = yend),
    arrow = arrow(length = unit(3.5, "mm"), type = "closed"),
    linewidth = 0.7, colour = "#484d54") +
  geom_label(aes(label = label), fill = "#cfe6e7",
    label.padding = unit(0.7, "lines")) +
  geom_label(data = counts, aes(label = label),
             label.size = 0) +
  coord_cartesian(xlim = c(0, 4), ylim = c(0.5, 3.4)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Six people, followed box by box

Many records stop before ten years, so we cannot simply count heads.
So picture the first box as a jug holding all the water. Each time somebody
moves, the arrow pours off a fraction of what is left in that box: those who
moved, divided by those then in its room, the people watched there. <a href="#fig-six" class="quarto-xref">Figure 2</a>
shows six real people, picked by hand.

<figure id="fig-six">
<img src="figures/fig-six-1.svg" alt="Six horizontal lines in months, people A to F. A is without cancer until month 29, then has cancer and dies at month 44. B dies at month 48 and C at month 60, both without cancer. D is last seen alive at month 72. E gets cancer at month 84 and is alive at month 120. F is without cancer and alive at month 120." loading="lazy">
<figcaption>Figure 2: Six people over ten years (120 months). A cross is a death, an open circle the last time somebody alive was seen.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
Where are the six after ten years?
<!--slot-->

Count the water in twelfths, all 12 in the first box.

1.  Month 29: A gets the cancer, one of 6 watched. Pour a sixth of
    the 12 into the cancer box.

    no cancer 10, cancer 2, dead 0

2.  Month 44: A dies, alone in that box, so all its water goes.

    no cancer 10, cancer 0, dead 2

3.  Month 48: B dies, one of 5 in the first box. A fifth of
    10 is 2.

    no cancer 8, cancer 0, dead 4

4.  Month 60: C dies, one of 4. A quarter of
    8 is 2.

    no cancer 6, cancer 0, dead 6

5.  Month 72: D's record stops. No water moves, but only E and F
    are watched now.

6.  Month 84: E gets the cancer, one of 2. Half of
    6 is 3.

    no cancer 3, cancer 3, dead 6

{{% lectures/result %}}

At ten years, 3/12 are alive without the cancer, 3/12 alive
with it and 6/12 dead. In all 5/12 had developed
it: A's 2 and E's 3.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{poured} = \text{water} \times \frac{\text{moved}}{\text{watched}}$$

The water is what the box holds just before the move.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

A record that stops moves no water. And whoever gets the cancer joins the second
room only then, the [late entry](/lectures/survival-analysis/truncation/) of the last
chapter. This way of pouring is the **Aalen-Johansen
estimate**, and with a single arrow it is the
[Kaplan-Meier curve](/lectures/survival-analysis/curves/).

{{% lectures/deeper %}}
The rows, the ties, and the estimator in base R
<!--slot-->

**Rows.** Each stay in a box is one row: when it began, when it ended, and where
the person went. Somebody who got the cancer has two rows. `survfit` reads them
as a multi-state problem because the outcome is a factor whose first level means
"no move", and `id` ties the rows of one person together.

**Ties.** For 9 people the cancer is recorded in the same month as
the death, and nobody can stay zero months in a box. The package's own guide
notes that some such cancers were found at autopsy.[^4] We count them as
having had it, half a month before death. That choice is ours. Putting it a tenth of a
month before instead moves no share at ten or twenty years.

The same pouring over all the rows, without the package:

It gives the same shares as `survfit`, to within rounding in the computer.

With \(p(t)\) the row of shares in the boxes, the estimate is a product of
matrices over the times \(t_i\) at which somebody moves:

$$p(t) = p(0) \prod_{t_i \le t} \left( I + dA(t_i) \right)$$

Entry \((g, h)\) of \(dA(t_i)\) is the number who move from box \(g\) to box
<span class="lc-nowrap">\(h\),</span> divided by the number in box \(g\) just before. Each diagonal entry is
minus the rest of its row, and \(I\) is the identity.

**A truth to recover.** These people are **simulated**. Watching stops at a
random time, and we choose the yearly rates ourselves: for the cancer, for death
without it and for death after it.

With yearly rates of 0.01 for the cancer, 0.08 for death without it and 0.4
after it, the true share who get the cancer within 20 years is
9.3 in 100. Aalen-Johansen finds 9.4.
One minus Kaplan-Meier says 18.9, close to the
18.1 of a world where nobody dies first.

{{% lectures/code %}}

``` r
other <- rows
moved_ties <- mg$id[same]
a1 <- other$id %in% moved_ties & other$from == "none"
a2 <- other$id %in% moved_ties & other$from == "cancer"
other$stop[a1] <- other$stop[a1] + 0.4
other$start[a2] <- other$start[a2] + 0.4
tenth <- survfit(Surv(start, stop, to) ~ 1, data = other, id = id)
max(abs(summary(tenth, times = c(120, 240))$pstate - share))
```

    [1] 0

``` r
moments <- sort(unique(rows$stop[rows$to != "censor"]))
now <- c(1, 0, 0, 0) # none, cancer, died, died after it
path <- matrix(0, length(moments), 4)
for (k in seq_along(moments)) {
  t <- moments[k]
  watched <- rows$start < t & rows$stop >= t
  left <- rows$to[rows$stop == t]
  none <- sum(watched & rows$from == "none")
  sick <- sum(watched & rows$from == "cancer")
  onset <- now[1] * sum(left == "cancer") / none
  death <- now[1] * sum(left == "died") / none
  after <- 0
  if (sick > 0) {
    after <- now[2] * sum(left == "died_after") / sick
  }
  now <- now + c(-onset - death, onset - after, death, after)
  path[k, ] <- now
}
mine <- t(sapply(c(120, 240), function(m) {
  path[max(which(moments <= m)), ]
}))
rbind(by_hand = 100 * mine[1, ], survfit = 100 * share[1, ])
```

                (s0)   cancer     died died_after
    by_hand 40.44601 1.205167 53.18177    5.16705
    survfit 40.44601 1.205167 53.18177    5.16705

``` r
max(abs(mine - share)) # both times
```

    [1] 3.885781e-16

``` r
# SIMULATED people; a, b, c are the three yearly rates
set.seed(11)
n <- 20000
a <- 0.01; b <- 0.08; c3 <- 0.4
leave <- rexp(n, a + b)
ill_sim <- runif(n) < a / (a + b)
death <- leave + ifelse(ill_sim, rexp(n, c3), 0)
stop_watch <- runif(n, 5, 30)
first_at <- pmin(leave, stop_watch)
what <- factor(ifelse(leave > stop_watch, 0,
  ifelse(ill_sim, 1, 2)), 0:2, c("censor", "cancer", "died"))
fit <- survfit(Surv(first_at, what) ~ 1)
km <- survfit(Surv(first_at, what == "cancer") ~ 1)
rbind(
  truth = a / (a + b) * (1 - exp(-(a + b) * c(10, 20))),
  aalen_johansen = summary(fit, times = c(10, 20))$pstate[, 2],
  one_minus_km = 1 - summary(km, times = c(10, 20))$surv,
  no_other_death = 1 - exp(-a * c(10, 20)))
```

                         [,1]       [,2]
    truth          0.06593670 0.09274457
    aalen_johansen 0.06414797 0.09382335
    one_minus_km   0.09284108 0.18934709
    no_other_death 0.09516258 0.18126925

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# six real people, picked by hand
pick <- c(56, 627, 923, 715, 749, 532)
six <- mg[match(pick, mg$id), ]
six$who <- LETTERS[1:6]
six[, c("who", "age", "found", "futime", "pstat", "death")]
```

        who age found futime pstat death
    56    A  78    29     44     1     1
    627   B  57    48     48     0     1
    923   C  60    60     60     0     1
    715   D  62    72     72     0     0
    749   E  60    84    122     1     1
    532   F  60   122    122     0     0

``` r
six_rows <- rows[rows$id %in% pick, ]
six_aj <- survfit(Surv(start, stop, to) ~ 1, data = six_rows,
                  id = id)
# the water in twelfths, after each move
moves <- c(29, 44, 48, 60, 84)
water <- 12 * summary(six_aj, times = moves)$pstate
colnames(water) <- six_aj$states
round(cbind(month = moves, water), 2)
```

         month (s0) cancer died died_after
    [1,]    29   10      2    0          0
    [2,]    44   10      0    0          2
    [3,]    48    8      0    2          2
    [4,]    60    6      0    4          2
    [5,]    84    3      3    4          2

``` r
letters6 <- factor(six$who, rev(six$who))
until <- pmin(six$futime, 120)
onset <- ifelse(six$pstat == 1, six$found, until)
bits <- rbind(
  data.frame(who = letters6, from = 0, to = onset,
             box = "No cancer"),
  data.frame(who = letters6, from = onset, to = until,
             box = "Cancer")[six$pstat == 1, ])
ends <- data.frame(who = letters6, at = until,
  end = ifelse(six$death == 1 & six$futime <= 120, "Died",
               "Alive"))[six$futime <= 120, ]
ggplot(bits, aes(y = who)) +
  geom_segment(aes(x = from, xend = to, yend = who,
                   colour = box, linewidth = box)) +
  geom_point(data = ends, aes(at, shape = end), size = 3.5,
             stroke = 1.5, colour = "#161c26") +
  geom_vline(xintercept = 120, linetype = "dashed") +
  scale_colour_manual(values = c("No cancer" = "#0f7981",
                                 "Cancer" = "#8a4b00")) +
  scale_linewidth_manual(values = c("No cancer" = 1.2,
                                    "Cancer" = 3)) +
  scale_shape_manual(values = c(Alive = 1, Died = 4)) +
  scale_x_continuous(breaks = seq(0, 120, 24)) +
  labs(x = "Months since the finding", y = NULL, colour = NULL,
       linewidth = NULL, shape = NULL)
```

{{% lectures/then %}}
The rows, the ties, and the estimator in base R
{{% /lectures/then %}}
{{% /lectures/code %}}

## Where the people are after ten years

Now pour with all 1,384.

{{% lectures/table id="tbl-where" %}}

<div class="table-scroll">

| Where                | 10 years | 20 years |
|:---------------------|---------:|---------:|
| Alive, no cancer     |       40 |       18 |
| Alive with cancer    |        1 |        1 |
| Died after having it |        5 |        9 |
| Died without it      |       53 |       72 |

</div>

<!--slot-->
Table 1: Where 100 people are, after the finding. Rounded, so a column may not add to exactly 100.
{{% /lectures/table %}}
<figure id="fig-states">
<img src="figures/fig-states-1.svg" alt="Stacked areas over 20 years. The top band, alive without cancer, shrinks from 100 to 18 percent. The grey band below, died without cancer, grows to 72 percent. At the bottom, a thin band alive with cancer stays near 1 percent, and the band died after cancer grows to 9 percent." loading="lazy">
<figcaption>Figure 3: Every year in between. The bottom two bands together are everybody who has had the cancer.</figcaption>
</figure>
{{% lectures/keynumber %}}
6 in 100
<!--slot-->

had developed the cancer ten years after the finding (95% confidence interval
5 to 8). By then
53 in 100 had died without ever having it.

{{% /lectures/keynumber %}}

Of 100 people like these, ten years on,
40 were alive without the cancer,
1 was alive with it, and
58 had died. By twenty years
10 had developed it
(8 to 12) and
72 had died without it.

"How many get it?" and "how many are living with it?" have different answers. A
clinic planning its chairs needs the second.

Over the whole first 20 years, a person spent on average
9.2 years alive without
the cancer and about
3 months alive with it. The
remaining 10.5
years came after death. These are
the areas of the bands, as in [months alive within a
horizon](/lectures/survival-analysis/non-proportional/). The
3 months are an average over
everybody, not how long somebody with the cancer lives.

{{% lectures/code %}}

``` r
monthly <- summary(aj, times = 0:240)$pstate
kinds <- c("Alive, no cancer", "Died without it",
           "Died after it", "Alive with cancer")
stack <- data.frame(years = rep(0:240 / 12, 4),
  share = 100 * c(monthly[, c(1, 3, 4, 2)]),
  box = factor(rep(kinds, each = 241), kinds))
ggplot(stack, aes(years, share, fill = box)) +
  geom_area() +
  scale_fill_manual(values = c("#cfe6e7", "#b9bcbf",
                               "#d99a4e", "#5c3200")) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = "Years since the finding", y = "Share (%)",
       fill = NULL)
```

{{% /lectures/code %}}

## One curve says too many

A shortcut tempts. Draw a Kaplan-Meier curve for the cancer alone,
and treat everybody who dies without it as a record that stopped. <a href="#fig-km" class="quarto-xref">Figure 4</a> puts one minus that curve
beside the pouring.

<figure id="fig-km">
<img src="figures/fig-km-1.svg" alt="Two rising step curves over 20 years. One minus Kaplan-Meier climbs to 10 percent at 10 years and 21 percent at 20. The Aalen-Johansen curve lies below it, at 6 percent at 10 years and 10 percent at 20." loading="lazy">
<figcaption>Figure 4: The share who have had the cancer, two ways. The upper curve answers a question about a world without other deaths.</figcaption>
</figure>
{{% lectures/walkthrough id="2" %}}
How many of the six get the cancer, by the shortcut?
<!--slot-->

The shortcut tracks one thing: the share still "without the cancer".

1.  Month 29: A gets it, one of 6.

    share without: 5/6

2.  Months 44 to 72: B and C die, D's record stops.
    All three are treated alike, as lost from view. Only E and F are left.

3.  Month 84: E gets it, one of 2.

    5/6 × 1/2 = 5/12

{{% lectures/result %}}

The shortcut says 7/12 had the cancer, or
58 in 100. The pouring said 5/12, or
42.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
six_km <- survfit(Surv(etime, first == "cancer") ~ 1,
                  data = mg[mg$id %in% pick, ])
without <- summary(six_km, times = c(29, 84))$surv
round(c(month_29 = without[1], month_84 = without[2],
        had_it = 1 - without[2]), 3)
```

    month_29 month_84   had_it 
       0.833    0.417    0.583 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The shortcut hands the future of B and C, who had died, to E and F, cancers and
all. In the whole file it says 9.5 in 100 at ten years, not
6.4, and 21 at twenty, not
10. The clinic's later report gives this kind of figure
too, and labels it plainly: "without accounting for death due to competing
causes".

{{% lectures/takeaway %}}

To say where people will be, follow all the arrows at once. Leaving one out
moves its people into the others.

{{% /lectures/takeaway %}}

This settles a debt. [The Baseline Nobody Needs](/lectures/survival-analysis/cox/)
stopped the watch at a new liver, and left the competing ending to this chapter.

Ten years after joining that trial, of 100 patients 53 had died with their
own liver, 8 had received a new one and 39 were
alive with their own. The shortcut would say 56 died and
11 got a liver.

{{% lectures/code %}}

``` r
tempting <- survfit(Surv(etime / 12, first == "cancer") ~ 1,
                    data = mg)
wrong <- summary(tempting, times = c(10, 20))
round(100 * cbind(one_minus = 1 - wrong$surv,
  low = 1 - wrong$upper, high = 1 - wrong$lower,
  aalen_johansen = ever$pstate[, 2]), 1)
```

             one_minus  low high aalen_johansen
    10 years       9.5  7.4 11.6            6.4
    20 years      21.0 15.5 26.0           10.0

``` r
grid <- seq(0, 20, 1 / 12)
two <- c("One minus Kaplan-Meier", "Aalen-Johansen")
lines2 <- data.frame(years = rep(grid, 2),
  share = 100 * c(
    1 - summary(tempting, times = grid)$surv,
    summary(either, times = grid)$pstate[, 2]),
  how = factor(rep(two, each = length(grid)), two))
ggplot(lines2, aes(years, share, colour = how)) +
  geom_step(aes(linetype = how), linewidth = 0.9) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("longdash", "solid")) +
  labs(x = "Years since the finding", y = "Had the cancer (%)",
       colour = NULL, linetype = NULL)
```

{{% lectures/then %}}
How many of the six get the cancer, by the shortcut?
{{% /lectures/then %}}

``` r
liver <- pbc[!is.na(pbc$trt), ] # the 312 of the trial
liver$end <- factor(liver$status, 0:2,
                    c("censor", "liver", "died"))
livers <- survfit(Surv(time / 365.25, end) ~ 1, data = liver)
ten <- summary(livers, times = 10)$pstate[1, ]
short <- sapply(c(liver = 1, died = 2), function(k) {
  fit <- survfit(Surv(time / 365.25, status == k) ~ 1,
                 data = liver)
  1 - summary(fit, times = 10)$surv
})
round(100 * c(alive = ten[1], liver = ten[2], died = ten[3]), 1)
```

    alive liver  died 
     39.0   7.9  53.0 

``` r
round(100 * short, 1)
```

    liver  died 
     11.0  56.1 

{{% /lectures/code %}}

## Each arrow has its own speed

Each arrow has its own [hazard](/lectures/survival-analysis/hazard/), the rate at which
those still in its box take it.

{{% lectures/table id="tbl-rates" %}}

<div class="table-scroll">

| Arrow               | Per 100 a year | 95% interval |
|:--------------------|---------------:|-------------:|
| No cancer to cancer |            1.1 |   0.9 to 1.3 |
| No cancer to dead   |            8.0 |   7.4 to 8.5 |
| Cancer to dead      |           39.6 | 32.3 to 48.0 |

</div>

<!--slot-->
Table 2: Moves for every 100 people watched for one year in the box where the arrow starts.
{{% /lectures/table %}}

About 1 in 100 a year get the cancer, as the clinic's doctors
reported. Twenty years at that pace sounds like
21 in 100. The answer was
10, because people leave that box by the other arrow
more than 7 times as fast.

{{% lectures/code %}}

``` r
years_in <- tapply(rows$stop - rows$start, rows$from, sum) / 12
moved <- table(rows$to)[c("cancer", "died", "died_after")]
spent <- years_in[c("none", "none", "cancer")]
speed <- t(mapply(function(x, t) {
  p <- poisson.test(x, t)
  100 * c(p$estimate, p$conf.int)
}, as.vector(moved), as.vector(spent)))
colnames(speed) <- c("rate", "low", "high")
rownames(speed) <- names(moved)
round(speed, 1)
```

               rate  low high
    cancer      1.1  0.9  1.3
    died        8.0  7.4  8.5
    died_after 39.6 32.3 48.0

{{% /lectures/code %}}

## Older, riskier, and less likely to get it

A [Cox model](/lectures/survival-analysis/cox/) can be fitted to each arrow, with its own
hazard ratios, each taken to be steady over the years. We take age, sex, and the amount of the protein on the blood test,
in grams per tenth of a litre.

<figure id="fig-arrows">
<img src="figures/fig-arrows-1.svg" alt="Three panels of points with intervals. From no cancer to cancer, the protein, 2.4, far to the right; age, 1.2, just right of 1; men, 1.0, on 1. From no cancer to dead, age 1.9 and men 1.5 to the right, the protein 0.94 near 1. From cancer to dead, age 1.5 to the right, men and protein near 1 with wide intervals." loading="lazy">
<figcaption>Figure 5: Hazard ratios for each arrow, with 95% confidence intervals. A point to the right of the line at 1 means that the arrow is taken faster.</figcaption>
</figure>

In <a href="#fig-arrows" class="quarto-xref">Figure 5</a>, one gram more of the protein went with 2.4 times
the hazard of the cancer (1.7 to 3.4) and no clear difference in that of
death. Men died sooner, but got the cancer at about the rate of women
(1.00, 0.69 to 1.44). Age is the odd one. Ten years more went with a little more hazard of
the cancer (1.18, 1.03 to 1.35) and much more of death without
it (1.9).

So is an 80-year-old more likely to get it than a 60-year-old? Ask the models
about two men with 1.2 g of the protein.

{{% lectures/table id="tbl-ages" %}}

<div class="table-scroll">

| Two men                          | Aged 60 | Aged 80 |
|:---------------------------------|--------:|--------:|
| Hazard of the cancer             |       1 |     1.4 |
| Had it by 20 years, per 100      |      10 |       6 |
| Died without it by then, per 100 |      55 |      91 |

</div>

<!--slot-->
Table 3: Two men, from the models fitted to each arrow.
{{% /lectures/table %}}

At any moment, among those alive without it, the older man is if anything more
likely to get the cancer. Over twenty years he is less likely to, because death
usually reaches him first.

{{% lectures/takeaway %}}

A hazard says how fast an arrow is taken by those still in the box. How many ever
take it depends on the other arrows too.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Cause-specific hazards against the subdistribution hazard
<!--slot-->

The ratios above are **cause-specific**: at each time, those who have died leave
the risk set. Call \(h_1\) the hazard of the cancer and \(h_2\) that of death
without it. The share who have had the cancer by time \(t\) is

$$F_1(t) = \int_0^t S(u)\, h_1(u)\, du$$

where \(S(u) = \exp\{-\int_0^u (h_1 + h_2)\}\) is the share still in the first
box. Raise \(h_1\) a little and \(h_2\) a lot, and \(S\) falls so fast that
\(F_1\) ends lower.

The **subdistribution hazard** of Fine and Gray is tied to \(F_1\)
itself:[^5]

$$\lambda_1(t) = -\frac{d}{dt} \ln\{1 - F_1(t)\}$$

Its risk set keeps those who died without the cancer, as people who will now
never get it. [Most Are Still Alive](/lectures/statistics/survival/) introduces
it. Here the two kinds of ratio part company for age.

Ten years of age multiply the hazard of the cancer by 1.18 and its
subdistribution hazard by 0.84 (0.76 to 0.94). For the
protein, which hardly touches death, both are 2.4. For men
the subdistribution ratio is 0.81 (0.57 to 1.15).

A cause-specific ratio is the one to study what drives the disease. A
subdistribution ratio is about who ends up with it. It is no hazard that any
living person faces, and it moves when the *other* arrow changes. Report every
arrow, and the shares.[^6]

The file shows the same without any model.

Those 75 or older got the cancer at 1.1 per 100 a year, those
under 65 at 1.0. Yet within 20 years
9 and 13 in 100 had developed
it.

{{% lectures/code %}}

``` r
weighted <- finegray(Surv(etime, first) ~ ., data = mg,
                     etype = "cancer")
sub <- coxph(Surv(fgstart, fgstop, fgstatus) ~ I(age / 10) +
             sex + mspike, data = weighted, weights = fgwt)
sub_hr <- summary(sub)$conf.int[, c(1, 3, 4)]
both <- cbind(cause = hr[1:3, 1], subd = sub_hr[, 1],
              low = sub_hr[, 2], high = sub_hr[, 3])
rownames(both) <- c("age", "male", "protein")
round(both, 2) # low and high belong to subd
```

            cause subd  low high
    age      1.18 0.84 0.76 0.94
    male     1.00 0.81 0.57 1.15
    protein  2.42 2.43 1.82 3.25

``` r
mg$group <- cut(mg$age, c(0, 64, 74, Inf),
                c("under 65", "65 to 74", "75 or older"))
by_age <- survfit(Surv(etime / 12, first) ~ group, data = mg)
twenty <- summary(by_age, times = 20, extend = TRUE)
pace <- 100 * tapply(mg$first == "cancer", mg$group, sum) /
  tapply(mg$etime / 12, mg$group, sum)
round(cbind(per_100_a_year = pace,
  had_it_by_20 = 100 * twenty$pstate[, 2]), 1)
```

                per_100_a_year had_it_by_20
    under 65               1.0         12.5
    65 to 74               1.1         11.7
    75 or older            1.1          9.1

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
with_traits <- merge(rows,
  mg[, c("id", "age", "sex", "mspike")], by = "id")
arrows <- coxph(Surv(start, stop, to) ~ I(age / 10) + sex +
                mspike, data = with_traits, id = id)
hr <- summary(arrows)$conf.int[, c(1, 3, 4)]
round(hr, 2)
```

                  exp(coef) lower .95 upper .95
    I(age/10)_1:2      1.18      1.03      1.35
    sexM_1:2           1.00      0.69      1.44
    mspike_1:2         2.42      1.74      3.37
    I(age/10)_1:3      1.92      1.78      2.07
    sexM_1:3           1.48      1.29      1.68
    mspike_1:3         0.94      0.83      1.06
    I(age/10)_2:4      1.53      1.17      1.99
    sexM_2:4           1.06      0.67      1.68
    mspike_2:4         0.93      0.66      1.30

``` r
panel <- c("No cancer to cancer", "No cancer to dead",
           "Cancer to dead")
traits <- c("10 years older", "Man, not woman",
            "1 g more protein")
forest <- data.frame(
  arrow = factor(rep(panel, each = 3), panel),
  trait = factor(rep(traits, 3), rev(traits)),
  ratio = hr[, 1], low = hr[, 2], high = hr[, 3])
ggplot(forest, aes(ratio, trait)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = trait),
               linewidth = 0.9, colour = "#0f7981") +
  geom_point(size = 3) +
  facet_wrap(~arrow, ncol = 1) +
  scale_x_continuous(transform = "log2",
                     breaks = c(0.75, 1, 1.5, 2, 3)) +
  labs(x = "Hazard ratio", y = NULL)
```

``` r
steady <- coxph(Surv(etime, first) ~ age + sex + mspike,
                data = mg, id = id)
two <- data.frame(age = c(60, 80), sex = "M", mspike = 1.2)
later <- summary(survfit(steady, newdata = two),
                 times = 240)$pstate
later <- matrix(later, nrow = 2,
  dimnames = list(c("age 60", "age 80"),
                  c("none", "had_it", "died_without")))
round(100 * later, 1)
```

           none had_it died_without
    age 60 34.3   10.5         55.2
    age 80  2.9    6.1         91.0

``` r
b <- coef(steady)[[1]]
se <- sqrt(vcov(steady)[1, 1])
old_hr <- exp(20 * (b + c(0, -1.96, 1.96) * se))
round(old_hr, 2) # 20 years older, hazard of the cancer
```

    [1] 1.39 1.06 1.82

{{% lectures/then %}}
Cause-specific hazards against the subdistribution hazard
{{% /lectures/then %}}
{{% /lectures/code %}}

## Does the box remember?

Our pouring assumed that everybody in a box is alike for what comes
next, however they got there and however long they have been in it. Think of a
board game, where the next throw depends on the square and not on your route to
it. This is the **Markov** assumption, with one addition here: the danger may also
change with the years since the finding. The health economics course builds a
whole model on such a game, in [A Thousand Patients Who Do Not
Exist](/lectures/health-economics/model/).

For the cancer box that is odd. Take two people alive with the
cancer ten years after the finding. One learnt of it last month, the other eight
years ago. The rule gives them the same forecast.

In the first six months after the cancer was found, a cut chosen after looking,
the danger of
death was 2.2 times the later danger, among people equally
long past the first finding (95% confidence interval 1.4 to 3.6).
Part of that comes from the 9 whose cancer was recorded only in the
month they died. Without them it is 1.5
(0.9 to 2.6).

When the danger depends on the time since the move, **restart the clock**: count
from the day the cancer was found.

<figure id="fig-after">
<img src="figures/fig-after-1.svg" alt="A falling step curve of the share still alive against years since the cancer was found, with a band. It falls steeply, to half at 1.7 years and to 45 percent at two years, and to about 10 percent at five years." loading="lazy">
<figcaption>Figure 6: All 115 people who got the cancer, with the clock restarted on the day it was found. The band is a 95% confidence interval.</figcaption>
</figure>

Half had died 20 months after
that day (95% confidence interval
14 to
29), and
45 in 100 were alive after two years. These people were
diagnosed long ago. This is no forecast for anybody told the same today.

The shares in the boxes barely move. At ten years the share alive with the
cancer is 1.2 in 100 with the clock running
on, and 1.4 with it restarted. For one person who has just
moved, choose the clock that the danger follows.

{{% lectures/deeper %}}
Testing the Markov assumption, and restarting the clock
<!--slot-->

In the arrow from cancer to death, two clocks are possible. **Clock forward**:
the hazard depends on the time \(t\) since the finding. **Clock reset**: it
depends on the time \(t - T\) since the cancer, found at <span class="lc-nowrap">\(T\).</span> A Markov model
allows only the first.

The test is to keep the forward clock, with people joining the box by [late
entry](/lectures/survival-analysis/truncation/), and add something from the past as a
covariate. If it matters, the box remembers. The first try, above, was whether
the cancer is less than half a year old. Another is the month at which it was
found.

A later arrival in the box, by one year, goes with 1.08 times
the hazard (0.98 to 1.18): no clear sign, with 103 deaths. The
first six months do stand out, unless the ties are left out.

**Shares with a restarted clock.** To be alive with the cancer at <span class="lc-nowrap">\(t\),</span> one must
have entered at some earlier \(u\) and then lasted <span class="lc-nowrap">\(t - u\):</span>

$$P_{\text{ill}}(t) =
  \sum_{u \le t} \Delta F_1(u)\, S_2(t - u)$$

Here \(P_{\text{ill}}(t)\) is the share alive with the cancer at <span class="lc-nowrap">\(t\),</span>
\(\Delta F_1(u)\) is the share of the starting group who entered at <span class="lc-nowrap">\(u\),</span>
and \(S_2\) is the curve of <a href="#fig-after" class="quarto-xref">Figure 6</a>.

The shares hardly differ. That is no accident: the Aalen-Johansen shares remain
right even when the Markov assumption fails, provided that people whose records
stop are no different from the others.[^7] What fails is a forecast *from* a
box. One cure for that is a **landmark**: take only those in the box on a chosen
day, and pour from there.[^8]

For somebody alive with the cancer ten years after the finding, the chance of
being alive two years on is 64 in 100 from the
14 who were in that box then (44 to
95), and 53 by the Markov rule, which
also uses those who arrived later. So few cannot tell the two apart.

{{% lectures/code %}}

``` r
when <- coxph(Surv(onset, end, death) ~ found, data = ill)
per_year <- exp(12 * c(coef(when), confint(when)))
round(per_year, 2)
```

    found             
     1.08  0.98  1.18 

``` r
there <- ill[ill$onset <= 10 & ill$end > 10, ]
mark <- summary(survfit(Surv(onset, end, death) ~ 1,
  data = there, start.time = 10), times = 12)
all_later <- summary(survfit(Surv(onset, end, death) ~ 1,
  data = ill, start.time = 10), times = 12)
round(100 * rbind(
  landmark = c(mark$surv, mark$lower, mark$upper),
  markov = c(all_later$surv, all_later$lower, all_later$upper)))
```

             [,1] [,2] [,3]
    landmark   64   44   95
    markov     53   35   80

``` r
nrow(there)
```

    [1] 14

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ill$onset <- ill$found / 12
ill$end <- ill$futime / 12
# is the danger higher in the first half year with the cancer?
recent <- function(d) {
  coxph(Surv(onset, end, death) ~ tt(found / 12), data = d,
        tt = function(x, t, ...) as.numeric(t - x < 0.5))
}
new_all <- recent(ill)
new_seen <- recent(ill[ill$ptime < ill$futime, ])
early <- rbind(all = summary(new_all)$conf.int[, c(1, 3, 4)],
  without_ties = summary(new_seen)$conf.int[, c(1, 3, 4)])
round(early, 2)
```

                 exp(coef) lower .95 upper .95
    all               2.19      1.35      3.56
    without_ties      1.51      0.87      2.63

``` r
ill$since <- (ill$futime - ill$found) / 12
after <- survfit(Surv(since, death) ~ 1, data = ill)
after
```

    Call: survfit(formula = Surv(since, death) ~ 1, data = ill)

           n events median 0.95LCL 0.95UCL
    [1,] 115    103   1.67    1.17    2.42

``` r
two_years <- summary(after, times = 2)
round(100 * c(alive_at_2 = two_years$surv,
  low = two_years$lower, high = two_years$upper))
```

    alive_at_2        low       high 
            45         37         55 

``` r
steps <- data.frame(years = c(0, after$time),
  alive = 100 * c(1, after$surv),
  low = 100 * c(1, after$lower),
  high = 100 * c(1, after$upper))
ggplot(steps[steps$years <= 8, ], aes(years, alive)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#8a4b00",
              alpha = 0.18) +
  geom_step(colour = "#8a4b00", linewidth = 0.9) +
  geom_hline(yintercept = 50, linetype = "dotted") +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Years since the cancer was found",
       y = "Still alive (%)")
```

``` r
entered <- diff(c(0, either$pstate[, 2])) # who entered when
u <- either$time
still <- stepfun(after$time, c(1, after$surv))
restarted <- sapply(c(5, 10, 20), function(t) {
  sum(entered[u <= t] * still(t - u[u <= t]))
})
forward <- summary(aj, times = c(5, 10, 20) * 12)$pstate[, 2]
clocks <- rbind(forward, restarted)
colnames(clocks) <- c("5 yr", "10 yr", "20 yr")
round(100 * clocks, 2)
```

              5 yr 10 yr 20 yr
    forward   1.60  1.21  1.15
    restarted 1.34  1.36  0.91

{{% lectures/then %}}
Testing the Markov assumption, and restarting the clock
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

"Will it turn into cancer?" For people like these, the answer is a set of shares.
Ten years after the finding, 6 in 100 had developed it and
53 had died without it.

These shares describe people found at one clinic between 1960 and 1994, with the
care of that time. They take for granted that people whose records stop fared like those still watched. A cancer is dated to
the day it was found, though it [began earlier](/lectures/survival-analysis/truncation/).
And nothing here tells one person what will happen to them.

{{% lectures/deeper %}}
Checks, intervals for the years, and a sentence for a paper
<!--slot-->

**Proportional hazards**, arrow by arrow, as in [What the Residuals
Say](/lectures/survival-analysis/checks/). The models leave out the
11 people with no protein value.

The test finds one breach: age on the arrow to death without cancer. Its ratio
of 1.92 is an average over the follow-up, and the shares for the
two men above lean on it.

**Robust intervals.** With `id` given, `coxph` reports robust intervals,
since one person can give several rows.

**Intervals for the years in a box** come from the
[bootstrap](/lectures/statistics/bootstrap/): draw people at random with
replacement, keep all the rows of each, and repeat.

The 95% intervals for the years within 20 are 8.8 to
9.6 alive without the cancer, 2 to
4 months alive with it, and 10.1 to
11.0 dead.

**For a paper.** "Progression to a plasma cell malignancy and death were analysed
with a multi-state model (no malignancy, malignancy, death). State probabilities
were estimated by Aalen-Johansen; death without malignancy was treated as a
competing event, not censored. At 10 years the cumulative incidence of
malignancy was 6.4% (95% confidence interval
5.2 to 7.9). Each
transition had its own Cox model." Give the numbers of each transition, how ties
were broken, and which clock each arrow used.

{{% lectures/code %}}

``` r
cox.zph(arrows)
```

                    chisq df       p
    I(age/10)_1:2  2.4884  1    0.11
    sex_1:2        0.8718  1    0.35
    mspike_1:2     0.1393  1    0.71
    I(age/10)_1:3 28.5543  1 9.1e-08
    sex_1:3        0.9917  1    0.32
    mspike_1:3     0.2534  1    0.61
    I(age/10)_2:4  0.0375  1    0.85
    sex_2:4        0.0890  1    0.77
    mspike_2:4     0.2124  1    0.64
    GLOBAL        33.8050  9 9.7e-05

``` r
set.seed(1)
years <- replicate(200, {
  draw <- sample(nrow(mg), replace = TRUE)
  pieces <- split(rows, rows$id)[as.character(mg$id[draw])]
  again <- do.call(rbind, Map(function(d, new) {
    d$id <- new
    d
  }, pieces, seq_along(draw)))
  fit <- survfit(Surv(start, stop, to) ~ 1, data = again,
                 id = id)
  stay <- summary(fit, rmean = 240)$table[, "rmean"] / 12
  c(none = stay[[1]], with_it = stay[[2]],
    dead = stay[[3]] + stay[[4]])
})
band <- apply(years, 1, quantile, c(0.025, 0.975))
round(band, 2)
```

          none with_it  dead
    2.5%  8.81    0.18 10.13
    97.5% 9.61    0.32 10.96

{{% /lectures/code %}}
{{% /lectures/deeper %}}

"And my other patient," says the doctor. "Fourth infection this year. Which box
is that?" Our cancer box is entered once, and death only once. Infections come,
go and come back. That is [It Came Back](/lectures/survival-analysis/recurrent/).

[^1]: Kyle, R. A., Therneau, T. M., Rajkumar, S. V., Offord, J. R.,
    Larson, D. R., Plevak, M. F., & Melton, L. J. (2002). A long-term study of
    prognosis in monoclonal gammopathy of undetermined significance. *New England
    Journal of Medicine*, 346(8), 564-569.
    <https://doi.org/10.1056/NEJMoa01133202> The records used here are in the R
    package `survival` as `mgus2`.

[^2]: Kyle, R. A., Larson, D. R., Therneau, T. M., Dispenzieri, A., Kumar,
    S., Cerhan, J. R., & Rajkumar, S. V. (2018). Long-term follow-up of
    monoclonal gammopathy of undetermined significance. *New England Journal of
    Medicine*, 378(3), 241-249. <https://doi.org/10.1056/NEJMoa1709974>

[^3]: Putter, H., Fiocco, M., & Geskus, R. B. (2007). Tutorial in
    biostatistics: competing risks and multi-state models. *Statistics in
    Medicine*, 26(11), 2389-2430. <https://doi.org/10.1002/sim.2712>

[^4]: Therneau, T., Crowson, C., & Atkinson, E. *Multi-state models and
    competing risks*, a guide that comes with the R package `survival`.
    <https://cran.r-project.org/package=survival>

[^5]: Fine, J. P., & Gray, R. J. (1999). A proportional hazards model for the
    subdistribution of a competing risk. *Journal of the American Statistical
    Association*, 94(446), 496-509.
    <https://doi.org/10.1080/01621459.1999.10474144>

[^6]: Latouche, A., Allignol, A., Beyersmann, J., Labopin, M., & Fine,
    J. P. (2013). A competing risks analysis should report results on all
    cause-specific hazards and cumulative incidence functions. *Journal of
    Clinical Epidemiology*, 66(6), 648-653.
    <https://doi.org/10.1016/j.jclinepi.2012.09.017>

[^7]: Datta, S., & Satten, G. A. (2001). Validity of the Aalen-Johansen
    estimators of stage occupation probabilities and Nelson-Aalen estimators of
    integrated transition hazards for non-Markov models. *Statistics &
    Probability Letters*, 55(4), 403-411.
    <https://doi.org/10.1016/S0167-7152(01)00155-9>

[^8]: Putter, H., & Spitoni, C. (2018). Non-parametric estimation of
    transition probabilities in non-Markov multi-state models: the landmark
    Aalen-Johansen estimator. *Statistical Methods in Medical Research*, 27(7),
    2081-2092. <https://doi.org/10.1177/0962280216674497>
