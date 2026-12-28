---
title: They Talk to Each Other
description: >-
  Measles in a German village in 1861, where each child's illness changed the
  chances of others. Three boxes, then 188 simulated children with homes and
  school classes, and what closing the classes does to the wave and what it does
  not.
date: 2024-11-30T00:00:00.000Z
weight: 170
tags:
  - health-policy
  - r
math: true
aliases:
  - /lectures/health-system/agents/
  - /lectures/health-system/agents/slide/
params:
  kind: lecture
---


"Everybody lived alone in that computer," says the health officer. We had just
given each simulated adult in
[our district](/lectures/health-systems/microsimulation/) a life of their own,
and what happened to one changed nothing for the next. "My villages are not like
that," the health officer goes on. "A family eats from one pot, news walks, and
some things pass from child to child."

We are [trying four options](/lectures/health-systems/whole/) against high blood
pressure on our simulated district of 20,399 adults. Blood pressure does not pass from one adult to another, so the
statistician suggests learning about contact from a record of 1861.

Late that year measles went through Hagelloch, a village in Germany. The record
holds 188 real children, each with a family, a school class, a house and the
day the child first felt ill.[^1] Among them 12 died.

{{% lectures/code %}}

``` r
measles <- read.csv("../../data/measles.csv")  # real, 1861
n <- nrow(measles)
measles$ill <- as.Date(measles$prodrome)       # first symptoms
first_day <- min(measles$ill)
start <- which.min(measles$ill)         # the child ill first
home <- as.integer(factor(measles$family))  # who lives together
# 1 first class, 2 second class, 3 too young for school
school <- match(measles$class,
                c("first", "second", "preschool"))
```

{{% /lectures/code %}}

## Each child on their own makes no wave

We count a child as ill for six days from the first symptoms. First we try the
method of the last model and give every child the same small chance
of falling ill each day, set so that half are ill by the same day as in 1861.

<figure id="fig-wave">
<img src="figures/fig-wave-1.svg" alt="Bars show few children ill through early November, then a steep rise to 85 at the start of December and a fall to almost none by the middle of the month. A dashed line for children living alone rises in the first few days to about 23 and then sinks slowly, with no peak." loading="lazy">
<figcaption>Figure 1: Children ill on each day: Hagelloch in 1861 (bars, real), and 188 children each on their own (dashed, computed). One child, ill in January, is off the picture.</figcaption>
</figure>

The real epidemic creeps for weeks, leaps, and stops (<a href="#fig-wave" class="quarto-xref">Figure 1</a>). The line for
children on their own rises in the first days and then slowly sinks. We could
bend the daily chance up and down until the line fitted the bars, but then we
would have drawn the wave ourselves. A model that knows of no school would also
say that closing one changes nothing. So the chance has to depend
on **how many others are ill today**.

{{% lectures/code %}}

``` r
days <- 0:200                    # days after the first child
# children ill on each day, from the day each one fell ill
ill_each_day <- function(onset) {
  sapply(days, function(k)
    sum(onset >= k - 5 & onset <= k, na.rm = TRUE))
}
real_onset <- as.numeric(measles$ill - first_day)
real_ill <- ill_each_day(real_onset)
# everybody alone: one fixed chance a day
q <- 1 - 0.5^(1 / median(real_onset))
new_alone <- n * q * (1 - q)^days
# the same count, from expected numbers of new cases
ill_from_new <- function(new) {
  sapply(days, function(k)
    sum(new[days >= k - 5 & days <= k]))
}
alone_ill <- ill_from_new(new_alone)
```

``` r
library(ggplot2)
date_axis <- scale_x_date(date_breaks = "2 weeks",
                          date_labels = "%e %b")
wave <- data.frame(date = first_day + days, real = real_ill,
                   alone = alone_ill)[days <= 55, ]
ggplot(wave, aes(date)) +
  geom_col(aes(y = real), width = 0.8) +
  geom_line(aes(y = alone), linetype = "dashed",
            colour = "#8a4b00", linewidth = 1.1) +
  annotate("text", x = first_day + 2, y = max(alone_ill) + 13,
           label = "each child alone", hjust = 0,
           colour = "#8a4b00") +
  annotate("text", x = first_day + 29, y = 76, hjust = 1,
           label = "1861", colour = "#0f7981") +
  date_axis +
  labs(x = NULL, y = "Children ill")
```

{{% /lectures/code %}}

## Three boxes

The classic answer sorts people into three boxes. A child is **susceptible**
(can still catch it), **infected** (has it) or **recovered** (cannot catch it
again). A model that counts people in boxes and moves them on is a
**compartment model**. This one, called **SIR** after its boxes, grew from work
published in 1927.[^2] Our clock is rough. A child infected today shows
nothing for a week, is ill and catching from day 8 to day 13, and is then immune.

What matters is the link between the boxes. Say ten children are ill, and each gives
a well child a chance of 1 in 100 today. The well child escapes all ten with 0.99
multiplied ten times, 0.90, so about 1 in
10 of the well is infected today. Soon they are ill too,
and the chance for the rest goes up. It is a
[reinforcing loop](/lectures/health-systems/feedback/), which stops when the first
box runs low.

In these boxes every child meets every other equally often, and the record lets
us check whether the children of Hagelloch did.

Somebody has since worked out who probably infected each of 184 children.
In 145 of these links the two children shared a home or a class,
although only about 17 in 100 of all pairs of children do.
The links are guesses, and whoever made them may well have looked at homes and
classes, so we do not lean on the exact figure.[^3] The two in a link fell
ill 10.4 days apart on average, inside the 8 to 13 days our
clock allows.

{{% lectures/code %}}

``` r
i <- which(!is.na(measles$infector))  # has a likely source
j <- measles$infector[i]
together <- home[i] == home[j] |
  (school[i] == school[j] & school[i] < 3)
same_home <- outer(home, home, "==")
same_class <- outer(school, school, "==") & school < 3
of_pairs <- mean((same_home | same_class)[upper.tri(same_home)])
c(lines = length(i), together = sum(together),
  of_pairs = of_pairs)
```

          lines    together    of_pairs 
    184.0000000 145.0000000   0.1658892 

``` r
# days from the source's first symptoms to the child's
gap <- as.numeric(measles$ill[i] - measles$ill[j])
mean(gap)
```

    [1] 10.3913

{{% /lectures/code %}}

## Give every child a home and a class

So we stop counting boxes and build the children one by one, each with a family,
a class if old enough, and a day of infection that may never come. This is an
**agent-based model**. Each agent, here a simulated child, has its own features
and acts on others by set rules.[^4]

The rules need three numbers. Each is the chance that one ill child infects a
well one in a day.

- At home it is 25 in 100.
- In the same class it is 5 in 100.
- Anywhere in the village, home and class included, it is 8 in 10,000.

We chose these numbers, and nobody has estimated them.
[The Forecast and the Facts](/lectures/health-systems/trust/) tries fitting them
to the record.

<figure id="fig-circles">
<img src="figures/fig-circles-1.svg" alt="A map of the village with a dot for each child, clustered at their houses. One child is marked with a large black dot. Squares mark the few children of the same family at the same house. Triangles, scattered all over the village and joined to the child by thin lines, mark the classmates. All other children are small grey dots." loading="lazy">
<figcaption>Figure 2: Around one child: 3 others at home, 29 in the class (lines) and 155 elsewhere. Real families, classes and house positions of 1861.</figcaption>
</figure>

<a href="#fig-circles" class="quarto-xref">Figure 2</a> shows what one child meets. The program ignores distance, so the
village chance is the same next door and across the fields.

Suppose that today two children are ill in this child's home and one in the
class, and nobody else. Adding the chances is tempting, but with twenty ill
classmates the sum would already reach 100 in 100. So we count the child's chance
of escaping each one.

{{% lectures/walkthrough id="1" %}}
What is one child's chance of being infected today?
<!--slot-->

1.  Escape the first ill child at home, and then the second.

    0.75 × 0.75 = 0.56

2.  Escape the one ill classmate.

    0.95

3.  All three also count as villagers.

    0.9992 × 0.9992 × 0.9992 = 0.998

4.  To stay well the child must escape all of it, so multiply.

    0.56 × 0.95 × 0.998 =
    0.53

{{% lectures/result %}}

The chance of being infected today is 1 − 0.53 =
0.47, about 47 in 100.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\begin{aligned} P = 1 &- (1 - p_h)^{h} \\
&\times (1 - p_s)^{s} \\
&\times (1 - p_v)^{v} \end{aligned}$$

<span class="lc-nowrap">\(h\),</span> \(s\) and \(v\) are the numbers ill at home, in the class and in the
village, and <span class="lc-nowrap">\(p_h\),</span> \(p_s\) and \(p_v\) the three daily chances.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

Each day the program draws a number between 0 and 1 for every well child, and a
number below the child's chance means infection. Over the six days of
one illness, with everybody else still able to catch it, such a child would
infect about 11 others, most of them classmates. That
is a [reproduction number](/lectures/community-epidemiology/transmission/), and most
of it comes from school because we built the school in.

{{% lectures/deeper %}}
Where that number comes from
<!--slot-->

Over six days a child at home is infected with chance 0.82, a
classmate with 0.27 and anybody else with
0.005. Multiply each by the number of
such children and add:

3 × 0.82 + 29 × 0.27 +
155 × 0.005, about
11.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
me <- 116  # a pupil of the first class with three at home
circle <- ifelse(home == home[me], "at home",
  ifelse(school == school[me], "in the class",
         "elsewhere in the village"))
circle[me] <- "this child"
in_circle <- table(circle)
in_circle
```

    circle
                     at home elsewhere in the village             in the class 
                           3                      155                       29 
                  this child 
                           1 

``` r
# spread the children of one house in a small ring
at <- paste(measles$x, measles$y)
k <- ave(seq_len(n), at, FUN = seq_along)
of <- ave(seq_len(n), at, FUN = length)
ring <- ifelse(of > 1, 4.5, 0)
map <- data.frame(
  x = measles$x + ring * cos(2 * pi * k / of),
  y = measles$y + ring * sin(2 * pi * k / of),
  circle = factor(circle, c("this child", "at home",
    "in the class", "elsewhere in the village")))
links <- map[map$circle == "in the class", ]
links$x0 <- map$x[me]
links$y0 <- map$y[me]
map <- map[order(map$circle, decreasing = TRUE), ]
ggplot(map, aes(x, y)) +
  geom_segment(data = links, aes(x0, y0, xend = x, yend = y),
               colour = "#0f7981", alpha = 0.35) +
  geom_point(aes(colour = circle, shape = circle,
                 size = circle)) +
  scale_colour_manual(values = c("#161c26", "#8a4b00",
                                 "#0f7981", "#a7abb0")) +
  scale_shape_manual(values = c(16, 15, 17, 16)) +
  scale_size_manual(values = c(5, 3, 2.6, 1.6)) +
  coord_equal() +
  guides(colour = guide_legend(ncol = 2)) +
  labs(x = NULL, y = NULL, colour = NULL, shape = NULL,
       size = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
chance <- c(home = 0.25, school = 0.05, village = 0.0008)
# h ill at home, s ill in class, v ill in the village
one_child <- function(h, s, v, p = chance) {
  1 - (1 - p[["home"]])^h * (1 - p[["school"]])^s *
    (1 - p[["village"]])^v
}
today <- one_child(h = 2, s = 1, v = 3)
today
```

    [1] 0.4669065

``` r
six <- 1 - (1 - c(one_child(1, 0, 1), one_child(0, 1, 1),
                  one_child(0, 0, 1)))^6
others <- as.vector(in_circle[c("at home", "in the class",
                              "elsewhere in the village")])
data.frame(chance = six, children = others,
           expected = six * others)
```

          chance children  expected
    1 0.82287407        3 2.4686222
    2 0.26842950       29 7.7844555
    3 0.00479041      155 0.7425136

{{% /lectures/code %}}

## Let the village run

One child is infected, the one who in 1861 fell ill first, and the computer goes
on until nobody is ill, which is one **run**.

<figure id="fig-runs">
<img src="figures/fig-runs-1.svg" alt="A bundle of thin humps, all rising in November and falling in December, their tops mostly between 62 and 80 children ill and spread over several weeks. The thick line of 1861 has two humps like them, the second higher, and reaches 85 about two weeks after the runs reach their top." loading="lazy">
<figcaption>Figure 3: 200 simulated runs (thin lines) and the real epidemic of 1861 (thick line). Same rules in every run, different luck.</figcaption>
</figure>

Every thin line in <a href="#fig-runs" class="quarto-xref">Figure 3</a> is a wave, though no rule mentions a wave, a peak or
a week. A pattern of the whole that no single rule contains is called **emergence**.
In Thomas Schelling's early model, households that each wanted only some
neighbours of their own colour ended far more divided than that wish seemed to
call for.[^5]

No two runs are alike. In 9 of 10, between 176 and 185
children fall ill, and the most ill on one day is 62 to
80. Start instead with the first child too young for school, and
18 of 200 runs end with fewer than ten cases, because such a child has
no class to pass it to. So we show all 200 runs.

The real line agrees at first and then parts from them. Both have two humps, but
ours come early and in the wrong order. In the program the first child infects
about 18 classmates, and the record traces only 2 of them to that
child, whose class did not have the first great outbreak. Only 2 runs reach the real top of 85, which comes
15 days after ours.

{{% lectures/code %}}

``` r
village <- function(run, p = chance, close_at = Inf,
                    after = p[["village"]], first = start) {
  set.seed(run)                      # this run's own luck
  luck <- matrix(runif(n * 300), n)  # a number, child and day
  got <- rep(NA, n)     # the day each child is infected
  got[first] <- 0
  closed <- FALSE
  for (day in 1:300) {
    ill <- !is.na(got) & got >= day - 13 & got <= day - 8
    h <- tabulate(home[ill], max(home))[home]    # at home
    s <- c(tabulate(school[ill], 2), 0)[school]  # in class
    if (sum(ill) >= close_at) closed <- TRUE
    now <- p
    if (closed) now[c("school", "village")] <- c(0, after)
    new <- is.na(got) &
      luck[, day] < one_child(h, s, sum(ill), now)
    got[new] <- day
  }
  got   # also the days from the first child's illness to theirs
}
```

``` r
runs <- sapply(1:200, village)     # one column a run
curves <- apply(runs, 2, ill_each_day)
cases <- colSums(!is.na(runs))
peak <- apply(curves, 2, max)      # most ill on one day
last <- apply(runs, 2, max, na.rm = TRUE)
round(sapply(list(cases = cases, peak = peak, last = last),
             quantile, c(0.05, 0.5, 0.95)))
```

        cases peak last
    5%    176   62   43
    50%   182   70   52
    95%   185   80   63

``` r
show <- days <= 70
bundle <- data.frame(date = first_day + days[show],
  ill = as.vector(curves[show, ]),
  run = rep(1:200, each = sum(show)))
real <- data.frame(date = first_day + days, ill = real_ill)[show, ]
ggplot(bundle, aes(date, ill)) +
  geom_line(aes(group = run), colour = "#0f7981",
            alpha = 0.12) +
  geom_line(data = real, colour = "#8a4b00", linewidth = 1.2) +
  annotate("text", x = first_day + 37, y = max(real_ill),
           label = "1861", hjust = 0, colour = "#8a4b00") +
  annotate("text", x = first_day + 42, y = 55,
           label = "200 runs", hjust = 0, colour = "#0f7981") +
  date_axis +
  labs(x = NULL, y = "Children ill")
```

{{% /lectures/code %}}

## Shake everybody together

We also try the program on a case with a known answer. We switch off homes and classes and give every pair of children
the same daily chance, the average of what the pairs had before. Then the agents
are the three boxes again, only with luck, and their average should come close.

<figure id="fig-even">
<img src="figures/fig-even-1.svg" alt="Three curves of children ill on each day. A solid line, the three boxes, peaks near 80. Points, the agents mixed evenly, follow it closely and peak near 77. A dashed line, the agents with homes and classes, rises earlier and peaks lower, near 70." loading="lazy">
<figcaption>Figure 4: Evenly mixed agents (points) follow the three boxes (solid). With homes and classes (dashed) the wave is lower. Averages of 200 runs, computed.</figcaption>
</figure>

The two nearly agree (<a href="#fig-even" class="quarto-xref">Figure 4</a>). At the top the boxes have
80 children ill and the shaken agents
77. Checking that a program does what we meant is called
**verification**.

The dashed line shows what homes and classes change. With the same average chance
the wave is lower, partly because a child's contact goes to the same few people,
who are soon ill already. Some children now escape, and
all of them are
too young for school.

{{% lectures/deeper %}}
How the check was set up, and why it is not exact
<!--slot-->

The boxes carry fractions of children and no luck. The classic form has rates for
moving on, not fixed days. Ours keeps count of the day each child was infected,
as the 1927 work allows: the chance of passing it on may depend on the stage of
the illness. So boxes and agents share one clock, and any gap comes from luck.

The daily chance in the even mixing is the average over all pairs,
0.0118. With one first child, luck in the
first weeks moves a whole run a few days earlier or later. An average of shifted
curves is a little flatter than each of them, which is a good part of the
remaining gap. So the average of many runs need not look like any one of them.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
pair <- one_child(same_home, same_class, 1)
p_mean <- mean(pair[upper.tri(pair)])
boxes <- function(p) {
  new <- numeric(length(days))  # infected on each day
  new[1] <- 1                   # the first child
  for (day in 1:200) {
    back <- day - 8:13          # infected 8 to 13 days ago
    infectious <- sum(new[back[back >= 0] + 1])
    new[day + 1] <- (n - sum(new)) * (1 - (1 - p)^infectious)
  }
  new
}
box_new <- boxes(p_mean)
box_ill <- ill_from_new(box_new)
even <- c(home = 0, school = 0, village = p_mean)
shaken <- sapply(1:200, village, p = even)
shaken_ill <- rowMeans(apply(shaken, 2, ill_each_day))
c(p_mean = p_mean, boxes = max(box_ill),
  agents = max(shaken_ill))
```

         p_mean       boxes      agents 
     0.01181419 80.27681580 77.09000000 

``` r
what <- c("three boxes", "agents, mixed evenly",
          "agents with homes and classes")
show <- days <= 60
three <- data.frame(
  day = rep(days[show], 3),
  ill = c(box_ill[show], shaken_ill[show],
          rowMeans(curves)[show]),
  what = factor(rep(what, each = sum(show)), what))
ggplot(three, aes(day, ill, colour = what)) +
  geom_line(data = three[three$what != what[2], ],
            aes(linetype = what), linewidth = 1) +
  geom_point(data = three[three$what == what[2] &
                            three$day %% 2 == 0, ], size = 2) +
  scale_colour_manual(limits = what,
    values = c("#0f7981", "#161c26", "#8a4b00")) +
  scale_linetype_manual(limits = what,
    values = c("solid", "blank", "dashed")) +
  guides(colour = guide_legend(ncol = 1,
    override.aes = list(linetype = c("solid", "blank", "dashed"),
                        shape = c(NA, 16, NA))),
    linetype = "none") +
  labs(x = "Days after the first child fell ill",
       y = "Children ill, average", colour = NULL)
```

{{% /lectures/code %}}

## Close the classes

"Shut the school," says the director. From the day five children are ill, both
classes close and stay closed to the end. Home and village go on as before. Each run has the same
luck in both worlds, as in the
[last model](/lectures/health-systems/microsimulation/).

<figure id="fig-closure">
<img src="figures/fig-closure-1.svg" alt="Two panels of thin lines over the same days, one for each run. With classes open the humps are tall, around 70 children ill, and over by about day 52. With classes closed they are much lower, around 38, flatter, and stretch to about day 72 or later." loading="lazy">
<figcaption>Figure 5: Lower and longer. 200 simulated runs each; dashed, the most ill on one day in the middle run, 70 open and 38 closed.</figcaption>
</figure>
{{% lectures/table %}}
<div class="table-scroll">

| The middle run of 200             | Open | Closed |
|:----------------------------------|-----:|-------:|
| Children who fall ill             |  182 |    171 |
| Most ill on one day               |   70 |     38 |
| Homes with illness, worst day     |   44 |     25 |
| Days until the last one falls ill |   52 |     72 |

</div>
<!--slot-->
Simulated: what closing the classes changes.
{{% /lectures/table %}}

Nearly as many children fall ill, 171 against
182 in the middle run. What changes is when. The most ill on
one day falls from 70 to 38, lower with
the same luck in 200 of 200 runs, and the epidemic takes
1.4 times as long.

{{% lectures/keynumber %}}
38
<!--slot-->

children ill on the worst day when the simulated classes close, against
70 with them open. Nearly as many catch measles in the end.

{{% /lectures/keynumber %}}

Closing neither did nothing nor halved the epidemic. It nearly halved the worst
day. A doctor then needs
fewer beds at once and has more time for each child, a family is less likely to
be nursing several together, and a health office gains weeks in which to act.

The children pay for those gains. Our classes stay shut for about 68 days.
After eight weeks of closed schools in the Netherlands in 2020, primary pupils had
made little or no progress at home, and those from less educated homes lost
more.[^6] Schools may give meals. Parents miss work, health workers among
them, who are needed at those very beds.[^7] None of this judges any real
closure. And the protection against measles is
[enough children vaccinated](/lectures/community-epidemiology/transmission/) beforehand.

The answer also hangs on our choices. If children shut out of school meet more,
and the village chance doubles, the worst day falls only to
50. With all three chances lower, closing
does spare children: 138 fall ill instead of
172. Closing late, once twenty are ill, leaves the
worst day at 69, hardly below
70.

{{% lectures/deeper %}}
Four ways of closing
<!--slot-->
<div class="table-scroll">

| Simulated, open to closed |   Fall ill | Worst day |     Days |
|:--------------------------|-----------:|----------:|---------:|
| As above                  | 182 to 171 |  70 to 38 | 52 to 72 |
| Meet more outside         | 182 to 184 |  70 to 50 | 52 to 56 |
| All chances lower         | 172 to 138 |  55 to 25 | 58 to 97 |
| Close at 20 ill           | 182 to 179 |  70 to 69 | 52 to 55 |

</div>

Meet more outside: the village chance doubles from the day of closing. All chances
lower: 0.15 at home, 0.03 in class, 0.0005 in the village. Each figure is the
middle of 200 runs.

A study that fitted its own model of contacts to the Hagelloch record also
switched off the classes in simulation. The epidemic slowed considerably and its
final size hardly changed. Its authors call the trial overly simple, since
children would meet differently once shut out.[^8]

{{% lectures/code %}}

``` r
show <- function(x, k) paste(round(x$open[k]), "to",
                             round(x$closed[k]))
knitr::kable(
  data.frame(
    c("As above", "Meet more outside", "All chances lower",
      "Close at 20 ill"),
    sapply(cases_of, show, 1), sapply(cases_of, show, 2),
    sapply(cases_of, show, 3)),
  col.names = c("Simulated, open to closed", "Fall ill",
                "Worst day", "Days"),
  row.names = FALSE, align = "lrrr")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
shut <- sapply(1:200, village, close_at = 5)
shut_curves <- apply(shut, 2, ill_each_day)
# cases, most ill on a day, most homes with illness, last day
summary_of <- function(got) {
  homes <- sapply(days, function(k) length(unique(
    home[which(got >= k - 5 & got <= k)])))
  c(cases = sum(!is.na(got)), peak = max(ill_each_day(got)),
    homes = max(homes), last = max(got, na.rm = TRUE))
}
both <- rbind(open = apply(apply(runs, 2, summary_of), 1, median),
              closed = apply(apply(shut, 2, summary_of), 1, median))
both
```

           cases peak homes last
    open     182   70    44   52
    closed   171   38    25   72

``` r
# days the classes stay shut: from five ill to the last one ill
days_shut <- apply(shut, 2, function(got)
  max(got, na.rm = TRUE) + 5 -
    days[which(ill_each_day(got) >= 5)[1]])
median(days_shut)
```

    [1] 68

``` r
worlds <- c("Classes open", "Classes closed")
show <- days <= 110
policy <- data.frame(
  day = days[show],
  ill = c(curves[show, ], shut_curves[show, ]),
  run = rep(1:400, each = sum(show)),
  world = factor(rep(worlds, each = 200 * sum(show)), worlds))
tops <- data.frame(world = factor(worlds, worlds),
                   y = c(a[["peak"]], b[["peak"]]))
ggplot(policy, aes(day, ill)) +
  geom_line(aes(group = run, colour = world), alpha = 0.12) +
  geom_hline(data = tops, aes(yintercept = y),
             linetype = "dashed") +
  facet_wrap(~world, ncol = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  labs(x = "Days after the first child fell ill",
       y = "Children ill")
```

``` r
middle <- function(p = chance, close_at = 5,
                   after = p[["village"]]) {
  one <- function(got) c(sum(!is.na(got)),
    max(ill_each_day(got)), max(got, na.rm = TRUE))
  m <- function(...) apply(apply(
    sapply(1:200, village, p = p, ...), 2, one), 1, median)
  list(open = m(), closed = m(close_at = close_at,
                              after = after))
}
lowered <- c(home = 0.15, school = 0.03, village = 0.0005)
cases_of <- list(
  as_above = middle(),
  meet_more = middle(after = 2 * chance[["village"]]),
  fewer = middle(p = lowered),
  later = middle(close_at = 20))
```

{{% lectures/then %}}
Four ways of closing
{{% /lectures/then %}}
{{% /lectures/code %}}

## Writing down what we assumed

"What have you assumed?" asks the doctor. For somebody who cannot read the
program there is a fixed order of description, **ODD** (overview, design
concepts, details).[^9] Ours shows its gaps at once. No child stays in bed, no
adult catches measles, and nobody dies, although twelve children of Hagelloch
did. So the model can say nothing about saving lives.

{{% lectures/deeper %}}
Our village on seven lines
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Heading | Our village |
|:-----------------------------------|:-----------------------------------|
| Purpose and patterns | What homes and classes do to a wave |
| Entities, variables, scales | 188 children; family, class, day infected; daily steps |
| Process and scheduling | Each day: count the ill, close or not, draw lots |
| Design concepts | The wave emerges; chance; nobody decides |
| Initialization | One child infected; families and classes real |
| Input data | Nothing comes in while it runs |
| Submodels | Chance of infection; closing |

</div>
<!--slot-->
The model on seven lines.
{{% /lectures/table %}}
{{% /lectures/deeper %}}

## Whether anybody catches salt

"Fine for measles," says the adviser. "Do people catch salty food?"

Agents can copy habits. In a large American study, a person
whose husband or wife stopped smoking was much less likely to smoke.[^10]
But people may be alike because one copied the other, chose the other or shops at
the same place, and watching alone cannot generally tell these apart.[^11]
For a habit we would have to invent much of the rule, and a review of such models
finds that there is often "little to no empiric data" on influence between people and its
strength.[^12] They are worth the trouble when one person's state changes
another's chances, who meets whom matters for the choice, and we can defend the
rules of meeting. Otherwise [simpler models](/lectures/health-systems/simulation/)
are easier to check.

The adviser is looking at <a href="#fig-runs" class="quarto-xref">Figure 3</a>. "Two humps, like 1861. I will take that
picture upstairs."

"Its humps are in the wrong order," says the statistician, "and we chose the
numbers. Somebody else could choose others and draw a picture just as handsome.
Take it, but only with those words on it."

"If anybody upstairs talks of shutting schools," says the doctor, "say who pays.
The children do, in lessons and meals."

The adviser writes "We chose the numbers" under the picture, adds a line about the
children's lessons, and puts it in the bag.

[^1]: Pfeilsticker, A. (1863), and Oesterle, H. (1992), doctoral theses,
    University of Tübingen. The file is `measles_hagelloch_1861` from the R
    package `outbreaks` (GPL); you can
    [download it](/lectures/data/measles.csv).

[^2]: Kermack, W. O., & McKendrick, A. G. (1927). A contribution to the
    mathematical theory of epidemics. *Proceedings of the Royal Society of London.
    Series A*, 115, 700-721. <https://doi.org/10.1098/rspa.1927.0118>

[^3]: The likely sources are Oesterle's of 1992, described by Groendyke,
    C., Welch, D., & Hunter, D. R. (2012). A network-based analysis of the 1861
    Hagelloch measles data. *Biometrics*, 68(3), 755-765.
    <https://doi.org/10.1111/j.1541-0420.2012.01748.x>

[^4]: Tracy, M., Cerdá, M., & Keyes, K. M. (2018). Agent-based modeling in
    public health: current applications and future directions. *Annual Review of
    Public Health*, 39, 77-94.
    <https://doi.org/10.1146/annurev-publhealth-040617-014317>

[^5]: Schelling, T. C. (1971). Dynamic models of segregation. *Journal of
    Mathematical Sociology*, 1(2), 143-186.
    <https://doi.org/10.1080/0022250X.1971.9989794>

[^6]: Engzell, P., Frey, A., & Verhagen, M. D. (2021). Learning loss due to
    school closures during the COVID-19 pandemic. *Proceedings of the National
    Academy of Sciences*, 118(17), e2022376118.
    <https://doi.org/10.1073/pnas.2022376118>

[^7]: Cauchemez, S., Ferguson, N. M., Wachtel, C., and others (2009).
    Closure of schools during an influenza pandemic. *The Lancet Infectious
    Diseases*, 9(8), 473-481. <https://doi.org/10.1016/S1473-3099(09)70176-8>.
    A review about influenza, not measles.

[^8]: Groendyke, Welch and Hunter (2012), section 3.7, the paper cited
    above for the likely sources.

[^9]: Grimm, V., Railsback, S. F., Vincenot, C. E., and others (2020). The ODD
    protocol for describing agent-based and other simulation models: a second
    update to improve clarity, replication, and structural realism. *Journal of
    Artificial Societies and Social Simulation*, 23(2), 7.
    <https://doi.org/10.18564/jasss.4259>

[^10]: Christakis, N. A., & Fowler, J. H. (2008). The collective dynamics
    of smoking in a large social network. *New England Journal of Medicine*, 358,
    2249-2258. <https://doi.org/10.1056/NEJMsa0706154>

[^11]: Shalizi, C. R., & Thomas, A. C. (2011). Homophily and contagion are
    generically confounded in observational social network studies.
    *Sociological Methods & Research*, 40(2), 211-239.
    <https://doi.org/10.1177/0049124111404820>

[^12]: Tracy, Cerdá and Keyes (2018), as above, on the data such models need.
