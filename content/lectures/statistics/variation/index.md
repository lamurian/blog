---
title: Two Honest Teams
description: >-
  Two teams measure blood pressure in the same town and get two different
  answers, and neither made a mistake. Sending thousands of teams shows how far
  honest answers scatter, and what a bigger sample can and cannot repair.
date: 2020-10-31T00:00:00.000Z
weight: 10
tags:
  - sampling
  - uncertainty
  - r
math: true
params:
  kind: lecture
---


The report on our 303 heart patients went upstairs, and it has come
back with four words in the margin: "How do you know?" They are in the
handwriting of **the statistician**, who has an office up there and likes the
doctor, which does not stop the questions.

The doctor has no time for the margin today. There is a side problem. Two teams
went out to the same town, and each measured the systolic blood pressure (the
upper number) of 100 people. One team reports an average of 125 mm Hg. The other
reports 129. The doctor carries both sheets upstairs. "One town, two answers.
Who is wrong?"

"Probably neither," says the statistician.

"How do you know?"

The statistician is delighted to be asked.

## Somebody must have made a mistake

The doctor's first idea is the sensible one. Somebody slipped. So the cuffs are
checked, both teams are trained again, and out they go once more.

To see what comes of that, we need a town we can visit as often as we like. So we
pretend. We take 9,218 real adults in the United States, aged 40 to 79,
examined from 2005 to 2010 in a national health survey, and we call them **a town
in which everybody has been measured**. The pretence is ours. These people never
shared a town, and no real town has this luxury.

A team is now 100 people picked from the town by lot, each with the same chance.
The computer picks by lot with random numbers, and a starting number, the
**seed**, fixes which ones it gets. We did not take whatever came first. We tried
seed 1, 2, 3 and so on, and kept the first that gives the doctor's two answers.

So these two teams are hand-picked for the story. Further down we count how
unusual such a pair is.

<figure id="fig-teams">
<img src="figures/fig-teams-1.svg" alt="Two rows of dots, one row for each team of 100. Both rows stretch from about 90 to 190 mm Hg with most dots between 105 and 150. A line marks the average of team A at 125 and of team B at 129." loading="lazy">
<figcaption>Figure 1: One dot, one person. The two teams’ people overlap almost entirely, yet their averages (upright lines) differ. US adults, playing one town by our pretence.</figcaption>
</figure>

Each dot in <a href="#fig-teams" class="quarto-xref">Figure 1</a> is a person. People differ a great deal, and two handfuls
of 100 do not contain the same people.

Now do what the doctor did and send them again.

This time they report 126 and 127. Closer,
and still two answers. In our pretend town no cuff or training can be at fault,
since every team reads the same recorded value for the same person. The
difference needs no mistake.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
sbp <- cohort$sbp # systolic pressure of everybody in the town
length(sbp)
```

    [1] 9218

``` r
for (seed in 1:1000) {
  set.seed(seed)
  team_a <- sample(sbp, 100)
  team_b <- sample(sbp, 100)
  if (round(mean(team_a)) == 125 && round(mean(team_b)) == 129) {
    break
  }
}
c(seed = seed, A = mean(team_a), B = mean(team_b))
```

       seed       A       B 
      2.000 125.231 129.271 

``` r
library(ggplot2)
two <- data.frame(
  sbp = c(team_a, team_b),
  team = rep(c("Team A", "Team B"), each = 100))
middle <- aggregate(sbp ~ team, data = two, FUN = mean)
set.seed(1) # scatter the dots the same way every time
ggplot(two, aes(sbp, 0)) +
  geom_jitter(height = 0.3, width = 0, alpha = 0.5, size = 1.8) +
  geom_vline(data = middle, aes(xintercept = sbp),
             linewidth = 0.9) +
  geom_text(data = middle, aes(y = 0.55, label = round(sbp)),
            hjust = -0.2) +
  facet_wrap(~team, ncol = 1) +
  ylim(-0.35, 0.7) +
  labs(x = "Systolic pressure (mm Hg)", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
again_a <- sample(sbp, 100)
again_b <- sample(sbp, 100)
c(A = mean(again_a), B = mean(again_b))
```

          A       B 
    125.824 127.052 

{{% /lectures/code %}}

## A town, a team, a truth, an answer

Before we go on, four words. They sound stiff and save a lot of confusion.

{{% lectures/table id="tbl-words" %}}
<div class="table-scroll">

| Word                                             | In our town           |
|:-------------------------------------------------|:----------------------|
| **Population**: all we want to speak about       | the 9,218 people      |
| **Sample**: those we actually look at            | one team's 100 people |
| **Parameter**: a number about the population     | the town's average    |
| **Statistic**: a number worked out from a sample | one team's average    |

</div>
<!--slot-->
Table 1: The four words, in the town.
{{% /lectures/table %}}

A parameter is fixed and usually unknown. A statistic is known, and changes with
the sample. The doctor holds two statistics and wants the parameter.

In the pretend town we can do what no doctor can, and average everybody. The
answer is 127.3 mm Hg. Team A, with 125.2,
is about 2 too low. Team B, with
129.3, is about 2 too
high. Both are off, and both did their job.

{{% lectures/deeper %}}
The same words in symbols
<!--slot-->

Books write the parameter with a Greek letter or a capital, and the statistic,
which estimates it, with a Latin letter or a hat.

<div class="table-scroll">

| Quantity              | Town                  | Team             |
|:----------------------|:----------------------|:-----------------|
| People                | \(N\)                 | \(n\)            |
| Average               | \(\mu\)               | \(\bar{x}\)      |
| Standard deviation    | \(\sigma\)            | \(s\)            |
| Share with a trait    | \(p\)                 | \(\hat{p}\)      |
| Spread of the average | \(\sigma / \sqrt{n}\) | \(s / \sqrt{n}\) |

</div>

The **standard deviation** says how far single people typically lie from the
average; [Meet the Patients](/lectures/biostatistics/intro/) builds it up. It is
\(\sigma = \sqrt{\sum (x_i - \mu)^2 / N}\) for the town and
\(s = \sqrt{\sum (x_i - \bar{x})^2 / (n - 1)}\) for a team.

In the last row the left side needs the town's <span class="lc-nowrap">\(\sigma\).</span> A team uses its own
\(s\) in its place.

{{% /lectures/deeper %}}

By how much does an honest team usually miss?

## Send five thousand teams

No health office can send 5,000 teams to one town. A computer can, before the
coffee is cold. Each team draws 100 people, writes down its average, and lets
them go again.

<figure id="fig-many">
<img src="figures/fig-many-1.svg" alt="Histogram of 5,000 team averages, a bell centred on the town's average of 127.3 mm Hg and reaching from about 121 to 134. Dashed lines marked A and B stand a little to the left and right of the centre, well inside the bell." loading="lazy">
<figcaption>Figure 2: The answers of 5,000 honest teams of 100. They pile up around the town’s average (solid line). A and B (dashed) are the doctor’s two teams.</figcaption>
</figure>

Look at the shape in <a href="#fig-many" class="quarto-xref">Figure 2</a>. Single people ran from 73 to
228 mm Hg. Team averages run only from 121 to
134. They crowd around the truth, about as many above as below,
and 95 teams in 100 land within 3.6 mm Hg of it. Teams A and B
are ordinary members of the crowd.

This pile has a name, the **sampling distribution**: all the answers a statistic
can give, and how often it gives each. The differences from team to team are
**sampling variation**. This picture is the central idea of the whole course.
You hold one sample, and therefore one dot from such a pile. Nearly everything
that follows is a way of saying how wide the pile is when you cannot see it.[^1]

How wide is it here? The standard deviation of the 5,000 answers is
1.9 mm Hg. The spread of a statistic from sample to sample has
its own name, the **standard error**, met in
[What Counts as Unusual?](/lectures/biostatistics/data/). People differ from one
another by a standard deviation of 19 mm Hg. Averages of 100
people differ by about a tenth of that.[^2]

Now back to the doctor's gap. Send teams out two at a time, 10,000 pairs, and
note how far apart each pair lands.

{{% lectures/keynumber %}}
14 in 100
<!--slot-->

pairs of honest teams disagree by at least as much as the doctor's two, who are
4.0 mm Hg apart before rounding.

{{% /lectures/keynumber %}}

That is about one pair in 7. Unremarkable. A gap this size
is no evidence of a mistake. Nor does it prove that there is none, as we will see.

{{% lectures/takeaway %}}

Two honest samples give two answers. The gap comes with sampling and needs no
culprit.

{{% /lectures/takeaway %}}

Other numbers that a team might report have piles of their own.

{{% lectures/deeper %}}
Other statistics, other shapes
<!--slot-->

Take the same 5,000 teams and ask each for three other numbers: its median (the
middle value), its share of people with high blood pressure (140/90 mm Hg or
more, or treated), and its highest systolic pressure.

<figure id="fig-others">
<img src="figures/fig-others-1.svg" alt="Three histograms. The medians and the shares with high pressure each form a rough bell around the town's value. The highest pressures are spread far more widely and unevenly, with a longer tail to the right, and all lie at or below the town's highest value." loading="lazy">
<figcaption>Figure 3: Three statistics from the same 5,000 teams. The line marks the town’s value. The highest value in a team makes no neat bell.</figcaption>
</figure>

In <a href="#fig-others" class="quarto-xref">Figure 3</a> the median and the share behave much like the average. For the
standard error of the share there is a formula to compare with, \(p\) being the
town's share:

$$\sqrt{\frac{p(1-p)}{n} \cdot \frac{N-n}{N-1}}$$

The highest value is another animal. No team can exceed the town's highest, and
most fall far short of it. Its chances can be worked out exactly. If \(K\)
people have a pressure of \(m\) or less, then

$$P(\text{highest} \le m) = \binom{K}{n} \Big/ \binom{N}{n}$$

So a standard error does not tell the whole story of a statistic. Where no bell
and no formula will do, [the bootstrap](/lectures/statistics/bootstrap/) builds
the pile from one sample. It has limits, and the maximum is one of them.

{{% lectures/code %}}

``` r
high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
medians <- apply(teams, 2, function(r) median(sbp[r]))
shares <- apply(teams, 2, function(r) 100 * mean(high[r]))
largest <- apply(teams, 2, function(r) max(sbp[r]))
```

``` r
kinds <- c("Median (mm Hg)", "Share with high pressure, in 100",
           "Highest pressure (mm Hg)")
kinds <- factor(kinds, levels = kinds)
other <- data.frame(value = c(medians, shares, largest),
                    kind = rep(kinds, each = 5000))
town <- data.frame(kind = kinds,
  value = c(median(sbp), 100 * mean(high), max(sbp)))
bars <- function(k, width, from) {
  geom_histogram(data = other[other$kind == kinds[k], ],
                 binwidth = width, boundary = from)
}
ggplot(other, aes(value)) +
  bars(1, 1, 0) + bars(2, 2, 0.5) + bars(3, 4, 0) +
  geom_vline(data = town, aes(xintercept = value)) +
  facet_wrap(~kind, ncol = 1, scales = "free") +
  labs(x = NULL, y = "Teams")
```

``` r
p <- mean(high)
N <- length(sbp)
c(formula = 100 * sqrt(p * (1 - p) / 100 * (N - 100) / (N - 1)),
  teams = sd(shares))
```

     formula    teams 
    4.971246 4.906683 

``` r
m <- 180
K <- sum(sbp <= m)
c(exact = exp(lchoose(K, 100) - lchoose(N, 100)),
  teams = mean(largest <= m))
```

        exact     teams 
    0.2008413 0.1996000 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The doctor has a practical thought. "Then send more people."

{{% lectures/code %}}

``` r
set.seed(1)
# 5,000 teams, each the row numbers of its 100 people
teams <- replicate(5000, sample(length(sbp), 100))
many <- apply(teams, 2, function(rows) mean(sbp[rows]))
c(mean = mean(many), sd = sd(many))
```

          mean         sd 
    127.251444   1.862458 

``` r
range(many)
```

    [1] 120.740 133.628

``` r
ours <- data.frame(at = c(mean(team_a), mean(team_b)),
                   team = c("A", "B"))
ggplot(data.frame(many), aes(many)) +
  geom_histogram(binwidth = 0.5) +
  geom_vline(xintercept = mean(sbp), linewidth = 0.9) +
  geom_vline(data = ours, aes(xintercept = at),
             linetype = "dashed", linewidth = 0.7) +
  geom_text(data = ours, aes(at, Inf, label = team),
            vjust = 1.3, hjust = c(1.5, -0.5)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "A team's average (mm Hg)", y = "Teams")
```

``` r
set.seed(2)
gaps <- replicate(10000,
  mean(sample(sbp, 100)) - mean(sample(sbp, 100)))
mean(abs(gaps) >= abs(mean(team_b) - mean(team_a)))
```

    [1] 0.1353

{{% lectures/then %}}
Other statistics, other shapes
{{% /lectures/then %}}
{{% /lectures/code %}}

## Four times the people, half the scatter

It works. Send 5,000 teams of 25, then of 100, then of 400.

<figure id="fig-sizes">
<img src="figures/fig-sizes-1.svg" alt="Three histograms of team averages, one above the other, all centred on 127.3 mm Hg. With 25 people the answers spread from about 115 to 143, with 100 about half as widely, and with 400 half as widely again." loading="lazy">
<figcaption>Figure 4: 5,000 teams of each size, on one scale. The pile stays on the town’s average (line) and narrows as teams grow.</figcaption>
</figure>

The spread in <a href="#fig-sizes" class="quarto-xref">Figure 4</a> is 3.9 mm Hg with 25 people,
1.9 with 100 and 0.94 with 400. Each step is
four times the people for about half the scatter, which shrinks with the square
root of the number of people. Precision is sold at a steep price.

We saw this by going 5,000 times. A real team goes once. Can it still tell how
wide the pile is? Roughly, yes, from its own people alone.

{{% lectures/walkthrough id="1" %}}
How far do answers scatter, judged from team A alone?
<!--slot-->

1.  Team A's people differ among themselves. Their standard deviation, the
    typical distance from their average, in mm Hg:

    17.11

2.  Averaging 100 of them calms that by the square root of 100, which is 10.

    17.11 / 10 = 1.71

{{% lectures/result %}}

Team A can say that answers like its own scatter by about 1.7 mm Hg.
The 5,000 teams, which team A never saw, scattered by 1.9.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{standard error} = \frac{s}{\sqrt{n}}$$

\(s\) is the standard deviation in the sample and \(n\) the number of people.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
c(mean = mean(team_a), sd = sd(team_a))
```

         mean        sd 
    125.23100  17.11127 

``` r
sd(team_a) / sqrt(100)
```

    [1] 1.711127

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Team A's figure is a little short, because its people happen to be more alike
than the town's. Still, one sample carries news about its own uncertainty. The
recipe takes for granted that chance picked the people, each separately of the
others.

{{% lectures/deeper %}}
Why the square root?
<!--slot-->

Draw one person by lot. Their pressure \(X\) has expected value <span class="lc-nowrap">\(\mu\),</span> the
town's average, and variance <span class="lc-nowrap">\(\sigma^2\),</span> the square of the town's standard
deviation. A team's average is <span class="lc-nowrap">\(\bar{X} = (X_1 + \dots + X_n)/n\),</span> so its
expected value is <span class="lc-nowrap">\(\mu\):</span> the pile is centred on the truth.

**Independent draws.** If each person went back before the next draw, the
\(X_i\) would be independent. Variances of independent things add, and dividing
by \(n\) divides a variance by <span class="lc-nowrap">\(n^2\):</span>

$$\operatorname{Var}(\bar{X}) = \frac{n \sigma^2}{n^2} = \frac{\sigma^2}{n}$$

The standard error is its square root, <span class="lc-nowrap">\(\sigma/\sqrt{n}\).</span>

**Without putting back**, as our teams draw, the variance of the sum gains a
covariance \(c\) for every ordered pair:

$$\operatorname{Var}(X_1 + \dots + X_n) = n\sigma^2 + n(n-1)\,c$$

The trick: let the team be the whole town, <span class="lc-nowrap">\(n = N\).</span> The sum is then the town's
total, which never varies. So the right side is zero, and

$$c = -\frac{\sigma^2}{N-1}$$

Put this back and divide by <span class="lc-nowrap">\(n^2\):</span>

$$\operatorname{Var}(\bar{X}) = \frac{\sigma^2}{n} \cdot \frac{N-n}{N-1}$$

The last factor is the **finite population correction**. It matters when the
sample is a sizeable part of the population.

The correction is small here: even 400 people are only
4 in 100 of the town. The teams agree with the
formula, as far as 5,000 of them can. The derivation assumes a simple random
sample. It fails when people come in bunches, such as households:
[Seven Thousand Answers](/lectures/statistics/dependence/) takes that up. Why
the pile of averages is bell-shaped is a separate result, the central limit
theorem, in [What Counts as Unusual?](/lectures/biostatistics/data/).

{{% lectures/code %}}

``` r
N <- length(sbp)
sigma <- sqrt(mean((sbp - mean(sbp))^2))
data.frame(
  n = sizes,
  independent = sigma / sqrt(sizes),
  without = sigma / sqrt(sizes) * sqrt((N - sizes) / (N - 1)),
  teams = spread)
```

        n independent   without     teams
    1  25   3.8471757 3.8421636 3.8622843
    2 100   1.9235879 1.9132293 1.9057431
    3 400   0.9617939 0.9407458 0.9401121

{{% /lectures/code %}}
{{% /lectures/deeper %}}

"Good," says the doctor. "With enough people, then, we cannot miss."

{{% lectures/code %}}

``` r
sizes <- c(25, 100, 400)
set.seed(3)
by_size <- lapply(sizes, function(n)
  replicate(5000, mean(sample(sbp, n))))
spread <- sapply(by_size, sd)
rbind(n = sizes, spread = round(spread, 2),
      mean = round(sapply(by_size, mean), 1))
```

             [,1]   [,2]   [,3]
    n       25.00 100.00 400.00
    spread   3.86   1.91   0.94
    mean   127.30 127.30 127.30

``` r
labels <- paste("Teams of", sizes, "people")
grown <- data.frame(
  answer = unlist(by_size),
  size = factor(rep(labels, each = 5000), levels = labels))
ggplot(grown, aes(answer)) +
  geom_histogram(binwidth = 0.5) +
  geom_vline(xintercept = mean(sbp), linewidth = 0.8) +
  facet_wrap(~size, ncol = 1, scales = "free_y") +
  labs(x = "A team's average (mm Hg)", y = "Teams")
```

{{% lectures/then %}}
How far do answers scatter, judged from team A alone?
{{% /lectures/then %}}
{{% lectures/then %}}
Why the square root?
{{% /lectures/then %}}
{{% /lectures/code %}}

## More people do not cure a crooked team

We can. Suppose a third team finds knocking on doors tiresome and sets up in a
doctor's waiting room. To act this out, we pretend that the waiting room holds
the townspeople under treatment for high blood pressure, and no one else.

Even if this team measures all 3,389 of them, it reports
132.8 mm Hg, against 127.3 for the town.
No scatter is left, and it is 5.5 off.
(This is no sign that the medicines fail. People are prescribed them because
their pressure was high.)

Picture a shooting target. The centre is the truth, and each shot is one team.
Left or right is how far its systolic average missed, up or down how far its
diastolic (lower) average did.

<figure id="fig-target">
<img src="figures/fig-target-1.svg" alt="Four targets with shots. Teams of 25 from the whole town: widely scattered around the centre. Teams of 400 from the whole town: a tight cluster on the centre. Teams of 25 from the waiting room: widely scattered, shifted to the right. Teams of 400 from the waiting room: a tight cluster entirely to the right of the centre." loading="lazy">
<figcaption>Figure 5: 200 teams in each panel; the waiting room is our pretence. More people pull the shots together. Only teams drawing from the whole town stay around the centre.</figcaption>
</figure>

<a href="#fig-target" class="quarto-xref">Figure 5</a> shows two separate ways to miss. Shots spread widely around their own
middle have a large **variance** (the standard error, squared). Shots whose
middle sits away from the centre have **bias**. More people shrink the first and
leave the second where it was.

So which would you rather have: 25 people drawn from the whole town, or 400 from
the waiting room?

The 25 miss by 3.1 mm Hg on average, the 400 by
5.5. Set them side by side, pair after pair, and the
small honest team lands closer 84 times
in 100. Sixteen times the people do not buy back what the choice of people lost.

It has happened at national scale. In May 2021, a US online survey of COVID-19
vaccination with about 250,000 answers a week put the share of adults with a
first dose 17 percentage points above the official figure.[^3] Its narrow
margin of error sat around the wrong number.

{{% lectures/takeaway %}}

More people shrink the scatter. They do nothing to the lean.

{{% /lectures/takeaway %}}

[Asking a Fair Question](/lectures/biostatistics/hypothesis/) calls this noise
against a crooked ruler. [Thirty Villages](/lectures/community-epidemiology/survey/) lets
chance choose in a whole district.

{{% lectures/deeper %}}
The cuff wobbles too: two kinds of variation
<!--slot-->

Our teams differ because they meet different people. That is **sampling**
variation. **Measurement** variation is a different thing: the same person gives
another reading a minute later. This file holds one value for each person (the
mean of up to four readings), so whatever wobble is left in it already counts as
a difference between people.

To see what more wobble would do, we **add it ourselves**: random noise with a
standard deviation of 8 mm Hg on every reading.

The pile stays where it was and grows a little, from 1.9 to
2.1 mm Hg: independent noise adds its variance to that of the
people, and both are divided by <span class="lc-nowrap">\(n\).</span> A cuff that reads 5 mm Hg too high for
everybody is another matter. It moves every answer up by 5, with any number of
people. That is bias. So checking the cuffs was not a silly idea: two teams with
two differently set cuffs would disagree for a real reason.
[The Ruler That Wobbles](/lectures/statistics/error/) goes further, into what
noise does to a comparison.

{{% lectures/code %}}

``` r
set.seed(7)
noisy <- replicate(5000,
  mean(sample(sbp, 100) + rnorm(100, mean = 0, sd = 8)))
N <- length(sbp)
sigma <- sqrt(mean((sbp - mean(sbp))^2))
c(centre = mean(noisy), spread = sd(noisy),
  formula = sqrt((sigma^2 * (N - 100) / (N - 1) + 8^2) / 100))
```

        centre     spread    formula 
    127.305435   2.073026   2.073752 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

All this needed a town where we knew the truth. The doctor does not have one.

{{% lectures/code %}}

``` r
room <- which(cohort$treated == 1)
length(room)
```

    [1] 3389

``` r
mean(sbp[room]) # everybody in the waiting room
```

    [1] 132.8317

``` r
set.seed(4)
room_400 <- replicate(5000, mean(sbp[sample(room, 400)]))
c(mean = mean(room_400), sd = sd(room_400))
```

           mean          sd 
    132.8333622   0.9533978 

``` r
shoot <- function(rows, n) {
  one <- replicate(200, {
    r <- sample(rows, n)
    c(mean(cohort$sbp[r]) - mean(cohort$sbp),
      mean(cohort$dbp[r]) - mean(cohort$dbp))
  })
  data.frame(x = one[1, ], y = one[2, ])
}
set.seed(5)
everyone <- seq_len(nrow(cohort))
panels <- c("Town, 25", "Town, 400",
            "Waiting room, 25", "Waiting room, 400")
shots <- rbind(shoot(everyone, 25), shoot(everyone, 400),
               shoot(room, 25), shoot(room, 400))
shots$panel <- factor(rep(panels, each = 200), levels = panels)
turn <- seq(0, 2 * pi, length.out = 100)
rings <- expand.grid(turn = turn, r = c(4, 8, 12))
ggplot(shots, aes(x, y)) +
  geom_path(data = rings, colour = "#b4b7ba",
            aes(r * cos(turn), r * sin(turn), group = r)) +
  annotate("point", x = 0, y = 0, shape = 3, size = 5,
           colour = "#161c26", stroke = 1.2) +
  geom_point(alpha = 0.5, size = 1.3) +
  facet_wrap(~panel, ncol = 2) +
  coord_fixed(xlim = c(-13, 15), ylim = c(-13, 13)) +
  scale_x_continuous(breaks = c(-8, 0, 8)) +
  scale_y_continuous(breaks = c(-8, 0, 8)) +
  labs(x = "Systolic miss (mm Hg)", y = "Diastolic miss (mm Hg)")
```

``` r
miss_town <- abs(by_size[[1]] - mean(sbp)) # teams of 25
miss_room <- abs(room_400 - mean(sbp))
c(town = mean(miss_town), room = mean(miss_room))
```

        town     room 
    3.081285 5.539774 

``` r
mean(miss_town < miss_room)
```

    [1] 0.8412

{{% lectures/then %}}
The cuff wobbles too: two kinds of variation
{{% /lectures/then %}}
{{% /lectures/code %}}

## One team, and no town

In real life there is one team, once, and no line marking the truth. It can give
its average together with how far such averages tend to stray.

{{% lectures/walkthrough id="2" %}}
What may team A report?
<!--slot-->

1.  Take the average and its standard error, in mm Hg.

    125.2 and 1.71

2.  A bell holds about 95 values in 100 within 1.96 of its spreads. Go that far
    to each side.

    125.2 − 1.96 × 1.71 =
    121.9

    125.2 + 1.96 × 1.71 =
    128.6

{{% lectures/result %}}

Plausible values for the town's average run from
121.9 to
128.6 mm Hg (a 95% confidence interval).

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\bar{x} \pm 1.96 \, \frac{s}{\sqrt{n}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
both <- rbind(A = c(mean(team_a), sd(team_a) / sqrt(100)),
              B = c(mean(team_b), sd(team_b) / sqrt(100)))
cbind(low = both[, 1] - 1.96 * both[, 2],
      high = both[, 1] + 1.96 * both[, 2])
```

           low     high
    A 121.8772 128.5848
    B 125.3235 133.2185

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Team B's range runs from 125.3 to
133.2, and shares much of team A's.

What is the 95% worth? We gave the same recipe to each of our 5,000 teams, and
about 95 in 100 of their ranges contain the town's
average. The promise is about the recipe over many teams. Whether one particular
range is among the lucky ones, its team cannot know. Nor does the recipe see
bias: a waiting room gets a neat, narrow range in the wrong place.

The range is only the end of a longer job. Wild and Pfannkuch, who studied how
statisticians think, describe a cycle of enquiry from problem to conclusion,
with variation at the heart of the thinking.[^4] In five words:

{{% lectures/table id="tbl-cycle" %}}
<div class="table-scroll">

| Step     | For the two teams                                   |
|:---------|:----------------------------------------------------|
| Question | What is the average systolic pressure of this town? |
| Plan     | Draw by lot from everybody; decide how many         |
| Data     | Measure everyone drawn, the same way                |
| Analysis | Average, standard error, interval                   |
| Answer   | A range, with whom it speaks for                    |

</div>
<!--slot-->
Table 2: The cycle: question, plan, data, analysis, answer.
{{% /lectures/table %}}

The answer raises the next question, and round we go. A crooked sample is made
at the plan, before anybody has added anything up.

{{% lectures/code %}}

``` r
caught <- apply(teams, 2, function(rows) {
  x <- sbp[rows]
  abs(mean(x) - mean(sbp)) <= 1.96 * sd(x) / sqrt(100)
})
mean(caught)
```

    [1] 0.9522

{{% /lectures/code %}}

## What we tell the doctor

> Neither team need be wrong. Each met 100 different people, and teams drawn by
> lot scatter around the town's average by about 1.9 mm Hg. Do
> not argue over which number is right. Report each with its range, and check how
> the people were chosen.

As for the margin, the report on our patients is one team with no town. Their
average cholesterol was 246 mg/dL, with a standard error
of 3. Plausible values run from
240 to
252 (a 95%
confidence interval), for patients **like these**. They were sent for a heart examination, so they are a
waiting room, and no arithmetic turns them into a town.

The statistician nods. We know how far honest answers scatter, and that the
scatter comes from chance. So far the computer has played chance for us. How do
you do sums with it? That starts with
[two children who fell ill on the same day](/lectures/statistics/probability/).

[^1]: Kass, R. E., Caffo, B. S., Davidian, M., Meng, X.-L., Yu, B., & Reid,
    N. (2016). Ten simple rules for effective statistical practice. *PLOS
    Computational Biology*, 12(6), e1004961. Its second rule: signals always
    come with noise. <https://doi.org/10.1371/journal.pcbi.1004961>

[^2]: Altman, D. G., & Bland, J. M. (2005). Standard deviations and
    standard errors. *BMJ*, 331(7521), 903. A page on why the two should not be
    mixed up. <https://doi.org/10.1136/bmj.331.7521.903>

[^3]: Bradley, V. C., Kuriwaki, S., Isakov, M., Sejdinovic, D., Meng,
    X.-L., & Flaxman, S. (2021). Unrepresentative big surveys significantly
    overestimated US vaccine uptake. *Nature*, 600(7890), 695-700.
    <https://doi.org/10.1038/s41586-021-04198-4>

[^4]: Wild, C. J., & Pfannkuch, M. (1999). Statistical thinking in empirical
    enquiry. *International Statistical Review*, 67(3), 223-248.
    <https://doi.org/10.1111/j.1751-5823.1999.tb00442.x>
