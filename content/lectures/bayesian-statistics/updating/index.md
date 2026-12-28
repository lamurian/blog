---
title: One Patient at a Time
description: >-
  The doctor changes opinion after every patient, and by a lot. Counting some
  patients you never met says how far one more should move you, and what to
  expect from the next ten.
date: 2022-09-17T00:00:00.000Z
weight: 10
tags:
  - probability-theory
  - uncertainty
  - r
math: true
aliases:
  - /lectures/bayes/updating/
  - /lectures/bayes/updating/slide/
params:
  kind: lecture
---


It is Monday at the heart clinic, and you are new. The doctor is going through
our patients one by one. The first has heart disease. "Everybody who comes here
is ill," says the doctor. The second does not. "Half of them, then." By the fifth
patient it is four in five.

**The statistician** has been listening. "How much should one more patient change
our mind?"

That question opens a course about numbers that change what we believe. You can
start here. [What We Believed Before](/lectures/statistics/bayes/) is the short
tour.

The folder holds 303 records from the Cleveland Clinic, collected in the
1980s.[^1] One is in it twice, which leaves 302 people. All were
having angiography, an X-ray of the arteries of the heart. "Heart disease" means
that at least one artery was narrowed by more than half.[^2] Our copy had
the diagnosis written backwards
([The Label That Lied](/lectures/biostatistics/independence/) found out), so we
use the repaired one. In all, 138 of the 302 are ill.

The doctor is after the share of patients like these who have heart disease.
Nobody tells us that share. We learn it a patient at a time.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
c(patients = nrow(heart), with_disease = sum(heart$disease))
```

        patients with_disease 
             302          138 

``` r
set.seed(1)
ill <- sample(heart$disease) # the patients in a shuffled order
so_far <- cumsum(ill) / seq_along(ill)
data.frame(patient = 1:6, disease = ill[1:6],
           share = round(100 * so_far[1:6]))
```

      patient disease share
    1       1    TRUE   100
    2       2   FALSE    50
    3       3    TRUE    67
    4       4    TRUE    75
    5       5    TRUE    80
    6       6   FALSE    67

{{% /lectures/code %}}

## The first guess says everybody is ill

The doctor takes the share among those seen so far. We meet our patients in a
shuffled order.

{{% lectures/table %}}
<div class="table-scroll">

| Patient | Heart disease | Share so far, in 100 |
|--------:|:--------------|---------------------:|
|       1 | Yes           |                  100 |
|       2 | No            |                   50 |
|       3 | Yes           |                   67 |
|       4 | Yes           |                   75 |
|       5 | Yes           |                   80 |
|       6 | No            |                   67 |

</div>
<!--slot-->
The doctor's opinion swings with every patient.
{{% /lectures/table %}}

After one patient this method is certain, and one person cannot tell us that.
It assumes we knew nothing before we started, not even that some people are ill
and some are not.

## Bring some patients you never met

Picture a coat pocket with a card for each patient, saying "ill" or "not ill".
Your best guess is the share of "ill" cards. Before the first patient arrives,
put in two cards, one of each. They stand for no real person and say only that
both answers are possible.

What you believe before seeing the data is called the **prior**, and what you
believe afterwards the **posterior**.

Down the corridor sits the director. "Where I worked before, about one in five
was ill," says the director, and is very sure of it. We invented that memory. The
director's pocket holds 100 cards before we start, 20 of them "ill".

{{% lectures/walkthrough id="1" %}}
How far does one ill patient move each of them?
<!--slot-->

1.  The doctor starts with 1 ill card out of 2.

    1 / 2 = 50 in 100

2.  An ill patient comes in. Add one ill card.

    2 / 3 = 66.7 in 100

3.  The director starts with 20 ill cards out of 100.

    20 / 100 = 20 in 100

4.  Add the same patient.

    21 / 101 = 20.8 in 100

{{% lectures/result %}}

The same patient moves the doctor by 16.7 in 100 and the
director by 0.8.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{step} = \frac{y - \text{old guess}}{\text{cards after}}$$

\(y\) is 1 for an ill patient and 0 for one who is not.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
belief <- function(cards) cards[["ill"]] / sum(cards)
doctor <- c(ill = 1, well = 1)      # 2 imagined patients
director <- c(ill = 20, well = 80)  # 100 imagined patients
new <- c(ill = 1, well = 0)         # one patient, who is ill
moved <- c(doctor = belief(doctor + new) - belief(doctor),
           director = belief(director + new) - belief(director))
round(100 * moved, 1)
```

      doctor director 
        16.7      0.8 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

There is the answer in its simplest form. An ill patient counts as 100 in 100,
so the gap between this patient and the doctor's guess is 50.
Share that gap among all the cards you now hold, the new one included.

{{% lectures/takeaway %}}

One more patient moves you by their surprise, shared among all the patients you
now hold.

{{% /lectures/takeaway %}}

A weak belief has few cards, so each patient shakes it. Every belief grows
stronger as patients arrive.

{{% lectures/keynumber %}}
0.2
<!--slot-->

in 100 is the furthest that one more patient can move the doctor's guess after
all 302 patients. The first one moved it by 17.

{{% /lectures/keynumber %}}

But a single guess cannot say how firmly it is held.

{{% lectures/code %}}

``` r
k <- sum(heart$disease)  # ill
n <- nrow(heart)         # all
final <- (1 + k) / (2 + n)
# how far one more patient could move it
step <- c(ill = 1 - final, well = 0 - final) / (n + 3)
round(100 * c(guess = final, step), 2)
```

    guess   ill  well 
    45.72  0.18 -0.15 

{{% /lectures/code %}}

## A belief is a curve

Two cards split one and one, and a thousand split in half, both say 50. They are
very different beliefs. So draw the belief. Put every possible share along a
line, and above each a height that says how believable it is. With the doctor's
two cards the line is level.

Now a patient arrives. Ask of each share how often it would send us a patient
like this one. A share of 20 in 100 sends an ill patient 20 times in 100, a share
of 80 sends one 80 times. This is the **likelihood**. Multiply each height by it,
then rescale so that the area under the curve is 1 again. For one patient the
likelihood is a straight ramp, as <a href="#fig-tilt" class="quarto-xref">Figure 1</a> shows.

<figure id="fig-tilt">
<img src="figures/fig-tilt-1.svg" alt="Three lines over the share with heart disease, from 0 to 100. A dashed line rises from zero to 2. A dotted line falls from 2 to zero. The solid line is a hill with its top at 50, zero at both ends." loading="lazy">
<figcaption>Figure 1: The second patient is not ill. The belief before (dashed) times the patient’s ramp (dotted) gives the belief after (solid).</figcaption>
</figure>

The curve after one patient is the curve you start from for the next.
Yesterday's posterior is today's prior. In <a href="#fig-curves" class="quarto-xref">Figure 2</a> a level line turns into a
hill, and the hill grows narrow.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Six small curves over the share with heart disease. Before any patient the line is level. After one ill patient it is a rising ramp. After two patients, a broad hill at 50. After ten, a hill near 70. After 50, a narrower hill near 40. After all 302, a thin spike near 46." loading="lazy">
<figcaption>Figure 2: The belief after more and more patients. Each panel is scaled to its own top.</figcaption>
</figure>

The width of the curve is our doubt. Cut off the outer 2.5% of the area on each
side, and what remains is a **95% credible interval**. After ten patients it runs
from 39 to 89 in 100, which is hardly knowledge.
After all 302 we may say it plainly. Given our start and our assumptions, the
share lies between 40 and 51 in 100 with a
probability of 95%, and 46 is our best single guess.

The cards and the curve are the same thing seen twice.

{{% lectures/deeper %}}
Bayes' rule for a share, and why counting is enough
<!--slot-->

Call the unknown share \(\theta\) and a patient <span class="lc-nowrap">\(y\),</span> with \(y = 1\) for ill and
0 for not. Bayes' rule, which
[How a Machine Sees a Patient](/lectures/artificial-intelligence/mathematics/#believing-means-updating)
used on a test with two worlds, now runs over every share between 0 and 1:

$$p(\theta \mid y) \propto p(y \mid \theta)\, p(\theta)$$

The sign \(\propto\) means "equal up to a constant", the one that makes the area 1.
The idea goes back to an essay by Thomas Bayes, published in 1763, after his
death.[^3]

One patient has the likelihood <span class="lc-nowrap">\(\theta^{y} (1-\theta)^{1-y}\).</span> Take as prior the
**beta** curve with numbers \(a\) and <span class="lc-nowrap">\(b\),</span> whose height is proportional to
<span class="lc-nowrap">\(\theta^{a-1}(1-\theta)^{b-1}\).</span> Multiplying adds the powers:

$$\theta^{a+y-1}(1-\theta)^{b+(1-y)-1}$$

This is again a beta, with \(a+y\) and <span class="lc-nowrap">\(b+1-y\).</span> So \(a\) and \(b\) are the "ill"
and "not ill" cards, and a flat prior is <span class="lc-nowrap">\(a = b = 1\).</span> Why such a happy
coincidence happens, and for which other kinds of data, is the next chapter.

The best guess used here is the mean of the curve, <span class="lc-nowrap">\(a/(a+b)\).</span> With
\(m = a + b\) cards before, the step is

$$\frac{a+y}{m+1} - \frac{a}{m} = \frac{y - a/m}{m+1}$$

It is the gap divided by the number of cards afterwards. Other summaries are the
median and the highest point, which for a flat prior is the plain share
<span class="lc-nowrap">\(k/n\).</span> Etz and Vandekerckhove take a newcomer through the same rules with worked
examples.[^4]

We can check the shortcut against the long way: start level, multiply by 302
ramps one after the other on a fine grid, and compare. The two curves agree to many
decimal places.

{{% lectures/code %}}

``` r
grid <- seq(0.0005, 0.9995, 0.001)
height <- rep(1, length(grid))       # the flat prior
for (y in ill) {
  height <- height * (if (y) grid else 1 - grid)
  height <- height / sum(height * 0.001) # area 1 again
}
max(abs(height - dbeta(grid, 1 + k, 1 + n - k)))
```

    [1] 1.953993e-13

{{% /lectures/code %}}
{{% /lectures/deeper %}}

All this came from one particular order of patients. That should worry us.

{{% lectures/code %}}

``` r
library(ggplot2)
x <- seq(0, 1, 0.005)
kinds <- c("Before", "The patient", "After")
tilt <- data.frame(
  x = 100 * x,
  height = c(dbeta(x, 2, 1), dbeta(x, 1, 2), dbeta(x, 2, 2)),
  kind = factor(rep(kinds, each = length(x)), levels = kinds))
ggplot(tilt, aes(x, height, linetype = kind, colour = kind)) +
  geom_line(linewidth = 1) +
  scale_linetype_manual(values = c("dashed", "dotted", "solid")) +
  scale_colour_manual(values =
    c("#8a4b00", "#161c26", "#0f7981")) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Share with heart disease, in 100", y = "Belief",
       linetype = NULL, colour = NULL)
```

``` r
seen <- c(0, 1, 2, 10, 50, 302)
titles <- c("Before anybody", "After 1", "After 2",
            "After 10", "After 50", "After all 302")
curves <- do.call(rbind, lapply(seq_along(seen), function(i) {
  k_i <- sum(ill[seq_len(seen[i])]) # ill among those seen
  data.frame(x = 100 * x,
             height = dbeta(x, 1 + k_i, 1 + seen[i] - k_i),
             when = factor(titles[i], levels = titles))
}))
ggplot(curves, aes(x, height)) +
  geom_line(linewidth = 0.9, colour = "#0f7981") +
  facet_wrap(~when, ncol = 2, scales = "free_y") +
  scale_x_continuous(breaks = c(0, 50, 100)) +
  scale_y_continuous(breaks = NULL, limits = c(0, NA)) +
  labs(x = "Share with heart disease, in 100", y = "Belief")
```

``` r
k10 <- sum(ill[1:10])
rbind(after_10 = qbeta(c(0.025, 0.975), 1 + k10, 1 + 10 - k10),
      after_302 = qbeta(c(0.025, 0.975), 1 + k, 1 + n - k))
```

                   [,1]      [,2]
    after_10  0.3902574 0.8907366
    after_302 0.4016348 0.5133719

``` r
ten_ci <- qbeta(c(0.025, 0.975), 1 + k10, 1 + 10 - k10)
all_ci <- qbeta(c(0.025, 0.975), 1 + k, 1 + n - k)
```

{{% lectures/then %}}
Bayes' rule for a share, and why counting is enough
{{% /lectures/then %}}
{{% /lectures/code %}}

## The same patients in any order

Would another morning have ended somewhere else? The pocket does not remember
which card went in first. <a href="#fig-order" class="quarto-xref">Figure 3</a> shows the doctor's guess along three
shuffled orders, and along the order in which the folder is filed. The folder is
sorted by diagnosis: its first 164 patients are all
free of disease.

<figure id="fig-order">
<img src="figures/fig-order-1.svg" alt="The best guess against the number of patients seen, from 0 to 302. Three solid lines start at 50, jump about, and draw close together near 46 after about 150 patients. A dashed line drops to almost zero, stays there until patient 164, then climbs steeply. All four meet at 46 at the end." loading="lazy">
<figcaption>Figure 3: Four orders, one end. The dashed line reads the folder as filed, sorted by diagnosis.</figcaption>
</figure>

All four end at 46, on the same curve. One at a time or all at once,
the answer is the same.

The road there is another matter. A doctor who reads the folder from the top
would say after 164 patients that under 1 in 100 are ill, with
an interval that stops near 2. That is confident and very wrong.
Our sum takes for granted that each patient is a fresh draw from the same share,
so that the order tells us nothing. When patients arrive sorted, or the kind of
people coming in changes, that is false, and the narrow interval misleads.

{{% lectures/deeper %}}
Why the order cannot matter, and when it would
<!--slot-->

Each patient multiplies the curve by \(\theta\) or by <span class="lc-nowrap">\(1-\theta\).</span> In a product
the order of the factors is free, so with \(k\) ill among \(n\)

$$\text{likelihood} = \theta^{k} (1-\theta)^{n-k}$$

whatever the order. The counts \(k\) and \(n\) are all that the data need to hand
over.

The model behind this says that patients are **exchangeable**: before seeing them,
we would give any reordering the same chance. It is an assumption about the way
patients reach us, and no calculation on the two counts can test it. Looking at
the order can. Our shuffled list changes between "ill" and "not ill"
143 times. The filed folder changes once.

If patients drift over the years, one remedy is to let old patients count for
less, and another is a model in which the share moves. Both are choices to state
in advance.

{{% lectures/code %}}

``` r
c(shuffled = sum(diff(ill) != 0),
  as_filed = sum(diff(heart$disease) != 0))
```

    shuffled as_filed 
         143        1 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So the order is harmless once everybody is in. The starting cards are not.

{{% lectures/code %}}

``` r
path <- function(d) (1 + cumsum(d)) / (2 + seq_along(d))
set.seed(3)
orders <- list(ill, sample(ill), sample(ill), heart$disease)
guesses <- sapply(orders, function(d) 100 * path(d)[c(10, 100, n)])
dimnames(guesses) <- list(paste("after", c(10, 100, n)),
                          c("order_1", "order_2", "order_3", "filed"))
round(guesses, 1)
```

              order_1 order_2 order_3 filed
    after 10     66.7    16.7    41.7   8.3
    after 100    45.1    36.3    49.0   1.0
    after 302    45.7    45.7    45.7  45.7

``` r
filed <- rle(heart$disease)$lengths[1] # first run in the folder
stuck <- path(heart$disease)[filed]
stuck_top <- qbeta(0.975, 1, 1 + filed)
```

``` r
lines_df <- do.call(rbind, lapply(seq_along(orders), function(i) {
  data.frame(seen = 0:n, guess = 100 * c(0.5, path(orders[[i]])),
             run = i,
             kind = if (i < 4) "Shuffled" else "As filed")
}))
ggplot(lines_df, aes(seen, guess, group = run,
                     colour = kind, linetype = kind)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Patients seen", y = "Best guess, in 100",
       colour = NULL, linetype = NULL)
```

{{% lectures/then %}}
Why the order cannot matter, and when it would
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two colleagues, one folder

The doctor and the director now both read the whole folder.

{{% lectures/walkthrough id="2" %}}
Where does each of them stand after everybody?
<!--slot-->

1.  The folder has 138 ill patients and 164 others.

2.  The doctor adds them to 1 and 1.

    139 / 304 = 45.7 in 100

3.  The director adds them to 20 and 80.

    158 / 402 = 39.3 in 100

{{% lectures/result %}}

They started 30 apart and end
6 apart, in patients
per 100.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
data <- c(ill = k, well = n - k)
after <- c(doctor = belief(doctor + data),
           director = belief(director + data))
round(100 * after, 1)
```

      doctor director 
        45.7     39.3 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

They are much closer and still disagree, as <a href="#fig-meet" class="quarto-xref">Figure 4</a> shows.

<figure id="fig-meet">
<img src="figures/fig-meet-1.svg" alt="Two bands against the number of patients seen. The doctor's starts very wide around 50 and narrows quickly. The director's starts near 20 and climbs slowly. By 302 patients the doctor is near 46 and the director near 39, and the bands overlap only partly." loading="lazy">
<figcaption>Figure 4: The doctor (solid) and the director (dashed), with 95% credible intervals. Both starts are invented.</figcaption>
</figure>

The director's 100 imagined patients weigh as much as 100 real ones. More data
bring two such people together, but slowly if a starting pocket is heavy. If the
share held steady, these two would come within 1 in 100 only after about
2,500 patients.

Is the director wrong? That depends on whether those earlier patients were like
ours. If they came from a clinic for milder complaints, they should count for far
less. A prior is a claim about the world and needs a reason that others can
check, so the statistician writes it down before the data arrive. Where good ones
come from is the subject of
[Where Beliefs Come From](/lectures/bayesian-statistics/priors/).

An analyst asks two things of any start.

{{% lectures/deeper %}}
How far the answer depends on the start, and does it find the truth?
<!--slot-->

**Sensitivity.** Repeat the sum with other reasonable priors and report how far
the answer moves. The interval of the director lies visibly lower. If the share of
ill patients stays at \(p\) in 100, the gap between a flat start and the director's
cards, also counted in patients per 100, is close to

$$\text{gap} = \frac{100\,(p - 20)}{100 + n}$$

where \(n\) is the number of real patients. It shrinks only as they come to
outnumber the imagined ones.

{{% lectures/table id="tbl-priors" %}}
<div class="table-scroll">

| Cards: ill and not | Best guess | 95% interval |
|:-------------------|-----------:|-------------:|
| 1 and 1            |         46 |     40 to 51 |
| 0.5 and 0.5        |         46 |     40 to 51 |
| 5 and 5            |         46 |     40 to 51 |
| 20 and 80          |         39 |     35 to 44 |

</div>
<!--slot-->
Table 1: The same patients, different starting pockets.
{{% /lectures/table %}}

**A known truth.** Here all patients are **simulated**. We pick a share, draw
302 invented patients from it, form the 95% interval, and see whether it holds the
share we picked. We repeat this 10,000 times. When the shares themselves are drawn
from the flat prior, the interval should succeed in 95 of 100 cases, and it does.
When the truth is fixed at 46 in 100 and we start from the director's cards, it
succeeds far less often. A confident start in the wrong place gives confident
intervals in the wrong place.

In our run the figures were 95 and 22 in 100.

**For a report.** "Starting from a flat prior, the posterior mean share with heart
disease was 46% (95% credible interval 40 to
51%), from 138 of 302 patients who had angiography."
Add the reason for the prior and what another one gives. Bayesian methods of this
kind are also used to design and analyse clinical trials.[^5]

{{% lectures/code %}}

``` r
priors <- rbind(c(1, 1), c(0.5, 0.5), c(5, 5), c(20, 80))
post <- priors + rep(c(k, n - k), each = 4)
sens <- data.frame(
  start = paste(priors[, 1], "and", priors[, 2]),
  guess = pc(post[, 1] / rowSums(post)),
  interval = paste(pc(qbeta(0.025, post[, 1], post[, 2])), "to",
                   pc(qbeta(0.975, post[, 1], post[, 2]))))
knitr::kable(sens, align = "lrr",
             col.names = c("Cards: ill and not", "Best guess",
                           "95% interval"))
```

``` r
set.seed(4)
covers <- function(truth, a, b) {
  x <- rbinom(10000, n, truth) # ill among n simulated patients
  low <- qbeta(0.025, a + x, b + n - x)
  high <- qbeta(0.975, a + x, b + n - x)
  mean(low < truth & truth < high)
}
flat_any <- covers(runif(10000), 1, 1)
director_46 <- covers(0.46, 20, 80)
c(flat = flat_any, director = director_46)
```

        flat director 
      0.9502   0.2233 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

A heavy start is slow to move. There is one kind that never moves.

{{% lectures/code %}}

``` r
who <- c("Doctor", "Director")
starts <- list(doctor, director)
meet <- do.call(rbind, lapply(1:2, function(i) {
  a <- starts[[i]][["ill"]] + c(0, cumsum(ill))
  b <- starts[[i]][["well"]] + c(0, cumsum(!ill))
  data.frame(seen = 0:n, guess = 100 * a / (a + b),
             low = 100 * qbeta(0.025, a, b),
             high = 100 * qbeta(0.975, a, b), who = who[i])
}))
ggplot(meet, aes(seen, guess, colour = who, linetype = who)) +
  geom_ribbon(aes(ymin = low, ymax = high, fill = who),
              alpha = 0.18, colour = NA) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(
    values = c(Doctor = "#0f7981", Director = "#8a4b00"),
    breaks = who,
    aesthetics = c("colour", "fill")) +
  scale_linetype_manual(
    values = c(Doctor = "solid", Director = "dashed"),
    breaks = who) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Patients seen", y = "Share, in 100",
       colour = NULL, fill = NULL, linetype = NULL)
```

{{% lectures/then %}}
How far the answer depends on the start, and does it find the truth?
{{% /lectures/then %}}
{{% /lectures/code %}}

## A belief that cannot move

The director is irritated. "It is never above 40 in 100." Put that into the
curve, level up to 40 and a height of exactly zero above, and show it everybody.

<figure id="fig-never">
<img src="figures/fig-never-1.svg" alt="Two panels of curves. Above, with a level start, a symmetric hill centred near 46. Below, with nothing allowed above 40, the curve rises steeply to a sharp peak just under 40 and is zero beyond it. A dotted line marks 40 in both." loading="lazy">
<figcaption>Figure 5: All 302 patients, seen from two starts. A height of zero stays zero.</figcaption>
</figure>

With a level start, the chance that the share is above 40 is now 98 in
100. In the director's curve it is zero, and the belief is pushed up against the
wall, with a best guess of 39. Imagine ten times as many
patients, ill in the same proportion: the guess creeps to 39.9
and still cannot pass 40. Zero times anything is zero.

Had the director kept just 1 part in 100 of belief above 40, our 302 patients
would have raised it to 23 in 100. Four times as many, ill in the same
proportion, would take it past 99.[^6] Slow, but it gets there. Give
nothing a height of zero unless it cannot happen.

{{% lectures/code %}}

``` r
grid <- seq(0.0005, 0.9995, 0.001)
free <- dbeta(grid, 1 + k, 1 + n - k)  # flat start
wall <- ifelse(grid < 0.4, free, 0)     # zero above 40 in 100
wall <- wall / sum(wall * 0.001)
wall_guess <- sum(grid * wall * 0.001)
above <- 1 - pbeta(0.4, 1 + k, 1 + n - k)
many <- 10 # imagine ten times as many, in the same proportion
m_grid <- dbeta(grid, 1 + many * k, 1 + many * (n - k), log = TRUE)
m_wall <- ifelse(grid < 0.4, exp(m_grid - max(m_grid[grid < 0.4])), 0)
many_guess <- sum(grid * m_wall) / sum(m_wall)
round(100 * c(wall = wall_guess, ten_times = many_guess), 1)
```

         wall ten_times 
         39.0      39.9 

``` r
panels <- c("The doctor: any share possible",
            "The director: nothing above 40")
never <- data.frame(
  x = 100 * rep(grid, 2), height = c(free, wall),
  who = factor(rep(panels, each = length(grid)), levels = panels))
ggplot(never, aes(x, height)) +
  geom_vline(xintercept = 40, linetype = "dotted") +
  geom_line(linewidth = 0.9, colour = "#0f7981") +
  facet_wrap(~who, ncol = 1, scales = "free_y") +
  coord_cartesian(xlim = c(25, 60)) +
  scale_y_continuous(breaks = NULL) +
  labs(x = "Share with heart disease, in 100", y = "Belief")
```

``` r
# log of the average likelihood of the data between lo and hi
evidence <- function(k, n, lo, hi) {
  area <- pbeta(hi, k + 1, n - k + 1) - pbeta(lo, k + 1, n - k + 1)
  log(area) + lbeta(k + 1, n - k + 1) - log(hi - lo)
}
# belief above 40 after the data, with 1 part in 100 there before
crack <- function(k, n, start = 0.01) {
  up <- log(start) + evidence(k, n, 0.4, 1)
  down <- log(1 - start) + evidence(k, n, 0, 0.4)
  1 / (1 + exp(down - up))
}
round(100 * c(all = crack(k, n), four_times = crack(4 * k, 4 * n)),
      1)
```

           all four_times 
          23.2       99.6 

{{% /lectures/code %}}

## Who walks in next?

The doctor has had enough of curves. "The next patient. Ill or not?"

Average over every share, weighted by how believable it is, and the chance that
the next patient is ill comes out as our best guess, 46 in 100. It
knows nothing of this person's age or pain, and holds only for people who reach a
clinic the way ours did.

Two patients at once hold a surprise. Go back to the start of the morning.

{{% lectures/walkthrough id="3" %}}
Before seeing anybody, how likely are two ill patients in a row?
<!--slot-->

1.  The first is ill with a chance of

    1 / 2

2.  Suppose so. The pocket now holds 2 ill cards of 3.

    2 / 3

3.  Multiply.

    1/2 × 2/3 = 1/3

{{% lectures/result %}}

The chance is one in three. Had we known the share to be exactly half, it would
be one in four.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
first <- belief(doctor)                      # 1 card of 2
second <- belief(doctor + c(ill = 1, well = 0)) # 2 of 3
c(both = first * second, known_half = 0.5 * 0.5)
```

          both known_half 
     0.3333333  0.2500000 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The difference is what the first patient teaches us. An ill one hints at a high
share, which makes a second ill one likelier. So while the share is unknown,
extreme runs are more common. A forecast for patients not yet seen, doubt
included, is called a **predictive distribution**. <a href="#fig-ten" class="quarto-xref">Figure 6</a> shows it for the next
ten.

<figure id="fig-ten">
<img src="figures/fig-ten-1.svg" alt="Three bar charts of the number ill among the next ten. Before any patient all eleven bars are equal, while the rings form a hill at 5. After five patients the bars lean to high numbers and are flatter than the rings. After all 302 the bars form a hill at 4 and 5, and the rings sit on top of them." loading="lazy">
<figcaption>Figure 6: How many of the next ten are ill. Bars include the doubt about the share. Rings show what we would say if the share were exactly our best guess.</figcaption>
</figure>

Before the first patient, every count from none to ten is equally likely. After
all 302, bars and rings nearly match, because little doubt about the share is
left.

{{% lectures/keynumber %}}
2 to 8
<!--slot-->

of the next ten patients will have heart disease, with a probability of
97 in 100.

{{% /lectures/keynumber %}}

We had pinned the share down to 40 to 51 in 100. For
ten patients the range is far wider, 20 to
80 in 100. More patients in the folder shrink our doubt about
the share. They cannot shrink the luck of which ten walk in next. Whoever
prepares for exactly 5 ill patients has misread us.

{{% lectures/deeper %}}
The formula for the next ten, and a check
<!--slot-->

With a posterior that is a beta with numbers \(a\) and <span class="lc-nowrap">\(b\),</span> the chance of \(x\)
ill among the next \(m\) is the **beta-binomial**:

$$P(x) = \binom{m}{x} \frac{B(a+x,\, b+z)}{B(a, b)}$$

Here \(z = m - x\) are not ill, \(B\) is the beta function, and
\(\binom{m}{x}\) counts the ways to choose which \(x\) are ill. Its mean is <span class="lc-nowrap">\(m\mu\),</span> with <span class="lc-nowrap">\(\mu = a/(a+b)\).</span> Its variance is the
usual binomial one, stretched:

$$m \mu (1-\mu) \, \frac{a+b+m}{a+b+1}$$

The last factor tends to 1 as the cards pile up.

The same forecast can be simulated, which works for models with no formula: draw a
share from the posterior, then draw ten patients with that share, and repeat.
These patients are **simulated**. In our run no chance differs from the formula's
by more than 0.2 in 100.

Plugging the best guess straight into the binomial, the rings in the figure, leaves
out the doubt about the share. With few patients that gives ranges that are too
narrow.

{{% lectures/code %}}

``` r
set.seed(5)
shares <- rbeta(1e5, 1 + k, 1 + n - k)
drawn <- rbinom(1e5, 10, shares)
both <- cbind(formula = 100 * now,
              simulated = 100 * tabulate(drawn + 1, 11) / 1e5)
rownames(both) <- 0:10 # ill among the next ten
round(both, 1)
```

       formula simulated
    0      0.3       0.2
    1      2.0       2.0
    2      7.3       7.3
    3     15.9      16.0
    4     23.1      22.9
    5     23.4      23.4
    6     16.6      16.8
    7      8.2       8.1
    8      2.7       2.6
    9      0.5       0.5
    10     0.0       0.0

``` r
gap_most <- max(abs(both[, "formula"] - both[, "simulated"]))
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
next_ten <- function(a, b) { # chance of 0, 1, ..., 10 ill
  choose(10, 0:10) * beta(a + 0:10, b + 10 - 0:10) / beta(a, b)
}
range95 <- function(p) {
  c(which(cumsum(p) >= 0.025)[1], which(cumsum(p) >= 0.975)[1]) - 1
}
now <- next_ten(1 + k, 1 + n - k)
round(100 * setNames(now, 0:10))
```

     0  1  2  3  4  5  6  7  8  9 10 
     0  2  7 16 23 23 17  8  3  1  0 

``` r
now_range <- range95(now)
now_inside <- sum(now[(now_range[1]:now_range[2]) + 1])
```

``` r
stages <- c("Before any patient", "After 5 patients",
            "After all 302")
forecast <- do.call(rbind, lapply(1:3, function(i) {
  d <- ill[seq_len(c(0, 5, n)[i])]
  a <- 1 + sum(d)
  b <- 1 + sum(!d)
  data.frame(ill = 0:10, bar = 100 * next_ten(a, b),
             ring = 100 * dbinom(0:10, 10, a / (a + b)),
             stage = factor(stages[i], levels = stages))
}))
ggplot(forecast, aes(ill)) +
  geom_col(aes(y = bar), fill = "#0f7981", width = 0.7) +
  geom_point(aes(y = ring), shape = 21, size = 2.6,
             colour = "#161c26", fill = "white") +
  facet_wrap(~stage, ncol = 1) +
  scale_x_continuous(breaks = 0:10) +
  labs(x = "Ill among the next ten", y = "Chance, in 100")
```

{{% lectures/then %}}
The formula for the next ten, and a check
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we can tell the doctor

One more patient should move us by their surprise, shared among all the patients
we then hold, real and imagined. Early on that is a lot, and after 302 it is
under 0.2 in 100. The share with heart disease is
about 46 in 100, plausibly 40 to 51. Of
the next ten, expect 2 to 8.

None of this says why anybody is ill, or what to do for the one in front of you.
It describes who came to one clinic, decades ago.

"Yes or no, I follow," says the doctor. "Now do dengue cases, a count for each
province. And blood pressure." We have one curve for one kind of question. What
about counts and pressures?

Next: [Curves That Stay in the Family](/lectures/bayesian-statistics/families/).

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. CC BY 4.0.

[^2]: Detrano, R., et al. (1989). International application of a new
    probability algorithm for the diagnosis of coronary artery disease. *American
    Journal of Cardiology*, 64(5), 304-310.
    <https://doi.org/10.1016/0002-9149(89)90524-9>. The definition of disease is
    in the notes that come with the dataset.

[^3]: Bayes, T. (1763). An essay towards solving a problem in the doctrine of
    chances. *Philosophical Transactions of the Royal Society of London*, 53,
    370-418. <https://doi.org/10.1098/rstl.1763.0053>

[^4]: Etz, A., & Vandekerckhove, J. (2018). Introduction to Bayesian inference
    for psychology. *Psychonomic Bulletin & Review*, 25(1), 5-34.
    <https://doi.org/10.3758/s13423-017-1262-3>

[^5]: Goligher, E. C., Heath, A., & Harhay, M. O. (2024). Bayesian
    statistics for clinical research. *The Lancet*, 404(10457), 1067-1076.
    <https://doi.org/10.1016/s0140-6736(24)01295-9>

[^6]: For more on stubborn priors, and on updating in steps, see chapter 4 of
    Johnson, A. A., Ott, M. Q., & Dogucu, M., *Bayes Rules!*
    <https://www.bayesrulesbook.com/chapter-4>
