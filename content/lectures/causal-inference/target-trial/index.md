---
title: The Trial We Could Not Run
description: >-
  The director wants an answer from old records. We write down the trial we
  would have run, copy it row by row, and see how far a late clock or a look
  into the future can move the result.
date: 2022-07-09T00:00:00.000Z
weight: 110
tags:
  - causal-inference
  - study-design
  - r
math: true
aliases:
  - /lectures/causal/target-trial/
  - /lectures/causal/target-trial/slide/
params:
  kind: lecture
---


The clinic's file is back on the director's desk, and next to it the budget line
for the blood pressure medicine is still blank. The director wants a figure this
afternoon. At [the heart clinic](/lectures/causal-inference/question/), where you look
after the numbers, that sounds like five minutes' work.
Take the patients who got the medicine, take those who never did, and count the
heart attacks and strokes.

The statistician, down from the office upstairs, asks "Which trial are you
copying?"

"None," says the director. "We have the data."

The clinic's file holds 2,500 patients with high blood pressure, seen
every three months for up to three years. All were untreated at first. At any
visit the doctor could start the medicine, and nobody who started it stopped.
Each patient is watched until a heart attack or stroke, until they stop coming,
or to the end.

{{% lectures/code %}}

``` r
clinic <- read.csv("../../data/clinic.csv") # simulated
people <- max(clinic$patient)
head(clinic, 3)
```

      patient visit age female smoker diabetes pressure medicine event left
    1       1     0  69      1      0        1      173        1     0    0
    2       1     1  69      1      0        1      159        1     0    0
    3       1     2  69      1      0        1      161        1     0    0

{{% /lectures/code %}}

## Counting, then counting carefully

{{% lectures/walkthrough id="1" %}}
How often did takers and others have a heart attack or stroke?
<!--slot-->

1.  1,492 patients got the medicine at some visit, and
    108 of them had a heart attack or stroke.

    108 / 1,492 × 1,000 =
    72.4

2.  1,008 never got it, and 152 of them
    had one.

    152 / 1,008 × 1,000 =
    150.8

{{% lectures/result %}}

In every 1,000, 78 fewer of the takers
had a heart attack or stroke.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{per 1,000} = \frac{\text{events}}{\text{patients}} \times 1000$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# per patient: ever on the medicine? ever an event?
took <- tapply(clinic$medicine, clinic$patient, max)
had <- tapply(clinic$event, clinic$patient, max)
counts <- table(took, had)
counts
```

        had
    took    0    1
       0  856  152
       1 1384  108

``` r
share <- counts[, "1"] / rowSums(counts)
round(1000 * share, 1)
```

        0     1 
    150.8  72.4 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The director's first sum counted visits, and this one counts patients.

"You gave it to the people with high pressure," says the statistician to the
doctor. The two groups already differed before the medicine did anything, which
is called **confounding**. A familiar remedy is to [weight people until the two
groups look alike](/lectures/statistics/causal/). We do that for pressure,
diabetes, age, sex and smoking at the first visit.

The director's 78 becomes
172 fewer in 1,000. More care gave more than twice the
answer, so something else is wrong, and we have not yet said what we are trying
to measure.

{{% lectures/code %}}

``` r
# risk within the visits given, with a weight on every row:
# 1 minus the chance of getting through each visit in turn
risk <- function(w, visit = clinic$visit, event = clinic$event) {
  hazard <- rowsum(w * event, visit) / rowsum(w, visit)
  1 - prod(1 - hazard)
}
first <- clinic[clinic$visit == 0, ]
model <- glm(took ~ pressure + diabetes + age + female + smoker,
             binomial, first)
e <- fitted(model)[clinic$patient] # chance of ever taking it
ever <- took[clinic$patient]
held <- c(with = risk((ever == 1) / e),
          without = risk((ever == 0) / (1 - e)))
round(1000 * held, 1)
```

       with without 
       69.3   241.5 

``` r
# the same visit by visit, with nothing held equal
plain <- c(with = risk(as.numeric(ever == 1)),
           without = risk(as.numeric(ever == 0)))
round(1000 * plain, 1)
```

       with without 
       76.7   167.4 

{{% /lectures/code %}}

## Write the trial down first

So we describe the trial we would run if we could, called the **target trial**.
Working it out from records is **emulating** it.[^1] The six lines on the
director's sheet (who, the action, against what, the outcome, by when and the
measure) give most of its **protocol**. Each row is written once for the trial
and once for the records.

{{% lectures/table %}}
<div class="table-scroll">

| Part | The trial | The copy |
|:-----------------------|:-----------------------|:-----------------------|
| Who | high blood pressure, not yet treated | patients at their first visit |
| Strategies | start by the second visit, or never start | the same two |
| Who gets which | drawn by lot | no lot, so five things are held equal |
| Clock starts | when the lot is drawn | at the first visit |
| Result, and by when | heart attack or stroke, within three years | as recorded |
| Comparison | how many fewer, if all keep to their strategy | the same |

</div>
<!--slot-->
The trial we could not run, and its copy.
{{% /lectures/table %}}

We change one of the six lines. The sheet compared starting at the first visit
with never starting, but no clinic can start everybody the day they walk in. A
trial would allow some time, called a **grace period**, so ours says "start by
the second visit", meaning at the first visit or three months later.

A program made these patients, so we can also run this trial inside the
computer, on half a million people like ours under each strategy.

Under "never", 173 in 1,000 have a heart attack or
stroke within three years. Under "start by the second visit" it is
95, so the trial would find 78
fewer. Two errors in the director's 78
happened to cancel, and holding pressure equal mended only one.

{{% lectures/deeper %}}
Where the truth comes from, and what the comparison assumes
<!--slot-->

Late starts and prior users can mislead badly. On the health records of British
adults, earlier ways of analysis made statins, cholesterol drugs, look strongly
protective against cancer. An emulated trial on the same records found almost no
difference.[^2]

The step from the director's 78 to
172 has two parts. From the second count on we go visit by
visit, so that people who stopped coming count for as long as they came. That
alone gives 91. Holding five
things equal does the rest.

The computer runs the same people with the same throws of the dice under three
rules. A patient who follows "start by the second visit" starts at the first
visit if the doctor's habit says so, and otherwise at the second. So the truth
for that strategy mixes two of the runs, each patient in the shares
\(\pi\) and <span class="lc-nowrap">\(1 - \pi\),</span> where \(\pi\) is the doctor's chance of starting at
once. A grace period must say when in it people start. Ours says: as the doctors
here tend to.

The comparison is a **risk difference** between two strategies, <span class="lc-nowrap">\(g\):</span>

$$RD = R(\text{never}) - R(\text{second visit})$$

\(R(g)\) is the share with an event by three years if all followed <span class="lc-nowrap">\(g\).</span> It is
the effect of *keeping to* a strategy, the **per-protocol effect**. The effect
of being *told* to follow one, the intention-to-treat effect, cannot be had here:
at the first visit everybody's records fit both, so there are no two groups to
compare.[^3]

To read the copy as \(RD\) we assume three things. **Exchangeability**: among
people alike in what was measured at a visit, those who start do not differ in
their risk for any other reason, and likewise those who stop coming.
**Positivity**: at every pressure and visit, both starting and not starting
happen to somebody. **Consistency**: what we saw in a person who kept to a
strategy is what would happen if we had them keep to it.

A patient here is eligible at every visit before the medicine starts, so one
could emulate a new trial at each of those visits and pool them. That uses more
of the data. We keep to the first visit.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
source("../../data/clinic.R") # the program behind the file
size <- 5e5
# three worlds: the same invented people with the same luck
world <- function(plan) {
  set.seed(2022)
  run <- follow(size, plan, leaving = FALSE)
  run[, c("patient", "visit", "pressure", "diabetes", "event")]
}
at_once <- world(function(visit) 1)
at_second <- world(function(visit) as.numeric(visit >= 1))
never <- world(function(visit) 0)
# the doctor's habit at the first visit, as the program has it
start_rows <- at_once[at_once$visit == 0, ]
habit <- with(start_rows,
  plogis(-2.6 + 0.09 * (pressure - 150) + 0.5 * diabetes))
# events so far, visit by visit, as a share of all
so_far <- function(run, who = 1) {
  cumsum(rowsum(who * run$event, run$visit)[, 1]) / size
}
true_with <- so_far(at_once, habit[at_once$patient]) +
  so_far(at_second, 1 - habit[at_second$patient])
true_never <- so_far(never)
true_first <- so_far(at_once)
truth <- c(with = true_with[[12]], never = true_never[[12]],
           from_first_visit = true_first[[12]])
round(1000 * truth, 1)
```

                with            never from_first_visit 
                95.0            172.8             89.0 

``` r
rm(at_once, at_second, never)
```

{{% /lectures/code %}}

## The clock starts once

In a trial, the clock starts when the lot is drawn. Records are already
complete, so [where it starts](/lectures/survival-analysis/time-zero/) is our
choice, and two of the choices are tempting.

One file of 2,500 can mislead by luck, so each way of counting is
also run on 200 simulated clinics of that size and averaged.

**Start late.** Suppose the clinic began to record heart attacks and strokes
only after a year. We still know who started when, and count from the one-year
visit. Everybody who had a heart attack or stroke in the first year is gone. Our
file then gives 9 fewer in 1,000, and the 200 clinics
58. That answers another question, about two years in
people who got through one, where the truth is 61. A
medicine that does its harm in the first months would look safe.

**Count those already on it.** At the one-year visit, compare everybody then on
the medicine with everybody else, holding that day's pressure equal. Most of the
treated have a pressure that the medicine has already lowered. Holding it equal
sets them beside people who needed no help to reach it, and removes much of what
the medicine did. Our file gives 22 fewer and the
200 clinics 25, both far short of
61.

The director's count did something else again.

{{% lectures/code %}}

``` r
# a running product within each patient
running <- function(x, id) {
  total <- cumsum(log(x))
  top <- match(id, id) # each patient's first row
  exp(total - total[top] + log(x[top]))
}
# the two copies and their weights; m: times a patient counts
weigh <- function(d, m = rep(1, nrow(d)), guess = NULL) {
  id <- d$patient
  on <- which(d$medicine == 1)
  start <- rep(99, max(id)) # visit of the start, 99: never
  start[rev(id[on])] <- rev(d$visit[on])
  start <- start[id]
  # chance of starting at a visit, if not yet on the medicine
  open <- d$visit <= start
  x <- cbind(1, d$pressure, d$diabetes, d$age, d$female,
             d$smoker)
  starting <- glm.fit(x[open, ], d$medicine[open], m[open],
                      guess$starting, family = binomial())
  p <- plogis(drop(x %*% starting$coefficients))
  # chance of not coming back after a visit without an event
  alive <- d$event == 0
  z <- cbind(1, d$pressure, d$smoker)
  leaving <- glm.fit(z[alive, ], d$left[alive], m[alive],
                     guess$leaving, family = binomial())
  q <- plogis(drop(z %*% leaving$coefficients))
  stay <- running(1 - q, id) / (1 - q) # still coming by now
  # copy "start by the second visit" (visit 1)
  p1 <- rep(NA, max(id))
  p1[id[d$visit == 1]] <- p[d$visit == 1]
  w_with <- ifelse(d$visit == 0 | start == 0, 1,
                   ifelse(start == 1, 1 / p1[id], 0))
  # copy "never": weight 0 from the visit of the start
  w_never <- ifelse(d$medicine == 0, 1 / running(1 - p, id), 0)
  list(p = p, start = start, stay = stay,
       with = w_with / stay, never = w_never / stay,
       own_never = w_never,
       guess = list(starting = starting$coefficients,
                    leaving = leaving$coefficients))
}
```

``` r
# chance of a yes in `a`, from the five things on the rows given
chance <- function(a, rows, m, d) {
  x <- cbind(1, d$pressure, d$diabetes, d$age, d$female,
             d$smoker)
  fit <- glm.fit(x[rows, ], a[rows], m[rows], family = binomial())
  plogis(drop(x %*% fit$coefficients))
}
# each way of counting: risk with and without the medicine
compare <- function(d, m = rep(1, nrow(d)), guess = NULL) {
  d <- d[m > 0, ] # leave out patients not drawn (faster)
  m <- m[m > 0]
  w <- weigh(d, m, guess)
  id <- d$patient
  two <- function(a, b, keep = TRUE) {
    v <- d$visit[keep]
    y <- d$event[keep]
    c(with = risk(m[keep] * a[keep], v, y),
      without = risk(m[keep] * b[keep], v, y))
  }
  # the copy of the trial, and the same with weights capped
  copy <- two(w$with, w$never)
  capped <- two(pmin(w$with, 50), pmin(w$never, 50))
  # a clock one year late (visit 4)
  late <- two(w$with, w$never, d$visit >= 4)
  # already treated: groups and clock at visit 4
  at <- d$visit == 4
  then <- function(x) { # each patient's value at visit 4
    y <- rep(NA, max(id))
    y[id[at]] <- x[at]
    y[id]
  }
  e <- then(chance(d$medicine, at, m, d))
  on <- then(d$medicine)
  since <- then(w$stay) / w$stay
  already <- two((on == 1) / e * since,
    ifelse(on == 0, w$own_never / then(w$own_never), 0) /
      (1 - e) * since,
    keep = d$visit >= 4 & !is.na(on))
  # groups by who ever took it, counted from the first visit
  took <- as.numeric(w$start < 99)
  e <- chance(took, d$visit == 0, m, d)[match(id, id)]
  ever <- two(took / e, (1 - took) / (1 - e))
  # one group each, by what was done by the second visit
  one <- two(w$with * (w$start <= 1), w$never * (w$start > 1))
  # the two copies, cut but not weighted
  bare <- two(as.numeric(w$with > 0), as.numeric(w$never > 0))
  rbind(copy, capped, late, already, ever, one, bare)
}
```

``` r
w <- weigh(clinic)
ours <- compare(clinic)
round(1000 * ours, 1)
```

             with without
    copy     99.8   136.5
    capped  103.6   139.5
    late     77.2    86.1
    already  66.4    87.9
    ever     69.3   241.5
    one     100.8   137.6
    bare    124.4   113.9

``` r
fewer <- ours[, "without"] - ours[, "with"]
round(1000 * fewer, 1)
```

       copy  capped    late already    ever     one    bare 
       36.7    35.9     8.9    21.5   172.1    36.9   -10.5 

``` r
set.seed(2)
many <- replicate(200, {
  again <- compare(follow(2500), guess = w$guess)
  again[, "without"] - again[, "with"]
})
usual <- rowMeans(many)
round(1000 * usual, 1)
```

       copy  capped    late already    ever     one    bare 
       73.5    66.3    58.4    25.3   205.0    78.1    -2.0 

{{% /lectures/code %}}

## Nobody may be sorted by the future

To count as a "taker", a patient had to reach the visit at which the medicine
was started. A heart attack before it made that person a never-taker.

Of all the time the takers were watched, 31% came before
their first tablet. This is **immortal time**, shown with heart transplants in
[He Had to Live to Get the Heart](/lectures/survival-analysis/time-dependent/).[^4]

So holding five things equal gave 172 fewer in 1,000
(95% interval 133 to
211), far from the truth of
78. An interval measures the play of chance and knows
nothing about a wrong design.

So groups must be fixed on the first day, although on that day many patients
could still end up in either.

{{% lectures/code %}}

``` r
started <- tapply(ifelse(clinic$medicine == 1, clinic$visit, 99),
                  clinic$patient, min)
visits <- table(clinic$patient) # visits watched, each patient
is_taker <- started < 99
before <- sum(started[is_taker]) / sum(visits[is_taker])
round(100 * before)
```

    [1] 31

``` r
# draw patients with replacement, all visits together
set.seed(1)
boot <- replicate(500, {
  drawn <- tabulate(sample(people, replace = TRUE), people)
  again <- compare(clinic, drawn[clinic$patient], w$guess)
  again[, "without"] - again[, "with"]
})
limits <- apply(boot, 1, quantile, c(0.025, 0.975))
round(1000 * limits)
```

          copy capped late already ever one bare
    2.5%   -14    -18  -39      -3  133 -17  -42
    97.5%   84     84   55      50  211  85   22

{{% /lectures/code %}}

## One person, two copies

A patient who leaves the first visit without the medicine may never start it, or
may start at the second visit with three months still to go. We cannot tell
which, and we may not wait to find out.

So we make two copies of every patient, one for each strategy, which is called
**cloning**. When the patient's records stop agreeing with a copy's strategy, we
stop watching that copy, and say that it is **censored**.

{{% lectures/walkthrough id="2" %}}
What happens to the copies of three patients?
<!--slot-->

1.  A starts the medicine at the second visit. The "start" copy is watched to
    the end, with no heart attack or stroke. The "never" copy is censored at
    month three.

2.  B has a heart attack or stroke before the second visit, without the medicine.
    Until then B's records agree with both strategies, so both copies count the
    event.

3.  C has no medicine at either of the first two visits, so the "start" copy is
    censored at month three. C starts at month 9, and there the
    "never" copy is censored. C's heart attack or stroke came later, and neither
    copy counts it.

{{% lectures/result %}}

Three patients become six copies, and every copy's clock starts at the first
visit.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
ids <- c(A = 222, B = 25, C = 17) # picked by hand
three <- clinic[clinic$patient %in% ids, ]
three$who <- names(ids)[match(three$patient, ids)]
three$chance <- round(w$p[clinic$patient %in% ids], 3)
rows <- three[order(three$who, three$visit), ]
rows[rows$visit <= 4,
     c("who", "visit", "pressure", "medicine", "event", "chance")]
```

         who visit pressure medicine event chance
    2271   A     0      161        0     0  0.279
    2272   A     1      156        1     0  0.196
    2273   A     2      149        1     0  0.114
    2274   A     3      135        1     0  0.034
    2275   A     4      130        1     0  0.022
    244    B     0      168        0     1  0.310
    170    C     0      154        0     0  0.104
    171    C     1      159        0     0  0.155
    172    C     2      159        0     0  0.155
    173    C     3      161        1     1  0.180

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-copies" class="quarto-xref">Figure 1</a> draws them.

<figure id="fig-copies">
<img src="figures/fig-copies-1.svg" alt="Three panels of two horizontal lines, over months 0 to 36. A: the start copy runs to month 36, the never copy is cut at month 3. B: both copies end in a heart attack or stroke before month 3. C: the start copy is cut at month 3 and the never copy at month 9, and the event after that, drawn in grey, belongs to neither." loading="lazy">
<figcaption>Figure 1: Three simulated patients, two copies each. A line stops where its copy stops being watched.</figcaption>
</figure>

Nobody has been sorted by anything that happened later. Had we instead waited
for the second visit and put each patient in one group, everybody like B would
have landed among the never-takers. In the 200 clinics that makes the medicine
look 5 in 1,000 better than the
copy does.

The cuts, though, are not made by lot.

{{% lectures/code %}}

``` r
strategy <- c("Start copy", "Never copy")
who <- paste("Patient", c("A", "B", "C"))
bars <- data.frame(
  who = factor(rep(who, each = 2), who),
  copy = factor(rep(strategy, 3), rev(strategy)),
  to = c(36, 3, 1.5, 1.5, 3, 3 * c_start),
  end = c("Watched to the end", "Censored",
          "Heart attack or stroke", "Heart attack or stroke",
          "Censored", "Censored"))
ends <- c("Watched to the end", "Censored",
          "Heart attack or stroke")
bars$end <- factor(bars$end, ends)
unseen <- data.frame(who = factor(who[3], who),
  copy = factor(strategy, rev(strategy)),
  x = 3 * max(k$visit) + 1.5)
ggplot(bars, aes(y = copy)) +
  geom_segment(aes(x = 0, xend = to, yend = copy, colour = copy,
                   linetype = copy), linewidth = 1.3) +
  geom_point(aes(to, shape = end, colour = copy), size = 3.5,
             stroke = 1.4) +
  geom_point(data = unseen, aes(x), shape = 4, size = 3.5,
             stroke = 1.4, colour = "#b4b7ba") +
  facet_wrap(~who, ncol = 1) +
  scale_colour_manual(values = c(never_col, with_col),
                      guide = "none") +
  scale_linetype_manual(values = c("solid", "42"),
                        guide = "none") +
  scale_shape_manual(values = c(16, 1, 4)) +
  scale_x_continuous(breaks = seq(0, 36, 6)) +
  guides(shape = guide_legend(ncol = 1)) +
  labs(x = "Months from the first visit", y = NULL,
       shape = NULL) +
  theme(legend.position = "top")
```

{{% /lectures/code %}}

## Those who stay count for more

The doctor starts the medicine when the pressure is high. So "never" copies are
cut mostly in people with high pressure, and the people left in that group have
lower pressure than those who were cut.

The copies that stay must therefore stand for those that were cut. If only one
in five copies like this one would still be there, this one counts for five.
This is the [weighting](/lectures/statistics/causal/) that [The Missing
Rows](/lectures/causal-inference/selection/) used for people who left. A
[logistic regression](/lectures/biostatistics/glm/) gives each chance of
starting, from the same five things.

{{% lectures/walkthrough id="3" %}}
How many people does a copy stand for?
<!--slot-->

1.  A started at the second visit. With a pressure of
    156, the chance of that was 0.196.

    1 / 0.196 = 5.1

2.  C's "never" copy passed three visits without starting. The chances of not
    starting at them were 0.896, 0.845, 0.845.

    1 / 0.896 × 1 / 0.845 × 1 / 0.845 =
    1.56

{{% lectures/result %}}

A's copy stands for 5.1 people, who are A and others
like A who did not start. C's stands for 1.56.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$W_k = \prod_{j \le k} \frac{1}{1 - p_j}$$

For the "never" copy, \(p_j\) is the chance of starting at visit <span class="lc-nowrap">\(j\).</span>

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
p_a <- a$chance[a$visit == 1]
p_c <- k$chance[k$visit < c_start]
c(A_start = 1 / p_a, C_never = 1 / prod(1 - p_c))
```

     A_start  C_never 
    5.102041 1.563071 

``` r
# the same from the unrounded chances
exact <- c(A_start = 1 / w$p[clinic$patient == ids["A"] &
                             clinic$visit == 1],
  C_never = 1 / prod(1 - w$p[clinic$patient == ids["C"] &
                             clinic$visit < c_start]))
round(exact, 2)
```

    A_start C_never 
       5.09    1.56 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The clinic now records who stops coming, and a second, small weight does the
same for those patients.

Some copies become very heavy. A patient with low pressure seldom starts at the
second visit, so in our file one who did counts for 155 people, the
trouble of [Nobody to Compare With](/lectures/causal-inference/overlap/). Yet without any
weights the 200 clinics show 2 in 1,000
more with the medicine, as if it did
nothing.

{{% lectures/deeper %}}
The weights in symbols, and a look at them
<!--slot-->

Write \(p_j\) for the chance of starting at visit <span class="lc-nowrap">\(j\),</span> given the five things
measured there and no medicine before. Visit 0 is the first one. The "never"
copy, still unstarted at visit <span class="lc-nowrap">\(k\),</span> has the weight \(W_k\) of the box above.
The "start" copy has weight 1 at the first visit. From the second visit on it has
weight 1 if the start was at the first, \(1 / p_1\) if at the second, and 0
otherwise. With \(q_j\) for the chance of not returning after visit <span class="lc-nowrap">\(j\),</span> both
are divided by the chance of still coming:

$$S_k = \prod_{j < k} (1 - q_j)$$

In each strategy the share with an event at visit <span class="lc-nowrap">\(k\),</span> among those still
watched, is a weighted one, and the risk is what is left after all 12:

$$h_k = \frac{\sum_i W_{ik} \, y_{ik}}{\sum_i W_{ik}}$$

$$R = 1 - \prod_{k=0}^{11} (1 - h_k)$$

\(y_{ik}\) is 1 if copy \(i\) has its event after visit <span class="lc-nowrap">\(k\),</span> and \(W_{ik}\)
is its weight there.

Look at the weights before trusting them.

Half of the "start" copies after the first visit weigh no more than
1.16, while the heaviest weigh
155 there and 229 under "never". Positivity
holds on paper and is thin in places. One habit from treatment weights does not
carry over. To tame them, people multiply by the average chance of what was done.
Doing that to the second-visit starters alone would change the mix of starting
times in the "start" copy.

{{% lectures/code %}}

``` r
quantile(w$with[w$with > 0 & clinic$visit > 0],
         c(0.5, 0.9, 0.99, 1))
```

           50%        90%        99%       100% 
      1.159073  15.154501  39.320726 155.441050 

``` r
quantile(w$never[w$never > 0], c(0.5, 0.9, 0.99, 1))
```

           50%        90%        99%       100% 
      1.356880   2.712402   9.513933 228.800070 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## What the copied trial says

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Rising lines from month 0 to 36. The copy reaches 100 per 1,000 with the medicine started by the second visit and 137 with never. The dashed truth ends at 95 and 173, so the never line of the copy stays well below the truth." loading="lazy">
<figcaption>Figure 2: Simulated patients. Solid: the copy made from our file. Dashed: the truth for the trial. People with a heart attack or stroke so far, per 1,000.</figcaption>
</figure>

In the copy, 100 in 1,000 have a heart attack or
stroke within three years if they start by the second visit, and
137 if they never start.

{{% lectures/keynumber %}}
37
<!--slot-->

fewer in 1,000 over three years with the medicine, in our copy of the trial. The
95% interval runs from 14 more to 84 fewer. The patients are simulated.

{{% /lectures/keynumber %}}

The interval comes from resampling patients: we draw 2,500 of them
again and again, each with all visits and both copies, and redo the whole sum.
The truth, 78, lies inside, and so does no difference at
all.

The method itself does well on average. Over the 200 clinics it averages
73, near 78, but one clinic can
land far from that. The middle 95 in 100 of them run from
no difference to 145 fewer, because a few copies weigh
very much and what happened to them steers the result. <a href="#tbl-ways" class="quarto-xref">Table 1</a> puts the ways
of counting side by side.

{{% lectures/table id="tbl-ways" %}}

<div class="table-scroll">

| Way of counting             | Our file (95% interval) | 200 clinics |
|:----------------------------|------------------------:|------------:|
| Copy of the trial           |          37 (−14 to 84) |          73 |
| Clock a year late           |           9 (−39 to 55) |          58 |
| Already on it, after a year |           22 (−3 to 50) |          25 |
| Sorted by who ever took it  |        172 (133 to 211) |         205 |

</div>

<!--slot-->
Table 1: Fewer heart attacks or strokes in 1,000 with the medicine; a negative number means more. Simulated data. The truth is 78 over three years, 61 over the two that the late starts cover.
{{% /lectures/table %}}
{{% lectures/deeper %}}
Resampling, capping the weights, and what to expect
<!--slot-->

Resample **patients**, not visits or copies, and refit both models every time,
or the interval ignores their uncertainty. We use percentiles of 500 draws.

A common move against heavy copies is to cap the weights.[^5] We capped at
50, a number to choose before seeing results.

In our file the cap changes little:
36 fewer instead of
37. Over the 200 clinics it cuts the spread (standard
deviation) from 41 to
27, and moves the average from
73 to 66, further from the
truth of 78. The cap buys a smaller spread with some bias, so report
both.

Is the average over the clinics, 73, truly short of
78? With a spread this wide, 200 clinics cannot place it
closer than a few in 1,000.

The interval from one file can also be too narrow here. Ours is
98 in 1,000 from end to end,
while the middle 95 in 100 of the clinics span
145. A file that happens to hold few of the rare, heavy
patients cannot show how much they would matter.

**What to report.** A copied trial can only be judged beside its original. The
**TARGET** guideline of 2025 asks authors to report both, row by row,[^6]
and to say that nobody was allocated by lot, how many patients and copies there
were, why copies were censored and how precise the result is. Following it lets
a reader see what was done, though it cannot make the study right.

**For a paper.** "We emulated a trial of starting the medicine by the second
visit against never starting, by cloning, censoring and inverse probability
weighting for pressure, diabetes, age, sex and smoking. Over three years the
risk of heart attack or stroke was 37 in 1,000 lower
(95% confidence interval from 84 lower to
14 higher; percentiles of 500 resamples of
patients). Nobody was allocated by lot."

{{% lectures/code %}}

``` r
both <- c("copy", "capped")
round(1000 * cbind(ours = fewer[both], clinics = usual[both],
  spread = apply(many[both, ], 1, sd)))
```

           ours clinics spread
    copy     37      73     41
    capped   36      66     27

``` r
round(1000 * limits[, both])
```

          copy capped
    2.5%   -14    -18
    97.5%   84     84

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The doctor reads the protocol twice. "Your rule is set at the first visit, and
then you watch who keeps it. I decide again at every visit. A high reading
brings the medicine, the medicine lowers the next reading, and that reading
decides what I do next." We used the later readings only to make up for the
copies we cut, so our trial describes a rule fixed on the first day and leaves
the doctor's habit out.

{{% lectures/code %}}

``` r
curve <- function(weight) {
  h <- rowsum(weight * clinic$event, clinic$visit) /
    rowsum(weight, clinic$visit)
  c(0, 1000 * (1 - cumprod(1 - h[, 1])))
}
month <- seq(0, 36, 3)
strategies <- c("Start by second visit", "Never start")
lines <- data.frame(month = month,
  y = c(curve(w$with), curve(w$never),
        0, 1000 * true_with, 0, 1000 * true_never),
  strategy = factor(rep(rep(strategies, each = 13), 2),
                    strategies),
  from = rep(c("Copy", "Truth"), each = 26))
ggplot(lines, aes(month, y, colour = strategy, linetype = from)) +
  geom_line(linewidth = 0.9) +
  geom_point(data = lines[lines$from == "Copy", ],
             aes(shape = strategy), size = 2.2) +
  scale_colour_manual(values = c(with_col, never_col)) +
  scale_shape_manual(values = c(17, 16)) +
  scale_linetype_manual(values = c("solid", "22")) +
  scale_x_continuous(breaks = seq(0, 36, 6)) +
  guides(colour = guide_legend(ncol = 1, order = 1),
         shape = guide_legend(ncol = 1, order = 1),
         linetype = guide_legend(order = 2)) +
  labs(x = "Months from the first visit",
       y = "Events per 1,000 people", colour = NULL,
       shape = NULL, linetype = NULL) +
  theme(legend.position = "top", legend.box = "vertical",
        legend.margin = margin(0, 0, 0, 0))
```

{{% lectures/then %}}
Resampling, capping the weights, and what to expect
{{% /lectures/then %}}
{{% /lectures/code %}}

## The figure that goes to the director

No copy supplies the lot. Holding five things equal is enough here because we
wrote the program and know that nothing else moves both the doctor and the
patient's risk. A real doctor also sees a worried face, and may not write it
down. [What Would Change Our
Mind?](/lectures/causal-inference/sensitivity/) asks how far such things could
move an answer. This shows a method and is no reason to start or stop a
medicine.

{{% lectures/takeaway %}}

With strategy and clock fixed on the first day, the copy gives
37 fewer heart attacks or strokes in 1,000 over three
years, with a 95% interval from 14 more to 84 fewer.

{{% /lectures/takeaway %}}

So you tell the director that fixing the strategy and the clock on the first day
is the right way to count, and that this file is too small to say whether
starting by the second visit helps. The director's
78 came close to the truth by
accident.

[^1]: Hernán, M. A., & Robins, J. M. (2016). Using big data to emulate a target
    trial when a randomized trial is not available. *American Journal of
    Epidemiology*, 183(8), 758-764. <https://doi.org/10.1093/aje/kwv254>

[^2]: Dickerman, B. A., García-Albéniz, X., Logan, R. W., Denaxas, S., &
    Hernán, M. A. (2019). Avoidable flaws in observational analyses: an
    application to statins and cancer. *Nature Medicine*, 25(10), 1601-1606.
    <https://doi.org/10.1038/s41591-019-0597-x>

[^3]: Hernán, M. A., & Robins, J. M. *Causal Inference: What If*, chapter
    22 (version of August 2026), on cloning, censoring, weighting and grace
    periods. <https://miguelhernan.org/whatifbook>

[^4]: Suissa, S. (2008). Immortal time bias in pharmacoepidemiology.
    *American Journal of Epidemiology*, 167(4), 492-499.
    <https://doi.org/10.1093/aje/kwm324>

[^5]: Cole, S. R., & Hernán, M. A. (2008). Constructing inverse probability
    weights for marginal structural models. *American Journal of Epidemiology*,
    168(6), 656-664. <https://doi.org/10.1093/aje/kwn164>

[^6]: Cashin, A. G., Hansford, H. J., Hernán, M. A., et al. (2025).
    Transparent reporting of observational studies emulating a target trial: the
    TARGET statement. *JAMA*, 334(12), 1084-1093.
    <https://doi.org/10.1001/jama.2025.13350>
